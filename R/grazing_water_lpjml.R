#' Build native grassland evapotranspiration from an LPJmL run.
#'
#' @description
#' Preserve green and blue water consumption from the named rainfed and
#' irrigated grassland stands. The native stand-depth outputs
#' `cft_consump_water_g.nc` and `cft_consump_water_b.nc` are weighted by
#' `cftfrac.nc` and WHEP's spherical 0.5-degree cell areas. One millimetre
#' over one hectare is ten cubic metres. Depth units alone do not establish
#' the spatial basis: a supplied run configuration must declare
#' `grid_scaled = false`. Its SHA-256 fingerprint is retained in the output.
#'
#' This is grassland-domain ET before attribution to consumed feed. It is
#' not maximum grazing yield, animal drinking water or a livestock footprint.
#' Use [calculate_grazing_water()] to select an attribution basis explicitly.
#' Native blue ET remains blue; rainfed stand names do not reclassify water.
#' Runs where rainfed grassland reports more than 10% of its consumptive water
#' as blue abort (class `whep_lpjml_rainfed_blue_water`), catching the pre-fix
#' LPJmL 6.x infiltration split defect (lbm364dl/LPJmL#3).
#' No country codes or present-day territorial assignments are inferred.
#'
#' All three cubes must share their recorded model version, commit and run
#' history. Their native annual axes must be consecutive on the noleap
#' calendar, measured in days since January 1. Both grassland bands and every
#' requested year must be supplied. Positional reads require native variable
#' dimension order `lon`, `lat`, `pft`, `time`, with degree coordinates.
#' Zero-area stands retain their native missing depth and have zero volume;
#' missing area fractions or missing depth on a positive-area stand abort.
#' Ocean/ice cells with no supplied fraction in either grass band and no
#' supplied ET are outside the returned domain. Injected cubes define their
#' own cell population; agreement between cubes does not independently prove
#' coverage of any target territory. Provenance labels and a supplied config
#' identify the inputs; they cannot prove that a config was never edited.
#'
#' @param run_dir LPJmL output directory. If `NULL`, use
#'   `WHEP_LPJML_RUN_DIR`. Not read when complete `data` is supplied.
#' @param years Integer calendar years. Required for run reads, which load
#'   only these years and the two named grass bands. When `data` is supplied,
#'   `NULL` takes the years from its stand-fraction cube.
#' @param config Path to the run's resolved JSON configuration. Required for
#'   run reads because the NetCDF headers do not record `grid_scaled`.
#'   Only explicit `false` is supported; cell-scaled water aborts.
#' @param data Complete named list of `green`, `blue` and `stand_frac` tibbles
#'   keyed by `lon`, `lat`, `year`, `band_name`, with numeric `value`.
#'   `vintage` has one row per input with `input`, `units`, `lpjml_version`,
#'   `lpjml_git_hash`, `lpjml_run`, `spatial_basis` and `source_basis`.
#'   Water uses `mm/yr` and spatial basis `"stand"`; fractions are
#'   dimensionless (`""` or `"1"`) with basis `"cell_fraction"`.
#'   Nonempty source-basis labels identify the evidence for those assertions.
#'   No missing list member is silently fetched from another input source.
#' @param example Return a small actual-readback fixture without reading a
#'   run. Defaults to `FALSE`.
#' @return A tibble per cell, year, named grass stand and water component,
#'   with `stand_frac`, `cell_area_ha`, `grass_area_ha`, native `water_mm`,
#'   extensive `grass_water_m3`, input-status and source/basis/run metadata.
#'   Area and stand-fraction columns repeat across water components; count
#'   those areas once. `water_scenario` identifies the supplied run, not a
#'   hypothetical maximum-yield reference experiment.
#' @export
#' @examples
#' build_grazing_water_lpjml(example = TRUE)
build_grazing_water_lpjml <- function(
  run_dir = NULL,
  years = NULL,
  config = NULL,
  data = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_grazing_water_lpjml())
  }
  if (is.null(data)) {
    .gwlp_years(years, years)
    data <- .gwlp_read(run_dir, years, config)
  }
  .gwlp_require(data, "stand_frac")
  .gwlp_require(data$stand_frac, "year")
  years <- years %||% sort(unique(data$stand_frac$year))
  .gwlp_assemble(data, years)
}

.gwlp_read <- function(run_dir, years, config) {
  basis <- .gwlp_config(config)
  run_dir <- .resolve_run_dir(run_dir)
  vars <- c(
    green = "cft_consump_water_g",
    blue = "cft_consump_water_b",
    stand_frac = "stand_frac"
  )
  parts <- purrr::map(vars, .gwlp_read_one, run_dir, years, basis)
  if (!all(purrr::map_lgl(parts, .gwlp_same_run, parts[[1L]]$attrs))) {
    .gwlp_abort(
      "Native cubes have different source, commit or run history.",
      "vintage"
    )
  }
  cubes <- purrr::map(parts, "data")
  purrr::walk(cubes[c("green", "blue")], .gwlp_coverage, cubes$stand_frac)
  sf_cube <- cubes$stand_frac
  keep_sf <- !is.na(sf_cube$value)
  land_dt <- unique(data.table::setDT(list(
    lon = sf_cube$lon[keep_sf],
    lat = sf_cube$lat[keep_sf],
    year = sf_cube$year[keep_sf]
  )))
  cubes <- purrr::map(cubes, .gwlp_land, land_dt)
  cubes$vintage <- dplyr::bind_rows(purrr::map(parts, "vintage"), .id = "input")
  .gwlp_vintage(cubes$vintage)
  cubes
}

.gwlp_config <- function(config) {
  if (
    !is.character(config) ||
      length(config) != 1L ||
      is.na(config) ||
      !file.exists(config)
  ) {
    .gwlp_abort(
      "Supply the run's resolved JSON config to establish its area basis."
    )
  }
  data <- jsonlite::fromJSON(config)
  if (!identical(data$grid_scaled, FALSE)) {
    .gwlp_abort(
      "Native stand-depth reading requires explicit grid_scaled = false."
    )
  }
  paste0("grid_scaled=false; config SHA-256 ", unname(tools::sha256sum(config)))
}

.gwlp_read_one <- function(var, run_dir, years, basis) {
  spec <- dplyr::filter(.hydro_var_map(), .data$var == .env$var)
  path <- file.path(run_dir, spec$file)
  rlang::check_installed("ncdf4")
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  .gwlp_check_axis(nc)
  variable <- .hydro_resolve_var(nc, spec$netcdf_var, path)
  .gwlp_check_dimensions(nc, variable)
  first <- .lpjml_resolve_first_year(nc, NULL, basename(path))
  .hydro_check_coverage(nc, first, years, path, steps_per_year = 1L)
  attrs <- purrr::map(
    c(source = "source", GIT_hash = "GIT_hash", history = "history"),
    .lid_attr,
    attrs = ncdf4::ncatt_get(nc, 0)
  )
  labels <- unlist(attrs, use.names = FALSE)
  if (anyNA(labels) || any(!nzchar(stringr::str_trim(labels)))) {
    .gwlp_abort(
      "Each native cube needs source, commit and run-history metadata.",
      "vintage"
    )
  }
  raw <- .read_lpjml_bands(path, variable, .gwlp_bands(), years, first) |>
    tibble::as_tibble() |>
    dplyr::rename(band_name = "band")
  list(
    data = raw,
    attrs = attrs,
    vintage = .gwlp_file_vintage(
      attrs,
      nc$var[[variable]]$units,
      list(var = var, run_dir = run_dir, basis = basis)
    )
  )
}

.gwlp_check_dimensions <- function(nc, variable) {
  dims <- vapply(nc$var[[variable]]$dim, `[[`, character(1), "name")
  if (
    !identical(dims, c("lon", "lat", "pft", "time")) ||
      !identical(nc$dim$lon$units, "degrees_east") ||
      !identical(nc$dim$lat$units, "degrees_north")
  ) {
    .gwlp_abort(
      "Native ET needs lon/lat/pft/time dimensions and degree coordinates."
    )
  }
}

.gwlp_check_axis <- function(nc) {
  time <- nc$dim$time
  calendar <- ncdf4::ncatt_get(nc, "time", "calendar")$value
  dated <- stringr::str_detect(
    time$units %||% "",
    "^days since [0-9]{3,4}-0?1-0?1(?: 0:0:0)?$"
  )
  values <- time$vals
  if (
    !isTRUE(dated) ||
      !calendar %in% c("noleap", "365_day") ||
      !length(values) ||
      any(!is.finite(values)) ||
      any(diff(values) <= 0) ||
      any(diff(floor(values / 365)) != 1)
  ) {
    .gwlp_abort(
      "Native ET requires a consecutive annual noleap days-since axis.",
      "coverage"
    )
  }
}

.gwlp_same_run <- function(part, attrs) {
  identical(part$attrs, attrs)
}

.gwlp_file_vintage <- function(attrs, units, context) {
  tibble::tibble(
    units = units,
    lpjml_version = attrs$source,
    lpjml_git_hash = attrs$GIT_hash,
    lpjml_run = .lid_run_label(context$run_dir, attrs$history),
    spatial_basis = if (context$var == "stand_frac") {
      "cell_fraction"
    } else {
      "stand"
    },
    source_basis = context$basis
  )
}

.gwlp_land <- function(data, land) {
  if (nrow(data) == 0L) {
    return(data)
  }
  land_dt <- data.table::setDT(list(
    lon = land$lon,
    lat = land$lat,
    year = land$year
  ))
  data_dt <- data.table::setDT(list(
    lon = data$lon,
    lat = data$lat,
    year = data$year
  ))
  hit <- !is.na(land_dt[data_dt, on = c("lon", "lat", "year"), which = TRUE])
  if (any(!hit & !is.na(data$value))) {
    .gwlp_abort(
      "Native values exist outside the supplied stand-fraction domain.",
      "coverage"
    )
  }
  data[hit, , drop = FALSE]
}

# Native grass-stand ET, before any biomass or economic attribution. Keys
# use the file's band names, never positional band indices or country names.
.gwlp_assemble <- function(data, years) {
  inputs <- c("green", "blue", "stand_frac")
  .gwlp_require(data, c(inputs, "vintage"))
  vintage <- .gwlp_vintage(data$vintage)
  cubes <- lapply(data[inputs], .gwlp_cube, years = years)
  names(cubes) <- inputs
  g_cube <- cubes$green
  b_cube <- cubes$blue
  s_cube <- cubes$stand_frac

  for (nm in c("green", "blue")) {
    w <- cubes[[nm]]
    if (
      nrow(w) != nrow(s_cube) ||
        any(w$lon != s_cube$lon) ||
        any(w$lat != s_cube$lat) ||
        any(w$year != s_cube$year) ||
        any(w$band_name != s_cube$band_name)
    ) {
      .gwlp_abort(
        "Water and stand-fraction cell-year-band coverage differs.",
        "coverage"
      )
    }
  }

  sf <- s_cube$value
  if (any(!is.finite(sf) | sf < 0 | sf > 1)) {
    .gwlp_abort(
      "Each grass stand fraction must be supplied and within [0, 1]."
    )
  }
  m_rows <- length(sf)
  odd <- seq.int(1L, m_rows, by = 2L)
  even <- odd + 1L
  if (any(sf[odd] + sf[even] > 1)) {
    .gwlp_abort("Combined grass stands cannot exceed their cell's area.")
  }

  s_lon <- s_cube$lon
  s_lat <- s_cube$lat
  s_year <- s_cube$year
  if (
    !identical(typeof(g_cube$lon), typeof(b_cube$lon)) ||
      !identical(typeof(g_cube$lon), typeof(s_lon))
  ) {
    s_lon <- vctrs::vec_cast_common(g_cube$lon, b_cube$lon, s_lon)[[3L]]
  }
  if (
    !identical(typeof(g_cube$lat), typeof(b_cube$lat)) ||
      !identical(typeof(g_cube$lat), typeof(s_lat))
  ) {
    s_lat <- vctrs::vec_cast_common(g_cube$lat, b_cube$lat, s_lat)[[3L]]
  }
  if (
    !identical(typeof(g_cube$year), typeof(b_cube$year)) ||
      !identical(typeof(g_cube$year), typeof(s_year))
  ) {
    s_year <- vctrs::vec_cast_common(g_cube$year, b_cube$year, s_year)[[3L]]
  }
  b_val <- b_cube$value
  g_val <- g_cube$value
  if (!identical(typeof(b_val), typeof(g_val))) {
    cast_v <- vctrs::vec_cast_common(b_val, g_val)
    b_val <- cast_v[[1L]]
    g_val <- cast_v[[2L]]
  }

  n2 <- 2L * m_rows
  blue_pos <- seq.int(1L, n2, by = 2L)
  green_pos <- blue_pos + 1L
  water_mm <- vector(typeof(b_val), n2)
  water_mm[blue_pos] <- b_val
  water_mm[green_pos] <- g_val
  stand_frac <- rep(sf, each = 2L)

  bad <- !is.na(water_mm) & (!is.finite(water_mm) | water_mm < 0)
  if (any(bad)) {
    .gwlp_abort("Supplied ET depths must be finite and nonnegative.")
  }
  if (any(stand_frac > 0 & is.na(water_mm))) {
    .gwlp_abort("A positive-area grass stand has no ET depth.", "coverage")
  }

  u_lat <- unique(s_lat)
  u_area <- .cell_area_ha_lat(u_lat)
  cell_area_base <- u_area[match(s_lat, u_lat)]
  cell_area_ha <- rep(cell_area_base, each = 2L)
  grass_area_ha <- stand_frac * cell_area_ha
  is_zero <- stand_frac == 0
  # 1 mm over 1 ha is 10 m3. A supplied zero-area stand has zero volume
  # even when LPJmL does not report an intensive depth for that stand.
  grass_water_m3 <- water_mm * grass_area_ha * 10
  grass_water_m3[is_zero] <- 0
  water_status <- rep("supplied", n2)
  water_status[is_zero] <- "no_grass_stand"

  rf_pos <- even[sf[even] > 0]
  if (length(rf_pos) > 0L) {
    .gwlp_check_rainfed_vecs(
      grass_water_m3[2L * rf_pos - 1L],
      grass_water_m3[2L * rf_pos],
      s_year[rf_pos]
    )
  }

  i_blue <- match("blue", vintage$input)
  i_green <- match("green", vintage$input)
  i_sf <- match("stand_frac", vintage$input)
  lpjml_run <- rep(vintage$lpjml_run[[i_blue]], n2)

  out <- tibble::new_tibble(
    list(
      component = rep(c("blue", "green"), times = m_rows),
      lon = rep(s_lon, each = 2L),
      lat = rep(s_lat, each = 2L),
      year = rep(s_year, each = 2L),
      band_name = rep(s_cube$band_name, each = 2L),
      water_mm = water_mm,
      stand_frac = stand_frac,
      cell_area_ha = cell_area_ha,
      grass_area_ha = grass_area_ha,
      grass_water_m3 = grass_water_m3,
      water_input_status = water_status,
      source_water = rep("LPJmL_native_grassland_ET", n2),
      lpjml_version = rep(vintage$lpjml_version[[i_blue]], n2),
      lpjml_git_hash = rep(vintage$lpjml_git_hash[[i_blue]], n2),
      lpjml_run = lpjml_run,
      water_input_basis = rep(
        c(vintage$spatial_basis[[i_blue]], vintage$spatial_basis[[i_green]]),
        times = m_rows
      ),
      source_water_basis = rep(
        c(vintage$source_basis[[i_blue]], vintage$source_basis[[i_green]]),
        times = m_rows
      ),
      water_scenario = lpjml_run,
      source_fraction_basis = rep(vintage$source_basis[[i_sf]], n2)
    ),
    nrow = n2
  )
  whep_carry_access(
    out,
    data$green,
    data$blue,
    data$stand_frac,
    data$vintage
  )
}

.gwlp_keys <- function() {
  c("lon", "lat", "year", "band_name")
}

.gwlp_bands <- function() {
  c("rainfed grassland", "irrigated grassland")
}

.gwlp_cube <- function(data, years) {
  keys <- .gwlp_keys()
  .gwlp_require(data, c(keys, "value"))
  sorted_bands <- c("irrigated grassland", "rainfed grassland")
  bn_raw <- data$band_name
  b_idx <- match(bn_raw, sorted_bands)
  keep_b <- !is.na(b_idx)
  if (!any(keep_b)) {
    .gwlp_abort("Each input must supply both grassland bands.", "coverage")
  }
  all_b <- all(keep_b)
  lon <- if (all_b) data$lon else data$lon[keep_b]
  lat <- if (all_b) data$lat else data$lat[keep_b]
  year <- if (all_b) data$year else data$year[keep_b]
  b_idx <- if (all_b) b_idx else b_idx[keep_b]
  band_name <- if (all_b) bn_raw else bn_raw[keep_b]
  if (!is.character(band_name)) {
    band_name <- as.character(band_name)
  }
  value <- if (all_b) data$value else data$value[keep_b]

  if (
    !is.numeric(lon) ||
      !is.numeric(lat) ||
      !is.numeric(year) ||
      !is.numeric(value)
  ) {
    .gwlp_abort("Coordinates, years and cube values must be numeric.")
  }
  .gwlp_grid_vecs(lon, lat)
  u_yr <- unique(year)
  .gwlp_years_unique(u_yr, years)

  if (!all(u_yr %in% years)) {
    keep_y <- !is.na(match(year, years))
    lon <- lon[keep_y]
    lat <- lat[keep_y]
    year <- year[keep_y]
    b_idx <- b_idx[keep_y]
    band_name <- band_name[keep_y]
    value <- value[keep_y]
  }

  ord <- order(lon, lat, year, b_idx, method = "radix")
  if (is.unsorted(ord)) {
    lon <- lon[ord]
    lat <- lat[ord]
    year <- year[ord]
    b_idx <- b_idx[ord]
    band_name <- band_name[ord]
    value <- value[ord]
  }

  n <- length(lon)
  if (n > 1L) {
    same_b <- which(b_idx[-n] == b_idx[-1L])
    if (length(same_b) > 0L) {
      next_b <- same_b + 1L
      if (
        any(
          lon[same_b] == lon[next_b] &
            lat[same_b] == lat[next_b] &
            year[same_b] == year[next_b]
        )
      ) {
        .gwlp_abort("Grassland cube keys must be unique.")
      }
    }
  }

  if (n %% 2L != 0L) {
    .gwlp_abort("Each cell-year needs both grassland bands.", "coverage")
  }
  odd <- seq.int(1L, n, by = 2L)
  even <- odd + 1L
  if (
    any(
      lon[odd] != lon[even] |
        lat[odd] != lat[even] |
        year[odd] != year[even]
    )
  ) {
    .gwlp_abort("Each cell-year needs both grassland bands.", "coverage")
  }

  n_yrs <- length(unique(years))
  n_cy <- length(odd)
  if (n_cy %% n_yrs != 0L) {
    .gwlp_abort(
      "Each supplied cell must cover every requested year.",
      "coverage"
    )
  }
  if (n_yrs > 1L) {
    cy_lon <- lon[odd]
    cy_lat <- lat[odd]
    blk_s <- seq.int(1L, n_cy, by = n_yrs)
    blk_e <- blk_s + n_yrs - 1L
    if (any(cy_lon[blk_s] != cy_lon[blk_e] | cy_lat[blk_s] != cy_lat[blk_e])) {
      .gwlp_abort(
        "Each supplied cell must cover every requested year.",
        "coverage"
      )
    }
  }

  tibble::new_tibble(
    list(
      lon = lon,
      lat = lat,
      year = year,
      band_name = band_name,
      value = value
    ),
    nrow = n
  )
}

.gwlp_grid_vecs <- function(lon, lat) {
  u_lon <- unique(lon)
  u_lat <- unique(lat)
  if (
    any(!is.finite(u_lon)) ||
      any(!is.finite(u_lat)) ||
      any(abs(u_lon) > 179.75) ||
      any(abs(u_lat) > 89.75) ||
      any((u_lon - 0.25) %% 0.5 != 0) ||
      any((u_lat - 0.25) %% 0.5 != 0)
  ) {
    .gwlp_abort("Input coordinates must be centres of WHEP's 0.5-degree grid.")
  }
}

.gwlp_grid <- function(data) {
  .gwlp_grid_vecs(data$lon, data$lat)
}

.gwlp_years_unique <- function(u_avail, requested) {
  if (
    !is.numeric(requested) ||
      !length(requested) ||
      any(!is.finite(requested) | requested != trunc(requested)) ||
      !is.numeric(u_avail)
  ) {
    .gwlp_abort("Supply finite integer calendar years.")
  }
  bad_av <- if (is.integer(u_avail)) {
    anyNA(u_avail)
  } else {
    any(!is.finite(u_avail) | u_avail != trunc(u_avail))
  }
  if (bad_av) {
    .gwlp_abort("Supply finite integer calendar years.")
  }
  if (length(setdiff(requested, u_avail))) {
    .gwlp_abort("Each input must cover every requested year.", "coverage")
  }
}

.gwlp_years <- function(available, requested) {
  .gwlp_years_unique(unique(available), requested)
}

.gwlp_coverage <- function(water, stands) {
  keys <- .gwlp_keys()
  w_dt <- data.table::setDT(stats::setNames(
    lapply(keys, function(k) water[[k]]),
    keys
  ))
  s_dt <- data.table::setDT(stats::setNames(
    lapply(keys, function(k) stands[[k]]),
    keys
  ))
  if (
    anyNA(w_dt[s_dt, on = keys, which = TRUE, mult = "first"]) ||
      anyNA(s_dt[w_dt, on = keys, which = TRUE, mult = "first"])
  ) {
    .gwlp_abort(
      "Water and stand-fraction cell-year-band coverage differs.",
      "coverage"
    )
  }
}

.gwlp_fractions <- function(data) {
  if (
    any(!is.finite(data$stand_frac) | data$stand_frac < 0 | data$stand_frac > 1)
  ) {
    .gwlp_abort("Each grass stand fraction must be supplied and within [0, 1].")
  }
  dt <- data.table::setDT(list(
    lon = data$lon,
    lat = data$lat,
    year = data$year,
    stand_frac = data$stand_frac
  ))
  totals <- dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year"),
    .SDcols = "stand_frac"
  ]
  if (any(totals$stand_frac > 1)) {
    .gwlp_abort("Combined grass stands cannot exceed their cell's area.")
  }
}

.gwlp_vintage <- function(data) {
  fields <- c("lpjml_version", "lpjml_git_hash", "lpjml_run")
  .gwlp_require(data, c("input", "units", fields), "vintage")
  if (
    nrow(data) != 3L ||
      !setequal(data$input, c("green", "blue", "stand_frac"))
  ) {
    .gwlp_abort(
      "Supply one provenance record for each of the three cubes.",
      "vintage"
    )
  }
  labels <- unlist(data[fields], use.names = FALSE)
  if (
    any(is.na(labels) | !nzchar(stringr::str_trim(labels))) ||
      nrow(dplyr::distinct(data, dplyr::across(dplyr::all_of(fields)))) != 1L
  ) {
    .gwlp_abort(
      "All cubes need the same supplied version, commit and run.",
      "vintage"
    )
  }
  water <- data$input %in% c("green", "blue")
  if (
    anyNA(data$units) ||
      any(data$units[water] != "mm/yr") ||
      any(!data$units[!water] %in% c("", "1"))
  ) {
    .gwlp_abort(
      "Water cubes must use mm/yr and stand fractions be dimensionless."
    )
  }
  .gwlp_spatial_basis(data)
  dplyr::select(
    data,
    dplyr::all_of(c(
      "input",
      fields,
      "spatial_basis",
      "source_basis"
    ))
  )
}

.gwlp_spatial_basis <- function(data) {
  .gwlp_require(data, c("spatial_basis", "source_basis"))
  expected <- ifelse(data$input == "stand_frac", "cell_fraction", "stand")
  if (
    anyNA(data$spatial_basis) ||
      any(data$spatial_basis != expected) ||
      anyNA(data$source_basis) ||
      any(!nzchar(stringr::str_trim(data$source_basis)))
  ) {
    .gwlp_abort(
      "Identify sourced stand-based ET and cell-based area fractions."
    )
  }
}

.gwlp_volumes <- function(data, vintage) {
  bad <- !is.na(data$water_mm) &
    (!is.finite(data$water_mm) | data$water_mm < 0)
  if (any(bad)) {
    .gwlp_abort("Supplied ET depths must be finite and nonnegative.")
  }
  if (any(data$stand_frac > 0 & is.na(data$water_mm))) {
    .gwlp_abort("A positive-area grass stand has no ET depth.", "coverage")
  }
  data |>
    dplyr::mutate(
      cell_area_ha = .cell_area_ha_lat(.data$lat),
      grass_area_ha = .data$stand_frac * .data$cell_area_ha,
      # 1 mm over 1 ha is 10 m3. A supplied zero-area stand has zero volume
      # even when LPJmL does not report an intensive depth for that stand.
      grass_water_m3 = dplyr::if_else(
        .data$stand_frac == 0,
        0,
        .data$water_mm * .data$grass_area_ha * 10
      ),
      water_input_status = dplyr::if_else(
        .data$stand_frac == 0,
        "no_grass_stand",
        "supplied"
      ),
      source_water = "LPJmL_native_grassland_ET"
    ) |>
    .gwlp_provenance(vintage)
}

# Refuse pre-fix LPJmL 6.x runs (whep#710; upstream LPJmL PR 3, commit
# bb25d2a4), where infiltrating rain is booked as blue water and rainfed
# grassland reports ~74% blue. Measured rainfed grassland blue share is
# <= 1.6e-5 on fixed runs (p71_eq 1901-1905: 2.1e-6 to 3.2e-6;
# preindustrial_v2 2005: 1.6e-5; 5.9.7: 0.0). tol = 0.10 matches
# .wb_warn_rainfed_blue() in R/water_balance.R.
.gwlp_check_rainfed_vecs <- function(rf_blue, rf_green, rf_year, tol = 0.10) {
  if (length(rf_year) == 0L) {
    return(invisible(NULL))
  }
  dt <- data.table::setDT(list(
    year = rf_year,
    blue = rf_blue,
    green = rf_green
  ))
  by_year <- dt[,
    lapply(.SD, sum),
    by = "year",
    .SDcols = c("blue", "green")
  ]
  total <- by_year$blue + by_year$green
  active <- total > 0
  if (!any(active)) {
    return(invisible(NULL))
  }
  shares <- by_year$blue[active] / total[active]
  if (!any(shares > tol)) {
    return(invisible(NULL))
  }
  worst <- which.max(shares)
  pct <- round(100 * shares[[worst]], 1)
  bad_year <- by_year$year[active][[worst]]
  cli::cli_abort(
    c(
      "Rainfed grassland carries {.val {pct}}% of its consumptive water as blue
       in {.val {bad_year}}.",
      x = "Band 14 ({.val rainfed grassland}) receives no irrigation, so blue
           consumptive water must stay within {.val {round(100 * tol)}}%.",
      i = "This matches the upstream LPJmL 6.x infiltration split defect
           (lbm364dl/LPJmL#3, whep#710), which books infiltrating rain as blue
           water.",
      i = "Use an LPJmL run built with commit {.code bb25d2a4} or later."
    ),
    class = c("whep_lpjml_rainfed_blue_water", "whep_grazing_water_input")
  )
}

.gwlp_check_rainfed_blue <- function(data, tol = 0.10) {
  keep <- data$band_name == "rainfed grassland" & data$stand_frac > 0
  if (!any(keep)) {
    return(data)
  }
  comp <- data$component[keep]
  vol <- data$grass_water_m3[keep]
  yr <- data$year[keep]
  is_blue <- comp == "blue"
  is_green <- comp == "green"
  rf_b <- numeric(length(vol))
  rf_g <- numeric(length(vol))
  rf_b[is_blue] <- vol[is_blue]
  rf_g[is_green] <- vol[is_green]
  .gwlp_check_rainfed_vecs(rf_b, rf_g, yr, tol = tol)
  data
}

.gwlp_provenance <- function(data, vintage) {
  water <- vintage |>
    dplyr::filter(.data$input != "stand_frac") |>
    dplyr::rename(
      component = "input",
      water_input_basis = "spatial_basis",
      source_water_basis = "source_basis"
    )
  data |>
    dplyr::left_join(water, by = "component", relationship = "many-to-one") |>
    dplyr::mutate(
      water_scenario = .data$lpjml_run,
      source_fraction_basis = vintage$source_basis[
        vintage$input == "stand_frac"
      ]
    )
}

.gwlp_require <- function(data, columns, kind = "input") {
  missing <- columns[!rlang::has_name(data, columns)]
  if (length(missing)) {
    .gwlp_abort(
      "Missing grazing-water input field{?s}: {.field {missing}}.",
      kind
    )
  }
}

.gwlp_abort <- function(message, kind = "input") {
  cli::cli_abort(
    message,
    class = paste0("whep_grazing_water_", kind),
    .envir = parent.frame()
  )
}
