# LPJmL grass-availability method (grass_method = "lpjml").
#
# Reads managed-grassland net primary production from pinned LPJmL-derived
# artifacts by default, or from an explicitly supplied finished LPJmL run. It
# converts NPP to grazable above-ground dry-matter availability: the supply
# ceiling that feeds allocation. Availability is the PRODUCTION flux (pft_npp),
# not the realised grazing off-take (uptakec / pft_harvestc) which is instead
# the intake-validation target (Herrero 2013 ~2.3 Pg DM).

#' Build grazable grass availability.
#'
#' Wrapper for the grass forage supply ceiling that feeds allocation. The
#' `lpjml` method reads pinned LPJmL-derived managed-grassland net primary
#' production/availability unless custom artifact data, a custom artifact path,
#' or `run_dir` points to local inputs.
#'
#' @param method Grass-availability method; currently `"lpjml"`.
#' @param ... Passed to [build_grass_availability_lpjml()].
#' @return A tibble of grass availability with a `method_grass` column
#'   recording the method used.
#' @export
#' @examples
#' build_grass_availability(method = "lpjml", example = TRUE)
build_grass_availability <- function(
  method = "lpjml",
  ...
) {
  method <- rlang::arg_match(method)
  out <- switch(
    method,
    lpjml = build_grass_availability_lpjml(...)
  )
  dplyr::mutate(out, method_grass = method)
}

#' Build grazable grass availability from an LPJmL run.
#'
#' Reads managed-grassland net primary production/availability (the LPJmL
#' grassland CFT) from the pinned WHEP artifact by default. Pass
#' `availability` or `availability_path` to use a custom already-derived
#' artifact; pass `run_dir` to read a finished local LPJmL run instead and
#' convert NPP to grazable above-ground dry-matter availability, the forage
#' supply ceiling for feed allocation. Availability is the production flux, not
#' the realised grazing off-take (the off-take is the intake-validation target,
#' not the supply).
#'
#' @param run_dir Path to the LPJmL run output directory holding `pft_npp.nc`
#'   and `cftfrac.nc` (the `scenario_*` output folder). If unset, the pinned
#'   `lpjml-grass-availability` artifact is used.
#' @param years Integer vector of calendar years to read.
#' @param first_year First calendar year of the run's output time axis.
#' @param shares Accessibility and conversion parameters from
#'   [grass_access_shares()].
#' @param example If `TRUE`, return a small fixture instead of reading a run.
#' @param availability Optional already-derived grass availability tibble/data
#'   frame. Takes precedence over pinned data and `run_dir`.
#' @param availability_path Optional path to an already-derived grass
#'   availability artifact (`.parquet`, `.csv`, or `.rds`). Takes precedence over
#'   pinned data and `run_dir`.
#' @return A tibble with `lon`, `lat`, `year`, `grass_npp_gc_m2`,
#'   `grass_avail_dm_t_ha` and `grass_avail_dm_t`.
#' @export
#' @examples
#' build_grass_availability_lpjml(example = TRUE)
build_grass_availability_lpjml <- function(
  run_dir = NULL,
  years = NULL,
  first_year = NULL,
  shares = grass_access_shares(),
  example = FALSE,
  availability = NULL,
  availability_path = NULL
) {
  if (example) {
    return(.example_grass_avail_lpjml())
  }
  if (!is.null(availability) || !is.null(availability_path)) {
    if (!is.null(run_dir)) {
      cli::cli_abort(
        "Use either a custom availability artifact or {.arg run_dir}, not both."
      )
    }
    return(.read_custom_grass_avail(
      availability,
      availability_path,
      years,
      shares
    ))
  }
  if (!.has_path(run_dir)) {
    return(.read_pin_grass_avail(years, shares))
  }
  if (!rlang::is_installed("ncdf4")) {
    cli::cli_abort("Package {.pkg ncdf4} is required to read the LPJmL run.")
  }
  # Force the default-argument promise here, not lazily inside dplyr's
  # data-masked mutate (forcing it there is unstable).
  force(shares)
  npp <- .read_lpjml_grass_npp(run_dir, years, first_year)
  npp <- dplyr::mutate(
    npp,
    grass_avail_dm_t_ha = .lpjml_grass_to_dm(grass_npp_gc_m2, shares),
    grass_avail_dm_t = grass_avail_dm_t_ha * cell_area_ha
  )
  dplyr::select(
    npp,
    lon,
    lat,
    year,
    grass_npp_gc_m2,
    grass_avail_dm_t_ha,
    grass_avail_dm_t
  )
}

#' Accessibility and conversion parameters for grazable grass availability.
#'
#' @param aboveground Fraction of total grass NPP that is above ground (the
#'   grazable compartment; LPJmL `pft_npp` is whole-plant). Default 0.46.
#' @param grazable Sustainable fraction of above-ground forage that can be
#'   grazed. Default 1 (the full above-ground ceiling); set below 1 to impose a
#'   sustainable-offtake share.
#' @param w_c_dm Carbon-to-dry-matter mass fraction. Default 0.45.
#' @return A named list with `aboveground`, `grazable` and `w_c_dm`.
#' @export
#' @examples
#' grass_access_shares(grazable = 0.6)
grass_access_shares <- function(
  aboveground = 0.46,
  grazable = 1,
  w_c_dm = 0.45
) {
  list(aboveground = aboveground, grazable = grazable, w_c_dm = w_c_dm)
}

#' Aggregate gridded grass availability to polity totals.
#'
#' Sums gridded grass availability to polity (country, or subnational where
#' available) totals, splitting each cell's grass by the cell's land-area share
#' in each polity so border cells are attributed proportionally. The polity
#' grass supply ceiling for feed allocation.
#'
#' @param grass Gridded grass availability from [build_grass_availability()],
#'   with `lon`, `lat`, `year` and `grass_avail_dm_t`.
#' @param cell_polity Cell-to-polity mapping with `lon`, `lat`, `polity_code`
#'   (or `reporting_polity_code`, or legacy `area_code`) and `polity_frac`
#'   (the cell's land-area fraction in the polity; pass 1 for a majority
#'   assignment, e.g. from `country_grid`).
#' @inheritParams build_water_balance
#' @return A tibble with `polity_code` (or `area_code` for legacy inputs),
#'   `year` and `grass_avail_dm_t`, plus `reporting_polity_out_of_span` when
#'   `polity_validity = "flag"`. This output carries no reporting-polity
#'   columns, so the flag is attached directly rather than derived from them.
#' @export
#' @examples
#' grass <- build_grass_availability(method = "lpjml", example = TRUE)
#' cp <- tibble::tibble(
#'   lon = grass$lon,
#'   lat = grass$lat,
#'   polity_code = "ARM-1991-2025",
#'   polity_frac = 1
#' )
#' aggregate_grass_to_polity(grass, cp)
aggregate_grass_to_polity <- function(
  grass,
  cell_polity,
  polity_validity = c("keep", "flag", "drop")
) {
  polity_validity <- rlang::arg_match(polity_validity)
  joined <- grass |>
    dplyr::mutate(lon = round(.data$lon, 2), lat = round(.data$lat, 2)) |>
    dplyr::inner_join(
      dplyr::mutate(
        cell_polity,
        lon = round(.data$lon, 2),
        lat = round(.data$lat, 2)
      ),
      by = c("lon", "lat"),
      relationship = "many-to-many"
    )
  boundary <- .grass_polity_enter(joined)
  agg <- boundary$data |>
    dplyr::summarise(
      grass_avail_dm_t = sum(
        .data$grass_avail_dm_t * .data$polity_frac,
        na.rm = TRUE
      ),
      .by = c("polity_code", "year")
    )
  .grass_polity_exit(agg, boundary, polity_validity)
}

#' Read natural-grass productivity from an LPJmL run.
#'
#' Sums the natural-grass PFT net primary production bands (the ungrazed
#' natural stand, climate-driven) into a per-cell productivity layer used to
#' distribute grazing livestock by grass production rather than pasture area.
#' The pinned WHEP artifact is used by default; pass `run_dir` to read a local
#' finished LPJmL run, or pass `productivity` / `productivity_path` to use an
#' already-derived custom artifact. Natural-grass NPP is exogenous to the
#' grazing density, so it avoids the livestock to grassland_lsuha to grass-NPP
#' circularity.
#'
#' @param run_dir Path to the LPJmL run output directory holding `pft_npp.nc`.
#'   If unset, the pinned `lpjml-grass-productivity` artifact is used.
#' @param years Integer vector of calendar years to read.
#' @param first_year First calendar year of the run's output time axis.
#' @param example If `TRUE`, return a small fixture instead of reading a run.
#' @param productivity Optional already-derived natural-grass productivity
#'   tibble/data frame. Takes precedence over pinned data and `run_dir`.
#' @param productivity_path Optional path to an already-derived natural-grass
#'   productivity artifact (`.parquet`, `.csv`, or `.rds`). Takes precedence
#'   over pinned data and `run_dir`.
#' @return A tibble with `lon`, `lat`, `year` and `grass_npp` (gC/m2/yr).
#' @export
#' @examples
#' read_lpjml_grass_productivity(example = TRUE)
read_lpjml_grass_productivity <- function(
  run_dir = NULL,
  years = NULL,
  first_year = NULL,
  example = FALSE,
  productivity = NULL,
  productivity_path = NULL
) {
  if (example) {
    return(.example_grass_productivity())
  }
  if (!is.null(productivity) || !is.null(productivity_path)) {
    if (!is.null(run_dir)) {
      cli::cli_abort(
        "Use either a custom productivity artifact or {.arg run_dir}, not both."
      )
    }
    return(.read_custom_grass_prod(
      productivity,
      productivity_path,
      years
    ))
  }
  if (!.has_path(run_dir)) {
    return(.read_pin_grass_prod(years))
  }
  if (!rlang::is_installed("ncdf4")) {
    cli::cli_abort("Package {.pkg ncdf4} is required to read the LPJmL run.")
  }
  .read_lpjml_bands(
    file.path(run_dir, "pft_npp.nc"),
    "NPP",
    c("Tropical C4 grass", "Temperate C3 grass", "Polar C3 grass"),
    years,
    first_year
  ) |>
    tibble::as_tibble() |>
    dplyr::summarise(
      grass_npp = sum(value, na.rm = TRUE),
      .by = c(lon, lat, year)
    ) |>
    dplyr::filter(grass_npp > 0)
}

# ---- Private helpers --------------------------------------------------

.grass_polity_enter <- function(joined) {
  has_area <- rlang::has_name(joined, "area_code")
  legacy <- has_area &&
    !.has_populated_polity_key(joined, "polity_code") &&
    !.has_populated_polity_key(joined, "reporting_polity_code")
  resolved <- .ensure_polity_key(joined)
  if (has_area && anyNA(resolved$polity_code)) {
    codes <- resolved[["area_code"]]
    missing <- is.na(resolved$polity_code) & !is.na(codes)
    resolved$polity_code[missing] <- paste0(
      "UNMAPPED_AREA_",
      as.integer(codes[missing])
    )
  }
  area_map <- if (legacy) {
    dplyr::distinct(resolved, .data$year, .data$polity_code, .data$area_code)
  } else {
    NULL
  }
  list(data = resolved, legacy = legacy, map = area_map)
}

.grass_polity_exit <- function(agg, boundary, polity_validity) {
  if (isTRUE(boundary$legacy)) {
    return(
      agg |>
        dplyr::left_join(
          boundary$map,
          by = c("year", "polity_code"),
          relationship = "many-to-one"
        ) |>
        dplyr::select("area_code", "year", "grass_avail_dm_t") |>
        .apply_polity_validity(polity_validity, attach_flag = TRUE)
    )
  }
  .grass_polity_validity(agg, polity_validity)
}

.grass_polity_validity <- function(agg, polity_validity) {
  pol <- whep::polities
  idx <- match(agg$polity_code, pol$polity_code)
  open <- agg$polity_code %in% .open_polity_codes()
  end_yr <- .polity_join_end_year(pol$end_year[idx], NA_integer_, open)
  out_of_span <- !is.na(idx) &
    (agg$year < pol$start_year[idx] | agg$year >= end_yr)
  if (any(out_of_span)) {
    bad <- sort(unique(agg$polity_code[out_of_span]))
    fate <- c(
      keep = "kept as-is",
      flag = "kept and flagged in reporting_polity_out_of_span",
      drop = "dropped"
    )[[polity_validity]]
    cli::cli_warn(
      c(
        "!" = "{sum(out_of_span)} row{?s} name a polity that did not exist in
               that row's year ({fate}).",
        "i" = "Polity code{cli::qty(length(bad))}{?s}: {.val {bad}}."
      ),
      class = "whep_report"
    )
  }
  if (polity_validity == "drop") {
    return(agg[!out_of_span, , drop = FALSE])
  }
  if (polity_validity == "flag") {
    agg$reporting_polity_out_of_span <- out_of_span
  }
  agg
}

.has_path <- function(path) {
  !is.null(path) && !is.na(path) && nzchar(path)
}

# Read an LPJmL-derived pinned artifact, naming BOTH ways out when it cannot be
# reached. Without this the failure surfaces as a pins/board error, which hides
# the fact that a local run directory is an equally valid answer -- the whole
# point of pinning these layers is that a user has a choice, so the error has to
# state both options.
.read_lpjml_pin <- function(
  alias,
  envvar = "WHEP_LPJML_RUN_DIR",
  years = NULL
) {
  tryCatch(
    whep_read_file(alias, years = years),
    error = function(e) {
      # A `years` wiring mistake is NOT a missing pin, so it passes through
      # untouched rather than being relabelled as a network failure.
      #
      # This test lives INSIDE the `error` handler on purpose. Catching the
      # class in a sibling handler and re-signalling with `cnd_signal()` does
      # NOT work: the enclosing `tryCatch()`'s own `error` handler is still
      # established while a sibling handler runs, so the re-signalled condition
      # is caught by it and rewritten anyway -- which is exactly what the
      # previous version of this function did while claiming otherwise.
      if (inherits(e, "whep_year_filter_error")) {
        stop(e)
      }
      cli::cli_abort(
        c(
          "Could not read the pinned {.val {alias}} artifact.",
          i = "It is derived from an LPJmL run, so either fetch the pin
               (network access required) or point {.envvar {envvar}} at a
               finished local run to derive the layer instead.",
          x = conditionMessage(e)
        ),
        call = NULL
      )
    }
  )
}

.lpjml_grass_avail_alias <- function() {
  "lpjml-grass-availability"
}

.lpjml_grass_prod_alias <- function() {
  "lpjml-grass-productivity"
}

.read_pin_grass_avail <- function(years, shares) {
  .normalise_grass_avail(
    whep_read_file(.lpjml_grass_avail_alias(), years = years),
    years,
    shares,
    .lpjml_grass_avail_alias()
  )
}

.read_custom_grass_avail <- function(
  availability,
  availability_path,
  years,
  shares
) {
  out <- .read_custom_artifact(
    availability,
    availability_path,
    "availability"
  )
  .normalise_grass_avail(out, years, shares, "custom availability")
}

.normalise_grass_avail <- function(out, years, shares, source) {
  .check_columns(
    out,
    c("lon", "lat", "year"),
    source
  )
  out <- .filter_years_if_present(tibble::as_tibble(out), years)
  if (!rlang::has_name(out, "grass_avail_dm_t_ha")) {
    .check_columns(
      out,
      "grass_npp_gc_m2",
      source
    )
    out <- dplyr::mutate(
      out,
      grass_avail_dm_t_ha = .lpjml_grass_to_dm(grass_npp_gc_m2, shares)
    )
  }
  if (!rlang::has_name(out, "grass_avail_dm_t")) {
    if (!rlang::has_name(out, "cell_area_ha")) {
      out <- dplyr::mutate(out, cell_area_ha = .cell_area_ha_lat(lat))
    }
    out <- dplyr::mutate(
      out,
      grass_avail_dm_t = grass_avail_dm_t_ha * cell_area_ha
    )
  }
  if (!rlang::has_name(out, "grass_npp_gc_m2")) {
    out$grass_npp_gc_m2 <- NA_real_
  }
  dplyr::select(
    out,
    lon,
    lat,
    year,
    grass_npp_gc_m2,
    grass_avail_dm_t_ha,
    grass_avail_dm_t
  )
}

.read_pin_grass_prod <- function(years) {
  .normalise_grass_prod(
    whep_read_file(.lpjml_grass_prod_alias(), years = years),
    years,
    .lpjml_grass_prod_alias()
  )
}

.read_custom_grass_prod <- function(productivity, productivity_path, years) {
  out <- .read_custom_artifact(
    productivity,
    productivity_path,
    "productivity"
  )
  .normalise_grass_prod(out, years, "custom productivity")
}

.normalise_grass_prod <- function(out, years, source) {
  .check_columns(
    out,
    c("lon", "lat", "year", "grass_npp"),
    source
  )
  .filter_years_if_present(tibble::as_tibble(out), years) |>
    dplyr::filter(grass_npp > 0)
}

.read_custom_artifact <- function(data, path, label) {
  if (!is.null(data) && !is.null(path)) {
    cli::cli_abort(
      "Use either {.arg {label}} data or {.arg {paste0(label, '_path')}}, not both."
    )
  }
  if (!is.null(data)) {
    if (!is.data.frame(data)) {
      cli::cli_abort("{.arg {label}} must be a data frame or tibble.")
    }
    return(tibble::as_tibble(data))
  }
  if (is.null(path) || !file.exists(path)) {
    cli::cli_abort("{.arg {paste0(label, '_path')}} must be an existing file.")
  }
  ext <- tolower(fs::path_ext(path))
  switch(
    ext,
    parquet = nanoparquet::read_parquet(path) |> tibble::as_tibble(),
    csv = readr::read_csv(path, show_col_types = FALSE),
    rds = readRDS(path) |> tibble::as_tibble(),
    cli::cli_abort(
      "{.arg {paste0(label, '_path')}} must be a .parquet, .csv, or .rds file."
    )
  )
}

.filter_years_if_present <- function(data, years, year_col = "year") {
  if (is.null(years)) {
    return(data)
  }
  # `year_col` is honoured rather than assumed: `whep_read_file()` exposes it,
  # and hardcoding `year` here meant a caller naming another column had the
  # range pushed down on THEIR column and the exact set applied to `year` --
  # an abort when only theirs existed, and a wrong subset when both did.
  if (!rlang::has_name(data, year_col)) {
    cli::cli_abort(
      "No {.field {year_col}} column to filter {.arg years} on.",
      class = "whep_year_filter_error"
    )
  }
  dplyr::filter(
    data,
    as.integer(.data[[year_col]]) %in% as.integer(years)
  )
}

# gC/m2/yr -> grazable t DM/ha/yr. 1 gC/m2 = 0.01 tC/ha; / w_c_dm -> t DM/ha.
.lpjml_grass_to_dm <- function(grass_npp_gc_m2, shares) {
  grass_npp_gc_m2 * shares$aboveground * shares$grazable * 0.01 / shares$w_c_dm
}

# Spherical area (ha) of a square `step_deg`-degree cell centred at latitude
# `lat` (defaults to the 0.5-degree WHEP grid; LUH2 native cells pass 0.25).
.cell_area_ha_lat <- function(lat, step_deg = 0.5) {
  earth_radius_m <- 6371000
  half_step_rad <- (step_deg / 2) * pi / 180
  lon_step_rad <- step_deg * pi / 180
  band <- sin(lat * pi / 180 + half_step_rad) -
    sin(lat * pi / 180 - half_step_rad)
  earth_radius_m^2 * lon_step_rad * band / 1e4
}

# Read grassland-CFT NPP (rainfed + irrigated) weighted by its area fraction,
# returning per-cell production in gC/m2/yr. Bands selected by NamePFT.
.read_lpjml_grass_npp <- function(run_dir, years, first_year) {
  bands <- c("rainfed grassland", "irrigated grassland")
  npp <- .read_lpjml_bands(
    file.path(run_dir, "pft_npp.nc"),
    "NPP",
    bands,
    years,
    first_year
  )
  frac <- .read_lpjml_bands(
    file.path(run_dir, "cftfrac.nc"),
    "CFTfrac",
    bands,
    years,
    first_year
  )
  data.table::setnames(frac, "value", "cft_frac")
  m <- merge(npp, frac, by = c("lon", "lat", "year", "band"))
  out <- m[,
    .(grass_npp_gc_m2 = sum(value * cft_frac, na.rm = TRUE)),
    by = .(lon, lat, year)
  ]
  out[, cell_area_ha := .cell_area_ha_lat(lat)]
  tibble::as_tibble(out[grass_npp_gc_m2 > 0])
}

# Read named PFT bands of one LPJmL output variable for the requested years,
# returning a long data.table (lon, lat, year, band, value).
.read_lpjml_bands <- function(path, var_name, band_names, years, first_year) {
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  .check_lpjml_band_dims(nc, var_name)
  pft <- as.character(ncdf4::ncvar_get(nc, "NamePFT"))
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  band_idx <- match(band_names, pft)
  if (anyNA(band_idx)) {
    cli::cli_abort(
      "Band(s) not in {.file {path}}: {band_names[is.na(band_idx)]}."
    )
  }
  # bef4be1c made `first_year` default to NULL so a run's start year is read
  # from the file rather than assumed to be 1901, but this reader was left
  # passing the NULL straight through. `.clip_run_years()` then evaluated
  # `NULL + seq_len(n_time) - 1L`, which is `numeric(0)`, so EVERY requested
  # year was "outside coverage": the warning printed the coverage as Inf-Inf
  # and the read returned zero rows, silently, for any caller that did not
  # pass the year explicitly. Resolve it here, as the other LPJmL readers do.
  first_year <- .lpjml_resolve_first_year(nc, first_year, basename(path))
  years <- .clip_run_years(years, first_year, nc$dim[["time"]]$len, path)
  if (length(years) == 0) {
    return(.empty_lpjml_bands())
  }
  combos <- tidyr::expand_grid(b = seq_along(band_names), y = seq_along(years))
  rows <- purrr::pmap(combos, function(b, y) {
    slab <- ncdf4::ncvar_get(
      nc,
      var_name,
      start = c(1L, 1L, band_idx[b], years[y] - first_year + 1L),
      count = c(length(lon), length(lat), 1L, 1L)
    )
    data.table::data.table(
      lon = rep(lon, times = length(lat)),
      lat = rep(lat, each = length(lon)),
      year = years[y],
      band = band_names[b],
      value = as.vector(slab)
    )
  })
  data.table::rbindlist(rows)
}

# Slab indexing below is positional. Equal-sized axes can swap cell values
# without changing totals, so establish their names and order before reading.
.check_lpjml_band_dims <- function(nc, var_name) {
  dims <- vapply(nc$var[[var_name]]$dim, `[[`, character(1), "name")
  expected <- c("lon", "lat", "pft", "time")
  if (!identical(dims, expected)) {
    cli::cli_abort(
      c(
        "LPJmL variable {.val {var_name}} has unsupported dimensions.",
        i = "Expected {.val {expected}} in that order; found {.val {dims}}."
      ),
      class = "whep_lpjml_band_dimensions"
    )
  }
}

# Axis-order guard shared by the hydrology and all-PFT NPP readers (#1643).
# Both read positionally as [lon, lat, (band,) time]; the band axis may carry
# any name (pft, npft, layer, ...) but lon/lat/time must be named and ordered
# as the decoders assume. `n_dims` lists the accepted ranks (3 = no band axis).
.check_lpjml_axes <- function(nc, var_name, n_dims = c(3L, 4L)) {
  dims <- vapply(nc$var[[var_name]]$dim, `[[`, character(1), "name")
  n <- length(dims)
  band <- if (n == 4L) dims[[3]] else character()
  ok <- n %in%
    n_dims &&
    identical(dims[c(1L, 2L, n)], c("lon", "lat", "time")) &&
    !any(band %in% c("lon", "lat", "time"))
  if (!ok) {
    cli::cli_abort(
      c(
        "LPJmL variable {.val {var_name}} has unsupported dimensions.",
        i = "Expected lon, lat, then (for per-band cubes) a band axis, then
             time, in that order; found {.val {dims}}."
      ),
      class = "whep_lpjml_band_dimensions"
    )
  }
  invisible(dims)
}

# Restrict requested years to the run's output time axis, warning about (and
# skipping) any outside it, so an out-of-coverage year does not abort the read
# with an out-of-bounds index. Skipped years simply carry no LPJmL grass.
.clip_run_years <- function(years, first_year, n_time, path) {
  avail <- first_year + seq_len(n_time) - 1L
  dropped <- setdiff(years, avail)
  if (length(dropped) > 0) {
    n <- length(dropped)
    cli::cli_warn(c(
      "{n} requested year{?s} fall outside the run's coverage
       ({min(avail)}-{max(avail)}) in {.file {basename(path)}} and are skipped.",
      i = "Cells in {cli::qty(n)}{?that year/those years} carry no LPJmL grass."
    ))
  }
  intersect(years, avail)
}

.empty_lpjml_bands <- function() {
  data.table::data.table(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    band = character(),
    value = numeric()
  )
}

# Toy fixture for the runnable example (sampled from a real read-back).
.example_grass_avail_lpjml <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~grass_npp_gc_m2, ~grass_avail_dm_t_ha, ~grass_avail_dm_t,
    9.25, 47.75, 2000L, 612.4, 6.258, 16980,
    -55.25, -12.25, 2000L, 488.1, 4.988, 15640,
    35.75, -1.25, 2000L, 421.7, 4.310, 13110
  )
}

# Toy fixture for the runnable example (sampled from a real read-back).
.example_grass_productivity <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~grass_npp,
    9.25, 47.75, 2000L, 412.7,
    35.75, -1.25, 2000L, 631.4,
    -55.25, -12.25, 2000L, 348.9
  )
}
