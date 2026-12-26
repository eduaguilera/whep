# Cropland soil cover from LPJmL's crop calendar (Module B). Read separately
# from the hydrology cube because sdate/hdate are annual per-CFT day-of-year
# outputs, not monthly water variables.

#' Read monthly cropland soil cover from an LPJmL run's crop calendar.
#'
#' @description
#' Per-cell, per-month share of a cell's cropped area that is under a growing
#' crop, derived from LPJmL's sowing (`sdate.nc`) and harvest (`hdate.nc`)
#' dates and area-weighted by `cftfrac.nc`. Supply the result as
#' `data$cropland_cover` to [build_carbon_balance()] to place the cropland
#' soil-cover season where the crops actually are.
#'
#' @section Why the temperature proxy is not good enough:
#' Without a calendar, [soc_soil_cover_curve] is anchored to each cell-year's
#' warmest month as a stand-in for peak canopy. Measured against this run at
#' 2010 over 18,548 cropland cells, the real area-weighted crop mid-season
#' falls in the warmest month in only **5.2%** of them, within one month in
#' 22.6%, and **three or more months away in 51.0%** (median absolute offset
#' three months). Winter cereals, Mediterranean systems and irrigated
#' dry-season crops all grow away from the temperature peak, so the proxy puts
#' modelled full canopy over real fallow and modelled bare soil over the real
#' crop. It is a timing error rather than a level one: the curve's annual mean
#' cover is 0.254 against the calendar's 0.343.
#'
#' @section What the calendar does not cover:
#' `sdate`/`hdate` carry 24 bands - the twelve named crops, rainfed and
#' irrigated - while `cftfrac` carries 32. The `others` and managed-grassland
#' bands have no calendar, which is **1.2% of cropped area**; cells are
#' returned with the cover of the area that does have one, and a cell whose
#' cropped area is entirely `others` yields no row rather than a guess.
#'
#' Band mapping is by NAME, never by index: only 12 of the 24 line up, because
#' `sdate` band 13 is `"irrigated temperate cereals"` where `cftfrac` band 13
#' is `"rainfed others"`.
#'
#' @param run_dir Path to the LPJmL run output directory. `NULL` (default)
#'   uses `WHEP_LPJML_RUN_DIR`.
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) keeps every year the files cover.
#' @param first_year Calendar year of the files' first time step. `NULL`
#'   (default) reads it from the file's own `time` axis.
#' @param by `"cropland"` (default) pools every calendar band into one cover
#'   per cell and month. `"regime"` keeps the rainfed and the irrigated bands
#'   apart -- a band is irrigated when its name starts with `irrigated` --
#'   and adds `regime` and `cropped_frac`, the regime's share of the cell, so
#'   a consumer can pool the two back by area. Rainfed and irrigated stands
#'   of one crop sow and harvest on different dates; the per-regime layer is
#'   what the herbaceous rainfed and irrigated crop groups of
#'   [build_carbon_balance()]
#'   (`crop_groups = list(method = "rotation_groups")`)
#'   read, each from its own bands, while plain cropland reads the pool.
#' @param example If `TRUE`, return a small fixture instead of reading a run.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `year`, `month` and `cropland_cover`
#'   (a fraction in 0-1); with `by = "regime"`, also `regime` (`"rainfed"` or
#'   `"irrigated"`) and `cropped_frac`, and up to two rows per cell-month.
#' @source Schaphoff, S. et al. (2018). LPJmL4 - a dynamic global vegetation
#'   model with managed land - Part 1: Model description. *Geoscientific Model
#'   Development*, 11, 1343-1375. \doi{10.5194/gmd-11-1343-2018}.
#' @export
#' @examples
#' read_lpjml_crop_cover(example = TRUE)
read_lpjml_crop_cover <- function(
  run_dir = NULL,
  years = NULL,
  first_year = NULL,
  by = c("cropland", "regime"),
  example = FALSE
) {
  by <- rlang::arg_match(by)
  if (isTRUE(example)) {
    return(.example_lpjml_crop_cover(by))
  }
  rlang::check_installed("ncdf4")
  years <- .crop_check_years(years)
  first_year <- .crop_check_first_year(first_year)
  dir <- .resolve_run_dir(.crop_check_dir(run_dir))
  paths <- .crop_cover_paths(dir)
  nc <- list()
  on.exit(purrr::walk(nc, ncdf4::nc_close), add = TRUE)
  for (nm in names(paths)) {
    nc[[nm]] <- ncdf4::nc_open(paths[[nm]])
  }
  first_year <- .crop_resolve_first_year(nc, first_year)
  .crop_cover_build(nc, years, first_year, by)
}

# All three files or none: the cover is an area-weighted mean over crops, so
# the calendar without the stand fractions cannot be weighted.
.crop_cover_paths <- function(dir) {
  files <- c(sdate = "sdate.nc", hdate = "hdate.nc", cftfrac = "cftfrac.nc")
  paths <- file.path(dir, files)
  names(paths) <- names(files)
  absent <- unname(files[!file.exists(paths) | dir.exists(paths)])
  if (length(absent) > 0L) {
    cli::cli_abort(c(
      "Crop-calendar inputs not found in {.path {dir}}: {.file {absent}}.",
      i = "{.val sdate} and {.val hdate} were first written on 2026-08-27;
           no earlier run carries a crop calendar."
    ))
  }
  paths
}

.crop_cover_build <- function(nc, years, first_year, by = "cropland") {
  by <- rlang::arg_match(by, c("cropland", "regime"))
  years <- .crop_check_years(years)
  first_year <- .crop_check_first_year(first_year)
  cal_bands <- .lpjml_band_names(nc$sdate)
  cft_bands <- .lpjml_band_names(nc$cftfrac)
  hdate_bands <- .lpjml_band_names(nc$hdate)
  if (anyDuplicated(cal_bands) > 0L) {
    cli::cli_abort(
      "Crop-calendar {.file sdate.nc} contains duplicate band name{?s}:
       {.val {unique(cal_bands[duplicated(cal_bands)])}}."
    )
  }
  band <- match(cal_bands, cft_bands)
  if (anyNA(band)) {
    cli::cli_abort(c(
      "Crop-calendar band{?s} absent from {.file cftfrac.nc}:
       {.val {cal_bands[is.na(band)]}}.",
      i = "Bands are matched by name; only 12 of 24 align by index."
    ))
  }
  hdate_band <- match(cal_bands, hdate_bands)
  if (anyNA(hdate_band)) {
    cli::cli_abort(c(
      "Crop-calendar band{?s} absent from {.file hdate.nc}:
       {.val {cal_bands[is.na(hdate_band)]}}.",
      i = "Bands are matched by name across {.file sdate.nc} and
           {.file hdate.nc}."
    ))
  }
  group <- .crop_band_groups(cal_bands, by)
  if (length(cal_bands) == 0L) {
    return(.crop_cover_empty(by))
  }
  rlang::check_installed("ncdf4")
  grid <- .crop_check_nc_grid(nc)
  lon <- grid$lon
  lat <- grid$lat
  years_dedup <- if (is.null(years)) NULL else unique(years)
  keep <- .fpc_year_index(years_dedup, first_year, nc$sdate$dim$time$len)
  if (length(keep) == 0L || length(lon) == 0L || length(lat) == 0L) {
    return(.crop_cover_empty(by))
  }
  .crop_check_time_len(nc, keep, first_year)
  purrr::list_rbind(purrr::map(keep, \(i) {
    .crop_cover_year(
      nc,
      band,
      group,
      i,
      first_year + i - 1L,
      lon,
      lat,
      by,
      hdate_band = hdate_band
    )
  }))
}

# The accumulation group of each calendar band. Per regime, both regimes must
# be found (whep#1034): the rule below is "irrigated or not", so a run whose
# irrigated stands are spelled any other way puts every band in "rainfed". The
# per-regime read then carries no irrigated row at all, the carbon balance keeps
# irrigated cropland on the curve, and the "rainfed" cover is really the pool of
# both -- while the pooled-versus-regime identity still holds exactly, because
# a pool of one regime is that regime. LPJmL writes both stands for every crop,
# so a real calendar always carries both.
.crop_band_groups <- function(cal_bands, by) {
  if (by != "regime") {
    return(rep("cropland", length(cal_bands)))
  }
  if (length(cal_bands) == 0L) {
    cli::cli_abort(
      c(
        "Labels {.val {c('irrigated', 'rainfed')}} are not in the
         {.field regime} vocabulary.",
        i = "{.file sdate.nc} carries no calendar bands."
      ),
      class = c("whep_absent_label", "whep_absent_input")
    )
  }
  group <- .crop_band_regime(cal_bands)
  shown <- utils::head(cal_bands, 4L)
  shown_line <- .crop_escape_cli(
    cli::format_inline("Its bands begin {.val {shown}}.")
  )
  check_labels_supplied(
    tibble::tibble(regime = group),
    "regime",
    c("irrigated", "rainfed"),
    details = c(
      i = "Calendar bands are assigned a regime by an {.val irrigated} name
           prefix. Check the {.field NamePFT} spelling of this run's
           {.file sdate.nc}.",
      i = shown_line
    )
  )
  group
}

# The irrigation regime of a calendar band, from its name: LPJmL names the
# irrigated stands "irrigated <crop>" and the rainfed ones "rainfed <crop>"
# (older runs drop the rainfed prefix, so the rule is "irrigated or not").
.crop_band_regime <- function(band_names) {
  dplyr::if_else(
    stringr::str_starts(band_names, "irrigated"),
    "irrigated",
    "rainfed"
  )
}

# Band names of a per-CFT output.
.lpjml_band_names <- function(nc) {
  rlang::check_installed("ncdf4")
  if (!"NamePFT" %in% names(nc$var)) {
    cli::cli_abort(
      "LPJmL NetCDF file is missing the {.field NamePFT} variable."
    )
  }
  trimws(as.character(ncdf4::ncvar_get(nc, "NamePFT")))
}

# One year: accumulate covered and cropped area over the calendar's bands,
# then divide. Kept as a matrix accumulation rather than a long join because
# a 720 x 277 x 24 x 12 long table is 55 million rows before the reduction.
.crop_cover_year <- function(
  nc,
  band,
  group,
  index,
  year,
  lon,
  lat,
  by,
  hdate_band = NULL
) {
  n <- c(length(lon), length(lat))
  slab <- .crop_cover_slab(nc, index, n, hdate_band = hdate_band)
  acc <- .crop_cover_accumulate(slab, band, group, n)
  .crop_cover_rows(acc, year, lon, lat, by)
}

# A reader of one band of one year from the three open files, so the
# accumulation below can be driven by in-memory arrays in a test.
.crop_cover_slab <- function(nc, index, n, hdate_band = NULL) {
  rlang::check_installed("ncdf4")
  vars <- c(cftfrac = "CFTfrac", sdate = "sdate", hdate = "hdate")
  function(file, b) {
    band_idx <- if (identical(file, "hdate") && !is.null(hdate_band)) {
      hdate_band[[b]]
    } else {
      b
    }
    raw <- ncdf4::ncvar_get(
      nc[[file]],
      vars[[file]],
      c(1L, 1L, band_idx, index),
      c(n[1], n[2], 1L, 1L),
      collapse_degen = FALSE
    )
    matrix(as.numeric(raw), nrow = n[1], ncol = n[2])
  }
}

# Covered and cropped area per group of bands (one group when pooled, one per
# irrigation regime otherwise). `slab(file, b)` returns the n[1] x n[2] grid
# of band `b` of `file`; `band[b]` is the cftfrac band the b-th calendar band
# maps to, matched by name upstream.
.crop_cover_accumulate <- function(slab, band, group, n) {
  groups <- rlang::set_names(unique(group))
  covered <- purrr::map(groups, \(g) array(0, c(n[1], n[2], 12L)))
  cropped <- purrr::map(groups, \(g) array(0, n))
  for (b in seq_along(band)) {
    g <- group[b]
    area <- matrix(as.numeric(slab("cftfrac", band[b])), n[1], n[2])
    area[!is.finite(area) | area < 0] <- 0
    sow <- matrix(as.numeric(slab("sdate", b)), n[1], n[2])
    harvest <- matrix(as.numeric(slab("hdate", b)), n[1], n[2])
    live <- is.finite(sow) & is.finite(harvest) & sow > 0 & harvest > 0
    cropped[[g]] <- cropped[[g]] + area
    for (m in seq_len(12L)) {
      inside <- .crop_month_inside(sow, harvest, m)
      covered[[g]][,, m] <- covered[[g]][,, m] + area * (live & inside)
    }
  }
  list(covered = covered, cropped = cropped)
}

# Long rows from the accumulation: cover = covered / cropped, cells with no
# cropped area dropped. Pooled output keeps the historical five columns; the
# per-regime output adds `regime` and `cropped_frac` (the regime's share of
# the cell) so a consumer can pool the regimes back by area.
.crop_cover_rows <- function(acc, year, lon, lat, by) {
  n <- c(length(lon), length(lat))
  if (length(acc$cropped) == 0L || n[1] == 0L || n[2] == 0L) {
    return(.crop_cover_empty(by))
  }
  rows <- purrr::list_rbind(purrr::map(names(acc$cropped), \(g) {
    purrr::list_rbind(purrr::map(seq_len(12L), \(m) {
      tibble::tibble(
        lon = rep(lon, times = n[2]),
        lat = rep(lat, each = n[1]),
        year = as.integer(year),
        month = as.integer(m),
        regime = g,
        cropped = as.vector(acc$cropped[[g]]),
        cropland_cover = as.vector(acc$covered[[g]][,, m])
      )
    }))
  })) |>
    dplyr::filter(.data$cropped > 0) |>
    dplyr::mutate(cropland_cover = .data$cropland_cover / .data$cropped)
  if (by == "regime") {
    dplyr::rename(rows, cropped_frac = "cropped")
  } else {
    dplyr::select(rows, -"regime", -"cropped")
  }
}

.crop_cover_empty <- function(by = "cropland") {
  if (identical(by, "regime")) {
    tibble::tibble(
      lon = double(),
      lat = double(),
      year = integer(),
      month = integer(),
      regime = character(),
      cropped_frac = double(),
      cropland_cover = double()
    )
  } else {
    tibble::tibble(
      lon = double(),
      lat = double(),
      year = integer(),
      month = integer(),
      cropland_cover = double()
    )
  }
}

.crop_check_dir <- function(run_dir) {
  if (is.null(run_dir)) {
    return(NULL)
  }
  if (!is.character(run_dir) || length(run_dir) != 1L || is.na(run_dir)) {
    cli::cli_abort(
      "{.arg run_dir} must be a single non-missing directory path or
       {.code NULL}."
    )
  }
  run_dir
}

.crop_check_years <- function(years) {
  if (is.null(years)) {
    return(NULL)
  }
  if (
    !is.numeric(years) ||
      is.logical(years) ||
      any(!is.finite(years)) ||
      any(years != trunc(years)) ||
      any(abs(years) > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "{.arg years} must be a vector of finite whole-number calendar years."
    )
  }
  as.integer(years)
}

.crop_check_first_year <- function(first_year) {
  if (is.null(first_year)) {
    return(NULL)
  }
  if (
    !is.numeric(first_year) ||
      is.logical(first_year) ||
      length(first_year) != 1L ||
      !is.finite(first_year) ||
      first_year != trunc(first_year) ||
      abs(first_year) > .Machine$integer.max
  ) {
    cli::cli_abort(
      "{.arg first_year} must be a single finite whole-number calendar year."
    )
  }
  as.integer(first_year)
}

.crop_resolve_first_year <- function(nc, first_year) {
  if (!is.null(first_year)) {
    return(first_year)
  }
  fy_sdate <- .lpjml_resolve_first_year(nc$sdate, NULL, "sdate.nc")
  fy_hdate <- .lpjml_resolve_first_year(nc$hdate, NULL, "hdate.nc")
  fy_cft <- .lpjml_resolve_first_year(nc$cftfrac, NULL, "cftfrac.nc")
  if (!identical(fy_hdate, fy_sdate) || !identical(fy_cft, fy_sdate)) {
    cli::cli_abort(c(
      "Crop-calendar files do not start in the same calendar year.",
      i = "{.file sdate.nc} starts in {.val {fy_sdate}}, {.file hdate.nc} in
           {.val {fy_hdate}}, and {.file cftfrac.nc} in {.val {fy_cft}}."
    ))
  }
  fy_sdate
}

.crop_check_nc_grid <- function(nc) {
  vars <- c(sdate = "sdate", hdate = "hdate", cftfrac = "CFTfrac")
  for (nm in names(vars)) {
    v <- vars[[nm]]
    if (!v %in% names(nc[[nm]]$var)) {
      cli::cli_abort(
        "Variable {.val {v}} not found in {.file {paste0(nm, '.nc')}}."
      )
    }
    .check_lpjml_axes(nc[[nm]], v, n_dims = 4L)
  }
  lon <- as.numeric(ncdf4::ncvar_get(nc$sdate, "lon"))
  lat <- as.numeric(ncdf4::ncvar_get(nc$sdate, "lat"))
  for (nm in c("hdate", "cftfrac")) {
    lon_o <- as.numeric(ncdf4::ncvar_get(nc[[nm]], "lon"))
    lat_o <- as.numeric(ncdf4::ncvar_get(nc[[nm]], "lat"))
    same_lon <- length(lon_o) == length(lon) &&
      all(is.finite(lon_o)) &&
      isTRUE(all.equal(lon_o, lon, tolerance = 1e-6, check.attributes = FALSE))
    same_lat <- length(lat_o) == length(lat) &&
      all(is.finite(lat_o)) &&
      isTRUE(all.equal(lat_o, lat, tolerance = 1e-6, check.attributes = FALSE))
    if (!same_lon || !same_lat) {
      cli::cli_abort(c(
        "Crop-calendar grid mismatch between {.file sdate.nc} and
         {.file {paste0(nm, '.nc')}}.",
        i = "All three calendar inputs must share identical {.field lon} and
             {.field lat} coordinates."
      ))
    }
  }
  list(lon = lon, lat = lat)
}

.crop_check_time_len <- function(nc, keep, first_year) {
  need <- max(keep)
  for (nm in c("hdate", "cftfrac")) {
    steps <- nc[[nm]]$dim[["time"]]$len
    if (is.null(steps) || need > steps) {
      cli::cli_abort(c(
        "Requested years exceed {.file {paste0(nm, '.nc')}} time coverage.",
        i = "It holds {steps %||% 0L} step{?s} from {first_year}; need index
             {need}."
      ))
    }
  }
  invisible(NULL)
}

.crop_escape_cli <- function(x) {
  gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
}

# Is a month's mid-point inside the growing season?
#
# 41.7% of cells at 2010 have hdate < sdate because the crop is sown in one
# calendar year and harvested in the next, so the season wraps. Treating that
# as an empty interval would book every winter cereal as permanently bare.
# Written as logical algebra rather than with `if_else()`, which rejects a
# matrix condition: the real read passes 720 x 277 grids, while a vector of
# cells is what a unit test naturally supplies. Both work here.
.crop_month_inside <- function(sow, harvest, month) {
  day <- round((month - 0.5) * 365 / 12)
  wraps <- harvest < sow
  (!wraps & day >= sow & day <= harvest) |
    (wraps & (day >= sow | day <= harvest))
}

# Toy fixture: one cell, a summer crop covered May to September. Per regime,
# that summer crop is the rainfed stand on 30% of the cell and an irrigated
# winter crop (November to February) sits on 10%.
.example_lpjml_crop_cover <- function(by = "cropland") {
  pooled <- tibble::tibble(
    lon = 0.25,
    lat = 45.25,
    year = 2010L,
    month = 1:12,
    cropland_cover = c(0, 0, 0, 0, 1, 1, 1, 1, 1, 0, 0, 0)
  )
  if (by != "regime") {
    return(pooled)
  }
  dplyr::bind_rows(
    dplyr::mutate(pooled, regime = "rainfed", cropped_frac = 0.3),
    dplyr::mutate(
      pooled,
      regime = "irrigated",
      cropped_frac = 0.1,
      cropland_cover = c(1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1)
    )
  ) |>
    dplyr::relocate("regime", "cropped_frac", .after = "month")
}
