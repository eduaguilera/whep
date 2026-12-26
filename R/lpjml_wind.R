# Gridded monthly windspeed from the GSWP3-W5E5 forcing used to drive LPJmL.
#
# CONFIRMED FACTS (local file inspected; do not re-guess):
# - A single consolidated "wind_gswp3-w5e5_<span>_monthly.nc" holding
#   one variable wind[longitude,latitude,time], float,
#   _FillValue = -1.17549402418441e+38.
# - THE SPAN IN THAT NAME IS NOT STABLE, so it is resolved against the
#   directory rather than hardcoded (see .wind_file()). This reader used to
#   hardcode "wind_gswp3-w5e5_1901_2016_monthly.nc"; the registered
#   `lpjml-wind-isimip-1901-2019` pin ships "..._1901_2019_monthly.nc", and
#   fetch_isimip_wind.sh writes that name, so the hardcoded reader aborted with
#   a file-not-found on the only artefact it was meant to read (issue #1069).
# - longitude size 720 (degrees_east), latitude size 360 (degrees_north):
#   already WHEP's native 0.5-degree grid (geotransform
#   "-180 0.5 0 90 0 -0.5"), no fine-to-coarse aggregation needed.
# - The geotransform's row step is -0.5, i.e. the latitude coordinate
#   variable itself is north-to-south; read it directly with
#   ncdf4::ncvar_get() rather than assuming the order.
# - time units "days since 1970-1-1", standard Gregorian calendar, one step
#   per calendar month; convert with as.Date(time_vals, origin = "1970-01-01")
#   then extract year/month. The pinned base has 1428 steps, decoding to
#   exactly 1901-01 .. 2019-12 with no gap or duplicate (measured 2026-09-10).
#   The stamps are NOT all first-of-month -- the ISIMIP3a tail is mid-month --
#   so read year/month off the date, never off a step index.
# - The wind variable carries no "units" attribute in this file, because the
#   monthly means were written by terra, which dropped it. The unit is m/s,
#   and that is now VERIFIED rather than assumed: the ISIMIP2a source the
#   file is derived from declares wind:units = "m s-1" and
#   wind:standard_name = "wind_speed" (checked against every 1901-2016 chunk
#   at https://files.isimip.org/ISIMIP2a/InputData/climate_co2/climate/HistObs/GSWP3-W5E5/,
#   see issue #371). the fetch_isimip_wind.sh script under inst/scripts rebuilds the series from
#   those files and validation/lpjml_wind_provenance.R audits the pin against
#   them; run_lpjml.R declares the same unit as input.wind.unit = "m/s".
# - Local override dir is read from Sys.getenv("WHEP_WIND_DIR"); with none set
#   the `lpjml-wind-isimip-1901-2019` pin is used. Never hardcode an absolute
#   path in committed code.

#' Read gridded LPJmL-forcing windspeed onto WHEP's grid.
#'
#' @description
#' Reads the GSWP3-W5E5 monthly windspeed forcing used to drive LPJmL
#' (single consolidated NetCDF, already on WHEP's native 0.5-degree grid) and
#' returns it in tidy long form. The file's `wind` variable carries no
#' `units` attribute, because the monthly aggregation dropped it; the unit is
#' metres per second, taken from the ISIMIP2a GSWP3-W5E5 daily source the file
#' is derived from, which declares `units = "m s-1"` and `standard_name =
#' "wind_speed"`. That is why the output column is named `windspeed_ms`.
#'
#' The `windspeed_ms` column is named to match the MANNER driver column of
#' the same name, so the output feeds [calculate_nh3()] (`method = "manner"`
#' or `"manner_default"`, whose organic path requires `windspeed_ms`) after a
#' join onto the gridded N-input records; this reader is the package's only
#' source of that driver.
#'
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   reads every year present in the file (1901-2019 in the currently pinned
#'   base; the span is whatever the resolved file holds, not a fixed range).
#' @param wind_dir Path to the directory holding a
#'   `wind_gswp3-w5e5_<span>_monthly.nc`. The span in that filename is
#'   resolved against the directory rather than assumed, so an extended base
#'   reads without a code change. Defaults to `Sys.getenv("WHEP_WIND_DIR")`;
#'   when that is also unset, the registered `lpjml-wind-isimip-1901-2019`
#'   pin is read via [whep_read_file()].
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `year`, `month`, `windspeed_ms`.
#' @seealso [calculate_nh3()], which consumes `windspeed_ms`.
#' @export
#' @examples
#' read_lpjml_wind(example = TRUE)
read_lpjml_wind <- function(years = NULL, wind_dir = NULL, example = FALSE) {
  if (isTRUE(example)) {
    return(.example_lpjml_wind())
  }
  rlang::check_installed("ncdf4")
  years <- .wind_check_years(years)
  wind_dir <- .wind_check_dir(wind_dir)
  .read_wind_nc(.wind_path(wind_dir), years)
}

# ---- Private helpers --------------------------------------------------

# Path of the wind NetCDF. An explicit `wind_dir` or WHEP_WIND_DIR (a local
# override) wins; with neither, read the registered
# `lpjml-wind-isimip-1901-2019` pin, so the driver is obtainable without
# env-var setup (issue #1078).
.wind_path <- function(wind_dir) {
  wind_dir <- .wind_check_dir(wind_dir)
  resolved <- .resolve_whep_path(wind_dir, "WHEP_WIND_DIR", required = FALSE)
  if (!is.null(resolved)) {
    return(.wind_file(resolved))
  }
  whep_read_file("lpjml-wind-isimip-1901-2019", type = "nc")
}

# On-disk path of the consolidated monthly wind base, resolved from what the
# directory holds rather than from a hardcoded span. Same shape as .cru_file()
# for CRU releases: the artefact name carries a mutable year span, so match the
# stable part and abort naming the directory's actual contents when nothing
# matches, rather than reporting a file-not-found on a name that never existed.
#
# The pattern is the one download_climate.R's .download_wind_pins() and
# prepare_spatialize_all.R's .prepare_wind_input() already use for this same
# artefact. It deliberately excludes the ERA5 companion pin
# ("era5_wind_*.nc": a 0.25-degree grid, different variable) that download step
# places in the same directory, and the raw ISIMIP daily chunks
# ("wind_gswp3-w5e5_<start>_<end>.nc4": ".nc4", not ".nc").
.wind_file <- function(wind_dir) {
  if (!dir.exists(wind_dir)) {
    if (file.exists(wind_dir)) {
      cli::cli_abort(
        "LPJmL wind path is a file, not a directory: {.path {wind_dir}}."
      )
    }
    cli::cli_abort(
      "LPJmL wind directory does not exist: {.path {wind_dir}}."
    )
  }
  hits <- list.files(
    wind_dir,
    pattern = "^wind_gswp3.*\\.nc$",
    full.names = TRUE
  )
  hits <- hits[!dir.exists(hits)]
  if (length(hits) == 0L) {
    present <- list.files(wind_dir)
    cli::cli_abort(c(
      "No LPJmL wind forcing file in {.path {wind_dir}}.",
      i = "Expected a file like {.file wind_gswp3-w5e5_<span>_monthly.nc}.",
      i = if (length(present) > 0L) {
        "The directory contains: {.file {present}}."
      } else {
        "The directory is empty."
      }
    ))
  }
  # Several releases can sit side by side (the 1901-2016 base, the 1901-2019
  # one, the ERA5-spliced 1901-2023). Take the newest: version and year span
  # sort lexicographically, so the last sorted path is the longest series. For
  # a year that two of them share this cannot move a value -- the splice is a
  # `cdo mergetime` of the base plus an ERA5 tail, and the base years were
  # measured bit-identical between base and splice at 1901-01, 1960-07 and
  # 2019-12 (max |diff| = 0).
  utils::tail(sort(hits, method = "radix"), 1L)
}

# Read the consolidated windspeed NetCDF, slicing the time dimension to the
# requested years, and drop _FillValue cells.
.read_wind_nc <- function(path, years) {
  rlang::check_installed("ncdf4")
  years <- .wind_check_years(years)
  .wind_check_path(path)
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  .wind_check_nc(nc)
  origin <- .wind_time_origin(nc)
  time_vals <- as.numeric(ncdf4::ncvar_get(nc, "time"))
  if (length(time_vals) == 0L) {
    return(whep_carry_access(.wind_empty_tbl(), path))
  }
  if (any(!is.finite(time_vals))) {
    cli::cli_abort(
      "LPJmL wind forcing {.field time} axis contains non-finite values."
    )
  }
  lon <- as.numeric(ncdf4::ncvar_get(nc, "longitude"))
  lat <- as.numeric(ncdf4::ncvar_get(nc, "latitude"))
  time_dates <- as.Date(time_vals, origin = origin)
  time_idx <- .wind_time_index(time_dates, years)
  if (length(time_idx) == 0L || length(lon) == 0L || length(lat) == 0L) {
    return(whep_carry_access(.wind_empty_tbl(), path))
  }
  fill_att <- ncdf4::ncatt_get(nc, "wind", "_FillValue")
  fill_value <- if (isTRUE(fill_att$hasatt)) fill_att$value else NA_real_
  layers <- lapply(time_idx, function(ti) {
    .read_wind_month(nc, lon, lat, time_dates[ti], ti, fill_value)
  })
  dt <- data.table::rbindlist(layers)
  .wind_dt_to_tbl(dt) |> whep_carry_access(path)
}

# Map requested calendar years to time-axis indices; NULL keeps every step.
.wind_time_index <- function(time_dates, years) {
  if (is.null(years)) {
    seq_along(time_dates)
  } else {
    which(as.integer(format(time_dates, "%Y")) %in% years)
  }
}

# Read one native-grid monthly slab, dropping _FillValue and non-finite cells.
.read_wind_month <- function(nc, lon, lat, date, time_idx, fill_value) {
  slab <- ncdf4::ncvar_get(
    nc,
    "wind",
    start = c(1L, 1L, time_idx),
    count = c(-1L, -1L, 1L)
  )
  if (!is.null(fill_value) && length(fill_value) == 1L && !is.na(fill_value)) {
    slab[slab == fill_value] <- NA_real_
  }
  data.table::data.table(
    lon = rep(lon, times = length(lat)),
    lat = rep(lat, each = length(lon)),
    year = as.integer(format(date, "%Y")),
    month = as.integer(format(date, "%m")),
    windspeed_ms = as.vector(slab)
  ) |>
    (\(dt) dt[is.finite(windspeed_ms)])()
}

.wind_empty_tbl <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    year = integer(),
    month = integer(),
    windspeed_ms = double()
  )
}

.wind_dt_to_tbl <- function(dt) {
  tibble::new_tibble(.subset(dt, seq_along(dt)), nrow = nrow(dt))
}

.wind_check_dir <- function(wind_dir) {
  if (is.null(wind_dir)) {
    return(NULL)
  }
  if (!is.character(wind_dir) || length(wind_dir) != 1L || is.na(wind_dir)) {
    cli::cli_abort(
      "{.arg wind_dir} must be a single non-missing directory path or
       {.code NULL}."
    )
  }
  if (!nzchar(wind_dir)) {
    return(NULL)
  }
  wind_dir
}

.wind_check_path <- function(path) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path)
  ) {
    cli::cli_abort(
      "LPJmL wind forcing path must be a single non-empty file path."
    )
  }
  if (dir.exists(path)) {
    cli::cli_abort(
      "LPJmL wind forcing path is a directory, not a file: {.path {path}}."
    )
  }
  if (!file.exists(path)) {
    cli::cli_abort("LPJmL wind forcing file not found: {.file {path}}.")
  }
  invisible(path)
}

.wind_check_years <- function(years) {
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

.wind_check_nc <- function(nc) {
  if (!"wind" %in% names(nc$var)) {
    cli::cli_abort(
      "LPJmL wind forcing file is missing the {.val wind} variable."
    )
  }
  dims <- vapply(nc$var[["wind"]]$dim, `[[`, character(1L), "name")
  if (!identical(dims, c("longitude", "latitude", "time"))) {
    cli::cli_abort(c(
      "LPJmL wind variable {.val wind} has unsupported dimensions.",
      i = "Expected {.val {c('longitude', 'latitude', 'time')}};
           found {.val {dims}}."
    ))
  }
  invisible(dims)
}

.wind_time_origin <- function(nc) {
  units <- nc$dim[["time"]]$units %||% ""
  m <- stringr::str_match(
    units,
    "(?i)^\\s*days\\s+since\\s+(\\d{4})-(\\d{1,2})-(\\d{1,2})(?:$|\\s|T)"
  )
  if (is.na(m[1L, 1L])) {
    cli::cli_abort(c(
      "Unsupported LPJmL wind {.field time} units: {.val {units}}.",
      i = "Expected {.val days since YYYY-MM-DD}."
    ))
  }
  yr <- as.integer(m[1L, 2L])
  mo <- as.integer(m[1L, 3L])
  dy <- as.integer(m[1L, 4L])
  iso <- sprintf("%04d-%02d-%02d", yr, mo, dy)
  origin <- suppressWarnings(as.Date(iso, format = "%Y-%m-%d"))
  if (is.na(origin) || !identical(format(origin, "%Y-%m-%d"), iso)) {
    cli::cli_abort(
      "Invalid calendar origin in LPJmL wind {.field time} units:
       {.val {units}}."
    )
  }
  origin
}
