# CRU TS 4.09 monthly climate NetCDF reader.
#
# CONFIRMED CRU FACTS (file inspected; do not re-guess):
# - Dir from Sys.getenv("WHEP_CRU_DIR") (aborts if unset; never hardcode the
#   absolute path). Files are
#   cru_ts4.09.1901.2024.<var>.dat.nc for var in tmp, tmn, tmx, pre, pet, vap,
#   cld, wet, dtr, frs (the 4.09 set, coverage to 2024).
# - Grid: lon[720] -179.75..179.75, lat[360] -89.75..89.75 (global 0.5 deg).
#   time: "days since 1900-1-1", length 1488 = 124 years x 12 months
#   (1901-2024), mid-month stamps. Decode with as.Date(., "1900-01-01").
# - Units DIFFER per variable and are reported, not converted: tmp = degrees
#   Celsius, pre = mm/month, pet = mm/day. The tmp/pre files carry extra vars
#   (stn, mae, maea) so the requested named var must be selected explicitly.
# - _FillValue (~9.97e36) marks ocean cells; only finite land cells are kept.

#' Read a CRU TS 4.09 monthly climate variable into a tidy tibble.
#'
#' @description
#' Reads one monthly variable of the CRU TS 4.09 high-resolution gridded
#' climate dataset (1901-2024, global 0.5 degree) from its NetCDF file and
#' returns it in tidy long form, one row per land cell-month. Requested years
#' are sliced at read time so the full grid is never materialised, and ocean
#' fill cells are dropped. Values are returned in the file's native units (not
#' converted): `tmp`/`tmn`/`tmx`/`dtr` in degrees Celsius, `pre` in mm/month,
#' `pet` in mm/day, `vap` in hPa, `cld` in percent, `wet` and `frs` in days.
#'
#' @param var Variable name, one of `"tmp"`, `"pet"`, `"pre"`, `"tmn"`,
#'   `"tmx"`, `"vap"`, `"cld"`, `"wet"`, `"dtr"` or `"frs"`.
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   keeps every year present in the file.
#' @param cru_dir Path to the CRU TS NetCDF directory. Defaults to
#'   `Sys.getenv("WHEP_CRU_DIR")`; aborts when neither is set.
#' @param data Optional pre-read tibble (`lon`, `lat`, `year`, `month`,
#'   `value`) used in place of reading NetCDF, for testing.
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble with columns `lon`, `lat`, `year`, `month`, `value` (native
#'   units) and `var` (the requested variable name).
#' @source CRU TS 4.09 (Climatic Research Unit, University of East Anglia;
#'   Harris, Osborn & Jones 2020, Scientific Data,
#'   \doi{10.1038/s41597-020-0453-3}).
#' @export
#' @examples
#' read_cru_climate(example = TRUE)
read_cru_climate <- function(
  var = c(
    "tmp",
    "pet",
    "pre",
    "tmn",
    "tmx",
    "vap",
    "cld",
    "wet",
    "dtr",
    "frs"
  ),
  years = NULL,
  cru_dir = NULL,
  data = NULL,
  example = FALSE
) {
  if (!rlang::is_bool(example)) {
    cli::cli_abort("{.arg example} must be {.code TRUE} or {.code FALSE}.")
  }
  if (example) {
    return(.example_cru_climate())
  }
  var <- rlang::arg_match(var)
  years <- .cru_validate_years(years)
  if (!is.null(data)) {
    if (!is.data.frame(data)) {
      cli::cli_abort("{.arg data} must be a data frame or {.code NULL}.")
    }
    .check_columns(data, c("lon", "lat", "year", "month", "value"), "data")
  }
  long <- data %||% .cru_read_var(var, .resolve_cru_dir(cru_dir), years)
  long <- .cru_as_tibble(long)
  long <- .filter_years_if_present(long, years)
  long[["var"]] <- rep(var, nrow(long))
  whep_carry_access(long, data)
}

# Coerce a data.frame / data.table / grouped_df to a plain tibble without
# leaking data.table's `.internal.selfref` while carrying restricted access.
.cru_as_tibble <- function(x) {
  out <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
  whep_carry_access(out, x)
}

# Validate optional calendar-year filter, rejecting non-numeric, non-finite,
# fractional, or out-of-range values instead of silently truncating/warning.
.cru_validate_years <- function(years) {
  if (is.null(years)) {
    return(NULL)
  }
  bad <- !is.numeric(years) ||
    any(!is.finite(years)) ||
    any(years != trunc(years)) ||
    any(abs(years) > .Machine$integer.max)
  if (bad) {
    cli::cli_abort(
      "{.arg years} must be {.code NULL} or finite integer calendar years."
    )
  }
  as.integer(years)
}

# Resolve the CRU directory from the argument, else the environment variable.
.resolve_cru_dir <- function(cru_dir) {
  if (!is.null(cru_dir) && (!is.character(cru_dir) || length(cru_dir) != 1L)) {
    cli::cli_abort(
      "{.arg cru_dir} must be {.code NULL} or a single directory path."
    )
  }
  .resolve_whep_path(
    cru_dir,
    "WHEP_CRU_DIR",
    label = "CRU climate directory",
    arg = "cru_dir"
  )
}

# On-disk path for one CRU variable. Matches any CRU TS version / year span
# (e.g. cru_ts4.07.1901.2022, cru_ts4.09.1901.2024) rather than hardcoding one,
# so the reader is robust to the CRU release available on disk.
.cru_file <- function(var, cru_dir) {
  if (!rlang::is_string(var) || !nzchar(var)) {
    cli::cli_abort("{.arg var} must be a single non-empty character string.")
  }
  if (!rlang::is_string(cru_dir) || !nzchar(cru_dir)) {
    cli::cli_abort("{.arg cru_dir} must be a single non-empty directory path.")
  }
  if (file.exists(cru_dir) && !dir.exists(cru_dir)) {
    cli::cli_abort(
      "{.arg cru_dir} must be a directory, not a file: {.file {cru_dir}}."
    )
  }
  esc_var <- gsub("([][{}()+*^$.|\\\\?])", "\\\\\\1", var)
  pattern <- paste0("^cru_ts.*\\.", esc_var, "\\.dat\\.nc$")
  hits <- list.files(cru_dir, pattern = pattern, full.names = TRUE)
  hits <- hits[!dir.exists(hits)]
  if (length(hits) == 0L) {
    cli::cli_abort(c(
      "No CRU file for variable {.val {var}} in {.file {cru_dir}}.",
      i = paste0(
        "Expected a file like {.file ",
        "{paste0('cru_ts<version>.<years>.', var, '.dat.nc')}",
        "}."
      ),
      i = paste(
        "Run {.file inst/scripts/download/download_climate.R}: it skips",
        "the files already present and fetches only the missing ones."
      )
    ))
  }
  # If several CRU releases are present for a variable (e.g. 4.07 and 4.09),
  # use the newest: the version/year span sorts lexicographically, so the last
  # sorted path is the most recent release.
  utils::tail(sort(hits), 1L)
}

# Read one CRU variable for the requested years, slicing the time dimension at
# read time and dropping ocean fill cells. Returns a long tibble.
.cru_read_var <- function(var, cru_dir, years) {
  rlang::check_installed("ncdf4")
  years <- .cru_validate_years(years)
  path <- .cru_file(var, cru_dir)
  if (!file.exists(path) || dir.exists(path)) {
    cli::cli_abort("CRU climate file not found: {.file {path}}.")
  }
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  .cru_check_nc(nc, var, path)
  lon <- as.numeric(ncdf4::ncvar_get(nc, "lon"))
  lat <- as.numeric(ncdf4::ncvar_get(nc, "lat"))
  stamps <- .cru_time_stamps(nc)
  keep <- .cru_keep_indices(stamps$year, years)
  if (length(keep) == 0L) {
    return(tibble::tibble(
      lon = double(),
      lat = double(),
      year = integer(),
      month = integer(),
      value = double()
    ))
  }
  parts <- purrr::map(keep, function(ti) {
    .cru_slice_to_long(nc, var, lon, lat, ti, stamps$year[ti], stamps$month[ti])
  })
  .cru_as_tibble(data.table::rbindlist(parts))
}

# Verify the CRU NetCDF carries the expected (lon, lat, time) structure.
.cru_check_nc <- function(nc, var, path) {
  miss_dims <- setdiff(c("lon", "lat", "time"), names(nc$dim))
  if (length(miss_dims) > 0L) {
    cli::cli_abort(
      "CRU file {.file {path}} is missing dimension{?s} {.field {miss_dims}}."
    )
  }
  if (!var %in% names(nc$var)) {
    cli::cli_abort(
      "CRU file {.file {path}} does not contain variable {.val {var}}."
    )
  }
  v_dims <- vapply(nc$var[[var]]$dim, \(d) d$name, character(1L))
  if (!identical(v_dims, c("lon", "lat", "time"))) {
    cli::cli_abort(c(
      "Variable {.val {var}} in {.file {path}} has unexpected dimensions.",
      x = "Found ({.field {v_dims}}); expected ({.field lon}, {.field lat},
           {.field time})."
    ))
  }
  invisible(nc)
}

# Decode the monthly time axis ("days since YYYY-M-D") into calendar year and
# month vectors, one per time step.
.cru_time_stamps <- function(nc) {
  tdim <- nc$dim[["time"]]
  if (is.null(tdim)) {
    cli::cli_abort("CRU NetCDF file is missing the {.field time} dimension.")
  }
  vals <- tdim$vals
  if (length(vals) == 0L) {
    return(list(year = integer(), month = integer()))
  }
  if (!is.numeric(vals) || any(!is.finite(vals))) {
    cli::cli_abort(
      "CRU NetCDF {.field time} axis contains non-finite values."
    )
  }
  origin <- .cru_time_origin(tdim$units)
  dates <- as.Date(vals, origin = origin)
  list(
    year = as.integer(format(dates, "%Y")),
    month = as.integer(format(dates, "%m"))
  )
}

# Parse the reference date from CF-style "days since YYYY-M-D" units.
.cru_time_origin <- function(units) {
  if (is.null(units) || !nzchar(trimws(units))) {
    return("1900-01-01")
  }
  m <- stringr::str_match(
    trimws(units),
    "^days\\s+since\\s+(\\d{4}-\\d{1,2}-\\d{1,2})(?:[T\\s].*)?$"
  )
  origin <- m[1L, 2L]
  parsed <- if (!is.na(origin)) {
    tryCatch(as.Date(origin), error = \(e) as.Date(NA))
  } else {
    as.Date(NA)
  }
  if (is.na(parsed)) {
    cli::cli_abort(c(
      "Unsupported CRU {.field time} axis units: {.val {units}}.",
      i = "Expected {.val days since YYYY-MM-DD}."
    ))
  }
  format(parsed, "%Y-%m-%d")
}

# Time-step indices to read: all of them, or only those in the requested years.
.cru_keep_indices <- function(stamp_years, years) {
  years <- .cru_validate_years(years)
  if (is.null(years)) {
    seq_along(stamp_years)
  } else {
    which(stamp_years %in% years)
  }
}

# Read a single month slab and reshape it into a long data.table of finite
# (land) cells: lon, lat, year, month, value.
.cru_slice_to_long <- function(nc, var, lon, lat, time_index, year, month) {
  lon <- as.numeric(lon)
  lat <- as.numeric(lat)
  year <- as.integer(year)
  month <- as.integer(month)
  n_lon <- length(lon)
  n_lat <- length(lat)
  if (n_lon == 0L || n_lat == 0L) {
    return(data.table::data.table(
      lon = double(),
      lat = double(),
      year = integer(),
      month = integer(),
      value = double()
    ))
  }
  slab <- ncdf4::ncvar_get(
    nc,
    var,
    start = c(1L, 1L, time_index),
    count = c(n_lon, n_lat, 1L)
  )
  v <- as.double(as.vector(slab))
  keep <- which(is.finite(v))
  n_keep <- length(keep)
  if (n_keep == 0L) {
    return(data.table::data.table(
      lon = double(),
      lat = double(),
      year = integer(),
      month = integer(),
      value = double()
    ))
  }
  lon_i <- ((keep - 1L) %% n_lon) + 1L
  lat_i <- ((keep - 1L) %/% n_lon) + 1L
  data.table::setDT(list(
    lon = lon[lon_i],
    lat = lat[lat_i],
    year = rep.int(year, n_keep),
    month = rep.int(month, n_keep),
    value = v[keep]
  ))
}
