# Per-PFT annual carbon reader for the LPJmL run (net primary production and
# harvested carbon), used to build the grassland and natural-land soil carbon
# inputs (Module B, Task B2c-2).
#
# CONFIRMED LPJmL FACTS (run inspected; do not re-guess):
# - pft_npp.nc holds var "NPP" (gC/m2/yr) with dims [lon(720), lat(277),
#   npft, time] and a char var "NamePFT" (one name per band). time is ANNUAL,
#   "years since 1901-1-1" (index 1 = 1901); NOT the monthly hydrology axis.
#   The band COUNT is VERSION-DEPENDENT: 5.x wrote 43 (11 natural + 32 CFT),
#   6.x writes 46 (14 natural + 32 CFT). Never hardcode it, and never slice
#   natural PFTs by band position -- select by NAME against
#   .gn_natural_pfts(), which .gn_check_natural_pfts() guards.
# - pft_harvestc.nc holds var "harvestc" (gC/m2/yr) with dims [lon, lat,
#   npft(32), time(109)] and a DIFFERENT NamePFT (32 names, no natural PFTs).
#   Positional band indices differ between the two files, so callers must join
#   on the PFT NAME, never the band position.
# - The per-PFT values are PER STAND (gC per m2 of the PFT's own stand), not per
#   grid cell: verified empirically at year 2000 by reconstructing mnpp.nc's
#   annual total as natfrac*sum(natural pft NPP) + sum(cftfrac*cft NPP) (ratio
#   0.996-1.001 across sampled land cells; the naive all-band sum overshoots
#   2-20x). The per-stand value IS the per-hectare-of-that-land-use density used
#   by build_grass_natural_carbon_inputs().
# - Run dir from Sys.getenv("WHEP_LPJML_RUN_DIR"); never hardcode a path.

#' Read a per-PFT annual LPJmL carbon variable into a tidy tibble.
#'
#' @description
#' Reads one annual per-plant-functional-type (PFT) carbon output of a finished
#' LPJmL run, either net primary production (`"npp"`, from `pft_npp.nc`) or
#' harvested carbon (`"harvestc"`, from `pft_harvestc.nc`), and returns it in
#' tidy long form with the PFT name attached. Values are per-PFT-stand carbon
#' densities in grams of carbon per square metre per year. Requested years are
#' sliced at read time so the full cube is never materialised. The two files
#' index their PFT bands differently, so downstream code should join on
#' `name_pft`, never on the band position.
#'
#' @param var Logical variable name, `"npp"` (per-PFT net primary production)
#'   or `"harvestc"` (per-PFT harvested carbon).
#' @param years Optional integer vector of calendar years to keep. `NULL` keeps
#'   every year present in the file.
#' @param run_dir Path to the LPJmL run output directory. Defaults to
#'   `Sys.getenv("WHEP_LPJML_RUN_DIR")`.
#' @param first_year First calendar year of the run's annual time axis.
#'   `NULL` (default) reads it from the file's own `time` axis.
#' @param data Optional pre-read tibble (`lon`, `lat`, `year`, `npft`,
#'   `name_pft`, `value`) used in place of reading NetCDF, for testing.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#' @return A tibble with columns `lon`, `lat`, `year`, `npft` (band index),
#'   `name_pft` (PFT name) and `value` (gC/m2/yr).
#' @export
#' @examples
#' read_lpjml_npp(example = TRUE)
read_lpjml_npp <- function(
  var = c("npp", "harvestc"),
  years = NULL,
  run_dir = NULL,
  first_year = NULL,
  data = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_lpjml_npp())
  }
  var <- rlang::arg_match(var)
  years <- .npp_check_years(years)
  if (!is.null(data)) {
    long <- .npp_check_data(data)
    out <- .filter_years_if_present(long, years)
    return(whep_carry_access(out, data))
  }
  rlang::check_installed("ncdf4")
  first_year <- .npp_check_first_year(first_year)
  dir <- .resolve_run_dir(.npp_check_dir(run_dir))
  long <- .lpjml_npp_read_cube(var, dir, first_year, years)
  .filter_years_if_present(long, years)
}

# -- Private helpers ----------------------------------------------------------

# Logical variable name -> (file, in-file variable) for the per-PFT carbon
# outputs. NPP carries 43 bands in 5.x and 46 in 6.x; harvestc carries 32 in
# both (no natural PFTs), so the two files' band positions never correspond.
.lpjml_npp_var_map <- function() {
  tibble::tribble(
    ~var, ~file, ~netcdf_var,
    "npp", "pft_npp.nc", "NPP",
    "harvestc", "pft_harvestc.nc", "harvestc"
  )
}

# Read one per-PFT annual carbon variable for the requested years, slicing the
# annual time axis at read time and attaching the PFT names.
.lpjml_npp_read_cube <- function(var, run_dir, first_year, years) {
  rlang::check_installed("ncdf4")
  var <- rlang::arg_match(var, c("npp", "harvestc"))
  years <- .npp_check_years(years)
  first_year <- .npp_check_first_year(first_year)
  run_dir <- .npp_check_dir(run_dir)
  spec <- .lpjml_npp_var_map()[.lpjml_npp_var_map()$var == var, ]
  path <- file.path(run_dir, spec$file)
  if (!file.exists(path) || dir.exists(path)) {
    cli::cli_abort("LPJmL per-PFT carbon file not found: {.file {path}}.")
  }
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  names_pft <- .lpjml_npp_names(nc)
  first_year <- .lpjml_resolve_first_year(nc, first_year, spec$file)
  keep <- .lpjml_npp_keep_years(nc, first_year, years)
  if (length(keep) == 0L) {
    return(.npp_empty_tbl())
  }
  parts <- purrr::map(keep, function(ti) {
    .lpjml_npp_slice(nc, spec$netcdf_var, names_pft, first_year, ti)
  })
  .npp_to_tbl(data.table::rbindlist(parts))
}

# The PFT names for each band (a [len, npft] char array collapses to a vector).
.lpjml_npp_names <- function(nc) {
  rlang::check_installed("ncdf4")
  if (!"NamePFT" %in% names(nc$var)) {
    cli::cli_abort(
      "LPJmL per-PFT carbon file is missing the {.field NamePFT} variable."
    )
  }
  trimws(as.character(ncdf4::ncvar_get(nc, "NamePFT")))
}

# Annual time-step indices to read: all, or only the requested calendar years.
.lpjml_npp_keep_years <- function(nc, first_year, years) {
  years <- .npp_check_years(years)
  first_year <- .npp_check_first_year(first_year)
  n_time <- nc$dim[["time"]]$len
  if (is.null(n_time) || !is.numeric(n_time) || length(n_time) != 1L) {
    cli::cli_abort(
      "LPJmL per-PFT carbon file is missing a valid {.field time} dimension."
    )
  }
  n_time <- as.integer(n_time)
  if (n_time <= 0L) {
    return(integer(0L))
  }
  stamp_years <- first_year + seq_len(n_time) - 1L
  if (is.null(years)) {
    seq_len(n_time)
  } else {
    which(stamp_years %in% years)
  }
}

# Read one year's [lon, lat, npft] slab and reshape into a long data.table of
# lon, lat, year, npft, name_pft, value.
.lpjml_npp_slice <- function(
  nc,
  netcdf_var,
  names_pft,
  first_year,
  time_index
) {
  rlang::check_installed("ncdf4")
  .check_lpjml_axes(nc, netcdf_var, n_dims = 4L)
  first_year <- .npp_check_first_year(first_year)
  if (is.null(first_year)) {
    cli::cli_abort("{.arg first_year} must not be {.code NULL}.")
  }
  varsize <- nc$var[[netcdf_var]]$varsize
  n_pft <- length(names_pft)
  if (n_pft != varsize[[3L]]) {
    cli::cli_abort(c(
      "{.arg names_pft} length ({n_pft}) does not match the band dimension of
       {.val {netcdf_var}} ({varsize[[3L]]}).",
      i = "Check {.field NamePFT} against the variable's band axis."
    ))
  }
  if (
    !is.numeric(time_index) ||
      is.logical(time_index) ||
      length(time_index) != 1L ||
      !is.finite(time_index) ||
      time_index != trunc(time_index) ||
      time_index < 1L ||
      time_index > varsize[[4L]]
  ) {
    cli::cli_abort(
      "{.arg time_index} ({.val {time_index}}) is outside the file's
       {.field time} dimension (1..{varsize[[4L]]})."
    )
  }
  time_index <- as.integer(time_index)
  lon <- as.numeric(ncdf4::ncvar_get(nc, "lon"))
  lat <- as.numeric(ncdf4::ncvar_get(nc, "lat"))
  slab <- ncdf4::ncvar_get(
    nc,
    netcdf_var,
    start = c(1L, 1L, 1L, time_index),
    count = c(length(lon), length(lat), n_pft, 1L)
  )
  dt <- data.table::data.table(
    lon = rep(lon, times = length(lat) * n_pft),
    lat = rep(rep(lat, each = length(lon)), times = n_pft),
    npft = rep(seq_len(n_pft), each = length(lon) * length(lat)),
    value = as.vector(slab)
  )
  dt[, year := first_year + time_index - 1L]
  dt[, name_pft := names_pft[npft]]
  dt[is.finite(value), .(lon, lat, year, npft, name_pft, value)]
}

.npp_empty_tbl <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    year = integer(),
    npft = integer(),
    name_pft = character(),
    value = double()
  )
}

.npp_to_tbl <- function(x) {
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x)) |>
    whep_carry_access(x)
}

.npp_check_data <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame or tibble.")
  }
  required <- c("lon", "lat", "year", "npft", "name_pft", "value")
  missing <- required[!rlang::has_name(data, required)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg data} is missing required column{?s}: {.field {missing}}."
    )
  }
  .npp_to_tbl(data)
}

.npp_check_dir <- function(run_dir) {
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

.npp_check_years <- function(years) {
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

.npp_check_first_year <- function(first_year) {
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
