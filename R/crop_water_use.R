# Per-crop, per-month applied irrigation (Module B / whep#916). The first
# builder on the cft_airrig_month output: water placed on the crop that
# received it, in the month it was received.

#' Build per-crop monthly applied irrigation from an LPJmL run.
#'
#' @description
#' Applied irrigation per cell, crop and month, from `cft_airrig_month.nc`
#' (first written by the 2026-09-01 v2 run), joined with each crop's stand
#' area fraction from `cftfrac.nc`. This is the disaggregated layer a
#' per-crop water footprint needs; the cell-level water budget stays with
#' [build_water_balance()], which reports whole-cell terms.
#'
#' Both unit conventions are returned side by side, because both are needed
#' and confusing them is the characteristic error of per-CFT data:
#' `airrig_stand_mm` is the depth applied per square metre of THE CROP'S OWN
#' STAND (an irrigation intensity), and `airrig_cell_mm` is the same water as
#' a whole-cell depth (`airrig_stand_mm * stand_frac`), which is what sums --
#' over crops it reproduces the crop-less `irrig` cube to 0.999.
#'
#' Rows are crop stands present in the cell (`stand_frac > 0`), rainfed bands
#' included: LPJmL books paddy water on *rainfed rice* (36% of the
#' stand-weighted applied total at July 2010), so dropping rainfed bands
#' drops real water.
#'
#' @param resolution `"grid"` (default, per cell) or `"polity"` (aggregated
#'   to `polity_code`, `airrig_stand_mm` area-weighted by stand area,
#'   `airrig_cell_mm` by cell area).
#' @param years Integer vector of calendar years to keep. Required when the
#'   monthly per-CFT cube is read from a run: it is ~7.7e7 long-form rows per
#'   year, so `NULL` (every year the run covers) is a request no machine can
#'   serve and aborts rather than exhausting memory. `NULL` is fine when
#'   `data$airrig_month` is supplied, since the years are then taken from the
#'   cube itself.
#' @param run_dir Path to the LPJmL run output directory. `NULL` (default)
#'   uses `WHEP_LPJML_RUN_DIR`.
#' @param data Named list of pre-loaded inputs, each falling back to its
#'   reader when absent: `airrig_month` (per cell, band and month,
#'   `read_lpjml_hydrology("cft_airrig_month")` output), `stand_frac` (per
#'   cell, band and year, `read_lpjml_hydrology("stand_frac", monthly =
#'   FALSE)` output) and `country_grid` (the cell-polity support).
#' @param example If `TRUE`, return a small fixture instead of reading a run.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `polity_code`, `cell_area_frac`,
#'   `year`, `month`, `band`, `band_name`, `crop_group`, `stand_frac`,
#'   `airrig_stand_mm` and `airrig_cell_mm` at `"grid"` resolution
#'   (aggregated over cells at `"polity"`).
#'
#'   `crop_group` is the soil-carbon crop group the band's water belongs to,
#'   in the vocabulary of [soc_crop_group()] so the water and carbon ledgers
#'   share it: LPJmL's twelve named crops are all herbaceous, so a band is
#'   `cropland_rainfed_herbaceous` or `cropland_irrigated_herbaceous` by its
#'   regime. The `others` bands pool woody crops with minor herbaceous ones
#'   and cannot be resolved to a species, and the grassland and bioenergy
#'   bands are not cropland; those carry `NA` rather than a guess.
#'
#'   A border cell shared by several polities appears ONCE PER POLITY, with
#'   `cell_area_frac` carrying that polity's share of the cell. The mm
#'   columns are densities and do not split; the AREA does. Aggregating over
#'   cells therefore weights by `cell_area_frac` (times stand or cell area),
#'   and summing rows without it double-counts every border cell.
#' @inheritSection whep_polity_columns Polity columns
#' @source LPJmL run outputs `cft_airrig_month.nc` and `cftfrac.nc`; see
#'   Schaphoff, S. et al. (2018). LPJmL4 - a dynamic global vegetation model
#'   with managed land - Part 1: Model description. *Geoscientific Model
#'   Development*, 11, 1343-1375. \doi{10.5194/gmd-11-1343-2018}.
#' @export
#' @examples
#' build_crop_water_use(example = TRUE)
build_crop_water_use <- function(
  resolution = c("grid", "polity"),
  years = NULL,
  run_dir = NULL,
  data = list(),
  example = FALSE
) {
  resolution <- rlang::arg_match(resolution)
  if (isTRUE(example)) {
    return(.example_crop_water_use())
  }
  airrig <- data$airrig_month %||%
    .cwu_read_airrig(run_dir, years)
  stand_frac <- data$stand_frac %||%
    read_lpjml_hydrology(
      "stand_frac",
      run_dir = run_dir,
      # Restricted to the years the irrigation cube actually covers, as
      # `.wb_stand_frac()` does. Unrestricted this pulls all 274 years of
      # cftfrac.nc into long form -- 1.75e9 rows, measured at 40+ GB resident
      # on 2026-09-01 -- and it did so even when the caller injected a single
      # year of `airrig_month` and left `years` at its NULL default.
      years = .cwu_years(airrig, years),
      monthly = FALSE
    )
  country_grid <- data$country_grid %||%
    .carbon_cell_support(geographic_key = "polity")
  .cwu_assemble(airrig, stand_frac) |>
    .cwu_attach_group() |>
    .cwu_attach_polity(country_grid) |>
    .cwu_finalise(resolution) |>
    .balance_polity_tail()
}

# The years to weight by, taken from the cube being weighted rather than from
# the caller's `years`, which is NULL by default and means "every year the run
# covers" on both reads.
.cwu_years <- function(airrig, years) {
  if (!is.null(airrig) && rlang::has_name(airrig, "year")) {
    return(sort(unique(airrig$year)))
  }
  years
}

# `cft_airrig_month` is 720 x 277 x 32 bands x 12 months, so one year is 7.7e7
# long-form rows and the full 274-year run is 2.1e10 -- unholdable at any
# plausible memory size. `years = NULL` on this read is therefore not a
# permissive default but a request the machine cannot serve, and it must say
# so rather than start and die. The sibling per-CFT reads in water_balance.R
# are bounded by the cubes they weight; this one has nothing to bound it.
.cwu_read_airrig <- function(run_dir, years) {
  if (is.null(years)) {
    cli::cli_abort(c(
      "{.fn build_crop_water_use} needs explicit {.arg years} to read
       {.field cft_airrig_month} from a run.",
      x = "The monthly per-CFT cube is ~7.7e7 rows per year; the whole run
           does not fit in memory.",
      i = "Pass {.arg years}, or supply {.code data$airrig_month} already
           read for the years you want."
    ))
  }
  read_lpjml_hydrology("cft_airrig_month", run_dir = run_dir, years = years)
}

# Attach cell-polity support, keeping `cell_area_frac` so border cells split
# water across sharing polities in proportion to land share. Legacy supports
# without `polity_code` are resolved once at Boundary 1 via
# `.ensure_polity_key()`.
.cwu_attach_polity <- function(cells, country_grid) {
  prep <- .cwu_prepare_support(country_grid)
  cg <- prep$support
  join_by <- .cwu_support_join_by(cells, cg, prep$key_col)
  if (!"year" %in% join_by) {
    cg <- dplyr::select(cg, -dplyr::any_of("year"))
  }
  joined <- cells |>
    dplyr::mutate(lon = round(.data$lon, 2), lat = round(.data$lat, 2)) |>
    # Deliberately many-to-many: many band-month rows per cell on the left,
    # and a border cell appears once per polity sharing it on the right.
    dplyr::inner_join(
      cg,
      by = join_by,
      relationship = "many-to-many"
    )
  if (prep$key_col == "polity_code") {
    return(joined)
  }
  .ensure_polity_key(joined, year_col = "year", polity_col = "polity_code") |>
    dplyr::select(-dplyr::any_of("area_code"))
}

.cwu_prepare_support <- function(country_grid) {
  if (
    .has_populated_polity_key(country_grid, "polity_code") ||
      .has_populated_polity_key(country_grid, "reporting_polity_code")
  ) {
    country_grid <- .ensure_polity_key(
      country_grid,
      year_col = NULL,
      polity_col = "polity_code"
    ) |>
      dplyr::select(-dplyr::any_of("area_code"))
  }
  key_col <- .spatial_geo_key(country_grid)
  cg <- .normalize_carbon_support(country_grid) |>
    dplyr::select(
      dplyr::all_of(c("lon", "lat", key_col)),
      dplyr::any_of(c("year", "cell_area_frac"))
    ) |>
    dplyr::mutate(lon = round(.data$lon, 2), lat = round(.data$lat, 2))
  if (!rlang::has_name(cg, "cell_area_frac")) {
    cg$cell_area_frac <- 1
  }
  list(support = cg, key_col = key_col)
}

.cwu_support_join_by <- function(cells, cg, key_col) {
  if (!rlang::has_name(cg, "year")) {
    return(c("lon", "lat"))
  }
  is_dynamic <- anyDuplicated(cg[c("lon", "lat", key_col)]) > 0L ||
    all(unique(cells$year) %in% unique(cg$year))
  if (is_dynamic) c("lon", "lat", "year") else c("lon", "lat")
}

# Join the monthly irrigation onto the annual stand fractions and derive both
# unit conventions. Stands absent from a cell (stand_frac 0 or missing) are
# dropped: a crop with no area can receive no water, and the v1 run's
# single-band defect aside, cft_airrig_month is zero off-stand anyway.
.cwu_assemble <- function(airrig, stand_frac) {
  .check_columns(
    airrig,
    c("lon", "lat", "year", "month", "band", "band_name", "value"),
    "data$airrig_month"
  )
  .check_columns(
    stand_frac,
    c("lon", "lat", "year", "band_name", "value"),
    "data$stand_frac"
  )
  # The inner join below drops every irrigation row whose year has no stand
  # fraction, with no NA and no warning. Years are few, so this is a plain
  # key-set assertion (whep#1073): the stand fractions must cover every year
  # of the cube being weighted.
  check_keys_complete(
    stand_frac,
    list(year = unique(airrig$year)),
    details = c(
      i = "Applied irrigation is weighted by stand fraction through an inner
           join, so a year without stand fractions would vanish from the
           output rather than fail."
    )
  )
  airrig |>
    dplyr::filter(is.finite(.data$value)) |>
    dplyr::rename(airrig_stand_mm = "value") |>
    dplyr::inner_join(
      stand_frac |>
        dplyr::filter(is.finite(.data$value), .data$value > 0) |>
        dplyr::select("lon", "lat", "year", "band_name", stand_frac = "value"),
      by = c("lon", "lat", "year", "band_name")
    ) |>
    dplyr::mutate(
      airrig_cell_mm = .data$airrig_stand_mm * .data$stand_frac
    )
}

# Polity aggregation: the intensity is weighted by the stand area it applies
# to, the cell depth by the cell area it is spread over. cell_area_frac from
# the support scales both, so a border cell's water is split between the
# polities sharing it exactly as its land is.
.cwu_finalise <- function(cells, resolution) {
  if (identical(resolution, "grid")) {
    return(dplyr::select(
      cells,
      dplyr::all_of(c(
        "lon",
        "lat",
        "polity_code",
        "cell_area_frac",
        "year",
        "month",
        "band",
        "band_name",
        "crop_group",
        "stand_frac",
        "airrig_stand_mm",
        "airrig_cell_mm"
      ))
    ))
  }
  cells |>
    dplyr::mutate(
      cell_w = dplyr::coalesce(.data$cell_area_frac, 1),
      stand_w = .data$cell_w * .data$stand_frac
    ) |>
    dplyr::summarise(
      airrig_stand_mm = stats::weighted.mean(
        .data$airrig_stand_mm,
        .data$stand_w
      ),
      airrig_cell_mm = stats::weighted.mean(.data$airrig_cell_mm, .data$cell_w),
      .by = c("polity_code", "year", "month", "band", "band_name", "crop_group")
    )
}

# The soil-carbon crop group of each band, from its name. Regime by the
# `irrigated` prefix (as the crop calendar reads it); the named LPJmL crops
# are herbaceous, so they pool per regime exactly as soc_crop_group() pools
# a herbaceous item. `others`, grassland and the bioenergy stands are NA.
.cwu_attach_group <- function(cells) {
  dplyr::mutate(cells, crop_group = .cwu_band_group(.data$band_name))
}

.cwu_band_group <- function(band_name) {
  name <- stringr::str_to_lower(trimws(band_name))
  crop <- stringr::str_remove(name, "^(irrigated|rainfed) ")
  regime <- .crop_band_regime(name)
  herbaceous <- crop %in% .lpjml_herbaceous_cfts
  dplyr::if_else(
    herbaceous,
    paste0("cropland_", regime, "_herbaceous"),
    NA_character_
  )
}

# LPJmL's twelve calendar crops (the sdate/hdate bands), every one herbaceous.
.lpjml_herbaceous_cfts <- c(
  "temperate cereals",
  "rice",
  "maize",
  "tropical cereals",
  "pulses",
  "temperate roots",
  "tropical roots",
  "oil crops sunflower",
  "oil crops soybean",
  "oil crops groundnut",
  "oil crops rapeseed",
  "sugarcane"
)

# Toy fixture: one cell, one irrigated crop, watered in the summer months.
.example_crop_water_use <- function() {
  tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    year = 2010L,
    month = 1:12,
    band = 19L,
    band_name = "irrigated maize",
    crop_group = "cropland_irrigated_herbaceous",
    cell_area_frac = 1,
    stand_frac = 0.2,
    airrig_stand_mm = c(0, 0, 0, 0, 30, 80, 120, 90, 20, 0, 0, 0),
    airrig_cell_mm = c(0, 0, 0, 0, 6, 16, 24, 18, 4, 0, 0, 0)
  ) |>
    .add_reporting_polity_columns()
}
