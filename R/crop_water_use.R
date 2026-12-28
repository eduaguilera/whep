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
  assembled <- .cwu_assemble(airrig, stand_frac)
  if (identical(resolution, "grid")) {
    assembled <- .cwu_attach_group(assembled)
  }
  out <- assembled |>
    .cwu_attach_polity(country_grid) |>
    .cwu_finalise(resolution) |>
    .balance_polity_tail()
  whep_carry_access(out, airrig, stand_frac, country_grid)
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
  cg <- .cwu_prepare_support(country_grid)
  join_by <- .cwu_support_join_by(cells, cg)
  if (!"year" %in% join_by && rlang::has_name(cg, "year")) {
    cg <- cg[setdiff(names(cg), "year")]
  }
  cells_dt <- data.table::setDT(as.list(cells))
  lon_r <- round(cells_dt[["lon"]], 2)
  lat_r <- round(cells_dt[["lat"]], 2)
  data.table::set(cells_dt, j = "lon", value = lon_r)
  data.table::set(cells_dt, j = "lat", value = lat_r)
  cg_dt <- data.table::setDT(as.list(cg))
  if ("year" %in% join_by) {
    yr_tmpl <- cells_dt[["year"]]
    if (is.integer(yr_tmpl) && !is.integer(cg_dt[["year"]])) {
      data.table::set(cg_dt, j = "year", value = as.integer(cg_dt[["year"]]))
    } else if (is.double(yr_tmpl) && !is.double(cg_dt[["year"]])) {
      data.table::set(cg_dt, j = "year", value = as.double(cg_dt[["year"]]))
    }
  }
  # Deliberately many-to-many: many band-month rows per cell on the left,
  # and a border cell appears once per polity sharing it on the right.
  out_cols <- c(names(cells_dt), setdiff(names(cg_dt), join_by))
  joined <- cg_dt[
    cells_dt,
    on = join_by,
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  data.table::setcolorder(joined, out_cols)
  data.table::setDF(joined)
  joined <- tibble::as_tibble(joined)
  if (rlang::has_name(joined, "polity_code")) {
    return(joined)
  }
  .nb_enter_polity(joined, legacy = FALSE)$data
}

.cwu_prepare_support <- function(country_grid) {
  if (
    .has_populated_polity_key(country_grid, "polity_code") ||
      .has_populated_polity_key(country_grid, "reporting_polity_code")
  ) {
    country_grid <- .nb_enter_polity(
      country_grid,
      year_col = NULL,
      legacy = FALSE
    )$data
  }
  cg <- .normalize_carbon_support(country_grid)
  keep_cols <- intersect(
    c("lon", "lat", "polity_code", "area_code", "year", "cell_area_frac"),
    names(cg)
  )
  cg <- tibble::as_tibble(cg[keep_cols])
  cg$lon <- round(cg$lon, 2)
  cg$lat <- round(cg$lat, 2)
  if (!rlang::has_name(cg, "cell_area_frac")) {
    cg$cell_area_frac <- rep(1, nrow(cg))
  }
  cg
}

.cwu_support_join_by <- function(cells, cg) {
  if (!rlang::has_name(cg, "year")) {
    return(c("lon", "lat"))
  }
  key_col <- if (rlang::has_name(cg, "polity_code")) {
    "polity_code"
  } else {
    "area_code"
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
  a_names <- names(airrig)
  a_names[a_names == "value"] <- "airrig_stand_mm"
  if (nrow(airrig) == 0L) {
    return(.cwu_empty_assembled(airrig, a_names))
  }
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
  keep_a <- is.finite(airrig[["value"]])
  keep_s <- is.finite(stand_frac[["value"]]) & stand_frac[["value"]] > 0
  out_cols <- c(a_names, "stand_frac", "airrig_cell_mm")
  if (!any(keep_a) || !any(keep_s)) {
    return(.cwu_empty_assembled(airrig, a_names))
  }
  a_list <- as.list(if (all(keep_a)) airrig else airrig[keep_a, , drop = FALSE])
  names(a_list) <- a_names
  a_dt <- data.table::setDT(a_list)
  yr_tmpl <- a_dt[["year"]]
  sf_yr <- stand_frac[["year"]][keep_s]
  if (is.integer(yr_tmpl) && !is.integer(sf_yr)) {
    sf_yr <- as.integer(sf_yr)
  } else if (is.double(yr_tmpl) && !is.double(sf_yr)) {
    sf_yr <- as.double(sf_yr)
  }
  s_dt <- data.table::data.table(
    lon = as.double(stand_frac[["lon"]][keep_s]),
    lat = as.double(stand_frac[["lat"]][keep_s]),
    year = sf_yr,
    band_name = as.character(stand_frac[["band_name"]][keep_s]),
    stand_frac = as.double(stand_frac[["value"]][keep_s])
  )
  if (!is.double(a_dt[["lon"]])) {
    data.table::set(a_dt, j = "lon", value = as.double(a_dt[["lon"]]))
  }
  if (!is.double(a_dt[["lat"]])) {
    data.table::set(a_dt, j = "lat", value = as.double(a_dt[["lat"]]))
  }
  if (!is.character(a_dt[["band_name"]])) {
    data.table::set(
      a_dt,
      j = "band_name",
      value = as.character(a_dt[["band_name"]])
    )
  }
  joined <- s_dt[
    a_dt,
    on = c("lon", "lat", "year", "band_name"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  data.table::set(
    joined,
    j = "airrig_cell_mm",
    value = joined[["airrig_stand_mm"]] * joined[["stand_frac"]]
  )
  data.table::setcolorder(joined, out_cols)
  data.table::setDF(joined)
  tibble::as_tibble(joined)
}

.cwu_empty_assembled <- function(airrig, a_names) {
  cols <- lapply(.subset(airrig, seq_along(airrig)), `[`, 0L)
  names(cols) <- a_names
  cols$stand_frac <- numeric()
  cols$airrig_cell_mm <- numeric()
  tibble::new_tibble(cols, nrow = 0L)
}

# Polity aggregation: the intensity is weighted by the stand area it applies
# to, the cell depth by the cell area it is spread over. cell_area_frac from
# the support scales both, so a border cell's water is split between the
# polities sharing it exactly as its land is.
.cwu_finalise <- function(cells, resolution) {
  if (identical(resolution, "grid")) {
    grid_cols <- c(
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
    )
    if (all(rlang::has_name(cells, grid_cols))) {
      return(tibble::as_tibble(cells[grid_cols]))
    }
    return(dplyr::select(cells, dplyr::all_of(grid_cols)))
  }
  if (nrow(cells) == 0L) {
    return(tibble::tibble(
      polity_code = cells[["polity_code"]][0L],
      year = cells[["year"]][0L],
      month = cells[["month"]][0L],
      band = cells[["band"]][0L],
      band_name = cells[["band_name"]][0L],
      crop_group = character(),
      airrig_stand_mm = numeric(),
      airrig_cell_mm = numeric()
    ))
  }
  raw_cw <- cells[["cell_area_frac"]]
  cell_w <- if (is.double(raw_cw) && !anyNA(raw_cw)) {
    raw_cw
  } else {
    data.table::fcoalesce(as.double(raw_cw), 1)
  }
  sf <- cells[["stand_frac"]]
  stand_w <- cell_w * if (is.double(sf)) sf else as.double(sf)
  a_stand <- cells[["airrig_stand_mm"]]
  if (!is.double(a_stand)) {
    a_stand <- as.double(a_stand)
  }
  a_cell <- cells[["airrig_cell_mm"]]
  if (!is.double(a_cell)) {
    a_cell <- as.double(a_cell)
  }
  stand_xw <- if (any(stand_w == 0, na.rm = TRUE)) {
    data.table::fifelse(stand_w != 0, a_stand * stand_w, 0)
  } else {
    a_stand * stand_w
  }
  cell_xw <- if (any(cell_w == 0, na.rm = TRUE)) {
    data.table::fifelse(cell_w != 0, a_cell * cell_w, 0)
  } else {
    a_cell * cell_w
  }
  has_group <- rlang::has_name(cells, "crop_group")
  dt_list <- list(
    polity_code = cells[["polity_code"]],
    year = cells[["year"]],
    month = cells[["month"]],
    band = cells[["band"]],
    band_name = cells[["band_name"]]
  )
  if (has_group) {
    dt_list[["crop_group"]] <- cells[["crop_group"]]
  }
  dt_list[["..cnwp_sxw"]] <- stand_xw
  dt_list[["..cnwp_sw"]] <- stand_w
  dt_list[["..cnwp_cxw"]] <- cell_xw
  dt_list[["..cnwp_cw"]] <- cell_w
  dt <- data.table::setDT(dt_list)
  grp_cols <- if (has_group) {
    c("polity_code", "year", "month", "band", "band_name", "crop_group")
  } else {
    c("polity_code", "year", "month", "band", "band_name")
  }
  agg <- dt[,
    lapply(.SD, sum),
    by = grp_cols,
    .SDcols = c("..cnwp_sxw", "..cnwp_sw", "..cnwp_cxw", "..cnwp_cw")
  ]
  crop_grp <- if (has_group) {
    agg[["crop_group"]]
  } else {
    .cwu_band_group(agg[["band_name"]])
  }
  sw <- agg[["..cnwp_sw"]]
  cw <- agg[["..cnwp_cw"]]
  tibble::tibble(
    polity_code = agg[["polity_code"]],
    year = agg[["year"]],
    month = agg[["month"]],
    band = agg[["band"]],
    band_name = agg[["band_name"]],
    crop_group = crop_grp,
    airrig_stand_mm = dplyr::if_else(
      sw > 0,
      agg[["..cnwp_sxw"]] / sw,
      NA_real_
    ),
    airrig_cell_mm = dplyr::if_else(
      cw > 0,
      agg[["..cnwp_cxw"]] / cw,
      NA_real_
    )
  )
}

# The soil-carbon crop group of each band, from its name. Regime by the
# `irrigated` prefix (as the crop calendar reads it); the named LPJmL crops
# are herbaceous, so they pool per regime exactly as soc_crop_group() pools
# a herbaceous item. `others`, grassland and the bioenergy stands are NA.
.cwu_attach_group <- function(cells) {
  cells$crop_group <- .cwu_band_group(cells[["band_name"]])
  cells
}

.cwu_band_group <- function(band_name) {
  if (length(band_name) == 0L) {
    return(character(0L))
  }
  u <- unique(band_name)
  name <- stringr::str_to_lower(trimws(u))
  crop <- stringr::str_remove(name, "^(irrigated|rainfed) ")
  regime <- .crop_band_regime(name)
  herbaceous <- crop %in% .lpjml_herbaceous_cfts
  u_group <- data.table::fifelse(
    herbaceous,
    paste0("cropland_", regime, "_herbaceous"),
    NA_character_
  )
  u_group[match(band_name, u)]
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
    polity_code = "ESP-1800-2025",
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
