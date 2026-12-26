# Native producer for the gridded agricultural land support that the nitrogen
# balance allocates its non-crop-specific inputs over (deposition, urban N, SOM
# mineralization, and manure assigned to Cropland without a landing crop).
#
# Before this file the support table was a caller-supplied input with no
# producer anywhere in the package, so build_n_inputs(resolution = "grid")
# aborted on any real input set. Both sides are assembled from readers the
# gridded nitrogen pipeline already depends on:
#
# - CROPLAND: type_cropland.parquet gives each cell's PHYSICAL cropland hectares
#   per year (type_ha summed over the five LUH2 cropland classes; the parquet
#   carries crop classes only, never pasture -- see prepare_spatialize_all.R
#   Section 4). The crop composition of each polycell and year is the crop
#   allocation the nitrogen inputs and the soil carbon inputs place every
#   crop by (R/crop_allocation.R, whep#1002): each crop's harvested hectares
#   in the polycell, its allocation weight times its national FAOSTAT
#   harvested area. The composition is normalised to sum to 1 within the
#   polycell and then multiplied by the physical hectares, so the cropland
#   area is split among its crops and NEVER inflated: harvested area can sum
#   above the physical area under multicropping, which would over-credit
#   deposition if used as an area directly.
# - GRASSLAND: gridded_pasture.parquet's pasture_ha + rangeland_ha, the same
#   contract spatialize_livestock() already consumes, all carried on CBS 3000.
#   No intensive/extensive split is inferred, matching the decision recorded in
#   R/n_balance_inputs.R. read_luh2_landuse()'s grassland class is the
#   alternative: verified to agree to the hectare for 2010 (3208.5 Mha both
#   ways), but it stops at 2015 where gridded_pasture runs to 2023 alongside the
#   cropland surface, so it is selectable rather than the default.
#
# Both sides are split across border polities by the SAME cell_polity crosswalk
# (read_luh2_landuse() accepts polity_frac through .normalize_country_grid()),
# so a cell's cropland and grassland cannot land in different polities.
#
# A grassland source that runs short of the cropland surface leaves years with
# cropland support and no grassland support. Those years are warned about and
# carry cropland-only support rather than being dropped or back-filled with a
# fabricated grassland area.

#' Build the gridded agricultural land support.
#'
#' @description
#' Assembles the physical agricultural land support that [build_n_inputs()]
#' allocates its non-crop-specific nitrogen terms over: per grid cell, polity,
#' year and CBS item, the hectares of agricultural land available to receive
#' nitrogen. Cropland hectares come from the LUH2-derived `type_cropland`
#' surface, split among crops by the harvested-area composition of the crop
#' allocation the nitrogen and soil carbon inputs share (the spatialization
#' engine's placement of each crop, whep#1002), normalised within each
#' polycell, so the physical cropland area is apportioned rather than
#' inflated by multicropping. Grassland hectares come
#' from [read_luh2_landuse()]'s gridded grassland class and are all carried on
#' CBS 3000, with no intensive/extensive split inferred. Both sides are split
#' across border polities by the same `cell_polity` crosswalk.
#'
#' Years with cropland but no grassland coverage (for example an injected
#' `data$grassland_ha` covering fewer years than cropland) keep their cropland
#' support and raise a warning naming the affected years. For
#' `grassland = "luh2"`, years past the LUH2 archive end (`2022` for reference
#' LUH2-GCB2022) follow the unified `beyond_horizon` policy shared with
#' [read_luh2_landuse()]: abort by default (`"error"`), or reuse the last
#' available slice with a warning and provenance (`"hold_last"`).
#'
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) keeps every year the cropland surface covers.
#' @param grassland Grassland-support source. `"gridded_pasture"` (default) is
#'   the prepared per-cell `pasture_ha` + `rangeland_ha` surface, which shares
#'   the cropland surface's grid and 1851-2023 span. `"luh2"` reads the same
#'   LUH2 classes through [read_luh2_landuse()] and agrees with it where they
#'   overlap, ending in 2022 under LUH2-GCB2022 (see `beyond_horizon`). `"none"`
#'   returns cropland-only support, an explicit choice rather than a silent gap.
#' @inheritParams build_water_balance
#' @param beyond_horizon Policy when `grassland = "luh2"` requests calendar
#'   years past the last year present in LUH2 (`2022` for LUH2-GCB2022):
#'   `"error"` (default) aborts with a `whep_luh2_horizon` error; `"hold_last"`
#'   reuses the last available LUH2 slice with a `whep_luh2_horizon_held`
#'   warning and records the held years on `attr(result, "held_years")` and
#'   (for NetCDF reads) in [get_provenance()].
#' @param data Optional named list of pre-loaded inputs to avoid remote reads:
#'   `cell_polity` (the [build_cell_polity()] crosswalk), `type_cropland`
#'   (`lon`, `lat`, `year`, `luh2_type`, `type_ha`), `crop_allocation` (the
#'   shared crop allocation: a list of `weights` and `fallback`, built from
#'   the pinned spatialization inputs when absent), `harvested_area`
#'   (`polity_code`, `item_prod_code`, `year`, `faostat_area_ha`; from
#'   [get_primary_production()] when absent), `gridded_pasture` (`lon`,
#'   `lat`, `year`, `pasture_ha`, `rangeland_ha`), `states`
#'   ([read_luh2_landuse()]'s raw LUH2 states) and `grassland_ha` (`lon`,
#'   `lat`, `polity_code`, `year`, `area_ha`, bypassing the grassland read
#'   entirely). Legacy `area_code` inputs are resolved once at entry. Each
#'   falls back to its reader when absent.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with `lon`, `lat`, `polity_code` (or `area_code` for legacy
#'   `area_code`-only callers), `item_cbs_code`, `year`, `land_use`
#'   (`"cropland"` or `"grassland"`), positive `area_ha`, and `surface_source`
#'   (a provenance label recording the `pin:<alias>@<version>`,
#'   `override:<path>`, `luh2:...`, `supplied`, or `none` source of
#'   `type_cropland`, `crop_allocation`, and `grassland`), plus the polity
#'   columns below, plus `reporting_polity_out_of_span` when
#'   `polity_validity = "flag"`. The same per-surface map is attached as a named
#'   character vector on `attr(result, "whep_surface_source")`. Any LUH2
#'   grassland years held under `beyond_horizon = "hold_last"` are recorded on
#'   `attr(result, "held_years")` (`integer(0)` when none were held), and
#'   NetCDF provenance is attached when LUH2 states were read from disk.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_ag_land_support(example = TRUE)
build_ag_land_support <- function(
  years = NULL,
  grassland = c("gridded_pasture", "luh2", "none"),
  polity_validity = c("keep", "flag", "drop"),
  beyond_horizon = c("error", "hold_last"),
  data = list(),
  example = FALSE
) {
  grassland <- rlang::arg_match(grassland)
  polity_validity <- rlang::arg_match(polity_validity)
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  if (isTRUE(example)) {
    ex <- .example_ag_land_support()
    src <- attr(ex, "whep_surface_source")
    res <- .resolve_polity_validity(ex, polity_validity)
    attr(res, "whep_surface_source") <- src
    return(res)
  }
  .crop_alloc_refuse_patterns(data, "build_ag_land_support")
  raw_cell_polity <- data$cell_polity %||% build_cell_polity()
  .als_check_cell_polity(raw_cell_polity)
  req_years <- if (!is.null(years)) {
    sort(unique(as.integer(years)))
  } else {
    NULL
  }
  cropland_ha <- .als_type_cropland(data, years)
  crop_years <- sort(unique(cropland_ha$year))
  prep_years <- if (length(crop_years) > 0L) {
    crop_years
  } else {
    req_years %||% integer(0L)
  }
  cell_polity <- .als_prepare_cell_polity(raw_cell_polity, prep_years)
  cropland <- .als_cropland_support(
    data,
    cell_polity,
    cropland_ha,
    raw_cell_polity
  )
  grassland_tbl <- .als_grassland_support(
    data,
    cell_polity,
    cropland,
    grassland,
    beyond_horizon,
    years = req_years
  )
  held_years <- as.integer(attr(grassland_tbl, "held_years") %||% integer(0L))
  prov <- get_provenance(grassland_tbl)
  surface_sources <- c(
    type_cropland = attr(cropland_ha, "whep_surface_source") %||% "supplied",
    crop_allocation = .als_crop_allocation_source(data),
    grassland = attr(grassland_tbl, "whep_surface_source") %||% "supplied"
  )
  out <- .als_finalise(cropland, grassland_tbl) |>
    .als_resolve_validity_native(polity_validity) |>
    whep_carry_access(raw_cell_polity, cropland_ha, cropland, grassland_tbl)
  out$surface_source <- rep(
    .als_format_surface_source(surface_sources),
    nrow(out)
  )
  attr(out, "held_years") <- held_years
  attr(out, "whep_surface_source") <- surface_sources
  if (!is.null(prov)) {
    out <- attach_provenance(out, prov)
  }
  out
}

#' Detect crop nitrogen inputs whose polity-year has zero land support.
#'
#' @description
#' Guard against silent zero-area crops in the spirit of
#' [check_inputs_supplied()]. A stale local surface override or an incomplete
#' crop allocation can leave a crop with zero cropland hectares across an entire
#' polity-year while physical cropland totals still reconcile (whep#1539). Any
#' such crop carrying positive nitrogen in `n_inputs` receives `NA` per-hectare
#' rates and boundary exceedance downstream.
#'
#' Sums crop nitrogen in `n_inputs` and cropland hectares in `ag_land_support`
#' per `(polity_code, item, year)`, excluding grassland items (`3000`, `3002`,
#' `3003`, or `land_use == "grassland"`) and non-item (`NA`) rows. Every crop
#' key carrying more than `tol` tonnes of nitrogen while holding `<= 0` hectares
#' (either absent or zero) across its entire polity-year triggers a warning (or
#' abort when `action = "abort"`) with class `whep_crop_area_zero_with_n` naming
#' the affected crop codes, polity count, and total Tg N.
#'
#' @param n_inputs Tibble of nitrogen inputs carrying a territorial key
#'   (`polity_code`, `reporting_polity_code`, or legacy `area_code`), `year`,
#'   an item key (`item_cbs_code` or `item_prod_code`), and nitrogen mass in
#'   tonnes (`n_input_t`, or `n_t`).
#' @param ag_land_support Agricultural land-support tibble from
#'   [build_ag_land_support()] carrying a territorial key, `year`, an item key
#'   (`item_cbs_code` or `item_prod_code`), and `area_ha` (optionally
#'   `land_use`).
#' @param tol Non-negative numeric threshold in tonnes N. Only polity-crop-year
#'   totals strictly greater than `tol` are checked. Defaults to `0`.
#' @param action `"warn"` (default) to emit a `whep_crop_area_zero_with_n`
#'   warning and return the diagnostic tibble, or `"abort"` to raise an error of
#'   the same class.
#'
#' @return Invisibly, a tidy diagnostic tibble of uncovered crop keys with
#'   columns `polity_code`, `item_cbs_code` (or `item_prod_code`), `year`,
#'   `n_input_t`, `n_input_tg`, and `area_ha`. Zero rows when every crop with
#'   positive nitrogen has positive cropland support.
#' @export
#' @examples
#' n_in <- tibble::tribble(
#'   ~polity_code,    ~item_cbs_code, ~year, ~n_input_t,
#'   "AUS-1901-2025", 2511L,          2010L, 100,
#'   "AUS-1901-2025", 2513L,          2010L, 25
#' )
#' land <- tibble::tribble(
#'   ~polity_code,    ~item_cbs_code, ~year, ~land_use,  ~area_ha,
#'   "AUS-1901-2025", 2511L,          2010L, "cropland", 750,
#'   "AUS-1901-2025", 2513L,          2010L, "cropland", 250
#' )
#' check_crop_area_coverage(n_in, land)
check_crop_area_coverage <- function(
  n_inputs,
  ag_land_support,
  tol = 0,
  action = c("warn", "abort")
) {
  action <- rlang::arg_match(action)
  .cca_validate_args(n_inputs, ag_land_support, tol)
  item_key <- .cca_resolve_item_key(n_inputs, ag_land_support)
  n_col <- .cca_resolve_n_col(n_inputs)
  .check_columns(ag_land_support, "area_ha", "ag_land_support")
  n_tbl <- .cca_ensure_polity(n_inputs, "n_inputs")
  support_tbl <- .cca_ensure_polity(ag_land_support, "ag_land_support")
  item_col <- item_key$item_col
  crop_n <- .cca_crop_n_totals(n_tbl, item_key, n_col, tol)
  if (nrow(crop_n) == 0L) {
    return(invisible(whep_carry_access(
      .cca_empty_result(item_col),
      n_inputs,
      ag_land_support
    )))
  }
  total_crop_n_t <- sum(crop_n$n_input_t)
  crop_area <- .cca_crop_area_totals(support_tbl, item_col)
  uncovered <- crop_n |>
    dplyr::left_join(
      crop_area,
      by = c("polity_code", "item_code", "year")
    ) |>
    dplyr::mutate(area_ha = dplyr::coalesce(.data$area_ha, 0)) |>
    dplyr::filter(!is.finite(.data$area_ha) | .data$area_ha <= 0) |>
    dplyr::mutate(n_input_tg = .data$n_input_t / 1e6) |>
    dplyr::arrange(
      dplyr::desc(.data$n_input_t),
      .data$year,
      .data$polity_code,
      .data$item_code
    ) |>
    dplyr::select(
      "polity_code",
      "item_code",
      "year",
      "n_input_t",
      "n_input_tg",
      "area_ha"
    )
  names(uncovered)[names(uncovered) == "item_code"] <- item_col
  uncovered <- whep_carry_access(uncovered, n_inputs, ag_land_support)
  if (nrow(uncovered) == 0L) {
    return(invisible(uncovered))
  }
  .cca_signal_uncovered(uncovered, item_col, total_crop_n_t, action)
  invisible(uncovered)
}

# ---- Boundary-1 territorial key normalization ------------------------------

.als_check_cell_polity <- function(cell_polity) {
  .check_columns(cell_polity, c("lon", "lat", "polity_frac"), "cell_polity")
  if (
    !.has_populated_polity_key(cell_polity, "polity_code") &&
      !.has_populated_polity_key(cell_polity, "reporting_polity_code") &&
      rlang::has_name(cell_polity, "area_code")
  ) {
    return(invisible(NULL))
  }
  .ensure_polity_key(
    cell_polity,
    year_col = NULL,
    polity_col = "polity_code",
    area_col = NULL
  )
  invisible(NULL)
}

.als_prepare_cell_polity <- function(cell_polity, years) {
  if (
    !.has_populated_polity_key(cell_polity, "polity_code") &&
      !.has_populated_polity_key(cell_polity, "reporting_polity_code") &&
      rlang::has_name(cell_polity, "area_code")
  ) {
    cp <- tibble::as_tibble(cell_polity) |>
      dplyr::mutate(area_code = as.integer(.data$area_code))
    cp <- if (rlang::has_name(cp, "year")) {
      dplyr::mutate(cp, year = as.integer(.data$year)) |>
        dplyr::filter(.data$year %in% years)
    } else {
      tidyr::expand_grid(cp, year = as.integer(years))
    }
    return(
      cp |>
        .ensure_polity_key() |>
        dplyr::filter(!is.na(.data$polity_code)) |>
        dplyr::select("lon", "lat", "year", "polity_code", "polity_frac")
    )
  }
  cp <- .ensure_polity_key(
    cell_polity,
    year_col = NULL,
    polity_col = "polity_code",
    area_col = NULL
  )
  keep <- c(
    "lon",
    "lat",
    intersect("year", names(cp)),
    "polity_code",
    "polity_frac"
  )
  dplyr::select(tibble::as_tibble(cp), dplyr::all_of(keep))
}

.als_cell_polity_join_cols <- function(cell_polity) {
  c("lon", "lat", intersect("year", names(cell_polity)))
}

# ---- Cropland support ------------------------------------------------------

# Physical cropland hectares per cell-year, split across border polities by
# polity_frac and apportioned among each polycell's crops by the crop
# allocation's harvested-area composition.
.als_cropland_support <- function(
  data,
  cell_polity,
  cropland_ha,
  raw_cell_polity = cell_polity
) {
  composition <- .als_crop_composition(
    data,
    cell_polity,
    sort(unique(cropland_ha$year)),
    raw_cell_polity = raw_cell_polity
  )
  join_cols <- .als_cell_polity_join_cols(cell_polity)
  polycells <- cropland_ha |>
    dplyr::inner_join(
      dplyr::select(
        cell_polity,
        dplyr::all_of(c(join_cols, "polity_code", "polity_frac"))
      ),
      by = join_cols,
      relationship = "many-to-many"
    )
  .als_warn_uncovered(polycells, composition)
  polycells |>
    dplyr::inner_join(
      composition,
      by = c("lon", "lat", "polity_code", "year"),
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      land_use = "cropland",
      area_ha = .data$type_ha * .data$crop_frac * .data$polity_frac
    ) |>
    whep_carry_access(cropland_ha, cell_polity, composition)
}

# Per-cell PHYSICAL cropland hectares, summed over the LUH2 cropland classes.
# Mirrors .n_cropland_ha() (R/n_balance_spatialize.R) but treats years = NULL as
# "every year the surface covers" instead of filtering to an empty table.
.als_type_cropland <- function(data, years) {
  raw_in <- data$type_cropland %||% .n_read_grid_input("type_cropland", years)
  src <- attr(raw_in, "whep_surface_source") %||% "supplied"
  .check_columns(
    raw_in,
    c("lon", "lat", "year", "luh2_type", "type_ha"),
    "type_cropland"
  )
  raw <- tibble::as_tibble(raw_in)
  if (!is.null(years)) {
    raw <- dplyr::filter(raw, .data$year %in% years)
  }
  if (nrow(raw) == 0L) {
    out <- tibble::tibble(
      lon = raw$lon[0L],
      lat = raw$lat[0L],
      year = raw$year[0L],
      type_ha = double()
    ) |>
      whep_carry_access(raw_in)
    attr(out, "whep_surface_source") <- src
    return(out)
  }
  dt <- data.table::setDT(list(
    lon = raw$lon,
    lat = raw$lat,
    year = raw$year,
    type_ha = as.numeric(raw$type_ha)
  ))
  dt <- dt[is.finite(type_ha) & type_ha > 0]
  if (nrow(dt) == 0L) {
    out <- tibble::tibble(
      lon = raw$lon[0L],
      lat = raw$lat[0L],
      year = raw$year[0L],
      type_ha = double()
    ) |>
      whep_carry_access(raw_in)
    attr(out, "whep_surface_source") <- src
    return(out)
  }
  dt <- dt[,
    .(type_ha = sum(type_ha)),
    by = c("lon", "lat", "year")
  ]
  dt <- dt[is.finite(type_ha) & type_ha > 0]
  out <- whep_carry_access(.als_dt_to_tibble(dt), raw_in)
  attr(out, "whep_surface_source") <- src
  out
}

# Each polycell's crop composition as shares summing to 1 per year: the
# harvested hectares the crop allocation puts there (its weight times the
# polity-crop's national harvested area; a crop the allocation does not place
# spread over the polity's cropland by the fallback weight), pooled to
# commodity balance items. Harvested hectares are used only to apportion the
# physical hectares, never as an area themselves.
.als_crop_composition <- function(
  data,
  cell_polity,
  years,
  raw_cell_polity = cell_polity
) {
  if (
    !.has_populated_polity_key(raw_cell_polity, "polity_code") &&
      !.has_populated_polity_key(raw_cell_polity, "reporting_polity_code")
  ) {
    .crop_alloc_require_legacy(data$crop_allocation$weights)
    .crop_alloc_legacy_check(data$harvested_area)
  }
  allocation <- if (!is.null(data$crop_allocation)) {
    .crop_allocation_check(data$crop_allocation, years)
  } else {
    .crop_allocation(
      years,
      .normalize_carbon_support(raw_cell_polity, "cell_polity"),
      data
    )
  }
  weights <- .ensure_polity_key(allocation$weights) |>
    dplyr::filter(!is.na(.data$polity_code))
  fallback <- .ensure_polity_key(allocation$fallback) |>
    dplyr::filter(!is.na(.data$polity_code))
  national <- .als_harvested_area(data, years)
  placed <- weights |>
    dplyr::inner_join(
      national,
      by = c("polity_code", "item_prod_code", "year")
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_prod_code = .data$item_prod_code,
      year = .data$year,
      harvested_ha = .data$area_weight * .data$faostat_area_ha
    )
  moved <- national |>
    dplyr::anti_join(
      weights,
      by = c("polity_code", "item_prod_code", "year")
    ) |>
    dplyr::inner_join(
      fallback,
      by = c("polity_code", "year"),
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_prod_code = .data$item_prod_code,
      year = .data$year,
      harvested_ha = .data$cropland_weight * .data$faostat_area_ha
    )
  combined <- dplyr::bind_rows(placed, moved) |>
    dplyr::inner_join(.als_crop_item_codes(), by = "item_prod_code")
  if (nrow(combined) == 0L) {
    return(.als_empty_composition(weights, fallback, national))
  }
  dt <- data.table::setDT(list(
    lon = combined$lon,
    lat = combined$lat,
    polity_code = combined$polity_code,
    year = combined$year,
    item_cbs_code = combined$item_cbs_code,
    harvested_ha = combined$harvested_ha
  ))
  dt <- dt[,
    .(harvested_ha = sum(harvested_ha)),
    by = c("lon", "lat", "polity_code", "year", "item_cbs_code")
  ]
  dt <- dt[is.finite(harvested_ha) & harvested_ha > 0]
  if (nrow(dt) == 0L) {
    return(.als_empty_composition(weights, fallback, national))
  }
  tot <- dt[,
    .(area_ha = sum(harvested_ha)),
    by = c("lon", "lat", "polity_code", "year")
  ]
  dt[
    tot,
    on = c("lon", "lat", "polity_code", "year"),
    c("crop_frac") := harvested_ha / area_ha
  ]
  dt[, harvested_ha := NULL]
  whep_carry_access(.als_dt_to_tibble(dt), weights, fallback, national)
}

.als_empty_composition <- function(weights, fallback, national) {
  whep_carry_access(
    tibble::tibble(
      lon = double(),
      lat = double(),
      polity_code = character(),
      year = integer(),
      item_cbs_code = integer(),
      crop_frac = double()
    ),
    weights,
    fallback,
    national
  )
}

# The national harvested area per polity, production item and year, the area
# every allocation weight is scaled to.
.als_harvested_area <- function(data, years) {
  raw <- if (!is.null(data$harvested_area)) {
    .ensure_polity_key(data$harvested_area)
  } else {
    .als_harvested_from_prod(
      data$primary_prod %||% get_primary_production(years = years)
    )
  }
  .check_columns(
    raw,
    c("polity_code", "item_prod_code", "year", "faostat_area_ha"),
    "harvested_area"
  )
  tibble::as_tibble(raw) |>
    dplyr::transmute(
      polity_code = as.character(.data$polity_code),
      item_prod_code = .as_integer_quiet(.data$item_prod_code),
      year = as.integer(.data$year),
      faostat_area_ha = as.numeric(.data$faostat_area_ha)
    ) |>
    dplyr::filter(
      !is.na(.data$polity_code),
      .data$year %in% years,
      is.finite(.data$faostat_area_ha),
      .data$faostat_area_ha > 0
    )
}

.als_harvested_from_prod <- function(primary_prod) {
  .crop_alloc_table_years(primary_prod)
  grass <- c(3000L, 3002L, 3003L)
  primary_prod |>
    .ensure_polity_key() |>
    dplyr::filter(
      .data$unit == "ha",
      !is.na(.data$polity_code),
      !is.na(.data$item_prod_code),
      is.na(.data$live_anim_code),
      !.data$item_cbs_code %in% grass
    ) |>
    dplyr::summarise(
      faostat_area_ha = sum(.data$value, na.rm = TRUE),
      .by = c("polity_code", "item_prod_code", "year")
    ) |>
    dplyr::filter(.data$faostat_area_ha > 0)
}

# Every CBS-mapped crop production code, via the same items_prod_full crosswalk
# .n_item_prod_codes() uses. Grass CBS items are excluded: grassland support is
# assembled from the LUH2 grassland class, not from the crop-pattern raster.
.als_crop_item_codes <- function() {
  grass <- c(3000L, 3002L, 3003L)
  whep::items_prod_full |>
    dplyr::transmute(
      item_prod_code = .as_integer_quiet(.data$item_prod_code),
      item_cbs_code = .as_integer_quiet(.data$item_cbs_code)
    ) |>
    dplyr::filter(
      !is.na(.data$item_prod_code),
      !is.na(.data$item_cbs_code),
      !.data$item_cbs_code %in% grass
    ) |>
    dplyr::distinct(.data$item_prod_code, .data$item_cbs_code)
}

# Polycells carrying cropland hectares that the crop allocation places no crop
# in. Their nitrogen cannot be attributed, so they are named rather than
# dropped in silence.
.als_warn_uncovered <- function(cropland_ha, composition) {
  key <- c("lon", "lat", "polity_code", "year")
  uncovered <- dplyr::anti_join(
    cropland_ha,
    dplyr::distinct(composition, dplyr::pick(dplyr::all_of(key))),
    by = key
  )
  if (nrow(uncovered) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "{nrow(uncovered)} polycell-year{?s}
           ({round(sum(uncovered$type_ha * uncovered$polity_frac), 1)} ha)
           have cropland but no crop in the crop allocation; they carry no
           cropland support.",
    "i" = "Supply {.field data$crop_allocation} covering {.field lon}/{.field
           lat} {unique(uncovered$lon)[1]}/{unique(uncovered$lat)[1]} and
           similar cells, or {.field data$ag_land_support} directly."
  ))
  invisible(NULL)
}

# ---- Grassland support -----------------------------------------------------

# LUH2 gridded grassland (pastr + range), all carried on CBS 3000. An injected
# grassland_ha bypasses the LUH2 read; grassland = "none" is an explicit
# cropland-only choice.
.als_grassland_support <- function(
  data,
  cell_polity,
  cropland,
  grassland,
  beyond_horizon = "error",
  years = NULL
) {
  if (grassland == "none") {
    out <- .als_empty()
    attr(out, "whep_surface_source") <- "none"
    return(out)
  }
  crop_years <- sort(unique(cropland$year))
  years <- if (length(crop_years) > 0L) {
    crop_years
  } else if (!is.null(years)) {
    sort(unique(as.integer(years)))
  } else {
    integer(0L)
  }
  raw <- if (!is.null(data$grassland_ha)) {
    src_gh <- attr(data$grassland_ha, "whep_surface_source") %||% "supplied"
    if (nrow(data$grassland_ha) == 0L) {
      out <- whep_carry_access(.als_empty(), data$grassland_ha)
      attr(out, "whep_surface_source") <- src_gh
      return(out)
    }
    res_gh <- .ensure_polity_key(data$grassland_ha) |>
      whep_carry_access(data$grassland_ha)
    attr(res_gh, "whep_surface_source") <- src_gh
    res_gh
  } else {
    .als_read_grassland(data, cell_polity, years, grassland, beyond_horizon)
  }
  if (is.null(raw) || nrow(raw) == 0L) {
    out <- whep_carry_access(.als_empty(), raw, data$grassland_ha)
    attr(out, "whep_surface_source") <- attr(raw, "whep_surface_source") %||%
      grassland
    return(out)
  }
  held_years <- as.integer(attr(raw, "held_years") %||% integer(0L))
  prov <- get_provenance(raw)
  src <- attr(raw, "whep_surface_source") %||% "supplied"
  .check_columns(
    raw,
    c("lon", "lat", "polity_code", "year", "area_ha"),
    "grassland_ha"
  )
  valid_grass <- !is.na(raw$polity_code) &
    is.finite(raw$area_ha) &
    raw$area_ha > 0
  .als_warn_year_gap(years, sort(unique(raw$year[valid_grass])))
  out <- .als_grassland_rows(raw, years) |>
    whep_carry_access(raw, data$grassland_ha)
  attr(out, "held_years") <- held_years
  attr(out, "whep_surface_source") <- src
  if (!is.null(prov)) {
    out <- attach_provenance(out, prov)
  }
  out
}

# Shape a gridded grassland layer onto the support contract. All pasture and
# rangeland is carried on CBS 3000: no intensive/extensive class is inferred.
.als_grassland_rows <- function(raw, years) {
  raw |>
    dplyr::filter(!is.na(.data$polity_code), .data$year %in% years) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = as.character(.data$polity_code),
      item_cbs_code = 3000L,
      year = as.integer(.data$year),
      land_use = "grassland",
      area_ha = .data$area_ha
    )
}

.als_read_grassland <- function(
  data,
  cell_polity,
  years,
  grassland,
  beyond_horizon = "error"
) {
  if (grassland == "gridded_pasture") {
    return(.als_read_gridded_pasture(data, cell_polity, years))
  }
  .als_read_luh2_grassland(data, cell_polity, years, beyond_horizon)
}

# The prepared per-cell pasture + rangeland surface, the same contract
# spatialize_livestock() already consumes. It shares the cropland surface's grid
# and 1851-2023 span, so a full-period run needs no grassland back-fill. Border
# cells are split by the SAME cell_polity crosswalk the cropland side uses.
.als_read_gridded_pasture <- function(data, cell_polity, years) {
  raw <- data$gridded_pasture %||% .n_read_grid_input("gridded_pasture", years)
  src <- attr(raw, "whep_surface_source") %||% "supplied"
  .check_columns(
    raw,
    c("lon", "lat", "year", "pasture_ha", "rangeland_ha"),
    "gridded_pasture"
  )
  filtered <- tibble::as_tibble(raw) |>
    dplyr::filter(.data$year %in% years)
  bad_past <- !is.finite(filtered$pasture_ha) | filtered$pasture_ha < 0
  bad_rang <- !is.finite(filtered$rangeland_ha) | filtered$rangeland_ha < 0
  if (any(bad_past | bad_rang)) {
    n_bad_past <- sum(bad_past)
    n_bad_rang <- sum(bad_rang)
    cli::cli_abort(
      c(
        "{.arg gridded_pasture} contains invalid {.field pasture_ha} or
         {.field rangeland_ha} values.",
        "x" = "{n_bad_past} row{?s} ha{?s/ve} non-finite or negative
               {.field pasture_ha}; {n_bad_rang} row{?s} ha{?s/ve} non-finite
               or negative {.field rangeland_ha}.",
        "i" = "Supply finite, non-negative values (use 0 rather than NA where a
               class is absent)."
      ),
      class = "whep_error_ag_land_input"
    )
  }
  join_cols <- .als_cell_polity_join_cols(cell_polity)
  out <- filtered |>
    dplyr::inner_join(
      dplyr::select(
        cell_polity,
        dplyr::all_of(c(join_cols, "polity_code", "polity_frac"))
      ),
      by = join_cols,
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      year = .data$year,
      area_ha = (.data$pasture_ha + .data$rangeland_ha) * .data$polity_frac
    ) |>
    whep_carry_access(raw, cell_polity)
  attr(out, "whep_surface_source") <- src
  out
}

# Read the gridded LUH2 grassland class under the unified beyond_horizon policy
# shared with read_luh2_landuse() and .luh2_clamped_time_idx() (whep#1822),
# splitting border cells by the SAME cell_polity crosswalk the cropland side
# uses. Uses LUH2's own grassland hectares (`fraction * cell_area_ha`), matching
# `read_luh2_landuse(area_basis = "luh2_fraction")` bit-for-bit natively on
# `(polity_code, year)`.
.als_read_luh2_grassland <- function(
  data,
  cell_polity,
  years,
  beyond_horizon = "error"
) {
  if (length(years) == 0L) {
    if (!is.null(data$states)) {
      return(whep_carry_access(.als_empty(), data$states))
    }
    return(NULL)
  }
  if (!is.null(data$states)) {
    states <- .luh2_resolve_states_years(data$states, years, beyond_horizon)
  } else if (beyond_horizon == "error") {
    states <- .luh2_read_states_source(years = years)
  } else {
    states <- .luh2_read_states_source(
      years = years,
      beyond_horizon = beyond_horizon
    )
  }
  held_years <- as.integer(attr(states, "held_years") %||% integer(0L))
  prov <- get_provenance(states)
  join_cols <- .als_cell_polity_join_cols(cell_polity)
  out <- tibble::as_tibble(states) |>
    .luh2_map_classes() |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::mutate(area_ha = .data$fraction * .cell_area_ha_lat(.data$lat)) |>
    dplyr::inner_join(
      dplyr::select(
        cell_polity,
        dplyr::all_of(c(join_cols, "polity_code", "polity_frac"))
      ),
      by = join_cols,
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      year = .data$year,
      area_ha = .data$area_ha * .data$polity_frac
    ) |>
    whep_carry_access(states, data$states, cell_polity)
  attr(out, "held_years") <- held_years
  attr(out, "whep_surface_source") <- .als_luh2_surface_source(
    !is.null(data$states),
    prov
  )
  if (!is.null(prov)) {
    out <- attach_provenance(out, prov)
  }
  out
}

# Years with cropland support but no grassland support (LUH2 v2h ends before the
# cropland surface does). Named rather than back-filled with a fabricated area.
.als_warn_year_gap <- function(requested, covered) {
  missing <- setdiff(requested, covered)
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "No gridded grassland support for {length(missing)} year{?s}
           ({min(missing)}-{max(missing)}), which carry cropland support only.",
    "i" = "LUH2 v2h ends before the cropland surface does. Supply
           {.field data$grassland_ha} to cover those years."
  ))
  invisible(NULL)
}

# ---- Shared -----------------------------------------------------------------

.als_dt_to_tibble <- function(dt) {
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  tibble::as_tibble(dt)
}

# Sum the two sides onto the support key and drop non-positive area, the
# contract .ni_land_support() (R/n_balance_inputs.R) validates.
.als_finalise <- function(cropland, grassland) {
  dt <- data.table::rbindlist(list(cropland, grassland), use.names = TRUE)
  if (nrow(dt) == 0L) {
    return(whep_carry_access(.als_empty(), cropland, grassland))
  }
  dt <- dt[!is.na(polity_code) & is.finite(area_ha) & area_ha > 0]
  if (nrow(dt) == 0L) {
    return(whep_carry_access(.als_empty(), cropland, grassland))
  }
  dt <- dt[,
    .(area_ha = sum(area_ha)),
    by = c("lon", "lat", "polity_code", "item_cbs_code", "year", "land_use")
  ]
  data.table::setorderv(
    dt,
    c("year", "polity_code", "lon", "lat", "item_cbs_code"),
    na.last = TRUE
  )
  whep_carry_access(.als_dt_to_tibble(dt), cropland, grassland)
}

.als_resolve_validity_native <- function(table, polity_validity) {
  out_of_span <- .als_native_out_of_span(table)
  if (any(out_of_span)) {
    bad_codes <- sort(unique(table$polity_code[out_of_span]))
    bad_years <- table$year[out_of_span]
    fate <- c(
      keep = "kept as-is",
      flag = "kept and flagged in reporting_polity_out_of_span",
      drop = "dropped"
    )[[polity_validity]]
    cli::cli_warn(
      c(
        "!" = "{sum(out_of_span)} row{?s} over {length(bad_codes)}
               polit{?y/ies} did not exist in that row's year (years
               {min(bad_years)}-{max(bad_years)}); they are {fate}.",
        i = "Polity codes: {.val {bad_codes}}."
      ),
      class = "whep_report",
      report_kind = "polity_validity"
    )
  }
  if (polity_validity == "drop") {
    table <- table[!out_of_span, , drop = FALSE]
  } else if (polity_validity == "flag") {
    table <- dplyr::mutate(table, reporting_polity_out_of_span = out_of_span)
  }
  .add_reporting_polity_columns(table)
}

.als_native_out_of_span <- function(table) {
  if (nrow(table) == 0L) {
    return(logical(0L))
  }
  pols <- whep::polities
  idx <- match(table$polity_code, pols$polity_code)
  starts <- as.integer(pols$start_year[idx])
  ends <- as.integer(pols$end_year[idx])
  yr <- as.integer(table$year)
  !is.na(starts) & !is.na(ends) & (yr < starts | yr > ends)
}

.als_empty <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    land_use = character(),
    area_ha = double()
  )
}

.als_format_surface_source <- function(sources) {
  paste0(names(sources), "=", unname(sources), collapse = "; ")
}

.als_crop_allocation_source <- function(data) {
  if (!is.null(data$crop_allocation)) {
    return(attr(data$crop_allocation, "whep_surface_source") %||% "supplied")
  }
  if (!is.null(data$gridded_crops) || !is.null(data$engine_inputs)) {
    return("supplied")
  }
  alias <- .spatial_input_aliases()[["crop_patterns"]]
  .n_surface_source_label("pin", alias, .n_grid_pin_version(alias))
}

.als_luh2_surface_source <- function(supplied_states, prov) {
  if (isTRUE(supplied_states)) {
    return("supplied")
  }
  if (
    !is.null(prov) &&
      nrow(prov) > 0L &&
      rlang::has_name(prov, "input_origin") &&
      rlang::has_name(prov, "input_source_id")
  ) {
    return(paste0(
      "luh2:",
      prov$input_origin[[1L]],
      ":",
      prov$input_source_id[[1L]]
    ))
  }
  "luh2"
}

# ---- Crop area coverage guard (whep#1539) ----------------------------------

.cca_validate_args <- function(n_inputs, ag_land_support, tol) {
  if (!is.data.frame(n_inputs)) {
    cli::cli_abort("{.arg n_inputs} must be a data frame.")
  }
  if (!is.data.frame(ag_land_support)) {
    cli::cli_abort("{.arg ag_land_support} must be a data frame.")
  }
  if (
    !is.numeric(tol) ||
      length(tol) != 1L ||
      !is.finite(tol) ||
      tol < 0
  ) {
    cli::cli_abort(
      "{.arg tol} must be a single finite non-negative number."
    )
  }
  invisible(NULL)
}

.cca_resolve_item_key <- function(n_inputs, ag_land_support) {
  n_has_cbs <- rlang::has_name(n_inputs, "item_cbs_code")
  n_has_prod <- rlang::has_name(n_inputs, "item_prod_code")
  s_has_cbs <- rlang::has_name(ag_land_support, "item_cbs_code")
  s_has_prod <- rlang::has_name(ag_land_support, "item_prod_code")
  if (!n_has_cbs && !n_has_prod) {
    cli::cli_abort(
      "{.arg n_inputs} must contain {.field item_cbs_code} or
       {.field item_prod_code}.",
      class = "whep_missing_column"
    )
  }
  if (!s_has_cbs && !s_has_prod) {
    cli::cli_abort(
      "{.arg ag_land_support} must contain {.field item_cbs_code} or
       {.field item_prod_code}.",
      class = "whep_missing_column"
    )
  }
  if (n_has_cbs && s_has_cbs) {
    return(list(item_col = "item_cbs_code", map_prod_to_cbs = FALSE))
  }
  if (n_has_prod && s_has_prod) {
    return(list(item_col = "item_prod_code", map_prod_to_cbs = FALSE))
  }
  if (n_has_prod && s_has_cbs) {
    return(list(item_col = "item_cbs_code", map_prod_to_cbs = TRUE))
  }
  cli::cli_abort(
    "{.arg n_inputs} carries {.field item_cbs_code} while
     {.arg ag_land_support} carries only {.field item_prod_code}; supply a
     shared item key column.",
    class = "whep_incompatible_item_key"
  )
}

.cca_resolve_n_col <- function(n_inputs) {
  if (rlang::has_name(n_inputs, "n_input_t")) {
    return("n_input_t")
  }
  if (rlang::has_name(n_inputs, "n_t")) {
    return("n_t")
  }
  .check_columns(n_inputs, "n_input_t", "n_inputs")
}

.cca_ensure_polity <- function(tbl, name) {
  has_pol <- rlang::has_name(tbl, "polity_code")
  has_rep <- rlang::has_name(tbl, "reporting_polity_code")
  has_area <- rlang::has_name(tbl, "area_code")
  if (!has_pol && !has_rep && !has_area) {
    .abort_missing_polity_key(tbl, "year", "polity_code", "area_code")
  }
  .check_columns(tbl, "year", name)
  if (nrow(tbl) == 0L) {
    out <- tibble::as_tibble(tbl)
    out$polity_code <- character(0L)
    return(out)
  }
  .ensure_polity_key(
    tbl,
    year_col = "year",
    polity_col = "polity_code",
    area_col = "area_code"
  )
}

.cca_prod_to_cbs_lookup <- function() {
  whep::items_prod_full |>
    dplyr::transmute(
      item_prod_code = .as_integer_quiet(.data$item_prod_code),
      item_cbs_code = .as_integer_quiet(.data$item_cbs_code)
    ) |>
    dplyr::filter(!is.na(.data$item_prod_code), !is.na(.data$item_cbs_code)) |>
    dplyr::distinct(.data$item_prod_code, .data$item_cbs_code)
}

.cca_land_use_mask <- function(land_use, keep_cropland = TRUE) {
  u <- unique(land_use)
  if (isTRUE(keep_cropland)) {
    ok <- u[is.na(u) | tolower(u) == "cropland"]
  } else {
    ok <- u[is.na(u) | tolower(u) != "grassland"]
  }
  land_use %in% ok
}

.cca_crop_n_totals <- function(n_inputs, item_key, n_col, tol) {
  grass <- c(3000L, 3002L, 3003L)
  keep <- rep(TRUE, nrow(n_inputs))
  if (rlang::has_name(n_inputs, "land_use")) {
    keep <- .cca_land_use_mask(n_inputs$land_use, keep_cropland = FALSE)
  }
  pol <- as.character(n_inputs$polity_code[keep])
  yr <- as.integer(n_inputs$year[keep])
  n_val <- as.numeric(n_inputs[[n_col]][keep])
  item_col <- item_key$item_col

  if (isTRUE(item_key$map_prod_to_cbs)) {
    prod_code <- .as_integer_quiet(n_inputs$item_prod_code[keep])
    ok_p <- which(!is.na(prod_code))
    if (length(ok_p) == 0L) {
      return(whep_carry_access(
        tibble::tibble(
          polity_code = character(),
          item_code = integer(),
          year = integer(),
          n_input_t = double()
        ),
        n_inputs
      ))
    }
    raw_dt <- data.table::setDT(list(
      polity_code = pol[ok_p],
      item_prod_code = prod_code[ok_p],
      year = yr[ok_p],
      n_val = n_val[ok_p]
    ))
    lu_dt <- data.table::as.data.table(.cca_prod_to_cbs_lookup())
    joined <- lu_dt[raw_dt, on = "item_prod_code", allow.cartesian = TRUE]
    pol <- joined$polity_code
    yr <- joined$year
    n_val <- joined$n_val
    item_code <- joined$item_cbs_code
  } else {
    item_code <- .as_integer_quiet(n_inputs[[item_col]][keep])
  }

  ok <- !is.na(pol) & !is.na(yr) & !is.na(item_code) & is.finite(n_val)
  if (identical(item_col, "item_cbs_code")) {
    ok <- ok & !(item_code %in% grass)
  }
  idx <- which(ok)
  if (length(idx) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        polity_code = character(),
        item_code = integer(),
        year = integer(),
        n_input_t = double()
      ),
      n_inputs
    ))
  }
  dt <- data.table::setDT(list(
    polity_code = pol[idx],
    item_code = item_code[idx],
    year = yr[idx],
    n_val = n_val[idx]
  ))
  agg <- dt[,
    list(n_input_t = sum(n_val)),
    by = c("polity_code", "item_code", "year")
  ]
  agg <- agg[is.finite(agg$n_input_t) & agg$n_input_t > tol]
  whep_carry_access(.als_dt_to_tibble(agg), n_inputs)
}

.cca_crop_area_totals <- function(ag_land_support, item_col) {
  grass <- c(3000L, 3002L, 3003L)
  keep <- rep(TRUE, nrow(ag_land_support))
  if (rlang::has_name(ag_land_support, "land_use")) {
    keep <- .cca_land_use_mask(ag_land_support$land_use, keep_cropland = TRUE)
  }
  pol <- as.character(ag_land_support$polity_code[keep])
  item_code <- .as_integer_quiet(ag_land_support[[item_col]][keep])
  yr <- as.integer(ag_land_support$year[keep])
  area <- as.numeric(ag_land_support$area_ha[keep])

  ok <- !is.na(pol) & !is.na(yr) & !is.na(item_code) & is.finite(area)
  if (identical(item_col, "item_cbs_code")) {
    ok <- ok & !(item_code %in% grass)
  }
  idx <- which(ok)
  if (length(idx) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        polity_code = character(),
        item_code = integer(),
        year = integer(),
        area_ha = double()
      ),
      ag_land_support
    ))
  }
  dt <- data.table::setDT(list(
    polity_code = pol[idx],
    item_code = item_code[idx],
    year = yr[idx],
    area_ha = area[idx]
  ))
  agg <- dt[,
    list(area_ha = sum(area_ha)),
    by = c("polity_code", "item_code", "year")
  ]
  whep_carry_access(.als_dt_to_tibble(agg), ag_land_support)
}

.cca_empty_result <- function(item_col) {
  out <- tibble::tibble(
    polity_code = character(),
    item_code = integer(),
    year = integer(),
    n_input_t = double(),
    n_input_tg = double(),
    area_ha = double()
  )
  names(out)[names(out) == "item_code"] <- item_col
  out
}

.cca_signal_uncovered <- function(
  uncovered,
  item_col,
  total_crop_n_t,
  action
) {
  n_keys <- nrow(uncovered)
  n_polities <- dplyr::n_distinct(uncovered$polity_code)
  affected_items <- sort(unique(uncovered[[item_col]]))
  total_n_t <- sum(uncovered$n_input_t)
  total_n_tg <- total_n_t / 1e6
  tg_label <- format(signif(total_n_tg, 4), scientific = FALSE, trim = TRUE)
  share_pct <- if (total_crop_n_t > 0) {
    round(100 * total_n_t / total_crop_n_t, 2)
  } else {
    NA_real_
  }
  bullets <- c(
    "!" = "{n_keys} polity-crop-year key{?s} across {n_polities}
           polit{?y/ies} carry {tg_label} Tg N ({round(total_n_t, 2)} t N;
           {share_pct}% of crop N) with zero hectares in
           {.arg ag_land_support}.",
    x = "{cli::qty(length(affected_items))}Affected {.field {item_col}}{?s}:
         {.val {affected_items}}.",
    i = "Zero crop area produces NA per-hectare rates and boundary exceedance
         while cropland totals still reconcile (whep#1539). Check
         {.field surface_source} on {.arg ag_land_support} for a stale
         {.envvar WHEP_*_PATH} override or missing crop allocation coverage."
  )
  if (identical(action, "abort")) {
    cli::cli_abort(
      bullets,
      class = "whep_crop_area_zero_with_n",
      affected_items = affected_items,
      n_polities = n_polities,
      n_keys = n_keys,
      n_input_t = total_n_t,
      n_input_tg = total_n_tg,
      uncovered = uncovered,
      call = rlang::caller_env(2)
    )
  }
  cli::cli_warn(
    bullets,
    class = "whep_crop_area_zero_with_n",
    affected_items = affected_items,
    n_polities = n_polities,
    n_keys = n_keys,
    n_input_t = total_n_t,
    n_input_tg = total_n_tg,
    uncovered = uncovered
  )
}

# A real build_ag_land_support() run over two cells, one of them shared 60/40
# between two polities: 1000 physical cropland ha split 75/25 by a 0.9/0.3
# wheat/barley pattern, and the LUH2 grassland fraction of each cell.
.example_ag_land_support <- function() {
  sources <- c(
    type_cropland = "supplied",
    crop_allocation = "supplied",
    grassland = "supplied"
  )
  out <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, "cropland",  750,
    0.25, 50.25, "AUS-1901-2025", 2513L,          2010L, "cropland",  250,
    0.25, 50.25, "AUS-1901-2025", 3000L,          2010L, "grassland", 1976.55,
    0.75, 50.25, "AUS-1901-2025", 2511L,          2010L, "cropland",  300,
    0.75, 50.25, "AUS-1901-2025", 3000L,          2010L, "grassland", 2371.86,
    0.75, 50.25, "BWA-1966-2025", 2511L,          2010L, "cropland",  200,
    0.75, 50.25, "BWA-1966-2025", 3000L,          2010L, "grassland", 1581.24
  ) |>
    .add_reporting_polity_columns()
  out$surface_source <- rep(.als_format_surface_source(sources), nrow(out))
  attr(out, "whep_surface_source") <- sources
  out
}
