#' Build gridded landuse dataset
#'
#' @description
#' Disaggregate country-level FAOSTAT crop harvested areas to a 0.5-degree
#' grid. This reproduces the core spatialization workflow of the
#' [LandInG](https://github.com/PIK-LPJmL/LandInG) toolbox, adapted to
#' WHEP conventions and tidy data structures.
#'
#' The algorithm follows three main steps:
#' 1. Each crop's country total is distributed to grid cells proportionally
#'    to a spatial reference pattern (e.g. Monfreda) weighted by gridded
#'    cropland extent (e.g. LUH2/HYDE).
#' 2. If total allocated harvested area in any cell exceeds its capacity
#'    (cropland times multi-cropping suitability), excess is iteratively
#'    redistributed using a logit-based transformation.
#' 3. Individual crops are aggregated into crop functional types (CFTs).
#'
#' @param country_areas A tibble with country-level crop harvested areas.
#'   Expected columns:
#'   - `year`: Integer year.
#'   - `area_code`: Country code (numeric, matching WHEP polities).
#'   - `item_prod_code`: FAOSTAT item code for the crop.
#'   - `harvested_area_ha`: Total harvested area in hectares.
#'   - `irrigated_area_ha`: Irrigated harvested area in hectares
#'     (optional, defaults to 0).
#' @param crop_patterns A tibble with per-cell spatial crop patterns.
#'   Expected columns:
#'   - `lon`: Longitude of cell centre.
#'   - `lat`: Latitude of cell centre.
#'   - `item_prod_code`: FAOSTAT item code.
#'   - `harvest_fraction`: Cropping intensity (Monfreda area divided
#'     by reference cropland).
#' @param gridded_cropland A tibble with per-cell cropland extent.
#'   Expected columns:
#'   - `lon`: Longitude of cell centre.
#'   - `lat`: Latitude of cell centre.
#'   - `year`: Integer year.
#'   - `cropland_ha`: Total cropland area in hectares.
#'   - `irrigated_ha`: Irrigated cropland in hectares (optional,
#'     defaults to 0).
#' @param country_grid A tibble mapping grid cells to countries.
#'   Expected columns:
#'   - `lon`: Longitude of cell centre.
#'   - `lat`: Latitude of cell centre.
#'   - `area_code`: Country code.
#'   - `cell_area_frac` (or `polity_frac`, `area_frac`, `country_frac`):
#'     This polity compartment's share of the physical cell, a partition
#'     summing to 1 over the polities that overlap the cell. Required: a
#'     grid carrying no share is refused, because defaulting it to 1 gives
#'     a border cell wholly to one polity. Pass 1 only where the polity
#'     does own the whole cell. A land fraction (`landfrac`) is a
#'     different quantity and is refused rather than reinterpreted.
#'   Optional columns:
#'   - `polycell_id`, `cell_id`: Stable compartment/cell identifiers
#'     preserved in outputs when present.
#'   - `year` or validity intervals (`valid_from`/`valid_to`,
#'     `start_year`/`end_year`, `from_year`/`to_year`) for historical,
#'     time-varying polity overlays. The start bound is inclusive; the end
#'     bound is **exclusive at a succession** and **inclusive at the open
#'     end**, so 2014 selects `"RUS-2014-2025"` and not `"RUS-1991-2014"`,
#'     while 2025 still selects `"RUS-2014-2025"` because no later interval of
#'     that compartment follows it. See [polities] for the full rule.
#' @param config Named list of optional extras. Unknown keys raise
#'   an error. Recognised keys:
#'   - `years`: Integer vector of years to spatialize. If `NULL`
#'     (default), all years present in `country_areas` are processed.
#'     When supplied, `country_areas`, `gridded_cropland`, and
#'     `type_cropland` are filtered to this set before processing.
#'   - `cft_mapping`: A tibble mapping FAOSTAT items to CFT names
#'     (`item_prod_code`, `cft_name`). If `NULL`, no CFT aggregation
#'     is performed and individual crop results are returned.
#'   - `type_cropland`: A tibble with per-cell, per-year, per-type
#'     cropland (`lon`, `lat`, `year`, `luh2_type`, `type_ha`,
#'     `type_irrig_ha`). When provided alongside `type_mapping`,
#'     each crop is allocated only into cells containing its LUH2
#'     type. If `NULL`, falls back to total cropland.
#'   - `type_mapping`: A tibble (`item_prod_code`, `luh2_type`) that
#'     maps each crop to its LUH2 type. If `NULL`, type-aware
#'     allocation is disabled even when `type_cropland` is provided.
#'   - `multicropping`: A tibble with per-cell multi-cropping
#'     suitability factors. Required columns: `lon`, `lat`,
#'     `mc_rainfed`, `mc_irrigated`. An optional `year` column
#'     keys factors to year (one row per cell per year); when
#'     present, the table is filtered to the current year before
#'     the capacity constraint is applied. When absent, the table
#'     is treated as a static spatial layer applied to every year.
#'     If `NULL` (default), the capacity constraint still runs with
#'     `mc_rainfed = mc_irrigated = 1` (harvested area capped at
#'     physical cropland).
#'   - `max_iterations`: Maximum iterations for the redistribution
#'     loop. Default: `1000L`.
#'   - `polity_support`: the unfolded polity support, used to reconcile
#'     `country_areas`' polity vintage with a year-aware `country_grid`'s.
#'     Absent, the reconciliation is skipped, which is correct for a snapshot
#'     grid. See [read_polycell_support()].
#'   - `pattern_signal_floor`: The `harvest_fraction` below which a
#'     `crop_patterns` cell is treated as float underflow rather than an
#'     allocated area, and zeroed before the placement weights are formed.
#'     Default `1e-12`, argued from EarthStat's own float32 precision in
#'     `.crop_pattern_signal_floor()`. `0` restores the untoleranced
#'     behaviour of whep#1070, in which a (country, crop) whose whole
#'     pattern is underflow is placed proportional to that underflow instead
#'     of uniformly.
#'   - `expansion_mode`: Cell-expansion policy when a crop's pattern cells
#'     cannot hold its target after redistribution, `"none"` (default) or
#'     `"expand_after_threshold"`. Can also be passed directly via the
#'     top-level `expansion_mode` argument.
#'   - `expansion_threshold`: Under `expansion_mode = "none"` (default),
#'     defunct and dropped with a warning (whep#1001) so legacy runs stay
#'     unchanged. Under `expansion_mode = "expand_after_threshold"`, the
#'     positive integer iteration after which remaining capacity overflow
#'     expands into same-polity cells with remaining cropland capacity headroom
#'     (default `100L`, matching LandInG's `redist_exp_thresh`).
#'   - `area_key`: Which area code the output is keyed on, `"grid"`
#'     (default) or `"polity_area"`. See *Which area code the output is
#'     keyed on*.
#'   - `mc_factor`: Which multi-cropping factor sets the capacity
#'     ceiling of a granted-depth compartment, `"unit"` (default) or
#'     `"national"`. See *The capacity ceiling and its breach*. A grid
#'     with no `level_polity_code` has no unit, so the two are the same
#'     table there and a level-0 run is unaffected.
#'   - `pattern_extension`: `"none"` (default) or `"granted_units"`.
#'     Under `"granted_units"`, a granted-depth compartment carrying no
#'     `crop_patterns` row for an item the national table gives it a
#'     target for gains one at `harvest_fraction = 0`, so the crop is
#'     placed uniformly over that unit's cropland of its LUH2 type
#'     instead of being dropped. Level-0 rows are never extended.
#'
#' @param expansion_mode Character scalar selecting whether crops may expand
#'   beyond their `crop_patterns` cells when capacity ceilings bind: `"none"`
#'   (default, bit-for-bit legacy behaviour where pattern cells keep the crop
#'   and overloaded ceilings give way) or `"expand_after_threshold"` (after
#'   `expansion_threshold` iterations, remaining overflow expands into
#'   same-polity cells with positive cropland capacity headroom). Validated
#'   with [rlang::arg_match()].
#'
#' @return A tibble with gridded crop (or CFT) harvested areas.
#'   Columns:
#'   - `lon`, `lat`: Cell centre coordinates.
#'   - `year`: Integer year.
#'   - `area_code`: WHEP polity code for this cell compartment.
#'   - `polity_area_code`, `reporting_polity_code`,
#'     `reporting_polity_name`, `reporting_polity_has_geometry`: Polity
#'     metadata for `area_code`.
#'   - `grid_area_code`: Only under `area_key = "polity_area"`; the
#'     reporting code the engine allocated on.
#'   - `polycell_id`, `cell_id`: Preserved when supplied in
#'     `country_grid`.
#'   - `crop_name` or `cft_name`: Crop or CFT identifier.
#'   - `rainfed_ha`: Rainfed harvested area in the cell.
#'   - `irrigated_ha`: Irrigated harvested area in the cell.
#'
#'   The per-compartment capacity breach is a second table and is
#'   therefore **not** returned here: this function's return value is a
#'   contract two in-package consumers and every `run_spatialize()` caller
#'   already depend on, and an attribute would ride through every dplyr
#'   verb into comparisons that are about the allocation. Allocate at a
#'   granted depth with [allocate_level_crops()], which returns the breach
#'   beside the allocation. See *The capacity ceiling and its breach*.
#'
#' @section The capacity ceiling and its breach:
#' The ceiling is soft: `.redistribute_country_dt()` rescales every crop
#' back to its target after the logit passes, so where a compartment's
#' cells cannot hold the target the target wins and the ceiling gives
#' way. That excess is measured rather than absorbed, and returned as the
#' `breach` table of [allocate_level_crops()]: one row per compartment,
#' cell, item and `mc_basis`, with `rf_over` and `ir_over` in hectares,
#' which T14's reconciliation consumes as a table and never as warning
#' text. A cell's ceiling
#' is shared by every item in it, so the cell's excess is attributed to
#' items **pro rata by their allocated area** -- no other split is
#' available, and summing the rows of a cell recovers its excess exactly.
#'
#' `mc_basis` records which multi-cropping factor the row was scored
#' against. Rows carrying a `level_polity_code` are scored twice: at
#' `"national"`, the factor the `multicropping` layer supplies (which is
#' a national figure broadcast to every cell, so it inflates a unit's
#' breach by construction), and at `"unit"`, the unit's own implied
#' intensity -- its whole allocated harvested area over the same physical
#' cropland the ceiling uses, floored at 1 because a factor below 1 would
#' forbid single cropping on land that exists. `in_force` marks the basis
#' `mc_factor` selected, which is the one the redistribution ran against.
#'
#' The unit factor makes a unit's *aggregate* ceiling equal its own
#' allocation by construction, so a breach at `"unit"` is always a
#' within-unit concentration, never a shortfall of the unit as a whole;
#' that is the difference the pair of bases exists to show. The plan
#' phrases the unit factor as unit harvested over unit *herbaceous* LUH2
#' cropland; the ceiling carries no LUH2 type split, so it is computed
#' over the same cropland the ceiling itself multiplies, and a
#' herbaceous-only denominator would leave the two inconsistent.
#'
#' @section Polity-native geographic matching:
#' When both `country_areas` and `country_grid` supply `polity_code`, the
#' engine matches exact polity strings, without requiring `area_code`.
#' Numeric `area_code` columns, if also present, are source metadata and are
#' excluded from allocation. The output retains `polity_code` and does not
#' reconstruct identity from a numeric aggregation bucket.
#'
#' Native outputs record `method_weight_rainfed` and `method_weight_irrigated`
#' for the initial weighting before capacity redistribution: `"crop_pattern"`,
#' `"cropland_proportional"` when pattern potential is zero, or `"no_land"`
#' when that regime has no allocatable land. A supplied `method_irrigation`
#' is retained. CFT aggregation lists distinct constituent method labels,
#' sorted and separated by semicolons; it does not select a new method.
#'
#' Polity targets must be unique per polity, year and crop. Missing identity,
#' mixed native/legacy inputs, duplicate polity cells in a year and targets
#' with no support in their year abort explicitly. Harvested-area targets
#' must be finite and nonnegative. Native grids may be static or carry
#' explicit years or one complete validity-interval pair; supplied dates must
#' be finite whole years, and annual dates must fall inside any supplied
#' half-open interval. Missing bounds cannot silently extend native support.
#' A predecessor relationship
#' alone never moves a target onto a different polity's cells. Resolve source
#' geography to its faithful reporting territory before calling the engine.
#'
#' Numeric targets with a numeric grid retain the legacy path even when the
#' grid also carries polity labels as metadata. Supplying `polity_code` on the
#' targets opts into native identity and requires it on the grid too.
#'
#' This native path currently supports level-0 allocation and
#' `config$area_key = "grid"` only. The numeric-key path remains available for
#' legacy inputs; its vintage reconciliation is not applied to native inputs.
#' Regional and subnational pipeline migration is tracked in WHEP issues
#' 458 and 1483.
#'
#' @section Which area code the output is keyed on:
#' The chain allocates *from* a national table keyed on `area_code` and
#' *into* a `country_grid` keyed the same way, so both sides speak the raw
#' reporting vocabulary the grid was rasterized in. WHEP's polity-keyed
#' national tables are aggregated on `polity_area_code` instead, a bucket
#' that a reporting code need not equal: `276` Sudan and `277` South Sudan
#' both fall in bucket `206`. Every such output row therefore carries two
#' territorial keys that disagree, and whether a consumer joins on
#' `area_code` or on `polity_area_code` decides whether Sudan exists in its
#' result (whep#582).
#'
#' `area_key` selects which of the two the output carries. It is not a
#' fallback: `"grid"` is the default, reproduces today's codes
#' bit-for-bit, and warns naming the codes that cannot join;
#' `"polity_area"` resolves each code through [polity_area_crosswalk] before
#' the polity columns are attached, so `area_code` and `polity_area_code` agree
#' in every row.
#'
#' Under `"polity_area"` the raw reporting code is **carried, not
#' replaced**: the output gains `grid_area_code`, joined with `+` where two
#' reporting areas of one bucket meet in a cell and their rows collapse. So
#' the fold stays recoverable at the join rather than baked into the output,
#' the shape [build_cell_polity()] adopted for the same reason (whep#579).
#'
#' @section Methodology:
#' This function reimplements the spatial crop allocation from the LandInG
#' toolbox (Ostberg et al. 2023, doi:10.5194/gmd-16-3375-2023) with the
#' following extensions:
#' \itemize{
#'   \item LUH2 crop-functional-type constraints (\code{type_cropland} +
#'     \code{type_mapping} parameters) restrict each crop to cells
#'     containing its LUH2 type (c3ann, c4ann, c3per, c3nfx). LandInG
#'     allocates to total cropland without type constraints.
#'   \item MIRCA2000 crop-specific irrigated fractions (Portmann et al.
#'     2010) for irrigation distribution, falling back to
#'     LUH2-proportional allocation.
#' }
#'
#' @section Data sources:
#' \itemize{
#'   \item Country areas: FAOSTAT QCL via \code{\link{build_primary_production}}
#'   \item Crop patterns: EarthStat / Monfreda et al. (2008)
#'   \item Gridded cropland: LUH2 v2h (Hurtt et al. 2020)
#'   \item Irrigation: MIRCA2000 (Portmann et al. 2010) + LUH2
#' }
#'
#' @export
#'
#' @examples
#' # Minimal example with toy data
#' country_areas <- tibble::tribble(
#'   ~year, ~polity_code, ~item_prod_code, ~harvested_area_ha,
#'   2000L, "ARM-1991-2025", 15L, 1000
#' )
#' crop_patterns <- tibble::tribble(
#'   ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
#'   0.25, 50.25, 15L, 0.6,
#'   0.75, 50.25, 15L, 0.4
#' )
#' gridded_cropland <- tibble::tribble(
#'   ~lon, ~lat, ~year, ~cropland_ha,
#'   0.25, 50.25, 2000L, 800,
#'   0.75, 50.25, 2000L, 500
#' )
#' country_grid <- tibble::tribble(
#'   ~lon, ~lat, ~polity_code, ~cell_area_frac,
#'   0.25, 50.25, "ARM-1991-2025", 1,
#'   0.75, 50.25, "ARM-1991-2025", 1
#' )
#' build_gridded_landuse(
#'   country_areas, crop_patterns, gridded_cropland, country_grid,
#'   config = list(years = 2000L)
#' )
build_gridded_landuse <- function(
  country_areas,
  crop_patterns,
  gridded_cropland,
  country_grid,
  config = list(),
  expansion_mode = c("none", "expand_after_threshold")
) {
  mode_supplied <- !missing(expansion_mode)
  expansion_mode <- rlang::arg_match(expansion_mode)
  if (
    mode_supplied &&
      is.list(config) &&
      !is.null(config$expansion_mode) &&
      !identical(config$expansion_mode, expansion_mode)
  ) {
    cli::cli_abort(
      paste0(
        "Conflicting {.arg expansion_mode} ({.val {expansion_mode}}) and ",
        "{.code config$expansion_mode} ({.val {config$expansion_mode}})."
      ),
      class = "whep_spe_invalid_config"
    )
  }
  if (mode_supplied && is.list(config)) {
    config$expansion_mode <- expansion_mode
  }
  .gridded_landuse_parts(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config
  )$allocation
}

#' The engine, returning its diagnostics beside the allocation.
#'
#' `build_gridded_landuse()` is this function's `allocation` element and
#' nothing else, so the exported return value keeps the exact shape,
#' classes and attributes it has always had; `allocate_level_crops()` calls
#' this one and returns `breach` as a table of its own.
#' @noRd
.gridded_landuse_parts <- function(
  country_areas,
  crop_patterns,
  gridded_cropland,
  country_grid,
  config = list()
) {
  orig_ca <- country_areas
  orig_cp <- crop_patterns
  orig_cl <- gridded_cropland
  orig_cg <- country_grid
  orig_tc <- if (is.list(config)) config$type_cropland else NULL
  orig_tm <- if (is.list(config)) config$type_mapping else NULL
  orig_mc <- if (is.list(config)) config$multicropping else NULL
  orig_ps <- if (is.list(config)) config$polity_support else NULL
  orig_cft <- if (is.list(config)) config$cft_mapping else NULL
  country_areas <- .spatial_as_tibble(country_areas)
  crop_patterns <- .spatial_as_tibble(crop_patterns)
  gridded_cropland <- .spatial_as_tibble(gridded_cropland)
  country_grid <- .spatial_as_tibble(country_grid)
  country_areas <- .promote_reporting_polity(country_areas)
  country_grid <- .promote_reporting_polity(country_grid)
  .check_crop_polity_keys(country_areas, country_grid)
  native <- rlang::has_name(country_areas, "polity_code") &&
    rlang::has_name(country_grid, "polity_code")
  if (native) {
    country_areas <- dplyr::select(country_areas, -dplyr::any_of("area_code"))
    country_grid <- dplyr::select(country_grid, -dplyr::any_of("area_code"))
  }
  .validate_landuse_inputs(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    geo_col = if (native) "polity_code" else "area_code"
  )
  .check_valid_years(country_areas$year, "country_areas$year")
  country_grid <- .normalize_country_grid(country_grid)
  config <- .resolve_landuse_config(config)
  if (native && config$area_key != "grid") {
    cli::cli_abort(
      "Polity-native allocation cannot be folded to numeric area buckets.",
      class = "whep_polity_key"
    )
  }
  years <- config$years
  cft_mapping <- .spatial_as_tibble(config$cft_mapping)
  type_cropland <- .spatial_as_tibble(config$type_cropland)
  type_mapping <- .spatial_as_tibble(config$type_mapping)
  multicropping <- .spatial_as_tibble(config$multicropping)
  max_iterations <- config$max_iterations

  if (!is.null(cft_mapping)) {
    if (!is.data.frame(cft_mapping)) {
      cli::cli_abort("{.arg cft_mapping} must be a data frame.")
    }
    .check_columns(
      cft_mapping,
      c("item_prod_code", "cft_name"),
      "cft_mapping"
    )
    .assert_unique_cft_mapping(cft_mapping)
  }
  if (!is.null(multicropping)) {
    .check_multicropping_input(multicropping)
  }
  .check_unique_keys(
    crop_patterns,
    c("lon", "lat", "item_prod_code"),
    "crop_patterns"
  )
  .check_unique_keys(
    gridded_cropland,
    c("lon", "lat", "year"),
    "gridded_cropland"
  )
  if (!is.null(type_cropland)) {
    .check_columns(
      type_cropland,
      c("lon", "lat", "year", "luh2_type", "type_ha", "type_irrig_ha"),
      "type_cropland"
    )
    .check_unique_keys(
      type_cropland,
      c("lon", "lat", "year", "luh2_type"),
      "type_cropland"
    )
    .check_cropland_bounds(
      type_cropland,
      "type_ha",
      "type_irrig_ha",
      "type_cropland"
    )
  }
  if (!is.null(type_mapping)) {
    .check_columns(
      type_mapping,
      c("item_prod_code", "luh2_type"),
      "type_mapping"
    )
  }

  country_areas <- .ensure_irrigation_cols(country_areas)
  if (native) {
    ir_area <- country_areas$irrigated_area_ha
    if (!is.numeric(ir_area) || any(!is.finite(ir_area)) || any(ir_area < 0)) {
      cli::cli_abort(
        "Native crop targets require finite, nonmissing nonnegative \\
         {.field irrigated_area_ha}.",
        class = "whep_polity_key"
      )
    }
  }
  # DELIBERATELY UNGUARDED AT LEVEL 0. `.check_irrigation_within_area()` runs
  # only where the national table states UNIT targets -- the granted-depth
  # path this epic adds, where nothing is pinned and no caller exists yet.
  # Applying it to a container-keyed table would turn inputs that produce
  # output today into an abort, which is a fail-loud-vs-continue change on a
  # published path: a science decision, not a mechanical one, and out of this
  # task's scope. `allocate_level_crops()` runs the same check on the
  # container-keyed table it is handed, before it splits it into units.
  if (rlang::has_name(country_areas, "level_polity_code")) {
    .check_irrigation_within_area(country_areas)
  }
  if (!is.null(years)) {
    years <- sort(unique(as.integer(years)))
    filtered <- .filter_landuse_years(
      years,
      country_areas,
      gridded_cropland,
      type_cropland
    )
    country_areas <- filtered$country_areas
    gridded_cropland <- filtered$gridded_cropland
    type_cropland <- filtered$type_cropland
  }
  if (native && any(country_areas$irrigated_area_ha > 0, na.rm = TRUE)) {
    .check_polity_prepared_water(
      list(
        country_areas = country_areas,
        gridded_cropland = gridded_cropland,
        country_grid = country_grid
      ),
      years = years
    )
  }
  gridded_cropland <- .ensure_gridded_irrigation(gridded_cropland)
  .check_cropland_bounds(
    gridded_cropland,
    "cropland_ha",
    "irrigated_ha",
    "gridded_cropland"
  )

  # Reconcile the national table's polity vintage with the grid's before the
  # match is judged. Where the grid is year-aware the two disagree by
  # construction -- `country_areas` reports successors the support does not yet
  # hold, and names the predecessor in the year it dissolved -- and the rows
  # would be dropped whole (whep#1004).
  #
  # `config$polity_support` is the UNFOLDED support. It cannot be recovered
  # from `country_grid`: `.level0_fold_epochs()` summarises `polity_code` away,
  # so a reconciler handed the grid alone silently does nothing. Absent, this
  # is a no-op and the snapshot default is unchanged.
  if (native) {
    .check_crop_polity_support(country_areas, country_grid)
  } else {
    reconciled <- .level0_reconcile_vintage(
      country_areas,
      country_grid,
      config$polity_support
    )
    .warn_grid_missing_reporters(
      reconciled$national,
      reconciled$grid,
      "harvested_area_ha",
      "ha of harvested area"
    )
    country_areas <- .spatial_encode_legacy(reconciled$national) |>
      .sum_rekeyed_national()
    country_grid <- .spatial_encode_legacy(reconciled$grid)
  }

  # Build type lookup: item_prod_code -> luh2_type
  type_lookup <- NULL
  if (!is.null(type_cropland) && !is.null(type_mapping)) {
    type_lookup <- dplyr::select(
      type_mapping,
      item_prod_code,
      luh2_type
    ) |>
      dplyr::distinct()
  }

  years <- sort(unique(country_areas$year))
  n_workers <- config$n_workers

  # Year-invariant work — done once, shared across the year loop.
  # Cartesian: cells × crops. Per-year work just joins cropland_ha onto this.
  country_grid_is_dynamic <- .country_grid_is_dynamic(
    country_grid
  )
  base_grid_cp <- if (country_grid_is_dynamic) {
    NULL
  } else {
    .build_base_grid_cp(
      country_grid,
      crop_patterns,
      type_lookup,
      config$pattern_signal_floor
    )
  }

  opts <- list(
    max_iterations = max_iterations,
    mc_factor = config$mc_factor,
    pattern_extension = config$pattern_extension,
    expansion_mode = config$expansion_mode,
    expansion_threshold = config$expansion_threshold,
    type_lookup = type_lookup,
    native = native
  )

  ca_by_yr <- split(seq_len(nrow(country_areas)), country_areas$year)
  cl_by_yr <- split(seq_len(nrow(gridded_cropland)), gridded_cropland$year)
  tc_by_yr <- if (!is.null(type_cropland)) {
    split(seq_len(nrow(type_cropland)), type_cropland$year)
  }
  mc_has_year <- !is.null(multicropping) && "year" %in% names(multicropping)
  mc_by_yr <- if (mc_has_year) {
    split(seq_len(nrow(multicropping)), multicropping$year)
  }
  mc_keep_cols <- if (mc_has_year) {
    setdiff(names(multicropping), "year")
  }

  .spatialize_one <- function(yr) {
    country_grid_yr <- .filter_country_grid_year(country_grid, yr)
    if (nrow(country_grid_yr) == 0L) {
      cli::cli_abort("No {.arg country_grid} rows valid for year {yr}.")
    }
    yr_key <- as.character(yr)
    ca_yr <- country_areas[ca_by_yr[[yr_key]] %||% integer(0L), , drop = FALSE]
    cl_yr <- gridded_cropland[
      cl_by_yr[[yr_key]] %||% integer(0L),
      ,
      drop = FALSE
    ]
    tc_yr <- if (!is.null(type_cropland)) {
      type_cropland[tc_by_yr[[yr_key]] %||% integer(0L), , drop = FALSE]
    }
    mc_yr <- if (mc_has_year) {
      multicropping[
        mc_by_yr[[yr_key]] %||% integer(0L),
        mc_keep_cols,
        drop = FALSE
      ]
    } else {
      multicropping
    }
    .spatialize_year(
      yr,
      country_areas = ca_yr,
      base_grid_cp = if (country_grid_is_dynamic) {
        .build_base_grid_cp(
          country_grid_yr,
          crop_patterns,
          type_lookup,
          config$pattern_signal_floor
        )
      } else {
        base_grid_cp
      },
      cropland = cl_yr,
      country_grid = country_grid_yr,
      type_cropland_yr = tc_yr,
      multicropping = mc_yr,
      opts = opts
    )
  }

  if (length(years) == 0L) {
    result <- .empty_spatialize_alloc(country_grid, country_areas, native)
    breach <- .empty_spatialize_breach(country_grid, country_areas)
  } else {
    parts <- if (n_workers > 1L && .Platform$OS.type != "windows") {
      par_parts <- parallel::mclapply(
        years,
        .spatialize_one,
        mc.cores = n_workers
      )
      .check_worker_parts(par_parts, years)
      par_parts
    } else {
      purrr::map(years, .spatialize_one)
    }
    result <- data.table::rbindlist(
      purrr::map(parts, "allocation"),
      fill = TRUE
    )
    breach <- data.table::rbindlist(purrr::map(parts, "breach"), fill = TRUE)
    rm(parts)
  }

  if (!is.null(cft_mapping)) {
    result <- .aggregate_to_cft(result, cft_mapping)
  }

  if (native) {
    return(list(
      allocation = whep_carry_access(
        .spatial_as_tibble(result),
        orig_ca,
        orig_cp,
        orig_cl,
        orig_cg,
        orig_tc,
        orig_tm,
        orig_mc,
        orig_ps,
        orig_cft
      ),
      breach = whep_carry_access(
        .spatial_as_tibble(breach),
        orig_ca,
        orig_cp,
        orig_cl,
        orig_cg,
        orig_tc,
        orig_tm,
        orig_mc,
        orig_ps
      )
    ))
  }
  out <- .spatial_decode_legacy(result) |>
    .spatialize_apply_area_key(
      config$area_key,
      c("rainfed_ha", "irrigated_ha")
    ) |>
    .add_reporting_polity_columns() |>
    whep_carry_access(
      orig_ca,
      orig_cp,
      orig_cl,
      orig_cg,
      orig_tc,
      orig_tm,
      orig_mc,
      orig_ps,
      orig_cft
    )
  breach_out <- .spatial_decode_legacy(breach) |>
    whep_carry_access(
      orig_ca,
      orig_cp,
      orig_cl,
      orig_cg,
      orig_tc,
      orig_tm,
      orig_mc,
      orig_ps
    )
  list(allocation = out, breach = breach_out)
}

.spatial_as_tibble <- function(x) {
  if (!is.data.frame(x)) {
    return(x)
  }
  if (tibble::is_tibble(x) && is.null(attr(x, ".internal.selfref"))) {
    return(x)
  }
  cols <- if (length(x) == 0L) {
    stats::setNames(list(), character())
  } else {
    .subset(x, seq_along(x))
  }
  out <- tibble::new_tibble(cols, nrow = nrow(x))
  whep_carry_access(out, x)
}

.check_worker_parts <- function(parts, years) {
  failed <- vapply(
    parts,
    \(p) inherits(p, "try-error") || is.null(p),
    logical(1L)
  )
  if (!any(failed)) {
    return(invisible(parts))
  }
  bad_yrs <- years[failed]
  first_err <- parts[[which(failed)[[1L]]]]
  err_msg <- if (inherits(first_err, "try-error")) {
    cond <- attr(first_err, "condition")
    if (inherits(cond, "condition")) {
      conditionMessage(cond)
    } else {
      as.character(first_err)
    }
  } else {
    "Worker terminated without returning a result."
  }
  cli::cli_abort(
    c(
      "Parallel spatialization failed for {length(bad_yrs)} year{?s}: \\
       {.val {bad_yrs}}.",
      x = "{err_msg}"
    ),
    class = "whep_spatialize_worker_error"
  )
}

.empty_spatialize_alloc <- function(country_grid, country_areas, native) {
  id_cols <- .compartment_id_cols(country_grid)
  cols <- c(
    list(year = integer()),
    stats::setNames(
      lapply(id_cols, \(nm) country_grid[[nm]][0L]),
      id_cols
    ),
    list(
      lon = numeric(),
      lat = numeric(),
      item_prod_code = country_areas$item_prod_code[0L],
      rainfed_ha = numeric(),
      irrigated_ha = numeric()
    )
  )
  if (isTRUE(native)) {
    cols$method_weight_rainfed <- character()
    cols$method_weight_irrigated <- character()
    if (rlang::has_name(country_areas, "method_irrigation")) {
      cols$method_irrigation <- as.character(
        country_areas$method_irrigation[0L]
      )
    }
  }
  tibble::new_tibble(cols, nrow = 0L)
}

.empty_spatialize_breach <- function(country_grid, country_areas) {
  cell_cols <- .compartment_cell_cols(country_grid)
  cols <- c(
    list(year = integer()),
    stats::setNames(
      lapply(cell_cols, \(nm) country_grid[[nm]][0L]),
      cell_cols
    ),
    list(
      item_prod_code = country_areas$item_prod_code[0L],
      rf_over = numeric(),
      ir_over = numeric(),
      mc_basis = character(),
      in_force = logical()
    )
  )
  tibble::new_tibble(cols, nrow = 0L)
}

.spatial_encode_legacy <- function(df) {
  out <- .spatial_as_tibble(df) |>
    dplyr::select(-dplyr::any_of("polity_code"))
  pos <- match("area_code", names(out))
  out <- dplyr::mutate(out, polity_code = as.character(.data$area_code)) |>
    dplyr::select(-"area_code")
  if (!is.na(pos)) {
    out <- .nb_relocate_pos(out, "polity_code", pos)
  }
  whep_carry_access(out, df)
}

.spatial_decode_legacy <- function(df) {
  out <- .spatial_as_tibble(df)
  if (!rlang::has_name(out, "polity_code")) {
    return(out)
  }
  pos <- match("polity_code", names(out))
  out <- dplyr::mutate(out, area_code = as.integer(.data$polity_code)) |>
    dplyr::select(-"polity_code")
  if (!is.na(pos)) {
    out <- .nb_relocate_pos(out, "area_code", pos)
  }
  whep_carry_access(out, df)
}

.spatial_legacy_rename_in <- function(x) {
  if (data.table::is.data.table(x)) {
    out <- data.table::copy(x)
    data.table::setnames(out, "area_code", "polity_code")
    return(out)
  }
  dplyr::rename(x, polity_code = "area_code")
}

.spatial_legacy_rename_out <- function(x) {
  if (data.table::is.data.table(x)) {
    out <- data.table::copy(x)
    data.table::setnames(out, "polity_code", "area_code")
    return(out)
  }
  dplyr::rename(x, area_code = "polity_code")
}

# --- Private helpers ----------------------------------------------------------

#' Spatialize a single year using data.table for all crops at once.
#'
#' Returns a list of two tibbles: `allocation`, the year's gridded rows,
#' and `breach`, the per-compartment capacity excess at both
#' multi-cropping bases.
#' @noRd
.spatialize_year <- function(
  yr,
  country_areas,
  base_grid_cp,
  cropland,
  country_grid,
  type_cropland_yr = NULL,
  multicropping,
  opts
) {
  t_alloc0 <- proc.time()[["elapsed"]]

  ca <- data.table::as.data.table(country_areas)
  # THE ALLOCATION KEY. Every denominator, join and target below groups on
  # exactly the grain the NATIONAL TABLE is keyed at -- the container alone,
  # or the container and its unit -- never on the grid's. A unit-keyed grid
  # under a container-keyed national table is the pattern-implied split and
  # must stay one national total; grouping on the grid there would hand every
  # unit the container's whole total.
  alloc_cols <- .alloc_target_cols(ca, base_grid_cp)
  opts$alloc_cols <- alloc_cols
  base_grid_cp <- .extend_base_grid_pattern(
    base_grid_cp,
    country_grid,
    ca,
    opts
  )
  grid_cp <- .spatialize_cell_potential(
    base_grid_cp,
    cropland,
    type_cropland_yr,
    alloc_cols,
    yr
  )

  # THE ALLOCATION KEY IS SPELLED OUT IN BOTH GRAINS, ON PURPOSE.
  # `.alloc_target_cols()` decides which grain is in force; the join and the
  # share denominators below then write that grain as a LITERAL `on =` /
  # `by =` instead of passing the vector. The territorial join audit
  # (`R/join_audit.R`) reads keys exactly as written, so `on = alloc_cols`
  # resolves to `<dynamic>` and takes the engine's core allocation join --
  # the most important territorial grouping in the spatialization -- out of
  # the gate that exists to watch it. `test_join_audit.R` pins both spellings
  # against `.alloc_target_cols()`, so they cannot drift away from it.
  unit_keyed <- "level_polity_code" %in% alloc_cols

  # Join country_areas (cartesian: each polity-crop gets its cells)
  dat <- if (unit_keyed) {
    grid_cp[
      ca,
      on = .(polity_code, level_polity_code, item_prod_code),
      nomatch = NA
    ]
  } else {
    grid_cp[ca, on = .(polity_code, item_prod_code), nomatch = NA]
  }
  if (anyNA(dat$harvested_area_ha)) {
    dat <- dat[!is.na(harvested_area_ha)]
  }

  # Compute allocation for ALL (polity, crop) pairs in one pass
  dat[, `:=`(
    rf_potential = harvest_fraction * rainfed_ha,
    ir_potential = harvest_fraction * irrigated_ha
  )]
  if (unit_keyed) {
    dat[,
      `:=`(
        rf_pot_sum = sum(rf_potential, na.rm = TRUE),
        ir_pot_sum = sum(ir_potential, na.rm = TRUE),
        rainfed_sum = sum(rainfed_ha, na.rm = TRUE),
        irrigated_sum = sum(irrigated_ha, na.rm = TRUE)
      ),
      by = .(polity_code, level_polity_code, item_prod_code)
    ]
  } else {
    dat[,
      `:=`(
        rf_pot_sum = sum(rf_potential, na.rm = TRUE),
        ir_pot_sum = sum(ir_potential, na.rm = TRUE),
        rainfed_sum = sum(rainfed_ha, na.rm = TRUE),
        irrigated_sum = sum(irrigated_ha, na.rm = TRUE)
      ),
      by = .(polity_code, item_prod_code)
    ]
  }
  dat[, `:=`(
    rf_uniform = data.table::fifelse(
      rainfed_sum > 0,
      rainfed_ha / rainfed_sum,
      0
    ),
    ir_uniform = data.table::fifelse(
      irrigated_sum > 0,
      irrigated_ha / irrigated_sum,
      0
    )
  )]
  dat[, rainfed_target := harvested_area_ha - irrigated_area_ha]
  dat[, `:=`(
    allocated_rf = data.table::fifelse(
      rf_pot_sum > 0,
      rf_potential / rf_pot_sum * rainfed_target,
      rf_uniform * rainfed_target
    ),
    allocated_ir = data.table::fifelse(
      ir_pot_sum > 0,
      ir_potential / ir_pot_sum * irrigated_area_ha,
      ir_uniform * irrigated_area_ha
    )
  )]

  # Surface (country, crop) pairs whose national area cannot be allocated
  # (no matching grid cell / only zero-cropland cells) before the filter
  # below silently drops them.
  .warn_unallocated_crops(dat, yr, alloc_cols, native = isTRUE(opts$native))

  method_cols <- character()
  if (isTRUE(opts$native)) {
    dat <- .stamp_native_weights(dat)
    method_cols <- .spatial_method_cols(dat)
  }
  result <- dat[
    allocated_rf > 0 | allocated_ir > 0,
    c(
      .compartment_id_cols(dat),
      "lon",
      "lat",
      "item_prod_code",
      "allocated_rf",
      "allocated_ir",
      method_cols
    ),
    with = FALSE
  ]
  data.table::setnames(
    result,
    c("allocated_rf", "allocated_ir"),
    c("rainfed_ha", "irrigated_ha")
  )

  t_alloc <- round(proc.time()[["elapsed"]] - t_alloc0, 2)

  # Capacity constraint (keep dplyr version for now; can be dt-optimised later)
  multicropping_yr <- multicropping
  if (!is.null(multicropping_yr) && "year" %in% names(multicropping_yr)) {
    mc_tbl <- .spatial_as_tibble(multicropping_yr)
    keep_cols <- setdiff(names(mc_tbl), "year")
    multicropping_yr <- mc_tbl[
      which(mc_tbl$year == yr),
      keep_cols,
      drop = FALSE
    ]
  }
  constrained <- .apply_capacity_constraint(
    result,
    cropland,
    country_grid,
    multicropping_yr,
    opts,
    as_dt = TRUE
  )
  alloc_out <- constrained$allocated
  data.table::set(alloc_out, j = "year", value = rep.int(yr, nrow(alloc_out)))
  data.table::setcolorder(
    alloc_out,
    c("year", setdiff(names(alloc_out), "year"))
  )
  breach_out <- data.table::as.data.table(constrained$breach)
  data.table::set(
    breach_out,
    j = "year",
    value = rep.int(yr, nrow(breach_out))
  )
  data.table::setcolorder(
    breach_out,
    c("year", setdiff(names(breach_out), "year"))
  )

  t_cap <- round(proc.time()[["elapsed"]] - t_alloc0 - t_alloc, 2)
  cli::cli_alert(
    "  Year {yr}: {nrow(alloc_out)} rows (alloc {t_alloc}s, cap {t_cap}s)"
  )

  list(
    allocation = alloc_out,
    breach = breach_out
  )
}

#' The grain the national table is keyed at, which is the allocation key.
#'
#' A `country_areas` carrying `level_polity_code` states a UNIT target, so
#' every share denominator, capacity target and redistribution group below
#' is that unit's; one without states a container target spread by the
#' pattern, which is the pattern-implied split of decision T31(f). The grid
#' does not decide this: a unit-keyed grid under a container-keyed national
#' table is the pattern-implied case, and grouping on the grid there would
#' give every unit the container's whole total.
#' @noRd
.alloc_target_cols <- function(country_areas, grid) {
  base <- c("polity_code", "item_prod_code")
  if (!rlang::has_name(country_areas, "level_polity_code")) {
    return(base)
  }
  if (!rlang::has_name(grid, "level_polity_code")) {
    cli::cli_abort(c(
      "{.arg country_areas} carries unit targets
       ({.field level_polity_code}) but {.arg country_grid} has no unit to
       place them in.",
      i = "Allocate at the granted depth with
           {.fn read_level_country_grid} and {.fn build_allocation_layer},
           or drop the unit key from the national table."
    ))
  }
  c("polity_code", "level_polity_code", "item_prod_code")
}

#' Attach cropland to the static base grid and apply the LUH2 type split.
#'
#' Extracted from `.spatialize_year()` unchanged except for the grouping
#' key, so the pre-capacity potential the unit-target builder reads
#' (`.alloc_unit_weights()`) is the SAME quantity the engine allocates on,
#' rather than a second implementation of it.
#' @noRd
.spatialize_cell_potential <- function(
  base_grid_cp,
  cropland,
  type_cropland_yr,
  group_cols,
  yr
) {
  cl <- data.table::as.data.table(cropland)
  # Per-year: copy the static base (cells × crops) and attach cropland.
  # `.build_base_grid_cp()` has already dropped the rows no compartment claims,
  # so a surviving NA share would be an unkeyed allocation reaching the engine.
  grid_cp <- data.table::copy(base_grid_cp)
  if (anyNA(grid_cp$cell_area_frac)) {
    cli::cli_abort(
      "{sum(is.na(grid_cp$cell_area_frac))} compartment{?s} in year {yr} have
       no {.field cell_area_frac}."
    )
  }
  grid_cp[
    cl,
    `:=`(
      cropland_ha = i.cropland_ha * cell_area_frac,
      irrigated_ha = i.irrigated_ha * cell_area_frac
    ),
    on = .(lon, lat)
  ]
  grid_cp[, rainfed_ha := pmax(cropland_ha - irrigated_ha, 0)]

  use_type_aware <- !is.null(type_cropland_yr) &&
    "luh2_type" %in% names(grid_cp)
  if (!use_type_aware) {
    return(grid_cp)
  }
  .spatialize_type_cropland(grid_cp, type_cropland_yr, group_cols)
}

#' Replace cropland with its LUH2-type slice, with the whole-group fallback.
#' @noRd
.spatialize_type_cropland <- function(grid_cp, type_cropland_yr, group_cols) {
  grid_cp <- data.table::copy(data.table::as.data.table(grid_cp))
  # Preserve original LUH2 total cropland so the fallback path below
  # can restore it for (country, crop) groups with no type potential.
  grid_cp[, `:=`(
    .orig_cropland_ha = cropland_ha,
    .orig_irrigated_ha = irrigated_ha,
    .orig_rainfed_ha = rainfed_ha
  )]
  tc <- data.table::as.data.table(type_cropland_yr)
  .check_unique_keys(tc, c("lon", "lat", "luh2_type"), "type_cropland")
  .check_cropland_bounds(tc, "type_ha", "type_irrig_ha", "type_cropland")
  grid_cp_tc <- grid_cp
  grid_cp_tc[, `:=`(type_ha = NA_real_, type_irrig_ha = NA_real_)]
  grid_cp_tc[
    tc,
    `:=`(type_ha = i.type_ha, type_irrig_ha = i.type_irrig_ha),
    on = .(lon, lat, luh2_type)
  ]

  # Compute potential for type-aware crops
  grid_cp_tc[
    !is.na(type_ha),
    `:=`(
      cropland_ha = type_ha * cell_area_frac,
      irrigated_ha = type_irrig_ha * cell_area_frac,
      rainfed_ha = pmax(type_ha - type_irrig_ha, 0) * cell_area_frac
    )
  ]

  # `type_cropland` is stored sparse: cells lacking a crop's LUH2 type have
  # no row and join to `type_ha = NA`. Zero those so a crop cannot be placed
  # in a cell lacking its type. Otherwise they would keep the inherited total
  # cropland and both leak allocation and inflate `type_pot`, masking the
  # whole-group fallback below.
  grid_cp_tc[
    is.na(type_ha),
    `:=`(
      cropland_ha = 0,
      irrigated_ha = 0,
      rainfed_ha = 0
    )
  ]

  legacy_key <- rlang::has_name(grid_cp_tc, "area_code") &&
    !rlang::has_name(grid_cp_tc, "polity_code")
  if (legacy_key) {
    grid_cp_tc <- .spatial_legacy_rename_in(grid_cp_tc)
  }
  # Check which allocation group has type potential; fallback where zero.
  # Both grains written out, for the reason `.spatialize_year()` gives where
  # it forms the same key.
  data.table::set(
    grid_cp_tc,
    j = ".tp",
    value = grid_cp_tc$harvest_fraction * grid_cp_tc$cropland_ha
  )
  if ("level_polity_code" %in% group_cols) {
    grid_cp_tc[,
      type_pot := sum(.tp, na.rm = TRUE),
      by = .(polity_code, level_polity_code, item_prod_code)
    ]
  } else {
    grid_cp_tc[,
      type_pot := sum(.tp, na.rm = TRUE),
      by = .(polity_code, item_prod_code)
    ]
  }
  grid_cp_tc[
    type_pot <= 0,
    `:=`(
      cropland_ha = .orig_cropland_ha,
      irrigated_ha = .orig_irrigated_ha,
      rainfed_ha = .orig_rainfed_ha
    )
  ]
  grid_cp_tc[, `:=`(
    .tp = NULL,
    type_pot = NULL,
    luh2_type = NULL,
    .orig_cropland_ha = NULL,
    .orig_irrigated_ha = NULL,
    .orig_rainfed_ha = NULL
  )]
  if (legacy_key) {
    grid_cp_tc <- .spatial_legacy_rename_out(grid_cp_tc)
  }
  grid_cp_tc
}

#' Give a granted unit a zero-pattern row for every item it must place.
#'
#' Decision T31(b). `.build_base_grid_cp()` is `crop_patterns`-keyed, so a
#' unit whose cells carry no Monfreda pattern for a crop has NO engine row
#' for it and its target is warned and dropped -- at province grain the
#' common case, and the signature this feature exists to remove. A row at
#' `harvest_fraction = 0` puts the unit back in its own group, where the
#' engine's existing uniform branch (`rf_uniform`, reached when the group's
#' potential is zero) spreads the target over that unit's cropland of the
#' crop's LUH2 type.
#'
#' Only compartments carrying a `level_polity_code` are extended, so no
#' level-0 country's allocation moves; and only items the national table
#' actually gives that compartment's container a target for.
#' @noRd
.extend_base_grid_pattern <- function(base_grid_cp, country_grid, ca, opts) {
  if (opts$pattern_extension == "none") {
    return(base_grid_cp)
  }
  if (!rlang::has_name(country_grid, "level_polity_code")) {
    return(base_grid_cp)
  }
  legacy_key <- rlang::has_name(ca, "area_code") &&
    !rlang::has_name(ca, "polity_code")
  if (legacy_key) {
    base_grid_cp <- .spatial_legacy_rename_in(base_grid_cp)
    country_grid <- .spatial_legacy_rename_in(country_grid)
    ca <- .spatial_legacy_rename_in(ca)
  }
  grid <- data.table::as.data.table(country_grid)
  units <- grid[!is.na(level_polity_code)]
  if (nrow(units) == 0L) {
    return(
      if (legacy_key) .spatial_legacy_rename_out(base_grid_cp) else base_grid_cp
    )
  }
  # Taken from the GRID, never from `base_grid_cp`: the base is
  # `crop_patterns`-keyed, so a unit whose cells carry no pattern row for any
  # item at all is absent from it entirely, and extending what survives there
  # would reach every unit except the one that needs it most.
  cell_cols <- .compartment_cell_cols(units)
  keep <- setdiff(
    names(units),
    c("item_prod_code", "luh2_type", "harvest_fraction")
  )
  cells <- unique(units[, keep, with = FALSE])
  cells[, harvest_fraction := 0]
  wanted <- unique(data.table::as.data.table(ca)[,
    c("polity_code", "item_prod_code"),
    with = FALSE
  ])
  filled <- cells[wanted, on = "polity_code", allow.cartesian = TRUE]
  filled <- filled[!is.na(lon)]
  have <- unique(base_grid_cp[,
    c(cell_cols, "item_prod_code"),
    with = FALSE
  ])
  filled <- filled[!have, on = c(cell_cols, "item_prod_code")]
  if (nrow(filled) == 0L) {
    return(
      if (legacy_key) .spatial_legacy_rename_out(base_grid_cp) else base_grid_cp
    )
  }
  type_lookup <- opts$type_lookup %||% opts$type_mapping
  if (rlang::has_name(base_grid_cp, "luh2_type")) {
    types <- unique(base_grid_cp[
      !is.na(luh2_type),
      c("item_prod_code", "luh2_type"),
      with = FALSE
    ])
    filled[types, luh2_type := i.luh2_type, on = "item_prod_code"]
  }
  if (!is.null(type_lookup)) {
    tlu_dt <- data.table::as.data.table(type_lookup)
    tlu_dt <- unique(
      tlu_dt[
        !is.na(luh2_type),
        c("item_prod_code", "luh2_type"),
        with = FALSE
      ],
      by = "item_prod_code"
    )
    if (nrow(tlu_dt) > 0L) {
      if (rlang::has_name(filled, "luh2_type")) {
        filled[
          tlu_dt,
          luh2_type := data.table::fifelse(
            is.na(luh2_type),
            i.luh2_type,
            luh2_type
          ),
          on = "item_prod_code"
        ]
      } else {
        filled[tlu_dt, luh2_type := i.luh2_type, on = "item_prod_code"]
      }
    }
  }
  cli::cli_inform(
    "Pattern extension: {nrow(filled)} zero-pattern compartment-item row{?s}
     added for {dplyr::n_distinct(filled$level_polity_code)} granted unit{?s}."
  )
  out <- data.table::rbindlist(
    list(base_grid_cp, filled),
    use.names = TRUE,
    fill = TRUE
  )
  data.table::setkey(out, lon, lat)
  if (legacy_key) .spatial_legacy_rename_out(out) else out
}

#' Refuse a national table whose irrigated area exceeds its harvested area.
#'
#' The engine computes `rainfed_target := harvested - irrigated` with no
#' clipping, so such a row allocates a NEGATIVE rainfed area which the
#' output filter (`allocated_rf > 0 | allocated_ir > 0`) then keeps
#' whenever the irrigated part is positive. It has no physical reading:
#' irrigated harvested area is part of harvested area, not additional to
#' it. `.cap_national_irrigation()` in `inst/scripts/prepare_spatialize_all.R`
#' caps a country's irrigation at its national irrigated total, which is a
#' different budget and does not prevent this.
#' @noRd
.check_irrigation_within_area <- function(country_areas, tolerance = 1e-6) {
  over <- which(
    country_areas$irrigated_area_ha >
      country_areas$harvested_area_ha + tolerance
  )
  if (length(over) == 0L) {
    return(invisible(NULL))
  }
  worst <- over[[which.max(
    country_areas$irrigated_area_ha[over] -
      country_areas$harvested_area_ha[over]
  )]]
  geo_key <- if (rlang::has_name(country_areas, "polity_code")) {
    "polity_code"
  } else {
    "area_code"
  }
  cli::cli_abort(
    c(
      "{length(over)} {.arg country_areas} row{?s} have more irrigated than
       harvested area.",
      x = "Worst: {.field {geo_key}} {.val {country_areas[[geo_key]][worst]}},
           item {.val {country_areas$item_prod_code[worst]}},
           {.val {country_areas$irrigated_area_ha[worst]}} irrigated of
           {.val {country_areas$harvested_area_ha[worst]}} harvested.",
      i = "Irrigated harvested area is part of harvested area. Cap it before
           allocating; the unit-target builder floors the rainfed remainder
           at zero and reports the clipped hectares."
    ),
    class = "whep_spatialize_irrigation_over_area"
  )
}

.landuse_config_defaults <- function() {
  list(
    years = NULL,
    cft_mapping = NULL,
    type_cropland = NULL,
    type_mapping = NULL,
    multicropping = NULL,
    max_iterations = 1000L,
    n_workers = 1L,
    area_key = "grid",
    polity_support = NULL,
    pattern_signal_floor = .crop_pattern_signal_floor(),
    mc_factor = "unit",
    pattern_extension = "none",
    expansion_mode = "none"
  )
}

.resolve_landuse_config <- function(config) {
  defaults <- .landuse_config_defaults()
  if (
    !is.list(config) ||
      (length(config) > 0L && is.null(names(config)))
  ) {
    cli::cli_abort("{.arg config} must be a named list.")
  }
  expansion_mode <- .spe_resolve_mode(
    config$expansion_mode %||% "none",
    arg = "expansion_mode"
  )
  expansion_threshold <- NULL
  if (identical(expansion_mode, "expand_after_threshold")) {
    expansion_threshold <- .spe_resolve_threshold(
      config$expansion_threshold,
      arg = "expansion_threshold"
    )
    config <- config[setdiff(names(config), "expansion_threshold")]
  } else {
    config <- .drop_defunct_config_keys(config, "config")
  }
  unknown <- setdiff(names(config), names(defaults))
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "{length(unknown)} unknown {.arg config} entr{?y/ies} for \\
      {.fn build_gridded_landuse}:",
      "x" = "{.val {unknown}}.",
      "i" = "Known: {.val {names(defaults)}}."
    ))
  }
  config <- utils::modifyList(defaults, config, keep.null = TRUE)
  config$max_iterations <- .check_whole_scalar(
    config$max_iterations,
    "max_iterations",
    min_val = 0L
  )
  config$n_workers <- .check_whole_scalar(
    config$n_workers,
    "n_workers",
    min_val = 1L
  )
  if (!is.null(config$years)) {
    .check_valid_years(config$years, "config$years")
  }
  config$area_key <- .resolve_spatialize_area_key(config$area_key)
  config$mc_factor <- rlang::arg_match0(
    config$mc_factor,
    c("unit", "national"),
    arg_nm = "mc_factor"
  )
  config$pattern_extension <- rlang::arg_match0(
    config$pattern_extension,
    c("none", "granted_units"),
    arg_nm = "pattern_extension"
  )
  config$expansion_mode <- expansion_mode
  if (!is.null(expansion_threshold)) {
    config$expansion_threshold <- expansion_threshold
  }
  config
}

.check_whole_scalar <- function(val, arg, min_val = 0L) {
  ok <- is.numeric(val) &&
    length(val) == 1L &&
    !is.na(val) &&
    is.finite(val) &&
    val >= min_val &&
    val == trunc(val)
  if (!ok) {
    kind <- if (min_val >= 1L) "positive" else "non-negative"
    cli::cli_abort(
      "{.code config${arg}} must be a single {kind} whole number.",
      class = "whep_spatialize_invalid_config"
    )
  }
  as.integer(val)
}

.check_valid_years <- function(years, arg) {
  if (
    !is.numeric(years) ||
      any(!is.finite(years)) ||
      any(years != trunc(years))
  ) {
    cli::cli_abort(
      "{.arg {arg}} must contain finite, non-missing whole numbers.",
      class = "whep_spatialize_invalid_years"
    )
  }
  invisible(years)
}

.check_unique_keys <- function(data, keys, arg) {
  if (nrow(data) == 0L) {
    return(invisible(data))
  }
  key_tbl <- tibble::new_tibble(.subset(data, keys), nrow = nrow(data))
  if (vctrs::vec_duplicate_any(key_tbl)) {
    cli::cli_abort(
      "{.arg {arg}} must have unique ({.field {keys}}) keys.",
      class = "whep_spatialize_duplicate_key"
    )
  }
  invisible(data)
}

.check_cropland_bounds <- function(data, tot_col, ir_col, arg) {
  if (nrow(data) == 0L) {
    return(invisible(data))
  }
  tot <- data[[tot_col]]
  ir <- data[[ir_col]]
  bad_tot <- !is.numeric(tot) ||
    any(is.nan(tot) | is.infinite(tot)) ||
    any(tot < 0, na.rm = TRUE)
  bad_ir <- !is.numeric(ir) ||
    any(is.nan(ir) | is.infinite(ir)) ||
    any(ir < 0, na.rm = TRUE)
  if (bad_tot || bad_ir) {
    cli::cli_abort(
      "{.arg {arg}} requires finite, non-negative {.field {tot_col}} and \\
       {.field {ir_col}} values.",
      class = "whep_spatialize_invalid_cropland"
    )
  }
  if (any(ir > tot + 1e-6, na.rm = TRUE)) {
    cli::cli_abort(
      "{.arg {arg}} has {.field {ir_col}} exceeding {.field {tot_col}}.",
      class = "whep_spatialize_invalid_cropland"
    )
  }
  invisible(data)
}

.check_multicropping_input <- function(mc) {
  if (!is.data.frame(mc)) {
    cli::cli_abort(
      "{.arg multicropping} must be a data frame.",
      class = "whep_spatialize_invalid_mc"
    )
  }
  .check_columns(
    mc,
    c("lon", "lat", "mc_rainfed", "mc_irrigated"),
    "multicropping"
  )
  for (col in c("mc_rainfed", "mc_irrigated")) {
    vals <- mc[[col]]
    bad <- !is.numeric(vals) ||
      any(is.nan(vals) | is.infinite(vals)) ||
      any(vals < 0, na.rm = TRUE)
    if (bad) {
      cli::cli_abort(
        "{.arg multicropping} requires finite, non-negative {.field {col}}.",
        class = "whep_spatialize_invalid_mc"
      )
    }
  }
  mc_keys <- if (rlang::has_name(mc, "year")) {
    c("lon", "lat", "year")
  } else {
    c("lon", "lat")
  }
  .check_unique_keys(mc, mc_keys, "multicropping")
}

# Config keys that were once accepted but never did anything. A caller passing
# one is warned and the key dropped, rather than aborted on as an unknown key,
# because the key was documented and accepted for months.
#
# `expansion_threshold` (whep#1001) named the LandInG step that, after that
# many redistribution iterations, seeds a crop into cropland cells outside its
# base pattern (`redist_exp_thresh <- 100` in LandInG's
# `landuse/harvested_area_timeseries.R`; Ostberg et al. 2023, GMD 16,
# 3375-3406, doi:10.5194/gmd-16-3375-2023). WHEP ported the parameter but
# never the step. Implementing it is a science decision -- the seed size, and
# whether the LUH2 type constraint binds in the new cells -- so it is left to
# the maintainer instead of being guessed here.
.defunct_config_keys <- function() {
  c(expansion_threshold = "whep#1001")
}

.drop_defunct_config_keys <- function(config, arg) {
  defunct <- intersect(names(config), names(.defunct_config_keys()))
  if (length(defunct) == 0L) {
    return(config)
  }
  cli::cli_warn(
    c(
      "{.arg {arg}} entr{?y/ies} {.val {defunct}} {?is/are} defunct and
       ignored.",
      i = "{?It/They} never changed the allocation; see
           {.val {unname(.defunct_config_keys()[defunct])}}."
    ),
    class = "whep_defunct_config_key"
  )
  config[setdiff(names(config), defunct)]
}

#' Validate that required columns exist.
#' @noRd
.validate_landuse_inputs <- function(
  country_areas,
  crop_patterns,
  gridded_cropland,
  country_grid,
  geo_col = "polity_code"
) {
  .check_columns(
    country_areas,
    c(
      "year",
      geo_col,
      "item_prod_code",
      "harvested_area_ha"
    ),
    "country_areas"
  )
  .check_columns(
    crop_patterns,
    c("lon", "lat", "item_prod_code", "harvest_fraction"),
    "crop_patterns"
  )
  .check_columns(
    gridded_cropland,
    c("lon", "lat", "year", "cropland_ha"),
    "gridded_cropland"
  )
  .check_columns(
    country_grid,
    c("lon", "lat", geo_col),
    "country_grid"
  )
}

#' Check that a tibble contains required columns.
#' @noRd
.check_columns <- function(data, required_cols, arg_name) {
  missing <- required_cols[!rlang::has_name(data, required_cols)]
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "Missing columns in {.arg {arg_name}}:",
      "x" = "Column{?s} not found: {.field {missing}}."
    ))
  }
}

#' Ensure irrigation columns exist with default zeros.
#' @noRd
.ensure_irrigation_cols <- function(country_areas) {
  if (!rlang::has_name(country_areas, "irrigated_area_ha")) {
    country_areas <- dplyr::mutate(
      country_areas,
      irrigated_area_ha = 0
    )
  }
  country_areas
}

# Sum the national rows the vintage reconciliation folded onto one key.
#
# `country_areas` reports successors on a constant-territory basis, and
# `.level0_lineage_rekey()` keys each of them onto the polity the year-aware
# support holds that year: Russia, Ukraine and the other USSR successors onto
# 228 for 1961-1991, Sudan 276 and South Sudan 277 onto 206 up to 2011. The
# engine joins every national row to its (area, crop) cells, so a key that
# appears twice is joined twice, its share denominators double and each row
# places half its area -- 2010 Sudan placed 5.74 of its 11.49 Mha -- and with
# fifteen successors the join outgrows data.table's cartesian limit and aborts
# (whep#1367). The successors' areas are parts of the polity's, so the
# polity's row is their sum. A table with no repeated key is returned as is.
.sum_rekeyed_national <- function(country_areas) {
  orig <- country_areas
  country_areas <- .spatial_as_tibble(country_areas)
  unit_keyed <- rlang::has_name(country_areas, "level_polity_code")
  keys <- c(
    "year",
    "polity_code",
    if (unit_keyed) "level_polity_code",
    "item_prod_code"
  )
  if (!anyDuplicated(country_areas[keys])) {
    return(country_areas)
  }
  values <- c("harvested_area_ha", "irrigated_area_ha")
  dplyr::summarise(
    country_areas,
    dplyr::across(dplyr::all_of(values), sum),
    .by = dplyr::all_of(keys)
  ) |>
    whep_carry_access(orig)
}

#' Ensure gridded irrigation column exists.
#' @noRd
.ensure_gridded_irrigation <- function(gridded_cropland) {
  if (!rlang::has_name(gridded_cropland, "irrigated_ha")) {
    gridded_cropland <- dplyr::mutate(
      gridded_cropland,
      irrigated_ha = 0
    )
  }
  gridded_cropland
}

#' Apply multi-cropping capacity constraints.
#'
#' If total harvested area in any cell exceeds cropland times
#' multi-cropping suitability, iteratively redistribute using a
#' logit-based transformation. See Ostberg et al. (2023, GMD) for
#' details.
#' @noRd
.apply_capacity_constraint <- function(
  allocated,
  cropland,
  country_grid,
  multicropping,
  opts,
  as_dt = FALSE
) {
  allocated_dt <- data.table::as.data.table(allocated)
  capacity <- .capacity_bases(
    cropland,
    country_grid,
    multicropping,
    allocated_dt,
    opts$mc_factor
  )
  capacity_join_cols <- .compartment_join_cols(
    allocated_dt,
    capacity$in_force,
    "allocated",
    "country_grid"
  )
  cell_cols <- .compartment_cell_cols(allocated_dt)
  cell_sums <- allocated_dt[,
    list(
      total_rf = sum(rainfed_ha, na.rm = TRUE),
      total_ir = sum(irrigated_ha, na.rm = TRUE)
    ),
    by = cell_cols
  ]
  overloaded <- .capacity_overloaded(
    capacity$in_force,
    cell_sums,
    capacity_join_cols
  )

  if (nrow(overloaded) == 0L) {
    # Nothing exceeded the ceiling in force, so nothing was rescaled and the
    # in-force breach is empty by construction. The ALTERNATIVE basis can
    # still be breached, and that is the comparison decision T31(g) asks
    # for, so it is measured -- but only where a granted depth makes a
    # second basis exist, which keeps the level-0 fast path untouched.
    alloc_res <- if (isTRUE(as_dt)) {
      allocated_dt
    } else {
      whep_carry_access(
        .spatial_as_tibble(allocated),
        allocated,
        cropland,
        country_grid,
        multicropping
      )
    }
    breach <- .capacity_breach_all(
      allocated_dt,
      capacity,
      capacity_join_cols,
      skip_in_force = TRUE
    ) |>
      whep_carry_access(allocated, cropland, country_grid, multicropping)
    return(list(allocated = alloc_res, breach = breach))
  }

  # Find which polities need redistribution
  countries_to_fix <- unique(overloaded$polity_code)

  fixed <- .redistribute_countries_dt(
    allocated_dt,
    capacity$in_force,
    countries_to_fix,
    opts
  )

  out_cols <- unique(c(
    .compartment_id_cols(allocated_dt),
    "lon",
    "lat",
    "item_prod_code",
    "rainfed_ha",
    "irrigated_ha",
    .spatial_method_cols(allocated_dt)
  ))
  stable <- allocated_dt[
    !(polity_code %in% countries_to_fix),
    ..out_cols
  ]

  out <- data.table::rbindlist(
    list(stable, fixed),
    use.names = TRUE,
    fill = TRUE
  )
  in_force_cell <- .capacity_cell_breach(
    out,
    capacity$in_force,
    capacity_join_cols
  )
  breach <- .capacity_breach_all(
    out,
    capacity,
    capacity_join_cols,
    in_force_cell = in_force_cell
  ) |>
    whep_carry_access(allocated, cropland, country_grid, multicropping)
  .warn_capacity_breach(
    in_force_cell,
    native = isTRUE(opts$native)
  )
  alloc_res <- if (isTRUE(as_dt)) {
    out
  } else {
    whep_carry_access(
      .spatial_as_tibble(out),
      allocated,
      cropland,
      country_grid,
      multicropping
    )
  }
  list(
    allocated = alloc_res,
    breach = breach
  )
}

#' Per-compartment capacity at both multi-cropping bases.
#'
#' The physical cropland layer is shared by all polity compartments in a
#' cell, then clipped to each compartment's geographic envelope via
#' `cell_area_frac`. `national` multiplies it by the `multicropping`
#' layer's factor as supplied; `unit` replaces that factor, for
#' granted-depth compartments only, by the unit's own implied intensity.
#' Both are returned whenever the second exists, because decision T31(g)
#' adopts the unit factor and asks for the breach at both.
#' @noRd
.capacity_bases <- function(
  cropland,
  country_grid,
  multicropping,
  allocated_dt,
  mc_factor
) {
  country_cols <- .compartment_id_cols(country_grid)
  country_lookup <- data.table::as.data.table(country_grid)[,
    unique(c(country_cols, "lon", "lat", "cell_area_frac")),
    with = FALSE
  ]
  cropland_dt <- data.table::as.data.table(cropland)
  .check_unique_keys(cropland_dt, c("lon", "lat"), "cropland")
  base <- cropland_dt[country_lookup, on = .(lon, lat), nomatch = 0L]
  if (is.null(multicropping)) {
    base[, `:=`(mc_rainfed = 1, mc_irrigated = 1)]
  } else {
    .check_multicropping_input(multicropping)
    # Left join: a cropland cell missing from the multicropping layer must
    # stay in the table (not be dropped), defaulting to a multicropping
    # factor of 1 rather than falling through to the Inf/unconstrained
    # default further down (#223).
    mc_dt <- data.table::as.data.table(multicropping)
    base <- mc_dt[base, on = .(lon, lat)]
    .check_multicropping_joined(base)
    data.table::set(base, j = "mc_rainfed", value = as.numeric(base$mc_rainfed))
    data.table::set(
      base,
      j = "mc_irrigated",
      value = as.numeric(base$mc_irrigated)
    )
    base[is.na(mc_rainfed), mc_rainfed := 1]
    base[is.na(mc_irrigated), mc_irrigated := 1]
  }
  national <- .capacity_from_factors(base, country_lookup)
  unit_base <- .unit_mc_factors(base, allocated_dt)
  if (is.null(unit_base)) {
    return(list(
      in_force = national,
      in_force_name = "national",
      bases = list(national = national)
    ))
  }
  unit <- .capacity_from_factors(unit_base, country_lookup)
  list(
    in_force = if (mc_factor == "unit") unit else national,
    in_force_name = mc_factor,
    bases = list(national = national, unit = unit)
  )
}

.capacity_from_factors <- function(base, country_lookup) {
  out <- data.table::copy(base)
  out[, `:=`(
    rf_capacity = pmax(cropland_ha - irrigated_ha, 0) *
      cell_area_frac *
      mc_rainfed,
    ir_capacity = irrigated_ha * cell_area_frac * mc_irrigated
  )]
  out[,
    c(.compartment_cell_cols(country_lookup), "rf_capacity", "ir_capacity"),
    with = FALSE
  ]
}

# A supplied `multicropping` layer that joins no cropland cell (shifted grid,
# or a year-keyed table lacking the current year) silently defaults every cell
# to mc = 1 while national harvested area totals still conserve to the exact
# hectare (whep#1034). Partial coverage still defaults uncovered cells to 1;
# matching nothing at all is a key or year mismatch.
.check_multicropping_joined <- function(base) {
  if (nrow(base) == 0L) {
    return(invisible(base))
  }
  joined <- tibble::tibble(
    mc_joined = as.numeric(
      !is.na(base$mc_rainfed) | !is.na(base$mc_irrigated)
    )
  )
  check_inputs_supplied(
    joined,
    c(multicropping = "mc_joined"),
    details = c(
      i = "No {.arg multicropping} cell shares a {.field lon} and
           {.field lat} with the cropland grid (or covers this year).",
      i = "Key {.arg multicropping} on the 0.5-degree cell centres of
           {.arg country_grid}, or pass {.code multicropping = NULL} to cap
           every cell at 1."
    )
  )
  invisible(base)
}

#' The unit's own implied multi-cropping factor (decision T31(g)).
#'
#' A unit's whole allocated harvested area over the same physical cropland
#' the ceiling multiplies, floored at 1: below 1 the factor would forbid
#' single cropping on land that exists, which is not a capacity statement
#' but an observation about how little of the unit is sown. A unit with no
#' cropland of that water regime keeps 1, since no multiplier makes
#' capacity out of zero land. `NULL` when no compartment carries a unit,
#' which is every level-0 grid.
#' @noRd
.unit_mc_factors <- function(base, allocated_dt) {
  if (
    !rlang::has_name(base, "level_polity_code") ||
      !rlang::has_name(allocated_dt, "level_polity_code") ||
      all(is.na(base$level_polity_code))
  ) {
    return(NULL)
  }
  unit_cols <- c("polity_code", "level_polity_code")
  land_dt <- data.table::data.table(
    polity_code = base$polity_code,
    level_polity_code = base$level_polity_code,
    .rf_land = pmax(base$cropland_ha - base$irrigated_ha, 0) *
      base$cell_area_frac,
    .ir_land = base$irrigated_ha * base$cell_area_frac
  )
  land <- land_dt[,
    list(
      unit_rf_land = sum(.rf_land),
      unit_ir_land = sum(.ir_land)
    ),
    by = unit_cols
  ]
  sown <- allocated_dt[,
    list(
      unit_rf = sum(rainfed_ha, na.rm = TRUE),
      unit_ir = sum(irrigated_ha, na.rm = TRUE)
    ),
    by = unit_cols
  ]
  factors <- land[sown, on = unit_cols, nomatch = NA]
  factors[, `:=`(
    unit_mc_rf = .safe_intensity(unit_rf, unit_rf_land),
    unit_mc_ir = .safe_intensity(unit_ir, unit_ir_land)
  )]
  out <- data.table::copy(base)
  data.table::set(out, j = "mc_rainfed", value = as.numeric(out$mc_rainfed))
  data.table::set(out, j = "mc_irrigated", value = as.numeric(out$mc_irrigated))
  out[
    factors,
    `:=`(unit_mc_rf = i.unit_mc_rf, unit_mc_ir = i.unit_mc_ir),
    on = unit_cols
  ]
  out[
    !is.na(level_polity_code) & !is.na(unit_mc_rf),
    `:=`(mc_rainfed = unit_mc_rf, mc_irrigated = unit_mc_ir)
  ]
  out[, `:=`(unit_mc_rf = NULL, unit_mc_ir = NULL)]
  out
}

.safe_intensity <- function(sown, land) {
  data.table::fifelse(is.finite(sown / land), pmax(sown / land, 1), 1)
}

.capacity_overloaded <- function(capacity, cell_sums, join_cols) {
  over <- capacity[cell_sums, on = join_cols, nomatch = 0L]
  over[
    total_rf > rf_capacity + 1e-4 |
      total_ir > ir_capacity + 1e-4
  ]
}

#' Measure every polycell left above its capacity ceiling, at both bases.
#'
#' `.redistribute_country_dt()` rescales each crop back to its target after
#' the logit passes, so when a compartment's cells are collectively too small
#' the target wins and the per-cell ceiling gives way. That is a soft
#' ceiling, and moving the land denominator onto the polycell makes it bite
#' more often, so the breach is measured and RETURNED rather than absorbed
#' or left in a warning string: which invariant should yield is the caller's
#' decision (T14 consumes this table), and it needs the magnitude to make it.
#' @noRd
.capacity_breach_all <- function(
  allocated,
  capacity,
  join_cols,
  skip_in_force = FALSE,
  in_force_cell = NULL
) {
  bases <- capacity$bases
  if (skip_in_force) {
    bases <- bases[setdiff(names(bases), capacity$in_force_name)]
  }
  if (length(bases) == 0L) {
    empty <- .capacity_breach_empty(allocated, join_cols)
    empty$mc_basis <- character()
    empty$in_force <- logical()
    return(empty)
  }
  purrr::imap(
    bases,
    \(cap, nm) {
      pre <- if (identical(nm, capacity$in_force_name)) in_force_cell else NULL
      .capacity_breach_table(
        allocated,
        cap,
        join_cols,
        cell_breach = pre
      ) |>
        dplyr::mutate(
          mc_basis = nm,
          in_force = identical(nm, capacity$in_force_name)
        )
    }
  ) |>
    purrr::list_rbind()
}

.capacity_breach_empty <- function(allocated, join_cols) {
  cols <- c(
    stats::setNames(
      lapply(join_cols, \(nm) allocated[[nm]][0L]),
      join_cols
    ),
    list(
      item_prod_code = allocated$item_prod_code[0L],
      rf_over = numeric(),
      ir_over = numeric()
    )
  )
  tibble::new_tibble(cols, nrow = 0L)
}

#' One basis' breach, attributed to items pro rata by allocated area.
#'
#' A cell's ceiling is shared by every item allocated into it, so no split
#' of its excess between them is derivable; pro rata by allocated area is
#' the only attribution that sums back to the compartment's own excess
#' exactly, and that identity is what makes the item-keyed table safe to
#' aggregate.
#' @noRd
.capacity_breach_table <- function(
  allocated,
  capacity,
  join_cols,
  cell_breach = NULL
) {
  breach <- cell_breach %||%
    .capacity_cell_breach(allocated, capacity, join_cols)
  keep <- c(join_cols, "item_prod_code", "rf_over", "ir_over")
  if (nrow(breach) == 0L) {
    return(.capacity_breach_empty(allocated, join_cols))
  }
  rows <- allocated[breach, on = join_cols, nomatch = 0L]
  rows[, `:=`(
    rf_share = data.table::fifelse(total_rf > 0, rainfed_ha / total_rf, 0),
    ir_share = data.table::fifelse(total_ir > 0, irrigated_ha / total_ir, 0)
  )]
  rows[, `:=`(
    rf_over = rf_over * rf_share,
    ir_over = ir_over * ir_share
  )]
  .spatial_as_tibble(rows[, keep, with = FALSE])
}

#' Every polycell left above one basis' ceiling, before item attribution.
#'
#' The ceiling is a property of the CELL, so this is the grain the breach is
#' measured at and the grain the warning reports; the item split is applied
#' on top of it, for the returned table only.
#' @noRd
.capacity_cell_breach <- function(allocated, capacity, join_cols) {
  tolerance <- 1e-4
  sums <- allocated[,
    list(
      total_rf = sum(rainfed_ha, na.rm = TRUE),
      total_ir = sum(irrigated_ha, na.rm = TRUE)
    ),
    by = join_cols
  ]
  breach <- capacity[sums, on = join_cols, nomatch = 0L]
  breach[, `:=`(
    rf_over = pmax(total_rf - rf_capacity, 0),
    ir_over = pmax(total_ir - ir_capacity, 0)
  )]
  breach[rf_over > tolerance | ir_over > tolerance]
}

#' Report the breach in force, naming the grain whose total was preserved.
#'
#' Takes the PER-POLYCELL breach, not the item-attributed table: `worst` is
#' the largest single-regime excess of one cell, exactly the figure this
#' warning has always carried. Re-deriving it from the attributed table
#' would take `max()` over per-cell sums of both regimes instead, which is a
#' different statistic and moved the printed number (12670 -> 12808 ha on
#' the level-0 two-country fixture) without anything having decided that it
#' should.
#' @noRd
.warn_capacity_breach <- function(breach, native = TRUE) {
  if (nrow(breach) == 0L) {
    return(invisible(NULL))
  }
  excess <- sum(breach$rf_over, na.rm = TRUE) +
    sum(breach$ir_over, na.rm = TRUE)
  worst <- max(c(breach$rf_over, breach$ir_over), na.rm = TRUE)
  geo_label <- if (isTRUE(native)) "polity_code" else "area_code"
  codes <- if (isTRUE(native)) {
    sort(unique(breach$polity_code), na.last = TRUE)
  } else {
    sort(unique(as.integer(breach$polity_code)), na.last = TRUE)
  }
  grain <- if (
    rlang::has_name(breach, "level_polity_code") &&
      any(!is.na(breach$level_polity_code))
  ) {
    "unit"
  } else {
    "national"
  }
  cli::cli_warn(
    c(
      "{nrow(breach)} polycell{?s} hold more harvested area than their capacity;
       {round(excess)} ha over, worst {round(worst)} ha.",
      "x" = "{length(codes)} {.field {geo_label}}{cli::qty(length(codes))}{?s}: {.val {codes}}.",
      i = "The {grain} total was preserved and the per-cell ceiling gave way."
    ),
    class = "whep_spatialize_capacity_breach"
  )
}

#' Redistribute excess harvested area for overloaded countries.
#'
#' data.table rewrite: processes one country at a time so temporary
#' redistribution columns stay bounded by one country's crop-cell rows.
#' @noRd
.redistribute_countries_dt <- function(
  allocated,
  capacity,
  countries,
  opts
) {
  join_cols <- .compartment_join_cols(
    allocated,
    capacity,
    "allocated",
    "capacity"
  )

  out_cols <- unique(c(
    .compartment_id_cols(allocated),
    "lon",
    "lat",
    "item_prod_code",
    "rainfed_ha",
    "irrigated_ha",
    .spatial_method_cols(allocated)
  ))

  allocated <- data.table::copy(data.table::as.data.table(allocated))
  capacity <- data.table::copy(data.table::as.data.table(capacity))
  data.table::setindexv(allocated, "polity_code")
  data.table::setindexv(capacity, "polity_code")
  cp_fn <- methods::selectMethod(
    Matrix::crossprod,
    c("dgCMatrix", "numeric")
  )

  fixed <- vector("list", length(countries))
  for (idx in seq_along(countries)) {
    country <- countries[[idx]]
    work <- allocated[.(country), on = "polity_code", nomatch = 0L]
    capacity_country <- capacity[.(country), on = "polity_code", nomatch = 0L]
    work[
      capacity_country,
      `:=`(
        rf_capacity = i.rf_capacity,
        ir_capacity = i.ir_capacity
      ),
      on = join_cols
    ]

    fixed[[idx]] <- .redistribute_country_dt(
      work,
      opts,
      capacity_country = capacity_country,
      cp_fn = cp_fn
    )[, ..out_cols]
  }

  data.table::rbindlist(fixed, use.names = TRUE, fill = TRUE)
}

#' Redistribute for one country using vectorized logit updates.
#'
#' `.crop_group` is the ALLOCATION TARGET's grain inside the country, not
#' the item alone: under a unit-keyed national table the target that binds
#' is the unit's, so the logit passes and the final rescale must conserve
#' each (unit, item) and never move hectares across a unit border. Grouping
#' on the item alone there pools the units of a country, and a unit whose
#' cells are too small has its excess pushed into a sibling that reported a
#' smaller area -- the two units' targets swap, silently, with every
#' national total still reconciling.
#' @noRd
.redistribute_country_dt <- function(
  work,
  opts,
  capacity_country = NULL,
  cp_fn = NULL
) {
  work <- data.table::copy(data.table::as.data.table(work))
  tolerance <- 1e-4
  max_iterations <- opts$max_iterations
  expand_enabled <- identical(opts$expansion_mode, "expand_after_threshold")
  exp_thresh <- opts$expansion_threshold %||% .spe_default_threshold()
  cell_cols <- .compartment_cell_cols(work)
  target_cols <- setdiff(opts$alloc_cols, c("polity_code", "area_code"))

  cell_group <- vctrs::vec_group_id(
    tibble::new_tibble(
      stats::setNames(lapply(cell_cols, \(nm) work[[nm]]), cell_cols),
      nrow = nrow(work)
    )
  )
  crop_group <- if (length(target_cols) == 1L) {
    vctrs::vec_group_id(work[[target_cols[[1L]]]])
  } else {
    vctrs::vec_group_id(
      tibble::new_tibble(
        stats::setNames(lapply(target_cols, \(nm) work[[nm]]), target_cols),
        nrow = nrow(work)
      )
    )
  }

  rainfed_vec <- as.numeric(work$rainfed_ha)
  irrigated_vec <- as.numeric(work$irrigated_ha)
  ctx <- .redistribute_setup(
    work,
    cell_group,
    crop_group,
    rainfed_vec,
    irrigated_vec,
    cp_fn = cp_fn
  )
  rf_dirty <- TRUE
  ir_dirty <- TRUE
  expanded <- FALSE
  expansion_tried <- FALSE
  total_rf <- numeric(ctx$n_cells)
  total_ir <- numeric(ctx$n_cells)
  rf_diff <- numeric(ctx$n_cells)
  ir_diff <- numeric(ctx$n_cells)
  rf_pass <- NULL
  ir_pass <- NULL

  for (iter in seq_len(max_iterations)) {
    # Judge convergence on the target-preserving allocation that is returned.
    # Testing the temporarily clipped totals can stop at a feasible-looking
    # deficit, then reintroduce a large breach in the final target restoration.
    if (rf_dirty) {
      restored <- .restore_targets_with_sum(
        rainfed_vec,
        ctx$target_rf,
        ctx,
        ctx$has_na_rf
      )
      rainfed_vec <- restored$values
      rf_pass <- restored$pass_target
      total_rf <- .sum_by_matrix(
        ctx$cell_mat,
        rainfed_vec,
        ctx$cp_fn,
        ctx$has_na_rf
      )
      rf_diff <- total_rf - ctx$rf_capacity
      rf_dirty <- FALSE
    }
    if (ir_dirty) {
      restored <- .restore_targets_with_sum(
        irrigated_vec,
        ctx$target_ir,
        ctx,
        ctx$has_na_ir
      )
      irrigated_vec <- restored$values
      ir_pass <- restored$pass_target
      total_ir <- .sum_by_matrix(
        ctx$cell_mat,
        irrigated_vec,
        ctx$cp_fn,
        ctx$has_na_ir
      )
      ir_diff <- total_ir - ctx$ir_capacity
      ir_dirty <- FALSE
    }

    max_excess <- .max_positive_diff(rf_diff, ir_diff)
    if (max_excess <= tolerance) {
      break
    }

    over_ir <- ir_diff > 0 & total_ir > 0
    if (any(over_ir, na.rm = TRUE)) {
      irrigated_vec <- .redistribute_regime(
        irrigated_vec,
        list(
          capacity = ctx$ir_capacity,
          total = total_ir,
          over = over_ir,
          cand = ctx$ir_cand,
          has_na = ctx$has_na_ir,
          pass_target = ir_pass
        ),
        ctx
      )
      ir_dirty <- TRUE
    }

    over_rf <- rf_diff > 0 & total_rf > 0
    if (any(over_rf, na.rm = TRUE)) {
      rainfed_vec <- .redistribute_regime(
        rainfed_vec,
        list(
          capacity = ctx$rf_capacity,
          total = total_rf,
          over = over_rf,
          cand = ctx$rf_cand,
          has_na = ctx$has_na_rf,
          pass_target = rf_pass
        ),
        ctx
      )
      rf_dirty <- TRUE
    }

    if (expand_enabled && !expansion_tried && iter == exp_thresh) {
      expansion_tried <- TRUE
      if (rf_dirty) {
        rainfed_vec <- .restore_targets_mat(
          rainfed_vec,
          ctx$target_rf,
          ctx,
          ctx$has_na_rf
        )
        total_rf <- .sum_by_matrix(
          ctx$cell_mat,
          rainfed_vec,
          ctx$cp_fn,
          ctx$has_na_rf
        )
        rf_diff <- total_rf - ctx$rf_capacity
        rf_dirty <- FALSE
      }
      if (ir_dirty) {
        irrigated_vec <- .restore_targets_mat(
          irrigated_vec,
          ctx$target_ir,
          ctx,
          ctx$has_na_ir
        )
        total_ir <- .sum_by_matrix(
          ctx$cell_mat,
          irrigated_vec,
          ctx$cp_fn,
          ctx$has_na_ir
        )
        ir_diff <- total_ir - ctx$ir_capacity
        ir_dirty <- FALSE
      }
      if (.max_positive_diff(rf_diff, ir_diff) <= tolerance) {
        break
      }
      work[, `:=`(
        rainfed_ha = rainfed_vec,
        irrigated_ha = irrigated_vec
      )]
      exp_res <- .spe_expand_country(
        work,
        capacity_country,
        opts,
        tolerance = tolerance
      )
      if (isTRUE(exp_res$moved)) {
        work <- exp_res$work
        expanded <- TRUE
        break
      }
    }
  }

  if (!expanded) {
    if (rf_dirty) {
      rainfed_vec <- .restore_targets_mat(
        rainfed_vec,
        ctx$target_rf,
        ctx,
        ctx$has_na_rf
      )
    }
    if (ir_dirty) {
      irrigated_vec <- .restore_targets_mat(
        irrigated_vec,
        ctx$target_ir,
        ctx,
        ctx$has_na_ir
      )
    }
    work[, `:=`(
      rainfed_ha = rainfed_vec,
      irrigated_ha = irrigated_vec
    )]
  }

  work
}

.redistribute_setup <- function(
  work,
  cell_group,
  crop_group,
  rainfed_vec,
  irrigated_vec,
  cp_fn = NULL
) {
  n_cells <- attr(cell_group, "n") %||%
    if (length(cell_group) > 0L) max(cell_group) else 0L
  n_crops <- attr(crop_group, "n") %||%
    if (length(crop_group) > 0L) max(crop_group) else 0L
  cell_group <- as.integer(cell_group)
  crop_group <- as.integer(crop_group)
  first_cell <- !duplicated(cell_group)
  rf_capacity <- as.numeric(work$rf_capacity[first_cell])
  ir_capacity <- as.numeric(work$ir_capacity[first_cell])
  rf_capacity[is.na(rf_capacity)] <- Inf
  ir_capacity[is.na(ir_capacity)] <- Inf
  n_rows <- length(cell_group)
  cell_mat <- .build_group_sum_matrix(cell_group, n_cells)
  crop_mat <- .build_group_sum_matrix(crop_group, n_crops)
  cp_fn <- cp_fn %||%
    methods::selectMethod(
      Matrix::crossprod,
      c("dgCMatrix", "numeric")
    )
  has_na_rf <- anyNA(rainfed_vec)
  has_na_ir <- anyNA(irrigated_vec)
  target_rf <- .sum_by_matrix(crop_mat, rainfed_vec, cp_fn, has_na_rf)
  target_ir <- .sum_by_matrix(crop_mat, irrigated_vec, cp_fn, has_na_ir)

  list(
    cell_group = cell_group,
    crop_group = crop_group,
    rf_capacity = rf_capacity,
    ir_capacity = ir_capacity,
    target_rf = target_rf,
    target_ir = target_ir,
    n_cells = n_cells,
    n_crops = n_crops,
    n_rows = n_rows,
    cell_mat = cell_mat,
    crop_mat = crop_mat,
    cp_fn = cp_fn,
    rf_cand = .redistribute_cand(rf_capacity, cell_group, crop_group),
    ir_cand = .redistribute_cand(ir_capacity, cell_group, crop_group),
    has_na_rf = has_na_rf,
    has_na_ir = has_na_ir
  )
}

.redistribute_cand <- function(capacity, cell_group, crop_group) {
  valid_cell <- capacity > 0 & is.finite(capacity)
  idx <- which(valid_cell[cell_group])
  all_rows <- length(idx) == length(cell_group)
  cand_cell <- if (all_rows) cell_group else cell_group[idx]
  cand_crop <- if (all_rows) crop_group else crop_group[idx]
  cap <- capacity[cand_cell]
  list(
    idx = idx,
    all_rows = all_rows,
    cell = cand_cell,
    crop = cand_crop,
    cap = cap,
    inv_cap = 1 / cap
  )
}

.redistribute_regime <- function(values, regime, ctx) {
  pass_target <- regime$pass_target %||%
    .sum_by_matrix(ctx$crop_mat, values, ctx$cp_fn, regime$has_na)
  prev_values <- values
  scale <- rep.int(1, ctx$n_cells)
  over <- regime$over
  scale[over] <- regime$capacity[over] / regime$total[over]
  values <- values * scale[ctx$cell_group]

  current <- .sum_by_matrix(ctx$crop_mat, values, ctx$cp_fn, regime$has_na)
  wiped <- current <= 0 & pass_target > 0
  if (any(wiped)) {
    wiped_rows <- wiped[ctx$crop_group]
    values[wiped_rows] <- prev_values[wiped_rows]
    current[wiped] <- pass_target[wiped]
  }

  cand <- regime$cand
  if (length(cand$idx) == 0L) {
    return(values)
  }

  increment <- numeric(ctx$n_crops)
  grow <- current > 0 & pass_target > 0
  increment[grow] <- (pass_target[grow] - current[grow]) / current[grow]
  nz_inc <- increment != 0
  if (!any(nz_inc)) {
    return(values)
  }

  not_over <- !over
  mask <- if (all(nz_inc)) {
    not_over[cand$cell]
  } else {
    not_over[cand$cell] & nz_inc[cand$crop]
  }
  sel <- which(mask)
  if (length(sel) == 0L) {
    return(values)
  }

  row_idx <- if (cand$all_rows) sel else cand$idx[sel]
  cap_sel <- cand$cap[sel]
  frac <- values[row_idx] * cand$inv_cap[sel]
  if (regime$has_na) {
    frac <- pmax.int(pmin.int(frac, 1), 1e-6)
  } else {
    frac[frac > 1] <- 1
    frac[frac < 1e-6] <- 1e-6
  }
  # Algebraic identity: logistic(logit(p) + d) == p / (p + (1 - p) * exp(-d)).
  # Evaluates exp() once per crop instead of log() and exp() per row.
  exp_neg_inc <- exp(-increment)
  e_sel <- exp_neg_inc[cand$crop[sel]]
  values[row_idx] <- (frac / (frac + (1 - frac) * e_sel)) * cap_sel
  values
}

.max_positive_diff <- function(rf_diff, ir_diff) {
  max_rf <- if (any(!is.na(rf_diff))) max(rf_diff, na.rm = TRUE) else 0
  max_ir <- if (any(!is.na(ir_diff))) max(ir_diff, na.rm = TRUE) else 0
  if (!is.finite(max_rf) || max_rf < 0) {
    max_rf <- 0
  }
  if (!is.finite(max_ir) || max_ir < 0) {
    max_ir <- 0
  }
  max(max_rf, max_ir)
}

.build_group_sum_matrix <- function(group, n_groups) {
  Matrix::sparseMatrix(
    i = seq_along(group),
    j = as.integer(group),
    x = rep.int(1, length(group)),
    dims = c(length(group), as.integer(n_groups))
  )
}

.sum_by_matrix <- function(mat, weights, cp_fn, may_have_na = TRUE) {
  if (may_have_na && anyNA(weights)) {
    weights[is.na(weights)] <- 0
  }
  if (length(weights) == 0L) {
    return(numeric(ncol(mat)))
  }
  cp_fn(mat, weights)@x
}

.restore_targets_with_sum <- function(values, target, ctx, may_have_na = TRUE) {
  current <- .sum_by_matrix(ctx$crop_mat, values, ctx$cp_fn, may_have_na)
  positive <- current > 0 & target > 0
  if (!any(positive)) {
    return(list(values = values, pass_target = current))
  }
  scale <- rep.int(1, ctx$n_crops)
  scale[positive] <- target[positive] / current[positive]
  if (all(scale == 1)) {
    return(list(values = values, pass_target = current))
  }
  pass_target <- current
  pass_target[positive] <- target[positive]
  list(values = values * scale[ctx$crop_group], pass_target = pass_target)
}

.restore_targets_mat <- function(values, target, ctx, may_have_na = TRUE) {
  .restore_targets_with_sum(values, target, ctx, may_have_na)$values
}

#' Sum numeric values by precomputed positive integer group.
#' @noRd
.sum_by_group <- function(group, weights, n_groups) {
  if (anyNA(weights)) {
    weights[is.na(weights)] <- 0
  }
  if (length(weights) == 0L) {
    return(numeric(n_groups))
  }
  mat <- .build_group_sum_matrix(group, n_groups)
  Matrix::crossprod(mat, as.numeric(weights))@x
}

#' Filter year-keyed inputs to the requested years.
#'
#' Warns if any requested year is absent from `country_areas` and
#' filters all three year-keyed inputs accordingly. Returns a list
#' with the filtered tibbles.
#' @noRd
.filter_landuse_years <- function(
  years,
  country_areas,
  gridded_cropland,
  type_cropland
) {
  available <- unique(as.integer(country_areas$year))
  missing_years <- setdiff(years, available)
  if (length(missing_years) > 0L) {
    cli::cli_warn(c(
      "{length(missing_years)} requested year{?s} not found in \\
       {.arg country_areas}:",
      "x" = "{.val {missing_years}}."
    ))
  }
  country_areas <- dplyr::filter(country_areas, year %in% years)
  gridded_cropland <- dplyr::filter(gridded_cropland, year %in% years)
  if (!is.null(type_cropland)) {
    type_cropland <- dplyr::filter(type_cropland, year %in% years)
  }
  list(
    country_areas = country_areas,
    gridded_cropland = gridded_cropland,
    type_cropland = type_cropland
  )
}

#' Warn about country-crops whose national area cannot be allocated.
#'
#' A (country, crop) with a positive harvested area but no matching grid
#' cell (or only zero-cropland cells) receives a zero allocation and would
#' otherwise be dropped silently, leaking its national total. Detect these
#' and warn with the count, leaked area, and identities.
#' @noRd
.warn_unallocated_crops <- function(dat, yr, alloc_cols, native = TRUE) {
  # Both grains written out, for the reason `.spatialize_year()` gives where
  # it forms the same key.
  work_dt <- data.table::as.data.table(dat)
  need_copy <- !rlang::has_name(work_dt, "irrigated_area_ha") ||
    !rlang::has_name(work_dt, "rainfed_target")
  if (need_copy) {
    work_dt <- data.table::copy(work_dt)
    if (!rlang::has_name(work_dt, "irrigated_area_ha")) {
      data.table::set(work_dt, j = "irrigated_area_ha", value = 0)
    }
    if (!rlang::has_name(work_dt, "rainfed_target")) {
      data.table::set(
        work_dt,
        j = "rainfed_target",
        value = work_dt$harvested_area_ha - work_dt$irrigated_area_ha
      )
    }
  }
  leaked <- if ("level_polity_code" %in% alloc_cols) {
    work_dt[,
      list(
        national_area = data.table::first(harvested_area_ha),
        rainfed_target = data.table::first(rainfed_target),
        irrigated_area_ha = data.table::first(irrigated_area_ha),
        allocated_rf = sum(allocated_rf, na.rm = TRUE),
        allocated_ir = sum(allocated_ir, na.rm = TRUE)
      ),
      by = .(polity_code, level_polity_code, item_prod_code)
    ]
  } else {
    work_dt[,
      list(
        national_area = data.table::first(harvested_area_ha),
        rainfed_target = data.table::first(rainfed_target),
        irrigated_area_ha = data.table::first(irrigated_area_ha),
        allocated_rf = sum(allocated_rf, na.rm = TRUE),
        allocated_ir = sum(allocated_ir, na.rm = TRUE)
      ),
      by = .(polity_code, item_prod_code)
    ]
  }
  rf_drop <- data.table::fifelse(
    !is.na(leaked$rainfed_target) &
      leaked$rainfed_target > 0 &
      leaked$allocated_rf <= 0,
    leaked$rainfed_target,
    0
  )
  ir_drop <- data.table::fifelse(
    !is.na(leaked$irrigated_area_ha) &
      leaked$irrigated_area_ha > 0 &
      leaked$allocated_ir <= 0,
    leaked$irrigated_area_ha,
    0
  )
  dropped_ha <- rf_drop + ir_drop
  fallback <- dropped_ha <= 0 &
    !is.na(leaked$national_area) &
    leaked$national_area > 0 &
    (leaked$allocated_rf + leaked$allocated_ir) <= 0
  dropped_ha[fallback] <- leaked$national_area[fallback]
  keep <- dropped_ha > 0
  if (!any(keep)) {
    return(invisible(NULL))
  }
  leaked <- leaked[keep]
  dropped_ha <- dropped_ha[keep]
  geo_label <- if (isTRUE(native)) "polity_code" else "area_code"
  codes <- if (isTRUE(native)) {
    sort(unique(leaked$polity_code), na.last = TRUE)
  } else {
    sort(unique(as.integer(leaked$polity_code)), na.last = TRUE)
  }
  grain <- if ("level_polity_code" %in% alloc_cols) {
    "(country, unit, crop)"
  } else {
    "(country, crop)"
  }
  # `cli::qty()` restates the quantity immediately before `{?s}`. Without it
  # the interpolated `{grain}` sits between the count and the plural marker,
  # and cli pluralises on `grain` -- a length-1 string -- so every message
  # read "258 (country, crop) pair". Measured against `main`, which had the
  # count adjacent to the marker and pluralised correctly.
  cli::cli_warn(c(
    "{nrow(leaked)} {grain} {cli::qty(nrow(leaked))}pair{?s} in year {yr} \\
     have national harvested area but no allocatable grid cell; \\
     {round(sum(dropped_ha))} ha dropped:",
    "x" = "{length(codes)} {.field {geo_label}}{cli::qty(length(codes))}{?s}: {.val {codes}}."
  ))
}

# Record the actual initial weighting rule, before capacity redistribution.
# Water regimes can use different rules for the same polity/crop/year.
.stamp_native_weights <- function(dat) {
  data.table::set(
    dat,
    j = "method_weight_rainfed",
    value = .spatial_weight_method(dat$rf_pot_sum, dat$rainfed_sum)
  )
  data.table::set(
    dat,
    j = "method_weight_irrigated",
    value = .spatial_weight_method(dat$ir_pot_sum, dat$irrigated_sum)
  )
  dat
}

.spatial_weight_method <- function(potential, land) {
  fallback <- data.table::fifelse(
    land > 0,
    "cropland_proportional",
    "no_land",
    na = "no_land"
  )
  data.table::fifelse(
    potential > 0,
    "crop_pattern",
    fallback,
    na = fallback
  )
}

.spatial_method_cols <- function(data) {
  intersect(
    c("method_weight_rainfed", "method_weight_irrigated", "method_irrigation"),
    names(data)
  )
}

#' Aggregate crop-level results to CFT level.
#' @noRd
.aggregate_to_cft <- function(data, cft_mapping) {
  if (!is.data.frame(cft_mapping)) {
    cli::cli_abort("{.arg cft_mapping} must be a data frame.")
  }
  .check_columns(cft_mapping, c("item_prod_code", "cft_name"), "cft_mapping")
  .assert_unique_cft_mapping(cft_mapping)
  .check_columns(
    data,
    c("lon", "lat", "year", "item_prod_code", "rainfed_ha", "irrigated_ha"),
    "data"
  )
  method_cols <- .spatial_method_cols(data)
  group_cols <- unique(c(
    .compartment_id_cols(data),
    "lon",
    "lat",
    "year",
    "cft_name"
  ))
  idx <- match(data$item_prod_code, cft_mapping$item_prod_code)
  keep <- which(!is.na(idx))
  if (length(keep) == 0L) {
    cols <- c(
      lapply(setdiff(group_cols, "cft_name"), \(nm) data[[nm]][0L]),
      list(cft_mapping$cft_name[0L]),
      list(double(), double()),
      lapply(method_cols, \(nm) character())
    )
    names(cols) <- c(
      setdiff(group_cols, "cft_name"),
      "cft_name",
      "rainfed_ha",
      "irrigated_ha",
      method_cols
    )
    cols <- cols[c(group_cols, "rainfed_ha", "irrigated_ha", method_cols)]
    return(whep_carry_access(
      tibble::new_tibble(cols, nrow = 0L),
      data,
      cft_mapping
    ))
  }

  src_cols <- setdiff(group_cols, "cft_name")
  dt_list <- stats::setNames(
    lapply(src_cols, \(nm) data[[nm]][keep]),
    src_cols
  )
  dt_list$cft_name <- cft_mapping$cft_name[idx[keep]]
  dt_list$rainfed_ha <- data$rainfed_ha[keep]
  dt_list$irrigated_ha <- data$irrigated_ha[keep]

  if (length(method_cols) == 0L) {
    dt <- data.table::setDT(dt_list)
    out <- dt[,
      list(
        rainfed_ha = sum(rainfed_ha, na.rm = TRUE),
        irrigated_ha = sum(irrigated_ha, na.rm = TRUE)
      ),
      by = group_cols
    ]
    return(whep_carry_access(
      .spatial_as_tibble(out),
      data,
      cft_mapping
    ))
  }

  # Assign compact integer group ids once via C-level vctrs hashing (exact
  # first-appearance order), then aggregate sums via GForce in a single pass
  # and collapse each low-cardinality method column without per-group R sort().
  grp_tbl <- tibble::new_tibble(dt_list[group_cols], nrow = length(keep))
  gid <- vctrs::vec_group_id(grp_tbl)
  n_grp <- attr(gid, "n")
  gid <- as.integer(gid)
  first_row <- !duplicated(gid)
  out_list <- stats::setNames(
    lapply(group_cols, \(nm) dt_list[[nm]][first_row]),
    group_cols
  )

  # Single-pass GForce aggregation over compact integer group id `gid`
  # (compute rainfed/irrigated sums AND min/max code bounds for all method
  # columns together so forderv runs only ONCE instead of 1 + length(method_cols)).
  encoded <- lapply(method_cols, function(mc) {
    vals_chr <- as.character(data[[mc]][keep])
    non_na <- !is.na(vals_chr)
    levels <- sort(unique(vals_chr[non_na]), method = "radix")
    code <- if (length(levels) == 0L) {
      rep.int(NA_integer_, length(vals_chr))
    } else {
      match(vals_chr, levels)
    }
    list(levels = levels, code = code, has_na = any(!non_na))
  })
  names(encoded) <- method_cols

  agg_dt <- data.table::setDT(list(
    .cft_gid = gid,
    rainfed_ha = dt_list$rainfed_ha,
    irrigated_ha = dt_list$irrigated_ha
  ))
  # Accumulate sums and per-method min/max bounds directly in C-speed vectors
  # using sparse group indexing (zero forderv sorts on integer 1..n_grp!).
  sums <- agg_dt[,
    list(
      rainfed_ha = sum(rainfed_ha, na.rm = TRUE),
      irrigated_ha = sum(irrigated_ha, na.rm = TRUE)
    ),
    by = .cft_gid
  ]
  ord <- match(seq_len(n_grp), sums$.cft_gid)
  out_list$rainfed_ha <- sums$rainfed_ha[ord]
  out_list$irrigated_ha <- sums$irrigated_ha[ord]

  for (mc in method_cols) {
    out_list[[mc]] <- .collapse_encoded_col(
      gid,
      encoded[[mc]]$code,
      encoded[[mc]]$levels,
      n_grp
    )
  }

  whep_carry_access(
    tibble::new_tibble(out_list, nrow = n_grp),
    data,
    cft_mapping
  )
}

# Collapse an integer-encoded character provenance column per first-appearance
# group id `gid` (`1..n_grp`), reproducing
# `paste(sort(unique(x), method = "radix"), collapse = ";")` in O(N) C ops
# without per-group sorting or repeated data.table forderv passes.
.collapse_encoded_col <- function(gid, code, levels, n_grp) {
  n_lev <- length(levels)
  if (n_lev == 0L) {
    return(rep.int("", n_grp))
  }
  ok <- which(!is.na(code))
  if (length(ok) == 0L) {
    return(rep.int("", n_grp))
  }
  if (n_lev == 1L) {
    out <- rep.int("", n_grp)
    out[gid[ok]] <- levels[[1L]]
    return(out)
  }

  g_ok <- gid[ok]
  c_ok <- code[ok]
  # Detect homogeneous vs mixed groups in O(N) with zero sorting:
  # seed `first_c[g]` with each group's last value, then flag any row whose
  # code differs from `first_c[g]`.
  first_c <- integer(n_grp)
  first_c[g_ok] <- c_ok
  diff_mask <- c_ok != first_c[g_ok]
  out <- rep.int("", n_grp)
  has_val <- which(first_c > 0L)
  out[has_val] <- levels[first_c[has_val]]
  if (!any(diff_mask)) {
    return(out)
  }

  mixed_flag <- logical(n_grp)
  mixed_flag[g_ok[diff_mask]] <- TRUE
  in_mixed <- which(mixed_flag[g_ok])
  mixed_u <- unique(data.table::setDT(list(
    .cft_gid = g_ok[in_mixed],
    .cft_code = c_ok[in_mixed]
  )))
  if (n_lev <= 30L) {
    data.table::set(
      mixed_u,
      j = ".cft_bit",
      value = bitwShiftL(1L, mixed_u$.cft_code - 1L)
    )
    masks <- mixed_u[, list(mask = sum(.cft_bit)), by = .cft_gid]
    u_masks <- unique(masks$mask)
    decoded <- vapply(
      u_masks,
      function(m) {
        bits <- which(bitwAnd(m, bitwShiftL(1L, seq_len(n_lev) - 1L)) != 0L)
        paste(levels[bits], collapse = ";")
      },
      character(1L)
    )
    out[masks$.cft_gid] <- decoded[match(masks$mask, u_masks)]
  } else {
    data.table::setorderv(mixed_u, c(".cft_gid", ".cft_code"))
    collapsed <- mixed_u[,
      list(label = paste(levels[.cft_code], collapse = ";")),
      by = .cft_gid
    ]
    out[collapsed$.cft_gid] <- collapsed$label
  }
  out
}

#' Guard a CFT mapping table against fan-out on its join key.
#'
#' `item_prod_code` is the key every `cft_mapping` join uses (here and in
#' `.write_landuse_outputs()` in `R/run_spatialize.R`). A second row for the
#' same code would duplicate every matching crop-cell row and double-count
#' its hectares in the CFT total (#224), so abort loudly instead of silently
#' `distinct()`-ing the table -- a repeated code is a data defect to fix at
#' the source, not one to paper over.
#' @noRd
.assert_unique_cft_mapping <- function(cft_mapping) {
  dupes <- unique(
    cft_mapping$item_prod_code[duplicated(cft_mapping$item_prod_code)]
  )
  if (length(dupes) > 0L) {
    cli::cli_abort(c(
      "{.arg cft_mapping} must have one row per \\
       {.field item_prod_code}.",
      # qty() pinned: `dupes` holds numeric item codes, and a marker with
      # nothing numeric before it makes cli read the quantity off that vector
      # and abort on "length(object) == 1 is not TRUE" (#621).
      i = "{cli::qty(length(dupes))}Duplicated code{?s}: {.val {dupes}}."
    ))
  }
  invisible(cft_mapping)
}

# `.normalize_to_cropland()` and `.get_area_code_from_grid()` were removed in
# C8 (AM-5 risk 26). Both were unreachable -- no caller anywhere in the package
# -- and both were keyed on the PHYSICAL cell, so they are exactly what a
# future reader reaches for when totals exceed cropland:
#   * `.normalize_to_cropland()` grouped its scale factor on `(lon, lat, year)`,
#     so one polity's allocation was scaled down by its neighbour's overload;
#   * `.get_area_code_from_grid()` `left_join`ed on `(lon, lat)` and then
#     `pull`ed, which returns MORE values than rows under a multi-row grid and
#     silently misaligns every downstream column.
# Reinstate neither. The polycell-keyed equivalents are
# `.apply_capacity_constraint()` (with `.warn_capacity_breach()`) and
# `.compartment_id_cols()` carried through from `country_grid`.

# Give every code in a `pattern_group` the SUM of the group's patterns.
#
# FAOSTAT can split one plant into several items where EarthStat publishes
# one raster per item. Left separate, each item is spatialized on its own
# raster, so a country reporting one item's area is placed only where that
# raster has cells. Pooling gives every item in the group the plant's
# footprint, while each item KEEPS its own code -- and so its own FAOSTAT
# area -- because a code with no pattern loses its whole world total
# silently (the barley failure, whep#877).
#
# Where WHEP books the co-products' area on one code instead
# (`primary_double.csv`), no group is needed: the rasters map to that code
# and `prepare_crop_patterns()` sums them. Hemp and hempseed are pooled that
# way, on Hemp (776), which keeps the decision of 2026-09-01 (Edu):
# "hempseed mix with hemp" (whep#1292). The 16 forage layers do use a group,
# `"fodder"`, in `earthstat_mapping.csv` and in `R/soil_carbon_fodder.R`
# (whep#1271).
.share_pattern_groups <- function(patterns, xwalk) {
  ok_x <- !is.na(xwalk$pattern_group) & !is.na(xwalk$item_prod_code)
  if (!any(ok_x)) {
    return(whep_carry_access(.spatial_as_tibble(patterns), patterns, xwalk))
  }
  grp_dt <- unique(data.table::setDT(list(
    pattern_group = xwalk$pattern_group[ok_x],
    item_prod_code = xwalk$item_prod_code[ok_x]
  )))
  if (nrow(grp_dt) == 0L) {
    return(whep_carry_access(.spatial_as_tibble(patterns), patterns, xwalk))
  }
  pat_dt <- data.table::as.data.table(patterns)
  in_grp <- pat_dt$item_prod_code %in% grp_dt$item_prod_code
  unpooled <- pat_dt[!in_grp]
  if (!any(in_grp)) {
    return(whep_carry_access(
      .spatial_as_tibble(unpooled),
      patterns,
      xwalk
    ))
  }
  matched <- grp_dt[
    pat_dt[in_grp],
    on = "item_prod_code",
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  summed <- matched[,
    list(harvest_fraction = sum(harvest_fraction, na.rm = TRUE)),
    by = c("lon", "lat", "pattern_group")
  ]
  pooled <- grp_dt[
    summed,
    on = "pattern_group",
    nomatch = 0L,
    allow.cartesian = TRUE
  ][, list(lon, lat, item_prod_code, harvest_fraction)]
  out <- data.table::rbindlist(
    list(unpooled, pooled),
    use.names = TRUE,
    fill = TRUE
  )
  whep_carry_access(
    .spatial_as_tibble(out),
    patterns,
    xwalk
  )
}

# The national mean yield a crop's cells vote on, weighted by how much of the
# crop each cell actually grows.
#
# `cell_yields` is EarthStat's per-cell yield surface joined to the country
# grid and then to the crop-pattern table, so `harvest_fraction` is missing
# exactly where the pattern table has no row for that (cell, crop).
#
# A missing weight there is not "unknown". `prepare_crop_patterns()` keeps a
# row wherever EarthStat's HarvestedAreaFraction raster is positive, so no row
# means that raster said the crop is ABSENT from the cell -- EarthStat still
# publishes a yield for it, because its yield surface is interpolated over a
# wider footprint than its area surface. On the 20260825 `spatialize-crop-
# patterns` pin that is 211 of the 1,895,622 country-keyed yield cells, every
# one of them maize.
#
# So the weight for an absent crop is 0, not the 1.0 this used to coalesce to
# (whep#1091). In a weighted mean the neutral default is exclusion, not the
# maximum: 99.99942% of the present weights in that table are below 1 and the
# median is 2.7e-05, so 1.0 gave a cell growing no maize some 37,000 times the
# say of a typical cell that does. It moved nine country mean maize yields by
# -43% to +141% (Botswana 0.77 -> 0.32 t/ha).
#
# A (country, crop) whose every cell is absent or zero has no pattern to weight
# with at all and falls back to the unweighted mean (whep#1070). `weight_total`
# is a sum of non-negative terms, exactly zero only if every term is zero, so
# `> 0` is a sound test on that shape -- it is a sum, not a difference.
.country_mean_yield <- function(cell_yields) {
  needed <- c("polity_code", "item_prod_code", "yield_t_ha", "harvest_fraction")
  absent_cols <- needed[!rlang::has_name(cell_yields, needed)]
  if (length(absent_cols) > 0L) {
    cli::cli_abort(
      "{.arg cell_yields} is missing {cli::qty(length(absent_cols))}\\
       column{?s} {.field {absent_cols}}."
    )
  }
  orig_cy <- cell_yields
  cell_yields <- .spatial_as_tibble(cell_yields)
  .warn_patternless_yield_cells(cell_yields)
  cell_yields |>
    dplyr::mutate(
      weight = dplyr::if_else(
        is.na(.data$yield_t_ha),
        0,
        dplyr::coalesce(.data$harvest_fraction, 0)
      )
    ) |>
    dplyr::summarise(
      weight_total = sum(.data$weight, na.rm = TRUE),
      weighted_yield = sum(.data$yield_t_ha * .data$weight, na.rm = TRUE),
      unweighted_yield = mean(.data$yield_t_ha, na.rm = TRUE),
      .by = c("polity_code", "item_prod_code")
    ) |>
    dplyr::mutate(
      country_mean = dplyr::if_else(
        .data$weight_total > 0,
        .data$weighted_yield / .data$weight_total,
        .data$unweighted_yield
      )
    ) |>
    dplyr::select("polity_code", "item_prod_code", "country_mean") |>
    dplyr::filter(.data$country_mean > 0) |>
    whep_carry_access(orig_cy)
}

# Say out loud how much of the yield surface had no pattern to weight it.
#
# A crop absent from a CELL is ordinary -- EarthStat's own rasters disagree
# about where a crop grows. A crop absent from EVERY cell is a coverage gap in
# the pattern table, which is the whep#1034 shape: an absent input that no
# downstream check can tell from a real one. It is how barley -- the fourth
# largest crop on Earth -- was missing from the pattern pin for a whole vintage
# (whep#877), silently taking the unweighted mean of its yield surface. The two
# cases are mutually exclusive per call, so exactly one warning is raised.
.warn_patternless_yield_cells <- function(cell_yields) {
  absent <- is.na(cell_yields$harvest_fraction)
  n_absent <- sum(absent)
  if (n_absent == 0L) {
    return(invisible(cell_yields))
  }
  n_total <- nrow(cell_yields)
  codes <- cell_yields$item_prod_code
  gone <- sort(unique(setdiff(codes[absent], codes[!absent])))
  msg <- "Excluded {n_absent} yield cell{?s} with no crop-pattern row from the
          country mean yield, of {n_total} cells in all (whep#1091)."
  if (length(gone) == 0L) {
    cli::cli_warn(msg, class = "whep_patternless_cells")
    return(invisible(cell_yields))
  }
  cli::cli_warn(
    c(
      msg,
      x = "{cli::qty(length(gone))}Item{?s} with no pattern row anywhere:
           {.val {gone}}.",
      i = "Their country mean yields fall back to the unweighted mean of the
           yield surface. Check the crosswalk and the pattern pin vintage."
    ),
    class = "whep_patternless_crop"
  )
  invisible(cell_yields)
}
