# The irrigated:rainfed yield ratio R per cell, crop and year, and the split of
# a cell-crop's production between its rainfed and irrigated hectares that
# keeps that production (issue #1233).
#
#   R_anchor  SPAM2010 v2.0 irrigated yield over all-rainfed yield, per crop
#             and country, each yield the ratio of the country's sums
#             (production / harvested area). Floored at 1.
#   R_level   1 + (R_anchor - 1) * n_t / n_2010, n = national synthetic N per
#             hectare of cropland, n_t through the polity lineage.
#   spatial   LPJmL cell ratio over the country ratio, both 1994-2023.
#   temporal  LPJmL cell-year ratio over the cell's 1994-2023 ratio.
#   R_lt      1 + min(9, (R_level - 1) * spatial): the long-term ratio, the
#             anomaly scaling only the excess gap over 1, capped at 10.
#   R         1 + (R_lt - 1) * temporal; only a bad year passes 10.
#
# split_regime_yield() then gives Y_r = P / (A_r + R A_i), Y_i = R Y_r, so
# A_r Y_r + A_i Y_i = P, and lowers R where Y_i would pass the irrigated-yield
# ceiling or Y_r fall below the rainfed-yield floor.

#' Build the irrigated:rainfed yield ratio per cell, crop and year.
#'
#' @description
#' Gives each cell-crop-year the ratio `R` of its irrigated yield to its
#' rainfed yield, the weight that splits a crop's production, synthetic
#' nitrogen and harvest removals between its two regimes (issue #1233). `R`
#' combines three sources:
#'
#' 1. **Anchor.** The SPAM2010 v2.0 ratio of irrigated to all-rainfed yield
#'    for the item's SPAM crop in the country (see [read_spam_yields()] and
#'    [regime_yield_crop_mapping]). Each yield is the country's production
#'    over its harvested area, summed over its SPAM cells, so micro-stands do
#'    not weigh more than large ones. The anchor is floored at 1.
#' 2. **Level.** The anchor is carried to year `t` by the country's synthetic
#'    nitrogen per hectare of cropland relative to 2010,
#'    `R_level = 1 + (R_anchor - 1) * n_t / n_2010`, so the gap closes towards
#'    1 before synthetic fertiliser and widens with it.
#' 3. **Anomaly**, in two parts. The **spatial** part is the cell's LPJmL
#'    irrigated:rainfed ratio over 1994-2023 divided by the country's, so
#'    drier places get a larger gap. The **temporal** part is the cell's ratio
#'    in year `t` divided by its own 1994-2023 ratio, so worse years get a
#'    larger gap.
#'
#' The anomalies scale only the excess of the ratio over 1, so `R` goes to 1
#' wherever the level does, whatever the anomaly. The long-term ratio is
#' `R_lt = 1 + min(9, (R_level - 1) * spatial)`: it is capped at 10, i.e. its
#' excess over 1 at 9. The ratio of the year is
#' `R = 1 + (R_lt - 1) * temporal`; the temporal part is not capped, so only a
#' bad year takes `R` past 10.
#'
#' This `R` is returned as `ratio_unbounded`, for diagnosis only: a
#' single-year near-zero LPJmL rainfed yield can make it absurdly large. Only
#' the `ratio` of [split_regime_yield()], which applies it to a cell's
#' production and areas under an irrigated-yield ceiling and a rainfed-yield
#' floor, is fit to weight anything.
#'
#' @section Anchor:
#' How `spam_crop` is read is fixed by `spam_basis` in
#' [regime_yield_crop_mapping]:
#' - A single crop, or crops joined by `+` with basis `"direct"` (millet,
#'   coffee): harvested area and production are summed over the crops and the
#'   ratio is taken of the sums.
#' - `"composite_weighted"` (the forage crops): the mean of the member crops'
#'   ratios weighted by each member's SPAM harvested area (irrigated plus
#'   rainfed) in the country. A member with no irrigated or no rainfed yield
#'   there is dropped and the weights of the others renormalised; with no
#'   member left, the global composite is used.
#' - `"product_dominance"` (Linum 772, Hemp 776): `ooil` where the country's
#'   seed production (linseed 333, hempseed 336) exceeds its fibre production
#'   (flax 771 "Flax, raw or retted", true hemp 777), otherwise `ofib`, both
#'   summed over 1961-2023. A country with neither product takes the world's
#'   dominant product and its global ratio. The four products are read from
#'   the raw `faostat-production` pin (`method_dominance`
#'   `"dominance_raw_faostat"`), the same item codes WHEP's primary production
#'   books them on, so ranking two products needs no 1961-2023 production
#'   build.
#'
#' A country with no irrigated or no rainfed yield for the crop in SPAM takes
#' the crop's global ratio (the ratio of the world's sums). Countries are
#' matched by ISO3 code onto WHEP's polity buckets, never by name.
#'
#' @section Level:
#' `n_t` is the country's synthetic N over its cropland in year `t`:
#' FAOSTAT's agricultural use of nitrogen (the `faostat-fertilizer-nutrients`
#' pin) from 1961, back-cast to 1913 with the Smil (2001) global series scaled
#' by the country's 1961-1965 share ([smil_2001_synthetic_n_global]), and zero
#' before 1913, when there was no synthetic nitrogen. The share's divisor is
#' the Smil series interpolated over 1961-1965 (15.6 Mt), the same divisor the
#' spatialization scripts' `prepare_nitrogen_inputs()` uses (issue #1303). The
#' cropland is [get_arable_permanent_land()] (FAOSTAT from 1961, LUH2
#' back-cast before).
#'
#' A country that reports no N in year `t` takes the N per hectare of the
#' polity that reported fertiliser for its territory that year, found by
#' walking the `predecessor` edges of [polities] with
#' [resolve_polity_lineage()]: Russia before 1992 takes the USSR's N over the
#' USSR's cropland. A historical polity with no 2010 value of its own (the
#' USSR) takes its successors' combined 2010 N over their combined cropland.
#' Before 1961, a polity with a back-cast N but no back-cast cropland (the
#' USSR and Czechoslovakia, whose codes have no LUH2 country) takes its
#' successors' combined LUH2 cropland, rescaled to its own FAOSTAT cropland
#' of 1961 (`method_ratio_cropland` `"successors_luh2_backcast"`); and a
#' territory for which nothing reported N in 1961-1965 had no synthetic N
#' before 1961, so its level is 1 (`"no_n_reported_pre1961"`).
#' `method_ratio_trend` names the path (`"faostat"`, `"faostat_predecessor"`,
#' ...) and `method_ratio_n_2010` the 2010 basis. A country with no synthetic
#' nitrogen in 2010 keeps `R_level = 1`. What no path reaches gets no ratio
#' (`NA`) rather than a guessed one.
#'
#' @section Anomaly:
#' Each item takes the LPJmL crop functional type of
#' [regime_yield_crop_mapping] (`lpjml_cft`), including the `"others"` stand.
#' The cell ratio is the irrigated over the rainfed per-stand yield of
#' [read_lpjml_regime_yield()]. The cell's and the country's 1994-2023
#' ratios are each a ratio of pooled yields: each regime's yield is the sum of
#' yield times stand area over the sum of stand area, over the cell's (or the
#' country's cells') stands and the window years, the LPJmL counterpart of the
#' SPAM anchor. Both parts are 1 in a cell the LPJmL run does not cover at
#' all (its land mask misses some coastal and island cells), stamped
#' `"no_lpjml_cell"`. The spatial part is 1 where the cell has no 1994-2023
#' ratio; the temporal part is 1 where the cell has no ratio that year (a
#' regime without a stand, or no rainfed harvest) or no 1994-2023 ratio.
#' `ratio_anomaly` is their product, the cell-year ratio over the country's
#' wherever all three ratios exist.
#'
#' @details
#' Four implementation choices:
#' - The 1994-2023 normalisers pool every stand, weighted by stand area
#'   (stand fraction times the cell's geometric area; the land fraction is not
#'   applied), rather than averaging cell ratios.
#' - Linum and Hemp dominance pools each country's 1961-2023 production; a
#'   tie goes to the fibre.
#' - The floor at 1 applies to the finished composite, not to its members.
#' - The yield bounds of [split_regime_yield()] pool every production row of
#'   1961-2023 with positive tonnes and area, whatever its `source`.
#'
#' The USSR's and Czechoslovakia's cropland before 1961 is their successors'
#' combined LUH2 cropland (annual plus perennial crop types), rescaled to the
#' predecessor's own FAOSTAT cropland in 1961 -- the same splicing rule
#' [get_arable_permanent_land()] applies to a single country, which cannot be
#' applied to these two because their codes have no LUH2 country.
#'
#' @param cells A tibble of the cell-crop-years to build, with `lon`, `lat`
#'   (0.5-degree cell centres), `polity_code` (or legacy `area_code`, resolved
#'   to `polity_code` at Boundary 1), `item_prod_code` and `year`. Other
#'   columns are dropped; duplicated keys are collapsed. The country's LPJmL
#'   1994-2023 ratio pools the cells of `cells` with that `polity_code` (any
#'   crop), so pass every cell of a country, as the gridded land use holds
#'   them, or the spatial part is measured against a partial country.
#' @param run_dir LPJmL run directory for the anomaly. `NULL` (default) uses
#'   `WHEP_LPJML_RUN_DIR`, as [read_lpjml_regime_yield()] does.
#' @param data Optional named list of inputs used instead of reading them,
#'   chiefly for testing and for reusing work across calls:
#'   - `spam`: [read_spam_yields()] output (SPAM2010).
#'   - `fertilizer`: the `faostat-fertilizer-nutrients` table, or a
#'     polity-keyed table (`polity_code`, `year`, `synthetic_n_t`).
#'   - `cropland`: [get_arable_permanent_land()] output (`polity_code` or
#'     legacy `area_code`, `year`, `cropland_ha`).
#'   - `luh2`: the `luh2-areas` table (`ISO3`, `Year`, `Land_Use`,
#'     `Area_Mha`), for the successors' back-cast cropland.
#'   - `faostat_production`: the raw `faostat-production` table
#'     (`Area Code`, `Item Code`, `Element`, `Year`, `Value`), or a
#'     polity-keyed table (`polity_code`, `item_prod_code`, `year`, `value`),
#'     for the Linum and Hemp dominance.
#'   - `lpjml`: LPJmL crop yields for the years of `cells`, at the crop grain
#'     (`lon`, `lat`, `year`, `lpjml_crop`, `yield_rainfed`, `yield_irrigated`,
#'     `method_regime_yield`).
#'   - `lpjml_window`: the same for the normaliser years, with the stand
#'     fractions `stand_frac_rainfed`, `stand_frac_irrigated`. Only rows in
#'     1994-2023 are used.
#'   - `lpjml_grid`: the cells (`lon`, `lat`) the LPJmL run's output covers.
#'   - `cache`: an environment (`new.env()`) that keeps what the inputs that do
#'     not depend on the cells are reduced to: the SPAM2010 country totals, the
#'     synthetic nitrogen series, the LUH2 cropland, the Linum and Hemp
#'     production, and the LPJmL 1994-2023 stand sums and grid. The first call
#'     that needs one reads it and stores it, and a later call with the same
#'     `cache` reuses it instead of reading it again, so a build that calls
#'     this function once per year reads each of them once. Every call must
#'     share `run_dir` and the `spam`, `fertilizer`, `luh2`,
#'     `faostat_production`, `lpjml_window` and `lpjml_grid` members, because
#'     the cache is not keyed by them. `cropland` and `lpjml` depend on the
#'     years of `cells` and are not kept, and neither is the country LPJmL
#'     normaliser, which pools the cells of each call: the ratio of a call is
#'     the same with or without a `cache`.
#' @param example If `TRUE`, return a small fixture instead of building the
#'   ratio. Defaults to `FALSE`.
#' @return A tibble with one row per cell-crop-year of `cells`:
#'   - `lon`, `lat`, `polity_code`, `item_prod_code`, `year`: the key.
#'   - `ratio_spam`: the SPAM2010 ratio as computed, before the floor.
#'   - `ratio_anchor`: `max(1, ratio_spam)`.
#'   - `ratio_level`: the anchor carried to `year` by synthetic N.
#'   - `ratio_spatial`: the cell's 1994-2023 LPJmL ratio over the country's.
#'   - `ratio_long_term`: `1 + min(9, (ratio_level - 1) * ratio_spatial)`.
#'   - `ratio_temporal`: the cell-year LPJmL ratio over the cell's 1994-2023
#'     ratio.
#'   - `ratio_anomaly`: `ratio_spatial * ratio_temporal`, for reference.
#'   - `ratio_unbounded`: `1 + (ratio_long_term - 1) * ratio_temporal`; `NA`
#'     where the level is. Not fit to weight anything: pass it to
#'     [split_regime_yield()], whose `ratio` is the bounded one.
#'   - `spam_crop_used`: the SPAM crop code(s) the anchor came from (for Linum
#'     and Hemp, the product chosen for the country).
#'   - `method_ratio_anchor`: `"spam_country"`, `"spam_global"`,
#'     `"spam_composite_country"`, `"spam_composite_global"`,
#'     `"spam_dominance_country"`, `"spam_dominance_global"`,
#'     `"spam_dominance_world"` or `"spam_none"` (no SPAM ratio at all).
#'   - `method_ratio_trend`: where `n_t` came from: `"faostat"` or
#'     `"smil_backcast"` (the country's own), either suffixed
#'     `"_predecessor"`, `"_sibling_interval"`, `"_aggregate"` or
#'     `"_shared_polity"` (from
#'     the polity reporting for it, by the lineage step that found it); or
#'     `"pre_synthetic_n"`, `"no_n_reported_pre1961"`, `"n_2010_zero"`,
#'     `"no_n_t"`, `"no_cropland"` (a reporting polity was found but its
#'     cropland is missing) or `"no_n_2010"`.
#'   - `method_ratio_n_2010`: `"own"`, `"successors"`, `"none"` or
#'     `"not_needed"` (before 1913).
#'   - `method_ratio_cropland`: the cropland `n_t` is divided by: `"own"`,
#'     `"successors_luh2_backcast"`, `"none"` or `"not_needed"`.
#'   - `method_dominance`: `"dominance_raw_faostat"` for Linum and Hemp,
#'     `"not_applicable"` otherwise.
#'   - `method_ratio_spatial`: `"lpjml"`, `"no_lpjml_cell"` or
#'     `"no_cell_normal"`.
#'   - `method_ratio_temporal`: `"lpjml"`, `"lpjml_recycled_climate"` (years
#'     before 1901), `"no_lpjml_cell"`, `"no_cell_ratio"` or
#'     `"no_cell_normal"`.
#'   - `method_regime_yield`: the adjustments applied, joined by `";"`:
#'     `"anchor_floor"` (SPAM ratio below 1), `"level_cap"` (long-term ratio
#'     above 10 before the cap), or `"none"`.
#'
#'   Plus the polity columns below.
#'
#'   The returned tibble also carries an `"lpjml_stand_alignment"` attribute
#'   (built from the LPJmL stands and cell grid already loaded for the anomaly),
#'   a list of three tibbles (`summary`, `by_cause`, `by_cft`) counting matched
#'   and missing irrigated and rainfed LPJmL stands per year, cause
#'   (`"matched"`, `"lpjml_crop_absent_from_cell"`,
#'   `"lpjml_crop_other_regime_only"`, `"no_lpjml_crop_stand_in_cell"`,
#'   `"outside_lpjml_grid"`, `"unmapped_item"`), and LPJmL CFT. When `cells`
#'   also carries finite non-negative `rainfed_ha` and `irrigated_ha` (for
#'   example from `.ryr_item_split()`), `summary` records `total_ha`,
#'   `matched_ha`, `missing_lpjml_stand_ha`, `missing_lpjml_stand_share`,
#'   `vintage_mismatch_ha`, and `outside_lpjml_grid_ha`; otherwise those area
#'   columns are `NA_real_` and row counts remain populated.
#'
#' @inheritSection whep_polity_columns Polity columns
#' @source Yu, Q. et al. (2020). A cultivated planet in 2010 -- Part 2: The
#'   global gridded agricultural-production maps. Earth System Science Data
#'   12, 3545-3572. \doi{10.5194/essd-12-3545-2020}. LPJmL 6.1.1 band
#'   harvests as in [read_lpjml_regime_yield()]. FAOSTAT Fertilizers by
#'   Nutrient, Land Use and Crops and livestock products. Smil, V. (2001)
#'   *Enriching the Earth*, MIT Press.
#' @export
#' @examples
#' build_regime_yield_ratio(example = TRUE)
build_regime_yield_ratio <- function(
  cells,
  run_dir = NULL,
  data = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_regime_yield_ratio())
  }
  data <- .ryr_check_data(data)
  keys <- .ryr_check_cells(cells)
  if (nrow(keys) == 0L) {
    out <- whep_carry_access(.ryr_empty_output(), cells, data)
    attr(out, "lpjml_stand_alignment") <- .ryr_align_empty()
    return(out)
  }
  diag_cells <- .ryr_diag_cells(cells, keys)
  anchor <- .ryr_anchor(
    dplyr::distinct(keys, .data$polity_code, .data$item_prod_code),
    data
  )
  trend <- .ryr_trend(
    dplyr::distinct(keys, .data$polity_code, .data$year),
    data
  )
  anomaly <- .ryr_anomaly(keys, run_dir, data, diag_cells = diag_cells)
  alignment <- attr(anomaly, "lpjml_stand_alignment")
  attr(anomaly, "lpjml_stand_alignment") <- NULL
  out <- keys |>
    dplyr::left_join(
      anchor,
      by = c("polity_code", "item_prod_code"),
      relationship = "many-to-one"
    ) |>
    .nblp_left_join_m2o(trend, c("polity_code", "year")) |>
    .nblp_left_join_m2o(
      anomaly,
      c("lon", "lat", "polity_code", "item_prod_code", "year")
    ) |>
    .ryr_combine() |>
    .ryr_finalize_polity_cols()
  out <- whep_carry_access(out, cells, data, anchor, trend, anomaly)
  attr(out, "lpjml_stand_alignment") <- alignment
  out
}

#' Split a cell-crop's production between its rainfed and irrigated regimes.
#'
#' @description
#' Applies the irrigated:rainfed yield ratio `R` of
#' [build_regime_yield_ratio()] to a cell-crop's production `P` and its
#' rainfed and irrigated harvested areas `A_r`, `A_i`, keeping the production:
#' `Y_r = P / (A_r + R * A_i)` and `Y_i = R * Y_r`, so
#' `A_r * Y_r + A_i * Y_i = P`.
#'
#' `R` starts from `ratio_unbounded` and two plausibility bounds can lower it,
#' never below 1. The result is the output's `ratio`, the only ratio fit to
#' weight anything:
#' - **Irrigated-yield ceiling.** Where `Y_i` would exceed the item's `Y_max`,
#'   `R` is lowered until `Y_i = Y_max`, `R = Y_max * A_r / (P - Y_max * A_i)`.
#'   `Y_max` is the 99th percentile of the item's national yields (production
#'   over harvested area) in [get_primary_production()], pooled over
#'   countries and the years 1961-2023.
#' - **Rainfed-yield floor.** Where `Y_r` would fall below the item's
#'   `Y_min`, the 1st percentile of the same pool, `R` is lowered until
#'   `Y_r = Y_min`, `R = (P - Y_min * A_r) / (Y_min * A_i)`.
#'
#' Lowering `R` raises `Y_r` and lowers `Y_i`, so the floor, applied after the
#' ceiling, cannot break it. An item with no FAOSTAT yields of its own takes
#' the pooled yields of the items that directly carry one of its SPAM crops
#' in [regime_yield_crop_mapping] (`spam_basis` `"direct"` or
#' `"direct_aggregate"`), stamped `"bound_via_spam_crop"`.
#'
#' A cell-crop with area in one regime only is a trivial split: all its
#' production is on that regime, no ratio applies (`ratio` is 1, whatever
#' `ratio_unbounded` is) and the bounds are not tested. Only a cell-crop with
#' no area at all, or with both regimes and no `ratio_unbounded`, gets `NA`.
#'
#' @param cells A tibble with `polity_code` (or legacy `area_code`),
#'   `item_prod_code`, `production_t` (production in the units of
#'   [get_primary_production()]'s `"tonnes"` rows), `rainfed_ha`,
#'   `irrigated_ha` and `ratio_unbounded` (as [build_regime_yield_ratio()]
#'   returns it). Other columns are kept.
#' @param bound Which pool of national yields sets `Y_max` and `Y_min`:
#'   `"global"` (default, all countries) or `"region"` (the countries of the
#'   cell's WHEP region, the `region` column of [polity_regions]; where the
#'   region has no yields for the item, the world's pool, stamped `_global`).
#' @param production Optional [get_primary_production()] output (`year`,
#'   `polity_code` or legacy `area_code`, `item_prod_code`, `unit`, `value`)
#'   used instead of building it.
#' @return `cells` with:
#'   - `ratio`: the irrigated:rainfed yield ratio used, after the bounds (1 on
#'     a trivial split).
#'   - `yield_rainfed`, `yield_irrigated`: production per hectare of each
#'     regime.
#'   - `yield_max`, `yield_min`: the bounds applied; `NA` where the item has
#'     no yields to set them.
#'   - `method_regime_split`: `"yield_ratio"`, `"trivial_rainfed_only"`,
#'     `"trivial_irrigated_only"`, `"no_area"` or `"no_ratio"`.
#'   - `method_regime_bound`: the ceiling: `"not_binding"`, `"clipped"`,
#'     `"clipped_at_one"` (lowered to 1 and still above `Y_max`: the mean
#'     yield itself exceeds it), `"no_bound"`, `"not_applicable_trivial"` or
#'     `"not_applicable"` (no area, or no ratio).
#'   - `method_rainfed_floor`: the floor: `"not_binding"`, `"rainfed_floor"`,
#'     `"rainfed_floor_at_one"` (lowered to 1 and still below `Y_min`: the
#'     mean yield itself is below it), `"no_bound"`,
#'     `"not_applicable_trivial"` or `"not_applicable"`.
#'   - `method_bound_source`: which yields set the bounds: `"own_yields"`,
#'     `"bound_via_spam_crop"`, either suffixed `"_global"` where a regional
#'     pool fell back to the world's, or `"none"`.
#'   - `method_yield_bound`: the `bound` chosen.
#' @export
#' @examples
#' cells <- tibble::tribble(
#'   ~polity_code, ~item_prod_code, ~production_t, ~rainfed_ha, ~irrigated_ha,
#'   ~ratio_unbounded,
#'   "ESP-1800-2025", 15L, 500, 100, 50, 1.8
#' )
#' production <- tibble::tribble(
#'   ~year, ~polity_code, ~item_prod_code, ~unit, ~value,
#'   2010L, "ESP-1800-2025", 15L, "tonnes", 3000,
#'   2010L, "ESP-1800-2025", 15L, "ha", 1000
#' )
#' split_regime_yield(cells, production = production)
split_regime_yield <- function(
  cells,
  bound = c("global", "region"),
  production = NULL
) {
  bound <- rlang::arg_match(bound)
  .ryr_require_cols(
    cells,
    c(
      "item_prod_code",
      "production_t",
      "rainfed_ha",
      "irrigated_ha",
      "ratio_unbounded"
    ),
    "cells"
  )
  .ryr_ensure_polity(
    cells,
    "cells",
    year_col = if (rlang::has_name(cells, "year")) "year" else NULL
  )
  .ryr_check_split_values(cells)
  if (nrow(cells) == 0L) {
    if (!is.null(production)) {
      production <- .ryr_trim_production(production)
    }
    empty_bounds <- list(
      global = tibble::tibble(
        item_prod_code = integer(),
        yield_max = double(),
        yield_min = double(),
        method_bound_source = character()
      ),
      region = tibble::tibble(
        item_prod_code = integer(),
        region = character(),
        yield_max = double(),
        yield_min = double(),
        method_bound_source = character()
      )
    )
    out <- cells |>
      .ryr_attach_bounds(empty_bounds, bound) |>
      .ryr_split()
    return(whep_carry_access(out, cells, production))
  }
  production <- production %||%
    get_primary_production(
      years = .ryr_bound_years()
    )
  production <- .ryr_trim_production(production)
  bounds <- .ryr_yield_bounds(
    production,
    bound,
    unique(as.integer(cells$item_prod_code))
  )
  out <- cells |>
    .ryr_attach_bounds(bounds, bound) |>
    .ryr_split()
  whep_carry_access(out, cells, production)
}

# -- Constants ---------------------------------------------------------------

# The long-term ratio is capped at 10, i.e. 9 on its excess
# `(ratio_level - 1) x ratio_spatial`. An assumption of the method, not a
# sourced value.
.ryr_level_cap <- function() {
  10
}

# SPAM2010 v2.0 is the single anchor year.
.ryr_anchor_year <- function() {
  2010L
}

# The LPJmL normalisers are 30-year means, taken as the 30 most recent years of
# the run (it ends in 2023) and fixed for every target year, so the country
# normaliser is one number per crop and country.
.ryr_normal_window <- function() {
  1994:2023
}

# The first industrial Haber-Bosch output (BASF Oppau, 1913) is where
# smil_2001_synthetic_n_global starts; its documentation fixes earlier years
# at zero synthetic N.
.ryr_first_synthetic_year <- function() {
  1913L
}

# FAOSTAT's fertiliser series starts in 1961; the Smil back-cast scales the
# global series by each country's mean share over 1961-1965, as
# prepare_nitrogen_inputs() does.
.ryr_smil_share_window <- function() {
  1961:1965
}

# The yield bounds pool national yields over 1961-2023; the ceiling is their
# 99th percentile.
.ryr_bound_years <- function() {
  1961:2023
}

.ryr_bound_prob <- function() {
  0.99
}

# The rainfed-yield floor, the 1st percentile of the same pool.
.ryr_floor_prob <- function() {
  0.01
}

# The two products whose harvested area WHEP books jointly on one item
# (inst/extdata/harmonization/primary_double.csv, `Multi_area`), and the SPAM
# aggregate each product belongs to (Yu et al. 2020, Table S3: linseed and
# hempseed in `ooil`, flax and true hemp in `ofib`).
#
# The codes are FAOSTAT QCL item codes, read from the raw
# `faostat-production` pin. FAOSTAT's current QCL books flax fibre as 771
# "Flax, raw or retted" (France 2010: 372,100 t), and primary_double.csv names
# the same code since whep#1302; earlier vintages called it 773.
.ryr_dominance_products <- function() {
  tibble::tribble(
    ~item_prod_code, ~seed_code, ~fibre_code,
    772L,            333L,       771L,
    776L,            336L,       777L
  )
}

.ryr_data_keys <- function() {
  c(
    "spam",
    "fertilizer",
    "cropland",
    "luh2",
    "faostat_production",
    "lpjml",
    "lpjml_window",
    "lpjml_grid",
    "cache"
  )
}

# -- Input checks -------------------------------------------------------------

.ryr_require_cols <- function(data, cols, name) {
  missing <- setdiff(cols, names(data))
  if (length(missing) == 0L) {
    return(invisible(data))
  }
  cli::cli_abort(
    "{.arg {name}} is missing column{?s} {.field {missing}}.",
    class = "whep_regime_yield_columns"
  )
}

.ryr_check_data <- function(data) {
  data <- data %||% list()
  unknown <- setdiff(names(data), .ryr_data_keys())
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "Unknown {.arg data} element{?s}: {.val {unknown}}.",
        i = "Known elements: {.val {(.ryr_data_keys())}}."
      ),
      class = "whep_regime_yield_data"
    )
  }
  if (!is.null(data$cache) && !is.environment(data$cache)) {
    cli::cli_abort(
      "{.code data$cache} must be an environment, not
       {.cls {class(data$cache)}}.",
      class = "whep_regime_yield_data"
    )
  }
  data
}

# An input that does not depend on the cells, or the table the engine reduces
# it to. With `data$cache` it is the stored value under `key` when an earlier
# call stored one, and otherwise `read` -- not evaluated on a hit -- stored for
# the next call. Without a cache every call evaluates `read`, so a single call
# is unchanged. Only tables that are the same for every cell set may be kept
# here: the caller shares the cache between calls that differ in `cells` alone.
.ryr_once <- function(data, key, read) {
  cache <- data$cache
  if (is.null(cache)) {
    return(read)
  }
  if (!exists(key, envir = cache, inherits = FALSE)) {
    assign(key, read, envir = cache)
  }
  get(key, envir = cache, inherits = FALSE)
}

.ryr_ensure_polity <- function(data, name, year_col = "year") {
  tryCatch(
    .ensure_polity_key(data, year_col = year_col),
    whep_missing_polity_key = function(cnd) {
      cli::cli_abort(
        "{.arg {name}} is missing territorial key column {.field polity_code}.",
        class = "whep_regime_yield_columns"
      )
    }
  )
}

# The cell key, typed and with coordinates rounded to the 0.5-degree centres
# every join below uses. An item the crop map does not know has no source for
# its ratio, so it is refused rather than given one.
.ryr_check_cells <- function(cells) {
  .ryr_require_cols(cells, c("lon", "lat", "item_prod_code", "year"), "cells")
  keyed <- .ryr_ensure_polity(cells, "cells", year_col = "year")
  out <- tibble::new_tibble(
    list(
      lon = round(as.numeric(keyed$lon), 2),
      lat = round(as.numeric(keyed$lat), 2),
      polity_code = as.character(keyed$polity_code),
      item_prod_code = as.integer(keyed$item_prod_code),
      year = as.integer(keyed$year)
    ),
    nrow = nrow(keyed)
  ) |>
    vctrs::vec_unique()
  if (any(vapply(out, anyNA, logical(1L)))) {
    cli::cli_abort(
      "{.arg cells} has missing values in its key columns.",
      class = "whep_regime_yield_columns"
    )
  }
  unmapped <- setdiff(out$item_prod_code, .ryr_mapping()$item_prod_code)
  if (length(unmapped) > 0L) {
    cli::cli_abort(
      c(
        "{length(unmapped)} item{?s} ha{?s/ve} no row in
         {.code regime_yield_crop_mapping}: {.val {unmapped}}.",
        i = "Every item needs a SPAM crop and an LPJmL CFT for its ratio."
      ),
      class = "whep_regime_yield_items"
    )
  }
  out
}

.ryr_finalize_polity_cols <- function(df) {
  codes <- as.character(df$polity_code)
  pr <- whep::polity_regions
  pr_idx <- match(codes, pr$polity_code)
  cw <- whep::polity_area_crosswalk
  cw_idx <- match(codes, as.character(cw$polity_code))
  out <- tibble::as_tibble(df)
  out$reporting_polity_code <- codes
  out$reporting_polity_name <- as.character(pr$polity_name[pr_idx])
  out$reporting_polity_has_geometry <- as.logical(cw$has_geometry[cw_idx])
  pos <- match("polity_code", names(out))
  added <- c(
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry"
  )
  base_cols <- setdiff(names(out), added)
  ord_cols <- append(base_cols, added, after = pos)
  out[, ord_cols, drop = FALSE]
}

.ryr_check_split_values <- function(cells) {
  num_cols <- c("production_t", "rainfed_ha", "irrigated_ha")
  bad_num <- vapply(
    num_cols,
    function(col) {
      v <- cells[[col]]
      !is.numeric(v) || any(!is.finite(v) | v < 0)
    },
    logical(1L)
  )
  if (any(bad_num)) {
    cli::cli_abort(
      "{.field production_t}, {.field rainfed_ha} and {.field irrigated_ha}
       must be finite and not negative.",
      class = "whep_regime_yield_columns"
    )
  }
  r <- cells$ratio_unbounded
  all_na_lgl <- is.logical(r) && all(is.na(r))
  bad_ratio <- (!is.numeric(r) && !all_na_lgl) ||
    (is.numeric(r) &&
      any(is.nan(r) | (!is.na(r) & (!is.finite(r) | r < 1))))
  if (bad_ratio) {
    cli::cli_abort(
      "{.field ratio_unbounded} must be {.code NA} or finite and at least 1.",
      class = "whep_regime_yield_columns"
    )
  }
  invisible(cells)
}

.ryr_mapping <- function() {
  mapping <- whep::regime_yield_crop_mapping |>
    dplyr::transmute(
      item_prod_code = as.integer(.data$item_prod_code),
      spam_crop = .data$spam_crop,
      spam_basis = .data$spam_basis,
      lpjml_crop = stringr::str_replace_all(.data$lpjml_cft, "_", " ")
    )
  known <- c(
    "direct",
    "direct_aggregate",
    "group_proxy",
    "proxy",
    "composite_weighted",
    "product_dominance"
  )
  odd <- setdiff(mapping$spam_basis, known)
  if (length(odd) > 0L) {
    cli::cli_abort(
      "Unknown {.field spam_basis} {.val {odd}} in
       {.code regime_yield_crop_mapping}.",
      class = "whep_regime_yield_items"
    )
  }
  mapping
}

# -- Anchor: SPAM2010 ratio per polity and item -------------------------------

# Resolve each polity code to the SPAM2010 ISO3 key: its own ISO3 when SPAM
# carries it, or its unique reachable successor ISO3 for a 1:1 historical
# continuation (e.g. Bechuanaland -> BWA, Tanganyika -> TZA). A dissolved
# federation with several successors stays NA and takes the global SPAM ratio.
.ryr_polity_spam_iso3 <- function(polity_codes, available_iso3) {
  iso3 <- .polity_iso3_vec(polity_codes)
  miss <- !is.na(polity_codes) & (is.na(iso3) | !(iso3 %in% available_iso3))
  if (!any(miss)) {
    return(iso3)
  }
  succ <- .successor_iso3_map(unique(polity_codes[miss]), available_iso3)
  single <- succ[lengths(succ) == 1L]
  if (length(single) == 0L) {
    return(iso3)
  }
  resolved <- vapply(single, `[[`, character(1), 1L)
  idx <- match(polity_codes[miss], names(resolved))
  hit <- !is.na(idx)
  iso3[which(miss)[hit]] <- unname(resolved[idx[hit]])
  iso3
}

# Irrigated over rainfed yield from the regimes' summed harvested area and
# production; NA unless both regimes have area and the rainfed one a harvest.
.ryr_ratio <- function(h_i, p_i, h_r, p_r) {
  defined <- h_i > 0 & h_r > 0 & p_r > 0
  dplyr::if_else(defined, (p_i / h_i) / (p_r / h_r), NA_real_)
}

.ryr_anchor <- function(pairs, data) {
  if (nrow(pairs) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      item_prod_code = integer(),
      ratio_spam = double(),
      spam_crop_used = character(),
      method_ratio_anchor = character(),
      method_dominance = character()
    ))
  }
  mapping <- .ryr_mapping()
  spam <- .ryr_once(
    data,
    "spam_totals",
    if (is.null(data$spam)) {
      .read_spam_country_totals("2010")
    } else {
      .ryr_spam_totals(data$spam)
    }
  )
  pairs <- pairs |>
    dplyr::left_join(
      dplyr::select(mapping, "item_prod_code", "spam_crop", "spam_basis"),
      by = "item_prod_code"
    ) |>
    dplyr::mutate(
      iso3 = .ryr_polity_spam_iso3(
        .data$polity_code,
        unique(spam$country$iso3)
      )
    )
  kind <- dplyr::case_when(
    pairs$spam_basis == "composite_weighted" ~ "composite",
    pairs$spam_basis == "product_dominance" ~ "dominance",
    .default = "pooled"
  )
  parts <- list()
  if (any(kind == "pooled")) {
    parts$pooled <- .ryr_anchor_pooled(pairs[kind == "pooled", ], spam)
  }
  if (any(kind == "composite")) {
    parts$composite <- .ryr_anchor_composite(pairs[kind == "composite", ], spam)
  }
  if (any(kind == "dominance")) {
    # The raw pin, not WHEP's production: see `.ryr_dominance_tonnes()`.
    tonnes <- .ryr_once(
      data,
      "dominance_tonnes",
      .ryr_dominance_tonnes(
        data$faostat_production %||% whep_read_file("faostat-production")
      )
    )
    parts$dominance <- .ryr_anchor_dominance(
      pairs[kind == "dominance", ],
      spam,
      tonnes
    )
  }
  dplyr::bind_rows(parts) |>
    dplyr::mutate(
      method_dominance = dplyr::if_else(
        .data$item_prod_code %in% .ryr_dominance_products()$item_prod_code,
        "dominance_raw_faostat",
        "not_applicable"
      )
    ) |>
    dplyr::select(
      "polity_code",
      "item_prod_code",
      "ratio_spam",
      "spam_crop_used",
      "method_ratio_anchor",
      "method_dominance"
    )
}

# SPAM harvested area and production summed per SPAM crop and regime, per
# ISO3 country code and for the world (every pixel, mapped or not).
.ryr_spam_totals <- function(spam) {
  .ryr_require_cols(
    spam,
    c("iso3", "spam_crop", "technology", "harvested_area_ha", "production_t"),
    "spam"
  )
  dt <- data.table::as.data.table(spam)[
    technology %in% c("I", "R"),
    list(
      iso3,
      spam_crop,
      technology,
      h = harvested_area_ha,
      p = production_t
    )
  ]
  if (nrow(dt) == 0L || anyNA(dt$h) || anyNA(dt$p)) {
    cli::cli_abort(
      "The SPAM table is empty or has missing harvested area or production
       values.",
      class = "whep_regime_yield_spam"
    )
  }
  country <- dt[,
    list(h = sum(h), p = sum(p)),
    by = c("iso3", "spam_crop", "technology")
  ]
  global <- country[,
    list(h = sum(h), p = sum(p)),
    by = c("spam_crop", "technology")
  ]
  list(
    country = .ryr_spread_tech(country),
    global = .ryr_spread_tech(global)
  )
}

.ryr_spread_tech <- function(dt) {
  tibble::as_tibble(dt) |>
    tidyr::pivot_wider(
      names_from = "technology",
      values_from = c("h", "p"),
      values_fill = 0
    ) |>
    ensure_columns(
      tibble::tibble(
        h_I = double(),
        h_R = double(),
        p_I = double(),
        p_R = double()
      ),
      defaults = list(h_I = 0, h_R = 0, p_I = 0, p_R = 0)
    ) |>
    dplyr::rename(h_i = "h_I", h_r = "h_R", p_i = "p_I", p_r = "p_R")
}

# Each distinct `spam_crop` string of the pairs, one row per member crop. The
# members are keyed on that string, not on the item, because a dominance item
# uses a different SPAM crop in different countries.
.ryr_members <- function(pairs, sep) {
  u <- dplyr::distinct(pairs, .data$spam_crop)
  if (nrow(u) == 0L) {
    return(tibble::tibble(spam_crop = character(), member = character()))
  }
  u |>
    dplyr::mutate(member = stringr::str_split(.data$spam_crop, sep)) |>
    tidyr::unnest_longer("member", ptype = character())
}

# Regime totals of each member joined on, for the countries or the world.
.ryr_join_members <- function(members, totals) {
  dplyr::inner_join(
    members,
    dplyr::rename(totals, member = "spam_crop"),
    by = "member",
    relationship = "many-to-many"
  )
}

# The ratio of the regimes summed over the members (pooled).
.ryr_sum_regimes <- function(x, by) {
  x |>
    dplyr::summarise(
      dplyr::across(c("h_i", "p_i", "h_r", "p_r"), sum),
      .by = dplyr::all_of(by)
    ) |>
    dplyr::mutate(
      ratio = .ryr_ratio(.data$h_i, .data$p_i, .data$h_r, .data$p_r)
    ) |>
    dplyr::select(dplyr::all_of(c(by, "ratio")))
}

# The members' own ratios, weighted by their harvested area (irrigated plus
# rainfed); members without a ratio are dropped, which renormalises the rest.
.ryr_weigh_members <- function(x, by) {
  x |>
    dplyr::mutate(
      ratio = .ryr_ratio(.data$h_i, .data$p_i, .data$h_r, .data$p_r),
      weight = .data$h_i + .data$h_r
    ) |>
    dplyr::filter(!is.na(.data$ratio)) |>
    dplyr::summarise(
      ratio = sum(.data$weight * .data$ratio) / sum(.data$weight),
      .by = dplyr::all_of(by)
    )
}

# The country and global ratio of each pair's `spam_crop`, by `combine`
# (`.ryr_sum_regimes` pools, `.ryr_weigh_members` weighs).
.ryr_scope_ratios <- function(pairs, spam, sep, combine) {
  members <- .ryr_members(pairs, sep)
  country <- .ryr_join_members(members, spam$country) |>
    combine(c("iso3", "spam_crop")) |>
    dplyr::rename(ratio_country = "ratio")
  global <- .ryr_join_members(members, spam$global) |>
    combine("spam_crop") |>
    dplyr::rename(ratio_global = "ratio")
  pairs |>
    dplyr::left_join(country, by = c("iso3", "spam_crop")) |>
    dplyr::left_join(global, by = "spam_crop")
}

# One SPAM crop, or several joined by `+` and pooled: the ratio of the summed
# regimes, in the country or, where it has none, in the world.
.ryr_anchor_pooled <- function(pairs, spam) {
  .ryr_scope_ratios(pairs, spam, "\\+", .ryr_sum_regimes) |>
    .ryr_pick_scope("spam") |>
    dplyr::mutate(spam_crop_used = .data$spam_crop)
}

# The country ratio where there is one, else the global one, stamped.
.ryr_pick_scope <- function(x, prefix) {
  x |>
    dplyr::mutate(
      ratio_spam = dplyr::coalesce(.data$ratio_country, .data$ratio_global),
      method_ratio_anchor = dplyr::case_when(
        !is.na(.data$ratio_country) ~ paste0(prefix, "_country"),
        !is.na(.data$ratio_global) ~ paste0(prefix, "_global"),
        .default = "spam_none"
      )
    )
}

# Composites: the member crops' ratios weighted by their harvested area;
# undefined members dropped, the rest renormalised; none left, the global
# composite (global ratios, global weights).
.ryr_anchor_composite <- function(pairs, spam) {
  .ryr_scope_ratios(pairs, spam, "\\+", .ryr_weigh_members) |>
    .ryr_pick_scope("spam_composite") |>
    dplyr::mutate(spam_crop_used = .data$spam_crop)
}

# Linum and Hemp: the SPAM aggregate of the dominant product, per country.
# country produced neither product the world's dominant product is used with
# its global ratio.
.ryr_anchor_dominance <- function(pairs, spam, tonnes) {
  chosen <- pairs |>
    dplyr::select(-"spam_crop") |>
    dplyr::left_join(
      .ryr_dominance(pairs, tonnes),
      by = c("polity_code", "item_prod_code")
    ) |>
    dplyr::mutate(spam_crop = .data$spam_crop_used)
  .ryr_scope_ratios(chosen, spam, "\\+", .ryr_sum_regimes) |>
    dplyr::mutate(
      ratio_country = dplyr::if_else(
        .data$dominance_basis == "country",
        .data$ratio_country,
        NA_real_
      )
    ) |>
    .ryr_pick_scope("spam_dominance") |>
    dplyr::mutate(
      method_ratio_anchor = dplyr::if_else(
        .data$dominance_basis == "world" &
          .data$method_ratio_anchor != "spam_none",
        "spam_dominance_world",
        .data$method_ratio_anchor
      )
    )
}

# Seed or fibre per polity, from FAOSTAT production summed over 1961-2023;
# a polity that produced neither takes the world's dominant product. A tie
# goes to the fibre (`ooil` only where seed production exceeds fibre).
.ryr_dominance <- function(pairs, tonnes) {
  world <- tonnes |>
    dplyr::summarise(value = sum(.data$value), .by = "item_prod_code")
  pairs |>
    dplyr::select("polity_code", "iso3", "item_prod_code") |>
    dplyr::mutate(
      dom_key = dplyr::coalesce(.data$iso3, .data$polity_code)
    ) |>
    dplyr::left_join(.ryr_dominance_products(), by = "item_prod_code") |>
    .ryr_attach_tonnes(tonnes, "seed_code", "seed_t", "dom_key") |>
    .ryr_attach_tonnes(tonnes, "fibre_code", "fibre_t", "dom_key") |>
    .ryr_attach_tonnes(world, "seed_code", "world_seed_t") |>
    .ryr_attach_tonnes(world, "fibre_code", "world_fibre_t") |>
    dplyr::mutate(
      dominance_basis = dplyr::if_else(
        .data$seed_t + .data$fibre_t > 0,
        "country",
        "world"
      ),
      seed_wins = dplyr::if_else(
        .data$dominance_basis == "country",
        .data$seed_t > .data$fibre_t,
        .data$world_seed_t > .data$world_fibre_t
      ),
      spam_crop_used = dplyr::if_else(.data$seed_wins, "ooil", "ofib")
    ) |>
    dplyr::select(
      "polity_code",
      "item_prod_code",
      "spam_crop_used",
      "dominance_basis"
    )
}

# FAOSTAT tonnes of the seed and fibre products per polity ISO3, 1961-2023,
# read from the raw `faostat-production` pin, whose item codes are the ones
# primary_double.csv consolidates (whep#1302): reading WHEP's production
# instead would take a full 1961-2023 build to rank two products. Reporting
# areas are resolved to `polity_code` at Boundary 1; aggregates with no polity
# (World, regions, the China 351 aggregate) are dropped.
.ryr_dominance_tonnes <- function(production) {
  products <- .ryr_dominance_products()
  codes <- c(products$seed_code, products$fibre_code)
  if (
    rlang::has_name(production, "polity_code") &&
      !rlang::has_name(production, "Area Code")
  ) {
    .ryr_require_cols(
      production,
      c("polity_code", "item_prod_code", "year", "value"),
      "faostat_production"
    )
    resolved <- production |>
      dplyr::transmute(
        polity_code = as.character(.data$polity_code),
        item_prod_code = as.integer(.data$item_prod_code),
        year = as.integer(.data$year),
        value = as.numeric(.data$value)
      ) |>
      dplyr::filter(
        !is.na(.data$polity_code),
        .data$item_prod_code %in% codes,
        .data$year %in% .ryr_bound_years(),
        !is.na(.data$value)
      )
  } else {
    .ryr_require_cols(
      production,
      c("Area Code", "Item Code", "Element", "Year", "Value"),
      "faostat_production"
    )
    check_labels_supplied(
      production,
      "Element",
      "Production",
      details = c(i = "Source: the {.val faostat-production} pin.")
    )
    resolved <- production |>
      dplyr::transmute(
        area_code = as.integer(.data[["Area Code"]]),
        item_prod_code = as.integer(.data[["Item Code"]]),
        year = as.integer(.data$Year),
        element = .data$Element,
        value = as.numeric(.data$Value)
      ) |>
      dplyr::filter(
        .data$element == "Production",
        .data$item_prod_code %in% codes,
        .data$year %in% .ryr_bound_years(),
        !is.na(.data$value)
      ) |>
      .ensure_polity_key(year_col = "year") |>
      dplyr::filter(!is.na(.data$polity_code))
  }
  resolved |>
    dplyr::mutate(
      iso3 = dplyr::coalesce(
        .polity_iso3_vec(.data$polity_code),
        .data$polity_code
      )
    ) |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("iso3", "item_prod_code")
    )
}

# Join one product's tonnes on by its code column (and the country key, when
# given), zero where the polity produced none.
.ryr_attach_tonnes <- function(x, tonnes, code_col, value_col, area = NULL) {
  keyed <- dplyr::rename(tonnes, !!code_col := "item_prod_code")
  by <- code_col
  if (!is.null(area)) {
    keyed <- dplyr::rename(keyed, !!area := "iso3")
    by <- c(area, code_col)
  }
  x |>
    dplyr::left_join(dplyr::rename(keyed, !!value_col := "value"), by = by) |>
    dplyr::mutate(!!value_col := dplyr::coalesce(.data[[value_col]], 0))
}

# -- Level: the fertiliser-N scaling ------------------------------------------

.ryr_trend <- function(polity_years, data) {
  needs_n <- any(polity_years$year >= .ryr_first_synthetic_year())
  national <- if (needs_n) {
    .ryr_n_intensity(polity_years, data)
  } else {
    list(n = .ryr_n_proto(), intensity = .ryr_n_intensity_proto())
  }
  n_t <- .ryr_n_t(polity_years, national)
  n_2010 <- .ryr_n_2010(polity_years, national$intensity)
  polity_years |>
    dplyr::left_join(n_t, by = c("polity_code", "year")) |>
    dplyr::left_join(n_2010, by = c("polity_code", "year")) |>
    dplyr::mutate(
      method_ratio_trend = .ryr_trend_stamp(
        .data$year,
        .data$n_ha,
        .data$n_ha_2010,
        .data$n_path
      ),
      method_ratio_n_2010 = dplyr::if_else(
        .data$year < .ryr_first_synthetic_year(),
        "not_needed",
        dplyr::coalesce(.data$n_2010_path, "none")
      ),
      method_ratio_cropland = dplyr::case_when(
        .data$method_ratio_trend %in% c("pre_synthetic_n", .ryr_no_n_pre()) ~
          "not_needed",
        .default = dplyr::coalesce(.data$cropland_path, "none")
      ),
      n_scale = dplyr::case_when(
        .data$method_ratio_trend %in%
          c("pre_synthetic_n", .ryr_no_n_pre(), "n_2010_zero") ~ 0,
        is.na(.data$n_ha) | is.na(.data$n_ha_2010) ~ NA_real_,
        .default = .data$n_ha / .data$n_ha_2010
      )
    ) |>
    dplyr::select(
      "polity_code",
      "year",
      "n_scale",
      "method_ratio_trend",
      "method_ratio_n_2010",
      "method_ratio_cropland"
    )
}

# Before 1961 a territory for which nothing reported N in 1961-1965 (no
# Smil back-cast of its own or of the polity it belonged to) had no synthetic
# N, so its level is 1.
.ryr_no_n_pre <- function() {
  "no_n_reported_pre1961"
}

# The trend stamp. A missing n_t before 1961 with no reporting polity found
# is that zero; a lineage that found a reporter whose cropland is missing
# is `no_cropland` (NA), so a gap in the land series is never read as "no N".
.ryr_trend_stamp <- function(year, n_ha, n_ha_2010, n_path) {
  first_faostat <- min(.ryr_smil_share_window())
  dplyr::case_when(
    year < .ryr_first_synthetic_year() ~ "pre_synthetic_n",
    is.na(n_ha) & is.na(n_path) & year < first_faostat ~ .ryr_no_n_pre(),
    is.na(n_ha_2010) ~ "no_n_2010",
    n_ha_2010 == 0 ~ "n_2010_zero",
    is.na(n_ha) & !is.na(n_path) ~ "no_cropland",
    is.na(n_ha) ~ "no_n_t",
    .default = n_path
  )
}

.ryr_n_proto <- function() {
  tibble::tibble(
    polity_code = character(),
    year = integer(),
    synthetic_n_t = double(),
    n_source = character()
  )
}

.ryr_n_intensity_proto <- function() {
  tibble::tibble(
    polity_code = character(),
    year = integer(),
    synthetic_n_t = double(),
    cropland_ha = double(),
    n_ha = double(),
    n_source = character(),
    cropland_source = character()
  )
}

# n_t of a polity in year t. Its own FAOSTAT (or Smil back-cast) value
# where it reports one; otherwise the value of the polity that reported
# fertiliser for its territory that year, found by walking the `predecessor`
# edges of [polities] directly on `polity_code` (the USSR's N per hectare
# of USSR cropland for Russia before 1992). The walk runs towards every polity
# that reported N, whether or not its cropland is known, so a missing cropland
# shows as `no_cropland` (`n_path` set, `n_ha` NA) rather than as a territory
# with no N.
.ryr_n_t <- function(polity_years, national) {
  intensity <- national$intensity
  own <- intensity |>
    dplyr::transmute(
      .data$polity_code,
      .data$year,
      n_ha = .data$n_ha,
      n_path = .data$n_source,
      cropland_path = .data$cropland_source
    )
  rest <- polity_years |>
    dplyr::filter(
      .data$year >= .ryr_first_synthetic_year(),
      !is.na(.data$polity_code)
    ) |>
    dplyr::anti_join(own, by = c("polity_code", "year"))
  support <- .ryr_as_support(national$n$polity_code, national$n$year)
  polity_int <- national$n |>
    dplyr::left_join(
      dplyr::select(
        intensity,
        "polity_code",
        "year",
        "n_ha",
        cropland_path = "cropland_source"
      ),
      by = c("polity_code", "year"),
      relationship = "one-to-one"
    ) |>
    dplyr::select("polity_code", "year", "n_ha", "n_source", "cropland_path")
  inherited <- .ryr_lineage(rest, support) |>
    dplyr::inner_join(
      polity_int,
      by = c(lineage_polity_code = "polity_code", "year"),
      relationship = "many-to-one"
    ) |>
    dplyr::transmute(
      .data$polity_code,
      .data$year,
      .data$n_ha,
      n_path = paste0(
        .data$n_source,
        "_",
        .ryr_lineage_label(.data$method_polity_lineage)
      ),
      .data$cropland_path
    )
  dplyr::bind_rows(own, inherited)
}

# n_2010 of a polity. Its own 2010 value (exact polity match or unique
# same-family interval in 2010, e.g. RUS-2014-2025 -> RUS-1991-2014); for a
# historical polity with none (the USSR, which did not exist in 2010), its
# successors' combined 2010 N over their combined 2010 cropland.
.ryr_n_2010 <- function(polity_years, intensity) {
  base <- intensity |>
    dplyr::filter(.data$year == .ryr_anchor_year())
  keyed <- polity_years |>
    dplyr::filter(
      .data$year >= .ryr_first_synthetic_year(),
      !is.na(.data$polity_code)
    )
  exact_idx <- match(keyed$polity_code, base$polity_code)
  base_fam <- .polity_family(base$polity_code)
  uniq_fam <- !is.na(base_fam) &
    !duplicated(base_fam) &
    !duplicated(base_fam, fromLast = TRUE)
  fam_idx <- match(
    .polity_family(keyed$polity_code),
    dplyr::if_else(uniq_fam, base_fam, NA_character_),
    incomparables = NA_character_
  )
  idx <- dplyr::coalesce(exact_idx, fam_idx)
  hit <- !is.na(idx)
  own <- keyed[hit, , drop = FALSE] |>
    dplyr::mutate(
      n_ha_2010 = base$n_ha[idx[hit]],
      n_2010_path = "own"
    )
  historical <- keyed[!hit, , drop = FALSE]
  dplyr::bind_rows(own, .ryr_successor_n_2010(historical, base))
}

.ryr_successor_n_2010 <- function(historical, base) {
  proto <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    n_ha_2010 = double(),
    n_2010_path = character()
  )
  if (nrow(historical) == 0L || nrow(base) == 0L) {
    return(proto)
  }
  successors <- .ryr_successors(historical, unique(base$polity_code))
  if (nrow(successors) == 0L) {
    return(proto)
  }
  idx <- match(successors$successor, base$polity_code)
  successors |>
    dplyr::mutate(
      synthetic_n_t = base$synthetic_n_t[idx],
      cropland_ha = base$cropland_ha[idx]
    ) |>
    dplyr::filter(!is.na(.data$synthetic_n_t)) |>
    dplyr::summarise(
      n_ha_2010 = sum(.data$synthetic_n_t) / sum(.data$cropland_ha),
      .by = c("historical", "year")
    ) |>
    dplyr::transmute(
      polity_code = .data$historical,
      .data$year,
      .data$n_ha_2010,
      n_2010_path = "successors"
    )
}

# The successors of each historical (polity_code, year): the `candidates`
# polities whose lineage in that year walks back to the historical polity.
# Returns `historical`, `year`, `successor`.
.ryr_successors <- function(historical, candidates) {
  proto <- tibble::tibble(
    historical = character(),
    year = integer(),
    successor = character()
  )
  polity <- historical |>
    dplyr::distinct(.data$polity_code, .data$year) |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::rename(historical = "polity_code")
  if (nrow(polity) == 0L) {
    return(proto)
  }
  pairs <- tidyr::expand_grid(
    polity_code = as.character(candidates),
    year = unique(polity$year)
  )
  support <- .ryr_as_support(polity$historical, polity$year)
  .ryr_lineage(pairs, support) |>
    dplyr::inner_join(
      polity,
      by = c(lineage_polity_code = "historical", "year"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(.data$lineage_polity_code != .data$polity_code) |>
    dplyr::transmute(
      historical = .data$lineage_polity_code,
      .data$year,
      successor = .data$polity_code
    )
}

# One-year intervals of the given polities, the support lineage walks towards.
.ryr_as_support <- function(polity_code, year) {
  tibble::tibble(polity_code = polity_code, start_year = as.integer(year)) |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::distinct() |>
    dplyr::mutate(end_year = .data$start_year + 1L)
}

# Pure polity-code BFS lineage walker over `whep::polities` `predecessor`,
# aggregate, and routed-part edges, returning resolved `(polity_code, year)`
# pairs against `support`. Years the support does not cover cannot be resolved
# and are left out (their n stays NA and is stamped by the caller).
.ryr_lineage <- function(pairs, support) {
  pairs <- dplyr::filter(
    pairs,
    .data$year %in% support$start_year,
    !is.na(.data$polity_code)
  )
  if (nrow(pairs) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      year = integer(),
      lineage_polity_code = character(),
      method_polity_lineage = character()
    ))
  }
  .ryr_walk_polity_lineage(pairs, support) |>
    dplyr::filter(!is.na(.data$lineage_polity_code))
}

.ryr_walk_polity_lineage <- function(
  pairs,
  support,
  polities = whep::polities
) {
  columns <- as.list(polities)
  is_geometry <- purrr::map_lgl(columns, \(col) inherits(col, "sfc")) |
    names(columns) %in% attr(polities, "sf_column")
  pol_tbl <- tibble::as_tibble(columns[!is_geometry])
  keyed <- pairs |>
    dplyr::transmute(
      pair_id = dplyr::row_number(),
      polity_code = as.character(.data$polity_code),
      year = as.integer(.data$year)
    )
  frontier <- dplyr::transmute(
    keyed,
    pair_id = .data$pair_id,
    year = .data$year,
    code = .data$polity_code,
    depth = 0L,
    path = "0",
    via_aggregate = FALSE
  )
  hits <- tibble::tibble(
    pair_id = integer(0),
    lineage_polity_code = character(0),
    method_polity_lineage = character(0),
    depth = integer(0),
    path = character(0)
  )
  descendants <- .lineage_descendants(pol_tbl)
  edges <- .lineage_edges(pol_tbl)
  depth <- 0L
  while (nrow(frontier) > 0L && depth <= 12L) {
    excluded <- if (depth > 0L) descendants
    step <- .lineage_resolve_frontier(frontier, support, excluded)
    hits <- dplyr::bind_rows(hits, step$hits)
    frontier <- .lineage_expand(step$pending, edges)
    depth <- depth + 1L
  }
  picked <- hits |>
    dplyr::arrange(.data$pair_id, .data$depth, .data$path) |>
    dplyr::distinct(.data$pair_id, .keep_all = TRUE) |>
    dplyr::select("pair_id", "lineage_polity_code", "method_polity_lineage")
  keyed |>
    dplyr::left_join(picked, by = "pair_id") |>
    dplyr::mutate(
      method_polity_lineage = dplyr::coalesce(
        .data$method_polity_lineage,
        "unresolved"
      )
    ) |>
    dplyr::select(
      "polity_code",
      "year",
      "lineage_polity_code",
      "method_polity_lineage"
    )
}

.ryr_lineage_label <- function(method) {
  dplyr::case_when(
    method == "anchor" ~ "shared_polity",
    .default = method
  )
}

# National synthetic N per hectare of cropland, by polity and year: a list of
# the N rows (`n`, whether or not the polity has cropland that year) and the
# intensity rows (`intensity`, those with cropland).
.ryr_n_intensity <- function(polity_years, data) {
  years <- sort(unique(c(polity_years$year, .ryr_anchor_year())))
  years <- years[years >= .ryr_first_synthetic_year()]
  if (any(years < min(.ryr_smil_share_window()))) {
    years <- sort(unique(c(years, min(.ryr_smil_share_window()))))
  }
  cropland <- data$cropland %||% get_arable_permanent_land(years = years)
  .ryr_require_cols(cropland, c("year", "cropland_ha"), "cropland")
  cropland <- .ryr_ensure_polity(cropland, "cropland", year_col = "year")
  if (nrow(cropland) == 0L) {
    cli::cli_abort(
      "{.arg cropland} has no rows, so no country has an N intensity.",
      class = "whep_regime_yield_columns"
    )
  }
  land <- cropland |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::transmute(
      polity_code = as.character(.data$polity_code),
      year = as.integer(.data$year),
      cropland_ha = .data$cropland_ha,
      cropland_source = "own"
    ) |>
    dplyr::summarise(
      cropland_ha = sum(.data$cropland_ha),
      cropland_source = dplyr::first(.data$cropland_source),
      .by = c("polity_code", "year")
    )
  n_rows <- .ryr_once(
    data,
    "synthetic_n",
    .ryr_synthetic_n(
      data$fertilizer %||% whep_read_file("faostat-fertilizer-nutrients")
    )
  ) |>
    dplyr::filter(.data$year %in% years)
  land <- dplyr::bind_rows(land, .ryr_successor_cropland(n_rows, land, data))
  intensity <- n_rows |>
    dplyr::inner_join(land, by = c("polity_code", "year")) |>
    dplyr::mutate(
      n_ha = dplyr::if_else(
        .data$cropland_ha > 0,
        .data$synthetic_n_t / .data$cropland_ha,
        NA_real_
      )
    ) |>
    dplyr::filter(!is.na(.data$n_ha)) |>
    dplyr::select(
      "polity_code",
      "year",
      "synthetic_n_t",
      "cropland_ha",
      "n_ha",
      "n_source",
      "cropland_source"
    )
  list(n = n_rows, intensity = intensity)
}

# A polity with a Smil back-cast of N before 1961 but no cropland there
# (the USSR and Czechoslovakia, which have no LUH2 country and so no
# back-cast in get_arable_permanent_land()) takes its successors' combined
# back-cast cropland. The back-cast follows get_arable_permanent_land()'s own
# rule, applied to the successors together: their combined LUH2 cropland
# (c3ann + c4ann + c3nfx + c3per + c4per) rescaled to the polity's own FAOSTAT
# cropland in 1961, so the series meets FAOSTAT without a step. Successors are
# the polities whose 1961 lineage walks back to the historical polity.
.ryr_successor_cropland <- function(n_rows, land, data) {
  anchor_year <- min(.ryr_smil_share_window())
  proto <- dplyr::slice(land, 0L)
  anchor_polities <- unique(land$polity_code[land$year == anchor_year])
  missing <- n_rows |>
    dplyr::filter(
      .data$year < anchor_year,
      .data$polity_code %in% anchor_polities
    ) |>
    dplyr::anti_join(land, by = c("polity_code", "year"))
  if (nrow(missing) == 0L) {
    return(proto)
  }
  luh2 <- .ryr_once(
    data,
    "luh2_cft",
    .read_luh2_cft(luh2_data = data$luh2) |>
      tibble::as_tibble() |>
      .ensure_polity_key(year_col = "year") |>
      dplyr::filter(!is.na(.data$polity_code)) |>
      dplyr::transmute(
        successor = as.character(.data$polity_code),
        year = as.integer(.data$year),
        .data$luh2_cropland
      )
  )
  successors <- .ryr_successors(
    tibble::tibble(
      polity_code = unique(missing$polity_code),
      year = anchor_year
    ),
    unique(luh2$successor)
  )
  if (nrow(successors) == 0L) {
    return(proto)
  }
  combined <- successors |>
    dplyr::select("historical", "successor") |>
    dplyr::inner_join(luh2, by = "successor", relationship = "many-to-many") |>
    dplyr::summarise(
      luh2_ha = sum(.data$luh2_cropland),
      .by = c("historical", "year")
    )
  at_anchor <- combined |>
    dplyr::filter(.data$year == anchor_year, .data$luh2_ha > 0) |>
    dplyr::select("historical", luh2_anchor = "luh2_ha")
  fao_anchor <- land |>
    dplyr::filter(.data$year == anchor_year) |>
    dplyr::select(historical = "polity_code", fao_anchor = "cropland_ha")
  missing |>
    dplyr::distinct(historical = .data$polity_code, .data$year) |>
    dplyr::inner_join(combined, by = c("historical", "year")) |>
    dplyr::inner_join(at_anchor, by = "historical") |>
    dplyr::inner_join(fao_anchor, by = "historical") |>
    dplyr::transmute(
      polity_code = .data$historical,
      .data$year,
      cropland_ha = .data$fao_anchor * .data$luh2_ha / .data$luh2_anchor,
      cropland_source = "successors_luh2_backcast"
    )
}

# FAOSTAT agricultural use of N per polity (`.synthetic_n_country()`, resolved
# to `polity_code` at Boundary 1, or a native polity-keyed table) from 1961,
# and the Smil back-cast for 1913-1960.
.ryr_synthetic_n <- function(fertilizer) {
  faostat <- if (
    rlang::has_name(fertilizer, "polity_code") &&
      rlang::has_name(fertilizer, "synthetic_n_t")
  ) {
    fertilizer |>
      dplyr::transmute(
        year = as.integer(.data$year),
        polity_code = as.character(.data$polity_code),
        synthetic_n_t = as.numeric(.data$synthetic_n_t)
      ) |>
      dplyr::filter(
        !is.na(.data$polity_code),
        !is.na(.data$synthetic_n_t),
        .data$synthetic_n_t >= 0
      )
  } else {
    .synthetic_n_country(fertilizer) |>
      .ensure_polity_key(year_col = "year") |>
      dplyr::filter(!is.na(.data$polity_code)) |>
      dplyr::summarise(
        synthetic_n_t = sum(.data$synthetic_n_t),
        .by = c("polity_code", "year")
      )
  }
  faostat <- dplyr::mutate(faostat, n_source = "faostat")
  dplyr::bind_rows(faostat, .ryr_smil_backcast(faostat))
}

# Delegates to backcast_synthetic_n_smil() (R/synthetic_n_backcast.R) so the
# pre-1961 Smil (2001) backcast has one package implementation (whep#1827).
# Returns zero rows when `faostat` holds no 1961-1965 anchor rows (e.g. a
# post-1960 single-year fixture).
.ryr_smil_backcast <- function(faostat) {
  window <- .ryr_smil_share_window()
  has_anchor <- any(faostat$year %in% window & faostat$synthetic_n_t > 0)
  if (!has_anchor) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      synthetic_n_t = numeric(),
      n_source = character()
    ))
  }
  years <- seq.int(.ryr_first_synthetic_year(), min(window) - 1L)
  backcast_synthetic_n_smil(
    faostat_synth = faostat,
    years = years,
    anchor_years = window,
    share_divisor = "smil_window"
  ) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      synthetic_n_t = .data$synthetic_n_t,
      n_source = "smil_backcast"
    )
}

# -- Anomaly: LPJmL cell ratio over its crop x polity normaliser --------------

.ryr_anomaly <- function(cells, run_dir, data, diag_cells = NULL) {
  items <- .ryr_mapping()
  lpjml <- data$lpjml %||%
    .lrg_crop_yield(
      years = sort(unique(cells$year)),
      run_dir = run_dir,
      include_others = TRUE
    )
  .ryr_require_cols(
    lpjml,
    c(
      "lon",
      "lat",
      "year",
      "lpjml_crop",
      "yield_rainfed",
      "yield_irrigated",
      "method_regime_yield"
    ),
    "lpjml"
  )
  .ryr_check_supplied(lpjml, "lpjml", "the years of {.arg cells}")
  cell_map <- dplyr::distinct(cells, .data$lon, .data$lat, .data$polity_code)
  window <- .ryr_once(
    data,
    "window_sums",
    .ryr_window_sums(data$lpjml_window %||% .ryr_read_lpjml_window(run_dir))
  )
  cell_normal <- .ryr_once(data, "cell_normal", .ryr_cell_normal(window))
  grid <- .ryr_once(
    data,
    "lpjml_grid",
    .ryr_lpjml_grid(data$lpjml_grid %||% .ryr_read_lpjml_grid(run_dir))
  )
  base_cols <- c("lon", "lat", "polity_code", "item_prod_code", "year")
  base <- vctrs::vec_unique(cells[base_cols])
  g_hit <- vctrs::vec_match(base[c("lon", "lat")], grid[c("lon", "lat")])
  base$in_lpjml <- grid$in_lpjml[g_hit]
  base$lpjml_crop <- items$lpjml_crop[match(
    base$item_prod_code,
    items$item_prod_code
  )]
  c_ratio <- .ryr_cell_ratio(lpjml)
  base <- .nblp_left_join_m2o(
    base,
    c_ratio,
    c("lon", "lat", "year", "lpjml_crop")
  )
  base <- .nblp_left_join_m2o(
    base,
    cell_normal,
    c("lon", "lat", "lpjml_crop")
  )
  out <- base |>
    dplyr::left_join(
      .ryr_lpjml_normal(cell_map, window),
      by = c("polity_code", "lpjml_crop"),
      relationship = "many-to-one"
    ) |>
    .ryr_split_anomaly()
  out <- out[,
    c(
      "lon",
      "lat",
      "polity_code",
      "item_prod_code",
      "year",
      "ratio_spatial",
      "ratio_temporal",
      "method_ratio_spatial",
      "method_ratio_temporal"
    ),
    drop = FALSE
  ]
  if (!is.null(diag_cells)) {
    attr(out, "lpjml_stand_alignment") <- .diagnose_lpjml_stands(
      diag_cells,
      lpjml,
      lpjml_grid = grid
    )
  }
  out
}

# The cells the LPJmL run's output covers at all (any band). A WHEP cell
# outside them (coastal and island cells of the run's land mask) has no LPJmL
# ratio for any crop; it keeps an anomaly of 1, stamped `no_lpjml_cell`, apart
# from the cells that are on the grid but lack a stand.
# The cells the LPJmL run covers. Without a run, the cells the pinned layer
# holds at the anchor year stand in: a cell with no crop stand at all is then
# stamped as having no LPJmL cell, with the same anomaly of 1.
.ryr_read_lpjml_grid <- function(run_dir) {
  run_dir <- .lrg_run_dir_or_pin(run_dir)
  if (is.null(run_dir)) {
    return(
      .lrg_read_pin(.ryr_anchor_year(), include_others = TRUE) |>
        dplyr::distinct(.data$lon, .data$lat)
    )
  }
  read_lpjml_npp(
    "harvestc",
    years = .ryr_anchor_year(),
    run_dir = run_dir
  ) |>
    dplyr::distinct(.data$lon, .data$lat)
}

.ryr_lpjml_grid <- function(grid) {
  .ryr_require_cols(grid, c("lon", "lat"), "lpjml_grid")
  .ryr_check_supplied(grid, "lpjml_grid", "the run's grid")
  grid |>
    .ryr_round_cells() |>
    dplyr::distinct(.data$lon, .data$lat) |>
    dplyr::mutate(in_lpjml = TRUE)
}

# The cell-year LPJmL ratio, NA where either regime has no stand or the
# rainfed stand no harvest.
.ryr_cell_ratio <- function(lpjml) {
  yi <- as.double(lpjml$yield_irrigated)
  yr <- as.double(lpjml$yield_rainfed)
  r <- yi / yr
  def <- is.finite(yi) & is.finite(yr) & yi >= 0 & yr > 0 & is.finite(r)
  tibble::new_tibble(
    list(
      lon = round(as.numeric(lpjml$lon), 2),
      lat = round(as.numeric(lpjml$lat), 2),
      year = as.integer(lpjml$year),
      lpjml_crop = lpjml$lpjml_crop,
      cell_ratio = data.table::fifelse(def, r, NA_real_),
      lpjml_method = lpjml$method_regime_yield
    ),
    nrow = nrow(lpjml)
  )
}

# The anomaly split in two. spatial = the cell's 1994-2023 ratio over the
# country's; temporal = the cell-year ratio over the cell's 1994-2023 ratio.
# Their product is the single anomaly (cell-year over country) wherever all
# three ratios exist. Each part falls back to 1, stamped, where its ratios do
# not. A cell with a 1994-2023 ratio always has a country one, because the
# country pools that cell's own positive sums, so the spatial part has one
# fallback only; a missing country ratio beside a cell one is an error.
.ryr_split_anomaly <- function(x) {
  cn <- x$cell_normal
  ln <- x$lpjml_normal
  orphan <- !is.na(cn) & is.na(ln)
  if (any(orphan)) {
    cli::cli_abort(
      "{sum(orphan)} cell-crop-year{?s} ha{?s/ve} a cell normal but no
       country normal.",
      class = "whep_regime_yield_lpjml"
    )
  }
  out <- tibble::as_tibble(x)
  no_cell <- is.na(out$in_lpjml)
  no_cn <- is.na(cn)
  cr <- out$cell_ratio
  no_cr <- is.na(cr)
  m_sp <- data.table::fcase(
    no_cell          ,
    "no_lpjml_cell"  ,
    no_cn            ,
    "no_cell_normal" ,
    default = "lpjml"
  )
  r_sp <- data.table::fifelse(m_sp == "lpjml", cn / ln, 1)
  lm <- out$lpjml_method
  is_rec <- !is.na(lm) & lm == "lpjml_band_harvest_recycled_climate"
  m_tm <- data.table::fcase(
    no_cell                  ,
    "no_lpjml_cell"          ,
    no_cr                    ,
    "no_cell_ratio"          ,
    no_cn                    ,
    "no_cell_normal"         ,
    is_rec                   ,
    "lpjml_recycled_climate" ,
    default = "lpjml"
  )
  r_tm <- data.table::fifelse(
    m_tm == "lpjml" | m_tm == "lpjml_recycled_climate",
    cr / cn,
    1
  )
  out$method_ratio_spatial <- m_sp
  out$ratio_spatial <- r_sp
  out$method_ratio_temporal <- m_tm
  out$ratio_temporal <- r_tm
  out
}

# An empty LPJmL layer would turn every anomaly into the fallback of 1 and
# look like a finished run, so its absence is refused rather than absorbed.
.ryr_check_supplied <- function(x, name, span) {
  if (nrow(x) > 0L) {
    return(invisible(x))
  }
  cli::cli_abort(
    c(
      "{.arg {name}} has no LPJmL rows for {span}.",
      i = "Every anomaly would fall back to 1 without them."
    ),
    class = "whep_regime_yield_lpjml"
  )
}

.ryr_round_cells <- function(x) {
  dplyr::mutate(x, lon = round(.data$lon, 2), lat = round(.data$lat, 2))
}

# The window years, read one at a time (a year of LPJmL bands is millions of
# rows) and kept at the crop grain with the stand fractions.
.ryr_read_lpjml_window <- function(run_dir) {
  purrr::map(.ryr_normal_window(), function(year) {
    .lrg_crop_yield(years = year, run_dir = run_dir, include_others = TRUE)
  }) |>
    dplyr::bind_rows()
}

# The window rows turned into stand areas and yield-weighted sums, the terms
# every 1994-2023 ratio is pooled from: a_* is the stand area (stand fraction
# x the cell's geometric area), s_* = a_* x yield. A stand that is absent (NA
# yield) has no area and adds nothing.
.ryr_window_sums <- function(lpjml_window) {
  .ryr_require_cols(
    lpjml_window,
    c(
      "lon",
      "lat",
      "year",
      "lpjml_crop",
      "yield_rainfed",
      "yield_irrigated",
      "stand_frac_rainfed",
      "stand_frac_irrigated"
    ),
    "lpjml_window"
  )
  keep <- which(lpjml_window$year %in% .ryr_normal_window())
  .ryr_check_supplied(
    lpjml_window[keep, , drop = FALSE],
    "lpjml_window",
    "1994-2023"
  )
  lon <- round(as.numeric(lpjml_window$lon[keep]), 2)
  lat <- round(as.numeric(lpjml_window$lat[keep]), 2)
  crop <- lpjml_window$lpjml_crop[keep]
  yi <- as.double(lpjml_window$yield_irrigated[keep])
  yr <- as.double(lpjml_window$yield_rainfed[keep])
  sfi <- as.double(lpjml_window$stand_frac_irrigated[keep])
  sfr <- as.double(lpjml_window$stand_frac_rainfed[keep])
  cell_ha <- .cell_area_ha_lat(lat)
  ok_i <- is.finite(yi) & is.finite(sfi) & sfi > 0
  ok_r <- is.finite(yr) & is.finite(sfr) & sfr > 0
  a_i <- data.table::fifelse(ok_i, sfi * cell_ha, 0)
  a_r <- data.table::fifelse(ok_r, sfr * cell_ha, 0)
  s_i <- data.table::fifelse(ok_i, a_i * yi, 0)
  s_r <- data.table::fifelse(ok_r, a_r * yr, 0)
  raw <- tibble::new_tibble(
    list(
      lon = lon,
      lat = lat,
      lpjml_crop = crop,
      a_i = a_i,
      a_r = a_r,
      s_i = s_i,
      s_r = s_r
    ),
    nrow = length(keep)
  )
  grp <- .nb_group_index(raw, c("lon", "lat", "lpjml_crop"))
  sums <- .nb_sum_cols_gid(
    raw,
    c("a_i", "a_r", "s_i", "s_r"),
    grp$gid,
    grp$n,
    na_rm = FALSE
  )
  tibble::new_tibble(c(as.list(grp$keys), sums), nrow = grp$n)
}

# The pooled irrigated:rainfed ratio of summed window terms, per `by`; groups
# where either regime has no area or no harvest are dropped (undefined).
.ryr_pooled_ratio <- function(sums, by, name) {
  if (nrow(sums) == 0L) {
    out <- tibble::as_tibble(sums[0L, by, drop = FALSE])
    out[[name]] <- double()
    return(out)
  }
  grp <- .nb_group_index(sums, by)
  agg <- .nb_sum_cols_gid(
    sums,
    c("a_i", "a_r", "s_i", "s_r"),
    grp$gid,
    grp$n,
    na_rm = FALSE
  )
  ai <- agg[["a_i"]]
  ar <- agg[["a_r"]]
  si <- agg[["s_i"]]
  sr <- agg[["s_r"]]
  ok <- which(ai > 0 & ar > 0 & si > 0 & sr > 0)
  out_cols <- lapply(by, \(col) grp$keys[[col]][ok]) |> rlang::set_names(by)
  out_cols[[name]] <- (si[ok] / ai[ok]) / (sr[ok] / ar[ok])
  tibble::new_tibble(out_cols, nrow = length(ok))
}

# Each cell's own 1994-2023 ratio, pooled the same way as the country's.
.ryr_cell_normal <- function(window) {
  .ryr_pooled_ratio(window, c("lon", "lat", "lpjml_crop"), "cell_normal")
}

# LPJmL's irrigated:rainfed ratio per crop and polity over the window: each
# regime's yield is the sum of yield x stand area over the sum of
# stand area, pooled over the polity's cells and the window years, the
# LPJmL counterpart of the SPAM anchor. A cell of several polities counts
# in each.
.ryr_lpjml_normal <- function(cell_map, window) {
  window |>
    dplyr::inner_join(
      cell_map,
      by = c("lon", "lat"),
      relationship = "many-to-many"
    ) |>
    .ryr_pooled_ratio(c("polity_code", "lpjml_crop"), "lpjml_normal")
}

# -- Combination --------------------------------------------------------------

# The anomalies scale only the excess gap over 1. The long-term excess
# `(ratio_level - 1) x ratio_spatial` is capped at 9, i.e. the long-term R at
# 10; the temporal part scales the capped excess and is not
# capped, so only a bad year takes R past 10. Every factor is non-negative, so
# R >= 1 and R = 1 wherever the level is 1, whatever the anomaly.
.ryr_combine <- function(x) {
  cap <- .ryr_level_cap() - 1
  r_spam <- x$ratio_spam
  r_anchor <- pmax(1, r_spam)
  r_level <- 1 + (r_anchor - 1) * x$n_scale
  r_sp <- x$ratio_spatial
  r_tm <- x$ratio_temporal
  excess_raw <- (r_level - 1) * r_sp
  r_lt <- 1 + pmin(excess_raw, cap)
  r_anom <- r_sp * r_tm
  r_unb <- 1 + (r_lt - 1) * r_tm
  f_floor <- !is.na(r_spam) & r_spam < 1
  f_cap <- !is.na(excess_raw) & excess_raw > cap
  stamps <- c("none", "anchor_floor", "level_cap", "anchor_floor;level_cap")
  m_ry <- stamps[
    1L +
      data.table::fifelse(f_floor, 1L, 0L) +
      data.table::fifelse(f_cap, 2L, 0L)
  ]
  tibble::new_tibble(
    list(
      lon = x$lon,
      lat = x$lat,
      polity_code = x$polity_code,
      item_prod_code = x$item_prod_code,
      year = x$year,
      ratio_spam = r_spam,
      ratio_anchor = r_anchor,
      ratio_level = r_level,
      ratio_spatial = r_sp,
      ratio_long_term = r_lt,
      ratio_temporal = r_tm,
      ratio_anomaly = r_anom,
      ratio_unbounded = r_unb,
      spam_crop_used = x$spam_crop_used,
      method_ratio_anchor = x$method_ratio_anchor,
      method_ratio_trend = x$method_ratio_trend,
      method_ratio_n_2010 = x$method_ratio_n_2010,
      method_ratio_cropland = x$method_ratio_cropland,
      method_dominance = x$method_dominance,
      method_ratio_spatial = x$method_ratio_spatial,
      method_ratio_temporal = x$method_ratio_temporal,
      method_regime_yield = m_ry
    ),
    nrow = nrow(x)
  )
}

.ryr_empty_output <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    item_prod_code = integer(),
    year = integer(),
    ratio_spam = double(),
    n_scale = double(),
    ratio_spatial = double(),
    ratio_temporal = double(),
    spam_crop_used = character(),
    method_ratio_anchor = character(),
    method_ratio_trend = character(),
    method_ratio_n_2010 = character(),
    method_ratio_cropland = character(),
    method_dominance = character(),
    method_ratio_spatial = character(),
    method_ratio_temporal = character()
  ) |>
    .ryr_combine() |>
    .ryr_finalize_polity_cols()
}

# -- Split and bound ----------------------------------------------------------

# Strip the ~1.5 GB `.cb_extracts` attribute (issue #1832) and keep only the
# 1961-2023 tonnes/ha rows and columns needed for national yield bounds,
# without mutating a caller-supplied table.
.ryr_trim_production <- function(production) {
  .ryr_require_cols(
    production,
    c("year", "item_prod_code", "unit", "value"),
    "production"
  )
  attr(production, ".cb_extracts") <- NULL
  keep_cols <- intersect(
    c(
      "year",
      "item_prod_code",
      "unit",
      "value",
      "polity_code",
      "reporting_polity_code",
      "area_code"
    ),
    names(production)
  )
  keep_rows <- production$year %in%
    .ryr_bound_years() &
    production$unit %in% c("tonnes", "ha")
  tibble::new_tibble(
    rlang::set_names(
      lapply(keep_cols, \(col) production[[col]][keep_rows]),
      keep_cols
    ),
    nrow = sum(keep_rows)
  ) |>
    whep_carry_access(production)
}

# Each item's national yields (production over harvested area) over
# 1961-2023, one row per polity, item and year, with the polity's WHEP region
# from `whep::polity_regions`. A duplicated national value would weigh twice,
# so it is refused.
.ryr_national_yields <- function(production) {
  production <- .ryr_trim_production(production) |>
    .ryr_ensure_polity("production", year_col = "year")
  pol <- as.character(production$polity_code)
  item <- as.integer(production$item_prod_code)
  yr <- as.integer(production$year)
  unit <- production$unit
  val <- as.double(production$value)
  long_key <- tibble::new_tibble(
    list(polity_code = pol, item_prod_code = item, year = yr, unit = unit),
    nrow = nrow(production)
  )
  if (nrow(long_key) > 1L && vctrs::vec_duplicate_any(long_key)) {
    cli::cli_abort(
      "{.arg production} has more than one value for an area, item, year and
       unit.",
      class = "whep_regime_yield_production"
    )
  }
  t_idx <- which(unit == "tonnes" & !is.na(val) & val > 0)
  h_idx <- which(unit == "ha" & !is.na(val) & val > 0)
  if (length(t_idx) == 0L || length(h_idx) == 0L) {
    return(
      tibble::tibble(
        polity_code = character(),
        item_prod_code = integer(),
        yield = double(),
        region = character()
      )
    )
  }
  t_keys <- tibble::new_tibble(
    list(
      polity_code = pol[t_idx],
      item_prod_code = item[t_idx],
      year = yr[t_idx]
    ),
    nrow = length(t_idx)
  )
  h_keys <- tibble::new_tibble(
    list(
      polity_code = pol[h_idx],
      item_prod_code = item[h_idx],
      year = yr[h_idx]
    ),
    nrow = length(h_idx)
  )
  m <- vctrs::vec_match(t_keys, h_keys)
  ok <- which(!is.na(m))
  if (length(ok) == 0L) {
    return(
      tibble::tibble(
        polity_code = character(),
        item_prod_code = integer(),
        yield = double(),
        region = character()
      )
    )
  }
  ti <- t_idx[ok]
  hi <- h_idx[m[ok]]
  tibble::new_tibble(
    list(
      polity_code = pol[ti],
      item_prod_code = item[ti],
      yield = val[ti] / val[hi]
    ),
    nrow = length(ok)
  ) |>
    add_polity_region(cols = "region", polity_col = "polity_code")
}

# The 99th and 1st percentiles of a pool of yields, per `by`.
.ryr_pool_bounds <- function(yields, by) {
  if (nrow(yields) == 0L) {
    out <- tibble::as_tibble(yields[0L, by, drop = FALSE])
    out$yield_max <- double()
    out$yield_min <- double()
    return(out)
  }
  grp <- .nb_group_index(yields, by)
  probs <- c(.ryr_bound_prob(), .ryr_floor_prob())
  sp <- split(as.double(yields$yield), grp$gid)
  qs <- vapply(
    sp,
    stats::quantile,
    numeric(2L),
    probs = probs,
    names = FALSE
  )
  out <- grp$keys
  out$yield_max <- unname(qs[1L, ])
  out$yield_min <- unname(qs[2L, ])
  out
}

# The items that stand in for an item without FAOSTAT yields of its own: the
# items that directly carry one of its SPAM crops in
# [regime_yield_crop_mapping] (`spam_basis` `"direct"` or
# `"direct_aggregate"`, a single SPAM crop). An item's crops are the codes of
# its `spam_crop`, split on `+` and `|`.
.ryr_bound_donors <- function(items) {
  mapping <- .ryr_mapping()
  matched <- dplyr::filter(mapping, .data$item_prod_code %in% items)
  if (nrow(matched) == 0L) {
    return(tibble::tibble(
      item_prod_code = integer(),
      donor = integer()
    ))
  }
  carriers <- mapping |>
    dplyr::filter(
      .data$spam_basis %in% c("direct", "direct_aggregate"),
      !stringr::str_detect(.data$spam_crop, "[+|]")
    ) |>
    dplyr::select(donor = "item_prod_code", member = "spam_crop")
  matched |>
    dplyr::mutate(member = stringr::str_split(.data$spam_crop, "[+|]")) |>
    tidyr::unnest_longer("member", ptype = character()) |>
    dplyr::inner_join(carriers, by = "member", relationship = "many-to-many") |>
    dplyr::filter(.data$donor != .data$item_prod_code) |>
    dplyr::distinct(.data$item_prod_code, .data$donor)
}

# The yield bounds of each item, in the order they are tried: its own yields,
# then the pooled yields of the items directly carrying its SPAM crop. Under
# `bound = "region"` each is tried in the cell's region first and then in the
# world, so every item with any stand-in gets both bounds; the stamp says
# which pool answered.
.ryr_yield_bounds <- function(production, bound, items) {
  yields <- .ryr_national_yields(production)
  donors <- .ryr_bound_donors(items)
  donor_yields <- donors |>
    dplyr::inner_join(
      dplyr::rename(yields, donor = "item_prod_code"),
      by = "donor",
      relationship = "many-to-many"
    ) |>
    dplyr::select(-"donor")
  scopes <- if (identical(bound, "region")) c("region", "global") else "global"
  purrr::map(scopes, \(scope) {
    .ryr_scope_bounds(yields, donor_yields, scope, bound)
  }) |>
    rlang::set_names(scopes)
}

# One pool's bounds: per item (and region, for the regional pool), from the
# item's own yields, else from its stand-ins'. Under `bound = "region"` the
# world's pool is the second resort and is stamped `_global`.
.ryr_scope_bounds <- function(yields, donor_yields, scope, bound) {
  by <- if (scope == "region") {
    c("item_prod_code", "region")
  } else {
    "item_prod_code"
  }
  suffix <- if (identical(bound, "region") && scope == "global") {
    "_global"
  } else {
    ""
  }
  if (scope == "region") {
    yields <- dplyr::filter(yields, !is.na(.data$region))
    donor_yields <- dplyr::filter(donor_yields, !is.na(.data$region))
  }
  own <- .ryr_pool_bounds(yields, by)
  via <- .ryr_pool_bounds(donor_yields, by) |>
    dplyr::anti_join(own, by = by)
  dplyr::bind_rows(
    dplyr::mutate(own, method_bound_source = paste0("own_yields", suffix)),
    dplyr::mutate(
      via,
      method_bound_source = paste0("bound_via_spam_crop", suffix)
    )
  )
}

# Legacy compatibility helper kept for test_polities.R; internal code reads
# `whep::polity_regions` directly via `add_polity_region()`.
.ryr_region_map <- function() {
  .area_region_attributes("region")
}

# Resolve each row of `cells` to its `polity_code` vector at Boundary 1 without
# adding or removing columns on `cells`. Handles native `polity_code`,
# `reporting_polity_code`, and legacy integer keys with or without `year`.
.ryr_cells_polity_vec <- function(cells) {
  if (nrow(cells) == 0L) {
    return(character())
  }
  if (.has_populated_polity_key(cells, "polity_code")) {
    return(as.character(cells$polity_code))
  }
  if (.has_populated_polity_key(cells, "reporting_polity_code")) {
    return(as.character(cells$reporting_polity_code))
  }
  .ensure_polity_key(cells, year_col = "year")$polity_code
}

# Join the bounds onto the cells: the regional pool first where `bound =
# "region"`, the global pool for what it leaves.
.ryr_attach_bounds <- function(cells, bounds, bound) {
  out <- tibble::new_tibble(
    .subset(cells, seq_along(cells)),
    nrow = nrow(cells)
  )
  n <- nrow(out)
  items <- as.integer(out$item_prod_code)
  gb <- bounds$global
  g_hit <- match(items, gb$item_prod_code)
  y_max <- gb$yield_max[g_hit]
  y_min <- gb$yield_min[g_hit]
  b_src <- gb$method_bound_source[g_hit]
  if (identical(bound, "region")) {
    pr <- whep::polity_regions
    pol_vec <- .ryr_cells_polity_vec(out)
    reg_vec <- pr$region[match(
      pol_vec,
      pr$polity_code,
      incomparables = NA_character_
    )]
    rb <- bounds$region
    if (nrow(rb) > 0L && n > 0L) {
      r_hit <- vctrs::vec_match(
        tibble::new_tibble(list(item = items, reg = reg_vec), nrow = n),
        tibble::new_tibble(
          list(item = rb$item_prod_code, reg = rb$region),
          nrow = nrow(rb)
        )
      )
      r_max <- rb$yield_max[r_hit]
      has_r <- !is.na(r_max)
      if (any(has_r)) {
        y_max[has_r] <- r_max[has_r]
        y_min[has_r] <- rb$yield_min[r_hit[has_r]]
        b_src[has_r] <- rb$method_bound_source[r_hit[has_r]]
      }
    }
  }
  na_src <- is.na(b_src)
  if (any(na_src)) {
    b_src[na_src] <- "none"
  }
  out$yield_max <- y_max
  out$yield_min <- y_min
  out$method_bound_source <- b_src
  out$method_yield_bound <- rep(bound, n)
  out
}

# The conservation split, with the two plausibility bounds lowering R where
# they bind: first the irrigated-yield ceiling, then the rainfed-yield
# floor. Both only ever lower R, and lowering R raises Y_r and lowers
# Y_i, so the floor cannot break the ceiling. A cell-crop with area in one
# regime only is a trivial split: all its production is on that regime and
# no ratio applies, so `ratio` is set to 1 and the bounds do not apply.
.ryr_split <- function(cells) {
  out <- tibble::new_tibble(
    .subset(cells, seq_along(cells)),
    nrow = nrow(cells)
  )
  p <- as.double(out$production_t)
  ar <- as.double(out$rainfed_ha)
  ai <- as.double(out$irrigated_ha)
  r_unb <- as.double(out$ratio_unbounded)
  y_max <- as.double(out$yield_max)
  y_min <- as.double(out$yield_min)
  m_split <- data.table::fcase(
    ar + ai <= 0             ,
    "no_area"                ,
    ai <= 0                  ,
    "trivial_rainfed_only"   ,
    ar <= 0                  ,
    "trivial_irrigated_only" ,
    is.na(r_unb)             ,
    "no_ratio"               ,
    default = "yield_ratio"
  )
  is_yr <- m_split == "yield_ratio"
  is_triv <- m_split == "trivial_rainfed_only" |
    m_split == "trivial_irrigated_only"
  ratio <- data.table::fifelse(
    is_yr,
    r_unb,
    data.table::fifelse(is_triv, 1, NA_real_)
  )
  # Ceiling
  denom_pre <- ar + ratio * ai
  num_i <- ratio * p
  yi_pre <- num_i / denom_pre
  ovf_pre <- is_yr & (!is.finite(num_i) | !is.finite(denom_pre))
  if (any(ovf_pre)) {
    yi_pre[ovf_pre] <- p[ovf_pre] /
      (ar[ovf_pre] / ratio[ovf_pre] + ai[ovf_pre])
  }
  denom_star <- p - y_max * ai
  clip <- is_yr & !is.na(y_max) & yi_pre > y_max & denom_star > 0
  r_star <- y_max * ar / denom_star
  clip_t <- !is.na(clip) & clip
  if (any(clip_t)) {
    ratio[clip_t] <- pmin(ratio[clip_t], pmax(1, r_star[clip_t]))
  }
  m_bound <- .ryr_bound_stamp(
    m_split,
    y_max,
    clip_t,
    r_star < 1,
    c("clipped", "clipped_at_one")
  )
  # Floor
  denom_fl <- ar + ratio * ai
  yr_pre <- p / denom_fl
  ovf_fl <- is_yr & !is.finite(denom_fl)
  if (any(ovf_fl)) {
    yr_pre[ovf_fl] <- (p[ovf_fl] / ratio[ovf_fl]) /
      (ar[ovf_fl] / ratio[ovf_fl] + ai[ovf_fl])
  }
  low <- is_yr & !is.na(y_min) & yr_pre < y_min
  r_floor <- (p - y_min * ar) / (y_min * ai)
  low_t <- !is.na(low) & low
  if (any(low_t)) {
    ratio[low_t] <- pmin(ratio[low_t], pmax(1, r_floor[low_t]))
  }
  m_floor <- .ryr_bound_stamp(
    m_split,
    y_min,
    low_t,
    r_floor < 1,
    c("rainfed_floor", "rainfed_floor_at_one")
  )
  denom_out <- ar + ratio * ai
  y_rf <- p / denom_out
  y_ir <- ratio * y_rf
  ovf_out <- is_yr & !is.finite(denom_out)
  if (any(ovf_out)) {
    scaled_d <- ar[ovf_out] / ratio[ovf_out] + ai[ovf_out]
    y_rf[ovf_out] <- (p[ovf_out] / ratio[ovf_out]) / scaled_d
    y_ir[ovf_out] <- p[ovf_out] / scaled_d
  }
  out$ratio <- ratio
  out$yield_rainfed <- y_rf
  out$yield_irrigated <- y_ir
  out$method_regime_split <- m_split
  out$method_regime_bound <- m_bound
  out$method_rainfed_floor <- m_floor
  drop_ryr <- startsWith(names(out), ".ryr_")
  if (any(drop_ryr)) {
    out <- out[, !drop_ryr, drop = FALSE]
  }
  tail_cols <- c(
    "ratio",
    "yield_rainfed",
    "yield_irrigated",
    "yield_max",
    "yield_min",
    "method_regime_split",
    "method_regime_bound",
    "method_rainfed_floor",
    "method_bound_source",
    "method_yield_bound"
  )
  out[, c(setdiff(names(out), tail_cols), tail_cols), drop = FALSE]
}

# The stamp of one bound: `names[1]` where it bound, `names[2]` where it was
# lowered to 1 and still does not hold; trivial and ratio-less rows say so.
.ryr_bound_stamp <- function(split, limit, fired, below_one, names) {
  is_triv <- split == "trivial_rainfed_only" | split == "trivial_irrigated_only"
  data.table::fcase(
    is_triv                  ,
    "not_applicable_trivial" ,
    split != "yield_ratio"   ,
    "not_applicable"         ,
    is.na(limit)             ,
    "no_bound"               ,
    !fired                   ,
    "not_binding"            ,
    below_one                ,
    names[[2L]]              ,
    default = names[[1L]]
  )
}

# -- The item-grain split both balance chains apply ---------------------------

# The regime split of a cell-crop-year, shared by the nitrogen chain
# (`.nb_regime_items()`) and the carbon chain (`.ci_regime_items()`), so the
# two weight the same cell-crop-year by the same ratio: the bounded `ratio`
# split_regime_yield() returns after the irrigated-yield ceiling and the
# rainfed-yield floor, never `ratio_unbounded`.
#
# `cells` carries the item key (`lon`, `lat`, `polity_code` or legacy
# `area_code`, `item_prod_code`, `year`, typed as build_regime_yield_ratio()
# types it), `production_t`, `rainfed_ha` and `irrigated_ha`. `ratio` is a
# build_regime_yield_ratio() table, built on `cells` when NULL: its country
# normaliser pools the cells of `cells`, so two callers read the same ratio
# when they pass the same table, or build it on the same cells. `production`
# is the get_primary_production() table the yield bounds are pooled from, read
# when NULL. `data` is the `data` of build_regime_yield_ratio() when the ratio
# is built here: a caller that splits one year at a time passes the same
# `data$cache` with every year, so the inputs that do not depend on the cells
# are read once. The bounded ratio depends on a cell-crop's production and
# areas only through its mean yield and irrigated share.
.ryr_item_split <- function(
  cells,
  ratio = NULL,
  production = NULL,
  data = NULL,
  uncovered_ratio = c("area_split", "abort")
) {
  uncovered_ratio <- rlang::arg_match(uncovered_ratio)
  if (!is.null(production)) {
    production <- .ryr_trim_production(production)
  }
  ratio <- ratio %||% build_regime_yield_ratio(cells = cells, data = data)
  key <- c("lon", "lat", ".ryr_polity", "item_prod_code", "year")
  cells_pol <- dplyr::mutate(
    cells,
    .ryr_polity = .ensure_polity_key(cells, year_col = "year")$polity_code
  )
  ratio_pol <- dplyr::mutate(
    ratio,
    .ryr_polity = .ensure_polity_key(ratio, year_col = "year")$polity_code
  ) |>
    dplyr::select(dplyr::all_of(c(key, "ratio_unbounded")))
  out <- cells_pol |>
    dplyr::left_join(
      ratio_pol,
      by = key,
      relationship = "many-to-one"
    ) |>
    dplyr::select(-".ryr_polity") |>
    split_regime_yield(production = production)
  if (identical(uncovered_ratio, "abort")) {
    .ryr_check_uncovered_ratio(out)
  }
  out <- whep_carry_access(out, cells, ratio, production, data)
  attr(out, "lpjml_stand_alignment") <- attr(ratio, "lpjml_stand_alignment")
  out
}

# Abort loudly when `uncovered_ratio = "abort"` and any dual-regime crop row
# lacks a matching finite ratio (`method_regime_split == "no_ratio"`), naming
# the exact uncovered polity, crop, year, and cell keys (whep#1537).
.ryr_check_uncovered_ratio <- function(split) {
  uncovered <- split[split$method_regime_split == "no_ratio", , drop = FALSE]
  if (nrow(uncovered) == 0L) {
    return(invisible(split))
  }
  key_cols <- intersect(
    c("polity_code", "item_cbs_code", "item_prod_code", "year", "lon", "lat"),
    names(uncovered)
  )
  shown <- uncovered |>
    dplyr::distinct(dplyr::across(dplyr::all_of(key_cols))) |>
    utils::head(5L)
  examples <- purrr::pmap_chr(shown, \(...) paste(c(...), collapse = "/"))
  cli::cli_abort(
    c(
      "{nrow(uncovered)} dual-regime cell-crop-year{?s} ha{?s/ve} no regime
       yield ratio ({.code uncovered_ratio = \"abort\"}).",
      i = "Uncovered keys ({paste(key_cols, collapse = \"/\")}), first
           {length(examples)}: {.val {examples}}.",
      i = "Supply a complete {.code regime_ratio} table or set
           {.code uncovered_ratio = \"area_split\"} to keep equal
           per-hectare densities on uncovered rows."
    ),
    class = "whep_regime_ratio_uncovered"
  )
}

# -- LPJmL stand-forcing alignment diagnostic (#1523) -------------------------

# Keep optional rainfed_ha / irrigated_ha alongside the validated key for the
# stand-alignment diagnostic without ever changing build_regime_yield_ratio()'s
# return columns or aborting on unrelated extra columns.
.ryr_diag_cells <- function(cells, keys) {
  if (!all(c("rainfed_ha", "irrigated_ha") %in% names(cells))) {
    return(keys)
  }
  rf <- cells$rainfed_ha
  ir <- cells$irrigated_ha
  valid <- is.numeric(rf) &&
    is.numeric(ir) &&
    all(is.finite(rf) & rf >= 0) &&
    all(is.finite(ir) & ir >= 0)
  if (!valid) {
    return(keys)
  }
  keyed <- .ryr_ensure_polity(cells, "cells", year_col = "year")
  by <- c("lon", "lat", "polity_code", "item_prod_code", "year")
  out <- tibble::new_tibble(
    list(
      lon = round(as.numeric(keyed$lon), 2),
      lat = round(as.numeric(keyed$lat), 2),
      polity_code = as.character(keyed$polity_code),
      item_prod_code = as.integer(keyed$item_prod_code),
      year = as.integer(keyed$year),
      rainfed_ha = as.numeric(rf),
      irrigated_ha = as.numeric(ir)
    ),
    nrow = nrow(keyed)
  )
  if (nrow(out) <= 1L || !vctrs::vec_duplicate_any(out[by])) {
    return(out)
  }
  grp <- .nb_group_index(out, by)
  sums <- .nb_sum_cols_gid(
    out,
    c("rainfed_ha", "irrigated_ha"),
    grp$gid,
    grp$n,
    na_rm = FALSE
  )
  tibble::new_tibble(c(as.list(grp$keys), sums), nrow = grp$n)
}

# Offline diagnostic auditing alignment between WHEP gridded crop cells and
# LPJmL crop stands (#1523). Counts matched and missing irrigated and rainfed
# LPJmL stands by year, cause, and LPJmL CFT, and computes exact missing
# hectares and shares when `rainfed_ha` and `irrigated_ha` are present on
# `cells`. Never modifies any regime ratio or balance quantity.
.diagnose_lpjml_stands <- function(cells, lpjml, lpjml_grid = NULL) {
  checked <- .ryr_align_check_cells(cells)
  stands <- .ryr_align_check_lpjml(lpjml)
  grid <- .ryr_align_check_grid(lpjml_grid, stands)
  if (nrow(checked$data) == 0L) {
    return(.ryr_align_empty())
  }
  years <- sort(unique(checked$data$year))
  classified <- .ryr_align_classify(checked$data, stands, grid)
  list(
    summary = .ryr_align_summarize(classified, years, checked$has_area),
    by_cause = .ryr_align_by_cause(classified, checked$has_area),
    by_cft = .ryr_align_by_cft(classified, checked$has_area)
  )
}

.ryr_align_check_cells <- function(cells) {
  required <- c("lon", "lat", "item_prod_code", "year")
  missing <- setdiff(required, names(cells))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg cells} is missing required column{?s} {.field {missing}}.",
      class = "whep_lpjml_stand_alignment"
    )
  }
  area_cols <- c("rainfed_ha", "irrigated_ha")
  present_area <- intersect(area_cols, names(cells))
  if (length(present_area) == 1L) {
    absent <- setdiff(area_cols, present_area)
    cli::cli_abort(
      "{.arg cells} carries {.field {present_area}} without {.field {absent}}.",
      class = "whep_lpjml_stand_alignment"
    )
  }
  has_area <- length(present_area) == 2L
  out <- tibble::tibble(
    lon = round(as.numeric(cells$lon), 2),
    lat = round(as.numeric(cells$lat), 2),
    item_prod_code = as.integer(cells$item_prod_code),
    year = as.integer(cells$year)
  )
  if (anyNA(out)) {
    cli::cli_abort(
      "{.arg cells} has missing values in {.field {required}}.",
      class = "whep_lpjml_stand_alignment"
    )
  }
  if (has_area) {
    rf <- as.numeric(cells$rainfed_ha)
    ir <- as.numeric(cells$irrigated_ha)
    if (any(!is.finite(rf) | rf < 0) || any(!is.finite(ir) | ir < 0)) {
      cli::cli_abort(
        "{.field rainfed_ha} and {.field irrigated_ha} must be finite and
         non-negative.",
        class = "whep_lpjml_stand_alignment"
      )
    }
    out$rainfed_ha <- rf
    out$irrigated_ha <- ir
  }
  list(data = out, has_area = has_area)
}

.ryr_align_check_lpjml <- function(lpjml) {
  required <- c("lon", "lat", "year", "lpjml_crop")
  missing <- setdiff(required, names(lpjml))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg lpjml} is missing required column{?s} {.field {missing}}.",
      class = "whep_lpjml_stand_alignment"
    )
  }
  has_sf <- all(
    c("stand_frac_irrigated", "stand_frac_rainfed") %in% names(lpjml)
  )
  has_yld <- all(c("yield_irrigated", "yield_rainfed") %in% names(lpjml))
  if (!has_sf && !has_yld) {
    cli::cli_abort(
      "{.arg lpjml} must carry either {.field stand_frac_irrigated} and
       {.field stand_frac_rainfed} or {.field yield_irrigated} and
       {.field yield_rainfed}.",
      class = "whep_lpjml_stand_alignment"
    )
  }
  has_irr <- if (has_sf) {
    is.finite(lpjml$stand_frac_irrigated) & lpjml$stand_frac_irrigated > 0
  } else {
    !is.na(lpjml$yield_irrigated)
  }
  has_rf <- if (has_sf) {
    is.finite(lpjml$stand_frac_rainfed) & lpjml$stand_frac_rainfed > 0
  } else {
    !is.na(lpjml$yield_rainfed)
  }
  keep <- which(has_irr | has_rf)
  if (length(keep) == 0L) {
    return(tibble::tibble(
      lon = double(),
      lat = double(),
      year = integer(),
      lpjml_crop = character(),
      has_irr = logical(),
      has_rf = logical()
    ))
  }
  crop_raw <- as.character(lpjml$lpjml_crop[keep])
  u_crop <- unique(crop_raw)
  crop_clean <- gsub("_", " ", u_crop, fixed = TRUE)[match(crop_raw, u_crop)]
  by <- c("lon", "lat", "year", "lpjml_crop")
  sub <- tibble::new_tibble(
    list(
      lon = round(as.numeric(lpjml$lon[keep]), 2),
      lat = round(as.numeric(lpjml$lat[keep]), 2),
      year = as.integer(lpjml$year[keep]),
      lpjml_crop = crop_clean,
      has_irr = as.logical(has_irr[keep]),
      has_rf = as.logical(has_rf[keep])
    ),
    nrow = length(keep)
  )
  if (nrow(sub) <= 1L || !vctrs::vec_duplicate_any(sub[by])) {
    return(sub)
  }
  grp <- .nb_group_index(sub, by)
  dt <- data.table::setDT(list(
    .nblp_gid = grp$gid,
    has_irr = as.integer(sub$has_irr),
    has_rf = as.integer(sub$has_rf)
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = ".nblp_gid",
    .SDcols = c("has_irr", "has_rf")
  ]
  ord <- match(seq_len(grp$n), agg[[".nblp_gid"]])
  tibble::new_tibble(
    c(
      as.list(grp$keys),
      list(
        has_irr = agg[["has_irr"]][ord] > 0L,
        has_rf = agg[["has_rf"]][ord] > 0L
      )
    ),
    nrow = grp$n
  )
}

.ryr_align_check_grid <- function(lpjml_grid, stands) {
  if (is.null(lpjml_grid)) {
    u <- vctrs::vec_unique(stands[c("lon", "lat")])
    u$in_lpjml <- rep(TRUE, nrow(u))
    return(u)
  }
  missing <- setdiff(c("lon", "lat"), names(lpjml_grid))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg lpjml_grid} is missing required column{?s} {.field {missing}}.",
      class = "whep_lpjml_stand_alignment"
    )
  }
  u <- vctrs::vec_unique(tibble::new_tibble(
    list(
      lon = round(as.numeric(lpjml_grid$lon), 2),
      lat = round(as.numeric(lpjml_grid$lat), 2)
    ),
    nrow = nrow(lpjml_grid)
  ))
  u$in_lpjml <- rep(TRUE, nrow(u))
  u
}

.ryr_align_classify <- function(cells, stands, grid) {
  items <- .ryr_mapping()
  crop_cells <- vctrs::vec_unique(stands[c("lon", "lat", "year")])
  out <- tibble::as_tibble(cells)
  out$lpjml_crop <- items$lpjml_crop[match(
    out$item_prod_code,
    items$item_prod_code
  )]
  out$in_lpjml <- !is.na(vctrs::vec_match(
    out[c("lon", "lat")],
    grid[c("lon", "lat")]
  ))
  out$cell_has_crops <- !is.na(vctrs::vec_match(
    out[c("lon", "lat", "year")],
    crop_cells
  ))
  s_hit <- if (nrow(out) > 0L && nrow(stands) > 0L) {
    vctrs::vec_match(
      out[c("lon", "lat", "year", "lpjml_crop")],
      stands[c("lon", "lat", "year", "lpjml_crop")]
    )
  } else {
    rep(NA_integer_, nrow(out))
  }
  hi <- stands$has_irr[s_hit]
  hr <- stands$has_rf[s_hit]
  out$has_irr <- !is.na(hi) & hi
  out$has_rf <- !is.na(hr) & hr
  dplyr::bind_rows(
    .ryr_align_regime_rows(out, "irrigated"),
    .ryr_align_regime_rows(out, "rainfed")
  )
}

.ryr_align_regime_rows <- function(base, regime) {
  is_irr <- identical(regime, "irrigated")
  area_col <- if (is_irr) "irrigated_ha" else "rainfed_ha"
  has_area <- rlang::has_name(base, area_col)
  sub <- if (has_area) {
    base[which(base[[area_col]] > 0), , drop = FALSE]
  } else {
    base
  }
  own <- if (is_irr) sub$has_irr else sub$has_rf
  other <- if (is_irr) sub$has_rf else sub$has_irr
  cause <- data.table::fcase(
    is.na(sub$lpjml_crop)          ,
    "unmapped_item"                ,
    own                            ,
    "matched"                      ,
    !sub$in_lpjml                  ,
    "outside_lpjml_grid"           ,
    !sub$cell_has_crops            ,
    "no_lpjml_crop_stand_in_cell"  ,
    other                          ,
    "lpjml_crop_other_regime_only" ,
    default = "lpjml_crop_absent_from_cell"
  )
  tibble::new_tibble(
    list(
      year = sub$year,
      regime = rep(regime, nrow(sub)),
      lpjml_crop = sub$lpjml_crop,
      cause = cause,
      ha = if (has_area) sub[[area_col]] else rep(NA_real_, nrow(sub))
    ),
    nrow = nrow(sub)
  )
}

.ryr_align_summarize <- function(classified, years, has_area) {
  vintage_causes <- c(
    "lpjml_crop_absent_from_cell",
    "lpjml_crop_other_regime_only",
    "no_lpjml_crop_stand_in_cell"
  )
  skeleton <- tidyr::expand_grid(
    year = as.integer(years),
    regime = c("irrigated", "rainfed")
  )
  if (nrow(classified) > 0L) {
    grp <- .nb_group_index(classified, c("year", "regime"))
    is_m <- classified$cause == "matched"
    is_v <- classified$cause %in% vintage_causes
    is_o <- classified$cause == "outside_lpjml_grid"
    ha <- if (has_area) as.double(classified$ha) else rep(0, nrow(classified))
    dt <- data.table::setDT(list(
      .nblp_gid = grp$gid,
      n_rows = rep(1L, nrow(classified)),
      n_matched = as.integer(is_m),
      n_missing = as.integer(!is_m),
      total_ha = ha,
      matched_ha = data.table::fifelse(is_m, ha, 0),
      missing_ha = data.table::fifelse(!is_m, ha, 0),
      vintage_ha = data.table::fifelse(is_v, ha, 0),
      outside_ha = data.table::fifelse(is_o, ha, 0)
    ))
    scols <- c(
      "n_rows",
      "n_matched",
      "n_missing",
      "total_ha",
      "matched_ha",
      "missing_ha",
      "vintage_ha",
      "outside_ha"
    )
    agg_dt <- dt[, lapply(.SD, sum), by = ".nblp_gid", .SDcols = scols]
    ord <- match(seq_len(grp$n), agg_dt[[".nblp_gid"]])
    hit <- vctrs::vec_match(skeleton, grp$keys)
    ok <- !is.na(hit)
  } else {
    ok <- logical(nrow(skeleton))
  }
  n_sk <- nrow(skeleton)
  n_rows <- integer(n_sk)
  n_matched <- integer(n_sk)
  n_missing <- integer(n_sk)
  zero_ha <- if (has_area) 0 else NA_real_
  total_ha <- rep(zero_ha, n_sk)
  matched_ha <- rep(zero_ha, n_sk)
  missing_ha <- rep(zero_ha, n_sk)
  vintage_ha <- rep(zero_ha, n_sk)
  outside_ha <- rep(zero_ha, n_sk)
  if (any(ok)) {
    oi <- ord[hit[ok]]
    n_rows[ok] <- agg_dt[["n_rows"]][oi]
    n_matched[ok] <- agg_dt[["n_matched"]][oi]
    n_missing[ok] <- agg_dt[["n_missing"]][oi]
    if (has_area) {
      total_ha[ok] <- agg_dt[["total_ha"]][oi]
      matched_ha[ok] <- agg_dt[["matched_ha"]][oi]
      missing_ha[ok] <- agg_dt[["missing_ha"]][oi]
      vintage_ha[ok] <- agg_dt[["vintage_ha"]][oi]
      outside_ha[ok] <- agg_dt[["outside_ha"]][oi]
    }
  }
  out <- tibble::new_tibble(
    list(
      year = skeleton$year,
      regime = skeleton$regime,
      n_rows = n_rows,
      n_matched = n_matched,
      n_missing_lpjml_stand = n_missing,
      missing_row_share = data.table::fifelse(
        n_rows > 0L,
        n_missing / n_rows,
        NA_real_
      ),
      total_ha = total_ha,
      matched_ha = matched_ha,
      missing_lpjml_stand_ha = missing_ha,
      missing_lpjml_stand_share = data.table::fifelse(
        !is.na(total_ha) & total_ha > 0,
        missing_ha / total_ha,
        NA_real_
      ),
      vintage_mismatch_ha = vintage_ha,
      outside_lpjml_grid_ha = outside_ha
    ),
    nrow = n_sk
  )
  .nblp_order_by(out, c("year", "regime"))
}

.ryr_align_by_cause <- function(classified, has_area) {
  if (nrow(classified) == 0L) {
    return(.ryr_align_empty()$by_cause)
  }
  grp <- .nb_group_index(classified, c("year", "regime", "cause"))
  ha_v <- if (has_area) as.double(classified$ha) else rep(0, nrow(classified))
  dt <- data.table::setDT(list(
    .nblp_gid = grp$gid,
    n_rows = rep(1L, nrow(classified)),
    ha = ha_v
  ))
  agg <- dt[, lapply(.SD, sum), by = ".nblp_gid", .SDcols = c("n_rows", "ha")]
  ord <- match(seq_len(grp$n), agg[[".nblp_gid"]])
  n_rows <- agg[["n_rows"]][ord]
  ha <- if (has_area) agg[["ha"]][ord] else rep(NA_real_, grp$n)
  ha_share <- if (has_area) {
    t_grp <- .nb_group_index(grp$keys, c("year", "regime"))
    t_dt <- data.table::setDT(list(.nblp_gid = t_grp$gid, ha = ha))
    t_agg <- t_dt[, lapply(.SD, sum), by = ".nblp_gid", .SDcols = "ha"]
    tot_ha <- t_agg[["ha"]][match(t_grp$gid, t_agg[[".nblp_gid"]])]
    data.table::fifelse(!is.na(tot_ha) & tot_ha > 0, ha / tot_ha, NA_real_)
  } else {
    rep(NA_real_, grp$n)
  }
  out <- tibble::new_tibble(
    list(
      year = grp$keys$year,
      regime = grp$keys$regime,
      cause = grp$keys$cause,
      n_rows = n_rows,
      ha = ha,
      ha_share = ha_share
    ),
    nrow = grp$n
  )
  .nblp_order_by(out, c("year", "regime", "cause"))
}

.ryr_align_by_cft <- function(classified, has_area) {
  if (nrow(classified) == 0L) {
    return(.ryr_align_empty()$by_cft)
  }
  grp <- .nb_group_index(classified, c("year", "regime", "lpjml_crop"))
  is_miss <- classified$cause != "matched"
  ha_v <- if (has_area) as.double(classified$ha) else rep(0, nrow(classified))
  dt <- data.table::setDT(list(
    .nblp_gid = grp$gid,
    n_rows = rep(1L, nrow(classified)),
    n_miss = as.integer(is_miss),
    total_ha = ha_v,
    miss_ha = data.table::fifelse(is_miss, ha_v, 0)
  ))
  scols <- c("n_rows", "n_miss", "total_ha", "miss_ha")
  agg <- dt[, lapply(.SD, sum), by = ".nblp_gid", .SDcols = scols]
  ord <- match(seq_len(grp$n), agg[[".nblp_gid"]])
  total_ha <- if (has_area) agg[["total_ha"]][ord] else rep(NA_real_, grp$n)
  miss_ha <- if (has_area) agg[["miss_ha"]][ord] else rep(NA_real_, grp$n)
  out <- tibble::new_tibble(
    list(
      year = grp$keys$year,
      regime = grp$keys$regime,
      lpjml_crop = grp$keys$lpjml_crop,
      n_rows = agg[["n_rows"]][ord],
      n_missing_lpjml_stand = agg[["n_miss"]][ord],
      total_ha = total_ha,
      missing_lpjml_stand_ha = miss_ha,
      missing_lpjml_stand_share = data.table::fifelse(
        !is.na(total_ha) & total_ha > 0,
        miss_ha / total_ha,
        NA_real_
      )
    ),
    nrow = grp$n
  )
  .nblp_order_by(out, c("year", "regime", "lpjml_crop"))
}

.ryr_align_empty <- function() {
  list(
    summary = tibble::tibble(
      year = integer(),
      regime = character(),
      n_rows = integer(),
      n_matched = integer(),
      n_missing_lpjml_stand = integer(),
      missing_row_share = double(),
      total_ha = double(),
      matched_ha = double(),
      missing_lpjml_stand_ha = double(),
      missing_lpjml_stand_share = double(),
      vintage_mismatch_ha = double(),
      outside_lpjml_grid_ha = double()
    ),
    by_cause = tibble::tibble(
      year = integer(),
      regime = character(),
      cause = character(),
      n_rows = integer(),
      ha = double(),
      ha_share = double()
    ),
    by_cft = tibble::tibble(
      year = integer(),
      regime = character(),
      lpjml_crop = character(),
      n_rows = integer(),
      n_missing_lpjml_stand = integer(),
      total_ha = double(),
      missing_lpjml_stand_ha = double(),
      missing_lpjml_stand_share = double()
    )
  )
}
