# Real cell-polity crosswalk assembly + polity-total-to-crop spatialization
# (Module C, Task C6).
#
# CONFIRMED FACTS (local files inspected; do not re-guess):
# - The cell-polity table -- the spatialize-cell-polity-fraction pin since
#   whep#694, or a local parquet named by the WHEP_POLITY_FRACTION_PATH
#   override -- has lon, lat, area_code, polity_frac but no cell_area_ha; that is
#   added here from latitude via the SAME formula .cell_area_ha_lat() in
#   R/feed_lpjml.R (a private package helper, called directly, never
#   redefined).
# - Its size is NOT fixed. This comment used to assert 68,527 rows; that is
#   the pre-#381 vintage, and 62,808 rows / 182 area codes was the vintage
#   rasterized through a retired regions.csv (whep#694). Regenerated it
#   measures 62,784 rows / 58,791 cells / 178 area codes, the same 178 codes
#   the centroid country_grid carries. Do not re-assert a literal here;
#   .check_cell_polity_vintage() asserts the vocabulary instead, which is the
#   part that has to hold.
# - type_cropland.parquet (spatialize-type-cropland pin): lon, lat,
#   year, luh2_type, type_ha, type_irrig_ha, an annual per-cell cropland
#   area by LUH2 class, 27,496,275 rows; too large to read whole into a
#   package-load context, so the reader filters to the requested years
#   immediately after reading, before any join.
# - Polity-crop nitrogen reaches cells by the crop allocation the soil carbon
#   inputs share (R/crop_allocation.R, whep#1002), not by a crop-pattern
#   weighting of its own.

#' Assemble WHEP's cell-polity crosswalk with true grid-cell area.
#'
#' @description
#' Reads the cell-polity fraction table (`lon`, `lat`, `area_code`,
#' `polity_frac`) and adds `cell_area_ha`, computed from latitude with the
#' same 0.5-degree cell-area formula used across the package (see
#' [build_grass_availability_lpjml()]). This assembles the
#' `data$cell_polity` contract that every Module C function (e.g.
#' [build_n_deposition()], [build_human_n()], [get_soc_climate_drivers()])
#' expects as a required input.
#'
#' @section Which area code the grid is keyed on:
#' The parquet is rasterized from present-day polygons through
#' [polity_area_crosswalk], so its `area_code` is a raw reporting-area code
#' and **not** necessarily a [polity_area_crosswalk] `polity_area_code`: the
#' bucket every polity-keyed national table in whep is aggregated on. Grid
#' codes that are not a bucket cannot join to national data at all: the join
#' is silently empty on both sides.
#'
#' `area_key` selects which of the two the output carries. It is not a
#' fallback: `"grid"` is the default, reproduces the parquet's own codes
#' bit-for-bit, and warns naming the codes that cannot resolve;
#' `"polity_area"` resolves each code through [polity_area_crosswalk] and
#' re-sums `polity_frac` within `(lon, lat, area_code)`, keeping each cell's
#' fractions summing to 1.
#'
#' Under `"polity_area"` the raw reporting code is **carried, not replaced**:
#' the output gains `grid_area_code` holding the parquet's own code, joined with
#' `+` where a cell's areas collapse into one bucket. So the fold this performs
#' is recoverable at the join rather than baked into the grid — a derived key
#' silently overwriting the raw one it came from is what whep#582 reports from
#' the output side, and the same fold is what dropped Sudan's 40.8 M goats and
#' doubled its sugar cane in the published production series (whep#563).
#'
#' The output deliberately does **not** gain `polity_code` /
#' `reporting_polity_*`. A bucket is not a polity: `999` holds up to 17
#' territories at once and `206` holds Sudan and South Sudan together, so no
#' polity code string is recoverable from this year-less grid. Carrying that
#' identity needs the cell x polity x validity-interval unit tracked by epic
#' whep#458, not a column added here.
#'
#' @section Where the table comes from:
#' WHEP produces this crosswalk itself, in section 1b of
#' `inst/scripts/prepare_spatialize_all.R`, from Natural Earth polygons and
#' [polity_area_crosswalk]. It is therefore published as the
#' `spatialize-cell-polity-fraction` pin alongside the nine other artefacts of
#' that script, and the pin is what this function reads by default: no user has
#' to run the producer, or hold the Natural Earth shapefile, to get the table
#' WHEP's own runs use. `WHEP_POLITY_FRACTION_PATH` and `polity_fraction_path`
#' are **overrides** for a local development build, in the shape
#' [read_polycell_support()] already uses.
#'
#' @section Vintage of the area vocabulary:
#' The table's `area_code` values must all exist among the present-day reporting
#' areas of [polity_area_crosswalk], because that is the vocabulary its producer
#' rasterizes through. A copy built through an older vintage keyed Ethiopia
#' `62` and Sudan (former) `206` where today's lookup uses `238` and `276`, so
#' adopting it deleted both countries from every consumer (whep#694). Such a
#' table is **refused** with class `whep_stale_cell_polity_grid` rather than
#' read, and the message names the producer re-run that rebuilds it. The check
#' guards the override, which is the only route that can now go stale, but it
#' runs on the pin too so that pinning an older `version` cannot reintroduce
#' the deletion either.
#'
#' @section Year-aware support:
#' With `year` set, the support is not this crosswalk at all: it is the
#' polycell support ([read_polycell_support()]) read at the validity interval
#' covering `year`, so each cell carries the polity the grid holds that year.
#' In 1961 the former-USSR cells carry the USSR (`228`), Czechoslovakia's carry
#' `51` and Yugoslavia's `248`; FAOSTAT reports their national totals under
#' those codes, which the year-invariant crosswalk has no cell for (whep#1196).
#' Each code is resolved from `polity_code` through [polity_area_crosswalk],
#' and, under `area_key = "polity_area"`, folded onto its bucket.
#'
#' Where the polity grid and FAOSTAT's reporting units disagree, a recorded
#' mapping (`inst/extdata/polity_cell_support_map.csv`) keys the cells, and
#' every mapped row is labelled in `polity_rule`:
#'
#' * `"aggregate_member"`: an aggregate reported by FAOSTAT whose members the
#'   grid carries separately takes the union of its members' cells in its
#'   reporting years (Belgium-Luxembourg `15` to 1999, Viet Nam `237` to 1974,
#'   Yemen `249` in 1961).
#' * `"contained_fold"`: a polity with no FAOSTAT row in the year folds into
#'   the reporting unit containing it (the Baltic and Azerbaijan SSRs into the
#'   USSR to 1990, the fifteen USSR successors into it in 1991, North
#'   Macedonia into `248` in 1991).
#' * `"constant_territory"`: Yemen `249` in 1962-1989, for which the grid
#'   carries no complete predecessor, is placed on modern Yemen's cells.
#'
#' Some cells carry an aggregate over its members, or two claimants, so their
#' polities' territory adds up to more than the cell. In such an overlapping
#' cell, a polity with no area code, none of `reporting_areas`, or duplicating
#' the container it folds into, is removed from the share denominator. The
#' removed polycells are returned in the `"deduplicated"` attribute, and the
#' overlapping cells where two reporting polities still share are returned in
#' the `"overlap_kept"` attribute.
#'
#' `polity_frac` is then the polity's share of the cell's measured **land**,
#' the same basis as the carbon path's `cell_area_frac` (which is carried too,
#' with the same value), rather than the crosswalk's subcell count. The land of
#' a polity with no area code stays in the denominator, so it is never handed
#' to a neighbour. `cell_area_ha` keeps the latitude formula of the
#' year-invariant path.
#'
#' @param polity_fraction_path Optional path to a local parquet, overriding
#'   `Sys.getenv("WHEP_POLITY_FRACTION_PATH")` and the pin. Not used with
#'   `year`.
#' @param area_key Which area code the output is keyed on: `"grid"` (default,
#'   the table's own reporting-area codes) or `"polity_area"` (the
#'   [polity_area_crosswalk] bucket national tables are aggregated on).
#' @param version Pin version, passed to [whep_read_file()]. `NULL` takes the
#'   version frozen in [whep_inputs]. With `year`, the version of the
#'   `polycell_support` pin, passed to [read_polycell_support()].
#' @param example If `TRUE`, return a small fixture instead of reading the pin,
#'   so the example runs offline.
#' @param year `NULL` (default) returns the year-invariant crosswalk. One year
#'   returns the year-aware support described in *Year-aware support*.
#' @param reporting_areas Required with `year`: the area codes (or character
#'   polity codes) carrying national data in `year`, in the code space
#'   `area_key` selects.
#' @param containment_overlap How year-aware builds handle active
#'   [polity_containment] overlaps in `reporting_areas`:
#'   * `"abort"` (default): enforces the Policy 13 containment conflict guard
#'     bit-for-bit, aborting with class `whep_error_containment_overlap` in
#'     polity-native mode whenever both a container and an active descendant
#'     appear in `year`.
#'   * `"carve_children"`: opt-in mass-conserving carving. Keeps full child
#'     territory on shared cells, subtracts active contained children's land
#'     and territory from overlapping parents (transitively reduced per cell,
#'     clamped at zero), emits a typed warning of class
#'     `whep_containment_overlap_carved` naming carved pairs whenever overlaps
#'     are active, stamps `method_containment_overlap = "carve_children"` on
#'     the output, and attaches the per-pair summary in the
#'     `"containment_carved"` attribute. Requires `year`. Use
#'     [diagnose_containment_overlap()] to inspect active collisions offline.
#' @return A tibble with `lon`, `lat`, `area_code` (or `polity_code` when
#'   `reporting_areas` is character), `polity_frac` and `cell_area_ha`. With
#'   `year` it also carries `cell_area_frac`, `polity_rule` and
#'   `method_cell_polity` (`"year_aware"`). Under
#'   `containment_overlap = "carve_children"`, also includes
#'   `method_containment_overlap` (`"carve_children"`).
#' @seealso [diagnose_containment_overlap()] for auditing active containment
#'   overlaps offline.
#' @export
#' @examples
#' build_cell_polity(example = TRUE)
build_cell_polity <- function(
  polity_fraction_path = NULL,
  area_key = c("grid", "polity_area"),
  version = NULL,
  example = FALSE,
  year = NULL,
  reporting_areas = NULL,
  containment_overlap = c("abort", "carve_children")
) {
  area_key <- rlang::arg_match(area_key)
  containment_overlap <- rlang::arg_match(containment_overlap)
  if (isTRUE(example)) {
    return(.example_cell_polity())
  }
  if (!is.null(year)) {
    if (!is.null(polity_fraction_path)) {
      cli::cli_abort(
        "{.arg polity_fraction_path} is a year-invariant crosswalk; the
         year-aware support is read from {.fn read_polycell_support}."
      )
    }
    return(.cell_polity_at_year(
      year,
      reporting_areas,
      area_key,
      version,
      containment_overlap = containment_overlap
    ))
  }
  if (!identical(containment_overlap, "abort")) {
    cli::cli_abort(
      "{.arg containment_overlap} = {.val {containment_overlap}} requires
       {.arg year}; the year-invariant crosswalk carries no containment graph.",
      class = "whep_cell_polity_containment_mode"
    )
  }
  raw <- .read_cell_polity_fraction(polity_fraction_path, version)
  .check_columns(
    raw,
    c("lon", "lat", "area_code", "polity_frac"),
    "cell_polity"
  )
  raw |>
    .cell_polity_apply_area_key(area_key) |>
    dplyr::mutate(cell_area_ha = .cell_area_ha_lat(.data$lat))
}

#' Spatialize a polity-level nitrogen total to crops and grid cells.
#'
#' @description
#' Promotes a single polity-total nitrogen input (one row per `year`,
#' `area_code`, for one fertiliser type) to the crop level by the same
#' harvested-area-share logic used by
#' [build_crop_soil_n2o_extension()] (`year`/`area_code`-matched, weighted by
#' each crop's share of harvested cropland area), then optionally further to
#' the grid level by the crop allocation the soil carbon inputs place the same
#' crop by ([build_soil_carbon_inputs()]'s default `method_crop_weights =
#' "spatialized"`): each cell's share of the polity-crop's area as the
#' spatialization engine ([build_gridded_landuse()]) places it that year, a
#' fodder crop the engine leaves out on the fodder layer, the production
#' items of a commodity balance item pooled by their placed hectares. A
#' polity-crop the allocation does not place is spread over the polity's
#' cropland cells, each weighted by its share of the polity's placed crop
#' area, so the grid output still re-aggregates to the polity total. Such
#' reallocations emit a warning naming the affected crops and the reallocated
#' nitrogen. One allocation for nitrogen and carbon means the nitrogen a crop
#' receives in a cell and the carbon it returns there are spread alike
#' (whep#1002).
#'
#' The allocation is built on the cell support with the polity's share of
#' each cell as its `cell_area_frac`, because a border cell's cropland belongs
#' to more than one polity. That share is a polycell's `land_area_ha` over the
#' cell's total `land_area_ha`, the share of the cell's land
#' [build_polycell_support()] measures geodesically. The transitional
#' alternative is `polity_frac`, the subcell-count share [build_cell_polity()]
#' carries, which is quantised to 1/36 of a cell.
#'
#' The share is of the cell's **land**, never `land_area_ha / cell_area_ha`:
#' what it splits is already land-only, so dividing by the whole cell would
#' remove the inland water and ice a second time. And it is a **share**, never
#' an absolute area.
#'
#' Because the cell weights are renormalised within each polity-crop-year,
#' either key redistributes the polity total and neither can change it.
#' Swapping the key moves **where** the nitrogen lands, never how much of it
#' there is. A pre-built `data$crop_allocation` is used as supplied, on the
#' support it was built on.
#'
#' @param country_totals A tibble with `year`, `polity_code` (native) or
#'   `area_code` (legacy), and `n_t`: the polity-level nitrogen total for one
#'   fertiliser type.
#' @param crop_shares A tibble with `year`, `polity_code` (native) or
#'   `area_code` (legacy), `item_cbs_code`, `area_share`: harvested-area-
#'   weighted crop shares within each country-year, e.g. from
#'   [build_crop_soil_n2o_extension()]'s internal crop-area-share helper.
#' @param cell_polity The cell-to-polity support (`lon`, `lat`, `polity_code`
#'   or `area_code`, `cell_area_ha` and the `split` key column). Only required
#'   when `resolution` includes `"grid"`. When `country_totals`, `crop_shares`,
#'   and `cell_polity` carry `polity_code`, spatialization joins directly on
#'   `(year, polity_code)` without converting through integer `area_code`.
#'   On the legacy `area_code` path, rows are keyed on `area_code`:
#'   [build_polycell_support()] keys on `polity_code` and does not derive the
#'   reporting vocabulary (DA-23), and `polity_area_crosswalk` folds distinct
#'   polities into one `area_code` or leaves it `NA`, so a support must be
#'   converted to one row per cell and `area_code` **before** it is passed
#'   here. That conversion is refused rather than performed silently. The share
#'   denominator is the land of the rows supplied, so a caller that simply
#'   drops the unkeyable polycells renormalises the survivors onto the whole
#'   cell and hands them hectares that are not theirs, invisibly, because the
#'   shares still sum to 1. Keep that land in the denominator instead, under a
#'   bucket no `country_totals` row can join: it then dilutes nobody's share
#'   and receives no nitrogen.
#' @param resolution Which resolution(s) to return: `"polity_crop"` (default,
#'   `year`/`area_code`/`item_cbs_code` totals only) or `"grid"` (also
#'   distributes to `lon`/`lat` grid cells by the crop allocation).
#' @param split Which polity share of the cell weights each grid cell:
#'   `"auto"` (default) takes `land_area_ha` when the support carries it and
#'   `polity_frac` otherwise; `"land_area_ha"` and `"polity_frac"` demand that
#'   key and abort when it is absent. The resolved key is recorded in the
#'   `method_polity_split` output column, so a table's split is readable from
#'   the table. Read only at `resolution = "grid"`; the `"polity_crop"` output
#'   splits nothing across cells.
#' @inheritParams build_water_balance
#' @param data Optional named list of pre-loaded grid inputs, used only when
#'   `resolution = "grid"`: `crop_allocation`, the crop allocation built once
#'   (a list of `weights`, with `lon`, `lat`, `area_code`, `item_prod_code`,
#'   `year`, `crop_area_ha`, `area_weight`, and `fallback`, with `lon`, `lat`,
#'   `area_code`, `year`, `cropland_weight`); else `gridded_crops` (a
#'   [build_gridded_landuse()] crop-level output), `engine_inputs` (its
#'   `country_areas`, `crop_patterns` and `gridded_cropland` inputs) and
#'   `fodder_patterns` (the fodder layer), each read from its pin when
#'   absent. `item_cbs_code` in `crop_shares`/`country_totals` is matched to
#'   the allocation's `item_prod_code` via [whep::items_prod_full] (the same
#'   crosswalk [build_crop_land_extension()] uses).
#'   Supply `primary_prod` with `year`, geography, `item_prod_code`, `unit`
#'   and `value` to check each production component's harvested-area target.
#'   Source and flag columns are retained in the coverage diagnostic.
#'   `component_policy = "error"` (default) rejects missing/conflicting
#'   component mappings, invalid or missing targets, or a
#'   positive crop component absent from a partly represented CBS group.
#'   `"pool_missing"` pools only `missing_component` spatial-support gaps onto
#'   placed components of the same CBS group with a warning of class
#'   `whep_crop_component_coverage` and `method_crop_components =
#'   "pool_missing"`, while still aborting on the four structural faults
#'   (`missing_mapping`, `conflicting_mapping`, `missing_target`,
#'   `invalid_target`).
#'   `"legacy_pool"` explicitly retains placed-hectare pooling despite any of
#'   those gaps and warns with class `whep_crop_component_coverage`; its
#'   `missing_components` field identifies the affected source rows.
#'   Whole-CBS cropland fallback remains separately reported. Neither policy
#'   invents crop-specific support or fills a missing source area with zero.
#'   Without production-item targets, coverage is stamped
#'   `"targets_unavailable"`, never asserted complete.
#' @section Annual keys:
#' Supplied totals, crop shares, allocation tables and primary inventories
#' require finite, nonmissing whole numeric years representable as R integers.
#' Character years are rejected rather than coerced; validate and parse source
#' dates before supplying them. Invalid years cannot be truncated or filtered
#' away to conceal a missing crop component.
#'
#' @return A tibble. For `resolution = "polity_crop"`: `year`, `polity_code`
#'   (native) or `area_code` (legacy), `item_cbs_code`, `n_t`. For
#'   `resolution = "grid"`: `lon`, `lat`, `polity_code` (native) or `area_code`
#'   (legacy), `year`, `item_cbs_code`, `n_t`, `method_polity_split` and
#'   `method_crop_components`. Grid output carries a
#'   `crop_component_coverage` attribute with the supplied targets and their
#'   coverage status. `"supplied_targets_covered"` checks only the supplied
#'   component list, not completeness or correctness of the source inventory.
#'   Either gains `reporting_polity_out_of_span` when
#'   `polity_validity = "flag"`; this output carries no reporting-polity
#'   columns, so the flag is attached directly rather than derived from them.
#' @export
#' @examples
#' spatialize_country_n_to_crops(
#'   country_totals = tibble::tribble(
#'     ~year, ~area_code, ~n_t,
#'     2010L, 10L, 100
#'   ),
#'   crop_shares = tibble::tribble(
#'     ~year, ~area_code, ~item_cbs_code, ~area_share,
#'     2010L, 10L, 2511L, 0.7,
#'     2010L, 10L, 2513L, 0.3
#'   ),
#'   cell_polity = NULL,
#'   resolution = "polity_crop"
#' )
#' @section Territorial compatibility:
#' When `country_totals`, `crop_shares`, and (at `resolution = "grid"`)
#' `cell_polity` supply `polity_code`, matching runs directly in
#' `(year, polity_code)` space without converting through integer `area_code`.
#' Legacy `area_code`-keyed callers remain supported across unambiguous adapter
#' boundaries; distinct supplied reporting polities cannot share an area code
#' within the same year. The remaining consumer migration is tracked in issues
#' #1483 and #458.
spatialize_country_n_to_crops <- function(
  country_totals,
  crop_shares,
  cell_polity,
  resolution = c("polity_crop", "grid"),
  split = c("auto", "land_area_ha", "polity_frac"),
  polity_validity = c("keep", "flag", "drop"),
  data = list()
) {
  resolution <- rlang::arg_match(resolution)
  split <- rlang::arg_match(split)
  polity_validity <- rlang::arg_match(polity_validity)
  totals_in <- country_totals
  shares_in <- crop_shares
  is_polity <- .n_check_polity_mode(
    country_totals,
    crop_shares,
    cell_polity,
    resolution
  )
  if (!is_polity) {
    .crop_alloc_legacy_check(country_totals)
    .crop_alloc_legacy_check(crop_shares)
    .crop_alloc_legacy_check(cell_polity)
    .n_check_totals_shares(country_totals, crop_shares, key_col = "area_code")
    totals_b <- .n_boundary_enter(country_totals)
    shares_b <- .n_boundary_enter(crop_shares)
    country_totals <- totals_b$data
    crop_shares <- shares_b$data
    boundary <- totals_b
  } else {
    .n_check_totals_shares(country_totals, crop_shares, key_col = "polity_code")
    boundary <- list(legacy = FALSE, map = NULL)
  }
  polity_crop <- .n_polity_crop_totals(country_totals, crop_shares)
  if (resolution == "polity_crop") {
    return(
      polity_crop |>
        .n_boundary_exit(boundary) |>
        .apply_polity_validity(polity_validity, attach_flag = TRUE) |>
        whep_carry_access(totals_in, shares_in)
    )
  }
  geo_col <- if (is_polity) "polity_code" else "area_code"
  .check_columns(
    cell_polity,
    c("lon", "lat", geo_col, "cell_area_ha"),
    "cell_polity"
  )
  .crop_alloc_refuse_patterns(data, "spatialize_country_n_to_crops")
  key <- .n_resolve_split(cell_polity, split)
  stamp <- .n_allocation_stamp(data$crop_allocation, key, split)
  cell_support <- .n_cell_frac(cell_polity, key)
  allocation <- .n_prepare_grid_allocation(
    unique(polity_crop$year),
    cell_support,
    data,
    key,
    is_polity
  )
  primary_prod <- .n_primary_to_polity(data$primary_prod)
  .n_grid_totals(
    polity_crop,
    allocation,
    primary_prod,
    data$component_policy %||% "error",
    key
  ) |>
    dplyr::mutate(method_polity_split = .env$stamp) |>
    .n_boundary_exit(boundary) |>
    .apply_polity_validity(polity_validity, attach_flag = TRUE) |>
    whep_carry_access(totals_in, shares_in, cell_polity, data)
}

# ---- Private helpers --------------------------------------------------

# The polity share the cells were weighted by, as `method_polity_split`
# records it. Building the allocation here, it is the resolved key. A supplied
# allocation was built on whatever share its builder used: the one it
# records, which `split = "auto"` defers to and an explicit `split` must match
# (refused otherwise, as an explicit key the support lacks is), or
# "supplied_allocation" when it records none.
.n_allocation_stamp <- function(allocation, key, split) {
  if (is.null(allocation)) {
    return(key)
  }
  share <- allocation$share
  if (is.null(share)) {
    return("supplied_allocation")
  }
  if (split != "auto" && !identical(share, split)) {
    cli::cli_abort(
      c(
        "{.arg split} is {.val {split}}, and {.code data$crop_allocation} was
         built on {.val {share}}.",
        i = "Build the allocation on the share you ask for, or leave
             {.arg split} at {.val auto}."
      ),
      class = "whep_crop_allocation_split"
    )
  }
  share
}

# "auto" takes the finest partition the support carries. An explicit choice is
# never silently downgraded: naming a key the support lacks aborts, so a caller
# that means to weight by measured land cannot be handed crosswalk numbers
# instead.
.n_resolve_split <- function(support, split) {
  if (split != "auto") {
    return(split)
  }
  if (rlang::has_name(support, "land_area_ha")) {
    "land_area_ha"
  } else {
    "polity_frac"
  }
}

.n_as_clean_tibble <- function(x, ...) {
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x)) |>
    whep_carry_access(x, ...)
}

# Attach `cell_frac`, the polity's share of the cell that weights every cell of
# the grid distribution, under the key `.n_resolve_split()` settled on.
.n_cell_frac <- function(support, key) {
  .check_columns(support, key, "cell_polity")
  if (key == "polity_frac") {
    # The transitional key, used exactly as supplied and never renormalised:
    # the crosswalk already is a partition of the cell, and a support that is
    # not must lose weight visibly rather than be repaired here.
    out <- .n_as_clean_tibble(support)
    out$cell_frac <- out$polity_frac
    return(whep_carry_access(out, support))
  }
  .n_check_land_values(support)
  if (rlang::has_name(support, "polity_code")) {
    .n_check_polity_key(support)
  } else {
    .n_check_area_key(support)
  }
  .n_land_share(support)
}

# The polycell's share of the cell's LAND -- never `land_area_ha /
# cell_area_ha`, because the hectares this fraction splits are already
# land-only, so the whole cell as denominator would subtract the inland water
# and ice a second time while the shares still summed to 1.
#
# The denominator is the land of every row supplied for the cell, taken BEFORE
# the landless cells are dropped: renormalising the survivors would hand a
# dropped polity's hectares to its neighbour behind shares that still sum to 1,
# which no conservation check can see.
.n_land_share <- function(support) {
  base <- .n_as_clean_tibble(support)
  if (nrow(base) == 0L) {
    base$cell_frac <- double()
    return(whep_carry_access(base, support))
  }
  by_cols <- c("lon", "lat", intersect("year", names(base)))
  cols <- list(lon = base$lon, lat = base$lat)
  if ("year" %in% by_cols) {
    cols$year <- base$year
  }
  cols[["..nbsp_v"]] <- as.numeric(base$land_area_ha)
  dt <- data.table::setDT(cols)
  tot <- dt[, lapply(.SD, sum), by = by_cols, .SDcols = "..nbsp_v"]
  cell_land_ha <- tot[dt, on = by_cols]$..nbsp_v
  if (any(cell_land_ha <= 0)) {
    out <- base
    out$cell_land_ha <- cell_land_ha
    .n_warn_landless(out)
    keep <- cell_land_ha > 0
    out <- base[keep, , drop = FALSE]
    out$cell_frac <- out$land_area_ha / cell_land_ha[keep]
    return(whep_carry_access(out, support))
  }
  base$cell_frac <- base$land_area_ha / cell_land_ha
  whep_carry_access(base, support)
}

# A share needs a finite, non-negative land area on every row. An `NA` would
# delete one polity's claim while leaving the rest of the cell looking like a
# complete partition. `NA` was exactly what a `coverage_status ==
# "crosswalk_only"` row of the DA-13 shim carried; C9 removed that padding, so
# `build_polycell_support()` no longer emits any, but the guard stays because
# the support comes from the caller and the failure it catches is invisible.
.n_check_land_values <- function(support) {
  land <- support$land_area_ha
  if (!is.numeric(land) || anyNA(land) || any(!is.finite(land) | land < 0)) {
    cli::cli_abort(
      "{.field cell_polity$land_area_ha} must be finite and non-negative."
    )
  }
}

# `build_polycell_support()` keys on `polity_code`, and `polity_area_crosswalk`
# folds distinct polities into one `area_code` (Sudan and South Sudan share
# 206) or leaves it `NA`. The grid output is keyed on `area_code`, so folding
# here would silently merge two territories' shares of a border cell, or weight
# a cell by an unjoinable `NA` bucket. The conversion belongs at the caller's
# boundary (DA-23), so it is refused rather than performed.
.n_check_area_key <- function(support) {
  dup <- support |>
    dplyr::count(.data$lon, .data$lat, .data$area_code, name = "n_rows") |>
    dplyr::filter(.data$n_rows > 1L | is.na(.data$area_code))
  if (nrow(dup) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{.arg cell_polity} must hold one row per cell and {.field area_code}.",
    x = "{nrow(dup)} cell-{.field area_code} group{?s} {?is/are} duplicated
         or {.val NA}.",
    i = "Convert {.field polity_code} to {.field area_code} before calling;
         the grid output is keyed on {.field area_code} and will not fold two
         polities into one silently."
  ))
}

# A cell whose polycells hold no land at all has no share to take, so it leaves
# the weights rather than dividing by zero. Its crop-pattern hectares -- the
# crop surface and the support disagreeing about that cell -- stop attracting
# nitrogen, and the polity's remaining cells absorb it through the
# renormalisation. That is a redistribution rather than a loss, and it is named
# here instead of being left to be inferred from a row count.
.n_warn_landless <- function(support) {
  dry <- dplyr::filter(support, .data$cell_land_ha <= 0)
  if (nrow(dry) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "{dplyr::n_distinct(dry$lon, dry$lat)} cell{?s} hold no
           {.field land_area_ha} and take no nitrogen; dropped from the grid
           weights.",
    i = "{nrow(dry)} support row{?s} affected; their polities' other cells
         absorb the nitrogen through the renormalisation."
  ))
}

# Apply the requested area key. "grid" is today's behaviour, kept as the
# default because switching moves published values for every gridded consumer;
# it only gains the diagnostic that today's silence hides. The alternative is
# selected, never a fallback.
.cell_polity_apply_area_key <- function(raw, area_key) {
  if (area_key == "grid") {
    .warn_cell_polity_off_bucket(raw)
    return(raw)
  }
  .cell_polity_to_bucket(raw)
}

# area_code -> polity_area_code, one row per code. Read through
# .polity_crosswalk() rather than the shipped table so the unfold switch
# reaches the grid too; a code mapping to two buckets would be a crosswalk
# defect, so it aborts rather than picking a winner.
.cell_polity_bucket_lookup <- function() {
  lookup <- .polity_crosswalk() |>
    tibble::as_tibble() |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$polity_area_code)) |>
    dplyr::distinct(
      area_code = as.integer(.data$area_code),
      polity_area_code = as.integer(.data$polity_area_code)
    )
  ambiguous <- lookup$area_code[duplicated(lookup$area_code)]
  if (length(ambiguous) > 0) {
    codes <- sort(unique(ambiguous))
    n_ambiguous <- length(codes)
    cli::cli_abort(c(
      "{.field polity_area_crosswalk} maps {n_ambiguous} area
       code{?s} to more than one {.field polity_area_code}.",
      # qty() pinned, and the codes pulled into a variable: with the marker
      # ahead of them and nothing numeric before it, cli tries to read the
      # quantity off the INTEGER code vector and dies on
      # "length(object) == 1 is not TRUE" -- so the abort that is supposed to
      # name the offending codes instead reports a cli internal, exactly when
      # someone needs to know which codes. Same class as #618, see #621.
      x = "{cli::qty(n_ambiguous)}Ambiguous area code{?s}: {codes}."
    ))
  }
  lookup
}

# Reporting-area codes present in the grid that are not a polity_area_code.
# Their cells can never match a polity-keyed national table.
.cell_polity_off_bucket <- function(raw) {
  buckets <- unique(.cell_polity_bucket_lookup()$polity_area_code)
  sort(setdiff(unique(as.integer(raw$area_code)), buckets), na.last = TRUE)
}

.warn_cell_polity_off_bucket <- function(raw) {
  codes <- .cell_polity_off_bucket(raw)
  if (length(codes) == 0) {
    return(invisible(raw))
  }
  hit <- as.integer(raw$area_code) %in% codes
  n_cells <- dplyr::n_distinct(raw$lon[hit], raw$lat[hit])
  cli::cli_warn(c(
    "!" = "{length(codes)} grid area code{?s} covering {n_cells} cell{?s}
      cannot join to any polity-keyed national table: no
      {.field polity_area_code} carries them.",
    i = "Area code{cli::qty(length(codes))}{?s}: {codes}.",
    i = "Pass {.code area_key = \"polity_area\"} to key the grid on the
      buckets national tables are aggregated on."
  ))
  invisible(raw)
}

# Reporting-area codes the producer can emit. `build_cell_polity_fraction()`
# (inst/scripts/prepare_spatialize_all.R, section 1b) rasterizes NaturalEarth
# polygons through the present-day `iso3c -> area_code` table from
# `whep::polity_area_crosswalk` and drops every feature that does not match, so
# a freshly produced crosswalk carries a SUBSET of this domain by construction.
# Anything outside it is a dissolved/retired area code (such as Ethiopia PDR 62
# or Sudan former 206).
.current_grid_area_codes <- function() {
  cw <- whep::polity_area_crosswalk
  open_end_year <- max(cw$polity_end_year, na.rm = TRUE)
  keep <- !is.na(cw$area_code) &
    !is.na(cw$polity_code) &
    !is.na(cw$polity_end_year) &
    cw$polity_end_year >= open_end_year
  sort(unique(as.integer(cw$area_code[keep])))
}

# Codes the crosswalk carries that are retired (dissolved historical areas).
.cell_polity_retired_codes <- function(raw) {
  sort(
    setdiff(
      unique(as.integer(raw$area_code)),
      .current_grid_area_codes()
    ),
    na.last = TRUE
  )
}

# ABORT, DO NOT WARN, ON A CROSSWALK FROM AN OLDER AREA VOCABULARY VINTAGE.
#
# The deployed parquet was rasterized through a lookup that still keyed
# Ethiopia `62` and Sudan (former) `206`, where today's crosswalk uses `238`
# and `276` (whep#694). Those codes join to nothing downstream, so adopting
# such a copy deletes both countries outright -- measured at 2015, 27.10 Mha of
# harvested area (2.0 % of global) and 332.0 M head (1.16 %).
#
# `.warn_grid_missing_reporters()` (whep#461) already made the loss visible,
# and a warning was not enough: the deletion sits in the artefact, so every
# consumer of a stale copy silently reproduces it. The vocabulary is a hard
# contract with the producer rather than a modelling choice -- a fresh
# crosswalk cannot violate it -- so this refuses the file and names the re-run
# that fixes it.
.check_cell_polity_vintage <- function(raw, source) {
  codes <- .cell_polity_retired_codes(raw)
  if (length(codes) == 0) {
    return(invisible(raw))
  }
  hit <- as.integer(raw$area_code) %in% codes
  n_cells <- dplyr::n_distinct(raw$lon[hit], raw$lat[hit])
  cli::cli_abort(
    c(
      "The cell-polity crosswalk from {source} was rasterized through a
       retired area vocabulary vintage.",
      x = "{length(codes)} area code{?s} covering {n_cells} cell{?s},
        absent from today's {.code polity_area_crosswalk}: {.val {codes}}.",
      i = "Their whole national total is deleted by any consumer that adopts
        this file.",
      i = "Re-run sections 1 and 1b of
        {.file inst/scripts/prepare_spatialize_all.R}
        ({.fun prepare_country_grid} then {.fun build_cell_polity_fraction})
        to rebuild it against the current area vocabulary."
    ),
    class = "whep_stale_cell_polity_grid"
  )
}

# Re-key the grid on polity_area_code. Border cells that held two areas of one
# bucket (Sudan/South Sudan) collapse to a single row, so polity_frac is
# re-summed within the cell; codes absent from the crosswalk keep their own
# code rather than being dropped, so a gap stays visible.
#
# THE RAW CODE IS CARRIED, NOT REPLACED. The bucket arrives as an added
# `grid_area_code` alongside the keyed `area_code`, so the fold this performs
# stays recoverable at the join instead of becoming irrecoverable in the grid.
# That asymmetry -- a derived key overwriting the raw one it was derived from --
# is what whep#582 reports from the output side, and doing it here would put the
# same ambiguity somewhere much harder to unwind: measured upstream, 41 cells /
# 12.18 Mha fold two distinct polity codes onto bucket 206, which is the same
# fold that dropped Sudan's 40.8 M goats and doubled its sugar cane in the
# published production series (whep#563, fixed in whep#591).
#
# Where a cell's areas collapse into one bucket the raw codes are joined with a
# separator rather than one of them being picked, because picking would be the
# silent half of the same problem.
.cell_polity_to_bucket <- function(raw) {
  raw |>
    dplyr::mutate(area_code = as.integer(.data$area_code)) |>
    dplyr::left_join(.cell_polity_bucket_lookup(), by = "area_code") |>
    dplyr::mutate(
      grid_area_code = .data$area_code,
      area_code = dplyr::coalesce(.data$polity_area_code, .data$area_code)
    ) |>
    dplyr::summarise(
      polity_frac = sum(.data$polity_frac),
      grid_area_code = dplyr::if_else(
        all(is.na(.data$grid_area_code)),
        NA_character_,
        paste(sort(unique(.data$grid_area_code)), collapse = "+")
      ),
      .by = c(lon, lat, area_code)
    )
}

# Validate the two required inputs' columns.
.n_check_totals_shares <- function(
  country_totals,
  crop_shares,
  key_col = "polity_code"
) {
  .check_columns(
    country_totals,
    c("year", key_col, "n_t"),
    "country_totals"
  )
  .check_columns(
    crop_shares,
    c("year", key_col, "item_cbs_code", "area_share"),
    "crop_shares"
  )
}

# THE PIN IS THE DEFAULT; THE PATH IS AN OVERRIDE.
#
# This table is not a third-party archive: WHEP generates it from Natural Earth
# plus its own regions.csv, in the same script that produces the nine sibling
# artefacts that are all pins. Env-var gating is for the multi-GB inputs a user
# cannot be handed (see AGENTS.md, "Where input data comes from"), and gating a
# 62 KB WHEP-built table that way meant every user had to re-run the producer --
# which is exactly how the retired-vocabulary copy of whep#694 came to be the
# one everybody read.
#
# Both routes are checked for vintage: the pin cannot be stale at its frozen
# version, but `version =` can ask for an older one, and the override is a
# local build with no guarantees at all.
.read_cell_polity_fraction <- function(polity_fraction_path, version = NULL) {
  path <- polity_fraction_path %||%
    Sys.getenv("WHEP_POLITY_FRACTION_PATH", "")
  if (!.has_path(path)) {
    # `alias` is a local because cli >= 3.4.0 reads a `{}` expression starting
    # with a dot as a style name: `{.val {.cell_polity_pin()}}` aborts with
    # "Invalid cli literal" instead of naming the pin (same trap as
    # `.download_natural_earth()`, whep#618).
    alias <- .cell_polity_pin()
    return(.checked_cell_polity(
      .read_cell_polity_pin(version),
      cli::format_inline("the {.val {alias}} pin")
    ))
  }
  if (!file.exists(path)) {
    cli::cli_abort("Cell-polity fraction table not found at {.file {path}}.")
  }
  .checked_cell_polity(
    nanoparquet::read_parquet(path),
    cli::format_inline("{.file {path}}")
  )
}

.cell_polity_pin <- function() "spatialize-cell-polity-fraction"

# Name both routes when the pin cannot be reached: a pins/board error on its own
# hides the fact that a local producer build is an equally valid answer.
.read_cell_polity_pin <- function(version) {
  alias <- .cell_polity_pin()
  tryCatch(
    whep_read_file(alias, version = version),
    error = function(e) {
      cli::cli_abort(
        c(
          "Could not read the pinned {.val {alias}} crosswalk.",
          i = "Either fetch the pin (network access required) or point
               {.envvar WHEP_POLITY_FRACTION_PATH} at a local parquet written
               by section 1b of
               {.file inst/scripts/prepare_spatialize_all.R}.",
          x = conditionMessage(e)
        ),
        call = NULL
      )
    }
  )
}

.checked_cell_polity <- function(raw, source) {
  raw <- tibble::as_tibble(raw)
  .check_cell_polity_vintage(raw, source)
  raw
}

# Each crop's harvested cropland hectares per polity-year (grassland
# excluded), the shared numerator of both the area-share and the Coello
# rate-weighted share. Always grouped natively on (year, polity_code).
.n_crop_area_ha <- function(primary_prod) {
  .crop_alloc_table_years(primary_prod)
  grass <- c(3000L, 3002L, 3003L)
  yr <- if (is.integer(primary_prod$year)) {
    primary_prod$year
  } else {
    as.integer(primary_prod$year)
  }
  ic <- primary_prod$item_cbs_code
  val <- primary_prod$value
  keep <- !is.na(primary_prod$unit) &
    primary_prod$unit == "ha" &
    !is.na(ic) &
    !(ic %in% grass) &
    is.finite(val) &
    val > 0
  if (!any(keep)) {
    return(
      tibble::tibble(
        year = integer(),
        polity_code = primary_prod$polity_code[0L],
        item_cbs_code = ic[0L],
        area_ha = double()
      ) |>
        whep_carry_access(primary_prod)
    )
  }
  dt <- data.table::setDT(list(
    year = yr[keep],
    polity_code = primary_prod$polity_code[keep],
    item_cbs_code = ic[keep],
    area_ha = as.numeric(val[keep])
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "area_ha"
  ]
  .nbsp_dt_to_tibble(agg) |>
    whep_carry_access(primary_prod)
}

# Each crop's share of national harvested cropland area per polity-year
# (grassland excluded). Computes natively on (year, polity_code) and resolves
# legacy `area_code` inputs only at Boundary 1.
.n_crop_area_shares <- function(primary_prod) {
  boundary <- .n_boundary_enter(primary_prod)
  ha <- .n_crop_area_ha(boundary$data)
  if (nrow(ha) == 0L) {
    out <- tibble::tibble(
      year = integer(),
      polity_code = ha$polity_code[0L],
      item_cbs_code = ha$item_cbs_code[0L],
      area_share = double()
    )
    return(
      .n_boundary_exit(out, boundary) |>
        whep_carry_access(primary_prod)
    )
  }
  dt <- data.table::setDT(list(
    year = ha$year,
    polity_code = ha$polity_code,
    area_ha = ha$area_ha
  ))
  tot <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = "area_ha"
  ]
  idx <- tot[dt, on = c("year", "polity_code"), which = TRUE]
  out <- tibble::tibble(
    year = ha$year,
    polity_code = ha$polity_code,
    item_cbs_code = ha$item_cbs_code,
    area_share = ha$area_ha / tot$area_ha[idx]
  )
  .n_boundary_exit(out, boundary) |>
    whep_carry_access(primary_prod)
}

# Rate-weighted crop share of the national synthetic-N total: each crop's
# Coello application rate (kg N/ha) times its harvested area, normalised
# within (year, polity_code) so shares sum to 1 and the FAOSTAT national total
# is conserved (decision 3). Polity-years with no Coello coverage fall back to
# plain harvested-area shares; the choice is stamped in method_synthetic, never
# a silent fallback (multi-method contract).
.n_crop_rate_shares <- function(primary_prod, coello_rates) {
  boundary <- .n_boundary_enter(primary_prod)
  area_ha <- .n_crop_area_ha(boundary$data)
  rates <- .n_prepare_coello_rates(coello_rates, unique(area_ha$year))
  out <- area_ha |>
    dplyr::left_join(
      rates,
      by = c("year", "polity_code", "item_cbs_code")
    ) |>
    .n_rate_shares_resolve()
  .n_boundary_exit(out, boundary) |>
    whep_carry_access(primary_prod, coello_rates)
}

# Resolve the joined area+rate table into normalised shares natively on
# (year, polity_code). Within a polity-year that has ANY Coello rate, crops
# missing a rate are imputed the polity-year mean rate so every cropland crop
# still receives a share; polity-years with no coverage use area weights.
.n_rate_shares_resolve <- function(joined) {
  .nbsp_rate_shares_dt(joined)
}

.nbsp_rate_shares_dt <- function(joined) {
  if (nrow(joined) == 0L) {
    return(
      tibble::tibble(
        year = joined$year[0L],
        polity_code = joined$polity_code[0L],
        item_cbs_code = joined$item_cbs_code[0L],
        area_share = double(),
        method_synthetic = character()
      ) |>
        whep_carry_access(joined)
    )
  }
  kg <- as.numeric(joined$kg_n_ha)
  area <- as.numeric(joined$area_ha)
  obs <- is.finite(kg) & kg >= 0
  dt <- data.table::setDT(list(
    year = joined$year,
    polity_code = joined$polity_code,
    obs_pos = as.integer(obs & kg > 0),
    obs_cnt = as.integer(obs),
    obs_val = data.table::fifelse(obs, kg, 0)
  ))
  g1 <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = c("obs_pos", "obs_cnt", "obs_val")
  ]
  g1_cov <- g1$obs_pos > 0L
  g1_mean <- data.table::fifelse(
    g1$obs_cnt > 0L,
    g1$obs_val / g1$obs_cnt,
    NaN
  )
  idx <- g1[dt, on = c("year", "polity_code"), which = TRUE]
  covered <- g1_cov[idx]
  rate <- data.table::fifelse(obs, kg, g1_mean[idx])
  weight <- data.table::fifelse(covered, rate * area, area)
  dt2 <- data.table::setDT(list(
    year = joined$year,
    polity_code = joined$polity_code,
    weight = weight
  ))
  g2 <- dt2[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = "weight"
  ]
  tibble::tibble(
    year = joined$year,
    polity_code = joined$polity_code,
    item_cbs_code = joined$item_cbs_code,
    area_share = weight / g2$weight[idx],
    method_synthetic = data.table::fifelse(covered, "coello", "area_share")
  ) |>
    whep_carry_access(joined)
}

# Shared synthetic-N crop-share origin for both the build_n_inputs() and
# build_crop_soil_n2o_extension() synthetic paths: default "coello"
# (rate-weighted, FAOSTAT-conserving) or "area_share" (harvested-area only).
# Selecting one origin here is what stops the two consumers from diverging
# (fix at origin, decision 3).
.n_synthetic_crop_shares <- function(
  primary_prod,
  method = c("coello", "area_share"),
  coello_rates = NULL
) {
  method <- rlang::arg_match(method)
  if (method == "area_share") {
    return(
      .n_crop_area_shares(primary_prod) |>
        dplyr::mutate(method_synthetic = "area_share") |>
        whep_carry_access(primary_prod)
    )
  }
  coello_rates <- coello_rates %||% whep::coello_synthetic_n
  .n_crop_rate_shares(primary_prod, coello_rates) |>
    whep_carry_access(primary_prod, coello_rates)
}

# Polity-total N (one fert_type) x crop-area-share -> polity x crop N,
# computed natively on (year, polity_code).
.n_polity_crop_totals <- function(country_totals, crop_shares) {
  .crop_alloc_table_years(country_totals)
  .crop_alloc_table_years(crop_shares)
  totals_in <- country_totals
  shares_in <- crop_shares
  if (any(is.infinite(country_totals$n_t))) {
    cli::cli_abort(
      "{.field country_totals$n_t} must not contain infinite values.",
      class = "whep_invalid_n_total"
    )
  }
  if (any(is.infinite(crop_shares$area_share))) {
    cli::cli_abort(
      "{.field crop_shares$area_share} must not contain infinite values.",
      class = "whep_invalid_area_share"
    )
  }
  # A total of zero has nothing to spread, so a polity with no crop-area share
  # and no nitrogen is not a spatialization failure -- it is a polity that used
  # no fertiliser that year. Rows that do carry nitrogen and have no support
  # are still an error: that would silently lose mass (#446).
  country_totals <- country_totals |>
    dplyr::select("year", "polity_code", "n_t") |>
    dplyr::mutate(year = as.integer(.data$year)) |>
    dplyr::filter(!is.na(.data$n_t), .data$n_t > 0)
  crop_shares <- crop_shares |>
    dplyr::select("year", "polity_code", "item_cbs_code", "area_share") |>
    dplyr::mutate(year = as.integer(.data$year))
  missing_support <- country_totals |>
    dplyr::anti_join(
      dplyr::distinct(crop_shares, .data$year, .data$polity_code),
      by = c("year", "polity_code")
    )
  if (nrow(missing_support) > 0L) {
    cli::cli_abort(c(
      paste0(
        "Cannot allocate {nrow(missing_support)} polity N total{?s}: ",
        "no crop-area shares are available."
      ),
      i = paste0(
        "Affected year/polity_code pairs: ",
        "{unique(paste(missing_support$year, ",
        "missing_support$polity_code, sep = '/'))}."
      )
    ))
  }
  out <- crop_shares |>
    dplyr::inner_join(
      country_totals,
      by = c("year", "polity_code"),
      relationship = "many-to-one"
    ) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      n_t = .data$n_t * .data$area_share
    )
  .n_as_clean_tibble(out, totals_in, shares_in)
}

# Distribute each polity-crop N total across grid cells natively on
# (year, polity_code) by the crop allocation the soil carbon inputs place the
# same crop by (R/crop_allocation.R, whep#1002): the cell's share of the
# polity-crop's placed area, or the polity's cropland fallback when unplaced.
.n_grid_totals <- function(
  polity_crop,
  allocation,
  primary_prod,
  component_policy,
  key
) {
  item_prod_codes <- .n_item_prod_codes(unique(polity_crop$item_cbs_code))
  audit <- .crop_component_audit(
    allocation,
    primary_prod,
    item_prod_codes,
    polity_crop
  )
  component_stamp <- .crop_component_check(audit, component_policy)
  pattern_weights <- .nbsp_allocation_cbs(allocation, item_prod_codes) |>
    .n_as_polity_code()
  cropland_weights <- allocation$fallback |>
    .n_as_polity_code() |>
    dplyr::rename(cropland_share = "cropland_weight")
  matched <- .n_grid_matched(polity_crop, pattern_weights, key)
  unmatched <- .n_grid_unmatched(
    polity_crop,
    pattern_weights,
    cropland_weights,
    key
  )
  out <- dplyr::bind_rows(matched, unmatched)
  out$method_crop_components <- rep(component_stamp, nrow(out))
  attr(out, "crop_component_coverage") <- audit
  whep_carry_access(out, polity_crop, allocation, primary_prod)
}

# Polity-crops that have crop-pattern weights: distribute by cell_share.
.n_grid_matched <- function(polity_crop, pattern_weights, key) {
  if (nrow(polity_crop) == 0L || nrow(pattern_weights) == 0L) {
    return(whep_carry_access(.n_empty_grid(), polity_crop, pattern_weights))
  }
  pc_dt <- data.table::setDT(list(
    year = polity_crop$year,
    polity_code = polity_crop$polity_code,
    item_cbs_code = polity_crop$item_cbs_code,
    n_t = polity_crop$n_t
  ))
  pw_dt <- data.table::setDT(list(
    year = pattern_weights$year,
    polity_code = pattern_weights$polity_code,
    item_cbs_code = pattern_weights$item_cbs_code,
    lon = pattern_weights$lon,
    lat = pattern_weights$lat,
    cell_share = pattern_weights$cell_share
  ))
  joined <- pw_dt[
    pc_dt,
    on = c("year", "polity_code", "item_cbs_code"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  n_out <- nrow(joined)
  tibble::tibble(
    lon = joined$lon,
    lat = joined$lat,
    polity_code = joined$polity_code,
    year = joined$year,
    item_cbs_code = joined$item_cbs_code,
    n_t = joined$n_t * joined$cell_share,
    method_polity_split = rep(key, n_out)
  ) |>
    whep_carry_access(polity_crop, pattern_weights)
}

# Polity-crops absent from the crop-pattern weights: warn on the reallocated
# tonnage, then spread across the polity's cropland cells so no nitrogen is
# lost from the grid total.
.n_grid_unmatched <- function(
  polity_crop,
  pattern_weights,
  cropland_weights,
  key
) {
  if (nrow(polity_crop) == 0L) {
    return(whep_carry_access(
      .n_empty_grid(),
      polity_crop,
      pattern_weights,
      cropland_weights
    ))
  }
  if (nrow(pattern_weights) == 0L) {
    unmatched <- polity_crop
  } else {
    pc_dt <- data.table::setDT(list(
      year = polity_crop$year,
      polity_code = polity_crop$polity_code,
      item_cbs_code = polity_crop$item_cbs_code
    ))
    pw_dt <- unique(data.table::setDT(list(
      year = pattern_weights$year,
      polity_code = pattern_weights$polity_code,
      item_cbs_code = pattern_weights$item_cbs_code
    )))
    hit <- pw_dt[
      pc_dt,
      on = c("year", "polity_code", "item_cbs_code"),
      which = TRUE
    ]
    unmatched <- polity_crop[is.na(hit), , drop = FALSE]
  }
  if (nrow(unmatched) == 0L) {
    return(whep_carry_access(
      .n_empty_grid(),
      polity_crop,
      pattern_weights,
      cropland_weights
    ))
  }
  if (nrow(cropland_weights) == 0L) {
    missing_support <- unmatched
  } else {
    um_dt <- data.table::setDT(list(
      year = unmatched$year,
      polity_code = unmatched$polity_code
    ))
    cw_u <- unique(data.table::setDT(list(
      year = cropland_weights$year,
      polity_code = cropland_weights$polity_code
    )))
    hit_cw <- cw_u[um_dt, on = c("year", "polity_code"), which = TRUE]
    missing_support <- unmatched[is.na(hit_cw), , drop = FALSE]
  }
  if (nrow(missing_support) > 0L) {
    cli::cli_abort(c(
      paste0(
        "Cannot spatialize {nrow(missing_support)} polity-crop total{?s}: ",
        "no positive cropland cells are available."
      ),
      i = paste0(
        "Affected year/polity_code pairs: ",
        "{unique(paste(missing_support$year, ",
        "missing_support$polity_code, sep = '/'))}."
      )
    ))
  }
  .n_warn_unmatched(unmatched)
  um_join <- data.table::setDT(list(
    year = unmatched$year,
    polity_code = unmatched$polity_code,
    item_cbs_code = unmatched$item_cbs_code,
    n_t = unmatched$n_t
  ))
  cw_dt <- data.table::setDT(list(
    year = cropland_weights$year,
    polity_code = cropland_weights$polity_code,
    lon = cropland_weights$lon,
    lat = cropland_weights$lat,
    cropland_share = cropland_weights$cropland_share
  ))
  joined <- cw_dt[
    um_join,
    on = c("year", "polity_code"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  n_out <- nrow(joined)
  tibble::tibble(
    lon = joined$lon,
    lat = joined$lat,
    polity_code = joined$polity_code,
    year = joined$year,
    item_cbs_code = joined$item_cbs_code,
    n_t = joined$n_t * joined$cropland_share,
    method_polity_split = rep(key, n_out)
  ) |>
    whep_carry_access(polity_crop, pattern_weights, cropland_weights)
}

# The cell support the crop allocation is built on: the polity's share of
# each cell under the resolved split key, as the engine's `cell_area_frac`.
.n_allocation_support <- function(cell_polity) {
  if (rlang::has_name(cell_polity, "polity_code")) {
    return(dplyr::transmute(
      cell_polity,
      lon = .data$lon,
      lat = .data$lat,
      polity_code = as.character(.data$polity_code),
      cell_area_frac = .data$cell_frac
    ))
  }
  dplyr::transmute(
    cell_polity,
    lon = .data$lon,
    lat = .data$lat,
    area_code = as.integer(.data$area_code),
    cell_area_frac = .data$cell_frac
  )
}

# A zero-row tibble with the native polity-keyed grid output schema.
.n_empty_grid <- function() {
  tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    year = integer(),
    item_cbs_code = integer(),
    n_t = numeric(),
    method_polity_split = character()
  )
}

# Warn that some crops' nitrogen was spread over the polity's cropland because
# the crop allocation places no cell of them in the polity.
.n_warn_unmatched <- function(unmatched) {
  n_unmatched <- nrow(unmatched)
  cli::cli_warn(c(
    "!" = "{n_unmatched} polity-crop total{?s}
           ({round(sum(unmatched$n_t), 3)} t N) had no cells in the crop
           allocation; spreading {cli::qty(n_unmatched)}{?it/them} over the
           polity's cropland cells.",
    "i" = "Affected item_cbs_code{?s}: {as.character(sort(unique(unmatched$item_cbs_code)))}."
  ))
}

# item_cbs_code -> item_prod_code lookup (the same crosswalk used by
# build_crop_land_extension()), restricted to the requested codes.
.n_item_prod_codes <- function(item_cbs_codes) {
  ip <- .as_integer_quiet(whep::items_prod_full$item_prod_code)
  ic <- .as_integer_quiet(whep::items_prod_full$item_cbs_code)
  keep <- (ic %in% item_cbs_codes) & !is.na(ip)
  if (!any(keep)) {
    return(tibble::tibble(
      item_prod_code = integer(),
      item_cbs_code = integer()
    ))
  }
  dt <- unique(data.table::setDT(list(
    item_prod_code = ip[keep],
    item_cbs_code = ic[keep]
  )))
  .nbsp_dt_to_tibble(dt)
}

# Per-cell total cropland hectares = type_ha summed over luh2_type, for the
# requested years (read by inst/scripts/measure_synthetic_spatialization.R).
.n_cropland_ha <- function(data, years) {
  .n_read_type_cropland(data$type_cropland, years) |>
    dplyr::summarise(
      type_ha = sum(.data$type_ha, na.rm = TRUE),
      .by = c(lon, lat, year)
    )
}

# Read type_cropland.parquet, filtering to the requested years immediately
# after reading (before any join), so a single-year query stays fast against
# the ~27.5M-row real file.
.n_read_type_cropland <- function(type_cropland, years) {
  raw <- type_cropland %||% .n_read_grid_input("type_cropland", years)
  .check_columns(
    raw,
    c("lon", "lat", "year", "luh2_type", "type_ha"),
    "type_cropland"
  )
  dplyr::filter(tibble::as_tibble(raw), .data$year %in% years)
}

# Read a WHEP-built gridded surface: the parquet its env var names when set,
# else the pin run_spatialize() and the soil carbon chain read. These surfaces
# are built by inst/scripts/prepare_spatialize_all.R, so per AGENTS.md ("Where
# input data comes from") the pin is the source and the env var only an
# override, the order build_cell_polity() resolves the polity fraction in
# (whep#694). Reading the env var alone kept each machine on whatever vintage
# its local file held, so a pin bump never reached the N balance (whep#1475).
# `years` is pushed into the pin read; the caller still filters, because the
# override path reads the whole file. Every returned tibble carries its
# provenance on `attr(x, "whep_surface_source")` (`pin:<alias>@<version>` or
# `override:<path>`), and local overrides warn and check vocabulary drift
# against `reference_items` or an offline cached pin copy (whep#1539).
.n_read_grid_input <- function(
  input,
  years = NULL,
  reference_items = NULL,
  vocab_col = NULL
) {
  env_vars <- .n_grid_input_env_vars()
  input <- rlang::arg_match(input, names(env_vars))
  env_var <- env_vars[[input]]
  alias <- .spatial_input_aliases()[[input]]
  pin_version <- .n_grid_pin_version(alias)
  path <- Sys.getenv(env_var)
  if (.has_path(path)) {
    raw <- .n_read_parquet_env(env_var)
    .n_warn_override_active(
      env_var = env_var,
      path = path,
      alias = alias,
      pin_version = pin_version
    )
    col <- vocab_col %||% .n_grid_input_vocab_col(input)
    ref <- reference_items %||% .n_cached_pin_vocab(alias, pin_version, col)
    .n_check_override_vocab(
      override = raw,
      reference_items = ref,
      vocab_col = col,
      env_var = env_var,
      path = path,
      alias = alias
    )
    return(.n_stamp_surface_source(
      raw,
      .n_surface_source_label("override", path)
    ))
  }
  out <- tryCatch(
    whep_read_file(alias, years = years),
    error = function(e) {
      cli::cli_abort(
        c(
          "Could not read the {.val {alias}} pin.",
          i = "Pass it via {.arg data}, or set {.envvar {env_var}} to a local
               parquet."
        ),
        parent = e
      )
    }
  )
  .n_stamp_surface_source(
    out,
    .n_surface_source_label("pin", alias, pin_version)
  )
}

.n_grid_input_env_vars <- function() {
  c(
    type_cropland = "WHEP_TYPE_CROPLAND_PATH",
    gridded_pasture = "WHEP_GRIDDED_PASTURE_PATH"
  )
}

.n_grid_pin_version <- function(alias) {
  reg <- .whep_registry()
  idx <- match(alias, reg$alias)
  if (is.na(idx)) {
    return(NA_character_)
  }
  ver <- as.character(reg$version[[idx]])
  if (is.na(ver) || !nzchar(ver)) NA_character_ else ver
}

.n_surface_source_label <- function(kind, name, version = NULL) {
  if (identical(kind, "override")) {
    return(paste0("override:", name))
  }
  if (identical(kind, "pin")) {
    if (!is.null(version) && !is.na(version) && nzchar(version)) {
      return(paste0("pin:", name, "@", version))
    }
    return(paste0("pin:", name))
  }
  as.character(kind)
}

.n_stamp_surface_source <- function(x, source) {
  attr(x, "whep_surface_source") <- source
  x
}

.n_grid_input_vocab_col <- function(input) {
  cols <- c(
    type_cropland = "luh2_type",
    crop_patterns = "item_prod_code"
  )
  if (input %in% names(cols)) cols[[input]] else NULL
}

.n_sort_vocab <- function(x) {
  vals <- unique(as.character(stats::na.omit(x)))
  if (length(vals) <= 1L) {
    return(vals)
  }
  nums <- suppressWarnings(as.numeric(vals))
  if (all(!is.na(nums))) {
    return(vals[order(nums, vals)])
  }
  sort(vals)
}

.n_cached_pin_parquet <- function(alias, version = NULL) {
  reg <- .whep_registry()
  idx <- match(alias, reg$alias)
  if (is.na(idx)) {
    return(NULL)
  }
  file_info <- reg[idx, , drop = FALSE]
  ver <- version %||% file_info$version[[1L]]
  if (!is.null(ver) && (is.na(ver) || !nzchar(ver))) {
    ver <- NULL
  }
  cache_dir <- tryCatch(
    .find_cache_dir(file_info, alias, ver),
    error = function(e) NULL
  )
  if (is.null(cache_dir)) {
    return(NULL)
  }
  files <- list.files(
    cache_dir,
    pattern = "\\.parquet$",
    full.names = TRUE
  )
  if (length(files) == 0L) NULL else files[[1L]]
}

.n_cached_pin_vocab <- function(alias, version = NULL, vocab_col = NULL) {
  if (is.null(vocab_col)) {
    return(NULL)
  }
  pq <- .n_cached_pin_parquet(alias, version)
  if (is.null(pq) || !file.exists(pq)) {
    return(NULL)
  }
  tryCatch(
    {
      tbl <- nanoparquet::read_parquet(pq, col_select = vocab_col)
      .n_sort_vocab(tbl[[vocab_col]])
    },
    error = function(e) NULL
  )
}

.n_warn_override_active <- function(env_var, path, alias, pin_version) {
  pin_label <- .n_surface_source_label("pin", alias, pin_version)
  cli::cli_warn(
    c(
      "!" = "Using local override {.envvar {env_var}} ({.file {path}}) instead
             of {.val {pin_label}}.",
      "i" = "An override bypasses the frozen pin vintage (whep#1539). Unset
             {.envvar {env_var}} to read the pinned surface."
    ),
    class = "whep_override_surface_active",
    env_var = env_var,
    path = path,
    alias = alias,
    pin_version = pin_version
  )
  invisible(NULL)
}

.n_check_override_vocab <- function(
  override,
  reference_items,
  vocab_col,
  env_var,
  path,
  alias
) {
  if (is.null(reference_items) || is.null(vocab_col)) {
    return(invisible(NULL))
  }
  ref <- .n_sort_vocab(reference_items)
  if (length(ref) == 0L) {
    return(invisible(NULL))
  }
  obs <- if (rlang::has_name(override, vocab_col)) {
    .n_sort_vocab(override[[vocab_col]])
  } else {
    character()
  }
  missing <- .n_sort_vocab(setdiff(ref, obs))
  extra <- .n_sort_vocab(setdiff(obs, ref))
  if (length(missing) == 0L && length(extra) == 0L) {
    return(invisible(NULL))
  }
  bullets <- c(
    "!" = "Local override {.envvar {env_var}} ({.file {path}}) differs from
           the {.val {alias}} pin vocabulary in {.field {vocab_col}}."
  )
  if (length(missing) > 0L) {
    bullets <- c(
      bullets,
      x = "{length(missing)} item{?s} present in pin but missing from override:
           {.val {missing}}."
    )
  }
  if (length(extra) > 0L) {
    bullets <- c(
      bullets,
      i = "{length(extra)} item{?s} present in override but absent from pin:
           {.val {extra}}."
    )
  }
  bullets <- c(
    bullets,
    i = "Items absent from an override receive zero area while cropland totals
         still reconcile (whep#1539). Unset {.envvar {env_var}} or rebuild the
         local parquet against the current pin."
  )
  cli::cli_warn(
    bullets,
    class = "whep_override_vocab_drift",
    env_var = env_var,
    path = path,
    alias = alias,
    vocab_col = vocab_col,
    missing = missing,
    extra = extra
  )
  invisible(list(missing = missing, extra = extra))
}

# Read a parquet path from an env var, aborting with the env var name if
# unset (never hardcode the real local path).
.n_read_parquet_env <- function(env_var) {
  path <- Sys.getenv(env_var)
  if (!.has_path(path)) {
    cli::cli_abort(c(
      "No {env_var} input available.",
      i = "Pass it via {.arg data}, or set {.envvar {env_var}}."
    ))
  }
  nanoparquet::read_parquet(path) |> tibble::as_tibble()
}

# Each cell's share of its polity's total LUH2 cropland area
# (crop-independent; read by inst/scripts/measure_synthetic_spatialization.R).
# Computes shares natively on (year, polity_code) and resolves legacy
# `area_code` cell supports only at Boundary 1.
.n_cropland_cell_weights <- function(cropland_ha, cell_polity) {
  legacy <- .n_is_legacy_area_table(cell_polity)
  joined <- cropland_ha |>
    dplyr::inner_join(
      dplyr::select(
        cell_polity,
        "lon",
        "lat",
        dplyr::any_of(c("polity_code", "reporting_polity_code", "area_code")),
        "cell_frac"
      ),
      by = c("lon", "lat"),
      relationship = "many-to-many"
    )
  boundary <- .n_boundary_enter(joined)
  bd <- boundary$data
  if (nrow(bd) == 0L) {
    out <- tibble::tibble(
      lon = bd$lon[0L],
      lat = bd$lat[0L],
      polity_code = bd$polity_code[0L],
      year = bd$year[0L],
      cropland_share = double()
    )
    out <- if (legacy) .n_boundary_exit(out, boundary) else out
    return(whep_carry_access(out, cropland_ha, cell_polity))
  }
  w_ha <- as.numeric(bd$type_ha) * as.numeric(bd$cell_frac)
  dt <- data.table::setDT(list(
    year = bd$year,
    polity_code = bd$polity_code,
    w_ha = w_ha
  ))
  tot <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = "w_ha"
  ]
  idx <- tot[dt, on = c("year", "polity_code"), which = TRUE]
  g_ha <- tot$w_ha[idx]
  keep <- !is.na(g_ha) & g_ha > 0
  out <- tibble::tibble(
    lon = bd$lon[keep],
    lat = bd$lat[keep],
    polity_code = bd$polity_code[keep],
    year = bd$year[keep],
    cropland_share = w_ha[keep] / g_ha[keep]
  )
  out <- if (legacy) .n_boundary_exit(out, boundary) else out
  whep_carry_access(out, cropland_ha, cell_polity)
}

# Synthetic fertiliser of polities with no cropland cell (whep#1196).
#
# `supported` holds the (year, polity_code) (or legacy area_code) polities the
# grid step can spread nitrogen onto. Internal uncelled detection runs natively
# on (year, polity_code); legacy `area_code` callers are adapted at Boundary 1
# and restored at Boundary 2.
.n_drop_uncelled_fertilizer <- function(
  fertilizer,
  supported,
  action = c("drop", "abort")
) {
  action <- rlang::arg_match(action)
  removed <- .n_uncelled_fertilizer(fertilizer, supported) |>
    whep_carry_access(fertilizer, supported)
  if (nrow(removed) == 0L) {
    return(list(fertilizer = fertilizer, removed = removed))
  }
  if (action == "abort") {
    .abort_uncelled_fertilizer(removed)
  }
  removed$method_unsupported_fertilizer <- action
  list(
    fertilizer = .n_drop_fertilizer_rows(fertilizer, removed),
    removed = whep_carry_access(removed, fertilizer, supported)
  )
}

.n_drop_fertilizer_rows <- function(fertilizer, removed) {
  if (nrow(fertilizer) == 0L || nrow(removed) == 0L) {
    return(fertilizer)
  }
  yr_col <- if (rlang::has_name(fertilizer, "year")) "year" else "Year"
  fert_yr <- as.integer(fertilizer[[yr_col]])
  if (rlang::has_name(fertilizer, "polity_code")) {
    drop_keys <- paste(
      as.integer(removed$year),
      as.character(removed$polity_code)
    )
    fert_pol <- as.character(fertilizer$polity_code)
    keep <- is.na(fert_yr) |
      is.na(fert_pol) |
      !(paste(fert_yr, fert_pol) %in% drop_keys)
    return(whep_carry_access(fertilizer[keep, , drop = FALSE], fertilizer))
  }
  fert_ac <- as.integer(fertilizer[["Area Code"]])
  if (rlang::has_name(removed, "polity_code")) {
    pairs <- unique(tibble::tibble(year = fert_yr, area_code = fert_ac))
    pairs <- pairs[
      !is.na(pairs$year) & !is.na(pairs$area_code),
      ,
      drop = FALSE
    ]
    if (nrow(pairs) == 0L) {
      return(fertilizer)
    }
    resolved <- add_polity_code(
      pairs,
      code_column = "area_code",
      year_column = "year"
    )
    drop_pol <- paste(
      as.integer(removed$year),
      as.character(removed$polity_code)
    )
    hit <- !is.na(resolved$polity_code) &
      paste(resolved$year, resolved$polity_code) %in% drop_pol
    drop_keys <- paste(resolved$year[hit], resolved$area_code[hit])
  } else {
    cw <- .polity_crosswalk() |>
      tibble::as_tibble() |>
      dplyr::transmute(
        raw = as.integer(.data$area_code),
        polity = as.integer(.data$polity_area_code)
      ) |>
      dplyr::distinct()
    rem_yr <- as.integer(removed$year)
    rem_ac <- as.integer(removed$area_code)
    rem_tbl <- tibble::tibble(year = rem_yr, polity = rem_ac) |>
      dplyr::left_join(cw, by = "polity", relationship = "many-to-many")
    raw_ac <- dplyr::coalesce(rem_tbl$raw, rem_tbl$polity)
    drop_keys <- unique(c(
      paste(rem_yr, rem_ac),
      paste(rem_tbl$year, raw_ac)
    ))
  }
  keep <- is.na(fert_yr) |
    is.na(fert_ac) |
    !(paste(fert_yr, fert_ac) %in% drop_keys)
  whep_carry_access(fertilizer[keep, , drop = FALSE], fertilizer)
}

# Per year and polity: the synthetic N (t) with no supporting cell, and its
# share of that year's global synthetic N. Internal comparison runs natively on
# (year, polity_code).
.n_uncelled_fertilizer <- function(fertilizer, supported) {
  legacy <- .n_is_legacy_area_table(supported)
  if (!legacy) {
    totals <- .synthetic_n_polity(fertilizer)
    sup_polity <- .ensure_polity_key(supported) |>
      dplyr::mutate(year = as.integer(.data$year))
    return(.n_uncelled_polity(totals, sup_polity))
  }
  totals_b <- .n_boundary_enter(.synthetic_n_country(fertilizer))
  sup_b <- .n_boundary_enter(supported)
  .n_uncelled_polity(totals_b$data, sup_b$data) |>
    .n_boundary_exit(totals_b)
}

.n_uncelled_polity <- function(totals, supported) {
  totals |>
    dplyr::mutate(
      global_synthetic_n_t = sum(.data$synthetic_n_t),
      .by = "year"
    ) |>
    dplyr::filter(.data$synthetic_n_t > 0) |>
    dplyr::anti_join(
      dplyr::distinct(supported, .data$year, .data$polity_code),
      by = c("year", "polity_code")
    ) |>
    dplyr::mutate(
      share_of_global = .data$synthetic_n_t / .data$global_synthetic_n_t,
      method_unsupported_fertilizer = NA_character_
    ) |>
    dplyr::arrange(.data$year, dplyr::desc(.data$synthetic_n_t)) |>
    dplyr::select(
      "year",
      "polity_code",
      "synthetic_n_t",
      "global_synthetic_n_t",
      "share_of_global",
      "method_unsupported_fertilizer"
    )
}

# The raw FAOSTAT `Area Code`s that re-key onto the given numeric codes,
# retained for legacy FAOSTAT raw-row filtering (e.g. n_balance_manure_faostat).
.polity_raw_area_codes <- function(polity_codes) {
  bridge <- .polity_crosswalk() |>
    tibble::as_tibble() |>
    dplyr::transmute(
      raw = as.integer(.data$area_code),
      polity = as.integer(.data$polity_area_code)
    )
  bridge$raw[bridge$polity %in% polity_codes]
}

.abort_uncelled_fertilizer <- function(removed) {
  by_year <- dplyr::summarise(
    removed,
    share = sum(.data$share_of_global),
    .by = "year"
  )
  worst <- by_year[which.max(by_year$share), ]
  key_col <- if (rlang::has_name(removed, "polity_code")) {
    "polity_code"
  } else {
    "area_code"
  }
  codes <- unique(removed[[key_col]])
  label <- if (key_col == "polity_code") "Polity codes" else "Area codes"
  cli::cli_abort(
    c(
      "{cli::qty(length(codes))}{length(codes)} polit{?y/ies} report{?s/}
       synthetic N but ha{?s/ve} no cropland cell to spread it on.",
      i = "Worst year {worst$year}: {signif(100 * worst$share, 3)}% of that
           year's global synthetic N.",
      i = "{label}: {codes}.",
      i = "Choose {.val drop} to remove it and record the removal."
    ),
    class = "whep_uncelled_fertilizer"
  )
}

# ---- Polity-native N spatialization & Boundary-1 adapters ------------------

.n_is_legacy_area_table <- function(tbl) {
  rlang::has_name(tbl, "area_code") && !rlang::has_name(tbl, "polity_code")
}

.n_resolve_polity_key <- function(tbl) {
  if (.n_is_legacy_area_table(tbl)) {
    # Legacy callers may carry reporting_polity_code metadata alongside
    # area_code; resolve all legacy tables through the same (area_code, year)
    # crosswalk path so cross-table keys never disagree.
    clean <- dplyr::select(tbl, -dplyr::any_of("reporting_polity_code"))
    out <- .ensure_polity_key(clean)
    missing <- is.na(out$polity_code) & !is.na(out$area_code)
    if (any(missing)) {
      out$polity_code[missing] <- paste0(
        "UNMAPPED_AREA_",
        as.integer(out$area_code[missing])
      )
    }
    return(out)
  }
  .ensure_polity_key(tbl)
}

.n_boundary_enter <- function(tbl) {
  .crop_alloc_table_years(tbl)
  legacy <- .n_is_legacy_area_table(tbl)
  resolved <- .n_resolve_polity_key(tbl) |>
    dplyr::mutate(year = as.integer(.data$year))
  area_map <- if (legacy) {
    dplyr::distinct(resolved, .data$year, .data$polity_code, .data$area_code)
  } else {
    NULL
  }
  data <- if (legacy) {
    resolved |>
      dplyr::relocate("polity_code", .before = "area_code") |>
      dplyr::select(-"area_code")
  } else {
    dplyr::select(resolved, -dplyr::any_of("area_code"))
  }
  list(data = data, legacy = legacy, map = area_map)
}

.n_boundary_exit <- function(out, boundary) {
  if (!isTRUE(boundary$legacy)) {
    return(out)
  }
  attrs <- attributes(out)
  keep_attrs <- attrs[setdiff(
    names(attrs),
    c("names", "row.names", "class")
  )]
  col_order <- names(out)
  col_order[col_order == "polity_code"] <- "area_code"
  restored <- out |>
    dplyr::left_join(
      boundary$map,
      by = c("year", "polity_code"),
      relationship = "many-to-one"
    ) |>
    dplyr::select(-"polity_code") |>
    dplyr::select(dplyr::all_of(col_order))
  if (length(keep_attrs) > 0L) {
    attributes(restored) <- c(attributes(restored), keep_attrs)
  }
  restored
}

.n_prepare_coello_rates <- function(coello_rates, years) {
  yrs <- as.integer(years)
  yr_vec <- if (is.integer(coello_rates$year)) {
    coello_rates$year
  } else {
    as.integer(coello_rates$year)
  }
  keep <- yr_vec %in% yrs
  if (!any(keep)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      kg_n_ha = numeric()
    ))
  }
  rates <- tibble::as_tibble(coello_rates[keep, , drop = FALSE])
  rates$year <- yr_vec[keep]
  .n_resolve_polity_key(rates) |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::select("year", "polity_code", "item_cbs_code", "kg_n_ha")
}

.n_prepare_grid_allocation <- function(
  years,
  cell_support,
  data,
  key,
  is_polity
) {
  if (is_polity) {
    return(.n_polity_allocation(years, cell_support, data, key))
  }
  if (length(years) == 0L && is.null(data$crop_allocation)) {
    .crop_alloc_legacy_check(data$gridded_crops)
    return(.nbsp_empty_gridded_alloc(key))
  }
  allocation <- .crop_allocation(
    years,
    .n_allocation_support(cell_support),
    data,
    share = key
  )
  .crop_alloc_require_legacy(allocation$weights)
  .n_allocation_to_polity(allocation)
}

.n_table_to_polity <- function(tbl) {
  .n_resolve_polity_key(tbl) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      reporting_polity_code = .data$polity_code
    ) |>
    dplyr::select(-dplyr::any_of("area_code"))
}

.n_allocation_to_polity <- function(allocation) {
  list(
    weights = .n_table_to_polity(allocation$weights),
    fallback = .n_table_to_polity(allocation$fallback),
    share = allocation$share
  )
}

.n_primary_to_polity <- function(primary_prod) {
  if (is.null(primary_prod)) {
    return(NULL)
  }
  required <- c("year", "item_prod_code", "unit", "value")
  if (!all(rlang::has_name(primary_prod, required))) {
    return(primary_prod)
  }
  .crop_alloc_table_years(primary_prod)
  if (!.n_is_legacy_area_table(primary_prod)) {
    return(.ensure_polity_key(primary_prod))
  }
  .n_table_to_polity(primary_prod)
}

.n_check_polity_mode <- function(
  country_totals,
  crop_shares,
  cell_polity,
  resolution
) {
  has_totals <- rlang::has_name(country_totals, "polity_code")
  has_shares <- rlang::has_name(crop_shares, "polity_code")
  has_cell <- !is.null(cell_polity) &&
    rlang::has_name(cell_polity, "polity_code")
  if (!has_totals) {
    mixed_shares <- has_shares && !rlang::has_name(crop_shares, "area_code")
    mixed_cell <- resolution == "grid" &&
      has_cell &&
      !rlang::has_name(cell_polity, "area_code")
    if (mixed_shares || mixed_cell) {
      cli::cli_abort(
        "Mixed {.field polity_code} and {.field area_code} nitrogen inputs;
         key all inputs on {.field polity_code} or on {.field area_code}.",
        class = "whep_crop_allocation_identity"
      )
    }
    return(FALSE)
  }
  if (!has_shares || (resolution == "grid" && !has_cell)) {
    cli::cli_abort(
      "Polity-keyed nitrogen spatialization requires {.field polity_code} on
       {.arg country_totals}, {.arg crop_shares}, and {.arg cell_polity}.",
      class = "whep_crop_allocation_identity"
    )
  }
  tables <- list(country_totals, crop_shares)
  if (resolution == "grid") {
    tables <- c(tables, list(cell_polity))
  }
  purrr::walk(tables, function(tbl) {
    code <- tbl$polity_code
    if (
      !is.character(code) ||
        anyNA(code) ||
        any(!nzchar(trimws(unique(code))))
    ) {
      cli::cli_abort(
        "{.field polity_code} must contain nonmissing, nonempty strings.",
        class = "whep_crop_allocation_identity"
      )
    }
  })
  TRUE
}

.n_check_polity_key <- function(support) {
  key_cols <- c("lon", "lat", "polity_code", intersect("year", names(support)))
  code <- support$polity_code
  dup <- nrow(support) > 1L &&
    anyDuplicated(
      data.table::setDT(as.list(support)[key_cols]),
      by = key_cols
    ) >
      0L
  if (anyNA(code) || any(!nzchar(trimws(unique(code)))) || dup) {
    cli::cli_abort(
      "{.arg cell_polity} must hold one row per cell and {.field polity_code}.",
      class = "whep_crop_allocation_identity"
    )
  }
  invisible(NULL)
}

.n_polity_allocation <- function(years, cell_polity, data, key) {
  if (!is.null(data$crop_allocation)) {
    allocation <- .crop_allocation(years, cell_polity, data, share = key)
    if (!.crop_alloc_has_identity(allocation$weights)) {
      cli::cli_abort(
        "{.code data$crop_allocation} must carry {.field polity_code} or
         {.field reporting_polity_code} for polity-native spatialization.",
        class = "whep_crop_allocation_identity"
      )
    }
    return(allocation)
  }
  if (!is.null(data$gridded_crops)) {
    return(.n_gridded_crops_polity(data$gridded_crops, years, key))
  }
  cli::cli_abort(
    c(
      "Polity-native gridded nitrogen spatialization requires a
       {.field polity_code}-keyed crop allocation.",
      i = "Supply {.code data$crop_allocation} or {.code data$gridded_crops}
           keyed on {.field polity_code}."
    ),
    class = "whep_crop_allocation_identity"
  )
}

.n_gridded_crops_polity <- function(gridded_crops, years, key) {
  gridded_crops <- .ensure_polity_key(gridded_crops)
  .check_columns(
    gridded_crops,
    c(
      "lon",
      "lat",
      "polity_code",
      "item_prod_code",
      "year",
      "rainfed_ha",
      "irrigated_ha"
    ),
    "data$gridded_crops"
  )
  .crop_alloc_table_years(gridded_crops)
  yrs <- as.integer(years)
  yr_vec <- if (is.integer(gridded_crops$year)) {
    gridded_crops$year
  } else {
    as.integer(gridded_crops$year)
  }
  keep_yr <- yr_vec %in% yrs
  if (!any(keep_yr)) {
    return(.crop_allocation_check(
      .nbsp_empty_gridded_alloc(key),
      years,
      supplied = FALSE
    ))
  }
  if (!all(keep_yr)) {
    gridded_crops <- gridded_crops[keep_yr, , drop = FALSE]
    yr_vec <- yr_vec[keep_yr]
  }
  dt <- data.table::setDT(list(
    lon = round(gridded_crops$lon, 2),
    lat = round(gridded_crops$lat, 2),
    polity_code = gridded_crops$polity_code,
    item_prod_code = .as_integer_quiet(gridded_crops$item_prod_code),
    year = yr_vec,
    crop_area_ha = as.numeric(gridded_crops$rainfed_ha) +
      as.numeric(gridded_crops$irrigated_ha)
  ))
  placed <- dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "polity_code", "item_prod_code", "year"),
    .SDcols = "crop_area_ha"
  ]
  ok <- is.finite(placed$crop_area_ha) & placed$crop_area_ha > 0
  if (!all(ok)) {
    placed <- placed[ok]
  }
  if (nrow(placed) == 0L) {
    return(.crop_allocation_check(
      .nbsp_empty_gridded_alloc(key),
      years,
      supplied = FALSE
    ))
  }
  w_tot <- placed[,
    lapply(.SD, sum),
    by = c("polity_code", "item_prod_code", "year"),
    .SDcols = "crop_area_ha"
  ]
  w_idx <- w_tot[
    placed,
    on = c("polity_code", "item_prod_code", "year"),
    which = TRUE
  ]
  weights <- tibble::tibble(
    lon = placed$lon,
    lat = placed$lat,
    polity_code = placed$polity_code,
    item_prod_code = placed$item_prod_code,
    year = placed$year,
    crop_area_ha = placed$crop_area_ha,
    area_weight = placed$crop_area_ha / w_tot$crop_area_ha[w_idx]
  )
  fb_dt <- placed[,
    lapply(.SD, sum),
    by = c("lon", "lat", "polity_code", "year"),
    .SDcols = "crop_area_ha"
  ]
  fb_tot <- fb_dt[,
    lapply(.SD, sum),
    by = c("polity_code", "year"),
    .SDcols = "crop_area_ha"
  ]
  fb_idx <- fb_tot[fb_dt, on = c("polity_code", "year"), which = TRUE]
  fallback <- tibble::tibble(
    lon = fb_dt$lon,
    lat = fb_dt$lat,
    polity_code = fb_dt$polity_code,
    year = fb_dt$year,
    cropland_weight = fb_dt$crop_area_ha / fb_tot$crop_area_ha[fb_idx]
  )
  .crop_allocation_check(
    list(
      weights = whep_carry_access(weights, gridded_crops),
      fallback = whep_carry_access(fallback, gridded_crops),
      share = key
    ),
    years,
    supplied = FALSE
  )
}

.nbsp_empty_gridded_alloc <- function(key) {
  list(
    weights = tibble::tibble(
      lon = double(),
      lat = double(),
      polity_code = character(),
      item_prod_code = integer(),
      year = integer(),
      crop_area_ha = double(),
      area_weight = double()
    ),
    fallback = tibble::tibble(
      lon = double(),
      lat = double(),
      polity_code = character(),
      year = integer(),
      cropland_weight = double()
    ),
    share = key
  )
}

.nbsp_empty_alloc_cbs <- function(weights, geo, has_reporting) {
  out <- tibble::tibble(
    lon = double(),
    lat = double()
  )
  out[[geo]] <- weights[[geo]][0L]
  if (identical(geo, "polity_code") && has_reporting) {
    out$reporting_polity_code <- character()
  }
  out$year <- integer()
  out$item_cbs_code <- integer()
  out$cell_share <- double()
  out
}

.nbsp_allocation_cbs <- function(allocation, item_prod_codes) {
  has_reporting <- rlang::has_name(allocation$weights, "reporting_polity_code")
  weights <- .crop_alloc_identity(allocation$weights)
  geo <- .crop_alloc_key(weights)
  if (nrow(weights) == 0L || nrow(item_prod_codes) == 0L) {
    return(
      .nbsp_empty_alloc_cbs(weights, geo, has_reporting) |>
        whep_carry_access(allocation, item_prod_codes)
    )
  }
  w_prod <- weights$item_prod_code
  m_prod <- item_prod_codes$item_prod_code
  if (anyDuplicated(m_prod) == 0L) {
    idx <- match(w_prod, m_prod)
    ok <- !is.na(idx)
    if (!any(ok)) {
      return(
        .nbsp_empty_alloc_cbs(weights, geo, has_reporting) |>
          whep_carry_access(allocation, item_prod_codes)
      )
    }
    dt <- data.table::setDT(list(
      lon = weights$lon[ok],
      lat = weights$lat[ok],
      geo_val = weights[[geo]][ok],
      year = weights$year[ok],
      item_cbs_code = item_prod_codes$item_cbs_code[idx[ok]],
      ha = as.numeric(weights$crop_area_ha[ok])
    ))
  } else {
    w_dt <- data.table::setDT(list(
      lon = weights$lon,
      lat = weights$lat,
      geo_val = weights[[geo]],
      year = weights$year,
      item_prod_code = w_prod,
      ha = as.numeric(weights$crop_area_ha)
    ))
    m_dt <- data.table::setDT(list(
      item_prod_code = m_prod,
      item_cbs_code = item_prod_codes$item_cbs_code
    ))
    dt <- m_dt[
      w_dt,
      on = "item_prod_code",
      nomatch = NULL,
      allow.cartesian = TRUE
    ]
    if (nrow(dt) == 0L) {
      return(
        .nbsp_empty_alloc_cbs(weights, geo, has_reporting) |>
          whep_carry_access(allocation, item_prod_codes)
      )
    }
  }
  agg <- dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "geo_val", "year", "item_cbs_code"),
    .SDcols = "ha"
  ]
  keep <- is.finite(agg$ha) & agg$ha > 0
  if (!all(keep)) {
    agg <- agg[keep]
  }
  if (nrow(agg) == 0L) {
    return(
      .nbsp_empty_alloc_cbs(weights, geo, has_reporting) |>
        whep_carry_access(allocation, item_prod_codes)
    )
  }
  tot <- agg[,
    lapply(.SD, sum),
    by = c("geo_val", "year", "item_cbs_code"),
    .SDcols = "ha"
  ]
  t_idx <- tot[agg, on = c("geo_val", "year", "item_cbs_code"), which = TRUE]
  out <- tibble::tibble(
    lon = agg$lon,
    lat = agg$lat
  )
  out[[geo]] <- agg$geo_val
  if (identical(geo, "polity_code") && has_reporting) {
    out$reporting_polity_code <- agg$geo_val
  }
  out$year <- agg$year
  out$item_cbs_code <- agg$item_cbs_code
  out$cell_share <- agg$ha / tot$ha[t_idx]
  whep_carry_access(out, allocation, item_prod_codes)
}

.n_as_polity_code <- function(tbl) {
  if (!rlang::has_name(tbl, "polity_code")) {
    tbl$polity_code <- tbl$reporting_polity_code
  }
  tbl
}
