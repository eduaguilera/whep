# Allocation at a containment depth (whep#1000 T12 and T13), and the two
# level-0 support vintages (whep#1000 T39).
#
# THE KEY THIS FILE IS BUILT ON is the composite `(polity_code,
# level_polity_code)` (and legacy `(area_code, level_polity_code)` at the
# `geographic_key = "reporting_area"` boundary): the container's polity code
# plus the unit's polity code, `NA` at level 0. `allocate_level_crops()`'s
# roxygen states in full where it is carried, where the engine had to learn it,
# and the two places that keep the container key on purpose. Read that section
# before changing any grouping here or in `R/spatialize.R`.

#' Read the cell-to-polity country grid at a containment depth
#'
#' @description
#' The spatialization engines allocate a national total into the compartments
#' of a *country grid*: one row per physical 0.5-degree cell and territorial
#' unit, carrying that unit's share of the cell. `level = 0L` is today's grid,
#' one row per cell and reporting `area_code`. `level >= 1L` resolves the
#' polycell support one containment step deeper, so a cell held by a province
#' arrives as a province-keyed row instead of being folded into its country.
#'
#' Under `grid_vintage = "snapshot_2015"` level 0 is served by the unchanged
#' `.read_polycell_country_grid()` path, so such a run is bit-for-bit what it
#' was. Deeper levels bypass that path entirely -- in particular they never
#' reach `.carbon_support_to_area_code()`, whose fold is what deletes a
#' province.
#'
#' @section Which vintage of the support level 0 is read at:
#' The support is a table of cell-to-polity claims with validity intervals, so
#' "which polity holds this cell" has an answer per year. Two answers are
#' selectable and neither is ever a fallback for the other:
#'
#' \describe{
#'   \item{`"snapshot_2015"`}{One reference year, `.carbon_support_year()`,
#'     folded onto reporting `area_code`s -- the carbon path's DA-28 / whep#549
#'     choice that migrating the territorial EXTENT does not migrate the
#'     ATTRIBUTION. Every year of a run is allocated into the SAME present-day
#'     geography.}
#'   \item{`"year_aware"`}{The support in its own interval grain, keyed and
#'     folded per epoch, so `.filter_country_grid_year()` selects the polities
#'     valid in each simulation year -- the same treatment a granted depth
#'     gets. A cell held by a polity that has no reporting code in that year,
#'     or by no polity at all, is then absent for that year.}
#' }
#'
#' The two are different geographies, not two precisions of one, and the
#' difference is large before about 1990: on the `20260825T102349Z-1a0eb`
#' support the year-aware read covers 41,597 cells and 7,942 Mha of land at
#' 1851 against the snapshot's 66,709 cells and 12,926 Mha. Of that year's
#' LUH2 cropland, 41.6% is taken away from the country the snapshot gives it
#' to and 21.5% is given to a country the snapshot does not -- the two
#' directions are reported separately, because a metric that scores only the
#' losses cannot see a share that absorbs one country's land into another.
#' 101.8 Mha of the loss falls in cells no polity claims in 1851 and is
#' attributed to nobody. At 2015 the two vintages agree exactly, which is the
#' check that fails if the year-aware share is renormalised.
#'
#' Those figures are the `20260825T102349Z-1a0eb` support's, not the
#' `20260827T190201Z-f82a2` one's: that later pin books every hectare of
#' inland water and ice as land (whep#1010), which moves the cell count and
#' the land, though not the argument.
#' `run_spatialize()` records the resolved value in `run_metadata.yaml` and in
#' a `method_grid_vintage` column on every output it writes.
#'
#' `"snapshot_2015"` is still the default, against whep#1000 T31(j)'s stated
#' preference, because WHEP's national tables are on a **constant-territory**
#' basis and the support is on a **historical-polity** one. In 1961
#' `country_areas` reports the Russian Federation, Kazakhstan and Ukraine
#' where the year-aware grid offers only the USSR, so 17.2% of the world's
#' harvested area has no cell to land in and is dropped whole;
#' `validation/spatialize_grid_vintage.R` measures it per year. Reconciling
#' the two bases is a lineage step on the national side, not a grid setting.
#'
#' @section Which rows count as a level:
#' A polity is at depth *d* when the containment edge ([polity_containment])
#' places it *d* steps inside a container that is not itself contained. An edge
#' is admitted only when its container resolves, through
#' [polity_area_crosswalk], to a single reporting `area_code` **and** is not of
#' `polity_type` `"aggregate"`. An aggregate's reporting code is a matrix
#' *bucket*: `999` alone pools 62 territories, so filing a province under one
#' would attribute it to Rest of World rather than to a country. Dropped edges
#' are counted and named, never skipped in silence.
#'
#' @section How the share of the cell is measured:
#' `cell_area_frac` is the unit's share of the **physical cell on the land
#' basis** -- `land_area_ha / cell_land_ha`, the same basis
#' `.carbon_attach_land_share()` uses at level 0, with the cell's whole
#' measured land as the denominator. Everything the fraction later splits
#' (LUH2 class areas, crop-pattern hectares) is already land-only, so dividing
#' by the whole cell would subtract the water twice. Because the support is
#' read in its interval grain, the denominator is evaluated per interval-start
#' year: the cell's land partition genuinely differs between epochs, and taking
#' one denominator across all of them would count a cell once per epoch.
#'
#' Two support shapes are recognised, and which one is in hand is **detected,
#' never assumed**:
#'
#' \describe{
#'   \item{replacement}{The support carries the units *instead of* their
#'     container (the shape a level-tagged pin delivers). `land_area_ha` is
#'     already the unit's absolute land, so the share is taken directly. A
#'     container row surviving beside its own members in one cell is refused:
#'     both claim the same ground, and choosing one silently is exactly the
#'     double count this epic exists to remove.}
#'   \item{nested}{The support carries a within-container share column
#'     (`container_area_frac`, `container_frac` or `parent_frac`) alongside the
#'     container's own row. The unit's share of the cell is then the
#'     composition `f_unit x f_container`, with `f_container` measured from the
#'     container's own row on the same land basis.}
#' }
#'
#' @param level Containment depth, a non-negative whole number. `0L` (default)
#'   is today's cell-to-`area_code` grid.
#' @param support Polycell support table in the [build_polycell_support()]
#'   grain, overriding [read_polycell_support()]. For `geographic_key =
#'   "polity"`, a [build_reporting_support()] bundle retains its complete
#'   physical denominator. Default-loaded native support must carry explicit
#'   reporting-partition provenance. Not read at `level = 0L`
#'   with `grid_vintage = "snapshot_2015"`, which resolves the support itself.
#' @param containment Containment edge table in the [polity_containment]
#'   schema, overriding the packaged one. Only read at `level >= 1L`.
#' @param reference_year Optional year to snapshot the grid at, applied with
#'   the package's own validity predicate. `NULL` (default) keeps the interval
#'   grain, which is what the engines' per-year filter expects. Not read at
#'   `level = 0L` with `grid_vintage = "snapshot_2015"`, whose reference year
#'   is fixed at `.carbon_support_year()`.
#' @param grid_vintage Which vintage of the cell-to-polity support a level-0
#'   grid is read at, `"year_aware"` (default) or `"snapshot_2015"`. See
#'   *Which vintage of the support level 0 is read at*, which states what each
#'   one allocates into. Not read at `level >= 1L`, which is
#'   year-aware by construction; snapshot a depth with `reference_year`.
#' @param containers Optional integer vector of container reporting
#'   `area_code`s the depth read is scoped to -- the containers a run grants a
#'   depth. `NULL` (default) reads every admitted edge. Only read at
#'   `level >= 1L`. See *Which containers a depth is read for*.
#' @param double_claim Which clashes the double-claim gate refuses, one of
#'   `"co_presence"` (default) or `"measured"`. See *Which double claims are
#'   refused*. Only read at `level >= 1L`.
#'
#' @section Which double claims are refused:
#' A support that carries a container's own row beside its units' rows in one
#' cell claims that ground twice: `cell_land_ha` is the sum over the cell, so
#' every unit's share is divided by a total counting the same ground twice,
#' and nothing downstream can see it because the container's national total
#' still reconciles. The two rules are alternatives, never a fallback.
#'
#' \describe{
#'   \item{`"co_presence"`}{The default, and fail-closed: a container row
#'     found beside its own units is refused, full stop. It is the strict
#'     rule because this table carries no geometry -- whether the two
#'     polygons overlap cannot be read off it.}
#'   \item{`"measured"`}{Refuses only a container the cell's own area
#'     REFUTES: at least one shared cell-epoch whose whole claimed territory
#'     exceeds `cell_area_ha`. A cell cannot hold more territory than it has,
#'     so an excess is proof; but the proof is ONE-SIDED, which is why this
#'     is the weaker rule and not the default. A cell half of which is ocean
#'     can hold a duplicate under its own area and show no excess. Every
#'     clash it passes over is warned about by container and cell-epoch
#'     count.}
#' }
#'
#' On the `20260827T190201Z-f82a2` support the measurement separates the two
#' cleanly: over the ten containers the shipped edge table admits at depth 1,
#' 3,285 of 3,965 clashing cell-epochs over-claim by 529.03 Mha in total, and
#' the whole of that sits in eight containers whose units are genuinely
#' nested -- Alaska inside the USA alone over-claims 150 Mha over 1,156 of its
#' 1,372 shared cells. The two that over-claim nothing are Ryukyu inside Japan
#' 1895-1945 (8 cells, 0 Mha) and Singapore inside Malaysia (1 cell, 0 Mha),
#' whose ground in the shared cell is disjoint. The decision is taken per
#' CONTAINER rather than per cell for that reason: a nested container's
#' coastal cells hide their own duplicate, while its interior cells prove the
#' nesting outright.
#'
#' @section Which containers a depth is read for:
#' Without `containers`, every edge [polity_containment] admits at this depth
#' is read, whoever the run is for. On the shipped edge table that is ten
#' containers with support rows -- Alaska inside the USA, three 1949
#' Indonesian units, Manchuria inside three Chinese epochs, Serbia inside
#' three Yugoslav ones, Singapore inside Malaysia -- and each of them is
#' carried in the polycell support BESIDE its own units, so
#' `.level_check_no_double_claim()` refuses the read. The refusal is right:
#' continuing would divide every unit's share by a cell land total that
#' counts the same ground twice. It is simply not the Japanese run's
#' business.
#'
#' `containers` scopes the edge set to the containers asked for, and that is
#' all it does. **Scoping is not suppressing**: the double-claim gate, the
#' aggregate-container refusal and the support-empty abort all still run, on
#' the scoped edges, so a granted container whose own row survives beside its
#' units aborts exactly as before. A container named here that no edge places
#' at this depth aborts with class `whep_level_container_not_admitted` rather
#' than returning a grid that silently lacks it.
#'
#' @return With `geographic_key = "polity"`, a `tibble` with `polity_code`,
#'   `lon`, `lat`, `start_year`, `end_year`, `cell_area_ha`, `land_area_ha`
#'   and `cell_area_frac`. Source numeric codes are not used or returned.
#'   Otherwise a `tibble` with `lon`, `lat`, `area_code` (integer, the container's
#'   reporting code), `level_polity_code` (character, `NA` at level 0),
#'   `level` (integer), `cell_area_frac`, `polycell_id`, `start_year`,
#'   `end_year`, `cell_area_ha` and `land_area_ha`. At level 0 with
#'   `grid_vintage = "snapshot_2015"` the six columns `.carbon_cell_support()`
#'   returns are passed through unchanged; with `"year_aware"` those six
#'   arrive alongside `start_year` and `end_year`.
#'
#' @param geographic_key Geographic identity for the level-0 year-aware read:
#'   `"polity"` (default) or `"reporting_area"`. `"polity"` retains each
#'   supplied `polity_code`, including territories without a FAOSTAT code. It
#'   neither folds source codes nor assigns land to modern owners.
#'   `"reporting_area"` retains the legacy area-code interface for consumers
#'   not yet migrated and for containment-depth (`level >= 1L`) or
#'   `"snapshot_2015"` reads. Polity mode requires explicit validity intervals
#'   and a partition without duplicate or measured excess claims. It cannot
#'   establish absence of geometric overlap from area totals alone; validate
#'   the source partition before supplying it. Use its result with polity-keyed
#'   inputs to [build_gridded_landuse()].
#' @param active_polities Optional character vector of `polity_code`s active in
#'   the calling run or dataset. When supplied, `support` is filtered to those
#'   polities before computing `cell_land_ha = sum(land_area_ha)` so unused
#'   overlapping polities (for example `F77`/`F78` beside `DEU-1949-1990`) do
#'   not halve active polities' cell shares, and the active set is checked
#'   against [polity_containment] (transitive closure) so simultaneous
#'   container and descendant rows abort with class
#'   `whep_error_containment_overlap`. `NULL` (default) keeps the full support.
#' @param border_overlap How a depth read handles border cells where composed
#'   province and national outlines together claim more territory than
#'   `cell_area_ha`, one of `"dilute"` (default) or `"cap_national"`. See
#'   *Border-cell overlap at a granted depth*. Only read at `level >= 1L`.
#'
#' @section Border-cell overlap at a granted depth:
#' Composing subnational province outlines with national outlines from the world
#' pin introduces small border overlaps where the two boundary sources disagree
#' (whep#1343). Measured on `polycell_support` (`20261214T143717Z-c5003`) plus
#' the 13-country `polycell_support_subnational` (`20261223T231734Z-da999`),
#' 631 of 15,632 province cells exceed `cell_area_ha` by more than 0.1% at 2015
#' (1.11 Mha excess, 0.032% of province land, including 0.68 Mha on
#' province-vs-national borders).
#'
#' \describe{
#'   \item{`"dilute"`}{The default, unchanged from prior releases. Keeps the
#'     composed support unmodified: border overlap inflates `cell_land_ha` and
#'     slightly dilutes each province's `cell_area_frac`, while every cell still
#'     sums to at most 1.}
#'   \item{`"cap_national"`}{Opt-in reconciliation that caps non-province
#'     (national) rows in over-full border cells to the remaining cell territory
#'     `max(0, cell_area_ha - province_territory_ha)`, scaling their land,
#'     water, and ice areas proportionally so provinces keep their un-diluted
#'     share of the cell and `sum(cell_area_frac) <= 1` holds. Unrelated
#'     interior and non-over-full cells are untouched.}
#' }
#' @seealso [build_allocation_layer()], [read_polycell_support()].
#' @export
#'
#' @examples
#' # Offline: a two-cell support for one Japanese prefecture, with the
#' # containment edge that puts it inside Japan. No pin and no network.
#' support <- tibble::tribble(
#'   ~polycell_id, ~cell_id, ~lon, ~lat, ~polity_code,
#'   "JPN-23-1871-2025@1", 1L, 137.25, 35.25, "JPN-23-1871-2025",
#'   "JPN-23-1871-2025@2", 2L, 137.75, 35.25, "JPN-23-1871-2025"
#' ) |>
#'   dplyr::mutate(
#'     area_code = 110L,
#'     start_year = 1952L,
#'     end_year = 2025L,
#'     cell_area_ha = 3000,
#'     land_area_ha = c(1200, 2000)
#'   )
#' containment <- tibble::tibble(
#'   member_code = "JPN-23-1871-2025",
#'   container_code = "JPN-1952-2025",
#'   start_year = 1952L,
#'   end_year = 2025L,
#'   basis = "prefecture inside JPN-1952-2025 for those years"
#' )
#' # Default level-0 read: polity-native, year-aware, retaining `polity_code`.
#' read_level_country_grid(
#'   level = 0L,
#'   support = support,
#'   grid_vintage = "year_aware"
#' )
#'
#' # Legacy reporting-area interface at containment depth 1.
#' read_level_country_grid(
#'   level = 1L,
#'   support = support,
#'   containment = containment,
#'   geographic_key = "reporting_area"
#' )
#'
#' # The same depth-1 read scoped to the containers a run grants a depth.
#' # Japan's reporting code is 110, so the edge above is kept and any other
#' # container's is left at level 0.
#' read_level_country_grid(
#'   level = 1L,
#'   support = support,
#'   containment = containment,
#'   containers = 110L,
#'   geographic_key = "reporting_area"
#' )
read_level_country_grid <- function(
  level = 0L,
  support = NULL,
  containment = NULL,
  reference_year = NULL,
  grid_vintage = c("year_aware", "snapshot_2015"),
  containers = NULL,
  double_claim = c("co_presence", "measured"),
  geographic_key = c("polity", "reporting_area"),
  active_polities = NULL,
  border_overlap = c("dilute", "cap_national")
) {
  level <- .check_grid_level(level)
  double_claim <- rlang::arg_match(double_claim)
  border_overlap <- rlang::arg_match(border_overlap)
  if (level == 0L) {
    .refuse_level0_border_overlap(border_overlap)
  }
  # Whether the caller SUPPLIED a vintage, which `arg_match()` cannot say once
  # it has resolved one: the unevaluated default is the whole vocabulary, so
  # its length is the question. Only used to decide whether a depth read has
  # something to report, never to change what it returns.
  vintage_given <- length(grid_vintage) == 1L
  grid_vintage <- rlang::arg_match(grid_vintage)
  geographic_key <- rlang::arg_match(geographic_key)
  containers <- .level_check_containers(
    containers,
    geographic_key = geographic_key
  )
  reference_year <- .check_reference_year(reference_year)
  if (
    geographic_key == "polity" &&
      (level == 0L || (is.null(containment) && is.null(containers)))
  ) {
    support_in <- support
    if (
      level == 0L &&
        identical(grid_vintage[[1L]], "year_aware") &&
        is.null(containment) &&
        is.null(containers) &&
        !is.null(active_polities)
    ) {
      active <- .check_active_polities(active_polities)
      if (is.null(support)) {
        support <- read_polycell_support(role = "all")
      }
      if (
        is.null(reference_year) &&
          !inherits(support, "whep_reporting_support")
      ) {
        support <- .level0_align_overlap_epochs(support, active)
      }
    }
    return(whep_carry_access(
      .read_polity_grid(
        support,
        reference_year,
        list(
          level = level,
          vintage = grid_vintage[[1L]],
          containment = containment,
          containers = containers,
          active_polities = active_polities
        )
      ),
      support_in,
      support,
      containment
    ))
  }
  if (level == 0L) {
    .refuse_level0_containers(containers)
    return(whep_carry_access(
      .level0_country_grid(
        support,
        containment,
        reference_year,
        grid_vintage,
        active_polities = active_polities
      ),
      support,
      containment
    ))
  }
  whep_carry_access(
    .read_deep_country_grid(
      level = level,
      support = support,
      containment = containment,
      reference_year = reference_year,
      vintage_given = vintage_given,
      containers = containers,
      double_claim = double_claim,
      geographic_key = geographic_key,
      active_polities = active_polities,
      border_overlap = border_overlap
    ),
    support,
    containment
  )
}

.read_deep_country_grid <- function(
  level,
  support,
  containment,
  reference_year,
  vintage_given,
  containers,
  double_claim,
  geographic_key,
  active_polities = NULL,
  border_overlap = "dilute"
) {
  reference_year <- .check_reference_year(reference_year)
  .inform_deep_vintage(level, vintage_given)
  containment_in <- containment
  containment <- .lv_as_clean_tibble(containment %||% whep::polity_containment)
  edges <- .level_admit_edges(
    containment,
    level,
    geographic_key = geographic_key
  )
  edges <- .level_scope_containers(
    edges,
    containers,
    geographic_key = geographic_key
  )
  support_given <- !is.null(support)
  reconcile_at_compose <- !support_given && is.null(active_polities)
  support <- support %||%
    .level_default_support(
      edges,
      border_overlap = if (reconcile_at_compose) border_overlap else "dilute"
    )
  support_loaded <- support
  support <- .level_support_intervals(.lv_as_clean_tibble(support))
  is_nested <- length(intersect(
    .level_container_frac_cols(),
    names(support)
  )) >
    0L
  if (!is.null(active_polities)) {
    if (is_nested) {
      active <- .check_active_polities(active_polities)
      support <- support[support$polity_code %in% active, , drop = FALSE]
    } else {
      support <- .filter_active_support(
        support,
        active_polities,
        year = reference_year,
        containment = containment
      )
    }
  }
  if (!identical(border_overlap, "dilute") && !reconcile_at_compose) {
    if (is_nested) {
      cli::cli_abort(
        c(
          "{.code border_overlap = {.val {border_overlap}}} applies to
           replacement-shape supports only.",
          i = "A nested support derives shares from its container's world-pin
               share and has no border-outline overlap to reconcile."
        ),
        class = "whep_level_border_overlap_nested"
      )
    }
    raw_units <- .level_support_units(support, edges, level)
    .level_check_no_double_claim(raw_units, support, double_claim)
    support <- .level_reconcile_border(
      support,
      unique(edges$member_code),
      border_overlap = border_overlap
    )
  }
  units <- .level_support_units(support, edges, level)
  grid <- .level_attach_cell_share(
    units,
    support,
    double_claim,
    geographic_key = geographic_key
  )
  if (!is.null(reference_year)) {
    grid <- .filter_country_grid_year(grid, as.integer(reference_year))
  }
  key_col <- if (geographic_key == "polity") "polity_code" else "area_code"
  cli::cli_alert_info(
    "country_grid: polycell support at level {level}, {nrow(grid)} \\
     compartment{?s} over \\
     {dplyr::n_distinct(paste(grid$lon, grid$lat))} cell{?s} in \\
     {dplyr::n_distinct(grid[[key_col]])} container{?s}."
  )
  whep_carry_access(grid, support_loaded, containment_in)
}

#' Choose an allocation depth per country and assert no cell is claimed twice
#'
#' @description
#' Decision 10's allocation layer: ONE country grid in which each country is
#' represented at exactly one depth. A container listed in `granted` arrives as
#' its granted-depth units and as nothing else; every other country arrives as
#' its level-0 row. The engines see a single grid and need no depth logic.
#'
#' @section The two-part assertion:
#' \describe{
#'   \item{(a), a one-sided abort}{The shares of one physical cell may never
#'     EXCEED 1, within `1e-8`, **at any one year**: the sum is taken over the
#'     rows valid together, once per epoch the layer carries, and a layer with
#'     no validity intervals is one epoch and therefore the unconditional sum
#'     T37 agreed on. Summing ACROSS epochs was the defect: two successive
#'     polities each hold their cell whole and never coexist, so every
#'     succession of the year-aware level-0 read -- the USSR, Yugoslavia,
#'     Sudan, Czechoslovakia -- summed to 2 and no year-aware grid could be
#'     combined with a granted depth. A sum above 1 is ground claimed twice --
#'     a container kept beside its own units -- and is invisible downstream
#'     because every national total still reconciles, so it aborts with class
#'     `whep_alloc_layer_not_partition`. A sum BELOW 1 is not an error: it is
#'     land inside the cell that no reporting polity claims, the same
#'     unclaimed ground the year-aware level-0 read leaves out, and it is
#'     reported rather than refused (see the unclaimed-land section). A
#'     compartment holding two different shares of one cell IN ONE EPOCH is a
#'     contradiction rather than a share that moves, and is refused with class
#'     `whep_alloc_layer_varying_share`; a share that differs between two
#'     DISJOINT intervals of one compartment is now read at each of them,
#'     which is what the year-aware level-0 read produces on real data.}
#'   \item{(b), a diagnostic}{For every granted country: no container-keyed row
#'     survives anywhere, and per cell AND EPOCH the unit shares reproduce the
#'     country's level-0 share **in that same epoch**. Both sides are swept
#'     together per (cell, container), so neither is ever compared against a
#'     total taken across every epoch of the other. The epochs read are those
#'     of the container's own depth in the cell -- from its first unit row to
#'     its last, gaps inside it included -- because outside that span the
#'     layer holds no units for it at all and the 2015 snapshot claims every
#'     year, which is the vintage question open at T31(j) rather than anything
#'     the units did; land the layer then leaves unclaimed is reported by the
#'     other attribute. A container with no unit row in a cell at all is
#'     reported over its level-0 span. Rows that fail are RETURNED, in the
#'     `"ragged_coverage"` attribute, and are never back-filled with the
#'     container -- back-filling would restore exactly the fold this feature
#'     removes. (b) failing is not by itself a defect: level 0 is a fixed 2015
#'     snapshot while granted depths are year-filtered by edge validity, and
#'     how the two coexist is open at T31(j).}
#' }
#'
#' @section Unclaimed land:
#' A cell whose shares fall short of 1 holds land that no reporting polity
#' claims. That is a real state of the grid and not corruption: on the
#' `20260825T102349Z-1a0eb` polycell support, the level-0 grid at the 2015
#' snapshot has 37 such cells out of 66,709 -- the worst claimed to 0.0116 at
#' (20.75, 42.75) -- and the year-aware read leaves whole cells out on top of
#' that, which is what `validation/spatialize_grid_vintage.R` sizes per year.
#' Aborting on the shortfall would stop every granted-depth run on real data;
#' ignoring it would hide land that no national total accounts for. So it is
#' measured and returned, ONE ROW PER (CELL, EPOCH) that falls short, in the
#' `"unclaimed_land"` attribute: `lon`, `lat`, `start_year`, `end_year`
#' (`NA` for a bound the layer never gave), `claimed_share`,
#' `unclaimed_share`, and `unclaimed_ha`. A caller reads that attribute to
#' learn how much land is unclaimed, where, AND WHEN.
#'
#' The epoch is in the report because a cell is not one claim: it is short in
#' the years it is short. Judging each cell at its fullest epoch instead --
#' the moment the double-claim check has to read -- forgives a cell short only
#' before one of its holders existed, but by the same line of code it also
#' hides a cell that goes short in a LATER epoch, which is what a granted
#' depth ending before its container produces, and it turned an abort into
#' silence. So every epoch is read.
#'
#' WHICH YEARS ARE READ is a second question, and reading each cell between
#' its own first claim and its last answered it wrongly. A depth stops
#' covering its container either by holding a smaller share or by holding NO
#' ROW -- which is what a real deep grid produces, since a unit has no rows
#' outside its validity -- and in the second case the cell's last claim IS the
#' depth's end, so the window closed exactly where the silence began. On the
#' `20260825T102349Z-1a0eb` support, a depth for `area_code` 33 that
#' reproduces its level-0 shares exactly but stops in 1990 left 7,810 of the
#' 8,109 cells it still holds after 1990 in neither report -- 826.5 Mha of
#' land, each cell counted once -- and 0 ragged rows. It is now 0 cells.
#'
#' The window is therefore the union of the layer's span in the cell and the
#' level-0 span of the granted containers holding it: the same rule at both
#' ends, so a depth that starts late is caught like one that ends early, and a
#' cell the depth never reaches at all is read over the level-0 span alone.
#' It widens only to years level 0 itself states -- a row carrying no validity
#' interval (the 2015 snapshot, which has no time dimension) gives no bound to
#' fall short of, and the window then stops at the layer's own.
#'
#' The ragged-coverage report does NOT widen with it, and the asymmetry is
#' deliberate. This report asks what the LAYER claims, where absence is a fact
#' whatever `grid0`'s vintage; assertion (b) COMPARES two grids, and outside a
#' container's depth span it would be comparing year-scoped units against a
#' level 0 that may claim every year by having no time dimension at all --
#' the open vintage question at T31(j), not a defect of the units. So the
#' land a stopped depth leaves is reported here, once, rather than twice or
#' not at all.
#'
#' `unclaimed_ha` is `NA` where the layer carries no `land_area_ha` at all --
#' never 0, which would deny the shortfall. For an epoch no compartment
#' claims, the shortfall is instead read from `base`: `grid0`'s own row for
#' the granted container, in that same cell and on its own interval, which
#' `.level_cell_segments(shares, base)` already receives `base` for and which
#' carries a measurement rather than an absence. `unclaimed_ha` is `NA` there
#' only when `base` itself gives no matching land for the epoch -- no `base`
#' was supplied (a direct caller of the internal `.level_unclaimed_ha()`), or
#' the container's own row carries no `land_area_ha` either. Every hectare
#' figure this function reports assumes `land_area_ha` on each row already
#' equals `cell_area_frac` times the cell's whole land; that is a contract on
#' the CALLER's `grid0` and `grid_deep`, not something re-derived or checked
#' here, so a layer whose two disagree reports the column's stated value. The
#' attribute is always present; it is a zero-row tibble when every cell is
#' fully claimed in every epoch, and also on the no-grant path, which returns
#' `grid0` unexamined.
#'
#' @param grid0 The level-0 country grid, e.g. `read_level_country_grid(0L)`.
#' @param grid_deep A granted-depth country grid, e.g.
#'   `read_level_country_grid(1L)`. May also carry level-0 rows for countries
#'   that are not granted; they are ignored here and taken from `grid0`.
#' @param granted A tibble with `area_code` (integer container code) and
#'   `level` (integer depth), one row per container -- the granted rows of the
#'   T25 coverage report. `NULL` or a zero-row tibble returns `grid0`.
#'
#' @return `grid0`-shaped `tibble` with `level_polity_code` and `level`,
#'   carrying the ragged-coverage diagnostic in its `"ragged_coverage"`
#'   attribute and the unclaimed-land report in its `"unclaimed_land"`
#'   attribute (each a zero-row tibble when nothing was found).
#'
#' @seealso [read_level_country_grid()].
#' @export
#'
#' @examples
#' grid0 <- tibble::tribble(
#'   ~lon,  ~lat, ~area_code, ~cell_area_frac,
#'   10.25, 40.25,       900L,             0.6,
#'   10.25, 40.25,       901L,             0.4
#' )
#' grid_deep <- tibble::tribble(
#'   ~lon,  ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
#'   10.25, 40.25,       900L, "A-A1-1900-2100",      1L,             0.25,
#'   10.25, 40.25,       900L, "A-A2-1900-2100",      1L,             0.35,
#'   10.25, 40.25,       901L, NA_character_,         0L,             0.4
#' )
#' granted <- tibble::tibble(area_code = 900L, level = 1L)
#' build_allocation_layer(grid0, grid_deep, granted)
build_allocation_layer <- function(grid0, grid_deep, granted) {
  legacy <- rlang::has_name(grid0, "area_code") ||
    !rlang::has_name(grid0, "polity_code")
  in_key <- if (legacy) "area_code" else "polity_code"
  .check_columns(grid0, c("lon", "lat", in_key), "grid0")
  grid0_in <- if (legacy) .level_encode_legacy(grid0) else grid0
  grid0_in <- .level_ensure_level_cols(grid0_in, 0L, "grid0")
  if (legacy && !is.null(granted)) {
    .check_columns(granted, c("area_code", "level"), "granted")
    granted_in <- .level_encode_legacy(granted)
  } else {
    granted_in <- granted
  }
  granted_in <- .level_check_granted(granted_in)
  if (nrow(granted_in) == 0L) {
    cli::cli_inform(
      "No container is granted a depth; the allocation layer is {.arg grid0}."
    )
    gd_acc <- if (missing(grid_deep)) NULL else grid_deep
    out_layer <- if (legacy) .level_decode_legacy(grid0_in) else grid0_in
    out_ragged <- if (legacy) {
      .level_decode_legacy(.level_ragged_prototype())
    } else {
      .level_ragged_prototype()
    }
    out_layer <- whep_carry_access(out_layer, grid0, gd_acc, granted)
    out_ragged <- whep_carry_access(out_ragged, grid0, gd_acc, granted)
    out_unclaimed <- whep_carry_access(
      .level_unclaimed_prototype(),
      grid0,
      gd_acc,
      granted
    )
    return(.level_attach_diagnostics(out_layer, out_ragged, out_unclaimed))
  }
  .check_columns(grid_deep, c("lon", "lat", in_key), "grid_deep")
  grid_deep_in <- if (legacy) .level_encode_legacy(grid_deep) else grid_deep
  grid_deep_in <- .level_ensure_level_cols(grid_deep_in, NULL, "grid_deep")
  deep <- dplyr::semi_join(
    grid_deep_in,
    granted_in,
    by = c("polity_code", "level")
  )
  .level_check_supply(deep, granted_in, legacy = legacy)
  base <- dplyr::filter(
    grid0_in,
    !(.data$polity_code %in% granted_in$polity_code)
  )
  layer <- dplyr::bind_rows(base, deep)
  # The interval columns are filled in before the shares are taken, never on
  # the returned layer: a row with no validity is valid always, and the sweep
  # below needs both bounds present to place its events.
  shares <- .level_compartment_shares(.level_support_intervals(layer))
  base <- .level_granted_base(grid0_in, granted_in)
  segments <- .level_cell_segments(shares, base)
  has_land <- rlang::has_name(segments, "claimed_ha")
  unclaimed <- .assert_layer_partition(segments) |>
    .level_unclaimed_ha(has_land, base)
  .level_warn_unclaimed(unclaimed, has_land)
  ragged <- .level_ragged_coverage(shares, base, granted_in)
  .level_warn_ragged(ragged)
  if (legacy) {
    layer <- .level_decode_legacy(layer)
    ragged <- .level_decode_legacy(ragged)
  }
  layer <- whep_carry_access(layer, grid0, grid_deep, granted)
  ragged <- whep_carry_access(ragged, grid0, grid_deep, granted)
  unclaimed <- whep_carry_access(unclaimed, grid0, grid_deep, granted)
  .level_attach_diagnostics(layer, ragged, unclaimed)
}

#' Zero-row prototype of the run's admin-coverage report
#'
#' @description
#' The schema of `admin_coverage.csv`, which [run_spatialize()] writes beside
#' `run_metadata.yaml` whenever a run requests a depth. One row per container x
#' item x year, saying which admin source constrained it and at what grain. The
#' populated table is produced by the T25 resolver; until a run is wired to one,
#' the file is written with this header and no rows, so a reader can tell "no
#' coverage was granted" from "the file was never written".
#'
#' It IS the resolver's own coverage schema, returned rather than restated:
#' this function had a second, hand-written list of names (`source`, `tier`,
#' `grain`, and a character `not_shipped`) where [resolve_admin_shares()]
#' emits `resolved_source`, `resolved_tier`, `resolved_grain` and a logical,
#' so handing the resolver's table to the writer aborted on three missing
#' columns, and the writer's subset would have dropped the resolution audit
#' trail (`resolved_indicator`, `resolved_nuts_version`, `resolution_rule`)
#' from the file.
#'
#' @return A zero-row `tibble` with the report's columns.
#' @export
#'
#' @examples
#' admin_coverage_prototype()
admin_coverage_prototype <- function() {
  .admin_coverage_prototype()
}

# --- Level validation --------------------------------------------------------

# One place decides what a level is, so the loader, the reader and the override
# key cannot disagree about whether `1` and `1L` are the same request.
.check_grid_level <- function(level, arg = "level") {
  if (is.null(level)) {
    return(0L)
  }
  ok <- is.numeric(level) &&
    length(level) == 1L &&
    !is.na(level) &&
    is.finite(level) &&
    level >= 0 &&
    level <= .Machine$integer.max &&
    level == trunc(level)
  if (!ok) {
    cli::cli_abort(c(
      "{.arg {arg}} must be a single non-negative whole number.",
      x = "Got {.val {level}}."
    ))
  }
  as.integer(level)
}

.check_reference_year <- function(reference_year, arg = "reference_year") {
  if (is.null(reference_year)) {
    return(NULL)
  }
  ok <- is.numeric(reference_year) &&
    length(reference_year) == 1L &&
    !is.na(reference_year) &&
    is.finite(reference_year) &&
    abs(reference_year) <= .Machine$integer.max &&
    reference_year == trunc(reference_year)
  if (!ok) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a single finite whole-number year or
         {.code NULL}.",
        x = "Got {.val {reference_year}}."
      ),
      class = "whep_polity_grid_year"
    )
  }
  as.integer(reference_year)
}

.lv_as_clean_tibble <- function(x) {
  out <- if (data.table::is.data.table(x)) {
    tibble::new_tibble(
      as.list(data.table::copy(x)),
      nrow = nrow(x)
    )
  } else {
    tibble::as_tibble(x)
  }
  if (!is.null(attr(out, ".internal.selfref", exact = TRUE))) {
    attr(out, ".internal.selfref") <- NULL
  }
  whep_carry_access(out, x)
}

# The two level-0 support vintages. One place decides the vocabulary so the
# reader, the loader and the override key cannot drift apart, and so the
# `method_grid_vintage` column can only ever hold a value this names.
#
# THE DEFAULT IS THE 2015 SNAPSHOT, AND THAT IS A DELIBERATE HOLD.
# whep#1000, decision T31 item j, asked for the year-aware read as the
# default. The T39 measurement (`validation/spatialize_grid_vintage.R`, run
# against the `20260827T190201Z-f82a2` support) says what that costs on
# today's inputs, and it is not a refinement:
#
#   * `country_areas` is on a CONSTANT-TERRITORY basis -- it reports the
#     Russian Federation, Kazakhstan, Ukraine and Belarus in 1961 -- while the
#     support is on a HISTORICAL-POLITY basis and offers only the USSR that
#     year. A year-aware grid therefore has no cell for those reporting codes,
#     and `.warn_grid_missing_reporters()` drops their WHOLE national total:
#     164.2 Mha, 17.2% of the world's harvested area, in 1961; 165.1 Mha,
#     15.0%, in 1981. It cuts the other way too -- the livestock table still
#     reports the USSR in 1991, where the year-aware grid has already moved to
#     the successors, losing 1.57 billion head, 9.7% of the world's.
#   * Run end to end, that hole is what the gridded output loses. Over the
#     six largest-area crops at 1961 (section C of the same script) the
#     year-aware grid returns 438.1 Mha of gridded harvested area against the
#     snapshot's 544.9 Mha: 106.8 Mha, 19.6%, dropped outright, with a further
#     3.3 Mha reattributed between countries. At 2011 the two totals agree to
#     the last hectare and 1.5 Mha changes hands.
#   * Reconciling the two bases needs a lineage step on the NATIONAL side
#     (aggregate successors onto the historical polity, or split its cells
#     onto them), which is a separate piece of work and a science decision.
#
# So the vintage is selectable now and the measurement exists; flipping the
# default is one word here and in `.spatialize_presets()`, and belongs with
# that lineage step rather than before it.
.grid_vintages <- function() {
  c("year_aware", "snapshot_2015")
}

.check_grid_vintage <- function(grid_vintage, arg = "grid_vintage") {
  rlang::arg_match0(
    grid_vintage %||% .grid_vintages()[[1L]],
    .grid_vintages(),
    arg_nm = arg
  )
}

# --- The default support at a granted depth -----------------------------------

# The world pin partitions every cell among NATIONAL polities, and the
# provinces live in a pin of their own, because neither table can carry both:
# a container beside its own members is refused by
# `.level_check_no_double_claim()`, and every level-0 consumer of the world pin
# -- the carbon path, the cell-polity crosswalk, the water apportionment inside
# the builder -- would count the same ground twice.
#
# So a depth read composes the two. Each container that has members in the
# province pin is swapped out of the world pin and its members swapped in;
# every other polity keeps its world row. The neighbours matter: a border
# cell's land is the denominator of each unit's share, and a support holding
# the provinces alone hands a province the whole of a cell it shares with the
# next country. On the nine-country 2015 pilot that was 419 cells in which
# the neighbour held 57.3 Mha, as much land as the provinces themselves.
.level_default_support <- function(
  edges,
  border_overlap = .level_border_overlap_modes()
) {
  border_overlap <- rlang::arg_match(border_overlap)
  .level_compose_support(
    read_polycell_support(),
    .read_subnational_support(),
    edges,
    border_overlap = border_overlap
  )
}

# A container is swapped out only over the years its members cover. Where the
# members start later than their container (Chilean regions from 1976 inside
# `CHL-1902-2025`) the container's world rows are kept for the earlier years, so
# a neighbouring province's share of a border cell is taken over all the land
# the cell holds. A world row spanning the edge of the covered years is split at
# it; the other columns are carried unchanged. Members are read off the
# provinces' own rows, since those are the years that actually get added.
.level_compose_support <- function(
  world,
  provinces,
  edges,
  border_overlap = .level_border_overlap_modes()
) {
  border_overlap <- rlang::arg_match(border_overlap)
  .check_columns(provinces, c("polity_code", "land_area_ha"), "provinces")
  present <- unique(provinces$polity_code)
  swapped <- unique(edges$container_code[edges$member_code %in% present])
  cli::cli_inform(
    "Depth support: {length(swapped)} container{?s} replaced by
     {length(present)} member polit{?y/ies} from the subnational pin."
  )
  covered <- .level_member_years(provinces, edges)
  world_tbl <- .lv_as_clean_tibble(world)
  provinces_tbl <- .lv_as_clean_tibble(provinces)
  kept <- dplyr::filter(world_tbl, !(.data$polity_code %in% swapped))
  clipped <- world_tbl |>
    dplyr::filter(.data$polity_code %in% swapped) |>
    .level_clip_to_gaps(covered)
  composed <- dplyr::bind_rows(kept, clipped, provinces_tbl)
  out <- if (identical(border_overlap, "dilute")) {
    composed
  } else {
    .level_reconcile_border(composed, present, border_overlap = border_overlap)
  }
  whep_carry_access(out, world, provinces, edges)
}

# The merged year intervals each container's members cover, from the provinces'
# own validity rows.
.level_member_years <- function(provinces, edges) {
  provinces |>
    dplyr::distinct(.data$polity_code, .data$start_year, .data$end_year) |>
    dplyr::inner_join(
      dplyr::distinct(edges, .data$member_code, .data$container_code),
      by = c("polity_code" = "member_code")
    ) |>
    dplyr::arrange(.data$container_code, .data$start_year) |>
    dplyr::mutate(
      new_run = .data$start_year >
        dplyr::lag(as.numeric(cummax(.data$end_year)), default = -Inf) + 1,
      run = cumsum(.data$new_run),
      .by = "container_code"
    ) |>
    dplyr::summarise(
      cover_start = min(.data$start_year),
      cover_end = max(.data$end_year),
      .by = c("container_code", "run")
    ) |>
    dplyr::select(-"run")
}

# The part of each world row that no member covers: the complement of the
# container's covered intervals, intersected with the row's own interval.
.level_clip_to_gaps <- function(rows, covered) {
  gaps <- covered |>
    dplyr::arrange(.data$container_code, .data$cover_start) |>
    dplyr::mutate(
      gap_start = as.numeric(.data$cover_end) + 1,
      gap_end = dplyr::lead(as.numeric(.data$cover_start), default = Inf) - 1,
      .by = "container_code"
    ) |>
    dplyr::select("container_code", "gap_start", "gap_end")
  first_gap <- covered |>
    dplyr::summarise(
      gap_start = -Inf,
      gap_end = as.numeric(min(.data$cover_start)) - 1,
      .by = "container_code"
    )
  rows |>
    dplyr::inner_join(
      dplyr::bind_rows(first_gap, gaps),
      by = c("polity_code" = "container_code"),
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      start_year = as.integer(pmax(.data$start_year, .data$gap_start)),
      end_year = as.integer(pmin(.data$end_year, .data$gap_end))
    ) |>
    dplyr::filter(.data$start_year <= .data$end_year) |>
    dplyr::select(-"gap_start", -"gap_end")
}

.level_border_overlap_modes <- function() {
  c("dilute", "cap_national")
}

.refuse_level0_border_overlap <- function(border_overlap) {
  if (identical(border_overlap, "dilute")) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.code border_overlap = {.val {border_overlap}}} is not read at
       {.code level = 0}.",
      x = "Border-cell reconciliation applies only when composing subnational
           and national outlines at a granted depth.",
      i = "Pass {.code level >= 1}, or leave {.arg border_overlap} at its
           default {.val dilute}."
    ),
    class = "whep_level0_border_overlap"
  )
}

# Cut non-coinciding overlapping validity intervals within each cell so rows
# valid together share exact `(start_year, end_year)` segments. Cells whose
# intervals already coincide or are disjoint are returned untouched.
.level_align_cell_epochs <- function(rows) {
  n <- nrow(rows)
  if (n <= 1L) {
    return(rows)
  }
  dt <- unique(data.table::data.table(
    lon = rows$lon,
    lat = rows$lat,
    start_year = rows$start_year,
    end_year = rows$end_year
  ))
  m <- nrow(dt)
  if (m <= 1L) {
    return(rows)
  }
  data.table::setorderv(dt, c("lon", "lat", "start_year", "end_year"))
  same <- dt[["lon"]][-1L] == dt[["lon"]][-m] &
    dt[["lat"]][-1L] == dt[["lat"]][-m]
  hit <- which(same & dt[["start_year"]][-1L] < dt[["end_year"]][-m])
  if (length(hit) == 0L) {
    return(rows)
  }
  clash_xy <- unique(dt[hit + 1L, c("lon", "lat"), with = FALSE])
  row_xy <- data.table::data.table(lon = rows$lon, lat = rows$lat)
  touched_idx <- clash_xy[row_xy, on = c("lon", "lat"), which = TRUE]
  touched <- !is.na(touched_idx)
  sub <- rows[touched, , drop = FALSE]
  grp_id <- touched_idx[touched]
  n_grp <- nrow(clash_xy)
  f <- structure(
    grp_id,
    levels = as.character(seq_len(n_grp)),
    class = "factor"
  )
  idx_list <- split.default(seq_len(nrow(sub)), f)
  cut_list <- lapply(idx_list, function(ix) {
    df <- sub[ix, , drop = FALSE]
    .level0_cut_intervals(df, c(df$start_year, df$end_year))
  })
  cut_rows <- data.table::rbindlist(cut_list, use.names = TRUE)
  data.table::setDF(cut_rows)
  dplyr::bind_rows(rows[!touched, , drop = FALSE], tibble::as_tibble(cut_rows))
}

# Reconcile border cells where composed province and national territory exceeds
# `cell_area_ha` (whep#1343). `"dilute"` is a bit-for-bit no-op; `"cap_national"`
# scales non-province (national) area columns in over-full border cells down to
# `max(0, cell_area_ha - province_territory_ha)` per aligned cell-epoch while
# leaving all interior and non-over-full cells untouched.
.level_reconcile_border <- function(
  support,
  province_codes,
  border_overlap = .level_border_overlap_modes(),
  tol = 1e-8
) {
  border_overlap <- rlang::arg_match(border_overlap)
  if (identical(border_overlap, "dilute")) {
    return(support)
  }
  support <- .lv_as_clean_tibble(support)
  .check_columns(
    support,
    c("lon", "lat", "polity_code", "cell_area_ha", "land_area_ha"),
    "support"
  )
  area_cols <- intersect(
    c("polity_area_ha", "land_area_ha", "inland_water_ha", "ice_area_ha"),
    names(support)
  )
  check_cols <- unique(c("cell_area_ha", area_cols))
  bad_cols <- check_cols[vapply(
    check_cols,
    function(cn) {
      v <- support[[cn]]
      is.numeric(v) && any(is.nan(v) | is.infinite(v))
    },
    logical(1L)
  )]
  if (length(bad_cols) > 0L) {
    cli::cli_abort(
      c(
        "{.arg support} carries non-finite values in {.field {bad_cols}}.",
        i = "Area columns must be finite numbers or {.val {NA}}."
      ),
      class = "whep_level_nonfinite_area"
    )
  }
  if (nrow(support) == 0L || length(province_codes) == 0L) {
    return(support)
  }
  is_prov <- support$polity_code %in% province_codes
  if (!any(is_prov) || all(is_prov)) {
    return(support)
  }
  prov_xy <- unique(data.table::data.table(
    lon = support$lon[is_prov],
    lat = support$lat[is_prov]
  ))
  nat_xy <- unique(data.table::data.table(
    lon = support$lon[!is_prov],
    lat = support$lat[!is_prov]
  ))
  border_xy <- prov_xy[nat_xy, on = c("lon", "lat"), nomatch = 0L]
  if (nrow(border_xy) == 0L) {
    return(support)
  }

  terr_col <- if (rlang::has_name(support, "polity_area_ha")) {
    "polity_area_ha"
  } else {
    "land_area_ha"
  }
  has_intervals <- all(c("start_year", "end_year") %in% names(support))
  sup_xy <- data.table::data.table(lon = support$lon, lat = support$lat)
  touched <- !is.na(border_xy[sup_xy, on = c("lon", "lat"), which = TRUE])
  cand <- support[touched, , drop = FALSE]
  had_na_start <- has_intervals && anyNA(cand$start_year)
  had_na_end <- has_intervals && anyNA(cand$end_year)
  if (has_intervals) {
    cand <- .level_align_cell_epochs(.level_support_intervals(cand))
  }
  grp_cols <- if (has_intervals) {
    c("lon", "lat", "start_year", "end_year")
  } else {
    c("lon", "lat")
  }

  cand_prov <- cand$polity_code %in% province_codes
  terr <- cand[[terr_col]]
  terr_ok <- !is.na(terr)
  agg_in <- data.table::as.data.table(cand[, grp_cols, drop = FALSE])
  data.table::set(
    agg_in,
    j = "p_terr",
    value = data.table::fifelse(cand_prov & terr_ok, terr, 0)
  )
  data.table::set(
    agg_in,
    j = "n_terr",
    value = data.table::fifelse(!cand_prov & terr_ok, terr, 0)
  )
  grp_sums <- agg_in[,
    lapply(.SD, sum),
    by = grp_cols,
    .SDcols = c("p_terr", "n_terr")
  ]
  first_mask <- !duplicated(agg_in, by = grp_cols)
  data.table::set(
    grp_sums,
    j = "cell_area",
    value = cand$cell_area_ha[first_mask]
  )

  ca_v <- grp_sums[["cell_area"]]
  pt_v <- grp_sums[["p_terr"]]
  nt_v <- grp_sums[["n_terr"]]
  over_g <- !is.na(ca_v) &
    ca_v > 0 &
    pt_v > 0 &
    nt_v > 0 &
    (pt_v + nt_v) > ca_v * (1 + tol)
  if (!any(over_g)) {
    return(support)
  }

  nat_scale_g <- data.table::fifelse(
    over_g,
    pmin(1, pmax(0, ca_v - pt_v) / data.table::fifelse(nt_v > 0, nt_v, 1)),
    1
  )
  data.table::set(grp_sums, j = "over_g", value = over_g)
  data.table::set(grp_sums, j = "nat_scale_g", value = nat_scale_g)

  row_map <- grp_sums[agg_in, on = grp_cols, which = TRUE]
  row_over <- grp_sums[["over_g"]][row_map]
  row_scale <- grp_sums[["nat_scale_g"]][row_map]

  n_seg <- sum(over_g)
  capped_xy <- unique(grp_sums[over_g, c("lon", "lat"), with = FALSE])
  cand_xy <- data.table::data.table(lon = cand$lon, lat = cand$lat)
  in_capped <- !is.na(capped_xy[cand_xy, on = c("lon", "lat"), which = TRUE])
  keep_c <- which(in_capped)
  capped_rows <- cand[keep_c, names(support), drop = FALSE]
  scale_mask <- !cand_prov[keep_c] & row_over[keep_c]
  if (any(scale_mask)) {
    sc_idx <- which(scale_mask)
    sc_fac <- row_scale[keep_c[sc_idx]]
    for (ac in area_cols) {
      v <- capped_rows[[ac]]
      v[sc_idx] <- v[sc_idx] * sc_fac
      capped_rows[[ac]] <- v
    }
  }
  if (had_na_start) {
    capped_rows$start_year <- .level_open_to_na(capped_rows$start_year)
  }
  if (had_na_end) {
    capped_rows$end_year <- .level_open_to_na(capped_rows$end_year)
  }

  sup_in_cap <- !is.na(capped_xy[sup_xy, on = c("lon", "lat"), which = TRUE])
  cli::cli_inform(
    "Border overlap ({.val {border_overlap}}): capped national outlines in
     {nrow(capped_xy)} border cell{?s} ({n_seg} cell-epoch{?s})."
  )
  dplyr::bind_rows(
    support[!sup_in_cap, , drop = FALSE],
    capped_rows
  )
}

# Measure over-full province cells (territory > cell_area_ha * (1 + tol)) and
# quantify the share dilution induced by border-outline overlap (whep#1343).
# Returns one row per over-full province (cell, year) when `year` is supplied,
# or per over-full aligned (cell, start_year, end_year) epoch when `year` is
# `NULL`. Zero-row typed tibble when no cell exceeds the threshold.
.level_border_overlap_summary <- function(
  support,
  province_codes,
  year = NULL,
  tol = 1e-3
) {
  support <- .lv_as_clean_tibble(support)
  .check_columns(
    support,
    c("lon", "lat", "polity_code", "cell_area_ha", "land_area_ha"),
    "support"
  )
  ok_tol <- is.numeric(tol) &&
    length(tol) == 1L &&
    !is.na(tol) &&
    is.finite(tol) &&
    tol >= 0
  if (!ok_tol) {
    cli::cli_abort(
      "{.arg tol} must be a single non-negative finite number, not {.val {tol}}."
    )
  }
  terr_col <- if (rlang::has_name(support, "polity_area_ha")) {
    "polity_area_ha"
  } else {
    "land_area_ha"
  }

  if (!is.null(year)) {
    ok_yr <- is.numeric(year) &&
      length(year) > 0L &&
      !anyNA(year) &&
      all(is.finite(year)) &&
      all(abs(year) <= .Machine$integer.max) &&
      all(year == trunc(year))
    if (!ok_yr) {
      cli::cli_abort(
        "{.arg year} must be a non-empty vector of whole years or {.val {NULL}}."
      )
    }
    yrs <- as.integer(year)
    out <- purrr::map(yrs, \(yr) {
      slice <- .filter_country_grid_year(support, yr)
      stats <- .level_overlap_slice_stats(
        slice,
        province_codes,
        terr_col,
        tol,
        grp_cols = c("lon", "lat")
      )
      dplyr::mutate(stats, year = yr, .after = "lat")
    }) |>
      purrr::list_rbind()
    if (nrow(out) == 0L) {
      return(.level_overlap_empty(has_year = TRUE))
    }
    return(out)
  }

  if (nrow(support) == 0L || length(province_codes) == 0L) {
    return(.level_overlap_empty(has_year = FALSE))
  }
  is_prov <- support$polity_code %in% province_codes
  if (!any(is_prov)) {
    return(.level_overlap_empty(has_year = FALSE))
  }
  prov_xy <- unique(data.table::data.table(
    lon = support$lon[is_prov],
    lat = support$lat[is_prov]
  ))
  sup_xy <- data.table::data.table(lon = support$lon, lat = support$lat)
  keep_prov <- !is.na(prov_xy[sup_xy, on = c("lon", "lat"), which = TRUE])
  prov_rows <- support[keep_prov, , drop = FALSE]
  has_intervals <- all(c("start_year", "end_year") %in% names(prov_rows))
  if (has_intervals) {
    had_na_start <- anyNA(prov_rows$start_year)
    had_na_end <- anyNA(prov_rows$end_year)
    aligned <- .level_align_cell_epochs(.level_support_intervals(prov_rows))
    out <- .level_overlap_slice_stats(
      aligned,
      province_codes,
      terr_col,
      tol,
      grp_cols = c("lon", "lat", "start_year", "end_year")
    )
    if (nrow(out) == 0L) {
      return(.level_overlap_empty(has_year = FALSE))
    }
    if (had_na_start) {
      out$start_year <- .level_open_to_na(out$start_year)
    }
    if (had_na_end) {
      out$end_year <- .level_open_to_na(out$end_year)
    }
    return(out)
  }

  out <- .level_overlap_slice_stats(
    prov_rows,
    province_codes,
    terr_col,
    tol,
    grp_cols = c("lon", "lat")
  )
  if (nrow(out) == 0L) {
    return(.level_overlap_empty(has_year = FALSE))
  }
  dplyr::mutate(
    out,
    start_year = NA_integer_,
    end_year = NA_integer_,
    .after = "lat"
  )
}

.level_overlap_slice_stats <- function(
  df,
  province_codes,
  terr_col,
  tol,
  grp_cols = c("lon", "lat")
) {
  empty_cols <- c(
    grp_cols,
    setdiff(
      names(.level_overlap_empty(FALSE)),
      c("lon", "lat", "start_year", "end_year")
    )
  )
  empty_out <- .level_overlap_empty(has_year = FALSE)[,
    empty_cols,
    drop = FALSE
  ]
  if (nrow(df) == 0L || length(province_codes) == 0L) {
    return(empty_out)
  }
  is_prov <- df$polity_code %in% province_codes
  if (!any(is_prov)) {
    return(empty_out)
  }
  prov_xy <- unique(data.table::data.table(
    lon = df$lon[is_prov],
    lat = df$lat[is_prov]
  ))
  df_xy <- data.table::data.table(lon = df$lon, lat = df$lat)
  keep_idx <- which(!is.na(prov_xy[df_xy, on = c("lon", "lat"), which = TRUE]))
  sub_prov <- is_prov[keep_idx]
  terr <- df[[terr_col]][keep_idx]
  land <- df$land_area_ha[keep_idx]
  terr_ok <- !is.na(terr)
  land_ok <- !is.na(land)

  dt <- data.table::as.data.table(df[keep_idx, grp_cols, drop = FALSE])
  data.table::set(
    dt,
    j = "province_territory_ha",
    value = data.table::fifelse(sub_prov & terr_ok, terr, 0)
  )
  data.table::set(
    dt,
    j = "national_territory_ha",
    value = data.table::fifelse(!sub_prov & terr_ok, terr, 0)
  )
  data.table::set(
    dt,
    j = "province_land_ha",
    value = data.table::fifelse(sub_prov & land_ok, land, 0)
  )
  data.table::set(
    dt,
    j = "national_land_ha",
    value = data.table::fifelse(!sub_prov & land_ok, land, 0)
  )
  data.table::set(dt, j = "n_province_rows", value = as.integer(sub_prov))
  data.table::set(dt, j = "n_national_rows", value = as.integer(!sub_prov))

  sum_cols <- c(
    "province_territory_ha",
    "national_territory_ha",
    "province_land_ha",
    "national_land_ha",
    "n_province_rows",
    "n_national_rows"
  )
  stats <- dt[, lapply(.SD, sum), by = grp_cols, .SDcols = sum_cols]
  first_mask <- !duplicated(dt, by = grp_cols)
  ca_v <- df$cell_area_ha[keep_idx[first_mask]]
  pt_v <- stats[["province_territory_ha"]]
  nt_v <- stats[["national_territory_ha"]]
  tot_v <- pt_v + nt_v
  n_pr <- stats[["n_province_rows"]]

  hit <- which(
    !is.na(ca_v) &
      ca_v > 0 &
      n_pr > 0L &
      tot_v > ca_v * (1 + tol)
  )
  if (length(hit) == 0L) {
    return(empty_out)
  }

  stats <- stats[hit]
  ca_v <- ca_v[hit]
  pt_v <- pt_v[hit]
  nt_v <- nt_v[hit]
  tot_v <- tot_v[hit]
  pl_v <- stats[["province_land_ha"]]
  nl_v <- stats[["national_land_ha"]]
  n_pr <- as.integer(n_pr[hit])
  n_nr <- as.integer(stats[["n_national_rows"]])

  excess_ha <- tot_v - ca_v
  excess_frac <- excess_ha / ca_v
  has_nat <- n_nr > 0L
  nat_scale <- data.table::fifelse(
    nt_v > 0,
    pmin(1, pmax(0, ca_v - pt_v) / data.table::fifelse(nt_v > 0, nt_v, 1)),
    1
  )
  tot_land <- pl_v + nl_v
  cap_land <- pl_v + nl_v * nat_scale
  diluted_share <- data.table::fifelse(
    tot_land > 0,
    pl_v / data.table::fifelse(tot_land > 0, tot_land, 1),
    NA_real_
  )
  capped_share <- data.table::fifelse(
    cap_land > 0,
    pl_v / data.table::fifelse(cap_land > 0, cap_land, 1),
    NA_real_
  )
  share_dilution <- capped_share - diluted_share

  ord <- order(-excess_frac, stats[["lon"]], stats[["lat"]])
  out_cols <- c(
    lapply(stats::setNames(grp_cols, grp_cols), function(cn) stats[[cn]][ord]),
    list(
      cell_area_ha = ca_v[ord],
      province_territory_ha = pt_v[ord],
      national_territory_ha = nt_v[ord],
      total_territory_ha = tot_v[ord],
      excess_ha = excess_ha[ord],
      excess_frac = excess_frac[ord],
      province_land_ha = pl_v[ord],
      national_land_ha = nl_v[ord],
      has_national_neighbor = has_nat[ord],
      diluted_share = diluted_share[ord],
      capped_share = capped_share[ord],
      share_dilution = share_dilution[ord],
      n_province_rows = n_pr[ord],
      n_national_rows = n_nr[ord]
    )
  )
  tibble::new_tibble(out_cols, nrow = length(ord))
}

.level_overlap_empty <- function(has_year = TRUE) {
  base <- tibble::tibble(
    lon = numeric(),
    lat = numeric()
  )
  time_cols <- if (isTRUE(has_year)) {
    tibble::tibble(year = integer())
  } else {
    tibble::tibble(start_year = integer(), end_year = integer())
  }
  dplyr::bind_cols(
    base,
    time_cols,
    tibble::tibble(
      cell_area_ha = numeric(),
      province_territory_ha = numeric(),
      national_territory_ha = numeric(),
      total_territory_ha = numeric(),
      excess_ha = numeric(),
      excess_frac = numeric(),
      province_land_ha = numeric(),
      national_land_ha = numeric(),
      has_national_neighbor = logical(),
      diluted_share = numeric(),
      capped_share = numeric(),
      share_dilution = numeric(),
      n_province_rows = integer(),
      n_national_rows = integer()
    )
  )
}

# --- Level 0, at either vintage ----------------------------------------------

# The two level-0 vintages, dispatched in one place so the snapshot branch is
# reachable only by an explicit request and stays the code that ran before
# whep#1000 T39 -- not a re-implementation of it.
.level0_country_grid <- function(
  support,
  containment,
  reference_year,
  grid_vintage,
  active_polities = NULL
) {
  if (grid_vintage == "snapshot_2015") {
    .refuse_level0_arguments(
      support,
      containment,
      reference_year,
      active_polities = active_polities
    )
    return(.read_polycell_country_grid())
  }
  .refuse_level0_containment(containment)
  reference_year <- .check_reference_year(reference_year)
  grid <- .polycell_grid_year_aware(
    support,
    active_polities = active_polities,
    reference_year = reference_year
  )
  if (!is.null(reference_year)) {
    grid <- .filter_country_grid_year(grid, as.integer(reference_year))
  }
  cli::cli_alert_info(
    "country_grid: polycell support, year-aware, {nrow(grid)} \\
     compartment{?s} over \\
     {dplyr::n_distinct(paste(grid$lon, grid$lat))} cell{?s} in \\
     {dplyr::n_distinct(grid$start_year)} epoch{?s}."
  )
  grid
}

# The snapshot vintage is the carbon path's own, taken at
# `.carbon_support_year()` through `.carbon_cell_support()`. Accepting a
# support, an edge table or a year here and then ignoring them is how a run
# ends up believing it read one thing while it read another, so they are
# refused rather than dropped.
.refuse_level0_arguments <- function(
  support,
  containment,
  reference_year,
  active_polities = NULL
) {
  given <- c(
    support = !is.null(support),
    containment = !is.null(containment),
    reference_year = !is.null(reference_year),
    active_polities = !is.null(active_polities)
  )
  if (!any(given)) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{.arg {names(given)[given]}} {?is/are} not read at {.code level = 0}
     with {.code grid_vintage = \"snapshot_2015\"}.",
    x = "That vintage is the carbon path's own snapshot at
         {.code .carbon_support_year()}, resolved by
         {.fn .read_polycell_country_grid}.",
    i = "Use {.code grid_vintage = \"year_aware\"} to supply your own support
         and reference year, or {.code level >= 1} to supply edges too."
  ))
}

# The containers a depth read is scoped to: character `polity_code`s on the
# native polity path, or whole integer `area_code`s at the legacy
# `"reporting_area"` boundary.
.level_check_containers <- function(
  containers,
  arg = "containers",
  geographic_key = "reporting_area"
) {
  if (is.null(containers)) {
    return(NULL)
  }
  if (identical(geographic_key, "polity")) {
    ok <- is.character(containers) &&
      length(containers) > 0L &&
      !anyNA(containers) &&
      all(nzchar(trimws(containers)))
    if (!ok) {
      cli::cli_abort(c(
        "{.arg {arg}} must be a non-empty character vector of container
         {.field polity_code}s, or {.val {NULL}}.",
        i = "For example {.code {arg} = \"JPN-1952-2025\"}."
      ))
    }
    return(sort(unique(trimws(containers))))
  }
  ok <- is.numeric(containers) &&
    length(containers) > 0L &&
    !anyNA(containers) &&
    all(is.finite(containers)) &&
    all(abs(containers) <= .Machine$integer.max) &&
    all(containers == trunc(containers))
  if (!ok) {
    cli::cli_abort(c(
      "{.arg {arg}} must be a non-empty vector of whole
       {.field area_code}s, or {.val {NULL}}.",
      i = "For example {.code {arg} = 110L}, Japan."
    ))
  }
  sort(unique(as.integer(containers)))
}

.level_coerce_key <- function(x, key_col) {
  if (identical(key_col, "polity_code")) as.character(x) else as.integer(x)
}

.level_encode_legacy <- function(df) {
  out <- .lv_as_clean_tibble(df)
  if (rlang::has_name(out, "area_code")) {
    out$area_code <- as.integer(out$area_code)
  }
  .spatial_encode_legacy(out)
}

.level_decode_legacy <- function(df, sort_cols = NULL) {
  out <- .spatial_decode_legacy(df)
  if (!is.null(sort_cols) && nrow(out) > 1L) {
    cols <- intersect(sort_cols, names(out))
    if (length(cols) > 0L) {
      out <- dplyr::arrange(out, dplyr::pick(dplyr::all_of(cols)))
    }
  }
  out
}

# Align non-coinciding multi-epoch intervals in cells where an active
# `support_role == "overlap"` polity (e.g. BLX-1850-1999) shares a border cell
# with a partition neighbor (e.g. FRA-1919-2025) whose breakpoints differ.
# Runs input and Policy-13 containment checks before cutting so malformed
# supports and container+descendant overlaps still abort with their exact class.
.level0_align_overlap_epochs <- function(support, active) {
  support <- .lv_as_clean_tibble(support)
  req <- c(
    "lon",
    "lat",
    "polity_code",
    "start_year",
    "end_year",
    "support_role"
  )
  if (nrow(support) == 0L || !all(req %in% names(support))) {
    return(support)
  }
  sub <- support[support$polity_code %in% active, , drop = FALSE]
  if (nrow(sub) == 0L || !any(sub$support_role == "overlap", na.rm = TRUE)) {
    return(support)
  }
  .check_polity_grid_input(sub, allow_overlap_role = TRUE)
  sub <- .filter_active_support(sub, active, year = NULL)
  if (nrow(sub) == 0L || !any(sub$support_role == "overlap", na.rm = TRUE)) {
    return(sub)
  }
  cell_key <- paste(sub$lon, sub$lat)
  ov_cells <- unique(cell_key[sub$support_role == "overlap"])
  ov_rows <- sub[cell_key %in% ov_cells, , drop = FALSE]
  clash <- ov_rows |>
    dplyr::distinct(.data$lon, .data$lat, .data$start_year, .data$end_year) |>
    dplyr::arrange(.data$lon, .data$lat, .data$start_year, .data$end_year) |>
    dplyr::mutate(
      prev_end = dplyr::lag(.data$end_year),
      .by = c("lon", "lat")
    ) |>
    dplyr::filter(!is.na(.data$prev_end), .data$start_year < .data$prev_end)
  if (nrow(clash) == 0L) {
    return(sub)
  }
  clash_keys <- unique(paste(clash$lon, clash$lat))
  touched <- cell_key %in% clash_keys
  rows <- sub[touched, , drop = FALSE]
  cut_rows <- split(rows, cell_key[touched]) |>
    purrr::map(\(df) {
      .level0_cut_intervals(df, c(df$start_year, df$end_year))
    }) |>
    purrr::list_rbind()
  dplyr::bind_rows(sub[!touched, , drop = FALSE], cut_rows)
}

# Level 0 keys cells on the container directly and admits no edge,
# so there is nothing for a container scope to select. Refused rather than
# ignored, for the same reason `containment` is.
.refuse_level0_containers <- function(containers) {
  if (is.null(containers)) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{.arg containers} is not read at {.code level = 0}.",
    x = "It scopes the containment edges a DEPTH is resolved against; level 0
         resolves none.",
    i = "Pass {.code level >= 1} to grant a depth to
         {.val {containers}}."
  ))
}

# SCOPING IS NOT SUPPRESSING. This drops the edges of containers the run did
# not ask for, and nothing else: the aggregate refusal, the support-empty
# abort and the double-claim gate all still run afterwards, on what is left.
# Runs natively on `container_code`; legacy integer `containers` are translated
# at Boundary 1 via `.level_resolve_area_scope()`.
.level_scope_containers <- function(
  edges,
  containers,
  geographic_key = "polity"
) {
  if (identical(geographic_key, "reporting_area")) {
    containers <- .level_resolve_area_scope(edges, containers)
  }
  present <- sort(unique(edges$container_code))
  if (is.null(containers)) {
    cli::cli_inform(
      "No {.arg containers} scope: every admitted containment edge is read
       ({length(present)} container{?s})."
    )
    return(edges)
  }
  absent <- setdiff(containers, present)
  if (length(absent) > 0L) {
    cli::cli_abort(
      c(
        "{length(absent)} scoped container{?s} {?has/have} no admitted
         containment edge at this depth.",
        x = "{.field polity_code}{?s}: {.val {absent}}.",
        i = "Admitted here: {.val {present}}."
      ),
      class = "whep_level_container_not_admitted"
    )
  }
  dropped <- setdiff(present, containers)
  if (length(dropped) > 0L) {
    cli::cli_inform(
      "Scoped to {length(containers)} container{?s}; {length(dropped)}
       other{?s} stay at level 0: {.val {dropped}}."
    )
  }
  dplyr::filter(edges, .data$container_code %in% containers)
}

# Boundary-1 adapter: translate legacy integer reporting `containers` onto the
# admitted `container_code` polities before native container scoping runs.
.level_resolve_area_scope <- function(edges, containers) {
  if (is.null(containers)) {
    return(NULL)
  }
  present <- sort(unique(edges$container_area_code))
  absent <- setdiff(containers, present)
  if (length(absent) > 0L) {
    cli::cli_abort(
      c(
        "{length(absent)} scoped container{?s} {?has/have} no admitted
         containment edge at this depth.",
        x = "{.field area_code}{?s}: {.val {absent}}.",
        i = "Admitted here: {.val {present}}."
      ),
      class = "whep_level_container_not_admitted"
    )
  }
  sort(unique(edges$container_code[edges$container_area_code %in% containers]))
}

# The containment edge names a member's container, which is what a DEPTH is
# resolved against; level 0 has no member. Refused rather than ignored for the
# same reason as above.
.refuse_level0_containment <- function(containment) {
  if (is.null(containment)) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{.arg containment} is not read at {.code level = 0}.",
    x = "A containment edge resolves a member's container; level 0 keys cells
         on the reporting {.field area_code} directly.",
    i = "Pass {.code level >= 1} to resolve a depth against the edge."
  ))
}

# A granted depth is year-aware by construction: it keys cells on polities the
# containment edge validates per year, and the whole point of T12 is that the
# fold to one reference year is what deletes a province. So `grid_vintage` has
# nothing to select at depth and is not read -- said out loud, and recorded as
# `"year_aware"` by `.grid_vintage_method()`, rather than left for a reader of
# `run_metadata.yaml` to discover that the run's stated vintage was the one it
# ignored. Aborting instead would make every depth run fail under the shipped
# default, which is the level-0 snapshot.
.inform_deep_vintage <- function(level, vintage_given) {
  if (!isTRUE(vintage_given)) {
    return(invisible(NULL))
  }
  cli::cli_inform(
    "{.arg grid_vintage} is not read at {.code level = {level}}: a granted
     depth is year-aware by construction."
  )
  invisible(NULL)
}

# Level 0 in the support's own interval grain: the same four operations the
# snapshot does, IN THE SAME ORDER -- re-key onto the reporting vocabulary,
# take the cell's land, drop what the vocabulary cannot express, fold the
# polities sharing a code inside one cell -- carried out per EPOCH instead of
# at one reference year.
#
# THE ORDER IS THE WHOLE POINT, and it is `.carbon_support_to_area_code()`'s:
# the denominator is the cell's WHOLE measured land, taken BEFORE any row is
# dropped. Taking it after renormalises the survivors over a smaller cell and
# hands an unkeyable polity's hectares to whoever else holds the cell -- on the
# `20260825T102349Z-1a0eb` support, 17,655 cells carry such a row. That
# absorption is invisible to a partition check, because renormalising is
# exactly what forces the shares to sum to 1; what catches it is comparing the
# kept shares against the cell's whole land, which is what the two vintages
# then agree on at 2015. Measured on that support, the level-0 read has 72,099
# rows valid at 2015; taking the denominator after the drop moves some of them
# away from the snapshot the same year has to reproduce, and hands 2015 LUH2
# cropland to countries the snapshot does not give it to -- a pure GAIN, which
# a metric scoring only losses reports as a flat zero. The counts and hectares
# once quoted here were measured on `20260827T190201Z-f82a2`, the pin that
# books inland water and ice as land (whep#1010); the rejected implementation
# has not been re-run on the sound pin, so the claim is left qualitative
# rather than carried on a number known to be off its basis.
#
# Taking one denominator across the whole interval-grain table would instead
# count each cell once per epoch, which is the trap `.level_cell_land()` was
# written for; this reuses that helper rather than restating the rule.
.polycell_grid_year_aware <- function(
  support = NULL,
  active_polities = NULL,
  reference_year = NULL
) {
  support_loaded <- support %||% read_polycell_support()
  support <- support_loaded |>
    .lv_as_clean_tibble() |>
    .level_support_intervals()
  .check_columns(
    support,
    c("lon", "lat", "cell_area_ha", "land_area_ha"),
    "support"
  )
  support <- .filter_active_support(
    support,
    active_polities,
    year = reference_year
  )
  if (
    !rlang::has_name(support, "area_code") &&
      rlang::has_name(support, "polity_code")
  ) {
    support$area_code <- NA_integer_
  }
  support <- .carbon_rekey_area_code(support)
  .check_columns(support, "area_code", "support")
  .level0_check_epochs(support)
  support <- support |>
    .level0_constant_territory() |>
    .carbon_discount_duplicates(
      by = c("lon", "lat", "start_year", "end_year")
    ) |>
    .level0_key_recorded()
  cell_land <- .level_cell_land(
    support,
    unique(support$start_year),
    target_cells = support[c("lon", "lat", "start_year")]
  )
  support |>
    .carbon_drop_unkeyed() |>
    .level0_fold_epochs() |>
    dplyr::left_join(cell_land, by = c("lon", "lat", "start_year")) |>
    .level0_attach_share() |>
    whep_carry_access(support_loaded)
}

# Key a polity the reporting vocabulary cannot express on the code the
# recorded mapping gives it, in the years it gives it (whep#1318).
#
# `inst/extdata/polity_cell_support_map.csv` holds the rules decided with the
# maintainer on whep#1196 for the nitrogen path's year-aware support. Five of
# its polities have no reporting code: North and South Vietnam (237,
# 1954-1974), the Mutawakkilite Kingdom and Aden (249, 1918-1961) and the
# Azerbaijan SSR (the USSR, 228, 1961-1990). The national tables carry 237 and
# 249 in those years, and on the `20260907T111653Z-e654d` support the grid held
# no cell for either: 6.28 Mha of Viet Nam's and 1.31 Mha of Yemen's 1961
# harvested area had nowhere to land. The windows first opened at 1961, where
# FAOSTAT starts; the national tables reach back further, and 5.05-6.28 Mha of
# Viet Nam's 1954-1960 and 1.27-1.43 Mha of Yemen's 1918-1960 harvested area a
# year stayed without a cell until they were widened to the members' own
# starts (whep#1317). `.level0_lineage_rekey()` reads the same rows on the
# national side.
#
# Only an UNKEYED polity takes a recorded code here. The nitrogen path also
# re-keys polities that have one -- Belgium and Luxembourg onto 15, the Baltic
# SSRs onto the USSR -- because its national tables follow FAOSTAT's reporting
# units; the spatialization's crop table is on constant territory and reports
# 255, 256 and 63 in those years, so re-keying them would take the cells those
# rows need. The Azerbaijan SSR lies over the USSR's own claim, so its doubled
# land has already left through `.carbon_discount_duplicates()`; only what is
# left of it is keyed here.
#
# A recorded window can open inside an epoch -- ADE-1839-1967 is keyed from
# 1918 only -- so every row of a cell the mapping touches is cut at the
# windows' bounds. Cutting all of them keeps the cell's intervals coinciding or
# disjoint, which the per-epoch denominator relies on, and the pieces carry the
# row's values unchanged, so no year moves except where a code is supplied.
.level0_key_recorded <- function(support, map = .cell_polity_support_map()) {
  if (!rlang::has_name(support, "polity_code")) {
    return(support)
  }
  unkeyed <- unique(support$polity_code[is.na(support$area_code)])
  map <- dplyr::filter(map, .data$polity_code %in% unkeyed)
  if (nrow(map) == 0L) {
    return(support)
  }
  cell <- paste(support$lon, support$lat)
  touched <- cell %in% cell[support$polity_code %in% map$polity_code]
  rows <- .level0_cut_intervals(
    support[touched, , drop = FALSE],
    c(map$start_year, map$end_year)
  )
  code <- .cpy_recorded_code(
    rows$polity_code,
    rows$start_year,
    rows$end_year,
    map
  )
  keyed <- is.na(rows$area_code) & !is.na(code)
  rows$area_code[keyed] <- code[keyed]
  .level0_inform_recorded(rows[keyed, , drop = FALSE])
  dplyr::bind_rows(support[!touched, , drop = FALSE], rows)
}

# Place a reporting area on its modern territory's cells in the years the
# recorded mapping says the support carries no predecessor for it (whep#1317).
#
# Yemen (249) is the one such row: from 1962 the Mutawakkilite Kingdom has
# ended, Aden ends in 1963, and North and South Yemen have no geometry, so
# `inst/extdata/polity_cell_support_map.csv` records `constant_territory`
# onto YEM-1990-2025 for 1962-1989 -- a decision taken with the maintainer on
# whep#1196 and applied by the nitrogen path in `.cpy_rows_at_year`. Without
# it the level-0 grid had no 249 cell in those years, and 1.02-1.45 Mha of
# harvested area a year was dropped (`20260907T111653Z-e654d` support).
#
# The polity is read at its own first year, as `.cpy_rows_at_year()` does: the
# support splits a polycell at every breakpoint a neighbour introduces, and
# taking every piece would inject such a polycell once per piece. The window
# ends where the polity itself starts, so no year holds it twice. Every row of
# a touched cell is then cut at all the bounds in those cells, which keeps the
# intervals coinciding or disjoint for the per-epoch denominator; a claim
# still standing in the window (Aden in 1962) is then a second count of the
# same ground and leaves through `.carbon_discount_duplicates()`.
.level0_constant_territory <- function(
  support,
  map = .cell_polity_support_map()
) {
  if (!rlang::has_name(support, "polity_code")) {
    return(support)
  }
  map <- dplyr::filter(
    map,
    .data$rule == "constant_territory",
    .data$polity_code %in% support$polity_code
  )
  if (nrow(map) == 0L) {
    return(support)
  }
  injected <- .level0_injected_rows(support, map)
  if (nrow(injected) == 0L) {
    return(support)
  }
  cell <- paste(support$lon, support$lat)
  touched <- cell %in% paste(injected$lon, injected$lat)
  rows <- dplyr::bind_rows(support[touched, , drop = FALSE], injected)
  rows <- .level0_cut_intervals(rows, c(rows$start_year, rows$end_year))
  pairs <- unique(paste(map$polity_code, map$area_code, sep = " -> "))
  cli::cli_inform(c(
    i = "{.file polity_cell_support_map.csv} places
         {cli::qty(length(pairs))}{?a reporting area/reporting areas} on
         {?its/their} modern cells: {.val {pairs}}."
  ))
  dplyr::bind_rows(support[!touched, , drop = FALSE], rows)
}

# The constant_territory polity's first-year polycells, re-dated to each
# recorded window and keyed on the window's code.
.level0_injected_rows <- function(support, map) {
  support |>
    dplyr::filter(.data$polity_code %in% map$polity_code) |>
    dplyr::filter(
      .data$start_year == min(.data$start_year),
      .by = "polity_code"
    ) |>
    dplyr::mutate(own_start = .data$start_year) |>
    dplyr::select(-"start_year", -"end_year", -"area_code") |>
    dplyr::inner_join(
      dplyr::select(map, "polity_code", "area_code", "start_year", "end_year"),
      by = "polity_code",
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(end_year = pmin(.data$end_year, .data$own_start)) |>
    dplyr::filter(.data$start_year < .data$end_year) |>
    dplyr::select(-"own_start")
}

# Cut each row's interval at every break strictly inside it.
.level0_cut_intervals <- function(rows, breaks) {
  n <- nrow(rows)
  if (n == 0L) {
    return(rows)
  }
  breaks <- sort(unique(as.integer(breaks[!is.na(breaks)])))
  if (length(breaks) == 0L) {
    return(rows)
  }
  from <- as.integer(rows$start_year)
  to <- as.integer(rows$end_year)
  lo <- dplyr::if_else(
    is.na(from),
    1L,
    findInterval(from, breaks) + 1L
  )
  hi <- dplyr::if_else(
    is.na(to),
    length(breaks),
    findInterval(as.numeric(to) - 1, breaks)
  )
  n_in <- pmax(0L, hi - lo + 1L)
  if (all(n_in == 0L)) {
    return(rows)
  }
  n_seg <- n_in + 1L
  tot <- sum(n_seg)
  out <- rows[rep.int(seq_len(n), n_seg), , drop = FALSE]
  row_start <- cumsum(c(1L, n_seg[-n]))
  row_end <- row_start + n_seg - 1L
  has_in <- which(n_in > 0L)
  in_breaks <- breaks[sequence(n_in[has_in], from = lo[has_in])]
  new_start <- integer(tot)
  new_end <- integer(tot)
  new_start[row_start] <- from
  new_end[row_end] <- to
  s_pos <- sequence(n_in[has_in], from = row_start[has_in] + 1L)
  e_pos <- sequence(n_in[has_in], from = row_start[has_in])
  new_start[s_pos] <- in_breaks
  new_end[e_pos] <- in_breaks
  out$start_year <- new_start
  out$end_year <- new_end
  out
}

.level0_inform_recorded <- function(keyed) {
  if (nrow(keyed) == 0L) {
    return(invisible(NULL))
  }
  n_rows <- nrow(keyed)
  pairs <- keyed |>
    dplyr::distinct(.data$polity_code, .data$area_code) |>
    dplyr::arrange(.data$polity_code)
  cli::cli_inform(c(
    i = "{cli::qty(n_rows)}{n_rows} polycell{?s} with no reporting code keyed
         by {.file polity_cell_support_map.csv}:
         {.val {paste(pairs$polity_code, pairs$area_code, sep = ' -> ')}}."
  ))
}

# The per-epoch denominator is looked up by interval-START year, which is exact
# only where the intervals inside one cell either coincide or are disjoint:
# then every row valid at a start year covers the same epoch, and the cell's
# land is constant across it. Where two intervals overlap without coinciding,
# the row whose interval starts alone gets a denominator taken over fewer rows
# than its neighbour's, and the cell is claimed more than once with nothing
# downstream able to see it.
#
# The shipped support has no such cell, but `support` is an exported argument
# and the snapshot path -- which reads one reference year and never faces the
# question -- refuses a caller's table outright rather than resolving it. So
# this refuses too. Only the level-0 read is guarded: at a granted depth the
# nested support shape carries a container's own row BESIDE its members'
# (`.level_share_nested()` needs exactly that), where overlap is the design.
.level0_check_epochs <- function(support) {
  if (nrow(support) <= 1L) {
    return(invisible(NULL))
  }
  dt <- unique(data.table::data.table(
    lon = support$lon,
    lat = support$lat,
    start_year = support$start_year,
    end_year = support$end_year
  ))
  m <- nrow(dt)
  if (m <= 1L) {
    return(invisible(NULL))
  }
  data.table::setorderv(dt, c("lon", "lat", "start_year", "end_year"))
  same <- dt[["lon"]][-1L] == dt[["lon"]][-m] &
    dt[["lat"]][-1L] == dt[["lat"]][-m]
  hit <- which(same & dt[["start_year"]][-1L] < dt[["end_year"]][-m])
  if (length(hit) == 0L) {
    return(invisible(NULL))
  }
  w_i <- hit[[1L]] + 1L
  p_i <- hit[[1L]]
  n_clash <- length(hit)
  w_lon <- dt[["lon"]][[w_i]]
  w_lat <- dt[["lat"]][[w_i]]
  w_ps <- dt[["start_year"]][[p_i]]
  w_pe <- dt[["end_year"]][[p_i]]
  w_sy <- dt[["start_year"]][[w_i]]
  w_ey <- dt[["end_year"]][[w_i]]
  cli::cli_abort(
    c(
      "{n_clash} cell{?s} hold validity intervals that overlap without
       coinciding.",
      x = "First: ({w_lon}, {w_lat}) holds
           {w_ps}-{w_pe} beside
           {w_sy}-{w_ey}.",
      i = "The year-aware land share is taken per interval-start year, so a
           partial overlap gives the two rows different denominators and the
           cell is claimed more than once.",
      i = "Split the intervals so that within a cell they coincide or are
           disjoint, or read the support at one year with
           {.code grid_vintage = \"snapshot_2015\"}."
    ),
    class = "whep_level0_overlapping_epochs"
  )
}

# `.carbon_fold_area_code()`'s fold with the epoch in the key: two polities
# sharing a reporting code inside one cell are summed only where their validity
# intervals coincide, so a successor is not added to its own predecessor.
.level0_fold_epochs <- function(support) {
  keys <- c("lon", "lat", "area_code", "start_year", "end_year")
  cols <- c(keys, "cell_area_ha", "land_area_ha")
  is_dup <- vctrs::vec_duplicate_detect(support[keys])
  if (!any(is_dup)) {
    return(tibble::as_tibble(support[, cols, drop = FALSE]))
  }
  dup_rows <- support[is_dup, , drop = FALSE]
  first_dup <- vctrs::vec_duplicate_id(dup_rows[keys]) ==
    seq_len(nrow(dup_rows))
  folded_dup <- dup_rows |>
    dplyr::summarise(
      land_area_ha = sum(land_area_ha, na.rm = TRUE),
      n_polities = dplyr::n(),
      .by = c("lon", "lat", "area_code", "start_year", "end_year")
    )
  folded_dup$cell_area_ha <- dup_rows$cell_area_ha[first_dup]
  .carbon_warn_fold(folded_dup, support)
  pos_s <- which(!is_dup)
  if (length(pos_s) == 0L) {
    return(tibble::as_tibble(folded_dup[, cols, drop = FALSE]))
  }
  pos_d <- which(is_dup)[first_dup]
  out <- dplyr::bind_rows(
    support[pos_s, cols, drop = FALSE],
    folded_dup[, cols, drop = FALSE]
  )
  tibble::as_tibble(out[order(c(pos_s, pos_d)), , drop = FALSE])
}

# `.carbon_attach_land_share()` at epoch grain, and the same treatment of a
# cell with no measured land: dropped, because a zero denominator has no share
# to take, and reported rather than divided.
.level0_attach_share <- function(grid) {
  dry <- dplyr::filter(
    grid,
    is.na(.data$cell_land_ha) | .data$cell_land_ha <= 0
  )
  if (nrow(dry) > 0L) {
    cli::cli_warn(
      "{dplyr::n_distinct(dry$lon, dry$lat)} cell{?s} hold no land in at
       least one epoch and carry no allocation; dropped from the grid."
    )
  }
  grid |>
    dplyr::filter(!is.na(.data$cell_land_ha), .data$cell_land_ha > 0) |>
    dplyr::mutate(cell_area_frac = .data$land_area_ha / .data$cell_land_ha) |>
    dplyr::select(
      "lon",
      "lat",
      "area_code",
      "cell_area_ha",
      "land_area_ha",
      "cell_area_frac",
      "start_year",
      "end_year"
    )
}

# --- The containment edge ----------------------------------------------------

# Admit the edges whose member sits at exactly `level` steps inside a
# non-aggregate container (and, for legacy `"reporting_area"` reads, one with
# a single reporting code).
.level_admit_edges <- function(
  containment,
  level,
  geographic_key = "polity"
) {
  .check_columns(
    containment,
    c("member_code", "container_code", "start_year", "end_year"),
    "containment"
  )
  edges <- containment |>
    dplyr::mutate(
      start_year = as.integer(start_year),
      end_year = as.integer(end_year)
    ) |>
    dplyr::filter(!is.na(member_code), !is.na(container_code))
  edges <- .level_drop_aggregates(edges)
  depth <- .level_edge_depth(edges)
  edges <- edges |>
    dplyr::mutate(level = depth[match(member_code, names(depth))]) |>
    dplyr::filter(level == .env$level)
  if (nrow(edges) == 0L) {
    cli::cli_abort(
      c(
        "No containment edge places a polity at depth {level}.",
        i = "Depths present: {.val {sort(unique(depth))}}."
      ),
      class = "whep_level_no_edges"
    )
  }
  .level_resolve_containers(edges, geographic_key = geographic_key)
}

# Drop aggregate reporting containers (Policy 2, e.g. CANUSA-1886-1949 or
# ROW-1850-2025) BEFORE computing containment depth so an unadmitted aggregate
# umbrella cannot shift a real country's depth-1 units (such as USA-1867-1959's
# states) to depth 2.
.level_drop_aggregates <- function(edges) {
  types <- .level_polity_types()
  polity_type <- types$polity_type[match(
    edges$container_code,
    types$polity_code
  )]
  drop_agg <- polity_type %in% "aggregate"
  if (any(drop_agg)) {
    .level_warn_dropped_edges(
      edges,
      drop_type = drop_agg,
      drop_code = rep(FALSE, nrow(edges)),
      reporting = FALSE
    )
    edges <- edges[!drop_agg, , drop = FALSE]
  }
  if (nrow(edges) == 0L) {
    cli::cli_abort(
      "No containment edge has an admitted non-aggregate container.",
      class = "whep_level_no_edges"
    )
  }
  edges
}

# Depth by walking the edge set: a member whose container is itself a member is
# one step deeper. Bounded by the number of distinct members, so a cycle in the
# edge table aborts instead of looping.
.level_edge_depth <- function(edges) {
  members <- unique(edges$member_code)
  depth <- rep(NA_integer_, length(members))
  names(depth) <- members
  # Depth is a property of the MEMBER, so the first container found for it
  # decides: a member listed inside two containers at different depths would be
  # at two depths at once, which the vocabulary does not express.
  parent <- edges$container_code[match(members, edges$member_code)]
  # A container that is never itself a member is the root the walk stops on.
  depth[!(parent %in% members)] <- 1L
  for (step in seq_along(members)) {
    if (!anyNA(depth)) {
      break
    }
    depth[is.na(depth)] <- depth[parent[is.na(depth)]] + 1L
  }
  if (anyNA(depth)) {
    cli::cli_abort(c(
      "{sum(is.na(depth))} containment edge{?s} form a cycle.",
      x = "Member{?s}: {.val {names(depth)[is.na(depth)]}}.",
      i = "A member cannot contain, directly or transitively, its container."
    ))
  }
  depth
}

# Resolve admitted containers natively on `polity_code`, refusing aggregate
# containers (Policy 2). Under `geographic_key = "reporting_area"`, attach the
# Boundary-1 reporting code through `.level_container_area_code()` (walking
# `whep::polities$successor` forward for pre-1961 containers like
# `USA-1867-1959` and `JPN-1945-1952` while refusing splits like
# `AUH-1908-1918`).
.level_resolve_containers <- function(edges, geographic_key = "polity") {
  types <- .level_polity_types()
  edges <- dplyr::mutate(
    edges,
    polity_type = types$polity_type[match(container_code, types$polity_code)]
  )
  drop_type <- edges$polity_type %in% "aggregate"
  reporting <- identical(geographic_key, "reporting_area")
  if (reporting) {
    edges <- dplyr::mutate(
      edges,
      container_area_code = .level_container_area_code(container_code)
    )
    drop_code <- is.na(edges$container_area_code)
  } else {
    drop_code <- rep(FALSE, nrow(edges))
  }
  if (any(drop_type | drop_code)) {
    .level_warn_dropped_edges(edges, drop_type, drop_code, reporting)
  }
  kept <- edges[!(drop_type | drop_code), , drop = FALSE]
  if (nrow(kept) == 0L) {
    cli::cli_abort(
      "No containment edge has an admitted non-aggregate container.",
      class = "whep_level_no_edges"
    )
  }
  keep_cols <- c(
    "member_code",
    "container_code",
    if (reporting) "container_area_code",
    "level",
    "start_year",
    "end_year"
  )
  dplyr::select(kept, dplyr::all_of(keep_cols))
}

.level_container_area_code <- function(container_code) {
  direct <- .polity_reporting_area_code(container_code)
  miss <- which(is.na(direct) & !is.na(container_code))
  if (length(miss) == 0L) {
    return(direct)
  }
  p <- whep::polities
  codes <- as.character(.subset2(p, "polity_code"))
  succ_raw <- as.character(.subset2(p, "successor"))
  succ_map <- stats::setNames(
    lapply(succ_raw, function(s) {
      if (is.na(s) || !nzchar(trimws(s))) {
        return(character(0))
      }
      parts <- trimws(strsplit(s, ";", fixed = TRUE)[[1L]])
      parts[nzchar(parts)]
    }),
    codes
  )
  lookup <- .polity_area_code_lookup()
  area_by_code <- stats::setNames(lookup$area_code, lookup$polity_code)

  u_miss <- unique(container_code[miss])
  walked <- vapply(
    u_miss,
    function(code) {
      visited <- character(0)
      frontier <- code
      found <- integer(0)
      while (length(frontier) > 0L) {
        frontier <- setdiff(unique(frontier), visited)
        if (length(frontier) == 0L) {
          break
        }
        visited <- c(visited, frontier)
        hits <- unname(area_by_code[frontier])
        found <- unique(c(found, hits[!is.na(hits)]))
        if (length(found) > 1L) {
          return(NA_integer_)
        }
        unmapped <- frontier[is.na(hits)]
        if (length(unmapped) == 0L) {
          break
        }
        frontier <- unlist(succ_map[unmapped], use.names = FALSE)
      }
      if (length(found) == 1L) as.integer(found) else NA_integer_
    },
    integer(1)
  )
  direct[miss] <- unname(walked[match(container_code[miss], u_miss)])
  direct
}

.level_polity_types <- function() {
  p <- whep::polities
  types <- tibble::tibble(
    polity_code = as.character(.subset2(p, "polity_code")),
    polity_type = as.character(.subset2(p, "polity_type"))
  ) |>
    dplyr::distinct(.data$polity_code, .data$polity_type)
  dup <- unique(types$polity_code[duplicated(types$polity_code)])
  if (length(dup) > 0L) {
    cli::cli_abort(c(
      "{.field polities} gives {length(dup)} polit{?y/ies} more than one
       {.field polity_type}.",
      x = "{.val {dup}}."
    ))
  }
  types
}

.level_warn_dropped_edges <- function(
  edges,
  drop_type,
  drop_code,
  reporting = TRUE
) {
  aggregates <- unique(edges$container_code[drop_type])
  unnamed <- unique(edges$container_code[drop_code & !drop_type])
  bullets <- c(
    "!" = "{sum(drop_type | drop_code)} containment edge{?s} {?is/are} not
           admitted at this depth."
  )
  if (length(aggregates) > 0L) {
    bullets <- c(
      bullets,
      "*" = "{length(aggregates)} aggregate container{?s}: {.val {aggregates}}."
    )
  }
  if (isTRUE(reporting)) {
    bullets <- c(
      bullets,
      "*" = "{length(unnamed)} container{?s} with no single reporting
             {.field area_code}: {.val {unnamed}}."
    )
  }
  cli::cli_warn(c(
    bullets,
    i = "Their members stay folded into whatever level 0 reports."
  ))
}

# --- Support rows at a depth -------------------------------------------------

# The support rows of the admitted members, intersected with the edge's own
# validity. A member may sit inside several successive containers (Japan's
# prefectures span four Japanese epochs), so one support row can yield one row
# per overlapping edge; that is the point, since the container -- and therefore
# the reporting code the row is filed under -- is what changes.
.level_support_units <- function(support, edges, level) {
  .check_columns(
    support,
    c("lon", "lat", "polity_code", "cell_area_ha", "land_area_ha"),
    "support"
  )
  units <- support |>
    dplyr::inner_join(
      edges,
      by = dplyr::join_by(polity_code == member_code),
      relationship = "many-to-many",
      suffix = c("", "_edge")
    ) |>
    dplyr::mutate(
      start_year = pmax(start_year, start_year_edge),
      end_year = pmin(end_year, end_year_edge)
    ) |>
    dplyr::filter(start_year < end_year)
  if (nrow(units) == 0L) {
    cli::cli_abort(
      c(
        "The support carries no cells for any polity at depth {level}.",
        i = "{dplyr::n_distinct(edges$member_code)} member{?s} were looked
             for; the support holds
             {dplyr::n_distinct(support$polity_code)} polit{?y/ies}.",
        i = "Regenerate the polycell support so it carries the granted
             depth; see {.fn build_polycell_support}."
      ),
      class = "whep_level_support_empty"
    )
  }
  units
}

# The bounds a row with no validity interval is given. One place decides them,
# so the sweep that places events and the reports that read them back cannot
# disagree about which year means "no bound was given".
.level_open_interval <- function() {
  c(start = -2147483647L, end = 2147483647L)
}

# A bound the layer never gave is REPORTED as `NA`, not as the sentinel the
# sweep needs: a reader of the unclaimed-land or ragged-coverage attribute is
# not asked to recognise 2147483647 as "no end".
.level_open_to_na <- function(years) {
  dplyr::if_else(
    years %in% .level_open_interval(),
    NA_integer_,
    as.integer(years)
  )
}

# A support with no validity interval is a single-epoch table; give it the open
# interval rather than treating a missing bound as year zero.
.level_support_intervals <- function(support) {
  open <- .level_open_interval()
  if (!rlang::has_name(support, "start_year")) {
    support$start_year <- NA_integer_
  }
  if (!rlang::has_name(support, "end_year")) {
    support$end_year <- NA_integer_
  }
  support |>
    dplyr::mutate(
      start_year = dplyr::coalesce(as.integer(start_year), open[["start"]]),
      end_year = dplyr::coalesce(as.integer(end_year), open[["end"]])
    )
}

# --- The share of the physical cell ------------------------------------------

.level_attach_cell_share <- function(
  units,
  support,
  double_claim,
  geographic_key = "polity"
) {
  nested_col <- intersect(.level_container_frac_cols(), names(support))
  if (length(nested_col) > 0L) {
    return(.level_share_nested(
      units,
      support,
      nested_col[[1L]],
      geographic_key = geographic_key
    ))
  }
  .level_check_no_double_claim(units, support, double_claim)
  cell_land <- .level_cell_land(
    support,
    unique(units$start_year),
    target_cells = units[c("lon", "lat", "start_year")]
  )
  units |>
    dplyr::left_join(cell_land, by = c("lon", "lat", "start_year")) |>
    .level_drop_dry_cells() |>
    dplyr::mutate(cell_area_frac = land_area_ha / cell_land_ha) |>
    .level_finish_grid(geographic_key = geographic_key)
}

# THE SAME TREATMENT `.level0_attach_share()` GIVES A CELL WITH NO LAND, which
# is where the reasoning is stated: a zero denominator has no share to take, so
# the cell is dropped and reported rather than divided. A polycell that is
# entirely inland water or ice measures zero land legitimately -- Chilean
# fjords, Magallanes ice, Quintana Roo lagoons -- and `0 / 0` is `NaN`, which
# `.level_finish_grid()`'s bound then refuses, aborting a whole depth read over
# cells that can hold no cropland in the first place. Measured on an
# eight-country support built from the 2026-09-09 polity snapshot: 30 cells,
# 136 compartments, 0.3% of the rows.
.level_drop_dry_cells <- function(grid) {
  dry <- dplyr::filter(
    grid,
    is.na(.data$cell_land_ha) | .data$cell_land_ha <= 0
  )
  if (nrow(dry) > 0L) {
    cli::cli_warn(
      "{dplyr::n_distinct(dry$lon, dry$lat)} cell{?s} hold no land in at
       least one interval and carry no allocation; dropped from the grid."
    )
  }
  dplyr::filter(grid, !is.na(.data$cell_land_ha), .data$cell_land_ha > 0)
}

#' Column names that hold a unit's share of its CONTAINER, not of the cell.
#'
#' Present only on a support that delivers within-container partitions. The
#' share of the physical cell is then the composition `f_unit x f_container`,
#' never the column itself: read as a cell share it would hand a province the
#' whole of its country's cell.
#' @noRd
.level_container_frac_cols <- function() {
  c("container_area_frac", "container_frac", "parent_frac")
}

# Nested support: the container keeps its own row (that is where `f_container`
# is measured) and the unit's column is a share of it.
.level_share_nested <- function(
  units,
  support,
  frac_col,
  geographic_key = "polity"
) {
  years <- unique(units$start_year)
  cell_land <- .level_cell_land(
    support,
    years,
    target_cells = units[c("lon", "lat", "start_year")]
  )
  container_land <- .level_container_land(support, years)
  out <- units |>
    dplyr::left_join(cell_land, by = c("lon", "lat", "start_year")) |>
    dplyr::left_join(
      container_land,
      by = c("lon", "lat", "container_code", "start_year")
    )
  if (anyNA(out$container_land_ha)) {
    cli::cli_abort(
      c(
        "{sum(is.na(out$container_land_ha))} unit row{?s} have no container
         row in the same cell.",
        x = "A within-container share ({.field {frac_col}}) can only be
             composed where the container's own land is measured.",
        i = "Either supply the container rows or publish absolute
             {.field land_area_ha} per unit."
      ),
      class = "whep_level_container_missing"
    )
  }
  out <- .level_drop_dry_cells(out)
  cli::cli_inform(
    "Support carries {.field {frac_col}}: composing the unit's share of its
     container with the container's share of the cell."
  )
  out |>
    dplyr::mutate(
      cell_area_frac = .data[[frac_col]] *
        (.data$container_land_ha / .data$cell_land_ha)
    ) |>
    .level_finish_grid(geographic_key = geographic_key)
}

# The cell's whole measured land, evaluated once per interval-start year the
# unit set uses. `.carbon_attach_land_share()` takes the same denominator at one
# reference year; in interval grain it has to be taken per epoch, because
# summing an interval-grain table whole counts each cell once per epoch.
.level_cell_land <- function(
  support,
  years,
  target_cells = NULL,
  active_polities = NULL
) {
  yrs <- sort(unique(years))
  if (length(yrs) == 0L) {
    return(tibble::tibble())
  }
  if (!is.null(active_polities)) {
    support <- .filter_active_support(support, active_polities, year = yrs)
  }
  if (nrow(support) == 0L) {
    return(.level_cell_land_empty(support, yrs))
  }
  if ("year" %in% names(support)) {
    return(.level_cell_land_by_year(support, yrs))
  }

  start_col <- intersect(
    c("valid_from", "start_year", "from_year"),
    names(support)
  )
  end_col <- intersect(
    c("valid_to", "end_year", "to_year"),
    names(support)
  )
  if (length(start_col) == 0L && length(end_col) == 0L) {
    return(.level_cell_land_static(support, yrs, target_cells))
  }
  .level_cell_land_intervals(
    support,
    yrs,
    start_col,
    end_col,
    target_cells
  )
}

.level_cell_land_empty <- function(support, yrs) {
  tibble::tibble(
    lon = support$lon[0L],
    lat = support$lat[0L],
    cell_land_ha = numeric(),
    start_year = yrs[0L]
  )
}

.level_cell_land_by_year <- function(support, yrs) {
  keep <- which(support$year %in% yrs)
  if (length(keep) == 0L) {
    return(.level_cell_land_empty(support, yrs))
  }
  dt <- data.table::data.table(
    lon = support$lon[keep],
    lat = support$lat[keep],
    land_area_ha = support$land_area_ha[keep],
    start_year = yrs[match(support$year[keep], yrs)]
  )
  out <- dt[,
    list(cell_land_ha = sum(land_area_ha, na.rm = TRUE)),
    by = c("lon", "lat", "start_year")
  ]
  data.table::setcolorder(out, c("lon", "lat", "cell_land_ha", "start_year"))
  data.table::setorderv(out, "start_year")
  data.table::setDF(out)
  tibble::as_tibble(out)
}

.level_cell_land_static <- function(support, yrs, target_cells = NULL) {
  dt <- data.table::data.table(
    lon = support$lon,
    lat = support$lat,
    land_area_ha = support$land_area_ha
  )
  base <- dt[,
    list(cell_land_ha = sum(land_area_ha, na.rm = TRUE)),
    by = c("lon", "lat")
  ]
  if (!is.null(target_cells)) {
    keys_dt <- unique(data.table::data.table(
      lon = target_cells$lon,
      lat = target_cells$lat,
      start_year = target_cells$start_year
    ))
    yr_idx <- match(keys_dt$start_year, yrs)
    keep <- which(!is.na(yr_idx))
    if (length(keep) == 0L) {
      return(.level_cell_land_empty(support, yrs))
    }
    keys_dt <- keys_dt[keep]
    data.table::set(keys_dt, j = "start_year", value = yrs[yr_idx[keep]])
    out <- base[keys_dt, on = c("lon", "lat"), nomatch = 0L]
    data.table::setcolorder(out, c("lon", "lat", "cell_land_ha", "start_year"))
    data.table::setDF(out)
    return(tibble::as_tibble(out))
  }
  m <- nrow(base)
  idx <- rep.int(seq_len(m), length(yrs))
  tibble::tibble(
    lon = base$lon[idx],
    lat = base$lat[idx],
    cell_land_ha = base$cell_land_ha[idx],
    start_year = rep(yrs, each = m)
  )
}

.level_cell_land_intervals <- function(
  support,
  yrs,
  start_col,
  end_col,
  target_cells = NULL
) {
  n <- nrow(support)
  start_vals <- if (length(start_col) > 0L) {
    support[[start_col[[1L]]]]
  } else {
    rep(-Inf, n)
  }
  end_vals <- if (length(end_col) > 0L) {
    support[[end_col[[1L]]]]
  } else {
    rep(Inf, n)
  }
  start_vals[is.na(start_vals)] <- -Inf
  end_vals[is.na(end_vals)] <- Inf

  lo <- findInterval(start_vals, yrs, left.open = TRUE) + 1L
  hi <- findInterval(end_vals, yrs, left.open = TRUE)

  is_native_polity <- rlang::has_name(support, "polity_code") &&
    !rlang::has_name(support, "area_code")
  if (!is_native_polity) {
    max_end <- max(end_vals, na.rm = TRUE)
    if (is.finite(max_end) && max_end %in% yrs) {
      open_ended <- .open_ended_intervals(
        start_vals,
        end_vals,
        .compartment_interval_groups(support)
      )
      inc_open <- which(open_ended)
      if (length(inc_open) > 0L) {
        hi[inc_open] <- findInterval(end_vals[inc_open], yrs)
      }
    }
  }

  keep <- which(lo <= hi)
  if (length(keep) == 0L) {
    return(.level_cell_land_empty(support, yrs))
  }

  dt <- data.table::data.table(
    lon = support$lon[keep],
    lat = support$lat[keep],
    land_area_ha = support$land_area_ha[keep],
    lo = lo[keep],
    hi = hi[keep]
  )
  collapsed <- dt[,
    list(cell_land_ha = sum(land_area_ha, na.rm = TRUE)),
    by = c("lon", "lat", "lo", "hi")
  ]
  has_overlap <- .level_has_interval_overlap(collapsed)

  if (!is.null(target_cells)) {
    return(.level_cell_land_at_keys(collapsed, yrs, target_cells, has_overlap))
  }

  m <- nrow(collapsed)
  lens <- collapsed$hi - collapsed$lo + 1L
  exp_idx <- rep.int(seq_len(m), lens)
  yr_idx <- sequence(lens, from = collapsed$lo)
  if (!has_overlap) {
    return(tibble::tibble(
      lon = collapsed$lon[exp_idx],
      lat = collapsed$lat[exp_idx],
      cell_land_ha = collapsed$cell_land_ha[exp_idx],
      start_year = yrs[yr_idx]
    ))
  }

  exp_dt <- data.table::data.table(
    lon = collapsed$lon[exp_idx],
    lat = collapsed$lat[exp_idx],
    cell_land_ha = collapsed$cell_land_ha[exp_idx],
    start_year = yrs[yr_idx]
  )
  out <- exp_dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "start_year"),
    .SDcols = "cell_land_ha"
  ]
  data.table::setcolorder(out, c("lon", "lat", "cell_land_ha", "start_year"))
  data.table::setDF(out)
  tibble::as_tibble(out)
}

.level_has_interval_overlap <- function(collapsed) {
  m <- nrow(collapsed)
  if (m <= 1L) {
    return(FALSE)
  }
  if (anyNA(collapsed$lon) || anyNA(collapsed$lat)) {
    return(TRUE)
  }
  data.table::setorderv(collapsed, c("lon", "lat", "lo", "hi"))
  same_cell <- collapsed$lon[-1L] == collapsed$lon[-m] &
    collapsed$lat[-1L] == collapsed$lat[-m]
  any(same_cell & collapsed$lo[-1L] <= collapsed$hi[-m])
}

.level_cell_land_at_keys <- function(
  collapsed,
  yrs,
  target_cells,
  has_overlap
) {
  keys_df <- vctrs::vec_unique(tibble::new_tibble(
    list(
      lon = target_cells$lon,
      lat = target_cells$lat,
      start_year = target_cells$start_year
    ),
    nrow = nrow(target_cells)
  ))
  yr_idx <- match(keys_df$start_year, yrs)
  keep <- which(!is.na(yr_idx))
  if (length(keep) == 0L) {
    return(.level_cell_land_empty(collapsed, yrs))
  }
  k_lon <- keys_df$lon[keep]
  k_lat <- keys_df$lat[keep]
  k_yidx <- yr_idx[keep]
  k_syr <- yrs[k_yidx]
  if (!has_overlap) {
    # When cell intervals are disjoint, an equi-match on lo == yr_idx finds the
    # unique match for aligned start years in O(N); only staggered keys fall
    # back to the non-equi range join.
    q_df <- tibble::new_tibble(
      list(lon = k_lon, lat = k_lat, lo = k_yidx),
      nrow = length(keep)
    )
    c_df <- tibble::new_tibble(
      list(
        lon = collapsed[["lon"]],
        lat = collapsed[["lat"]],
        lo = collapsed[["lo"]]
      ),
      nrow = nrow(collapsed)
    )
    eq_idx <- vctrs::vec_match(q_df, c_df)
    hit_eq <- !is.na(eq_idx)
    if (all(hit_eq)) {
      return(tibble::new_tibble(
        list(
          lon = k_lon,
          lat = k_lat,
          cell_land_ha = collapsed[["cell_land_ha"]][eq_idx],
          start_year = k_syr
        ),
        nrow = length(keep)
      ))
    }
    miss_pos <- which(!hit_eq)
    miss_keys <- data.table::data.table(
      lon = k_lon[miss_pos],
      lat = k_lat[miss_pos],
      yr_idx = k_yidx[miss_pos],
      start_year = k_syr[miss_pos]
    )
    miss_j <- collapsed[
      miss_keys,
      on = c("lon", "lat", "lo<=yr_idx", "hi>=yr_idx"),
      nomatch = 0L
    ]
    if (!any(hit_eq)) {
      if (nrow(miss_j) == 0L) {
        return(.level_cell_land_empty(collapsed, yrs))
      }
      return(tibble::new_tibble(
        list(
          lon = miss_j[["lon"]],
          lat = miss_j[["lat"]],
          cell_land_ha = miss_j[["cell_land_ha"]],
          start_year = miss_j[["start_year"]]
        ),
        nrow = nrow(miss_j)
      ))
    }
    eq_pos <- which(hit_eq)
    if (nrow(miss_j) == 0L) {
      return(tibble::new_tibble(
        list(
          lon = k_lon[eq_pos],
          lat = k_lat[eq_pos],
          cell_land_ha = collapsed[["cell_land_ha"]][eq_idx[eq_pos]],
          start_year = k_syr[eq_pos]
        ),
        nrow = length(eq_pos)
      ))
    }
    return(tibble::new_tibble(
      list(
        lon = c(k_lon[eq_pos], miss_j[["lon"]]),
        lat = c(k_lat[eq_pos], miss_j[["lat"]]),
        cell_land_ha = c(
          collapsed[["cell_land_ha"]][eq_idx[eq_pos]],
          miss_j[["cell_land_ha"]]
        ),
        start_year = c(k_syr[eq_pos], miss_j[["start_year"]])
      ),
      nrow = length(eq_pos) + nrow(miss_j)
    ))
  }
  keys_dt <- data.table::data.table(
    lon = k_lon,
    lat = k_lat,
    yr_idx = k_yidx,
    start_year = k_syr
  )
  joined <- collapsed[
    keys_dt,
    on = c("lon", "lat", "lo<=yr_idx", "hi>=yr_idx"),
    nomatch = 0L
  ]
  if (nrow(joined) == 0L) {
    return(.level_cell_land_empty(collapsed, yrs))
  }
  joined <- joined[,
    lapply(.SD, sum),
    by = c("lon", "lat", "start_year"),
    .SDcols = "cell_land_ha"
  ]
  data.table::setcolorder(joined, c("lon", "lat", "cell_land_ha", "start_year"))
  data.table::setDF(joined)
  tibble::as_tibble(joined)
}

# The container's own measured land per cell, taken on the same per-epoch basis
# as `.level_cell_land()`. Only the nested shape needs it.
.level_container_land <- function(support, years) {
  purrr::map(
    sort(unique(years)),
    \(yr) {
      .filter_country_grid_year(support, yr) |>
        dplyr::summarise(
          container_land_ha = sum(land_area_ha, na.rm = TRUE),
          .by = c("lon", "lat", "polity_code")
        ) |>
        dplyr::rename(container_code = "polity_code") |>
        dplyr::mutate(start_year = yr)
    }
  ) |>
    purrr::list_rbind()
}

# A container row surviving beside its own members in one cell claims that
# ground twice. Nothing downstream can see it -- the container's national total
# still reconciles -- so it is refused here rather than resolved by picking one.
# This is the consumer-side half of the T07 gate.
#
# WHICH CLASHES ARE REFUSED is `double_claim`'s question, and the two rules
# are alternatives, never a fallback:
#
# - `"co_presence"` (default) refuses every clash. It is the fail-closed rule
#   because this table cannot see geometry: a container beside its own units
#   halves those units' shares wherever the two describe the same ground, and
#   nothing downstream can tell that they do.
# - `"measured"` refuses only a container whose clash the cell's own area
#   REFUTES -- at least one shared cell-epoch holding more territory than the
#   cell has. That is a one-sided proof and is therefore weaker, not stronger:
#   a cell half of which is ocean can hide a duplicate under its own area. A
#   clash it passes over is warned about, never silent.
.level_check_no_double_claim <- function(
  units,
  support,
  double_claim = .level_double_claim_rules()
) {
  double_claim <- rlang::arg_match(double_claim)
  clash <- units |>
    dplyr::select("lon", "lat", "container_code", "start_year", "end_year") |>
    dplyr::distinct() |>
    dplyr::inner_join(
      dplyr::select(
        support,
        "lon",
        "lat",
        container_code = "polity_code",
        "land_area_ha",
        con_start = "start_year",
        con_end = "end_year"
      ),
      by = c("lon", "lat", "container_code"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(start_year < .data$con_end, .data$con_start < end_year)
  if (nrow(clash) == 0L) {
    return(invisible(NULL))
  }
  over <- .level_double_claim_excess(clash, support)
  if (identical(double_claim, "measured")) {
    clash <- .level_double_claim_refuted(clash, over)
  }
  if (nrow(clash) == 0L) {
    return(invisible(NULL))
  }
  .abort_double_claim(clash, over, double_claim)
}

.level_double_claim_rules <- function() {
  c("co_presence", "measured")
}

.abort_double_claim <- function(clash, over, double_claim) {
  codes <- sort(unique(clash$container_code))
  cli::cli_abort(
    c(
      "{nrow(clash)} container-cell row{?s} over
       {dplyr::n_distinct(clash$lon, clash$lat)} distinct cell{?s} carry a
       container row beside its own units
       ({round(sum(clash$land_area_ha, na.rm = TRUE) / 1e6, 2)} Mha of
       container land).",
      x = "Container{?s}: {.val {codes}}.",
      i = .level_double_claim_measure(over, codes),
      i = "The two claim the same ground, so the cell's land no longer
           partitions. A level-tagged support returns the units INSTEAD of
           their container; see the T07 package-wide level gate.",
      i = "Scope the read with {.arg containers} where the clash is in a
           container this run does not grant; the rule in force is
           {.code double_claim = {.val {double_claim}}}."
    ),
    class = "whep_level_support_double_claim"
  )
}

# HOW MUCH OF THE CO-PRESENCE IS A MEASURED OVER-CLAIM. Reported beside every
# refusal, and under `double_claim = "measured"` it also decides which
# containers are refused.
#
# What the table can see is whether a cell's whole claimed territory exceeds
# the cell's own area, which is a one-sided proof: a cell cannot hold more
# territory than it has. On the `20260827T190201Z-f82a2` support that
# separates the eight containers whose units are genuinely nested (Alaska in
# the USA over-claims 150 Mha over 1,156 of its 1,372 shared cells) from the
# two whose ground in the shared cell is disjoint and over-claims nothing
# (Ryukyu in Japan 1895-1945, 8 cells; Singapore in Malaysia, 1 cell). It is
# one-sided, not a verdict: a zero is co-presence the cell's own area cannot
# refute, not proof the ground is disjoint.
#
# `NULL` where the support carries no `cell_area_ha` to measure against, which
# is a state `"measured"` refuses to guess at.
# Peak instantaneous sum of `vals` over elementary sub-epochs of half-open
# `[starts, ends)` intervals. Returns `NA_real_` when no finite-bounded non-NA
# observation exists.
.level_peak_interval_sum <- function(starts, ends, vals) {
  ok <- !is.na(vals) & !is.na(starts) & !is.na(ends) & starts < ends
  if (!any(ok)) {
    return(NA_real_)
  }
  s <- starts[ok]
  e <- ends[ok]
  v <- vals[ok]
  if (length(v) == 1L || (all(s == s[[1L]]) && all(e == e[[1L]]))) {
    return(sum(v))
  }
  pts <- sort(unique(c(s, e)))
  n_seg <- length(pts) - 1L
  if (n_seg <= 0L) {
    return(NA_real_)
  }
  seg_sums <- vapply(
    seq_len(n_seg),
    function(j) {
      active <- s <= pts[[j]] & e >= pts[[j + 1L]]
      if (!any(active)) NA_real_ else sum(v[active])
    },
    numeric(1L)
  )
  if (all(is.na(seg_sums))) NA_real_ else max(seg_sums, na.rm = TRUE)
}

.level_double_claim_excess <- function(clash, support) {
  if (!rlang::has_name(support, "cell_area_ha")) {
    return(NULL)
  }
  territory <- if (rlang::has_name(support, "polity_area_ha")) {
    "polity_area_ha"
  } else {
    "land_area_ha"
  }
  clash |>
    dplyr::distinct(
      .data$lon,
      .data$lat,
      .data$container_code,
      .data$start_year,
      .data$end_year
    ) |>
    dplyr::inner_join(
      dplyr::select(
        support,
        "lon",
        "lat",
        "cell_area_ha",
        claimed_ha = dplyr::all_of(territory),
        sup_start = "start_year",
        sup_end = "end_year"
      ),
      by = c("lon", "lat"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      .data$start_year < .data$sup_end,
      .data$sup_start < .data$end_year
    ) |>
    dplyr::summarise(
      excess_ha = {
        ca <- dplyr::first(.data$cell_area_ha)
        if (is.na(ca) || !is.finite(ca)) {
          NA_real_
        } else {
          peak_ha <- .level_peak_interval_sum(
            pmax(.data$start_year, .data$sup_start),
            pmin(.data$end_year, .data$sup_end),
            .data$claimed_ha
          )
          max(0, dplyr::coalesce(peak_ha, 0) - ca)
        }
      },
      .by = c("lon", "lat", "container_code", "start_year", "end_year")
    )
}

# The clash rows `"measured"` still refuses: those of a container the cell's
# own area refutes SOMEWHERE. The decision is per CONTAINER and not per cell
# on purpose -- a coastal cell can hide its own duplicate under its area, so
# judging cell by cell would pass exactly the cells a nested container is
# hardest to see in, while its interior cells prove the nesting outright.
.level_double_claim_refuted <- function(clash, over) {
  if (
    is.null(over) ||
      anyNA(over$excess_ha) ||
      any(!is.finite(over$excess_ha))
  ) {
    cli::cli_abort(c(
      "{.code double_claim = \"measured\"} needs finite {.field cell_area_ha}
       on every clashing cell to measure the over-claim against.",
      i = "Supply non-missing {.field cell_area_ha}, or judge on co-presence
           with {.code double_claim = \"co_presence\"}."
    ))
  }
  refuted <- over |>
    dplyr::summarise(
      any_over = any(.data$excess_ha > 0),
      excess_mha = sum(.data$excess_ha) / 1e6,
      n_epochs = dplyr::n(),
      .by = "container_code"
    )
  passed <- dplyr::filter(refuted, !.data$any_over)
  if (nrow(passed) > 0L) {
    cli::cli_warn(c(
      "!" = "{nrow(passed)} container{?s} {?sits/sit} beside {?its/their} own
             units in {sum(passed$n_epochs)} cell-epoch{?s} that the cell's
             own area does not refute; {.code double_claim = \"measured\"}
             lets {?it/them} through.",
      "*" = "{.val {sort(passed$container_code)}}.",
      i = "A zero over-claim is co-presence the cell's area cannot refute,
           not proof the ground is disjoint."
    ))
  }
  dplyr::semi_join(
    clash,
    dplyr::filter(refuted, .data$any_over),
    by = "container_code"
  )
}

.level_double_claim_measure <- function(over, codes = NULL) {
  if (is.null(over) || nrow(over) == 0L) {
    return(
      "The support carries no {.field cell_area_ha}, so the over-claim
            was not measured."
    )
  }
  if (!is.null(codes)) {
    over <- dplyr::filter(over, .data$container_code %in% codes)
  }
  paste0(
    "Measured over-claim: ",
    sum(over$excess_ha > 0, na.rm = TRUE),
    " of ",
    nrow(over),
    " clashing cell-epochs hold more territory than the cell has (",
    round(sum(over$excess_ha, na.rm = TRUE) / 1e6, 2),
    " Mha). A zero is co-presence the cell's own area cannot refute, not
     proof the ground is disjoint."
  )
}

.level_finish_grid <- function(grid, geographic_key = "polity") {
  bad <- which(
    is.na(grid$cell_area_frac) |
      grid$cell_area_frac < -1e-8 |
      grid$cell_area_frac > 1 + 1e-8
  )
  if (length(bad) > 0L) {
    # The sole bound on a share that multiplies every downstream hectare.
    # `build_allocation_layer()` catches an over-claim independently, but
    # `NA` sums to `NA` and is dropped by its `> 1 + tol` filter, and a
    # negative share does not merely sum BELOW 1: paired with a genuine
    # over-claim in the same cell and epoch it CANCELS it, so the sum reads
    # as a perfect partition while one compartment claims more than the
    # whole cell. `.level_check_finite_share()` refuses both `NA` and a
    # negative share on that path for exactly that reason; this bound
    # refuses them here too, on the shares `read_level_country_grid()`
    # computes for itself.
    cli::cli_abort(
      c(
        "{length(bad)} compartment{?s} have a share outside {.code [0, 1]}.",
        x = "Range: {.val {range(grid$cell_area_frac[bad])}}.",
        i = "A cell whose measured land is zero has no share to take."
      ),
      class = "whep_level_share_out_of_range"
    )
  }
  polycell_id <- .level_polycell_id(grid)
  if (identical(geographic_key, "polity")) {
    return(
      grid |>
        dplyr::mutate(
          level_polity_code = as.character(.data$polity_code),
          polity_code = as.character(.data$container_code),
          level = as.integer(.data$level),
          polycell_id = .env$polycell_id
        ) |>
        dplyr::select(
          "lon",
          "lat",
          "polity_code",
          "level_polity_code",
          "level",
          "cell_area_frac",
          "polycell_id",
          "start_year",
          "end_year",
          dplyr::any_of(c("cell_area_ha", "land_area_ha"))
        )
    )
  }
  grid |>
    dplyr::mutate(
      area_code = as.integer(.data$container_area_code),
      level_polity_code = as.character(.data$polity_code),
      level = as.integer(.data$level),
      polycell_id = .env$polycell_id
    ) |>
    dplyr::select(
      "lon",
      "lat",
      "area_code",
      "level_polity_code",
      "level",
      "cell_area_frac",
      "polycell_id",
      "start_year",
      "end_year",
      dplyr::any_of(c("cell_area_ha", "land_area_ha"))
    )
}

# The support's own identifier where it has one, else the producer's
# `polity_code@cell_id` convention (`R/polycell_support.R:1562`).
.level_polycell_id <- function(grid) {
  if (rlang::has_name(grid, "polycell_id")) {
    return(as.character(grid$polycell_id))
  }
  cell <- if (rlang::has_name(grid, "cell_id")) {
    grid$cell_id
  } else {
    paste0(grid$lon, "_", grid$lat)
  }
  paste0(grid$polity_code, "@", cell)
}

# --- The allocation layer ----------------------------------------------------

.level_ensure_level_cols <- function(grid, default_level, arg) {
  grid <- .lv_as_clean_tibble(grid)
  if (!rlang::has_name(grid, "level_polity_code")) {
    grid$level_polity_code <- NA_character_
  }
  if (!rlang::has_name(grid, "level")) {
    if (is.null(default_level)) {
      cli::cli_abort(c(
        "{.arg {arg}} carries no {.field level} column.",
        i = "A granted-depth grid must declare the depth its rows are at;
             {.fn read_level_country_grid} writes it."
      ))
    }
    grid$level <- default_level
  }
  frac_col <- intersect(.polity_share_cols(), names(grid))
  if (length(frac_col) == 0L) {
    .abort_missing_polity_share(grid, arg)
  }
  grid$polity_code <- as.character(grid$polity_code)
  dplyr::mutate(
    grid,
    level = as.integer(.data$level),
    level_polity_code = as.character(.data$level_polity_code),
    cell_area_frac = as.numeric(.data[[frac_col[[1L]]]])
  )
}

.level_check_granted <- function(granted) {
  if (is.null(granted)) {
    return(tibble::tibble(polity_code = character(), level = integer()))
  }
  .check_columns(granted, c("polity_code", "level"), "granted")
  granted <- .lv_as_clean_tibble(granted)
  lv_raw <- granted$level
  ok_lv <- nrow(granted) == 0L ||
    (is.numeric(lv_raw) &&
      !anyNA(lv_raw) &&
      all(is.finite(lv_raw)) &&
      all(lv_raw >= 1) &&
      all(lv_raw <= .Machine$integer.max) &&
      all(lv_raw == trunc(lv_raw)))
  if (!ok_lv) {
    cli::cli_abort(c(
      "{.arg granted} must give every container a depth of at least 1.",
      i = "A container at level 0 is simply absent from {.arg granted}."
    ))
  }
  granted <- granted |>
    dplyr::mutate(
      polity_code = as.character(.data$polity_code),
      level = as.integer(.data$level)
    ) |>
    dplyr::select("polity_code", "level")
  blank_key <- any(!nzchar(trimws(granted$polity_code)), na.rm = TRUE)
  if (any(granted$level < 1L, na.rm = TRUE) || anyNA(granted) || blank_key) {
    cli::cli_abort(c(
      "{.arg granted} must give every container a depth of at least 1.",
      i = "A container at level 0 is simply absent from {.arg granted}."
    ))
  }
  vals <- granted$polity_code
  dup <- unique(vals[duplicated(vals)])
  if (length(dup) > 0L) {
    cli::cli_abort(c(
      "{.arg granted} names {length(dup)} container{?s} twice.",
      x = "{.val {dup}}.",
      i = "A country is allocated at exactly one depth."
    ))
  }
  granted
}

# A grant with no rows to honour it would silently leave the country out of the
# layer altogether, which is worse than allocating it at level 0.
.level_check_supply <- function(deep, granted, legacy = FALSE) {
  supplied <- unique(deep$polity_code)
  missing <- setdiff(granted$polity_code, supplied)
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  key_label <- if (legacy) "area_code" else "polity_code"
  shown <- if (legacy) as.integer(missing) else missing
  cli::cli_abort(
    c(
      "{length(missing)} granted container{?s} have no rows in
       {.arg grid_deep} at the granted depth.",
      x = "{key_label}{?s}: {.val {shown}}.",
      i = "Withdraw the grant or supply the depth; the country must not
           vanish from the layer."
    ),
    class = "whep_alloc_layer_no_supply"
  )
}

# A SHARE THE SWEEP CANNOT READ DOES NOT FAIL ASSERTION (a); IT DISABLES IT.
# `cumsum()` carries an `NA` into every later segment of its cell, and both
# bounds of the sweep -- `claimed_share > 1 + tol` and `claimed_share <
# 1 - tol` -- drop an `NA` row, so a single missing share silently exempts a
# whole cell from the check the layer exists to pass, in the direction that
# aborts. `Inf` reached the partition abort instead and was reported there as
# a cell claimed twice, which sends the reader to the wrong fix. So the share
# is required to be FINITE where the sweep reads it, and says which rows are
# not. `grid0` and `grid_deep` are the caller's tables here, not necessarily
# ones `.level_finish_grid()` has already bounded.
#
# A NEGATIVE SHARE DOES NOT FAIL ASSERTION (a) EITHER; IT HIDES A FAILURE.
# `cumsum()` sums it in unchanged, so it never disables the check the way an
# `NA` does -- but paired with a genuine over-claim in the SAME cell and
# epoch it CANCELS the excess: one compartment claiming 1.4 of a cell beside
# another claiming -0.4 sums to exactly 1 and reads as a perfect partition,
# though one of the two claims 140% of the ground. So the share is required
# to be NON-NEGATIVE at the same check that already requires it finite.
.level_check_finite_share <- function(layer, tol = 1e-8) {
  bad <- which(
    !is.finite(layer$cell_area_frac) | layer$cell_area_frac < -tol
  )
  if (length(bad) == 0L) {
    return(invisible(NULL))
  }
  worst <- utils::head(bad, 3L)
  shown <- paste0("row ", worst, ": ", layer$cell_area_frac[worst])
  cli::cli_abort(
    c(
      "{length(bad)} row{?s} of the allocation layer carry a
       {.field cell_area_frac} that is not finite or is negative.",
      x = "{.val {shown}}.",
      i = "An {.val {NA}} share is not a failed assertion but a suspended
           one: it propagates through the cell's running total and both
           bounds then drop the row, so the cell is never checked at all.",
      i = "A negative share is not suspended, it is WRONG: it can cancel a
           genuine over-claim elsewhere in the same cell and epoch, so the
           aggregate sum passes while one compartment claims more than the
           whole cell."
    ),
    class = "whep_alloc_layer_share_not_finite"
  )
}

# One row per (cell, compartment, VALIDITY INTERVAL). A compartment repeated
# with the same interval contributes its share ONCE, and two rows of one
# compartment-interval carrying DIFFERENT shares are a contradiction in the
# layer as given -- not a share that moves -- so they are refused rather than
# resolved by picking one. The interval is in the key because the sweep in
# `.level_cell_segments()` reads it: a share that genuinely differs between two
# disjoint intervals of one compartment is what the year-aware level-0 read
# produces, and summing those two as if they coexisted is the defect the sweep
# exists to remove. The compartment's land rides along on the same basis, so
# the unclaimed report can be stated in hectares without a second fold.
.level_compartment_shares <- function(layer, tol = 1e-8) {
  .level_check_finite_share(layer, tol)
  keys <- c(
    "lon",
    "lat",
    "polity_code",
    "level_polity_code",
    "start_year",
    "end_year"
  )
  has_land <- rlang::has_name(layer, "land_area_ha")
  n <- nrow(layer)
  if (n == 0L) {
    out_cols <- c(
      as.list(layer[0L, keys, drop = FALSE]),
      list(share = numeric(0L)),
      if (has_land) list(land_area_ha = layer$land_area_ha[0L])
    )
    return(tibble::new_tibble(out_cols, nrow = 0L))
  }
  is_dup <- vctrs::vec_duplicate_detect(layer[keys])
  if (!any(is_dup)) {
    out_cols <- c(
      as.list(layer[, keys, drop = FALSE]),
      list(share = layer$cell_area_frac),
      if (has_land) list(land_area_ha = layer$land_area_ha)
    )
    return(tibble::new_tibble(out_cols, nrow = n))
  }
  dup_rows <- layer[is_dup, , drop = FALSE]
  shares_dup <- dup_rows |>
    dplyr::summarise(
      share = dplyr::first(cell_area_frac),
      share_span = max(cell_area_frac) - min(cell_area_frac),
      n_rows = dplyr::n(),
      dplyr::across(dplyr::any_of("land_area_ha"), dplyr::first),
      .by = c(
        "lon",
        "lat",
        "polity_code",
        "level_polity_code",
        "start_year",
        "end_year"
      )
    )
  varying <- dplyr::filter(shares_dup, share_span > tol)
  if (nrow(varying) > 0L) {
    cli::cli_abort(
      c(
        "{nrow(varying)} compartment{?s} hold two different shares of one
         cell in one validity interval.",
        x = "Worst span: {.val {max(varying$share_span)}}.",
        i = "One compartment holds one share of one cell at one time; two
             rows saying otherwise cannot be summed and cannot be chosen
             between. A share that differs between DISJOINT intervals is
             read at each of them and is not this."
      ),
      class = "whep_alloc_layer_varying_share"
    )
  }
  out_names <- c(keys, "share", if (has_land) "land_area_ha")
  shares_dup <- shares_dup[, out_names, drop = FALSE]
  pos_s <- which(!is_dup)
  if (length(pos_s) == 0L) {
    return(tibble::as_tibble(shares_dup))
  }
  first_dup <- vctrs::vec_duplicate_id(dup_rows[keys]) ==
    seq_len(nrow(dup_rows))
  pos_d <- which(is_dup)[first_dup]
  singles <- tibble::new_tibble(
    c(
      as.list(layer[pos_s, keys, drop = FALSE]),
      list(share = layer$cell_area_frac[pos_s]),
      if (has_land) list(land_area_ha = layer$land_area_ha[pos_s])
    ),
    nrow = length(pos_s)
  )
  out <- dplyr::bind_rows(singles, shares_dup)
  tibble::as_tibble(out[order(c(pos_s, pos_d)), , drop = FALSE])
}

# THE PARTITION HOLDS PER (CELL, EPOCH), NOT PER CELL. The layer's rows carry
# validity intervals, and two compartments whose intervals never overlap never
# claim the same ground: a cell held whole by the USSR and then whole by its
# successor sums to 2 over the layer as passed, and every succession of the
# year-aware level-0 read is such a cell. Summing across epochs made that
# vintage unusable with any granted depth.
#
# EVERY epoch, by an INTERVAL SWEEP: each compartment contributes `+share` at
# its start year and `-share` at its end, and the running sum over a cell's
# events is what that cell holds between one event and the next. The state is
# read after EVERY event of a year, so a succession boundary counts the
# successor and not both, and a zero-length interval counts neither. That
# reading does not depend on how events falling on one year are ordered among
# themselves, which is why no order is imposed: the peak-based sweep needed
# ends before starts, because it maximised over the part-way states inside a
# year as well, where a start read before an end shows a claim nothing holds.
# A layer whose intervals are all open has one epoch per cell, and its claim
# is then the unconditional sum T37 agreed on -- unchanged.
#
# ALL the segments, not the fullest one. Detecting "claimed twice" needs only
# the peak, but the unclaimed report has to say how much is unclaimed AND WHEN,
# and a cell judged in its fullest epoch alone is silent about a cell that goes
# short in a later one -- which is the direction a granted depth ending before
# its container produces. The peak is recovered from the segments where it is
# wanted, rather than the segments being thrown away to keep it.
#
# It is a sweep and not a per-epoch re-filter because the shipped support
# carries about 150 distinct interval-start years over 438,000 compartments:
# filtering the layer once per epoch is that product, and does not finish. The
# segments cost no more than the peak did -- there are two events per
# compartment either way.
.level_cell_segments <- function(shares, base) {
  has_land <- rlang::has_name(shares, "land_area_ha")
  land <- if (has_land) .level_measured_land(shares) else 0
  n <- nrow(shares)
  win <- .level_window_events(shares, base)
  dt <- data.table::data.table(
    lon = c(shares$lon, shares$lon, win$lon),
    lat = c(shares$lat, shares$lat, win$lat),
    at = c(shares$start_year, shares$end_year, win$at),
    d_share = c(shares$share, -shares$share, win$d_share),
    d_land = c(rep_len(land, n), -rep_len(land, n), win$d_land)
  )
  m <- nrow(dt)
  if (m == 0L) {
    out <- tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      claimed_share = numeric(),
      start_year = integer(),
      end_year = integer()
    )
    if (has_land) {
      out <- tibble::tibble(
        lon = numeric(),
        lat = numeric(),
        claimed_share = numeric(),
        claimed_ha = numeric(),
        start_year = integer(),
        end_year = integer()
      )
    }
    return(out)
  }
  data.table::setorderv(dt, c("lon", "lat", "at"))
  same_cell <- .slp_lv_same_next(dt, c("lon", "lat"))
  grp_lens <- .slp_lv_run_lengths(same_cell, m)
  cs_share <- .slp_lv_sorted_cumsum(dt[["d_share"]], grp_lens)
  data.table::set(dt, j = "claimed_share", value = cs_share)
  if (has_land) {
    cs_ha <- .slp_lv_sorted_cumsum(dt[["d_land"]], grp_lens)
    data.table::set(dt, j = "claimed_ha", value = cs_ha)
    cols <- c("claimed_share", "claimed_ha")
  } else {
    cols <- "claimed_share"
  }
  data.table::setDF(dt)
  states <- .level_last_state(tibble::as_tibble(dt), c("lon", "lat"), cols)
  .level_close_segments(states, c("lon", "lat"))
}

# The granted containers' own rows of `grid0`, in interval grain. Both
# diagnostics read them: assertion (b) compares the units against them, and
# the sweep takes the years they cover as the outer edge of the window it
# reads the cell over. One function, so the two cannot disagree about which
# rows level 0 contributes.
.level_granted_base <- function(grid0, granted) {
  grid0 |>
    dplyr::filter(.data$polity_code %in% granted$polity_code) |>
    .level_support_intervals()
}

# THE YEARS A CELL IS READ OVER, and the fix to the silence a granted depth
# that simply STOPS used to produce. The sweep's own events end at the cell's
# last claim, so a window drawn from the layer alone ends exactly where the
# silence starts: a depth ending in 1950 in a cell nobody else holds leaves
# the layer with no row after 1949, the last segment closes at 1950, and
# every later year -- 838.6 Mha of it for area_code 33 alone on the shipped
# support -- is unclaimed and unreported. A depth that ends by SHRINKING was
# reported and one that ends by ABSENCE was not, though both say the same
# thing and absence is what a real deep grid produces, because a unit has no
# rows outside its own validity.
#
# So the window is the union of the layer's span in the cell and the level-0
# span of the granted containers holding it. ONE RULE AT BOTH ENDS: a depth
# that starts late is the same defect mirrored, and a cell the depth never
# reaches at all has no layer span, so it is read over the level-0 span
# alone. What the window does NOT do is invent a bound: it widens only to
# years level 0 itself states.
#
# A BOUND LEVEL 0 NEVER GAVE IS NOT ONE THE LAYER CAN FALL SHORT OF. The 2015
# snapshot carries no time dimension, so `.level_support_intervals()` gives
# its rows the open interval; extending to that would report a leading and a
# trailing unclaimed epoch for every granted cell of that vintage, which is
# the T31(j) question of how a year-scoped depth and a year-free level 0
# coexist, not a shortfall. The open sentinel is therefore dropped rather
# than extended to, at both ends.
#
# The events carry no share and no land, so they move no running total: they
# add only the event YEARS the sweep would otherwise never see. They are
# placed strictly OUTSIDE the layer's own span, never inside it, so no
# segment the layer already describes is split in two.
.level_window_events <- function(shares, base) {
  empty_win <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    at = integer(),
    d_share = numeric(),
    d_land = numeric()
  )
  if (nrow(base) == 0L) {
    return(empty_win)
  }
  open <- .level_open_interval()
  lead_rows <- base[base$start_year != open[["start"]], , drop = FALSE]
  trail_rows <- base[base$end_year != open[["end"]], , drop = FALSE]
  if (nrow(lead_rows) == 0L && nrow(trail_rows) == 0L) {
    return(empty_win)
  }
  if (nrow(shares) > 0L) {
    sh_dt <- data.table::data.table(
      lon = shares$lon,
      lat = shares$lat,
      lo = shares$start_year,
      hi = shares$end_year
    )
    span_lo <- sh_dt[, lapply(.SD, min), by = c("lon", "lat"), .SDcols = "lo"]
    span_hi <- sh_dt[, lapply(.SD, max), by = c("lon", "lat"), .SDcols = "hi"]
    data.table::set(span_lo, j = "hi", value = span_hi[["hi"]])
    span_dt <- span_lo
  } else {
    span_dt <- data.table::data.table(
      lon = numeric(),
      lat = numeric(),
      lo = integer(),
      hi = integer()
    )
  }

  lead_at <- .level_cell_bound(lead_rows, "start_year", min)
  if (nrow(lead_at) > 0L && nrow(span_dt) > 0L) {
    l_dt <- data.table::as.data.table(lead_at)
    idx <- span_dt[l_dt, on = c("lon", "lat"), which = TRUE]
    lo_v <- span_dt[["lo"]][idx]
    keep <- is.na(lo_v) | lead_at$at < lo_v
    lead_at <- lead_at[keep, , drop = FALSE]
  }

  trail_at <- .level_cell_bound(trail_rows, "end_year", max)
  if (nrow(trail_at) > 0L && nrow(span_dt) > 0L) {
    t_dt <- data.table::as.data.table(trail_at)
    idx <- span_dt[t_dt, on = c("lon", "lat"), which = TRUE]
    hi_v <- span_dt[["hi"]][idx]
    keep <- is.na(hi_v) | trail_at$at > hi_v
    trail_at <- trail_at[keep, , drop = FALSE]
  }

  n_tot <- nrow(lead_at) + nrow(trail_at)
  if (n_tot == 0L) {
    return(empty_win)
  }
  tibble::new_tibble(
    list(
      lon = c(lead_at$lon, trail_at$lon),
      lat = c(lead_at$lat, trail_at$lat),
      at = c(lead_at$at, trail_at$at),
      d_share = numeric(n_tot),
      d_land = numeric(n_tot)
    ),
    nrow = n_tot
  )
}

# One bound per cell, on a frame that may hold no rows at all: with every
# bound open -- the 2015-snapshot vintage -- the filter above leaves nothing,
# and dplyr type-probes the aggregate on the empty frame, where `min()` warns
# and returns `Inf`. The early return is that case, not a convenience.
.level_cell_bound <- function(rows, col, reduce) {
  if (nrow(rows) == 0L) {
    return(tibble::tibble(lon = numeric(), lat = numeric(), at = integer()))
  }
  dt <- data.table::data.table(
    lon = rows$lon,
    lat = rows$lat,
    at = rows[[col]]
  )
  out <- if (identical(reduce, min)) {
    dt[, lapply(.SD, min), by = c("lon", "lat"), .SDcols = "at"]
  } else if (identical(reduce, max)) {
    dt[, lapply(.SD, max), by = c("lon", "lat"), .SDcols = "at"]
  } else {
    dt[, lapply(.SD, reduce), by = c("lon", "lat"), .SDcols = "at"]
  }
  data.table::setDF(out)
  tibble::as_tibble(out)
}

# A layer carrying `land_area_ha` on SOME rows only under-counts every hectare
# figure taken from it, silently: a row with no land reads as 0 ha claimed
# while its share still counts, so the shortfall is scaled by a denominator
# smaller than the land actually claimed. "The column is there" and "the
# column is filled" are different statements, and only the second one makes
# the hectares mean anything.
.level_measured_land <- function(shares) {
  n_open <- sum(is.na(shares$land_area_ha))
  if (n_open > 0L) {
    cli::cli_warn(c(
      "!" = "{n_open} compartment{?s} of the allocation layer carry no
             {.field land_area_ha}.",
      i = "Their share still counts, so the hectares in the
           {.field unclaimed_land} attribute are taken over the land that IS
           measured and under-state the shortfall."
    ))
  }
  dplyr::coalesce(shares$land_area_ha, 0)
}

# The state that HOLDS from one event year to the next is the one left after
# EVERY event of that year, so a succession boundary counts the successor and
# not both, and a zero-length interval counts neither. The frame is already
# sorted, so that state is the last row of each (group, year) run and a run
# boundary finds it in one pass: a grouped reduction instead would run over
# the 400,000-odd (cell, container) groups a real layer carries and cost
# several times the sweep it closes.
.level_last_state <- function(states, keys, cols) {
  n <- nrow(states)
  keep_cols <- c(keys, "at", cols)
  if (n == 0L) {
    return(tibble::as_tibble(states[0L, keep_cols, drop = FALSE]))
  }
  if (n == 1L) {
    return(tibble::as_tibble(states[, keep_cols, drop = FALSE]))
  }
  same <- .slp_lv_same_next(states, c(keys, "at"))
  keep <- c(which(!same), n)
  out_cols <- lapply(stats::setNames(keep_cols, keep_cols), function(cn) {
    states[[cn]][keep]
  })
  tibble::new_tibble(out_cols, nrow = length(keep))
}

# The state read after every event of one year holds until the next event, so
# a group's epochs are the elementary intervals between its own event years.
# The last state is dropped: after a group's final event nothing it carries is
# open and there is no next year to close a segment at. Which years the group
# HAS events in is the caller's question, not this one's:
# `.level_window_events()` adds the bounds level 0 states for a cell before
# the sweep runs, so the segment after a stopped depth exists to be dropped
# from, and the peak-based report's other failure -- forgiving a shortfall in
# an early epoch and hiding one in a late epoch, by one line of code -- is
# gone either way.
.level_close_segments <- function(states, keys) {
  n <- nrow(states)
  other_cols <- setdiff(names(states), "at")
  if (n <= 1L) {
    out_cols <- c(
      lapply(stats::setNames(other_cols, other_cols), function(cn) {
        states[[cn]][0L]
      }),
      list(start_year = states$at[0L], end_year = states$at[0L])
    )
    return(tibble::new_tibble(out_cols, nrow = 0L))
  }
  same <- .slp_lv_same_next(states, keys)
  keep <- which(same)
  at_v <- states$at
  out_cols <- c(
    lapply(stats::setNames(other_cols, other_cols), function(cn) {
      states[[cn]][keep]
    }),
    list(start_year = at_v[keep], end_year = at_v[keep + 1L])
  )
  tibble::new_tibble(out_cols, nrow = length(keep))
}

# Assertion (a), one-sided: a cell may never be claimed twice, but it may be
# claimed only in part. EITHER level-0 vintage drops the polycells the
# reporting vocabulary cannot name -- `.carbon_cell_support()` at 2015, and the
# year-aware read per epoch -- while keeping the cell's whole land as the
# denominator, so real cells sum below 1 before any depth is granted. That is a
# property of `grid0`, not of the grant, and it is land nobody reports rather
# than land the layer lost. Returns the shortfall for the caller to report.
.assert_layer_partition <- function(segments, tol = 1e-8) {
  over <- dplyr::filter(segments, .data$claimed_share > 1 + tol)
  if (nrow(over) > 0L) {
    .abort_layer_over_claimed(over)
  }
  segments |>
    dplyr::filter(.data$claimed_share < 1 - tol) |>
    dplyr::mutate(unclaimed_share = 1 - .data$claimed_share) |>
    dplyr::arrange(dplyr::desc(.data$unclaimed_share))
}

# How an epoch reads in a message. The sweep needs a sentinel for a bound the
# layer never gave; a person reading the warning needs the words.
.level_epoch_text <- function(start_year, end_year) {
  dplyr::case_when(
    is.na(start_year) & is.na(end_year) ~ "every year the layer describes",
    is.na(start_year) ~ paste("everything up to", end_year),
    is.na(end_year) ~ paste("everything from", start_year),
    .default = paste0(start_year, "-", end_year)
  )
}

.abort_layer_over_claimed <- function(over) {
  worst <- over[which.max(over$claimed_share), , drop = FALSE]
  epoch <- .level_epoch_text(
    .level_open_to_na(worst$start_year),
    .level_open_to_na(worst$end_year)
  )
  cli::cli_abort(
    c(
      "{nrow(over)} (cell, epoch) row{?s} of the allocation layer are
       claimed twice.",
      x = "Worst: ({worst$lon}, {worst$lat}) sums to
           {.val {worst$claimed_share}}, above 1, over {epoch}.",
      i = "A sum above 1 is ground claimed twice -- a container kept beside
           its own units, or one compartment whose own validity intervals
           overlap without coinciding -- and it leaves every national total
           reconciling either way. A sum below 1 is permitted: it is land
           no reporting polity claims, returned in the
           {.field unclaimed_land} attribute."
    ),
    class = "whep_alloc_layer_not_partition"
  )
}

# The reference land for a (cell, epoch) SEGMENT NOBODY CURRENTLY CLAIMS.
# `base` is `.level_granted_base()`'s output -- `grid0`'s own rows for the
# granted containers, each on its own validity interval -- and the widened
# window is built from those SAME rows (`.level_window_events()`), so a
# segment outside the layer's own span cannot hold a claim from any OTHER
# compartment either: if one did, the layer's own span would already reach
# it and no widening would have been needed. Summing the `base` rows valid
# across the segment's interval therefore reads the cell's whole land there,
# on the SAME interval it is reported over -- a measurement that exists,
# never one carried forward from a different epoch. `NA` where `base` gives
# no matching row: no `base` was passed at all, or the row it has there
# carries no `land_area_ha`.
.level_base_land_gap <- function(unclaimed, base) {
  n_u <- nrow(unclaimed)
  if (
    is.null(base) ||
      n_u == 0L ||
      nrow(base) == 0L ||
      !rlang::has_name(base, "land_area_ha")
  ) {
    return(rep(NA_real_, n_u))
  }
  u_dt <- data.table::data.table(
    lon = unclaimed$lon,
    lat = unclaimed$lat,
    u_start = unclaimed$start_year,
    u_end = unclaimed$end_year,
    gap_start = unclaimed$start_year,
    gap_end = unclaimed$end_year,
    row_id = seq_len(n_u)
  )
  b_dt <- data.table::data.table(
    lon = base$lon,
    lat = base$lat,
    b_start = base$start_year,
    b_end = base$end_year,
    orig_start = base$start_year,
    orig_end = base$end_year,
    land_area_ha = base$land_area_ha
  )
  joined <- b_dt[
    u_dt,
    on = c("lon", "lat", "b_end>u_start", "b_start<u_end"),
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  out <- rep(NA_real_, n_u)
  if (nrow(joined) == 0L) {
    return(out)
  }
  rids <- joined[["row_id"]]
  u_rids <- unique(rids)
  grp <- split.default(seq_len(nrow(joined)), match(rids, u_rids))
  cs <- pmax(joined[["gap_start"]], joined[["orig_start"]])
  ce <- pmin(joined[["gap_end"]], joined[["orig_end"]])
  lh <- joined[["land_area_ha"]]
  vals <- vapply(
    grp,
    function(ix) .level_peak_interval_sum(cs[ix], ce[ix], lh[ix]),
    numeric(1L)
  )
  out[u_rids] <- vals
  out
}

# The cell's whole measured land is not a column of the layer, but it is
# recoverable wherever the claimed land is: `claimed_share` is the fraction of
# the cell's land that the claimed rows hold, so the shortfall in hectares is
# `claimed_ha * unclaimed_share / claimed_share`. Both come off the same
# epoch's rows, so a compartment repeated across its own validity intervals
# contributes its land ONCE and the share and the hectares describe the same
# moment.
#
# "NOBODY CLAIMS IT" IS `claimed_share <= tol`, NOT `== 0`, and the
# proportional formula above cannot price it: the segment after a cell's
# last claim is what the running total is left at once every claim has been
# closed, and `cumsum()` over doubles does not cancel to exactly 0
# (`0.1 + 0.2 + 0.7` less the same three leaves 2.2e-16), so
# `claimed_ha / claimed_share` there is a ratio of two rounding errors -- 0,
# which denies the shortfall, or a plausible hectare figure that is pure
# noise. `.level_base_land_gap()` prices it instead, from `base`, which is
# what `.level_cell_segments(shares, base)` already receives `base` for.
#
# FOUR STATES, NOT TWO. A layer with no land column cannot put a magnitude on
# any shortfall. Where something IS claimed, the proportional formula prices
# the rest. Where nothing is claimed, `base` prices it where `base` covers
# that cell and epoch; where it does not, the shortfall is `NA`, never 0 and
# never `NaN` -- the peak-based formula this replaced returned `NaN`, which
# `is.na()` accepts, so a layer carrying land was reported as carrying none.
.level_unclaimed_ha <- function(unclaimed, has_land, base = NULL, tol = 1e-8) {
  if (nrow(unclaimed) == 0L || !has_land) {
    return(.level_unclaimed_out(dplyr::mutate(
      unclaimed,
      unclaimed_ha = NA_real_
    )))
  }
  gap_ha <- .level_base_land_gap(unclaimed, base)
  unclaimed |>
    dplyr::mutate(
      unclaimed_ha = dplyr::if_else(
        .data$claimed_share > tol,
        .data$claimed_ha * .data$unclaimed_share / .data$claimed_share,
        gap_ha
      )
    ) |>
    .level_unclaimed_out()
}

.level_unclaimed_out <- function(unclaimed) {
  unclaimed |>
    dplyr::mutate(
      start_year = .level_open_to_na(.data$start_year),
      end_year = .level_open_to_na(.data$end_year)
    ) |>
    dplyr::select(
      dplyr::all_of(
        names(.level_unclaimed_prototype())
      )
    )
}

.level_unclaimed_prototype <- function() {
  tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    start_year = integer(),
    end_year = integer(),
    claimed_share = numeric(),
    unclaimed_share = numeric(),
    unclaimed_ha = numeric()
  )
}

.level_warn_unclaimed <- function(unclaimed, has_land) {
  if (nrow(unclaimed) == 0L) {
    return(invisible(NULL))
  }
  worst <- unclaimed[1L, , drop = FALSE]
  epoch <- .level_epoch_text(worst$start_year, worst$end_year)
  cells <- dplyr::n_distinct(unclaimed$lon, unclaimed$lat)
  total <- .level_unclaimed_total(unclaimed, has_land)
  cli::cli_warn(c(
    "!" = "{nrow(unclaimed)} (cell, epoch) row{?s} of the allocation layer
           hold land no reporting polity claims, over {cells} cell{?s}.",
    "*" = "Worst: ({worst$lon}, {worst$lat}), {.val {worst$unclaimed_share}}
           of the cell's land unclaimed over {epoch}; {total}.",
    i = "Returned in the {.field unclaimed_land} attribute. This is a
         property of the level-0 grid, not of the grant, and it is NOT an
         error; it is land outside every national total."
  ))
}

# "0 Mha", "not measured" and "not computable" are three different statements.
# Reporting zero for either of the last two would hide the shortfall exactly as
# refusing to report it would, and calling a layer that carries land one that
# does not is worse still: it sends the reader to fix the wrong thing.
#
# AND THE SUM OVER THE ROWS IS NOT AN AREA. The report is one row per (cell,
# EPOCH), so a cell short in several epochs contributes its land once per
# epoch -- median 1 row per cell on the shipped support and up to 14 -- and
# summing the column gives hectare-epochs: 6182.97 Mha where the land
# involved is 2951.11. It sat beside a documented per-year figure, where a
# reader compares it against global land, and "over all such rows" was not
# enough to stop that. The headline is therefore the LAND: each cell counted
# once, at the epoch it is shortest in, which is the most of that cell any
# one year leaves unclaimed. The rows themselves carry the per-epoch detail
# for anyone who wants it summed differently.
.level_unclaimed_total <- function(unclaimed, has_land) {
  if (!has_land) {
    return("no land column on the layer, so no hectares")
  }
  n_open <- sum(is.na(unclaimed$unclaimed_ha))
  measured <- dplyr::filter(unclaimed, !is.na(.data$unclaimed_ha))
  # One bound per cell, on a frame that may hold NO row at all: when every
  # unclaimed row carries `NA` hectares -- `base` gave none of them a
  # measurement -- the filter above leaves nothing, and dplyr type-probes the
  # aggregate on the empty frame, where `max()` warns and returns `-Inf`. The
  # early return is that case, the same one `.level_cell_bound()` guards
  # against 200-odd lines above; printing "0 Mha of land" here would deny a
  # shortfall that was never measured at all, exactly what the header above
  # this function forbids.
  if (nrow(measured) == 0L) {
    return(paste0(
      "no epoch's shortfall could be measured, over ",
      cli::pluralize("{n_open} row{?s}"),
      " claimed by nobody, whose land the layer never measures"
    ))
  }
  m_dt <- data.table::data.table(
    lon = measured$lon,
    lat = measured$lat,
    ha = measured$unclaimed_ha
  )
  worst <- m_dt[, lapply(.SD, max), by = c("lon", "lat"), .SDcols = "ha"]
  total <- paste0(
    round(sum(worst[["ha"]]) / 1e6, 2),
    " Mha of land, each cell counted once at its worst epoch"
  )
  if (n_open == 0L) {
    return(total)
  }
  paste0(
    total,
    ", plus ",
    cli::pluralize("{n_open} row{?s}"),
    " claimed by nobody, whose land the layer never measures"
  )
}

# Assertion (b), a diagnostic and never a repair.
#
# BOTH SIDES ON ONE GRAIN. The units and the level-0 shares are swept together,
# per (cell, container), so each side is read over the same elementary interval
# and never one against a total taken across every epoch of the other. Reading
# the units at one moment per CELL was the defect: a container whose units
# exactly reproduce its level-0 share in every year was reported ragged
# whenever the cell's fullest moment fell in a neighbour's epoch, and 84,522
# (cell, container) pairs of the year-aware level-0 read carry more than one
# epoch.
.level_ragged_coverage <- function(shares, base, granted, tol = 1e-8) {
  units <- dplyr::filter(shares, .data$polity_code %in% granted$polity_code)
  .level_container_segments(units, base) |>
    dplyr::filter(.data$in_window) |>
    dplyr::mutate(
      difference = .data$unit_share - .data$level0_share,
      reason = .level_ragged_reason(
        .data$n_container_rows,
        .data$n_units,
        .data$n_level0_rows,
        .data$difference,
        tol
      )
    ) |>
    dplyr::filter(!is.na(.data$reason)) |>
    .level_ragged_out()
}

# The running totals each side of assertion (b) contributes to the sweep.
.level_ragged_sums <- function() {
  c(
    "unit_share",
    "n_units",
    "n_container_rows",
    "level0_share",
    "n_level0_rows",
    "u_started",
    "b_started"
  )
}

# The same sweep as `.level_cell_segments()`, keyed on (cell, CONTAINER) and
# carrying both sides at once, so a segment states the container's unit share
# and its level-0 share over one and the same interval.
.level_container_segments <- function(units, base) {
  keys <- c("lon", "lat", "polity_code")
  dplyr::bind_rows(
    .level_unit_events(units),
    .level_base_events(base)
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$polity_code, .data$at) |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(.level_ragged_sums()), cumsum),
      .by = c("lon", "lat", "polity_code")
    ) |>
    .level_last_state(keys, .level_ragged_sums()) |>
    .level_ragged_window() |>
    .level_close_segments(keys)
}

# A granted container's rows of the layer as sweep events. `u_started` counts
# starts only, so its running total is how many of the container's unit rows
# the cell has seen begin, and the group's last value is how many there are.
.level_unit_events <- function(units) {
  starts <- tibble::tibble(
    lon = units$lon,
    lat = units$lat,
    polity_code = units$polity_code,
    at = units$start_year,
    unit_share = units$share,
    n_units = as.integer(!is.na(units$level_polity_code)),
    n_container_rows = as.integer(is.na(units$level_polity_code)),
    level0_share = 0,
    n_level0_rows = 0L,
    u_started = 1L,
    b_started = 0L
  )
  ends <- starts |>
    dplyr::mutate(
      at = units$end_year,
      dplyr::across(
        dplyr::all_of(c("unit_share", "n_units", "n_container_rows")),
        \(v) -v
      ),
      u_started = 0L
    )
  dplyr::bind_rows(starts, ends)
}

# The level-0 side of the same sweep: the container's own share of the cell,
# in whatever validity intervals `grid0` carries. A `grid0` with none is one
# epoch spanning the whole layer, which is the 2015 snapshot's shape.
.level_base_events <- function(base) {
  starts <- tibble::tibble(
    lon = base$lon,
    lat = base$lat,
    polity_code = base$polity_code,
    at = base$start_year,
    unit_share = 0,
    n_units = 0L,
    n_container_rows = 0L,
    level0_share = base$cell_area_frac,
    n_level0_rows = 1L,
    u_started = 0L,
    b_started = 1L
  )
  ends <- starts |>
    dplyr::mutate(
      at = base$end_year,
      dplyr::across(
        dplyr::all_of(c("level0_share", "n_level0_rows")),
        \(v) -v
      ),
      b_started = 0L
    )
  dplyr::bind_rows(starts, ends)
}

# THE EPOCHS ASSERTION (b) IS READ OVER. A granted container's DEPTH in a cell
# spans from its first unit row to its last, gaps inside it included. Outside
# that span the layer holds no units for the container at all, and comparing a
# year-scoped depth against a level-0 grid carrying no time dimension there is
# the open question at T31(j) rather than anything the units did: the 2015
# snapshot claims every year, so every granted cell would otherwise report a
# ragged epoch before its units began and another after they ended. What that
# leaves out is not lost -- a cell the layer does not fully claim in those
# years is reported by the unclaimed-land attribute, whose question it is.
# Where the container has NO unit row in the cell at all, its level-0 span is
# read instead, so a cell its depth never reaches is still reported.
.level_ragged_window <- function(states) {
  states |>
    dplyr::mutate(
      u_total = max(.data$u_started),
      b_total = max(.data$b_started),
      .by = c("lon", "lat", "polity_code")
    ) |>
    dplyr::mutate(
      in_window = dplyr::if_else(
        .data$u_total > 0L,
        .data$u_started > 0L &
          .data$u_started -
            .data$n_units -
            .data$n_container_rows <
            .data$u_total,
        .data$b_started > 0L &
          .data$b_started - .data$n_level0_rows < .data$b_total
      )
    )
}

.level_ragged_out <- function(ragged) {
  ragged |>
    dplyr::mutate(
      start_year = .level_open_to_na(.data$start_year),
      end_year = .level_open_to_na(.data$end_year)
    ) |>
    dplyr::select(dplyr::all_of(names(.level_ragged_prototype())))
}

# A container's depth window can contain an epoch in which the container is
# not in the cell AT ALL -- it leaves and comes back, which the year-aware
# level-0 read has 2,632 (cell, container, epoch) rows of. Both sides are then
# empty and they AGREE, so there is nothing to report: `no_unit_rows` states
# that level 0 puts the container in the cell and the depth gives it no unit
# there, which is false of an epoch level 0 does not put it in either. A
# diagnostic row whose two sides agree is noise, and enough of it hides the
# rows that do not.
.level_ragged_reason <- function(
  n_container_rows,
  n_units,
  n_level0_rows,
  difference,
  tol
) {
  dplyr::case_when(
    n_container_rows > 0L ~ "container_row_present",
    n_units == 0L & n_level0_rows == 0L ~ NA_character_,
    n_units == 0L ~ "no_unit_rows",
    n_level0_rows == 0L ~ "unit_outside_level0",
    abs(difference) > tol ~ "unit_share_mismatch",
    .default = NA_character_
  )
}

.level_ragged_prototype <- function() {
  tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    start_year = integer(),
    end_year = integer(),
    n_units = integer(),
    n_container_rows = integer(),
    unit_share = numeric(),
    level0_share = numeric(),
    difference = numeric(),
    reason = character()
  )
}

.level_warn_ragged <- function(ragged) {
  if (nrow(ragged) == 0L) {
    return(invisible(NULL))
  }
  counts <- table(ragged$reason)
  cells <- dplyr::n_distinct(ragged$lon, ragged$lat)
  cli::cli_warn(c(
    "!" = "{nrow(ragged)} (cell, container, epoch) row{?s} of the allocation
           layer are ragged: a granted country's units do not reproduce its
           level-0 share. {cells} cell{?s} carry one.",
    "*" = "{paste(names(counts), unname(counts), sep = ': ',
             collapse = '; ')}.",
    i = "Returned in the {.field ragged_coverage} attribute. They are NOT
         back-filled with the container -- that would restore the fold."
  ))
}

.level_attach_diagnostics <- function(layer, ragged, unclaimed) {
  attr(layer, "ragged_coverage") <- ragged
  attr(layer, "unclaimed_land") <- unclaimed
  layer
}

# --- Output grain ------------------------------------------------------------

# Decision 10's output grain, applied AFTER the engine returns rather than
# inside its year loop: the engine allocates at the granted depth, and what the
# caller gets back is a choice about reporting, not about allocation.
#
# The default folds granted-depth rows onto the container, so
# `(lon, lat, area_code, item_prod_code, year)` stays unique and the schema
# equals `main`'s. A result that carries no `level_polity_code` -- every level-0
# run -- is returned IDENTICALLY, which is what keeps the default path
# bit-for-bit.
.level_fold_output <- function(
  result,
  output_level = 0L,
  value_cols = c("rainfed_ha", "irrigated_ha")
) {
  output_level <- .check_grid_level(output_level, "output_level")
  if (!rlang::has_name(result, "level_polity_code")) {
    return(result)
  }
  if (output_level > 0L) {
    return(result)
  }
  value_cols <- intersect(value_cols, names(result))
  drop_cols <- c("level_polity_code", "level", "polycell_id", "cell_id")
  group_cols <- setdiff(names(result), c(value_cols, drop_cols))
  if (nrow(result) == 0L) {
    folded <- tibble::as_tibble(
      result[0L, c(group_cols, value_cols), drop = FALSE]
    )
  } else if (length(group_cols) == 0L) {
    sums <- lapply(
      stats::setNames(value_cols, value_cols),
      function(vc) sum(result[[vc]], na.rm = TRUE)
    )
    folded <- tibble::new_tibble(sums, nrow = 1L)
  } else {
    is_dup <- vctrs::vec_duplicate_detect(result[group_cols])
    if (!any(is_dup)) {
      folded <- tibble::as_tibble(
        result[, c(group_cols, value_cols), drop = FALSE]
      )
    } else if (length(value_cols) == 0L) {
      folded <- tibble::as_tibble(vctrs::vec_unique(result[group_cols]))
    } else {
      dup_idx <- which(is_dup)
      dup_sub <- result[dup_idx, , drop = FALSE]
      gid <- vctrs::vec_group_id(dup_sub[group_cols])
      n_g <- attr(gid, "n")
      f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
      first_dup <- which(!duplicated(gid))
      dup_cols <- c(
        lapply(stats::setNames(group_cols, group_cols), function(cn) {
          dup_sub[[cn]][first_dup]
        }),
        lapply(stats::setNames(value_cols, value_cols), function(vc) {
          .slp_lv_sum_by_f(dup_sub[[vc]], f, na_rm = TRUE)
        })
      )
      folded_dup <- tibble::new_tibble(dup_cols, nrow = n_g)
      pos_s <- which(!is_dup)
      if (length(pos_s) == 0L) {
        folded <- folded_dup
      } else {
        pos_d <- dup_idx[first_dup]
        singles <- result[pos_s, c(group_cols, value_cols), drop = FALSE]
        out <- dplyr::bind_rows(singles, folded_dup)
        folded <- tibble::as_tibble(out[order(c(pos_s, pos_d)), , drop = FALSE])
      }
    }
  }
  cli::cli_inform(
    "Output grain: folded {nrow(result)} granted-depth row{?s} onto
     {nrow(folded)} container-keyed row{?s}."
  )
  .level_check_output_key(folded, group_cols)
  whep_carry_access(folded, result)
}

.level_check_output_key <- function(folded, group_cols) {
  geo_col <- if (rlang::has_name(folded, "area_code")) {
    "area_code"
  } else {
    "polity_code"
  }
  key <- intersect(
    c(
      "lon",
      "lat",
      geo_col,
      "item_prod_code",
      "cft_name",
      "year"
    ),
    group_cols
  )
  dup <- if (
    nrow(folded) <= 1L ||
      length(key) == 0L ||
      !vctrs::vec_duplicate_any(folded[key])
  ) {
    0L
  } else {
    nrow(folded) - vctrs::vec_unique_count(folded[key])
  }
  if (dup > 0L) {
    cli::cli_abort(c(
      "The container-keyed output has {dup} duplicated key row{?s}.",
      x = "Key: {.field {key}}.",
      i = "A column that varies within a container's units survived the
           fold; declare it as a value column or summarise it first."
    ))
  }
  invisible(NULL)
}

# --- The run's coverage report -----------------------------------------------

.write_admin_coverage <- function(out_dir, coverage = NULL) {
  coverage <- coverage %||% admin_coverage_prototype()
  missing <- setdiff(names(admin_coverage_prototype()), names(coverage))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "{.arg coverage} is missing {length(missing)} column{?s}.",
      x = "{.field {missing}}.",
      i = "Its schema is {.fn admin_coverage_prototype}."
    ))
  }
  path <- file.path(out_dir, "admin_coverage.csv")
  # Subset to the prototype's columns so the file's schema is the same in every
  # run: a missing column is refused above, an extra one is a resolver
  # diagnostic that does not belong in the run's report.
  data.table::fwrite(
    coverage[names(admin_coverage_prototype())],
    path
  )
  path
}

# --- Real-data comparison (verification surface (ii)) ------------------------

# Compare two spatialization outputs by their sorted contents, at a stated
# tolerance. Values are rounded before hashing, because a bit-level hash of two
# sums that followed different input orders differs at the last ulp and would
# report every run as changed; the row keys are compared exactly.
#
# Used by the `WHEP_SPATIALIZE_OUT_DIR` leg in
# `tests/testthat/test_spatialize_levels.R`, and unit-tested offline on two
# small tibbles so the comparison itself is verified even where the real
# outputs are not available.
.compare_spatialize_outputs <- function(
  new,
  reference,
  key_cols = c(
    "year",
    "polity_code",
    "area_code",
    "lon",
    "lat",
    "item_prod_code"
  ),
  value_cols = c("rainfed_ha", "irrigated_ha"),
  tolerance = 1e-9
) {
  .check_spatialize_tol(tolerance)
  key_cols <- intersect(key_cols, intersect(names(new), names(reference)))
  value_cols <- intersect(value_cols, intersect(names(new), names(reference)))
  digest_new <- .spatialize_content_hash(new, key_cols, value_cols, tolerance)
  digest_ref <- .spatialize_content_hash(
    reference,
    key_cols,
    value_cols,
    tolerance
  )
  list(
    identical = identical(digest_new$hash, digest_ref$hash),
    rows_new = nrow(new),
    rows_reference = nrow(reference),
    hash_new = digest_new$hash,
    hash_reference = digest_ref$hash,
    max_abs_diff = .spatialize_max_diff(
      digest_new$data,
      digest_ref$data,
      key_cols,
      value_cols
    ),
    key_cols = key_cols,
    value_cols = value_cols,
    tolerance = tolerance
  )
}

.check_spatialize_tol <- function(tolerance) {
  if (
    !is.numeric(tolerance) ||
      length(tolerance) != 1L ||
      !is.finite(tolerance) ||
      tolerance < 0
  ) {
    cli::cli_abort(
      "{.arg tolerance} must be a single non-negative finite number."
    )
  }
  invisible(tolerance)
}

.spatialize_content_hash <- function(data, key_cols, value_cols, tolerance) {
  .check_spatialize_tol(tolerance)
  slim <- data |>
    tibble::as_tibble() |>
    dplyr::select(dplyr::all_of(c(key_cols, value_cols))) |>
    dplyr::arrange(dplyr::pick(dplyr::all_of(key_cols)))
  hashed <- if (tolerance > 0) {
    digits <- max(0L, as.integer(round(-log10(tolerance))))
    dplyr::mutate(
      slim,
      dplyr::across(dplyr::all_of(value_cols), \(x) round(x, digits))
    )
  } else {
    slim
  }
  list(hash = rlang::hash(as.data.frame(hashed)), data = slim)
}

.spatialize_max_diff <- function(new, reference, key_cols, value_cols) {
  if (nrow(new) != nrow(reference)) {
    return(NA_real_)
  }
  if (nrow(new) == 0L || length(value_cols) == 0L) {
    return(0)
  }
  joined <- dplyr::inner_join(
    new,
    reference,
    by = key_cols,
    suffix = c("_new", "_ref")
  )
  if (nrow(joined) != nrow(new)) {
    return(NA_real_)
  }
  diffs <- purrr::map_dbl(value_cols, \(cl) {
    max(abs(joined[[paste0(cl, "_new")]] - joined[[paste0(cl, "_ref")]]))
  })
  max(c(0, diffs))
}

# Peak memory of the current session, in MB. `gc()`'s per-row max-used megabyte
# column (the sixth) is the only peak figure base R exposes on every platform,
# so the floor recorded in the PR body is this and is LABELLED as such: it is
# the R heap high-water mark, not the process RSS the operating system reports,
# and it never falls until `gc(reset = TRUE)`.
.spatialize_peak_mb <- function() {
  usage <- gc(reset = FALSE, full = TRUE)
  round(sum(usage[, 6L]), 1)
}

# --- Two-level crop allocation (whep#1000 T13) -------------------------------

#' Allocate national crop areas at a granted containment depth
#'
#' @description
#' The two-level allocation: a national total is split across the
#' administrative units of its container by reported harvested-**area**
#' shares, and each unit's target is then spread across that unit's cells
#' by the gridded pattern the engine already uses, under one capacity
#' ceiling, in ONE pass per country. Items with no statistics travel in the
#' same pass on pattern-implied unit shares, so a constrained country is
#' allocated at one grain and a cell's capacity is shared by everything in
#' it.
#'
#' @section The composite key and where it must be carried:
#' A granted-depth compartment is identified by **`(area_code,
#' level_polity_code)`**: the container's integer reporting code, which
#' every `area_code`-typed join, [add_area_name()] and the `area_key`
#' switch keep working on, plus the unit's polity code from the containment
#' edge (`NA` at level 0). The pair travels through the whole chain, and
#' these are the places that had to learn it:
#'
#' \describe{
#'   \item{`.compartment_id_cols()`}{already appends `level_polity_code`
#'     (T12), so every capacity, redistribution and CFT grouping keyed on
#'     it followed for free.}
#'   \item{The engine's national-table join and share denominators}{
#'     `.spatialize_year()` joined `country_areas` to the grid on
#'     `(area_code, item_prod_code)` and formed `rf_pot_sum` /
#'     `ir_pot_sum` / `rainfed_sum` / `irrigated_sum` on the same pair.
#'     Both now use `.alloc_target_cols()`, the grain the NATIONAL TABLE is
#'     keyed at. That is the load-bearing distinction: the key comes from
#'     the targets, never from the grid, because a unit-keyed grid under a
#'     container-keyed national table is the pattern-implied case and must
#'     stay one national total.}
#'   \item{The LUH2 type-potential fallback}{`type_pot` decides per group
#'     whether a crop has any of its LUH2 type to sit in; grouped on the
#'     container it would let one unit's type cropland keep another unit
#'     out of the whole-group fallback.}
#'   \item{`.redistribute_country_dt()`}{`.crop_group` was `item_prod_code`
#'     alone. It is now the target grain inside the country, so the logit
#'     passes and the final rescale conserve each (unit, item). This is
#'     the grouping error the machine criterion pins: with the item alone,
#'     a unit whose cells are too small has its excess pushed across the
#'     border into a sibling, the two units' targets swap, and every
#'     national total still reconciles.}
#'   \item{`.warn_unallocated_crops()`}{reports at the target grain, so a
#'     unit that cannot place its target is visible instead of being
#'     averaged into its container's success.}
#'   \item{The capacity ceiling}{`.capacity_bases()` keys the unit
#'     multi-cropping factor on `(area_code, level_polity_code)`.}
#' }
#'
#' Two places do **not** carry it, for stated reasons.
#' `.redistribute_countries_dt()` still iterates `area_code`: it is a
#' memory bound on the per-country working set, and the compartment key is
#' inside each subset, so splitting further would only make the chunks
#' smaller. `.compartment_interval_groups()` stays on `(lon, lat,
#' area_code)` because `polycell_id` -- and, at depth, the unit code --
#' changes at a succession, which is exactly what its open-ended-interval
#' test must see across.
#'
#' @section What binds, and what is only measured:
#' \itemize{
#'   \item The national total binds. Admin statistics set the within-country
#'     shape and nothing else; a yield or production row never binds
#'     (decision T31(i)) and is dropped, counted, by
#'     [build_level_crop_targets()].
#'   \item The reported share binds inside the country. Where a unit's
#'     target does not fit its cells, the target wins and the ceiling gives
#'     way; the excess is measured per unit, at both multi-cropping bases,
#'     and returned in `breach` (decisions T31(c), T31(g)).
#'   \item Partial coverage raises a RESIDUAL pseudo-unit carrying
#'     `national - admin_sum`, supported by the non-reporting units' cells
#'     only. With complete coverage there is no residual: the reported units
#'     rescale proportionally and the leftover is a diagnostic, refused only
#'     beyond both tolerances (decisions T31(a), T31(d)).
#' }
#'
#' @param country_areas National crop areas, as
#'   [build_gridded_landuse()] takes them: `year`, `area_code`,
#'   `item_prod_code`, `harvested_area_ha` and optionally
#'   `irrigated_area_ha`. Keyed on the CONTAINER; the unit split is this
#'   function's job. A negative `harvested_area_ha` is refused first, as
#'   `whep_alloc_negative_national`: the irrigation check would otherwise
#'   read it as a row with more irrigated than harvested area and say so.
#' @param crop_patterns Per-cell crop pattern, as
#'   [build_gridded_landuse()] takes it.
#' @param gridded_cropland Per-cell cropland extent, as
#'   [build_gridded_landuse()] takes it.
#' @param allocation_layer One country grid choosing a depth per country,
#'   from [build_allocation_layer()]: granted countries arrive as their
#'   units, every other country as its level-0 row.
#' @param admin_shares Resolved admin shares -- the `shares` element of
#'   [resolve_admin_shares()], optionally completed by
#'   [backcast_admin_shares()]. `NULL` allocates every item on
#'   pattern-implied unit shares.
#' @param config Named list. Every [build_gridded_landuse()] key is
#'   forwarded (and validated there); `pattern_extension` is fixed to
#'   `"granted_units"` by decision T31(b). This function's own keys are
#'   `tolerance_relative` (0.10), `tolerance_absolute` (1000 ha) and
#'   `conservation_tolerance` (1e-6, relative).
#'
#' @return A list of seven tibbles:
#'
#' - `allocation`: the gridded rows, at unit grain, exactly the
#'   [build_gridded_landuse()] schema plus `level_polity_code`.
#' - `targets`: one row per `(year, area_code, level_polity_code,
#'   item_prod_code)` with `share`, `target_ha`, `irrigated_target_ha`,
#'   `rainfed_target_ha`, `irrigation_clipped_ha` and the regime,
#'   `method_crop_alloc`.
#' - `coverage`: one row per `(year, area_code, item_prod_code)` with
#'   `n_units`, `n_units_reporting`, `coverage`, `admin_sum`,
#'   `residual_target_ha`, `discrepancy_ha` and the denominator `basis`.
#' - `breach`: the capacity excess per `(year, area_code,
#'   level_polity_code, item_prod_code, mc_basis)`.
#' - `straddle`: per unit and item, `n_cells`, `straddle_sibling`,
#'   `straddle_foreign` and `cell_limited`.
#' - `conservation`: allocated against target, at container and unit grain.
#'   The container's target is the NATIONAL total, so hectares that became no
#'   unit's target are visible here as well as in `coverage$dropped_ha`; the
#'   unit rows are warned about only where their container reconciles, which
#'   is the sibling-absorption failure they exist to see.
#' - `bridges`: per `(area_code, item_prod_code, treatment)`, how many years
#'   of the shares were not observed and the longest contiguous run of them,
#'   so a 60-year LUH2 bridge is visible rather than merely legal (decision
#'   T31(e)).
#'
#' @seealso [build_level_crop_targets()], [build_allocation_layer()],
#'   [build_gridded_landuse()].
#' @export
#'
#' @examples
#' # Two units of container 1 (Armenia), one cell each, one crop.
#' layer <- tibble::tribble(
#'   ~lon,  ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
#'   0.25, 50.25,         1L, "A-A1-1900-2100",       1L,               1,
#'   0.75, 50.25,         1L, "A-A2-1900-2100",       1L,               1
#' )
#' shares <- tibble::tribble(
#'   ~area_code, ~level_polity_code, ~item_prod_code, ~year, ~value,
#'           1L, "A-A1-1900-2100",               15L, 2000L,     150,
#'           1L, "A-A2-1900-2100",               15L, 2000L,     100
#' ) |>
#'   dplyr::mutate(level = 1L, indicator_used = "area_harvested")
#' out <- allocate_level_crops(
#'   country_areas = tibble::tibble(
#'     year = 2000L, area_code = 1L, item_prod_code = 15L,
#'     harvested_area_ha = 250
#'   ),
#'   crop_patterns = tibble::tibble(
#'     lon = c(0.25, 0.75), lat = 50.25, item_prod_code = 15L,
#'     harvest_fraction = c(0.5, 0.5)
#'   ),
#'   gridded_cropland = tibble::tibble(
#'     lon = c(0.25, 0.75), lat = 50.25, year = 2000L,
#'     cropland_ha = c(1000, 1000)
#'   ),
#'   allocation_layer = layer,
#'   admin_shares = shares
#' )
#' out$targets[c("level_polity_code", "target_ha", "method_crop_alloc")]
allocate_level_crops <- function(
  country_areas,
  crop_patterns,
  gridded_cropland,
  allocation_layer,
  admin_shares = NULL,
  config = list()
) {
  legacy <- rlang::has_name(country_areas, "area_code") ||
    !rlang::has_name(country_areas, "polity_code")
  in_key <- if (legacy) "area_code" else "polity_code"
  .check_columns(
    country_areas,
    c("year", in_key, "item_prod_code", "harvested_area_ha"),
    "country_areas"
  )
  layer_raw <- .lv_as_clean_tibble(
    .normalize_country_grid(allocation_layer, "allocation_layer")
  )
  .check_columns(layer_raw, c("lon", "lat", in_key), "allocation_layer")
  .alloc_check_layer(layer_raw)
  split <- .alloc_split_config(config)
  if (!legacy && !identical(split$engine$area_key, "grid")) {
    cli::cli_abort(
      "Polity-native allocation cannot be folded to numeric area buckets.",
      class = "whep_polity_key"
    )
  }
  national <- .ensure_irrigation_cols(.lv_as_clean_tibble(country_areas))
  layer <- if (legacy) .level_encode_legacy(layer_raw) else layer_raw
  if (legacy) {
    national <- .level_encode_legacy(national)
  }
  admin_shares_in <- .alloc_encode_shares_input(admin_shares, legacy)
  # Finite check first, then sign check before the irrigation cap check so
  # non-finite or negative areas abort with the exact cause.
  .alloc_check_finite_national(national, legacy = legacy)
  .alloc_check_negative_national(national, legacy = legacy)
  .check_irrigation_within_area(national)
  national <- .alloc_filter_years(national, split$engine$years)
  weights <- .alloc_unit_weights(
    national,
    crop_patterns,
    gridded_cropland,
    layer_raw,
    split$engine,
    legacy = legacy
  )
  .alloc_warn_unweighted(national, weights, legacy = legacy)
  built <- .build_crop_targets_native(
    national,
    weights,
    admin_shares_in,
    tolerance_relative = split$own$tolerance_relative,
    tolerance_absolute = split$own$tolerance_absolute,
    legacy = legacy
  )
  .alloc_warn_dropped(built$coverage, legacy = legacy)
  parts <- .alloc_run_engine(
    .alloc_engine_areas(built$targets),
    crop_patterns,
    gridded_cropland,
    if (legacy) layer_raw else layer,
    split$engine,
    legacy = legacy
  )
  alloc_polity <- if (legacy) {
    .level_encode_legacy(parts$allocation)
  } else {
    parts$allocation
  }
  breach_polity <- if (legacy && nrow(parts$breach) > 0L) {
    .level_encode_legacy(parts$breach)
  } else {
    parts$breach
  }
  breach_out <- .alloc_unit_breach(breach_polity)
  straddle_out <- .alloc_straddle(alloc_polity, layer)
  conservation_out <- .alloc_conservation(
    alloc_polity,
    built$targets,
    split$own$conservation_tolerance,
    legacy = legacy
  )
  bridges_out <- .alloc_bridge_report(admin_shares_in)
  res_out <- if (!legacy) {
    list(
      allocation = parts$allocation,
      targets = built$targets,
      coverage = built$coverage,
      breach = breach_out,
      straddle = straddle_out,
      conservation = conservation_out,
      bridges = bridges_out
    )
  } else {
    list(
      allocation = parts$allocation,
      targets = .level_decode_legacy(
        built$targets,
        c("year", "area_code", "item_prod_code", "level_polity_code")
      ),
      coverage = .level_decode_legacy(
        built$coverage,
        c("year", "area_code", "item_prod_code")
      ),
      breach = .level_decode_legacy(
        breach_out,
        c("year", "area_code", "level_polity_code", "item_prod_code")
      ),
      straddle = .level_decode_legacy(
        straddle_out,
        c("year", "area_code", "level_polity_code", "item_prod_code")
      ),
      conservation = .level_decode_legacy(
        conservation_out,
        c("grain", "year", "area_code", "item_prod_code")
      ),
      bridges = .level_decode_legacy(
        bridges_out,
        c("area_code", "item_prod_code", "treatment")
      )
    )
  }
  lapply(res_out, function(el) {
    whep_carry_access(
      el,
      country_areas,
      crop_patterns,
      gridded_cropland,
      allocation_layer,
      admin_shares
    )
  })
}

#' Split a national crop total across the units of its container
#'
#' @description
#' The first half of [allocate_level_crops()], exposed on its own because
#' the reconciliation diagnostics read it: it turns national totals plus
#' resolved admin shares into one target per `(year, container, unit,
#' item)`, and says on every row which regime produced it.
#'
#' @section How the denominator is chosen:
#' Per `(year, area_code, item_prod_code)`, writing `D` for the
#' denominator each unit's reported value is divided by:
#'
#' \describe{
#'   \item{`"pattern"`}{No unit reports. Every unit's share is its own
#'     pattern weight over the group's, `method_crop_alloc =
#'     "pattern_implied"` -- or `"pattern_national"` where the container is
#'     at level 0 and is therefore its own single unit.}
#'   \item{`"admin_sum"`}{Every unit of the layer reports a value:
#'     complete coverage, so `D = admin_sum` and the reported units rescale
#'     proportionally onto the national total. The leftover is a
#'     diagnostic; it is refused only when it breaks BOTH tolerances
#'     (decision T31(d)).}
#'   \item{`"residual"`}{Some units report a value: `D = max(admin_sum,
#'     national)`, so a reported value binds in absolute hectares while
#'     `admin_sum` is below the national total, and rescales down when it
#'     is above. The residual, `1 - admin_sum / D` of the total, is split
#'     across the units that reported NO absolute area, and never touches a
#'     unit that did (decision T31(a)). Those units' pattern weights split
#'     it -- unless every one of them declares a share, in which case the
#'     declared shares do, because that is what a declared share states.}
#'   \item{`"share_normalised"`}{The rows carry a `share` and no `value`,
#'     which is what [backcast_admin_shares()] produces: the shares already
#'     sum to 1 over the units they cover, so they are used as they stand
#'     and a unit outside them gets zero. `method_crop_alloc =
#'     "admin_backcast_luh2"`.}
#' }
#'
#' `method_crop_alloc` therefore takes one of `"pattern_national"` (a
#' container the layer holds at level 0, which is its own single unit),
#' `"pattern_implied"`, `"admin_area_shares"`, `"admin_backcast_luh2"`,
#' `"admin_residual"` (a unit carrying its share of the residual on the
#' weights that split it -- whether because it reported nothing, or because
#' it declared a share the split did not run on) and `"unallocated"` (a unit
#' whose target is 0: the shares do not cover it and no residual reaches it,
#' or the group had neither pattern weight nor cropland for anything to be
#' split on, `coverage$weight_basis == "none"`). The column names what placed
#' the hectares, so a unit whose declared share was displaced by the pattern
#' weights is `"admin_residual"` and not `"admin_area_shares"`, and a group
#' the pattern never ran on is `"unallocated"` and not `"pattern_implied"`.
#'
#' A group whose reported values are all zero while the national total is
#' positive cannot set a shape. Under complete coverage every share is 0,
#' the hectares are counted in `coverage$dropped_ha`, and the T31(d)
#' refusal fires on any group where that matters (the discrepancy is then
#' 100% of the national total). Where that leaves NO positive target at all,
#' [allocate_level_crops()] returns the empty allocation beside this
#' coverage rather than calling an engine with nothing to place.
#'
#' An admin-share row carrying no `level_polity_code` names no unit -- that
#' is what [resolve_admin_units()] leaves on a unit it could not resolve --
#' and is dropped, counted and named before the split. `NA` is the layer's
#' own value for "this container is at level 0 and IS its own unit", so such
#' a row would otherwise bind the container's own row and publish one
#' unresolved province as the country's complete subnational evidence.
#'
#' @section What counts as a report:
#' One predicate. A unit reports when it carries a `value`, a `share`, or
#' both, and `coverage$n_units_reporting` counts exactly the units that then
#' bind. `reports_value` -- an ABSOLUTE area -- is a narrower question, and
#' it decides two things only: which denominator the group uses, and which
#' units the residual is spread over. So a unit declaring a share and no
#' value is a reporter, and it takes a slice of the residual the valued
#' units left. What sizes that slice is a property of the candidate SET,
#' not of the unit: where every residual candidate declares a share, those
#' shares split the residual (`coverage$weight_basis` is then
#' `"declared"`) and the declared share binds; where only some do, the
#' pattern weights split it, because a declared fraction and a hectare of
#' potential are not the same quantity. In that second case the unit is
#' allocated exactly as a silent one is, and `method_crop_alloc` says so.
#'
#' A negative reported value, a negative declared share and a negative
#' derived target are all refused (classes `whep_alloc_negative_value` and
#' `whep_alloc_negative_target`); [allocate_level_crops()] refuses a
#' negative national total ahead of both, as
#' `whep_alloc_negative_national`. A negative target is dropped by the
#' engine's positivity filter, after which the remaining units divide the
#' whole national total between them: the container over-allocates and
#' nothing downstream can see the row that is not there.
#'
#' @section Irrigation:
#' The unit's irrigated target is the national irrigated area split by the
#' engine's own `ir_potential` aggregated per unit, so the two steps
#' compose; where a group has no irrigated potential the split falls to the
#' units' irrigated cropland, and where there is none of that either the
#' irrigated area is unplaceable and is reported as such, because the
#' engine would drop it too. The rainfed target is the remainder, and the
#' irrigated target is clipped at the unit's area target so the remainder
#' is never negative -- the engine computes `harvested - irrigated` with no
#' clipping and lets a negative row through its output filter. Clipped
#' hectares are reported per unit in `irrigation_clipped_ha` and are NOT
#' redistributed to units with room: that would be an allocation rule
#' nothing has decided.
#'
#' @param country_areas National crop areas keyed on the container; see
#'   [allocate_level_crops()].
#' @param unit_weights Per-unit pattern weights, from
#'   `.alloc_unit_weights()`: `year`, `area_code`, `level_polity_code`,
#'   `item_prod_code`, `weight_rainfed`, `weight_irrigated`,
#'   `cropland_rainfed_ha`, `cropland_irrigated_ha`, `n_cells`.
#' @param admin_shares Resolved admin shares, or `NULL`.
#' @param tolerance_relative Relative discrepancy above which a
#'   complete-coverage group is refused, `0.10` by decision T31(d).
#' @param tolerance_absolute Absolute discrepancy, in hectares, above which
#'   the same group is refused, `1000` by decision T31(d). BOTH must be
#'   breached.
#'
#' @return A list of two tibbles, `targets` and `coverage`; see
#'   [allocate_level_crops()] for their columns.
#'
#' @export
#'
#' @examples
#' weights <- tibble::tibble(
#'   year = 2000L,
#'   area_code = 1L,
#'   level_polity_code = c("A1", "A2"),
#'   item_prod_code = 15L,
#'   weight_rainfed = c(400, 600),
#'   weight_irrigated = 0,
#'   cropland_rainfed_ha = c(800, 1200),
#'   cropland_irrigated_ha = 0,
#'   n_cells = 1L
#' )
#' national <- tibble::tibble(
#'   year = 2000L, area_code = 1L, item_prod_code = 15L,
#'   harvested_area_ha = 1000
#' )
#' build_level_crop_targets(national, weights)$targets
build_level_crop_targets <- function(
  country_areas,
  unit_weights,
  admin_shares = NULL,
  tolerance_relative = 0.1,
  tolerance_absolute = 1000
) {
  legacy <- rlang::has_name(unit_weights, "area_code") ||
    !rlang::has_name(unit_weights, "polity_code")
  in_key <- if (legacy) "area_code" else "polity_code"
  .check_columns(
    unit_weights,
    c(
      "year",
      in_key,
      "level_polity_code",
      "item_prod_code",
      "weight_rainfed",
      "weight_irrigated"
    ),
    "unit_weights"
  )
  .check_columns(
    country_areas,
    c("year", in_key, "item_prod_code", "harvested_area_ha"),
    "country_areas"
  )
  national <- .ensure_irrigation_cols(.lv_as_clean_tibble(country_areas))
  weights_in <- .lv_as_clean_tibble(unit_weights)
  if (legacy) {
    national <- .level_encode_legacy(national)
    weights_in <- .level_encode_legacy(weights_in)
  }
  shares_in <- .alloc_encode_shares_input(admin_shares, legacy)
  out <- .build_crop_targets_native(
    national,
    weights_in,
    shares_in,
    tolerance_relative = tolerance_relative,
    tolerance_absolute = tolerance_absolute,
    legacy = legacy
  )
  res_out <- if (!legacy) {
    out
  } else {
    list(
      targets = .level_decode_legacy(
        out$targets,
        c("year", "area_code", "item_prod_code", "level_polity_code")
      ),
      coverage = .level_decode_legacy(
        out$coverage,
        c("year", "area_code", "item_prod_code")
      )
    )
  }
  lapply(res_out, function(el) {
    whep_carry_access(el, country_areas, unit_weights, admin_shares)
  })
}

.alloc_encode_shares_input <- function(admin_shares, legacy) {
  if (!legacy || is.null(admin_shares)) {
    return(admin_shares)
  }
  if (nrow(admin_shares) > 0L) {
    .check_columns(
      admin_shares,
      c("year", "area_code", "level_polity_code", "item_prod_code"),
      "admin_shares"
    )
    return(.level_encode_legacy(admin_shares))
  }
  if (rlang::has_name(admin_shares, "area_code")) {
    return(.level_encode_legacy(admin_shares))
  }
  admin_shares
}

.build_crop_targets_native <- function(
  national,
  unit_weights,
  admin_shares = NULL,
  tolerance_relative = 0.1,
  tolerance_absolute = 1000,
  legacy = FALSE
) {
  .alloc_check_finite_national(national, legacy = legacy)
  .alloc_check_negative_irrig(national, legacy = legacy)
  shares <- .alloc_prepare_shares(admin_shares, legacy = legacy)
  placeable <- unit_weights |>
    .lv_as_clean_tibble() |>
    dplyr::inner_join(
      national,
      by = c("year", "polity_code", "item_prod_code"),
      relationship = "many-to-one"
    )
  .alloc_warn_unmatched_shares(shares, placeable)
  rows <- placeable |>
    dplyr::left_join(
      shares,
      by = c("year", "polity_code", "level_polity_code", "item_prod_code"),
      relationship = "many-to-one",
      # `.alloc_prepare_shares()` has already removed every unresolved row, so
      # this cannot bind `NA` to the level-0 container's `NA`. Said here too:
      # a share row that names no unit must never match one, and dplyr's
      # default is that it does.
      na_matches = "never"
    ) |>
    .alloc_group_state() |>
    .alloc_area_shares()
  # Before the irrigation split, not after: the split clips the irrigated
  # target at the area target, so a negative area target makes it report
  # hectares "clipped" that only exist because the target is impossible.
  .alloc_check_negative_targets(rows)
  rows <- .alloc_irrigation_split(rows)
  .alloc_refuse_discrepancy(
    rows,
    tolerance_relative,
    tolerance_absolute,
    legacy = legacy
  )
  list(
    targets = .alloc_targets_out(rows),
    coverage = .alloc_coverage(rows)
  )
}

# --- Configuration -----------------------------------------------------------

.alloc_own_defaults <- function() {
  list(
    tolerance_relative = 0.1,
    tolerance_absolute = 1000,
    conservation_tolerance = 1e-6
  )
}

# This function's own keys are peeled off before the rest goes to the
# engine, which refuses a key it does not know. `pattern_extension` is not
# among either: decision T31(b) fixes it at `"granted_units"` here.
.alloc_split_config <- function(config) {
  nms <- names(config)
  bad_names <- length(config) > 0L &&
    (is.null(nms) || anyNA(nms) || any(!nzchar(trimws(nms))))
  if (!is.list(config) || bad_names) {
    cli::cli_abort("{.arg config} must be a named list.")
  }
  own <- utils::modifyList(
    .alloc_own_defaults(),
    config[intersect(names(config), names(.alloc_own_defaults()))]
  )
  engine <- config[setdiff(names(config), names(.alloc_own_defaults()))]
  if (!is.null(engine$cft_mapping)) {
    cli::cli_abort(c(
      "{.arg cft_mapping} is not allocated through {.fn allocate_level_crops}.",
      i = "The diagnostics it returns are keyed on {.field item_prod_code};
           aggregate the {.field allocation} to CFTs afterwards."
    ))
  }
  if (!is.null(engine$pattern_extension)) {
    cli::cli_abort(
      "{.arg pattern_extension} is fixed at {.val granted_units} here."
    )
  }
  engine <- utils::modifyList(.landuse_config_defaults(), engine)
  engine$pattern_extension <- "granted_units"
  list(own = own, engine = engine)
}

.alloc_check_layer <- function(layer) {
  granted <- rlang::has_name(layer, "level_polity_code") &&
    any(!is.na(layer$level_polity_code))
  if (granted) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.arg allocation_layer} grants no country a depth.",
      x = "No row carries a {.field level_polity_code}.",
      i = "A layer with nothing granted is a level-0 grid; allocate it with
           {.fn build_gridded_landuse}, which is the unchanged path."
    ),
    class = "whep_alloc_no_granted_depth"
  )
}

.alloc_filter_years <- function(national, years) {
  if (is.null(years)) {
    return(national)
  }
  dplyr::filter(national, year %in% as.integer(years))
}

# --- Unit weights: the engine's own pre-capacity potential -------------------

# The weights the unit split uses are computed with the ENGINE's helpers on
# the ENGINE's inputs, not by a second implementation of the potential: the
# plan's irrigation rule ("the engine's `ir_potential`, aggregated per
# unit") only composes if the two are the same quantity.
.alloc_empty_unit_weights <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    level_polity_code = character(),
    item_prod_code = integer(),
    weight_rainfed = numeric(),
    weight_irrigated = numeric(),
    cropland_rainfed_ha = numeric(),
    cropland_irrigated_ha = numeric(),
    n_cells = integer()
  )
}

.alloc_unit_weights <- function(
  national,
  crop_patterns,
  gridded_cropland,
  layer,
  engine,
  legacy = FALSE
) {
  years <- sort(unique(as.integer(national$year)))
  if (length(years) == 0L) {
    return(.alloc_empty_unit_weights())
  }
  cropland <- .ensure_gridded_irrigation(gridded_cropland)
  type_cl <- engine$type_cropland
  ctx <- list(
    national = national,
    nat_idx = .slp_lv_year_index(national),
    crop_patterns = crop_patterns,
    cropland = cropland,
    cl_idx = .slp_lv_year_index(cropland),
    type_cl = type_cl,
    tcl_idx = if (!is.null(type_cl)) .slp_lv_year_index(type_cl) else NULL,
    layer = layer,
    engine = engine,
    type_lookup = .alloc_type_lookup(engine),
    legacy = legacy
  )
  ctx$grids_by_yr <- .slp_lv_grids_by_year(layer, years, legacy = legacy)
  parts <- purrr::map(years, \(yr) .alloc_weights_one_year(yr, ctx))
  non_empty <- vapply(parts, function(x) nrow(x) > 0L, logical(1L))
  if (!any(non_empty)) {
    return(.alloc_empty_unit_weights())
  }
  out <- data.table::rbindlist(parts[non_empty], use.names = TRUE)
  data.table::setDF(out)
  .lv_as_clean_tibble(out)
}

.alloc_type_lookup <- function(engine) {
  if (is.null(engine$type_cropland) || is.null(engine$type_mapping)) {
    return(NULL)
  }
  engine$type_mapping |>
    dplyr::select("item_prod_code", "luh2_type") |>
    dplyr::distinct()
}

.alloc_weights_one_year <- function(yr, ctx) {
  yr_key <- as.character(as.integer(yr))
  grid_yr <- if (!is.null(ctx$grids_by_yr)) {
    ctx$grids_by_yr[[yr_key]]
  } else {
    g <- .filter_country_grid_year(ctx$layer, yr)
    if (isTRUE(ctx$legacy) && nrow(g) > 0L) .level_encode_legacy(g) else g
  }
  if (is.null(grid_yr) || nrow(grid_yr) == 0L) {
    cli::cli_abort("No {.arg allocation_layer} rows valid for year {yr}.")
  }
  ca <- if (!is.null(ctx$nat_idx)) {
    rows <- ctx$nat_idx[[yr_key]]
    if (is.null(rows)) {
      ctx$national[0L, , drop = FALSE]
    } else {
      ctx$national[rows, , drop = FALSE]
    }
  } else {
    dplyr::filter(ctx$national, year == yr)
  }
  cl_yr <- if (!is.null(ctx$cl_idx)) {
    rows <- ctx$cl_idx[[yr_key]]
    if (is.null(rows)) {
      ctx$cropland[0L, , drop = FALSE]
    } else {
      ctx$cropland[rows, , drop = FALSE]
    }
  } else {
    dplyr::filter(ctx$cropland, year == yr)
  }
  tcl_yr <- if (is.null(ctx$engine$type_cropland)) {
    NULL
  } else if (!is.null(ctx$tcl_idx)) {
    rows <- ctx$tcl_idx[[yr_key]]
    if (is.null(rows)) {
      ctx$type_cl[0L, , drop = FALSE]
    } else {
      ctx$type_cl[rows, , drop = FALSE]
    }
  } else {
    .alloc_type_cropland_year(ctx$engine$type_cropland, yr)
  }
  unit_cols <- .alloc_unit_item_cols()
  base <- .build_base_grid_cp(grid_yr, ctx$crop_patterns, ctx$type_lookup) |>
    .extend_base_grid_pattern(
      grid_yr,
      ca,
      list(
        pattern_extension = "granted_units",
        type_lookup = ctx$type_lookup
      )
    )
  pot <- .spatialize_cell_potential(
    base,
    cl_yr,
    tcl_yr,
    unit_cols,
    yr
  )
  n_p <- nrow(pot)
  if (n_p == 0L) {
    return(.alloc_empty_unit_weights())
  }
  hf <- pot[["harvest_fraction"]]
  rf <- pot[["rainfed_ha"]]
  ir <- pot[["irrigated_ha"]]
  w_rf <- hf * rf
  w_ir <- hf * ir
  gid <- vctrs::vec_group_id(
    pot[, c("polity_code", "level_polity_code", "item_prod_code"), with = FALSE]
  )
  n_g <- attr(gid, "n")
  f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
  first_pos <- which(!duplicated(gid))
  tibble::new_tibble(
    list(
      year = rep(as.integer(yr), n_g),
      polity_code = pot[["polity_code"]][first_pos],
      level_polity_code = pot[["level_polity_code"]][first_pos],
      item_prod_code = pot[["item_prod_code"]][first_pos],
      weight_rainfed = .slp_lv_sum_by_f(w_rf, f, na_rm = TRUE),
      weight_irrigated = .slp_lv_sum_by_f(w_ir, f, na_rm = TRUE),
      cropland_rainfed_ha = .slp_lv_sum_by_f(rf, f, na_rm = TRUE),
      cropland_irrigated_ha = .slp_lv_sum_by_f(ir, f, na_rm = TRUE),
      n_cells = tabulate(gid, nbins = n_g)
    ),
    nrow = n_g
  )
}

# Reversible bijective integer-slot adapter for calling `R/spatialize.R`'s
# level-aware helpers until sibling Policy-11 work migrates `R/spatialize.R`
# for `polity_code + level_polity_code`. Uses synthetic IDs >= 900001 so no
# crosswalk bucket warning or lookup collision occurs.
.alloc_polity_slots <- function(a, b) {
  sort(unique(c(as.character(a$polity_code), as.character(b$polity_code))))
}

.alloc_encode_slots <- function(df, slots) {
  out <- tibble::as_tibble(df)
  out$area_code <- 900000L + match(as.character(out$polity_code), slots)
  dplyr::select(out, -"polity_code")
}

.alloc_decode_slots <- function(df, slots, after = "year") {
  out <- tibble::as_tibble(df)
  if (!rlang::has_name(out, "area_code")) {
    return(out)
  }
  out$polity_code <- slots[as.integer(out$area_code) - 900000L]
  out <- dplyr::select(
    out,
    -dplyr::any_of(c(
      "area_code",
      "polity_area_code",
      "polity_mapping_status"
    )),
    -dplyr::starts_with("reporting_polity_")
  )
  if (!is.null(after) && rlang::has_name(out, after)) {
    dplyr::relocate(out, "polity_code", .after = dplyr::all_of(after))
  } else {
    dplyr::relocate(out, "polity_code", .before = 1L)
  }
}

.alloc_type_cropland_year <- function(type_cropland, yr) {
  if (is.null(type_cropland)) {
    return(NULL)
  }
  dplyr::filter(type_cropland, year == yr)
}

.alloc_unit_item_cols <- function() {
  c("polity_code", "level_polity_code", "item_prod_code")
}

.alloc_group_cols <- function() {
  c("year", "polity_code", "item_prod_code")
}

# --- Admin shares ------------------------------------------------------------

# Only an AREA indicator binds (decision T31(i)): a production or yield row
# is dropped and counted, never used as a share, because a share of a ratio
# is not a share and production-implied shares are a T14 diagnostic.
.alloc_prepare_shares <- function(admin_shares, legacy = FALSE) {
  proto <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    level_polity_code = character(),
    item_prod_code = integer(),
    value = numeric(),
    share_reported = numeric(),
    treatment = character()
  )
  if (is.null(admin_shares) || nrow(admin_shares) == 0L) {
    return(proto)
  }
  .check_columns(
    admin_shares,
    c("year", "polity_code", "level_polity_code", "item_prod_code"),
    "admin_shares"
  )
  rows <- .lv_as_clean_tibble(admin_shares)
  rows <- .alloc_drop_non_area(rows)
  rows <- rows |>
    dplyr::mutate(
      year = as.integer(year),
      polity_code = as.character(.data$polity_code),
      item_prod_code = as.integer(item_prod_code),
      value = if (rlang::has_name(rows, "value")) {
        as.numeric(value)
      } else {
        NA_real_
      },
      share_reported = if (rlang::has_name(rows, "share")) {
        as.numeric(share)
      } else {
        NA_real_
      },
      treatment = if (rlang::has_name(rows, "treatment")) {
        as.character(treatment)
      } else {
        "observed"
      }
    ) |>
    dplyr::select(dplyr::all_of(names(proto)))
  rows <- .alloc_drop_unresolved(rows, legacy = legacy)
  .alloc_check_share_key(rows)
  .alloc_check_negative_values(rows)
  rows
}

# THE TWO MEANINGS OF A MISSING `level_polity_code`, separated where they meet.
# In the allocation layer it says "this container is at level 0 and IS its own
# single unit"; in the admin-share contract it says "`resolve_admin_units()`
# could not resolve this unit to a polity, and the row is kept visible rather
# than dropped" (R/admin_shares.R). The target join matches `NA` to `NA`, so an
# unresolved province bound its country's own level-0 row: one row became the
# country's complete subnational evidence, `.alloc_warn_unmatched_shares()`
# stayed silent because the code DID match, and the group read as
# `admin_area_shares` with full coverage. At a value near the national total
# that publishes one province as the whole country; at a small one it aborts
# the run on a discrepancy no province reported.
#
# The fix is at the root and not at the join: after this, `NA` never reaches
# the allocation from the share side, so the value carries exactly one meaning
# for the rest of the file. The rows are dropped rather than refused, which is
# what the sibling case (a unit the layer does not carry) already does, and
# they are named, because dropping them lowers the group's coverage.
.alloc_drop_unresolved <- function(rows, legacy = FALSE) {
  unresolved <- dplyr::filter(rows, is.na(level_polity_code))
  if (nrow(unresolved) == 0L) {
    return(rows)
  }
  raw_codes <- unique(unresolved$polity_code)
  codes <- if (legacy) sort(as.integer(raw_codes)) else sort(raw_codes)
  cli::cli_warn(c(
    "{nrow(unresolved)} admin-share row{?s} carry no
     {.field level_polity_code} and so name no unit.",
    "x" = "{length(codes)} container{?s}: {.val {utils::head(codes, 5L)}}.",
    i = "A missing unit code means the layer's level-0 container, so such a
         row would bind the container's own row as though a province had
         reported it. Resolve the unit codes with {.fn resolve_admin_units}
         first; until then the group is treated as reporting fewer units."
  ))
  dplyr::filter(rows, !is.na(level_polity_code))
}

# FAIL CLOSED ON A NEGATIVE REPORTED AREA. A negative value makes a negative
# unit target; `.alloc_engine_areas()` then drops that row on its
# `target_ha > 0` filter, and the units that remain divide the whole national
# total between them -- so the container allocates MORE than its target (600
# ha against 500 on a two-unit fixture) while every surviving row looks
# ordinary and no conservation check can see the row that is not there.
# "Negative harvested area" has no reading, so it is refused where it enters
# rather than repaired somewhere downstream.
.alloc_check_negative_values <- function(rows) {
  bad_nf <- dplyr::filter(
    rows,
    (!is.na(.data$value) & !is.finite(.data$value)) |
      is.nan(.data$value) |
      (!is.na(.data$share_reported) & !is.finite(.data$share_reported)) |
      is.nan(.data$share_reported)
  )
  if (nrow(bad_nf) > 0L) {
    first_nf <- bad_nf[1L, , drop = FALSE]
    cli::cli_abort(
      c(
        "{nrow(bad_nf)} {.arg admin_shares} row{?s} report a non-finite area or
         share.",
        x = "First: unit {.val {first_nf$level_polity_code}}, item
             {.val {first_nf$item_prod_code}}, {.val {first_nf$year}} --
             value {.val {first_nf$value}}, share
             {.val {first_nf$share_reported}}."
      ),
      class = "whep_alloc_nonfinite_value"
    )
  }
  bad <- dplyr::filter(
    rows,
    dplyr::coalesce(value, 0) < 0 | dplyr::coalesce(share_reported, 0) < 0
  )
  if (nrow(bad) == 0L) {
    return(invisible(NULL))
  }
  worst <- bad[
    which.min(pmin(
      dplyr::coalesce(bad$value, 0),
      dplyr::coalesce(bad$share_reported, 0)
    )),
    ,
    drop = FALSE
  ]
  cli::cli_abort(
    c(
      "{nrow(bad)} {.arg admin_shares} row{?s} report a negative area or
       share.",
      x = "Worst: unit {.val {worst$level_polity_code}}, item
           {.val {worst$item_prod_code}}, {.val {worst$year}} --
           value {.val {worst$value}}, share
           {.val {worst$share_reported}}.",
      i = "A negative target is dropped by the engine's positivity filter,
           and the remaining units then split the whole national total, so
           the container over-allocates with nothing left to show it."
    ),
    class = "whep_alloc_negative_value"
  )
}

# The same failure reached from the other side: a negative NATIONAL total, or
# any arithmetic that produces one, makes a negative unit target that the
# engine's positivity filter drops just as silently.
.alloc_check_negative_targets <- function(rows) {
  bad <- dplyr::filter(rows, target_ha < 0)
  if (nrow(bad) == 0L) {
    return(invisible(NULL))
  }
  worst <- bad[which.min(bad$target_ha), , drop = FALSE]
  cli::cli_abort(
    c(
      "{nrow(bad)} unit-item target{?s} are negative.",
      x = "Worst: unit {.val {worst$level_polity_code}}, item
           {.val {worst$item_prod_code}}, {.val {worst$year}} --
           {.val {worst$target_ha}} ha from a national
           {.val {worst$harvested_area_ha}} ha.",
      i = "The engine drops a non-positive target, so the units that remain
           would divide the whole national total between them."
    ),
    class = "whep_alloc_negative_target"
  )
}

# And the input that reaches it, refused where the caller can still see it as
# an input. `.alloc_check_negative_targets()` runs on DERIVED targets, after
# the split, so through [allocate_level_crops()] the irrigation gate spoke
# first and named the wrong quantity. The two are not redundant: this one
# says the national total is impossible, that one says the split produced an
# impossible unit target from a national total that was not.
.alloc_check_finite_national <- function(national, legacy = FALSE) {
  bad <- dplyr::filter(
    national,
    !is.finite(.data$harvested_area_ha) | !is.finite(.data$irrigated_area_ha)
  )
  if (nrow(bad) == 0L) {
    return(invisible(NULL))
  }
  first_b <- bad[1L, , drop = FALSE]
  key_label <- if (legacy) "area_code" else "polity_code"
  shown <- if (legacy) as.integer(first_b$polity_code) else first_b$polity_code
  cli::cli_abort(
    c(
      "{nrow(bad)} {.arg country_areas} national total{?s} are missing or
       non-finite.",
      x = "First: {key_label} {.val {shown}}, item
           {.val {first_b$item_prod_code}}, {.val {first_b$year}} --
           harvested {.val {first_b$harvested_area_ha}} ha, irrigated
           {.val {first_b$irrigated_area_ha}} ha."
    ),
    class = "whep_alloc_nonfinite_national"
  )
}

.alloc_check_negative_irrig <- function(national, legacy = FALSE) {
  bad <- dplyr::filter(national, .data$irrigated_area_ha < 0)
  if (nrow(bad) == 0L) {
    return(invisible(NULL))
  }
  worst <- bad[which.min(bad$irrigated_area_ha), , drop = FALSE]
  key_label <- if (legacy) "area_code" else "polity_code"
  shown <- if (legacy) as.integer(worst$polity_code) else worst$polity_code
  cli::cli_abort(
    c(
      "{nrow(bad)} {.arg country_areas} national irrigated total{?s} are
       negative.",
      x = "Worst: {key_label} {.val {shown}}, item
           {.val {worst$item_prod_code}}, {.val {worst$year}} --
           {.val {worst$irrigated_area_ha}} ha irrigated."
    ),
    class = "whep_alloc_negative_national"
  )
}

.alloc_check_negative_national <- function(national, legacy = FALSE) {
  bad <- dplyr::filter(national, harvested_area_ha < 0)
  if (nrow(bad) > 0L) {
    worst <- bad[which.min(bad$harvested_area_ha), , drop = FALSE]
    key_label <- if (legacy) "area_code" else "polity_code"
    shown <- if (legacy) as.integer(worst$polity_code) else worst$polity_code
    cli::cli_abort(
      c(
        "{nrow(bad)} {.arg country_areas} national total{?s} are negative.",
        x = "Worst: {key_label} {.val {shown}}, item
             {.val {worst$item_prod_code}}, {.val {worst$year}} --
             {.val {worst$harvested_area_ha}} ha harvested.",
        i = "There is no share of a negative area to allocate: every unit
             target it produces is negative, and the engine's positivity
             filter drops them all."
      ),
      class = "whep_alloc_negative_national"
    )
  }
  .alloc_check_negative_irrig(national, legacy = legacy)
}

.alloc_drop_non_area <- function(rows) {
  if (!rlang::has_name(rows, "indicator_used")) {
    return(rows)
  }
  area_indicators <- c(
    "area_harvested",
    "area_planted_or_sown",
    "area_main",
    "area_cultivated"
  )
  keep <- rows$indicator_used %in% area_indicators
  if (all(keep)) {
    return(rows)
  }
  dropped <- sort(unique(rows$indicator_used[!keep]))
  cli::cli_warn(c(
    "{sum(!keep)} admin-share row{?s} do not carry an area indicator and
     cannot bind an allocation.",
    "x" = "Dropped indicator{?s}: {.val {dropped}}.",
    i = "Decision T31(i): the anchor is the first observed AREA year;
         production stays a reconciliation diagnostic."
  ))
  rows[keep, , drop = FALSE]
}

.alloc_check_share_key <- function(rows) {
  key <- c("year", "polity_code", "level_polity_code", "item_prod_code")
  dup <- if (nrow(rows) <= 1L || !vctrs::vec_duplicate_any(rows[key])) {
    0L
  } else {
    nrow(rows) - vctrs::vec_unique_count(rows[key])
  }
  if (dup > 0L) {
    cli::cli_abort(
      c(
        "{.arg admin_shares} has {dup} row{?s} repeating a
         (year, container, unit, item) key.",
        i = "Resolve the sources first with {.fn resolve_admin_shares}: two
             rows for one unit-year would each claim the same share."
      ),
      class = "whep_alloc_duplicate_shares"
    )
  }
  invisible(NULL)
}

# An admin row whose unit the layer cannot reach would vanish in the join
# that builds the targets, taking its evidence with it: the group would
# then look like one with fewer reporters, `admin_sum` would fall, and a
# residual would be raised to cover a unit that did report. Reported, never
# silently dropped.
.alloc_warn_unmatched_shares <- function(shares, placeable) {
  key <- c("year", "polity_code", "level_polity_code", "item_prod_code")
  orphan <- dplyr::anti_join(shares, placeable, by = key)
  if (nrow(orphan) == 0L) {
    return(invisible(NULL))
  }
  units <- sort(unique(orphan$level_polity_code))
  cli::cli_warn(c(
    "{nrow(orphan)} admin-share row{?s} name a unit the allocation layer
     does not carry for that container, item and year.",
    "x" = "{length(units)} unit{?s}: {.val {utils::head(units, 5L)}}.",
    i = "Their values do not enter {.field admin_sum}, so the group is
         treated as reporting fewer units. Regenerate the layer at the
         granted depth, or resolve the unit codes."
  ))
}

# The national totals no unit can receive: the layer holds no cell for that
# container, or the container's cells carry neither the crop's pattern nor
# any cropland to spread it over. `build_gridded_landuse()` warns about the
# same mass one step later; saying it here names the target that was never
# built rather than the allocation that came out empty.
.alloc_warn_unweighted <- function(national, weights, legacy = FALSE) {
  key <- c("year", "polity_code", "item_prod_code")
  orphan <- national |>
    dplyr::filter(harvested_area_ha > 0) |>
    dplyr::anti_join(weights, by = key)
  if (nrow(orphan) == 0L) {
    return(invisible(NULL))
  }
  key_label <- if (legacy) "area_code" else "polity_code"
  raw_codes <- unique(orphan$polity_code)
  codes <- if (legacy) sort(as.integer(raw_codes)) else sort(raw_codes)
  cli::cli_warn(c(
    "{nrow(orphan)} (container, item, year) national total{?s} have no unit
     to receive them; {round(sum(orphan$harvested_area_ha))} ha unplaced.",
    "x" = "{length(codes)} {key_label}{?s}: {.val {utils::head(codes, 5L)}}."
  ))
}

# The hectares that became NO unit's target. `.alloc_warn_unweighted()` cannot
# see them: it anti-joins on (year, container, item), and a group whose units
# all carry a weights row OF ZEROS matches that key and passes. The engine
# cannot see them either, because `.alloc_engine_areas()` filters
# `target_ha > 0` and the group never reaches it -- so
# `build_gridded_landuse()`'s own "no allocatable grid cell" warning, which
# fires on exactly this mass one step later on the national path, never fires
# here. `coverage$dropped_ha` recorded it and nothing in the package read it.
#
# The threshold is relative as well as absolute so that float noise in
# `1 - sum(share)` cannot raise a warning about a hectare that was placed.
.alloc_warn_dropped <- function(coverage, tol = 1e-6, legacy = FALSE) {
  dropped <- dplyr::filter(
    coverage,
    .data$national_total_ha > 0,
    .data$dropped_ha > pmax(tol, 1e-9 * .data$national_total_ha)
  )
  if (nrow(dropped) == 0L) {
    return(invisible(NULL))
  }
  key_label <- if (legacy) "area_code" else "polity_code"
  raw_codes <- unique(dropped$polity_code)
  codes <- if (legacy) sort(as.integer(raw_codes)) else sort(raw_codes)
  cli::cli_warn(c(
    "{nrow(dropped)} (container, item, year) group{?s} turned part of a
     national total into no unit target; {round(sum(dropped$dropped_ha))} ha
     dropped.",
    "x" = "{length(codes)} {key_label}{?s}: {.val {utils::head(codes, 5L)}}.",
    i = "The hectares are in {.field coverage$dropped_ha}, and
         {.field coverage$weight_basis} says whether the units had any
         pattern or cropland to receive them."
  ))
}

# --- The split ---------------------------------------------------------------

# ONE PREDICATE FOR "THIS UNIT REPORTED". `reports` is what `coverage`
# counts and what `is_reporter` means, because they were two different
# predicates and the difference was silent: a unit declaring a SHARE and no
# value counted towards `coverage` while `is_reporter` (on `reports_value`)
# treated it as a non-reporter, so its declared shape was replaced by the
# frozen pattern weights. Decision 8 says a declared share binds, so it is a
# report on both counts; `reports_value` survives only where the question is
# specifically whether an ABSOLUTE area was stated, which is what selects the
# denominator and the residual candidates.
.alloc_group_state <- function(rows) {
  n <- nrow(rows)
  if (n == 0L) {
    return(dplyr::mutate(
      rows,
      reports_value = logical(),
      reports = logical(),
      n_units = integer(),
      n_units_reporting = integer(),
      n_units_valued = integer(),
      admin_sum = numeric(),
      share_sum = numeric(),
      basis = character(),
      denominator = numeric(),
      is_reporter = logical()
    ))
  }
  val <- rows$value
  sh_rep <- rows$share_reported
  reports_value <- !is.na(val)
  reports <- !is.na(sh_rep) | reports_value
  gid <- vctrs::vec_group_id(rows[.alloc_group_cols()])
  n_g <- attr(gid, "n")
  f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")

  n_units <- tabulate(gid, nbins = n_g)[gid]
  n_units_reporting <- tabulate(gid[reports], nbins = n_g)[gid]
  n_units_valued <- tabulate(gid[reports_value], nbins = n_g)[gid]
  admin_sum <- .slp_lv_sum_by_f(
    data.table::fifelse(reports_value, val, 0),
    f
  )[gid]
  share_sum <- .slp_lv_sum_by_f(
    data.table::fifelse(reports & !reports_value, sh_rep, 0),
    f
  )[gid]

  basis <- data.table::fifelse(
    n_units_reporting == 0L,
    "pattern",
    data.table::fifelse(
      n_units_valued == 0L,
      "share_normalised",
      data.table::fifelse(n_units_valued == n_units, "admin_sum", "residual")
    )
  )
  denominator <- data.table::fifelse(
    basis == "admin_sum",
    admin_sum,
    data.table::fifelse(
      basis == "residual",
      pmax(admin_sum, rows$harvested_area_ha),
      NA_real_
    )
  )
  is_reporter <- data.table::fifelse(basis == "pattern", FALSE, reports)

  out_cols <- as.list(rows)
  out_cols$reports_value <- reports_value
  out_cols$reports <- reports
  out_cols$n_units <- n_units
  out_cols$n_units_reporting <- n_units_reporting
  out_cols$n_units_valued <- n_units_valued
  out_cols$admin_sum <- admin_sum
  out_cols$share_sum <- share_sum
  out_cols$basis <- basis
  out_cols$denominator <- denominator
  out_cols$is_reporter <- is_reporter
  tibble::new_tibble(out_cols, nrow = n)
}

# The weight of a unit inside the set the residual (or the whole total, under
# `"pattern"`) is split over: the units that stated no ABSOLUTE area. Where
# every one of them declares a share, those shares set the split, because a
# declared share is a statement about exactly this shape and decision 8 says
# it binds; where only some do, the declared shares cannot define a split of
# the whole set and the pattern weights do it instead -- a declared share and
# a pattern weight are not the same quantity and adding them would compare
# hectares of potential with a fraction. `weight_rainfed + weight_irrigated`
# is the engine's own pre-capacity potential; where the whole candidate set
# has none the split falls to the units' cropland, which is the same uniform
# branch the engine takes inside a unit (decision T31(b)), and where there is
# no cropland either the group is unplaceable and its share is zero.
.alloc_area_shares <- function(rows) {
  n <- nrow(rows)
  if (n == 0L) {
    return(dplyr::mutate(
      rows,
      weight_area = numeric(),
      land_area = numeric(),
      candidate = logical(),
      candidate_weight = numeric(),
      candidate_land = numeric(),
      candidate_declared = numeric(),
      n_candidates = integer(),
      n_declared = integer(),
      weight_basis = character(),
      candidate_share = numeric(),
      residual_share = numeric(),
      share = numeric(),
      method_crop_alloc = character(),
      target_ha = numeric()
    ))
  }
  weight_area <- rows$weight_rainfed + rows$weight_irrigated
  land_area <- rows$cropland_rainfed_ha + rows$cropland_irrigated_ha
  candidate <- !rows$reports_value
  sh_rep <- rows$share_reported
  cand_decl_ok <- candidate & !is.na(sh_rep)

  gid <- vctrs::vec_group_id(rows[.alloc_group_cols()])
  n_g <- attr(gid, "n")
  f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
  candidate_weight <- .slp_lv_sum_by_f(
    data.table::fifelse(candidate, weight_area, 0),
    f
  )[gid]
  candidate_land <- .slp_lv_sum_by_f(
    data.table::fifelse(candidate, land_area, 0),
    f
  )[gid]
  candidate_declared <- .slp_lv_sum_by_f(
    data.table::fifelse(cand_decl_ok, sh_rep, 0),
    f
  )[gid]
  n_candidates <- tabulate(gid[candidate], nbins = n_g)[gid]
  n_declared <- tabulate(gid[cand_decl_ok], nbins = n_g)[gid]

  weight_basis <- data.table::fifelse(
    n_candidates == 0L,
    NA_character_,
    data.table::fifelse(
      n_declared == n_candidates & candidate_declared > 0,
      "declared",
      data.table::fifelse(
        candidate_weight > 0,
        "pattern",
        data.table::fifelse(candidate_land > 0, "cropland", "none")
      )
    )
  )
  candidate_share <- numeric(n)
  c_decl <- candidate & !is.na(weight_basis) & weight_basis == "declared"
  c_pat <- candidate & !is.na(weight_basis) & weight_basis == "pattern"
  c_crp <- candidate & !is.na(weight_basis) & weight_basis == "cropland"
  if (any(c_decl)) {
    candidate_share[c_decl] <- .alloc_safe_ratio(
      sh_rep[c_decl],
      candidate_declared[c_decl]
    )
  }
  if (any(c_pat)) {
    candidate_share[c_pat] <- weight_area[c_pat] / candidate_weight[c_pat]
  }
  if (any(c_crp)) {
    candidate_share[c_crp] <- land_area[c_crp] / candidate_land[c_crp]
  }

  res_ok <- rows$basis == "residual" &
    !is.na(rows$denominator) &
    rows$denominator > 0
  residual_share <- dplyr::if_else(
    res_ok,
    1 - .alloc_safe_ratio(rows$admin_sum, rows$denominator),
    0
  )
  share <- .alloc_unit_share(
    rows$basis,
    rows$is_reporter,
    rows$reports_value,
    rows$value,
    sh_rep,
    rows$denominator,
    rows$share_sum,
    residual_share,
    candidate_share
  )
  method_crop_alloc <- .alloc_method(
    rows$basis,
    rows$is_reporter,
    rows$reports_value,
    weight_basis,
    rows$treatment
  )
  target_ha <- share * rows$harvested_area_ha

  out_cols <- as.list(rows)
  out_cols$weight_area <- weight_area
  out_cols$land_area <- land_area
  out_cols$candidate <- candidate
  out_cols$candidate_weight <- candidate_weight
  out_cols$candidate_land <- candidate_land
  out_cols$candidate_declared <- candidate_declared
  out_cols$n_candidates <- n_candidates
  out_cols$n_declared <- n_declared
  out_cols$weight_basis <- weight_basis
  out_cols$candidate_share <- candidate_share
  out_cols$residual_share <- residual_share
  out_cols$share <- share
  out_cols$method_crop_alloc <- method_crop_alloc
  out_cols$target_ha <- target_ha
  tibble::new_tibble(out_cols, nrow = n)
}

# `dplyr::case_when()` evaluates every branch, so a zero denominator is
# guarded rather than relied on to be unreachable: `0 / 0` in an unselected
# branch still produces the NaN that would silently become a target.
#
# The `!reports_value` branch is the one a mixed group needs: a unit that
# declared a share and no absolute area is a reporter, so it never falls to
# the frozen pattern, and it takes its declared slice of the residual the
# valued units left. Its `candidate_share` is that declared share, from
# `.alloc_area_shares()`.
.alloc_unit_share <- function(
  basis,
  is_reporter,
  reports_value,
  value,
  share_reported,
  denominator,
  share_sum,
  residual_share,
  candidate_share
) {
  dplyr::case_when(
    basis == "pattern" ~ candidate_share,
    !is_reporter & basis == "residual" ~ residual_share * candidate_share,
    !is_reporter ~ 0,
    basis == "share_normalised" ~
      .alloc_safe_ratio(share_reported, share_sum),
    !reports_value ~ residual_share * candidate_share,
    .default = .alloc_safe_ratio(value, denominator)
  )
}

.alloc_safe_ratio <- function(num, den) {
  dplyr::if_else(!is.na(den) & den > 0, num / den, 0)
}

# `method_crop_alloc` names what actually placed the hectares, so a unit
# whose declared share the split never used must not be named for it.
.alloc_method <- function(
  basis,
  is_reporter,
  reports_value,
  weight_basis,
  treatment
) {
  observed <- is.na(treatment) | treatment == "observed"
  declared <- weight_basis %in% "declared"
  dplyr::case_when(
    # No weight and no cropland anywhere in the group: every share is 0 and
    # the pattern regime never ran, so naming the row for it would credit
    # the LUH2 pattern with hectares nothing placed. `weight_basis` is the
    # only column that separates this from a real pattern split, and it is
    # group-grain, so a consumer of `targets` alone could not.
    basis == "pattern" & weight_basis %in% "none" ~ "unallocated",
    basis == "pattern" ~ "pattern_implied",
    !is_reporter & basis == "residual" ~ "admin_residual",
    # A unit the group's own shares do not cover, where there is no residual
    # to give it either: it receives nothing, and saying "pattern_implied"
    # would claim a regime it never ran.
    !is_reporter ~ "unallocated",
    # A reporter that declared a share and no ABSOLUTE area takes a slice of
    # the residual, and its declared share sets that slice only where every
    # residual candidate declares one. Where only some do, the frozen
    # pattern weights split it instead: the row was then allocated exactly
    # as a silent unit's was, so it carries the same name. Either
    # "admin_area_shares" or "admin_backcast_luh2" here would credit a
    # declared share for hectares the pattern placed.
    basis == "residual" & !reports_value & !declared ~ "admin_residual",
    basis == "share_normalised" ~ "admin_backcast_luh2",
    !observed ~ "admin_backcast_luh2",
    .default = "admin_area_shares"
  )
}

# A container the layer holds at level 0 is its own single unit, and its
# "pattern-implied" share is 1: the regime it is actually running is the
# unchanged national one, so it is named as such.
.alloc_mark_level0 <- function(rows) {
  dplyr::mutate(
    rows,
    method_crop_alloc = dplyr::if_else(
      is.na(level_polity_code) & method_crop_alloc == "pattern_implied",
      "pattern_national",
      method_crop_alloc
    )
  )
}

.alloc_irrigation_split <- function(rows) {
  n <- nrow(rows)
  if (n == 0L) {
    return(
      dplyr::mutate(
        rows,
        ir_weight_sum = numeric(),
        ir_land_sum = numeric(),
        irrigation_basis = character(),
        irrigated_raw_ha = numeric(),
        irrigated_target_ha = numeric(),
        irrigation_clipped_ha = numeric(),
        rainfed_target_ha = numeric()
      ) |>
        .alloc_mark_level0() |>
        .alloc_warn_clipped()
    )
  }
  gid <- vctrs::vec_group_id(rows[.alloc_group_cols()])
  n_g <- attr(gid, "n")
  f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
  ir_weight_sum <- .slp_lv_sum_by_f(rows$weight_irrigated, f)[gid]
  ir_land_sum <- .slp_lv_sum_by_f(rows$cropland_irrigated_ha, f)[gid]

  irrigation_basis <- data.table::fifelse(
    ir_weight_sum > 0,
    "pattern",
    data.table::fifelse(ir_land_sum > 0, "cropland", "none")
  )
  irrigated_raw_ha <- numeric(n)
  is_pat <- irrigation_basis == "pattern"
  is_crp <- irrigation_basis == "cropland"
  if (any(is_pat)) {
    irrigated_raw_ha[is_pat] <- rows$irrigated_area_ha[is_pat] *
      rows$weight_irrigated[is_pat] /
      ir_weight_sum[is_pat]
  }
  if (any(is_crp)) {
    irrigated_raw_ha[is_crp] <- rows$irrigated_area_ha[is_crp] *
      rows$cropland_irrigated_ha[is_crp] /
      ir_land_sum[is_crp]
  }
  irrigated_target_ha <- pmin(irrigated_raw_ha, rows$target_ha)
  irrigation_clipped_ha <- irrigated_raw_ha - irrigated_target_ha
  rainfed_target_ha <- rows$target_ha - irrigated_target_ha

  out_cols <- as.list(rows)
  out_cols$ir_weight_sum <- ir_weight_sum
  out_cols$ir_land_sum <- ir_land_sum
  out_cols$irrigation_basis <- irrigation_basis
  out_cols$irrigated_raw_ha <- irrigated_raw_ha
  out_cols$irrigated_target_ha <- irrigated_target_ha
  out_cols$irrigation_clipped_ha <- irrigation_clipped_ha
  out_cols$rainfed_target_ha <- rainfed_target_ha
  tibble::new_tibble(out_cols, nrow = n) |>
    .alloc_mark_level0() |>
    .alloc_warn_clipped()
}

.alloc_warn_clipped <- function(rows) {
  clipped <- dplyr::filter(rows, irrigation_clipped_ha > 1e-9)
  if (nrow(clipped) == 0L) {
    return(rows)
  }
  cli::cli_warn(c(
    "{nrow(clipped)} unit-item target{?s} carry more irrigated than
     harvested area; {round(sum(clipped$irrigation_clipped_ha))} ha clipped.",
    "x" = "{dplyr::n_distinct(clipped$polity_code)} container{?s} affected.",
    i = "The clipped hectares are reported in
         {.field irrigation_clipped_ha} and are NOT moved to units with
         room: which unit should receive them is not decided."
  ))
  rows
}

# Decision T31(d): refuse only where coverage is COMPLETE, and only when
# both the relative and the absolute tolerance are breached. Under partial
# coverage the difference is the residual pseudo-unit's own target and is
# not a discrepancy at all.
.alloc_refuse_discrepancy <- function(
  rows,
  relative,
  absolute,
  legacy = FALSE
) {
  groups <- rows |>
    dplyr::filter(basis == "admin_sum") |>
    dplyr::distinct(
      dplyr::pick(dplyr::all_of(.alloc_group_cols())),
      harvested_area_ha,
      admin_sum
    ) |>
    dplyr::mutate(
      discrepancy_ha = harvested_area_ha - admin_sum,
      discrepancy_frac = dplyr::if_else(
        harvested_area_ha > 0,
        discrepancy_ha / harvested_area_ha,
        NA_real_
      )
    ) |>
    dplyr::filter(
      abs(discrepancy_frac) > relative,
      abs(discrepancy_ha) > absolute
    )
  if (nrow(groups) == 0L) {
    return(invisible(NULL))
  }
  worst <- groups[which.max(abs(groups$discrepancy_ha)), , drop = FALSE]
  key_label <- if (legacy) "area_code" else "polity_code"
  shown <- if (legacy) as.integer(worst$polity_code) else worst$polity_code
  cli::cli_abort(
    c(
      "{nrow(groups)} (container, item, year) group{?s} report a complete
       set of units whose areas do not add up to the national total.",
      x = "Worst: {key_label} {.val {shown}}, item
           {.val {worst$item_prod_code}}, {.val {worst$year}} --
           {round(worst$admin_sum)} ha reported against
           {round(worst$harvested_area_ha)} national
           ({round(100 * worst$discrepancy_frac, 1)}%).",
      i = "Refused because BOTH tolerances are breached
           ({.val {relative}} relative and {.val {absolute}} ha absolute,
           decision T31(d)). Under partial coverage the same difference
           would be the residual pseudo-unit's target."
    ),
    class = "whep_alloc_admin_discrepancy"
  )
}

.alloc_targets_out <- function(rows) {
  rows |>
    dplyr::select(
      "year",
      "polity_code",
      "level_polity_code",
      "item_prod_code",
      "share",
      "target_ha",
      "irrigated_target_ha",
      "rainfed_target_ha",
      "irrigation_clipped_ha",
      "method_crop_alloc",
      national_total_ha = "harvested_area_ha",
      dplyr::any_of("n_cells")
    ) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$item_prod_code,
      .data$level_polity_code
    )
}

.alloc_coverage <- function(rows) {
  if (nrow(rows) == 0L) {
    return(tibble::tibble(
      year = rows$year[0L],
      polity_code = rows$polity_code[0L],
      item_prod_code = rows$item_prod_code[0L],
      n_units = integer(),
      n_units_reporting = integer(),
      coverage = numeric(),
      basis = character(),
      weight_basis = character(),
      irrigation_basis = character(),
      national_total_ha = numeric(),
      admin_sum = numeric(),
      residual_target_ha = numeric(),
      allocated_share = numeric(),
      dropped_ha = numeric(),
      irrigation_unplaceable_ha = numeric(),
      discrepancy_ha = numeric(),
      discrepancy_frac = numeric()
    ))
  }
  gid <- vctrs::vec_group_id(rows[.alloc_group_cols()])
  n_g <- attr(gid, "n")
  f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
  first_pos <- which(!duplicated(gid))

  yr_g <- rows$year[first_pos]
  pol_g <- rows$polity_code[first_pos]
  item_g <- rows$item_prod_code[first_pos]
  nu <- rows$n_units[first_pos]
  nur <- rows$n_units_reporting[first_pos]
  nat_tot <- rows$harvested_area_ha[first_pos]
  adm_sum <- rows$admin_sum[first_pos]
  res_sh <- rows$residual_share[first_pos]
  ir_basis <- rows$irrigation_basis[first_pos]
  ir_area <- rows$irrigated_area_ha[first_pos]
  alloc_sh <- .slp_lv_sum_by_f(rows$share, f)
  clip_sum <- .slp_lv_sum_by_f(rows$irrigation_clipped_ha, f)

  discrepancy_ha <- nat_tot - adm_sum
  discrepancy_frac <- data.table::fifelse(
    nat_tot > 0,
    discrepancy_ha / nat_tot,
    NA_real_
  )
  ord <- order(yr_g, pol_g, item_g)
  tibble::new_tibble(
    list(
      year = yr_g[ord],
      polity_code = pol_g[ord],
      item_prod_code = item_g[ord],
      n_units = nu[ord],
      n_units_reporting = nur[ord],
      coverage = (nur / nu)[ord],
      basis = rows$basis[first_pos][ord],
      weight_basis = rows$weight_basis[first_pos][ord],
      irrigation_basis = ir_basis[ord],
      national_total_ha = nat_tot[ord],
      admin_sum = adm_sum[ord],
      residual_target_ha = (res_sh * nat_tot)[ord],
      allocated_share = alloc_sh[ord],
      dropped_ha = ((1 - alloc_sh) * nat_tot)[ord],
      irrigation_unplaceable_ha = (clip_sum + ir_area * (ir_basis == "none"))[
        ord
      ],
      discrepancy_ha = discrepancy_ha[ord],
      discrepancy_frac = discrepancy_frac[ord]
    ),
    nrow = length(ord)
  )
}

# The engine, or the documented empty result when nothing is left to place.
#
# `.gridded_landuse_parts()` maps over the years its `country_areas` carries,
# so a table with no positive target yields no year, no part, and a
# zero-COLUMN bind whose polity step then aborts on a missing key column.
# That abort is `build_gridded_landuse()`'s and is left exactly where it is;
# reaching it from here would make the outcome `build_level_crop_targets()`
# documents -- under complete coverage every reported value zero, every share
# 0, the hectares counted in `coverage$dropped_ha` -- unreachable through the
# driver. So the call returns the empty allocation together with the coverage
# and target rows that say why it is empty.
.alloc_run_engine <- function(
  areas,
  patterns,
  cropland,
  layer,
  engine,
  legacy = FALSE
) {
  if (nrow(areas) == 0L) {
    cli::cli_inform(
      "No unit-item target is positive, so the allocation is empty; the
       hectares are counted in {.field coverage$dropped_ha}."
    )
    return(list(
      allocation = .alloc_empty_allocation(engine$area_key, legacy = legacy),
      breach = tibble::tibble()
    ))
  }
  if (isTRUE(legacy)) {
    return(.gridded_landuse_parts(
      .level_decode_legacy(areas),
      patterns,
      cropland,
      layer,
      engine
    ))
  }
  slots <- .alloc_polity_slots(areas, layer)
  parts <- withCallingHandlers(
    .gridded_landuse_parts(
      .alloc_encode_slots(areas, slots),
      patterns,
      cropland,
      .alloc_encode_slots(layer, slots),
      engine
    ),
    warning = function(w) {
      if (
        grepl(
          "cannot join to any polity-keyed national table",
          conditionMessage(w),
          fixed = TRUE
        )
      ) {
        invokeRestart("muffleWarning")
      }
    }
  )
  list(
    allocation = .alloc_decode_slots(parts$allocation, slots),
    breach = .alloc_decode_slots(parts$breach, slots)
  )
}

# The engine's own output columns at zero rows. Built through the same two
# tail steps `.gridded_landuse_parts()` ends with on legacy runs, and pure
# `polity_code` columns on native runs.
.alloc_empty_allocation <- function(area_key, legacy = FALSE) {
  if (!isTRUE(legacy)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      lon = numeric(),
      lat = numeric(),
      item_prod_code = integer(),
      rainfed_ha = numeric(),
      irrigated_ha = numeric()
    ))
  }
  tibble::tibble(
    year = integer(),
    area_code = integer(),
    level_polity_code = character(),
    lon = numeric(),
    lat = numeric(),
    item_prod_code = integer(),
    rainfed_ha = numeric(),
    irrigated_ha = numeric()
  ) |>
    .spatialize_apply_area_key(
      area_key,
      c("rainfed_ha", "irrigated_ha")
    ) |>
    .add_reporting_polity_columns() |>
    tibble::as_tibble()
}

.alloc_engine_areas <- function(targets) {
  targets |>
    dplyr::filter(target_ha > 0 | irrigated_target_ha > 0) |>
    dplyr::select(
      "year",
      "polity_code",
      "level_polity_code",
      "item_prod_code",
      harvested_area_ha = "target_ha",
      irrigated_area_ha = "irrigated_target_ha"
    )
}

# --- Diagnostics -------------------------------------------------------------

# The engine measures the breach per compartment-cell and item; the unit is
# the sum over its cells. Both multi-cropping bases survive the sum, and
# `in_force` says which one the redistribution actually ran against.
.alloc_unit_breach <- function(breach) {
  keys <- c(
    "year",
    "polity_code",
    "level_polity_code",
    "item_prod_code",
    "mc_basis",
    "in_force"
  )
  if (nrow(breach) == 0L) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      item_prod_code = integer(),
      mc_basis = character(),
      in_force = logical(),
      rf_over_ha = numeric(),
      ir_over_ha = numeric(),
      over_ha = numeric(),
      n_cells = integer()
    ))
  }
  breach |>
    dplyr::summarise(
      rf_over_ha = sum(rf_over),
      ir_over_ha = sum(ir_over),
      over_ha = sum(rf_over) + sum(ir_over),
      n_cells = dplyr::n_distinct(paste(lon, lat)),
      .by = dplyr::all_of(keys)
    ) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$level_polity_code,
      .data$item_prod_code
    )
}

# Per unit and item: how much of its target sits in cells it shares with a
# sibling unit of the same container, and with another country. A unit-level
# score re-aggregated through the same crosswalk cannot see misallocation
# INSIDE a shared cell, so this is what says how much of the unit is exposed
# to that blindness. `cell_limited` marks a unit with fewer than 4 cells,
# where the gridded pattern has almost no freedom left.
.alloc_straddle <- function(allocation, layer) {
  time_cols <- c(
    "year",
    "start_year",
    "end_year",
    "valid_from",
    "valid_to",
    "from_year",
    "to_year"
  )
  if (any(time_cols %in% names(layer))) {
    return(.alloc_straddle_by_year(allocation, layer))
  }
  cells <- layer |>
    dplyr::distinct(lon, lat, polity_code, level_polity_code) |>
    # A SIBLING IS A UNIT OF THE SAME CONTAINER, so the count that decides it
    # has to carry the container key. Keyed on the cell alone, a unit sharing
    # a cell with another COUNTRY scored as sibling straddle with no sibling
    # anywhere in the layer, and the two columns -- whose whole purpose is to
    # separate those two exposures -- returned the same number.
    dplyr::mutate(
      n_units_here = dplyr::n_distinct(level_polity_code),
      .by = c("lon", "lat", "polity_code")
    ) |>
    dplyr::mutate(
      n_areas_here = dplyr::n_distinct(polity_code),
      .by = c("lon", "lat")
    ) |>
    dplyr::mutate(
      shares_sibling = n_units_here > 1L,
      shares_foreign = n_areas_here > 1L
    )
  unit_cells <- dplyr::summarise(
    cells,
    n_cells = dplyr::n(),
    .by = c("polity_code", "level_polity_code")
  )
  joined_alloc <- allocation |>
    dplyr::mutate(cell_ha = rainfed_ha + irrigated_ha) |>
    dplyr::left_join(
      dplyr::select(
        cells,
        "lon",
        "lat",
        "polity_code",
        "level_polity_code",
        "shares_sibling",
        "shares_foreign"
      ),
      by = c("lon", "lat", "polity_code", "level_polity_code")
    )
  if (nrow(joined_alloc) == 0L) {
    summarised <- tibble::tibble(
      year = joined_alloc$year[0L],
      polity_code = joined_alloc$polity_code[0L],
      level_polity_code = joined_alloc$level_polity_code[0L],
      item_prod_code = joined_alloc$item_prod_code[0L],
      allocated_ha = numeric(),
      straddle_sibling = numeric(),
      straddle_foreign = numeric()
    )
  } else {
    ch <- joined_alloc$cell_ha
    ss <- joined_alloc$shares_sibling
    sf <- joined_alloc$shares_foreign
    s_keys <- c("year", "polity_code", "level_polity_code", "item_prod_code")
    gid <- vctrs::vec_group_id(joined_alloc[s_keys])
    n_g <- attr(gid, "n")
    f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
    first_pos <- which(!duplicated(gid))
    tot <- .slp_lv_sum_by_f(ch, f)
    sib_ha <- .slp_lv_sum_by_f(data.table::fifelse(!is.na(ss) & ss, ch, 0), f)
    for_ha <- .slp_lv_sum_by_f(data.table::fifelse(!is.na(sf) & sf, ch, 0), f)
    pos <- !is.na(tot) & tot > 0
    summarised <- tibble::new_tibble(
      list(
        year = joined_alloc$year[first_pos],
        polity_code = joined_alloc$polity_code[first_pos],
        level_polity_code = joined_alloc$level_polity_code[first_pos],
        item_prod_code = joined_alloc$item_prod_code[first_pos],
        allocated_ha = tot,
        straddle_sibling = data.table::fifelse(pos, sib_ha / tot, NA_real_),
        straddle_foreign = data.table::fifelse(pos, for_ha / tot, NA_real_)
      ),
      nrow = n_g
    )
  }
  summarised |>
    dplyr::left_join(
      unit_cells,
      by = c("polity_code", "level_polity_code")
    ) |>
    dplyr::mutate(cell_limited = n_cells < 4L) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$level_polity_code,
      .data$item_prod_code
    )
}

.alloc_straddle_by_year <- function(allocation, layer) {
  if (nrow(allocation) == 0L) {
    return(tibble::tibble(
      year = allocation$year[0L],
      polity_code = allocation$polity_code[0L],
      level_polity_code = allocation$level_polity_code[0L],
      item_prod_code = allocation$item_prod_code[0L],
      allocated_ha = numeric(),
      straddle_sibling = numeric(),
      straddle_foreign = numeric(),
      n_cells = integer(),
      cell_limited = logical()
    ))
  }
  yrs <- sort(unique(as.integer(allocation$year)))
  cells_all <- purrr::map(yrs, function(yr) {
    .filter_country_grid_year(layer, yr) |>
      dplyr::mutate(year = yr) |>
      dplyr::distinct(
        .data$year,
        .data$lon,
        .data$lat,
        .data$polity_code,
        .data$level_polity_code
      )
  }) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      n_units_here = dplyr::n_distinct(.data$level_polity_code),
      .by = c("year", "lon", "lat", "polity_code")
    ) |>
    dplyr::mutate(
      n_areas_here = dplyr::n_distinct(.data$polity_code),
      .by = c("year", "lon", "lat")
    ) |>
    dplyr::mutate(
      shares_sibling = .data$n_units_here > 1L,
      shares_foreign = .data$n_areas_here > 1L
    )
  unit_cells <- dplyr::summarise(
    cells_all,
    n_cells = dplyr::n(),
    .by = c("year", "polity_code", "level_polity_code")
  )
  joined_alloc <- allocation |>
    dplyr::mutate(
      year = as.integer(.data$year),
      cell_ha = .data$rainfed_ha + .data$irrigated_ha
    ) |>
    dplyr::left_join(
      dplyr::select(
        cells_all,
        "year",
        "lon",
        "lat",
        "polity_code",
        "level_polity_code",
        "shares_sibling",
        "shares_foreign"
      ),
      by = c("year", "lon", "lat", "polity_code", "level_polity_code")
    )
  ch <- joined_alloc$cell_ha
  ss <- joined_alloc$shares_sibling
  sf <- joined_alloc$shares_foreign
  s_keys <- c("year", "polity_code", "level_polity_code", "item_prod_code")
  gid <- vctrs::vec_group_id(joined_alloc[s_keys])
  n_g <- attr(gid, "n")
  f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
  first_pos <- which(!duplicated(gid))
  tot <- .slp_lv_sum_by_f(ch, f)
  sib_ha <- .slp_lv_sum_by_f(data.table::fifelse(!is.na(ss) & ss, ch, 0), f)
  for_ha <- .slp_lv_sum_by_f(data.table::fifelse(!is.na(sf) & sf, ch, 0), f)
  pos <- !is.na(tot) & tot > 0
  summarised <- tibble::new_tibble(
    list(
      year = joined_alloc$year[first_pos],
      polity_code = joined_alloc$polity_code[first_pos],
      level_polity_code = joined_alloc$level_polity_code[first_pos],
      item_prod_code = joined_alloc$item_prod_code[first_pos],
      allocated_ha = tot,
      straddle_sibling = dplyr::if_else(pos, sib_ha / tot, NA_real_),
      straddle_foreign = dplyr::if_else(pos, for_ha / tot, NA_real_)
    ),
    nrow = n_g
  )
  summarised |>
    dplyr::left_join(
      unit_cells,
      by = c("year", "polity_code", "level_polity_code")
    ) |>
    dplyr::mutate(cell_limited = .data$n_cells < 4L) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$level_polity_code,
      .data$item_prod_code
    )
}

# Conservation at both grains, because they fail differently: a unit target
# that cannot be placed leaves the unit short while the container still
# reconciles if a sibling absorbed it, and a container short by the same
# hectares tells you the mass left the country altogether.
#
# THE CONTAINER IS MEASURED AGAINST THE NATIONAL TOTAL, never against the sum
# of the unit targets. Summing the unit targets makes the check circular: a
# hectare the unit split never turned into a target is missing from both sides
# at once, so 90% of a national crop area could leave the country with the
# table reporting a difference of exactly 0 and nothing warning. The mass is
# the same one `coverage$dropped_ha` records, and the two now agree.
.alloc_conservation <- function(
  allocation,
  targets,
  tolerance,
  legacy = FALSE
) {
  unit_key <- c("year", "polity_code", "level_polity_code", "item_prod_code")
  cont_key <- c("year", "polity_code", "item_prod_code")
  if (nrow(allocation) > 0L) {
    gid <- vctrs::vec_group_id(allocation[unit_key])
    n_g <- attr(gid, "n")
    f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
    first_pos <- which(!duplicated(gid))
    alloc_u <- tibble::new_tibble(
      list(
        year = allocation$year[first_pos],
        polity_code = allocation$polity_code[first_pos],
        level_polity_code = allocation$level_polity_code[first_pos],
        item_prod_code = allocation$item_prod_code[first_pos],
        allocated_ha = .slp_lv_sum_by_f(
          allocation$rainfed_ha + allocation$irrigated_ha,
          f
        )
      ),
      nrow = n_g
    )
  } else {
    alloc_u <- tibble::tibble(
      year = allocation$year[0L],
      polity_code = allocation$polity_code[0L],
      level_polity_code = allocation$level_polity_code[0L],
      item_prod_code = allocation$item_prod_code[0L],
      allocated_ha = numeric()
    )
  }
  by_unit <- alloc_u |>
    dplyr::full_join(
      dplyr::select(targets, dplyr::all_of(c(unit_key, "target_ha"))),
      by = unit_key
    ) |>
    dplyr::mutate(grain = "unit")
  if (nrow(by_unit) > 0L) {
    gid_c <- vctrs::vec_group_id(by_unit[cont_key])
    n_gc <- attr(gid_c, "n")
    fc <- structure(
      gid_c,
      levels = as.character(seq_len(n_gc)),
      class = "factor"
    )
    first_c <- which(!duplicated(gid_c))
    alloc_c <- tibble::new_tibble(
      list(
        year = by_unit$year[first_c],
        polity_code = by_unit$polity_code[first_c],
        item_prod_code = by_unit$item_prod_code[first_c],
        allocated_ha = .slp_lv_sum_by_f(by_unit$allocated_ha, fc, na_rm = TRUE)
      ),
      nrow = n_gc
    )
  } else {
    alloc_c <- tibble::tibble(
      year = by_unit$year[0L],
      polity_code = by_unit$polity_code[0L],
      item_prod_code = by_unit$item_prod_code[0L],
      allocated_ha = numeric()
    )
  }
  by_container <- alloc_c |>
    dplyr::full_join(
      .alloc_national_totals(targets, legacy = legacy),
      by = cont_key
    ) |>
    dplyr::mutate(grain = "container", level_polity_code = NA_character_)
  out <- dplyr::bind_rows(by_container, by_unit) |>
    dplyr::mutate(
      allocated_ha = dplyr::coalesce(allocated_ha, 0),
      target_ha = dplyr::coalesce(target_ha, 0),
      difference_ha = dplyr::coalesce(allocated_ha, 0) -
        dplyr::coalesce(target_ha, 0)
    ) |>
    dplyr::mutate(
      difference_frac = dplyr::if_else(
        target_ha > 0,
        difference_ha / target_ha,
        NA_real_
      )
    ) |>
    dplyr::arrange(
      .data$grain,
      .data$year,
      .data$polity_code,
      .data$item_prod_code
    )
  .alloc_warn_conservation(out, tolerance, legacy = legacy)
  out
}

# The container's target, taken from the national total the split started
# from. `national_total_ha` is constant inside a (year, container, item) on the
# public path -- it comes from a many-to-one join with `country_areas` -- and
# that is CHECKED here rather than trusted: the whole point of the container
# grain is that its target is not the circular sum of the unit targets, so the
# one input it does rest on may not be whichever value happens to sort first.
.alloc_national_totals <- function(targets, legacy = FALSE) {
  if (!rlang::has_name(targets, "national_total_ha")) {
    cli::cli_abort(c(
      "{.arg targets} carries no {.field national_total_ha}.",
      i = "The container's conservation target is the national total, not
           the sum of the unit targets; without it a hectare that became no
           unit's target would be missing from both sides at once."
    ))
  }
  if (nrow(targets) == 0L) {
    return(tibble::tibble(
      year = targets$year[0L],
      polity_code = targets$polity_code[0L],
      item_prod_code = targets$item_prod_code[0L],
      target_ha = numeric()
    ))
  }
  grp_cols <- c("year", "polity_code", "item_prod_code")
  dt <- data.table::data.table(
    year = targets$year,
    polity_code = targets$polity_code,
    item_prod_code = targets$item_prod_code,
    national_total_ha = targets$national_total_ha
  )
  u_dt <- unique(dt)
  if (anyDuplicated(u_dt[, grp_cols, with = FALSE]) == 0L) {
    data.table::setnames(u_dt, "national_total_ha", "target_ha")
    data.table::setDF(u_dt)
    return(tibble::as_tibble(u_dt))
  }
  totals <- targets |>
    dplyr::summarise(
      target_ha = dplyr::first(national_total_ha),
      n_totals = dplyr::n_distinct(national_total_ha),
      .by = c("year", "polity_code", "item_prod_code")
    )
  .alloc_check_one_total(totals, legacy = legacy)
  dplyr::select(totals, -"n_totals")
}

.alloc_check_one_total <- function(totals, legacy = FALSE) {
  bad <- dplyr::filter(totals, .data$n_totals > 1L)
  if (nrow(bad) == 0L) {
    return(invisible(NULL))
  }
  worst <- bad[1L, , drop = FALSE]
  key_label <- if (legacy) "area_code" else "polity_code"
  shown <- if (legacy) as.integer(worst$polity_code) else worst$polity_code
  cli::cli_abort(
    c(
      "{nrow(bad)} (year, container, item) group{?s} carry more than one
       {.field national_total_ha}.",
      x = "First: {key_label} {.val {shown}}, item
           {.val {worst$item_prod_code}}, {.val {worst$year}} --
           {worst$n_totals} distinct totals.",
      i = "The container's conservation target IS that total. Picking one of
           several would set the target the whole check is measured against
           from whichever row sorted first."
    ),
    class = "whep_alloc_national_total_varies"
  )
}

# The container rows are the headline; the unit rows are warned about ONLY
# where their container reconciles, because that is the failure they exist to
# see -- a sibling absorbing another unit's target leaves every national total
# right -- and repeating a container's own shortfall once per unit would bury
# it.
.alloc_warn_conservation <- function(conservation, tolerance, legacy = FALSE) {
  containers <- .alloc_conservation_bad(conservation, "container", tolerance)
  .alloc_warn_conservation_at(
    containers,
    "container",
    tolerance,
    legacy = legacy
  )
  units <- .alloc_conservation_bad(conservation, "unit", tolerance) |>
    dplyr::anti_join(
      containers,
      by = c("year", "polity_code", "item_prod_code")
    )
  .alloc_warn_conservation_at(units, "unit", tolerance, legacy = legacy)
}

# `difference_frac` is `NA` where the target is 0, and a relative tolerance has
# nothing to test there -- but hectares allocated against no target at all is
# the loudest breach of the two, not a case to fall through. Coalescing the
# `NA` to 0 excused it; the absolute half above (`difference_ha`) is what
# decides it instead.
.alloc_conservation_bad <- function(conservation, want, tolerance) {
  conservation |>
    dplyr::filter(
      grain == want,
      abs(difference_ha) > 1e-6,
      is.na(difference_frac) | abs(difference_frac) > tolerance
    )
}

.alloc_warn_conservation_at <- function(
  bad,
  grain_name,
  tolerance,
  legacy = FALSE
) {
  if (nrow(bad) == 0L) {
    return(invisible(NULL))
  }
  worst <- bad[which.max(abs(bad$difference_ha)), , drop = FALSE]
  if (grain_name == "unit") {
    return(.alloc_warn_unit_conservation(bad, worst, tolerance))
  }
  key_label <- if (legacy) "area_code" else "polity_code"
  shown <- if (legacy) as.integer(worst$polity_code) else worst$polity_code
  # The difference is SIGNED and both signs are reachable, so the wording
  # states the magnitude and lets the number carry the direction. Saying
  # "allocate less than their target" described one direction as if it were
  # the only one, and an over-allocation -- the shape a dropped negative
  # target produces -- would have been reported in words that denied it.
  cli::cli_warn(c(
    "{nrow(bad)} (container, item, year) group{?s} allocate a total
     differing from their target by more than {.val {tolerance}} relative,
     or hold hectares against no target at all.",
    "x" = "Worst: {key_label} {.val {shown}}, item
           {.val {worst$item_prod_code}}, {.val {worst$year}} --
           {round(worst$allocated_ha)} ha allocated against
           {round(worst$target_ha)} ha targeted
           ({round(worst$difference_ha)} ha).",
    i = "Negative is a target the engine could not place, which it names
         itself; positive is more allocated than was asked for, which no
         path should reach."
  ))
}

# A unit off its target inside a container that is exactly on its own: the
# hectares did not leave the country, they went to the wrong unit of it. No
# conservation check at the container grain can see that, which is why the
# unit rows are computed at all -- they were computed and then never read.
.alloc_warn_unit_conservation <- function(bad, worst, tolerance) {
  cli::cli_warn(c(
    "{nrow(bad)} (unit, item, year) row{?s} miss their target by more than
     {.val {tolerance}} relative -- or hold hectares against no target at all
     -- inside a container that reconciles.",
    "x" = "Worst: unit {.val {worst$level_polity_code}}, item
           {.val {worst$item_prod_code}}, {.val {worst$year}} --
           {round(worst$allocated_ha)} ha allocated against
           {round(worst$target_ha)} ha targeted
           ({round(worst$difference_ha)} ha).",
    i = "A sibling unit absorbed the difference, so every national total
         still reconciles and only the unit grain shows it."
  ))
}

# The longest run of consecutive years a series was carried rather than
# observed, per (container, item) and treatment. Decision T31(e) admits a
# LUH2 bridge of any length, so the length is what makes a 60-year bridge
# visible rather than merely legal.
.alloc_bridge_report <- function(admin_shares) {
  proto <- tibble::tibble(
    polity_code = character(),
    item_prod_code = integer(),
    treatment = character(),
    n_years = integer(),
    longest_run = integer()
  )
  if (
    is.null(admin_shares) ||
      nrow(admin_shares) == 0L ||
      !rlang::has_name(admin_shares, "treatment")
  ) {
    return(proto)
  }
  admin_shares |>
    tibble::as_tibble() |>
    dplyr::filter(!is.na(treatment), treatment != "observed") |>
    dplyr::distinct(polity_code, item_prod_code, treatment, year) |>
    dplyr::arrange(polity_code, item_prod_code, treatment, year) |>
    dplyr::mutate(
      run_id = cumsum(c(TRUE, diff(year) != 1L)),
      .by = c("polity_code", "item_prod_code", "treatment")
    ) |>
    dplyr::summarise(
      run_length = dplyr::n(),
      .by = c("polity_code", "item_prod_code", "treatment", "run_id")
    ) |>
    dplyr::summarise(
      # `max(c(0L, x))`, not `max(x)`: `dplyr::summarise()` evaluates the
      # expression once on a zero-row slice to type the column, and a bare
      # `max()` there warns and returns `-Inf`.
      n_years = sum(run_length),
      longest_run = max(c(0L, run_length)),
      .by = c("polity_code", "item_prod_code", "treatment")
    ) |>
    dplyr::arrange(polity_code, item_prod_code, treatment)
}

# The national-side lineage step, applied where the grid is read year-aware.
#
# whep#1004: `country_areas` is on a CONSTANT-TERRITORY basis and reports the
# Russian Federation, Kazakhstan, Ukraine and Belarus in 1961, while a
# year-aware support is on a HISTORICAL-POLITY basis and offers only the USSR
# that year. The row then matches no cell and `.warn_grid_missing_reporters()`
# drops its whole national total.
#
# `resolve_polity_lineage()` (whep#1114) walks the `predecessor` edges from the
# row's reporting polity to the polity the support actually carries that year.
# It is exported for exactly this consumer -- nothing else in the package reads
# a support year-aware -- and returns `lineage_polity_code`, which this rekeys
# into the `area_code` space the grid is joined on.
#
# Applies ONLY where the grid carries validity intervals, so the snapshot
# default is passed through untouched and its output is unchanged.
.level0_lineage_rekey <- function(country_areas, support) {
  if (
    !.support_is_year_aware(support) ||
      !rlang::has_name(country_areas, "area_code")
  ) {
    return(country_areas)
  }
  resolved <- resolve_polity_lineage(country_areas, support)
  # Look the code up only where there IS one. `.polity_reporting_area_code()`
  # does not propagate a missing value -- handed NA it returns a real area code
  # (351), so mapping the whole column would silently rekey every unresolved
  # row onto one arbitrary country.
  mapped <- rep(NA_integer_, nrow(resolved))
  known <- !is.na(resolved$lineage_polity_code)
  if (any(known)) {
    mapped[known] <- as.integer(
      .polity_reporting_area_code(resolved$lineage_polity_code[known])
    )
  }
  # A polity the vocabulary cannot key takes the code the recorded mapping
  # gives it that year -- the code `.level0_key_recorded()` puts on its cells.
  # Azerbaijan resolves to the Azerbaijan SSR in 1961-1990, which is filed
  # inside the USSR (228); before this it kept 52, which no cell carries, and
  # 1.31 Mha of its 1961 harvested area was dropped (whep#1318).
  year <- as.integer(resolved$year)
  mapped <- dplyr::coalesce(
    mapped,
    .cpy_recorded_code(resolved$lineage_polity_code, year, year + 1L)
  )
  # An unresolved row keeps its own code rather than taking NA: keying on NA
  # would drop it silently, which is the failure this step exists to remove.
  # It stays visible through `.warn_grid_missing_reporters()`, as before.
  resolved$area_code <- dplyr::coalesce(
    as.integer(mapped),
    as.integer(resolved$area_code)
  )
  resolved
}

# Reconcile a national table's polity vintage with a year-aware grid's.
#
# Two distinct mismatches, and they run in opposite directions:
#
#   * The national table names a SUCCESSOR the support does not yet carry --
#     `country_areas` reports the Russian Federation in 1961 where the support
#     holds only the USSR. `.level0_lineage_rekey()` walks back to the polity
#     the support does carry.
#   * The national table names a PREDECESSOR in the year it dissolved, where
#     the support has already moved on. `F228-1945-1991` is [1945, 1991), so it
#     holds cells through 1990, while FAOSTAT reports the USSR for the whole of
#     calendar 1991 -- 1.572 billion head, 9.7% of that year's world livestock.
#     `.level0_terminal_year_cells()` hands that year's cells back to it.
#
# `support` is the UNFOLDED support, because the fold is what destroys the
# `polity_code` the edges are walked on. It is threaded from the caller rather
# than re-read here: a builder that reached for a pin of its own would be a
# network read inside the test suite, and would silently pick up a different
# vintage from the grid it was handed.
.level0_reconcile_vintage <- function(national, grid, support) {
  if (!.support_is_year_aware(support) || !.grid_has_intervals(grid)) {
    return(list(national = national, grid = grid))
  }
  national <- .level0_lineage_rekey(national, support)
  list(
    national = national,
    grid = .level0_terminal_year_cells(national, grid, support)
  )
}

# Does this grid carry validity intervals at all? A snapshot grid does not, and
# must be passed through untouched so the non-year-aware path is unchanged.
.grid_has_intervals <- function(grid) {
  !is.null(grid) && all(c("start_year", "end_year") %in% names(grid))
}

# Give a dissolving polity its cells back for the one year the national source
# still reports it under.
#
# The source and the polity table disagree by one year at a dissolution: WHEP's
# intervals are half-open, so a polity ending in 1991 holds cells through 1990,
# while FAOSTAT books the whole of 1991 to it. The grid that year already
# belongs to the successors, and the national row matches nothing.
#
# This relabels the successors' cells for that ONE year onto the predecessor's
# reporting code, rather than splitting the value across them. Splitting would
# invent an allocation the source never made; relabelling asserts only what the
# source asserts -- that the entity reported for that year is the predecessor.
# The successors keep every other year.
#
# Deliberately narrow: it fires only for a successor area the national table
# does NOT itself report that year, so it can never take cells from a country
# that has its own row, and a table reporting both is left alone.
.level0_terminal_year_cells <- function(national, grid, support) {
  key_col <- if (rlang::has_name(grid, "area_code")) {
    "area_code"
  } else {
    "polity_code"
  }
  cases <- .level0_terminal_year_cases(
    national,
    grid,
    support,
    key_col = key_col
  )
  if (!nrow(cases)) {
    return(grid)
  }
  for (i in seq_len(nrow(cases))) {
    grid <- .grid_reassign_year(
      grid,
      year = cases$year[[i]],
      from_areas = cases$from_areas[[i]],
      to_area = cases$to_area[[i]],
      key_col = key_col
    )
  }
  # One pluralisation per message: cli's make_quantity() errors on a second
  # quantity in the same string, and both `to_area` and `year` are vectors.
  n_cases <- nrow(cases)
  moved <- paste0(cases$to_area, "@", cases$year)
  cli::cli_inform(c(
    "i" = "{n_cases} dissolving reporting area{?s} kept their cells for the
           year the national table still reports them in.",
    "i" = "{.val {moved}}; the successors keep every other year."
  ))
  grid
}

# Does the support hold any polity interval covering these years? Vectorised,
# because it filters a column.
.level0_support_covers <- function(support, years) {
  vapply(
    as.integer(years),
    function(yr) any(support$start_year <= yr & support$end_year > yr),
    logical(1)
  )
}

# Which (territory, year) pairs are terminal-year cases: the row matches no
# cell this year, resolved to a polity LAST year, and that polity's support
# interval ends exactly here.
.level0_terminal_year_cases <- function(
  national,
  grid,
  support,
  key_col = "polity_code"
) {
  if (identical(key_col, "polity_code")) {
    return(.level0_terminal_polity_cases(national, grid, support))
  }
  empty <- tibble::tibble(
    year = integer(),
    to_area = integer(),
    from_areas = list()
  )
  pairs <- .level0_unmatched_pairs(national, grid, key_col = "area_code")
  # Probe the PREVIOUS year, and only where the support covers it.
  # `resolve_polity_lineage()` aborts on a year its support does not reach, so
  # probing `year - 1` unfiltered would abort the whole build at the support's
  # earliest year. Dropping those years costs nothing: a terminal-year case is
  # one where the polity WAS carried the year before, so an uncovered previous
  # year cannot be one.
  pairs <- dplyr::filter(
    pairs,
    .level0_support_covers(support, .data$year - 1L)
  )
  if (!nrow(pairs)) {
    return(empty)
  }
  prev <- suppressWarnings(resolve_polity_lineage(
    tibble::tibble(area_code = pairs$area_code, year = pairs$year - 1L),
    support
  ))
  ends <- .level0_support_end_years(support)
  keep <- !is.na(prev$lineage_polity_code) &
    ends[prev$lineage_polity_code] == pairs$year
  keep[is.na(keep)] <- FALSE
  if (!any(keep)) {
    return(empty)
  }
  rows <- purrr::map(which(keep), function(i) {
    from <- .level0_successor_areas(
      prev$lineage_polity_code[[i]],
      grid,
      national,
      pairs$year[[i]]
    )
    if (!length(from)) {
      return(NULL)
    }
    tibble::tibble(
      year = pairs$year[[i]],
      to_area = pairs$area_code[[i]],
      from_areas = list(from)
    )
  })
  rows <- purrr::compact(rows)
  if (!length(rows)) {
    return(empty)
  }
  dplyr::bind_rows(rows)
}

# Native `polity_code` terminal-year handback: matches dissolving polities
# whose support ends at `year` directly onto their unclaimed successor polities.
.level0_terminal_polity_cases <- function(national, grid, support) {
  empty <- tibble::tibble(
    year = integer(),
    to_area = character(),
    from_areas = list()
  )
  pairs <- .level0_unmatched_pairs(national, grid, key_col = "polity_code") |>
    dplyr::filter(.level0_support_covers(support, .data$year - 1L))
  if (!nrow(pairs)) {
    return(empty)
  }
  ends <- .level0_support_end_years(support)
  end_yr <- unname(ends[pairs$polity_code])
  keep <- !is.na(end_yr) & end_yr == pairs$year
  if (!any(keep)) {
    return(empty)
  }
  rows <- purrr::map(which(keep), function(i) {
    from <- .level0_successor_polities(
      pairs$polity_code[[i]],
      grid,
      national,
      pairs$year[[i]]
    )
    if (!length(from)) {
      return(NULL)
    }
    tibble::tibble(
      year = pairs$year[[i]],
      to_area = pairs$polity_code[[i]],
      from_areas = list(from)
    )
  })
  rows <- purrr::compact(rows)
  if (!length(rows)) {
    return(empty)
  }
  dplyr::bind_rows(rows)
}

# National (territory, year) pairs with no cell in the grid THAT YEAR.
#
# The year matters: `.warn_grid_missing_reporters()` compares the two code sets
# with no year filter, so on a year-aware grid it cannot see this at all -- area
# 228 exists at some year, so it never warns, while the per-year join still
# drops the row.
.level0_unmatched_pairs <- function(national, grid, key_col = "polity_code") {
  pairs <- national |>
    dplyr::distinct(dplyr::pick(dplyr::all_of(c(key_col, "year"))))
  pairs[[key_col]] <- .level_coerce_key(pairs[[key_col]], key_col)
  pairs$year <- as.integer(pairs$year)
  if (nrow(pairs) == 0L) {
    return(pairs[0L, , drop = FALSE])
  }
  purrr::map(sort(unique(pairs$year)), function(y) {
    have <- unique(.level_coerce_key(
      grid[[key_col]][grid$start_year <= y & grid$end_year > y],
      key_col
    ))
    dplyr::filter(pairs, .data$year == y, !.data[[key_col]] %in% have)
  }) |>
    dplyr::bind_rows()
}

# The last year each polity's support interval covers, as a named lookup. The
# convention is half-open, so `end_year` IS the first year not covered.
.level0_support_end_years <- function(support) {
  ends <- support |>
    dplyr::summarise(
      end_year = max(as.integer(.data$end_year)),
      .by = "polity_code"
    )
  out <- ends$end_year
  names(out) <- ends$polity_code
  out
}

# Match polities whose semicolon-delimited `predecessor` list contains `code`.
.level0_match_predecessor <- function(code) {
  pred <- as.character(whep::polities$predecessor)
  has <- !is.na(pred) & nzchar(trimws(pred))
  hit <- rep(FALSE, length(pred))
  if (any(has)) {
    hit[has] <- vapply(
      strsplit(pred[has], ";", fixed = TRUE),
      function(parts) code %in% trimws(parts),
      logical(1L)
    )
  }
  whep::polities$polity_code[hit]
}

# Successor polities held by `grid` in `year` that `national` does NOT claim.
.level0_successor_polities <- function(code, grid, national, year) {
  kids <- .level0_match_predecessor(code)
  if (!length(kids)) {
    return(character())
  }
  in_grid <- unique(as.character(
    grid$polity_code[grid$start_year <= year & grid$end_year > year]
  ))
  claimed <- unique(as.character(
    national$polity_code[as.integer(national$year) == year]
  ))
  setdiff(intersect(kids, in_grid), claimed)
}

# Reporting areas of a polity's successors that the grid holds this year and the
# national table does NOT report -- the cells it is safe to hand back.
.level0_successor_areas <- function(code, grid, national, year) {
  kids <- .level0_match_predecessor(code)
  if (!length(kids)) {
    return(integer())
  }
  areas <- suppressWarnings(as.integer(.polity_reporting_area_code(kids)))
  areas <- unique(areas[!is.na(areas)])
  in_grid <- unique(as.integer(
    grid$area_code[grid$start_year <= year & grid$end_year > year]
  ))
  claimed <- unique(as.integer(
    national$area_code[as.integer(national$year) == year]
  ))
  setdiff(intersect(areas, in_grid), claimed)
}

# Move one year of cells from one set of territories onto another.
#
# An epoch row spans many years, so it is cut into the slice before, the year
# itself, and the slice after, and only the middle slice is relabelled. Cutting
# rather than editing in place is what keeps every other year of those
# successors exactly as it was.
.grid_reassign_year <- function(
  grid,
  year,
  from_areas,
  to_area,
  key_col = "polity_code"
) {
  hit <- grid[[key_col]] %in%
    from_areas &
    grid$start_year <= year &
    grid$end_year > year
  if (!any(hit)) {
    return(grid)
  }
  rows <- grid[hit, , drop = FALSE]
  before <- rows[rows$start_year < year, , drop = FALSE]
  before$end_year <- year
  after <- rows[rows$end_year > year + 1L, , drop = FALSE]
  after$start_year <- year + 1L
  moved <- rows
  moved[[key_col]] <- .level_coerce_key(to_area, key_col)
  moved$start_year <- year
  moved$end_year <- year + 1L
  fold_keys <- intersect(
    c("lon", "lat", key_col, "level_polity_code", "start_year", "end_year"),
    names(moved)
  )
  is_dup <- vctrs::vec_duplicate_detect(moved[fold_keys])
  if (any(is_dup)) {
    sum_cols <- intersect(
      c(
        "cell_area_frac",
        "land_area_ha",
        "polity_area_ha",
        "inland_water_ha",
        "ice_area_ha"
      ),
      names(moved)
    )
    dup_idx <- which(is_dup)
    dup_sub <- moved[dup_idx, , drop = FALSE]
    gid <- vctrs::vec_group_id(dup_sub[fold_keys])
    n_g <- attr(gid, "n")
    f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
    first_dup <- which(!duplicated(gid))
    folded_dup <- dup_sub[first_dup, , drop = FALSE]
    for (sc in sum_cols) {
      folded_dup[[sc]] <- .slp_lv_sum_by_f(dup_sub[[sc]], f, na_rm = TRUE)
    }
    pos_s <- which(!is_dup)
    if (length(pos_s) == 0L) {
      moved <- folded_dup
    } else {
      pos_d <- dup_idx[first_dup]
      out_m <- dplyr::bind_rows(moved[pos_s, , drop = FALSE], folded_dup)
      moved <- out_m[order(c(pos_s, pos_d)), , drop = FALSE]
    }
  }
  dplyr::bind_rows(grid[!hit, , drop = FALSE], before, moved, after)
}

# A support the lineage step can read carries a polity AND the interval that
# polity is valid over -- exactly what `resolve_polity_lineage()` needs to walk
# the `predecessor` edges.
#
# Requiring `polity_code` is not belt and braces. A DEPTH grid carries
# `start_year`/`end_year` too, for its compartments, while having no polity
# column at all; keying on the interval alone therefore fired the rekey on
# every granted-depth run and aborted it. The snapshot support carries neither,
# so the default path stays a no-op either way.
.support_is_year_aware <- function(support) {
  !is.null(support) &&
    all(c("polity_code", "start_year", "end_year") %in% names(support))
}

# --- Performance helpers (.slp_lv_*) ----------------------------------------

.slp_lv_same_next <- function(df, cols) {
  n <- nrow(df)
  if (n <= 1L) {
    return(logical(0L))
  }
  same <- rep(TRUE, n - 1L)
  for (cn in cols) {
    v <- df[[cn]]
    a <- v[-n]
    b <- v[-1L]
    na_a <- is.na(a)
    na_b <- is.na(b)
    same <- same & ((na_a & na_b) | (!na_a & !na_b & a == b))
  }
  same
}

.slp_lv_run_lengths <- function(same_next, n) {
  if (n == 0L) {
    return(integer(0L))
  }
  if (n == 1L) {
    return(1L)
  }
  ends <- c(which(!same_next), n)
  diff(c(0L, ends))
}

# Exact per-group left-to-right 80-bit cumsum on already-sorted rows without
# cross-group floating-point drift.
.slp_lv_sorted_cumsum <- function(x, grp_lens) {
  n <- length(x)
  if (n <= 1L || max(grp_lens) <= 1L) {
    return(x)
  }
  n_g <- length(grp_lens)
  gid <- rep.int(seq_len(n_g), grp_lens)
  f <- structure(gid, levels = as.character(seq_len(n_g)), class = "factor")
  unlist(lapply(split.default(x, f), cumsum), use.names = FALSE)
}

.slp_lv_sum_by_f <- function(x, f, na_rm = FALSE) {
  sp <- split.default(x, f)
  if (isTRUE(na_rm)) {
    vapply(sp, sum, numeric(1L), na.rm = TRUE, USE.NAMES = FALSE)
  } else {
    vapply(sp, sum, numeric(1L), USE.NAMES = FALSE)
  }
}

.slp_lv_year_index <- function(df) {
  if (is.null(df) || nrow(df) == 0L) {
    return(list())
  }
  yr <- as.integer(df$year)
  u <- sort(unique(yr))
  g <- match(yr, u)
  f <- structure(g, levels = as.character(u), class = "factor")
  split.default(seq_len(nrow(df)), f)
}

.slp_lv_grids_by_year <- function(layer, years, legacy = FALSE) {
  time_cols <- c(
    "year",
    "start_year",
    "end_year",
    "valid_from",
    "valid_to",
    "from_year",
    "to_year"
  )
  yr_ints <- as.integer(years)
  yr_keys <- as.character(yr_ints)
  if (!any(time_cols %in% names(layer))) {
    g <- if (isTRUE(legacy)) .level_encode_legacy(layer) else layer
    return(stats::setNames(rep(list(g), length(yr_keys)), yr_keys))
  }
  has_year <- rlang::has_name(layer, "year")
  starts <- intersect(c("valid_from", "start_year", "from_year"), names(layer))
  ends <- intersect(c("valid_to", "end_year", "to_year"), names(layer))
  if (!has_year && length(starts) == 1L && length(ends) == 1L) {
    sv <- layer[[starts[[1L]]]]
    ev <- layer[[ends[[1L]]]]
    breaks <- sort(unique(c(sv[!is.na(sv)], ev[!is.na(ev)])))
    max_ev <- if (any(!is.na(ev))) max(ev, na.rm = TRUE) else NA_real_
    bucket <- paste0(
      findInterval(yr_ints, breaks),
      "_",
      !is.na(max_ev) & yr_ints == max_ev
    )
    cache <- list()
    out <- vector("list", length(yr_ints))
    names(out) <- yr_keys
    for (i in seq_along(yr_ints)) {
      bk <- bucket[[i]]
      if (is.null(cache[[bk]])) {
        g <- .filter_country_grid_year(layer, yr_ints[[i]])
        if (isTRUE(legacy) && nrow(g) > 0L) {
          g <- .level_encode_legacy(g)
        }
        cache[[bk]] <- g
      }
      out[[i]] <- cache[[bk]]
    }
    return(out)
  }
  out <- vector("list", length(yr_ints))
  names(out) <- yr_keys
  for (i in seq_along(yr_ints)) {
    g <- .filter_country_grid_year(layer, yr_ints[[i]])
    if (isTRUE(legacy) && nrow(g) > 0L) {
      g <- .level_encode_legacy(g)
    }
    out[[i]] <- g
  }
  out
}
