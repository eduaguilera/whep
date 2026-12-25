#' Aggregate a gridded land quantity onto administrative units
#'
#' @description
#' Sum a per-cell land quantity onto the compartments of a granted-depth
#' country grid, giving the per-unit extent `E_u(t)` the seam back-cast
#' modulates shares with:
#'
#' \deqn{E_u(t) = \sum_c E_c(t) \times f(c, u)}
#'
#' where `f(c, u)` is `cell_area_frac`, the unit's share of the physical
#' cell on the land basis. The gridded tables are the ones already in
#' memory for the spatialization engine, so no LUH2 archive is re-read
#' here: [read_luh2_landuse()] is never called, and the identity between
#' the extent that modulates a share and the extent that weights cells
#' within a unit holds by construction rather than by assertion. What the
#' construction cannot prove is which LUH2 vintage the caller's tables
#' came from; the prep-side provenance stamp on those tables carries that.
#'
#' @section Mirroring the engine's land quantity:
#' `R/spatialize.R:337-405` builds the crop weight from
#' `cropland_ha = i.cropland_ha * cell_area_frac`; a type-aware run
#' replaces that with `type_ha * cell_area_frac` joined on
#' `(lon, lat, luh2_type)`, zeroes cells with no row for the crop's type,
#' and restores total cropland for a whole `(polity_code, item_prod_code)`
#' group whose type potential `sum(harvest_fraction * cropland_ha)` is not
#' positive. `R/spatialize_livestock.R:358-405` builds the livestock
#' weight from `pasture_ha + rangeland_ha` (`pasture`), `rangeland_ha`
#' (`rangeland`), `cropland_ha` (`cropland`) or
#' `0.5 * (pasture_ha + rangeland_ha) + 0.5 * cropland_ha` (`mixed`), also
#' times `cell_area_frac`.
#'
#' This function mirrors the `cell_area_frac` multiplication and the
#' compartment sum. Which land column stands for a given item or species
#' group is the caller's choice, declared through `quantity`: a character
#' vector applies one weighted column set to every row, a lookup table
#' applies a different set per key. The engine's whole-group fallback to
#' total cropland turns on `harvest_fraction`, a within-unit weight rather
#' than a land extent, so the caller evaluates it and passes the resulting
#' per-item choice in the lookup; the choice comes back on `extent_basis`,
#' so the land quantity behind each row is recorded rather than inferred.
#'
#' @section Territory basis:
#' `country_grid` is used exactly as given, unfiltered by edge validity.
#' That is the t0-geometry convention of the plan's seam section: shares
#' and `E_u` are defined on the t0 unit set with t0 geometry held fixed,
#' so a unit whose containment edge starts after a back-cast year still
#' contributes its t0 cells at that year. Pass the layer already filtered
#' to the t0 reference year (`.filter_country_grid_year()`) when the t0
#' geometry differs from the delivered layer.
#'
#' @param gridded A tibble of per-cell land quantities keyed on `lon`,
#'   `lat`, `year`, plus any extra key columns named in `extent_by`, plus
#'   the numeric columns named by `quantity`.
#' @param country_grid A tibble of compartments: `lon`, `lat`,
#'   `polity_code` (or legacy `area_code`, resolved once at Boundary 1),
#'   `level_polity_code`, `level`, `cell_area_frac`. One row
#'   per `(lon, lat, polity_code, level_polity_code)`; an interval-grained
#'   layer must be filtered to one geometry first.
#' @param quantity Either a character vector of `gridded` columns summed
#'   with weight 1, or a lookup table with a `quantity` column of column
#'   names, an optional numeric `weight` column (default 1) and the
#'   `extent_by` key columns the lookup is keyed on. Several rows per key
#'   sum several columns.
#' @param extent_by Character vector of extra key columns of the output.
#'   Each must be a column of `gridded` (carried through the aggregation)
#'   or a key column of a `quantity` lookup (which selects columns per
#'   key), never both.
#' @param container_frac Optional tibble `lon`, `lat`, `polity_code`
#'   (or legacy `area_code`), `cell_area_frac` giving the container's own
#'   share of each cell on the same land basis. Required by `residual_code`,
#'   ignored without it.
#' @param residual_code Optional `level_polity_code` for a residual
#'   pseudo-unit, whose extent is
#'   `E_res(t) = E_container(t) - sum_u E_u(t)`. `NULL` (default) emits no
#'   residual row, which is the right shape unless the allocation runs
#'   under the residual policy.
#' @param tolerance Relative tolerance below which a negative residual
#'   extent counts as floating-point noise and is clamped to zero. A
#'   larger negative residual aborts: it means the unit fractions exceed
#'   the container's.
#'
#' @return A tibble: `polity_code` (or `area_code` when entered on legacy
#'   numeric keys), `level_polity_code`, `level`, the
#'   `extent_by` columns, `year`, `extent_ha` and `extent_basis` (the
#'   `weight * column` terms behind the row, `+`-joined in a stable
#'   order). One row per unit, key and year for which at least one
#'   compartment of that unit met a gridded cell.
#'
#' @export
#'
#' @examples
#' grid <- tibble::tibble(
#'   lon = c(10.25, 10.75, 10.75),
#'   lat = 40.25,
#'   polity_code = "ESP-1800-2025",
#'   level_polity_code = c("A1", "A1", "A2"),
#'   level = 1L,
#'   cell_area_frac = c(1, 0.3, 0.5)
#' )
#' cells <- tibble::tibble(
#'   lon = c(10.25, 10.75),
#'   lat = 40.25,
#'   year = 1900L,
#'   cropland_ha = c(1000, 1200)
#' )
#' # A1 = 1000 * 1 + 1200 * 0.3 = 1360; A2 = 1200 * 0.5 = 600.
#' aggregate_unit_extent(cells, grid, "cropland_ha")
aggregate_unit_extent <- function(
  gridded,
  country_grid,
  quantity,
  extent_by = NULL,
  container_frac = NULL,
  residual_code = NULL,
  tolerance = 1e-8
) {
  spec <- .aue_spec(quantity, extent_by, gridded)
  country_grid_in <- country_grid
  container_frac_in <- container_frac
  entered <- .aue_enter_polity(country_grid, container_frac, gridded)
  country_grid <- entered$country_grid
  container_frac <- entered$container_frac
  .aue_validate(gridded, country_grid, spec, container_frac, residual_code)
  cells <- .aue_cell_quantity(gridded, spec)
  units <- .aue_sum_to_units(cells, country_grid, spec)
  out <- if (is.null(residual_code)) {
    units
  } else {
    .aue_add_residual(
      units,
      cells,
      container_frac,
      spec,
      residual_code,
      tolerance
    )
  }
  out <- .backcast_exit_legacy(
    out,
    entered$legacy_map,
    .aue_out_key_order(spec)
  )
  whep_carry_access(
    out,
    gridded,
    country_grid_in,
    container_frac_in,
    if (is.data.frame(quantity)) quantity
  )
}

#' Flag implausible year-on-year jumps in a per-unit extent
#'
#' @description
#' Run [check_series_jumps()] on `extent_ha` per unit series, the check the
#' plan's seam section asks for before an extent modulates a share. WHEP
#' repairs LUH2's isolated single-year cropland collapses nationally
#' (`.fix_luh2_crop_collapse()`, `R/build_production.R:627-695`); the same
#' collapse reaches a unit series unrepaired, where it would propagate
#' into every earlier back-cast year through the growth chain.
#'
#' The scan covers whatever years `extent` carries.
#' [backcast_admin_shares()] calls it on the back-cast window alone --
#' `t0` and everything before it, the years the modulation actually reads
#' -- so a jump after the seam is not a reason to refuse a back-cast.
#'
#' @param extent A per-unit extent table as returned by
#'   [aggregate_unit_extent()]. Every column that is not `year`,
#'   `extent_ha` or `extent_basis` identifies the series.
#' @param ratio_bounds Length-2 numeric `c(low, high)` plausible band for
#'   the ratio of consecutive years, passed to [check_series_jumps()],
#'   whose own default it inherits.
#' @param min_value Minimum extent both members of a pair must exceed to
#'   be flagged, passed to [check_series_jumps()].
#' @param verbose Logical, passed to [check_series_jumps()]. Default
#'   `FALSE`, so a guard inside a back-cast stays quiet.
#'
#' @return The [check_series_jumps()] flags tibble: the series key
#'   columns, `year`, `prev_value`, `value`, `ratio` and `allowlisted`.
#'
#' @export
#'
#' @examples
#' extent <- tibble::tibble(
#'   polity_code = "ESP-1800-2025",
#'   level_polity_code = "A1",
#'   level = 1L,
#'   year = 1900:1903,
#'   extent_ha = c(1000, 1010, 5, 1020),
#'   extent_basis = "cropland_ha"
#' )
#' check_extent_jumps(extent)
check_extent_jumps <- function(
  extent,
  ratio_bounds = c(0.55, 1.6),
  min_value = 0,
  verbose = FALSE
) {
  .require_cols(extent, c("year", "extent_ha"), "extent")
  check_series_jumps(
    extent,
    value_col = extent_ha,
    time_col = year,
    .by = .backcast_extent_keys(extent),
    ratio_bounds = ratio_bounds,
    min_value = min_value,
    verbose = verbose
  )
}

#' Back-cast admin shares across the seam
#'
#' @description
#' Complete an admin-shares table to the full year range of its extent and
#' fill the pre-seam years by modulating each unit's seam-year share with
#' its own land extent, the plan's decision-7 back-cast:
#'
#' \deqn{\tilde{s}_u(t) = s_u(t_0) \frac{E_u(t)}{E_u(t_0)}, \qquad
#'       s_u(t) = \frac{\tilde{s}_u(t)}{\sum_v \tilde{s}_v(t)}}
#'
#' The first step is [fill_proxy_growth()] with the extent as proxy, the
#' same machinery `.fill_pre_faostat()` (`R/build_production.R:3008`) uses
#' to back-cast the national totals these shares split, so the two
#' compose. The second is a per-year renormalisation over the `t0` unit
#' set, the residual pseudo-unit included when the shares carry one.
#'
#' Nothing here is a fallback: a year the rules cannot resolve is refused
#' with a diagnostic and keeps `share = NA`, never a carried value.
#'
#' Two things the plan's seam section names are deliberately **not** here.
#' Pre-seam irrigation needs no separate treatment: the unit irrigated
#' target is built from the engine's own annual `ir_potential`
#' (`R/spatialize.R:420`), whose LUH2 `irrigated_ha` varies every year,
#' pre-seam years included, so it moves with the same extent that
#' modulates the area share. And the within-unit weight *regime* per
#' `(unit, item, year)` is the allocation's to record, not this
#' function's: `treatment` here says how a share was obtained, while the
#' regime says which weight then spread it inside the unit.
#'
#' @section Territory basis:
#' Shares and `E_u` are defined on the `t0` unit set with `t0` geometry
#' held fixed, the [read_luh2_landuse()] snapshot convention and the
#' analogue of `mapping_status == "backcast_anchor"`. Every row produced
#' that way carries `treatment = "backcast_t0_geometry"`, so a unit whose
#' containment edge starts after a back-cast year still gets a row at that
#' year, on its `t0` cells.
#'
#' Translating those rows onto the partition valid at `t` through the
#' containment-edge lineage -- an earlier unit that later split taking the
#' sum of its `t0`-descendants' modulated shares -- happens before the
#' rows enter the engine and is **not implemented here**. It is a
#' follow-up, because the relation it needs is succession (which unit
#' became which), while `polity_containment` carries containment
#' (`member_code`, `container_code`, `start_year`, `end_year`, `basis`)
#' only: nothing in the delivered data says a unit starting in one year
#' descends from one that ended the year before. Until it lands, a
#' container whose partition changed inside the back-cast window is
#' back-cast on its `t0` partition, which `treatment` states on every row.
#'
#' @section Zero cases:
#' Post-processing applied after the fill, which itself leaves such
#' positions `NA` (`.fg_fill_backward_vec()` keeps a fill only where the
#' result is finite and positive). The plan's four cases, with precedence
#' (a) over (b):
#'
#' - (a) `E_u(t0) == 0` with `s_u(t0) > 0`: hold `s_u(t0)` **outside** the
#'   renormalisation, siblings renormalised to `1 - s_u(t0)`. Holding it
#'   inside would anti-modulate the unit. Counter `zero_extent_t0_held`.
#' - (b) `E_u(t) == 0` at a back-cast year of a unit not held by (a):
#'   share `0` there, its mass going to the siblings through the
#'   renormalisation. Counter `zero_extent_year_zeroed`.
#' - (c) the renormalisable sum is zero while there is mass to distribute:
#'   the year is refused for that series and all its units left `NA`.
#'   Counter `zero_sum_year_refused`.
#' - (d) `E_u(t0) == 0` with no positive `s_u(t0)`: nothing to hold and no
#'   mass to move, so the unit contributes `0`. Counter
#'   `zero_extent_t0_no_share`.
#'
#' Case (b) counts every zero-extent back-cast year, including the ones
#' inside a year (c) then refuses: both statements are true of such a
#' year, and (c) is what decides the output.
#'
#' A zero year also breaks the growth chain: `fill_proxy_growth()`
#' telescopes a product of consecutive growth factors, so it cannot reach
#' the years beyond the break and leaves them `NA` even though the ratio
#' above is perfectly well defined there. Those positions are completed
#' from that ratio directly -- the same expression, not a second method --
#' and every one is counted (`direct_ratio_repair`). Where the chain is
#' intact the two agree to machine precision, which the tests assert.
#'
#' @section Interior gaps:
#' The fill window ends at `t0`, so no gap between two observed years is
#' ever filled: such rows are completed, left `NA` and counted
#' (`interior_gap_refused`, `trailing_gap_refused`). That is the
#' placeholder default until T31(e) decides the rule; it is recorded on
#' every row in `gap_rule` and in `settings`. `max_gap` and
#' `max_gap_linear` are passed straight to [fill_proxy_growth()] so that
#' decision needs no API change. Today `max_gap` bounds the back-cast run
#' itself -- a longer run is left unfilled and counted
#' (`max_gap_exceeded`), because `fill_proxy_growth()`'s gap test governs
#' the leading run as well as the interior ones -- while `max_gap_linear`
#' cannot bite, there being no interior run inside the window.
#'
#' @param shares An admin-shares table (see [admin_shares_schema()]).
#'   Minimum columns: `polity_code` (or legacy `area_code`), `level`,
#'   `item_prod_code`, `indicator_used`, `level_polity_code`, `year`,
#'   `share`, `treatment_year`. Every other contract column present is
#'   carried onto the produced rows from their anchor row.
#' @param extent A per-unit extent table from [aggregate_unit_extent()].
#'   Its year range is the range the shares are completed to.
#' @param seam Optional tibble overriding `t0` per series: `polity_code`
#'   (or legacy `area_code`), `item_prod_code`, `t0`, optionally `level`. An override is the
#'   temporal hold-out lever: every year below the given `t0` becomes a
#'   back-cast year even where an observation exists, and the superseded
#'   observations are counted (`seam_supersedes_observed`).
#' @param binding_indicator The indicator that binds, `"area_harvested"`
#'   by the plan's decision 8. `t0` is the series' first observed year
#'   carrying it; a series with none is refused (`no_binding_anchor`).
#' @param settings Named list of tuning knobs, each defaulting as below.
#'   An unknown key aborts, and what the call ran with comes back in the
#'   returned `settings` tibble:
#'
#'   - `max_gap` (`Inf`): passed to [fill_proxy_growth()], its own
#'     default.
#'   - `max_gap_linear` (`0`): passed to [fill_proxy_growth()]; a
#'     placeholder pending T31(e), see the interior-gaps section.
#'   - `zero_policy` (`"hold_outside"`): how case (a) is handled. Only
#'     `"hold_outside"` is signed off (decision 9); the key exists so a
#'     later decision can add a value without changing call sites.
#'   - `repair` (`FALSE`): on a flagged extent jump, `TRUE` applies the
#'     unit-keyed analogue of `.fix_luh2_crop_collapse()` and refuses only
#'     what stays flagged; `FALSE`, pending T31, refuses the affected
#'     series outright. Either way the choice is in `settings` and the
#'     outcome in `diagnostics`.
#'   - `ratio_bounds` (`c(0.55, 1.6)`): plausible band for
#'     [check_extent_jumps()].
#'   - `collapse_ratio` (`0.02`): fraction of the adjacent-year mean below
#'     which a year counts as an isolated collapse, as in
#'     `.fix_luh2_crop_collapse()` (`R/build_production.R:629-630`).
#'   - `min_neighbour_ha` (`100`): both neighbours must exceed this for a
#'     collapse to be repaired -- that function's
#'     `min_neighbor_mha = 0.001` Mha expressed in hectares.
#'   - `tolerance` (`1e-9`): absolute tolerance for the share and extent
#'     arithmetic.
#'
#' @return A list of four tibbles:
#'   - `shares`: the input rows plus the completed year set for the `t0`
#'     unit sets, with two added columns. `treatment` is `"observed"` for
#'     a row that arrived in `shares`, `"backcast_t0_geometry"` for a row
#'     this function produced, `"luh2_clamped"` where `t0` lies beyond the
#'     extent's last year so `E_u(t0)` is the clamped last slice, and `NA`
#'     for a completed row nothing filled, whose reason is in
#'     `diagnostics`. `gap_rule` records the interior-gap setting. A
#'     produced row carries its anchor's provenance columns, `value = NA`
#'     (no reported value exists) and `treatment_year = NA` (reserved for
#'     the interior-gap rule), so produced rows deliberately sit outside
#'     the closed [admin_shares_schema()]; the `"observed"` subset on the
#'     contract columns still conforms.
#'   - `diagnostics`: one row per event, with the series and unit keys,
#'     `year` where the event is year-specific, `diagnostic` from a closed
#'     vocabulary and free-text `detail`.
#'   - `counters`: every vocabulary member with its count, zeros included.
#'   - `settings`: the one-row record of what this call was run with.
#'
#' @export
#'
#' @examples
#' shares <- tibble::tibble(
#'   polity_code = "ESP-1800-2025",
#'   level = 1L,
#'   item_prod_code = 15L,
#'   indicator_used = "area_harvested",
#'   level_polity_code = c("A1", "A2"),
#'   year = 1902L,
#'   share = c(0.6, 0.4),
#'   treatment_year = "observed"
#' )
#' extent <- tibble::tibble(
#'   polity_code = "ESP-1800-2025",
#'   level_polity_code = rep(c("A1", "A2"), each = 3),
#'   level = 1L,
#'   year = rep(1900:1902, times = 2),
#'   extent_ha = c(800, 900, 1000, 600, 550, 500)
#' )
#' out <- backcast_admin_shares(shares, extent)
#' out$shares[, c("level_polity_code", "year", "share", "treatment")]
backcast_admin_shares <- function(
  shares,
  extent,
  seam = NULL,
  binding_indicator = "area_harvested",
  settings = list()
) {
  config <- .backcast_config(settings)
  repair <- config$repair
  tolerance <- config$tolerance
  shares_in <- shares
  extent_in <- extent
  seam_in <- seam
  entered <- .backcast_enter_polity(shares, extent, seam)
  shares <- entered$shares
  extent <- entered$extent
  seam <- entered$seam
  .backcast_validate(shares, extent, binding_indicator, repair)
  anchors <- .backcast_resolve_t0(shares, seam, binding_indicator)
  guard <- .backcast_guard_extent(
    extent,
    anchors$t0,
    repair,
    config$ratio_bounds,
    config$collapse_ratio,
    config$min_neighbour_ha
  )
  panel <- .backcast_build_panel(
    shares,
    guard$extent,
    guard$t0,
    extent,
    binding_indicator
  )
  filled <- .backcast_run_fill(
    panel$data,
    config$max_gap,
    config$max_gap_linear,
    tolerance
  )
  zeroed <- .backcast_zero_cases(filled$data, tolerance, panel$n_years)
  final <- .backcast_renormalise(zeroed$data, tolerance, panel$n_years)
  above_idx <- which(!final$data$.is_back & !panel$in_shares)
  diag <- dplyr::bind_rows(
    anchors$diag,
    guard$diag,
    panel$diag,
    filled$diag,
    zeroed$diag,
    final$diag,
    .backcast_gap_diag(final$data, above_idx, shares)
  )
  record <- .backcast_settings(config, binding_indicator)
  res <- .backcast_assemble(
    shares,
    final$data,
    panel$in_shares,
    panel$share_to_panel,
    diag,
    record
  )
  if (!is.null(entered$legacy_map)) {
    res$shares <- .backcast_exit_legacy(
      res$shares,
      entered$legacy_map,
      .backcast_row_key()
    )
    res$diagnostics <- .backcast_exit_legacy(
      res$diagnostics,
      entered$legacy_map
    )
  }
  res$shares <- whep_carry_access(res$shares, shares_in, extent_in, seam_in)
  res
}

# --- Private helpers: unit extent ---------------------------------------------

# The series key columns of an extent table: everything that is not the
# time column, the value, or the value's provenance label.
.backcast_extent_keys <- function(extent) {
  setdiff(names(extent), c("year", "extent_ha", "extent_basis"))
}

# Rows of `data` that repeat a key, as a count table. One helper so every
# duplicate guard here reports the same way.
.backcast_duplicate_keys <- function(data, keys) {
  if (nrow(data) <= 1L || !vctrs::vec_duplicate_any(data[keys])) {
    out <- as.list(data)[keys]
    out <- lapply(out, `[`, 0L)
    out$n <- integer(0L)
    return(tibble::new_tibble(out, nrow = 0L))
  }
  data |>
    dplyr::summarise(n = dplyr::n(), .by = dplyr::all_of(keys)) |>
    dplyr::filter(n > 1)
}

.backcast_distinct_keys <- function(data, keys) {
  data |>
    dplyr::select(dplyr::all_of(keys)) |>
    dplyr::distinct()
}

# Normalise `quantity` into a lookup of one row per (key, column), and
# split `extent_by` into keys carried from `gridded` and keys the lookup
# itself supplies.
.aue_spec <- function(quantity, extent_by, gridded) {
  extent_by <- extent_by %||% character(0)
  map <- .aue_quantity_map(quantity)
  lookup_keys <- setdiff(names(map), c("quantity", "weight"))
  bad <- setdiff(lookup_keys, extent_by)
  if (length(bad) > 0) {
    cli::cli_abort(
      "{.arg quantity} key column{?s} {.field {bad}} {?is/are} not in
       {.arg extent_by}."
    )
  }
  in_both <- intersect(lookup_keys, names(gridded))
  if (length(in_both) > 0) {
    cli::cli_abort(
      "{.field {in_both}} {?is/are} both a {.arg quantity} lookup key and a
       {.arg gridded} column; a key comes from one or the other."
    )
  }
  dup <- .backcast_duplicate_keys(map, c(lookup_keys, "quantity"))
  if (nrow(dup) > 0L) {
    dup_q <- unique(dup$quantity)
    cli::cli_abort(
      c(
        "{.arg quantity} repeats {.field {dup_q}} ({nrow(dup)} duplicate
         entr{?y/ies}).",
        "i" = "Combine weights into one row per {.code (key, quantity)} pair
               so {.field extent_ha} and {.field extent_basis} agree."
      )
    )
  }
  grid_keys <- setdiff(extent_by, lookup_keys)
  list(
    map = map,
    grid_keys = grid_keys,
    lookup_keys = lookup_keys,
    out_keys = c(grid_keys, lookup_keys)
  )
}

# `quantity` as a tibble of (quantity, weight) plus any lookup keys.
.aue_quantity_map <- function(quantity) {
  if (is.character(quantity)) {
    if (length(quantity) == 0 || anyNA(quantity)) {
      cli::cli_abort("{.arg quantity} must name at least one column.")
    }
    return(tibble::tibble(quantity = quantity, weight = 1))
  }
  if (!is.data.frame(quantity)) {
    cli::cli_abort(
      "{.arg quantity} must be a character vector or a lookup table."
    )
  }
  .require_cols(quantity, "quantity", "quantity")
  map <- tibble::as_tibble(quantity)
  if (!rlang::has_name(map, "weight")) {
    map$weight <- 1
  }
  if (!is.numeric(map$weight) || anyNA(map$weight)) {
    cli::cli_abort("{.arg quantity}'s {.field weight} must be numeric.")
  }
  map
}

.aue_validate <- function(
  gridded,
  country_grid,
  spec,
  container_frac,
  residual_code
) {
  qcols <- unique(spec$map$quantity)
  .require_cols(
    gridded,
    c("lon", "lat", "year", spec$grid_keys, qcols),
    "gridded"
  )
  .require_cols(
    country_grid,
    c(
      "lon",
      "lat",
      "polity_code",
      "level_polity_code",
      "level",
      "cell_area_frac"
    ),
    "country_grid"
  )
  .aue_check_grid_unique(country_grid)
  if (is.null(residual_code)) {
    return(invisible(NULL))
  }
  .aue_check_residual(country_grid, container_frac, residual_code)
}

.aue_check_residual <- function(country_grid, container_frac, residual_code) {
  if (is.null(container_frac)) {
    cli::cli_abort(
      "{.arg residual_code} needs {.arg container_frac}: the residual is
       {.code E_container - sum_u E_u}, so the container's own cell shares
       must be supplied."
    )
  }
  .require_cols(
    container_frac,
    c("lon", "lat", "polity_code", "cell_area_frac"),
    "container_frac"
  )
  if (residual_code %in% country_grid$level_polity_code) {
    cli::cli_abort(
      "{.arg residual_code} {.val {residual_code}} is already a unit of
       {.arg country_grid}."
    )
  }
}

.aue_check_grid_unique <- function(country_grid) {
  keys <- c("lon", "lat", "polity_code", "level_polity_code")
  dup <- .backcast_duplicate_keys(country_grid, keys)
  if (nrow(dup) > 0) {
    cli::cli_abort(
      c(
        "{.arg country_grid} has {nrow(dup)} compartment{?s} with more than
         one row.",
        "i" = "Filter an interval-grained layer to one geometry first
               ({.fn .filter_country_grid_year})."
      )
    )
  }
}

# Per-cell quantity: compute weighted linear combinations directly on
# `gridded` per lookup key without melting into a long table, then sum any
# duplicate `(lon, lat, year, out_keys)` rows via GForce.
.aue_cell_quantity <- function(gridded, spec) {
  qcols <- unique(spec$map$quantity)
  .aue_abort_on_na_cols(gridded, qcols)
  id <- c("lon", "lat", "year", spec$grid_keys)
  n <- nrow(gridded)
  lkp_keys <- spec$lookup_keys
  keys <- c("lon", "lat", "year", spec$out_keys)

  if (n == 0L || nrow(spec$map) == 0L) {
    empty_cols <- c(
      lapply(as.list(gridded)[id], `[`, 0L),
      lapply(as.list(spec$map)[lkp_keys], `[`, 0L),
      list(.cell_value = numeric(0L))
    )
    return(data.table::as.data.table(empty_cols))
  }

  id_cols <- as.list(gridded)[id]
  has_dup_id <- vctrs::vec_duplicate_any(tibble::new_tibble(id_cols, nrow = n))

  if (length(lkp_keys) == 0L) {
    w_by_q <- tapply(spec$map$weight, spec$map$quantity, sum)
    q_names <- names(w_by_q)
    val <- as.numeric(gridded[[q_names[[1L]]]]) * unname(w_by_q[[1L]])
    for (i in seq_along(q_names)[-1L]) {
      val <- val + as.numeric(gridded[[q_names[[i]]]]) * unname(w_by_q[[i]])
    }
    dt <- data.table::as.data.table(id_cols)
    data.table::set(dt, j = ".cell_value", value = val)
    if (has_dup_id) {
      dt <- dt[, list(.cell_value = sum(.cell_value)), by = keys]
    }
    return(dt)
  }

  q_vecs <- lapply(rlang::set_names(qcols), \(q) as.numeric(gridded[[q]]))
  map_dt <- data.table::as.data.table(spec$map)
  map_agg <- map_dt[,
    lapply(.SD, sum),
    by = c(lkp_keys, "quantity"),
    .SDcols = "weight"
  ]
  grp_id <- data.table::rleidv(map_agg, cols = lkp_keys)
  # Ensure identical lookup keys are contiguous even if input map wasn't sorted.
  if (anyDuplicated(grp_id[!duplicated(map_agg[, lkp_keys, with = FALSE])])) {
    data.table::setorderv(map_agg, lkp_keys)
    grp_id <- data.table::rleidv(map_agg, cols = lkp_keys)
  }
  grp_splits <- split(seq_len(nrow(map_agg)), grp_id)
  parts <- lapply(grp_splits, function(idx) {
    qs <- map_agg$quantity[idx]
    ws <- map_agg$weight[idx]
    val <- q_vecs[[qs[[1L]]]] * ws[[1L]]
    for (k in seq_along(qs)[-1L]) {
      val <- val + q_vecs[[qs[[k]]]] * ws[[k]]
    }
    part <- id_cols
    first_i <- idx[[1L]]
    for (lk in lkp_keys) {
      part[[lk]] <- rep(map_agg[[lk]][[first_i]], n)
    }
    part[[".cell_value"]] <- val
    data.table::as.data.table(part)
  })
  dt <- data.table::rbindlist(parts, use.names = TRUE)
  if (has_dup_id) {
    dt <- dt[, list(.cell_value = sum(.cell_value)), by = keys]
  }
  dt
}

.aue_abort_on_na_cols <- function(gridded, qcols) {
  has_na <- any(vapply(qcols, \(col) anyNA(gridded[[col]]), logical(1L)))
  if (!has_na) {
    return(invisible(NULL))
  }
  n_na <- sum(vapply(qcols, \(col) sum(is.na(gridded[[col]])), integer(1L)))
  cli::cli_abort(
    c(
      "{.arg gridded} has {n_na} missing value{?s} in {.field {qcols}}.",
      "i" = "Absence and zero are different quantities here; zero-fill
             deliberately before aggregating."
    )
  )
}

.aue_sum_to_units <- function(cells, country_grid, spec) {
  keep <- c(
    "lon",
    "lat",
    "polity_code",
    "level_polity_code",
    "level",
    "cell_area_frac"
  )
  cg <- data.table::as.data.table(as.list(country_grid)[keep])
  joined <- cells[
    cg,
    on = list(lon, lat),
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  data.table::set(
    joined,
    j = ".unit_ha",
    value = joined$.cell_value * joined$cell_area_frac
  )
  by_cols <- .aue_out_key_order(spec)
  out <- joined[, list(extent_ha = sum(.unit_ha)), by = by_cols]
  out <- .aue_attach_basis_dt(out, spec)
  data.table::setorderv(out, by_cols)
  tibble::new_tibble(as.list(out), nrow = nrow(out))
}

.aue_out_key_order <- function(spec) {
  c("polity_code", "level_polity_code", "level", spec$out_keys, "year")
}

# The `weight * column` terms behind every row, in a stable order, so the
# land quantity a row was built from is recorded, not inferred. One label
# per lookup key, because a lookup gives different keys different bases.
.aue_basis_table <- function(spec) {
  labelled <- spec$map |>
    dplyr::mutate(
      .term = dplyr::if_else(
        weight == 1,
        quantity,
        paste0(weight, "*", quantity)
      )
    )
  if (length(spec$lookup_keys) == 0) {
    return(tibble::tibble(extent_basis = .aue_join_terms(labelled$.term)))
  }
  labelled |>
    dplyr::summarise(
      extent_basis = .aue_join_terms(.term),
      .by = dplyr::all_of(spec$lookup_keys)
    )
}

.aue_join_terms <- function(terms) {
  paste(sort(unique(terms)), collapse = "+")
}

.aue_attach_basis_dt <- function(dt, spec) {
  basis <- .aue_basis_table(spec)
  if (length(spec$lookup_keys) == 0L) {
    data.table::set(
      dt,
      j = "extent_basis",
      value = rep(basis$extent_basis[[1L]], nrow(dt))
    )
    return(dt)
  }
  b_dt <- data.table::as.data.table(basis)
  m <- b_dt[
    dt[, spec$lookup_keys, with = FALSE],
    on = spec$lookup_keys,
    which = TRUE
  ]
  data.table::set(dt, j = "extent_basis", value = b_dt$extent_basis[m])
  dt
}

.aue_add_residual <- function(
  units,
  cells,
  container_frac,
  spec,
  residual_code,
  tolerance
) {
  if (nrow(units) == 0L) {
    return(units)
  }
  by_cols <- c("polity_code", spec$out_keys, "year")
  container <- .aue_container_extent(cells, container_frac, by_cols)
  u_dt <- data.table::as.data.table(units)
  unit_sum <- u_dt[,
    list(.unit_ha = sum(extent_ha), level = min(level), .lvl_hi = max(level)),
    by = by_cols
  ]
  if (any(unit_sum$level != unit_sum$.lvl_hi | is.na(unit_sum$level))) {
    # Delegate to `.aue_one_level()` for the exact abort message.
    bad_i <- which(unit_sum$level != unit_sum$.lvl_hi | is.na(unit_sum$level))[[
      1L
    ]]
    key_row <- unit_sum[bad_i, by_cols, with = FALSE]
    .aue_one_level(u_dt[key_row, on = by_cols]$level)
  }
  data.table::set(unit_sum, j = ".lvl_hi", value = NULL)
  residual <- container[unit_sum, on = by_cols, nomatch = NULL]
  data.table::set(
    residual,
    j = ".residual_ha",
    value = residual$extent_ha - residual$.unit_ha
  )
  .aue_abort_on_negative(residual, tolerance)
  data.table::set(
    residual,
    j = "extent_ha",
    value = pmax(residual$.residual_ha, 0)
  )
  data.table::set(
    residual,
    j = "level_polity_code",
    value = rep(residual_code, nrow(residual))
  )
  residual <- .aue_attach_basis_dt(residual, spec)
  out_cols <- names(units)
  combined <- data.table::rbindlist(
    list(residual[, out_cols, with = FALSE], u_dt),
    use.names = TRUE
  )
  data.table::setorderv(combined, .aue_out_key_order(spec))
  tibble::new_tibble(as.list(combined), nrow = nrow(combined))
}

.aue_container_extent <- function(cells, container_frac, by_cols) {
  cf <- data.table::as.data.table(
    as.list(container_frac)[c("lon", "lat", "polity_code", "cell_area_frac")]
  )
  joined <- cells[
    cf,
    on = list(lon, lat),
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  data.table::set(
    joined,
    j = ".unit_ha",
    value = joined$.cell_value * joined$cell_area_frac
  )
  joined[, list(extent_ha = sum(.unit_ha)), by = by_cols]
}

.aue_abort_on_negative <- function(residual, tolerance) {
  bad_mask <- residual$.residual_ha < -tolerance * pmax(residual$extent_ha, 1)
  bad_mask[is.na(bad_mask)] <- FALSE
  if (!any(bad_mask)) {
    return(invisible(NULL))
  }
  pols <- unique(residual$polity_code[bad_mask])
  cli::cli_abort(
    c(
      "{sum(bad_mask)} residual extent{?s} {?is/are} negative beyond
       {.arg tolerance}.",
      "i" = "The unit fractions exceed the container's in
             {.val {pols}}."
    )
  )
}

# The one depth a container's units sit at. Read inside the aggregation
# that already keys on the year, rather than joined back on `polity_code`
# alone, so the residual adds no year-free territorial join (whep#669,
# `R/join_audit.R`).
.aue_one_level <- function(level) {
  depths <- unique(level)
  if (length(depths) > 1) {
    cli::cli_abort(
      "This container's units sit at {length(depths)} different
       {.field level}s; a residual has no single depth there."
    )
  }
  depths
}

# --- Private helpers: Boundary-1 polity key normalisation ---------------------

.aue_enter_polity <- function(country_grid, container_frac, gridded) {
  entered <- .backcast_enter_frames(
    list(country_grid = country_grid, container_frac = container_frac),
    .backcast_ref_year(gridded)
  )
  list(
    country_grid = entered$frames$country_grid,
    container_frac = entered$frames$container_frac,
    legacy_map = entered$legacy_map
  )
}

.backcast_enter_polity <- function(shares, extent, seam) {
  entered <- .backcast_enter_frames(
    list(shares = shares, extent = extent, seam = seam),
    .backcast_ref_year(extent, shares)
  )
  list(
    shares = entered$frames$shares,
    extent = entered$frames$extent,
    seam = entered$frames$seam,
    legacy_map = entered$legacy_map
  )
}

.backcast_enter_frames <- function(frames, ref_year, legacy_col = "area_code") {
  lead <- frames[[1L]]
  if (.backcast_is_polity_frame(lead, legacy_col)) {
    promoted <- purrr::imap(frames, \(df, nm) {
      .backcast_promote_polity(
        df,
        year_col = if (nm == "seam") "t0" else "year",
        legacy_col = legacy_col
      )
    })
    return(list(frames = promoted, legacy_map = NULL))
  }
  if (!is.data.frame(lead) || !rlang::has_name(lead, legacy_col)) {
    return(list(frames = frames, legacy_map = NULL))
  }
  codes <- unlist(
    lapply(frames, \(df) {
      if (is.data.frame(df) && rlang::has_name(df, legacy_col)) {
        df[[legacy_col]]
      }
    }),
    use.names = FALSE
  )
  legacy_map <- .backcast_legacy_map(codes, ref_year)
  converted <- lapply(
    frames,
    .backcast_to_polity,
    legacy_map = legacy_map,
    legacy_col = legacy_col
  )
  list(frames = converted, legacy_map = legacy_map)
}

.backcast_is_polity_frame <- function(df, legacy_col) {
  is.data.frame(df) &&
    (rlang::has_name(df, "polity_code") ||
      (rlang::has_name(df, "reporting_polity_code") &&
        !rlang::has_name(df, legacy_col)))
}

.backcast_promote_polity <- function(df, year_col, legacy_col) {
  if (is.null(df) || !is.data.frame(df)) {
    return(df)
  }
  if (
    rlang::has_name(df, "polity_code") ||
      rlang::has_name(df, "reporting_polity_code")
  ) {
    return(.ensure_polity_key(df, year_col = NULL, area_col = NULL))
  }
  if (
    rlang::has_name(df, legacy_col) &&
      !is.null(year_col) &&
      rlang::has_name(df, year_col)
  ) {
    return(.ensure_polity_key(df, year_col = year_col, area_col = legacy_col))
  }
  df
}

.backcast_ref_year <- function(...) {
  for (df in list(...)) {
    if (is.data.frame(df) && rlang::has_name(df, "year")) {
      yrs <- df$year[!is.na(df$year)]
      if (length(yrs) > 0L) {
        return(as.integer(max(yrs)))
      }
    }
  }
  NA_integer_
}

.backcast_legacy_map <- function(codes, ref_year) {
  uniq <- sort(unique(as.integer(codes[!is.na(codes)])))
  if (length(uniq) == 0L) {
    return(stats::setNames(integer(0L), character(0L)))
  }
  resolved <- rep(NA_character_, length(uniq))
  if (length(ref_year) == 1L && !is.na(ref_year)) {
    tbl <- tibble::tibble(
      ..key = uniq,
      year = rep(as.integer(ref_year), length(uniq))
    )
    resolved <- .ensure_polity_key(tbl, area_col = "..key")$polity_code
  }
  fallback <- paste0("AREA-", uniq)
  bad <- is.na(resolved) |
    duplicated(resolved) |
    duplicated(resolved, fromLast = TRUE)
  keys <- dplyr::if_else(bad, fallback, resolved)
  stats::setNames(uniq, keys)
}

.backcast_to_polity <- function(df, legacy_map, legacy_col) {
  if (is.null(df) || !rlang::has_name(df, legacy_col)) {
    return(df)
  }
  out <- tibble::as_tibble(df)
  inv <- stats::setNames(names(legacy_map), as.character(legacy_map))
  pos <- match(legacy_col, names(out))
  out$polity_code <- unname(inv[as.character(as.integer(out[[legacy_col]]))])
  out[[legacy_col]] <- NULL
  .backcast_place_col(out, "polity_code", pos)
}

.backcast_exit_legacy <- function(
  df,
  legacy_map,
  sort_cols = NULL,
  legacy_col = "area_code"
) {
  if (is.null(legacy_map) || !rlang::has_name(df, "polity_code")) {
    return(df)
  }
  out <- tibble::as_tibble(df)
  pos <- match("polity_code", names(out))
  out[[legacy_col]] <- as.integer(unname(legacy_map[out$polity_code]))
  out$polity_code <- NULL
  out <- .backcast_place_col(out, legacy_col, pos)
  if (!is.null(sort_cols)) {
    order_cols <- ifelse(sort_cols == "polity_code", legacy_col, sort_cols)
    out <- dplyr::arrange(out, dplyr::pick(dplyr::any_of(order_cols)))
  }
  out
}

.backcast_place_col <- function(df, col, pos) {
  others <- setdiff(names(df), col)
  if (pos <= 1L) {
    return(dplyr::select(df, dplyr::all_of(c(col, others))))
  }
  before <- others[seq_len(min(pos - 1L, length(others)))]
  after <- setdiff(others, before)
  dplyr::select(df, dplyr::all_of(c(before, col, after)))
}

# --- Private helpers: seam keys and validation --------------------------------

.backcast_series_key <- function() {
  c("polity_code", "level", "item_prod_code")
}

.backcast_unit_key <- function() {
  c("polity_code", "level", "item_prod_code", "level_polity_code")
}

.backcast_row_key <- function() {
  c(.backcast_unit_key(), "indicator_used", "year")
}

.backcast_required_cols <- function() {
  c(.backcast_row_key(), "share", "treatment_year")
}

.backcast_validate <- function(shares, extent, binding_indicator, repair) {
  .require_cols(shares, .backcast_required_cols(), "shares")
  .require_cols(
    extent,
    c("polity_code", "level_polity_code", "level", "year", "extent_ha"),
    "extent"
  )
  if (!rlang::is_string(binding_indicator)) {
    cli::cli_abort("{.arg binding_indicator} must be a single string.")
  }
  if (!rlang::is_bool(repair)) {
    cli::cli_abort("{.arg repair} must be {.code TRUE} or {.code FALSE}.")
  }
  if (nrow(extent) == 0) {
    cli::cli_abort(
      "{.arg extent} is empty: there is no year range to complete onto."
    )
  }
  taken <- intersect(
    c("treatment", "gap_rule", "extent_ha", "extent_basis"),
    names(shares)
  )
  if (length(taken) > 0) {
    cli::cli_abort(
      "{.arg shares} already carries {.field {taken}}, which this function
       writes or reads from {.arg extent}."
    )
  }
  dup <- .backcast_duplicate_keys(shares, .backcast_row_key())
  if (nrow(dup) > 0) {
    cli::cli_abort("{.arg shares} repeats {nrow(dup)} row key{?s}.")
  }
}

# --- Private helpers: seam anchors --------------------------------------------

# `t0` per series: the first observed year carrying the binding indicator,
# or `seam`'s override. A series with neither is refused.
.backcast_resolve_t0 <- function(shares, seam, binding_indicator) {
  observed <- .backcast_observed(shares, binding_indicator)
  auto <- .backcast_first_years(observed)
  t0 <- .backcast_apply_seam(auto, seam, shares)
  ok <- .backcast_t0_is_observed(t0, observed)
  bad <- dplyr::anti_join(t0, ok, by = .backcast_series_key())
  anchorless <- dplyr::anti_join(
    .backcast_distinct_keys(shares, .backcast_series_key()),
    auto,
    by = .backcast_series_key()
  )
  diag <- dplyr::bind_rows(
    .backcast_diag_rows(
      anchorless,
      "no_binding_anchor",
      paste0("no observed ", binding_indicator, " row")
    ),
    .backcast_diag_rows(bad, "seam_t0_not_observed", paste0("t0 = ", bad$.t0))
  )
  list(t0 = dplyr::semi_join(t0, ok, by = .backcast_series_key()), diag = diag)
}

# The first observed year per series. Branches on the empty case because
# `min()` on no rows warns and returns `Inf`.
.backcast_first_years <- function(observed) {
  keys <- .backcast_series_key()
  if (nrow(observed) == 0L) {
    return(dplyr::mutate(
      .backcast_distinct_keys(observed, keys),
      .t0 = integer(0)
    ))
  }
  dt <- data.table::as.data.table(as.list(observed)[c(keys, "year")])
  out <- dt[, list(.t0 = min(year)), by = keys]
  tibble::new_tibble(as.list(out), nrow = nrow(out))
}

.backcast_observed <- function(shares, binding_indicator) {
  keep <- !is.na(shares$indicator_used) &
    shares$indicator_used == binding_indicator &
    !is.na(shares$treatment_year) &
    shares$treatment_year == "observed" &
    !is.na(shares$share)
  shares[keep, , drop = FALSE]
}

.backcast_apply_seam <- function(auto, seam, shares) {
  if (is.null(seam)) {
    return(auto)
  }
  .require_cols(seam, c("polity_code", "item_prod_code", "t0"), "seam")
  keys <- intersect(names(seam), .backcast_series_key())
  overrides <- seam |>
    dplyr::select(dplyr::all_of(c(keys, "t0"))) |>
    dplyr::rename(.t0_new = t0)
  dup <- .backcast_duplicate_keys(overrides, keys)
  if (nrow(dup) > 0) {
    cli::cli_abort(
      "{.arg seam} gives {nrow(dup)} series more than one {.field t0}."
    )
  }
  .backcast_distinct_keys(shares, .backcast_series_key()) |>
    dplyr::left_join(auto, by = .backcast_series_key()) |>
    dplyr::left_join(overrides, by = keys) |>
    dplyr::mutate(.t0 = dplyr::coalesce(.t0_new, .t0)) |>
    dplyr::filter(!is.na(.t0)) |>
    dplyr::select(dplyr::all_of(c(.backcast_series_key(), ".t0")))
}

# A `t0` anchors only where that year really carries observed shares.
.backcast_t0_is_observed <- function(t0, observed) {
  anchor_years <- observed |>
    .backcast_distinct_keys(c(.backcast_series_key(), "year")) |>
    dplyr::rename(.t0 = year)
  t0 |>
    dplyr::inner_join(anchor_years, by = c(.backcast_series_key(), ".t0")) |>
    .backcast_distinct_keys(.backcast_series_key())
}

# --- Private helpers: extent guard --------------------------------------------

# Scan the per-unit extent over the back-cast window, then repair or
# refuse per `repair`, as the plan's seam section requires.
.backcast_guard_extent <- function(
  extent,
  t0,
  repair,
  ratio_bounds,
  collapse_ratio,
  min_neighbour_ha
) {
  window <- .backcast_scan_window(extent, t0)
  if (nrow(window) == 0) {
    return(list(
      extent = extent,
      t0 = t0,
      diag = .backcast_diag_rows(NULL, "", "")
    ))
  }
  flags <- check_extent_jumps(window, ratio_bounds = ratio_bounds)
  if (nrow(flags) == 0) {
    return(list(
      extent = extent,
      t0 = t0,
      diag = .backcast_diag_rows(NULL, "", "")
    ))
  }
  if (!repair) {
    return(.backcast_refuse_flagged(extent, flags, t0, "not repaired"))
  }
  fixed <- .repair_extent_collapse(extent, collapse_ratio, min_neighbour_ha)
  again <- check_extent_jumps(
    .backcast_scan_window(fixed$extent, t0),
    ratio_bounds = ratio_bounds
  )
  out <- .backcast_refuse_flagged(
    fixed$extent,
    again,
    t0,
    "repair insufficient"
  )
  list(
    extent = out$extent,
    t0 = out$t0,
    diag = dplyr::bind_rows(fixed$diag, out$diag)
  )
}

# The years an extent series is scanned over: `t0` and everything before
# it, which is exactly what the back-cast modulates with.
.backcast_scan_window <- function(extent, t0) {
  keys <- intersect(names(extent), .backcast_series_key())
  if (nrow(t0) == 0L || nrow(extent) == 0L) {
    return(extent[0L, , drop = FALSE])
  }
  t0_dt <- data.table::as.data.table(as.list(t0)[c(keys, ".t0")])
  bounds <- t0_dt[, list(.t0 = max(.t0)), by = keys]
  ext_dt <- data.table::as.data.table(extent)
  m <- bounds[ext_dt[, keys, with = FALSE], on = keys, which = TRUE]
  keep <- !is.na(m) & ext_dt$year <= bounds$.t0[m]
  keep[is.na(keep)] <- FALSE
  extent[keep, , drop = FALSE]
}

# A flagged unit poisons the renormalisation of every sibling, so the
# whole series is refused rather than that one unit. Each series is refused
# only by flags at or before its own seam (`flags$year <= .t0`).
.backcast_refuse_flagged <- function(extent, flags, t0, why) {
  if (nrow(flags) == 0L || nrow(t0) == 0L) {
    return(list(
      extent = extent,
      t0 = t0,
      diag = .backcast_diag_rows(NULL, "", "")
    ))
  }
  keys <- intersect(names(flags), .backcast_series_key())
  ok_flags <- !is.na(flags$year)
  if (!any(ok_flags)) {
    return(list(
      extent = extent,
      t0 = t0,
      diag = .backcast_diag_rows(NULL, "", "")
    ))
  }
  flags_ok <- flags[ok_flags, , drop = FALSE]
  flag_dt <- data.table::as.data.table(as.list(flags_ok)[c(keys, "year")])
  earliest <- flag_dt[, list(year = min(year)), by = keys]
  t0_dt <- data.table::as.data.table(as.list(t0)[c(keys, ".t0")])
  m <- earliest[t0_dt[, keys, with = FALSE], on = keys, which = TRUE]
  is_refused <- !is.na(m) & earliest$year[m] <= t0_dt$.t0
  is_refused[is.na(is_refused)] <- FALSE
  if (!any(is_refused)) {
    return(list(
      extent = extent,
      t0 = t0,
      diag = .backcast_diag_rows(NULL, "", "")
    ))
  }
  ref_bounds <- t0_dt[is_refused, list(.t0 = max(.t0)), by = keys]
  mf <- ref_bounds[flag_dt[, keys, with = FALSE], on = keys, which = TRUE]
  hit_flag <- !is.na(mf) & flag_dt$year <= ref_bounds$.t0[mf]
  hit_flag[is.na(hit_flag)] <- FALSE
  active_flags <- flags_ok[hit_flag, , drop = FALSE]
  list(
    extent = extent,
    t0 = t0[!is_refused, , drop = FALSE],
    diag = .backcast_diag_rows(
      active_flags,
      "extent_jump_refused",
      paste0(why, ", ratio ", signif(active_flags$ratio, 4))
    )
  )
}

#' Unit-keyed analogue of `.fix_luh2_crop_collapse()`.
#'
#' Replaces an isolated single-year extent collapse with the mean of its
#' neighbours, on the rule of `R/build_production.R:627-695`: both
#' neighbours above `min_neighbour_ha` (0.001 Mha = 100 ha there) and the
#' year below `collapse_ratio` (0.02 there) of their mean.
#' @noRd
.repair_extent_collapse <- function(extent, collapse_ratio, min_neighbour_ha) {
  by_cols <- .backcast_extent_keys(extent)
  n <- nrow(extent)
  if (n == 0L) {
    return(list(extent = extent, diag = .backcast_diag_rows(NULL, "", "")))
  }
  dt <- data.table::as.data.table(extent)
  data.table::setorderv(dt, c(by_cols, "year"))
  grp <- data.table::rleidv(dt, cols = by_cols)
  ext_v <- dt$extent_ha
  prev_ha <- data.table::shift(ext_v, 1L, fill = NA_real_)
  next_ha <- data.table::shift(ext_v, -1L, fill = NA_real_)
  if (n > 1L) {
    grp_diff <- grp[-1L] != grp[-n]
    prev_ha[c(TRUE, grp_diff)] <- NA_real_
    next_ha[c(grp_diff, TRUE)] <- NA_real_
  } else {
    prev_ha <- NA_real_
    next_ha <- NA_real_
  }
  neighbour_ha <- (prev_ha + next_ha) / 2
  bad <- !is.na(neighbour_ha) &
    prev_ha > min_neighbour_ha &
    next_ha > min_neighbour_ha &
    ext_v < neighbour_ha * collapse_ratio
  bad[is.na(bad)] <- FALSE
  diag_rows <- if (any(bad)) {
    .backcast_diag_rows(
      tibble::new_tibble(as.list(dt[bad]), nrow = sum(bad)),
      "extent_jump_repaired",
      "adjacent-year mean"
    )
  } else {
    .backcast_diag_rows(NULL, "", "")
  }
  if (any(bad)) {
    ext_v[bad] <- neighbour_ha[bad]
    data.table::set(dt, j = "extent_ha", value = ext_v)
  }
  list(
    extent = tibble::new_tibble(as.list(dt), nrow = n),
    diag = diag_rows
  )
}

# --- Private helpers: the completed panel -------------------------------------

# The completed year set for every t0 unit set, carrying each unit's t0
# share, the provenance produced rows inherit, and its extent per year.
.backcast_build_panel <- function(
  shares,
  extent,
  t0,
  extent_full,
  binding_indicator
) {
  years <- .backcast_year_set(extent_full)
  min_yr <- years[[1L]]
  max_yr <- years[[length(years)]]
  n_y <- length(years)
  anchors <- .backcast_anchor_rows(
    .backcast_observed(shares, binding_indicator),
    .backcast_clamp_t0(t0, max_yr)
  )
  panel <- .backcast_expand_extent(
    anchors$data,
    extent,
    years,
    min_yr,
    max_yr
  )
  mapped <- .backcast_map_shares_to_panel(
    shares,
    anchors$data,
    nrow(panel),
    min_yr,
    max_yr,
    n_y
  )
  list(
    data = panel,
    n_years = n_y,
    in_shares = mapped$in_shares,
    share_to_panel = mapped$share_to_panel,
    diag = dplyr::bind_rows(
      anchors$diag,
      .backcast_clamp_diag(anchors$data),
      .backcast_supersede_diag(panel, mapped$in_shares)
    )
  )
}

.backcast_year_set <- function(extent) {
  seq(as.integer(min(extent$year)), as.integer(max(extent$year)))
}

# `.t0_ext` is the year whose extent stands in for `E_u(t0)`: `t0`
# itself, or the extent's last year when `t0` lies beyond it.
.backcast_clamp_t0 <- function(t0, last_year) {
  t0 |>
    dplyr::mutate(
      .t0_clamped = .t0 > last_year,
      .t0_ext = pmin(.t0, last_year)
    )
}

# One row per unit of the t0 unit set. A unit unresolved at t0 has no
# identity to back-cast, so its whole series is refused.
.backcast_anchor_rows <- function(observed, t0) {
  s_keys <- .backcast_series_key()
  if (nrow(observed) == 0L || nrow(t0) == 0L) {
    rows <- observed |>
      dplyr::inner_join(t0, by = s_keys) |>
      dplyr::filter(year == .t0) |>
      dplyr::mutate(.share_t0 = share)
  } else {
    obs_dt <- data.table::as.data.table(observed)
    t0_dt <- data.table::as.data.table(t0)
    m <- t0_dt[obs_dt[, s_keys, with = FALSE], on = s_keys, which = TRUE]
    hit <- !is.na(m) & obs_dt$year == t0_dt$.t0[m]
    hit[is.na(hit)] <- FALSE
    rows_dt <- obs_dt[hit]
    mh <- m[hit]
    data.table::set(rows_dt, j = ".t0", value = t0_dt$.t0[mh])
    data.table::set(rows_dt, j = ".t0_clamped", value = t0_dt$.t0_clamped[mh])
    data.table::set(rows_dt, j = ".t0_ext", value = t0_dt$.t0_ext[mh])
    data.table::set(rows_dt, j = ".share_t0", value = rows_dt$share)
    rows <- tibble::new_tibble(as.list(rows_dt), nrow = nrow(rows_dt))
  }
  dup <- .backcast_duplicate_keys(rows, .backcast_unit_key())
  if (nrow(dup) > 0) {
    cli::cli_abort(
      "{nrow(dup)} unit{?s} anchor{?s/} more than one row at their
       {.field t0}."
    )
  }
  unresolved <- rows |>
    dplyr::filter(is.na(level_polity_code)) |>
    .backcast_distinct_keys(s_keys)
  dropped <- c("year", "share", "treatment_year", "value", "value_flag")
  kept_rows <- if (nrow(unresolved) == 0L) {
    rows
  } else {
    dplyr::anti_join(rows, unresolved, by = s_keys)
  }
  list(
    data = dplyr::select(kept_rows, -dplyr::any_of(dropped)),
    diag = .backcast_diag_rows(
      unresolved,
      "unresolved_unit_at_t0",
      "level_polity_code is NA at t0"
    )
  )
}

# Expand anchor units across `years`, attach per-year extent and anchor-year
# extent via hash lookups, and compute `.is_back` / `.n_back` in closed form.
.backcast_expand_extent <- function(
  anchors_data,
  extent,
  years,
  min_yr,
  max_yr
) {
  n_a <- nrow(anchors_data)
  n_y <- length(years)
  join_cols <- setdiff(
    intersect(names(extent), c(names(anchors_data), "year")),
    c("extent_ha", "extent_basis")
  )
  slim <- extent[, c(join_cols, "extent_ha"), drop = FALSE]
  dup <- .backcast_duplicate_keys(slim, join_cols)
  if (nrow(dup) > 0L) {
    cli::cli_abort(
      c(
        "{.arg extent} has {nrow(dup)} unit-year{?s} with more than one
         row.",
        "i" = "It is keyed on {.field {setdiff(names(extent), join_cols)}},
               which {.arg shares} does not carry."
      )
    )
  }

  if (n_a == 0L) {
    panel_dt <- data.table::as.data.table(anchors_data)
    data.table::set(panel_dt, j = "year", value = integer(0L))
    data.table::set(panel_dt, j = "extent_ha", value = numeric(0L))
    data.table::set(panel_dt, j = ".extent_t0", value = numeric(0L))
    data.table::set(panel_dt, j = ".is_back", value = logical(0L))
    data.table::set(panel_dt, j = ".n_back", value = integer(0L))
    data.table::set(panel_dt, j = ".unit_id", value = integer(0L))
    data.table::set(panel_dt, j = ".series_id", value = integer(0L))
    return(panel_dt)
  }

  a_dt <- data.table::as.data.table(anchors_data)
  slim_dt <- data.table::as.data.table(as.list(slim))

  # Resolve anchor-year extent once on `n_a` anchors instead of `n_a * n_y`
  # panel rows, then expand with each anchor.
  t0_lookup_cols <- setdiff(join_cols, "year")
  a_t0_probe <- a_dt[, c(t0_lookup_cols, ".t0_ext"), with = FALSE]
  data.table::setnames(a_t0_probe, ".t0_ext", "year")
  m_t0 <- slim_dt[a_t0_probe, on = join_cols, which = TRUE]
  ext_t0_anchor <- slim_dt$extent_ha[m_t0]

  # Resolve per-year extent once per distinct non-year extent key across
  # anchors (e.g. polity x unit x level, shared across all crops) instead of
  # probing all `n_a * n_y` rows.
  ext_key_id <- vctrs::vec_group_id(anchors_data[t0_lookup_cols])
  uniq_first <- !duplicated(ext_key_id)
  uniq_ids <- ext_key_id[uniq_first]
  n_u <- length(uniq_ids)
  u_rep <- rep.int(which(uniq_first), rep.int(n_y, n_u))
  u_probe <- a_dt[u_rep, t0_lookup_cols, with = FALSE]
  data.table::set(u_probe, j = "year", value = rep.int(years, n_u))
  m_u <- slim_dt[u_probe, on = join_cols, which = TRUE]
  ext_u_vals <- slim_dt$extent_ha[m_u]
  u_slot <- match(ext_key_id, uniq_ids)

  # Integer series id on `n_a` anchors so renormalisation groups on a single
  # integer `(series, year)` key.
  s_keys <- .backcast_series_key()
  s_id_anchor <- vctrs::vec_group_id(anchors_data[s_keys])

  rep_idx <- rep.int(seq_len(n_a), rep.int(n_y, n_a))
  panel_dt <- a_dt[rep_idx]
  yr_idx <- rep.int(seq_len(n_y), n_a)
  yr_vec <- years[yr_idx]
  data.table::set(panel_dt, j = "year", value = yr_vec)
  ext_idx <- (u_slot[rep_idx] - 1L) * n_y + yr_idx
  data.table::set(panel_dt, j = "extent_ha", value = ext_u_vals[ext_idx])
  data.table::set(panel_dt, j = ".extent_t0", value = ext_t0_anchor[rep_idx])
  t0_v <- panel_dt$.t0
  t0_ext_v <- panel_dt$.t0_ext
  data.table::set(panel_dt, j = ".is_back", value = yr_vec < t0_v)
  cap_yr <- pmin(t0_v, t0_ext_v)
  n_back <- as.integer(pmax(0L, pmin(max_yr + 1L, cap_yr) - min_yr))
  data.table::set(panel_dt, j = ".n_back", value = n_back)
  data.table::set(panel_dt, j = ".unit_id", value = rep_idx)
  data.table::set(panel_dt, j = ".series_id", value = s_id_anchor[rep_idx])
  panel_dt
}

# Map each row of `shares` to its exact row index in `panel_dt` (or NA) in one
# O(n_anchors) lookup, replacing three full-panel joins across supersede,
# gap diagnostics, and final assembly.
.backcast_map_shares_to_panel <- function(
  shares,
  anchors_data,
  n_panel,
  min_yr,
  max_yr,
  n_y
) {
  in_shares <- logical(n_panel)
  n_sh <- nrow(shares)
  share_to_panel <- rep(NA_integer_, n_sh)
  if (n_panel == 0L || n_sh == 0L) {
    return(list(in_shares = in_shares, share_to_panel = share_to_panel))
  }
  ui_keys <- c(.backcast_unit_key(), "indicator_used")
  a_keys <- data.table::as.data.table(as.list(anchors_data)[ui_keys])
  sh_keys <- data.table::as.data.table(as.list(shares)[ui_keys])
  m_a <- a_keys[sh_keys, on = ui_keys, which = TRUE]
  sh_yr <- shares$year
  ok <- !is.na(m_a) & !is.na(sh_yr) & sh_yr >= min_yr & sh_yr <= max_yr
  if (any(ok)) {
    p_idx <- (m_a[ok] - 1L) * n_y + (as.integer(sh_yr[ok]) - min_yr + 1L)
    share_to_panel[ok] <- p_idx
    in_shares[p_idx] <- TRUE
  }
  list(in_shares = in_shares, share_to_panel = share_to_panel)
}

.backcast_clamp_diag <- function(anchors) {
  .backcast_diag_rows(
    dplyr::filter(anchors, .t0_clamped),
    "luh2_clamped_t0",
    "t0 beyond the extent's last year"
  )
}

# A `seam` override turns observed years below `t0` into back-cast years;
# the observations they replace are counted, never dropped silently.
.backcast_supersede_diag <- function(panel_dt, in_shares) {
  hit <- which(panel_dt$.is_back & in_shares)
  if (length(hit) == 0L) {
    return(.backcast_diag_rows(NULL, "", ""))
  }
  sub <- panel_dt[hit, .backcast_row_key(), with = FALSE]
  hit_tbl <- tibble::new_tibble(as.list(sub), nrow = length(hit))
  .backcast_diag_rows(hit_tbl, "seam_supersedes_observed", "back-cast wins")
}

# --- Private helpers: the fill ------------------------------------------------

# Vectorized single-anchor backward proxy-growth fill over the contiguous
# back-cast window (`year <= .t0_ext`), equivalent to `fill_proxy_growth()`'s
# backward chain, followed by the plan's direct ratio wherever a zero/missing
# intermediate extent broke the chain.
.backcast_run_fill <- function(panel_dt, max_gap, max_gap_linear, tolerance) {
  max_gap <- .validate_max_gap(max_gap, allow_null = FALSE)
  .validate_max_gap(max_gap_linear, allow_null = FALSE)
  n <- nrow(panel_dt)
  if (n == 0L) {
    data.table::set(panel_dt, j = ".filled", value = numeric(0L))
    data.table::set(panel_dt, j = ".direct", value = numeric(0L))
    data.table::set(panel_dt, j = ".tilde", value = numeric(0L))
    return(list(data = panel_dt, diag = .backcast_diag_rows(NULL, "", "")))
  }

  yr <- panel_dt$year
  t0_ext <- panel_dt$.t0_ext
  ext <- panel_dt$extent_ha
  ext0 <- panel_dt$.extent_t0
  sh0 <- panel_dt$.share_t0
  n_back <- panel_dt$.n_back

  filled <- rep(NA_real_, n)
  at_anchor <- yr == t0_ext
  filled[at_anchor] <- sh0[at_anchor]

  w_idx <- which(yr <= t0_ext)
  nw <- length(w_idx)
  if (nw > 0L) {
    u_w <- panel_dt$.unit_id[w_idx]
    ext_w <- ext[w_idx]
    yr_w <- yr[w_idx]
    t0e_w <- t0_ext[w_idx]
    sh0_w <- sh0[w_idx]
    ext0_w <- ext0[w_idx]
    nb_w <- n_back[w_idx]

    rev_i <- nw:1L
    u_rev <- u_w[rev_i]
    ext_rev <- ext_w[rev_i]
    bad_rev <- as.integer(!(!is.na(ext_rev) & is.finite(ext_rev) & ext_rev > 0))
    cs <- cumsum(bad_rev)
    seg_start <- if (nw == 1L) TRUE else c(TRUE, u_rev[-1L] != u_rev[-nw])
    base <- data.table::fifelse(seg_start, cs - bad_rev, NA_integer_)
    base <- data.table::nafill(base, "locf")
    chain_ok_w <- ((cs - base) == 0L)[rev_i]

    gap_ok_w <- if (is.infinite(max_gap)) {
      rep(TRUE, nw)
    } else if (max_gap <= 0) {
      rep(FALSE, nw)
    } else {
      nb_w <= max_gap
    }

    can_fill <- (yr_w < t0e_w) &
      gap_ok_w &
      chain_ok_w &
      !is.na(sh0_w) &
      is.finite(sh0_w) &
      sh0_w > 0
    if (any(can_fill)) {
      val <- sh0_w[can_fill] * ext_w[can_fill] / ext0_w[can_fill]
      val_ok <- !is.na(val) & is.finite(val) & val > 0
      if (any(val_ok)) {
        filled[w_idx[can_fill][val_ok]] <- val[val_ok]
      }
    }
  }

  ok_dir <- !is.na(ext) &
    ext > tolerance &
    !is.na(ext0) &
    ext0 > tolerance
  direct <- data.table::fifelse(ok_dir, sh0 * ext / ext0, NA_real_)
  tilde <- data.table::fifelse(
    n_back <= max_gap,
    data.table::fcoalesce(filled, direct),
    NA_real_
  )
  data.table::set(panel_dt, j = ".filled", value = filled)
  data.table::set(panel_dt, j = ".direct", value = direct)
  data.table::set(panel_dt, j = ".tilde", value = tilde)
  list(data = panel_dt, diag = .backcast_fill_diag(panel_dt, max_gap))
}

.backcast_fill_diag <- function(panel_dt, max_gap) {
  is_back <- panel_dt$.is_back
  n_back <- panel_dt$.n_back
  blocked_idx <- which(is_back & n_back > max_gap)
  miss_idx <- which(is_back & is.na(panel_dt$extent_ha) & n_back <= max_gap)
  rep_idx <- which(
    is_back &
      is.na(panel_dt$.filled) &
      !is.na(panel_dt$.direct) &
      n_back <= max_gap
  )
  diag_cols <- c(.backcast_unit_key(), "year")
  dplyr::bind_rows(
    if (length(blocked_idx) > 0L) {
      sub <- panel_dt[blocked_idx, diag_cols, with = FALSE]
      .backcast_diag_rows(
        tibble::new_tibble(as.list(sub), nrow = length(blocked_idx)),
        "max_gap_exceeded",
        paste0("run of ", n_back[blocked_idx], " years")
      )
    } else {
      .backcast_diag_prototype()
    },
    if (length(miss_idx) > 0L) {
      sub <- panel_dt[miss_idx, diag_cols, with = FALSE]
      .backcast_diag_rows(
        tibble::new_tibble(as.list(sub), nrow = length(miss_idx)),
        "missing_extent",
        "no extent row for this unit-year"
      )
    } else {
      .backcast_diag_prototype()
    },
    if (length(rep_idx) > 0L) {
      sub <- panel_dt[rep_idx, diag_cols, with = FALSE]
      .backcast_diag_rows(
        tibble::new_tibble(as.list(sub), nrow = length(rep_idx)),
        "direct_ratio_repair",
        "growth chain broken; plan formula applied directly"
      )
    } else {
      .backcast_diag_prototype()
    }
  )
}

# --- Private helpers: the zero cases ------------------------------------------

.backcast_zero_cases <- function(panel_dt, tolerance, n_years) {
  n <- nrow(panel_dt)
  if (n == 0L) {
    data.table::set(panel_dt, j = ".held", value = logical(0L))
    data.table::set(panel_dt, j = ".no_share", value = logical(0L))
    data.table::set(panel_dt, j = ".zeroed", value = logical(0L))
    return(list(data = panel_dt, diag = .backcast_diag_rows(NULL, "", "")))
  }
  unit_first <- seq.int(1L, n, by = n_years)
  ext0_u <- panel_dt$.extent_t0[unit_first]
  sh0_u <- panel_dt$.share_t0[unit_first]
  ext0_low_u <- !is.na(ext0_u) & ext0_u <= tolerance
  ext0_pos_u <- !is.na(ext0_u) & ext0_u > tolerance
  held_u <- ext0_low_u & !is.na(sh0_u) & sh0_u > tolerance
  no_share_u <- ext0_low_u & !is.na(sh0_u) & sh0_u <= tolerance

  rep_u <- panel_dt$.unit_id
  held <- held_u[rep_u]
  no_share <- no_share_u[rep_u]
  ext <- panel_dt$extent_ha
  is_back <- panel_dt$.is_back
  tilde <- panel_dt$.tilde

  zeroed <- is_back & !is.na(ext) & ext <= tolerance & ext0_pos_u[rep_u]
  if (any(zeroed)) {
    tilde[zeroed] <- 0
  }
  if (any(no_share_u)) {
    tilde[is_back & no_share] <- 0
  }
  if (any(held_u)) {
    hit_h <- is_back & held
    tilde[hit_h] <- panel_dt$.share_t0[hit_h]
  }

  data.table::set(panel_dt, j = ".held", value = held)
  data.table::set(panel_dt, j = ".no_share", value = no_share)
  data.table::set(panel_dt, j = ".zeroed", value = zeroed)
  data.table::set(panel_dt, j = ".tilde", value = tilde)
  list(
    data = panel_dt,
    diag = .backcast_zero_diag(panel_dt, unit_first, held_u, no_share_u)
  )
}

.backcast_zero_diag <- function(panel_dt, unit_first, held_u, no_share_u) {
  n <- nrow(panel_dt)
  if (n == 0L) {
    return(.backcast_diag_rows(NULL, "", ""))
  }
  u_keys <- .backcast_unit_key()
  held_rows <- unit_first[held_u]
  no_sh_rows <- unit_first[no_share_u]
  zero_i <- which(panel_dt$.zeroed & !panel_dt$.held)

  dplyr::bind_rows(
    if (length(held_rows) > 0L) {
      sub <- panel_dt[held_rows, u_keys, with = FALSE]
      .backcast_diag_rows(
        tibble::new_tibble(as.list(sub), nrow = length(held_rows)),
        "zero_extent_t0_held",
        "E_u(t0) = 0 with a positive t0 share"
      )
    } else {
      .backcast_diag_prototype()
    },
    if (length(no_sh_rows) > 0L) {
      sub <- panel_dt[no_sh_rows, u_keys, with = FALSE]
      .backcast_diag_rows(
        tibble::new_tibble(as.list(sub), nrow = length(no_sh_rows)),
        "zero_extent_t0_no_share",
        "E_u(t0) = 0 with no positive t0 share"
      )
    } else {
      .backcast_diag_prototype()
    },
    if (length(zero_i) > 0L) {
      sub <- panel_dt[zero_i, c(u_keys, "year"), with = FALSE]
      .backcast_diag_rows(
        tibble::new_tibble(as.list(sub), nrow = length(zero_i)),
        "zero_extent_year_zeroed",
        "E_u(t) = 0"
      )
    } else {
      .backcast_diag_prototype()
    }
  )
}

# --- Private helpers: renormalisation -----------------------------------------

# Per year, over the t0 unit set: held units keep their t0 share and the
# siblings are renormalised to what is left.
.backcast_renormalise <- function(panel_dt, tolerance, n_years) {
  n <- nrow(panel_dt)
  if (n == 0L) {
    data.table::set(panel_dt, j = "share", value = numeric(0L))
    return(list(data = panel_dt, diag = .backcast_diag_rows(NULL, "", "")))
  }
  held <- panel_dt$.held
  tilde <- panel_dt$.tilde
  na_tilde <- is.na(tilde)
  is_back <- panel_dt$.is_back

  n_a <- n %/% n_years
  yr_idx <- rep.int(seq_len(n_years), n_a)
  sy_id <- (panel_dt$.series_id - 1L) * n_years + yr_idx

  agg_in <- data.table::data.table(
    .sy = sy_id,
    .hold_sum = data.table::fifelse(held & !na_tilde, tilde, 0),
    .sib_sum = data.table::fifelse(!held & !na_tilde, tilde, 0),
    .n_na = as.integer(!held & na_tilde)
  )
  sum_cols <- c(".hold_sum", ".sib_sum", ".n_na")
  agg <- agg_in[, lapply(.SD, sum), by = ".sy", .SDcols = sum_cols]
  m <- match(sy_id, agg[[".sy"]])
  hold_sum <- agg$.hold_sum[m]
  sib_sum <- agg$.sib_sum[m]
  n_na <- agg$.n_na[m]
  target <- 1 - hold_sum

  refuse <- rep(NA_character_, n)
  refuse[is_back & target > tolerance & sib_sum <= tolerance] <-
    "zero_sum_year_refused"
  refuse[is_back & target < -tolerance] <- "held_share_exceeds_one"
  refuse[is_back & n_na > 0L] <- "incomplete_unit_set"

  share_out <- rep(NA_real_, n)
  ok_back <- is_back & is.na(refuse)
  share_out[ok_back] <- 0
  ok_sib <- ok_back & !held & (sib_sum > tolerance)
  share_out[ok_sib] <- tilde[ok_sib] * target[ok_sib] / sib_sum[ok_sib]
  ok_held <- ok_back & held
  share_out[ok_held] <- tilde[ok_held]

  data.table::set(panel_dt, j = "share", value = share_out)
  diag <- .backcast_refusal_diag(panel_dt, refuse, sy_id)
  list(data = panel_dt, diag = diag)
}

.backcast_refusal_diag <- function(panel_dt, refuse, sy_id) {
  bad_idx <- which(panel_dt$.is_back & !is.na(refuse))
  if (length(bad_idx) == 0L) {
    return(.backcast_diag_rows(NULL, "", ""))
  }
  first_bad <- bad_idx[!duplicated(sy_id[bad_idx])]
  why_vec <- refuse[first_bad]
  sub <- panel_dt[
    first_bad,
    c(.backcast_series_key(), "year"),
    with = FALSE
  ]
  sub_tbl <- tibble::new_tibble(as.list(sub), nrow = length(first_bad))
  .backcast_diag_rows(sub_tbl, why_vec, "year refused for the whole series")
}

# --- Private helpers: assembly ------------------------------------------------

# The input rows, minus what the back-cast supersedes, plus the produced
# and completed rows, with `treatment` and `gap_rule`.
.backcast_assemble <- function(
  shares,
  panel_dt,
  in_shares,
  share_to_panel,
  diag,
  settings
) {
  row_key <- .backcast_row_key()
  keep_cols <- c(names(shares), "treatment", "gap_rule")
  prod_idx <- which(panel_dt$.is_back | !in_shares)
  prod_dt <- .backcast_produced_rows(
    panel_dt,
    prod_idx,
    settings,
    keep_cols
  )

  superseded <- !is.na(share_to_panel) & panel_dt$.is_back[share_to_panel]
  kept_idx <- which(!superseded)
  kept_dt <- data.table::as.data.table(as.list(shares[
    kept_idx,
    ,
    drop = FALSE
  ]))
  data.table::set(
    kept_dt,
    j = "treatment",
    value = rep("observed", length(kept_idx))
  )
  data.table::set(
    kept_dt,
    j = "gap_rule",
    value = rep(settings$gap_rule, length(kept_idx))
  )

  out_dt <- data.table::rbindlist(
    list(kept_dt, prod_dt),
    use.names = TRUE,
    fill = TRUE
  )
  out_dt <- out_dt[, keep_cols, with = FALSE]
  data.table::setorderv(out_dt, row_key)

  list(
    shares = tibble::new_tibble(as.list(out_dt), nrow = nrow(out_dt)),
    diagnostics = dplyr::arrange(diag, diagnostic),
    counters = .backcast_counters(diag),
    settings = settings
  )
}

.backcast_produced_rows <- function(panel_dt, prod_idx, settings, keep_cols) {
  n <- length(prod_idx)
  present <- intersect(keep_cols, names(panel_dt))
  out <- panel_dt[prod_idx, present, with = FALSE]
  treat <- rep("backcast_t0_geometry", n)
  treat[panel_dt$.t0_clamped[prod_idx]] <- "luh2_clamped"
  treat[is.na(panel_dt$share[prod_idx])] <- NA_character_
  data.table::set(out, j = "treatment", value = treat)
  data.table::set(out, j = "gap_rule", value = rep(settings$gap_rule, n))
  out
}

# The last observed year per unit series. Branches on the empty case
# because `max()` on no rows warns and returns `-Inf`.
.backcast_last_years <- function(observed) {
  keys <- .backcast_unit_key()
  if (nrow(observed) == 0L) {
    empty_cols <- lapply(as.list(observed)[keys], `[`, 0L)
    empty_cols$.last <- integer(0L)
    return(data.table::as.data.table(empty_cols))
  }
  dt <- data.table::as.data.table(as.list(observed)[c(keys, "year")])
  dt[, list(.last = max(year)), by = keys]
}

# Interior and trailing gaps: completed rows above `t0` that no
# observation filled, refused under the placeholder gap rule.
.backcast_gap_diag <- function(panel_dt, above_idx, shares) {
  if (length(above_idx) == 0L) {
    return(.backcast_diag_rows(NULL, "", ""))
  }
  u_keys <- .backcast_unit_key()
  obs_non_na <- shares[!is.na(shares$share), , drop = FALSE]
  last_dt <- .backcast_last_years(obs_non_na)
  above_sub <- panel_dt[above_idx, c(u_keys, "year"), with = FALSE]
  m <- last_dt[above_sub[, u_keys, with = FALSE], on = u_keys, which = TRUE]
  last_yr <- last_dt$.last[m]
  is_interior <- !is.na(last_yr) & above_sub$year < last_yr
  int_idx <- which(is_interior)
  trl_idx <- which(!is_interior)
  dplyr::bind_rows(
    if (length(int_idx) > 0L) {
      sub <- above_sub[int_idx]
      .backcast_diag_rows(
        tibble::new_tibble(as.list(sub), nrow = length(int_idx)),
        "interior_gap_refused",
        "between observed years"
      )
    } else {
      .backcast_diag_prototype()
    },
    if (length(trl_idx) > 0L) {
      sub <- above_sub[trl_idx]
      .backcast_diag_rows(
        tibble::new_tibble(as.list(sub), nrow = length(trl_idx)),
        "trailing_gap_refused",
        "after the last observed year"
      )
    } else {
      .backcast_diag_prototype()
    }
  )
}

# --- Private helpers: diagnostics ---------------------------------------------

.backcast_diag_vocabulary <- function() {
  c(
    "no_binding_anchor",
    "seam_t0_not_observed",
    "seam_supersedes_observed",
    "unresolved_unit_at_t0",
    "luh2_clamped_t0",
    "missing_extent",
    "extent_jump_repaired",
    "extent_jump_refused",
    "max_gap_exceeded",
    "direct_ratio_repair",
    "zero_extent_t0_held",
    "zero_extent_t0_no_share",
    "zero_extent_year_zeroed",
    "zero_sum_year_refused",
    "held_share_exceeds_one",
    "incomplete_unit_set",
    "interior_gap_refused",
    "trailing_gap_refused"
  )
}

.backcast_diag_prototype <- function() {
  tibble::tibble(
    polity_code = character(),
    level = integer(),
    item_prod_code = integer(),
    level_polity_code = character(),
    year = integer(),
    diagnostic = character(),
    detail = character()
  )
}

# Diagnostic rows built from whatever key columns `rows` happens to carry.
.backcast_diag_rows <- function(rows, diagnostic, detail) {
  if (is.null(rows) || nrow(rows) == 0) {
    return(.backcast_diag_prototype())
  }
  tibble::tibble(
    polity_code = .backcast_diag_col(rows, "polity_code", NA_character_),
    level = .backcast_diag_col(rows, "level", NA_integer_),
    item_prod_code = .backcast_diag_col(rows, "item_prod_code", NA_integer_),
    level_polity_code = .backcast_diag_col(
      rows,
      "level_polity_code",
      NA_character_
    ),
    year = .backcast_diag_col(rows, "year", NA_integer_),
    diagnostic = diagnostic,
    detail = as.character(detail)
  )
}

.backcast_diag_col <- function(rows, nm, empty) {
  if (!rlang::has_name(rows, nm)) {
    return(rep(empty, nrow(rows)))
  }
  if (is.character(empty)) {
    return(as.character(rows[[nm]]))
  }
  as.integer(rows[[nm]])
}

.backcast_counters <- function(diag) {
  tibble::tibble(diagnostic = .backcast_diag_vocabulary()) |>
    dplyr::left_join(dplyr::count(diag, diagnostic), by = "diagnostic") |>
    dplyr::mutate(n = dplyr::coalesce(n, 0L))
}

.backcast_settings <- function(config, binding_indicator) {
  tibble::tibble(
    gap_rule = "refuse_interior",
    max_gap = as.numeric(config$max_gap),
    max_gap_linear = as.numeric(config$max_gap_linear),
    zero_policy = config$zero_policy,
    repair = config$repair,
    binding_indicator = binding_indicator,
    ratio_bounds_lo = config$ratio_bounds[[1]],
    ratio_bounds_hi = config$ratio_bounds[[2]],
    collapse_ratio = config$collapse_ratio,
    min_neighbour_ha = config$min_neighbour_ha
  )
}

# The knobs of the three sub-steps, bundled rather than spread over eight
# formals (CLAUDE.md: group related arguments into named lists, the way
# `allocate_level_crops()` takes its `config`). This is the one place the
# defaults are written down, and `.backcast_settings()` records what a
# call actually ran with.
.backcast_defaults <- function() {
  list(
    max_gap = Inf,
    max_gap_linear = 0,
    zero_policy = "hold_outside",
    repair = FALSE,
    ratio_bounds = c(0.55, 1.6),
    collapse_ratio = 0.02,
    min_neighbour_ha = 100,
    tolerance = 1e-9
  )
}

# An unknown key is a typo, and a silently ignored typo is a run the
# caller believes carried a setting it never had.
.backcast_config <- function(settings) {
  defaults <- .backcast_defaults()
  named <- is.list(settings) &&
    (length(settings) == 0L || !is.null(names(settings)))
  if (!named) {
    cli::cli_abort("{.arg settings} must be a named list.")
  }
  unknown <- setdiff(names(settings), names(defaults))
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "Unknown {.arg settings} key{?s}: {.field {unknown}}.",
      "i" = "Known key{?s}: {.field {names(defaults)}}."
    ))
  }
  config <- utils::modifyList(defaults, settings)
  config$zero_policy <- rlang::arg_match0(
    config$zero_policy,
    "hold_outside",
    arg_nm = "settings$zero_policy"
  )
  config
}
