# Human-population nitrogen input to agriculture (Module C, Task C3): the
# nitrogen a population returns to farmland through municipal solid waste,
# sewage sludge and human excreta. It is a function of the whole population,
# not of urban dwellers alone.
#
# POPULATION BASIS. The load is population x a per-capita rate, and the two
# must be on the same basis or the product is scaled by an inverse urban
# fraction that is itself a function of time (WPP total / HYDE urban measured
# 3.02 in 1960 and 1.91 in 2017, global sums). So `population_basis` selects
# the pair, never one side of it:
#   "total" -- (default) UN WPP total population on HYDE's total-population
#              pattern (build_total_population_grid()) with
#              human_kgn_cap_total_reference, kg N per TOTAL inhabitant;
#   "urban" -- HYDE urban count (`urbc`, read_hyde_population()) with
#              human_kgn_cap_reference, kg N per URBAN inhabitant.
# Both rates divide the same calibration nitrogen series by the calibration
# population on their own basis, so either one regenerates its calibration
# total in a benchmark year; what changes between the bases is how the rate
# transfers to populations whose urban share differs from the calibration
# one. The basis is stamped on every output row.
#
# The per-capita rate is a documented placeholder: one national historical
# series (human_n_reference, human_kgn_cap_reference) applied as a global
# default, consistent with this branch's other Module C defaults. See
# build_human_n()'s @details for the forward-looking refinement note (sewage
# N from reconstructed dietary N intake, plus food-waste N from historical
# loss/waste estimates) -- not implemented here.
#
# Each cell's human N is generated 100% as "surplus" (population and
# cropland-N-need do not coincide 1:1) and spilled to neighbouring cells
# with cropland room via allocate_manure_transport() (R/manure_transport.R),
# the same king-move room-weighted transport used by the manure engine's
# .manure_subnational() (R/build_livestock_nutrient_flows.R). What that
# transport step cannot deliver and hands back to a source cell with no
# cropland is placed by `method_residual` (whep#1171); see
# .human_place_undelivered(). What it hands back to a source cell WITH
# cropland is capped at that cell's own room by `method_local_residual`, and
# the excess joins the undelivered N (whep#1336); see .human_route_residual().

#' Build gridded human-population nitrogen inputs to agriculture.
#'
#' @description
#' Estimates the nitrogen the human population returns to agricultural land
#' through municipal solid waste, sewage sludge and human excreta, per WHEP
#' 0.5-degree grid cell. Each polycell's population is converted to a
#' nitrogen load via a per-capita rate interpolated from a national
#' historical benchmark series, the Spanish series taken as reference
#' ([human_n_reference]; see Details), then spilled from cells with no local
#' cropland room to same-polity neighbouring cells with spare capacity via
#' [allocate_manure_transport()], the same buffering used by the manure
#' engine.
#'
#' The population and the rate are chosen together by `population_basis`, so
#' a per-urban-inhabitant rate is never applied to a total population:
#'
#' * `"total"` (default): UN WPP total population downscaled by HYDE's
#'   total-population pattern ([build_total_population_grid()]) times
#'   [human_kgn_cap_total_reference], kg N per inhabitant.
#' * `"urban"`: HYDE's urban population count
#'   (`read_hyde_population(variable = "urban")`) times
#'   [human_kgn_cap_reference], kg N per urban inhabitant.
#'
#' Both rates are the calibration nitrogen divided by the calibration
#' population on the same basis, so either regenerates its calibration total.
#' Elsewhere they differ by how far a population's urban share departs from
#' the calibration one: in 2010 the global WPP total population is 2.0 times
#' HYDE's global urban count.
#'
#' `build_urban_n()` is the deprecated former name of this function. It
#' forwards every argument to `build_human_n()` and warns (class
#' `whep_build_urban_n_deprecated`, also `lifecycle_warning_deprecated`); it
#' will be removed in a future release. The output columns were renamed with
#' it: `urban_n_t` is now `human_n_t`, and `method_urban`,
#' `method_urban_population` and `method_urban_kgn_cap` are now
#' `method_human`, `method_human_population` and `method_human_kgn_cap`.
#'
#' @details
#' The current per-capita rate is a documented placeholder (one national
#' historical series applied as a global default). For a future refinement,
#' human N should instead be derived from two distinct, more mechanistic
#' streams: (1) sewage/human-excreta N estimated from actual historical
#' per-capita dietary protein/N intake (already reconstructable in WHEP via
#' its FAOSTAT/commodity-balance food-supply data, rather than a fixed
#' external per-capita constant), and (2) food-waste/municipal-solid-waste N
#' from actual historical food-loss and waste estimates. This is out of scope
#' for the current task and is not implemented here.
#'
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   keeps every year the supplied population covers; it is required when the
#'   population is read rather than supplied.
#' @param population_basis Which population, and the per-capita rate on the
#'   same basis, generates the load: `"total"` (default) or `"urban"`. See
#'   Description. Recorded in the `method_human_population` and
#'   `method_human_kgn_cap` output columns.
#' @inheritParams build_water_balance
#' @param data Optional named list of pre-loaded inputs: `total_population`
#'   (`lon`, `lat`, `polity_code` or legacy `area_code`, `year`, `population`,
#'   one row per polycell as [build_total_population_grid()] returns it; read
#'   under `population_basis = "total"`, falling back to that builder when
#'   absent; taken per polycell, not re-split by `polity_frac`, and every
#'   polycell must exist in `cell_polity`), `urban_population` (`lon`, `lat`,
#'   `year`, `urban_pop`; read under `population_basis = "urban"`, falling back
#'   to `read_hyde_population(variable = "urban")` when absent), `cell_polity`
#'   (`lon`, `lat`, `polity_code` or legacy `area_code`, plus optional
#'   `polity_frac`; a missing `polity_frac` is treated as 1) and `cropland_ha`
#'   (`lon`, `lat`, `polity_code` or legacy `area_code`, `year`, `cropland_ha`,
#'   required: the gridded cropland area used as the simple room proxy,
#'   `cropland_ha * 0.170` t N/ha, the same EU-Nitrates fixed ceiling used by
#'   [allocate_manure_to_land()]'s `fixed_ceiling_kg_ha` default). Supplying
#'   only the other basis's population aborts with class
#'   `whep_human_n_population_basis_mismatch` rather than silently reading a
#'   default. Legacy `area_code` inputs are validated as whole numeric WHEP
#'   area codes at Boundary 1 (non-numeric or fractional values abort with class
#'   `whep_human_n_area_code_unresolved`, also
#'   `whep_urban_area_code_unresolved`) and resolved once via
#'   `.ensure_polity_key()`.
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @param method_residual What happens to human N that the transport step
#'   cannot deliver: the residual on a source cell with **no cropland**, plus,
#'   under the default `method_local_residual = "room_cap"`, the part of a
#'   cropland source cell's residual that exceeds its own room. On the 2010
#'   global grid, under the default `"total"` basis, the first is 13,198 cells
#'   and 47,365 t N, 0.700% of the 6.77 Mt of human N, and the second adds
#'   24,346 t on 1,424 cells; see `method_local_residual` for what `"nearest"`
#'   leaves stranded.
#'   * `"nearest"` (default): run the transport step's own rule again with a
#'     growing radius. Each such cell offers its nitrogen to the same-polity
#'     cropland cells in its nearest ring (Chebyshev distance in 0.5-degree
#'     steps, wrapped at the antimeridian) that still has room, in proportion
#'     to that room; a cell's room is its 170 kg N/ha ceiling minus the human
#'     N already on it, and an over-subscribed cell is filled only to its
#'     room. The radius grows one ring at a time until the nitrogen is placed
#'     or the polity has no room left. Conserves mass and keeps the nitrogen
#'     as close to the people who produced it as the room allows. No distance
#'     cap or transport coefficient is applied.
#'   * `"polity"`: pool it per polity-year and spread it over all of that
#'     polity-year's cropland in proportion to cropland room (area), the rule
#'     [build_n_inputs()] applies under `method_unsupported = "reallocate"`.
#'     Conserves mass, but places the nitrogen anywhere in the polity.
#'   * `"keep"`: leave it on its source cell, as before this argument
#'     existed, flagged in `human_n_stranded_t`. On a cell with no cropland,
#'     [build_n_inputs()]'s `method_unsupported` then decides its fate (by
#'     default, it aborts); an over-room excess is applied on its own cell's
#'     cropland, as `"uncapped"` would.
#'   * `"drop"`: discard it. Loses the mass, biased towards dense,
#'     cropland-free cells.
#'
#'   `"nearest"` and `"polity"` never cross a polity, like the transport step
#'   itself, so a polity-year with population and no cropland anywhere keeps
#'   its nitrogen on the source cell under either, flagged in
#'   `human_n_stranded_t`; `"nearest"` does the same with whatever its polity
#'   has no room left for. Whenever any cell is undelivered, the count, the
#'   tonnes and the share of human N are reported (a warning, class
#'   `whep_human_n_undelivered`, when any nitrogen is dropped or left
#'   stranded; otherwise a message of the same class), and the per-year
#'   figures are attached as `attr(x, "human_n_undelivered")`. Recorded in
#'   the `method_human_residual` output column.
#' @param method_local_residual What happens to the residual the transport
#'   step hands back to a source cell that **has** cropland. The transport step
#'   offers a cell's load to its ring-1 neighbours only, so a dense cell with
#'   little cropland gets back most of its own load, on that little cropland.
#'   * `"room_cap"` (default): the cell keeps only what fits in its own room,
#'     170 kg N/ha times its cropland minus the human N the transport step
#'     already landed on it -- the room the transport step and `"nearest"`
#'     respect everywhere else. The excess is undelivered N, placed by
#'     `method_residual` like the residual of a cell with no cropland. On the
#'     2010 global grid (`"total"` basis) that is 24,346 t on 1,424 of the
#'     2,180 cropland source cells left with a residual. Under `"nearest"`,
#'     17,083 t of it is moved and 7,263 t stays stranded on its own cell, in
#'     the three polities with no room left anywhere (Hong Kong 6,701 t,
#'     Kuwait 363 t, the Bahamas 200 t), alongside the 2,145 t on cells with
#'     no cropland (Qatar, Iceland, Samoa).
#'   * `"uncapped"`: the cell keeps its whole residual, as before this
#'     argument existed, whatever its cropland area. On the same grid 1,417
#'     cropland cells then end above 170 kg N/ha, holding 24,346 t above it,
#'     and the largest load is booked on 3.6e-7 ha.
#'
#'   No minimum-cropland threshold is offered: the room cap already moves a
#'   sliver's whole residual, and a threshold would be a new, unsourced number
#'   that misses the excess on larger cells (15,202 t of the 24,346 t sits on
#'   cells with at least 1 ha). Recorded in the `method_human_local_residual`
#'   output column; the part of `undelivered_t` it adds is the summary's
#'   `over_room_t`.
#' @return A tibble with `lon`, `lat`, `polity_code` (or `area_code` for legacy
#'   callers), `year`, `human_n_t`,
#'   `human_n_relocated_t` (the part of `human_n_t` placed on the cell by
#'   `method_residual`), `human_n_stranded_t` (the undelivered part no rule
#'   could place: on a cell with no cropland, which no downstream cropland
#'   allocation can place, or above the room of the cell's own cropland, which
#'   [build_n_inputs()] then applies there, over the ceiling),
#'   `method_human`, `method_human_population` (`"total_population"` or
#'   `"urban_population"`), `method_human_kgn_cap`
#'   (`"kg_n_per_total_inhabitant"` or `"kg_n_per_urban_inhabitant"`) and
#'   `method_human_residual` and `method_human_local_residual`, plus the
#'   polity columns below, plus
#'   `reporting_polity_out_of_span` when `polity_validity = "flag"`. The
#'   attribute `"human_n_undelivered"` is a tibble with one row per year:
#'   `year`, `human_n_t`, `n_cells` (undelivered source cells),
#'   `undelivered_t`, `over_room_t` (the part of `undelivered_t` that exceeded
#'   the room of its own cell's cropland), `relocated_t`, `stranded_t`,
#'   `dropped_t`, `undelivered_share` (of `human_n_t`),
#'   `method_human_residual` and `method_human_local_residual`.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_human_n(example = TRUE)
build_human_n <- function(
  years = NULL,
  population_basis = c("total", "urban"),
  polity_validity = c("keep", "flag", "drop"),
  data = list(),
  example = FALSE,
  method_residual = c("nearest", "polity", "keep", "drop"),
  method_local_residual = c("room_cap", "uncapped")
) {
  population_basis <- rlang::arg_match(population_basis)
  polity_validity <- rlang::arg_match(polity_validity)
  methods <- list(
    residual = rlang::arg_match(method_residual),
    local_residual = rlang::arg_match(method_local_residual)
  )
  if (isTRUE(example)) {
    return(.resolve_polity_validity(
      .example_human_n(population_basis, methods),
      polity_validity
    ))
  }
  if (!is.list(data) || is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a named list of inputs.")
  }
  .human_validate_years(years)
  .human_check_population_slot(data, population_basis)
  polity <- .wb_require_input(data$cell_polity, "cell_polity", character(0)) |>
    whep_carry_access(data$cell_polity) |>
    .human_validate_polity_input("cell_polity")
  .human_check_finite_cols(
    polity,
    c("lon", "lat", "polity_frac"),
    "cell_polity"
  )
  cropland_tbl <- .wb_require_input(
    data$cropland_ha,
    "cropland_ha",
    c("year", "cropland_ha")
  ) |>
    whep_carry_access(data$cropland_ha)
  .human_check_finite_cols(
    cropland_tbl,
    c("lon", "lat", "year", "cropland_ha"),
    "cropland_ha"
  )
  cropland_in <- .human_validate_year_input(
    cropland_tbl,
    "cropland_ha",
    years
  )
  population <- .human_polycell_population(
    population_basis,
    data,
    polity,
    years
  )
  entered <- .human_boundary_exit(
    data,
    polity,
    cropland_in,
    population,
    population_basis,
    years
  )
  generated <- .human_n_generated(population, population_basis)
  source_cells <- .human_source_cells(generated)
  sink_cells <- .human_sink_cells(cropland_in$data)
  flows <- .human_transport_flows(source_cells, sink_cells) |>
    .human_route_residual(sink_cells, methods$local_residual)
  placed <- .human_place_undelivered(flows, sink_cells, methods$residual)
  out <- .human_finalise(placed, population_basis, methods) |>
    .nb_exit_polity(entered) |>
    .balance_polity_tail(polity_validity) |>
    whep_carry_access(data$cell_polity, data$cropland_ha, population)
  attr(out, "human_n_undelivered") <- .human_undelivered_summary(
    flows,
    placed,
    methods
  ) |>
    whep_carry_access(data$cell_polity, data$cropland_ha, population)
  out
}

#' @rdname build_human_n
#' @param ... For `build_urban_n()`, arguments passed on to `build_human_n()`.
#'   `population_basis` defaults to `"urban"` here if omitted, matching this
#'   function's historical behaviour, unlike `build_human_n()`'s own
#'   `"total"` default.
#' @export
build_urban_n <- function(...) {
  cli::cli_warn(
    c(
      "{.fn build_urban_n} is deprecated; use {.fn build_human_n}.",
      i = "The term is nitrogen from the whole human population. Its
           output columns are renamed: {.field urban_n_t} is now
           {.field human_n_t}, and {.field method_urban*} is now
           {.field method_human*}.",
      i = "{.fn build_human_n}'s own default {.arg population_basis} is
           {.val total}; this alias keeps {.val urban}, its historical
           behaviour, unless you pass {.arg population_basis} explicitly."
    ),
    class = c("whep_build_urban_n_deprecated", "lifecycle_warning_deprecated")
  )
  args <- list(...)
  probe <- stats::setNames(vector("list", length(args)), names(args))
  matched <- rlang::call_match(
    rlang::call2("build_human_n", !!!probe),
    build_human_n
  )
  if (!"population_basis" %in% names(as.list(matched)[-1L])) {
    args$population_basis <- "urban"
  }
  rlang::exec(build_human_n, !!!args)
}

# ---- Private helpers --------------------------------------------------

.human_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    out <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
    return(whep_carry_access(out, x))
  }
  if (tibble::is_tibble(x)) {
    return(x)
  }
  whep_carry_access(tibble::as_tibble(x), x)
}

.human_dt_to_tibble <- function(dt, ...) {
  out <- tibble::new_tibble(.subset(dt, seq_along(dt)), nrow = nrow(dt))
  whep_carry_access(out, dt, ...)
}

.human_validate_years <- function(years) {
  if (is.null(years)) {
    return(invisible(NULL))
  }
  if (
    !is.numeric(years) ||
      any(!is.finite(years)) ||
      any(years != trunc(years))
  ) {
    cli::cli_abort("{.arg years} must be whole finite calendar years.")
  }
  invisible(NULL)
}

.human_check_finite_cols <- function(x, cols, input) {
  arg <- paste0("data$", input)
  present <- intersect(cols, names(x))
  bad <- purrr::keep(present, \(col) {
    v <- x[[col]]
    is.numeric(v) && any(is.nan(v) | is.infinite(v))
  })
  if (length(bad) > 0L) {
    cli::cli_abort(
      "{.field {bad}} in {.arg {arg}} must not contain {.val NaN} or
       non-finite values."
    )
  }
  invisible(NULL)
}

# Boundary-1 territorial key validation for year-less `cell_polity` and
# year-aware `cropland_ha` / `total_population`. Pure `polity_code` inputs are
# validated directly via `.ensure_polity_key()`; legacy `area_code` inputs are
# validated as whole numeric WHEP area codes before one-shot resolution via
# `.ensure_polity_key()`.
.human_validate_polity_input <- function(x, input) {
  orig <- x
  x <- .human_as_tibble(x)
  if (rlang::has_name(x, "area_code") && !rlang::has_name(x, "polity_code")) {
    codes <- x$area_code
    arg <- paste0("data$", input)
    if (!is.numeric(codes)) {
      bad <- utils::head(unique(as.character(codes[!is.na(codes)])), 5L)
      cli::cli_abort(
        c(
          "{.field area_code} in {.arg {arg}} must be a numeric WHEP area
           code.",
          x = "Got {.cls {class(codes)[1]}} ({.val {bad}})."
        ),
        class = .human_key_error_classes()
      )
    }
    if (
      any(
        is.nan(codes) |
          is.infinite(codes) |
          (!is.na(codes) &
            (codes != trunc(codes) | abs(codes) > .Machine$integer.max))
      )
    ) {
      cli::cli_abort(
        "{.field area_code} in {.arg {arg}} must be a finite whole number.",
        class = .human_key_error_classes()
      )
    }
    return(
      dplyr::mutate(x, area_code = as.integer(codes)) |>
        whep_carry_access(orig)
    )
  }
  .ensure_polity_key(x) |>
    whep_carry_access(orig)
}

.human_boundary_exit <- function(
  data,
  polity,
  cropland_in,
  population,
  basis = "total",
  years = NULL
) {
  had_polity <- rlang::has_name(data$cell_polity, "polity_code") ||
    rlang::has_name(data$cropland_ha, "polity_code")
  if (had_polity) {
    return(list(legacy = FALSE, map = NULL))
  }
  yrs <- sort(unique(as.integer(c(cropland_in$data$year, population$year))))
  pol_map <- if (rlang::has_name(polity, "area_code") && length(yrs) > 0L) {
    tidyr::crossing(
      area_code = unique(polity$area_code),
      year = yrs
    ) |>
      .nb_enter_polity(legacy = TRUE) |>
      purrr::pluck("map")
  }
  tot <- if (identical(basis, "total")) data[["total_population"]] else NULL
  tot_map <- if (
    is.data.frame(tot) &&
      rlang::has_name(tot, "area_code") &&
      !rlang::has_name(tot, "polity_code")
  ) {
    tot_tbl <- .human_as_tibble(tot) |>
      .human_filter_years(years) |>
      dplyr::distinct(.data$year, .data$area_code) |>
      dplyr::mutate(area_code = as.integer(.data$area_code))
    .nb_enter_polity(tot_tbl, legacy = TRUE)$map
  }
  map <- .nb_merge_polity_maps(cropland_in$map, pol_map, tot_map)
  list(legacy = !is.null(map), map = map)
}

.human_validate_year_input <- function(x, input, years) {
  x |>
    .human_validate_polity_input(input) |>
    .human_filter_years(years) |>
    .nb_enter_polity()
}

# The refusal's class, plus the name it carried before the term was renamed,
# so a handler written against the old name keeps working for one release.
.human_key_error_classes <- function() {
  c("whep_human_n_area_code_unresolved", "whep_urban_area_code_unresolved")
}

.human_filter_years <- function(x, years) {
  if (is.null(years)) {
    return(x)
  }
  dplyr::filter(x, .data$year %in% years)
}

# The population slot a basis reads is `total_population` or
# `urban_population`. Supplying only the OTHER one is refused: falling back
# to the basis's own reader would silently discard the population the caller
# built, and reading it anyway would apply one basis's rate to the other's
# population -- the mismatch this argument exists to prevent.
.human_check_population_slot <- function(data, basis) {
  own <- .human_population_slot(basis)
  other <- .human_population_slot(setdiff(c("urban", "total"), basis))
  if (!is.null(data[[own]]) || is.null(data[[other]])) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.arg population_basis} {.val {basis}} reads {.field data${own}},
       but only {.field data${other}} was supplied.",
      i = "Select the basis that population is on, or supply
           {.field data${own}}: a per-capita rate is only meaningful against
           a population on its own basis."
    ),
    class = "whep_human_n_population_basis_mismatch"
  )
}

.human_population_slot <- function(basis) {
  if (basis == "urban") "urban_population" else "total_population"
}

# Population per polycell-year (`lon`, `lat`, `polity_code`, `year`,
# `population`) on the selected basis.
#
# "urban": a per-CELL urban count, split across the polities holding the cell
# by `polity_frac` after joining the crosswalk. Simple one-polity crosswalks
# may omit polity_frac and retain the historical implicit value of 1.
# Population on a cell the crosswalk does not carry is dropped by that join.
#
# "total": already per POLYCELL, because build_total_population_grid() levels
# each polity to its own WPP total. Re-splitting it by polity_frac would
# blend two polities' levels on every border cell, so it is taken as it is,
# and a polycell the crosswalk does not carry is refused rather than dropped:
# it means the population and the crosswalk are keyed in different
# vocabularies, and its nitrogen would strand on a territory with no room.
.human_polycell_population <- function(basis, data, polity, years) {
  if (basis == "total") {
    return(.human_total_population(data, polity, years))
  }
  polity_orig <- polity
  polity <- .human_as_tibble(polity)
  if (!rlang::has_name(polity, "polity_frac")) {
    polity <- dplyr::mutate(polity, polity_frac = 1)
  }
  key_col <- if (rlang::has_name(polity, "polity_code")) {
    "polity_code"
  } else {
    "area_code"
  }
  pol_join <- dplyr::select(
    polity,
    "lon",
    "lat",
    dplyr::all_of(key_col),
    "polity_frac"
  )
  raw_upop <- data[["urban_population"]] %||%
    read_hyde_population(years = years, variable = "urban")
  .check_columns(
    raw_upop,
    c("lon", "lat", "year", "urban_pop"),
    "data$urban_population"
  )
  upop <- .human_as_tibble(raw_upop)
  .human_check_finite_cols(
    upop,
    c("lon", "lat", "year", "urban_pop"),
    "urban_population"
  )
  # `population` is still the split (mass-conserving) headcount consumers of
  # this table rely on. `urban_pop` and `polity_frac` also travel unmultiplied
  # alongside it, so .human_n_generated() can apply the rate in main's
  # original grouping -- urban_pop * rate * polity_frac, not
  # (urban_pop * polity_frac) * rate -- and reproduce main's floating-point
  # result bit for bit rather than a mathematically equal but
  # differently-rounded one.
  upop |>
    dplyr::select("lon", "lat", "year", "urban_pop") |>
    .human_filter_years(years) |>
    dplyr::inner_join(
      pol_join,
      by = c("lon", "lat"),
      na_matches = "never",
      relationship = "many-to-many"
    ) |>
    .nb_enter_polity() |>
    purrr::pluck("data") |>
    dplyr::mutate(
      population = as.numeric(.data$urban_pop) * as.numeric(.data$polity_frac)
    ) |>
    dplyr::select(
      "lon",
      "lat",
      "polity_code",
      "year",
      "population",
      "urban_pop",
      "polity_frac"
    ) |>
    whep_carry_access(raw_upop, polity_orig)
}

.human_total_population <- function(data, polity, years) {
  raw_tot <- data[["total_population"]] %||%
    build_total_population_grid(
      years = years,
      data = list(cell_polity = polity)
    )
  .check_columns(
    raw_tot,
    c("lon", "lat", "year", "population"),
    "data$total_population"
  )
  supplied <- .human_as_tibble(raw_tot)
  .human_check_finite_cols(
    supplied,
    c("lon", "lat", "year", "population"),
    "total_population"
  )
  out <- supplied |>
    .human_validate_year_input("total_population", years) |>
    purrr::pluck("data") |>
    dplyr::mutate(
      lon = as.numeric(.data$lon),
      lat = as.numeric(.data$lat)
    ) |>
    dplyr::select("lon", "lat", "polity_code", "year", "population") |>
    whep_carry_access(raw_tot, polity)
  polity_keyed <- .human_polity_for_check(polity, unique(out$year))
  .human_check_polycells_known(out, polity_keyed)
  out
}

# Resolve a legacy year-less `cell_polity` onto `polity_code` for the
# membership check against `population`. Native `polity_code` crosswalks pass
# through untouched.
.human_polity_for_check <- function(polity, ref_years) {
  if (rlang::has_name(polity, "polity_code")) {
    return(polity)
  }
  if (length(ref_years) == 0L) {
    return(dplyr::mutate(polity, polity_code = character(nrow(polity))))
  }
  tidyr::crossing(
    dplyr::select(polity, "lon", "lat", "area_code"),
    year = as.integer(unique(ref_years))
  ) |>
    .nb_enter_polity() |>
    purrr::pluck("data") |>
    dplyr::select("lon", "lat", "year", "polity_code")
}

# Every polycell of a supplied total population must exist in the crosswalk.
.human_check_polycells_known <- function(population, polity) {
  # The crosswalk has no year dimension unless a legacy area spanned a polity
  # handover across years; this membership test only decides whether to abort.
  orphan <- if (rlang::has_name(polity, "year")) {
    dplyr::anti_join(
      population,
      polity,
      by = c("lon", "lat", "polity_code", "year"),
      na_matches = "never"
    )
  } else {
    dplyr::anti_join(
      population,
      polity,
      by = c("lon", "lat", "polity_code"),
      na_matches = "never"
    )
  }
  if (nrow(orphan) == 0L) {
    return(invisible(NULL))
  }
  codes <- utils::head(unique(orphan$polity_code), 3)
  cli::cli_abort(
    c(
      "{nrow(orphan)} polycell-year{?s} of {.field data$total_population}
       ha{?s/ve} no row in {.field data$cell_polity}.",
      x = "{signif(sum(orphan$population, na.rm = TRUE), 6)} persons;
           {cli::qty(length(codes))}polit{?y/ies} include {.val {codes}}.",
      i = "Build it from the same crosswalk:
           {.code build_total_population_grid(data = list(cell_polity =
           <the same table>))}."
    ),
    class = .human_key_error_classes()
  )
}

# Human N generated per polycell-year: population x the per-capita rate on
# the same basis. The urban basis reproduces main's exact multiplication
# grouping, urban_pop * rate * polity_frac / 1000 -- the unsplit count times
# the rate times this row's own polity_frac -- not (population * rate), which
# would multiply the ALREADY-SPLIT `population` (urban_pop * polity_frac) by
# the rate: mathematically the same product, but grouped differently, so it
# rounds to a different last bit. The total basis has no main equivalent to
# match and never involves polity_frac at all (.human_total_population()
# takes the polycell total as it is, see its comment), so it keeps the
# simpler population * rate / 1000.
.human_n_generated <- function(population, basis) {
  rate <- .human_kgn_cap_series(unique(population$year), basis)
  joined <- dplyr::inner_join(
    population,
    rate,
    by = "year",
    na_matches = "never",
    relationship = "many-to-one"
  )
  out <- if (basis == "urban") {
    dplyr::mutate(
      joined,
      human_n_generated_t = .data$urban_pop *
        .data$human_kgn_cap *
        .data$polity_frac /
        1000
    )
  } else {
    dplyr::mutate(
      joined,
      human_n_generated_t = .data$population * .data$human_kgn_cap / 1000
    )
  }
  whep_carry_access(out, population)
}

# The benchmark table on each basis: kg N per URBAN inhabitant (HYDE's urban
# count, and World Bank urban population for 2018-2022) or per TOTAL
# inhabitant (UN WPP total, from 1950). See data-raw/build_human_kgn_cap.R.
.human_kgn_cap_table <- function(basis) {
  if (basis == "urban") {
    return(whep::human_kgn_cap_reference)
  }
  whep::human_kgn_cap_total_reference
}

# Interpolate the per-capita human-N rate to the requested years:
# fill_linear between the basis's benchmark years, held constant (carried
# forward AND backward, since the series has no data before its first
# benchmark year; see data-raw/build_human_kgn_cap.R for why) outside the
# benchmark range. Under "total" the backward carry is unreachable from
# WHEP's own population, which build_total_population_grid() refuses before
# 1950, the table's first year.
.human_kgn_cap_series <- function(years, basis) {
  table <- .human_kgn_cap_table(basis)
  req <- sort(unique(c(years, table$year[0L])))
  if (length(req) == 0L) {
    return(tibble::tibble(year = req, human_kgn_cap = numeric(0L)))
  }
  ok <- !is.na(table$human_kgn_cap)
  vals <- stats::approx(
    x = table$year[ok],
    y = table$human_kgn_cap[ok],
    xout = req,
    rule = 2
  )$y
  tibble::tibble(year = req, human_kgn_cap = vals)
}

# Every human-N-generating cell is a source: 100% of its human N is surplus
# needing placement (population and cropland-N-need do not coincide 1:1).
# No human carbon/VS stream is modelled, so surplus_c and surplus_vs are 0.
.human_source_cells <- function(generated) {
  generated |>
    dplyr::filter(
      is.finite(.data$lon),
      is.finite(.data$lat),
      !is.na(.data$year),
      .data$human_n_generated_t > 0
    ) |>
    dplyr::transmute(
      year = .data$year,
      territory = as.character(.data$polity_code),
      sub_territory = paste0(.data$lon, "_", .data$lat),
      surplus_n = .data$human_n_generated_t,
      surplus_c = 0,
      surplus_vs = 0
    )
}

# Every cell with cropland area is a possible sink: room_n is the simple
# EU-Nitrates fixed-ceiling proxy (170 kg N/ha, the same
# fixed_ceiling_kg_ha default as allocate_manure_to_land(), since Module C
# has no crop-N-demand table wired in yet).
.human_sink_cells <- function(cropland) {
  fixed_ceiling_kg_ha <- 170
  cropland |>
    dplyr::filter(
      is.finite(.data$lon),
      is.finite(.data$lat),
      !is.na(.data$year),
      .data$cropland_ha > 0
    ) |>
    dplyr::transmute(
      year = .data$year,
      territory = as.character(.data$polity_code),
      sub_territory = paste0(.data$lon, "_", .data$lat),
      room_n = fixed_ceiling_kg_ha / 1000 * .data$cropland_ha
    )
}

# Route only rows with a resolved territory through allocate_manure_transport(),
# which rejects NA territory keys. Cells with NA territory stay local residuals
# so unrelated unresolved cells never exchange nitrogen.
.human_transport_flows <- function(source_cells, sink_cells) {
  src <- .human_as_tibble(source_cells)
  snk <- .human_as_tibble(sink_cells)
  na_src_mask <- is.na(src$territory)
  valid_src <- src[!na_src_mask, , drop = FALSE]
  valid_snk <- snk[!is.na(snk$territory), , drop = FALSE]
  moved <- allocate_manure_transport(valid_src, valid_snk)
  if (!any(na_src_mask)) {
    return(whep_carry_access(moved, source_cells, sink_cells))
  }
  na_src <- src[na_src_mask, , drop = FALSE]
  dt <- data.table::setDT(list(
    year = na_src$year,
    territory = as.character(na_src$territory),
    sub_territory = as.character(na_src$sub_territory),
    applied_n = as.double(na_src$surplus_n),
    applied_c = as.double(na_src$surplus_c),
    applied_vs = as.double(na_src$surplus_vs)
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("year", "territory", "sub_territory"),
    .SDcols = c("applied_n", "applied_c", "applied_vs")
  ]
  na_res <- tibble::tibble(
    year = agg$year,
    territory = agg$territory,
    sub_territory = agg$sub_territory,
    applied_n = agg$applied_n,
    applied_c = agg$applied_c,
    applied_vs = agg$applied_vs,
    kind = rep("residual", nrow(agg)),
    method_transport = rep("room_weighted", nrow(agg))
  )
  dplyr::bind_rows(moved, na_res) |>
    whep_carry_access(source_cells, sink_cells)
}

# ---- Undelivered human N (whep#1171) ------------------------------------
#
# allocate_manure_transport() hands back, at the SOURCE cell, whatever a source
# could not send to its ring neighbours. On a source cell that has cropland the
# residual is simply applied there. On a source cell with NO cropland there is
# nothing to apply it to: build_n_inputs() spreads non-item nitrogen over its
# own cell's cropland, so such a row joins nothing and the balance aborts. On
# the 2010 global grid (default "total" basis) that is 13,198 cells and
# 47,365 t N, 0.700% of the 6.77 Mt of human N (urban basis: 1,985 cells,
# 38,425 t, 0.955%). Until #1171 the output carried it with nothing to tell
# it apart from nitrogen that had been placed.

# Tag every transport row with where it ended up: "transported" (delivered to a
# neighbour), "residual_local" (handed back to a source cell that has cropland,
# and fits there) or "undelivered" (handed back to a source cell with no
# cropland, or, under "room_cap", the part of a cropland cell's residual beyond
# its own room). `over_room` marks the second kind of undelivered row.
.human_route_residual <- function(flows, sink_cells, method_local) {
  flows_orig <- flows
  flows <- .human_as_tibble(flows)
  sink_cells <- .human_as_tibble(sink_cells)
  n <- nrow(flows)
  if (n == 0L) {
    flows$route <- character(0L)
    flows$over_room <- logical(0L)
    return(whep_carry_access(flows, flows_orig, sink_cells))
  }
  keys <- c("year", "territory", "sub_territory")
  if (nrow(sink_cells) == 0L) {
    room_dt <- NULL
    r_idx <- rep(NA_integer_, n)
  } else {
    s_dt <- data.table::setDT(.subset(sink_cells, c(keys, "room_n")))
    room_dt <- s_dt[, lapply(.SD, sum), by = keys, .SDcols = "room_n"]
    room_dt <- room_dt[!is.na(room_dt$room_n) & room_dt$room_n > 0]
    if (nrow(room_dt) == 0L) {
      room_dt <- NULL
      r_idx <- rep(NA_integer_, n)
    } else {
      f_dt <- data.table::setDT(.subset(flows, keys))
      r_idx <- room_dt[f_dt, on = keys, which = TRUE]
    }
  }
  has_crop <- !is.na(r_idx)
  is_trans <- !is.na(flows$kind) & flows$kind == "transported"
  flows$route <- data.table::fifelse(
    is_trans,
    "transported",
    data.table::fifelse(has_crop, "residual_local", "undelivered")
  )
  flows$over_room <- rep(FALSE, n)
  if (method_local == "uncapped") {
    return(whep_carry_access(flows, flows_orig, sink_cells))
  }
  .nbrp_cap_local_residual(flows, room_dt, r_idx, keys) |>
    whep_carry_access(flows_orig, sink_cells)
}

.nbrp_cap_local_residual <- function(routed, room_dt, r_idx, keys) {
  routed_orig <- routed
  routed <- .human_as_tibble(routed)
  is_local <- !is.na(routed$route) & routed$route == "residual_local"
  if (!any(is_local) || is.null(room_dt)) {
    return(whep_carry_access(routed, routed_orig))
  }
  loc_idx <- which(is_local & !is.na(r_idx))
  if (length(loc_idx) == 0L) {
    return(whep_carry_access(routed[!is_local, , drop = FALSE], routed_orig))
  }
  is_trans <- !is.na(routed$route) & routed$route == "transported"
  if (any(is_trans)) {
    tr_idx <- which(is_trans)
    tr_dt <- data.table::setDT(c(
      lapply(.subset(routed, keys), `[`, tr_idx),
      list(inflow_n = as.double(routed$applied_n[tr_idx]))
    ))
    inflow_dt <- tr_dt[, lapply(.SD, sum), by = keys, .SDcols = "inflow_n"]
    loc_key <- data.table::setDT(lapply(.subset(routed, keys), `[`, loc_idx))
    inf_idx <- inflow_dt[loc_key, on = keys, which = TRUE]
    inflow_n <- inflow_dt$inflow_n[inf_idx]
    inflow_n[is.na(inflow_n)] <- 0
  } else {
    inflow_n <- numeric(length(loc_idx))
  }
  room_n <- room_dt$room_n[r_idx[loc_idx]]
  room_left <- pmax(room_n - inflow_n, 0)
  app <- as.double(routed$applied_n[loc_idx])
  excess_raw <- pmax(app - room_left, 0)
  excess_n <- data.table::fifelse(
    excess_raw > .human_live_tol() * app,
    excess_raw,
    0
  )
  rem_app <- app - excess_n
  parts <- list(routed[!is_local, , drop = FALSE])
  keep_pos <- which(rem_app > 0)
  if (length(keep_pos) > 0L) {
    loc_kept <- routed[loc_idx[keep_pos], , drop = FALSE]
    loc_kept$applied_n <- rem_app[keep_pos]
    parts[[length(parts) + 1L]] <- loc_kept
  }
  exc_pos <- which(excess_n > 0)
  if (length(exc_pos) > 0L) {
    exc_rows <- routed[loc_idx[exc_pos], , drop = FALSE]
    exc_rows$applied_n <- excess_n[exc_pos]
    exc_rows$route <- rep("undelivered", length(exc_pos))
    exc_rows$over_room <- rep(TRUE, length(exc_pos))
    parts[[length(parts) + 1L]] <- exc_rows
  }
  out <- data.table::rbindlist(parts, use.names = TRUE)
  .human_dt_to_tibble(out, routed_orig)
}

# Apply `method_residual` to the "undelivered" rows. Every rule except "drop"
# conserves mass. "nearest" and "polity" move nitrogen only inside its own
# polity-year, as the transport step does, so an undelivered row in a
# polity-year with no cropland anywhere stays where it is, re-tagged
# "stranded" -- 70 cells and 2,145 t N at 2010 (total basis; Qatar, Iceland
# and Samoa). "nearest" also strands what a polity has no room left for; an
# over-room excess stranded that way stays on its own cropland cell (#1336).
.human_place_undelivered <- function(flows, sink_cells, method) {
  flows_orig <- flows
  sinks_orig <- sink_cells
  flows <- .human_as_tibble(flows)
  sink_cells <- .human_as_tibble(sink_cells)
  is_und <- !is.na(flows$route) & flows$route == "undelivered"
  kept <- flows[!is_und, , drop = FALSE]
  if (!any(is_und) || method == "drop") {
    return(whep_carry_access(kept, flows_orig, sinks_orig))
  }
  undelivered <- flows[is_und, , drop = FALSE]
  if (method == "keep") {
    out <- data.table::rbindlist(
      list(kept, .human_mark_stranded(undelivered)),
      use.names = TRUE
    )
    return(.human_dt_to_tibble(out, flows_orig, sinks_orig))
  }
  by <- c("year", "territory")
  keep_s <- !is.na(sink_cells$territory) &
    !is.na(sink_cells$room_n) &
    sink_cells$room_n > 0
  sink_pos <- sink_cells[keep_s, , drop = FALSE]
  if (nrow(sink_pos) == 0L) {
    is_reach <- rep(FALSE, nrow(undelivered))
  } else {
    s_by <- unique(data.table::setDT(.subset(sink_pos, by)), by = by)
    u_by <- data.table::setDT(.subset(undelivered, by))
    is_reach <- !is.na(undelivered$territory) &
      !is.na(s_by[u_by, on = by, which = TRUE])
  }
  reachable <- undelivered[is_reach, , drop = FALSE]
  stranded <- undelivered[!is_reach, , drop = FALSE]
  relocated <- if (method == "nearest") {
    .human_relocate_nearest(reachable, sink_pos, kept)
  } else {
    .human_relocate_polity(reachable, sink_pos)
  }
  out <- data.table::rbindlist(
    list(kept, relocated, .human_mark_stranded(stranded)),
    use.names = TRUE,
    fill = TRUE
  )
  .human_dt_to_tibble(out, flows_orig, sinks_orig)
}

.human_mark_stranded <- function(rows) {
  orig <- rows
  rows <- .human_as_tibble(rows)
  rows$route <- rep("stranded", nrow(rows))
  whep_carry_access(rows, orig)
}

# "nearest": the transport step's own rule, widened. Each undelivered cell
# offers its nitrogen to the same-polity cropland cells in its nearest ring
# that still has room, in proportion to that room, and an over-subscribed sink
# is filled only to its room -- exactly allocate_manure_transport()'s rule,
# with the ring radius growing one step at a time instead of stopping at 1.
# A sink's room is its room_n minus the human N already on it (transported
# there, or its own residual), so a sink the ring-1 pass filled takes nothing
# more. No distance cap and no transport coefficient is introduced: the
# radius grows until the nitrogen is placed or the polity has no room left.
# What is left then stays on its source cell, "stranded".
#
# Why room matters: without it, the whole load of a city lands on the one
# nearest cropland cell. On the 2010 urban basis that put 3,459 t N on 1,219 ha
# next to Jeddah (3,985 kg N/ha) and lifted the 99th percentile of human N per
# cropland hectare from 182 to 4,141 kg N/ha (measured in whep#1224).
.human_relocate_nearest <- function(undelivered, sink_cells, kept) {
  und_orig <- undelivered
  snk_orig <- sink_cells
  kpt_orig <- kept
  undelivered <- .human_as_tibble(undelivered)
  sink_cells <- .human_as_tibble(sink_cells)
  kept <- .human_as_tibble(kept)
  if (nrow(undelivered) == 0L) {
    return(whep_carry_access(
      .nbrp_empty_relocated(),
      und_orig,
      snk_orig,
      kpt_orig
    ))
  }
  sinks <- .human_sink_room(sink_cells, kept)
  pos_idx <- which(sinks$room_left > 0)
  if (length(pos_idx) == 0L) {
    return(whep_carry_access(
      .human_mark_stranded(undelivered),
      und_orig,
      snk_orig,
      kpt_orig
    ))
  }
  sinks_pos <- sinks[pos_idx, , drop = FALSE]
  n_src <- nrow(undelivered)
  n_snk <- nrow(sinks_pos)
  s_xy <- .parse_cell_id(undelivered$sub_territory)
  valid_src <- which(
    !is.na(undelivered$territory) &
      is.finite(s_xy$lon) &
      is.finite(s_xy$lat)
  )
  src_dt <- data.table::setDT(list(
    .source = valid_src,
    year = undelivered$year[valid_src],
    territory = undelivered$territory[valid_src],
    slon = s_xy$lon[valid_src],
    slat = s_xy$lat[valid_src]
  ))
  valid_snk <- which(
    !is.na(sinks_pos$territory) &
      is.finite(sinks_pos$lon) &
      is.finite(sinks_pos$lat)
  )
  snk_dt <- data.table::setDT(list(
    .sink = valid_snk,
    year = sinks_pos$year[valid_snk],
    territory = sinks_pos$territory[valid_snk],
    lon = sinks_pos$lon[valid_snk],
    lat = sinks_pos$lat[valid_snk]
  ))
  joined <- snk_dt[
    src_dt,
    on = c("year", "territory"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  rem_n <- as.double(undelivered$applied_n)
  rem_n0 <- rem_n
  room_left <- as.double(sinks_pos$room_left)
  room_left0 <- room_left
  tol <- .human_live_tol()
  placed_snk <- list()
  placed_app <- list()
  if (nrow(joined) > 0L) {
    pairs_dt <- data.table::setDT(list(
      src = joined[[".source"]],
      snk = joined[[".sink"]],
      ring = .human_ring_distance(
        joined$slon,
        joined$slat,
        joined$lon,
        joined$lat
      )
    ))
    pairs_dt <- pairs_dt[is.finite(pairs_dt$ring)]
    if (nrow(pairs_dt) > 0L) {
      data.table::setorderv(pairs_dt, c("src", "ring"))
    }
    k <- 0L
    while (nrow(pairs_dt) > 0L) {
      p_src <- pairs_dt$src
      p_snk <- pairs_dt$snk
      p_ring <- pairs_dt$ring
      first_src <- !duplicated(p_src)
      min_ring <- numeric(n_src)
      min_ring[p_src[first_src]] <- p_ring[first_src]
      act <- !is.na(p_ring) & p_ring == min_ring[p_src]
      if (!any(act)) {
        break
      }
      a_src <- p_src[act]
      a_snk <- p_snk[act]
      a_room <- room_left[a_snk]
      src_dt_r <- data.table::setDT(list(src = a_src, r = a_room))[,
        lapply(.SD, sum),
        by = "src",
        .SDcols = "r"
      ]
      src_room <- numeric(n_src)
      src_room[src_dt_r$src] <- src_dt_r$r
      denom_src <- src_room[a_src]
      offer <- dplyr::if_else(
        denom_src > 0,
        rem_n[a_src] * a_room / denom_src,
        0
      )
      snk_dt_o <- data.table::setDT(list(snk = a_snk, off = offer))[,
        lapply(.SD, sum),
        by = "snk",
        .SDcols = "off"
      ]
      snk_off <- numeric(n_snk)
      snk_off[snk_dt_o$snk] <- snk_dt_o$off
      denom_snk <- snk_off[a_snk]
      applied <- dplyr::if_else(
        denom_snk > 0,
        offer * pmin(1, a_room / denom_snk),
        0
      )
      if (!any(applied > 0, na.rm = TRUE)) {
        break
      }
      k <- k + 1L
      placed_snk[[k]] <- a_snk
      placed_app[[k]] <- applied
      sent_dt <- data.table::setDT(list(src = a_src, v = applied))[,
        lapply(.SD, sum),
        by = "src",
        .SDcols = "v"
      ]
      rem_n[sent_dt$src] <- pmax(rem_n[sent_dt$src] - sent_dt$v, 0)
      took_dt <- data.table::setDT(list(snk = a_snk, v = applied))[,
        lapply(.SD, sum),
        by = "snk",
        .SDcols = "v"
      ]
      room_left[took_dt$snk] <- pmax(room_left[took_dt$snk] - took_dt$v, 0)
      keep <- !is.na(rem_n[p_src]) &
        !is.na(room_left[p_snk]) &
        (rem_n[p_src] > tol * rem_n0[p_src]) &
        (room_left[p_snk] > tol * room_left0[p_snk])
      if (!any(keep)) {
        break
      }
      pairs_dt <- pairs_dt[keep]
    }
  }
  relocated <- if (length(placed_snk) > 0L) {
    all_snk <- unlist(placed_snk, use.names = FALSE)
    all_app <- unlist(placed_app, use.names = FALSE)
    p_dt <- data.table::setDT(list(
      year = sinks_pos$year[all_snk],
      territory = sinks_pos$territory[all_snk],
      sub_territory = sinks_pos$sub_territory[all_snk],
      applied_n = all_app
    ))
    agg <- p_dt[,
      lapply(.SD, sum),
      by = c("year", "territory", "sub_territory"),
      .SDcols = "applied_n"
    ]
    data.table::set(agg, j = "route", value = rep("relocated", nrow(agg)))
    .human_dt_to_tibble(agg, und_orig, snk_orig, kpt_orig)
  } else {
    whep_carry_access(.nbrp_empty_relocated(), und_orig, snk_orig, kpt_orig)
  }
  left_idx <- which(!is.na(rem_n) & rem_n > tol * rem_n0)
  if (length(left_idx) == 0L) {
    return(relocated)
  }
  left <- undelivered[left_idx, , drop = FALSE]
  left$applied_n <- rem_n[left_idx]
  out <- data.table::rbindlist(
    list(relocated, .human_mark_stranded(left)),
    use.names = TRUE,
    fill = TRUE
  )
  .human_dt_to_tibble(out, und_orig, snk_orig, kpt_orig)
}

.nbrp_empty_relocated <- function() {
  tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    applied_n = numeric(),
    route = character()
  )
}

# Room left on each cropland cell once the transport step has run.
.human_empty_sink_room <- function(year_proto) {
  tibble::tibble(
    .sink = integer(),
    year = year_proto,
    territory = character(),
    sub_territory = character(),
    lon = numeric(),
    lat = numeric(),
    room_left = numeric()
  )
}

.human_sink_room <- function(sink_cells, kept) {
  snk_orig <- sink_cells
  kpt_orig <- kept
  sink_cells <- .human_as_tibble(sink_cells)
  kept <- .human_as_tibble(kept)
  keys <- c("year", "territory", "sub_territory")
  if (nrow(sink_cells) == 0L) {
    return(whep_carry_access(
      .human_empty_sink_room(sink_cells$year[0L]),
      snk_orig,
      kpt_orig
    ))
  }
  keep_s <- !is.na(sink_cells$territory) &
    !is.na(sink_cells$room_n) &
    sink_cells$room_n > 0
  s_in <- sink_cells[keep_s, , drop = FALSE]
  if (nrow(s_in) == 0L) {
    return(whep_carry_access(
      .human_empty_sink_room(sink_cells$year[0L]),
      snk_orig,
      kpt_orig
    ))
  }
  s_dt <- data.table::setDT(.subset(s_in, c(keys, "room_n")))
  s_agg <- s_dt[, lapply(.SD, sum), by = keys, .SDcols = "room_n"]
  s_agg <- s_agg[s_agg$room_n > 0]
  if (nrow(s_agg) == 0L) {
    return(whep_carry_access(
      .human_empty_sink_room(sink_cells$year[0L]),
      snk_orig,
      kpt_orig
    ))
  }
  if (nrow(kept) > 0L) {
    k_dt <- data.table::setDT(.subset(kept, c(keys, "applied_n")))
    landed <- k_dt[, lapply(.SD, sum), by = keys, .SDcols = "applied_n"]
    s_key <- data.table::setDT(.subset(s_agg, keys))
    idx <- landed[s_key, on = keys, which = TRUE]
    landed_n <- landed$applied_n[idx]
    landed_n[is.na(landed_n)] <- 0
  } else {
    landed_n <- numeric(nrow(s_agg))
  }
  xy <- .parse_cell_id(s_agg$sub_territory)
  tibble::tibble(
    .sink = seq_len(nrow(s_agg)),
    year = s_agg$year,
    territory = s_agg$territory,
    sub_territory = s_agg$sub_territory,
    lon = xy$lon,
    lat = xy$lat,
    room_left = pmax(s_agg$room_n - landed_n, 0)
  ) |>
    whep_carry_access(snk_orig, kpt_orig)
}

.human_live_tol <- function() {
  1e-12
}

# Chebyshev distance in 0.5-degree grid steps, with longitude wrapped across
# the antimeridian: Chukotka's cells at 179.75 and -179.75 are one step apart,
# not 719.
.human_ring_distance <- function(lon1, lat1, lon2, lat2) {
  dlon <- abs(lon1 - lon2) %% 360
  dlon <- pmin(dlon, 360 - dlon)
  round(pmax(dlon, abs(lat1 - lat2)) / 0.5)
}

# "polity": the undelivered nitrogen of each polity-year is pooled and spread
# over all of that polity-year's cropland cells by room_n, i.e. by cropland
# area -- the rule build_n_inputs(method_unsupported = "reallocate") applies to
# the same rows further down the chain.
.human_relocate_polity <- function(undelivered, sink_cells) {
  und_orig <- undelivered
  snk_orig <- sink_cells
  undelivered <- .human_as_tibble(undelivered)
  sink_cells <- .human_as_tibble(sink_cells)
  und_in <- undelivered[!is.na(undelivered$territory), , drop = FALSE]
  keep_s <- !is.na(sink_cells$territory) &
    !is.na(sink_cells$room_n) &
    sink_cells$room_n > 0
  snk_in <- sink_cells[keep_s, , drop = FALSE]
  if (nrow(und_in) == 0L || nrow(snk_in) == 0L) {
    return(whep_carry_access(.nbrp_empty_relocated(), und_orig, snk_orig))
  }
  by <- c("year", "territory")
  u_dt <- data.table::setDT(.subset(und_in, c(by, "applied_n")))
  u_agg <- u_dt[, lapply(.SD, base::sum), by = by, .SDcols = "applied_n"]
  s_dt <- data.table::setDT(.subset(
    snk_in,
    c(by, "sub_territory", "room_n")
  ))
  u_key <- data.table::setDT(.subset(u_agg, by))
  s_key <- data.table::setDT(.subset(s_dt, by))
  idx <- u_key[s_key, on = by, which = TRUE]
  keep <- !is.na(idx)
  if (!any(keep)) {
    return(whep_carry_access(.nbrp_empty_relocated(), und_orig, snk_orig))
  }
  sub <- s_dt[keep]
  data.table::set(sub, j = "pool_n", value = u_agg$applied_n[idx[keep]])
  sub[, ("room_tot") := lapply(.SD, base::sum), by = by, .SDcols = "room_n"]
  data.table::set(
    sub,
    j = "applied_n",
    value = dplyr::if_else(
      sub$room_tot > 0,
      sub$pool_n * sub$room_n / sub$room_tot,
      0
    )
  )
  .human_relocated_rows(sub) |>
    whep_carry_access(und_orig, snk_orig)
}

.human_relocated_rows <- function(x) {
  dt <- data.table::setDT(.subset(
    x,
    c("year", "territory", "sub_territory", "applied_n")
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("year", "territory", "sub_territory"),
    .SDcols = "applied_n"
  ]
  data.table::set(agg, j = "route", value = rep("relocated", nrow(agg)))
  .human_dt_to_tibble(agg, x)
}

# One row per year: how much human N the transport step could not deliver to
# any cropland, and what `method_residual` did with it. Attached to the output
# as the "human_n_undelivered" attribute, and reported.
.human_undelivered_summary <- function(flows, placed, methods) {
  flows_orig <- flows
  placed_orig <- placed
  flows <- .human_as_tibble(flows)
  placed <- .human_as_tibble(placed)
  f_app <- as.double(flows$applied_n)
  p_app <- as.double(placed$applied_n)
  is_und <- !is.na(flows$route) & flows$route == "undelivered"
  is_over <- is_und & !is.na(flows$over_room) & flows$over_room
  f_dt <- data.table::setDT(list(
    year = flows$year,
    human_n_t = f_app,
    n_cells = as.integer(is_und),
    undelivered_t = data.table::fifelse(is_und, f_app, 0),
    over_room_t = data.table::fifelse(is_over, f_app, 0)
  ))
  totals <- f_dt[,
    lapply(.SD, base::sum),
    by = "year",
    .SDcols = c("human_n_t", "n_cells", "undelivered_t", "over_room_t")
  ]
  is_rel <- !is.na(placed$route) & placed$route == "relocated"
  is_str <- !is.na(placed$route) & placed$route == "stranded"
  p_dt <- data.table::setDT(list(
    year = placed$year,
    relocated_t = data.table::fifelse(is_rel, p_app, 0),
    stranded_t = data.table::fifelse(is_str, p_app, 0)
  ))
  outcome <- p_dt[,
    lapply(.SD, base::sum),
    by = "year",
    .SDcols = c("relocated_t", "stranded_t")
  ]
  ord <- order(totals$year)
  totals <- totals[ord]
  o_idx <- match(totals$year, outcome$year)
  reloc <- outcome$relocated_t[o_idx]
  reloc[is.na(reloc)] <- 0
  strand <- outcome$stranded_t[o_idx]
  strand[is.na(strand)] <- 0
  n_yr <- nrow(totals)
  raw_drop <- pmax(totals$undelivered_t - reloc - strand, 0)
  dropped <- if (methods$residual == "drop") {
    raw_drop
  } else {
    dplyr::if_else(raw_drop <= 1e-9 * totals$undelivered_t, 0, raw_drop)
  }
  und_share <- dplyr::if_else(
    totals$human_n_t > 0,
    totals$undelivered_t / totals$human_n_t,
    0
  )
  summary <- tibble::tibble(
    year = totals$year,
    human_n_t = totals$human_n_t,
    n_cells = totals$n_cells,
    undelivered_t = totals$undelivered_t,
    over_room_t = totals$over_room_t,
    relocated_t = reloc,
    stranded_t = strand,
    dropped_t = dropped,
    undelivered_share = und_share,
    method_human_residual = rep(methods$residual, n_yr),
    method_human_local_residual = rep(methods$local_residual, n_yr)
  ) |>
    whep_carry_access(flows_orig, placed_orig)
  .human_report_undelivered(summary, methods$residual)
  summary
}

# A message when every undelivered tonne was relocated; a warning when any of
# it was dropped or is left stranded: on a cell with no cropland the nitrogen
# balance cannot place it (build_n_inputs()'s `method_unsupported` decides
# what happens next), and on a cell with cropland it lands above the ceiling.
.human_report_undelivered <- function(summary, method) {
  n_cells <- sum(summary$n_cells)
  if (is.na(n_cells) || n_cells == 0L) {
    return(invisible(NULL))
  }
  undelivered <- signif(sum(summary$undelivered_t), 6)
  total_n <- sum(summary$human_n_t)
  share <- if (total_n > 0) signif(100 * undelivered / total_n, 3) else 0
  over_room <- signif(sum(summary$over_room_t), 6)
  msg <- c(
    "{cli::qty(n_cells)}{n_cells} human-N source cell-year{?s} could not
     place {undelivered} t N on cropland room ({share}% of human N).",
    i = "{.arg method_residual} = {.val {method}}: relocated
         {signif(sum(summary$relocated_t), 6)} t, left stranded on its own
         cell {signif(sum(summary$stranded_t), 6)} t, dropped
         {signif(sum(summary$dropped_t), 6)} t.",
    i = "Per-year totals: {.code attr(x, \"human_n_undelivered\")}."
  )
  if (isTRUE(over_room > 0)) {
    msg <- append(
      msg,
      c(
        i = "{over_room} t of it is the excess of a cell's own residual over
             the room of its cropland; the rest sits on cells with no
             cropland."
      ),
      after = 1L
    )
  }
  if (isTRUE(sum(summary$dropped_t) + sum(summary$stranded_t) > 0)) {
    cli::cli_warn(msg, class = "whep_human_n_undelivered")
  } else {
    cli::cli_inform(msg, class = "whep_human_n_undelivered")
  }
  invisible(NULL)
}

# Parse sub_territory back to lon/lat, aggregate transported, residual and
# relocated flows to the final schema, and stamp the methods. The two
# component columns say how much of a cell's `human_n_t` reached it through
# the residual rule (`human_n_relocated_t`) and how much is undelivered N no
# rule could place (`human_n_stranded_t`): on a cell with no cropland, or above
# the room of the cell's own cropland.
.human_finalise <- function(flows, basis, methods) {
  flows_orig <- flows
  flows <- .human_as_tibble(flows)
  coords <- .parse_cell_id(flows$sub_territory)
  app <- as.double(flows$applied_n)
  rt <- flows$route
  is_rel <- !is.na(rt) & rt == "relocated"
  is_str <- !is.na(rt) & rt == "stranded"
  dt <- data.table::setDT(list(
    lon = coords$lon,
    lat = coords$lat,
    polity_code = as.character(flows$territory),
    year = flows$year,
    human_n_t = app,
    human_n_relocated_t = data.table::fifelse(is_rel, app, 0),
    human_n_stranded_t = data.table::fifelse(is_str, app, 0)
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "polity_code", "year"),
    .SDcols = c("human_n_t", "human_n_relocated_t", "human_n_stranded_t")
  ]
  stamps <- .human_basis_stamps(basis)
  n_out <- nrow(agg)
  tibble::tibble(
    lon = agg$lon,
    lat = agg$lat,
    polity_code = agg$polity_code,
    year = agg$year,
    human_n_t = agg$human_n_t,
    human_n_relocated_t = agg$human_n_relocated_t,
    human_n_stranded_t = agg$human_n_stranded_t,
    method_human = rep("calibration_rate|room_weighted", n_out),
    method_human_population = rep(stamps$method_human_population, n_out),
    method_human_kgn_cap = rep(stamps$method_human_kgn_cap, n_out),
    method_human_residual = rep(methods$residual, n_out),
    method_human_local_residual = rep(methods$local_residual, n_out)
  ) |>
    whep_carry_access(flows_orig)
}

# The two provenance stamps a basis writes: which population the load was
# generated from, and the denominator of the per-capita rate applied to it.
# They always travel together, so a table cannot claim one without the other.
.human_basis_stamps <- function(basis) {
  if (basis == "urban") {
    return(list(
      method_human_population = "urban_population",
      method_human_kgn_cap = "kg_n_per_urban_inhabitant"
    ))
  }
  list(
    method_human_population = "total_population",
    method_human_kgn_cap = "kg_n_per_total_inhabitant"
  )
}

# ---- The former "urban" names, accepted for one release -------------------
#
# The term used to be keyed "urban" in build_n_inputs()'s `fert_type`, "Urban"
# in the loss cascade's Title-case vocabulary, and `method_urban_*` in the
# provenance columns. An `n_inputs` table or a driver table built before the
# rename still carries those keys, and a key the renamed code does not know is
# not an error it would raise: the pivot would give the old key its own column
# outside every sum, and the loss filter would skip it, so the nitrogen would
# leave the balance silently. They are translated instead, with a warning.

# `fert_type` with every former key replaced by its new one, warning once
# when any was found.
.human_legacy_fert_type <- function(fert_type) {
  if (is.factor(fert_type)) {
    fert_type <- as.character(fert_type)
  }
  renamed <- c(urban = "human", Urban = "Human")
  legacy <- fert_type %in% names(renamed)
  if (!any(legacy)) {
    return(fert_type)
  }
  found <- unique(fert_type[legacy])
  cli::cli_warn(
    c(
      "{.field fert_type} {.val {found}} is deprecated; the term is now
       {.val {unname(renamed[found])}}.",
      i = "It is read as the renamed term. Rebuild the table to stop this
           warning."
    ),
    class = c("whep_urban_fert_type_deprecated", "lifecycle_warning_deprecated")
  )
  fert_type[legacy] <- unname(renamed[fert_type[legacy]])
  fert_type
}

# An `n_inputs` table with the former `fert_type` and `method_urban_*` names
# renamed. A table that carries both the old and the new stamp is refused:
# which one describes the rows is not recoverable.
.human_upgrade_legacy_inputs <- function(n_inputs) {
  orig <- n_inputs
  n_inputs <- .human_as_tibble(n_inputs)
  old <- c(
    method_human_population = "method_urban_population",
    method_human_kgn_cap = "method_urban_kgn_cap"
  )
  both <- old[names(old) %in% names(n_inputs) & old %in% names(n_inputs)]
  if (length(both) > 0L) {
    cli::cli_abort(c(
      "{.arg n_inputs} carries both {.field {both}} and
       {.field {names(both)}}.",
      i = "{.field {both}} is the former name of {.field {names(both)}};
           keep one."
    ))
  }
  if (rlang::has_name(n_inputs, "fert_type")) {
    n_inputs$fert_type <- .human_legacy_fert_type(n_inputs$fert_type)
  }
  n_inputs |>
    dplyr::rename(dplyr::any_of(old)) |>
    .human_fill_legacy_stamps() |>
    whep_carry_access(orig)
}

# main never recorded a population-basis stamp at all -- it had only one
# basis, so `method_human_population` / `method_human_kgn_cap` (and their
# former `method_urban_*` spelling) do not exist in a table it built. Add the
# two columns when the table lacks them entirely, and fill them on every
# "human" (formerly "urban") row that is still unstamped -- missing column or
# NA -- with `urban_population` / `kg_n_per_urban_inhabitant`, the only basis
# main ever produced. A row that already carries a stamp (a table built after
# this branch) is left untouched.
.human_fill_legacy_stamps <- function(n_inputs) {
  orig <- n_inputs
  n_inputs <- .human_as_tibble(n_inputs)
  if (!rlang::has_name(n_inputs, "fert_type")) {
    return(whep_carry_access(n_inputs, orig))
  }
  if (!rlang::has_name(n_inputs, "method_human_population")) {
    n_inputs$method_human_population <- rep(NA_character_, nrow(n_inputs))
  }
  if (!rlang::has_name(n_inputs, "method_human_kgn_cap")) {
    n_inputs$method_human_kgn_cap <- rep(NA_character_, nrow(n_inputs))
  }
  human <- !is.na(n_inputs$fert_type) & n_inputs$fert_type == "human"
  dplyr::mutate(
    n_inputs,
    method_human_population = dplyr::if_else(
      human & is.na(.data$method_human_population),
      "urban_population",
      as.character(.data$method_human_population)
    ),
    method_human_kgn_cap = dplyr::if_else(
      human & is.na(.data$method_human_kgn_cap),
      "kg_n_per_urban_inhabitant",
      as.character(.data$method_human_kgn_cap)
    )
  ) |>
    whep_carry_access(orig)
}

# The driver tables build_nitrogen_balance() joins on the Title-case
# `fert_type`, with the former key renamed.
.human_upgrade_legacy_drivers <- function(data) {
  slots <- intersect(
    c("n_balance_drivers", "n_balance_leaching_drivers"),
    names(data)
  )
  data[slots] <- purrr::map(data[slots], .human_upgrade_fert_column)
  data
}

.human_upgrade_fert_column <- function(table) {
  if (is.null(table) || !rlang::has_name(table, "fert_type")) {
    return(table)
  }
  orig <- table
  table <- .human_as_tibble(table)
  table$fert_type <- .human_legacy_fert_type(table$fert_type)
  whep_carry_access(table, orig)
}

# Toy fixture for a runnable example (one cell, one polity, one year).
.example_human_n <- function(
  basis = "total",
  methods = list(residual = "nearest", local_residual = "room_cap")
) {
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~human_n_t, ~method_human,
    -0.25, -0.25, "ESP-1800-2025", 2020L, 4.5,        "calibration_rate|room_weighted"
  ) |>
    dplyr::mutate(
      human_n_relocated_t = 0,
      human_n_stranded_t = 0,
      .after = "human_n_t"
    ) |>
    dplyr::mutate(
      !!!.human_basis_stamps(basis),
      method_human_residual = methods$residual,
      method_human_local_residual = methods$local_residual
    ) |>
    .add_reporting_polity_columns()
}
