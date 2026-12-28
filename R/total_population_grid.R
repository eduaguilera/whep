# Gridded TOTAL population: UN WPP country totals downscaled to WHEP's
# 0.5-degree polycells by HYDE's total-population (`popc`) pattern.
#
# This is the population basis build_human_n() uses under
# `population_basis = "total"`, its default.
#
# THE METHOD. For a requested year y and a polycell (c, p) -- cell c and
# historical polity p (`polity_code`):
#
#   population of (c, p) in y  =  WPP total of p in y  x  share of (c, p) in y
#
# where the share of (c, p) is the polycell's share of polity p's HYDE `popc`
# count (the cell's count split across the polities holding it by
# `polity_frac`), linearly interpolated in y between the two nearest HYDE
# snapshots and HELD at the last snapshot past it. Legacy callers passing
# numeric `area_code` are resolved once at Boundary 1 via `.ensure_polity_key()`
# and re-attached on exit; all internal share interpolation and level scaling
# run natively on `(polity_code, year)`.
#
# WHY THE SHARE IS INTERPOLATED AND NOT THE COUNT. WPP sets the LEVEL (annual,
# the 2024 revision WHEP already uses elsewhere); HYDE sets only the SHAPE,
# where inside a polity the people are, which moves slowly enough for a
# decadal snapshot to stand in for the years between. Interpolating HYDE's
# count instead would import HYDE's own country totals and discard the annual
# WPP level. A share cannot leak a level: the shares of a polity sum to 1 at
# every snapshot, a convex combination of two partitions is a partition, so
# each polity's polycells sum back to exactly its WPP total. That identity is
# what the tests assert.
#
# WHY THE OUTPUT STAYS POLYCELL-RESOLVED. Summing the result to cells and
# letting build_human_n() re-split each cell by `polity_frac` would keep the
# global total but blend two polities' WPP/HYDE ratios on every border cell,
# so no polity's cells would sum to its own WPP total any more. Keeping
# `polity_code` on the rows, and having build_human_n() take them as they are,
# keeps the per-polity identity through to the nitrogen. Global totals are
# identical either way.
#
# WHAT IS REFUSED, NOT GUESSED (fail closed):
#   * a year before the first HYDE snapshot -- no bracket to interpolate from;
#   * a year the WPP table carries no row for -- WPP 2024 starts in 1950;
#   * a `popc` member missing from a snapshot archive (.read_hyde_year()).
#
# WHAT IS REPORTED, NOT DROPPED. Mass that cannot be placed stays visible in
# the `coverage` attribute and in a warning: WPP totals with no HYDE pattern
# (`unplaced`), HYDE population in a polity WPP does not carry
# (`unmatched_hyde`), and interpolated share sums that left 1 and were
# renormalised (`share_gaps`; a polity present at only one bracketing
# snapshot). Held years are announced.

#' Build gridded total population from UN WPP and HYDE.
#'
#' @description
#' Downscales UN World Population Prospects 2024 country totals
#' ([read_wpp_population()], `by = "total"`) to WHEP's 0.5-degree polycells by
#' HYDE's total-population (`popc`) pattern. Each polycell's share of its
#' country's HYDE population is linearly interpolated between the two nearest
#' HYDE snapshots (decadal before 2001, annual 2001-2017 in the HYDE 3.x
#' baseline release) and held at the last snapshot for later years, and WPP
#' sets the level. So every country's cells sum to exactly its WPP total in
#' every year.
#'
#' This is the population [build_human_n()] reads under its default
#' `population_basis = "total"`, where it is paired with the per-capita rate
#' [human_kgn_cap_total_reference], whose denominator is its calibration WPP
#' total population, so the level and the rate share one basis.
#'
#' @details
#' Shares and WPP totals are matched natively on `(polity_code, year)`. Legacy
#' callers passing `area_code`-keyed inputs are resolved once at Boundary 1 via
#' `.ensure_polity_key()` and retain their `area_code` column on exit. When a
#' year-aware `cell_polity` carries a historical union (such as the USSR,
#' Czechoslovakia, Yugoslavia, or Belgium-Luxembourg) while UN WPP reports its
#' present-day successor countries separately, each unmatched WPP polity whose
#' lineage resolves to an active container in `cell_polity` is first downscaled
#' over its own present-day territory cells (from `data$modern_cell_polity` or
#' [read_polycell_support()], falling back to union-level HYDE shares when no
#' modern support is available) and then relabelled onto the target year's
#' `cell_polity` code. This conserves every successor's WPP total inside its own
#' territory while keeping the output keyed strictly on `cell_polity`. A polity
#' with a WPP total but no HYDE population, and one with HYDE population but no
#' WPP total, are each reported in a warning and in the `coverage` attribute
#' rather than dropped silently.
#'
#' The `coverage` attribute is a list recording what the numbers are:
#' `population_basis` (`"total"`), `pop_source`, `uncovered_polities`,
#' `level_source`, `pattern_variable` (`"popc"`), the `exact`, `interpolated`
#' and `held` years with `held_at`, the snapshots used, the per-year `plan`,
#' `by_year_coverage`, `source_transition` (when a `"historical_panel"` run
#' crosses the 1949-1950 source seam), and the `unplaced`, `unmatched_hyde`,
#' `share_gaps` and `lineage_placed` tables.
#'
#' @param years Integer vector of calendar years. Required. A year before the
#'   first HYDE snapshot, or one the selected national population table does
#'   not carry (WPP 2024 starts in 1950; [read_population()] starts in 1850),
#'   aborts with class `whep_total_population_uncovered`.
#' @inheritParams build_water_balance
#' @param hyde_dir Directory holding the HYDE `"{year}AD_pop.zip"` archives,
#'   whose file names set the available snapshot years. Defaults to
#'   `Sys.getenv("WHEP_HYDE_DIR")`. Ignored when `data$hyde` is supplied.
#' @param data Named list of inputs: `cell_polity` (required; `lon`, `lat`,
#'   `polity_code` or legacy `area_code`, optional `polity_frac`), `wpp`
#'   (optional; `year`, `polity_code` or legacy `area_code`, `population`,
#'   bypassing [read_wpp_population()]), `population` (optional; `year`,
#'   `polity_code` or legacy `area_code`, `population`, bypassing
#'   [read_population()] for years before 1950 when
#'   `pop_source = "historical_panel"`), `hyde` (optional; `lon`, `lat`,
#'   `year`, `popc` on the 0.5-degree grid, bypassing the HYDE archives; its
#'   years are the snapshot years) and `modern_cell_polity` (optional; modern
#'   polycell support -- either flat `lon`, `lat`, `polity_code`/`area_code`,
#'   optional `polity_frac`, or an interval [read_polycell_support()] table --
#'   used to place present-day WPP successors inside their own cells before
#'   relabelling onto historical unions in `cell_polity`).
#' @param pop_source National population level source: `"wpp"` (default, UN
#'   WPP 2024 from 1950 onward; aborts with `whep_total_population_uncovered`
#'   for years before 1950) or `"historical_panel"` (opt-in; uses
#'   [read_population()] or `data$population` for years before 1950 and UN WPP
#'   for 1950 onward, keeping 1950+ values identical to `"wpp"` and stamping
#'   `method_population` per row).
#' @param uncovered_polities How to handle polities present in the national
#'   level without HYDE cells (`unplaced`) or in HYDE without a national level
#'   (`unmatched_hyde`, including the 1949-1950 polity-coverage step under
#'   `pop_source = "historical_panel"`): `"warn"` (default, warn and record in
#'   `coverage`) or `"abort"` (abort with class
#'   `whep_total_population_uncovered_polities`).
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `polity_code` (or `area_code` for legacy
#'   callers), `year`, `population` (persons), and `method_population`
#'   (`"wpp"` or `"historical_panel"`), one row per populated polycell-year,
#'   plus the polity columns below, and the `coverage` attribute described in
#'   Details.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_total_population_grid(example = TRUE)
build_total_population_grid <- function(
  years = NULL,
  polity_validity = c("keep", "flag", "drop"),
  hyde_dir = NULL,
  data = list(),
  pop_source = c("wpp", "historical_panel"),
  uncovered_polities = c("warn", "abort"),
  example = FALSE
) {
  polity_validity <- rlang::arg_match(polity_validity)
  pop_source <- rlang::arg_match(pop_source)
  uncovered_polities <- rlang::arg_match(uncovered_polities)
  if (isTRUE(example)) {
    return(.resolve_polity_validity(
      .example_total_population_grid(),
      polity_validity
    ))
  }
  years <- .tp_check_years(years)
  polity_prep <- .tp_prepare_polity(data$cell_polity, years)
  snapshots <- .tp_snapshot_years(data$hyde, hyde_dir)
  plan <- .tp_share_plan(years, snapshots)
  level_prep <- .tp_level_table(data, years, pop_source)
  wpp <- level_prep$level
  grids <- .tp_all_snapshot_grids(plan, data$hyde, hyde_dir)
  shares <- .tp_shares_from_grids(grids, polity_prep$polity)
  interpolated <- .tp_interpolate_shares(plan, shares) |>
    .tp_relabel_handover_polities(polity_prep$relabel_map)
  direct <- .tp_apply_level(interpolated$shares, wpp)
  union_map <- .tp_resolve_union_targets(wpp, polity_prep, years)
  union_res <- .tp_place_unions(
    union_map,
    grids,
    plan,
    interpolated,
    polity_prep,
    data,
    years
  )
  placed <- .tp_merge_placed(direct, union_res)
  interpolated$gaps <- .tp_merge_gaps(interpolated$gaps, union_res)
  coverage <- .tp_coverage(
    plan,
    snapshots,
    placed,
    interpolated,
    pop_source = pop_source,
    uncovered_polities = uncovered_polities,
    level = wpp,
    year_method = level_prep$year_method
  )
  .tp_report(coverage)
  out <- placed$rows |>
    .tp_attach_method(level_prep$year_method) |>
    .nb_exit_polity(polity_prep$entered)
  if (isTRUE(polity_prep$entered$legacy)) {
    out <- dplyr::arrange(
      out,
      .data$year,
      .data$lon,
      .data$lat,
      .data$area_code
    )
  }
  out <- out |>
    .resolve_polity_validity(polity_validity) |>
    tibble::as_tibble() |>
    whep_carry_access(
      data$cell_polity,
      data$wpp,
      data$population,
      data$hyde,
      data$modern_cell_polity,
      level_prep$sources,
      grids,
      union_res$modern_support
    )
  attr(out, "coverage") <- coverage
  out
}

# ---- Private helpers: inputs --------------------------------------------

.tp_check_years <- function(years) {
  if (is.null(years) || length(years) == 0L) {
    cli::cli_abort(c(
      "{.arg years} must be specified.",
      i = "Each HYDE snapshot is a real ~30 MB archive; pass the calendar
           year(s) you need explicitly."
    ))
  }
  if (
    !is.numeric(years) ||
      anyNA(years) ||
      any(!is.finite(years)) ||
      any(abs(years) > .Machine$integer.max) ||
      any(years != trunc(years))
  ) {
    cli::cli_abort("{.arg years} must be whole calendar years.")
  }
  sort(unique(as.integer(years)))
}

# Boundary-1 normalisation of `data$cell_polity` onto native `polity_code`,
# with `polity_frac` defaulting to 1 as build_human_n() defaults it. Pure
# `polity_code` inputs pass straight through; legacy `area_code` inputs resolve
# once across `years` via `.ensure_polity_key()`.
.tp_prepare_polity <- function(cell_polity, years) {
  polity <- .wb_require_input(cell_polity, "cell_polity", character(0))
  if (!rlang::has_name(polity, "polity_frac")) {
    polity <- dplyr::mutate(polity, polity_frac = 1)
  }
  if (
    rlang::has_name(polity, "area_code") &&
      !rlang::has_name(polity, "polity_code")
  ) {
    polity <- .human_validate_polity_input(polity, "cell_polity")
    codes <- polity$area_code
    if (anyNA(codes)) {
      cli::cli_abort(c(
        "{.field area_code} in {.arg data$cell_polity} holds
         {sum(is.na(codes))} missing value{?s}.",
        i = "A polycell keyed on NA joins no WPP total."
      ))
    }
    yr_ent <- tidyr::expand_grid(area_code = unique(codes), year = years) |>
      .nb_enter_polity(legacy = TRUE)
    yr_map <- yr_ent$map
    ref_idx <- !duplicated(yr_map$area_code)
    ref_areas <- yr_map$area_code[ref_idx]
    ref_pols <- yr_map$polity_code[ref_idx]
    yr_map$ref_polity <- ref_pols[match(yr_map$area_code, ref_areas)]
    relabel <- if (any(yr_map$polity_code != yr_map$ref_polity, na.rm = TRUE)) {
      dplyr::select(yr_map, "year", "ref_polity", "polity_code")
    }
    return(list(
      polity = dplyr::transmute(
        polity,
        lon = as.numeric(.data$lon),
        lat = as.numeric(.data$lat),
        polity_code = as.character(ref_pols[match(codes, ref_areas)]),
        polity_frac = as.numeric(.data$polity_frac)
      ),
      relabel_map = relabel,
      entered = yr_ent
    ))
  }
  polity <- .ensure_polity_key(polity)
  if (anyNA(polity$polity_code)) {
    cli::cli_abort(c(
      "{.field polity_code} in {.arg data$cell_polity} holds
       {sum(is.na(polity$polity_code))} missing value{?s}.",
      i = "A polycell keyed on NA joins no WPP total."
    ))
  }
  list(
    polity = dplyr::transmute(
      polity,
      lon = as.numeric(.data$lon),
      lat = as.numeric(.data$lat),
      polity_code = as.character(.data$polity_code),
      polity_frac = as.numeric(.data$polity_frac)
    ),
    relabel_map = NULL,
    entered = list(legacy = FALSE, map = NULL)
  )
}

.tp_relabel_handover_polities <- function(interpolated, relabel_map) {
  if (is.null(relabel_map)) {
    return(interpolated)
  }
  list(
    shares = .tp_remap_handover_tbl(interpolated$shares, relabel_map),
    gaps = .tp_remap_handover_tbl(interpolated$gaps, relabel_map)
  )
}

.tp_remap_handover_tbl <- function(df, relabel_map) {
  df |>
    dplyr::rename(ref_polity = "polity_code") |>
    dplyr::left_join(relabel_map, by = c("year", "ref_polity")) |>
    dplyr::select(-"ref_polity")
}

# Which snapshots exist is MEASURED, never assumed from HYDE's documented
# cadence: it changes across the archive (centennial, decadal, annual), and the
# file set is what decides what can be bracketed.
.tp_snapshot_years <- function(hyde, hyde_dir) {
  if (!is.null(hyde)) {
    .check_columns(hyde, c("lon", "lat", "year", "popc"), "data$hyde")
    snaps <- sort(unique(as.integer(hyde$year)))
    if (length(snaps) == 0L) {
      cli::cli_abort(
        c(
          "{.arg data$hyde} contains no HYDE snapshot years.",
          i = "Supply at least one row with a non-missing {.field year}."
        ),
        class = "whep_total_population_uncovered"
      )
    }
    return(snaps)
  }
  dir <- .resolve_hyde_dir(hyde_dir)
  files <- list.files(dir, pattern = "^[0-9]+AD_pop\\.zip$")
  if (length(files) == 0L) {
    cli::cli_abort(
      "No HYDE {.file {{year}}AD_pop.zip} archives in {.file {dir}}."
    )
  }
  sort(as.integer(sub("AD_pop\\.zip$", "", files)))
}

# One requested year per row, and the snapshots it is built from:
#   exact        -- the year is a snapshot (weight 0, lower == upper);
#   interpolated -- bracketed; the weight is the year's distance from the
#                   lower snapshot over the bracket's width;
#   held         -- past the last snapshot; both ends are that snapshot.
# A year before the first snapshot has no bracket and is refused before any
# archive is opened.
.tp_share_plan <- function(years, snapshots) {
  snapshots <- sort(unique(as.integer(snapshots[!is.na(snapshots)])))
  if (length(snapshots) == 0L) {
    cli::cli_abort(
      c(
        "No HYDE snapshots are available to build a share plan.",
        i = "Supply at least one HYDE snapshot year."
      ),
      class = "whep_total_population_uncovered"
    )
  }
  first <- snapshots[[1L]]
  before <- years[years < first]
  if (length(before) > 0L) {
    cli::cli_abort(
      c(
        "{cli::qty(length(before))}Year{?s} {.val {before}} lie{?s/} before
         the first HYDE snapshot ({first}).",
        i = "There is no bracket to interpolate the population pattern from,
             and extrapolating one backwards is a reconstruction, not an
             interpolation."
      ),
      class = "whep_total_population_uncovered"
    )
  }
  last <- snapshots[[length(snapshots)]]
  lower <- purrr::map_int(years, \(y) max(snapshots[snapshots <= y]))
  upper <- purrr::map_int(
    years,
    \(y) if (y > last) last else min(snapshots[snapshots >= y])
  )
  tibble::tibble(
    year = years,
    lower = lower,
    upper = upper,
    weight = dplyr::if_else(
      upper == lower,
      0,
      (years - lower) / (upper - lower)
    ),
    status = dplyr::case_when(
      years %in% snapshots ~ "exact",
      years > last ~ "held",
      .default = "interpolated"
    )
  )
}

.tp_wpp_first_year <- function() {
  1950L
}

# Build the national population level table for `years` under `pop_source` and
# record the per-year provenance stamp (`"wpp"` or `"historical_panel"`).
.tp_level_table <- function(data, years, pop_source) {
  if (identical(pop_source, "wpp")) {
    wpp_raw <- data$wpp %||% read_wpp_population(years = years, by = "total")
    wpp <- .tp_wpp_level(wpp_raw, years)
    return(list(
      level = wpp,
      year_method = tibble::tibble(
        year = as.integer(years),
        method_population = "wpp"
      ),
      sources = list(wpp_raw)
    ))
  }
  wpp_start <- .tp_wpp_first_year()
  pre_years <- years[years < wpp_start]
  wpp_years <- years[years >= wpp_start]
  parts <- list()
  hist_raw <- NULL
  wpp_raw <- NULL
  if (length(pre_years) > 0L) {
    hist_raw <- data$population %||% read_population(years = pre_years)
    parts$hist <- .tp_hist_level(hist_raw, pre_years)
  }
  if (length(wpp_years) > 0L) {
    wpp_raw <- data$wpp %||%
      read_wpp_population(years = wpp_years, by = "total")
    parts$wpp <- .tp_wpp_level(wpp_raw, wpp_years)
  }
  list(
    level = dplyr::bind_rows(parts),
    year_method = tibble::tibble(
      year = as.integer(years),
      method_population = dplyr::if_else(
        years < wpp_start,
        "historical_panel",
        "wpp"
      )
    ),
    sources = list(hist_raw, wpp_raw)
  )
}

# The WPP level, one row per year and polity. A requested year with no WPP row
# has no total to place and is refused rather than extrapolated.
.tp_wpp_level <- function(wpp, years) {
  .check_columns(wpp, c("year", "population"), "data$wpp")
  level <- .ensure_polity_key(wpp) |>
    dplyr::filter(.data$year %in% years) |>
    dplyr::summarise(
      wpp_population = sum(.data$population),
      .by = c("year", "polity_code")
    ) |>
    dplyr::mutate(year = as.integer(.data$year))
  missing <- setdiff(years, level$year)
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "The WPP table carries no row for {cli::qty(length(missing))}
         year{?s} {.val {missing}}.",
        i = "WPP 2024 starts in 1950; a year outside it has no country total
             to place, and extrapolating one is a reconstruction."
      ),
      class = "whep_total_population_uncovered"
    )
  }
  level
}

# Pre-1950 national population level from read_population() or data$population.
.tp_hist_level <- function(population, years) {
  .check_columns(population, c("year", "population"), "data$population")
  level <- .ensure_polity_key(population, year_col = "year") |>
    dplyr::filter(.data$year %in% years) |>
    dplyr::summarise(
      wpp_population = sum(.data$population),
      .by = c("year", "polity_code")
    ) |>
    dplyr::mutate(year = as.integer(.data$year))
  missing <- setdiff(years, level$year)
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "The historical population table carries no row for
         {cli::qty(length(missing))}year{?s} {.val {missing}}.",
        i = "{.fn read_population} starts in 1850; a year outside it has no
             country total to place."
      ),
      class = "whep_total_population_uncovered"
    )
  }
  level
}

.tp_attach_method <- function(rows, year_method) {
  dplyr::left_join(rows, year_method, by = "year")
}

# ---- Private helpers: shares --------------------------------------------

.tp_all_snapshot_grids <- function(plan, hyde, hyde_dir) {
  needed <- sort(unique(c(plan$lower, plan$upper)))
  dir <- if (is.null(hyde)) .resolve_hyde_dir(hyde_dir) else NULL
  needed |>
    purrr::map(\(snapshot) .tp_snapshot_grid(snapshot, hyde, dir)) |>
    rlang::set_names(needed)
}

.tp_shares_from_grids <- function(grids, polity) {
  purrr::map(grids, \(grid) .tp_snapshot_shares(grid, polity))
}

# One snapshot's `popc` on the 0.5-degree grid, from the injected table or
# from the archive through read_hyde_population()'s own parse and block sum.
.tp_snapshot_grid <- function(snapshot, hyde, dir) {
  if (!is.null(hyde)) {
    return(
      hyde |>
        dplyr::filter(.data$year == snapshot) |>
        dplyr::transmute(
          lon = as.numeric(.data$lon),
          lat = as.numeric(.data$lat),
          year = as.integer(.data$year),
          pop = as.numeric(.data$popc)
        )
    )
  }
  raw_grid <- .read_hyde_year(snapshot, dir, variable = "popc")
  raw_grid |>
    tibble::as_tibble() |>
    dplyr::transmute(
      .data$lon,
      .data$lat,
      year = as.integer(.data$year),
      .data$pop
    ) |>
    whep_carry_access(raw_grid)
}

# Each polycell's share of its polity's HYDE population at one snapshot. A
# cell's count is split across the polities holding it by `polity_frac`, the
# same split build_human_n() applies. A polity whose whole count is zero has no
# pattern (0/0) and is left for the level step to report as unplaced. The grid
# is one snapshot, and the groups carry its `year` so each share is visibly
# that snapshot's; the year is dropped on the way out because the interpolation
# step pairs two snapshots by their plan row, not by year.
.tp_snapshot_shares <- function(grid, polity) {
  if (nrow(grid) == 0L || nrow(polity) == 0L) {
    return(tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      share = numeric(0L)
    ))
  }
  pol_dt <- data.table::data.table(
    lon = polity$lon,
    lat = polity$lat,
    polity_code = polity$polity_code,
    polity_frac = polity$polity_frac
  )
  grid_dt <- data.table::data.table(
    lon = grid$lon,
    lat = grid$lat,
    year = grid$year,
    pop = grid$pop
  )
  joined <- grid_dt[
    pol_dt,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (nrow(joined) == 0L) {
    return(tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      share = numeric(0L)
    ))
  }
  pop_raw <- joined[["pop"]]
  frac_raw <- joined[["polity_frac"]]
  ok_raw <- is.finite(pop_raw) &
    pop_raw > 0 &
    is.finite(frac_raw) &
    frac_raw > 0
  if (!any(ok_raw)) {
    return(tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      share = numeric(0L)
    ))
  }
  if (!all(ok_raw)) {
    joined <- joined[ok_raw]
  }
  pop_wt <- joined[["pop"]] * joined[["polity_frac"]]
  ok_wt <- is.finite(pop_wt) & pop_wt > 0
  if (!any(ok_wt)) {
    return(tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      share = numeric(0L)
    ))
  }
  if (!all(ok_wt)) {
    joined <- joined[ok_wt]
    pop_wt <- pop_wt[ok_wt]
  }
  data.table::set(joined, j = "pop", value = pop_wt)
  cell_cols <- c("lon", "lat", "polity_code", "year")
  if (anyDuplicated(joined, by = cell_cols) > 0L) {
    joined <- joined[,
      lapply(.SD, sum),
      by = c("lon", "lat", "polity_code", "year"),
      .SDcols = "pop"
    ]
  }
  joined[, "polity_total" := sum(pop), by = c("polity_code", "year")]
  keep <- is.finite(joined[["polity_total"]]) &
    joined[["polity_total"]] > 0 &
    is.finite(joined[["pop"]]) &
    joined[["pop"]] > 0
  if (!any(keep)) {
    return(tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      share = numeric(0L)
    ))
  }
  sub_dt <- joined[keep]
  tibble::new_tibble(
    list(
      lon = sub_dt[["lon"]],
      lat = sub_dt[["lat"]],
      polity_code = sub_dt[["polity_code"]],
      share = sub_dt[["pop"]] / sub_dt[["polity_total"]]
    ),
    nrow = nrow(sub_dt)
  )
}

# Every requested year's shares, from the two snapshot tables its plan row
# names, then renormalised per polity-year. The full join with zero fill keeps
# a polycell present at only one end. A polity present at only one bracketing
# snapshot sums to its weight rather than to 1; that is renormalised and
# reported, never silently rescaled.
.tp_interpolate_shares <- function(plan, shares) {
  n_plan <- nrow(plan)
  if (n_plan == 0L) {
    return(list(
      shares = tibble::tibble(
        lon = numeric(0L),
        lat = numeric(0L),
        polity_code = character(0L),
        year = integer(0L),
        share = numeric(0L)
      ),
      gaps = tibble::tibble(
        year = integer(0L),
        polity_code = character(0L),
        share_sum = numeric(0L)
      )
    ))
  }
  # Cache bracket joins per distinct (lower, upper) snapshot pair so decades
  # sharing one bracket join once rather than once per calendar year.
  bracket_cache <- new.env(hash = TRUE, parent = emptyenv())
  parts <- vector("list", n_plan)
  for (i in seq_len(n_plan)) {
    yr <- plan$year[[i]]
    lo <- plan$lower[[i]]
    hi <- plan$upper[[i]]
    wt <- plan$weight[[i]]
    if (lo == hi) {
      s_lo <- shares[[as.character(lo)]]
      sh <- s_lo$share
      ok <- !is.na(sh) & sh > 0
      parts[[i]] <- data.table::data.table(
        lon = s_lo$lon[ok],
        lat = s_lo$lat[ok],
        polity_code = s_lo$polity_code[ok],
        year = rep(as.integer(yr), sum(ok)),
        share = sh[ok]
      )
    } else {
      bkey <- paste0(lo, "_", hi)
      joined <- get0(bkey, envir = bracket_cache)
      if (is.null(joined)) {
        s_lo <- shares[[as.character(lo)]]
        s_hi <- shares[[as.character(hi)]]
        dt_lo <- data.table::data.table(
          lon = s_lo$lon,
          lat = s_lo$lat,
          polity_code = s_lo$polity_code,
          year = rep(as.integer(lo), nrow(s_lo)),
          share_lo = s_lo$share
        )
        dt_hi <- data.table::data.table(
          lon = s_hi$lon,
          lat = s_hi$lat,
          polity_code = s_hi$polity_code,
          year = rep(as.integer(lo), nrow(s_hi)),
          share_hi = s_hi$share
        )
        joined <- merge(
          dt_lo,
          dt_hi,
          by = c("lon", "lat", "polity_code", "year"),
          all = TRUE,
          sort = FALSE
        )
        data.table::set(
          joined,
          j = "share_lo",
          value = data.table::fcoalesce(joined[["share_lo"]], 0)
        )
        data.table::set(
          joined,
          j = "share_hi",
          value = data.table::fcoalesce(joined[["share_hi"]], 0)
        )
        assign(bkey, joined, envir = bracket_cache)
      }
      sh <- (1 - wt) * joined[["share_lo"]] + wt * joined[["share_hi"]]
      ok <- !is.na(sh) & sh > 0
      parts[[i]] <- data.table::data.table(
        lon = joined[["lon"]][ok],
        lat = joined[["lat"]][ok],
        polity_code = joined[["polity_code"]][ok],
        year = rep(as.integer(yr), sum(ok)),
        share = sh[ok]
      )
    }
  }
  raw <- data.table::rbindlist(parts, use.names = FALSE)
  if (nrow(raw) == 0L) {
    return(list(
      shares = tibble::tibble(
        lon = numeric(0L),
        lat = numeric(0L),
        polity_code = character(0L),
        year = integer(0L),
        share = numeric(0L)
      ),
      gaps = tibble::tibble(
        year = integer(0L),
        polity_code = character(0L),
        share_sum = numeric(0L)
      )
    ))
  }
  raw[, "share_sum" := sum(share), by = c("year", "polity_code")]
  gap_mask <- abs(raw[["share_sum"]] - 1) > 1e-9
  gaps <- if (any(gap_mask)) {
    g_dt <- unique(
      raw[gap_mask, c("year", "polity_code", "share_sum"), with = FALSE]
    )
    tibble::new_tibble(as.list(g_dt), nrow = nrow(g_dt))
  } else {
    tibble::tibble(
      year = integer(0L),
      polity_code = character(0L),
      share_sum = numeric(0L)
    )
  }
  list(
    shares = tibble::new_tibble(
      list(
        lon = raw[["lon"]],
        lat = raw[["lat"]],
        polity_code = raw[["polity_code"]],
        year = raw[["year"]],
        share = raw[["share"]] / raw[["share_sum"]]
      ),
      nrow = nrow(raw)
    ),
    gaps = gaps
  )
}

# ---- Private helpers: historical union placement (#1818) ----------------

.tp_polities_table <- function() {
  cols <- as.list(whep::polities)
  is_geom <- purrr::map_lgl(cols, \(col) inherits(col, "sfc")) |
    names(cols) %in% attr(whep::polities, "sf_column")
  tibble::as_tibble(cols[!is_geom])
}

.tp_carried_polities <- function(polity_prep, years) {
  if (!is.null(polity_prep$relabel_map)) {
    return(dplyr::distinct(
      polity_prep$relabel_map,
      .data$year,
      .data$polity_code
    ))
  }
  tidyr::expand_grid(
    year = as.integer(years),
    polity_code = unique(polity_prep$polity$polity_code)
  )
}

# Resolve WPP `(year, polity_code)` rows missing from `cell_polity` onto the
# historical container polity that `cell_polity` carries that year via
# `.lineage_walk()` (predecessor, aggregate, routed-part, or sibling-interval
# edges). Returns NULL when no unmatched WPP polity resolves to `cell_polity`.
.tp_resolve_union_targets <- function(wpp, polity_prep, years) {
  carried <- .tp_carried_polities(polity_prep, years)
  missing_wpp <- wpp |>
    dplyr::filter(.data$wpp_population > 0) |>
    dplyr::anti_join(carried, by = c("year", "polity_code"))
  if (nrow(missing_wpp) == 0L || nrow(carried) == 0L) {
    return(NULL)
  }
  support <- carried |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      start_year = as.integer(.data$year),
      end_year = as.integer(.data$year) + 1L
    )
  pairs <- missing_wpp |>
    dplyr::transmute(
      pair_id = dplyr::row_number(),
      area_code = NA_integer_,
      year = as.integer(.data$year),
      code = .data$polity_code
    )
  walked <- .lineage_walk(pairs, support, .tp_polities_table())
  resolved <- dplyr::bind_cols(
    dplyr::transmute(
      missing_wpp,
      year = as.integer(.data$year),
      wpp_polity_code = .data$polity_code,
      wpp_population = .data$wpp_population
    ),
    dplyr::transmute(
      walked,
      target_polity_code = .data$lineage_polity_code
    )
  ) |>
    dplyr::filter(!is.na(.data$target_polity_code))
  if (nrow(resolved) == 0L) {
    return(NULL)
  }
  resolved
}

.tp_empty_lineage_placed <- function() {
  tibble::tibble(
    year = integer(0L),
    wpp_polity_code = character(0L),
    target_polity_code = character(0L),
    wpp_population = numeric(0L),
    placement_method = character(0L)
  )
}

.tp_empty_union_result <- function() {
  list(
    rows = tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      year = integer(0L),
      population = numeric(0L)
    ),
    lineage_placed = .tp_empty_lineage_placed(),
    gaps = tibble::tibble(
      year = integer(0L),
      polity_code = character(0L),
      share_sum = numeric(0L)
    )
  )
}

# Resolve modern support for Option 2 placement. Offline synthetic calls that
# inject national population (`data$wpp` or `data$population`) and `data$hyde`
# without `data$modern_cell_polity` do not touch pins or the network and fall
# back cleanly to union-level shares.
.tp_read_modern_support <- function(data) {
  if (rlang::has_name(data, "modern_cell_polity")) {
    return(data$modern_cell_polity)
  }
  if (
    (!is.null(data$wpp) || !is.null(data$population)) && !is.null(data$hyde)
  ) {
    return(NULL)
  }
  tryCatch(read_polycell_support(), error = \(e) NULL)
}

.tp_single_successor <- function(code, pol_tbl) {
  succ <- pol_tbl$successor[match(code, pol_tbl$polity_code)]
  if (is.na(succ) || !nzchar(succ)) {
    return(NA_character_)
  }
  parts <- stringr::str_trim(stringr::str_split(succ, ";")[[1]])
  parts <- parts[nzchar(parts)]
  if (length(parts) == 1L) parts else NA_character_
}

.tp_map_modern_one <- function(pc, avail, end_yrs, pol_tbl, rpe) {
  if (pc %in% avail) {
    return(pc)
  }
  cur <- pc
  depth <- 0L
  while (depth < 4L) {
    nxt <- .tp_single_successor(cur, pol_tbl)
    if (is.na(nxt) || nxt == cur) {
      break
    }
    if (nxt %in% avail) {
      return(nxt)
    }
    cur <- nxt
    depth <- depth + 1L
  }
  rp <- rpe$container_code[rpe$member_code == pc]
  rp <- rp[rp %in% avail]
  if (length(rp) > 0L) {
    if (!is.null(end_yrs)) {
      return(rp[which.max(end_yrs[match(rp, avail)])])
    }
    return(rp[[length(rp)]])
  }
  NA_character_
}

.tp_map_modern_codes <- function(wpp_codes, avail, end_yrs, pol_tbl) {
  rpe <- .routed_part_edges()
  mapped <- purrr::map_chr(
    wpp_codes,
    \(pc) .tp_map_modern_one(pc, avail, end_yrs, pol_tbl, rpe)
  )
  tibble::tibble(wpp_polity_code = wpp_codes, support_code = mapped) |>
    dplyr::filter(!is.na(.data$support_code))
}

.tp_expand_code_map <- function(key_vec, from_codes, to_codes) {
  by_code <- split(seq_along(key_vec), as.character(key_vec))
  row_idx <- by_code[as.character(from_codes)]
  list(
    idx = unlist(row_idx, use.names = FALSE) %||% integer(0L),
    code = rep(as.character(to_codes), lengths(row_idx))
  )
}

.tp_modern_from_intervals <- function(raw, wpp_codes, pol_tbl) {
  end_by_pol <- tapply(
    as.integer(raw$end_year),
    as.character(raw$polity_code),
    max
  )
  if (length(end_by_pol) == 0L) {
    return(NULL)
  }
  avail <- names(end_by_pol)
  ref_yrs <- as.integer(end_by_pol) - 1L
  lut <- .tp_map_modern_codes(wpp_codes, avail, ref_yrs, pol_tbl)
  if (nrow(lut) == 0L) {
    return(NULL)
  }
  lut$year <- ref_yrs[match(lut$support_code, avail)]
  unique(lut$year) |>
    purrr::map(\(ry) .tp_modern_slice_year(raw, lut, ry)) |>
    dplyr::bind_rows()
}

.tp_modern_slice_year <- function(raw, lut, slice_year) {
  grp <- lut[lut$year == slice_year, , drop = FALSE]
  yr_i <- as.integer(slice_year)
  in_yr <- raw$start_year <= yr_i & raw$end_year > yr_i
  if (!any(in_yr)) {
    return(NULL)
  }
  ps_dt <- data.table::data.table(
    lon = raw$lon[in_yr],
    lat = raw$lat[in_yr],
    polity_code = as.character(raw$polity_code[in_yr]),
    land_area_ha = as.numeric(raw$land_area_ha[in_yr]),
    year = rep(yr_i, sum(in_yr))
  )
  sup_codes <- grp$support_code
  t_mask <- ps_dt[["polity_code"]] %in% sup_codes & ps_dt[["land_area_ha"]] > 0
  if (!any(t_mask)) {
    return(NULL)
  }
  touched <- unique(ps_dt[t_mask, c("lon", "lat"), with = FALSE])
  sub_dt <- ps_dt[touched, on = c("lon", "lat"), nomatch = NULL]
  agg <- sub_dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "polity_code", "year"),
    .SDcols = "land_area_ha"
  ]
  agg[, "denom" := sum(land_area_ha), by = c("lon", "lat", "year")]
  keep <- agg[["polity_code"]] %in%
    sup_codes &
    agg[["land_area_ha"]] > 0 &
    agg[["denom"]] > 0
  agg <- agg[keep]
  if (nrow(agg) == 0L) {
    return(NULL)
  }
  data.table::set(
    agg,
    j = "polity_frac",
    value = agg[["land_area_ha"]] / agg[["denom"]]
  )
  grp_dt <- data.table::data.table(
    year = as.integer(grp$year),
    wpp_polity_code = as.character(grp$wpp_polity_code),
    polity_code = as.character(grp$support_code)
  )
  res <- agg[
    grp_dt,
    on = c("year", "polity_code"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  tibble::new_tibble(
    list(
      lon = as.numeric(res[["lon"]]),
      lat = as.numeric(res[["lat"]]),
      wpp_polity_code = as.character(res[["wpp_polity_code"]]),
      polity_frac = as.numeric(res[["polity_frac"]])
    ),
    nrow = nrow(res)
  )
}

.tp_modern_from_flat <- function(raw, wpp_codes, years, pol_tbl) {
  flat <- tibble::as_tibble(raw)
  if (!rlang::has_name(flat, "polity_frac")) {
    flat <- dplyr::mutate(flat, polity_frac = 1)
  }
  if (
    rlang::has_name(flat, "area_code") &&
      !rlang::has_name(flat, "polity_code")
  ) {
    area_lut <- tibble::tibble(
      area_code = unique(flat$area_code),
      year = as.integer(max(years))
    ) |>
      .ensure_polity_key()
    flat$polity_code <- area_lut$polity_code[match(
      flat$area_code,
      area_lut$area_code
    )]
  } else {
    flat <- .ensure_polity_key(flat)
  }
  flat <- dplyr::filter(flat, !is.na(.data$polity_code))
  lut <- .tp_map_modern_codes(
    wpp_codes,
    unique(flat$polity_code),
    NULL,
    pol_tbl
  )
  if (nrow(lut) == 0L) {
    return(NULL)
  }
  flat <- flat[flat$polity_code %in% lut$support_code, , drop = FALSE]
  expanded <- .tp_expand_code_map(
    flat$polity_code,
    lut$support_code,
    lut$wpp_polity_code
  )
  tibble::tibble(
    lon = as.numeric(flat$lon[expanded$idx]),
    lat = as.numeric(flat$lat[expanded$idx]),
    wpp_polity_code = expanded$code,
    polity_frac = as.numeric(flat$polity_frac[expanded$idx])
  )
}

.tp_modern_cells <- function(union_map, raw, years) {
  if (is.null(raw) || nrow(raw) == 0L) {
    return(NULL)
  }
  wpp_codes <- unique(union_map$wpp_polity_code)
  pol_tbl <- .tp_polities_table()
  is_interval <- all(rlang::has_name(
    raw,
    c("start_year", "end_year", "land_area_ha", "polity_code")
  ))
  if (is_interval) {
    return(.tp_modern_from_intervals(raw, wpp_codes, pol_tbl))
  }
  .tp_modern_from_flat(raw, wpp_codes, years, pol_tbl)
}

.tp_target_cells <- function(polity_prep, union_map) {
  if (is.null(polity_prep$relabel_map)) {
    targets <- unique(union_map$target_polity_code)
    sub <- polity_prep$polity[
      polity_prep$polity$polity_code %in% targets,
      ,
      drop = FALSE
    ]
    return(
      tibble::tibble(
        lon = sub$lon,
        lat = sub$lat,
        target_polity_code = sub$polity_code
      ) |>
        dplyr::distinct(.data$lon, .data$lat, .data$target_polity_code)
    )
  }
  target_years <- dplyr::distinct(
    union_map,
    .data$year,
    polity_code = .data$target_polity_code
  )
  rel <- polity_prep$relabel_map |>
    dplyr::semi_join(target_years, by = c("year", "polity_code"))
  rel_pairs <- tibble::tibble(
    ref_polity = rel$ref_polity,
    target_polity_code = rel$polity_code
  ) |>
    dplyr::distinct(.data$ref_polity, .data$target_polity_code)
  sub <- polity_prep$polity[
    polity_prep$polity$polity_code %in% rel_pairs$ref_polity,
    ,
    drop = FALSE
  ]
  expanded <- .tp_expand_code_map(
    sub$polity_code,
    rel_pairs$ref_polity,
    rel_pairs$target_polity_code
  )
  tibble::tibble(
    lon = sub$lon[expanded$idx],
    lat = sub$lat[expanded$idx],
    target_polity_code = expanded$code
  ) |>
    dplyr::distinct(.data$lon, .data$lat, .data$target_polity_code)
}

.tp_place_modern_unions <- function(
  union_map,
  modern_cells,
  grids,
  plan,
  polity_prep
) {
  if (is.null(modern_cells) || nrow(modern_cells) == 0L) {
    return(.tp_empty_union_result())
  }
  pair_id <- paste(
    union_map$wpp_polity_code,
    union_map$target_polity_code,
    sep = "\x1f"
  )
  pair_years <- dplyr::mutate(
    union_map,
    pair_key = as.character(match(pair_id, unique(pair_id)))
  )
  pairs <- dplyr::distinct(
    pair_years,
    .data$wpp_polity_code,
    .data$target_polity_code,
    .data$pair_key
  )
  target_cells <- .tp_target_cells(polity_prep, union_map)
  restricted <- modern_cells |>
    dplyr::inner_join(
      pairs,
      by = "wpp_polity_code",
      relationship = "many-to-many"
    ) |>
    dplyr::semi_join(target_cells, by = c("lon", "lat", "target_polity_code"))
  if (nrow(restricted) == 0L) {
    return(.tp_empty_union_result())
  }
  mod_polity <- dplyr::transmute(
    restricted,
    .data$lon,
    .data$lat,
    polity_code = .data$pair_key,
    .data$polity_frac
  )
  mod_shares <- .tp_shares_from_grids(grids, mod_polity)
  mod_interp <- .tp_interpolate_shares(plan, shares = mod_shares)
  joined <- mod_interp$shares |>
    dplyr::inner_join(
      pair_years,
      by = c("year", "polity_code" = "pair_key")
    ) |>
    dplyr::mutate(population = .data$wpp_population * .data$share) |>
    dplyr::filter(.data$population > 0)
  rows <- dplyr::transmute(
    joined,
    .data$lon,
    .data$lat,
    polity_code = .data$target_polity_code,
    .data$year,
    .data$population
  )
  lineage_placed <- joined |>
    dplyr::distinct(
      .data$year,
      .data$wpp_polity_code,
      .data$target_polity_code,
      .data$wpp_population
    ) |>
    dplyr::mutate(placement_method = "modern_territory")
  gaps <- mod_interp$gaps |>
    dplyr::inner_join(
      pair_years,
      by = c("year", "polity_code" = "pair_key")
    ) |>
    dplyr::semi_join(
      lineage_placed,
      by = c("year", "wpp_polity_code", "target_polity_code")
    ) |>
    dplyr::transmute(
      .data$year,
      polity_code = .data$wpp_polity_code,
      .data$share_sum
    )
  list(rows = rows, lineage_placed = lineage_placed, gaps = gaps)
}

.tp_place_union_fallback <- function(remaining, interpolated) {
  if (nrow(remaining) == 0L) {
    return(.tp_empty_union_result())
  }
  joined <- interpolated$shares |>
    dplyr::inner_join(
      remaining,
      by = c("year", "polity_code" = "target_polity_code"),
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(population = .data$wpp_population * .data$share) |>
    dplyr::filter(.data$population > 0)
  rows <- dplyr::transmute(
    joined,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$year,
    .data$population
  )
  lineage_placed <- joined |>
    dplyr::distinct(
      .data$year,
      .data$wpp_polity_code,
      target_polity_code = .data$polity_code,
      .data$wpp_population
    ) |>
    dplyr::mutate(placement_method = "union_pool")
  list(
    rows = rows,
    lineage_placed = lineage_placed,
    gaps = .tp_empty_union_result()$gaps
  )
}

.tp_place_unions <- function(
  union_map,
  grids,
  plan,
  interpolated,
  polity_prep,
  data,
  years
) {
  if (is.null(union_map) || nrow(union_map) == 0L) {
    return(NULL)
  }
  modern_raw <- .tp_read_modern_support(data)
  modern_cells <- .tp_modern_cells(union_map, modern_raw, years)
  modern_res <- .tp_place_modern_unions(
    union_map,
    modern_cells,
    grids,
    plan,
    polity_prep
  )
  remaining <- dplyr::anti_join(
    union_map,
    modern_res$lineage_placed,
    by = c("year", "wpp_polity_code")
  )
  fallback_res <- .tp_place_union_fallback(remaining, interpolated)
  list(
    rows = dplyr::bind_rows(modern_res$rows, fallback_res$rows),
    lineage_placed = dplyr::bind_rows(
      modern_res$lineage_placed,
      fallback_res$lineage_placed
    ) |>
      dplyr::arrange(.data$year, .data$wpp_polity_code),
    gaps = modern_res$gaps,
    modern_support = modern_raw
  )
}

.tp_merge_placed <- function(direct, union_res) {
  if (is.null(union_res) || nrow(union_res$rows) == 0L) {
    direct$lineage_placed <- .tp_empty_lineage_placed()
    return(direct)
  }
  u_dt <- data.table::as.data.table(union_res$rows)
  d_dt <- data.table::as.data.table(direct$rows)
  affected <- unique(u_dt[, c("year", "polity_code"), with = FALSE])
  untouched <- d_dt[!affected, on = c("year", "polity_code")]
  d_touched <- d_dt[affected, on = c("year", "polity_code"), nomatch = NULL]
  touched <- data.table::rbindlist(
    list(d_touched, u_dt),
    use.names = TRUE
  )[,
    lapply(.SD, sum),
    by = c("lon", "lat", "polity_code", "year"),
    .SDcols = "population"
  ]
  touched <- touched[touched[["population"]] > 0]
  cols <- c("lon", "lat", "polity_code", "year", "population")
  rows_dt <- data.table::rbindlist(
    list(untouched[, cols, with = FALSE], touched[, cols, with = FALSE]),
    use.names = TRUE
  )
  data.table::setorderv(rows_dt, c("year", "lon", "lat", "polity_code"))
  rows <- tibble::new_tibble(as.list(rows_dt), nrow = nrow(rows_dt))

  placed_wpp <- tibble::tibble(
    year = union_res$lineage_placed$year,
    polity_code = union_res$lineage_placed$wpp_polity_code
  )
  aff_tbl <- tibble::new_tibble(as.list(affected), nrow = nrow(affected))
  list(
    rows = rows,
    unplaced = dplyr::anti_join(
      direct$unplaced,
      placed_wpp,
      by = c("year", "polity_code")
    ),
    unmatched_hyde = dplyr::anti_join(
      direct$unmatched_hyde,
      aff_tbl,
      by = c("year", "polity_code")
    ),
    lineage_placed = union_res$lineage_placed
  )
}

.tp_merge_gaps <- function(direct_gaps, union_res) {
  if (is.null(union_res) || nrow(union_res$gaps) == 0L) {
    return(direct_gaps)
  }
  dplyr::bind_rows(direct_gaps, union_res$gaps) |>
    dplyr::distinct(.data$year, .data$polity_code, .keep_all = TRUE)
}

# ---- Private helpers: level x shape -------------------------------------

.tp_apply_level <- function(shares, wpp) {
  sh_dt <- data.table::data.table(
    lon = shares$lon,
    lat = shares$lat,
    polity_code = shares$polity_code,
    year = shares$year,
    share = shares$share
  )
  wpp_dt <- data.table::data.table(
    year = wpp$year,
    polity_code = wpp$polity_code,
    wpp_population = wpp$wpp_population
  )
  joined <- wpp_dt[
    sh_dt,
    on = c("year", "polity_code"),
    nomatch = NULL
  ]
  pop <- joined[["wpp_population"]] * joined[["share"]]
  data.table::set(joined, j = "population", value = pop)
  keep <- !is.na(pop) & pop > 0
  rows_dt <- joined[
    keep,
    c("lon", "lat", "polity_code", "year", "population"),
    with = FALSE
  ]
  data.table::setorderv(rows_dt, c("year", "lon", "lat", "polity_code"))

  placed_keys <- unique(sh_dt[, c("year", "polity_code"), with = FALSE])
  unpl_dt <- wpp_dt[!placed_keys, on = c("year", "polity_code")]
  unpl_dt <- unpl_dt[
    !is.na(unpl_dt[["wpp_population"]]) & unpl_dt[["wpp_population"]] > 0
  ]
  data.table::setorderv(unpl_dt, c("year", "polity_code"))

  unm_dt <- placed_keys[!wpp_dt, on = c("year", "polity_code")]
  data.table::setorderv(unm_dt, c("year", "polity_code"))

  list(
    rows = tibble::new_tibble(as.list(rows_dt), nrow = nrow(rows_dt)),
    unplaced = tibble::new_tibble(as.list(unpl_dt), nrow = nrow(unpl_dt)),
    unmatched_hyde = tibble::new_tibble(as.list(unm_dt), nrow = nrow(unm_dt))
  )
}

.tp_level_source_label <- function(pop_source, year_method) {
  if (identical(pop_source, "wpp")) {
    return("read_wpp_population(by = \"total\"), UN WPP 2024 medium")
  }
  has_hist <- any(year_method$method_population == "historical_panel")
  has_wpp <- any(year_method$method_population == "wpp")
  if (has_hist && has_wpp) {
    return(
      "read_population() (<1950) + read_wpp_population(by = \"total\") (>=1950)"
    )
  }
  if (has_hist) {
    return("read_population() (<1950)")
  }
  "read_wpp_population(by = \"total\"), UN WPP 2024 medium"
}

.tp_count_polities_by_year <- function(df, yrs) {
  if (nrow(df) == 0L) {
    return(rep(0L, length(yrs)))
  }
  dt <- unique(data.table::data.table(
    year = df$year,
    polity_code = df$polity_code
  ))[, list(n = .N), by = "year"]
  out <- dt[["n"]][match(yrs, dt[["year"]])]
  data.table::fcoalesce(as.integer(out), 0L)
}

.tp_year_coverage <- function(level, placed, year_method) {
  yrs <- year_method$year
  lvl_pos <- level[
    !is.na(level$polity_code) &
      is.finite(level$wpp_population) &
      level$wpp_population > 0,
    ,
    drop = FALSE
  ]
  pl_pop <- if (nrow(placed$rows) > 0L) {
    p_dt <- data.table::data.table(
      year = placed$rows$year,
      population = placed$rows$population
    )[, lapply(.SD, sum), by = "year", .SDcols = "population"]
    data.table::fcoalesce(p_dt[["population"]][match(yrs, p_dt[["year"]])], 0)
  } else {
    rep(0, length(yrs))
  }
  tibble::tibble(
    year = yrs,
    method_population = year_method$method_population,
    n_level_polities = .tp_count_polities_by_year(lvl_pos, yrs),
    n_placed_polities = .tp_count_polities_by_year(placed$rows, yrs),
    placed_population = pl_pop,
    n_unplaced_polities = .tp_count_polities_by_year(placed$unplaced, yrs),
    n_unmatched_hyde_polities = .tp_count_polities_by_year(
      placed$unmatched_hyde,
      yrs
    )
  )
}

# Quantify the polity-coverage step across the 1949-1950 seam when
# pop_source = "historical_panel" spans both pre-1950 and 1950+ years.
.tp_source_transition <- function(level, year_method) {
  pre_yrs <- year_method$year[
    year_method$method_population == "historical_panel"
  ]
  post_yrs <- year_method$year[year_method$method_population == "wpp"]
  if (length(pre_yrs) == 0L || length(post_yrs) == 0L) {
    return(NULL)
  }
  pre_yr <- max(pre_yrs)
  post_yr <- min(post_yrs)
  pre_ok <- !is.na(level$year) &
    level$year == pre_yr &
    !is.na(level$polity_code) &
    is.finite(level$wpp_population) &
    level$wpp_population > 0
  post_ok <- !is.na(level$year) &
    level$year == post_yr &
    !is.na(level$polity_code) &
    is.finite(level$wpp_population) &
    level$wpp_population > 0
  pre_pols <- unique(level$polity_code[pre_ok])
  post_pols <- unique(level$polity_code[post_ok])
  tibble::tibble(
    pre_year = as.integer(pre_yr),
    post_year = as.integer(post_yr),
    pre_polities = length(pre_pols),
    post_polities = length(post_pols),
    polity_step = length(post_pols) - length(pre_pols),
    added_polities = length(setdiff(post_pols, pre_pols)),
    dropped_polities = length(setdiff(pre_pols, post_pols))
  )
}

.tp_coverage <- function(
  plan,
  snapshots,
  placed,
  interpolated,
  pop_source = "wpp",
  uncovered_polities = "warn",
  level = NULL,
  year_method = NULL
) {
  held <- plan$year[plan$status == "held"]
  ym <- year_method %||%
    tibble::tibble(year = as.integer(plan$year), method_population = "wpp")
  lvl <- level %||%
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      wpp_population = numeric()
    )
  list(
    population_basis = "total",
    pop_source = pop_source,
    uncovered_polities = uncovered_polities,
    level_basis = "total_population",
    level_source = .tp_level_source_label(pop_source, ym),
    pattern_variable = "popc",
    pattern_source = "HYDE baseline popc",
    method = paste(
      "polycell share of the bucket's HYDE popc, interpolated linearly",
      "between the nearest snapshots and held past the last; national level",
      "sets the total"
    ),
    years = plan$year,
    exact = plan$year[plan$status == "exact"],
    interpolated = plan$year[plan$status == "interpolated"],
    held = held,
    held_at = if (length(held) > 0L) max(snapshots) else NA_integer_,
    snapshots_available = snapshots,
    snapshots_used = sort(unique(c(plan$lower, plan$upper))),
    plan = plan,
    by_year_coverage = .tp_year_coverage(lvl, placed, ym),
    source_transition = .tp_source_transition(lvl, ym),
    unplaced = placed$unplaced,
    unmatched_hyde = placed$unmatched_hyde,
    share_gaps = interpolated$gaps,
    lineage_placed = placed$lineage_placed
  )
}

.tp_check_uncovered <- function(coverage) {
  if (!identical(coverage$uncovered_polities, "abort")) {
    return(invisible(NULL))
  }
  n_unpl <- nrow(coverage$unplaced)
  n_unm <- nrow(coverage$unmatched_hyde)
  if (n_unpl == 0L && n_unm == 0L) {
    return(invisible(NULL))
  }
  sample_unpl <- utils::head(unique(coverage$unplaced$polity_code), 5L)
  sample_unm <- utils::head(unique(coverage$unmatched_hyde$polity_code), 5L)
  bullets <- c(
    "Uncovered polities encountered under {.code uncovered_polities = \"abort\"}."
  )
  if (n_unpl > 0L) {
    bullets <- c(
      bullets,
      x = "{n_unpl} country-year{?s} carry a national population total but no
           HYDE pattern (e.g. {.val {sample_unpl}})."
    )
  }
  if (n_unm > 0L) {
    bullets <- c(
      bullets,
      x = "{n_unm} country-year{?s} carry HYDE population but no national
           population total (e.g. {.val {sample_unm}})."
    )
  }
  bullets <- c(
    bullets,
    i = "Use {.code uncovered_polities = \"warn\"} to report coverage gaps in
         {.code attr(x, \"coverage\")} without aborting."
  )
  cli::cli_abort(bullets, class = "whep_total_population_uncovered_polities")
}

# Say what could not be placed, and which years carry a held pattern. A held
# year is a deliberate choice, so it informs; unplaced people and renormalised
# shares are defects in coverage, so they warn (or abort when
# `uncovered_polities = "abort"`).
.tp_report <- function(coverage) {
  if (!is.null(coverage$source_transition)) {
    tr <- coverage$source_transition
    cli::cli_inform(c(
      i = "Population source switches from {.val historical_panel}
           ({tr$pre_year}: {tr$pre_polities} polit{?y/ies}) to {.val wpp}
           ({tr$post_year}: {tr$post_polities} polit{?y/ies}; step
           {tr$polity_step}, +{tr$added_polities}/-{tr$dropped_polities})."
    ))
  }
  .tp_check_uncovered(coverage)
  if (length(coverage$held) > 0L) {
    cli::cli_inform(c(
      i = "{cli::qty(length(coverage$held))}Year{?s} {.val {coverage$held}}
           {?is/are} past the last HYDE snapshot and carr{?ies/y} its
           {coverage$held_at} population pattern under the current WPP
           total{?s}."
    ))
  }
  level_label <- if (identical(coverage$pop_source, "historical_panel")) {
    "national population"
  } else {
    "WPP"
  }
  if (nrow(coverage$unplaced) > 0L) {
    cli::cli_warn(c(
      "!" = "{nrow(coverage$unplaced)} country-year{?s} hold a {level_label}
             total but no HYDE population pattern;
             {signif(sum(coverage$unplaced$wpp_population), 6)} persons were
             not placed on the grid.",
      i = "See {.code attr(x, \"coverage\")$unplaced}."
    ))
  }
  if (nrow(coverage$unmatched_hyde) > 0L) {
    cli::cli_warn(c(
      "!" = "{nrow(coverage$unmatched_hyde)} country-year{?s} hold HYDE
             population but no {level_label} total; their cells carry no
             population.",
      i = "See {.code attr(x, \"coverage\")$unmatched_hyde}."
    ))
  }
  if (nrow(coverage$share_gaps) > 0L) {
    cli::cli_warn(c(
      "!" = "{nrow(coverage$share_gaps)} country-year{?s} had interpolated
             shares summing away from 1 and {?was/were} renormalised.",
      i = "A country present at only one bracketing HYDE snapshot; see
           {.code attr(x, \"coverage\")$share_gaps}."
    ))
  }
  invisible(coverage)
}

# Toy fixture for a runnable example (one polycell, one year; the cell the
# human-N fixtures use).
.example_total_population_grid <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~population, ~method_population,
    -0.25, -0.25, "ESP-1800-2025", 2010L, 46.6e6,      "wpp"
  ) |>
    .add_reporting_polity_columns()
}
