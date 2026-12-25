# Can a population source keyed on PRESENT-DAY ISO3 reach the territory a WHEP
# area code names?
#
# Every population source WHEP has is keyed that way. The `gdp-population` pin
# is an ISO3 column, and UN WPP publishes `Country/Area` rows carrying an ISO3
# code. A WHEP area code, by contrast, names a territory in the years it
# reported -- and some of those territories no longer exist, so no present-day
# ISO3 stands for them. Area 151 Netherlands Antilles is the case #787 is about:
# UN WPP 2024 carries no `ANT` record in any year, and it never will.
#
# The package already knows how to walk past a dissolved territory:
# `.successor_iso3_map()` resolves a polity to the present-day ISO3 codes of the
# states that replaced it, transitively, from the `successor` column the
# polities database publishes. `build_primary_production()` uses it for
# `federation_land = "successor_union"`. This file asks the same question of a
# population source and reports the answer per area code, so that "which areas
# can a denominator reach, and why not" is measured rather than remembered
# (#643, #644, #787).
#
# IT REPORTS THE REACH; IT DOES NOT BUILD THE DENOMINATOR, and the difference is
# deliberate. Measured against the `gdp-population` pin's own figure for the
# five dissolved aggregates the pin does cover, a successor sum over UN WPP 2024
# agrees to 0.05% for Czechoslovakia (51), 0.10% for Belgium-Luxembourg (15),
# 0.70% for Bechuanaland (20) and 1.54% for the USSR (228) -- and is 17.5% SHORT
# for the Yugoslav SFR (248).
#
# PART of that shortfall is Kosovo, and its mechanism is worth stating because
# it is not a missing edge. The walk stops a branch as soon as it lands in the
# vocabulary, which is right, and the branch lands on `SRB-2006-2008` -- whose
# name upstream is "Serbia (including Kosovo)" and whose `iso3_code` is `SRB`.
# WPP's `SRB` is Serbia EXCLUDING Kosovo, which the CSV publishes separately as
# `XKX`. So the walk returns a code that is correct as an identifier and 1.8-2.0
# million people short as a territory.
#
# Only part, though, and the root cause was traced in #930. In 1990 the pin's
# figure for area 248 is 26,487,416; the six ISO3 codes the walk reaches sum to
# 21,840,518 in WPP 2024 (the 17.5% gap, 4,646,898). The pin's `YUG` series
# does NOT include Kosovo (`XKX`) either: the external builder
# (`Edu/Global/input/new_old_countries.csv:146`) mapped Republic of Moldova
# (`MDA`, 4,480,206 in OWID/WPP 2022) to `Yugoslav SFR` instead of `USSR`,
# accounting for 96.4% of the 17.5% gap on `YUG` and the entire -1.5% shortfall
# on `SUN`. The remaining 166,692 (0.76%) is the WPP 2022 vs WPP 2024 revision
# on the six Yugoslav republics (`22,007,210` vs `21,840,518`). Kosovo
# (`1,973,790` in WPP 2024) is omitted from both the pin and the walk.
#
# One more hop would not repair the Kosovo half either, for two reasons that
# stack. `KOS-2008-2025` IS published as a successor of `SRB-2006-2008` -- so
# the edge exists, contrary to what this file used to say -- but it carries no
# `area_code` and calls itself `KOS`, not `XKX`; and `read_wpp_population()`
# drops `XKX` before any vocabulary is built from it, precisely because no
# numeric `area_code` resolves it. Kosovo therefore needs an `area_code`, which
# is crosswalk work, not walk work.
#
# The shape is general, and `.successor_code_reuse()` censuses it: ten polities
# upstream publishes are partitions whose parent keeps one part's ISO3. Sudan
# (1956-2011) carrying `SDN` is the largest by population and reads `"direct"`,
# where nothing hints at it at all -- `extent_exceeds_iso3` is the column that
# now says so.
#
# The relation is a TERRITORIAL succession, which is what land needs; it is not
# a partition of a population source's own geography, which is what a
# denominator needs, and the two coincide only where the source's ISO3 happens
# to cover the same ground as the polity's. Filling a denominator from it would
# replace an absence the package already warns about with a number wrong by an
# amount nobody would see.

#' Report which areas a present-day-ISO3 population source can reach.
#'
#' @description
#' Every population source WHEP reads is keyed on a present-day ISO3 code: the
#' `gdp-population` pin and UN WPP 2024 both are. A WHEP `area_code` names a
#' territory in the years it reported, and for a dissolved territory no
#' present-day ISO3 stands for it, so the source has no row and the area drops
#' out of every per-capita output (see [read_population()] and
#' [build_food_supply()]).
#'
#' This reports, for each reporting period of each area code, whether the
#' vocabulary in `iso3_codes` reaches it:
#'
#'  * `"direct"` — the period's own ISO3 is in the vocabulary.
#'  * `"successor"` — it is not, but the `successor` relation the polities
#'    database publishes leads, transitively, to ISO3 codes that are. Those
#'    codes are returned in `iso3_reached`.
#'  * `"unreachable"` — neither. No arrangement of the source's rows supplies
#'    this area.
#'
#' Measured against UN WPP 2024's 237 `Country/Area` ISO3 codes, 14 reporting
#' periods are not `"direct"` and five are `"unreachable"` — `ATF`, `PCN`,
#' `SGS`, `NFK` and `CXR`, every one of them inside the Rest-of-World bucket
#' 999. `ANT-1961-2010`, area 151 Netherlands Antilles, was the last
#' `"unreachable"` outside that bucket (#787); the 2026-08-25 upstream re-sync
#' gave it `CUW-2010-2025; SXM-2010-2025; BES-2010-2025`, so it now reads
#' `"successor"` by lookup rather than by anything hardcoded here.
#'
#' `"successor"` says the ISO3 codes exist, **not** that summing them is a safe
#' denominator. In general it is not: a successor sum for the Yugoslav SFR falls
#' 17.5% short of the current `gdp-population` pin (because the external pin
#' builder misassigned Republic of Moldova to `YUG` instead of `SUN`, #930),
#' and still omits Kosovo (`XKX`, 1.97 million in 1990) relative to WPP's full
#' seven-territory sum (#863). Use this to see what a source can cover, and read
#' the note at the top of `R/population_reach.R` before turning any of it into a
#' population.
#'
#' `extent_exceeds_iso3` marks the periods where the codes reported are
#' **narrower than the territory**, because the walk stopped on a polity that
#' reuses one of its own parts' ISO3 — `SRB-2006-2008` "Serbia (including
#' Kosovo)" carrying `SRB`, `SUD-1956-2011` carrying `SDN` (#863). It is
#' orthogonal to `reach`: a `"direct"` period can be flagged, and that is the
#' case worth knowing about, since nothing else about the row hints at it.
#'
#' Rows on `area_code` 999 describe the **members** of the Rest-of-World fold
#' bucket rather than the bucket itself, since each member is a crosswalk period
#' of its own.
#'
#' @param iso3_codes Character vector of the present-day ISO3 codes the
#'   population source publishes, e.g. `unique(read_wpp_population()$iso3c)`.
#' @param crosswalk Optional crosswalk overriding [polity_area_crosswalk], for
#'   testing. May be a pure `polity_code`-keyed table (such as [polities])
#'   without numeric area columns.
#' @param reused_iso3_policy How the successor walk treats a polity that reuses
#'   one of its own direct successors' ISO3 codes (#933): `"stop_at_iso3"`
#'   (default, legacy behavior stopping on the first reachable ISO3) or
#'   `"descend_partition"` (expanding reused-ISO3 partition nodes into their
#'   direct successors).
#' @return A tibble with one row per `polity_code` reporting period (plus
#'   `area_code` when supplied by `crosswalk`), sorted by territorial key then
#'   first reported year: `polity_code`, `polity_name`, `map_year_start`,
#'   `map_year_end`, `own_iso3` (the period's own ISO3), `reach` (`"direct"` /
#'   `"successor"` / `"unreachable"`), `n_iso3`, `iso3_reached` (the ISO3 codes
#'   standing in for the territory, `NA` when unreachable) and
#'   `extent_exceeds_iso3` (`TRUE` where those codes cover less ground than the
#'   period's territory).
#' @seealso [diagnose_reused_iso3_partitions()]
#' @export
#' @examples
#' population_source_reach(c("BEL", "LUX", "CZE", "SVK", "CUW"))
population_source_reach <- function(
  iso3_codes,
  crosswalk = NULL,
  reused_iso3_policy = c("stop_at_iso3", "descend_partition")
) {
  if (!is.character(iso3_codes) || length(iso3_codes) == 0L) {
    cli::cli_abort(
      "{.arg iso3_codes} must be a non-empty character vector of ISO3 codes.",
      class = "whep_bad_iso3_vocabulary"
    )
  }
  reused_iso3_policy <- rlang::arg_match(reused_iso3_policy)
  available <- unique(iso3_codes[!is.na(iso3_codes)])
  periods <- .reporting_periods(crosswalk)
  edges <- .polity_successor_edges()
  iso3 <- .polity_iso3_lookup()
  narrower <- .ri3_reused_nodes(edges, iso3)
  reused_nodes <- if (reused_iso3_policy == "descend_partition") {
    narrower
  } else {
    character(0)
  }
  uniq_codes <- unique(periods$polity_code[!is.na(periods$polity_code)])
  traces <- purrr::map(
    rlang::set_names(uniq_codes),
    \(code) {
      .ri3_walk_trace(
        code,
        edges,
        iso3,
        available,
        12L,
        reused_nodes = reused_nodes
      )
    }
  )
  stops <- purrr::map(traces, "found")
  unreached <- purrr::map(traces, "unreached_leaves")
  reached <- purrr::map(stops, \(nodes) sort(unique(unname(iso3[nodes]))))
  is_direct <- if (reused_iso3_policy == "stop_at_iso3") {
    !is.na(periods$own_iso3) & periods$own_iso3 %in% available
  } else {
    purrr::map2_lgl(
      periods$polity_code,
      stops[periods$polity_code],
      \(code, nodes) code %in% nodes
    )
  }
  exceeds <- if (reused_iso3_policy == "stop_at_iso3") {
    purrr::map_lgl(
      stops[periods$polity_code],
      \(nodes) any(nodes %in% narrower)
    )
  } else {
    purrr::map2_lgl(
      stops[periods$polity_code],
      unreached[periods$polity_code],
      \(nodes, miss) {
        length(nodes) > 0L && (any(nodes %in% narrower) || length(miss) > 0L)
      }
    )
  }
  periods |>
    dplyr::mutate(
      n_iso3 = as.integer(lengths(reached[.data$polity_code])),
      iso3_reached = .reach_iso3_label(.data$polity_code, reached),
      reach = dplyr::case_when(
        is_direct ~ "direct",
        .data$n_iso3 > 0L ~ "successor",
        .default = "unreachable"
      ),
      extent_exceeds_iso3 = exceeds
    ) |>
    dplyr::relocate("reach", .before = "n_iso3") |>
    dplyr::arrange(dplyr::pick(dplyr::any_of(c(
      "area_code",
      "map_year_start",
      "polity_code"
    ))))
}

# ---- Private helpers -------------------------------------------------------

# One row per reporting period declared by `crosswalk`: pure `polity_code`
# tables (no numeric area column) reduce per `polity_code`, while legacy
# crosswalks carrying `polity_area_code` / `area_code` preserve `area_code`
# alongside `polity_code`. Crosswalk rows with no span are dropped.
.reporting_periods <- function(crosswalk = NULL) {
  prepared <- .reach_period_frame(crosswalk)
  out <- prepared$data |>
    dplyr::summarise(
      polity_name = dplyr::first(.data$polity_name),
      own_iso3 = as.character(dplyr::first(.data$iso3_code)),
      map_year_start = as.integer(min(.data$map_year_start)),
      map_year_end = as.integer(max(.data$map_year_end)),
      .by = c("area_code", "polity_code")
    )
  if (!prepared$has_area) {
    out <- out[setdiff(names(out), prepared$legacy_col)]
  }
  dplyr::relocate(
    out,
    dplyr::any_of(c(prepared$legacy_col, "polity_code", "polity_name"))
  )
}

.reach_period_frame <- function(crosswalk = NULL, legacy_col = "area_code") {
  tbl <- crosswalk %||% polity_area_crosswalk
  if (inherits(tbl, "sf")) {
    tbl <- tbl[setdiff(names(tbl), attr(tbl, "sf_column"))]
  }
  tbl <- tibble::as_tibble(tbl)
  if (
    !rlang::has_name(tbl, "map_year_start") &&
      rlang::has_name(tbl, "start_year")
  ) {
    tbl$map_year_start <- tbl$start_year
  }
  if (
    !rlang::has_name(tbl, "map_year_end") &&
      rlang::has_name(tbl, "end_year")
  ) {
    tbl$map_year_end <- tbl$end_year
  }
  key_col <- intersect(c("polity_area_code", legacy_col), names(tbl))
  has_area <- length(key_col) > 0L
  vals <- if (has_area) as.integer(tbl[[key_col[[1L]]]]) else NA_integer_
  tbl[[legacy_col]] <- vals
  if (has_area) {
    tbl <- tbl[!is.na(vals), , drop = FALSE]
  }
  tbl <- dplyr::filter(
    tbl,
    !is.na(.data$polity_code),
    !is.na(.data$map_year_start)
  )
  list(data = tbl, has_area = has_area, legacy_col = legacy_col)
}

.reach_iso3_label <- function(polity_code, reached) {
  label <- vapply(
    polity_code,
    \(code) paste(reached[[code]], collapse = ", "),
    character(1),
    USE.NAMES = FALSE
  )
  dplyr::na_if(label, "")
}
