# National population as FAOSTAT itself publishes it, read from the Food
# Balance Sheet pins WHEP already reads for the food NUMERATOR.
#
# WHY A THIRD SOURCE EXISTS AT ALL. The two population sources WHEP had are both
# keyed on a PRESENT-DAY ISO3 code: the `gdp-population` pin has an ISO3 column,
# and UN WPP publishes `Country/Area` rows carrying one. A WHEP area code names
# a territory in the years it reported, so a dissolved federation has no key in
# either -- that is what `R/population_reach.R` measures and what leaves area
# 186 Serbia and Montenegro (1992-2005) and area 151 Netherlands Antilles
# (1961-2010) with food and no denominator (#862, #787).
#
# The FAOSTAT Food Balance Sheets are keyed on the FAOSTAT AREA CODE instead,
# which is the same key space the commodity balances are built from, and FAOSTAT
# keeps a dissolved area alive for the years it reported. So item 2501
# "Population", element 511 "Total Population - Both sexes", carries area 186 for
# exactly 1992-2005 and area 151 for exactly 1961-2010: no successor walk, no
# ISO3 vocabulary, no second copy of anything -- these are the same two pins
# `build_commodity_balances()` already reads.
#
# CONFIRMED FACTS about the two pins (inspected; do not re-guess):
# - `faostat-fbs-old` carries item 2501 / element 511 for 217 areas, 1961-2013,
#   in "1000 persons"; `faostat-fbs-new` for 213 areas, 2010-2023, in "1000 No".
#   Both are thousands, so both are multiplied by 1000 here.
# - FAOSTAT's regional and grouping aggregates (`World`, `Africa`,
#   `European Union`, `Least Developed Countries`, ...) all carry area codes
#   >= 5000 and resolve to no polity, so they drop out with the rest of the
#   package's area resolution rather than needing their own filter. Measured on
#   the real pins, every unresolved area is one of those 42 aggregates.
#   ONE AGGREGATE IS NOT ONE OF THEM: area 351 "China" is numbered below 5000
#   and lands on a `polity_area_code` of its own while resolving to no polity,
#   so the bucket filter this file used to apply let it in on top of areas 41,
#   96, 128 and 214 (whep#939). `.fbs_pop_bucket()` now requires a resolved
#   polity, not merely a bucket.
# - Bucketed onto `polity_area_code` the year-aware way, NO bucket-year receives
#   more than one FAOSTAT area, so nothing is double counted: 62 Ethiopia PDR
#   (to 1992) and 238 Ethiopia (from 1993) both land on 238 but never in the
#   same year, and 276 Sudan (2012-2013) lands on 206 in years 206 itself does
#   not report. South Sudan (277) has no population row in either FBS pin at
#   all, so Sudan from 2012 carries Sudan-north alone here; in the current
#   `gdp-population` pin (`20260325T085548Z-ec5a9`), `SSD` starts in 2012, so
#   `SUD-1956-2011` is also Sudan-north alone before 2012 while `SDN-2011-2025`
#   and `SSD-2011-2025` stay separate from 2012 on (#930).
# - The two vintages disagree, sometimes by a lot, where they overlap: FAOSTAT
#   area 272 Serbia in 2010 is 9,647,000 in `faostat-fbs-old` and 7,395,860 in
#   `faostat-fbs-new`, because the old vintage's Serbia includes Kosovo and the
#   new one does not. `faostat-fbs-new` therefore wins an overlapping
#   (year, area), which is the same order `.cbs_source_rank()` gives the two
#   pins for the numerator.
#
# This reader is the last fill of `read_population()`'s default
# `population_source = "pin_wpp_fbs_fallback"` (#1133). For a dissolved
# federation the sources disagree: for area 186 in 2000 FAOSTAT says
# 10,801,000 while a UN WPP 2024 territorial sum (`SRB + MNE + XKX`) says
# 10,104,000, 6.5% apart, and the `SRB + MNE` sum the successor walk can
# actually reach today says 8,311,000, 23% apart (#863). The default
# `territory_overlap = "federation"` keeps this FAOSTAT row, the one on the
# same territory as the FAOSTAT food it divides. See `read_population()`.

#' Read FAOSTAT Food Balance Sheet population on WHEP polity codes.
#'
#' @description
#' Reads item 2501 "Population", element 511 "Total Population - Both sexes",
#' from the `faostat-fbs-old` and `faostat-fbs-new` pins — the same two pins
#' [build_commodity_balances()] reads for the food itself — and returns
#' population per polity and year on the year-aware `polity_code` key the
#' package uses internally. FAOSTAT publishes it in thousands; it is converted
#' to persons here.
#'
#' This is the one population source WHEP has that is **not** keyed on a
#' present-day ISO3 code. It is keyed on the FAOSTAT area code, the same key
#' space the commodity balances are built from, and FAOSTAT keeps a dissolved
#' reporting area alive for the years it reported. So it covers the territories
#' [read_population()] and [read_wpp_population()] structurally cannot: area 186
#' Serbia and Montenegro for exactly 1992–2005 and area 151 Netherlands
#' Antilles for exactly 1961–2010, the two largest holes
#' [population_source_reach()] reports (#862, #787).
#'
#' The two pins overlap over 2010–2013 and disagree there, sometimes sharply:
#' FAOSTAT area 272 Serbia in 2010 is 9,647,000 in `faostat-fbs-old` against
#' 7,395,860 in `faostat-fbs-new`, because the old vintage's Serbia includes
#' Kosovo and the new one does not. `faostat-fbs-new` wins an overlapping
#' `(year, polity_code)`, which is the order `build_commodity_balances()` gives
#' the same two pins for the numerator.
#'
#' FAOSTAT's regional and grouping aggregates (`World`, `Africa`,
#' `European Union`, `Least Developed Countries` and 38 others) carry area codes
#' at or above 5000, resolve to no polity, and are dropped, so they cannot leak
#' into a per-country denominator. An area is kept only if it resolves to a
#' **polity**, not merely to a `polity_area_code` bucket: area 351 "China" is
#' the aggregate over areas 41, 96, 128 and 214, is numbered below 5000, and
#' does land on a bucket of its own, so a bucket-only filter admitted it on top
#' of its four members — 1.46 billion persons in 2021 (#939). Every area
#' dropped for having a bucket and no polity is named in a message.
#'
#' `polity_code` is resolved year by year exactly as the commodity balances
#' resolve it. On the real pins no polity-year receives more than one FAOSTAT
#' area, so no row here sums two territories — note South Sudan (277) has no
#' population row in either pin, so Sudan from 2012 carries Sudan alone.
#'
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) keeps every year the pins cover.
#' @param data Optional named list of pre-loaded raw pins to avoid the pin read,
#'   `fbs_old` and/or `fbs_new`, each in the pins' own long FAOSTAT layout
#'   (`Area Code`, `Item Code`, `Element Code`, `Year`, `Value`). Falls back to
#'   [whep_read_file()] for whichever is absent.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with `year`, `polity_code`, `population` (persons) and
#'   `source_pop` (`"FAOSTAT FBS old"` or `"FAOSTAT FBS new"`, naming which pin
#'   the row came from), one row per polity and year, sorted by year then
#'   polity code, plus the reporting polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' read_fbs_population(example = TRUE)
read_fbs_population <- function(years = NULL, data = list(), example = FALSE) {
  if (isTRUE(example)) {
    return(.example_fbs_population())
  }
  old <- data$fbs_old %||% whep_read_file("faostat-fbs-old")
  new <- data$fbs_new %||% whep_read_file("faostat-fbs-new")
  ext_old <- .fbs_pop_extract(old, years, "FAOSTAT FBS old", 2L)
  ext_new <- .fbs_pop_extract(new, years, "FAOSTAT FBS new", 1L)
  combined <- dplyr::bind_rows(ext_old, ext_new) |>
    whep_carry_access(ext_old, ext_new)
  resolved <- .fbs_pop_resolve(combined)
  pref <- .fbs_pop_prefer_new(resolved)
  if (nrow(pref) > 1L) {
    ord <- order(pref[["year"]], pref[["polity_code"]], method = "radix")
    pref <- pref[ord, , drop = FALSE]
  }
  .add_reporting_polity_columns(pref) |>
    whep_carry_access(old, new)
}

# ---- Private helpers -------------------------------------------------------

# One pin, reduced to the population item and resolved onto the polity bucket
# the year-aware way -- the same resolution the commodity balances use for the
# numerator, so the two agree on which bucket a FAOSTAT area belongs to in a
# given year. `rank` orders the two vintages for `.fbs_pop_prefer_new()`.
.fbs_pop_parse <- function(raw, years, label, rank) {
  .fbs_pop_extract(raw, years, label, rank) |>
    .fbs_pop_resolve()
}

.fbs_pop_extract <- function(raw, years, label, rank) {
  needed <- c("Area Code", "Item Code", "Element Code", "Year", "Value")
  .check_columns(raw, needed, "the FAOSTAT FBS table")
  item_raw <- raw[["Item Code"]]
  item_int <- if (is.integer(item_raw)) item_raw else as.integer(item_raw)
  idx <- which(item_int == .fbs_population_item())
  if (length(idx) > 0L) {
    elem_raw <- raw[["Element Code"]][idx]
    elem_int <- if (is.integer(elem_raw)) elem_raw else as.integer(elem_raw)
    idx <- idx[which(elem_int == .fbs_population_element())]
  }
  if (length(idx) == 0L) {
    return(
      tibble::new_tibble(
        list(
          year = integer(),
          area_code = integer(),
          population = double(),
          source_pop = character(),
          source_rank = integer()
        ),
        nrow = 0L
      ) |>
        whep_carry_access(raw)
    )
  }
  yr <- as.integer(raw[["Year"]][idx])
  ac <- as.integer(raw[["Area Code"]][idx])
  # FAOSTAT publishes this item in thousands in both pins ("1000 persons"
  # in the old one, "1000 No" in the new one).
  pop <- as.numeric(raw[["Value"]][idx]) * .persons_per_thousand()
  ok <- !is.na(yr) & !is.na(ac) & is.finite(pop) & pop > 0
  if (!is.null(years)) {
    ok <- ok & (yr %in% years)
  }
  keep <- which(ok)
  n_keep <- length(keep)
  tibble::new_tibble(
    list(
      year = yr[keep],
      area_code = ac[keep],
      population = pop[keep],
      source_pop = rep(label, n_keep),
      source_rank = rep(rank, n_keep)
    ),
    nrow = n_keep
  ) |>
    whep_carry_access(raw)
}

# Boundary-1 FAOSTAT area code -> `polity_code`, year by year. Areas that
# resolve to no polity are FAOSTAT's own regional and grouping aggregates and
# are dropped; summing them into a denominator would double count every member.
#
# RESOLVING TO A POLITY IS THE TEST, not merely landing on a bucket, and the
# difference is one area (whep#939). FAOSTAT area 351 "China" is the aggregate
# over areas 41 mainland, 96 Hong Kong, 128 Macao and 214 Taiwan. Unlike
# `World` and the continental groupings it carries a code below 5000 and a
# `polity_area_code` of its own, while the crosswalk marks it `"unmapped"` --
# "a statistical reporting area without a polygon" -- so a filter on the bucket
# alone let it through. Grouping runs natively on `(year, polity_code)` while
# carrying the 1:1 `area_code` column for unmigrated `read_population()`
# callers until `R/population.R` converges.
.fbs_pop_resolve <- function(parsed) {
  resolved <- add_polity_code(
    parsed,
    code_column = "area_code",
    year_column = "year"
  )
  .fbs_pop_report_aggregates(resolved)
  valid <- which(!is.na(resolved[["polity_code"]]))
  if (length(valid) == 0L) {
    out <- tibble::new_tibble(
      list(
        year = integer(),
        polity_code = character(),
        source_pop = character(),
        source_rank = integer(),
        population = double()
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, resolved))
  }
  dt <- data.table::data.table(
    year = resolved[["year"]][valid],
    polity_code = resolved[["polity_code"]][valid],
    source_pop = resolved[["source_pop"]][valid],
    source_rank = resolved[["source_rank"]][valid],
    population = resolved[["population"]][valid]
  )
  agg <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "source_pop", "source_rank"),
    .SDcols = "population"
  ]
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, resolved)
}

# Name the areas dropped for holding a bucket code but no polity. The
# aggregates FAOSTAT numbers at or above 5000 resolve to no bucket either and
# are the documented, uninteresting drop; an area that reaches a bucket and
# still has no territory is the one that can otherwise be summed into a
# denominator, so it is named rather than dropped in silence.
.fbs_pop_report_aggregates <- function(resolved) {
  is_agg <- !is.na(resolved[["polity_area_code"]]) &
    is.na(resolved[["polity_code"]])
  if (!any(is_agg)) {
    return(invisible(NULL))
  }
  codes <- sort(unique(resolved[["area_code"]][is_agg]))
  cli::cli_inform(c(
    i = "Dropped {length(codes)} FAOSTAT area{?s} that reach{?es/} a
         {.field polity_area_code} but resolve{?s/} to no polity:
         {.val {codes}}.",
    i = "{cli::qty(length(codes))}{?It is a statistical aggregate/They are
         statistical aggregates} over areas that report separately, so summing
         {cli::qty(length(codes))}{?it/them} into a population would double
         count every member."
  ))
  invisible(NULL)
}

# The two vintages overlap over 2010-2013 and disagree there. Keep the newer
# pin's row per `(year, polity_code)`, matching the order `.cbs_source_rank()`
# gives them on the food side, so a per-capita ratio is not built from two
# vintages of the same year.
.fbs_pop_prefer_new <- function(stacked) {
  tbl <- .ensure_polity_key(stacked)
  keep_cols <- setdiff(names(tbl), "source_rank")
  if (nrow(tbl) == 0L) {
    empty_list <- lapply(
      stats::setNames(keep_cols, keep_cols),
      function(nm) tbl[[nm]][0L]
    )
    out <- tibble::new_tibble(empty_list, nrow = 0L)
    return(whep_carry_access(out, stacked, tbl))
  }
  sr <- tbl[["source_rank"]]
  valid <- which(!is.na(sr))
  if (length(valid) == 0L) {
    empty_list <- lapply(
      stats::setNames(keep_cols, keep_cols),
      function(nm) tbl[[nm]][0L]
    )
    out <- tibble::new_tibble(empty_list, nrow = 0L)
    return(whep_carry_access(out, stacked, tbl))
  }
  grp <- vctrs::vec_group_id(
    tibble::new_tibble(
      list(
        year = tbl[["year"]][valid],
        polity_code = tbl[["polity_code"]][valid]
      ),
      nrow = length(valid)
    )
  )
  ord <- order(grp, sr[valid], valid, method = "radix")
  keep_rows <- valid[ord[!duplicated(grp[ord])]]
  out_list <- lapply(
    stats::setNames(keep_cols, keep_cols),
    function(nm) tbl[[nm]][keep_rows]
  )
  out <- tibble::new_tibble(out_list, nrow = length(keep_rows))
  whep_carry_access(out, stacked, tbl)
}

.fbs_population_item <- function() 2501L

.fbs_population_element <- function() 511L

# A real read_fbs_population() slice: area 186 Serbia and Montenegro, the
# territory neither ISO3-keyed source can reach, plus one ordinary area as a
# control.
.example_fbs_population <- function() {
  tibble::tribble(
    ~year, ~polity_code,       ~population, ~source_pop,
    1992L, "SCG-1992-2006",    10429000,    "FAOSTAT FBS old",
    2000L, "SCG-XK-1999-2006", 10801000,    "FAOSTAT FBS old",
    2005L, "SCG-XK-1999-2006", 10471000,    "FAOSTAT FBS old",
    2010L, "ESP-1800-2025",    46840470,    "FAOSTAT FBS new"
  ) |>
    .attach_polity_code_metadata(role = "reporting")
}
