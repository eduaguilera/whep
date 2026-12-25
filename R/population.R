# National population on WHEP polity codes, the denominator every per-capita
# quantity in the package needs (the SJOS-N nourishment axis via
# build_food_supply(), and build_n_percapita()).
#
# The `gdp-population` pin is keyed by ISO3 in a column named `area_code`,
# and its `pop` column is in THOUSANDS. Both conversions happen at Boundary 1
# right on ingest so all internal composition, overlap resolution, and
# reporting run natively on `(polity_code, year)` (Policy 11, whep#1674).
#
# The pin also carries five regional residual aggregates (RAFR "Africa Other",
# RASI, REUR, RLAM, ROCE). They are not countries and resolve to no polity, so
# they are dropped -- with a message naming them and their population, because a
# silent drop here is the difference between a world total and a countries-only
# total.
#
# A pre-split collapse groups sibling ISO3 codes onto their historical
# predecessor polity when both appear in the input (e.g. `SDN` + `SSD` ->
# `SUD-1956-2011` through 2011; `ETH` + `ERI` -> `ETH-1952-1993` through 1992).
# `.pop_report_folded()` names any polity-year that sums more than one ISO3
# code (#482). On the current `gdp-population` pin (`20260325T085548Z-ec5a9`),
# `SSD` starts in 2012 and `ERI` in 1993, so zero rows fold (#930).
#
# COVERAGE, which is the other half of the same story (#543). The pin does not
# reach every territory WHEP models: measured on the real pin, 190 of the 256
# crosswalk territories get a population row and 66 get none. The two
# per-capita consumers -- `build_food_supply()` and `build_n_percapita()` --
# inner-join this table, so an uncovered territory does not come out
# understated, it does not come out at all. `.warn_missing_population()` lives
# here and is called from both, because the omission is a property of the
# denominator and neither `.pop_report_unmapped()` (which measures its drops
# against WORLD population, 0.07%) nor `.pop_report_folded()` can see which
# uncovered territory actually reports food.
#
# A THIRD SOURCE. Both the pin and UN WPP are keyed on a present-day
# ISO3, so neither can reach a territory that no longer exists -- see
# `R/population_reach.R`. `R/fbs_population.R` reads the FAOSTAT Food Balance
# Sheet population instead, which is keyed on the FAOSTAT area code and so does
# reach one; `.pop_fill_from_fbs()` below is where
# `population_source = "pin_wpp_fbs_fallback"` uses it.
#
# THE DEFAULT is `"pin_wpp_fbs_fallback"` (#1133). No fill can move a value the
# pin carries, so the flip only adds denominators: on the real inputs 45 areas
# (190 -> 235), and 18 more countries in the nourishment table in 2000 and in
# 2010. The open value question of #863 -- which population a dissolved
# federation gets -- is answered by the `territory_overlap = "federation"`
# default: `SCG-XK-1999-2006` keeps its FAOSTAT row (10,801,000 in 2000, Kosovo
# included) and the WPP Serbia/Montenegro rows that would sum to 8.3 M are
# dropped. That is the same territory, and the same publisher, as the FAOSTAT
# food the per-capita divide puts over it. `"pin"` stays selectable to
# reproduce an earlier number.
#
# TERRITORIAL OVERLAP, which no anti-join on `(year, polity_code)` can see
# (#939). Both fills refuse to overwrite a key that is already present, and
# that is verifiable: across the 28,814 keys the pin produces, both fills return
# a bitwise-identical slice. It does not follow that the composed table is free
# of duplicates, because two DIFFERENT polities can name the same ground in the
# same year. Three shapes were measured on the real inputs:
#
# * The pin itself carries `CSK` (1850-1992) and `CZE` (1850-2021), so the
#   DEFAULT source already reports Czechia inside Czechoslovakia for 143 years
#   -- 9,570,406 persons in 1961, 0.31% of its own world sum.
# * The WPP fill adds Russia, Ukraine, Kazakhstan, ... for 1950-1991 beside the
#   pin's `F228-1945-1991` USSR; Belgium and Luxembourg for 1950-1999 beside
#   Belgium-Luxembourg; the Yugoslav successors beside `F248-1947-1991`;
#   Slovakia beside `F51-1947-1993`. 1961 came out 8.2% high on that alone.
# * The FBS fill adds `SCG-1992-2006` (1992-1998) and `SCG-XK-1999-2006`
#   (1999-2005) Serbia and Montenegro while the WPP fill has already added
#   `SRB-XK-2006-2008` Serbia and `MNE-2006-2025` Montenegro for the same
#   years, and `ANT-1961-2010` Netherlands Antilles beside WPP's Curacao.
#
# `.pop_overlap_pairs()` finds these from the polities database's own
# `successor` relation rather than from a hardcoded list, and
# `territory_overlap` decides which row survives. That choice is a science
# decision, not a de-duplication detail: see the argument's documentation.
#
# End to end on the live pins, `population_source = "pin_wpp_fbs_fallback"` at
# the defaults, the three shapes plus area 351 remove 1,186 rows of 51,362 and
# the world sum falls 23.2% at 1961, 17.7% at 2000 and 15.6% at 2021 -- it was
# 30.2%, 21.5% and 18.4% too high. On `"pin_wpp_fallback"` 1,045 rows go and
# 1961 falls 7.6%; on the default `"pin"` 143 rows go and the affected years
# 1850-1992 were 0.19%-0.58% too high.

#' Read national population on WHEP polity codes.
#'
#' @description
#' Reads the `gdp-population` pin and returns population per polity and year on
#' the year-aware `polity_code` key the package uses internally (Policy 11,
#' whep#1674). The raw pin is keyed by ISO3 (in a column named `area_code`) and
#' reports population in thousands; both are converted at Boundary 1 on ingest,
#' and native `polity_code`-only tables are also accepted directly without an
#' `area_code` column.
#'
#' Regional residual aggregates in the pin (`RAFR`, `RASI`, `REUR`, `RLAM`,
#' `ROCE`) are not countries and resolve to no polity. They are dropped and
#' reported rather than silently discarded, since their omission is what makes
#' the result a countries-only total rather than a world total.
#'
#' Every reporting polity keeps its own `polity_code` (Policy 2).
#'
#' The pin does not cover every area WHEP models, and that is a bigger gap than
#' the fold. On the real pin 190 of the 256 area codes the crosswalk resolves
#' get a population row; the 66 that do not include Bhutan, Comoros, New
#' Caledonia and the Faroe Islands, all of which the commodity balances do give
#' food to. [build_food_supply()] and [build_n_percapita()] inner-join this
#' table, so those areas are absent from their per-capita output rather than
#' wrong in it. Both warn and name them instead of dropping them silently;
#' `options(whep.warn_missing_population = FALSE)` silences that warning.
#'
#' `population_source = "pin_wpp_fallback"` fills the country-years the pin
#' does not reach from [read_wpp_population()], and **only** those: the pin wins
#' wherever both have a value, so turning it on cannot move a denominator that
#' was already published. On the real inputs it adds 44 areas the pin has no row
#' for at all — Réunion, Bhutan, Comoros, Western Sahara, New Caledonia, the
#' French overseas departments and the small island states — and 4,755
#' country-years inside the pin's own year span. Filled rows are stamped
#' `source_pop = "UN WPP 2024"`.
#'
#' It is a gap-filler and not a replacement, because the two sources disagree
#' where they overlap: across 12,309 shared country-years they differ by a
#' median 0.64%, a 95th percentile of 4.4% and a maximum of 81%. That is why
#' the pin keeps every value it has under every composition.
#'
#' `population_source = "pin_wpp_fbs_fallback"` then fills what NEITHER of those
#' reaches from [read_fbs_population()], the FAOSTAT Food Balance Sheet
#' population. That source is keyed on the FAOSTAT area code rather than a
#' present-day ISO3, so it is the only one that reaches a dissolved reporting
#' area: it closes Serbia and Montenegro over 1992-2005 (#862) and Netherlands
#' Antilles over 1961-2010 (#787), the two largest holes in the denominator. It
#' is anti-joined like the WPP fill, so it too cannot move a denominator that
#' was already published.
#'
#' It is the default (#1133). The sources disagree on the value, not just on
#' the coverage. For Serbia and Montenegro in 2000 FAOSTAT gives 10,801,000; a
#' UN WPP 2024 territorial sum for the same ground (`SRB + MNE + XKX`) gives
#' 10,104,000, 6.5% lower; and the `SRB + MNE` sum a successor walk can actually
#' reach today gives 8,311,000, 23% lower, because WPP publishes Kosovo
#' separately and it carries no WHEP area code (#863). Under the default
#' `territory_overlap = "federation"` Serbia and Montenegro keeps the FAOSTAT
#' figure and the Serbia and Montenegro successor rows from UN WPP are dropped
#' in those years, so the federation's denominator covers the same territory,
#' from the same publisher, as the FAOSTAT food divided by it. Measured on the
#' real inputs, the default adds 45 areas to the pin's 190 and changes no value
#' the pin already carries; `"pin"` reproduces the earlier, pin-only table.
#'
#' `population_source = "pin_fbs_fallback"` is FAOSTAT's own population
#' behind the pin, skipping UN WPP. It reaches the two dissolved areas but
#' only 12 of the 45 areas the pin lacks (202 areas against 235), because the
#' Food Balance Sheets do not report Bhutan, Comoros, the French overseas
#' departments or most small island states. Where both FBS and WPP would fill
#' the same country-year they agree to a median of about 1e-6.
#'
#' The UN WPP fill stops at 2023, the last year WPP 2024 publishes as an
#' estimate; 2024-2100 are medium-variant projections and are dropped, with a
#' message, rather than returned as population.
#'
#' Neither fill can overwrite a key the previous source already has, but an
#' anti-join on `(year, polity_code)` cannot see two **different** polities
#' naming the same ground in the same year, and all three sources produce such
#' pairs: the pin reports Czechia inside Czechoslovakia for 1850–1992, the UN
#' WPP fill adds the Soviet, Yugoslav and Belgium-Luxembourg successor states
#' in the federation's own years, and the FBS fill adds Serbia and Montenegro
#' beside the Serbia/Montenegro rows the WPP fill has already added.
#' `territory_overlap` decides which row survives; the overlaps are found from
#' the polities database's `successor` relation, so the answer follows upstream
#' rather than a list kept here (#939).
#'
#' Neither ISO3-keyed source can reach an area whose territory no longer exists,
#' because both are keyed on a present-day ISO3 code. [population_source_reach()]
#' reports which areas that leaves out and whether the polities database's
#' `successor` relation could stand in for them. Against UN WPP 2024's
#' vocabulary, exactly one reporting area outside the Rest-of-World bucket is
#' unreachable by either route: Netherlands Antilles, `ANT-1961-2010`, which
#' carries commodity-balance food in every year from 1961 to 2010 and for which
#' upstream publishes no successor at all (#787). Reachable is not the same as
#' safe to sum — see that function and the note at the top of
#' `R/population_reach.R`.
#'
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) keeps every year the pin covers.
#' @param data Optional named list of pre-loaded inputs to avoid the pin read:
#'   `gdp_population` (either the raw pin with `Year`, `area_code` as ISO3,
#'   `pop` in thousands, or a native `polity_code`-keyed table with `year`/
#'   `Year`, `polity_code`, and `population` in persons or `pop` in thousands),
#'   `wpp_population` (a [read_wpp_population()] output or native `polity_code`
#'   table) and `fbs_population` (a [read_fbs_population()] output or native
#'   `polity_code` table). Falls back to [whep_read_file()] when absent.
#' @param population_source `"pin_wpp_fbs_fallback"` (default), which fills
#'   the polity-years the `gdp-population` pin does not cover from UN WPP and
#'   then what neither reaches from [read_fbs_population()]; `"pin"`, the pin
#'   alone; `"pin_wpp_fallback"`, the pin then UN WPP; or `"pin_fbs_fallback"`,
#'   which fills from [read_fbs_population()] alone and never reads UN WPP.
#' @param territory_overlap Which row survives when two polities describe
#'   overlapping territory in the same year, as a dissolved federation and its
#'   successor states do. Overlaps are found from the polities database's
#'   `successor` relation, transitively.
#'
#'   * `"federation"` (default) keeps the federation's row and drops the
#'     successor states' rows in the years the federation reports. WHEP's own
#'     numerator sits on the federation polity in exactly those years, so this
#'     is the row a per-capita divide can actually use, and the sum over
#'     polities is the territory counted once.
#'   * `"successors"` keeps the successor states and drops the federation. It
#'     is the finer grain, and it does not reproduce the federation's own
#'     figure: on `"pin_wpp_fbs_fallback"` the successor sum runs 1.3% (1961)
#'     to 2.0% (1991) above the USSR pin and falls 14.8% (1961) to 17.5% (1991)
#'     below the Yugoslav SFR pin. Both gaps trace to the external
#'     `gdp-population` builder assigning Republic of Moldova (`MDA`) to `YUG`
#'     instead of `SUN` while omitting Kosovo (`XKX`) from `YUG` (#930), in
#'     addition to WPP's own Kosovo omission on the successor walk (#863). Before
#'     1950 no source has the successors at all, so the federation's population
#'     is lost rather than redistributed. It also removes three polities from
#'     the table outright, because they exist only in the overlapping years:
#'     Czechoslovakia, Serbia and Montenegro (#862), and Netherlands Antilles
#'     (#787).
#'   * `"none"` composes the sources exactly as before and **warns**. Any sum
#'     over polities then double counts; use it only to reproduce a number
#'     published before this argument existed.
#'
#'   The default answers "whose is the USSR's 1961?" the same way
#'   [resolve_polity_lineage()] does on the spatial side (#1004, #1114): its
#'   default `basis = "historical_polity"` places a 1961 Russia row onto
#'   `F228-1945-1991`, the polity the grid support carries that year, and its
#'   alternative `"constant_territory"` keeps the modern reporter, exactly as
#'   `"successors"` does here. The two are complementary, not competing: that
#'   function says which polity's **cells** a row belongs on and moves no value,
#'   while this one says which of two **rows** for one territory survives. The
#'   package therefore has one convention, stated in both places and selectable
#'   in both.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with `year`, `polity_code`, `population` (persons),
#'   `source_pop` and `method_territory_overlap`, one row per polity and year,
#'   sorted by year then `polity_code`, plus the reporting polity metadata
#'   columns below. `source_pop` carries the pin's own vocabulary
#'   (`"Original"`, `"Linear interpolation"`, `"First value carried
#'   backwards"`), joined with `" + "` when pre-split ISO3 codes collapse into
#'   one predecessor polity, or `"UN WPP 2024"` / `"FAOSTAT FBS"` for fallback-
#'   filled rows.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' read_population(example = TRUE)
read_population <- function(
  years = NULL,
  data = list(),
  population_source = c(
    "pin_wpp_fbs_fallback",
    "pin",
    "pin_wpp_fallback",
    "pin_fbs_fallback"
  ),
  territory_overlap = c("federation", "successors", "none"),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_population())
  }
  .pop_validate_data(data)
  years <- .pop_validate_years(years)
  population_source <- rlang::arg_match(population_source)
  territory_overlap <- rlang::arg_match(territory_overlap)
  raw <- data$gdp_population %||% whep_read_file("gdp-population")
  parsed <- .pop_parse(raw, years)
  .pop_report_unmapped(parsed)
  .pop_report_folded(parsed)
  out <- parsed |>
    .pop_summarise_polity() |>
    .pop_fill_from_wpp(population_source, data$wpp_population, years) |>
    .pop_fill_from_fbs(population_source, data$fbs_population, years) |>
    dplyr::arrange(.data$year, .data$polity_code) |>
    .pop_resolve_overlaps(territory_overlap) |>
    .attach_polity_code_metadata(role = "reporting")
  whep_carry_access(out, raw)
}

# ---- Private helpers -------------------------------------------------------

.pop_validate_data <- function(data) {
  if (!is.list(data) || is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a named list of input tables, not
       {.obj_type_friendly {data}}.",
      class = "whep_population_invalid_input"
    )
  }
  invisible(data)
}

.pop_validate_years <- function(years, arg = "years") {
  if (is.null(years)) {
    return(NULL)
  }
  if (
    !is.numeric(years) ||
      any(!is.finite(years)) ||
      any(years != floor(years)) ||
      any(abs(years) > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or a vector of finite whole calendar
       years.",
      class = "whep_population_invalid_input"
    )
  }
  as.integer(years)
}

.pop_validate_tol <- function(val, arg, strict_pos = FALSE) {
  bad <- !is.numeric(val) ||
    length(val) != 1L ||
    !is.finite(val) ||
    (if (strict_pos) val <= 0 else val < 0)
  if (bad) {
    bound <- if (strict_pos) "strictly positive" else "non-negative"
    cli::cli_abort(
      "{.arg {arg}} must be a single finite {bound} number.",
      class = "whep_population_invalid_input"
    )
  }
  as.numeric(val)
}

.pop_check_df <- function(x, arg_name) {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a data frame, not {.obj_type_friendly {x}}.",
      class = "whep_population_invalid_input"
    )
  }
  invisible(x)
}

.pop_as_tibble <- function(x) {
  if (inherits(x, "data.table")) {
    out <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
    return(whep_carry_access(out, x))
  }
  orig <- x
  if (inherits(x, "grouped_df")) {
    x <- dplyr::ungroup(x)
  }
  out <- tibble::as_tibble(x)
  whep_carry_access(out, orig)
}

.pop_parse_year <- function(x) {
  if (is.integer(x)) {
    return(x)
  }
  num <- if (is.numeric(x)) {
    x
  } else {
    suppressWarnings(as.numeric(as.character(x)))
  }
  ok <- is.finite(num) &
    num == floor(num) &
    abs(num) <= .Machine$integer.max
  out <- rep(NA_integer_, length(num))
  if (any(ok)) {
    out[ok] <- as.integer(num[ok])
  }
  out
}

.pop_parse_num <- function(x) {
  if (is.double(x)) {
    return(x)
  }
  if (is.integer(x)) {
    return(as.numeric(x))
  }
  suppressWarnings(as.numeric(as.character(x)))
}

.pop_escape_cli <- function(x) {
  stringr::str_replace_all(x, "([{}])", "\\1\\1")
}

.pop_is_native_input <- function(raw) {
  is.data.frame(raw) &&
    rlang::has_name(raw, "polity_code") &&
    !rlang::has_name(raw, "area_code")
}

# Boundary-1 ingest: parse either a native `polity_code`-keyed table or the raw
# `gdp-population` pin (ISO3 in `area_code`, thousands in `pop`) directly onto
# `(year, polity_code, population)`. Non-positive and missing populations are
# dropped; they are not a meaningful denominator and would produce Inf
# per-capita supply.
.pop_parse <- function(raw, years) {
  .pop_check_df(raw, "gdp_population")
  orig <- raw
  raw <- .pop_as_tibble(raw)
  if (.pop_is_native_input(raw)) {
    return(.pop_parse_native(raw, years) |> whep_carry_access(orig))
  }
  .check_columns(raw, c("Year", "area_code", "pop"), "gdp_population")
  source_pop <- if (rlang::has_name(raw, "Source_pop")) {
    as.character(raw$Source_pop)
  } else {
    rep("pin", nrow(raw))
  }
  out <- raw |>
    dplyr::transmute(
      year = .pop_parse_year(.data$Year),
      iso3c = as.character(.data$area_code),
      population = .pop_parse_num(.data$pop) * .persons_per_thousand(),
      source_pop = .env$source_pop
    ) |>
    dplyr::filter(
      !is.na(.data$year),
      is.finite(.data$population),
      .data$population > 0
    )
  if (!is.null(years)) {
    out <- dplyr::filter(out, .data$year %in% years)
  }
  dplyr::mutate(
    out,
    polity_code = .pop_iso3c_year_to_polity(.data$iso3c, .data$year)
  ) |>
    whep_carry_access(orig)
}

# Native `polity_code`-only ingest path (zero `area_code` column). Accepts
# `year`/`Year`, `polity_code`, and either `population` (persons) or `pop`
# (thousands), plus optional `source_pop`/`Source_pop`.
.pop_parse_native <- function(raw, years) {
  year_col <- if (rlang::has_name(raw, "year")) {
    "year"
  } else if (rlang::has_name(raw, "Year")) {
    "Year"
  } else {
    cli::cli_abort(
      "{.arg gdp_population} must contain a {.field year} or {.field Year}
       column."
    )
  }
  pop_vals <- if (rlang::has_name(raw, "population")) {
    .pop_parse_num(raw$population)
  } else if (rlang::has_name(raw, "pop")) {
    .pop_parse_num(raw$pop) * .persons_per_thousand()
  } else {
    cli::cli_abort(
      "{.arg gdp_population} must contain a {.field population} or
       {.field pop} column."
    )
  }
  source_pop <- if (rlang::has_name(raw, "source_pop")) {
    as.character(raw$source_pop)
  } else if (rlang::has_name(raw, "Source_pop")) {
    as.character(raw$Source_pop)
  } else {
    rep("pin", nrow(raw))
  }
  checked <- .ensure_polity_key(raw, year_col = year_col)
  out <- tibble::tibble(
    year = .pop_parse_year(checked[[year_col]]),
    iso3c = rep(NA_character_, nrow(checked)),
    population = pop_vals,
    source_pop = source_pop,
    polity_code = as.character(checked$polity_code)
  ) |>
    dplyr::filter(
      !is.na(.data$year),
      is.finite(.data$population),
      .data$population > 0
    )
  if (!is.null(years)) {
    out <- dplyr::filter(out, .data$year %in% years)
  }
  whep_carry_access(out, raw)
}

# Boundary-1 ISO3 + year -> `polity_code` resolution with pre-split sibling
# collapse (e.g. SDN+SSD <= 2011 -> SUD-1956-2011; ETH+ERI <= 1992 ->
# ETH-1952-1993).
.pop_iso3c_year_to_polity <- function(iso3c, year) {
  if (length(iso3c) == 0L) {
    return(character(0L))
  }
  raw_code <- .iso3c_year_to_area_code(
    iso3c,
    year,
    collapse_pre_split = TRUE
  )
  if (all(is.na(raw_code))) {
    return(rep(NA_character_, length(iso3c)))
  }
  resolved <- add_polity_code(
    tibble::tibble(..whep_area = raw_code, ..whep_year = as.integer(year)),
    code_column = "..whep_area",
    year_column = "..whep_year",
    polity_code_column = "polity_code"
  )
  as.character(resolved$polity_code)
}

# Fast per-(year, polity_code) reduction: >99% of keys carry a single row and
# bypass per-group `.pop_collapse_source()` completely.
.pop_summarise_polity <- function(parsed) {
  yr <- .pop_parse_year(parsed$year)
  keep <- !is.na(parsed$polity_code) & !is.na(yr)
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = integer(0L),
      polity_code = character(0L),
      population = numeric(0L),
      source_pop = character(0L)
    )
    return(whep_carry_access(empty, parsed))
  }
  dt <- data.table::data.table(
    year = yr[keep],
    polity_code = as.character(parsed$polity_code[keep]),
    population = .pop_parse_num(parsed$population[keep]),
    source_pop = as.character(parsed$source_pop[keep])
  )
  key_cols <- c("year", "polity_code")
  dup <- duplicated(dt, by = key_cols) |
    duplicated(dt, by = key_cols, fromLast = TRUE)
  if (any(dup)) {
    dup_dt <- dt[dup]
    dup_agg <- dup_dt[,
      list(
        population = sum(population),
        source_pop = .pop_collapse_source(.SD[["source_pop"]])
      ),
      by = c("year", "polity_code")
    ]
    dt <- data.table::rbindlist(list(dt[!dup], dup_agg), use.names = TRUE)
  }
  out <- tibble::new_tibble(.subset(dt, seq_along(dt)), nrow = nrow(dt))
  whep_carry_access(out, parsed)
}

# A predecessor polity row can sum several ISO3 codes whose provenance differs,
# so the summary keeps every distinct value rather than the first. Reporting one
# would hide that half a row is interpolated.
.pop_collapse_source <- function(source_pop) {
  vals <- sort(unique(as.character(source_pop[!is.na(source_pop)])))
  if (length(vals) == 0L) {
    return(NA_character_)
  }
  paste(vals, collapse = " + ")
}

# `pin_wpp_fallback`: fill ONLY the polity-years the pin does not reach, from
# the UN WPP reader, stamped in the pin's own vocabulary so a filled row can
# never be mistaken for a pinned one. The pin always wins where both have a
# value, so turning this on cannot move a denominator that was already
# published -- it can only add one that was missing. On the real inputs that is
# 44 areas the pin has no row for at all (Reunion, Bhutan, Comoros, Western
# Sahara, New Caledonia, the French overseas departments and the small island
# states) and 4,755 country-years inside the pin's own year span.
#
# The two sources are NOT interchangeable where they overlap: across 12,309
# shared country-years they differ by a median 0.64%, a 95th percentile of
# 4.4%, and up to 81%. That is the reason this is a gap-filler and not a
# replacement.
.pop_fill_from_wpp <- function(pinned, population_source, wpp, years) {
  if (!population_source %in% c("pin_wpp_fallback", "pin_wpp_fbs_fallback")) {
    return(pinned)
  }
  wpp <- wpp %||% read_wpp_population(years = years)
  .pop_check_df(wpp, "data$wpp_population")
  .check_columns(wpp, c("year", "population"), "data$wpp_population")
  wpp_res <- .ensure_polity_key(wpp)
  wpp_yr <- .pop_parse_year(wpp_res$year)
  wpp_pop <- .pop_parse_num(wpp_res$population)
  keep <- !is.na(wpp_res$polity_code) &
    !is.na(wpp_yr) &
    is.finite(wpp_pop) &
    wpp_pop > 0
  if (!is.null(years)) {
    keep <- keep & (wpp_yr %in% years)
  }
  if (!any(keep)) {
    return(whep_carry_access(pinned, wpp))
  }
  w_dt <- data.table::data.table(
    year = wpp_yr[keep],
    polity_code = as.character(wpp_res$polity_code[keep]),
    population = wpp_pop[keep]
  )
  key_cols <- c("year", "polity_code")
  if (anyDuplicated(w_dt, by = key_cols) > 0L) {
    w_dt <- w_dt[,
      lapply(.SD, sum),
      by = c("year", "polity_code"),
      .SDcols = "population"
    ]
  }
  if (nrow(pinned) > 0L) {
    pin_keys <- data.table::data.table(
      year = as.integer(pinned$year),
      polity_code = as.character(pinned$polity_code)
    )
    w_dt <- w_dt[!pin_keys, on = c("year", "polity_code")]
  }
  if (nrow(w_dt) == 0L) {
    return(whep_carry_access(pinned, wpp))
  }
  fill <- tibble::new_tibble(
    list(
      year = w_dt[["year"]],
      polity_code = w_dt[["polity_code"]],
      population = w_dt[["population"]],
      source_pop = rep("UN WPP 2024", nrow(w_dt))
    ),
    nrow = nrow(w_dt)
  )
  dplyr::bind_rows(pinned, .pop_drop_wpp_projections(fill)) |>
    whep_carry_access(pinned, wpp)
}

# UN WPP 2024 ships its estimates (1950-2023) and its medium-variant
# projections (2024-2100) in one file with nothing marking which is which. A
# projection is not a measured population, the pin stops at 2021, and nothing
# in WHEP has a numerator past 2023, so a projected fill row could only be a
# denominator with no numerator or a silently 2100-inclusive world sum (#1133).
# The cut-off is the publisher's: "estimates, 1950-2023, and projections
# (medium scenario), 2024-2100" (United Nations, Department of Economic and
# Social Affairs, Population Division (2024). World Population Prospects 2024:
# Summary of Results, figure notes). On the real inputs this drops 17,710 rows.
.pop_drop_wpp_projections <- function(fill) {
  last <- .wpp_last_estimate_year()
  projected <- !is.na(fill$year) & fill$year > last
  if (any(projected)) {
    n <- sum(projected)
    cli::cli_inform(c(
      "Dropped {n} UN WPP fill row{?s} after {last}.",
      "i" = "WPP 2024 years from {last + 1L} on are medium-variant
             projections, not estimates."
    ))
  }
  keep <- !is.na(fill$year) & !projected
  whep_carry_access(fill[keep, , drop = FALSE], fill)
}

.wpp_last_estimate_year <- function() {
  2023L
}

# `pin_wpp_fbs_fallback`: after the WPP fill, fill what is STILL missing from
# the FAOSTAT Food Balance Sheets. This is the only source that is not keyed on
# a present-day ISO3, so it is the only one that can reach a dissolved
# reporting area: Serbia and Montenegro (1992-2005, 110 Mt of food, #862) and
# Netherlands Antilles (1961-2010, #787) are exactly the two holes
# `population_source_reach()` reports and exactly what this closes. Like the
# WPP fill it is anti-joined, so it can only add a denominator that was
# missing, never move one that was published.
#
# It is NOT interchangeable with the other two, and the disagreement is a
# vintage one rather than noise: FAOSTAT gives Serbia and Montenegro 10,801,000
# in 2000, while a UN WPP 2024 territorial sum for the same ground
# (`SRB + MNE + XKX`) gives 10,104,000 -- 6.5% apart -- and the `SRB + MNE` sum
# the successor walk can actually reach today gives 8,311,000, 23% apart (#863).
# Which of those a dissolved federation should get is settled by
# `territory_overlap`: the default `"federation"` keeps this FAOSTAT row on the
# same territory as the FAOSTAT food it divides (#1133).
.pop_fill_from_fbs <- function(filled, population_source, fbs, years) {
  if (!population_source %in% c("pin_wpp_fbs_fallback", "pin_fbs_fallback")) {
    return(filled)
  }
  fbs <- fbs %||% read_fbs_population(years = years)
  .pop_check_df(fbs, "data$fbs_population")
  .check_columns(fbs, c("year", "population"), "data$fbs_population")
  fbs_res <- .ensure_polity_key(fbs)
  fbs_yr <- .pop_parse_year(fbs_res$year)
  fbs_pop <- .pop_parse_num(fbs_res$population)
  keep <- !is.na(fbs_res$polity_code) &
    !is.na(fbs_yr) &
    is.finite(fbs_pop) &
    fbs_pop > 0
  if (!is.null(years)) {
    keep <- keep & (fbs_yr %in% years)
  }
  if (!any(keep)) {
    return(whep_carry_access(filled, fbs))
  }
  f_dt <- data.table::data.table(
    year = fbs_yr[keep],
    polity_code = as.character(fbs_res$polity_code[keep]),
    population = fbs_pop[keep]
  )
  key_cols <- c("year", "polity_code")
  if (anyDuplicated(f_dt, by = key_cols) > 0L) {
    f_dt <- f_dt[,
      lapply(.SD, sum),
      by = c("year", "polity_code"),
      .SDcols = "population"
    ]
  }
  if (nrow(filled) > 0L) {
    fil_keys <- data.table::data.table(
      year = as.integer(filled$year),
      polity_code = as.character(filled$polity_code)
    )
    f_dt <- f_dt[!fil_keys, on = c("year", "polity_code")]
  }
  if (nrow(f_dt) == 0L) {
    return(whep_carry_access(filled, fbs))
  }
  fill <- tibble::new_tibble(
    list(
      year = f_dt[["year"]],
      polity_code = f_dt[["polity_code"]],
      population = f_dt[["population"]],
      source_pop = rep("FAOSTAT FBS", nrow(f_dt))
    ),
    nrow = nrow(f_dt)
  )
  dplyr::bind_rows(filled, fill) |>
    whep_carry_access(filled, fbs)
}

# ---- Two polities, one territory -------------------------------------------

# Resolve the territorial overlaps of the composed table and stamp the choice.
#
# Which row survives is a science decision and the reason this is an argument
# rather than a fixed rule: `"federation"` keeps the row WHEP's own numerator is
# reported on, `"successors"` keeps the finer grain and understates the
# federation, `"none"` keeps both and warns. See the `territory_overlap`
# documentation for the numbers behind each.
.pop_resolve_overlaps <- function(filled, territory_overlap) {
  overlaps <- .pop_overlap_pairs(filled)
  .pop_report_overlaps(filled, overlaps, territory_overlap)
  dropped <- switch(
    territory_overlap,
    federation = dplyr::distinct(
      overlaps,
      .data$year,
      polity_code = .data$successor_polity_code
    ),
    successors = dplyr::distinct(
      overlaps,
      .data$year,
      polity_code = .data$federation_polity_code
    ),
    none = NULL
  )
  out <- if (is.null(dropped) || nrow(dropped) == 0L) {
    filled
  } else {
    dplyr::anti_join(
      filled,
      dropped,
      by = c("year", "polity_code"),
      na_matches = "never"
    )
  }
  dplyr::mutate(out, method_territory_overlap = .env$territory_overlap) |>
    whep_carry_access(filled)
}

# The (year, federation polity, successor polity) triples the table carries,
# from the polities database's `successor` relation.
#
# Keyed on `polity_code` (routed parts mapped to their container polity via
# `.routed_part_container()`). Distinctness on `polity_code` guarantees a
# polity never overlaps itself while flagging any two distinct polities
# reporting the same ground in the same year.
.pop_overlap_pairs <- function(filled) {
  empty <- tibble::tibble(
    year = integer(),
    federation_polity_code = character(),
    successor_polity_code = character()
  )
  live <- .pop_as_tibble(filled) |>
    dplyr::filter(!is.na(.data$year), !is.na(.data$polity_code)) |>
    dplyr::distinct(.data$year, .data$polity_code)
  if (nrow(live) == 0L) {
    return(empty)
  }
  live <- dplyr::mutate(
    live,
    reporting_polity_code = .routed_part_container(
      .data$polity_code,
      .data$year
    )
  )
  descendants <- .polity_descendant_map(live$reporting_polity_code)
  succ <- unlist(descendants, use.names = FALSE)
  edges <- tibble::tibble(
    reporting_polity_code = rep(names(descendants), lengths(descendants)),
    successor_polity = if (is.null(succ)) character() else as.character(succ)
  )
  live |>
    dplyr::inner_join(
      edges,
      by = "reporting_polity_code",
      na_matches = "never",
      relationship = "many-to-many"
    ) |>
    dplyr::inner_join(
      dplyr::select(
        live,
        "year",
        successor_polity_code = "polity_code",
        successor_polity = "reporting_polity_code"
      ),
      by = c("year", "successor_polity"),
      na_matches = "never",
      relationship = "many-to-many"
    ) |>
    dplyr::filter(.data$polity_code != .data$successor_polity_code) |>
    dplyr::distinct(
      .data$year,
      federation_polity_code = .data$polity_code,
      .data$successor_polity_code
    )
}

# Say which overlaps were found, which side survived, and how much population
# moved. Under `"none"` it warns instead of informing: nothing is repaired
# there, so every sum over polities double counts and that is the one outcome a
# caller must not learn from a footnote.
.pop_report_overlaps <- function(filled, overlaps, territory_overlap) {
  if (nrow(overlaps) == 0L) {
    return(invisible(NULL))
  }
  groups <- .pop_overlap_groups(overlaps)
  share <- .pop_overlap_share(filled, overlaps, territory_overlap)
  headline <- "{nrow(groups)} polit{?y/ies} in the population table
               {?carries/carry} territory another polity also reports in the
               same year."
  detail <- switch(
    territory_overlap,
    federation = "Kept the federation and dropped the successor rows in its own
                  years: {.val {share}}% of the population in the years
                  affected.",
    successors = "Kept the successor states and dropped the federation rows:
                  {.val {share}}% of the population in the years affected.",
    none = "{.code territory_overlap = \"none\"}, so both sides are kept and
            any sum over polities double counts {.val {share}}% of the
            population in the years affected."
  )
  emit <- if (territory_overlap == "none") cli::cli_warn else cli::cli_inform
  emit(c(
    i = headline,
    stats::setNames(.pop_escape_cli(groups$label), rep("*", nrow(groups))),
    i = detail
  ))
  invisible(NULL)
}

# One "Name (polity_code, y0-y1) over code, code" bullet per federation polity.
# The display name is attached here from `whep::polity_regions`, at the
# reporting stage only.
.pop_overlap_groups <- function(overlaps) {
  if (nrow(overlaps) == 0L) {
    return(tibble::tibble(
      federation_polity_code = character(),
      label = character()
    ))
  }
  groups <- split(overlaps, overlaps$federation_polity_code)
  feds <- sort(names(groups))
  pr <- whep::polity_regions
  pnames <- pr$polity_name[match(feds, pr$polity_code)]
  labels <- vapply(
    seq_along(feds),
    function(i) {
      g <- groups[[feds[[i]]]]
      succs <- paste(sort(unique(g$successor_polity_code)), collapse = ", ")
      paste0(
        dplyr::coalesce(pnames[[i]], "unnamed polity"),
        " (",
        feds[[i]],
        ", ",
        min(g$year),
        "-",
        max(g$year),
        ") over ",
        succs
      )
    },
    character(1L)
  )
  tibble::tibble(
    federation_polity_code = feds,
    label = labels
  )
}

# The share of the population in the affected years that the losing side
# carries. Measured against those years only: diluting it over a table that
# runs to 2100 would make a 30% duplication read as a rounding error.
.pop_overlap_share <- function(filled, overlaps, territory_overlap) {
  losing <- if (territory_overlap == "successors") {
    dplyr::distinct(
      overlaps,
      .data$year,
      polity_code = .data$federation_polity_code
    )
  } else {
    dplyr::distinct(
      overlaps,
      .data$year,
      polity_code = .data$successor_polity_code
    )
  }
  in_range <- dplyr::filter(filled, .data$year %in% unique(overlaps$year))
  pop_vals <- in_range$population
  total <- sum(pop_vals[is.finite(pop_vals)])
  dup_vals <- dplyr::semi_join(
    in_range,
    losing,
    by = c("year", "polity_code"),
    na_matches = "never"
  )$population
  duplicated <- sum(dup_vals[is.finite(dup_vals)])
  if (is.finite(total) && total > 0) {
    signif(100 * duplicated / total, 3)
  } else {
    NA_real_
  }
}

# Name the ISO3 codes that carry population but resolve to no `polity_code`.
# These are the pin's regional residuals; anything else appearing here is a
# genuine crosswalk gap worth knowing about.
.pop_report_unmapped <- function(parsed) {
  unmapped <- dplyr::filter(
    parsed,
    is.na(.data$polity_code),
    !is.na(.data$iso3c)
  )
  if (nrow(unmapped) == 0L) {
    return(invisible(NULL))
  }
  codes <- sort(unique(unmapped$iso3c))
  pop_all <- parsed$population
  pop_unmap <- unmapped$population
  total <- sum(pop_all[is.finite(pop_all)])
  share <- if (is.finite(total) && total > 0) {
    sum(pop_unmap[is.finite(pop_unmap)]) / total
  } else {
    NA_real_
  }
  cli::cli_inform(c(
    i = "Dropped {length(codes)} population code{?s} with no
         {.field polity_code}: {.val {codes}}.",
    i = "{round(100 * share, 2)}% of the population in range; the result is a
         countries-only total, not a world total."
  ))
  invisible(NULL)
}

# Name the `polity_code` rows that receive more than one ISO3 code (e.g.
# pre-split sibling collapse onto a predecessor polity), so that a reader is
# told which output rows sum several ISO3 series.
.pop_report_folded <- function(parsed) {
  cells <- .pop_folded_cells(parsed)
  if (nrow(cells) == 0L) {
    return(invisible(NULL))
  }
  buckets <- .pop_folded_buckets(cells)
  pop_all <- parsed$population
  pop_cells <- cells$population
  total <- sum(pop_all[is.finite(pop_all)])
  share <- if (is.finite(total) && total > 0) {
    sum(pop_cells[is.finite(pop_cells)]) / total
  } else {
    NA_real_
  }
  cli::cli_inform(c(
    i = "Folded {sum(buckets$n_iso3)} ISO3 code{?s} into {nrow(buckets)}
         predecessor {.field polity_code} row{?s}: {buckets$label}.",
    i = "{round(100 * share, 2)}% of the population in range sits on a row that
         sums several ISO3 series into one historical polity."
  ))
  invisible(NULL)
}

# The rows the pre-split collapse actually merges, counted per year: a polity
# with a single ISO3 member in a given year is that territory's own row.
.pop_folded_cells <- function(parsed) {
  parsed_tbl <- .pop_as_tibble(parsed)
  keep <- !is.na(parsed_tbl$polity_code) &
    !is.na(parsed_tbl$iso3c) &
    !is.na(parsed_tbl$year)
  sub <- parsed_tbl[keep, , drop = FALSE]
  if (nrow(sub) == 0L) {
    sub$n_iso3 <- integer(0L)
    return(whep_carry_access(sub, parsed))
  }
  key_dt <- data.table::data.table(
    year = sub$year,
    polity_code = sub$polity_code
  )
  dup <- duplicated(key_dt) | duplicated(key_dt, fromLast = TRUE)
  if (!any(dup)) {
    out <- sub[0L, , drop = FALSE]
    out$n_iso3 <- integer(0L)
    return(whep_carry_access(out, parsed))
  }
  cand <- sub[dup, , drop = FALSE]
  dt <- data.table::data.table(
    year = cand$year,
    polity_code = cand$polity_code,
    iso3c = cand$iso3c
  )
  dt[, "n_iso3" := data.table::uniqueN(iso3c), by = c("year", "polity_code")]
  n_iso <- dt[["n_iso3"]]
  out <- cand[n_iso > 1L, , drop = FALSE]
  out$n_iso3 <- as.integer(n_iso[n_iso > 1L])
  whep_carry_access(out, parsed)
}

# One row per polity code that sums multiple ISO3 series, naming its members
# over the whole range in hand, for the message.
.pop_folded_buckets <- function(cells) {
  if (nrow(cells) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      n_iso3 = integer(),
      codes = character(),
      label = character()
    ))
  }
  groups <- split(cells$iso3c, cells$polity_code)
  pols <- sort(names(groups))
  n_iso3 <- unname(vapply(
    pols,
    function(p) length(unique(groups[[p]])),
    integer(1L)
  ))
  codes <- unname(vapply(
    pols,
    function(p) paste(sort(unique(groups[[p]])), collapse = " + "),
    character(1L)
  ))
  tibble::tibble(
    polity_code = pols,
    n_iso3 = n_iso3,
    codes = codes,
    label = paste0(pols, " (", codes, ")")
  )
}

# ---- The denominator a per-capita divide could not find --------------------

# Warn about the polity-years (or transitional area-years) a per-capita divide
# drops for lack of a population row, naming them and the share of the quantity
# that goes with them.
#
# `build_food_supply()` and `build_n_percapita()` both inner-join the population
# table, so an uncovered territory is not understated -- it is absent, and the
# output looks complete. Until this warned, the only diagnostics were the two
# messages above, and neither can see the omission (#543).
.warn_missing_population <- function(
  agg,
  population,
  mass_col,
  quantity
) {
  if (!isTRUE(getOption("whep.warn_missing_population", TRUE))) {
    return(invisible(NULL))
  }
  dropped <- .missing_denominator_rows(agg, population, mass_col)
  if (nrow(dropped) == 0L) {
    return(invisible(dropped))
  }
  agg_vals <- .pop_parse_num(agg[[mass_col]])
  total <- sum(agg_vals[is.finite(agg_vals)])
  dropped_vals <- dropped$mass
  share <- if (is.finite(total) && total > 0) {
    sum(dropped_vals[is.finite(dropped_vals)]) / total
  } else {
    NA_real_
  }
  cli::cli_warn(c(
    "!" = "{nrow(dropped)} area{?s} carrying {quantity}
           {cli::qty(nrow(dropped))}{?has/have} no population
           row, so {cli::qty(sum(dropped$area_years))}
           {sum(dropped$area_years)} area-year{?s} {?is/are} dropped from the
           per-capita output rather than reported.",
    stats::setNames(.pop_escape_cli(dropped$label), rep("*", nrow(dropped))),
    "i" = "{.val {signif(100 * share, 3)}}% of the {quantity} in range goes
           with them. See {.fun read_population} for what the denominator
           covers.",
    "i" = "{.code read_population()} fills the pin's gaps from UN WPP and then
           the FAOSTAT Food Balance Sheets by default; a table read with
           {.code population_source = \"pin\"} has neither fill."
  ))
  invisible(dropped)
}

# Polities in `agg` with no `(year, polity_code)` match in `population`,
# heaviest first. Uses base aggregation so year-free reporting does not add a
# territorial grouping to `join_audit`.
.missing_denominator_rows <- function(agg, population, mass_col) {
  .pop_check_df(agg, "agg")
  .pop_check_df(population, "population")
  if (!rlang::is_string(mass_col)) {
    cli::cli_abort(
      "{.arg mass_col} must be a single column name.",
      class = "whep_population_invalid_input"
    )
  }
  .check_columns(agg, c("year", "polity_code", mass_col), "agg")
  .check_columns(population, c("year", "polity_code"), "population")
  empty <- tibble::tibble(
    polity_code = character(),
    mass = numeric(),
    area_years = integer(),
    label = character()
  )
  if (nrow(agg) == 0L) {
    return(empty)
  }
  if (nrow(population) > 0L) {
    pop_yr <- .pop_parse_year(population$year)
    pop_pol <- as.character(population$polity_code)
    pop_ok <- !is.na(pop_yr) & !is.na(pop_pol)
    if (any(pop_ok)) {
      agg_dt <- data.table::data.table(
        year = .pop_parse_year(agg$year),
        polity_code = as.character(agg$polity_code),
        row_id = seq_len(nrow(agg))
      )
      pop_dt <- unique(data.table::data.table(
        year = pop_yr[pop_ok],
        polity_code = pop_pol[pop_ok]
      ))
      miss_dt <- agg_dt[!pop_dt, on = c("year", "polity_code")]
      miss_idx <- miss_dt[["row_id"]]
    } else {
      miss_idx <- seq_len(nrow(agg))
    }
  } else {
    miss_idx <- seq_len(nrow(agg))
  }
  if (length(miss_idx) == 0L) {
    return(empty)
  }
  miss <- agg[miss_idx, , drop = FALSE]
  grp_key <- factor(as.character(miss$polity_code), exclude = NULL)
  groups <- split(.pop_parse_num(miss[[mass_col]]), grp_key)
  codes <- levels(grp_key)
  mass <- vapply(
    groups,
    function(v) sum(v[is.finite(v)]),
    numeric(1L)
  )
  counts <- lengths(groups)
  ord <- order(mass, decreasing = TRUE)
  codes <- unname(codes[ord])
  mass <- unname(mass[ord])
  counts <- unname(counts[ord])
  pr <- whep::polity_regions
  pnames <- pr$polity_name[match(codes, pr$polity_code, incomparables = NA)]
  disp_name <- dplyr::coalesce(pnames, codes, "unmapped polity")
  disp_code <- dplyr::coalesce(codes, "NA")
  labels <- paste0(
    disp_name,
    " (",
    disp_code,
    ", ",
    counts,
    " ",
    dplyr::if_else(counts == 1L, "polity-year", "polity-years"),
    ")"
  )
  tibble::tibble(
    polity_code = codes,
    mass = mass,
    area_years = as.integer(counts),
    label = labels
  )
}

# A real read_population() slice: the five largest polities in 2010, with the
# pin's thousands already converted to persons.
.example_population <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "CHN-1950-2025", 1348191400,
    2010L, "IND-1949-2025", 1240613600,
    2010L, "USA-1959-2025", 311182800,
    2010L, "IDN-2002-2025", 244016200,
    2010L, "BRA-1909-2025", 196353500
  ) |>
    dplyr::mutate(method_territory_overlap = "federation") |>
    .attach_polity_code_metadata(role = "reporting")
}

# ---- Pin integrity diagnostic (#930) ---------------------------------------

# Audit a raw `gdp-population` pin table for the four builder defects traced in
# #930: cross-source divergence against a reference population table (such as
# `read_fbs_population()`), Maddison ~2x federation double-counting
# (`pop_Madison / pop`), summed per-capita `GDPpc` diverging from `GD_pc`, and
# embedded federation/successor overlaps (`CZE` inside `CSK`).
.check_gdp_population_pin <- function(
  raw,
  reference = NULL,
  years = NULL,
  pop_tol = 0.05,
  madison_ratio_max = 1.5,
  gdppc_tol = 0.05
) {
  years <- .pop_validate_years(years)
  pop_tol <- .pop_validate_tol(pop_tol, "pop_tol")
  madison_ratio_max <- .pop_validate_tol(
    madison_ratio_max,
    "madison_ratio_max",
    strict_pos = TRUE
  )
  gdppc_tol <- .pop_validate_tol(gdppc_tol, "gdppc_tol")
  parsed <- .pop_parse(raw, years)
  pin_pol <- parsed |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::summarise(
      population = sum(.data$population),
      .by = c("year", "polity_code")
    )
  ref_outliers <- .pop_pin_check_reference(pin_pol, reference, pop_tol)
  mad_dups <- .pop_pin_ratio_summary(
    raw,
    num_col = "pop_Madison",
    den_col = "pop",
    years = years,
    flag_fn = function(r) r > madison_ratio_max
  )
  gdppc_bad <- .pop_pin_ratio_summary(
    raw,
    num_col = "GDPpc",
    den_col = "GD_pc",
    years = years,
    flag_fn = function(r) abs(r - 1) > gdppc_tol
  )
  overlaps <- .pop_overlap_pairs(pin_pol)
  list(
    ok = nrow(ref_outliers) == 0L &&
      nrow(mad_dups) == 0L &&
      nrow(gdppc_bad) == 0L &&
      nrow(overlaps) == 0L,
    reference_outliers = ref_outliers,
    madison_double_count = mad_dups,
    gdppc_sum_corruption = gdppc_bad,
    territory_overlaps = overlaps
  )
}

# Compare parsed pin totals against a reference population table on
# `(year, polity_code)` and return polities whose median ratio departs from 1
# by more than `pop_tol`. Uses base `split()` so year-free reporting does not
# add a territorial grouping to `join_audit`.
.pop_pin_check_reference <- function(pin_pol, reference, pop_tol) {
  empty <- tibble::tibble(
    polity_code = character(),
    n_years = integer(),
    min_year = integer(),
    max_year = integer(),
    median_ratio = numeric(),
    max_rel_diff = numeric()
  )
  if (is.null(reference)) {
    return(empty)
  }
  .pop_check_df(reference, "reference")
  .check_columns(reference, c("year", "population"), "reference")
  ref_pol <- .ensure_polity_key(reference) |>
    .pop_as_tibble() |>
    dplyr::mutate(
      year = .pop_parse_year(.data$year),
      population = .pop_parse_num(.data$population)
    ) |>
    dplyr::filter(
      !is.na(.data$polity_code),
      !is.na(.data$year),
      is.finite(.data$population),
      .data$population > 0
    ) |>
    dplyr::summarise(
      ref_population = sum(.data$population),
      .by = c("year", "polity_code")
    )
  pin_clean <- .pop_as_tibble(pin_pol) |>
    dplyr::mutate(
      year = .pop_parse_year(.data$year),
      population = .pop_parse_num(.data$population)
    ) |>
    dplyr::filter(
      !is.na(.data$polity_code),
      !is.na(.data$year),
      is.finite(.data$population),
      .data$population > 0
    )
  joined <- dplyr::inner_join(
    pin_clean,
    ref_pol,
    by = c("year", "polity_code"),
    na_matches = "never"
  ) |>
    dplyr::filter(
      is.finite(.data$ref_population),
      .data$ref_population > 0
    ) |>
    dplyr::mutate(ratio = .data$population / .data$ref_population) |>
    dplyr::filter(is.finite(.data$ratio))
  if (nrow(joined) == 0L) {
    return(empty)
  }
  groups <- split(joined, joined$polity_code)
  pols <- names(groups)
  med <- unname(vapply(
    groups,
    function(g) stats::median(g$ratio),
    numeric(1L)
  ))
  keep <- !is.na(med) & abs(med - 1) > pop_tol
  if (!any(keep)) {
    return(empty)
  }
  groups <- groups[keep]
  pols <- pols[keep]
  med <- med[keep]
  out <- tibble::tibble(
    polity_code = pols,
    n_years = unname(vapply(groups, nrow, integer(1L))),
    min_year = unname(vapply(
      groups,
      function(g) as.integer(min(g$year)),
      integer(1L)
    )),
    max_year = unname(vapply(
      groups,
      function(g) as.integer(max(g$year)),
      integer(1L)
    )),
    median_ratio = med,
    max_rel_diff = unname(vapply(
      groups,
      function(g) max(abs(g$ratio - 1)),
      numeric(1L)
    ))
  )
  out[order(abs(out$median_ratio - 1), decreasing = TRUE), , drop = FALSE]
}

# Flag `area_code` series where `num_col / den_col` fails `flag_fn` (e.g.
# Maddison 2x double-counting or summed per-capita `GDPpc` vs `GD_pc`).
.pop_pin_ratio_summary <- function(raw, num_col, den_col, years, flag_fn) {
  empty <- tibble::tibble(
    area_code = character(),
    n_years = integer(),
    min_year = integer(),
    max_year = integer(),
    min_ratio = numeric(),
    max_ratio = numeric()
  )
  needed <- c("Year", "area_code", num_col, den_col)
  if (!all(needed %in% names(raw))) {
    return(empty)
  }
  yr <- .pop_parse_year(raw[["Year"]])
  code <- as.character(raw[["area_code"]])
  num <- .pop_parse_num(raw[[num_col]])
  den <- .pop_parse_num(raw[[den_col]])
  ok <- !is.na(yr) &
    !is.na(code) &
    nzchar(code) &
    is.finite(num) &
    is.finite(den) &
    num > 0 &
    den > 0
  if (!is.null(years)) {
    ok <- ok & (yr %in% years)
  }
  if (!any(ok)) {
    return(empty)
  }
  ratio <- num[ok] / den[ok]
  bad <- flag_fn(ratio)
  bad <- !is.na(bad) & as.logical(bad)
  if (!any(bad)) {
    return(empty)
  }
  flagged <- tibble::tibble(
    area_code = code[ok][bad],
    year = yr[ok][bad],
    ratio = ratio[bad]
  )
  groups <- split(flagged, flagged$area_code)
  out <- tibble::tibble(
    area_code = names(groups),
    n_years = unname(vapply(groups, nrow, integer(1L))),
    min_year = unname(vapply(
      groups,
      function(g) as.integer(min(g$year)),
      integer(1L)
    )),
    max_year = unname(vapply(
      groups,
      function(g) as.integer(max(g$year)),
      integer(1L)
    )),
    min_ratio = unname(vapply(groups, function(g) min(g$ratio), numeric(1L))),
    max_ratio = unname(vapply(groups, function(g) max(g$ratio), numeric(1L)))
  )
  out[order(out$max_ratio, decreasing = TRUE), , drop = FALSE]
}
