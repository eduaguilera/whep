# National population on WHEP area codes, the denominator every per-capita
# quantity in the package needs (the SJOS-N nourishment axis via
# build_food_supply(), and build_n_percapita()).
#
# The `gdp-population` pin is keyed by ISO3 in a column named `area_code`,
# which is NOT the numeric area_code the rest of the package uses, and its
# `pop` column is in THOUSANDS. Both conversions were the reason the nourishment
# axis had never been run on real data (#450): every consumer wants
# (year, area_code, population) with a numeric code and persons.
#
# The pin also carries five regional residual aggregates (RAFR "Africa Other",
# RASI, REUR, RLAM, ROCE). They are not countries and have no numeric code, so
# they are dropped -- with a message naming them and their population, because a
# silent drop here is the difference between a world total and a countries-only
# total.
#
# The second regrouping is deliberate: `polity_area_code` is a bucket, not an
# identity, so several ISO3 codes can share one code and are summed into one
# row. Since WHEP models the reporting members of bucket 999 in their own right
# (#628), the only fold the real pin still exercises by default is Sudan plus
# South Sudan on 206 "Sudan (former)" from 2012 on; restoring the Rest-of-World
# fold with `options(whep.unfold_rest_of_world = "none")` puts Syria, North
# Macedonia, Palestine, Eswatini, Equatorial Guinea and French Guiana back on
# 999. A row is therefore not always one country, which is why
# `.pop_report_folded()` names it (#482).
#
# COVERAGE, which is the other half of the same story (#543). The pin does not
# reach every area WHEP models: measured on the real pin, 190 of the 256 area
# codes the crosswalk resolves get a population row and 66 get none. The two
# per-capita consumers -- `build_food_supply()` and `build_n_percapita()` --
# inner-join this table, so an area with no row does not come out understated,
# it does not come out at all. `.warn_missing_population()` lives here and is
# called from both, because the omission is a property of the denominator and
# neither `.pop_report_unmapped()` (which measures its drops against WORLD
# population, 0.07%) nor `.pop_report_folded()` can see which uncovered area
# actually reports food.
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
# default: area 186 keeps its FAOSTAT row (10,801,000 in 2000, Kosovo
# included) and the WPP `272`/`273` rows that would sum to 8.3 M are dropped.
# That is the same territory, and the same publisher, as the FAOSTAT food the
# per-capita divide puts over it. `"pin"` stays selectable to reproduce an
# earlier number.
#
# TERRITORIAL OVERLAP, which no anti-join on `(year, area_code)` can see
# (#939). Both fills refuse to overwrite a key that is already present, and
# that is verifiable: across the 28,814 keys the pin produces, both fills return
# a bitwise-identical slice. It does not follow that the composed table is free
# of duplicates, because two DIFFERENT codes can name the same ground in the
# same year. Three shapes were measured on the real inputs:
#
# * The pin itself carries `CSK` (1850-1992) and `CZE` (1850-2021), so the
#   DEFAULT source already reports Czechia inside Czechoslovakia for 143 years
#   -- 9,570,406 persons in 1961, 0.31% of its own world sum.
# * The WPP fill adds Russia, Ukraine, Kazakhstan, ... for 1950-1991 beside the
#   pin's `228 USSR`; Belgium and Luxembourg for 1950-1999 beside `15
#   Belgium-Luxembourg`; the Yugoslav successors beside `248`; Slovakia beside
#   `51`. 1961 came out 8.2% high on that alone.
# * The FBS fill adds `186 Serbia and Montenegro` for 1992-2005 while the WPP
#   fill has already added `272 Serbia` and `273 Montenegro` for the same
#   years, and `151 Netherlands Antilles` beside WPP's `279 Curacao`.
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

#' Read national population on WHEP area codes.
#'
#' @description
#' Reads the `gdp-population` pin and returns population per country and year on
#' the numeric `area_code` the rest of the package uses. The pin is keyed by
#' ISO3 (in a column confusingly also called `area_code`) and reports population
#' in thousands; both are converted here, so consumers such as
#' [build_food_supply()] and [build_n_percapita()] get the
#' `year`/`area_code`/`population` contract they document.
#'
#' Regional residual aggregates in the pin (`RAFR`, `RASI`, `REUR`, `RLAM`,
#' `ROCE`) are not countries and carry no numeric code. They are dropped and
#' reported rather than silently discarded, since their omission is what makes
#' the result a countries-only total rather than a world total.
#'
#' `area_code` here is `polity_area_code`, which is a **bucket, not an
#' identity**: several ISO3 codes can share one code, and this function sums
#' them, so some rows are aggregates of more than one territory. WHEP models the
#' reporting members of bucket 999 in their own right, so with the real pin and
#' the default options the only such row is code 206 "Sudan (former)", carrying
#' Sudan plus South Sudan from 2012 on; it resolves to `SUD-1956-2011`, the
#' pre-secession territory its two members together cover. Under
#' `options(whep.unfold_rest_of_world = "none")` code 999 folds Syria, North
#' Macedonia, Palestine, Eswatini, Equatorial Guinea and French Guiana as well.
#' Every folded row is named in a message.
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
#' area: it closes area 186 Serbia and Montenegro over 1992-2005 (#862) and area
#' 151 Netherlands Antilles over 1961-2010 (#787), the two largest holes in the
#' denominator. It is anti-joined like the WPP fill, so it too cannot move a
#' denominator that was already published.
#'
#' It is the default (#1133). The sources disagree on the value, not just on
#' the coverage. For area 186 in 2000 FAOSTAT gives 10,801,000; a UN
#' WPP 2024 territorial sum for the same ground (`SRB + MNE + XKX`) gives
#' 10,104,000, 6.5% lower; and the `SRB + MNE` sum a successor walk can actually
#' reach today gives 8,311,000, 23% lower, because WPP publishes Kosovo
#' separately and it carries no WHEP area code (#863). Under the default
#' `territory_overlap = "federation"` area 186 keeps the FAOSTAT figure and the
#' Serbia and Montenegro rows from UN WPP are dropped in those years, so the
#' federation's denominator covers the same territory, from the same
#' publisher, as the FAOSTAT food divided by it. Measured on the real inputs,
#' the default adds 45 areas to the pin's 190 and changes no value the pin
#' already carries; `"pin"` reproduces the earlier, pin-only table.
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
#' anti-join on `(year, area_code)` cannot see two **different** codes naming
#' the same ground in the same year, and all three sources produce such pairs:
#' the pin reports `167` Czechia inside `51` Czechoslovakia for 1850–1992, the
#' UN WPP fill adds the Soviet, Yugoslav and Belgium-Luxembourg successor states
#' in the federation's own years, and the FBS fill adds `186` Serbia and
#' Montenegro beside the `272`/`273` rows the WPP fill has already added.
#' `territory_overlap` decides which row survives; the overlaps are found from
#' the polities database's `successor` relation, so the answer follows upstream
#' rather than a list kept here (#939).
#'
#' Neither ISO3-keyed source can reach an area whose territory no longer exists,
#' because both are keyed on a present-day ISO3 code. [population_source_reach()]
#' reports which areas that leaves out and whether the polities database's
#' `successor` relation could stand in for them. Against UN WPP 2024's
#' vocabulary, exactly one reporting area outside the Rest-of-World bucket is
#' unreachable by either route: area 151 Netherlands Antilles, `ANT-1961-2010`,
#' which carries commodity-balance food in every year from 1961 to 2010 and for
#' which upstream publishes no successor at all (#787). Reachable is not the
#' same as safe to sum — see that function and the note at the top of
#' `R/population_reach.R`.
#'
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) keeps every year the pin covers.
#' @param data Optional named list of pre-loaded inputs to avoid the pin read:
#'   `gdp_population` (the raw pin, with `Year`, `area_code` as ISO3, `pop` in
#'   thousands), `wpp_population` (a [read_wpp_population()] output) and
#'   `fbs_population` (a [read_fbs_population()] output). Falls back to
#'   [whep_read_file()] when absent.
#' @param population_source `"pin_wpp_fbs_fallback"` (default), which fills
#'   the country-years the `gdp-population` pin does not cover from UN WPP and
#'   then what neither reaches from [read_fbs_population()]; `"pin"`, the pin
#'   alone; `"pin_wpp_fallback"`, the pin then UN WPP; or `"pin_fbs_fallback"`,
#'   which fills from [read_fbs_population()] alone and never reads UN WPP.
#' @param territory_overlap Which row survives when two area codes describe
#'   overlapping territory in the same year, as a dissolved federation and its
#'   successor states do. Overlaps are found from the polities database's
#'   `successor` relation, transitively.
#'
#'   * `"federation"` (default) keeps the federation's row and drops the
#'     successor states' rows in the years the federation reports. WHEP's own
#'     numerator sits on the federation code in exactly those years — the
#'     commodity balances carry area 228 for 1961–1991 and Russia only from
#'     1992, area 51 to 1992 and Czechia only from 1993, area 15 to 1999 and
#'     Belgium only from 2000 — so this is the row a per-capita divide can
#'     actually use, and the sum over areas is the territory counted once.
#'   * `"successors"` keeps the successor states and drops the federation. It
#'     is the finer grain, and it does not reproduce the federation's own
#'     figure: on `"pin_wpp_fbs_fallback"` the successor sum falls 1.6% short of
#'     the USSR at 1961 and runs 2.0% over it at 1991, and falls 14.8% (1961) to
#'     17.5% (1991) short of the Yugoslav SFR — the Kosovo gap of #863. Before
#'     1950 no source has the successors at all, so the federation's population
#'     is lost rather than redistributed. It also removes three areas from the
#'     table outright, because they exist only in the overlapping years:
#'     51 Czechoslovakia, and — undoing exactly what the FBS fill is for —
#'     186 Serbia and Montenegro (#862) and 151 Netherlands Antilles (#787).
#'   * `"none"` composes the sources exactly as before and **warns**. Any sum
#'     over areas then double counts; use it only to reproduce a number
#'     published before this argument existed.
#'
#'   The default answers "whose is the USSR's 1961?" the same way
#'   [resolve_polity_lineage()] does on the spatial side (#1004, #1114): its
#'   default `basis = "historical_polity"` places a 1961 row keyed on area 185
#'   Russia onto `F228-1945-1991`, the polity the grid support carries that
#'   year, and its alternative `"constant_territory"` keeps the modern
#'   reporter, exactly as `"successors"` does here. The two are complementary,
#'   not competing: that function says which polity's **cells** a row belongs
#'   on and moves no value, while this one says which of two **rows** for one
#'   territory survives. The package therefore has one convention, stated in
#'   both places and selectable in both.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with `year`, `area_code`, `population` (persons),
#'   `source_pop` and `method_territory_overlap`, one row per area code and
#'   year, sorted by year then area code, plus the polity columns below.
#'   `source_pop` carries the pin's own
#'   vocabulary (`"Original"`, `"Linear interpolation"`, `"First value carried
#'   backwards"`), joined with `" + "` when a bucket sums ISO3 codes of
#'   differing provenance, or `"UN WPP 2024"` for a fallback-filled row. A row
#'   is one country in the common case, but `area_code` is
#'   an aggregation bucket: rows from 2012 on 206 ("Sudan (former)") are sums
#'   over several territories rather than a single country, as are rows on 999
#'   ("Rest of World") when the Rest-of-World fold is restored.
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
  population_source <- rlang::arg_match(population_source)
  territory_overlap <- rlang::arg_match(territory_overlap)
  raw <- data$gdp_population %||% whep_read_file("gdp-population")
  .check_columns(raw, c("Year", "area_code", "pop"), "gdp_population")
  parsed <- .pop_parse(raw, years)
  .pop_report_unmapped(parsed)
  .pop_report_folded(parsed)
  parsed |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::summarise(
      population = sum(.data$population),
      source_pop = .pop_collapse_source(.data$source_pop),
      .by = c("year", "area_code")
    ) |>
    .pop_fill_from_wpp(population_source, data$wpp_population, years) |>
    .pop_fill_from_fbs(population_source, data$fbs_population, years) |>
    dplyr::arrange(.data$year, .data$area_code) |>
    .add_reporting_polity_columns() |>
    .pop_resolve_overlaps(territory_overlap)
}

# ---- Private helpers -------------------------------------------------------

# Parse the pin onto the package contract: ISO3 -> numeric area_code, thousands
# -> persons. Non-positive and missing populations are dropped; they are not a
# meaningful denominator and would produce Inf per-capita supply.
.pop_parse <- function(raw, years) {
  # The pin's own provenance vocabulary ("Original", "Linear interpolation",
  # "First value carried backwards"). Older or injected inputs may not carry
  # it, in which case every row is simply "pin".
  raw <- tibble::as_tibble(raw)
  source_pop <- if (rlang::has_name(raw, "Source_pop")) {
    as.character(raw$Source_pop)
  } else {
    rep("pin", nrow(raw))
  }
  out <- raw |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      iso3c = as.character(.data$area_code),
      population = as.numeric(.data$pop) * .persons_per_thousand(),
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
    area_code = .iso3c_year_to_area_code(
      .data$iso3c,
      .data$year,
      collapse_pre_split = TRUE
    )
  )
}

# A bucket row can sum several ISO3 codes whose provenance differs, so the
# summary keeps every distinct value rather than the first. Reporting one would
# hide that half a row is interpolated.
.pop_collapse_source <- function(source_pop) {
  paste(sort(unique(source_pop)), collapse = " + ")
}

# `pin_wpp_fallback`: fill ONLY the country-years the pin does not reach, from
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
  .check_columns(
    wpp,
    c("year", "area_code", "population"),
    "data$wpp_population"
  )
  fill <- wpp |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::summarise(
      population = sum(as.numeric(.data$population)),
      .by = c("year", "area_code")
    ) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      area_code = as.integer(.data$area_code),
      population = .data$population,
      source_pop = "UN WPP 2024"
    ) |>
    dplyr::anti_join(pinned, by = c("year", "area_code"))
  if (!is.null(years)) {
    fill <- dplyr::filter(fill, .data$year %in% years)
  }
  dplyr::bind_rows(pinned, .pop_drop_wpp_projections(fill))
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
  projected <- fill$year > last
  if (any(projected)) {
    n <- sum(projected)
    cli::cli_inform(c(
      "Dropped {n} UN WPP fill row{?s} after {last}.",
      "i" = "WPP 2024 years from {last + 1L} on are medium-variant
             projections, not estimates."
    ))
  }
  fill[!projected, ]
}

.wpp_last_estimate_year <- function() {
  2023L
}

# `pin_wpp_fbs_fallback`: after the WPP fill, fill what is STILL missing from
# the FAOSTAT Food Balance Sheets. This is the only source that is not keyed on
# a present-day ISO3, so it is the only one that can reach a dissolved
# reporting area: area 186 Serbia and Montenegro (1992-2005, 110 Mt of food,
# #862) and area 151 Netherlands Antilles (1961-2010, #787) are exactly the two
# holes `population_source_reach()` reports and exactly what this closes. Like
# the WPP fill it is anti-joined, so it can only add a denominator that was
# missing, never move one that was published.
#
# It is NOT interchangeable with the other two, and the disagreement is a
# vintage one rather than noise: FAOSTAT gives area 186 10,801,000 in 2000,
# while a UN WPP 2024 territorial sum for the same ground (`SRB + MNE + XKX`)
# gives 10,104,000 -- 6.5% apart -- and the `SRB + MNE` sum the successor walk
# can actually reach today gives 8,311,000, 23% apart (#863). Which of those a
# dissolved federation should get is settled by `territory_overlap`: the
# default `"federation"` keeps this FAOSTAT row for 186, on the same territory
# as the FAOSTAT food it divides (#1133).
.pop_fill_from_fbs <- function(filled, population_source, fbs, years) {
  if (!population_source %in% c("pin_wpp_fbs_fallback", "pin_fbs_fallback")) {
    return(filled)
  }
  fbs <- fbs %||% read_fbs_population(years = years)
  .check_columns(
    fbs,
    c("year", "area_code", "population"),
    "data$fbs_population"
  )
  fill <- fbs |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      area_code = as.integer(.data$area_code),
      population = as.numeric(.data$population),
      source_pop = "FAOSTAT FBS"
    ) |>
    dplyr::anti_join(filled, by = c("year", "area_code"))
  if (!is.null(years)) {
    fill <- dplyr::filter(fill, .data$year %in% years)
  }
  dplyr::bind_rows(filled, fill)
}

# ---- Two codes, one territory ----------------------------------------------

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
      area_code = .data$successor_area_code
    ),
    successors = dplyr::distinct(
      overlaps,
      .data$year,
      area_code = .data$federation_area_code
    ),
    none = NULL
  )
  out <- if (is.null(dropped) || nrow(dropped) == 0L) {
    filled
  } else {
    dplyr::anti_join(filled, dropped, by = c("year", "area_code"))
  }
  dplyr::mutate(out, method_territory_overlap = .env$territory_overlap)
}

# The (year, federation area, successor area) triples the table carries, from
# the polities database's `successor` relation.
#
# Keyed on `reporting_polity_code`, which is the column that says which
# territory a row belongs to and is year-aware, so the same area code can be a
# federation in one year and a successor in another. `area_code` inequality is
# what excludes a polity's own later periods: `SRB-2006-2008` succeeds itself
# as `SRB-2008-2025` and both are area 272, which is a continuation and not an
# overlap.
.pop_overlap_pairs <- function(filled) {
  live <- filled |>
    dplyr::filter(!is.na(.data$reporting_polity_code)) |>
    dplyr::distinct(.data$year, .data$area_code, .data$reporting_polity_code) |>
    dplyr::mutate(
      reporting_polity_code = .routed_part_container(
        .data$reporting_polity_code,
        .data$year
      )
    )
  descendants <- .polity_descendant_map(live$reporting_polity_code)
  edges <- tibble::tibble(
    reporting_polity_code = rep(names(descendants), lengths(descendants)),
    successor_polity = unlist(descendants, use.names = FALSE)
  )
  live |>
    dplyr::inner_join(
      edges,
      by = "reporting_polity_code",
      relationship = "many-to-many"
    ) |>
    dplyr::inner_join(
      dplyr::select(
        live,
        "year",
        successor_area_code = "area_code",
        successor_polity = "reporting_polity_code"
      ),
      by = c("year", "successor_polity"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(.data$area_code != .data$successor_area_code) |>
    dplyr::distinct(
      .data$year,
      federation_area_code = .data$area_code,
      .data$successor_area_code
    )
}

# Say which overlaps were found, which side survived, and how much population
# moved. Under `"none"` it warns instead of informing: nothing is repaired
# there, so every sum over areas double counts and that is the one outcome a
# caller must not learn from a footnote.
.pop_report_overlaps <- function(filled, overlaps, territory_overlap) {
  if (nrow(overlaps) == 0L) {
    return(invisible(NULL))
  }
  groups <- .pop_overlap_groups(overlaps)
  share <- .pop_overlap_share(filled, overlaps, territory_overlap)
  headline <- "{nrow(groups)} area{?s} in the population table {?carries/carry}
               territory another area also reports in the same year."
  detail <- switch(
    territory_overlap,
    federation = "Kept the federation and dropped the successor rows in its own
                  years: {.val {share}}% of the population in the years
                  affected.",
    successors = "Kept the successor states and dropped the federation rows:
                  {.val {share}}% of the population in the years affected.",
    none = "{.code territory_overlap = \"none\"}, so both sides are kept and
            any sum over areas double counts {.val {share}}% of the population
            in the years affected."
  )
  emit <- if (territory_overlap == "none") cli::cli_warn else cli::cli_inform
  emit(c(
    i = headline,
    stats::setNames(groups$label, rep("*", nrow(groups))),
    i = detail
  ))
  invisible(NULL)
}

# One "Name (code, y0-y1) over code, code" bullet per federation area. The name
# is attached here, at the reporting stage, and only for the message.
.pop_overlap_groups <- function(overlaps) {
  overlaps |>
    dplyr::summarise(
      first_year = min(.data$year),
      last_year = max(.data$year),
      successors = paste(
        sort(unique(.data$successor_area_code)),
        collapse = ", "
      ),
      .by = "federation_area_code"
    ) |>
    dplyr::arrange(.data$federation_area_code) |>
    dplyr::rename(area_code = "federation_area_code") |>
    add_area_name() |>
    dplyr::mutate(
      label = paste0(
        dplyr::coalesce(.data$area_name, "unnamed area"),
        " (",
        .data$area_code,
        ", ",
        .data$first_year,
        "-",
        .data$last_year,
        ") over ",
        .data$successors
      )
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
      area_code = .data$federation_area_code
    )
  } else {
    dplyr::distinct(overlaps, .data$year, area_code = .data$successor_area_code)
  }
  in_range <- dplyr::filter(filled, .data$year %in% unique(overlaps$year))
  total <- sum(in_range$population)
  duplicated <- sum(
    dplyr::semi_join(in_range, losing, by = c("year", "area_code"))$population
  )
  if (total > 0) signif(100 * duplicated / total, 3) else NA_real_
}

# Name the ISO3 codes that carry population but no numeric area_code. These are
# the pin's regional residuals; anything else appearing here is a genuine
# crosswalk gap worth knowing about.
.pop_report_unmapped <- function(parsed) {
  unmapped <- dplyr::filter(parsed, is.na(.data$area_code))
  if (nrow(unmapped) == 0L) {
    return(invisible(NULL))
  }
  codes <- sort(unique(unmapped$iso3c))
  share <- sum(unmapped$population) / sum(parsed$population)
  cli::cli_inform(c(
    i = "Dropped {length(codes)} population code{?s} with no numeric
         {.field area_code}: {.val {codes}}.",
    i = "{round(100 * share, 2)}% of the population in range; the result is a
         countries-only total, not a world total."
  ))
  invisible(NULL)
}

# Name the `area_code` buckets that receive more than one ISO3 code, so that a
# reader is told which output rows are aggregates. This is a deliberate
# aggregation, not a crosswalk gap: `polity_area_code` is the key the commodity
# balances are keyed on, where 999 and (post-2011) 206 are single rows too, so a
# finer key would leave their food supply with no denominator. What would be
# wrong is leaving it unsaid, since `@return` otherwise reads as one country per
# row.
.pop_report_folded <- function(parsed) {
  cells <- .pop_folded_cells(parsed)
  if (nrow(cells) == 0L) {
    return(invisible(NULL))
  }
  buckets <- .pop_folded_buckets(cells)
  share <- sum(cells$population) / sum(parsed$population)
  cli::cli_inform(c(
    i = "Folded {sum(buckets$n_iso3)} ISO3 code{?s} into {nrow(buckets)}
         aggregate {.field area_code} row{?s}: {buckets$label}.",
    i = "{round(100 * share, 2)}% of the population in range sits on a row that
         sums several territories rather than one country."
  ))
  invisible(NULL)
}

# The rows the fold actually merges, counted per year: a bucket with a single
# member in a given year is that country's own row, so 206 only counts from
# 2012, when South Sudan joins Sudan in it.
.pop_folded_cells <- function(parsed) {
  parsed |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::mutate(
      n_iso3 = dplyr::n_distinct(.data$iso3c),
      .by = c("year", "area_code")
    ) |>
    dplyr::filter(.data$n_iso3 > 1L)
}

# One row per area code that the fold merges, naming its members over the whole
# range in hand, for the message.
.pop_folded_buckets <- function(cells) {
  cells |>
    dplyr::summarise(
      n_iso3 = dplyr::n_distinct(.data$iso3c),
      codes = paste(sort(unique(.data$iso3c)), collapse = " + "),
      .by = "area_code"
    ) |>
    dplyr::arrange(.data$area_code) |>
    dplyr::mutate(label = paste0(.data$area_code, " (", .data$codes, ")"))
}

# ---- The denominator a per-capita divide could not find --------------------

# Warn about the country-years a per-capita divide drops for lack of a
# population row, naming the areas and the share of the quantity that goes with
# them.
#
# `build_food_supply()` and `build_n_percapita()` both inner-join the population
# table, so an uncovered area is not understated -- it is absent, and the output
# looks complete. Until this warned, the only diagnostics were the two messages
# above, and neither can see the omission: `.pop_report_unmapped()` measures the
# five continental residuals it drops against WORLD population (0.07%), which is
# true and says nothing about whether an area that reports food has a
# denominator (#543).
#
# Warn rather than inform, for the same reason `.warn_folded_areas()` does: the
# whole defect is that the loss was reportable and unreported.
.warn_missing_population <- function(
  agg,
  population,
  mass_col,
  quantity,
  geo_col = "area_code"
) {
  if (!isTRUE(getOption("whep.warn_missing_population", TRUE))) {
    return(invisible(NULL))
  }
  dropped <- if (identical(geo_col, "area_code")) {
    .missing_denominator_areas(agg, population, mass_col)
  } else {
    .missing_denominator_polities(agg, population, mass_col, geo_col)
  }
  if (nrow(dropped) == 0L) {
    return(invisible(dropped))
  }
  total <- sum(agg[[mass_col]], na.rm = TRUE)
  share <- if (total > 0) sum(dropped$mass) / total else NA_real_
  cli::cli_warn(c(
    "!" = "{nrow(dropped)} area{?s} carrying {quantity}
           {cli::qty(nrow(dropped))}{?has/have} no population
           row, so {cli::qty(sum(dropped$area_years))}
           {sum(dropped$area_years)} area-year{?s} {?is/are} dropped from the
           per-capita output rather than reported.",
    stats::setNames(dropped$label, rep("*", nrow(dropped))),
    "i" = "{.val {signif(100 * share, 3)}}% of the {quantity} in range goes
           with them. See {.fun read_population} for what the denominator
           covers.",
    "i" = "{.code read_population()} fills the pin's gaps from UN WPP and then
           the FAOSTAT Food Balance Sheets by default; a table read with
           {.code population_source = \"pin\"} has neither fill."
  ))
  invisible(dropped)
}

# The areas of `agg` with no (year, area_code) match in `population`, heaviest
# first, one row per area with the quantity and the area-year count it takes
# with it. Keyed on `area_code`, never on a name: the same bucket can carry
# different labels across years (#589).
.missing_denominator_areas <- function(agg, population, mass_col) {
  agg |>
    dplyr::anti_join(
      dplyr::distinct(population, .data$year, .data$area_code),
      by = c("year", "area_code")
    ) |>
    dplyr::summarise(
      mass = sum(.data[[mass_col]], na.rm = TRUE),
      area_years = dplyr::n(),
      .by = "area_code"
    ) |>
    dplyr::arrange(dplyr::desc(.data$mass)) |>
    .missing_denominator_labels()
}

# Polity-native analogue of `.missing_denominator_areas()` using base
# aggregation so year-free reporting does not introduce a new territorial
# grouping signature.
.missing_denominator_polities <- function(agg, population, mass_col, geo_col) {
  pop_keys <- paste(population$year, population[[geo_col]], sep = "\r")
  agg_keys <- paste(agg$year, agg[[geo_col]], sep = "\r")
  miss <- agg[!agg_keys %in% pop_keys, , drop = FALSE]
  if (nrow(miss) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      mass = numeric(),
      area_years = integer(),
      label = character()
    ))
  }
  groups <- split(miss[[mass_col]], as.character(miss[[geo_col]]))
  codes <- names(groups)
  mass <- vapply(groups, function(v) sum(v, na.rm = TRUE), numeric(1L))
  counts <- lengths(groups)
  ord <- order(mass, decreasing = TRUE)
  codes <- codes[ord]
  mass <- mass[ord]
  counts <- counts[ord]
  pr <- whep::polity_regions
  pnames <- pr$polity_name[match(codes, pr$polity_code)]
  labels <- paste0(
    dplyr::coalesce(pnames, codes),
    " (",
    codes,
    ", ",
    counts,
    " ",
    ifelse(counts == 1L, "polity-year", "polity-years"),
    ")"
  )
  tibble::tibble(
    polity_code = codes,
    mass = mass,
    area_years = as.integer(counts),
    label = labels
  )
}

# One "Name (code, n area-years)" bullet per dropped area. The name is attached
# here, at the reporting stage, and only for the message.
.missing_denominator_labels <- function(dropped) {
  if (nrow(dropped) == 0L) {
    return(dplyr::mutate(dropped, label = character(0)))
  }
  dropped |>
    add_area_name() |>
    dplyr::mutate(
      label = paste0(
        dplyr::coalesce(.data$area_name, "unnamed area"),
        " (",
        .data$area_code,
        ", ",
        .data$area_years,
        " area-year",
        dplyr::if_else(.data$area_years == 1L, "", "s"),
        ")"
      )
    )
}

# A real read_population() slice: the five largest countries in 2010, with the
# pin's thousands already converted to persons.
.example_population <- function() {
  tibble::tribble(
    ~year,
    ~area_code,
    ~population,
    2010L,
    41L,
    1348191400,
    2010L,
    100L,
    1240613600,
    2010L,
    231L,
    311182800,
    2010L,
    101L,
    244016200,
    2010L,
    21L,
    196353500
  ) |>
    .add_reporting_polity_columns() |>
    dplyr::mutate(method_territory_overlap = "federation")
}
