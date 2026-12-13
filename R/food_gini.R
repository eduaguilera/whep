# Between-country nourishment inequality for the SJOS-N "just" axis (Module 3,
# Task 3.4). calculate_food_gini() reduces a per-capita food-supply series to a
# per-year, population-weighted Gini coefficient of the between-country
# distribution (the Global sjos_food.R Score / 1 - sum(Score) construction). It
# is a DIAGNOSTIC of how unequally supply is shared, not a rescaling of the
# per-country nourishment score. disaggregate_ussr() splits the pre-1992
# aggregate USSR ("Russian Federation") supply row into successor states by
# their 1992 population shares, so the early series carries the successor states
# rather than one lumped polity (the Global sjos_n.R USSR bind_rows).
#
# Integration note: ussr_shares (the ussr_polity_code -> successor_polity_code
# population-share lookup; legacy ussr_area_code / successor_area_code resolved
# at Boundary 1) is injected as a small package-data / integration input;
# deriving it from a 1992 population table is a wiring step out of scope for
# this fixture-tested function.

#' Between-country population-weighted Gini of per-capita food supply.
#'
#' @description
#' Reduces a per-capita nourishment series to a per-year, between-country,
#' population-weighted Gini coefficient, a diagnostic of how unequally
#' per-capita supply is shared across countries (it does not rescale the
#' per-country nourishment score). Within each `year`, countries are sorted in
#' descending per-capita supply; each country's population fraction `pop_frac`
#' and its share of the total supply mass `value_frac` (per-capita supply times
#' population, over the world total) give a score `value_frac * (pop_frac + 2 *
#' richer_frac)`, where `richer_frac` is the cumulative population fraction of
#' the strictly richer countries. The Gini is `1 - sum(score)` over the
#' countries in that year, `0` under a perfectly equal distribution and rising
#' toward `1` as supply concentrates. Protein per-capita supply is the SJOS-N
#' nourishment axis, so it is the default; passing a different `value_col` (for
#' example `energy_kcal_cap_day`) takes the Gini of that axis instead. Rows with
#' a missing supply or population value are dropped before the computation.
#'
#' @param x A tibble with a `year` column, the per-capita supply column named by
#'   `value_col` and the population column named by `pop_col` (for example a
#'   [build_food_supply()] output).
#' @param value_col The unquoted per-capita supply column whose between-country
#'   inequality is measured. Defaults to `protein_g_cap_day`.
#' @param pop_col The unquoted population column used as the inequality weight.
#'   Defaults to `population`.
#' @return A tibble keyed by `year` with the `gini` coefficient.
#' @export
#' @examples
#' calculate_food_gini(
#'   tibble::tribble(
#'     ~year, ~polity_code,    ~protein_g_cap_day, ~population,
#'     2000L, "AUS-1901-2025", 40,                 100,
#'     2000L, "BWA-1966-2025", 40,                 100,
#'     2000L, "ESP-1800-2025", 40,                 100
#'   )
#' )
calculate_food_gini <- function(
  x,
  value_col = protein_g_cap_day,
  pop_col = population
) {
  x |>
    dplyr::filter(!is.na({{ value_col }}), !is.na({{ pop_col }})) |>
    dplyr::arrange(.data$year, dplyr::desc({{ value_col }})) |>
    dplyr::mutate(
      score = .food_gini_score({{ value_col }}, {{ pop_col }}),
      .by = year
    ) |>
    dplyr::summarise(gini = 1 - sum(.data$score), .by = year)
}

#' Split the pre-1992 aggregate USSR supply into successor states.
#'
#' @description
#' For years before `cutoff_year`, replaces the single aggregate USSR row
#' (the `polity_code` listed as `ussr_polity_code` in `ussr_shares`) with one
#' row per successor state, inheriting the aggregate's per-capita supply values
#' and scaling its population by the successor's 1992 population share, so the
#' split conserves the aggregate population and each successor carries the
#' aggregate per-capita supply. Rows at or after `cutoff_year`, and all non-USSR
#' rows, pass through unchanged. Legacy `area_code` inputs and
#' `ussr_area_code` / `successor_area_code` lookups are resolved once at
#' Boundary 1 via `.ensure_polity_key()`.
#'
#' @param x A tibble with `year`, `polity_code` (or legacy `area_code`), and
#'   `population` columns (plus any per-capita supply columns to inherit), for
#'   example a [build_food_supply()] output.
#' @param ussr_shares A lookup tibble with `ussr_polity_code` (the aggregate
#'   USSR polity code), `successor_polity_code` (a successor state's polity
#'   code), and `pop_share` (the successor's 1992 population share, summing to
#'   one per aggregate). Legacy `ussr_area_code` / `successor_area_code` tables
#'   are also accepted and resolved at Boundary 1.
#' @param cutoff_year The first year for which successor states report
#'   separately; the split applies to years strictly before it. Defaults to
#'   `1992L`.
#' @return `x` with the pre-cutoff aggregate USSR rows replaced by their
#'   successor-state rows.
#' @export
#' @examples
#' disaggregate_ussr(
#'   tibble::tribble(
#'     ~year, ~polity_code,     ~protein_g_cap_day, ~population,
#'     1990L, "F228-1945-1991", 50,                 100,
#'     1995L, "F228-1945-1991", 55,                 120
#'   ),
#'   tibble::tribble(
#'     ~ussr_polity_code, ~successor_polity_code, ~pop_share,
#'     "F228-1945-1991",  "ARM-1991-2025",        0.6,
#'     "F228-1945-1991",  "RUS-1991-2025",        0.4
#'   )
#' )
disaggregate_ussr <- function(x, ussr_shares, cutoff_year = 1992L) {
  .check_columns(x, c("year", "population"), "x")
  legacy_area <- !.has_populated_polity_key(x, "polity_code") &&
    !.has_populated_polity_key(x, "reporting_polity_code") &&
    rlang::has_name(x, "area_code")
  x_pol <- .ensure_polity_key(x)
  shares <- .ussr_norm_shares(ussr_shares, cutoff_year)
  ussr_codes <- unique(shares$ussr_polity_code)
  to_split <- dplyr::filter(
    x_pol,
    .data$year < cutoff_year,
    .data$polity_code %in% ussr_codes
  )
  kept <- dplyr::filter(
    x_pol,
    !(.data$year < cutoff_year & .data$polity_code %in% ussr_codes)
  )
  dplyr::bind_rows(kept, .ussr_split_rows(to_split, shares, legacy_area))
}

# ---- Private helpers -------------------------------------------------------

# The per-country Gini score for one year's countries, already sorted in
# descending per-capita supply: population fraction, supply-mass fraction and
# the cumulative population fraction of the strictly richer countries combine
# into value_frac * (pop_frac + 2 * richer_frac). Summing and subtracting from
# one yields the Gini for the year.
.food_gini_score <- function(value, pop) {
  pop_frac <- pop / sum(pop)
  value_abs <- value * pop
  value_frac <- value_abs / sum(value_abs)
  richer_frac <- cumsum(pop_frac) - pop_frac
  value_frac * (pop_frac + 2 * richer_frac)
}

# Boundary-1 normaliser for `ussr_shares`: accepts native
# `(ussr_polity_code, successor_polity_code, pop_share)` directly or resolves
# legacy `(ussr_area_code, successor_area_code, pop_share)` once at entry.
.ussr_norm_shares <- function(ussr_shares, cutoff_year) {
  if (
    all(rlang::has_name(
      ussr_shares,
      c("ussr_polity_code", "successor_polity_code", "pop_share")
    ))
  ) {
    return(dplyr::select(
      ussr_shares,
      "ussr_polity_code",
      "successor_polity_code",
      "pop_share"
    ))
  }
  .check_columns(
    ussr_shares,
    c("ussr_area_code", "successor_area_code", "pop_share"),
    "ussr_shares"
  )
  pre_yr <- as.integer(cutoff_year) - 1L
  post_yr <- as.integer(cutoff_year)
  ussr_pol <- .ensure_polity_key(
    tibble::tibble(
      area_code = ussr_shares$ussr_area_code,
      year = rep(pre_yr, nrow(ussr_shares))
    )
  )$polity_code
  succ_pol <- .ensure_polity_key(
    tibble::tibble(
      area_code = ussr_shares$successor_area_code,
      year = rep(post_yr, nrow(ussr_shares))
    )
  )$polity_code
  tibble::tibble(
    ussr_polity_code = ussr_pol,
    successor_polity_code = succ_pol,
    successor_area_code = ussr_shares$successor_area_code,
    pop_share = ussr_shares$pop_share
  )
}

# Expand the aggregate USSR rows into successor-state rows: match each aggregate
# polity to its successors, adopt the successor polity code, scale the
# population by the successor share (per-capita supply columns are inherited
# unchanged), and drop the lookup helper columns.
.ussr_split_rows <- function(to_split, ussr_shares, legacy_area = FALSE) {
  out <- to_split |>
    dplyr::rename(ussr_polity_code = "polity_code") |>
    dplyr::inner_join(
      ussr_shares,
      by = "ussr_polity_code",
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      polity_code = .data$successor_polity_code,
      population = .data$population * .data$pop_share
    )
  if (
    isTRUE(legacy_area) &&
      rlang::has_name(out, "successor_area_code")
  ) {
    out$area_code <- out$successor_area_code
  }
  dplyr::select(
    out,
    -dplyr::any_of(c(
      "ussr_polity_code",
      "successor_polity_code",
      "successor_area_code",
      "pop_share"
    ))
  )
}
