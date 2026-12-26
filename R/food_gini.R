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
# population-share lookup) is injected as a small package-data / integration
# input; deriving it from a 1992 population table is a wiring step out of scope
# for this fixture-tested function.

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
  x_in <- x
  x <- .fg_as_tibble(x, "x")
  val_name <- rlang::as_string(rlang::ensym(value_col))
  pop_name <- rlang::as_string(rlang::ensym(pop_col))
  .check_columns(x, c("year", val_name, pop_name), "x")
  .fg_check_gini_inputs(x, val_name, pop_name)
  clean <- dplyr::filter(
    x,
    !is.na(.data[[val_name]]),
    !is.na(.data[[pop_name]])
  )
  if (anyNA(clean$year)) {
    cli::cli_abort(
      "{.field year} must not contain missing values on retained rows.",
      class = "whep_food_gini_invalid_year"
    )
  }
  if (nrow(clean) == 0L) {
    empty <- tibble::tibble(year = clean$year, gini = double())
    return(whep_carry_access(empty, x_in))
  }
  out <- clean |>
    dplyr::arrange(.data$year, dplyr::desc(.data[[val_name]])) |>
    dplyr::summarise(
      gini = .food_gini_year(.data[[val_name]], .data[[pop_name]]),
      .by = "year"
    ) |>
    .fg_as_tibble()
  whep_carry_access(out, x_in)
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
#' rows, pass through unchanged.
#'
#' @param x A tibble with `year`, `polity_code`, and `population` columns (plus
#'   any per-capita supply columns to inherit), for example a
#'   [build_food_supply()] output.
#' @param ussr_shares A lookup tibble with `ussr_polity_code` (the aggregate
#'   USSR polity code), `successor_polity_code` (a successor state's polity
#'   code), and `pop_share` (the successor's 1992 population share, summing to
#'   one per aggregate).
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
  x_in <- x
  shares_in <- ussr_shares
  .ussr_check_cutoff(cutoff_year)
  x <- .fg_as_tibble(x, "x")
  .check_columns(x, c("year", "population"), "x")
  if (!is.numeric(x$year) || !is.numeric(x$population)) {
    cli::cli_abort(
      "{.field year} and {.field population} in {.arg x} must be numeric.",
      class = "whep_ussr_invalid_input"
    )
  }
  x_pol <- .ensure_polity_key(x)
  shares <- .ussr_norm_shares(ussr_shares)
  ussr_codes <- unique(shares$ussr_polity_code)
  is_split <- !is.na(x_pol$year) &
    x_pol$year < cutoff_year &
    !is.na(x_pol$polity_code) &
    x_pol$polity_code %in% ussr_codes
  to_split <- x_pol[is_split, , drop = FALSE]
  kept <- x_pol[!is_split, , drop = FALSE]
  out <- dplyr::bind_rows(kept, .ussr_split_rows(to_split, shares)) |>
    .fg_as_tibble()
  whep_carry_access(out, x_in, shares_in)
}

# ---- Private helpers -------------------------------------------------------

.fg_as_tibble <- function(x, arg = "x") {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame.",
      class = "whep_food_gini_invalid_input"
    )
  }
  clean <- if (data.table::is.data.table(x)) {
    cp <- data.table::copy(x)
    tibble::new_tibble(.subset(cp, seq_along(cp)), nrow = nrow(cp))
  } else {
    out <- dplyr::ungroup(x)
    tibble::new_tibble(.subset(out, seq_along(out)), nrow = nrow(out))
  }
  whep_carry_access(clean, x)
}

.fg_check_gini_inputs <- function(x, val_name, pop_name) {
  vals <- x[[val_name]]
  pops <- x[[pop_name]]
  if (!is.numeric(vals) || !is.numeric(pops)) {
    cli::cli_abort(
      "{.field {val_name}} and {.field {pop_name}} must be numeric.",
      class = "whep_food_gini_invalid_input"
    )
  }
  if (
    any(is.nan(vals) | is.infinite(vals)) ||
      any(is.nan(pops) | is.infinite(pops))
  ) {
    cli::cli_abort(
      "{.field {val_name}} and {.field {pop_name}} must not contain NaN or
       infinite values.",
      class = "whep_food_gini_nonfinite"
    )
  }
  if (any(!is.na(vals) & vals < 0) || any(!is.na(pops) & pops < 0)) {
    cli::cli_abort(
      "{.field {val_name}} and {.field {pop_name}} must be non-negative.",
      class = "whep_food_gini_negative"
    )
  }
  if (is.numeric(x$year) && any(is.nan(x$year) | is.infinite(x$year))) {
    cli::cli_abort(
      "{.field year} must contain finite values.",
      class = "whep_food_gini_invalid_year"
    )
  }
  invisible(TRUE)
}

.food_gini_year <- function(value, pop) {
  if (sum(pop) <= 0) {
    cli::cli_abort(
      "Total population per year must be strictly positive.",
      class = "whep_food_gini_zero_population"
    )
  }
  if (sum(value * pop) <= 0) {
    return(NA_real_)
  }
  pos <- pop > 0
  if (length(unique(value[pos])) <= 1L) {
    return(0)
  }
  pmin(pmax(1 - sum(.food_gini_score(value, pop)), 0), 1)
}

# The per-country Gini score for one year's countries, already sorted in
# descending per-capita supply: population fraction, supply-mass fraction and
# the cumulative population fraction of the strictly richer countries combine
# into value_frac * (pop_frac + 2 * richer_frac). Summing and subtracting from
# one yields the Gini for the year.
.food_gini_score <- function(value, pop) {
  pop_sum <- sum(pop)
  if (pop_sum <= 0) {
    cli::cli_abort(
      "Total population per year must be strictly positive.",
      class = "whep_food_gini_zero_population"
    )
  }
  pop_frac <- pop / pop_sum
  value_abs <- value * pop
  val_sum <- sum(value_abs)
  if (val_sum <= 0) {
    return(rep(NA_real_, length(value)))
  }
  value_frac <- value_abs / val_sum
  richer_frac <- cumsum(pop_frac) - pop_frac
  value_frac * (pop_frac + 2 * richer_frac)
}

.ussr_check_cutoff <- function(cutoff_year) {
  if (
    !is.numeric(cutoff_year) ||
      length(cutoff_year) != 1L ||
      !is.finite(cutoff_year)
  ) {
    cli::cli_abort(
      "{.arg cutoff_year} must be a single finite numeric year.",
      class = "whep_ussr_invalid_cutoff"
    )
  }
  invisible(cutoff_year)
}

# Validate and select the native `(ussr_polity_code, successor_polity_code,
# pop_share)` lookup columns.
.ussr_norm_shares <- function(ussr_shares) {
  ussr_shares <- .fg_as_tibble(ussr_shares, "ussr_shares")
  cols <- c("ussr_polity_code", "successor_polity_code", "pop_share")
  .check_columns(ussr_shares, cols, "ussr_shares")
  shares <- dplyr::select(ussr_shares, dplyr::all_of(cols))
  bad_codes <- !is.character(shares$ussr_polity_code) ||
    !is.character(shares$successor_polity_code) ||
    anyNA(shares$ussr_polity_code) ||
    anyNA(shares$successor_polity_code) ||
    any(!nzchar(shares$ussr_polity_code)) ||
    any(!nzchar(shares$successor_polity_code))
  if (bad_codes) {
    cli::cli_abort(
      "{.field ussr_polity_code} and {.field successor_polity_code} in
       {.arg ussr_shares} must be non-empty character strings.",
      class = "whep_ussr_invalid_shares"
    )
  }
  if (
    !is.numeric(shares$pop_share) ||
      any(!is.finite(shares$pop_share)) ||
      any(shares$pop_share < 0)
  ) {
    cli::cli_abort(
      "{.field pop_share} in {.arg ussr_shares} must be finite and
       non-negative.",
      class = "whep_ussr_invalid_shares"
    )
  }
  key_pairs <- shares[c("ussr_polity_code", "successor_polity_code")]
  if (anyDuplicated(key_pairs) > 0L) {
    cli::cli_abort(
      "{.arg ussr_shares} contains duplicate
       ({.field ussr_polity_code}, {.field successor_polity_code}) rows.",
      class = "whep_ussr_duplicate_shares"
    )
  }
  if (nrow(shares) > 0L) {
    totals <- rowsum(
      shares$pop_share,
      group = shares$ussr_polity_code,
      reorder = FALSE
    )[, 1L]
    if (any(abs(totals - 1) > 1e-6)) {
      cli::cli_abort(
        "{.field pop_share} in {.arg ussr_shares} must sum to 1 per
         {.field ussr_polity_code}.",
        class = "whep_ussr_invalid_shares"
      )
    }
  }
  shares
}

# Expand the aggregate USSR rows into successor-state rows: match each aggregate
# polity to its successors, adopt the successor polity code, scale the
# population by the successor share (per-capita supply columns are inherited
# unchanged), and drop the lookup helper columns.
.ussr_split_rows <- function(to_split, ussr_shares) {
  if (nrow(to_split) == 0L) {
    return(to_split)
  }
  orig_cols <- names(to_split)
  shares_ren <- stats::setNames(
    ussr_shares[c("ussr_polity_code", "successor_polity_code", "pop_share")],
    c(".whep_ussr_key", ".whep_ussr_succ", ".whep_ussr_share")
  )
  to_split[[".whep_ussr_key"]] <- to_split[["polity_code"]]
  joined <- dplyr::inner_join(
    to_split,
    shares_ren,
    by = ".whep_ussr_key",
    relationship = "many-to-many",
    na_matches = "never"
  )
  joined[["polity_code"]] <- joined[[".whep_ussr_succ"]]
  joined[["population"]] <- joined[["population"]] *
    joined[[".whep_ussr_share"]]
  joined[orig_cols]
}
