# The embodied-nitrogen footprint extension (SJOS-N Module 4, Task 4.2). Turns a
# build_n_boundary_exceedance(resolution = "country") output into a
# build_footprint() extension tibble (year, polity_code, item_cbs_code,
# impact_u, method_n_exceedance), carrying one of the three per-crop nitrogen
# categories as the footprint intensity: the exceedance mass, the
# within-boundary mass, or the nitrogen embodied in agricultural production.
# These are Global's Impact_prod_all u_FU categories (Global/R/sjos_n.r:349) fed
# into the trade footprint. Kept per item_cbs so the footprint can be traced
# (locked plan decision 14).

#' Build the embodied-nitrogen footprint extension.
#'
#' @description
#' Selects one nitrogen category from a
#' [build_n_boundary_exceedance()] country-resolution output into the
#' `impact_u` column of a [build_footprint()] extension: `"exceedance"` (the
#' default) carries `exceedance_n_t`, `"within_boundary"` carries
#' `within_boundary_n_t`, and `"production"` carries `production_n_t`
#' (harvested product plus used residue plus grazed forage). The chosen
#' category is stamped in `method_n_exceedance`.
#'
#' Signed crop-attributed values are retained. They arise legitimately when a
#' negative crop-surplus contribution receives its approved signed share of a
#' positive cell overshoot. [build_sjos_n_footprint()] traces positive and
#' negative parts separately through the non-negative footprint engine and
#' recombines them linearly.
#' If the upstream result contains a zero/near-zero-denominator cell residual,
#' this function raises a typed undefined-attribution error: a mandatory crop
#' footprint cannot silently discard or invent an allocation for that residual.
#'
#' The per-crop (`item_cbs_code`) granularity is preserved so the footprint can
#' be traced to origin (locked plan decision 14). Rows with a missing key are
#' dropped defensively and the excluded impact is reported with a warning,
#' never dropped silently; zero-impact crops are kept because they still
#' consume trade.
#'
#' @param exceedance A [build_n_boundary_exceedance()] output at
#'   `resolution = "country"`, keyed by `year`, `polity_code`, `item_cbs_code`
#'   with the mass terms `exceedance_n_t`, `within_boundary_n_t`, `actual_n_t`
#'   and, for `category = "production"`, `production_n_t`.
#' @param category Which nitrogen mass to carry into `impact_u`: `"exceedance"`
#'   (default), `"within_boundary"` or `"production"`. Validated with
#'   [rlang::arg_match()].
#' @return A tibble with the [build_footprint()] extension contract columns
#'   `year`, `polity_code`, `item_cbs_code`, `impact_u` (tonnes N) and
#'   `method_n_exceedance` (the chosen category).
#' @export
#' @examples
#' build_n_exceedance_extension(
#'   tibble::tribble(
#'     ~year,
#'     ~polity_code,
#'     ~item_cbs_code,
#'     ~exceedance_n_t,
#'     ~within_boundary_n_t,
#'     ~actual_n_t,
#'     2010L, "AUS-1901-2025", 2511L, 5, 3, 8,
#'     2010L, "AUS-1901-2025", 2513L, 0, 4, 4
#'   ),
#'   category = "exceedance"
#' )
build_n_exceedance_extension <- function(
  exceedance,
  category = c("exceedance", "within_boundary", "production")
) {
  category <- rlang::arg_match(category)
  # Temporary Boundary-1 shim for un-migrated SJOS callers
  # (R/build_sjos_nitrogen.R, tests/testthat/test_sjos_n_footprint.R).
  legacy_area <- is.data.frame(exceedance) &&
    !rlang::has_name(exceedance, "polity_code") &&
    rlang::has_name(exceedance, "area_code")
  if (legacy_area) {
    exceedance <- dplyr::rename(exceedance, polity_code = "area_code")
  }
  .check_columns(
    exceedance,
    c("year", "polity_code", "item_cbs_code", .nex_category_col(category)),
    "exceedance"
  )
  .nex_validate_attribution(exceedance)
  out <- exceedance |>
    .nex_select_impact(category) |>
    .nex_drop_bad_keys() |>
    .nex_validate_impact() |>
    dplyr::mutate(method_n_exceedance = category) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "impact_u",
      "method_n_exceedance"
    )
  if (legacy_area) {
    return(dplyr::rename(out, area_code = "polity_code"))
  }
  if (nrow(out) > 0L) {
    .ensure_polity_key(out)
  }
  out
}

.nex_validate_attribution <- function(x) {
  undefined <- rlang::has_name(x, "attribution_status") &&
    any(grepl("^undefined_", x$attribution_status), na.rm = TRUE)
  residual <- rlang::has_name(x, "attribution_record_type") &&
    any(x$attribution_record_type == "cell_residual", na.rm = TRUE)
  if (undefined || residual) {
    cli::cli_abort(
      c(
        "Crop-level nitrogen attribution is undefined for one or more cells.",
        x = "The cell result and explicit residual are preserved upstream.",
        i = "A footprint requires complete crop attribution and cannot fabricate
           a fallback share."
      ),
      class = "whep_n_attribution_undefined"
    )
  }
  invisible(TRUE)
}

# ---- Private helpers -------------------------------------------------------

# Map the requested category to its source mass column in the exceedance input.
.nex_category_col <- function(category) {
  switch(
    category,
    exceedance = "exceedance_n_t",
    within_boundary = "within_boundary_n_t",
    production = "production_n_t"
  )
}

# Copy the chosen category's mass into the footprint intensity column impact_u.
.nex_select_impact <- function(exceedance, category) {
  dplyr::mutate(
    exceedance,
    impact_u = .data[[.nex_category_col(category)]]
  )
}

# Drop rows whose footprint key is incomplete, keeping zero-impact crops (they
# still consume trade). Nothing on the package's own chain reaches here with an
# incomplete key: the only crop-less rows build_n_boundary_exceedance() emits
# are its cell residuals, and .nex_validate_attribution() aborts on those
# first. So a drop here means a hand-assembled table, and it is reported rather
# than decided in silence (#1173) -- including the part that matters most, that
# dropping a row is also what stops .nex_validate_impact() from ever seeing a
# non-finite impact on it.
.nex_drop_bad_keys <- function(x) {
  complete <- !is.na(x$year) & !is.na(x$polity_code) & !is.na(x$item_cbs_code)
  if (!all(complete)) {
    .nex_report_bad_keys(dplyr::filter(x, !.env$complete))
  }
  dplyr::filter(x, .env$complete)
}

.nex_report_bad_keys <- function(dropped) {
  n_dropped <- nrow(dropped)
  mass <- sum(dropped$impact_u, na.rm = TRUE)
  n_unusable <- sum(!is.finite(dropped$impact_u))
  cli::cli_warn(
    c(
      "{n_dropped} exceedance row{?s} carry an incomplete footprint key and
       cannot enter the extension.",
      x = "Excluded impact: {mass} t N.",
      x = "Of those, {n_unusable} carry a missing or infinite impact, which
           this drop removes before the finiteness check can refuse it.",
      i = "The extension is keyed by {.field year}, {.field polity_code} and
           {.field item_cbs_code}; a row missing any of them has no footprint
           to attach to."
    ),
    class = "whep_nex_incomplete_key"
  )
  invisible(NULL)
}

# Crop-attributed boundary quantities may be signed, but missing or infinite
# values cannot enter the footprint extension.
.nex_validate_impact <- function(x) {
  if (any(!is.finite(x$impact_u))) {
    cli::cli_abort(
      "The selected nitrogen footprint category must be finite."
    )
  }
  x
}
