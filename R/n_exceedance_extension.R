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
  pol_col <- if (legacy_area) "area_code" else "polity_code"
  val_col <- .nex_category_col(category)
  if (legacy_area) {
    # Validate using the canonical error message column names.
    .check_columns(
      dplyr::rename(exceedance, polity_code = "area_code"),
      c("year", "polity_code", "item_cbs_code", val_col),
      "exceedance"
    )
  } else {
    .check_columns(
      exceedance,
      c("year", "polity_code", "item_cbs_code", val_col),
      "exceedance"
    )
  }
  .nex_validate_attribution(exceedance)

  yr <- exceedance[["year"]]
  pol <- exceedance[[pol_col]]
  item <- exceedance[["item_cbs_code"]]
  imp <- exceedance[[val_col]]

  complete <- !is.na(yr) & !is.na(pol) & !is.na(item)
  if (!all(complete)) {
    .nex_report_bad_keys(tibble::new_tibble(
      list(impact_u = imp[!complete]),
      nrow = sum(!complete)
    ))
    yr <- yr[complete]
    pol <- pol[complete]
    item <- item[complete]
    imp <- imp[complete]
  }
  if (any(!is.finite(imp))) {
    cli::cli_abort(
      "The selected nitrogen footprint category must be finite."
    )
  }
  n_out <- length(imp)
  cols <- list(
    year = yr,
    polity_code = pol,
    item_cbs_code = item,
    impact_u = imp,
    method_n_exceedance = rep.int(category, n_out)
  )
  if (legacy_area) {
    names(cols)[2L] <- "area_code"
    return(whep_carry_access(
      tibble::new_tibble(cols, nrow = n_out),
      exceedance
    ))
  }
  out <- tibble::new_tibble(cols, nrow = n_out)
  if (n_out > 0L) {
    .ensure_polity_key(out)
  }
  whep_carry_access(out, exceedance)
}

.nex_validate_attribution <- function(x) {
  undefined <- rlang::has_name(x, "attribution_status") &&
    any(
      startsWith(as.character(x$attribution_status), "undefined_"),
      na.rm = TRUE
    )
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
