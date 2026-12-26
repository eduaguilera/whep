#' Run one-at-a-time sensitivity analysis on typology thresholds.
#'
#' @description Varies each threshold by +/- `variation` (one at a time)
#'   and reports the share of province-year observations that retain the
#'   same typology as the baseline classification.
#' @param n_prov_destiny Nitrogen flows tibble. If `NULL`, loaded
#'   automatically.
#' @param variation Relative variation applied to each threshold (default
#'   0.2 = 20%).
#' @param baseline Pre-computed indicator table from
#'   `create_typologies_spain()`, carrying `year`, `province_name` and the
#'   indicator columns the thresholds act on. If `NULL`, computed
#'   automatically (slow).
#' @return A tibble with columns `threshold`, `direction`, and
#'   `agreement_pct`.
#' @export
#'
#' @examples
#' # `baseline` carries the indicator columns the thresholds act on plus the
#' # unperturbed `Typology_base` each perturbation is compared against. Two
#' # provinces show the output shape; the real analysis runs over 50 provinces
#' # and 1860-2023.
#' baseline <- tibble::tribble(
#'   ~year,
#'   ~province_name,
#'   ~production_seminatural,
#'   ~production_crops,
#'   ~animal_ingestion,
#'   ~synthetic_share,
#'   ~crop_productivity,
#'   ~Livestock_density,
#'   ~imported_feed_share,
#'   ~feed_from_seminatural_share,
#'   ~local_feed_share,
#'   ~Manure_share,
#'   ~Typology_base,
#'   2000,
#'   "A",
#'   1,
#'   100,
#'   5,
#'   0.8,
#'   40,
#'   0.1,
#'   0.1,
#'   0.1,
#'   0.1,
#'   0.1,
#'   "Specialized cropping systems (intensive)",
#'   2000,
#'   "B",
#'   1,
#'   10,
#'   50,
#'   0.1,
#'   40,
#'   0.5,
#'   0.1,
#'   0.5,
#'   0.5,
#'   0.5,
#'   "Connected crop-livestock systems (intensive)"
#' )
#' sensitivity <- run_typology_sensitivity(baseline = baseline)
run_typology_sensitivity <- function(
  n_prov_destiny = NULL,
  variation = 0.2,
  baseline = NULL
) {
  .validate_sens_variation(variation)
  thresholds <- .typology_thresholds()
  baseline <- baseline %||%
    create_typologies_spain(
      n_prov_destiny = n_prov_destiny,
      make_map = FALSE
    )
  .validate_sens_baseline(baseline)
  clean_base <- .sens_as_clean_tibble(baseline)
  .check_unique_sens_keys(clean_base, "baseline")

  grid <- .oat_threshold_grid(thresholds, variation)
  if (nrow(grid) == 0L) {
    empty <- tibble::tibble(
      threshold = character(),
      direction = character(),
      agreement_pct = numeric()
    )
    return(whep_carry_access(empty, baseline, n_prov_destiny))
  }

  out <- grid |>
    purrr::pmap(function(threshold, direction, th) {
      result <- .classify_typology_base(clean_base, th)
      .compute_agreement(clean_base, result, threshold, direction)
    }) |>
    purrr::list_rbind()
  whep_carry_access(out, baseline, n_prov_destiny)
}

# --- Private helpers ---------------------------------------------------------

.validate_sens_variation <- function(variation) {
  if (
    !is.numeric(variation) ||
      length(variation) != 1L ||
      !is.finite(variation) ||
      variation < 0
  ) {
    cli::cli_abort(
      "{.arg variation} must be a single finite non-negative number."
    )
  }
  invisible(variation)
}

.validate_sens_baseline <- function(baseline) {
  if (!is.data.frame(baseline)) {
    cli::cli_abort(
      "{.arg baseline} must be a data frame, not
       {.obj_type_friendly {baseline}}."
    )
  }
  req <- c(
    "year",
    "province_name",
    "Typology_base",
    "production_seminatural",
    "production_crops",
    "animal_ingestion",
    "synthetic_share",
    "crop_productivity",
    "Livestock_density",
    "imported_feed_share",
    "feed_from_seminatural_share",
    "local_feed_share",
    "Manure_share"
  )
  missing_cols <- req[!rlang::has_name(baseline, req)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg baseline} is missing required column{?s}:
       {.field {missing_cols}}."
    )
  }
  invisible(baseline)
}

.sens_as_clean_tibble <- function(df) {
  orig <- df
  if (data.table::is.data.table(df)) {
    df <- data.table::copy(df)
    out <- tibble::new_tibble(.subset(df, seq_along(df)), nrow = nrow(df))
    return(whep_carry_access(out, orig))
  }
  if (dplyr::is_grouped_df(df)) {
    df <- dplyr::ungroup(df)
  }
  if (!tibble::is_tibble(df)) {
    out <- tibble::new_tibble(.subset(df, seq_along(df)), nrow = nrow(df))
    return(whep_carry_access(out, orig))
  }
  if (!is.null(attr(df, ".internal.selfref"))) {
    attr(df, ".internal.selfref") <- NULL
  }
  whep_carry_access(df, orig)
}

.check_unique_sens_keys <- function(df, arg_name) {
  if (nrow(df) == 0L) {
    return(invisible(TRUE))
  }
  key_df <- tibble::new_tibble(
    list(year = df[["year"]], province_name = df[["province_name"]]),
    nrow = nrow(df)
  )
  if (vctrs::vec_duplicate_any(key_df)) {
    cli::cli_abort(
      "{.arg {arg_name}} contains duplicate {.field year} /
       {.field province_name} rows."
    )
  }
  invisible(TRUE)
}

.validate_sens_thresholds <- function(thresholds) {
  if (!is.list(thresholds) || is.data.frame(thresholds)) {
    cli::cli_abort(
      "{.arg thresholds} must be a named list of finite numeric scalars."
    )
  }
  if (length(thresholds) == 0L) {
    return(invisible(thresholds))
  }
  nms <- names(thresholds)
  if (
    is.null(nms) ||
      any(is.na(nms)) ||
      any(!nzchar(nms)) ||
      anyDuplicated(nms) > 0L
  ) {
    cli::cli_abort(
      "{.arg thresholds} must have unique non-empty names."
    )
  }
  for (nm in nms) {
    val <- thresholds[[nm]]
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val)) {
      cli::cli_abort(
        "Threshold {.field {nm}} must be a single finite number."
      )
    }
  }
  invisible(thresholds)
}

.oat_threshold_grid <- function(thresholds, variation) {
  .validate_sens_thresholds(thresholds)
  .validate_sens_variation(variation)
  if (length(thresholds) == 0L) {
    return(tibble::tibble(
      threshold = character(),
      direction = character(),
      th = list()
    ))
  }
  names(thresholds) |>
    purrr::map(function(name) {
      val <- thresholds[[name]]
      lo <- utils::modifyList(
        thresholds,
        stats::setNames(list(val * (1 - variation)), name)
      )
      hi <- utils::modifyList(
        thresholds,
        stats::setNames(list(val * (1 + variation)), name)
      )
      tibble::tibble(
        threshold = name,
        direction = c("low", "high"),
        th = list(lo, hi)
      )
    }) |>
    purrr::list_rbind()
}

.compute_agreement <- function(baseline, result, threshold, direction) {
  req <- c("year", "province_name", "Typology_base")
  if (!is.data.frame(baseline)) {
    cli::cli_abort(
      "{.arg baseline} must be a data frame, not
       {.obj_type_friendly {baseline}}."
    )
  }
  if (!is.data.frame(result)) {
    cli::cli_abort(
      "{.arg result} must be a data frame, not
       {.obj_type_friendly {result}}."
    )
  }
  miss_b <- req[!rlang::has_name(baseline, req)]
  if (length(miss_b) > 0L) {
    cli::cli_abort(
      "{.arg baseline} is missing required column{?s}: {.field {miss_b}}."
    )
  }
  miss_r <- req[!rlang::has_name(result, req)]
  if (length(miss_r) > 0L) {
    cli::cli_abort(
      "{.arg result} is missing required column{?s}: {.field {miss_r}}."
    )
  }
  if (!rlang::is_string(threshold) || !nzchar(threshold)) {
    cli::cli_abort(
      "{.arg threshold} must be a single non-empty character string."
    )
  }
  if (!rlang::is_string(direction) || !nzchar(direction)) {
    cli::cli_abort(
      "{.arg direction} must be a single non-empty character string."
    )
  }

  base_clean <- .sens_as_clean_tibble(baseline)
  res_clean <- .sens_as_clean_tibble(result)
  .check_unique_sens_keys(base_clean, "baseline")
  .check_unique_sens_keys(res_clean, "result")

  joined <- base_clean |>
    dplyr::select(dplyr::all_of(req)) |>
    dplyr::left_join(
      dplyr::select(res_clean, dplyr::all_of(req)),
      by = c("year", "province_name"),
      suffix = c("_base", "_new")
    )

  cmp <- joined[["Typology_base_base"]] == joined[["Typology_base_new"]]
  valid <- !is.na(cmp)
  agreement_pct <- if (any(valid)) mean(cmp[valid]) * 100 else NA_real_

  out <- tibble::tibble(
    threshold = threshold,
    direction = direction,
    agreement_pct = agreement_pct
  )
  whep_carry_access(out, baseline, result)
}
