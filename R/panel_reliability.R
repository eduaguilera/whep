#' Return default log-scale observation reliability by data flag
#'
#' @description
#' Returns the default mapping from FAOSTAT and WHEP observation flags to
#' log-scale relative observation standard deviations (`obs_sd_log`).
#' Defaults are grounded in empirical vintage-disagreement audits comparing
#' `faostat-production` against `faostat-production-old` (392k matched cells)
#' and `faostat-fbs-new` against `faostat-fbs-old` (238k matched cells),
#' complemented by WHEP quality-control weak-observation flags.
#'
#' @return A tibble with columns `flag` (character), `obs_sd_log` (numeric),
#'   `tier` (character), and `basis` (character).
#'
#' @export
#'
#' @examples
#' default_flag_reliability()
default_flag_reliability <- function() {
  tibble::tribble(
    ~flag,           ~obs_sd_log, ~tier,        ~basis,
    "A",             0.03,        "official",   "FAOSTAT official (audit)",
    "Official",      0.03,        "official",   "WHEP/FAOSTAT official",
    "",              0.03,        "official",   "Blank FAOSTAT official",
    "X",             0.08,        "unofficial", "FAOSTAT unofficial / intl",
    "*",             0.08,        "unofficial", "Legacy FAOSTAT unofficial",
    "E",             0.15,        "estimated",  "FAOSTAT estimated (audit)",
    "F",             0.15,        "estimated",  "Legacy FAOSTAT estimate",
    "S",             0.15,        "estimated",  "Standardized / derived",
    "SD",            0.15,        "estimated",  "Derived balance estimate",
    "I",             0.25,        "imputed",    "FAOSTAT imputed (audit)",
    "Im",            0.25,        "imputed",    "Legacy FAOSTAT imputed",
    "Fc",            0.25,        "imputed",    "FAOSTAT calculated / fcst",
    "P",             0.25,        "imputed",    "Provisional figure",
    "carry_forward", 0.35,        "qc_weak",    "WHEP QC flat carry-forward",
    "spike",         0.35,        "qc_weak",    "WHEP QC isolated spike",
    "M",             NA_real_,    "missing",    "FAOSTAT data unavailable"
  )
}

#' Estimate empirical log-scale reliability between two sources or vintages
#'
#' @description
#' Matches two data frames on key columns `by` and quantifies their empirical
#' log-scale disagreement on finite positive pairs (`> min_value`). The implied
#' single-source log standard deviation `mad_sd` equals
#' `stats::mad(log(a / b)) / sqrt(2)` under equal independent log-scale errors.
#'
#' @param data_a A data frame for the first source or vintage.
#' @param data_b A data frame for the second source or vintage.
#' @param value_col Numeric value column to compare (unquoted or string).
#' @param by Non-empty character vector of join key column names present in
#'   both `data_a` and `data_b`.
#' @param stratum Optional character vector of stratification column names
#'   present in `data_a`. When `NULL` (default), computes overall statistics.
#' @param min_value Non-negative numeric threshold; only matched rows with both
#'   values strictly greater than `min_value` are compared. Default: `0`.
#' @param cap_log_diff Positive numeric cap applied to `|log(a / b)|` when
#'   computing `rms_log_diff` so isolated unit errors do not dominate the RMS.
#'   Default: `2`.
#'
#' @return A tibble with `stratum` columns (if supplied) plus `n` (integer),
#'   `pct_changed` (numeric percentage with `|log(a / b)| > 1e-4`),
#'   `med_log_diff`, `p75_log_diff`, `p90_log_diff`, `mad_sd`, and
#'   `rms_log_diff`.
#'
#' @export
#'
#' @examples
#' vintage_a <- tibble::tibble(
#'   polity = c("ESP", "ESP", "FRA", "FRA"),
#'   year = c(2019, 2020, 2019, 2020),
#'   value = c(100, 110, 200, 210)
#' )
#' vintage_b <- tibble::tibble(
#'   polity = c("ESP", "ESP", "FRA", "FRA"),
#'   year = c(2019, 2020, 2019, 2020),
#'   value = c(100, 115, 195, 220)
#' )
#' estimate_source_reliability(
#'   vintage_a,
#'   vintage_b,
#'   value,
#'   by = c("polity", "year")
#' )
estimate_source_reliability <- function(
  data_a,
  data_b,
  value_col,
  by,
  stratum = NULL,
  min_value = 0,
  cap_log_diff = 2
) {
  val_name <- .panel_resolve_col(rlang::enquo(value_col), "value_col")
  .rel_validate_inputs(
    data_a = data_a,
    data_b = data_b,
    val_name = val_name,
    by = by,
    stratum = stratum,
    min_value = min_value,
    cap_log_diff = cap_log_diff
  )

  left_cols <- unique(c(by, stratum, val_name))
  left <- dplyr::select(.panel_as_tibble(data_a), dplyr::all_of(left_cols))
  names(left)[names(left) == val_name] <- ".whep_val_a"

  right_cols <- unique(c(by, val_name))
  right <- dplyr::select(.panel_as_tibble(data_b), dplyr::all_of(right_cols))
  names(right)[names(right) == val_name] <- ".whep_val_b"

  matched <- dplyr::inner_join(left, right, by = by, multiple = "all")
  val_a <- as.numeric(matched$.whep_val_a)
  val_b <- as.numeric(matched$.whep_val_b)
  keep <- is.finite(val_a) &
    is.finite(val_b) &
    val_a > min_value &
    val_b > min_value

  if (!any(keep)) {
    return(.rel_empty_summary(data_a, stratum))
  }

  valid <- matched[keep, , drop = FALSE]
  valid$.whep_log_diff <- log(val_a[keep] / val_b[keep])

  if (is.null(stratum)) {
    return(.rel_summarise_diff(valid$.whep_log_diff, cap_log_diff))
  }

  valid |>
    dplyr::reframe(
      .rel_summarise_diff(.data$.whep_log_diff, cap_log_diff),
      .by = dplyr::all_of(stratum)
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(stratum))) |>
    tibble::as_tibble()
}

#' Pool multiple data sources using inverse-variance precision weights
#'
#' @description
#' Combines multiple source reports for the same `(.by, time_col)` cell using
#' inverse-variance weights \eqn{w_i = 1 / \sigma_i^2} on either the log scale
#' (default, for positive quantities) or the linear scale. Flags inter-source
#' conflicts whenever the maximum standardized pairwise discrepancy exceeds
#' `options$conflict_z`.
#'
#' When opt-in `source_correlation` is supplied (`eduaguilera/whep#1773`,
#' Decision J4), correlated pairs share off-diagonal correlation \eqn{\rho_{ij}}
#' in `[0, 0.99]` and pooling uses generalized least squares (GLS) over
#' \eqn{\Sigma = \mathrm{diag}(\sigma) R \mathrm{diag}(\sigma)} with weights
#' \eqn{w = \Sigma^{-1} \mathbf{1} / (\mathbf{1}^\top \Sigma^{-1} \mathbf{1})},
#' pooled mean \eqn{\mu = \sum_i w_i y_i}, pooled variance
#' \eqn{1 / (\mathbf{1}^\top \Sigma^{-1} \mathbf{1})}, and pairwise conflict
#' denominator \eqn{\sqrt{\sigma_i^2 + \sigma_j^2 - 2\rho_{ij}\sigma_i\sigma_j}}.
#' Leaving `source_correlation = NULL` (default) assumes independent sources
#' (`rho = 0`) and preserves legacy behavior bit-for-bit.
#'
#' Note that under unconstrained GLS with strongly unequal observation SDs
#' (\eqn{\rho > \sigma_{\min} / \sigma_{\max}}), the noisier correlated source
#' receives a negative weight to cancel shared error; use
#' [diagnose_precision_pooling()] to inspect point shifts and SD inflation
#' before adopting a correlation setting.
#'
#' @param data A data frame containing multi-source observations.
#' @param value_col Numeric value column to pool (unquoted or string).
#' @param source_col Column identifying the data source (unquoted or string).
#' @param time_col Time index column (unquoted or string). Default: `year`.
#' @param .by Optional character vector of cell grouping columns.
#' @param options Named list of optional pooling settings:
#'   - `sd_col`: Optional column name of per-row observation SDs.
#'   - `flag_col`: Optional column name of observation flags mapped via
#'     `reliability`.
#'   - `reliability`: Flag-to-SD lookup tibble (default
#'     [default_flag_reliability()]).
#'   - `scale`: Pooling scale, `"log"` (default) or `"linear"`.
#'   - `conflict_z`: Positive z-score threshold flagging conflict (default `3`).
#'   - `default_sd`: Fallback observation SD for unmapped rows (default `0.20`).
#'   - `source_correlation`: Optional fallback location for `source_correlation`
#'     when the top-level argument is `NULL`.
#' @param source_correlation Optional pairwise error correlation specification
#'   for derived source pairs: `NULL` (default, independent `rho = 0`), a data
#'   frame or tibble with columns `source_a`, `source_b`, and `rho` (such as
#'   [default_source_correlations()]), or a list of `(source_a, source_b, rho)`
#'   entries. Every `rho` must lie in `[0, 0.99]` and imply a strictly positive
#'   definite correlation matrix.
#'
#' @return An ungrouped tibble with one row per `(.by, time_col)` cell sorted
#'   by `c(.by, time_col)`, containing the cell keys, the pooled value column
#'   named `value_col`, `sd_log` (when `scale == "log"`) or `sd` (when
#'   `scale == "linear"`), `n_sources`, `sources`, `conflict`, and `max_z`.
#'
#' @export
#'
#' @examples
#' multi <- tibble::tibble(
#'   polity = c("ESP", "ESP", "ESP", "ESP"),
#'   year = c(2020, 2020, 2021, 2021),
#'   source = c("official", "estimate", "official", "estimate"),
#'   flag = c("A", "E", "A", "E"),
#'   value = c(100, 105, 110, 200)
#' )
#' pool_sources_precision(
#'   multi,
#'   value,
#'   source,
#'   .by = "polity",
#'   options = list(flag_col = "flag")
#' )
pool_sources_precision <- function(
  data,
  value_col,
  source_col,
  time_col = year,
  .by = NULL,
  options = list(),
  source_correlation = NULL
) {
  val_name <- .panel_resolve_col(rlang::enquo(value_col), "value_col")
  src_name <- .panel_resolve_col(rlang::enquo(source_col), "source_col")
  time_name <- .panel_resolve_col(rlang::enquo(time_col), "time_col")
  opts <- .pool_parse_options(options)
  if (!is.null(source_correlation) && !is.null(opts$source_correlation)) {
    cli::cli_abort(
      "Supply {.arg source_correlation} either directly or in {.code options$source_correlation}, not both.",
      class = "whep_source_correlation_error"
    )
  }
  corr_raw <- if (!is.null(source_correlation)) {
    source_correlation
  } else {
    opts$source_correlation
  }
  corr_spec <- .cj4_parse_source_corr(corr_raw)
  by_cols <- if (is.null(.by)) character(0) else .by

  .pool_validate_inputs(
    data = data,
    val_name = val_name,
    src_name = src_name,
    time_name = time_name,
    by_cols = by_cols,
    opts = opts
  )

  cell_keys <- c(by_cols, time_name)
  sd_out_name <- if (opts$scale == "log") "sd_log" else "sd"

  if (nrow(data) == 0L) {
    return(.pool_empty_output(data, cell_keys, val_name, sd_out_name))
  }

  obs_sd <- .pool_resolve_sd(data, opts)
  val_num <- as.numeric(data[[val_name]])
  if (opts$scale == "log" && any(is.finite(val_num) & val_num < 0)) {
    cli::cli_abort(
      "Negative values in {.field {val_name}} are invalid on `scale = \"log\"`."
    )
  }

  work <- .panel_as_tibble(data)[, cell_keys, drop = FALSE]
  work[[".whep_val"]] <- val_num
  work[[".whep_src"]] <- as.character(data[[src_name]])
  work[[".whep_sd"]] <- obs_sd
  work <- dplyr::arrange(work, dplyr::across(dplyr::all_of(cell_keys)))

  grp_id <- data.table::rleidv(work, cols = cell_keys)
  first_rows <- !duplicated(grp_id)
  keys_out <- work[first_rows, cell_keys, drop = FALSE]

  idx_list <- unname(split(seq_len(nrow(work)), grp_id))
  val_vec <- work[[".whep_val"]]
  src_vec <- work[[".whep_src"]]
  sd_vec <- work[[".whep_sd"]]

  pooled <- purrr::map(
    idx_list,
    .pool_cell_slice,
    val_vec = val_vec,
    src_vec = src_vec,
    sd_vec = sd_vec,
    opts = opts,
    corr_spec = corr_spec
  )

  res <- keys_out
  res[[val_name]] <- purrr::map_dbl(pooled, "value")
  res[[sd_out_name]] <- purrr::map_dbl(pooled, "sd_out")
  res[["n_sources"]] <- purrr::map_int(pooled, "n_sources")
  res[["sources"]] <- purrr::map_chr(pooled, "sources")
  res[["conflict"]] <- purrr::map_lgl(pooled, "conflict")
  res[["max_z"]] <- purrr::map_dbl(pooled, "max_z")
  tibble::as_tibble(res)
}

.panel_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    return(tibble::as_tibble(as.data.frame(x)))
  }
  tibble::as_tibble(x)
}

.panel_valid_methods <- function() {
  c(
    "ssm_peer",
    "ssm_local",
    "ssm_proxy",
    "kalman_llt",
    "monotone_cubic",
    "donor_share",
    "interp_log",
    "interp_linear",
    "carry_last",
    "leave_open"
  )
}

.panel_resolve_col <- function(quo, arg_name) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) {
    cli::cli_abort("{.arg {arg_name}} must be a column name.")
  }
  rlang::as_name(quo)
}

.panel_col_as_char <- function(col_nm, df) {
  as.character(df[[col_nm]])
}

.panel_col_val <- function(col_nm, df) {
  df[[col_nm]]
}

.panel_make_key <- function(df, cols) {
  if (is.null(cols) || length(cols) == 0L) {
    return(rep("__all__", nrow(df)))
  }
  if (length(cols) == 1L) {
    return(as.character(df[[cols]]))
  }
  parts <- lapply(cols, .panel_col_as_char, df = df)
  do.call(paste, c(parts, list(sep = "\x1f")))
}

.panel_validate_keys <- function(
  data,
  val_nm,
  time_nm,
  .by,
  arg_name = "data"
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg {arg_name}} must be a data frame or tibble.")
  }
  if (
    !is.null(.by) &&
      (!is.character(.by) || anyNA(.by) || any(!nzchar(.by)))
  ) {
    cli::cli_abort("{.arg .by} must be {.code NULL} or a character vector.")
  }
  req_cols <- unique(c(val_nm, time_nm, .by))
  missing_cols <- setdiff(req_cols, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      paste0(
        "{cli::qty(length(missing_cols))}Column{?s} ",
        "{.val {missing_cols}} not found in {.arg {arg_name}}."
      )
    )
  }
  if (nrow(data) == 0L) {
    return(invisible(TRUE))
  }
  .panel_validate_val_time(data, val_nm, time_nm, arg_name)

  key_cols <- c(.by, time_nm)
  if (anyDuplicated(.panel_make_key(data, key_cols)) > 0L) {
    cli::cli_abort(
      "Duplicate {.val {key_cols}} keys found in {.arg {arg_name}}."
    )
  }
  invisible(TRUE)
}

.panel_validate_val_time <- function(data, val_nm, time_nm, arg_name) {
  val_vec <- data[[val_nm]]
  if (!is.numeric(val_vec) && !all(is.na(val_vec))) {
    cli::cli_abort(
      "Column {.val {val_nm}} in {.arg {arg_name}} must be numeric."
    )
  }
  if (any(is.infinite(val_vec) | is.nan(val_vec))) {
    cli::cli_abort(
      "Column {.val {val_nm}} in {.arg {arg_name}} must not contain Inf or NaN."
    )
  }

  time_vec <- data[[time_nm]]
  if (!is.numeric(time_vec) || any(!is.finite(time_vec))) {
    cli::cli_abort(
      "Column {.val {time_nm}} in {.arg {arg_name}} must be finite numeric."
    )
  }
  if (any(time_vec != floor(time_vec))) {
    cli::cli_abort(
      "Column {.val {time_nm}} in {.arg {arg_name}} must be integer-valued."
    )
  }
  invisible(TRUE)
}

.panel_check_scalar_num <- function(
  val,
  label,
  low = -Inf,
  high = Inf,
  open = FALSE,
  allow_inf = FALSE
) {
  if (!is.numeric(val) || length(val) != 1L || is.na(val)) {
    cli::cli_abort("{.code {label}} must be a single numeric value.")
  }
  if (!allow_inf && !is.finite(val)) {
    cli::cli_abort("{.code {label}} must be finite.")
  }
  bad <- if (open) val <= low || val >= high else val < low || val > high
  if (bad) {
    cli::cli_abort("{.code {label}} is out of valid range.")
  }
  invisible(TRUE)
}

.panel_merge_options <- function(options, defaults) {
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  if (length(options) == 0L) {
    return(defaults)
  }
  opt_nms <- names(options)
  if (is.null(opt_nms) || any(!nzchar(opt_nms))) {
    cli::cli_abort("All elements of {.arg options} must be named.")
  }
  unknown <- setdiff(opt_nms, names(defaults))
  if (length(unknown) > 0L) {
    cli::cli_abort("Unknown option{?s} in {.arg options}: {.val {unknown}}.")
  }
  defaults[opt_nms] <- options
  defaults
}

.panel_check_opt_col <- function(col_nm, data, opt_nm, numeric_only = FALSE) {
  if (is.null(col_nm)) {
    return(invisible(TRUE))
  }
  if (!rlang::is_string(col_nm)) {
    cli::cli_abort("{.code options${opt_nm}} must be a single column name.")
  }
  if (!rlang::has_name(data, col_nm)) {
    cli::cli_abort(
      "Column {.val {col_nm}} from {.code options${opt_nm}} not in {.arg data}."
    )
  }
  if (numeric_only && nrow(data) > 0L) {
    v <- data[[col_nm]]
    if (!is.numeric(v) && !all(is.na(v))) {
      cli::cli_abort(
        "Column {.val {col_nm}} from {.code options${opt_nm}} must be numeric."
      )
    }
  }
  invisible(TRUE)
}

.panel_check_reliability <- function(rel, label = "options$reliability") {
  if (is.null(rel)) {
    return(invisible(TRUE))
  }
  if (
    !is.data.frame(rel) ||
      !all(c("flag", "obs_sd_log") %in% names(rel))
  ) {
    cli::cli_abort(c(
      "{.code {label}} must be a data frame with columns",
      "*" = "{.val flag} and {.val obs_sd_log}."
    ))
  }
  invisible(TRUE)
}

.rel_validate_inputs <- function(
  data_a,
  data_b,
  val_name,
  by,
  stratum,
  min_value,
  cap_log_diff
) {
  if (!is.data.frame(data_a)) {
    cli::cli_abort("{.arg data_a} must be a data frame.")
  }
  if (!is.data.frame(data_b)) {
    cli::cli_abort("{.arg data_b} must be a data frame.")
  }
  if (!rlang::has_name(data_a, val_name)) {
    cli::cli_abort(
      "Column {.field {val_name}} not found in {.arg data_a}."
    )
  }
  if (!rlang::has_name(data_b, val_name)) {
    cli::cli_abort(
      "Column {.field {val_name}} not found in {.arg data_b}."
    )
  }
  if (
    !rlang::is_character(by) ||
      length(by) == 0L ||
      any(is.na(by) | !nzchar(by))
  ) {
    cli::cli_abort("{.arg by} must be a non-empty character vector.")
  }
  miss_a <- setdiff(by, names(data_a))
  if (length(miss_a) > 0L) {
    cli::cli_abort(
      "Join key{?s} {.field {miss_a}} not found in {.arg data_a}."
    )
  }
  miss_b <- setdiff(by, names(data_b))
  if (length(miss_b) > 0L) {
    cli::cli_abort(
      "Join key{?s} {.field {miss_b}} not found in {.arg data_b}."
    )
  }
  if (!is.null(stratum)) {
    if (
      !rlang::is_character(stratum) ||
        length(stratum) == 0L ||
        any(is.na(stratum) | !nzchar(stratum))
    ) {
      cli::cli_abort(
        "{.arg stratum} must be `NULL` or a non-empty character vector."
      )
    }
    miss_s <- setdiff(stratum, names(data_a))
    if (length(miss_s) > 0L) {
      cli::cli_abort(
        "Stratum column{?s} {.field {miss_s}} not found in {.arg data_a}."
      )
    }
  }
  .panel_check_scalar_num(min_value, "min_value", low = 0)
  .panel_check_scalar_num(cap_log_diff, "cap_log_diff", low = 0, open = TRUE)
  invisible(TRUE)
}

.rel_summarise_diff <- function(log_diff, cap_log_diff) {
  n <- as.integer(length(log_diff))
  if (n == 0L) {
    return(tibble::tibble(
      n = 0L,
      pct_changed = NA_real_,
      med_log_diff = NA_real_,
      p75_log_diff = NA_real_,
      p90_log_diff = NA_real_,
      mad_sd = NA_real_,
      rms_log_diff = NA_real_
    ))
  }
  abs_diff <- abs(log_diff)
  capped <- pmin(abs_diff, cap_log_diff)
  tibble::tibble(
    n = n,
    pct_changed = 100 * mean(abs_diff > 1e-4),
    med_log_diff = stats::median(abs_diff),
    p75_log_diff = unname(stats::quantile(abs_diff, 0.75, names = FALSE)),
    p90_log_diff = unname(stats::quantile(abs_diff, 0.90, names = FALSE)),
    mad_sd = stats::mad(log_diff) / sqrt(2),
    rms_log_diff = sqrt(mean(capped^2))
  )
}

.rel_empty_summary <- function(data_a, stratum) {
  if (is.null(stratum)) {
    return(.rel_summarise_diff(numeric(0), 1))
  }
  proto <- .panel_as_tibble(data_a)[0L, stratum, drop = FALSE]
  metrics <- tibble::tibble(
    n = integer(0),
    pct_changed = numeric(0),
    med_log_diff = numeric(0),
    p75_log_diff = numeric(0),
    p90_log_diff = numeric(0),
    mad_sd = numeric(0),
    rms_log_diff = numeric(0)
  )
  dplyr::bind_cols(proto, metrics)
}

.pool_parse_options <- function(options) {
  defaults <- list(
    sd_col = NULL,
    flag_col = NULL,
    reliability = NULL,
    scale = "log",
    conflict_z = 3,
    default_sd = 0.20,
    source_correlation = NULL
  )
  defaults <- .panel_merge_options(options, defaults)
  scale <- defaults$scale
  defaults$scale <- rlang::arg_match(scale, c("log", "linear"))
  .panel_check_scalar_num(
    defaults$conflict_z,
    "options$conflict_z",
    low = 0,
    open = TRUE
  )
  .panel_check_scalar_num(
    defaults$default_sd,
    "options$default_sd",
    low = 0,
    open = TRUE
  )
  .panel_check_reliability(defaults$reliability)
  defaults
}

.pool_validate_inputs <- function(
  data,
  val_name,
  src_name,
  time_name,
  by_cols,
  opts
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  if (length(by_cols) > 0L) {
    if (
      !rlang::is_character(by_cols) ||
        any(is.na(by_cols) | !nzchar(by_cols))
    ) {
      cli::cli_abort("{.arg .by} must be `NULL` or a character vector.")
    }
  }
  required <- unique(c(val_name, src_name, time_name, by_cols))
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {missing_cols}} not found in {.arg data}."
    )
  }
  if (!is.null(opts$sd_col)) {
    if (!rlang::is_string(opts$sd_col) || !rlang::has_name(data, opts$sd_col)) {
      cli::cli_abort(
        "{.arg options$sd_col} must name a column in {.arg data}."
      )
    }
  }
  if (!is.null(opts$flag_col)) {
    if (
      !rlang::is_string(opts$flag_col) || !rlang::has_name(data, opts$flag_col)
    ) {
      cli::cli_abort(
        "{.arg options$flag_col} must name a column in {.arg data}."
      )
    }
  }
  invisible(TRUE)
}

.pool_resolve_sd <- function(data, opts) {
  n <- nrow(data)
  if (!is.null(opts$sd_col)) {
    sd_vals <- as.numeric(data[[opts$sd_col]])
    bad <- !is.na(sd_vals) & (!is.finite(sd_vals) | sd_vals <= 0)
    if (any(bad)) {
      cli::cli_abort(
        "Non-missing values in {.field {opts$sd_col}} must be positive."
      )
    }
    sd_vals[is.na(sd_vals)] <- opts$default_sd
    return(sd_vals)
  }

  if (!is.null(opts$flag_col)) {
    rel <- if (is.null(opts$reliability)) {
      default_flag_reliability()
    } else {
      opts$reliability
    }
    flags <- as.character(data[[opts$flag_col]])
    hit <- match(flags, as.character(rel$flag))
    sd_vals <- as.numeric(rel$obs_sd_log[hit])
    sd_vals[!is.finite(sd_vals) | sd_vals <= 0] <- opts$default_sd
    return(sd_vals)
  }

  rep(opts$default_sd, n)
}

.pool_empty_output <- function(data, cell_keys, val_name, sd_out_name) {
  out <- .panel_as_tibble(data)[0L, cell_keys, drop = FALSE]
  out[[val_name]] <- numeric(0)
  out[[sd_out_name]] <- numeric(0)
  out[["n_sources"]] <- integer(0)
  out[["sources"]] <- character(0)
  out[["conflict"]] <- logical(0)
  out[["max_z"]] <- numeric(0)
  out
}

.pool_cell_slice <- function(
  idx,
  val_vec,
  src_vec,
  sd_vec,
  opts,
  corr_spec = NULL
) {
  v <- val_vec[idx]
  s <- sd_vec[idx]
  src <- src_vec[idx]
  keep <- is.finite(v)

  if (!any(keep)) {
    return(list(
      value = NA_real_,
      sd_out = NA_real_,
      n_sources = 0L,
      sources = NA_character_,
      conflict = FALSE,
      max_z = NA_real_
    ))
  }

  v <- v[keep]
  s <- s[keep]
  src <- src[keep]
  uniq_src <- sort(unique(src[!is.na(src)]))
  src_label <- if (length(uniq_src) == 0L) {
    NA_character_
  } else {
    paste(uniq_src, collapse = ",")
  }
  n_src <- as.integer(length(v))

  use_corr <- !is.null(corr_spec) && corr_spec$has_nonzero && n_src >= 2L
  combined <- if (!use_corr) {
    if (opts$scale == "log") {
      .pool_combine_log(v, s, opts$conflict_z)
    } else {
      .pool_combine_linear(v, s, opts$conflict_z)
    }
  } else if (opts$scale == "log") {
    .cj4_combine_log_corr(v, s, src, opts$conflict_z, corr_spec)
  } else {
    .cj4_combine_linear_corr(v, s, src, opts$conflict_z, corr_spec)
  }

  list(
    value = combined$value,
    sd_out = combined$sd_out,
    n_sources = n_src,
    sources = src_label,
    conflict = combined$conflict,
    max_z = combined$max_z
  )
}

.pool_combine_log <- function(v, s, conflict_z) {
  if (all(v == 0)) {
    return(list(
      value = 0,
      sd_out = 0,
      conflict = FALSE,
      max_z = 0
    ))
  }

  if (all(v > 0)) {
    y <- log(v)
    w <- 1 / (s^2)
    w_sum <- sum(w)
    mu <- sum(w * y) / w_sum
    sd_pool <- 1 / sqrt(w_sum)
    max_z <- .pool_max_pairwise_z(y, s)
    return(list(
      value = exp(mu),
      sd_out = sd_pool,
      conflict = !is.na(max_z) && max_z > conflict_z,
      max_z = max_z
    ))
  }

  pos_scale <- max(abs(v[v > 0]))
  sd_lin <- pmax(pmax(abs(v), pos_scale) * s, 1e-6)
  lin <- .pool_combine_linear(v, sd_lin, conflict_z)
  list(
    value = lin$value,
    sd_out = lin$sd_out / pmax(abs(lin$value), 1e-6),
    conflict = lin$conflict,
    max_z = lin$max_z
  )
}

.pool_combine_linear <- function(v, s, conflict_z) {
  w <- 1 / (s^2)
  w_sum <- sum(w)
  mu <- sum(w * v) / w_sum
  sd_pool <- 1 / sqrt(w_sum)
  max_z <- .pool_max_pairwise_z(v, s)
  list(
    value = mu,
    sd_out = sd_pool,
    conflict = !is.na(max_z) && max_z > conflict_z,
    max_z = max_z
  )
}

.pool_max_pairwise_z <- function(y, s) {
  if (length(y) < 2L) {
    return(NA_real_)
  }
  dy <- abs(outer(y, y, "-"))
  denom <- sqrt(outer(s^2, s^2, "+"))
  z_mat <- dy / denom
  max(z_mat[upper.tri(z_mat)])
}
