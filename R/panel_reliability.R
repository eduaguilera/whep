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

  val_a_all <- as.numeric(data_a[[val_name]])
  keep_a <- is.finite(val_a_all) & val_a_all > min_value
  val_b_all <- as.numeric(data_b[[val_name]])
  keep_b <- is.finite(val_b_all) & val_b_all > min_value
  if (!any(keep_a) || !any(keep_b)) {
    return(whep_carry_access(
      .rel_empty_summary(data_a, stratum),
      data_a,
      data_b
    ))
  }

  left_keys <- unique(c(by, stratum))
  left_list <- lapply(as.list(data_a)[left_keys], `[`, keep_a)
  left_list[[".whep_val_a"]] <- val_a_all[keep_a]
  left_dt <- data.table::setDT(left_list)

  right_list <- lapply(as.list(data_b)[by], `[`, keep_b)
  right_list[[".whep_val_b"]] <- val_b_all[keep_b]
  right_dt <- data.table::setDT(right_list)

  matched <- .rel_inner_join(left_dt, right_dt, by)
  if (nrow(matched) == 0L) {
    return(whep_carry_access(
      .rel_empty_summary(data_a, stratum),
      data_a,
      data_b
    ))
  }

  log_diff <- log(matched[[".whep_val_a"]] / matched[[".whep_val_b"]])
  if (is.null(stratum)) {
    return(whep_carry_access(
      .rel_summarise_diff(log_diff, cap_log_diff),
      data_a,
      data_b
    ))
  }

  data.table::set(matched, j = ".whep_log_diff", value = log_diff)
  res_dt <- matched[,
    .rel_summarise_diff_list(.SD[[1L]], cap_log_diff),
    by = stratum,
    .SDcols = ".whep_log_diff"
  ]
  data.table::setorderv(res_dt, stratum, na.last = TRUE)
  out <- tibble::new_tibble(as.list(res_dt), nrow = nrow(res_dt))
  whep_carry_access(out, data_a, data_b)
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
    return(whep_carry_access(
      .pool_empty_output(data, cell_keys, val_name, sd_out_name),
      data
    ))
  }

  obs_sd <- .pool_resolve_sd(data, opts)
  val_num <- as.numeric(data[[val_name]])
  if (opts$scale == "log" && any(is.finite(val_num) & val_num < 0)) {
    cli::cli_abort(
      "Negative values in {.field {val_name}} are invalid on `scale = \"log\"`."
    )
  }

  work_list <- as.list(data)[cell_keys]
  work_list[[".whep_val"]] <- val_num
  work_list[[".whep_src"]] <- as.character(data[[src_name]])
  work_list[[".whep_sd"]] <- obs_sd
  work_dt <- data.table::as.data.table(work_list)
  data.table::setorderv(work_dt, cell_keys, na.last = TRUE)

  n_work <- nrow(work_dt)
  grp_id <- data.table::rleidv(work_dt, cols = cell_keys)
  n_cells <- grp_id[[n_work]]
  first_pos <- if (n_work == 1L) {
    1L
  } else {
    c(1L, which(grp_id[-1L] != grp_id[-n_work]) + 1L)
  }
  keys_list <- lapply(as.list(work_dt)[cell_keys], `[`, first_pos)

  pooled <- .pool_eval_cells(
    grp_id = grp_id,
    val_vec = work_dt[[".whep_val"]],
    src_vec = work_dt[[".whep_src"]],
    sd_vec = work_dt[[".whep_sd"]],
    n_cells = n_cells,
    opts = opts,
    corr_spec = corr_spec
  )

  out_list <- keys_list
  out_list[[val_name]] <- pooled$value
  out_list[[sd_out_name]] <- pooled$sd_out
  out_list[["n_sources"]] <- pooled$n_sources
  out_list[["sources"]] <- pooled$sources
  out_list[["conflict"]] <- pooled$conflict
  out_list[["max_z"]] <- pooled$max_z
  out <- tibble::new_tibble(out_list, nrow = n_cells)
  whep_carry_access(out, data)
}

.panel_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    out <- tibble::new_tibble(as.list(data.table::copy(x)), nrow = nrow(x))
    return(whep_carry_access(out, x))
  }
  whep_carry_access(tibble::as_tibble(x), x)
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

.panel_encode_key_col <- function(col_nm, df) {
  x <- as.character(df[[col_nm]])
  if (anyNA(x)) {
    x[is.na(x)] <- "\x1dNA\x1d"
  }
  empty <- !nzchar(x)
  if (any(empty)) {
    x[empty] <- "\x1dEMPTY\x1d"
  }
  x
}

.panel_make_key <- function(df, cols) {
  if (is.null(cols) || length(cols) == 0L) {
    return(rep("__all__", nrow(df)))
  }
  if (length(cols) == 1L) {
    return(.panel_encode_key_col(cols, df))
  }
  parts <- lapply(cols, .panel_encode_key_col, df = df)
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

.rel_inner_join <- function(left_dt, right_dt, by) {
  for (col in by) {
    a_col <- left_dt[[col]]
    b_col <- right_dt[[col]]
    if (is.factor(a_col) && is.character(b_col)) {
      data.table::set(left_dt, j = col, value = as.character(a_col))
    } else if (is.character(a_col) && is.factor(b_col)) {
      data.table::set(right_dt, j = col, value = as.character(b_col))
    } else if (is.factor(a_col) && is.factor(b_col)) {
      if (!identical(levels(a_col), levels(b_col))) {
        data.table::set(left_dt, j = col, value = as.character(a_col))
        data.table::set(right_dt, j = col, value = as.character(b_col))
      }
    }
  }
  right_dt[left_dt, on = by, nomatch = 0L, allow.cartesian = TRUE]
}

.rel_summarise_diff_list <- function(log_diff, cap_log_diff) {
  n <- as.integer(length(log_diff))
  if (n == 0L) {
    return(list(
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
  qs <- unname(stats::quantile(abs_diff, c(0.75, 0.90), names = FALSE))
  list(
    n = n,
    pct_changed = 100 * mean(abs_diff > 1e-4),
    med_log_diff = stats::median(abs_diff),
    p75_log_diff = qs[[1L]],
    p90_log_diff = qs[[2L]],
    mad_sd = stats::mad(log_diff) / sqrt(2),
    rms_log_diff = sqrt(mean(capped^2))
  )
}

.rel_summarise_diff <- function(log_diff, cap_log_diff) {
  tibble::new_tibble(
    .rel_summarise_diff_list(log_diff, cap_log_diff),
    nrow = 1L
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
    bad <- is.nan(sd_vals) |
      (!is.na(sd_vals) & (!is.finite(sd_vals) | sd_vals <= 0))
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

.pool_eval_cells <- function(
  grp_id,
  val_vec,
  src_vec,
  sd_vec,
  n_cells,
  opts,
  corr_spec
) {
  out_val <- rep(NA_real_, n_cells)
  out_sd <- rep(NA_real_, n_cells)
  out_n <- integer(n_cells)
  out_src <- rep(NA_character_, n_cells)
  out_conf <- logical(n_cells)
  out_maxz <- rep(NA_real_, n_cells)

  fin_idx <- which(is.finite(val_vec))
  if (length(fin_idx) == 0L) {
    return(list(
      value = out_val,
      sd_out = out_sd,
      n_sources = out_n,
      sources = out_src,
      conflict = out_conf,
      max_z = out_maxz
    ))
  }

  g_fin <- grp_id[fin_idx]
  v_fin <- val_vec[fin_idx]
  s_fin <- sd_vec[fin_idx]
  src_fin <- src_vec[fin_idx]

  n_src <- as.integer(tabulate(g_fin, nbins = n_cells))
  out_n <- n_src
  out_src <- .pool_build_sources(g_fin, src_fin, n_cells)

  is_log <- identical(opts$scale, "log")
  if (is_log) {
    n_pos <- tabulate(g_fin[v_fin > 0], nbins = n_cells)
    n_zero <- tabulate(g_fin[v_fin == 0], nbins = n_cells)
    all_zero <- n_src > 0L & n_zero == n_src
    all_pos <- n_src > 0L & n_pos == n_src
    mixed <- n_src > 0L & !all_zero & !all_pos
    if (any(all_zero)) {
      out_val[all_zero] <- 0
      out_sd[all_zero] <- 0
      out_conf[all_zero] <- FALSE
      out_maxz[all_zero] <- 0
    }
  } else {
    all_zero <- rep(FALSE, n_cells)
    all_pos <- rep(FALSE, n_cells)
    mixed <- rep(FALSE, n_cells)
  }

  has_corr <- !is.null(corr_spec) && isTRUE(corr_spec$has_nonzero)
  corr_cells <- rep(FALSE, n_cells)
  if (has_corr) {
    in_corr <- !is.na(src_fin) & (src_fin %in% corr_spec$sources)
    n_corr <- tabulate(g_fin[in_corr], nbins = n_cells)
    corr_cells <- n_src >= 2L & n_corr >= 2L & !all_zero
  }

  if (is_log) {
    ind_pos <- all_pos & !corr_cells
    if (any(ind_pos)) {
      mask <- ind_pos[g_fin]
      res <- .pool_combine_indep_vec(
        g_sub = g_fin[mask],
        y_sub = log(v_fin[mask]),
        s_sub = s_fin[mask],
        is_log = TRUE,
        conflict_z = opts$conflict_z,
        n_cells = n_cells
      )
      out_val[res$g] <- res$value
      out_sd[res$g] <- res$sd_out
      out_conf[res$g] <- res$conflict
      out_maxz[res$g] <- res$max_z
    }
    ind_mix <- mixed & !corr_cells
    if (any(ind_mix)) {
      mask <- ind_mix[g_fin]
      res <- .pool_combine_mixed_vec(
        g_sub = g_fin[mask],
        v_sub = v_fin[mask],
        s_sub = s_fin[mask],
        conflict_z = opts$conflict_z,
        n_cells = n_cells
      )
      out_val[res$g] <- res$value
      out_sd[res$g] <- res$sd_out
      out_conf[res$g] <- res$conflict
      out_maxz[res$g] <- res$max_z
    }
  } else {
    ind_lin <- n_src > 0L & !corr_cells
    if (any(ind_lin)) {
      mask <- ind_lin[g_fin]
      res <- .pool_combine_indep_vec(
        g_sub = g_fin[mask],
        y_sub = v_fin[mask],
        s_sub = s_fin[mask],
        is_log = FALSE,
        conflict_z = opts$conflict_z,
        n_cells = n_cells
      )
      out_val[res$g] <- res$value
      out_sd[res$g] <- res$sd_out
      out_conf[res$g] <- res$conflict
      out_maxz[res$g] <- res$max_z
    }
  }

  if (any(corr_cells)) {
    res_c <- .pool_combine_corr_vec(
      g_fin = g_fin,
      v_fin = v_fin,
      s_fin = s_fin,
      src_fin = src_fin,
      corr_cells = corr_cells,
      all_pos = all_pos,
      mixed = mixed,
      is_log = is_log,
      conflict_z = opts$conflict_z,
      corr_spec = corr_spec,
      n_cells = n_cells
    )
    out_val[res_c$g] <- res_c$value
    out_sd[res_c$g] <- res_c$sd_out
    out_conf[res_c$g] <- res_c$conflict
    out_maxz[res_c$g] <- res_c$max_z
  }

  list(
    value = out_val,
    sd_out = out_sd,
    n_sources = out_n,
    sources = out_src,
    conflict = out_conf,
    max_z = out_maxz
  )
}

.pool_build_sources <- function(g_fin, src_fin, n_cells) {
  out <- rep(NA_character_, n_cells)
  ok_s <- !is.na(src_fin)
  if (!any(ok_s)) {
    return(out)
  }
  s_ok <- src_fin[ok_s]
  u_src <- sort(unique(s_ok))
  rk <- data.table::chmatch(s_ok, u_src)
  dt_s <- data.table::data.table(.g = g_fin[ok_s], .rk = rk)
  data.table::setorderv(dt_s, c(".g", ".rk"))

  m <- nrow(dt_s)
  g_s <- dt_s[[".g"]]
  rk_s <- dt_s[[".rk"]]
  keep_u <- if (m == 1L) {
    TRUE
  } else {
    c(TRUE, g_s[-1L] != g_s[-m] | rk_s[-1L] != rk_s[-m])
  }
  gu <- g_s[keep_u]
  su <- u_src[rk_s[keep_u]]
  mu <- length(gu)

  cnt <- tabulate(gu, nbins = n_cells)
  starts <- integer(n_cells)
  pos <- if (mu == 1L) 1L else c(1L, which(gu[-1L] != gu[-mu]) + 1L)
  starts[gu[pos]] <- pos

  c1 <- which(cnt == 1L)
  if (length(c1) > 0L) {
    out[c1] <- su[starts[c1]]
  }
  c2 <- which(cnt == 2L)
  if (length(c2) > 0L) {
    p2 <- starts[c2]
    out[c2] <- paste0(su[p2], ",", su[p2 + 1L])
  }
  c3 <- which(cnt == 3L)
  if (length(c3) > 0L) {
    p3 <- starts[c3]
    out[c3] <- paste0(su[p3], ",", su[p3 + 1L], ",", su[p3 + 2L])
  }
  c4 <- which(cnt >= 4L)
  if (length(c4) > 0L) {
    keep_big <- cnt[gu] >= 4L
    dt_big <- data.table::data.table(.g = gu[keep_big], .s = su[keep_big])
    agg <- dt_big[,
      list(.lbl = paste(.SD[[1L]], collapse = ",")),
      by = ".g",
      .SDcols = ".s"
    ]
    out[agg[[".g"]]] <- agg[[".lbl"]]
  }
  out
}

.pool_vec_max_z <- function(g_sub, y_sub, s_sub, n_cells) {
  res_z <- rep(NA_real_, n_cells)
  m <- length(g_sub)
  if (m < 2L) {
    return(res_z)
  }
  run_start <- c(1L, which(g_sub[-1L] != g_sub[-m]) + 1L)
  run_end <- c(run_start[-1L] - 1L, m)
  run_len <- run_end - run_start + 1L
  run_g <- g_sub[run_start]
  s2 <- s_sub * s_sub

  i2 <- which(run_len == 2L)
  if (length(i2) > 0L) {
    p <- run_start[i2]
    res_z[run_g[i2]] <- abs(y_sub[p] - y_sub[p + 1L]) / sqrt(s2[p] + s2[p + 1L])
  }
  i3 <- which(run_len == 3L)
  if (length(i3) > 0L) {
    p <- run_start[i3]
    z01 <- abs(y_sub[p] - y_sub[p + 1L]) / sqrt(s2[p] + s2[p + 1L])
    z02 <- abs(y_sub[p] - y_sub[p + 2L]) / sqrt(s2[p] + s2[p + 2L])
    z12 <- abs(y_sub[p + 1L] - y_sub[p + 2L]) / sqrt(s2[p + 1L] + s2[p + 2L])
    res_z[run_g[i3]] <- pmax(z01, z02, z12)
  }
  i4 <- which(run_len == 4L)
  if (length(i4) > 0L) {
    p <- run_start[i4]
    z01 <- abs(y_sub[p] - y_sub[p + 1L]) / sqrt(s2[p] + s2[p + 1L])
    z02 <- abs(y_sub[p] - y_sub[p + 2L]) / sqrt(s2[p] + s2[p + 2L])
    z03 <- abs(y_sub[p] - y_sub[p + 3L]) / sqrt(s2[p] + s2[p + 3L])
    z12 <- abs(y_sub[p + 1L] - y_sub[p + 2L]) / sqrt(s2[p + 1L] + s2[p + 2L])
    z13 <- abs(y_sub[p + 1L] - y_sub[p + 3L]) / sqrt(s2[p + 1L] + s2[p + 3L])
    z23 <- abs(y_sub[p + 2L] - y_sub[p + 3L]) / sqrt(s2[p + 2L] + s2[p + 3L])
    res_z[run_g[i4]] <- pmax(z01, z02, z03, z12, z13, z23)
  }
  i5 <- which(run_len >= 5L)
  if (length(i5) > 0L) {
    for (idx in i5) {
      sl <- seq.int(run_start[[idx]], run_end[[idx]])
      res_z[run_g[[idx]]] <- .pool_max_pairwise_z(y_sub[sl], s_sub[sl])
    }
  }
  res_z
}

.pool_combine_indep_vec <- function(
  g_sub,
  y_sub,
  s_sub,
  is_log,
  conflict_z,
  n_cells
) {
  w <- 1 / (s_sub * s_sub)
  dt <- data.table::data.table(.g = g_sub, .w = w, .wy = w * y_sub)
  agg <- dt[, lapply(.SD, sum), by = ".g", .SDcols = c(".w", ".wy")]
  g_out <- agg[[".g"]]
  w_sum <- agg[[".w"]]
  mu <- agg[[".wy"]] / w_sum
  val <- if (is_log) exp(mu) else mu
  sd_pool <- 1 / sqrt(w_sum)
  mz <- .pool_vec_max_z(g_sub, y_sub, s_sub, n_cells)[g_out]
  list(
    g = g_out,
    value = val,
    sd_out = sd_pool,
    conflict = !is.na(mz) & mz > conflict_z,
    max_z = mz
  )
}

.pool_mixed_sd_lin <- function(g_sub, v_sub, s_sub, n_cells) {
  pos_m <- v_sub > 0
  dt_p <- data.table::data.table(.g = g_sub[pos_m], .av = abs(v_sub[pos_m]))
  agg_p <- dt_p[, lapply(.SD, max), by = ".g", .SDcols = ".av"]
  ps_map <- rep(NA_real_, n_cells)
  ps_map[agg_p[[".g"]]] <- agg_p[[".av"]]
  pmax(pmax(abs(v_sub), ps_map[g_sub]) * s_sub, 1e-6)
}

.pool_combine_mixed_vec <- function(g_sub, v_sub, s_sub, conflict_z, n_cells) {
  sd_lin <- .pool_mixed_sd_lin(g_sub, v_sub, s_sub, n_cells)
  lin <- .pool_combine_indep_vec(
    g_sub = g_sub,
    y_sub = v_sub,
    s_sub = sd_lin,
    is_log = FALSE,
    conflict_z = conflict_z,
    n_cells = n_cells
  )
  lin$sd_out <- lin$sd_out / pmax(abs(lin$value), 1e-6)
  lin
}

.pool_combine_corr_vec <- function(
  g_fin,
  v_fin,
  s_fin,
  src_fin,
  corr_cells,
  all_pos,
  mixed,
  is_log,
  conflict_z,
  corr_spec,
  n_cells
) {
  mask <- corr_cells[g_fin]
  gc <- g_fin[mask]
  vc <- v_fin[mask]
  sc <- s_fin[mask]
  src_c <- src_fin[mask]

  is_mix_row <- is_log & mixed[gc]
  if (any(is_mix_row)) {
    sc[is_mix_row] <- .pool_mixed_sd_lin(
      gc[is_mix_row],
      vc[is_mix_row],
      sc[is_mix_row],
      n_cells
    )
  }

  # Match order(src, v, s) from .cj4_combine_* in any locale via base sort rank.
  u_src <- sort(unique(src_c[!is.na(src_c)]))
  src_rk <- data.table::chmatch(src_c, u_src)
  dt_c <- data.table::data.table(
    .g = gc,
    .srk = src_rk,
    .v = vc,
    .s = sc,
    .src = src_c
  )
  data.table::setorderv(dt_c, c(".g", ".srk", ".v", ".s"), na.last = TRUE)

  gc <- dt_c[[".g"]]
  vc <- dt_c[[".v"]]
  sc <- dt_c[[".s"]]
  src_c <- dt_c[[".src"]]
  srk_c <- dt_c[[".srk"]]
  yc <- if (is_log) {
    data.table::fifelse(all_pos[gc], log(vc), vc)
  } else {
    vc
  }

  m <- length(gc)
  r_start <- c(1L, which(gc[-1L] != gc[-m]) + 1L)
  r_end <- c(r_start[-1L] - 1L, m)
  r_len <- r_end - r_start + 1L
  cell_g <- gc[r_start]
  n_c <- length(cell_g)

  val_out <- rep(NA_real_, n_c)
  sd_out <- rep(NA_real_, n_c)
  mz_out <- rep(NA_real_, n_c)
  conf_out <- logical(n_c)

  for (k in unique(r_len)) {
    c_idx <- which(r_len == k)
    m_k <- length(c_idx)
    row_sel <- rep(r_start[c_idx], each = k) +
      rep(seq.int(0L, k - 1L), times = m_k)
    y_mat <- matrix(yc[row_sel], nrow = k, ncol = m_k)
    s_mat <- matrix(sc[row_sel], nrow = k, ncol = m_k)
    srk_mat <- matrix(srk_c[row_sel], nrow = k, ncol = m_k)
    src_mat <- matrix(src_c[row_sel], nrow = k, ncol = m_k)

    pat_cols <- lapply(seq_len(k), function(r) srk_mat[r, ])
    pat_key <- do.call(paste, c(pat_cols, list(sep = "\x1f")))
    pat_groups <- split(seq_len(m_k), pat_key)

    for (p_idx in pat_groups) {
      src_pat <- src_mat[, p_idx[[1L]]]
      corr_mat <- .cj4_build_cell_corr(src_pat, corr_spec)
      ym <- y_mat[, p_idx, drop = FALSE]
      sm <- s_mat[, p_idx, drop = FALSE]

      if (is.null(corr_mat)) {
        sol <- .pool_solve_indep_mat(ym, sm)
      } else {
        sol <- .pool_solve_corr_mat(ym, sm, corr_mat, src_pat)
      }

      out_pos <- c_idx[p_idx]
      g_p <- cell_g[out_pos]
      mu_p <- sol$mu
      sd_p <- sol$sd_pool
      if (is_log) {
        pos_p <- all_pos[g_p]
        val_p <- data.table::fifelse(pos_p, exp(mu_p), mu_p)
        sd_p <- data.table::fifelse(
          pos_p,
          sd_p,
          sd_p / pmax(abs(mu_p), 1e-6)
        )
      } else {
        val_p <- mu_p
      }
      val_out[out_pos] <- val_p
      sd_out[out_pos] <- sd_p
      mz_out[out_pos] <- sol$max_z
      conf_out[out_pos] <- !is.na(sol$max_z) & sol$max_z > conflict_z
    }
  }

  list(
    g = cell_g,
    value = val_out,
    sd_out = sd_out,
    conflict = conf_out,
    max_z = mz_out
  )
}

.pool_solve_indep_mat <- function(ym, sm) {
  k <- nrow(ym)
  m_p <- ncol(ym)
  w <- 1 / (sm * sm)
  w_sum <- colSums(w)
  mu <- colSums(w * ym) / w_sum
  sd_pool <- 1 / sqrt(w_sum)
  mz <- rep(-Inf, m_p)
  s2 <- sm * sm
  for (a in seq_len(k - 1L)) {
    for (b in seq.int(a + 1L, k)) {
      z_ab <- abs(ym[a, ] - ym[b, ]) / sqrt(s2[a, ] + s2[b, ])
      mz <- pmax(mz, z_ab)
    }
  }
  list(mu = mu, sd_pool = sd_pool, max_z = mz)
}

.pool_solve_corr_mat <- function(ym, sm, corr_mat, src_pat) {
  chol_u <- .cj4_check_spd(corr_mat, sources = src_pat, context = "cell Sigma")
  k <- nrow(ym)
  m_p <- ncol(ym)
  sd_ref <- if (k == 2L) {
    0.5 * (sm[1L, ] + sm[2L, ])
  } else if (k == 3L) {
    sm[1L, ] +
      sm[2L, ] +
      sm[3L, ] -
      pmin(sm[1L, ], sm[2L, ], sm[3L, ]) -
      pmax(sm[1L, ], sm[2L, ], sm[3L, ])
  } else {
    apply(sm, 2L, stats::median)
  }

  d_mat <- rep(sd_ref, each = k) / sm
  v_mat <- backsolve(chol_u, d_mat, transpose = TRUE)
  z_mat <- backsolve(chol_u, v_mat)
  denom <- colSums(v_mat * v_mat)
  if (any(!is.finite(denom) | denom <= 0)) {
    cli::cli_abort(
      "Correlated GLS covariance solve produced a non-positive precision sum.",
      class = c(
        "whep_source_correlation_npd_error",
        "whep_source_correlation_error"
      )
    )
  }
  w_mat <- (d_mat * z_mat) / rep(denom, each = k)
  mu <- colSums(w_mat * ym)
  sd_pool <- sd_ref / sqrt(denom)

  mz <- rep(-Inf, m_p)
  s2 <- sm * sm
  for (a in seq_len(k - 1L)) {
    for (b in seq.int(a + 1L, k)) {
      rho_ab <- corr_mat[a, b]
      vd <- s2[a, ] + s2[b, ] - 2 * rho_ab * sm[a, ] * sm[b, ]
      z_ab <- abs(ym[a, ] - ym[b, ]) / sqrt(pmax(vd, .Machine$double.eps))
      mz <- pmax(mz, z_ab)
    }
  }
  list(mu = mu, sd_pool = sd_pool, max_z = mz)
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
