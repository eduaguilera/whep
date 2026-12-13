#' Impute missing values in a WHEP panel dataset
#'
#' @description
#' Unified multi-method imputation model for WHEP country/polity-item-year
#' panels. Supports a 1D log-space local-level state-space model (exact
#' scalar-unrolled Rauch-Tung-Striebel Kalman filter and smoother) with
#' per-cell observation variance and optional Empirical-Bayes shrunk peer or
#' proxy growth drift, alongside deterministic baselines (`"interp_log"`,
#' `"interp_linear"`, `"carry_last"`).
#'
#' @param data A data frame or tibble containing one observation per
#'   `(.by, time_col)` key.
#' @param value_col Unquoted column name of the numeric quantity to impute.
#' @param time_col Unquoted column name of the integer year column.
#'   Default: `year`.
#' @param .by Optional character vector of grouping columns identifying
#'   individual time series (for example `c("polity_code", "item_code")`).
#'   Default: `NULL`.
#' @param method Character scalar naming the imputation method. One of
#'   `"ssm_peer"` (default), `"ssm_local"`, `"ssm_proxy"`, `"interp_log"`,
#'   `"interp_linear"`, or `"carry_last"`. Methods are explicit alternatives,
#'   never silent fallbacks.
#' @param options Named list of model options. Recognised entries:
#'   - `flag_col`: Character column name of provenance flags mapped to
#'     log-scale observation SDs via `reliability`. Default: `NULL`.
#'   - `obs_sd_col`: Character column name of explicit log-scale observation
#'     SDs (overrides `flag_col` where finite). Default: `NULL`.
#'   - `reliability`: Optional tibble with columns `flag` and `obs_sd_log`.
#'     Defaults to standard FAOSTAT provenance reliability SDs.
#'   - `peer_by`: Character vector of columns defining peer groups for
#'     `"ssm_peer"`. Required when `method == "ssm_peer"`. Default: `NULL`.
#'   - `peer_min_donors`: Integer minimum leave-one-out peers required in a
#'     year to use peer median growth. Default: `3L`.
#'   - `peer_shrink`: Positive numeric shrinkage denominator `n / (n + k)`
#'     applied to peer median growth. Default: `5`.
#'   - `peer_eb_weight`: Logical; if `TRUE` (default), estimate an
#'     Empirical-Bayes ridge loading of each series on peer growth shrunk
#'     toward `0.5` and clamped to `[0, 1.2]`; if `FALSE`, use `1.0`.
#'   - `proxy_col`: Character column name of a positive proxy series for
#'     `"ssm_proxy"`. Required when `method == "ssm_proxy"`. Default: `NULL`.
#'   - `proxy_beta`: Elasticity applied to log-proxy growth under `"ssm_proxy"`.
#'     Either a finite numeric scalar in `[0, 2]` (default `1.0`) or `"eb"` to
#'     estimate an Empirical-Bayes shrunk elasticity per segment (shrunk toward
#'     `0.5`, clamped to `[0, 1.2]`). When `peer_by` is also supplied under
#'     `"ssm_proxy"`, steps with missing or non-positive proxy values fall back
#'     to EB-shrunk regional peer drift.
#'   - `proxy_beta_col`: Optional numeric column name giving per-series proxy
#'     elasticity under `"ssm_proxy"` (overrides `proxy_beta` where finite).
#'     Default: `NULL`.
#'   - `breaks`: Optional tibble of structural break years keyed on `time_col`
#'     and `.by` (or a subset of `.by`). Series are segmented at breaks so no
#'     fill crosses a break. Default: `NULL`.
#'   - `segment_col`: Optional column name (such as `"segment_id"` from
#'     [classify_panel_cells()]) supplying pre-assigned break segments per
#'     series. Default: `NULL`.
#'   - `weak_obs_col`: Optional logical column name (such as `"weak_obs"` from
#'     [classify_panel_cells()]). Where `TRUE`, observation SD is floored at
#'     `0.25` and the observation is excluded from peer growth donor pools.
#'     Default: `NULL`.
#'   - `status_col`: Optional character column name supplying cell statuses
#'     (`"not_applicable"`, `"structural_zero"`, `"published_zero"`). Finite
#'     zeros are preserved as `0` and excluded from log-space fitting.
#'     Default: `NULL`.
#'   - `max_distance`: Maximum distance in years from the nearest observation
#'     for backward/forward extrapolations. Default: `Inf`.
#'   - `max_interior_gap`: Maximum interior gap length in years.
#'     Default: `Inf`.
#'   - `beyond_cap`: One of `"flag"` (default; keep estimate with
#'     `status = "beyond_cap"`) or `"leave_open"` (set `value_col` to `NA`
#'     while retaining `value_estimate`).
#'   - `denoise_observed`: Logical; if `FALSE` (default), observed positive
#'     cells retain their raw value; if `TRUE`, observed positive cells take
#'     the Kalman smoothed posterior mean.
#'   - `level`: Nominal interval coverage in `(0, 1)`. Default: `0.90`.
#'   - `sd_scale`: Positive scalar or calibration tibble (`gap_position`,
#'     `scale_factor`, and optionally `rel_sd` for deterministic methods).
#'     Default: `1.0`.
#'   - `drift_sd_factor`: Non-negative multiplier adding
#'     `(drift_sd_factor * abs(drift_t))^2` to transition variance per step.
#'     Default: `0.35`.
#'
#' @return An ungrouped tibble sorted by `c(.by, time_col)` preserving all
#'   input rows and columns, with `value_col` updated and diagnostic columns
#'   added: `value_raw`, `value_estimate`, `status`, `method`, `sd_log`,
#'   `lower`, `upper`, `distance`, and `gap_position`.
#'
#' @export
#'
#' @examples
#' panel <- tibble::tibble(
#'   polity_code = rep(c("A", "B", "C", "D"), each = 6L),
#'   region = rep("R1", 24L),
#'   year = rep(2015:2020, times = 4L),
#'   value = c(
#'     NA, NA, 121, 133, 146, 161,
#'     100, 110, 121, 133, 146, 161,
#'     200, 220, 242, 266, 293, 322,
#'     50, 55, 61, 67, 73, 81
#'   )
#' )
#' impute_whep_panel(
#'   panel,
#'   value,
#'   .by = "polity_code",
#'   method = "ssm_peer",
#'   options = list(peer_by = "region")
#' )
impute_whep_panel <- function(
  data,
  value_col,
  time_col = year,
  .by = NULL,
  method = c(
    "ssm_peer",
    "ssm_local",
    "ssm_proxy",
    "interp_log",
    "interp_linear",
    "carry_last"
  ),
  options = list()
) {
  method <- rlang::arg_match(method)
  val_quo <- rlang::enquo(value_col)
  if (rlang::quo_is_missing(val_quo)) {
    cli::cli_abort("{.arg value_col} must be supplied.")
  }
  val_nm <- rlang::as_name(val_quo)
  time_nm <- rlang::as_name(rlang::enquo(time_col))

  .pm_validate_panel_keys(data, val_nm, time_nm, .by, arg_name = "data")
  opt <- .pm_parse_impute_options(options, data, method, .by, time_nm)

  if (nrow(data) == 0L) {
    return(.pm_empty_impute_output(data, val_nm))
  }

  work <- .pm_prepare_work_table(data, val_nm, time_nm, .by, method, opt)
  peer_index <- NULL
  if (
    identical(method, "ssm_peer") ||
      (identical(method, "ssm_proxy") && !is.null(opt$peer_by))
  ) {
    peer_index <- .pm_build_peer_index(work)
  }

  seg_list <- split(work, by = "..seg_key", sorted = FALSE)
  res_list <- vector("list", length(seg_list))

  for (i in seq_along(seg_list)) {
    res_list[[i]] <- .pm_impute_segment(
      seg_df = seg_list[[i]],
      method = method,
      opt = opt,
      peer_index = peer_index
    )
  }

  res_dt <- data.table::rbindlist(res_list)
  .pm_finalize_impute_output(work, res_dt, data, val_nm)
}

#' Splice historical and modern panel data sources across an overlap window
#'
#' @description
#' Combines an older source (`old_data`) and a newer source (`new_data`) over
#' `c(.by, time_col)` by measuring overlap agreement per `.by` group. When the
#' overlap has at least `min_overlap` observations and its ratio coefficient of
#' variation does not exceed `max_ratio_cv`, pre-overlap rows from `old_data`
#' are linked via `"ratio"`, `"interp"`, or `"difference"` (`"linked"`).
#' Otherwise the seam is left unadjusted (`"seam_unlinked"`). Structural splice
#' uncertainty (`abs(val_ratio - val_interp)`) is reported on pre-overlap rows.
#'
#' @param old_data A data frame or tibble containing the historical source.
#' @param new_data A data frame or tibble containing the newer source.
#' @param value_col Unquoted column name of the numeric value column present in
#'   both `old_data` and `new_data`.
#' @param time_col Unquoted column name of the integer year column.
#'   Default: `year`.
#' @param .by Optional character vector of grouping columns present in both
#'   inputs. Default: `NULL`.
#' @param method Character scalar specifying the splicing rule. One of
#'   `"ratio"` (default), `"interp"`, or `"difference"`.
#' @param options Named list of splicing options:
#'   - `min_overlap`: Integer minimum number of overlapping observations needed
#'     to link a seam. Default: `3L`.
#'   - `max_ratio_cv`: Positive numeric maximum allowed coefficient of
#'     variation of `new / old` ratios across the overlap window.
#'     Default: `0.25`.
#'
#' @return An ungrouped tibble sorted by `c(.by, time_col)` containing the
#'   grouping keys, `time_col`, spliced `value_col`, `value_old`, `value_new`,
#'   `source`, `splice_status`, `splice_method`, `n_overlap`, `overlap_ratio`,
#'   `overlap_ratio_cv`, `overlap_diff`, and `splice_spread`.
#'
#' @export
#'
#' @examples
#' old_df <- tibble::tibble(
#'   polity_code = "A",
#'   year = 1958:1963,
#'   value = c(80, 85, 90, 100, 110, 120)
#' )
#' new_df <- tibble::tibble(
#'   polity_code = "A",
#'   year = 1961:1965,
#'   value = c(120, 132, 144, 156, 168)
#' )
#' splice_panel_sources(
#'   old_df,
#'   new_df,
#'   value,
#'   .by = "polity_code",
#'   method = "ratio"
#' )
splice_panel_sources <- function(
  old_data,
  new_data,
  value_col,
  time_col = year,
  .by = NULL,
  method = c("ratio", "interp", "difference"),
  options = list()
) {
  method <- rlang::arg_match(method)
  val_quo <- rlang::enquo(value_col)
  if (rlang::quo_is_missing(val_quo)) {
    cli::cli_abort("{.arg value_col} must be supplied.")
  }
  val_nm <- rlang::as_name(val_quo)
  time_nm <- rlang::as_name(rlang::enquo(time_col))

  .pm_validate_panel_keys(old_data, val_nm, time_nm, .by, "old_data")
  .pm_validate_panel_keys(new_data, val_nm, time_nm, .by, "new_data")
  opt <- .pm_parse_splice_options(options)

  if (nrow(old_data) == 0L && nrow(new_data) == 0L) {
    return(.pm_empty_splice_output(old_data, val_nm, time_nm, .by))
  }

  keys <- c(.by, time_nm)
  old_dt <- data.table::as.data.table(as.list(old_data)[c(keys, val_nm)])
  new_dt <- data.table::as.data.table(as.list(new_data)[c(keys, val_nm)])
  data.table::setnames(old_dt, val_nm, "..val_old")
  data.table::setnames(new_dt, val_nm, "..val_new")
  data.table::set(
    old_dt,
    j = "..val_old",
    value = as.numeric(old_dt[["..val_old"]])
  )
  data.table::set(
    new_dt,
    j = "..val_new",
    value = as.numeric(new_dt[["..val_new"]])
  )
  data.table::set(old_dt, j = time_nm, value = as.integer(old_dt[[time_nm]]))
  data.table::set(new_dt, j = time_nm, value = as.integer(new_dt[[time_nm]]))

  merged <- merge(old_dt, new_dt, by = keys, all = TRUE, sort = TRUE)
  data.table::setorderv(merged, keys)

  if (is.null(.by) || length(.by) == 0L) {
    out_dt <- .pm_splice_one_group(merged, val_nm, time_nm, method, opt)
    return(tibble::as_tibble(out_dt))
  }

  grp_key <- .pm_make_composite_key(merged, .by)
  grp_ids <- unique(grp_key)
  grp_split <- split(seq_len(nrow(merged)), grp_key)
  res_list <- vector("list", length(grp_ids))

  for (i in seq_along(grp_ids)) {
    idx <- grp_split[[grp_ids[[i]]]]
    res_list[[i]] <- .pm_splice_one_group(
      merged[idx, ],
      val_nm = val_nm,
      time_nm = time_nm,
      method = method,
      opt = opt
    )
  }

  out_dt <- data.table::rbindlist(res_list)
  data.table::setorderv(out_dt, keys)
  tibble::as_tibble(out_dt)
}

.pm_validate_panel_keys <- function(data, val_nm, time_nm, .by, arg_name) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg {arg_name}} must be a data frame or tibble.")
  }
  if (!is.null(.by) && (!is.character(.by) || anyNA(.by))) {
    cli::cli_abort("{.arg .by} must be {.code NULL} or a character vector.")
  }
  req_cols <- unique(c(val_nm, time_nm, .by))
  missing_cols <- setdiff(req_cols, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Column{?s} {.val {missing_cols}} not found in {.arg {arg_name}}."
    )
  }

  val_vec <- data[[val_nm]]
  if (nrow(data) > 0L && !is.numeric(val_vec) && !all(is.na(val_vec))) {
    cli::cli_abort(
      "Column {.val {val_nm}} in {.arg {arg_name}} must be numeric."
    )
  }
  if (nrow(data) > 0L && any(is.infinite(val_vec) | is.nan(val_vec))) {
    cli::cli_abort(
      "Column {.val {val_nm}} in {.arg {arg_name}} must not contain Inf or NaN."
    )
  }

  time_vec <- data[[time_nm]]
  if (nrow(data) > 0L) {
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
    key_cols <- c(.by, time_nm)
    key_str <- .pm_make_composite_key(data, key_cols)
    if (anyDuplicated(key_str) > 0L) {
      cli::cli_abort(
        "Duplicate {.val {key_cols}} keys found in {.arg {arg_name}}."
      )
    }
  }
  invisible(TRUE)
}

.pm_parse_impute_options <- function(options, data, method, .by, time_nm) {
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  defaults <- list(
    flag_col = NULL,
    obs_sd_col = NULL,
    reliability = NULL,
    peer_by = NULL,
    peer_min_donors = 3L,
    peer_shrink = 5,
    peer_eb_weight = TRUE,
    proxy_col = NULL,
    proxy_beta = 1.0,
    proxy_beta_col = NULL,
    breaks = NULL,
    segment_col = NULL,
    weak_obs_col = NULL,
    status_col = NULL,
    max_distance = Inf,
    max_interior_gap = Inf,
    beyond_cap = "flag",
    denoise_observed = FALSE,
    level = 0.90,
    sd_scale = 1.0,
    drift_sd_factor = 0.35
  )

  if (length(options) > 0L) {
    opt_nms <- names(options)
    if (is.null(opt_nms) || any(opt_nms == "")) {
      cli::cli_abort("All elements of {.arg options} must be named.")
    }
    unknown <- setdiff(opt_nms, names(defaults))
    if (length(unknown) > 0L) {
      cli::cli_abort("Unknown option{?s} in {.arg options}: {.val {unknown}}.")
    }
    for (nm in opt_nms) {
      defaults[[nm]] <- options[[nm]]
    }
  }

  beyond_cap <- defaults$beyond_cap
  defaults$beyond_cap <- rlang::arg_match(
    beyond_cap,
    c("flag", "leave_open")
  )
  .pm_validate_impute_opt_vals(defaults, data, method, .by, time_nm)
  defaults
}

.pm_validate_impute_opt_vals <- function(opt, data, method, .by, time_nm) {
  .pm_check_opt_col(opt$flag_col, data, "flag_col")
  .pm_check_opt_col(opt$obs_sd_col, data, "obs_sd_col", numeric_only = TRUE)
  .pm_check_opt_col(opt$status_col, data, "status_col")
  .pm_check_opt_col(opt$proxy_col, data, "proxy_col", numeric_only = TRUE)
  .pm_check_opt_col(
    opt$proxy_beta_col,
    data,
    "proxy_beta_col",
    numeric_only = TRUE
  )
  .pm_check_opt_col(opt$segment_col, data, "segment_col")
  .pm_check_opt_col(opt$weak_obs_col, data, "weak_obs_col")

  if (
    identical(method, "ssm_peer") ||
      (identical(method, "ssm_proxy") && !is.null(opt$peer_by))
  ) {
    if (is.null(opt$peer_by) || length(opt$peer_by) == 0L) {
      cli::cli_abort(
        "{.code options$peer_by} is required for {.val ssm_peer}."
      )
    }
    if (!is.character(opt$peer_by) || anyNA(opt$peer_by)) {
      cli::cli_abort("{.code options$peer_by} must be a character vector.")
    }
    miss_peer <- setdiff(opt$peer_by, names(data))
    if (length(miss_peer) > 0L) {
      cli::cli_abort(
        "Column{?s} {.val {miss_peer}} from {.code peer_by} not in {.arg data}."
      )
    }
  }

  if (identical(method, "ssm_proxy") && is.null(opt$proxy_col)) {
    cli::cli_abort(
      "{.code options$proxy_col} is required for {.val ssm_proxy}."
    )
  }

  .pm_validate_proxy_beta(opt$proxy_beta)

  if (!is.null(opt$reliability)) {
    if (
      !is.data.frame(opt$reliability) ||
        !all(c("flag", "obs_sd_log") %in% names(opt$reliability))
    ) {
      cli::cli_abort(c(
        "{.code options$reliability} must be a data frame with columns",
        "*" = "{.val flag} and {.val obs_sd_log}."
      ))
    }
  }

  if (!is.null(opt$breaks)) {
    if (!is.data.frame(opt$breaks) || !rlang::has_name(opt$breaks, time_nm)) {
      cli::cli_abort(
        "{.code options$breaks} must contain {.val {time_nm}}."
      )
    }
    if (
      !is.null(.by) &&
        length(intersect(.by, names(opt$breaks))) == 0L &&
        ncol(opt$breaks) > 1L
    ) {
      cli::cli_abort(
        "{.code options$breaks} must share grouping column(s) with {.arg .by}."
      )
    }
  }

  .pm_check_scalar_num(opt$level, "level", low = 0, high = 1, open = TRUE)
  .pm_check_scalar_num(opt$peer_min_donors, "peer_min_donors", low = 1)
  .pm_check_scalar_num(opt$peer_shrink, "peer_shrink", low = 0)
  .pm_check_scalar_num(opt$drift_sd_factor, "drift_sd_factor", low = 0)
  .pm_check_scalar_num(
    opt$max_distance,
    "max_distance",
    low = 0,
    allow_inf = TRUE
  )
  .pm_check_scalar_num(
    opt$max_interior_gap,
    "max_interior_gap",
    low = 0,
    allow_inf = TRUE
  )

  if (!rlang::is_bool(opt$peer_eb_weight)) {
    cli::cli_abort("{.code options$peer_eb_weight} must be TRUE or FALSE.")
  }
  if (!rlang::is_bool(opt$denoise_observed)) {
    cli::cli_abort("{.code options$denoise_observed} must be TRUE or FALSE.")
  }
  .pm_validate_sd_scale(opt$sd_scale)
  invisible(TRUE)
}

.pm_check_opt_col <- function(col_nm, data, opt_nm, numeric_only = FALSE) {
  if (is.null(col_nm)) {
    return(invisible(TRUE))
  }
  if (!is.character(col_nm) || length(col_nm) != 1L || is.na(col_nm)) {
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

.pm_check_scalar_num <- function(
  val,
  opt_nm,
  low = -Inf,
  high = Inf,
  open = FALSE,
  allow_inf = FALSE
) {
  if (!is.numeric(val) || length(val) != 1L || is.na(val)) {
    cli::cli_abort("{.code options${opt_nm}} must be a single numeric value.")
  }
  if (!allow_inf && !is.finite(val)) {
    cli::cli_abort("{.code options${opt_nm}} must be finite.")
  }
  bad <- if (open) val <= low || val >= high else val < low || val > high
  if (bad) {
    cli::cli_abort("{.code options${opt_nm}} is out of valid range.")
  }
  invisible(TRUE)
}

.pm_validate_sd_scale <- function(sd_scale) {
  if (is.numeric(sd_scale)) {
    if (length(sd_scale) != 1L || !is.finite(sd_scale) || sd_scale <= 0) {
      cli::cli_abort(
        "{.code options$sd_scale} scalar must be finite and strictly positive."
      )
    }
    return(invisible(TRUE))
  }
  if (is.data.frame(sd_scale)) {
    has_ssm <- all(c("gap_position", "scale_factor") %in% names(sd_scale))
    has_det <- all(c("gap_position", "rel_sd") %in% names(sd_scale))
    if (!has_ssm && !has_det) {
      cli::cli_abort(c(
        "{.code options$sd_scale} table is missing required columns.",
        "i" = "Expected {.val gap_position} and {.val scale_factor}."
      ))
    }
    return(invisible(TRUE))
  }
  cli::cli_abort(
    "{.code options$sd_scale} must be a positive scalar or calibration tibble."
  )
}

.pm_validate_proxy_beta <- function(proxy_beta) {
  if (is.character(proxy_beta)) {
    if (length(proxy_beta) != 1L || !identical(proxy_beta, "eb")) {
      cli::cli_abort(
        "{.code options$proxy_beta} must be a scalar in [0, 2] or {.val eb}."
      )
    }
    return(invisible(TRUE))
  }
  if (
    !is.numeric(proxy_beta) ||
      length(proxy_beta) != 1L ||
      !is.finite(proxy_beta) ||
      proxy_beta < 0 ||
      proxy_beta > 2
  ) {
    cli::cli_abort(
      "{.code options$proxy_beta} must be a scalar in [0, 2] or {.val eb}."
    )
  }
  invisible(TRUE)
}

.pm_parse_splice_options <- function(options) {
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  defaults <- list(min_overlap = 3L, max_ratio_cv = 0.25)
  if (length(options) > 0L) {
    opt_nms <- names(options)
    if (is.null(opt_nms) || any(opt_nms == "")) {
      cli::cli_abort("All elements of {.arg options} must be named.")
    }
    unknown <- setdiff(opt_nms, names(defaults))
    if (length(unknown) > 0L) {
      cli::cli_abort("Unknown option{?s} in {.arg options}: {.val {unknown}}.")
    }
    for (nm in opt_nms) {
      defaults[[nm]] <- options[[nm]]
    }
  }
  .pm_check_scalar_num(defaults$min_overlap, "min_overlap", low = 1)
  .pm_check_scalar_num(
    defaults$max_ratio_cv,
    "max_ratio_cv",
    low = 0,
    open = TRUE
  )
  defaults$min_overlap <- as.integer(defaults$min_overlap)
  defaults
}

.pm_make_composite_key <- function(df, cols) {
  if (is.null(cols) || length(cols) == 0L) {
    return(rep("__all__", nrow(df)))
  }
  if (length(cols) == 1L) {
    return(as.character(df[[cols]]))
  }
  parts <- lapply(cols, .pm_col_as_char, df = df)
  do.call(paste, c(parts, list(sep = "\x1f")))
}

.pm_col_as_char <- function(col_nm, df) {
  as.character(df[[col_nm]])
}

.pm_resolve_obs_sd <- function(df, opt) {
  n <- nrow(df)
  out <- rep(0.03, n)

  if (!is.null(opt$flag_col)) {
    rel <- if (is.null(opt$reliability)) {
      default_flag_reliability()
    } else {
      opt$reliability
    }
    flags <- as.character(df[[opt$flag_col]])
    idx <- match(flags, as.character(rel$flag))
    mapped <- as.numeric(rel$obs_sd_log[idx])
    mapped[is.na(mapped)] <- 0.20
    out <- mapped
  }

  if (!is.null(opt$obs_sd_col)) {
    explicit <- as.numeric(df[[opt$obs_sd_col]])
    has_exp <- is.finite(explicit) & explicit > 0
    out[has_exp] <- explicit[has_exp]
  }

  if (!is.null(opt$weak_obs_col)) {
    is_weak <- !is.na(df[[opt$weak_obs_col]]) &
      as.logical(df[[opt$weak_obs_col]])
    out[is_weak] <- pmax(out[is_weak], 0.25)
  }

  pmax(out, 1e-4)
}

.pm_classify_input_cells <- function(val_raw, status_in, method) {
  n <- length(val_raw)
  kind <- rep("missing", n)

  is_na_cell <- !is.na(status_in) & status_in == "not_applicable"
  is_sz <- !is.na(status_in) & status_in == "structural_zero"
  is_pz <- !is.na(status_in) & status_in == "published_zero"

  is_val_zero <- !is_na_cell & !is_sz & is.finite(val_raw) & val_raw == 0
  is_val_neg <- !is_na_cell &
    !is_sz &
    !is_pz &
    is.finite(val_raw) &
    val_raw < 0
  is_val_pos <- !is_na_cell &
    !is_sz &
    !is_pz &
    is.finite(val_raw) &
    val_raw > 0

  log_methods <- c("ssm_peer", "ssm_local", "ssm_proxy", "interp_log")
  if (any(is_val_neg) && method %in% log_methods) {
    cli::cli_abort(c(
      "Negative values found in {.arg value_col}.",
      "i" = "Method {.val {method}} requires non-negative values."
    ))
  }

  kind[is_val_pos] <- "anchor"
  kind[is_val_neg] <- "anchor"
  kind[is_pz | is_val_zero] <- "published_zero"
  kind[is_sz] <- "structural_zero"
  kind[is_na_cell] <- "not_applicable"
  kind
}

.pm_assign_segments <- function(work, time_nm, .by, breaks) {
  n <- nrow(work)
  if (is.null(breaks) || nrow(breaks) == 0L) {
    return(rep(1L, n))
  }

  break_by <- intersect(.by, names(breaks))
  brk_yrs <- as.integer(breaks[[time_nm]])
  valid_brk <- is.finite(brk_yrs)
  if (!any(valid_brk)) {
    return(rep(1L, n))
  }

  if (length(break_by) == 0L) {
    cuts <- sort(unique(brk_yrs[valid_brk]))
    return(as.integer(findInterval(work$..year, cuts) + 1L))
  }

  brk_sub <- tibble::as_tibble(breaks)[valid_brk, , drop = FALSE]
  brk_keys <- .pm_make_composite_key(brk_sub, break_by)
  brk_map <- split(as.integer(brk_sub[[time_nm]]), brk_keys)
  row_keys <- .pm_make_composite_key(work, break_by)

  seg_id <- rep(1L, n)
  matched_keys <- intersect(unique(row_keys), names(brk_map))
  for (k in matched_keys) {
    cuts <- sort(unique(brk_map[[k]]))
    rows <- which(row_keys == k)
    seg_id[rows] <- as.integer(findInterval(work$..year[rows], cuts) + 1L)
  }
  seg_id
}

.pm_prepare_work_table <- function(data, val_nm, time_nm, .by, method, opt) {
  sort_cols <- c(.by, time_nm)
  ord_list <- lapply(sort_cols, .pm_sort_col, df = data)
  ord <- do.call(order, ord_list)

  sorted <- tibble::as_tibble(data)[ord, , drop = FALSE]
  val_raw <- as.numeric(sorted[[val_nm]])
  status_in <- if (is.null(opt$status_col)) {
    rep(NA_character_, nrow(sorted))
  } else {
    as.character(sorted[[opt$status_col]])
  }

  kind <- .pm_classify_input_cells(val_raw, status_in, method)
  series_id <- .pm_make_composite_key(sorted, .by)
  peer_id <- if (
    identical(method, "ssm_peer") ||
      (identical(method, "ssm_proxy") && !is.null(opt$peer_by))
  ) {
    .pm_make_composite_key(sorted, opt$peer_by)
  } else {
    rep("__none__", nrow(sorted))
  }
  proxy_val <- if (identical(method, "ssm_proxy")) {
    as.numeric(sorted[[opt$proxy_col]])
  } else {
    rep(NA_real_, nrow(sorted))
  }
  proxy_beta_row <- if (
    identical(method, "ssm_proxy") && !is.null(opt$proxy_beta_col)
  ) {
    as.numeric(sorted[[opt$proxy_beta_col]])
  } else {
    rep(NA_real_, nrow(sorted))
  }
  weak_obs_row <- if (!is.null(opt$weak_obs_col)) {
    !is.na(sorted[[opt$weak_obs_col]]) & as.logical(sorted[[opt$weak_obs_col]])
  } else {
    rep(FALSE, nrow(sorted))
  }

  work <- data.table::data.table(
    ..row_ord = ord,
    ..series_id = series_id,
    ..peer_id = peer_id,
    ..year = as.integer(sorted[[time_nm]]),
    ..val_raw = val_raw,
    ..kind = kind,
    ..obs_sd = .pm_resolve_obs_sd(sorted, opt),
    ..proxy = proxy_val,
    ..proxy_beta = proxy_beta_row,
    ..weak_obs = weak_obs_row
  )

  if (!is.null(.by)) {
    for (col in .by) {
      data.table::set(work, j = col, value = sorted[[col]])
    }
  }
  seg_id <- .pm_assign_segments(work, time_nm, .by, opt$breaks)
  if (!is.null(opt$segment_col)) {
    ext_seg <- as.character(sorted[[opt$segment_col]])
    ext_seg[is.na(ext_seg)] <- ""
    seg_key <- paste0(work[["..series_id"]], "\x1e", seg_id, "\x1e", ext_seg)
  } else {
    seg_key <- paste0(work[["..series_id"]], "\x1e", seg_id)
  }
  data.table::set(work, j = "..seg_id", value = seg_id)
  data.table::set(work, j = "..seg_key", value = seg_key)
  work
}

.pm_sort_col <- function(col_nm, df) {
  df[[col_nm]]
}

.pm_build_peer_index <- function(work) {
  keep_pos <- work[["..kind"]] == "anchor" &
    work[["..val_raw"]] > 0 &
    !work[["..weak_obs"]]
  pos <- work[keep_pos, ]
  if (nrow(pos) == 0L) {
    return(list())
  }
  data.table::setorderv(pos, c("..seg_key", "..year"))

  n <- nrow(pos)
  if (n < 2L) {
    return(list())
  }
  same_seg <- pos$..seg_key[-1L] == pos$..seg_key[-n]
  consec <- (pos$..year[-1L] - pos$..year[-n]) == 1L
  keep <- which(same_seg & consec)
  if (length(keep) == 0L) {
    return(list())
  }

  g_vals <- log(pos$..val_raw[keep + 1L]) - log(pos$..val_raw[keep])
  g_dt <- data.table::data.table(
    peer_id = pos$..peer_id[keep + 1L],
    year = pos$..year[keep + 1L],
    series_id = pos$..series_id[keep + 1L],
    g = g_vals
  )
  g_dt <- g_dt[is.finite(g_dt$g)]
  if (nrow(g_dt) == 0L) {
    return(list())
  }

  keys <- paste0(g_dt$peer_id, "\x1e", g_dt$year)
  split(data.table::data.table(series_id = g_dt$series_id, g = g_dt$g), keys)
}

.pm_compute_peer_drift <- function(
  grid_years,
  peer_id,
  series_id,
  peer_index,
  opt
) {
  tt <- length(grid_years)
  g_peer <- rep(0, tt)
  g_raw <- rep(0, tt)
  has_peer <- rep(FALSE, tt)
  if (tt < 2L || length(peer_index) == 0L) {
    return(list(g_peer = g_peer, g_raw = g_raw, has_peer = has_peer))
  }

  keys <- paste0(peer_id, "\x1e", grid_years)
  min_d <- as.integer(opt$peer_min_donors)
  shrink <- opt$peer_shrink

  for (t in 2:tt) {
    entry <- peer_index[[keys[[t]]]]
    if (is.null(entry)) {
      next
    }
    donors <- entry$g[entry$series_id != series_id]
    n_d <- length(donors)
    if (n_d >= min_d) {
      raw_med <- stats::median(donors)
      shrunk <- raw_med * (n_d / (n_d + shrink))
      g_raw[[t]] <- max(-0.35, min(0.35, raw_med))
      g_peer[[t]] <- max(-0.35, min(0.35, shrunk))
      has_peer[[t]] <- TRUE
    }
  }
  list(g_peer = g_peer, g_raw = g_raw, has_peer = has_peer)
}

.pm_fit_peer_beta <- function(y_grid, g_peer, has_peer, use_eb) {
  if (!use_eb) {
    return(1.0)
  }
  tt <- length(y_grid)
  if (tt < 2L) {
    return(0.5)
  }
  valid <- which(
    is.finite(y_grid[-1L]) & is.finite(y_grid[-tt]) & has_peer[-1L]
  )
  if (length(valid) < 3L) {
    return(0.5)
  }

  gs <- y_grid[valid + 1L] - y_grid[valid]
  gp <- g_peer[valid + 1L]
  s_pp <- sum(gp^2)
  if (s_pp <= 1e-8) {
    return(0.5)
  }

  s_ps <- sum(gp * gs)
  b_ols <- max(0, min(1.2, s_ps / s_pp))
  resid <- gs - b_ols * gp
  denom <- max(1, length(valid) - 1)
  sig2 <- max(0.02^2, sum(resid^2) / denom)
  lam <- sig2 / 0.25
  beta <- (s_ps + lam * 0.5) / (s_pp + lam)
  max(0, min(1.2, beta))
}

.pm_compute_proxy_drift <- function(grid_years, seg_years, seg_proxy) {
  tt <- length(grid_years)
  drift <- rep(0, tt)
  has_proxy <- rep(FALSE, tt)
  if (tt < 2L) {
    return(list(drift = drift, has_proxy = has_proxy))
  }
  ok <- is.finite(seg_proxy) & seg_proxy > 0
  if (sum(ok) < 2L) {
    return(list(drift = drift, has_proxy = has_proxy))
  }
  if (length(seg_years) == tt && all(ok) && all(seg_years == grid_years)) {
    log_p <- log(seg_proxy)
  } else {
    log_p <- stats::approx(
      x = seg_years[ok],
      y = log(seg_proxy[ok]),
      xout = grid_years,
      rule = 1
    )$y
  }
  diffs <- diff(log_p)
  valid <- is.finite(diffs)
  diffs[!valid] <- 0
  list(drift = c(0, diffs), has_proxy = c(FALSE, valid))
}

.pm_fit_proxy_beta <- function(y_grid, raw_drift, has_proxy, beta_spec) {
  if (is.numeric(beta_spec)) {
    return(beta_spec)
  }
  obs_idx <- which(is.finite(y_grid))
  if (length(obs_idx) < 4L) {
    return(0.5)
  }
  cum_p <- cumsum(raw_drift)
  t0 <- obs_idx[[1L]]
  dx <- cum_p[obs_idx] - cum_p[[t0]]
  dy <- y_grid[obs_idx] - y_grid[[t0]]
  sxx <- sum(dx^2)
  if (!is.finite(sxx) || sxx <= 1e-4) {
    return(0.5)
  }
  sxy <- sum(dx * dy)
  b_ols <- max(0, min(1.5, sxy / sxx))
  resid <- dy - b_ols * dx
  n_eff <- max(2, length(obs_idx) / 5)
  sig2 <- max(0.05^2, mean(resid^2))
  lam <- (sig2 * (length(obs_idx) / n_eff)) / (0.35^2)
  beta <- (sxy + lam * 0.5) / (sxx + lam)
  max(0, min(1.2, beta))
}

.pm_estimate_q <- function(y_grid, r_grid, drift, active_drift = NULL) {
  obs_idx <- which(is.finite(y_grid))
  n_obs <- length(obs_idx)
  if (n_obs < 2L) {
    return(0.05^2)
  }

  cum_d <- cumsum(drift)
  i1 <- obs_idx[-n_obs]
  i2 <- obs_idx[-1L]
  if (!is.null(active_drift)) {
    cov_ok <- vapply(
      seq_along(i1),
      function(k) all(active_drift[(i1[[k]] + 1L):i2[[k]]]),
      logical(1L)
    )
    if (sum(cov_ok) < 2L) {
      return(0.05^2)
    }
    i1 <- i1[cov_ok]
    i2 <- i2[cov_ok]
  }
  h <- i2 - i1
  net <- (y_grid[i2] - y_grid[i1]) - (cum_d[i2] - cum_d[i1])
  e_std <- net / sqrt(h)

  sd_mad <- stats::mad(e_std, center = 0)
  abs_e <- abs(e_std)
  cut95 <- stats::quantile(abs_e, probs = 0.95, names = FALSE)
  e_trim <- e_std[abs_e <= cut95]
  if (length(e_trim) == 0L) {
    e_trim <- e_std
  }
  sd_rms <- sqrt(mean(e_trim^2))
  sd_blend <- 0.5 * sd_mad + 0.5 * sd_rms

  r_pair_med <- stats::median((r_grid[i1] + r_grid[i2]) / h)
  max(0.02^2, sd_blend^2 - r_pair_med)
}

.pm_rts_local_level <- function(
  y_grid,
  r_grid,
  drift,
  drift_sd_factor,
  active_drift = NULL
) {
  tt <- length(y_grid)
  q_base <- .pm_estimate_q(
    y_grid,
    r_grid,
    drift,
    active_drift = active_drift
  )
  q_vec <- q_base + (drift_sd_factor * abs(drift))^2

  obs_idx <- which(is.finite(y_grid))
  t1 <- obs_idx[[1L]]

  m_pred <- numeric(tt)
  p_pred <- numeric(tt)
  m_filt <- numeric(tt)
  p_filt <- numeric(tt)

  m_filt[[t1]] <- y_grid[[t1]]
  p_filt[[t1]] <- r_grid[[t1]]
  m_pred[[t1]] <- y_grid[[t1]]
  p_pred[[t1]] <- r_grid[[t1]]

  if (t1 < tt) {
    for (t in (t1 + 1L):tt) {
      mp <- m_filt[[t - 1L]] + drift[[t]]
      pp <- p_filt[[t - 1L]] + q_vec[[t]]
      m_pred[[t]] <- mp
      p_pred[[t]] <- pp

      if (is.finite(y_grid[[t]])) {
        rt <- r_grid[[t]]
        st <- pp + rt
        kt <- pp / st
        m_filt[[t]] <- mp + kt * (y_grid[[t]] - mp)
        p_filt[[t]] <- (rt * pp) / st
      } else {
        m_filt[[t]] <- mp
        p_filt[[t]] <- pp
      }
    }
  }

  m_smooth <- numeric(tt)
  p_smooth <- numeric(tt)
  m_smooth[[tt]] <- m_filt[[tt]]
  p_smooth[[tt]] <- p_filt[[tt]]

  if (t1 < tt) {
    for (t in seq.int(tt - 1L, t1, by = -1L)) {
      pp_next <- p_pred[[t + 1L]]
      gt <- if (pp_next > 0) p_filt[[t]] / pp_next else 0
      m_smooth[[t]] <- m_filt[[t]] +
        gt * (m_smooth[[t + 1L]] - m_pred[[t + 1L]])
      p_smooth[[t]] <- (p_filt[[t]] * q_vec[[t + 1L]]) /
        pp_next +
        (gt^2) * p_smooth[[t + 1L]]
    }
  }

  if (t1 > 1L) {
    for (t in seq.int(t1 - 1L, 1L, by = -1L)) {
      m_smooth[[t]] <- m_smooth[[t + 1L]] - drift[[t + 1L]]
      p_smooth[[t]] <- p_smooth[[t + 1L]] + q_vec[[t + 1L]]
    }
  }

  list(
    mean = m_smooth,
    sd_latent = sqrt(pmax(p_smooth, 0)),
    q_base = q_base
  )
}

.pm_gap_geometry <- function(years, is_anchor) {
  n <- length(years)
  anchor_yrs <- years[is_anchor]
  if (length(anchor_yrs) == 0L) {
    return(list(
      gap_position = rep("unanchored", n),
      distance = rep(NA_integer_, n),
      interior_gap = rep(NA_integer_, n)
    ))
  }

  first_y <- anchor_yrs[[1L]]
  last_y <- anchor_yrs[[length(anchor_yrs)]]
  idx_left <- findInterval(years, anchor_yrs)

  gap_pos <- rep("interior", n)
  dist <- rep(0L, n)
  int_gap <- rep(0L, n)

  is_back <- !is_anchor & years < first_y
  is_fwd <- !is_anchor & years > last_y
  is_int <- !is_anchor & !is_back & !is_fwd

  gap_pos[is_anchor] <- "observed"
  gap_pos[is_back] <- "backward"
  dist[is_back] <- as.integer(first_y - years[is_back])

  gap_pos[is_fwd] <- "forward"
  dist[is_fwd] <- as.integer(years[is_fwd] - last_y)

  if (any(is_int)) {
    prev_y <- anchor_yrs[idx_left[is_int]]
    next_y <- anchor_yrs[idx_left[is_int] + 1L]
    dist[is_int] <- as.integer(pmin(
      years[is_int] - prev_y,
      next_y - years[is_int]
    ))
    int_gap[is_int] <- as.integer(next_y - prev_y - 1L)
  }

  list(gap_position = gap_pos, distance = dist, interior_gap = int_gap)
}

.pm_resolve_sd_scale <- function(gap_pos, sd_scale, is_ssm, method = NULL) {
  n <- length(gap_pos)
  if (is.numeric(sd_scale)) {
    if (is_ssm) {
      return(rep(as.numeric(sd_scale), n))
    }
    return(rep(NA_real_, n))
  }

  if (
    is.data.frame(sd_scale) &&
      !is.null(method) &&
      rlang::has_name(sd_scale, "method")
  ) {
    sub_sc <- sd_scale[as.character(sd_scale$method) == method, , drop = FALSE]
    if (nrow(sub_sc) > 0L) {
      sd_scale <- sub_sc
    }
  }

  if (is_ssm && rlang::has_name(sd_scale, "scale_factor")) {
    idx <- match(gap_pos, as.character(sd_scale$gap_position))
    sc <- as.numeric(sd_scale$scale_factor[idx])
    sc[!is.finite(sc) | sc <= 0] <- 1.0
    return(sc)
  }

  if (!is_ssm && rlang::has_name(sd_scale, "rel_sd")) {
    idx <- match(gap_pos, as.character(sd_scale$gap_position))
    rs <- as.numeric(sd_scale$rel_sd[idx])
    rs[!is.finite(rs) | rs < 0] <- NA_real_
    return(rs)
  }

  if (is_ssm) rep(1.0, n) else rep(NA_real_, n)
}

.pm_impute_deterministic <- function(seg_years, seg_vals, is_anchor, method) {
  anc_x <- seg_years[is_anchor]
  anc_y <- seg_vals[is_anchor]
  if (length(anc_x) == 1L) {
    return(rep(anc_y[[1L]], length(seg_years)))
  }

  if (identical(method, "interp_log")) {
    est_log <- stats::approx(
      x = anc_x,
      y = log(anc_y),
      xout = seg_years,
      rule = 2
    )$y
    return(exp(est_log))
  }

  if (identical(method, "interp_linear")) {
    return(
      stats::approx(
        x = anc_x,
        y = anc_y,
        xout = seg_years,
        rule = 2
      )$y
    )
  }

  idx_left <- findInterval(seg_years, anc_x)
  idx_left[idx_left == 0L] <- 1L
  anc_y[idx_left]
}

.pm_impute_segment <- function(seg_df, method, opt, peer_index) {
  n <- nrow(seg_df)
  yrs <- seg_df$..year
  raw <- seg_df$..val_raw
  kind <- seg_df$..kind
  obs_sd <- seg_df$..obs_sd

  is_anchor <- kind == "anchor"
  is_zero <- kind %in% c("published_zero", "structural_zero")
  is_na_app <- kind == "not_applicable"
  is_miss <- kind == "missing"

  geom <- .pm_gap_geometry(yrs, is_anchor)
  gap_pos <- geom$gap_position
  dist <- geom$distance
  int_gap <- geom$interior_gap

  gap_pos[is_zero] <- "observed"
  dist[is_zero] <- 0L
  gap_pos[is_na_app] <- "unanchored"
  dist[is_na_app] <- NA_integer_

  val_out <- raw
  val_est <- rep(NA_real_, n)
  sd_log <- rep(NA_real_, n)
  lower <- rep(NA_real_, n)
  upper <- rep(NA_real_, n)
  status <- rep("unfilled", n)

  status[is_anchor] <- "observed"
  status[is_zero] <- kind[is_zero]
  status[is_na_app] <- "not_applicable"

  val_out[is_zero] <- 0
  val_est[is_zero] <- 0
  sd_log[is_zero] <- 0
  lower[is_zero] <- 0
  upper[is_zero] <- 0
  val_out[is_na_app] <- NA_real_

  if (!any(is_anchor)) {
    return(.pm_pack_segment_res(
      seg_df$..row_ord,
      val_out,
      raw,
      val_est,
      status,
      method,
      sd_log,
      lower,
      upper,
      dist,
      gap_pos
    ))
  }

  z <- stats::qnorm(0.5 + opt$level / 2)
  is_ssm <- method %in% c("ssm_peer", "ssm_local", "ssm_proxy")

  if (!any(is_miss) && !opt$denoise_observed) {
    val_est[is_anchor] <- raw[is_anchor]
    val_out[is_anchor] <- raw[is_anchor]
    if (is_ssm) {
      sd_log[is_anchor] <- obs_sd[is_anchor]
      lower[is_anchor] <- raw[is_anchor] * exp(-z * sd_log[is_anchor])
      upper[is_anchor] <- raw[is_anchor] * exp(z * sd_log[is_anchor])
    } else {
      sd_log[is_anchor] <- 0
      lower[is_anchor] <- raw[is_anchor]
      upper[is_anchor] <- raw[is_anchor]
    }
    return(.pm_pack_segment_res(
      seg_df$..row_ord,
      val_out,
      raw,
      val_est,
      status,
      method,
      sd_log,
      lower,
      upper,
      dist,
      gap_pos
    ))
  }

  if (is_ssm) {
    fit <- .pm_fit_ssm_segment(seg_df, is_anchor, method, opt, peer_index)
    scale_vec <- .pm_resolve_sd_scale(
      gap_pos,
      opt$sd_scale,
      is_ssm = TRUE,
      method = method
    )
    val_est[is_anchor | is_miss] <- exp(fit$mean[is_anchor | is_miss])

    if (any(is_anchor)) {
      if (opt$denoise_observed) {
        val_out[is_anchor] <- val_est[is_anchor]
        sd_log[is_anchor] <- fit$sd_latent[is_anchor] * scale_vec[is_anchor]
        lower[is_anchor] <- exp(
          fit$mean[is_anchor] - z * sd_log[is_anchor]
        )
        upper[is_anchor] <- exp(
          fit$mean[is_anchor] + z * sd_log[is_anchor]
        )
      } else {
        val_out[is_anchor] <- raw[is_anchor]
        sd_log[is_anchor] <- obs_sd[is_anchor]
        lower[is_anchor] <- raw[is_anchor] * exp(-z * sd_log[is_anchor])
        upper[is_anchor] <- raw[is_anchor] * exp(z * sd_log[is_anchor])
      }
    }

    if (any(is_miss)) {
      sd_pred <- sqrt(fit$sd_latent[is_miss]^2 + fit$r_med) *
        scale_vec[is_miss]
      sd_log[is_miss] <- sd_pred
      lower[is_miss] <- exp(fit$mean[is_miss] - z * sd_pred)
      upper[is_miss] <- exp(fit$mean[is_miss] + z * sd_pred)
    }
  } else {
    est_all <- .pm_impute_deterministic(yrs, raw, is_anchor, method)
    val_est[is_anchor | is_miss] <- est_all[is_anchor | is_miss]
    val_out[is_anchor] <- raw[is_anchor]
    sd_log[is_anchor] <- 0
    lower[is_anchor] <- raw[is_anchor]
    upper[is_anchor] <- raw[is_anchor]

    if (any(is_miss)) {
      rel_sd <- .pm_resolve_sd_scale(
        gap_pos,
        opt$sd_scale,
        is_ssm = FALSE,
        method = method
      )
      sd_log[is_miss] <- rel_sd[is_miss]
      has_sd <- is_miss & is.finite(sd_log) & val_est > 0
      lower[has_sd] <- val_est[has_sd] * exp(-z * sd_log[has_sd])
      upper[has_sd] <- val_est[has_sd] * exp(z * sd_log[has_sd])
    }
  }

  if (any(is_miss)) {
    over_dist <- gap_pos %in% c("backward", "forward") & dist > opt$max_distance
    over_gap <- gap_pos == "interior" & int_gap > opt$max_interior_gap
    is_capped <- is_miss & (over_dist | over_gap)
    is_ok_fill <- is_miss & !is_capped

    status[is_ok_fill] <- "imputed"
    val_out[is_ok_fill] <- val_est[is_ok_fill]

    status[is_capped] <- "beyond_cap"
    if (identical(opt$beyond_cap, "flag")) {
      val_out[is_capped] <- val_est[is_capped]
    } else {
      val_out[is_capped] <- NA_real_
    }
  }

  .pm_pack_segment_res(
    seg_df$..row_ord,
    val_out,
    raw,
    val_est,
    status,
    method,
    sd_log,
    lower,
    upper,
    dist,
    gap_pos
  )
}

.pm_fit_ssm_segment <- function(seg_df, is_anchor, method, opt, peer_index) {
  yrs <- seg_df$..year
  t_min <- min(yrs)
  t_max <- max(yrs)
  grid_years <- seq.int(t_min, t_max, by = 1L)
  tt <- length(grid_years)
  row_pos <- yrs - t_min + 1L

  y_grid <- rep(NA_real_, tt)
  r_grid <- rep(NA_real_, tt)
  y_grid[row_pos[is_anchor]] <- log(seg_df$..val_raw[is_anchor])
  r_grid[row_pos[is_anchor]] <- seg_df$..obs_sd[is_anchor]^2

  drift <- rep(0, tt)
  active_drift <- NULL
  if (identical(method, "ssm_peer")) {
    p_info <- .pm_compute_peer_drift(
      grid_years = grid_years,
      peer_id = seg_df$..peer_id[[1L]],
      series_id = seg_df$..series_id[[1L]],
      peer_index = peer_index,
      opt = opt
    )
    beta <- .pm_fit_peer_beta(
      y_grid = y_grid,
      g_peer = p_info$g_raw,
      has_peer = p_info$has_peer,
      use_eb = opt$peer_eb_weight
    )
    drift <- beta * p_info$g_peer
  } else if (identical(method, "ssm_proxy")) {
    px <- .pm_compute_proxy_drift(grid_years, yrs, seg_df$..proxy)
    beta_spec <- opt$proxy_beta
    if (!is.null(opt$proxy_beta_col)) {
      b_col <- seg_df$..proxy_beta
      b_ok <- b_col[is.finite(b_col) & b_col >= 0 & b_col <= 2]
      if (length(b_ok) > 0L) {
        beta_spec <- b_ok[[1L]]
      }
    }
    beta <- .pm_fit_proxy_beta(y_grid, px$drift, px$has_proxy, beta_spec)
    drift <- beta * px$drift
    active_drift <- px$has_proxy
    if (!is.null(peer_index) && any(!px$has_proxy[-1L])) {
      p_info <- .pm_compute_peer_drift(
        grid_years = grid_years,
        peer_id = seg_df$..peer_id[[1L]],
        series_id = seg_df$..series_id[[1L]],
        peer_index = peer_index,
        opt = opt
      )
      beta_p <- .pm_fit_peer_beta(
        y_grid = y_grid,
        g_peer = p_info$g_raw,
        has_peer = p_info$has_peer,
        use_eb = opt$peer_eb_weight
      )
      miss_step <- !px$has_proxy & p_info$has_peer
      drift[miss_step] <- beta_p * p_info$g_peer[miss_step]
      active_drift <- px$has_proxy | miss_step
    }
  }

  rts <- .pm_rts_local_level(
    y_grid = y_grid,
    r_grid = r_grid,
    drift = drift,
    drift_sd_factor = opt$drift_sd_factor,
    active_drift = active_drift
  )
  r_med <- stats::median(r_grid[is.finite(r_grid)])

  list(
    mean = rts$mean[row_pos],
    sd_latent = rts$sd_latent[row_pos],
    r_med = r_med
  )
}

.pm_pack_segment_res <- function(
  row_ord,
  val_out,
  val_raw,
  val_est,
  status,
  method,
  sd_log,
  lower,
  upper,
  dist,
  gap_pos
) {
  list(
    ..row_ord = row_ord,
    ..val_out = val_out,
    value_raw = val_raw,
    value_estimate = val_est,
    status = status,
    method = rep(method, length(row_ord)),
    sd_log = sd_log,
    lower = lower,
    upper = upper,
    distance = as.integer(dist),
    gap_position = gap_pos
  )
}

.pm_finalize_impute_output <- function(work, res_dt, data, val_nm) {
  idx <- match(work$..row_ord, res_dt$..row_ord)
  res_ord <- res_dt[idx, ]

  out <- tibble::as_tibble(data)[work$..row_ord, , drop = FALSE]
  out[[val_nm]] <- res_ord$..val_out
  out$value_raw <- res_ord$value_raw
  out$value_estimate <- res_ord$value_estimate
  out$status <- res_ord$status
  out$method <- res_ord$method
  out$sd_log <- res_ord$sd_log
  out$lower <- res_ord$lower
  out$upper <- res_ord$upper
  out$distance <- res_ord$distance
  out$gap_position <- res_ord$gap_position
  out
}

.pm_empty_impute_output <- function(data, val_nm) {
  out <- tibble::as_tibble(data)
  out[[val_nm]] <- numeric(0)
  out$value_raw <- numeric(0)
  out$value_estimate <- numeric(0)
  out$status <- character(0)
  out$method <- character(0)
  out$sd_log <- numeric(0)
  out$lower <- numeric(0)
  out$upper <- numeric(0)
  out$distance <- integer(0)
  out$gap_position <- character(0)
  out
}

.pm_splice_one_group <- function(grp_dt, val_nm, time_nm, method, opt) {
  n <- nrow(grp_dt)
  yrs <- grp_dt[[time_nm]]
  v_old <- grp_dt$..val_old
  v_new <- grp_dt$..val_new

  has_old <- is.finite(v_old)
  has_new <- is.finite(v_new)
  ov_idx <- which(has_old & has_new)
  ov_pos <- which(has_old & has_new & v_old > 0 & v_new > 0)
  n_ov <- length(ov_idx)

  ov_ratio <- NA_real_
  ov_cv <- NA_real_
  ov_diff <- NA_real_

  if (n_ov >= 1L) {
    ov_diff <- mean(v_new[ov_idx] - v_old[ov_idx])
  }
  if (length(ov_pos) >= 1L) {
    ratios <- v_new[ov_pos] / v_old[ov_pos]
    ov_ratio <- exp(mean(log(ratios)))
    if (length(ratios) >= 2L) {
      ov_cv <- stats::sd(ratios) / mean(ratios)
    } else {
      ov_cv <- 0
    }
  }

  need_ratio <- method %in% c("ratio", "interp")
  bad_cv <- is.finite(ov_cv) && ov_cv > opt$max_ratio_cv
  unlinked <- n_ov < opt$min_overlap ||
    bad_cv ||
    (need_ratio && (length(ov_pos) < opt$min_overlap || !is.finite(ov_ratio)))
  splice_status <- if (unlinked) "seam_unlinked" else "linked"

  t_first_new <- if (any(has_new)) min(yrs[has_new]) else Inf
  is_pre <- !has_new & has_old & yrs < t_first_new
  is_post_old <- !has_new & has_old & yrs >= t_first_new

  val_ratio <- rep(NA_real_, n)
  val_interp <- rep(NA_real_, n)
  spread <- rep(NA_real_, n)
  spread[has_new] <- 0

  if (any(is_pre) && is.finite(ov_ratio) && ov_ratio > 0) {
    val_ratio[is_pre] <- v_old[is_pre] * ov_ratio
    t_min_pre <- min(yrs[is_pre])
    t_seam <- if (length(ov_pos) >= 1L) min(yrs[ov_pos]) else t_first_new
    span <- max(1, t_seam - t_min_pre)
    w_t <- (yrs[is_pre] - t_min_pre) / span
    val_interp[is_pre] <- v_old[is_pre] * (ov_ratio^w_t)
    spread[is_pre] <- abs(val_ratio[is_pre] - val_interp[is_pre])
  }

  val_out <- rep(NA_real_, n)
  src <- rep("missing", n)
  val_out[has_new] <- v_new[has_new]
  src[has_new] <- "new"

  if (unlinked) {
    val_out[is_pre | is_post_old] <- v_old[is_pre | is_post_old]
    src[is_pre | is_post_old] <- "old_unadjusted"
  } else {
    if (identical(method, "ratio")) {
      val_out[is_pre] <- val_ratio[is_pre]
      val_out[is_post_old] <- v_old[is_post_old] * ov_ratio
    } else if (identical(method, "interp")) {
      val_out[is_pre] <- val_interp[is_pre]
      val_out[is_post_old] <- v_old[is_post_old] * ov_ratio
    } else {
      val_out[is_pre | is_post_old] <- v_old[is_pre | is_post_old] + ov_diff
    }
    src[is_pre | is_post_old] <- "old_spliced"
  }

  keep_cols <- setdiff(names(grp_dt), c("..val_old", "..val_new"))
  res <- data.table::as.data.table(as.list(grp_dt)[keep_cols])
  data.table::set(res, j = val_nm, value = val_out)
  data.table::set(res, j = "value_old", value = v_old)
  data.table::set(res, j = "value_new", value = v_new)
  data.table::set(res, j = "source", value = src)
  data.table::set(res, j = "splice_status", value = rep(splice_status, n))
  data.table::set(res, j = "splice_method", value = rep(method, n))
  data.table::set(res, j = "n_overlap", value = rep(as.integer(n_ov), n))
  data.table::set(res, j = "overlap_ratio", value = rep(ov_ratio, n))
  data.table::set(res, j = "overlap_ratio_cv", value = rep(ov_cv, n))
  data.table::set(res, j = "overlap_diff", value = rep(ov_diff, n))
  data.table::set(res, j = "splice_spread", value = spread)
  res
}

.pm_empty_splice_output <- function(proto, val_nm, time_nm, .by) {
  keys <- c(.by, time_nm)
  out <- tibble::as_tibble(proto)[0L, keys, drop = FALSE]
  out[[val_nm]] <- numeric(0)
  out$value_old <- numeric(0)
  out$value_new <- numeric(0)
  out$source <- character(0)
  out$splice_status <- character(0)
  out$splice_method <- character(0)
  out$n_overlap <- integer(0)
  out$overlap_ratio <- numeric(0)
  out$overlap_ratio_cv <- numeric(0)
  out$overlap_diff <- numeric(0)
  out$splice_spread <- numeric(0)
  out
}
