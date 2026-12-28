#' Impute missing values in a WHEP panel dataset
#'
#' @description
#' Unified multi-method imputation model for WHEP country/polity-item-year
#' panels. Supports 1D log-space local-level state-space models (exact
#' scalar-unrolled Rauch-Tung-Striebel Kalman filter and smoother) with
#' per-cell observation variance and optional Empirical-Bayes shrunk peer or
#' proxy growth drift (`"ssm_peer"`, `"ssm_local"`, `"ssm_proxy"`), a
#' zero-dependency log-space local linear trend Kalman smoother via
#' [stats::StructTS()] (`type = "trend"`) and [stats::KalmanSmooth()]
#' (`"kalman_llt"`, Harvey 1989), overshoot-free monotone cubic Hermite
#' interpolation via [stats::splinefun()] (`method = "hyman"`) and
#' [stats::splinefunH()] (`"monotone_cubic"`, Hyman 1983), hierarchical L1-L5
#' donor-share imputation delegating to [fill_donor_share()] (`"donor_share"`),
#' explicit unbridged `NA` passthrough (`"leave_open"`), and deterministic
#' baselines (`"interp_log"`, `"interp_linear"`, `"carry_last"`).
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
#'   `"ssm_peer"` (default), `"ssm_local"`, `"ssm_proxy"`, `"kalman_llt"`,
#'   `"monotone_cubic"`, `"donor_share"`, `"interp_log"`, `"interp_linear"`,
#'   `"carry_last"`, or `"leave_open"`. Methods are explicit alternatives,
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
#'   - `proxy_sd_col`: Optional numeric column name giving per-step log-scale
#'     driver standard deviations under `"ssm_proxy"` (added in quadrature to
#'     the state transition variance where finite and non-negative).
#'     Default: `NULL`.
#'   - `polity_col`: Optional character column name supplying polity codes for
#'     `method = "donor_share"`. Defaults to `"polity_code"` when `NULL`.
#'   - `donor_method`: Donor pooling rule forwarded to [fill_donor_share()]
#'     under `method = "donor_share"`. One of `"ratio_of_sums"` (default),
#'     `"median"`, or `"inverse_variance"`.
#'   - `donor_options`: Named list of additional options forwarded to
#'     [fill_donor_share()] under `method = "donor_share"`. Default: `list()`.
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
#'     the Kalman smoothed posterior mean (for state-space methods).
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
#' @references
#' Harvey, A. C. (1989). *Forecasting, Structural Time Series Models and the
#' Kalman Filter*. Cambridge University Press.
#'
#' Hyman, J. M. (1983). Accurate monotonicity preserving cubic interpolation.
#' *SIAM Journal on Scientific and Statistical Computing*, 4, 645-654.
#' \doi{10.1137/0904045}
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
    "kalman_llt",
    "monotone_cubic",
    "donor_share",
    "interp_log",
    "interp_linear",
    "carry_last",
    "leave_open"
  ),
  options = list()
) {
  method <- rlang::arg_match(method)
  val_nm <- .panel_resolve_col(rlang::enquo(value_col), "value_col")
  time_nm <- .panel_resolve_col(rlang::enquo(time_col), "time_col")

  .irp_validate_panel_keys(data, val_nm, time_nm, .by, arg_name = "data")
  opt <- .pm_parse_impute_options(options, data, method, .by, time_nm)

  if (nrow(data) == 0L) {
    return(whep_carry_access(.pm_empty_impute_output(data, val_nm), data))
  }

  work <- .pm_prepare_work_table(data, val_nm, time_nm, .by, method, opt)
  if (identical(method, "donor_share")) {
    work <- .pm_attach_donor_share(work, data, val_nm, time_nm, .by, opt)
  }

  peer_index <- NULL
  if (
    identical(method, "ssm_peer") ||
      (identical(method, "ssm_proxy") && !is.null(opt$peer_by))
  ) {
    peer_index <- .pm_build_peer_index(work)
  }

  out <- .irp_pm_run_segments(work, val_nm, method, opt, peer_index)
  whep_carry_access(out, data)
}

.pm_parse_impute_options <- function(options, data, method, .by, time_nm) {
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
    proxy_sd_col = NULL,
    polity_col = NULL,
    donor_method = "ratio_of_sums",
    donor_options = list(),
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
  defaults <- .panel_merge_options(options, defaults)
  defaults$beyond_cap <- rlang::arg_match0(
    defaults$beyond_cap,
    c("flag", "leave_open"),
    arg_nm = "options$beyond_cap"
  )
  defaults$donor_method <- rlang::arg_match0(
    defaults$donor_method,
    c("ratio_of_sums", "median", "inverse_variance"),
    arg_nm = "options$donor_method"
  )
  .pm_validate_impute_opt_vals(defaults, data, method, .by, time_nm)
  defaults
}

.pm_validate_impute_opt_vals <- function(opt, data, method, .by, time_nm) {
  .panel_check_opt_col(opt$flag_col, data, "flag_col")
  .panel_check_opt_col(opt$obs_sd_col, data, "obs_sd_col", numeric_only = TRUE)
  .panel_check_opt_col(opt$status_col, data, "status_col")
  .panel_check_opt_col(opt$proxy_col, data, "proxy_col", numeric_only = TRUE)
  .panel_check_opt_col(
    opt$proxy_beta_col,
    data,
    "proxy_beta_col",
    numeric_only = TRUE
  )
  .panel_check_opt_col(
    opt$proxy_sd_col,
    data,
    "proxy_sd_col",
    numeric_only = TRUE
  )
  .pm_check_nonneg_col(opt$proxy_sd_col, data, "proxy_sd_col")
  .panel_check_opt_col(opt$segment_col, data, "segment_col")
  .panel_check_opt_col(opt$weak_obs_col, data, "weak_obs_col")

  .pm_validate_peer_proxy_opts(opt, data, method)
  .pm_validate_donor_opts(opt, data, method)
  .panel_check_reliability(opt$reliability)
  .pm_validate_breaks_opt(opt$breaks, .by, time_nm)

  .panel_check_scalar_num(
    opt$level,
    "options$level",
    low = 0,
    high = 1,
    open = TRUE
  )
  .panel_check_scalar_num(
    opt$peer_min_donors,
    "options$peer_min_donors",
    low = 1
  )
  .panel_check_scalar_num(opt$peer_shrink, "options$peer_shrink", low = 0)
  .panel_check_scalar_num(
    opt$drift_sd_factor,
    "options$drift_sd_factor",
    low = 0
  )
  .panel_check_scalar_num(
    opt$max_distance,
    "options$max_distance",
    low = 0,
    allow_inf = TRUE
  )
  .panel_check_scalar_num(
    opt$max_interior_gap,
    "options$max_interior_gap",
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

.pm_validate_peer_proxy_opts <- function(opt, data, method) {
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
  invisible(TRUE)
}

.pm_validate_donor_opts <- function(opt, data, method) {
  .panel_check_opt_col(opt$polity_col, data, "polity_col")
  if (!is.list(opt$donor_options)) {
    cli::cli_abort("{.code options$donor_options} must be a named list.")
  }
  if (!identical(method, "donor_share")) {
    return(invisible(TRUE))
  }
  pol_nm <- if (is.null(opt$polity_col)) "polity_code" else opt$polity_col
  if (!rlang::has_name(data, pol_nm)) {
    cli::cli_abort(
      paste0(
        "Column {.val {pol_nm}} not found in {.arg data}; ",
        "supply {.code options$polity_col} for {.val donor_share}."
      )
    )
  }
  if (nrow(data) > 0L && !is.character(data[[pol_nm]])) {
    cli::cli_abort("Column {.val {pol_nm}} in {.arg data} must be character.")
  }
  invisible(TRUE)
}

.pm_validate_breaks_opt <- function(breaks, .by, time_nm) {
  if (is.null(breaks)) {
    return(invisible(TRUE))
  }
  if (!is.data.frame(breaks) || !rlang::has_name(breaks, time_nm)) {
    cli::cli_abort("{.code options$breaks} must contain {.val {time_nm}}.")
  }
  if (
    !is.null(.by) &&
      length(intersect(.by, names(breaks))) == 0L &&
      ncol(breaks) > 1L
  ) {
    cli::cli_abort(
      "{.code options$breaks} must share grouping column(s) with {.arg .by}."
    )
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

  log_methods <- c(
    "ssm_peer",
    "ssm_local",
    "ssm_proxy",
    "kalman_llt",
    "interp_log"
  )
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

.pm_assign_segments <- function(sorted, yrs_vec, time_nm, .by, breaks) {
  n <- length(yrs_vec)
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
    return(as.integer(findInterval(yrs_vec, cuts) + 1L))
  }

  brk_sub <- .panel_as_tibble(breaks)[valid_brk, , drop = FALSE]
  brk_keys <- .panel_make_key(brk_sub, break_by)
  brk_map <- split(as.integer(brk_sub[[time_nm]]), brk_keys)
  row_keys <- .panel_make_key(sorted, break_by)

  seg_id <- rep(1L, n)
  matched_keys <- intersect(unique(row_keys), names(brk_map))
  for (k in matched_keys) {
    cuts <- sort(unique(brk_map[[k]]))
    rows <- which(row_keys == k)
    seg_id[rows] <- as.integer(findInterval(yrs_vec[rows], cuts) + 1L)
  }
  seg_id
}

.pm_prepare_work_table <- function(data, val_nm, time_nm, .by, method, opt) {
  sort_cols <- c(.by, time_nm)
  ord_list <- lapply(sort_cols, .panel_col_val, df = data)
  ord <- do.call(order, ord_list)
  rm(ord_list)

  sorted <- .panel_as_tibble(data)[ord, , drop = FALSE]
  n <- nrow(sorted)
  val_raw <- as.numeric(sorted[[val_nm]])
  yrs_vec <- as.integer(sorted[[time_nm]])
  status_in <- if (is.null(opt$status_col)) {
    rep(NA_character_, n)
  } else {
    as.character(sorted[[opt$status_col]])
  }

  kind <- .pm_classify_input_cells(val_raw, status_in, method)
  rm(status_in)
  need_peer <- identical(method, "ssm_peer") ||
    (identical(method, "ssm_proxy") && !is.null(opt$peer_by))
  need_breaks <- !is.null(opt$breaks) && nrow(opt$breaks) > 0L
  need_seg_col <- !is.null(opt$segment_col)

  proxy_val <- if (identical(method, "ssm_proxy")) {
    as.numeric(sorted[[opt$proxy_col]])
  } else {
    NULL
  }
  proxy_beta_row <- if (
    identical(method, "ssm_proxy") && !is.null(opt$proxy_beta_col)
  ) {
    as.numeric(sorted[[opt$proxy_beta_col]])
  } else {
    NULL
  }
  proxy_sd_row <- if (
    identical(method, "ssm_proxy") && !is.null(opt$proxy_sd_col)
  ) {
    as.numeric(sorted[[opt$proxy_sd_col]])
  } else {
    NULL
  }
  weak_obs_row <- if (!is.null(opt$weak_obs_col)) {
    !is.na(sorted[[opt$weak_obs_col]]) & as.logical(sorted[[opt$weak_obs_col]])
  } else if (need_peer) {
    rep(FALSE, n)
  } else {
    NULL
  }

  # Avoid pasting millions of composite strings into R_StringHash on the
  # common contiguous-group path when neither peer lookups nor breaks/segments
  # are requested (whep#777).
  if (!need_peer && !need_breaks && !need_seg_col) {
    seg_grp <- if (is.null(.by) || length(.by) == 0L) {
      rep.int(1L, n)
    } else {
      data.table::rleidv(sorted, cols = .by)
    }
    return(list(
      sorted = sorted,
      n = n,
      ..row_ord = ord,
      ..series_id = NULL,
      ..peer_id = NULL,
      ..year = yrs_vec,
      ..val_raw = val_raw,
      ..kind = kind,
      ..obs_sd = .pm_resolve_obs_sd(sorted, opt),
      ..proxy = proxy_val,
      ..proxy_beta = proxy_beta_row,
      ..proxy_sd = proxy_sd_row,
      ..weak_obs = weak_obs_row,
      ..seg_id = NULL,
      ..seg_key = NULL,
      ..seg_grp = seg_grp
    ))
  }

  series_id <- .panel_make_key(sorted, .by)
  peer_id <- if (need_peer) {
    .panel_make_key(sorted, opt$peer_by)
  } else {
    NULL
  }
  seg_id <- .pm_assign_segments(sorted, yrs_vec, time_nm, .by, opt$breaks)
  if (need_seg_col) {
    ext_seg <- as.character(sorted[[opt$segment_col]])
    ext_seg[is.na(ext_seg)] <- ""
    seg_key <- paste0(series_id, "\x1e", seg_id, "\x1e", ext_seg)
  } else if (!need_breaks) {
    seg_key <- series_id
  } else {
    seg_key <- paste0(series_id, "\x1e", seg_id)
  }

  list(
    sorted = sorted,
    n = n,
    ..row_ord = ord,
    ..series_id = series_id,
    ..peer_id = peer_id,
    ..year = yrs_vec,
    ..val_raw = val_raw,
    ..kind = kind,
    ..obs_sd = .pm_resolve_obs_sd(sorted, opt),
    ..proxy = proxy_val,
    ..proxy_beta = proxy_beta_row,
    ..proxy_sd = proxy_sd_row,
    ..weak_obs = weak_obs_row,
    ..seg_id = seg_id,
    ..seg_key = seg_key,
    ..seg_grp = NULL
  )
}

.pm_attach_donor_share <- function(work, data, val_nm, time_nm, .by, opt) {
  sorted <- work$sorted
  pol_nm <- if (is.null(opt$polity_col)) "polity_code" else opt$polity_col
  dnr_opts <- .pm_build_donor_options(opt, pol_nm, .by)

  val_sym <- rlang::sym(val_nm)
  pol_sym <- rlang::sym(pol_nm)
  time_sym <- rlang::sym(time_nm)

  dnr_res <- fill_donor_share(
    data = sorted,
    value_col = !!val_sym,
    polity_col = !!pol_sym,
    time_col = !!time_sym,
    method = opt$donor_method,
    include_uncertainty = TRUE,
    options = dnr_opts
  )

  key_cols <- unique(c(pol_nm, .by, time_nm))
  hit <- match(
    .panel_make_key(sorted, key_cols),
    .panel_make_key(dnr_res, key_cols)
  )
  work$..dnr_val <- as.numeric(dnr_res[[val_nm]][hit])
  work$..dnr_sd <- as.numeric(dnr_res[["value_sd_log"]][hit])
  work$..dnr_status <- as.character(dnr_res[["imputation_status"]][hit])
  work
}

.pm_build_donor_options <- function(opt, pol_nm, .by) {
  dnr <- opt$donor_options
  fwd <- c(
    flag_col = "flag_col",
    sd_col = "obs_sd_col",
    reliability = "reliability",
    weak_obs_col = "weak_obs_col",
    status_col = "status_col",
    level = "level"
  )
  for (nm in names(fwd)) {
    src <- opt[[fwd[[nm]]]]
    if (is.null(dnr[[nm]]) && !is.null(src)) {
      dnr[[nm]] <- src
    }
  }
  extra_by <- setdiff(.by, c(pol_nm, dnr$item_col, dnr$.by))
  item_hit <- intersect(
    c("item_prod_code", "item_cbs_code", "item_code", "item"),
    extra_by
  )
  if (is.null(dnr$item_col) && length(item_hit) > 0L) {
    dnr$item_col <- item_hit[[1L]]
    extra_by <- setdiff(extra_by, dnr$item_col)
  }
  if (length(extra_by) > 0L) {
    dnr$.by <- unique(c(dnr$.by, extra_by))
  }
  dnr
}

.pm_vec_same <- function(a, b) {
  na_a <- is.na(a)
  na_b <- is.na(b)
  (na_a & na_b) | (!na_a & !na_b & a == b)
}

.pm_env_key <- function(x) {
  if (length(x) == 0L) {
    return(character(0))
  }
  out <- paste0("k", x)
  if (anyNA(x)) {
    out[is.na(x)] <- "\x1dNA\x1d"
  }
  too_long <- nchar(out, type = "bytes") > 9000L
  if (any(too_long)) {
    out[too_long] <- paste0(
      "h",
      vapply(out[too_long], rlang::hash, character(1L))
    )
  }
  out
}

.pm_build_peer_index <- function(work) {
  keep_pos <- which(
    work$..kind == "anchor" &
      work$..val_raw > 0 &
      !work$..weak_obs
  )
  n_pos <- length(keep_pos)
  if (n_pos < 2L) {
    return(list(empty = TRUE))
  }

  sk <- work$..seg_key[keep_pos]
  yr <- work$..year[keep_pos]
  ord <- order(sk, yr, method = "radix")
  pos_idx <- keep_pos[ord]
  sk_s <- sk[ord]
  yr_s <- yr[ord]

  same_seg <- .pm_vec_same(sk_s[-1L], sk_s[-n_pos])
  consec <- (yr_s[-1L] - yr_s[-n_pos]) == 1L
  keep <- which(same_seg & consec)
  if (length(keep) == 0L) {
    return(list(empty = TRUE))
  }

  i0 <- pos_idx[keep]
  i1 <- pos_idx[keep + 1L]
  g_vals <- log(work$..val_raw[i1]) - log(work$..val_raw[i0])
  fin <- is.finite(g_vals)
  if (!any(fin)) {
    return(list(empty = TRUE))
  }
  i1 <- i1[fin]
  g_vals <- g_vals[fin]
  p_vec <- work$..peer_id[i1]
  y_vec <- work$..year[i1]
  s_vec <- work$..series_id[i1]

  u_peers <- unique(p_vec)
  n_peers <- length(u_peers)
  y_min <- min(y_vec)
  y_max <- max(y_vec)
  n_yrs <- y_max - y_min + 1L

  if (as.numeric(n_peers) * n_yrs > 2000000) {
    keys <- paste0(.pm_env_key(p_vec), "\x1e", y_vec)
    tbl <- split(
      data.table::data.table(series_id = s_vec, g = g_vals),
      keys
    )
    return(list(
      empty = FALSE,
      dense = FALSE,
      env = list2env(tbl, hash = TRUE, parent = emptyenv())
    ))
  }

  peer_int <- match(p_vec, u_peers)
  yr_off <- y_vec - y_min + 1L
  b_id <- peer_int + (yr_off - 1L) * n_peers
  ord_g <- order(b_id, g_vals, method = "radix")
  b_id_s <- b_id[ord_g]
  g_s <- g_vals[ord_g]
  s_s <- s_vec[ord_g]
  p_s <- peer_int[ord_g]
  y_s <- yr_off[ord_g]
  n_g <- length(b_id_s)

  b_starts <- which(c(TRUE, b_id_s[-1L] != b_id_s[-n_g]))
  b_ends <- c(b_starts[-1L] - 1L, n_g)
  b_lens <- b_ends - b_starts + 1L
  b_vals <- b_id_s[b_starts]

  mid1 <- b_starts + (b_lens - 1L) %/% 2L
  mid2 <- b_starts + b_lens %/% 2L
  med_all <- matrix(NA_real_, nrow = n_peers, ncol = n_yrs)
  n_all <- matrix(0L, nrow = n_peers, ncol = n_yrs)
  med_all[b_vals] <- 0.5 * (g_s[mid1] + g_s[mid2])
  n_all[b_vals] <- b_lens

  row_b <- rep.int(seq_along(b_starts), b_lens)
  rk <- seq_len(n_g) - b_starts[row_b] + 1L
  n_b <- b_lens[row_b]
  s0 <- b_starts[row_b] - 1L
  loo_med <- rep(NA_real_, n_g)

  ge2 <- n_b >= 2L
  if (any(ge2)) {
    k_v <- n_b %/% 2L
    is_ev <- ge2 & ((n_b %% 2L) == 0L)
    if (any(is_ev)) {
      ev_i <- which(is_ev)
      pos_e <- s0[ev_i] +
        ifelse(rk[ev_i] <= k_v[ev_i], k_v[ev_i] + 1L, k_v[ev_i])
      loo_med[ev_i] <- g_s[pos_e]
    }
    is_od <- ge2 & ((n_b %% 2L) == 1L)
    if (any(is_od)) {
      od_i <- which(is_od)
      ko <- k_v[od_i]
      rko <- rk[od_i]
      s0o <- s0[od_i]
      lo_p <- s0o + ifelse(rko <= ko, ko + 1L, ko)
      hi_p <- s0o + ifelse(rko <= ko + 1L, ko + 2L, ko + 1L)
      loo_med[od_i] <- 0.5 * (g_s[lo_p] + g_s[hi_p])
    }
  }

  u_ser <- unique(s_s)
  s_int <- match(s_s, u_ser)
  ord_s <- order(s_int, method = "radix")
  s_int_o <- s_int[ord_s]
  ov_starts <- which(c(TRUE, s_int_o[-1L] != s_int_o[-n_g]))
  ov_ends <- c(ov_starts[-1L] - 1L, n_g)

  peer_map <- list2env(
    as.list(stats::setNames(seq_along(u_peers), .pm_env_key(u_peers))),
    hash = TRUE,
    parent = emptyenv()
  )
  ser_map <- list2env(
    as.list(stats::setNames(seq_along(u_ser), .pm_env_key(u_ser))),
    hash = TRUE,
    parent = emptyenv()
  )

  list(
    empty = FALSE,
    dense = TRUE,
    y_min = y_min,
    n_yrs = n_yrs,
    med_all = med_all,
    n_all = n_all,
    peer_map = peer_map,
    ser_map = ser_map,
    ov_starts = ov_starts,
    ov_ends = ov_ends,
    ov_yr = y_s[ord_s],
    ov_peer = p_s[ord_s],
    ov_med = loo_med[ord_s]
  )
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
  if (tt < 2L || is.null(peer_index) || isTRUE(peer_index$empty)) {
    return(list(g_peer = g_peer, g_raw = g_raw, has_peer = has_peer))
  }

  min_d <- as.integer(opt$peer_min_donors)
  shrink <- opt$peer_shrink

  if (!isTRUE(peer_index$dense)) {
    keys <- paste0(.pm_env_key(peer_id), "\x1e", grid_years)
    for (t in 2:tt) {
      entry <- get0(keys[[t]], envir = peer_index$env, inherits = FALSE)
      if (is.null(entry)) {
        next
      }
      donors <- entry$g[!.pm_vec_same(entry$series_id, series_id)]
      n_d <- length(donors)
      if (n_d >= min_d) {
        raw_med <- .irp_fast_median(donors)
        shrunk <- raw_med * (n_d / (n_d + shrink))
        g_raw[[t]] <- max(-0.35, min(0.35, raw_med))
        g_peer[[t]] <- max(-0.35, min(0.35, shrunk))
        has_peer[[t]] <- TRUE
      }
    }
    return(list(g_peer = g_peer, g_raw = g_raw, has_peer = has_peer))
  }

  p_i <- get0(
    .pm_env_key(peer_id),
    envir = peer_index$peer_map,
    inherits = FALSE
  )
  if (is.null(p_i)) {
    return(list(g_peer = g_peer, g_raw = g_raw, has_peer = has_peer))
  }

  y_min <- peer_index$y_min
  n_yrs <- peer_index$n_yrs
  t_min <- grid_years[[1L]]
  yr_off <- grid_years[-1L] - y_min + 1L
  in_rng <- yr_off >= 1L & yr_off <= n_yrs
  if (!any(in_rng)) {
    return(list(g_peer = g_peer, g_raw = g_raw, has_peer = has_peer))
  }

  med_v <- rep(NA_real_, tt - 1L)
  nd_v <- integer(tt - 1L)
  med_v[in_rng] <- peer_index$med_all[p_i, yr_off[in_rng]]
  nd_v[in_rng] <- peer_index$n_all[p_i, yr_off[in_rng]]

  s_i <- get0(
    .pm_env_key(series_id),
    envir = peer_index$ser_map,
    inherits = FALSE
  )
  if (!is.null(s_i)) {
    o_idx <- seq.int(peer_index$ov_starts[[s_i]], peer_index$ov_ends[[s_i]])
    o_peer <- peer_index$ov_peer[o_idx]
    o_yr <- peer_index$ov_yr[o_idx]
    pos <- (o_yr + y_min - 1L) - t_min
    hit <- (o_peer == p_i) & pos >= 1L & pos <= (tt - 1L)
    if (any(hit)) {
      hp <- pos[hit]
      med_v[hp] <- peer_index$ov_med[o_idx[hit]]
      nd_v[hp] <- nd_v[hp] - 1L
    }
  }

  ok <- which(nd_v >= min_d)
  if (length(ok) > 0L) {
    raw_med <- med_v[ok]
    n_d <- nd_v[ok]
    shrunk <- raw_med * (n_d / (n_d + shrink))
    t_idx <- ok + 1L
    g_raw[t_idx] <- pmax.int(-0.35, pmin.int(0.35, raw_med))
    g_peer[t_idx] <- pmax.int(-0.35, pmin.int(0.35, shrunk))
    has_peer[t_idx] <- TRUE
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
    bad_cs <- c(0L, cumsum(!active_drift))
    cov_ok <- (bad_cs[i2 + 1L] - bad_cs[i1 + 1L]) == 0L
    if (sum(cov_ok) < 2L) {
      return(0.05^2)
    }
    i1 <- i1[cov_ok]
    i2 <- i2[cov_ok]
  }
  h <- i2 - i1
  net <- (y_grid[i2] - y_grid[i1]) - (cum_d[i2] - cum_d[i1])
  e_std <- net / sqrt(h)

  abs_e <- abs(e_std)
  m <- length(abs_e)
  mid <- (m + 1L) %/% 2L
  idx95 <- 1 + 0.95 * (m - 1)
  lo95 <- as.integer(floor(idx95))
  hi95 <- as.integer(ceiling(idx95))
  p_idx <- if ((m %% 2L) == 1L) {
    unique(c(mid, lo95, hi95))
  } else {
    unique(c(mid, mid + 1L, lo95, hi95))
  }
  s_abs <- sort.int(abs_e, partial = p_idx)
  med_abs <- if ((m %% 2L) == 1L) {
    s_abs[[mid]]
  } else {
    0.5 * (s_abs[[mid]] + s_abs[[mid + 1L]])
  }
  sd_mad <- 1.4826 * med_abs
  cut95 <- s_abs[[lo95]] + (idx95 - lo95) * (s_abs[[hi95]] - s_abs[[lo95]])

  e_trim <- e_std[abs_e <= cut95]
  if (length(e_trim) == 0L) {
    e_trim <- e_std
  }
  sd_rms <- sqrt(sum(e_trim * e_trim) / length(e_trim))
  sd_blend <- 0.5 * sd_mad + 0.5 * sd_rms

  r_pair_med <- .irp_fast_median((r_grid[i1] + r_grid[i2]) / h)
  max(0.02^2, sd_blend^2 - r_pair_med)
}

.pm_rts_local_level <- function(
  y_grid,
  r_grid,
  drift,
  drift_sd_factor,
  active_drift = NULL,
  extra_q = NULL
) {
  tt <- length(y_grid)
  q_base <- .pm_estimate_q(
    y_grid,
    r_grid,
    drift,
    active_drift = active_drift
  )
  q_vec <- q_base + (drift_sd_factor * abs(drift))^2
  if (!is.null(extra_q)) {
    q_vec <- q_vec + extra_q
  }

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
    sd_latent = sqrt(pmax.int(p_smooth, 0)),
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
    dist[is_int] <- as.integer(pmin.int(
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
    m_col <- as.character(sd_scale$method)
    sd_scale <- sd_scale[!is.na(m_col) & m_col == method, , drop = FALSE]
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

.pm_monotone_cubic <- function(anc_x, anc_y, xout) {
  n <- length(anc_x)
  dy <- diff(anc_y)
  if (all(dy >= 0) || all(dy <= 0)) {
    fn <- stats::splinefun(anc_x, anc_y, method = "hyman")
  } else {
    m <- stats::splinefun(anc_x, anc_y, method = "fmm")(anc_x, deriv = 1L)
    slopes <- dy / diff(anc_x)
    s0 <- c(slopes[[1L]], slopes)
    s1 <- c(slopes, slopes[[n - 1L]])
    same <- (s0 * s1) > 0
    bound <- 3 * pmin(abs(s0), abs(s1))
    m[!same] <- 0
    pos <- same & s1 > 0
    neg <- same & s1 < 0
    m[pos] <- pmin(pmax(0, m[pos]), bound[pos])
    m[neg] <- pmax(pmin(0, m[neg]), -bound[neg])
    fn <- stats::splinefunH(anc_x, anc_y, m = m)
  }
  est <- fn(xout)
  est[xout < anc_x[[1L]]] <- anc_y[[1L]]
  est[xout > anc_x[[n]]] <- anc_y[[n]]
  est
}

.pm_impute_deterministic <- function(seg_years, seg_vals, is_anchor, method) {
  anc_x <- seg_years[is_anchor]
  anc_y <- seg_vals[is_anchor]
  if (length(anc_x) == 1L) {
    return(rep(anc_y[[1L]], length(seg_years)))
  }

  if (identical(method, "monotone_cubic")) {
    return(.pm_monotone_cubic(anc_x, anc_y, seg_years))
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

.pm_llt_model <- function(y0, q_lvl, q_slp, h_obs, kap) {
  list(
    Z = c(1, 0),
    a = c(y0, 0),
    P = matrix(0, 2L, 2L),
    T = matrix(c(1, 0, 1, 1), 2L, 2L),
    V = diag(c(q_lvl, q_slp)),
    h = h_obs,
    Pn = diag(kap, 2L)
  )
}

.pm_try_structts_trend <- function(y_ts, init = NULL) {
  suppressWarnings(tryCatch(
    if (is.null(init)) {
      stats::StructTS(y_ts, type = "trend")
    } else {
      stats::StructTS(y_ts, type = "trend", init = init)
    },
    error = function(e) NULL
  ))
}

.pm_structts_valid <- function(fit) {
  !is.null(fit) &&
    all(is.finite(fit$coef)) &&
    sum(fit$coef) > 1e-14 &&
    isTRUE(is.finite(fit$loglik))
}

.pm_fit_structts_trend <- function(y_span, v_y) {
  y_ts <- stats::ts(y_span)
  vx <- v_y / 100
  # L-BFGS-B from StructTS's default init = rep(vx, 3) can step onto a
  # non-finite trial point on smooth series depending on platform rounding;
  # retry the same likelihood from smaller starting scales before falling
  # back to fixed observation noise (#1823).
  inits <- list(
    NULL,
    rep(0.1 * vx, 3L),
    rep(0.01 * vx, 3L),
    rep(1e-3 * vx, 3L)
  )
  purrr::reduce(
    inits,
    function(best, ini) {
      cand <- .pm_try_structts_trend(y_ts, ini)
      if (!.pm_structts_valid(cand)) {
        return(best)
      }
      if (is.null(best) || cand$loglik > best$loglik) {
        best <- cand
      }
      if (identical(as.integer(cand$code), 0L)) {
        return(purrr::done(best))
      }
      best
    },
    .init = NULL
  )
}

.pm_llt_estimate_vars <- function(y_grid, obs_idx, r_med) {
  n_obs <- length(obs_idx)
  y_obs <- y_grid[obs_idx]
  v_y <- stats::var(y_obs)
  y_span <- y_grid[obs_idx[[1L]]:obs_idx[[n_obs]]]

  fit <- NULL
  if (n_obs >= 3L && is.finite(v_y) && v_y > 1e-12) {
    fit <- .pm_fit_structts_trend(y_span, v_y)
    if (is.null(fit)) {
      fit <- suppressWarnings(tryCatch(
        stats::StructTS(
          stats::ts(y_span),
          type = "trend",
          fixed = c(NA, NA, max(r_med, 1e-6))
        ),
        error = function(e) NULL
      ))
    }
  }

  if (!is.null(fit) && all(is.finite(fit$coef)) && sum(fit$coef) > 1e-14) {
    q_lvl <- max(0, fit$coef[["level"]])
    q_slp <- max(0, fit$coef[["slope"]])
    h_obs <- max(0, fit$coef[["epsilon"]])
  } else {
    diffs <- diff(y_obs) / diff(obs_idx)
    d2 <- diff(diffs)
    v_d2 <- if (length(d2) >= 2L) stats::var(d2) else NA_real_
    q_slp <- if (is.finite(v_d2)) {
      max(1e-6, v_d2 / 6)
    } else {
      1e-4
    }
    q_lvl <- if (is.finite(v_y) && v_y > 1e-12) {
      max(1e-6, 0.1 * v_y / n_obs)
    } else {
      0.02^2
    }
    h_obs <- r_med
  }

  if (q_lvl + q_slp <= 1e-12) {
    q_slp <- 1e-6
  }
  kap <- max(1e4, 1e4 * max(if (is.finite(v_y)) v_y else 1, 1))
  list(q_lvl = q_lvl, q_slp = q_slp, h_obs = h_obs, kap = kap)
}

.pm_fit_kalman_llt_segment <- function(seg_df, is_anchor) {
  yrs <- seg_df$..year
  t_min <- min(yrs)
  t_max <- max(yrs)
  tt <- t_max - t_min + 1L
  row_pos <- yrs - t_min + 1L

  y_grid <- rep(NA_real_, tt)
  r_grid <- rep(NA_real_, tt)
  y_grid[row_pos[is_anchor]] <- log(seg_df$..val_raw[is_anchor])
  r_grid[row_pos[is_anchor]] <- seg_df$..obs_sd[is_anchor]^2

  obs_idx <- which(is.finite(y_grid))
  n_obs <- length(obs_idx)
  r_med <- stats::median(r_grid[obs_idx])
  t1 <- obs_idx[[1L]]
  t_last <- obs_idx[[n_obs]]

  if (n_obs == 1L) {
    dist <- abs(seq_len(tt) - t1)
    sd_lat <- sqrt(r_grid[[t1]] + dist * (0.05^2))
    return(list(
      mean = rep(y_grid[[t1]], length(row_pos)),
      sd_latent = sd_lat[row_pos],
      r_med = r_med
    ))
  }

  vars <- .pm_llt_estimate_vars(y_grid, obs_idx, r_med)
  y_fwd <- y_grid[seq.int(t1, tt)]
  mod_fwd <- .pm_llt_model(
    y_fwd[[1L]],
    vars$q_lvl,
    vars$q_slp,
    vars$h_obs,
    vars$kap
  )
  ks_fwd <- stats::KalmanSmooth(y_fwd, mod_fwd)

  mu_all <- numeric(tt)
  var_all <- numeric(tt)
  mu_all[seq.int(t1, tt)] <- ks_fwd$smooth[, 1L]
  var_all[seq.int(t1, tt)] <- pmax(ks_fwd$var[, 1L, 1L], 0)

  if (t1 > 1L) {
    y_rev <- rev(y_grid[seq_len(t_last)])
    mod_rev <- .pm_llt_model(
      y_rev[[1L]],
      vars$q_lvl,
      vars$q_slp,
      vars$h_obs,
      vars$kap
    )
    ks_rev <- stats::KalmanSmooth(y_rev, mod_rev)
    lead <- seq_len(t1 - 1L)
    mu_all[lead] <- rev(ks_rev$smooth[, 1L])[lead]
    var_all[lead] <- rev(pmax(ks_rev$var[, 1L, 1L], 0))[lead]
  }

  list(
    mean = mu_all[row_pos],
    sd_latent = sqrt(var_all[row_pos]),
    r_med = max(vars$h_obs, r_med)
  )
}

.pm_init_segment_state <- function(seg_df) {
  yrs <- seg_df$..year
  n <- length(yrs)
  raw <- seg_df$..val_raw
  kind <- seg_df$..kind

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

  list(
    yrs = yrs,
    raw = raw,
    obs_sd = seg_df$..obs_sd,
    is_anchor = is_anchor,
    is_miss = is_miss,
    gap_pos = gap_pos,
    dist = dist,
    int_gap = int_gap,
    val_out = val_out,
    val_est = val_est,
    sd_log = sd_log,
    lower = lower,
    upper = upper,
    status = status
  )
}

.pm_apply_horizon_caps <- function(st, fillable, opt) {
  if (!any(fillable)) {
    return(st)
  }
  over_dist <- st$gap_pos %in%
    c("backward", "forward") &
    st$dist > opt$max_distance
  over_gap <- st$gap_pos == "interior" & st$int_gap > opt$max_interior_gap
  is_capped <- fillable & (over_dist | over_gap)
  is_ok_fill <- fillable & !is_capped

  st$status[is_ok_fill] <- "imputed"
  st$val_out[is_ok_fill] <- st$val_est[is_ok_fill]

  st$status[is_capped] <- "beyond_cap"
  if (identical(opt$beyond_cap, "flag")) {
    st$val_out[is_capped] <- st$val_est[is_capped]
  } else {
    st$val_out[is_capped] <- NA_real_
  }
  st
}

.pm_fill_prob_segment <- function(st, seg_df, method, opt, peer_index, z) {
  fit <- if (identical(method, "kalman_llt")) {
    .pm_fit_kalman_llt_segment(seg_df, st$is_anchor)
  } else {
    .pm_fit_ssm_segment(seg_df, st$is_anchor, method, opt, peer_index)
  }
  scale_vec <- .pm_resolve_sd_scale(
    st$gap_pos,
    opt$sd_scale,
    is_ssm = TRUE,
    method = method
  )
  active <- st$is_anchor | st$is_miss
  st$val_est[active] <- exp(fit$mean[active])

  if (any(st$is_anchor)) {
    anc <- st$is_anchor
    if (opt$denoise_observed) {
      st$val_out[anc] <- st$val_est[anc]
      st$sd_log[anc] <- fit$sd_latent[anc] * scale_vec[anc]
      st$lower[anc] <- exp(fit$mean[anc] - z * st$sd_log[anc])
      st$upper[anc] <- exp(fit$mean[anc] + z * st$sd_log[anc])
    } else {
      st$val_out[anc] <- st$raw[anc]
      st$sd_log[anc] <- st$obs_sd[anc]
      st$lower[anc] <- st$raw[anc] * exp(-z * st$sd_log[anc])
      st$upper[anc] <- st$raw[anc] * exp(z * st$sd_log[anc])
    }
  }

  if (any(st$is_miss)) {
    ms <- st$is_miss
    sd_pred <- sqrt(fit$sd_latent[ms]^2 + fit$r_med) * scale_vec[ms]
    st$sd_log[ms] <- sd_pred
    st$lower[ms] <- exp(fit$mean[ms] - z * sd_pred)
    st$upper[ms] <- exp(fit$mean[ms] + z * sd_pred)
  }
  st
}

.pm_fill_det_segment <- function(st, method, opt, z) {
  est_all <- .pm_impute_deterministic(st$yrs, st$raw, st$is_anchor, method)
  active <- st$is_anchor | st$is_miss
  st$val_est[active] <- est_all[active]
  st$val_out[st$is_anchor] <- st$raw[st$is_anchor]
  st$sd_log[st$is_anchor] <- 0
  st$lower[st$is_anchor] <- st$raw[st$is_anchor]
  st$upper[st$is_anchor] <- st$raw[st$is_anchor]

  if (any(st$is_miss)) {
    rel_sd <- .pm_resolve_sd_scale(
      st$gap_pos,
      opt$sd_scale,
      is_ssm = FALSE,
      method = method
    )
    st$sd_log[st$is_miss] <- rel_sd[st$is_miss]
    has_sd <- st$is_miss & is.finite(st$sd_log) & st$val_est > 0
    st$lower[has_sd] <- st$val_est[has_sd] * exp(-z * st$sd_log[has_sd])
    st$upper[has_sd] <- st$val_est[has_sd] * exp(z * st$sd_log[has_sd])
  }
  st
}

.pm_fill_donor_segment <- function(st, seg_df, opt, z) {
  if (any(st$is_anchor)) {
    anc <- st$is_anchor
    st$val_est[anc] <- st$raw[anc]
    st$val_out[anc] <- st$raw[anc]
    st$sd_log[anc] <- 0
    st$lower[anc] <- st$raw[anc]
    st$upper[anc] <- st$raw[anc]
  }

  filled_mask <- st$is_miss &
    seg_df$..dnr_status == "imputed" &
    is.finite(seg_df$..dnr_val)
  if (!any(filled_mask)) {
    return(st)
  }

  st$val_est[filled_mask] <- seg_df$..dnr_val[filled_mask]
  dnr_sd <- seg_df$..dnr_sd
  has_prob_sd <- filled_mask & is.finite(dnr_sd) & dnr_sd > 0
  if (any(has_prob_sd)) {
    sc <- .pm_resolve_sd_scale(
      st$gap_pos,
      opt$sd_scale,
      is_ssm = TRUE,
      method = "donor_share"
    )
    st$sd_log[has_prob_sd] <- dnr_sd[has_prob_sd] * sc[has_prob_sd]
  }
  no_prob_sd <- filled_mask & !has_prob_sd
  if (any(no_prob_sd)) {
    rel_sd <- .pm_resolve_sd_scale(
      st$gap_pos,
      opt$sd_scale,
      is_ssm = FALSE,
      method = "donor_share"
    )
    st$sd_log[no_prob_sd] <- ifelse(
      is.finite(rel_sd[no_prob_sd]),
      rel_sd[no_prob_sd],
      dnr_sd[no_prob_sd]
    )
  }
  ok_ci <- filled_mask &
    is.finite(st$sd_log) &
    st$sd_log > 0 &
    st$val_est > 0
  st$lower[ok_ci] <- st$val_est[ok_ci] * exp(-z * st$sd_log[ok_ci])
  st$upper[ok_ci] <- st$val_est[ok_ci] * exp(z * st$sd_log[ok_ci])

  .pm_apply_horizon_caps(st, filled_mask, opt)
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

  extra_q <- NULL
  if (identical(method, "ssm_proxy") && !is.null(opt$proxy_sd_col)) {
    extra_q <- .pm_proxy_sd_to_q(grid_years, yrs, seg_df$..proxy_sd)
  }

  rts <- .pm_rts_local_level(
    y_grid = y_grid,
    r_grid = r_grid,
    drift = drift,
    drift_sd_factor = opt$drift_sd_factor,
    active_drift = active_drift,
    extra_q = extra_q
  )
  r_med <- .irp_fast_median(r_grid[is.finite(r_grid)])

  list(
    mean = rts$mean[row_pos],
    sd_latent = rts$sd_latent[row_pos],
    r_med = r_med
  )
}

.pm_empty_impute_output <- function(data, val_nm) {
  out <- .panel_as_tibble(data)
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

.pm_check_nonneg_col <- function(col_nm, data, opt_nm) {
  if (is.null(col_nm) || nrow(data) == 0L) {
    return(invisible(TRUE))
  }
  v <- as.numeric(data[[col_nm]])
  bad <- is.nan(v) | (!is.na(v) & (!is.finite(v) | v < 0))
  if (any(bad)) {
    cli::cli_abort(
      paste0(
        "Column {.val {col_nm}} from {.code options${opt_nm}} ",
        "must be finite and non-negative."
      )
    )
  }
  invisible(TRUE)
}

.pm_proxy_sd_to_q <- function(grid_years, yrs, seg_proxy_sd) {
  tt <- length(grid_years)
  if (tt < 2L) {
    return(numeric(tt))
  }
  ok <- is.finite(seg_proxy_sd) & seg_proxy_sd >= 0
  if (!any(ok)) {
    return(numeric(tt))
  }
  if (length(yrs) == tt && all(ok) && all(yrs == grid_years)) {
    sd_grid <- seg_proxy_sd
  } else if (sum(ok) == 1L) {
    sd_grid <- rep(seg_proxy_sd[ok][[1L]], tt)
  } else {
    sd_grid <- stats::approx(
      x = yrs[ok],
      y = seg_proxy_sd[ok],
      xout = grid_years,
      rule = 2
    )$y
  }
  step_sd <- c(0, 0.5 * (sd_grid[-tt] + sd_grid[-1L]))
  step_sd^2
}

.irp_fast_median <- function(x) {
  m <- length(x)
  if (m == 0L) {
    return(NA_real_)
  }
  if (m == 1L) {
    return(as.numeric(x[[1L]]))
  }
  if (m == 2L) {
    return(0.5 * (x[[1L]] + x[[2L]]))
  }
  mid <- (m + 1L) %/% 2L
  if ((m %% 2L) == 1L) {
    sort.int(x, partial = mid)[[mid]]
  } else {
    s <- sort.int(x, partial = c(mid, mid + 1L))
    0.5 * (s[[mid]] + s[[mid + 1L]])
  }
}

.irp_pm_solve_seg <- function(
  seg_df,
  method,
  opt,
  peer_index,
  z,
  is_prob,
  is_donor
) {
  st <- .pm_init_segment_state(seg_df)
  if (identical(method, "leave_open")) {
    if (any(st$is_anchor)) {
      anc <- st$is_anchor
      st$val_est[anc] <- st$raw[anc]
      st$val_out[anc] <- st$raw[anc]
      st$sd_log[anc] <- 0
      st$lower[anc] <- st$raw[anc]
      st$upper[anc] <- st$raw[anc]
    }
    return(st)
  }
  if (is_donor) {
    return(.pm_fill_donor_segment(st, seg_df, opt, z))
  }
  if (!any(st$is_anchor)) {
    return(st)
  }
  if (!any(st$is_miss) && !opt$denoise_observed) {
    anc <- st$is_anchor
    st$val_est[anc] <- st$raw[anc]
    st$val_out[anc] <- st$raw[anc]
    if (is_prob) {
      st$sd_log[anc] <- st$obs_sd[anc]
      st$lower[anc] <- st$raw[anc] * exp(-z * st$sd_log[anc])
      st$upper[anc] <- st$raw[anc] * exp(z * st$sd_log[anc])
    } else {
      st$sd_log[anc] <- 0
      st$lower[anc] <- st$raw[anc]
      st$upper[anc] <- st$raw[anc]
    }
    return(st)
  }
  if (is_prob) {
    st <- .pm_fill_prob_segment(st, seg_df, method, opt, peer_index, z)
  } else {
    st <- .pm_fill_det_segment(st, method, opt, z)
  }
  .pm_apply_horizon_caps(st, st$is_miss, opt)
}

.irp_pm_run_segments <- function(work, val_nm, method, opt, peer_index) {
  n <- work$n
  if (!is.null(work$..seg_grp)) {
    grp <- work$..seg_grp
    run_starts <- if (n == 1L) 1L else c(1L, which(grp[-1L] != grp[-n]) + 1L)
    run_ends <- c(run_starts[-1L] - 1L, n)
    is_contig <- TRUE
    n_seg <- length(run_starts)
    idx_list <- NULL
  } else {
    sk <- work$..seg_key
    run_starts <- if (n == 1L) {
      1L
    } else {
      which(c(TRUE, !.pm_vec_same(sk[-1L], sk[-n])))
    }
    run_keys <- sk[run_starts]
    is_contig <- !anyDuplicated(run_keys)

    if (is_contig) {
      run_ends <- c(run_starts[-1L] - 1L, n)
      n_seg <- length(run_starts)
      idx_list <- NULL
    } else {
      sk_grp <- match(sk, unique(sk))
      idx_list <- unname(split(seq_len(n), sk_grp))
      n_seg <- length(idx_list)
    }
  }

  z <- stats::qnorm(0.5 + opt$level / 2)
  is_prob <- method %in% c("ssm_peer", "ssm_local", "ssm_proxy", "kalman_llt")
  is_proxy <- identical(method, "ssm_proxy")
  is_donor <- identical(method, "donor_share")
  has_pbeta <- is_proxy && !is.null(work$..proxy_beta)
  has_psd <- is_proxy && !is.null(work$..proxy_sd)

  yr_all <- work$..year
  raw_all <- work$..val_raw
  kind_all <- work$..kind
  sd_all <- work$..obs_sd
  peer_all <- work$..peer_id
  ser_all <- work$..series_id
  prx_all <- work$..proxy
  pb_all <- work$..proxy_beta
  psd_all <- work$..proxy_sd
  dv_all <- work$..dnr_val
  ds_all <- work$..dnr_sd
  dst_all <- work$..dnr_status

  val_out <- raw_all
  val_est <- rep(NA_real_, n)
  status_out <- rep("unfilled", n)
  sd_log_out <- rep(NA_real_, n)
  lower_out <- rep(NA_real_, n)
  upper_out <- rep(NA_real_, n)
  dist_out <- rep(NA_integer_, n)
  gap_pos_out <- rep("unanchored", n)

  for (i in seq_len(n_seg)) {
    idx <- if (is_contig) {
      seq.int(run_starts[[i]], run_ends[[i]])
    } else {
      idx_list[[i]]
    }
    seg_df <- list(
      ..row_ord = idx,
      ..year = yr_all[idx],
      ..val_raw = raw_all[idx],
      ..kind = kind_all[idx],
      ..obs_sd = sd_all[idx],
      ..peer_id = if (is.null(peer_all)) "__none__" else peer_all[[idx[[1L]]]],
      ..series_id = if (is.null(ser_all)) "" else ser_all[[idx[[1L]]]]
    )
    if (is_proxy) {
      seg_df$..proxy <- prx_all[idx]
      if (has_pbeta) {
        seg_df$..proxy_beta <- pb_all[idx]
      }
      if (has_psd) {
        seg_df$..proxy_sd <- psd_all[idx]
      }
    } else if (is_donor) {
      seg_df$..dnr_val <- dv_all[idx]
      seg_df$..dnr_sd <- ds_all[idx]
      seg_df$..dnr_status <- dst_all[idx]
    }

    st <- .irp_pm_solve_seg(
      seg_df,
      method,
      opt,
      peer_index,
      z,
      is_prob,
      is_donor
    )
    val_out[idx] <- st$val_out
    val_est[idx] <- st$val_est
    status_out[idx] <- st$status
    sd_log_out[idx] <- st$sd_log
    lower_out[idx] <- st$lower
    upper_out[idx] <- st$upper
    dist_out[idx] <- as.integer(st$dist)
    gap_pos_out[idx] <- st$gap_pos
  }

  out <- work$sorted
  out[[val_nm]] <- val_out
  out$value_raw <- raw_all
  out$value_estimate <- val_est
  out$status <- status_out
  out$method <- rep(method, n)
  out$sd_log <- sd_log_out
  out$lower <- lower_out
  out$upper <- upper_out
  out$distance <- dist_out
  out$gap_position <- gap_pos_out
  out
}
