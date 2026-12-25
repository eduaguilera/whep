#' Disaggregate and benchmark panel series against historical censuses
#'
#' @description
#' Temporally disaggregates and benchmarks annual indicator series against
#' sparse point-in-time historical censuses (for example decennial census
#' years) or multi-year period-aggregate benchmarks (for example 5-year
#' averages or totals) on native `polity_code` panels. Uses a unified linear
#' constraint formulation \eqn{C \hat{y} = b} across three dependency-free
#' methods (requiring no packages beyond base R and `Matrix`):
#' - `"denton_proportional"` (default): first-difference proportional
#'   Denton-Cholette benchmarking (Cholette 1984; Dagum & Cholette 2006),
#'   minimizing \eqn{\sum_{i=1}^{T-1} w_i (\hat{y}_{i+1} / x_{i+1} -
#'   \hat{y}_i / x_i)^2} subject to \eqn{C \hat{y} = b} with
#'   \eqn{w_i = 1 / (t_{i+1} - t_i)}. Requires strictly positive indicators
#'   \eqn{x_t > 0}.
#' - `"denton_additive"`: first-difference additive Denton-Cholette
#'   benchmarking, minimizing \eqn{\sum_{i=1}^{T-1} w_i ((\hat{y}_{i+1} -
#'   x_{i+1}) - (\hat{y}_i - x_i))^2} subject to \eqn{C \hat{y} = b}. Handles
#'   zero and signed indicators cleanly.
#' - `"chow_lin"`: exact pure-R Chow-Lin (1971) generalized least squares
#'   temporal disaggregation with AR(1) residual covariance
#'   \eqn{V_{ij}(\rho) = \rho^{|t_i - t_j|}} estimated by profile maximum
#'   log-likelihood over \eqn{\rho \in [0, 0.99)} (or a fixed `options$rho`),
#'   computing the exact BLUE
#'   \eqn{\hat{y} = X \hat{\beta} + V C^\top (C V C^\top)^{-1}
#'   (b - C X \hat{\beta})}.
#'
#' Raw input columns are never modified (observed-data fidelity). Groups with
#' zero benchmarks return `NA_real_` in `value_disagg` rather than fabricating
#' unanchored estimates.
#'
#' @param data A data frame or tibble containing one observation per
#'   `(.by, time_col)` key with a finite numeric indicator column.
#' @param indicator_col Unquoted or string name of the annual numeric
#'   indicator series column \eqn{x_t}.
#' @param benchmark_col Optional unquoted or string name of a sparse numeric
#'   column in `data` holding point-in-time census observations (with `NA` in
#'   non-benchmark years). At least one of `benchmark_col` or `benchmarks`
#'   must be supplied. Default: `NULL`.
#' @param time_col Unquoted or string name of the integer-valued year column.
#'   Default: `year`.
#' @param .by Optional character vector of grouping columns identifying
#'   independent time series (for example `c("polity_code", "item_prod_code")`).
#'   Default: `NULL`.
#' @param method Character scalar naming the disaggregation method. One of
#'   `"denton_proportional"` (default), `"denton_additive"`, or `"chow_lin"`.
#' @param benchmarks Optional data frame of point or multi-year period
#'   benchmarks containing `.by` columns (if any), `start_year` and `end_year`
#'   (or `time_col` for single-year benchmarks), and `benchmark` (column names
#'   configurable via `options`). Disjoint point benchmarks from
#'   `benchmark_col` and period benchmarks from `benchmarks` may be combined;
#'   overlapping intervals abort with class `"whep_disagg_overlap"`.
#'   Default: `NULL`.
#' @param conversion Aggregation rule mapping annual estimates to each
#'   multi-year benchmark period in `benchmarks`. One of `"sum"` (default),
#'   `"average"`, `"last"`, or `"first"`. Ignored for single-year benchmarks
#'   where all four rules coincide.
#' @param options Named list of optional settings:
#'   - `start_col`: Start-year column name in `benchmarks`. Default:
#'     `"start_year"`.
#'   - `end_col`: End-year column name in `benchmarks`. Default: `"end_year"`.
#'   - `benchmark_value_col`: Benchmark value column name in `benchmarks`.
#'     Default: `"benchmark"`.
#'   - `conversion_col`: Optional character column name in `benchmarks`
#'     supplying per-period conversion rules overriding `conversion`.
#'     Default: `NULL`.
#'   - `include_intercept`: Logical; whether `method = "chow_lin"` includes an
#'     intercept in the GLS regression design matrix. Default: `TRUE`.
#'   - `rho`: For `method = "chow_lin"`, either `"maxlog"` (default; profile
#'     maximum log-likelihood over `[0, 0.99)`) or a fixed numeric scalar in
#'     `[0, 0.99)`.
#'   - `tol`: Positive numeric conservation verification tolerance asserting
#'     `max(abs(C %*% hat_y - b)) <= tol`. Default: `1e-9`.
#'
#' @return An ungrouped tibble sorted by `c(.by, time_col)` preserving all
#'   input columns unmodified, plus:
#'   - `value_disagg`: Numeric disaggregated / benchmarked annual values
#'     (`NA_real_` for groups with zero benchmarks).
#'   - `method_disagg`: Character scalar recording the chosen `method`.
#'   - `is_benchmark`: Logical indicator marking rows that participate in an
#'     active benchmark constraint (`C_{k, j} != 0`).
#'   - `benchmark_id`: Integer index (`1L..K`) identifying the chronological
#'     benchmark constraint within each `.by` group (`NA_integer_` for
#'     unconstrained rows).
#'   - `disagg_residual`: Numeric constraint residual `(C %*% hat_y - b)_k` on
#'     constrained rows (`NA_real_` on unconstrained rows).
#'
#' @references
#' Cholette, P. A. (1984). Adjusting sub-annual series to yearly benchmarks.
#' *Survey Methodology*, 10(1), 35-49.
#'
#' Chow, G. C., & Lin, A. (1971). Best linear unbiased interpolation,
#' distribution, and extrapolation of time series by related series.
#' *The Review of Economics and Statistics*, 53(4), 372-375.
#' \doi{10.2307/1928739}
#'
#' Dagum, E. B., & Cholette, P. A. (2006). *Benchmarking, Temporal
#' Distribution, and Reconciliation Methods for Time Series*. Springer.
#' \doi{10.1007/0-387-35439-5}
#'
#' Denton, F. T. (1971). Adjustment of monthly or quarterly series to annual
#' totals: An approach based on quadratic minimization. *Journal of the
#' American Statistical Association*, 66(333), 99-102.
#' \doi{10.1080/01621459.1971.10482227}
#'
#' @export
#'
#' @examples
#' # Point-in-time census benchmarking with proportional Denton-Cholette
#' yrs <- 1890L:1900L
#' panel <- tibble::tibble(
#'   polity_code = rep("ESP-1874-1931", length(yrs)),
#'   year = yrs,
#'   indicator = c(100, 108, 104, 112, 118, 115, 122, 128, 125, 134, 140),
#'   census = c(120, NA, NA, NA, NA, 150, NA, NA, NA, NA, 196)
#' )
#' disaggregate_benchmark_series(
#'   panel,
#'   indicator_col = indicator,
#'   benchmark_col = census,
#'   .by = "polity_code",
#'   method = "denton_proportional"
#' )
#'
#' # Multi-year 5-year average benchmarking with Chow-Lin
#' period_bm <- tibble::tribble(
#'   ~polity_code,    ~start_year, ~end_year, ~benchmark,
#'   "ESP-1874-1931", 1890L,       1894L,     130,
#'   "ESP-1874-1931", 1896L,       1900L,     165
#' )
#' disaggregate_benchmark_series(
#'   panel,
#'   indicator_col = indicator,
#'   benchmarks = period_bm,
#'   .by = "polity_code",
#'   method = "chow_lin",
#'   conversion = "average"
#' )
disaggregate_benchmark_series <- function(
  data,
  indicator_col,
  benchmark_col = NULL,
  time_col = year,
  .by = NULL,
  method = c("denton_proportional", "denton_additive", "chow_lin"),
  benchmarks = NULL,
  conversion = c("sum", "average", "last", "first"),
  options = list()
) {
  method <- rlang::arg_match(method)
  conversion <- rlang::arg_match(conversion)

  ind_nm <- .panel_resolve_col(rlang::enquo(indicator_col), "indicator_col")
  bm_nm <- .disagg_resolve_opt_col(rlang::enquo(benchmark_col))
  time_nm <- .panel_resolve_col(rlang::enquo(time_col), "time_col")
  opt <- .disagg_parse_options(options)

  .disagg_validate_data(
    data = data,
    ind_nm = ind_nm,
    bm_nm = bm_nm,
    time_nm = time_nm,
    .by = .by,
    method = method,
    benchmarks = benchmarks
  )
  tbl_bm <- .disagg_prepare_benchmarks(
    benchmarks = benchmarks,
    .by = .by,
    time_nm = time_nm,
    conversion = conversion,
    opt = opt
  )

  if (nrow(data) == 0L) {
    return(.disagg_empty_output(data))
  }

  sort_cols <- c(.by, time_nm)
  sorted <- dplyr::arrange(
    .panel_as_tibble(data),
    dplyr::across(dplyr::all_of(sort_cols))
  )
  grp_keys <- .panel_make_key(sorted, .by)
  n <- nrow(sorted)
  grp_id <- data.table::rleid(grp_keys)
  slices <- unname(split(seq_len(n), grp_id))

  time_all <- as.integer(sorted[[time_nm]])
  ind_all <- as.numeric(sorted[[ind_nm]])
  bm_all <- if (is.null(bm_nm)) {
    rep(NA_real_, n)
  } else {
    as.numeric(sorted[[bm_nm]])
  }

  bm_by_grp <- if (nrow(tbl_bm) == 0L) {
    list()
  } else {
    split(tbl_bm, tbl_bm[["..group_key"]])
  }

  val_out <- rep(NA_real_, n)
  is_bm_out <- rep(FALSE, n)
  bm_id_out <- rep(NA_integer_, n)
  resid_out <- rep(NA_real_, n)

  for (idx in slices) {
    g_key <- grp_keys[[idx[[1L]]]]
    g_bm <- .disagg_collect_group_bm(
      yrs = time_all[idx],
      bm_vec = bm_all[idx],
      tbl_bm = bm_by_grp[[g_key]],
      grp_key = g_key
    )
    if (nrow(g_bm) == 0L) {
      next
    }
    solved <- .disagg_solve_group(
      yrs = time_all[idx],
      ind_vec = ind_all[idx],
      grp_bm = g_bm,
      grp_key = g_key,
      method = method,
      opt = opt
    )
    val_out[idx] <- solved$value_disagg
    is_bm_out[idx] <- solved$is_benchmark
    bm_id_out[idx] <- solved$benchmark_id
    resid_out[idx] <- solved$disagg_residual
  }

  sorted[["value_disagg"]] <- val_out
  sorted[["method_disagg"]] <- rep(method, n)
  sorted[["is_benchmark"]] <- is_bm_out
  sorted[["benchmark_id"]] <- bm_id_out
  sorted[["disagg_residual"]] <- resid_out
  tibble::as_tibble(sorted)
}

# Private helpers --------------------------------------------------------------

.disagg_resolve_opt_col <- function(quo) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) {
    return(NULL)
  }
  rlang::as_name(quo)
}

.disagg_parse_options <- function(options) {
  defaults <- list(
    start_col = "start_year",
    end_col = "end_year",
    benchmark_value_col = "benchmark",
    conversion_col = NULL,
    include_intercept = TRUE,
    rho = "maxlog",
    tol = 1e-9
  )
  opt <- .panel_merge_options(options, defaults)

  for (nm in c("start_col", "end_col", "benchmark_value_col")) {
    if (!rlang::is_string(opt[[nm]]) || !nzchar(opt[[nm]])) {
      cli::cli_abort("{.code options${nm}} must be a non-empty string.")
    }
  }
  if (
    !is.null(opt$conversion_col) &&
      (!rlang::is_string(opt$conversion_col) || !nzchar(opt$conversion_col))
  ) {
    cli::cli_abort(
      "{.code options$conversion_col} must be `NULL` or a non-empty string."
    )
  }
  if (!rlang::is_bool(opt$include_intercept)) {
    cli::cli_abort("{.code options$include_intercept} must be TRUE or FALSE.")
  }
  .disagg_validate_rho(opt$rho)
  .panel_check_scalar_num(opt$tol, "options$tol", low = 0, open = TRUE)
  opt
}

.disagg_validate_rho <- function(rho) {
  if (is.character(rho)) {
    if (length(rho) != 1L || !identical(rho, "maxlog")) {
      cli::cli_abort(
        "{.code options$rho} must be {.val maxlog} or a scalar in [0, 0.99)."
      )
    }
    return(invisible(TRUE))
  }
  if (
    !is.numeric(rho) ||
      length(rho) != 1L ||
      !is.finite(rho) ||
      rho < 0 ||
      rho >= 0.99
  ) {
    cli::cli_abort(
      "{.code options$rho} must be {.val maxlog} or a scalar in [0, 0.99)."
    )
  }
  invisible(TRUE)
}

.disagg_validate_data <- function(
  data,
  ind_nm,
  bm_nm,
  time_nm,
  .by,
  method,
  benchmarks
) {
  if (is.null(bm_nm) && is.null(benchmarks)) {
    cli::cli_abort(
      paste0(
        "Supply at least one of {.arg benchmark_col} or ",
        "{.arg benchmarks}."
      ),
      class = "whep_disagg_missing_benchmarks"
    )
  }

  .panel_validate_keys(data, ind_nm, time_nm, .by, arg_name = "data")

  if (!is.null(bm_nm)) {
    if (!rlang::has_name(data, bm_nm)) {
      cli::cli_abort(
        "Column {.val {bm_nm}} not found in {.arg data}.",
        class = "whep_disagg_invalid_benchmark"
      )
    }
    if (nrow(data) > 0L) {
      bm_vec <- data[[bm_nm]]
      if (!is.numeric(bm_vec) && !all(is.na(bm_vec))) {
        cli::cli_abort(
          "Column {.val {bm_nm}} in {.arg data} must be numeric.",
          class = "whep_disagg_invalid_benchmark"
        )
      }
      if (any(is.infinite(bm_vec) | is.nan(bm_vec))) {
        cli::cli_abort(
          "Column {.val {bm_nm}} in {.arg data} must not contain Inf or NaN.",
          class = "whep_disagg_invalid_benchmark"
        )
      }
    }
  }

  if (nrow(data) == 0L) {
    return(invisible(TRUE))
  }

  ind_vec <- as.numeric(data[[ind_nm]])
  if (any(!is.finite(ind_vec))) {
    cli::cli_abort(
      paste0(
        "Indicator column {.val {ind_nm}} contains missing or non-finite ",
        "values."
      ),
      class = "whep_disagg_invalid_indicator"
    )
  }
  if (identical(method, "denton_proportional") && any(ind_vec <= 0)) {
    cli::cli_abort(
      c(
        paste0(
          "Method {.val denton_proportional} requires strictly positive ",
          "values in {.val {ind_nm}}."
        ),
        "i" = paste0(
          "Use {.val denton_additive} or {.val chow_lin} for zero or ",
          "negative indicators."
        )
      ),
      class = "whep_disagg_nonpositive_indicator"
    )
  }
  invisible(TRUE)
}

.disagg_prepare_benchmarks <- function(
  benchmarks,
  .by,
  time_nm,
  conversion,
  opt
) {
  empty_bm <- tibble::tibble(
    ..group_key = character(0),
    ..start = integer(0),
    ..end = integer(0),
    ..value = numeric(0),
    ..conv = character(0)
  )
  if (is.null(benchmarks)) {
    return(empty_bm)
  }
  if (!is.data.frame(benchmarks)) {
    cli::cli_abort(
      "{.arg benchmarks} must be `NULL` or a data frame.",
      class = "whep_disagg_invalid_benchmark"
    )
  }

  bm_tbl <- .panel_as_tibble(benchmarks)
  req_by <- if (is.null(.by)) character(0) else .by
  miss_by <- setdiff(req_by, names(bm_tbl))
  if (length(miss_by) > 0L) {
    cli::cli_abort(
      paste0(
        "Column{?s} {.val {miss_by}} from {.arg .by} missing in ",
        "{.arg benchmarks}."
      ),
      class = "whep_disagg_invalid_benchmark"
    )
  }
  val_col <- opt$benchmark_value_col
  if (!rlang::has_name(bm_tbl, val_col)) {
    cli::cli_abort(
      "Benchmark value column {.val {val_col}} missing in {.arg benchmarks}.",
      class = "whep_disagg_invalid_benchmark"
    )
  }

  has_start <- rlang::has_name(bm_tbl, opt$start_col)
  has_end <- rlang::has_name(bm_tbl, opt$end_col)
  has_time <- rlang::has_name(bm_tbl, time_nm)

  if (has_start && has_end) {
    start_nm <- opt$start_col
    end_nm <- opt$end_col
  } else if (!has_start && !has_end && has_time) {
    start_nm <- time_nm
    end_nm <- time_nm
  } else {
    cli::cli_abort(
      paste0(
        "{.arg benchmarks} must supply both {.val {opt$start_col}} and ",
        "{.val {opt$end_col}} (or {.val {time_nm}} for single-year points)."
      ),
      class = "whep_disagg_invalid_benchmark"
    )
  }

  conv_vec <- .disagg_resolve_bm_conv(bm_tbl, conversion, opt$conversion_col)
  if (nrow(bm_tbl) == 0L) {
    return(empty_bm)
  }

  start_vec <- .disagg_check_int_col(bm_tbl[[start_nm]], start_nm)
  end_vec <- .disagg_check_int_col(bm_tbl[[end_nm]], end_nm)
  if (any(start_vec > end_vec)) {
    cli::cli_abort(
      "Found benchmark period with {.val {start_nm}} > {.val {end_nm}}.",
      class = "whep_disagg_invalid_benchmark"
    )
  }

  val_vec <- bm_tbl[[val_col]]
  if (!is.numeric(val_vec) || any(!is.finite(val_vec))) {
    cli::cli_abort(
      "Benchmark values in {.val {val_col}} must be finite numeric.",
      class = "whep_disagg_invalid_benchmark"
    )
  }

  tibble::tibble(
    ..group_key = .panel_make_key(bm_tbl, .by),
    ..start = start_vec,
    ..end = end_vec,
    ..value = as.numeric(val_vec),
    ..conv = conv_vec
  )
}

.disagg_resolve_bm_conv <- function(bm_tbl, default_conv, conv_col) {
  if (is.null(conv_col)) {
    return(rep(default_conv, nrow(bm_tbl)))
  }
  if (!rlang::has_name(bm_tbl, conv_col)) {
    cli::cli_abort(
      "Conversion column {.val {conv_col}} missing in {.arg benchmarks}.",
      class = "whep_disagg_invalid_benchmark"
    )
  }
  if (nrow(bm_tbl) == 0L) {
    return(character(0))
  }
  conv_vals <- as.character(bm_tbl[[conv_col]])
  valid <- c("sum", "average", "last", "first")
  if (anyNA(conv_vals) || any(!(conv_vals %in% valid))) {
    cli::cli_abort(
      paste0(
        "Column {.val {conv_col}} in {.arg benchmarks} must contain only ",
        "{.val {valid}}."
      ),
      class = "whep_disagg_invalid_benchmark"
    )
  }
  conv_vals
}

.disagg_check_int_col <- function(vec, col_nm) {
  if (!is.numeric(vec) || any(!is.finite(vec)) || any(vec != floor(vec))) {
    cli::cli_abort(
      "Column {.val {col_nm}} in {.arg benchmarks} must be finite integer.",
      class = "whep_disagg_invalid_benchmark"
    )
  }
  as.integer(vec)
}

.disagg_empty_output <- function(data) {
  out <- .panel_as_tibble(data)
  out[["value_disagg"]] <- numeric(0)
  out[["method_disagg"]] <- character(0)
  out[["is_benchmark"]] <- logical(0)
  out[["benchmark_id"]] <- integer(0)
  out[["disagg_residual"]] <- numeric(0)
  out
}

.disagg_collect_group_bm <- function(yrs, bm_vec, tbl_bm, grp_key) {
  has_pt <- is.finite(bm_vec)
  pt_tbl <- if (any(has_pt)) {
    tibble::tibble(
      ..start = yrs[has_pt],
      ..end = yrs[has_pt],
      ..value = bm_vec[has_pt],
      ..conv = rep("sum", sum(has_pt))
    )
  } else {
    tibble::tibble(
      ..start = integer(0),
      ..end = integer(0),
      ..value = numeric(0),
      ..conv = character(0)
    )
  }

  per_tbl <- if (is.null(tbl_bm) || nrow(tbl_bm) == 0L) {
    pt_tbl[0L, , drop = FALSE]
  } else {
    tbl_bm[, c("..start", "..end", "..value", "..conv"), drop = FALSE]
  }

  combined <- dplyr::bind_rows(pt_tbl, per_tbl)
  if (nrow(combined) == 0L) {
    return(combined)
  }

  ord <- order(combined[["..start"]], combined[["..end"]])
  combined <- combined[ord, , drop = FALSE]

  n_bm <- nrow(combined)
  if (n_bm >= 2L) {
    starts <- combined[["..start"]]
    ends <- combined[["..end"]]
    if (any(starts[-1L] <= ends[-n_bm])) {
      cli::cli_abort(
        paste0(
          "Overlapping benchmark periods or duplicate benchmark years found ",
          "for group {.val {grp_key}}."
        ),
        class = "whep_disagg_overlap"
      )
    }
  }
  combined
}

.disagg_build_constraints <- function(yrs, grp_bm, grp_key) {
  n_t <- length(yrs)
  n_k <- nrow(grp_bm)

  c_i_list <- vector("list", n_k)
  c_j_list <- vector("list", n_k)
  c_x_list <- vector("list", n_k)
  is_bm <- rep(FALSE, n_t)
  bm_id <- rep(NA_integer_, n_t)

  for (k in seq_len(n_k)) {
    s_yr <- grp_bm[["..start"]][[k]]
    e_yr <- grp_bm[["..end"]][[k]]
    conv_k <- grp_bm[["..conv"]][[k]]

    req_yrs <- seq.int(s_yr, e_yr)
    pos <- match(req_yrs, yrs)
    miss_yrs <- req_yrs[is.na(pos)]
    if (length(miss_yrs) > 0L) {
      cli::cli_abort(
        paste0(
          "Benchmark period [{s_yr}, {e_yr}] for group {.val {grp_key}} is ",
          "missing year{?s} {.val {miss_yrs}} from {.arg data}."
        ),
        class = "whep_disagg_incomplete_period"
      )
    }

    if (conv_k == "sum") {
      act_pos <- pos
      wts <- rep(1, length(pos))
    } else if (conv_k == "average") {
      act_pos <- pos
      wts <- rep(1 / length(pos), length(pos))
    } else if (conv_k == "last") {
      act_pos <- pos[[length(pos)]]
      wts <- 1
    } else {
      act_pos <- pos[[1L]]
      wts <- 1
    }

    c_i_list[[k]] <- rep(k, length(act_pos))
    c_j_list[[k]] <- act_pos
    c_x_list[[k]] <- wts
    is_bm[act_pos] <- TRUE
    bm_id[act_pos] <- k
  }

  c_i <- unlist(c_i_list, use.names = FALSE)
  c_j <- unlist(c_j_list, use.names = FALSE)
  c_x <- unlist(c_x_list, use.names = FALSE)

  c_mat <- Matrix::sparseMatrix(
    i = c_i,
    j = c_j,
    x = c_x,
    dims = c(n_k, n_t),
    repr = "C"
  )

  list(
    c_mat = c_mat,
    c_i = c_i,
    c_j = c_j,
    c_x = c_x,
    b = grp_bm[["..value"]],
    is_bm = is_bm,
    bm_id = bm_id
  )
}

.disagg_solve_group <- function(yrs, ind_vec, grp_bm, grp_key, method, opt) {
  con <- .disagg_build_constraints(yrs, grp_bm, grp_key)

  hat_y <- if (length(yrs) == 1L) {
    rep(con$b[[1L]], 1L)
  } else if (identical(method, "denton_proportional")) {
    .disagg_denton_prop(yrs, ind_vec, con)
  } else if (identical(method, "denton_additive")) {
    .disagg_denton_add(yrs, ind_vec, con)
  } else {
    .disagg_chow_lin(yrs, ind_vec, con, opt)
  }

  bm_resid <- as.numeric(con$c_mat %*% hat_y) - con$b
  max_err <- max(abs(bm_resid))
  if (!is.finite(max_err) || max_err > opt$tol) {
    cli::cli_abort(
      paste0(
        "Benchmark conservation check failed for group {.val {grp_key}} ",
        "(max residual {signif(max_err, 4)} > tolerance {opt$tol})."
      ),
      class = "whep_disagg_conservation_error"
    )
  }

  row_resid <- rep(NA_real_, length(yrs))
  row_resid[con$is_bm] <- bm_resid[con$bm_id[con$is_bm]]

  list(
    value_disagg = hat_y,
    is_benchmark = con$is_bm,
    benchmark_id = con$bm_id,
    disagg_residual = row_resid
  )
}

.disagg_solve_kkt <- function(yrs, c_i, c_j, c_x, rhs) {
  n_t <- length(yrs)
  n_k <- length(rhs)

  if (n_t >= 2L) {
    w <- 1 / diff(as.numeric(yrs))
    diag_q <- c(w, 0) + c(0, w)
    off_idx <- seq_len(n_t - 1L)
    q_i <- c(seq_len(n_t), off_idx, off_idx + 1L)
    q_j <- c(seq_len(n_t), off_idx + 1L, off_idx)
    q_x <- c(diag_q, -w, -w)
  } else {
    q_i <- integer(0)
    q_j <- integer(0)
    q_x <- numeric(0)
  }

  kkt_mat <- Matrix::sparseMatrix(
    i = c(q_i, n_t + c_i, c_j),
    j = c(q_j, c_j, n_t + c_i),
    x = c(q_x, c_x, c_x),
    dims = c(n_t + n_k, n_t + n_k),
    repr = "C"
  )
  full_rhs <- c(rep(0, n_t), rhs)
  as.numeric(Matrix::solve(kkt_mat, full_rhs))[seq_len(n_t)]
}

.disagg_denton_prop <- function(yrs, x, con) {
  cx <- as.numeric(con$c_mat %*% x)
  b_bar <- con$b / cx
  if (length(b_bar) == 1L) {
    return(b_bar[[1L]] * x)
  }
  c_bar_x <- con$c_x * x[con$c_j] / cx[con$c_i]
  z <- .disagg_solve_kkt(yrs, con$c_i, con$c_j, c_bar_x, b_bar)
  x * z
}

.disagg_denton_add <- function(yrs, x, con) {
  rhs <- con$b - as.numeric(con$c_mat %*% x)
  if (length(rhs) == 1L) {
    c1 <- sum(con$c_x)
    return(x + rhs[[1L]] / c1)
  }
  d <- .disagg_solve_kkt(yrs, con$c_i, con$c_j, con$c_x, rhs)
  x + d
}

.disagg_chow_lin <- function(yrs, x, con, opt) {
  c_dense <- as.matrix(con$c_mat)
  design <- .disagg_cl_design(x, c_dense, opt$include_intercept)
  x_mat <- design$x_mat
  x_low <- design$x_low
  b <- con$b
  dist_mat <- abs(outer(yrs, yrs, "-"))

  rho_hat <- .disagg_cl_select_rho(
    rho_opt = opt$rho,
    dist_mat = dist_mat,
    c_dense = c_dense,
    x_low = x_low,
    b = b
  )
  fit <- .disagg_cl_eval(rho_hat, dist_mat, c_dense, x_low, b)
  v0 <- if (rho_hat == 0) diag(nrow(dist_mat)) else rho_hat^dist_mat
  as.numeric(x_mat %*% fit$beta + v0 %*% crossprod(c_dense, fit$alpha))
}

.disagg_cl_design <- function(x, c_dense, include_intercept) {
  n_t <- length(x)
  n_k <- nrow(c_dense)
  scale_x <- max(abs(x))
  x_sc <- if (scale_x > 0) x / scale_x else x
  c_x <- as.numeric(c_dense %*% x_sc)
  c_1 <- as.numeric(c_dense %*% rep(1, n_t))

  if (n_k == 1L) {
    if (abs(c_x[[1L]]) > 1e-12) {
      x_mat <- matrix(x_sc, ncol = 1L)
    } else {
      x_mat <- matrix(1, nrow = n_t, ncol = 1L)
    }
    return(list(x_mat = x_mat, x_low = c_dense %*% x_mat))
  }

  if (include_intercept) {
    x_full <- cbind(1, x_sc)
    x_low_full <- cbind(c_1, c_x)
    if (qr(x_low_full, tol = 1e-10)$rank == 2L) {
      return(list(x_mat = x_full, x_low = x_low_full))
    }
    x_mat <- matrix(1, nrow = n_t, ncol = 1L)
    return(list(x_mat = x_mat, x_low = matrix(c_1, ncol = 1L)))
  }

  if (sum(c_x^2) > 1e-24) {
    x_mat <- matrix(x_sc, ncol = 1L)
    return(list(x_mat = x_mat, x_low = matrix(c_x, ncol = 1L)))
  }
  x_mat <- matrix(1, nrow = n_t, ncol = 1L)
  list(x_mat = x_mat, x_low = matrix(c_1, ncol = 1L))
}

.disagg_cl_eval <- function(rho, dist_mat, c_dense, x_low, b) {
  v0 <- if (rho == 0) diag(nrow(dist_mat)) else rho^dist_mat
  v_low <- c_dense %*% v0 %*% t(c_dense)
  v_low <- 0.5 * (v_low + t(v_low))

  chol_u <- tryCatch(chol(v_low), error = function(e) NULL)
  if (is.null(chol_u)) {
    return(list(loglik = -Inf, beta = NULL, alpha = NULL, ssr = Inf))
  }

  x_tilde <- backsolve(chol_u, x_low, transpose = TRUE)
  b_tilde <- backsolve(chol_u, b, transpose = TRUE)
  qr_x <- qr(x_tilde)
  beta <- as.numeric(qr.coef(qr_x, b_tilde))
  beta[!is.finite(beta)] <- 0

  e_low <- b - as.numeric(x_low %*% beta)
  e_tilde <- backsolve(chol_u, e_low, transpose = TRUE)
  ssr <- sum(e_tilde^2)
  alpha <- as.numeric(backsolve(chol_u, e_tilde))

  n_k <- length(b)
  log_det_half <- sum(log(diag(chol_u)))
  loglik <- if (ssr <= 0) {
    Inf
  } else {
    -0.5 * n_k * log(ssr) - log_det_half
  }

  list(loglik = loglik, beta = beta, alpha = alpha, ssr = ssr)
}

.disagg_cl_select_rho <- function(rho_opt, dist_mat, c_dense, x_low, b) {
  if (is.numeric(rho_opt)) {
    return(rho_opt)
  }
  if (nrow(x_low) <= ncol(x_low)) {
    return(0)
  }
  fit0 <- .disagg_cl_eval(0, dist_mat, c_dense, x_low, b)
  if (fit0$ssr <= 1e-24 * max(1, sum(b^2))) {
    return(0)
  }

  grid <- seq(0, 0.98, by = 0.02)
  ll_vals <- purrr::map_dbl(
    grid,
    function(r) .disagg_cl_eval(r, dist_mat, c_dense, x_low, b)$loglik
  )
  best_idx <- which.max(ll_vals)
  best_rho <- grid[[best_idx]]

  lo <- max(0, best_rho - 0.02)
  hi <- min(0.9899, best_rho + 0.02)
  opt_res <- stats::optimize(
    f = function(r) .disagg_cl_eval(r, dist_mat, c_dense, x_low, b)$loglik,
    interval = c(lo, hi),
    maximum = TRUE
  )
  if (is.finite(opt_res$objective) && opt_res$objective > ll_vals[[best_idx]]) {
    return(opt_res$maximum)
  }
  best_rho
}
