#' Benchmark panel imputation methods via real-data masking
#'
#' @description
#' Evaluates [impute_whep_panel()] methods by masking observed positive blocks
#' under four regimes (`"short_interior"`, `"long_interior"`, `"backcast"`, and
#' `"mnar_trough"`) and scoring point accuracy, bias, log-scale Gaussian CRPS,
#' interval coverage, and empirical horizon caps strictly on masked truth cells.
#'
#' @param data A data frame or tibble containing one observation per
#'   `(.by, time_col)` key.
#' @param value_col Unquoted column name of the numeric quantity to benchmark.
#' @param time_col Unquoted column name of the integer year column.
#'   Default: `year`.
#' @param .by Optional character vector of grouping columns identifying
#'   individual time series (for example `c("polity_code", "item_code")`).
#'   Default: `NULL`.
#' @param methods Character vector of imputation methods to compare. Each entry
#'   must be one of `"ssm_peer"`, `"ssm_local"`, `"ssm_proxy"`, `"kalman_llt"`,
#'   `"monotone_cubic"`, `"donor_share"`, `"interp_log"`, `"interp_linear"`,
#'   `"carry_last"`, or `"leave_open"`. Default:
#'   `c("ssm_local", "interp_log", "carry_last")`.
#' @param options Named list of benchmark options. Recognised entries:
#'   - `scenarios`: Subset of `c("short_interior", "long_interior", "backcast",
#'     "mnar_trough")`. Default: all four.
#'   - `short_len`: Integer mask length for `"short_interior"`. Default: `3L`.
#'   - `long_len`: Integer mask length for `"long_interior"`. Default: `10L`.
#'   - `backcast_len`: Integer mask length for `"backcast"`. Default: `10L`.
#'   - `mnar_len`: Integer mask length for `"mnar_trough"`. Default: `5L`.
#'   - `min_obs`: Minimum observed positive rows required for a series to be
#'     eligible (at least `6L` positive observations must remain unmasked).
#'     Default: `12L`.
#'   - `level`: Nominal interval coverage in `(0, 1)`. Default: `0.90`.
#'   - `tolerance_log`: Positive median absolute log-error threshold used to
#'     compute `horizon_cap`. Default: `0.25`.
#'   - `model_options`: Named list forwarded to `impute_whep_panel()` as
#'     `options`. Default: `list()`.
#'   - `seed`: Optional deterministic seed, scoped with
#'     [withr::with_preserve_seed()] so the caller's `.Random.seed` is
#'     preserved. Default: `NULL`.
#'   - `max_series`: Optional positive integer cap to subsample eligible series
#'     per scenario. Default: `NULL`.
#'
#' @return A list of class `"whep_panel_benchmark"` containing four tibbles:
#'   - `summary`: Per-`(scenario, method)` accuracy, bias, CRPS, coverage, and
#'     interval width metrics, sorted by `(scenario, mean_mae_log)`.
#'   - `by_distance`: Per-`(scenario, method, distance)` error and coverage
#'     profiles with `within_tolerance`.
#'   - `horizon_caps`: Per-`(scenario, method)` maximum consecutive distance
#'     staying within `tolerance_log`.
#'   - `cell_errors`: Masked-cell errors and intervals consumed by
#'     [calibrate_panel_sd()].
#'
#' @export
#'
#' @examples
#' yrs <- 2001:2020
#' t_idx <- seq_along(yrs) - 1L
#' panel <- tibble::tibble(
#'   polity_code = rep(c("A", "B", "C", "D"), each = length(yrs)),
#'   year = rep(yrs, times = 4L),
#'   value = c(
#'     100 * exp(0.04 * t_idx),
#'     150 * exp(0.03 * t_idx),
#'     80 * exp(0.05 * t_idx),
#'     120 * exp(0.02 * t_idx)
#'   )
#' )
#' bench <- benchmark_panel_model(
#'   panel,
#'   value,
#'   .by = "polity_code",
#'   methods = c("ssm_local", "interp_log", "carry_last"),
#'   options = list(scenarios = c("short_interior", "backcast"), seed = 1L)
#' )
#' bench$summary
benchmark_panel_model <- function(
  data,
  value_col,
  time_col = year,
  .by = NULL,
  methods = c("ssm_local", "interp_log", "carry_last"),
  options = list()
) {
  val_nm <- .panel_resolve_col(rlang::enquo(value_col), "value_col")
  time_nm <- .panel_resolve_col(rlang::enquo(time_col), "time_col")

  .panel_validate_keys(data, val_nm, time_nm, .by, arg_name = "data")
  methods <- .bm_validate_methods(methods)
  opt <- .bm_parse_options(options)

  if (is.null(opt$seed)) {
    return(.bm_run_benchmark(data, val_nm, time_nm, .by, methods, opt))
  }

  withr::with_preserve_seed({
    set.seed(as.integer(opt$seed))
    .bm_run_benchmark(data, val_nm, time_nm, .by, methods, opt)
  })
}

#' Calibrate panel imputation uncertainty from benchmark errors
#'
#' @description
#' Computes split-conformal empirical uncertainty calibration factors from a
#' `"whep_panel_benchmark"` object returned by [benchmark_panel_model()]. For
#' probabilistic methods (finite positive `sd_log`), estimates per-`(method,
#' gap_position)` multiplicative `scale_factor` values clamped to `[0.5, 4.0]`.
#' For deterministic methods (`sd_log` is `NA`), estimates empirical `rel_sd`
#' values so they can also receive calibrated intervals via
#' `impute_whep_panel(..., options = list(sd_scale = cal_tbl))`.
#'
#' @param benchmark A `"whep_panel_benchmark"` object produced by
#'   [benchmark_panel_model()].
#' @param level Nominal coverage level in `(0, 1)`. Default: `0.90`.
#' @param min_cells Minimum masked cells required per `(method, gap_position)`
#'   group to estimate a calibration factor; smaller groups fall back to
#'   `scale_factor = 1.0` (probabilistic) or `rel_sd = NA_real_`
#'   (deterministic). Default: `10L`.
#'
#' @return A tibble with columns `method`, `gap_position`, `n_cells`,
#'   `scale_factor`, `rel_sd`, `raw_coverage`, and `calibrated_coverage`.
#'
#' @export
#'
#' @examples
#' yrs <- 2001:2020
#' t_idx <- seq_along(yrs) - 1L
#' panel <- tibble::tibble(
#'   polity_code = rep(c("A", "B", "C", "D"), each = length(yrs)),
#'   year = rep(yrs, times = 4L),
#'   value = c(
#'     100 * exp(0.04 * t_idx),
#'     150 * exp(0.03 * t_idx),
#'     80 * exp(0.05 * t_idx),
#'     120 * exp(0.02 * t_idx)
#'   )
#' )
#' bench <- benchmark_panel_model(
#'   panel,
#'   value,
#'   .by = "polity_code",
#'   methods = c("ssm_local", "interp_log"),
#'   options = list(scenarios = "short_interior")
#' )
#' calibrate_panel_sd(bench, level = 0.90, min_cells = 5L)
calibrate_panel_sd <- function(benchmark, level = 0.90, min_cells = 10L) {
  if (
    !inherits(benchmark, "whep_panel_benchmark") ||
      !is.list(benchmark) ||
      !is.data.frame(benchmark$cell_errors)
  ) {
    cli::cli_abort(
      "{.arg benchmark} must be a {.cls whep_panel_benchmark} object."
    )
  }
  .panel_check_scalar_num(level, "level", low = 0, high = 1, open = TRUE)
  min_cells <- .bm_check_pos_int(min_cells, "min_cells")

  cells <- benchmark$cell_errors
  req_cols <- c("method", "gap_position", "abs_log_err", "sd_log", "covered")
  miss_cols <- setdiff(req_cols, names(cells))
  if (length(miss_cols) > 0L) {
    cli::cli_abort(
      "Column{?s} {.val {miss_cols}} missing from {.code cell_errors}."
    )
  }

  if (nrow(cells) == 0L) {
    empty <- tibble::tibble(
      method = character(0),
      gap_position = character(0),
      n_cells = integer(0),
      scale_factor = numeric(0),
      rel_sd = numeric(0),
      raw_coverage = numeric(0),
      calibrated_coverage = numeric(0)
    )
    return(whep_carry_access(empty, cells))
  }

  m_vec <- as.character(cells[["method"]])
  gp_vec <- as.character(cells[["gap_position"]])
  err_all <- as.numeric(cells[["abs_log_err"]])
  sd_all <- as.numeric(cells[["sd_log"]])

  ord_idx <- order(m_vec, gp_vec, method = "radix", na.last = TRUE)
  m_ord <- m_vec[ord_idx]
  gp_ord <- gp_vec[ord_idx]
  n_tot <- length(ord_idx)
  chg <- if (n_tot > 1L) {
    c(
      1L,
      which(.bm_vec_changed(m_ord) | .bm_vec_changed(gp_ord)) + 1L
    )
  } else {
    1L
  }
  ends <- c(chg[-1L] - 1L, n_tot)
  n_grp <- length(chg)
  z_nom <- stats::qnorm(0.5 + level / 2)

  n_cells_v <- integer(n_grp)
  scale_v <- rep(NA_real_, n_grp)
  rel_sd_v <- rep(NA_real_, n_grp)
  raw_cov_v <- rep(NA_real_, n_grp)
  cal_cov_v <- rep(NA_real_, n_grp)

  for (i in seq_len(n_grp)) {
    idx <- ord_idx[seq.int(chg[[i]], ends[[i]])]
    res <- .bm_calibrate_vecs(
      err = err_all[idx],
      sd_l = sd_all[idx],
      level = level,
      min_cells = min_cells,
      z_nom = z_nom
    )
    n_cells_v[[i]] <- res$n_cells
    scale_v[[i]] <- res$scale_factor
    rel_sd_v[[i]] <- res$rel_sd
    raw_cov_v[[i]] <- res$raw_coverage
    cal_cov_v[[i]] <- res$calibrated_coverage
  }

  out <- tibble::new_tibble(
    list(
      method = m_ord[chg],
      gap_position = gp_ord[chg],
      n_cells = n_cells_v,
      scale_factor = scale_v,
      rel_sd = rel_sd_v,
      raw_coverage = raw_cov_v,
      calibrated_coverage = cal_cov_v
    ),
    nrow = n_grp
  )
  whep_carry_access(out, cells)
}

.bm_validate_methods <- function(methods) {
  if (!is.character(methods) || length(methods) == 0L || anyNA(methods)) {
    cli::cli_abort("{.arg methods} must be a non-empty character vector.")
  }
  unique(rlang::arg_match(methods, .panel_valid_methods(), multiple = TRUE))
}

.bm_parse_options <- function(options) {
  valid_sc <- c("short_interior", "long_interior", "backcast", "mnar_trough")
  defaults <- list(
    scenarios = valid_sc,
    short_len = 3L,
    long_len = 10L,
    backcast_len = 10L,
    mnar_len = 5L,
    min_obs = 12L,
    level = 0.90,
    tolerance_log = 0.25,
    model_options = list(),
    seed = NULL,
    max_series = NULL
  )
  defaults <- .panel_merge_options(options, defaults)

  sc <- defaults$scenarios
  if (!is.character(sc) || length(sc) == 0L || anyNA(sc)) {
    cli::cli_abort("{.code options$scenarios} must be a non-empty character.")
  }
  defaults$scenarios <- unique(rlang::arg_match(sc, valid_sc, multiple = TRUE))

  defaults$short_len <- .bm_check_pos_int(defaults$short_len, "short_len")
  defaults$long_len <- .bm_check_pos_int(defaults$long_len, "long_len")
  defaults$backcast_len <- .bm_check_pos_int(
    defaults$backcast_len,
    "backcast_len"
  )
  defaults$mnar_len <- .bm_check_pos_int(defaults$mnar_len, "mnar_len")
  defaults$min_obs <- .bm_check_pos_int(defaults$min_obs, "min_obs")

  .panel_check_scalar_num(
    defaults$level,
    "level",
    low = 0,
    high = 1,
    open = TRUE
  )
  .panel_check_scalar_num(
    defaults$tolerance_log,
    "tolerance_log",
    low = 0,
    open = TRUE
  )

  if (!is.list(defaults$model_options)) {
    cli::cli_abort("{.code options$model_options} must be a named list.")
  }
  if (!is.null(defaults$seed)) {
    .panel_check_scalar_num(defaults$seed, "seed")
  }
  if (!is.null(defaults$max_series)) {
    defaults$max_series <- .bm_check_pos_int(defaults$max_series, "max_series")
  }
  defaults
}

.bm_check_pos_int <- function(val, opt_nm) {
  if (
    !is.numeric(val) ||
      length(val) != 1L ||
      !is.finite(val) ||
      val < 1 ||
      val != floor(val)
  ) {
    cli::cli_abort("{.code {opt_nm}} must be a positive integer.")
  }
  as.integer(val)
}

.bm_safe_mean <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  mean(x, na.rm = TRUE)
}

.bm_safe_median <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  stats::median(x, na.rm = TRUE)
}

.bm_safe_rms <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  sqrt(mean(x^2, na.rm = TRUE))
}

.bm_run_benchmark <- function(data, val_nm, time_nm, .by, methods, opt) {
  if (nrow(data) == 0L) {
    return(.bm_empty_benchmark(data, time_nm, .by))
  }

  sort_cols <- c(.by, time_nm)
  ord <- do.call(order, lapply(sort_cols, .panel_col_val, df = data))
  sorted <- .panel_as_tibble(data)[ord, , drop = FALSE]

  series_info <- .bm_prepare_series_info(sorted, val_nm, .by, opt)

  sc_results <- vector("list", length(opt$scenarios))
  for (i in seq_along(opt$scenarios)) {
    sc_results[[i]] <- .bm_run_one_scenario(
      sorted = sorted,
      series_info = series_info,
      scenario = opt$scenarios[[i]],
      val_nm = val_nm,
      time_nm = time_nm,
      .by = .by,
      methods = methods,
      opt = opt
    )
  }

  non_empty <- Filter(Negate(is.null), sc_results)
  if (length(non_empty) == 0L) {
    return(.bm_empty_benchmark(sorted, time_nm, .by))
  }

  scored_dt <- data.table::rbindlist(non_empty)
  if (nrow(scored_dt) == 0L) {
    return(.bm_empty_benchmark(sorted, time_nm, .by))
  }

  summary_tbl <- whep_carry_access(.bm_build_summary(scored_dt), data)
  by_dist_tbl <- whep_carry_access(
    .bm_build_by_distance(scored_dt, opt$tolerance_log),
    data
  )
  horizon_tbl <- whep_carry_access(
    .bm_build_horizon_caps(by_dist_tbl, summary_tbl),
    data
  )

  key_cols <- c(.by, time_nm)
  cell_cols <- c(
    "scenario",
    "method",
    key_cols,
    "gap_position",
    "distance",
    "truth",
    "estimate",
    "sd_log",
    "abs_log_err",
    "std_err",
    "covered"
  )
  cell_errors <- whep_carry_access(
    tibble::new_tibble(
      as.list(scored_dt)[cell_cols],
      nrow = nrow(scored_dt)
    ),
    data
  )

  structure(
    list(
      summary = summary_tbl,
      by_distance = by_dist_tbl,
      horizon_caps = horizon_tbl,
      cell_errors = cell_errors
    ),
    class = "whep_panel_benchmark"
  )
}

.bm_prepare_series_info <- function(sorted, val_nm, .by, opt) {
  n_rows <- nrow(sorted)
  val_vec <- as.numeric(sorted[[val_nm]])
  is_pos <- is.finite(val_vec) & val_vec > 0

  st_col <- opt$model_options$status_col
  if (!is.null(st_col) && rlang::has_name(sorted, st_col)) {
    st_vec <- as.character(sorted[[st_col]])
    excl <- c("not_applicable", "structural_zero", "published_zero")
    is_pos <- is_pos & (is.na(st_vec) | !(st_vec %in% excl))
  }

  log_val <- rep(NA_real_, n_rows)
  log_val[is_pos] <- log(val_vec[is_pos])

  s_id <- .panel_make_key(sorted, .by)
  run_starts <- if (n_rows > 1L) {
    c(1L, which(.bm_vec_changed(s_id)) + 1L)
  } else {
    1L
  }
  contiguous <- anyDuplicated(s_id[run_starts]) == 0L

  peer_by <- opt$model_options$peer_by
  has_peer <- !is.null(peer_by) &&
    is.character(peer_by) &&
    all(peer_by %in% names(sorted))
  peer_id <- if (has_peer) {
    .panel_make_key(sorted, peer_by)
  } else {
    rep("__all__", n_rows)
  }

  if (contiguous) {
    s_ids <- s_id[run_starts]
    n_ser <- length(s_ids)
    s_ends <- c(run_starts[-1L] - 1L, n_rows)
    ser_idx <- rep.int(seq_len(n_ser), s_ends - run_starts + 1L)
    pos_rows <- which(is_pos)
    n_pos <- tabulate(ser_idx[pos_rows], nbins = n_ser)
    pos_ends <- cumsum(n_pos)
    pos_starts <- pos_ends - n_pos + 1L
    series_peer <- peer_id[run_starts]
    names(series_peer) <- s_ids

    return(list(
      contiguous = TRUE,
      series_ids = s_ids,
      series_starts = run_starts,
      series_ends = s_ends,
      pos_rows = pos_rows,
      pos_starts = pos_starts,
      pos_ends = pos_ends,
      n_pos = n_pos,
      series_peer = series_peer,
      val_vec = val_vec,
      log_val = log_val
    ))
  }

  s_ids <- unique(s_id)
  s_rows <- split(seq_len(n_rows), s_id)[s_ids]
  pos_by_series <- lapply(s_rows, function(r_idx) r_idx[is_pos[r_idx]])
  n_pos <- lengths(pos_by_series)
  first_row <- vapply(s_rows, `[`, integer(1L), 1L)
  series_peer <- peer_id[first_row]
  names(series_peer) <- s_ids

  list(
    contiguous = FALSE,
    series_ids = s_ids,
    s_rows = s_rows,
    pos_by_series = pos_by_series,
    n_pos = unname(n_pos),
    series_peer = series_peer,
    val_vec = val_vec,
    log_val = log_val
  )
}

.bm_scenario_len <- function(scenario, opt) {
  switch(
    scenario,
    short_interior = opt$short_len,
    long_interior = opt$long_len,
    backcast = opt$backcast_len,
    mnar_trough = opt$mnar_len
  )
}

.bm_vec_changed <- function(x) {
  n <- length(x)
  if (n <= 1L) {
    return(logical(0L))
  }
  a <- x[-1L]
  b <- x[-n]
  na_a <- is.na(a)
  na_b <- is.na(b)
  (na_a != na_b) | (!na_a & !na_b & a != b)
}

.bm_mask_start_pos <- function(pos_idx, val_vec, scenario, mask_len) {
  n_pos <- length(pos_idx)
  if (identical(scenario, "backcast")) {
    return(1L)
  }
  if (identical(scenario, "mnar_trough")) {
    return(.bm_trough_start(pos_idx, val_vec, mask_len))
  }
  as.integer(floor((n_pos - mask_len) / 2) + 1L)
}

.bm_trough_start <- function(pos_idx, val_vec, mask_len) {
  n_pos <- length(pos_idx)
  vals <- val_vec[pos_idx]
  cs <- c(0, cumsum(vals))
  starts <- seq.int(2L, n_pos - mask_len)
  win_means <- (cs[starts + mask_len] - cs[starts]) / mask_len
  starts[[which.min(win_means)]]
}

.bm_select_mask_rows <- function(pos_idx, val_vec, scenario, mask_len) {
  st_p <- .bm_mask_start_pos(pos_idx, val_vec, scenario, mask_len)
  pos_idx[seq.int(st_p, st_p + mask_len - 1L)]
}

.bm_trough_window <- function(pos_idx, val_vec, mask_len) {
  st_p <- .bm_trough_start(pos_idx, val_vec, mask_len)
  pos_idx[seq.int(st_p, st_p + mask_len - 1L)]
}

.bm_assign_folds <- function(elig_ids, series_peer, max_folds = 5L) {
  n_elig <- length(elig_ids)
  if (n_elig <= 1L) {
    return(list(elig_ids))
  }
  k_folds <- min(as.integer(max_folds), n_elig)
  peers <- series_peer[elig_ids]
  peer_groups <- split(elig_ids, peers)

  fold_map <- integer(n_elig)
  names(fold_map) <- elig_ids
  for (pg in peer_groups) {
    fold_map[pg] <- ((seq_along(pg) - 1L) %% k_folds) + 1L
  }
  unname(split(elig_ids, fold_map))
}

.bm_run_one_scenario <- function(
  sorted,
  series_info,
  scenario,
  val_nm,
  time_nm,
  .by,
  methods,
  opt
) {
  mask_len <- .bm_scenario_len(scenario, opt)
  min_need <- max(opt$min_obs, mask_len + 6L)

  elig_k <- which(series_info$n_pos >= min_need)
  if (length(elig_k) == 0L) {
    return(NULL)
  }

  if (!is.null(opt$max_series) && length(elig_k) > opt$max_series) {
    picked <- sample(seq_along(elig_k), size = opt$max_series)
    elig_k <- elig_k[sort(picked)]
  }

  elig_ids <- series_info$series_ids[elig_k]
  n_elig <- length(elig_k)
  mask_by_series <- vector("list", n_elig)
  names(mask_by_series) <- elig_ids
  scale_by_series <- numeric(n_elig)
  names(scale_by_series) <- elig_ids

  val_vec <- series_info$val_vec
  log_val <- series_info$log_val
  is_contig <- isTRUE(series_info$contiguous)
  if (is_contig) {
    pos_rows <- series_info$pos_rows
    pos_starts <- series_info$pos_starts
    pos_ends <- series_info$pos_ends
  }

  for (idx in seq_len(n_elig)) {
    k <- elig_k[[idx]]
    pos_idx <- if (is_contig) {
      pos_rows[seq.int(pos_starts[[k]], pos_ends[[k]])]
    } else {
      series_info$pos_by_series[[k]]
    }
    st_p <- .bm_mask_start_pos(pos_idx, val_vec, scenario, mask_len)
    m_pos <- seq.int(st_p, st_p + mask_len - 1L)
    mask_by_series[[idx]] <- pos_idx[m_pos]

    y_log_train <- log_val[pos_idx[-m_pos]]
    scale_val <- mean(abs(diff(y_log_train)))
    scale_by_series[[idx]] <- if (is.finite(scale_val) && scale_val > 1e-12) {
      scale_val
    } else {
      NA_real_
    }
  }

  peer_folds <- .bm_assign_folds(elig_ids, series_info$series_peer)
  elig_pos_map <- stats::setNames(elig_k, elig_ids)
  method_res <- vector("list", length(methods))
  for (j in seq_along(methods)) {
    m <- methods[[j]]
    folds <- if (m %in% c("ssm_peer", "donor_share")) {
      peer_folds
    } else {
      list(elig_ids)
    }
    method_res[[j]] <- .bm_eval_method(
      sorted = sorted,
      series_info = series_info,
      elig_pos_map = elig_pos_map,
      folds = folds,
      mask_by_series = mask_by_series,
      scale_by_series = scale_by_series,
      scenario = scenario,
      method = m,
      val_nm = val_nm,
      time_nm = time_nm,
      .by = .by,
      opt = opt
    )
  }

  data.table::rbindlist(method_res)
}

.bm_method_options <- function(model_options, method, level) {
  call_opts <- model_options
  call_opts$level <- level

  sd_sc <- call_opts$sd_scale
  if (is.data.frame(sd_sc) && rlang::has_name(sd_sc, "method")) {
    sub_sc <- sd_sc[sd_sc$method == method, , drop = FALSE]
    if (nrow(sub_sc) > 0L) {
      call_opts$sd_scale <- sub_sc
    }
  }
  call_opts
}

.bm_eval_method <- function(
  sorted,
  series_info,
  elig_pos_map,
  folds,
  mask_by_series,
  scale_by_series,
  scenario,
  method,
  val_nm,
  time_nm,
  .by,
  opt
) {
  call_opts <- .bm_method_options(opt$model_options, method, opt$level)
  val_sym <- rlang::sym(val_nm)
  time_sym <- rlang::sym(time_nm)

  can_subset <- isTRUE(series_info$contiguous) &&
    !is.null(.by) &&
    !(method %in% c("ssm_peer", "donor_share")) &&
    !(identical(method, "ssm_proxy") && !is.null(call_opts$peer_by)) &&
    is.null(call_opts$proxy_sd_col)
  n_total_ser <- length(series_info$series_ids)

  fold_scores <- vector("list", length(folds))
  for (f_idx in seq_along(folds)) {
    f_sids <- folds[[f_idx]]
    m_list <- mask_by_series[f_sids]
    m_lens <- lengths(m_list)
    m_rows <- unlist(m_list, use.names = FALSE)
    s_rep <- rep(f_sids, m_lens)

    if (can_subset && length(f_sids) < n_total_ser) {
      f_k <- unname(elig_pos_map[f_sids])
      starts <- series_info$series_starts[f_k]
      ends <- series_info$series_ends[f_k]
      sub_lens <- ends - starts + 1L
      sub_rows <- sequence(sub_lens, from = starts)
      cum_off <- c(0L, cumsum(sub_lens)[-length(sub_lens)])
      m_local <- m_rows - rep.int(starts - cum_off - 1L, m_lens)

      masked_df <- sorted[sub_rows, , drop = FALSE]
      masked_df[[val_nm]][m_local] <- NA_real_
    } else {
      m_local <- m_rows
      masked_df <- sorted
      masked_df[[val_nm]][m_rows] <- NA_real_
    }

    imp <- impute_whep_panel(
      data = masked_df,
      value_col = !!val_sym,
      time_col = !!time_sym,
      .by = .by,
      method = method,
      options = call_opts
    )

    fold_scores[[f_idx]] <- .bm_score_cells(
      imp = imp,
      sorted = sorted,
      m_rows = m_rows,
      m_local = m_local,
      s_rep = s_rep,
      scale_by_series = scale_by_series,
      scenario = scenario,
      method = method,
      val_nm = val_nm,
      time_nm = time_nm,
      .by = .by
    )
  }

  data.table::rbindlist(fold_scores)
}

.bm_score_cells <- function(
  imp,
  sorted,
  m_rows,
  m_local,
  s_rep,
  scale_by_series,
  scenario,
  method,
  val_nm,
  time_nm,
  .by
) {
  truth <- as.numeric(sorted[[val_nm]][m_rows])
  est <- as.numeric(imp[["value_estimate"]][m_local])
  sd_log <- as.numeric(imp[["sd_log"]][m_local])
  lower <- as.numeric(imp[["lower"]][m_local])
  upper <- as.numeric(imp[["upper"]][m_local])
  dist <- as.integer(imp[["distance"]][m_local])
  gap_pos <- as.character(imp[["gap_position"]][m_local])

  ok_log <- is.finite(truth) & truth > 0 & is.finite(est) & est > 0
  log_err <- rep(NA_real_, length(m_rows))
  log_err[ok_log] <- log(est[ok_log]) - log(truth[ok_log])
  abs_err <- abs(log_err)

  has_sd <- ok_log & is.finite(sd_log) & sd_log > 0
  std_err <- rep(NA_real_, length(m_rows))
  std_err[has_sd] <- abs_err[has_sd] / sd_log[has_sd]

  crps <- .bm_gaussian_crps(log_err, sd_log)

  has_ci <- is.finite(lower) & is.finite(upper)
  covered <- rep(NA, length(m_rows))
  covered[has_ci] <- truth[has_ci] >= lower[has_ci] &
    truth[has_ci] <= upper[has_ci]

  has_w <- has_ci & lower > 0 & upper > 0
  width_log <- rep(NA_real_, length(m_rows))
  width_log[has_w] <- log(upper[has_w] / lower[has_w])

  key_cols <- c(.by, time_nm)
  n_m <- length(m_rows)
  lst <- list(
    scenario = rep.int(scenario, n_m),
    method = rep.int(method, n_m)
  )
  for (col in key_cols) {
    lst[[col]] <- sorted[[col]][m_rows]
  }
  lst[["..series_id"]] <- s_rep
  lst[["..naive_scale"]] <- unname(scale_by_series[s_rep])
  lst[["gap_position"]] <- gap_pos
  lst[["distance"]] <- dist
  lst[["truth"]] <- truth
  lst[["estimate"]] <- est
  lst[["sd_log"]] <- sd_log
  lst[["log_err"]] <- log_err
  lst[["abs_log_err"]] <- abs_err
  lst[["std_err"]] <- std_err
  lst[["crps"]] <- crps
  lst[["covered"]] <- covered
  lst[["width_log"]] <- width_log
  data.table::setDT(lst)
}

.bm_gaussian_crps <- function(log_err, sd_log) {
  abs_err <- abs(log_err)
  out <- abs_err
  ok <- is.finite(log_err) & is.finite(sd_log) & sd_log > 0
  if (any(ok)) {
    z <- log_err[ok] / sd_log[ok]
    out[ok] <- sd_log[ok] *
      (z * (2 * stats::pnorm(z) - 1) + 2 * stats::dnorm(z) - 1 / sqrt(pi))
  }
  out
}

.bm_group_median <- function(dt, by_cols, val_col) {
  v <- dt[[val_col]]
  ok <- which(!is.na(v))
  if (length(ok) == 0L) {
    keys <- unique(dt[, by_cols, with = FALSE])
    data.table::set(keys, j = val_col, value = rep(NA_real_, nrow(keys)))
    return(keys)
  }
  sub <- dt[ok, c(by_cols, val_col), with = FALSE]
  data.table::set(sub, j = val_col, value = as.double(sub[[val_col]]))
  data.table::setorderv(sub, c(by_cols, val_col))
  cnt <- sub[, list(n = .N), by = by_cols]
  sv <- sub[[val_col]]
  ends <- cumsum(cnt[["n"]])
  starts <- ends - cnt[["n"]] + 1L
  nn <- cnt[["n"]]
  mid1 <- starts + as.integer((nn - 1L) %/% 2L)
  mid2 <- starts + as.integer(nn %/% 2L)
  med <- 0.5 * (sv[mid1] + sv[mid2])
  out <- cnt[, by_cols, with = FALSE]
  data.table::set(out, j = val_col, value = med)
  out
}

.bm_nan_to_na <- function(x) {
  x[is.nan(x)] <- NA_real_
  x
}

.bm_build_summary <- function(scored_dt) {
  sm_cols <- c("scenario", "method")
  ser_cols <- c("scenario", "method", "..series_id")

  # Step 1: per-series MASE via GForce mean (no nested split/for loops)
  ser_mae <- scored_dt[,
    lapply(.SD, mean, na.rm = TRUE),
    by = ser_cols,
    .SDcols = "abs_log_err"
  ]
  first_ser <- !duplicated(scored_dt, by = ser_cols)
  sc_val <- scored_dt[["..naive_scale"]][first_ser]
  mae_s <- .bm_nan_to_na(ser_mae[["abs_log_err"]])
  ok_mase <- is.finite(sc_val) & sc_val > 0 & is.finite(mae_s)
  s_mase <- rep(NA_real_, length(mae_s))
  s_mase[ok_mase] <- mae_s[ok_mase] / sc_val[ok_mase]
  data.table::set(ser_mae, j = "s_mase", value = s_mase)

  ser_cnt <- ser_mae[, list(n_series = .N), by = sm_cols]
  ser_med <- .bm_group_median(ser_mae, sm_cols, "s_mase")

  # Step 2: per-(scenario, method) metrics via GForce mean + sorted median
  cell_cnt <- scored_dt[, list(n_cells = .N), by = sm_cols]
  means_dt <- scored_dt[,
    lapply(.SD, mean, na.rm = TRUE),
    by = sm_cols,
    .SDcols = c("abs_log_err", "crps", "covered", "width_log")
  ]
  med_abs <- .bm_group_median(scored_dt, sm_cols, "abs_log_err")
  med_bias <- .bm_group_median(scored_dt, sm_cols, "log_err")

  k_dt <- cell_cnt[, sm_cols, with = FALSE]
  i_ser <- ser_cnt[k_dt, on = sm_cols, which = TRUE]
  i_mase <- ser_med[k_dt, on = sm_cols, which = TRUE]
  i_mabs <- med_abs[k_dt, on = sm_cols, which = TRUE]
  i_mbias <- med_bias[k_dt, on = sm_cols, which = TRUE]

  res <- data.table::setDT(list(
    scenario = cell_cnt[["scenario"]],
    method = cell_cnt[["method"]],
    n_cells = as.integer(cell_cnt[["n_cells"]]),
    n_series = as.integer(ser_cnt[["n_series"]][i_ser]),
    med_mase = ser_med[["s_mase"]][i_mase],
    mean_mae_log = .bm_nan_to_na(means_dt[["abs_log_err"]]),
    med_mae_log = med_abs[["abs_log_err"]][i_mabs],
    med_bias_log = med_bias[["log_err"]][i_mbias],
    mean_crps = .bm_nan_to_na(means_dt[["crps"]]),
    coverage = .bm_nan_to_na(means_dt[["covered"]]),
    mean_width_log = .bm_nan_to_na(means_dt[["width_log"]])
  ))
  data.table::setorderv(res, c("scenario", "mean_mae_log"), na.last = TRUE)
  tibble::new_tibble(as.list(res), nrow = nrow(res))
}

.bm_build_by_distance <- function(scored_dt, tolerance_log) {
  d_col <- scored_dt[["distance"]]
  valid <- which(is.finite(d_col) & d_col >= 1L)
  if (length(valid) == 0L) {
    return(tibble::tibble(
      scenario = character(0),
      method = character(0),
      distance = integer(0),
      n_cells = integer(0),
      med_abs_log_err = numeric(0),
      rms_log_err = numeric(0),
      coverage = numeric(0),
      within_tolerance = logical(0)
    ))
  }

  by_cols <- c("scenario", "method", "distance")
  abs_e <- scored_dt[["abs_log_err"]][valid]
  sub <- data.table::setDT(list(
    scenario = scored_dt[["scenario"]][valid],
    method = scored_dt[["method"]][valid],
    distance = as.integer(d_col[valid]),
    abs_log_err = abs_e,
    sq_err = abs_e * abs_e,
    covered = scored_dt[["covered"]][valid]
  ))

  cnt <- sub[, list(n_cells = .N), by = by_cols]
  means_dt <- sub[,
    lapply(.SD, mean, na.rm = TRUE),
    by = by_cols,
    .SDcols = c("sq_err", "covered")
  ]
  med_dt <- .bm_group_median(sub, by_cols, "abs_log_err")
  i_med <- med_dt[cnt[, by_cols, with = FALSE], on = by_cols, which = TRUE]
  med_e <- med_dt[["abs_log_err"]][i_med]
  rms_e <- sqrt(.bm_nan_to_na(means_dt[["sq_err"]]))
  cov_v <- .bm_nan_to_na(means_dt[["covered"]])

  res <- data.table::setDT(list(
    scenario = cnt[["scenario"]],
    method = cnt[["method"]],
    distance = as.integer(cnt[["distance"]]),
    n_cells = as.integer(cnt[["n_cells"]]),
    med_abs_log_err = med_e,
    rms_log_err = rms_e,
    coverage = cov_v,
    within_tolerance = is.finite(med_e) & med_e <= tolerance_log
  ))
  data.table::setorderv(res, by_cols, na.last = TRUE)
  tibble::new_tibble(as.list(res), nrow = nrow(res))
}

.bm_build_horizon_caps <- function(by_dist, summary_tbl) {
  n_pairs <- nrow(summary_tbl)
  if (n_pairs == 0L) {
    return(tibble::tibble(
      scenario = character(0),
      method = character(0),
      horizon_cap = integer(0)
    ))
  }

  caps <- integer(n_pairs)
  if (nrow(by_dist) > 0L) {
    bd_sc <- by_dist[["scenario"]]
    bd_m <- by_dist[["method"]]
    bd_d <- by_dist[["distance"]]
    bd_ok <- by_dist[["within_tolerance"]]
    n_bd <- nrow(by_dist)
    chg <- if (n_bd > 1L) {
      c(1L, which(.bm_vec_changed(bd_sc) | .bm_vec_changed(bd_m)) + 1L)
    } else {
      1L
    }
    ends <- c(chg[-1L] - 1L, n_bd)
    bd_caps <- integer(length(chg))
    for (g in seq_along(chg)) {
      idx <- seq.int(chg[[g]], ends[[g]])
      bd_caps[[g]] <- .bm_calc_horizon_cap(bd_d[idx], bd_ok[idx])
    }
    g_dt <- data.table::setDT(list(
      scenario = bd_sc[chg],
      method = bd_m[chg]
    ))
    q_dt <- data.table::setDT(list(
      scenario = summary_tbl[["scenario"]],
      method = summary_tbl[["method"]]
    ))
    hit <- g_dt[q_dt, on = c("scenario", "method"), which = TRUE]
    found <- !is.na(hit)
    caps[found] <- bd_caps[hit[found]]
  }

  res <- data.table::setDT(list(
    scenario = data.table::copy(summary_tbl[["scenario"]]),
    method = data.table::copy(summary_tbl[["method"]]),
    horizon_cap = caps
  ))
  data.table::setorderv(res, c("scenario", "method"), na.last = TRUE)
  tibble::new_tibble(as.list(res), nrow = nrow(res))
}

.bm_calc_horizon_cap <- function(distances, within_tol) {
  if (length(distances) == 0L) {
    return(0L)
  }
  ord <- order(distances)
  d_vec <- distances[ord]
  ok_vec <- within_tol[ord]

  cap <- 0L
  expected_d <- 1L
  for (i in seq_along(d_vec)) {
    if (d_vec[[i]] == expected_d && isTRUE(ok_vec[[i]])) {
      cap <- expected_d
      expected_d <- expected_d + 1L
    } else {
      break
    }
  }
  cap
}

.bm_empty_benchmark <- function(data, time_nm, .by) {
  key_cols <- c(.by, time_nm)
  key_proto <- .panel_as_tibble(data)[0L, key_cols, drop = FALSE]

  cell_errors <- tibble::tibble(
    scenario = character(0),
    method = character(0)
  )
  for (col in key_cols) {
    cell_errors[[col]] <- key_proto[[col]]
  }
  cell_errors$gap_position <- character(0)
  cell_errors$distance <- integer(0)
  cell_errors$truth <- numeric(0)
  cell_errors$estimate <- numeric(0)
  cell_errors$sd_log <- numeric(0)
  cell_errors$abs_log_err <- numeric(0)
  cell_errors$std_err <- numeric(0)
  cell_errors$covered <- logical(0)

  structure(
    list(
      summary = whep_carry_access(
        tibble::tibble(
          scenario = character(0),
          method = character(0),
          n_cells = integer(0),
          n_series = integer(0),
          med_mase = numeric(0),
          mean_mae_log = numeric(0),
          med_mae_log = numeric(0),
          med_bias_log = numeric(0),
          mean_crps = numeric(0),
          coverage = numeric(0),
          mean_width_log = numeric(0)
        ),
        data
      ),
      by_distance = whep_carry_access(
        tibble::tibble(
          scenario = character(0),
          method = character(0),
          distance = integer(0),
          n_cells = integer(0),
          med_abs_log_err = numeric(0),
          rms_log_err = numeric(0),
          coverage = numeric(0),
          within_tolerance = logical(0)
        ),
        data
      ),
      horizon_caps = whep_carry_access(
        tibble::tibble(
          scenario = character(0),
          method = character(0),
          horizon_cap = integer(0)
        ),
        data
      ),
      cell_errors = whep_carry_access(cell_errors, data)
    ),
    class = "whep_panel_benchmark"
  )
}

.bm_calibrate_vecs <- function(err, sd_l, level, min_cells, z_nom) {
  valid_err <- is.finite(err)
  has_sd <- valid_err & is.finite(sd_l) & sd_l > 0
  n_cells <- as.integer(sum(valid_err))

  scale_factor <- NA_real_
  rel_sd <- NA_real_
  raw_cov <- NA_real_
  cal_cov <- NA_real_

  if (any(has_sd)) {
    ratios <- err[has_sd] / sd_l[has_sd]
    raw_cov <- mean(ratios <= z_nom)
    if (length(ratios) < min_cells) {
      scale_factor <- 1.0
    } else {
      q_ratio <- stats::quantile(ratios, probs = level, names = FALSE)
      scale_factor <- max(0.5, min(4.0, q_ratio / z_nom))
    }
    cal_cov <- mean(ratios <= z_nom * scale_factor)
  } else if (n_cells > 0L) {
    errs <- err[valid_err]
    if (n_cells >= min_cells) {
      q_err <- stats::quantile(errs, probs = level, names = FALSE)
      rel_sd <- q_err / z_nom
      cal_cov <- mean(errs <= z_nom * rel_sd)
    }
  }

  list(
    n_cells = n_cells,
    scale_factor = scale_factor,
    rel_sd = rel_sd,
    raw_coverage = raw_cov,
    calibrated_coverage = cal_cov
  )
}

.bm_calibrate_group <- function(grp, level, min_cells, z_nom) {
  res <- .bm_calibrate_vecs(
    err = as.numeric(grp$abs_log_err),
    sd_l = as.numeric(grp$sd_log),
    level = level,
    min_cells = min_cells,
    z_nom = z_nom
  )
  data.table::data.table(
    method = as.character(grp$method[[1L]]),
    gap_position = as.character(grp$gap_position[[1L]]),
    n_cells = res$n_cells,
    scale_factor = res$scale_factor,
    rel_sd = res$rel_sd,
    raw_coverage = res$raw_coverage,
    calibrated_coverage = res$calibrated_coverage
  )
}
