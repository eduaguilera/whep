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
#'   must be one of `"ssm_peer"`, `"ssm_local"`, `"ssm_proxy"`, `"interp_log"`,
#'   `"interp_linear"`, or `"carry_last"`. Default:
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
  val_quo <- rlang::enquo(value_col)
  if (rlang::quo_is_missing(val_quo)) {
    cli::cli_abort("{.arg value_col} must be supplied.")
  }
  val_nm <- rlang::as_name(val_quo)
  time_nm <- rlang::as_name(rlang::enquo(time_col))

  .bm_validate_panel(data, val_nm, time_nm, .by)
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
  .bm_check_scalar_num(level, "level", low = 0, high = 1, open = TRUE)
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
    return(tibble::tibble(
      method = character(0),
      gap_position = character(0),
      n_cells = integer(0),
      scale_factor = numeric(0),
      rel_sd = numeric(0),
      raw_coverage = numeric(0),
      calibrated_coverage = numeric(0)
    ))
  }

  grp_key <- paste0(cells$method, "\x1f", cells$gap_position)
  grp_ids <- unique(grp_key)
  grp_split <- split(seq_len(nrow(cells)), grp_key)
  z_nom <- stats::qnorm(0.5 + level / 2)

  rows <- vector("list", length(grp_ids))
  for (i in seq_along(grp_ids)) {
    idx <- grp_split[[grp_ids[[i]]]]
    rows[[i]] <- .bm_calibrate_group(
      cells[idx, , drop = FALSE],
      level = level,
      min_cells = min_cells,
      z_nom = z_nom
    )
  }

  data.table::rbindlist(rows) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$method, .data$gap_position)
}

.bm_validate_panel <- function(data, val_nm, time_nm, .by) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame or tibble.")
  }
  if (!is.null(.by) && (!is.character(.by) || anyNA(.by))) {
    cli::cli_abort("{.arg .by} must be {.code NULL} or a character vector.")
  }
  req_cols <- unique(c(val_nm, time_nm, .by))
  missing_cols <- setdiff(req_cols, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Column{?s} {.val {missing_cols}} not found in {.arg data}."
    )
  }
  if (nrow(data) == 0L) {
    return(invisible(TRUE))
  }

  val_vec <- data[[val_nm]]
  if (!is.numeric(val_vec) && !all(is.na(val_vec))) {
    cli::cli_abort("Column {.val {val_nm}} in {.arg data} must be numeric.")
  }
  if (any(is.infinite(val_vec) | is.nan(val_vec))) {
    cli::cli_abort(
      "Column {.val {val_nm}} in {.arg data} must not contain Inf or NaN."
    )
  }

  time_vec <- data[[time_nm]]
  if (!is.numeric(time_vec) || any(!is.finite(time_vec))) {
    cli::cli_abort(
      "Column {.val {time_nm}} in {.arg data} must be finite numeric."
    )
  }
  if (any(time_vec != floor(time_vec))) {
    cli::cli_abort(
      "Column {.val {time_nm}} in {.arg data} must be integer-valued."
    )
  }

  key_cols <- c(.by, time_nm)
  if (anyDuplicated(.bm_make_key(data, key_cols)) > 0L) {
    cli::cli_abort("Duplicate {.val {key_cols}} keys found in {.arg data}.")
  }
  invisible(TRUE)
}

.bm_validate_methods <- function(methods) {
  if (!is.character(methods) || length(methods) == 0L || anyNA(methods)) {
    cli::cli_abort("{.arg methods} must be a non-empty character vector.")
  }
  valid <- c(
    "ssm_peer",
    "ssm_local",
    "ssm_proxy",
    "interp_log",
    "interp_linear",
    "carry_last"
  )
  unique(rlang::arg_match(methods, valid, multiple = TRUE))
}

.bm_parse_options <- function(options) {
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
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

  .bm_check_scalar_num(defaults$level, "level", low = 0, high = 1, open = TRUE)
  .bm_check_scalar_num(
    defaults$tolerance_log,
    "tolerance_log",
    low = 0,
    open = TRUE
  )

  if (!is.list(defaults$model_options)) {
    cli::cli_abort("{.code options$model_options} must be a named list.")
  }
  if (!is.null(defaults$seed)) {
    .bm_check_scalar_num(defaults$seed, "seed")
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

.bm_check_scalar_num <- function(
  val,
  opt_nm,
  low = -Inf,
  high = Inf,
  open = FALSE
) {
  if (!is.numeric(val) || length(val) != 1L || !is.finite(val)) {
    cli::cli_abort("{.code {opt_nm}} must be a single finite numeric value.")
  }
  bad <- if (open) val <= low || val >= high else val < low || val > high
  if (bad) {
    cli::cli_abort("{.code {opt_nm}} is out of valid range.")
  }
  invisible(TRUE)
}

.bm_make_key <- function(df, cols) {
  if (is.null(cols) || length(cols) == 0L) {
    return(rep("__all__", nrow(df)))
  }
  if (length(cols) == 1L) {
    return(as.character(df[[cols]]))
  }
  parts <- lapply(cols, .bm_col_as_char, df = df)
  do.call(paste, c(parts, list(sep = "\x1f")))
}

.bm_col_as_char <- function(col_nm, df) {
  as.character(df[[col_nm]])
}

.bm_sort_col <- function(col_nm, df) {
  df[[col_nm]]
}

.bm_run_benchmark <- function(data, val_nm, time_nm, .by, methods, opt) {
  if (nrow(data) == 0L) {
    return(.bm_empty_benchmark(data, time_nm, .by))
  }

  sort_cols <- c(.by, time_nm)
  ord <- do.call(order, lapply(sort_cols, .bm_sort_col, df = data))
  sorted <- tibble::as_tibble(data)[ord, , drop = FALSE]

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

  scored <- data.table::rbindlist(non_empty) |> tibble::as_tibble()
  if (nrow(scored) == 0L) {
    return(.bm_empty_benchmark(sorted, time_nm, .by))
  }

  summary_tbl <- .bm_build_summary(scored)
  by_dist_tbl <- .bm_build_by_distance(scored, opt$tolerance_log)
  horizon_tbl <- .bm_build_horizon_caps(by_dist_tbl, summary_tbl)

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
  cell_errors <- scored |> dplyr::select(dplyr::all_of(cell_cols))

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
  val_vec <- as.numeric(sorted[[val_nm]])
  is_pos <- is.finite(val_vec) & val_vec > 0

  st_col <- opt$model_options$status_col
  if (!is.null(st_col) && rlang::has_name(sorted, st_col)) {
    st_vec <- as.character(sorted[[st_col]])
    excl <- c("not_applicable", "structural_zero", "published_zero")
    is_pos <- is_pos & (is.na(st_vec) | !(st_vec %in% excl))
  }

  s_id <- .bm_make_key(sorted, .by)
  s_ids <- unique(s_id)
  s_rows <- split(seq_len(nrow(sorted)), s_id)

  pos_by_series <- vector("list", length(s_ids))
  names(pos_by_series) <- s_ids
  for (sid in s_ids) {
    r_idx <- s_rows[[sid]]
    pos_by_series[[sid]] <- r_idx[is_pos[r_idx]]
  }

  peer_by <- opt$model_options$peer_by
  has_peer <- !is.null(peer_by) &&
    is.character(peer_by) &&
    all(peer_by %in% names(sorted))
  peer_id <- if (has_peer) {
    .bm_make_key(sorted, peer_by)
  } else {
    rep("__all__", nrow(sorted))
  }
  first_row <- vapply(s_rows[s_ids], `[`, integer(1L), 1L)
  series_peer <- peer_id[first_row]
  names(series_peer) <- s_ids

  list(
    series_ids = s_ids,
    pos_by_series = pos_by_series,
    series_peer = series_peer,
    val_vec = val_vec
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

.bm_select_mask_rows <- function(pos_idx, val_vec, scenario, mask_len) {
  n_pos <- length(pos_idx)
  if (identical(scenario, "backcast")) {
    return(pos_idx[seq_len(mask_len)])
  }
  if (identical(scenario, "mnar_trough")) {
    return(.bm_trough_window(pos_idx, val_vec, mask_len))
  }
  start_p <- as.integer(floor((n_pos - mask_len) / 2) + 1L)
  pos_idx[seq.int(start_p, start_p + mask_len - 1L)]
}

.bm_trough_window <- function(pos_idx, val_vec, mask_len) {
  n_pos <- length(pos_idx)
  vals <- val_vec[pos_idx]
  cs <- c(0, cumsum(vals))
  starts <- seq.int(2L, n_pos - mask_len)
  win_means <- (cs[starts + mask_len] - cs[starts]) / mask_len
  best_start <- starts[[which.min(win_means)]]
  pos_idx[seq.int(best_start, best_start + mask_len - 1L)]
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

  pos_map <- series_info$pos_by_series
  n_pos_vec <- vapply(pos_map, length, integer(1L))
  elig_ids <- names(n_pos_vec)[n_pos_vec >= min_need]
  if (length(elig_ids) == 0L) {
    return(NULL)
  }

  if (!is.null(opt$max_series) && length(elig_ids) > opt$max_series) {
    picked <- sample(seq_along(elig_ids), size = opt$max_series)
    elig_ids <- elig_ids[sort(picked)]
  }

  mask_by_series <- vector("list", length(elig_ids))
  names(mask_by_series) <- elig_ids
  scale_by_series <- numeric(length(elig_ids))
  names(scale_by_series) <- elig_ids

  for (sid in elig_ids) {
    pos_idx <- pos_map[[sid]]
    m_rows <- .bm_select_mask_rows(
      pos_idx = pos_idx,
      val_vec = series_info$val_vec,
      scenario = scenario,
      mask_len = mask_len
    )
    mask_by_series[[sid]] <- m_rows

    train_rows <- setdiff(pos_idx, m_rows)
    y_train <- series_info$val_vec[train_rows]
    scale_val <- mean(abs(diff(log(y_train))))
    scale_by_series[[sid]] <- if (is.finite(scale_val) && scale_val > 1e-12) {
      scale_val
    } else {
      NA_real_
    }
  }

  peer_folds <- .bm_assign_folds(elig_ids, series_info$series_peer)
  method_res <- vector("list", length(methods))
  for (j in seq_along(methods)) {
    m <- methods[[j]]
    folds <- if (identical(m, "ssm_peer")) peer_folds else list(elig_ids)
    method_res[[j]] <- .bm_eval_method(
      sorted = sorted,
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

  fold_scores <- vector("list", length(folds))
  for (f_idx in seq_along(folds)) {
    f_sids <- folds[[f_idx]]
    m_rows <- unlist(mask_by_series[f_sids], use.names = FALSE)
    s_rep <- rep(f_sids, lengths(mask_by_series[f_sids]))

    masked_df <- sorted
    masked_df[[val_nm]][m_rows] <- NA_real_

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
  s_rep,
  scale_by_series,
  scenario,
  method,
  val_nm,
  time_nm,
  .by
) {
  truth <- as.numeric(sorted[[val_nm]][m_rows])
  est <- as.numeric(imp$value_estimate[m_rows])
  sd_log <- as.numeric(imp$sd_log[m_rows])
  lower <- as.numeric(imp$lower[m_rows])
  upper <- as.numeric(imp$upper[m_rows])
  dist <- as.integer(imp$distance[m_rows])
  gap_pos <- as.character(imp$gap_position[m_rows])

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
  out <- data.table::data.table(
    scenario = rep(scenario, length(m_rows)),
    method = rep(method, length(m_rows))
  )
  for (col in key_cols) {
    data.table::set(out, j = col, value = sorted[[col]][m_rows])
  }
  data.table::set(out, j = "..series_id", value = s_rep)
  data.table::set(
    out,
    j = "..naive_scale",
    value = unname(scale_by_series[s_rep])
  )
  data.table::set(out, j = "gap_position", value = gap_pos)
  data.table::set(out, j = "distance", value = dist)
  data.table::set(out, j = "truth", value = truth)
  data.table::set(out, j = "estimate", value = est)
  data.table::set(out, j = "sd_log", value = sd_log)
  data.table::set(out, j = "log_err", value = log_err)
  data.table::set(out, j = "abs_log_err", value = abs_err)
  data.table::set(out, j = "std_err", value = std_err)
  data.table::set(out, j = "crps", value = crps)
  data.table::set(out, j = "covered", value = covered)
  data.table::set(out, j = "width_log", value = width_log)
  out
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

.bm_build_summary <- function(scored) {
  grp_key <- paste0(scored$scenario, "\x1f", scored$method)
  grp_ids <- unique(grp_key)
  grp_split <- split(seq_len(nrow(scored)), grp_key)

  rows <- vector("list", length(grp_ids))
  for (i in seq_along(grp_ids)) {
    g <- scored[grp_split[[grp_ids[[i]]]], , drop = FALSE]
    s_split <- split(seq_len(nrow(g)), g$..series_id)
    s_mase <- numeric(length(s_split))
    for (k in seq_along(s_split)) {
      s_idx <- s_split[[k]]
      sc_val <- g$..naive_scale[[s_idx[[1L]]]]
      mae_s <- mean(g$abs_log_err[s_idx], na.rm = TRUE)
      s_mase[[k]] <- if (is.finite(sc_val) && sc_val > 0 && is.finite(mae_s)) {
        mae_s / sc_val
      } else {
        NA_real_
      }
    }

    med_mase <- if (all(is.na(s_mase))) {
      NA_real_
    } else {
      stats::median(s_mase, na.rm = TRUE)
    }
    cov_val <- if (all(is.na(g$covered))) {
      NA_real_
    } else {
      mean(g$covered, na.rm = TRUE)
    }
    w_val <- if (all(is.na(g$width_log))) {
      NA_real_
    } else {
      mean(g$width_log, na.rm = TRUE)
    }

    rows[[i]] <- data.table::data.table(
      scenario = g$scenario[[1L]],
      method = g$method[[1L]],
      n_cells = as.integer(nrow(g)),
      n_series = as.integer(length(s_split)),
      med_mase = med_mase,
      mean_mae_log = mean(g$abs_log_err, na.rm = TRUE),
      med_mae_log = stats::median(g$abs_log_err, na.rm = TRUE),
      med_bias_log = stats::median(g$log_err, na.rm = TRUE),
      mean_crps = mean(g$crps, na.rm = TRUE),
      coverage = cov_val,
      mean_width_log = w_val
    )
  }

  data.table::rbindlist(rows) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$scenario, .data$mean_mae_log)
}

.bm_build_by_distance <- function(scored, tolerance_log) {
  valid <- is.finite(scored$distance) & scored$distance >= 1L
  sub <- scored[valid, , drop = FALSE]
  if (nrow(sub) == 0L) {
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

  grp_key <- paste0(sub$scenario, "\x1f", sub$method, "\x1f", sub$distance)
  grp_ids <- unique(grp_key)
  grp_split <- split(seq_len(nrow(sub)), grp_key)

  rows <- vector("list", length(grp_ids))
  for (i in seq_along(grp_ids)) {
    g <- sub[grp_split[[grp_ids[[i]]]], , drop = FALSE]
    med_e <- stats::median(g$abs_log_err, na.rm = TRUE)
    rms_e <- sqrt(mean(g$abs_log_err^2, na.rm = TRUE))
    cov_v <- if (all(is.na(g$covered))) {
      NA_real_
    } else {
      mean(g$covered, na.rm = TRUE)
    }

    rows[[i]] <- data.table::data.table(
      scenario = g$scenario[[1L]],
      method = g$method[[1L]],
      distance = as.integer(g$distance[[1L]]),
      n_cells = as.integer(nrow(g)),
      med_abs_log_err = med_e,
      rms_log_err = rms_e,
      coverage = cov_v,
      within_tolerance = is.finite(med_e) && med_e <= tolerance_log
    )
  }

  data.table::rbindlist(rows) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$scenario, .data$method, .data$distance)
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
  for (i in seq_len(n_pairs)) {
    sc <- summary_tbl$scenario[[i]]
    m <- summary_tbl$method[[i]]
    sub <- by_dist[by_dist$scenario == sc & by_dist$method == m, , drop = FALSE]
    caps[[i]] <- .bm_calc_horizon_cap(sub$distance, sub$within_tolerance)
  }

  tibble::tibble(
    scenario = summary_tbl$scenario,
    method = summary_tbl$method,
    horizon_cap = caps
  ) |>
    dplyr::arrange(.data$scenario, .data$method)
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
  key_proto <- tibble::as_tibble(data)[0L, key_cols, drop = FALSE]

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
      summary = tibble::tibble(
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
      by_distance = tibble::tibble(
        scenario = character(0),
        method = character(0),
        distance = integer(0),
        n_cells = integer(0),
        med_abs_log_err = numeric(0),
        rms_log_err = numeric(0),
        coverage = numeric(0),
        within_tolerance = logical(0)
      ),
      horizon_caps = tibble::tibble(
        scenario = character(0),
        method = character(0),
        horizon_cap = integer(0)
      ),
      cell_errors = cell_errors
    ),
    class = "whep_panel_benchmark"
  )
}

.bm_calibrate_group <- function(grp, level, min_cells, z_nom) {
  err <- as.numeric(grp$abs_log_err)
  sd_l <- as.numeric(grp$sd_log)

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

  data.table::data.table(
    method = as.character(grp$method[[1L]]),
    gap_position = as.character(grp$gap_position[[1L]]),
    n_cells = n_cells,
    scale_factor = scale_factor,
    rel_sd = rel_sd,
    raw_coverage = raw_cov,
    calibrated_coverage = cal_cov
  )
}
