#' Build pre-1961 backcast driver candidates on polity-year panels
#'
#' @description
#' Constructs up to five strictly positive, unit-invariant backcast driver
#' candidates on native `polity_code` (or caller-specified `.by`) keys for
#' head-to-head evaluation in [benchmark_driver_candidates()] and state-space
#' backcasting via [impute_whep_panel()]:
#' - `"luh2_baseline"`: Baseline LUH2 land driver (`luh2_cropland` when
#'   `domain = "crops"`, or `luh2_pasture` / `luh2_grassland` when
#'   `domain = "grazing"`).
#' - `"per_capita_land"`: Population-modulated land intensity driver
#'   \eqn{L^{1 - \alpha} P^{\alpha} = P (L / P)^{1 - \alpha}} where
#'   \eqn{\alpha} is `options$pop_elasticity` (default `0.5`, matching WHEP's
#'   `pop^0.50` and geometric-mean land-population scaling in
#'   `R/production_backcast.R`).
#' - `"grazing_driver"`: Composite pasture and grazing-intensity driver
#'   combining `luh2_pasture` / `luh2_grassland` with optional `stock_driver` /
#'   `ruminant_heads` and `population` via weighted geometric mean (plus
#'   optional `yield_driver^grazing_yield_exp`, default exponent `0.25`).
#' - `"anchor_backcast"`: Multi-anchor ratio backcast driver that scales
#'   `luh2_baseline` by smoothly interpolated log anchor ratios
#'   \eqn{\log(A / B)} from sparse historical census anchors (`anchor_value`,
#'   plus optional `ref_col`), reproducing every historical anchor exactly.
#' - `"hist_trend_model_var"`: Damped secular log-trend and time-varying
#'   covariate elasticity driver carrying explicit step-level model uncertainty
#'   in `driver_sd_log` (finite and non-negative, growing with backcast
#'   horizon; honors Policy 8).
#'
#' @param data A data frame or tibble containing one row per `(.by, time_col)`
#'   key and the required covariate columns for `candidates`.
#' @param time_col Unquoted column name of the integer year column.
#'   Default: `year`.
#' @param .by Optional character vector of grouping columns identifying
#'   individual time series. Default: `"polity_code"`.
#' @param candidates Character vector of driver candidates to build. Must be a
#'   non-empty subset of `c("luh2_baseline", "per_capita_land",
#'   "grazing_driver", "anchor_backcast", "hist_trend_model_var")`.
#' @param options Named list of driver construction options. Recognised entries:
#'   - `domain`: `"crops"` (default) or `"grazing"`, selecting the baseline land
#'     covariate used by `"luh2_baseline"`, `"per_capita_land"`,
#'     `"anchor_backcast"`, and `"hist_trend_model_var"`.
#'   - `cropland_col`: Character column name for cropland area. Default:
#'     `"luh2_cropland"`.
#'   - `pasture_col`: Optional character column name for pasture/grassland area.
#'     When `NULL` (default), resolves `"luh2_pasture"` then `"luh2_grassland"`.
#'   - `population_col`: Character column name for population. Default:
#'     `"population"`.
#'   - `stock_col`: Optional character column name for ruminant/livestock stock.
#'     When `NULL` (default), uses `"stock_driver"` or `"ruminant_heads"` if
#'     present in `data`.
#'   - `yield_col`: Optional character column name for grazing/forage yield or
#'     accessibility intensity. When `NULL` (default), uses `"yield_driver"` if
#'     present in `data`.
#'   - `anchor_col`: Optional character column name for sparse historical census
#'     anchors. When `NULL` (default), resolves `"anchor_value"`.
#'   - `ref_col`: Optional character column name of observed reference values
#'     (for example post-1961 training observations) used by
#'     `"anchor_backcast"` as boundary anchors and by `"hist_trend_model_var"`
#'     to estimate covariate elasticity and secular log-trend. Default: `NULL`.
#'   - `pop_elasticity`: Numeric elasticity in `[0, 1]` on population in
#'     `"per_capita_land"`. Default: `0.5`.
#'   - `grazing_weights`: Named non-negative numeric vector with entries for
#'     `pasture` (strictly positive), `stock`, and `population` normalized over
#'     available grazing components. Default:
#'     `c(pasture = 0.5, stock = 0.5, population = 0.5)`.
#'   - `grazing_yield_exp`: Non-negative numeric exponent applied to `yield_col`
#'     when present in `"grazing_driver"`. Default: `0.25`.
#'   - `anchor_interp`: Log-ratio interpolation rule for `"anchor_backcast"`:
#'     `"linear"` (default) or `"monotone_cubic"`.
#'   - `trend_half_life`: Positive numeric damping half-life in years for
#'     `"hist_trend_model_var"`. Default: `30`.
#'   - `trend_prior_sd`: Positive numeric minimum step-level log SD prior for
#'     `"hist_trend_model_var"`. Default: `0.02`.
#'   - `format`: Output layout, `"long"` (default) or `"wide"`.
#'
#' @return When `options$format == "long"` (default), an ungrouped tibble sorted
#'   by `c("candidate", .by, time_col)` with columns `c(.by, time_col,
#'   "candidate", "driver_value", "driver_sd_log", "driver_basis")`. When
#'   `options$format == "wide"`, an ungrouped tibble sorted by `c(.by,
#'   time_col)` with one numeric column per candidate (plus `"driver_sd_log"`
#'   when `"hist_trend_model_var"` is requested).
#'
#' @export
#'
#' @examples
#' yrs <- 1951:1970
#' t_idx <- seq_along(yrs) - 1L
#' panel <- tibble::tibble(
#'   polity_code = rep("ESP-1800-2025", length(yrs)),
#'   year = yrs,
#'   luh2_cropland = 100 * exp(0.005 * t_idx),
#'   luh2_pasture = 80 * exp(0.002 * t_idx),
#'   population = 200 * exp(0.02 * t_idx),
#'   anchor_value = ifelse(yrs %in% c(1951L, 1961L), c(120, 160), NA_real_)
#' )
#' build_backcast_drivers(panel, .by = "polity_code")
build_backcast_drivers <- function(
  data,
  time_col = year,
  .by = "polity_code",
  candidates = c(
    "luh2_baseline",
    "per_capita_land",
    "grazing_driver",
    "anchor_backcast",
    "hist_trend_model_var"
  ),
  options = list()
) {
  time_nm <- .panel_resolve_col(rlang::enquo(time_col), "time_col")
  candidates <- .drv_validate_candidates(candidates)
  opt <- .drv_parse_build_opts(options)
  cols <- .drv_resolve_cols(data, candidates, opt)
  .drv_validate_build_data(data, time_nm, .by, cols)

  if (nrow(data) == 0L) {
    return(whep_carry_access(
      .drv_empty_build(data, time_nm, .by, candidates, opt$format),
      data
    ))
  }

  sort_cols <- c(.by, time_nm)
  cov_cols <- unique(unlist(cols, use.names = FALSE))
  need_cols <- unique(c(sort_cols, cov_cols))
  work_dt <- data.table::as.data.table(as.list(data)[need_cols])
  data.table::setorderv(work_dt, sort_cols, na.last = TRUE)

  n <- nrow(work_dt)
  yrs <- as.integer(work_dt[[time_nm]])
  grp_id <- if (is.null(.by) || length(.by) == 0L) {
    rep(1L, n)
  } else {
    data.table::rleidv(work_dt, cols = .by)
  }
  if (n > 1L && any(grp_id[-1L] == grp_id[-n] & yrs[-1L] == yrs[-n])) {
    cli::cli_abort(
      "Duplicate {.val {sort_cols}} keys found in {.arg data}."
    )
  }

  n_ser <- grp_id[[n]]
  s_start <- if (n == 1L) {
    1L
  } else {
    c(1L, which(grp_id[-1L] != grp_id[-n]) + 1L)
  }
  s_end <- c(s_start[-1L] - 1L, n)

  cand_res <- .drv_compute_all_cands(
    work_dt = work_dt,
    yrs = yrs,
    grp_id = grp_id,
    n_ser = n_ser,
    s_start = s_start,
    s_end = s_end,
    candidates = candidates,
    cols = cols,
    opt = opt
  )

  if (identical(opt$format, "wide")) {
    out <- .drv_assemble_wide(work_dt, sort_cols, candidates, cand_res)
    return(whep_carry_access(out, data))
  }

  out <- .drv_assemble_long(work_dt, sort_cols, candidates, cand_res)
  whep_carry_access(out, data)
}

#' Benchmark pre-1961 driver candidates head-to-head via benchmark_panel_model
#'
#' @description
#' Scores candidate pre-1961 backcast drivers (`"luh2_baseline"`,
#' `"per_capita_land"`, `"grazing_driver"`, `"anchor_backcast"`, and
#' `"hist_trend_model_var"`) head-to-head against a baseline candidate (default
#' `"luh2_baseline"`) through the exact masked-truth [benchmark_panel_model()]
#' engine on `"backcast"` and `"long_interior"` regimes (configurable via
#' `options$scenarios`). Accepts pre-built long or wide tables from
#' [build_backcast_drivers()], raw covariate tables, or `drivers = NULL` when
#' candidate or covariate columns already live in `data`. When building
#' target-aware drivers (`"anchor_backcast"`, `"hist_trend_model_var"`) from
#' raw covariates, fits strictly on unmasked training rows per scenario so no
#' masked truth leaks into the driver.
#'
#' @param data A data frame or tibble containing one row per `(.by, time_col)`
#'   key and `value_col`.
#' @param value_col Unquoted column name of the numeric target series to
#'   benchmark.
#' @param drivers Optional driver table: either long output from
#'   [build_backcast_drivers()] (columns `candidate`, `driver_value`, and
#'   optional `driver_sd_log`), a wide table containing one column per requested
#'   candidate, a raw covariate table joined on `c(.by, time_col)`, or `NULL`
#'   (default) to read drivers or covariates directly from `data`.
#' @param time_col Unquoted column name of the integer year column.
#'   Default: `year`.
#' @param .by Optional character vector of grouping columns identifying
#'   individual time series. Default: `"polity_code"`.
#' @param candidates Character vector of driver candidates to compare. Must be a
#'   non-empty subset of `c("luh2_baseline", "per_capita_land",
#'   "grazing_driver", "anchor_backcast", "hist_trend_model_var")`.
#' @param base_method Character scalar naming the proxy-consuming
#'   [benchmark_panel_model()] method. Default: `"ssm_proxy"`.
#' @param options Named list of benchmark options. Recognised entries include
#'   all [benchmark_panel_model()] options (with `scenarios` defaulting to
#'   `c("backcast", "long_interior")`), plus:
#'   - `baseline`: Character scalar naming the baseline candidate for
#'     `delta_vs_baseline`. Default: `"luh2_baseline"`.
#'   - `driver_options`: Named list forwarded to [build_backcast_drivers()] when
#'     `drivers` (or `data`) supplies raw covariates. Default: `list()`.
#'   - `use_driver_sd`: Logical scalar; if `TRUE` (default), forwards finite
#'     `driver_sd_log` via `proxy_sd_col` to [impute_whep_panel()].
#'
#' @return A list of class `c("whep_driver_benchmark", "whep_panel_benchmark")`
#'   containing five tibbles:
#'   - `summary`: Per-`(scenario, candidate)` point accuracy, bias, CRPS,
#'     coverage, and width metrics sorted by `(scenario, mean_mae_log)`.
#'   - `by_distance`: Per-`(scenario, candidate, distance)` error and coverage
#'     profiles with `within_tolerance`.
#'   - `horizon_caps`: Per-`(scenario, candidate)` maximum consecutive distance
#'     staying within `tolerance_log`.
#'   - `delta_vs_baseline`: Per-`(scenario, candidate)` metric differences
#'     relative to `options$baseline` (`0` for the baseline candidate itself).
#'   - `cell_errors`: Masked-cell errors with `method = candidate` for direct
#'     interoperability with [calibrate_panel_sd()].
#'
#' @export
#'
#' @examples
#' yrs <- 1951:1975
#' t_idx <- seq_along(yrs) - 1L
#' panel <- tibble::tibble(
#'   polity_code = rep(c("ESP-1800-2025", "FRA-1800-2025"), each = length(yrs)),
#'   year = rep(yrs, times = 2L),
#'   luh2_cropland = c(100 * exp(0.005 * t_idx), 150 * exp(0.004 * t_idx)),
#'   luh2_pasture = c(80 * exp(0.002 * t_idx), 110 * exp(0.002 * t_idx)),
#'   population = c(200 * exp(0.03 * t_idx), 300 * exp(0.025 * t_idx))
#' )
#' panel$value <- 2 * sqrt(panel$luh2_cropland * panel$population)
#' bench <- benchmark_driver_candidates(
#'   panel,
#'   value,
#'   .by = "polity_code",
#'   candidates = c("luh2_baseline", "per_capita_land"),
#'   options = list(scenarios = "backcast", backcast_len = 8L, seed = 1L)
#' )
#' bench$delta_vs_baseline
benchmark_driver_candidates <- function(
  data,
  value_col,
  drivers = NULL,
  time_col = year,
  .by = "polity_code",
  candidates = c(
    "luh2_baseline",
    "per_capita_land",
    "grazing_driver",
    "anchor_backcast",
    "hist_trend_model_var"
  ),
  base_method = "ssm_proxy",
  options = list()
) {
  val_nm <- .panel_resolve_col(rlang::enquo(value_col), "value_col")
  time_nm <- .panel_resolve_col(rlang::enquo(time_col), "time_col")

  .panel_validate_keys(data, val_nm, time_nm, .by, arg_name = "data")
  candidates <- .drv_validate_candidates(candidates)
  base_method <- rlang::arg_match(base_method, c("ssm_proxy"))
  opt <- .drv_parse_bench_opts(options, candidates)

  drv_info <- .drv_classify_drivers(
    drivers = drivers,
    data = data,
    time_nm = time_nm,
    .by = .by,
    candidates = candidates,
    driver_options = opt$driver_options
  )

  if (nrow(data) == 0L) {
    return(.drv_empty_benchmark(data, time_nm, .by, drivers = drv_info$tbl))
  }

  if (!is.null(opt$seed)) {
    return(withr::with_preserve_seed({
      set.seed(as.integer(opt$seed))
      .drv_run_benchmark(
        data = data,
        val_nm = val_nm,
        time_nm = time_nm,
        .by = .by,
        drv_info = drv_info,
        candidates = candidates,
        base_method = base_method,
        opt = opt
      )
    }))
  }

  if (!is.null(opt$max_series)) {
    opt$seed <- sample.int(.Machine$integer.max, 1L)
  }
  .drv_run_benchmark(
    data = data,
    val_nm = val_nm,
    time_nm = time_nm,
    .by = .by,
    drv_info = drv_info,
    candidates = candidates,
    base_method = base_method,
    opt = opt
  )
}

# Private helpers --------------------------------------------------------------

.drv_valid_candidates <- function() {
  c(
    "luh2_baseline",
    "per_capita_land",
    "grazing_driver",
    "anchor_backcast",
    "hist_trend_model_var"
  )
}

.drv_validate_candidates <- function(candidates) {
  if (
    !is.character(candidates) || length(candidates) == 0L || anyNA(candidates)
  ) {
    cli::cli_abort("{.arg candidates} must be a non-empty character vector.")
  }
  unique(rlang::arg_match(
    candidates,
    .drv_valid_candidates(),
    multiple = TRUE
  ))
}

.drv_parse_build_opts <- function(options) {
  defaults <- list(
    domain = "crops",
    cropland_col = "luh2_cropland",
    pasture_col = NULL,
    population_col = "population",
    stock_col = NULL,
    yield_col = NULL,
    anchor_col = NULL,
    ref_col = NULL,
    pop_elasticity = 0.5,
    grazing_weights = c(pasture = 0.5, stock = 0.5, population = 0.5),
    grazing_yield_exp = 0.25,
    anchor_interp = "linear",
    trend_half_life = 30,
    trend_prior_sd = 0.02,
    format = "long"
  )
  opt <- .panel_merge_options(options, defaults)
  opt$domain <- rlang::arg_match0(
    opt$domain,
    c("crops", "grazing"),
    arg_nm = "options$domain"
  )
  opt$anchor_interp <- rlang::arg_match0(
    opt$anchor_interp,
    c("linear", "monotone_cubic"),
    arg_nm = "options$anchor_interp"
  )
  opt$format <- rlang::arg_match0(
    opt$format,
    c("long", "wide"),
    arg_nm = "options$format"
  )
  .panel_check_scalar_num(
    opt$pop_elasticity,
    "options$pop_elasticity",
    low = 0,
    high = 1
  )
  .panel_check_scalar_num(
    opt$grazing_yield_exp,
    "options$grazing_yield_exp",
    low = 0
  )
  .panel_check_scalar_num(
    opt$trend_half_life,
    "options$trend_half_life",
    low = 0,
    open = TRUE
  )
  .panel_check_scalar_num(
    opt$trend_prior_sd,
    "options$trend_prior_sd",
    low = 0,
    open = TRUE
  )
  opt$grazing_weights <- .drv_validate_grazing_wts(opt$grazing_weights)
  opt$pop_col_explicit <- "population_col" %in% names(options)
  opt
}

.drv_validate_grazing_wts <- function(w) {
  req_nms <- c("pasture", "stock", "population")
  if (
    !is.numeric(w) ||
      is.null(names(w)) ||
      any(!is.finite(w)) ||
      any(w < 0) ||
      !all(names(w) %in% req_nms)
  ) {
    cli::cli_abort(
      paste0(
        "{.code options$grazing_weights} must be a non-negative numeric ",
        "vector named from {.val {req_nms}}."
      ),
      class = "whep_driver_input_error"
    )
  }
  out <- c(pasture = 0.5, stock = 0.5, population = 0.5)
  out[names(w)] <- as.numeric(w)
  if (!is.finite(out[["pasture"]]) || out[["pasture"]] <= 0) {
    cli::cli_abort(
      "{.code options$grazing_weights[['pasture']]} must be strictly positive.",
      class = "whep_driver_input_error"
    )
  }
  out
}

.drv_resolve_opt_col <- function(
  opt_val,
  fallbacks,
  data,
  label,
  required = FALSE
) {
  if (!is.null(opt_val)) {
    if (!rlang::is_string(opt_val) || !nzchar(opt_val)) {
      cli::cli_abort(
        "{.code options${label}} must be a single column name.",
        class = "whep_driver_input_error"
      )
    }
    if (!rlang::has_name(data, opt_val)) {
      cli::cli_abort(
        paste0(
          "Column {.val {opt_val}} from {.code options${label}} ",
          "not in {.arg data}."
        ),
        class = "whep_driver_input_error"
      )
    }
    return(opt_val)
  }
  hit <- intersect(fallbacks, names(data))
  if (length(hit) > 0L) {
    return(hit[[1L]])
  }
  if (required) {
    cli::cli_abort(
      paste0(
        "Required covariate column ({.val {fallbacks}}) for ",
        "{.code options${label}} not found in {.arg data}."
      ),
      class = "whep_driver_input_error"
    )
  }
  NULL
}

.drv_resolve_cols <- function(data, candidates, opt) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame or tibble.")
  }
  needs_base <- any(
    candidates %in%
      c(
        "luh2_baseline",
        "per_capita_land",
        "anchor_backcast",
        "hist_trend_model_var"
      )
  )
  needs_crop <- needs_base && identical(opt$domain, "crops")
  needs_past <- "grazing_driver" %in%
    candidates ||
    (needs_base && identical(opt$domain, "grazing"))
  needs_pop <- "per_capita_land" %in% candidates
  needs_anc <- "anchor_backcast" %in% candidates

  crop_col <- if (needs_crop) {
    .drv_resolve_opt_col(
      opt$cropland_col,
      "luh2_cropland",
      data,
      "cropland_col",
      required = TRUE
    )
  } else {
    NULL
  }
  past_col <- .drv_resolve_opt_col(
    opt$pasture_col,
    c("luh2_pasture", "luh2_grassland"),
    data,
    "pasture_col",
    required = needs_past
  )
  pop_col <- if (needs_pop || isTRUE(opt$pop_col_explicit)) {
    .drv_resolve_opt_col(
      opt$population_col,
      "population",
      data,
      "population_col",
      required = TRUE
    )
  } else if (rlang::has_name(data, opt$population_col)) {
    opt$population_col
  } else {
    NULL
  }
  stock_col <- .drv_resolve_opt_col(
    opt$stock_col,
    c("stock_driver", "ruminant_heads"),
    data,
    "stock_col",
    required = FALSE
  )
  yield_col <- .drv_resolve_opt_col(
    opt$yield_col,
    "yield_driver",
    data,
    "yield_col",
    required = FALSE
  )
  anc_col <- .drv_resolve_opt_col(
    opt$anchor_col,
    "anchor_value",
    data,
    "anchor_col",
    required = needs_anc
  )
  ref_col <- if (!is.null(opt$ref_col)) {
    .drv_resolve_opt_col(
      opt$ref_col,
      character(0),
      data,
      "ref_col",
      required = TRUE
    )
  } else {
    NULL
  }

  base_col <- if (identical(opt$domain, "crops")) crop_col else past_col
  list(
    base_col = base_col,
    crop_col = crop_col,
    past_col = past_col,
    pop_col = pop_col,
    stock_col = stock_col,
    yield_col = yield_col,
    anc_col = anc_col,
    ref_col = ref_col
  )
}

.drv_check_nonneg_cov <- function(data, col_nm) {
  if (is.null(col_nm) || nrow(data) == 0L) {
    return(invisible(TRUE))
  }
  v <- data[[col_nm]]
  if (!is.numeric(v) && !all(is.na(v))) {
    cli::cli_abort(
      "Covariate column {.val {col_nm}} must be numeric.",
      class = "whep_driver_input_error"
    )
  }
  v_num <- as.numeric(v)
  if (any(is.infinite(v_num) | is.nan(v_num))) {
    cli::cli_abort(
      "Covariate column {.val {col_nm}} must not contain Inf or NaN.",
      class = "whep_driver_input_error"
    )
  }
  if (any(is.finite(v_num) & v_num < 0)) {
    cli::cli_abort(
      "Covariate column {.val {col_nm}} must be non-negative.",
      class = "whep_driver_input_error"
    )
  }
  invisible(TRUE)
}

.drv_validate_build_data <- function(data, time_nm, .by, cols) {
  if (
    !is.null(.by) &&
      (!is.character(.by) || anyNA(.by) || any(!nzchar(.by)))
  ) {
    cli::cli_abort("{.arg .by} must be {.code NULL} or a character vector.")
  }
  req_keys <- unique(c(.by, time_nm))
  miss <- setdiff(req_keys, names(data))
  if (length(miss) > 0L) {
    cli::cli_abort(
      "Column{?s} {.val {miss}} not found in {.arg data}.",
      class = "whep_driver_input_error"
    )
  }

  cov_nms <- unique(unlist(cols, use.names = FALSE))
  for (nm in cov_nms) {
    .drv_check_nonneg_cov(data, nm)
  }

  if (nrow(data) == 0L) {
    return(invisible(TRUE))
  }

  t_vec <- data[[time_nm]]
  if (
    !is.numeric(t_vec) || any(!is.finite(t_vec)) || any(t_vec != floor(t_vec))
  ) {
    cli::cli_abort(
      "Column {.val {time_nm}} in {.arg data} must be finite integer-valued."
    )
  }
  invisible(TRUE)
}

.drv_pos_vec <- function(x) {
  out <- as.numeric(x)
  out[!is.finite(out) | out <= 0] <- NA_real_
  out
}

.drv_calc_baseline_vec <- function(base_val, base_col) {
  n <- length(base_val)
  list(
    value = base_val,
    sd_log = rep(NA_real_, n),
    basis = rep(base_col, n)
  )
}

.drv_calc_per_capita_vec <- function(base_val, pop_vec, base_col, alpha) {
  n <- length(base_val)
  ok <- is.finite(base_val) & is.finite(pop_vec)
  val <- rep(NA_real_, n)
  if (any(ok)) {
    val[ok] <- exp((1 - alpha) * log(base_val[ok]) + alpha * log(pop_vec[ok]))
  }
  lbl <- paste0(base_col, "_pop_a", format(alpha, trim = TRUE))
  list(
    value = val,
    sd_log = rep(NA_real_, n),
    basis = rep(lbl, n)
  )
}

.drv_calc_grazing_vec <- function(work_dt, grp_id, n_ser, cols, opt) {
  n <- nrow(work_dt)
  past <- .drv_pos_vec(work_dt[[cols$past_col]])
  ok_past <- is.finite(past)
  w_p <- opt$grazing_weights[["pasture"]]
  w_s <- opt$grazing_weights[["stock"]]
  w_pop <- opt$grazing_weights[["population"]]

  has_stock_s <- rep(FALSE, n_ser)
  st_v <- NULL
  if (!is.null(cols$stock_col) && w_s > 0) {
    st_v <- .drv_pos_vec(work_dt[[cols$stock_col]])
    has_stock_s <- tabulate(grp_id[ok_past & is.finite(st_v)], nbins = n_ser) >
      0L
  }

  has_pop_s <- rep(FALSE, n_ser)
  pop_v <- NULL
  if (!is.null(cols$pop_col) && w_pop > 0) {
    pop_v <- .drv_pos_vec(work_dt[[cols$pop_col]])
    has_pop_s <- tabulate(grp_id[ok_past & is.finite(pop_v)], nbins = n_ser) >
      0L
  }

  w_sum_s <- w_p +
    data.table::fifelse(has_stock_s, w_s, 0) +
    data.table::fifelse(has_pop_s, w_pop, 0)
  wp_s <- w_p / w_sum_s
  ws_s <- data.table::fifelse(has_stock_s, w_s / w_sum_s, 0)
  wpop_s <- data.table::fifelse(has_pop_s, w_pop / w_sum_s, 0)

  hs_row <- has_stock_s[grp_id]
  hp_row <- has_pop_s[grp_id]
  ok <- ok_past
  if (!is.null(st_v)) {
    ok <- ok & (!hs_row | is.finite(st_v))
  }
  if (!is.null(pop_v)) {
    ok <- ok & (!hp_row | is.finite(pop_v))
  }

  log_sum <- numeric(n)
  if (any(ok)) {
    log_sum[ok] <- wp_s[grp_id[ok]] * log(past[ok])
    if (!is.null(st_v)) {
      ms <- ok & hs_row
      if (any(ms)) {
        log_sum[ms] <- log_sum[ms] + ws_s[grp_id[ms]] * log(st_v[ms])
      }
    }
    if (!is.null(pop_v)) {
      mp <- ok & hp_row
      if (any(mp)) {
        log_sum[mp] <- log_sum[mp] + wpop_s[grp_id[mp]] * log(pop_v[mp])
      }
    }
  }

  has_yld_s <- rep(FALSE, n_ser)
  if (!is.null(cols$yield_col) && opt$grazing_yield_exp > 0) {
    y_v <- .drv_pos_vec(work_dt[[cols$yield_col]])
    has_yld_s <- tabulate(grp_id[ok & is.finite(y_v)], nbins = n_ser) > 0L
    hy_row <- has_yld_s[grp_id]
    ok <- ok & (!hy_row | is.finite(y_v))
    my <- ok & hy_row
    if (any(my)) {
      log_sum[my] <- log_sum[my] + opt$grazing_yield_exp * log(y_v[my])
    }
  }

  val <- rep(NA_real_, n)
  if (any(ok)) {
    val[ok] <- exp(log_sum[ok])
  }

  basis_s <- paste0(
    "pasture",
    data.table::fifelse(has_stock_s, "+stock", ""),
    data.table::fifelse(has_pop_s, "+population", ""),
    data.table::fifelse(has_yld_s, "+yield", "")
  )
  list(
    value = val,
    sd_log = rep(NA_real_, n),
    basis = basis_s[grp_id]
  )
}

.drv_interp_log_ratio <- function(anc_yrs, anc_r, target_yrs, interp_m) {
  if (length(anc_yrs) == 1L) {
    return(rep(anc_r[[1L]], length(target_yrs)))
  }
  if (identical(interp_m, "monotone_cubic")) {
    return(.pm_monotone_cubic(anc_yrs, anc_r, target_yrs))
  }
  stats::approx(x = anc_yrs, y = anc_r, xout = target_yrs, rule = 2)$y
}

.drv_calc_anchor_vec <- function(
  work_dt,
  yrs,
  grp_id,
  n_ser,
  s_start,
  s_end,
  base_val,
  anc_col,
  ref_col,
  interp_m
) {
  n <- length(yrs)
  anc_v <- .drv_pos_vec(work_dt[[anc_col]])
  if (!is.null(ref_col)) {
    ref_v <- .drv_pos_vec(work_dt[[ref_col]])
    fill_ref <- is.na(anc_v) & is.finite(ref_v)
    anc_v[fill_ref] <- ref_v[fill_ref]
  }

  ok_base <- is.finite(base_val)
  ok_anc <- ok_base & is.finite(anc_v)
  n_anc_s <- tabulate(grp_id[ok_anc], nbins = n_ser)

  val <- base_val
  basis_s <- data.table::fifelse(
    n_anc_s == 0L,
    "luh2_baseline_unanchored",
    paste0("anchor_ratio_", interp_m, "(n=", n_anc_s, ")")
  )

  has_anc_row <- n_anc_s[grp_id] > 0L
  if (!any(has_anc_row)) {
    return(list(
      value = val,
      sd_log = rep(NA_real_, n),
      basis = basis_s[grp_id]
    ))
  }

  if (identical(interp_m, "linear")) {
    pos <- which(has_anc_row & ok_base)
    if (length(pos) > 0L) {
      g_p <- grp_id[pos]
      yr_p <- as.numeric(yrs[pos])
      bv_p <- base_val[pos]
      is_a <- ok_anc[pos]
      r_anc <- rep(NA_real_, length(pos))
      r_anc[is_a] <- log(anc_v[pos[is_a]]) - log(bv_p[is_a])

      m <- length(pos)
      valid_idx <- data.table::fifelse(is_a, seq_len(m), NA_integer_)
      li <- data.table::nafill(valid_idx, "locf")
      ni <- data.table::nafill(valid_idx, "nocb")

      na_p <- which(!is_a)
      if (length(na_p) > 0L) {
        g_na <- g_p[na_p]
        l_na <- li[na_p]
        n_na <- ni[na_p]
        l_ok <- !is.na(l_na) & (g_p[l_na] == g_na)
        n_ok <- !is.na(n_na) & (g_p[n_na] == g_na)

        both <- which(l_ok & n_ok)
        if (length(both) > 0L) {
          p_b <- na_p[both]
          l_b <- l_na[both]
          r_b <- n_na[both]
          frac <- (yr_p[p_b] - yr_p[l_b]) / (yr_p[r_b] - yr_p[l_b])
          r_anc[p_b] <- r_anc[l_b] + (r_anc[r_b] - r_anc[l_b]) * frac
        }
        bwd <- which(!l_ok & n_ok)
        if (length(bwd) > 0L) {
          r_anc[na_p[bwd]] <- r_anc[n_na[bwd]]
        }
        fwd <- which(l_ok & !n_ok)
        if (length(fwd) > 0L) {
          r_anc[na_p[fwd]] <- r_anc[l_na[fwd]]
        }
      }
      val[pos] <- bv_p * exp(r_anc)
      val[pos[is_a]] <- anc_v[pos[is_a]]
    }
  } else {
    # Single-anchor series still need only constant ratio shift.
    anc_ser <- which(n_anc_s > 0L)
    for (s in anc_ser) {
      idx <- seq.int(s_start[[s]], s_end[[s]])
      ok_b_s <- ok_base[idx]
      ok_a_s <- ok_anc[idx]
      anc_yrs <- yrs[idx[ok_a_s]]
      anc_r <- log(anc_v[idx[ok_a_s]]) - log(base_val[idx[ok_a_s]])
      r_hat <- .drv_interp_log_ratio(anc_yrs, anc_r, yrs[idx[ok_b_s]], interp_m)
      val[idx[ok_b_s]] <- base_val[idx[ok_b_s]] * exp(r_hat)
      val[idx[ok_a_s]] <- anc_v[idx[ok_a_s]]
    }
  }

  list(
    value = val,
    sd_log = rep(NA_real_, n),
    basis = basis_s[grp_id]
  )
}

.drv_integrate_trend <- function(
  yrs_v,
  xb,
  t_lo,
  t_hi,
  anchor_y0,
  idx0,
  pars,
  half_life
) {
  m <- length(yrs_v)
  dist <- pmax(0, t_lo - yrs_v, yrs_v - t_hi)
  step_log <- numeric(m)
  dx_abs <- numeric(m)
  if (m >= 2L) {
    d_mid <- 0.5 * (dist[-m] + dist[-1L])
    phi <- 2^(-d_mid / half_life)
    dt_raw <- yrs_v[-1L] - yrs_v[-m]
    dx_raw <- xb[-1L] - xb[-m]
    step_log[-1L] <- (1 + phi * (pars$beta_obs - 1)) *
      dx_raw +
      phi * pars$mu_obs * dt_raw
    dt_v <- pmax(dt_raw, 1)
    dx_rates <- abs(dx_raw) / dt_v
    dx_abs <- c(dx_rates[[1L]], dx_rates)
  }
  cum_log <- cumsum(step_log)
  log_d <- anchor_y0 + (cum_log - cum_log[[idx0]])

  var_v <- pars$sig_step^2 +
    (pars$se_beta * dx_abs)^2 +
    (pars$se_mu * (1 + dist / half_life))^2

  list(val = exp(log_d), sd_log = sqrt(pmax(var_v, 0)))
}

.drv_fit_ref_trend <- function(yrs, log_b, ok_b, ref_v, half_life, prior_sd) {
  obs <- which(ok_b & is.finite(ref_v))
  t_obs <- yrs[obs]
  x_obs <- log_b[obs]
  y_obs <- log(ref_v[obs])

  tc <- t_obs - mean(t_obs)
  xc <- x_obs - mean(x_obs)
  yc <- y_obs - mean(y_obs)
  rc <- yc - xc

  r_diff <- diff(rc) / pmax(diff(t_obs), 1)
  mad_r <- if (length(r_diff) >= 2L) stats::mad(r_diff) else 0
  s0 <- max(prior_sd, if (is.finite(mad_r)) mad_r else 0)
  lam_b <- (s0 / 0.5)^2
  lam_m <- (s0 / 0.05)^2

  a11 <- sum(xc^2) + lam_b
  a12 <- sum(xc * tc)
  a22 <- sum(tc^2) + lam_m
  det_a <- a11 * a22 - a12^2

  rhs1 <- sum(xc * rc)
  rhs2 <- sum(tc * rc)
  dbeta <- (a22 * rhs1 - a12 * rhs2) / det_a
  mu_raw <- (-a12 * rhs1 + a11 * rhs2) / det_a

  beta_obs <- max(0, min(2, 1 + dbeta))
  mu_obs <- max(-0.15, min(0.15, mu_raw))

  resid <- yc - (beta_obs * xc + mu_obs * tc)
  e_step <- diff(resid) / sqrt(pmax(diff(t_obs), 1))
  sd_e <- if (length(e_step) >= 2L) {
    stats::sd(e_step)
  } else {
    sqrt(sum(resid^2) / max(1, length(obs) - 2L))
  }
  sig_step <- max(prior_sd, if (is.finite(sd_e)) sd_e else 0)

  inv11 <- a22 / det_a
  inv22 <- a11 / det_a
  se_beta <- min(0.5, sig_step * sqrt(max(inv11, 0)))
  se_mu <- min(0.05, sig_step * sqrt(max(inv22, 0)))

  yrs_v <- yrs[ok_b]
  xb <- log_b[ok_b]
  t_lo <- min(t_obs)
  t_hi <- max(t_obs)
  idx0 <- match(t_lo, yrs_v)
  y0 <- y_obs[[which.min(t_obs)]]

  res <- .drv_integrate_trend(
    yrs_v = yrs_v,
    xb = xb,
    t_lo = t_lo,
    t_hi = t_hi,
    anchor_y0 = y0,
    idx0 = idx0,
    pars = list(
      beta_obs = beta_obs,
      mu_obs = mu_obs,
      sig_step = sig_step,
      se_beta = se_beta,
      se_mu = se_mu
    ),
    half_life = half_life
  )

  val <- rep(NA_real_, length(yrs))
  sd_l <- rep(NA_real_, length(yrs))
  val[ok_b] <- res$val
  sd_l[ok_b] <- res$sd_log
  list(
    value = val,
    sd_log = sd_l,
    basis = rep("ref_trend_elasticity", length(yrs))
  )
}

.drv_fit_cov_trend <- function(yrs, log_b, ok_b, half_life, prior_sd) {
  n <- length(yrs)
  val <- rep(NA_real_, n)
  sd_l <- rep(NA_real_, n)
  m <- sum(ok_b)
  if (m == 0L) {
    return(list(
      value = val,
      sd_log = sd_l,
      basis = rep("covariate_trend_var", n)
    ))
  }
  if (m == 1L) {
    val[ok_b] <- exp(log_b[ok_b])
    sd_l[ok_b] <- prior_sd
    return(list(
      value = val,
      sd_log = sd_l,
      basis = rep("covariate_trend_var", n)
    ))
  }

  yrs_v <- yrs[ok_b]
  xb <- log_b[ok_b]
  dt_v <- pmax(diff(yrs_v), 1)
  dx_v <- diff(xb)
  rates <- dx_v / dt_v
  mu_b <- max(-0.15, min(0.15, stats::median(rates)))
  sig_cov <- if (length(rates) >= 2L) stats::mad(rates) else 0
  sig_step <- max(prior_sd, if (is.finite(sig_cov)) sig_cov else 0)

  t_max <- max(yrs_v)
  dist <- pmax(0, t_max - yrs_v)
  step_log <- numeric(m)
  d_mid <- 0.5 * (dist[-m] + dist[-1L])
  phi <- 2^(-d_mid / half_life)
  step_log[-1L] <- phi * dx_v + (1 - phi) * mu_b * dt_v
  cum_log <- cumsum(step_log)
  log_d <- xb[[m]] + (cum_log - cum_log[[m]])

  se_mu <- min(0.05, sig_step / sqrt(max(1, m - 1L)))
  sd_v <- sqrt(sig_step^2 + (se_mu * (1 + dist / half_life))^2)

  val[ok_b] <- exp(log_d)
  sd_l[ok_b] <- sd_v
  list(
    value = val,
    sd_log = sd_l,
    basis = rep("covariate_trend_var", n)
  )
}

.drv_calc_hist_trend_vec <- function(
  work_dt,
  yrs,
  n_ser,
  s_start,
  s_end,
  base_val,
  ref_col,
  half_life,
  prior_sd
) {
  n <- length(yrs)
  ok_b_all <- is.finite(base_val)
  log_b_all <- rep(NA_real_, n)
  log_b_all[ok_b_all] <- log(base_val[ok_b_all])
  ref_all <- if (!is.null(ref_col)) {
    .drv_pos_vec(work_dt[[ref_col]])
  } else {
    NULL
  }

  val_out <- rep(NA_real_, n)
  sd_out <- rep(NA_real_, n)
  basis_out <- rep("covariate_trend_var", n)

  for (s in seq_len(n_ser)) {
    idx <- seq.int(s_start[[s]], s_end[[s]])
    yrs_s <- yrs[idx]
    ok_b_s <- ok_b_all[idx]
    log_b_s <- log_b_all[idx]

    if (!is.null(ref_all)) {
      ref_s <- ref_all[idx]
      if (sum(ok_b_s & is.finite(ref_s)) >= 3L) {
        res <- .drv_fit_ref_trend(
          yrs = yrs_s,
          log_b = log_b_s,
          ok_b = ok_b_s,
          ref_v = ref_s,
          half_life = half_life,
          prior_sd = prior_sd
        )
        val_out[idx] <- res$value
        sd_out[idx] <- res$sd_log
        basis_out[idx] <- "ref_trend_elasticity"
        next
      }
    }

    res <- .drv_fit_cov_trend(
      yrs = yrs_s,
      log_b = log_b_s,
      ok_b = ok_b_s,
      half_life = half_life,
      prior_sd = prior_sd
    )
    val_out[idx] <- res$value
    sd_out[idx] <- res$sd_log
  }

  list(value = val_out, sd_log = sd_out, basis = basis_out)
}

.drv_compute_all_cands <- function(
  work_dt,
  yrs,
  grp_id,
  n_ser,
  s_start,
  s_end,
  candidates,
  cols,
  opt
) {
  n <- nrow(work_dt)
  base_val <- if (!is.null(cols$base_col)) {
    .drv_pos_vec(work_dt[[cols$base_col]])
  } else {
    rep(NA_real_, n)
  }

  out <- stats::setNames(vector("list", length(candidates)), candidates)
  for (cand in candidates) {
    out[[cand]] <- switch(
      cand,
      luh2_baseline = .drv_calc_baseline_vec(base_val, cols$base_col),
      per_capita_land = .drv_calc_per_capita_vec(
        base_val,
        .drv_pos_vec(work_dt[[cols$pop_col]]),
        cols$base_col,
        opt$pop_elasticity
      ),
      grazing_driver = .drv_calc_grazing_vec(work_dt, grp_id, n_ser, cols, opt),
      anchor_backcast = .drv_calc_anchor_vec(
        work_dt,
        yrs,
        grp_id,
        n_ser,
        s_start,
        s_end,
        base_val,
        cols$anc_col,
        cols$ref_col,
        opt$anchor_interp
      ),
      hist_trend_model_var = .drv_calc_hist_trend_vec(
        work_dt,
        yrs,
        n_ser,
        s_start,
        s_end,
        base_val,
        cols$ref_col,
        opt$trend_half_life,
        opt$trend_prior_sd
      )
    )
  }
  out
}

.drv_assemble_wide <- function(work_dt, key_cols, candidates, cand_res) {
  out_list <- as.list(work_dt)[key_cols]
  for (cand in candidates) {
    out_list[[cand]] <- cand_res[[cand]]$value
  }
  if ("hist_trend_model_var" %in% candidates) {
    out_list[["driver_sd_log"]] <- cand_res[["hist_trend_model_var"]]$sd_log
  }
  tibble::new_tibble(out_list, nrow = nrow(work_dt))
}

.drv_assemble_long <- function(work_dt, key_cols, candidates, cand_res) {
  n <- nrow(work_dt)
  cand_ord <- candidates[order(candidates, method = "radix")]
  k <- length(cand_ord)
  out_list <- lapply(as.list(work_dt)[key_cols], rep, times = k)
  out_list[["candidate"]] <- rep(cand_ord, each = n)
  out_list[["driver_value"]] <- unlist(
    lapply(cand_ord, function(cn) cand_res[[cn]]$value),
    use.names = FALSE
  )
  out_list[["driver_sd_log"]] <- unlist(
    lapply(cand_ord, function(cn) cand_res[[cn]]$sd_log),
    use.names = FALSE
  )
  out_list[["driver_basis"]] <- unlist(
    lapply(cand_ord, function(cn) cand_res[[cn]]$basis),
    use.names = FALSE
  )
  tibble::new_tibble(out_list, nrow = n * k)
}

.drv_empty_build <- function(data, time_nm, .by, candidates, fmt) {
  key_cols <- c(.by, time_nm)
  proto <- .panel_as_tibble(data)[0L, key_cols, drop = FALSE]
  if (identical(fmt, "wide")) {
    for (cand in candidates) {
      proto[[cand]] <- numeric(0)
    }
    if ("hist_trend_model_var" %in% candidates) {
      proto$driver_sd_log <- numeric(0)
    }
    return(proto)
  }
  proto$candidate <- character(0)
  proto$driver_value <- numeric(0)
  proto$driver_sd_log <- numeric(0)
  proto$driver_basis <- character(0)
  proto
}

.drv_parse_bench_opts <- function(options, candidates) {
  defaults <- list(
    scenarios = c("backcast", "long_interior"),
    short_len = 3L,
    long_len = 10L,
    backcast_len = 10L,
    mnar_len = 5L,
    min_obs = 12L,
    level = 0.90,
    tolerance_log = 0.25,
    model_options = list(),
    seed = NULL,
    max_series = NULL,
    baseline = "luh2_baseline",
    driver_options = list(),
    use_driver_sd = TRUE
  )
  opt <- .panel_merge_options(options, defaults)
  bm_keys <- c(
    "scenarios",
    "short_len",
    "long_len",
    "backcast_len",
    "mnar_len",
    "min_obs",
    "level",
    "tolerance_log",
    "model_options",
    "seed",
    "max_series"
  )
  bm_parsed <- .bm_parse_options(opt[bm_keys])
  opt[bm_keys] <- bm_parsed

  if (!is.list(opt$driver_options)) {
    cli::cli_abort("{.code options$driver_options} must be a named list.")
  }
  if (!rlang::is_bool(opt$use_driver_sd)) {
    cli::cli_abort("{.code options$use_driver_sd} must be TRUE or FALSE.")
  }

  base_explicit <- "baseline" %in% names(options)
  if (!is.null(opt$baseline)) {
    if (!rlang::is_string(opt$baseline)) {
      cli::cli_abort(
        "{.code options$baseline} must be a single candidate name or NULL."
      )
    }
    if (!(opt$baseline %in% candidates)) {
      if (base_explicit) {
        cli::cli_abort(
          paste0(
            "{.code options$baseline} ({.val {opt$baseline}}) ",
            "must be in {.arg candidates}."
          )
        )
      }
      opt$baseline <- NULL
    }
  }
  opt
}

.drv_classify_drivers <- function(
  drivers,
  data,
  time_nm,
  .by,
  candidates,
  driver_options,
  src_name = if (is.null(drivers)) "data" else "drivers"
) {
  key_cols <- c(.by, time_nm)
  src <- if (is.null(drivers)) data else drivers

  if (!is.data.frame(src)) {
    cli::cli_abort("{.arg {src_name}} must be a data frame or tibble.")
  }
  miss_k <- setdiff(key_cols, names(src))
  if (length(miss_k) > 0L) {
    cli::cli_abort(
      paste0(
        "{cli::qty(length(miss_k))}Column{?s} ",
        "{.val {miss_k}} not found in {.arg {src_name}}."
      ),
      class = "whep_driver_input_error"
    )
  }

  if (all(c("candidate", "driver_value") %in% names(src))) {
    if (nrow(src) > 0L) {
      miss_c <- setdiff(candidates, unique(as.character(src$candidate)))
      if (length(miss_c) > 0L) {
        cli::cli_abort(
          paste0(
            "{cli::qty(length(miss_c))}Candidate{?s} ",
            "{.val {miss_c}} missing from {.arg {src_name}}."
          ),
          class = "whep_driver_input_error"
        )
      }
      dup_k <- c("candidate", key_cols)
      if (
        anyDuplicated(data.table::setDT(as.list(src)[dup_k]), by = dup_k) > 0L
      ) {
        cli::cli_abort(
          "Duplicate {.val {dup_k}} keys found in {.arg {src_name}}."
        )
      }
    }
    return(list(kind = "long", tbl = .panel_as_tibble(src)))
  }

  if (all(candidates %in% names(src))) {
    if (
      nrow(src) > 0L &&
        anyDuplicated(
          data.table::setDT(as.list(src)[key_cols]),
          by = key_cols
        ) >
          0L
    ) {
      cli::cli_abort(
        "Duplicate {.val {key_cols}} keys found in {.arg {src_name}}."
      )
    }
    return(list(kind = "wide", tbl = .panel_as_tibble(src)))
  }

  if (
    nrow(src) > 0L &&
      anyDuplicated(data.table::setDT(as.list(src)[key_cols]), by = key_cols) >
        0L
  ) {
    cli::cli_abort(
      "Duplicate {.val {key_cols}} keys found in {.arg {src_name}}."
    )
  }
  build_opt <- .drv_parse_build_opts(driver_options)
  .drv_resolve_cols(src, candidates, build_opt)
  list(kind = "raw", tbl = .panel_as_tibble(src), from_data = is.null(drivers))
}

.drv_match_keys <- function(target_df, src_df, key_cols) {
  if (nrow(src_df) == 0L) {
    return(rep(NA_integer_, nrow(target_df)))
  }
  tgt_dt <- data.table::setDT(as.list(target_df)[key_cols])
  src_dt <- data.table::setDT(as.list(src_df)[key_cols])
  src_dt[tgt_dt, on = key_cols, which = TRUE]
}

.drv_attach_prebuilt <- function(sorted, drv_info, cand, key_cols, use_sd) {
  out <- sorted

  if (identical(drv_info$kind, "long")) {
    sub <- drv_info$tbl[drv_info$tbl$candidate == cand, , drop = FALSE]
    hit <- .drv_match_keys(sorted, sub, key_cols)
    out[["..whep_drv_val"]] <- as.numeric(sub$driver_value[hit])
    sd_vec <- if (use_sd && rlang::has_name(sub, "driver_sd_log")) {
      as.numeric(sub$driver_sd_log[hit])
    } else {
      rep(NA_real_, nrow(out))
    }
  } else {
    sub <- drv_info$tbl
    hit <- .drv_match_keys(sorted, sub, key_cols)
    out[["..whep_drv_val"]] <- as.numeric(sub[[cand]][hit])
    sd_vec <- if (
      use_sd &&
        identical(cand, "hist_trend_model_var") &&
        rlang::has_name(sub, "driver_sd_log")
    ) {
      as.numeric(sub$driver_sd_log[hit])
    } else {
      rep(NA_real_, nrow(out))
    }
  }

  has_sd <- any(is.finite(sd_vec) & sd_vec > 0)
  if (has_sd) {
    out[["..whep_drv_sd"]] <- sd_vec
  }
  list(df = out, has_sd = has_sd)
}

.drv_merge_raw_covs <- function(sorted, drv_info, key_cols, val_nm) {
  if (isTRUE(drv_info$from_data)) {
    return(sorted)
  }
  cov_cols <- setdiff(names(drv_info$tbl), c(key_cols, val_nm))
  if (length(cov_cols) == 0L) {
    return(sorted)
  }
  hit <- .drv_match_keys(sorted, drv_info$tbl, key_cols)
  out <- sorted
  for (col in cov_cols) {
    out[[col]] <- drv_info$tbl[[col]][hit]
  }
  out
}

.drv_mask_train_col <- function(sorted, series_info, scenario, val_nm, opt) {
  mask_len <- .bm_scenario_len(scenario, opt)
  min_need <- max(opt$min_obs, mask_len + 6L)
  train_v <- as.numeric(sorted[[val_nm]])

  elig_k <- which(series_info$n_pos >= min_need)
  if (length(elig_k) == 0L) {
    return(train_v)
  }

  is_contig <- isTRUE(series_info$contiguous)
  if (is_contig) {
    pos_rows <- series_info$pos_rows
    pos_starts <- series_info$pos_starts
    pos_ends <- series_info$pos_ends
  }

  for (k in elig_k) {
    pos_idx <- if (is_contig) {
      pos_rows[seq.int(pos_starts[[k]], pos_ends[[k]])]
    } else {
      series_info$pos_by_series[[k]]
    }
    m_rows <- .bm_select_mask_rows(
      pos_idx = pos_idx,
      val_vec = series_info$val_vec,
      scenario = scenario,
      mask_len = mask_len
    )
    train_v[m_rows] <- NA_real_
  }
  train_v
}

.drv_bm_opts_for_cand <- function(opt, scenarios, has_sd) {
  m_opts <- opt$model_options
  m_opts$proxy_col <- "..whep_drv_val"
  if (has_sd) {
    m_opts$proxy_sd_col <- "..whep_drv_sd"
  } else {
    m_opts$proxy_sd_col <- NULL
  }
  list(
    scenarios = scenarios,
    short_len = opt$short_len,
    long_len = opt$long_len,
    backcast_len = opt$backcast_len,
    mnar_len = opt$mnar_len,
    min_obs = opt$min_obs,
    level = opt$level,
    tolerance_log = opt$tolerance_log,
    model_options = m_opts,
    seed = opt$seed,
    max_series = opt$max_series
  )
}

.drv_eval_one_bm <- function(
  work_df,
  val_nm,
  time_nm,
  .by,
  cand,
  base_method,
  bm_opts
) {
  val_sym <- rlang::sym(val_nm)
  time_sym <- rlang::sym(time_nm)
  bm <- benchmark_panel_model(
    data = work_df,
    value_col = !!val_sym,
    time_col = !!time_sym,
    .by = .by,
    methods = base_method,
    options = bm_opts
  )
  if (nrow(bm$summary) == 0L) {
    return(NULL)
  }

  sum_tbl <- bm$summary |>
    dplyr::mutate(candidate = cand, base_method = base_method) |>
    dplyr::select(
      "scenario",
      "candidate",
      "base_method",
      dplyr::everything(),
      -"method"
    )
  dist_tbl <- bm$by_distance |>
    dplyr::mutate(candidate = cand, base_method = base_method) |>
    dplyr::select(
      "scenario",
      "candidate",
      "base_method",
      dplyr::everything(),
      -"method"
    )
  cap_tbl <- bm$horizon_caps |>
    dplyr::mutate(candidate = cand, base_method = base_method) |>
    dplyr::select("scenario", "candidate", "base_method", "horizon_cap")
  cell_tbl <- bm$cell_errors |>
    dplyr::mutate(
      method = cand,
      candidate = cand,
      base_method = base_method
    ) |>
    dplyr::select(
      "scenario",
      "method",
      "candidate",
      "base_method",
      dplyr::everything()
    )

  list(
    summary = sum_tbl,
    by_distance = dist_tbl,
    horizon_caps = cap_tbl,
    cell_errors = cell_tbl
  )
}

.drv_eval_raw_candidate <- function(
  raw_df,
  series_info,
  val_nm,
  time_nm,
  .by,
  cand,
  base_method,
  opt
) {
  key_cols <- c(.by, time_nm)
  time_sym <- rlang::sym(time_nm)
  target_aware <- cand %in% c("anchor_backcast", "hist_trend_model_var")

  if (!target_aware) {
    drv_tbl <- build_backcast_drivers(
      data = raw_df,
      time_col = !!time_sym,
      .by = .by,
      candidates = cand,
      options = utils::modifyList(opt$driver_options, list(format = "long"))
    )
    prep <- .drv_attach_prebuilt(
      raw_df,
      list(kind = "long", tbl = drv_tbl),
      cand,
      key_cols,
      opt$use_driver_sd
    )
    bm_opts <- .drv_bm_opts_for_cand(opt, opt$scenarios, prep$has_sd)
    return(list(.drv_eval_one_bm(
      prep$df,
      val_nm,
      time_nm,
      .by,
      cand,
      base_method,
      bm_opts
    )))
  }

  sc_res <- vector("list", length(opt$scenarios))
  for (i in seq_along(opt$scenarios)) {
    sc <- opt$scenarios[[i]]
    sc_df <- raw_df
    sc_df[["..whep_train_val"]] <- .drv_mask_train_col(
      raw_df,
      series_info,
      sc,
      val_nm,
      opt
    )
    ref_override <- if (is.null(opt$driver_options$ref_col)) {
      list(format = "long", ref_col = "..whep_train_val")
    } else {
      list(format = "long")
    }
    drv_opts <- utils::modifyList(opt$driver_options, ref_override)
    drv_tbl <- build_backcast_drivers(
      data = sc_df,
      time_col = !!time_sym,
      .by = .by,
      candidates = cand,
      options = drv_opts
    )
    prep <- .drv_attach_prebuilt(
      raw_df,
      list(kind = "long", tbl = drv_tbl),
      cand,
      key_cols,
      opt$use_driver_sd
    )
    bm_opts <- .drv_bm_opts_for_cand(opt, sc, prep$has_sd)
    sc_res[[i]] <- .drv_eval_one_bm(
      prep$df,
      val_nm,
      time_nm,
      .by,
      cand,
      base_method,
      bm_opts
    )
  }
  sc_res
}

.drv_run_benchmark <- function(
  data,
  val_nm,
  time_nm,
  .by,
  drv_info,
  candidates,
  base_method,
  opt
) {
  key_cols <- c(.by, time_nm)
  ord <- do.call(order, lapply(key_cols, .panel_col_val, df = data))
  sorted <- .panel_as_tibble(data)[ord, , drop = FALSE]

  raw_df <- if (identical(drv_info$kind, "raw")) {
    .drv_merge_raw_covs(sorted, drv_info, key_cols, val_nm)
  } else {
    NULL
  }
  series_info <- if (!is.null(raw_df)) {
    .bm_prepare_series_info(raw_df, val_nm, .by, opt)
  } else {
    NULL
  }

  all_res <- list()
  for (cand in candidates) {
    if (identical(drv_info$kind, "raw")) {
      pieces <- .drv_eval_raw_candidate(
        raw_df = raw_df,
        series_info = series_info,
        val_nm = val_nm,
        time_nm = time_nm,
        .by = .by,
        cand = cand,
        base_method = base_method,
        opt = opt
      )
      all_res <- c(all_res, pieces)
    } else {
      prep <- .drv_attach_prebuilt(
        sorted,
        drv_info,
        cand,
        key_cols,
        opt$use_driver_sd
      )
      bm_opts <- .drv_bm_opts_for_cand(opt, opt$scenarios, prep$has_sd)
      all_res[[length(all_res) + 1L]] <- .drv_eval_one_bm(
        prep$df,
        val_nm,
        time_nm,
        .by,
        cand,
        base_method,
        bm_opts
      )
    }
  }

  non_null <- Filter(Negate(is.null), all_res)
  if (length(non_null) == 0L) {
    return(.drv_empty_benchmark(sorted, time_nm, .by, drivers = drv_info$tbl))
  }

  sum_tbl <- dplyr::bind_rows(purrr::map(non_null, "summary")) |>
    dplyr::arrange(.data$scenario, .data$mean_mae_log, .data$candidate) |>
    tibble::as_tibble() |>
    whep_carry_access(data, drv_info$tbl)
  dist_tbl <- dplyr::bind_rows(purrr::map(non_null, "by_distance")) |>
    dplyr::arrange(.data$scenario, .data$candidate, .data$distance) |>
    tibble::as_tibble() |>
    whep_carry_access(data, drv_info$tbl)
  cap_tbl <- dplyr::bind_rows(purrr::map(non_null, "horizon_caps")) |>
    dplyr::arrange(.data$scenario, .data$candidate) |>
    tibble::as_tibble() |>
    whep_carry_access(data, drv_info$tbl)
  cell_tbl <- dplyr::bind_rows(purrr::map(non_null, "cell_errors")) |>
    tibble::as_tibble() |>
    whep_carry_access(data, drv_info$tbl)
  delta_tbl <- .drv_build_delta(sum_tbl, cap_tbl, opt$baseline) |>
    whep_carry_access(data, drv_info$tbl)

  structure(
    list(
      summary = sum_tbl,
      by_distance = dist_tbl,
      horizon_caps = cap_tbl,
      delta_vs_baseline = delta_tbl,
      cell_errors = cell_tbl
    ),
    class = c("whep_driver_benchmark", "whep_panel_benchmark")
  )
}

.drv_build_delta <- function(summary_tbl, horizon_tbl, baseline) {
  joined <- dplyr::left_join(
    summary_tbl,
    horizon_tbl[, c("scenario", "candidate", "horizon_cap"), drop = FALSE],
    by = c("scenario", "candidate")
  )

  if (is.null(baseline) || !(baseline %in% joined$candidate)) {
    return(tibble::tibble(
      scenario = joined$scenario,
      candidate = joined$candidate,
      baseline = rep(NA_character_, nrow(joined)),
      delta_mean_mae_log = rep(NA_real_, nrow(joined)),
      delta_med_mae_log = rep(NA_real_, nrow(joined)),
      delta_med_mase = rep(NA_real_, nrow(joined)),
      delta_mean_crps = rep(NA_real_, nrow(joined)),
      delta_horizon_cap = rep(NA_integer_, nrow(joined)),
      rel_mae_change_pct = rep(NA_real_, nrow(joined))
    ))
  }

  base_rows <- joined[joined$candidate == baseline, , drop = FALSE]
  hit <- match(joined$scenario, base_rows$scenario)
  is_base <- joined$candidate == baseline

  d_mean_mae <- joined$mean_mae_log - base_rows$mean_mae_log[hit]
  d_med_mae <- joined$med_mae_log - base_rows$med_mae_log[hit]
  d_mase <- joined$med_mase - base_rows$med_mase[hit]
  d_crps <- joined$mean_crps - base_rows$mean_crps[hit]
  d_cap <- as.integer(joined$horizon_cap - base_rows$horizon_cap[hit])

  d_mean_mae[is_base & is.finite(joined$mean_mae_log)] <- 0
  d_med_mae[is_base & is.finite(joined$med_mae_log)] <- 0
  d_mase[is_base & is.finite(joined$med_mase)] <- 0
  d_crps[is_base & is.finite(joined$mean_crps)] <- 0
  d_cap[is_base & is.finite(joined$horizon_cap)] <- 0L

  base_mae <- base_rows$mean_mae_log[hit]
  rel_pct <- ifelse(
    is.finite(base_mae) & base_mae > 0,
    100 * d_mean_mae / base_mae,
    ifelse(is_base & is.finite(base_mae), 0, NA_real_)
  )

  tibble::tibble(
    scenario = joined$scenario,
    candidate = joined$candidate,
    baseline = rep(baseline, nrow(joined)),
    delta_mean_mae_log = d_mean_mae,
    delta_med_mae_log = d_med_mae,
    delta_med_mase = d_mase,
    delta_mean_crps = d_crps,
    delta_horizon_cap = d_cap,
    rel_mae_change_pct = rel_pct
  ) |>
    dplyr::arrange(.data$scenario, .data$delta_mean_mae_log, .data$candidate)
}

.drv_empty_benchmark <- function(data, time_nm, .by, drivers = NULL) {
  key_cols <- c(.by, time_nm)
  key_proto <- .panel_as_tibble(data)[0L, key_cols, drop = FALSE]

  cell_errors <- tibble::tibble(
    scenario = character(0),
    method = character(0),
    candidate = character(0),
    base_method = character(0)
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
          candidate = character(0),
          base_method = character(0),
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
        data,
        drivers
      ),
      by_distance = whep_carry_access(
        tibble::tibble(
          scenario = character(0),
          candidate = character(0),
          base_method = character(0),
          distance = integer(0),
          n_cells = integer(0),
          med_abs_log_err = numeric(0),
          rms_log_err = numeric(0),
          coverage = numeric(0),
          within_tolerance = logical(0)
        ),
        data,
        drivers
      ),
      horizon_caps = whep_carry_access(
        tibble::tibble(
          scenario = character(0),
          candidate = character(0),
          base_method = character(0),
          horizon_cap = integer(0)
        ),
        data,
        drivers
      ),
      delta_vs_baseline = whep_carry_access(
        tibble::tibble(
          scenario = character(0),
          candidate = character(0),
          baseline = character(0),
          delta_mean_mae_log = numeric(0),
          delta_med_mae_log = numeric(0),
          delta_med_mase = numeric(0),
          delta_mean_crps = numeric(0),
          delta_horizon_cap = integer(0),
          rel_mae_change_pct = numeric(0)
        ),
        data,
        drivers
      ),
      cell_errors = whep_carry_access(cell_errors, data, drivers)
    ),
    class = c("whep_driver_benchmark", "whep_panel_benchmark")
  )
}
