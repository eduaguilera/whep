# Offline litter-quality and humification C:N drift sensitivity diagnostic
# (whep#903). Quantifies how power-law or linear sensitivity of humification
# fractions to litter C:N drift shifts humified carbon inputs, transient SOC
# trajectories, and steady-state SOC stocks relative to constant-h baselines
# without changing any default in build_carbon_balance() (Policy 18).

#' Adjust humification fractions for litter C:N drift
#'
#' @description
#' Maps baseline humification fractions (`h_base`) under a reference litter C:N
#' ratio (`cn_ref`) to adjusted humification fractions under time-varying litter
#' C:N ratios (`cn_ratio`) using an explicit user-supplied `sensitivity`.
#'
#' WHEP currently holds humification fractions constant in
#' [residue_humification] and [build_carbon_balance()] because no universal
#' empirical humification-C:N elasticity is established in the package
#' (whep#903). This function therefore takes `sensitivity` with no default value
#' so every sensitivity assumption stays explicit at the call site.
#'
#' Two response forms are supported:
#' - `"power"`: `h_raw = h_base * (cn_ratio / cn_ref)^sensitivity`.
#' - `"linear"`: `h_raw = h_base * (1 + sensitivity * (cn_ratio / cn_ref - 1))`.
#'
#' Under both forms, `sensitivity = 0` or `cn_ratio == cn_ref` returns exact
#' identity (`h_adjusted == h_base`) whenever `h_base` lies within `bounds`.
#' Negative `sensitivity` lowers humification when `cn_ratio > cn_ref`;
#' positive `sensitivity` raises humification when `cn_ratio > cn_ref`. Values
#' outside `bounds` are clamped and flagged in `clamped`.
#'
#' @param h_base Numeric vector of baseline humification fractions in `[0, 1]`
#'   (dimensionless, kg humified C per kg input C).
#' @param cn_ratio Numeric vector of strictly positive litter C:N mass ratios
#'   (dimensionless, g C per g N).
#' @param cn_ref Numeric scalar or vector of strictly positive reference litter
#'   C:N mass ratios corresponding to `h_base`.
#' @param sensitivity Explicit finite numeric scalar or vector giving the
#'   elasticity (`response = "power"`) or relative slope (`response = "linear"`)
#'   of humification with respect to relative C:N change. Required with no
#'   default.
#' @param response Functional form: `"power"` (default) or `"linear"`.
#' @param bounds Numeric vector of length 2 giving `[lower, upper]` clamping
#'   bounds for `h_adjusted`, with `0 <= bounds[1] <= bounds[2] <= 1`. Defaults
#'   to `c(0, 1)`.
#'
#' @return A tibble with one row per recycled input element and columns:
#' - `h_base`: Recycled baseline humification fraction.
#' - `cn_ratio`: Recycled litter C:N ratio.
#' - `cn_rel_change`: Relative C:N shift `(cn_ratio - cn_ref) / cn_ref`.
#' - `h_adjusted`: Adjusted humification fraction clamped to `bounds`.
#' - `h_rel_change`: Relative humification shift
#'   `(h_adjusted - h_base) / h_base` (`NA_real_` where `h_base == 0`).
#' - `clamped`: Logical indicator, `TRUE` where the unclamped value fell outside
#'   `bounds`.
#'
#' @export
#'
#' @examples
#' adjust_humification_for_cn(
#'   h_base = 0.325,
#'   cn_ratio = c(66.97, 70.03, 71.44),
#'   cn_ref = 66.97,
#'   sensitivity = -0.5,
#'   response = "power"
#' )
adjust_humification_for_cn <- function(
  h_base,
  cn_ratio,
  cn_ref,
  sensitivity,
  response = c("power", "linear"),
  bounds = c(0, 1)
) {
  response <- rlang::arg_match(response)
  .chc_validate_adjust_args(
    h_base = h_base,
    cn_ratio = cn_ratio,
    cn_ref = cn_ref,
    sensitivity = sensitivity,
    bounds = bounds
  )
  rec <- .chc_recycle_adjust_inputs(h_base, cn_ratio, cn_ref, sensitivity)
  if (rec$n == 0L) {
    return(.chc_empty_adjust_tbl())
  }
  .chc_compute_adjusted_h(
    h_base = rec$h_base,
    cn_ratio = rec$cn_ratio,
    cn_ref = rec$cn_ref,
    sensitivity = rec$sensitivity,
    response = response,
    bounds = bounds
  )
}

#' Diagnose SOC sensitivity to humification C:N drift
#'
#' @description
#' Sweeps explicit user-supplied humification sensitivity values over a tidy
#' soil-organic-carbon (SOC) panel to compare constant-`h` (`sensitivity = 0`)
#' trajectories against C:N-responsive humification across multi-decadal or
#' centennial horizons (whep#903).
#'
#' Each series evolves a first-order humified carbon pool
#' `dS / dt = h(t) * c_input_t_ha(t) - k_rate(t) * S` using exact exponential
#' step integration over each interval `dt_yr`:
#' `S_end = S_start * exp(-k * dt) + (H / k) * (1 - exp(-k * dt))` for `k > 0`,
#' and `S_end = S_start + H * dt` for `k == 0`, where `H = h_adjusted * c_input`
#' and `dt_yr = 1` for the opening year and `diff(year)` for later rows. Every
#' step conserves carbon mass exactly:
#' `S_end - S_start == humified_c_t_ha * dt_yr - mineralized_c_t_ha`.
#'
#' This diagnostic is strictly offline and additive; it does not alter
#' [build_carbon_balance()] defaults or any published output (Policy 18). The
#' default `sensitivities = c(-1, -0.5, 0, 0.5)` is an exploratory bracket
#' spanning negative, neutral, and positive responses rather than an empirical
#' parameterisation.
#'
#' @param soc_panel Data frame or tibble containing `year`, `land_use`,
#'   `c_input_t_ha` (annual total carbon input in t C per ha per yr, equal to
#'   Mg C per ha per yr), `h_base` (baseline humification fraction in `[0, 1]`),
#'   `k_rate` (effective annual mineralization rate in `yr^-1`, non-negative),
#'   and `cn_ratio` (strictly positive litter C:N mass ratio). Optional spatial
#'   key columns (`polity_code`, `cell_id`, `cell`, `lon`, `lat`) are preserved
#'   as series keys when present. An optional non-negative `soc_init_t_ha`
#'   column overrides `init_soc` with each series' first-year opening stock.
#' @param cn_ref Optional single strictly positive reference litter C:N ratio
#'   applied to all series. Defaults to `NULL`, which uses each series' earliest
#'   year `cn_ratio` as its reference.
#' @param sensitivities Non-empty finite numeric vector of sensitivity values to
#'   evaluate via [adjust_humification_for_cn()]. Defaults to
#'   `c(-1, -0.5, 0, 0.5)` as an illustrative exploratory bracket. The
#'   constant-`h` (`sensitivity = 0`) trajectory is always computed internally
#'   as the baseline comparator even when `0` is omitted from `sensitivities`.
#' @param response Functional form passed to [adjust_humification_for_cn()]:
#'   `"power"` (default) or `"linear"`.
#' @param bounds Numeric vector of length 2 passed to
#'   [adjust_humification_for_cn()]. Defaults to `c(0, 1)`.
#' @param init_soc Opening SOC stock rule when `soc_init_t_ha` is absent from
#'   `soc_panel`: `"equilibrium"` (default) opens each `(series, sensitivity)`
#'   at its own opening-year steady state `h_adjusted[1] * c_input[1] / k[1]`
#'   (matching `build_carbon_balance(init = "own_equilibrium")`, and identical
#'   across sensitivities whenever `cn_ref = NULL` or `cn_ratio[1] == cn_ref`);
#'   `"shared_baseline"` opens every sensitivity at the constant-`h` opening
#'   steady state `h_base[1] * c_input[1] / k[1]`.
#'
#' @return A named list of three tibbles:
#' - `series`: One row per `(spatial_keys..., land_use, sensitivity)` with
#'   `start_year`, `end_year`, `n_years`, `cn_ref`, `cn_start`, `cn_end`,
#'   `cn_rel_change_end`, `h_base_end`, `h_adj_end`, `n_clamped`,
#'   `soc_init_t_ha`, `baseline_final_soc_t_ha`, `final_soc_t_ha`,
#'   `final_soc_diff_t_ha`, `final_soc_diff_pct`,
#'   `baseline_cum_humified_c_t_ha`, `cum_humified_c_t_ha`,
#'   `cum_humified_c_diff_t_ha`, `cum_humified_c_diff_pct`,
#'   `baseline_steady_state_t_ha`, `steady_state_t_ha`, and
#'   `steady_state_ratio`.
#' - `summary`: One row per `(land_use, sensitivity)` aggregating series-level
#'   final SOC shifts, cumulative humified C differences, steady-state shift
#'   ratios, and clamped row counts.
#' - `trajectories`: Annual panel per `(spatial_keys..., land_use, year,
#'   sensitivity)` with `dt_yr`, `c_input_t_ha`, `cn_ratio`, `cn_rel_change`,
#'   `h_base`, `h_adjusted`, `clamped`, `humified_c_t_ha`,
#'   `mineralized_c_t_ha`, `soc_t_ha`, `soc_eq_t_ha`, `soc_diff_t_ha`, and
#'   `soc_diff_pct`.
#'
#' @export
#'
#' @examples
#' years <- 1901L:2000L
#' panel <- tibble::tibble(
#'   polity_code = "GLOBAL",
#'   year = years,
#'   land_use = "natural",
#'   c_input_t_ha = 5.3,
#'   h_base = 0.325,
#'   k_rate = 0.02,
#'   cn_ratio = seq(66.97, 71.44, length.out = length(years))
#' )
#' diag_res <- diagnose_humification_cn_drift(panel)
#' diag_res$summary[, c(
#'   "land_use",
#'   "sensitivity",
#'   "mean_final_soc_diff_pct",
#'   "mean_steady_state_ratio"
#' )]
diagnose_humification_cn_drift <- function(
  soc_panel,
  cn_ref = NULL,
  sensitivities = c(-1, -0.5, 0, 0.5),
  response = c("power", "linear"),
  bounds = c(0, 1),
  init_soc = c("equilibrium", "shared_baseline")
) {
  response <- rlang::arg_match(response)
  init_soc <- rlang::arg_match(init_soc)
  .chc_validate_drift_args(
    soc_panel = soc_panel,
    cn_ref = cn_ref,
    sensitivities = sensitivities,
    bounds = bounds
  )

  spatial_cols <- .chc_spatial_cols(soc_panel)
  sens_vals <- unique(as.double(sensitivities))

  if (nrow(soc_panel) == 0L) {
    return(.chc_empty_drift_result(soc_panel, spatial_cols))
  }

  panel_clean <- .chc_normalize_panel(soc_panel, spatial_cols)
  groups <- .chc_split_series(panel_clean, spatial_cols)
  runs <- lapply(
    groups,
    .chc_run_series,
    spatial_cols = spatial_cols,
    cn_ref = cn_ref,
    sens_vals = sens_vals,
    response = response,
    bounds = bounds,
    init_soc = init_soc
  )

  series_tbl <- dplyr::bind_rows(lapply(runs, `[[`, "series"))
  traj_tbl <- dplyr::bind_rows(lapply(runs, `[[`, "trajectories"))
  summary_tbl <- .chc_summarise_land_use(series_tbl, response)

  list(
    series = series_tbl,
    summary = summary_tbl,
    trajectories = traj_tbl
  )
}

# -- Private helpers ----------------------------------------------------------

.chc_known_spatial_cols <- function() {
  c("polity_code", "cell_id", "cell", "lon", "lat")
}

.chc_required_panel_cols <- function() {
  c("year", "land_use", "c_input_t_ha", "h_base", "k_rate", "cn_ratio")
}

.chc_spatial_cols <- function(soc_panel) {
  known <- .chc_known_spatial_cols()
  names(soc_panel)[names(soc_panel) %in% known]
}

.chc_validate_bounds <- function(bounds) {
  bad <- !is.numeric(bounds) ||
    length(bounds) != 2L ||
    any(!is.finite(bounds)) ||
    bounds[[1L]] < 0 ||
    bounds[[2L]] > 1 ||
    bounds[[1L]] > bounds[[2L]]
  if (bad) {
    cli::cli_abort(
      c(
        "{.arg bounds} must be a length-2 finite numeric vector with
         {.code 0 <= bounds[1] <= bounds[2] <= 1}."
      ),
      class = "whep_chc_invalid_bounds"
    )
  }
  invisible(NULL)
}

.chc_validate_numeric_vec <- function(x, arg_name) {
  if (is.null(x) || !is.numeric(x) || any(!is.finite(x))) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a finite numeric vector.",
      class = "whep_chc_invalid_arg"
    )
  }
  invisible(NULL)
}

.chc_validate_adjust_args <- function(
  h_base,
  cn_ratio,
  cn_ref,
  sensitivity,
  bounds
) {
  if (missing(sensitivity) || is.null(sensitivity)) {
    cli::cli_abort(
      c(
        "{.arg sensitivity} must be supplied explicitly.",
        i = "WHEP has no hardcoded empirical humification-C:N elasticity
             (whep#903)."
      ),
      class = "whep_chc_invalid_arg"
    )
  }
  .chc_validate_bounds(bounds)
  .chc_validate_numeric_vec(h_base, "h_base")
  .chc_validate_numeric_vec(cn_ratio, "cn_ratio")
  .chc_validate_numeric_vec(cn_ref, "cn_ref")
  .chc_validate_numeric_vec(sensitivity, "sensitivity")

  if (any(h_base < 0 | h_base > 1)) {
    cli::cli_abort(
      "{.arg h_base} values must lie in {.code [0, 1]}.",
      class = "whep_chc_invalid_range"
    )
  }
  if (any(cn_ratio <= 0)) {
    cli::cli_abort(
      "{.arg cn_ratio} values must be strictly positive ({.code > 0}).",
      class = "whep_chc_invalid_range"
    )
  }
  if (any(cn_ref <= 0)) {
    cli::cli_abort(
      "{.arg cn_ref} values must be strictly positive ({.code > 0}).",
      class = "whep_chc_invalid_range"
    )
  }
  invisible(NULL)
}

.chc_recycle_adjust_inputs <- function(h_base, cn_ratio, cn_ref, sensitivity) {
  lens <- c(
    h_base = length(h_base),
    cn_ratio = length(cn_ratio),
    cn_ref = length(cn_ref),
    sensitivity = length(sensitivity)
  )
  if (any(lens == 0L)) {
    if (any(lens > 1L)) {
      cli::cli_abort(
        c(
          "Incompatible input lengths in {.fn adjust_humification_for_cn}.",
          i = "Zero-length inputs can only combine with length-0 or length-1
               inputs."
        ),
        class = "whep_chc_length_mismatch"
      )
    }
    return(list(
      n = 0L,
      h_base = numeric(),
      cn_ratio = numeric(),
      cn_ref = numeric(),
      sensitivity = numeric()
    ))
  }

  non_one <- unique(lens[lens != 1L])
  if (length(non_one) > 1L) {
    cli::cli_abort(
      c(
        "Incompatible input lengths in {.fn adjust_humification_for_cn}.",
        i = "All inputs must have length 1 or a single shared length."
      ),
      class = "whep_chc_length_mismatch"
    )
  }
  n <- if (length(non_one) == 0L) 1L else non_one[[1L]]
  list(
    n = n,
    h_base = .chc_rep_to(as.double(h_base), n),
    cn_ratio = .chc_rep_to(as.double(cn_ratio), n),
    cn_ref = .chc_rep_to(as.double(cn_ref), n),
    sensitivity = .chc_rep_to(as.double(sensitivity), n)
  )
}

.chc_rep_to <- function(x, n) {
  if (length(x) == n) x else rep(x, n)
}

.chc_empty_adjust_tbl <- function() {
  tibble::tibble(
    h_base = numeric(),
    cn_ratio = numeric(),
    cn_rel_change = numeric(),
    h_adjusted = numeric(),
    h_rel_change = numeric(),
    clamped = logical()
  )
}

.chc_compute_adjusted_h <- function(
  h_base,
  cn_ratio,
  cn_ref,
  sensitivity,
  response,
  bounds
) {
  cn_rel_change <- (cn_ratio - cn_ref) / cn_ref
  h_raw <- if (identical(response, "power")) {
    h_base * (cn_ratio / cn_ref)^sensitivity
  } else {
    h_base * (1 + sensitivity * cn_rel_change)
  }
  h_adjusted <- pmin(pmax(h_raw, bounds[[1L]]), bounds[[2L]])
  clamped <- (h_raw < bounds[[1L]]) | (h_raw > bounds[[2L]])
  h_rel_change <- ifelse(h_base > 0, (h_adjusted - h_base) / h_base, NA_real_)

  tibble::tibble(
    h_base = h_base,
    cn_ratio = cn_ratio,
    cn_rel_change = cn_rel_change,
    h_adjusted = h_adjusted,
    h_rel_change = h_rel_change,
    clamped = clamped
  )
}

.chc_validate_drift_args <- function(soc_panel, cn_ref, sensitivities, bounds) {
  if (!is.data.frame(soc_panel)) {
    cli::cli_abort(
      "{.arg soc_panel} must be a data frame or tibble.",
      class = "whep_chc_invalid_arg"
    )
  }
  .chc_validate_bounds(bounds)

  if (!is.null(cn_ref)) {
    bad_ref <- !is.numeric(cn_ref) ||
      length(cn_ref) != 1L ||
      !is.finite(cn_ref) ||
      cn_ref <= 0
    if (bad_ref) {
      cli::cli_abort(
        "{.arg cn_ref} must be {.code NULL} or a single positive finite
         number.",
        class = "whep_chc_invalid_range"
      )
    }
  }

  bad_sens <- is.null(sensitivities) ||
    !is.numeric(sensitivities) ||
    length(sensitivities) == 0L ||
    any(!is.finite(sensitivities))
  if (bad_sens) {
    cli::cli_abort(
      "{.arg sensitivities} must be a non-empty finite numeric vector.",
      class = "whep_chc_invalid_arg"
    )
  }

  req <- .chc_required_panel_cols()
  missing_cols <- req[!rlang::has_name(soc_panel, req)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      c(
        "{.arg soc_panel} is missing required column{?s}:
         {.field {missing_cols}}."
      ),
      class = "whep_chc_missing_cols"
    )
  }

  if (nrow(soc_panel) > 0L) {
    .chc_validate_panel_values(soc_panel)
  }
  invisible(NULL)
}

.chc_validate_panel_values <- function(soc_panel) {
  yr <- soc_panel[["year"]]
  if (!is.numeric(yr) || any(!is.finite(yr)) || any(yr != floor(yr))) {
    cli::cli_abort(
      "{.field year} must contain finite integer-valued years.",
      class = "whep_chc_invalid_panel"
    )
  }

  lu <- soc_panel[["land_use"]]
  if (!(is.character(lu) || is.factor(lu)) || any(is.na(lu))) {
    cli::cli_abort(
      "{.field land_use} must be a non-missing character or factor column.",
      class = "whep_chc_invalid_panel"
    )
  }

  spatial_cols <- .chc_spatial_cols(soc_panel)
  has_na_spatial <- vapply(
    spatial_cols,
    function(col) any(is.na(soc_panel[[col]])),
    logical(1L)
  )
  if (any(has_na_spatial)) {
    bad_cols <- spatial_cols[has_na_spatial]
    cli::cli_abort(
      "Spatial key column{?s} {.field {bad_cols}} must not contain
       {.code NA}.",
      class = "whep_chc_invalid_panel"
    )
  }

  .chc_check_panel_num(soc_panel, "c_input_t_ha", min_val = 0)
  .chc_check_panel_num(soc_panel, "h_base", min_val = 0, max_val = 1)
  .chc_check_panel_num(soc_panel, "k_rate", min_val = 0)
  .chc_check_panel_num(soc_panel, "cn_ratio", min_val = 0, strict_min = TRUE)
  if (rlang::has_name(soc_panel, "soc_init_t_ha")) {
    .chc_check_panel_num(soc_panel, "soc_init_t_ha", min_val = 0)
  }
  invisible(NULL)
}

.chc_check_panel_num <- function(
  df,
  col,
  min_val = -Inf,
  max_val = Inf,
  strict_min = FALSE
) {
  x <- df[[col]]
  if (!is.numeric(x) || any(!is.finite(x))) {
    cli::cli_abort(
      "{.field {col}} must contain finite numeric values.",
      class = "whep_chc_invalid_panel"
    )
  }
  below <- if (strict_min) any(x <= min_val) else any(x < min_val)
  if (below || any(x > max_val)) {
    cli::cli_abort(
      "{.field {col}} contains values outside its valid physical range.",
      class = "whep_chc_invalid_panel"
    )
  }
  invisible(NULL)
}

.chc_normalize_panel <- function(soc_panel, spatial_cols) {
  out <- tibble::as_tibble(soc_panel)
  out[["year"]] <- as.integer(out[["year"]])
  out[["land_use"]] <- as.character(out[["land_use"]])
  out[["c_input_t_ha"]] <- as.double(out[["c_input_t_ha"]])
  out[["h_base"]] <- as.double(out[["h_base"]])
  out[["k_rate"]] <- as.double(out[["k_rate"]])
  out[["cn_ratio"]] <- as.double(out[["cn_ratio"]])
  if (rlang::has_name(out, "soc_init_t_ha")) {
    out[["soc_init_t_ha"]] <- as.double(out[["soc_init_t_ha"]])
  }
  keep <- c(
    spatial_cols,
    .chc_required_panel_cols(),
    if (rlang::has_name(out, "soc_init_t_ha")) "soc_init_t_ha"
  )
  out[, keep, drop = FALSE]
}

.chc_split_series <- function(panel, spatial_cols) {
  key_cols <- c(spatial_cols, "land_use")
  key_vals <- lapply(key_cols, function(col) as.character(panel[[col]]))
  composite <- do.call(paste, c(key_vals, list(sep = "\r")))
  idx_list <- split(seq_len(nrow(panel)), factor(composite, unique(composite)))
  lapply(idx_list, function(idx) panel[idx, , drop = FALSE])
}

.chc_run_series <- function(
  df,
  spatial_cols,
  cn_ref,
  sens_vals,
  response,
  bounds,
  init_soc
) {
  ord <- order(df[["year"]])
  df <- df[ord, , drop = FALSE]
  yr <- df[["year"]]
  if (anyDuplicated(yr) > 0L) {
    cli::cli_abort(
      "Duplicate {.field year} values found within a single series.",
      class = "whep_chc_duplicate_year"
    )
  }

  n <- nrow(df)
  dt_yr <- if (n == 1L) 1 else c(1, as.double(diff(yr)))
  series_cn_ref <- if (is.null(cn_ref)) {
    df[["cn_ratio"]][[1L]]
  } else {
    as.double(cn_ref)
  }
  supplied_init <- if (rlang::has_name(df, "soc_init_t_ha")) {
    df[["soc_init_t_ha"]][[1L]]
  } else {
    NULL
  }

  base_sim <- .chc_simulate_trajectory(
    df = df,
    dt_yr = dt_yr,
    cn_ref = series_cn_ref,
    sensitivity = 0,
    response = response,
    bounds = bounds,
    init_soc = init_soc,
    supplied_init = supplied_init,
    base_init = NULL
  )

  per_sens <- lapply(
    sens_vals,
    .chc_eval_sensitivity,
    df = df,
    spatial_cols = spatial_cols,
    dt_yr = dt_yr,
    cn_ref = series_cn_ref,
    response = response,
    bounds = bounds,
    init_soc = init_soc,
    supplied_init = supplied_init,
    base_sim = base_sim
  )

  list(
    series = dplyr::bind_rows(lapply(per_sens, `[[`, "series")),
    trajectories = dplyr::bind_rows(lapply(per_sens, `[[`, "trajectory"))
  )
}

.chc_eval_sensitivity <- function(
  s,
  df,
  spatial_cols,
  dt_yr,
  cn_ref,
  response,
  bounds,
  init_soc,
  supplied_init,
  base_sim
) {
  sim <- if (s == 0) {
    base_sim
  } else {
    .chc_simulate_trajectory(
      df = df,
      dt_yr = dt_yr,
      cn_ref = cn_ref,
      sensitivity = s,
      response = response,
      bounds = bounds,
      init_soc = init_soc,
      supplied_init = supplied_init,
      base_init = base_sim$soc_init
    )
  }

  n <- nrow(df)
  soc_diff <- sim$soc_t_ha - base_sim$soc_t_ha
  soc_diff_pct <- ifelse(
    base_sim$soc_t_ha > 0,
    100 * soc_diff / base_sim$soc_t_ha,
    NA_real_
  )

  base_final <- base_sim$soc_t_ha[[n]]
  final_soc <- sim$soc_t_ha[[n]]
  final_diff <- final_soc - base_final
  final_diff_pct <- if (base_final > 0) {
    100 * final_diff / base_final
  } else {
    NA_real_
  }

  base_cum_h <- sum(base_sim$humified_c_t_ha * dt_yr)
  cum_h <- sum(sim$humified_c_t_ha * dt_yr)
  cum_h_diff <- cum_h - base_cum_h
  cum_h_diff_pct <- if (base_cum_h > 0) {
    100 * cum_h_diff / base_cum_h
  } else {
    NA_real_
  }

  base_ss <- base_sim$soc_eq_t_ha[[n]]
  ss <- sim$soc_eq_t_ha[[n]]
  ss_ratio <- if (!is.na(base_ss) && base_ss > 0) ss / base_ss else NA_real_

  key_row <- df[1L, c(spatial_cols, "land_use"), drop = FALSE]
  series_row <- dplyr::bind_cols(
    key_row,
    tibble::tibble(
      sensitivity = s,
      response = response,
      start_year = df[["year"]][[1L]],
      end_year = df[["year"]][[n]],
      n_years = as.integer(n),
      cn_ref = cn_ref,
      cn_start = df[["cn_ratio"]][[1L]],
      cn_end = df[["cn_ratio"]][[n]],
      cn_rel_change_end = sim$adj$cn_rel_change[[n]],
      h_base_end = df[["h_base"]][[n]],
      h_adj_end = sim$adj$h_adjusted[[n]],
      n_clamped = as.integer(sum(sim$adj$clamped)),
      soc_init_t_ha = sim$soc_init,
      baseline_final_soc_t_ha = base_final,
      final_soc_t_ha = final_soc,
      final_soc_diff_t_ha = final_diff,
      final_soc_diff_pct = final_diff_pct,
      baseline_cum_humified_c_t_ha = base_cum_h,
      cum_humified_c_t_ha = cum_h,
      cum_humified_c_diff_t_ha = cum_h_diff,
      cum_humified_c_diff_pct = cum_h_diff_pct,
      baseline_steady_state_t_ha = base_ss,
      steady_state_t_ha = ss,
      steady_state_ratio = ss_ratio
    )
  )

  traj_tbl <- dplyr::bind_cols(
    df[, c(spatial_cols, "land_use", "year"), drop = FALSE],
    tibble::tibble(
      sensitivity = rep(s, n),
      dt_yr = dt_yr,
      c_input_t_ha = df[["c_input_t_ha"]],
      cn_ratio = df[["cn_ratio"]],
      cn_rel_change = sim$adj$cn_rel_change,
      h_base = sim$adj$h_base,
      h_adjusted = sim$adj$h_adjusted,
      clamped = sim$adj$clamped,
      humified_c_t_ha = sim$humified_c_t_ha,
      mineralized_c_t_ha = sim$mineralized_c_t_ha,
      soc_t_ha = sim$soc_t_ha,
      soc_eq_t_ha = sim$soc_eq_t_ha,
      soc_diff_t_ha = soc_diff,
      soc_diff_pct = soc_diff_pct
    )
  )

  list(series = series_row, trajectory = traj_tbl)
}

.chc_simulate_trajectory <- function(
  df,
  dt_yr,
  cn_ref,
  sensitivity,
  response,
  bounds,
  init_soc,
  supplied_init,
  base_init
) {
  adj <- .chc_compute_adjusted_h(
    h_base = df[["h_base"]],
    cn_ratio = df[["cn_ratio"]],
    cn_ref = rep(cn_ref, nrow(df)),
    sensitivity = rep(sensitivity, nrow(df)),
    response = response,
    bounds = bounds
  )
  c_in <- df[["c_input_t_ha"]]
  k_rate <- df[["k_rate"]]
  humified_c <- c_in * adj$h_adjusted
  soc_eq <- ifelse(k_rate > 0, humified_c / k_rate, NA_real_)

  soc_init <- .chc_resolve_soc_init(
    supplied_init = supplied_init,
    init_soc = init_soc,
    soc_eq_first = soc_eq[[1L]],
    base_init = base_init
  )
  march <- .chc_march_soc(soc_init, humified_c, k_rate, dt_yr)

  list(
    adj = adj,
    soc_init = soc_init,
    humified_c_t_ha = humified_c,
    mineralized_c_t_ha = march$mineralized_c_t_ha,
    soc_t_ha = march$soc_t_ha,
    soc_eq_t_ha = soc_eq
  )
}

.chc_resolve_soc_init <- function(
  supplied_init,
  init_soc,
  soc_eq_first,
  base_init
) {
  if (!is.null(supplied_init)) {
    return(supplied_init)
  }
  if (identical(init_soc, "shared_baseline") && !is.null(base_init)) {
    return(base_init)
  }
  if (is.na(soc_eq_first)) {
    cli::cli_abort(
      c(
        "Opening-year {.field k_rate} is 0, so equilibrium SOC is undefined.",
        i = "Supply a positive opening-year {.field k_rate} or add a
             {.field soc_init_t_ha} column to {.arg soc_panel}."
      ),
      class = "whep_chc_zero_k_init"
    )
  }
  soc_eq_first
}

.chc_march_soc <- function(soc_init, humified_c, k_rate, dt_yr) {
  n <- length(humified_c)
  if (n == 0L) {
    return(list(soc_t_ha = numeric(), mineralized_c_t_ha = numeric()))
  }
  x <- k_rate * dt_yr
  decay_frac <- -expm1(-x)
  retain <- exp(-x)
  gain <- ifelse(
    k_rate > 0,
    (humified_c / k_rate) * decay_frac,
    humified_c * dt_yr
  )
  acc <- purrr::accumulate(
    seq_len(n),
    function(prev_soc, i) prev_soc * retain[[i]] + gain[[i]],
    .init = soc_init
  )
  soc_end <- as.double(unlist(acc[-1L], use.names = FALSE))
  soc_start <- c(soc_init, soc_end[-n])
  min_c <- ifelse(
    k_rate > 0,
    soc_start * decay_frac + humified_c * (dt_yr - decay_frac / k_rate),
    0
  )
  list(soc_t_ha = soc_end, mineralized_c_t_ha = min_c)
}

.chc_summarise_land_use <- function(series_tbl, response) {
  key <- paste(
    series_tbl[["land_use"]],
    series_tbl[["sensitivity"]],
    sep = "\r"
  )
  idx_list <- split(seq_len(nrow(series_tbl)), factor(key, unique(key)))
  rows <- lapply(idx_list, function(idx) {
    sub <- series_tbl[idx, , drop = FALSE]
    tibble::tibble(
      land_use = sub[["land_use"]][[1L]],
      sensitivity = sub[["sensitivity"]][[1L]],
      response = response,
      n_series = as.integer(nrow(sub)),
      mean_cn_rel_change_end = .chc_safe_mean(sub[["cn_rel_change_end"]]),
      mean_final_soc_diff_t_ha = .chc_safe_mean(sub[["final_soc_diff_t_ha"]]),
      median_final_soc_diff_t_ha = .chc_safe_median(
        sub[["final_soc_diff_t_ha"]]
      ),
      mean_final_soc_diff_pct = .chc_safe_mean(sub[["final_soc_diff_pct"]]),
      median_final_soc_diff_pct = .chc_safe_median(sub[["final_soc_diff_pct"]]),
      mean_cum_humified_c_diff_t_ha = .chc_safe_mean(
        sub[["cum_humified_c_diff_t_ha"]]
      ),
      mean_steady_state_ratio = .chc_safe_mean(sub[["steady_state_ratio"]]),
      n_clamped_rows = as.integer(sum(sub[["n_clamped"]]))
    )
  })
  dplyr::bind_rows(rows)
}

.chc_safe_mean <- function(x) {
  vals <- x[!is.na(x)]
  if (length(vals) == 0L) NA_real_ else mean(vals)
}

.chc_safe_median <- function(x) {
  vals <- x[!is.na(x)]
  if (length(vals) == 0L) NA_real_ else stats::median(vals)
}

.chc_empty_drift_result <- function(soc_panel, spatial_cols) {
  spatial_proto <- tibble::as_tibble(soc_panel[0L, spatial_cols, drop = FALSE])
  series_empty <- dplyr::bind_cols(
    spatial_proto,
    tibble::tibble(
      land_use = character(),
      sensitivity = numeric(),
      response = character(),
      start_year = integer(),
      end_year = integer(),
      n_years = integer(),
      cn_ref = numeric(),
      cn_start = numeric(),
      cn_end = numeric(),
      cn_rel_change_end = numeric(),
      h_base_end = numeric(),
      h_adj_end = numeric(),
      n_clamped = integer(),
      soc_init_t_ha = numeric(),
      baseline_final_soc_t_ha = numeric(),
      final_soc_t_ha = numeric(),
      final_soc_diff_t_ha = numeric(),
      final_soc_diff_pct = numeric(),
      baseline_cum_humified_c_t_ha = numeric(),
      cum_humified_c_t_ha = numeric(),
      cum_humified_c_diff_t_ha = numeric(),
      cum_humified_c_diff_pct = numeric(),
      baseline_steady_state_t_ha = numeric(),
      steady_state_t_ha = numeric(),
      steady_state_ratio = numeric()
    )
  )
  summary_empty <- tibble::tibble(
    land_use = character(),
    sensitivity = numeric(),
    response = character(),
    n_series = integer(),
    mean_cn_rel_change_end = numeric(),
    mean_final_soc_diff_t_ha = numeric(),
    median_final_soc_diff_t_ha = numeric(),
    mean_final_soc_diff_pct = numeric(),
    median_final_soc_diff_pct = numeric(),
    mean_cum_humified_c_diff_t_ha = numeric(),
    mean_steady_state_ratio = numeric(),
    n_clamped_rows = integer()
  )
  traj_empty <- dplyr::bind_cols(
    spatial_proto,
    tibble::tibble(
      land_use = character(),
      year = integer(),
      sensitivity = numeric(),
      dt_yr = numeric(),
      c_input_t_ha = numeric(),
      cn_ratio = numeric(),
      cn_rel_change = numeric(),
      h_base = numeric(),
      h_adjusted = numeric(),
      clamped = logical(),
      humified_c_t_ha = numeric(),
      mineralized_c_t_ha = numeric(),
      soc_t_ha = numeric(),
      soc_eq_t_ha = numeric(),
      soc_diff_t_ha = numeric(),
      soc_diff_pct = numeric()
    )
  )
  list(
    series = series_empty,
    summary = summary_empty,
    trajectories = traj_empty
  )
}
