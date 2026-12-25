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
    empty <- .chc_empty_drift_result(soc_panel, spatial_cols)
    return(lapply(empty, whep_carry_access, soc_panel))
  }

  panel_clean <- .chc_normalize_panel(soc_panel, spatial_cols)
  res <- .chc_run_panel_vec(
    panel_clean = panel_clean,
    spatial_cols = spatial_cols,
    cn_ref = cn_ref,
    sens_vals = sens_vals,
    response = response,
    bounds = bounds,
    init_soc = init_soc
  )
  summary_tbl <- .chc_summarise_land_use(res$series, response)

  list(
    series = whep_carry_access(res$series, soc_panel),
    summary = whep_carry_access(summary_tbl, soc_panel),
    trajectories = whep_carry_access(res$trajectories, soc_panel)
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

.chc_raw_h <- function(
  h_base,
  cn_ratio_rel,
  cn_rel_change,
  sensitivity,
  response
) {
  h_raw <- if (identical(response, "power")) {
    h_base * cn_ratio_rel^sensitivity
  } else {
    h_base * (1 + sensitivity * cn_rel_change)
  }
  zero_h <- h_base == 0
  if (any(zero_h)) {
    h_raw[zero_h] <- 0
  }
  if (length(sensitivity) == 1L) {
    if (sensitivity == 0) {
      h_raw <- h_base
    }
  } else {
    zero_s <- sensitivity == 0
    if (any(zero_s)) {
      h_raw[zero_s] <- h_base[zero_s]
    }
  }
  h_raw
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
  h_raw <- .chc_raw_h(
    h_base = h_base,
    cn_ratio_rel = cn_ratio / cn_ref,
    cn_rel_change = cn_rel_change,
    sensitivity = sensitivity,
    response = response
  )
  h_adjusted <- pmin(pmax(h_raw, bounds[[1L]]), bounds[[2L]])
  clamped <- (h_raw < bounds[[1L]]) | (h_raw > bounds[[2L]])
  h_rel_change <- data.table::fifelse(
    h_base > 0,
    (h_adjusted - h_base) / h_base,
    NA_real_
  )

  tibble::new_tibble(
    list(
      h_base = h_base,
      cn_ratio = cn_ratio,
      cn_rel_change = cn_rel_change,
      h_adjusted = h_adjusted,
      h_rel_change = h_rel_change,
      clamped = clamped
    ),
    nrow = length(h_base)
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

.chc_run_panel_vec <- function(
  panel_clean,
  spatial_cols,
  cn_ref,
  sens_vals,
  response,
  bounds,
  init_soc
) {
  key_cols <- c(spatial_cols, "land_use")
  gid_raw <- vctrs::vec_group_id(panel_clean[, key_cols, drop = FALSE])
  ord <- order(gid_raw, panel_clean[["year"]], method = "radix")

  gid <- gid_raw[ord]
  yr <- panel_clean[["year"]][ord]
  c_in <- panel_clean[["c_input_t_ha"]][ord]
  h_base <- panel_clean[["h_base"]][ord]
  k_rate <- panel_clean[["k_rate"]][ord]
  cn_ratio <- panel_clean[["cn_ratio"]][ord]
  n_tot <- length(gid)

  if (n_tot == 1L) {
    starts <- 1L
    n_yr <- 1L
    ends <- 1L
    dt_yr <- 1
  } else {
    same_grp <- gid[-1L] == gid[-n_tot]
    if (any(same_grp & yr[-1L] == yr[-n_tot])) {
      cli::cli_abort(
        "Duplicate {.field year} values found within a single series.",
        class = "whep_chc_duplicate_year"
      )
    }
    starts <- c(1L, which(!same_grp) + 1L)
    n_yr <- diff(c(starts, n_tot + 1L))
    ends <- starts + n_yr - 1L
    dt_yr <- c(1, as.double(yr[-1L] - yr[-n_tot]))
    dt_yr[starts] <- 1
  }
  n_grp <- length(starts)

  series_cn_ref <- if (is.null(cn_ref)) {
    cn_ratio[starts]
  } else {
    rep.int(as.double(cn_ref), n_grp)
  }
  cn_ref_row <- rep.int(series_cn_ref, n_yr)
  cn_ratio_rel <- cn_ratio / cn_ref_row
  cn_rel_change <- (cn_ratio - cn_ref_row) / cn_ref_row

  x <- k_rate * dt_yr
  decay_frac <- -expm1(-x)
  retain <- exp(-x)
  pos_k <- k_rate > 0
  supplied_init <- if (rlang::has_name(panel_clean, "soc_init_t_ha")) {
    panel_clean[["soc_init_t_ha"]][ord[starts]]
  } else {
    NULL
  }

  ctx <- list(
    h_base = h_base,
    cn_ratio_rel = cn_ratio_rel,
    cn_rel_change = cn_rel_change,
    c_in = c_in,
    k_rate = k_rate,
    dt_yr = dt_yr,
    decay_frac = decay_frac,
    retain = retain,
    pos_k = pos_k,
    starts = starts,
    n_yr = n_yr,
    response = response,
    bounds = bounds,
    init_soc = init_soc,
    supplied_init = supplied_init
  )

  base_sim <- .chc_sim_panel(ctx, sensitivity = 0, base_init = NULL)
  base_final <- base_sim$soc_t_ha[ends]
  base_ss <- base_sim$soc_eq_t_ha[ends]
  base_cum_h <- unname(
    rowsum(base_sim$humified_c_t_ha * dt_yr, gid, reorder = FALSE)[, 1L]
  )

  n_sens <- length(sens_vals)
  sims <- lapply(sens_vals, function(s) {
    if (s == 0) {
      base_sim
    } else {
      .chc_sim_panel(ctx, sensitivity = s, base_init = base_sim$soc_init)
    }
  })

  series_tbl <- .chc_build_series_tbl(
    panel_clean = panel_clean,
    spatial_cols = spatial_cols,
    ord = ord,
    gid = gid,
    starts = starts,
    ends = ends,
    n_yr = n_yr,
    yr = yr,
    cn_ratio = cn_ratio,
    h_base = h_base,
    dt_yr = dt_yr,
    series_cn_ref = series_cn_ref,
    cn_rel_change = cn_rel_change,
    sens_vals = sens_vals,
    response = response,
    sims = sims,
    base_final = base_final,
    base_cum_h = base_cum_h,
    base_ss = base_ss
  )

  traj_tbl <- .chc_build_traj_tbl(
    panel_clean = panel_clean,
    spatial_cols = spatial_cols,
    ord = ord,
    gid = gid,
    yr = yr,
    dt_yr = dt_yr,
    c_in = c_in,
    cn_ratio = cn_ratio,
    cn_rel_change = cn_rel_change,
    h_base = h_base,
    sens_vals = sens_vals,
    sims = sims,
    base_soc = base_sim$soc_t_ha
  )

  list(series = series_tbl, trajectories = traj_tbl)
}

.chc_sim_panel <- function(ctx, sensitivity, base_init) {
  h_raw <- .chc_raw_h(
    h_base = ctx$h_base,
    cn_ratio_rel = ctx$cn_ratio_rel,
    cn_rel_change = ctx$cn_rel_change,
    sensitivity = sensitivity,
    response = ctx$response
  )
  lo <- ctx$bounds[[1L]]
  hi <- ctx$bounds[[2L]]
  h_adj <- pmin(pmax(h_raw, lo), hi)
  clamped <- (h_raw < lo) | (h_raw > hi)

  humified_c <- ctx$c_in * h_adj
  soc_eq <- data.table::fifelse(ctx$pos_k, humified_c / ctx$k_rate, NA_real_)
  soc_init <- .chc_resolve_soc_init_vec(
    supplied_init = ctx$supplied_init,
    init_soc = ctx$init_soc,
    soc_eq_first = soc_eq[ctx$starts],
    base_init = base_init
  )
  march <- .chc_march_soc_vec(
    soc_init = soc_init,
    humified_c = humified_c,
    k_rate = ctx$k_rate,
    dt_yr = ctx$dt_yr,
    decay_frac = ctx$decay_frac,
    retain = ctx$retain,
    pos_k = ctx$pos_k,
    starts = ctx$starts,
    n_yr = ctx$n_yr
  )

  list(
    h_adjusted = h_adj,
    clamped = clamped,
    soc_init = soc_init,
    humified_c_t_ha = humified_c,
    mineralized_c_t_ha = march$mineralized_c_t_ha,
    soc_t_ha = march$soc_t_ha,
    soc_eq_t_ha = soc_eq
  )
}

.chc_resolve_soc_init_vec <- function(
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
  if (anyNA(soc_eq_first)) {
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

.chc_march_soc_vec <- function(
  soc_init,
  humified_c,
  k_rate,
  dt_yr,
  decay_frac,
  retain,
  pos_k,
  starts,
  n_yr
) {
  n_tot <- length(humified_c)
  gain <- data.table::fifelse(
    pos_k,
    (humified_c / k_rate) * decay_frac,
    humified_c * dt_yr
  )
  soc_end <- numeric(n_tot)
  max_t <- max(n_yr)
  cur <- as.double(soc_init)

  if (all(n_yr == max_t)) {
    idx <- starts
    for (step_i in seq_len(max_t)) {
      cur <- cur * retain[idx] + gain[idx]
      soc_end[idx] <- cur
      idx <- idx + 1L
    }
  } else {
    alive <- seq_along(n_yr)
    for (step_i in seq_len(max_t)) {
      alive <- alive[n_yr[alive] >= step_i]
      idx <- starts[alive] + (step_i - 1L)
      cur[alive] <- cur[alive] * retain[idx] + gain[idx]
      soc_end[idx] <- cur[alive]
    }
  }

  soc_start <- if (n_tot == 1L) {
    soc_init
  } else {
    out_s <- c(0, soc_end[-n_tot])
    out_s[starts] <- soc_init
    out_s
  }
  min_c <- data.table::fifelse(
    pos_k,
    soc_start * decay_frac + humified_c * (dt_yr - decay_frac / k_rate),
    0
  )
  list(soc_t_ha = soc_end, mineralized_c_t_ha = min_c)
}

.chc_build_series_tbl <- function(
  panel_clean,
  spatial_cols,
  ord,
  gid,
  starts,
  ends,
  n_yr,
  yr,
  cn_ratio,
  h_base,
  dt_yr,
  series_cn_ref,
  cn_rel_change,
  sens_vals,
  response,
  sims,
  base_final,
  base_cum_h,
  base_ss
) {
  n_grp <- length(starts)
  n_sens <- length(sens_vals)
  n_out <- n_grp * n_sens
  rep_g <- rep(seq_len(n_grp), each = n_sens)
  perm_s <- rep_g + rep.int((seq_len(n_sens) - 1L) * n_grp, n_grp)

  h_adj_end_v <- unlist(
    lapply(sims, function(sm) sm$h_adjusted[ends]),
    use.names = FALSE
  )[perm_s]
  n_clamped_v <- unlist(
    lapply(sims, function(sm) {
      if (!any(sm$clamped)) {
        integer(n_grp)
      } else {
        as.integer(unname(
          rowsum(as.integer(sm$clamped), gid, reorder = FALSE)[, 1L]
        ))
      }
    }),
    use.names = FALSE
  )[perm_s]
  soc_init_v <- unlist(
    lapply(sims, `[[`, "soc_init"),
    use.names = FALSE
  )[perm_s]
  final_soc_v <- unlist(
    lapply(sims, function(sm) sm$soc_t_ha[ends]),
    use.names = FALSE
  )[perm_s]
  cum_h_v <- unlist(
    lapply(sims, function(sm) {
      unname(rowsum(sm$humified_c_t_ha * dt_yr, gid, reorder = FALSE)[, 1L])
    }),
    use.names = FALSE
  )[perm_s]
  ss_v <- unlist(
    lapply(sims, function(sm) sm$soc_eq_t_ha[ends]),
    use.names = FALSE
  )[perm_s]

  bf_rep <- base_final[rep_g]
  bc_rep <- base_cum_h[rep_g]
  bss_rep <- base_ss[rep_g]

  final_diff <- final_soc_v - bf_rep
  final_diff_pct <- data.table::fifelse(
    bf_rep > 0,
    100 * final_diff / bf_rep,
    NA_real_
  )
  cum_h_diff <- cum_h_v - bc_rep
  cum_h_diff_pct <- data.table::fifelse(
    bc_rep > 0,
    100 * cum_h_diff / bc_rep,
    NA_real_
  )
  ss_ratio <- data.table::fifelse(
    !is.na(bss_rep) & bss_rep > 0,
    ss_v / bss_rep,
    NA_real_
  )

  key_cols <- c(spatial_cols, "land_use")
  key_idx <- ord[starts][rep_g]
  out_cols <- lapply(key_cols, function(col) panel_clean[[col]][key_idx])
  names(out_cols) <- key_cols

  rest_cols <- list(
    sensitivity = rep.int(sens_vals, n_grp),
    response = rep.int(response, n_out),
    start_year = yr[starts][rep_g],
    end_year = yr[ends][rep_g],
    n_years = as.integer(n_yr[rep_g]),
    cn_ref = series_cn_ref[rep_g],
    cn_start = cn_ratio[starts][rep_g],
    cn_end = cn_ratio[ends][rep_g],
    cn_rel_change_end = cn_rel_change[ends][rep_g],
    h_base_end = h_base[ends][rep_g],
    h_adj_end = h_adj_end_v,
    n_clamped = n_clamped_v,
    soc_init_t_ha = soc_init_v,
    baseline_final_soc_t_ha = bf_rep,
    final_soc_t_ha = final_soc_v,
    final_soc_diff_t_ha = final_diff,
    final_soc_diff_pct = final_diff_pct,
    baseline_cum_humified_c_t_ha = bc_rep,
    cum_humified_c_t_ha = cum_h_v,
    cum_humified_c_diff_t_ha = cum_h_diff,
    cum_humified_c_diff_pct = cum_h_diff_pct,
    baseline_steady_state_t_ha = bss_rep,
    steady_state_t_ha = ss_v,
    steady_state_ratio = ss_ratio
  )

  tibble::new_tibble(c(out_cols, rest_cols), nrow = n_out)
}

.chc_build_traj_tbl <- function(
  panel_clean,
  spatial_cols,
  ord,
  gid,
  yr,
  dt_yr,
  c_in,
  cn_ratio,
  cn_rel_change,
  h_base,
  sens_vals,
  sims,
  base_soc
) {
  n_tot <- length(gid)
  n_sens <- length(sens_vals)
  n_out <- n_tot * n_sens

  stack_g <- rep.int(gid, n_sens)
  stack_s <- rep(seq_len(n_sens), each = n_tot)
  stack_t <- rep.int(seq_len(n_tot), n_sens)
  perm_t <- order(stack_g, stack_s, stack_t, method = "radix")

  row_idx <- stack_t[perm_t]
  orig_idx <- ord[row_idx]

  key_cols <- c(spatial_cols, "land_use")
  out_cols <- lapply(key_cols, function(col) panel_clean[[col]][orig_idx])
  names(out_cols) <- key_cols

  soc_v <- unlist(lapply(sims, `[[`, "soc_t_ha"), use.names = FALSE)[perm_t]
  base_soc_rep <- base_soc[row_idx]
  soc_diff <- soc_v - base_soc_rep
  soc_diff_pct <- data.table::fifelse(
    base_soc_rep > 0,
    100 * soc_diff / base_soc_rep,
    NA_real_
  )

  rest_cols <- list(
    year = yr[row_idx],
    sensitivity = sens_vals[stack_s[perm_t]],
    dt_yr = dt_yr[row_idx],
    c_input_t_ha = c_in[row_idx],
    cn_ratio = cn_ratio[row_idx],
    cn_rel_change = cn_rel_change[row_idx],
    h_base = h_base[row_idx],
    h_adjusted = unlist(
      lapply(sims, `[[`, "h_adjusted"),
      use.names = FALSE
    )[perm_t],
    clamped = unlist(lapply(sims, `[[`, "clamped"), use.names = FALSE)[perm_t],
    humified_c_t_ha = unlist(
      lapply(sims, `[[`, "humified_c_t_ha"),
      use.names = FALSE
    )[perm_t],
    mineralized_c_t_ha = unlist(
      lapply(sims, `[[`, "mineralized_c_t_ha"),
      use.names = FALSE
    )[perm_t],
    soc_t_ha = soc_v,
    soc_eq_t_ha = unlist(
      lapply(sims, `[[`, "soc_eq_t_ha"),
      use.names = FALSE
    )[perm_t],
    soc_diff_t_ha = soc_diff,
    soc_diff_pct = soc_diff_pct
  )

  tibble::new_tibble(c(out_cols, rest_cols), nrow = n_out)
}

.chc_summarise_land_use <- function(series_tbl, response) {
  gid <- vctrs::vec_group_id(
    series_tbl[, c("land_use", "sensitivity"), drop = FALSE]
  )
  idx_list <- split(seq_len(nrow(series_tbl)), gid)
  first_idx <- vapply(idx_list, `[[`, integer(1L), 1L, USE.NAMES = FALSE)
  n_g <- length(idx_list)

  cn_rel <- series_tbl[["cn_rel_change_end"]]
  fs_diff <- series_tbl[["final_soc_diff_t_ha"]]
  fs_pct <- series_tbl[["final_soc_diff_pct"]]
  ch_diff <- series_tbl[["cum_humified_c_diff_t_ha"]]
  ss_rat <- series_tbl[["steady_state_ratio"]]
  n_cl <- series_tbl[["n_clamped"]]

  tibble::new_tibble(
    list(
      land_use = series_tbl[["land_use"]][first_idx],
      sensitivity = series_tbl[["sensitivity"]][first_idx],
      response = rep.int(response, n_g),
      n_series = as.integer(lengths(idx_list, use.names = FALSE)),
      mean_cn_rel_change_end = vapply(
        idx_list,
        function(i) .chc_safe_mean(cn_rel[i]),
        numeric(1L),
        USE.NAMES = FALSE
      ),
      mean_final_soc_diff_t_ha = vapply(
        idx_list,
        function(i) .chc_safe_mean(fs_diff[i]),
        numeric(1L),
        USE.NAMES = FALSE
      ),
      median_final_soc_diff_t_ha = vapply(
        idx_list,
        function(i) .chc_safe_median(fs_diff[i]),
        numeric(1L),
        USE.NAMES = FALSE
      ),
      mean_final_soc_diff_pct = vapply(
        idx_list,
        function(i) .chc_safe_mean(fs_pct[i]),
        numeric(1L),
        USE.NAMES = FALSE
      ),
      median_final_soc_diff_pct = vapply(
        idx_list,
        function(i) .chc_safe_median(fs_pct[i]),
        numeric(1L),
        USE.NAMES = FALSE
      ),
      mean_cum_humified_c_diff_t_ha = vapply(
        idx_list,
        function(i) .chc_safe_mean(ch_diff[i]),
        numeric(1L),
        USE.NAMES = FALSE
      ),
      mean_steady_state_ratio = vapply(
        idx_list,
        function(i) .chc_safe_mean(ss_rat[i]),
        numeric(1L),
        USE.NAMES = FALSE
      ),
      n_clamped_rows = vapply(
        idx_list,
        function(i) as.integer(sum(n_cl[i])),
        integer(1L),
        USE.NAMES = FALSE
      )
    ),
    nrow = n_g
  )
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
