#' Calculate LMDI decomposition.
#'
#' @description
#'   Performs LMDI (Log Mean Divisia Index) decomposition analysis with
#'   flexible identity parsing, automatic factor detection, and support for
#'   multiple periods and groupings. Supports sectoral decomposition using
#'   bracket notation for both summing and grouping operations.
#'
#' @details
#'   The LMDI method decomposes changes in a target variable into contributions
#'   from multiple factors using logarithmic mean weights. This implementation
#'   supports:
#'
#'   **Flexible identity specification:**
#'   - Automatic factor detection from identity string.
#'   - Support for ratio calculations (implicit division).
#'   - Sectoral aggregation with `[]` notation.
#'
#'   **Period analysis:**
#'   The function can decompose changes over single or multiple periods.
#'   Periods are defined by consecutive pairs in the `periods` vector.
#'
#'   **Grouping capabilities:**
#'   Use `.by` to perform separate decompositions for different
#'   groups (e.g., countries, regions) while maintaining consistent factor
#'   structure.
#'
#' @section Identity Syntax:
#'   The identity parameter uses a special syntax to define decomposition:
#'
#'   **Basic format:** `"target:factor1*factor2*factor3"`
#'
#'   **Simple decomposition (no sectors):**
#'   - Basic: `"emissions:gdp*(emissions/gdp)"`
#'   - Complete: `"emissions:(emissions/gdp)*(gdp/population)*population"`
#'
#'   **Understanding bracket notation:**
#'
#'   Square brackets `[]` specify variables to sum across categories, enabling
#'   structural decomposition. The bracket aggregates values BEFORE calculating
#'   ratios.
#'
#'   **Single-level structural decomposition:**
#'   - `"emissions:activity*(activity[sector]/activity)*(emissions[sector]/activity[sector])"`
#'   - Creates 3 factors: Activity level, Sectoral structure, Sectoral
#'     intensity.
#'
#'   **Multi-level structural decomposition:**
#'   - Two levels: `"emissions:activity*(activity[sector]/activity)*(activity[sector+fuel]/activity[sector])*(emissions[sector+fuel]/activity[sector+fuel])"`
#'   - Creates 4 factors: Activity level, Sector structure, Fuel structure,
#'     Sectoral-fuel intensity.
#'
#' @section Data Requirements:
#'   The input data frame must contain:
#'   - All variables mentioned in the identity.
#'   - The time variable (default: "year").
#'   - Grouping variables if using `.by`.
#'   - No missing values in key variables for decomposition periods.
#'
#'   The panel is balanced (and smoothed, with `rolling_mean`) over its key
#'   columns: every non-numeric column, the bracket selectors and the `.by`
#'   columns. Any other numeric column is carried along as a value and is
#'   not a key, so a numeric identifier that must keep its series apart
#'   belongs in `.by` or a selector.
#'
#' @param data A data frame containing the variables for decomposition. Must
#'   include all variables specified in the identity, time variable, and any
#'   grouping variables.
#' @param identity Character. Decomposition identity in format
#'   `"target:factor1*factor2*..."`. The target appears before the colon,
#'   factors after, separated by asterisks. Supports explicit ratios with
#'   `/` and structural decomposition with `[]`.
#' @param identity_labels Character vector. Custom labels for factors
#'   to use in output instead of variable names. The first element labels
#'   the target, and subsequent elements label each factor in order.
#'   Default: NULL uses variable names as-is.
#' @param time_var Unquoted name of the time variable column in the data.
#'   Default: `year`. Must be numeric or coercible to numeric.
#' @param periods Numeric vector. Years defining analysis periods. Each
#'   consecutive pair defines one period. Default: NULL uses all available
#'   years.
#' @param periods_2 Numeric vector. Additional period specification for
#'   complex multi-period analyses. Default: NULL.
#' @param .by Character vector. Grouping variables for performing
#'   separate decompositions. Default: NULL (single decomposition for all
#'   data).
#' @param rolling_mean Numeric. Window size for rolling mean smoothing
#'   applied before decomposition. Default: 1 (no smoothing).
#' @param output_format Character. Format of output data frame. Options:
#'   `"clean"` (default) or `"total"`.
#' @param verbose Logical. If TRUE (default), prints progress messages during
#'   decomposition.
#' @param zero_method Character. How zero values are handled, since the
#'   logarithmic mean weight is undefined at zero. Missing values (including
#'   rows added when balancing the panel) are treated as zeros by both
#'   methods. One of:
#'   - `"limit"` (default): the analytical limit of the small-value strategy
#'     as the replacement value tends to zero (Ang and Liu, 2007). Zeros are
#'     kept as zeros and each affected sub-category's change is attributed
#'     exactly, so the additive decomposition is perfect and does not depend
#'     on an arbitrary constant. See the *Zero values* section.
#'   - `"small_value"`: the previous behaviour. Every zero is replaced by
#'     `1e-12` before decomposing (the small-value strategy of Ang, Zhang and
#'     Choi, 1998; the constant itself is the package's historical choice,
#'     assumed, unverified against a source), and for identities whose factors are all plain columns
#'     the target is re-derived as the product of the factors. Kept for
#'     comparison and sensitivity analysis.
#'
#'   The chosen method is recorded in the `method_zero_handling` column.
#'
#' @section Zero values:
#'   With `zero_method = "limit"`, a zero is treated as a quantity
#'   \eqn{\delta \to 0}{delta -> 0}. Every aggregate a factor is built from
#'   is then of the form \eqn{c \delta^p}{c * delta^p} (a sum is of order
#'   \eqn{\delta}{delta} only when all its terms are zero; a ratio subtracts
#'   the orders). For a sub-category with target change \eqn{\Delta V}{dV}
#'   and factor \eqn{k} of order \eqn{q_{k0}}{qk0} at the start and
#'   \eqn{q_{kT}}{qkT} at the end, the additive contribution tends to:
#'   - the usual LMDI-I term when neither target value is zero;
#'   - \eqn{\Delta V \Delta q_k / \sum_j \Delta q_j}{dV * dqk / sum(dqj)},
#'     with \eqn{\Delta q_k = q_{kT} - q_{k0}}{dqk = qkT - qk0}, when exactly
#'     one of them is zero: the whole change of that sub-category goes to the
#'     factor(s) that reach or leave zero, split by their order when several
#'     do;
#'   - zero when the target is zero at both ends.
#'
#'   These sum exactly to the change in the target, which is what
#'   `"small_value"` approaches only slowly (its error decays like
#'   \eqn{1 / \log(1 / \epsilon)}{1 / log(1 / epsilon)}): with
#'   `1e-12` a factor that is zero at the start still leaves a few percent of
#'   the change on the other factors. Ang and Liu (2007) show that the
#'   small-value results converge as the replacement value tends to zero;
#'   the limits above are derived here from that convergence with one common
#'   replacement value for every zero (their tables were not accessible when
#'   this was written, so the term-by-term match with them is assumed,
#'   unverified).
#'   A sub-category whose target stays positive while one of its factors goes
#'   to zero and another to infinity (for example emissions with no activity),
#'   or whose target reaches or leaves zero while none of its factors does
#'   (data breaking the identity), has no finite decomposition: its
#'   contributions are returned as `NA` with a warning. The multiplicative form is undefined when the aggregate target
#'   is zero at either end, so its factor indices are then `NA`.
#'
#' @references
#'   Ang, B. W., Zhang, F. and Choi, K. (1998). Factorizing changes in
#'   energy and environmental indicators through decomposition. *Energy*,
#'   23(6), 489-495. \doi{10.1016/S0360-5442(98)00016-4}
#'
#'   Ang, B. W. and Liu, N. (2007). Handling zero values in the logarithmic
#'   mean Divisia index decomposition approach. *Energy Policy*, 35(1),
#'   238-246. \doi{10.1016/j.enpol.2005.11.001}
#'
#'   Ang, B. W. (2015). LMDI decomposition approach: A guide for
#'   implementation. *Energy Policy*, 86, 233-238.
#'   \doi{10.1016/j.enpol.2015.07.007}
#'
#' @return
#'   A tibble with LMDI decomposition results containing:
#'   - Time variables and grouping variables (if specified).
#'   - `additive`: Additive contributions (sum equals total change in target).
#'   - `multiplicative`: Multiplicative indices (product equals target ratio).
#'   - `multiplicative_log`: Log of multiplicative indices.
#'   - `method_zero_handling`: the `zero_method` used.
#'   - Period identifiers and metadata.
#'
#' @export
#'
#' @examples
#' # In these examples, 'activity' is a measure of scale
#' # (e.g., GDP in million USD) and 'intensity' is the target
#' # variable per unit activity (e.g., emissions per million USD).
#' # The units are illustrative; adapt to your context.
#' # --- Shared sample data ---
#' data_simple <- tibble::tribble(
#'   ~year, ~activity, ~intensity, ~emissions,
#'   2010,  1000,      0.10,       100,
#'   2011,  1100,      0.12,       132,
#'   2012,  1200,      0.09,       108,
#'   2013,  1300,      0.10,       130
#' )
#'
#' # --- 1. Year-over-year decomposition (default) ---
#' # Decompose annual emission changes into activity and intensity effects.
#' # The additive column sums to the total change in emissions each period.
#' calculate_lmdi(
#'   data_simple,
#'   identity = "emissions:activity*intensity",
#'   time_var = year,
#'   verbose = FALSE
#' ) |>
#'   dplyr::select(
#'     period,
#'     component_type,
#'     factor_label,
#'     additive,
#'     multiplicative
#'   )
#'
#' # --- 2. Single baseline-to-end period ---
#' # Pass a two-element periods vector to get a single cumulative period
#' # instead of year-over-year results.
#' calculate_lmdi(
#'   data_simple,
#'   identity = "emissions:activity*intensity",
#'   time_var = year,
#'   periods = c(2010, 2013),
#'   verbose = FALSE
#' ) |>
#'   dplyr::select(
#'     period,
#'     component_type,
#'     factor_label,
#'     additive,
#'     multiplicative
#'   )
#'
#' # --- 3. Year-over-year AND one cumulative summary period ---
#' # Use periods_2 to append an extra comparison period alongside the
#' # year-over-year results.
#' calculate_lmdi(
#'   data_simple,
#'   identity = "emissions:activity*intensity",
#'   time_var = year,
#'   periods = c(2010, 2011, 2012, 2013),
#'   periods_2 = c(2010, 2013),
#'   verbose = FALSE
#' ) |>
#'   dplyr::select(
#'     period,
#'     component_type,
#'     factor_label,
#'     additive,
#'     multiplicative
#'   )
#'
#' # --- 4. Per-country decomposition with .by ---
#' # Separate LMDI runs per country; results are stacked with a country column.
#' data_countries <- tibble::tribble(
#'   ~year, ~country, ~activity, ~intensity, ~emissions,
#'   2010, "ESP", 1000, 0.10, 100,
#'   2011, "ESP", 1100, 0.11, 121,
#'   2012, "ESP", 1200, 0.10, 120,
#'   2010, "FRA", 2000, 0.05, 100,
#'   2011, "FRA", 2200, 0.05, 110,
#'   2012, "FRA", 2400, 0.05, 120
#' )
#'
#' calculate_lmdi(
#'   data_countries,
#'   identity = "emissions:activity*intensity",
#'   time_var = year,
#'   .by = "country",
#'   verbose = FALSE
#' ) |>
#'   dplyr::select(
#'     country,
#'     period,
#'     component_type,
#'     factor_label,
#'     additive,
#'     multiplicative
#'   )
#'
#' # --- 5. Ratio notation ---
#' # Express factors as explicit ratios (e.g. intensity = emissions/activity).
#' # Factor labels in the output preserve the ratio form for clarity.
#' calculate_lmdi(
#'   data_simple,
#'   identity = "emissions:(emissions/activity)*activity",
#'   time_var = year,
#'   verbose = FALSE
#' ) |>
#'   dplyr::select(
#'     period,
#'     component_type,
#'     factor_label,
#'     additive,
#'     multiplicative
#'   )
#'
#' # --- 6. Structural (sectoral) decomposition with [] notation ---
#' # Decomposes emissions into:
#' #   activity * sector_structure * sector_intensity
#' # [] sums the bracketed variable across sector before forming ratios,
#' # enabling proper structural decomposition. Pass `activity` directly
#' # (not a pre-summed column) so unbracketed terms sum once per period.
#' data_sectors <- tibble::tribble(
#'   ~year, ~sector, ~activity, ~emissions,
#'   2010, "industry", 600, 60,
#'   2010, "transport", 400, 40,
#'   2011, "industry", 700, 63,
#'   2011, "transport", 500, 55
#' )
#'
#' calculate_lmdi(
#'   data_sectors,
#'   identity = paste0(
#'     "emissions:",
#'     "activity*",
#'     "(activity[sector]/activity)*",
#'     "(emissions[sector]/activity[sector])"
#'   ),
#'   time_var = year,
#'   verbose = FALSE
#' ) |>
#'   dplyr::select(
#'     period,
#'     component_type,
#'     factor_label,
#'     additive,
#'     multiplicative
#'   )
#'
#' # --- 7. Custom factor labels ---
#' # Replace raw variable names with readable labels for reporting.
#' # Supply one label per term (target first, then each factor in order).
#' calculate_lmdi(
#'   data_simple,
#'   identity = "emissions:activity*intensity",
#'   identity_labels = c(
#'     "Total Emissions",
#'     "Activity Effect",
#'     "Intensity Effect"
#'   ),
#'   time_var = year,
#'   verbose = FALSE
#' ) |>
#'   dplyr::select(
#'     period,
#'     component_type,
#'     factor_label,
#'     additive,
#'     multiplicative
#'   )
#'
#' # --- 8. Rolling mean smoothing before decomposition ---
#' # A 3-year rolling mean reduces noise in volatile series before
#' # computing LMDI weights. Edge years use partial windows (fewer
#' # than k observations) so no periods are lost.
#' data_smooth <- tibble::tibble(
#'   year      = 2010:2020,
#'   activity  = seq(1000, 2000, length.out = 11),
#'   intensity = rep(0.1, 11),
#'   emissions = seq(1000, 2000, length.out = 11) * 0.1
#' )
#'
#' calculate_lmdi(
#'   data_smooth,
#'   identity = "emissions:activity*intensity",
#'   time_var = year,
#'   rolling_mean = 3,
#'   verbose = FALSE
#' ) |>
#'   dplyr::select(
#'     period,
#'     component_type,
#'     factor_label,
#'     additive,
#'     multiplicative
#'   )
calculate_lmdi <- function(
  data,
  identity,
  identity_labels = NULL,
  time_var = year,
  periods = NULL,
  periods_2 = NULL,
  .by = NULL,
  rolling_mean = 1,
  output_format = "clean",
  verbose = TRUE,
  zero_method = c("limit", "small_value")
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  zero_method <- rlang::arg_match(zero_method)
  rolling_mean <- .lmdi_validate_rolling_mean(rolling_mean)
  orig_data <- data
  data <- .lmdi_as_tibble(data)
  id <- .parse_identity(identity)
  target_var <- id$target
  factors <- id$factors
  time_var_str <- rlang::as_name(rlang::enquo(time_var))
  raw_group_vars <- .extract_selectors(identity)
  if (length(raw_group_vars) == 0L) {
    raw_group_vars <- NULL
  }
  validation <- .lmdi_validate_schema(
    data,
    time_var_str,
    target_var,
    factors,
    raw_group_vars,
    .by
  )
  .by <- validation$.by

  data <- .lmdi_prepare_data(
    data,
    identity,
    target_var,
    {{ time_var }},
    rolling_mean,
    verbose,
    zero_method,
    .by = .by
  )

  labels <- .lmdi_handle_identity_labels(identity_labels, factors, target_var)
  group_vars <- .lmdi_detect_group_vars(identity, verbose)
  periods <- .lmdi_setup_periods(data, {{ time_var }}, periods, periods_2)

  output_format <- match.arg(tolower(output_format), c("clean", "total"))
  analysis_cols <- if (is.null(.by)) character(0) else .by

  identity_info <- list(
    identity = identity,
    target_var = target_var,
    factors = factors,
    factor_labels = labels$factor_labels,
    target_label_final = labels$target_label_final,
    zero_method = zero_method
  )

  all_results <- .lmdi_process_all_groups(
    data,
    periods,
    {{ time_var }},
    group_vars,
    identity_info,
    analysis_cols
  )

  if (length(all_results$results) == 0) {
    if (verbose) {
      cli::cli_inform("No results produced.")
    }
    return(whep_carry_access(tibble::tibble(), orig_data))
  }

  out <- .lmdi_format_output(
    all_results,
    output_format,
    analysis_cols,
    verbose
  )
  whep_carry_access(out, orig_data)
}

.lmdi_prepare_data <- function(
  data,
  identity,
  target_var,
  time_var,
  rolling_mean,
  verbose,
  zero_method,
  .by = NULL
) {
  vars_info <- .lmdi_extract_vars(
    data,
    identity,
    target_var,
    {{ time_var }},
    .by = .by
  )
  numeric_vars <- vars_info$numeric_vars
  group_cols <- vars_info$group_cols

  if (verbose) {
    cli::cli_inform("")
    cli::cli_inform("--- LMDI Data Preparation ---")
  }

  # Parse factors from identity
  factors <- .parse_identity(identity)$factors

  # Drop rows with missing time_var before balancing or rolling-mean smoothing
  # so stray NA-year rows cannot expand the panel or blend into the final year.
  time_var_str <- rlang::as_name(rlang::enquo(time_var))
  na_time <- is.na(data[[time_var_str]])
  if (any(na_time)) {
    if (verbose) {
      cli::cli_inform(
        "Dropping {sum(na_time)} row{?s} with missing {.col {time_var_str}}."
      )
    }
    data <- whep_carry_access(data[!na_time, , drop = FALSE], data)
  }

  # Balance the panel first, independent of rolling mean, so groups that
  # appear or disappear between periods do not break additive closure (#155).
  data <- data |>
    .lmdi_balance_panel({{ time_var }}, group_cols, numeric_vars, verbose)

  # Treat zeros after balancing so filled-in gaps are handled too (#155).
  data <- if (zero_method == "limit") {
    .lmdi_zeros_as_zero(data, numeric_vars, verbose)
  } else {
    .lmdi_treat_zeros(data, numeric_vars, target_var, factors, verbose)
  }

  # Only apply rolling mean smoothing if requested (rolling_mean > 1)
  if (rolling_mean > 1) {
    k_eff <- .lmdi_calc_effective_k(
      data,
      {{ time_var }},
      group_cols,
      rolling_mean,
      verbose
    )

    if (k_eff > 1L) {
      data <- data |>
        .lmdi_apply_rolling_mean(
          {{ time_var }},
          group_cols,
          numeric_vars,
          k_eff,
          verbose
        ) |>
        # Smoothing each series independently breaks the identity; re-derive the
        # target from its (now smoothed) factors so closure holds (#246).
        .lmdi_recompute_target(target_var, factors, verbose)
    }
  }

  data
}

.lmdi_handle_identity_labels <- function(identity_labels, factors, target_var) {
  if (!is.null(identity_labels)) {
    if (length(identity_labels) != length(factors) + 1) {
      cli::cli_abort(
        "identity_labels must have {length(factors) + 1} elements:
         1 for target + {length(factors)} for factors."
      )
    }
    target_label_final <- identity_labels[1]
    factor_labels <- identity_labels[-1]
  } else {
    target_label_final <- target_var
    factor_labels <- factors
  }
  list(target_label_final = target_label_final, factor_labels = factor_labels)
}

.lmdi_is_period_vec <- function(x) {
  (is.atomic(x) && is.null(dim(x))) || inherits(x, c("Date", "POSIXt"))
}

.lmdi_normalize_periods <- function(x, arg_name, allow_multi) {
  shape_msg <- if (allow_multi) {
    "periods must be a 2-column matrix/data.frame or a vector of years"
  } else {
    "periods_2 must be a 2-column matrix/data.frame or a vector of length 2"
  }
  if (is.matrix(x) || is.data.frame(x)) {
    if (ncol(x) != 2L) {
      cli::cli_abort(shape_msg)
    }
    out <- tibble::as_tibble(as.data.frame(x), .name_repair = "minimal")
    names(out) <- c("t0", "t_t")
  } else if (.lmdi_is_period_vec(x)) {
    n <- length(x)
    if (allow_multi && n < 2L) {
      cli::cli_abort("periods must be a vector of at least 2 years")
    }
    if (!allow_multi && n != 2L) {
      cli::cli_abort(shape_msg)
    }
    out <- if (n == 2L) {
      tibble::tibble(t0 = x[1L], t_t = x[2L])
    } else {
      tibble::tibble(t0 = x[-n], t_t = x[-1L])
    }
  } else {
    cli::cli_abort(shape_msg)
  }
  if (anyNA(out$t0) || anyNA(out$t_t)) {
    cli::cli_abort(
      "{.arg {arg_name}} must not contain missing ({.val NA}) values."
    )
  }
  out
}

.lmdi_setup_periods <- function(data, time_var, periods, periods_2) {
  if (is.null(periods)) {
    years <- data |>
      dplyr::pull({{ time_var }}) |>
      unique() |>
      sort()
    if (length(years) < 2) {
      cli::cli_abort("Need at least two periods to perform the decomposition")
    }
    periods <- tibble::tibble(t0 = years[-length(years)], t_t = years[-1])
  } else {
    periods <- .lmdi_normalize_periods(periods, "periods", allow_multi = TRUE)
  }
  if (!is.null(periods_2)) {
    periods_2 <- .lmdi_normalize_periods(
      periods_2,
      "periods_2",
      allow_multi = FALSE
    )
    periods <- rbind(periods, periods_2)
  }
  periods
}

.lmdi_calc_period <- function(
  subset_data,
  periods,
  i,
  time_var,
  group_vars,
  identity_info,
  analysis_info
) {
  t0 <- periods$t0[i]
  t_final <- periods$t_t[i]
  d0 <- subset_data |> dplyr::filter({{ time_var }} == t0)
  d_final <- subset_data |> dplyr::filter({{ time_var }} == t_final)
  if (nrow(d0) == 0 || nrow(d_final) == 0) {
    return(NULL)
  }

  group_info <- .lmdi_setup_groups(d0, group_vars, d_final = d_final)
  period_data <- list(d0 = d0, d_final = d_final, t0 = t0, t_final = t_final)

  target_var <- identity_info$target_var
  y0_total <- sum(d0[[target_var]], na.rm = TRUE)
  y_final_total <- sum(d_final[[target_var]], na.rm = TRUE)
  period_totals <- list(
    y0_total = y0_total,
    y_final_total = y_final_total,
    total_change = y_final_total - y0_total,
    period_years = .lmdi_calc_period_years(t0, t_final)
  )

  contribs <- .lmdi_calc_contributions(
    period_data,
    group_info,
    identity_info,
    period_totals
  )

  .lmdi_build_result(
    period_data,
    period_totals,
    identity_info,
    contribs,
    analysis_info
  )
}

.lmdi_closure_check <- function(
  analysis_result,
  analysis_cols,
  tolerance_add,
  tolerance_mult
) {
  if (nrow(analysis_result) == 0L) {
    return(invisible(NULL))
  }
  closure_group_cols <- c("period", analysis_cols)
  is_target <- analysis_result$component_type == "target"
  has_dup <- any(duplicated(
    analysis_result[is_target, closure_group_cols, drop = FALSE]
  ))
  group_cols <- closure_group_cols
  work_res <- analysis_result
  if (has_dup) {
    work_res$.lmdi_block <- cumsum(c(TRUE, is_target[-length(is_target)]))
    group_cols <- c(".lmdi_block", closure_group_cols)
  }
  has_targets <- rlang::has_name(work_res, "target_initial") &&
    rlang::has_name(work_res, "target_final")
  closure_summary <- work_res |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) |>
    dplyr::summarise(
      target_add = dplyr::first(
        .data$additive[.data$component_type == "target"]
      ),
      # NA contributions are already reported by the limit path (#69).
      sum_factors_add = sum(.data$additive[.data$component_type == "factor"]),
      add_scale = if (has_targets) {
        max(
          1,
          abs(dplyr::first(
            .data$target_initial[.data$component_type == "target"]
          )),
          abs(dplyr::first(
            .data$target_final[.data$component_type == "target"]
          )),
          na.rm = TRUE
        )
      } else {
        max(
          1,
          abs(dplyr::first(.data$additive[.data$component_type == "target"])),
          sum(abs(.data$additive[.data$component_type == "factor"])),
          na.rm = TRUE
        )
      },
      target_mult = dplyr::first(
        .data$multiplicative[.data$component_type == "target"]
      ),
      prod_factors_mult = {
        vals <- .data$multiplicative[.data$component_type == "factor"]
        if (length(vals) == 0) 1 else prod(vals)
      },
      .groups = "drop"
    )
  .lmdi_warn_closure_gaps(
    closure_summary,
    closure_group_cols,
    tolerance_add,
    tolerance_mult
  )
}

.lmdi_warn_closure_gaps <- function(
  closure_summary,
  closure_group_cols,
  tolerance_add,
  tolerance_mult
) {
  n_rows <- nrow(closure_summary)
  if (n_rows == 0L) {
    return(invisible(NULL))
  }
  add_diff <- closure_summary$target_add - closure_summary$sum_factors_add
  add_scale <- if (rlang::has_name(closure_summary, "add_scale")) {
    closure_summary$add_scale
  } else {
    pmax(
      1,
      abs(closure_summary$target_add),
      abs(closure_summary$sum_factors_add),
      na.rm = TRUE
    )
  }
  bad_add <- !is.na(add_diff) & abs(add_diff) > tolerance_add * add_scale

  tm <- closure_summary$target_mult
  pm <- closure_summary$prod_factors_mult
  valid_mult <- !is.na(tm) & !is.na(pm) & pm != 0
  mult_diff <- rep(NA_real_, n_rows)
  mult_diff[valid_mult] <- abs(tm[valid_mult] / pm[valid_mult] - 1)
  bad_mult <- valid_mult & mult_diff > tolerance_mult

  bad_rows <- which(bad_add | bad_mult)
  if (length(bad_rows) == 0L) {
    return(invisible(NULL))
  }
  purrr::walk(bad_rows, function(row_idx) {
    ctx_parts <- vapply(
      closure_group_cols,
      \(nm) as.character(closure_summary[[nm]][row_idx]),
      character(1)
    )
    context <- paste(ctx_parts, collapse = ", ")
    if (bad_add[row_idx]) {
      cli::cli_warn(
        "[{context}] Additive contributions differ from target change by {round(add_diff[row_idx], 4)}"
      )
    }
    if (bad_mult[row_idx]) {
      cli::cli_warn(
        "[{context}] Multiplicative contributions differ from target ratio by {round(mult_diff[row_idx], 4)}"
      )
    }
  })
  invisible(NULL)
}


# Logarithmic mean of two period sums, the LMDI weight.
#
# `a` and `b` are independently accumulated sums, so two mathematically
# equal totals can still land a few ulps apart. An exact `a == b` test then
# misses and `(a - b) / log(a / b)` evaluates on pure accumulation residue:
# it does not error or return Inf, it returns a plausible weight that is
# wrong by up to 15 percent, and that weight multiplies every factor's
# log-ratio (#1071). The numerics are in `.log_mean_positive()`, shared
# with `.ratio_log_mean()` in R/decompose_weighted_ratio.R.
# Non-positive or missing inputs keep the previous behaviour: an exactly
# equal pair returns its common value, anything else returns 0.
.log_mean <- function(a, b) {
  if (length(a) == 0L || length(b) == 0L) {
    return(numeric(0))
  }
  size <- max(length(a), length(b))
  a <- rep_len(a, size)
  b <- rep_len(b, size)
  missing_ab <- is.na(a) | is.na(b)
  equal <- !missing_ab & a == b
  changed <- !missing_ab & a > 0 & b > 0 & !equal
  result <- rep(0, size)
  result[missing_ab] <- NA_real_
  result[equal] <- a[equal]
  if (any(changed)) {
    result[changed] <- .log_mean_positive(a[changed], b[changed])
  }
  result
}

# Logarithmic mean (a - b) / log(a / b) of two distinct positive numbers.
#
# Written as d / log1p(d / m), with d = |a - b| and m = min(a, b), so the
# argument of log1p() is never negative. That form is accurate to a few
# ulps everywhere (#1089): `d` is exact for close pairs (Sterbenz), and
# log1p(x) for x >= 0 has a condition number x / ((1 + x) log1p(x)) <= 1.
# `log(a) - log(b)` has condition number 1 / |log(a / b)|, so near a == b it
# loses digits: at a relative difference of sqrt(eps), where both previous
# implementations switched to it, it was off by up to 5.5e-8 relative. No
# tolerance switch is needed any more. The only fallback is for a ratio past
# the double range, where d / m overflows to Inf and the two logs are exact
# enough because their difference is then large.
.log_mean_positive <- function(a, b) {
  difference <- abs(a - b)
  lower <- pmin(a, b)
  upper <- pmax(a, b)
  log_ratio <- log1p(difference / lower)
  overflow <- !is.finite(log_ratio)
  if (any(overflow)) {
    log_ratio[overflow] <- log(upper[overflow]) - log(lower[overflow])
  }
  out <- difference / log_ratio
  inf_upper <- is.infinite(upper)
  if (any(inf_upper)) {
    out[inf_upper] <- Inf
  }
  out
}

.parse_identity <- function(identity_expr) {
  if (
    !is.character(identity_expr) ||
      length(identity_expr) != 1L ||
      is.na(identity_expr)
  ) {
    cli::cli_abort(
      "identity must follow the pattern 'target:factor1*factor2*...'"
    )
  }
  identity_expr <- stringr::str_replace_all(identity_expr, " ", "")
  parts <- stringr::str_split_1(identity_expr, ":")
  if (length(parts) != 2L || !nzchar(parts[1L]) || !nzchar(parts[2L])) {
    cli::cli_abort(
      "identity must follow the pattern 'target:factor1*factor2*...'"
    )
  }
  factors <- parts[2L] |>
    stringr::str_split_1("\\*") |>
    stringr::str_replace("^\\((.*)\\)$", "\\1")
  if (any(!nzchar(factors))) {
    cli::cli_abort(
      "identity must follow the pattern 'target:factor1*factor2*...'"
    )
  }
  list(target = parts[1L], factors = factors)
}

.extract_selectors <- function(identity_expr) {
  identity_expr |>
    stringr::str_extract_all("\\[([a-zA-Z0-9_.+]+)\\]") |>
    purrr::pluck(1) |>
    stringr::str_replace_all("\\[|\\]", "") |>
    stringr::str_split("\\+") |>
    unlist() |>
    unique()
}

.filter_by_group <- function(df, index_str, group_vals) {
  if (is.null(index_str) || index_str == "" || is.na(index_str)) {
    return(df)
  }
  index_str |>
    stringr::str_split_1("\\+") |>
    purrr::reduce(
      \(acc, idx) {
        val <- group_vals[[idx]]
        if (is.null(val)) {
          acc
        } else if (is.na(val)) {
          acc |> dplyr::filter(is.na(.data[[idx]]))
        } else {
          acc |> dplyr::filter(.data[[idx]] == val)
        }
      },
      .init = df
    )
}

.eval_factor <- function(df_period, factor, group_vals) {
  spec <- .lmdi_factor_spec(factor)
  num <- sum(
    .filter_by_group(df_period, spec$num_group, group_vals)[[spec$num_var]],
    na.rm = TRUE
  )
  if (is.na(spec$den_var)) {
    return(num)
  }
  den <- sum(
    .filter_by_group(df_period, spec$den_group, group_vals)[[spec$den_var]],
    na.rm = TRUE
  )
  ifelse(den == 0, NA_real_, num / den)
}

# Split a factor expression into the numerator and (optional) denominator
# variable and the bracket selector each is summed over. `NA` means "no
# denominator" or "sum over the whole period frame".
.lmdi_factor_regex <- function() {
  side <- "([a-zA-Z0-9_.]+)(?:\\[([a-zA-Z0-9_.+]+)\\])?"
  paste0("^", side, "(?:\\/", side, ")?$")
}

.lmdi_factor_spec <- function(factor) {
  m <- stringr::str_match(factor, .lmdi_factor_regex())
  if (is.na(m[1])) {
    return(list(
      num_var = factor,
      num_group = NA_character_,
      den_var = NA_character_,
      den_group = NA_character_
    ))
  }
  list(num_var = m[2], num_group = m[3], den_var = m[4], den_group = m[5])
}

.lmdi_validate_rolling_mean <- function(rolling_mean) {
  valid <- is.numeric(rolling_mean) &&
    length(rolling_mean) == 1L &&
    is.finite(rolling_mean) &&
    rolling_mean >= 1 &&
    rolling_mean <= .Machine$integer.max &&
    rolling_mean == trunc(rolling_mean)
  if (!valid) {
    cli::cli_abort(
      "{.arg rolling_mean} must be a single finite whole number >= 1."
    )
  }
  as.integer(rolling_mean)
}

.lmdi_validate_schema <- function(
  data,
  time_var_str,
  target_var,
  factors,
  group_vars,
  .by
) {
  if (!rlang::has_name(data, time_var_str)) {
    cli::cli_abort(
      "Time column {.col {time_var_str}} not found in {.arg data}."
    )
  }
  if (!rlang::has_name(data, target_var)) {
    cli::cli_abort(
      "Target column {.col {target_var}} not found in {.arg data}."
    )
  }
  pat <- .lmdi_factor_regex()
  bad_factors <- factors[
    !stringr::str_detect(factors, pat) &
      !purrr::map_lgl(factors, \(f) rlang::has_name(data, f))
  ]
  if (length(bad_factors) > 0L) {
    cli::cli_abort(
      "Malformed factor expression{?s} in {.arg identity}: {.val {bad_factors}}."
    )
  }
  validation <- .lmdi_validate_inputs(data, group_vars, .by)
  specs <- lapply(factors, .lmdi_factor_spec)
  needed <- .lmdi_needed_vars(target_var, specs)
  missing_vars <- setdiff(needed, names(data))
  if (length(missing_vars) > 0L) {
    cli::cli_abort(
      "Identity column{?s} not found in {.arg data}: {.val {missing_vars}}."
    )
  }
  inf_vars <- needed[vapply(
    needed,
    \(nm) is.numeric(data[[nm]]) && any(is.infinite(data[[nm]])),
    logical(1)
  )]
  if (length(inf_vars) > 0L) {
    cli::cli_abort(
      "Non-finite values ({.val Inf} or {.val -Inf}) found in LMDI variable{?s}: {.val {inf_vars}}."
    )
  }
  validation
}

.lmdi_validate_inputs <- function(data, group_vars, .by) {
  if (!is.null(group_vars)) {
    missing <- group_vars[
      !purrr::map_lgl(group_vars, ~ rlang::has_name(data, .x))
    ]
    if (length(missing) > 0) {
      cli::cli_abort(
        "group_vars not found in data: {paste(missing, collapse = ', ')}"
      )
    }
  }
  if (!is.null(.by)) {
    .by <- unique(.by)
    missing <- .by[
      !purrr::map_lgl(.by, ~ rlang::has_name(data, .x))
    ]
    if (length(missing) > 0) {
      cli::cli_abort(
        ".by columns not found in data: {paste(missing, collapse = ', ')}"
      )
    }
  }
  list(group_vars = group_vars, .by = .by)
}

.lmdi_col_df <- function(data, cols = seq_along(data)) {
  tibble::new_tibble(.subset(data, cols), nrow = nrow(data))
}

.lmdi_as_tibble <- function(data) {
  if (data.table::is.data.table(data)) {
    return(whep_carry_access(.lmdi_col_df(data), data))
  }
  if (inherits(data, c("grouped_df", "rowwise_df"))) {
    return(whep_carry_access(dplyr::ungroup(data), data))
  }
  data
}

.lmdi_extract_vars <- function(
  data,
  identity,
  target_var,
  time_var,
  .by = NULL
) {
  time_var_str <- rlang::as_name(rlang::enquo(time_var))
  all_vars <- unique(c(
    target_var,
    stringr::str_extract_all(identity, "[a-zA-Z0-9_.]+")[[1]]
  ))
  numeric_vars <- all_vars[all_vars %in% names(data)]
  numeric_vars <- numeric_vars[purrr::map_lgl(
    .subset(data, numeric_vars),
    is.numeric
  )]
  # Bracket selectors (e.g. `sector` in `activity[sector]`) are grouping keys,
  # never numeric decomposition variables, even when integer-coded (#247).
  selectors <- .extract_selectors(identity)
  numeric_vars <- setdiff(numeric_vars, selectors)
  list(
    numeric_vars = numeric_vars,
    group_cols = .lmdi_key_cols(
      data,
      c(time_var_str, numeric_vars),
      selectors,
      .by
    )
  )
}

# Panel keys: the non-numeric columns, plus the selectors and `.by` columns
# whatever their type. Any other numeric column (a helper carried next to the
# identity's variables) is a value, not a key: keyed on, it made balancing
# cross every distinct value with every year, n^(k + 1) rows for n years and
# k such columns, and split each year into its own rolling-mean series
# (#1232).
.lmdi_key_cols <- function(data, exclude, selectors, .by) {
  candidates <- setdiff(names(data), exclude)
  is_key <- !purrr::map_lgl(.subset(data, candidates), is.numeric) |
    candidates %in% c(selectors, .by)
  candidates[is_key]
}

.lmdi_balance_panel <- function(
  data,
  time_var,
  group_cols,
  numeric_vars,
  verbose
) {
  if (verbose) {
    cli::cli_inform("Step 1: Panel balancing")
  }
  data <- .lmdi_as_tibble(data)
  time_var_str <- rlang::as_name(rlang::enquo(time_var))
  n_before <- nrow(data)
  if (length(group_cols) > 0L && n_before > 0L) {
    key_cols <- c(time_var_str, group_cols)
    fast <- .tlcp_lmdi_balance_fast(data, key_cols, numeric_vars)
    if (!is.null(fast)) {
      data <- whep_carry_access(fast, data)
    } else {
      orig_data <- data
      for (nm in key_cols) {
        if (is.factor(data[[nm]])) {
          data[[nm]] <- droplevels(data[[nm]])
        }
      }
      data <- data |>
        tidyr::complete(
          !!!rlang::syms(key_cols),
          fill = as.list(
            stats::setNames(rep(NA_real_, length(numeric_vars)), numeric_vars)
          )
        )
      data <- whep_carry_access(data, orig_data)
    }
  }
  n_added <- nrow(data) - n_before
  if (verbose && n_added > 0) {
    cli::cli_inform("  - Original: {n_before} rows")
    cli::cli_inform("  - Balanced: {nrow(data)} rows (+{n_added} rows added)")
  }
  data
}

.tlcp_lmdi_balance_fast <- function(data, key_cols, numeric_vars) {
  for (nm in key_cols) {
    col <- data[[nm]]
    if (is.factor(col) || anyNA(col)) {
      return(NULL)
    }
  }
  if (vctrs::vec_duplicate_any(.lmdi_col_df(data, key_cols))) {
    return(NULL)
  }

  u_vals <- lapply(key_cols, function(nm) {
    vctrs::vec_sort(vctrs::vec_unique(data[[nm]]))
  })
  lens <- lengths(u_vals)
  n_grid_d <- prod(as.numeric(lens))
  if (!is.finite(n_grid_d) || n_grid_d > 1e7) {
    return(NULL)
  }
  n_grid <- as.integer(n_grid_d)
  k_len <- length(key_cols)

  # Map each data row directly to its 1-based position in the Cartesian grid
  # (first key varies slowest, last key varies fastest, matching tidyr::complete).
  pos <- integer(nrow(data))
  stride <- 1L
  for (j in seq.int(k_len, 1L, by = -1L)) {
    v <- data[[key_cols[[j]]]]
    u <- u_vals[[j]]
    idx <- if (is.character(v)) {
      data.table::chmatch(v, u)
    } else {
      match(v, u)
    }
    pos <- pos + (idx - 1L) * stride
    stride <- stride * lens[[j]]
  }
  pos <- pos + 1L

  grid_cols <- vector("list", k_len)
  names(grid_cols) <- key_cols
  each_n <- n_grid
  times_n <- 1L
  for (j in seq_len(k_len)) {
    nj <- lens[[j]]
    each_n <- each_n %/% nj
    grid_cols[[j]] <- rep(rep(u_vals[[j]], each = each_n), times = times_n)
    times_n <- times_n * nj
  }

  row_map <- rep(NA_integer_, n_grid)
  row_map[pos] <- seq_len(nrow(data))

  orig_names <- names(data)
  out_cols <- vector("list", length(orig_names))
  names(out_cols) <- orig_names
  is_key <- orig_names %in% key_cols
  is_num_fill <- orig_names %in% numeric_vars

  for (j in seq_along(orig_names)) {
    nm <- orig_names[[j]]
    if (is_key[[j]]) {
      out_cols[[j]] <- grid_cols[[nm]]
    } else {
      col <- data[[nm]][row_map]
      if (is_num_fill[[j]] && is.integer(col)) {
        col <- as.double(col)
      }
      out_cols[[j]] <- col
    }
  }

  # tidyr::complete places expanded key columns first in key_cols order.
  col_order <- c(key_cols, setdiff(orig_names, key_cols))
  tibble::new_tibble(out_cols[col_order], nrow = n_grid)
}

# `zero_method = "limit"`: zeros stay zeros (the limit is taken in
# `.lmdi_contributions_limit()`); missing values, including rows added by
# panel balancing, become zeros, matching the small-value path, which
# replaces both with the same constant.
.lmdi_zeros_as_zero <- function(data, numeric_vars, verbose) {
  if (verbose) {
    cli::cli_inform("")
    cli::cli_inform(
      "Step 2: Zero/NA treatment (analytical limit, Ang and Liu, 2007)"
    )
  }
  n <- nrow(data)
  cols <- .subset(data, seq_along(data))
  for (nm in numeric_vars) {
    v <- cols[[nm]]
    if (anyNA(v)) {
      if (is.integer(v)) {
        v <- as.double(v)
      }
      v[is.na(v)] <- 0
      cols[[nm]] <- v
    }
  }
  whep_carry_access(tibble::new_tibble(cols, nrow = n), data)
}

.lmdi_treat_zeros <- function(
  data,
  numeric_vars,
  target_var,
  factors,
  verbose
) {
  if (verbose) {
    cli::cli_inform("")
    cli::cli_inform(
      "Step 2: Zero/NA treatment (small value, Ang, Zhang and Choi, 1998)"
    )
  }
  epsilon <- 1e-12
  n <- nrow(data)
  cols <- .subset(data, seq_along(data))

  # Rows where at least one numeric column will be epsilon-replaced. Only rows
  # where a factor (not solely the target) was zero or missing get their target
  # re-derived, so adding a single zero elsewhere never rewrites unaffected rows
  # (#180) and a target-only zero on a broken identity is not overwritten with
  # prod(factors) (#2297).
  affected <- rep(FALSE, n)
  factor_affected <- rep(FALSE, n)
  for (nm in numeric_vars) {
    v <- cols[[nm]]
    bad <- is.na(v) | v == 0
    if (any(bad)) {
      affected <- affected | bad
      if (!identical(nm, target_var)) {
        factor_affected <- factor_affected | bad
      }
      if (is.integer(v)) {
        v <- as.double(v)
      }
      v[bad] <- epsilon
      cols[[nm]] <- v
    }
  }

  # Re-derive the target from its factors on factor-affected rows to maintain
  # the identity after epsilon replacement, only for simple-factor identities.
  simple_factors <- factors[!stringr::str_detect(factors, "[/\\[\\]]")]
  is_simple <- length(simple_factors) == length(factors) &&
    all(simple_factors %in% names(cols))
  if (!is_simple && any(affected)) {
    cli::cli_warn(c(
      "{.code zero_method = \"small_value\"} cannot keep a ratio identity
       closed.",
      "i" = "{sum(affected)} row{?s} had zero or missing values replaced by
             epsilon, but the target is not re-derived for non-simple
             factors (ratios or brackets).",
      "i" = "Use {.code zero_method = \"limit\"} (the default) instead."
    ))
  }
  if (is_simple && any(factor_affected)) {
    aff_idx <- which(factor_affected)
    prod_aff <- rep(1, length(aff_idx))
    for (sf in simple_factors) {
      prod_aff <- prod_aff * cols[[sf]][aff_idx]
    }
    tgt <- as.double(cols[[target_var]])
    tgt[aff_idx] <- prod_aff
    cols[[target_var]] <- tgt
    if (verbose) {
      cli::cli_inform(
        "  - Target '{target_var}' re-derived on {length(aff_idx)} affected row(s)"
      )
    }
  }

  if (verbose) {
    cli::cli_inform(
      "  - Replacement value: {format(epsilon, scientific = TRUE)} (epsilon)"
    )
    cli::cli_inform("-----------------------------")
    cli::cli_inform("")
  }
  whep_carry_access(tibble::new_tibble(cols, nrow = n), data)
}

.lmdi_recompute_target <- function(data, target_var, factors, verbose) {
  simple_factors <- factors[!stringr::str_detect(factors, "[/\\[\\]]")]
  is_simple <- length(simple_factors) == length(factors) &&
    all(simple_factors %in% names(data))
  if (!is_simple) {
    return(.lmdi_as_tibble(data))
  }
  n <- nrow(data)
  cols <- .subset(data, seq_along(data))
  prod_factors <- as.double(cols[[simple_factors[[1L]]]])
  if (length(simple_factors) > 1L) {
    for (j in seq.int(2L, length(simple_factors))) {
      prod_factors <- prod_factors * cols[[simple_factors[[j]]]]
    }
  }
  cols[[target_var]] <- prod_factors
  if (verbose) {
    cli::cli_inform(
      "  - Target '{target_var}' re-derived from smoothed factors"
    )
  }
  whep_carry_access(tibble::new_tibble(cols, nrow = n), data)
}

.lmdi_calc_effective_k <- function(
  data,
  time_var,
  group_cols,
  rolling_mean,
  verbose
) {
  time_var_str <- rlang::as_name(rlang::enquo(time_var))
  min_years <- if (length(group_cols) > 0L && nrow(data) > 0L) {
    gt_cols <- c(group_cols, time_var_str)
    gt_gid <- vctrs::vec_group_id(.lmdi_col_df(data, gt_cols))
    u_rows <- !duplicated(gt_gid)
    g_gid <- vctrs::vec_group_id(
      .lmdi_col_df(data, group_cols)[u_rows, , drop = FALSE]
    )
    min(tabulate(g_gid, nbins = attr(g_gid, "n")))
  } else {
    length(unique(data[[time_var_str]]))
  }
  k_orig <- as.integer(rolling_mean)
  k_eff <- k_orig
  if (min_years < k_orig) {
    k_eff <- if (min_years < 3L) {
      1L
    } else {
      as.integer(min(
        min_years,
        if (k_orig %% 2L == 1L) k_orig else k_orig - 1L
      ))
    }
    if (verbose) {
      cli::cli_inform(
        "rolling_mean={k_orig} larger than available years (min={min_years}). Using k={k_eff}."
      )
    }
  }
  k_eff
}

.lmdi_apply_rolling_mean <- function(
  data,
  time_var,
  group_cols,
  numeric_vars,
  k_eff,
  verbose
) {
  if (verbose) {
    cli::cli_inform(
      "Applying {k_eff}-year centered rolling mean to: {paste(numeric_vars, collapse = ', ')}"
    )
  }
  time_var_str <- rlang::as_name(rlang::enquo(time_var))
  na_time <- is.na(data[[time_var_str]])
  if (any(na_time)) {
    data <- whep_carry_access(data[!na_time, , drop = FALSE], data)
  }
  n <- nrow(data)
  if (n > 0L) {
    sort_cols <- c(group_cols, time_var_str)
    dt <- data.table::as.data.table(data)
    data.table::setorderv(dt, cols = sort_cols, na.last = TRUE)
    cols <- as.list(dt)
    if (length(group_cols) > 0L) {
      gid <- data.table::rleidv(dt, cols = group_cols)
      n_g <- gid[[n]]
      g_len <- tabulate(gid, nbins = n_g)
      uniform_len <- all(g_len == g_len[[1L]])
      if (uniform_len) {
        n_t <- g_len[[1L]]
        for (nm in numeric_vars) {
          cols[[nm]] <- .tlcp_rollmean_uniform(cols[[nm]], n_t, n_g, k_eff)
        }
      } else {
        for (nm in numeric_vars) {
          cols[[nm]] <- .tlcp_rollmean_grouped(cols[[nm]], gid, k_eff)
        }
      }
    } else {
      for (nm in numeric_vars) {
        cols[[nm]] <- .tlcp_rollmean_uniform(cols[[nm]], n, 1L, k_eff)
      }
    }
    data <- whep_carry_access(tibble::new_tibble(cols, nrow = n), data)
  }
  if (nrow(data) == 0) {
    cli::cli_warn(
      "No data remaining after applying rolling mean. Consider using a smaller rolling_mean value."
    )
  }
  if (verbose) {
    cli::cli_inform("Data reduced to {nrow(data)} rows after rolling mean")
  }
  data
}

# Exact vectorized centered partial rolling mean matching
# zoo::rollapply(x, width = k, FUN = function(v) mean(v, na.rm = TRUE),
#                align = "center", partial = TRUE).
.tlcp_rollmean_uniform <- function(x, n_t, n_g, k) {
  xv <- as.double(x)
  if (k <= 1L || n_t <= 1L) {
    return(xv)
  }
  left <- (k - 1L) %/% 2L
  right <- k - 1L - left
  mat <- matrix(xv, nrow = n_t, ncol = n_g)
  has_na <- anyNA(xv)
  if (has_na) {
    ok <- !is.na(mat)
    mat[!ok] <- 0
    sum_m <- matrix(0, nrow = n_t, ncol = n_g)
    cnt_m <- matrix(0, nrow = n_t, ncol = n_g)
    for (off in seq.int(-left, right)) {
      if (off == 0L) {
        sum_m <- sum_m + mat
        cnt_m <- cnt_m + ok
      } else if (off < 0L) {
        s <- -off
        if (s < n_t) {
          dst <- seq.int(s + 1L, n_t)
          src <- seq_len(n_t - s)
          sum_m[dst, ] <- sum_m[dst, ] + mat[src, ]
          cnt_m[dst, ] <- cnt_m[dst, ] + ok[src, ]
        }
      } else if (off < n_t) {
        dst <- seq_len(n_t - off)
        src <- seq.int(off + 1L, n_t)
        sum_m[dst, ] <- sum_m[dst, ] + mat[src, ]
        cnt_m[dst, ] <- cnt_m[dst, ] + ok[src, ]
      }
    }
    return(as.vector(sum_m / cnt_m))
  }

  sum_m <- matrix(0, nrow = n_t, ncol = n_g)
  for (off in seq.int(-left, right)) {
    if (off == 0L) {
      sum_m <- sum_m + mat
    } else if (off < 0L) {
      s <- -off
      if (s < n_t) {
        dst <- seq.int(s + 1L, n_t)
        src <- seq_len(n_t - s)
        sum_m[dst, ] <- sum_m[dst, ] + mat[src, ]
      }
    } else if (off < n_t) {
      dst <- seq_len(n_t - off)
      src <- seq.int(off + 1L, n_t)
      sum_m[dst, ] <- sum_m[dst, ] + mat[src, ]
    }
  }
  idx_t <- seq_len(n_t)
  win_len <- pmin(n_t, idx_t + right) - pmax(1L, idx_t - left) + 1L
  mean_m <- sum_m / win_len
  # Two-pass residual correction matching R's mean.default() to <= 1 ULP.
  corr_m <- matrix(0, nrow = n_t, ncol = n_g)
  for (off in seq.int(-left, right)) {
    if (off == 0L) {
      corr_m <- corr_m + (mat - mean_m)
    } else if (off < 0L) {
      s <- -off
      if (s < n_t) {
        dst <- seq.int(s + 1L, n_t)
        src <- seq_len(n_t - s)
        corr_m[dst, ] <- corr_m[dst, ] + (mat[src, ] - mean_m[dst, ])
      }
    } else if (off < n_t) {
      dst <- seq_len(n_t - off)
      src <- seq.int(off + 1L, n_t)
      corr_m[dst, ] <- corr_m[dst, ] + (mat[src, ] - mean_m[dst, ])
    }
  }
  res <- mean_m + corr_m / win_len
  non_fin <- !is.finite(mean_m)
  if (any(non_fin)) {
    res[non_fin] <- mean_m[non_fin]
  }
  as.vector(res)
}

.tlcp_rollmean_grouped <- function(x, gid, k) {
  xv <- as.double(x)
  n <- length(xv)
  if (k <= 1L || n <= 1L) {
    return(xv)
  }
  left <- (k - 1L) %/% 2L
  right <- k - 1L - left
  ok <- !is.na(xv)
  x_clean <- xv
  x_clean[!ok] <- 0
  sum_v <- double(n)
  cnt_v <- integer(n)
  for (off in seq.int(-left, right)) {
    if (off == 0L) {
      sum_v <- sum_v + x_clean
      cnt_v <- cnt_v + ok
    } else if (off < 0L) {
      s <- -off
      if (s < n) {
        dst <- seq.int(s + 1L, n)
        src <- seq_len(n - s)
        same <- gid[dst] == gid[src]
        if (any(same)) {
          d_k <- dst[same]
          s_k <- src[same]
          sum_v[d_k] <- sum_v[d_k] + x_clean[s_k]
          cnt_v[d_k] <- cnt_v[d_k] + ok[s_k]
        }
      }
    } else if (off < n) {
      dst <- seq_len(n - off)
      src <- seq.int(off + 1L, n)
      same <- gid[dst] == gid[src]
      if (any(same)) {
        d_k <- dst[same]
        s_k <- src[same]
        sum_v[d_k] <- sum_v[d_k] + x_clean[s_k]
        cnt_v[d_k] <- cnt_v[d_k] + ok[s_k]
      }
    }
  }
  sum_v / cnt_v
}

.lmdi_setup_groups <- function(d0, group_vars, d_final = NULL) {
  if (!is.null(group_vars)) {
    src <- if (is.null(d_final)) {
      d0 |> dplyr::select(dplyr::all_of(group_vars))
    } else {
      dplyr::bind_rows(
        d0 |> dplyr::select(dplyr::all_of(group_vars)),
        d_final |> dplyr::select(dplyr::all_of(group_vars))
      )
    }
    groups <- dplyr::distinct(src)
    group_index_str <- paste(group_vars, collapse = "+")
  } else {
    groups <- tibble::tibble(dummy = 1)
    group_index_str <- ""
  }
  list(
    groups = groups,
    group_index_str = group_index_str,
    group_vars = group_vars
  )
}

.lmdi_calc_period_years <- function(t0, t_final) {
  period_years <- suppressWarnings(
    as.numeric(as.character(t_final)) - as.numeric(as.character(t0))
  )
  if (is.na(period_years)) 0 else period_years
}

.lmdi_calc_contributions <- function(
  period_data,
  group_info,
  identity_info,
  period_totals
) {
  if (identical(identity_info$zero_method, "limit")) {
    return(.lmdi_contributions_limit(
      period_data,
      group_info,
      identity_info,
      period_totals
    ))
  }
  group_vars <- group_info$group_vars
  if (
    !is.null(group_vars) &&
      (anyNA(.lmdi_col_df(period_data$d0, group_vars)) ||
        anyNA(.lmdi_col_df(period_data$d_final, group_vars)))
  ) {
    return(.lmdi_contribs_small_na(
      period_data,
      group_info,
      identity_info,
      period_totals
    ))
  }

  panel_dt <- .lmdi_period_to_panel(period_data, group_vars, identity_info)
  ap_tbl <- tibble::new_tibble(
    list(.aid = 1L, .t0 = 1L, .tf = 2L),
    nrow = 1L
  )
  specs <- lapply(identity_info$factors, .lmdi_factor_spec)
  aggs <- .lmdi_aggregate_all_levels(
    panel_dt,
    group_vars,
    identity_info$target_var,
    specs,
    is_limit = FALSE
  )
  work <- .lmdi_build_work_table(panel_dt, ap_tbl, group_vars)
  evaluated <- .lmdi_eval_small_vec(
    work,
    aggs,
    group_vars,
    identity_info$target_var,
    specs,
    n_ap = 1L,
    y0_total = period_totals$y0_total,
    y_final_total = period_totals$y_final_total
  )
  .lmdi_contribs_list(evaluated$add[1L, ], evaluated$mult[1L, ])
}

.lmdi_contribs_small_na <- function(
  period_data,
  group_info,
  identity_info,
  period_totals
) {
  d0 <- period_data$d0
  d_final <- period_data$d_final
  groups <- group_info$groups
  group_index_str <- group_info$group_index_str
  group_vars <- group_info$group_vars
  target_var <- identity_info$target_var
  factors <- identity_info$factors
  n_factors <- length(factors)
  l_total <- .log_mean(period_totals$y_final_total, period_totals$y0_total)

  per_group <- purrr::map(seq_len(nrow(groups)), function(g) {
    group_vals <- if (!is.null(group_vars)) {
      as.list(groups[g, , drop = FALSE])
    } else {
      list()
    }
    d0g <- .filter_by_group(d0, group_index_str, group_vals)
    d_final_g <- .filter_by_group(d_final, group_index_str, group_vals)
    y0 <- sum(d0g[[target_var]], na.rm = TRUE)
    y_final <- sum(d_final_g[[target_var]], na.rm = TRUE)
    if (is.na(y0) || is.na(y_final) || y0 == 0 || y_final == 0) {
      return(NULL)
    }
    f0 <- purrr::map_dbl(
      factors,
      ~ as.numeric(.eval_factor(d0, .x, group_vals))
    )
    f_final <- purrr::map_dbl(
      factors,
      ~ as.numeric(.eval_factor(d_final, .x, group_vals))
    )
    if (anyNA(f0) || anyNA(f_final)) {
      return(NULL)
    }
    l_val <- .log_mean(y_final, y0)
    valid <- f0 > 0 & f_final > 0
    log_ratios <- ifelse(valid, log(f_final / f0), 0)
    list(
      add = l_val * log_ratios,
      mult_log = if (!is.na(l_total) && l_total != 0) {
        (l_val / l_total) * log_ratios
      } else {
        rep(0, n_factors)
      }
    )
  }) |>
    purrr::compact()

  add <- purrr::reduce(
    purrr::map(per_group, "add"),
    `+`,
    .init = rep(0, n_factors)
  )
  mult_log <- purrr::reduce(
    purrr::map(per_group, "mult_log"),
    `+`,
    .init = rep(0, n_factors)
  )
  mult <- if (!is.na(l_total) && l_total == 0) {
    rep(1, n_factors)
  } else {
    exp(mult_log)
  }
  .lmdi_contribs_list(add, mult)
}

.lmdi_contribs_list <- function(add, mult) {
  list(
    add = add,
    mult = mult,
    mult_log = ifelse(mult > 0, log(mult), NA_real_)
  )
}

# Additive LMDI-I in the analytical zero-value limit (`zero_method =
# "limit"`, #69). Each group's target and factors are evaluated as
# `coef * delta^power` (see `.lmdi_monomial_sum()`), and the contribution is
# the limit of the small-value result as delta -> 0 (see the "Zero values"
# section of `calculate_lmdi()`). Multiplicative indices follow from the
# LMDI-I relation ln(D_k) = additive_k / L(V_T, V_0).
.lmdi_contributions_limit <- function(
  period_data,
  group_info,
  identity_info,
  period_totals
) {
  group_vars <- group_info$group_vars
  if (
    !is.null(group_vars) &&
      (anyNA(.lmdi_col_df(period_data$d0, group_vars)) ||
        anyNA(.lmdi_col_df(period_data$d_final, group_vars)))
  ) {
    groups <- group_info$groups
    factors <- identity_info$factors
    per_group <- purrr::map(seq_len(nrow(groups)), \(g) {
      group_vals <- as.list(groups[g, , drop = FALSE])
      .lmdi_group_limit(period_data, group_info, identity_info, group_vals)
    }) |>
      purrr::compact()
    add <- purrr::reduce(per_group, `+`, .init = rep(0, length(factors)))
    .lmdi_warn_nonfinite_limit(add, period_data$t0, period_data$t_final)
    y0 <- period_totals$y0_total
    y_final <- period_totals$y_final_total
    mult <- if (!is.na(y0) && !is.na(y_final) && y0 > 0 && y_final > 0) {
      exp(add / .log_mean(y_final, y0))
    } else {
      rep(NA_real_, length(factors))
    }
    return(.lmdi_contribs_list(add, mult))
  }

  panel_dt <- .lmdi_period_to_panel(period_data, group_vars, identity_info)
  ap_tbl <- tibble::new_tibble(
    list(.aid = 1L, .t0 = 1L, .tf = 2L),
    nrow = 1L
  )
  specs <- lapply(identity_info$factors, .lmdi_factor_spec)
  aggs <- .lmdi_aggregate_all_levels(
    panel_dt,
    group_vars,
    identity_info$target_var,
    specs,
    is_limit = TRUE
  )
  work <- .lmdi_build_work_table(panel_dt, ap_tbl, group_vars)
  evaluated <- .lmdi_eval_limit_vec(
    work,
    aggs,
    group_vars,
    identity_info$target_var,
    specs,
    n_ap = 1L,
    y0_total = period_totals$y0_total,
    y_final_total = period_totals$y_final_total,
    t0_vals = period_data$t0,
    tf_vals = period_data$t_final
  )
  .lmdi_contribs_list(evaluated$add[1L, ], evaluated$mult[1L, ])
}

.lmdi_warn_nonfinite_limit <- function(add_vec, t0, t_final) {
  if (!anyNA(add_vec)) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "LMDI period {t0}-{t_final}: the zero-value
     limit has no finite value for at least one sub-category.",
    "i" = "Either a factor goes to zero while another goes to infinity
           (a positive numerator over a zero denominator, e.g. emissions
           with no activity), or the target reaches or leaves zero while
           no factor does, so the data break the identity.",
    "i" = "Affected contributions are {.val {NA}}."
  ))
  invisible(NULL)
}

.lmdi_slice_monomial <- function(x) {
  if (length(x) == 0L) {
    return(list(coef = 1, power = 1))
  }
  .lmdi_monomial_sum(x)
}

.lmdi_group_limit <- function(
  period_data,
  group_info,
  identity_info,
  group_vals
) {
  index <- group_info$group_index_str
  target_var <- identity_info$target_var
  y0 <- .filter_by_group(period_data$d0, index, group_vals)[[target_var]] |>
    .lmdi_slice_monomial()
  y_final <- .filter_by_group(period_data$d_final, index, group_vals)[[
    target_var
  ]] |>
    .lmdi_slice_monomial()
  f0 <- .lmdi_eval_factors_limit(period_data$d0, identity_info, group_vals)
  f_final <- .lmdi_eval_factors_limit(
    period_data$d_final,
    identity_info,
    group_vals
  )
  values <- c(
    unlist(y0),
    unlist(y_final),
    unlist(f0),
    unlist(f_final)
  )
  if (anyNA(values)) {
    return(rep(NA_real_, length(identity_info$factors)))
  }
  .lmdi_limit_terms(y0, y_final, f0, f_final)
}

.lmdi_eval_factors_limit <- function(df_period, identity_info, group_vals) {
  parts <- purrr::map(
    identity_info$factors,
    \(factor) .lmdi_factor_monomial(df_period, factor, group_vals)
  )
  list(
    coef = purrr::map_dbl(parts, "coef"),
    power = purrr::map_dbl(parts, "power")
  )
}

.lmdi_factor_monomial <- function(df_period, factor, group_vals) {
  spec <- .lmdi_factor_spec(factor)
  num <- .filter_by_group(df_period, spec$num_group, group_vals)[[
    spec$num_var
  ]] |>
    .lmdi_slice_monomial()
  if (is.na(spec$den_var)) {
    return(num)
  }
  den <- .filter_by_group(df_period, spec$den_group, group_vals)[[
    spec$den_var
  ]] |>
    .lmdi_slice_monomial()
  list(coef = num$coef / den$coef, power = num$power - den$power)
}

# Sum of values in which every zero stands for delta -> 0, written as
# `coef * delta^power`: any non-zero sum is order 0; a sum of n zeros is
# n * delta (order 1). An empty or cancelling sum cannot be written this way
# and is `NA`, marking the sub-category as non-finite (#2297).
.lmdi_monomial_sum <- function(x) {
  x <- dplyr::coalesce(as.numeric(x), 0)
  total <- sum(x)
  if (!is.na(total) && total != 0) {
    return(list(coef = total, power = 0))
  }
  if (length(x) > 0 && all(x == 0)) {
    return(list(coef = length(x), power = 1))
  }
  list(coef = NA_real_, power = NA_real_)
}

# Limit of L(y_T, y_0) * ln(f_T / f_0) for every factor as delta -> 0.
# The target's change is taken from its own values; how it is shared follows
# the factors' orders, whose total is the order of the factor product. That
# product, not the recorded zero, fixes the target's order in the identity
# (two zero factors make it delta^2), so a lone zero target is not used as
# an order. `NA` marks a sub-category with no finite limit.
.lmdi_limit_terms <- function(y0, y_final, f0, f_final) {
  n_factors <- length(f0$coef)
  power_change <- f_final$power - f0$power
  if (y0$power == 0 && y_final$power == 0) {
    if (any(power_change != 0)) {
      return(rep(NA_real_, n_factors))
    }
    valid <- f0$coef > 0 & f_final$coef > 0
    log_ratios <- ifelse(valid, log(f_final$coef / f0$coef), 0)
    return(.log_mean(y_final$coef, y0$coef) * log_ratios)
  }
  if (min(y0$power, y_final$power) > 0) {
    return(rep(0, n_factors))
  }
  sum_p0 <- sum(f0$power)
  sum_pf <- sum(f_final$power)
  order_mismatch <- ((y0$power > 0) != (sum_p0 > 0)) ||
    ((y_final$power > 0) != (sum_pf > 0)) ||
    (y0$power == 0 && sum_p0 != 0) ||
    (y_final$power == 0 && sum_pf != 0)
  total_power_change <- sum_pf - sum_p0
  if (order_mismatch || total_power_change == 0) {
    return(rep(NA_real_, n_factors))
  }
  change <- (y_final$power == 0) * y_final$coef - (y0$power == 0) * y0$coef
  change * power_change / total_power_change
}

.lmdi_build_result <- function(
  period_data,
  period_totals,
  identity_info,
  contribs,
  analysis_info
) {
  t0 <- period_data$t0
  t_final <- period_data$t_final
  period_years <- period_totals$period_years
  y0_total <- period_totals$y0_total
  y_final_total <- period_totals$y_final_total
  total_change <- period_totals$total_change

  factors <- identity_info$factors
  factor_labels <- identity_info$factor_labels
  target_label_final <- identity_info$target_label_final
  identity <- identity_info$identity
  target_var <- identity_info$target_var

  analysis_cols <- analysis_info$cols
  analysis_values <- analysis_info$values

  period_id <- paste(t0, t_final, sep = "-")
  target_ratio <- if (!is.na(y0_total) && y0_total > 0) {
    y_final_total / y0_total
  } else {
    NA_real_
  }
  additive_gap <- total_change - sum(contribs$add)
  mult_product <- prod(contribs$mult)
  multiplicative_gap <- if (
    is.na(target_ratio) || is.na(mult_product) || mult_product == 0
  ) {
    NA_real_
  } else {
    target_ratio / mult_product
  }

  factor_rows <- tibble::tibble(
    period = rep(period_id, length(factors)),
    period_years = period_years,
    factor_label = factor_labels,
    factor_formula = factors,
    component_type = "factor",
    identity = identity,
    identity_var = target_var,
    target_initial = NA_real_,
    target_final = NA_real_,
    total_change = NA_real_,
    percentage_change = NA_real_,
    additive = contribs$add,
    multiplicative = contribs$mult,
    multiplicative_log = contribs$mult_log,
    closure_gap_additive = NA_real_,
    closure_gap_ratio = NA_real_,
    method_zero_handling = identity_info$zero_method
  )

  target_row <- tibble::tibble(
    period = period_id,
    period_years = period_years,
    factor_label = target_label_final,
    factor_formula = target_var,
    component_type = "target",
    identity = identity,
    identity_var = target_var,
    target_initial = y0_total,
    target_final = y_final_total,
    total_change = total_change,
    percentage_change = if (!is.na(y0_total) && y0_total != 0) {
      (total_change / y0_total) * 100
    } else {
      NA_real_
    },
    additive = total_change,
    multiplicative = target_ratio,
    multiplicative_log = if (!is.na(target_ratio) && target_ratio > 0) {
      log(target_ratio)
    } else {
      NA_real_
    },
    closure_gap_additive = additive_gap,
    closure_gap_ratio = multiplicative_gap,
    method_zero_handling = identity_info$zero_method
  )

  if (length(analysis_cols) > 0) {
    extra_cols <- stats::setNames(
      lapply(analysis_cols, \(nm) analysis_values[[nm]]),
      analysis_cols
    )
    factor_rows <- dplyr::bind_cols(
      factor_rows,
      tibble::as_tibble(lapply(extra_cols, rep, times = nrow(factor_rows)))
    )
    target_row <- dplyr::bind_cols(target_row, tibble::as_tibble(extra_cols))
  }

  dplyr::bind_rows(factor_rows, target_row)
}

.lmdi_detect_group_vars <- function(identity, verbose) {
  selectors_detected <- .extract_selectors(identity)
  if (length(selectors_detected) > 0) {
    if (verbose) {
      cli::cli_inform(
        "Auto-detected selectors: {paste(selectors_detected, collapse = ', ')}"
      )
    }
    selectors_detected
  } else {
    NULL
  }
}

.lmdi_process_all_groups <- function(
  data,
  periods,
  time_var,
  group_vars,
  identity_info,
  analysis_cols
) {
  if (nrow(data) == 0L || nrow(periods) == 0L) {
    return(list(results = list()))
  }
  if (!is.null(group_vars) && anyNA(.lmdi_col_df(data, group_vars))) {
    return(.lmdi_process_groups_na(
      data,
      periods,
      {{ time_var }},
      group_vars,
      identity_info,
      analysis_cols
    ))
  }

  time_var_str <- rlang::as_name(rlang::enquo(time_var))
  specs <- lapply(identity_info$factors, .lmdi_factor_spec)
  prep <- .lmdi_prepare_panel_ids(
    data,
    periods,
    time_var_str,
    group_vars,
    identity_info,
    specs,
    analysis_cols
  )
  if (is.null(prep) || nrow(prep$ap_tbl) == 0L) {
    return(list(results = list()))
  }

  is_limit <- identical(identity_info$zero_method, "limit")
  aggs <- .lmdi_aggregate_all_levels(
    prep$panel_dt,
    group_vars,
    identity_info$target_var,
    specs,
    is_limit = is_limit
  )
  tot_agg <- aggs[[".__all__"]]
  t0_tot_idx <- .tlcp_lmdi_lookup_agg(
    tot_agg,
    prep$ap_tbl$.aid,
    prep$ap_tbl$.t0,
    NULL
  )
  tf_tot_idx <- .tlcp_lmdi_lookup_agg(
    tot_agg,
    prep$ap_tbl$.aid,
    prep$ap_tbl$.tf,
    NULL
  )
  t_col <- match(identity_info$target_var, tot_agg$vars)
  y0_total <- tot_agg$raw_sum[t0_tot_idx, t_col]
  y_final_total <- tot_agg$raw_sum[tf_tot_idx, t_col]

  work <- .lmdi_build_work_table(prep$panel_dt, prep$ap_tbl, group_vars)
  n_ap <- nrow(prep$ap_tbl)
  t0_vals <- periods$t0[prep$ap_tbl$.pid]
  tf_vals <- periods$t_t[prep$ap_tbl$.pid]

  evaluated <- if (is_limit) {
    .lmdi_eval_limit_vec(
      work,
      aggs,
      group_vars,
      identity_info$target_var,
      specs,
      n_ap = n_ap,
      y0_total = y0_total,
      y_final_total = y_final_total,
      t0_vals = t0_vals,
      tf_vals = tf_vals
    )
  } else {
    .lmdi_eval_small_vec(
      work,
      aggs,
      group_vars,
      identity_info$target_var,
      specs,
      n_ap = n_ap,
      y0_total = y0_total,
      y_final_total = y_final_total
    )
  }

  out <- .lmdi_build_all_results(
    prep = prep,
    periods = periods,
    identity_info = identity_info,
    analysis_cols = analysis_cols,
    y0_total = y0_total,
    y_final_total = y_final_total,
    add_mat = evaluated$add,
    mult_mat = evaluated$mult
  )
  .lmdi_check_closure_vec(
    prep = prep,
    periods = periods,
    analysis_cols = analysis_cols,
    y0_total = y0_total,
    y_final_total = y_final_total,
    add_mat = evaluated$add,
    mult_mat = evaluated$mult,
    tolerance_add = 1e-6,
    tolerance_mult = 1e-6
  )
  list(results = list(out))
}

.lmdi_process_groups_na <- function(
  data,
  periods,
  time_var,
  group_vars,
  identity_info,
  analysis_cols
) {
  analysis_groups <- if (length(analysis_cols) == 0) {
    tibble::tibble(.analysis_id = 1)
  } else {
    data |> dplyr::distinct(dplyr::across(dplyr::all_of(analysis_cols)))
  }

  results_all <- purrr::map(seq_len(nrow(analysis_groups)), function(idx) {
    subset_info <- .lmdi_get_analysis_subset(
      data,
      analysis_groups,
      idx,
      analysis_cols
    )
    if (is.null(subset_info)) {
      return(NULL)
    }
    analysis_info <- list(cols = analysis_cols, values = subset_info$values)
    period_results <- purrr::map(
      seq_len(nrow(periods)),
      \(p) {
        .lmdi_calc_period(
          subset_info$data,
          periods,
          p,
          {{ time_var }},
          group_vars,
          identity_info,
          analysis_info
        )
      }
    ) |>
      purrr::compact()
    if (length(period_results) == 0) {
      return(NULL)
    }
    analysis_result <- dplyr::bind_rows(period_results)
    .lmdi_closure_check(analysis_result, analysis_cols, 1e-6, 1e-6)
    analysis_result
  }) |>
    purrr::compact()

  list(results = results_all)
}

.lmdi_split_group <- function(index_str) {
  if (is.null(index_str) || is.na(index_str) || !nzchar(index_str)) {
    return(character(0))
  }
  sort(unique(stringr::str_split_1(index_str, "\\+")))
}

.lmdi_level_key <- function(cols) {
  if (length(cols) == 0L) ".__all__" else paste(cols, collapse = "\r")
}

.lmdi_needed_vars <- function(target_var, specs) {
  unique(c(
    target_var,
    vapply(specs, `[[`, character(1), "num_var"),
    stats::na.omit(vapply(specs, `[[`, character(1), "den_var"))
  ))
}

.lmdi_period_to_panel <- function(period_data, group_vars, identity_info) {
  specs <- lapply(identity_info$factors, .lmdi_factor_spec)
  vars <- .lmdi_needed_vars(identity_info$target_var, specs)
  n0 <- nrow(period_data$d0)
  nf <- nrow(period_data$d_final)
  n_tot <- n0 + nf
  cols <- list(
    .aid = rep.int(1L, n_tot),
    .tid = c(rep.int(1L, n0), rep.int(2L, nf))
  )
  cards <- c(.aid = 1L, .tid = 2L)
  for (nm in group_vars) {
    raw_v <- c(period_data$d0[[nm]], period_data$d_final[[nm]])
    enc <- .tlcp_lmdi_encode_col(raw_v)
    cols[[nm]] <- enc$id
    cards[[nm]] <- enc$n
  }
  for (nm in setdiff(vars, group_vars)) {
    cols[[nm]] <- c(period_data$d0[[nm]], period_data$d_final[[nm]])
  }
  out <- tibble::new_tibble(cols, nrow = n_tot)
  attr(out, "tlcp_cards") <- cards
  out
}

.tlcp_lmdi_encode_col <- function(v) {
  if (length(v) == 0L) {
    return(list(id = integer(0), n = 0L))
  }
  if (is.character(v)) {
    u <- unique(v)
    return(list(id = data.table::chmatch(v, u), n = length(u)))
  }
  g <- vctrs::vec_group_id(v)
  list(id = g, n = attr(g, "n"))
}

.lmdi_prepare_panel_ids <- function(
  data,
  periods,
  time_var_str,
  group_vars,
  identity_info,
  specs,
  analysis_cols
) {
  keep_row <- purrr::reduce(
    analysis_cols,
    \(acc, nm) acc & !is.na(data[[nm]]),
    .init = rep(TRUE, nrow(data))
  )
  needed_times <- unique(c(periods$t0, periods$t_t))
  needed_times <- needed_times[!is.na(needed_times)]
  if (length(needed_times) == 0L) {
    return(NULL)
  }
  time_vec <- data[[time_var_str]]
  use_chr <- is.factor(time_vec) ||
    is.character(time_vec) ||
    is.factor(needed_times) ||
    is.character(needed_times)
  if (use_chr) {
    time_key <- as.character(time_vec)
    need_key <- as.character(needed_times)
    p_t0 <- data.table::chmatch(as.character(periods$t0), need_key)
    p_tf <- data.table::chmatch(as.character(periods$t_t), need_key)
  } else {
    time_key <- time_vec
    need_key <- needed_times
    p_t0 <- match(periods$t0, need_key)
    p_tf <- match(periods$t_t, need_key)
  }

  # Match distinct analysis groups in first-appearance order across full data
  # (matching original `distinct(analysis_cols)` before period filtering).
  if (length(analysis_cols) == 0L) {
    aid_all <- rep.int(1L, nrow(data))
    ag_tbl <- tibble::new_tibble(list(.aid = 1L), nrow = 1L)
    n_ag <- 1L
  } else {
    non_na_idx <- which(keep_row)
    if (length(non_na_idx) == 0L) {
      return(NULL)
    }
    if (length(analysis_cols) == 1L) {
      ac <- data[[analysis_cols]][non_na_idx]
      if (is.character(ac)) {
        u_ac <- unique(ac)
        gid <- data.table::chmatch(ac, u_ac)
        n_ag <- length(u_ac)
        ag_tbl <- tibble::new_tibble(
          stats::setNames(list(u_ac), analysis_cols),
          nrow = n_ag
        )
      } else {
        gid <- vctrs::vec_group_id(ac)
        n_ag <- attr(gid, "n")
        ag_tbl <- tibble::new_tibble(
          stats::setNames(list(ac[!duplicated(gid)]), analysis_cols),
          nrow = n_ag
        )
      }
    } else {
      ag_raw <- .lmdi_col_df(data, analysis_cols)[non_na_idx, , drop = FALSE]
      gid <- vctrs::vec_group_id(ag_raw)
      n_ag <- attr(gid, "n")
      ag_tbl <- ag_raw[!duplicated(gid), , drop = FALSE]
    }
    aid_all <- integer(nrow(data))
    aid_all[non_na_idx] <- gid
  }

  tid_all <- if (use_chr) {
    data.table::chmatch(time_key, need_key)
  } else {
    match(time_key, need_key)
  }
  keep_row <- keep_row & !is.na(tid_all)
  if (!any(keep_row)) {
    return(NULL)
  }

  idx <- which(keep_row)
  vars <- .lmdi_needed_vars(identity_info$target_var, specs)
  panel_cols <- list(.aid = aid_all[idx], .tid = tid_all[idx])
  cards <- c(.aid = as.integer(n_ag), .tid = as.integer(length(need_key)))
  for (nm in group_vars) {
    enc <- .tlcp_lmdi_encode_col(data[[nm]][idx])
    panel_cols[[nm]] <- enc$id
    cards[[nm]] <- enc$n
  }
  for (nm in setdiff(vars, group_vars)) {
    panel_cols[[nm]] <- data[[nm]][idx]
  }
  panel_dt <- tibble::new_tibble(panel_cols, nrow = length(idx))
  attr(panel_dt, "tlcp_cards") <- cards

  n_per <- nrow(periods)
  ap_aid <- rep(seq_len(n_ag), each = n_per)
  ap_pid <- rep.int(seq_len(n_per), n_ag)
  ap_t0 <- p_t0[ap_pid]
  ap_tf <- p_tf[ap_pid]

  n_ag_d <- as.numeric(n_ag)
  present <- unique(panel_dt$.aid + n_ag_d * (panel_dt$.tid - 1L))
  ok <- !is.na(ap_t0) &
    !is.na(ap_tf) &
    ((ap_aid + n_ag_d * (ap_t0 - 1L)) %in% present) &
    ((ap_aid + n_ag_d * (ap_tf - 1L)) %in% present)

  ap_tbl <- tibble::new_tibble(
    list(
      .aid = ap_aid[ok],
      .pid = ap_pid[ok],
      .t0 = ap_t0[ok],
      .tf = ap_tf[ok]
    ),
    nrow = sum(ok)
  )
  list(panel_dt = panel_dt, ag_tbl = ag_tbl, ap_tbl = ap_tbl)
}

.tlcp_lmdi_pack_spec <- function(cards, cols) {
  all_cols <- c(".aid", ".tid", cols)
  if (is.null(cards) || !all(all_cols %in% names(cards))) {
    return(NULL)
  }
  cs <- as.numeric(cards[all_cols])
  if (any(cs <= 0)) {
    return(NULL)
  }
  n_slots <- prod(cs)
  if (!is.finite(n_slots) || n_slots > 4.5e15) {
    return(NULL)
  }
  strides <- c(1, cumprod(cs[-length(cs)]))
  list(
    cols = cols,
    strides = strides,
    n_slots = n_slots,
    use_lut = n_slots <= 5e6
  )
}

.tlcp_lmdi_pack_key <- function(aid, tid, df, cols, strides, as_int = FALSE) {
  if (as_int) {
    key <- aid + as.integer(strides[[2L]]) * (tid - 1L)
    if (length(cols) > 0L) {
      for (j in seq_along(cols)) {
        key <- key + as.integer(strides[[j + 2L]]) * (df[[cols[[j]]]] - 1L)
      }
    }
    return(key)
  }
  key <- as.numeric(aid) + strides[[2L]] * (tid - 1L)
  if (length(cols) > 0L) {
    for (j in seq_along(cols)) {
      key <- key + strides[[j + 2L]] * (df[[cols[[j]]]] - 1L)
    }
  }
  key
}

.tlcp_lmdi_lookup_agg <- function(agg, aid, tid, df) {
  if (identical(agg$key_mode, "lut")) {
    k <- .tlcp_lmdi_pack_key(aid, tid, df, agg$cols, agg$strides, as_int = TRUE)
    return(agg$lut[k])
  }
  if (identical(agg$key_mode, "packed")) {
    k <- .tlcp_lmdi_pack_key(
      aid,
      tid,
      df,
      agg$cols,
      agg$strides,
      as_int = FALSE
    )
    return(match(k, agg$u_packed))
  }
  q_cols <- c(
    list(.aid = aid, .tid = tid),
    if (length(agg$cols) > 0L) unclass(df)[agg$cols] else list()
  )
  vctrs::vec_match(tibble::new_tibble(q_cols, nrow = length(aid)), agg$u_keys)
}

.lmdi_aggregate_all_levels <- function(
  panel_dt,
  group_vars,
  target_var,
  specs,
  is_limit
) {
  target_cols <- if (is.null(group_vars)) {
    character(0)
  } else {
    sort(unique(group_vars))
  }
  reqs <- c(
    list(
      list(cols = character(0), var = target_var),
      list(cols = target_cols, var = target_var)
    ),
    unlist(
      lapply(specs, .lmdi_spec_level_reqs),
      recursive = FALSE
    )
  )
  keys <- vapply(reqs, \(r) .lmdi_level_key(r$cols), character(1))
  u_keys <- unique(keys)
  stats::setNames(
    lapply(u_keys, function(key) {
      idx <- which(keys == key)
      cols <- reqs[[idx[[1L]]]]$cols
      vars <- unique(vapply(reqs[idx], `[[`, character(1), "var"))
      .lmdi_agg_level(panel_dt, cols, vars, is_limit)
    }),
    u_keys
  )
}

.lmdi_spec_level_reqs <- function(spec) {
  out <- list(list(
    cols = .lmdi_split_group(spec$num_group),
    var = spec$num_var
  ))
  if (!is.na(spec$den_var)) {
    out[[2L]] <- list(
      cols = .lmdi_split_group(spec$den_group),
      var = spec$den_var
    )
  }
  out
}

.lmdi_agg_level <- function(panel_dt, cols, vars, is_limit) {
  n_rows <- nrow(panel_dt)
  n_vars <- length(vars)
  val_mat <- matrix(0, nrow = n_rows, ncol = n_vars)
  for (j in seq_len(n_vars)) {
    v <- as.numeric(panel_dt[[vars[[j]]]])
    if (is_limit && anyNA(v)) {
      v[is.na(v)] <- 0
    }
    val_mat[, j] <- v
  }

  pspec <- .tlcp_lmdi_pack_spec(attr(panel_dt, "tlcp_cards"), cols)
  key_mode <- "vctrs"
  u_keys <- NULL
  u_packed <- NULL
  lut <- NULL
  strides <- NULL

  if (!is.null(pspec) && pspec$use_lut) {
    key_mode <- "lut"
    strides <- pspec$strides
    n_slots <- as.integer(pspec$n_slots)
    p_key <- .tlcp_lmdi_pack_key(
      panel_dt$.aid,
      panel_dt$.tid,
      panel_dt,
      cols,
      strides,
      as_int = TRUE
    )
    cnt <- tabulate(p_key, nbins = n_slots)
    if (all(cnt <= 1L)) {
      # Every key occurs at most once: no rowsum aggregation needed.
      lut <- rep(NA_integer_, n_slots)
      lut[p_key] <- seq_len(n_rows)
      if (!is_limit) {
        s_mat <- val_mat
        if (anyNA(s_mat)) {
          s_mat[is.na(s_mat)] <- 0
        }
        return(list(
          key_mode = key_mode,
          lut = lut,
          strides = strides,
          cols = cols,
          vars = vars,
          raw_sum = s_mat
        ))
      }
      is_nz <- !is.na(val_mat) & val_mat != 0
      coef_mat <- ifelse(is_nz, val_mat, 1)
      pow_mat <- ifelse(is_nz, 0, 1)
      return(list(
        key_mode = key_mode,
        lut = lut,
        strides = strides,
        cols = cols,
        vars = vars,
        raw_sum = val_mat,
        coef = coef_mat,
        power = pow_mat
      ))
    }
    u_p <- which(cnt > 0L)
    n_g <- length(u_p)
    lut <- rep(NA_integer_, n_slots)
    lut[u_p] <- seq_len(n_g)
    g <- lut[p_key]
    n_vec <- as.numeric(cnt[u_p])
  } else if (!is.null(pspec)) {
    key_mode <- "packed"
    strides <- pspec$strides
    p_key <- .tlcp_lmdi_pack_key(
      panel_dt$.aid,
      panel_dt$.tid,
      panel_dt,
      cols,
      strides,
      as_int = FALSE
    )
    u_packed <- unique(p_key)
    n_g <- length(u_packed)
    g <- match(p_key, u_packed)
    n_vec <- as.numeric(tabulate(g, nbins = n_g))
  } else {
    keys <- panel_dt[c(".aid", ".tid", cols)]
    g <- vctrs::vec_group_id(keys)
    n_g <- attr(g, "n")
    u_keys <- keys[!duplicated(g), , drop = FALSE]
    n_vec <- as.numeric(tabulate(g, nbins = n_g))
  }

  if (!is_limit) {
    s_mat <- rowsum(val_mat, g, reorder = TRUE, na.rm = TRUE)
    return(list(
      key_mode = key_mode,
      u_keys = u_keys,
      u_packed = u_packed,
      lut = lut,
      strides = strides,
      cols = cols,
      vars = vars,
      raw_sum = s_mat
    ))
  }

  s_mat <- rowsum(val_mat, g, reorder = TRUE)
  nz_mat <- rowsum(+(val_mat != 0), g, reorder = TRUE)
  coef_mat <- matrix(NA_real_, nrow = n_g, ncol = n_vars)
  pow_mat <- matrix(NA_real_, nrow = n_g, ncol = n_vars)
  is_nz <- !is.na(s_mat) & s_mat != 0
  all_z <- !is.na(s_mat) & !is_nz & (nz_mat == 0)
  coef_mat[is_nz] <- s_mat[is_nz]
  pow_mat[is_nz] <- 0
  n_mat <- rep.int(n_vec, n_vars)
  coef_mat[all_z] <- n_mat[all_z]
  pow_mat[all_z] <- 1

  list(
    key_mode = key_mode,
    u_keys = u_keys,
    u_packed = u_packed,
    lut = lut,
    strides = strides,
    cols = cols,
    vars = vars,
    raw_sum = s_mat,
    coef = coef_mat,
    power = pow_mat
  )
}

.lmdi_build_work_table <- function(panel_dt, ap_tbl, group_vars) {
  n_ap <- nrow(ap_tbl)
  if (is.null(group_vars)) {
    return(tibble::new_tibble(
      list(
        .ap_id = seq_len(n_ap),
        .aid = ap_tbl$.aid,
        .t0 = ap_tbl$.t0,
        .tf = ap_tbl$.tf
      ),
      nrow = n_ap
    ))
  }

  cards <- attr(panel_dt, "tlcp_cards")
  pspec <- .tlcp_lmdi_pack_spec(cards, group_vars)
  if (!is.null(pspec) && pspec$use_lut) {
    n_slots <- as.integer(pspec$n_slots)
    p_key <- .tlcp_lmdi_pack_key(
      panel_dt$.aid,
      panel_dt$.tid,
      panel_dt,
      group_vars,
      pspec$strides,
      as_int = TRUE
    )
    cnt <- tabulate(p_key, nbins = n_slots)
    if (all(cnt == 1L)) {
      # Fully balanced Cartesian panel: every (.aid, .tid) has all selector tuples.
      n_aid <- as.integer(cards[[".aid"]])
      n_tid <- as.integer(cards[[".tid"]])
      n_sel <- as.integer(n_slots %/% (n_aid * n_tid))
      n_work <- n_ap * n_sel
      work_ap <- rep(seq_len(n_ap), each = n_sel)
      work_cols <- list(
        .ap_id = work_ap,
        .aid = ap_tbl$.aid[work_ap],
        .t0 = ap_tbl$.t0[work_ap],
        .tf = ap_tbl$.tf[work_ap]
      )
      # Match tidyr::complete order (first group_var slowest, last fastest)
      # so floating-point summation order stays bit-for-bit identical.
      each_n <- n_sel
      times_n <- 1L
      for (nm in group_vars) {
        nc <- as.integer(cards[[nm]])
        each_n <- each_n %/% nc
        sel_col <- rep(rep(seq_len(nc), each = each_n), times = times_n)
        work_cols[[nm]] <- rep.int(sel_col, n_ap)
        times_n <- times_n * nc
      }
      return(tibble::new_tibble(work_cols, nrow = n_work))
    }
    d0_keep <- !duplicated(p_key)
    d0_u <- panel_dt[d0_keep, c(".aid", ".tid", group_vars), drop = FALSE]
  } else {
    d0_keys <- panel_dt[c(".aid", ".tid", group_vars)]
    d0_u <- d0_keys[!duplicated(vctrs::vec_group_id(d0_keys)), , drop = FALSE]
  }

  loc <- vctrs::vec_group_loc(d0_u[c(".aid", ".tid")])
  ap_t0_keys <- tibble::new_tibble(
    list(.aid = ap_tbl$.aid, .tid = ap_tbl$.t0),
    nrow = n_ap
  )
  ap_tf_keys <- tibble::new_tibble(
    list(.aid = ap_tbl$.aid, .tid = ap_tbl$.tf),
    nrow = n_ap
  )
  l0 <- loc$loc[vctrs::vec_match(ap_t0_keys, loc$key)]
  lf <- loc$loc[vctrs::vec_match(ap_tf_keys, loc$key)]
  c0 <- lengths(l0)
  cf <- lengths(lf)
  ap_all <- c(rep.int(seq_len(n_ap), c0), rep.int(seq_len(n_ap), cf))
  idx_all <- c(
    unlist(l0, use.names = FALSE),
    unlist(lf, use.names = FALSE)
  )
  sel_id <- if (length(group_vars) == 1L) {
    d0_u[[group_vars]]
  } else {
    vctrs::vec_group_id(d0_u[group_vars])
  }
  keep_u <- !duplicated(
    vctrs::vec_group_id(
      tibble::new_tibble(
        list(.ap_id = ap_all, .sid = sel_id[idx_all]),
        nrow = length(ap_all)
      )
    )
  )
  work_ap <- ap_all[keep_u]
  d0_idx <- idx_all[keep_u]
  if (length(work_ap) > sum(c0)) {
    ord <- order(work_ap)
    work_ap <- work_ap[ord]
    d0_idx <- d0_idx[ord]
  }
  n_work <- length(work_ap)

  work_cols <- c(
    list(
      .ap_id = work_ap,
      .aid = ap_tbl$.aid[work_ap],
      .t0 = ap_tbl$.t0[work_ap],
      .tf = ap_tbl$.tf[work_ap]
    ),
    stats::setNames(
      lapply(group_vars, \(nm) d0_u[[nm]][d0_idx]),
      group_vars
    )
  )
  tibble::new_tibble(work_cols, nrow = n_work)
}

.lmdi_match_levels <- function(work, aggs) {
  w_aid <- work$.aid
  w_t0 <- work$.t0
  w_tf <- work$.tf
  stats::setNames(
    lapply(aggs, function(agg) {
      list(
        i0 = .tlcp_lmdi_lookup_agg(agg, w_aid, w_t0, work),
        if_ = .tlcp_lmdi_lookup_agg(agg, w_aid, w_tf, work)
      )
    }),
    names(aggs)
  )
}

.lmdi_eval_small_factor <- function(sp, aggs, matches) {
  nk <- .lmdi_level_key(.lmdi_split_group(sp$num_group))
  n_agg <- aggs[[nk]]
  n_col <- match(sp$num_var, n_agg$vars)
  num0 <- n_agg$raw_sum[matches[[nk]]$i0, n_col]
  numf <- n_agg$raw_sum[matches[[nk]]$if_, n_col]
  num0[is.na(num0)] <- 0
  numf[is.na(numf)] <- 0
  if (is.na(sp$den_var)) {
    return(list(f0 = num0, ff = numf))
  }
  dk <- .lmdi_level_key(.lmdi_split_group(sp$den_group))
  d_agg <- aggs[[dk]]
  d_col <- match(sp$den_var, d_agg$vars)
  den0 <- d_agg$raw_sum[matches[[dk]]$i0, d_col]
  denf <- d_agg$raw_sum[matches[[dk]]$if_, d_col]
  den0[is.na(den0)] <- 0
  denf[is.na(denf)] <- 0
  list(
    f0 = ifelse(den0 == 0, NA_real_, num0 / den0),
    ff = ifelse(denf == 0, NA_real_, numf / denf)
  )
}

.lmdi_eval_limit_factor <- function(sp, aggs, matches) {
  nk <- .lmdi_level_key(.lmdi_split_group(sp$num_group))
  n_agg <- aggs[[nk]]
  n_col <- match(sp$num_var, n_agg$vars)
  ni0 <- matches[[nk]]$i0
  nif <- matches[[nk]]$if_
  nc0 <- n_agg$coef[ni0, n_col]
  np0 <- n_agg$power[ni0, n_col]
  ncf <- n_agg$coef[nif, n_col]
  npf <- n_agg$power[nif, n_col]
  nc0[is.na(ni0)] <- 1
  np0[is.na(ni0)] <- 1
  ncf[is.na(nif)] <- 1
  npf[is.na(nif)] <- 1
  if (is.na(sp$den_var)) {
    return(list(c0 = nc0, p0 = np0, cf = ncf, pf = npf))
  }
  dk <- .lmdi_level_key(.lmdi_split_group(sp$den_group))
  d_agg <- aggs[[dk]]
  d_col <- match(sp$den_var, d_agg$vars)
  di0 <- matches[[dk]]$i0
  dif <- matches[[dk]]$if_
  dc0 <- d_agg$coef[di0, d_col]
  dp0 <- d_agg$power[di0, d_col]
  dcf <- d_agg$coef[dif, d_col]
  dpf <- d_agg$power[dif, d_col]
  dc0[is.na(di0)] <- 1
  dp0[is.na(di0)] <- 1
  dcf[is.na(dif)] <- 1
  dpf[is.na(dif)] <- 1
  list(c0 = nc0 / dc0, p0 = np0 - dp0, cf = ncf / dcf, pf = npf - dpf)
}

.lmdi_eval_small_vec <- function(
  work,
  aggs,
  group_vars,
  target_var,
  specs,
  n_ap,
  y0_total,
  y_final_total
) {
  n_factors <- length(specs)
  n_work <- nrow(work)
  add_mat <- matrix(0, nrow = n_ap, ncol = n_factors)
  mult_log_mat <- matrix(0, nrow = n_ap, ncol = n_factors)
  l_total <- .log_mean(y_final_total, y0_total)

  if (n_work > 0L && n_factors > 0L) {
    matches <- .lmdi_match_levels(work, aggs)
    t_key <- .lmdi_level_key(
      if (is.null(group_vars)) character(0) else sort(unique(group_vars))
    )
    t_agg <- aggs[[t_key]]
    t_col <- match(target_var, t_agg$vars)
    y0 <- t_agg$raw_sum[matches[[t_key]]$i0, t_col]
    yf <- t_agg$raw_sum[matches[[t_key]]$if_, t_col]
    y0[is.na(y0)] <- 0
    yf[is.na(yf)] <- 0

    f_parts <- lapply(
      specs,
      .lmdi_eval_small_factor,
      aggs = aggs,
      matches = matches
    )
    f0_mat <- matrix(
      unlist(lapply(f_parts, `[[`, "f0"), use.names = FALSE),
      nrow = n_work,
      ncol = n_factors
    )
    ff_mat <- matrix(
      unlist(lapply(f_parts, `[[`, "ff"), use.names = FALSE),
      nrow = n_work,
      ncol = n_factors
    )

    has_na <- rowSums(is.na(f0_mat) | is.na(ff_mat)) > 0L
    keep <- !is.na(y0) & !is.na(yf) & (y0 != 0) & (yf != 0) & !has_na
    if (any(keep)) {
      ap_k <- work$.ap_id[keep]
      l_val <- .log_mean(yf[keep], y0[keep])
      f0_k <- f0_mat[keep, , drop = FALSE]
      ff_k <- ff_mat[keep, , drop = FALSE]
      valid <- f0_k > 0 & ff_k > 0
      log_ratios <- matrix(0, nrow = nrow(f0_k), ncol = n_factors)
      log_ratios[valid] <- log(ff_k[valid] / f0_k[valid])
      terms <- l_val * log_ratios
      rs <- rowsum(terms, ap_k, reorder = FALSE)
      add_mat[as.integer(rownames(rs)), ] <- rs

      lt_k <- l_total[ap_k]
      nz_lt <- !is.na(lt_k) & lt_k != 0
      if (any(nz_lt)) {
        w_terms <- (l_val[nz_lt] / lt_k[nz_lt]) *
          log_ratios[nz_lt, , drop = FALSE]
        rs_m <- rowsum(w_terms, ap_k[nz_lt], reorder = FALSE)
        mult_log_mat[as.integer(rownames(rs_m)), ] <- rs_m
      }
    }
  }

  mult_mat <- exp(mult_log_mat)
  zero_lt <- !is.na(l_total) & l_total == 0
  if (any(zero_lt)) {
    mult_mat[zero_lt, ] <- 1
  }
  list(add = add_mat, mult = mult_mat)
}

.lmdi_eval_limit_vec <- function(
  work,
  aggs,
  group_vars,
  target_var,
  specs,
  n_ap,
  y0_total,
  y_final_total,
  t0_vals,
  tf_vals
) {
  n_factors <- length(specs)
  n_work <- nrow(work)
  add_mat <- matrix(0, nrow = n_ap, ncol = n_factors)

  if (n_work > 0L && n_factors > 0L) {
    matches <- .lmdi_match_levels(work, aggs)
    t_key <- .lmdi_level_key(
      if (is.null(group_vars)) character(0) else sort(unique(group_vars))
    )
    t_agg <- aggs[[t_key]]
    t_col <- match(target_var, t_agg$vars)
    ti0 <- matches[[t_key]]$i0
    tif <- matches[[t_key]]$if_
    y0_c <- t_agg$coef[ti0, t_col]
    y0_p <- t_agg$power[ti0, t_col]
    yf_c <- t_agg$coef[tif, t_col]
    yf_p <- t_agg$power[tif, t_col]
    y0_c[is.na(ti0)] <- 1
    y0_p[is.na(ti0)] <- 1
    yf_c[is.na(tif)] <- 1
    yf_p[is.na(tif)] <- 1

    f_parts <- lapply(
      specs,
      .lmdi_eval_limit_factor,
      aggs = aggs,
      matches = matches
    )
    f0_c <- matrix(
      unlist(lapply(f_parts, `[[`, "c0"), use.names = FALSE),
      nrow = n_work,
      ncol = n_factors
    )
    f0_p <- matrix(
      unlist(lapply(f_parts, `[[`, "p0"), use.names = FALSE),
      nrow = n_work,
      ncol = n_factors
    )
    ff_c <- matrix(
      unlist(lapply(f_parts, `[[`, "cf"), use.names = FALSE),
      nrow = n_work,
      ncol = n_factors
    )
    ff_p <- matrix(
      unlist(lapply(f_parts, `[[`, "pf"), use.names = FALSE),
      nrow = n_work,
      ncol = n_factors
    )

    has_na <- is.na(y0_c) |
      is.na(y0_p) |
      is.na(yf_c) |
      is.na(yf_p) |
      rowSums(is.na(f0_c) | is.na(f0_p) | is.na(ff_c) | is.na(ff_p)) > 0L
    keep <- !has_na
    terms <- matrix(NA_real_, nrow = n_work, ncol = n_factors)
    if (any(keep)) {
      terms[keep, ] <- .lmdi_limit_terms_mat(
        y0_c[keep],
        y0_p[keep],
        yf_c[keep],
        yf_p[keep],
        f0_c[keep, , drop = FALSE],
        f0_p[keep, , drop = FALSE],
        ff_c[keep, , drop = FALSE],
        ff_p[keep, , drop = FALSE]
      )
    }
    rs <- rowsum(terms, work$.ap_id, reorder = FALSE, na.rm = FALSE)
    add_mat[as.integer(rownames(rs)), ] <- rs
  }

  na_ap <- which(rowSums(is.na(add_mat)) > 0L)
  if (length(na_ap) > 0L) {
    purrr::walk(na_ap, function(ap) {
      .lmdi_warn_nonfinite_limit(add_mat[ap, ], t0_vals[ap], tf_vals[ap])
    })
  }

  mult_mat <- matrix(NA_real_, nrow = n_ap, ncol = n_factors)
  pos_tot <- !is.na(y0_total) &
    !is.na(y_final_total) &
    y0_total > 0 &
    y_final_total > 0
  if (any(pos_tot)) {
    lm_tot <- .log_mean(y_final_total[pos_tot], y0_total[pos_tot])
    mult_mat[pos_tot, ] <- exp(add_mat[pos_tot, , drop = FALSE] / lm_tot)
  }
  list(add = add_mat, mult = mult_mat)
}

.lmdi_limit_terms_mat <- function(
  y0_c,
  y0_p,
  yf_c,
  yf_p,
  f0_c,
  f0_p,
  ff_c,
  ff_p
) {
  n_rows <- length(y0_c)
  n_factors <- ncol(f0_c)
  terms <- matrix(0, nrow = n_rows, ncol = n_factors)
  power_change <- ff_p - f0_p

  both_pos <- y0_p == 0 & yf_p == 0
  if (any(both_pos)) {
    bp_idx <- which(both_pos)
    pc_bp <- power_change[bp_idx, , drop = FALSE]
    bad_bp <- rowSums(pc_bp != 0) > 0L
    if (any(bad_bp)) {
      terms[bp_idx[bad_bp], ] <- NA_real_
    }
    good_bp <- bp_idx[!bad_bp]
    if (length(good_bp) > 0L) {
      f0_g <- f0_c[good_bp, , drop = FALSE]
      ff_g <- ff_c[good_bp, , drop = FALSE]
      valid <- f0_g > 0 & ff_g > 0
      log_ratios <- matrix(0, nrow = length(good_bp), ncol = n_factors)
      log_ratios[valid] <- log(ff_g[valid] / f0_g[valid])
      terms[good_bp, ] <- .log_mean(yf_c[good_bp], y0_c[good_bp]) * log_ratios
    }
  }

  one_zero <- !both_pos & (pmin(y0_p, yf_p) <= 0)
  if (any(one_zero)) {
    oz_idx <- which(one_zero)
    sum_p0 <- rowSums(f0_p[oz_idx, , drop = FALSE])
    sum_pf <- rowSums(ff_p[oz_idx, , drop = FALSE])
    y0_oz <- y0_p[oz_idx]
    yf_oz <- yf_p[oz_idx]
    tot_pc <- sum_pf - sum_p0
    bad_oz <- tot_pc == 0 |
      ((y0_oz > 0) != (sum_p0 > 0)) |
      ((yf_oz > 0) != (sum_pf > 0)) |
      (y0_oz == 0 & sum_p0 != 0) |
      (yf_oz == 0 & sum_pf != 0)
    if (any(bad_oz)) {
      terms[oz_idx[bad_oz], ] <- NA_real_
    }
    good_oz <- oz_idx[!bad_oz]
    if (length(good_oz) > 0L) {
      change <- (yf_p[good_oz] == 0) *
        yf_c[good_oz] -
        (y0_p[good_oz] == 0) * y0_c[good_oz]
      terms[good_oz, ] <- (change / tot_pc[!bad_oz]) *
        power_change[good_oz, , drop = FALSE]
    }
  }

  terms
}

.lmdi_build_all_results <- function(
  prep,
  periods,
  identity_info,
  analysis_cols,
  y0_total,
  y_final_total,
  add_mat,
  mult_mat
) {
  ap_tbl <- prep$ap_tbl
  n_ap <- nrow(ap_tbl)
  factors <- identity_info$factors
  n_factors <- length(factors)
  stride <- n_factors + 1L
  n_rows <- n_ap * stride

  t0_vals <- periods$t0[ap_tbl$.pid]
  tf_vals <- periods$t_t[ap_tbl$.pid]
  period_id <- paste(t0_vals, tf_vals, sep = "-")
  p_years_all <- suppressWarnings(
    as.numeric(as.character(periods$t_t)) - as.numeric(as.character(periods$t0))
  )
  p_years_all[is.na(p_years_all)] <- 0
  period_years <- p_years_all[ap_tbl$.pid]

  total_change <- y_final_total - y0_total
  target_ratio <- ifelse(
    !is.na(y0_total) & y0_total > 0,
    y_final_total / y0_total,
    NA_real_
  )
  add_sum <- if (n_factors > 0L) rowSums(add_mat) else rep(0, n_ap)
  additive_gap <- total_change - add_sum
  mult_prod <- purrr::reduce(
    seq_len(n_factors),
    \(acc, k) acc * mult_mat[, k],
    .init = rep(1, n_ap)
  )
  mult_gap <- ifelse(
    is.na(target_ratio) | is.na(mult_prod) | mult_prod == 0,
    NA_real_,
    target_ratio / mult_prod
  )
  pct_change <- ifelse(
    !is.na(y0_total) & y0_total != 0,
    (total_change / y0_total) * 100,
    NA_real_
  )

  additive <- as.vector(t(cbind(add_mat, total_change)))
  multiplicative <- as.vector(t(cbind(mult_mat, target_ratio)))
  mult_log <- ifelse(
    !is.na(multiplicative) & multiplicative > 0,
    log(multiplicative),
    NA_real_
  )

  target_idx <- seq.int(stride, n_rows, by = stride)
  cols <- list(
    period = rep(period_id, each = stride),
    period_years = rep(period_years, each = stride),
    factor_label = rep.int(
      c(identity_info$factor_labels, identity_info$target_label_final),
      n_ap
    ),
    factor_formula = rep.int(c(factors, identity_info$target_var), n_ap),
    component_type = rep.int(c(rep.int("factor", n_factors), "target"), n_ap),
    identity = rep.int(identity_info$identity, n_rows),
    identity_var = rep.int(identity_info$target_var, n_rows),
    target_initial = .lmdi_fill_target_col(y0_total, target_idx, n_rows),
    target_final = .lmdi_fill_target_col(y_final_total, target_idx, n_rows),
    total_change = .lmdi_fill_target_col(total_change, target_idx, n_rows),
    percentage_change = .lmdi_fill_target_col(pct_change, target_idx, n_rows),
    additive = additive,
    multiplicative = multiplicative,
    multiplicative_log = mult_log,
    closure_gap_additive = .lmdi_fill_target_col(
      additive_gap,
      target_idx,
      n_rows
    ),
    closure_gap_ratio = .lmdi_fill_target_col(mult_gap, target_idx, n_rows),
    method_zero_handling = rep.int(identity_info$zero_method, n_rows)
  )

  if (length(analysis_cols) > 0L) {
    ag_idx <- rep(ap_tbl$.aid, each = stride)
    extra <- stats::setNames(
      lapply(analysis_cols, \(nm) prep$ag_tbl[[nm]][ag_idx]),
      analysis_cols
    )
    cols <- c(cols, extra)
  }

  tibble::new_tibble(cols, nrow = n_rows)
}

.lmdi_fill_target_col <- function(vals, target_idx, n_rows) {
  out <- rep(NA_real_, n_rows)
  out[target_idx] <- vals
  out
}

.lmdi_check_closure_vec <- function(
  prep,
  periods,
  analysis_cols,
  y0_total,
  y_final_total,
  add_mat,
  mult_mat,
  tolerance_add,
  tolerance_mult
) {
  ap_tbl <- prep$ap_tbl
  n_ap <- nrow(ap_tbl)
  n_factors <- ncol(add_mat)
  total_change <- y_final_total - y0_total
  add_sum <- if (n_factors > 0L) rowSums(add_mat) else rep(0, n_ap)
  add_diff <- total_change - add_sum
  add_scale <- pmax(1, abs(y0_total), abs(y_final_total), na.rm = TRUE)
  bad_add <- !is.na(add_diff) & abs(add_diff) > tolerance_add * add_scale

  target_ratio <- ifelse(
    !is.na(y0_total) & y0_total > 0,
    y_final_total / y0_total,
    NA_real_
  )
  mult_prod <- purrr::reduce(
    seq_len(n_factors),
    \(acc, k) acc * mult_mat[, k],
    .init = rep(1, n_ap)
  )
  valid_mult <- !is.na(target_ratio) & !is.na(mult_prod) & mult_prod != 0
  mult_diff <- rep(NA_real_, n_ap)
  mult_diff[valid_mult] <- abs(
    target_ratio[valid_mult] / mult_prod[valid_mult] - 1
  )
  bad_mult <- valid_mult & mult_diff > tolerance_mult

  bad_rows <- which(bad_add | bad_mult)
  if (length(bad_rows) == 0L) {
    return(invisible(NULL))
  }

  period_id <- paste(
    periods$t0[ap_tbl$.pid[bad_rows]],
    periods$t_t[ap_tbl$.pid[bad_rows]],
    sep = "-"
  )
  aid_bad <- ap_tbl$.aid[bad_rows]
  ord <- order(aid_bad, period_id)
  bad_rows <- bad_rows[ord]
  period_id <- period_id[ord]
  aid_bad <- aid_bad[ord]

  purrr::walk(seq_along(bad_rows), function(i) {
    ap <- bad_rows[i]
    ctx_parts <- if (length(analysis_cols) > 0L) {
      c(
        period_id[i],
        vapply(
          analysis_cols,
          \(nm) as.character(prep$ag_tbl[[nm]][aid_bad[i]]),
          character(1)
        )
      )
    } else {
      period_id[i]
    }
    context <- paste(ctx_parts, collapse = ", ")
    if (bad_add[ap]) {
      cli::cli_warn(
        "[{context}] Additive contributions differ from target change by {round(add_diff[ap], 4)}"
      )
    }
    if (bad_mult[ap]) {
      cli::cli_warn(
        "[{context}] Multiplicative contributions differ from target ratio by {round(mult_diff[ap], 4)}"
      )
    }
  })
  invisible(NULL)
}

.lmdi_get_analysis_subset <- function(
  data,
  analysis_groups,
  idx,
  analysis_cols
) {
  if (length(analysis_cols) == 0) {
    return(list(data = data, values = NULL))
  }
  analysis_values <- as.list(analysis_groups[idx, , drop = FALSE])
  subset_data <- purrr::reduce(
    names(analysis_values),
    function(d, nm) d |> dplyr::filter(.data[[nm]] == analysis_values[[nm]]),
    .init = data
  )
  if (nrow(subset_data) == 0) {
    return(NULL)
  }
  list(data = subset_data, values = analysis_values)
}

.lmdi_format_output <- function(
  all_results,
  output_format,
  analysis_cols,
  verbose
) {
  out <- dplyr::bind_rows(all_results$results)

  if (output_format == "clean") {
    select_cols <- c(
      analysis_cols,
      "period",
      "period_years",
      "factor_label",
      "component_type",
      "identity",
      "identity_var",
      "additive",
      "multiplicative",
      "multiplicative_log",
      "method_zero_handling"
    )
    select_cols <- select_cols[select_cols %in% names(out)]
    out <- out |> dplyr::select(dplyr::all_of(select_cols))
  }

  if (verbose) {
    cli::cli_inform("LMDI calculation complete.")
  }

  out
}
