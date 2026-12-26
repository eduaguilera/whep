#' Decompose a weighted aggregate ratio.
#'
#' @description
#'   Separates a change in an aggregate numerator-to-denominator ratio into a
#'   between-group composition effect and a within-group ratio effect. The
#'   default symmetric Kitagawa allocation is equivalent to a two-factor
#'   Shapley value for the weight and within-group-ratio factor blocks.
#'
#' @details
#'   For group `g` and endpoint `t`, the aggregate ratio is
#'   `R_t = sum_g(w_gt * r_gt)`, where `w_gt` is the group's share of the total
#'   denominator and `r_gt` is its numerator-to-denominator ratio.
#'
#'   Write `dw_g = w_g1 - w_g0` and `dr_g = r_g1 - r_g0`. The symmetric
#'   Kitagawa contributions are
#'   \deqn{B_g = dw_g (r_g0 + r_g1) / 2,}
#'   \deqn{W_g = (w_g0 + w_g1) dr_g / 2.}
#'   The weights-first polar contributions are `B_g = dw_g r_g0` and
#'   `W_g = w_g1 dr_g`; the ratios-first polar contributions are
#'   `B_g = dw_g r_g1` and `W_g = w_g0 dr_g`. Kitagawa is their arithmetic
#'   mean. Its Shapley interpretation concerns the complete weight and ratio
#'   factor blocks; groups are not treated as Shapley players.
#'
#'   `"lmdi"` implements additive LMDI-I. With `y_gt = w_gt r_gt` and the
#'   logarithmic mean `L(a, b) = (a - b) / (log(a) - log(b))`, using
#'   `L(a, a) = a`, its contributions are
#'   \deqn{B_g = L(y_g1, y_g0) log(w_g1 / w_g0),}
#'   \deqn{W_g = L(y_g1, y_g0) log(r_g1 / r_g0).}
#'   Every method satisfies `B_g + W_g = y_g1 - y_g0` and therefore
#'   `sum_g(B_g + W_g) = R_1 - R_0`, up to floating-point error.
#'   `"all"` returns every method on their common strictly positive domain.
#'
#'   The function requires exactly two periods and identical, unique group
#'   support. Denominators must be positive. Numerators may be zero for the
#'   arithmetic methods but must be positive for LMDI. Groups are never
#'   silently dropped and zeros are never replaced by an epsilon.
#'
#'   Reversing endpoints negates Kitagawa and LMDI-I contributions. Reversing a
#'   polar path negates the opposite forward polar path. Percentage
#'   contributions are signed and are not clipped to zero or 100. They are
#'   missing when `abs(R_1 - R_0)` is no larger than
#'   `sqrt(.Machine$double.eps) * max(abs(R_0), abs(R_1))`. High
#'   `cancellation_index` values indicate cancellation between the aggregate
#'   between and within effects. It is defined as
#'   `1 - abs(total_change) / (abs(between) + abs(within))`, with zero used when
#'   every effect is zero. Results are descriptive accounting identities, not
#'   causal attribution, and depend on the chosen group resolution.
#'
#' @param data A tibble with exactly two periods and one row per group-period.
#' @param time An unquoted numeric, date-time, or ordered-factor column
#'   identifying the two ordered periods.
#' @param .by An unquoted column identifying persistent groups.
#' @param ratio An unquoted expression of the exact form
#'   `numerator / denominator`, using two bare numeric column names.
#' @param method Decomposition method. One of `"kitagawa"`, `"lmdi"`,
#'   `"weights_first"`, `"ratios_first"`, or `"all"`.
#'
#' @return
#'   A tibble with one `component_type = "group"` row per group and one
#'   `component_type = "summary"` row for each requested method. Group rows
#'   contain endpoint stocks, weights, ratios, signed contributions, and group
#'   closure. Summary rows contain aggregate endpoint ratios, signed effects,
#'   percentage contributions, closure diagnostics, and cancellation metrics.
#'   Additive signed contributions have the same units as `ratio`.
#'
#' @references
#' Kitagawa, E. M. (1955). Components of a Difference Between Two Rates.
#' *Journal of the American Statistical Association*, 50(272), 1168-1194.
#' \doi{10.1080/01621459.1955.10501299}.
#'
#' Ang, B. W. (2005). The LMDI approach to decomposition analysis: a practical
#' guide. *Energy Policy*, 33(7), 867-871.
#' \doi{10.1016/j.enpol.2003.10.010}.
#'
#' @export
#'
#' @examples
#' ratio_data <- tibble::tribble(
#'   ~year, ~group, ~numerator, ~denominator,
#'   2000, "a", 400, 40,
#'   2000, "b", 1200, 60,
#'   2020, "a", 600, 50,
#'   2020, "b", 900, 50
#' )
#'
#' decompose_weighted_ratio(
#'   ratio_data,
#'   year,
#'   group,
#'   numerator / denominator
#' )
decompose_weighted_ratio <- function(
  data,
  time,
  .by,
  ratio,
  method = c(
    "kitagawa",
    "lmdi",
    "weights_first",
    "ratios_first",
    "all"
  )
) {
  method <- rlang::arg_match(method)
  columns <- .ratio_decomp_columns(
    data,
    rlang::enquo(time),
    rlang::enquo(.by),
    rlang::enquo(ratio)
  )
  prepared <- .ratio_decomp_prepare(data, columns)
  aligned <- .validate_ratio_decomp(prepared, method)
  state <- .ratio_decomp_state(
    prepared,
    aligned,
    columns$ratio_expression,
    columns$group
  )
  .validate_ratio_state(state$values, method)

  methods <- .ratio_decomp_methods(method)
  results <- lapply(methods, .ratio_decomp_calc, state = state)
  out <- .ratio_assemble_output(results, state)
  whep_carry_access(out, data)
}

.ratio_decomp_columns <- function(data, time, .by, ratio) {
  if (!tibble::is_tibble(data)) {
    cli::cli_abort(
      "{.arg data} must be a tibble.",
      class = "whep_ratio_input"
    )
  }
  time_name <- .ratio_bare_column(time, "time")
  group_name <- .ratio_bare_column(.by, ".by")
  ratio_names <- .ratio_expression_columns(ratio)
  column_names <- c(time_name, group_name, ratio_names)
  missing_names <- column_names[
    !vapply(
      column_names,
      rlang::has_name,
      logical(1),
      x = data
    )
  ]

  if (length(missing_names) > 0L) {
    cli::cli_abort(
      "Missing required column{?s}: {.field {missing_names}}.",
      class = "whep_ratio_input"
    )
  }
  dup_cols <- column_names[vapply(
    column_names,
    function(nm) sum(names(data) == nm, na.rm = TRUE) > 1L,
    logical(1L)
  )]
  if (length(dup_cols) > 0L) {
    cli::cli_abort(
      "Duplicate column{?s} in {.arg data}: {.field {dup_cols}}.",
      class = "whep_ratio_input"
    )
  }
  dim_cols <- column_names[vapply(
    column_names,
    function(nm) !is.null(dim(data[[nm]])),
    logical(1L)
  )]
  if (length(dim_cols) > 0L) {
    cli::cli_abort(
      "Input column{?s} must be 1D vectors, not matrices or arrays: {.field {dim_cols}}.",
      class = "whep_ratio_input"
    )
  }
  if (anyDuplicated(column_names)) {
    cli::cli_abort(
      "Time, group, numerator, and denominator columns must be distinct.",
      class = "whep_ratio_input"
    )
  }
  if (group_name %in% .ratio_reserved_output_names()) {
    cli::cli_abort(
      "{.arg .by} cannot be named {.field {group_name}}, which collides with an output column.",
      class = "whep_ratio_input"
    )
  }

  list(
    time = time_name,
    group = group_name,
    numerator = ratio_names[[1]],
    denominator = ratio_names[[2]],
    ratio_expression = stringr::str_c(
      ratio_names[[1]],
      " / ",
      ratio_names[[2]]
    )
  )
}

.ratio_reserved_output_names <- function() {
  c(
    "method",
    "component_type",
    "period_start",
    "period_end",
    "ratio_expression",
    "numerator_start",
    "numerator_end",
    "denominator_start",
    "denominator_end",
    "weight_start",
    "weight_end",
    "within_ratio_start",
    "within_ratio_end",
    "ratio_contribution_start",
    "ratio_contribution_end",
    "group_change",
    "between_contribution",
    "within_contribution",
    "group_closure_residual",
    "global_ratio_start",
    "global_ratio_end",
    "total_change",
    "between_share_pct",
    "within_share_pct",
    "closure_residual",
    "closure_tolerance",
    "max_group_closure_residual",
    "gross_effect_contribution",
    "cancellation_index",
    "effect_opposition",
    "group_count",
    "net_change_near_zero",
    "support_policy",
    "zero_policy",
    "status"
  )
}

.ratio_bare_column <- function(column, argument) {
  if (rlang::quo_is_missing(column) || !rlang::quo_is_symbol(column)) {
    cli::cli_abort(
      "{.arg {argument}} must be one unquoted column name.",
      class = "whep_ratio_input"
    )
  }
  rlang::as_name(rlang::quo_get_expr(column))
}

.ratio_expression_columns <- function(ratio) {
  if (rlang::quo_is_missing(ratio)) {
    cli::cli_abort(
      "{.arg ratio} must have the form {.code numerator / denominator} using bare column names.",
      class = "whep_ratio_input"
    )
  }
  expression <- rlang::quo_get_expr(ratio)
  valid <- rlang::is_call(expression, "/", ns = "") &&
    length(expression) == 3L &&
    is.null(names(expression)) &&
    rlang::is_symbol(expression[[2]]) &&
    rlang::is_symbol(expression[[3]])

  if (!valid) {
    cli::cli_abort(
      "{.arg ratio} must have the form {.code numerator / denominator} using bare column names.",
      class = "whep_ratio_input"
    )
  }
  c(rlang::as_name(expression[[2]]), rlang::as_name(expression[[3]]))
}

.ratio_decomp_prepare <- function(data, columns) {
  list(
    period = data[[columns$time]],
    group = data[[columns$group]],
    numerator = data[[columns$numerator]],
    denominator = data[[columns$denominator]]
  )
}

.validate_ratio_decomp <- function(data, method) {
  periods <- .validate_ratio_keys(data)
  .validate_ratio_values(data)
  aligned <- .validate_ratio_support(data, periods)

  if (method %in% c("lmdi", "all") && any(data$numerator <= 0)) {
    cli::cli_abort(
      "LMDI requires strictly positive numerator values; {.arg method} = {.val {method}} uses the common positive-data domain.",
      class = "whep_ratio_zero"
    )
  }
  aligned
}

.has_missing_key <- function(x) {
  anyNA(x) || (is.factor(x) && anyNA(levels(x)[unclass(x)]))
}

.validate_ratio_keys <- function(data) {
  n <- length(data$period)
  if (
    n == 0L ||
      .has_missing_key(data$period) ||
      .has_missing_key(data$group)
  ) {
    cli::cli_abort(
      "Time and group values must be non-missing and data must not be empty.",
      class = "whep_ratio_input"
    )
  }
  periods <- unique(data$period)
  n_periods <- length(periods)
  if (n_periods != 2L) {
    cli::cli_abort(
      "{.arg time} must contain exactly two distinct periods, not {n_periods}.",
      class = "whep_ratio_periods"
    )
  }
  if (!is.atomic(data$group) || is.raw(data$group)) {
    cli::cli_abort(
      "{.arg .by} must identify groups with a non-raw atomic vector.",
      class = "whep_ratio_input"
    )
  }
  .validate_ratio_time(data$period)
  out_of_order <- if (is.ordered(periods)) {
    unclass(periods)[2L] < unclass(periods)[1L]
  } else {
    periods[2L] < periods[1L]
  }
  if (out_of_order) {
    periods <- periods[c(2L, 1L)]
  }
  periods
}

.validate_ratio_time <- function(period) {
  valid <- is.numeric(period) ||
    inherits(period, "Date") ||
    inherits(period, "POSIXt") ||
    is.ordered(period)
  if (!valid) {
    cli::cli_abort(
      "{.arg time} must be numeric, date-time, or an ordered factor.",
      class = "whep_ratio_periods"
    )
  }
  if (!is.ordered(period) && any(!is.finite(period))) {
    cli::cli_abort(
      "{.arg time} values must be finite.",
      class = "whep_ratio_periods"
    )
  }
}

.validate_ratio_values <- function(data) {
  if (!is.numeric(data$numerator) || !is.numeric(data$denominator)) {
    cli::cli_abort(
      "Numerator and denominator columns must be numeric.",
      class = "whep_ratio_input"
    )
  }
  if (
    any(!is.finite(data$numerator)) ||
      any(!is.finite(data$denominator))
  ) {
    cli::cli_abort(
      "Numerator and denominator values must be finite and non-missing.",
      class = "whep_ratio_input"
    )
  }
  if (any(data$numerator < 0) || any(data$denominator <= 0)) {
    cli::cli_abort(
      "Numerators must be non-negative and denominators must be positive.",
      class = "whep_ratio_domain"
    )
  }
}

.validate_ratio_support <- function(data, periods) {
  is_p1 <- if (is.factor(data$period)) {
    unclass(data$period) == unclass(periods)[1L]
  } else {
    data$period == periods[1L]
  }
  idx1 <- which(is_p1)
  idx2 <- which(!is_p1)
  g1 <- data$group[idx1]
  g2 <- data$group[idx2]

  if (anyDuplicated(g1) > 0L || anyDuplicated(g2) > 0L) {
    cli::cli_abort(
      "Every group-period key must occur exactly once.",
      class = "whep_ratio_keys"
    )
  }
  m <- if (is.character(g1)) {
    data.table::chmatch(g1, g2)
  } else if (
    is.factor(g1) ||
      inherits(g1, "Date") ||
      inherits(g1, "POSIXct")
  ) {
    match(unclass(g1), unclass(g2))
  } else {
    match(g1, g2)
  }
  if (length(g1) != length(g2) || anyNA(m) || anyDuplicated(m) > 0L) {
    cli::cli_abort(
      "The two periods must have identical group support.",
      class = "whep_ratio_support"
    )
  }
  list(periods = periods, idx1 = idx1, idx2 = idx2, g1 = g1, match_2 = m)
}

.ratio_decomp_state <- function(data, aligned, ratio_expression, group_name) {
  ord <- vctrs::vec_order(aligned$g1)
  i1 <- aligned$idx1[ord]
  i2 <- aligned$idx2[aligned$match_2[ord]]

  num_s <- as.double(data$numerator[i1])
  den_s <- as.double(data$denominator[i1])
  num_e <- as.double(data$numerator[i2])
  den_e <- as.double(data$denominator[i2])

  w_s <- den_s / sum(den_s)
  w_e <- den_e / sum(den_e)
  r_s <- num_s / den_s
  r_e <- num_e / den_e
  y_s <- w_s * r_s
  y_e <- w_e * r_e

  values <- list(
    group = aligned$g1[ord],
    numerator_start = num_s,
    numerator_end = num_e,
    denominator_start = den_s,
    denominator_end = den_e,
    weight_start = w_s,
    weight_end = w_e,
    within_ratio_start = r_s,
    within_ratio_end = r_e,
    ratio_contribution_start = y_s,
    ratio_contribution_end = y_e,
    group_change = y_e - y_s
  )
  .validate_ratio_weights(values)

  list(
    values = values,
    periods = aligned$periods,
    ratio_expression = ratio_expression,
    group_name = group_name
  )
}

.validate_ratio_weights <- function(data) {
  tolerance <- sqrt(.Machine$double.eps)
  if (any(!is.finite(data$weight_start)) || any(!is.finite(data$weight_end))) {
    cli::cli_abort(
      "Derived denominator weights must be finite.",
      class = "whep_ratio_weights"
    )
  }
  if (
    abs(sum(data$weight_start) - 1) > tolerance ||
      abs(sum(data$weight_end) - 1) > tolerance
  ) {
    cli::cli_abort(
      "Derived denominator weights do not sum to one.",
      class = "whep_ratio_weights"
    )
  }
  invisible(data)
}

.validate_ratio_state <- function(data, method) {
  non_fin <- any(!is.finite(data$weight_start)) ||
    any(!is.finite(data$weight_end)) ||
    any(!is.finite(data$within_ratio_start)) ||
    any(!is.finite(data$within_ratio_end)) ||
    any(!is.finite(data$ratio_contribution_start)) ||
    any(!is.finite(data$ratio_contribution_end))
  if (non_fin) {
    cli::cli_abort(
      "Derived weights and ratios must be finite.",
      class = "whep_ratio_domain"
    )
  }
  if (
    method %in%
      c("lmdi", "all") &&
      any(
        data$ratio_contribution_start <= 0 |
          data$ratio_contribution_end <= 0
      )
  ) {
    cli::cli_abort(
      "LMDI requires positive representable ratio contributions.",
      class = "whep_ratio_zero"
    )
  }
  invisible(data)
}

.ratio_decomp_methods <- function(method) {
  if (identical(method, "all")) {
    c("kitagawa", "lmdi", "weights_first", "ratios_first")
  } else {
    method
  }
}

.ratio_decomp_calc <- function(method, state) {
  v <- state$values
  contrib <- .ratio_method_contributions(v, method)
  between_g <- contrib$between
  within_g <- contrib$within
  g_change <- v$group_change
  g_resid <- between_g + within_g - g_change

  summary <- .ratio_decomp_summary(
    v$ratio_contribution_start,
    v$ratio_contribution_end,
    between_g,
    within_g,
    g_resid,
    method
  )
  .validate_ratio_closure(v, between_g, within_g, g_resid, summary)

  list(
    method = method,
    between_g = between_g,
    within_g = within_g,
    g_resid = g_resid,
    summary = summary
  )
}

.ratio_method_contributions <- function(v, method) {
  switch(
    method,
    kitagawa = list(
      between = (v$weight_end - v$weight_start) *
        (v$within_ratio_start / 2 + v$within_ratio_end / 2),
      within = (v$within_ratio_end - v$within_ratio_start) *
        (v$weight_start / 2 + v$weight_end / 2)
    ),
    lmdi = {
      lm_val <- .ratio_log_mean(
        v$ratio_contribution_end,
        v$ratio_contribution_start
      )
      list(
        between = lm_val * (log(v$weight_end) - log(v$weight_start)),
        within = lm_val *
          (log(v$within_ratio_end) - log(v$within_ratio_start))
      )
    },
    weights_first = list(
      between = (v$weight_end - v$weight_start) * v$within_ratio_start,
      within = v$weight_end * (v$within_ratio_end - v$within_ratio_start)
    ),
    ratios_first = list(
      between = (v$weight_end - v$weight_start) * v$within_ratio_end,
      within = v$weight_start * (v$within_ratio_end - v$within_ratio_start)
    )
  )
}

.ratio_log_mean <- function(value_end, value_start) {
  # Inputs are strictly positive (`.validate_ratio_*()`); the log1p() form
  # and its accuracy argument live in `.log_mean_positive()` (#1089).
  changed <- value_end != value_start
  result <- value_start
  result[changed] <- .log_mean_positive(
    value_end[changed],
    value_start[changed]
  )
  result
}

.ratio_decomp_summary <- function(
  y_start,
  y_end,
  between_g,
  within_g,
  g_resid,
  method
) {
  ratio_start <- sum(y_start)
  ratio_end <- sum(y_end)
  between <- sum(between_g)
  within <- sum(within_g)
  total_change <- ratio_end - ratio_start
  gross_group <- sum(abs(between_g)) + sum(abs(within_g))
  gross_effect <- abs(between) + abs(within)
  tolerance <- .ratio_scaled_tolerance(
    ratio_start,
    ratio_end,
    gross_group
  )
  near_zero <- abs(total_change) <=
    .ratio_scaled_tolerance(
      ratio_start,
      ratio_end
    )

  list(
    method = method,
    global_ratio_start = ratio_start,
    global_ratio_end = ratio_end,
    total_change = total_change,
    between_contribution = between,
    within_contribution = within,
    between_share_pct = .ratio_share(between, total_change, near_zero),
    within_share_pct = .ratio_share(within, total_change, near_zero),
    closure_residual = between + within - total_change,
    closure_tolerance = tolerance,
    max_group_closure_residual = max(abs(g_resid)),
    gross_effect_contribution = gross_effect,
    cancellation_index = .ratio_cancellation(gross_effect, total_change),
    effect_opposition = .ratio_effect_opposition(
      between,
      within,
      .ratio_scaled_tolerance(between, within)
    ),
    group_count = length(y_start),
    net_change_near_zero = near_zero
  )
}

.ratio_share <- function(contribution, total_change, near_zero) {
  if (is.na(near_zero) || near_zero) {
    NA_real_
  } else {
    contribution / total_change * 100
  }
}

.ratio_cancellation <- function(gross, total_change) {
  if (!is.finite(gross) || !is.finite(total_change)) {
    NA_real_
  } else if (gross == 0) {
    0
  } else {
    max(0, 1 - abs(total_change) / gross)
  }
}

.ratio_effect_opposition <- function(between, within, tolerance) {
  if (!is.finite(between) || !is.finite(within) || !is.finite(tolerance)) {
    NA
  } else if (abs(between) <= tolerance || abs(within) <= tolerance) {
    FALSE
  } else {
    sign(between) != sign(within)
  }
}

.ratio_scaled_tolerance <- function(...) {
  sqrt(.Machine$double.eps) * max(abs(c(...)))
}

.validate_ratio_closure <- function(
  v,
  between_g,
  within_g,
  g_resid,
  summary
) {
  g_change <- v$group_change
  sum_vals <- c(
    summary$global_ratio_start,
    summary$global_ratio_end,
    summary$total_change,
    summary$between_contribution,
    summary$within_contribution,
    summary$closure_residual,
    summary$closure_tolerance,
    summary$max_group_closure_residual,
    summary$gross_effect_contribution,
    summary$cancellation_index
  )
  shares <- c(summary$between_share_pct, summary$within_share_pct)
  shares <- shares[!is.na(shares)]
  if (
    any(!is.finite(between_g)) ||
      any(!is.finite(within_g)) ||
      any(!is.finite(g_change)) ||
      any(!is.finite(g_resid)) ||
      any(!is.finite(sum_vals)) ||
      any(!is.finite(shares))
  ) {
    cli::cli_abort(
      "Weighted-ratio decomposition produced non-finite results.",
      class = "whep_ratio_numerical"
    )
  }
  global_failed <- abs(summary$closure_residual) > summary$closure_tolerance
  group_tolerance <- sqrt(.Machine$double.eps) *
    pmax(
      abs(v$ratio_contribution_start),
      abs(v$ratio_contribution_end),
      abs(g_change),
      abs(between_g),
      abs(within_g)
    )
  group_failed <- any(abs(g_resid) > group_tolerance)
  if (global_failed || group_failed) {
    cli::cli_abort(
      "Weighted-ratio decomposition did not close within numerical tolerance.",
      class = "whep_ratio_closure"
    )
  }
  invisible(summary)
}

.ratio_assemble_output <- function(results, state) {
  v <- state$values
  n_grp <- length(v$group)
  n_block <- n_grp + 1L
  n_m <- length(results)
  n_tot <- n_block * n_m
  sum_pos <- seq_len(n_m) * n_block

  m_names <- vapply(results, `[[`, character(1L), "method")
  z_pols <- vapply(
    m_names,
    .ratio_zero_policy,
    character(1L),
    USE.NAMES = FALSE
  )

  grp_col <- vctrs::vec_rep(v$group[c(seq_len(n_grp), NA_integer_)], n_m)
  grp_cnt <- rep.int(NA_integer_, n_tot)
  grp_cnt[sum_pos] <- rep.int(as.integer(n_grp), n_m)

  between_col <- unlist(
    lapply(results, function(r) c(r$between_g, r$summary$between_contribution)),
    use.names = FALSE
  )
  within_col <- unlist(
    lapply(results, function(r) c(r$within_g, r$summary$within_contribution)),
    use.names = FALSE
  )
  resid_col <- unlist(
    lapply(results, function(r) c(r$g_resid, NA_real_)),
    use.names = FALSE
  )

  cols <- list(
    method = rep(m_names, each = n_block),
    component_type = rep.int(c(rep.int("group", n_grp), "summary"), n_m),
    group = grp_col,
    period_start = vctrs::vec_rep(state$periods[1L], n_tot),
    period_end = vctrs::vec_rep(state$periods[2L], n_tot),
    ratio_expression = rep.int(state$ratio_expression, n_tot),
    numerator_start = rep.int(c(v$numerator_start, NA_real_), n_m),
    numerator_end = rep.int(c(v$numerator_end, NA_real_), n_m),
    denominator_start = rep.int(c(v$denominator_start, NA_real_), n_m),
    denominator_end = rep.int(c(v$denominator_end, NA_real_), n_m),
    weight_start = rep.int(c(v$weight_start, NA_real_), n_m),
    weight_end = rep.int(c(v$weight_end, NA_real_), n_m),
    within_ratio_start = rep.int(c(v$within_ratio_start, NA_real_), n_m),
    within_ratio_end = rep.int(c(v$within_ratio_end, NA_real_), n_m),
    ratio_contribution_start = rep.int(
      c(v$ratio_contribution_start, NA_real_),
      n_m
    ),
    ratio_contribution_end = rep.int(
      c(v$ratio_contribution_end, NA_real_),
      n_m
    ),
    group_change = rep.int(c(v$group_change, NA_real_), n_m),
    between_contribution = between_col,
    within_contribution = within_col,
    group_closure_residual = resid_col,
    global_ratio_start = .ratio_sum_num(
      results,
      "global_ratio_start",
      n_tot,
      sum_pos
    ),
    global_ratio_end = .ratio_sum_num(
      results,
      "global_ratio_end",
      n_tot,
      sum_pos
    ),
    total_change = .ratio_sum_num(results, "total_change", n_tot, sum_pos),
    between_share_pct = .ratio_sum_num(
      results,
      "between_share_pct",
      n_tot,
      sum_pos
    ),
    within_share_pct = .ratio_sum_num(
      results,
      "within_share_pct",
      n_tot,
      sum_pos
    ),
    closure_residual = .ratio_sum_num(
      results,
      "closure_residual",
      n_tot,
      sum_pos
    ),
    closure_tolerance = .ratio_sum_num(
      results,
      "closure_tolerance",
      n_tot,
      sum_pos
    ),
    max_group_closure_residual = .ratio_sum_num(
      results,
      "max_group_closure_residual",
      n_tot,
      sum_pos
    ),
    gross_effect_contribution = .ratio_sum_num(
      results,
      "gross_effect_contribution",
      n_tot,
      sum_pos
    ),
    cancellation_index = .ratio_sum_num(
      results,
      "cancellation_index",
      n_tot,
      sum_pos
    ),
    effect_opposition = .ratio_sum_lgl(
      results,
      "effect_opposition",
      n_tot,
      sum_pos
    ),
    group_count = grp_cnt,
    net_change_near_zero = .ratio_sum_lgl(
      results,
      "net_change_near_zero",
      n_tot,
      sum_pos
    ),
    support_policy = rep.int("identical_positive_denominator", n_tot),
    zero_policy = rep(z_pols, each = n_block),
    status = rep.int("ok", n_tot)
  )
  names(cols)[[3L]] <- state$group_name
  tibble::new_tibble(cols, nrow = n_tot)
}

.ratio_sum_num <- function(results, field, n_tot, sum_pos) {
  x <- rep.int(NA_real_, n_tot)
  x[sum_pos] <- vapply(
    results,
    function(r) r$summary[[field]],
    numeric(1L)
  )
  x
}

.ratio_sum_lgl <- function(results, field, n_tot, sum_pos) {
  x <- rep.int(NA, n_tot)
  x[sum_pos] <- vapply(
    results,
    function(r) r$summary[[field]],
    logical(1L)
  )
  x
}

.ratio_zero_policy <- function(method) {
  if (identical(method, "lmdi")) {
    "strictly_positive"
  } else {
    "zero_numerator_allowed"
  }
}
