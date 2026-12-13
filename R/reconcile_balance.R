#' Reconcile a single linear accounting balance with box bounds.
#'
#' @description
#' Solves the reliability-weighted Stone-Byron generalized least-squares
#' balance problem for a single linear accounting identity
#' `sum(g * x) = rhs` subject to box bounds `lower <= x <= upper`,
#' minimizing `0.5 * sum((x - x0)^2 / sd^2)`. When `options$discrepancy_sd`
#' is supplied, the identity is augmented with an unbounded signed
#' statistical discrepancy term `d` (`sum(g * x) - d = rhs`) with prior
#' mean zero and standard deviation `discrepancy_sd`, sharing the imbalance
#' proportionally by variance. Uses an exact piecewise-linear dual root
#' algorithm with zero external solver dependencies.
#'
#' @param x0 Numeric vector of initial (prior) element values.
#' @param sd Numeric vector of prior standard deviations matching `x0`
#'   (non-negative; `0` fixes an element at `x0`).
#' @param g Numeric vector of constraint coefficients matching `x0`
#'   (for example `+1` for supply elements and `-1` for use elements).
#' @param rhs Finite numeric scalar right-hand side of the identity
#'   `sum(g * x) = rhs`. Defaults to `0`.
#' @param options Named list of solver options:
#'   - `lower`: Numeric lower bound, scalar or length `length(x0)`
#'     (default `0`).
#'   - `upper`: Numeric upper bound, scalar or length `length(x0)`
#'     (default `Inf`).
#'   - `discrepancy_sd`: Optional positive finite scalar standard deviation
#'     for an explicit signed statistical discrepancy term (default `NULL`
#'     for exact closure).
#'   - `mc_draws`: Non-negative integer number of Monte Carlo prior draws
#'     propagated through the exact bounded solver to compute empirical
#'     `sd_mc`, `q05`, and `q95` (default `0L`).
#'   - `seed`: Optional scalar RNG seed for reproducible Monte Carlo draws,
#'     scoped with [withr::with_preserve_seed()] (default `NULL`).
#'
#' @return A list of class `"whep_balance_fit"` with components:
#'   - `elements`: A tibble with columns `index`, `x0`, `value`,
#'     `adjustment`, `sd_prior`, `sd_post`, and `bound_active`, plus
#'     `sd_mc`, `q05`, and `q95` when `options$mc_draws > 0L`.
#'   - `discrepancy`: Numeric scalar statistical discrepancy (`0` when
#'     `discrepancy_sd` is `NULL`).
#'   - `feasible`: Logical scalar indicating whether the bounded problem
#'     is feasible.
#'   - `residual`: Numeric scalar constraint residual
#'     `sum(g * value) - discrepancy - rhs`.
#'   - `lambda`: Numeric scalar dual multiplier (`NA_real_` if infeasible).
#'
#' @export
#'
#' @examples
#' fit <- reconcile_balance_block(
#'   x0 = c(100, 10, 100),
#'   sd = c(2, 6, 3),
#'   g = c(1, -1, -1)
#' )
#' fit$elements
#' fit$residual
reconcile_balance_block <- function(
  x0,
  sd,
  g,
  rhs = 0,
  options = list()
) {
  .rb_validate_block_args(x0, sd, g, rhs)
  p <- length(x0)
  opt <- .rb_block_options(options, p)
  x0_num <- unname(as.numeric(x0))
  sd_num <- unname(as.numeric(sd))
  g_num <- unname(as.numeric(g))
  rhs_num <- as.numeric(rhs)

  core <- .rb_solve_block_aug(x0_num, sd_num, g_num, rhs_num, opt)

  elements <- tibble::tibble(
    index = seq_len(p),
    x0 = x0_num,
    value = core$value,
    adjustment = core$value - x0_num,
    sd_prior = sd_num,
    sd_post = core$sd_post,
    bound_active = core$bound_active
  )

  if (opt$mc_draws > 0L) {
    mc <- .rb_block_mc_dispatch(
      x0_num,
      sd_num,
      g_num,
      rhs_num,
      opt,
      core$feasible
    )
    elements$sd_mc <- mc$sd_mc
    elements$q05 <- mc$q05
    elements$q95 <- mc$q95
  }

  structure(
    list(
      elements = elements,
      discrepancy = core$discrepancy,
      feasible = core$feasible,
      residual = core$residual,
      lambda = core$lambda
    ),
    class = "whep_balance_fit"
  )
}

#' Reconcile multiple coupled linear balances with box bounds.
#'
#' @description
#' Solves the reliability-weighted Stone-Byron generalized least-squares
#' balance problem for a system of linear accounting constraints
#' `g_mat %*% x = rhs` subject to box bounds `lower <= x <= upper`,
#' minimizing `0.5 * sum((x - x0)^2 / sd^2)`. Accepts dense matrices or
#' sparse [Matrix::Matrix] constraints and uses damped semismooth Newton
#' on the dual objective initialized at the unconstrained Stone-Byron
#' solution.
#'
#' @param x0 Numeric vector of initial (prior) element values.
#' @param sd Numeric vector of prior standard deviations matching `x0`
#'   (non-negative; `0` fixes an element at `x0`).
#' @param g_mat Numeric matrix or [Matrix::Matrix] of constraint coefficients
#'   with `ncol(g_mat) == length(x0)`.
#' @param rhs Numeric vector of right-hand sides of length `nrow(g_mat)`.
#'   Defaults to `NULL`, which sets `rhs` to all zeros.
#' @param options Named list of solver options:
#'   - `lower`: Numeric lower bound, scalar or length `length(x0)`
#'     (default `0`).
#'   - `upper`: Numeric upper bound, scalar or length `length(x0)`
#'     (default `Inf`).
#'   - `max_iter`: Positive integer maximum number of semismooth Newton
#'     iterations (default `50L`).
#'   - `tol`: Positive numeric primal residual tolerance (default `1e-9`).
#'
#' @return A list with components:
#'   - `value`: Numeric vector of reconciled element values.
#'   - `adjustment`: Numeric vector `value - x0`.
#'   - `sd_post`: Numeric vector of active-set posterior standard
#'     deviations.
#'   - `bound_active`: Logical vector marking elements clamped at a bound.
#'   - `converged`: Logical scalar indicating whether
#'     `max_residual <= tol`.
#'   - `iterations`: Integer count of solver iterations taken.
#'   - `max_residual`: Numeric scalar `max(abs(g_mat %*% value - rhs))`.
#'
#' @export
#'
#' @examples
#' g_mat <- matrix(
#'   c(1, -1, 0, 0,
#'     -1, 0, 1, 1),
#'   nrow = 2,
#'   byrow = TRUE
#' )
#' fit <- reconcile_balance_multi(
#'   x0 = c(100, 92, 60, 45),
#'   sd = c(5, 8, 6, 6),
#'   g_mat = g_mat
#' )
#' fit$converged
#' fit$max_residual
reconcile_balance_multi <- function(
  x0,
  sd,
  g_mat,
  rhs = NULL,
  options = list()
) {
  .rb_validate_multi_args(x0, sd, g_mat, rhs)
  p <- length(x0)
  m <- nrow(g_mat)
  x0_num <- unname(as.numeric(x0))
  sd_num <- unname(as.numeric(sd))
  rhs_num <- if (is.null(rhs)) rep(0, m) else unname(as.numeric(rhs))
  opt <- .rb_multi_options(options, p)

  if (any(opt$lower > opt$upper)) {
    cli::cli_abort("{.arg options$lower} must not exceed {.arg options$upper}.")
  }

  v <- sd_num^2
  fixed <- (sd_num == 0) | (opt$lower == opt$upper)
  x_fix <- ifelse(sd_num == 0, x0_num, opt$lower)
  x_init <- ifelse(fixed, x_fix, x0_num)
  v_free <- ifelse(fixed, 0, v)

  r_init <- as.numeric(g_mat %*% x_init) - rhs_num
  h_init <- .rb_gram_matrix(g_mat, v_free)
  lambda <- .rb_solve_linear_step(h_init, -r_init)

  proj <- .rb_multi_project(
    x0_num,
    v,
    g_mat,
    lambda,
    opt$lower,
    opt$upper,
    fixed,
    x_fix
  )
  r <- as.numeric(g_mat %*% proj$x) - rhs_num
  max_res <- max(abs(r))
  iter <- 0L

  while (max_res > opt$tol && iter < opt$max_iter) {
    iter <- iter + 1L
    free_idx <- which(!fixed & !proj$bound_active)
    h_mat <- .rb_gram_matrix(g_mat, ifelse(seq_len(p) %in% free_idx, v, 0))
    step <- .rb_multi_direction(h_mat, r)
    ls <- .rb_multi_linesearch(
      lambda = lambda,
      step = step,
      r = r,
      x0 = x0_num,
      v = v,
      g_mat = g_mat,
      rhs = rhs_num,
      lower = opt$lower,
      upper = opt$upper,
      fixed = fixed,
      x_fix = x_fix
    )
    lambda <- ls$lambda
    proj <- ls$proj
    r <- ls$r
    max_res <- max(abs(r))
    if (!ls$moved) {
      break
    }
  }

  free_final <- which(!fixed & !proj$bound_active)
  sd_post <- .rb_multi_sd_post(g_mat, v, free_final, p)

  list(
    value = proj$x,
    adjustment = proj$x - x0_num,
    sd_post = sd_post,
    bound_active = proj$bound_active,
    converged = is.finite(max_res) && max_res <= opt$tol,
    iterations = iter,
    max_residual = max_res
  )
}

#' Reconcile commodity balance sheet rows with Stone-Byron GLS.
#'
#' @description
#' Reconciles supply-use identities row by row on a wide WHEP commodity
#' balance sheet tibble using [reconcile_balance_block()]. Recognizes the
#' standard supply columns (`production`, `import`, `stock_withdrawal`),
#' use columns (`export`, `food`, `feed`, `seed`, `processing`,
#' `processing_primary`, `other_uses`, `losses`, `tourist_consumption`,
#' `stock_addition`), and signed `stock_variation` (when neither
#' `stock_withdrawal` nor `stock_addition` is present). Element standard
#' deviations are taken from explicit `<element>_sd` columns when present
#' and non-missing, or derived from `sd_rel` with a lower floor
#' `options$sd_floor`.
#'
#' @param cbs Wide commodity balance sheet tibble containing at least one
#'   recognized supply column and one recognized use or signed stock column.
#' @param closure Reconciliation closure policy: `"exact"` enforces zero
#'   statistical discrepancy (`supply == use`); `"discrepancy"` introduces
#'   an explicit signed `balance_discrepancy` term scaled by
#'   `options$discrepancy_rel_sd * supply_scale`.
#' @param sd_rel Optional named numeric vector of relative prior standard
#'   deviations overriding the empirical defaults per CBS element.
#' @param options Named list of reconciliation options:
#'   - `discrepancy_rel_sd`: Positive numeric relative standard deviation
#'     for the statistical discrepancy under `closure = "discrepancy"`
#'     (default `0.05`).
#'   - `sd_floor`: Non-negative numeric minimum prior standard deviation
#'     for elements without an explicit `<element>_sd` column
#'     (default `1e-3`).
#'   - `mc_draws`: Non-negative integer Monte Carlo draws per row
#'     (default `0L`). When positive, appends `<element>_sd_mc` columns.
#'   - `seed`: Optional scalar RNG seed scoped across the call with
#'     [withr::with_preserve_seed()] (default `NULL`).
#'
#' @return A tibble matching `cbs` with reconciled element columns plus
#'   `balance_discrepancy`, `balance_residual`, `balance_bound_active`,
#'   `balance_feasible`, and `method_balance` (and `<element>_sd_mc`
#'   columns when `options$mc_draws > 0L`).
#'
#' @export
#'
#' @examples
#' cbs <- tibble::tribble(
#'   ~year, ~area_code, ~item_cbs_code,
#'   ~production, ~import, ~stock_withdrawal,
#'   ~export, ~food, ~feed, ~seed, ~processing, ~other_uses,
#'   ~stock_addition,
#'   2000L, 68L, 2514L, 3000, 500, 0, 200, 2000, 800, 100, 200, 100, 0
#' )
#' reconciled <- reconcile_cbs_balances(cbs, closure = "exact")
#' check_supply_use_balance(reconciled)
reconcile_cbs_balances <- function(
  cbs,
  closure = c("exact", "discrepancy"),
  sd_rel = NULL,
  options = list()
) {
  if (!is.data.frame(cbs)) {
    cli::cli_abort("{.arg cbs} must be a data frame or tibble.")
  }
  closure <- rlang::arg_match(closure)
  opt <- .rb_cbs_options(options)
  sd_rel_vec <- .rb_resolve_cbs_sd_rel(sd_rel)
  tbl <- tibble::as_tibble(cbs)
  schema <- .rb_cbs_schema(names(tbl))

  if (nrow(tbl) == 0L) {
    return(.rb_empty_cbs_output(tbl, schema$cols, closure, opt$mc_draws))
  }

  .rb_validate_cbs_cols(tbl, schema$cols)

  if (opt$mc_draws > 0L && !is.null(opt$seed)) {
    out <- withr::with_preserve_seed({
      set.seed(opt$seed)
      .rb_reconcile_cbs_table(tbl, schema, closure, sd_rel_vec, opt)
    })
    return(out)
  }

  .rb_reconcile_cbs_table(tbl, schema, closure, sd_rel_vec, opt)
}

.rb_return_null <- function(e) {
  NULL
}

.rb_check_option_names <- function(options, allowed, arg_name = "options") {
  if (!is.list(options)) {
    cli::cli_abort("{.arg {arg_name}} must be a named list.")
  }
  if (length(options) == 0L) {
    return(invisible(NULL))
  }
  nms <- names(options)
  if (is.null(nms) || any(!nzchar(nms))) {
    cli::cli_abort("All entries in {.arg {arg_name}} must be named.")
  }
  unknown <- setdiff(nms, allowed)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "{cli::qty(unknown)}Unknown option{?s} in {.arg {arg_name}}: {.val {unknown}}."
    )
  }
  invisible(NULL)
}

.rb_expand_bound <- function(val, p, name) {
  if (!is.numeric(val) || any(is.na(val))) {
    cli::cli_abort("{.arg {name}} must be numeric without missing values.")
  }
  if (length(val) == 1L) {
    return(rep(as.numeric(val), p))
  }
  if (length(val) != p) {
    cli::cli_abort(
      "{.arg {name}} must have length 1 or {p}, not {length(val)}."
    )
  }
  unname(as.numeric(val))
}

.rb_validate_block_args <- function(x0, sd, g, rhs) {
  if (!is.numeric(x0) || length(x0) == 0L || any(!is.finite(x0))) {
    cli::cli_abort("{.arg x0} must be a non-empty finite numeric vector.")
  }
  p <- length(x0)
  if (
    !is.numeric(sd) || length(sd) != p || any(!is.finite(sd)) || any(sd < 0)
  ) {
    cli::cli_abort(
      "{.arg sd} must be a finite non-negative numeric vector of length {p}."
    )
  }
  if (!is.numeric(g) || length(g) != p || any(!is.finite(g))) {
    cli::cli_abort(
      "{.arg g} must be a finite numeric vector of length {p}."
    )
  }
  if (!is.numeric(rhs) || length(rhs) != 1L || !is.finite(rhs)) {
    cli::cli_abort("{.arg rhs} must be a single finite numeric value.")
  }
  invisible(NULL)
}

.rb_block_options <- function(options, p) {
  defaults <- list(
    lower = 0,
    upper = Inf,
    discrepancy_sd = NULL,
    mc_draws = 0L,
    seed = NULL
  )
  .rb_check_option_names(options, names(defaults))
  opt <- utils::modifyList(defaults, options, keep.null = TRUE)

  opt$lower <- .rb_expand_bound(opt$lower, p, "options$lower")
  opt$upper <- .rb_expand_bound(opt$upper, p, "options$upper")

  if (!is.null(opt$discrepancy_sd)) {
    dsd <- opt$discrepancy_sd
    if (!is.numeric(dsd) || length(dsd) != 1L || !is.finite(dsd) || dsd <= 0) {
      cli::cli_abort(
        "{.arg options$discrepancy_sd} must be a single positive finite number."
      )
    }
    opt$discrepancy_sd <- as.numeric(dsd)
  }

  mc <- opt$mc_draws
  if (
    !is.numeric(mc) ||
      length(mc) != 1L ||
      !is.finite(mc) ||
      mc < 0 ||
      mc != floor(mc)
  ) {
    cli::cli_abort(
      "{.arg options$mc_draws} must be a single non-negative integer."
    )
  }
  opt$mc_draws <- as.integer(mc)

  if (!is.null(opt$seed)) {
    if (
      !is.numeric(opt$seed) || length(opt$seed) != 1L || !is.finite(opt$seed)
    ) {
      cli::cli_abort("{.arg options$seed} must be a single finite number.")
    }
  }
  opt
}

.rb_validate_multi_args <- function(x0, sd, g_mat, rhs) {
  if (!is.numeric(x0) || length(x0) == 0L || any(!is.finite(x0))) {
    cli::cli_abort("{.arg x0} must be a non-empty finite numeric vector.")
  }
  p <- length(x0)
  if (
    !is.numeric(sd) || length(sd) != p || any(!is.finite(sd)) || any(sd < 0)
  ) {
    cli::cli_abort(
      "{.arg sd} must be a finite non-negative numeric vector of length {p}."
    )
  }
  is_mat <- is.matrix(g_mat) || inherits(g_mat, "Matrix")
  if (!is_mat || nrow(g_mat) < 1L || ncol(g_mat) != p) {
    cli::cli_abort(
      "{.arg g_mat} must be a matrix or Matrix with {p} column{?s} and >= 1 row."
    )
  }
  if (!is.null(rhs)) {
    if (
      !is.numeric(rhs) || length(rhs) != nrow(g_mat) || any(!is.finite(rhs))
    ) {
      cli::cli_abort(
        "{.arg rhs} must be a finite numeric vector of length {nrow(g_mat)}."
      )
    }
  }
  invisible(NULL)
}

.rb_multi_options <- function(options, p) {
  defaults <- list(
    lower = 0,
    upper = Inf,
    max_iter = 50L,
    tol = 1e-9
  )
  .rb_check_option_names(options, names(defaults))
  opt <- utils::modifyList(defaults, options, keep.null = TRUE)

  opt$lower <- .rb_expand_bound(opt$lower, p, "options$lower")
  opt$upper <- .rb_expand_bound(opt$upper, p, "options$upper")

  mi <- opt$max_iter
  if (
    !is.numeric(mi) ||
      length(mi) != 1L ||
      !is.finite(mi) ||
      mi < 1 ||
      mi != floor(mi)
  ) {
    cli::cli_abort("{.arg options$max_iter} must be a positive integer.")
  }
  opt$max_iter <- as.integer(mi)

  if (
    !is.numeric(opt$tol) ||
      length(opt$tol) != 1L ||
      !is.finite(opt$tol) ||
      opt$tol <= 0
  ) {
    cli::cli_abort(
      "{.arg options$tol} must be a single positive finite number."
    )
  }
  opt$tol <- as.numeric(opt$tol)
  opt
}

.rb_cbs_options <- function(options) {
  defaults <- list(
    discrepancy_rel_sd = 0.05,
    sd_floor = 1e-3,
    mc_draws = 0L,
    seed = NULL
  )
  .rb_check_option_names(options, names(defaults))
  opt <- utils::modifyList(defaults, options, keep.null = TRUE)

  dr <- opt$discrepancy_rel_sd
  if (!is.numeric(dr) || length(dr) != 1L || !is.finite(dr) || dr <= 0) {
    cli::cli_abort(
      "{.arg options$discrepancy_rel_sd} must be a positive finite number."
    )
  }
  sf <- opt$sd_floor
  if (!is.numeric(sf) || length(sf) != 1L || !is.finite(sf) || sf < 0) {
    cli::cli_abort(
      "{.arg options$sd_floor} must be a non-negative finite number."
    )
  }
  mc <- opt$mc_draws
  if (
    !is.numeric(mc) ||
      length(mc) != 1L ||
      !is.finite(mc) ||
      mc < 0 ||
      mc != floor(mc)
  ) {
    cli::cli_abort(
      "{.arg options$mc_draws} must be a single non-negative integer."
    )
  }
  if (!is.null(opt$seed)) {
    if (
      !is.numeric(opt$seed) || length(opt$seed) != 1L || !is.finite(opt$seed)
    ) {
      cli::cli_abort("{.arg options$seed} must be a single finite number.")
    }
  }
  opt$discrepancy_rel_sd <- as.numeric(dr)
  opt$sd_floor <- as.numeric(sf)
  opt$mc_draws <- as.integer(mc)
  opt
}

.rb_solve_block_aug <- function(x0, sd, g, rhs, opt) {
  p <- length(x0)
  has_disc <- !is.null(opt$discrepancy_sd)
  if (has_disc) {
    x0_aug <- c(x0, 0)
    sd_aug <- c(sd, opt$discrepancy_sd)
    g_aug <- c(g, -1)
    lo_aug <- c(opt$lower, -Inf)
    hi_aug <- c(opt$upper, Inf)
  } else {
    x0_aug <- x0
    sd_aug <- sd
    g_aug <- g
    lo_aug <- opt$lower
    hi_aug <- opt$upper
  }

  sol <- .rb_solve_block_core(x0_aug, sd_aug, g_aug, rhs, lo_aug, hi_aug)
  idx <- seq_len(p)
  disc <- if (has_disc) sol$value[p + 1L] else 0
  val <- sol$value[idx]
  res <- sum(g * val) - disc - rhs

  list(
    value = val,
    sd_post = sol$sd_post[idx],
    bound_active = sol$bound_active[idx],
    discrepancy = disc,
    feasible = sol$feasible,
    residual = res,
    lambda = sol$lambda
  )
}

.rb_infeasible_block <- function(x0, sd, lower, upper) {
  valid_box <- (lower <= upper) & (lower < Inf) & (upper > -Inf)
  x_fix <- ifelse(
    sd == 0 | !valid_box,
    x0,
    pmin(pmax(x0, lower), upper)
  )
  bound_active <- valid_box &
    (lower == upper | (sd > 0 & (x0 < lower | x0 > upper)))
  list(
    value = x_fix,
    sd_post = sd,
    bound_active = bound_active,
    feasible = FALSE,
    lambda = NA_real_
  )
}

.rb_dual_eval <- function(lambda, x0, v, g, lower, upper, free_cap, h_fix) {
  if (!any(free_cap)) {
    return(h_fix)
  }
  x_free <- pmin(
    pmax(x0[free_cap] + lambda * v[free_cap] * g[free_cap], lower[free_cap]),
    upper[free_cap]
  )
  h_fix + sum(g[free_cap] * x_free)
}

.rb_solve_block_core <- function(x0, sd, g, rhs, lower, upper) {
  n <- length(x0)
  scale_ref <- max(1, abs(rhs), sum(abs(g * x0)))
  feas_tol <- 1e-12 * scale_ref

  if (any(lower > upper) || any(lower == Inf) || any(upper == -Inf)) {
    return(.rb_infeasible_block(x0, sd, lower, upper))
  }
  fixed_viol <- (sd == 0) & (x0 < lower - feas_tol | x0 > upper + feas_tol)
  if (any(fixed_viol)) {
    return(.rb_infeasible_block(x0, sd, lower, upper))
  }

  v <- sd^2
  free_cap <- (sd > 0) & (g != 0) & (lower < upper)
  x_fix <- ifelse(sd == 0, x0, pmin(pmax(x0, lower), upper))
  fix_nz <- !free_cap & (g != 0)
  h_fix <- if (any(fix_nz)) sum(g[fix_nz] * x_fix[fix_nz]) else 0

  if (!any(free_cap)) {
    if (abs(h_fix - rhs) > feas_tol) {
      return(.rb_infeasible_block(x0, sd, lower, upper))
    }
    b_act <- (lower == upper) | (sd > 0 & (x0 < lower | x0 > upper))
    sd_post <- ifelse(sd == 0 | b_act, 0, sd)
    return(list(
      value = x_fix,
      sd_post = sd_post,
      bound_active = b_act,
      feasible = TRUE,
      lambda = 0
    ))
  }

  gl <- g[free_cap] * lower[free_cap]
  gu <- g[free_cap] * upper[free_cap]
  h_min <- h_fix + sum(pmin(gl, gu))
  h_max <- h_fix + sum(pmax(gl, gu))
  if (rhs < h_min - feas_tol || rhs > h_max + feas_tol) {
    return(.rb_infeasible_block(x0, sd, lower, upper))
  }

  denom_all <- sum(g[free_cap]^2 * v[free_cap])
  lambda_gls <- (rhs - h_fix - sum(g[free_cap] * x0[free_cap])) / denom_all
  x_gls_free <- x0[free_cap] + lambda_gls * v[free_cap] * g[free_cap]
  if (all(x_gls_free >= lower[free_cap] & x_gls_free <= upper[free_cap])) {
    value <- x_fix
    value[free_cap] <- x_gls_free
    b_act <- rep(FALSE, n)
    b_act[!free_cap] <- (lower[!free_cap] == upper[!free_cap]) |
      (sd[!free_cap] > 0 &
        (x0[!free_cap] < lower[!free_cap] | x0[!free_cap] > upper[!free_cap]))
    sd_post <- .rb_block_sd_post(v, g, b_act)
    return(list(
      value = value,
      sd_post = sd_post,
      bound_active = b_act,
      feasible = TRUE,
      lambda = lambda_gls
    ))
  }

  lambda <- .rb_dual_root(
    x0 = x0,
    v = v,
    g = g,
    rhs = rhs,
    lower = lower,
    upper = upper,
    free_cap = free_cap,
    h_fix = h_fix
  )
  x_unc <- x0
  x_unc[free_cap] <- x0[free_cap] + lambda * v[free_cap] * g[free_cap]
  value <- ifelse(sd == 0, x0, pmin(pmax(x_unc, lower), upper))
  b_act <- (lower == upper) | (sd > 0 & (x_unc < lower | x_unc > upper))
  sd_post <- .rb_block_sd_post(v, g, b_act)

  list(
    value = value,
    sd_post = sd_post,
    bound_active = b_act,
    feasible = TRUE,
    lambda = lambda
  )
}

.rb_dual_root <- function(x0, v, g, rhs, lower, upper, free_cap, h_fix) {
  fc <- which(free_cap)
  vg <- v[fc] * g[fc]
  tau_l <- (lower[fc] - x0[fc]) / vg
  tau_u <- (upper[fc] - x0[fc]) / vg
  tau_lo <- pmin(tau_l, tau_u)
  tau_hi <- pmax(tau_l, tau_u)

  knots <- sort(unique(c(tau_lo[is.finite(tau_lo)], tau_hi[is.finite(tau_hi)])))
  k_len <- length(knots)
  if (k_len == 0L) {
    denom <- sum(g[fc]^2 * v[fc])
    return((rhs - h_fix - sum(g[fc] * x0[fc])) / denom)
  }

  h_first <- .rb_dual_eval(knots[1L], x0, v, g, lower, upper, free_cap, h_fix)
  if (rhs <= h_first) {
    return(.rb_solve_tail_piece(
      knot = knots[1L],
      is_left = TRUE,
      fc = fc,
      tau_lo = tau_lo,
      tau_hi = tau_hi,
      x0 = x0,
      v = v,
      g = g,
      rhs = rhs,
      lower = lower,
      upper = upper,
      h_fix = h_fix
    ))
  }

  h_last <- .rb_dual_eval(knots[k_len], x0, v, g, lower, upper, free_cap, h_fix)
  if (rhs >= h_last) {
    return(.rb_solve_tail_piece(
      knot = knots[k_len],
      is_left = FALSE,
      fc = fc,
      tau_lo = tau_lo,
      tau_hi = tau_hi,
      x0 = x0,
      v = v,
      g = g,
      rhs = rhs,
      lower = lower,
      upper = upper,
      h_fix = h_fix
    ))
  }

  lo_idx <- 1L
  hi_idx <- k_len
  h_lo <- h_first
  h_hi <- h_last
  while (hi_idx - lo_idx > 1L) {
    mid_idx <- (lo_idx + hi_idx) %/% 2L
    h_mid <- .rb_dual_eval(
      knots[mid_idx],
      x0,
      v,
      g,
      lower,
      upper,
      free_cap,
      h_fix
    )
    if (h_mid <= rhs) {
      lo_idx <- mid_idx
      h_lo <- h_mid
    } else {
      hi_idx <- mid_idx
      h_hi <- h_mid
    }
  }

  b_lo <- knots[lo_idx]
  b_hi <- knots[hi_idx]
  dh <- h_hi - h_lo
  if (abs(dh) < 1e-15) {
    return(b_lo)
  }

  lam_mid <- b_lo + 0.5 * (b_hi - b_lo)
  in_free <- (tau_lo < lam_mid) & (lam_mid < tau_hi)
  slope <- sum(v[fc[in_free]] * g[fc[in_free]]^2)
  if (abs(slope) < 1e-15) {
    return(b_lo + ((rhs - h_lo) / dh) * (b_hi - b_lo))
  }

  pin_fc <- fc[!in_free]
  h_pin <- if (length(pin_fc) > 0L) {
    x_pin <- pmin(
      pmax(x0[pin_fc] + lam_mid * v[pin_fc] * g[pin_fc], lower[pin_fc]),
      upper[pin_fc]
    )
    sum(g[pin_fc] * x_pin)
  } else {
    0
  }
  act_fc <- fc[in_free]
  lam_exact <- (rhs - h_fix - h_pin - sum(g[act_fc] * x0[act_fc])) / slope
  min(max(lam_exact, b_lo), b_hi)
}

.rb_solve_tail_piece <- function(
  knot,
  is_left,
  fc,
  tau_lo,
  tau_hi,
  x0,
  v,
  g,
  rhs,
  lower,
  upper,
  h_fix
) {
  in_free <- if (is_left) is.infinite(tau_lo) else is.infinite(tau_hi)
  slope <- sum(v[fc[in_free]] * g[fc[in_free]]^2)
  if (abs(slope) < 1e-15) {
    return(knot)
  }
  pin_fc <- fc[!in_free]
  h_pin <- if (length(pin_fc) > 0L) {
    if (is_left) {
      sum(pmin(g[pin_fc] * lower[pin_fc], g[pin_fc] * upper[pin_fc]))
    } else {
      sum(pmax(g[pin_fc] * lower[pin_fc], g[pin_fc] * upper[pin_fc]))
    }
  } else {
    0
  }
  act_fc <- fc[in_free]
  (rhs - h_fix - h_pin - sum(g[act_fc] * x0[act_fc])) / slope
}

.rb_block_sd_post <- function(v, g, bound_active) {
  free <- (v > 0) & !bound_active
  v_post <- rep(0, length(v))
  if (!any(free)) {
    return(v_post)
  }
  denom <- sum(g[free]^2 * v[free])
  if (denom > 0) {
    v_post[free] <- pmax(v[free] - (v[free] * g[free])^2 / denom, 0)
  } else {
    v_post[free] <- v[free]
  }
  sqrt(v_post)
}

.rb_block_mc_dispatch <- function(x0, sd, g, rhs, opt, feasible) {
  p <- length(x0)
  if (!feasible) {
    na_vec <- rep(NA_real_, p)
    return(list(sd_mc = na_vec, q05 = na_vec, q95 = na_vec))
  }
  if (is.null(opt$seed)) {
    return(.rb_block_mc_run(x0, sd, g, rhs, opt))
  }
  withr::with_preserve_seed({
    set.seed(opt$seed)
    .rb_block_mc_run(x0, sd, g, rhs, opt)
  })
}

.rb_block_mc_run <- function(x0, sd, g, rhs, opt) {
  p <- length(x0)
  n_draws <- opt$mc_draws
  has_disc <- !is.null(opt$discrepancy_sd)
  x_mat <- matrix(x0, nrow = p, ncol = n_draws) +
    matrix(stats::rnorm(p * n_draws), nrow = p, ncol = n_draws) * sd
  d0_draws <- if (has_disc) {
    stats::rnorm(n_draws, mean = 0, sd = opt$discrepancy_sd)
  } else {
    NULL
  }

  draws <- vapply(
    seq_len(n_draws),
    .rb_block_mc_one,
    numeric(p),
    x_mat = x_mat,
    d0_draws = d0_draws,
    sd = sd,
    g = g,
    rhs = rhs,
    opt = opt
  )
  if (p == 1L) {
    draws <- matrix(draws, nrow = 1L)
  }

  sd_mc <- apply(draws, 1L, stats::sd)
  q05 <- apply(draws, 1L, stats::quantile, probs = 0.05, names = FALSE)
  q95 <- apply(draws, 1L, stats::quantile, probs = 0.95, names = FALSE)
  list(sd_mc = unname(sd_mc), q05 = unname(q05), q95 = unname(q95))
}

.rb_block_mc_one <- function(m, x_mat, d0_draws, sd, g, rhs, opt) {
  p <- nrow(x_mat)
  if (is.null(d0_draws)) {
    sol <- .rb_solve_block_core(
      x_mat[, m],
      sd,
      g,
      rhs,
      opt$lower,
      opt$upper
    )
    return(sol$value)
  }
  sol <- .rb_solve_block_core(
    c(x_mat[, m], d0_draws[m]),
    c(sd, opt$discrepancy_sd),
    c(g, -1),
    rhs,
    c(opt$lower, -Inf),
    c(opt$upper, Inf)
  )
  sol$value[seq_len(p)]
}

.rb_gram_matrix <- function(g_mat, v_diag) {
  gv <- g_mat %*% Matrix::Diagonal(x = v_diag)
  Matrix::tcrossprod(gv, g_mat)
}

.rb_solve_linear_step <- function(h_mat, b, ridges = NULL) {
  m <- nrow(h_mat)
  if (is.null(ridges)) {
    sol <- tryCatch(
      as.numeric(Matrix::solve(h_mat, b)),
      error = .rb_return_null
    )
    if (!is.null(sol) && all(is.finite(sol))) {
      return(sol)
    }
    d_scale <- max(1, mean(abs(Matrix::diag(h_mat))))
    ridges <- c(1e-10, 1e-8, 1e-6, 1e-4, 1e-2) * d_scale
  }
  eye <- Matrix::Diagonal(n = m)
  for (delta in ridges) {
    sol <- tryCatch(
      as.numeric(Matrix::solve(h_mat + delta * eye, b)),
      error = .rb_return_null
    )
    if (!is.null(sol) && all(is.finite(sol))) {
      return(sol)
    }
  }
  b
}

.rb_multi_direction <- function(h_mat, r) {
  step <- .rb_solve_linear_step(h_mat, -r)
  r_norm <- sqrt(sum(r^2))
  s_norm <- sqrt(sum(step^2))
  slope <- sum(r * step)
  if (
    !is.finite(slope) ||
      slope >= -1e-14 * r_norm * max(1, s_norm) ||
      s_norm > 1e12 * max(1, r_norm)
  ) {
    d_scale <- max(1, mean(abs(Matrix::diag(h_mat))))
    step <- .rb_solve_linear_step(
      h_mat,
      -r,
      ridges = max(1e-6 * d_scale, 1e-6)
    )
    if (!all(is.finite(step)) || sum(r * step) >= 0) {
      step <- -r
    }
  }
  step
}

.rb_multi_project <- function(
  x0,
  v,
  g_mat,
  lambda,
  lower,
  upper,
  fixed,
  x_fix
) {
  gt_lam <- as.numeric(Matrix::crossprod(g_mat, lambda))
  z <- x0 + v * gt_lam
  x <- ifelse(fixed, x_fix, pmin(pmax(z, lower), upper))
  b_act <- (lower == upper) | (!fixed & (z < lower | z > upper))
  list(x = x, z = z, bound_active = b_act)
}

.rb_multi_dual_obj <- function(x, x0, v, lambda, r) {
  pos <- v > 0
  quad <- if (any(pos)) sum((x[pos] - x0[pos])^2 / (2 * v[pos])) else 0
  sum(lambda * r) - quad
}

.rb_multi_linesearch <- function(
  lambda,
  step,
  r,
  x0,
  v,
  g_mat,
  rhs,
  lower,
  upper,
  fixed,
  x_fix
) {
  proj0 <- .rb_multi_project(x0, v, g_mat, lambda, lower, upper, fixed, x_fix)
  psi0 <- .rb_multi_dual_obj(proj0$x, x0, v, lambda, r)
  dir_deriv <- sum(r * step)
  alpha <- 1
  c1 <- 1e-4

  for (k in seq_len(50L)) {
    lam_try <- lambda + alpha * step
    proj_try <- .rb_multi_project(
      x0,
      v,
      g_mat,
      lam_try,
      lower,
      upper,
      fixed,
      x_fix
    )
    r_try <- as.numeric(g_mat %*% proj_try$x) - rhs
    psi_try <- .rb_multi_dual_obj(proj_try$x, x0, v, lam_try, r_try)
    if (is.finite(psi_try) && psi_try <= psi0 + c1 * alpha * dir_deriv) {
      return(list(
        lambda = lam_try,
        proj = proj_try,
        r = r_try,
        moved = TRUE
      ))
    }
    alpha <- alpha * 0.5
  }

  list(lambda = lambda, proj = proj0, r = r, moved = FALSE)
}

.rb_multi_sd_post <- function(g_mat, v, free_idx, p) {
  v_post <- rep(0, p)
  if (length(free_idx) == 0L) {
    return(v_post)
  }
  v_f <- v[free_idx]
  g_free <- g_mat[, free_idx, drop = FALSE]
  b_mat <- as.matrix(g_free %*% Matrix::Diagonal(x = v_f))
  a_mat <- as.matrix(
    Matrix::tcrossprod(g_free %*% Matrix::Diagonal(x = v_f), g_free)
  )

  w_mat <- tryCatch(
    solve(a_mat, b_mat),
    error = .rb_return_null
  )
  if (is.null(w_mat) || any(!is.finite(w_mat))) {
    sv <- svd(a_mat)
    keep <- sv$d > max(sv$d, 0) * 1e-10
    if (any(keep)) {
      u_k <- sv$u[, keep, drop = FALSE]
      v_k <- sv$v[, keep, drop = FALSE]
      w_mat <- v_k %*% ((1 / sv$d[keep]) * crossprod(u_k, b_mat))
    } else {
      w_mat <- matrix(0, nrow = nrow(b_mat), ncol = ncol(b_mat))
    }
  }
  reduction <- colSums(b_mat * w_mat)
  v_post[free_idx] <- pmax(v_f - reduction, 0)
  sqrt(v_post)
}

.rb_default_cbs_sd_rel <- function() {
  c(
    production = 0.03,
    import = 0.05,
    export = 0.05,
    seed = 0.08,
    food = 0.08,
    stock_withdrawal = 0.15,
    stock_addition = 0.15,
    stock_variation = 0.15,
    other_uses = 0.20,
    feed = 0.20,
    losses = 0.25,
    processing = 0.25,
    processing_primary = 0.25,
    tourist_consumption = 0.25
  )
}

.rb_resolve_cbs_sd_rel <- function(sd_rel) {
  defaults <- .rb_default_cbs_sd_rel()
  if (is.null(sd_rel)) {
    return(defaults)
  }
  nms <- names(sd_rel)
  if (
    !is.numeric(sd_rel) ||
      is.null(nms) ||
      any(!nzchar(nms)) ||
      any(!is.finite(sd_rel)) ||
      any(sd_rel < 0)
  ) {
    cli::cli_abort(
      "{.arg sd_rel} must be a named non-negative finite numeric vector."
    )
  }
  defaults[nms] <- unname(as.numeric(sd_rel))
  defaults
}

.rb_cbs_schema <- function(col_names) {
  supply_all <- c("production", "import", "stock_withdrawal")
  use_all <- c(
    "export",
    "food",
    "feed",
    "seed",
    "processing",
    "processing_primary",
    "other_uses",
    "losses",
    "tourist_consumption",
    "stock_addition"
  )
  supply_cols <- intersect(supply_all, col_names)
  use_cols <- intersect(use_all, col_names)
  has_split_stocks <- any(
    c("stock_withdrawal", "stock_addition") %in% col_names
  )
  use_stock_var <- ("stock_variation" %in% col_names) && !has_split_stocks

  cols <- c(supply_cols, use_cols, if (use_stock_var) "stock_variation")
  g <- c(
    rep(1, length(supply_cols)),
    rep(-1, length(use_cols)),
    if (use_stock_var) -1
  )
  lower <- c(
    rep(0, length(supply_cols) + length(use_cols)),
    if (use_stock_var) -Inf
  )
  is_supply <- c(
    rep(TRUE, length(supply_cols)),
    rep(FALSE, length(use_cols) + if (use_stock_var) 1L else 0L)
  )

  if (length(cols) < 2L || !any(g > 0) || !any(g < 0)) {
    cli::cli_abort(
      "{.arg cbs} must contain at least one supply column and one use column."
    )
  }

  list(
    cols = cols,
    g = g,
    lower = lower,
    is_supply = is_supply
  )
}

.rb_validate_cbs_cols <- function(tbl, elem_cols) {
  for (col in elem_cols) {
    vals <- tbl[[col]]
    if (!is.numeric(vals) || any(is.infinite(vals))) {
      cli::cli_abort("Column {.field {col}} must be finite numeric (or NA).")
    }
    sd_col <- paste0(col, "_sd")
    if (rlang::has_name(tbl, sd_col)) {
      sd_vals <- tbl[[sd_col]]
      bad <- !is.na(sd_vals) & (!is.finite(sd_vals) | sd_vals < 0)
      if (!is.numeric(sd_vals) || any(bad)) {
        cli::cli_abort(
          "Column {.field {sd_col}} must be non-negative finite numeric."
        )
      }
    }
  }
  invisible(NULL)
}

.rb_empty_cbs_output <- function(tbl, elem_cols, closure, mc_draws) {
  tbl$balance_discrepancy <- double()
  tbl$balance_residual <- double()
  tbl$balance_bound_active <- logical()
  tbl$balance_feasible <- logical()
  tbl$method_balance <- character()
  if (mc_draws > 0L) {
    for (col in elem_cols) {
      tbl[[paste0(col, "_sd_mc")]] <- double()
    }
  }
  tbl
}

.rb_reconcile_cbs_table <- function(tbl, schema, closure, sd_rel_vec, opt) {
  n_rows <- nrow(tbl)
  cols <- schema$cols
  p <- length(cols)
  x_mat <- do.call(cbind, lapply(cols, .rb_extract_col, tbl = tbl))
  sd_mat <- do.call(
    cbind,
    lapply(
      cols,
      .rb_extract_sd_col,
      tbl = tbl,
      sd_rel_vec = sd_rel_vec,
      sd_floor = opt$sd_floor
    )
  )

  rhs_vec <- if (rlang::has_name(tbl, "residuals")) {
    rv <- as.numeric(tbl[["residuals"]])
    ifelse(is.na(rv), 0, rv)
  } else {
    rep(0, n_rows)
  }

  row_fits <- lapply(
    seq_len(n_rows),
    .rb_reconcile_cbs_row,
    x_mat = x_mat,
    sd_mat = sd_mat,
    rhs_vec = rhs_vec,
    schema = schema,
    closure = closure,
    opt = opt
  )

  out_x <- do.call(rbind, lapply(row_fits, .rb_pluck_field, name = "value"))
  for (j in seq_len(p)) {
    tbl[[cols[j]]] <- out_x[, j]
  }
  tbl$balance_discrepancy <- vapply(
    row_fits,
    .rb_pluck_num,
    double(1L),
    name = "discrepancy"
  )
  tbl$balance_residual <- vapply(
    row_fits,
    .rb_pluck_num,
    double(1L),
    name = "residual"
  )
  tbl$balance_bound_active <- vapply(
    row_fits,
    .rb_pluck_lgl,
    logical(1L),
    name = "bound_active"
  )
  tbl$balance_feasible <- vapply(
    row_fits,
    .rb_pluck_lgl,
    logical(1L),
    name = "feasible"
  )
  tbl$method_balance <- rep(paste0("stone_byron_", closure), n_rows)

  if (opt$mc_draws > 0L) {
    out_mc <- do.call(rbind, lapply(row_fits, .rb_pluck_field, name = "sd_mc"))
    for (j in seq_len(p)) {
      tbl[[paste0(cols[j], "_sd_mc")]] <- out_mc[, j]
    }
  }
  tbl
}

.rb_extract_col <- function(col, tbl) {
  as.numeric(tbl[[col]])
}

.rb_extract_sd_col <- function(col, tbl, sd_rel_vec, sd_floor) {
  vals <- as.numeric(tbl[[col]])
  rel <- unname(sd_rel_vec[[col]])
  derived <- pmax(abs(vals) * rel, sd_floor)
  sd_col <- paste0(col, "_sd")
  if (!rlang::has_name(tbl, sd_col)) {
    return(derived)
  }
  explicit <- as.numeric(tbl[[sd_col]])
  ifelse(is.na(explicit), derived, explicit)
}

.rb_pluck_field <- function(x, name) {
  x[[name]]
}

.rb_pluck_num <- function(x, name) {
  as.numeric(x[[name]])
}

.rb_pluck_lgl <- function(x, name) {
  isTRUE(x[[name]])
}

.rb_reconcile_cbs_row <- function(
  i,
  x_mat,
  sd_mat,
  rhs_vec,
  schema,
  closure,
  opt
) {
  x_row <- x_mat[i, ]
  sd_row <- sd_mat[i, ]
  p <- length(x_row)
  present <- !is.na(x_row)

  if (!any(present)) {
    return(list(
      value = x_row,
      sd_mc = rep(NA_real_, p),
      discrepancy = NA_real_,
      residual = NA_real_,
      bound_active = FALSE,
      feasible = FALSE
    ))
  }

  disc_sd <- NULL
  if (closure == "discrepancy") {
    sup_mask <- present & schema$is_supply
    sup_sum <- if (any(sup_mask)) sum(x_row[sup_mask]) else 0
    scale_ref <- if (sup_sum > 0) {
      sup_sum
    } else {
      max(sum(abs(x_row[present])), opt$sd_floor, 1e-6)
    }
    disc_sd <- opt$discrepancy_rel_sd * scale_ref
  }

  fit <- reconcile_balance_block(
    x0 = x_row[present],
    sd = sd_row[present],
    g = schema$g[present],
    rhs = rhs_vec[[i]],
    options = list(
      lower = schema$lower[present],
      upper = Inf,
      discrepancy_sd = disc_sd,
      mc_draws = opt$mc_draws,
      seed = NULL
    )
  )

  val_out <- x_row
  val_out[present] <- fit$elements$value
  sd_mc_out <- rep(NA_real_, p)
  if (opt$mc_draws > 0L) {
    sd_mc_out[present] <- fit$elements$sd_mc
  }

  list(
    value = val_out,
    sd_mc = sd_mc_out,
    discrepancy = fit$discrepancy,
    residual = fit$residual,
    bound_active = any(fit$elements$bound_active),
    feasible = fit$feasible
  )
}
