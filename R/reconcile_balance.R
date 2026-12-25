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
#'     `sd_mc`, `q05`, and `q95` when `mc_policy = "manual"` (default `0L`).
#'   - `mc_policy`: Truncation uncertainty policy: `"manual"` (default,
#'     reproducing closed-form active-set GLS when `mc_draws = 0L` or running
#'     `mc_draws` draws on every block) or `"auto_bound_active"` (opt-in;
#'     automatically triggers deterministic seeded Monte Carlo draws of size
#'     `auto_mc_draws` only when `any(bound_active)` is `TRUE`, keeping fast
#'     closed-form GLS on unconstrained blocks without altering `value`).
#'   - `auto_mc_draws`: Integer `>= 2L` number of Monte Carlo draws used when
#'     `mc_policy = "auto_bound_active"` triggers on a bound-active block
#'     (default `200L`).
#'   - `seed`: Optional scalar RNG seed for reproducible Monte Carlo draws,
#'     scoped with [withr::with_preserve_seed()] (default `NULL`; under
#'     `mc_policy = "auto_bound_active"`, defaults to `2026L` when neither
#'     `seed` nor `mc_seed` is provided).
#'   - `mc_seed`: Optional alias for `seed` (default `NULL`).
#'
#' @return A list of class `"whep_balance_fit"` with components:
#'   - `elements`: A tibble with columns `index`, `x0`, `value`,
#'     `adjustment`, `sd_prior`, `sd_post`, and `bound_active`, plus
#'     `sd_mc`, `q05`, and `q95` when `options$mc_draws > 0L`. Under
#'     `options$mc_policy = "auto_bound_active"`, also includes `sd_post_gls`,
#'     `sd_mc`, `q05`, `q95`, `mc_triggered`, and `uncertainty_method`, with
#'     `sd_post` set to `sd_mc` on triggered bound-active blocks and
#'     closed-form GLS on unconstrained blocks.
#'   - `discrepancy`: Numeric scalar statistical discrepancy (`0` when
#'     `discrepancy_sd` is `NULL`).
#'   - `feasible`: Logical scalar indicating whether the bounded problem
#'     is feasible.
#'   - `residual`: Numeric scalar constraint residual
#'     `sum(g * value) - discrepancy - rhs`.
#'   - `lambda`: Numeric scalar dual multiplier (`NA_real_` if infeasible).
#'   - `mc_triggered`, `uncertainty_method`, `mc_draws_used`: Provenance
#'     fields appended when `options$mc_policy = "auto_bound_active"`.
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

  if (identical(opt$mc_policy, "auto_bound_active")) {
    return(.rbt_block_auto_output(x0_num, sd_num, g_num, rhs_num, opt, core))
  }

  if (opt$mc_draws > 0L) {
    mc <- .rb_block_mc_dispatch(
      x0_num,
      sd_num,
      g_num,
      rhs_num,
      opt,
      core$feasible
    )
    elements <- tibble::new_tibble(
      list(
        index = seq_len(p),
        x0 = x0_num,
        value = core$value,
        adjustment = core$value - x0_num,
        sd_prior = sd_num,
        sd_post = core$sd_post,
        bound_active = core$bound_active,
        sd_mc = mc$sd_mc,
        q05 = mc$q05,
        q95 = mc$q95
      ),
      nrow = p
    )
  } else {
    elements <- tibble::new_tibble(
      list(
        index = seq_len(p),
        x0 = x0_num,
        value = core$value,
        adjustment = core$value - x0_num,
        sd_prior = sd_num,
        sd_post = core$sd_post,
        bound_active = core$bound_active
      ),
      nrow = p
    )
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
  if (any(opt$lower == Inf)) {
    cli::cli_abort("{.arg options$lower} must be less than {.val {Inf}}.")
  }
  if (any(opt$upper == -Inf)) {
    cli::cli_abort("{.arg options$upper} must be greater than {.val {-Inf}}.")
  }

  v <- sd_num^2
  sd0 <- (sd_num == 0) | (v == 0)
  bound_tol <- pmin(opt$tol, 1e-12 * pmax(1, abs(x0_num)))
  if (
    any(sd0) &&
      any(
        x0_num[sd0] < opt$lower[sd0] - bound_tol[sd0] |
          x0_num[sd0] > opt$upper[sd0] + bound_tol[sd0]
      )
  ) {
    x_val <- pmin.int(pmax.int(x0_num, opt$lower), opt$upper)
    x_val[sd0] <- x0_num[sd0]
    b_act <- (opt$lower == opt$upper) |
      (!sd0 & (x0_num < opt$lower | x0_num > opt$upper))
    r_full <- as.numeric(g_mat %*% x_val) - rhs_num
    return(list(
      value = x_val,
      adjustment = x_val - x0_num,
      sd_post = sd_num,
      bound_active = b_act,
      converged = FALSE,
      iterations = 0L,
      max_residual = max(abs(r_full))
    ))
  }

  red <- .rb_reduce_constraints(g_mat, rhs_num, opt$tol)
  g_work <- red$g_mat
  rhs_work <- red$rhs

  fixed <- sd0 | (opt$lower == opt$upper)
  x_fix <- opt$lower
  if (any(sd0)) {
    x_fix[sd0] <- x0_num[sd0]
  }
  x_init <- x0_num
  v_free <- v
  if (any(fixed)) {
    x_init[fixed] <- x_fix[fixed]
    v_free[fixed] <- 0
  }

  r_init <- as.numeric(g_work %*% x_init) - rhs_work
  h_init <- .rb_gram_matrix(g_work, v_free)
  lambda <- .rb_solve_linear_step(h_init, -r_init)

  proj <- .rb_multi_project(
    x0_num,
    v,
    g_work,
    lambda,
    opt$lower,
    opt$upper,
    fixed,
    x_fix
  )
  r <- as.numeric(g_work %*% proj$x) - rhs_work
  max_res <- max(abs(r))
  iter <- 0L

  while (max_res > opt$tol && iter < opt$max_iter) {
    iter <- iter + 1L
    free_mask <- !fixed & !proj$bound_active
    v_act <- v
    v_act[!free_mask] <- 0
    h_mat <- .rb_gram_matrix(g_work, v_act)
    step <- .rb_multi_direction(h_mat, r)
    ls <- .rb_multi_linesearch(
      lambda = lambda,
      step = step,
      r = r,
      proj0 = proj,
      x0 = x0_num,
      v = v,
      g_mat = g_work,
      rhs = rhs_work,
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

  r_full <- as.numeric(g_mat %*% proj$x) - rhs_num
  max_res <- max(abs(r_full))
  free_final <- which(!fixed & !proj$bound_active)
  sd_post <- .rb_multi_sd_post(g_work, v, free_final, p)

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
#'   - `mc_draws`: Non-negative integer Monte Carlo draws per row under
#'     `mc_policy = "manual"` (default `0L`). When positive, appends
#'     `<element>_sd_mc` columns.
#'   - `mc_policy`: Truncation uncertainty policy: `"manual"` (default,
#'     reproducing existing behavior byte-for-byte) or `"auto_bound_active"`
#'     (opt-in; automatically triggers deterministic seeded Monte Carlo draws
#'     of size `auto_mc_draws` only on rows where `balance_bound_active` is
#'     `TRUE`, keeping fast closed-form GLS on unconstrained rows without
#'     altering reconciled element values).
#'   - `auto_mc_draws`: Integer `>= 2L` number of Monte Carlo draws run on
#'     bound-active rows when `mc_policy = "auto_bound_active"`
#'     (default `200L`).
#'   - `seed`: Optional scalar RNG seed scoped across the call with
#'     [withr::with_preserve_seed()] (default `NULL`; under
#'     `mc_policy = "auto_bound_active"`, defaults to `2026L` when neither
#'     `seed` nor `mc_seed` is provided).
#'   - `mc_seed`: Optional alias for `seed` (default `NULL`).
#'
#' @return A tibble matching `cbs` with reconciled element columns plus
#'   `balance_discrepancy`, `balance_residual`, `balance_bound_active`,
#'   `balance_feasible`, and `method_balance` (plus `<element>_sd_mc` columns
#'   when `options$mc_draws > 0L`; or `balance_mc_triggered`,
#'   `uncertainty_method`, `<element>_sd_post`, `<element>_sd_mc`,
#'   `<element>_q05`, and `<element>_q95` when
#'   `options$mc_policy = "auto_bound_active"`).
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
  tbl <- .panel_as_tibble(cbs)
  schema <- .rb_cbs_schema(names(tbl))

  if (nrow(tbl) == 0L) {
    return(whep_carry_access(
      .rb_empty_cbs_output(
        tbl,
        schema$cols,
        closure,
        opt$mc_draws,
        opt$mc_policy
      ),
      cbs
    ))
  }

  .rb_validate_cbs_cols(tbl, schema$cols)

  if (
    identical(opt$mc_policy, "manual") &&
      opt$mc_draws > 0L &&
      !is.null(opt$eff_seed)
  ) {
    out <- withr::with_preserve_seed({
      set.seed(opt$eff_seed)
      .rb_reconcile_cbs_table(tbl, schema, closure, sd_rel_vec, opt)
    })
    return(whep_carry_access(out, cbs))
  }

  out <- .rb_reconcile_cbs_table(tbl, schema, closure, sd_rel_vec, opt)
  whep_carry_access(out, cbs)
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
  if (is.list(options) && length(options) == 0L) {
    return(list(
      lower = rep(0, p),
      upper = rep(Inf, p),
      discrepancy_sd = NULL,
      mc_draws = 0L,
      mc_policy = "manual",
      auto_mc_draws = 200L,
      seed = NULL,
      mc_seed = NULL,
      eff_seed = NULL
    ))
  }
  defaults <- list(
    lower = 0,
    upper = Inf,
    discrepancy_sd = NULL,
    mc_draws = 0L,
    mc_policy = "manual",
    auto_mc_draws = 200L,
    seed = NULL,
    mc_seed = NULL
  )
  .rb_check_option_names(options, names(defaults))
  opt <- defaults
  for (nm in names(options)) {
    opt[nm] <- list(options[[nm]])
  }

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

  .rbt_validate_mc_opts(opt)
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
  .rb_validate_g_mat_values(g_mat)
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

.rb_validate_g_mat_values <- function(g_mat) {
  if (is.matrix(g_mat)) {
    if (!is.numeric(g_mat) || any(!is.finite(g_mat))) {
      cli::cli_abort("{.arg g_mat} must contain only finite numeric values.")
    }
    return(invisible(NULL))
  }
  if (!inherits(g_mat, "dMatrix")) {
    cli::cli_abort("{.arg g_mat} must contain only finite numeric values.")
  }
  vals <- if (methods::.hasSlot(g_mat, "x")) g_mat@x else as.numeric(g_mat)
  if (any(!is.finite(vals))) {
    cli::cli_abort("{.arg g_mat} must contain only finite numeric values.")
  }
  invisible(NULL)
}

.rb_multi_options <- function(options, p) {
  if (is.list(options) && length(options) == 0L) {
    return(list(
      lower = rep(0, p),
      upper = rep(Inf, p),
      max_iter = 50L,
      tol = 1e-9
    ))
  }
  defaults <- list(
    lower = 0,
    upper = Inf,
    max_iter = 50L,
    tol = 1e-9
  )
  .rb_check_option_names(options, names(defaults))
  opt <- defaults
  for (nm in names(options)) {
    opt[nm] <- list(options[[nm]])
  }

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
    mc_policy = "manual",
    auto_mc_draws = 200L,
    seed = NULL,
    mc_seed = NULL
  )
  .rb_check_option_names(options, names(defaults))
  opt <- defaults
  for (nm in names(options)) {
    opt[nm] <- list(options[[nm]])
  }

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
  opt$discrepancy_rel_sd <- as.numeric(dr)
  opt$sd_floor <- as.numeric(sf)
  opt$mc_draws <- as.integer(mc)
  .rbt_validate_mc_opts(opt)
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
  sd0 <- (sd == 0) | ((sd * sd) == 0)
  x_fix <- ifelse(
    sd0 | !valid_box,
    x0,
    pmin(pmax(x0, lower), upper)
  )
  bound_active <- valid_box &
    (lower == upper | (!sd0 & (x0 < lower | x0 > upper)))
  list(
    value = x_fix,
    sd_post = sd,
    bound_active = bound_active,
    feasible = FALSE,
    lambda = NA_real_
  )
}

.rb_solve_block_core <- function(x0, sd, g, rhs, lower, upper) {
  n <- length(x0)
  scale_ref <- max(1, abs(rhs), sum(abs(g * x0)))
  feas_tol <- 1e-12 * scale_ref

  if (any(lower > upper) || any(lower == Inf) || any(upper == -Inf)) {
    return(.rb_infeasible_block(x0, sd, lower, upper))
  }
  v <- sd * sd
  sd0 <- (sd == 0) | (v == 0)
  if (
    any(sd0) &&
      any(x0[sd0] < lower[sd0] - feas_tol | x0[sd0] > upper[sd0] + feas_tol)
  ) {
    return(.rb_infeasible_block(x0, sd, lower, upper))
  }

  vg <- v * g
  free_cap <- (!sd0) &
    (g != 0) &
    (lower < upper) &
    (vg != 0) &
    ((g * vg) > 0)
  x_fix <- pmin.int(pmax.int(x0, lower), upper)
  if (any(sd0)) {
    x_fix[sd0] <- x0[sd0]
  }
  fix_nz <- !free_cap & (g != 0)
  h_fix <- if (any(fix_nz)) sum(g[fix_nz] * x_fix[fix_nz]) else 0

  if (!any(free_cap)) {
    if (abs(h_fix - rhs) > feas_tol) {
      return(.rb_infeasible_block(x0, sd, lower, upper))
    }
    b_act <- (lower == upper) | (!sd0 & (x0 < lower | x0 > upper))
    sd_post <- sd
    sd_post[sd0 | b_act] <- 0
    return(list(
      value = x_fix,
      sd_post = sd_post,
      bound_active = b_act,
      feasible = TRUE,
      lambda = 0
    ))
  }

  g_fc <- g[free_cap]
  x0_fc <- x0[free_cap]
  lo_fc <- lower[free_cap]
  hi_fc <- upper[free_cap]
  gl <- g_fc * lo_fc
  gu <- g_fc * hi_fc
  h_min <- h_fix + sum(pmin.int(gl, gu))
  h_max <- h_fix + sum(pmax.int(gl, gu))
  if (rhs < h_min - feas_tol || rhs > h_max + feas_tol) {
    return(.rb_infeasible_block(x0, sd, lower, upper))
  }

  vg_fc <- vg[free_cap]
  denom_all <- sum(g_fc * vg_fc)
  lambda_gls <- (rhs - h_fix - sum(g_fc * x0_fc)) / denom_all
  x_gls_free <- x0_fc + lambda_gls * vg_fc
  if (
    is.finite(lambda_gls) &&
      all(is.finite(x_gls_free)) &&
      all(x_gls_free >= lo_fc & x_gls_free <= hi_fc)
  ) {
    value <- x_fix
    value[free_cap] <- x_gls_free
    b_act <- logical(n)
    if (!all(free_cap)) {
      nf <- !free_cap
      b_act[nf] <- (lower[nf] == upper[nf]) |
        (!sd0[nf] & (x0[nf] < lower[nf] | x0[nf] > upper[nf]))
    }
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
  x_unc[free_cap] <- x0_fc + lambda * vg_fc
  value <- pmin.int(pmax.int(x_unc, lower), upper)
  if (any(sd0)) {
    value[sd0] <- x0[sd0]
  }
  b_act <- (lower == upper) | (!sd0 & (x_unc < lower | x_unc > upper))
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
  x0_fc <- x0[fc]
  v_fc <- v[fc]
  g_fc <- g[fc]
  lo_fc <- lower[fc]
  hi_fc <- upper[fc]
  vg <- v_fc * g_fc
  tau_l <- (lo_fc - x0_fc) / vg
  tau_u <- (hi_fc - x0_fc) / vg
  tau_lo <- pmin.int(tau_l, tau_u)
  tau_hi <- pmax.int(tau_l, tau_u)

  raw_k <- c(tau_lo[is.finite(tau_lo)], tau_hi[is.finite(tau_hi)])
  k_len <- length(raw_k)
  if (k_len == 0L) {
    denom <- sum(g_fc * vg)
    return((rhs - h_fix - sum(g_fc * x0_fc)) / denom)
  }
  if (k_len > 1L) {
    knots <- sort.int(unique(raw_k))
    k_len <- length(knots)
  } else {
    knots <- raw_k
  }

  h_first <- h_fix +
    sum(g_fc * pmin.int(pmax.int(x0_fc + knots[[1L]] * vg, lo_fc), hi_fc))
  if (rhs <= h_first) {
    return(.rb_solve_tail_piece(
      knot = knots[[1L]],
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

  h_last <- if (k_len == 1L) {
    h_first
  } else {
    h_fix +
      sum(g_fc * pmin.int(pmax.int(x0_fc + knots[[k_len]] * vg, lo_fc), hi_fc))
  }
  if (rhs >= h_last) {
    return(.rb_solve_tail_piece(
      knot = knots[[k_len]],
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
    h_mid <- h_fix +
      sum(
        g_fc * pmin.int(pmax.int(x0_fc + knots[[mid_idx]] * vg, lo_fc), hi_fc)
      )
    if (h_mid <= rhs) {
      lo_idx <- mid_idx
      h_lo <- h_mid
    } else {
      hi_idx <- mid_idx
      h_hi <- h_mid
    }
  }

  b_lo <- knots[[lo_idx]]
  b_hi <- knots[[hi_idx]]
  dh <- h_hi - h_lo
  if (abs(dh) < 1e-15) {
    return(b_lo)
  }

  lam_mid <- b_lo + 0.5 * (b_hi - b_lo)
  in_free <- (tau_lo < lam_mid) & (lam_mid < tau_hi)
  slope <- sum(v_fc[in_free] * g_fc[in_free]^2)
  if (abs(slope) < 1e-15) {
    return(b_lo + ((rhs - h_lo) / dh) * (b_hi - b_lo))
  }

  h_pin <- if (any(!in_free)) {
    nf <- !in_free
    x_pin <- pmin.int(
      pmax.int(x0_fc[nf] + lam_mid * vg[nf], lo_fc[nf]),
      hi_fc[nf]
    )
    sum(g_fc[nf] * x_pin)
  } else {
    0
  }
  lam_exact <- (rhs - h_fix - h_pin - sum(g_fc[in_free] * x0_fc[in_free])) /
    slope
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
      sum(pmin.int(g[pin_fc] * lower[pin_fc], g[pin_fc] * upper[pin_fc]))
    } else {
      sum(pmax.int(g[pin_fc] * lower[pin_fc], g[pin_fc] * upper[pin_fc]))
    }
  } else {
    0
  }
  act_fc <- fc[in_free]
  (rhs - h_fix - h_pin - sum(g[act_fc] * x0[act_fc])) / slope
}

.rb_block_sd_post <- function(v, g, bound_active) {
  free <- (v > 0) & !bound_active
  v_post <- numeric(length(v))
  if (!any(free)) {
    return(v_post)
  }
  vf <- v[free]
  gf <- g[free]
  vgf <- vf * gf
  denom <- sum(gf * vgf)
  if (denom > 0) {
    v_post[free] <- pmax.int(vf - (vgf * vgf) / denom, 0)
  } else {
    v_post[free] <- vf
  }
  sqrt(v_post)
}

.rb_block_mc_dispatch <- function(x0, sd, g, rhs, opt, feasible) {
  p <- length(x0)
  if (!feasible) {
    na_vec <- rep(NA_real_, p)
    return(list(sd_mc = na_vec, q05 = na_vec, q95 = na_vec))
  }
  seed_val <- if (!is.null(opt$eff_seed)) opt$eff_seed else opt$seed
  if (is.null(seed_val)) {
    return(.rb_block_mc_run(x0, sd, g, rhs, opt))
  }
  withr::with_preserve_seed({
    set.seed(seed_val)
    .rb_block_mc_run(x0, sd, g, rhs, opt)
  })
}

.rb_block_mc_run <- function(x0, sd, g, rhs, opt) {
  p <- length(x0)
  n_draws <- opt$mc_draws
  has_disc <- !is.null(opt$discrepancy_sd)
  x_mat <- x0 +
    matrix(stats::rnorm(p * n_draws), nrow = p, ncol = n_draws) * sd
  d0_draws <- if (has_disc) {
    stats::rnorm(n_draws, mean = 0, sd = opt$discrepancy_sd)
  } else {
    NULL
  }

  draws <- .rb_block_mc_vec(x0, x_mat, d0_draws, sd, g, rhs, opt)
  .irp_rb_mc_summary(draws)
}

.irp_rb_mc_summary <- function(draws) {
  p <- nrow(draws)
  m <- ncol(draws)
  if (m <= 1L) {
    sd_mc <- rep(NA_real_, p)
    q05 <- if (m == 1L) as.numeric(draws[, 1L]) else rep(NA_real_, p)
    q95 <- q05
    return(list(sd_mc = sd_mc, q05 = q05, q95 = q95))
  }
  rm <- rowMeans(draws)
  sd_mc <- sqrt(rowSums((draws - rm)^2) / (m - 1))

  i05 <- 1 + 0.05 * (m - 1)
  lo05 <- as.integer(floor(i05))
  hi05 <- as.integer(ceiling(i05))
  w05 <- i05 - lo05
  i95 <- 1 + 0.95 * (m - 1)
  lo95 <- as.integer(floor(i95))
  hi95 <- as.integer(ceiling(i95))
  w95 <- i95 - lo95
  p_idx <- unique(c(lo05, hi05, lo95, hi95))

  q05 <- numeric(p)
  q95 <- numeric(p)
  for (j in seq_len(p)) {
    s <- sort.int(draws[j, ], partial = p_idx)
    q05[[j]] <- s[[lo05]] + w05 * (s[[hi05]] - s[[lo05]])
    q95[[j]] <- s[[lo95]] + w95 * (s[[hi95]] - s[[lo95]])
  }
  list(sd_mc = sd_mc, q05 = q05, q95 = q95)
}

.rb_block_mc_vec <- function(x0, x_mat, d0_draws, sd, g, rhs, opt) {
  p <- length(x0)
  n_draws <- ncol(x_mat)
  has_disc <- !is.null(d0_draws)
  sd_aug <- if (has_disc) c(sd, opt$discrepancy_sd) else sd
  g_aug <- if (has_disc) c(g, -1) else g
  lo_aug <- if (has_disc) c(opt$lower, -Inf) else opt$lower
  hi_aug <- if (has_disc) c(opt$upper, Inf) else opt$upper
  x0_aug <- if (has_disc) c(x0, 0) else x0
  v_aug <- sd_aug^2
  eff_zero <- (sd_aug == 0) | (v_aug == 0)
  free_cap <- (!eff_zero) &
    (g_aug != 0) &
    (lo_aug < hi_aug) &
    ((v_aug * g_aug) != 0) &
    ((v_aug * g_aug * g_aug) > 0)

  can_vec <- any(free_cap) &&
    !any((sd_aug > 0) & (v_aug == 0)) &&
    !any(lo_aug > hi_aug | lo_aug == Inf | hi_aug == -Inf) &&
    !any(eff_zero & (x0_aug < lo_aug | x0_aug > hi_aug))

  if (can_vec) {
    fix_nz <- !free_cap & (g_aug != 0)
    x_fix <- ifelse(sd_aug == 0, x0_aug, pmin(pmax(x0_aug, lo_aug), hi_aug))
    h_fix <- if (any(fix_nz)) sum(g_aug[fix_nz] * x_fix[fix_nz]) else 0
    gl <- g_aug[free_cap] * lo_aug[free_cap]
    gu <- g_aug[free_cap] * hi_aug[free_cap]
    h_min <- h_fix + sum(pmin(gl, gu))
    h_max <- h_fix + sum(pmax(gl, gu))
    denom_all <- sum(g_aug[free_cap]^2 * v_aug[free_cap])
    can_vec <- (rhs >= h_min) && (rhs <= h_max) && (denom_all > 0)
  }

  if (!can_vec) {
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
    return(draws)
  }

  fc <- which(free_cap)
  x_aug <- if (has_disc) rbind(x_mat, d0_draws) else x_mat
  x_fc <- x_aug[fc, , drop = FALSE]
  g_fc <- g_aug[fc]
  vg_fc <- v_aug[fc] * g_fc
  lam_vec <- (rhs - h_fix - as.numeric(crossprod(g_fc, x_fc))) / denom_all
  x_gls <- x_fc + outer(vg_fc, lam_vec)
  in_box <- is.finite(lam_vec) &
    (colSums((x_gls < lo_aug[fc]) | (x_gls > hi_aug[fc])) == 0L)

  draws <- matrix(0, nrow = p, ncol = n_draws)
  fc_p_pos <- which(fc <= p)
  non_fc_p <- which(!free_cap[seq_len(p)])
  vec_done <- in_box

  if (any(in_box) && length(fc_p_pos) > 0L) {
    draws[fc[fc_p_pos], in_box] <- x_gls[fc_p_pos, in_box, drop = FALSE]
  }

  if (any(!in_box)) {
    out_idx <- which(!in_box)
    vs <- .rbt_mc_vec_bounded(
      x_fc = x_fc[, out_idx, drop = FALSE],
      g_fc = g_fc,
      v_fc = v_aug[fc],
      vg_fc = vg_fc,
      lo_fc = lo_aug[fc],
      hi_fc = hi_aug[fc],
      rhs = rhs,
      h_fix = h_fix,
      lam_init = lam_vec[out_idx]
    )
    if (any(vs$done)) {
      done_idx <- out_idx[vs$done]
      vec_done[done_idx] <- TRUE
      if (length(fc_p_pos) > 0L) {
        draws[fc[fc_p_pos], done_idx] <- vs$x[fc_p_pos, vs$done, drop = FALSE]
      }
    }
    if (any(!vs$done)) {
      fb_idx <- out_idx[!vs$done]
      fb <- vapply(
        fb_idx,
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
        fb <- matrix(fb, nrow = 1L)
      }
      draws[, fb_idx] <- fb
    }
  }

  if (any(vec_done) && length(non_fc_p) > 0L) {
    vd_idx <- which(vec_done)
    for (j in non_fc_p) {
      draws[j, vd_idx] <- if (sd[j] == 0) {
        x0[j]
      } else {
        pmin(pmax(x_mat[j, vd_idx], opt$lower[j]), opt$upper[j])
      }
    }
  }
  draws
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

.rb_reduce_constraints <- function(g_mat, rhs, tol) {
  m <- nrow(g_mat)
  p <- ncol(g_mat)
  if (m <= 1L || m > 512L || as.numeric(m) * p > 262144) {
    return(list(g_mat = g_mat, rhs = rhs))
  }
  g_dense <- as.matrix(g_mat)
  row_norms <- sqrt(rowSums(g_dense^2))
  nz <- row_norms > 0
  if (!any(nz) || (any(!nz) && any(abs(rhs[!nz]) > 0.1 * tol))) {
    return(list(g_mat = g_mat, rhs = rhs))
  }
  nz_idx <- which(nz)
  if (length(nz_idx) <= 1L) {
    return(.rb_subset_rows(g_mat, rhs, nz_idx))
  }
  rn_nz <- row_norms[nz_idx]
  norm_rows <- (max(rn_nz) / min(rn_nz) > 1e6) ||
    (min(rn_nz) < 1e-6) ||
    (max(rn_nz) > 1e6)
  scale_vec <- if (norm_rows) rn_nz else rep(1, length(nz_idx))
  g_scaled <- g_dense[nz_idx, , drop = FALSE] / scale_vec
  q_res <- qr(t(g_scaled), tol = 1e-12)
  rk <- q_res$rank
  if (rk == 0L || rk >= length(nz_idx)) {
    return(.rb_subset_rows(g_mat, rhs, nz_idx))
  }
  keep_sub <- sort(q_res$pivot[seq_len(rk)])
  drop_sub <- setdiff(seq_along(nz_idx), keep_sub)
  g_keep_s <- g_scaled[keep_sub, , drop = FALSE]
  g_drop_s <- g_scaled[drop_sub, , drop = FALSE]
  coef_t <- tryCatch(
    solve(qr(t(g_keep_s), tol = 1e-12), t(g_drop_s)),
    error = .rb_return_null
  )
  if (is.null(coef_t) || any(!is.finite(coef_t))) {
    return(list(g_mat = g_mat, rhs = rhs))
  }
  if (max(abs(crossprod(coef_t, g_keep_s) - g_drop_s)) > 1e-12) {
    return(list(g_mat = g_mat, rhs = rhs))
  }
  keep_idx <- nz_idx[keep_sub]
  drop_idx <- nz_idx[drop_sub]
  rhs_keep_s <- rhs[keep_idx] / scale_vec[keep_sub]
  rhs_imp <- as.numeric(crossprod(coef_t, rhs_keep_s)) * scale_vec[drop_sub]
  rhs_scale <- max(
    1,
    abs(rhs[drop_idx]),
    as.numeric(crossprod(abs(coef_t), abs(rhs_keep_s))) * scale_vec[drop_sub]
  )
  rhs_tol <- max(0.1 * tol, 64 * .Machine$double.eps * rhs_scale)
  if (any(abs(rhs_imp - rhs[drop_idx]) > rhs_tol)) {
    return(list(g_mat = g_mat, rhs = rhs))
  }
  .rb_subset_rows(g_mat, rhs, keep_idx)
}

.rb_subset_rows <- function(g_mat, rhs, keep_idx) {
  if (length(keep_idx) == nrow(g_mat)) {
    return(list(g_mat = g_mat, rhs = rhs))
  }
  list(g_mat = g_mat[keep_idx, , drop = FALSE], rhs = rhs[keep_idx])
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
    if (m <= 512L) {
      sv <- tryCatch(svd(as.matrix(h_mat)), error = .rb_return_null)
      if (!is.null(sv) && length(sv$d) > 0L) {
        tol_sv <- max(sv$d, 0) * max(1, m) * 64 * .Machine$double.eps
        keep <- sv$d > tol_sv
        if (any(keep)) {
          u_k <- sv$u[, keep, drop = FALSE]
          v_k <- sv$v[, keep, drop = FALSE]
          sol_sv <- as.numeric(
            v_k %*% ((1 / sv$d[keep]) * crossprod(u_k, b))
          )
          b_norm <- sqrt(sum(b^2))
          res_sv <- sqrt(sum((as.numeric(h_mat %*% sol_sv) - b)^2))
          if (all(is.finite(sol_sv)) && res_sv <= 1e-10 * b_norm) {
            return(sol_sv)
          }
        }
      }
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
  newton_res2 <- sum((as.numeric(h_mat %*% step) + r)^2)
  if (
    !is.finite(slope) ||
      s_norm == 0 ||
      slope >= -1e-14 * r_norm * s_norm ||
      newton_res2 >= (1 - 1e-12) * r_norm^2 ||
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
  x <- pmin.int(pmax.int(z, lower), upper)
  if (any(fixed)) {
    x[fixed] <- x_fix[fixed]
  }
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
  proj0,
  x0,
  v,
  g_mat,
  rhs,
  lower,
  upper,
  fixed,
  x_fix
) {
  psi0 <- .rb_multi_dual_obj(proj0$x, x0, v, lambda, r)
  dir_deriv <- sum(r * step)
  r_max0 <- max(abs(r))
  r_ss0 <- sum(r^2)
  lr_scale0 <- sum(abs(lambda * r))
  n_scale <- max(64, length(x0))
  alpha <- 1
  c1 <- 1e-4

  for (k in seq_len(50L)) {
    lam_try <- lambda + alpha * step
    if (identical(lam_try, lambda)) {
      break
    }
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
    if (is.finite(psi_try)) {
      if (psi_try <= psi0 + c1 * alpha * dir_deriv) {
        return(list(
          lambda = lam_try,
          proj = proj_try,
          r = r_try,
          moved = TRUE
        ))
      }
      psi_scale <- max(
        1,
        abs(psi0),
        abs(psi_try),
        lr_scale0,
        sum(abs(lam_try * r_try))
      )
      round_tol <- n_scale * .Machine$double.eps * psi_scale
      if (
        psi_try <= psi0 + round_tol &&
          max(abs(r_try)) <= r_max0 &&
          sum(r_try^2) < 0.9 * r_ss0
      ) {
        return(list(
          lambda = lam_try,
          proj = proj_try,
          r = r_try,
          moved = TRUE
        ))
      }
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
  gv <- g_free %*% Matrix::Diagonal(x = v_f)
  b_mat <- as.matrix(gv)
  a_mat <- as.matrix(Matrix::tcrossprod(gv, g_free))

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
  v_post[free_idx] <- pmax.int(v_f - reduction, 0)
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

.rb_empty_cbs_output <- function(
  tbl,
  elem_cols,
  closure,
  mc_draws,
  mc_policy = "manual"
) {
  tbl$balance_discrepancy <- double()
  tbl$balance_residual <- double()
  tbl$balance_bound_active <- logical()
  tbl$balance_feasible <- logical()
  tbl$method_balance <- character()
  if (identical(mc_policy, "auto_bound_active")) {
    return(.rbt_cbs_empty_auto(tbl, elem_cols))
  }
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
  has_disc <- closure == "discrepancy"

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
    if (anyNA(rv)) {
      rv[is.na(rv)] <- 0
    }
    rv
  } else {
    rep(0, n_rows)
  }

  prep <- .rb_cbs_prep(x_mat, sd_mat, rhs_vec, schema, has_disc, opt)
  sol <- .rb_cbs_solve_vec(prep, schema, has_disc)
  if (any(sol$fallback)) {
    sol <- .rb_cbs_solve_fallback(sol, prep, schema, has_disc)
  }

  for (j in seq_len(p)) {
    tbl[[cols[j]]] <- sol$out_x[, j]
  }
  tbl$balance_discrepancy <- sol$disc
  tbl$balance_residual <- sol$res
  tbl$balance_bound_active <- sol$bound_active
  tbl$balance_feasible <- sol$feasible
  tbl$method_balance <- rep(paste0("stone_byron_", closure), n_rows)

  if (identical(opt$mc_policy, "auto_bound_active")) {
    return(.rbt_cbs_auto_uncertainty(tbl, prep, sol, schema, has_disc, opt))
  }

  if (opt$mc_draws > 0L) {
    mc_mat <- .rb_cbs_mc_mat(prep, sol$feasible, schema, has_disc, opt)
    for (j in seq_len(p)) {
      tbl[[paste0(cols[j], "_sd_mc")]] <- mc_mat[, j]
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

.rb_cbs_prep <- function(x_mat, sd_mat, rhs_vec, schema, has_disc, opt) {
  n_rows <- nrow(x_mat)
  g <- schema$g
  bounded <- is.finite(schema$lower)
  all_bounded <- all(bounded)

  any_na <- anyNA(x_mat)
  if (any_na) {
    pres_mat <- !is.na(x_mat)
    x_zero <- x_mat
    x_zero[!pres_mat] <- 0
    any_present <- rowSums(pres_mat) > 0L
  } else {
    pres_mat <- NULL
    x_zero <- x_mat
    any_present <- rep(TRUE, n_rows)
  }

  if (any(!is.finite(rhs_vec[any_present]))) {
    cli::cli_abort("{.arg rhs} must be a single finite numeric value.")
  }

  v_mat <- sd_mat * sd_mat
  if (any_na) {
    v_mat[!pres_mat] <- 0
  }

  all_free <- !any_na && (min(sd_mat) > 0)
  if (all_free) {
    any_fix <- FALSE
    fix_mat <- NULL
    free_mat <- NULL
    h_fix <- double(n_rows)
    x_free <- x_zero
    has_v_zero <- if (min(v_mat) > 0) {
      logical(n_rows)
    } else {
      rowSums(v_mat == 0) > 0L
    }
  } else {
    free_mat <- if (any_na) pres_mat & (sd_mat > 0) else sd_mat > 0
    fix_mat <- if (any_na) pres_mat & (sd_mat == 0) else sd_mat == 0
    any_fix <- any(fix_mat)
    if (any_fix) {
      x_fix_only <- x_zero
      x_fix_only[!fix_mat] <- 0
      h_fix <- rowSums(x_fix_only * rep(g, each = n_rows))
      x_free <- x_zero
      x_free[fix_mat] <- 0
    } else {
      h_fix <- double(n_rows)
      x_free <- x_zero
    }
    v_zero_m <- free_mat & (v_mat == 0)
    has_v_zero <- if (any(v_zero_m)) rowSums(v_zero_m) > 0L else logical(n_rows)
  }

  gx_free <- rowSums(x_free * rep(g, each = n_rows))

  has_neg <- if (all_bounded) {
    if (min(x_zero) >= 0) logical(n_rows) else rowSums(x_zero < 0) > 0L
  } else if (any(bounded)) {
    xb <- x_zero[, bounded, drop = FALSE]
    if (min(xb) >= 0) logical(n_rows) else rowSums(xb < 0) > 0L
  } else {
    logical(n_rows)
  }

  disc_sd <- NULL
  v_disc <- NULL
  if (has_disc) {
    sup_sum <- rowSums(x_zero[, schema$is_supply, drop = FALSE])
    scale_ref <- sup_sum
    need_abs <- sup_sum <= 0
    if (any(need_abs)) {
      na_idx <- which(need_abs)
      abs_sub <- rowSums(abs(x_zero[na_idx, , drop = FALSE]))
      scale_ref[na_idx] <- pmax(abs_sub, opt$sd_floor, 1e-6)
    }
    disc_sd <- opt$discrepancy_rel_sd * scale_ref
    v_disc <- disc_sd * disc_sd
  }

  fallback <- .rb_cbs_init_fallback(
    any_present = any_present,
    all_free = all_free,
    has_neg = has_neg,
    has_v_zero = has_v_zero,
    free_mat = free_mat,
    h_fix = h_fix,
    rhs_vec = rhs_vec,
    x_zero = x_zero,
    g = g,
    bounded = bounded,
    has_disc = has_disc
  )

  list(
    n_rows = n_rows,
    x_mat = x_mat,
    sd_mat = sd_mat,
    x_zero = x_zero,
    x_free = x_free,
    v_mat = v_mat,
    all_free = all_free,
    all_bounded = all_bounded,
    any_na = any_na,
    pres_mat = pres_mat,
    any_fix = any_fix,
    fix_mat = fix_mat,
    any_present = any_present,
    rhs_vec = rhs_vec,
    h_fix = h_fix,
    gx_free = gx_free,
    disc_sd = disc_sd,
    v_disc = v_disc,
    fallback = fallback
  )
}

.rb_cbs_init_fallback <- function(
  any_present,
  all_free,
  has_neg,
  has_v_zero,
  free_mat,
  h_fix,
  rhs_vec,
  x_zero,
  g,
  bounded,
  has_disc
) {
  fallback <- any_present & (has_neg | has_v_zero)
  if (has_disc || all_free) {
    return(fallback)
  }
  has_free <- rowSums(free_mat) > 0L
  fallback <- fallback | (any_present & !has_free)
  sup_or_unb <- (g > 0) | !bounded
  use_cols <- g < 0
  has_free_sup <- rowSums(free_mat[, sup_or_unb, drop = FALSE]) > 0L
  has_free_use <- rowSums(free_mat[, use_cols, drop = FALSE]) > 0L
  edge <- any_present & has_free & (!has_free_sup | !has_free_use)
  if (any(edge)) {
    ef <- which(edge)
    abs_ef <- rowSums(abs(x_zero[ef, , drop = FALSE]))
    ftol <- 1e-12 * pmax(1, abs(rhs_vec[ef]), abs_ef)
    bad_hi <- !has_free_sup[ef] & (rhs_vec[ef] > h_fix[ef] + ftol)
    bad_lo <- !has_free_use[ef] & (rhs_vec[ef] < h_fix[ef] - ftol)
    fallback[ef[bad_hi | bad_lo]] <- TRUE
  }
  fallback
}

.rb_cbs_preclamp_zeros <- function(
  x_act,
  v_act,
  rhs_diff,
  g,
  bounded,
  all_free
) {
  n_act <- length(rhs_diff)
  if (all(bounded) && min(x_act) > 0) {
    return(list(v_act = v_act, row_clamped = logical(n_act)))
  }
  row_clamped <- logical(n_act)
  neg_rhs <- rhs_diff < 0
  pos_rhs <- rhs_diff > 0
  for (j in seq_along(g)) {
    if (!bounded[[j]]) {
      next
    }
    gj <- g[[j]]
    if (gj == 0) {
      next
    }
    bad_rhs <- if (gj > 0) neg_rhs else pos_rhs
    if (!any(bad_rhs)) {
      next
    }
    cm_j <- bad_rhs & (x_act[, j] == 0)
    if (!all_free) {
      cm_j <- cm_j & (v_act[, j] > 0)
    }
    if (any(cm_j)) {
      v_act[cm_j, j] <- 0
      row_clamped[cm_j] <- TRUE
    }
  }
  list(v_act = v_act, row_clamped = row_clamped)
}

.rb_cbs_solve_vec <- function(prep, schema, has_disc) {
  n_rows <- prep$n_rows
  g <- schema$g
  bounded <- is.finite(schema$lower)
  all_bounded <- prep$all_bounded

  sol <- list(
    out_x = prep$x_mat,
    disc = rep(0, n_rows),
    res = double(n_rows),
    bound_active = logical(n_rows),
    feasible = logical(n_rows),
    fallback = prep$fallback
  )

  all_na <- !prep$any_present
  if (any(all_na)) {
    sol$disc[all_na] <- NA_real_
    sol$res[all_na] <- NA_real_
  }

  fast_idx <- which(prep$any_present & !prep$fallback)
  if (length(fast_idx) == 0L) {
    return(sol)
  }

  if (length(fast_idx) == n_rows) {
    st <- list(
      act = fast_idx,
      x_act = prep$x_free,
      v_act = prep$v_mat,
      rhs_act = prep$rhs_vec,
      h_fix_act = prep$h_fix,
      gx_free_act = prep$gx_free,
      v_disc_act = prep$v_disc,
      row_clamped = logical(n_rows)
    )
  } else {
    st <- list(
      act = fast_idx,
      x_act = prep$x_free[fast_idx, , drop = FALSE],
      v_act = prep$v_mat[fast_idx, , drop = FALSE],
      rhs_act = prep$rhs_vec[fast_idx],
      h_fix_act = prep$h_fix[fast_idx],
      gx_free_act = prep$gx_free[fast_idx],
      v_disc_act = if (has_disc) prep$v_disc[fast_idx] else NULL,
      row_clamped = logical(length(fast_idx))
    )
  }

  rhs_diff0 <- st$rhs_act - st$h_fix_act - st$gx_free_act
  pre <- .rb_cbs_preclamp_zeros(
    st$x_act,
    st$v_act,
    rhs_diff0,
    g,
    bounded,
    prep$all_free
  )
  st$v_act <- pre$v_act
  st$row_clamped <- pre$row_clamped
  first_iter <- TRUE

  while (length(st$act) > 0L) {
    n_act <- length(st$act)
    g_act <- rep(g, each = n_act)
    denom <- if (has_disc) {
      rowSums(cbind(st$v_act, st$v_disc_act))
    } else {
      rowSums(st$v_act)
    }
    gx_cur <- if (first_iter) st$gx_free_act else rowSums(st$x_act * g_act)
    first_iter <- FALSE

    lam <- (st$rhs_act - st$h_fix_act - gx_cur) / denom
    bad <- !(denom > 0) | !is.finite(lam)
    disc_cand <- if (has_disc) -lam * st$v_disc_act else NULL
    if (has_disc && !all(is.finite(range(disc_cand)))) {
      bad <- bad | !is.finite(disc_cand)
    }

    x_cand <- st$x_act + (lam * g_act) * st$v_act
    rng_xc <- range(x_cand)
    if (!all(is.finite(rng_xc))) {
      bad <- bad | (rowSums(!is.finite(x_cand)) > 0L)
    }
    any_bad <- any(bad)

    if (all_bounded) {
      if (!any_bad && rng_xc[1L] >= 0) {
        viol_b <- NULL
        row_viol <- logical(n_act)
      } else {
        viol_b <- if (any_bad) !bad & (x_cand < 0) else x_cand < 0
        row_viol <- rowSums(viol_b) > 0L
      }
    } else if (any(bounded)) {
      xc_b <- x_cand[, bounded, drop = FALSE]
      viol_b <- if (any_bad) !bad & (xc_b < 0) else xc_b < 0
      row_viol <- rowSums(viol_b) > 0L
    } else {
      viol_b <- NULL
      row_viol <- logical(n_act)
    }

    if (any_bad) {
      sol$fallback[st$act[bad]] <- TRUE
    }

    done <- if (any_bad) !bad & !row_viol else !row_viol
    if (any(done)) {
      sol <- .rb_cbs_commit_rows(
        sol = sol,
        st = st,
        done = done,
        x_cand = x_cand,
        disc_cand = disc_cand,
        prep = prep,
        g = g,
        g_act = g_act,
        has_disc = has_disc
      )
    }

    keep <- if (any_bad) !bad & row_viol else row_viol
    if (!any(keep)) {
      break
    }
    st <- .rb_cbs_subset_state(st, keep, viol_b, bounded, all_bounded, has_disc)
  }

  sol
}

.rb_cbs_commit_rows <- function(
  sol,
  st,
  done,
  x_cand,
  disc_cand,
  prep,
  g,
  g_act,
  has_disc
) {
  n_act <- length(st$act)
  idx_done <- which(done)
  full_batch <- length(idx_done) == n_act
  orig_done <- if (full_batch) st$act else st$act[idx_done]
  full_table <- full_batch && (n_act == prep$n_rows)

  val_d <- if (full_batch) x_cand else x_cand[idx_done, , drop = FALSE]
  if (prep$any_fix) {
    fix_d <- if (full_table) {
      prep$fix_mat
    } else {
      prep$fix_mat[orig_done, , drop = FALSE]
    }
    if (any(fix_d)) {
      x0_d <- if (full_table) {
        prep$x_zero
      } else {
        prep$x_zero[orig_done, , drop = FALSE]
      }
      val_d[fix_d] <- x0_d[fix_d]
    }
  }

  g_d <- if (full_batch) g_act else rep(g, each = length(orig_done))
  sum_gv <- rowSums(val_d * g_d)

  if (prep$any_na) {
    na_d <- if (full_table) {
      !prep$pres_mat
    } else {
      !prep$pres_mat[orig_done, , drop = FALSE]
    }
    if (any(na_d)) {
      val_d[na_d] <- NA_real_
    }
  }

  rhs_d <- if (full_batch) st$rhs_act else st$rhs_act[idx_done]
  clamped_d <- if (full_batch) st$row_clamped else st$row_clamped[idx_done]
  if (has_disc) {
    disc_d <- if (full_batch) disc_cand else disc_cand[idx_done]
    res_d <- sum_gv - disc_d - rhs_d
  } else {
    disc_d <- NULL
    res_d <- sum_gv - rhs_d
  }

  if (full_table) {
    sol$out_x <- val_d
    if (has_disc) {
      sol$disc <- disc_d
    }
    sol$res <- res_d
    sol$bound_active <- clamped_d
    sol$feasible <- rep(TRUE, prep$n_rows)
  } else {
    sol$out_x[orig_done, ] <- val_d
    if (has_disc) {
      sol$disc[orig_done] <- disc_d
    }
    sol$res[orig_done] <- res_d
    sol$bound_active[orig_done] <- clamped_d
    sol$feasible[orig_done] <- TRUE
  }
  sol
}

.rb_cbs_subset_state <- function(
  st,
  keep,
  viol_b,
  bounded,
  all_bounded,
  has_disc
) {
  k_idx <- which(keep)
  x_next <- st$x_act[k_idx, , drop = FALSE]
  v_next <- st$v_act[k_idx, , drop = FALSE]
  vk <- viol_b[k_idx, , drop = FALSE]
  if (all_bounded) {
    x_next[vk] <- 0
    v_next[vk] <- 0
  } else if (any(bounded)) {
    xb <- x_next[, bounded, drop = FALSE]
    vb <- v_next[, bounded, drop = FALSE]
    xb[vk] <- 0
    vb[vk] <- 0
    x_next[, bounded] <- xb
    v_next[, bounded] <- vb
  }
  list(
    act = st$act[k_idx],
    x_act = x_next,
    v_act = v_next,
    rhs_act = st$rhs_act[k_idx],
    h_fix_act = st$h_fix_act[k_idx],
    gx_free_act = NULL,
    v_disc_act = if (has_disc) st$v_disc_act[k_idx] else NULL,
    row_clamped = rep(TRUE, length(k_idx))
  )
}

.rb_cbs_solve_fallback <- function(sol, prep, schema, has_disc) {
  fb_idx <- which(sol$fallback)
  for (i in fb_idx) {
    x_row <- prep$x_mat[i, ]
    sd_row <- prep$sd_mat[i, ]
    pres <- !is.na(x_row)
    opt_row <- list(
      lower = schema$lower[pres],
      upper = rep(Inf, sum(pres)),
      discrepancy_sd = if (has_disc) prep$disc_sd[i] else NULL
    )
    core <- .rb_solve_block_aug(
      x0 = x_row[pres],
      sd = sd_row[pres],
      g = schema$g[pres],
      rhs = prep$rhs_vec[i],
      opt = opt_row
    )
    x_row[pres] <- core$value
    sol$out_x[i, ] <- x_row
    sol$disc[i] <- core$discrepancy
    sol$res[i] <- core$residual
    sol$bound_active[i] <- any(core$bound_active)
    sol$feasible[i] <- core$feasible
  }
  sol
}

.rb_cbs_mc_mat <- function(prep, feasible, schema, has_disc, opt) {
  n_rows <- length(feasible)
  p <- length(schema$cols)
  mc_mat <- matrix(NA_real_, nrow = n_rows, ncol = p)
  feas_idx <- which(feasible)
  for (i in feas_idx) {
    x_row <- prep$x_mat[i, ]
    sd_row <- prep$sd_mat[i, ]
    pres <- !is.na(x_row)
    opt_row <- list(
      lower = schema$lower[pres],
      upper = rep(Inf, sum(pres)),
      discrepancy_sd = if (has_disc) prep$disc_sd[i] else NULL,
      mc_draws = opt$mc_draws,
      seed = NULL
    )
    mc <- .rb_block_mc_run(
      x0 = x_row[pres],
      sd = sd_row[pres],
      g = schema$g[pres],
      rhs = prep$rhs_vec[i],
      opt = opt_row
    )
    mc_mat[i, pres] <- mc$sd_mc
  }
  mc_mat
}
