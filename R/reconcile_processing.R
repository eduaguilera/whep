#' Reconcile coupled commodity processing chains with bounded outer iterations
#'
#' @description
#' Solves joint supply-use and processing-coefficient reconciliation across
#' coupled primary-to-derived commodity chains (decision `J10` in `whep#1773`).
#' Primary commodity processing use feeds derived commodity production via
#' extraction coefficients in `coef_tbl`, creating a bilinear coupling when
#' coefficients carry uncertainty or an active-set coupled system when
#' coefficients are fixed.
#'
#' For each `(year, polity)` connected processing chain, the solver runs
#' bounded outer fixed-point iterations alternating between:
#' 1. An active-set Schur-reduced Stone-Byron coupling update via
#'    [reconcile_balance_multi()] (with linearized sequential quadratic
#'    programming when extraction coefficients have positive prior standard
#'    deviation `coef_sd`), damped with backtracking if needed.
#' 2. An inner fixed-target Stone-Byron supply-use balance solve via
#'    [reconcile_balance_block()] (with frozen prior element and discrepancy
#'    standard deviations matching [reconcile_cbs_balances()]) on primary and
#'    derived items so every row satisfies its supply-use accounting identity
#'    and non-negativity bounds.
#'
#' When any chain does not satisfy relative coupling tolerance `outer_tol` and
#' step stationarity within `max_outer_iter`, the explicit `non_convergence`
#' policy governs the outcome:
#' - `"discrepancy"`: retain the best feasible iterate, book the remaining
#'   coupling residual in `processing_discrepancy`, and stamp
#'   `converged = FALSE` and `method_reconcile = "bilinear_discrepancy"`.
#' - `"abort"`: abort loudly with class `"whep_j10_non_convergence"`.
#' - `"legacy_fallback"`: revert unconverged chains explicitly to the
#'   single-pass fixed-coefficient [reconcile_cbs_balances()] solution with
#'   `converged = FALSE`, `method_reconcile = "legacy_fallback"`, and a
#'   visible warning of class `"whep_j10_legacy_fallback"`.
#'
#' Existing CBS pipeline defaults remain unchanged (Policy 18); this function
#' is strictly opt-in.
#'
#' @param cbs_tbl Wide commodity balance sheet tibble containing
#'   `item_cbs_code`, at least one recognized supply column, and at least one
#'   recognized use column (matching [reconcile_cbs_balances()]). Optional
#'   `year` and territorial key (`polity_code`, `reporting_polity_code`, or
#'   `area_code`) scope chains strictly within each `(year, polity)` slice.
#' @param coef_tbl Processing coefficient tibble linking primary items
#'   (`item_cbs_code_to_process`) to derived items (`item_cbs_code_processed`)
#'   with non-negative extraction rates in `conversion_factor`,
#'   `final_conversion_factor`, or `extraction_rate`. Optional columns
#'   `coef_sd`, `coef_lower`, and `coef_upper` control bilinear coefficient
#'   adjustment; optional `year` and territorial key columns match edges to
#'   specific slices.
#' @param max_outer_iter Positive integer maximum number of outer coupling
#'   iterations per chain. Defaults to `10L`.
#' @param outer_tol Positive finite numeric relative convergence tolerance on
#'   coupling residual and iterate step size. Defaults to `1e-4`.
#' @param non_convergence Character scalar policy when outer iterations do not
#'   converge within `max_outer_iter`: `"discrepancy"`, `"abort"`, or
#'   `"legacy_fallback"`.
#' @param closure Supply-use reconciliation closure forwarded to
#'   [reconcile_cbs_balances()]: `"discrepancy"` (default) or `"exact"`.
#' @param ... Optional named arguments:
#'   - `sd_rel`: Named numeric vector of relative prior standard deviations
#'     forwarded to [reconcile_cbs_balances()].
#'   - `options`: Named list of options forwarded to
#'     [reconcile_cbs_balances()] (`discrepancy_rel_sd`, `sd_floor`,
#'     `mc_draws`, `seed`).
#'   - `damping`: Numeric relaxation factor in `(0, 1]` for outer updates
#'     (default `1`).
#'   - `coef_sd_rel`: Non-negative numeric default relative standard deviation
#'     for extraction coefficients lacking an explicit `coef_sd` column
#'     (default `0`, keeping coefficients fixed).
#'
#' @return A tibble matching `cbs_tbl` with reconciled CBS element columns,
#'   the balance diagnostics from [reconcile_cbs_balances()], and processing
#'   reconciliation columns `processing_chain_id`, `processing_iter`,
#'   `processing_discrepancy`, `converged`, and `method_reconcile`
#'   (`"bilinear_converged"`, `"bilinear_discrepancy"`, or
#'   `"legacy_fallback"`). Carries attribute `"reconciled_coefs"` containing
#'   the active edges with initial and final extraction coefficients.
#'
#' @export
#'
#' @examples
#' cbs_ex <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~production, ~food, ~processing,
#'   2010L, "ESP-1800-2025", 2511L,          1000,        200,   800,
#'   2010L, "ESP-1800-2025", 2512L,           500,        500,     0
#' )
#' coef_ex <- tibble::tibble(
#'   item_cbs_code_to_process = 2511L,
#'   item_cbs_code_processed = 2512L,
#'   conversion_factor = 0.78
#' )
#' rec <- reconcile_processing_chain(cbs_ex, coef_ex, closure = "exact")
#' rec[, c(
#'   "item_cbs_code", "production", "processing",
#'   "processing_discrepancy", "converged", "method_reconcile"
#' )]
reconcile_processing_chain <- function(
  cbs_tbl,
  coef_tbl,
  max_outer_iter = 10L,
  outer_tol = 1e-4,
  non_convergence = c("discrepancy", "abort", "legacy_fallback"),
  closure = c("discrepancy", "exact"),
  ...
) {
  non_convergence <- rlang::arg_match(non_convergence)
  closure <- rlang::arg_match(closure)
  max_iter <- .rpj_validate_max_iter(max_outer_iter)
  tol <- .rpj_validate_tol(outer_tol)
  ctl <- .rpj_parse_dots(list(...))

  tbl <- .rpj_validate_cbs(cbs_tbl)
  schema <- .rpj_cbs_schema(names(tbl))
  geo_col <- .rpj_geo_col(names(tbl))
  coef_norm <- .rpj_validate_coefs(coef_tbl, ctl$coef_sd_rel, geo_col)

  if (nrow(tbl) == 0L) {
    return(whep_carry_access(
      .rpj_empty_output(tbl, schema, closure, ctl$mc_draws),
      cbs_tbl,
      coef_tbl
    ))
  }

  .rpj_check_unique_keys(tbl, geo_col)
  core <- .tlcp_rpj_solve_core(
    tbl = tbl,
    coef_norm = coef_norm,
    schema = schema,
    geo_col = geo_col,
    closure = closure,
    max_iter = max_iter,
    tol = tol,
    ctl = ctl
  )

  out <- .rpj_apply_policy(
    tbl = tbl,
    base_bal = core$base_bal,
    solved = core$solved,
    non_convergence = non_convergence,
    closure = closure,
    max_iter = max_iter,
    tol = tol,
    schema = schema,
    ctl = ctl
  )
  whep_carry_access(out, cbs_tbl, coef_tbl)
}

#' Diagnose bilinear processing reconciliation and convergence policies
#'
#' @description
#' Runs [reconcile_processing_chain()] under both `"discrepancy"` and
#' `"legacy_fallback"` non-convergence policies and compares them against the
#' uncoupled fixed-coefficient [reconcile_cbs_balances()] baseline (decision
#' `J10` in `whep#1773`). Reports convergence rates, iteration counts,
#' primary-versus-derived coupling discrepancies before and after outer
#' iterations, and row-level policy differences.
#'
#' @inheritParams reconcile_processing_chain
#'
#' @return A list of class `"whep_processing_reconcile_diag"` with four
#'   tibbles:
#'   - `summary`: One-row dataset summary covering chain counts, convergence
#'     rate, iteration statistics, coupling discrepancies before and after,
#'     and maximum policy divergence.
#'   - `by_policy`: Two-row comparison across `"discrepancy"` and
#'     `"legacy_fallback"` policies.
#'   - `by_chain`: Per-chain convergence, iteration count, before/after
#'     discrepancies, and policy divergence.
#'   - `policy_diff`: Row-level element and discrepancy differences wherever
#'     `"discrepancy"` and `"legacy_fallback"` diverge.
#'
#' @export
#'
#' @examples
#' cbs_ex <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~production, ~food, ~processing,
#'   2010L, "ESP-1800-2025", 2511L,          1000,        200,   800,
#'   2010L, "ESP-1800-2025", 2512L,           500,        500,     0
#' )
#' coef_ex <- tibble::tibble(
#'   item_cbs_code_to_process = 2511L,
#'   item_cbs_code_processed = 2512L,
#'   conversion_factor = 0.78
#' )
#' diag <- diagnose_processing_reconcile(cbs_ex, coef_ex, closure = "exact")
#' diag$summary
#' diag$by_policy
diagnose_processing_reconcile <- function(
  cbs_tbl,
  coef_tbl,
  max_outer_iter = 10L,
  outer_tol = 1e-4,
  closure = c("discrepancy", "exact"),
  ...
) {
  closure <- rlang::arg_match(closure)
  max_iter <- .rpj_validate_max_iter(max_outer_iter)
  tol <- .rpj_validate_tol(outer_tol)
  dots <- list(...)
  ctl <- .rpj_parse_dots(dots)

  tbl <- .rpj_validate_cbs(cbs_tbl)
  schema <- .rpj_cbs_schema(names(tbl))
  geo_col <- .rpj_geo_col(names(tbl))
  coef_norm <- .rpj_validate_coefs(coef_tbl, ctl$coef_sd_rel, geo_col)

  if (nrow(tbl) == 0L) {
    empty_diag <- .rpj_diag_empty(closure, max_iter, tol)
    return(structure(
      lapply(empty_diag, whep_carry_access, cbs_tbl, coef_tbl),
      class = "whep_processing_reconcile_diag"
    ))
  }
  .rpj_check_unique_keys(tbl, geo_col)

  # Solve coupled chains once; `"discrepancy"` and `"legacy_fallback"` differ
  # only in post-solve policy application on unconverged chains.
  core <- .tlcp_rpj_solve_core(
    tbl = tbl,
    coef_norm = coef_norm,
    schema = schema,
    geo_col = geo_col,
    closure = closure,
    max_iter = max_iter,
    tol = tol,
    ctl = ctl
  )
  base_bal <- core$base_bal
  solved <- core$solved

  disc_res <- .rpj_apply_policy(
    tbl = tbl,
    base_bal = base_bal,
    solved = solved,
    non_convergence = "discrepancy",
    closure = closure,
    max_iter = max_iter,
    tol = tol,
    schema = schema,
    ctl = ctl
  )

  leg_env <- new.env(parent = emptyenv())
  leg_env$warned <- FALSE
  leg_res <- withCallingHandlers(
    .rpj_apply_policy(
      tbl = tbl,
      base_bal = base_bal,
      solved = solved,
      non_convergence = "legacy_fallback",
      closure = closure,
      max_iter = max_iter,
      tol = tol,
      schema = schema,
      ctl = ctl
    ),
    whep_j10_legacy_fallback = function(w) {
      leg_env$warned <- TRUE
      invokeRestart("muffleWarning")
    }
  )

  base_disc <- solved$base_row_disc

  by_chain <- .rpj_diag_by_chain(
    base_bal = base_bal,
    base_disc = base_disc,
    disc_res = disc_res,
    leg_res = leg_res,
    schema = schema,
    geo_col = geo_col
  )

  by_policy <- dplyr::bind_rows(
    .rpj_diag_policy_row("discrepancy", disc_res, base_bal, schema, by_chain),
    .rpj_diag_policy_row(
      "legacy_fallback",
      leg_res,
      base_bal,
      schema,
      by_chain
    )
  )

  policy_diff <- .rpj_diag_policy_diff(
    base_disc = base_disc,
    disc_res = disc_res,
    leg_res = leg_res,
    schema = schema,
    geo_col = geo_col
  )

  summary_tbl <- .rpj_diag_summary(
    n_rows = nrow(tbl),
    base_disc = base_disc,
    by_chain = by_chain,
    by_policy = by_policy,
    policy_diff = policy_diff,
    closure = closure,
    max_iter = max_iter,
    tol = tol,
    legacy_warned = leg_env$warned
  )

  structure(
    list(
      summary = whep_carry_access(summary_tbl, cbs_tbl, coef_tbl),
      by_policy = whep_carry_access(by_policy, cbs_tbl, coef_tbl),
      by_chain = whep_carry_access(by_chain, cbs_tbl, coef_tbl),
      policy_diff = whep_carry_access(policy_diff, cbs_tbl, coef_tbl)
    ),
    class = "whep_processing_reconcile_diag"
  )
}

.tlcp_rpj_solve_core <- function(
  tbl,
  coef_norm,
  schema,
  geo_col,
  closure,
  max_iter,
  tol,
  ctl
) {
  sd_rel_vec <- .rpj_resolve_sd_rel(ctl$sd_rel)
  prior <- .rpj_freeze_prior_sd(tbl, schema, sd_rel_vec, ctl$sd_floor)
  base_bal <- reconcile_cbs_balances(
    tbl,
    closure = closure,
    sd_rel = ctl$sd_rel,
    options = ctl$inner_opt_no_mc
  )
  slices <- .rpj_slice_indices(tbl, geo_col)
  solved <- .rpj_solve_all_slices(
    tbl = tbl,
    base_bal = base_bal,
    prior = prior,
    coef_norm = coef_norm,
    slices = slices,
    schema = schema,
    geo_col = geo_col,
    closure = closure,
    max_iter = max_iter,
    tol = tol,
    ctl = ctl
  )
  list(base_bal = base_bal, solved = solved)
}

# -- Boundary validation helpers -----------------------------------------------

.rpj_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    return(tibble::as_tibble(as.data.frame(x)))
  }
  tibble::as_tibble(x)
}

.rpj_validate_max_iter <- function(max_outer_iter) {
  if (
    !is.numeric(max_outer_iter) ||
      length(max_outer_iter) != 1L ||
      !is.finite(max_outer_iter) ||
      max_outer_iter < 1 ||
      max_outer_iter != floor(max_outer_iter)
  ) {
    cli::cli_abort(
      "{.arg max_outer_iter} must be a single positive integer."
    )
  }
  as.integer(max_outer_iter)
}

.rpj_validate_tol <- function(outer_tol) {
  if (
    !is.numeric(outer_tol) ||
      length(outer_tol) != 1L ||
      !is.finite(outer_tol) ||
      outer_tol <= 0
  ) {
    cli::cli_abort(
      "{.arg outer_tol} must be a single positive finite number."
    )
  }
  as.numeric(outer_tol)
}

.rpj_parse_dots <- function(dots) {
  allowed <- c("sd_rel", "options", "damping", "coef_sd_rel")
  if (length(dots) > 0L) {
    nms <- names(dots)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort("All optional arguments in {.arg ...} must be named.")
    }
    unknown <- setdiff(nms, allowed)
    if (length(unknown) > 0L) {
      cli::cli_abort(
        "{cli::qty(unknown)}Unknown argument{?s} in {.arg ...}: {.val {unknown}}."
      )
    }
  }

  damping <- if (is.null(dots$damping)) 1 else dots$damping
  if (
    !is.numeric(damping) ||
      length(damping) != 1L ||
      !is.finite(damping) ||
      damping <= 0 ||
      damping > 1
  ) {
    cli::cli_abort("{.arg damping} must be a single finite number in (0, 1].")
  }

  coef_sd_rel <- if (is.null(dots$coef_sd_rel)) 0 else dots$coef_sd_rel
  if (
    !is.numeric(coef_sd_rel) ||
      length(coef_sd_rel) != 1L ||
      !is.finite(coef_sd_rel) ||
      coef_sd_rel < 0
  ) {
    cli::cli_abort(
      "{.arg coef_sd_rel} must be a single non-negative finite number."
    )
  }

  opt_raw <- if (is.null(dots$options)) list() else dots$options
  if (!is.list(opt_raw)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  opt_defaults <- list(
    discrepancy_rel_sd = 0.05,
    sd_floor = 1e-3,
    mc_draws = 0L,
    seed = NULL
  )
  if (length(opt_raw) > 0L) {
    onms <- names(opt_raw)
    if (is.null(onms) || any(!nzchar(onms))) {
      cli::cli_abort("All entries in {.arg options} must be named.")
    }
    bad_opt <- setdiff(onms, names(opt_defaults))
    if (length(bad_opt) > 0L) {
      cli::cli_abort(
        "{cli::qty(bad_opt)}Unknown option{?s} in {.arg options}: {.val {bad_opt}}."
      )
    }
  }
  opt <- utils::modifyList(opt_defaults, opt_raw, keep.null = TRUE)
  if (
    !is.numeric(opt$discrepancy_rel_sd) ||
      length(opt$discrepancy_rel_sd) != 1L ||
      !is.finite(opt$discrepancy_rel_sd) ||
      opt$discrepancy_rel_sd <= 0
  ) {
    cli::cli_abort(
      "{.arg options$discrepancy_rel_sd} must be a positive finite number."
    )
  }
  if (
    !is.numeric(opt$sd_floor) ||
      length(opt$sd_floor) != 1L ||
      !is.finite(opt$sd_floor) ||
      opt$sd_floor < 0
  ) {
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
  opt$mc_draws <- as.integer(mc)

  inner_opt_no_mc <- list(
    discrepancy_rel_sd = as.numeric(opt$discrepancy_rel_sd),
    sd_floor = as.numeric(opt$sd_floor),
    mc_draws = 0L,
    seed = NULL
  )

  list(
    sd_rel = dots$sd_rel,
    options = opt,
    inner_opt_no_mc = inner_opt_no_mc,
    discrepancy_rel_sd = as.numeric(opt$discrepancy_rel_sd),
    sd_floor = as.numeric(opt$sd_floor),
    mc_draws = opt$mc_draws,
    damping = as.numeric(damping),
    coef_sd_rel = as.numeric(coef_sd_rel)
  )
}

.rpj_validate_cbs <- function(cbs_tbl) {
  if (!is.data.frame(cbs_tbl)) {
    cli::cli_abort("{.arg cbs_tbl} must be a data frame or tibble.")
  }
  tbl <- .rpj_as_tibble(cbs_tbl)
  if (!rlang::has_name(tbl, "item_cbs_code")) {
    cli::cli_abort("{.arg cbs_tbl} must contain column {.field item_cbs_code}.")
  }
  if (nrow(tbl) > 0L && anyNA(tbl[["item_cbs_code"]])) {
    cli::cli_abort(
      "Column {.field item_cbs_code} in {.arg cbs_tbl} must not contain NA."
    )
  }
  tbl
}

.rpj_geo_col <- function(col_names) {
  candidates <- c("polity_code", "reporting_polity_code", "area_code")
  hits <- intersect(candidates, col_names)
  if (length(hits) == 0L) NULL else hits[[1L]]
}

.rpj_cbs_schema <- function(col_names) {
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
  has_split <- any(c("stock_withdrawal", "stock_addition") %in% col_names)
  use_sv <- ("stock_variation" %in% col_names) && !has_split

  cols <- c(supply_cols, use_cols, if (use_sv) "stock_variation")
  g <- c(
    rep(1, length(supply_cols)),
    rep(-1, length(use_cols)),
    if (use_sv) -1
  )
  lower <- c(
    rep(0, length(supply_cols) + length(use_cols)),
    if (use_sv) -Inf
  )
  is_supply <- c(
    rep(TRUE, length(supply_cols)),
    rep(FALSE, length(use_cols) + if (use_sv) 1L else 0L)
  )

  if (length(cols) < 2L || !any(g > 0) || !any(g < 0)) {
    cli::cli_abort(
      "{.arg cbs_tbl} must contain at least one supply column and one use column."
    )
  }

  proc_col <- if ("processing" %in% cols) {
    "processing"
  } else if ("processing_primary" %in% cols) {
    "processing_primary"
  } else {
    NULL
  }

  list(
    cols = cols,
    g = g,
    lower = lower,
    is_supply = is_supply,
    proc_col = proc_col,
    prod_col = if ("production" %in% cols) "production" else NULL
  )
}

.rpj_default_sd_rel <- function() {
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

.rpj_resolve_sd_rel <- function(sd_rel) {
  defaults <- .rpj_default_sd_rel()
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

.rpj_validate_coefs <- function(coef_tbl, coef_sd_rel, geo_col) {
  if (!is.data.frame(coef_tbl)) {
    cli::cli_abort("{.arg coef_tbl} must be a data frame or tibble.")
  }
  ct <- .rpj_as_tibble(coef_tbl)
  req_pair <- c("item_cbs_code_to_process", "item_cbs_code_processed")
  missing_req <- setdiff(req_pair, names(ct))
  if (length(missing_req) > 0L) {
    cli::cli_abort(
      "{.arg coef_tbl} is missing required column{?s}: {.field {missing_req}}."
    )
  }

  rate_candidates <- c(
    "conversion_factor",
    "final_conversion_factor",
    "extraction_rate"
  )
  rate_hits <- intersect(rate_candidates, names(ct))
  if (length(rate_hits) == 0L) {
    cli::cli_abort(
      "{.arg coef_tbl} must contain {.field conversion_factor}, {.field final_conversion_factor}, or {.field extraction_rate}."
    )
  }
  rate_col <- rate_hits[[1L]]

  n_e <- nrow(ct)
  if (n_e == 0L) {
    return(tibble::tibble(
      item_cbs_code_to_process = ct[["item_cbs_code_to_process"]],
      item_cbs_code_processed = ct[["item_cbs_code_processed"]],
      conversion_factor = double(),
      coef_sd = double(),
      coef_lower = double(),
      coef_upper = double()
    ))
  }

  prim <- ct[["item_cbs_code_to_process"]]
  der <- ct[["item_cbs_code_processed"]]
  if (anyNA(prim) || anyNA(der)) {
    cli::cli_abort(
      "Item code columns in {.arg coef_tbl} must not contain NA."
    )
  }
  if (any(as.character(prim) == as.character(der))) {
    cli::cli_abort(
      "{.arg coef_tbl} must not contain self-loop edges where primary equals derived item."
    )
  }

  k_val <- as.numeric(ct[[rate_col]])
  if (!is.numeric(ct[[rate_col]]) || any(!is.finite(k_val)) || any(k_val < 0)) {
    cli::cli_abort(
      "Column {.field {rate_col}} in {.arg coef_tbl} must be finite non-negative numeric."
    )
  }

  k_sd <- if (rlang::has_name(ct, "coef_sd")) {
    raw_sd <- as.numeric(ct[["coef_sd"]])
    bad_sd <- !is.na(raw_sd) & (!is.finite(raw_sd) | raw_sd < 0)
    if (!is.numeric(ct[["coef_sd"]]) || any(bad_sd)) {
      cli::cli_abort(
        "Column {.field coef_sd} in {.arg coef_tbl} must be non-negative finite numeric."
      )
    }
    ifelse(is.na(raw_sd), abs(k_val) * coef_sd_rel, raw_sd)
  } else {
    abs(k_val) * coef_sd_rel
  }

  k_lo <- if (rlang::has_name(ct, "coef_lower")) {
    lo <- as.numeric(ct[["coef_lower"]])
    if (!is.numeric(ct[["coef_lower"]]) || any(!is.finite(lo)) || any(lo < 0)) {
      cli::cli_abort(
        "Column {.field coef_lower} in {.arg coef_tbl} must be non-negative finite numeric."
      )
    }
    lo
  } else {
    rep(0, n_e)
  }

  k_hi <- if (rlang::has_name(ct, "coef_upper")) {
    hi <- as.numeric(ct[["coef_upper"]])
    if (!is.numeric(ct[["coef_upper"]]) || any(is.na(hi)) || any(hi < k_lo)) {
      cli::cli_abort(
        "Column {.field coef_upper} in {.arg coef_tbl} must be >= {.field coef_lower}."
      )
    }
    hi
  } else {
    rep(Inf, n_e)
  }

  if (any(k_val < k_lo | k_val > k_hi)) {
    cli::cli_abort(
      "Extraction rates in {.arg coef_tbl} must lie within [{.field coef_lower}, {.field coef_upper}]."
    )
  }

  out <- tibble::tibble(
    item_cbs_code_to_process = prim,
    item_cbs_code_processed = der,
    conversion_factor = k_val,
    coef_sd = k_sd,
    coef_lower = k_lo,
    coef_upper = k_hi
  )
  if (rlang::has_name(ct, "year")) {
    out[["year"]] <- ct[["year"]]
  }
  if (!is.null(geo_col) && rlang::has_name(ct, geo_col)) {
    out[[geo_col]] <- ct[[geo_col]]
  }

  dup_cols <- intersect(
    c("year", geo_col, "item_cbs_code_to_process", "item_cbs_code_processed"),
    names(out)
  )
  dup_key <- .rpj_row_key(out, dup_cols)
  if (anyDuplicated(dup_key) > 0L) {
    cli::cli_abort(
      "{.arg coef_tbl} contains duplicate processing edges for the same scope."
    )
  }
  out
}

.rpj_row_key <- function(df, cols) {
  if (length(cols) == 0L) {
    return(rep("ALL", nrow(df)))
  }
  parts <- lapply(cols, function(cl) as.character(df[[cl]]))
  do.call(paste, c(parts, sep = "\r"))
}

.rpj_check_unique_keys <- function(tbl, geo_col) {
  key_cols <- c(
    if (rlang::has_name(tbl, "year")) "year",
    geo_col,
    "item_cbs_code"
  )
  if (vctrs::vec_duplicate_any(tbl[key_cols])) {
    cli::cli_abort(
      "{.arg cbs_tbl} contains duplicate rows for key {.field {key_cols}}."
    )
  }
  invisible(NULL)
}

# -- Prior SD freezing & slice partitioning ------------------------------------

.rpj_freeze_prior_sd <- function(tbl, schema, sd_rel_vec, sd_floor) {
  cols <- schema$cols
  x_mat <- do.call(cbind, lapply(cols, function(cl) as.numeric(tbl[[cl]])))
  colnames(x_mat) <- cols

  sd_mat <- do.call(
    cbind,
    lapply(cols, function(cl) {
      vals <- as.numeric(tbl[[cl]])
      rel <- unname(sd_rel_vec[[cl]])
      derived <- pmax(abs(vals) * rel, sd_floor)
      sd_col <- paste0(cl, "_sd")
      if (!rlang::has_name(tbl, sd_col)) {
        return(derived)
      }
      explicit <- as.numeric(tbl[[sd_col]])
      ifelse(is.na(explicit), derived, explicit)
    })
  )
  colnames(sd_mat) <- cols

  rhs_vec <- if (rlang::has_name(tbl, "residuals")) {
    rv <- as.numeric(tbl[["residuals"]])
    rv[is.na(rv)] <- 0
    rv
  } else {
    rep(0, nrow(tbl))
  }

  list(x0 = x_mat, sd0 = sd_mat, rhs = rhs_vec)
}

.rpj_slice_indices <- function(tbl, geo_col) {
  scope_cols <- c(
    if (rlang::has_name(tbl, "year")) "year",
    geo_col
  )
  if (length(scope_cols) == 0L) {
    return(list(seq_len(nrow(tbl))))
  }
  vctrs::vec_group_loc(tbl[scope_cols])$loc
}

.tlcp_rpj_index_coefs <- function(coef_norm, tbl, geo_col) {
  n_e <- nrow(coef_norm)
  has_yr <- rlang::has_name(coef_norm, "year") && rlang::has_name(tbl, "year")
  has_geo <- !is.null(geo_col) && rlang::has_name(coef_norm, geo_col)
  scope_cols <- c(if (has_yr) "year", if (has_geo) geo_col)

  prim_orig <- coef_norm[["item_cbs_code_to_process"]]
  der_orig <- coef_norm[["item_cbs_code_processed"]]
  prim_chr <- as.character(prim_orig)
  der_chr <- as.character(der_orig)

  by_slice <- NULL
  if (n_e > 0L && length(scope_cols) > 0L) {
    ok <- rep(TRUE, n_e)
    for (sc in scope_cols) {
      ok <- ok & !is.na(coef_norm[[sc]])
    }
    ok_idx <- which(ok)
    if (length(ok_idx) > 0L) {
      c_key <- .rpj_row_key(coef_norm[ok_idx, , drop = FALSE], scope_cols)
      by_slice <- split(ok_idx, c_key)
    } else {
      by_slice <- list()
    }
  }

  list(
    n = n_e,
    has_yr = has_yr,
    has_geo = has_geo,
    by_slice = by_slice,
    prim_orig = prim_orig,
    der_orig = der_orig,
    prim_chr = prim_chr,
    der_chr = der_chr,
    k0 = as.numeric(coef_norm[["conversion_factor"]]),
    k_sd = as.numeric(coef_norm[["coef_sd"]]),
    k_lo = as.numeric(coef_norm[["coef_lower"]]),
    k_hi = as.numeric(coef_norm[["coef_upper"]])
  )
}

.tlcp_rpj_slice_edges <- function(
  cidx,
  s_idx,
  codes_chr_all,
  year_all,
  geo_all,
  proc_raw_all,
  prod_raw_all,
  schema
) {
  if (cidx$n == 0L) {
    return(NULL)
  }
  cand_idx <- if (is.null(cidx$by_slice)) {
    seq_len(cidx$n)
  } else {
    first_r <- s_idx[[1L]]
    skey <- if (cidx$has_yr && cidx$has_geo) {
      paste(
        as.character(year_all[[first_r]]),
        as.character(geo_all[[first_r]]),
        sep = "\r"
      )
    } else if (cidx$has_yr) {
      as.character(year_all[[first_r]])
    } else {
      as.character(geo_all[[first_r]])
    }
    cidx$by_slice[[skey]]
  }
  if (length(cand_idx) == 0L) {
    return(NULL)
  }

  s_codes <- codes_chr_all[s_idx]
  p_pos <- data.table::chmatch(cidx$prim_chr[cand_idx], s_codes)
  d_pos <- data.table::chmatch(cidx$der_chr[cand_idx], s_codes)
  present <- !is.na(p_pos) & !is.na(d_pos)
  if (!any(present)) {
    return(NULL)
  }

  if (is.null(schema$proc_col) || is.null(schema$prod_col)) {
    cli::cli_abort(
      paste0(
        "{.arg cbs_tbl} must contain {.field production} and ",
        "{.field processing} (or {.field processing_primary}) to reconcile ",
        "active processing edges."
      )
    )
  }

  cand_idx <- cand_idx[present]
  p_pos <- p_pos[present]
  d_pos <- d_pos[present]
  p_vals <- proc_raw_all[s_idx[p_pos]]
  d_vals <- prod_raw_all[s_idx[d_pos]]
  non_na <- !is.na(p_vals) & !is.na(d_vals)
  if (!any(non_na)) {
    return(NULL)
  }

  list(
    edge_rows = cand_idx[non_na],
    p_node = p_pos[non_na],
    d_node = d_pos[non_na]
  )
}

.tlcp_rpj_connected_chains <- function(p_node, d_node, n_slice) {
  n_e <- length(p_node)
  if (n_e == 0L) {
    return(list())
  }
  if (n_e == 1L) {
    nodes <- if (p_node[[1L]] < d_node[[1L]]) {
      c(p_node[[1L]], d_node[[1L]])
    } else {
      c(d_node[[1L]], p_node[[1L]])
    }
    return(list(list(local_rows = nodes, edge_idx = 1L)))
  }

  # Integer-indexed BFS across slice rows (no character keys).
  active <- sort(unique(c(p_node, d_node)))
  adj <- vector("list", n_slice)
  for (e in seq_len(n_e)) {
    u <- p_node[[e]]
    v <- d_node[[e]]
    adj[[u]] <- c(adj[[u]], v)
    adj[[v]] <- c(adj[[v]], u)
  }
  visited <- logical(n_slice)
  node_comp <- integer(n_slice)
  chains <- list()
  comp_id <- 0L

  for (start in active) {
    if (visited[[start]]) {
      next
    }
    comp_id <- comp_id + 1L
    queue <- start
    q_head <- 1L
    visited[[start]] <- TRUE
    while (q_head <= length(queue)) {
      cur <- queue[[q_head]]
      q_head <- q_head + 1L
      for (nb in adj[[cur]]) {
        if (!visited[[nb]]) {
          visited[[nb]] <- TRUE
          queue <- c(queue, nb)
        }
      }
    }
    comp_nodes <- sort(queue)
    node_comp[comp_nodes] <- comp_id
    chains[[comp_id]] <- list(local_rows = comp_nodes, edge_idx = integer(0))
  }

  if (comp_id == 1L) {
    chains[[1L]]$edge_idx <- seq_len(n_e)
  } else {
    e_comp <- node_comp[p_node]
    for (ci in seq_len(comp_id)) {
      chains[[ci]]$edge_idx <- which(e_comp == ci)
    }
  }
  chains
}

# -- Outer fixed-point solver for one connected chain --------------------------

.rpj_solve_all_slices <- function(
  tbl,
  base_bal,
  prior,
  coef_norm,
  slices,
  schema,
  geo_col,
  closure,
  max_iter,
  tol,
  ctl
) {
  n_rows <- nrow(tbl)
  cols <- schema$cols
  n_cols <- length(cols)
  out_x <- matrix(0, nrow = n_rows, ncol = n_cols)
  colnames(out_x) <- cols
  for (j in seq_len(n_cols)) {
    out_x[, j] <- as.numeric(base_bal[[cols[[j]]]])
  }

  bal_disc <- as.numeric(base_bal[["balance_discrepancy"]])
  bal_res <- as.numeric(base_bal[["balance_residual"]])
  bal_bnd <- as.logical(base_bal[["balance_bound_active"]])
  bal_feas <- as.logical(base_bal[["balance_feasible"]])

  codes_chr_all <- as.character(tbl[["item_cbs_code"]])
  has_year <- rlang::has_name(tbl, "year")
  year_all <- if (has_year) tbl[["year"]] else NULL
  geo_all <- if (!is.null(geo_col)) tbl[[geo_col]] else NULL
  proc_raw_all <- if (!is.null(schema$proc_col)) {
    tbl[[schema$proc_col]]
  } else {
    NULL
  }
  prod_raw_all <- if (!is.null(schema$prod_col)) {
    tbl[[schema$prod_col]]
  } else {
    NULL
  }

  cidx <- .tlcp_rpj_index_coefs(coef_norm, tbl, geo_col)
  proc_j <- if (!is.null(schema$proc_col)) {
    match(schema$proc_col, cols)
  } else {
    NA_integer_
  }
  prod_j <- if (!is.null(schema$prod_col)) {
    match(schema$prod_col, cols)
  } else {
    NA_integer_
  }
  has_disc <- closure == "discrepancy"
  disc_sd_all <- .rpj_chain_disc_sd(prior$x0, schema, closure, ctl)

  chain_id_vec <- rep(NA_integer_, n_rows)
  iter_vec <- rep(0L, n_rows)
  proc_disc_vec <- rep(0, n_rows)
  base_disc_vec <- rep(0, n_rows)
  conv_vec <- bal_feas
  unconv_chains <- list()
  chain_counter <- 0L

  # Accumulate reconciled_coefs columns as chunk lists and flatten once at end.
  rec_cid <- list()
  rec_erow <- list()
  rec_kf <- list()
  rec_iter <- list()
  rec_conv <- list()
  rec_srow <- list()
  rec_n <- 0L

  for (s_idx in slices) {
    se <- .tlcp_rpj_slice_edges(
      cidx = cidx,
      s_idx = s_idx,
      codes_chr_all = codes_chr_all,
      year_all = year_all,
      geo_all = geo_all,
      proc_raw_all = proc_raw_all,
      prod_raw_all = prod_raw_all,
      schema = schema
    )
    if (is.null(se)) {
      next
    }
    comps <- .tlcp_rpj_connected_chains(se$p_node, se$d_node, length(s_idx))
    first_s_row <- s_idx[[1L]]

    for (comp in comps) {
      chain_counter <- chain_counter + 1L
      local_rows <- comp$local_rows
      g_rows <- s_idx[local_rows]
      e_sub <- comp$edge_idx
      e_rows <- se$edge_rows[e_sub]

      # Map edge endpoints directly into 1..length(local_rows)
      ep_local <- match(se$p_node[e_sub], local_rows)
      ed_local <- match(se$d_node[e_sub], local_rows)

      fit <- .tlcp_rpj_solve_chain(
        x_base = out_x[g_rows, , drop = FALSE],
        base_bnd = bal_bnd[g_rows],
        base_feas = bal_feas[g_rows],
        base_disc = bal_disc[g_rows],
        base_res = bal_res[g_rows],
        x0 = prior$x0[g_rows, , drop = FALSE],
        sd0 = prior$sd0[g_rows, , drop = FALSE],
        rhs = prior$rhs[g_rows],
        disc_sd = disc_sd_all[g_rows],
        ep_local = ep_local,
        ed_local = ed_local,
        k0 = cidx$k0[e_rows],
        k_sd = cidx$k_sd[e_rows],
        k_lo = cidx$k_lo[e_rows],
        k_hi = cidx$k_hi[e_rows],
        schema = schema,
        proc_j = proc_j,
        prod_j = prod_j,
        has_disc = has_disc,
        max_iter = max_iter,
        tol = tol,
        damping = ctl$damping
      )

      out_x[g_rows, ] <- fit$x
      bal_disc[g_rows] <- fit$bal_disc
      bal_res[g_rows] <- fit$bal_res
      bal_bnd[g_rows] <- fit$bal_bnd
      bal_feas[g_rows] <- fit$bal_feas

      chain_id_vec[g_rows] <- chain_counter
      iter_vec[g_rows] <- fit$iter
      proc_disc_vec[g_rows] <- fit$row_disc
      base_disc_vec[g_rows] <- fit$base_row_disc
      conv_vec[g_rows] <- fit$converged

      if (!fit$converged) {
        unconv_chains[[length(unconv_chains) + 1L]] <- list(
          chain_id = chain_counter,
          rows = g_rows,
          rel_disc = fit$rel_disc,
          base_row_disc = fit$base_row_disc,
          iter = fit$iter
        )
      }

      n_ce <- length(e_rows)
      rec_n <- rec_n + 1L
      rec_cid[[rec_n]] <- rep.int(chain_counter, n_ce)
      rec_erow[[rec_n]] <- e_rows
      rec_kf[[rec_n]] <- fit$k_final
      rec_iter[[rec_n]] <- rep.int(fit$iter, n_ce)
      rec_conv[[rec_n]] <- rep.int(fit$converged, n_ce)
      rec_srow[[rec_n]] <- rep.int(first_s_row, n_ce)
    }
  }

  coef_out <- if (rec_n > 0L) {
    all_erows <- unlist(rec_erow, use.names = FALSE)
    all_srows <- unlist(rec_srow, use.names = FALSE)
    c_cols <- list(
      processing_chain_id = unlist(rec_cid, use.names = FALSE),
      item_cbs_code_to_process = cidx$prim_orig[all_erows],
      item_cbs_code_processed = cidx$der_orig[all_erows],
      initial_conversion_factor = cidx$k0[all_erows],
      final_conversion_factor = unlist(rec_kf, use.names = FALSE),
      processing_iter = unlist(rec_iter, use.names = FALSE),
      converged = unlist(rec_conv, use.names = FALSE)
    )
    if (has_year) {
      c_cols[["year"]] <- year_all[all_srows]
    }
    if (!is.null(geo_col)) {
      c_cols[[geo_col]] <- geo_all[all_srows]
    }
    tibble::new_tibble(c_cols, nrow = length(all_erows))
  } else {
    .rpj_empty_coefs_attr()
  }

  list(
    out_x = out_x,
    bal_disc = bal_disc,
    bal_res = bal_res,
    bal_bnd = bal_bnd,
    bal_feas = bal_feas,
    chain_id = chain_id_vec,
    iter = iter_vec,
    proc_disc = proc_disc_vec,
    base_row_disc = base_disc_vec,
    converged = conv_vec,
    unconv_chains = unconv_chains,
    coef_out = coef_out
  )
}

.tlcp_rpj_solve_chain <- function(
  x_base,
  base_bnd,
  base_feas,
  base_disc,
  base_res,
  x0,
  sd0,
  rhs,
  disc_sd,
  ep_local,
  ed_local,
  k0,
  k_sd,
  k_lo,
  k_hi,
  schema,
  proc_j,
  prod_j,
  has_disc,
  max_iter,
  tol,
  damping
) {
  n_rows <- nrow(x0)
  n_cols <- ncol(x0)
  p_idx <- unique(ep_local)
  d_idx <- unique(ed_local)
  n_p <- length(p_idx)
  n_d <- length(d_idx)
  e_p <- match(ep_local, p_idx)
  e_d <- match(ed_local, d_idx)

  # Precompute static per-row and per-edge mappings once per chain.
  row_p_idx <- match(seq_len(n_rows), p_idx)
  row_d_idx <- match(seq_len(n_rows), d_idx)
  k_var_idx <- which(k_sd > 0)
  n_kv <- length(k_var_idx)
  e_kv_idx <- if (n_kv > 0L) {
    match(seq_along(k0), k_var_idx)
  } else {
    rep(NA_integer_, length(k0))
  }
  edges_by_d <- lapply(seq_len(n_d), \(j) which(e_d == j))

  g_col <- schema$g
  lower_col <- schema$lower
  fin_lower <- is.finite(lower_col)
  sd0_pos <- !is.na(sd0) & sd0 > 0
  pres_mat <- !is.na(x0)

  # Precompute per-row non-coupled masks and present indices.
  is_cpl_mat <- matrix(FALSE, nrow = n_rows, ncol = n_cols)
  is_cpl_mat[p_idx, proc_j] <- TRUE
  is_cpl_mat[d_idx, prod_j] <- TRUE
  other_pres_mat <- pres_mat & !is_cpl_mat
  all_present <- all(pres_mat)
  pres_idx_list <- if (all_present) {
    NULL
  } else {
    lapply(seq_len(n_rows), \(r) which(pres_mat[r, ]))
  }
  # Precompute static per-row terms used by .tlcp_rpj_build_schur():
  # other_sd_pos_mat marks non-coupled present cols with sd0 > 0;
  # static_z_fix_vec is sum(g * x0) over non-coupled present cols with sd0 == 0.
  other_free_base <- other_pres_mat & sd0_pos
  other_fix_base <- other_pres_mat & (sd0 == 0)
  z_fix_static <- double(n_rows)
  for (r in seq_len(n_rows)) {
    fx_r <- other_fix_base[r, ]
    if (any(fx_r)) {
      z_fix_static[[r]] <- sum(g_col[fx_r] * x0[r, fx_r])
    }
  }
  sd0_sq <- sd0 * sd0
  disc_sd_sq <- disc_sd * disc_sd

  # Precompute static part of Schur constraint matrix (only rows n_rows+1..n_rows+n_d
  # and z-bounds change across iterations).
  n_tot <- n_p + n_d + n_rows + n_kv
  z_off <- n_p + n_d
  kv_off <- z_off + n_rows
  g_base <- matrix(0, nrow = n_rows + n_d, ncol = n_tot)
  for (r in seq_len(n_rows)) {
    g_base[r, z_off + r] <- 1
    ip <- row_p_idx[[r]]
    if (!is.na(ip)) {
      g_base[r, ip] <- -1
    }
    jd <- row_d_idx[[r]]
    if (!is.na(jd)) {
      g_base[r, n_p + jd] <- 1
    }
  }
  for (j in seq_len(n_d)) {
    g_base[n_rows + j, n_p + j] <- 1
  }

  x0_sys_base <- numeric(n_tot)
  sd_sys_base <- numeric(n_tot)
  lo_sys_base <- rep(0, n_tot)
  hi_sys_base <- rep(Inf, n_tot)
  x0_sys_base[seq_len(n_p)] <- x0[p_idx, proc_j]
  sd_sys_base[seq_len(n_p)] <- sd0[p_idx, proc_j]
  x0_sys_base[n_p + seq_len(n_d)] <- x0[d_idx, prod_j]
  sd_sys_base[n_p + seq_len(n_d)] <- sd0[d_idx, prod_j]
  if (n_kv > 0L) {
    kv_seq <- kv_off + seq_len(n_kv)
    x0_sys_base[kv_seq] <- k0[k_var_idx]
    sd_sys_base[kv_seq] <- k_sd[k_var_idx]
    lo_sys_base[kv_seq] <- k_lo[k_var_idx]
    hi_sys_base[kv_seq] <- k_hi[k_var_idx]
  }

  meta <- list(
    n_rows = n_rows,
    n_cols = n_cols,
    n_p = n_p,
    n_d = n_d,
    n_kv = n_kv,
    n_tot = n_tot,
    z_off = z_off,
    kv_off = kv_off,
    p_idx = p_idx,
    d_idx = d_idx,
    row_p_idx = row_p_idx,
    row_d_idx = row_d_idx,
    e_p = e_p,
    e_d = e_d,
    edges_by_d = edges_by_d,
    k0 = k0,
    k_sd = k_sd,
    k_var_idx = k_var_idx,
    e_kv_idx = e_kv_idx,
    proc_j = proc_j,
    prod_j = prod_j,
    g_col = g_col,
    lower_col = lower_col,
    fin_lower = fin_lower,
    sd0_pos = sd0_pos,
    sd0_sq = sd0_sq,
    disc_sd_sq = disc_sd_sq,
    all_present = all_present,
    other_free_base = other_free_base,
    z_fix_static = z_fix_static,
    is_cpl_mat = is_cpl_mat,
    other_pres_mat = other_pres_mat,
    pres_idx_list = pres_idx_list,
    g_base = g_base,
    x0_sys_base = x0_sys_base,
    sd_sys_base = sd_sys_base,
    lo_sys_base = lo_sys_base,
    hi_sys_base = hi_sys_base,
    has_disc = has_disc
  )

  u_base <- x_base[p_idx, proc_j]
  y_base <- x_base[d_idx, prod_j]
  base_d <- .rpj_chain_disc(u_base, y_base, k0, meta)
  base_row_disc <- rep(0, n_rows)
  base_row_disc[d_idx] <- base_d$disc

  if (base_d$rel_disc <= tol && all(base_feas)) {
    return(list(
      x = x_base,
      bal_disc = base_disc,
      bal_res = base_res,
      bal_bnd = base_bnd,
      bal_feas = base_feas,
      k_final = k0,
      iter = 0L,
      row_disc = base_row_disc,
      base_row_disc = base_row_disc,
      rel_disc = base_d$rel_disc,
      converged = TRUE
    ))
  }

  # Initial clamped mask from base_bal (matching .rpj_clamped_mask()).
  clamped0 <- matrix(FALSE, nrow = n_rows, ncol = n_cols)
  for (j in which(fin_lower)) {
    vals <- x_base[, j]
    clamped0[, j] <- !is_cpl_mat[, j] &
      base_bnd &
      !is.na(vals) &
      (vals <= lower_col[[j]] + 1e-12) &
      sd0_pos[, j]
  }

  cur <- list(
    x = x_base,
    bal_disc = base_disc,
    bal_res = base_res,
    bal_bnd = base_bnd,
    bal_feas = base_feas,
    u = u_base,
    y = y_base,
    k = k0,
    clamped = clamped0,
    disc = base_d$disc,
    rel_disc = base_d$rel_disc
  )
  best <- cur
  converged <- FALSE
  iter_done <- 0L
  has_var_k <- n_kv > 0L

  for (it in seq_len(max_iter)) {
    iter_done <- it
    sys <- .tlcp_rpj_build_schur(cur, x0, sd0, rhs, disc_sd, meta)
    fit_sys <- .tlcp_rpj_solve_schur(
      x0 = sys$x0,
      sd = sys$sd,
      g_mat = sys$g_mat,
      rhs = sys$rhs,
      lower = sys$lower,
      upper = sys$upper
    )
    if (!fit_sys$converged) {
      break
    }

    sol_v <- fit_sys$value
    u_cand <- sol_v[seq_len(n_p)]
    y_cand <- sol_v[n_p + seq_len(n_d)]
    k_cand <- cur$k
    if (has_var_k) {
      k_cand[k_var_idx] <- sol_v[kv_off + seq_len(n_kv)]
    }

    step <- .tlcp_rpj_damped_step(
      cur = cur,
      u_cand = u_cand,
      y_cand = y_cand,
      k_cand = k_cand,
      x0 = x0,
      sd0 = sd0,
      rhs = rhs,
      disc_sd = disc_sd,
      meta = meta,
      damping = damping
    )
    if (!step$accepted) {
      break
    }

    nxt <- step$state
    rel_step <- .rpj_rel_step(cur, nxt)
    clamp_same <- identical(nxt$clamped, cur$clamped)
    cur <- nxt

    if (all(cur$bal_feas) && cur$rel_disc <= best$rel_disc + 1e-12) {
      best <- cur
    }

    if (
      cur$rel_disc <= tol &&
        clamp_same &&
        all(cur$bal_feas)
    ) {
      if (rel_step <= tol) {
        converged <- TRUE
        best <- cur
        break
      }
      # Fixed-k full-step fixed point: since clamped mask is unchanged and k is
      # fixed, iteration it + 1 builds the exact same Schur system, produces
      # identical (u, y), and converges with rel_step = 0 and iter = it + 1.
      if (!has_var_k && step$full_step && it < max_iter) {
        iter_done <- it + 1L
        converged <- TRUE
        best <- cur
        break
      }
    }
  }

  final_state <- if (converged) cur else best
  row_disc <- rep(0, n_rows)
  row_disc[d_idx] <- final_state$disc

  list(
    x = final_state$x,
    bal_disc = final_state$bal_disc,
    bal_res = final_state$bal_res,
    bal_bnd = final_state$bal_bnd,
    bal_feas = final_state$bal_feas,
    k_final = final_state$k,
    iter = iter_done,
    row_disc = row_disc,
    base_row_disc = base_row_disc,
    rel_disc = final_state$rel_disc,
    converged = converged
  )
}

.rpj_chain_disc <- function(u, y, k, meta) {
  n_d <- meta$n_d
  implied <- numeric(n_d)
  e_d <- meta$e_d
  e_p <- meta$e_p
  for (e in seq_along(k)) {
    jd <- e_d[[e]]
    implied[[jd]] <- implied[[jd]] + k[[e]] * u[[e_p[[e]]]]
  }
  disc <- y - implied
  ay <- abs(y)
  ai <- abs(implied)
  scale <- ay
  lt <- scale < ai
  if (any(lt)) {
    scale[lt] <- ai[lt]
  }
  lt1 <- scale < 1
  if (any(lt1)) {
    scale[lt1] <- 1
  }
  list(
    disc = disc,
    implied = implied,
    rel_disc = max(abs(disc) / scale)
  )
}

.rpj_chain_disc_sd <- function(x0, schema, closure, ctl) {
  n_rows <- nrow(x0)
  if (closure != "discrepancy") {
    return(rep(0, n_rows))
  }
  x_z <- x0
  if (anyNA(x_z)) {
    x_z[is.na(x_z)] <- 0
  }
  sup_sum <- rowSums(x_z[, schema$is_supply, drop = FALSE])
  scale_ref <- ifelse(
    sup_sum > 0,
    sup_sum,
    pmax(rowSums(abs(x_z)), ctl$sd_floor, 1e-6)
  )
  ctl$discrepancy_rel_sd * scale_ref
}

.tlcp_rpj_build_schur <- function(cur, x0, sd0, rhs, disc_sd, meta) {
  n_rows <- meta$n_rows
  n_d <- meta$n_d
  z_off <- meta$z_off
  kv_off <- meta$kv_off
  g_col <- meta$g_col
  lower_col <- meta$lower_col
  has_disc <- meta$has_disc
  fin_lower <- meta$fin_lower
  sd0_sq <- meta$sd0_sq
  disc_sd_sq <- meta$disc_sd_sq
  other_free_base <- meta$other_free_base
  z_fix_static <- meta$z_fix_static
  cur_clamped <- cur$clamped
  any_clamped <- any(cur_clamped)

  x0_sys <- meta$x0_sys_base
  sd_sys <- meta$sd_sys_base
  lo_sys <- meta$lo_sys_base
  hi_sys <- meta$hi_sys_base

  for (r in seq_len(n_rows)) {
    clmp <- if (any_clamped) {
      meta$other_pres_mat[r, ] & cur_clamped[r, ]
    } else {
      NULL
    }
    free_o <- if (any_clamped) {
      other_free_base[r, ] & !cur_clamped[r, ]
    } else {
      other_free_base[r, ]
    }

    z_fix <- z_fix_static[[r]]
    if (any_clamped && any(clmp)) {
      z_fix <- z_fix + sum(g_col[clmp] * lower_col[clmp])
    }
    has_free <- any(free_o)
    z0 <- if (has_free) sum(g_col[free_o] * x0[r, free_o]) + z_fix else z_fix
    vz <- (if (has_free) sum(sd0_sq[r, free_o]) else 0) + disc_sd_sq[[r]]

    if (has_disc) {
      z_lo <- -Inf
      z_hi <- Inf
    } else if (!has_free) {
      z_lo <- z_fix
      z_hi <- z_fix
    } else {
      g_f <- g_col[free_o]
      has_pos <- any(g_f > 0)
      has_neg <- any(g_f < 0)
      has_unb <- has_neg && any(g_f < 0 & !fin_lower[free_o])
      z_lo <- if (has_neg) -Inf else z_fix
      z_hi <- if (has_pos || has_unb) Inf else z_fix
    }

    zr <- z_off + r
    x0_sys[[zr]] <- z0
    sd_sys[[zr]] <- sqrt(vz)
    lo_sys[[zr]] <- z_lo
    hi_sys[[zr]] <- z_hi
  }

  g_mat <- meta$g_base
  rhs_sys <- numeric(n_rows + n_d)
  rhs_sys[seq_len(n_rows)] <- rhs
  e_p <- meta$e_p
  k_sd <- meta$k_sd
  e_kv <- meta$e_kv_idx
  cur_k <- cur$k
  cur_u <- cur$u

  for (j in seq_len(n_d)) {
    row_c <- n_rows + j
    rhs_c <- 0
    for (e in meta$edges_by_d[[j]]) {
      ip <- e_p[[e]]
      g_mat[row_c, ip] <- g_mat[row_c, ip] - cur_k[[e]]
      if (k_sd[[e]] > 0) {
        col_kv <- kv_off + e_kv[[e]]
        g_mat[row_c, col_kv] <- g_mat[row_c, col_kv] - cur_u[[ip]]
        rhs_c <- rhs_c - cur_k[[e]] * cur_u[[ip]]
      }
    }
    rhs_sys[[row_c]] <- rhs_c
  }

  list(
    x0 = x0_sys,
    sd = sd_sys,
    g_mat = g_mat,
    rhs = rhs_sys,
    lower = lo_sys,
    upper = hi_sys
  )
}

# Pure base-R dense active-set semismooth Newton QP solver matching
# reconcile_balance_multi() for the guaranteed full-row-rank Schur system
# (zero S4 Matrix dispatch, zero unused sd_post SVD).
.tlcp_rpj_solve_schur <- function(
  x0,
  sd,
  g_mat,
  rhs,
  lower,
  upper,
  max_iter = 50L,
  tol = 1e-9
) {
  m <- nrow(g_mat)
  v <- sd * sd
  eq_bnd <- lower == upper
  sd_zero <- sd == 0
  fixed <- sd_zero | eq_bnd
  has_fixed <- any(fixed)

  x_fix <- lower
  if (any(sd_zero)) {
    x_fix[sd_zero] <- x0[sd_zero]
  }
  x_init <- x0
  if (has_fixed) {
    x_init[fixed] <- x_fix[fixed]
  }
  v_free <- v
  if (has_fixed) {
    v_free[fixed] <- 0
  }

  r_init <- as.numeric(g_mat %*% x_init) - rhs
  h_init <- tcrossprod(g_mat * rep(v_free, each = m), g_mat)
  lambda <- .tlcp_rpj_solve_lin(h_init, -r_init)

  z <- x0 + v * as.numeric(crossprod(g_mat, lambda))
  x <- z
  below <- z < lower
  above <- z > upper
  if (any(below)) {
    x[below] <- lower[below]
  }
  if (any(above)) {
    x[above] <- upper[above]
  }
  if (has_fixed) {
    x[fixed] <- x_fix[fixed]
  }
  b_act <- eq_bnd | (!fixed & (below | above))
  r <- as.numeric(g_mat %*% x) - rhs
  max_res <- max(abs(r))
  iter <- 0L

  if (max_res <= tol) {
    return(list(value = x, converged = is.finite(max_res)))
  }

  pos_v <- v > 0
  has_pos_v <- any(pos_v)
  two_v_pos <- if (has_pos_v) 2 * v[pos_v] else NULL
  x0_pos <- if (has_pos_v) x0[pos_v] else NULL
  n_scale <- max(64, length(x0))

  while (max_res > tol && iter < max_iter) {
    iter <- iter + 1L
    v_act <- v
    inactive <- fixed | b_act
    if (any(inactive)) {
      v_act[inactive] <- 0
    }
    h_mat <- tcrossprod(g_mat * rep(v_act, each = m), g_mat)
    step <- .tlcp_rpj_direction(h_mat, r)

    quad0 <- if (has_pos_v) sum((x[pos_v] - x0_pos)^2 / two_v_pos) else 0
    psi0 <- sum(lambda * r) - quad0
    dir_deriv <- sum(r * step)
    r_max0 <- max_res
    r_ss0 <- sum(r * r)
    lr_scale0 <- sum(abs(lambda * r))
    alpha <- 1
    moved <- FALSE

    for (ls_k in seq_len(50L)) {
      lam_try <- lambda + alpha * step
      if (identical(lam_try, lambda)) {
        break
      }
      z_try <- x0 + v * as.numeric(crossprod(g_mat, lam_try))
      x_try <- z_try
      b_lo <- z_try < lower
      b_hi <- z_try > upper
      if (any(b_lo)) {
        x_try[b_lo] <- lower[b_lo]
      }
      if (any(b_hi)) {
        x_try[b_hi] <- upper[b_hi]
      }
      if (has_fixed) {
        x_try[fixed] <- x_fix[fixed]
      }
      r_try <- as.numeric(g_mat %*% x_try) - rhs
      quad_try <- if (has_pos_v) {
        sum((x_try[pos_v] - x0_pos)^2 / two_v_pos)
      } else {
        0
      }
      psi_try <- sum(lam_try * r_try) - quad_try
      if (is.finite(psi_try)) {
        accept <- psi_try <= psi0 + 1e-4 * alpha * dir_deriv
        if (!accept) {
          psi_scale <- max(
            1,
            abs(psi0),
            abs(psi_try),
            lr_scale0,
            sum(abs(lam_try * r_try))
          )
          round_tol <- n_scale * .Machine$double.eps * psi_scale
          accept <- psi_try <= psi0 + round_tol &&
            max(abs(r_try)) <= r_max0 &&
            sum(r_try * r_try) < 0.9 * r_ss0
        }
        if (accept) {
          lambda <- lam_try
          x <- x_try
          b_act <- eq_bnd | (!fixed & (b_lo | b_hi))
          r <- r_try
          max_res <- max(abs(r))
          moved <- TRUE
          break
        }
      }
      alpha <- alpha * 0.5
    }
    if (!moved) {
      break
    }
  }

  list(
    value = x,
    converged = is.finite(max_res) && max_res <= tol
  )
}

.tlcp_rpj_solve_lin <- function(h_mat, b, ridges = NULL) {
  m <- nrow(h_mat)
  if (is.null(ridges)) {
    sol <- tryCatch(
      as.numeric(solve(h_mat, b)),
      error = function(e) NULL
    )
    if (!is.null(sol) && all(is.finite(sol))) {
      return(sol)
    }
    if (m <= 512L) {
      sv <- tryCatch(svd(h_mat), error = function(e) NULL)
      if (!is.null(sv) && length(sv$d) > 0L) {
        tol_sv <- max(sv$d, 0) * max(1, m) * 64 * .Machine$double.eps
        keep <- sv$d > tol_sv
        if (any(keep)) {
          u_k <- sv$u[, keep, drop = FALSE]
          v_k <- sv$v[, keep, drop = FALSE]
          sol_sv <- as.numeric(
            v_k %*% ((1 / sv$d[keep]) * crossprod(u_k, b))
          )
          b_norm <- sqrt(sum(b * b))
          res_sv <- sqrt(sum((as.numeric(h_mat %*% sol_sv) - b)^2))
          if (all(is.finite(sol_sv)) && res_sv <= 1e-10 * b_norm) {
            return(sol_sv)
          }
        }
      }
    }
    d_scale <- max(1, mean(abs(diag(h_mat))))
    ridges <- c(1e-10, 1e-8, 1e-6, 1e-4, 1e-2) * d_scale
  }
  diag_idx <- seq.int(1L, m * m, by = m + 1L)
  base_diag <- h_mat[diag_idx]
  for (delta in ridges) {
    h_try <- h_mat
    h_try[diag_idx] <- base_diag + delta
    sol <- tryCatch(
      as.numeric(solve(h_try, b)),
      error = function(e) NULL
    )
    if (!is.null(sol) && all(is.finite(sol))) {
      return(sol)
    }
  }
  b
}

.tlcp_rpj_direction <- function(h_mat, r) {
  step <- .tlcp_rpj_solve_lin(h_mat, -r)
  r_norm <- sqrt(sum(r * r))
  s_norm <- sqrt(sum(step * step))
  slope <- sum(r * step)
  newton_res2 <- sum((as.numeric(h_mat %*% step) + r)^2)
  if (
    !is.finite(slope) ||
      s_norm == 0 ||
      slope >= -1e-14 * r_norm * s_norm ||
      newton_res2 >= (1 - 1e-12) * r_norm^2 ||
      s_norm > 1e12 * max(1, r_norm)
  ) {
    d_scale <- max(1, mean(abs(diag(h_mat))))
    step <- .tlcp_rpj_solve_lin(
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

.tlcp_rpj_damped_step <- function(
  cur,
  u_cand,
  y_cand,
  k_cand,
  x0,
  sd0,
  rhs,
  disc_sd,
  meta,
  damping
) {
  omega <- damping
  has_var_k <- meta$n_kv > 0L
  best_feas <- NULL

  for (bt in seq_len(6L)) {
    u_try <- (1 - omega) * cur$u + omega * u_cand
    y_try <- (1 - omega) * cur$y + omega * y_cand
    k_try <- (1 - omega) * cur$k + omega * k_cand

    inner <- .tlcp_rpj_eval_inner(
      x0 = x0,
      sd0 = sd0,
      rhs = rhs,
      disc_sd = disc_sd,
      meta = meta,
      u_val = u_try,
      y_val = y_try
    )
    if (all(inner$bal_feas)) {
      u_out <- inner$x[meta$p_idx, meta$proc_j]
      y_out <- inner$x[meta$d_idx, meta$prod_j]
      d_try <- .rpj_chain_disc(u_out, y_out, k_try, meta)
      st_try <- list(
        x = inner$x,
        bal_disc = inner$bal_disc,
        bal_res = inner$bal_res,
        bal_bnd = inner$bal_bnd,
        bal_feas = inner$bal_feas,
        u = u_out,
        y = y_out,
        k = k_try,
        clamped = inner$clamped,
        disc = d_try$disc,
        rel_disc = d_try$rel_disc
      )
      if (is.null(best_feas) || st_try$rel_disc < best_feas$rel_disc) {
        best_feas <- st_try
      }
      improved <- st_try$rel_disc <= cur$rel_disc * (1 + 1e-6) + 1e-12
      if (!has_var_k || improved) {
        return(list(
          accepted = TRUE,
          state = st_try,
          full_step = (bt == 1L && omega == 1)
        ))
      }
    }
    omega <- omega * 0.5
  }

  if (!is.null(best_feas)) {
    return(list(accepted = TRUE, state = best_feas, full_step = FALSE))
  }
  list(accepted = FALSE, state = cur, full_step = FALSE)
}

.tlcp_rpj_eval_inner <- function(
  x0,
  sd0,
  rhs,
  disc_sd,
  meta,
  u_val,
  y_val
) {
  n_rows <- meta$n_rows
  n_cols <- meta$n_cols
  proc_j <- meta$proc_j
  prod_j <- meta$prod_j
  has_disc <- meta$has_disc
  g_col <- meta$g_col
  lower_col <- meta$lower_col
  fin_lower <- meta$fin_lower
  row_p_idx <- meta$row_p_idx
  row_d_idx <- meta$row_d_idx
  all_present <- meta$all_present

  out_x <- x0
  bal_disc <- double(n_rows)
  bal_res <- double(n_rows)
  bal_bnd <- logical(n_rows)
  bal_feas <- logical(n_rows)
  clamped <- matrix(FALSE, nrow = n_rows, ncol = n_cols)

  # Vectorized unconstrained fast path when all columns are present (no NAs):
  # solves all non-bound-active rows of the chain in one matrix-vector pass,
  # falling back to .tlcp_rpj_solve_block() only on bound-active/edge rows.
  if (all_present) {
    x_mat <- x0
    sd_mat <- sd0
    x_mat[meta$p_idx, proc_j] <- u_val
    sd_mat[meta$p_idx, proc_j] <- 0
    x_mat[meta$d_idx, prod_j] <- y_val
    sd_mat[meta$d_idx, prod_j] <- 0

    v_mat <- sd_mat * sd_mat
    g_rep <- rep(g_col, each = n_rows)
    vg_mat <- v_mat * g_rep
    denom_v <- rowSums(vg_mat * g_rep)
    if (has_disc) {
      denom_v <- denom_v + disc_sd * disc_sd
    }
    is_fix <- sd_mat == 0
    gx_mat <- x_mat * g_rep
    gx_fix <- gx_mat
    gx_fix[!is_fix] <- 0
    gx_free <- gx_mat
    gx_free[is_fix] <- 0
    lam_v <- (rhs - rowSums(gx_fix) - rowSums(gx_free)) / denom_v
    x_gls <- x_mat + lam_v * vg_mat
    lo_mat <- rep(lower_col, each = n_rows)

    ok_fast <- denom_v > 0 &
      is.finite(lam_v) &
      rowSums(x_gls < lo_mat) == 0L &
      rowSums(is_fix & (x_mat < lo_mat)) == 0L

    if (any(ok_fast)) {
      f_rows <- which(ok_fast)
      out_f <- x_gls[f_rows, , drop = FALSE]
      out_x[f_rows, ] <- out_f
      if (has_disc) {
        bal_disc[f_rows] <- -lam_v[f_rows] * (disc_sd[f_rows]^2)
      }
      bal_res[f_rows] <- rowSums(
        out_f * rep(g_col, each = length(f_rows))
      ) -
        bal_disc[f_rows] -
        rhs[f_rows]
      bal_feas[f_rows] <- TRUE
    }

    if (!all(ok_fast)) {
      for (r in which(!ok_fast)) {
        fit <- .tlcp_rpj_solve_block(
          x0 = x_mat[r, ],
          sd = sd_mat[r, ],
          g = g_col,
          rhs = rhs[[r]],
          lower = lower_col,
          disc_sd = if (has_disc) disc_sd[[r]] else 0
        )
        out_x[r, ] <- fit$value
        bal_disc[[r]] <- fit$discrepancy
        bal_res[[r]] <- fit$residual
        bnd_r <- any(fit$bound_active)
        bal_bnd[[r]] <- bnd_r
        bal_feas[[r]] <- fit$feasible
        if (bnd_r) {
          act <- which(fit$bound_active)
          clamped[r, act] <- !meta$is_cpl_mat[r, act] &
            fin_lower[act] &
            meta$sd0_pos[r, act]
        }
      }
    }

    return(list(
      x = out_x,
      bal_disc = bal_disc,
      bal_res = bal_res,
      bal_bnd = bal_bnd,
      bal_feas = bal_feas,
      clamped = clamped
    ))
  }

  for (r in seq_len(n_rows)) {
    x_row <- x0[r, ]
    sd_row <- sd0[r, ]
    ip <- row_p_idx[[r]]
    if (!is.na(ip)) {
      x_row[[proc_j]] <- u_val[[ip]]
      sd_row[[proc_j]] <- 0
    }
    jd <- row_d_idx[[r]]
    if (!is.na(jd)) {
      x_row[[prod_j]] <- y_val[[jd]]
      sd_row[[prod_j]] <- 0
    }

    p_idx_r <- meta$pres_idx_list[[r]]
    fit <- .tlcp_rpj_solve_block(
      x0 = x_row[p_idx_r],
      sd = sd_row[p_idx_r],
      g = g_col[p_idx_r],
      rhs = rhs[[r]],
      lower = lower_col[p_idx_r],
      disc_sd = if (has_disc) disc_sd[[r]] else 0
    )
    out_x[r, p_idx_r] <- fit$value
    bal_disc[[r]] <- fit$discrepancy
    bal_res[[r]] <- fit$residual
    bnd_r <- any(fit$bound_active)
    bal_bnd[[r]] <- bnd_r
    bal_feas[[r]] <- fit$feasible
    if (bnd_r) {
      act_cols <- p_idx_r[fit$bound_active]
      clamped[r, act_cols] <- !meta$is_cpl_mat[r, act_cols] &
        fin_lower[act_cols] &
        meta$sd0_pos[r, act_cols]
    }
  }

  list(
    x = out_x,
    bal_disc = bal_disc,
    bal_res = bal_res,
    bal_bnd = bal_bnd,
    bal_feas = bal_feas,
    clamped = clamped
  )
}

# Allocation-free scalar-constraint bounded Stone-Byron solver matching
# reconcile_balance_block() (upper = Inf, optional signed discrepancy term),
# avoiding pmax(), ifelse(), and S3 sort() overhead on tiny element vectors.
.tlcp_rpj_solve_block <- function(x0, sd, g, rhs, lower, disc_sd = 0) {
  p <- length(x0)
  has_disc <- disc_sd > 0
  if (has_disc) {
    x_a <- c(x0, 0)
    sd_a <- c(sd, disc_sd)
    g_a <- c(g, -1)
    lo_a <- c(lower, -Inf)
    n <- p + 1L
  } else {
    x_a <- x0
    sd_a <- sd
    g_a <- g
    lo_a <- lower
    n <- p
  }

  scale_ref <- max(1, abs(rhs), sum(abs(g_a * x_a)))
  feas_tol <- 1e-12 * scale_ref
  v <- sd_a * sd_a
  sd_pos <- (sd_a > 0) & (v > 0)

  if (any(!sd_pos & (x_a < lo_a - feas_tol))) {
    x_fix <- x_a
    viol <- sd_pos & (x_a < lo_a)
    if (any(viol)) {
      x_fix[viol] <- lo_a[viol]
    }
    val <- x_fix[seq_len(p)]
    disc <- if (has_disc) x_fix[[n]] else 0
    return(list(
      value = val,
      bound_active = viol[seq_len(p)],
      discrepancy = disc,
      residual = sum(g * val) - disc - rhs,
      feasible = FALSE
    ))
  }

  vg <- v * g_a
  free_cap <- sd_pos & (g_a != 0) & (vg != 0) & ((g_a * vg) > 0)
  x_fix <- x_a
  viol_init <- sd_pos & (x_a < lo_a)
  if (any(viol_init)) {
    x_fix[viol_init] <- lo_a[viol_init]
  }
  fix_nz <- !free_cap & (g_a != 0)
  h_fix <- if (any(fix_nz)) sum(g_a[fix_nz] * x_fix[fix_nz]) else 0

  if (!any(free_cap)) {
    feas <- abs(h_fix - rhs) <= feas_tol
    val <- x_fix[seq_len(p)]
    disc <- if (has_disc) x_fix[[n]] else 0
    return(list(
      value = val,
      bound_active = viol_init[seq_len(p)],
      discrepancy = disc,
      residual = sum(g * val) - disc - rhs,
      feasible = feas
    ))
  }

  fc <- which(free_cap)
  g_fc <- g_a[fc]
  lo_fc <- lo_a[fc]
  x_fc <- x_a[fc]
  vg_fc <- vg[fc]

  # Fast path: unconstrained GLS solution satisfies all lower bounds.
  denom_all <- sum(g_fc * vg_fc)
  lam_gls <- (rhs - h_fix - sum(g_fc * x_fc)) / denom_all
  x_gls_fc <- x_fc + lam_gls * vg_fc
  if (
    is.finite(lam_gls) &&
      all(is.finite(x_gls_fc)) &&
      all(x_gls_fc >= lo_fc)
  ) {
    val_a <- x_fix
    val_a[fc] <- x_gls_fc
    b_act <- rep(FALSE, n)
    if (any(viol_init)) {
      b_act <- !free_cap & viol_init
    }
    val <- val_a[seq_len(p)]
    disc <- if (has_disc) val_a[[n]] else 0
    return(list(
      value = val,
      bound_active = b_act[seq_len(p)],
      discrepancy = disc,
      residual = sum(g * val) - disc - rhs,
      feasible = TRUE
    ))
  }

  gl <- g_fc * lo_fc
  pos_g <- g_fc > 0
  h_min <- if (all(pos_g)) h_fix + sum(gl) else -Inf
  h_max <- if (all(!pos_g)) h_fix + sum(gl) else Inf
  if (rhs < h_min - feas_tol || rhs > h_max + feas_tol) {
    val <- x_fix[seq_len(p)]
    disc <- if (has_disc) x_fix[[n]] else 0
    return(list(
      value = val,
      bound_active = viol_init[seq_len(p)],
      discrepancy = disc,
      residual = sum(g * val) - disc - rhs,
      feasible = FALSE
    ))
  }

  tau_l <- (lo_fc - x_fc) / vg_fc
  pos_vg <- vg_fc > 0
  tau_lo <- rep(-Inf, length(fc))
  tau_hi <- rep(Inf, length(fc))
  tau_lo[pos_vg] <- tau_l[pos_vg]
  tau_hi[!pos_vg] <- tau_l[!pos_vg]

  fin_tau <- tau_l[is.finite(tau_l)]
  k_len <- length(fin_tau)
  if (k_len == 0L) {
    lam <- lam_gls
  } else {
    knots <- if (k_len == 1L) {
      fin_tau
    } else if (k_len == 2L) {
      if (fin_tau[[1L]] > fin_tau[[2L]]) {
        c(fin_tau[[2L]], fin_tau[[1L]])
      } else {
        fin_tau
      }
    } else {
      sort.int(fin_tau)
    }
    # Clamp helper inlined without pmax() attribute overhead.
    x_k1 <- x_fc + knots[[1L]] * vg_fc
    lt1 <- x_k1 < lo_fc
    if (any(lt1)) {
      x_k1[lt1] <- lo_fc[lt1]
    }
    h_first <- h_fix + sum(g_fc * x_k1)
    if (rhs <= h_first) {
      in_free <- is.infinite(tau_lo)
      slope <- sum(g_fc[in_free] * vg_fc[in_free])
      if (abs(slope) < 1e-15) {
        lam <- knots[[1L]]
      } else {
        pin <- !in_free
        h_pin <- if (any(pin)) sum(gl[pin]) else 0
        lam <- (rhs - h_fix - h_pin - sum(g_fc[in_free] * x_fc[in_free])) /
          slope
      }
    } else {
      x_kn <- x_fc + knots[[k_len]] * vg_fc
      ltn <- x_kn < lo_fc
      if (any(ltn)) {
        x_kn[ltn] <- lo_fc[ltn]
      }
      h_last <- h_fix + sum(g_fc * x_kn)
      if (rhs >= h_last) {
        in_free <- is.infinite(tau_hi)
        slope <- sum(g_fc[in_free] * vg_fc[in_free])
        if (abs(slope) < 1e-15) {
          lam <- knots[[k_len]]
        } else {
          pin <- !in_free
          h_pin <- if (any(pin)) sum(gl[pin]) else 0
          lam <- (rhs - h_fix - h_pin - sum(g_fc[in_free] * x_fc[in_free])) /
            slope
        }
      } else {
        lo_i <- 1L
        hi_i <- k_len
        h_lo <- h_first
        h_hi <- h_last
        while (hi_i - lo_i > 1L) {
          mid_i <- (lo_i + hi_i) %/% 2L
          x_m <- x_fc + knots[[mid_i]] * vg_fc
          ltm <- x_m < lo_fc
          if (any(ltm)) {
            x_m[ltm] <- lo_fc[ltm]
          }
          h_mid <- h_fix + sum(g_fc * x_m)
          if (h_mid <= rhs) {
            lo_i <- mid_i
            h_lo <- h_mid
          } else {
            hi_i <- mid_i
            h_hi <- h_mid
          }
        }
        b_lo <- knots[[lo_i]]
        b_hi <- knots[[hi_i]]
        dh <- h_hi - h_lo
        if (abs(dh) < 1e-15) {
          lam <- b_lo
        } else {
          lam_mid <- b_lo + 0.5 * (b_hi - b_lo)
          in_free <- (tau_lo < lam_mid) & (lam_mid < tau_hi)
          slope <- sum(g_fc[in_free] * vg_fc[in_free])
          if (abs(slope) < 1e-15) {
            lam <- b_lo + ((rhs - h_lo) / dh) * (b_hi - b_lo)
          } else {
            pin <- !in_free
            h_pin <- 0
            if (any(pin)) {
              xp <- x_fc[pin] + lam_mid * vg_fc[pin]
              lp <- lo_fc[pin]
              ltp <- xp < lp
              if (any(ltp)) {
                xp[ltp] <- lp[ltp]
              }
              h_pin <- sum(g_fc[pin] * xp)
            }
            lam_ex <- (rhs -
              h_fix -
              h_pin -
              sum(g_fc[in_free] * x_fc[in_free])) /
              slope
            lam <- min(max(lam_ex, b_lo), b_hi)
          }
        }
      }
    }
  }

  x_unc <- x_a
  x_unc[fc] <- x_fc + lam * vg_fc
  b_act <- sd_pos & (x_unc < lo_a)
  val_a <- x_a
  val_a[sd_pos] <- x_unc[sd_pos]
  if (any(b_act)) {
    val_a[b_act] <- lo_a[b_act]
  }
  val <- val_a[seq_len(p)]
  disc <- if (has_disc) val_a[[n]] else 0
  list(
    value = val,
    bound_active = b_act[seq_len(p)],
    discrepancy = disc,
    residual = sum(g * val) - disc - rhs,
    feasible = TRUE
  )
}

.rpj_rel_step <- function(cur, nxt) {
  su <- abs(nxt$u)
  su[su < 1] <- 1
  sy <- abs(nxt$y)
  sy[sy < 1] <- 1
  sk <- abs(nxt$k)
  sk[sk < 1] <- 1
  max(
    abs(nxt$u - cur$u) / su,
    abs(nxt$y - cur$y) / sy,
    abs(nxt$k - cur$k) / sk,
    0
  )
}

# -- Policy enforcement & output assembly --------------------------------------

.rpj_apply_policy <- function(
  tbl,
  base_bal,
  solved,
  non_convergence,
  closure,
  max_iter,
  tol,
  schema,
  ctl
) {
  n_rows <- nrow(tbl)
  unconv <- solved$unconv_chains
  n_unconv <- length(unconv)

  if (n_unconv > 0L && non_convergence == "abort") {
    max_rel <- max(vapply(unconv, function(x) x$rel_disc, double(1L)))
    cli::cli_abort(
      c(
        paste0(
          "Bilinear processing reconciliation failed to converge on ",
          "{n_unconv} chain{?s} within {.arg max_outer_iter} = {max_iter}."
        ),
        "*" = paste0(
          "Largest relative coupling discrepancy: ",
          "{formatC(max_rel, format = 'e', digits = 2)} ",
          "(tolerance {.arg outer_tol} = {formatC(tol, format = 'e', digits = 2)})."
        ),
        "i" = paste0(
          "Use {.arg non_convergence = \"discrepancy\"} to retain explicit ",
          "{.field processing_discrepancy} or ",
          "{.arg non_convergence = \"legacy_fallback\"} to revert unconverged chains."
        )
      ),
      class = "whep_j10_non_convergence"
    )
  }

  out <- tbl
  for (cl in schema$cols) {
    out[[cl]] <- solved$out_x[, cl]
  }
  out[["balance_discrepancy"]] <- solved$bal_disc
  out[["balance_residual"]] <- solved$bal_res
  out[["balance_bound_active"]] <- solved$bal_bnd
  out[["balance_feasible"]] <- solved$bal_feas
  out[["method_balance"]] <- rep(paste0("stone_byron_", closure), n_rows)

  method_rec <- rep("bilinear_converged", n_rows)
  proc_disc <- solved$proc_disc
  coef_out <- solved$coef_out

  if (n_unconv > 0L && non_convergence == "discrepancy") {
    for (u in unconv) {
      method_rec[u$rows] <- "bilinear_discrepancy"
    }
  } else if (n_unconv > 0L && non_convergence == "legacy_fallback") {
    max_rel <- max(vapply(unconv, function(x) x$rel_disc, double(1L)))
    fb_cids <- vapply(unconv, function(x) x$chain_id, integer(1L))
    for (u in unconv) {
      for (cl in schema$cols) {
        out[[cl]][u$rows] <- as.numeric(base_bal[[cl]][u$rows])
      }
      out[["balance_discrepancy"]][u$rows] <- as.numeric(
        base_bal[["balance_discrepancy"]][u$rows]
      )
      out[["balance_residual"]][u$rows] <- as.numeric(
        base_bal[["balance_residual"]][u$rows]
      )
      out[["balance_bound_active"]][u$rows] <- as.logical(
        base_bal[["balance_bound_active"]][u$rows]
      )
      out[["balance_feasible"]][u$rows] <- as.logical(
        base_bal[["balance_feasible"]][u$rows]
      )
      proc_disc[u$rows] <- u$base_row_disc
      method_rec[u$rows] <- "legacy_fallback"
    }
    if (nrow(coef_out) > 0L) {
      fb_edges <- coef_out[["processing_chain_id"]] %in% fb_cids
      coef_out[["final_conversion_factor"]][fb_edges] <- coef_out[[
        "initial_conversion_factor"
      ]][fb_edges]
    }
    cli::cli_warn(
      c(
        paste0(
          "Bilinear processing reconciliation did not converge on ",
          "{n_unconv} chain{?s} within {.arg max_outer_iter} = {max_iter}; ",
          "reverting those chain{?s} to the fixed-coefficient balance ",
          "({.val legacy_fallback})."
        ),
        "*" = paste0(
          "Largest unconverged relative coupling discrepancy: ",
          "{formatC(max_rel, format = 'e', digits = 2)}."
        ),
        "i" = paste0(
          "Use {.arg non_convergence = \"discrepancy\"} to keep partial ",
          "reconciliation or {.arg non_convergence = \"abort\"} to fail loudly."
        )
      ),
      class = "whep_j10_legacy_fallback"
    )
  }

  if (ctl$mc_draws > 0L) {
    mc_bal <- reconcile_cbs_balances(
      out[, names(tbl), drop = FALSE],
      closure = closure,
      sd_rel = ctl$sd_rel,
      options = ctl$options
    )
    for (cl in schema$cols) {
      mc_col <- paste0(cl, "_sd_mc")
      out[[mc_col]] <- mc_bal[[mc_col]]
    }
  }

  out[["processing_chain_id"]] <- solved$chain_id
  out[["processing_iter"]] <- solved$iter
  out[["processing_discrepancy"]] <- proc_disc
  out[["converged"]] <- solved$converged
  out[["method_reconcile"]] <- method_rec

  attr(out, "reconciled_coefs") <- coef_out
  out
}

.rpj_empty_coefs_attr <- function() {
  tibble::tibble(
    processing_chain_id = integer(),
    item_cbs_code_to_process = integer(),
    item_cbs_code_processed = integer(),
    initial_conversion_factor = double(),
    final_conversion_factor = double(),
    processing_iter = integer(),
    converged = logical()
  )
}

.rpj_empty_output <- function(tbl, schema, closure, mc_draws) {
  out <- tbl
  out[["balance_discrepancy"]] <- double()
  out[["balance_residual"]] <- double()
  out[["balance_bound_active"]] <- logical()
  out[["balance_feasible"]] <- logical()
  out[["method_balance"]] <- character()
  if (mc_draws > 0L) {
    for (cl in schema$cols) {
      out[[paste0(cl, "_sd_mc")]] <- double()
    }
  }
  out[["processing_chain_id"]] <- integer()
  out[["processing_iter"]] <- integer()
  out[["processing_discrepancy"]] <- double()
  out[["converged"]] <- logical()
  out[["method_reconcile"]] <- character()
  attr(out, "reconciled_coefs") <- .rpj_empty_coefs_attr()
  out
}

# -- Diagnostic helpers --------------------------------------------------------

.rpj_diag_empty <- function(closure, max_iter, tol) {
  summary_tbl <- tibble::tibble(
    n_rows = 0L,
    n_chains = 0L,
    n_converged = 0L,
    n_unconverged = 0L,
    convergence_rate = NA_real_,
    median_iter = NA_real_,
    max_iter_used = 0L,
    total_abs_disc_before = 0,
    total_abs_disc_discrepancy = 0,
    total_abs_disc_legacy = 0,
    max_abs_disc_before = 0,
    max_abs_disc_discrepancy = 0,
    max_abs_disc_legacy = 0,
    n_rows_policy_diff = 0L,
    max_abs_policy_diff = 0,
    legacy_fallback_triggered = FALSE,
    closure = closure,
    max_outer_iter = max_iter,
    outer_tol = tol
  )
  by_policy <- tibble::tibble(
    policy = c("discrepancy", "legacy_fallback"),
    n_chains = c(0L, 0L),
    n_converged = c(0L, 0L),
    n_unconverged = c(0L, 0L),
    convergence_rate = c(NA_real_, NA_real_),
    n_bilinear_converged = c(0L, 0L),
    n_bilinear_discrepancy = c(0L, 0L),
    n_legacy_fallback = c(0L, 0L),
    total_abs_disc_before = c(0, 0),
    total_abs_disc_after = c(0, 0),
    max_abs_disc_after = c(0, 0),
    disc_reduction_pct = c(NA_real_, NA_real_),
    total_abs_balance_disc = c(0, 0),
    max_abs_balance_res = c(0, 0),
    median_iter = c(NA_real_, NA_real_),
    max_iter_used = c(0L, 0L),
    max_abs_shift_from_base = c(0, 0)
  )
  by_chain <- tibble::tibble(
    processing_chain_id = integer(),
    n_items = integer(),
    n_edges = integer(),
    processing_iter = integer(),
    converged = logical(),
    abs_disc_before = double(),
    abs_disc_discrepancy = double(),
    abs_disc_legacy = double(),
    rel_disc_before = double(),
    rel_disc_discrepancy = double(),
    max_abs_policy_diff = double()
  )
  policy_diff <- tibble::tibble(
    item_cbs_code = integer(),
    processing_chain_id = integer(),
    method_discrepancy = character(),
    method_legacy = character(),
    disc_before = double(),
    disc_discrepancy = double(),
    disc_legacy = double(),
    max_elem_diff = double()
  )
  structure(
    list(
      summary = summary_tbl,
      by_policy = by_policy,
      by_chain = by_chain,
      policy_diff = policy_diff
    ),
    class = "whep_processing_reconcile_diag"
  )
}

.rpj_diag_by_chain <- function(
  base_bal,
  base_disc,
  disc_res,
  leg_res,
  schema,
  geo_col
) {
  cids <- disc_res[["processing_chain_id"]]
  valid_rows <- which(!is.na(cids))
  if (length(valid_rows) == 0L) {
    return(tibble::tibble(
      processing_chain_id = integer(),
      n_items = integer(),
      n_edges = integer(),
      processing_iter = integer(),
      converged = logical(),
      abs_disc_before = double(),
      abs_disc_discrepancy = double(),
      abs_disc_legacy = double(),
      rel_disc_before = double(),
      rel_disc_discrepancy = double(),
      max_abs_policy_diff = double()
    ))
  }

  cid_v <- cids[valid_rows]
  n_chains <- max(cid_v)
  # Group rows by chain_id in ascending chain_id order via single O(N) split.
  groups <- split(valid_rows, cid_v)
  valid_cids <- as.integer(names(groups))
  m <- length(valid_cids)

  coef_attr <- attr(disc_res, "reconciled_coefs")
  edge_counts <- if (!is.null(coef_attr) && nrow(coef_attr) > 0L) {
    tabulate(coef_attr[["processing_chain_id"]], nbins = n_chains)[valid_cids]
  } else {
    integer(m)
  }

  has_year <- rlang::has_name(disc_res, "year")
  row_max_diff <- rep(0, nrow(disc_res))
  for (cl in schema$cols) {
    d <- abs(as.numeric(disc_res[[cl]]) - as.numeric(leg_res[[cl]]))
    d[is.na(d)] <- 0
    row_max_diff <- pmax(row_max_diff, d)
  }

  dd_all <- as.numeric(disc_res[["processing_discrepancy"]])
  ld_all <- as.numeric(leg_res[["processing_discrepancy"]])
  prod_b_all <- as.numeric(base_bal[[schema$prod_col]])
  prod_d_all <- as.numeric(disc_res[[schema$prod_col]])
  scale_b_all <- pmax(
    abs(prod_b_all),
    abs(prod_b_all - base_disc),
    1,
    na.rm = TRUE
  )
  scale_d_all <- pmax(
    abs(prod_d_all),
    abs(prod_d_all - dd_all),
    1,
    na.rm = TRUE
  )
  rel_b_all <- abs(base_disc) / scale_b_all
  rel_d_all <- abs(dd_all) / scale_d_all
  iter_all <- as.integer(disc_res[["processing_iter"]])
  conv_all <- as.logical(disc_res[["converged"]])

  first_idx <- vapply(groups, `[[`, integer(1L), 1L)
  n_items <- lengths(groups)
  abs_disc_before <- double(m)
  abs_disc_disc <- double(m)
  abs_disc_leg <- double(m)
  rel_disc_before <- double(m)
  rel_disc_disc <- double(m)
  max_pol_diff <- double(m)

  for (k in seq_len(m)) {
    idx <- groups[[k]]
    abs_disc_before[[k]] <- sum(abs(base_disc[idx]))
    abs_disc_disc[[k]] <- sum(abs(dd_all[idx]))
    abs_disc_leg[[k]] <- sum(abs(ld_all[idx]))
    rel_disc_before[[k]] <- max(rel_b_all[idx])
    rel_disc_disc[[k]] <- max(rel_d_all[idx])
    max_pol_diff[[k]] <- max(row_max_diff[idx])
  }

  out_cols <- list(processing_chain_id = valid_cids)
  if (has_year) {
    out_cols[["year"]] <- disc_res[["year"]][first_idx]
  }
  if (!is.null(geo_col)) {
    out_cols[[geo_col]] <- disc_res[[geo_col]][first_idx]
  }
  out_cols[["n_items"]] <- as.integer(n_items)
  out_cols[["n_edges"]] <- as.integer(edge_counts)
  out_cols[["processing_iter"]] <- iter_all[first_idx]
  out_cols[["converged"]] <- conv_all[first_idx]
  out_cols[["abs_disc_before"]] <- abs_disc_before
  out_cols[["abs_disc_discrepancy"]] <- abs_disc_disc
  out_cols[["abs_disc_legacy"]] <- abs_disc_leg
  out_cols[["rel_disc_before"]] <- rel_disc_before
  out_cols[["rel_disc_discrepancy"]] <- rel_disc_disc
  out_cols[["max_abs_policy_diff"]] <- max_pol_diff

  tibble::new_tibble(out_cols, nrow = m)
}

.rpj_diag_policy_row <- function(policy_name, res, base_bal, schema, by_chain) {
  n_chains <- nrow(by_chain)
  n_conv <- if (n_chains > 0L) sum(by_chain[["converged"]]) else 0L
  n_unconv <- n_chains - n_conv
  conv_rate <- if (n_chains > 0L) n_conv / n_chains else NA_real_

  disc_before <- if (n_chains > 0L) sum(by_chain[["abs_disc_before"]]) else 0
  disc_after_vec <- abs(as.numeric(res[["processing_discrepancy"]]))
  disc_after <- sum(disc_after_vec)
  max_disc_after <- if (length(disc_after_vec) > 0L) max(disc_after_vec) else 0
  red_pct <- if (disc_before > 0) {
    100 * (1 - disc_after / disc_before)
  } else {
    NA_real_
  }

  shifts <- vapply(
    schema$cols,
    function(cl) {
      d <- abs(as.numeric(res[[cl]]) - as.numeric(base_bal[[cl]]))
      if (all(is.na(d))) 0 else max(d, na.rm = TRUE)
    },
    double(1L)
  )

  iters <- if (n_chains > 0L) by_chain[["processing_iter"]] else integer(0L)
  m_vec <- res[["method_reconcile"]]

  tibble::tibble(
    policy = policy_name,
    n_chains = as.integer(n_chains),
    n_converged = as.integer(n_conv),
    n_unconverged = as.integer(n_unconv),
    convergence_rate = conv_rate,
    n_bilinear_converged = as.integer(sum(m_vec == "bilinear_converged")),
    n_bilinear_discrepancy = as.integer(sum(m_vec == "bilinear_discrepancy")),
    n_legacy_fallback = as.integer(sum(m_vec == "legacy_fallback")),
    total_abs_disc_before = disc_before,
    total_abs_disc_after = disc_after,
    max_abs_disc_after = max_disc_after,
    disc_reduction_pct = red_pct,
    total_abs_balance_disc = sum(
      abs(as.numeric(res[["balance_discrepancy"]])),
      na.rm = TRUE
    ),
    max_abs_balance_res = max(
      c(abs(as.numeric(res[["balance_residual"]])), 0),
      na.rm = TRUE
    ),
    median_iter = if (n_chains > 0L) stats::median(iters) else NA_real_,
    max_iter_used = if (n_chains > 0L) max(iters) else 0L,
    max_abs_shift_from_base = max(c(shifts, 0))
  )
}

.rpj_diag_policy_diff <- function(
  base_disc,
  disc_res,
  leg_res,
  schema,
  geo_col
) {
  max_el <- rep(0, nrow(disc_res))
  for (cl in schema$cols) {
    d <- abs(as.numeric(disc_res[[cl]]) - as.numeric(leg_res[[cl]]))
    d[is.na(d)] <- 0
    max_el <- pmax(max_el, d)
  }
  method_diff <- disc_res[["method_reconcile"]] != leg_res[["method_reconcile"]]
  keep <- which(max_el > 1e-9 | method_diff)

  out_list <- list()
  if (rlang::has_name(disc_res, "year")) {
    out_list[["year"]] <- disc_res[["year"]][keep]
  }
  if (!is.null(geo_col)) {
    out_list[[geo_col]] <- disc_res[[geo_col]][keep]
  }
  out_list[["item_cbs_code"]] <- disc_res[["item_cbs_code"]][keep]
  out_list[["processing_chain_id"]] <- disc_res[["processing_chain_id"]][keep]
  out_list[["method_discrepancy"]] <- disc_res[["method_reconcile"]][keep]
  out_list[["method_legacy"]] <- leg_res[["method_reconcile"]][keep]
  out_list[["disc_before"]] <- base_disc[keep]
  out_list[["disc_discrepancy"]] <- as.numeric(
    disc_res[["processing_discrepancy"]][keep]
  )
  out_list[["disc_legacy"]] <- as.numeric(
    leg_res[["processing_discrepancy"]][keep]
  )
  out_list[["max_elem_diff"]] <- max_el[keep]
  tibble::new_tibble(out_list, nrow = length(keep))
}

.rpj_diag_summary <- function(
  n_rows,
  base_disc,
  by_chain,
  by_policy,
  policy_diff,
  closure,
  max_iter,
  tol,
  legacy_warned
) {
  n_chains <- nrow(by_chain)
  n_conv <- if (n_chains > 0L) sum(by_chain[["converged"]]) else 0L
  n_unconv <- n_chains - n_conv
  iters <- if (n_chains > 0L) by_chain[["processing_iter"]] else integer(0L)

  disc_row <- by_policy[by_policy[["policy"]] == "discrepancy", , drop = FALSE]
  leg_row <- by_policy[
    by_policy[["policy"]] == "legacy_fallback",
    ,
    drop = FALSE
  ]

  max_before <- if (length(base_disc) > 0L) {
    max(abs(base_disc))
  } else {
    0
  }
  n_el_diff <- sum(policy_diff[["max_elem_diff"]] > 1e-9)
  max_p_diff <- if (nrow(policy_diff) > 0L) {
    max(policy_diff[["max_elem_diff"]])
  } else {
    0
  }

  tibble::tibble(
    n_rows = as.integer(n_rows),
    n_chains = as.integer(n_chains),
    n_converged = as.integer(n_conv),
    n_unconverged = as.integer(n_unconv),
    convergence_rate = if (n_chains > 0L) n_conv / n_chains else NA_real_,
    median_iter = if (n_chains > 0L) stats::median(iters) else NA_real_,
    max_iter_used = if (n_chains > 0L) max(iters) else 0L,
    total_abs_disc_before = disc_row[["total_abs_disc_before"]],
    total_abs_disc_discrepancy = disc_row[["total_abs_disc_after"]],
    total_abs_disc_legacy = leg_row[["total_abs_disc_after"]],
    max_abs_disc_before = max_before,
    max_abs_disc_discrepancy = disc_row[["max_abs_disc_after"]],
    max_abs_disc_legacy = leg_row[["max_abs_disc_after"]],
    n_rows_policy_diff = as.integer(n_el_diff),
    max_abs_policy_diff = max_p_diff,
    legacy_fallback_triggered = isTRUE(legacy_warned),
    closure = closure,
    max_outer_iter = max_iter,
    outer_tol = tol
  )
}
