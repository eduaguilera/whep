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
    return(.rpj_empty_output(tbl, schema, closure, ctl$mc_draws))
  }

  .rpj_check_unique_keys(tbl, geo_col)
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

  .rpj_apply_policy(
    tbl = tbl,
    base_bal = base_bal,
    solved = solved,
    non_convergence = non_convergence,
    closure = closure,
    max_iter = max_iter,
    tol = tol,
    schema = schema,
    ctl = ctl
  )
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
    return(.rpj_diag_empty(closure, max_iter, tol))
  }
  .rpj_check_unique_keys(tbl, geo_col)

  base_bal <- reconcile_cbs_balances(
    tbl,
    closure = closure,
    sd_rel = ctl$sd_rel,
    options = ctl$inner_opt_no_mc
  )

  disc_res <- do.call(
    reconcile_processing_chain,
    c(
      list(
        cbs_tbl = tbl,
        coef_tbl = coef_tbl,
        max_outer_iter = max_iter,
        outer_tol = tol,
        non_convergence = "discrepancy",
        closure = closure
      ),
      dots
    )
  )

  leg_env <- new.env(parent = emptyenv())
  leg_env$warned <- FALSE
  leg_res <- withCallingHandlers(
    do.call(
      reconcile_processing_chain,
      c(
        list(
          cbs_tbl = tbl,
          coef_tbl = coef_tbl,
          max_outer_iter = max_iter,
          outer_tol = tol,
          non_convergence = "legacy_fallback",
          closure = closure
        ),
        dots
      )
    ),
    whep_j10_legacy_fallback = function(w) {
      leg_env$warned <- TRUE
      invokeRestart("muffleWarning")
    }
  )

  base_disc <- .rpj_base_row_disc(
    base_bal = base_bal,
    disc_res = disc_res,
    coef_norm = coef_norm,
    schema = schema,
    geo_col = geo_col
  )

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
      summary = summary_tbl,
      by_policy = by_policy,
      by_chain = by_chain,
      policy_diff = policy_diff
    ),
    class = "whep_processing_reconcile_diag"
  )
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
  keys <- .rpj_row_key(tbl, key_cols)
  if (anyDuplicated(keys) > 0L) {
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
  skey <- .rpj_row_key(tbl, scope_cols)
  uniq <- unique(skey)
  lapply(uniq, function(k) which(skey == k))
}

.rpj_slice_edges <- function(coef_norm, slice_tbl, schema, geo_col) {
  if (nrow(coef_norm) == 0L) {
    return(coef_norm[0L, , drop = FALSE])
  }
  keep <- rep(TRUE, nrow(coef_norm))
  if (
    rlang::has_name(coef_norm, "year") && rlang::has_name(slice_tbl, "year")
  ) {
    yr_val <- slice_tbl[["year"]][[1L]]
    keep <- keep & !is.na(coef_norm[["year"]]) & (coef_norm[["year"]] == yr_val)
  }
  if (!is.null(geo_col) && rlang::has_name(coef_norm, geo_col)) {
    g_val <- slice_tbl[[geo_col]][[1L]]
    keep <- keep &
      !is.na(coef_norm[[geo_col]]) &
      (as.character(coef_norm[[geo_col]]) == as.character(g_val))
  }
  cand <- coef_norm[keep, , drop = FALSE]
  if (nrow(cand) == 0L) {
    return(cand)
  }

  codes <- as.character(slice_tbl[["item_cbs_code"]])
  p_pos <- match(as.character(cand[["item_cbs_code_to_process"]]), codes)
  d_pos <- match(as.character(cand[["item_cbs_code_processed"]]), codes)
  present <- !is.na(p_pos) & !is.na(d_pos)
  if (!any(present)) {
    return(cand[0L, , drop = FALSE])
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

  cand <- cand[present, , drop = FALSE]
  p_pos <- p_pos[present]
  d_pos <- d_pos[present]
  p_vals <- slice_tbl[[schema$proc_col]][p_pos]
  d_vals <- slice_tbl[[schema$prod_col]][d_pos]
  non_na <- !is.na(p_vals) & !is.na(d_vals)
  cand[non_na, , drop = FALSE]
}

.rpj_connected_chains <- function(edges, slice_codes) {
  n_e <- nrow(edges)
  if (n_e == 0L) {
    return(list())
  }
  code_chr <- as.character(slice_codes)
  p_node <- match(as.character(edges[["item_cbs_code_to_process"]]), code_chr)
  d_node <- match(as.character(edges[["item_cbs_code_processed"]]), code_chr)
  active_nodes <- sort(unique(c(p_node, d_node)))
  visited <- stats::setNames(rep(FALSE, length(active_nodes)), active_nodes)

  chains <- list()
  for (start in active_nodes) {
    st_key <- as.character(start)
    if (visited[[st_key]]) {
      next
    }
    queue <- start
    visited[[st_key]] <- TRUE
    comp_nodes <- integer(0)
    while (length(queue) > 0L) {
      cur <- queue[[1L]]
      queue <- queue[-1L]
      comp_nodes <- c(comp_nodes, cur)
      inc <- which(p_node == cur | d_node == cur)
      nbrs <- unique(c(p_node[inc], d_node[inc]))
      for (nb in nbrs) {
        nb_key <- as.character(nb)
        if (!visited[[nb_key]]) {
          visited[[nb_key]] <- TRUE
          queue <- c(queue, nb)
        }
      }
    }
    comp_nodes <- sort(unique(comp_nodes))
    comp_edges <- which(p_node %in% comp_nodes & d_node %in% comp_nodes)
    chains[[length(chains) + 1L]] <- list(
      local_rows = comp_nodes,
      edge_idx = comp_edges
    )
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
  out_x <- do.call(
    cbind,
    lapply(schema$cols, function(cl) as.numeric(base_bal[[cl]]))
  )
  colnames(out_x) <- schema$cols

  bal_disc <- as.numeric(base_bal[["balance_discrepancy"]])
  bal_res <- as.numeric(base_bal[["balance_residual"]])
  bal_bnd <- as.logical(base_bal[["balance_bound_active"]])
  bal_feas <- as.logical(base_bal[["balance_feasible"]])

  chain_id_vec <- rep(NA_integer_, n_rows)
  iter_vec <- rep(0L, n_rows)
  proc_disc_vec <- rep(0, n_rows)
  conv_vec <- as.logical(base_bal[["balance_feasible"]])
  unconv_chains <- list()
  coef_records <- list()
  chain_counter <- 0L

  for (s_idx in slices) {
    s_tbl <- tbl[s_idx, , drop = FALSE]
    s_edges <- .rpj_slice_edges(coef_norm, s_tbl, schema, geo_col)
    if (nrow(s_edges) == 0L) {
      next
    }
    comps <- .rpj_connected_chains(s_edges, s_tbl[["item_cbs_code"]])
    for (comp in comps) {
      chain_counter <- chain_counter + 1L
      g_rows <- s_idx[comp$local_rows]
      c_edges <- s_edges[comp$edge_idx, , drop = FALSE]
      c_prior <- list(
        x0 = prior$x0[g_rows, , drop = FALSE],
        sd0 = prior$sd0[g_rows, , drop = FALSE],
        rhs = prior$rhs[g_rows]
      )
      fit <- .rpj_solve_one_chain(
        chain_tbl = tbl[g_rows, , drop = FALSE],
        chain_base = base_bal[g_rows, , drop = FALSE],
        chain_prior = c_prior,
        chain_edges = c_edges,
        schema = schema,
        closure = closure,
        max_iter = max_iter,
        tol = tol,
        ctl = ctl
      )

      for (cl in schema$cols) {
        out_x[g_rows, cl] <- as.numeric(fit$bal[[cl]])
      }
      bal_disc[g_rows] <- as.numeric(fit$bal[["balance_discrepancy"]])
      bal_res[g_rows] <- as.numeric(fit$bal[["balance_residual"]])
      bal_bnd[g_rows] <- as.logical(fit$bal[["balance_bound_active"]])
      bal_feas[g_rows] <- as.logical(fit$bal[["balance_feasible"]])

      chain_id_vec[g_rows] <- chain_counter
      iter_vec[g_rows] <- fit$iter
      proc_disc_vec[g_rows] <- fit$row_disc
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

      coef_rec <- tibble::tibble(
        processing_chain_id = rep(chain_counter, nrow(c_edges)),
        item_cbs_code_to_process = c_edges[["item_cbs_code_to_process"]],
        item_cbs_code_processed = c_edges[["item_cbs_code_processed"]],
        initial_conversion_factor = c_edges[["conversion_factor"]],
        final_conversion_factor = fit$k_final,
        processing_iter = rep(fit$iter, nrow(c_edges)),
        converged = rep(fit$converged, nrow(c_edges))
      )
      if (rlang::has_name(s_tbl, "year")) {
        coef_rec[["year"]] <- rep(s_tbl[["year"]][[1L]], nrow(c_edges))
      }
      if (!is.null(geo_col)) {
        coef_rec[[geo_col]] <- rep(s_tbl[[geo_col]][[1L]], nrow(c_edges))
      }
      coef_records[[length(coef_records) + 1L]] <- coef_rec
    }
  }

  coef_out <- if (length(coef_records) > 0L) {
    dplyr::bind_rows(coef_records)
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
    converged = conv_vec,
    unconv_chains = unconv_chains,
    coef_out = coef_out
  )
}

.rpj_solve_one_chain <- function(
  chain_tbl,
  chain_base,
  chain_prior,
  chain_edges,
  schema,
  closure,
  max_iter,
  tol,
  ctl
) {
  codes <- as.character(chain_tbl[["item_cbs_code"]])
  prim_codes <- unique(as.character(chain_edges[["item_cbs_code_to_process"]]))
  der_codes <- unique(as.character(chain_edges[["item_cbs_code_processed"]]))
  p_idx <- match(prim_codes, codes)
  d_idx <- match(der_codes, codes)
  e_p <- match(
    as.character(chain_edges[["item_cbs_code_to_process"]]),
    prim_codes
  )
  e_d <- match(
    as.character(chain_edges[["item_cbs_code_processed"]]),
    der_codes
  )

  k0 <- as.numeric(chain_edges[["conversion_factor"]])
  k_sd <- as.numeric(chain_edges[["coef_sd"]])
  k_lo <- as.numeric(chain_edges[["coef_lower"]])
  k_hi <- as.numeric(chain_edges[["coef_upper"]])

  meta <- list(
    n_rows = nrow(chain_tbl),
    n_p = length(prim_codes),
    n_d = length(der_codes),
    p_idx = p_idx,
    d_idx = d_idx,
    e_p = e_p,
    e_d = e_d,
    k0 = k0,
    k_sd = k_sd,
    k_lo = k_lo,
    k_hi = k_hi,
    k_var_idx = which(k_sd > 0),
    proc_col = schema$proc_col,
    prod_col = schema$prod_col,
    schema = schema
  )

  u_base <- as.numeric(chain_base[[schema$proc_col]][p_idx])
  y_base <- as.numeric(chain_base[[schema$prod_col]][d_idx])
  base_d <- .rpj_chain_disc(u_base, y_base, k0, meta)
  base_row_disc <- rep(0, meta$n_rows)
  base_row_disc[d_idx] <- base_d$disc

  if (base_d$rel_disc <= tol && all(chain_base[["balance_feasible"]])) {
    return(list(
      bal = chain_base,
      k_final = k0,
      iter = 0L,
      row_disc = base_row_disc,
      base_row_disc = base_row_disc,
      rel_disc = base_d$rel_disc,
      converged = TRUE
    ))
  }

  disc_sd <- .rpj_chain_disc_sd(chain_prior$x0, schema, closure, ctl)

  cur <- list(
    bal = chain_base,
    u = u_base,
    y = y_base,
    k = k0,
    clamped = .rpj_clamped_mask(
      chain_base,
      schema,
      chain_prior$sd0,
      p_idx,
      d_idx
    ),
    disc = base_d$disc,
    rel_disc = base_d$rel_disc
  )
  best <- cur
  converged <- FALSE
  iter_done <- 0L

  for (it in seq_len(max_iter)) {
    iter_done <- it
    sys <- .rpj_build_schur_system(
      cur = cur,
      prior = chain_prior,
      disc_sd = disc_sd,
      meta = meta,
      has_disc = closure == "discrepancy"
    )
    fit_sys <- reconcile_balance_multi(
      x0 = sys$x0,
      sd = sys$sd,
      g_mat = sys$g_mat,
      rhs = sys$rhs,
      options = list(lower = sys$lower, upper = sys$upper)
    )
    if (!fit_sys$converged) {
      break
    }

    cand <- .rpj_extract_cand(fit_sys$value, cur$k, meta)
    step <- .rpj_damped_step(
      cur = cur,
      cand = cand,
      chain_base = chain_base,
      chain_prior = chain_prior,
      disc_sd = disc_sd,
      meta = meta,
      closure = closure,
      ctl = ctl
    )
    if (!step$accepted) {
      break
    }

    nxt <- step$state
    rel_step <- .rpj_rel_step(cur, nxt)
    clamp_same <- identical(nxt$clamped, cur$clamped)
    cur <- nxt

    if (
      all(cur$bal[["balance_feasible"]]) &&
        cur$rel_disc <= best$rel_disc + 1e-12
    ) {
      best <- cur
    }

    if (
      cur$rel_disc <= tol &&
        rel_step <= tol &&
        clamp_same &&
        all(cur$bal[["balance_feasible"]])
    ) {
      converged <- TRUE
      best <- cur
      break
    }
  }

  final_state <- if (converged) cur else best
  row_disc <- rep(0, meta$n_rows)
  row_disc[d_idx] <- final_state$disc

  list(
    bal = final_state$bal,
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
  for (e in seq_along(k)) {
    jd <- meta$e_d[[e]]
    implied[[jd]] <- implied[[jd]] + k[[e]] * u[[meta$e_p[[e]]]]
  }
  disc <- y - implied
  scale <- pmax(abs(y), abs(implied), 1)
  list(
    disc = disc,
    implied = implied,
    rel_disc = max(abs(disc) / scale)
  )
}

.rpj_clamped_mask <- function(bal, schema, sd0, p_idx, d_idx) {
  n_rows <- nrow(bal)
  cols <- schema$cols
  n_cols <- length(cols)
  mask <- matrix(FALSE, nrow = n_rows, ncol = n_cols)
  colnames(mask) <- cols
  bnd_row <- as.logical(bal[["balance_bound_active"]])
  row_seq <- seq_len(n_rows)

  for (j in seq_len(n_cols)) {
    if (!is.finite(schema$lower[[j]])) {
      next
    }
    cl <- cols[[j]]
    is_cpl <- (cl == schema$proc_col & row_seq %in% p_idx) |
      (cl == schema$prod_col & row_seq %in% d_idx)
    vals <- as.numeric(bal[[cl]])
    mask[, j] <- !is_cpl &
      bnd_row &
      !is.na(vals) &
      (vals <= schema$lower[[j]] + 1e-12) &
      !is.na(sd0[, j]) &
      (sd0[, j] > 0)
  }
  mask
}

.rpj_chain_disc_sd <- function(x0, schema, closure, ctl) {
  n_rows <- nrow(x0)
  if (closure != "discrepancy") {
    return(rep(0, n_rows))
  }
  x_z <- x0
  x_z[is.na(x_z)] <- 0
  sup_sum <- rowSums(x_z[, schema$is_supply, drop = FALSE])
  scale_ref <- ifelse(
    sup_sum > 0,
    sup_sum,
    pmax(rowSums(abs(x_z)), ctl$sd_floor, 1e-6)
  )
  ctl$discrepancy_rel_sd * scale_ref
}

.rpj_build_schur_system <- function(cur, prior, disc_sd, meta, has_disc) {
  n_rows <- meta$n_rows
  n_p <- meta$n_p
  n_d <- meta$n_d
  n_kv <- length(meta$k_var_idx)
  n_tot <- n_p + n_d + n_rows + n_kv

  schema <- meta$schema
  cols <- schema$cols
  g <- schema$g
  lower_col <- schema$lower
  proc_j <- match(schema$proc_col, cols)
  prod_j <- match(schema$prod_col, cols)

  x0_sys <- numeric(n_tot)
  sd_sys <- numeric(n_tot)
  lo_sys <- rep(0, n_tot)
  hi_sys <- rep(Inf, n_tot)

  x0_sys[seq_len(n_p)] <- prior$x0[meta$p_idx, proc_j]
  sd_sys[seq_len(n_p)] <- prior$sd0[meta$p_idx, proc_j]
  x0_sys[n_p + seq_len(n_d)] <- prior$x0[meta$d_idx, prod_j]
  sd_sys[n_p + seq_len(n_d)] <- prior$sd0[meta$d_idx, prod_j]

  z_off <- n_p + n_d
  for (r in seq_len(n_rows)) {
    other <- rep(TRUE, length(cols))
    if (r %in% meta$p_idx) {
      other[[proc_j]] <- FALSE
    }
    if (r %in% meta$d_idx) {
      other[[prod_j]] <- FALSE
    }
    pres <- other & !is.na(prior$x0[r, ])
    clmp <- pres & cur$clamped[r, ]
    fix_o <- pres & !clmp & (prior$sd0[r, ] == 0)
    free_o <- pres & !clmp & (prior$sd0[r, ] > 0)

    z_fix <- sum(g[fix_o] * prior$x0[r, fix_o]) +
      sum(g[clmp] * lower_col[clmp])
    z0 <- sum(g[free_o] * prior$x0[r, free_o]) + z_fix
    vz <- sum(prior$sd0[r, free_o]^2) + disc_sd[[r]]^2

    if (has_disc) {
      z_lo <- -Inf
      z_hi <- Inf
    } else if (!any(free_o)) {
      z_lo <- z_fix
      z_hi <- z_fix
    } else {
      has_pos <- any(g[free_o] > 0)
      has_neg <- any(g[free_o] < 0)
      has_unb <- any(g[free_o] < 0 & !is.finite(lower_col[free_o]))
      z_lo <- if (has_neg) -Inf else z_fix
      z_hi <- if (has_pos || has_unb) Inf else z_fix
    }

    x0_sys[[z_off + r]] <- z0
    sd_sys[[z_off + r]] <- sqrt(vz)
    lo_sys[[z_off + r]] <- z_lo
    hi_sys[[z_off + r]] <- z_hi
  }

  kv_off <- n_p + n_d + n_rows
  if (n_kv > 0L) {
    kv <- meta$k_var_idx
    x0_sys[kv_off + seq_len(n_kv)] <- meta$k0[kv]
    sd_sys[kv_off + seq_len(n_kv)] <- meta$k_sd[kv]
    lo_sys[kv_off + seq_len(n_kv)] <- meta$k_lo[kv]
    hi_sys[kv_off + seq_len(n_kv)] <- meta$k_hi[kv]
  }

  g_mat <- matrix(0, nrow = n_rows + n_d, ncol = n_tot)
  rhs_sys <- numeric(n_rows + n_d)
  for (r in seq_len(n_rows)) {
    g_mat[r, z_off + r] <- 1
    ip <- match(r, meta$p_idx)
    if (!is.na(ip)) {
      g_mat[r, ip] <- -1
    }
    jd <- match(r, meta$d_idx)
    if (!is.na(jd)) {
      g_mat[r, n_p + jd] <- 1
    }
    rhs_sys[[r]] <- prior$rhs[[r]]
  }

  for (j in seq_len(n_d)) {
    row_c <- n_rows + j
    g_mat[row_c, n_p + j] <- 1
    edges_j <- which(meta$e_d == j)
    rhs_c <- 0
    for (e in edges_j) {
      ip <- meta$e_p[[e]]
      g_mat[row_c, ip] <- g_mat[row_c, ip] - cur$k[[e]]
      if (meta$k_sd[[e]] > 0) {
        ikv <- match(e, meta$k_var_idx)
        g_mat[row_c, kv_off + ikv] <- g_mat[row_c, kv_off + ikv] - cur$u[[ip]]
        rhs_c <- rhs_c - cur$k[[e]] * cur$u[[ip]]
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

.rpj_extract_cand <- function(sol_vec, k_cur, meta) {
  n_p <- meta$n_p
  n_d <- meta$n_d
  u_cand <- sol_vec[seq_len(n_p)]
  y_cand <- sol_vec[n_p + seq_len(n_d)]
  k_cand <- k_cur
  if (length(meta$k_var_idx) > 0L) {
    kv_off <- n_p + n_d + meta$n_rows
    k_cand[meta$k_var_idx] <- sol_vec[kv_off + seq_along(meta$k_var_idx)]
  }
  list(u = u_cand, y = y_cand, k = k_cand)
}

.rpj_damped_step <- function(
  cur,
  cand,
  chain_base,
  chain_prior,
  disc_sd,
  meta,
  closure,
  ctl
) {
  omega <- ctl$damping
  has_var_k <- length(meta$k_var_idx) > 0L
  best_feas <- NULL

  for (bt in seq_len(6L)) {
    u_try <- (1 - omega) * cur$u + omega * cand$u
    y_try <- (1 - omega) * cur$y + omega * cand$y
    k_try <- (1 - omega) * cur$k + omega * cand$k

    inner <- .rpj_eval_inner_balance(
      chain_base = chain_base,
      chain_prior = chain_prior,
      disc_sd = disc_sd,
      meta = meta,
      u_val = u_try,
      y_val = y_try,
      closure = closure
    )
    bal_try <- inner$bal
    if (all(bal_try[["balance_feasible"]])) {
      u_out <- as.numeric(bal_try[[meta$proc_col]][meta$p_idx])
      y_out <- as.numeric(bal_try[[meta$prod_col]][meta$d_idx])
      d_try <- .rpj_chain_disc(u_out, y_out, k_try, meta)
      st_try <- list(
        bal = bal_try,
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
        return(list(accepted = TRUE, state = st_try))
      }
    }
    omega <- omega * 0.5
  }

  if (!is.null(best_feas)) {
    return(list(accepted = TRUE, state = best_feas))
  }
  list(accepted = FALSE, state = cur)
}

.rpj_eval_inner_balance <- function(
  chain_base,
  chain_prior,
  disc_sd,
  meta,
  u_val,
  y_val,
  closure
) {
  schema <- meta$schema
  cols <- schema$cols
  n_rows <- meta$n_rows
  n_cols <- length(cols)
  proc_j <- match(schema$proc_col, cols)
  prod_j <- match(schema$prod_col, cols)
  has_disc <- closure == "discrepancy"

  out_x <- chain_prior$x0
  bal_disc <- double(n_rows)
  bal_res <- double(n_rows)
  bal_bnd <- logical(n_rows)
  bal_feas <- logical(n_rows)
  clamped <- matrix(FALSE, nrow = n_rows, ncol = n_cols)
  colnames(clamped) <- cols

  for (r in seq_len(n_rows)) {
    x_row <- chain_prior$x0[r, ]
    sd_row <- chain_prior$sd0[r, ]
    ip <- match(r, meta$p_idx)
    if (!is.na(ip)) {
      x_row[[proc_j]] <- u_val[[ip]]
      sd_row[[proc_j]] <- 0
    }
    jd <- match(r, meta$d_idx)
    if (!is.na(jd)) {
      x_row[[prod_j]] <- y_val[[jd]]
      sd_row[[prod_j]] <- 0
    }

    pres <- !is.na(x_row)
    opt_r <- list(
      lower = schema$lower[pres],
      upper = rep(Inf, sum(pres)),
      discrepancy_sd = if (has_disc) disc_sd[[r]] else NULL
    )
    fit <- reconcile_balance_block(
      x0 = x_row[pres],
      sd = sd_row[pres],
      g = schema$g[pres],
      rhs = chain_prior$rhs[[r]],
      options = opt_r
    )

    x_out <- x_row
    x_out[pres] <- fit$elements[["value"]]
    out_x[r, ] <- x_out
    bal_disc[[r]] <- fit$discrepancy
    bal_res[[r]] <- fit$residual
    bal_bnd[[r]] <- any(fit$elements[["bound_active"]])
    bal_feas[[r]] <- fit$feasible

    act_row <- logical(n_cols)
    act_row[pres] <- fit$elements[["bound_active"]]
    is_cpl <- rep(FALSE, n_cols)
    if (!is.na(ip)) {
      is_cpl[[proc_j]] <- TRUE
    }
    if (!is.na(jd)) {
      is_cpl[[prod_j]] <- TRUE
    }
    clamped[r, ] <- act_row &
      !is_cpl &
      is.finite(schema$lower) &
      !is.na(chain_prior$sd0[r, ]) &
      (chain_prior$sd0[r, ] > 0)
  }

  bal <- chain_base
  for (j in seq_len(n_cols)) {
    bal[[cols[[j]]]] <- out_x[, j]
  }
  bal[["balance_discrepancy"]] <- bal_disc
  bal[["balance_residual"]] <- bal_res
  bal[["balance_bound_active"]] <- bal_bnd
  bal[["balance_feasible"]] <- bal_feas

  list(bal = bal, clamped = clamped)
}

.rpj_rel_step <- function(cur, nxt) {
  du <- abs(nxt$u - cur$u) / pmax(abs(nxt$u), 1)
  dy <- abs(nxt$y - cur$y) / pmax(abs(nxt$y), 1)
  dk <- abs(nxt$k - cur$k) / pmax(abs(nxt$k), 1)
  max(c(du, dy, dk, 0))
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

.rpj_base_row_disc <- function(base_bal, disc_res, coef_norm, schema, geo_col) {
  n_rows <- nrow(base_bal)
  out_disc <- rep(0, n_rows)
  cids <- disc_res[["processing_chain_id"]]
  valid_cids <- sort(unique(cids[!is.na(cids)]))
  if (length(valid_cids) == 0L) {
    return(out_disc)
  }

  for (cid in valid_cids) {
    rows <- which(cids == cid)
    sub_base <- base_bal[rows, , drop = FALSE]
    edges <- .rpj_slice_edges(coef_norm, sub_base, schema, geo_col)
    if (nrow(edges) == 0L) {
      next
    }
    codes <- as.character(sub_base[["item_cbs_code"]])
    prim <- unique(as.character(edges[["item_cbs_code_to_process"]]))
    der <- unique(as.character(edges[["item_cbs_code_processed"]]))
    p_idx <- match(prim, codes)
    d_idx <- match(der, codes)
    meta <- list(
      n_d = length(der),
      e_p = match(as.character(edges[["item_cbs_code_to_process"]]), prim),
      e_d = match(as.character(edges[["item_cbs_code_processed"]]), der)
    )
    u_b <- as.numeric(sub_base[[schema$proc_col]][p_idx])
    y_b <- as.numeric(sub_base[[schema$prod_col]][d_idx])
    k0 <- as.numeric(edges[["conversion_factor"]])
    d_b <- .rpj_chain_disc(u_b, y_b, k0, meta)
    out_disc[rows[d_idx]] <- d_b$disc
  }
  out_disc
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
  valid_cids <- sort(unique(cids[!is.na(cids)]))
  if (length(valid_cids) == 0L) {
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

  coef_attr <- attr(disc_res, "reconciled_coefs")
  has_year <- rlang::has_name(disc_res, "year")

  rows_list <- lapply(valid_cids, function(cid) {
    idx <- which(cids == cid)
    sub_base <- base_bal[idx, , drop = FALSE]
    sub_disc <- disc_res[idx, , drop = FALSE]
    sub_leg <- leg_res[idx, , drop = FALSE]

    n_e <- if (!is.null(coef_attr) && nrow(coef_attr) > 0L) {
      sum(coef_attr[["processing_chain_id"]] == cid)
    } else {
      0L
    }

    el_diff <- vapply(
      schema$cols,
      function(cl) {
        d <- abs(as.numeric(sub_disc[[cl]]) - as.numeric(sub_leg[[cl]]))
        if (all(is.na(d))) 0 else max(d, na.rm = TRUE)
      },
      double(1L)
    )

    bd <- base_disc[idx]
    dd <- as.numeric(sub_disc[["processing_discrepancy"]])
    ld <- as.numeric(sub_leg[["processing_discrepancy"]])

    prod_b <- as.numeric(sub_base[[schema$prod_col]])
    prod_d <- as.numeric(sub_disc[[schema$prod_col]])
    scale_b <- pmax(abs(prod_b), abs(prod_b - bd), 1, na.rm = TRUE)
    scale_d <- pmax(abs(prod_d), abs(prod_d - dd), 1, na.rm = TRUE)

    rec <- list(processing_chain_id = as.integer(cid))
    if (has_year) {
      rec[["year"]] <- sub_disc[["year"]][[1L]]
    }
    if (!is.null(geo_col)) {
      rec[[geo_col]] <- sub_disc[[geo_col]][[1L]]
    }
    rec[["n_items"]] <- length(idx)
    rec[["n_edges"]] <- as.integer(n_e)
    rec[["processing_iter"]] <- as.integer(sub_disc[["processing_iter"]][[1L]])
    rec[["converged"]] <- as.logical(sub_disc[["converged"]][[1L]])
    rec[["abs_disc_before"]] <- sum(abs(bd))
    rec[["abs_disc_discrepancy"]] <- sum(abs(dd))
    rec[["abs_disc_legacy"]] <- sum(abs(ld))
    rec[["rel_disc_before"]] <- max(abs(bd) / scale_b)
    rec[["rel_disc_discrepancy"]] <- max(abs(dd) / scale_d)
    rec[["max_abs_policy_diff"]] <- max(c(el_diff, 0))
    tibble::as_tibble(rec)
  })
  dplyr::bind_rows(rows_list)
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
  elem_diff_mat <- do.call(
    cbind,
    lapply(schema$cols, function(cl) {
      d <- abs(as.numeric(disc_res[[cl]]) - as.numeric(leg_res[[cl]]))
      d[is.na(d)] <- 0
      d
    })
  )
  max_el <- apply(elem_diff_mat, 1L, max)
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
