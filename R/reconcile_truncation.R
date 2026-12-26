#' Diagnose post-balance truncation uncertainty on commodity balance sheets.
#'
#' @description
#' Quantifies how binding non-negativity constraints (`bound_active == TRUE`)
#' shift post-balance uncertainty when switching from closed-form active-set
#' Stone-Byron GLS (`mc_policy = "manual"`, `mc_draws = 0L`) to opt-in
#' targeted Monte Carlo truncation uncertainty
#' (`mc_policy = "auto_bound_active"`).
#'
#' Under closed-form active-set GLS, any element clamped at a bound receives
#' zero posterior variance (`sd_post = 0`), hiding positive upward spread on
#' near-zero flows and distorting variance transfer to sibling elements
#' (`whep#1773`, J11). Targeted Monte Carlo draws propagate prior uncertainty
#' through the exact bounded solver only on bound-active blocks, leaving
#' reconciled point estimates (`value`) invariant and unconstrained blocks on
#' fast closed-form GLS.
#'
#' @param cbs Wide commodity balance sheet tibble accepted by
#'   [reconcile_cbs_balances()].
#' @param closure Reconciliation closure policy: `"exact"` or `"discrepancy"`.
#' @param sd_rel Optional named numeric vector of relative prior standard
#'   deviations passed to [reconcile_cbs_balances()].
#' @param options Named list of diagnostic options:
#'   - `discrepancy_rel_sd`: Positive numeric relative standard deviation for
#'     the statistical discrepancy under `closure = "discrepancy"`
#'     (default `0.05`).
#'   - `sd_floor`: Non-negative numeric minimum prior standard deviation
#'     (default `1e-3`).
#'   - `auto_mc_draws`: Integer `>= 2L` number of Monte Carlo draws run on
#'     bound-active blocks (default `200L`).
#'   - `seed`: Optional scalar RNG seed (default `NULL`; falls back to
#'     `2026L` for deterministic comparisons).
#'   - `mc_seed`: Optional alias for `seed` (default `NULL`).
#'
#' @return A list of class `"whep_truncation_diag"` with components:
#'   - `summary`: One-row tibble with block counts,
#'     `frac_bound_active_blocks`, `max_abs_point_diff`, `point_invariant`,
#'     `n_gls_zero_mc_pos`, median/p90/max relative shifts in posterior SD and
#'     90% interval width on bound-active vs non-bound-active cells, and
#'     wall-clock timings `elapsed_closed_sec` and `elapsed_auto_mc_sec`.
#'   - `by_stratum`: Four-row tibble comparing `"bound_active_block"`,
#'     `"bound_active_cell"`, `"bound_active_sibling"`, and
#'     `"non_bound_active"` cells.
#'   - `by_element`: Per-CBS-element tibble summarizing clamping counts and
#'     SD / 90% width shifts across feasible blocks.
#'   - `cells`: Cell-level tibble for every feasible present `(row_id, element)`
#'     with closed-form vs targeted-MC SDs, 90% widths, point differences, and
#'     relative shifts.
#'   - `reconciled_closed`: Output of `reconcile_cbs_balances()` under
#'     `mc_policy = "manual"` (`mc_draws = 0L`).
#'   - `reconciled_mc`: Output of `reconcile_cbs_balances()` under
#'     `mc_policy = "auto_bound_active"`.
#'
#' @export
#'
#' @examples
#' cbs <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~food, ~feed,
#'   2010L, "ESP-1800-2025", 2511L,          500,         100,     420,   160,
#'   2010L, "FRA-1945-2025", 2514L,           85,           0,     100,    10
#' )
#' diag <- diagnose_balance_truncation(
#'   cbs,
#'   closure = "exact",
#'   options = list(auto_mc_draws = 80L, mc_seed = 42L)
#' )
#' diag$summary[, c("frac_bound_active_blocks", "max_abs_point_diff")]
#' diag$by_stratum[, c("stratum", "n_cells", "median_rel_shift_sd")]
diagnose_balance_truncation <- function(
  cbs,
  closure = c("exact", "discrepancy"),
  sd_rel = NULL,
  options = list()
) {
  if (!is.data.frame(cbs)) {
    cli::cli_abort("{.arg cbs} must be a data frame or tibble.")
  }
  closure <- rlang::arg_match(closure)
  d_opt <- .rbt_diag_options(options)
  sd_rel_vec <- .rb_resolve_cbs_sd_rel(sd_rel)
  tbl <- .panel_as_tibble(cbs)
  schema <- .rb_cbs_schema(names(tbl))
  if (nrow(tbl) > 0L) {
    .rb_validate_cbs_cols(tbl, schema$cols)
  }
  if (rlang::has_name(tbl, "residuals")) {
    rv_chk <- tbl[["residuals"]]
    if (!is.numeric(rv_chk) || any(is.infinite(rv_chk) | is.nan(rv_chk))) {
      cli::cli_abort(
        "Column {.field residuals} must be finite numeric (or NA)."
      )
    }
  }

  closed_opt <- list(
    discrepancy_rel_sd = d_opt$discrepancy_rel_sd,
    sd_floor = d_opt$sd_floor,
    mc_draws = 0L,
    mc_policy = "manual"
  )
  auto_opt <- list(
    discrepancy_rel_sd = d_opt$discrepancy_rel_sd,
    sd_floor = d_opt$sd_floor,
    mc_draws = 0L,
    mc_policy = "auto_bound_active",
    auto_mc_draws = d_opt$auto_mc_draws,
    mc_seed = d_opt$mc_seed
  )

  t0_cl <- proc.time()[["elapsed"]]
  rec_closed <- reconcile_cbs_balances(
    tbl,
    closure = closure,
    sd_rel = sd_rel,
    options = closed_opt
  )
  elapsed_closed <- proc.time()[["elapsed"]] - t0_cl

  t0_mc <- proc.time()[["elapsed"]]
  rec_mc <- reconcile_cbs_balances(
    tbl,
    closure = closure,
    sd_rel = sd_rel,
    options = auto_opt
  )
  elapsed_mc <- proc.time()[["elapsed"]] - t0_mc

  max_pt_diff <- .rbt_max_point_diff(rec_closed, rec_mc, schema$cols)

  if (nrow(tbl) == 0L) {
    cells <- .rbt_empty_diag_cells()
    by_stratum <- .rbt_build_by_stratum(cells)
    by_element <- .rbt_build_by_element(cells, character())
  } else {
    has_disc <- closure == "discrepancy"
    x_mat <- do.call(cbind, lapply(schema$cols, .rb_extract_col, tbl = tbl))
    sd_mat <- do.call(
      cbind,
      lapply(
        schema$cols,
        .rb_extract_sd_col,
        tbl = tbl,
        sd_rel_vec = sd_rel_vec,
        sd_floor = d_opt$sd_floor
      )
    )
    rhs_vec <- if (rlang::has_name(tbl, "residuals")) {
      rv <- as.numeric(tbl[["residuals"]])
      if (anyNA(rv)) {
        rv[is.na(rv)] <- 0
      }
      rv
    } else {
      rep(0, nrow(tbl))
    }
    prep <- .rb_cbs_prep(x_mat, sd_mat, rhs_vec, schema, has_disc, closed_opt)
    sol_ref <- list(
      out_x = do.call(
        cbind,
        lapply(schema$cols, .rb_extract_col, tbl = rec_closed)
      ),
      feasible = rec_closed[["balance_feasible"]],
      bound_active = rec_closed[["balance_bound_active"]]
    )
    gls_base <- .rbt_closed_cell_gls(prep, sol_ref, schema, has_disc)
    cells <- .rbt_build_diag_cells(prep, rec_closed, rec_mc, gls_base, schema)
    by_stratum <- .rbt_build_by_stratum(cells)
    by_element <- .rbt_build_by_element(cells, schema$cols)
  }

  summary_tbl <- .rbt_build_diag_summary(
    closure = closure,
    d_opt = d_opt,
    rec_closed = rec_closed,
    rec_mc = rec_mc,
    max_pt_diff = max_pt_diff,
    by_stratum = by_stratum,
    elapsed_closed = elapsed_closed,
    elapsed_mc = elapsed_mc
  )

  structure(
    list(
      summary = whep_carry_access(summary_tbl, cbs),
      by_stratum = whep_carry_access(by_stratum, cbs),
      by_element = whep_carry_access(by_element, cbs),
      cells = whep_carry_access(cells, cbs),
      reconciled_closed = rec_closed,
      reconciled_mc = rec_mc
    ),
    class = "whep_truncation_diag"
  )
}

.rbt_default_mc_seed <- function() {
  2026L
}

.rbt_validate_mc_opts <- function(opt) {
  opt$mc_policy <- rlang::arg_match0(
    opt$mc_policy,
    c("manual", "auto_bound_active"),
    arg_nm = "options$mc_policy"
  )

  amc <- opt$auto_mc_draws
  if (
    !is.numeric(amc) ||
      length(amc) != 1L ||
      !is.finite(amc) ||
      amc < 2 ||
      amc != floor(amc) ||
      amc > .Machine$integer.max
  ) {
    cli::cli_abort(
      "{.arg options$auto_mc_draws} must be a single integer >= 2 within integer range."
    )
  }
  opt$auto_mc_draws <- as.integer(amc)

  if (!is.null(opt$seed)) {
    if (
      !is.numeric(opt$seed) ||
        length(opt$seed) != 1L ||
        !is.finite(opt$seed) ||
        opt$seed != trunc(opt$seed) ||
        abs(opt$seed) > .Machine$integer.max
    ) {
      cli::cli_abort(
        "{.arg options$seed} must be a single whole finite number within integer range."
      )
    }
  }
  if (!is.null(opt$mc_seed)) {
    if (
      !is.numeric(opt$mc_seed) ||
        length(opt$mc_seed) != 1L ||
        !is.finite(opt$mc_seed) ||
        opt$mc_seed != trunc(opt$mc_seed) ||
        abs(opt$mc_seed) > .Machine$integer.max
    ) {
      cli::cli_abort(
        "{.arg options$mc_seed} must be a single whole finite number within integer range."
      )
    }
  }
  if (
    !is.null(opt$seed) &&
      !is.null(opt$mc_seed) &&
      as.numeric(opt$seed) != as.numeric(opt$mc_seed)
  ) {
    cli::cli_abort(
      "Conflicting {.arg options$seed} and {.arg options$mc_seed} values."
    )
  }

  opt$eff_seed <- if (!is.null(opt$mc_seed)) opt$mc_seed else opt$seed

  if (identical(opt$mc_policy, "auto_bound_active") && opt$mc_draws > 0L) {
    cli::cli_abort(
      "Use {.arg options$auto_mc_draws} instead of {.arg options$mc_draws} when {.code mc_policy = \"auto_bound_active\"}."
    )
  }
  opt
}

.rbt_auto_seed <- function(opt) {
  if (!is.null(opt$eff_seed)) opt$eff_seed else .rbt_default_mc_seed()
}

.rbt_gls_intervals <- function(val, sd, lo, hi) {
  z90 <- stats::qnorm(0.95)
  q05 <- pmax(lo, pmin(hi, val - z90 * sd))
  q95 <- pmax(lo, pmin(hi, val + z90 * sd))
  list(q05 = unname(q05), q95 = unname(q95))
}

.rbt_mc_vec_bounded <- function(
  x_fc,
  g_fc,
  v_fc,
  vg_fc,
  lo_fc,
  hi_fc,
  rhs,
  h_fix,
  lam_init
) {
  n_fc <- nrow(x_fc)
  n_out <- ncol(x_fc)
  gv2_fc <- g_fc * g_fc * v_fc
  lam <- lam_init
  lam_lo <- rep(-Inf, n_out)
  lam_hi <- rep(Inf, n_out)
  out <- matrix(NA_real_, nrow = n_fc, ncol = n_out)
  done <- logical(n_out)
  act <- seq_len(n_out)
  scale_ref <- pmax.int(1, abs(rhs), colSums(abs(g_fc * x_fc)) + abs(h_fix))
  tol <- 1e-12 * scale_ref
  has_lo <- any(is.finite(lo_fc))
  has_hi <- any(is.finite(hi_fc))
  lo_zero_only <- has_lo && all(lo_fc == 0 | lo_fc == -Inf)

  for (iter in seq_len(15L)) {
    n_act <- length(act)
    xa <- if (iter == 1L) x_fc else x_fc[, act, drop = FALSE]
    la <- if (iter == 1L) lam else lam[act]
    xu <- xa + tcrossprod(vg_fc, la)
    xc <- xu
    if (lo_zero_only) {
      below <- xc < lo_fc
      if (any(below)) {
        xc[below] <- 0
      }
    } else if (has_lo) {
      xc <- pmax.int(xc, lo_fc)
      dim(xc) <- c(n_fc, n_act)
    }
    if (has_hi) {
      xc <- pmin.int(xc, hi_fc)
      dim(xc) <- c(n_fc, n_act)
    }
    r <- h_fix + as.numeric(crossprod(g_fc, xc)) - rhs

    tol_act <- if (iter == 1L) tol else tol[act]
    ok <- is.finite(r) & (abs(r) <= tol_act)
    if (any(ok)) {
      ok_idx <- act[ok]
      out[, ok_idx] <- xc[, ok, drop = FALSE]
      done[ok_idx] <- TRUE
    }
    rem <- !ok
    if (!any(rem)) {
      break
    }

    act <- act[rem]
    r_rem <- r[rem]
    la_rem <- la[rem]
    xu_rem <- xu[, rem, drop = FALSE]

    neg <- r_rem < 0
    pos <- r_rem > 0
    if (any(neg)) {
      an <- act[neg]
      lam_lo[an] <- pmax.int(lam_lo[an], la_rem[neg])
    }
    if (any(pos)) {
      ap <- act[pos]
      lam_hi[ap] <- pmin.int(lam_hi[ap], la_rem[pos])
    }

    in_free <- if (has_lo && has_hi) {
      (xu_rem > lo_fc) & (xu_rem < hi_fc)
    } else if (has_lo) {
      xu_rem > lo_fc
    } else if (has_hi) {
      xu_rem < hi_fc
    } else {
      matrix(TRUE, nrow = n_fc, ncol = length(act))
    }
    slope <- as.numeric(crossprod(gv2_fc, in_free))
    can_nwt <- is.finite(slope) & (slope > 1e-15)
    lam_next <- rep(NA_real_, length(act))
    if (any(can_nwt)) {
      lam_next[can_nwt] <- la_rem[can_nwt] - r_rem[can_nwt] / slope[can_nwt]
    }

    llo <- lam_lo[act]
    lhi <- lam_hi[act]
    bad_step <- !is.finite(lam_next) |
      (is.finite(llo) & lam_next <= llo) |
      (is.finite(lhi) & lam_next >= lhi)
    if (any(bad_step)) {
      bi <- which(bad_step)
      both_fin <- is.finite(llo[bi]) & is.finite(lhi[bi])
      if (any(both_fin)) {
        bf <- bi[both_fin]
        lam_next[bf] <- 0.5 * (llo[bf] + lhi[bf])
      }
      one_side <- !both_fin
      if (any(one_side)) {
        osi <- bi[one_side]
        step_sz <- pmax.int(1, abs(la_rem[osi])) * 2
        sgn <- rep(-1, length(osi))
        sgn[r_rem[osi] < 0] <- 1
        lam_next[osi] <- la_rem[osi] + sgn * step_sz
      }
    }
    lam[act] <- lam_next
  }

  list(x = out, done = done)
}

.rbt_block_auto_output <- function(x0, sd, g, rhs, opt, core) {
  p <- length(x0)
  mc_triggered <- isTRUE(core$feasible) && any(core$bound_active)

  if (mc_triggered) {
    opt_mc <- opt
    opt_mc$mc_draws <- opt$auto_mc_draws
    opt_mc$eff_seed <- .rbt_auto_seed(opt)
    opt_mc$seed <- opt_mc$eff_seed
    mc <- .rb_block_mc_dispatch(x0, sd, g, rhs, opt_mc, TRUE)
    sd_post_eff <- mc$sd_mc
    sd_mc_vec <- mc$sd_mc
    q05_vec <- mc$q05
    q95_vec <- mc$q95
    unc_method <- "mc_truncated"
    draws_used <- opt$auto_mc_draws
  } else if (isTRUE(core$feasible)) {
    iv <- .rbt_gls_intervals(core$value, core$sd_post, opt$lower, opt$upper)
    sd_post_eff <- core$sd_post
    sd_mc_vec <- rep(NA_real_, p)
    q05_vec <- iv$q05
    q95_vec <- iv$q95
    unc_method <- "gls_closed_form"
    draws_used <- 0L
  } else {
    na_vec <- rep(NA_real_, p)
    sd_post_eff <- core$sd_post
    sd_mc_vec <- na_vec
    q05_vec <- na_vec
    q95_vec <- na_vec
    unc_method <- "infeasible"
    draws_used <- 0L
  }

  elements <- tibble::new_tibble(
    list(
      index = seq_len(p),
      x0 = x0,
      value = core$value,
      adjustment = core$value - x0,
      sd_prior = sd,
      sd_post = sd_post_eff,
      sd_post_gls = core$sd_post,
      bound_active = core$bound_active,
      sd_mc = sd_mc_vec,
      q05 = q05_vec,
      q95 = q95_vec,
      mc_triggered = rep(mc_triggered, p),
      uncertainty_method = rep(unc_method, p)
    ),
    nrow = p
  )

  structure(
    list(
      elements = elements,
      discrepancy = core$discrepancy,
      feasible = core$feasible,
      residual = core$residual,
      lambda = core$lambda,
      mc_triggered = mc_triggered,
      uncertainty_method = unc_method,
      mc_draws_used = draws_used
    ),
    class = "whep_balance_fit"
  )
}

.rbt_cbs_uncon_gls <- function(prep, sol, schema, has_disc, idx) {
  n_sub <- length(idx)
  p <- length(schema$cols)
  if (n_sub == 0L) {
    empty_m <- matrix(double(), nrow = 0L, ncol = p)
    return(list(sd_post = empty_m, q05 = empty_m, q95 = empty_m))
  }

  v_sub <- prep$v_mat[idx, , drop = FALSE]
  val_sub <- sol$out_x[idx, , drop = FALSE]
  denom <- rowSums(v_sub)
  if (has_disc) {
    denom <- denom + prep$v_disc[idx]
  }

  v_post <- matrix(0, nrow = n_sub, ncol = p)
  pos_d <- denom > 0
  if (any(pos_d)) {
    vp <- v_sub[pos_d, , drop = FALSE]
    dp <- denom[pos_d]
    v_post[pos_d, ] <- pmax(vp * (1 - vp / dp), 0)
  }
  sd_post <- sqrt(v_post)

  z90 <- stats::qnorm(0.95)
  lo_mat <- matrix(schema$lower, nrow = n_sub, ncol = p, byrow = TRUE)
  q05 <- pmax(lo_mat, val_sub - z90 * sd_post)
  q95 <- val_sub + z90 * sd_post

  if (prep$any_na) {
    na_m <- !prep$pres_mat[idx, , drop = FALSE]
    if (any(na_m)) {
      sd_post[na_m] <- NA_real_
      q05[na_m] <- NA_real_
      q95[na_m] <- NA_real_
    }
  }

  list(sd_post = sd_post, q05 = q05, q95 = q95)
}

.rbt_cbs_auto_mc_rows <- function(prep, schema, has_disc, opt, idx) {
  n_sub <- length(idx)
  p <- length(schema$cols)
  sd_mc <- matrix(NA_real_, nrow = n_sub, ncol = p)
  q05 <- matrix(NA_real_, nrow = n_sub, ncol = p)
  q95 <- matrix(NA_real_, nrow = n_sub, ncol = p)
  if (n_sub == 0L) {
    return(list(sd_mc = sd_mc, q05 = q05, q95 = q95))
  }

  eff_seed <- .rbt_auto_seed(opt)
  any_na <- isTRUE(prep$any_na)
  upper_all <- rep(Inf, p)
  opt_base <- list(
    lower = schema$lower,
    upper = upper_all,
    discrepancy_sd = NULL,
    mc_draws = opt$auto_mc_draws,
    seed = NULL
  )
  withr::with_preserve_seed({
    set.seed(eff_seed)
    if (!any_na) {
      for (k in seq_len(n_sub)) {
        i <- idx[[k]]
        if (has_disc) {
          opt_base$discrepancy_sd <- prep$disc_sd[i]
        }
        mc <- .rb_block_mc_run(
          x0 = prep$x_mat[i, ],
          sd = prep$sd_mat[i, ],
          g = schema$g,
          rhs = prep$rhs_vec[i],
          opt = opt_base
        )
        sd_mc[k, ] <- mc$sd_mc
        q05[k, ] <- mc$q05
        q95[k, ] <- mc$q95
      }
    } else {
      for (k in seq_len(n_sub)) {
        i <- idx[[k]]
        x_row <- prep$x_mat[i, ]
        sd_row <- prep$sd_mat[i, ]
        pres <- !is.na(x_row)
        opt_row <- list(
          lower = schema$lower[pres],
          upper = rep(Inf, sum(pres)),
          discrepancy_sd = if (has_disc) prep$disc_sd[i] else NULL,
          mc_draws = opt$auto_mc_draws,
          seed = NULL
        )
        mc <- .rb_block_mc_run(
          x0 = x_row[pres],
          sd = sd_row[pres],
          g = schema$g[pres],
          rhs = prep$rhs_vec[i],
          opt = opt_row
        )
        sd_mc[k, pres] <- mc$sd_mc
        q05[k, pres] <- mc$q05
        q95[k, pres] <- mc$q95
      }
    }
  })

  list(sd_mc = sd_mc, q05 = q05, q95 = q95)
}

.rbt_cbs_auto_uncertainty <- function(tbl, prep, sol, schema, has_disc, opt) {
  n_rows <- prep$n_rows
  cols <- schema$cols
  p <- length(cols)

  triggered <- sol$feasible & sol$bound_active
  uncon <- sol$feasible & !sol$bound_active
  unc_method <- ifelse(
    triggered,
    "mc_truncated",
    ifelse(sol$feasible, "gls_closed_form", "infeasible")
  )

  sd_post_mat <- matrix(NA_real_, nrow = n_rows, ncol = p)
  sd_mc_mat <- matrix(NA_real_, nrow = n_rows, ncol = p)
  q05_mat <- matrix(NA_real_, nrow = n_rows, ncol = p)
  q95_mat <- matrix(NA_real_, nrow = n_rows, ncol = p)

  uncon_idx <- which(uncon)
  if (length(uncon_idx) > 0L) {
    gls <- .rbt_cbs_uncon_gls(prep, sol, schema, has_disc, uncon_idx)
    sd_post_mat[uncon_idx, ] <- gls$sd_post
    q05_mat[uncon_idx, ] <- gls$q05
    q95_mat[uncon_idx, ] <- gls$q95
  }

  trig_idx <- which(triggered)
  if (length(trig_idx) > 0L) {
    mc <- .rbt_cbs_auto_mc_rows(prep, schema, has_disc, opt, trig_idx)
    sd_post_mat[trig_idx, ] <- mc$sd_mc
    sd_mc_mat[trig_idx, ] <- mc$sd_mc
    q05_mat[trig_idx, ] <- mc$q05
    q95_mat[trig_idx, ] <- mc$q95
  }

  tbl$balance_mc_triggered <- triggered
  tbl$uncertainty_method <- unc_method
  for (j in seq_len(p)) {
    col <- cols[[j]]
    tbl[[paste0(col, "_sd_post")]] <- sd_post_mat[, j]
    tbl[[paste0(col, "_sd_mc")]] <- sd_mc_mat[, j]
    tbl[[paste0(col, "_q05")]] <- q05_mat[, j]
    tbl[[paste0(col, "_q95")]] <- q95_mat[, j]
  }
  tbl
}

.rbt_cbs_empty_auto <- function(tbl, elem_cols) {
  tbl$balance_mc_triggered <- logical()
  tbl$uncertainty_method <- character()
  for (col in elem_cols) {
    tbl[[paste0(col, "_sd_post")]] <- double()
    tbl[[paste0(col, "_sd_mc")]] <- double()
    tbl[[paste0(col, "_q05")]] <- double()
    tbl[[paste0(col, "_q95")]] <- double()
  }
  tbl
}

.rbt_diag_options <- function(options) {
  defaults <- list(
    discrepancy_rel_sd = 0.05,
    sd_floor = 1e-3,
    auto_mc_draws = 200L,
    seed = NULL,
    mc_seed = NULL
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

  opt$mc_policy <- "auto_bound_active"
  opt$mc_draws <- 0L
  opt <- .rbt_validate_mc_opts(opt)
  opt$discrepancy_rel_sd <- as.numeric(dr)
  opt$sd_floor <- as.numeric(sf)
  opt$mc_seed <- .rbt_auto_seed(opt)
  opt
}

.rbt_closed_cell_gls <- function(prep, sol, schema, has_disc) {
  n_rows <- prep$n_rows
  p <- length(schema$cols)

  sd_post <- matrix(NA_real_, nrow = n_rows, ncol = p)
  q05 <- matrix(NA_real_, nrow = n_rows, ncol = p)
  q95 <- matrix(NA_real_, nrow = n_rows, ncol = p)
  cell_ba <- matrix(NA, nrow = n_rows, ncol = p)

  uncon_idx <- which(sol$feasible & !sol$bound_active)
  if (length(uncon_idx) > 0L) {
    gls <- .rbt_cbs_uncon_gls(prep, sol, schema, has_disc, uncon_idx)
    sd_post[uncon_idx, ] <- gls$sd_post
    q05[uncon_idx, ] <- gls$q05
    q95[uncon_idx, ] <- gls$q95
    ba_u <- matrix(FALSE, nrow = length(uncon_idx), ncol = p)
    if (prep$any_na) {
      ba_u[!prep$pres_mat[uncon_idx, , drop = FALSE]] <- NA
    }
    cell_ba[uncon_idx, ] <- ba_u
  }

  ba_idx <- which(sol$feasible & sol$bound_active)
  for (i in ba_idx) {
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
    iv <- .rbt_gls_intervals(
      core$value,
      core$sd_post,
      opt_row$lower,
      opt_row$upper
    )
    sd_post[i, pres] <- core$sd_post
    q05[i, pres] <- iv$q05
    q95[i, pres] <- iv$q95
    cell_ba[i, pres] <- core$bound_active
  }

  list(
    sd_post = sd_post,
    q05 = q05,
    q95 = q95,
    cell_bound_active = cell_ba
  )
}

.rbt_empty_diag_cells <- function() {
  tibble::tibble(
    row_id = integer(),
    element = character(),
    block_bound_active = logical(),
    cell_bound_active = logical(),
    mc_triggered = logical(),
    uncertainty_method = character(),
    value_closed = double(),
    value_mc = double(),
    abs_diff_value = double(),
    sd_prior = double(),
    sd_closed = double(),
    sd_mc = double(),
    abs_shift_sd = double(),
    signed_shift_sd = double(),
    rel_shift_sd = double(),
    rel_shift_sd_prior = double(),
    width90_closed = double(),
    width90_mc = double(),
    abs_shift_width90 = double(),
    signed_shift_width90 = double(),
    rel_shift_width90 = double(),
    gls_zero_mc_pos = logical()
  )
}

.rbt_build_diag_cells <- function(prep, rec_closed, rec_mc, gls_base, schema) {
  feas_idx <- which(rec_closed[["balance_feasible"]])
  if (length(feas_idx) == 0L) {
    return(.rbt_empty_diag_cells())
  }

  cols <- schema$cols
  n_feas <- length(feas_idx)
  p <- length(cols)

  if (prep$any_na) {
    pres_f <- prep$pres_mat[feas_idx, , drop = FALSE]
    arr <- which(pres_f, arr.ind = TRUE)
    if (nrow(arr) == 0L) {
      return(.rbt_empty_diag_cells())
    }
    ord <- order(arr[, 1L], arr[, 2L], method = "radix")
    r_loc <- arr[ord, 1L]
    c_idx <- arr[ord, 2L]
  } else {
    r_loc <- rep(seq_len(n_feas), each = p)
    c_idx <- rep.int(seq_len(p), n_feas)
  }
  lin <- (c_idx - 1L) * n_feas + r_loc
  row_id <- feas_idx[r_loc]

  val_cl_m <- .rbt_extract_sub_mat(rec_closed, cols, feas_idx, "")
  val_mc_m <- .rbt_extract_sub_mat(rec_mc, cols, feas_idx, "")
  sd_mc_m <- .rbt_extract_sub_mat(rec_mc, cols, feas_idx, "_sd_post")
  q05_mc_m <- .rbt_extract_sub_mat(rec_mc, cols, feas_idx, "_q05")
  q95_mc_m <- .rbt_extract_sub_mat(rec_mc, cols, feas_idx, "_q95")

  val_closed <- val_cl_m[lin]
  val_mc <- val_mc_m[lin]
  sd_prior <- prep$sd_mat[feas_idx, , drop = FALSE][lin]
  sd_closed <- gls_base$sd_post[feas_idx, , drop = FALSE][lin]
  sd_mc <- sd_mc_m[lin]
  w_closed <- gls_base$q95[feas_idx, , drop = FALSE][lin] -
    gls_base$q05[feas_idx, , drop = FALSE][lin]
  w_mc <- q95_mc_m[lin] - q05_mc_m[lin]

  n_c <- length(row_id)
  signed_sd <- sd_mc - sd_closed
  abs_sd <- abs(signed_sd)
  rel_sd <- rep(NA_real_, n_c)
  pos_sc <- sd_closed > 0
  rel_sd[pos_sc] <- abs_sd[pos_sc] / sd_closed[pos_sc]
  rel_sd[!pos_sc & (sd_mc == 0)] <- 0
  rel_sd_prior <- numeric(n_c)
  pos_sp <- sd_prior > 0
  rel_sd_prior[pos_sp] <- abs_sd[pos_sp] / sd_prior[pos_sp]

  signed_w <- w_mc - w_closed
  abs_w <- abs(signed_w)
  rel_w <- rep(NA_real_, n_c)
  pos_wc <- w_closed > 0
  rel_w[pos_wc] <- abs_w[pos_wc] / w_closed[pos_wc]
  rel_w[!pos_wc & (w_mc == 0)] <- 0

  tibble::new_tibble(
    list(
      row_id = as.integer(row_id),
      element = cols[c_idx],
      block_bound_active = rec_closed[["balance_bound_active"]][row_id],
      cell_bound_active = gls_base$cell_bound_active[
        feas_idx,
        ,
        drop = FALSE
      ][lin],
      mc_triggered = rec_mc[["balance_mc_triggered"]][row_id],
      uncertainty_method = rec_mc[["uncertainty_method"]][row_id],
      value_closed = val_closed,
      value_mc = val_mc,
      abs_diff_value = abs(val_mc - val_closed),
      sd_prior = sd_prior,
      sd_closed = sd_closed,
      sd_mc = sd_mc,
      abs_shift_sd = abs_sd,
      signed_shift_sd = signed_sd,
      rel_shift_sd = rel_sd,
      rel_shift_sd_prior = rel_sd_prior,
      width90_closed = w_closed,
      width90_mc = w_mc,
      abs_shift_width90 = abs_w,
      signed_shift_width90 = signed_w,
      rel_shift_width90 = rel_w,
      gls_zero_mc_pos = (sd_closed == 0) & (sd_mc > 0)
    ),
    nrow = length(row_id)
  )
}

.rbt_safe_quantiles <- function(x) {
  ok <- x[is.finite(x)]
  if (length(ok) == 0L) {
    return(c(med = NA_real_, p90 = NA_real_, max = NA_real_))
  }
  qs <- stats::quantile(ok, probs = c(0.5, 0.9), names = FALSE)
  c(med = qs[[1L]], p90 = qs[[2L]], max = max(ok))
}

.rbt_summarise_subset <- function(cells, mask, key_name, key_val) {
  idx <- which(mask)
  q_abs_sd <- .rbt_safe_quantiles(cells[["abs_shift_sd"]][idx])
  q_rel_sd <- .rbt_safe_quantiles(cells[["rel_shift_sd"]][idx])
  q_rel_pr <- .rbt_safe_quantiles(cells[["rel_shift_sd_prior"]][idx])
  q_abs_w <- .rbt_safe_quantiles(cells[["abs_shift_width90"]][idx])
  q_rel_w <- .rbt_safe_quantiles(cells[["rel_shift_width90"]][idx])

  out <- list(
    n_cells = as.integer(length(idx)),
    n_gls_zero_mc_pos = as.integer(
      sum(cells[["gls_zero_mc_pos"]][idx], na.rm = TRUE)
    ),
    median_abs_shift_sd = q_abs_sd[["med"]],
    p90_abs_shift_sd = q_abs_sd[["p90"]],
    max_abs_shift_sd = q_abs_sd[["max"]],
    median_rel_shift_sd = q_rel_sd[["med"]],
    p90_rel_shift_sd = q_rel_sd[["p90"]],
    max_rel_shift_sd = q_rel_sd[["max"]],
    median_rel_shift_sd_prior = q_rel_pr[["med"]],
    p90_rel_shift_sd_prior = q_rel_pr[["p90"]],
    max_rel_shift_sd_prior = q_rel_pr[["max"]],
    median_abs_shift_width90 = q_abs_w[["med"]],
    p90_abs_shift_width90 = q_abs_w[["p90"]],
    max_abs_shift_width90 = q_abs_w[["max"]],
    median_rel_shift_width90 = q_rel_w[["med"]],
    p90_rel_shift_width90 = q_rel_w[["p90"]],
    max_rel_shift_width90 = q_rel_w[["max"]]
  )
  out <- c(stats::setNames(list(key_val), key_name), out)
  tibble::new_tibble(out, nrow = 1L)
}

.rbt_build_by_stratum <- function(cells) {
  ba_blk <- cells[["block_bound_active"]]
  ba_cel <- cells[["cell_bound_active"]]
  rows <- list(
    .rbt_summarise_subset(cells, ba_blk, "stratum", "bound_active_block"),
    .rbt_summarise_subset(cells, ba_cel, "stratum", "bound_active_cell"),
    .rbt_summarise_subset(
      cells,
      ba_blk & !ba_cel,
      "stratum",
      "bound_active_sibling"
    ),
    .rbt_summarise_subset(cells, !ba_blk, "stratum", "non_bound_active")
  )
  dplyr::bind_rows(rows)
}

.rbt_extract_sub_mat <- function(tbl, cols, idx, suffix) {
  n_sub <- length(idx)
  p <- length(cols)
  mat <- matrix(NA_real_, nrow = n_sub, ncol = p)
  for (j in seq_len(p)) {
    mat[, j] <- as.numeric(tbl[[paste0(cols[[j]], suffix)]][idx])
  }
  mat
}

.rbt_elem_summary_row <- function(el, cells) {
  mask <- cells[["element"]] == el
  row <- .rbt_summarise_subset(cells, mask, "element", el)
  row$n_bound_active_cells <- as.integer(
    sum(cells[["cell_bound_active"]][mask], na.rm = TRUE)
  )
  row
}

.rbt_build_by_element <- function(cells, elem_cols) {
  if (length(elem_cols) == 0L) {
    empty_row <- .rbt_summarise_subset(cells, logical(0L), "element", "")
    empty_row$n_bound_active_cells <- integer(1L)
    out <- dplyr::relocate(
      empty_row,
      "n_bound_active_cells",
      .after = "n_cells"
    )
    return(out[0L, ])
  }
  rows <- lapply(elem_cols, .rbt_elem_summary_row, cells = cells)
  out <- dplyr::bind_rows(rows)
  dplyr::relocate(out, "n_bound_active_cells", .after = "n_cells")
}

.rbt_max_point_diff <- function(rec_closed, rec_mc, cols) {
  check_cols <- c(cols, "balance_discrepancy", "balance_residual")
  max_d <- 0
  for (col in check_cols) {
    v1 <- as.numeric(rec_closed[[col]])
    v2 <- as.numeric(rec_mc[[col]])
    if (!identical(is.na(v1), is.na(v2))) {
      return(Inf)
    }
    ok <- !is.na(v1)
    if (any(ok)) {
      d <- max(abs(v2[ok] - v1[ok]))
      if (d > max_d) {
        max_d <- d
      }
    }
  }
  max_d
}

.rbt_build_diag_summary <- function(
  closure,
  d_opt,
  rec_closed,
  rec_mc,
  max_pt_diff,
  by_stratum,
  elapsed_closed,
  elapsed_mc
) {
  n_blocks <- nrow(rec_closed)
  feas <- rec_closed[["balance_feasible"]]
  ba <- rec_closed[["balance_bound_active"]]
  trig <- rec_mc[["balance_mc_triggered"]]

  n_feas <- as.integer(sum(feas, na.rm = TRUE))
  n_ba <- as.integer(sum(feas & ba, na.rm = TRUE))
  n_trig <- as.integer(sum(trig, na.rm = TRUE))
  frac_ba <- if (n_feas > 0L) n_ba / n_feas else NA_real_

  ba_blk_row <- by_stratum[by_stratum[["stratum"]] == "bound_active_block", ]
  ba_cel_row <- by_stratum[by_stratum[["stratum"]] == "bound_active_cell", ]
  non_ba_row <- by_stratum[by_stratum[["stratum"]] == "non_bound_active", ]

  tibble::tibble(
    closure = closure,
    auto_mc_draws = d_opt$auto_mc_draws,
    mc_seed = d_opt$mc_seed,
    n_blocks = as.integer(n_blocks),
    n_feasible = n_feas,
    n_bound_active_blocks = n_ba,
    frac_bound_active_blocks = frac_ba,
    n_mc_triggered_blocks = n_trig,
    max_abs_point_diff = max_pt_diff,
    point_invariant = is.finite(max_pt_diff) && max_pt_diff <= 1e-12,
    n_cells_bound_active = ba_cel_row[["n_cells"]],
    n_gls_zero_mc_pos = ba_cel_row[["n_gls_zero_mc_pos"]],
    median_rel_shift_sd_bound_active = ba_blk_row[["median_rel_shift_sd"]],
    p90_rel_shift_sd_bound_active = ba_blk_row[["p90_rel_shift_sd"]],
    max_rel_shift_sd_bound_active = ba_blk_row[["max_rel_shift_sd"]],
    median_rel_shift_sd_prior_clamped = ba_cel_row[[
      "median_rel_shift_sd_prior"
    ]],
    p90_rel_shift_sd_prior_clamped = ba_cel_row[["p90_rel_shift_sd_prior"]],
    max_rel_shift_sd_prior_clamped = ba_cel_row[["max_rel_shift_sd_prior"]],
    median_rel_shift_width90_bound_active = ba_blk_row[[
      "median_rel_shift_width90"
    ]],
    p90_rel_shift_width90_bound_active = ba_blk_row[["p90_rel_shift_width90"]],
    max_rel_shift_width90_bound_active = ba_blk_row[["max_rel_shift_width90"]],
    median_rel_shift_sd_non_bound_active = non_ba_row[["median_rel_shift_sd"]],
    max_rel_shift_sd_non_bound_active = non_ba_row[["max_rel_shift_sd"]],
    median_rel_shift_width90_non_bound_active = non_ba_row[[
      "median_rel_shift_width90"
    ]],
    max_rel_shift_width90_non_bound_active = non_ba_row[[
      "max_rel_shift_width90"
    ]],
    elapsed_closed_sec = as.numeric(elapsed_closed),
    elapsed_auto_mc_sec = as.numeric(elapsed_mc)
  )
}
