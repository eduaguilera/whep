.rbt_test_mixed_cbs <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code,
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~other_uses,
    ~stock_addition,
    # Unconstrained interior row (balanced)
    2010L, "ESP-1800-2025", 2511L, 5000, 1000, 50, 500, 3000, 1500, 200, 500, 300, 50,
    # Unconstrained interior row (mild imbalance, all strictly positive)
    2010L, "FRA-1945-2025", 2514L, 3000, 500, 40, 200, 2000, 800, 100, 200, 100, 40,
    # Bound-active row: small feed/other_uses pushed to zero under supply deficit
    2010L, "DEU-1990-2025", 2517L, 800, 50, 0, 50, 900, 10, 20, 150, 20, 0,
    # Bound-active row: small positive feed clamped at zero
    2010L, "ITA-1946-2025", 2518L, 85, 0, 0, 0, 100, 10, 0, 0, 0, 0
  )
}

testthat::test_that("default manual policy is byte-for-byte unchanged", {
  x0 <- c(85, 10, 100)
  sd <- c(2, 6, 3)
  g <- c(1, -1, -1)

  set.seed(11L)
  seed_before <- .Random.seed
  fit_def <- whep::reconcile_balance_block(x0, sd, g)
  fit_man <- whep::reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(mc_policy = "manual")
  )
  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_identical(fit_def, fit_man)
  testthat::expect_identical(
    names(fit_def),
    c("elements", "discrepancy", "feasible", "residual", "lambda")
  )
  testthat::expect_identical(
    names(fit_def$elements),
    c(
      "index",
      "x0",
      "value",
      "adjustment",
      "sd_prior",
      "sd_post",
      "bound_active"
    )
  )

  cbs <- .rbt_test_mixed_cbs()
  rec_def <- whep::reconcile_cbs_balances(cbs, closure = "exact")
  rec_man <- whep::reconcile_cbs_balances(
    cbs,
    closure = "exact",
    options = list(mc_policy = "manual", mc_draws = 0L)
  )
  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_identical(rec_def, rec_man)
  testthat::expect_false("balance_mc_triggered" %in% names(rec_def))
  testthat::expect_false("uncertainty_method" %in% names(rec_def))

  fit_s1 <- whep::reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(mc_draws = 60L, seed = 77L)
  )
  fit_s2 <- whep::reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(mc_draws = 60L, mc_seed = 77L)
  )
  testthat::expect_identical(fit_s1, fit_s2)
})

testthat::test_that("reconcile_balance_block auto_bound_active triggers only on bound-active blocks", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  orig_mc <- whep:::.rb_block_mc_run

  testthat::local_mocked_bindings(
    .rb_block_mc_run = function(...) {
      counter$n <- counter$n + 1L
      orig_mc(...)
    },
    .package = "whep"
  )

  # 1. Unconstrained block: closed-form GLS only, zero MC calls
  x0_u <- c(120, 30, 80, 50)
  sd_u <- c(4, 10, 8, 12)
  g_u <- c(1, 1, -1, -1)

  fit_u_cl <- whep::reconcile_balance_block(x0_u, sd_u, g_u, rhs = 5)
  set.seed(51L)
  seed_before <- .Random.seed
  fit_u_auto <- whep::reconcile_balance_block(
    x0_u,
    sd_u,
    g_u,
    rhs = 5,
    options = list(mc_policy = "auto_bound_active", auto_mc_draws = 150L)
  )
  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_identical(counter$n, 0L)
  testthat::expect_false(fit_u_auto$mc_triggered)
  testthat::expect_identical(fit_u_auto$uncertainty_method, "gls_closed_form")
  testthat::expect_identical(fit_u_auto$mc_draws_used, 0L)
  testthat::expect_identical(
    fit_u_auto$elements$value,
    fit_u_cl$elements$value
  )
  testthat::expect_identical(
    fit_u_auto$elements$sd_post,
    fit_u_cl$elements$sd_post
  )
  testthat::expect_identical(
    fit_u_auto$elements$sd_post_gls,
    fit_u_cl$elements$sd_post
  )
  testthat::expect_true(all(is.na(fit_u_auto$elements$sd_mc)))
  z90 <- stats::qnorm(0.95)
  testthat::expect_equal(
    fit_u_auto$elements$q05,
    pmax(0, fit_u_cl$elements$value - z90 * fit_u_cl$elements$sd_post),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    fit_u_auto$elements$q95,
    fit_u_cl$elements$value + z90 * fit_u_cl$elements$sd_post,
    tolerance = 1e-12
  )

  # 2. Bound-active block (near-zero binding): MC triggered, x_hat invariant,
  #    both sd_mc and q95 recover positive upward spread where GLS collapses to 0
  x0_b <- c(96, 10, 100)
  sd_b <- c(2, 6, 3)
  g_b <- c(1, -1, -1)

  fit_b_cl <- whep::reconcile_balance_block(x0_b, sd_b, g_b)
  fit_b_auto <- whep::reconcile_balance_block(
    x0_b,
    sd_b,
    g_b,
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 250L,
      mc_seed = 123L
    )
  )
  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_identical(counter$n, 1L)
  testthat::expect_true(fit_b_auto$mc_triggered)
  testthat::expect_identical(fit_b_auto$uncertainty_method, "mc_truncated")
  testthat::expect_identical(fit_b_auto$mc_draws_used, 250L)
  testthat::expect_identical(
    fit_b_auto$elements$value,
    fit_b_cl$elements$value
  )
  testthat::expect_identical(fit_b_auto$discrepancy, fit_b_cl$discrepancy)
  testthat::expect_identical(fit_b_auto$residual, fit_b_cl$residual)
  testthat::expect_identical(fit_b_auto$lambda, fit_b_cl$lambda)
  testthat::expect_equal(fit_b_auto$elements$sd_post_gls[2L], 0)
  testthat::expect_gt(fit_b_auto$elements$sd_post[2L], 1)
  testthat::expect_identical(
    fit_b_auto$elements$sd_post,
    fit_b_auto$elements$sd_mc
  )
  testthat::expect_true(all(fit_b_auto$elements$q05 >= 0))
  testthat::expect_gt(fit_b_auto$elements$q95[2L], 1)
  testthat::expect_true(all(
    fit_b_auto$elements$q05 <= fit_b_auto$elements$q95
  ))

  # 3. Deeply clamped bound-active block still triggers MC cleanly
  fit_deep <- whep::reconcile_balance_block(
    x0 = c(85, 10, 100),
    sd = c(2, 6, 3),
    g = c(1, -1, -1),
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 250L,
      mc_seed = 123L
    )
  )
  testthat::expect_identical(counter$n, 2L)
  testthat::expect_true(fit_deep$mc_triggered)
  testthat::expect_true(all(fit_deep$elements$q05 >= 0))
  testthat::expect_true(all(fit_deep$elements$q05 <= fit_deep$elements$q95))

  # 4. Infeasible block: no MC triggered
  fit_inf <- whep::reconcile_balance_block(
    x0 = c(10, 20),
    sd = c(2, 3),
    g = c(1, 1),
    rhs = -5,
    options = list(mc_policy = "auto_bound_active")
  )
  testthat::expect_identical(counter$n, 2L)
  testthat::expect_false(fit_inf$feasible)
  testthat::expect_false(fit_inf$mc_triggered)
  testthat::expect_identical(fit_inf$uncertainty_method, "infeasible")
  testthat::expect_identical(fit_inf$mc_draws_used, 0L)
  testthat::expect_true(all(is.na(fit_inf$elements$sd_mc)))
  testthat::expect_true(all(is.na(fit_inf$elements$q05)))
  testthat::expect_true(all(is.na(fit_inf$elements$q95)))
})

testthat::test_that("reconcile_balance_block auto_bound_active is seed-deterministic", {
  x0 <- c(85, 10, 100)
  sd <- c(2, 6, 3)
  g <- c(1, -1, -1)

  set.seed(5L)
  seed_before <- .Random.seed
  fit_d1 <- whep::reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(mc_policy = "auto_bound_active", auto_mc_draws = 100L)
  )
  fit_d2 <- whep::reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(mc_policy = "auto_bound_active", auto_mc_draws = 100L)
  )
  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_identical(fit_d1, fit_d2)

  fit_seed <- whep::reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 100L,
      seed = 909L
    )
  )
  fit_mc_seed <- whep::reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 100L,
      mc_seed = 909L
    )
  )
  fit_other <- whep::reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 100L,
      mc_seed = 910L
    )
  )
  testthat::expect_identical(fit_seed, fit_mc_seed)
  testthat::expect_identical(fit_seed$elements$value, fit_other$elements$value)
  testthat::expect_false(identical(
    fit_seed$elements$sd_mc,
    fit_other$elements$sd_mc
  ))
})

testthat::test_that("reconcile_cbs_balances auto_bound_active triggers selectively and preserves x_hat", {
  cbs <- .rbt_test_mixed_cbs()
  cbs_with_inf <- dplyr::bind_rows(
    cbs,
    tibble::tibble(
      year = 2010L,
      polity_code = "PRT-1910-2025",
      item_cbs_code = 2511L,
      production = NA_real_,
      import = NA_real_,
      stock_withdrawal = NA_real_,
      export = NA_real_,
      food = NA_real_,
      feed = NA_real_,
      seed = NA_real_,
      processing = NA_real_,
      other_uses = NA_real_,
      stock_addition = NA_real_
    )
  )

  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  orig_mc <- whep:::.rb_block_mc_run
  testthat::local_mocked_bindings(
    .rb_block_mc_run = function(...) {
      counter$n <- counter$n + 1L
      orig_mc(...)
    },
    .package = "whep"
  )

  for (cl in c("exact", "discrepancy")) {
    counter$n <- 0L
    rec_cl <- whep::reconcile_cbs_balances(cbs_with_inf, closure = cl)
    set.seed(33L)
    seed_before <- .Random.seed
    rec_auto <- whep::reconcile_cbs_balances(
      cbs_with_inf,
      closure = cl,
      options = list(
        mc_policy = "auto_bound_active",
        auto_mc_draws = 120L,
        mc_seed = 42L
      )
    )
    testthat::expect_identical(.Random.seed, seed_before)

    expected_trig <- rec_cl$balance_feasible & rec_cl$balance_bound_active
    testthat::expect_identical(rec_auto$balance_mc_triggered, expected_trig)
    testthat::expect_identical(counter$n, as.integer(sum(expected_trig)))

    testthat::expect_identical(
      rec_auto$uncertainty_method,
      ifelse(
        expected_trig,
        "mc_truncated",
        ifelse(rec_cl$balance_feasible, "gls_closed_form", "infeasible")
      )
    )

    # Strict point-estimate invariance
    elem_cols <- c(
      "production",
      "import",
      "stock_withdrawal",
      "export",
      "food",
      "feed",
      "seed",
      "processing",
      "other_uses",
      "stock_addition"
    )
    for (col in c(elem_cols, "balance_discrepancy", "balance_residual")) {
      testthat::expect_identical(rec_auto[[col]], rec_cl[[col]])
    }

    # Unconstrained rows keep NA in *_sd_mc and finite closed-form GLS in *_sd_post
    uncon <- which(rec_cl$balance_feasible & !rec_cl$balance_bound_active)
    testthat::expect_gt(length(uncon), 0L)
    testthat::expect_true(all(is.na(rec_auto$food_sd_mc[uncon])))
    testthat::expect_true(all(is.finite(rec_auto$food_sd_post[uncon])))
    testthat::expect_true(all(rec_auto$food_sd_post[uncon] > 0))
    testthat::expect_true(all(
      rec_auto$food_q05[uncon] <= rec_auto$food[uncon] + 1e-12
    ))
    testthat::expect_true(all(
      rec_auto$food_q95[uncon] >= rec_auto$food[uncon] - 1e-12
    ))

    # Bound-active rows populate *_sd_mc and match *_sd_post
    trig <- which(expected_trig)
    testthat::expect_gt(length(trig), 0L)
    testthat::expect_true(all(is.finite(rec_auto$feed_sd_mc[trig])))
    testthat::expect_identical(
      rec_auto$feed_sd_post[trig],
      rec_auto$feed_sd_mc[trig]
    )

    # All-NA / infeasible row stays NA
    testthat::expect_true(is.na(rec_auto$food_sd_post[nrow(cbs_with_inf)]))
    testthat::expect_true(is.na(rec_auto$food_sd_mc[nrow(cbs_with_inf)]))
    testthat::expect_true(is.na(rec_auto$food_q05[nrow(cbs_with_inf)]))
    testthat::expect_true(is.na(rec_auto$food_q95[nrow(cbs_with_inf)]))
  }

  # Reproducibility on repeated calls
  r1 <- whep::reconcile_cbs_balances(
    cbs,
    closure = "exact",
    options = list(mc_policy = "auto_bound_active", auto_mc_draws = 100L)
  )
  r2 <- whep::reconcile_cbs_balances(
    cbs,
    closure = "exact",
    options = list(mc_policy = "auto_bound_active", auto_mc_draws = 100L)
  )
  testthat::expect_identical(r1, r2)

  # Empty CBS preserves schema under auto_bound_active
  rec_empty <- whep::reconcile_cbs_balances(
    cbs[0L, ],
    options = list(mc_policy = "auto_bound_active")
  )
  testthat::expect_equal(nrow(rec_empty), 0L)
  testthat::expect_identical(names(rec_empty), names(r1))
})

testthat::test_that("reconcile_cbs_balances auto_bound_active matches single-block GLS and MC", {
  cbs <- tibble::tribble(
    ~production, ~import, ~export, ~food, ~feed, ~production_sd, ~food_sd,
    # Unconstrained with fixed production
    500, 100, 50, 420, 110, 0, NA_real_,
    # All fixed and balanced (denom = 0 edge case)
    100, NA_real_, NA_real_, 100, NA_real_, 0, 0,
    # Single bound-active row
    85, 0, 0, 100, 10, NA_real_, NA_real_
  )

  rec <- whep::reconcile_cbs_balances(
    cbs,
    closure = "exact",
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 120L,
      mc_seed = 55L
    )
  )

  # Row 1: compare closed-form GLS against single-block solver
  sd1 <- c(0, 100 * 0.05, 50 * 0.05, 420 * 0.08, 110 * 0.20)
  blk1 <- whep::reconcile_balance_block(
    x0 = c(500, 100, 50, 420, 110),
    sd = sd1,
    g = c(1, 1, -1, -1, -1),
    options = list(mc_policy = "auto_bound_active")
  )
  testthat::expect_false(rec$balance_mc_triggered[1L])
  testthat::expect_equal(
    c(
      rec$production_sd_post[1L],
      rec$import_sd_post[1L],
      rec$export_sd_post[1L],
      rec$food_sd_post[1L],
      rec$feed_sd_post[1L]
    ),
    blk1$elements$sd_post,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    c(
      rec$production_q05[1L],
      rec$import_q05[1L],
      rec$export_q05[1L],
      rec$food_q05[1L],
      rec$feed_q05[1L]
    ),
    blk1$elements$q05,
    tolerance = 1e-12
  )

  # Row 2: all fixed, denom = 0 -> zero SD, finite intervals, no NaN
  testthat::expect_false(rec$balance_mc_triggered[2L])
  testthat::expect_equal(rec$production_sd_post[2L], 0)
  testthat::expect_equal(rec$food_sd_post[2L], 0)
  testthat::expect_equal(rec$food_q05[2L], 100)
  testthat::expect_equal(rec$food_q95[2L], 100)
  testthat::expect_true(is.na(rec$import_sd_post[2L]))

  # Row 3: single bound-active row matches block solver bit-for-bit
  sd3 <- pmax(c(85 * 0.03, 0, 0, 100 * 0.08, 10 * 0.20), 1e-3)
  blk3 <- whep::reconcile_balance_block(
    x0 = c(85, 0, 0, 100, 10),
    sd = sd3,
    g = c(1, 1, -1, -1, -1),
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 120L,
      mc_seed = 55L
    )
  )
  testthat::expect_true(rec$balance_mc_triggered[3L])
  testthat::expect_equal(
    c(
      rec$production_sd_post[3L],
      rec$import_sd_post[3L],
      rec$export_sd_post[3L],
      rec$food_sd_post[3L],
      rec$feed_sd_post[3L]
    ),
    blk3$elements$sd_post,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    c(
      rec$production_q95[3L],
      rec$import_q95[3L],
      rec$export_q95[3L],
      rec$food_q95[3L],
      rec$feed_q95[3L]
    ),
    blk3$elements$q95,
    tolerance = 1e-12
  )
})

testthat::test_that("auto_bound_active reduces MC block and draw work vs all-block MC", {
  withr::with_seed(2026L, {
    n <- 250L
    n_draws <- 150L
    is_ba <- seq_len(n) <= 25L
    cbs <- tibble::tibble(
      year = rep(2015L, n),
      production = ifelse(is_ba, 80, stats::runif(n, 800, 1200)),
      import = ifelse(is_ba, 5, stats::runif(n, 200, 400)),
      export = ifelse(is_ba, 10, stats::runif(n, 150, 300)),
      food = ifelse(is_ba, 110, stats::runif(n, 600, 900)),
      feed = ifelse(is_ba, 6, stats::runif(n, 150, 350)),
      feed_sd = ifelse(is_ba, 25, NA_real_)
    )
  })

  counter <- new.env(parent = emptyenv())
  counter$auto_blocks <- 0L
  counter$auto_draws <- 0L
  counter$all_blocks <- 0L
  counter$all_draws <- 0L
  orig_mc <- whep:::.rb_block_mc_run

  testthat::with_mocked_bindings(
    .rb_block_mc_run = function(x0, sd, g, rhs, opt) {
      counter$auto_blocks <- counter$auto_blocks + 1L
      counter$auto_draws <- counter$auto_draws + as.integer(opt$mc_draws)
      orig_mc(x0, sd, g, rhs, opt)
    },
    {
      rec_auto <- whep::reconcile_cbs_balances(
        cbs,
        closure = "exact",
        options = list(
          mc_policy = "auto_bound_active",
          auto_mc_draws = n_draws,
          mc_seed = 7L
        )
      )
    },
    .package = "whep"
  )

  testthat::with_mocked_bindings(
    .rb_block_mc_run = function(x0, sd, g, rhs, opt) {
      counter$all_blocks <- counter$all_blocks + 1L
      counter$all_draws <- counter$all_draws + as.integer(opt$mc_draws)
      orig_mc(x0, sd, g, rhs, opt)
    },
    {
      rec_all <- whep::reconcile_cbs_balances(
        cbs,
        closure = "exact",
        options = list(
          mc_policy = "manual",
          mc_draws = n_draws,
          mc_seed = 7L
        )
      )
    },
    .package = "whep"
  )

  ba <- rec_auto$balance_bound_active
  testthat::expect_identical(ba, is_ba)
  testthat::expect_identical(counter$auto_blocks, as.integer(sum(ba)))
  testthat::expect_identical(counter$all_blocks, n)
  testthat::expect_lt(counter$auto_blocks, counter$all_blocks / 5)
  testthat::expect_identical(counter$auto_draws, counter$auto_blocks * n_draws)
  testthat::expect_identical(counter$all_draws, n * n_draws)
  testthat::expect_lt(counter$auto_draws, counter$all_draws / 5)
  testthat::expect_identical(rec_auto$balance_mc_triggered, ba)
  testthat::expect_identical(
    rec_auto$uncertainty_method,
    ifelse(ba, "mc_truncated", "gls_closed_form")
  )
  testthat::expect_true(all(is.na(rec_auto$food_sd_mc[!ba])))
  testthat::expect_true(all(!is.na(rec_auto$food_sd_mc[ba])))
  testthat::expect_true(all(!is.na(rec_all$food_sd_mc)))
  for (col in c("production", "import", "export", "food", "feed")) {
    testthat::expect_identical(rec_auto[[col]], rec_all[[col]])
  }
})

testthat::test_that("vectorized bounded MC matches scalar dual root to machine precision", {
  withr::with_seed(2026L, {
    for (has_disc in c(FALSE, TRUE)) {
      x0 <- c(96, 10, 100, 15)
      sd <- c(2, 6, 3, 8)
      g <- c(1, -1, -1, 1)
      opt <- list(
        lower = c(0, 0, 0, 0),
        upper = c(Inf, 25, Inf, 30),
        discrepancy_sd = if (has_disc) 5 else NULL,
        mc_draws = 80L,
        seed = NULL
      )
      x_mat <- matrix(x0, nrow = 4L, ncol = 80L) +
        matrix(stats::rnorm(4L * 80L), nrow = 4L, ncol = 80L) * sd
      d0 <- if (has_disc) stats::rnorm(80L, 0, 5) else NULL

      vec_draws <- whep:::.rb_block_mc_vec(x0, x_mat, d0, sd, g, 0, opt)
      sca_draws <- vapply(
        seq_len(80L),
        whep:::.rb_block_mc_one,
        numeric(4L),
        x_mat = x_mat,
        d0_draws = d0,
        sd = sd,
        g = g,
        rhs = 0,
        opt = opt
      )
      testthat::expect_equal(vec_draws, sca_draws, tolerance = 1e-11)
    }
  })
})

testthat::test_that("diagnose_balance_truncation quantifies shifts and preserves invariants", {
  cbs <- .rbt_test_mixed_cbs()

  set.seed(19L)
  seed_before <- .Random.seed
  diag_ex <- whep::diagnose_balance_truncation(
    cbs,
    closure = "exact",
    options = list(auto_mc_draws = 200L, mc_seed = 42L)
  )
  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_s3_class(diag_ex, "whep_truncation_diag")
  testthat::expect_identical(
    names(diag_ex),
    c(
      "summary",
      "by_stratum",
      "by_element",
      "cells",
      "reconciled_closed",
      "reconciled_mc"
    )
  )

  sm <- diag_ex$summary
  testthat::expect_equal(nrow(sm), 1L)
  testthat::expect_identical(sm$n_blocks, 4L)
  testthat::expect_identical(sm$n_feasible, 4L)
  testthat::expect_equal(
    sm$frac_bound_active_blocks,
    mean(diag_ex$reconciled_closed$balance_bound_active)
  )
  testthat::expect_identical(sm$max_abs_point_diff, 0)
  testthat::expect_true(sm$point_invariant)
  testthat::expect_gt(sm$n_cells_bound_active, 0L)
  testthat::expect_gt(sm$n_gls_zero_mc_pos, 0L)
  testthat::expect_true(is.finite(sm$median_rel_shift_sd_bound_active))
  testthat::expect_true(is.finite(sm$p90_rel_shift_sd_bound_active))
  testthat::expect_true(is.finite(sm$max_rel_shift_sd_bound_active))
  testthat::expect_lte(
    sm$median_rel_shift_sd_bound_active,
    sm$p90_rel_shift_sd_bound_active
  )
  testthat::expect_lte(
    sm$p90_rel_shift_sd_bound_active,
    sm$max_rel_shift_sd_bound_active
  )
  testthat::expect_equal(sm$median_rel_shift_sd_non_bound_active, 0)
  testthat::expect_equal(sm$max_rel_shift_sd_non_bound_active, 0)
  testthat::expect_equal(sm$median_rel_shift_width90_non_bound_active, 0)
  testthat::expect_equal(sm$max_rel_shift_width90_non_bound_active, 0)

  st <- diag_ex$by_stratum
  testthat::expect_identical(
    st$stratum,
    c(
      "bound_active_block",
      "bound_active_cell",
      "bound_active_sibling",
      "non_bound_active"
    )
  )
  ba_cel <- st[st$stratum == "bound_active_cell", ]
  testthat::expect_gt(ba_cel$n_gls_zero_mc_pos, 0L)
  testthat::expect_gt(ba_cel$max_rel_shift_sd_prior, 0)
  testthat::expect_false(any(is.nan(diag_ex$cells$rel_shift_sd)))
  testthat::expect_false(any(is.infinite(diag_ex$cells$rel_shift_sd)))
  testthat::expect_false(any(is.nan(diag_ex$cells$rel_shift_width90)))
  testthat::expect_false(any(is.infinite(diag_ex$cells$rel_shift_width90)))

  # Discrepancy closure works and preserves point invariance
  diag_disc <- whep::diagnose_balance_truncation(
    cbs,
    closure = "discrepancy",
    options = list(auto_mc_draws = 120L, mc_seed = 42L)
  )
  testthat::expect_identical(diag_disc$summary$max_abs_point_diff, 0)
  testthat::expect_true(diag_disc$summary$point_invariant)
  testthat::expect_identical(diag_disc$summary$closure, "discrepancy")

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      diag_ex$summary,
      c(
        "frac_bound_active_blocks",
        "max_abs_point_diff",
        "point_invariant",
        "median_rel_shift_sd_bound_active",
        "p90_rel_shift_sd_bound_active",
        "max_rel_shift_sd_bound_active"
      )
    )
    pointblank::expect_col_vals_in_set(
      diag_ex$cells,
      "uncertainty_method",
      c("mc_truncated", "gls_closed_form")
    )
    pointblank::expect_col_vals_equal(diag_ex$cells, "abs_diff_value", 0)
  }

  # Edge cases: empty CBS and all-unconstrained CBS
  diag_empty <- whep::diagnose_balance_truncation(cbs[0L, ])
  testthat::expect_identical(diag_empty$summary$n_blocks, 0L)
  testthat::expect_identical(diag_empty$summary$n_feasible, 0L)
  testthat::expect_true(is.na(diag_empty$summary$frac_bound_active_blocks))
  testthat::expect_true(diag_empty$summary$point_invariant)
  testthat::expect_equal(nrow(diag_empty$cells), 0L)
  testthat::expect_equal(nrow(diag_empty$by_element), 0L)
  testthat::expect_identical(
    names(diag_empty$by_element),
    names(diag_ex$by_element)
  )

  diag_uncon <- whep::diagnose_balance_truncation(cbs[1L:2L, ])
  testthat::expect_identical(diag_uncon$summary$n_bound_active_blocks, 0L)
  testthat::expect_equal(diag_uncon$summary$frac_bound_active_blocks, 0)
  testthat::expect_equal(
    diag_uncon$summary$max_rel_shift_sd_non_bound_active,
    0
  )
})

testthat::test_that("truncation uncertainty options abort cleanly on invalid inputs", {
  x0 <- c(85, 10, 100)
  sd <- c(2, 6, 3)
  g <- c(1, -1, -1)
  cbs <- .rbt_test_mixed_cbs()

  testthat::expect_error(
    whep::reconcile_balance_block(
      x0,
      sd,
      g,
      options = list(mc_policy = "invalid")
    ),
    "auto_bound_active"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(
      x0,
      sd,
      g,
      options = list(auto_mc_draws = 1L)
    ),
    "integer >= 2"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(
      x0,
      sd,
      g,
      options = list(auto_mc_draws = 2.5)
    ),
    "integer >= 2"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(
      x0,
      sd,
      g,
      options = list(mc_seed = Inf)
    ),
    "finite"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(
      x0,
      sd,
      g,
      options = list(seed = 1L, mc_seed = 2L)
    ),
    "Conflicting"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(
      x0,
      sd,
      g,
      options = list(mc_policy = "auto_bound_active", mc_draws = 50L)
    ),
    "auto_mc_draws"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(
      cbs,
      options = list(mc_policy = "auto_bound_active", mc_draws = 50L)
    ),
    "auto_mc_draws"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(
      cbs,
      options = list(seed = 10L, mc_seed = 20L)
    ),
    "Conflicting"
  )
  testthat::expect_error(
    whep::diagnose_balance_truncation(list(a = 1)),
    "data frame"
  )
  testthat::expect_error(
    whep::diagnose_balance_truncation(cbs, closure = "nope"),
    "exact"
  )
  testthat::expect_error(
    whep::diagnose_balance_truncation(cbs, options = list(bogus = 1)),
    "Unknown option"
  )
  testthat::expect_error(
    whep::diagnose_balance_truncation(
      cbs,
      options = list(discrepancy_rel_sd = -1)
    ),
    "positive"
  )
  testthat::expect_error(
    whep::diagnose_balance_truncation(cbs, options = list(sd_floor = -0.1)),
    "non-negative"
  )
})


testthat::test_that(".rbt_mc_vec_bounded handles finite upper/non-zero lower bounds and diag carries restricted access", {
  g_fc <- c(1, -1, -1)
  v_fc <- c(4, 36, 9)
  vg_fc <- v_fc * g_fc
  x_fc <- matrix(c(85, 5, 100, 90, 2, 110), nrow = 3L, ncol = 2L)
  lam0 <- as.numeric(-crossprod(g_fc, x_fc)) / sum(g_fc^2 * v_fc)

  # Finite non-zero lower and finite upper bounds
  lo_fc <- c(10, 5, 0)
  hi_fc <- c(95, 50, 105)
  res_box <- whep:::.rbt_mc_vec_bounded(
    x_fc,
    g_fc,
    v_fc,
    vg_fc,
    lo_fc,
    hi_fc,
    rhs = 0,
    h_fix = 0,
    lam_init = lam0
  )
  testthat::expect_true(all(res_box$done))
  for (j in seq_len(ncol(x_fc))) {
    col_x <- res_box$x[, j]
    testthat::expect_true(all(col_x >= lo_fc - 1e-12 & col_x <= hi_fc + 1e-12))
    testthat::expect_equal(sum(g_fc * col_x), 0, tolerance = 1e-10)
  }

  # Restricted provenance preserved on diagnose_balance_truncation outputs
  cbs <- .rbt_test_mixed_cbs()
  r_cbs <- whep::whep_carry_access(
    dplyr::mutate(cbs, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  diag_r <- whep::diagnose_balance_truncation(
    r_cbs,
    closure = "exact",
    options = list(auto_mc_draws = 40L, mc_seed = 7L)
  )
  for (nm in c("summary", "by_stratum", "by_element", "cells")) {
    testthat::expect_s3_class(diag_r[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(diag_r[[nm]]),
      "restricted"
    )
    testthat::expect_null(attr(diag_r[[nm]], ".internal.selfref"))
  }
})

testthat::test_that("auto_bound_active enforces bounds, conservation, and fixed/zero-g elements", {
  # Active finite upper bound + decoupled (g = 0) element
  lo_hi <- c(0, 0, 0, 0)
  hi_hi <- c(Inf, 20, Inf, Inf)
  fit_hi_cl <- whep::reconcile_balance_block(
    x0 = c(100, 15, 70, 50),
    sd = c(2, 10, 3, 4),
    g = c(1, -1, -1, 0),
    options = list(lower = lo_hi, upper = hi_hi)
  )
  fit_hi <- whep::reconcile_balance_block(
    x0 = c(100, 15, 70, 50),
    sd = c(2, 10, 3, 4),
    g = c(1, -1, -1, 0),
    options = list(
      lower = lo_hi,
      upper = hi_hi,
      mc_policy = "auto_bound_active",
      auto_mc_draws = 150L,
      mc_seed = 17L
    )
  )
  testthat::expect_true(fit_hi$mc_triggered)
  testthat::expect_identical(fit_hi$elements$value, fit_hi_cl$elements$value)
  testthat::expect_true(fit_hi$elements$bound_active[[2L]])
  testthat::expect_equal(fit_hi$elements$value[[2L]], 20, tolerance = 1e-12)
  testthat::expect_equal(fit_hi$elements$value[[4L]], 50)
  testthat::expect_equal(fit_hi$elements$adjustment[[4L]], 0)
  testthat::expect_true(all(fit_hi$elements$q05 >= lo_hi - 1e-12))
  testthat::expect_true(all(fit_hi$elements$q95 <= hi_hi + 1e-12))
  testthat::expect_true(all(fit_hi$elements$q05 <= fit_hi$elements$q95))
  testthat::expect_equal(fit_hi$residual, 0, tolerance = 1e-10)

  # Active negative lower bound
  lo_neg <- c(-50, -5, -50)
  fit_neg <- whep::reconcile_balance_block(
    x0 = c(10, 0, 35),
    sd = c(2, 10, 2),
    g = c(1, -1, -1),
    options = list(
      lower = lo_neg,
      mc_policy = "auto_bound_active",
      auto_mc_draws = 120L,
      mc_seed = 23L
    )
  )
  testthat::expect_true(fit_neg$mc_triggered)
  testthat::expect_true(fit_neg$elements$bound_active[[2L]])
  testthat::expect_equal(fit_neg$elements$value[[2L]], -5, tolerance = 1e-12)
  testthat::expect_true(all(fit_neg$elements$q05 >= lo_neg - 1e-12))
  testthat::expect_true(all(fit_neg$elements$q05 <= fit_neg$elements$q95))

  # Fixed element (sd = 0) inside a bound-active block has zero MC variance
  fit_fix <- whep::reconcile_balance_block(
    x0 = c(85, 10, 100),
    sd = c(0, 6, 3),
    g = c(1, -1, -1),
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 120L,
      mc_seed = 29L
    )
  )
  testthat::expect_true(fit_fix$mc_triggered)
  testthat::expect_equal(fit_fix$elements$value[[1L]], 85)
  testthat::expect_equal(fit_fix$elements$sd_post[[1L]], 0)
  testthat::expect_equal(fit_fix$elements$sd_mc[[1L]], 0)
  testthat::expect_equal(fit_fix$elements$q05[[1L]], 85)
  testthat::expect_equal(fit_fix$elements$q95[[1L]], 85)

  # Discrepancy closure on bound-active block preserves point estimate and identity
  fit_d_cl <- whep::reconcile_balance_block(
    x0 = c(85, 5, 100),
    sd = c(2, 12, 3),
    g = c(1, -1, -1),
    options = list(discrepancy_sd = 4)
  )
  fit_d_auto <- whep::reconcile_balance_block(
    x0 = c(85, 5, 100),
    sd = c(2, 12, 3),
    g = c(1, -1, -1),
    options = list(
      discrepancy_sd = 4,
      mc_policy = "auto_bound_active",
      auto_mc_draws = 120L,
      mc_seed = 31L
    )
  )
  testthat::expect_true(fit_d_auto$mc_triggered)
  testthat::expect_identical(fit_d_auto$elements$value, fit_d_cl$elements$value)
  testthat::expect_identical(fit_d_auto$discrepancy, fit_d_cl$discrepancy)
  testthat::expect_equal(
    sum(c(1, -1, -1) * fit_d_auto$elements$value) - fit_d_auto$discrepancy,
    0,
    tolerance = 1e-10
  )

  # Equal seed & mc_seed matches single seed, and default seed matches 2026L
  fit_both <- whep::reconcile_balance_block(
    x0 = c(85, 10, 100),
    sd = c(2, 6, 3),
    g = c(1, -1, -1),
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 80L,
      seed = 42L,
      mc_seed = 42L
    )
  )
  fit_one <- whep::reconcile_balance_block(
    x0 = c(85, 10, 100),
    sd = c(2, 6, 3),
    g = c(1, -1, -1),
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 80L,
      seed = 42L
    )
  )
  testthat::expect_identical(fit_both, fit_one)

  fit_def_s <- whep::reconcile_balance_block(
    x0 = c(85, 10, 100),
    sd = c(2, 6, 3),
    g = c(1, -1, -1),
    options = list(mc_policy = "auto_bound_active", auto_mc_draws = 60L)
  )
  fit_2026 <- whep::reconcile_balance_block(
    x0 = c(85, 10, 100),
    sd = c(2, 6, 3),
    g = c(1, -1, -1),
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 60L,
      mc_seed = whep:::.rbt_default_mc_seed()
    )
  )
  testthat::expect_identical(fit_def_s, fit_2026)
})

testthat::test_that(".rbt_gls_intervals and .rbt_mc_vec_bounded cover boundary regimes", {
  # .rbt_gls_intervals symmetry, clamping, zero SD, and unbounded intervals
  iv_int <- whep:::.rbt_gls_intervals(
    val = c(50, 2, 98, 10, -5),
    sd = c(4, 5, 5, 0, 3),
    lo = c(0, 0, 0, 0, -Inf),
    hi = c(100, 100, 100, 100, Inf)
  )
  z90 <- stats::qnorm(0.95)
  testthat::expect_equal(iv_int$q05[[1L]], 50 - z90 * 4, tolerance = 1e-12)
  testthat::expect_equal(iv_int$q95[[1L]], 50 + z90 * 4, tolerance = 1e-12)
  testthat::expect_equal(iv_int$q05[[2L]], 0)
  testthat::expect_equal(iv_int$q95[[3L]], 100)
  testthat::expect_equal(iv_int$q05[[4L]], 10)
  testthat::expect_equal(iv_int$q95[[4L]], 10)
  testthat::expect_equal(iv_int$q05[[5L]], -5 - z90 * 3, tolerance = 1e-12)
  testthat::expect_true(all(iv_int$q05 <= iv_int$q95))

  # 0-column input
  res_0 <- whep:::.rbt_mc_vec_bounded(
    x_fc = matrix(numeric(0L), nrow = 2L, ncol = 0L),
    g_fc = c(1, -1),
    v_fc = c(4, 4),
    vg_fc = c(4, -4),
    lo_fc = c(0, 0),
    hi_fc = c(Inf, Inf),
    rhs = 0,
    h_fix = 0,
    lam_init = numeric(0L)
  )
  testthat::expect_identical(dim(res_0$x), c(2L, 0L))
  testthat::expect_identical(res_0$done, logical(0L))

  # 1-row input with finite box bounds
  res_1 <- whep:::.rbt_mc_vec_bounded(
    x_fc = matrix(c(-5, 20), nrow = 1L, ncol = 2L),
    g_fc = 1,
    v_fc = 4,
    vg_fc = 4,
    lo_fc = 0,
    hi_fc = 15,
    rhs = 10,
    h_fix = 0,
    lam_init = c(0, 0)
  )
  testthat::expect_true(all(res_1$done))
  testthat::expect_equal(as.numeric(res_1$x), c(10, 10), tolerance = 1e-12)

  # Unbounded & upper-bound-only regimes match exact constrained optimality
  g_u <- c(1, -1, -1)
  v_u <- c(4, 9, 16)
  vg_u <- v_u * g_u
  x_u <- matrix(c(100, 40, 20, 50, 80, 10), nrow = 3L, ncol = 2L)
  res_unb <- whep:::.rbt_mc_vec_bounded(
    x_u,
    g_u,
    v_u,
    vg_u,
    lo_fc = rep(-Inf, 3L),
    hi_fc = rep(Inf, 3L),
    rhs = 0,
    h_fix = 0,
    lam_init = c(0, 0)
  )
  testthat::expect_true(all(res_unb$done))
  testthat::expect_equal(
    as.numeric(crossprod(g_u, res_unb$x)),
    c(0, 0),
    tolerance = 1e-10
  )

  hi_only <- c(80, 50, 30)
  res_hi <- whep:::.rbt_mc_vec_bounded(
    x_u,
    g_u,
    v_u,
    vg_u,
    lo_fc = rep(-Inf, 3L),
    hi_fc = hi_only,
    rhs = 0,
    h_fix = 0,
    lam_init = c(50, -50)
  )
  testthat::expect_true(all(res_hi$done))
  for (j in seq_len(ncol(x_u))) {
    testthat::expect_true(all(res_hi$x[, j] <= hi_only + 1e-12))
    testthat::expect_equal(sum(g_u * res_hi$x[, j]), 0, tolerance = 1e-10)
  }

  # Extreme bad lam_init forces bracketed bisection and unbracketed doubling
  lo_ex <- c(0, 0, 0)
  hi_ex <- c(120, 40, 120)
  res_ex <- whep:::.rbt_mc_vec_bounded(
    x_u,
    g_u,
    v_u,
    vg_u,
    lo_fc = lo_ex,
    hi_fc = hi_ex,
    rhs = 0,
    h_fix = 0,
    lam_init = c(-1e4, 1e4)
  )
  testthat::expect_true(all(res_ex$done))
  for (j in seq_len(ncol(x_u))) {
    testthat::expect_true(all(
      res_ex$x[, j] >= lo_ex - 1e-12 & res_ex$x[, j] <= hi_ex + 1e-12
    ))
    testthat::expect_equal(sum(g_u * res_ex$x[, j]), 0, tolerance = 1e-10)
  }

  # Infeasible problem cleanly reports done = FALSE without NaN
  res_inf <- whep:::.rbt_mc_vec_bounded(
    x_fc = matrix(c(10, 10), nrow = 2L, ncol = 1L),
    g_fc = c(1, 1),
    v_fc = c(4, 4),
    vg_fc = c(4, 4),
    lo_fc = c(0, 0),
    hi_fc = c(Inf, Inf),
    rhs = -5,
    h_fix = 0,
    lam_init = 0
  )
  testthat::expect_false(res_inf$done[[1L]])
})

testthat::test_that("CBS auto_bound_active handles partial NA, stock_variation, discrepancy GLS, and mixed diag", {
  # Mix: bound-active row with partial NA, unconstrained row, infeasible row
  cbs_mix <- tibble::tribble(
    ~production, ~food, ~feed, ~seed,    ~production_sd, ~food_sd, ~feed_sd,
    85,          100,   10,    NA_real_, 2,              3,        10,
    500,         350,   140,   10,       NA_real_,       NA_real_, NA_real_,
    100,         200,   NA_real_, NA_real_, 0,           0,        NA_real_
  )
  diag_m <- whep::diagnose_balance_truncation(
    cbs_mix,
    closure = "exact",
    options = list(auto_mc_draws = 80L, mc_seed = 42L)
  )

  # Conservation of stratum and element cell counts
  st <- diag_m$by_stratum
  n_ba_blk <- st$n_cells[st$stratum == "bound_active_block"]
  n_ba_cel <- st$n_cells[st$stratum == "bound_active_cell"]
  n_ba_sib <- st$n_cells[st$stratum == "bound_active_sibling"]
  n_non_ba <- st$n_cells[st$stratum == "non_bound_active"]

  testthat::expect_identical(diag_m$summary$n_blocks, 3L)
  testthat::expect_identical(diag_m$summary$n_feasible, 2L)
  testthat::expect_identical(diag_m$summary$n_bound_active_blocks, 1L)
  testthat::expect_identical(diag_m$summary$n_mc_triggered_blocks, 1L)
  testthat::expect_equal(diag_m$summary$frac_bound_active_blocks, 0.5)
  testthat::expect_true(diag_m$summary$point_invariant)
  testthat::expect_identical(n_ba_blk, n_ba_cel + n_ba_sib)
  testthat::expect_identical(n_ba_blk + n_non_ba, nrow(diag_m$cells))
  testthat::expect_identical(nrow(diag_m$cells), 7L)
  testthat::expect_true(all(diag_m$cells$row_id %in% c(1L, 2L)))
  testthat::expect_identical(sum(diag_m$by_element$n_cells), nrow(diag_m$cells))
  testthat::expect_identical(
    sum(diag_m$by_element$n_bound_active_cells),
    n_ba_cel
  )

  # Partial-NA bound-active row keeps NA on missing col & matches block solver
  rec_mc <- diag_m$reconciled_mc
  testthat::expect_true(is.na(rec_mc$seed_sd_post[[1L]]))
  testthat::expect_true(is.na(rec_mc$seed_sd_mc[[1L]]))
  testthat::expect_true(is.na(rec_mc$seed_q05[[1L]]))
  testthat::expect_true(is.na(rec_mc$seed_q95[[1L]]))
  blk_r1 <- whep::reconcile_balance_block(
    x0 = c(85, 100, 10),
    sd = c(2, 3, 10),
    g = c(1, -1, -1),
    options = list(
      mc_policy = "auto_bound_active",
      auto_mc_draws = 80L,
      mc_seed = 42L
    )
  )
  testthat::expect_equal(
    c(
      rec_mc$production_sd_post[[1L]],
      rec_mc$food_sd_post[[1L]],
      rec_mc$feed_sd_post[[1L]]
    ),
    blk_r1$elements$sd_post,
    tolerance = 1e-12
  )

  # Signed stock_variation (lower = -Inf) allows negative q05 while others >= 0
  cbs_sv <- tibble::tribble(
    ~production, ~food, ~feed, ~stock_variation, ~residuals,
    85,          100,   5,     -5,               2,
    500,         420,   100,   -20,              NA_real_
  )
  sd_custom <- c(
    production = 0.02,
    food = 0.02,
    feed = 0.80,
    stock_variation = 0.01
  )
  diag_sv <- whep::diagnose_balance_truncation(
    cbs_sv,
    closure = "exact",
    sd_rel = sd_custom,
    options = list(auto_mc_draws = 100L, mc_seed = 12L)
  )
  testthat::expect_true(diag_sv$summary$point_invariant)
  testthat::expect_identical(diag_sv$summary$n_bound_active_blocks, 1L)
  testthat::expect_lt(diag_sv$reconciled_mc$stock_variation_q05[[1L]], 0)
  testthat::expect_gte(diag_sv$reconciled_mc$feed_q05[[1L]], 0)
  testthat::expect_true(all(
    diag_sv$reconciled_mc$stock_variation_q05 <=
      diag_sv$reconciled_mc$stock_variation_q95
  ))

  # Discrepancy closure unconstrained GLS matches single-block solver to 1e-12
  cbs_u <- tibble::tribble(
    ~production, ~import, ~food, ~feed,
    500,         100,     420,   160
  )
  rec_du <- whep::reconcile_cbs_balances(
    cbs_u,
    closure = "discrepancy",
    options = list(mc_policy = "auto_bound_active", discrepancy_rel_sd = 0.05)
  )
  blk_du <- whep::reconcile_balance_block(
    x0 = c(500, 100, 420, 160),
    sd = c(500 * 0.03, 100 * 0.05, 420 * 0.08, 160 * 0.20),
    g = c(1, 1, -1, -1),
    options = list(
      mc_policy = "auto_bound_active",
      discrepancy_sd = max(600 * 0.05, 1e-3)
    )
  )
  testthat::expect_equal(
    c(
      rec_du$production_sd_post,
      rec_du$import_sd_post,
      rec_du$food_sd_post,
      rec_du$feed_sd_post
    ),
    blk_du$elements$sd_post,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    c(
      rec_du$production_q05,
      rec_du$import_q05,
      rec_du$food_q05,
      rec_du$feed_q05
    ),
    blk_du$elements$q05,
    tolerance = 1e-12
  )
})

testthat::test_that("all-infeasible, sd_floor=0, dt immutability, restricted provenance, and helper edges work", {
  # All-infeasible CBS
  cbs_inf <- tibble::tibble(
    production = c(100, 50),
    food = c(200, 90),
    production_sd = c(0, 0),
    food_sd = c(0, 0)
  )
  d_inf <- whep::diagnose_balance_truncation(
    cbs_inf,
    closure = "exact",
    options = list(auto_mc_draws = 20L, mc_seed = 5L)
  )
  testthat::expect_identical(d_inf$summary$n_blocks, 2L)
  testthat::expect_identical(d_inf$summary$n_feasible, 0L)
  testthat::expect_true(is.na(d_inf$summary$frac_bound_active_blocks))
  testthat::expect_true(d_inf$summary$point_invariant)
  testthat::expect_identical(nrow(d_inf$cells), 0L)
  testthat::expect_identical(nrow(d_inf$by_stratum), 4L)
  testthat::expect_true(all(d_inf$by_stratum$n_cells == 0L))
  testthat::expect_identical(nrow(d_inf$by_element), 2L)
  testthat::expect_true(all(d_inf$by_element$n_cells == 0L))

  # sd_floor = 0 with all-zero row produces finite zero shifts (no NaN/Inf)
  cbs_z <- tibble::tibble(
    production = c(0, 85),
    food = c(0, 100),
    feed = c(0, 10)
  )
  d_z <- whep::diagnose_balance_truncation(
    cbs_z,
    options = list(sd_floor = 0, auto_mc_draws = 40L, mc_seed = 7L)
  )
  testthat::expect_true(d_z$summary$point_invariant)
  row1_cells <- d_z$cells[d_z$cells$row_id == 1L, ]
  testthat::expect_true(all(row1_cells$rel_shift_sd == 0))
  testthat::expect_true(all(row1_cells$rel_shift_sd_prior == 0))
  testthat::expect_false(any(is.nan(d_z$cells$rel_shift_sd)))

  # .rbt_max_point_diff returns Inf on NA pattern mismatch
  t1 <- tibble::tibble(
    production = c(10, NA_real_),
    balance_discrepancy = c(0, 0),
    balance_residual = c(0, 0)
  )
  t2 <- tibble::tibble(
    production = c(10, 5),
    balance_discrepancy = c(0, 0),
    balance_residual = c(0, 0)
  )
  testthat::expect_identical(
    whep:::.rbt_max_point_diff(t1, t2, "production"),
    Inf
  )

  # .rbt_safe_quantiles handles empty, all-nonfinite, singleton, and mixed
  q_emp <- whep:::.rbt_safe_quantiles(numeric(0L))
  testthat::expect_true(all(is.na(q_emp)))
  q_bad <- whep:::.rbt_safe_quantiles(c(NA_real_, Inf, NaN))
  testthat::expect_true(all(is.na(q_bad)))
  q_one <- whep:::.rbt_safe_quantiles(c(NA_real_, 3.5, Inf))
  testthat::expect_equal(unname(q_one), c(3.5, 3.5, 3.5))

  # data.table input immutability + restricted provenance across ALL 6 slots
  cbs_dt <- data.table::as.data.table(.rbt_test_mixed_cbs())
  cbs_dt <- whep::whep_carry_access(
    cbs_dt,
    tibble::tibble(data_access = "restricted")
  )
  snap_dt <- serialize(cbs_dt, NULL)
  diag_dt <- whep::diagnose_balance_truncation(
    cbs_dt,
    closure = "exact",
    options = list(auto_mc_draws = 30L, mc_seed = 7L)
  )
  testthat::expect_identical(serialize(cbs_dt, NULL), snap_dt)
  for (nm in c(
    "summary",
    "by_stratum",
    "by_element",
    "cells",
    "reconciled_closed",
    "reconciled_mc"
  )) {
    testthat::expect_s3_class(diag_dt[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(diag_dt[[nm]]),
      "restricted"
    )
    testthat::expect_null(attr(diag_dt[[nm]], ".internal.selfref"))
  }

  # 0-row restricted CBS preserves provenance on all 6 outputs
  diag_e <- whep::diagnose_balance_truncation(cbs_dt[0L, ])
  for (nm in names(diag_e)) {
    testthat::expect_s3_class(diag_e[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(diag_e[[nm]]),
      "restricted"
    )
  }

  # Additional validation abort paths
  cbs <- .rbt_test_mixed_cbs()
  testthat::expect_error(
    whep::diagnose_balance_truncation(tibble::tibble(production = 100)),
    "supply column and one use column"
  )
  testthat::expect_error(
    whep::diagnose_balance_truncation(
      tibble::tibble(production = Inf, food = 100)
    ),
    "finite numeric"
  )
  testthat::expect_error(
    whep::diagnose_balance_truncation(
      tibble::tibble(production = 100, food = 100, food_sd = -1)
    ),
    "non-negative finite numeric"
  )
  testthat::expect_error(
    whep::diagnose_balance_truncation(
      tibble::tibble(production = 100, food = 90, residuals = Inf)
    ),
    "finite numeric"
  )
  for (bad_s in list("42", NA, NaN, c(1L, 2L))) {
    testthat::expect_error(
      whep::diagnose_balance_truncation(cbs, options = list(seed = bad_s)),
      "finite number"
    )
    testthat::expect_error(
      whep::diagnose_balance_truncation(cbs, options = list(mc_seed = bad_s)),
      "finite number"
    )
  }
  for (bad_d in list(0L, -5L, NA_integer_, Inf, c(10L, 20L))) {
    testthat::expect_error(
      whep::diagnose_balance_truncation(
        cbs,
        options = list(auto_mc_draws = bad_d)
      ),
      "integer >= 2"
    )
  }
  for (bad_dr in list(0, Inf, NA_real_, "0.05")) {
    testthat::expect_error(
      whep::diagnose_balance_truncation(
        cbs,
        options = list(discrepancy_rel_sd = bad_dr)
      ),
      "positive finite"
    )
  }
  for (bad_sf in list(Inf, NA_real_, "0")) {
    testthat::expect_error(
      whep::diagnose_balance_truncation(cbs, options = list(sd_floor = bad_sf)),
      "non-negative finite"
    )
  }
})

testthat::test_that("RBT-1: auto_mc_draws and seed/mc_seed reject out-of-int32 and fractional values", {
  cbs <- .rbt_test_mixed_cbs()
  over_max <- as.numeric(.Machine$integer.max) + 1

  for (bad_draws in list(1e12, over_max)) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::reconcile_balance_block(
          c(85, 10, 100),
          c(2, 6, 3),
          c(1, -1, -1),
          options = list(
            mc_policy = "auto_bound_active",
            auto_mc_draws = bad_draws
          )
        ),
        "integer >= 2"
      )
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_balance_truncation(
          cbs,
          options = list(auto_mc_draws = bad_draws)
        ),
        "integer >= 2"
      )
    )
  }

  for (bad_seed in list(1e12, -1e12, over_max, -over_max, 42.5)) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::reconcile_balance_block(
          c(85, 10, 100),
          c(2, 6, 3),
          c(1, -1, -1),
          options = list(
            mc_policy = "auto_bound_active",
            auto_mc_draws = 10L,
            seed = bad_seed
          )
        ),
        "finite number"
      )
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::reconcile_balance_block(
          c(85, 10, 100),
          c(2, 6, 3),
          c(1, -1, -1),
          options = list(
            mc_policy = "auto_bound_active",
            auto_mc_draws = 10L,
            mc_seed = bad_seed
          )
        ),
        "finite number"
      )
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_balance_truncation(
          cbs,
          options = list(auto_mc_draws = 10L, mc_seed = bad_seed)
        ),
        "finite number"
      )
    )
  }
})

testthat::test_that("RBT-2: non-numeric or NaN residuals abort cleanly without base warnings", {
  for (bad_res in list("bad", factor("1"), TRUE, NaN)) {
    cbs_bad <- tibble::tibble(
      production = 100,
      food = 90,
      residuals = bad_res
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_balance_truncation(
          cbs_bad,
          options = list(auto_mc_draws = 10L)
        ),
        "finite numeric"
      )
    )
  }
})
