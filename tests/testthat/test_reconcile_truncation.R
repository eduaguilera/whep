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
