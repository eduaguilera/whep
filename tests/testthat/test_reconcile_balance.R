.rb_test_cbs_fixture <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~other_uses,
    ~stock_addition,
    2000L, 203L, 2511L, 5000, 1000, 0, 500, 3000, 1500, 200, 500, 300, 0,
    2000L, 68L, 2514L, 3000, 500, 0, 200, 2000, 800, 100, 200, 100, 0,
    2000L, 79L, 2517L, 800, 50, 0, 50, 900, 10, 20, 150, 20, 0
  )
}

.rb_quad_obj <- function(x, x0, sd) {
  pos <- sd > 0
  0.5 * sum(((x[pos] - x0[pos]) / sd[pos])^2)
}

testthat::test_that("unconstrained block matches closed-form Stone-Byron GLS", {
  x0 <- c(120, 30, 80, 50)
  sd <- c(4, 10, 8, 12)
  g <- c(1, 1, -1, -1)
  rhs <- 5

  fit <- reconcile_balance_block(x0, sd, g, rhs = rhs)

  v <- sd^2
  denom <- sum(g^2 * v)
  x_manual <- x0 - v * g * (sum(g * x0) - rhs) / denom
  sd_post_manual <- sqrt(v - (v * g)^2 / denom)

  testthat::expect_s3_class(fit, "whep_balance_fit")
  testthat::expect_true(fit$feasible)
  testthat::expect_equal(fit$discrepancy, 0)
  testthat::expect_lt(abs(fit$residual), 1e-12)
  testthat::expect_equal(fit$elements$value, x_manual, tolerance = 1e-10)
  testthat::expect_equal(
    fit$elements$adjustment,
    x_manual - x0,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    fit$elements$sd_post,
    sd_post_manual,
    tolerance = 1e-10
  )
  testthat::expect_true(all(!fit$elements$bound_active))
})

testthat::test_that("high-trust official element barely moves vs uncertain", {
  fit <- reconcile_balance_block(
    x0 = c(1000, 900),
    sd = c(1, 30),
    g = c(1, -1)
  )

  adj <- abs(fit$elements$adjustment)
  testthat::expect_true(fit$feasible)
  testthat::expect_lt(abs(fit$residual), 1e-12)
  testthat::expect_gt(adj[2L] / sum(adj), 0.95)
  testthat::expect_lt(adj[1L], 0.2)
})

testthat::test_that("fixed and zero-coefficient coordinates are handled", {
  fit <- reconcile_balance_block(
    x0 = c(100, 80, 42),
    sd = c(0, 10, 5),
    g = c(1, -1, 0)
  )

  testthat::expect_true(fit$feasible)
  testthat::expect_equal(fit$elements$value, c(100, 100, 42), tolerance = 1e-12)
  testthat::expect_equal(fit$elements$sd_post, c(0, 0, 5), tolerance = 1e-12)
  testthat::expect_lt(abs(fit$residual), 1e-12)
})

testthat::test_that("non-negativity bound holds small element at zero", {
  fit <- reconcile_balance_block(
    x0 = c(85, 10, 100),
    sd = c(2, 6, 3),
    g = c(1, -1, -1)
  )

  expected <- c(85 + 4 * 15 / 13, 0, 100 - 9 * 15 / 13)

  testthat::expect_true(fit$feasible)
  testthat::expect_lt(abs(fit$residual), 1e-10)
  testthat::expect_equal(fit$elements$value[2L], 0)
  testthat::expect_equal(fit$elements$bound_active, c(FALSE, TRUE, FALSE))
  testthat::expect_equal(fit$elements$value, expected, tolerance = 1e-10)
  testthat::expect_true(all(fit$elements$value >= 0))
})

testthat::test_that("bounded block satisfies KKT optimality on random cases", {
  withr::with_seed(2026L, {
    for (trial in seq_len(25L)) {
      p <- sample(4L:10L, 1L)
      g <- sample(c(-1, 1), p, replace = TRUE)
      if (all(g == 1) || all(g == -1)) {
        g[1L] <- -g[1L]
      }
      lower <- stats::runif(p, 0, 5)
      upper <- lower + stats::runif(p, 5, 40)
      x_feas <- stats::runif(p, lower, upper)
      rhs <- sum(g * x_feas)
      x0 <- x_feas + stats::rnorm(p, sd = 25)
      sd <- stats::runif(p, 1, 15)

      fit <- reconcile_balance_block(
        x0,
        sd,
        g,
        rhs = rhs,
        options = list(lower = lower, upper = upper)
      )

      x_hat <- fit$elements$value
      lam <- fit$lambda
      grad <- (x_hat - x0) / sd^2 - lam * g

      testthat::expect_true(fit$feasible)
      testthat::expect_lt(abs(fit$residual), 1e-10)
      testthat::expect_true(all(x_hat >= lower - 1e-11))
      testthat::expect_true(all(x_hat <= upper + 1e-11))

      interior <- (x_hat > lower + 1e-9) & (x_hat < upper - 1e-9)
      at_lo <- x_hat <= lower + 1e-9
      at_hi <- x_hat >= upper - 1e-9

      if (any(interior)) {
        testthat::expect_lt(max(abs(grad[interior])), 1e-9)
      }
      if (any(at_lo)) {
        testthat::expect_true(all(grad[at_lo] >= -1e-9))
      }
      if (any(at_hi)) {
        testthat::expect_true(all(grad[at_hi] <= 1e-9))
      }

      obj_hat <- .rb_quad_obj(x_hat, x0, sd)
      for (alpha in c(0.01, 0.1, 0.5, 1.0)) {
        x_alt <- (1 - alpha) * x_hat + alpha * x_feas
        testthat::expect_lte(obj_hat, .rb_quad_obj(x_alt, x0, sd) + 1e-10)
      }
    }
  })
})

testthat::test_that("explicit discrepancy_sd interpolates exact and slack", {
  x0 <- c(120, 80)
  sd <- c(4, 6)
  g <- c(1, -1)

  fit_exact <- reconcile_balance_block(x0, sd, g)
  fit_tiny <- reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(discrepancy_sd = 1e-5)
  )
  fit_mid <- reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(discrepancy_sd = 10)
  )
  fit_huge <- reconcile_balance_block(
    x0,
    sd,
    g,
    options = list(discrepancy_sd = 1e5)
  )

  testthat::expect_equal(
    fit_tiny$elements$value,
    fit_exact$elements$value,
    tolerance = 1e-6
  )
  testthat::expect_lt(abs(fit_tiny$discrepancy), 1e-6)

  testthat::expect_equal(fit_mid$discrepancy, 40 * 100 / 152, tolerance = 1e-10)
  testthat::expect_lt(abs(fit_mid$residual), 1e-12)

  testthat::expect_equal(fit_huge$discrepancy, 40, tolerance = 1e-4)
  testthat::expect_equal(fit_huge$elements$value, x0, tolerance = 1e-4)
  testthat::expect_lt(abs(fit_huge$residual), 1e-10)
})

testthat::test_that("infeasible blocks return feasible = FALSE cleanly", {
  fit_low <- reconcile_balance_block(
    x0 = c(10, 20),
    sd = c(2, 3),
    g = c(1, 1),
    rhs = -5,
    options = list(lower = 0, upper = Inf)
  )
  fit_high <- reconcile_balance_block(
    x0 = c(5, 5),
    sd = c(1, 1),
    g = c(1, 1),
    rhs = 25,
    options = list(lower = 0, upper = 10)
  )
  fit_inverted <- reconcile_balance_block(
    x0 = c(5, 5),
    sd = c(1, 1),
    g = c(1, -1),
    options = list(lower = 10, upper = 5)
  )
  fit_fixed <- reconcile_balance_block(
    x0 = c(10, 5),
    sd = c(0, 0),
    g = c(1, -1)
  )

  for (fit in list(fit_low, fit_high, fit_inverted, fit_fixed)) {
    testthat::expect_false(fit$feasible)
    testthat::expect_true(all(is.finite(fit$elements$value)))
    testthat::expect_false(any(is.nan(fit$elements$value)))
    testthat::expect_true(is.finite(fit$residual))
  }
})

testthat::test_that("Monte Carlo draws preserve seed and quantify bound spread", {
  set.seed(77L)
  seed_before <- .Random.seed

  fit <- reconcile_balance_block(
    x0 = c(85, 10, 100),
    sd = c(2, 6, 3),
    g = c(1, -1, -1),
    options = list(mc_draws = 300L, seed = 123L)
  )

  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_true(
    all(c("sd_mc", "q05", "q95") %in% names(fit$elements))
  )
  testthat::expect_true(all(fit$elements$q05 >= 0))
  testthat::expect_true(all(fit$elements$q05 <= fit$elements$value + 1e-12))
  testthat::expect_true(all(fit$elements$sd_mc > 0))

  fit2 <- reconcile_balance_block(
    x0 = c(85, 10, 100),
    sd = c(2, 6, 3),
    g = c(1, -1, -1),
    options = list(mc_draws = 300L, seed = 123L)
  )
  testthat::expect_equal(fit$elements$sd_mc, fit2$elements$sd_mc)
  testthat::expect_equal(fit$elements$q05, fit2$elements$q05)
})

testthat::test_that("multi-constraint solver reconciles 2-level hierarchy", {
  g_mat <- matrix(
    c(
      1,
      -1,
      -1,
      0,
      0,
      -1,
      0,
      0,
      1,
      1
    ),
    nrow = 2L,
    byrow = TRUE
  )
  x0 <- c(90, 105, 8, 55, 45)
  sd <- c(3, 4, 12, 5, 5)

  fit <- reconcile_balance_multi(x0, sd, g_mat)

  testthat::expect_true(fit$converged)
  testthat::expect_lt(fit$max_residual, 1e-9)
  testthat::expect_true(all(fit$value >= 0))
  testthat::expect_equal(fit$value[3L], 0)
  testthat::expect_true(fit$bound_active[3L])
  testthat::expect_equal(
    fit$value[1L],
    fit$value[2L] + fit$value[3L],
    tolerance = 1e-9
  )
  testthat::expect_equal(
    fit$value[4L] + fit$value[5L],
    fit$value[1L],
    tolerance = 1e-9
  )

  g_sp <- Matrix::Matrix(g_mat, sparse = TRUE)
  fit_sp <- reconcile_balance_multi(x0, sd, g_sp)
  testthat::expect_true(fit_sp$converged)
  testthat::expect_equal(fit_sp$value, fit$value, tolerance = 1e-9)
  testthat::expect_equal(fit_sp$sd_post, fit$sd_post, tolerance = 1e-9)
})

testthat::test_that("multi-constraint matches single-block solver for 1 row", {
  x0 <- c(85, 10, 100)
  sd <- c(2, 6, 3)
  g <- c(1, -1, -1)

  blk <- reconcile_balance_block(x0, sd, g)
  mlt <- reconcile_balance_multi(x0, sd, matrix(g, nrow = 1L))

  testthat::expect_true(mlt$converged)
  testthat::expect_equal(mlt$value, blk$elements$value, tolerance = 1e-9)
  testthat::expect_equal(mlt$sd_post, blk$elements$sd_post, tolerance = 1e-9)
  testthat::expect_equal(mlt$bound_active, blk$elements$bound_active)
})

testthat::test_that("multi-constraint handles redundant rows and fixed elems", {
  g_mat <- matrix(
    c(
      1,
      -1,
      -1,
      2,
      -2,
      -2
    ),
    nrow = 2L,
    byrow = TRUE
  )
  fit <- reconcile_balance_multi(
    x0 = c(100, 60, 50),
    sd = c(0, 5, 10),
    g_mat = g_mat
  )

  testthat::expect_true(fit$converged)
  testthat::expect_lt(fit$max_residual, 1e-9)
  testthat::expect_equal(fit$value[1L], 100)
  testthat::expect_equal(fit$sd_post[1L], 0)
  testthat::expect_equal(sum(fit$value[2L:3L]), 100, tolerance = 1e-9)
})

testthat::test_that("multi-constraint handles trade margins and infeasibility", {
  g_mat <- matrix(
    c(
      1,
      1,
      0,
      0,
      0,
      0,
      1,
      1,
      1,
      0,
      1,
      0,
      0,
      1,
      0,
      1
    ),
    nrow = 4L,
    byrow = TRUE
  )
  rhs <- c(60, 40, 70, 30)
  x0 <- c(50, 2, 30, 35)
  sd <- c(5, 10, 6, 8)

  fit <- reconcile_balance_multi(x0, sd, g_mat, rhs = rhs)
  testthat::expect_true(fit$converged)
  testthat::expect_lt(fit$max_residual, 1e-9)
  testthat::expect_true(all(fit$value >= 0))
  testthat::expect_equal(as.numeric(g_mat %*% fit$value), rhs, tolerance = 1e-9)

  infeas <- reconcile_balance_multi(
    x0 = c(5, 5),
    sd = c(1, 1),
    g_mat = matrix(c(1, 1), nrow = 1L),
    rhs = -10,
    options = list(max_iter = 20L)
  )
  testthat::expect_false(infeas$converged)
})

testthat::test_that("multi-constraint converges on redundant constraints across scales", {
  g_mat <- matrix(
    c(
      1,
      1,
      0,
      0,
      0,
      0,
      1,
      1,
      1,
      0,
      1,
      0,
      0,
      1,
      0,
      1
    ),
    nrow = 4L,
    byrow = TRUE
  )
  x0 <- c(50, 2, 30, 35)
  sd <- c(5, 10, 6, 8)
  rhs <- c(60, 40, 70, 30)

  ref <- reconcile_balance_multi(x0, sd, g_mat[1L:3L, ], rhs = rhs[1L:3L])
  fit_tight <- reconcile_balance_multi(
    x0,
    sd,
    g_mat,
    rhs = rhs,
    options = list(tol = 1e-10)
  )
  testthat::expect_true(fit_tight$converged)
  testthat::expect_lt(fit_tight$max_residual, 1e-10)
  testthat::expect_equal(fit_tight$value, ref$value, tolerance = 1e-10)
  testthat::expect_equal(fit_tight$sd_post, ref$sd_post, tolerance = 1e-10)

  fit_scaled <- reconcile_balance_multi(
    x0 * 1000,
    sd * 1000,
    g_mat,
    rhs = rhs * 1000
  )
  testthat::expect_true(fit_scaled$converged)
  testthat::expect_lt(fit_scaled$max_residual, 1e-9)
  testthat::expect_equal(fit_scaled$value, ref$value * 1000, tolerance = 1e-7)

  fit_sparse <- reconcile_balance_multi(
    x0 * 1000,
    sd * 1000,
    Matrix::Matrix(g_mat, sparse = TRUE),
    rhs = rhs * 1000
  )
  testthat::expect_true(fit_sparse$converged)
  testthat::expect_lt(fit_sparse$max_residual, 1e-9)
  testthat::expect_equal(fit_sparse$value, fit_scaled$value, tolerance = 1e-7)

  # National balances plus redundant world balance (sum of rows 1 and 2)
  g_world <- matrix(
    c(
      1,
      -1,
      0,
      0,
      0,
      0,
      1,
      -1,
      1,
      -1,
      1,
      -1
    ),
    nrow = 3L,
    byrow = TRUE
  )
  fit_world <- reconcile_balance_multi(
    x0 = c(100, 90, 200, 215) * 1000,
    sd = c(5, 8, 6, 10) * 1000,
    g_mat = g_world
  )
  ref_world <- reconcile_balance_multi(
    x0 = c(100, 90, 200, 215) * 1000,
    sd = c(5, 8, 6, 10) * 1000,
    g_mat = g_world[1L:2L, ]
  )
  testthat::expect_true(fit_world$converged)
  testthat::expect_lt(fit_world$max_residual, 1e-9)
  testthat::expect_equal(fit_world$value, ref_world$value, tolerance = 1e-7)

  # Fixed-variable-induced redundancy and consistent zero row
  g_fix <- matrix(c(1, 1, 0, 0, 1, 1, 0, 0, 0), nrow = 3L, byrow = TRUE)
  fit_fix <- reconcile_balance_multi(
    x0 = c(10, 5, 20) * 1000,
    sd = c(0, 5, 0) * 1000,
    g_mat = g_fix,
    rhs = c(20, 30, 0) * 1000
  )
  testthat::expect_true(fit_fix$converged)
  testthat::expect_lt(fit_fix$max_residual, 1e-9)
  testthat::expect_equal(fit_fix$value, c(10, 10, 20) * 1000, tolerance = 1e-9)

  # All-zero consistent constraint and all-fixed consistent/inconsistent inputs
  fit_z0 <- reconcile_balance_multi(
    c(5, 5),
    c(1, 2),
    matrix(0, nrow = 2L, ncol = 2L),
    rhs = c(0, 0)
  )
  testthat::expect_true(fit_z0$converged)
  testthat::expect_equal(fit_z0$max_residual, 0)
  testthat::expect_equal(fit_z0$sd_post, c(1, 2))

  fit_af_ok <- reconcile_balance_multi(
    c(10, 10),
    c(0, 0),
    matrix(c(1, -1), nrow = 1L),
    rhs = 0
  )
  fit_af_bad <- reconcile_balance_multi(
    c(10, 5),
    c(0, 0),
    matrix(c(1, -1), nrow = 1L),
    rhs = 0
  )
  testthat::expect_true(fit_af_ok$converged)
  testthat::expect_equal(fit_af_ok$max_residual, 0)
  testthat::expect_false(fit_af_bad$converged)
  testthat::expect_equal(fit_af_bad$max_residual, 5)
})

testthat::test_that("multi-constraint converges under active-set and ridge singularity", {
  # Full-rank G whose active-set Gram becomes rank-deficient when bounds clamp
  g_act <- matrix(
    c(
      1,
      1,
      0,
      0,
      1,
      0,
      0,
      0,
      1,
      1,
      0,
      0,
      1,
      0,
      1,
      0,
      1,
      1
    ),
    nrow = 3L,
    byrow = TRUE
  )
  scale_big <- 1e6
  fit_act <- reconcile_balance_multi(
    x0 = c(80, 1, 60, 1, 80, 1) * scale_big,
    sd = c(5, 20, 5, 20, 5, 20) * scale_big,
    g_mat = g_act,
    rhs = c(100, 40, 140) * scale_big
  )
  testthat::expect_true(fit_act$converged)
  testthat::expect_lt(fit_act$max_residual, 1e-9)
  testthat::expect_true(all(fit_act$value >= 0))

  # Forced ridge fallback (simulating Windows LAPACK 3.12.1 singular solve)
  g_trade <- matrix(
    c(
      1,
      1,
      0,
      0,
      0,
      0,
      1,
      1,
      1,
      0,
      1,
      0,
      0,
      1,
      0,
      1
    ),
    nrow = 4L,
    byrow = TRUE
  )
  x0 <- c(50, 2, 30, 35)
  sd <- c(5, 10, 6, 8)
  rhs <- c(60, 40, 70, 30)
  ref <- reconcile_balance_multi(x0, sd, g_trade[1L:3L, ], rhs = rhs[1L:3L])

  orig_solve <- whep:::.rb_solve_linear_step
  testthat::local_mocked_bindings(
    .rb_solve_linear_step = function(h_mat, b, ridges = NULL) {
      if (is.null(ridges)) {
        d_scale <- max(1, mean(abs(Matrix::diag(h_mat))))
        ridges <- c(1e-10, 1e-8, 1e-6, 1e-4, 1e-2) * d_scale
      }
      orig_solve(h_mat, b, ridges = ridges)
    }
  )

  fit_ridge <- reconcile_balance_multi(
    x0,
    sd,
    g_trade[1L:3L, ],
    rhs = rhs[1L:3L],
    options = list(tol = 1e-10)
  )
  testthat::expect_true(fit_ridge$converged)
  testthat::expect_lt(fit_ridge$max_residual, 1e-10)
  testthat::expect_equal(fit_ridge$value, ref$value, tolerance = 1e-9)

  fit_ridge_scaled <- reconcile_balance_multi(
    x0 * 1000,
    sd * 1000,
    g_trade[1L:3L, ],
    rhs = rhs[1L:3L] * 1000
  )
  testthat::expect_true(fit_ridge_scaled$converged)
  testthat::expect_lt(fit_ridge_scaled$max_residual, 1e-9)
  testthat::expect_equal(
    fit_ridge_scaled$value,
    ref$value * 1000,
    tolerance = 1e-7
  )

  fit_ridge_red <- reconcile_balance_multi(
    x0 * 1000,
    sd * 1000,
    g_trade,
    rhs = rhs * 1000
  )
  testthat::expect_true(fit_ridge_red$converged)
  testthat::expect_lt(fit_ridge_red$max_residual, 1e-9)
  testthat::expect_equal(
    fit_ridge_red$value,
    ref$value * 1000,
    tolerance = 1e-7
  )
})

testthat::test_that("multi-constraint detects inconsistent redundant constraints", {
  # Trade margins where row sums (100) != column sums (105)
  g_trade <- matrix(
    c(
      1,
      1,
      0,
      0,
      0,
      0,
      1,
      1,
      1,
      0,
      1,
      0,
      0,
      1,
      0,
      1
    ),
    nrow = 4L,
    byrow = TRUE
  )
  fit_bad <- reconcile_balance_multi(
    x0 = c(50, 2, 30, 35),
    sd = c(5, 10, 6, 8),
    g_mat = g_trade,
    rhs = c(60, 40, 70, 35)
  )
  testthat::expect_false(fit_bad$converged)
  testthat::expect_gt(fit_bad$max_residual, 1.2)
  testthat::expect_true(all(is.finite(fit_bad$value)))

  # Conflicting duplicate rows
  g_dup <- matrix(c(1, 1, 1, 1), nrow = 2L, byrow = TRUE)
  fit_dup <- reconcile_balance_multi(c(5, 5), c(1, 1), g_dup, rhs = c(10, 12))
  testthat::expect_false(fit_dup$converged)
  testthat::expect_gt(fit_dup$max_residual, 0.9)

  # Inconsistent zero row alongside valid constraint
  g_zero <- matrix(c(1, 1, 0, 0), nrow = 2L, byrow = TRUE)
  fit_zero <- reconcile_balance_multi(c(5, 5), c(1, 1), g_zero, rhs = c(10, 5))
  testthat::expect_false(fit_zero$converged)
  testthat::expect_gte(fit_zero$max_residual, 5 - 1e-9)

  # Fixed-variable-induced inconsistency (implies x2 = 10 and x2 = 15)
  g_fix <- matrix(c(1, 1, 0, 0, 1, 1), nrow = 2L, byrow = TRUE)
  fit_fix_bad <- reconcile_balance_multi(
    x0 = c(10, 5, 20),
    sd = c(0, 5, 0),
    g_mat = g_fix,
    rhs = c(20, 35)
  )
  testthat::expect_false(fit_fix_bad$converged)
  testthat::expect_gt(fit_fix_bad$max_residual, 2.4)

  # Differently scaled independent rows must not be dropped as redundant
  g_scale <- matrix(c(1e4, 1e4, 1e-3, -1e-3), nrow = 2L, byrow = TRUE)
  fit_scale <- reconcile_balance_multi(
    x0 = c(2, 0.5),
    sd = c(1, 1),
    g_mat = g_scale,
    rhs = c(2e4, 0)
  )
  testthat::expect_true(fit_scale$converged)
  testthat::expect_equal(fit_scale$value, c(1, 1), tolerance = 1e-9)
})

testthat::test_that("CBS exact closure satisfies check_supply_use_balance", {
  cbs <- .rb_test_cbs_fixture()
  rec <- reconcile_cbs_balances(cbs, closure = "exact")
  chk <- check_supply_use_balance(rec)

  testthat::expect_s3_class(rec, "tbl_df")
  testthat::expect_equal(nrow(rec), nrow(cbs))
  testthat::expect_true(all(rec$balance_feasible))
  testthat::expect_true(all(rec$balance_discrepancy == 0))
  testthat::expect_lt(max(abs(rec$balance_residual)), 1e-9)
  testthat::expect_true(all(rec$method_balance == "stone_byron_exact"))
  testthat::expect_true(all(chk$balanced))
  testthat::expect_true(all(chk$accounting_balanced))
})

testthat::test_that("CBS discrepancy closure satisfies accounting balance", {
  cbs <- .rb_test_cbs_fixture()
  rec <- reconcile_cbs_balances(
    cbs,
    closure = "discrepancy",
    options = list(discrepancy_rel_sd = 0.05)
  )
  chk <- check_supply_use_balance(rec)

  testthat::expect_true(all(rec$balance_feasible))
  testthat::expect_true(all(rec$method_balance == "stone_byron_discrepancy"))
  testthat::expect_true(all(chk$accounting_balanced))
  testthat::expect_lt(abs(rec$balance_discrepancy[1L]), 1e-10)
  testthat::expect_gt(abs(rec$balance_discrepancy[2L]), 1)
})

testthat::test_that("CBS honors explicit *_sd columns and signed stock_variation", {
  cbs_explicit <- .rb_test_cbs_fixture()[2L, ] |>
    dplyr::mutate(production_sd = 0)
  rec_exp <- reconcile_cbs_balances(cbs_explicit, closure = "exact")
  testthat::expect_equal(rec_exp$production, cbs_explicit$production)

  cbs_signed <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    item_cbs_code = 2511L,
    production = 80,
    import = 0,
    export = 0,
    food = 100,
    stock_variation = 0
  )
  rec_signed <- reconcile_cbs_balances(
    cbs_signed,
    closure = "exact",
    sd_rel = c(production = 0.01, food = 0.01, stock_variation = 10),
    options = list(sd_floor = 10)
  )
  testthat::expect_true(rec_signed$balance_feasible)
  testthat::expect_lt(rec_signed$stock_variation, 0)
  testthat::expect_lt(abs(rec_signed$balance_residual), 1e-10)
})

testthat::test_that("CBS supports empty input and seeded MC uncertainty", {
  empty_cbs <- .rb_test_cbs_fixture()[0L, ]
  rec_empty <- reconcile_cbs_balances(empty_cbs)
  testthat::expect_equal(nrow(rec_empty), 0L)
  testthat::expect_true(
    all(
      c(
        "balance_discrepancy",
        "balance_residual",
        "balance_bound_active",
        "balance_feasible",
        "method_balance"
      ) %in%
        names(rec_empty)
    )
  )

  set.seed(99L)
  seed_before <- .Random.seed
  rec_mc <- reconcile_cbs_balances(
    .rb_test_cbs_fixture()[2L, ],
    options = list(mc_draws = 50L, seed = 42L)
  )
  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_true("food_sd_mc" %in% names(rec_mc))
  testthat::expect_gt(rec_mc$food_sd_mc, 0)
})

testthat::test_that("CBS reconciles extended use columns and preserves NAs", {
  cbs_ext <- tibble::tibble(
    year = 2000L,
    area_code = 203L,
    item_cbs_code = 2559L,
    production = 5000,
    import = 100,
    stock_withdrawal = 0,
    export = 50,
    food = 0,
    feed = 0,
    seed = 0,
    processing = 0,
    processing_primary = 4800,
    other_uses = 0,
    losses = 120,
    tourist_consumption = NA_real_,
    stock_addition = 0
  )
  rec <- reconcile_cbs_balances(cbs_ext, closure = "exact")
  testthat::expect_true(rec$balance_feasible)
  testthat::expect_true(is.na(rec$tourist_consumption))
  testthat::expect_lt(abs(rec$balance_residual), 1e-9)
})

testthat::test_that("reconciliation functions abort on invalid arguments", {
  testthat::expect_error(
    reconcile_balance_block(numeric(), numeric(), numeric()),
    "non-empty"
  )
  testthat::expect_error(
    reconcile_balance_block(c(1, 2), c(-1, 1), c(1, -1)),
    "non-negative"
  )
  testthat::expect_error(
    reconcile_balance_block(
      c(1, 2),
      c(1, 1),
      c(1, -1),
      options = list(discrepancy_sd = 0)
    ),
    "positive"
  )
  testthat::expect_error(
    reconcile_balance_block(
      c(1, 2),
      c(1, 1),
      c(1, -1),
      options = list(unknown_opt = 1)
    ),
    "Unknown option"
  )
  testthat::expect_error(
    reconcile_balance_multi(c(1, 2), c(1, 1), matrix(1, nrow = 1L, ncol = 3L)),
    "column"
  )
  testthat::expect_error(
    reconcile_cbs_balances(list(a = 1)),
    "data frame"
  )
  testthat::expect_error(
    reconcile_cbs_balances(tibble::tibble(production = 100)),
    "supply column and one use column"
  )
  testthat::expect_error(
    reconcile_cbs_balances(.rb_test_cbs_fixture(), closure = "bad"),
    "exact"
  )
})

testthat::test_that("reconcile_cbs_balances honors non-zero FAOSTAT residuals", {
  cbs <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP",
    item_cbs_code = 2511L,
    production = 100,
    import = 20,
    stock_withdrawal = 0,
    export = 10,
    food = 60,
    feed = 30,
    seed = 5,
    processing = 0,
    other_uses = 5,
    stock_addition = 0,
    residuals = 4
  )
  rec <- reconcile_cbs_balances(cbs, closure = "exact")
  chk <- check_supply_use_balance(rec, tol = 1e-6)
  testthat::expect_true(all(chk$accounting_balanced))
})

testthat::test_that("reconcile helpers preserve caller inputs with polity_code", {
  cbs_base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code,
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~other_uses,
    ~stock_addition, ~production_sd,
    2001L, "FRA-1870-1940", 2514L, 3000, 500, 0, 200, 2000, 800, 100, 200, 100, 0, 15,
    2000L, "ESP-1846-1914", 2511L, 5000, 1000, 0, 500, 3000, 1500, 200, 500, 300, 0, 20
  )

  converters <- list(
    tbl = tibble::as_tibble,
    df = as.data.frame,
    dt = data.table::as.data.table
  )

  ref_exact <- NULL
  for (nm in names(converters)) {
    conv <- converters[[nm]]
    x_in <- conv(unserialize(serialize(cbs_base, NULL)))
    snap_x <- serialize(x_in, NULL)

    rec_ex <- reconcile_cbs_balances(x_in, closure = "exact")
    testthat::expect_identical(serialize(x_in, NULL), snap_x)
    testthat::expect_true("polity_code" %in% names(rec_ex))
    testthat::expect_false("area_code" %in% names(rec_ex))
    testthat::expect_true(all(check_supply_use_balance(rec_ex)$balanced))
    if (is.null(ref_exact)) {
      ref_exact <- rec_ex
    } else {
      testthat::expect_identical(rec_ex, ref_exact)
    }

    rec_disc <- reconcile_cbs_balances(x_in, closure = "discrepancy")
    testthat::expect_identical(serialize(x_in, NULL), snap_x)
    testthat::expect_true(
      all(check_supply_use_balance(rec_disc)$accounting_balanced)
    )

    if (nm == "dt") {
      snap_rec <- serialize(rec_ex, NULL)
      data.table::setorderv(x_in, "year")
      testthat::expect_identical(serialize(rec_ex, NULL), snap_rec)
    }
  }

  x0 <- c(120, 30, 80, 50)
  sd_v <- c(4, 10, 8, 12)
  g_v <- c(1, 1, -1, -1)
  snap_blk <- serialize(list(x0, sd_v, g_v), NULL)
  reconcile_balance_block(x0, sd_v, g_v)
  testthat::expect_identical(serialize(list(x0, sd_v, g_v), NULL), snap_blk)

  g_m <- matrix(c(1, -1, -1, 0, 0, -1, 0, 0, 1, 1), nrow = 2L, byrow = TRUE)
  x0_m <- c(90, 105, 8, 55, 45)
  sd_m <- c(3, 4, 12, 5, 5)
  snap_mlt <- serialize(list(x0_m, sd_m, g_m), NULL)
  reconcile_balance_multi(x0_m, sd_m, g_m)
  testthat::expect_identical(serialize(list(x0_m, sd_m, g_m), NULL), snap_mlt)
})

.rb_ref_cbs_row_by_row <- function(
  cbs,
  closure = "exact",
  sd_rel = NULL,
  options = list()
) {
  defaults <- c(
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
  if (!is.null(sd_rel)) {
    defaults[names(sd_rel)] <- unname(as.numeric(sd_rel))
  }
  disc_rel <- if (is.null(options$discrepancy_rel_sd)) {
    0.05
  } else {
    options$discrepancy_rel_sd
  }
  sd_floor <- if (is.null(options$sd_floor)) 1e-3 else options$sd_floor
  mc_draws <- if (is.null(options$mc_draws)) {
    0L
  } else {
    as.integer(options$mc_draws)
  }

  sup_all <- c("production", "import", "stock_withdrawal")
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
  sup_cols <- intersect(sup_all, names(cbs))
  use_cols <- intersect(use_all, names(cbs))
  has_sv <- ("stock_variation" %in% names(cbs)) &&
    !any(c("stock_withdrawal", "stock_addition") %in% names(cbs))
  cols <- c(sup_cols, use_cols, if (has_sv) "stock_variation")
  g <- c(
    rep(1, length(sup_cols)),
    rep(-1, length(use_cols)),
    if (has_sv) -1
  )
  lower <- c(
    rep(0, length(sup_cols) + length(use_cols)),
    if (has_sv) -Inf
  )
  is_sup <- c(
    rep(TRUE, length(sup_cols)),
    rep(FALSE, length(use_cols) + if (has_sv) 1L else 0L)
  )

  out <- tibble::as_tibble(cbs)
  n <- nrow(out)
  disc <- double(n)
  res <- double(n)
  b_act <- logical(n)
  feas <- logical(n)
  mc_mat <- if (mc_draws > 0L) matrix(NA_real_, n, length(cols)) else NULL

  for (i in seq_len(n)) {
    x_row <- vapply(cols, function(cl) as.numeric(out[[cl]][i]), double(1L))
    sd_row <- vapply(
      cols,
      function(cl) {
        xv <- as.numeric(out[[cl]][i])
        drv <- pmax(abs(xv) * defaults[[cl]], sd_floor)
        sd_cl <- paste0(cl, "_sd")
        if (sd_cl %in% names(out) && !is.na(out[[sd_cl]][i])) {
          as.numeric(out[[sd_cl]][i])
        } else {
          drv
        }
      },
      double(1L)
    )
    pres <- !is.na(x_row)
    if (!any(pres)) {
      disc[i] <- NA_real_
      res[i] <- NA_real_
      b_act[i] <- FALSE
      feas[i] <- FALSE
      next
    }
    rhs <- if ("residuals" %in% names(out) && !is.na(out$residuals[i])) {
      as.numeric(out$residuals[i])
    } else {
      0
    }
    disc_sd <- NULL
    if (closure == "discrepancy") {
      sm <- pres & is_sup
      ss <- if (any(sm)) sum(x_row[sm]) else 0
      sref <- if (ss > 0) ss else max(sum(abs(x_row[pres])), sd_floor, 1e-6)
      disc_sd <- disc_rel * sref
    }
    fit <- reconcile_balance_block(
      x0 = x_row[pres],
      sd = sd_row[pres],
      g = g[pres],
      rhs = rhs,
      options = list(
        lower = lower[pres],
        upper = Inf,
        discrepancy_sd = disc_sd,
        mc_draws = mc_draws,
        seed = NULL
      )
    )
    x_row[pres] <- fit$elements$value
    for (j in seq_along(cols)) {
      out[[cols[j]]][i] <- x_row[j]
    }
    disc[i] <- fit$discrepancy
    res[i] <- fit$residual
    b_act[i] <- any(fit$elements$bound_active)
    feas[i] <- fit$feasible
    if (mc_draws > 0L) {
      mc_mat[i, pres] <- fit$elements$sd_mc
    }
  }
  out$balance_discrepancy <- disc
  out$balance_residual <- res
  out$balance_bound_active <- b_act
  out$balance_feasible <- feas
  out$method_balance <- rep(paste0("stone_byron_", closure), n)
  if (mc_draws > 0L) {
    for (j in seq_along(cols)) {
      out[[paste0(cols[j], "_sd_mc")]] <- mc_mat[, j]
    }
  }
  out
}

testthat::test_that("reconcile_cbs_balances matches block solver across edge cases", {
  cbs_edge <- tibble::tribble(
    ~production, ~import, ~stock_withdrawal, ~export, ~food, ~feed,
    ~production_sd, ~import_sd, ~food_sd, ~residuals,
    # Interior positive row (no bounds active)
    500, 100, 20, 80, 400, 100, NA_real_, NA_real_, NA_real_, 0,
    # Already balanced with zero columns (bound_active must stay FALSE)
    300, 50, 0, 50, 250, 50, NA_real_, NA_real_, NA_real_, 0,
    # Imbalanced with zero supply & use columns (zero pre-clamping)
    300, 50, 0, 50, 200, 0, NA_real_, NA_real_, NA_real_, 0,
    # Multi-step positive cascade clamping
    1000, 5, 2, 1, 100, 2, 10, 50, 50, 0,
    # Explicit fixed supply (feasible)
    100, 0, NA_real_, 10, 80, 5, 0, 0, NA_real_, 0,
    # Explicit fixed supply (infeasible under exact, feasible under disc)
    100, 0, NA_real_, 10, 80, 5, 0, 0, NA_real_, 120,
    # All elements fixed and balanced
    100, NA_real_, NA_real_, NA_real_, 100, NA_real_, 0, NA_real_, 0, 0,
    # All elements fixed and imbalanced
    100, NA_real_, NA_real_, NA_real_, 80, NA_real_, 0, NA_real_, 0, 0,
    # Negative input with positive sd (fallback path)
    -10, 100, 0, 5, 80, 5, NA_real_, NA_real_, NA_real_, 0,
    # Negative input with sd = 0 (infeasible)
    -10, 100, 0, 5, 80, 5, 0, NA_real_, NA_real_, 0,
    # Huge explicit sd on zero column (cancellation guard)
    100, 0, 0, 10, 50, 10, 1, 1e6, 1, 0,
    # All-zero row with non-zero residual
    0, 0, 0, 0, 0, 0, NA_real_, NA_real_, NA_real_, 5,
    # All-NA row
    NA_real_, NA_real_, NA_real_, NA_real_, NA_real_, NA_real_,
    NA_real_, NA_real_, NA_real_, NA_real_,
    # Only use columns present (all clamp to zero)
    NA_real_, NA_real_, NA_real_, 40, 80, 10, NA_real_, NA_real_, NA_real_, 0
  )

  for (cl in c("exact", "discrepancy")) {
    got <- reconcile_cbs_balances(cbs_edge, closure = cl)
    ref <- .rb_ref_cbs_row_by_row(cbs_edge, closure = cl)

    testthat::expect_identical(names(got), names(ref))
    testthat::expect_identical(got$balance_feasible, ref$balance_feasible)
    testthat::expect_identical(
      got$balance_bound_active,
      ref$balance_bound_active
    )
    testthat::expect_identical(got$method_balance, ref$method_balance)

    num_cols <- c(
      "production",
      "import",
      "stock_withdrawal",
      "export",
      "food",
      "feed",
      "balance_discrepancy",
      "balance_residual"
    )
    for (nm in num_cols) {
      testthat::expect_identical(is.na(got[[nm]]), is.na(ref[[nm]]))
      ok <- !is.na(ref[[nm]])
      testthat::expect_equal(got[[nm]][ok], ref[[nm]][ok], tolerance = 1e-12)
    }
  }

  # sd_floor = 0 treats zero elements without explicit *_sd as fixed
  got_f0 <- reconcile_cbs_balances(
    cbs_edge,
    closure = "exact",
    options = list(sd_floor = 0)
  )
  ref_f0 <- .rb_ref_cbs_row_by_row(
    cbs_edge,
    closure = "exact",
    options = list(sd_floor = 0)
  )
  testthat::expect_identical(got_f0$balance_feasible, ref_f0$balance_feasible)
  testthat::expect_identical(
    got_f0$balance_bound_active,
    ref_f0$balance_bound_active
  )
  testthat::expect_equal(
    got_f0$production[!is.na(ref_f0$production)],
    ref_f0$production[!is.na(ref_f0$production)],
    tolerance = 1e-12
  )
})

testthat::test_that("reconcile_cbs_balances matches block solver on batch + stock_variation + MC", {
  withr::with_seed(2026L, {
    n <- 120L
    cbs_mix <- tibble::tibble(
      year = rep(2000L, n),
      production = stats::rlnorm(n, 6, 1.8),
      import = ifelse(stats::runif(n) < 0.7, stats::rlnorm(n, 4, 1.5), 0),
      stock_withdrawal = ifelse(
        stats::runif(n) < 0.2,
        stats::rlnorm(n, 3, 1),
        0
      ),
      export = ifelse(stats::runif(n) < 0.6, stats::rlnorm(n, 4, 1.5), 0),
      food = stats::rlnorm(n, 5.5, 1.8),
      feed = ifelse(stats::runif(n) < 0.5, stats::rlnorm(n, 4.5, 1.5), 0),
      stock_addition = ifelse(stats::runif(n) < 0.2, stats::rlnorm(n, 3, 1), 0)
    )
    cbs_sv <- tibble::tibble(
      production = stats::rlnorm(40L, 5, 1.2),
      import = ifelse(stats::runif(40L) < 0.5, stats::rlnorm(40L, 3, 1), 0),
      export = ifelse(stats::runif(40L) < 0.5, stats::rlnorm(40L, 3, 1), 0),
      food = stats::rlnorm(40L, 4.8, 1.2),
      stock_variation = stats::rnorm(40L, 0, 40)
    )
  })

  for (cl in c("exact", "discrepancy")) {
    got_m <- reconcile_cbs_balances(cbs_mix, closure = cl)
    ref_m <- .rb_ref_cbs_row_by_row(cbs_mix, closure = cl)
    testthat::expect_identical(
      got_m$balance_bound_active,
      ref_m$balance_bound_active
    )
    testthat::expect_equal(
      got_m$production,
      ref_m$production,
      tolerance = 1e-12
    )
    testthat::expect_equal(got_m$food, ref_m$food, tolerance = 1e-12)
    testthat::expect_equal(
      got_m$balance_discrepancy,
      ref_m$balance_discrepancy,
      tolerance = 1e-12
    )
    testthat::expect_lt(max(abs(got_m$balance_residual)), 1e-9)

    got_sv <- reconcile_cbs_balances(cbs_sv, closure = cl)
    ref_sv <- .rb_ref_cbs_row_by_row(cbs_sv, closure = cl)
    testthat::expect_equal(
      got_sv$stock_variation,
      ref_sv$stock_variation,
      tolerance = 1e-12
    )
    testthat::expect_identical(
      got_sv$balance_bound_active,
      ref_sv$balance_bound_active
    )
  }

  # Seeded MC uncertainty matches block-by-block solver on mixed rows
  cbs_mc <- tibble::tribble(
    ~production, ~import, ~food, ~feed, ~production_sd, ~food_sd,
    200, 50, 180, 40, NA_real_, NA_real_,
    100, 0, 80, 0, 0, 0,
    NA_real_, NA_real_, NA_real_, NA_real_, NA_real_, NA_real_,
    150, 10, 170, 5, NA_real_, NA_real_
  )
  got_mc <- reconcile_cbs_balances(
    cbs_mc,
    closure = "discrepancy",
    options = list(mc_draws = 40L, seed = 99L)
  )
  ref_mc <- withr::with_seed(
    99L,
    .rb_ref_cbs_row_by_row(
      cbs_mc,
      closure = "discrepancy",
      options = list(mc_draws = 40L)
    )
  )
  for (col in c(
    "production_sd_mc",
    "import_sd_mc",
    "food_sd_mc",
    "feed_sd_mc"
  )) {
    testthat::expect_identical(is.na(got_mc[[col]]), is.na(ref_mc[[col]]))
    ok <- !is.na(ref_mc[[col]])
    testthat::expect_equal(
      got_mc[[col]][ok],
      ref_mc[[col]][ok],
      tolerance = 1e-12
    )
  }

  # Non-finite residual aborts cleanly
  cbs_bad_rhs <- tibble::tibble(
    production = 100,
    food = 90,
    residuals = Inf
  )
  testthat::expect_error(
    reconcile_cbs_balances(cbs_bad_rhs),
    "finite"
  )
})
