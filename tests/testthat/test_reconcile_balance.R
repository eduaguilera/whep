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

testthat::test_that("multi-constraint handles scaled, bounded, and inconsistent systems", {
  g_2x2 <- matrix(
    c(1, 1, 0, 0, 0, 0, 1, 1, 1, 0, 1, 0, 0, 1, 0, 1),
    nrow = 4L,
    byrow = TRUE
  )
  for (sc in c(1e-3, 1, 1e3, 1e6)) {
    fit_sc <- reconcile_balance_multi(
      x0 = c(50, 2, 30, 35) * sc,
      sd = c(5, 10, 6, 8) * sc,
      g_mat = g_2x2,
      rhs = c(60, 40, 70, 30) * sc
    )
    testthat::expect_true(fit_sc$converged)
    testthat::expect_lt(fit_sc$max_residual, 1e-9)
  }

  g_ext <- matrix(c(1, 1, 0, 0, 1, 1, 1, 2, 1), nrow = 3L, byrow = TRUE)
  fit_ext <- reconcile_balance_multi(
    x0 = c(100, 100, 100),
    sd = c(1e6, 1, 1),
    g_mat = g_ext,
    rhs = c(210, 205, 415)
  )
  testthat::expect_true(fit_ext$converged)
  testthat::expect_lt(fit_ext$max_residual, 1e-9)

  g_3x3 <- matrix(0, nrow = 6L, ncol = 9L)
  g_3x3[1L, 1L:3L] <- 1
  g_3x3[2L, 4L:6L] <- 1
  g_3x3[3L, 7L:9L] <- 1
  g_3x3[4L, c(1L, 4L, 7L)] <- 1
  g_3x3[5L, c(2L, 5L, 8L)] <- 1
  g_3x3[6L, c(3L, 6L, 9L)] <- 1
  x_true <- c(30, 0, 20, 10, 25, 0, 0, 15, 40)
  fit_3x3 <- reconcile_balance_multi(
    x0 = c(28, -4, 24, 15, 20, -3, -2, 18, 36),
    sd = c(4, 6, 5, 3, 7, 5, 4, 6, 8),
    g_mat = g_3x3,
    rhs = as.numeric(g_3x3 %*% x_true)
  )
  testthat::expect_true(fit_3x3$converged)
  testthat::expect_lt(fit_3x3$max_residual, 1e-9)
  testthat::expect_true(all(fit_3x3$value >= 0))

  incons <- reconcile_balance_multi(
    x0 = c(10, 10),
    sd = c(2, 2),
    g_mat = matrix(c(1, 1, 2, 2), nrow = 2L, byrow = TRUE),
    rhs = c(10, 25),
    options = list(max_iter = 20L)
  )
  testthat::expect_false(incons$converged)

  g_big <- Matrix::bdiag(
    replicate(130L, Matrix::Matrix(g_2x2, sparse = TRUE), simplify = FALSE)
  )
  for (sc in c(1, 1e6)) {
    fit_big <- reconcile_balance_multi(
      x0 = rep(c(50, 2, 30, 35) * sc, 130L),
      sd = rep(c(5, 10, 6, 8) * sc, 130L),
      g_mat = g_big,
      rhs = rep(c(60, 40, 70, 30) * sc, 130L)
    )
    testthat::expect_true(fit_big$converged)
    testthat::expect_lt(fit_big$max_residual, 1e-9)
  }

  # Active-bound-induced rank deficiency on non-redundant g3 and redundant g4
  x0_ab <- c(46.45, 0, 0, 103.98)
  sd_ab <- c(9328.14, 41.52, 5380.81, 115.12)
  rhs_ab3 <- c(53.41, 99.52, 51.73)
  fit_ab3 <- reconcile_balance_multi(
    x0 = x0_ab,
    sd = sd_ab,
    g_mat = g_2x2[1L:3L, ],
    rhs = rhs_ab3
  )
  testthat::expect_true(fit_ab3$converged)
  testthat::expect_lt(fit_ab3$max_residual, 1e-9)

  rhs_ab4 <- c(rhs_ab3, (rhs_ab3[1L] + rhs_ab3[2L]) - rhs_ab3[3L])
  fit_ab4 <- reconcile_balance_multi(
    x0 = x0_ab,
    sd = sd_ab,
    g_mat = g_2x2,
    rhs = rhs_ab4
  )
  testthat::expect_true(fit_ab4$converged)
  testthat::expect_lt(fit_ab4$max_residual, 1e-9)

  # Exact non-integer large-scale redundant trade margins must reduce
  rhs_lg <- c(258351, 337779.6, 264192.2, 331938.4)
  reduce_fn <- if ("whep" %in% loadedNamespaces()) {
    whep:::.rb_reduce_constraints
  } else {
    .rb_reduce_constraints
  }
  red_lg <- reduce_fn(g_2x2, rhs_lg, 1e-9)
  testthat::expect_equal(nrow(red_lg$g_mat), 3L)
  fit_lg <- reconcile_balance_multi(
    x0 = c(120000, 140000, 150000, 180000),
    sd = c(1200, 15000, 8000, 22000),
    g_mat = g_2x2,
    rhs = rhs_lg
  )
  testthat::expect_true(fit_lg$converged)
  testthat::expect_equal(fit_lg$iterations, 0L)
  testthat::expect_lt(fit_lg$max_residual, 1e-9)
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


testthat::test_that("fast preclamp, MC quantile summary, and multi-balance fixed vars match exact refs", {
  withr::with_seed(123L, {
    mat <- matrix(stats::rnorm(5L * 77L, mean = 50, sd = 7), nrow = 5L)
  })
  got_sum <- whep:::.irp_rb_mc_summary(mat)
  testthat::expect_equal(
    got_sum$sd_mc,
    unname(apply(mat, 1L, stats::sd)),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    got_sum$q05,
    unname(apply(mat, 1L, stats::quantile, probs = 0.05, names = FALSE)),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    got_sum$q95,
    unname(apply(mat, 1L, stats::quantile, probs = 0.95, names = FALSE)),
    tolerance = 1e-14
  )

  one_draw <- matrix(c(10, 20), nrow = 2L, ncol = 1L)
  got_one <- whep:::.irp_rb_mc_summary(one_draw)
  testthat::expect_true(all(is.na(got_one$sd_mc)))
  testthat::expect_equal(got_one$q05, c(10, 20))
  testthat::expect_equal(got_one$q95, c(10, 20))

  g_mat <- matrix(
    c(1, 1, -1, -1, 0, 0, 0, 0, 1, -1, 1, -1),
    nrow = 2L,
    byrow = TRUE
  )
  fit_m <- reconcile_balance_multi(
    x0 = c(100, 0, 120, 10, 40, 25),
    sd = c(0, 5, 8, 6, 4, 4),
    g_mat = g_mat,
    rhs = c(0, 0),
    options = list(
      lower = c(0, 0, 0, 0, 30, 0),
      upper = c(Inf, Inf, Inf, Inf, 30, Inf)
    )
  )
  testthat::expect_true(fit_m$converged)
  testthat::expect_lt(fit_m$max_residual, 1e-9)
  testthat::expect_equal(fit_m$value[[1L]], 100, tolerance = 1e-12)
  testthat::expect_equal(fit_m$value[[5L]], 30, tolerance = 1e-12)
  testthat::expect_equal(fit_m$sd_post[[1L]], 0)
  testthat::expect_equal(fit_m$sd_post[[5L]], 0)
})

# -- Extended offline invariants, branches, provenance, and validation --------

testthat::test_that("block and multi solvers satisfy SD monotonicity, scaling, and symmetry", {
  x0 <- c(140, 25, 90, 45)
  sd <- c(3, 8, 6, 12)
  g <- c(1, 1, -1, -1)
  rhs <- 10

  fit_exact <- whep::reconcile_balance_block(x0, sd, g, rhs = rhs)
  testthat::expect_true(all(fit_exact$elements$sd_post >= 0))
  testthat::expect_true(
    all(fit_exact$elements$sd_post <= fit_exact$elements$sd_prior + 1e-12)
  )

  # Monotonicity in discrepancy_sd: larger discrepancy_sd increases |discrepancy|,
  # increases posterior SD toward prior SD, and shrinks element adjustments.
  dsd_grid <- c(1, 5, 20, 100)
  fits_d <- lapply(dsd_grid, \(d) {
    whep::reconcile_balance_block(
      x0,
      sd,
      g,
      rhs = rhs,
      options = list(discrepancy_sd = d)
    )
  })
  disc_abs <- vapply(fits_d, \(f) abs(f$discrepancy), numeric(1L))
  adj_norm <- vapply(
    fits_d,
    \(f) sqrt(sum(f$elements$adjustment^2)),
    numeric(1L)
  )
  testthat::expect_true(all(diff(disc_abs) > 0))
  testthat::expect_true(all(diff(adj_norm) < 0))

  sd_prev <- fit_exact$elements$sd_post
  for (f in fits_d) {
    testthat::expect_true(all(f$elements$sd_post >= sd_prev - 1e-12))
    testthat::expect_true(all(f$elements$sd_post <= sd + 1e-12))
    sd_prev <- f$elements$sd_post
  }

  # Monotonicity in element prior SD: raising sd[2] shifts more adjustment onto 2
  sd_hi <- c(3, 24, 6, 12)
  fit_lo <- whep::reconcile_balance_block(x0, sd, g, rhs = rhs)
  fit_hi <- whep::reconcile_balance_block(x0, sd_hi, g, rhs = rhs)
  share_lo <- abs(fit_lo$elements$adjustment[2L]) /
    sum(abs(fit_lo$elements$adjustment))
  share_hi <- abs(fit_hi$elements$adjustment[2L]) /
    sum(abs(fit_hi$elements$adjustment))
  testthat::expect_gt(share_hi, share_lo)

  # Positive scale equivariance on bounded discrepancy block
  sc <- 100
  opt_lo <- list(
    lower = c(0, 5, 0, 0),
    upper = c(Inf, 30, 120, Inf),
    discrepancy_sd = 7
  )
  opt_sc <- list(
    lower = opt_lo$lower * sc,
    upper = opt_lo$upper * sc,
    discrepancy_sd = opt_lo$discrepancy_sd * sc
  )
  f_base <- whep::reconcile_balance_block(
    x0 = c(85, 10, 100, 15),
    sd = c(2, 6, 3, 4),
    g = c(1, -1, -1, 1),
    rhs = 3,
    options = opt_lo
  )
  f_scaled <- whep::reconcile_balance_block(
    x0 = c(85, 10, 100, 15) * sc,
    sd = c(2, 6, 3, 4) * sc,
    g = c(1, -1, -1, 1),
    rhs = 3 * sc,
    options = opt_sc
  )
  testthat::expect_identical(f_scaled$feasible, f_base$feasible)
  testthat::expect_identical(
    f_scaled$elements$bound_active,
    f_base$elements$bound_active
  )
  testthat::expect_equal(
    f_scaled$elements$value,
    f_base$elements$value * sc,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    f_scaled$elements$sd_post,
    f_base$elements$sd_post * sc,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    f_scaled$discrepancy,
    f_base$discrepancy * sc,
    tolerance = 1e-9
  )
  testthat::expect_equal(f_scaled$lambda, f_base$lambda / sc, tolerance = 1e-11)

  # Sign symmetry: flipping (g, rhs) preserves values/SDs and flips lambda/disc
  f_flip <- whep::reconcile_balance_block(
    x0 = c(85, 10, 100, 15),
    sd = c(2, 6, 3, 4),
    g = -c(1, -1, -1, 1),
    rhs = -3,
    options = opt_lo
  )
  testthat::expect_equal(
    f_flip$elements$value,
    f_base$elements$value,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    f_flip$elements$sd_post,
    f_base$elements$sd_post,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    f_flip$elements$bound_active,
    f_base$elements$bound_active
  )
  testthat::expect_equal(f_flip$lambda, -f_base$lambda, tolerance = 1e-12)
  testthat::expect_equal(
    f_flip$discrepancy,
    -f_base$discrepancy,
    tolerance = 1e-12
  )

  # Multi-constraint variance monotonicity: adding an independent constraint
  # never increases posterior SD of interior variables.
  g1 <- matrix(c(1, -1, -1, 0, 0), nrow = 1L)
  g2 <- matrix(c(1, -1, -1, 0, 0, -1, 0, 0, 1, 1), nrow = 2L, byrow = TRUE)
  x0_m <- c(100, 60, 45, 55, 50)
  sd_m <- c(4, 6, 6, 5, 5)
  fit_1c <- whep::reconcile_balance_multi(x0_m, sd_m, g1)
  fit_2c <- whep::reconcile_balance_multi(x0_m, sd_m, g2)
  testthat::expect_true(all(
    fit_1c$sd_post >= 0 & fit_1c$sd_post <= sd_m + 1e-12
  ))
  testthat::expect_true(all(
    fit_2c$sd_post >= 0 & fit_2c$sd_post <= sd_m + 1e-12
  ))
  testthat::expect_true(all(fit_2c$sd_post <= fit_1c$sd_post + 1e-12))
})

testthat::test_that("block solver covers dual-root tails, plateaus, fixed boxes, and infeasibility", {
  # 1. Single knot (k_len == 1L) + left tail (is_left = TRUE, slope > 0):
  # x1 in [0, Inf] clamped at 0 while signed x2 in [-Inf, Inf] absorbs rhs = 50.
  fit_ltail <- whep::reconcile_balance_block(
    x0 = c(5, 10),
    sd = c(2, 3),
    g = c(1, -1),
    rhs = -40,
    options = list(lower = c(0, -Inf), upper = c(Inf, Inf))
  )
  testthat::expect_true(fit_ltail$feasible)
  testthat::expect_lt(abs(fit_ltail$residual), 1e-12)
  testthat::expect_equal(fit_ltail$elements$value, c(0, 40), tolerance = 1e-12)
  testthat::expect_equal(fit_ltail$elements$bound_active, c(TRUE, FALSE))
  testthat::expect_equal(fit_ltail$elements$sd_post, c(0, 0), tolerance = 1e-12)

  # 2. Right tail (is_left = FALSE, slope > 0): bounded x2 hits upper = 10
  # while unbounded x1 absorbs excess.
  fit_rtail <- whep::reconcile_balance_block(
    x0 = c(10, 8),
    sd = c(2, 5),
    g = c(1, 1),
    rhs = 50,
    options = list(lower = c(0, 0), upper = c(Inf, 10))
  )
  testthat::expect_true(fit_rtail$feasible)
  testthat::expect_lt(abs(fit_rtail$residual), 1e-12)
  testthat::expect_equal(fit_rtail$elements$value, c(40, 10), tolerance = 1e-12)
  testthat::expect_equal(fit_rtail$elements$bound_active, c(FALSE, TRUE))

  # 3. Exact boundary attainment (rhs == h_min and rhs == h_max, tail slope == 0)
  fit_hmin <- whep::reconcile_balance_block(
    x0 = c(5, 7),
    sd = c(2, 3),
    g = c(1, 1),
    rhs = 2,
    options = list(lower = c(1, 1), upper = c(10, 10))
  )
  testthat::expect_true(fit_hmin$feasible)
  testthat::expect_equal(fit_hmin$elements$value, c(1, 1), tolerance = 1e-12)
  testthat::expect_equal(fit_hmin$elements$sd_post, c(0, 0))
  testthat::expect_lt(abs(fit_hmin$residual), 1e-12)

  fit_hmax <- whep::reconcile_balance_block(
    x0 = c(5, 7),
    sd = c(2, 3),
    g = c(1, 1),
    rhs = 20,
    options = list(lower = c(1, 1), upper = c(10, 10))
  )
  testthat::expect_true(fit_hmax$feasible)
  testthat::expect_equal(fit_hmax$elements$value, c(10, 10), tolerance = 1e-12)
  testthat::expect_equal(fit_hmax$elements$sd_post, c(0, 0))
  testthat::expect_lt(abs(fit_hmax$residual), 1e-12)

  # 4. Flat plateau between knots (abs(dh) < 1e-15 in .rb_dual_root):
  # x1 in [0, 5] hits 5 at lam = 0; x2 in [0, 5] leaves 0 only at lam = 5.
  # Between lam in [0, 5], h(lam) stays flat at 5; rhs = 5 hits the plateau.
  fit_plat <- whep::reconcile_balance_block(
    x0 = c(5, -5),
    sd = c(1, 1),
    g = c(1, 1),
    rhs = 5,
    options = list(lower = c(0, 0), upper = c(5, 5))
  )
  testthat::expect_true(fit_plat$feasible)
  testthat::expect_lt(abs(fit_plat$residual), 1e-12)
  testthat::expect_equal(fit_plat$elements$value, c(5, 0), tolerance = 1e-12)

  # 5. Degenerate lower == upper with sd > 0 and g != 0 (fixed box coordinate)
  fit_eqbox <- whep::reconcile_balance_block(
    x0 = c(100, 80),
    sd = c(10, 10),
    g = c(1, -1),
    options = list(lower = c(50, 0), upper = c(50, Inf))
  )
  testthat::expect_true(fit_eqbox$feasible)
  testthat::expect_equal(fit_eqbox$elements$value, c(50, 50), tolerance = 1e-12)
  testthat::expect_equal(fit_eqbox$elements$bound_active, c(TRUE, FALSE))
  testthat::expect_equal(fit_eqbox$elements$sd_post, c(0, 0), tolerance = 1e-12)

  # 6. No free_cap coordinates, balanced, with out-of-box g == 0 coordinate
  fit_nofree <- whep::reconcile_balance_block(
    x0 = c(10, 10, -5),
    sd = c(0, 0, 4),
    g = c(1, -1, 0),
    options = list(lower = c(0, 0, 0), upper = c(Inf, Inf, Inf))
  )
  testthat::expect_true(fit_nofree$feasible)
  testthat::expect_equal(fit_nofree$elements$value, c(10, 10, 0))
  testthat::expect_equal(
    fit_nofree$elements$bound_active,
    c(FALSE, FALSE, TRUE)
  )
  testthat::expect_equal(fit_nofree$elements$sd_post, c(0, 0, 0))
  testthat::expect_equal(fit_nofree$lambda, 0)

  # 7. Unconstrained fast path with !all(free_cap) and clamped g == 0 coordinate
  fit_mix_g0 <- whep::reconcile_balance_block(
    x0 = c(100, 90, -3),
    sd = c(5, 5, 4),
    g = c(1, -1, 0)
  )
  testthat::expect_true(fit_mix_g0$feasible)
  testthat::expect_equal(
    fit_mix_g0$elements$value,
    c(95, 95, 0),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    fit_mix_g0$elements$bound_active,
    c(FALSE, FALSE, TRUE)
  )
  testthat::expect_equal(fit_mix_g0$elements$sd_post[3L], 0)

  # 8. Additional infeasibility branches: lower = Inf, upper = -Inf, sd = 0 out of box
  fit_lo_inf <- whep::reconcile_balance_block(
    x0 = c(10, 10),
    sd = c(1, 1),
    g = c(1, -1),
    options = list(lower = Inf, upper = Inf)
  )
  fit_hi_ninf <- whep::reconcile_balance_block(
    x0 = c(10, 10),
    sd = c(1, 1),
    g = c(1, -1),
    options = list(lower = -Inf, upper = -Inf)
  )
  fit_sd0_oob <- whep::reconcile_balance_block(
    x0 = c(-5, 10),
    sd = c(0, 2),
    g = c(1, -1),
    options = list(lower = 0, upper = Inf)
  )
  for (f in list(fit_lo_inf, fit_hi_ninf, fit_sd0_oob)) {
    testthat::expect_false(f$feasible)
    testthat::expect_true(is.na(f$lambda))
    testthat::expect_true(all(is.finite(f$elements$value)))
  }
})

testthat::test_that("block MC handles infeasible, 1-draw, 1-element, non-vec, and mixed non-free paths", {
  # 1. Infeasible block with mc_draws > 0 returns NA_real_ MC columns
  fit_inf_mc <- whep::reconcile_balance_block(
    x0 = c(10, 20),
    sd = c(2, 3),
    g = c(1, 1),
    rhs = -5,
    options = list(mc_draws = 20L, seed = 11L)
  )
  testthat::expect_false(fit_inf_mc$feasible)
  testthat::expect_true(all(is.na(fit_inf_mc$elements$sd_mc)))
  testthat::expect_true(all(is.na(fit_inf_mc$elements$q05)))
  testthat::expect_true(all(is.na(fit_inf_mc$elements$q95)))

  # 2. mc_draws = 1L produces NA sd_mc and equal q05/q95
  fit_1d <- whep::reconcile_balance_block(
    x0 = c(100, 90),
    sd = c(3, 5),
    g = c(1, -1),
    options = list(mc_draws = 1L, seed = 12L)
  )
  testthat::expect_true(all(is.na(fit_1d$elements$sd_mc)))
  testthat::expect_identical(fit_1d$elements$q05, fit_1d$elements$q95)
  testthat::expect_true(all(is.finite(fit_1d$elements$q05)))

  # 3. Single-element block (p = 1L) with and without discrepancy_sd
  fit_p1_ex <- whep::reconcile_balance_block(
    x0 = 12,
    sd = 3,
    g = 1,
    rhs = 10,
    options = list(mc_draws = 30L, seed = 13L)
  )
  testthat::expect_equal(fit_p1_ex$elements$value, 10, tolerance = 1e-12)
  testthat::expect_equal(fit_p1_ex$elements$sd_mc, 0, tolerance = 1e-12)

  fit_p1_d <- whep::reconcile_balance_block(
    x0 = 12,
    sd = 3,
    g = 1,
    rhs = 10,
    options = list(discrepancy_sd = 4, mc_draws = 40L, seed = 13L)
  )
  testthat::expect_true(fit_p1_d$feasible)
  testthat::expect_gt(fit_p1_d$elements$sd_mc, 0)
  testthat::expect_lte(fit_p1_d$elements$q05, fit_p1_d$elements$q95)

  # 4. All-fixed feasible block (!can_vec fallback path in .rb_block_mc_vec)
  fit_allfix <- whep::reconcile_balance_block(
    x0 = c(10, 10),
    sd = c(0, 0),
    g = c(1, -1),
    options = list(mc_draws = 20L, seed = 14L)
  )
  testthat::expect_equal(fit_allfix$elements$sd_mc, c(0, 0))
  testthat::expect_equal(fit_allfix$elements$q05, c(10, 10))
  testthat::expect_equal(fit_allfix$elements$q95, c(10, 10))

  # 5. Mixed non_fc_p (sd = 0, g = 0, lower == upper, plus free coords):
  # vectorized .rb_block_mc_vec must match scalar .rb_block_mc_one draw-by-draw.
  withr::with_seed(15L, {
    x0_m <- c(50, 42, 20, 10, 100)
    sd_m <- c(0, 4, 5, 6, 3)
    g_m <- c(1, 0, 1, -1, -1)
    opt_m <- list(
      lower = c(0, 0, 20, 0, 0),
      upper = c(Inf, 45, 20, Inf, Inf),
      discrepancy_sd = 5,
      mc_draws = 40L,
      seed = NULL
    )
    x_mat <- x0_m + matrix(stats::rnorm(5L * 40L), nrow = 5L) * sd_m
    d0 <- stats::rnorm(40L, 0, 5)
    vec_d <- whep:::.rb_block_mc_vec(x0_m, x_mat, d0, sd_m, g_m, 0, opt_m)
    sca_d <- vapply(
      seq_len(40L),
      whep:::.rb_block_mc_one,
      numeric(5L),
      x_mat = x_mat,
      d0_draws = d0,
      sd = sd_m,
      g = g_m,
      rhs = 0,
      opt = opt_m
    )
    testthat::expect_equal(vec_d, sca_d, tolerance = 1e-11)
  })

  # 6. Unseeded MC path (seed = NULL) runs cleanly
  fit_unsd <- withr::with_seed(
    16L,
    whep::reconcile_balance_block(
      x0 = c(100, 90),
      sd = c(4, 6),
      g = c(1, -1),
      options = list(mc_draws = 30L)
    )
  )
  testthat::expect_true(all(is.finite(fit_unsd$elements$sd_mc)))
  testthat::expect_true(all(fit_unsd$elements$sd_mc > 0))
  testthat::expect_true(all(fit_unsd$elements$q05 <= fit_unsd$elements$q95))
})

testthat::test_that("multi-constraint handles zero rows, extreme scaling, two-sided boxes, and SVD sd_post", {
  # 1. Redundant zero row (rhs = 0) reduces cleanly; inconsistent zero row fails
  g_z <- matrix(c(1, -1, 0, 0), nrow = 2L, byrow = TRUE)
  fit_z_ok <- whep::reconcile_balance_multi(
    x0 = c(100, 80),
    sd = c(5, 5),
    g_mat = g_z,
    rhs = c(0, 0)
  )
  testthat::expect_true(fit_z_ok$converged)
  testthat::expect_equal(fit_z_ok$value, c(90, 90), tolerance = 1e-12)

  fit_z_bad <- whep::reconcile_balance_multi(
    x0 = c(100, 80),
    sd = c(5, 5),
    g_mat = g_z,
    rhs = c(0, 5),
    options = list(max_iter = 10L)
  )
  testthat::expect_false(fit_z_bad$converged)
  testthat::expect_equal(fit_z_bad$max_residual, 5, tolerance = 1e-9)

  # All-zero constraint matrix with rhs = 0 leaves x0 intact
  fit_allz <- whep::reconcile_balance_multi(
    x0 = c(100, 80),
    sd = c(5, 5),
    g_mat = matrix(c(0, 0), nrow = 1L),
    rhs = 0
  )
  testthat::expect_true(fit_allz$converged)
  testthat::expect_equal(fit_allz$value, c(100, 80))
  testthat::expect_equal(fit_allz$sd_post, c(5, 5))

  # 2. Badly scaled redundant row (ratio > 1e6) triggers norm_rows scaling
  g_scale <- matrix(
    c(1, -1, 0, 1e-7, -1e-7, 0, 0, 1, -1),
    nrow = 3L,
    byrow = TRUE
  )
  red_s <- whep:::.rb_reduce_constraints(g_scale, c(0, 0, 0), 1e-9)
  testthat::expect_equal(nrow(red_s$g_mat), 2L)
  fit_sc <- whep::reconcile_balance_multi(
    x0 = c(100, 90, 80),
    sd = c(4, 6, 8),
    g_mat = g_scale,
    rhs = c(0, 0, 0)
  )
  testthat::expect_true(fit_sc$converged)
  testthat::expect_lt(fit_sc$max_residual, 1e-9)

  # Large-scale redundant row (max_norm > 1e6) also reduces cleanly; scale tol
  # to match floating-point amplification on unreduced g_mat %*% x.
  g_scale_hi <- matrix(
    c(1, -1, 0, 1e7, -1e7, 0, 0, 1, -1),
    nrow = 3L,
    byrow = TRUE
  )
  red_hi <- whep:::.rb_reduce_constraints(g_scale_hi, c(0, 0, 0), 1e-9)
  testthat::expect_equal(nrow(red_hi$g_mat), 2L)
  fit_hi <- whep::reconcile_balance_multi(
    x0 = c(100, 90, 80),
    sd = c(4, 6, 8),
    g_mat = g_scale_hi,
    rhs = c(0, 0, 0),
    options = list(tol = 1e-5)
  )
  testthat::expect_true(fit_hi$converged)
  testthat::expect_lt(fit_hi$max_residual, 1e-5)

  # 3. Simultaneous lower AND upper bounds active, dense vs sparse parity
  g_box <- matrix(c(1, 1, -1, 0, 0, 1, 1, -1), nrow = 2L, byrow = TRUE)
  opt_box <- list(lower = c(20, 0, 0, 0), upper = c(30, 15, 100, 100))
  fit_dense <- whep::reconcile_balance_multi(
    x0 = c(50, 2, 10, 5),
    sd = c(10, 10, 5, 5),
    g_mat = g_box,
    rhs = c(0, 0),
    options = opt_box
  )
  fit_sparse <- whep::reconcile_balance_multi(
    x0 = c(50, 2, 10, 5),
    sd = c(10, 10, 5, 5),
    g_mat = Matrix::Matrix(g_box, sparse = TRUE),
    rhs = c(0, 0),
    options = opt_box
  )
  testthat::expect_true(fit_dense$converged)
  testthat::expect_true(all(fit_dense$value >= opt_box$lower - 1e-9))
  testthat::expect_true(all(fit_dense$value <= opt_box$upper + 1e-9))
  testthat::expect_true(fit_dense$bound_active[1L])
  testthat::expect_equal(fit_sparse$value, fit_dense$value, tolerance = 1e-9)
  testthat::expect_equal(
    fit_sparse$sd_post,
    fit_dense$sd_post,
    tolerance = 1e-9
  )

  # 4. All coordinates fixed (free_final empty -> zero sd_post)
  fit_fix_ok <- whep::reconcile_balance_multi(
    x0 = c(10, 10),
    sd = c(0, 0),
    g_mat = matrix(c(1, -1), nrow = 1L)
  )
  testthat::expect_true(fit_fix_ok$converged)
  testthat::expect_equal(fit_fix_ok$sd_post, c(0, 0))

  fit_fix_bad <- whep::reconcile_balance_multi(
    x0 = c(10, 5),
    sd = c(0, 0),
    g_mat = matrix(c(1, -1), nrow = 1L),
    options = list(max_iter = 10L)
  )
  testthat::expect_false(fit_fix_bad$converged)
  testthat::expect_true(all(is.finite(fit_fix_bad$value)))

  # 5. Rank-deficient a_mat in .rb_multi_sd_post exercises SVD fallback cleanly
  g_rd <- matrix(c(1, -1, 0, 2, -2, 0), nrow = 2L, byrow = TRUE)
  sd_rd <- whep:::.rb_multi_sd_post(g_rd, c(16, 25, 9), c(1L, 2L, 3L), 3L)
  testthat::expect_true(all(is.finite(sd_rd)))
  testthat::expect_true(all(sd_rd >= 0 & sd_rd <= c(4, 5, 3) + 1e-12))
  # Coordinate 3 is uncoupled from g_rd, so its posterior SD equals its prior SD
  testthat::expect_equal(sd_rd[3L], 3, tolerance = 1e-12)
})

testthat::test_that("reconcile_cbs_balances propagates restricted provenance across all paths", {
  cbs_pub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~food, ~feed,
    2010L, "ESP-1800-2025", 2511L,                  500,     100,   420,   160,
    2010L, "FRA-1945-2025", 2514L,                   85,       0,   100,    10
  )
  cbs_cls <- whep:::.mark_restricted_derived(cbs_pub)
  cbs_col <- dplyr::mutate(cbs_pub, data_access = "restricted")
  cbs_upg <- whep::whep_carry_access(cbs_col)

  # Public input stays unmarked and publishable
  rec_pub <- whep::reconcile_cbs_balances(cbs_pub, closure = "exact")
  testthat::expect_identical(whep::whep_data_access(rec_pub), "unknown")
  testthat::expect_no_error(whep::whep_assert_publishable(rec_pub))

  # Marked restricted inputs (with or without data_access col) preserve
  # provenance across 0-row and non-empty paths alike.
  for (cbs_in in list(cbs_cls, cbs_upg)) {
    outs <- list(
      empty = whep::reconcile_cbs_balances(cbs_in[0L, ], closure = "exact"),
      empty_mc = whep::reconcile_cbs_balances(
        cbs_in[0L, ],
        options = list(mc_draws = 10L)
      ),
      empty_auto = whep::reconcile_cbs_balances(
        cbs_in[0L, ],
        options = list(mc_policy = "auto_bound_active")
      ),
      exact = whep::reconcile_cbs_balances(cbs_in, closure = "exact"),
      disc = whep::reconcile_cbs_balances(cbs_in, closure = "discrepancy"),
      mc_seed = whep::reconcile_cbs_balances(
        cbs_in,
        options = list(mc_draws = 20L, seed = 7L)
      ),
      mc_unseed = withr::with_seed(
        7L,
        whep::reconcile_cbs_balances(cbs_in, options = list(mc_draws = 20L))
      ),
      auto_mc = whep::reconcile_cbs_balances(
        cbs_in,
        options = list(
          mc_policy = "auto_bound_active",
          auto_mc_draws = 20L,
          mc_seed = 7L
        )
      )
    )
    for (out in outs) {
      testthat::expect_identical(whep::whep_data_access(out), "restricted")
      testthat::expect_error(
        whep::whep_assert_publishable(out),
        class = "whep_restricted_publish"
      )
    }
  }

  # Plain column-only data_access = "restricted" preserves provenance on rows
  outs_col <- list(
    exact = whep::reconcile_cbs_balances(cbs_col, closure = "exact"),
    disc = whep::reconcile_cbs_balances(cbs_col, closure = "discrepancy"),
    mc_seed = whep::reconcile_cbs_balances(
      cbs_col,
      options = list(mc_draws = 20L, seed = 7L)
    ),
    mc_unseed = withr::with_seed(
      7L,
      whep::reconcile_cbs_balances(cbs_col, options = list(mc_draws = 20L))
    ),
    auto_mc = whep::reconcile_cbs_balances(
      cbs_col,
      options = list(
        mc_policy = "auto_bound_active",
        auto_mc_draws = 20L,
        mc_seed = 7L
      )
    )
  )
  for (out in outs_col) {
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(out),
      class = "whep_restricted_publish"
    )
  }
})

testthat::test_that("reconcile_cbs_balances covers stock schemas, zero supply, partial SDs, and MC variants", {
  # 1. stock_variation is ignored when split stock columns are also present
  cbs_both_st <- tibble::tribble(
    ~production, ~stock_withdrawal, ~food, ~stock_addition, ~stock_variation,
    100,         10,                90,    5,               999
  )
  rec_both <- whep::reconcile_cbs_balances(cbs_both_st, closure = "exact")
  testthat::expect_true(rec_both$balance_feasible)
  testthat::expect_equal(rec_both$stock_variation, 999)
  testthat::expect_lt(abs(rec_both$balance_residual), 1e-10)

  # 2. Minimal 2-column CBS: production + signed stock_variation only
  cbs_min <- tibble::tribble(
    ~production, ~stock_variation,
    100,         20
  )
  rec_min <- whep::reconcile_cbs_balances(cbs_min, closure = "exact")
  testthat::expect_true(rec_min$balance_feasible)
  testthat::expect_lt(abs(rec_min$balance_residual), 1e-10)
  testthat::expect_equal(
    rec_min$production,
    rec_min$stock_variation,
    tolerance = 1e-10
  )

  # 3. 0-row CBS with mc_draws > 0 appends empty *_sd_mc double columns
  rec_0mc <- whep::reconcile_cbs_balances(
    cbs_min[0L, ],
    options = list(mc_draws = 15L)
  )
  testthat::expect_equal(nrow(rec_0mc), 0L)
  testthat::expect_true(
    all(c("production_sd_mc", "stock_variation_sd_mc") %in% names(rec_0mc))
  )
  testthat::expect_type(rec_0mc$production_sd_mc, "double")

  # 4. Zero-supply row under discrepancy closure triggers need_abs scale fallback
  cbs_zsup <- tibble::tribble(
    ~production, ~import, ~food, ~feed,
    0,           0,       80,    20,
    0,           0,       0,     0
  )
  rec_zsup <- whep::reconcile_cbs_balances(
    cbs_zsup,
    closure = "discrepancy",
    options = list(discrepancy_rel_sd = 0.05)
  )
  testthat::expect_true(all(rec_zsup$balance_feasible))
  testthat::expect_true(all(is.finite(rec_zsup$balance_discrepancy)))
  testthat::expect_lt(max(abs(rec_zsup$balance_residual)), 1e-9)
  testthat::expect_lt(rec_zsup$balance_discrepancy[1L], 0)

  # 5. residuals with mix of NA and finite values; explicit *_sd partial NAs;
  #    sd_rel fixing production with sd_floor = 0
  cbs_res <- tibble::tribble(
    ~production, ~food, ~feed, ~food_sd, ~residuals,
    100,         70,    20,    NA_real_, 5,
    100,         70,    20,    0,        NA_real_
  )
  rec_res <- whep::reconcile_cbs_balances(
    cbs_res,
    closure = "exact",
    sd_rel = c(production = 0),
    options = list(sd_floor = 0)
  )
  testthat::expect_true(all(rec_res$balance_feasible))
  testthat::expect_equal(rec_res$production, c(100, 100))
  testthat::expect_equal(rec_res$food[2L], 70)
  testthat::expect_equal(rec_res$feed[2L], 30, tolerance = 1e-10)
  testthat::expect_equal(
    rec_res$production[1L] - rec_res$food[1L] - rec_res$feed[1L],
    5,
    tolerance = 1e-10
  )

  # 6. mc_seed alias matches seed in reconcile_cbs_balances; unseeded works
  rec_s1 <- whep::reconcile_cbs_balances(
    cbs_res,
    options = list(mc_draws = 30L, seed = 88L)
  )
  rec_s2 <- whep::reconcile_cbs_balances(
    cbs_res,
    options = list(mc_draws = 30L, mc_seed = 88L)
  )
  testthat::expect_identical(rec_s1, rec_s2)

  rec_uns <- withr::with_seed(
    88L,
    whep::reconcile_cbs_balances(cbs_res, options = list(mc_draws = 30L))
  )
  testthat::expect_true(all(is.finite(rec_uns$feed_sd_mc)))
})

testthat::test_that("reconciliation validation aborts cleanly on malformed arguments and options", {
  # Block argument & option guards
  testthat::expect_error(
    whep::reconcile_balance_block(c(1, NA_real_), c(1, 1), c(1, -1)),
    "finite"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(c(1, Inf), c(1, 1), c(1, -1)),
    "finite"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(c(1, 2), c(1), c(1, -1)),
    "length 2"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(c(1, 2), c(1, 1), c(1, NA_real_)),
    "finite"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(c(1, 2), c(1, 1), c(1, -1), rhs = c(0, 1)),
    "single finite"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(c(1, 2), c(1, 1), c(1, -1), options = 1),
    "named list"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(
      c(1, 2),
      c(1, 1),
      c(1, -1),
      options = list(0)
    ),
    "named"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(
      c(1, 2),
      c(1, 1),
      c(1, -1),
      options = list(lower = c(0, 0, 0))
    ),
    "length 1 or 2"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(
      c(1, 2),
      c(1, 1),
      c(1, -1),
      options = list(upper = NA_real_)
    ),
    "missing"
  )
  testthat::expect_error(
    whep::reconcile_balance_block(
      c(1, 2),
      c(1, 1),
      c(1, -1),
      options = list(mc_draws = 1.5)
    ),
    "non-negative integer"
  )

  # Multi argument & option guards
  g1 <- matrix(c(1, -1), nrow = 1L)
  testthat::expect_error(
    whep::reconcile_balance_multi(numeric(), numeric(), g1),
    "non-empty"
  )
  testthat::expect_error(
    whep::reconcile_balance_multi(c(1, 2), c(-1, 1), g1),
    "non-negative"
  )
  testthat::expect_error(
    whep::reconcile_balance_multi(c(1, 2), c(1, 1), c(1, -1)),
    "matrix"
  )
  testthat::expect_error(
    whep::reconcile_balance_multi(c(1, 2), c(1, 1), g1, rhs = c(0, 1)),
    "length 1"
  )
  testthat::expect_error(
    whep::reconcile_balance_multi(
      c(1, 2),
      c(1, 1),
      g1,
      options = list(lower = 10, upper = 5)
    ),
    "exceed"
  )
  testthat::expect_error(
    whep::reconcile_balance_multi(
      c(1, 2),
      c(1, 1),
      g1,
      options = list(max_iter = 0L)
    ),
    "positive integer"
  )
  testthat::expect_error(
    whep::reconcile_balance_multi(
      c(1, 2),
      c(1, 1),
      g1,
      options = list(tol = 0)
    ),
    "positive finite"
  )
  testthat::expect_error(
    whep::reconcile_balance_multi(
      c(1, 2),
      c(1, 1),
      g1,
      options = list(bogus = 1)
    ),
    "Unknown option"
  )

  # CBS argument, sd_rel, column, and option guards
  cbs_ok <- tibble::tibble(production = 100, food = 90)
  testthat::expect_error(
    whep::reconcile_cbs_balances(tibble::tibble(food = 100, feed = 20)),
    "supply column and one use column"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(cbs_ok, sd_rel = c(0.1, 0.2)),
    "named"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(cbs_ok, sd_rel = c(production = -0.1)),
    "non-negative"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(cbs_ok, sd_rel = c(production = Inf)),
    "finite"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(
      cbs_ok,
      options = list(discrepancy_rel_sd = 0)
    ),
    "positive"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(cbs_ok, options = list(sd_floor = -1)),
    "non-negative"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(cbs_ok, options = list(mc_draws = -2L)),
    "non-negative integer"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(
      tibble::tibble(production = Inf, food = 90)
    ),
    "finite numeric"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(
      tibble::tibble(production = "100", food = 90)
    ),
    "finite numeric"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(
      tibble::tibble(production = 100, food = 90, production_sd = -1)
    ),
    "non-negative finite"
  )
  testthat::expect_error(
    whep::reconcile_cbs_balances(
      tibble::tibble(production = 100, food = 90, production_sd = Inf)
    ),
    "non-negative finite"
  )
})

testthat::test_that("reconcile_cbs_balances output satisfies pointblank invariants", {
  testthat::skip_if_not_installed("pointblank")

  cbs <- .rb_test_cbs_fixture()
  rec_ex <- whep::reconcile_cbs_balances(cbs, closure = "exact")
  rec_dc <- whep::reconcile_cbs_balances(cbs, closure = "discrepancy")

  pointblank::expect_col_exists(
    rec_ex,
    c(
      "balance_discrepancy",
      "balance_residual",
      "balance_bound_active",
      "balance_feasible",
      "method_balance"
    )
  )
  pointblank::expect_col_vals_gte(
    rec_ex,
    c("production", "import", "export", "food", "feed", "seed"),
    0
  )
  pointblank::expect_col_vals_equal(rec_ex, "balance_feasible", TRUE)
  pointblank::expect_col_vals_equal(rec_ex, "balance_discrepancy", 0)
  pointblank::expect_col_vals_between(rec_ex, "balance_residual", -1e-9, 1e-9)
  pointblank::expect_col_vals_in_set(
    rec_ex,
    "method_balance",
    "stone_byron_exact"
  )
  pointblank::expect_col_vals_in_set(
    rec_dc,
    "method_balance",
    "stone_byron_discrepancy"
  )
  pointblank::expect_col_vals_not_null(rec_dc, "balance_discrepancy")
})

# -- Regression guards for underflow, fixed-OOB, bounds, and g_mat bugs -------

testthat::test_that("underflowing sd is handled consistently without NaN crashes in block and CBS solvers", {
  # All-underflowing sd (v = sd^2 == 0): unbalanced -> infeasible, balanced -> feasible
  fit_u_infeas <- whep::reconcile_balance_block(
    x0 = c(100, 80),
    sd = c(1e-200, 1e-200),
    g = c(1, -1)
  )
  testthat::expect_false(fit_u_infeas$feasible)
  testthat::expect_true(is.na(fit_u_infeas$lambda))
  testthat::expect_equal(fit_u_infeas$elements$value, c(100, 80))
  testthat::expect_equal(fit_u_infeas$residual, 20, tolerance = 1e-12)

  fit_u_bal <- whep::reconcile_balance_block(
    x0 = c(100, 100),
    sd = c(1e-200, 1e-200),
    g = c(1, -1)
  )
  testthat::expect_true(fit_u_bal$feasible)
  testthat::expect_equal(fit_u_bal$lambda, 0)
  testthat::expect_equal(fit_u_bal$elements$value, c(100, 100))
  testthat::expect_equal(fit_u_bal$elements$sd_post, c(0, 0))
  testthat::expect_equal(fit_u_bal$residual, 0)

  # Mixed underflowing + normal sd: normal coordinate absorbs full adjustment
  fit_u_mix <- whep::reconcile_balance_block(
    x0 = c(100, 80),
    sd = c(1e-200, 5),
    g = c(1, -1)
  )
  testthat::expect_true(fit_u_mix$feasible)
  testthat::expect_equal(
    fit_u_mix$elements$value,
    c(100, 100),
    tolerance = 1e-12
  )
  testthat::expect_equal(fit_u_mix$elements$sd_post, c(0, 0))
  testthat::expect_lt(abs(fit_u_mix$residual), 1e-12)

  # Mixed underflowing + bounded normal sd that cannot reach fixed coordinate:
  # must report feasible = FALSE rather than feasible = TRUE with residual = 85.
  fit_u_bnd <- whep::reconcile_balance_block(
    x0 = c(100, 10),
    sd = c(1e-200, 5),
    g = c(1, -1),
    options = list(lower = c(0, 0), upper = c(Inf, 15))
  )
  testthat::expect_false(fit_u_bnd$feasible)
  testthat::expect_true(is.na(fit_u_bnd$lambda))

  # Discrepancy absorbs imbalance cleanly when all element variances underflow
  fit_u_disc <- whep::reconcile_balance_block(
    x0 = c(100, 80),
    sd = c(1e-200, 1e-200),
    g = c(1, -1),
    options = list(discrepancy_sd = 5)
  )
  testthat::expect_true(fit_u_disc$feasible)
  testthat::expect_equal(
    fit_u_disc$elements$value,
    c(100, 80),
    tolerance = 1e-12
  )
  testthat::expect_equal(fit_u_disc$discrepancy, 20, tolerance = 1e-12)
  testthat::expect_lt(abs(fit_u_disc$residual), 1e-12)

  # Underflowing g * v * g (positive v, zero g^2 * v) also avoids division by 0
  fit_vg_u <- whep::reconcile_balance_block(
    x0 = c(100, 80),
    sd = c(1e-100, 1e-100),
    g = c(1e-100, -1e-100)
  )
  testthat::expect_true(is.logical(fit_vg_u$feasible))
  testthat::expect_true(all(is.finite(fit_vg_u$elements$value)))

  # MC uncertainty with underflowing sd runs cleanly without NaN errors
  fit_u_mc <- whep::reconcile_balance_block(
    x0 = c(100, 80),
    sd = c(1e-200, 5),
    g = c(1, -1),
    options = list(mc_draws = 20L, seed = 41L)
  )
  testthat::expect_true(fit_u_mc$feasible)
  testthat::expect_true(all(is.finite(fit_u_mc$elements$sd_mc)))
  testthat::expect_true(all(fit_u_mc$elements$q05 <= fit_u_mc$elements$q95))

  # CBS table with underflowing explicit *_sd works in exact, discrepancy, and auto MC
  cbs_u <- tibble::tribble(
    ~production, ~food, ~production_sd, ~food_sd,
    100,          80,   1e-200,         1e-200,
    100,         100,   1e-200,         1e-200,
    100,          80,   1e-200,         5
  )
  rec_ex <- whep::reconcile_cbs_balances(cbs_u, closure = "exact")
  testthat::expect_identical(rec_ex$balance_feasible, c(FALSE, TRUE, TRUE))
  testthat::expect_equal(rec_ex$production, c(100, 100, 100), tolerance = 1e-12)
  testthat::expect_equal(rec_ex$food, c(80, 100, 100), tolerance = 1e-12)
  testthat::expect_equal(
    rec_ex$balance_residual,
    c(20, 0, 0),
    tolerance = 1e-12
  )

  rec_dc <- whep::reconcile_cbs_balances(cbs_u, closure = "discrepancy")
  testthat::expect_identical(rec_dc$balance_feasible, c(TRUE, TRUE, TRUE))
  testthat::expect_equal(rec_dc$balance_discrepancy[1L], 20, tolerance = 1e-12)
  testthat::expect_lt(max(abs(rec_dc$balance_residual)), 1e-12)

  rec_auto <- whep::reconcile_cbs_balances(
    cbs_u,
    closure = "exact",
    options = list(mc_policy = "auto_bound_active", auto_mc_draws = 20L)
  )
  testthat::expect_identical(
    rec_auto$uncertainty_method,
    c("infeasible", "gls_closed_form", "gls_closed_form")
  )
})

testthat::test_that("reconcile_balance_multi marks fixed sd == 0 coordinates outside box bounds as infeasible", {
  # Fixed x1 = -5 < lower = 0 with x2 absorbing rhs = 5: must NOT converge
  fit_lo <- whep::reconcile_balance_multi(
    x0 = c(-5, 10),
    sd = c(0, 2),
    g_mat = matrix(c(1, 1), nrow = 1L),
    rhs = 5,
    options = list(lower = 0, upper = Inf)
  )
  testthat::expect_false(fit_lo$converged)
  testthat::expect_identical(fit_lo$iterations, 0L)
  testthat::expect_true(all(is.finite(fit_lo$value)))

  # All-fixed negative coordinates that satisfy linear equality still violate lower = 0
  fit_both <- whep::reconcile_balance_multi(
    x0 = c(-5, -5),
    sd = c(0, 0),
    g_mat = matrix(c(1, -1), nrow = 1L),
    rhs = 0,
    options = list(lower = 0, upper = Inf)
  )
  testthat::expect_false(fit_both$converged)
  testthat::expect_identical(fit_both$iterations, 0L)

  # Fixed coordinate above upper bound (50 > 10) must report converged = FALSE
  fit_hi <- whep::reconcile_balance_multi(
    x0 = c(50, 50),
    sd = c(0, 5),
    g_mat = matrix(c(1, -1), nrow = 1L),
    rhs = 0,
    options = list(lower = c(10, 0), upper = c(10, Inf))
  )
  testthat::expect_false(fit_hi$converged)
  testthat::expect_identical(fit_hi$iterations, 0L)

  # Sparse Matrix input with fixed OOB coordinate also reports converged = FALSE
  fit_sp <- whep::reconcile_balance_multi(
    x0 = c(-5, 10),
    sd = c(0, 2),
    g_mat = Matrix::Matrix(c(1, 1), nrow = 1L, sparse = TRUE),
    rhs = 5,
    options = list(lower = 0, upper = Inf)
  )
  testthat::expect_false(fit_sp$converged)

  # Fixed coordinate ON exact bound [10, 10] remains feasible and converges
  fit_ok <- whep::reconcile_balance_multi(
    x0 = c(10, 50),
    sd = c(0, 5),
    g_mat = matrix(c(1, -1), nrow = 1L),
    rhs = 0,
    options = list(lower = c(10, 0), upper = c(10, Inf))
  )
  testthat::expect_true(fit_ok$converged)
  testthat::expect_equal(fit_ok$value, c(10, 10), tolerance = 1e-12)
  testthat::expect_equal(fit_ok$sd_post, c(0, 0))
})

testthat::test_that("reconcile_balance_multi aborts cleanly on empty infinite bounds and non-finite g_mat", {
  g1 <- matrix(c(1, -1), nrow = 1L)

  # Empty infinite boxes abort cleanly instead of crashing on NaN
  testthat::expect_error(
    whep::reconcile_balance_multi(
      c(10, 10),
      c(1, 1),
      g1,
      options = list(lower = Inf, upper = Inf)
    ),
    "options\\$lower"
  )
  testthat::expect_error(
    whep::reconcile_balance_multi(
      c(10, 10),
      c(1, 1),
      g1,
      options = list(lower = -Inf, upper = -Inf)
    ),
    "options\\$upper"
  )
  testthat::expect_error(
    whep::reconcile_balance_multi(
      c(10, 10),
      c(1, 1),
      g1,
      options = list(lower = c(0, Inf), upper = c(Inf, Inf))
    ),
    "options\\$lower"
  )

  # Valid one-sided and two-sided infinite boxes remain 100% supported
  fit_pos <- whep::reconcile_balance_multi(
    c(100, 80),
    c(5, 5),
    g1,
    options = list(lower = 0, upper = Inf)
  )
  testthat::expect_true(fit_pos$converged)
  testthat::expect_equal(fit_pos$value, c(90, 90), tolerance = 1e-12)

  fit_unb <- whep::reconcile_balance_multi(
    c(-20, -40),
    c(5, 5),
    g1,
    options = list(lower = -Inf, upper = Inf)
  )
  testthat::expect_true(fit_unb$converged)
  testthat::expect_equal(fit_unb$value, c(-30, -30), tolerance = 1e-12)

  fit_hi_only <- whep::reconcile_balance_multi(
    c(20, 5),
    c(5, 5),
    g1,
    options = list(lower = -Inf, upper = 10)
  )
  testthat::expect_true(fit_hi_only$converged)
  testthat::expect_true(all(fit_hi_only$value <= 10 + 1e-9))

  # Non-finite and non-numeric dense/sparse g_mat abort cleanly
  bad_mats <- list(
    matrix(c(1, NA_real_), nrow = 1L),
    matrix(c(1, NaN), nrow = 1L),
    matrix(c(1, Inf), nrow = 1L),
    matrix(c(1, -Inf), nrow = 1L),
    matrix(c("1", "-1"), nrow = 1L),
    matrix(c(TRUE, FALSE), nrow = 1L),
    Matrix::Matrix(c(1, NA_real_), nrow = 1L, sparse = TRUE),
    Matrix::Matrix(c(1, NaN), nrow = 1L, sparse = TRUE),
    Matrix::Matrix(c(1, Inf), nrow = 1L, sparse = TRUE),
    Matrix::Diagonal(2L, x = c(1, Inf)),
    Matrix::Matrix(c(TRUE, FALSE), nrow = 1L, sparse = TRUE)
  )
  for (bm in bad_mats) {
    testthat::expect_error(
      whep::reconcile_balance_multi(c(10, 10), c(1, 1), bm),
      "finite numeric"
    )
  }

  # Unit Diagonal Matrix (no stored x entries) remains valid
  fit_diag <- whep::reconcile_balance_multi(
    c(10, 20),
    c(2, 3),
    Matrix::Diagonal(2L),
    rhs = c(12, 18)
  )
  testthat::expect_true(fit_diag$converged)
  testthat::expect_equal(fit_diag$value, c(12, 18), tolerance = 1e-12)
})
