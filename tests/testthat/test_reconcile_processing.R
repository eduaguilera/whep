.rpj_test_wheat_cbs <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code,
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~other_uses, ~stock_addition,
    ~production_sd, ~food_sd, ~processing_sd,
    2010L, "ESP-1800-2025", 2511L, 1000, 0, 0, 0, 200, 0, 0, 800, 0, 0, 30, 16, 200,
    2010L, "ESP-1800-2025", 2512L,  500, 0, 0, 0, 500, 0, 0,   0, 0, 0, 15, 40,   0
  )
}

.rpj_test_wheat_coef <- function(coef_sd = 0) {
  tibble::tibble(
    item_cbs_code_to_process = 2511L,
    item_cbs_code_processed = 2512L,
    conversion_factor = 0.78,
    coef_sd = coef_sd
  )
}

.rpj_test_soy_cbs <- function(food_val = 20, food_sd = 5) {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code,
    ~production, ~import, ~stock_withdrawal,
    ~export, ~food, ~feed, ~seed, ~processing, ~other_uses, ~stock_addition,
    ~production_sd, ~food_sd, ~feed_sd, ~processing_sd,
    2010L, "BRA-1889-2025", 2555L, 1000, 0, 0, 0, food_val,   0, 0, 1000 - food_val, 0, 0, 30, food_sd,   0, 200,
    2010L, "BRA-1889-2025", 2571L,  220, 0, 0, 0,      220,   0, 0,               0, 0, 0, 10,      20,   0,   0,
    2010L, "BRA-1889-2025", 2590L,  900, 0, 0, 0,        0, 900, 0,               0, 0, 0, 25,       0, 100,   0
  )
}

.rpj_test_soy_coef <- function() {
  tibble::tribble(
    ~item_cbs_code_to_process, ~item_cbs_code_processed, ~conversion_factor,
    2555L, 2571L, 0.18,
    2555L, 2590L, 0.79
  )
}

.rpj_test_zero_sd_other <- function(df) {
  zero_cols <- c(
    "import_sd",
    "stock_withdrawal_sd",
    "export_sd",
    "seed_sd",
    "other_uses_sd",
    "stock_addition_sd"
  )
  for (cl in zero_cols) {
    df[[cl]] <- 0
  }
  if (!"feed_sd" %in% names(df)) {
    df[["feed_sd"]] <- 0
  }
  df
}

testthat::test_that("wheat-to-flour chain converges to exact joint Stone-Byron QP", {
  cbs <- .rpj_test_zero_sd_other(.rpj_test_wheat_cbs())
  coef <- .rpj_test_wheat_coef()

  rec <- reconcile_processing_chain(cbs, coef, closure = "exact")
  chk <- check_supply_use_balance(rec, tol = 1e-6)

  # Exact simultaneous joint QP reference on (P_w, F_w, u_w, y_f, F_f)
  g_joint <- matrix(
    c(
      1,
      -1,
      -1,
      0,
      0,
      0,
      0,
      0,
      1,
      -1,
      0,
      0,
      -0.78,
      1,
      0
    ),
    nrow = 3L,
    byrow = TRUE
  )
  joint <- reconcile_balance_multi(
    x0 = c(1000, 200, 800, 500, 500),
    sd = c(30, 16, 200, 15, 40),
    g_mat = g_joint
  )

  testthat::expect_s3_class(rec, "tbl_df")
  testthat::expect_equal(nrow(rec), 2L)
  testthat::expect_true(all(rec$converged))
  testthat::expect_true(all(rec$method_reconcile == "bilinear_converged"))
  testthat::expect_true(all(rec$balance_feasible))
  testthat::expect_true(all(chk$balanced))
  testthat::expect_true(all(chk$accounting_balanced))
  testthat::expect_lt(max(abs(rec$processing_discrepancy)), 1e-8)

  testthat::expect_equal(
    c(
      rec$production[1L],
      rec$food[1L],
      rec$processing[1L],
      rec$production[2L],
      rec$food[2L]
    ),
    joint$value,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    rec$production[2L],
    0.78 * rec$processing[1L],
    tolerance = 1e-8
  )
  # Input explicit *_sd columns must be preserved unchanged
  testthat::expect_equal(rec$processing_sd, cbs$processing_sd)
  testthat::expect_equal(rec$production_sd, cbs$production_sd)

  coef_attr <- attr(rec, "reconciled_coefs")
  testthat::expect_s3_class(coef_attr, "tbl_df")
  testthat::expect_equal(nrow(coef_attr), 1L)
  testthat::expect_identical(
    coef_attr$final_conversion_factor,
    coef_attr$initial_conversion_factor
  )
})

testthat::test_that("wheat-to-flour converges cleanly under discrepancy closure", {
  cbs <- .rpj_test_zero_sd_other(.rpj_test_wheat_cbs())
  coef <- .rpj_test_wheat_coef()

  rec <- reconcile_processing_chain(cbs, coef, closure = "discrepancy")
  chk <- check_supply_use_balance(rec, tol = 1e-6)

  testthat::expect_true(all(rec$converged))
  testthat::expect_true(all(rec$method_reconcile == "bilinear_converged"))
  testthat::expect_true(all(rec$method_balance == "stone_byron_discrepancy"))
  testthat::expect_true(all(chk$accounting_balanced))
  testthat::expect_lt(max(abs(rec$processing_discrepancy)), 1e-8)
  testthat::expect_equal(
    rec$production[2L],
    0.78 * rec$processing[1L],
    tolerance = 1e-8
  )
  # Soft discrepancy absorbs part of the coupling tension and matches exact joint QP
  testthat::expect_gt(sum(abs(rec$balance_discrepancy)), 1)
  g_joint_d <- matrix(
    c(
      1,
      -1,
      -1,
      -1,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      1,
      -1,
      -1,
      0,
      0,
      -0.78,
      0,
      1,
      0,
      0
    ),
    nrow = 3L,
    byrow = TRUE
  )
  joint_d <- reconcile_balance_multi(
    x0 = c(1000, 200, 800, 0, 500, 500, 0),
    sd = c(30, 16, 200, 50, 15, 40, 25),
    g_mat = g_joint_d,
    options = list(lower = c(0, 0, 0, -Inf, 0, 0, -Inf))
  )
  testthat::expect_equal(
    c(
      rec$production[1L],
      rec$food[1L],
      rec$processing[1L],
      rec$balance_discrepancy[1L],
      rec$production[2L],
      rec$food[2L],
      rec$balance_discrepancy[2L]
    ),
    joint_d$value,
    tolerance = 1e-6
  )
})

testthat::test_that("oilseed-to-oil+cake co-product chain conserves mass and handles zero bounds", {
  # Unconstrained co-product chain
  cbs_free <- .rpj_test_zero_sd_other(.rpj_test_soy_cbs(
    food_val = 80,
    food_sd = 5
  ))
  coef_soy <- .rpj_test_soy_coef()

  rec_free <- reconcile_processing_chain(cbs_free, coef_soy, closure = "exact")
  chk_free <- check_supply_use_balance(rec_free, tol = 1e-6)

  testthat::expect_true(all(rec_free$converged))
  testthat::expect_true(all(chk_free$balanced))
  testthat::expect_lt(max(abs(rec_free$processing_discrepancy)), 1e-8)
  testthat::expect_equal(
    rec_free$production[2L],
    0.18 * rec_free$processing[1L],
    tolerance = 1e-8
  )
  testthat::expect_equal(
    rec_free$production[3L],
    0.79 * rec_free$processing[1L],
    tolerance = 1e-8
  )
  # Mass conservation: oil + cake == 0.97 * soy_processing <= soy_processing
  derived_mass <- rec_free$production[2L] + rec_free$production[3L]
  testthat::expect_equal(
    derived_mass,
    0.97 * rec_free$processing[1L],
    tolerance = 1e-8
  )
  testthat::expect_lte(derived_mass, rec_free$processing[1L])

  # Bound-active co-product chain where soy food clamps to 0
  cbs_bnd <- .rpj_test_zero_sd_other(.rpj_test_soy_cbs(
    food_val = 5,
    food_sd = 15
  ))
  rec_bnd <- reconcile_processing_chain(cbs_bnd, coef_soy, closure = "exact")
  chk_bnd <- check_supply_use_balance(rec_bnd, tol = 1e-6)

  g_soy <- matrix(
    c(
      1,
      -1,
      -1,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      1,
      -1,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      1,
      -1,
      0,
      0,
      -0.18,
      1,
      0,
      0,
      0,
      0,
      0,
      -0.79,
      0,
      0,
      1,
      0
    ),
    nrow = 5L,
    byrow = TRUE
  )
  joint_bnd <- reconcile_balance_multi(
    x0 = c(1000, 5, 995, 220, 220, 900, 900),
    sd = c(30, 15, 200, 10, 20, 25, 100),
    g_mat = g_soy
  )

  testthat::expect_true(all(rec_bnd$converged))
  testthat::expect_true(all(chk_bnd$balanced))
  testthat::expect_equal(rec_bnd$food[1L], 0, tolerance = 1e-10)
  testthat::expect_true(rec_bnd$balance_bound_active[1L])
  testthat::expect_equal(
    c(
      rec_bnd$production[1L],
      rec_bnd$food[1L],
      rec_bnd$processing[1L],
      rec_bnd$production[2L],
      rec_bnd$food[2L],
      rec_bnd$production[3L],
      rec_bnd$feed[3L]
    ),
    joint_bnd$value,
    tolerance = 1e-6
  )
  testthat::expect_true(all(rec_bnd$production >= 0))
  testthat::expect_true(all(rec_bnd$food >= 0))
  testthat::expect_true(all(rec_bnd$feed >= 0))
  testthat::expect_true(all(rec_bnd$processing >= 0))
})

testthat::test_that("multi-input and multi-stage chains match exact joint QP", {
  # Two primaries (wheat and maize) feeding one derived alcohol row
  cbs_m21 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~food, ~processing,
    ~production_sd, ~food_sd, ~processing_sd,
    2010L, "FRA-1945-2025", 2511L, 1000, 600, 400, 30, 20, 100,
    2010L, "FRA-1945-2025", 2514L,  800, 300, 500, 25, 15, 120,
    2010L, "FRA-1945-2025", 2659L,  350, 350,   0, 10, 25,   0
  )
  coef_m21 <- tibble::tribble(
    ~item_cbs_code_to_process, ~item_cbs_code_processed, ~conversion_factor,
    2511L, 2659L, 0.28,
    2514L, 2659L, 0.35
  )
  rec_m21 <- reconcile_processing_chain(cbs_m21, coef_m21, closure = "exact")
  testthat::expect_true(all(rec_m21$converged))
  testthat::expect_equal(
    rec_m21$production[3L],
    0.28 * rec_m21$processing[1L] + 0.35 * rec_m21$processing[2L],
    tolerance = 1e-8
  )
  testthat::expect_lt(max(abs(rec_m21$processing_discrepancy)), 1e-8)

  # Multi-stage cascade: 1 -> 2 (0.8) -> 3 (0.5)
  cbs_abc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~food, ~processing,
    ~production_sd, ~food_sd, ~processing_sd,
    2010L, "DEU-1990-2025", 1L, 1000, 200, 800, 30, 20, 150,
    2010L, "DEU-1990-2025", 2L,  550, 100, 450, 20, 15,  90,
    2010L, "DEU-1990-2025", 3L,  260, 260,   0, 10, 25,   0
  )
  coef_abc <- tibble::tribble(
    ~item_cbs_code_to_process, ~item_cbs_code_processed, ~conversion_factor,
    1L, 2L, 0.8,
    2L, 3L, 0.5
  )
  rec_abc <- reconcile_processing_chain(cbs_abc, coef_abc, closure = "exact")
  g_abc <- matrix(
    c(
      1,
      -1,
      -1,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      1,
      -1,
      -1,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      1,
      -1,
      0,
      0,
      -0.8,
      1,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      0,
      -0.5,
      1,
      0
    ),
    nrow = 5L,
    byrow = TRUE
  )
  joint_abc <- reconcile_balance_multi(
    x0 = c(1000, 200, 800, 550, 100, 450, 260, 260),
    sd = c(30, 20, 150, 20, 15, 90, 10, 25),
    g_mat = g_abc
  )

  testthat::expect_true(all(rec_abc$converged))
  testthat::expect_equal(
    c(
      rec_abc$production[1L],
      rec_abc$food[1L],
      rec_abc$processing[1L],
      rec_abc$production[2L],
      rec_abc$food[2L],
      rec_abc$processing[2L],
      rec_abc$production[3L],
      rec_abc$food[3L]
    ),
    joint_abc$value,
    tolerance = 1e-6
  )
  testthat::expect_equal(rec_abc$processing_discrepancy[1L], 0)
  testthat::expect_lt(max(abs(rec_abc$processing_discrepancy)), 1e-8)
})

testthat::test_that("bilinear variable-coefficient chain converges to KKT optimum and respects bounds", {
  cbs <- .rpj_test_zero_sd_other(.rpj_test_wheat_cbs())
  coef_var <- .rpj_test_wheat_coef(coef_sd = 0.05)

  rec <- reconcile_processing_chain(
    cbs,
    coef_var,
    max_outer_iter = 10L,
    outer_tol = 1e-6,
    closure = "exact"
  )
  coefs <- attr(rec, "reconciled_coefs")
  u_hat <- rec$processing[1L]
  y_hat <- rec$production[2L]
  k_hat <- coefs$final_conversion_factor[1L]

  testthat::expect_true(all(rec$converged))
  testthat::expect_true(all(rec$method_reconcile == "bilinear_converged"))
  testthat::expect_lt(abs(y_hat - k_hat * u_hat), 1e-5)
  testthat::expect_lt(k_hat, 0.78)
  testthat::expect_gt(k_hat, 0.60)
  # Check nonlinear KKT stationarity for the bilinear problem
  v_u_marg <- 1 / (1 / 200^2 + 1 / (30^2 + 16^2))
  v_y_marg <- 1 / (1 / 15^2 + 1 / 40^2)
  lam_y <- -(y_hat - 500) / v_y_marg
  testthat::expect_equal(
    (u_hat - 800) / v_u_marg,
    lam_y * k_hat,
    tolerance = 1e-4
  )
  testthat::expect_equal(
    (k_hat - 0.78) / 0.05^2,
    lam_y * u_hat,
    tolerance = 1e-4
  )

  # Lower bound on k prevents k from dropping below 0.74
  coef_bnd <- coef_var
  coef_bnd$coef_lower <- 0.74
  coef_bnd$coef_upper <- 0.85
  rec_bnd <- reconcile_processing_chain(
    cbs,
    coef_bnd,
    max_outer_iter = 10L,
    outer_tol = 1e-6,
    closure = "exact"
  )
  k_bnd <- attr(rec_bnd, "reconciled_coefs")$final_conversion_factor[1L]
  testthat::expect_true(all(rec_bnd$converged))
  testthat::expect_gte(k_bnd, 0.74 - 1e-9)
  testthat::expect_lte(k_bnd, 0.85 + 1e-9)
  testthat::expect_equal(
    rec_bnd$production[2L],
    k_bnd * rec_bnd$processing[1L],
    tolerance = 1e-5
  )
})

testthat::test_that("all three non_convergence policies behave as specified on partial convergence", {
  cbs <- .rpj_test_zero_sd_other(.rpj_test_wheat_cbs())
  coef <- .rpj_test_wheat_coef()
  base <- reconcile_cbs_balances(cbs, closure = "exact")

  # Force partial convergence with strong damping and tight iteration cap
  rec_disc <- reconcile_processing_chain(
    cbs,
    coef,
    max_outer_iter = 2L,
    outer_tol = 1e-4,
    non_convergence = "discrepancy",
    closure = "exact",
    damping = 0.25
  )
  chk_disc <- check_supply_use_balance(rec_disc, tol = 1e-6)
  testthat::expect_true(all(!rec_disc$converged))
  testthat::expect_true(all(
    rec_disc$method_reconcile == "bilinear_discrepancy"
  ))
  testthat::expect_true(all(rec_disc$processing_iter == 2L))
  testthat::expect_true(all(chk_disc$balanced))
  # Discrepancy strictly shrunk vs initial -124, yet remains nonzero
  testthat::expect_gt(abs(rec_disc$processing_discrepancy[2L]), 1)
  testthat::expect_lt(abs(rec_disc$processing_discrepancy[2L]), 124)

  # "abort" throws typed condition whep_j10_non_convergence
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      coef,
      max_outer_iter = 2L,
      outer_tol = 1e-4,
      non_convergence = "abort",
      closure = "exact",
      damping = 0.25
    ),
    class = "whep_j10_non_convergence"
  )

  # "legacy_fallback" emits typed warning and reverts to baseline balance
  testthat::expect_warning(
    rec_leg <- reconcile_processing_chain(
      cbs,
      coef,
      max_outer_iter = 2L,
      outer_tol = 1e-4,
      non_convergence = "legacy_fallback",
      closure = "exact",
      damping = 0.25
    ),
    class = "whep_j10_legacy_fallback"
  )
  testthat::expect_true(all(!rec_leg$converged))
  testthat::expect_true(all(rec_leg$method_reconcile == "legacy_fallback"))
  testthat::expect_equal(rec_leg$production, base$production)
  testthat::expect_equal(rec_leg$processing, base$processing)
  testthat::expect_equal(rec_leg$food, base$food)
  testthat::expect_equal(
    rec_leg$processing_discrepancy[2L],
    500 - 0.78 * 800,
    tolerance = 1e-8
  )
})

testthat::test_that("conflicting fixed priors trigger non_convergence without disturbing converged sibling chains", {
  # Chain 1 (ESP): Wheat -> Flour, freely reconcilable (converges)
  # Chain 2 (FRA): Wheat -> Flour, both processing_sd = 0 and production_sd = 0
  #                with fixed k = 0.78 and conflicting values (cannot converge)
  cbs_mix <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~food, ~processing,
    ~production_sd, ~food_sd, ~processing_sd,
    2010L, "ESP-1800-2025", 2511L, 1000, 200, 800, 30, 16, 200,
    2010L, "ESP-1800-2025", 2512L,  500, 500,   0, 15, 40,   0,
    2010L, "FRA-1945-2025", 2511L, 1000, 200, 800, 30, 16,   0,
    2010L, "FRA-1945-2025", 2512L,  500, 500,   0,  0, 40,   0,
    2010L, "FRA-1945-2025", 2807L,  300, 300,   0, 10, 20,   0
  )
  coef <- .rpj_test_wheat_coef()

  rec_disc <- reconcile_processing_chain(
    cbs_mix,
    coef,
    non_convergence = "discrepancy",
    closure = "exact"
  )
  testthat::expect_equal(rec_disc$converged, c(TRUE, TRUE, FALSE, FALSE, TRUE))
  testthat::expect_equal(
    rec_disc$method_reconcile,
    c(
      "bilinear_converged",
      "bilinear_converged",
      "bilinear_discrepancy",
      "bilinear_discrepancy",
      "bilinear_converged"
    )
  )
  testthat::expect_true(is.na(rec_disc$processing_chain_id[5L]))
  testthat::expect_equal(rec_disc$processing_iter[5L], 0L)
  testthat::expect_equal(rec_disc$processing_discrepancy[4L], -124)

  testthat::expect_error(
    reconcile_processing_chain(
      cbs_mix,
      coef,
      non_convergence = "abort",
      closure = "exact"
    ),
    class = "whep_j10_non_convergence"
  )

  testthat::expect_warning(
    rec_leg <- reconcile_processing_chain(
      cbs_mix,
      coef,
      non_convergence = "legacy_fallback",
      closure = "exact"
    ),
    class = "whep_j10_legacy_fallback"
  )
  # ESP converged chain stays reconciled; only FRA unconverged chain falls back
  testthat::expect_equal(
    rec_leg$method_reconcile,
    c(
      "bilinear_converged",
      "bilinear_converged",
      "legacy_fallback",
      "legacy_fallback",
      "bilinear_converged"
    )
  )
  testthat::expect_equal(
    rec_leg$production[1L:2L],
    rec_disc$production[1L:2L],
    tolerance = 1e-10
  )

  # When all chains converge, neither "abort" nor "legacy_fallback" signals
  cbs_ok <- cbs_mix[1L:2L, ]
  testthat::expect_no_error(
    reconcile_processing_chain(
      cbs_ok,
      coef,
      non_convergence = "abort",
      closure = "exact"
    )
  )
  testthat::expect_no_warning(
    rec_ok <- reconcile_processing_chain(
      cbs_ok,
      coef,
      non_convergence = "legacy_fallback",
      closure = "exact"
    )
  )
  testthat::expect_true(all(rec_ok$converged))
  testthat::expect_true(all(rec_ok$method_reconcile == "bilinear_converged"))
})

testthat::test_that("diagnose_processing_reconcile compares convergence and policies", {
  # Mix one converged chain (ESP) with one partially-converged chain (FRA)
  cbs_diag <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~food, ~processing,
    ~production_sd, ~food_sd, ~processing_sd,
    2010L, "ESP-1800-2025", 2511L, 1000, 200, 800, 30, 16, 200,
    2010L, "ESP-1800-2025", 2512L,  624, 624,   0, 15, 40,   0,
    2010L, "FRA-1945-2025", 2511L, 1000, 200, 800, 30, 16, 200,
    2010L, "FRA-1945-2025", 2512L,  500, 500,   0, 15, 40,   0
  )
  coef <- .rpj_test_wheat_coef()

  diag <- diagnose_processing_reconcile(
    cbs_diag,
    coef,
    max_outer_iter = 2L,
    outer_tol = 1e-4,
    closure = "exact",
    damping = 0.25
  )

  testthat::expect_s3_class(diag, "whep_processing_reconcile_diag")
  testthat::expect_named(
    diag,
    c("summary", "by_policy", "by_chain", "policy_diff")
  )
  testthat::expect_equal(nrow(diag$summary), 1L)
  testthat::expect_equal(diag$summary$n_chains, 2L)
  testthat::expect_equal(diag$summary$n_converged, 1L)
  testthat::expect_equal(diag$summary$n_unconverged, 1L)
  testthat::expect_equal(diag$summary$convergence_rate, 0.5)
  testthat::expect_true(diag$summary$legacy_fallback_triggered)
  testthat::expect_equal(
    diag$summary$total_abs_disc_before,
    124,
    tolerance = 1e-6
  )
  testthat::expect_lt(
    diag$summary$total_abs_disc_discrepancy,
    diag$summary$total_abs_disc_legacy
  )
  testthat::expect_gt(diag$summary$max_abs_policy_diff, 1)
  testthat::expect_equal(diag$summary$n_rows_policy_diff, 2L)

  testthat::expect_equal(nrow(diag$by_policy), 2L)
  testthat::expect_equal(
    diag$by_policy$policy,
    c("discrepancy", "legacy_fallback")
  )
  testthat::expect_equal(nrow(diag$by_chain), 2L)
  testthat::expect_equal(diag$by_chain$processing_iter, c(0L, 2L))
  testthat::expect_equal(diag$by_chain$converged, c(TRUE, FALSE))
  testthat::expect_equal(nrow(diag$policy_diff), 2L)

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      diag$by_policy,
      c(
        "policy",
        "convergence_rate",
        "total_abs_disc_before",
        "total_abs_disc_after"
      )
    )
    pointblank::expect_col_vals_in_set(
      diag$by_policy,
      "policy",
      c("discrepancy", "legacy_fallback")
    )
    pointblank::expect_col_vals_not_null(diag$summary, "convergence_rate")
  }

  # Fully converged case has zero policy divergence
  diag_full <- diagnose_processing_reconcile(
    cbs_diag,
    coef,
    max_outer_iter = 10L,
    outer_tol = 1e-4,
    closure = "exact"
  )
  testthat::expect_equal(diag_full$summary$convergence_rate, 1)
  testthat::expect_false(diag_full$summary$legacy_fallback_triggered)
  testthat::expect_equal(diag_full$summary$n_rows_policy_diff, 0L)
  testthat::expect_equal(diag_full$summary$max_abs_policy_diff, 0)
  testthat::expect_equal(nrow(diag_full$policy_diff), 0L)
})

testthat::test_that("scoping, alternative column names, stock_variation, MC, and immutability work", {
  # Year- and polity-scoped coef_tbl with final_conversion_factor
  cbs_yr <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~food, ~processing, ~stock_variation, ~residuals,
    2000L, "ESP-1800-2025", 2511L, 1000, 200, 800, 0, 2,
    2000L, "ESP-1800-2025", 2512L,  500, 500,   0, 0, 0,
    2010L, "ESP-1800-2025", 2511L, 1000, 200, 800, 0, 0,
    2010L, "ESP-1800-2025", 2512L,  650, 650,   0, 0, 0
  )
  coef_yr <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_to_process, ~item_cbs_code_processed, ~final_conversion_factor,
    2000L, "ESP-1800-2025", 2511L, 2512L, 0.70,
    2010L, "ESP-1800-2025", 2511L, 2512L, 0.80
  )
  rec_yr <- reconcile_processing_chain(cbs_yr, coef_yr, closure = "exact")
  testthat::expect_true(all(rec_yr$converged))
  testthat::expect_equal(
    rec_yr$production[2L],
    0.70 * rec_yr$processing[1L],
    tolerance = 1e-8
  )
  testthat::expect_equal(
    rec_yr$production[4L],
    0.80 * rec_yr$processing[3L],
    tolerance = 1e-8
  )

  # processing_primary fallback & extraction_rate alias & NA tourist_consumption
  cbs_pp <- tibble::tribble(
    ~item_cbs_code, ~production, ~food, ~processing_primary, ~tourist_consumption,
    2511L, 1000, 200, 800, NA_real_,
    2512L,  500, 500,   0, NA_real_
  )
  coef_er <- tibble::tibble(
    item_cbs_code_to_process = 2511L,
    item_cbs_code_processed = 2512L,
    extraction_rate = 0.75
  )
  rec_pp <- reconcile_processing_chain(cbs_pp, coef_er, closure = "exact")
  testthat::expect_true(all(rec_pp$converged))
  testthat::expect_true(all(is.na(rec_pp$tourist_consumption)))
  testthat::expect_equal(
    rec_pp$production[2L],
    0.75 * rec_pp$processing_primary[1L],
    tolerance = 1e-8
  )

  # Immutability on data.table input + seeded MC preserves .Random.seed
  dt_in <- data.table::as.data.table(.rpj_test_wheat_cbs())
  snap_in <- serialize(dt_in, NULL)
  set.seed(101L)
  seed_before <- .Random.seed
  rec_mc <- reconcile_processing_chain(
    dt_in,
    .rpj_test_wheat_coef(),
    closure = "exact",
    options = list(mc_draws = 25L, seed = 42L)
  )
  testthat::expect_identical(serialize(dt_in, NULL), snap_in)
  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_true("production_sd_mc" %in% names(rec_mc))
  testthat::expect_true(all(rec_mc$production_sd_mc >= 0))

  # coef_sd_rel and custom sd_rel via dots, with area_code scope
  cbs_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~production, ~food, ~processing,
    2010L, 203L, 2511L, 1000, 200, 800,
    2010L, 203L, 2512L,  500, 500,   0
  )
  coef_plain <- tibble::tibble(
    item_cbs_code_to_process = 2511L,
    item_cbs_code_processed = 2512L,
    conversion_factor = 0.78
  )
  rec_rel <- reconcile_processing_chain(
    cbs_area,
    coef_plain,
    closure = "exact",
    coef_sd_rel = 0.08,
    sd_rel = c(production = 0.02, food = 0.05, processing = 0.25)
  )
  k_rel <- attr(rec_rel, "reconciled_coefs")$final_conversion_factor[1L]
  testthat::expect_true(all(rec_rel$converged))
  testthat::expect_lt(k_rel, 0.78)
  testthat::expect_equal(
    rec_rel$production[2L],
    k_rel * rec_rel$processing[1L],
    tolerance = 1e-5
  )
})

testthat::test_that("empty inputs and zero-edge tables return valid schemas", {
  empty_cbs <- .rpj_test_wheat_cbs()[0L, ]
  coef <- .rpj_test_wheat_coef()

  rec_empty <- reconcile_processing_chain(empty_cbs, coef)
  testthat::expect_s3_class(rec_empty, "tbl_df")
  testthat::expect_equal(nrow(rec_empty), 0L)
  testthat::expect_true(
    all(
      c(
        "balance_discrepancy",
        "balance_residual",
        "balance_bound_active",
        "balance_feasible",
        "method_balance",
        "processing_chain_id",
        "processing_iter",
        "processing_discrepancy",
        "converged",
        "method_reconcile"
      ) %in%
        names(rec_empty)
    )
  )
  testthat::expect_equal(nrow(attr(rec_empty, "reconciled_coefs")), 0L)

  rec_empty_mc <- reconcile_processing_chain(
    empty_cbs,
    coef,
    options = list(mc_draws = 10L)
  )
  testthat::expect_true("production_sd_mc" %in% names(rec_empty_mc))

  diag_empty <- diagnose_processing_reconcile(empty_cbs, coef)
  testthat::expect_s3_class(diag_empty, "whep_processing_reconcile_diag")
  testthat::expect_equal(diag_empty$summary$n_rows, 0L)
  testthat::expect_equal(diag_empty$summary$n_chains, 0L)
  testthat::expect_equal(nrow(diag_empty$by_policy), 2L)
  testthat::expect_equal(nrow(diag_empty$by_chain), 0L)

  # Empty coef_tbl reconciles supply-use with zero chains
  rec_nocoef <- reconcile_processing_chain(
    .rpj_test_wheat_cbs(),
    coef[0L, ],
    closure = "exact"
  )
  testthat::expect_true(all(is.na(rec_nocoef$processing_chain_id)))
  testthat::expect_true(all(rec_nocoef$processing_iter == 0L))
  testthat::expect_true(all(rec_nocoef$processing_discrepancy == 0))
  testthat::expect_true(all(rec_nocoef$converged))
})

testthat::test_that("reconcile_processing_chain aborts cleanly on invalid inputs", {
  cbs <- .rpj_test_wheat_cbs()
  coef <- .rpj_test_wheat_coef()

  testthat::expect_error(
    reconcile_processing_chain(list(a = 1), coef),
    "data frame"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, list(a = 1)),
    "data frame"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      tibble::tibble(production = 100, food = 100),
      coef
    ),
    "item_cbs_code"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      dplyr::bind_rows(cbs, cbs[1L, ]),
      coef
    ),
    "duplicate rows"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      tibble::tibble(
        item_cbs_code = c(2511L, 2512L),
        production = c(100, 50),
        food = c(100, 50)
      ),
      coef
    ),
    "processing"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, max_outer_iter = 0L),
    "positive integer"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, outer_tol = -1e-4),
    "positive finite"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, non_convergence = "silent"),
    "discrepancy"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, closure = "none"),
    "discrepancy"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, unknown_arg = 1),
    "Unknown argument"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, damping = 0),
    "damping"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, coef_sd_rel = -0.1),
    "coef_sd_rel"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      tibble::tibble(
        item_cbs_code_to_process = 2511L,
        item_cbs_code_processed = 2511L,
        conversion_factor = 0.8
      )
    ),
    "self-loop"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      tibble::tibble(
        item_cbs_code_to_process = 2511L,
        item_cbs_code_processed = 2512L,
        conversion_factor = -0.5
      )
    ),
    "non-negative"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      dplyr::bind_rows(coef, coef)
    ),
    "duplicate processing edges"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      tibble::tibble(
        item_cbs_code_to_process = 2511L,
        item_cbs_code_processed = 2512L,
        conversion_factor = 0.78,
        coef_lower = 0.9,
        coef_upper = 0.5
      )
    ),
    "coef_upper"
  )
})

testthat::test_that("fast inner block and Schur solvers preserve exact parity, max_outer_iter=1, and restricted access", {
  # Direct parity between .tlcp_rpj_solve_block() and reconcile_balance_block()
  # including bound-active, stock_variation (lower = -Inf), and discrepancy cases.
  cases <- list(
    list(
      x0 = c(1000, 100, 200, 300, 750),
      sd = c(30, 5, 16, 60, 0),
      g = c(1, 1, -1, -1, -1),
      rhs = 0,
      lo = c(0, 0, 0, 0, 0),
      dsd = 0
    ),
    list(
      x0 = c(100, 10, 5, 5, 250),
      sd = c(3, 1, 20, 25, 0),
      g = c(1, 1, -1, -1, -1),
      rhs = 0,
      lo = c(0, 0, 0, 0, 0),
      dsd = 0
    ),
    list(
      x0 = c(500, 50, 20, 400, -15),
      sd = c(15, 4, 30, 0, 8),
      g = c(1, -1, -1, -1, -1),
      rhs = 0,
      lo = c(0, 0, 0, 0, -Inf),
      dsd = 25
    )
  )
  for (cs in cases) {
    fast <- whep:::.tlcp_rpj_solve_block(
      cs$x0,
      cs$sd,
      cs$g,
      cs$rhs,
      cs$lo,
      disc_sd = cs$dsd
    )
    ref <- whep::reconcile_balance_block(
      x0 = cs$x0,
      sd = cs$sd,
      g = cs$g,
      rhs = cs$rhs,
      options = list(
        lower = cs$lo,
        upper = rep(Inf, length(cs$x0)),
        discrepancy_sd = if (cs$dsd > 0) cs$dsd else NULL
      )
    )
    testthat::expect_equal(fast$value, ref$elements$value, tolerance = 1e-13)
    testthat::expect_identical(fast$bound_active, ref$elements$bound_active)
    testthat::expect_equal(fast$discrepancy, ref$discrepancy, tolerance = 1e-13)
    testthat::expect_identical(fast$feasible, ref$feasible)
  }

  # Fixed-k chain with max_outer_iter = 1L must not prematurely mark converged
  # when the first step moves (rel_step > outer_tol).
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~food, ~processing,
    2010L, "ESP-1800-2025", 2511L,          1000,        200,   800,
    2010L, "ESP-1800-2025", 2512L,           500,        500,     0
  )
  coef <- tibble::tibble(
    item_cbs_code_to_process = 2511L,
    item_cbs_code_processed = 2512L,
    conversion_factor = 0.78
  )
  res1 <- reconcile_processing_chain(
    cbs,
    coef,
    max_outer_iter = 1L,
    closure = "exact",
    non_convergence = "discrepancy"
  )
  testthat::expect_true(all(!res1$converged))
  testthat::expect_true(all(res1$processing_iter == 1L))

  # Restricted provenance carries through reconcile_processing_chain() and diag
  cbs_r <- whep:::.mark_restricted_derived(cbs)
  res_r <- reconcile_processing_chain(cbs_r, coef, closure = "exact")
  testthat::expect_identical(whep::whep_data_access(res_r), "restricted")
  testthat::expect_null(attr(res_r, ".internal.selfref"))
  diag_r <- diagnose_processing_reconcile(cbs_r, coef, closure = "exact")
  testthat::expect_identical(
    whep::whep_data_access(diag_r$summary),
    "restricted"
  )
})

testthat::test_that("disjoint chains, partial scoping, NA cells, and stock_variation invariants hold", {
  # Two disjoint chains (1->2, 3->4) plus one unlinked bystander (5) in one slice
  cbs_disj <- tibble::tribble(
    ~item_cbs_code , ~production , ~food , ~processing ,
                1L ,        1000 ,   200 ,         800 ,
                2L ,         500 ,   500 ,           0 ,
                3L ,         600 ,   100 ,         500 ,
                4L ,         300 ,   300 ,           0 ,
                5L ,         250 ,   240 ,           0
  )
  coef_disj <- tibble::tribble(
    ~item_cbs_code_to_process , ~item_cbs_code_processed , ~conversion_factor ,
                           1L ,                       2L ,               0.75 ,
                           3L ,                       4L ,               0.50
  )
  rec_disj <- reconcile_processing_chain(cbs_disj, coef_disj, closure = "exact")
  testthat::expect_true(all(rec_disj$converged))
  testthat::expect_equal(
    rec_disj$production - rec_disj$food - rec_disj$processing,
    rep(0, nrow(rec_disj)),
    tolerance = 1e-8
  )
  testthat::expect_lt(max(abs(rec_disj$balance_residual)), 1e-8)
  testthat::expect_identical(
    rec_disj$processing_chain_id,
    c(1L, 1L, 2L, 2L, NA_integer_)
  )
  testthat::expect_equal(
    rec_disj$production[2L],
    0.75 * rec_disj$processing[1L],
    tolerance = 1e-8
  )
  testthat::expect_equal(
    rec_disj$production[4L],
    0.50 * rec_disj$processing[3L],
    tolerance = 1e-8
  )
  testthat::expect_equal(rec_disj$processing_iter[5L], 0L)
  testthat::expect_equal(rec_disj$processing_discrepancy[5L], 0)

  # Year-only and geo-only scoped coef_tbl, reporting_polity_code, NA scope col
  cbs_sc <- tibble::tribble(
    ~year , ~reporting_polity_code , ~item_cbs_code , ~production , ~food , ~processing ,
    2000L , "ESP-1800-2025"        ,          2511L ,        1000 ,   200 ,         800 ,
    2000L , "ESP-1800-2025"        ,          2512L ,         500 ,   500 ,           0 ,
    2010L , "FRA-1945-2025"        ,          2511L ,        1000 ,   200 ,         800 ,
    2010L , "FRA-1945-2025"        ,          2512L ,         500 ,   500 ,           0
  )
  coef_yr_only <- tibble::tribble(
    ~year , ~item_cbs_code_to_process , ~item_cbs_code_processed , ~conversion_factor ,
    2000L ,                     2511L ,                    2512L ,               0.70 ,
    NA_integer_,                2511L ,                    2512L ,               0.90
  )
  rec_yo <- reconcile_processing_chain(cbs_sc, coef_yr_only, closure = "exact")
  testthat::expect_identical(
    rec_yo$processing_chain_id,
    c(1L, 1L, NA_integer_, NA_integer_)
  )
  testthat::expect_equal(
    rec_yo$production[2L],
    0.70 * rec_yo$processing[1L],
    tolerance = 1e-8
  )

  coef_geo_only <- tibble::tibble(
    reporting_polity_code = "FRA-1945-2025",
    item_cbs_code_to_process = 2511L,
    item_cbs_code_processed = 2512L,
    conversion_factor = 0.80
  )
  rec_go <- reconcile_processing_chain(cbs_sc, coef_geo_only, closure = "exact")
  testthat::expect_identical(
    rec_go$processing_chain_id,
    c(NA_integer_, NA_integer_, 1L, 1L)
  )
  testthat::expect_equal(
    rec_go$production[4L],
    0.80 * rec_go$processing[3L],
    tolerance = 1e-8
  )

  # Non-coupled NA cell exercises non-all_present inner loop + bound clamping
  cbs_na_cell <- tibble::tribble(
    ~year , ~polity_code    , ~item_cbs_code , ~production , ~food , ~feed    , ~processing ,
    ~production_sd , ~food_sd , ~feed_sd , ~processing_sd ,
    2010L , "ESP-1800-2025" ,          2511L ,        1000 ,     5 , NA_real_ ,         995 ,
                30 ,       30 , NA_real_ ,            200 ,
    2010L , "ESP-1800-2025" ,          2512L ,         900 ,   800 ,      100 ,           0 ,
                15 ,       40 ,       20 ,              0
  )
  rec_nac <- reconcile_processing_chain(
    cbs_na_cell,
    .rpj_test_wheat_coef(),
    closure = "exact"
  )
  testthat::expect_true(all(rec_nac$converged))
  testthat::expect_true(is.na(rec_nac$feed[1L]))
  testthat::expect_equal(
    rec_nac$production[2L],
    0.78 * rec_nac$processing[1L],
    tolerance = 1e-8
  )
  testthat::expect_equal(
    rec_nac$production[1L] - rec_nac$food[1L] - rec_nac$processing[1L],
    0,
    tolerance = 1e-8
  )

  # Edge with NA processing is skipped cleanly while supply-use still balances
  cbs_na_edge <- tibble::tribble(
    ~item_cbs_code , ~production , ~food , ~processing ,
             2511L ,        1000 ,   900 ,    NA_real_ ,
             2512L ,         500 ,   500 ,           0
  )
  rec_nae <- reconcile_processing_chain(
    cbs_na_edge,
    .rpj_test_wheat_coef(),
    closure = "exact"
  )
  testthat::expect_true(all(is.na(rec_nae$processing_chain_id)))
  testthat::expect_true(all(rec_nae$converged))

  # Split stock_withdrawal/stock_addition suppresses stock_variation column
  cbs_split <- tibble::tribble(
    ~item_cbs_code , ~production , ~stock_withdrawal , ~food , ~processing , ~stock_addition , ~stock_variation ,
                1L ,         900 ,               100 ,   200 ,         800 ,               0 ,               42 ,
                2L ,         500 ,                 0 ,   500 ,           0 ,               0 ,               -7
  )
  rec_spl <- reconcile_processing_chain(
    cbs_split,
    tibble::tibble(
      item_cbs_code_to_process = 1L,
      item_cbs_code_processed = 2L,
      conversion_factor = 0.78
    ),
    closure = "exact"
  )
  testthat::expect_true(all(rec_spl$converged))
  testthat::expect_equal(rec_spl$stock_variation, c(42, -7))

  # Negative stock_variation (unbounded lower = -Inf) + NA residuals + zero supply
  cbs_neg_sv <- tibble::tribble(
    ~item_cbs_code , ~production , ~food , ~processing , ~stock_variation , ~residuals ,
                1L ,           0 ,   100 ,         400 ,             -500 ,   NA_real_ ,
                2L ,         350 ,   350 ,           0 ,                0 ,          0
  )
  rec_sv <- reconcile_processing_chain(
    cbs_neg_sv,
    tibble::tibble(
      item_cbs_code_to_process = 1L,
      item_cbs_code_processed = 2L,
      conversion_factor = 0.80
    ),
    closure = "discrepancy"
  )
  testthat::expect_true(all(rec_sv$converged))
  testthat::expect_lt(rec_sv$stock_variation[1L], 0)
  testthat::expect_equal(
    rec_sv$production[2L],
    0.80 * rec_sv$processing[1L],
    tolerance = 1e-8
  )

  # Supply without production works when no active edges match, aborts when active
  cbs_imp_only <- tibble::tribble(
    ~item_cbs_code , ~import , ~food , ~processing ,
             2511L ,    1000 ,   200 ,         800 ,
             2512L ,     500 ,   500 ,           0
  )
  rec_imp0 <- reconcile_processing_chain(
    cbs_imp_only,
    .rpj_test_wheat_coef()[0L, ],
    closure = "exact"
  )
  testthat::expect_true(all(rec_imp0$converged))
  testthat::expect_error(
    reconcile_processing_chain(
      cbs_imp_only,
      .rpj_test_wheat_coef(),
      closure = "exact"
    ),
    "production"
  )
})

testthat::test_that("mixed variable co-products, fallback coef reset, provenance, and diag modes work", {
  # Mixed fixed + variable co-product chain with partial NA coef_sd + coef_sd_rel
  cbs_soy <- .rpj_test_zero_sd_other(.rpj_test_soy_cbs(
    food_val = 80,
    food_sd = 5
  ))
  coef_mix <- tibble::tribble(
    ~item_cbs_code_to_process , ~item_cbs_code_processed , ~conversion_factor , ~coef_sd , ~coef_lower , ~coef_upper ,
                        2555L ,                    2571L ,               0.18 ,     0.03 ,        0.15 ,        0.25 ,
                        2555L ,                    2590L ,               0.79 , NA_real_ ,        0.70 ,        0.85
  )
  rec_mix <- reconcile_processing_chain(
    cbs_soy,
    coef_mix,
    max_outer_iter = 15L,
    outer_tol = 1e-5,
    closure = "exact",
    coef_sd_rel = 0
  )
  k_attr <- attr(rec_mix, "reconciled_coefs")
  testthat::expect_true(all(rec_mix$converged))
  # Edge 2 had NA coef_sd with coef_sd_rel = 0 -> remains fixed at 0.79
  testthat::expect_equal(
    k_attr$final_conversion_factor[2L],
    0.79,
    tolerance = 1e-12
  )
  # Edge 1 had positive coef_sd -> moves within [0.15, 0.25]
  testthat::expect_gte(k_attr$final_conversion_factor[1L], 0.15 - 1e-9)
  testthat::expect_lte(k_attr$final_conversion_factor[1L], 0.25 + 1e-9)
  testthat::expect_equal(
    rec_mix$production[2L],
    k_attr$final_conversion_factor[1L] * rec_mix$processing[1L],
    tolerance = 1e-4
  )
  testthat::expect_equal(
    rec_mix$production[3L],
    0.79 * rec_mix$processing[1L],
    tolerance = 1e-4
  )

  # Variable-coef unconverged chain under legacy_fallback + discrepancy closure
  # must reset final_conversion_factor back to initial_conversion_factor
  cbs_w <- .rpj_test_zero_sd_other(.rpj_test_wheat_cbs())
  coef_v <- .rpj_test_wheat_coef(coef_sd = 0.05)
  base_d <- reconcile_cbs_balances(cbs_w, closure = "discrepancy")

  testthat::expect_warning(
    rec_fb <- reconcile_processing_chain(
      cbs_w,
      coef_v,
      max_outer_iter = 1L,
      outer_tol = 1e-6,
      non_convergence = "legacy_fallback",
      closure = "discrepancy",
      damping = 0.25
    ),
    class = "whep_j10_legacy_fallback"
  )
  fb_coefs <- attr(rec_fb, "reconciled_coefs")
  testthat::expect_identical(
    fb_coefs$final_conversion_factor,
    fb_coefs$initial_conversion_factor
  )
  testthat::expect_equal(
    rec_fb$balance_discrepancy,
    base_d$balance_discrepancy,
    tolerance = 1e-12
  )
  testthat::expect_identical(rec_fb$balance_feasible, base_d$balance_feasible)

  # Restricted provenance via coef_tbl propagates on non-empty, empty, and all diag tables
  coef_r <- whep:::.mark_restricted_derived(coef_v)
  rec_cr <- reconcile_processing_chain(cbs_w, coef_r, closure = "exact")
  rec_cr0 <- reconcile_processing_chain(cbs_w[0L, ], coef_r, closure = "exact")
  testthat::expect_identical(whep::whep_data_access(rec_cr), "restricted")
  testthat::expect_identical(whep::whep_data_access(rec_cr0), "restricted")

  # diagnose_processing_reconcile with discrepancy closure, MC draws, and restricted coef
  set.seed(77L)
  seed_snap <- .Random.seed
  diag_d <- diagnose_processing_reconcile(
    cbs_w,
    coef_r,
    max_outer_iter = 2L,
    outer_tol = 1e-4,
    closure = "discrepancy",
    damping = 0.25,
    options = list(mc_draws = 10L, seed = 9L)
  )
  testthat::expect_identical(.Random.seed, seed_snap)
  testthat::expect_identical(
    whep::whep_data_access(diag_d$summary),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(diag_d$by_policy),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(diag_d$by_chain),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(diag_d$policy_diff),
    "restricted"
  )
  testthat::expect_true(diag_d$summary$legacy_fallback_triggered)
  testthat::expect_gt(diag_d$by_policy$total_abs_balance_disc[1L], 0)
  testthat::expect_lt(
    diag_d$by_chain$rel_disc_discrepancy[1L],
    diag_d$by_chain$rel_disc_before[1L]
  )

  # diagnose_processing_reconcile on non-empty table with zero active chains
  diag_0ch <- diagnose_processing_reconcile(
    cbs_w,
    coef_v[0L, ],
    closure = "exact"
  )
  testthat::expect_equal(diag_0ch$summary$n_rows, 2L)
  testthat::expect_equal(diag_0ch$summary$n_chains, 0L)
  testthat::expect_true(is.na(diag_0ch$summary$convergence_rate))
  testthat::expect_false(diag_0ch$summary$legacy_fallback_triggered)
  testthat::expect_equal(nrow(diag_0ch$by_chain), 0L)
  testthat::expect_equal(nrow(diag_0ch$policy_diff), 0L)

  # diagnose_processing_reconcile without year or geo_col omits those columns
  cbs_plain <- tibble::tribble(
    ~item_cbs_code , ~production , ~food , ~processing ,
             2511L ,        1000 ,   200 ,         800 ,
             2512L ,         500 ,   500 ,           0
  )
  diag_pl <- diagnose_processing_reconcile(
    cbs_plain,
    .rpj_test_wheat_coef(),
    max_outer_iter = 2L,
    closure = "exact",
    damping = 0.25
  )
  testthat::expect_false("year" %in% names(diag_pl$by_chain))
  testthat::expect_false("year" %in% names(diag_pl$policy_diff))
  testthat::expect_equal(nrow(diag_pl$policy_diff), 2L)
})

testthat::test_that("internal block, Schur, linear, and graph helpers handle edge cases accurately", {
  # .tlcp_rpj_solve_block() parity with reconcile_balance_block() across branches:
  # 0 knots, 1 knot, 2 reversed knots, >=4 knots (first/last/bisection), infeasible
  blk_cases <- list(
    list(
      x0 = c(10, 20),
      sd = c(2, 3),
      g = c(1, -1),
      rhs = 5,
      lo = c(-Inf, -Inf),
      dsd = 0
    ),
    list(
      x0 = c(10, 20),
      sd = c(2, 3),
      g = c(1, -1),
      rhs = -30,
      lo = c(0, -Inf),
      dsd = 0
    ),
    list(
      x0 = c(5, 50),
      sd = c(10, 2),
      g = c(1, -1),
      rhs = -80,
      lo = c(0, 0),
      dsd = 0
    ),
    list(
      x0 = c(10, 20, 5, 30, 40),
      sd = c(5, 10, 15, 20, 25),
      g = c(1, 1, -1, -1, -1),
      rhs = 120,
      lo = c(0, 0, 0, 0, 0),
      dsd = 0
    ),
    list(
      x0 = c(10, 20, 5, 30, 40),
      sd = c(5, 10, 15, 20, 25),
      g = c(1, 1, -1, -1, -1),
      rhs = -150,
      lo = c(0, 0, 0, 0, 0),
      dsd = 0
    ),
    list(
      x0 = c(10, 20, 5, 30, 40),
      sd = c(5, 10, 15, 20, 25),
      g = c(1, 1, -1, -1, -1),
      rhs = -10,
      lo = c(0, 0, 0, 0, 0),
      dsd = 0
    ),
    list(
      x0 = c(-5, 10),
      sd = c(0, 1),
      g = c(1, -1),
      rhs = 0,
      lo = c(0, 0),
      dsd = 0
    ),
    list(
      x0 = c(10, 10),
      sd = c(0, 0),
      g = c(1, -1),
      rhs = 0,
      lo = c(0, 0),
      dsd = 0
    ),
    list(
      x0 = c(10, 5),
      sd = c(0, 0),
      g = c(1, -1),
      rhs = 0,
      lo = c(0, 0),
      dsd = 0
    ),
    list(
      x0 = c(10, 10),
      sd = c(1, 1),
      g = c(1, 1),
      rhs = -5,
      lo = c(0, 0),
      dsd = 0
    ),
    list(
      x0 = c(10, 10),
      sd = c(1, 1),
      g = c(-1, -1),
      rhs = 5,
      lo = c(0, 0),
      dsd = 0
    )
  )
  for (cs in blk_cases) {
    fast <- whep:::.tlcp_rpj_solve_block(
      cs$x0,
      cs$sd,
      cs$g,
      cs$rhs,
      cs$lo,
      disc_sd = cs$dsd
    )
    ref <- whep::reconcile_balance_block(
      x0 = cs$x0,
      sd = cs$sd,
      g = cs$g,
      rhs = cs$rhs,
      options = list(
        lower = cs$lo,
        upper = rep(Inf, length(cs$x0)),
        discrepancy_sd = if (cs$dsd > 0) cs$dsd else NULL
      )
    )
    testthat::expect_identical(fast$feasible, ref$feasible)
    if (ref$feasible) {
      testthat::expect_equal(fast$value, ref$elements$value, tolerance = 1e-12)
      testthat::expect_identical(fast$bound_active, ref$elements$bound_active)
      testthat::expect_lt(abs(fast$residual), 1e-10)
    }
  }

  # .tlcp_rpj_solve_schur() handles active lower, active upper, eq_bnd, infeasible
  g_1 <- matrix(c(1, -1, -1), nrow = 1L)
  s_lo <- whep:::.tlcp_rpj_solve_schur(
    x0 = c(100, 1, 200),
    sd = c(1, 50, 1),
    g_mat = g_1,
    rhs = 0,
    lower = c(0, 0, 0),
    upper = c(Inf, Inf, Inf)
  )
  testthat::expect_true(s_lo$converged)
  testthat::expect_equal(s_lo$value, c(150, 0, 150), tolerance = 1e-8)

  s_hi <- whep:::.tlcp_rpj_solve_schur(
    x0 = c(10, 5, 5),
    sd = c(1, 5, 1),
    g_mat = g_1,
    rhs = 0,
    lower = c(10, 0, 0),
    upper = c(10, 2, Inf)
  )
  testthat::expect_true(s_hi$converged)
  testthat::expect_equal(s_hi$value, c(10, 2, 8), tolerance = 1e-8)

  s_inf <- whep:::.tlcp_rpj_solve_schur(
    x0 = c(10, 5, 5),
    sd = c(0, 0, 0),
    g_mat = g_1,
    rhs = 5,
    lower = c(0, 0, 0),
    upper = c(Inf, Inf, Inf)
  )
  testthat::expect_false(s_inf$converged)

  # .tlcp_rpj_solve_lin() and .tlcp_rpj_direction() on SPD, singular, and zero H
  h_sing <- matrix(c(1, 1, 1, 1), nrow = 2L)
  sol_sv <- whep:::.tlcp_rpj_solve_lin(h_sing, c(2, 2))
  testthat::expect_equal(
    as.numeric(h_sing %*% sol_sv),
    c(2, 2),
    tolerance = 1e-10
  )
  sol_ridge <- whep:::.tlcp_rpj_solve_lin(h_sing, c(1, -1))
  testthat::expect_true(all(is.finite(sol_ridge)))
  dir_zero <- whep:::.tlcp_rpj_direction(
    matrix(0, nrow = 2L, ncol = 2L),
    c(1, -2)
  )
  testthat::expect_lt(sum(c(1, -2) * dir_zero), 0)

  # .tlcp_rpj_connected_chains() on 0 edges, reversed single edge, multi-component
  testthat::expect_identical(
    whep:::.tlcp_rpj_connected_chains(integer(0L), integer(0L), 3L),
    list()
  )
  ch1 <- whep:::.tlcp_rpj_connected_chains(4L, 2L, 5L)
  testthat::expect_identical(ch1[[1L]]$local_rows, c(2L, 4L))
  testthat::expect_identical(ch1[[1L]]$edge_idx, 1L)
  ch_multi <- whep:::.tlcp_rpj_connected_chains(
    c(3L, 1L, 4L),
    c(1L, 2L, 5L),
    6L
  )
  testthat::expect_length(ch_multi, 2L)
  testthat::expect_identical(ch_multi[[1L]]$local_rows, c(1L, 2L, 3L))
  testthat::expect_identical(ch_multi[[2L]]$local_rows, c(4L, 5L))
})

testthat::test_that("reconcile_processing_chain validates every option, sd_rel, cbs, and coef bound", {
  cbs <- .rpj_test_wheat_cbs()
  coef <- .rpj_test_wheat_coef()

  # max_outer_iter, outer_tol, and dots validation
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, max_outer_iter = 1.5),
    "positive integer"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, outer_tol = Inf),
    "positive finite"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      coef,
      10L,
      1e-4,
      "discrepancy",
      "exact",
      42
    ),
    "must be named"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, damping = 1.5),
    "damping"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, coef_sd_rel = Inf),
    "coef_sd_rel"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, options = "bad"),
    "named list"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, options = list(0.1)),
    "must be named"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, options = list(bogus = 1)),
    "Unknown option"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      coef,
      options = list(discrepancy_rel_sd = 0)
    ),
    "discrepancy_rel_sd"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, options = list(sd_floor = -1)),
    "sd_floor"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, options = list(mc_draws = 2.5)),
    "mc_draws"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, sd_rel = c(0.1)),
    "sd_rel"
  )
  testthat::expect_error(
    reconcile_processing_chain(cbs, coef, sd_rel = c(food = -0.1)),
    "sd_rel"
  )

  # cbs_tbl schema errors: NA item_cbs_code, supply-only / use-only
  cbs_na_id <- cbs
  cbs_na_id$item_cbs_code[[1L]] <- NA_integer_
  testthat::expect_error(
    reconcile_processing_chain(cbs_na_id, coef),
    "item_cbs_code"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      tibble::tibble(item_cbs_code = 2511L, production = 100),
      coef
    ),
    "supply column"
  )

  # coef_tbl schema and numeric bound errors
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      tibble::tibble(item_cbs_code_processed = 2512L, conversion_factor = 0.7)
    ),
    "missing required column"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      tibble::tibble(
        item_cbs_code_to_process = 2511L,
        item_cbs_code_processed = 2512L
      )
    ),
    "conversion_factor"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      tibble::tibble(
        item_cbs_code_to_process = NA_integer_,
        item_cbs_code_processed = 2512L,
        conversion_factor = 0.78
      )
    ),
    "must not contain NA"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      tibble::tibble(
        item_cbs_code_to_process = 2511L,
        item_cbs_code_processed = 2512L,
        conversion_factor = 0.78,
        coef_sd = -0.05
      )
    ),
    "coef_sd"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      tibble::tibble(
        item_cbs_code_to_process = 2511L,
        item_cbs_code_processed = 2512L,
        conversion_factor = 0.78,
        coef_lower = -0.1
      )
    ),
    "coef_lower"
  )
  testthat::expect_error(
    reconcile_processing_chain(
      cbs,
      tibble::tibble(
        item_cbs_code_to_process = 2511L,
        item_cbs_code_processed = 2512L,
        conversion_factor = 0.78,
        coef_lower = 0.80,
        coef_upper = 0.90
      )
    ),
    "must lie within"
  )
})

testthat::test_that("diagnose_processing_reconcile carries restricted provenance on 0-row input", {
  cbs_empty <- .rpj_test_wheat_cbs()[0L, ]
  coef <- .rpj_test_wheat_coef()
  diag_slots <- c("summary", "by_policy", "by_chain", "policy_diff")

  # Restricted 0-row cbs_tbl propagates to all four empty diagnostic tibbles
  cbs_r0 <- whep:::.mark_restricted_derived(cbs_empty)
  diag_cbs_r0 <- whep::diagnose_processing_reconcile(
    cbs_r0,
    coef,
    closure = "exact"
  )
  testthat::expect_s3_class(diag_cbs_r0, "whep_processing_reconcile_diag")
  for (slot in diag_slots) {
    testthat::expect_identical(
      whep::whep_data_access(diag_cbs_r0[[slot]]),
      "restricted",
      label = paste0("cbs_r0$", slot)
    )
  }

  # Restricted coef_tbl with public 0-row cbs_tbl also propagates to all four
  coef_r <- whep:::.mark_restricted_derived(coef)
  diag_coef_r0 <- whep::diagnose_processing_reconcile(
    cbs_empty,
    coef_r,
    closure = "discrepancy"
  )
  testthat::expect_s3_class(diag_coef_r0, "whep_processing_reconcile_diag")
  for (slot in diag_slots) {
    testthat::expect_identical(
      whep::whep_data_access(diag_coef_r0[[slot]]),
      "restricted",
      label = paste0("coef_r0$", slot)
    )
  }

  # Public 0-row inputs remain unrestricted ("unknown")
  diag_pub0 <- whep::diagnose_processing_reconcile(cbs_empty, coef)
  for (slot in diag_slots) {
    testthat::expect_identical(
      whep::whep_data_access(diag_pub0[[slot]]),
      "unknown",
      label = paste0("pub0$", slot)
    )
  }
})

testthat::test_that(".tlcp_rpj_solve_block handles underflowing sd without crashing and matches reconcile_balance_block", {
  cases <- list(
    # Infeasible: v = sd^2 underflows to 0, x0 violates g %*% x = 0
    list(
      x0 = c(10, 12),
      sd = c(1e-200, 1e-200),
      g = c(1, -1),
      rhs = 0,
      dsd = 0
    ),
    # Feasible: v = sd^2 underflows to 0, x0 already balanced
    list(
      x0 = c(10, 10),
      sd = c(1e-200, 1e-200),
      g = c(1, -1),
      rhs = 0,
      dsd = 0
    ),
    # Mixed: one underflowing sd (fixed), one normal sd (free)
    list(x0 = c(10, 12), sd = c(1e-200, 2), g = c(1, -1), rhs = 0, dsd = 0),
    # Underflowing discrepancy_sd with underflowing element sds
    list(
      x0 = c(10, 12),
      sd = c(1e-200, 1e-200),
      g = c(1, -1),
      rhs = 0,
      dsd = 1e-200
    ),
    # Lower-bound violation on underflowing-sd (effectively fixed) element
    list(x0 = c(-5, 10), sd = c(1e-200, 1), g = c(1, -1), rhs = 0, dsd = 0)
  )

  for (cs in cases) {
    fast <- whep:::.tlcp_rpj_solve_block(
      cs$x0,
      cs$sd,
      cs$g,
      rhs = cs$rhs,
      lower = c(0, 0),
      disc_sd = cs$dsd
    )
    ref <- whep::reconcile_balance_block(
      x0 = cs$x0,
      sd = cs$sd,
      g = cs$g,
      rhs = cs$rhs,
      options = list(
        lower = c(0, 0),
        upper = c(Inf, Inf),
        discrepancy_sd = if (cs$dsd > 0) cs$dsd else NULL
      )
    )
    testthat::expect_identical(fast$feasible, ref$feasible)
    testthat::expect_equal(fast$value, ref$elements$value, tolerance = 1e-12)
    testthat::expect_equal(fast$residual, ref$residual, tolerance = 1e-12)
    testthat::expect_identical(fast$bound_active, ref$elements$bound_active)
  }
})
