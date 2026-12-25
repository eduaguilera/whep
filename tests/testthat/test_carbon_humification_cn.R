# Offline tests for R/carbon_humification_cn.R (whep#903).

test_that("adjust_humification_for_cn returns exact identity at sensitivity = 0", {
  h0 <- c(0.1153, 0.1782, 0.2543, 0.325)
  cn <- c(50, 66.97, 71.44, 120)

  for (resp in c("power", "linear")) {
    out <- whep::adjust_humification_for_cn(
      h_base = h0,
      cn_ratio = cn,
      cn_ref = 66.97,
      sensitivity = 0,
      response = resp
    )
    expect_identical(
      names(out),
      c(
        "h_base",
        "cn_ratio",
        "cn_rel_change",
        "h_adjusted",
        "h_rel_change",
        "clamped"
      )
    )
    expect_equal(out$h_adjusted, h0, tolerance = 0)
    expect_equal(out$h_rel_change, rep(0, length(h0)), tolerance = 0)
    expect_false(any(out$clamped))
  }
})

test_that("adjust_humification_for_cn returns exact identity at cn_ratio == cn_ref", {
  sens <- c(-2, -1, -0.5, 0, 0.5, 1, 2)

  for (resp in c("power", "linear")) {
    out <- whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 66.97,
      cn_ref = 66.97,
      sensitivity = sens,
      response = resp
    )
    expect_equal(out$cn_rel_change, rep(0, length(sens)), tolerance = 0)
    expect_equal(out$h_adjusted, rep(0.25, length(sens)), tolerance = 0)
    expect_equal(out$h_rel_change, rep(0, length(sens)), tolerance = 0)
    expect_false(any(out$clamped))
  }
})

test_that("adjust_humification_for_cn matches exact power and linear formulas", {
  h0 <- 0.325
  cn_ref <- 66.97
  cn_t <- c(66.97 * 1.05, 71.44)
  s <- c(-1, -0.5, 0.5)

  for (val in s) {
    out_pow <- whep::adjust_humification_for_cn(
      h_base = h0,
      cn_ratio = cn_t,
      cn_ref = cn_ref,
      sensitivity = val,
      response = "power"
    )
    exp_pow <- h0 * (cn_t / cn_ref)^val
    expect_equal(out_pow$h_adjusted, exp_pow, tolerance = 1e-14)
    expect_equal(
      out_pow$h_rel_change,
      (exp_pow - h0) / h0,
      tolerance = 1e-14
    )
    expect_equal(
      out_pow$cn_rel_change,
      (cn_t - cn_ref) / cn_ref,
      tolerance = 1e-14
    )

    out_lin <- whep::adjust_humification_for_cn(
      h_base = h0,
      cn_ratio = cn_t,
      cn_ref = cn_ref,
      sensitivity = val,
      response = "linear"
    )
    exp_lin <- h0 * (1 + val * (cn_t / cn_ref - 1))
    expect_equal(out_lin$h_adjusted, exp_lin, tolerance = 1e-14)
    expect_equal(
      out_lin$h_rel_change,
      val * (cn_t / cn_ref - 1),
      tolerance = 1e-14
    )
  }
})

test_that("adjust_humification_for_cn obeys sign direction and symmetry on +5% drift", {
  neg_lin <- whep::adjust_humification_for_cn(
    h_base = 0.25,
    cn_ratio = 70.35,
    cn_ref = 67.0,
    sensitivity = -0.5,
    response = "linear"
  )
  pos_lin <- whep::adjust_humification_for_cn(
    h_base = 0.25,
    cn_ratio = 70.35,
    cn_ref = 67.0,
    sensitivity = 0.5,
    response = "linear"
  )
  expect_lt(neg_lin$h_adjusted, 0.25)
  expect_gt(pos_lin$h_adjusted, 0.25)
  expect_equal(neg_lin$h_rel_change, -pos_lin$h_rel_change, tolerance = 1e-14)
  expect_equal(pos_lin$h_rel_change, 0.025, tolerance = 1e-14)

  neg_pow <- whep::adjust_humification_for_cn(
    h_base = 0.25,
    cn_ratio = 70.35,
    cn_ref = 67.0,
    sensitivity = -0.5,
    response = "power"
  )
  pos_pow <- whep::adjust_humification_for_cn(
    h_base = 0.25,
    cn_ratio = 70.35,
    cn_ref = 67.0,
    sensitivity = 0.5,
    response = "power"
  )
  expect_lt(neg_pow$h_adjusted, 0.25)
  expect_gt(pos_pow$h_adjusted, 0.25)
  expect_equal(
    (neg_pow$h_adjusted / 0.25) * (pos_pow$h_adjusted / 0.25),
    1,
    tolerance = 1e-14
  )
})

test_that("adjust_humification_for_cn clamps cleanly to default and custom bounds", {
  out_upper <- whep::adjust_humification_for_cn(
    h_base = c(0.2, 0.95),
    cn_ratio = 100,
    cn_ref = 50,
    sensitivity = 1,
    response = "power"
  )
  expect_equal(out_upper$h_adjusted, c(0.4, 1.0), tolerance = 1e-14)
  expect_identical(out_upper$clamped, c(FALSE, TRUE))

  out_lower <- whep::adjust_humification_for_cn(
    h_base = c(0.2, 0.2),
    cn_ratio = c(80, 150),
    cn_ref = 50,
    sensitivity = -1,
    response = "linear"
  )
  expect_equal(out_lower$h_adjusted, c(0.08, 0.0), tolerance = 1e-14)
  expect_identical(out_lower$clamped, c(FALSE, TRUE))

  out_custom <- whep::adjust_humification_for_cn(
    h_base = c(0.1, 0.3, 0.45),
    cn_ratio = c(90, 67, 90),
    cn_ref = 67,
    sensitivity = c(-2, 0, 2),
    response = "power",
    bounds = c(0.08, 0.5)
  )
  expect_equal(out_custom$h_adjusted, c(0.08, 0.3, 0.5), tolerance = 1e-14)
  expect_identical(out_custom$clamped, c(TRUE, FALSE, TRUE))
})

test_that("adjust_humification_for_cn handles zero h_base and empty inputs", {
  out_zero <- whep::adjust_humification_for_cn(
    h_base = 0,
    cn_ratio = 71.44,
    cn_ref = 66.97,
    sensitivity = -0.5
  )
  expect_equal(out_zero$h_adjusted, 0)
  expect_true(is.na(out_zero$h_rel_change))
  expect_false(out_zero$clamped)

  out_empty <- whep::adjust_humification_for_cn(
    h_base = numeric(),
    cn_ratio = numeric(),
    cn_ref = 66.97,
    sensitivity = -0.5
  )
  expect_identical(nrow(out_empty), 0L)
  expect_identical(
    names(out_empty),
    c(
      "h_base",
      "cn_ratio",
      "cn_rel_change",
      "h_adjusted",
      "h_rel_change",
      "clamped"
    )
  )
  expect_type(out_empty$clamped, "logical")
})

test_that("adjust_humification_for_cn aborts with typed errors on invalid inputs", {
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = 67
    ),
    class = "whep_chc_invalid_arg"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = NULL
    ),
    class = "whep_chc_invalid_arg"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = NA_real_,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5
    ),
    class = "whep_chc_invalid_arg"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = Inf,
      cn_ref = 67,
      sensitivity = -0.5
    ),
    class = "whep_chc_invalid_arg"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 1.2,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5
    ),
    class = "whep_chc_invalid_range"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = -0.1,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5
    ),
    class = "whep_chc_invalid_range"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 0,
      cn_ref = 67,
      sensitivity = -0.5
    ),
    class = "whep_chc_invalid_range"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = -1,
      sensitivity = -0.5
    ),
    class = "whep_chc_invalid_range"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5,
      bounds = c(0.6, 0.4)
    ),
    class = "whep_chc_invalid_bounds"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5,
      bounds = c(-0.1, 1)
    ),
    class = "whep_chc_invalid_bounds"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = c(0.2, 0.3),
      cn_ratio = c(67, 70, 71),
      cn_ref = 67,
      sensitivity = -0.5
    ),
    class = "whep_chc_length_mismatch"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = numeric(),
      cn_ratio = c(67, 70),
      cn_ref = 67,
      sensitivity = -0.5
    ),
    class = "whep_chc_length_mismatch"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5,
      response = "exponential"
    )
  )
})

test_that("diagnose_humification_cn_drift matches exact step closed-form SOC", {
  years <- 1901L:2000L
  n_yr <- length(years)
  c_in <- 4.0
  h0 <- 0.25
  k <- 0.02
  cn_ref <- 67.0
  cn_step <- cn_ref * 1.05

  panel <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = years,
    land_use = "natural",
    c_input_t_ha = c_in,
    h_base = h0,
    k_rate = k,
    cn_ratio = cn_step
  )

  res <- whep::diagnose_humification_cn_drift(
    soc_panel = panel,
    cn_ref = cn_ref,
    sensitivities = c(-1, -0.5, 0, 0.5),
    response = "power",
    init_soc = "shared_baseline"
  )

  s0_eq <- h0 * c_in / k
  for (s in c(-1, -0.5, 0, 0.5)) {
    row <- res$series[res$series$sensitivity == s, ]
    h_s <- h0 * 1.05^s
    ss_s <- h_s * c_in / k
    exp_final <- s0_eq * exp(-k * n_yr) + ss_s * (1 - exp(-k * n_yr))
    exp_cum_diff <- n_yr * c_in * (h_s - h0)

    expect_equal(row$final_soc_t_ha, exp_final, tolerance = 1e-12)
    expect_equal(row$final_soc_diff_t_ha, exp_final - s0_eq, tolerance = 1e-12)
    expect_equal(
      row$final_soc_diff_pct,
      100 * (exp_final - s0_eq) / s0_eq,
      tolerance = 1e-12
    )
    expect_equal(row$cum_humified_c_diff_t_ha, exp_cum_diff, tolerance = 1e-12)
    expect_equal(row$steady_state_ratio, h_s / h0, tolerance = 1e-12)
  }

  zero_row <- res$series[res$series$sensitivity == 0, ]
  expect_equal(zero_row$final_soc_diff_t_ha, 0, tolerance = 0)
  expect_equal(zero_row$final_soc_diff_pct, 0, tolerance = 0)
  expect_equal(zero_row$cum_humified_c_diff_t_ha, 0, tolerance = 0)
  expect_equal(zero_row$steady_state_ratio, 1, tolerance = 0)
})

test_that("diagnose_humification_cn_drift conserves carbon mass on centennial ramp", {
  years <- 1901L:2000L
  panel <- tibble::tibble(
    polity_code = "GLOBAL",
    year = years,
    land_use = "natural",
    c_input_t_ha = seq(4.5, 5.5, length.out = length(years)),
    h_base = 0.325,
    k_rate = 0.02,
    cn_ratio = seq(66.97, 71.44, length.out = length(years))
  )

  res <- whep::diagnose_humification_cn_drift(
    soc_panel = panel,
    sensitivities = c(-1, -0.5, 0, 0.5),
    response = "power"
  )

  for (s in c(-1, -0.5, 0, 0.5)) {
    tr <- res$trajectories[res$trajectories$sensitivity == s, ]
    sr <- res$series[res$series$sensitivity == s, ]

    expect_true(all(tr$mineralized_c_t_ha >= 0))
    soc_prev <- c(sr$soc_init_t_ha, tr$soc_t_ha[-nrow(tr)])
    step_bal <- (tr$soc_t_ha - soc_prev) -
      (tr$humified_c_t_ha * tr$dt_yr - tr$mineralized_c_t_ha)
    expect_equal(step_bal, rep(0, nrow(tr)), tolerance = 1e-11)

    total_bal <- (sr$final_soc_t_ha - sr$soc_init_t_ha) -
      (sum(tr$humified_c_t_ha * tr$dt_yr) - sum(tr$mineralized_c_t_ha))
    expect_equal(total_bal, 0, tolerance = 1e-11)
  }

  # Centennial transient lag: with k = 0.02 (50-yr turnover) on a linear ramp,
  # the final-year SOC % shift is smaller in magnitude than steady-state % shift
  neg1 <- res$series[res$series$sensitivity == -1, ]
  pos05 <- res$series[res$series$sensitivity == 0.5, ]
  expect_lt(neg1$final_soc_diff_pct, 0)
  expect_gt(pos05$final_soc_diff_pct, 0)
  expect_lt(
    abs(neg1$final_soc_diff_pct),
    abs(100 * (neg1$steady_state_ratio - 1))
  )
  expect_lt(
    abs(pos05$final_soc_diff_pct),
    abs(100 * (pos05$steady_state_ratio - 1))
  )
})

test_that("diagnose_humification_cn_drift handles multi-series, unsorted years, and omitted 0", {
  yrs <- c(2000L, 1950L, 1901L)
  panel <- tibble::tibble(
    polity_code = rep(c("ESP-1800-2025", "FRA-1800-2025"), each = 6L),
    cell = rep(c("c1", "c2"), each = 6L),
    land_use = rep(rep(c("cropland", "natural"), each = 3L), 2L),
    year = rep(yrs, 4L),
    c_input_t_ha = rep(c(3.0, 3.0, 3.0, 5.0, 5.0, 5.0), 2L),
    h_base = rep(c(0.1153, 0.1153, 0.1153, 0.325, 0.325, 0.325), 2L),
    k_rate = 0.02,
    cn_ratio = rep(c(70.35, 68.675, 67.0), 4L)
  )

  res <- whep::diagnose_humification_cn_drift(
    soc_panel = panel,
    sensitivities = c(-0.5, 0.5, -0.5),
    response = "linear"
  )

  # Duplicate sensitivity deduplicated, baseline computed internally even without 0
  expect_identical(nrow(res$series), 8L)
  expect_identical(nrow(res$summary), 4L)
  expect_true(all(c("polity_code", "cell", "land_use") %in% names(res$series)))
  expect_equal(unique(res$series$cn_ref), 67.0)
  expect_equal(unique(res$series$start_year), 1901L)
  expect_equal(unique(res$series$end_year), 2000L)
  expect_true(all(res$summary$n_series == 2L))

  # Mass conservation holds across sparse multi-year intervals (dt = 1, 49, 50)
  tr1 <- res$trajectories[
    res$trajectories$polity_code == "ESP-1800-2025" &
      res$trajectories$land_use == "natural" &
      res$trajectories$sensitivity == -0.5,
  ]
  expect_equal(tr1$dt_yr, c(1, 49, 50))
  sr1 <- res$series[
    res$series$polity_code == "ESP-1800-2025" &
      res$series$land_use == "natural" &
      res$series$sensitivity == -0.5,
  ]
  expect_equal(
    sr1$final_soc_t_ha - sr1$soc_init_t_ha,
    sum(tr1$humified_c_t_ha * tr1$dt_yr) - sum(tr1$mineralized_c_t_ha),
    tolerance = 1e-11
  )
})

test_that("diagnose_humification_cn_drift respects soc_init_t_ha, k_rate = 0, and clamping", {
  panel <- tibble::tibble(
    year = 2000L:2002L,
    land_use = "natural",
    c_input_t_ha = c(2, 2, 2),
    h_base = c(0.95, 0.95, 0.95),
    k_rate = c(0, 0, 0),
    cn_ratio = c(67, 80, 100),
    soc_init_t_ha = c(40, 40, 40)
  )

  res <- whep::diagnose_humification_cn_drift(
    soc_panel = panel,
    cn_ref = 67,
    sensitivities = c(0, 2),
    response = "power",
    bounds = c(0, 1)
  )

  sr2 <- res$series[res$series$sensitivity == 2, ]
  expect_identical(sr2$n_clamped, 2L)
  expect_equal(sr2$soc_init_t_ha, 40)
  expect_equal(
    sr2$final_soc_t_ha,
    40 + 2 * (0.95 + 1.0 + 1.0),
    tolerance = 1e-12
  )
  expect_true(is.na(sr2$steady_state_t_ha))
  expect_true(is.na(sr2$steady_state_ratio))
  expect_identical(
    res$summary$n_clamped_rows[res$summary$sensitivity == 2],
    2L
  )
})

test_that("diagnose_humification_cn_drift handles empty panel with full schema", {
  empty_panel <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    land_use = character(),
    c_input_t_ha = numeric(),
    h_base = numeric(),
    k_rate = numeric(),
    cn_ratio = numeric()
  )

  res <- whep::diagnose_humification_cn_drift(empty_panel)
  expect_identical(names(res), c("series", "summary", "trajectories"))
  expect_identical(nrow(res$series), 0L)
  expect_identical(nrow(res$summary), 0L)
  expect_identical(nrow(res$trajectories), 0L)
  expect_true("polity_code" %in% names(res$series))
  expect_true("polity_code" %in% names(res$trajectories))
})

test_that("diagnose_humification_cn_drift aborts with typed errors on invalid inputs", {
  good <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000L:2001L,
    land_use = "cropland",
    c_input_t_ha = c(3, 3),
    h_base = c(0.12, 0.12),
    k_rate = c(0.02, 0.02),
    cn_ratio = c(67, 68)
  )

  expect_error(
    whep::diagnose_humification_cn_drift(list(a = 1)),
    class = "whep_chc_invalid_arg"
  )
  expect_error(
    whep::diagnose_humification_cn_drift(good, sensitivities = numeric()),
    class = "whep_chc_invalid_arg"
  )
  expect_error(
    whep::diagnose_humification_cn_drift(good, sensitivities = c(-0.5, NA)),
    class = "whep_chc_invalid_arg"
  )
  expect_error(
    whep::diagnose_humification_cn_drift(good, cn_ref = 0),
    class = "whep_chc_invalid_range"
  )
  expect_error(
    whep::diagnose_humification_cn_drift(good, cn_ref = c(67, 70)),
    class = "whep_chc_invalid_range"
  )
  expect_error(
    whep::diagnose_humification_cn_drift(good, bounds = c(0.8, 0.2)),
    class = "whep_chc_invalid_bounds"
  )
  expect_error(
    whep::diagnose_humification_cn_drift(good[, c("year", "land_use")]),
    class = "whep_chc_missing_cols"
  )

  bad_yr <- good
  bad_yr$year <- c(2000.5, 2001)
  expect_error(
    whep::diagnose_humification_cn_drift(bad_yr),
    class = "whep_chc_invalid_panel"
  )

  bad_na_pol <- good
  bad_na_pol$polity_code <- c("ESP-1800-2025", NA_character_)
  expect_error(
    whep::diagnose_humification_cn_drift(bad_na_pol),
    class = "whep_chc_invalid_panel"
  )

  bad_c <- good
  bad_c$c_input_t_ha <- c(-1, 3)
  expect_error(
    whep::diagnose_humification_cn_drift(bad_c),
    class = "whep_chc_invalid_panel"
  )

  bad_cn <- good
  bad_cn$cn_ratio <- c(0, 68)
  expect_error(
    whep::diagnose_humification_cn_drift(bad_cn),
    class = "whep_chc_invalid_panel"
  )

  dup_yr <- good
  dup_yr$year <- c(2000L, 2000L)
  expect_error(
    whep::diagnose_humification_cn_drift(dup_yr),
    class = "whep_chc_duplicate_year"
  )

  zero_k <- good
  zero_k$k_rate <- c(0, 0.02)
  expect_error(
    whep::diagnose_humification_cn_drift(zero_k),
    class = "whep_chc_zero_k_init"
  )

  bad_lu <- good
  bad_lu$land_use <- c("cropland", NA_character_)
  expect_error(
    whep::diagnose_humification_cn_drift(bad_lu),
    class = "whep_chc_invalid_panel"
  )

  bad_h <- good
  bad_h$h_base <- c(0.12, 1.5)
  expect_error(
    whep::diagnose_humification_cn_drift(bad_h),
    class = "whep_chc_invalid_panel"
  )

  bad_k <- good
  bad_k$k_rate <- c(0.02, -0.01)
  expect_error(
    whep::diagnose_humification_cn_drift(bad_k),
    class = "whep_chc_invalid_panel"
  )

  bad_init <- good
  bad_init$soc_init_t_ha <- c(-5, 10)
  expect_error(
    whep::diagnose_humification_cn_drift(bad_init),
    class = "whep_chc_invalid_panel"
  )
})

test_that("diagnose_humification_cn_drift distinguishes equilibrium vs shared_baseline init and handles zero input", {
  years <- 1901L:1950L
  panel <- tibble::tibble(
    year = years,
    land_use = "natural",
    c_input_t_ha = 4.0,
    h_base = 0.25,
    k_rate = 0.02,
    cn_ratio = 66.97
  )

  eq_res <- whep::diagnose_humification_cn_drift(
    soc_panel = panel,
    cn_ref = 71.44,
    sensitivities = c(-1, 0),
    response = "power",
    init_soc = "equilibrium"
  )
  sh_res <- whep::diagnose_humification_cn_drift(
    soc_panel = panel,
    cn_ref = 71.44,
    sensitivities = c(-1, 0),
    response = "power",
    init_soc = "shared_baseline"
  )

  eq_neg <- eq_res$series[eq_res$series$sensitivity == -1, ]
  sh_neg <- sh_res$series[sh_res$series$sensitivity == -1, ]
  # Constant C:N < cn_ref with negative sensitivity sits flat at higher steady
  # state under equilibrium init, whereas shared_baseline starts at baseline eq
  expect_equal(
    eq_neg$final_soc_t_ha,
    eq_neg$steady_state_t_ha,
    tolerance = 1e-12
  )
  expect_equal(
    eq_neg$final_soc_t_ha / eq_neg$baseline_final_soc_t_ha,
    eq_neg$steady_state_ratio,
    tolerance = 1e-12
  )
  expect_equal(sh_neg$soc_init_t_ha, 50, tolerance = 1e-12)
  expect_lt(sh_neg$final_soc_t_ha, eq_neg$final_soc_t_ha)

  zero_in <- tibble::tibble(
    year = 2000L:2002L,
    land_use = "urban",
    c_input_t_ha = c(0, 0, 0),
    h_base = c(0.32, 0.32, 0.32),
    k_rate = c(0.02, 0.02, 0.02),
    cn_ratio = c(67, 68, 70)
  )
  z_res <- whep::diagnose_humification_cn_drift(
    zero_in,
    sensitivities = c(-0.5, 0)
  )
  expect_true(all(is.na(z_res$series$final_soc_diff_pct)))
  expect_true(all(is.na(z_res$series$steady_state_ratio)))
  expect_true(all(is.na(z_res$summary$mean_final_soc_diff_pct)))
  expect_false(any(is.nan(z_res$summary$mean_final_soc_diff_pct)))
})

test_that("diagnose_humification_cn_drift preserves ragged series order, restricted provenance, and no selfref", {
  # Unsorted ragged panel with a 1-year series, a 2-year gap series, and a
  # 3-year series, preserving first-appearance series order.
  panel <- tibble::tribble(
    ~cell_id, ~land_use,  ~year, ~c_input_t_ha, ~h_base, ~k_rate, ~cn_ratio,
    2L,       "pasture",  2002L, 3.0,           0.25,    0.02,    52,
    1L,       "natural",  2000L, 4.0,           0.30,    0.02,    60,
    2L,       "pasture",  2000L, 3.0,           0.25,    0.02,    50,
    3L,       "cropland", 2001L, 2.5,           0.15,    0.03,    45,
    3L,       "cropland", 2000L, 2.5,           0.15,    0.03,    40,
    3L,       "cropland", 2002L, 2.5,           0.15,    0.03,    50
  )
  panel_r <- panel
  panel_r$data_access <- "restricted"
  panel_r <- whep::whep_carry_access(panel_r)
  panel_r$data_access <- NULL

  res <- whep::diagnose_humification_cn_drift(
    panel_r,
    sensitivities = c(-0.5, 0)
  )
  expect_identical(res$series$cell_id, c(2L, 2L, 1L, 1L, 3L, 3L))
  expect_identical(res$series$n_years, c(2L, 2L, 1L, 1L, 3L, 3L))
  # Mass conservation on ragged dt_yr = 2 step
  tr <- res$trajectories
  step_c2 <- tr[tr$cell_id == 2L & tr$sensitivity == -0.5, ]
  expect_identical(step_c2$dt_yr, c(1, 2))
  expect_equal(
    step_c2$soc_t_ha[[2L]] - step_c2$soc_t_ha[[1L]],
    step_c2$humified_c_t_ha[[2L]] * 2 - step_c2$mineralized_c_t_ha[[2L]],
    tolerance = 1e-12
  )
  expect_identical(whep::whep_data_access(res$series), "restricted")
  expect_identical(whep::whep_data_access(res$summary), "restricted")
  expect_identical(whep::whep_data_access(res$trajectories), "restricted")
  expect_null(attr(res$series, ".internal.selfref"))
  expect_null(attr(res$summary, ".internal.selfref"))
  expect_null(attr(res$trajectories, ".internal.selfref"))
})

test_that("adjust_humification_for_cn recycles vectors, coerces integers, and clamps h_base outside bounds", {
  out_vec <- whep::adjust_humification_for_cn(
    h_base = c(0.2, 0.3, 0.4),
    cn_ratio = c(60, 75, 90),
    cn_ref = c(50, 75, 60),
    sensitivity = c(-0.5, 1.0, 0.5),
    response = "power"
  )
  exp_pow <- c(0.2 * (60 / 50)^(-0.5), 0.3, 0.4 * (90 / 60)^0.5)
  expect_equal(out_vec$h_adjusted, exp_pow, tolerance = 1e-14)
  expect_equal(out_vec$cn_rel_change, c(0.2, 0, 0.5), tolerance = 1e-14)
  expect_false(any(out_vec$clamped))

  out_int <- whep::adjust_humification_for_cn(
    h_base = c(0L, 1L),
    cn_ratio = c(60L, 70L),
    cn_ref = 60L,
    sensitivity = -1L,
    response = "linear"
  )
  expect_type(out_int$h_base, "double")
  expect_type(out_int$cn_ratio, "double")
  expect_type(out_int$h_adjusted, "double")
  expect_equal(out_int$h_adjusted, c(0, 1 - 10 / 60), tolerance = 1e-14)
  expect_true(is.na(out_int$h_rel_change[[1L]]))

  # h_base outside custom bounds is clamped even at sensitivity = 0 or identity
  out_oob <- whep::adjust_humification_for_cn(
    h_base = c(0.05, 0.60, 0.0),
    cn_ratio = c(67, 67, 67),
    cn_ref = 67,
    sensitivity = 0,
    bounds = c(0.1, 0.5)
  )
  expect_equal(out_oob$h_adjusted, c(0.1, 0.5, 0.1), tolerance = 1e-14)
  expect_identical(out_oob$clamped, c(TRUE, TRUE, TRUE))
  expect_equal(out_oob$h_rel_change[[1L]], 1, tolerance = 1e-14)
  expect_true(is.na(out_oob$h_rel_change[[3L]]))

  # Equal bounds [0.25, 0.25] are valid
  out_eq <- whep::adjust_humification_for_cn(
    h_base = c(0.25, 0.30),
    cn_ratio = 67,
    cn_ref = 67,
    sensitivity = 0,
    bounds = c(0.25, 0.25)
  )
  expect_equal(out_eq$h_adjusted, c(0.25, 0.25), tolerance = 1e-14)
  expect_identical(out_eq$clamped, c(FALSE, TRUE))

  # All zero-length inputs match non-empty schema types
  out_all_empty <- whep::adjust_humification_for_cn(
    h_base = numeric(),
    cn_ratio = numeric(),
    cn_ref = numeric(),
    sensitivity = numeric()
  )
  expect_identical(nrow(out_all_empty), 0L)
  expect_identical(
    vapply(out_all_empty, typeof, character(1L)),
    vapply(out_vec, typeof, character(1L))
  )

  # Additional bounds/type/length error paths
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5,
      bounds = c(0, 1.2)
    ),
    class = "whep_chc_invalid_bounds"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5,
      bounds = c(0, NA_real_)
    ),
    class = "whep_chc_invalid_bounds"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5,
      bounds = 0.5
    ),
    class = "whep_chc_invalid_bounds"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = c(60, 67),
      sensitivity = c(-1, 0, 1)
    ),
    class = "whep_chc_length_mismatch"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = 0.25,
      cn_ratio = 70,
      cn_ref = NaN,
      sensitivity = -0.5
    ),
    class = "whep_chc_invalid_arg"
  )
  expect_error(
    whep::adjust_humification_for_cn(
      h_base = "0.25",
      cn_ratio = 70,
      cn_ref = 67,
      sensitivity = -0.5
    ),
    class = "whep_chc_invalid_arg"
  )
})

test_that("diagnose_humification_cn_drift handles 1-row panel, factor land_use, all spatial keys, and empty provenance", {
  one_row <- tibble::tribble(
    ~polity_code,    ~cell_id, ~cell, ~lon,  ~lat, ~land_use, ~year, ~c_input_t_ha, ~h_base, ~k_rate, ~cn_ratio, ~extra_note,
    "ESP-1800-2025", 10L,      "c10", -3.75, 40.5, "natural", 2000L, 4.0,           0.25,    0.02,    70.0,      "drop_me"
  )
  one_row$land_use <- factor(one_row$land_use)

  res1 <- whep::diagnose_humification_cn_drift(
    soc_panel = one_row,
    cn_ref = 65.0,
    sensitivities = c(-0.5, 0),
    response = "power",
    init_soc = "shared_baseline"
  )

  expect_identical(nrow(res1$series), 2L)
  expect_identical(nrow(res1$trajectories), 2L)
  expect_type(res1$series$land_use, "character")
  expect_type(res1$summary$land_use, "character")
  expect_false("extra_note" %in% names(res1$series))
  expect_true(all(
    c("polity_code", "cell_id", "cell", "lon", "lat", "land_use") %in%
      names(res1$series)
  ))
  expect_true(all(
    c("polity_code", "cell_id", "cell", "lon", "lat", "land_use") %in%
      names(res1$trajectories)
  ))

  # Exact 1-step conservation on single-row panel (n_tot == 1L path)
  s_neg <- res1$series[res1$series$sensitivity == -0.5, ]
  t_neg <- res1$trajectories[res1$trajectories$sensitivity == -0.5, ]
  expect_identical(t_neg$dt_yr, 1)
  expect_equal(
    t_neg$soc_t_ha - s_neg$soc_init_t_ha,
    t_neg$humified_c_t_ha - t_neg$mineralized_c_t_ha,
    tolerance = 1e-12
  )

  # Empty panel preserves restricted provenance and exact column types/names
  empty_r <- one_row[0L, ]
  empty_r$land_use <- character()
  empty_r$data_access <- character()
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  empty_r <- whep::whep_carry_access(empty_r, tag)

  res0 <- whep::diagnose_humification_cn_drift(empty_r)
  expect_identical(names(res0$series), names(res1$series))
  expect_identical(names(res0$summary), names(res1$summary))
  expect_identical(names(res0$trajectories), names(res1$trajectories))
  expect_identical(
    vapply(res0$series, typeof, character(1L)),
    vapply(res1$series, typeof, character(1L))
  )
  expect_identical(
    vapply(res0$summary, typeof, character(1L)),
    vapply(res1$summary, typeof, character(1L))
  )
  expect_identical(
    vapply(res0$trajectories, typeof, character(1L)),
    vapply(res1$trajectories, typeof, character(1L))
  )
  expect_identical(whep::whep_data_access(res0$series), "restricted")
  expect_identical(whep::whep_data_access(res0$summary), "restricted")
  expect_identical(whep::whep_data_access(res0$trajectories), "restricted")
})

test_that("diagnose_humification_cn_drift handles mid/terminal zero k_rate, varying soc_init, and summary NA aggregation", {
  # Opening year has k_rate > 0, middle and final years have k_rate = 0
  k0_panel <- tibble::tribble(
    ~year, ~land_use, ~c_input_t_ha, ~h_base, ~k_rate, ~cn_ratio,
    2000L, "natural", 4.0,           0.25,    0.02,    67.0,
    2001L, "natural", 4.0,           0.25,    0.00,    70.0,
    2003L, "natural", 4.0,           0.25,    0.00,    74.0
  )
  res_k0 <- whep::diagnose_humification_cn_drift(
    k0_panel,
    sensitivities = c(-1, 0),
    response = "power"
  )
  tr_neg <- res_k0$trajectories[res_k0$trajectories$sensitivity == -1, ]
  sr_neg <- res_k0$series[res_k0$series$sensitivity == -1, ]
  expect_equal(tr_neg$mineralized_c_t_ha[2:3], c(0, 0), tolerance = 0)
  expect_true(is.finite(tr_neg$soc_eq_t_ha[[1L]]))
  expect_true(all(is.na(tr_neg$soc_eq_t_ha[2:3])))
  expect_true(is.na(sr_neg$steady_state_t_ha))
  expect_true(is.na(sr_neg$steady_state_ratio))
  soc_prev <- c(sr_neg$soc_init_t_ha, tr_neg$soc_t_ha[-nrow(tr_neg)])
  expect_equal(
    tr_neg$soc_t_ha - soc_prev,
    tr_neg$humified_c_t_ha * tr_neg$dt_yr - tr_neg$mineralized_c_t_ha,
    tolerance = 1e-12
  )

  # Unsorted panel with varying soc_init_t_ha uses earliest-year opening stock
  init_panel <- tibble::tribble(
    ~year, ~land_use, ~c_input_t_ha, ~h_base, ~k_rate, ~cn_ratio, ~soc_init_t_ha,
    2002L, "pasture", 3.0,           0.20,    0.02,    70.0,      999.0,
    2000L, "pasture", 3.0,           0.20,    0.02,    65.0,      42.0,
    2001L, "pasture", 3.0,           0.20,    0.02,    68.0,      555.0
  )
  res_init <- whep::diagnose_humification_cn_drift(
    init_panel,
    sensitivities = c(0, 0.5)
  )
  expect_equal(unique(res_init$series$soc_init_t_ha), 42.0, tolerance = 0)

  # Multi-series summary aggregates finite series while ignoring NA pct/ratio
  multi <- tibble::tribble(
    ~cell_id, ~land_use, ~year, ~c_input_t_ha, ~h_base, ~k_rate, ~cn_ratio,
    1L,       "natural", 2000L, 4.0,           0.25,    0.02,    60.0,
    1L,       "natural", 2005L, 4.0,           0.25,    0.02,    72.0,
    2L,       "natural", 2000L, 6.0,           0.30,    0.02,    60.0,
    2L,       "natural", 2005L, 6.0,           0.30,    0.02,    90.0,
    3L,       "natural", 2000L, 0.0,           0.25,    0.02,    60.0,
    3L,       "natural", 2005L, 0.0,           0.25,    0.02,    75.0
  )
  res_m <- whep::diagnose_humification_cn_drift(
    multi,
    sensitivities = c(-2, 0),
    response = "linear",
    bounds = c(0.05, 0.50)
  )
  s_m <- res_m$series[res_m$series$sensitivity == -2, ]
  u_m <- res_m$summary[res_m$summary$sensitivity == -2, ]
  expect_identical(u_m$n_series, 3L)
  expect_identical(u_m$n_clamped_rows, as.integer(sum(s_m$n_clamped)))
  expect_true(u_m$n_clamped_rows >= 1L)
  expect_equal(
    u_m$mean_final_soc_diff_t_ha,
    mean(s_m$final_soc_diff_t_ha),
    tolerance = 1e-12
  )
  expect_equal(
    u_m$median_final_soc_diff_t_ha,
    stats::median(s_m$final_soc_diff_t_ha),
    tolerance = 1e-12
  )
  expect_equal(
    u_m$mean_final_soc_diff_pct,
    mean(s_m$final_soc_diff_pct, na.rm = TRUE),
    tolerance = 1e-12
  )
  expect_equal(
    u_m$median_final_soc_diff_pct,
    stats::median(s_m$final_soc_diff_pct, na.rm = TRUE),
    tolerance = 1e-12
  )
  expect_equal(
    u_m$mean_steady_state_ratio,
    mean(s_m$steady_state_ratio, na.rm = TRUE),
    tolerance = 1e-12
  )
})

test_that("diagnose_humification_cn_drift obeys sensitivity monotonicity, preserves data.table inputs, and validates edge errors", {
  yrs <- 1951L:1980L
  panel_dt <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    year = yrs,
    land_use = "natural",
    c_input_t_ha = 4.5,
    h_base = 0.25,
    k_rate = 0.02,
    cn_ratio = seq(65, 78, length.out = length(yrs))
  )
  snap_dt <- serialize(panel_dt, NULL)

  sens_grid <- c(-1, -0.5, 0, 0.5, 1)
  for (resp in c("power", "linear")) {
    res <- whep::diagnose_humification_cn_drift(
      panel_dt,
      sensitivities = sens_grid,
      response = resp
    )
    expect_identical(res$series$sensitivity, sens_grid)
    expect_true(all(diff(res$series$final_soc_t_ha) > 0))
    expect_true(all(diff(res$series$cum_humified_c_t_ha) > 0))
    expect_true(all(diff(res$series$steady_state_ratio) > 0))
  }
  expect_identical(serialize(panel_dt, NULL), snap_dt)

  # Additional validation branches: non-char land_use, NA lon, Inf values
  good <- tibble::tribble(
    ~lon,  ~year, ~land_use, ~c_input_t_ha, ~h_base, ~k_rate, ~cn_ratio,
    -3.75, 2000L, "natural", 4.0,           0.25,    0.02,    67.0
  )
  bad_lu_num <- good
  bad_lu_num$land_use <- 1L
  expect_error(
    whep::diagnose_humification_cn_drift(bad_lu_num),
    class = "whep_chc_invalid_panel"
  )
  bad_lon <- good
  bad_lon$lon <- NA_real_
  expect_error(
    whep::diagnose_humification_cn_drift(bad_lon),
    class = "whep_chc_invalid_panel"
  )
  bad_inf <- good
  bad_inf$c_input_t_ha <- Inf
  expect_error(
    whep::diagnose_humification_cn_drift(bad_inf),
    class = "whep_chc_invalid_panel"
  )
  expect_error(
    whep::diagnose_humification_cn_drift(good, cn_ref = Inf),
    class = "whep_chc_invalid_range"
  )
  expect_error(
    whep::diagnose_humification_cn_drift(good, init_soc = "zero")
  )
})

test_that("h_base == 0 stays finite zero instead of 0 * Inf = NaN under overflow", {
  # Power overflow (positive and negative exponents) with h_base == 0
  out_pow <- whep::adjust_humification_for_cn(
    h_base = c(0, 0, 0.25),
    cn_ratio = c(100, 10, 100),
    cn_ref = c(10, 100, 10),
    sensitivity = c(400, -400, 400),
    response = "power"
  )
  expect_false(any(is.nan(out_pow$h_adjusted)))
  expect_false(anyNA(out_pow$clamped))
  expect_equal(out_pow$h_adjusted, c(0, 0, 1), tolerance = 0)
  expect_identical(out_pow$clamped, c(FALSE, FALSE, TRUE))
  expect_true(all(is.na(out_pow$h_rel_change[c(1L, 2L)])))

  # Custom non-zero lower bound still clamps h_raw = 0 to bounds[1]
  out_pow_b <- whep::adjust_humification_for_cn(
    h_base = 0,
    cn_ratio = 100,
    cn_ref = 10,
    sensitivity = 400,
    response = "power",
    bounds = c(0.1, 0.5)
  )
  expect_equal(out_pow_b$h_adjusted, 0.1, tolerance = 0)
  expect_identical(out_pow_b$clamped, TRUE)

  # Linear overflow with h_base == 0 and sensitivity == 0 identity guard
  out_lin <- whep::adjust_humification_for_cn(
    h_base = c(0, 0, 0.25),
    cn_ratio = c(1e200, 1e200, 1e308),
    cn_ref = c(1, 1, 1e-308),
    sensitivity = c(1e200, -1e200, 0),
    response = "linear"
  )
  expect_false(any(is.nan(out_lin$h_adjusted)))
  expect_false(anyNA(out_lin$clamped))
  expect_equal(out_lin$h_adjusted, c(0, 0, 0.25), tolerance = 0)
  expect_identical(out_lin$clamped, c(FALSE, FALSE, FALSE))

  # diagnose_humification_cn_drift() handles h_base == 0 with overflowing power
  panel_z <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = c(2000L, 2001L),
    land_use = "cropland",
    c_input_t_ha = c(3, 3),
    h_base = c(0, 0),
    k_rate = c(0.02, 0.02),
    cn_ratio = c(10, 100)
  )
  res_z <- whep::diagnose_humification_cn_drift(
    panel_z,
    sensitivities = c(0, 400),
    response = "power"
  )
  s400 <- res_z$series[res_z$series$sensitivity == 400, ]
  t400 <- res_z$trajectories[res_z$trajectories$sensitivity == 400, ]
  expect_equal(s400$h_adj_end, 0, tolerance = 0)
  expect_identical(s400$n_clamped, 0L)
  expect_equal(s400$final_soc_t_ha, 0, tolerance = 0)
  expect_false(any(is.nan(t400$h_adjusted)))
  expect_false(anyNA(t400$clamped))
})
