drv_make_synthetic_panel <- function(
  yrs = 1941:1980,
  polities = c("ESP-1800-2025", "FRA-1800-2025", "ITA-1861-2025")
) {
  n_t <- length(yrs)
  t_idx <- seq_along(yrs) - 1L
  rows <- vector("list", length(polities))

  for (i in seq_along(polities)) {
    crop <- (100 + 40 * i) *
      exp(0.006 * t_idx + 0.03 * sin(0.45 * t_idx + i))
    past <- (80 + 25 * i) *
      exp(0.002 * t_idx + 0.02 * cos(0.35 * t_idx + i))
    pop <- (200 + 60 * i) * exp(0.022 * t_idx)
    stock <- (50 + 15 * i) *
      exp(0.015 * t_idx + 0.025 * sin(0.3 * t_idx + i))
    yld <- (1.2 + 0.2 * i) * exp(0.012 * t_idx)

    # True series tracks cropland with a gentle productivity drift
    val <- 2.5 * crop * exp(0.01 * t_idx)
    anc <- rep(NA_real_, n_t)
    anc_pos <- unique(pmin(c(1L, 8L, 21L), n_t))
    anc[anc_pos] <- val[anc_pos]

    rows[[i]] <- tibble::tibble(
      polity_code = rep(polities[[i]], n_t),
      year = as.integer(yrs),
      value = val,
      luh2_cropland = crop,
      luh2_pasture = past,
      population = pop,
      ruminant_heads = stock,
      yield_driver = yld,
      anchor_value = anc
    )
  }

  dplyr::bind_rows(rows)
}

testthat::test_that("build_backcast_drivers builds all 5 candidates cleanly", {
  panel <- drv_make_synthetic_panel()

  drv_long <- build_backcast_drivers(
    panel,
    time_col = year,
    .by = "polity_code"
  )

  testthat::expect_s3_class(drv_long, "tbl_df")
  testthat::expect_identical(
    names(drv_long),
    c(
      "polity_code",
      "year",
      "candidate",
      "driver_value",
      "driver_sd_log",
      "driver_basis"
    )
  )
  expected_cands <- c(
    "luh2_baseline",
    "per_capita_land",
    "grazing_driver",
    "anchor_backcast",
    "hist_trend_model_var"
  )
  testthat::expect_setequal(unique(drv_long$candidate), expected_cands)
  testthat::expect_equal(nrow(drv_long), nrow(panel) * 5L)

  # Strict positivity on all non-NA driver values
  testthat::expect_true(all(is.finite(drv_long$driver_value)))
  testthat::expect_true(all(drv_long$driver_value > 0))

  # Variance / SD non-negativity on hist_trend_model_var, NA on deterministic
  ht <- drv_long |> dplyr::filter(.data$candidate == "hist_trend_model_var")
  det <- drv_long |> dplyr::filter(.data$candidate != "hist_trend_model_var")
  testthat::expect_true(all(is.finite(ht$driver_sd_log)))
  testthat::expect_true(all(ht$driver_sd_log >= 0))
  testthat::expect_true(all(is.na(det$driver_sd_log)))

  # Distance-growing uncertainty going backward in time on hist_trend_model_var
  ht_esp <- ht |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025") |>
    dplyr::arrange(.data$year)
  testthat::expect_gt(
    ht_esp$driver_sd_log[[1L]],
    ht_esp$driver_sd_log[[nrow(ht_esp)]]
  )

  # Wide format returns matching values and driver_sd_log
  drv_wide <- build_backcast_drivers(
    panel,
    time_col = year,
    .by = "polity_code",
    options = list(format = "wide")
  )
  testthat::expect_s3_class(drv_wide, "tbl_df")
  testthat::expect_equal(nrow(drv_wide), nrow(panel))
  testthat::expect_identical(
    names(drv_wide),
    c("polity_code", "year", expected_cands, "driver_sd_log")
  )
  for (cand in expected_cands) {
    sub_l <- drv_long |>
      dplyr::filter(.data$candidate == cand) |>
      dplyr::arrange(.data$polity_code, .data$year)
    testthat::expect_equal(drv_wide[[cand]], sub_l$driver_value)
  }
  ht_sorted <- ht |> dplyr::arrange(.data$polity_code, .data$year)
  testthat::expect_equal(drv_wide$driver_sd_log, ht_sorted$driver_sd_log)
})

testthat::test_that("driver formulas, anchor preservation, and scale invariance hold", {
  panel <- drv_make_synthetic_panel(
    yrs = 1951:1975,
    polities = c("ESP-1800-2025", "FRA-1800-2025")
  )

  # 1. Exact formula identities
  w_def <- build_backcast_drivers(
    panel,
    .by = "polity_code",
    options = list(format = "wide")
  )
  sorted_p <- panel |> dplyr::arrange(.data$polity_code, .data$year)
  testthat::expect_equal(w_def$luh2_baseline, sorted_p$luh2_cropland)
  testthat::expect_equal(
    w_def$per_capita_land,
    sqrt(sorted_p$luh2_cropland * sorted_p$population)
  )

  # pop_elasticity endpoints: 0 -> luh2_baseline, 1 -> population
  w_a0 <- build_backcast_drivers(
    panel,
    .by = "polity_code",
    candidates = "per_capita_land",
    options = list(pop_elasticity = 0, format = "wide")
  )
  w_a1 <- build_backcast_drivers(
    panel,
    .by = "polity_code",
    candidates = "per_capita_land",
    options = list(pop_elasticity = 1, format = "wide")
  )
  testthat::expect_equal(w_a0$per_capita_land, sorted_p$luh2_cropland)
  testthat::expect_equal(w_a1$per_capita_land, sorted_p$population)

  # grazing_driver with luh2_grassland alias and without stock/yield
  p_grass <- panel |>
    dplyr::select(-"luh2_pasture", -"ruminant_heads", -"yield_driver") |>
    dplyr::mutate(luh2_grassland = panel$luh2_pasture)
  g_only <- build_backcast_drivers(
    p_grass,
    .by = "polity_code",
    candidates = c("luh2_baseline", "grazing_driver"),
    options = list(domain = "grazing")
  )
  g_base <- g_only |>
    dplyr::filter(.data$candidate == "luh2_baseline") |>
    dplyr::arrange(.data$polity_code, .data$year)
  g_drv <- g_only |>
    dplyr::filter(.data$candidate == "grazing_driver") |>
    dplyr::arrange(.data$polity_code, .data$year)
  testthat::expect_equal(g_base$driver_value, sorted_p$luh2_pasture)
  testthat::expect_equal(
    g_drv$driver_value,
    sqrt(sorted_p$luh2_pasture * sorted_p$population)
  )
  testthat::expect_true(all(g_drv$driver_basis == "pasture+population"))

  # 2. Exact anchor preservation under both linear and monotone_cubic
  for (interp_m in c("linear", "monotone_cubic")) {
    anc_drv <- build_backcast_drivers(
      panel,
      .by = "polity_code",
      candidates = "anchor_backcast",
      options = list(anchor_interp = interp_m)
    ) |>
      dplyr::arrange(.data$polity_code, .data$year)
    hit <- is.finite(sorted_p$anchor_value)
    testthat::expect_true(any(hit))
    testthat::expect_equal(
      anc_drv$driver_value[hit],
      sorted_p$anchor_value[hit],
      tolerance = 1e-10
    )
  }

  # Unanchored polity keeps positive trajectory and explicit provenance
  p_partial <- panel
  p_partial$anchor_value[p_partial$polity_code == "FRA-1800-2025"] <- NA_real_
  anc_part <- build_backcast_drivers(
    p_partial,
    .by = "polity_code",
    candidates = "anchor_backcast"
  )
  fra_anc <- anc_part |> dplyr::filter(.data$polity_code == "FRA-1800-2025")
  testthat::expect_true(all(
    fra_anc$driver_basis == "luh2_baseline_unanchored"
  ))
  testthat::expect_true(all(fra_anc$driver_value > 0))

  # 3. Exact log-difference scale invariance across all 5 candidates
  scaled <- panel |>
    dplyr::mutate(
      luh2_cropland = .data$luh2_cropland * 13.7,
      luh2_pasture = .data$luh2_pasture * 0.004,
      population = .data$population * 1e-3,
      ruminant_heads = .data$ruminant_heads * 7.2,
      yield_driver = .data$yield_driver * 2.5,
      anchor_value = .data$anchor_value * 5.5,
      value = .data$value * 5.5
    )

  d1 <- build_backcast_drivers(
    panel,
    .by = "polity_code",
    options = list(ref_col = "value")
  )
  d2 <- build_backcast_drivers(
    scaled,
    .by = "polity_code",
    options = list(ref_col = "value")
  )

  for (cand in unique(d1$candidate)) {
    for (pol in unique(panel$polity_code)) {
      v1 <- d1 |>
        dplyr::filter(.data$candidate == cand, .data$polity_code == pol) |>
        dplyr::arrange(.data$year)
      v2 <- d2 |>
        dplyr::filter(.data$candidate == cand, .data$polity_code == pol) |>
        dplyr::arrange(.data$year)
      testthat::expect_equal(
        diff(log(v1$driver_value)),
        diff(log(v2$driver_value)),
        tolerance = 1e-10
      )
      if (identical(cand, "hist_trend_model_var")) {
        testthat::expect_equal(
          v1$driver_sd_log,
          v2$driver_sd_log,
          tolerance = 1e-10
        )
      }
    }
  }

  # Rescaling baseline land alone leaves anchor_backcast value itself invariant
  land_rescaled <- panel |>
    dplyr::mutate(luh2_cropland = .data$luh2_cropland * 42.0)
  a_orig <- build_backcast_drivers(
    panel,
    .by = "polity_code",
    candidates = "anchor_backcast"
  )
  a_resc <- build_backcast_drivers(
    land_rescaled,
    .by = "polity_code",
    candidates = "anchor_backcast"
  )
  testthat::expect_equal(
    a_orig$driver_value,
    a_resc$driver_value,
    tolerance = 1e-10
  )
})

testthat::test_that("zero covariates stay NA (never silent zero or -Inf)", {
  panel <- drv_make_synthetic_panel(
    yrs = 1951:1970,
    polities = "ESP-1800-2025"
  )
  panel$luh2_cropland[1:2] <- 0
  panel$luh2_pasture[3] <- NA_real_

  drv <- build_backcast_drivers(panel, .by = "polity_code")
  base_r <- drv |>
    dplyr::filter(.data$candidate == "luh2_baseline") |>
    dplyr::arrange(.data$year)
  graz_r <- drv |>
    dplyr::filter(.data$candidate == "grazing_driver") |>
    dplyr::arrange(.data$year)

  testthat::expect_true(all(is.na(base_r$driver_value[1:2])))
  testthat::expect_true(all(base_r$driver_value[3:20] > 0))
  testthat::expect_true(is.na(graz_r$driver_value[3]))
  testthat::expect_true(all(graz_r$driver_value[-3] > 0))
  testthat::expect_false(any(is.nan(drv$driver_value)))
  testthat::expect_false(any(is.infinite(drv$driver_value)))
})

testthat::test_that("impute_whep_panel proxy_sd_col propagates uncertainty cleanly", {
  panel <- drv_make_synthetic_panel(
    yrs = 1951:1975,
    polities = c("ESP-1800-2025", "FRA-1800-2025")
  )
  drv_ht <- build_backcast_drivers(
    panel,
    .by = "polity_code",
    candidates = "hist_trend_model_var"
  ) |>
    dplyr::select("polity_code", "year", "driver_value", "driver_sd_log")

  work <- dplyr::left_join(panel, drv_ht, by = c("polity_code", "year"))
  work$value[work$year <= 1960L] <- NA_real_

  imp_default <- impute_whep_panel(
    work,
    value,
    .by = "polity_code",
    method = "ssm_proxy",
    options = list(proxy_col = "driver_value")
  )
  imp_null_sd <- impute_whep_panel(
    work,
    value,
    .by = "polity_code",
    method = "ssm_proxy",
    options = list(proxy_col = "driver_value", proxy_sd_col = NULL)
  )
  testthat::expect_identical(imp_default, imp_null_sd)

  imp_with_sd <- impute_whep_panel(
    work,
    value,
    .by = "polity_code",
    method = "ssm_proxy",
    options = list(
      proxy_col = "driver_value",
      proxy_sd_col = "driver_sd_log"
    )
  )

  # Policy 8: observed values remain untouched
  obs_mask <- !is.na(work$value)
  ord_orig <- order(work$polity_code, work$year)
  testthat::expect_identical(
    imp_with_sd$value[obs_mask[ord_orig]],
    work$value[ord_orig][obs_mask[ord_orig]]
  )

  # Imputed backcast cells receive strictly wider uncertainty when proxy_sd > 0
  imp_mask <- imp_with_sd$status == "imputed"
  testthat::expect_true(all(
    imp_with_sd$sd_log[imp_mask] > imp_default$sd_log[imp_mask]
  ))
  testthat::expect_true(all(
    imp_with_sd$upper[imp_mask] > imp_default$upper[imp_mask]
  ))
  testthat::expect_true(all(
    imp_with_sd$lower[imp_mask] < imp_default$lower[imp_mask]
  ))

  # Negative proxy_sd_col aborts
  bad_work <- work
  bad_work$driver_sd_log[1L] <- -0.1
  testthat::expect_error(
    impute_whep_panel(
      bad_work,
      value,
      .by = "polity_code",
      method = "ssm_proxy",
      options = list(
        proxy_col = "driver_value",
        proxy_sd_col = "driver_sd_log"
      )
    ),
    "non-negative"
  )
})

testthat::test_that("benchmark_driver_candidates scores all 5 vs luh2_baseline", {
  panel <- drv_make_synthetic_panel()
  drivers_long <- build_backcast_drivers(panel, .by = "polity_code")

  bench <- benchmark_driver_candidates(
    data = panel,
    value_col = value,
    drivers = drivers_long,
    time_col = year,
    .by = "polity_code",
    options = list(
      scenarios = c("backcast", "long_interior"),
      backcast_len = 10L,
      long_len = 8L,
      seed = 42L
    )
  )

  testthat::expect_s3_class(bench, "whep_driver_benchmark")
  testthat::expect_s3_class(bench, "whep_panel_benchmark")
  testthat::expect_identical(
    names(bench),
    c(
      "summary",
      "by_distance",
      "horizon_caps",
      "delta_vs_baseline",
      "cell_errors"
    )
  )
  testthat::expect_equal(nrow(bench$summary), 10L)
  testthat::expect_equal(nrow(bench$horizon_caps), 10L)
  testthat::expect_equal(nrow(bench$delta_vs_baseline), 10L)

  # delta_vs_baseline == 0 for luh2_baseline in every scenario
  base_d <- bench$delta_vs_baseline |>
    dplyr::filter(.data$candidate == "luh2_baseline")
  testthat::expect_equal(nrow(base_d), 2L)
  testthat::expect_true(all(base_d$delta_mean_mae_log == 0))
  testthat::expect_true(all(base_d$delta_med_mae_log == 0))
  testthat::expect_true(all(base_d$delta_med_mase == 0))
  testthat::expect_true(all(base_d$delta_mean_crps == 0))
  testthat::expect_true(all(base_d$delta_horizon_cap == 0L))
  testthat::expect_true(all(base_d$rel_mae_change_pct == 0))

  # Long and wide driver tables yield identical benchmark summaries
  drivers_wide <- build_backcast_drivers(
    panel,
    .by = "polity_code",
    options = list(format = "wide")
  )
  bench_wide <- benchmark_driver_candidates(
    data = panel,
    value_col = value,
    drivers = drivers_wide,
    time_col = year,
    .by = "polity_code",
    options = list(
      scenarios = c("backcast", "long_interior"),
      backcast_len = 10L,
      long_len = 8L,
      seed = 42L
    )
  )
  testthat::expect_equal(bench_wide$summary, bench$summary, tolerance = 1e-12)
  testthat::expect_equal(
    bench_wide$delta_vs_baseline,
    bench$delta_vs_baseline,
    tolerance = 1e-12
  )

  # Interoperates with calibrate_panel_sd() out of the box
  cal <- calibrate_panel_sd(bench, level = 0.90, min_cells = 5L)
  testthat::expect_s3_class(cal, "tbl_df")
  testthat::expect_true("luh2_baseline" %in% cal$method)
  testthat::expect_true("hist_trend_model_var" %in% cal$method)
})

testthat::test_that("anchor_backcast beats luh2_baseline under structural shift", {
  yrs <- 1941:1980
  n_t <- length(yrs)
  t_idx <- seq_along(yrs) - 1L
  polities <- c(
    "ESP-1800-2025",
    "FRA-1800-2025",
    "ITA-1861-2025",
    "PRT-1800-2025"
  )

  rows <- vector("list", length(polities))
  for (i in seq_along(polities)) {
    crop <- (120 + 20 * i) * exp(0.004 * t_idx + 0.02 * sin(0.5 * t_idx + i))
    past <- (90 + 15 * i) * exp(0.002 * t_idx)
    pop <- (200 + 30 * i) * exp(0.015 * t_idx)

    # Pre-1955 structural shift: ratio doubles smoothly from 0.5 in 1941 to 1.0 in 1955
    ramp <- pmin(1, t_idx / 14)
    ratio <- exp(log(0.5) * (1 - ramp))
    val <- 3.0 * crop * ratio

    # Sparse pre-period anchors at ONLY 1941 and 1948 (10 of 12 masked yrs unanchored)
    anc <- rep(NA_real_, n_t)
    anc[c(1L, 8L)] <- val[c(1L, 8L)]

    rows[[i]] <- tibble::tibble(
      polity_code = rep(polities[[i]], n_t),
      year = as.integer(yrs),
      value = val,
      luh2_cropland = crop,
      luh2_pasture = past,
      population = pop,
      anchor_value = anc
    )
  }
  df <- dplyr::bind_rows(rows)

  bench <- benchmark_driver_candidates(
    data = df,
    value_col = value,
    drivers = NULL,
    time_col = year,
    .by = "polity_code",
    candidates = c(
      "luh2_baseline",
      "per_capita_land",
      "grazing_driver",
      "anchor_backcast",
      "hist_trend_model_var"
    ),
    options = list(
      scenarios = "backcast",
      backcast_len = 12L,
      seed = 7L
    )
  )

  bc_sum <- bench$summary |> dplyr::filter(.data$scenario == "backcast")
  mae_base <- bc_sum$mean_mae_log[bc_sum$candidate == "luh2_baseline"]
  mae_anc <- bc_sum$mean_mae_log[bc_sum$candidate == "anchor_backcast"]
  testthat::expect_lt(mae_anc, mae_base * 0.25)

  # Even strictly on unanchored intermediate years (1942-1947, 1949-1952)
  unanc_cells <- bench$cell_errors |>
    dplyr::filter(
      .data$scenario == "backcast",
      !(.data$year %in% c(1941L, 1948L))
    )
  unanc_base <- mean(
    unanc_cells$abs_log_err[unanc_cells$candidate == "luh2_baseline"]
  )
  unanc_anc <- mean(
    unanc_cells$abs_log_err[unanc_cells$candidate == "anchor_backcast"]
  )
  testthat::expect_lt(unanc_anc, unanc_base * 0.30)

  d_anc <- bench$delta_vs_baseline |>
    dplyr::filter(
      .data$scenario == "backcast",
      .data$candidate == "anchor_backcast"
    )
  testthat::expect_lt(d_anc$delta_mean_mae_log, 0)
})

testthat::test_that("per_capita_land beats luh2_baseline under pop intensity", {
  yrs <- 1941:1980
  n_t <- length(yrs)
  t_idx <- seq_along(yrs) - 1L
  polities <- c(
    "ESP-1800-2025",
    "FRA-1800-2025",
    "ITA-1861-2025",
    "PRT-1800-2025"
  )

  rows <- vector("list", length(polities))
  for (i in seq_along(polities)) {
    crop <- (100 + 30 * i) * exp(0.002 * t_idx)
    past <- (80 + 20 * i) * exp(0.001 * t_idx)
    pop <- (150 + 50 * i) * exp(0.045 * t_idx)
    # True series scales directly with population-modulated land intensity
    val <- 2.0 * sqrt(crop * pop)
    rows[[i]] <- tibble::tibble(
      polity_code = rep(polities[[i]], n_t),
      year = as.integer(yrs),
      value = val,
      luh2_cropland = crop,
      luh2_pasture = past,
      population = pop
    )
  }
  df <- dplyr::bind_rows(rows)

  bench <- benchmark_driver_candidates(
    data = df,
    value_col = value,
    drivers = NULL,
    time_col = year,
    .by = "polity_code",
    candidates = c("luh2_baseline", "per_capita_land", "hist_trend_model_var"),
    options = list(scenarios = "backcast", backcast_len = 12L)
  )

  bc_sum <- bench$summary |> dplyr::filter(.data$scenario == "backcast")
  mae_base <- bc_sum$mean_mae_log[bc_sum$candidate == "luh2_baseline"]
  mae_pcl <- bc_sum$mean_mae_log[bc_sum$candidate == "per_capita_land"]
  mae_ht <- bc_sum$mean_mae_log[bc_sum$candidate == "hist_trend_model_var"]

  testthat::expect_lt(mae_pcl, mae_base * 0.15)
  testthat::expect_lt(mae_ht, mae_base * 0.35)

  d_pcl <- bench$delta_vs_baseline |>
    dplyr::filter(.data$candidate == "per_capita_land")
  testthat::expect_lt(d_pcl$delta_mean_mae_log, 0)
  testthat::expect_gt(d_pcl$delta_horizon_cap, 0L)
})

testthat::test_that("grazing_driver beats luh2_baseline when pasture is flat", {
  yrs <- 1941:1980
  n_t <- length(yrs)
  t_idx <- seq_along(yrs) - 1L
  polities <- c("ESP-1800-2025", "FRA-1800-2025", "ITA-1861-2025")

  rows <- vector("list", length(polities))
  for (i in seq_along(polities)) {
    past <- rep(100 + 25 * i, n_t)
    pop <- (120 + 40 * i) * exp(0.04 * t_idx)
    val <- 1.5 * sqrt(past * pop)
    rows[[i]] <- tibble::tibble(
      polity_code = rep(polities[[i]], n_t),
      year = as.integer(yrs),
      value = val,
      luh2_pasture = past,
      population = pop
    )
  }
  df <- dplyr::bind_rows(rows)

  bench <- benchmark_driver_candidates(
    data = df,
    value_col = value,
    drivers = NULL,
    time_col = year,
    .by = "polity_code",
    candidates = c("luh2_baseline", "grazing_driver"),
    options = list(
      scenarios = "backcast",
      backcast_len = 12L,
      driver_options = list(domain = "grazing")
    )
  )

  bc_sum <- bench$summary |> dplyr::filter(.data$scenario == "backcast")
  mae_base <- bc_sum$mean_mae_log[bc_sum$candidate == "luh2_baseline"]
  mae_graz <- bc_sum$mean_mae_log[bc_sum$candidate == "grazing_driver"]
  testthat::expect_lt(mae_graz, mae_base * 0.15)
})

testthat::test_that("existing benchmark_panel_model parity is bit-for-bit exact", {
  panel <- drv_make_synthetic_panel()

  direct <- benchmark_panel_model(
    data = panel,
    value_col = value,
    time_col = year,
    .by = "polity_code",
    methods = "ssm_proxy",
    options = list(
      scenarios = c("backcast", "long_interior"),
      backcast_len = 10L,
      long_len = 8L,
      seed = 11L,
      model_options = list(proxy_col = "luh2_cropland")
    )
  )

  via_drv <- benchmark_driver_candidates(
    data = panel,
    value_col = value,
    drivers = NULL,
    time_col = year,
    .by = "polity_code",
    candidates = "luh2_baseline",
    options = list(
      scenarios = c("backcast", "long_interior"),
      backcast_len = 10L,
      long_len = 8L,
      seed = 11L
    )
  )

  common_sum <- c(
    "scenario",
    "n_cells",
    "n_series",
    "med_mase",
    "mean_mae_log",
    "med_mae_log",
    "med_bias_log",
    "mean_crps",
    "coverage",
    "mean_width_log"
  )
  testthat::expect_identical(
    via_drv$summary[, common_sum],
    direct$summary[, common_sum]
  )
  testthat::expect_identical(
    via_drv$horizon_caps$horizon_cap,
    direct$horizon_caps$horizon_cap
  )
  testthat::expect_identical(
    via_drv$cell_errors$estimate,
    direct$cell_errors$estimate
  )
  testthat::expect_identical(
    via_drv$cell_errors$sd_log,
    direct$cell_errors$sd_log
  )
})

testthat::test_that("zero-row schemas, immutability, RNG preservation, and error guards", {
  panel <- drv_make_synthetic_panel(
    yrs = 1951:1975,
    polities = c("ESP-1800-2025", "FRA-1800-2025")
  )

  # 1. Zero-row build_backcast_drivers (long & wide)
  empty_p <- panel[0L, ]
  e_long <- build_backcast_drivers(empty_p, .by = "polity_code")
  testthat::expect_equal(nrow(e_long), 0L)
  testthat::expect_identical(
    names(e_long),
    c(
      "polity_code",
      "year",
      "candidate",
      "driver_value",
      "driver_sd_log",
      "driver_basis"
    )
  )
  e_wide <- build_backcast_drivers(
    empty_p,
    .by = "polity_code",
    options = list(format = "wide")
  )
  testthat::expect_equal(nrow(e_wide), 0L)
  testthat::expect_true("hist_trend_model_var" %in% names(e_wide))
  testthat::expect_true("driver_sd_log" %in% names(e_wide))

  # 2. Zero-row and ineligible-short benchmark_driver_candidates
  e_bm <- benchmark_driver_candidates(
    empty_p,
    value,
    drivers = e_long,
    .by = "polity_code"
  )
  testthat::expect_s3_class(e_bm, "whep_driver_benchmark")
  testthat::expect_equal(nrow(e_bm$summary), 0L)
  testthat::expect_equal(nrow(e_bm$by_distance), 0L)
  testthat::expect_equal(nrow(e_bm$horizon_caps), 0L)
  testthat::expect_equal(nrow(e_bm$delta_vs_baseline), 0L)
  testthat::expect_equal(nrow(e_bm$cell_errors), 0L)

  short_p <- panel |> dplyr::filter(.data$year <= 1958L)
  s_bm <- benchmark_driver_candidates(
    short_p,
    value,
    drivers = NULL,
    .by = "polity_code",
    candidates = c("luh2_baseline", "per_capita_land"),
    options = list(min_obs = 12L)
  )
  testthat::expect_s3_class(s_bm, "whep_driver_benchmark")
  testthat::expect_equal(nrow(s_bm$summary), 0L)

  # 3. Input immutability across tibble, data.frame, data.table + RNG state
  unsorted <- panel[rev(seq_len(nrow(panel))), ]
  set.seed(2026L)
  seed_before <- .Random.seed
  for (conv in list(
    tibble::as_tibble,
    as.data.frame,
    data.table::as.data.table
  )) {
    x_in <- conv(unserialize(serialize(unsorted, NULL)))
    snap <- serialize(x_in, NULL)
    d_out <- build_backcast_drivers(x_in, .by = "polity_code")
    testthat::expect_identical(serialize(x_in, NULL), snap)

    b_out <- benchmark_driver_candidates(
      x_in,
      value,
      drivers = d_out,
      .by = "polity_code",
      options = list(scenarios = "backcast", backcast_len = 6L, seed = 9L)
    )
    testthat::expect_identical(serialize(x_in, NULL), snap)
  }
  testthat::expect_identical(.Random.seed, seed_before)

  # 4. Missing-column aborts
  testthat::expect_error(
    build_backcast_drivers(
      panel |> dplyr::select(-"luh2_cropland"),
      .by = "polity_code",
      candidates = "luh2_baseline"
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    build_backcast_drivers(
      panel |> dplyr::select(-"population"),
      .by = "polity_code",
      candidates = "per_capita_land"
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    build_backcast_drivers(
      panel |> dplyr::select(-"luh2_pasture"),
      .by = "polity_code",
      candidates = "grazing_driver"
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    build_backcast_drivers(
      panel |> dplyr::select(-"anchor_value"),
      .by = "polity_code",
      candidates = "anchor_backcast"
    ),
    class = "whep_driver_input_error"
  )

  # 5. Invalid candidate names (rlang_error) & bad options
  testthat::expect_error(
    build_backcast_drivers(
      panel,
      .by = "polity_code",
      candidates = "not_a_candidate"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    benchmark_driver_candidates(
      panel,
      value,
      drivers = NULL,
      .by = "polity_code",
      candidates = "not_a_candidate"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    benchmark_driver_candidates(
      panel,
      value,
      drivers = NULL,
      .by = "polity_code",
      base_method = "carry_last"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    build_backcast_drivers(
      panel,
      .by = "polity_code",
      options = list(unknown_opt = 1L)
    ),
    "Unknown option"
  )

  # 6. Negative covariate and duplicate keys abort
  neg_p <- panel
  neg_p$luh2_cropland[1L] <- -5
  testthat::expect_error(
    build_backcast_drivers(
      neg_p,
      .by = "polity_code",
      candidates = "luh2_baseline"
    ),
    class = "whep_driver_input_error"
  )

  dup_p <- dplyr::bind_rows(panel[1L, ], panel)
  testthat::expect_error(
    build_backcast_drivers(dup_p, .by = "polity_code"),
    "Duplicate"
  )
})

testthat::test_that("multi-column .by, separate raw drivers, and custom options work", {
  p1 <- drv_make_synthetic_panel(
    yrs = 1941:1980,
    polities = c("ESP-1800-2025", "FRA-1800-2025")
  ) |>
    dplyr::mutate(item_prod_code = 15L)
  p2 <- drv_make_synthetic_panel(
    yrs = 1941:1980,
    polities = c("ESP-1800-2025", "FRA-1800-2025")
  ) |>
    dplyr::mutate(
      item_prod_code = 56L,
      value = .data$value * 1.4,
      anchor_value = .data$anchor_value * 1.4
    )
  full <- dplyr::bind_rows(p1, p2)

  obs_only <- full |>
    dplyr::select("polity_code", "item_prod_code", "year", "value")
  cov_only <- full |>
    dplyr::select(-"value")

  bm <- benchmark_driver_candidates(
    data = obs_only,
    value_col = value,
    drivers = cov_only,
    time_col = year,
    .by = c("polity_code", "item_prod_code"),
    candidates = c(
      "luh2_baseline",
      "per_capita_land",
      "grazing_driver",
      "anchor_backcast",
      "hist_trend_model_var"
    ),
    options = list(
      scenarios = "backcast",
      backcast_len = 10L,
      max_series = 2L
    )
  )
  testthat::expect_equal(nrow(bm$summary), 5L)
  testthat::expect_true(all(bm$summary$n_series == 2L))
  testthat::expect_true(all(
    c("polity_code", "item_prod_code") %in% names(bm$cell_errors)
  ))

  # Every candidate evaluated on identical (polity_code, item_prod_code, year) cells
  ref_cells <- bm$cell_errors |>
    dplyr::filter(.data$candidate == "luh2_baseline") |>
    dplyr::arrange(.data$polity_code, .data$item_prod_code, .data$year) |>
    dplyr::select("polity_code", "item_prod_code", "year")
  for (cand in unique(bm$cell_errors$candidate)) {
    cand_cells <- bm$cell_errors |>
      dplyr::filter(.data$candidate == cand) |>
      dplyr::arrange(.data$polity_code, .data$item_prod_code, .data$year) |>
      dplyr::select("polity_code", "item_prod_code", "year")
    testthat::expect_identical(cand_cells, ref_cells)
  }

  # use_driver_sd = FALSE narrows hist_trend_model_var interval width vs TRUE
  bm_no_sd <- benchmark_driver_candidates(
    data = obs_only,
    value_col = value,
    drivers = cov_only,
    time_col = year,
    .by = c("polity_code", "item_prod_code"),
    candidates = c("luh2_baseline", "hist_trend_model_var"),
    options = list(
      scenarios = "backcast",
      backcast_len = 10L,
      use_driver_sd = FALSE,
      seed = 5L
    )
  )
  bm_with_sd <- benchmark_driver_candidates(
    data = obs_only,
    value_col = value,
    drivers = cov_only,
    time_col = year,
    .by = c("polity_code", "item_prod_code"),
    candidates = c("luh2_baseline", "hist_trend_model_var"),
    options = list(
      scenarios = "backcast",
      backcast_len = 10L,
      use_driver_sd = TRUE,
      seed = 5L
    )
  )
  w_no <- bm_no_sd$summary$mean_width_log[
    bm_no_sd$summary$candidate == "hist_trend_model_var"
  ]
  w_yes <- bm_with_sd$summary$mean_width_log[
    bm_with_sd$summary$candidate == "hist_trend_model_var"
  ]
  testthat::expect_gt(w_yes, w_no)
})

testthat::test_that("baseline options, flat-land hist_trend, and grazing weights work", {
  yrs <- 1941:1980
  n_t <- length(yrs)
  t_idx <- seq_along(yrs) - 1L
  df <- tibble::tibble(
    polity_code = rep(c("ESP-1800-2025", "FRA-1800-2025"), each = n_t),
    year = rep(as.integer(yrs), times = 2L),
    luh2_cropland = rep(c(100, 140), each = n_t),
    luh2_pasture = c(80 * exp(0.005 * t_idx), 95 * exp(0.004 * t_idx)),
    population = c(200 * exp(0.02 * t_idx), 250 * exp(0.018 * t_idx)),
    value = c(100 * exp(0.025 * t_idx), 140 * exp(0.022 * t_idx))
  )

  # Flat cropland: hist_trend_model_var stays non-singular and beats luh2_baseline
  bm_flat <- benchmark_driver_candidates(
    df,
    value,
    .by = "polity_code",
    candidates = c("luh2_baseline", "hist_trend_model_var"),
    options = list(scenarios = "backcast", backcast_len = 10L)
  )
  mae_b <- bm_flat$summary$mean_mae_log[
    bm_flat$summary$candidate == "luh2_baseline"
  ]
  mae_h <- bm_flat$summary$mean_mae_log[
    bm_flat$summary$candidate == "hist_trend_model_var"
  ]
  testthat::expect_true(is.finite(mae_h))
  testthat::expect_lt(mae_h, mae_b * 0.30)

  # Explicit custom baseline works; missing explicit baseline aborts; implicit absent gives NA
  bm_custom <- benchmark_driver_candidates(
    df,
    value,
    .by = "polity_code",
    candidates = c("per_capita_land", "grazing_driver"),
    options = list(
      scenarios = "backcast",
      backcast_len = 8L,
      baseline = "per_capita_land"
    )
  )
  p_row <- bm_custom$delta_vs_baseline |>
    dplyr::filter(.data$candidate == "per_capita_land")
  testthat::expect_identical(p_row$baseline, "per_capita_land")
  testthat::expect_equal(p_row$delta_mean_mae_log, 0)

  bm_no_base <- benchmark_driver_candidates(
    df,
    value,
    .by = "polity_code",
    candidates = c("per_capita_land", "grazing_driver"),
    options = list(scenarios = "backcast", backcast_len = 8L)
  )
  testthat::expect_true(all(is.na(bm_no_base$delta_vs_baseline$baseline)))
  testthat::expect_true(all(is.na(
    bm_no_base$delta_vs_baseline$delta_mean_mae_log
  )))

  testthat::expect_error(
    benchmark_driver_candidates(
      df,
      value,
      .by = "polity_code",
      candidates = c("per_capita_land", "grazing_driver"),
      options = list(baseline = "luh2_baseline")
    ),
    "must be in"
  )

  # Pasture-only grazing_driver without population column
  past_only <- df |> dplyr::select("polity_code", "year", "luh2_pasture")
  g_po <- build_backcast_drivers(
    past_only,
    .by = "polity_code",
    candidates = "grazing_driver"
  ) |>
    dplyr::arrange(.data$polity_code, .data$year)
  testthat::expect_true(all(g_po$driver_basis == "pasture"))
  testthat::expect_equal(g_po$driver_value, df$luh2_pasture)

  # Invalid grazing_weights abort
  testthat::expect_error(
    build_backcast_drivers(
      df,
      .by = "polity_code",
      candidates = "grazing_driver",
      options = list(grazing_weights = c(pasture = 0, population = 1))
    ),
    class = "whep_driver_input_error"
  )

  # Pre-built long drivers missing a requested candidate aborts
  partial_drv <- build_backcast_drivers(
    df,
    .by = "polity_code",
    candidates = "luh2_baseline"
  )
  testthat::expect_error(
    benchmark_driver_candidates(
      df,
      value,
      drivers = partial_drv,
      .by = "polity_code",
      candidates = c("luh2_baseline", "per_capita_land")
    ),
    class = "whep_driver_input_error"
  )
})

testthat::test_that("drivers missing required key columns aborts cleanly", {
  panel <- drv_make_synthetic_panel(yrs = 1951:1970, polities = "ESP-1800-2025")
  bad_drv <- tibble::tibble(polity_code = "ESP-1800-2025", luh2_cropland = 100)
  testthat::expect_error(
    benchmark_driver_candidates(
      panel,
      value,
      drivers = bad_drv,
      .by = "polity_code",
      candidates = "luh2_baseline"
    ),
    class = "whep_driver_input_error"
  )
})

testthat::test_that("panel_drivers preserves restricted provenance and has no selfref", {
  panel <- drv_make_synthetic_panel(
    yrs = 1951:1975,
    polities = c("ESP-1800-2025", "FRA-1800-2025")
  )
  r_panel <- whep::whep_carry_access(
    dplyr::mutate(panel, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  d_long <- build_backcast_drivers(
    r_panel,
    .by = "polity_code",
    options = list(ref_col = "value", format = "long")
  )
  d_wide <- build_backcast_drivers(
    r_panel,
    .by = "polity_code",
    options = list(ref_col = "value", format = "wide")
  )
  d_emp <- build_backcast_drivers(r_panel[0L, ], .by = "polity_code")

  for (tbl in list(d_long, d_wide, d_emp)) {
    testthat::expect_s3_class(tbl, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_null(attr(tbl, ".internal.selfref"))
  }

  # Ungrouped (.by = NULL) single-series panel matches grouped output
  one_pol <- panel[panel$polity_code == "ESP-1800-2025", ]
  d_null <- build_backcast_drivers(
    one_pol,
    .by = NULL,
    candidates = c("luh2_baseline", "anchor_backcast", "hist_trend_model_var")
  )
  testthat::expect_null(attr(d_null, ".internal.selfref"))
  testthat::expect_equal(nrow(d_null), nrow(one_pol) * 3L)

  bm <- benchmark_driver_candidates(
    r_panel,
    value,
    drivers = d_long,
    .by = "polity_code",
    candidates = c("luh2_baseline", "per_capita_land"),
    options = list(scenarios = "backcast", backcast_len = 6L, seed = 1L)
  )
  for (tbl in bm) {
    testthat::expect_s3_class(tbl, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_null(attr(tbl, ".internal.selfref"))
  }
})

# Expanded offline branch, invariant & edge-case coverage ----------------------

testthat::test_that("build_backcast_drivers handles 1-row, 2-row, all-NA, custom columns, wide without sd, and duplicates", {
  # 1. Single-row panel across all 5 candidates
  p1 <- tibble::tribble(
    ~polity_code,    ~yr,  ~crop_x, ~past_x, ~pop_x, ~stock_driver, ~yld_x, ~anc_x, ~ref_x,
    "ESP-1800-2025", 1960L, 100,    50,      200,    80,            1.5,    120,    120
  )
  out1 <- whep::build_backcast_drivers(
    p1,
    time_col = yr,
    .by = "polity_code",
    options = list(
      cropland_col = "crop_x",
      pasture_col = "past_x",
      population_col = "pop_x",
      yield_col = "yld_x",
      anchor_col = "anc_x",
      ref_col = "ref_x",
      trend_prior_sd = 0.03
    )
  )
  testthat::expect_identical(nrow(out1), 5L)
  testthat::expect_true(all(
    is.finite(out1$driver_value) & out1$driver_value > 0
  ))
  ht1 <- out1[out1$candidate == "hist_trend_model_var", ]
  testthat::expect_equal(ht1$driver_value, 100)
  testthat::expect_equal(ht1$driver_sd_log, 0.03)
  testthat::expect_identical(ht1$driver_basis, "covariate_trend_var")
  anc1 <- out1[out1$candidate == "anchor_backcast", ]
  testthat::expect_equal(anc1$driver_value, 120)
  testthat::expect_identical(anc1$driver_basis, "anchor_ratio_linear(n=1)")
  gz1 <- out1[out1$candidate == "grazing_driver", ]
  testthat::expect_identical(gz1$driver_basis, "pasture+stock+population+yield")
  testthat::expect_equal(
    gz1$driver_value,
    (50 * 80 * 200)^(1 / 3) * 1.5^0.25,
    tolerance = 1e-12
  )

  # 2. Two-row panel for hist_trend_model_var (length(rates) == 1)
  p2 <- tibble::tribble(
    ~polity_code,    ~year, ~luh2_cropland,
    "ESP-1800-2025", 1959L, 100,
    "ESP-1800-2025", 1960L, 110
  )
  out2 <- whep::build_backcast_drivers(
    p2,
    .by = "polity_code",
    candidates = "hist_trend_model_var",
    options = list(trend_prior_sd = 0.025)
  )
  testthat::expect_true(all(
    is.finite(out2$driver_value) & out2$driver_value > 0
  ))
  testthat::expect_true(all(out2$driver_sd_log >= 0.025))

  # 3. All-NA covariates stay NA without NaN/Inf
  p_na <- tibble::tibble(
    polity_code = rep("ESP-1800-2025", 3L),
    year = 1960L:1962L,
    luh2_cropland = rep(NA_real_, 3L),
    luh2_pasture = rep(NA_real_, 3L),
    population = rep(NA_real_, 3L),
    anchor_value = rep(NA_real_, 3L),
    value = rep(NA_real_, 3L)
  )
  out_na <- whep::build_backcast_drivers(
    p_na,
    .by = "polity_code",
    options = list(ref_col = "value")
  )
  testthat::expect_true(all(is.na(out_na$driver_value)))
  testthat::expect_false(any(is.nan(out_na$driver_value)))
  testthat::expect_true(all(is.na(out_na$driver_sd_log)))

  # 4. Wide format without hist_trend_model_var omits driver_sd_log (both non-empty & 0-row)
  w_no_ht <- whep::build_backcast_drivers(
    p2,
    .by = "polity_code",
    candidates = c("luh2_baseline", "luh2_baseline"),
    options = list(format = "wide")
  )
  testthat::expect_identical(
    names(w_no_ht),
    c("polity_code", "year", "luh2_baseline")
  )
  w_emp <- whep::build_backcast_drivers(
    p2[0L, ],
    .by = "polity_code",
    candidates = "luh2_baseline",
    options = list(format = "wide")
  )
  testthat::expect_identical(
    names(w_emp),
    c("polity_code", "year", "luh2_baseline")
  )
  testthat::expect_identical(nrow(w_emp), 0L)
})

testthat::test_that("grazing_driver renormalizes weights per series and handles mid-series gaps and zero weights", {
  # Polity A: pasture + stock + pop + yield (with one zero stock row -> NA)
  # Polity B: pasture + pop only (stock & yield all NA)
  # Polity C: pasture only (stock, pop, yield all NA)
  df <- tibble::tribble(
    ~polity_code, ~year, ~luh2_pasture, ~stock_driver, ~population, ~yield_driver,
    "A",          1950L, 100,           64,            25,          16,
    "A",          1951L, 100,           0,             25,          16,
    "B",          1950L, 100,           NA_real_,      25,          NA_real_,
    "B",          1951L, 144,           NA_real_,      36,          NA_real_,
    "C",          1950L, 80,            NA_real_,      NA_real_,    NA_real_,
    "C",          1951L, 90,            NA_real_,      NA_real_,    NA_real_
  )
  out <- whep::build_backcast_drivers(
    df,
    .by = "polity_code",
    candidates = "grazing_driver",
    options = list(
      grazing_weights = c(pasture = 2, stock = 1, population = 1),
      grazing_yield_exp = 0.5
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$year)

  a_rows <- out[out$polity_code == "A", ]
  b_rows <- out[out$polity_code == "B", ]
  c_rows <- out[out$polity_code == "C", ]

  testthat::expect_identical(
    a_rows$driver_basis,
    rep("pasture+stock+population+yield", 2L)
  )
  testthat::expect_equal(
    a_rows$driver_value[[1L]],
    (100^0.5 * 64^0.25 * 25^0.25) * 16^0.5,
    tolerance = 1e-12
  )
  # Mid-series zero stock yields NA rather than shifting weights mid-series
  testthat::expect_true(is.na(a_rows$driver_value[[2L]]))

  testthat::expect_identical(b_rows$driver_basis, rep("pasture+population", 2L))
  # Weights renormalize: pasture = 2/3, pop = 1/3
  testthat::expect_equal(
    b_rows$driver_value,
    c(100^(2 / 3) * 25^(1 / 3), 144^(2 / 3) * 36^(1 / 3)),
    tolerance = 1e-12
  )

  testthat::expect_identical(c_rows$driver_basis, rep("pasture", 2L))
  testthat::expect_equal(c_rows$driver_value, c(80, 90), tolerance = 1e-12)

  # Zero stock/population weights and zero yield exponent collapse to pasture
  out_p <- whep::build_backcast_drivers(
    df,
    .by = "polity_code",
    candidates = "grazing_driver",
    options = list(
      grazing_weights = c(pasture = 1, stock = 0, population = 0),
      grazing_yield_exp = 0
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$year)
  testthat::expect_true(all(out_p$driver_basis == "pasture"))
  testthat::expect_equal(out_p$driver_value, df$luh2_pasture)
})

testthat::test_that("anchor_backcast handles single anchor, clamping, ref_col precedence, and zero cross-series bleed", {
  # Series A: anchored at 1951 & 1953 (trailing unanchored 1954 & 1955)
  # Series B: single anchor at 1952 (leading 1950-1951, trailing 1953-1955)
  # Series C: zero anchor (treated as unanchored)
  df <- tibble::tribble(
    ~polity_code, ~year, ~luh2_cropland, ~anchor_value, ~ref_value,
    "A",          1950L, 100,            NA_real_,      NA_real_,
    "A",          1951L, 100,            200,           999,
    "A",          1952L, 100,            NA_real_,      NA_real_,
    "A",          1953L, 100,            400,           NA_real_,
    "A",          1954L, 100,            NA_real_,      NA_real_,
    "A",          1955L, 100,            NA_real_,      800,
    "B",          1950L, 50,             NA_real_,      NA_real_,
    "B",          1951L, 60,             NA_real_,      NA_real_,
    "B",          1952L, 70,             210,           NA_real_,
    "B",          1953L, 80,             NA_real_,      NA_real_,
    "C",          1950L, 40,             0,             NA_real_,
    "C",          1951L, 44,             NA_real_,      NA_real_
  )

  for (interp_m in c("linear", "monotone_cubic")) {
    out <- whep::build_backcast_drivers(
      df,
      .by = "polity_code",
      candidates = "anchor_backcast",
      options = list(anchor_interp = interp_m, ref_col = "ref_value")
    ) |>
      dplyr::arrange(.data$polity_code, .data$year)

    a_out <- out[out$polity_code == "A", ]
    b_out <- out[out$polity_code == "B", ]
    c_out <- out[out$polity_code == "C", ]

    # Series A: anchor_col (200) beats ref_col (999) at 1951; ref_col fills 1955 (800);
    # leading 1950 clamps to 1951 log-ratio (200 / 100 = 2).
    testthat::expect_equal(a_out$driver_value[[1L]], 200, tolerance = 1e-10)
    testthat::expect_equal(a_out$driver_value[[2L]], 200, tolerance = 1e-10)
    testthat::expect_equal(a_out$driver_value[[4L]], 400, tolerance = 1e-10)
    testthat::expect_equal(a_out$driver_value[[6L]], 800, tolerance = 1e-10)
    if (identical(interp_m, "linear")) {
      # Exact geometric midpoint between 200 (1951) and 400 (1953) at 1952
      testthat::expect_equal(
        a_out$driver_value[[3L]],
        sqrt(200 * 400),
        tolerance = 1e-10
      )
      testthat::expect_equal(
        a_out$driver_value[[5L]],
        sqrt(400 * 800),
        tolerance = 1e-10
      )
    }

    # Series B: single anchor at 1952 gives constant 3x ratio across ALL years
    # (proves zero cross-series bleed from Series A's 8x trailing anchor!).
    testthat::expect_identical(
      unique(b_out$driver_basis),
      paste0("anchor_ratio_", interp_m, "(n=1)")
    )
    testthat::expect_equal(
      b_out$driver_value,
      c(150, 180, 210, 240),
      tolerance = 1e-10
    )

    # Series C: zero anchor is treated as absent -> luh2_baseline_unanchored
    testthat::expect_identical(
      unique(c_out$driver_basis),
      "luh2_baseline_unanchored"
    )
    testthat::expect_equal(c_out$driver_value, c(40, 44), tolerance = 1e-10)
  }

  # All-unanchored panel takes early-return path
  no_anc <- dplyr::mutate(df, anchor_value = NA_real_)
  out_unanc <- whep::build_backcast_drivers(
    no_anc,
    .by = "polity_code",
    candidates = "anchor_backcast"
  )
  testthat::expect_true(all(
    out_unanc$driver_basis == "luh2_baseline_unanchored"
  ))
})

testthat::test_that("hist_trend_model_var switches at >=3 ref obs, respects half-life damping, and stays finite on extreme growth", {
  yrs <- 1950L:1965L
  t_idx <- seq_along(yrs) - 1L
  df <- dplyr::bind_rows(
    tibble::tibble(
      polity_code = "SHORT_REF",
      year = yrs,
      luh2_cropland = 100 * exp(0.01 * t_idx),
      ref_val = ifelse(yrs >= 1964L, 200 * exp(0.03 * t_idx), NA_real_)
    ),
    tibble::tibble(
      polity_code = "LONG_REF",
      year = yrs,
      luh2_cropland = 100 * exp(0.01 * t_idx),
      ref_val = ifelse(yrs >= 1961L, 200 * exp(0.03 * t_idx), NA_real_)
    ),
    tibble::tibble(
      polity_code = "CONST",
      year = yrs,
      luh2_cropland = rep(100, length(yrs)),
      ref_val = ifelse(yrs >= 1961L, 250, NA_real_)
    ),
    tibble::tibble(
      polity_code = "STEEP",
      year = yrs,
      luh2_cropland = 100 * exp(0.01 * t_idx),
      ref_val = ifelse(yrs >= 1961L, 10 * exp(0.8 * (yrs - 1961L)), NA_real_)
    )
  )

  out_short_hl <- whep::build_backcast_drivers(
    df,
    .by = "polity_code",
    candidates = "hist_trend_model_var",
    options = list(
      ref_col = "ref_val",
      trend_half_life = 10,
      trend_prior_sd = 0.02
    )
  )
  out_long_hl <- whep::build_backcast_drivers(
    df,
    .by = "polity_code",
    candidates = "hist_trend_model_var",
    options = list(
      ref_col = "ref_val",
      trend_half_life = 60,
      trend_prior_sd = 0.02
    )
  )

  # SHORT_REF (2 ref obs) uses covariate_trend_var; LONG_REF (5 ref obs) uses ref_trend_elasticity
  testthat::expect_true(all(
    out_short_hl$driver_basis[out_short_hl$polity_code == "SHORT_REF"] ==
      "covariate_trend_var"
  ))
  testthat::expect_true(all(
    out_short_hl$driver_basis[out_short_hl$polity_code == "LONG_REF"] ==
      "ref_trend_elasticity"
  ))

  # At t_lo = 1961, LONG_REF reproduces ref_val exactly
  lr_1961 <- out_short_hl[
    out_short_hl$polity_code == "LONG_REF" & out_short_hl$year == 1961L,
  ]
  ref_1961 <- df$ref_val[df$polity_code == "LONG_REF" & df$year == 1961L]
  testthat::expect_equal(lr_1961$driver_value, ref_1961, tolerance = 1e-10)

  # Shorter half-life produces larger backcast uncertainty at 1950 (dist / half_life larger)
  sd_sh <- out_short_hl$driver_sd_log[
    out_short_hl$polity_code == "LONG_REF" & out_short_hl$year == 1950L
  ]
  sd_lg <- out_long_hl$driver_sd_log[
    out_long_hl$polity_code == "LONG_REF" & out_long_hl$year == 1950L
  ]
  testthat::expect_gt(sd_sh, sd_lg)

  # Constant base + constant ref stays non-singular at 250 with finite sd >= prior
  c_out <- out_short_hl[out_short_hl$polity_code == "CONST", ]
  testthat::expect_equal(
    c_out$driver_value,
    rep(250, length(yrs)),
    tolerance = 1e-10
  )
  testthat::expect_true(all(
    is.finite(c_out$driver_sd_log) & c_out$driver_sd_log >= 0.02
  ))

  # Extreme steep growth stays finite & strictly positive (mu_obs clamped to [-0.15, 0.15])
  s_out <- out_short_hl[out_short_hl$polity_code == "STEEP", ]
  testthat::expect_true(all(
    is.finite(s_out$driver_value) & s_out$driver_value > 0
  ))
  testthat::expect_true(all(
    is.finite(s_out$driver_sd_log) & s_out$driver_sd_log >= 0.02
  ))
})

testthat::test_that("validation guards in build_backcast_drivers and benchmark_driver_candidates abort cleanly", {
  p <- drv_make_synthetic_panel(yrs = 1951:1970, polities = "ESP-1800-2025")

  # Non-data.frame data, bad candidates, bad .by, bad time_col
  testthat::expect_error(
    whep::build_backcast_drivers(
      list(year = 1960L),
      candidates = "luh2_baseline"
    ),
    "data frame"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(p, candidates = character(0)),
    "non-empty character"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(p, candidates = NA_character_),
    "non-empty character"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(p, .by = 1L, candidates = "luh2_baseline"),
    "character vector"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(p, .by = "", candidates = "luh2_baseline"),
    "character vector"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      .by = "missing_grp",
      candidates = "luh2_baseline"
    ),
    class = "whep_driver_input_error"
  )

  p_frac_yr <- dplyr::mutate(p, year = .data$year + 0.5)
  testthat::expect_error(
    whep::build_backcast_drivers(p_frac_yr, candidates = "luh2_baseline"),
    "integer-valued"
  )

  # Non-numeric, Inf, and NaN covariates
  p_chr <- dplyr::mutate(p, luh2_cropland = as.character(.data$luh2_cropland))
  testthat::expect_error(
    whep::build_backcast_drivers(p_chr, candidates = "luh2_baseline"),
    class = "whep_driver_input_error"
  )
  p_inf <- p
  p_inf$luh2_cropland[[1L]] <- Inf
  testthat::expect_error(
    whep::build_backcast_drivers(p_inf, candidates = "luh2_baseline"),
    class = "whep_driver_input_error"
  )
  p_nan <- p
  p_nan$luh2_cropland[[1L]] <- NaN
  testthat::expect_error(
    whep::build_backcast_drivers(p_nan, candidates = "luh2_baseline"),
    class = "whep_driver_input_error"
  )

  # Invalid option domains and bounds
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "luh2_baseline",
      options = list(domain = "forest")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "anchor_backcast",
      options = list(anchor_interp = "spline")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "luh2_baseline",
      options = list(format = "matrix")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "per_capita_land",
      options = list(pop_elasticity = 1.5)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "grazing_driver",
      options = list(grazing_yield_exp = -0.1)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "hist_trend_model_var",
      options = list(trend_half_life = 0)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "hist_trend_model_var",
      options = list(trend_prior_sd = 0)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "grazing_driver",
      options = list(grazing_weights = c(1, 1))
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "grazing_driver",
      options = list(grazing_weights = c(foo = 1))
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "luh2_baseline",
      options = list(cropland_col = "")
    ),
    class = "whep_driver_input_error"
  )
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "luh2_baseline",
      options = list(ref_col = "missing_ref")
    ),
    class = "whep_driver_input_error"
  )
  # Explicit population_col aborts if missing even when per_capita_land is not requested
  testthat::expect_error(
    whep::build_backcast_drivers(
      p,
      candidates = "grazing_driver",
      options = list(population_col = "no_such_pop")
    ),
    class = "whep_driver_input_error"
  )

  # benchmark_driver_candidates input/option guards
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      p,
      value,
      drivers = list(),
      candidates = "luh2_baseline"
    ),
    "data frame"
  )
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      p,
      value,
      candidates = "luh2_baseline",
      options = list(driver_options = "bad")
    ),
    "named list"
  )
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      p,
      value,
      candidates = "luh2_baseline",
      options = list(use_driver_sd = "yes")
    ),
    "TRUE or FALSE"
  )
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      p,
      value,
      candidates = "luh2_baseline",
      options = list(baseline = 123)
    ),
    "single candidate name"
  )

  # Duplicate keys in long, wide, and raw drivers abort
  drv_l <- whep::build_backcast_drivers(p, candidates = "luh2_baseline")
  drv_w <- whep::build_backcast_drivers(
    p,
    candidates = "luh2_baseline",
    options = list(format = "wide")
  )
  drv_r <- dplyr::select(p, -"value")
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      p,
      value,
      drivers = dplyr::bind_rows(drv_l, drv_l[1L, ]),
      candidates = "luh2_baseline"
    ),
    "Duplicate"
  )
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      p,
      value,
      drivers = dplyr::bind_rows(drv_w, drv_w[1L, ]),
      candidates = "luh2_baseline"
    ),
    "Duplicate"
  )
  testthat::expect_error(
    whep::benchmark_driver_candidates(
      p,
      value,
      drivers = dplyr::bind_rows(drv_r, drv_r[1L, ]),
      candidates = "luh2_baseline"
    ),
    "Duplicate"
  )
})

testthat::test_that("benchmark_driver_candidates covers .by = NULL, baseline = NULL, wide/long sd options, restricted drivers, data.table drivers, and zero-MAE delta", {
  yrs <- 1951L:1970L
  t_idx <- seq_along(yrs) - 1L
  p <- tibble::tibble(
    polity_code = rep("ESP-1800-2025", length(yrs)),
    year = yrs,
    luh2_cropland = 100 * exp(0.01 * t_idx),
    population = 200 * exp(0.02 * t_idx),
    value = 250 * exp(0.015 * t_idx)
  )

  # 1. .by = NULL + explicit baseline = NULL
  bm_null <- whep::benchmark_driver_candidates(
    dplyr::select(p, -"polity_code"),
    value,
    .by = NULL,
    candidates = c("luh2_baseline", "per_capita_land"),
    options = list(
      scenarios = "backcast",
      backcast_len = 5L,
      baseline = NULL,
      seed = 1L
    )
  )
  testthat::expect_identical(nrow(bm_null$summary), 2L)
  testthat::expect_true(all(is.na(bm_null$delta_vs_baseline$baseline)))
  testthat::expect_true(all(is.na(
    bm_null$delta_vs_baseline$delta_mean_mae_log
  )))

  # 2. Pre-built long without driver_sd_log and wide with use_driver_sd = FALSE vs TRUE
  drv_l <- whep::build_backcast_drivers(
    p,
    candidates = c("luh2_baseline", "hist_trend_model_var")
  )
  drv_l_nosd <- dplyr::select(drv_l, -"driver_sd_log")
  bm_nosd_col <- whep::benchmark_driver_candidates(
    p,
    value,
    drivers = drv_l_nosd,
    candidates = c("luh2_baseline", "hist_trend_model_var"),
    options = list(scenarios = "backcast", backcast_len = 5L, seed = 2L)
  )
  testthat::expect_identical(nrow(bm_nosd_col$summary), 2L)

  drv_w <- whep::build_backcast_drivers(
    p,
    candidates = c("luh2_baseline", "hist_trend_model_var"),
    options = list(format = "wide")
  )
  bm_w_sd <- whep::benchmark_driver_candidates(
    p,
    value,
    drivers = drv_w,
    candidates = c("luh2_baseline", "hist_trend_model_var"),
    options = list(
      scenarios = "backcast",
      backcast_len = 5L,
      use_driver_sd = TRUE,
      seed = 2L
    )
  )
  bm_w_nosd <- whep::benchmark_driver_candidates(
    p,
    value,
    drivers = drv_w,
    candidates = c("luh2_baseline", "hist_trend_model_var"),
    options = list(
      scenarios = "backcast",
      backcast_len = 5L,
      use_driver_sd = FALSE,
      seed = 2L
    )
  )
  testthat::expect_gt(
    bm_w_sd$summary$mean_width_log[
      bm_w_sd$summary$candidate == "hist_trend_model_var"
    ],
    bm_w_nosd$summary$mean_width_log[
      bm_w_nosd$summary$candidate == "hist_trend_model_var"
    ]
  )

  # 3. Restricted drivers with public data propagate provenance to all 5 tables (non-empty & empty)
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  drv_rest <- whep::whep_carry_access(drv_l, tag)
  bm_rest <- whep::benchmark_driver_candidates(
    p,
    value,
    drivers = drv_rest,
    candidates = "luh2_baseline",
    options = list(scenarios = "backcast", backcast_len = 5L, seed = 1L)
  )
  bm_rest_empty <- whep::benchmark_driver_candidates(
    p[0L, ],
    value,
    drivers = drv_rest,
    candidates = "luh2_baseline"
  )
  for (tbl in c(bm_rest, bm_rest_empty)) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
  }

  # 4. data.table drivers (long, wide, raw) are never mutated
  for (d_dt in list(
    data.table::as.data.table(drv_l),
    data.table::as.data.table(drv_w),
    data.table::as.data.table(dplyr::select(p, -"value"))
  )) {
    snap <- serialize(d_dt, NULL)
    whep::benchmark_driver_candidates(
      p,
      value,
      drivers = d_dt,
      candidates = "luh2_baseline",
      options = list(scenarios = "backcast", backcast_len = 5L, seed = 1L)
    )
    testthat::expect_identical(serialize(d_dt, NULL), snap)
  }

  # 5. .drv_build_delta handles zero baseline MAE without Inf or NaN
  sum_zero <- tibble::tribble(
    ~scenario,  ~candidate,        ~mean_mae_log, ~med_mae_log, ~med_mase, ~mean_crps,
    "backcast", "luh2_baseline",   0,             0,            0,         0,
    "backcast", "per_capita_land", 0.1,           0.1,          0.5,       0.05
  )
  cap_zero <- tibble::tribble(
    ~scenario,  ~candidate,        ~horizon_cap,
    "backcast", "luh2_baseline",   10L,
    "backcast", "per_capita_land", 8L
  )
  d_zero <- whep:::.drv_build_delta(sum_zero, cap_zero, "luh2_baseline")
  testthat::expect_equal(
    d_zero$rel_mae_change_pct[d_zero$candidate == "luh2_baseline"],
    0
  )
  testthat::expect_true(
    is.na(d_zero$rel_mae_change_pct[d_zero$candidate == "per_capita_land"])
  )
  testthat::expect_false(any(is.infinite(d_zero$rel_mae_change_pct)))
  testthat::expect_false(any(is.nan(d_zero$rel_mae_change_pct)))
})

testthat::test_that(".drv_mask_train_col masks identically on contiguous and non-contiguous series_info", {
  p_elig <- drv_make_synthetic_panel(
    yrs = 1951L:1980L,
    polities = c("ESP-1800-2025", "FRA-1800-2025")
  )
  # Include zero and NA observations inside an eligible series, plus an
  # ineligible short series that must remain unmasked.
  p_elig$value[p_elig$polity_code == "ESP-1800-2025" & p_elig$year == 1953L] <-
    0
  p_elig$value[p_elig$polity_code == "FRA-1800-2025" & p_elig$year == 1965L] <-
    NA_real_
  p_short <- drv_make_synthetic_panel(
    yrs = 1973L:1980L,
    polities = "PRT-1800-2025"
  )
  sorted <- dplyr::bind_rows(p_elig, p_short) |>
    dplyr::arrange(.data$polity_code, .data$year)

  # Interleave polities by year (preserving chronological order within series)
  # so .bm_prepare_series_info() takes the contiguous = FALSE path.
  interleaved <- sorted |>
    dplyr::arrange(.data$year, .data$polity_code)
  ord_to_sorted <- order(interleaved$polity_code, interleaved$year)

  opt <- list(
    short_len = 4L,
    long_len = 8L,
    backcast_len = 6L,
    mnar_len = 5L,
    min_obs = 12L,
    model_options = list()
  )
  si_contig <- whep:::.bm_prepare_series_info(
    sorted,
    "value",
    "polity_code",
    opt
  )
  si_noncontig <- whep:::.bm_prepare_series_info(
    interleaved,
    "value",
    "polity_code",
    opt
  )

  testthat::expect_true(isTRUE(si_contig$contiguous))
  testthat::expect_null(si_contig$pos_by_series)
  testthat::expect_false(isTRUE(si_noncontig$contiguous))
  testthat::expect_false(is.null(si_noncontig$pos_by_series))

  for (sc in c("backcast", "short_interior", "long_interior", "mnar_trough")) {
    mask_len <- whep:::.bm_scenario_len(sc, opt)
    masked_c <- whep:::.drv_mask_train_col(sorted, si_contig, sc, "value", opt)
    masked_nc <- whep:::.drv_mask_train_col(
      interleaved,
      si_noncontig,
      sc,
      "value",
      opt
    )

    testthat::expect_identical(masked_c, masked_nc[ord_to_sorted])

    # Each eligible series masks exactly mask_len positive rows; short series
    # masks zero rows.
    for (pol in c("ESP-1800-2025", "FRA-1800-2025")) {
      idx <- which(sorted$polity_code == pol)
      was_pos <- is.finite(sorted$value[idx]) & sorted$value[idx] > 0
      now_na <- is.na(masked_c[idx])
      testthat::expect_identical(sum(was_pos & now_na), mask_len)
      testthat::expect_identical(
        masked_c[idx][!now_na],
        sorted$value[idx][!now_na]
      )
    }
    short_idx <- which(sorted$polity_code == "PRT-1800-2025")
    testthat::expect_identical(masked_c[short_idx], sorted$value[short_idx])
  }

  # All-ineligible contiguous panel returns values untouched
  opt_hi <- utils::modifyList(opt, list(min_obs = 100L))
  testthat::expect_identical(
    whep:::.drv_mask_train_col(sorted, si_contig, "backcast", "value", opt_hi),
    as.numeric(sorted$value)
  )
})

testthat::test_that("benchmark_driver_candidates does not leak held-out targets into target-aware drivers", {
  p_base <- drv_make_synthetic_panel(
    yrs = 1941L:1980L,
    polities = c("ESP-1800-2025", "FRA-1800-2025")
  )
  # Keep historical anchor fixed at 1941 only; leave other masked years
  # unanchored so any unmasked target leak immediately perturbs anchor_backcast.
  p_base$anchor_value <- ifelse(p_base$year == 1941L, p_base$value, NA_real_)

  # Test each scenario independently, perturbing ONLY that scenario's held-out
  # target rows by 50x while keeping all training rows, anchor_value, and
  # covariates identical.
  cases <- list(
    list(scenario = "backcast", shock_yrs = 1941L:1950L),
    list(scenario = "short_interior", shock_yrs = 1959L:1962L)
  )

  for (cs in cases) {
    p_shock <- p_base
    hit <- p_shock$year %in% cs$shock_yrs
    p_shock$value[hit] <- p_shock$value[hit] * 50

    bm_opts <- list(
      scenarios = cs$scenario,
      backcast_len = 10L,
      short_len = 4L,
      seed = 42L
    )
    bm_base <- whep::benchmark_driver_candidates(
      data = p_base,
      value_col = value,
      drivers = NULL,
      time_col = year,
      .by = "polity_code",
      candidates = c("anchor_backcast", "hist_trend_model_var"),
      options = bm_opts
    )
    bm_shock <- whep::benchmark_driver_candidates(
      data = p_shock,
      value_col = value,
      drivers = NULL,
      time_col = year,
      .by = "polity_code",
      candidates = c("anchor_backcast", "hist_trend_model_var"),
      options = bm_opts
    )

    ce_base <- bm_base$cell_errors |>
      dplyr::arrange(
        .data$scenario,
        .data$candidate,
        .data$polity_code,
        .data$year
      )
    ce_shock <- bm_shock$cell_errors |>
      dplyr::arrange(
        .data$scenario,
        .data$candidate,
        .data$polity_code,
        .data$year
      )

    # Sanity check: the held-out target truths genuinely changed by 50x
    testthat::expect_equal(
      ce_shock$truth,
      ce_base$truth * 50,
      tolerance = 1e-12
    )

    # Leakage-freedom invariant: estimates and sd_log depend strictly on
    # unmasked training rows and covariates, never on held-out target truths.
    testthat::expect_identical(ce_shock$estimate, ce_base$estimate)
    testthat::expect_identical(ce_shock$sd_log, ce_base$sd_log)
  }
})
