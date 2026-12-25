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
