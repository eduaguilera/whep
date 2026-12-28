bm_growth_panel <- function(n_series = 8L, yrs = 2001:2025, rate = 0.06) {
  t_idx <- seq_along(yrs) - 1L
  codes <- sprintf("P%02d", seq_len(n_series))
  n_t <- length(yrs)
  vals <- numeric(n_series * n_t)

  for (i in seq_len(n_series)) {
    base_level <- 60 + 25 * i
    wave <- 0.03 * sin(0.6 * t_idx + i)
    series_vals <- base_level * exp(rate * t_idx + wave)
    trough_pos <- seq.int(9L, 13L)
    series_vals[trough_pos] <- series_vals[trough_pos] * 0.45
    idx <- seq.int((i - 1L) * n_t + 1L, i * n_t)
    vals[idx] <- series_vals
  }

  tibble::tibble(
    polity_code = rep(codes, each = n_t),
    region = rep("R1", n_series * n_t),
    year = rep(yrs, times = n_series),
    value = vals
  )
}

bm_heavy_tailed_split_panel <- function(
  n_series = 24L,
  yrs = 2001:2024,
  seed = 99L
) {
  withr::with_preserve_seed({
    set.seed(seed)
    n_t <- length(yrs)
    codes <- sprintf("C%02d", seq_len(n_series))
    vals <- numeric(n_series * n_t)
    for (i in seq_len(n_series)) {
      shocks <- 0.08 * stats::rt(n_t - 1L, df = 3)
      log_y <- log(100 + 10 * i) + c(0, cumsum(shocks))
      idx <- seq.int((i - 1L) * n_t + 1L, i * n_t)
      vals[idx] <- exp(log_y)
    }

    tibble::tibble(
      polity_code = rep(codes, each = n_t),
      region = rep("R1", n_series * n_t),
      year = rep(yrs, times = n_series),
      value = vals
    )
  })
}

testthat::test_that("benchmark_panel_model returns complete typed structure", {
  df <- bm_growth_panel(n_series = 6L, yrs = 2001:2025, rate = 0.05)

  bench <- benchmark_panel_model(
    data = df,
    value_col = value,
    time_col = year,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log", "carry_last"),
    options = list(
      scenarios = c(
        "short_interior",
        "long_interior",
        "backcast",
        "mnar_trough"
      ),
      level = 0.90,
      tolerance_log = 0.25
    )
  )

  testthat::expect_s3_class(bench, "whep_panel_benchmark")
  testthat::expect_identical(
    names(bench),
    c("summary", "by_distance", "horizon_caps", "cell_errors")
  )

  testthat::expect_s3_class(bench$summary, "tbl_df")
  testthat::expect_equal(nrow(bench$summary), 12L)
  testthat::expect_identical(
    names(bench$summary),
    c(
      "scenario",
      "method",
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
  )
  testthat::expect_type(bench$summary$n_cells, "integer")
  testthat::expect_type(bench$summary$n_series, "integer")
  testthat::expect_true(all(bench$summary$n_series == 6L))

  expected_ord <- bench$summary |>
    dplyr::arrange(.data$scenario, .data$mean_mae_log)
  testthat::expect_equal(bench$summary, expected_ord)

  ssm_rows <- bench$summary |> dplyr::filter(.data$method == "ssm_local")
  det_rows <- bench$summary |> dplyr::filter(.data$method != "ssm_local")
  testthat::expect_true(all(is.finite(ssm_rows$coverage)))
  testthat::expect_true(all(ssm_rows$coverage >= 0 & ssm_rows$coverage <= 1))
  testthat::expect_true(all(is.finite(ssm_rows$mean_width_log)))
  testthat::expect_true(all(ssm_rows$mean_width_log > 0))
  testthat::expect_true(all(is.na(det_rows$coverage)))
  testthat::expect_true(all(is.na(det_rows$mean_width_log)))
  testthat::expect_equal(det_rows$mean_crps, det_rows$mean_mae_log)

  mnar_rows <- bench$summary |> dplyr::filter(.data$scenario == "mnar_trough")
  testthat::expect_true(all(mnar_rows$med_bias_log > 0.2))

  testthat::expect_s3_class(bench$by_distance, "tbl_df")
  testthat::expect_identical(
    names(bench$by_distance),
    c(
      "scenario",
      "method",
      "distance",
      "n_cells",
      "med_abs_log_err",
      "rms_log_err",
      "coverage",
      "within_tolerance"
    )
  )
  testthat::expect_type(bench$by_distance$distance, "integer")
  testthat::expect_type(bench$by_distance$within_tolerance, "logical")

  testthat::expect_s3_class(bench$horizon_caps, "tbl_df")
  testthat::expect_identical(
    names(bench$horizon_caps),
    c("scenario", "method", "horizon_cap")
  )
  testthat::expect_equal(nrow(bench$horizon_caps), 12L)
  testthat::expect_type(bench$horizon_caps$horizon_cap, "integer")
  testthat::expect_true(all(bench$horizon_caps$horizon_cap >= 0L))

  testthat::expect_s3_class(bench$cell_errors, "tbl_df")
  testthat::expect_identical(
    names(bench$cell_errors),
    c(
      "scenario",
      "method",
      "polity_code",
      "year",
      "gap_position",
      "distance",
      "truth",
      "estimate",
      "sd_log",
      "abs_log_err",
      "std_err",
      "covered"
    )
  )
  ssm_cells <- bench$cell_errors |> dplyr::filter(.data$method == "ssm_local")
  testthat::expect_equal(
    ssm_cells$std_err,
    ssm_cells$abs_log_err / ssm_cells$sd_log
  )
})

testthat::test_that("seed makes subsampling deterministic and preserves RNG", {
  df <- bm_growth_panel(n_series = 10L, yrs = 2001:2022)

  set.seed(12345L)
  seed_before <- .Random.seed
  next_expected <- withr::with_preserve_seed({
    stats::runif(3L)
  })

  b1 <- benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(
      scenarios = c("short_interior", "backcast"),
      max_series = 4L,
      seed = 77L
    )
  )

  testthat::expect_identical(.Random.seed, seed_before)
  testthat::expect_identical(stats::runif(3L), next_expected)

  b2 <- benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(
      scenarios = c("short_interior", "backcast"),
      max_series = 4L,
      seed = 77L
    )
  )
  testthat::expect_identical(b1, b2)
  testthat::expect_true(all(b1$summary$n_series == 4L))
})

testthat::test_that("ssm_peer beats carry_last on shared-growth backcast", {
  yrs <- 2001:2025
  t_idx <- seq_along(yrs) - 1L
  codes <- paste0("C", seq_len(8L))
  n_t <- length(yrs)
  vals <- numeric(length(codes) * n_t)
  for (i in seq_along(codes)) {
    base_lvl <- 50 + 30 * i
    idx <- seq.int((i - 1L) * n_t + 1L, i * n_t)
    vals[idx] <- base_lvl * exp(0.08 * t_idx)
  }

  df <- tibble::tibble(
    polity_code = rep(codes, each = n_t),
    region = rep("R1", length(codes) * n_t),
    year = rep(yrs, times = length(codes)),
    value = vals
  )

  bench <- benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c("ssm_peer", "carry_last"),
    options = list(
      scenarios = "backcast",
      backcast_len = 8L,
      tolerance_log = 0.25,
      model_options = list(peer_by = "region", peer_min_donors = 3L)
    )
  )

  peer_row <- bench$summary |> dplyr::filter(.data$method == "ssm_peer")
  carry_row <- bench$summary |> dplyr::filter(.data$method == "carry_last")

  testthat::expect_lt(peer_row$mean_mae_log, carry_row$mean_mae_log * 0.65)
  testthat::expect_lt(peer_row$med_mase, carry_row$med_mase * 0.65)

  cap_peer <- bench$horizon_caps |>
    dplyr::filter(.data$method == "ssm_peer") |>
    dplyr::pull("horizon_cap")
  cap_carry <- bench$horizon_caps |>
    dplyr::filter(.data$method == "carry_last") |>
    dplyr::pull("horizon_cap")
  testthat::expect_gt(cap_peer, cap_carry)
})

testthat::test_that("calibrate_panel_sd improves held-out 90% coverage", {
  full_df <- bm_heavy_tailed_split_panel(
    n_series = 36L,
    yrs = 2001:2024,
    seed = 2026L
  )
  all_codes <- unique(full_df$polity_code)
  train_codes <- all_codes[1:18]
  test_codes <- all_codes[19:36]

  train_df <- full_df |> dplyr::filter(.data$polity_code %in% train_codes)
  test_df <- full_df |> dplyr::filter(.data$polity_code %in% test_codes)

  bench_train <- benchmark_panel_model(
    train_df,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(
      scenarios = c("short_interior", "long_interior", "backcast"),
      short_len = 4L,
      long_len = 8L,
      backcast_len = 6L,
      level = 0.90
    )
  )

  cal <- calibrate_panel_sd(bench_train, level = 0.90, min_cells = 10L)

  testthat::expect_s3_class(cal, "tbl_df")
  testthat::expect_identical(
    names(cal),
    c(
      "method",
      "gap_position",
      "n_cells",
      "scale_factor",
      "rel_sd",
      "raw_coverage",
      "calibrated_coverage"
    )
  )

  cal_ssm <- cal |> dplyr::filter(.data$method == "ssm_local")
  cal_det <- cal |> dplyr::filter(.data$method == "interp_log")

  testthat::expect_true(all(is.finite(cal_ssm$scale_factor)))
  testthat::expect_true(all(
    cal_ssm$scale_factor >= 0.5 & cal_ssm$scale_factor <= 4.0
  ))
  testthat::expect_true(all(is.na(cal_ssm$rel_sd)))

  testthat::expect_true(all(is.na(cal_det$scale_factor)))
  testthat::expect_true(all(is.finite(cal_det$rel_sd)))
  testthat::expect_true(all(cal_det$rel_sd > 0))

  masked_test <- test_df
  is_mask <- masked_test$year %in% c(2001:2006, 2011:2016)
  truth_vec <- masked_test$value[is_mask]
  masked_test$value[is_mask] <- NA_real_

  raw_ssm <- impute_whep_panel(
    masked_test,
    value,
    .by = "polity_code",
    method = "ssm_local",
    options = list(level = 0.90)
  )
  cal_ssm_imp <- impute_whep_panel(
    masked_test,
    value,
    .by = "polity_code",
    method = "ssm_local",
    options = list(level = 0.90, sd_scale = cal_ssm)
  )

  cov_raw <- mean(
    truth_vec >= raw_ssm$lower[is_mask] & truth_vec <= raw_ssm$upper[is_mask]
  )
  cov_cal <- mean(
    truth_vec >= cal_ssm_imp$lower[is_mask] &
      truth_vec <= cal_ssm_imp$upper[is_mask]
  )

  testthat::expect_lt(abs(cov_cal - 0.90), abs(cov_raw - 0.90))

  cal_det_imp <- impute_whep_panel(
    masked_test,
    value,
    .by = "polity_code",
    method = "interp_log",
    options = list(level = 0.90, sd_scale = cal_det)
  )
  testthat::expect_true(all(is.finite(cal_det_imp$sd_log[is_mask])))
  testthat::expect_true(all(is.finite(cal_det_imp$lower[is_mask])))
  testthat::expect_true(all(is.finite(cal_det_imp$upper[is_mask])))
  cov_det <- mean(
    truth_vec >= cal_det_imp$lower[is_mask] &
      truth_vec <= cal_det_imp$upper[is_mask]
  )
  testthat::expect_gt(cov_det, 0.70)
  testthat::expect_lte(cov_det, 1.0)
})

testthat::test_that("calibrate_panel_sd respects min_cells fallback", {
  df <- bm_growth_panel(n_series = 2L, yrs = 2001:2020)
  bench <- benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(scenarios = "short_interior", short_len = 3L)
  )

  cal <- calibrate_panel_sd(bench, level = 0.90, min_cells = 10L)
  ssm_row <- cal |> dplyr::filter(.data$method == "ssm_local")
  det_row <- cal |> dplyr::filter(.data$method == "interp_log")

  testthat::expect_equal(ssm_row$scale_factor, 1.0)
  testthat::expect_true(is.na(det_row$rel_sd))
})

testthat::test_that("empty or ineligible panels return clean zero-row output", {
  short_df <- tibble::tibble(
    polity_code = rep(c("A", "B"), each = 8L),
    year = rep(2010:2017, times = 2L),
    value = seq(100, 115, length.out = 16L)
  )

  bench_short <- benchmark_panel_model(
    short_df,
    value,
    .by = "polity_code",
    options = list(min_obs = 12L)
  )

  testthat::expect_s3_class(bench_short, "whep_panel_benchmark")
  testthat::expect_equal(nrow(bench_short$summary), 0L)
  testthat::expect_equal(nrow(bench_short$by_distance), 0L)
  testthat::expect_equal(nrow(bench_short$horizon_caps), 0L)
  testthat::expect_equal(nrow(bench_short$cell_errors), 0L)

  cal_empty <- calibrate_panel_sd(bench_short)
  testthat::expect_s3_class(cal_empty, "tbl_df")
  testthat::expect_equal(nrow(cal_empty), 0L)

  empty_df <- short_df[0L, ]
  bench_empty <- benchmark_panel_model(empty_df, value, .by = "polity_code")
  testthat::expect_s3_class(bench_empty, "whep_panel_benchmark")
  testthat::expect_equal(nrow(bench_empty$summary), 0L)
})

testthat::test_that("invalid inputs abort with informative errors", {
  df <- bm_growth_panel(n_series = 3L, yrs = 2001:2020)

  testthat::expect_error(
    benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      options = list(scenarios = "not_a_scenario")
    )
  )

  testthat::expect_error(
    benchmark_panel_model(
      df,
      missing_col,
      .by = "polity_code"
    ),
    "not found"
  )

  testthat::expect_error(
    benchmark_panel_model(
      df,
      value,
      .by = "missing_group"
    ),
    "not found"
  )

  testthat::expect_error(
    benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      methods = "unknown_method"
    )
  )

  testthat::expect_error(
    benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      options = list(unknown_opt = 1L)
    ),
    "Unknown option"
  )

  testthat::expect_error(
    calibrate_panel_sd(list(cell_errors = tibble::tibble())),
    "whep_panel_benchmark"
  )
})

testthat::test_that("benchmark_panel_model and calibrate_panel_sd preserve inputs", {
  base_df <- bm_growth_panel(n_series = 4L, yrs = 2001:2020, rate = 0.04)
  unsorted_df <- base_df[rev(seq_len(nrow(base_df))), ]

  converters <- list(
    tbl = tibble::as_tibble,
    df = as.data.frame,
    dt = data.table::as.data.table
  )

  ref_sum <- NULL
  for (nm in names(converters)) {
    conv <- converters[[nm]]
    x_in <- conv(unserialize(serialize(unsorted_df, NULL)))
    snap_x <- serialize(x_in, NULL)

    bench <- benchmark_panel_model(
      x_in,
      value,
      .by = "polity_code",
      methods = c("ssm_local", "interp_log"),
      options = list(scenarios = "short_interior", seed = 1L)
    )
    testthat::expect_identical(serialize(x_in, NULL), snap_x)
    testthat::expect_true("polity_code" %in% names(bench$cell_errors))
    if (is.null(ref_sum)) {
      ref_sum <- bench$summary
    } else {
      testthat::expect_equal(bench$summary, ref_sum, tolerance = 1e-12)
    }

    snap_bench <- serialize(bench, NULL)
    calibrate_panel_sd(bench, level = 0.90, min_cells = 5L)
    testthat::expect_identical(serialize(bench, NULL), snap_bench)
  }
})

testthat::test_that("monotone_cubic and kalman_llt beat linear on smooth nonlinear trajectories", {
  yrs <- 2001:2024
  t_idx <- seq_along(yrs) - 1L
  codes <- sprintf("N%02d", seq_len(6L))
  n_t <- length(yrs)
  vals <- numeric(length(codes) * n_t)
  for (i in seq_along(codes)) {
    scale_i <- 0.8 + 0.1 * i
    # Smooth nonlinear logistic + quadratic curvature
    traj <- scale_i *
      (60 + 220 / (1 + exp(-0.30 * (t_idx - 11))) + 0.6 * t_idx^2)
    idx <- seq.int((i - 1L) * n_t + 1L, i * n_t)
    vals[idx] <- traj
  }

  df <- tibble::tibble(
    polity_code = rep(codes, each = n_t),
    region = rep("R1", length(codes) * n_t),
    year = rep(yrs, times = length(codes)),
    value = vals
  )

  # Verify Policy 8 observed-value fidelity (denoise_observed = FALSE) directly
  masked <- df
  mask_rows <- masked$year %in% 2010:2014
  masked$value[mask_rows] <- NA_real_
  for (m in c("monotone_cubic", "kalman_llt", "donor_share", "leave_open")) {
    imp <- impute_whep_panel(
      masked,
      value,
      .by = "polity_code",
      method = m,
      options = list(donor_options = list(min_donors = 3L))
    )
    testthat::expect_identical(imp$value[!mask_rows], df$value[!mask_rows])
  }

  bench <- benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c(
      "kalman_llt",
      "monotone_cubic",
      "donor_share",
      "interp_linear",
      "leave_open"
    ),
    options = list(
      scenarios = c("short_interior", "long_interior", "backcast"),
      short_len = 5L,
      long_len = 8L,
      backcast_len = 6L,
      model_options = list(donor_options = list(min_donors = 3L))
    )
  )

  for (sc in c("short_interior", "long_interior")) {
    s_sub <- bench$summary |> dplyr::filter(.data$scenario == sc)
    mae_lin <- s_sub$mean_mae_log[s_sub$method == "interp_linear"]
    mae_mc <- s_sub$mean_mae_log[s_sub$method == "monotone_cubic"]
    mae_kl <- s_sub$mean_mae_log[s_sub$method == "kalman_llt"]
    testthat::expect_lt(mae_mc, mae_lin * 0.5)
    testthat::expect_lt(mae_kl, mae_lin * 0.5)

    # All six series differ only by a constant multiplicative factor, so
    # log-scale kalman_llt must achieve identical MAE across every series
    # (regression guard for StructTS L-BFGS-B crashing on default init, #1823).
    kl_by_series <- bench$cell_errors |>
      dplyr::filter(.data$scenario == sc, .data$method == "kalman_llt") |>
      dplyr::summarise(
        mae = mean(.data$abs_log_err),
        .by = "polity_code"
      ) |>
      dplyr::pull("mae")
    testthat::expect_lt(max(kl_by_series) - min(kl_by_series), 1e-4)
  }

  # Backcast: kalman_llt beats linear with valid probabilistic coverage
  bc <- bench$summary |> dplyr::filter(.data$scenario == "backcast")
  testthat::expect_lt(
    bc$mean_mae_log[bc$method == "kalman_llt"],
    bc$mean_mae_log[bc$method == "interp_linear"] * 0.5
  )
  testthat::expect_true(is.finite(bc$coverage[bc$method == "kalman_llt"]))

  # donor_share fills via K-fold out-of-fold donors with finite MAE
  dnr_rows <- bench$summary |> dplyr::filter(.data$method == "donor_share")
  testthat::expect_true(all(is.finite(dnr_rows$mean_mae_log)))

  # leave_open produces clean NA_real_ (never NaN) and horizon_cap == 0L
  lo_rows <- bench$summary |> dplyr::filter(.data$method == "leave_open")
  testthat::expect_true(all(is.na(lo_rows$mean_mae_log)))
  testthat::expect_false(any(is.nan(lo_rows$mean_mae_log)))
  testthat::expect_false(any(is.nan(lo_rows$mean_crps)))
  lo_caps <- bench$horizon_caps |> dplyr::filter(.data$method == "leave_open")
  testthat::expect_true(all(lo_caps$horizon_cap == 0L))

  # calibrate_panel_sd handles all new methods cleanly
  cal <- calibrate_panel_sd(bench, level = 0.90, min_cells = 5L)
  kl_cal <- cal |> dplyr::filter(.data$method == "kalman_llt")
  mc_cal <- cal |> dplyr::filter(.data$method == "monotone_cubic")
  lo_cal <- cal |> dplyr::filter(.data$method == "leave_open")
  testthat::expect_true(all(is.finite(kl_cal$scale_factor)))
  testthat::expect_true(all(is.finite(mc_cal$rel_sd)))
  testthat::expect_true(all(lo_cal$n_cells == 0L))
})

testthat::test_that("max_series subsetting matches full-panel imputation with natural gaps", {
  df <- bm_growth_panel(n_series = 12L, yrs = 2001:2024, rate = 0.04)
  # Introduce natural gaps in unselected series to verify strict independence.
  df$value[
    df$polity_code %in% c("P01", "P05", "P11") & df$year %in% 2010:2012
  ] <-
    NA_real_

  b_sub <- benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(
      scenarios = "short_interior",
      max_series = 4L,
      seed = 11L
    )
  )
  kept <- unique(b_sub$cell_errors$polity_code)
  b_ref <- benchmark_panel_model(
    df[df$polity_code %in% kept, , drop = FALSE],
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(
      scenarios = "short_interior",
      seed = 11L
    )
  )

  testthat::expect_equal(b_sub$summary, b_ref$summary, tolerance = 1e-12)
  testthat::expect_equal(
    b_sub$by_distance,
    b_ref$by_distance,
    tolerance = 1e-12
  )
  testthat::expect_equal(b_sub$horizon_caps, b_ref$horizon_caps)
  testthat::expect_equal(
    b_sub$cell_errors,
    b_ref$cell_errors,
    tolerance = 1e-12
  )
})

testthat::test_that("benchmark_panel_model and calibrate_panel_sd propagate provenance and handle NA groups", {
  df <- bm_growth_panel(n_series = 4L, yrs = 2001:2020, rate = 0.04) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()

  bench <- benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(scenarios = "short_interior", seed = 1L)
  )
  for (nm in c("summary", "by_distance", "horizon_caps", "cell_errors")) {
    testthat::expect_equal(whep::whep_data_access(bench[[nm]]), "restricted")
    testthat::expect_null(attr(bench[[nm]], ".internal.selfref"))
  }

  snap_b <- serialize(bench, NULL)
  cal <- calibrate_panel_sd(bench, level = 0.90, min_cells = 5L)
  testthat::expect_identical(serialize(bench, NULL), snap_b)
  testthat::expect_equal(whep::whep_data_access(cal), "restricted")

  # NA gap_position in cell_errors does not crash group boundary detection.
  b_na <- bench
  b_na$cell_errors$gap_position[1L] <- NA_character_
  cal_na <- calibrate_panel_sd(b_na, level = 0.90, min_cells = 5L)
  testthat::expect_true(anyNA(cal_na$gap_position))
})

testthat::test_that("benchmark_panel_model supports .by = NULL, multi-col .by, custom time_col, and deduplication", {
  yrs <- seq.int(2001L, 2020L)
  t_idx <- seq_along(yrs) - 1L
  single_df <- tibble::tibble(
    yr = yrs,
    val = 100 * exp(0.04 * t_idx)
  )

  b_null <- whep::benchmark_panel_model(
    single_df,
    val,
    time_col = yr,
    .by = NULL,
    methods = c("interp_log", "interp_log", "carry_last"),
    options = list(
      scenarios = c("short_interior", "short_interior", "backcast"),
      short_len = 3L,
      backcast_len = 4L
    )
  )
  testthat::expect_identical(nrow(b_null$summary), 4L)
  testthat::expect_true(all(b_null$summary$n_series == 1L))
  testthat::expect_true("yr" %in% names(b_null$cell_errors))
  testthat::expect_false("polity_code" %in% names(b_null$cell_errors))

  # Distance counts sum to summary n_cells and exact RMS/median reconcile
  by_sm <- b_null$by_distance |>
    dplyr::summarise(
      dist_cells = sum(.data$n_cells),
      .by = c("scenario", "method")
    ) |>
    dplyr::left_join(b_null$summary, by = c("scenario", "method"))
  testthat::expect_identical(by_sm$dist_cells, by_sm$n_cells)

  ce_sub <- b_null$cell_errors |>
    dplyr::filter(
      .data$scenario == "backcast",
      .data$method == "carry_last",
      .data$distance == 2L
    )
  bd_sub <- b_null$by_distance |>
    dplyr::filter(
      .data$scenario == "backcast",
      .data$method == "carry_last",
      .data$distance == 2L
    )
  testthat::expect_equal(
    bd_sub$med_abs_log_err,
    stats::median(ce_sub$abs_log_err),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    bd_sub$rms_log_err,
    sqrt(mean(ce_sub$abs_log_err^2)),
    tolerance = 1e-14
  )

  # Multi-column .by with restricted provenance on both non-empty and 0-row
  multi_df <- tibble::tibble(
    polity_code = rep(c("ESP-1800-2025", "FRA-1919-2025"), each = length(yrs)),
    item_code = rep(c(10L, 20L), each = length(yrs)),
    year = rep(yrs, 2L),
    value = c(80 * exp(0.03 * t_idx), 120 * exp(0.02 * t_idx))
  ) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()

  b_multi <- whep::benchmark_panel_model(
    multi_df,
    value,
    .by = c("polity_code", "item_code"),
    methods = "interp_log",
    options = list(scenarios = "short_interior", short_len = 3L)
  )
  testthat::expect_true(all(
    c("polity_code", "item_code", "year") %in% names(b_multi$cell_errors)
  ))
  testthat::expect_identical(b_multi$summary$n_series, 2L)
  testthat::expect_identical(
    whep::whep_data_access(b_multi$cell_errors),
    "restricted"
  )

  b_empty <- whep::benchmark_panel_model(
    multi_df[0L, ],
    value,
    .by = c("polity_code", "item_code"),
    methods = "interp_log"
  )
  testthat::expect_identical(nrow(b_empty$summary), 0L)
  testthat::expect_true(all(
    c("polity_code", "item_code", "year") %in% names(b_empty$cell_errors)
  ))
  for (nm in c("summary", "by_distance", "horizon_caps", "cell_errors")) {
    testthat::expect_identical(
      whep::whep_data_access(b_empty[[nm]]),
      "restricted"
    )
  }
  cal_empty <- whep::calibrate_panel_sd(b_empty)
  testthat::expect_identical(nrow(cal_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(cal_empty), "restricted")
})

testthat::test_that("status_col exclusion, constant series naive scale, and leave_open-only medians behave cleanly", {
  yrs <- seq.int(2001L, 2020L)
  n_t <- length(yrs)
  df_st <- tibble::tibble(
    polity_code = rep(c("ELIG", "EXCL"), each = n_t),
    year = rep(yrs, 2L),
    value = c(rep(100, n_t), rep(100, n_t)),
    obs_status = c(
      rep("observed", n_t - 1L),
      NA_character_,
      rep("observed", 8L),
      rep("structural_zero", 4L),
      rep("published_zero", 4L),
      rep("not_applicable", 4L)
    )
  )

  # EXCL drops to 8 eligible observations (< min_obs = 12) so only ELIG runs;
  # constant value = 100 gives zero naive scale -> med_mase is NA (not Inf/NaN)
  b_const <- whep::benchmark_panel_model(
    df_st,
    value,
    .by = "polity_code",
    methods = c("interp_log", "carry_last"),
    options = list(
      scenarios = "short_interior",
      short_len = 3L,
      min_obs = 12L,
      model_options = list(status_col = "obs_status")
    )
  )
  testthat::expect_identical(unique(b_const$cell_errors$polity_code), "ELIG")
  testthat::expect_true(all(b_const$summary$n_series == 1L))
  testthat::expect_true(all(is.na(b_const$summary$med_mase)))
  testthat::expect_false(any(is.nan(b_const$summary$med_mase)))
  testthat::expect_equal(
    b_const$summary$mean_mae_log,
    c(0, 0),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    b_const$summary$med_bias_log,
    c(0, 0),
    tolerance = 1e-14
  )

  # leave_open alone exercises the all-NA branch in .bm_group_median()
  b_lo <- whep::benchmark_panel_model(
    df_st[df_st$polity_code == "ELIG", ],
    value,
    .by = "polity_code",
    methods = "leave_open",
    options = list(scenarios = "short_interior", short_len = 3L)
  )
  testthat::expect_identical(nrow(b_lo$summary), 1L)
  testthat::expect_true(is.na(b_lo$summary$mean_mae_log))
  testthat::expect_true(is.na(b_lo$summary$med_mae_log))
  testthat::expect_true(is.na(b_lo$summary$med_bias_log))
  testthat::expect_false(is.nan(b_lo$summary$mean_mae_log))
  testthat::expect_identical(b_lo$horizon_caps$horizon_cap, 0L)
})

testthat::test_that("mask geometry, peer-stratified folds, CRPS, and horizon-cap helpers satisfy exact invariants", {
  # Masking start positions and trough detection strictly avoid endpoints
  vals <- c(10, 100, 100, 100, 20, 22, 24, 100, 100, 100, 10)
  pos_idx <- seq_along(vals)
  testthat::expect_identical(
    whep:::.bm_select_mask_rows(pos_idx, vals, "backcast", 3L),
    c(1L, 2L, 3L)
  )
  testthat::expect_identical(
    whep:::.bm_select_mask_rows(pos_idx, vals, "short_interior", 3L),
    c(5L, 6L, 7L)
  )
  testthat::expect_identical(
    whep:::.bm_select_mask_rows(pos_idx, vals, "mnar_trough", 3L),
    c(5L, 6L, 7L)
  )

  # Fold assignment: single series and multi-peer stratification
  testthat::expect_identical(
    whep:::.bm_assign_folds("S1", c(S1 = "R1")),
    list("S1")
  )
  elig_ids <- sprintf("S%02d", seq_len(12L))
  peers <- stats::setNames(rep(c("R1", "R2"), each = 6L), elig_ids)
  folds <- whep:::.bm_assign_folds(elig_ids, peers, max_folds = 3L)
  testthat::expect_length(folds, 3L)
  testthat::expect_setequal(unlist(folds), elig_ids)
  testthat::expect_identical(sum(lengths(folds)), 12L)
  for (f_ids in folds) {
    tbl <- table(peers[f_ids])
    testthat::expect_identical(as.integer(tbl[["R1"]]), 2L)
    testthat::expect_identical(as.integer(tbl[["R2"]]), 2L)
  }

  # Non-contiguous .bm_prepare_series_info() matches contiguous counts
  uns_df <- tibble::tribble(
    ~polity_code, ~region, ~year, ~value,
    "A",          "R1",    2001L, 10,
    "B",          "R2",    2001L, 20,
    "A",          "R1",    2002L, 12,
    "B",          "R2",    2002L, 0
  )
  si <- whep:::.bm_prepare_series_info(
    uns_df,
    "value",
    "polity_code",
    list(model_options = list(peer_by = "region"))
  )
  testthat::expect_false(si$contiguous)
  testthat::expect_identical(si$n_pos, c(2L, 1L))
  testthat::expect_identical(unname(si$series_peer[c("A", "B")]), c("R1", "R2"))

  # Gaussian CRPS exact closed form, symmetry, and MAE fallback
  s_val <- 0.25
  crps_0 <- whep:::.bm_gaussian_crps(0, s_val)
  testthat::expect_equal(
    crps_0,
    s_val * (sqrt(2) - 1) / sqrt(pi),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    whep:::.bm_gaussian_crps(c(-0.4, 0.4), c(s_val, s_val)),
    rep(whep:::.bm_gaussian_crps(0.4, s_val), 2L),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    whep:::.bm_gaussian_crps(c(-0.3, 0.5, NA_real_), c(NA_real_, 0, 0.2)),
    c(0.3, 0.5, NA_real_),
    tolerance = 1e-14
  )

  # Horizon cap rules: empty, unsorted, gap, fail at 1, NA, empty by_distance
  testthat::expect_identical(
    whep:::.bm_calc_horizon_cap(integer(0), logical(0)),
    0L
  )
  testthat::expect_identical(
    whep:::.bm_calc_horizon_cap(c(3L, 1L, 2L), c(TRUE, TRUE, TRUE)),
    3L
  )
  testthat::expect_identical(
    whep:::.bm_calc_horizon_cap(c(1L, 3L), c(TRUE, TRUE)),
    1L
  )
  testthat::expect_identical(
    whep:::.bm_calc_horizon_cap(c(1L, 2L), c(FALSE, TRUE)),
    0L
  )
  testthat::expect_identical(
    whep:::.bm_calc_horizon_cap(c(1L, 2L), c(TRUE, NA)),
    1L
  )

  # .bm_build_by_distance() with invalid/NA distances returns 0 rows & cap = 0
  bad_dt <- data.table::data.table(
    scenario = "backcast",
    method = "interp_log",
    distance = c(0L, NA_integer_),
    abs_log_err = c(0.1, 0.2),
    covered = c(NA, NA)
  )
  bd0 <- whep:::.bm_build_by_distance(bad_dt, tolerance_log = 0.25)
  testthat::expect_identical(nrow(bd0), 0L)
  sm_one <- tibble::tibble(scenario = "backcast", method = "interp_log")
  hc0 <- whep:::.bm_build_horizon_caps(bd0, sm_one)
  testthat::expect_identical(hc0$horizon_cap, 0L)
  hc_empty <- whep:::.bm_build_horizon_caps(bd0, sm_one[0L, ])
  testthat::expect_identical(nrow(hc_empty), 0L)
})

testthat::test_that("mocked benchmark scoring and calibrate_panel_sd clamping/validation cover edge branches", {
  yrs <- seq.int(2001L, 2016L)
  df <- tibble::tibble(
    polity_code = rep(c("A", "B"), each = length(yrs)),
    year = rep(yrs, 2L),
    value = rep(seq(100, 175, length.out = length(yrs)), 2L)
  )

  # Mock impute_whep_panel to exercise non-positive/NA estimates & exact metrics
  testthat::local_mocked_bindings(
    impute_whep_panel = function(
      data,
      value_col,
      time_col,
      .by,
      method,
      options
    ) {
      n <- nrow(data)
      is_miss <- is.na(data$value)
      est <- data$value
      est[is_miss] <- rep(c(100, 0, NA_real_), length.out = sum(is_miss))
      sd_l <- rep(NA_real_, n)
      lo <- rep(NA_real_, n)
      hi <- rep(NA_real_, n)
      if (identical(method, "ssm_local")) {
        sd_l[is_miss] <- 0.2
        lo[is_miss] <- 50
        hi[is_miss] <- 200
      }
      tibble::tibble(
        value_estimate = est,
        sd_log = sd_l,
        lower = lo,
        upper = hi,
        distance = rep(c(1L, 2L, 3L), length.out = n),
        gap_position = rep("interior", n)
      )
    }
  )

  b_mock <- whep::benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "interp_log"),
    options = list(scenarios = "short_interior", short_len = 3L)
  )
  ssm_ce <- b_mock$cell_errors[b_mock$cell_errors$method == "ssm_local", ]
  # Non-positive estimate (0) and NA estimate produce NA abs_log_err & std_err
  testthat::expect_true(all(is.na(ssm_ce$abs_log_err[
    ssm_ce$estimate <= 0 | is.na(ssm_ce$estimate)
  ])))
  testthat::expect_true(all(is.na(ssm_ce$std_err[is.na(ssm_ce$abs_log_err)])))
  testthat::expect_true(all(is.finite(ssm_ce$abs_log_err[
    ssm_ce$estimate > 0 & !is.na(ssm_ce$estimate)
  ])))

  # Synthetic calibration clamping: lower (0.5), upper (4.0), interior, single-row
  z90 <- stats::qnorm(0.95)
  synth_cells <- tibble::tibble(
    method = c(
      rep("over_wide", 10L),
      rep("too_narrow", 10L),
      rep("exact_mid", 10L),
      rep("det_m", 10L)
    ),
    gap_position = "interior",
    abs_log_err = c(
      rep(0.01, 10L),
      rep(10.0, 10L),
      seq(0.1, 1.0, length.out = 10L),
      seq(0.05, 0.50, length.out = 10L)
    ),
    sd_log = c(
      rep(1.0, 10L),
      rep(0.1, 10L),
      rep(0.5, 10L),
      rep(NA_real_, 10L)
    ),
    covered = TRUE
  )
  synth_bm <- structure(
    list(cell_errors = synth_cells),
    class = "whep_panel_benchmark"
  )
  cal <- whep::calibrate_panel_sd(synth_bm, level = 0.90, min_cells = 10L)
  pick_c <- function(m) cal[cal$method == m, ]

  testthat::expect_equal(pick_c("over_wide")$scale_factor, 0.5, tolerance = 0)
  testthat::expect_equal(pick_c("too_narrow")$scale_factor, 4.0, tolerance = 0)
  mid_ratios <- seq(0.1, 1.0, length.out = 10L) / 0.5
  exp_mid <- stats::quantile(mid_ratios, probs = 0.90, names = FALSE) / z90
  testthat::expect_equal(
    pick_c("exact_mid")$scale_factor,
    exp_mid,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    pick_c("exact_mid")$calibrated_coverage,
    mean(mid_ratios <= z90 * exp_mid),
    tolerance = 1e-14
  )
  det_errs <- seq(0.05, 0.50, length.out = 10L)
  exp_rel <- stats::quantile(det_errs, probs = 0.90, names = FALSE) / z90
  testthat::expect_equal(pick_c("det_m")$rel_sd, exp_rel, tolerance = 1e-14)

  # Single-row cell_errors (n_tot == 1L branch)
  one_bm <- structure(
    list(cell_errors = synth_cells[1L, ]),
    class = "whep_panel_benchmark"
  )
  cal_1 <- whep::calibrate_panel_sd(one_bm, level = 0.90, min_cells = 1L)
  testthat::expect_identical(cal_1$n_cells, 1L)
  testthat::expect_equal(cal_1$scale_factor, 0.5, tolerance = 0)

  # Remaining option and calibrate_panel_sd validation aborts
  testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      methods = character(0)
    )
  )
  testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      methods = NA_character_
    )
  )
  testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      options = list(scenarios = character(0))
    )
  )
  testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      options = list(short_len = 0L)
    )
  )
  testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      options = list(long_len = 2.5)
    )
  )
  testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      options = list(level = 1.0)
    )
  )
  testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      options = list(tolerance_log = 0)
    )
  )
  testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      options = list(model_options = "not_a_list")
    )
  )
  testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      .by = "polity_code",
      options = list(max_series = 0L)
    )
  )
  bad_bm <- structure(
    list(cell_errors = tibble::tibble(method = "ssm_local")),
    class = "whep_panel_benchmark"
  )
  testthat::expect_error(whep::calibrate_panel_sd(bad_bm), "missing")
  testthat::expect_error(whep::calibrate_panel_sd(synth_bm, level = 0))
  testthat::expect_error(whep::calibrate_panel_sd(synth_bm, min_cells = 0L))
})

testthat::test_that(".bm_method_options and benchmark_panel_model do not leak sd_scale across methods", {
  cal_partial <- tibble::tribble(
    ~method,      ~gap_position, ~scale_factor, ~rel_sd,
    "ssm_local",  "interior",    2.5,           NA_real_,
    "interp_log", "interior",    NA_real_,      0.35
  )
  cal_with_na <- dplyr::bind_rows(
    cal_partial,
    tibble::tibble(
      method = NA_character_,
      gap_position = "interior",
      scale_factor = 3.9,
      rel_sd = 0.99
    )
  )

  opts_kal <- whep:::.bm_method_options(
    list(sd_scale = cal_partial),
    method = "kalman_llt",
    level = 0.90
  )
  testthat::expect_identical(nrow(opts_kal$sd_scale), 0L)

  opts_cl <- whep:::.bm_method_options(
    list(sd_scale = cal_partial),
    method = "carry_last",
    level = 0.90
  )
  testthat::expect_identical(nrow(opts_cl$sd_scale), 0L)

  opts_ssm <- whep:::.bm_method_options(
    list(sd_scale = cal_with_na),
    method = "ssm_local",
    level = 0.90
  )
  testthat::expect_identical(nrow(opts_ssm$sd_scale), 1L)
  testthat::expect_identical(opts_ssm$sd_scale$scale_factor, 2.5)

  df <- bm_growth_panel(n_series = 4L, yrs = 2001:2020, rate = 0.04)
  b_uncal <- whep::benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "kalman_llt", "carry_last"),
    options = list(scenarios = "short_interior", short_len = 3L)
  )
  b_cal <- whep::benchmark_panel_model(
    df,
    value,
    .by = "polity_code",
    methods = c("ssm_local", "kalman_llt", "carry_last"),
    options = list(
      scenarios = "short_interior",
      short_len = 3L,
      model_options = list(sd_scale = cal_partial)
    )
  )

  # ssm_local gets its exact 2.5x calibration
  ssm_raw <- b_uncal$cell_errors[b_uncal$cell_errors$method == "ssm_local", ]
  ssm_cal <- b_cal$cell_errors[b_cal$cell_errors$method == "ssm_local", ]
  testthat::expect_equal(
    ssm_cal$sd_log,
    ssm_raw$sd_log * 2.5,
    tolerance = 1e-12
  )

  # kalman_llt and carry_last are absent from cal_partial and stay uncalibrated
  kal_raw <- b_uncal$cell_errors[b_uncal$cell_errors$method == "kalman_llt", ]
  kal_cal <- b_cal$cell_errors[b_cal$cell_errors$method == "kalman_llt", ]
  testthat::expect_equal(kal_cal$sd_log, kal_raw$sd_log, tolerance = 1e-12)

  cl_cal <- b_cal$cell_errors[b_cal$cell_errors$method == "carry_last", ]
  testthat::expect_true(all(is.na(cl_cal$sd_log)))
})

testthat::test_that(".bm_assign_folds distributes NA-peer and empty-id series across folds", {
  elig <- c("A", "B", "C", "D", "E", "F")
  sp <- stats::setNames(
    c("P1", "P1", NA_character_, NA_character_, NA_character_, NA_character_),
    elig
  )
  folds <- whep:::.bm_assign_folds(elig, sp, max_folds = 3L)
  testthat::expect_length(folds, 3L)
  testthat::expect_setequal(unlist(folds), elig)
  testthat::expect_identical(sum(lengths(folds)), 6L)
  # C, D, E, F must span all 3 folds instead of collapsing into fold 0
  na_in_folds <- vapply(
    folds,
    function(f) sum(f %in% c("C", "D", "E", "F")),
    integer(1L)
  )
  testthat::expect_true(all(na_in_folds >= 1L))
  testthat::expect_identical(max(na_in_folds), 2L)

  # Empty string "" and NA_character_ series IDs in non-contiguous info
  uns_df <- tibble::tribble(
    ~polity_code,  ~region,      ~year, ~value,
    "",            NA_character_, 2001L, 10,
    NA_character_, "",            2001L, 20,
    "",            NA_character_, 2002L, 12,
    NA_character_, "",            2002L, 24
  )
  si <- whep:::.bm_prepare_series_info(
    uns_df,
    "value",
    "polity_code",
    list(model_options = list(peer_by = "region"))
  )
  testthat::expect_false(si$contiguous)
  testthat::expect_identical(si$n_pos, c(2L, 2L))
  testthat::expect_false(anyNA(si$series_ids))
  testthat::expect_true(all(nzchar(si$series_ids)))

  # End-to-end benchmark_panel_model with "" and NA_character_ keys/peers
  bm_edge <- tibble::tibble(
    polity_code = rep(c("", NA_character_, "A", "B"), each = 15L),
    region = rep(c(NA_character_, NA_character_, "", ""), each = 15L),
    year = rep(2001L:2015L, 4L),
    value = rep(seq(10, 24), 4L) * rep(c(1, 2, 3, 4), each = 15L)
  )
  bm_res <- whep::benchmark_panel_model(
    bm_edge,
    value,
    year,
    .by = "polity_code",
    methods = "ssm_peer",
    options = list(
      scenarios = "short_interior",
      short_len = 3L,
      min_obs = 10L,
      model_options = list(peer_by = "region", peer_min_donors = 1L)
    )
  )
  testthat::expect_identical(nrow(bm_res$summary), 1L)
  testthat::expect_identical(bm_res$summary$n_series, 4L)
})

testthat::test_that("benchmark_panel_model rejects 32-bit integer overflow in positive integer options", {
  df <- tibble::tibble(
    polity_code = rep(c("A", "B"), each = 25L),
    year = rep(2000L:2024L, 2L),
    value = c(10:34, 20:44)
  )
  testthat::expect_no_warning(testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      year,
      .by = "polity_code",
      methods = "interp_linear",
      options = list(
        max_series = 3e9,
        scenarios = "short_interior",
        min_obs = 10L
      )
    ),
    "positive integer"
  ))
  testthat::expect_no_warning(testthat::expect_error(
    whep::benchmark_panel_model(
      df,
      value,
      year,
      .by = "polity_code",
      methods = "interp_linear",
      options = list(short_len = 3e9, scenarios = "short_interior")
    ),
    "positive integer"
  ))
})
