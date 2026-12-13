pm_smooth_panel <- function(rate = 0.06) {
  yrs <- 2010:2020
  t_idx <- seq_along(yrs) - 1
  truth_a <- 100 * exp(rate * t_idx)
  truth_b <- 200 * exp(rate * t_idx)
  truth_c <- 80 * exp(rate * t_idx)
  truth_d <- 150 * exp(rate * t_idx)

  val_a <- truth_a
  val_a[5:7] <- NA_real_

  tibble::tibble(
    polity_code = rep(c("A", "B", "C", "D"), each = length(yrs)),
    region = rep("R1", 4L * length(yrs)),
    year = rep(yrs, times = 4L),
    value = c(val_a, truth_b, truth_c, truth_d),
    truth = c(truth_a, truth_b, truth_c, truth_d),
    proxy = c(truth_a / 2, truth_b / 2, truth_c / 2, truth_d / 2)
  )
}

pm_backcast_panel <- function(rate = 0.08) {
  yrs <- 2001:2020
  t_idx <- seq_along(yrs) - 1
  base_vals <- list(
    A = 100 * exp(rate * t_idx),
    B = 180 * exp(rate * t_idx),
    C = 90 * exp(rate * t_idx),
    D = 240 * exp(rate * t_idx),
    E = 130 * exp(rate * t_idx),
    F = 60 * exp(rate * t_idx)
  )
  val_a <- base_vals$A
  val_a[1:8] <- NA_real_

  tibble::tibble(
    polity_code = rep(names(base_vals), each = length(yrs)),
    region = rep("R1", length(base_vals) * length(yrs)),
    year = rep(yrs, times = length(base_vals)),
    value = c(
      val_a,
      base_vals$B,
      base_vals$C,
      base_vals$D,
      base_vals$E,
      base_vals$F
    ),
    truth = unlist(base_vals, use.names = FALSE)
  )
}

testthat::test_that("smooth log-growth interior gaps recover accurately", {
  df <- pm_smooth_panel(rate = 0.06)
  methods <- c("ssm_local", "interp_log", "ssm_peer", "ssm_proxy")

  for (m in methods) {
    opts <- switch(
      m,
      ssm_peer = list(peer_by = "region", peer_eb_weight = TRUE),
      ssm_proxy = list(proxy_col = "proxy"),
      list()
    )
    res <- impute_whep_panel(
      df,
      value,
      .by = "polity_code",
      method = m,
      options = opts
    )

    testthat::expect_false(dplyr::is_grouped_df(res))
    testthat::expect_true(all(
      c(
        "value_raw",
        "value_estimate",
        "status",
        "method",
        "sd_log",
        "lower",
        "upper",
        "distance",
        "gap_position"
      ) %in%
        names(res)
    ))

    gap_rows <- res |>
      dplyr::filter(.data$polity_code == "A", .data$year %in% 2014:2016)
    rel_err <- abs(gap_rows$value - gap_rows$truth) / gap_rows$truth

    testthat::expect_true(all(gap_rows$status == "imputed"))
    testthat::expect_true(all(gap_rows$gap_position == "interior"))
    testthat::expect_true(all(gap_rows$method == m))
    testthat::expect_lt(max(rel_err), 0.02)
  }
})

testthat::test_that("ssm_peer strictly beats carry_last on regional backcast", {
  df <- pm_backcast_panel(rate = 0.08)

  res_peer <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_peer",
    options = list(peer_by = "region", peer_min_donors = 3L)
  )
  res_carry <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "carry_last"
  )

  back_peer <- res_peer |>
    dplyr::filter(.data$polity_code == "A", .data$year <= 2008L)
  back_carry <- res_carry |>
    dplyr::filter(.data$polity_code == "A", .data$year <= 2008L)

  mae_peer <- mean(abs(log(back_peer$value) - log(back_peer$truth)))
  mae_carry <- mean(abs(log(back_carry$value) - log(back_carry$truth)))

  testthat::expect_lt(mae_peer, mae_carry * 0.6)
  testthat::expect_true(all(back_peer$gap_position == "backward"))
  testthat::expect_equal(back_peer$distance, 8:1)
})

testthat::test_that("ssm_peer uses strict leave-one-out donor exclusion", {
  yrs <- 2010:2016
  df <- tibble::tibble(
    polity_code = rep(c("A", "B", "C"), each = length(yrs)),
    region = rep("R1", 3L * length(yrs)),
    year = rep(yrs, times = 3L),
    value = c(
      NA,
      NA,
      100,
      120,
      144,
      173,
      207,
      50,
      60,
      72,
      86,
      104,
      124,
      149,
      80,
      96,
      115,
      138,
      166,
      199,
      239
    )
  )

  res_peer <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_peer",
    options = list(peer_by = "region", peer_min_donors = 3L)
  )
  res_local <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_local"
  )

  a_peer <- res_peer |> dplyr::filter(.data$polity_code == "A")
  a_local <- res_local |> dplyr::filter(.data$polity_code == "A")

  testthat::expect_equal(a_peer$value, a_local$value, tolerance = 1e-12)
  testthat::expect_equal(a_peer$sd_log, a_local$sd_log, tolerance = 1e-12)
})

testthat::test_that("per-cell obs variance governs denoising of outliers", {
  yrs <- 2010:2020
  base_vals <- rep(100, length(yrs))
  base_vals[6L] <- 180

  df_official <- tibble::tibble(
    year = yrs,
    value = base_vals,
    flag = rep("A", length(yrs))
  )
  df_noisy <- tibble::tibble(
    year = yrs,
    value = base_vals,
    flag = ifelse(yrs == 2015L, "I", "A")
  )

  raw_res <- impute_whep_panel(
    df_noisy,
    value,
    method = "ssm_local",
    options = list(flag_col = "flag", denoise_observed = FALSE)
  )
  testthat::expect_equal(raw_res$value[6L], 180)
  testthat::expect_equal(raw_res$sd_log[6L], 0.25)
  testthat::expect_equal(raw_res$sd_log[1L], 0.03)

  dn_off <- impute_whep_panel(
    df_official,
    value,
    method = "ssm_local",
    options = list(flag_col = "flag", denoise_observed = TRUE)
  )
  dn_noisy <- impute_whep_panel(
    df_noisy,
    value,
    method = "ssm_local",
    options = list(flag_col = "flag", denoise_observed = TRUE)
  )

  move_off <- abs(dn_off$value[6L] - 180)
  move_noisy <- abs(dn_noisy$value[6L] - 180)

  testthat::expect_lt(move_off, 25)
  testthat::expect_gt(move_noisy, 55)
  testthat::expect_lt(dn_noisy$value[6L], 125)
})

testthat::test_that("obs_sd_col overrides flag_col and custom reliability", {
  df <- tibble::tibble(
    year = 2015:2019,
    value = c(100, 102, 104, 106, 108),
    flag = c("A", "CUSTOM", "A", "A", "A"),
    my_sd = c(NA_real_, NA_real_, 0.12, NA_real_, NA_real_)
  )
  rel <- tibble::tibble(flag = c("A", "CUSTOM"), obs_sd_log = c(0.02, 0.20))

  res <- impute_whep_panel(
    df,
    value,
    method = "ssm_local",
    options = list(
      flag_col = "flag",
      obs_sd_col = "my_sd",
      reliability = rel
    )
  )
  testthat::expect_equal(res$sd_log, c(0.02, 0.20, 0.12, 0.02, 0.02))
})

testthat::test_that("sd_log widens mid-gap and strictly along backcasts", {
  df <- tibble::tibble(
    year = 2005:2022,
    value = c(
      NA,
      NA,
      NA,
      NA,
      NA,
      100,
      104,
      108,
      NA,
      NA,
      NA,
      NA,
      NA,
      135,
      140,
      145,
      150,
      155
    )
  )
  res <- impute_whep_panel(df, value, method = "ssm_local")

  back_sd <- res |>
    dplyr::filter(.data$gap_position == "backward") |>
    dplyr::arrange(.data$distance) |>
    dplyr::pull(.data$sd_log)
  testthat::expect_true(all(diff(back_sd) > 0))

  int_rows <- res |>
    dplyr::filter(.data$gap_position == "interior") |>
    dplyr::arrange(.data$year)
  mid_idx <- 3L
  testthat::expect_gt(int_rows$sd_log[mid_idx], int_rows$sd_log[1L])
  testthat::expect_gt(int_rows$sd_log[mid_idx], int_rows$sd_log[5L])
  testthat::expect_gt(int_rows$sd_log[2L], int_rows$sd_log[1L])
  testthat::expect_gt(int_rows$sd_log[mid_idx], int_rows$sd_log[2L])
  testthat::expect_true(all(int_rows$lower < int_rows$value))
  testthat::expect_true(all(int_rows$upper > int_rows$value))
})

testthat::test_that("irregular missing years step on true calendar grid", {
  df <- tibble::tibble(
    year = c(2010L, 2011L, 2012L, 2016L, 2020L),
    value = c(100, 105, NA_real_, NA_real_, 160)
  )
  res <- impute_whep_panel(df, value, method = "ssm_local")

  testthat::expect_equal(res$distance, c(0L, 0L, 1L, 4L, 0L))
  testthat::expect_gt(res$sd_log[4L], res$sd_log[3L])
})

testthat::test_that("zeros and not_applicable stay intact and fills > 0", {
  df <- tibble::tibble(
    year = 2012:2020,
    value = c(NA, 0, NA, 50, NA, 0, NA, 80, NA),
    cell_status = c(
      "not_applicable",
      "structural_zero",
      NA,
      "observed",
      NA,
      "published_zero",
      NA,
      "observed",
      NA
    )
  )

  res <- impute_whep_panel(
    df,
    value,
    method = "ssm_local",
    options = list(status_col = "cell_status")
  )

  na_row <- res |> dplyr::filter(.data$year == 2012L)
  sz_row <- res |> dplyr::filter(.data$year == 2013L)
  pz_row <- res |> dplyr::filter(.data$year == 2017L)
  imp_rows <- res |> dplyr::filter(.data$status == "imputed")

  testthat::expect_true(is.na(na_row$value))
  testthat::expect_equal(na_row$status, "not_applicable")
  testthat::expect_equal(sz_row$value, 0)
  testthat::expect_equal(sz_row$status, "structural_zero")
  testthat::expect_equal(pz_row$value, 0)
  testthat::expect_equal(pz_row$status, "published_zero")
  testthat::expect_true(all(imp_rows$value > 0))
  testthat::expect_true(all(imp_rows$lower > 0))
  testthat::expect_true(all(imp_rows$upper > imp_rows$value))
})

testthat::test_that("zeros without status_col stay published_zero", {
  df <- tibble::tibble(
    year = 2015:2019,
    value = c(0, 100, NA, 120, 0)
  )
  res <- impute_whep_panel(df, value, method = "ssm_local")

  testthat::expect_equal(res$value[c(1L, 5L)], c(0, 0))
  testthat::expect_equal(
    res$status[c(1L, 5L)],
    c("published_zero", "published_zero")
  )
  testthat::expect_gt(res$value[3L], 0)
  testthat::expect_gt(res$lower[3L], 0)
})

testthat::test_that("breaks segment series and .by groups never bleed", {
  df <- tibble::tibble(
    polity_code = c(rep("A", 6L), rep("B", 6L)),
    year = rep(1988:1993, times = 2L),
    value = c(
      100,
      100,
      NA,
      NA,
      500,
      500,
      10,
      10,
      NA,
      NA,
      10,
      10
    )
  )
  brk <- tibble::tibble(polity_code = "A", year = 1991L)

  res <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_local",
    options = list(breaks = brk)
  )

  a_rows <- res |> dplyr::filter(.data$polity_code == "A")
  b_rows <- res |> dplyr::filter(.data$polity_code == "B")

  testthat::expect_equal(a_rows$value[3L], 100, tolerance = 1e-6)
  testthat::expect_equal(a_rows$value[4L], 500, tolerance = 1e-6)
  testthat::expect_equal(a_rows$gap_position[3L], "forward")
  testthat::expect_equal(a_rows$gap_position[4L], "backward")

  testthat::expect_equal(b_rows$value, rep(10, 6L), tolerance = 1e-6)
  testthat::expect_equal(b_rows$gap_position[3:4], c("interior", "interior"))
})

testthat::test_that("horizon caps enforce flag and leave_open modes", {
  df <- tibble::tibble(
    year = 2006:2020,
    value = c(
      NA,
      NA,
      NA,
      NA,
      100,
      105,
      NA,
      NA,
      NA,
      NA,
      140,
      145,
      150,
      NA,
      NA
    )
  )

  res_flag <- impute_whep_panel(
    df,
    value,
    method = "ssm_local",
    options = list(
      max_distance = 2,
      max_interior_gap = 3,
      beyond_cap = "flag"
    )
  )
  res_open <- impute_whep_panel(
    df,
    value,
    method = "ssm_local",
    options = list(
      max_distance = 2,
      max_interior_gap = 3,
      beyond_cap = "leave_open"
    )
  )

  capped_yrs <- c(2006L, 2007L, 2012L, 2013L, 2014L, 2015L)
  ok_imp_yrs <- c(2008L, 2009L, 2019L, 2020L)

  testthat::expect_equal(
    res_flag$year[res_flag$status == "beyond_cap"],
    capped_yrs
  )
  testthat::expect_equal(
    res_flag$year[res_flag$status == "imputed"],
    ok_imp_yrs
  )
  testthat::expect_true(
    all(is.finite(res_flag$value[res_flag$status == "beyond_cap"]))
  )

  testthat::expect_equal(
    res_open$year[res_open$status == "beyond_cap"],
    capped_yrs
  )
  testthat::expect_true(
    all(is.na(res_open$value[res_open$status == "beyond_cap"]))
  )
  testthat::expect_equal(
    res_open$value_estimate[res_open$status == "beyond_cap"],
    res_flag$value_estimate[res_flag$status == "beyond_cap"],
    tolerance = 1e-12
  )
})

testthat::test_that("missing options and invalid inputs abort cleanly", {
  df <- tibble::tibble(
    polity_code = rep("A", 4L),
    year = 2015:2018,
    value = c(10, NA, 20, 30)
  )

  testthat::expect_error(
    impute_whep_panel(df, value, .by = "polity_code", method = "ssm_peer"),
    "peer_by"
  )
  testthat::expect_error(
    impute_whep_panel(df, value, .by = "polity_code", method = "ssm_proxy"),
    "proxy_col"
  )
  testthat::expect_error(
    impute_whep_panel(
      df,
      value,
      method = "ssm_local",
      options = list(not_a_real_opt = 1)
    ),
    "Unknown option"
  )

  df_neg <- tibble::tibble(year = 2015:2017, value = c(10, -5, 20))
  testthat::expect_error(
    impute_whep_panel(df_neg, value, method = "ssm_local"),
    "Negative"
  )

  df_dup <- tibble::tibble(year = c(2015L, 2015L), value = c(10, 20))
  testthat::expect_error(
    impute_whep_panel(df_dup, value, method = "ssm_local"),
    "Duplicate"
  )
})

testthat::test_that("sd_scale calibration table works for SSM and baselines", {
  df <- tibble::tibble(
    year = 2015:2020,
    value = c(NA, 100, NA, NA, 140, NA)
  )
  cal_ssm <- tibble::tribble(
    ~gap_position, ~scale_factor,
    "backward",    2.0,
    "interior",    1.5,
    "forward",     3.0
  )
  base_res <- impute_whep_panel(df, value, method = "ssm_local")
  cal_res <- impute_whep_panel(
    df,
    value,
    method = "ssm_local",
    options = list(sd_scale = cal_ssm)
  )

  testthat::expect_equal(cal_res$sd_log[1L], base_res$sd_log[1L] * 2.0)
  testthat::expect_equal(cal_res$sd_log[3L], base_res$sd_log[3L] * 1.5)
  testthat::expect_equal(cal_res$sd_log[6L], base_res$sd_log[6L] * 3.0)

  cal_det <- tibble::tribble(
    ~gap_position, ~rel_sd,
    "backward",    0.20,
    "interior",    0.10,
    "forward",     0.25
  )
  lin_res <- impute_whep_panel(
    df,
    value,
    method = "interp_linear",
    options = list(sd_scale = cal_det)
  )
  testthat::expect_equal(lin_res$sd_log, c(0.20, 0, 0.10, 0.10, 0, 0.25))
  testthat::expect_true(all(
    lin_res$lower < lin_res$upper | lin_res$sd_log == 0
  ))
})

testthat::test_that("unanchored segments and empty inputs work cleanly", {
  df_na <- tibble::tibble(
    polity_code = rep("A", 3L),
    year = 2015:2017,
    value = c(NA_real_, NA_real_, NA_real_)
  )
  res_na <- impute_whep_panel(
    df_na,
    value,
    .by = "polity_code",
    method = "ssm_local"
  )
  testthat::expect_true(all(res_na$status == "unfilled"))
  testthat::expect_true(all(res_na$gap_position == "unanchored"))
  testthat::expect_true(all(is.na(res_na$value)))

  empty_df <- df_na[0L, ]
  res_empty <- impute_whep_panel(
    empty_df,
    value,
    .by = "polity_code",
    method = "ssm_local"
  )
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_true(all(
    c("value_raw", "value_estimate", "status", "sd_log") %in% names(res_empty)
  ))
})

testthat::test_that("impute_whep_panel is invariant to input row order", {
  df <- pm_backcast_panel(rate = 0.05)
  n <- nrow(df)
  rev_idx <- rev(seq_len(n))
  scr_idx <- c(seq.int(2L, n, by = 2L), seq.int(1L, n, by = 2L))

  r_base <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_peer",
    options = list(peer_by = "region")
  )
  r_rev <- impute_whep_panel(
    df[rev_idx, ],
    value,
    .by = "polity_code",
    method = "ssm_peer",
    options = list(peer_by = "region")
  )
  r_scr <- impute_whep_panel(
    df[scr_idx, ],
    value,
    .by = "polity_code",
    method = "ssm_peer",
    options = list(peer_by = "region")
  )

  testthat::expect_equal(r_rev, r_base, tolerance = 1e-12)
  testthat::expect_equal(r_scr, r_base, tolerance = 1e-12)
})

testthat::test_that("splice_panel_sources links ratio, interp, difference", {
  old_df <- tibble::tibble(
    polity_code = "A",
    year = 1957:1963,
    value = c(60, 70, 80, 90, 100, 110, 120)
  )
  new_df <- tibble::tibble(
    polity_code = "A",
    year = 1961:1965,
    value = c(125, 137.5, 150, 162.5, 175)
  )

  r_rat <- splice_panel_sources(
    old_df,
    new_df,
    value,
    .by = "polity_code",
    method = "ratio"
  )
  r_int <- splice_panel_sources(
    old_df,
    new_df,
    value,
    .by = "polity_code",
    method = "interp"
  )
  r_dif <- splice_panel_sources(
    old_df,
    new_df,
    value,
    .by = "polity_code",
    method = "difference"
  )

  testthat::expect_true(all(r_rat$splice_status == "linked"))
  testthat::expect_equal(unique(r_rat$n_overlap), 3L)
  testthat::expect_equal(unique(r_rat$overlap_ratio), 1.25, tolerance = 1e-12)
  testthat::expect_equal(unique(r_rat$overlap_ratio_cv), 0, tolerance = 1e-12)

  pre_rat <- r_rat |> dplyr::filter(.data$year <= 1960L)
  pre_int <- r_int |> dplyr::filter(.data$year <= 1960L)
  pre_dif <- r_dif |> dplyr::filter(.data$year <= 1960L)

  testthat::expect_equal(pre_rat$value, c(60, 70, 80, 90) * 1.25)
  testthat::expect_equal(pre_int$value[1L], 60, tolerance = 1e-12)
  testthat::expect_gt(pre_int$value[4L], 90)
  testthat::expect_lt(pre_int$value[4L], 90 * 1.25)
  testthat::expect_equal(
    pre_rat$splice_spread,
    abs(pre_rat$value - pre_int$value),
    tolerance = 1e-12
  )
  testthat::expect_true(all(pre_rat$splice_spread > 0))
  testthat::expect_equal(
    r_rat$splice_spread[r_rat$year >= 1961L],
    rep(0, 5L)
  )

  testthat::expect_equal(pre_dif$value, c(60, 70, 80, 90) + 27.5)
  testthat::expect_equal(
    r_dif$value[r_dif$year >= 1961L],
    new_df$value
  )
})

testthat::test_that("splice_panel_sources flags seam_unlinked guards", {
  old_df <- tibble::tibble(
    polity_code = c(rep("LOW_OV", 4L), rep("HIGH_CV", 5L)),
    year = c(1959:1962, 1959:1963),
    value = c(100, 100, 100, 100, 100, 100, 100, 100, 100)
  )
  new_df <- tibble::tibble(
    polity_code = c(rep("LOW_OV", 3L), rep("HIGH_CV", 4L)),
    year = c(1961:1963, 1961:1964),
    value = c(150, 150, 150, 100, 200, 50, 120)
  )

  res <- splice_panel_sources(
    old_df,
    new_df,
    value,
    .by = "polity_code",
    method = "ratio",
    options = list(min_overlap = 3L, max_ratio_cv = 0.25)
  )

  low_rows <- res |> dplyr::filter(.data$polity_code == "LOW_OV")
  cv_rows <- res |> dplyr::filter(.data$polity_code == "HIGH_CV")

  testthat::expect_true(all(low_rows$splice_status == "seam_unlinked"))
  testthat::expect_equal(unique(low_rows$n_overlap), 2L)
  testthat::expect_equal(low_rows$value[low_rows$year <= 1960L], c(100, 100))
  testthat::expect_equal(
    low_rows$value[low_rows$year >= 1961L],
    c(150, 150, 150)
  )

  testthat::expect_true(all(cv_rows$splice_status == "seam_unlinked"))
  testthat::expect_gt(unique(cv_rows$overlap_ratio_cv), 0.25)
  testthat::expect_equal(cv_rows$value[cv_rows$year <= 1960L], c(100, 100))
  testthat::expect_equal(
    cv_rows$value[cv_rows$year >= 1961L],
    c(100, 200, 50, 120)
  )
})

testthat::test_that("splice_panel_sources is order invariant and empty-safe", {
  old_df <- tibble::tibble(
    polity_code = rep(c("A", "B"), each = 5L),
    year = rep(1959:1963, times = 2L),
    value = c(80, 90, 100, 110, 120, 40, 45, 50, 55, 60)
  )
  new_df <- tibble::tibble(
    polity_code = rep(c("A", "B"), each = 4L),
    year = rep(1961:1964, times = 2L),
    value = c(120, 132, 144, 156, 60, 66, 72, 78)
  )

  r_base <- splice_panel_sources(old_df, new_df, value, .by = "polity_code")
  r_rev <- splice_panel_sources(
    old_df[rev(seq_len(nrow(old_df))), ],
    new_df[rev(seq_len(nrow(new_df))), ],
    value,
    .by = "polity_code"
  )
  testthat::expect_equal(r_rev, r_base, tolerance = 1e-12)

  r_empty <- splice_panel_sources(
    old_df[0L, ],
    new_df[0L, ],
    value,
    .by = "polity_code"
  )
  testthat::expect_equal(nrow(r_empty), 0L)
  testthat::expect_true("splice_spread" %in% names(r_empty))
})

testthat::test_that("impute_whep_panel filters multi-method sd_scale and maps NA flag to 0.20", {
  df <- tibble::tibble(
    polity_code = rep("ESP", 6L),
    year = 2015:2020,
    value = c(100, 110, NA, 130, 140, 150),
    flag = c("A", NA_character_, NA_character_, "A", "A", "A")
  )
  cal_multi <- tibble::tribble(
    ~method,      ~gap_position, ~scale_factor, ~rel_sd,
    "carry_last", "interior",    NA_real_,      0.40,
    "ssm_local",  "interior",    2.0,           NA_real_
  )
  base_out <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_local",
    options = list(flag_col = "flag")
  )
  cal_out <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_local",
    options = list(flag_col = "flag", sd_scale = cal_multi)
  )
  testthat::expect_equal(base_out$sd_log[2L], 0.20, tolerance = 1e-12)
  testthat::expect_equal(
    cal_out$sd_log[3L],
    2.0 * base_out$sd_log[3L],
    tolerance = 1e-12
  )
})

testthat::test_that("ssm_proxy supports scalar proxy_beta, proxy_beta_col, and eb", {
  yrs <- 2000:2009
  proxy <- 100 * (1.10^(0:9))
  true_half <- 50 * (proxy / proxy[1L])^0.5
  df <- tibble::tibble(
    polity_code = rep(c("A", "B"), each = length(yrs)),
    year = rep(yrs, 2L),
    proxy = rep(proxy, 2L),
    beta_col = rep(c(0.5, 0.25), each = length(yrs)),
    value = c(
      ifelse(yrs < 2004, NA_real_, true_half),
      ifelse(yrs < 2004, NA_real_, 50 * (proxy / proxy[1L])^0.25)
    )
  )

  res_half <- impute_whep_panel(
    df[df$polity_code == "A", ],
    value,
    .by = "polity_code",
    method = "ssm_proxy",
    options = list(proxy_col = "proxy", proxy_beta = 0.5)
  )
  testthat::expect_equal(
    res_half$value[1:4],
    true_half[1:4],
    tolerance = 1e-3
  )

  res_col <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_proxy",
    options = list(proxy_col = "proxy", proxy_beta_col = "beta_col")
  )
  b_rows <- res_col$polity_code == "B" & res_col$year < 2004
  testthat::expect_equal(
    res_col$value[b_rows],
    50 * (proxy[1:4] / proxy[1L])^0.25,
    tolerance = 1e-3
  )

  res_eb <- impute_whep_panel(
    df[df$polity_code == "A", ],
    value,
    .by = "polity_code",
    method = "ssm_proxy",
    options = list(proxy_col = "proxy", proxy_beta = "eb")
  )
  testthat::expect_true(all(is.finite(res_eb$value[1:4])))
  testthat::expect_true(abs(log(res_eb$value[1L] / true_half[1L])) < 0.05)

  testthat::expect_error(
    impute_whep_panel(
      df,
      value,
      .by = "polity_code",
      method = "ssm_proxy",
      options = list(proxy_col = "proxy", proxy_beta = -0.1)
    ),
    "proxy_beta"
  )
})

testthat::test_that("ssm_proxy falls back to peer_by drift when proxy is missing", {
  yrs <- 2010:2015
  rate <- 1.10
  df <- tibble::tibble(
    polity_code = rep(c("T", "P1", "P2", "P3", "P4"), each = 6L),
    region = rep("R1", 30L),
    year = rep(yrs, 5L),
    proxy = c(rep(NA_real_, 6L), rep(100, 24L)),
    value = c(
      c(NA, NA, 100 * rate^(2:5)),
      200 * rate^(0:5),
      300 * rate^(0:5),
      150 * rate^(0:5),
      250 * rate^(0:5)
    )
  )
  res_no_peer <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_proxy",
    options = list(proxy_col = "proxy")
  )
  res_peer_fb <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_proxy",
    options = list(proxy_col = "proxy", peer_by = "region")
  )
  t_no <- res_no_peer$value[
    res_no_peer$polity_code == "T" & res_no_peer$year == 2010
  ]
  t_fb <- res_peer_fb$value[
    res_peer_fb$polity_code == "T" & res_peer_fb$year == 2010
  ]
  testthat::expect_lt(abs(t_fb - 100), abs(t_no - 100))
})

testthat::test_that("impute_whep_panel honors segment_col and weak_obs_col from classify_panel_cells", {
  df <- tibble::tibble(
    polity_code = rep("A", 8L),
    year = 2001:2008,
    value = c(100, 100, 100, NA_real_, 500, 500, 500, 500),
    flag = c("A", "A", "A", NA_character_, "A", "A", "A", "A")
  )
  cls <- classify_panel_cells(
    df,
    value,
    .by = "polity_code",
    options = list(
      flag_col = "flag",
      breaks = tibble::tibble(polity_code = "A", year = 2005L)
    )
  )
  res <- impute_whep_panel(
    cls,
    value,
    .by = "polity_code",
    method = "ssm_local",
    options = list(
      flag_col = "flag",
      status_col = "status",
      segment_col = "segment_id",
      weak_obs_col = "weak_obs"
    )
  )
  testthat::expect_true(res$value[res$year == 2004] < 150)
  testthat::expect_true(all(res$sd_log[cls$weak_obs] >= 0.25))
})

testthat::test_that("ssm_proxy does not inflate q_base from un-proxied post-anchor years", {
  yrs <- 1950:1970
  noisy_post <- c(
    rep(NA_real_, 11L),
    1.0,
    1.5,
    0.9,
    1.6,
    1.0,
    1.7,
    1.1,
    1.8,
    1.2,
    1.9
  )
  proxy_pre_only <- c(seq(0.8, 1.0, length.out = 12L), rep(NA_real_, 9L))
  df <- tibble::tibble(
    polity_code = "ESP",
    year = yrs,
    value = noisy_post,
    proxy = proxy_pre_only
  )
  res <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_proxy",
    options = list(proxy_col = "proxy")
  )
  sd_1950 <- res$sd_log[res$year == 1950L]
  testthat::expect_true(is.finite(sd_1950) && sd_1950 < 0.30)
})

testthat::test_that("impute_whep_panel does not mutate caller inputs", {
  yrs <- 2010:2015
  base_df <- tibble::tibble(
    polity_code = rep(
      c("FRA-1870-1940", "DEU-1871-1918", "ITA-1861-1946", "ESP-1846-1914"),
      each = length(yrs)
    ),
    region = rep("WEUR", 4L * length(yrs)),
    year = rep(rev(yrs), times = 4L),
    value = rep(c(150, 140, NA_real_, 120, 110, 100), times = 4L) *
      rep(c(1, 2, 1.5, 0.8), each = length(yrs)),
    proxy = rep(seq(150, 100, length.out = length(yrs)), times = 4L),
    flag = rep("A", 4L * length(yrs)),
    obs_sd = rep(0.05, 4L * length(yrs))
  )
  all_pos_df <- dplyr::arrange(base_df, .data$polity_code, .data$year) |>
    dplyr::mutate(value = dplyr::coalesce(.data$value, 130))

  converters <- list(
    tbl = tibble::as_tibble,
    df = as.data.frame,
    dt = data.table::as.data.table
  )

  methods <- c(
    "ssm_peer",
    "ssm_local",
    "ssm_proxy",
    "interp_log",
    "interp_linear",
    "carry_last"
  )

  for (m in methods) {
    opts <- list(flag_col = "flag", obs_sd_col = "obs_sd")
    if (m == "ssm_peer") {
      opts$peer_by <- "region"
    }
    if (m == "ssm_proxy") {
      opts$proxy_col <- "proxy"
      opts$peer_by <- "region"
    }

    ref_res <- NULL
    for (nm in names(converters)) {
      conv <- converters[[nm]]
      x_in <- conv(unserialize(serialize(base_df, NULL)))
      snap_x <- serialize(x_in, NULL)

      res <- impute_whep_panel(
        x_in,
        value,
        .by = "polity_code",
        method = m,
        options = opts
      )
      testthat::expect_identical(serialize(x_in, NULL), snap_x)
      if (is.null(ref_res)) {
        ref_res <- res
      } else {
        testthat::expect_equal(res, ref_res, tolerance = 1e-12)
      }
    }
  }

  for (nm in names(converters)) {
    conv <- converters[[nm]]
    x_pos <- conv(unserialize(serialize(all_pos_df, NULL)))
    snap_pos <- serialize(x_pos, NULL)
    impute_whep_panel(
      x_pos,
      value,
      .by = "polity_code",
      method = "ssm_peer",
      options = list(peer_by = "region", denoise_observed = TRUE)
    )
    testthat::expect_identical(serialize(x_pos, NULL), snap_pos)
  }
})

testthat::test_that("splice_panel_sources does not mutate caller inputs", {
  old_base <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "FRA-1870-1940", 1962L, 55,
    "ESP-1846-1914", 1960L, 90,
    "FRA-1870-1940", 1960L, 45,
    "ESP-1846-1914", 1962L, 110,
    "FRA-1870-1940", 1961L, 50,
    "ESP-1846-1914", 1961L, 100,
    "FRA-1870-1940", 1963L, 60,
    "ESP-1846-1914", 1963L, 120
  )
  new_base <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "FRA-1870-1940", 1964L, 78,
    "ESP-1846-1914", 1961L, 120,
    "FRA-1870-1940", 1961L, 60,
    "ESP-1846-1914", 1964L, 156,
    "FRA-1870-1940", 1962L, 66,
    "ESP-1846-1914", 1962L, 132,
    "FRA-1870-1940", 1963L, 72,
    "ESP-1846-1914", 1963L, 144
  )

  converters <- list(
    tbl = tibble::as_tibble,
    df = as.data.frame,
    dt = data.table::as.data.table
  )

  ref_res <- NULL
  for (nm in names(converters)) {
    conv <- converters[[nm]]
    old_in <- conv(unserialize(serialize(old_base, NULL)))
    new_in <- conv(unserialize(serialize(new_base, NULL)))
    snap_old <- serialize(old_in, NULL)
    snap_new <- serialize(new_in, NULL)

    res <- splice_panel_sources(
      old_in,
      new_in,
      value,
      .by = "polity_code",
      method = "ratio"
    )
    testthat::expect_identical(serialize(old_in, NULL), snap_old)
    testthat::expect_identical(serialize(new_in, NULL), snap_new)
    if (is.null(ref_res)) {
      ref_res <- res
    } else {
      testthat::expect_equal(res, ref_res, tolerance = 1e-12)
    }

    emp_in <- conv(unserialize(serialize(old_base[0L, ], NULL)))
    snap_emp <- serialize(emp_in, NULL)
    splice_panel_sources(old_in, emp_in, value, .by = "polity_code")
    testthat::expect_identical(serialize(old_in, NULL), snap_old)
    testthat::expect_identical(serialize(emp_in, NULL), snap_emp)
  }
})
