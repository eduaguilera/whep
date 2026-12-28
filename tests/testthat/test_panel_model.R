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
    "kalman_llt",
    "monotone_cubic",
    "donor_share",
    "interp_log",
    "interp_linear",
    "carry_last",
    "leave_open"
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

testthat::test_that("monotone_cubic interpolates smoothly without overshoot and beats linear", {
  yrs <- 2001:2020
  # 1. Monotone logistic S-curve: beats linear and stays strictly monotone
  truth_s <- 50 + 200 / (1 + exp(-0.35 * (yrs - 2010)))
  val_s <- truth_s
  gap_idx <- c(7:9, 12:14)
  val_s[gap_idx] <- NA_real_
  df_s <- tibble::tibble(polity_code = "ESP", year = yrs, value = val_s)

  res_mc <- impute_whep_panel(
    df_s,
    value,
    .by = "polity_code",
    method = "monotone_cubic"
  )
  res_lin <- impute_whep_panel(
    df_s,
    value,
    .by = "polity_code",
    method = "interp_linear"
  )

  # Exact observed-value fidelity (Policy 8)
  obs_idx <- which(!is.na(val_s))
  testthat::expect_identical(res_mc$value[obs_idx], truth_s[obs_idx])
  testthat::expect_true(all(diff(res_mc$value) >= 0))

  mae_mc <- mean(abs(log(res_mc$value[gap_idx] / truth_s[gap_idx])))
  mae_lin <- mean(abs(log(res_lin$value[gap_idx] / truth_s[gap_idx])))
  testthat::expect_lt(mae_mc, mae_lin * 0.25)

  # 2. Non-monotone hump: zero overshoot on every subinterval & boundary clamp
  hump_df <- tibble::tibble(
    year = 2000:2011,
    value = c(NA, 10, 30, NA, NA, 20, 15, NA, NA, 45, 40, NA)
  )
  h_res <- impute_whep_panel(hump_df, value, method = "monotone_cubic")
  testthat::expect_equal(h_res$value[1L], 10, tolerance = 1e-12)
  testthat::expect_equal(h_res$value[12L], 40, tolerance = 1e-12)
  testthat::expect_true(all(h_res$value[4:5] >= 20 & h_res$value[4:5] <= 30))
  testthat::expect_true(all(h_res$value[8:9] >= 15 & h_res$value[8:9] <= 45))

  # 3. Signed values supported without error
  signed_df <- tibble::tibble(year = 2010:2014, value = c(-20, -10, NA, 15, 25))
  s_res <- impute_whep_panel(signed_df, value, method = "monotone_cubic")
  testthat::expect_true(is.finite(s_res$value[3L]))
  testthat::expect_true(s_res$value[3L] >= -10 && s_res$value[3L] <= 15)
})

testthat::test_that("kalman_llt recovers nonlinear trajectories with analytic variance", {
  yrs <- 2001:2024
  t_idx <- seq_along(yrs) - 1L
  truth_q <- 100 + 2.5 * (t_idx^2)

  # Interior gap: kalman_llt strictly beats linear and keeps exact observations
  val_int <- truth_q
  int_idx <- 10:14
  val_int[int_idx] <- NA_real_
  df_int <- tibble::tibble(polity_code = "ESP", year = yrs, value = val_int)

  res_k <- impute_whep_panel(
    df_int,
    value,
    .by = "polity_code",
    method = "kalman_llt"
  )
  res_l <- impute_whep_panel(
    df_int,
    value,
    .by = "polity_code",
    method = "interp_linear"
  )

  obs_idx <- which(!is.na(val_int))
  testthat::expect_identical(res_k$value[obs_idx], truth_q[obs_idx])
  mae_k <- mean(abs(log(res_k$value[int_idx] / truth_q[int_idx])))
  mae_l <- mean(abs(log(res_l$value[int_idx] / truth_q[int_idx])))
  testthat::expect_lt(mae_k, mae_l * 0.25)

  # Mid-gap analytic sd_log peaks at center and produces valid CIs
  gap_sd <- res_k$sd_log[int_idx]
  testthat::expect_true(all(is.finite(gap_sd) & gap_sd > 0))
  testthat::expect_gt(gap_sd[3L], gap_sd[1L])
  testthat::expect_gt(gap_sd[3L], gap_sd[5L])
  testthat::expect_true(all(res_k$lower[int_idx] < res_k$value[int_idx]))
  testthat::expect_true(all(res_k$upper[int_idx] > res_k$value[int_idx]))

  # Leading (backcast) + trailing (forward) gaps on exponential trajectory
  truth_e <- 100 * exp(0.06 * t_idx)
  val_bf <- truth_e
  val_bf[1:5] <- NA_real_
  val_bf[21:24] <- NA_real_
  df_bf <- tibble::tibble(year = yrs, value = val_bf)
  res_bf <- impute_whep_panel(df_bf, value, method = "kalman_llt")

  testthat::expect_equal(res_bf$value[1:5], truth_e[1:5], tolerance = 1e-3)
  testthat::expect_equal(res_bf$value[21:24], truth_e[21:24], tolerance = 1e-3)
  testthat::expect_true(all(diff(res_bf$sd_log[5:1]) > 0))
  testthat::expect_true(all(diff(res_bf$sd_log[21:24]) > 0))

  # Edge cases: constant, 1-obs, 2-obs, noisy with denoise_observed = TRUE
  for (vals in list(
    c(100, 100, NA, 100, 100),
    c(NA, 50, NA),
    c(NA, 100, NA, 140, NA)
  )) {
    sub <- tibble::tibble(year = seq_along(vals) + 2000L, value = vals)
    out <- impute_whep_panel(sub, value, method = "kalman_llt")
    testthat::expect_true(all(is.finite(out$value) & out$value > 0))
    testthat::expect_true(all(is.finite(out$sd_log) & out$sd_log > 0))
  }

  noisy_df <- tibble::tibble(
    year = 2010:2020,
    value = c(100, 105, 110, 115, 120, 220, 130, 135, 140, 145, 150)
  )
  dn_off <- impute_whep_panel(
    noisy_df,
    value,
    method = "kalman_llt",
    options = list(denoise_observed = FALSE)
  )
  dn_on <- impute_whep_panel(
    noisy_df,
    value,
    method = "kalman_llt",
    options = list(denoise_observed = TRUE)
  )
  testthat::expect_identical(dn_off$value[6L], 220)
  testthat::expect_lt(dn_on$value[6L], 200)

  # Negative values rejected on log-space kalman_llt
  neg_df <- tibble::tibble(year = 2015:2017, value = c(10, -5, 20))
  testthat::expect_error(
    impute_whep_panel(neg_df, value, method = "kalman_llt"),
    "Negative"
  )
})

testthat::test_that("leave_open preserves observations and leaves gaps explicitly NA", {
  df <- tibble::tibble(
    polity_code = rep("ESP", 6L),
    year = 2015:2020,
    value = c(NA_real_, 100, NA_real_, 0, -5, NA_real_),
    st = c("not_applicable", NA, NA, "structural_zero", NA, NA)
  )
  res <- impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "leave_open",
    options = list(status_col = "st")
  )
  testthat::expect_equal(
    res$status,
    c(
      "not_applicable",
      "observed",
      "unfilled",
      "structural_zero",
      "observed",
      "unfilled"
    )
  )
  testthat::expect_identical(res$value[c(2L, 4L, 5L)], c(100, 0, -5))
  testthat::expect_true(all(is.na(res$value[c(1L, 3L, 6L)])))
  testthat::expect_true(all(is.na(res$value_estimate[c(1L, 3L, 6L)])))
  testthat::expect_equal(res$gap_position[c(3L, 6L)], c("interior", "forward"))
  testthat::expect_equal(res$distance[c(3L, 6L)], c(1L, 1L))
  testthat::expect_true(all(res$method == "leave_open"))
})

testthat::test_that("donor_share delegates to fill_donor_share including unanchored polities", {
  df <- tibble::tribble(
    ~polity_code,    ~year, ~yield, ~area,
    "ESP-1800-2025", 2019L, NA_real_, 100,
    "ESP-1800-2025", 2020L, NA_real_, 100,
    "PRT-1800-2025", 2019L, 3.0,      80,
    "PRT-1800-2025", 2020L, 3.2,      80,
    "ITA-1947-2025", 2019L, 3.6,      120,
    "ITA-1947-2025", 2020L, 3.8,      120,
    "GRC-1947-2025", 2019L, 3.3,      100,
    "GRC-1947-2025", 2020L, 3.5,      100
  )

  res <- impute_whep_panel(
    df,
    yield,
    .by = "polity_code",
    method = "donor_share",
    options = list(
      donor_method = "ratio_of_sums",
      donor_options = list(weight_col = "area", min_donors = 3L)
    )
  )
  direct <- fill_donor_share(
    df,
    yield,
    method = "ratio_of_sums",
    include_uncertainty = TRUE,
    options = list(weight_col = "area", min_donors = 3L)
  )

  esp_res <- res |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  esp_dir <- direct |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_res$yield, esp_dir$yield, tolerance = 1e-12)
  testthat::expect_equal(
    esp_res$sd_log,
    esp_dir$value_sd_log,
    tolerance = 1e-12
  )
  testthat::expect_true(all(esp_res$status == "imputed"))
  testthat::expect_true(all(esp_res$gap_position == "unanchored"))
  testthat::expect_true(all(esp_res$method == "donor_share"))

  # Missing polity column aborts clearly
  no_pol <- tibble::tibble(
    grp = c("A", "B"),
    year = c(2020L, 2020L),
    v = c(NA, 10)
  )
  testthat::expect_error(
    impute_whep_panel(no_pol, v, .by = "grp", method = "donor_share"),
    "polity_col"
  )
})

testthat::test_that("kalman_llt handles 3-anchor constant, near-constant, and fallback series", {
  # Reproduces real FAOSTAT SRH-1953-1964: 3 constant anchors (1961-1963)
  # with leading backcast (1953-1960) and trailing forward (1964) gaps.
  srh_const <- tibble::tibble(
    polity_code = rep("SRH-1953-1964", 12L),
    year = 1953:1964,
    value = c(rep(NA_real_, 8L), 100, 100, 100, NA_real_)
  )
  for (denoise in c(FALSE, TRUE)) {
    res <- impute_whep_panel(
      srh_const,
      value,
      .by = "polity_code",
      method = "kalman_llt",
      options = list(denoise_observed = denoise)
    )
    testthat::expect_true(all(is.finite(res$value) & res$value > 0))
    testthat::expect_equal(res$value, rep(100, 12L), tolerance = 1e-6)
    testthat::expect_true(all(is.finite(res$sd_log) & res$sd_log > 0))
    testthat::expect_true(all(res$lower < res$value & res$upper > res$value))
    back_sd <- res |>
      dplyr::filter(.data$gap_position == "backward") |>
      dplyr::arrange(.data$distance) |>
      dplyr::pull(.data$sd_log)
    testthat::expect_true(all(diff(back_sd) > 0))
  }

  # Constant 3-anchor with interior gaps and irregular years, near-constant
  # (v_y <= 1e-12), and tiny-slope collinear 3-anchor with small obs_sd
  three_anchor_cases <- list(
    gapped_const = tibble::tibble(
      year = 1953:1964,
      value = c(NA, 100, NA, NA, 100, NA, NA, 100, rep(NA_real_, 4L)),
      obs_sd = rep(0.03, 12L)
    ),
    irregular_const = tibble::tibble(
      year = c(1953L, 1956L, 1960L, 1964L),
      value = c(100, NA_real_, 100, 100),
      obs_sd = rep(0.03, 4L)
    ),
    near_const = tibble::tibble(
      year = 1953:1964,
      value = c(NA, 100, 100 * exp(1e-7), 100, rep(NA_real_, 8L)),
      obs_sd = rep(0.03, 12L)
    ),
    tiny_collinear = tibble::tibble(
      year = 1953:1964,
      value = c(
        NA,
        100,
        NA,
        100 * exp(1e-6),
        NA,
        100 * exp(2e-6),
        rep(NA_real_, 6L)
      ),
      obs_sd = rep(1e-4, 12L)
    )
  )
  for (sub in three_anchor_cases) {
    out <- impute_whep_panel(
      sub,
      value,
      method = "kalman_llt",
      options = list(obs_sd_col = "obs_sd")
    )
    obs_mask <- is.finite(sub$value)
    testthat::expect_identical(out$value[obs_mask], sub$value[obs_mask])
    testthat::expect_true(all(is.finite(out$value) & out$value > 0))
    testthat::expect_true(all(is.finite(out$sd_log) & out$sd_log > 0))
    testthat::expect_true(all(out$lower < out$value & out$upper > out$value))
  }

  # Non-constant and collinear 3-anchor series under both StructTS and
  # StructTS-failure fallback paths
  df_3_collin <- tibble::tibble(
    year = 1953:1964,
    value = c(NA, 100, 110, 121, rep(NA_real_, 8L))
  )
  df_3_curved <- tibble::tibble(
    year = 1953:1964,
    value = c(NA, 100, NA, 130, NA, 190, rep(NA_real_, 6L))
  )
  for (sub in list(df_3_collin, df_3_curved)) {
    res_norm <- impute_whep_panel(sub, value, method = "kalman_llt")
    testthat::expect_true(all(is.finite(res_norm$value) & res_norm$value > 0))
    testthat::expect_true(all(is.finite(res_norm$sd_log) & res_norm$sd_log > 0))
  }

  testthat::local_mocked_bindings(
    StructTS = function(...) stop("simulated StructTS failure"),
    .package = "stats"
  )
  for (sub in list(df_3_collin, df_3_curved)) {
    res_fb <- impute_whep_panel(sub, value, method = "kalman_llt")
    obs_mask <- is.finite(sub$value)
    testthat::expect_identical(res_fb$value[obs_mask], sub$value[obs_mask])
    testthat::expect_true(all(is.finite(res_fb$value) & res_fb$value > 0))
    testthat::expect_true(all(is.finite(res_fb$sd_log) & res_fb$sd_log > 0))
    testthat::expect_true(all(
      res_fb$lower < res_fb$value & res_fb$upper > res_fb$value
    ))
  }

  # 4-anchor fallback still computes sample variance of second differences
  y4 <- log(c(100, 110, 130, 170))
  obs4 <- c(1L, 2L, 3L, 4L)
  v4 <- whep:::.pm_llt_estimate_vars(y4, obs4, 0.03^2)
  expected_q_slp <- max(1e-6, stats::var(diff(diff(y4) / diff(obs4))) / 6)
  testthat::expect_equal(v4$q_slp, expected_q_slp, tolerance = 1e-15)
})

testthat::test_that("all panel methods survive 0-, 1-, 2-, 3-, and 4-anchor edge cases", {
  edge_series <- list(
    all_na = tibble::tibble(year = 2000:2004, value = rep(NA_real_, 5L)),
    zeros_only = tibble::tibble(
      year = 2000:2004,
      value = c(0, NA_real_, 0, NA_real_, 0)
    ),
    one_row = tibble::tibble(year = 2000L, value = 100),
    one_anchor = tibble::tibble(
      year = 2000:2004,
      value = c(NA_real_, NA_real_, 100, NA_real_, NA_real_)
    ),
    two_const = tibble::tibble(
      year = 2000:2004,
      value = c(NA_real_, 100, NA_real_, 100, NA_real_)
    ),
    two_inc = tibble::tibble(
      year = 2000:2004,
      value = c(NA_real_, 100, NA_real_, 140, NA_real_)
    ),
    three_const = tibble::tibble(
      year = 2000:2006,
      value = c(NA_real_, 100, NA_real_, 100, NA_real_, 100, NA_real_)
    ),
    three_hump = tibble::tibble(
      year = 2000:2006,
      value = c(NA_real_, 100, NA_real_, 150, NA_real_, 110, NA_real_)
    ),
    four_const = tibble::tibble(
      year = 2000:2006,
      value = c(NA_real_, 100, 100, NA_real_, 100, 100, NA_real_)
    )
  )

  methods <- c(
    "kalman_llt",
    "monotone_cubic",
    "ssm_local",
    "ssm_peer",
    "ssm_proxy",
    "interp_log",
    "interp_linear",
    "carry_last",
    "leave_open"
  )
  prob_methods <- c("kalman_llt", "ssm_local", "ssm_peer", "ssm_proxy")

  for (nm in names(edge_series)) {
    base <- edge_series[[nm]]
    n_yr <- nrow(base)
    px_seq <- seq(10, length.out = n_yr)
    panel <- dplyr::bind_rows(
      dplyr::mutate(base, polity_code = "T", region = "R1", proxy = px_seq),
      dplyr::mutate(
        base,
        polity_code = "P1",
        region = "R1",
        value = 200 * (1.05^(seq_len(n_yr) - 1L)),
        proxy = px_seq
      ),
      dplyr::mutate(
        base,
        polity_code = "P2",
        region = "R1",
        value = 300 * (1.05^(seq_len(n_yr) - 1L)),
        proxy = px_seq
      ),
      dplyr::mutate(
        base,
        polity_code = "P3",
        region = "R1",
        value = 150 * (1.05^(seq_len(n_yr) - 1L)),
        proxy = px_seq
      )
    )
    has_anchor <- any(is.finite(base$value) & base$value > 0)

    for (m in methods) {
      opts <- switch(
        m,
        ssm_peer = list(peer_by = "region"),
        ssm_proxy = list(
          proxy_col = "proxy",
          proxy_beta = "eb",
          peer_by = "region"
        ),
        list()
      )
      res <- impute_whep_panel(
        panel,
        value,
        .by = "polity_code",
        method = m,
        options = opts
      )
      sub <- res |> dplyr::filter(.data$polity_code == "T")

      testthat::expect_false(any(is.nan(sub$value) | is.infinite(sub$value)))
      if (!has_anchor) {
        miss_mask <- is.na(base$value)
        testthat::expect_true(all(is.na(sub$value[miss_mask])))
        testthat::expect_true(all(sub$status[miss_mask] == "unfilled"))
      } else if (!identical(m, "leave_open")) {
        obs_mask <- is.finite(base$value) & base$value > 0
        testthat::expect_identical(sub$value[obs_mask], base$value[obs_mask])
        testthat::expect_true(all(is.finite(sub$value) & sub$value > 0))
        if (m %in% prob_methods) {
          testthat::expect_true(all(is.finite(sub$sd_log) & sub$sd_log > 0))
        }
        if (identical(m, "monotone_cubic") && identical(nm, "three_hump")) {
          testthat::expect_true(all(sub$value >= 100 & sub$value <= 150))
        }
      }
    }
  }
})

testthat::test_that("impute_whep_panel contiguous span path matches segment_col path on shuffled multi-group input", {
  # Interleave rows from two groups and two items in scrambled year order,
  # carrying an extra unused metadata column to verify narrow projection.
  df <- tibble::tibble(
    polity_code = c(
      "B",
      "A",
      "B",
      "A",
      "B",
      "A",
      "B",
      "A",
      "B",
      "A",
      "B",
      "A"
    ),
    item_code = rep(c(1L, 1L, 1L, 1L, 1L, 1L), 2L),
    year = c(
      2005L,
      2003L,
      2001L,
      2005L,
      2004L,
      2001L,
      2002L,
      2004L,
      2003L,
      2002L,
      2000L,
      2000L
    ),
    value = c(150, 40, NA, 60, 140, NA, NA, 50, 120, NA, NA, NA),
    proxy = c(15, 4, 10, 6, 14, 2, 11, 5, 12, 3, 9, 1),
    extra_meta = paste0("row_", seq_len(12L)),
    seg = rep(1L, 12L)
  )

  fast <- impute_whep_panel(
    df,
    value,
    time_col = year,
    .by = c("polity_code", "item_code"),
    method = "ssm_proxy",
    options = list(proxy_col = "proxy", proxy_beta = 1.0)
  )
  via_seg <- impute_whep_panel(
    df,
    value,
    time_col = year,
    .by = c("polity_code", "item_code"),
    method = "ssm_proxy",
    options = list(proxy_col = "proxy", proxy_beta = 1.0, segment_col = "seg")
  )

  expected_ord <- order(df$polity_code, df$item_code, df$year)
  testthat::expect_null(attr(fast, ".internal.selfref"))
  testthat::expect_identical(fast$extra_meta, df$extra_meta[expected_ord])
  testthat::expect_identical(fast$extra_meta, via_seg$extra_meta)
  testthat::expect_identical(fast$polity_code, via_seg$polity_code)
  testthat::expect_identical(fast$year, via_seg$year)
  testthat::expect_identical(fast$value, via_seg$value)
  testthat::expect_identical(fast$sd_log, via_seg$sd_log)
  testthat::expect_identical(fast$status, via_seg$status)
  testthat::expect_identical(fast$distance, via_seg$distance)
  testthat::expect_identical(fast$gap_position, via_seg$gap_position)
})

testthat::test_that("leave-one-out peer median matches direct median on odd/even/tied peer pools and non-contiguous segments", {
  yrs <- 2000L:2005L
  rates_even <- c(0.05, 0.05, 0.10, 0.20)
  rates_odd <- c(0.02, 0.08, 0.08, 0.12, 0.25)

  make_grp <- function(prefix, region_lbl, rates) {
    dplyr::bind_rows(lapply(seq_along(rates), function(i) {
      v <- 100 * exp(rates[[i]] * (yrs - 2000L))
      if (i == 1L) {
        v[c(3L, 4L)] <- NA_real_
      }
      tibble::tibble(
        polity_code = paste0(prefix, i),
        region = region_lbl,
        year = yrs,
        value = v
      )
    }))
  }

  panel <- dplyr::bind_rows(
    make_grp("E", "R_EVEN", rates_even),
    make_grp("O", "R_ODD", rates_odd)
  )

  work <- whep:::.pm_prepare_work_table(
    panel,
    val_nm = "value",
    time_nm = "year",
    .by = "polity_code",
    method = "ssm_peer",
    opt = whep:::.pm_parse_impute_options(
      list(peer_by = "region", peer_min_donors = 2L),
      panel,
      "ssm_peer",
      "polity_code",
      "year"
    )
  )
  pidx <- whep:::.pm_build_peer_index(work)
  opt <- whep:::.pm_parse_impute_options(
    list(peer_by = "region", peer_min_donors = 2L, peer_shrink = 5),
    panel,
    "ssm_peer",
    "polity_code",
    "year"
  )

  for (p_idx in seq_along(rates_odd)) {
    sid <- paste0("O", p_idx)
    pd <- whep:::.pm_compute_peer_drift(yrs, "R_ODD", sid, pidx, opt)
    exp_med <- stats::median(rates_odd[-p_idx])
    testthat::expect_equal(pd$g_raw[[2L]], exp_med, tolerance = 1e-12)
  }
  for (p_idx in seq_along(rates_even)) {
    sid <- paste0("E", p_idx)
    pd <- whep:::.pm_compute_peer_drift(yrs, "R_EVEN", sid, pidx, opt)
    exp_med <- stats::median(rates_even[-p_idx])
    testthat::expect_equal(pd$g_raw[[2L]], exp_med, tolerance = 1e-12)
  }

  df_nc <- tibble::tibble(
    polity_code = rep("A", 6L),
    year = 2000L:2005L,
    seg = c("s1", "s2", "s1", "s2", "s1", "s2"),
    value = c(100, 500, NA_real_, NA_real_, 121, 605)
  )
  res_nc <- impute_whep_panel(
    df_nc,
    value,
    .by = "polity_code",
    method = "interp_log",
    options = list(segment_col = "seg")
  )
  testthat::expect_equal(res_nc$value[[3L]], 110, tolerance = 1e-10)
  testthat::expect_equal(res_nc$value[[4L]], 550, tolerance = 1e-10)
})

testthat::test_that("sd_scale with method column does not leak across absent methods", {
  df <- tibble::tibble(
    polity_code = rep("ESP", 8L),
    year = seq.int(2013L, 2020L),
    value = c(100, 110, 121, NA_real_, NA_real_, 161, 177, 195)
  )
  cal_tbl <- tibble::tribble(
    ~method,      ~gap_position, ~scale_factor, ~rel_sd,
    "ssm_local",  "interior",    2.5,           NA_real_,
    "interp_log", "interior",    NA_real_,      0.35
  )
  cal_det_only <- cal_tbl[cal_tbl$method == "interp_log", ]
  cal_with_na <- dplyr::bind_rows(
    cal_tbl,
    tibble::tibble(
      method = NA_character_,
      gap_position = "interior",
      scale_factor = 4.0,
      rel_sd = 0.90
    )
  )

  # Direct helper checks: absent method falls back to uncalibrated default
  testthat::expect_equal(
    whep:::.pm_resolve_sd_scale(
      "interior",
      cal_tbl,
      is_ssm = TRUE,
      method = "kalman_llt"
    ),
    1.0,
    tolerance = 0
  )
  testthat::expect_true(is.na(whep:::.pm_resolve_sd_scale(
    "interior",
    cal_det_only,
    is_ssm = FALSE,
    method = "carry_last"
  )))

  # End-to-end impute_whep_panel: absent methods stay uncalibrated
  kal_raw <- whep::impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "kalman_llt"
  )
  kal_cal <- whep::impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "kalman_llt",
    options = list(sd_scale = cal_tbl)
  )
  testthat::expect_equal(kal_cal$sd_log, kal_raw$sd_log, tolerance = 1e-12)

  cl_cal <- whep::impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "carry_last",
    options = list(sd_scale = cal_det_only)
  )
  testthat::expect_true(all(is.na(cl_cal$sd_log[c(4L, 5L)])))

  # Present methods still receive their exact calibrated values even with NA rows
  ssm_raw <- whep::impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_local"
  )
  ssm_cal <- whep::impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "ssm_local",
    options = list(sd_scale = cal_with_na)
  )
  testthat::expect_equal(
    ssm_cal$sd_log[c(4L, 5L)],
    ssm_raw$sd_log[c(4L, 5L)] * 2.5,
    tolerance = 1e-12
  )

  il_cal <- whep::impute_whep_panel(
    df,
    value,
    .by = "polity_code",
    method = "interp_log",
    options = list(sd_scale = cal_with_na)
  )
  testthat::expect_equal(il_cal$sd_log[c(4L, 5L)], c(0.35, 0.35), tolerance = 0)
})

testthat::test_that("single-column .by and peer_by handle NA and empty strings without merging or crashing", {
  # (a) NA series must not merge into preceding series "D" on ..seg_key path
  df_na <- tibble::tribble(
    ~polity_code,  ~peer, ~year, ~value,
    "D",           "G1",  2001L, 50,
    "D",           "G1",  2002L, 50,
    "D",           "G1",  2003L, 50,
    "D",           "G1",  2004L, 50,
    "D",           "G1",  2005L, 50,
    NA_character_, "G2",  2010L, NA_real_,
    NA_character_, "G2",  2011L, NA_real_,
    NA_character_, "G2",  2012L, 1000,
    NA_character_, "G2",  2013L, 1000,
    NA_character_, "G2",  2014L, 1000
  )
  out_na <- whep::impute_whep_panel(
    df_na,
    value,
    year,
    .by = "polity_code",
    method = "ssm_peer",
    options = list(peer_by = "peer")
  )
  na_rows <- out_na[is.na(out_na$polity_code) & out_na$year %in% 2010L:2011L, ]
  testthat::expect_equal(na_rows$value, c(1000, 1000), tolerance = 1e-6)
  testthat::expect_identical(na_rows$gap_position, c("backward", "backward"))

  # Literal "NA" stays separate from NA_character_
  df_lit <- dplyr::bind_rows(
    df_na,
    tibble::tibble(
      polity_code = "NA",
      peer = "G3",
      year = 2010L:2014L,
      value = c(200, 200, 200, 200, 200)
    )
  )
  out_lit <- whep::impute_whep_panel(
    df_lit,
    value,
    year,
    .by = "polity_code",
    method = "ssm_peer",
    options = list(peer_by = "peer")
  )
  na_rows_lit <- out_lit[
    is.na(out_lit$polity_code) & out_lit$year %in% 2010L:2011L,
  ]
  testthat::expect_equal(na_rows_lit$value, c(1000, 1000), tolerance = 1e-6)

  # (b) Overlapping years between "D" and NA_character_ must not crash findInterval
  df_ov <- tibble::tibble(
    polity_code = c(rep("D", 4L), rep(NA_character_, 4L)),
    peer = c(rep("G1", 4L), rep("G2", 4L)),
    year = c(2001L:2004L, 2001L:2004L),
    value = c(50, 50, 50, 50, NA_real_, 1000, 1000, 1000)
  )
  out_ov <- whep::impute_whep_panel(
    df_ov,
    value,
    year,
    .by = "polity_code",
    method = "ssm_peer",
    options = list(peer_by = "peer")
  )
  ov_na <- out_ov[is.na(out_ov$polity_code) & out_ov$year == 2001L, ]
  testthat::expect_equal(ov_na$value, 1000, tolerance = 1e-6)
  testthat::expect_identical(ov_na$gap_position, "backward")

  # (c) Empty string "" in .by and peer_by must not crash list2env()
  df_emp <- tibble::tibble(
    polity_code = c(rep("", 5L), rep("A", 5L), rep("B", 5L)),
    peer = c(rep("", 5L), rep("", 5L), rep("", 5L)),
    year = rep(2001L:2005L, 3L),
    value = c(10, NA_real_, 12, 13, 14, 20, 22, 24, 26, 28, 30, 33, 36, 39, 42)
  )
  out_emp <- whep::impute_whep_panel(
    df_emp,
    value,
    year,
    .by = "polity_code",
    method = "ssm_peer",
    options = list(peer_by = "peer", peer_min_donors = 2L)
  )
  emp_fill <- out_emp[out_emp$polity_code == "" & out_emp$year == 2002L, ]
  testthat::expect_true(is.finite(emp_fill$value))
  testthat::expect_identical(emp_fill$status, "imputed")

  # Direct coverage of .pm_env_key() (empty vec, "", NA, "NA", >9000 bytes)
  testthat::expect_identical(whep:::.pm_env_key(character(0)), character(0))
  long_key <- strrep("x", 9500L)
  ek <- whep:::.pm_env_key(c("", "NA", NA_character_, long_key))
  testthat::expect_false(anyNA(ek))
  testthat::expect_true(all(nzchar(ek)))
  testthat::expect_identical(length(unique(ek)), 4L)
  testthat::expect_true(all(nchar(ek, type = "bytes") < 10000L))
  testthat::expect_identical(
    whep:::.pm_vec_same(
      c("A", NA_character_, NA_character_),
      c("A", "A", NA_character_)
    ),
    c(TRUE, FALSE, TRUE)
  )
})

testthat::test_that("impute_whep_panel rejects NaN in proxy_sd_col like Inf", {
  mk <- function(s) {
    tibble::tibble(
      polity_code = "A",
      year = 2000L:2005L,
      value = c(10, NA_real_, 14, 16, 18, 20),
      proxy = c(10, 12, 14, 16, 18, 20),
      psd = c(s, 0.1, 0.1, 0.1, 0.1, 0.1)
    )
  }
  testthat::expect_error(
    whep::impute_whep_panel(
      mk(Inf),
      value,
      year,
      .by = "polity_code",
      method = "ssm_proxy",
      options = list(proxy_col = "proxy", proxy_sd_col = "psd")
    ),
    "finite and non-negative"
  )
  testthat::expect_error(
    whep::impute_whep_panel(
      mk(NaN),
      value,
      year,
      .by = "polity_code",
      method = "ssm_proxy",
      options = list(proxy_col = "proxy", proxy_sd_col = "psd")
    ),
    "finite and non-negative"
  )
})
