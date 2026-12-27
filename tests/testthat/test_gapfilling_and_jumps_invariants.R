# Offline invariant, boundary, and input-contract tests for gapfilling
# (`R/gapfilling.R`) and series-jump detection (`R/check_series_jumps.R`).

# Constant-series identity & idempotency ---------------------------------------

testthat::test_that("constant-series identity holds across all gapfillers and jump check", {
  constants <- c(42.5, 0, -13.25, 1e-8, 1e8)

  for (val_c in constants) {
    val_a <- c(NA_real_, val_c, NA_real_, NA_real_, val_c, NA_real_, val_c)
    val_b <- c(val_c, NA_real_, val_c, NA_real_, NA_real_, val_c, NA_real_)
    df <- tibble::tibble(
      grp = rep(c("a", "b"), each = 7L),
      year = rep(2000L:2006L, times = 2L),
      val = c(val_a, val_b),
      chg = rep(0, 14L)
    )

    lin_grp <- whep::fill_linear(df, val, .by = "grp")
    lin_ung <- whep::fill_linear(
      dplyr::filter(df, .data$grp == "a") |> dplyr::select(-"grp"),
      val
    )
    log_grp <- whep::fill_linear(df, val, log_space = TRUE, .by = "grp")

    testthat::expect_equal(lin_grp$val, rep(val_c, 14L), tolerance = 1e-12)
    testthat::expect_equal(lin_ung$val, rep(val_c, 7L), tolerance = 1e-12)
    testthat::expect_equal(log_grp$val, rep(val_c, 14L), tolerance = 1e-12)
    testthat::expect_identical(
      lin_grp$source_val[!is.na(df$val)],
      rep("Original", sum(!is.na(df$val)))
    )

    # Constant series with a full centered smoothing window also stays constant.
    sm_df <- tibble::tibble(
      grp = "a",
      year = 2000L:2008L,
      val = c(NA, val_c, val_c, val_c, NA, NA, val_c, val_c, val_c)
    )
    sm_res <- whep::fill_linear(
      sm_df,
      val,
      value_smooth_window = 3L,
      .by = "grp"
    )
    testthat::expect_equal(sm_res$val, rep(val_c, 9L), tolerance = 1e-12)

    # interp_vec recovers constant c on interior and rule = 2 exterior points.
    x_anc <- c(2000, 2003, 2010)
    y_anc <- rep(val_c, 3L)
    x_out <- c(1998, 2000, 2001.5, 2006, 2010, 2014)
    iv_lin <- whep::interp_vec(x_anc, y_anc, x_out, rule = 2L)
    iv_log <- whep::interp_vec(x_anc, y_anc, x_out, log_space = TRUE, rule = 2L)
    testthat::expect_equal(
      iv_lin$y,
      rep(val_c, length(x_out)),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      iv_log$y,
      rep(val_c, length(x_out)),
      tolerance = 1e-12
    )

    # fill_sum with zero change preserves constant series after initial anchor.
    sum_df <- tibble::tibble(
      grp = "b",
      year = 2000L:2006L,
      val = c(val_c, NA, val_c, NA, NA, val_c, NA),
      chg = rep(0, 7L)
    )
    sum_res <- whep::fill_sum(sum_df, val, chg, .by = "grp")
    testthat::expect_equal(sum_res$val, rep(val_c, 7L), tolerance = 1e-12)
  }

  # Positive constant series + constant positive proxy -> constant everywhere
  # (backward, linear bridge, geometric bridge, and forward fill).
  proxy_const <- tibble::tibble(
    grp = "a",
    year = 2000L:2011L,
    val = c(NA, 25, NA, 25, NA, NA, NA, NA, 25, NA, NA, NA),
    proxy = rep(100, 12L)
  )
  pg_res <- whep::fill_proxy_growth(
    proxy_const,
    val,
    proxy_col = "proxy",
    .by = "grp",
    max_gap_linear = 2,
    verbose = FALSE
  )
  testthat::expect_equal(pg_res$val, rep(25, 12L), tolerance = 1e-12)

  # Filled positive constant series produces zero jumps under both dropout modes.
  for (dr in c(FALSE, TRUE)) {
    testthat::expect_identical(
      nrow(whep::check_series_jumps(
        pg_res,
        val,
        .by = "grp",
        ratio_bounds = c(0.999999, 1.000001),
        dropouts = dr,
        verbose = FALSE
      )),
      0L
    )
  }
})

testthat::test_that("gapfilling is idempotent, fill_sum inverts differences, and proxy recovers proportional series", {
  base_df <- tibble::tibble(
    grp = rep(c("a", "b"), each = 8L),
    year = rep(2000L:2007L, times = 2L),
    val = c(
      c(NA, 10, NA, NA, 40, NA, 50, NA),
      c(100, NA, NA, NA, NA, 200, NA, 240)
    ),
    chg = c(
      c(10, 5, 5, 10, 10, 5, 5, 5),
      c(100, 20, 20, 20, 20, 20, 20, 20)
    ),
    proxy = c(
      c(10, 10, 15, 25, 40, 45, 50, 60),
      c(50, 55, 65, 80, 90, 100, 110, 120)
    )
  )

  # Idempotency of fill_linear: full fill, breaks-only carry, and guarded
  # interior-only interpolation (rejected interior gaps stay NA across passes).
  fl_1 <- whep::fill_linear(base_df, val, log_space = TRUE, .by = "grp")
  fl_2 <- whep::fill_linear(fl_1, val, log_space = TRUE, .by = "grp")
  testthat::expect_equal(fl_2$val, fl_1$val, tolerance = 1e-12)

  fl_b1 <- whep::fill_linear(base_df, val, .by = "grp", breaks = 2004)
  fl_b2 <- whep::fill_linear(fl_b1, val, .by = "grp", breaks = 2004)
  testthat::expect_equal(fl_b2$val, fl_b1$val, tolerance = 1e-12)

  fl_g1 <- whep::fill_linear(
    base_df,
    val,
    .by = "grp",
    fill_forward = FALSE,
    fill_backward = FALSE,
    max_gap = 2,
    max_jump = 3,
    breaks = 2004
  )
  fl_g2 <- whep::fill_linear(
    fl_g1,
    val,
    .by = "grp",
    fill_forward = FALSE,
    fill_backward = FALSE,
    max_gap = 2,
    max_jump = 3,
    breaks = 2004
  )
  testthat::expect_equal(fl_g2$val, fl_g1$val, tolerance = 1e-12)
  testthat::expect_identical(is.na(fl_g2$val), is.na(fl_g1$val))
  testthat::expect_true(anyNA(fl_g1$val))

  # Idempotency of fill_sum and fill_proxy_growth.
  fs_1 <- whep::fill_sum(base_df, val, chg, .by = "grp")
  fs_2 <- whep::fill_sum(fs_1, val, chg, .by = "grp")
  testthat::expect_equal(fs_2$val, fs_1$val, tolerance = 1e-12)

  pg_1 <- whep::fill_proxy_growth(
    base_df,
    val,
    "proxy",
    .by = "grp",
    max_gap_linear = 2,
    verbose = FALSE
  )
  pg_2 <- whep::fill_proxy_growth(
    pg_1,
    val,
    "proxy",
    .by = "grp",
    max_gap_linear = 2,
    verbose = FALSE
  )
  testthat::expect_equal(pg_2$val, pg_1$val, tolerance = 1e-12)

  # Telescoping inverse invariant for fill_sum: exact first differences recover
  # any nonlinear trajectory under arbitrary masks (including all-NA start=TRUE).
  true_a <- c(12.5, 19.0, 15.25, 31.75, 31.75, 48.0, 22.5)
  true_b <- c(5.0, 8.5, 13.0, 21.5, 34.5, 56.0, 90.5)
  diff_df <- tibble::tibble(
    grp = rep(c("a", "b"), each = 7L),
    year = rep(2010L:2016L, times = 2L),
    truth = c(true_a, true_b),
    chg = c(true_a[1L], diff(true_a), true_b[1L], diff(true_b)),
    val = c(true_a[1L], NA, NA, true_a[4L], rep(NA_real_, 10L))
  )
  rec_sum <- whep::fill_sum(
    diff_df,
    val,
    chg,
    start_with_zero = TRUE,
    .by = "grp"
  )
  testthat::expect_equal(rec_sum$val, diff_df$truth, tolerance = 1e-12)

  # Exact proportionality recovery for fill_proxy_growth across backward,
  # geometric bridge (max_gap_linear = 0), and forward segments.
  proxy_path <- c(20, 25, 18, 27, 40, 36, 54, 60, 48, 72)
  scale_k <- 3.5
  prop_df <- tibble::tibble(
    grp = "p",
    year = 2000L:2009L,
    proxy = proxy_path,
    val = c(
      NA,
      NA,
      scale_k * proxy_path[3L],
      rep(NA_real_, 4L),
      scale_k * proxy_path[8L],
      NA,
      NA
    )
  )
  prop_filled <- whep::fill_proxy_growth(
    prop_df,
    val,
    "proxy",
    .by = "grp",
    max_gap_linear = 0,
    verbose = FALSE
  )
  testthat::expect_equal(
    prop_filled$val,
    scale_k * proxy_path,
    tolerance = 1e-10
  )

  # Jump flags on the proportionally recovered series match those on proxy.
  fl_val <- whep::check_series_jumps(
    prop_filled,
    val,
    .by = "grp",
    ratio_bounds = c(0.8, 1.35),
    verbose = FALSE
  )
  fl_prx <- whep::check_series_jumps(
    prop_filled,
    proxy,
    .by = "grp",
    ratio_bounds = c(0.8, 1.35),
    verbose = FALSE
  )
  testthat::expect_identical(fl_val$year, fl_prx$year)
  testthat::expect_equal(fl_val$ratio, fl_prx$ratio, tolerance = 1e-10)
})

# Monotone interpolation bounds, AM-GM & equivariance --------------------------

testthat::test_that("fill_linear and interp_vec preserve monotonicity and strict endpoint bounds", {
  testthat::skip_if_not_installed("pointblank")

  panel <- tibble::tribble(
    ~grp,       ~year, ~val,
    "inc_irr",  1850L,  10,
    "inc_irr",  1853L,  NA,
    "inc_irr",  1861L,  NA,
    "inc_irr",  1875L,  60,
    "inc_irr",  1882L,  NA,
    "inc_irr",  1900L, 200,
    "dec_irr",  1850L, 400,
    "dec_irr",  1855L,  NA,
    "dec_irr",  1868L,  NA,
    "dec_irr",  1875L, 100,
    "dec_irr",  1890L,  NA,
    "dec_irr",  1900L,  25,
    "step_nd",  2000L,   5,
    "step_nd",  2001L,  NA,
    "step_nd",  2002L,   5,
    "step_nd",  2003L,  NA,
    "step_nd",  2004L,  NA,
    "step_nd",  2005L,  20,
    "step_nd",  2006L,  NA,
    "step_nd",  2007L,  20
  )

  for (use_log in c(FALSE, TRUE)) {
    filled <- whep::fill_linear(
      panel,
      val,
      log_space = use_log,
      .by = "grp"
    )

    pointblank::expect_col_vals_not_null(filled, "val")
    allowed_src <- c(
      "Original",
      "Linear interpolation",
      "Log-linear interpolation"
    )
    pointblank::expect_col_vals_in_set(filled, "source_val", allowed_src)

    # Check monotonicity per group and segment-local endpoint bounds.
    for (g in unique(panel$grp)) {
      sub_in <- dplyr::filter(panel, .data$grp == g) |> dplyr::arrange(year)
      sub_out <- dplyr::filter(filled, .data$grp == g) |> dplyr::arrange(year)
      sub_ung <- whep::fill_linear(
        dplyr::select(sub_in, -"grp"),
        val,
        log_space = use_log
      )
      testthat::expect_equal(sub_out$val, sub_ung$val, tolerance = 1e-12)

      diffs <- diff(sub_out$val)
      if (g == "inc_irr") {
        testthat::expect_true(all(diffs > 0))
      } else if (g == "dec_irr") {
        testthat::expect_true(all(diffs < 0))
      } else {
        testthat::expect_true(all(diffs >= -1e-12))
      }

      # Every filled interior gap lies within [min(left, right), max(left, right)]
      # and strictly inside when endpoints differ.
      anc_idx <- which(!is.na(sub_in$val))
      for (k in seq_len(length(anc_idx) - 1L)) {
        i0 <- anc_idx[k]
        i1 <- anc_idx[k + 1L]
        if (i1 - i0 <= 1L) {
          next
        }
        mid_vals <- sub_out$val[(i0 + 1L):(i1 - 1L)]
        lo_ep <- min(sub_in$val[i0], sub_in$val[i1])
        hi_ep <- max(sub_in$val[i0], sub_in$val[i1])
        testthat::expect_true(all(mid_vals >= lo_ep - 1e-12))
        testthat::expect_true(all(mid_vals <= hi_ep + 1e-12))
        if (lo_ep < hi_ep) {
          testthat::expect_true(all(mid_vals > lo_ep & mid_vals < hi_ep))
        }
      }

      # interp_vec matches fill_linear and obeys identical monotonicity & bounds.
      iv <- whep::interp_vec(
        sub_in$year[anc_idx],
        sub_in$val[anc_idx],
        xout = sub_in$year,
        log_space = use_log
      )
      testthat::expect_equal(iv$y, sub_out$val, tolerance = 1e-12)
    }
  }
})

testthat::test_that("AM-GM inequality and affine, scale, reciprocal, and time equivariance hold", {
  # Strictly positive unequal anchors (increasing and decreasing segments).
  df <- tibble::tribble(
    ~grp,  ~year, ~val,
    "up",  2000L,    4,
    "up",  2001L,   NA,
    "up",  2003L,   NA,
    "up",  2006L,  100,
    "dn",  2000L,  200,
    "dn",  2002L,   NA,
    "dn",  2005L,   NA,
    "dn",  2006L,    8,
    "eq",  2000L,   15,
    "eq",  2002L,   NA,
    "eq",  2006L,   15
  )

  df_ord <- dplyr::arrange(df, .data$grp, .data$year)
  lin <- whep::fill_linear(df, val, log_space = FALSE, .by = "grp")
  logf <- whep::fill_linear(df, val, log_space = TRUE, .by = "grp")
  testthat::expect_identical(lin$grp, df_ord$grp)
  testthat::expect_identical(lin$year, df_ord$year)
  testthat::expect_identical(logf$grp, df_ord$grp)

  # AM-GM: for unequal positive anchors, min < y_log < y_lin < max strictly.
  for (g in c("up", "dn")) {
    is_gap <- df_ord$grp == g & is.na(df_ord$val)
    anc <- df_ord$val[df_ord$grp == g & !is.na(df_ord$val)]
    lo_ep <- min(anc)
    hi_ep <- max(anc)
    testthat::expect_true(all(logf$val[is_gap] > lo_ep))
    testthat::expect_true(all(logf$val[is_gap] < lin$val[is_gap]))
    testthat::expect_true(all(lin$val[is_gap] < hi_ep))
  }
  # Equal anchors: equality holds in AM-GM.
  eq_gap <- df_ord$grp == "eq" & is.na(df_ord$val)
  testthat::expect_equal(logf$val[eq_gap], lin$val[eq_gap], tolerance = 1e-12)

  # Linear affine equivariance: fill_linear(a * y + b) == a * fill_linear(y) + b
  a_coef <- -2.75
  b_shift <- 140
  df_aff <- dplyr::mutate(df, val = a_coef * .data$val + b_shift)
  lin_aff <- whep::fill_linear(df_aff, val, .by = "grp")
  testthat::expect_equal(
    lin_aff$val,
    a_coef * lin$val + b_shift,
    tolerance = 1e-11
  )

  # Same affine equivariance for interp_vec.
  x_a <- c(2000, 2006, 2015)
  y_a <- c(4, 100, 25)
  x_o <- c(2001, 2003, 2009, 2013)
  iv_base <- whep::interp_vec(x_a, y_a, x_o)
  iv_aff <- whep::interp_vec(x_a, a_coef * y_a + b_shift, x_o)
  testthat::expect_equal(
    iv_aff$y,
    a_coef * iv_base$y + b_shift,
    tolerance = 1e-11
  )

  # Log-linear positive homogeneity (scale equivariance) & reciprocal symmetry.
  k_pos <- 7.25
  log_scaled <- whep::fill_linear(
    dplyr::mutate(df, val = .data$val * k_pos),
    val,
    log_space = TRUE,
    .by = "grp"
  )
  testthat::expect_equal(log_scaled$val, logf$val * k_pos, tolerance = 1e-11)

  iv_log <- whep::interp_vec(x_a, y_a, x_o, log_space = TRUE)
  iv_inv <- whep::interp_vec(x_a, 1 / y_a, x_o, log_space = TRUE)
  testthat::expect_equal(iv_inv$y, 1 / iv_log$y, tolerance = 1e-12)

  # Time-axis affine invariance (t -> s * t + c, s > 0) for linear & log-linear.
  s_time <- 4.5
  c_time <- -9000
  df_t <- dplyr::mutate(df, year = s_time * .data$year + c_time)
  testthat::expect_equal(
    whep::fill_linear(df_t, val, log_space = FALSE, .by = "grp")$val,
    lin$val,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    whep::fill_linear(df_t, val, log_space = TRUE, .by = "grp")$val,
    logf$val,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    whep::interp_vec(
      s_time * x_a + c_time,
      y_a,
      s_time * x_o + c_time,
      log_space = TRUE
    )$y,
    iv_log$y,
    tolerance = 1e-12
  )
})

# Non-negativity preservation --------------------------------------------------

testthat::test_that("non-negativity and strict positivity are preserved across all gapfillers", {
  testthat::skip_if_not_installed("pointblank")

  nonneg_df <- tibble::tribble(
    ~grp,  ~year, ~val, ~chg,
    "z",   2000L,   NA,  0,
    "z",   2001L,    0,  0,
    "z",   2002L,   NA,  2.5,
    "z",   2003L,   NA,  0,
    "z",   2004L, 1e-9,  1.0,
    "z",   2005L,   NA,  5.0,
    "z",   2006L,  1e9,  0,
    "z",   2007L,   NA,  0.5,
    "pos", 2000L,   NA,  1,
    "pos", 2001L, 1e-6,  0,
    "pos", 2002L,   NA,  3,
    "pos", 2003L,   NA,  4,
    "pos", 2004L,  500,  0,
    "pos", 2005L,   NA,  2,
    "pos", 2006L, 0.25,  0,
    "pos", 2007L,   NA,  1
  )

  for (use_log in c(FALSE, TRUE)) {
    res_fl <- whep::fill_linear(
      nonneg_df,
      val,
      log_space = use_log,
      .by = "grp"
    )
    pointblank::expect_col_vals_gte(res_fl, "val", 0)
    pos_only <- dplyr::filter(res_fl, .data$grp == "pos")
    pointblank::expect_col_vals_gt(pos_only, "val", 0)
  }

  # Smoothed + guarded fill_linear also stays non-negative on non-NA outputs.
  res_sm <- whep::fill_linear(
    nonneg_df,
    val,
    value_smooth_window = 3L,
    max_gap = 2,
    breaks = 2005,
    .by = "grp"
  )
  pointblank::expect_col_vals_gte(
    dplyr::filter(res_sm, !is.na(.data$val)),
    "val",
    0
  )

  # interp_vec preserves >= 0 on non-negative anchors and > 0 on positive ones.
  for (use_log in c(FALSE, TRUE)) {
    for (rl in c(1L, 2L)) {
      iv_nn <- whep::interp_vec(
        c(0, 5, 10, 20),
        c(0, 1e-9, 1e6, 0),
        xout = c(-2, 0, 2.5, 7.5, 15, 25),
        log_space = use_log,
        rule = rl
      )
      testthat::expect_true(all(iv_nn$y[!is.na(iv_nn$y)] >= 0))

      iv_pos <- whep::interp_vec(
        c(0, 5, 10, 20),
        c(1e-6, 10, 1e6, 0.5),
        xout = c(-2, 0, 2.5, 7.5, 15, 25),
        log_space = use_log,
        rule = rl
      )
      testthat::expect_true(all(iv_pos$y[!is.na(iv_pos$y)] > 0))
    }
  }

  # fill_sum with non-negative anchors and non-negative changes stays >= 0
  # and is non-decreasing across every filled gap run.
  for (swz in c(FALSE, TRUE)) {
    res_fs <- whep::fill_sum(
      nonneg_df,
      val,
      chg,
      start_with_zero = swz,
      .by = "grp"
    )
    pointblank::expect_col_vals_gte(
      dplyr::filter(res_fs, !is.na(.data$val)),
      "val",
      0
    )
    # Within each filled gap cell that has a non-NA predecessor, val >= prev.
    for (g in unique(nonneg_df$grp)) {
      sub <- dplyr::filter(res_fs, .data$grp == g) |> dplyr::arrange(year)
      filled_i <- which(sub$source_val == "Filled with sum")
      filled_i <- filled_i[filled_i > 1L]
      prev_ok <- filled_i[!is.na(sub$val[filled_i - 1L])]
      testthat::expect_true(all(sub$val[prev_ok] >= sub$val[prev_ok - 1L]))
    }
  }

  # fill_proxy_growth with strictly positive anchors and positive proxy
  # (including a steep -90% proxy drop) stays strictly positive everywhere.
  pg_pos_df <- tibble::tibble(
    grp = "a",
    year = 2000L:2011L,
    val = c(NA, 100, NA, 80, NA, NA, NA, NA, 120, NA, NA, NA),
    proxy = c(50, 100, 10, 20, 2, 4, 8, 16, 32, 3.2, 6.4, 0.64)
  )
  pg_pos <- whep::fill_proxy_growth(
    pg_pos_df,
    val,
    "proxy",
    .by = "grp",
    max_gap_linear = 2,
    verbose = FALSE
  )
  pointblank::expect_col_vals_not_null(pg_pos, "val")
  pointblank::expect_col_vals_gt(pg_pos, "val", 0)

  # When proxy hits zero, fill_proxy_growth never produces negative, NaN, or Inf:
  # trailing forward fill hits 0 (>= 0), geometric bridge & backward stay NA.
  pg_zero_df <- tibble::tibble(
    grp = "a",
    year = 2000L:2006L,
    val = c(NA, 100, NA, NA, NA, 200, NA),
    proxy = c(0, 10, 5, 0, 5, 10, 0)
  )
  pg_zero <- whep::fill_proxy_growth(
    pg_zero_df,
    val,
    "proxy",
    .by = "grp",
    max_gap_linear = 1,
    verbose = FALSE
  )
  non_na_z <- pg_zero$val[!is.na(pg_zero$val)]
  testthat::expect_true(all(is.finite(non_na_z) & non_na_z >= 0))
  testthat::expect_equal(pg_zero$val[7L], 0)
  testthat::expect_true(all(is.na(pg_zero$val[c(1L, 3L, 4L, 5L)])))
})

# Exact jump-threshold detection in check_series_jumps -------------------------

testthat::test_that("check_series_jumps enforces exact closed ratio_bounds, strict min_value, and disjoint bands", {
  testthat::skip_if_not_installed("pointblank")

  eps <- 1e-7
  bound_cases <- list(
    c(0.5, 2.0),
    c(0.8, 1.25),
    c(0.25, 3.0),
    c(0.99, 1.01)
  )

  for (rb in bound_cases) {
    lo <- rb[1L]
    hi <- rb[2L]
    df_b <- tibble::tribble(
      ~grp,       ~year, ~val,
      "at_lo",    2000L, 100,
      "at_lo",    2001L, 100 * lo,
      "below_lo", 2000L, 100,
      "below_lo", 2001L, 100 * lo * (1 - eps),
      "at_hi",    2000L, 100,
      "at_hi",    2001L, 100 * hi,
      "above_hi", 2000L, 100,
      "above_hi", 2001L, 100 * hi * (1 + eps),
      "inside",   2000L, 100,
      "inside",   2001L, 100 * (lo + hi) / 2
    )
    fl <- whep::check_series_jumps(
      df_b,
      val,
      .by = "grp",
      ratio_bounds = rb,
      verbose = FALSE
    )
    testthat::expect_setequal(fl$grp, c("below_lo", "above_hi"))
    testthat::expect_equal(
      fl$ratio,
      fl$value / fl$prev_value,
      tolerance = 1e-12
    )
    testthat::expect_true(all(fl$ratio < lo | fl$ratio > hi))
    pointblank::expect_col_exists(
      fl,
      c("grp", "year", "prev_value", "value", "ratio", "allowlisted")
    )
    pointblank::expect_col_vals_equal(fl, "allowlisted", FALSE)
  }

  # Strict min_value > gate symmetry on both prev_value and value, plus dropout.
  m_val <- 25
  df_min <- tibble::tribble(
    ~grp,          ~year, ~val,
    "prev_eq",     2000L, m_val,
    "prev_eq",     2001L, m_val * 10,
    "curr_eq",     2000L, m_val * 10,
    "curr_eq",     2001L, m_val,
    "prev_gt",     2000L, m_val * (1 + eps),
    "prev_gt",     2001L, m_val * 10,
    "curr_gt",     2000L, m_val * 10,
    "curr_gt",     2001L, m_val * (1 + eps),
    "drop_eq",     2000L, m_val,
    "drop_eq",     2001L, 0,
    "drop_gt",     2000L, m_val * (1 + eps),
    "drop_gt",     2001L, 0,
    "miss_eq",     2000L, m_val,
    "miss_gt",     2000L, m_val * (1 + eps)
  )
  fl_nodrop <- whep::check_series_jumps(
    df_min,
    val,
    .by = "grp",
    ratio_bounds = c(0.5, 2.0),
    min_value = m_val,
    dropouts = FALSE,
    verbose = FALSE
  )
  testthat::expect_setequal(fl_nodrop$grp, c("prev_gt", "curr_gt"))

  fl_drop <- whep::check_series_jumps(
    df_min,
    val,
    .by = "grp",
    ratio_bounds = c(0.5, 2.0),
    min_value = m_val,
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_setequal(
    fl_drop$grp,
    c("prev_gt", "curr_gt", "drop_gt", "miss_gt")
  )
  drop_rows <- dplyr::filter(fl_drop, .data$grp %in% c("drop_gt", "miss_gt"))
  testthat::expect_equal(drop_rows$value, c(0, 0))
  testthat::expect_equal(drop_rows$ratio, c(0, 0))

  # Disjoint per-group bands (safe_lo > safe_hi path in .extract_band_hits):
  # default [0.8, 1.2], group "hi_band" gets [2.0, 3.0], "lo_band" gets [0.2, 0.5].
  df_dj <- tibble::tribble(
    ~grp,      ~year, ~val,
    "hi_band", 2000L, 100,
    "hi_band", 2001L, 100,
    "hi_band", 2002L, 200,
    "hi_band", 2003L, 600,
    "hi_band", 2004L, 1801,
    "lo_band", 2000L, 1000,
    "lo_band", 2001L, 500,
    "lo_band", 2002L, 100,
    "lo_band", 2003L, 100,
    "default", 2000L, 100,
    "default", 2001L, 120,
    "default", 2002L, 240
  )
  bands_dj <- tibble::tribble(
    ~grp,      ~lo, ~hi,
    "hi_band", 2.0, 3.0,
    "lo_band", 0.2, 0.5
  )
  fl_dj <- whep::check_series_jumps(
    df_dj,
    val,
    .by = "grp",
    ratio_bounds = c(0.8, 1.2),
    bands = bands_dj,
    verbose = FALSE
  )
  testthat::expect_identical(
    fl_dj$grp,
    c("default", "hi_band", "hi_band", "lo_band")
  )
  testthat::expect_identical(fl_dj$year, c(2002L, 2001L, 2004L, 2003L))

  # Negative values are never flagged when min_value = 0 (even with dropouts).
  df_neg <- tibble::tibble(
    grp = "neg",
    year = 2000L:2003L,
    val = c(100, -50, -300, 100)
  )
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      df_neg,
      val,
      .by = "grp",
      dropouts = TRUE,
      verbose = FALSE
    )),
    0L
  )

  # Allowlist invariance: never drops or duplicates rows, only toggles flag.
  allow_dup <- tibble::tibble(
    grp = c("hi_band", "hi_band", "nonexistent"),
    year = c(2001L, 2001L, 2002L)
  )
  fl_al <- whep::check_series_jumps(
    df_dj,
    val,
    .by = "grp",
    ratio_bounds = c(0.8, 1.2),
    bands = bands_dj,
    allowlist = allow_dup,
    verbose = FALSE
  )
  testthat::expect_identical(
    dplyr::select(fl_al, -"allowlisted"),
    dplyr::select(fl_dj, -"allowlisted")
  )
  testthat::expect_identical(
    fl_al$allowlisted,
    fl_al$grp == "hi_band" & fl_al$year == 2001L
  )
})

testthat::test_that("gapfilling guards compose consistently with check_series_jumps", {
  # Log-linear interpolation across an m-year gap yields constant step ratio
  # r = (v1 / v0)^(1 / (m + 1)): bounds just outside r flag 0 steps, bounds
  # just inside r flag all m + 1 steps.
  v0 <- 10
  v1 <- 160
  m_gap <- 3L
  r_step <- (v1 / v0)^(1 / (m_gap + 1))

  log_df <- tibble::tibble(
    grp = "a",
    year = 2000L:2004L,
    val = c(v0, NA, NA, NA, v1)
  )
  log_filled <- whep::fill_linear(log_df, val, log_space = TRUE, .by = "grp")

  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      log_filled,
      val,
      .by = "grp",
      ratio_bounds = c(0.5, r_step * (1 + 1e-6)),
      verbose = FALSE
    )),
    0L
  )
  fl_all_steps <- whep::check_series_jumps(
    log_filled,
    val,
    .by = "grp",
    ratio_bounds = c(0.5, r_step * (1 - 1e-6)),
    verbose = FALSE
  )
  testthat::expect_identical(nrow(fl_all_steps), m_gap + 1L)
  testthat::expect_equal(
    fl_all_steps$ratio,
    rep(r_step, m_gap + 1L),
    tolerance = 1e-12
  )

  # Linear interpolation on an increasing positive segment has strictly
  # decreasing consecutive ratios bounded above by the first step.
  lin_filled <- whep::fill_linear(log_df, val, log_space = FALSE, .by = "grp")
  r_first <- 1 + (v1 - v0) / ((m_gap + 1) * v0)
  lin_ratios <- lin_filled$val[-1L] / lin_filled$val[-nrow(lin_filled)]
  testthat::expect_true(all(diff(lin_ratios) < 0))
  testthat::expect_equal(lin_ratios[1L], r_first, tolerance = 1e-12)
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      lin_filled,
      val,
      .by = "grp",
      ratio_bounds = c(0.5, r_first * (1 + 1e-9)),
      verbose = FALSE
    )),
    0L
  )

  # max_jump = M on fill_linear (1-year gaps) and fill_proxy_growth guarantees
  # every newly filled consecutive transition satisfies ratio in [1/M, M].
  max_j <- 1.5
  guard_df <- tibble::tribble(
    ~grp, ~year, ~val, ~proxy,
    "ok", 2000L,  100,    100,
    "ok", 2001L,   NA,    120,
    "ok", 2002L,  144,    144,
    "ok", 2003L,   NA,    172.8,
    "ok", 2004L,   NA,    350,
    "hi", 2000L,  100,    100,
    "hi", 2001L,   NA,    300,
    "hi", 2002L,  400,    400
  )
  fl_mj <- whep::fill_linear(
    guard_df,
    val,
    .by = "grp",
    max_jump = max_j,
    fill_forward = FALSE,
    fill_backward = FALSE
  )
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      fl_mj,
      val,
      .by = "grp",
      ratio_bounds = c(1 / max_j - 1e-9, max_j + 1e-9),
      verbose = FALSE
    )),
    0L
  )
  pg_mj <- whep::fill_proxy_growth(
    guard_df,
    val,
    "proxy",
    .by = "grp",
    max_jump = max_j,
    max_gap_linear = 0,
    verbose = FALSE
  )
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      pg_mj,
      val,
      .by = "grp",
      ratio_bounds = c(1 / max_j - 1e-9, max_j + 1e-9),
      verbose = FALSE
    )),
    0L
  )

  # Regime break filled with fill_linear(breaks = 1991) aligns cleanly with
  # check_series_jumps(allowlist = ...) on the break year.
  reg_df <- tibble::tibble(
    grp = "a",
    year = 1988L:1994L,
    val = c(100, NA, 110, 300, NA, NA, 330)
  )
  reg_filled <- whep::fill_linear(reg_df, val, .by = "grp", breaks = 1991)
  reg_jumps <- whep::check_series_jumps(
    reg_filled,
    val,
    .by = "grp",
    ratio_bounds = c(0.7, 1.4),
    allowlist = tibble::tibble(grp = "a", year = 1991L),
    verbose = FALSE
  )
  testthat::expect_identical(nrow(reg_jumps), 1L)
  testthat::expect_identical(reg_jumps$year, 1991L)
  testthat::expect_true(all(reg_jumps$allowlisted))
})

# Empty-tibble, single-point, and all-NA boundary handling ---------------------

testthat::test_that("empty 0-row tibbles and empty vectors preserve schema across all five functions", {
  empty_df <- tibble::tibble(
    grp = character(),
    region = character(),
    year = integer(),
    val = double(),
    proxy = double(),
    chg = double(),
    extra = factor(character(), levels = c("x", "y"))
  )

  fl_e_grp <- whep::fill_linear(
    empty_df,
    val,
    .by = "grp",
    log_space = TRUE,
    value_smooth_window = 3L,
    max_gap = 5,
    max_jump = 2,
    breaks = 2000
  )
  fl_e_ung <- whep::fill_linear(empty_df, val)
  testthat::expect_true(tibble::is_tibble(fl_e_grp))
  testthat::expect_identical(nrow(fl_e_grp), 0L)
  testthat::expect_identical(names(fl_e_grp), c(names(empty_df), "source_val"))
  testthat::expect_type(fl_e_grp$source_val, "character")
  testthat::expect_identical(fl_e_ung, fl_e_grp)

  for (swz in c(FALSE, TRUE)) {
    fs_e <- whep::fill_sum(
      empty_df,
      val,
      chg,
      start_with_zero = swz,
      .by = "grp"
    )
    testthat::expect_true(tibble::is_tibble(fs_e))
    testthat::expect_identical(nrow(fs_e), 0L)
    testthat::expect_identical(names(fs_e), c(names(empty_df), "source_val"))
    testthat::expect_type(fs_e$source_val, "character")
  }

  pg_e_clean <- whep::fill_proxy_growth(
    empty_df,
    val,
    "proxy",
    .by = "grp",
    max_gap = NULL,
    output_format = "clean",
    verbose = FALSE
  )
  pg_e_det <- whep::fill_proxy_growth(
    empty_df,
    val,
    "proxy:region",
    .by = "grp",
    output_format = "detailed",
    verbose = FALSE
  )
  testthat::expect_true(tibble::is_tibble(pg_e_clean))
  testthat::expect_identical(nrow(pg_e_clean), 0L)
  testthat::expect_identical(
    names(pg_e_clean),
    c(names(empty_df), "source_val")
  )
  testthat::expect_true(tibble::is_tibble(pg_e_det))
  testthat::expect_identical(nrow(pg_e_det), 0L)
  testthat::expect_true("growth_1_proxy_region" %in% names(pg_e_det))

  # check_series_jumps preserves empty typed schema for character, factor, Date.
  empty_typed <- tibble::tibble(
    grp = factor(character(), levels = c("a", "b")),
    day = as.Date(character()),
    val = double()
  )
  for (dr in list(FALSE, TRUE, "grp")) {
    cj_e <- whep::check_series_jumps(
      empty_typed,
      val,
      time_col = day,
      .by = "grp",
      bands = tibble::tibble(
        grp = factor("a", levels = c("a", "b")),
        lo = 0.5,
        hi = 2.0
      ),
      allowlist = tibble::tibble(
        grp = factor("a", levels = c("a", "b")),
        day = as.Date("2000-01-01")
      ),
      dropouts = dr,
      verbose = FALSE
    )
    testthat::expect_true(tibble::is_tibble(cj_e))
    testthat::expect_identical(nrow(cj_e), 0L)
    testthat::expect_identical(
      names(cj_e),
      c("grp", "day", "prev_value", "value", "ratio", "allowlisted")
    )
    testthat::expect_s3_class(cj_e$grp, "factor")
    testthat::expect_s3_class(cj_e$day, "Date")
    testthat::expect_type(cj_e$prev_value, "double")
    testthat::expect_type(cj_e$value, "double")
    testthat::expect_type(cj_e$ratio, "double")
    testthat::expect_type(cj_e$allowlisted, "logical")
  }

  # interp_vec empty anchors and empty xout.
  iv_ea <- whep::interp_vec(numeric(0), numeric(0), xout = c(2000, 2005))
  testthat::expect_identical(iv_ea$y, c(NA_real_, NA_real_))
  testthat::expect_identical(iv_ea$method, c(NA_character_, NA_character_))

  iv_eb <- whep::interp_vec(
    numeric(0),
    numeric(0),
    xout = numeric(0),
    log_space = TRUE
  )
  testthat::expect_identical(iv_eb$y, numeric(0))
  testthat::expect_identical(iv_eb$method, character(0))
})

testthat::test_that("single-point and all-NA inputs behave cleanly with zero cross-group leakage", {
  # Single-row observed and single-row NA across all functions.
  one_ok <- tibble::tibble(
    grp = "a",
    region = "eu",
    year = 2000L,
    val = 42,
    proxy = 10,
    chg = 5
  )
  one_na <- dplyr::mutate(one_ok, val = NA_real_)

  fl_1ok <- whep::fill_linear(
    one_ok,
    val,
    log_space = TRUE,
    value_smooth_window = 3L,
    .by = "grp"
  )
  fl_1na <- whep::fill_linear(
    one_na,
    val,
    log_space = TRUE,
    value_smooth_window = 3L,
    .by = "grp"
  )
  testthat::expect_identical(fl_1ok$val, 42)
  testthat::expect_identical(fl_1ok$source_val, "Original")
  testthat::expect_true(is.na(fl_1na$val))
  testthat::expect_identical(fl_1na$source_val, "Gap not filled")

  fs_1ok <- whep::fill_sum(one_ok, val, chg, .by = "grp")
  fs_1na_t <- whep::fill_sum(
    one_na,
    val,
    chg,
    start_with_zero = TRUE,
    .by = "grp"
  )
  fs_1na_f <- whep::fill_sum(
    one_na,
    val,
    chg,
    start_with_zero = FALSE,
    .by = "grp"
  )
  fs_1na_c <- whep::fill_sum(
    dplyr::mutate(one_na, chg = NA_real_),
    val,
    chg,
    start_with_zero = TRUE,
    .by = "grp"
  )
  testthat::expect_identical(fs_1ok$val, 42)
  testthat::expect_identical(fs_1ok$source_val, "Original")
  testthat::expect_identical(fs_1na_t$val, 5)
  testthat::expect_identical(fs_1na_t$source_val, "Filled with sum")
  testthat::expect_true(is.na(fs_1na_f$val))
  testthat::expect_identical(fs_1na_f$source_val, NA_character_)
  testthat::expect_true(is.na(fs_1na_c$val))
  testthat::expect_identical(fs_1na_c$source_val, NA_character_)

  pg_1ok <- whep::fill_proxy_growth(
    one_ok,
    val,
    "proxy",
    .by = "grp",
    verbose = FALSE
  )
  pg_1na <- whep::fill_proxy_growth(
    one_na,
    val,
    "proxy",
    .by = "grp",
    verbose = FALSE
  )
  testthat::expect_identical(pg_1ok$val, 42)
  testthat::expect_identical(pg_1ok$source_val, "original")
  testthat::expect_true(is.na(pg_1na$val))
  testthat::expect_identical(pg_1na$source_val, "missing")

  # interp_vec with single anchor returns NA even at xout == anchor and rule = 2.
  iv_1 <- whep::interp_vec(2000, 42, xout = c(1999, 2000, 2001), rule = 2L)
  testthat::expect_identical(iv_1$y, rep(NA_real_, 3L))
  testthat::expect_identical(iv_1$method, rep(NA_character_, 3L))

  # check_series_jumps: 1-row table -> 0 rows; 1-row-per-group staggered panel
  # has 0 flags without dropouts, but flags the early single-point dropout.
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      one_ok,
      val,
      .by = "grp",
      dropouts = TRUE,
      verbose = FALSE
    )),
    0L
  )
  staggered_1pt <- tibble::tibble(
    grp = c("early", "late"),
    year = c(2000L, 2001L),
    val = c(50, 50)
  )
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      staggered_1pt,
      val,
      .by = "grp",
      dropouts = FALSE,
      verbose = FALSE
    )),
    0L
  )
  fl_1pt_drop <- whep::check_series_jumps(
    staggered_1pt,
    val,
    .by = "grp",
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(fl_1pt_drop$grp, "early")
  testthat::expect_identical(fl_1pt_drop$year, 2001L)
  testthat::expect_equal(fl_1pt_drop$value, 0)
  testthat::expect_equal(fl_1pt_drop$ratio, 0)

  # Standalone logical all-NA column in fill_linear.
  lgl_na <- tibble::tibble(
    grp = c("a", "a", "b", "b"),
    year = c(2000L, 2001L, 2000L, 2001L),
    val = NA
  )
  fl_lna <- whep::fill_linear(lgl_na, val, log_space = TRUE, .by = "grp")
  testthat::expect_true(all(is.na(fl_lna$val)))
  testthat::expect_identical(fl_lna$source_val, rep("Gap not filled", 4L))

  # Mixed panel with one all-NA group alongside a valid group: zero leakage.
  mixed_na <- tibble::tibble(
    region = rep("eu", 8L),
    grp = rep(c("all_na", "valid"), each = 4L),
    year = rep(2000L:2003L, times = 2L),
    val = c(NA, NA, NA, NA, 100, NA, NA, 133.1),
    proxy = rep(c(10, 11, 12.1, 13.31), times = 2L),
    chg = c(1, 2, NA, 4, 0, 5, 5, 0)
  )

  fl_mix <- whep::fill_linear(
    mixed_na,
    val,
    log_space = TRUE,
    .by = "grp"
  )
  testthat::expect_true(all(is.na(fl_mix$val[fl_mix$grp == "all_na"])))
  testthat::expect_equal(
    fl_mix$val[fl_mix$grp == "valid"],
    c(100, 110, 121, 133.1),
    tolerance = 1e-10
  )

  fs_mix_f <- whep::fill_sum(
    mixed_na,
    val,
    chg,
    start_with_zero = FALSE,
    .by = "grp"
  )
  testthat::expect_true(all(is.na(fs_mix_f$val[fs_mix_f$grp == "all_na"])))
  testthat::expect_equal(
    fs_mix_f$val[fs_mix_f$grp == "valid"],
    c(100, 105, 110, 133.1)
  )

  # With start_with_zero = TRUE, NA in change halts cumsum cleanly at that row.
  fs_mix_t <- whep::fill_sum(
    mixed_na,
    val,
    chg,
    start_with_zero = TRUE,
    .by = "grp"
  )
  testthat::expect_equal(
    fs_mix_t$val[fs_mix_t$grp == "all_na"],
    c(1, 3, NA, NA)
  )
  testthat::expect_identical(
    fs_mix_t$source_val[fs_mix_t$grp == "all_na"],
    c("Filled with sum", "Filled with sum", NA_character_, NA_character_)
  )

  pg_mix <- whep::fill_proxy_growth(
    mixed_na,
    val,
    proxy_col = c("proxy", "val:region"),
    .by = "grp",
    max_gap_linear = 0,
    verbose = FALSE
  )
  testthat::expect_true(all(is.na(pg_mix$val[pg_mix$grp == "all_na"])))
  testthat::expect_equal(
    pg_mix$val[pg_mix$grp == "valid"],
    c(100, 110, 121, 133.1),
    tolerance = 1e-10
  )

  # All-NA proxy leaves gaps unfilled cleanly without error.
  pg_na_prx <- whep::fill_proxy_growth(
    dplyr::mutate(mixed_na, proxy = NA_real_),
    val,
    proxy_col = "proxy",
    .by = "grp",
    max_gap_linear = 0,
    verbose = FALSE
  )
  testthat::expect_equal(pg_na_prx$val, mixed_na$val)

  # interp_vec with all-NA x or all-infinite x returns NA without error.
  for (bad_x in list(rep(NA_real_, 3L), c(-Inf, Inf, Inf))) {
    iv_bx <- whep::interp_vec(bad_x, c(1, 2, 3), xout = c(2000, 2001))
    testthat::expect_identical(iv_bx$y, c(NA_real_, NA_real_))
    testthat::expect_identical(iv_bx$method, c(NA_character_, NA_character_))
  }

  # check_series_jumps on all-NA values & mixed panel with all-NA sibling.
  all_na_val <- tibble::tibble(
    grp = c("a", "a", "a"),
    year = 2000L:2002L,
    val = rep(NA_real_, 3L)
  )
  for (dr in c(FALSE, TRUE)) {
    testthat::expect_identical(
      nrow(whep::check_series_jumps(
        all_na_val,
        val,
        .by = "grp",
        dropouts = dr,
        verbose = FALSE
      )),
      0L
    )
  }
  mix_j <- tibble::tibble(
    grp = rep(c("na_grp", "real"), each = 3L),
    year = rep(2000L:2002L, times = 2L),
    val = c(NA, NA, NA, 100, 100, 250)
  )
  fl_mj <- whep::check_series_jumps(
    mix_j,
    val,
    .by = "grp",
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(fl_mj$grp, "real")
  testthat::expect_identical(fl_mj$year, 2002L)
})

# Comprehensive invalid-argument aborts ----------------------------------------

testthat::test_that("fill_linear and interp_vec abort cleanly on invalid arguments", {
  df <- tibble::tibble(
    grp = c("a", "a", "a"),
    year = 2000L:2002L,
    val = c(10, NA, 20)
  )

  for (bad_ls in list(NA, c(TRUE, FALSE), 1, "yes", NULL)) {
    testthat::expect_error(
      whep::fill_linear(df, val, log_space = bad_ls),
      "log_space"
    )
    testthat::expect_error(
      whep::interp_vec(c(1, 2), c(10, 20), xout = 1.5, log_space = bad_ls),
      "log_space"
    )
  }

  for (bad_mg in list(-0.1, -5, NA_real_, NaN, "3", c(1, 2), NULL)) {
    testthat::expect_error(
      whep::fill_linear(df, val, max_gap = bad_mg),
      "max_gap"
    )
  }

  for (bad_mj in list(0, 0.99, -2, NA_real_, NaN, "2", c(1, 2), NULL)) {
    testthat::expect_error(
      whep::fill_linear(df, val, max_jump = bad_mj),
      "max_jump"
    )
  }

  for (bad_brk in list(Inf, -Inf, NaN, NA_real_, c(2001, Inf))) {
    testthat::expect_error(
      whep::fill_linear(df, val, breaks = bad_brk),
      "breaks"
    )
  }
  testthat::expect_error(
    whep::fill_linear(df, val, breaks = c("grp", NA_character_)),
    "breaks"
  )
  testthat::expect_error(
    whep::fill_linear(df, val, breaks = "no_such_col"),
    "no_such_col"
  )
  for (bad_brk_type in list(TRUE, list(2001))) {
    testthat::expect_error(
      whep::fill_linear(df, val, breaks = bad_brk_type),
      "breaks"
    )
  }

  # interp_vec length mismatch and invalid rule values.
  testthat::expect_error(
    whep::interp_vec(c(1, 2, 3), c(10, 20), xout = 1.5),
    "same length"
  )
  for (bad_rule in list(0, 3, 1.5, NA_real_, c(1, 2), "1", Inf, NULL)) {
    testthat::expect_error(
      whep::interp_vec(c(1, 2), c(10, 20), xout = 1.5, rule = bad_rule),
      "rule"
    )
  }
})

testthat::test_that("fill_proxy_growth aborts cleanly on invalid arguments and enforces fill_scope", {
  df <- tibble::tibble(
    grp = rep("a", 4L),
    year = 2000L:2003L,
    val = c(10, NA, NA, 20),
    proxy = c(1, 2, 3, 4),
    in_scope = c(TRUE, NA, TRUE, TRUE)
  )

  testthat::expect_error(
    whep::fill_proxy_growth(
      df,
      val,
      "proxy",
      time_col = no_time,
      verbose = FALSE
    ),
    "Time column"
  )
  testthat::expect_error(
    whep::fill_proxy_growth(df, no_val, "proxy", verbose = FALSE),
    "Value column"
  )
  testthat::expect_error(
    whep::fill_proxy_growth(
      df,
      val,
      "proxy",
      .by = c("grp", "missing_grp"),
      verbose = FALSE
    ),
    "Group columns"
  )

  for (bad_w in list(0, -1, 1.5, c(1L, 3L), "3", TRUE)) {
    testthat::expect_error(
      whep::fill_proxy_growth(
        df,
        val,
        "proxy",
        value_smooth_window = bad_w,
        verbose = FALSE
      ),
      "value_smooth_window"
    )
  }
  testthat::expect_error(
    whep::fill_proxy_growth(
      df,
      val,
      "proxy",
      value_smooth_window = NA_real_,
      verbose = FALSE
    )
  )

  for (bad_pw in list(0, -1, 2.5, NULL, c(1L, 2L), "1", TRUE)) {
    testthat::expect_error(
      whep::fill_proxy_growth(
        df,
        val,
        "proxy",
        proxy_smooth_window = bad_pw,
        verbose = FALSE
      ),
      "proxy_smooth_window"
    )
  }
  testthat::expect_error(
    whep::fill_proxy_growth(
      df,
      val,
      "proxy",
      proxy_smooth_window = NA_real_,
      verbose = FALSE
    )
  )

  for (bad_mg in list(-1, NA_real_, NaN, "5", c(1, 2))) {
    testthat::expect_error(
      whep::fill_proxy_growth(
        df,
        val,
        "proxy",
        max_gap = bad_mg,
        verbose = FALSE
      ),
      "max_gap"
    )
  }
  # max_gap = NULL is explicitly allowed (unlimited).
  pg_null_mg <- whep::fill_proxy_growth(
    df,
    val,
    "proxy",
    .by = "grp",
    max_gap = NULL,
    verbose = FALSE
  )
  testthat::expect_false(anyNA(pg_null_mg$val))

  for (bad_mgl in list(-1, NA_real_, NULL, "3", c(1, 2))) {
    testthat::expect_error(
      whep::fill_proxy_growth(
        df,
        val,
        "proxy",
        max_gap_linear = bad_mgl,
        verbose = FALSE
      ),
      "max_gap"
    )
  }

  for (bad_mj in list(0.5, 0, -1, NA_real_, NULL, "2", c(1, 2))) {
    testthat::expect_error(
      whep::fill_proxy_growth(
        df,
        val,
        "proxy",
        max_jump = bad_mj,
        verbose = FALSE
      ),
      "max_jump"
    )
  }

  # Invalid fill_scope aborts; valid fill_scope treats NA mask entries as FALSE.
  testthat::expect_error(
    whep::fill_proxy_growth(
      df,
      val,
      "proxy",
      fill_scope = "bad",
      verbose = FALSE
    ),
    "fill_scope"
  )
  testthat::expect_error(
    whep::fill_proxy_growth(
      df,
      val,
      "proxy",
      fill_scope = c(TRUE, FALSE),
      verbose = FALSE
    ),
    "fill_scope"
  )
  scoped <- whep::fill_proxy_growth(
    df,
    val,
    "proxy",
    fill_scope = rlang::quo(in_scope),
    verbose = FALSE
  )
  testthat::expect_true(is.na(scoped$val[2L]))
  testthat::expect_identical(scoped$source_val[2L], "missing")
  testthat::expect_false(is.na(scoped$val[3L]))
})

testthat::test_that("check_series_jumps aborts cleanly on all invalid input contracts", {
  df <- tibble::tibble(
    grp = c("a", "a", "a"),
    year = 2000L:2002L,
    val = c(100, 100, 200)
  )

  for (bad_data in list(
    NULL,
    list(year = 2000:2001, val = c(1, 2)),
    matrix(1:4, 2)
  )) {
    testthat::expect_error(
      whep::check_series_jumps(bad_data, val, verbose = FALSE),
      "data frame"
    )
  }

  testthat::expect_error(
    whep::check_series_jumps(df, missing_val, verbose = FALSE),
    "missing_val"
  )
  testthat::expect_error(
    whep::check_series_jumps(df, val, time_col = missing_yr, verbose = FALSE),
    "missing_yr"
  )
  testthat::expect_error(
    whep::check_series_jumps(df, val, .by = "missing_grp", verbose = FALSE),
    "missing_grp"
  )

  for (bad_by in list(123, TRUE, c("grp", NA_character_))) {
    testthat::expect_error(
      whep::check_series_jumps(df, val, .by = bad_by, verbose = FALSE),
      "\\.by"
    )
  }
  testthat::expect_error(
    whep::check_series_jumps(df, val, .by = c("grp", "year"), verbose = FALSE),
    "time_col"
  )

  for (bad_bool in list(NA, 1, "TRUE", c(TRUE, FALSE))) {
    testthat::expect_error(
      whep::check_series_jumps(
        df,
        val,
        consecutive_only = bad_bool,
        verbose = FALSE
      ),
      "consecutive_only"
    )
    testthat::expect_error(
      whep::check_series_jumps(df, val, verbose = bad_bool),
      "verbose"
    )
  }

  for (bad_rb in list(
    0.5,
    c(0.5, 1.5, 2.0),
    c(0, 2),
    c(-1, 2),
    c(2, 0.5),
    c(1, 1),
    c(0.5, NA_real_),
    c("0.5", "2"),
    NULL
  )) {
    testthat::expect_error(
      whep::check_series_jumps(
        df,
        val,
        ratio_bounds = bad_rb,
        verbose = FALSE
      ),
      "ratio_bounds"
    )
  }

  for (bad_mv in list(-0.01, NA_real_, Inf, -Inf, NaN, c(0, 1), "0", NULL)) {
    testthat::expect_error(
      whep::check_series_jumps(df, val, min_value = bad_mv, verbose = FALSE),
      "min_value"
    )
  }

  for (bad_b in list(
    list(lo = 0.5, hi = 2),
    tibble::tibble(grp = "a", lo = 0.5),
    tibble::tibble(grp = "a", hi = 2),
    tibble::tibble(other = "a", lo = 0.5, hi = 2),
    tibble::tibble(grp = "a", lo = "0.5", hi = 2),
    tibble::tibble(grp = "a", lo = 0, hi = 2),
    tibble::tibble(grp = "a", lo = 2, hi = 1),
    tibble::tibble(grp = "a", lo = 1, hi = 1),
    tibble::tibble(grp = "a", lo = 0.5, hi = Inf),
    tibble::tibble(grp = "a", lo = NA_real_, hi = 2)
  )) {
    testthat::expect_error(
      whep::check_series_jumps(
        df,
        val,
        .by = "grp",
        bands = bad_b,
        verbose = FALSE
      ),
      "bands"
    )
  }

  for (bad_al in list(
    list(grp = "a", year = 2002L),
    tibble::tibble(grp = "a"),
    tibble::tibble(year = 2002L)
  )) {
    testthat::expect_error(
      whep::check_series_jumps(
        df,
        val,
        .by = "grp",
        allowlist = bad_al,
        verbose = FALSE
      ),
      "allowlist"
    )
  }

  for (bad_dr in list(NA, character(0), c("grp", NA_character_), 1, "other")) {
    testthat::expect_error(
      whep::check_series_jumps(
        df,
        val,
        .by = "grp",
        dropouts = bad_dr,
        verbose = FALSE
      ),
      "dropouts"
    )
  }
})
