# Offline tests for R/panel_disagg.R (temporal disaggregation / benchmarking)

disagg_hostile_orders <- function(df) {
  n <- nrow(df)
  scramble <- c(seq(2L, n, by = 2L), seq(1L, n, by = 2L))
  list(
    as_given = df,
    reversed = df[rev(seq_len(n)), , drop = FALSE],
    scrambled = df[scramble, , drop = FALSE]
  )
}

testthat::test_that("point-in-time census benchmarking hits every anchor exactly", {
  yrs <- 1860L:1910L
  t_idx <- seq_along(yrs) - 1
  indicator <- 100 + 2.5 * t_idx + 18 * sin(2 * pi * t_idx / 8)
  bi_true <- 1.15 + 0.006 * t_idx
  truth <- indicator * bi_true
  census_yrs <- seq(1860L, 1910L, by = 10L)

  panel <- tibble::tibble(
    polity_code = rep("ESP-1874-1931", length(yrs)),
    item_prod_code = rep(15L, length(yrs)),
    year = yrs,
    indicator = indicator,
    census = ifelse(yrs %in% census_yrs, truth, NA_real_)
  )

  for (m in c("denton_proportional", "denton_additive", "chow_lin")) {
    res <- disaggregate_benchmark_series(
      panel,
      indicator_col = indicator,
      benchmark_col = census,
      .by = c("polity_code", "item_prod_code"),
      method = m
    )

    testthat::expect_s3_class(res, "tbl_df")
    testthat::expect_false(dplyr::is_grouped_df(res))
    testthat::expect_equal(nrow(res), nrow(panel))
    testthat::expect_true(all(
      c(
        "polity_code",
        "item_prod_code",
        "year",
        "indicator",
        "census",
        "value_disagg",
        "method_disagg",
        "is_benchmark",
        "benchmark_id",
        "disagg_residual"
      ) %in%
        names(res)
    ))

    # Raw input columns remain unmodified (Policy 8)
    testthat::expect_equal(res$census, panel$census)
    testthat::expect_equal(res$indicator, panel$indicator)
    testthat::expect_true(all(res$method_disagg == m))
    testthat::expect_true(all(is.finite(res$value_disagg)))

    # Exact benchmark conservation on census years
    bm_mask <- yrs %in% census_yrs
    testthat::expect_equal(res$is_benchmark, bm_mask)
    testthat::expect_equal(res$benchmark_id[bm_mask], seq_along(census_yrs))
    testthat::expect_true(all(is.na(res$benchmark_id[!bm_mask])))
    testthat::expect_lt(
      max(abs(res$value_disagg[bm_mask] - panel$census[bm_mask])),
      1e-10
    )
    testthat::expect_lt(max(abs(res$disagg_residual[bm_mask])), 1e-10)
    testthat::expect_true(all(is.na(res$disagg_residual[!bm_mask])))

    if (requireNamespace("pointblank", quietly = TRUE)) {
      pointblank::expect_col_exists(res, "value_disagg")
      pointblank::expect_col_vals_not_null(res, "value_disagg")
      pointblank::expect_col_vals_in_set(
        res,
        "method_disagg",
        c("denton_proportional", "denton_additive", "chow_lin")
      )
    }
  }
})

testthat::test_that("period-aggregate benchmarks conserve sum, average, first, last", {
  yrs <- 1905L:1940L
  t_idx <- seq_along(yrs) - 1
  indicator <- 200 + 4 * t_idx + 20 * cos(2 * pi * t_idx / 6)

  panel <- tibble::tibble(
    polity_code = rep("FRA-1870-1940", length(yrs)),
    year = yrs,
    indicator = indicator
  )

  bm_tbl <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~benchmark,
    "FRA-1870-1940", 1909L,       1913L,     310,
    "FRA-1870-1940", 1924L,       1928L,     420,
    "FRA-1870-1940", 1934L,       1938L,     510
  )

  for (conv in c("sum", "average", "last", "first")) {
    bm_use <- bm_tbl
    if (conv == "sum") {
      bm_use$benchmark <- bm_tbl$benchmark * 5
    }

    for (m in c("denton_proportional", "denton_additive", "chow_lin")) {
      res <- disaggregate_benchmark_series(
        panel,
        indicator_col = indicator,
        benchmarks = bm_use,
        .by = "polity_code",
        method = m,
        conversion = conv
      )

      testthat::expect_true(all(is.finite(res$value_disagg)))
      for (k in seq_len(nrow(bm_use))) {
        s <- bm_use$start_year[[k]]
        e <- bm_use$end_year[[k]]
        target <- bm_use$benchmark[[k]]
        vals <- res$value_disagg[res$year >= s & res$year <= e]

        agg <- switch(
          conv,
          sum = sum(vals),
          average = mean(vals),
          last = vals[[length(vals)]],
          first = vals[[1L]]
        )
        testthat::expect_lt(abs(agg - target), 1e-10)
      }

      if (conv %in% c("sum", "average")) {
        testthat::expect_equal(sum(res$is_benchmark), 15L)
      } else if (conv == "last") {
        testthat::expect_equal(
          res$year[res$is_benchmark],
          c(1913L, 1928L, 1938L)
        )
      } else {
        testthat::expect_equal(
          res$year[res$is_benchmark],
          c(1909L, 1924L, 1934L)
        )
      }
      testthat::expect_lt(
        max(abs(res$disagg_residual[res$is_benchmark])),
        1e-10
      )
    }
  }
})

testthat::test_that("mixed point-in-time and multi-year per-row conversions work", {
  yrs <- 1900L:1940L
  panel <- tibble::tibble(
    polity_code = rep("ESP-1874-1931", length(yrs)),
    year = yrs,
    indicator = 100 + 3 * (yrs - 1900L) + 12 * sin(yrs),
    census = ifelse(
      yrs %in% c(1900L, 1920L),
      c(120, 210)[match(yrs, c(1900L, 1920L))],
      NA_real_
    )
  )

  bm_periods <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~benchmark, ~conv,
    "ESP-1874-1931", 1909L,       1913L,     175,        "average",
    "ESP-1874-1931", 1934L,       1938L,     1300,       "sum"
  )

  res <- disaggregate_benchmark_series(
    panel,
    indicator_col = indicator,
    benchmark_col = census,
    benchmarks = bm_periods,
    .by = "polity_code",
    method = "denton_proportional",
    options = list(conversion_col = "conv")
  )

  testthat::expect_equal(
    res$value_disagg[res$year == 1900L],
    120,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    res$value_disagg[res$year == 1920L],
    210,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    mean(res$value_disagg[res$year %in% 1909L:1913L]),
    175,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    sum(res$value_disagg[res$year %in% 1934L:1938L]),
    1300,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    unique(stats::na.omit(res$benchmark_id)),
    1L:4L
  )

  # Separate single-year benchmarks table keyed by `year`
  bm_pts <- tibble::tribble(
    ~polity_code,    ~year, ~benchmark,
    "ESP-1874-1931", 1900L, 120,
    "ESP-1874-1931", 1920L, 210
  )
  res_pts <- disaggregate_benchmark_series(
    panel,
    indicator_col = indicator,
    benchmarks = bm_pts,
    .by = "polity_code",
    method = "denton_proportional"
  )
  res_col <- disaggregate_benchmark_series(
    panel,
    indicator_col = indicator,
    benchmark_col = census,
    .by = "polity_code",
    method = "denton_proportional"
  )
  testthat::expect_equal(
    res_pts$value_disagg,
    res_col$value_disagg,
    tolerance = 1e-12
  )
})

testthat::test_that("exact proportionality, constant offset, and all-benchmarked identities hold", {
  yrs <- 1880L:1910L
  x <- 50 + 3 * (yrs - 1880L) + 15 * sin((yrs - 1880L) / 2)
  y_prop <- 2.5 * x
  y_add <- x + 42

  bm_yrs <- c(1880L, 1890L, 1900L, 1910L)
  df_prop <- tibble::tibble(
    year = yrs,
    indicator = x,
    census = ifelse(yrs %in% bm_yrs, y_prop, NA_real_)
  )
  df_add <- tibble::tibble(
    year = yrs,
    indicator = x,
    census = ifelse(yrs %in% bm_yrs, y_add, NA_real_)
  )

  # Proportional truth -> exact recovery under denton_proportional & chow_lin
  res_dp <- disaggregate_benchmark_series(
    df_prop,
    indicator_col = indicator,
    benchmark_col = census,
    method = "denton_proportional"
  )
  testthat::expect_equal(res_dp$value_disagg, y_prop, tolerance = 1e-10)

  res_cl <- disaggregate_benchmark_series(
    df_prop,
    indicator_col = indicator,
    benchmark_col = census,
    method = "chow_lin"
  )
  testthat::expect_equal(res_cl$value_disagg, y_prop, tolerance = 1e-10)

  # Period-average proportional truth
  bm_avg <- tibble::tribble(
    ~start_year, ~end_year, ~benchmark,
    1881L,       1885L,     mean(y_prop[yrs %in% 1881L:1885L]),
    1896L,       1900L,     mean(y_prop[yrs %in% 1896L:1900L]),
    1906L,       1910L,     mean(y_prop[yrs %in% 1906L:1910L])
  )
  res_dp_avg <- disaggregate_benchmark_series(
    df_prop,
    indicator_col = indicator,
    benchmarks = bm_avg,
    method = "denton_proportional",
    conversion = "average"
  )
  testthat::expect_equal(res_dp_avg$value_disagg, y_prop, tolerance = 1e-10)

  # Constant-offset truth -> exact recovery under denton_additive
  res_da <- disaggregate_benchmark_series(
    df_add,
    indicator_col = indicator,
    benchmark_col = census,
    method = "denton_additive"
  )
  testthat::expect_equal(res_da$value_disagg, y_add, tolerance = 1e-10)

  # All years benchmarked -> exact identity across all methods
  df_all <- tibble::tibble(
    year = yrs,
    indicator = x,
    census = y_prop + 7 * cos(yrs)
  )
  for (m in c("denton_proportional", "denton_additive", "chow_lin")) {
    res_all <- disaggregate_benchmark_series(
      df_all,
      indicator_col = indicator,
      benchmark_col = census,
      method = m
    )
    testthat::expect_equal(
      res_all$value_disagg,
      df_all$census,
      tolerance = 1e-10
    )
    testthat::expect_true(all(res_all$is_benchmark))
  }

  # Scale invariance of denton_proportional
  df_scaled <- df_prop
  df_scaled$indicator <- df_prop$indicator * 1e8
  res_scaled <- disaggregate_benchmark_series(
    df_scaled,
    indicator_col = indicator,
    benchmark_col = census,
    method = "denton_proportional"
  )
  testthat::expect_equal(
    res_scaled$value_disagg,
    res_dp$value_disagg,
    tolerance = 1e-10
  )
})

testthat::test_that("denton_proportional strictly beats linear interpolation and is KKT optimal", {
  yrs <- 1860L:1910L
  t_idx <- seq_along(yrs) - 1
  indicator <- 100 + 2 * t_idx + 28 * sin(2 * pi * t_idx / 7)
  bi_drift <- 1.0 + 0.008 * t_idx
  truth <- indicator * bi_drift
  census_yrs <- seq(1860L, 1910L, by = 10L)

  df <- tibble::tibble(
    year = yrs,
    indicator = indicator,
    census = ifelse(yrs %in% census_yrs, truth, NA_real_)
  )

  res <- disaggregate_benchmark_series(
    df,
    indicator_col = indicator,
    benchmark_col = census,
    method = "denton_proportional"
  )

  lin_interp <- stats::approx(
    x = census_yrs,
    y = truth[yrs %in% census_yrs],
    xout = yrs
  )$y

  non_bm <- !(yrs %in% census_yrs)
  mae_denton <- mean(abs(res$value_disagg[non_bm] - truth[non_bm]))
  mae_linear <- mean(abs(lin_interp[non_bm] - truth[non_bm]))
  rmse_denton <- sqrt(mean((res$value_disagg[non_bm] - truth[non_bm])^2))
  rmse_linear <- sqrt(mean((lin_interp[non_bm] - truth[non_bm])^2))

  testthat::expect_lt(mae_denton, mae_linear * 0.05)
  testthat::expect_lt(rmse_denton, rmse_linear * 0.05)

  # KKT optimality: any feasible perturbation increases first-difference penalty
  z_opt <- res$value_disagg / df$indicator
  obj_opt <- sum(diff(z_opt)^2)

  # Perturb non-benchmark interior years only (still satisfies C %*% hat_y == b)
  delta <- rep(0, length(yrs))
  delta[non_bm] <- 0.01 * sin(seq_len(sum(non_bm)))
  z_pert <- z_opt + delta
  obj_pert <- sum(diff(z_pert)^2)
  testthat::expect_lt(obj_opt, obj_pert)
})

testthat::test_that("denton_additive handles zero and negative indicators cleanly", {
  yrs <- 1900L:1920L
  t_idx <- seq_along(yrs) - 1
  indicator <- -20 + 3 * t_idx
  census_yrs <- c(1900L, 1910L, 1920L)
  census <- ifelse(
    yrs %in% census_yrs,
    c(-15, 18, 52)[match(yrs, census_yrs)],
    NA_real_
  )

  df <- tibble::tibble(year = yrs, indicator = indicator, census = census)

  res <- disaggregate_benchmark_series(
    df,
    indicator_col = indicator,
    benchmark_col = census,
    method = "denton_additive"
  )
  bm_mask <- yrs %in% census_yrs
  testthat::expect_true(all(is.finite(res$value_disagg)))
  testthat::expect_lt(
    max(abs(res$value_disagg[bm_mask] - census[bm_mask])),
    1e-10
  )

  # Proportional Denton must abort with typed error on non-positive indicator
  testthat::expect_error(
    disaggregate_benchmark_series(
      df,
      indicator_col = indicator,
      benchmark_col = census,
      method = "denton_proportional"
    ),
    class = "whep_disagg_nonpositive_indicator"
  )
})

testthat::test_that("chow_lin recovers linear relation, AR(1) residuals, and options", {
  yrs <- 1901L:1950L
  t_idx <- seq_along(yrs) - 1
  x <- 80 + 1.5 * t_idx + 22 * sin(2 * pi * t_idx / 9)

  # 1. Noiseless affine truth y = 30 + 1.8 * x -> exact recovery across periods
  y_affine <- 30 + 1.8 * x
  starts <- seq(1901L, 1946L, by = 5L)
  bm_affine <- tibble::tibble(
    start_year = starts,
    end_year = starts + 4L,
    benchmark = purrr::map_dbl(
      starts,
      function(s) mean(y_affine[yrs >= s & yrs <= s + 4L])
    )
  )
  df <- tibble::tibble(year = yrs, indicator = x)

  res_aff <- disaggregate_benchmark_series(
    df,
    indicator_col = indicator,
    benchmarks = bm_affine,
    method = "chow_lin",
    conversion = "average"
  )
  testthat::expect_equal(res_aff$value_disagg, y_affine, tolerance = 1e-9)

  # 2. Correlated AR(1) disturbance: maxlog outperforms static rho = 0
  yrs_ar <- 1851L:1950L
  t_ar <- seq_along(yrs_ar) - 1
  x_ar <- 80 + 25 * sin(2 * pi * t_ar / 9) + 10 * cos(2 * pi * t_ar / 17)
  starts_ar <- seq(1851L, 1946L, by = 5L)
  u <- numeric(length(yrs_ar))
  eps <- withr::with_seed(42L, stats::rnorm(length(yrs_ar), sd = 6))
  u[[1L]] <- eps[[1L]]
  for (i in 2:length(yrs_ar)) {
    u[[i]] <- 0.85 * u[[i - 1L]] + eps[[i]]
  }
  y_ar1 <- 25 + 1.6 * x_ar + u
  df_ar <- tibble::tibble(year = yrs_ar, indicator = x_ar)
  bm_ar1 <- tibble::tibble(
    start_year = starts_ar,
    end_year = starts_ar + 4L,
    benchmark = purrr::map_dbl(
      starts_ar,
      function(s) mean(y_ar1[yrs_ar >= s & yrs_ar <= s + 4L])
    )
  )

  res_ml <- disaggregate_benchmark_series(
    df_ar,
    indicator_col = indicator,
    benchmarks = bm_ar1,
    method = "chow_lin",
    conversion = "average"
  )
  res_r0 <- disaggregate_benchmark_series(
    df_ar,
    indicator_col = indicator,
    benchmarks = bm_ar1,
    method = "chow_lin",
    conversion = "average",
    options = list(rho = 0)
  )

  # Exact benchmark preservation for both
  for (k in seq_along(starts_ar)) {
    s <- starts_ar[[k]]
    testthat::expect_lt(
      abs(
        mean(res_ml$value_disagg[yrs_ar >= s & yrs_ar <= s + 4L]) -
          bm_ar1$benchmark[[k]]
      ),
      1e-10
    )
    testthat::expect_lt(
      abs(
        mean(res_r0$value_disagg[yrs_ar >= s & yrs_ar <= s + 4L]) -
          bm_ar1$benchmark[[k]]
      ),
      1e-10
    )
  }

  rmse_ml <- sqrt(mean((res_ml$value_disagg - y_ar1)^2))
  rmse_r0 <- sqrt(mean((res_r0$value_disagg - y_ar1)^2))
  testthat::expect_lt(rmse_ml, rmse_r0 * 0.85)

  # 3. No-intercept regression through origin recovers proportional truth
  y_orig <- 2.2 * x
  bm_orig <- tibble::tibble(
    start_year = starts,
    end_year = starts + 4L,
    benchmark = purrr::map_dbl(
      starts,
      function(s) sum(y_orig[yrs >= s & yrs <= s + 4L])
    )
  )
  res_no_int <- disaggregate_benchmark_series(
    df,
    indicator_col = indicator,
    benchmarks = bm_orig,
    method = "chow_lin",
    conversion = "sum",
    options = list(include_intercept = FALSE, rho = 0.5)
  )
  testthat::expect_equal(res_no_int$value_disagg, y_orig, tolerance = 1e-9)

  # 4. Constant (collinear) indicator falls back cleanly to intercept-only GLS
  df_const <- tibble::tibble(
    year = 1900L:1915L,
    indicator = rep(10, 16L),
    census = ifelse(
      1900L:1915L %in% c(1900L, 1905L, 1910L, 1915L),
      c(100, 120, 115, 140)[match(1900L:1915L, c(1900L, 1905L, 1910L, 1915L))],
      NA_real_
    )
  )
  res_const <- disaggregate_benchmark_series(
    df_const,
    indicator_col = indicator,
    benchmark_col = census,
    method = "chow_lin"
  )
  bm_c <- !is.na(df_const$census)
  testthat::expect_true(all(is.finite(res_const$value_disagg)))
  testthat::expect_lt(
    max(abs(res_const$value_disagg[bm_c] - df_const$census[bm_c])),
    1e-10
  )
})

testthat::test_that("multi-group panels stay independent, order-invariant, and immutable", {
  yrs <- 1890L:1910L
  mk_grp <- function(pol, item, mult, has_bm = TRUE) {
    x <- 100 + 4 * (yrs - 1890L) + 10 * sin(yrs)
    bm <- if (has_bm) {
      ifelse(yrs %in% c(1890L, 1900L, 1910L), mult * x, NA_real_)
    } else {
      rep(NA_real_, length(yrs))
    }
    tibble::tibble(
      polity_code = rep(pol, length(yrs)),
      item_prod_code = rep(item, length(yrs)),
      year = yrs,
      indicator = x,
      census = bm
    )
  }

  panel <- dplyr::bind_rows(
    mk_grp("ESP-1874-1931", 15L, 1.5, TRUE),
    mk_grp("FRA-1870-1940", 15L, 2.2, TRUE),
    mk_grp("ESP-1874-1931", 44L, 0.8, TRUE),
    mk_grp("PRT-1820-1910", 15L, 1.0, FALSE)
  )

  # Hostile row orders yield identical sorted output
  orders <- disagg_hostile_orders(panel)
  ref <- disaggregate_benchmark_series(
    orders$as_given,
    indicator_col = indicator,
    benchmark_col = census,
    .by = c("polity_code", "item_prod_code"),
    method = "denton_proportional"
  )
  for (ord_nm in c("reversed", "scrambled")) {
    got <- disaggregate_benchmark_series(
      orders[[ord_nm]],
      indicator_col = indicator,
      benchmark_col = census,
      .by = c("polity_code", "item_prod_code"),
      method = "denton_proportional"
    )
    testthat::expect_equal(got, ref, tolerance = 1e-12)
  }

  # Unbenchmarked group stays NA cleanly
  prt <- ref |> dplyr::filter(.data$polity_code == "PRT-1820-1910")
  testthat::expect_true(all(is.na(prt$value_disagg)))
  testthat::expect_true(all(!prt$is_benchmark))
  testthat::expect_true(all(is.na(prt$benchmark_id)))
  testthat::expect_true(all(is.na(prt$disagg_residual)))

  # Group independence: modifying FRA leaves ESP-15 bitwise unchanged
  panel_mod <- panel
  fra_mask <- panel_mod$polity_code == "FRA-1870-1940"
  panel_mod$census[fra_mask] <- panel_mod$census[fra_mask] * 10
  res_mod <- disaggregate_benchmark_series(
    panel_mod,
    indicator_col = indicator,
    benchmark_col = census,
    .by = c("polity_code", "item_prod_code"),
    method = "denton_proportional"
  )
  esp_ref <- ref |>
    dplyr::filter(
      .data$polity_code == "ESP-1874-1931",
      .data$item_prod_code == 15L
    )
  esp_mod <- res_mod |>
    dplyr::filter(
      .data$polity_code == "ESP-1874-1931",
      .data$item_prod_code == 15L
    )
  testthat::expect_identical(esp_mod$value_disagg, esp_ref$value_disagg)

  # Immutability: data.table input is not mutated in place
  dt_in <- data.table::as.data.table(panel)
  orig_cols <- names(dt_in)
  res_dt <- disaggregate_benchmark_series(
    dt_in,
    indicator_col = indicator,
    benchmark_col = census,
    .by = c("polity_code", "item_prod_code")
  )
  testthat::expect_identical(names(dt_in), orig_cols)
  testthat::expect_s3_class(res_dt, "tbl_df")
})

testthat::test_that("edge cases: 0-row, 1-benchmark, single-year, zero-benchmark, irregular years", {
  # 0-row input preserves schema
  empty_df <- tibble::tibble(
    polity_code = character(0),
    year = integer(0),
    indicator = numeric(0),
    census = numeric(0)
  )
  res_empty <- disaggregate_benchmark_series(
    empty_df,
    indicator_col = indicator,
    benchmark_col = census,
    .by = "polity_code"
  )
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_named(
    res_empty,
    c(
      "polity_code",
      "year",
      "indicator",
      "census",
      "value_disagg",
      "method_disagg",
      "is_benchmark",
      "benchmark_id",
      "disagg_residual"
    )
  )
  testthat::expect_type(res_empty$value_disagg, "double")
  testthat::expect_type(res_empty$method_disagg, "character")
  testthat::expect_type(res_empty$is_benchmark, "logical")
  testthat::expect_type(res_empty$benchmark_id, "integer")
  testthat::expect_type(res_empty$disagg_residual, "double")

  # 1 benchmark point -> exact constant ratio / constant offset
  df_one <- tibble::tibble(
    year = 1900L:1905L,
    indicator = c(10, 20, 40, 30, 50, 60),
    census = c(NA_real_, NA_real_, 100, NA_real_, NA_real_, NA_real_)
  )
  res_1p <- disaggregate_benchmark_series(
    df_one,
    indicator_col = indicator,
    benchmark_col = census,
    method = "denton_proportional"
  )
  testthat::expect_equal(
    res_1p$value_disagg,
    2.5 * df_one$indicator,
    tolerance = 1e-12
  )

  res_1a <- disaggregate_benchmark_series(
    df_one,
    indicator_col = indicator,
    benchmark_col = census,
    method = "denton_additive"
  )
  testthat::expect_equal(
    res_1a$value_disagg,
    df_one$indicator + 60,
    tolerance = 1e-12
  )

  res_1c <- disaggregate_benchmark_series(
    df_one,
    indicator_col = indicator,
    benchmark_col = census,
    method = "chow_lin"
  )
  testthat::expect_equal(
    res_1c$value_disagg,
    2.5 * df_one$indicator,
    tolerance = 1e-12
  )

  # Single-year series (T = 1, K = 1) and (T = 1, K = 0)
  df_t1 <- tibble::tibble(year = 1900L, indicator = 50, census = 75)
  for (m in c("denton_proportional", "denton_additive", "chow_lin")) {
    res_t1 <- disaggregate_benchmark_series(
      df_t1,
      indicator_col = indicator,
      benchmark_col = census,
      method = m
    )
    testthat::expect_equal(res_t1$value_disagg, 75, tolerance = 1e-12)
    testthat::expect_true(res_t1$is_benchmark)
  }

  df_t1_na <- tibble::tibble(year = 1900L, indicator = 50, census = NA_real_)
  res_t1_na <- disaggregate_benchmark_series(
    df_t1_na,
    indicator_col = indicator,
    benchmark_col = census
  )
  testthat::expect_true(is.na(res_t1_na$value_disagg))

  # Zero benchmark value
  df_zero_bm <- tibble::tibble(
    year = 1900L:1904L,
    indicator = c(10, 20, 30, 20, 10),
    census = c(0, NA_real_, 60, NA_real_, 0)
  )
  for (m in c("denton_proportional", "denton_additive", "chow_lin")) {
    res_zb <- disaggregate_benchmark_series(
      df_zero_bm,
      indicator_col = indicator,
      benchmark_col = census,
      method = m
    )
    testthat::expect_equal(
      res_zb$value_disagg[c(1L, 3L, 5L)],
      c(0, 60, 0),
      tolerance = 1e-10
    )
  }

  # Irregular time grid (missing years 1862, 1863): time-weighted ratio ramp
  df_irreg <- tibble::tibble(
    year = c(1860L, 1861L, 1864L, 1865L),
    indicator = c(10, 10, 10, 10),
    census = c(10, NA_real_, NA_real_, 20)
  )
  res_irreg <- disaggregate_benchmark_series(
    df_irreg,
    indicator_col = indicator,
    benchmark_col = census,
    method = "denton_proportional"
  )
  testthat::expect_equal(
    res_irreg$value_disagg,
    c(10, 12, 18, 20),
    tolerance = 1e-10
  )

  # Extra unmatched groups in benchmarks are ignored cleanly
  df_sub <- tibble::tibble(
    polity_code = rep("ESP-1874-1931", 5L),
    year = 1900L:1904L,
    indicator = c(10, 12, 14, 16, 18)
  )
  bm_extra <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~benchmark,
    "ESP-1874-1931", 1900L,       1904L,     100,
    "ITA-1861-1946", 1900L,       1904L,     200
  )
  res_extra <- disaggregate_benchmark_series(
    df_sub,
    indicator_col = indicator,
    benchmarks = bm_extra,
    .by = "polity_code",
    conversion = "sum"
  )
  testthat::expect_equal(sum(res_extra$value_disagg), 100, tolerance = 1e-10)
})

testthat::test_that("typed errors abort loudly on all invalid inputs and boundary faults", {
  base_df <- tibble::tibble(
    polity_code = rep("ESP-1874-1931", 10L),
    year = 1930L:1939L,
    indicator = seq(10, 100, by = 10),
    census = ifelse(
      1930L:1939L %in% c(1930L, 1939L),
      c(20, 200)[match(1930L:1939L, c(1930L, 1939L))],
      NA_real_
    )
  )

  # Invalid method & conversion
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator,
      benchmark_col = census,
      method = "bogus"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator,
      benchmark_col = census,
      conversion = "median"
    ),
    class = "rlang_error"
  )

  # Missing both benchmark_col and benchmarks
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator
    ),
    class = "whep_disagg_missing_benchmarks"
  )

  # Non-positive indicator under denton_proportional (zero and negative)
  df_zero_ind <- base_df
  df_zero_ind$indicator[[3L]] <- 0
  testthat::expect_error(
    disaggregate_benchmark_series(
      df_zero_ind,
      indicator_col = indicator,
      benchmark_col = census,
      method = "denton_proportional"
    ),
    class = "whep_disagg_nonpositive_indicator"
  )

  # Non-finite indicator
  df_na_ind <- base_df
  df_na_ind$indicator[[4L]] <- NA_real_
  testthat::expect_error(
    disaggregate_benchmark_series(
      df_na_ind,
      indicator_col = indicator,
      benchmark_col = census
    ),
    class = "whep_disagg_invalid_indicator"
  )

  # Overlapping period benchmarks
  bm_overlap <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~benchmark,
    "ESP-1874-1931", 1930L,       1935L,     100,
    "ESP-1874-1931", 1935L,       1938L,     120
  )
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator,
      benchmarks = bm_overlap,
      .by = "polity_code"
    ),
    class = "whep_disagg_overlap"
  )

  # Overlap between benchmark_col point-in-time and benchmarks period
  bm_hit_pt <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~benchmark,
    "ESP-1874-1931", 1930L,       1934L,     100
  )
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator,
      benchmark_col = census,
      benchmarks = bm_hit_pt,
      .by = "polity_code"
    ),
    class = "whep_disagg_overlap"
  )

  # Incomplete period (missing year in data)
  df_hole <- base_df |> dplyr::filter(.data$year != 1936L)
  bm_hole <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~benchmark,
    "ESP-1874-1931", 1934L,       1938L,     150
  )
  testthat::expect_error(
    disaggregate_benchmark_series(
      df_hole,
      indicator_col = indicator,
      benchmarks = bm_hole,
      .by = "polity_code"
    ),
    class = "whep_disagg_incomplete_period"
  )

  # Invalid benchmark: start_year > end_year
  bm_rev <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~benchmark,
    "ESP-1874-1931", 1938L,       1934L,     150
  )
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator,
      benchmarks = bm_rev,
      .by = "polity_code"
    ),
    class = "whep_disagg_invalid_benchmark"
  )

  # Invalid benchmark: NA value
  bm_na <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~benchmark,
    "ESP-1874-1931", 1934L,       1938L,     NA_real_
  )
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator,
      benchmarks = bm_na,
      .by = "polity_code"
    ),
    class = "whep_disagg_invalid_benchmark"
  )

  # Invalid benchmark: missing column
  bm_bad_col <- tibble::tibble(
    polity_code = "ESP-1874-1931",
    start_year = 1934L
  )
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator,
      benchmarks = bm_bad_col,
      .by = "polity_code"
    ),
    class = "whep_disagg_invalid_benchmark"
  )

  # Invalid options: rho out of range, unknown option
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator,
      benchmark_col = census,
      method = "chow_lin",
      options = list(rho = 1.0)
    )
  )
  testthat::expect_error(
    disaggregate_benchmark_series(
      base_df,
      indicator_col = indicator,
      benchmark_col = census,
      options = list(unknown_opt = 1)
    )
  )

  # Duplicate keys in data
  df_dup <- dplyr::bind_rows(base_df, base_df[1L, ])
  testthat::expect_error(
    disaggregate_benchmark_series(
      df_dup,
      indicator_col = indicator,
      benchmark_col = census,
      .by = "polity_code"
    )
  )
})


testthat::test_that("chow_lin geometry cache and fast KKT handle heterogeneous multi-group panels", {
  yrs_full <- 1901L:1915L
  df_het <- dplyr::bind_rows(
    tibble::tibble(
      polity_code = "G1",
      year = yrs_full,
      indicator = 100 * exp(0.02 * seq_along(yrs_full)),
      census = NA_real_
    ),
    tibble::tibble(
      polity_code = "G2",
      year = yrs_full,
      indicator = 200 * exp(0.015 * seq_along(yrs_full)),
      census = NA_real_
    ),
    tibble::tibble(
      polity_code = "G3",
      year = c(1901L, 1903L, 1905L, 1906L, 1907L, 1908L, 1910L),
      indicator = c(50, 55, 60, 62, 65, 68, 72),
      census = c(52, NA_real_, NA_real_, NA_real_, NA_real_, NA_real_, 78)
    ),
    tibble::tibble(
      polity_code = "G4",
      year = 1901L:1905L,
      indicator = c(10, 11, 12, 13, 14),
      census = NA_real_
    ),
    tibble::tibble(
      polity_code = "G5",
      year = 1901L,
      indicator = 40,
      census = 55
    )
  )
  bm_het <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year, ~benchmark,
    "G1",         1901L,       1905L,     120,
    "G1",         1906L,       1910L,     138,
    "G1",         1911L,       1915L,     155,
    "G2",         1901L,       1905L,     215,
    "G2",         1906L,       1910L,     235,
    "G2",         1911L,       1915L,     260,
    "G3",         1905L,       1908L,      66
  )

  for (meth in c("denton_proportional", "denton_additive", "chow_lin")) {
    res <- disaggregate_benchmark_series(
      df_het,
      indicator_col = indicator,
      benchmark_col = census,
      .by = "polity_code",
      method = meth,
      benchmarks = bm_het,
      conversion = "average"
    )
    g1 <- res[res$polity_code == "G1", ]
    testthat::expect_equal(mean(g1$value_disagg[1:5]), 120, tolerance = 1e-9)
    testthat::expect_equal(mean(g1$value_disagg[6:10]), 138, tolerance = 1e-9)
    testthat::expect_equal(mean(g1$value_disagg[11:15]), 155, tolerance = 1e-9)

    g3 <- res[res$polity_code == "G3", ]
    testthat::expect_equal(g3$value_disagg[[1L]], 52, tolerance = 1e-9)
    testthat::expect_equal(mean(g3$value_disagg[3:6]), 66, tolerance = 1e-9)
    testthat::expect_equal(g3$value_disagg[[7L]], 78, tolerance = 1e-9)

    g4 <- res[res$polity_code == "G4", ]
    testthat::expect_true(all(is.na(g4$value_disagg)))

    g5 <- res[res$polity_code == "G5", ]
    testthat::expect_equal(g5$value_disagg[[1L]], 55, tolerance = 1e-12)
  }

  r_bm <- whep_carry_access(
    dplyr::mutate(bm_het, data_access = "restricted")
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))
  res_r <- disaggregate_benchmark_series(
    df_het,
    indicator_col = indicator,
    benchmark_col = census,
    .by = "polity_code",
    benchmarks = r_bm,
    conversion = "average"
  )
  testthat::expect_identical(whep_data_access(res_r), "restricted")
})
