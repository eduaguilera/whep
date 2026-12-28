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

# --- Hardened offline invariants and edge cases -------------------------------

testthat::test_that("disaggregation is idempotent and satisfies scaling/shift invariants", {
  yrs <- 1900L:1939L
  t_idx <- seq_along(yrs) - 1
  x <- 100 + 2 * t_idx + 18 * sin(2 * pi * t_idx / 7)
  starts <- seq(1900L, 1935L, by = 5L)
  y_ref <- 20 + 1.4 * x + 6 * cos(2 * pi * t_idx / 11)

  df <- tibble::tibble(year = yrs, indicator = x)
  bm_sum <- tibble::tibble(
    start_year = starts,
    end_year = starts + 4L,
    benchmark = purrr::map_dbl(
      starts,
      function(s) sum(y_ref[yrs >= s & yrs <= s + 4L])
    )
  )

  # Idempotency across all three methods and all four conversions.
  for (conv in c("sum", "average", "first", "last")) {
    bm_c <- tibble::tibble(
      start_year = starts,
      end_year = starts + 4L,
      benchmark = purrr::map_dbl(
        starts,
        function(s) {
          vals <- y_ref[yrs >= s & yrs <= s + 4L]
          switch(
            conv,
            sum = sum(vals),
            average = mean(vals),
            first = vals[[1L]],
            last = vals[[length(vals)]]
          )
        }
      )
    )
    for (m in c("denton_proportional", "denton_additive", "chow_lin")) {
      r1 <- whep::disaggregate_benchmark_series(
        df,
        indicator_col = indicator,
        benchmarks = bm_c,
        method = m,
        conversion = conv
      )
      r2 <- whep::disaggregate_benchmark_series(
        r1,
        indicator_col = value_disagg,
        benchmarks = bm_c,
        method = m,
        conversion = conv
      )
      testthat::expect_equal(r2$value_disagg, r1$value_disagg, tolerance = 1e-9)
    }
  }

  # Homogeneity: scaling benchmarks by c scales denton_proportional by c;
  # scaling both indicator and benchmarks by c scales all three methods by c.
  c_fac <- 3.5
  bm_sc <- dplyr::mutate(bm_sum, benchmark = .data$benchmark * c_fac)
  df_sc <- dplyr::mutate(df, indicator = .data$indicator * c_fac)

  dp_base <- whep::disaggregate_benchmark_series(
    df,
    indicator_col = indicator,
    benchmarks = bm_sum,
    method = "denton_proportional",
    conversion = "sum"
  )
  dp_bm_sc <- whep::disaggregate_benchmark_series(
    df,
    indicator_col = indicator,
    benchmarks = bm_sc,
    method = "denton_proportional",
    conversion = "sum"
  )
  testthat::expect_equal(
    dp_bm_sc$value_disagg,
    dp_base$value_disagg * c_fac,
    tolerance = 1e-9
  )

  for (m in c("denton_additive", "chow_lin")) {
    r_base <- whep::disaggregate_benchmark_series(
      df,
      indicator_col = indicator,
      benchmarks = bm_sum,
      method = m,
      conversion = "sum"
    )
    r_both <- whep::disaggregate_benchmark_series(
      df_sc,
      indicator_col = indicator,
      benchmarks = bm_sc,
      method = m,
      conversion = "sum"
    )
    testthat::expect_equal(
      r_both$value_disagg,
      r_base$value_disagg * c_fac,
      tolerance = 1e-9
    )

    # Shift invariance: adding constant +a to indicator leaves denton_additive
    # and chow_lin (with intercept) invariant.
    df_shift <- dplyr::mutate(df, indicator = .data$indicator + 500)
    r_shift <- whep::disaggregate_benchmark_series(
      df_shift,
      indicator_col = indicator,
      benchmarks = bm_sum,
      method = m,
      conversion = "sum"
    )
    testthat::expect_equal(
      r_shift$value_disagg,
      r_base$value_disagg,
      tolerance = 1e-8
    )
  }
})

testthat::test_that("sparse KKT, sparse constraint matrix, dense Chow-Lin fallback, and geometry cache parity hold", {
  # 1. Sparse KKT path (n_tot = n_t + n_k > 250): 260 years + 26 benchmarks = 286.
  yrs_sp <- 1740L:1999L
  t_sp <- seq_along(yrs_sp) - 1
  x_sp <- 80 + 0.4 * t_sp + 12 * sin(2 * pi * t_sp / 9)
  bm_yrs <- seq(1740L, 1990L, by = 10L)
  df_sp <- tibble::tibble(
    year = yrs_sp,
    indicator = x_sp,
    census = ifelse(
      yrs_sp %in% bm_yrs,
      1.25 * x_sp + 8 * cos(t_sp / 15),
      NA_real_
    )
  )
  for (m in c("denton_proportional", "denton_additive", "chow_lin")) {
    res <- whep::disaggregate_benchmark_series(
      df_sp,
      indicator_col = indicator,
      benchmark_col = census,
      method = m
    )
    bm_mask <- res$is_benchmark
    testthat::expect_true(all(is.finite(res$value_disagg)))
    testthat::expect_lt(
      max(abs(res$value_disagg[bm_mask] - df_sp$census[bm_mask])),
      1e-9
    )
    testthat::expect_lt(max(abs(res$disagg_residual[bm_mask])), 1e-9)
  }

  # 2. Sparse C-matrix path (n_k * n_t > 100000): 350 years, 300 point benchmarks.
  yrs_cm <- 1650L:1999L
  bm_cm <- seq(1650L, 1949L)
  df_cm <- tibble::tibble(
    year = yrs_cm,
    indicator = 100 + seq_along(yrs_cm),
    census = ifelse(yrs_cm %in% bm_cm, 140 + 1.2 * seq_along(yrs_cm), NA_real_)
  )
  res_cm <- whep::disaggregate_benchmark_series(
    df_cm,
    indicator_col = indicator,
    benchmark_col = census,
    method = "denton_proportional"
  )
  testthat::expect_lt(
    max(abs(res_cm$disagg_residual[res_cm$is_benchmark])),
    1e-9
  )

  # 3. Chow-Lin dense fallback paths: n_k > 64 and d_max > 400.
  yrs_70 <- 1900L:2039L
  bm_70 <- seq(1900L, 2038L, by = 2L)
  df_70 <- tibble::tibble(
    year = yrs_70,
    indicator = 60 + seq_along(yrs_70) + 8 * sin(seq_along(yrs_70) / 4),
    census = ifelse(
      yrs_70 %in% bm_70,
      1.3 * (60 + seq_along(yrs_70)) + 5 * cos(seq_along(yrs_70) / 6),
      NA_real_
    )
  )
  res_70 <- whep::disaggregate_benchmark_series(
    df_70,
    indicator_col = indicator,
    benchmark_col = census,
    method = "chow_lin"
  )
  testthat::expect_true(all(is.finite(res_70$value_disagg)))
  testthat::expect_lt(
    max(abs(res_70$disagg_residual[res_70$is_benchmark])),
    1e-9
  )

  yrs_far <- c(1500L:1505L, 1950L:1955L)
  df_far <- tibble::tibble(
    year = yrs_far,
    indicator = c(10, 12, 11, 14, 15, 13, 80, 85, 82, 90, 95, 92),
    census = c(15, NA, NA, NA, NA, 20, 120, NA, NA, NA, NA, 140)
  )
  res_far <- whep::disaggregate_benchmark_series(
    df_far,
    indicator_col = indicator,
    benchmark_col = census,
    method = "chow_lin"
  )
  testthat::expect_true(all(is.finite(res_far$value_disagg)))
  testthat::expect_lt(
    max(abs(res_far$disagg_residual[res_far$is_benchmark])),
    1e-9
  )

  # 4. Direct parity between fast poly Chow-Lin solver and dense fallback solver.
  yrs_p <- 1900L:1939L
  t_p <- seq_along(yrs_p) - 1
  x_p <- 100 + 2 * t_p + 15 * sin(2 * pi * t_p / 7)
  u_p <- numeric(length(yrs_p))
  eps_p <- withr::with_seed(7L, stats::rnorm(length(yrs_p), sd = 4))
  u_p[[1L]] <- eps_p[[1L]]
  for (i in 2:length(yrs_p)) {
    u_p[[i]] <- 0.7 * u_p[[i - 1L]] + eps_p[[i]]
  }
  y_p <- 20 + 1.5 * x_p + u_p
  starts_p <- seq(1900L, 1935L, by = 5L)
  b_p <- purrr::map_dbl(
    starts_p,
    function(s) mean(y_p[yrs_p >= s & yrs_p <= s + 4L])
  )
  con_p <- whep:::.disagg_build_constraints(
    yrs_p,
    list(
      start = starts_p,
      end = starts_p + 4L,
      value = b_p,
      conv = rep("average", length(starts_p))
    ),
    "g"
  )
  des_p <- whep:::.disagg_cl_design(x_p, con_p$c_mat, TRUE)
  geom_p <- whep:::.irp_cl_geom(yrs_p, con_p, max(yrs_p) - min(yrs_p), NULL)
  rho_fast <- whep:::.irp_cl_select_rho("maxlog", geom_p, des_p$x_low, con_p$b)
  dist_p <- abs(outer(yrs_p, yrs_p, "-"))
  rho_slow <- whep:::.disagg_cl_select_rho(
    "maxlog",
    dist_p,
    con_p$c_mat,
    des_p$x_low,
    con_p$b
  )
  testthat::expect_equal(rho_fast, rho_slow, tolerance = 1e-10)

  # 5. Geometry cache hit (multi-group same relative years) matches cold-cache single-group.
  g1 <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = yrs_p,
    indicator = x_p
  )
  g2 <- tibble::tibble(
    polity_code = "FRA-1945-2025",
    year = yrs_p + 10L,
    indicator = x_p * 1.3 + 15
  )
  bm_g1 <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    start_year = starts_p,
    end_year = starts_p + 4L,
    benchmark = b_p
  )
  bm_g2 <- tibble::tibble(
    polity_code = "FRA-1945-2025",
    start_year = starts_p + 10L,
    end_year = starts_p + 14L,
    benchmark = b_p * 1.4
  )
  pooled <- whep::disaggregate_benchmark_series(
    dplyr::bind_rows(g1, g2),
    indicator_col = indicator,
    benchmarks = dplyr::bind_rows(bm_g1, bm_g2),
    .by = "polity_code",
    method = "chow_lin",
    conversion = "average"
  )
  solo_g2 <- whep::disaggregate_benchmark_series(
    g2,
    indicator_col = indicator,
    benchmarks = bm_g2,
    .by = "polity_code",
    method = "chow_lin",
    conversion = "average"
  )
  testthat::expect_equal(
    pooled$value_disagg[pooled$polity_code == "FRA-1945-2025"],
    solo_g2$value_disagg,
    tolerance = 1e-12
  )
})

testthat::test_that("edge cases: zero indicator, 1-period, T=2, negative benchmarks, strings, custom opts, dt, and provenance", {
  # All-zero indicator and zero-period-sum oscillating indicator under denton_additive & chow_lin.
  df_zero <- tibble::tibble(
    year = 1900L:1909L,
    indicator = rep(0, 10L),
    census = ifelse(
      1900L:1909L %in% c(1900L, 1905L, 1909L),
      c(10, 25, 40)[match(1900L:1909L, c(1900L, 1905L, 1909L))],
      NA_real_
    )
  )
  for (m in c("denton_additive", "chow_lin")) {
    r_z <- whep::disaggregate_benchmark_series(
      df_zero,
      indicator_col = indicator,
      benchmark_col = census,
      method = m
    )
    testthat::expect_true(all(is.finite(r_z$value_disagg)))
    testthat::expect_lt(max(abs(r_z$disagg_residual[r_z$is_benchmark])), 1e-10)
  }

  # Chow-Lin with include_intercept = FALSE and zero-sum indicator falls back cleanly.
  df_osc <- tibble::tibble(
    year = 1900L:1905L,
    indicator = c(5, -5, 5, -5, 5, -5)
  )
  bm_osc <- tibble::tribble(
    ~start_year, ~end_year, ~benchmark,
    1900L,       1901L,     20,
    1902L,       1903L,     30,
    1904L,       1905L,     40
  )
  r_osc <- whep::disaggregate_benchmark_series(
    df_osc,
    indicator_col = indicator,
    benchmarks = bm_osc,
    method = "chow_lin",
    conversion = "sum",
    options = list(include_intercept = FALSE, rho = 0.4)
  )
  testthat::expect_true(all(is.finite(r_osc$value_disagg)))
  testthat::expect_lt(
    max(abs(r_osc$disagg_residual[r_osc$is_benchmark])),
    1e-10
  )

  # Single benchmark period (K = 1) with Chow-Lin fixed rho and all 4 conversions.
  df_1p <- tibble::tibble(
    year = 1900L:1905L,
    indicator = c(10, 15, 20, 25, 30, 35)
  )
  bm_1p <- tibble::tibble(start_year = 1901L, end_year = 1904L, benchmark = 100)
  for (conv in c("sum", "average", "first", "last")) {
    r_1p <- whep::disaggregate_benchmark_series(
      df_1p,
      indicator_col = indicator,
      benchmarks = bm_1p,
      method = "chow_lin",
      conversion = conv,
      options = list(rho = 0.5)
    )
    testthat::expect_lt(
      max(abs(r_1p$disagg_residual[r_1p$is_benchmark])),
      1e-10
    )
  }

  # Two-year series (T = 2, K = 2) and negative benchmarks / BCE double years.
  df_t2 <- tibble::tibble(
    yr = c(-500, -499),
    ind = c(10, 20),
    bm = c(-30, -60)
  )
  for (m in c("denton_proportional", "denton_additive", "chow_lin")) {
    r_t2 <- whep::disaggregate_benchmark_series(
      df_t2,
      indicator_col = "ind",
      benchmark_col = "bm",
      time_col = "yr",
      method = m
    )
    testthat::expect_equal(r_t2$value_disagg, c(-30, -60), tolerance = 1e-10)
  }

  # Custom benchmark column names via options and string column args match unquoted.
  df_str <- tibble::tibble(
    polity_code = rep("ESP-1800-2025", 6L),
    yr = 1900L:1905L,
    ind = c(10, 12, 15, 14, 18, 20)
  )
  bm_cust <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    s_yr = 1900L,
    e_yr = 1905L,
    target = 150
  )
  r_str <- whep::disaggregate_benchmark_series(
    df_str,
    indicator_col = "ind",
    time_col = "yr",
    .by = "polity_code",
    benchmarks = bm_cust,
    options = list(
      start_col = "s_yr",
      end_col = "e_yr",
      benchmark_value_col = "target"
    )
  )
  r_sym <- whep::disaggregate_benchmark_series(
    df_str,
    indicator_col = ind,
    time_col = yr,
    .by = "polity_code",
    benchmarks = bm_cust,
    options = list(
      start_col = "s_yr",
      end_col = "e_yr",
      benchmark_value_col = "target"
    )
  )
  testthat::expect_identical(r_str, r_sym)
  testthat::expect_equal(sum(r_str$value_disagg), 150, tolerance = 1e-10)

  # 0-row benchmarks table returns NA value_disagg cleanly.
  r_0bm <- whep::disaggregate_benchmark_series(
    df_str,
    indicator_col = ind,
    time_col = yr,
    .by = "polity_code",
    benchmarks = bm_cust[0L, ],
    options = list(
      start_col = "s_yr",
      end_col = "e_yr",
      benchmark_value_col = "target"
    )
  )
  testthat::expect_true(all(is.na(r_0bm$value_disagg)))
  testthat::expect_true(all(!r_0bm$is_benchmark))

  # Grouped tibble (0-row and non-empty) returns ungrouped tbl_df.
  r_grp <- whep::disaggregate_benchmark_series(
    dplyr::group_by(df_str, .data$polity_code),
    indicator_col = ind,
    time_col = yr,
    .by = "polity_code",
    benchmarks = bm_cust,
    options = list(
      start_col = "s_yr",
      end_col = "e_yr",
      benchmark_value_col = "target"
    )
  )
  testthat::expect_false(dplyr::is_grouped_df(r_grp))
  r_grp0 <- whep::disaggregate_benchmark_series(
    dplyr::group_by(df_str[0L, ], .data$polity_code),
    indicator_col = ind,
    time_col = yr,
    .by = "polity_code",
    benchmarks = bm_cust[0L, ],
    options = list(
      start_col = "s_yr",
      end_col = "e_yr",
      benchmark_value_col = "target"
    )
  )
  testthat::expect_false(dplyr::is_grouped_df(r_grp0))
  testthat::expect_identical(nrow(r_grp0), 0L)

  # data.table inputs for BOTH data and benchmarks (non-empty and 0-row):
  # immutable, returns tbl_df with no .internal.selfref.
  dt_d <- data.table::as.data.table(df_str)
  dt_b <- data.table::as.data.table(bm_cust)
  dt_d_snap <- data.table::copy(dt_d)
  dt_b_snap <- data.table::copy(dt_b)
  r_dt <- whep::disaggregate_benchmark_series(
    dt_d,
    indicator_col = ind,
    time_col = yr,
    .by = "polity_code",
    benchmarks = dt_b,
    options = list(
      start_col = "s_yr",
      end_col = "e_yr",
      benchmark_value_col = "target"
    )
  )
  testthat::expect_identical(dt_d, dt_d_snap)
  testthat::expect_identical(dt_b, dt_b_snap)
  testthat::expect_s3_class(r_dt, "tbl_df")
  testthat::expect_null(attr(r_dt, ".internal.selfref"))

  r_dt0 <- whep::disaggregate_benchmark_series(
    dt_d[0L],
    indicator_col = ind,
    time_col = yr,
    .by = "polity_code",
    benchmarks = dt_b[0L],
    options = list(
      start_col = "s_yr",
      end_col = "e_yr",
      benchmark_value_col = "target"
    )
  )
  testthat::expect_s3_class(r_dt0, "tbl_df")
  testthat::expect_null(attr(r_dt0, ".internal.selfref"))

  # Restricted provenance propagates from data alone (0-row and non-empty),
  # and public inputs remain "unknown".
  df_r <- whep:::.mark_restricted_derived(df_str)
  r_dr <- whep::disaggregate_benchmark_series(
    df_r,
    indicator_col = ind,
    time_col = yr,
    .by = "polity_code",
    benchmarks = bm_cust,
    options = list(
      start_col = "s_yr",
      end_col = "e_yr",
      benchmark_value_col = "target"
    )
  )
  testthat::expect_identical(whep::whep_data_access(r_dr), "restricted")

  r_dr0 <- whep::disaggregate_benchmark_series(
    whep:::.mark_restricted_derived(df_str[0L, ]),
    indicator_col = ind,
    time_col = yr,
    .by = "polity_code",
    benchmarks = bm_cust[0L, ],
    options = list(
      start_col = "s_yr",
      end_col = "e_yr",
      benchmark_value_col = "target"
    )
  )
  testthat::expect_identical(whep::whep_data_access(r_dr0), "restricted")
  testthat::expect_identical(whep::whep_data_access(r_str), "unknown")
})

testthat::test_that("all option/schema abort paths and conservation failure guard fire cleanly", {
  base_df <- tibble::tibble(
    polity_code = rep("ESP-1800-2025", 5L),
    year = 1900L:1904L,
    indicator = c(10, 20, 30, 40, 50),
    census = c(20, NA_real_, NA_real_, NA_real_, 100)
  )
  bm_ok <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    start_year = 1900L,
    end_year = 1904L,
    benchmark = 250
  )

  # Invalid data / .by / benchmark_col / time_col / benchmarks types.
  testthat::expect_error(
    whep::disaggregate_benchmark_series("bad", indicator, census)
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(base_df, indicator, census, .by = 1L)
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(base_df, indicator, census, .by = "")
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      base_df,
      indicator,
      census,
      .by = "missing_col"
    )
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      base_df,
      indicator,
      benchmark_col = "no_such_col"
    ),
    class = "whep_disagg_invalid_benchmark"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      dplyr::mutate(base_df, census = "abc"),
      indicator,
      census
    ),
    class = "whep_disagg_invalid_benchmark"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      dplyr::mutate(base_df, census = c(Inf, NA, NA, NA, 100)),
      indicator,
      census
    ),
    class = "whep_disagg_invalid_benchmark"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      dplyr::mutate(base_df, census = c(NaN, NA, NA, NA, 100)),
      indicator,
      census
    ),
    class = "whep_disagg_invalid_benchmark"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      dplyr::mutate(base_df, indicator = c(10, Inf, 30, 40, 50)),
      indicator,
      census
    )
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      dplyr::mutate(base_df, year = c(1900.5, 1901, 1902, 1903, 1904)),
      indicator,
      census
    )
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      dplyr::mutate(base_df, year = c(NA_integer_, 1901L, 1902L, 1903L, 1904L)),
      indicator,
      census
    )
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      base_df,
      indicator,
      benchmarks = "not_a_df"
    ),
    class = "whep_disagg_invalid_benchmark"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      base_df,
      indicator,
      .by = "polity_code",
      benchmarks = dplyr::select(bm_ok, -"polity_code")
    ),
    class = "whep_disagg_invalid_benchmark"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      base_df,
      indicator,
      .by = "polity_code",
      benchmarks = dplyr::mutate(bm_ok, start_year = 1900.5)
    ),
    class = "whep_disagg_invalid_benchmark"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      base_df,
      indicator,
      .by = "polity_code",
      benchmarks = dplyr::mutate(bm_ok, benchmark = Inf)
    ),
    class = "whep_disagg_invalid_benchmark"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      base_df,
      indicator,
      .by = "polity_code",
      benchmarks = dplyr::mutate(bm_ok, conv = "median"),
      options = list(conversion_col = "conv")
    ),
    class = "whep_disagg_invalid_benchmark"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      base_df,
      indicator,
      .by = "polity_code",
      benchmarks = bm_ok,
      options = list(conversion_col = "missing_conv")
    ),
    class = "whep_disagg_invalid_benchmark"
  )

  # Invalid options.
  for (bad_opt in list(
    list(start_col = ""),
    list(end_col = 123L),
    list(benchmark_value_col = ""),
    list(conversion_col = ""),
    list(include_intercept = NA),
    list(rho = "invalid"),
    list(rho = -0.1),
    list(rho = 0.99),
    list(rho = Inf),
    list(tol = 0),
    list(tol = -1e-6),
    list(tol = Inf),
    list(tol = NA_real_)
  )) {
    testthat::expect_error(
      whep::disaggregate_benchmark_series(
        base_df,
        indicator,
        census,
        options = bad_opt
      )
    )
  }

  # Conservation failure branch (whep_disagg_conservation_error) via mocked solver.
  testthat::local_mocked_bindings(
    .disagg_denton_add = function(yrs, x, con) rep(0, length(yrs)),
    .package = "whep"
  )
  testthat::expect_error(
    whep::disaggregate_benchmark_series(
      base_df,
      indicator,
      census,
      method = "denton_additive"
    ),
    class = "whep_disagg_conservation_error"
  )
})

testthat::test_that("BUG-PD-1a: single .by NA group keeps benchmarks and matches benchmark_col", {
  df_na <- tibble::tibble(
    polity_code = c(
      "A",
      "A",
      "A",
      "NA",
      "NA",
      "NA",
      NA_character_,
      NA_character_,
      NA_character_
    ),
    year = rep(c(1900L, 1901L, 1902L), times = 3L),
    indicator = rep(c(10, 20, 30), times = 3L)
  )
  bm_na <- tibble::tibble(
    polity_code = c("A", "NA", NA_character_),
    start_year = c(1900L, 1900L, 1900L),
    end_year = c(1902L, 1902L, 1902L),
    benchmark = c(120, 240, 180)
  )
  for (m in c("denton_proportional", "denton_additive", "chow_lin")) {
    res <- whep::disaggregate_benchmark_series(
      df_na,
      indicator_col = indicator,
      benchmarks = bm_na,
      .by = "polity_code",
      method = m
    )
    a_vals <- res$value_disagg[!is.na(res$polity_code) & res$polity_code == "A"]
    lit_vals <- res$value_disagg[
      !is.na(res$polity_code) & res$polity_code == "NA"
    ]
    na_vals <- res$value_disagg[is.na(res$polity_code)]
    testthat::expect_true(all(is.finite(na_vals)))
    testthat::expect_equal(sum(a_vals), 120, tolerance = 1e-10)
    testthat::expect_equal(sum(lit_vals), 240, tolerance = 1e-10)
    testthat::expect_equal(sum(na_vals), 180, tolerance = 1e-10)
  }

  df_pt <- tibble::tibble(
    polity_code = c("A", "A", "A", NA_character_, NA_character_, NA_character_),
    year = rep(c(1900L, 1901L, 1902L), times = 2L),
    indicator = rep(c(10, 20, 30), times = 2L),
    census = c(20, NA_real_, NA_real_, 30, NA_real_, NA_real_)
  )
  bm_pt <- tibble::tibble(
    polity_code = c("A", NA_character_),
    start_year = c(1900L, 1900L),
    end_year = c(1900L, 1900L),
    benchmark = c(20, 30)
  )
  r_col <- whep::disaggregate_benchmark_series(
    df_pt,
    indicator_col = indicator,
    benchmark_col = census,
    .by = "polity_code"
  )
  r_tbl <- whep::disaggregate_benchmark_series(
    dplyr::select(df_pt, -"census"),
    indicator_col = indicator,
    benchmarks = bm_pt,
    .by = "polity_code"
  )
  testthat::expect_equal(
    r_tbl$value_disagg,
    r_col$value_disagg,
    tolerance = 1e-12
  )
})

testthat::test_that("BUG-PD-1b: multi-column .by distinguishes NA_character_ from literal NA", {
  df_2by <- tibble::tibble(
    polity_code = c(
      "NA",
      "NA",
      "NA",
      NA_character_,
      NA_character_,
      NA_character_
    ),
    item_prod_code = rep("15", 6L),
    year = rep(c(1900L, 1901L, 1902L), times = 2L),
    indicator = rep(c(10, 20, 30), times = 2L)
  )
  bm_2by <- tibble::tibble(
    polity_code = c("NA", NA_character_),
    item_prod_code = c("15", "15"),
    start_year = c(1900L, 1900L),
    end_year = c(1902L, 1902L),
    benchmark = c(120, 300)
  )
  res_2by <- whep::disaggregate_benchmark_series(
    df_2by,
    indicator_col = indicator,
    benchmarks = bm_2by,
    .by = c("polity_code", "item_prod_code"),
    method = "denton_proportional"
  )
  lit_2 <- res_2by$value_disagg[!is.na(res_2by$polity_code)]
  na_2 <- res_2by$value_disagg[is.na(res_2by$polity_code)]
  testthat::expect_equal(lit_2, c(20, 40, 60), tolerance = 1e-12)
  testthat::expect_equal(na_2, c(50, 100, 150), tolerance = 1e-12)
})

testthat::test_that("chow_lin dense fast path hashes cache key past R's 10000-byte symbol limit", {
  yrs <- 1601L:2000L
  starts <- seq(1601L, by = 6L, length.out = 64L)
  ind <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = yrs,
    value = 100 + seq_along(yrs) * 0.5
  )
  bm <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    start_year = starts,
    end_year = starts + 5L,
    benchmark = 100 + (starts + 2.5 - 1600) * 0.5
  )
  res <- whep::disaggregate_benchmark_series(
    ind,
    indicator_col = value,
    time_col = year,
    .by = "polity_code",
    method = "chow_lin",
    benchmarks = bm,
    conversion = "average"
  )
  testthat::expect_identical(nrow(res), length(yrs))
  testthat::expect_equal(res$value_disagg, ind$value, tolerance = 1e-8)
})

testthat::test_that("disaggregate_benchmark_series rejects 32-bit integer overflow in benchmark years", {
  ind <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000L:2004L,
    value = c(10, 12, 14, 16, 18)
  )
  for (bad_yr in c(3e9, -3e9)) {
    bm <- tibble::tibble(
      polity_code = "ESP-1800-2025",
      start_year = bad_yr,
      end_year = bad_yr,
      benchmark = 10
    )
    testthat::expect_no_warning(testthat::expect_error(
      whep::disaggregate_benchmark_series(
        ind,
        indicator_col = value,
        time_col = year,
        .by = "polity_code",
        benchmarks = bm
      ),
      class = "whep_disagg_invalid_benchmark"
    ))
  }
})
