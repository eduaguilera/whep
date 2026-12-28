hostile_orders <- function(data) {
  n <- nrow(data)
  scramble <- c(seq(2L, n, by = 2L), seq(1L, n, by = 2L))
  list(
    as_given = data,
    reversed = data[rev(seq_len(n)), ],
    scrambled = data[scramble, ]
  )
}

testthat::test_that("default_flag_reliability returns complete ordered table", {
  tbl <- default_flag_reliability()

  testthat::expect_s3_class(tbl, "tbl_df")
  testthat::expect_named(tbl, c("flag", "obs_sd_log", "tier", "basis"))
  testthat::expect_equal(anyDuplicated(tbl$flag), 0L)

  expected_sd <- c(
    A = 0.03,
    Official = 0.03,
    X = 0.08,
    "*" = 0.08,
    E = 0.15,
    F = 0.15,
    S = 0.15,
    SD = 0.15,
    I = 0.25,
    Im = 0.25,
    Fc = 0.25,
    P = 0.25,
    carry_forward = 0.35,
    spike = 0.35,
    M = NA_real_
  )
  idx <- match(names(expected_sd), tbl$flag)
  testthat::expect_false(anyNA(idx))
  testthat::expect_equal(tbl$obs_sd_log[idx], unname(expected_sd))

  blank_row <- tbl |> dplyr::filter(.data$flag == "")
  testthat::expect_equal(nrow(blank_row), 1L)
  testthat::expect_equal(blank_row$obs_sd_log, 0.03)
  testthat::expect_equal(blank_row$tier, "official")

  tier_means <- tbl |>
    dplyr::filter(.data$tier != "missing") |>
    dplyr::summarise(sd = mean(.data$obs_sd_log), .by = "tier")
  tier_order <- c("official", "unofficial", "estimated", "imputed", "qc_weak")
  ordered_sd <- tier_means$sd[match(tier_order, tier_means$tier)]
  testthat::expect_true(all(diff(ordered_sd) > 0))
})

testthat::test_that("estimate_source_reliability recovers lognormal SD", {
  withr::local_seed(42L)
  n_per <- 2000L
  true_val <- rep(100, 2L * n_per)
  sigma_vec <- rep(c(0.05, 0.20), each = n_per)

  src_a <- tibble::tibble(
    id = seq_len(2L * n_per),
    tier = rep(c("tight", "noisy"), each = n_per),
    value = true_val * exp(stats::rnorm(2L * n_per, 0, sigma_vec))
  )
  src_b <- tibble::tibble(
    id = seq_len(2L * n_per),
    value = true_val * exp(stats::rnorm(2L * n_per, 0, sigma_vec))
  )

  res <- estimate_source_reliability(
    src_a,
    src_b,
    value,
    by = "id",
    stratum = "tier"
  )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(res$tier, c("noisy", "tight"))
  testthat::expect_equal(res$n, c(n_per, n_per))
  testthat::expect_equal(
    res$mad_sd[res$tier == "tight"],
    0.05,
    tolerance = 0.05
  )
  testthat::expect_equal(
    res$mad_sd[res$tier == "noisy"],
    0.20,
    tolerance = 0.05
  )
  testthat::expect_true(all(res$med_log_diff <= res$p75_log_diff))
  testthat::expect_true(all(res$p75_log_diff <= res$p90_log_diff))
  testthat::expect_true(all(res$pct_changed > 99))

  overall_ab <- estimate_source_reliability(src_a, src_b, value, by = "id")
  overall_ba <- estimate_source_reliability(src_b, src_a, value, by = "id")
  testthat::expect_equal(overall_ab, overall_ba)
})

testthat::test_that("estimate_source_reliability excludes zeros and caps RMS", {
  a <- tibble::tribble(
    ~key, ~value,
    "k1", 100,
    "k2", 100,
    "k3", 0,
    "k4", 50,
    "k5", NA_real_,
    "k6", 100000
  )
  b <- tibble::tribble(
    ~key, ~value,
    "k1", 100,
    "k2", 100 * exp(0.1),
    "k3", 50,
    "k4", 0,
    "k5", 50,
    "k6", 1
  )

  res <- estimate_source_reliability(
    a,
    b,
    value,
    by = "key",
    cap_log_diff = 1.5
  )

  testthat::expect_equal(res$n, 3L)
  testthat::expect_equal(res$pct_changed, 100 * 2 / 3)
  testthat::expect_equal(res$med_log_diff, 0.1)
  expected_rms <- sqrt(mean(c(0, 0.1, 1.5)^2))
  testthat::expect_equal(res$rms_log_diff, expected_rms)
  testthat::expect_lte(res$rms_log_diff, 1.5)

  zero_only <- tibble::tibble(key = c("k1", "k2"), value = c(0, NA_real_))
  empty_overall <- estimate_source_reliability(
    zero_only,
    zero_only,
    value,
    by = "key"
  )
  testthat::expect_equal(empty_overall$n, 0L)
  testthat::expect_true(is.na(empty_overall$mad_sd))

  strat_zero <- tibble::tibble(
    key = "k1",
    grp = "g1",
    value = 0
  )
  empty_strat <- estimate_source_reliability(
    strat_zero,
    strat_zero,
    value,
    by = "key",
    stratum = "grp"
  )
  testthat::expect_equal(nrow(empty_strat), 0L)
  testthat::expect_true("grp" %in% names(empty_strat))
})

testthat::test_that("estimate_source_reliability aborts on invalid inputs", {
  df <- tibble::tibble(id = 1:2, value = c(10, 20))

  testthat::expect_error(
    estimate_source_reliability(df, df, missing_col, by = "id"),
    "not found"
  )
  testthat::expect_error(
    estimate_source_reliability(df, df, value, by = "no_key"),
    "not found"
  )
  testthat::expect_error(
    estimate_source_reliability(df, df, value, by = "id", stratum = "no_str"),
    "not found"
  )
  testthat::expect_error(
    estimate_source_reliability(df, df, value, by = "id", min_value = -1),
    "min_value"
  )
  testthat::expect_error(
    estimate_source_reliability(df, df, value, by = "id", cap_log_diff = 0),
    "cap_log_diff"
  )
})

testthat::test_that("pool_sources_precision matches analytical log formula", {
  df <- tibble::tribble(
    ~polity, ~year, ~source,    ~flag, ~value,
    "ESP",   2020,  "faostat",  "A",   100,
    "ESP",   2020,  "estimate", "E",   110
  )

  res <- pool_sources_precision(
    df,
    value,
    source,
    .by = "polity",
    options = list(flag_col = "flag")
  )

  w_a <- 1 / 0.03^2
  w_e <- 1 / 0.15^2
  expected_mu <- (w_a * log(100) + w_e * log(110)) / (w_a + w_e)
  expected_sd <- 1 / sqrt(w_a + w_e)
  expected_z <- abs(log(100) - log(110)) / sqrt(0.03^2 + 0.15^2)

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), 1L)
  testthat::expect_equal(res$value, exp(expected_mu))
  testthat::expect_equal(res$sd_log, expected_sd)
  testthat::expect_equal(res$n_sources, 2L)
  testthat::expect_equal(res$sources, "estimate,faostat")
  testthat::expect_equal(res$max_z, expected_z)
  testthat::expect_false(res$conflict)

  testthat::expect_lt(abs(res$value - 100), abs(res$value - 110))
})

testthat::test_that("pool_sources_precision flags inter-source conflict", {
  df <- tibble::tribble(
    ~polity, ~year, ~source, ~sd,  ~value,
    "ESP",   2020,  "s1",    0.03, 100,
    "ESP",   2020,  "s2",    0.03, 102,
    "ESP",   2021,  "s1",    0.03, 100,
    "ESP",   2021,  "s2",    0.03, 150
  )

  res <- pool_sources_precision(
    df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd", conflict_z = 3)
  )

  testthat::expect_false(res$conflict[1])
  testthat::expect_lt(res$max_z[1], 3)

  testthat::expect_true(res$conflict[2])
  testthat::expect_gt(res$max_z[2], 3)
})

testthat::test_that("pool_sources_precision handles linear signed data", {
  df <- tibble::tribble(
    ~polity, ~year, ~source, ~sd, ~value,
    "FRA",   2020,  "s1",    1,   -10,
    "FRA",   2020,  "s2",    2,   -20
  )

  res <- pool_sources_precision(
    df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd", scale = "linear", conflict_z = 3)
  )

  w1 <- 1
  w2 <- 1 / 4
  testthat::expect_true("sd" %in% names(res))
  testthat::expect_false("sd_log" %in% names(res))
  testthat::expect_equal(res$value, (w1 * (-10) + w2 * (-20)) / (w1 + w2))
  testthat::expect_equal(res$sd, 1 / sqrt(w1 + w2))
  testthat::expect_equal(res$max_z, 10 / sqrt(1 + 4))
  testthat::expect_true(res$conflict)
})

testthat::test_that("pool_sources_precision handles NA and zero cells", {
  df <- tibble::tribble(
    ~polity, ~year, ~source, ~flag, ~value,
    "A",     2020,  "s1",    "A",   NA_real_,
    "A",     2020,  "s2",    "E",   NA_real_,
    "A",     2021,  "s1",    "A",   NA_real_,
    "A",     2021,  "s2",    "E",   50,
    "B",     2020,  "s1",    "A",   0,
    "B",     2020,  "s2",    "E",   0,
    "C",     2020,  "s1",    "A",   0,
    "C",     2020,  "s2",    "E",   100
  )

  res <- pool_sources_precision(
    df,
    value,
    source,
    .by = "polity",
    options = list(flag_col = "flag")
  )

  r_na <- res |> dplyr::filter(.data$polity == "A", .data$year == 2020)
  testthat::expect_true(is.na(r_na$value))
  testthat::expect_true(is.na(r_na$sd_log))
  testthat::expect_equal(r_na$n_sources, 0L)
  testthat::expect_true(is.na(r_na$sources))
  testthat::expect_false(r_na$conflict)
  testthat::expect_true(is.na(r_na$max_z))

  r_one <- res |> dplyr::filter(.data$polity == "A", .data$year == 2021)
  testthat::expect_equal(r_one$value, 50)
  testthat::expect_equal(r_one$sd_log, 0.15)
  testthat::expect_equal(r_one$n_sources, 1L)
  testthat::expect_equal(r_one$sources, "s2")
  testthat::expect_false(r_one$conflict)
  testthat::expect_true(is.na(r_one$max_z))

  r_zero <- res |> dplyr::filter(.data$polity == "B", .data$year == 2020)
  testthat::expect_equal(r_zero$value, 0)
  testthat::expect_equal(r_zero$sd_log, 0)
  testthat::expect_equal(r_zero$n_sources, 2L)
  testthat::expect_false(r_zero$conflict)
  testthat::expect_equal(r_zero$max_z, 0)

  r_mix <- res |> dplyr::filter(.data$polity == "C", .data$year == 2020)
  testthat::expect_true(r_mix$conflict)
  testthat::expect_gt(r_mix$max_z, 3)
  testthat::expect_true(is.finite(r_mix$value))
  testthat::expect_true(is.finite(r_mix$sd_log))
})

testthat::test_that("pool_sources_precision falls back to default_sd", {
  df <- tibble::tribble(
    ~year, ~source, ~flag,      ~value,
    2020,  "s1",    "UNKNOWN",  100,
    2020,  "s2",    "M",        100
  )

  res <- pool_sources_precision(
    df,
    value,
    source,
    options = list(flag_col = "flag", default_sd = 0.40)
  )

  testthat::expect_equal(res$sd_log, 0.40 / sqrt(2))
})

testthat::test_that("pool_sources_precision is invariant to input row order", {
  df <- tibble::tribble(
    ~polity, ~year, ~source, ~flag, ~value,
    "ESP",   2020,  "s1",    "A",   100,
    "ESP",   2020,  "s2",    "E",   108,
    "ESP",   2021,  "s1",    "A",   105,
    "FRA",   2020,  "s2",    "I",   220,
    "FRA",   2020,  "s1",    "A",   200,
    "FRA",   2021,  "s1",    "X",   NA_real_
  )

  out <- purrr::map(
    hostile_orders(df),
    \(x) {
      pool_sources_precision(
        x,
        value,
        source,
        .by = "polity",
        options = list(flag_col = "flag")
      )
    }
  )

  testthat::expect_identical(out$reversed, out$as_given)
  testthat::expect_identical(out$scrambled, out$as_given)
})

testthat::test_that("pool_sources_precision handles empty and bad inputs", {
  empty <- tibble::tibble(
    polity = character(0),
    year = integer(0),
    source = character(0),
    value = numeric(0)
  )
  res <- pool_sources_precision(empty, value, source, .by = "polity")
  testthat::expect_equal(nrow(res), 0L)
  testthat::expect_named(
    res,
    c(
      "polity",
      "year",
      "value",
      "sd_log",
      "n_sources",
      "sources",
      "conflict",
      "max_z"
    )
  )

  bad_neg <- tibble::tibble(year = 2020, source = "s1", value = -5)
  testthat::expect_error(
    pool_sources_precision(bad_neg, value, source),
    "Negative"
  )

  valid <- tibble::tibble(year = 2020, source = "s1", value = 10, sd = -0.1)
  testthat::expect_error(
    pool_sources_precision(valid, value, source, options = list(sd_col = "sd")),
    "positive"
  )
  testthat::expect_error(
    pool_sources_precision(valid, value, source, options = list(bogus = 1)),
    "Unknown"
  )
  testthat::expect_error(
    pool_sources_precision(valid, value, source, options = list(scale = "bad")),
    "scale"
  )
})

testthat::test_that("mixed zero from imputed source does not crush official positive", {
  mixed <- tibble::tibble(
    polity = c("ESP", "ESP"),
    year = c(2020L, 2020L),
    source = c("official", "imputed_zero"),
    flag = c("A", "I"),
    value = c(100, 0)
  )
  out <- pool_sources_precision(
    mixed,
    value,
    source,
    .by = "polity",
    options = list(flag_col = "flag", scale = "log")
  )
  testthat::expect_gt(out$value, 90)
  testthat::expect_true(out$conflict)
})

testthat::test_that("pool_sources_precision does not mutate caller inputs", {
  base_df <- tibble::tribble(
    ~polity_code,    ~year, ~source, ~flag, ~sd,  ~value,
    "FRA-1870-1940", 2021L, "s2",    "E",   0.15, 220,
    "ESP-1846-1914", 2020L, "s1",    "A",   0.03, 100,
    "FRA-1870-1940", 2020L, "s1",    "A",   0.05, 200,
    "ESP-1846-1914", 2021L, "s2",    "E",   0.12, 110
  )
  empty_df <- base_df[0L, ]

  converters <- list(
    tbl = tibble::as_tibble,
    df = as.data.frame,
    dt = data.table::as.data.table
  )

  ref_flag <- NULL
  for (nm in names(converters)) {
    conv <- converters[[nm]]
    x_flag <- conv(unserialize(serialize(base_df, NULL)))
    snap_flag <- serialize(x_flag, NULL)
    orig_val <- c(220, 100, 200, 110)
    orig_src <- c("s2", "s1", "s1", "s2")
    orig_polity <- c(
      "FRA-1870-1940",
      "ESP-1846-1914",
      "FRA-1870-1940",
      "ESP-1846-1914"
    )

    res_flag <- pool_sources_precision(
      x_flag,
      value,
      source,
      .by = "polity_code",
      options = list(flag_col = "flag")
    )
    testthat::expect_identical(serialize(x_flag, NULL), snap_flag)
    testthat::expect_identical(x_flag$polity_code, orig_polity)
    testthat::expect_identical(x_flag$value, orig_val)
    testthat::expect_identical(x_flag$source, orig_src)
    testthat::expect_s3_class(res_flag, "tbl_df")
    testthat::expect_equal(
      res_flag$polity_code,
      c("ESP-1846-1914", "ESP-1846-1914", "FRA-1870-1940", "FRA-1870-1940")
    )
    if (is.null(ref_flag)) {
      ref_flag <- res_flag
    } else {
      testthat::expect_identical(res_flag, ref_flag)
    }

    x_sd <- conv(unserialize(serialize(base_df, NULL)))
    snap_sd <- serialize(x_sd, NULL)
    pool_sources_precision(
      x_sd,
      value,
      source,
      .by = "polity_code",
      options = list(sd_col = "sd", scale = "linear")
    )
    testthat::expect_identical(serialize(x_sd, NULL), snap_sd)

    x_emp <- conv(unserialize(serialize(empty_df, NULL)))
    snap_emp <- serialize(x_emp, NULL)
    res_emp <- pool_sources_precision(
      x_emp,
      value,
      source,
      .by = "polity_code"
    )
    testthat::expect_identical(serialize(x_emp, NULL), snap_emp)
    testthat::expect_equal(nrow(res_emp), 0L)
    testthat::expect_true("polity_code" %in% names(res_emp))
  }
})

testthat::test_that("estimate_source_reliability does not mutate caller inputs", {
  base_a <- tibble::tribble(
    ~polity_code,    ~year, ~flag, ~value,
    "FRA-1870-1940", 2021L, "E",   220,
    "ESP-1846-1914", 2020L, "A",   100,
    "FRA-1870-1940", 2020L, "A",   200,
    "ESP-1846-1914", 2021L, "E",   110
  )
  base_b <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "ESP-1846-1914", 2021L, 115,
    "FRA-1870-1940", 2020L, 195,
    "ESP-1846-1914", 2020L, 102,
    "FRA-1870-1940", 2021L, 225
  )
  zero_a <- tibble::tibble(
    polity_code = "ESP-1846-1914",
    year = 2020L,
    flag = "A",
    value = 0
  )
  zero_b <- tibble::tibble(
    polity_code = "ESP-1846-1914",
    year = 2020L,
    value = 0
  )

  converters <- list(
    tbl = tibble::as_tibble,
    df = as.data.frame,
    dt = data.table::as.data.table
  )

  ref_res <- NULL
  for (nm in names(converters)) {
    conv <- converters[[nm]]
    a_in <- conv(unserialize(serialize(base_a, NULL)))
    b_in <- conv(unserialize(serialize(base_b, NULL)))
    snap_a <- serialize(a_in, NULL)
    snap_b <- serialize(b_in, NULL)

    res <- estimate_source_reliability(
      a_in,
      b_in,
      value,
      by = c("polity_code", "year"),
      stratum = "flag"
    )
    testthat::expect_identical(serialize(a_in, NULL), snap_a)
    testthat::expect_identical(serialize(b_in, NULL), snap_b)
    if (is.null(ref_res)) {
      ref_res <- res
    } else {
      testthat::expect_identical(res, ref_res)
    }

    za <- conv(unserialize(serialize(zero_a, NULL)))
    zb <- conv(unserialize(serialize(zero_b, NULL)))
    snap_za <- serialize(za, NULL)
    res_empty <- estimate_source_reliability(
      za,
      zb,
      value,
      by = c("polity_code", "year"),
      stratum = "flag"
    )
    testthat::expect_identical(serialize(za, NULL), snap_za)
    testthat::expect_equal(nrow(res_empty), 0L)
    testthat::expect_true("flag" %in% names(res_empty))
  }
})

testthat::test_that("pool_sources_precision vectorized buckets and restricted provenance", {
  # Cover k = 1, 2, 3, 4, 5 sources per cell, mixed zero+positive, and corr GLS
  df <- tibble::tribble(
    ~polity, ~year, ~source, ~flag, ~value,
    "P1",    2020L, "s1",    "A",   100,
    "P2",    2020L, "s2",    "E",   120,
    "P2",    2020L, "s1",    "A",   100,
    "P3",    2020L, "s3",    "I",   130,
    "P3",    2020L, "s1",    "A",   100,
    "P3",    2020L, "s2",    "E",   110,
    "P4",    2020L, "s4",    "X",   140,
    "P4",    2020L, "s2",    "E",   110,
    "P4",    2020L, "s1",    "A",   100,
    "P4",    2020L, "s3",    "I",   125,
    "P5",    2020L, "s5",    "F",   150,
    "P5",    2020L, "s4",    "X",   140,
    "P5",    2020L, "s3",    "I",   130,
    "P5",    2020L, "s2",    "E",   115,
    "P5",    2020L, "s1",    "A",   100,
    "P6",    2020L, "s1",    "A",   100,
    "P6",    2020L, "s2",    "E",   0
  )

  res_ind <- pool_sources_precision(
    df,
    value,
    source,
    .by = "polity",
    options = list(flag_col = "flag")
  )
  testthat::expect_null(attr(res_ind, ".internal.selfref"))
  testthat::expect_identical(res_ind$n_sources, c(1L, 2L, 3L, 4L, 5L, 2L))
  testthat::expect_identical(
    res_ind$sources,
    c(
      "s1",
      "s1,s2",
      "s1,s2,s3",
      "s1,s2,s3,s4",
      "s1,s2,s3,s4,s5",
      "s1,s2"
    )
  )

  # Match analytical .pool_combine_log() on k = 4 and k = 5 cells
  p4 <- df[df$polity == "P4", ]
  sd_map <- c(A = 0.03, E = 0.15, I = 0.25, X = 0.08, F = 0.15)
  ref4 <- whep:::.pool_combine_log(p4$value, unname(sd_map[p4$flag]), 3)
  testthat::expect_equal(res_ind$value[4L], ref4$value, tolerance = 1e-12)
  testthat::expect_equal(res_ind$sd_log[4L], ref4$sd_out, tolerance = 1e-12)
  testthat::expect_equal(res_ind$max_z[4L], ref4$max_z, tolerance = 1e-12)

  p5 <- df[df$polity == "P5", ]
  ref5 <- whep:::.pool_combine_log(p5$value, unname(sd_map[p5$flag]), 3)
  testthat::expect_equal(res_ind$value[5L], ref5$value, tolerance = 1e-12)
  testthat::expect_equal(res_ind$sd_log[5L], ref5$sd_out, tolerance = 1e-12)
  testthat::expect_equal(res_ind$max_z[5L], ref5$max_z, tolerance = 1e-12)

  # Correlated GLS across multi-pattern & mixed zero+positive cells matches
  # direct matrix GLS solve (1' Sigma^-1 y / 1' Sigma^-1 1)
  corr <- tibble::tibble(source_a = "s1", source_b = "s2", rho = 0.5)
  res_corr <- pool_sources_precision(
    df,
    value,
    source,
    .by = "polity",
    options = list(flag_col = "flag"),
    source_correlation = corr
  )
  testthat::expect_null(attr(res_corr, ".internal.selfref"))
  for (idx in c(2L, 3L, 4L, 5L)) {
    sub <- df[df$polity == paste0("P", idx), ]
    k <- nrow(sub)
    s_v <- unname(sd_map[sub$flag])
    y_v <- log(sub$value)
    r_mat <- diag(k)
    i1 <- which(sub$source == "s1")
    i2 <- which(sub$source == "s2")
    r_mat[i1, i2] <- 0.5
    r_mat[i2, i1] <- 0.5
    sig <- diag(s_v, k) %*% r_mat %*% diag(s_v, k)
    inv1 <- solve(sig, rep(1, k))
    mu_ref <- sum(inv1 * y_v) / sum(inv1)
    sd_ref <- 1 / sqrt(sum(inv1))
    testthat::expect_equal(res_corr$value[idx], exp(mu_ref), tolerance = 1e-12)
    testthat::expect_equal(res_corr$sd_log[idx], sd_ref, tolerance = 1e-12)
  }
  # Mixed zero+positive correlated cell P6 matches linear-scale GLS
  sub6 <- df[df$polity == "P6", ]
  s6 <- pmax(100 * unname(sd_map[sub6$flag]), 1e-6)
  sig6 <- diag(s6, 2L) %*% matrix(c(1, 0.5, 0.5, 1), 2L, 2L) %*% diag(s6, 2L)
  inv6 <- solve(sig6, c(1, 1))
  mu6 <- sum(inv6 * sub6$value) / sum(inv6)
  sd6 <- (1 / sqrt(sum(inv6))) / max(abs(mu6), 1e-6)
  testthat::expect_equal(res_corr$value[6L], mu6, tolerance = 1e-12)
  testthat::expect_equal(res_corr$sd_log[6L], sd6, tolerance = 1e-12)

  # Restricted provenance preserved for both non-empty and empty inputs
  r_df <- whep::whep_carry_access(
    dplyr::mutate(df, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  r_pool <- pool_sources_precision(
    r_df,
    value,
    source,
    .by = "polity",
    options = list(flag_col = "flag")
  )
  testthat::expect_s3_class(r_pool, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_pool), "restricted")
  testthat::expect_null(attr(r_pool, ".internal.selfref"))

  r_pool_empty <- pool_sources_precision(
    r_df[0L, ],
    value,
    source,
    .by = "polity"
  )
  testthat::expect_s3_class(r_pool_empty, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_pool_empty), "restricted")

  b_df <- tibble::tibble(
    polity = c("P1", "P2"),
    year = c(2020L, 2020L),
    value = c(105, 110)
  )
  a_df <- whep::whep_carry_access(
    tibble::tibble(
      polity = c("P1", "P2"),
      year = c(2020L, 2020L),
      tier = c("t1", "t2"),
      value = c(100, 120),
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  r_est <- estimate_source_reliability(
    a_df,
    b_df,
    value,
    by = c("polity", "year"),
    stratum = "tier"
  )
  testthat::expect_s3_class(r_est, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_est), "restricted")
  testthat::expect_null(attr(r_est, ".internal.selfref"))

  # data.table caller immutability & output isolation after setorderv()
  dt_in <- data.table::data.table(
    polity = c("P2", "P2", "P1", "P1"),
    year = c(2001L, 2001L, 2000L, 2000L),
    source = c("s1", "s2", "s1", "s2"),
    flag = c("A", "E", "A", "E"),
    value = c(100, 110, 50, 55)
  )
  snap_dt <- serialize(dt_in, NULL)
  tbl_conv <- whep:::.panel_as_tibble(dt_in)
  pooled_dt <- pool_sources_precision(
    dt_in,
    value,
    source,
    .by = "polity",
    options = list(flag_col = "flag")
  )
  testthat::expect_identical(serialize(dt_in, NULL), snap_dt)
  snap_conv <- serialize(tbl_conv, NULL)
  snap_pool <- serialize(pooled_dt, NULL)
  data.table::setorderv(dt_in, "year")
  testthat::expect_identical(serialize(tbl_conv, NULL), snap_conv)
  testthat::expect_identical(serialize(pooled_dt, NULL), snap_pool)
})

testthat::test_that("estimate_source_reliability covers key coercions, disjoint keys, and invariants", {
  # Factor-vs-char, char-vs-factor, mismatched factor levels, identical factor
  # levels, and int-vs-double join keys all match identically
  a_chr <- tibble::tribble(
    ~polity, ~year, ~value,
    "ESP",   2020L, 100,
    "FRA",   2020L, 200
  )
  b_chr <- tibble::tribble(
    ~polity, ~year, ~value,
    "FRA",   2020,  210,
    "ESP",   2020,  105
  )
  a_fac <- dplyr::mutate(
    a_chr,
    polity = factor(.data$polity, levels = c("ESP", "FRA"))
  )
  b_fac_same <- dplyr::mutate(
    b_chr,
    polity = factor(.data$polity, levels = c("ESP", "FRA"))
  )
  b_fac_diff <- dplyr::mutate(
    b_chr,
    polity = factor(.data$polity, levels = c("FRA", "ESP", "ITA"))
  )

  ref <- whep::estimate_source_reliability(
    a_chr,
    b_chr,
    "value",
    by = c("polity", "year")
  )
  testthat::expect_equal(
    whep::estimate_source_reliability(
      a_fac,
      b_chr,
      value,
      by = c("polity", "year")
    ),
    ref,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    whep::estimate_source_reliability(
      a_chr,
      b_fac_same,
      value,
      by = c("polity", "year")
    ),
    ref,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    whep::estimate_source_reliability(
      a_fac,
      b_fac_same,
      value,
      by = c("polity", "year")
    ),
    ref,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    whep::estimate_source_reliability(
      a_fac,
      b_fac_diff,
      value,
      by = c("polity", "year")
    ),
    ref,
    tolerance = 1e-14
  )

  # Scale invariance: multiplying both sides by c = 37 leaves all metrics equal
  scaled <- whep::estimate_source_reliability(
    dplyr::mutate(a_chr, value = .data$value * 37),
    dplyr::mutate(b_chr, value = .data$value * 37),
    value,
    by = c("polity", "year")
  )
  testthat::expect_equal(scaled, ref, tolerance = 1e-12)

  # Constant ratio within 1e-4 threshold gives pct_changed = 0; above gives 100
  tiny_b <- dplyr::mutate(a_chr, value = .data$value * exp(5e-5))
  r_tiny <- whep::estimate_source_reliability(
    a_chr,
    tiny_b,
    value,
    by = c("polity", "year")
  )
  testthat::expect_equal(r_tiny$pct_changed, 0)
  testthat::expect_equal(r_tiny$mad_sd, 0)

  # Disjoint positive keys: stratum = NULL -> 1-row n = 0; stratum -> 0 rows
  disj_a <- tibble::tibble(key = "k1", grp = "g1", value = 100)
  disj_b <- tibble::tibble(key = "k2", value = 100)
  r_d0 <- whep::estimate_source_reliability(disj_a, disj_b, value, by = "key")
  r_ds <- whep::estimate_source_reliability(
    disj_a,
    disj_b,
    value,
    by = "key",
    stratum = "grp"
  )
  testthat::expect_identical(nrow(r_d0), 1L)
  testthat::expect_identical(r_d0$n, 0L)
  testthat::expect_true(is.na(r_d0$rms_log_diff))
  testthat::expect_identical(nrow(r_ds), 0L)
  testthat::expect_true("grp" %in% names(r_ds))

  # Strict min_value boundary (> not >=), single matched pair (n = 1), NA
  # stratum sorted last, multi-column stratum, and stratum subset of by
  mv_a <- tibble::tribble(
    ~key, ~tier,       ~sub, ~value,
    "k1", "t1",        "x",  10,
    "k2", "t1",        "x",  10.1,
    "k3", NA_character_, "y",  20
  )
  mv_b <- tibble::tribble(
    ~key, ~value,
    "k1", 10,
    "k2", 10.1 * exp(0.5),
    "k3", 20 * exp(3.0)
  )
  r_mv <- whep::estimate_source_reliability(
    mv_a,
    mv_b,
    value,
    by = "key",
    stratum = c("tier", "sub"),
    min_value = 10,
    cap_log_diff = 1.5
  )
  # k1 has value == 10 so excluded by strict > min_value
  testthat::expect_identical(nrow(r_mv), 2L)
  testthat::expect_identical(r_mv$tier, c("t1", NA_character_))
  testthat::expect_identical(r_mv$n, c(1L, 1L))
  testthat::expect_equal(r_mv$med_log_diff, c(0.5, 3.0), tolerance = 1e-12)
  testthat::expect_equal(r_mv$mad_sd, c(0, 0), tolerance = 1e-12)
  testthat::expect_equal(r_mv$rms_log_diff, c(0.5, 1.5), tolerance = 1e-12)

  # Stratum column that is also part of `by`
  r_sub <- whep::estimate_source_reliability(
    a_chr,
    b_chr,
    value,
    by = c("polity", "year"),
    stratum = "polity"
  )
  testthat::expect_identical(r_sub$polity, c("ESP", "FRA"))
  testthat::expect_identical(r_sub$n, c(1L, 1L))

  # Many-to-many join (allow.cartesian = TRUE) counts all Cartesian matches
  mm_a <- tibble::tibble(key = c("k", "k"), value = c(100, 100))
  mm_b <- tibble::tibble(key = c("k", "k"), value = c(100, 100))
  r_mm <- whep::estimate_source_reliability(mm_a, mm_b, value, by = "key")
  testthat::expect_identical(r_mm$n, 4L)
})

testthat::test_that("estimate_source_reliability carries restricted provenance on all paths", {
  pub_a <- tibble::tibble(key = "k1", grp = "g1", value = 100)
  pub_b <- tibble::tibble(key = "k1", value = 110)
  rest_b <- whep::whep_carry_access(
    dplyr::mutate(pub_b, data_access = "restricted")
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))

  testthat::expect_false(
    inherits(
      whep::estimate_source_reliability(pub_a, pub_b, value, by = "key"),
      "whep_restricted_tbl"
    )
  )

  # data_b restricted propagates on non-stratified and stratified returns
  r_plain <- whep::estimate_source_reliability(pub_a, rest_b, value, by = "key")
  r_strat <- whep::estimate_source_reliability(
    pub_a,
    rest_b,
    value,
    by = "key",
    stratum = "grp"
  )
  testthat::expect_s3_class(r_plain, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_plain), "restricted")
  testthat::expect_s3_class(r_strat, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_strat), "restricted")

  # Early return: zero rows passing min_value
  r_zero <- whep::estimate_source_reliability(
    dplyr::mutate(pub_a, value = 0),
    rest_b,
    value,
    by = "key"
  )
  testthat::expect_s3_class(r_zero, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_zero), "restricted")

  # Early return: positive values but disjoint join keys
  r_disj <- whep::estimate_source_reliability(
    dplyr::mutate(pub_a, key = "other"),
    rest_b,
    value,
    by = "key",
    stratum = "grp"
  )
  testthat::expect_s3_class(r_disj, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_disj), "restricted")
})

testthat::test_that("pool_sources_precision covers correlated GLS options, linear, and invariants", {
  base_df <- tibble::tribble(
    ~polity, ~year, ~source, ~sd,  ~value,
    "P1",    2020L, "s1",    0.10, 100,
    "P1",    2020L, "s2",    0.10, 120,
    "P2",    2020L, "s1",    0.10, 80,
    "P2",    2020L, "s2",    0.10, 80,
    "P3",    2020L, "s1",    0.10, 0,
    "P3",    2020L, "s2",    0.10, 0
  )
  corr_tbl <- tibble::tibble(source_a = "s1", source_b = "s2", rho = 0.6)
  corr_lst <- list(list(source_a = "s1", source_b = "s2", rho = 0.6))

  # Top-level arg, options$source_correlation, and list input all match
  r_top <- whep::pool_sources_precision(
    base_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd"),
    source_correlation = corr_tbl
  )
  r_opt <- whep::pool_sources_precision(
    base_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd", source_correlation = corr_tbl)
  )
  r_lst <- whep::pool_sources_precision(
    base_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd"),
    source_correlation = corr_lst
  )
  testthat::expect_identical(r_top, r_opt)
  testthat::expect_identical(r_top, r_lst)

  # Exchangeable k = 2 exact SD inflation: sd * sqrt((1 + rho) / 2)
  # Equal-value cell P2 stays exact 80 with max_z == 0; all_zero P3 stays 0
  testthat::expect_equal(
    r_top$sd_log[1:2],
    rep(0.10 * sqrt((1 + 0.6) / 2), 2L),
    tolerance = 1e-12
  )
  testthat::expect_equal(r_top$value[[2L]], 80, tolerance = 1e-12)
  testthat::expect_equal(r_top$max_z[[2L]], 0, tolerance = 1e-12)
  testthat::expect_false(r_top$conflict[[2L]])
  testthat::expect_equal(r_top$value[[3L]], 0)
  testthat::expect_equal(r_top$sd_log[[3L]], 0)
  testthat::expect_equal(r_top$max_z[[3L]], 0)

  # Correlated conflict z-score strictly exceeds independent z-score
  r_ind <- whep::pool_sources_precision(
    base_df[base_df$polity == "P1", ],
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd", conflict_z = 1.8)
  )
  r_cor <- whep::pool_sources_precision(
    base_df[base_df$polity == "P1", ],
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd", conflict_z = 1.8),
    source_correlation = corr_tbl
  )
  testthat::expect_false(r_ind$conflict)
  testthat::expect_true(r_cor$conflict)
  testthat::expect_gt(r_cor$max_z, r_ind$max_z)

  # All-zero rho matches source_correlation = NULL bit-for-bit
  r_rho0 <- whep::pool_sources_precision(
    base_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd"),
    source_correlation = tibble::tibble(
      source_a = "s1",
      source_b = "s2",
      rho = 0
    )
  )
  r_null <- whep::pool_sources_precision(
    base_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd")
  )
  testthat::expect_identical(r_rho0, r_null)

  # Disjoint correlated pairs (s1,s2) & (s3,s4) when cell has (s1,s3) AND
  # duplicate source cell (s1,s1) both route via independent mat solve
  disj_df <- tibble::tribble(
    ~polity, ~year, ~source, ~sd,  ~value,
    "A",     2020L, "s1",    0.10, 100,
    "A",     2020L, "s3",    0.20, 120,
    "B",     2020L, "s1",    0.10, 100,
    "B",     2020L, "s1",    0.20, 120
  )
  corr_disj <- tibble::tribble(
    ~source_a, ~source_b, ~rho,
    "s1",      "s2",      0.5,
    "s3",      "s4",      0.5
  )
  r_dc <- whep::pool_sources_precision(
    disj_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd"),
    source_correlation = corr_disj
  )
  r_di <- whep::pool_sources_precision(
    disj_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd")
  )
  testthat::expect_equal(r_dc, r_di, tolerance = 1e-12)

  # Linear scale WITH source_correlation on signed values matches matrix GLS
  lin_df <- tibble::tribble(
    ~polity, ~year, ~source, ~sd, ~value,
    "L1",    2020L, "s1",    2,   -20,
    "L1",    2020L, "s2",    4,   10,
    "L1",    2020L, "s3",    3,   40
  )
  r_lin_c <- whep::pool_sources_precision(
    lin_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd", scale = "linear"),
    source_correlation = tibble::tibble(
      source_a = "s1",
      source_b = "s2",
      rho = 0.5
    )
  )
  sig_l <- diag(c(2, 4, 3)) %*%
    matrix(c(1, 0.5, 0, 0.5, 1, 0, 0, 0, 1), 3L, 3L) %*%
    diag(c(2, 4, 3))
  inv1_l <- solve(sig_l, c(1, 1, 1))
  mu_l <- sum(inv1_l * c(-20, 10, 40)) / sum(inv1_l)
  sd_l <- 1 / sqrt(sum(inv1_l))
  testthat::expect_true("sd" %in% names(r_lin_c))
  testthat::expect_equal(r_lin_c$value, mu_l, tolerance = 1e-12)
  testthat::expect_equal(r_lin_c$sd, sd_l, tolerance = 1e-12)

  # Negative GLS weight regime (rho > sd_min / sd_max): extrapolates past s1
  negw_df <- tibble::tribble(
    ~polity, ~year, ~source, ~sd,  ~value,
    "N1",    2020L, "s1",    0.05, 100,
    "N1",    2020L, "s2",    0.20, 140
  )
  r_negw <- whep::pool_sources_precision(
    negw_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd"),
    source_correlation = tibble::tibble(
      source_a = "s1",
      source_b = "s2",
      rho = 0.8
    )
  )
  sig_n <- diag(c(0.05, 0.20)) %*%
    matrix(c(1, 0.8, 0.8, 1), 2L, 2L) %*%
    diag(c(0.05, 0.20))
  inv_n <- solve(sig_n, c(1, 1))
  w_n <- inv_n / sum(inv_n)
  testthat::expect_lt(w_n[[2L]], 0)
  testthat::expect_equal(
    r_negw$value,
    exp(sum(w_n * log(c(100, 140)))),
    tolerance = 1e-12
  )
  testthat::expect_lt(r_negw$value, 100)

  # NA source alongside correlated pair vs literal "NA" source string
  na_src_df <- tibble::tribble(
    ~polity, ~year, ~source,       ~sd,  ~value,
    "C1",    2020L, "s1",          0.10, 100,
    "C1",    2020L, "s2",          0.10, 120,
    "C1",    2020L, NA_character_, 0.20, 110,
    "C2",    2020L, "s1",          0.10, 100,
    "C2",    2020L, "s2",          0.10, 120,
    "C2",    2020L, "NA",          0.20, 110
  )
  r_nas <- whep::pool_sources_precision(
    na_src_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd"),
    source_correlation = tibble::tibble(
      source_a = "s1",
      source_b = "s2",
      rho = 0.5
    )
  )
  testthat::expect_equal(
    r_nas$value[[1L]],
    r_nas$value[[2L]],
    tolerance = 1e-12
  )
  testthat::expect_identical(r_nas$sources, c("s1,s2", "NA,s1,s2"))

  # default_source_correlations() integration with equal-SD FBS vintage names
  fbs_df <- tibble::tribble(
    ~polity, ~year, ~source,                   ~flag, ~value,
    "ESP",   2020L, "FAOSTAT_FBS_New",         "E",   100,
    "ESP",   2020L, "FAOSTAT_FBS_New_rebased", "E",   104,
    "ESP",   2020L, "FAOSTAT_FBS_Old",         "E",   98
  )
  r_fbs_ind <- whep::pool_sources_precision(
    fbs_df,
    value,
    source,
    .by = "polity",
    options = list(flag_col = "flag")
  )
  r_fbs_cor <- whep::pool_sources_precision(
    fbs_df,
    value,
    source,
    .by = "polity",
    options = list(flag_col = "flag"),
    source_correlation = whep::default_source_correlations()
  )
  testthat::expect_true(is.finite(r_fbs_cor$value) && r_fbs_cor$value > 0)
  testthat::expect_gt(r_fbs_cor$sd_log, r_fbs_ind$sd_log)
  testthat::expect_lt(r_fbs_cor$sd_log, 0.15)
})

testthat::test_that("pool_sources_precision covers single-row, all-NA, linear buckets, and custom rel", {
  # Single-row input + string column names + custom time_col
  one_df <- tibble::tibble(polity = "P1", yr = 2020L, src = "s1", val = 42)
  r_one <- whep::pool_sources_precision(
    one_df,
    "val",
    "src",
    time_col = "yr",
    .by = "polity"
  )
  testthat::expect_identical(nrow(r_one), 1L)
  testthat::expect_equal(r_one$val, 42)
  testthat::expect_identical(r_one$n_sources, 1L)
  testthat::expect_true(is.na(r_one$max_z))

  # All-NA input across multiple cells (length(fin_idx) == 0 early return)
  all_na <- tibble::tribble(
    ~polity, ~year, ~source, ~value,
    "P1",    2020L, "s1",    NA_real_,
    "P2",    2020L, "s2",    NA_real_
  )
  r_allna <- whep::pool_sources_precision(all_na, value, source, .by = "polity")
  testthat::expect_identical(r_allna$n_sources, c(0L, 0L))
  testthat::expect_true(all(is.na(r_allna$value)))
  testthat::expect_true(all(!r_allna$conflict))

  # Inf/NaN ignored as non-finite; all-NA sources -> NA_character_; duplicate
  # source labels deduplicated in `sources` while `n_sources` counts rows
  edge_df <- tibble::tribble(
    ~polity, ~year, ~source,       ~sd,      ~value,
    "P1",    2020L, "s1",          0.10,     Inf,
    "P1",    2020L, "s2",          NA_real_, 100,
    "P2",    2020L, NA_character_, 0.10,     50,
    "P3",    2020L, NA_character_, 0.10,     50,
    "P3",    2020L, "s1",          0.10,     55,
    "P4",    2020L, "s1",          0.10,     80,
    "P4",    2020L, "s1",          0.10,     84
  )
  r_edge <- whep::pool_sources_precision(
    edge_df,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd", default_sd = 0.25)
  )
  testthat::expect_identical(r_edge$n_sources, c(1L, 1L, 2L, 2L))
  testthat::expect_equal(r_edge$sd_log[[1L]], 0.25, tolerance = 1e-12)
  testthat::expect_identical(r_edge$sources, c("s2", NA_character_, "s1", "s1"))

  # Custom reliability with invalid/NA obs_sd_log falls back to default_sd
  rel_df <- tibble::tribble(
    ~year, ~source, ~flag, ~value,
    2020L, "s1",    "OK",  100,
    2020L, "s2",    "BAD", 100,
    2020L, "s3",    "MISS", 100
  )
  rel_custom <- tibble::tribble(
    ~flag,  ~obs_sd_log,
    "OK",   0.05,
    "BAD",  -0.1,
    "MISS", NA_real_
  )
  r_rel <- whep::pool_sources_precision(
    rel_df,
    value,
    source,
    options = list(
      flag_col = "flag",
      reliability = rel_custom,
      default_sd = 0.20
    )
  )
  exp_sd <- 1 / sqrt(1 / 0.05^2 + 1 / 0.20^2 + 1 / 0.20^2)
  testthat::expect_equal(r_rel$sd_log, exp_sd, tolerance = 1e-12)

  # Linear scale across k = 1, 2, 3, 4, 5 sources: exact sd < min(sd_i) for k>=2
  lin_k <- tibble::tribble(
    ~polity, ~year, ~source, ~sd, ~value,
    "K1",    2020L, "s1",    2,   10,
    "K2",    2020L, "s1",    2,   10,
    "K2",    2020L, "s2",    3,   20,
    "K3",    2020L, "s1",    2,   10,
    "K3",    2020L, "s2",    3,   20,
    "K3",    2020L, "s3",    4,   30,
    "K4",    2020L, "s1",    2,   10,
    "K4",    2020L, "s2",    3,   20,
    "K4",    2020L, "s3",    4,   30,
    "K4",    2020L, "s4",    5,   40,
    "K5",    2020L, "s1",    2,   10,
    "K5",    2020L, "s2",    3,   20,
    "K5",    2020L, "s3",    4,   30,
    "K5",    2020L, "s4",    5,   40,
    "K5",    2020L, "s5",    6,   50
  )
  r_lk <- whep::pool_sources_precision(
    lin_k,
    value,
    source,
    .by = "polity",
    options = list(sd_col = "sd", scale = "linear")
  )
  testthat::expect_identical(r_lk$n_sources, c(1L, 2L, 3L, 4L, 5L))
  testthat::expect_true(all(r_lk$sd[2:5] < 2))
  k5 <- lin_k[lin_k$polity == "K5", ]
  w5 <- 1 / (k5$sd^2)
  dy5 <- abs(outer(k5$value, k5$value, "-"))
  ds5 <- sqrt(outer(k5$sd^2, k5$sd^2, "+"))
  testthat::expect_equal(
    r_lk$value[[5L]],
    sum(w5 * k5$value) / sum(w5),
    tolerance = 1e-12
  )
  testthat::expect_equal(r_lk$sd[[5L]], 1 / sqrt(sum(w5)), tolerance = 1e-12)
  testthat::expect_equal(
    r_lk$max_z[[5L]],
    max((dy5 / ds5)[upper.tri(dy5)]),
    tolerance = 1e-12
  )
})

testthat::test_that("estimate_source_reliability and pool_sources_precision reject bad inputs", {
  df_rel <- tibble::tibble(id = 1:2, grp = c("a", "b"), value = c(10, 20))

  # estimate_source_reliability guards
  testthat::expect_error(
    whep::estimate_source_reliability("bad", df_rel, value, by = "id"),
    "data frame"
  )
  testthat::expect_error(
    whep::estimate_source_reliability(df_rel, "bad", value, by = "id"),
    "data frame"
  )
  testthat::expect_error(
    whep::estimate_source_reliability(df_rel, df_rel, NULL, by = "id"),
    "column name"
  )
  testthat::expect_error(
    whep::estimate_source_reliability(
      df_rel,
      dplyr::rename(df_rel, other = "value"),
      value,
      by = "id"
    ),
    "not found"
  )
  testthat::expect_error(
    whep::estimate_source_reliability(df_rel, df_rel, value, by = character(0)),
    "non-empty"
  )
  testthat::expect_error(
    whep::estimate_source_reliability(
      df_rel,
      dplyr::rename(df_rel, id2 = "id"),
      value,
      by = "id"
    ),
    "not found"
  )
  testthat::expect_error(
    whep::estimate_source_reliability(
      df_rel,
      df_rel,
      value,
      by = "id",
      stratum = character(0)
    ),
    "non-empty"
  )
  testthat::expect_error(
    whep::estimate_source_reliability(
      df_rel,
      df_rel,
      value,
      by = "id",
      min_value = Inf
    ),
    "finite"
  )
  testthat::expect_error(
    whep::estimate_source_reliability(
      df_rel,
      df_rel,
      value,
      by = "id",
      cap_log_diff = NA_real_
    ),
    "numeric"
  )

  # pool_sources_precision guards including source_correlation classes
  df_p <- tibble::tribble(
    ~polity, ~year, ~source, ~sd,  ~value,
    "P1",    2020L, "s1",    0.10, 100,
    "P1",    2020L, "s2",    0.10, 110
  )
  corr_ok <- tibble::tibble(source_a = "s1", source_b = "s2", rho = 0.5)

  testthat::expect_error(
    whep::pool_sources_precision(
      df_p,
      value,
      source,
      .by = "polity",
      options = list(source_correlation = corr_ok),
      source_correlation = corr_ok
    ),
    class = "whep_source_correlation_error"
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      df_p,
      value,
      source,
      .by = "polity",
      source_correlation = tibble::tibble(
        source_a = "s1",
        source_b = "s2",
        rho = 1.0
      )
    ),
    class = "whep_source_correlation_range_error"
  )
  # Duplicate correlated source (s1, s1, s2) with rho = 0.8 has min eig < 0
  dup_corr_df <- tibble::tribble(
    ~polity, ~year, ~source, ~sd,  ~value,
    "P1",    2020L, "s1",    0.10, 100,
    "P1",    2020L, "s1",    0.10, 102,
    "P1",    2020L, "s2",    0.10, 105
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      dup_corr_df,
      value,
      source,
      .by = "polity",
      options = list(sd_col = "sd"),
      source_correlation = tibble::tibble(
        source_a = "s1",
        source_b = "s2",
        rho = 0.8
      )
    ),
    class = "whep_source_correlation_npd_error"
  )

  testthat::expect_error(
    whep::pool_sources_precision("bad", value, source),
    "data frame"
  )
  testthat::expect_error(
    whep::pool_sources_precision(df_p, value, source, .by = c("")),
    "character"
  )
  testthat::expect_error(
    whep::pool_sources_precision(df_p, value, missing_src),
    "not found"
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      df_p,
      value,
      source,
      options = list(sd_col = "missing_sd")
    ),
    "sd_col"
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      df_p,
      value,
      source,
      options = list(flag_col = "missing_flag")
    ),
    "flag_col"
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      df_p,
      value,
      source,
      options = list(conflict_z = 0)
    ),
    "range"
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      df_p,
      value,
      source,
      options = list(default_sd = -0.1)
    ),
    "range"
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      df_p,
      value,
      source,
      options = list(reliability = tibble::tibble(flag = "A"))
    ),
    "obs_sd_log"
  )
  testthat::expect_error(
    whep::pool_sources_precision(df_p, value, source, options = list(1L)),
    "named"
  )
  testthat::expect_error(
    whep::pool_sources_precision(df_p, value, source, options = "bad"),
    "named list"
  )
})

testthat::test_that(".panel_make_key encodes NA and empty strings unambiguously", {
  df_one <- tibble::tibble(k = c("A", "NA", NA_character_, ""))
  k_one <- whep:::.panel_make_key(df_one, "k")
  testthat::expect_false(anyNA(k_one))
  testthat::expect_true(all(nzchar(k_one)))
  testthat::expect_identical(length(unique(k_one)), 4L)
  testthat::expect_identical(k_one[1:2], c("A", "NA"))

  df_two <- tibble::tibble(
    a = c("X", "X", "X", "X"),
    b = c("A", "NA", NA_character_, "")
  )
  k_two <- whep:::.panel_make_key(df_two, c("a", "b"))
  testthat::expect_false(anyNA(k_two))
  testthat::expect_true(all(nzchar(k_two)))
  testthat::expect_identical(length(unique(k_two)), 4L)
})

testthat::test_that("pool_sources_precision rejects NaN in sd_col like Inf", {
  mk <- function(s) {
    tibble::tibble(
      polity_code = "A",
      year = 2000L,
      source = c("s1", "s2"),
      value = c(100, 120),
      sd = c(s, 0.2)
    )
  }
  testthat::expect_error(
    whep::pool_sources_precision(
      mk(Inf),
      value,
      source,
      .by = "polity_code",
      options = list(sd_col = "sd")
    ),
    "must be positive"
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      mk(NaN),
      value,
      source,
      .by = "polity_code",
      options = list(sd_col = "sd")
    ),
    "must be positive"
  )
})
