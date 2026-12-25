# Tests for Decision J4 (eduaguilera/whep#1773): opt-in correlated multi-source
# precision pooling, default_source_correlations(), and
# diagnose_precision_pooling(). All fixtures are self-contained and offline.

j4_hostile_orders <- function(data) {
  n <- nrow(data)
  scramble <- c(seq(2L, n, by = 2L), seq(1L, n, by = 2L))
  list(
    as_given = data,
    reversed = data[rev(seq_len(n)), ],
    scrambled = data[scramble, ]
  )
}

j4_fbs_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~source,                   ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_New",         "A",       100,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_Old_rebased", "A",       106,
    2011L, "ESP-1978-2025", "FAOSTAT_FBS_New",         "E",       100,
    2011L, "ESP-1978-2025", "FAOSTAT_FBS_Old_rebased", "E",       112,
    2011L, "ESP-1978-2025", "FAOSTAT_prod",            "E",       95,
    2012L, "ESP-1978-2025", "FAOSTAT_FBS_New",         "A",       108,
    2010L, "FRA-1958-2025", "FAOSTAT_FBS_New",         "A",       200,
    2010L, "FRA-1958-2025", "FAOSTAT_prod",            "E",       210,
    2011L, "FRA-1958-2025", "FAOSTAT_FBS_New",         "A",       NA_real_,
    2011L, "FRA-1958-2025", "FAOSTAT_FBS_Old_rebased", "E",       NA_real_
  )
}

j4_fbs_priority <- function() {
  c(
    FAOSTAT_prod = 1L,
    FAOSTAT_FBS_New = 2L,
    FAOSTAT_FBS_Old_rebased = 3L
  )
}

# --- default_source_correlations() --------------------------------------------

testthat::test_that("default_source_correlations returns SPD assumed sensitivity table", {
  tbl <- whep::default_source_correlations()

  testthat::expect_s3_class(tbl, "tbl_df")
  testthat::expect_named(
    tbl,
    c("source_a", "source_b", "rho", "relationship", "basis")
  )
  testthat::expect_gt(nrow(tbl), 0L)
  testthat::expect_true(all(tbl$rho >= 0 & tbl$rho <= 0.99))
  testthat::expect_true(all(tbl$source_a != tbl$source_b))
  testthat::expect_true(all(grepl("assumed, sensitivity parameter", tbl$basis)))

  pair_keys <- paste(
    pmin(tbl$source_a, tbl$source_b),
    pmax(tbl$source_a, tbl$source_b),
    sep = "|"
  )
  testthat::expect_equal(anyDuplicated(pair_keys), 0L)
  testthat::expect_true(
    "FAOSTAT_FBS_New|FAOSTAT_FBS_Old_rebased" %in% pair_keys
  )

  # Default and uniform sensitivity sweeps across [0, 0.99] must all be SPD.
  probe <- tibble::tribble(
    ~year, ~polity_code,    ~source,                   ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_New",         "A",       100,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_Old_rebased", "A",       104
  )
  for (r in c(0, 0.5, 0.8, 0.99)) {
    corr_r <- whep::default_source_correlations(rho = r)
    testthat::expect_true(all(corr_r$rho == r))
    pooled <- whep::pool_sources_precision(
      probe,
      value,
      source,
      .by = "polity_code",
      options = list(flag_col = "fao_flag"),
      source_correlation = corr_r
    )
    testthat::expect_equal(pooled$sd_log, 0.03 * sqrt((1 + r) / 2))
  }

  # Invalid rho overrides abort cleanly with typed condition class.
  for (bad_rho in list(-0.1, 0.995, 1, NA_real_, Inf, "0.5", c(0.2, 0.5))) {
    testthat::expect_error(
      whep::default_source_correlations(rho = bad_rho),
      class = "whep_source_correlation_range_error"
    )
  }
})

# --- (a) Default NULL bit-for-bit parity --------------------------------------

testthat::test_that("source_correlation = NULL preserves bit-for-bit parity", {
  panel <- j4_fbs_fixture()
  prio <- j4_fbs_priority()

  # pool_sources_precision: omitted vs NULL vs empty vs rho = 0.
  p_omit <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag")
  )
  p_null <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag"),
    source_correlation = NULL
  )
  p_empty_df <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag"),
    source_correlation = tibble::tibble(
      source_a = character(0),
      source_b = character(0),
      rho = numeric(0)
    )
  )
  p_empty_list <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag"),
    source_correlation = list()
  )
  p_zero <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag"),
    source_correlation = whep::default_source_correlations(rho = 0)
  )

  testthat::expect_identical(p_null, p_omit)
  testthat::expect_identical(p_empty_df, p_omit)
  testthat::expect_identical(p_empty_list, p_omit)
  testthat::expect_identical(p_zero, p_omit)

  # consolidate_sources: precision and priority modes match bit-for-bit.
  c_prec_omit <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  c_prec_null <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    mode = "precision",
    include_uncertainty = TRUE,
    source_correlation = NULL,
    verbose = FALSE
  )
  c_prec_zero <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    mode = "precision",
    include_uncertainty = TRUE,
    source_correlation = whep::default_source_correlations(rho = 0),
    verbose = FALSE
  )
  testthat::expect_identical(c_prec_null, c_prec_omit)
  testthat::expect_identical(c_prec_zero, c_prec_omit)

  c_prio_omit <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    mode = "priority",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  c_prio_null <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    mode = "priority",
    include_uncertainty = TRUE,
    source_correlation = NULL,
    verbose = FALSE
  )
  testthat::expect_identical(c_prio_null, c_prio_omit)

  # Uncorrelated cells in a mixed panel stay bitwise identical to rho = 0.
  c_corr <- whep::consolidate_sources(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    mode = "precision",
    include_uncertainty = TRUE,
    source_correlation = whep::default_source_correlations(),
    verbose = FALSE
  )
  fra_2010_indep <- c_prec_omit[
    c_prec_omit$polity_code == "FRA-1958-2025" & c_prec_omit$year == 2010L,
  ]
  fra_2010_corr <- c_corr[
    c_corr$polity_code == "FRA-1958-2025" & c_corr$year == 2010L,
  ]
  testthat::expect_identical(fra_2010_corr, fra_2010_indep)
})

# --- (b) Mathematical GLS identities ------------------------------------------

testthat::test_that("two equal-variance sources satisfy var_corr = sigma^2 * (1 + rho) / 2", {
  sigma <- 0.10
  df_log <- tibble::tribble(
    ~polity_code,    ~year, ~source,                   ~sd,   ~value,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_New",         sigma, 100,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_Old_rebased", sigma, 120
  )
  base_log <- whep::pool_sources_precision(
    df_log,
    value,
    source,
    .by = "polity_code",
    options = list(sd_col = "sd", scale = "log")
  )
  testthat::expect_equal(base_log$sd_log, sigma / sqrt(2))

  for (r in c(0, 0.25, 0.5, 0.8, 0.99)) {
    corr <- tibble::tibble(
      source_a = "FAOSTAT_FBS_Old_rebased",
      source_b = "FAOSTAT_FBS_New",
      rho = r
    )
    res_log <- whep::pool_sources_precision(
      df_log,
      value,
      source,
      .by = "polity_code",
      options = list(sd_col = "sd", scale = "log"),
      source_correlation = corr
    )
    expected_var <- sigma^2 * (1 + r) / 2
    expected_sd <- sqrt(expected_var)
    expected_z <- abs(log(100) - log(120)) / (sigma * sqrt(2 * (1 - r)))

    testthat::expect_equal(res_log$value, sqrt(100 * 120), tolerance = 1e-12)
    testthat::expect_equal(res_log$sd_log^2, expected_var, tolerance = 1e-12)
    testthat::expect_equal(res_log$sd_log, expected_sd, tolerance = 1e-12)
    testthat::expect_equal(
      res_log$sd_log / base_log$sd_log,
      sqrt(1 + r),
      tolerance = 1e-12
    )
    testthat::expect_equal(res_log$max_z, expected_z, tolerance = 1e-12)
  }

  # At rho = 0.5, SD inflation factor is exactly sqrt(1.5).
  res_05 <- whep::consolidate_sources(
    df_log,
    value_col = value,
    source_col = source,
    .by = "polity_code",
    mode = "precision",
    reliability = c(FAOSTAT_FBS_New = sigma, FAOSTAT_FBS_Old_rebased = sigma),
    include_uncertainty = TRUE,
    source_correlation = tibble::tibble(
      source_a = "FAOSTAT_FBS_Old_rebased",
      source_b = "FAOSTAT_FBS_New",
      rho = 0.5
    ),
    verbose = FALSE
  )
  testthat::expect_equal(
    res_05$value_sd_log / base_log$sd_log,
    sqrt(1.5),
    tolerance = 1e-12
  )

  # At rho = 0.99, SD approaches single-source sigma from below.
  res_99 <- whep::pool_sources_precision(
    df_log,
    value,
    source,
    .by = "polity_code",
    options = list(sd_col = "sd", scale = "log"),
    source_correlation = tibble::tibble(
      source_a = "FAOSTAT_FBS_Old_rebased",
      source_b = "FAOSTAT_FBS_New",
      rho = 0.99
    )
  )
  testthat::expect_lt(res_99$sd_log, sigma)
  testthat::expect_gt(res_99$sd_log, 0.997 * sigma)

  # Same analytical identity holds on linear scale with signed values.
  df_lin <- tibble::tribble(
    ~polity_code,    ~year, ~source, ~sd, ~value,
    "ESP-1978-2025", 2010L, "s1",    2,   -10,
    "ESP-1978-2025", 2010L, "s2",    2,   -20
  )
  res_lin <- whep::pool_sources_precision(
    df_lin,
    value,
    source,
    .by = "polity_code",
    options = list(sd_col = "sd", scale = "linear", conflict_z = 3),
    source_correlation = tibble::tibble(
      source_a = "s1",
      source_b = "s2",
      rho = 0.5
    )
  )
  testthat::expect_equal(res_lin$value, -15, tolerance = 1e-12)
  testthat::expect_equal(res_lin$sd, 2 * sqrt(1.5 / 2), tolerance = 1e-12)
  testthat::expect_equal(res_lin$max_z, 10 / (2 * sqrt(1)), tolerance = 1e-12)
  testthat::expect_true(res_lin$conflict)
})

testthat::test_that("three-source GLS down-weights a correlated derived pair vs independent source", {
  sigma <- 0.10
  v_new <- 100
  v_old <- 105
  v_prod <- 120
  df <- tibble::tribble(
    ~polity_code,    ~year, ~source,                   ~sd,   ~value,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_New",         sigma, v_new,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_Old_rebased", sigma, v_old,
    "ESP-1978-2025", 2010L, "FAOSTAT_prod",            sigma, v_prod
  )

  for (r in c(0, 0.5, 0.8, 0.99)) {
    res <- whep::pool_sources_precision(
      df,
      value,
      source,
      .by = "polity_code",
      options = list(sd_col = "sd", scale = "log"),
      source_correlation = tibble::tibble(
        source_a = "FAOSTAT_FBS_Old_rebased",
        source_b = "FAOSTAT_FBS_New",
        rho = r
      )
    )
    w_pair_each <- 1 / (3 + r)
    w_prod <- (1 + r) / (3 + r)
    expected_mu <- w_pair_each *
      log(v_new) +
      w_pair_each * log(v_old) +
      w_prod * log(v_prod)
    expected_sd <- sigma * sqrt((1 + r) / (3 + r))

    testthat::expect_equal(res$value, exp(expected_mu), tolerance = 1e-12)
    testthat::expect_equal(res$sd_log, expected_sd, tolerance = 1e-12)
  }

  # Higher rho pulls the pooled mean closer to the independent FAOSTAT_prod.
  r0 <- whep::pool_sources_precision(
    df,
    value,
    source,
    .by = "polity_code",
    options = list(sd_col = "sd")
  )
  r8 <- whep::pool_sources_precision(
    df,
    value,
    source,
    .by = "polity_code",
    options = list(sd_col = "sd"),
    source_correlation = tibble::tibble(
      source_a = "FAOSTAT_FBS_Old_rebased",
      source_b = "FAOSTAT_FBS_New",
      rho = 0.8
    )
  )
  testthat::expect_lt(abs(r8$value - v_prod), abs(r0$value - v_prod))
  testthat::expect_gt(r8$sd_log, r0$sd_log)
})

testthat::test_that("two unequal-variance sources match closed-form GLS in moderate and high-rho regimes", {
  cases <- tibble::tribble(
    ~s1,  ~s2,  ~rho,
    0.08, 0.15, 0.5,
    0.03, 0.15, 0.5
  )
  for (i in seq_len(nrow(cases))) {
    s1 <- cases$s1[[i]]
    s2 <- cases$s2[[i]]
    r <- cases$rho[[i]]
    df <- tibble::tribble(
      ~year, ~source, ~sd, ~value,
      2010L, "s1",    s1,  100,
      2010L, "s2",    s2,  110
    )
    res <- whep::pool_sources_precision(
      df,
      value,
      source,
      options = list(sd_col = "sd", scale = "log"),
      source_correlation = tibble::tibble(
        source_a = "s1",
        source_b = "s2",
        rho = r
      )
    )
    denom <- s1^2 + s2^2 - 2 * r * s1 * s2
    w1 <- (s2^2 - r * s1 * s2) / denom
    w2 <- (s1^2 - r * s1 * s2) / denom
    expected_mu <- w1 * log(100) + w2 * log(110)
    expected_sd <- sqrt((s1^2 * s2^2 * (1 - r^2)) / denom)

    testthat::expect_equal(res$value, exp(expected_mu), tolerance = 1e-12)
    testthat::expect_equal(res$sd_log, expected_sd, tolerance = 1e-12)
  }
})

testthat::test_that("source_correlation supports symmetry, list forms, options, mixed zeros, and row-order invariance", {
  panel <- j4_fbs_fixture()

  corr_ab <- tibble::tibble(
    source_a = "FAOSTAT_FBS_Old_rebased",
    source_b = "FAOSTAT_FBS_New",
    rho = 0.6
  )
  corr_ba <- tibble::tibble(
    source_a = "FAOSTAT_FBS_New",
    source_b = "FAOSTAT_FBS_Old_rebased",
    rho = 0.6
  )
  corr_records <- list(
    fbs_pair = list(
      source_a = "FAOSTAT_FBS_Old_rebased",
      source_b = "FAOSTAT_FBS_New",
      rho = 0.6
    )
  )
  corr_col_list <- list(
    source_a = "FAOSTAT_FBS_Old_rebased",
    source_b = "FAOSTAT_FBS_New",
    rho = 0.6
  )

  res_ab <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag"),
    source_correlation = corr_ab
  )
  res_ba <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag"),
    source_correlation = corr_ba
  )
  res_records <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag"),
    source_correlation = corr_records
  )
  res_col_list <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag"),
    source_correlation = corr_col_list
  )
  res_opt <- whep::pool_sources_precision(
    panel,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag", source_correlation = corr_ab)
  )

  testthat::expect_identical(res_ba, res_ab)
  testthat::expect_identical(res_records, res_ab)
  testthat::expect_identical(res_col_list, res_ab)
  testthat::expect_identical(res_opt, res_ab)

  # Supplying both direct source_correlation and options$source_correlation aborts.
  testthat::expect_error(
    whep::pool_sources_precision(
      panel,
      value,
      source,
      .by = "polity_code",
      options = list(flag_col = "fao_flag", source_correlation = corr_ab),
      source_correlation = corr_ab
    ),
    class = "whep_source_correlation_error"
  )

  # Bitwise invariance to arbitrary input row orderings.
  ordered_res <- purrr::map(
    j4_hostile_orders(panel),
    \(x) {
      whep::pool_sources_precision(
        x,
        value,
        source,
        .by = "polity_code",
        options = list(flag_col = "fao_flag"),
        source_correlation = corr_ab
      )
    }
  )
  testthat::expect_identical(ordered_res$reversed, ordered_res$as_given)
  testthat::expect_identical(ordered_res$scrambled, ordered_res$as_given)

  # All-zero and mixed-zero cells on log scale stay finite and sensible.
  zeros <- tibble::tribble(
    ~polity_code,    ~year, ~source,                   ~fao_flag, ~value,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_New",         "A",       0,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_Old_rebased", "A",       0,
    "ESP-1978-2025", 2011L, "FAOSTAT_FBS_New",         "A",       100,
    "ESP-1978-2025", 2011L, "FAOSTAT_FBS_Old_rebased", "I",       0
  )
  z_res <- whep::pool_sources_precision(
    zeros,
    value,
    source,
    .by = "polity_code",
    options = list(flag_col = "fao_flag"),
    source_correlation = corr_ab
  )
  testthat::expect_equal(z_res$value[1], 0)
  testthat::expect_equal(z_res$sd_log[1], 0)
  testthat::expect_true(is.finite(z_res$value[2]))
  testthat::expect_true(is.finite(z_res$sd_log[2]))
  testthat::expect_true(z_res$conflict[2])
})

# --- (c) Boundary validation and NPD aborts -----------------------------------

testthat::test_that("non-positive-definite correlation matrices abort cleanly", {
  panel <- tibble::tribble(
    ~polity_code,    ~year, ~source, ~fao_flag, ~value,
    "ESP-1978-2025", 2010L, "A",     "A",       100,
    "ESP-1978-2025", 2010L, "B",     "A",       105,
    "ESP-1978-2025", 2010L, "C",     "A",       110
  )

  # Triangle with (A,B)=0.9, (B,C)=0.9, (A,C)=0 has min_eig = 1 - 0.9*sqrt(2) < 0.
  npd_tri <- tibble::tribble(
    ~source_a, ~source_b, ~rho,
    "A",       "B",       0.9,
    "B",       "C",       0.9
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      panel,
      value,
      source,
      .by = "polity_code",
      source_correlation = npd_tri
    ),
    class = "whep_source_correlation_npd_error"
  )
  testthat::expect_error(
    whep::consolidate_sources(
      panel,
      value_col = value,
      source_col = source,
      .by = "polity_code",
      mode = "precision",
      source_correlation = npd_tri,
      verbose = FALSE
    ),
    class = "whep_source_correlation_npd_error"
  )

  # Boundary check fires even on zero-row input.
  empty_panel <- panel[0L, ]
  testthat::expect_error(
    whep::pool_sources_precision(
      empty_panel,
      value,
      source,
      .by = "polity_code",
      source_correlation = npd_tri
    ),
    class = "whep_source_correlation_npd_error"
  )

  # Exact singular boundary: 0.8^2 + 0.8^2 - 1 = 0.28 -> min_eig = 0.
  singular_tri <- tibble::tribble(
    ~source_a, ~source_b, ~rho,
    "A",       "B",       0.8,
    "B",       "C",       0.8,
    "A",       "C",       0.28
  )
  testthat::expect_error(
    whep::pool_sources_precision(
      panel,
      value,
      source,
      .by = "polity_code",
      source_correlation = singular_tri
    ),
    class = "whep_source_correlation_npd_error"
  )

  # Duplicate source rows in direct pool_sources_precision() forming NPD cell Sigma.
  dup_cell <- tibble::tribble(
    ~polity_code,    ~year, ~source, ~value,
    "ESP-1978-2025", 2010L, "A",     100,
    "ESP-1978-2025", 2010L, "A",     102,
    "ESP-1978-2025", 2010L, "B",     104
  )
  pair_08 <- tibble::tibble(source_a = "A", source_b = "B", rho = 0.8)
  testthat::expect_error(
    whep::pool_sources_precision(
      dup_cell,
      value,
      source,
      .by = "polity_code",
      source_correlation = pair_08
    ),
    class = "whep_source_correlation_npd_error"
  )
})

testthat::test_that("malformed source_correlation inputs abort with typed condition classes", {
  panel <- j4_fbs_fixture()

  # Out-of-range rho values.
  for (bad_rho in list(-0.01, 0.991, 1.0, NA_real_, Inf, "0.5")) {
    spec <- tibble::tibble(source_a = "A", source_b = "B", rho = bad_rho)
    testthat::expect_error(
      whep::pool_sources_precision(
        panel,
        value,
        source,
        .by = "polity_code",
        source_correlation = spec
      ),
      class = "whep_source_correlation_range_error"
    )
  }

  # Self-correlation, reversed duplicate pair, missing col, bad types, bad lists.
  bad_specs <- list(
    self_pair = tibble::tibble(source_a = "A", source_b = "A", rho = 0.5),
    dup_rev = tibble::tribble(
      ~source_a, ~source_b, ~rho,
      "A",       "B",       0.5,
      "B",       "A",       0.5
    ),
    missing_col = tibble::tibble(source_a = "A", source_b = "B"),
    na_src = tibble::tibble(
      source_a = NA_character_,
      source_b = "B",
      rho = 0.5
    ),
    blank_src = tibble::tibble(source_a = "", source_b = "B", rho = 0.5),
    num_src = tibble::tibble(source_a = 1L, source_b = 2L, rho = 0.5),
    bad_record = list(list(source_a = "A", rho = 0.5)),
    vec_record = list(list(source_a = c("A", "C"), source_b = "B", rho = 0.5)),
    unequal_cols = list(
      source_a = c("A", "B"),
      source_b = "C",
      rho = c(0.5, 0.5)
    ),
    atomic_val = 0.5
  )
  for (nm in names(bad_specs)) {
    testthat::expect_error(
      whep::pool_sources_precision(
        panel,
        value,
        source,
        .by = "polity_code",
        source_correlation = bad_specs[[nm]]
      ),
      class = "whep_source_correlation_error"
    )
  }
})

# --- (d) Caller input immutability (#1737) ------------------------------------

testthat::test_that("correlated pooling and diagnostic never mutate caller inputs", {
  base_panel <- j4_fbs_fixture()
  base_corr <- whep::default_source_correlations()
  prio <- j4_fbs_priority()

  converters <- list(
    tbl = tibble::as_tibble,
    df = as.data.frame,
    dt = data.table::as.data.table
  )

  for (nm in names(converters)) {
    conv <- converters[[nm]]

    p_in <- conv(unserialize(serialize(base_panel, NULL)))
    c_in <- conv(unserialize(serialize(base_corr, NULL)))
    snap_p <- serialize(p_in, NULL)
    snap_c <- serialize(c_in, NULL)

    whep::pool_sources_precision(
      p_in,
      value,
      source,
      .by = "polity_code",
      options = list(flag_col = "fao_flag"),
      source_correlation = c_in
    )
    testthat::expect_identical(serialize(p_in, NULL), snap_p)
    testthat::expect_identical(serialize(c_in, NULL), snap_c)

    whep::consolidate_sources(
      p_in,
      value_col = value,
      source_col = source,
      priority = prio,
      .by = "polity_code",
      mode = "precision",
      include_uncertainty = TRUE,
      source_correlation = c_in,
      verbose = FALSE
    )
    testthat::expect_identical(serialize(p_in, NULL), snap_p)
    testthat::expect_identical(serialize(c_in, NULL), snap_c)

    whep::diagnose_precision_pooling(
      p_in,
      value_col = value,
      source_col = source,
      priority = prio,
      .by = "polity_code",
      source_correlation = c_in
    )
    testthat::expect_identical(serialize(p_in, NULL), snap_p)
    testthat::expect_identical(serialize(c_in, NULL), snap_c)
  }
})

# --- (e) diagnose_precision_pooling() -----------------------------------------

testthat::test_that("diagnose_precision_pooling compares priority, indep, and correlated precision", {
  panel <- j4_fbs_fixture()
  prio <- j4_fbs_priority()

  diag <- whep::diagnose_precision_pooling(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    source_correlation = whep::default_source_correlations(rho = 0.5)
  )

  testthat::expect_named(diag, c("summary", "cells"))
  testthat::expect_s3_class(diag$summary, "tbl_df")
  testthat::expect_s3_class(diag$cells, "tbl_df")
  testthat::expect_equal(nrow(diag$summary), 3L)
  testthat::expect_equal(
    diag$summary$regime,
    c("priority", "precision_indep", "precision_corr")
  )

  # 5 total cells: 3 overlap (ESP 2010, ESP 2011, FRA 2010), 2 correlated (ESP 2010, 2011).
  testthat::expect_equal(diag$summary$n_cells, c(5L, 5L, 5L))
  testthat::expect_equal(diag$summary$n_overlap_cells, c(3L, 3L, 3L))
  testthat::expect_equal(diag$summary$n_correlated_cells, c(0L, 0L, 2L))

  s_prio <- diag$summary[diag$summary$regime == "priority", ]
  s_indep <- diag$summary[diag$summary$regime == "precision_indep", ]
  s_corr <- diag$summary[diag$summary$regime == "precision_corr", ]

  testthat::expect_equal(s_prio$median_rel_shift_vs_priority, 0)
  testthat::expect_equal(s_prio$max_rel_shift_vs_priority, 0)
  testthat::expect_equal(s_indep$median_rel_shift_vs_indep, 0)
  testthat::expect_equal(s_indep$max_rel_shift_vs_indep, 0)
  testthat::expect_equal(s_indep$median_sd_inflation, 1)
  testthat::expect_equal(s_indep$max_sd_inflation, 1)

  # ESP 2010 (2 equal-SD correlated sources): SD inflation = sqrt(1.5).
  # ESP 2011 (2 correlated + 1 indep equal-SD): SD inflation = sqrt(3 * 1.5 / 3.5) = sqrt(9 / 7).
  # FRA 2010 (uncorrelated overlap): SD inflation = 1.0.
  c_esp10 <- diag$cells[
    diag$cells$polity_code == "ESP-1978-2025" & diag$cells$year == 2010L,
  ]
  c_esp11 <- diag$cells[
    diag$cells$polity_code == "ESP-1978-2025" & diag$cells$year == 2011L,
  ]
  c_fra10 <- diag$cells[
    diag$cells$polity_code == "FRA-1958-2025" & diag$cells$year == 2010L,
  ]
  testthat::expect_true(c_esp10$has_correlation)
  testthat::expect_true(c_esp11$has_correlation)
  testthat::expect_false(c_fra10$has_correlation)
  testthat::expect_equal(
    c_esp10$sd_inflation_corr_vs_indep,
    sqrt(1.5),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    c_esp11$sd_inflation_corr_vs_indep,
    sqrt(9 / 7),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    c_fra10$sd_inflation_corr_vs_indep,
    1,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    s_corr$max_sd_inflation,
    sqrt(1.5),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    s_corr$median_sd_inflation_corr,
    stats::median(c(sqrt(1.5), sqrt(9 / 7))),
    tolerance = 1e-12
  )
  testthat::expect_gt(s_corr$max_rel_shift_vs_indep, 0)
  testthat::expect_gt(s_indep$max_rel_shift_vs_priority, 0)

  # Sensitivity sweep over rho in {0, 0.5, 0.8} shows monotonic SD inflation.
  infl_vals <- purrr::map_dbl(c(0, 0.5, 0.8), function(r) {
    d <- whep::diagnose_precision_pooling(
      panel,
      value_col = value,
      source_col = source,
      priority = prio,
      .by = "polity_code",
      source_correlation = whep::default_source_correlations(rho = r)
    )
    d$summary$max_sd_inflation[d$summary$regime == "precision_corr"]
  })
  testthat::expect_equal(
    infl_vals,
    c(1, sqrt(1.5), sqrt(1.8)),
    tolerance = 1e-12
  )

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      diag$summary,
      columns = c(
        "regime",
        "n_cells",
        "n_overlap_cells",
        "n_correlated_cells",
        "median_rel_shift_vs_priority",
        "max_rel_shift_vs_priority",
        "median_rel_shift_vs_indep",
        "max_rel_shift_vs_indep",
        "median_sd_inflation",
        "max_sd_inflation",
        "median_sd_inflation_corr",
        "max_sd_inflation_corr"
      )
    )
    pointblank::expect_col_vals_in_set(
      diag$summary,
      columns = "regime",
      set = c("priority", "precision_indep", "precision_corr")
    )
    pointblank::expect_col_vals_not_null(
      diag$cells,
      columns = c(
        "polity_code",
        "year",
        "n_sources",
        "is_overlap",
        "has_correlation"
      )
    )
  }
})

testthat::test_that("diagnose_precision_pooling handles empty, single-source, custom cols, and ... forwarding", {
  prio <- j4_fbs_priority()

  # Empty panel returns 3-row zero-count summary and 0-row cells cleanly.
  empty_panel <- j4_fbs_fixture()[0L, ]
  d_empty <- whep::diagnose_precision_pooling(
    empty_panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code"
  )
  testthat::expect_equal(nrow(d_empty$summary), 3L)
  testthat::expect_equal(d_empty$summary$n_cells, c(0L, 0L, 0L))
  testthat::expect_equal(d_empty$summary$n_overlap_cells, c(0L, 0L, 0L))
  testthat::expect_true(all(is.na(d_empty$summary$max_sd_inflation)))
  testthat::expect_equal(nrow(d_empty$cells), 0L)

  # Single-source-only panel has 0 overlap cells and emits no warnings.
  sole <- tibble::tribble(
    ~yr,   ~src,              ~val,
    2010L, "FAOSTAT_FBS_New", 100,
    2011L, "FAOSTAT_prod",    110
  )
  testthat::expect_no_warning(
    d_sole <- whep::diagnose_precision_pooling(
      sole,
      value_col = val,
      source_col = src,
      priority = prio,
      .by = NULL,
      time_col = yr
    )
  )
  testthat::expect_equal(d_sole$summary$n_cells, c(2L, 2L, 2L))
  testthat::expect_equal(d_sole$summary$n_overlap_cells, c(0L, 0L, 0L))
  testthat::expect_true(all(is.na(d_sole$summary$median_rel_shift_vs_priority)))

  # Forwarding ... (measure demotion + custom reliability + conflict_z).
  mb <- tibble::tibble(source = "FAOSTAT_FBS_Old_rebased")
  d_fwd <- whep::diagnose_precision_pooling(
    j4_fbs_fixture(),
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    measure = list(basis = mb, exempt = ~ polity_code == "FRA-1958-2025"),
    conflict_z = 2,
    source_correlation = whep::default_source_correlations(rho = 0.5)
  )
  # Measure demotion removes FAOSTAT_FBS_Old_rebased on ESP overlap cells,
  # leaving zero correlated cells on ESP.
  testthat::expect_equal(d_fwd$summary$n_correlated_cells, c(0L, 0L, 0L))
})

testthat::test_that("diagnose_precision_pooling validates arguments and aborts with typed errors", {
  panel <- j4_fbs_fixture()
  prio <- j4_fbs_priority()

  testthat::expect_error(
    whep::diagnose_precision_pooling("not_a_df", priority = prio),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(panel, priority = NULL),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(
      panel,
      priority = prio,
      .by = "polity_code",
      mode = "precision"
    ),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(
      panel,
      priority = prio,
      .by = "polity_code",
      include_uncertainty = FALSE
    ),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(
      panel,
      priority = prio,
      .by = "polity_code",
      verbose = TRUE
    ),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(
      panel,
      value_col = value,
      source_col = source,
      priority = prio,
      .by = "polity_code",
      time_col = year,
      123
    ),
    class = "whep_j4_diagnostic_error"
  )
  # Priority mode with include_uncertainty = TRUE reflects correlation in conflict_flag.
  borderline <- tibble::tribble(
    ~year, ~polity_code,    ~source,                   ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_New",         "A",       100,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_Old_rebased", "A",       110
  )
  # At rho = 0: z = log(1.1) / (0.03 * sqrt(2)) = 2.246 < 3 (no conflict).
  # At rho = 0.8: z = log(1.1) / (0.03 * sqrt(0.4)) = 5.023 > 3 (conflict).
  prio_r0 <- whep::consolidate_sources(
    borderline,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    mode = "priority",
    include_uncertainty = TRUE,
    source_correlation = NULL,
    verbose = FALSE
  )
  prio_r8 <- whep::consolidate_sources(
    borderline,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    mode = "priority",
    include_uncertainty = TRUE,
    source_correlation = whep::default_source_correlations(rho = 0.8),
    verbose = FALSE
  )
  testthat::expect_identical(prio_r8$value, prio_r0$value)
  testthat::expect_identical(prio_r8$value_sd_log, prio_r0$value_sd_log)
  testthat::expect_false(prio_r0$conflict_flag)
  testthat::expect_true(prio_r8$conflict_flag)
  testthat::expect_error(
    whep::diagnose_precision_pooling(
      panel,
      priority = prio,
      .by = "polity_code",
      source_correlation = tibble::tribble(
        ~source_a, ~source_b, ~rho,
        "A",       "B",       0.9,
        "B",       "C",       0.9
      )
    ),
    class = "whep_source_correlation_npd_error"
  )
})

testthat::test_that("diagnose_precision_pooling preserves restricted provenance and deduplicated corr matches exact kernel", {
  panel <- j4_fbs_fixture()
  panel_r <- panel
  panel_r$data_access <- "restricted"
  panel_r <- whep::whep_carry_access(panel_r)
  panel_r$data_access <- NULL

  res <- whep::diagnose_precision_pooling(
    panel_r,
    value_col = value,
    source_col = source,
    priority = j4_fbs_priority(),
    .by = "polity_code"
  )
  testthat::expect_identical(whep::whep_data_access(res$summary), "restricted")
  testthat::expect_identical(whep::whep_data_access(res$cells), "restricted")
  testthat::expect_null(attr(res$summary, ".internal.selfref"))
  testthat::expect_null(attr(res$cells, ".internal.selfref"))

  # Duplicate source names in a cell keep zero self-pair off-diagonal
  cs <- whep:::.cj4_parse_source_corr(whep::default_source_correlations())
  cm <- whep:::.cj4_build_cell_corr(
    c("FAOSTAT_FBS_New", "FAOSTAT_FBS_New", "FAOSTAT_FBS_Old_rebased"),
    cs
  )
  testthat::expect_identical(cm[[1L, 2L]], 0)
  testthat::expect_identical(cm[[1L, 3L]], 0.5)
  testthat::expect_identical(cm[[2L, 3L]], 0.5)
})

testthat::test_that("default_source_correlations eigenvalue bounds and 4-/5-source GLS match exact algebra", {
  # Exact minimum eigenvalue of 5x5 hierarchical FBS block: 1 - 0.8 = 0.20
  spec_def <- whep:::.cj4_parse_source_corr(whep::default_source_correlations())
  eigs_def <- eigen(spec_def$corr_mat, symmetric = TRUE, only.values = TRUE)
  testthat::expect_identical(length(spec_def$nodes), 5L)
  testthat::expect_equal(min(eigs_def$values), 0.20, tolerance = 1e-12)

  # Integer scalar rho = 0L accepted; uniform rho has min_eig == 1 - rho
  zero_int <- whep::default_source_correlations(rho = 0L)
  testthat::expect_true(all(zero_int$rho == 0))
  for (r in c(0.25, 0.5, 0.8, 0.99)) {
    sp <- whep:::.cj4_parse_source_corr(
      whep::default_source_correlations(rho = r)
    )
    ev <- eigen(sp$corr_mat, symmetric = TRUE, only.values = TRUE)$values
    testthat::expect_equal(min(ev), 1 - r, tolerance = 1e-12)
  }

  # 4-source and 5-source cells exercise k = 4 and k = 5 paths in
  # .cj4_fast_median() and .cj4_max_pairwise_z_corr() on log and linear scales.
  fbs_5 <- tibble::tribble(
    ~polity_code,    ~year, ~source,                   ~sd,  ~value,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_New",         0.04, 100,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_New_rebased", 0.06, 103,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_Old",         0.10, 109,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_Old_scaled",  0.12, 111,
    "ESP-1978-2025", 2010L, "FAOSTAT_FBS_Old_rebased", 0.14, 115
  )

  for (k_n in c(4L, 5L)) {
    sub <- fbs_5[seq_len(k_n), ]
    res_log <- whep::pool_sources_precision(
      sub,
      value,
      source,
      .by = "polity_code",
      options = list(sd_col = "sd", scale = "log"),
      source_correlation = whep::default_source_correlations()
    )
    res_lin <- whep::pool_sources_precision(
      sub,
      value,
      source,
      .by = "polity_code",
      options = list(sd_col = "sd", scale = "linear"),
      source_correlation = whep::default_source_correlations()
    )

    # Exact closed-form GLS reference via solve(Sigma)
    r_mat <- whep:::.cj4_build_cell_corr(sub$source, spec_def)
    sigma <- diag(sub$sd) %*% r_mat %*% diag(sub$sd)
    ones <- rep(1, k_n)
    inv_one <- solve(sigma, ones)
    w_ref <- inv_one / sum(inv_one)
    sd_ref <- 1 / sqrt(sum(inv_one))
    testthat::expect_equal(sum(w_ref), 1, tolerance = 1e-14)

    y_log <- log(sub$value)
    testthat::expect_equal(
      res_log$value,
      exp(sum(w_ref * y_log)),
      tolerance = 1e-12
    )
    testthat::expect_equal(res_log$sd_log, sd_ref, tolerance = 1e-12)
    testthat::expect_equal(
      res_lin$value,
      sum(w_ref * sub$value),
      tolerance = 1e-12
    )
    testthat::expect_equal(res_lin$sd, sd_ref, tolerance = 1e-12)

    # Exact pairwise max_z reference across all k*(k-1)/2 pairs
    ut <- which(upper.tri(r_mat), arr.ind = TRUE)
    si <- sub$sd[ut[, 1L]]
    sj <- sub$sd[ut[, 2L]]
    rij <- r_mat[ut]
    vd <- si^2 + sj^2 - 2 * rij * si * sj
    z_log_ref <- max(abs(y_log[ut[, 1L]] - y_log[ut[, 2L]]) / sqrt(vd))
    z_lin_ref <- max(abs(sub$value[ut[, 1L]] - sub$value[ut[, 2L]]) / sqrt(vd))
    testthat::expect_equal(res_log$max_z, z_log_ref, tolerance = 1e-12)
    testthat::expect_equal(res_lin$max_z, z_lin_ref, tolerance = 1e-12)
  }

  # Scale invariance: multiplying all SDs by c scales sd_log by c, preserves value
  fbs_5_s <- dplyr::mutate(fbs_5, sd = .data$sd * 3.5)
  p_base <- whep::pool_sources_precision(
    fbs_5,
    value,
    source,
    .by = "polity_code",
    options = list(sd_col = "sd", scale = "log"),
    source_correlation = whep::default_source_correlations()
  )
  p_scaled <- whep::pool_sources_precision(
    fbs_5_s,
    value,
    source,
    .by = "polity_code",
    options = list(sd_col = "sd", scale = "log"),
    source_correlation = whep::default_source_correlations()
  )
  testthat::expect_equal(p_scaled$value, p_base$value, tolerance = 1e-12)
  testthat::expect_equal(
    p_scaled$sd_log,
    p_base$sd_log * 3.5,
    tolerance = 1e-12
  )

  # Identical values across all 5 correlated sources give exact value & 0 shifts
  fbs_eq <- dplyr::mutate(fbs_5, value = 250, fao_flag = "A")
  prio_5 <- stats::setNames(seq_len(5L), fbs_5$source)
  d_eq <- whep::diagnose_precision_pooling(
    fbs_eq,
    value_col = value,
    source_col = source,
    priority = prio_5,
    .by = "polity_code"
  )
  testthat::expect_equal(d_eq$cells$value_priority, 250, tolerance = 1e-12)
  testthat::expect_equal(d_eq$cells$value_indep, 250, tolerance = 1e-12)
  testthat::expect_equal(d_eq$cells$value_corr, 250, tolerance = 1e-12)
  testthat::expect_equal(d_eq$cells$rel_shift_corr_vs_prio, 0)
  testthat::expect_equal(d_eq$cells$rel_shift_corr_vs_indep, 0)
  testthat::expect_false(d_eq$cells$conflict_corr)
  testthat::expect_gt(d_eq$cells$sd_inflation_corr_vs_indep, 1)
})

testthat::test_that("j4 helpers and diagnose_precision_pooling handle zero, NA, NaN, mixed-rho, and fallback paths", {
  prio <- j4_fbs_priority()

  # All-zero cell (rel_shift == 0, sd_inflation == 1) + mixed-zero cell (ref == 0 -> NA shift)
  zeros_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~source,                   ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_New",         "A",       0,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_Old_rebased", "A",       0,
    2011L, "ESP-1978-2025", "FAOSTAT_FBS_New",         "A",       0,
    2011L, "ESP-1978-2025", "FAOSTAT_FBS_Old_rebased", "E",       100
  )
  testthat::expect_no_warning(
    d_z <- whep::diagnose_precision_pooling(
      zeros_tbl,
      value_col = value,
      source_col = source,
      priority = prio,
      .by = "polity_code"
    )
  )
  c10 <- dplyr::filter(d_z$cells, .data$year == 2010L)
  c11 <- dplyr::filter(d_z$cells, .data$year == 2011L)
  testthat::expect_equal(c10$rel_shift_indep_vs_prio, 0)
  testthat::expect_equal(c10$rel_shift_corr_vs_indep, 0)
  testthat::expect_equal(c10$sd_inflation_corr_vs_indep, 1)
  testthat::expect_true(is.na(c11$rel_shift_indep_vs_prio))

  # All-NA overlap cells produce NA summary metrics with zero warnings
  na_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~source,                   ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_New",         "A",       NA_real_,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_Old_rebased", "E",       NA_real_
  )
  testthat::expect_no_warning(
    d_na <- whep::diagnose_precision_pooling(
      na_tbl,
      value_col = value,
      source_col = source,
      priority = prio,
      .by = "polity_code"
    )
  )
  testthat::expect_true(all(is.na(d_na$summary$median_rel_shift_vs_priority)))
  testthat::expect_true(all(is.na(d_na$summary$max_sd_inflation)))

  # Correlated source with NA value alongside independent source -> has_correlation FALSE
  na_corr <- tibble::tribble(
    ~year, ~polity_code,    ~source,                   ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_New",         "A",       100,
    2010L, "ESP-1978-2025", "FAOSTAT_FBS_Old_rebased", "A",       NA_real_,
    2010L, "ESP-1978-2025", "FAOSTAT_prod",            "A",       105
  )
  d_nc <- whep::diagnose_precision_pooling(
    na_corr,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code"
  )
  testthat::expect_false(d_nc$cells$has_correlation)
  testthat::expect_equal(d_nc$cells$sd_inflation_corr_vs_indep, 1)

  # NaN value is treated as missing; drop_at and multi-column .by forward cleanly
  multi_by <- tibble::tribble(
    ~year, ~polity_code,    ~item,   ~source,                   ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "wheat", "FAOSTAT_FBS_New",         "A",       100,
    2010L, "ESP-1978-2025", "wheat", "FAOSTAT_FBS_Old_rebased", "A",       106,
    2010L, "ESP-1978-2025", "maize", "FAOSTAT_FBS_New",         "A",       NaN,
    2010L, "ESP-1978-2025", "maize", "FAOSTAT_FBS_Old_rebased", "A",       80
  )
  d_mb <- whep::diagnose_precision_pooling(
    multi_by,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = c("polity_code", "item"),
    drop_at = list(FAOSTAT_FBS_Old_rebased = 2010L)
  )
  testthat::expect_identical(nrow(d_mb$cells), 2L)
  maize_row <- dplyr::filter(d_mb$cells, .data$item == "maize")
  testthat::expect_identical(maize_row$n_sources, 1L)
  testthat::expect_equal(maize_row$value_corr, 80)

  # Mixed rho = 0 and rho > 0 pairs, 0-row data.table, and 0-length col-list specs
  mix_corr <- tibble::tribble(
    ~source_a,                 ~source_b,         ~rho,
    "FAOSTAT_FBS_Old_rebased", "FAOSTAT_FBS_New", 0.5,
    "FAOSTAT_prod",            "FAOSTAT_FBS_New", 0.0
  )
  sp_mix <- whep:::.cj4_parse_source_corr(mix_corr)
  testthat::expect_identical(
    sp_mix$nodes,
    c("FAOSTAT_FBS_New", "FAOSTAT_FBS_Old_rebased")
  )
  testthat::expect_null(whep:::.cj4_parse_source_corr(
    data.table::data.table(
      source_a = character(0),
      source_b = character(0),
      rho = numeric(0)
    )
  ))
  testthat::expect_null(whep:::.cj4_parse_source_corr(list(
    source_a = character(0),
    source_b = character(0),
    rho = numeric(0)
  )))

  # .cj4_build_cell_corr() fallback path (corr_mat = NULL) matches fast path
  sp_slow <- list(
    pair_rho = sp_mix$pair_rho,
    sources = sp_mix$sources,
    has_nonzero = TRUE,
    nodes = NULL,
    corr_mat = NULL
  )
  src_3 <- c("FAOSTAT_FBS_New", "FAOSTAT_FBS_Old_rebased", "FAOSTAT_prod")
  testthat::expect_equal(
    whep:::.cj4_build_cell_corr(src_3, sp_slow),
    whep:::.cj4_build_cell_corr(src_3, sp_mix),
    tolerance = 1e-14
  )
  testthat::expect_null(whep:::.cj4_build_cell_corr("FAOSTAT_FBS_New", sp_slow))
  testthat::expect_null(whep:::.cj4_build_cell_corr(
    c("FAOSTAT_FBS_New", NA_character_),
    sp_slow
  ))
  testthat::expect_null(whep:::.cj4_build_cell_corr(
    c("FAOSTAT_FBS_New", "FAOSTAT_FBS_New"),
    sp_slow
  ))

  # .cj4_solve_gls() aborts cleanly on zero / Inf SD; k = 1 max_z returns NA
  r2 <- matrix(c(1, 0.5, 0.5, 1), nrow = 2L)
  testthat::expect_error(
    whep:::.cj4_solve_gls(c(1, 2), c(0, 0.1), r2, c("A", "B")),
    class = "whep_source_correlation_npd_error"
  )
  testthat::expect_error(
    whep:::.cj4_solve_gls(c(1, 2), c(Inf, 0.1), r2, c("A", "B")),
    class = "whep_source_correlation_npd_error"
  )
  testthat::expect_true(is.na(
    whep:::.cj4_max_pairwise_z_corr(1, 0.1, matrix(1, 1L, 1L))
  ))
})

testthat::test_that("diagnose_precision_pooling supports data.table, restricted data_access, and mocked dispatch", {
  panel <- j4_fbs_fixture()
  prio <- j4_fbs_priority()

  d_tbl <- whep::diagnose_precision_pooling(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code"
  )
  d_dt <- whep::diagnose_precision_pooling(
    data.table::as.data.table(panel),
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code"
  )
  testthat::expect_identical(d_dt$summary, d_tbl$summary)
  testthat::expect_identical(d_dt$cells, d_tbl$cells)
  testthat::expect_null(attr(d_dt$summary, ".internal.selfref"))
  testthat::expect_null(attr(d_dt$cells, ".internal.selfref"))

  # Restricted provenance via data_access column on non-empty and 0-row panels
  panel_da <- dplyr::mutate(panel, data_access = "restricted")
  d_da <- whep::diagnose_precision_pooling(
    panel_da,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code"
  )
  testthat::expect_identical(whep::whep_data_access(d_da$summary), "restricted")
  testthat::expect_identical(whep::whep_data_access(d_da$cells), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(d_da$summary),
    class = "whep_restricted_publish"
  )

  panel_r_empty <- whep::whep_carry_access(panel_da)[0L, ]
  d_da_empty <- whep::diagnose_precision_pooling(
    panel_r_empty,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code"
  )
  testthat::expect_identical(
    whep::whep_data_access(d_da_empty$summary),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(d_da_empty$cells),
    "restricted"
  )

  # Mock consolidate_sources() to verify exact 3-regime dispatch and reordered
  # key alignment via .cj4_diag_match_keys() fallback.
  calls <- new.env(parent = emptyenv())
  calls$log <- list()
  testthat::local_mocked_bindings(
    consolidate_sources = function(
      data,
      value_col,
      source_col,
      priority,
      .by,
      time_col,
      verbose,
      mode,
      include_uncertainty,
      source_correlation,
      ...
    ) {
      calls$log[[length(calls$log) + 1L]] <- list(
        mode = mode,
        verbose = verbose,
        inc_unc = include_uncertainty,
        has_corr = !is.null(source_correlation)
      )
      out <- tibble::tribble(
        ~polity_code,    ~year, ~source,                                  ~n_sources, ~value, ~value_sd_log, ~conflict_flag,
        "ESP-1978-2025", 2010L, "FAOSTAT_FBS_New,FAOSTAT_FBS_Old_rebased", 2L,        100,    0.05,          FALSE,
        "FRA-1958-2025", 2010L, "FAOSTAT_FBS_New",                         1L,        200,    0.03,          FALSE
      )
      if (identical(mode, "priority")) {
        out$value <- c(102, 200)
        out$value_sd_log <- c(0.06, 0.03)
        out <- out[c(2L, 1L), ]
      } else if (!is.null(source_correlation)) {
        out$value <- c(101, 200)
        out$value_sd_log <- c(0.07, 0.03)
        out <- out[c(2L, 1L), ]
      }
      out
    },
    .package = "whep"
  )

  d_mock <- whep::diagnose_precision_pooling(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code"
  )
  testthat::expect_identical(length(calls$log), 3L)
  testthat::expect_identical(calls$log[[1L]]$mode, "priority")
  testthat::expect_false(calls$log[[1L]]$has_corr)
  testthat::expect_identical(calls$log[[2L]]$mode, "precision")
  testthat::expect_false(calls$log[[2L]]$has_corr)
  testthat::expect_identical(calls$log[[3L]]$mode, "precision")
  testthat::expect_true(calls$log[[3L]]$has_corr)
  testthat::expect_true(all(vapply(calls$log, \(x) x$inc_unc, logical(1L))))
  testthat::expect_true(all(vapply(calls$log, \(x) !x$verbose, logical(1L))))

  # Reordered priority & corr outputs still align on (polity_code, year)
  esp_m <- dplyr::filter(d_mock$cells, .data$polity_code == "ESP-1978-2025")
  fra_m <- dplyr::filter(d_mock$cells, .data$polity_code == "FRA-1958-2025")
  testthat::expect_equal(esp_m$value_priority, 102)
  testthat::expect_equal(esp_m$value_indep, 100)
  testthat::expect_equal(esp_m$value_corr, 101)
  testthat::expect_equal(esp_m$sd_inflation_corr_vs_indep, 0.07 / 0.05)
  testthat::expect_equal(fra_m$value_priority, 200)
  testthat::expect_equal(fra_m$value_corr, 200)
})

testthat::test_that("diagnose_precision_pooling carries restricted access from source_correlation (J1)", {
  panel <- j4_fbs_fixture()
  prio <- j4_fbs_priority()

  corr_col <- dplyr::mutate(
    whep::default_source_correlations(),
    data_access = "restricted"
  )
  d_col <- whep::diagnose_precision_pooling(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    source_correlation = corr_col
  )
  testthat::expect_identical(
    whep::whep_data_access(d_col$summary),
    "restricted"
  )
  testthat::expect_identical(whep::whep_data_access(d_col$cells), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(d_col$summary),
    class = "whep_restricted_publish"
  )
  testthat::expect_error(
    whep::whep_assert_publishable(d_col$cells),
    class = "whep_restricted_publish"
  )

  # Attribute-only restricted mark on source_correlation, including 0-row panel
  corr_attr <- whep::whep_carry_access(
    whep::default_source_correlations(),
    tibble::tibble(data_access = "restricted")
  )
  d_empty <- whep::diagnose_precision_pooling(
    panel[0L, ],
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity_code",
    source_correlation = corr_attr
  )
  testthat::expect_identical(
    whep::whep_data_access(d_empty$summary),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(d_empty$cells),
    "restricted"
  )
})

testthat::test_that(".cj4_combine_log_corr handles all-non-positive values without warnings (J2)", {
  sp <- whep:::.cj4_parse_source_corr(
    tibble::tibble(source_a = "A", source_b = "B", rho = 0.5)
  )

  # Negative + zero: pos_scale falls back to max(abs(v)) = 10, equal sd_lin = 1
  res_nz <- testthat::expect_no_warning(
    whep:::.cj4_combine_log_corr(
      v = c(-10, 0),
      s = c(0.1, 0.1),
      src = c("A", "B"),
      conflict_z = 3,
      corr_spec = sp
    )
  )
  testthat::expect_true(is.finite(res_nz$value))
  testthat::expect_true(is.finite(res_nz$sd_out))
  testthat::expect_equal(res_nz$value, -5, tolerance = 1e-12)
  testthat::expect_equal(
    res_nz$sd_out,
    (1 * sqrt((1 + 0.5) / 2)) / 5,
    tolerance = 1e-12
  )

  # All negative values
  res_neg <- testthat::expect_no_warning(
    whep:::.cj4_combine_log_corr(
      v = c(-10, -4),
      s = c(0.1, 0.1),
      src = c("A", "B"),
      conflict_z = 3,
      corr_spec = sp
    )
  )
  testthat::expect_true(is.finite(res_neg$value))
  testthat::expect_equal(res_neg$value, -7, tolerance = 1e-12)
})

testthat::test_that("diagnose_precision_pooling classifies correlated cells with commas in source names (J3)", {
  # True positive: correlated source names contain commas
  panel_comma <- tibble::tribble(
    ~year, ~polity_code,    ~source, ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "A,1",   "A",       100,
    2010L, "ESP-1978-2025", "B,2",   "A",       106,
    2011L, "ESP-1978-2025", "A,1",   "A",       100,
    2011L, "ESP-1978-2025", "B,2",   "A",       NA_real_,
    2011L, "ESP-1978-2025", "C",     "A",       105
  )
  corr_comma <- tibble::tibble(source_a = "A,1", source_b = "B,2", rho = 0.6)
  prio_comma <- c("A,1" = 1L, "B,2" = 2L, C = 3L)

  d_comma <- whep::diagnose_precision_pooling(
    panel_comma,
    value_col = value,
    source_col = source,
    priority = prio_comma,
    .by = "polity_code",
    source_correlation = corr_comma
  )
  c2010 <- dplyr::filter(d_comma$cells, .data$year == 2010L)
  c2011 <- dplyr::filter(d_comma$cells, .data$year == 2011L)
  testthat::expect_true(c2010$has_correlation)
  testthat::expect_false(c2011$has_correlation)
  testthat::expect_identical(
    d_comma$summary$n_correlated_cells[
      d_comma$summary$regime == "precision_corr"
    ],
    1L
  )

  # False positive guard: source "A,B" + "C" must NOT match ("A", "B") pair
  panel_fp <- tibble::tribble(
    ~year, ~polity_code,    ~source, ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "A,B",   "A",       100,
    2010L, "ESP-1978-2025", "C",     "A",       104
  )
  corr_ab <- tibble::tibble(source_a = "A", source_b = "B", rho = 0.6)
  d_fp <- whep::diagnose_precision_pooling(
    panel_fp,
    value_col = value,
    source_col = source,
    priority = c("A,B" = 1L, C = 2L),
    .by = "polity_code",
    source_correlation = corr_ab
  )
  testthat::expect_false(d_fp$cells$has_correlation)
  testthat::expect_identical(
    d_fp$summary$n_correlated_cells[d_fp$summary$regime == "precision_corr"],
    0L
  )

  # Hard-dropped (drop_at) and measure-demoted sources do not count as correlated
  panel_drop <- tibble::tribble(
    ~year, ~polity_code,    ~source, ~fao_flag, ~value,
    2010L, "ESP-1978-2025", "A,1",   "A",       100,
    2010L, "ESP-1978-2025", "C",     "A",       104,
    2010L, "ESP-1978-2025", "B,2",   "A",       108
  )
  d_drop <- whep::diagnose_precision_pooling(
    panel_drop,
    value_col = value,
    source_col = source,
    priority = c("A,1" = 1L, C = 2L, "B,2" = 100L),
    .by = "polity_code",
    source_correlation = corr_comma
  )
  testthat::expect_false(d_drop$cells$has_correlation)

  d_dem <- whep::diagnose_precision_pooling(
    panel_drop,
    value_col = value,
    source_col = source,
    priority = prio_comma,
    .by = "polity_code",
    measure = list(basis = tibble::tibble(source = "B,2")),
    source_correlation = corr_comma
  )
  testthat::expect_false(d_dem$cells$has_correlation)
})
