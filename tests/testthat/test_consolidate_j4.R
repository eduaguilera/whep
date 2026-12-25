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
