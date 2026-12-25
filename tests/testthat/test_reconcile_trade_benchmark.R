.rtb_test_trade_fixture <- function() {
  tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~fao_flag,
    2019L, 2511L, "ESP-1978-2025", "FRA-1958-2025", "export", 100, "A",
    2019L, 2511L, "FRA-1958-2025", "ESP-1978-2025", "import", 104, "A",
    2019L, 2511L, "DEU-1990-2025", "ITA-1946-2025", "export", 250, "A",
    2019L, 2511L, "ITA-1946-2025", "DEU-1990-2025", "import", 242, "A",
    2019L, 2511L, "FRA-1958-2025", "DEU-1990-2025", "export", 180, "A",
    2019L, 2511L, "DEU-1990-2025", "FRA-1958-2025", "import", 174, "A",
    2019L, 2511L, "ITA-1946-2025", "ESP-1978-2025", "export",  90, "A",
    2019L, 2511L, "ESP-1978-2025", "ITA-1946-2025", "import",  93, "A",
    2019L, 2511L, "ESP-1978-2025", "UNSPECIFIED",   "export",  80, "A",
    2019L, 2511L, "DEU-1990-2025", "UNSPECIFIED",   "import",  35, "E",
    2020L, 2514L, "USA-1959-2025", "JPN-1952-2025", "export", 400, "A",
    2020L, 2514L, "JPN-1952-2025", "USA-1959-2025", "import", 412, "A",
    2020L, 2514L, "BRA-1960-2025", "CHN-1949-2025", "export", 600, "A",
    2020L, 2514L, "CHN-1949-2025", "BRA-1960-2025", "import", 588, "A",
    2020L, 2514L, "ARG-1861-2025", "ESP-1978-2025", "export", 320, "A",
    2020L, 2514L, "ESP-1978-2025", "ARG-1861-2025", "import", 310, "A",
    2020L, 2514L, "UKR-1991-2025", "EGY-1953-2025", "export", 220, "A",
    2020L, 2514L, "EGY-1953-2025", "UKR-1991-2025", "import", 226, "A",
    2020L, 2514L, "USA-1959-2025", "UNSPECIFIED",   "export",  50, "A",
    2020L, 2514L, "CHN-1949-2025", "UNSPECIFIED",   "import", 110, "E"
  )
}

testthat::test_that("deterministic masking is reproducible, order-invariant, and preserves RNG", {
  df <- .rtb_test_trade_fixture()
  df_rev <- df[rev(seq_len(nrow(df))), , drop = FALSE]

  set.seed(999L)
  seed_before <- .Random.seed
  res1 <- benchmark_trade_mirror(df, holdout_frac = 0.5, seed = 42L)
  seed_after <- .Random.seed

  testthat::expect_identical(seed_after, seed_before)

  res2 <- benchmark_trade_mirror(df, holdout_frac = 0.5, seed = 42L)
  res_rev <- benchmark_trade_mirror(df_rev, holdout_frac = 0.5, seed = 42L)
  res_other <- benchmark_trade_mirror(df, holdout_frac = 0.5, seed = 7L)

  testthat::expect_s3_class(res1, "whep_trade_mirror_benchmark")
  testthat::expect_identical(res1, res2)
  testthat::expect_identical(res1, res_rev)
  testthat::expect_false(identical(res1$pair_scores, res_other$pair_scores))

  # Stratified holdout at 0.5 across two 4-pair blocks picks exactly 2 per block.
  mask_items <- res1$by_item[
    res1$by_item$regime == "single_side_mask" &
      res1$by_item$method == "mirror_reconciled",
  ]
  testthat::expect_equal(mask_items$n_pairs, c(2L, 2L))
})

testthat::test_that("single_side_mask mirror recovery beats raw_zero and raw_missing", {
  df <- .rtb_test_trade_fixture()
  bench <- benchmark_trade_mirror(
    df,
    holdout_frac = 0.5,
    seed = 42L,
    closure = "soft",
    options = list(regimes = "single_side_mask")
  )

  sm <- bench$summary
  rec <- sm[sm$method == "mirror_reconciled", ]
  zro <- sm[sm$method == "raw_zero", ]
  mis <- sm[sm$method == "raw_missing", ]

  testthat::expect_equal(nrow(sm), 3L)
  testthat::expect_equal(rec$n_pairs, 4L)
  testthat::expect_equal(rec$n_recovered, 4L)
  testthat::expect_equal(rec$recovery_coverage, 1.0)
  testthat::expect_lt(rec$med_ale, 0.05)
  testthat::expect_lt(rec$mae, zro$mae * 0.1)
  testthat::expect_lt(rec$rmse, zro$rmse * 0.1)
  testthat::expect_lt(abs(rec$rel_bias), 0.05)

  testthat::expect_equal(zro$n_recovered, 0L)
  testthat::expect_equal(zro$recovery_coverage, 0.0)
  testthat::expect_true(is.infinite(zro$med_ale))
  testthat::expect_equal(zro$rel_bias, -1.0, tolerance = 1e-12)

  testthat::expect_equal(mis$n_recovered, 0L)
  testthat::expect_equal(mis$recovery_coverage, 0.0)
  testthat::expect_true(is.na(mis$med_ale))
  testthat::expect_true(is.na(mis$mae))
  testthat::expect_true(is.na(mis$rmse))
  testthat::expect_true(is.na(mis$rel_bias))

  # Verify exact CIF/FOB scaling on single-side recovery.
  cif_df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~fao_flag,
    2020L, 2511L, "ESP", "FRA", "export", 100, "A",
    2020L, 2511L, "FRA", "ESP", "import", 110, "A"
  )
  cif_bench <- benchmark_trade_mirror(
    cif_df,
    holdout_frac = 1.0,
    seed = 1L,
    cif_fob_ratio = 1.10,
    options = list(regimes = "single_side_mask", mask_side = "export")
  )
  rec_row <- cif_bench$pair_scores[
    cif_bench$pair_scores$method == "mirror_reconciled",
  ]
  testthat::expect_equal(rec_row$truth, 100, tolerance = 1e-12)
  testthat::expect_equal(rec_row$estimate, 100, tolerance = 1e-12)
  testthat::expect_equal(rec_row$abs_log_err, 0, tolerance = 1e-12)
  testthat::expect_equal(rec_row$mirror_status, "import_only")
})

testthat::test_that("noisy_reporter precision weighting beats unweighted_mean and raw_noisy", {
  n_pairs <- 24L
  exporters <- sprintf("EXP%02d", seq_len(n_pairs))
  importers <- sprintf("IMP%02d", seq_len(n_pairs))
  vals <- seq(100, 1250, length.out = n_pairs)

  df <- dplyr::bind_rows(
    tibble::tibble(
      year = rep(2020L, n_pairs),
      item_cbs_code = rep(2511L, n_pairs),
      polity_code = exporters,
      partner_polity_code = importers,
      element = rep("export", n_pairs),
      value = vals,
      fao_flag = rep("A", n_pairs)
    ),
    tibble::tibble(
      year = rep(2020L, n_pairs),
      item_cbs_code = rep(2511L, n_pairs),
      polity_code = importers,
      partner_polity_code = exporters,
      element = rep("import", n_pairs),
      value = vals,
      fao_flag = rep("A", n_pairs)
    )
  )

  bench_log <- benchmark_trade_mirror(
    df,
    holdout_frac = 1.0,
    seed = 42L,
    options = list(regimes = "noisy_reporter", noise_sd_log = 0.60)
  )

  sm <- bench_log$summary
  rec <- sm[sm$method == "mirror_reconciled", ]
  unw <- sm[sm$method == "unweighted_mean", ]
  raw <- sm[sm$method == "raw_noisy", ]

  testthat::expect_equal(nrow(sm), 3L)
  testthat::expect_equal(rec$recovery_coverage, 1.0)
  testthat::expect_lt(rec$med_ale, unw$med_ale * 0.1)
  testthat::expect_lt(unw$med_ale, raw$med_ale)
  testthat::expect_lt(rec$mae, unw$mae * 0.1)
  testthat::expect_lt(rec$rmse, unw$rmse * 0.1)
  testthat::expect_lt(rec$max_abs_world_gap, 1e-9)
  testthat::expect_gt(raw$max_abs_world_gap, 100)

  # Linear-scale reconciliation also beats unweighted_mean on noisy reporters.
  bench_lin <- benchmark_trade_mirror(
    df,
    holdout_frac = 1.0,
    seed = 42L,
    options = list(
      regimes = "noisy_reporter",
      noise_sd_log = 0.60,
      reconcile_options = list(scale = "linear")
    )
  )
  sm_lin <- bench_lin$summary
  rec_lin <- sm_lin[sm_lin$method == "mirror_reconciled", ]
  unw_lin <- sm_lin[sm_lin$method == "unweighted_mean", ]
  testthat::expect_lt(rec_lin$med_ale, unw_lin$med_ale * 0.1)
  testthat::expect_lt(rec_lin$rmse, unw_lin$rmse * 0.1)

  # Custom linear sd_col with cif_fob_ratio > 1 and single-sided rows works.
  df_sd <- df |>
    dplyr::mutate(
      value = ifelse(
        .data$element == "import",
        .data$value * 1.10,
        .data$value
      ),
      custom_sd = .data$value * 0.03,
      `..rtb_obs_sd` = 999
    ) |>
    dplyr::bind_rows(tibble::tibble(
      year = 2020L,
      item_cbs_code = 2511L,
      polity_code = "SOLO_E",
      partner_polity_code = "SOLO_I",
      element = "export",
      value = 500,
      fao_flag = "A",
      custom_sd = 15,
      `..rtb_obs_sd` = 999
    ))
  bench_sd <- benchmark_trade_mirror(
    df_sd,
    holdout_frac = 0.5,
    seed = 11L,
    cif_fob_ratio = 1.10,
    options = list(
      regimes = "noisy_reporter",
      mask_side = "import",
      noise_sd_log = 0.60,
      reconcile_options = list(scale = "linear", sd_col = "custom_sd")
    )
  )
  sm_sd <- bench_sd$summary
  rec_sd <- sm_sd[sm_sd$method == "mirror_reconciled", ]
  unw_sd <- sm_sd[sm_sd$method == "unweighted_mean", ]
  testthat::expect_true(all(bench_sd$pair_scores$element == "import"))
  testthat::expect_lt(rec_sd$med_ale, unw_sd$med_ale * 0.2)
  testthat::expect_lt(rec_sd$max_abs_world_gap, 1e-9)
  testthat::expect_equal(unw_sd$max_abs_world_gap, 500, tolerance = 1e-9)
})

testthat::test_that("seed = NULL, mask_side = 'export', and self-trade pairs work", {
  df <- dplyr::bind_rows(
    .rtb_test_trade_fixture(),
    tibble::tribble(
      ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
      ~element, ~value, ~fao_flag,
      2019L, 2511L, "ROW-1850-2025", "ROW-1850-2025", "export", 120, "A",
      2019L, 2511L, "ROW-1850-2025", "ROW-1850-2025", "import", 118, "A"
    )
  )
  res_null_seed <- withr::with_seed(
    123L,
    benchmark_trade_mirror(
      df,
      holdout_frac = 1.0,
      seed = NULL,
      options = list(regimes = "single_side_mask", mask_side = "export")
    )
  )
  testthat::expect_equal(res_null_seed$summary$n_pairs[[1L]], 9L)
  testthat::expect_true(all(res_null_seed$pair_scores$element == "export"))
  testthat::expect_true(
    "ROW-1850-2025" %in% res_null_seed$pair_scores$polity_code
  )
})

testthat::test_that("soft and exact closures reconcile world gaps distinctly", {
  df <- .rtb_test_trade_fixture()
  soft <- benchmark_trade_mirror(
    df,
    holdout_frac = 0.5,
    seed = 42L,
    closure = "soft"
  )
  exact <- benchmark_trade_mirror(
    df,
    holdout_frac = 0.5,
    seed = 42L,
    closure = "exact"
  )

  rec_soft <- soft$summary[
    soft$summary$regime == "single_side_mask" &
      soft$summary$method == "mirror_reconciled",
  ]
  raw_soft <- soft$summary[
    soft$summary$regime == "single_side_mask" &
      soft$summary$method == "raw_zero",
  ]
  rec_exact <- exact$summary[
    exact$summary$regime == "single_side_mask" &
      exact$summary$method == "mirror_reconciled",
  ]

  testthat::expect_equal(rec_soft$closure, "soft")
  testthat::expect_equal(rec_exact$closure, "exact")
  testthat::expect_lt(rec_exact$max_abs_world_gap, 1e-9)
  testthat::expect_gt(rec_soft$max_abs_world_gap, 0)
  testthat::expect_lt(rec_soft$max_abs_world_gap, raw_soft$max_abs_world_gap)

  # Exact closure eliminates world gap across every item and year block.
  exact_items <- exact$by_item[exact$by_item$method == "mirror_reconciled", ]
  exact_years <- exact$by_year[exact$by_year$method == "mirror_reconciled", ]
  testthat::expect_true(all(exact_items$max_abs_world_gap < 1e-9))
  testthat::expect_true(all(exact_years$max_abs_world_gap < 1e-9))

  # Bilateral pair scores are unaffected by soft vs exact unspecified closure.
  testthat::expect_equal(
    soft$pair_scores$estimate,
    exact$pair_scores$estimate,
    tolerance = 1e-12
  )
})

testthat::test_that("unit column, extra columns, and summary/by_item/by_year invariants hold", {
  df <- .rtb_test_trade_fixture() |>
    dplyr::mutate(
      unit = ifelse(.data$item_cbs_code == 2511L, "tonnes", "heads"),
      item_cbs = ifelse(.data$item_cbs_code == 2511L, "Wheat", "Maize"),
      country_share = 0.25
    )

  bench <- benchmark_trade_mirror(df, holdout_frac = 0.5, seed = 42L)

  testthat::expect_true("unit" %in% names(bench$by_item))
  testthat::expect_true("unit" %in% names(bench$pair_scores))
  testthat::expect_equal(sort(unique(bench$by_item$unit)), c("heads", "tonnes"))

  item_counts <- bench$by_item |>
    dplyr::summarise(
      n_pairs = sum(.data$n_pairs),
      n_recovered = sum(.data$n_recovered),
      .by = c("regime", "method")
    ) |>
    dplyr::arrange(.data$regime, .data$method)
  year_counts <- bench$by_year |>
    dplyr::summarise(
      n_pairs = sum(.data$n_pairs),
      n_recovered = sum(.data$n_recovered),
      .by = c("regime", "method")
    ) |>
    dplyr::arrange(.data$regime, .data$method)
  sm_ord <- dplyr::arrange(bench$summary, .data$regime, .data$method)

  testthat::expect_equal(item_counts$n_pairs, sm_ord$n_pairs)
  testthat::expect_equal(item_counts$n_recovered, sm_ord$n_recovered)
  testthat::expect_equal(year_counts$n_pairs, sm_ord$n_pairs)
  testthat::expect_equal(year_counts$n_recovered, sm_ord$n_recovered)

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(bench$summary, "med_ale")
  pointblank::expect_col_exists(bench$summary, "max_abs_world_gap")
  pointblank::expect_col_vals_in_set(
    bench$summary,
    "regime",
    c("single_side_mask", "noisy_reporter")
  )
  pointblank::expect_col_vals_between(
    bench$summary,
    "recovery_coverage",
    left = 0,
    right = 1
  )
  pointblank::expect_col_vals_not_null(bench$pair_scores, "truth")
})

testthat::test_that("empty and degenerate inputs return typed empty benchmark cleanly", {
  empty_df <- .rtb_test_trade_fixture()[0L, ]
  res_empty <- testthat::expect_no_warning(
    benchmark_trade_mirror(empty_df)
  )
  testthat::expect_s3_class(res_empty, "whep_trade_mirror_benchmark")
  testthat::expect_equal(nrow(res_empty$summary), 0L)
  testthat::expect_equal(nrow(res_empty$by_item), 0L)
  testthat::expect_equal(nrow(res_empty$by_year), 0L)
  testthat::expect_equal(nrow(res_empty$pair_scores), 0L)
  testthat::expect_false("unit" %in% names(res_empty$pair_scores))

  empty_unit <- dplyr::mutate(empty_df, unit = character(0))
  res_empty_u <- benchmark_trade_mirror(empty_unit)
  testthat::expect_true("unit" %in% names(res_empty_u$by_item))
  testthat::expect_true("unit" %in% names(res_empty_u$pair_scores))

  # Single-sided and unspecified-only data emits structured warning.
  single_only <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value,
    2020L, 2511L, "ESP", "FRA",         "export", 100,
    2020L, 2511L, "DEU", "ITA",         "import",  80,
    2020L, 2511L, "ESP", "UNSPECIFIED", "export",  40
  )
  res_single <- NULL
  testthat::expect_warning(
    res_single <- benchmark_trade_mirror(single_only),
    class = "whep_trade_benchmark_no_pairs"
  )
  testthat::expect_equal(nrow(res_single$summary), 0L)
  testthat::expect_equal(nrow(res_single$pair_scores), 0L)

  # Zero-valued dual pairs are also excluded from positive log-error benchmark.
  zero_pairs <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value,
    2020L, 2511L, "ESP", "FRA", "export", 0,
    2020L, 2511L, "FRA", "ESP", "import", 0
  )
  res_zero <- NULL
  testthat::expect_warning(
    res_zero <- benchmark_trade_mirror(zero_pairs),
    class = "whep_trade_benchmark_no_pairs"
  )
  testthat::expect_equal(nrow(res_zero$pair_scores), 0L)
})

testthat::test_that("benchmark_trade_mirror validates arguments and aborts loudly", {
  df <- .rtb_test_trade_fixture()

  testthat::expect_error(benchmark_trade_mirror(list(a = 1)), "data frame")
  testthat::expect_error(
    benchmark_trade_mirror(dplyr::select(df, -dplyr::all_of("polity_code"))),
    "polity_code"
  )
  legacy_df <- tibble::tibble(
    year = 2020L,
    item_cbs_code = 2511L,
    area_code = 203L,
    area_code_partner = 68L,
    element = "export",
    value = 100
  )
  testthat::expect_error(
    benchmark_trade_mirror(legacy_df),
    "partner_polity_code"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, holdout_frac = 0),
    "holdout_frac"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, holdout_frac = 1.2),
    "holdout_frac"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, holdout_frac = NA_real_),
    "holdout_frac"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, seed = 1.5),
    "seed"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, seed = "abc"),
    "seed"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, cif_fob_ratio = 0),
    "cif_fob_ratio"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, closure = "invalid"),
    "soft"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, options = "bad"),
    "named list"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, options = list(1L)),
    "named"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, options = list(bogus = 1)),
    "Unknown option"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, options = list(regimes = character(0))),
    "regimes"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, options = list(regimes = "bogus")),
    "single_side_mask"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, options = list(mask_side = "both")),
    "balanced"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, options = list(noise_sd_log = 0)),
    "noise_sd_log"
  )
  testthat::expect_error(
    benchmark_trade_mirror(df, options = list(reconcile_options = 1)),
    "reconcile_options"
  )
  testthat::expect_error(
    benchmark_trade_mirror(dplyr::bind_rows(df[1L, ], df[1L, ])),
    "duplicate"
  )
})

testthat::test_that("benchmark_trade_mirror preserves data.table immutability and provenance", {
  df <- .rtb_test_trade_fixture()
  dt <- data.table::as.data.table(df)
  res_dt <- benchmark_trade_mirror(dt, holdout_frac = 0.5, seed = 42L)
  snap_sum <- data.table::copy(res_dt$summary)
  snap_ps <- data.table::copy(res_dt$pair_scores)

  data.table::setorderv(dt, "value", order = -1L)
  testthat::expect_identical(res_dt$summary, snap_sum)
  testthat::expect_identical(res_dt$pair_scores, snap_ps)
  testthat::expect_null(attr(res_dt$summary, ".internal.selfref", exact = TRUE))
  testthat::expect_null(
    attr(res_dt$pair_scores, ".internal.selfref", exact = TRUE)
  )

  # Restricted provenance propagates onto all four benchmark result tables.
  df_res <- whep::whep_carry_access(
    dplyr::mutate(df, data_access = "restricted")
  )
  res_pub <- benchmark_trade_mirror(df, holdout_frac = 0.5, seed = 42L)
  res_priv <- benchmark_trade_mirror(df_res, holdout_frac = 0.5, seed = 42L)
  for (nm in c("summary", "by_item", "by_year", "pair_scores")) {
    testthat::expect_identical(
      whep::whep_data_access(res_priv[[nm]]),
      "restricted"
    )
    testthat::expect_identical(
      whep:::.strip_restricted_class(res_priv[[nm]]),
      res_pub[[nm]]
    )
  }

  # Empty restricted input also carries restricted provenance.
  res_empty <- benchmark_trade_mirror(
    df_res[0L, ],
    holdout_frac = 0.5,
    seed = 42L
  )
  for (nm in c("summary", "by_item", "by_year", "pair_scores")) {
    testthat::expect_identical(
      whep::whep_data_access(res_empty[[nm]]),
      "restricted"
    )
    testthat::expect_identical(nrow(res_empty[[nm]]), 0L)
  }

  # No-eligible-pairs warning path also propagates restricted provenance.
  single_res <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
      ~element, ~value, ~data_access,
      2020L, 2511L, "ESP", "FRA", "export", 100, "restricted"
    )
  )
  res_warn <- NULL
  testthat::expect_warning(
    res_warn <- benchmark_trade_mirror(single_res),
    class = "whep_trade_benchmark_no_pairs"
  )
  for (nm in c("summary", "by_item", "by_year", "pair_scores")) {
    testthat::expect_identical(
      whep::whep_data_access(res_warn[[nm]]),
      "restricted"
    )
    testthat::expect_identical(nrow(res_warn[[nm]]), 0L)
  }
})

testthat::test_that("summary, by_item, by_year, and pair_scores satisfy exact metric identities", {
  df <- .rtb_test_trade_fixture()
  bench <- whep::benchmark_trade_mirror(
    df,
    holdout_frac = 0.5,
    seed = 42L,
    closure = "soft"
  )

  ps <- bench$pair_scores
  fin_pos <- is.finite(ps$estimate) & ps$estimate > 0
  testthat::expect_identical(ps$recovered, fin_pos)
  testthat::expect_equal(ps$error, ps$estimate - ps$truth, tolerance = 1e-12)
  testthat::expect_equal(ps$abs_error, abs(ps$error), tolerance = 1e-12)
  testthat::expect_equal(
    ps$abs_log_err[fin_pos],
    abs(log(ps$estimate[fin_pos]) - log(ps$truth[fin_pos])),
    tolerance = 1e-12
  )
  zero_idx <- which(is.finite(ps$estimate) & ps$estimate == 0)
  testthat::expect_true(all(is.infinite(ps$abs_log_err[zero_idx])))
  na_idx <- which(is.na(ps$estimate))
  testthat::expect_true(all(is.na(ps$abs_log_err[na_idx])))

  # Recompute summary metrics directly from pair_scores and compare exactly.
  manual_sm <- ps |>
    dplyr::summarise(
      n_pairs = dplyr::n(),
      n_recovered = sum(.data$recovered),
      recovery_coverage = sum(.data$recovered) / dplyr::n(),
      med_ale = stats::median(.data$abs_log_err, na.rm = TRUE),
      mae = if (any(!is.na(.data$abs_error))) {
        mean(.data$abs_error, na.rm = TRUE)
      } else {
        NA_real_
      },
      rmse = if (any(!is.na(.data$error))) {
        sqrt(mean(.data$error^2, na.rm = TRUE))
      } else {
        NA_real_
      },
      rel_bias = if (any(is.finite(.data$error))) {
        sum(.data$error[is.finite(.data$error)]) /
          sum(.data$truth[is.finite(.data$error)])
      } else {
        NA_real_
      },
      interval_coverage = if (any(!is.na(.data$covered))) {
        mean(.data$covered, na.rm = TRUE)
      } else {
        NA_real_
      },
      conflict_rate = if (any(!is.na(.data$mirror_conflict))) {
        mean(.data$mirror_conflict, na.rm = TRUE)
      } else {
        NA_real_
      },
      .by = c("regime", "method")
    ) |>
    dplyr::arrange(.data$regime, .data$method)

  sm <- dplyr::arrange(bench$summary, .data$regime, .data$method)
  for (col in c(
    "n_pairs",
    "n_recovered",
    "recovery_coverage",
    "med_ale",
    "mae",
    "rmse",
    "rel_bias",
    "interval_coverage",
    "conflict_rate"
  )) {
    testthat::expect_equal(sm[[col]], manual_sm[[col]], tolerance = 1e-12)
  }

  # Every block in this fixture has holdout pairs, so max world gap matches.
  max_by_item <- bench$by_item |>
    dplyr::summarise(
      max_gap = max(.data$max_abs_world_gap),
      .by = c("regime", "method")
    ) |>
    dplyr::arrange(.data$regime, .data$method)
  max_by_year <- bench$by_year |>
    dplyr::summarise(
      max_gap = max(.data$max_abs_world_gap),
      .by = c("regime", "method")
    ) |>
    dplyr::arrange(.data$regime, .data$method)
  testthat::expect_equal(
    sm$max_abs_world_gap,
    max_by_item$max_gap,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sm$max_abs_world_gap,
    max_by_year$max_gap,
    tolerance = 1e-12
  )
})

testthat::test_that("conflict_rate and interval_coverage respond to discrepancy and options", {
  conflict_df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~fao_flag,
    2020L, 2511L, "ESP", "FRA", "export", 100, "A",
    2020L, 2511L, "FRA", "ESP", "import", 500, "A"
  )

  b_default <- whep::benchmark_trade_mirror(
    conflict_df,
    holdout_frac = 1.0,
    seed = 1L,
    options = list(regimes = "noisy_reporter", noise_sd_log = 0.01)
  )
  rec_def <- b_default$summary[
    b_default$summary$method == "mirror_reconciled",
  ]
  raw_def <- b_default$summary[b_default$summary$method == "raw_noisy", ]
  unw_def <- b_default$summary[b_default$summary$method == "unweighted_mean", ]

  testthat::expect_equal(rec_def$conflict_rate, 1.0)
  testthat::expect_equal(rec_def$interval_coverage, 0.0)
  testthat::expect_true(is.na(raw_def$conflict_rate))
  testthat::expect_true(is.na(raw_def$interval_coverage))
  testthat::expect_true(is.na(unw_def$conflict_rate))
  testthat::expect_true(is.na(unw_def$interval_coverage))

  # Raising conflict_z clears the mirror_conflict flag without moving estimates.
  b_relaxed <- whep::benchmark_trade_mirror(
    conflict_df,
    holdout_frac = 1.0,
    seed = 1L,
    options = list(
      regimes = "noisy_reporter",
      noise_sd_log = 0.01,
      reconcile_options = list(conflict_z = 50)
    )
  )
  rec_rel <- b_relaxed$summary[
    b_relaxed$summary$method == "mirror_reconciled",
  ]
  testthat::expect_equal(rec_rel$conflict_rate, 0.0)
  testthat::expect_equal(
    b_default$pair_scores$estimate,
    b_relaxed$pair_scores$estimate,
    tolerance = 1e-12
  )

  # Close agreement pair with wide confidence level achieves full coverage.
  agree_df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~fao_flag,
    2020L, 2511L, "ESP", "FRA", "export", 100, "A",
    2020L, 2511L, "FRA", "ESP", "import", 101, "A"
  )
  b_agree <- whep::benchmark_trade_mirror(
    agree_df,
    holdout_frac = 1.0,
    seed = 1L,
    options = list(
      regimes = "single_side_mask",
      reconcile_options = list(level = 0.99)
    )
  )
  rec_ag <- b_agree$summary[b_agree$summary$method == "mirror_reconciled", ]
  testthat::expect_equal(rec_ag$interval_coverage, 1.0)
  testthat::expect_equal(rec_ag$conflict_rate, 0.0)
})

testthat::test_that("stratified remainder allocation and odd-N balanced masking work", {
  # Three strata with 2, 2, and 1 pairs (total = 5).
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~fao_flag,
    2018L, 2511L, "A", "B", "export", 100, "A",
    2018L, 2511L, "B", "A", "import", 102, "A",
    2018L, 2511L, "C", "D", "export", 200, "A",
    2018L, 2511L, "D", "C", "import", 198, "A",
    2019L, 2511L, "A", "B", "export", 150, "A",
    2019L, 2511L, "B", "A", "import", 148, "A",
    2019L, 2511L, "C", "D", "export", 250, "A",
    2019L, 2511L, "D", "C", "import", 255, "A",
    2020L, 2511L, "A", "B", "export", 300, "A",
    2020L, 2511L, "B", "A", "import", 295, "A"
  )

  # holdout_frac = 0.4 -> target_n = 2; exact quotas 0.8, 0.8, 0.4 ->
  # remainder allocation picks 1 from each 2-pair stratum and 0 from 2020.
  b2 <- whep::benchmark_trade_mirror(
    df,
    holdout_frac = 0.4,
    seed = 7L,
    options = list(regimes = "single_side_mask", mask_side = "balanced")
  )
  bi2 <- b2$by_item[b2$by_item$method == "mirror_reconciled", ]
  testthat::expect_equal(bi2$year, c(2018L, 2019L))
  testthat::expect_equal(bi2$n_pairs, c(1L, 1L))
  ps2 <- b2$pair_scores[b2$pair_scores$method == "mirror_reconciled", ]
  testthat::expect_equal(sum(ps2$element == "export"), 1L)
  testthat::expect_equal(sum(ps2$element == "import"), 1L)

  # holdout_frac = 0.6 -> target_n = 3 (odd N); balanced split differs by 1.
  b3 <- whep::benchmark_trade_mirror(
    df,
    holdout_frac = 0.6,
    seed = 7L,
    options = list(regimes = "single_side_mask", mask_side = "balanced")
  )
  ps3 <- b3$pair_scores[b3$pair_scores$method == "mirror_reconciled", ]
  testthat::expect_equal(nrow(ps3), 3L)
  n_exp <- sum(ps3$element == "export")
  n_imp <- sum(ps3$element == "import")
  testthat::expect_equal(abs(n_exp - n_imp), 1L)
})

testthat::test_that("coercion, normalization, custom options, and NA pairs behave cleanly", {
  # Plain data.frame, double year/item codes, uppercase/trimmed elements,
  # NA partner (unspecified), NA value on one side, and custom unspecified tag.
  df <- data.frame(
    year = c(2020, 2020, 2020, 2020, 2020, 2020, 2020),
    item_cbs_code = c(2511, 2511, 2511, 2511, 2511, 2511, 2511),
    polity_code = c("ESP", "FRA", "DEU", "ITA", "ESP", "CUSTOM_X", "FRA"),
    partner_polity_code = c(
      "FRA",
      "ESP",
      "ITA",
      "DEU",
      NA_character_,
      "CUSTOM_ROW",
      "CUSTOM_X"
    ),
    element = c(
      " EXPORT ",
      "Import",
      "export",
      "import",
      "export",
      "export",
      "import"
    ),
    value = c(100, 110, NA_real_, 200, 25, 40, 40),
    my_sd = c(0.02, 0.02, 0.05, 0.05, 0.1, 0.05, 0.05),
    stringsAsFactors = FALSE
  )

  # Duplicate regime names deduplicate cleanly; log sd_col + cif_fob_ratio > 1
  # + custom unspecified_partners all forward to reconcile_trade_matrix().
  b <- whep::benchmark_trade_mirror(
    df,
    holdout_frac = 1.0,
    seed = 5L,
    cif_fob_ratio = 1.10,
    options = list(
      regimes = c("noisy_reporter", "noisy_reporter"),
      noise_sd_log = 0.50,
      reconcile_options = list(
        scale = "log",
        sd_col = "my_sd",
        unspecified_partners = c("UNSPECIFIED", "CUSTOM_ROW")
      )
    )
  )

  testthat::expect_s3_class(b$summary, "tbl_df")
  testthat::expect_identical(unique(b$summary$regime), "noisy_reporter")
  # Only the ESP->FRA pair is eligible (DEU->ITA has NA value, CUSTOM_ROW is
  # unspecified, NA partner is unspecified).
  testthat::expect_equal(unique(b$summary$n_pairs), 1L)
  rec_row <- b$pair_scores[b$pair_scores$method == "mirror_reconciled", ]
  testthat::expect_equal(rec_row$truth, 100, tolerance = 1e-12)
  testthat::expect_lt(rec_row$abs_log_err, 0.05)
})

testthat::test_that("benchmark_trade_mirror validates additional scalar and data faults", {
  df <- .rtb_test_trade_fixture()

  testthat::expect_error(
    whep::benchmark_trade_mirror(df, holdout_frac = -0.1),
    "holdout_frac"
  )
  testthat::expect_error(
    whep::benchmark_trade_mirror(df, holdout_frac = Inf),
    "holdout_frac"
  )
  testthat::expect_error(
    whep::benchmark_trade_mirror(df, holdout_frac = c(0.2, 0.5)),
    "holdout_frac"
  )
  testthat::expect_error(
    whep::benchmark_trade_mirror(df, seed = NA_integer_),
    "seed"
  )
  testthat::expect_error(
    whep::benchmark_trade_mirror(df, seed = Inf),
    "seed"
  )
  testthat::expect_error(
    whep::benchmark_trade_mirror(df, seed = c(1L, 2L)),
    "seed"
  )
  testthat::expect_error(
    whep::benchmark_trade_mirror(
      df,
      options = list(regimes = c("single_side_mask", NA_character_))
    ),
    "regimes"
  )
  testthat::expect_error(
    whep::benchmark_trade_mirror(df, options = list(noise_sd_log = NA_real_)),
    "noise_sd_log"
  )
  testthat::expect_error(
    whep::benchmark_trade_mirror(
      df,
      options = list(reconcile_options = list(sd_col = "missing_col"))
    ),
    "sd_col"
  )

  # Invalid data contents delegated to .rt_prepare_input().
  neg_df <- df
  neg_df$value[[1L]] <- -5
  testthat::expect_error(whep::benchmark_trade_mirror(neg_df), "negative")

  inf_df <- df
  inf_df$value[[1L]] <- Inf
  testthat::expect_error(whep::benchmark_trade_mirror(inf_df), "finite")

  bad_el <- df
  bad_el$element[[1L]] <- "reexport"
  testthat::expect_error(whep::benchmark_trade_mirror(bad_el), "reexport")

  bad_pol <- df
  bad_pol$polity_code[[1L]] <- ""
  testthat::expect_error(whep::benchmark_trade_mirror(bad_pol), "polity_code")

  bad_yr <- df
  bad_yr$year <- as.numeric(bad_yr$year)
  bad_yr$year[[1L]] <- 2019.5
  testthat::expect_error(whep::benchmark_trade_mirror(bad_yr), "year")
})
