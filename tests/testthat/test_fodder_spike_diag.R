.make_arg636_fixture <- function() {
  tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~value,    ~fao_flag,
    "ARG-1902-2025", 636L,            1982L, 16276000,  "F",
    "ARG-1902-2025", 636L,            1983L, 14579400,  "F",
    "ARG-1902-2025", 636L,            1984L, 14763000,  "F",
    "ARG-1902-2025", 636L,            1985L, 178200000, "F",
    "ARG-1902-2025", 636L,            1986L, 193600000, "F",
    "ARG-1902-2025", 636L,            1987L, 143210000, "F",
    "ARG-1902-2025", 636L,            1988L, 138110000, "F",
    "ARG-1902-2025", 636L,            1989L, 46330000,  "F",
    "ARG-1902-2025", 636L,            1990L, 25410000,  "F",
    "ARG-1902-2025", 636L,            1991L, 23910000,  "F",
    "ARG-1902-2025", 636L,            1992L, 28560000,  "F"
  )
}

.make_arg636_dm <- function() {
  tibble::tibble(
    polity_code = "ARG-1902-2025",
    year = seq.int(1982L, 1992L),
    yield_dm = c(
      4.31,
      4.14,
      4.38,
      4.13,
      4.17,
      4.14,
      4.27,
      3.76,
      3.97,
      4.52,
      4.58
    )
  )
}

testthat::test_that("detects 4-year plateau like Argentina 636 in 1985-1988", {
  df <- .make_arg636_fixture()
  dm <- .make_arg636_dm()

  res <- whep::diagnose_fodder_level_jumps(df, dm_yield = dm)

  testthat::expect_equal(nrow(res$events), 1L)
  ev <- res$events
  testthat::expect_identical(ev$polity_code, "ARG-1902-2025")
  testthat::expect_identical(ev$item_prod_code, 636L)
  testthat::expect_identical(ev$direction, "up")
  testthat::expect_identical(ev$start_year, 1985L)
  testthat::expect_identical(ev$end_year, 1988L)
  testthat::expect_identical(ev$span_years, 4L)
  testthat::expect_identical(ev$n_obs, 4L)
  testthat::expect_identical(ev$area_source, "derived_from_production")
  testthat::expect_identical(ev$fao_flags, "F")
  testthat::expect_equal(ev$pre_baseline, 14763000)
  testthat::expect_equal(ev$post_baseline, 25410000)
  testthat::expect_gt(ev$ratio_pre, 10)
  testthat::expect_gt(ev$ratio_post, 6)
  testthat::expect_true(ev$is_near_pow10)
  testthat::expect_equal(ev$nearest_pow10, 10)
  testthat::expect_gt(ev$run_derived_ha, 4.7e7)
  testthat::expect_gt(ev$excess_derived_ha, 4.1e7)

  # Policy 18 default: legacy leaves every value untouched
  testthat::expect_equal(res$rows$value_adjusted, res$rows$value_legacy)
  testthat::expect_false(any(res$rows$adjusted))
  testthat::expect_identical(unique(res$rows$method_fodder_spike), "legacy")
  testthat::expect_identical(
    res$rows$year[res$rows$is_flagged],
    seq.int(1985L, 1988L)
  )
  testthat::expect_equal(res$summary$delta_fm_tonnes, 0)
  testthat::expect_equal(res$summary$delta_derived_ha, 0)
})

testthat::test_that("compares all four Policy-18 candidate treatments cleanly", {
  df <- .make_arg636_fixture()
  dm <- .make_arg636_dm()

  res_leg <- whep::diagnose_fodder_level_jumps(
    df,
    dm_yield = dm,
    treatment = "legacy"
  )
  res_flg <- whep::diagnose_fodder_level_jumps(
    df,
    dm_yield = dm,
    treatment = "flag_only"
  )
  res_int <- whep::diagnose_fodder_level_jumps(
    df,
    dm_yield = dm,
    treatment = "interpolate_neighbors"
  )
  res_d10 <- whep::diagnose_fodder_level_jumps(
    df,
    dm_yield = dm,
    treatment = "divide_by_10"
  )

  # flag_only preserves values identically to legacy
  testthat::expect_equal(res_flg$rows$value_adjusted, res_leg$rows$value_legacy)
  testthat::expect_identical(
    unique(res_flg$rows$method_fodder_spike),
    "flag_only"
  )

  # interpolate_neighbors linearly bridges pre_baseline -> post_baseline
  int_flg <- dplyr::filter(res_int$rows, .data$is_flagged)
  expected_int <- 14763000 + (seq_len(4L) / 5) * (25410000 - 14763000)
  testthat::expect_equal(int_flg$value_adjusted, expected_int)
  testthat::expect_equal(sum(res_int$rows$adjusted), 4L)
  testthat::expect_identical(
    unique(res_int$rows$method_fodder_spike),
    "interpolate_neighbors"
  )

  # divide_by_10 scales upward flagged rows by 0.1 and leaves flanks unchanged
  d10_flg <- dplyr::filter(res_d10$rows, .data$is_flagged)
  d10_ok <- dplyr::filter(res_d10$rows, !.data$is_flagged)
  testthat::expect_equal(d10_flg$value_adjusted, d10_flg$value_legacy / 10)
  testthat::expect_equal(d10_ok$value_adjusted, d10_ok$value_legacy)

  # treatment_comparison matches individual treatment runs identically
  cmp <- res_leg$treatment_comparison
  testthat::expect_identical(
    cmp$treatment,
    c("legacy", "flag_only", "interpolate_neighbors", "divide_by_10")
  )
  testthat::expect_equal(cmp$delta_fm_tonnes[cmp$treatment == "legacy"], 0)
  testthat::expect_equal(cmp$delta_fm_tonnes[cmp$treatment == "flag_only"], 0)
  testthat::expect_equal(
    cmp$delta_fm_tonnes[cmp$treatment == "interpolate_neighbors"],
    res_int$summary$delta_fm_tonnes
  )
  testthat::expect_equal(
    cmp$delta_derived_ha[cmp$treatment == "divide_by_10"],
    res_d10$summary$delta_derived_ha
  )
  # Non-EU series: derived-only delta equals total delta
  testthat::expect_equal(cmp$delta_ha_derived_only, cmp$delta_derived_ha)
})

testthat::test_that("detects single-year upward spikes and downward drops", {
  df <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~value,   ~fao_flag,
    "ARM-1991-2025", 636L,            1991L, 90000,    "F",
    "ARM-1991-2025", 636L,            1992L, 94000,    "F",
    "ARM-1991-2025", 636L,            1993L, 300000,   "F",
    "ARM-1991-2025", 636L,            1994L, 60000,    "F",
    "ARM-1991-2025", 636L,            1995L, 65000,    "F",
    "CHE-1800-2025", 645L,            2001L, 4659000,  "*",
    "CHE-1800-2025", 645L,            2002L, 4600000,  "F",
    "CHE-1800-2025", 645L,            2003L, 4800000,  "F",
    "CHE-1800-2025", 645L,            2004L, 510000,   "F",
    "CHE-1800-2025", 645L,            2005L, 5432000,  "*",
    "CHE-1800-2025", 645L,            2006L, 5422500,  "*",
    "CHE-1800-2025", 645L,            2007L, 5643000,  "*"
  )

  res_both <- whep::diagnose_fodder_level_jumps(df, treatment = "divide_by_10")
  testthat::expect_equal(nrow(res_both$events), 2L)
  testthat::expect_setequal(res_both$events$direction, c("up", "down"))
  testthat::expect_true(all(res_both$events$span_years == 1L))
  testthat::expect_equal(res_both$summary$n_events_single_year, 2L)
  testthat::expect_equal(res_both$summary$n_events_multi_year, 0L)

  # divide_by_10 only adjusts upward events, leaving downward drops untouched
  che_row <- dplyr::filter(
    res_both$rows,
    .data$polity_code == "CHE-1800-2025",
    .data$year == 2004L
  )
  arm_row <- dplyr::filter(
    res_both$rows,
    .data$polity_code == "ARM-1991-2025",
    .data$year == 1993L
  )
  testthat::expect_true(che_row$is_flagged)
  testthat::expect_false(che_row$adjusted)
  testthat::expect_equal(che_row$value_adjusted, 510000)
  testthat::expect_true(arm_row$adjusted)
  testthat::expect_equal(arm_row$value_adjusted, 30000)

  # interpolate_neighbors lifts downward drops back toward flanking median
  res_int <- whep::diagnose_fodder_level_jumps(
    df,
    treatment = "interpolate_neighbors"
  )
  che_int <- dplyr::filter(
    res_int$rows,
    .data$polity_code == "CHE-1800-2025",
    .data$year == 2004L
  )
  testthat::expect_equal(che_int$value_adjusted, (4659000 + 5432000) / 2)

  # direction filter isolates up or down
  res_up <- whep::diagnose_fodder_level_jumps(df, direction = "up")
  res_dn <- whep::diagnose_fodder_level_jumps(df, direction = "down")
  testthat::expect_identical(res_up$events$polity_code, "ARM-1991-2025")
  testthat::expect_identical(res_dn$events$polity_code, "CHE-1800-2025")
})

testthat::test_that("does not falsely flag permanent step-changes or trends", {
  # Permanent upward reclassification (Arg 639 shape), permanent downward step
  # (Arg 637 shape), and steady exponential growth trend (~25%/yr over 12 yrs)
  df <- dplyr::bind_rows(
    tibble::tibble(
      polity_code = "ARG-1902-2025",
      item_prod_code = 639L,
      year = seq.int(1980L, 1992L),
      value = c(
        5.2e6,
        4.6e6,
        6.4e6,
        5.6e6,
        6.2e6,
        90.5e6,
        89.1e6,
        80.9e6,
        84.3e6,
        77.1e6,
        74.8e6,
        99.3e6,
        109.7e6
      )
    ),
    tibble::tibble(
      polity_code = "ARG-1902-2025",
      item_prod_code = 637L,
      year = seq.int(1980L, 1992L),
      value = c(
        58.9e6,
        81.4e6,
        71.4e6,
        60.7e6,
        57.0e6,
        16.2e6,
        18.6e6,
        17.6e6,
        16.0e6,
        17.0e6,
        14.8e6,
        18.3e6,
        20.6e6
      )
    ),
    tibble::tibble(
      polity_code = "BRA-1903-2025",
      item_prod_code = 636L,
      year = seq.int(1980L, 1995L),
      value = 1e6 * (1.25^(seq_len(16L) - 1L))
    )
  )

  res <- whep::diagnose_fodder_level_jumps(df)

  testthat::expect_equal(nrow(res$events), 0L)
  testthat::expect_equal(res$summary$n_series_scanned, 3L)
  testthat::expect_equal(res$summary$n_events, 0L)
  testthat::expect_false(any(res$rows$is_flagged))
})

testthat::test_that("missing flanking years do not trigger false alarms", {
  # High values right at start or end of series lack one flanking window
  df <- dplyr::bind_rows(
    tibble::tibble(
      polity_code = "USA-1959-2025",
      item_prod_code = 636L,
      year = seq.int(1980L, 1986L),
      value = c(200e6, 200e6, 20e6, 20e6, 20e6, 20e6, 20e6)
    ),
    tibble::tibble(
      polity_code = "CAN-1949-2025",
      item_prod_code = 636L,
      year = seq.int(1980L, 1986L),
      value = c(20e6, 20e6, 20e6, 20e6, 20e6, 200e6, 200e6)
    ),
    # Gap wider than flank_window (3 yrs) leaves post-flank empty
    tibble::tibble(
      polity_code = "MEX-1848-2025",
      item_prod_code = 636L,
      year = c(1980L, 1981L, 1982L, 1983L, 1990L, 1991L),
      value = c(10e6, 10e6, 10e6, 100e6, 10e6, 10e6)
    )
  )

  res <- whep::diagnose_fodder_level_jumps(df)
  testthat::expect_equal(nrow(res$events), 0L)

  # Requiring min_flank = 2 excludes a spike flanked by only 1 year
  one_flank <- tibble::tibble(
    polity_code = "PER-1942-2025",
    item_prod_code = 636L,
    year = seq.int(1984L, 1987L),
    value = c(10e6, 100e6, 10e6, 10e6)
  )
  res_m1 <- whep::diagnose_fodder_level_jumps(
    one_flank,
    thresholds = list(min_flank = 1L)
  )
  res_m2 <- whep::diagnose_fodder_level_jumps(
    one_flank,
    thresholds = list(min_flank = 2L)
  )
  testthat::expect_equal(nrow(res_m1$events), 1L)
  testthat::expect_equal(nrow(res_m2$events), 0L)
})

testthat::test_that("classifies area_source across derived, EU AgriDB, reported, and mixed", {
  base <- .make_arg636_fixture()
  dm <- .make_arg636_dm()

  # FAOSTAT_prod on fodder still derives area from production (#1995)
  with_src <- dplyr::mutate(base, source = "FAOSTAT_prod")
  r_der <- whep::diagnose_fodder_level_jumps(with_src, dm_yield = dm)
  testthat::expect_identical(
    r_der$events$area_source,
    "derived_from_production"
  )

  # Full EU AgriDB override via euadb_coverage
  eu_full <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 636L,
    year = seq.int(1985L, 1988L)
  )
  r_eu <- whep::diagnose_fodder_level_jumps(
    base,
    dm_yield = dm,
    euadb_coverage = eu_full,
    treatment = "interpolate_neighbors"
  )
  testthat::expect_identical(r_eu$events$area_source, "euadb_overridden")
  testthat::expect_identical(r_eu$events$n_euadb_years, 4L)
  testthat::expect_equal(r_eu$summary$n_events_euadb_overridden, 1L)
  testthat::expect_equal(r_eu$summary$n_events_derived_area, 0L)
  # Derived-only delta is 0 when every flagged row is EU-AgriDB-overridden
  cmp_int <- dplyr::filter(
    r_eu$treatment_comparison,
    .data$treatment == "interpolate_neighbors"
  )
  testthat::expect_lt(cmp_int$delta_derived_ha, 0)
  testthat::expect_equal(cmp_int$delta_ha_derived_only, 0)

  # Partial EU AgriDB coverage yields "mixed"
  eu_part <- dplyr::filter(eu_full, .data$year <= 1986L)
  r_mix <- whep::diagnose_fodder_level_jumps(
    base,
    dm_yield = dm,
    euadb_coverage = eu_part
  )
  testthat::expect_identical(r_mix$events$area_source, "mixed")
  testthat::expect_identical(r_mix$events$n_euadb_years, 2L)
  testthat::expect_equal(r_mix$summary$n_events_mixed_area, 1L)

  # Explicit reported_area flag
  r_rep <- whep::diagnose_fodder_level_jumps(
    dplyr::mutate(base, area_reported = TRUE)
  )
  testthat::expect_identical(r_rep$events$area_source, "reported_area")
  testthat::expect_equal(r_rep$summary$n_events_reported_area, 1L)

  # Partition invariant: area_source counts sum to n_events
  s <- r_mix$summary
  testthat::expect_equal(
    s$n_events_derived_area +
      s$n_events_euadb_overridden +
      s$n_events_reported_area +
      s$n_events_mixed_area,
    s$n_events
  )
})

testthat::test_that("handles mixed units, legacy area_code, fodder_only, and exclude_years", {
  df_prod <- .make_arg636_fixture() |>
    dplyr::mutate(unit = "tonnes")
  df_ha <- .make_arg636_fixture() |>
    dplyr::mutate(unit = "ha", value = .data$value / 14)
  df_non_fod <- .make_arg636_fixture() |>
    dplyr::mutate(item_prod_code = 15L, unit = "tonnes")

  # Mixed unit + non-fodder rows: filters cleanly to fodder production
  res_mix <- whep::diagnose_fodder_level_jumps(
    dplyr::bind_rows(df_prod, df_ha, df_non_fod)
  )
  testthat::expect_equal(nrow(res_mix$events), 1L)
  testthat::expect_identical(res_mix$events$item_prod_code, 636L)
  testthat::expect_equal(res_mix$summary$n_rows_scanned, nrow(df_prod))

  # fodder_only = FALSE scans non-fodder items too
  res_all <- whep::diagnose_fodder_level_jumps(
    dplyr::bind_rows(df_prod, df_non_fod),
    thresholds = list(fodder_only = FALSE)
  )
  testthat::expect_equal(nrow(res_all$events), 2L)

  # Legacy area_code = 9 resolves cleanly to ARG-1902-2025
  df_legacy <- .make_arg636_fixture() |>
    dplyr::select(-"polity_code") |>
    dplyr::mutate(area_code = 9L)
  res_leg <- whep::diagnose_fodder_level_jumps(df_legacy)
  testthat::expect_identical(res_leg$events$polity_code, "ARG-1902-2025")

  # exclude_years drops specified years before scanning
  df_2013 <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 636L,
    year = seq.int(2010L, 2015L),
    value = c(10e6, 10e6, 10e6, 100e6, 10e6, 10e6)
  )
  res_inc <- whep::diagnose_fodder_level_jumps(df_2013)
  res_exc <- whep::diagnose_fodder_level_jumps(
    df_2013,
    thresholds = list(exclude_years = 2013L)
  )
  testthat::expect_equal(nrow(res_inc$events), 1L)
  testthat::expect_equal(nrow(res_exc$events), 0L)
})

testthat::test_that("handles empty and all-zero inputs cleanly", {
  empty <- tibble::tibble(
    polity_code = character(),
    item_prod_code = integer(),
    year = integer(),
    value = numeric()
  )
  res_empty <- whep::diagnose_fodder_level_jumps(empty)
  testthat::expect_equal(nrow(res_empty$events), 0L)
  testthat::expect_equal(nrow(res_empty$rows), 0L)
  testthat::expect_equal(nrow(res_empty$treatment_comparison), 4L)
  testthat::expect_equal(res_empty$summary$n_rows_scanned, 0L)
  testthat::expect_equal(res_empty$summary$n_events, 0L)

  zeros <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 636L,
    year = seq.int(1985L, 1988L),
    value = c(0, NA_real_, -5, 0)
  )
  res_z <- whep::diagnose_fodder_level_jumps(zeros)
  testthat::expect_equal(nrow(res_z$events), 0L)
  testthat::expect_equal(res_z$summary$n_rows_scanned, 0L)
})

testthat::test_that("validates inputs and aborts with classed errors", {
  df <- .make_arg636_fixture()

  testthat::expect_error(
    whep::diagnose_fodder_level_jumps("not-a-df"),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(dplyr::select(df, -"value")),
    class = "whep_fsd_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(dplyr::select(df, -"polity_code")),
    class = "whep_fsd_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, dm_yield = list(a = 1)),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      dm_yield = tibble::tibble(polity_code = "ARG-1902-2025", year = 1985L)
    ),
    class = "whep_fsd_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      euadb_coverage = tibble::tibble(year = 1985L, item_prod_code = 636L)
    ),
    class = "whep_fsd_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, treatment = "drop_all")
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, direction = "sideways")
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = "bad"),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = list(unknown = 5)),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      thresholds = list(ratio_threshold = 1)
    ),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = list(max_width = 0L)),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = list(fodder_only = NA)),
    class = "whep_fsd_invalid_arg"
  )
})

testthat::test_that("carries restricted-input provenance onto all outputs", {
  df <- .make_arg636_fixture()
  dm <- .make_arg636_dm()
  restricted_df <- whep::whep_carry_access(
    dplyr::mutate(df, data_access = "restricted")
  )

  res_data <- whep::diagnose_fodder_level_jumps(restricted_df, dm_yield = dm)
  for (nm in c("events", "rows", "treatment_comparison", "summary")) {
    testthat::expect_identical(
      whep::whep_data_access(res_data[[nm]]),
      "restricted"
    )
    testthat::expect_error(
      whep::whep_assert_publishable(res_data[[nm]]),
      class = "whep_restricted_publish"
    )
  }

  # Also carries provenance from restricted dm_yield on empty/public data
  restricted_dm <- whep::whep_carry_access(
    dplyr::mutate(dm, data_access = "restricted")
  )
  res_dm <- whep::diagnose_fodder_level_jumps(df, dm_yield = restricted_dm)
  testthat::expect_identical(
    whep::whep_data_access(res_dm$events),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(res_dm$summary),
    "restricted"
  )

  # Public inputs stay unmarked
  res_pub <- whep::diagnose_fodder_level_jumps(df, dm_yield = dm)
  testthat::expect_null(attr(res_pub$events, "whep_access"))
  testthat::expect_silent(whep::whep_assert_publishable(res_pub$rows))
})

testthat::test_that("detects internal-gap plateaus and multiple separated spikes", {
  # 4-year plateau with 1987 absent: span_years = 4, n_obs = 3
  gap_df <- .make_arg636_fixture() |>
    dplyr::filter(.data$year != 1987L)
  res_gap <- testthat::expect_no_warning(
    whep::diagnose_fodder_level_jumps(gap_df)
  )
  testthat::expect_equal(nrow(res_gap$events), 1L)
  testthat::expect_identical(res_gap$events$start_year, 1985L)
  testthat::expect_identical(res_gap$events$end_year, 1988L)
  testthat::expect_identical(res_gap$events$span_years, 4L)
  testthat::expect_identical(res_gap$events$n_obs, 3L)

  # Two separated single-year spikes in one series stay distinct
  two_spikes <- tibble::tibble(
    polity_code = "MEX-1848-2025",
    item_prod_code = 636L,
    year = seq.int(1990L, 1998L),
    value = c(10e6, 10e6, 100e6, 10e6, 10e6, 10e6, 80e6, 10e6, 10e6)
  )
  res_two <- testthat::expect_no_warning(
    whep::diagnose_fodder_level_jumps(two_spikes)
  )
  testthat::expect_equal(nrow(res_two$events), 2L)
  testthat::expect_setequal(res_two$events$start_year, c(1992L, 1996L))
  testthat::expect_true(all(res_two$events$span_years == 1L))
})

testthat::test_that("output schemas satisfy pointblank column contracts", {
  testthat::skip_if_not_installed("pointblank")

  res <- whep::diagnose_fodder_level_jumps(
    .make_arg636_fixture(),
    dm_yield = .make_arg636_dm()
  )

  res$events |>
    pointblank::expect_col_exists("event_id") |>
    pointblank::expect_col_exists("polity_code") |>
    pointblank::expect_col_exists("area_source") |>
    pointblank::expect_col_vals_in_set("direction", c("up", "down")) |>
    pointblank::expect_col_vals_in_set(
      "area_source",
      c(
        "derived_from_production",
        "euadb_overridden",
        "reported_area",
        "mixed"
      )
    ) |>
    pointblank::expect_col_vals_not_null("ratio_pre") |>
    pointblank::expect_col_vals_not_null("ratio_post")

  res$treatment_comparison |>
    pointblank::expect_col_vals_in_set(
      "treatment",
      c("legacy", "flag_only", "interpolate_neighbors", "divide_by_10")
    ) |>
    pointblank::expect_col_vals_not_null("delta_fm_tonnes") |>
    pointblank::expect_col_vals_not_null("delta_derived_ha")
})

testthat::test_that("thresholds gate min_value, max_width, flank_window, and pow10_dex_tol accurately", {
  # min_value suppresses small upward spikes and small downward drops
  small_up <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 636L,
    year = seq.int(1980L, 1984L),
    value = c(100, 100, 800, 100, 100)
  )
  small_dn <- tibble::tibble(
    polity_code = "CHE-1800-2025",
    item_prod_code = 645L,
    year = seq.int(1980L, 1984L),
    value = c(800, 800, 50, 800, 800)
  )
  both_small <- dplyr::bind_rows(small_up, small_dn)
  r_def <- whep::diagnose_fodder_level_jumps(both_small)
  r_low <- whep::diagnose_fodder_level_jumps(
    both_small,
    thresholds = list(min_value = 500)
  )
  testthat::expect_equal(nrow(r_def$events), 0L)
  testthat::expect_equal(nrow(r_low$events), 2L)
  testthat::expect_setequal(r_low$events$direction, c("up", "down"))

  # max_width = 3L excludes a uniform 4-year plateau when flank_window = 2L
  flat_4 <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 636L,
    year = seq.int(1983L, 1990L),
    value = c(10000, 10000, 100000, 100000, 100000, 100000, 10000, 10000)
  )
  r_w4 <- whep::diagnose_fodder_level_jumps(
    flat_4,
    thresholds = list(max_width = 4L, flank_window = 2L)
  )
  r_w3 <- whep::diagnose_fodder_level_jumps(
    flat_4,
    thresholds = list(max_width = 3L, flank_window = 2L)
  )
  testthat::expect_equal(nrow(r_w4$events), 1L)
  testthat::expect_equal(r_w4$events$span_years, 4L)
  testthat::expect_equal(nrow(r_w3$events), 0L)

  # flank_window boundary: flank 2 years away detected at 2L, skipped at 1L
  gap_flank <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 636L,
    year = c(1980L, 1981L, 1983L, 1985L, 1986L),
    value = c(10000, 10000, 100000, 10000, 10000)
  )
  r_fw1 <- whep::diagnose_fodder_level_jumps(
    gap_flank,
    thresholds = list(flank_window = 1L)
  )
  r_fw2 <- whep::diagnose_fodder_level_jumps(
    gap_flank,
    thresholds = list(flank_window = 2L)
  )
  testthat::expect_equal(nrow(r_fw1$events), 0L)
  testthat::expect_equal(nrow(r_fw2$events), 1L)

  # pow10_dex_tol: 100x up, 10x down (symmetric), 3.1x (k = 0 -> FALSE), tight tol
  p10_df <- dplyr::bind_rows(
    tibble::tibble(
      polity_code = "ARG-1902-2025",
      item_prod_code = 636L,
      year = seq.int(1980L, 1984L),
      value = c(1000, 1000, 100000, 1000, 1000)
    ),
    tibble::tibble(
      polity_code = "CHE-1800-2025",
      item_prod_code = 645L,
      year = seq.int(1980L, 1984L),
      value = c(10000, 10000, 1000, 10000, 10000)
    ),
    tibble::tibble(
      polity_code = "BRA-1903-2025",
      item_prod_code = 636L,
      year = seq.int(1980L, 1984L),
      value = c(1000, 1000, 3100, 1000, 1000)
    )
  )
  r_p10 <- whep::diagnose_fodder_level_jumps(p10_df)
  ev_arg <- dplyr::filter(r_p10$events, .data$polity_code == "ARG-1902-2025")
  ev_che <- dplyr::filter(r_p10$events, .data$polity_code == "CHE-1800-2025")
  ev_bra <- dplyr::filter(r_p10$events, .data$polity_code == "BRA-1903-2025")
  testthat::expect_equal(ev_arg$nearest_pow10, 100)
  testthat::expect_equal(ev_arg$pow10_dex_err, 0, tolerance = 1e-12)
  testthat::expect_true(ev_arg$is_near_pow10)
  testthat::expect_equal(ev_che$nearest_pow10, 10)
  testthat::expect_true(ev_che$is_near_pow10)
  testthat::expect_equal(ev_bra$nearest_pow10, 1)
  testthat::expect_false(ev_bra$is_near_pow10)

  # Tight pow10_dex_tol = 0.01 rejects a 12x jump while default accepts it
  r_12_def <- whep::diagnose_fodder_level_jumps(
    tibble::tibble(
      polity_code = "ARG-1902-2025",
      item_prod_code = 636L,
      year = seq.int(1980L, 1984L),
      value = c(1000, 1000, 12000, 1000, 1000)
    )
  )
  r_12_tight <- whep::diagnose_fodder_level_jumps(
    tibble::tibble(
      polity_code = "ARG-1902-2025",
      item_prod_code = 636L,
      year = seq.int(1980L, 1984L),
      value = c(1000, 1000, 12000, 1000, 1000)
    ),
    thresholds = list(pow10_dex_tol = 0.01)
  )
  testthat::expect_true(r_12_def$events$is_near_pow10)
  testthat::expect_false(r_12_tight$events$is_near_pow10)

  # Helper boundary check for non-positive fold
  p10_bad <- whep:::.fsd_pow10_info(0, 0.2)
  testthat::expect_true(is.na(p10_bad$nearest))
  testthat::expect_false(p10_bad$is_near)
})

testthat::test_that("multi-series fixture satisfies exact cross-table accounting invariants and event ranking", {
  df_arg <- .make_arg636_fixture()
  df_che <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~value,   ~fao_flag,
    "CHE-1800-2025", 645L,            2001L, 4659000,  "*",
    "CHE-1800-2025", 645L,            2002L, 4600000,  "F",
    "CHE-1800-2025", 645L,            2003L, 4800000,  "F",
    "CHE-1800-2025", 645L,            2004L, 510000,   "F",
    "CHE-1800-2025", 645L,            2005L, 5432000,  "*",
    "CHE-1800-2025", 645L,            2006L, 5422500,  "*"
  )
  df_ctrl <- tibble::tibble(
    polity_code = "BRA-1903-2025",
    item_prod_code = 636L,
    year = seq.int(1990L, 1995L),
    value = rep(5000000, 6L),
    fao_flag = "A"
  )
  df_all <- dplyr::bind_rows(df_arg, df_che, df_ctrl)
  dm_all <- dplyr::bind_rows(
    .make_arg636_dm(),
    tibble::tibble(
      polity_code = "CHE-1800-2025",
      year = seq.int(2001L, 2006L),
      yield_dm = rep(5.0, 6L)
    ),
    tibble::tibble(
      polity_code = "BRA-1903-2025",
      year = seq.int(1990L, 1995L),
      yield_dm = rep(4.0, 6L)
    )
  )
  eu_part <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 636L,
    year = c(1985L, 1986L)
  )

  res <- whep::diagnose_fodder_level_jumps(
    df_all,
    dm_yield = dm_all,
    euadb_coverage = eu_part,
    treatment = "interpolate_neighbors"
  )

  # Events ordered by descending abs(excess_fm_tonnes) with sequential event_id
  testthat::expect_identical(res$events$event_id, c(1L, 2L))
  testthat::expect_identical(
    res$events$polity_code,
    c("ARG-1902-2025", "CHE-1800-2025")
  )
  testthat::expect_gt(
    abs(res$events$excess_fm_tonnes[[1L]]),
    abs(res$events$excess_fm_tonnes[[2L]])
  )

  # Cross-table count and mass/area conservation invariants
  sm <- res$summary
  cmp <- res$treatment_comparison
  cmp_int <- dplyr::filter(cmp, .data$treatment == "interpolate_neighbors")

  testthat::expect_equal(sm$n_series_scanned, 3L)
  testthat::expect_equal(sm$n_events_up + sm$n_events_down, sm$n_events)
  testthat::expect_equal(
    sm$n_events_single_year + sm$n_events_multi_year,
    sm$n_events
  )
  testthat::expect_equal(
    sm$n_events_derived_area +
      sm$n_events_euadb_overridden +
      sm$n_events_reported_area +
      sm$n_events_mixed_area,
    sm$n_events
  )
  testthat::expect_equal(sum(res$events$n_obs), sm$n_rows_flagged)
  testthat::expect_equal(sum(res$events$run_fm_tonnes), sm$flagged_fm_tonnes)
  testthat::expect_equal(sum(res$events$run_dm_tonnes), sm$flagged_dm_tonnes)
  testthat::expect_equal(sum(res$events$run_derived_ha), sm$flagged_derived_ha)

  # Excess under interpolate_neighbors equals negative treatment delta identically
  testthat::expect_equal(
    sum(res$events$excess_fm_tonnes),
    -cmp_int$delta_fm_tonnes
  )
  testthat::expect_equal(
    sum(res$events$excess_dm_tonnes),
    -cmp_int$delta_dm_tonnes
  )
  testthat::expect_equal(
    sum(res$events$excess_derived_ha),
    -cmp_int$delta_derived_ha
  )

  # Total - delta == legacy baseline for all 4 treatments
  leg_fm <- sum(res$rows$value_legacy)
  leg_dm <- sum(res$rows$dm_tonnes_legacy)
  leg_ha <- sum(res$rows$derived_ha_legacy)
  testthat::expect_equal(
    cmp$fm_tonnes_total - cmp$delta_fm_tonnes,
    rep(leg_fm, 4L)
  )
  testthat::expect_equal(
    cmp$dm_tonnes_total - cmp$delta_dm_tonnes,
    rep(leg_dm, 4L)
  )
  testthat::expect_equal(
    cmp$derived_ha_total - cmp$delta_derived_ha,
    rep(leg_ha, 4L)
  )
})

testthat::test_that("deduplicates rows/yields, resolves alternate keys, and handles source EuropeAgriDB and unknown items", {
  # Duplicate rows sum values, collapse sorted unique flags, and OR area flags
  dup_df <- tibble::tribble(
    ~polity_code,    ~reporting_polity_code, ~area_code, ~item_prod_code, ~year, ~value,   ~fao_flag, ~source,        ~area_reported,
    "ARG-1902-2025", NA_character_,          NA_integer_, 636L,           1982L, 10000000, "A",       "FAOSTAT_prod", FALSE,
    NA_character_,   "ARG-1902-2025",        NA_integer_, 636L,           1983L, 10000000, "F",       "FAOSTAT_prod", FALSE,
    "",              "",                     9L,          636L,           1984L, 10000000, "A",       "FAOSTAT_prod", FALSE,
    "ARG-1902-2025", NA_character_,          NA_integer_, 636L,           1985L, 60000000, "F",       "EuropeAgriDB", TRUE,
    "ARG-1902-2025", NA_character_,          NA_integer_, 636L,           1985L, 40000000, "*",       "FAOSTAT_prod", FALSE,
    "ARG-1902-2025", NA_character_,          NA_integer_, 636L,           1986L, 10000000, NA,        "FAOSTAT_prod", FALSE,
    "ARG-1902-2025", NA_character_,          NA_integer_, 636L,           1987L, 10000000, "  ",      "FAOSTAT_prod", FALSE
  )
  # Duplicate dm_yield averaged; invalid (<= 0, NA, Inf) yields ignored; area_code key
  dm_dup <- tibble::tribble(
    ~area_code, ~year, ~yield_dm,
    9L,         1985L, 4.0,
    9L,         1985L, 6.0,
    9L,         1985L, -1.0,
    9L,         1985L, NA_real_,
    9L,         1985L, Inf
  )

  res <- whep::diagnose_fodder_level_jumps(dup_df, dm_yield = dm_dup)
  testthat::expect_equal(nrow(res$events), 1L)
  testthat::expect_equal(res$events$run_fm_tonnes, 100000000)
  testthat::expect_identical(res$events$fao_flags, "*;F")
  # source == "EuropeAgriDB" overrides area_reported = TRUE -> euadb_overridden
  testthat::expect_identical(res$events$area_source, "euadb_overridden")
  testthat::expect_identical(res$events$n_euadb_years, 1L)

  row_85 <- dplyr::filter(res$rows, .data$year == 1985L)
  testthat::expect_equal(row_85$yield_dm, 5.0)
  testthat::expect_equal(row_85$value_legacy, 100000000)
  testthat::expect_true(is.na(res$rows$fao_flag[res$rows$year == 1986L]))
  testthat::expect_true(is.na(res$rows$fao_flag[res$rows$year == 1987L]))

  # euadb_coverage with legacy area_code + 0-row dm_yield
  eu_ac <- tibble::tibble(area_code = 9L, item_prod_code = 636L, year = 1985L)
  res_e0 <- whep::diagnose_fodder_level_jumps(
    .make_arg636_fixture(),
    dm_yield = dm_dup[0L, , drop = FALSE],
    euadb_coverage = eu_ac
  )
  testthat::expect_true(all(is.na(res_e0$rows$yield_dm)))
  testthat::expect_true(all(is.na(res_e0$rows$derived_ha_legacy)))
  testthat::expect_identical(res_e0$events$area_source, "mixed")
  testthat::expect_identical(res_e0$events$n_euadb_years, 1L)

  # Unknown item code with fodder_only = FALSE detects spike with NA DM
  unk_df <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 99999L,
    year = seq.int(1980L, 1984L),
    value = c(10000, 10000, 100000, 10000, 10000)
  )
  res_unk <- whep::diagnose_fodder_level_jumps(
    unk_df,
    thresholds = list(fodder_only = FALSE)
  )
  testthat::expect_equal(nrow(res_unk$events), 1L)
  testthat::expect_true(is.na(res_unk$events$item_prod))
  testthat::expect_true(is.na(res_unk$events$run_dm_tonnes))
  testthat::expect_equal(res_unk$events$run_fm_tonnes, 100000)
})

testthat::test_that("carries restricted provenance from euadb_coverage and empty paths, with exact empty schema parity", {
  df <- .make_arg636_fixture()
  dm <- .make_arg636_dm()
  eu <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 636L,
    year = 1985L
  )

  # Attribute-only restricted euadb_coverage propagates to all 4 outputs
  r_eu <- whep::whep_carry_access(
    dplyr::mutate(eu, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  res_eu <- whep::diagnose_fodder_level_jumps(
    df,
    dm_yield = dm,
    euadb_coverage = r_eu
  )
  for (nm in c("events", "rows", "treatment_comparison", "summary")) {
    testthat::expect_identical(
      whep::whep_data_access(res_eu[[nm]]),
      "restricted"
    )
    testthat::expect_error(
      whep::whep_assert_publishable(res_eu[[nm]]),
      class = "whep_restricted_publish"
    )
  }

  # Empty data path also carries restricted provenance and matches non-empty schemas
  res_emp <- whep::diagnose_fodder_level_jumps(
    df[0L, , drop = FALSE],
    dm_yield = dm,
    euadb_coverage = r_eu
  )
  for (nm in names(res_eu)) {
    testthat::expect_identical(
      whep::whep_data_access(res_emp[[nm]]),
      "restricted"
    )
    testthat::expect_identical(names(res_emp[[nm]]), names(res_eu[[nm]]))
    testthat::expect_identical(
      vapply(res_emp[[nm]], typeof, character(1L)),
      vapply(res_eu[[nm]], typeof, character(1L))
    )
  }
})

testthat::test_that("validates all remaining optional-frame and threshold error branches", {
  df <- .make_arg636_fixture()

  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, euadb_coverage = "bad"),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      dm_yield = tibble::tibble(year = 1985L, yield_dm = 4.0)
    ),
    class = "whep_fsd_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      euadb_coverage = tibble::tibble(
        polity_code = "ARG-1902-2025",
        year = 1985L
      )
    ),
    class = "whep_fsd_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = list(4)),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      thresholds = list(ratio_threshold = 4, 5)
    ),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      thresholds = list(ratio_threshold = Inf)
    ),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = list(max_width = 2.5)),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = list(flank_window = 0L)),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = list(min_flank = -1L)),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = list(min_value = -1)),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(df, thresholds = list(min_value = Inf)),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      thresholds = list(pow10_dex_tol = 0)
    ),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      thresholds = list(exclude_years = c(2013L, NA_integer_))
    ),
    class = "whep_fsd_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fodder_level_jumps(
      df,
      thresholds = list(exclude_years = "2013")
    ),
    class = "whep_fsd_invalid_arg"
  )
})

testthat::test_that("derived_only deltas exclude reported_area rows and empty subsets sum to zero", {
  base <- .make_arg636_fixture()
  dm <- .make_arg636_dm()

  # All-reported-area spiked series must contribute zero to derived_only deltas
  rep_only <- dplyr::mutate(base, area_reported = TRUE)
  res_rep <- whep::diagnose_fodder_level_jumps(
    rep_only,
    dm_yield = dm,
    treatment = "interpolate_neighbors"
  )
  cmp_rep <- dplyr::filter(
    res_rep$treatment_comparison,
    .data$treatment == "interpolate_neighbors"
  )
  testthat::expect_lt(cmp_rep$delta_fm_tonnes, 0)
  testthat::expect_lt(cmp_rep$delta_derived_ha, 0)
  testthat::expect_identical(cmp_rep$delta_fm_derived_only, 0)
  testthat::expect_identical(cmp_rep$delta_dm_derived_only, 0)
  testthat::expect_identical(cmp_rep$delta_ha_derived_only, 0)

  # Mixed reported_area + derived_from_production isolates derived rows only
  der_ser <- base |>
    dplyr::mutate(
      polity_code = "BRA-1903-2025",
      area_reported = FALSE
    )
  dm_both <- dplyr::bind_rows(
    dm,
    dplyr::mutate(dm, polity_code = "BRA-1903-2025")
  )
  res_both <- whep::diagnose_fodder_level_jumps(
    dplyr::bind_rows(rep_only, der_ser),
    dm_yield = dm_both
  )
  res_der_only <- whep::diagnose_fodder_level_jumps(
    der_ser,
    dm_yield = dplyr::mutate(dm, polity_code = "BRA-1903-2025")
  )
  cmp_both <- dplyr::filter(
    res_both$treatment_comparison,
    .data$treatment == "interpolate_neighbors"
  )
  cmp_der <- dplyr::filter(
    res_der_only$treatment_comparison,
    .data$treatment == "interpolate_neighbors"
  )
  testthat::expect_equal(
    cmp_both$delta_fm_derived_only,
    cmp_der$delta_fm_tonnes
  )
  testthat::expect_equal(
    cmp_both$delta_dm_derived_only,
    cmp_der$delta_dm_tonnes
  )
  testthat::expect_equal(
    cmp_both$delta_ha_derived_only,
    cmp_der$delta_derived_ha
  )

  # Direct helper and zero-event subset sums return 0 (not NA_real_)
  testthat::expect_identical(whep:::.fsd_sum_or_na(numeric(0)), 0)
  testthat::expect_true(is.na(whep:::.fsd_sum_or_na(NA_real_)))

  clean <- tibble::tibble(
    polity_code = "ARG-1902-2025",
    item_prod_code = 636L,
    year = seq.int(1982L, 1986L),
    value = rep(15000000, 5L)
  )
  res_clean <- whep::diagnose_fodder_level_jumps(clean, dm_yield = dm)
  testthat::expect_equal(nrow(res_clean$events), 0L)
  testthat::expect_identical(res_clean$summary$flagged_fm_tonnes, 0)
  testthat::expect_identical(res_clean$summary$flagged_dm_tonnes, 0)
  testthat::expect_identical(res_clean$summary$flagged_derived_ha, 0)
  testthat::expect_true(all(
    res_clean$treatment_comparison$dm_tonnes_flagged == 0
  ))
  testthat::expect_true(all(
    res_clean$treatment_comparison$derived_ha_flagged == 0
  ))
})

testthat::test_that("unit-present non-tonnes inputs such as ha-only return zero scanned rows", {
  ha_only <- .make_arg636_fixture() |>
    dplyr::mutate(unit = "ha")
  res_ha <- whep::diagnose_fodder_level_jumps(ha_only)
  testthat::expect_equal(res_ha$summary$n_rows_scanned, 0L)
  testthat::expect_equal(nrow(res_ha$events), 0L)
  testthat::expect_equal(nrow(res_ha$rows), 0L)

  yield_only <- .make_arg636_fixture() |>
    dplyr::mutate(unit = "t_ha")
  res_y <- whep::diagnose_fodder_level_jumps(yield_only)
  testthat::expect_equal(res_y$summary$n_rows_scanned, 0L)
  testthat::expect_equal(nrow(res_y$events), 0L)

  # Short "t" mass unit still scans cleanly
  t_only <- .make_arg636_fixture() |>
    dplyr::mutate(unit = "t")
  res_t <- whep::diagnose_fodder_level_jumps(t_only)
  testthat::expect_equal(nrow(res_t$events), 1L)
  testthat::expect_equal(res_t$summary$n_rows_scanned, nrow(t_only))
})
