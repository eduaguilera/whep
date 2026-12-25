.mnp_fixture_panel <- function() {
  tibble::tribble(
    ~year, ~polity_code,       ~item_prod_code, ~unit,    ~value, ~source,
    1958L, "JPN-1952-2025",    1166L,           "tonnes", 160,    "LUH2_agriland",
    1959L, "JPN-1952-2025",    1166L,           "tonnes", 165,    "LUH2_agriland",
    1960L, "JPN-1952-2025",    1166L,           "tonnes", 175,    "LUH2_agriland",
    1961L, "JPN-1952-2025",    1166L,           "tonnes", 179,    "FAOSTAT_prod",
    1965L, "JPN-1952-2025",    1166L,           "tonnes", 218,    "FAOSTAT_prod",
    1970L, "JPN-1952-2025",    1166L,           "tonnes", 125,    "FAOSTAT_prod",
    1987L, "JPN-1952-2025",    1166L,           "tonnes", 5,      "FAOSTAT_prod",
    1990L, "JPN-1952-2025",    1166L,           "tonnes", 2,      "FAOSTAT_prod",
    2000L, "JPN-1952-2025",    1166L,           "tonnes", 2,      "FAOSTAT_prod",
    1959L, "NOR-1800-2025",    1166L,           "tonnes", 4.2,    "LUH2_SSM_agriland_pop",
    1960L, "NOR-1800-2025",    1166L,           "tonnes", 4.8,    "LUH2_SSM_agriland_pop",
    1961L, "NOR-1800-2025",    1166L,           "tonnes", 4.8,    "FAOSTAT_prod",
    1963L, "NOR-1800-2025",    1166L,           "tonnes", 27.7,   "FAOSTAT_prod",
    1987L, "NOR-1800-2025",    1166L,           "tonnes", 2.8,    "FAOSTAT_prod",
    1995L, "NOR-1800-2025",    1166L,           "tonnes", 2.0,    "FAOSTAT_prod",
    1960L, "ISL-1800-2025",    1166L,           "tonnes", 2.9,    "LUH2_agriland",
    1961L, "ISL-1800-2025",    1166L,           "tonnes", 2.9,    "FAOSTAT_prod",
    1965L, "ISL-1800-2025",    1166L,           "tonnes", 4.2,    "FAOSTAT_prod",
    1987L, "ISL-1800-2025",    1166L,           "tonnes", 2.5,    "FAOSTAT_prod",
    1995L, "ISL-1800-2025",    1166L,           "tonnes", 1.9,    "FAOSTAT_prod",
    1955L, "FRA-1919-2025",    1166L,           "tonnes", 120,    "historical_census",
    1960L, "FRA-1919-2025",    1166L,           "tonnes", 135,    "LUH2_agriland",
    1961L, "FRA-1919-2025",    1166L,           "tonnes", 140,    "FAOSTAT_prod",
    1987L, "FRA-1919-2025",    1166L,           "tonnes", 178,    "FAOSTAT_prod",
    1960L, "PAK-WP-1949-1971", 1166L,           "tonnes", 9.0,    "LUH2_agriland",
    1961L, "PAK-WP-1949-1971", 1166L,           "tonnes", 10.0,   "FAOSTAT_prod",
    1961L, "JPN-1952-2025",    1166L,           "heads",  999,    "FAOSTAT_prod",
    1961L, "JPN-1952-2025",    1176L,           "tonnes", 50,     "FAOSTAT_prod"
  )
}

testthat::test_that("compare_meat_nes_policies detects collapses, excess, and invariants", {
  panel <- .mnp_fixture_panel()
  res <- whep::compare_meat_nes_policies(panel)

  testthat::expect_named(
    res,
    c("polities", "rows", "policy_comparison", "summary")
  )
  pol <- res$polities
  testthat::expect_s3_class(pol, "tbl_df")
  testthat::expect_equal(nrow(pol), 5L)
  testthat::expect_identical(
    pol$polity_code,
    c(
      "JPN-1952-2025",
      "NOR-1800-2025",
      "FRA-1919-2025",
      "PAK-WP-1949-1971",
      "ISL-1800-2025"
    )
  )

  # Japan: anchor 179, peak 218, mean 174, post_mean 3, post_med 2.
  jpn <- pol[pol$polity_code == "JPN-1952-2025", ]
  testthat::expect_equal(jpn$anchor_1961, 179)
  testthat::expect_equal(jpn$seam_1960_value, 175)
  testthat::expect_equal(jpn$peak_1961_1970, 218)
  testthat::expect_equal(jpn$mean_1961_1970, (179 + 218 + 125) / 3)
  testthat::expect_equal(jpn$post_mean, 3)
  testthat::expect_equal(jpn$post_median, 2)
  testthat::expect_equal(jpn$post_baseline, 3)
  testthat::expect_identical(jpn$n_post, 3L)
  testthat::expect_equal(jpn$drop_ratio_anchor, 3 / 179, tolerance = 1e-12)
  testthat::expect_equal(jpn$drop_ratio_peak, 3 / 218, tolerance = 1e-12)
  testthat::expect_equal(jpn$terrestrial_share, 3 / 179, tolerance = 1e-12)
  testthat::expect_equal(jpn$implied_terrestrial_1961, 3, tolerance = 1e-12)
  testthat::expect_equal(jpn$implied_marine_excess_1961, 176, tolerance = 1e-12)
  testthat::expect_equal(jpn$pre_1961_backcast_mass, 500)
  testthat::expect_identical(jpn$pre_1961_backcast_rows, 3L)
  testthat::expect_true(jpn$moratorium_collapse_flag)
  testthat::expect_identical(jpn$flag_reason, "anchor_and_peak")

  # Norway: flagged via peak_only (2.4 / 27.7 <= 0.25, while 2.4 / 4.8 = 0.50).
  nor <- pol[pol$polity_code == "NOR-1800-2025", ]
  testthat::expect_equal(nor$post_mean, 2.4)
  testthat::expect_equal(nor$drop_ratio_anchor, 0.5, tolerance = 1e-12)
  testthat::expect_equal(nor$drop_ratio_peak, 2.4 / 27.7, tolerance = 1e-12)
  testthat::expect_equal(nor$implied_marine_excess_1961, 2.4, tolerance = 1e-12)
  testthat::expect_equal(nor$pre_1961_backcast_mass, 9.0)
  testthat::expect_true(nor$moratorium_collapse_flag)
  testthat::expect_identical(nor$flag_reason, "peak_only")

  # France: unflagged, observed pre-1961 census row separated from proxy mass.
  fra <- pol[pol$polity_code == "FRA-1919-2025", ]
  testthat::expect_false(fra$moratorium_collapse_flag)
  testthat::expect_equal(fra$terrestrial_share, 1)
  testthat::expect_equal(fra$implied_marine_excess_1961, 0)
  testthat::expect_equal(fra$pre_1961_backcast_mass, 135)
  testthat::expect_equal(fra$pre_1961_observed_mass, 120)

  # Iceland: moderate drop (2.2 / 4.2 = 0.524 > 0.25), unflagged at default.
  isl <- pol[pol$polity_code == "ISL-1800-2025", ]
  testthat::expect_false(isl$moratorium_collapse_flag)
  testthat::expect_equal(isl$implied_marine_excess_1961, 0.7, tolerance = 1e-12)

  # Dissolved pre-1987 polity: never flagged, NA post stats.
  pak <- pol[pol$polity_code == "PAK-WP-1949-1971", ]
  testthat::expect_false(pak$moratorium_collapse_flag)
  testthat::expect_true(is.na(pak$post_baseline))
  testthat::expect_identical(pak$n_post, 0L)

  # Exact 1961 anchor decomposition identity across every observed polity.
  has_decomp <- !is.na(pol$implied_terrestrial_1961)
  testthat::expect_equal(
    pol$implied_terrestrial_1961[has_decomp] +
      pol$implied_marine_excess_1961[has_decomp],
    pol$anchor_1961[has_decomp],
    tolerance = 1e-12
  )

  # Exact conservation and monotonicity across all 4 regimes.
  comp <- res$policy_comparison
  testthat::expect_identical(
    comp$policy,
    c(
      "agriland",
      "post_moratorium_anchor",
      "no_backcast_flagged",
      "no_backcast_all"
    )
  )
  testthat::expect_equal(
    comp$unflagged_proxy_mass + comp$flagged_proxy_mass,
    comp$pre_1961_proxy_mass,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    comp$pre_1961_proxy_mass + comp$pre_1961_observed_mass,
    comp$pre_1961_total_mass,
    tolerance = 1e-12
  )
  testthat::expect_equal(comp$pre_1961_observed_mass, rep(120, 4L))
  testthat::expect_equal(comp$pre_1961_proxy_mass[4L], 0)
  testthat::expect_true(all(diff(comp$pre_1961_proxy_mass) <= 1e-12))

  # Exact numeric counterfactual values.
  exp_agr <- 500 + 9 + 135 + 9 + 2.9
  exp_post <- 500 * (3 / 179) + 9 * (2.4 / 4.8) + 135 + 9 + 2.9
  exp_no_fl <- 135 + 9 + 2.9
  testthat::expect_equal(
    comp$pre_1961_proxy_mass,
    c(exp_agr, exp_post, exp_no_fl, 0),
    tolerance = 1e-12
  )

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(pol, "polity_code")
  pointblank::expect_col_exists(pol, "implied_marine_excess_1961")
  pointblank::expect_col_vals_not_null(pol, "polity_code")
  pointblank::expect_col_vals_not_null(pol, "moratorium_collapse_flag")
  pointblank::expect_col_exists(comp, "policy")
  pointblank::expect_col_vals_in_set(
    comp,
    "policy",
    c(
      "agriland",
      "post_moratorium_anchor",
      "no_backcast_flagged",
      "no_backcast_all"
    )
  )
})

testthat::test_that("compare_meat_nes_policies reconciles rows, polities, and summary across every policy", {
  panel <- .mnp_fixture_panel()
  policies <- c(
    "agriland",
    "post_moratorium_anchor",
    "no_backcast_flagged",
    "no_backcast_all"
  )

  for (pol_nm in policies) {
    res <- whep::compare_meat_nes_policies(panel, policy = pol_nm)
    r <- res$rows
    comp_sel <- res$policy_comparison[res$policy_comparison$is_selected, ]
    summ <- res$summary

    testthat::expect_identical(nrow(comp_sel), 1L)
    testthat::expect_identical(comp_sel$policy, pol_nm)
    testthat::expect_identical(summ$selected_policy, pol_nm)

    # Row sum == polity sum == comparison row == summary.
    row_proxy_sum <- sum(r$value_adjusted[r$is_pre_1961_proxy])
    testthat::expect_equal(
      row_proxy_sum,
      sum(res$polities$pre_1961_policy_mass),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      row_proxy_sum,
      comp_sel$pre_1961_proxy_mass,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      row_proxy_sum,
      summ$selected_pre_1961_proxy_mass,
      tolerance = 1e-12
    )

    # Observed rows never move and are never omitted (Policy 8).
    obs_rows <- r[!r$is_pre_1961_proxy, ]
    testthat::expect_true(all(obs_rows$kept_row))
    testthat::expect_equal(obs_rows$delta_value, rep(0, nrow(obs_rows)))
    testthat::expect_true(all(obs_rows$method_meat_nes_backcast == "observed"))

    # Proxy rows carry active policy stamp and consistent kept/omitted counts.
    prx_rows <- r[r$is_pre_1961_proxy, ]
    testthat::expect_true(all(prx_rows$method_meat_nes_backcast == pol_nm))
    testthat::expect_identical(
      as.integer(sum(prx_rows$kept_row)),
      comp_sel$n_proxy_rows_kept
    )
    testthat::expect_identical(
      as.integer(sum(!prx_rows$kept_row)),
      comp_sel$n_proxy_rows_omitted
    )
  }
})

testthat::test_that("compare_meat_nes_policies supports median baseline, flag_on, allowlist, and area_code", {
  panel <- .mnp_fixture_panel()

  # Median baseline shifts Japan post_baseline from 3 to 2.
  res_med <- whep::compare_meat_nes_policies(
    panel,
    policy = "post_moratorium_anchor",
    baseline_stat = "median"
  )
  jpn_med <- res_med$polities[res_med$polities$polity_code == "JPN-1952-2025", ]
  testthat::expect_equal(jpn_med$post_baseline, 2)
  testthat::expect_equal(jpn_med$implied_marine_excess_1961, 177)
  testthat::expect_equal(
    jpn_med$pre_1961_policy_mass,
    500 * (2 / 179),
    tolerance = 1e-12
  )

  # flag_on = "anchor_only" unflags Norway (0.50 > 0.25) while keeping Japan.
  res_anc <- whep::compare_meat_nes_policies(
    panel,
    thresholds = list(flag_on = "anchor_only")
  )
  testthat::expect_identical(res_anc$summary$n_flagged, 1L)
  testthat::expect_false(
    res_anc$polities$moratorium_collapse_flag[
      res_anc$polities$polity_code == "NOR-1800-2025"
    ]
  )

  # Explicit flagged_polities override: growing France caps terrestrial_share at
  # 1, while pre-1987 PAK (NA post baseline) scales conservatively to 0.
  res_ov <- whep::compare_meat_nes_policies(
    panel,
    policy = "post_moratorium_anchor",
    thresholds = list(
      flagged_polities = c("FRA-1919-2025", "PAK-WP-1949-1971")
    )
  )
  testthat::expect_identical(res_ov$summary$n_flagged, 2L)
  fra_ov <- res_ov$polities[res_ov$polities$polity_code == "FRA-1919-2025", ]
  pak_ov <- res_ov$polities[
    res_ov$polities$polity_code == "PAK-WP-1949-1971",
  ]
  testthat::expect_identical(fra_ov$flag_reason, "override_list")
  testthat::expect_equal(fra_ov$policy_scale_factor, 1)
  testthat::expect_equal(fra_ov$pre_1961_policy_mass, 135)
  testthat::expect_equal(pak_ov$policy_scale_factor, 0)
  testthat::expect_equal(pak_ov$pre_1961_policy_mass, 0)

  # area_code fallback without polity_code or source, plus min_anchor_value.
  area_df <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~value,
    1959L, 110L,       "1166",          170,
    1960L, 110L,       "1166",          175,
    1961L, 110L,       "1166",          179,
    1987L, 110L,       "1166",          5,
    1961L, 49L,        "1166",          0.02,
    1987L, 49L,        "1166",          0
  )
  res_area <- whep::compare_meat_nes_policies(
    area_df,
    thresholds = list(min_anchor_value = 1)
  )
  testthat::expect_true("JPN-1952-2025" %in% res_area$polities$polity_code)
  testthat::expect_true(
    res_area$polities$moratorium_collapse_flag[
      res_area$polities$polity_code == "JPN-1952-2025"
    ]
  )
  testthat::expect_false(
    res_area$polities$moratorium_collapse_flag[
      res_area$polities$polity_code == "CUB-1800-2025"
    ]
  )

  # reporting_polity_code promotion when polity_code is absent.
  rep_df <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_prod_code, ~value,
    1960L, "JPN-1952-2025",        1166L,           175,
    1961L, "JPN-1952-2025",        1166L,           179,
    1987L, "JPN-1952-2025",        1166L,           2
  )
  res_rep <- whep::compare_meat_nes_policies(rep_df)
  testthat::expect_identical(res_rep$polities$polity_code, "JPN-1952-2025")
  testthat::expect_true(res_rep$polities$moratorium_collapse_flag)
})

testthat::test_that("compare_meat_nes_policies preserves whep_carry_access provenance", {
  panel <- .mnp_fixture_panel()
  res_pub <- whep::compare_meat_nes_policies(panel)
  for (tbl in res_pub) {
    testthat::expect_null(attr(tbl, "whep_access"))
  }

  restricted_in <- panel
  restricted_in$data_access <- "restricted"
  attr(restricted_in, "whep_access") <- "restricted"
  res_r <- whep::compare_meat_nes_policies(restricted_in)
  for (tbl in res_r) {
    testthat::expect_identical(attr(tbl, "whep_access"), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(tbl),
      class = "whep_restricted_publish"
    )
  }

  # Empty restricted input also preserves restricted provenance on all outputs.
  empty_r <- restricted_in[0L, , drop = FALSE]
  res_empty_r <- whep::compare_meat_nes_policies(empty_r)
  for (tbl in res_empty_r) {
    testthat::expect_identical(attr(tbl, "whep_access"), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(tbl),
      class = "whep_restricted_publish"
    )
  }
})

testthat::test_that("compare_meat_nes_policies handles empty, pre-only, and invalid inputs", {
  empty_in <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    value = numeric(),
    source = character()
  )
  res_empty <- whep::compare_meat_nes_policies(empty_in)
  testthat::expect_equal(nrow(res_empty$polities), 0L)
  testthat::expect_equal(nrow(res_empty$rows), 0L)
  testthat::expect_equal(nrow(res_empty$policy_comparison), 4L)
  testthat::expect_equal(nrow(res_empty$summary), 1L)
  testthat::expect_true(is.na(res_empty$summary$flagged_share_of_proxy))
  testthat::expect_true(all(is.na(
    res_empty$policy_comparison$retained_share_of_agriland
  )))

  # Non-matching item returns empty result cleanly.
  other_item <- tibble::tibble(
    year = 1961L,
    polity_code = "JPN-1952-2025",
    item_prod_code = 1176L,
    value = 10
  )
  testthat::expect_equal(
    nrow(whep::compare_meat_nes_policies(other_item)$polities),
    0L
  )

  # Pre-1961-only input stays unflagged and quantifies proxy mass cleanly.
  pre_only <- tibble::tibble(
    year = c(1959L, 1960L),
    polity_code = "JPN-1952-2025",
    item_prod_code = 1166L,
    value = c(100, 110),
    source = "SSM_pop"
  )
  res_pre <- whep::compare_meat_nes_policies(pre_only)
  testthat::expect_equal(nrow(res_pre$polities), 1L)
  testthat::expect_true(is.na(res_pre$polities$anchor_1961))
  testthat::expect_equal(res_pre$polities$pre_1961_backcast_mass, 210)
  testthat::expect_false(res_pre$polities$moratorium_collapse_flag)

  # Validation abort branches.
  testthat::expect_error(
    whep::compare_meat_nes_policies(list(year = 1961L)),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(tibble::tibble(
      year = 1961L,
      polity_code = "JPN-1952-2025"
    )),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(pre_only, policy = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(pre_only, baseline_stat = "mode"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(pre_only, item_code = NA_integer_),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(pre_only, thresholds = "bad"),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(pre_only, thresholds = list(0.25)),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(
      pre_only,
      thresholds = list(unknown_key = 1)
    ),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(
      pre_only,
      thresholds = list(collapse_ratio = 0)
    ),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(
      pre_only,
      thresholds = list(min_anchor_value = -1)
    ),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(
      pre_only,
      thresholds = list(post_window = c(2000L, 1987L))
    ),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(
      pre_only,
      thresholds = list(flagged_polities = c("JPN-1952-2025", NA_character_))
    ),
    class = "whep_error_meat_nes_policy"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(tibble::tibble(
      year = 1961L,
      item_prod_code = 1166L,
      value = 10
    )),
    class = "rlang_error"
  )

  mixed_units <- tibble::tibble(
    year = c(1961L, 1961L),
    polity_code = "JPN-1952-2025",
    item_prod_code = 1166L,
    unit = c("t", "An"),
    value = c(179, 500)
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(mixed_units),
    class = "rlang_error"
  )
})

testthat::test_that("compare_meat_nes_policies handles multi-row sums, zero post-baseline, anchor_only, and tie sorting", {
  panel <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
    # Polity A: multi-row 1960 (proxy + observed) and multi-row 1961 + complete post collapse to 0
    1960L, "AAA-1900-2025", 1166L,           "tonnes", 40,     "historical_SSM_pop",
    1960L, "AAA-1900-2025", 1166L,           "tonnes", 25,     "historical_census",
    1960L, "AAA-1900-2025", 1166L,           "tonnes", 10,     NA_character_,
    1961L, "AAA-1900-2025", 1166L,           "tonnes", 60,     "FAOSTAT_prod",
    1961L, "AAA-1900-2025", 1166L,           "tonnes", 40,     "FAOSTAT_prod",
    1987L, "AAA-1900-2025", 1166L,           "tonnes", 0,      "FAOSTAT_prod",
    # Polity B: anchor_1961 == 0, peak > 0, post collapse -> peak_only & NA terrestrial_share
    1960L, "BBB-1900-2025", 1166L,           "tonnes", 12,     "LUH2_agriland",
    1961L, "BBB-1900-2025", 1166L,           "tonnes", 0,      "FAOSTAT_prod",
    1965L, "BBB-1900-2025", 1166L,           "tonnes", 50,     "FAOSTAT_prod",
    1987L, "BBB-1900-2025", 1166L,           "tonnes", 5,      "FAOSTAT_prod",
    # Polity C: anchor_1961 collapses but 1962-1970 peak does NOT (tests anchor_only under anchor_or_peak)
    1960L, "CCC-1900-2025", 1166L,           "tonnes", 12,     "LUH2_agriland",
    1961L, "CCC-1900-2025", 1166L,           "tonnes", 100,    "FAOSTAT_prod",
    1965L, "CCC-1900-2025", 1166L,           "tonnes", 30,     "FAOSTAT_prod",
    1987L, "CCC-1900-2025", 1166L,           "tonnes", 20,     "FAOSTAT_prod",
    # Polities D & E: identical unflagged proxy mass & anchor for alphabetical tie-break
    1960L, "EEE-1900-2025", 1166L,           "tonnes", 5,      "LUH2_agriland",
    1961L, "EEE-1900-2025", 1166L,           "tonnes", 10,     "FAOSTAT_prod",
    1987L, "EEE-1900-2025", 1166L,           "tonnes", 10,     "FAOSTAT_prod",
    1960L, "DDD-1900-2025", 1166L,           "tonnes", 5,      "LUH2_agriland",
    1961L, "DDD-1900-2025", 1166L,           "tonnes", 10,     "FAOSTAT_prod",
    1987L, "DDD-1900-2025", 1166L,           "tonnes", 10,     "FAOSTAT_prod"
  )

  res <- whep::compare_meat_nes_policies(
    panel,
    policy = "post_moratorium_anchor",
    thresholds = list(pre_peak_window = c(1962L, 1970L))
  )
  pol <- res$polities

  # Flagged sorted first by descending proxy mass, then descending anchor, then alpha
  testthat::expect_identical(
    pol$polity_code,
    c(
      "AAA-1900-2025",
      "CCC-1900-2025",
      "BBB-1900-2025",
      "DDD-1900-2025",
      "EEE-1900-2025"
    )
  )

  p_a <- pol[pol$polity_code == "AAA-1900-2025", ]
  testthat::expect_equal(p_a$anchor_1961, 100)
  testthat::expect_equal(p_a$seam_1960_value, 40)
  testthat::expect_equal(p_a$pre_1961_backcast_mass, 40)
  testthat::expect_equal(p_a$pre_1961_observed_mass, 35)
  testthat::expect_equal(p_a$terrestrial_share, 0)
  testthat::expect_equal(p_a$implied_terrestrial_1961, 0)
  testthat::expect_equal(p_a$implied_marine_excess_1961, 100)
  testthat::expect_equal(p_a$pre_1961_policy_mass, 0)

  p_b <- pol[pol$polity_code == "BBB-1900-2025", ]
  testthat::expect_true(is.na(p_b$drop_ratio_anchor))
  testthat::expect_true(is.na(p_b$terrestrial_share))
  testthat::expect_true(p_b$moratorium_collapse_flag)
  testthat::expect_identical(p_b$flag_reason, "peak_only")
  testthat::expect_equal(p_b$policy_scale_factor, 0)

  p_c <- pol[pol$polity_code == "CCC-1900-2025", ]
  testthat::expect_true(p_c$moratorium_collapse_flag)
  testthat::expect_identical(p_c$flag_reason, "anchor_only")
  testthat::expect_equal(p_c$policy_scale_factor, 0.2, tolerance = 1e-12)

  # flag_on = "anchor_only" also stamps flag_reason == "anchor_only" on Japan
  res_ao <- whep::compare_meat_nes_policies(
    .mnp_fixture_panel(),
    thresholds = list(flag_on = "anchor_only")
  )
  jpn_ao <- res_ao$polities[res_ao$polities$polity_code == "JPN-1952-2025", ]
  testthat::expect_identical(jpn_ao$flag_reason, "anchor_only")
})

testthat::test_that("compare_meat_nes_policies enforces conservation, custom windows, units, and allowlists", {
  panel <- .mnp_fixture_panel()
  for (pol_nm in c(
    "agriland",
    "post_moratorium_anchor",
    "no_backcast_flagged",
    "no_backcast_all"
  )) {
    res <- whep::compare_meat_nes_policies(panel, policy = pol_nm)
    s <- res$summary
    comp <- res$policy_comparison

    testthat::expect_equal(
      s$flagged_pre_1961_proxy_mass + s$unflagged_pre_1961_proxy_mass,
      s$total_pre_1961_proxy_mass,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      s$selected_delta_vs_agriland,
      sum(res$polities$delta_pre_1961_mass),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      s$selected_delta_vs_agriland,
      sum(res$rows$delta_value),
      tolerance = 1e-12
    )
    testthat::expect_true(s$flagged_anchor_1961 <= s$total_anchor_1961)
    testthat::expect_true(s$flagged_marine_excess_1961 <= s$flagged_anchor_1961)
    testthat::expect_equal(
      comp$n_proxy_rows_kept + comp$n_proxy_rows_omitted,
      rep(sum(res$polities$pre_1961_backcast_rows), 4L)
    )
    testthat::expect_true(all(
      comp$n_proxy_rows_adjusted <= comp$n_proxy_rows_kept
    ))
  }

  # Force-flagged growing polity (scale == 1) is not counted as adjusted
  res_grow <- whep::compare_meat_nes_policies(
    panel,
    policy = "post_moratorium_anchor",
    thresholds = list(
      flagged_polities = c("", "FRA-1919-2025", "FRA-1919-2025")
    )
  )
  comp_pm <- res_grow$policy_comparison[
    res_grow$policy_comparison$policy == "post_moratorium_anchor",
  ]
  testthat::expect_identical(comp_pm$n_polities_affected, 0L)
  testthat::expect_identical(comp_pm$n_proxy_rows_adjusted, 0L)

  # Empty flagged_polities overrides automated screening to flag 0 polities
  res_none_fl <- whep::compare_meat_nes_policies(
    panel,
    thresholds = list(flagged_polities = character(0))
  )
  testthat::expect_identical(res_none_fl$summary$n_flagged, 0L)

  # Custom item_code, custom backcast_window, single-year post_window,
  # collapse_ratio = 1, and single non-tonnes unit
  custom_df <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value, ~source,
    1954L, "JPN-1952-2025", 1176L,           "t",   20,     "LUH2_agriland",
    1955L, "JPN-1952-2025", 1176L,           "t",   25,     "LUH2_agriland",
    1961L, "JPN-1952-2025", 1176L,           "t",   50,     "FAOSTAT_prod",
    1987L, "JPN-1952-2025", 1176L,           "t",   50,     "FAOSTAT_prod"
  )
  res_cust <- whep::compare_meat_nes_policies(
    custom_df,
    item_code = 1176L,
    thresholds = list(
      collapse_ratio = 1,
      backcast_window = c(1950L, 1955L),
      post_window = c(1987L, 1987L)
    )
  )
  testthat::expect_identical(res_cust$summary$item_code, 1176L)
  testthat::expect_equal(res_cust$polities$seam_1960_value, 25)
  testthat::expect_true(res_cust$polities$moratorium_collapse_flag)

  # 1961+-only input (0 proxy mass) yields NA shares, never NaN/Inf
  post_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
    1961L, "JPN-1952-2025", 1166L,           "tonnes", 179,    "FAOSTAT_prod",
    1987L, "JPN-1952-2025", 1166L,           "tonnes", 5,      "FAOSTAT_prod"
  )
  res_po <- whep::compare_meat_nes_policies(post_only)
  testthat::expect_equal(res_po$summary$total_pre_1961_proxy_mass, 0)
  testthat::expect_true(is.na(res_po$summary$flagged_share_of_proxy))
  testthat::expect_true(all(is.na(
    res_po$policy_comparison$pct_delta_vs_agriland
  )))
  testthat::expect_true(all(is.na(
    res_po$policy_comparison$retained_share_of_agriland
  )))
})

testthat::test_that("compare_meat_nes_policies filters NA/Inf rows, rejects blank polity_code, protects data.tables, and validates edge errors", {
  dirty <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,    ~source,
    1960L, "JPN-1952-2025", 1166L,           "tonnes", 100,       "LUH2_agriland",
    1960L, "JPN-1952-2025", 1166L,           "tonnes", NA_real_,  "LUH2_agriland",
    1960L, "JPN-1952-2025", 1166L,           "tonnes", Inf,       "LUH2_agriland",
    1960L, "JPN-1952-2025", 1166L,           "tonnes", -Inf,      "LUH2_agriland",
    1960L, "JPN-1952-2025", 1166L,           "tonnes", NaN,       "LUH2_agriland",
    NA,    "JPN-1952-2025", 1166L,           "tonnes", 50,        "LUH2_agriland",
    1960L, NA_character_,   1166L,           "tonnes", 50,        "LUH2_agriland",
    1961L, "JPN-1952-2025", 1166L,           "tonnes", 200,       "FAOSTAT_prod",
    1987L, "JPN-1952-2025", 1166L,           "tonnes", 10,        "FAOSTAT_prod"
  )
  res_dirty <- whep::compare_meat_nes_policies(dirty)
  testthat::expect_equal(nrow(res_dirty$polities), 1L)
  testthat::expect_equal(res_dirty$polities$pre_1961_backcast_mass, 100)
  testthat::expect_equal(nrow(res_dirty$rows), 3L)

  # Empty-string polity_code is rejected loudly by .ensure_polity_key()
  blank_pol <- tibble::tibble(
    year = 1960L,
    polity_code = "",
    item_prod_code = 1166L,
    value = 50
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(blank_pol),
    class = "whep_invalid_polity_key"
  )

  # All-non-finite rows collapse to empty result cleanly
  all_bad <- dirty[2:7, ]
  res_all_bad <- whep::compare_meat_nes_policies(all_bad)
  testthat::expect_equal(nrow(res_all_bad$polities), 0L)
  testthat::expect_equal(nrow(res_all_bad$rows), 0L)

  # data.table immutability and restricted provenance propagation
  dt_in <- data.table::as.data.table(.mnp_fixture_panel())
  dt_snap <- serialize(dt_in, NULL)
  res_dt <- whep::compare_meat_nes_policies(dt_in)
  testthat::expect_identical(serialize(dt_in, NULL), dt_snap)
  for (tbl in res_dt) {
    testthat::expect_s3_class(tbl, "tbl_df")
    testthat::expect_null(attr(tbl, ".internal.selfref"))
  }

  r_dt <- whep::whep_carry_access(
    data.table::copy(dt_in),
    whep::whep_carry_access(tibble::tibble(x = 1, data_access = "restricted"))
  )
  res_r_dt <- whep::compare_meat_nes_policies(r_dt)
  for (tbl in res_r_dt) {
    testthat::expect_s3_class(tbl, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_null(attr(tbl, ".internal.selfref"))
  }

  # Additional validation abort arms
  ok <- dirty[c(1L, 8L, 9L), ]
  for (bad_ic in list(1166.5, c(1166L, 1176L), Inf, "1166")) {
    testthat::expect_error(
      whep::compare_meat_nes_policies(ok, item_code = bad_ic),
      class = "whep_error_meat_nes_policy"
    )
  }
  testthat::expect_error(
    whep::compare_meat_nes_policies(
      ok,
      thresholds = list(collapse_ratio = 0.25, 0.5)
    ),
    class = "whep_error_meat_nes_policy"
  )
  for (bad_cr in list(1.1, -0.1, NA_real_, Inf, c(0.1, 0.2), "0.25")) {
    testthat::expect_error(
      whep::compare_meat_nes_policies(
        ok,
        thresholds = list(collapse_ratio = bad_cr)
      ),
      class = "whep_error_meat_nes_policy"
    )
  }
  for (bad_mav in list(NA_real_, Inf, c(0, 1), "0")) {
    testthat::expect_error(
      whep::compare_meat_nes_policies(
        ok,
        thresholds = list(min_anchor_value = bad_mav)
      ),
      class = "whep_error_meat_nes_policy"
    )
  }
  for (bad_win in list(1961L, c(1961.5, 1970), c(1961L, NA_integer_), "1961")) {
    testthat::expect_error(
      whep::compare_meat_nes_policies(
        ok,
        thresholds = list(pre_peak_window = bad_win)
      ),
      class = "whep_error_meat_nes_policy"
    )
    testthat::expect_error(
      whep::compare_meat_nes_policies(
        ok,
        thresholds = list(backcast_window = bad_win)
      ),
      class = "whep_error_meat_nes_policy"
    )
  }
  testthat::expect_error(
    whep::compare_meat_nes_policies(
      ok,
      thresholds = list(flag_on = "peak_only")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::compare_meat_nes_policies(
      ok,
      thresholds = list(flagged_polities = 110L)
    ),
    class = "whep_error_meat_nes_policy"
  )
})

testthat::test_that("compare_meat_nes_policies rejects out-of-range integer doubles cleanly without warnings", {
  ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
    1960L, "JPN-1952-2025", 1166L,           "tonnes", 100,    "LUH2_agriland",
    1961L, "JPN-1952-2025", 1166L,           "tonnes", 200,    "FAOSTAT_prod",
    1987L, "JPN-1952-2025", 1166L,           "tonnes", 10,     "FAOSTAT_prod"
  )
  ovf_vals <- c(
    3e9,
    -3e9,
    as.double(.Machine$integer.max) + 1,
    -as.double(.Machine$integer.max) - 1
  )

  for (bad_v in ovf_vals) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::compare_meat_nes_policies(ok, item_code = bad_v),
        class = "whep_error_meat_nes_policy"
      )
    )
    win <- if (bad_v > 0) c(1987, bad_v) else c(bad_v, 2000)
    for (w_nm in c("pre_peak_window", "post_window", "backcast_window")) {
      th <- stats::setNames(list(win), w_nm)
      testthat::expect_no_warning(
        testthat::expect_error(
          whep::compare_meat_nes_policies(ok, thresholds = th),
          class = "whep_error_meat_nes_policy"
        )
      )
    }
  }

  # Valid whole doubles inside 32-bit integer range remain identical to integers
  res_int <- whep::compare_meat_nes_policies(
    ok,
    item_code = 1166L,
    thresholds = list(
      pre_peak_window = c(1961L, 1970L),
      post_window = c(1987L, 2000L),
      backcast_window = c(1850L, 1960L)
    )
  )
  res_dbl <- whep::compare_meat_nes_policies(
    ok,
    item_code = 1166,
    thresholds = list(
      pre_peak_window = c(1961, 1970),
      post_window = c(1987, 2000),
      backcast_window = c(1850, 1960)
    )
  )
  testthat::expect_identical(res_dbl, res_int)
})
