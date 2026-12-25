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
