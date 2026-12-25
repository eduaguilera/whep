# Offline fixture tests for CBS zero-stock diagnostic (whep#1093).
# Zero pin reads, zero network access.

.stk_fixture_wide <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export,
    ~stock_variation, ~domestic_supply,
    # Wheat (2511, Cereals): counter-cyclical stocks absorb 60% of harvest shock
    1961L, "ESP-1800-2025", 2511L,          120,         0,       0,
    12,               108,
    1962L, "ESP-1800-2025", 2511L,          80,          0,       0,
    -12,              92,
    1963L, "ESP-1800-2025", 2511L,          130,         0,       0,
    18,               112,
    1964L, "ESP-1800-2025", 2511L,          70,          0,       0,
    -18,              88,
    1965L, "ESP-1800-2025", 2511L,          110,         0,       0,
    6,                104,
    # Maize (2514, Cereals): pro-cyclical/noisy stocks amplify swings
    1961L, "FRA-1919-2025", 2514L,          100,         0,       0,
    -10,              110,
    1962L, "FRA-1919-2025", 2514L,          100,         0,       0,
    10,               90,
    1963L, "FRA-1919-2025", 2514L,          100,         0,       0,
    -15,              115,
    1964L, "FRA-1919-2025", 2514L,          100,         0,       0,
    15,               85,
    # Apples (2617, Fruits): perishable, zero stock variation
    1961L, "ESP-1800-2025", 2617L,          50,          0,       0,
    0,                50,
    1962L, "ESP-1800-2025", 2617L,          62,          0,       0,
    0,                62,
    1963L, "ESP-1800-2025", 2617L,          44,          0,       0,
    0,                44,
    1964L, "ESP-1800-2025", 2617L,          58,          0,       0,
    0,                58,
    1965L, "ESP-1800-2025", 2617L,          52,          0,       0,
    0,                52,
    # Tomatoes (2601, Vegetables): perishable, NA stock variation
    1961L, "FRA-1919-2025", 2601L,          40,          5,       5,
    NA_real_,         40,
    1962L, "FRA-1919-2025", 2601L,          48,          5,       5,
    NA_real_,         48,
    1963L, "FRA-1919-2025", 2601L,          36,          5,       5,
    NA_real_,         36,
    1964L, "FRA-1919-2025", 2601L,          44,          5,       5,
    NA_real_,         44
  )
}

.stk_wide_to_long <- function(wide) {
  elems <- c(
    "production",
    "import",
    "export",
    "stock_variation",
    "domestic_supply"
  )
  wide |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(elems),
      names_to = "element",
      values_to = "value"
    ) |>
    dplyr::filter(!(element == "stock_variation" & is.na(value)))
}

test_that("sign convention matches check_supply_use_balance and FAOSTAT old", {
  # Construct balanced CBS rows in get_wide_cbs() schema where total supply
  # (production + import + stock_withdrawal) equals total use (export + uses +
  # stock_addition), so domestic supply nets out stock_addition minus
  # stock_withdrawal.
  wide_split <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export,
    ~stock_addition, ~stock_withdrawal, ~domestic_supply, ~food, ~feed,
    ~seed, ~processing, ~other_uses,
    # Bumper harvest: 30 stored -> DS_obs = 100, DS_zero = 130 (+30%)
    1961L, "ESP-1800-2025", 2511L,          120,         10,      0,
    30,              0,                 100,              100,   0,
    0,     0,           0,
    # Normal year with stock draw: 20 drawn -> DS_obs = 100, DS_zero = 80 (-20%)
    1962L, "ESP-1800-2025", 2511L,          80,          0,       0,
    0,               20,                100,              100,   0,
    0,     0,           0,
    # Heavy export backed by stocks: 80 drawn -> DS_obs = 60, DS_zero = -20 (<0)
    1963L, "ESP-1800-2025", 2511L,          40,          0,       60,
    0,               80,                60,               60,    0,
    0,     0,           0,
    # Mild build: 5 stored -> DS_obs = 100, DS_zero = 105 (+5%)
    1964L, "ESP-1800-2025", 2511L,          105,         0,       0,
    5,               0,                 100,              100,   0,
    0,     0,           0
  )

  bal <- check_supply_use_balance(wide_split)
  expect_true(all(bal$balanced))

  wide_add <- wide_split |>
    dplyr::mutate(
      stock_variation = stock_addition - stock_withdrawal
    ) |>
    dplyr::select(-stock_addition, -stock_withdrawal)

  wide_wdr <- wide_split |>
    dplyr::mutate(
      stock_variation = stock_withdrawal - stock_addition
    ) |>
    dplyr::select(-stock_addition, -stock_withdrawal)

  expect_no_warning(
    res_split <- diagnose_zero_stock_effect(wide_split, years = 1961L:1964L)
  )
  expect_no_warning(
    res_add <- diagnose_zero_stock_effect(
      wide_add,
      years = 1961L:1964L,
      stock_convention = "addition_positive"
    )
  )
  expect_no_warning(
    res_wdr <- diagnose_zero_stock_effect(
      wide_wdr,
      years = 1961L:1964L,
      stock_convention = "withdrawal_positive"
    )
  )

  # Split, addition_positive, and withdrawal_positive must match identically
  # (aside from the recorded stock_convention label in summary).
  expect_equal(res_split$by_item, res_add$by_item, tolerance = 1e-12)
  expect_equal(res_add$by_item, res_wdr$by_item, tolerance = 1e-12)
  expect_equal(res_split$volatility, res_add$volatility, tolerance = 1e-12)
  expect_equal(res_add$volatility, res_wdr$volatility, tolerance = 1e-12)

  s <- res_add$summary
  expect_equal(s$stock_convention, "addition_positive")
  expect_equal(res_wdr$summary$stock_convention, "withdrawal_positive")
  expect_equal(s$n_rows, 4L)
  expect_equal(s$n_nonzero_stock, 4L)
  expect_equal(s$total_domestic_supply, 360, tolerance = 1e-12)
  # Exact counterfactual DS_zero = c(130, 80, -20, 105) -> sum = 295
  expect_equal(s$total_domestic_supply_zero, 295, tolerance = 1e-12)
  expect_equal(s$total_stock_addition, 35, tolerance = 1e-12)
  expect_equal(s$total_stock_withdrawal, 100, tolerance = 1e-12)
  expect_equal(s$net_stock_variation, -65, tolerance = 1e-12)
  expect_equal(s$total_abs_shift, 135, tolerance = 1e-12)
  expect_equal(s$pooled_rel_shift, 135 / 360, tolerance = 1e-12)
  # 1963 turns negative (-20 < 0); 1961 (30%) and 1963 (133%) exceed 20%
  expect_equal(s$n_negative_zero_stock, 1L)
  expect_equal(s$share_negative_zero_stock, 0.25, tolerance = 1e-12)
  expect_equal(s$n_shift_gt_20pct, 2L)
  expect_equal(s$share_shift_gt_20pct, 0.50, tolerance = 1e-12)
})

test_that("counter-cyclical, pro-cyclical, and perishable stock cases hold", {
  wide <- .stk_fixture_wide()
  res <- diagnose_zero_stock_effect(wide, years = 1961L:1965L)

  expect_named(
    res,
    c("summary", "by_group", "by_item", "by_polity", "volatility")
  )

  # Wheat (2511): stocks absorb 60% of harvest shock -> buffer_ratio == 0.4
  wheat <- res$volatility[res$volatility$item_cbs_code == 2511L, ]
  expect_equal(wheat$n_years, 5L)
  expect_equal(wheat$n_pairs, 4L)
  expect_lt(wheat$sd_diff_ds_obs, wheat$sd_diff_ds_zero)
  expect_equal(wheat$buffer_ratio, 0.4, tolerance = 1e-12)
  expect_lt(wheat$log_buffer_ratio, 1)
  expect_equal(wheat$passthrough_obs, 0.4, tolerance = 1e-12)
  expect_equal(wheat$passthrough_zero, 1.0, tolerance = 1e-12)
  expect_equal(wheat$stock_shock_slope, 0.6, tolerance = 1e-12)
  expect_equal(
    wheat$passthrough_zero - wheat$passthrough_obs,
    wheat$stock_shock_slope,
    tolerance = 1e-12
  )
  # Exact per-series shift total: |12|+|-12|+|18|+|-18|+|6| = 66
  wheat_item <- res$by_item[res$by_item$item_cbs_code == 2511L, ]
  expect_equal(wheat_item$total_abs_shift, 66, tolerance = 1e-12)
  expect_equal(
    abs(
      wheat_item$total_domestic_supply_zero - wheat_item$total_domestic_supply
    ),
    abs(wheat_item$net_stock_variation),
    tolerance = 1e-12
  )

  # Maize (2514): constant production, noisy stock swings -> sd_diff_ds_zero = 0
  # while sd_diff_ds_obs > 0 (buffer_ratio NA because zero denominator)
  maize <- res$volatility[res$volatility$item_cbs_code == 2514L, ]
  expect_equal(maize$sd_diff_ds_zero, 0, tolerance = 1e-12)
  expect_gt(maize$sd_diff_ds_obs, 0)
  expect_true(is.na(maize$buffer_ratio))

  # Pro-cyclical stocks with non-zero ds_zero variance yield buffer_ratio > 1
  pro_cyc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~stock_variation,
    ~domestic_supply,
    1961L, "FRA-1919-2025", 2514L,          110,         -10,
    120,
    1962L, "FRA-1919-2025", 2514L,          90,          10,
    80,
    1963L, "FRA-1919-2025", 2514L,          115,         -15,
    130,
    1964L, "FRA-1919-2025", 2514L,          85,          15,
    70
  )
  res_pro <- diagnose_zero_stock_effect(pro_cyc, years = 1961L:1964L)
  expect_equal(res_pro$volatility$buffer_ratio, 2.0, tolerance = 1e-12)
  expect_equal(res_pro$summary$n_series_buffered, 0L)
  expect_equal(res_pro$summary$share_buffered, 0, tolerance = 1e-12)

  # Perishables (Apples 2617, Tomatoes 2601): 0 shift and buffer_ratio == 1
  for (code in c(2617L, 2601L)) {
    it <- res$by_item[res$by_item$item_cbs_code == code, ]
    vl <- res$volatility[res$volatility$item_cbs_code == code, ]
    expect_equal(it$n_nonzero_stock, 0L)
    expect_equal(it$total_abs_shift, 0, tolerance = 1e-12)
    expect_equal(it$pooled_rel_shift, 0, tolerance = 1e-12)
    expect_equal(it$mean_rel_shift, 0, tolerance = 1e-12)
    expect_equal(it$n_negative_zero_stock, 0L)
    expect_equal(it$n_shift_gt_20pct, 0L)
    expect_equal(vl$buffer_ratio, 1, tolerance = 1e-12)
    expect_equal(vl$log_buffer_ratio, 1, tolerance = 1e-12)
    expect_equal(vl$stock_shock_slope, 0, tolerance = 1e-12)
    expect_equal(it$n_series_buffered, 0L)
  }

  # Cat_1 grouping places Wheat & Maize in Cereals, Apples in Fruits,
  # Tomatoes in Vegetables.
  expect_setequal(res$by_group$item_group, c("Cereals", "Fruits", "Vegetables"))
  expect_equal(res$by_group$item_group[1L], "Cereals")
  cer <- res$by_group[res$by_group$item_group == "Cereals", ]
  expect_equal(cer$n_series_nonzero_stock, 2L)
  expect_equal(cer$median_buffer_nonzero, 0.4, tolerance = 1e-12)
  expect_equal(cer$share_buffered_nonzero, 1.0, tolerance = 1e-12)
  fru <- res$by_group[res$by_group$item_group == "Fruits", ]
  expect_equal(fru$n_series_nonzero_stock, 0L)
  expect_true(is.na(fru$median_buffer_nonzero))
})

test_that("wide and long CBS inputs produce identical results", {
  wide <- .stk_fixture_wide()
  long <- .stk_wide_to_long(wide)

  res_w <- diagnose_zero_stock_effect(wide, years = 1961L:1965L)
  res_l <- diagnose_zero_stock_effect(long, years = 1961L:1965L)

  for (nm in names(res_w)) {
    expect_equal(res_l[[nm]], res_w[[nm]], tolerance = 1e-12)
  }
})

test_that("native polity_code, reporting_polity_code, and area_code match", {
  wide_pol <- .stk_fixture_wide()
  wide_rep <- wide_pol |>
    dplyr::rename(reporting_polity_code = polity_code)
  wide_area <- wide_pol |>
    dplyr::mutate(
      area_code = dplyr::if_else(polity_code == "ESP-1800-2025", 203L, 68L)
    ) |>
    dplyr::select(-polity_code)

  res_pol <- diagnose_zero_stock_effect(wide_pol, years = 1962L:1965L)
  res_rep <- diagnose_zero_stock_effect(wide_rep, years = 1962L:1965L)
  res_area <- diagnose_zero_stock_effect(wide_area, years = 1962L:1965L)

  for (nm in names(res_pol)) {
    expect_equal(res_rep[[nm]], res_pol[[nm]], tolerance = 1e-12)
    expect_equal(res_area[[nm]], res_pol[[nm]], tolerance = 1e-12)
  }
  expect_setequal(
    res_area$by_polity$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )
})

test_that("non-contiguous years skip multi-year jumps and filter cleanly", {
  gapped <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~stock_variation,
    ~domestic_supply,
    1961L, "ESP-1800-2025", 2511L,          100,         10,
    90,
    1962L, "ESP-1800-2025", 2511L,          110,         5,
    105,
    # 2-year gap: 1962 -> 1965 must NOT be treated as an annual difference
    1965L, "ESP-1800-2025", 2511L,          500,         0,
    500,
    1966L, "ESP-1800-2025", 2511L,          520,         10,
    510,
    1967L, "ESP-1800-2025", 2511L,          480,         -10,
    490,
    # Out-of-window row ignored when years = 1961:1967
    1985L, "ESP-1800-2025", 2511L,          999,         99,
    900
  )

  res <- diagnose_zero_stock_effect(gapped, years = 1961L:1967L)
  expect_equal(res$summary$n_rows, 5L)
  expect_equal(res$summary$year_max, 1967L)
  expect_equal(res$volatility$n_years, 5L)
  expect_equal(res$volatility$n_pairs, 3L)

  # Manual SD over the 3 consecutive pairs:
  # ds_obs  = (90, 105, 500, 510, 490) -> diffs (15, 10, -20)
  # ds_zero = (100, 110, 500, 520, 480) -> diffs (10, 20, -40)
  expect_equal(
    res$volatility$sd_diff_ds_obs,
    stats::sd(c(15, 10, -20)),
    tolerance = 1e-12
  )
  expect_equal(
    res$volatility$sd_diff_ds_zero,
    stats::sd(c(10, 20, -40)),
    tolerance = 1e-12
  )

  res_all <- diagnose_zero_stock_effect(gapped, years = NULL)
  expect_equal(res_all$summary$n_rows, 6L)
  expect_equal(res_all$summary$year_max, 1985L)
})

test_that("custom group_col works from items_full and from cbs", {
  wide <- .stk_fixture_wide()

  res_cg <- diagnose_zero_stock_effect(
    wide,
    years = 1961L:1965L,
    group_col = "comm_group"
  )
  expect_setequal(
    res_cg$by_group$item_group,
    c("Cereals", "Vegetables, fruit, nuts, pulses, spices")
  )

  wide_tier <- wide |>
    dplyr::mutate(
      storage_tier = dplyr::if_else(
        item_cbs_code %in% c(2511L, 2514L),
        "storable",
        "perishable"
      )
    )
  long_tier <- .stk_wide_to_long(
    dplyr::select(wide_tier, -storage_tier)
  ) |>
    dplyr::left_join(
      dplyr::distinct(wide_tier, item_cbs_code, storage_tier),
      by = "item_cbs_code"
    )

  res_wt <- diagnose_zero_stock_effect(
    wide_tier,
    years = 1961L:1965L,
    group_col = "storage_tier"
  )
  res_lt <- diagnose_zero_stock_effect(
    long_tier,
    years = 1961L:1965L,
    group_col = "storage_tier"
  )
  expect_equal(res_lt$by_group, res_wt$by_group, tolerance = 1e-12)
  expect_setequal(res_wt$by_group$item_group, c("storable", "perishable"))

  # Polity-level grouping spanning one item across two groups sets
  # by_item$item_group to NA instead of picking one arbitrarily.
  wide_inc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_variation,
    ~income_grp,
    1961L, "ESP-1800-2025", 2511L,          100,              10,
    "middle",
    1961L, "FRA-1919-2025", 2511L,          200,              20,
    "high"
  )
  res_inc <- diagnose_zero_stock_effect(
    wide_inc,
    years = 1961L,
    group_col = "income_grp"
  )
  expect_setequal(res_inc$by_group$item_group, c("high", "middle"))
  expect_true(is.na(res_inc$by_item$item_group))
})

test_that("empty inputs and non-overlapping years return typed 0-row tibbles", {
  wide <- .stk_fixture_wide()
  long <- .stk_wide_to_long(wide)

  res_ew <- diagnose_zero_stock_effect(wide[0L, ], years = 1961L:1980L)
  res_el <- diagnose_zero_stock_effect(long[0L, ], years = 1961L:1980L)
  res_no <- diagnose_zero_stock_effect(wide, years = 1990L:1995L)

  for (res in list(res_ew, res_el, res_no)) {
    expect_named(
      res,
      c("summary", "by_group", "by_item", "by_polity", "volatility")
    )
    for (tbl in res) {
      expect_s3_class(tbl, "tbl_df")
      expect_equal(nrow(tbl), 0L)
    }
  }
  expect_identical(res_ew, res_el)

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(res_ew$summary, "pooled_rel_shift")
  pointblank::expect_col_exists(res_ew$by_group, "median_buffer_ratio")
  pointblank::expect_col_exists(res_ew$volatility, "buffer_ratio")
  pointblank::expect_col_exists(res_ew$volatility, "log_buffer_ratio")
})

test_that("invalid inputs, missing columns, duplicates, and mixed units fail", {
  wide <- .stk_fixture_wide()
  long <- .stk_wide_to_long(wide)

  expect_error(
    diagnose_zero_stock_effect("not_a_df"),
    class = "whep_cbs_stock_diag_invalid_arg"
  )
  expect_error(
    diagnose_zero_stock_effect(wide, years = integer()),
    class = "whep_cbs_stock_diag_invalid_arg"
  )
  expect_error(
    diagnose_zero_stock_effect(wide, years = c(1961.5, 1962)),
    class = "whep_cbs_stock_diag_invalid_arg"
  )
  expect_error(
    diagnose_zero_stock_effect(wide, group_col = "does_not_exist"),
    class = "whep_cbs_stock_diag_invalid_arg"
  )
  expect_error(
    diagnose_zero_stock_effect(wide, group_col = ""),
    class = "whep_cbs_stock_diag_invalid_arg"
  )
  expect_error(
    diagnose_zero_stock_effect(wide, stock_convention = "bad_sign")
  )
  expect_error(
    diagnose_zero_stock_effect(dplyr::select(wide, -domestic_supply)),
    class = "whep_cbs_stock_diag_missing_cols"
  )
  expect_error(
    diagnose_zero_stock_effect(dplyr::select(wide, -stock_variation)),
    class = "whep_cbs_stock_diag_missing_cols"
  )
  expect_error(
    diagnose_zero_stock_effect(dplyr::select(wide, -polity_code)),
    class = "whep_cbs_stock_diag_missing_cols"
  )
  expect_error(
    diagnose_zero_stock_effect(dplyr::bind_rows(wide, wide[1L, ])),
    class = "whep_cbs_stock_diag_duplicate_keys"
  )
  expect_error(
    diagnose_zero_stock_effect(dplyr::bind_rows(long, long[1L, ])),
    class = "whep_cbs_stock_diag_duplicate_keys"
  )

  # Negative unsigned stock_addition aborts loudly
  bad_split <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_addition,
    ~stock_withdrawal,
    1961L, "ESP-1800-2025", 2511L,          100,              -5,
    0
  )
  expect_error(
    diagnose_zero_stock_effect(bad_split, years = 1961L),
    class = "whep_cbs_stock_diag_invalid_stock"
  )

  # Mixed units abort loudly
  mixed_u <- dplyr::mutate(
    wide,
    unit = dplyr::if_else(year == 1961L, "1000 tonnes", "tonnes")
  )
  expect_error(diagnose_zero_stock_effect(mixed_u), "mixes 2 units")
})

test_that("diagnose_zero_stock_effect preserves restricted provenance without selfref", {
  wide <- .stk_fixture_wide()
  r_wide <- whep::whep_carry_access(
    dplyr::mutate(wide, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  r_long <- whep::whep_carry_access(
    dplyr::mutate(.stk_wide_to_long(wide), data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  res_w <- diagnose_zero_stock_effect(r_wide, years = 1961L:1965L)
  res_l <- diagnose_zero_stock_effect(r_long, years = 1961L:1965L)
  res_e <- diagnose_zero_stock_effect(r_wide[0L, ], years = 1961L:1965L)

  for (res in list(res_w, res_l, res_e)) {
    for (tbl in res) {
      expect_s3_class(tbl, "whep_restricted_tbl")
      expect_identical(whep::whep_data_access(tbl), "restricted")
      expect_null(attr(tbl, ".internal.selfref"))
    }
  }

  # Single-year series returns NA volatility moments cleanly
  one_yr <- wide[wide$year == 1961L & wide$item_cbs_code == 2511L, ]
  res_one <- diagnose_zero_stock_effect(one_yr, years = 1961L)
  expect_equal(res_one$volatility$n_years, 1L)
  expect_equal(res_one$volatility$n_pairs, 0L)
  expect_true(is.na(res_one$volatility$sd_diff_ds_obs))
  expect_true(is.na(res_one$volatility$cv_ds_obs))
  expect_null(attr(res_one$volatility, ".internal.selfref"))
})
