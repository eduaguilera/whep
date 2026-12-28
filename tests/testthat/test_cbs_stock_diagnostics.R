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

# Extended offline accounting, schema, and edge-case coverage -----------------

test_that("accounting identities, quantiles, and volatility moments reconcile across all tables", {
  wide <- .stk_fixture_wide()
  res <- whep::diagnose_zero_stock_effect(wide, years = 1961L:1965L)

  # Exact row, series, supply, and stock conservation across all groupings
  s <- res$summary
  for (tbl in list(res$by_group, res$by_item, res$by_polity)) {
    expect_equal(sum(tbl$n_rows), s$n_rows)
    expect_equal(sum(tbl$n_nonzero_stock), s$n_nonzero_stock)
    expect_equal(
      sum(tbl$total_domestic_supply),
      s$total_domestic_supply,
      tolerance = 1e-12
    )
    expect_equal(
      sum(tbl$total_domestic_supply_zero),
      s$total_domestic_supply_zero,
      tolerance = 1e-12
    )
    expect_equal(
      sum(tbl$total_abs_shift),
      s$total_abs_shift,
      tolerance = 1e-12
    )
    expect_equal(
      sum(tbl$total_stock_addition),
      s$total_stock_addition,
      tolerance = 1e-12
    )
    expect_equal(
      sum(tbl$total_stock_withdrawal),
      s$total_stock_withdrawal,
      tolerance = 1e-12
    )
    expect_equal(
      sum(tbl$net_stock_variation),
      s$net_stock_variation,
      tolerance = 1e-12
    )
    expect_equal(sum(tbl$n_series), s$n_series)
    # Row-level stock accounting identities on every group/item/polity row
    expect_equal(
      tbl$total_domestic_supply_zero - tbl$total_domestic_supply,
      tbl$net_stock_variation,
      tolerance = 1e-12
    )
    expect_equal(
      tbl$total_stock_addition - tbl$total_stock_withdrawal,
      tbl$net_stock_variation,
      tolerance = 1e-12
    )
    expect_equal(
      tbl$total_stock_addition + tbl$total_stock_withdrawal,
      tbl$total_abs_shift,
      tolerance = 1e-12
    )
  }
  expect_equal(nrow(res$volatility), s$n_series)

  # Exact manual shift quantiles on summary
  sv_eff <- dplyr::coalesce(wide$stock_variation, 0)
  abs_sh <- abs(sv_eff)
  rel_sh <- abs_sh / wide$domestic_supply
  expect_equal(s$mean_abs_shift, mean(abs_sh), tolerance = 1e-12)
  expect_equal(s$median_abs_shift, stats::median(abs_sh), tolerance = 1e-12)
  expect_equal(
    s$p95_abs_shift,
    unname(stats::quantile(abs_sh, 0.95, names = FALSE)),
    tolerance = 1e-12
  )
  expect_equal(s$mean_rel_shift, mean(rel_sh), tolerance = 1e-12)
  expect_equal(s$median_rel_shift, stats::median(rel_sh), tolerance = 1e-12)
  expect_equal(
    s$p95_rel_shift,
    unname(stats::quantile(rel_sh, 0.95, names = FALSE)),
    tolerance = 1e-12
  )

  # Exact volatility moment identities on wheat series (2511)
  w_raw <- dplyr::filter(wide, .data$item_cbs_code == 2511L)
  w_vol <- dplyr::filter(res$volatility, .data$item_cbs_code == 2511L)
  ds_z <- w_raw$domestic_supply + w_raw$stock_variation
  expect_equal(
    w_vol$cv_ds_obs,
    stats::sd(w_raw$domestic_supply) / mean(w_raw$domestic_supply),
    tolerance = 1e-12
  )
  expect_equal(
    w_vol$cv_ds_zero,
    stats::sd(ds_z) / mean(ds_z),
    tolerance = 1e-12
  )
  expect_equal(
    w_vol$cv_prod,
    stats::sd(w_raw$production) / mean(w_raw$production),
    tolerance = 1e-12
  )
  expect_equal(
    w_vol$var_dlog_ds_obs,
    w_vol$sd_dlog_ds_obs^2,
    tolerance = 1e-12
  )
  expect_equal(
    w_vol$var_dlog_ds_zero,
    w_vol$sd_dlog_ds_zero^2,
    tolerance = 1e-12
  )
  expect_equal(
    w_vol$var_dlog_prod,
    w_vol$sd_dlog_prod^2,
    tolerance = 1e-12
  )

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_vals_not_null(res$summary, "stock_convention")
  pointblank::expect_col_vals_not_null(res$by_group, "item_group")
  pointblank::expect_col_vals_not_null(res$by_item, "item_cbs_code")
  pointblank::expect_col_vals_not_null(res$by_polity, "polity_code")
  pointblank::expect_col_exists(res$volatility, "stock_shock_slope")
})

test_that("argument, type, and schema validation guards reject malformed inputs", {
  wide <- .stk_fixture_wide()
  long <- .stk_wide_to_long(wide)

  for (bad_yr in list(NA_integer_, c(1961, Inf), "1961")) {
    expect_error(
      whep::diagnose_zero_stock_effect(wide, years = bad_yr),
      class = "whep_cbs_stock_diag_invalid_arg"
    )
  }
  for (bad_grp in list(c("Cat_1", "comm_group"), NA_character_, "   ", 1L)) {
    expect_error(
      whep::diagnose_zero_stock_effect(wide, group_col = bad_grp),
      class = "whep_cbs_stock_diag_invalid_arg"
    )
  }

  # items_full validation
  expect_error(
    whep::diagnose_zero_stock_effect(wide, items_full = "bad"),
    class = "whep_cbs_stock_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_zero_stock_effect(
      wide,
      items_full = dplyr::select(whep::items_full, -"Cat_1")
    ),
    class = "whep_cbs_stock_diag_missing_cols"
  )
  expect_error(
    whep::diagnose_zero_stock_effect(
      wide,
      items_full = dplyr::select(whep::items_full, -"item_cbs")
    ),
    class = "whep_cbs_stock_diag_missing_cols"
  )

  # items_full without Cat_1 succeeds when group_col is supplied explicitly
  items_no_cat <- dplyr::select(whep::items_full, -"Cat_1")
  res_nc <- whep::diagnose_zero_stock_effect(
    wide,
    years = 1961L:1965L,
    group_col = "comm_group",
    items_full = items_no_cat
  )
  expect_gt(nrow(res_nc$by_group), 0L)

  # Wide missing stock_withdrawal when only stock_addition is supplied
  wide_sa_only <- wide |>
    dplyr::mutate(
      stock_addition = pmax(dplyr::coalesce(stock_variation, 0), 0)
    ) |>
    dplyr::select(-"stock_variation")
  expect_error(
    whep::diagnose_zero_stock_effect(wide_sa_only, years = 1961L:1965L),
    class = "whep_cbs_stock_diag_missing_cols"
  )

  # Negative stock_withdrawal in wide aborts
  bad_sw <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_addition, ~stock_withdrawal,
    1961L, "ESP-1800-2025", 2511L,          100,              0,               -5
  )
  expect_error(
    whep::diagnose_zero_stock_effect(bad_sw, years = 1961L),
    class = "whep_cbs_stock_diag_invalid_stock"
  )

  # Long missing required columns or territorial key
  expect_error(
    whep::diagnose_zero_stock_effect(dplyr::select(long, -"year")),
    class = "whep_cbs_stock_diag_missing_cols"
  )
  expect_error(
    whep::diagnose_zero_stock_effect(dplyr::select(long, -"polity_code")),
    class = "whep_cbs_stock_diag_missing_cols"
  )

  # Non-numeric columns abort in both wide and long
  expect_error(
    whep::diagnose_zero_stock_effect(
      dplyr::mutate(wide, domestic_supply = as.character(.data$domestic_supply))
    ),
    class = "whep_cbs_stock_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_zero_stock_effect(
      dplyr::mutate(wide, stock_variation = as.character(.data$stock_variation))
    ),
    class = "whep_cbs_stock_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_zero_stock_effect(
      dplyr::mutate(long, value = as.character(.data$value))
    ),
    class = "whep_cbs_stock_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_zero_stock_effect(
      dplyr::mutate(long, item_cbs_code = as.character(.data$item_cbs_code))
    ),
    class = "whep_cbs_stock_diag_invalid_arg"
  )

  # Single consistent unit column passes cleanly
  one_unit <- dplyr::mutate(wide, unit = "tonnes")
  expect_no_error(
    whep::diagnose_zero_stock_effect(one_unit, years = 1961L:1965L)
  )
})

test_that("long-format stock variants, split columns, irrelevant elements, and geo keys work cleanly", {
  # Long split (stock_addition + stock_withdrawal) matches wide split identically
  wide_sp <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~stock_addition, ~stock_withdrawal, ~domestic_supply,
    1961L, "ESP-1800-2025", 2511L,          120,         20,              0,                 100,
    1962L, "ESP-1800-2025", 2511L,          80,          0,               20,                100,
    1963L, "ESP-1800-2025", 2511L,          110,         10,              NA_real_,          100,
    1964L, "ESP-1800-2025", 2511L,          90,          NA_real_,        10,                100,
    1965L, "ESP-1800-2025", 2511L,          100,         NA_real_,        NA_real_,          100
  )
  long_sp <- tidyr::pivot_longer(
    wide_sp,
    cols = c(
      "production",
      "stock_addition",
      "stock_withdrawal",
      "domestic_supply"
    ),
    names_to = "element",
    values_to = "value"
  ) |>
    dplyr::bind_rows(
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
        1961L, "ESP-1800-2025", 2511L,          "food",   95,
        1962L, "ESP-1800-2025", 2511L,          "feed",   5,
        1963L, "ESP-1800-2025", 2511L,          NA_character_, 999
      )
    )

  r_wsp <- whep::diagnose_zero_stock_effect(wide_sp, years = 1961L:1965L)
  r_lsp <- whep::diagnose_zero_stock_effect(long_sp, years = 1961L:1965L)
  for (nm in names(r_wsp)) {
    expect_equal(r_lsp[[nm]], r_wsp[[nm]], tolerance = 1e-12)
  }
  expect_equal(r_wsp$summary$n_nonzero_stock, 4L)
  expect_equal(r_wsp$summary$total_stock_addition, 30, tolerance = 1e-12)
  expect_equal(r_wsp$summary$total_stock_withdrawal, 30, tolerance = 1e-12)

  # Unsigned split ignores stock_convention = "withdrawal_positive"
  r_wsp_wdr <- whep::diagnose_zero_stock_effect(
    wide_sp,
    years = 1961L:1965L,
    stock_convention = "withdrawal_positive"
  )
  expect_equal(r_wsp_wdr$by_item, r_wsp$by_item, tolerance = 1e-12)

  # When both stock_variation and split cols are present, stock_variation wins
  both_cols <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_variation, ~stock_addition, ~stock_withdrawal,
    1961L, "ESP-1800-2025", 2511L,          100,              20,               0,               20
  )
  r_bc <- whep::diagnose_zero_stock_effect(
    both_cols,
    years = 1961L,
    stock_convention = "withdrawal_positive"
  )
  expect_equal(r_bc$summary$net_stock_variation, -20)
  expect_equal(r_bc$summary$total_domestic_supply_zero, 80)

  # Long with ONLY stock_addition, ONLY stock_withdrawal, NO stock, NO DS,
  # only irrelevant elements, and 1-row long
  long_sa <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    1961L, "ESP-1800-2025", 2511L,          "domestic_supply", 100,
    1961L, "ESP-1800-2025", 2511L,          "stock_addition",  15
  )
  expect_equal(
    whep::diagnose_zero_stock_effect(
      long_sa,
      years = 1961L
    )$summary$net_stock_variation,
    15
  )

  long_sw <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,            ~value,
    1961L, "ESP-1800-2025", 2511L,          "domestic_supply",   100,
    1961L, "ESP-1800-2025", 2511L,          "stock_withdrawal",  12
  )
  expect_equal(
    whep::diagnose_zero_stock_effect(
      long_sw,
      years = 1961L
    )$summary$net_stock_variation,
    -12
  )

  expect_error(
    whep::diagnose_zero_stock_effect(
      dplyr::mutate(long_sw, value = c(100, -5)),
      years = 1961L
    ),
    class = "whep_cbs_stock_diag_invalid_stock"
  )

  long_no_stk <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    1961L, "ESP-1800-2025", 2511L,          "domestic_supply", 100,
    1962L, "ESP-1800-2025", 2511L,          "domestic_supply", 120,
    1963L, "ESP-1800-2025", 2511L,          "domestic_supply", 90
  )
  r_nstk <- whep::diagnose_zero_stock_effect(long_no_stk, years = NULL)
  expect_equal(r_nstk$summary$n_nonzero_stock, 0L)
  expect_equal(r_nstk$volatility$buffer_ratio, 1, tolerance = 1e-12)

  # Single-row long (n_dt == 1L)
  r_1row <- whep::diagnose_zero_stock_effect(long_no_stk[1L, ], years = 1961L)
  expect_equal(r_1row$summary$n_rows, 1L)
  expect_equal(r_1row$summary$total_domestic_supply, 100)

  # Long with no domestic_supply or only irrelevant elements -> 0-row result
  long_nods <- dplyr::filter(long_sa, .data$element != "domestic_supply")
  long_irrel <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    1961L, "ESP-1800-2025", 2511L,          "food",   50
  )
  expect_equal(
    nrow(whep::diagnose_zero_stock_effect(long_nods, years = 1961L)$summary),
    0L
  )
  expect_equal(
    nrow(whep::diagnose_zero_stock_effect(long_irrel, years = 1961L)$summary),
    0L
  )

  # Long with reporting_polity_code and area_code matches native polity_code
  long_base <- .stk_wide_to_long(.stk_fixture_wide())
  long_rep <- dplyr::rename(long_base, reporting_polity_code = "polity_code")
  long_area <- long_base |>
    dplyr::mutate(
      area_code = dplyr::if_else(
        .data$polity_code == "ESP-1800-2025",
        203L,
        68L
      )
    ) |>
    dplyr::select(-"polity_code")
  r_lb <- whep::diagnose_zero_stock_effect(long_base, years = 1962L:1965L)
  r_lr <- whep::diagnose_zero_stock_effect(long_rep, years = 1962L:1965L)
  r_la <- whep::diagnose_zero_stock_effect(long_area, years = 1962L:1965L)
  expect_equal(r_lr$summary, r_lb$summary, tolerance = 1e-12)
  expect_equal(r_la$summary, r_lb$summary, tolerance = 1e-12)

  # Mock .ensure_polity_key() to verify delegation when polity_code is absent
  called <- new.env(parent = emptyenv())
  called$n <- 0L
  testthat::local_mocked_bindings(
    .ensure_polity_key = function(df) {
      called$n <- called$n + 1L
      dplyr::mutate(df, polity_code = "ESP-1800-2025")
    }
  )
  long_m <- dplyr::mutate(long_sa, area_code = 203L) |>
    dplyr::select(-"polity_code")
  r_m <- whep::diagnose_zero_stock_effect(long_m, years = 1961L)
  expect_equal(called$n, 1L)
  expect_identical(r_m$by_polity$polity_code, "ESP-1800-2025")

  # Wide without production/import/export computes shift metrics cleanly
  wide_min <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_variation,
    1961L, "ESP-1800-2025", 2511L,          100,              10,
    1962L, "ESP-1800-2025", 2511L,          90,               -10,
    1963L, "ESP-1800-2025", 2511L,          105,              5
  )
  r_min <- whep::diagnose_zero_stock_effect(wide_min, years = 1961L:1963L)
  expect_equal(r_min$summary$total_abs_shift, 25)
  expect_true(is.na(r_min$volatility$sd_diff_prod))
  expect_true(is.na(r_min$volatility$cv_prod))
  expect_true(is.na(r_min$volatility$passthrough_obs))
  expect_true(is.na(r_min$volatility$stock_shock_slope))
})

test_that("zero/negative supply, exact 20% threshold, non-finite rows, and short/constant series behave cleanly", {
  # Boundary cases: exact 20% shift (not > 20%), 20.01% (> 20%),
  # ds = 0 turning negative (-5 < 0 -> counts), already negative ds = -10
  # staying negative (-15 -> does NOT count as turning negative).
  edge_s <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_variation,
    1961L, "ESP-1800-2025", 2511L,          100,              20,
    1962L, "ESP-1800-2025", 2511L,          100,              20.01,
    1963L, "ESP-1800-2025", 2511L,          0,                -5,
    1964L, "ESP-1800-2025", 2511L,          -10,              -5
  )
  r_es <- whep::diagnose_zero_stock_effect(edge_s, years = 1961L:1964L)
  expect_equal(r_es$summary$n_shift_gt_20pct, 1L)
  expect_equal(r_es$summary$n_negative_zero_stock, 1L)

  # All non-positive domestic_supply -> all relative shifts NA
  all_np <- edge_s[3:4, ]
  r_np <- whep::diagnose_zero_stock_effect(all_np, years = 1963L:1964L)
  expect_true(is.na(r_np$summary$pooled_rel_shift))
  expect_true(is.na(r_np$summary$mean_rel_shift))
  expect_true(is.na(r_np$summary$median_rel_shift))
  expect_true(is.na(r_np$summary$p95_rel_shift))
  expect_true(is.na(r_np$volatility$cv_ds_obs))

  # Non-finite domestic_supply (NA/Inf/NaN): dropped when mixed, 0-row when all
  nonfin <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_variation,
    1961L, "ESP-1800-2025", 2511L,          NA_real_,         10,
    1962L, "ESP-1800-2025", 2511L,          Inf,              5,
    1963L, "ESP-1800-2025", 2511L,          NaN,              -5
  )
  expect_equal(
    nrow(whep::diagnose_zero_stock_effect(nonfin, years = 1961L:1963L)$summary),
    0L
  )
  mixed_nf <- dplyr::bind_rows(
    nonfin,
    tibble::tibble(
      year = 1964L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      domestic_supply = 100,
      stock_variation = 10
    )
  )
  r_mnf <- whep::diagnose_zero_stock_effect(mixed_nf, years = 1961L:1964L)
  expect_equal(r_mnf$summary$n_rows, 1L)
  expect_equal(r_mnf$summary$total_domestic_supply, 100)

  # 2-year series: n_pairs = 1 -> diff SDs are NA, but CVs (n_years = 2) are finite
  two_yr <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~stock_variation, ~domestic_supply,
    1961L, "ESP-1800-2025", 2511L,          100,         10,               90,
    1962L, "ESP-1800-2025", 2511L,          120,         -10,              130
  )
  r_2y <- whep::diagnose_zero_stock_effect(two_yr, years = 1961L:1962L)
  expect_equal(r_2y$volatility$n_years, 2L)
  expect_equal(r_2y$volatility$n_pairs, 1L)
  expect_true(is.na(r_2y$volatility$sd_diff_ds_obs))
  expect_true(is.na(r_2y$volatility$buffer_ratio))
  expect_true(is.finite(r_2y$volatility$cv_ds_obs))
  expect_true(is.finite(r_2y$volatility$cv_ds_zero))
  expect_true(is.finite(r_2y$volatility$cv_prod))

  # Non-positive ds_zero in middle year skips log-diff cleanly without NaN/Inf;
  # constant production yields NA pass-through without divide-by-zero.
  log_edge <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~stock_variation, ~domestic_supply,
    1961L, "ESP-1800-2025", 2511L,          100,         0,                100,
    1962L, "ESP-1800-2025", 2511L,          100,         -120,             100,
    1963L, "ESP-1800-2025", 2511L,          100,         20,               90,
    1964L, "ESP-1800-2025", 2511L,          100,         -15,              105,
    1965L, "ESP-1800-2025", 2511L,          100,         25,               85
  )
  r_le <- whep::diagnose_zero_stock_effect(log_edge, years = 1961L:1965L)
  expect_true(is.finite(r_le$volatility$sd_dlog_ds_zero))
  expect_true(is.finite(r_le$volatility$log_buffer_ratio))
  expect_true(is.na(r_le$volatility$passthrough_obs))
  expect_true(is.na(r_le$volatility$passthrough_zero))
  expect_true(is.na(r_le$volatility$stock_shock_slope))
})

test_that("unknown items, NA keys, varying groups, data.table immutability, restricted items_full, and private helpers work", {
  # Unknown item_cbs_code with input item_cbs fallback + NA polity_code/group
  unk_w <- tibble::tribble(
    ~year, ~polity_code,  ~item_cbs_code, ~item_cbs,      ~domestic_supply, ~stock_variation, ~production,
    1961L, NA_character_, 9999L,          "Custom Grain", 100,              10,               110,
    1962L, NA_character_, 9999L,          "Custom Grain", 90,               -10,              80,
    1963L, NA_character_, 9999L,          "Custom Grain", 110,              5,                115
  )
  unk_l <- tidyr::pivot_longer(
    unk_w,
    cols = c("domestic_supply", "stock_variation", "production"),
    names_to = "element",
    values_to = "value"
  )
  r_uw <- whep::diagnose_zero_stock_effect(unk_w, years = 1961L:1963L)
  r_ul <- whep::diagnose_zero_stock_effect(unk_l, years = 1961L:1963L)
  expect_equal(r_ul$by_item, r_uw$by_item, tolerance = 1e-12)
  expect_identical(r_uw$by_item$item_cbs, "Custom Grain")
  expect_true(is.na(r_uw$by_item$item_group))
  expect_true(is.na(r_uw$by_polity$polity_code))
  expect_equal(r_uw$by_polity$n_series, 1L)
  expect_true(is.finite(r_uw$volatility$buffer_ratio))

  # Varying custom group_col across years splits volatility series per group
  var_g <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_variation, ~tier,
    1961L, "ESP-1800-2025", 2511L,          100,              10,               "A",
    1962L, "ESP-1800-2025", 2511L,          110,              -5,               "A",
    1963L, "ESP-1800-2025", 2511L,          120,              5,                "B",
    1964L, "ESP-1800-2025", 2511L,          90,               -10,              "B"
  )
  r_vg <- whep::diagnose_zero_stock_effect(
    var_g,
    years = 1961L:1964L,
    group_col = "tier"
  )
  expect_equal(nrow(r_vg$volatility), 2L)
  expect_setequal(r_vg$volatility$item_group, c("A", "B"))
  expect_true(is.na(r_vg$by_item$item_group))

  # Caller data.table input is never mutated in place
  dt_in <- data.table::as.data.table(.stk_fixture_wide())
  dt_snap <- data.table::copy(dt_in)
  res_dt <- whep::diagnose_zero_stock_effect(dt_in, years = 1961L:1965L)
  expect_identical(dt_in, dt_snap)
  expect_equal(res_dt$summary$n_rows, nrow(dt_in))

  # Public cbs + restricted items_full propagates restricted access everywhere
  r_items <- whep::whep_carry_access(
    dplyr::mutate(whep::items_full, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  wide <- .stk_fixture_wide()
  res_ri <- whep::diagnose_zero_stock_effect(
    wide,
    years = 1961L:1965L,
    items_full = r_items
  )
  res_ri0 <- whep::diagnose_zero_stock_effect(
    wide[0L, ],
    years = 1961L:1965L,
    items_full = r_items
  )
  for (res in list(res_ri, res_ri0)) {
    for (tbl in res) {
      expect_identical(whep::whep_data_access(tbl), "restricted")
    }
  }

  # Direct private numerical helpers + empty volatility table
  expect_true(is.na(whep:::.cbs_stk_safe_div(10, 0)))
  expect_true(is.na(whep:::.cbs_stk_safe_div(10, -2)))
  expect_true(is.na(whep:::.cbs_stk_safe_div(10, NA_real_)))
  expect_equal(whep:::.cbs_stk_safe_div(10, 4), 2.5)
  expect_true(is.na(whep:::.cbs_stk_mean_fin(c(NA_real_, Inf, -Inf))))
  expect_equal(whep:::.cbs_stk_mean_fin(c(2, 4, NA_real_, Inf)), 3)
  expect_true(is.na(whep:::.cbs_stk_med_fin(c(NA_real_, NaN))))
  expect_equal(whep:::.cbs_stk_med_fin(c(1, 5, 10, NA_real_)), 5)
  expect_true(is.na(whep:::.cbs_stk_p95(c(NA_real_, Inf))))
  expect_equal(
    whep:::.cbs_stk_p95(c(0, 100)),
    95,
    tolerance = 1e-12
  )
  v0 <- whep:::.cbs_stk_volatility(whep:::.cbs_stk_empty_panel())
  expect_equal(nrow(v0), 0L)
  expect_true(all(c("buffer_ratio", "log_buffer_ratio") %in% names(v0)))
})

testthat::test_that("diagnose_zero_stock_effect and .cbs_stk_volatility guard NA year and NA item_cbs_code", {
  cbs_na_yr <- tibble::tibble(
    year = c(2010L, NA_integer_, 2011L, 2012L),
    polity_code = rep("ESP-1800-2025", 4L),
    item_cbs_code = rep(2511L, 4L),
    production = c(100, 110, 120, 130),
    import = c(10, 10, 10, 10),
    export = c(5, 5, 5, 5),
    stock_variation = c(5, 0, -5, 5),
    domestic_supply = c(100, 115, 130, 130),
    food = c(100, 115, 130, 130)
  )
  res_yr <- whep::diagnose_zero_stock_effect(cbs_na_yr, years = NULL)
  testthat::expect_type(res_yr, "list")
  testthat::expect_true("volatility" %in% names(res_yr))
  # Only (2010->2011) and (2011->2012) are consecutive: 2 pairs; NA year is not consecutive
  testthat::expect_identical(res_yr$volatility$n_pairs, 2L)
  testthat::expect_identical(res_yr$volatility$n_years, 4L)

  cbs_na_it <- tibble::tibble(
    year = c(2010L, 2011L, 2012L),
    polity_code = rep("ESP-1800-2025", 3L),
    item_cbs_code = c(NA_integer_, NA_integer_, 2511L),
    production = c(100, 110, 120),
    import = c(10, 10, 10),
    export = c(5, 5, 5),
    stock_variation = c(5, 0, -5),
    domestic_supply = c(100, 115, 130),
    food = c(100, 115, 130)
  )
  res_it <- whep::diagnose_zero_stock_effect(cbs_na_it, years = NULL)
  testthat::expect_type(res_it, "list")
  testthat::expect_true("volatility" %in% names(res_it))
  testthat::expect_identical(nrow(res_it$volatility), 2L)
  testthat::expect_identical(
    res_it$volatility$n_pairs[is.na(res_it$volatility$item_cbs_code)],
    1L
  )
})
