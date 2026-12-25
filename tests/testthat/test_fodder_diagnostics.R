# Offline tests for R/fodder_diagnostics.R (whep#1828)

test_that(".check_fodder_vs_arable catches tagged flat carry-back and arable excess", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,     ~source,
    1983L, "AUS-1901-2025", "645",           2003L,          "ha",  20744900,   "DM_yield_estimate_carried_backward",
    1984L, "AUS-1901-2025", "645",           2003L,          "ha",  20744900,   "DM_yield_estimate_carried_backward",
    1985L, "AUS-1901-2025", "645",           2003L,          "ha",  20744900,   "FAOSTAT_prod",
    1986L, "AUS-1901-2025", "645",           2003L,          "ha",  18430603,   "FAOSTAT_prod",
    1983L, "AUS-1901-2025", "15",            2511L,          "ha",  10000000,   "FAOSTAT_prod",
    1984L, "AUS-1901-2025", "15",            2511L,          "ha",  10500000,   "FAOSTAT_prod",
    1985L, "AUS-1901-2025", "15",            2511L,          "ha",  11000000,   "FAOSTAT_prod",
    1986L, "AUS-1901-2025", "15",            2511L,          "ha",  11500000,   "FAOSTAT_prod",
    1983L, "AUS-1901-2025", "645",           2003L,          "tonnes", 4e8,     "DM_yield_estimate_carried_backward"
  )
  arable <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1983L, "AUS-1901-2025", 15000000,
    1984L, "AUS-1901-2025", 16000000,
    1985L, "AUS-1901-2025", 19000000,
    1986L, "AUS-1901-2025", 20000000
  )

  res <- whep:::.check_fodder_vs_arable(
    prod,
    arable,
    min_flat_years = 2L
  )

  expect_named(res, c("arable_excess", "flat_backfills", "summary"))
  expect_equal(nrow(res$arable_excess), 4L)
  expect_equal(res$summary$n_polity_years_checked, 4L)
  expect_equal(res$summary$n_exceeds_arable, 3L)
  expect_equal(res$summary$n_polities_exceeds_arable, 1L)
  expect_equal(res$summary$n_exceeds_with_backfill, 2L)

  expected_excess <- (20744900 - 15000000) +
    (20744900 - 16000000) +
    (20744900 - 19000000)
  expect_equal(res$summary$total_fodder_excess_ha, expected_excess)
  expect_equal(
    res$summary$backfill_driven_excess_ha,
    (20744900 - 15000000) + (20744900 - 16000000)
  )
  expect_equal(res$summary$n_total_exceeds_arable, 4L)
  expect_equal(res$summary$n_triggered_by_fodder, 4L)

  expect_equal(nrow(res$flat_backfills), 1L)
  bf <- res$flat_backfills
  expect_equal(bf$polity_code, "AUS-1901-2025")
  expect_equal(bf$item_prod_code, "645")
  expect_equal(bf$first_year, 1983L)
  expect_equal(bf$last_carried_year, 1984L)
  expect_equal(bf$anchor_year, 1985L)
  expect_equal(bf$n_backfill_years, 2L)
  expect_equal(bf$anchor_ha, 20744900)
  expect_equal(bf$backfilled_ha_yr, 2 * 20744900)
  expect_equal(bf$detected_by, "both")

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      res$arable_excess,
      c(
        "year",
        "polity_code",
        "fodder_ha",
        "fodder_carried_back_ha",
        "non_fodder_arable_ha",
        "arable_ha",
        "fodder_excess_ha",
        "exceeds_arable"
      )
    )
    pointblank::expect_col_vals_not_null(
      res$flat_backfills,
      c("polity_code", "item_prod_code", "n_backfill_years", "backfilled_ha_yr")
    )
  }
})

test_that(".check_fodder_vs_arable catches tagged carry-back when pre-1961 rows precede it", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,     ~source,
    1959L, "AUS-1901-2025", "645",           2003L,          "ha",  18000000,   "LUH2_SSM_cropland",
    1960L, "AUS-1901-2025", "645",           2003L,          "ha",  19500000,   "LUH2_SSM_cropland",
    1961L, "AUS-1901-2025", "645",           2003L,          "ha",  20744900,   "DM_yield_estimate_carried_backward",
    1962L, "AUS-1901-2025", "645",           2003L,          "ha",  20744900,   "DM_yield_estimate_carried_backward",
    1963L, "AUS-1901-2025", "645",           2003L,          "ha",  20744900,   "FAOSTAT_prod",
    1964L, "AUS-1901-2025", "645",           2003L,          "ha",  19000000,   "FAOSTAT_prod"
  )
  arable <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1959L, "AUS-1901-2025", 13000000,
    1960L, "AUS-1901-2025", 13500000,
    1961L, "AUS-1901-2025", 14000000,
    1962L, "AUS-1901-2025", 14500000,
    1963L, "AUS-1901-2025", 15000000,
    1964L, "AUS-1901-2025", 20000000
  )

  res <- whep:::.check_fodder_vs_arable(prod, arable, min_flat_years = 2L)

  expect_equal(nrow(res$flat_backfills), 1L)
  expect_equal(res$flat_backfills$first_year, 1961L)
  expect_equal(res$flat_backfills$last_carried_year, 1962L)
  expect_equal(res$flat_backfills$anchor_year, 1963L)
  expect_equal(res$flat_backfills$n_backfill_years, 2L)
  expect_equal(res$summary$n_exceeds_arable, 5L)
  expect_equal(res$summary$n_exceeds_with_backfill, 2L)
})

test_that(".check_fodder_vs_arable does not misclassify carry-forward runs as carry-back", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,  ~source,
    1992L, "KAZ-1991-2025", "651",           2002L,          "ha",  453747,  "DM_yield_estimate_predecessor_split",
    1993L, "KAZ-1991-2025", "651",           2002L,          "ha",  453747,  "DM_yield_estimate_carried_forward",
    1994L, "KAZ-1991-2025", "651",           2002L,          "ha",  453747,  "DM_yield_estimate_carried_forward",
    1995L, "KAZ-1991-2025", "651",           2002L,          "ha",  453747,  "DM_yield_estimate_carried_forward",
    1996L, "KAZ-1991-2025", "651",           2002L,          "ha",  453747,  "DM_yield_estimate_carried_forward"
  )
  arable <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1992L, "KAZ-1991-2025", 35000000,
    1993L, "KAZ-1991-2025", 35000000,
    1994L, "KAZ-1991-2025", 35000000,
    1995L, "KAZ-1991-2025", 35000000,
    1996L, "KAZ-1991-2025", 35000000
  )

  res <- whep:::.check_fodder_vs_arable(prod, arable, min_flat_years = 3L)
  expect_equal(nrow(res$flat_backfills), 0L)
})

test_that(".check_fodder_vs_arable detects untagged flat leading runs when source is absent", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,
    1981L, "PRY-1938-2025", "651",           2002L,          "ha",  1557537,
    1982L, "PRY-1938-2025", "651",           2002L,          "ha",  1557537,
    1983L, "PRY-1938-2025", "651",           2002L,          "ha",  1557537,
    1984L, "PRY-1938-2025", "651",           2002L,          "ha",  1557537,
    1985L, "PRY-1938-2025", "651",           2002L,          "ha",  1557537,
    1986L, "PRY-1938-2025", "651",           2002L,          "ha",  1200000,
    1981L, "ESP-1978-2025", "641",           2001L,          "ha",  300000,
    1982L, "ESP-1978-2025", "641",           2001L,          "ha",  310000,
    1983L, "ESP-1978-2025", "641",           2001L,          "ha",  320000,
    1984L, "ESP-1978-2025", "641",           2001L,          "ha",  330000
  )
  arable <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1981L, "PRY-1938-2025", 1000000,
    1982L, "PRY-1938-2025", 1050000,
    1983L, "PRY-1938-2025", 1100000,
    1984L, "PRY-1938-2025", 1150000,
    1985L, "PRY-1938-2025", 1200000,
    1986L, "PRY-1938-2025", 1250000,
    1981L, "ESP-1978-2025", 15000000,
    1982L, "ESP-1978-2025", 15000000,
    1983L, "ESP-1978-2025", 15000000,
    1984L, "ESP-1978-2025", 15000000
  )

  res <- whep:::.check_fodder_vs_arable(prod, arable, min_flat_years = 3L)

  expect_equal(nrow(res$flat_backfills), 1L)
  expect_equal(res$flat_backfills$polity_code, "PRY-1938-2025")
  expect_equal(res$flat_backfills$anchor_year, 1985L)
  expect_equal(res$flat_backfills$n_backfill_years, 4L)
  expect_equal(res$flat_backfills$detected_by, "flat_run")
  expect_equal(res$summary$n_exceeds_arable, 5L)
  expect_equal(res$summary$n_exceeds_with_backfill, 0L)
})

test_that(".check_fodder_vs_arable excludes perennials and grass from arable crop total", {
  items_stub <- tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    2003L,          "Herbaceous",
    2511L,          "Herbaceous",
    2563L,          "Woody"
  )
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,   ~source,
    1980L, "ESP-1978-2025", "645",           2003L,          "ha",  200000,   "FAOSTAT_prod",
    1980L, "ESP-1978-2025", "15",            2511L,          "ha",  600000,   "FAOSTAT_prod",
    1980L, "ESP-1978-2025", "260",           2563L,          "ha",  5000000,  "FAOSTAT_prod",
    1980L, "ESP-1978-2025", "996",           3002L,          "ha",  4000000,  "EuropeAgriDB",
    1980L, "ESP-1978-2025", "3001",          3000L,          "ha",  9000000,  "LUH2_pasture"
  )
  arable <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1980L, "ESP-1978-2025", 1000000
  )

  res <- whep:::.check_fodder_vs_arable(
    prod,
    arable,
    fodder_cbs_codes = 2000:2003,
    items_prod_full = items_stub
  )

  row <- res$arable_excess
  expect_equal(row$fodder_ha, 200000)
  expect_equal(row$non_fodder_arable_ha, 600000)
  expect_equal(row$total_arable_crop_ha, 800000)
  expect_false(row$exceeds_arable)
  expect_false(row$total_exceeds_arable)
  expect_false(row$triggered_by_fodder)
})

test_that(".check_fodder_vs_arable handles empty, zero-arable, NA-arable, and clean inputs", {
  empty_prod <- tibble::tibble(
    year = integer(0),
    polity_code = character(0),
    item_prod_code = character(0),
    item_cbs_code = integer(0),
    unit = character(0),
    value = numeric(0),
    source = character(0)
  )
  empty_arable <- tibble::tibble(
    year = integer(0),
    polity_code = character(0),
    arable_ha = numeric(0)
  )

  res_empty <- whep:::.check_fodder_vs_arable(
    empty_prod,
    empty_arable,
    warn = TRUE
  )
  expect_equal(nrow(res_empty$arable_excess), 0L)
  expect_equal(nrow(res_empty$flat_backfills), 0L)
  expect_equal(res_empty$summary$n_exceeds_arable, 0L)

  prod_zero <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    1980L, "ISL-1944-2025", "645",           2003L,          "ha",  50000,  "FAOSTAT_prod",
    1981L, "ISL-1944-2025", "645",           2003L,          "ha",  52000,  "FAOSTAT_prod"
  )
  arable_zero <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1980L, "ISL-1944-2025", 0,
    1981L, "ISL-1944-2025", NA_real_
  )

  res_zero <- whep:::.check_fodder_vs_arable(prod_zero, arable_zero)
  expect_true(all(is.na(res_zero$arable_excess$fodder_arable_ratio)))
  expect_true(all(!res_zero$arable_excess$exceeds_arable))
  expect_equal(res_zero$summary$n_polity_years_checked, 0L)
})

test_that(".check_fodder_vs_arable emits structured warning when warn = TRUE", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    1984L, "AUS-1901-2025", "645",           2003L,          "ha",  20e6,   "DM_yield_estimate_carried_backward",
    1985L, "AUS-1901-2025", "645",           2003L,          "ha",  20e6,   "FAOSTAT_prod"
  )
  arable <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1984L, "AUS-1901-2025", 15e6,
    1985L, "AUS-1901-2025", 19e6
  )

  expect_warning(
    whep:::.check_fodder_vs_arable(prod, arable, warn = TRUE),
    class = "whep_warn_fodder_exceeds_arable"
  )
  expect_no_warning(
    whep:::.check_fodder_vs_arable(prod, arable, warn = FALSE)
  )
})

test_that(".check_fodder_vs_arable validates inputs and aborts with condition classes", {
  valid_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,
    1985L, "AUS-1901-2025", "645",           2003L,          "ha",  1000
  )
  valid_arable <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1985L, "AUS-1901-2025", 2000
  )

  expect_error(
    whep:::.check_fodder_vs_arable("not_a_df", valid_arable),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(valid_prod, "not_a_df"),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(
      dplyr::select(valid_prod, -"value"),
      valid_arable
    ),
    class = "whep_fodder_diag_missing_cols"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(
      valid_prod,
      dplyr::select(valid_arable, -"arable_ha")
    ),
    class = "whep_fodder_diag_missing_cols"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(
      valid_prod,
      valid_arable,
      min_flat_years = 1L
    ),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(valid_prod, valid_arable, warn = "yes"),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(
      valid_prod,
      valid_arable,
      fodder_cbs_codes = numeric(0)
    ),
    class = "whep_fodder_diag_invalid_arg"
  )
})
