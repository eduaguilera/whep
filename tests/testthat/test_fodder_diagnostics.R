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
  expect_error(
    whep:::.check_fodder_vs_arable(
      valid_prod,
      valid_arable,
      fodder_cbs_codes = c(2003, NA_real_)
    ),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(
      valid_prod,
      valid_arable,
      fodder_cbs_codes = "2003"
    ),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(
      valid_prod,
      valid_arable,
      min_flat_years = 2.5
    ),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(
      valid_prod,
      valid_arable,
      min_flat_years = Inf
    ),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(
      valid_prod,
      valid_arable,
      min_flat_years = c(2L, 3L)
    ),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(valid_prod, valid_arable, warn = NA),
    class = "whep_fodder_diag_invalid_arg"
  )
  expect_error(
    whep:::.check_fodder_vs_arable(
      valid_prod,
      valid_arable,
      warn = c(TRUE, FALSE)
    ),
    class = "whep_fodder_diag_invalid_arg"
  )
})

test_that(".check_fodder_vs_arable satisfies partition, summary, order, and idempotency invariants", {
  prod_quad <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    # Q1: fodder > arable with partial carry-back (carried_back < excess)
    1980L, "AUS-1901-2025", "645",           2003L,          "ha",  300,    "DM_yield_estimate_carried_backward",
    1980L, "AUS-1901-2025", "641",           2001L,          "ha",  900,    "FAOSTAT_prod",
    1980L, "AUS-1901-2025", "15",            2511L,          "ha",  200,    "FAOSTAT_prod",
    # Q2: fodder <= arable, non_fodder <= arable, total > arable (triggered_by_fodder)
    1980L, "ESP-1978-2025", "645",           2003L,          "ha",  600,    "FAOSTAT_prod",
    1980L, "ESP-1978-2025", "15",            2511L,          "ha",  700,    "FAOSTAT_prod",
    # Q3: non_fodder > arable already (total_exceeds = TRUE, triggered_by_fodder = FALSE)
    1980L, "FRA-1958-2025", "645",           2003L,          "ha",  300,    "FAOSTAT_prod",
    1980L, "FRA-1958-2025", "15",            2511L,          "ha",  1200,   "FAOSTAT_prod",
    # Q4: clean polity-year within arable ceiling
    1980L, "CAN-1949-2025", "645",           2003L,          "ha",  200,    "FAOSTAT_prod",
    1980L, "CAN-1949-2025", "15",            2511L,          "ha",  300,    "FAOSTAT_prod",
    # Q5: missing arable_land entry
    1980L, "PRY-1938-2025", "645",           2003L,          "ha",  400,    "FAOSTAT_prod"
  )
  arable_quad <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1980L, "AUS-1901-2025", 700,
    1980L, "ESP-1978-2025", 1000,
    1980L, "FRA-1958-2025", 1000,
    1980L, "CAN-1949-2025", 1000
  )

  res_quad <- whep:::.check_fodder_vs_arable(
    prod_quad,
    arable_quad,
    min_flat_years = 2L
  )
  ex_tbl <- res_quad$arable_excess
  sum_tbl <- res_quad$summary

  # Exact row-level algebraic invariants
  expect_equal(
    ex_tbl$total_arable_crop_ha,
    ex_tbl$fodder_ha + ex_tbl$non_fodder_arable_ha
  )
  expect_true(all(
    ex_tbl$carried_back_share >= 0 & ex_tbl$carried_back_share <= 1
  ))

  checked_rows <- dplyr::filter(
    ex_tbl,
    !is.na(.data$arable_ha) & .data$arable_ha > 0
  )
  expect_equal(nrow(checked_rows), 4L)
  expect_equal(
    checked_rows$fodder_arable_ratio,
    checked_rows$fodder_ha / checked_rows$arable_ha
  )
  expect_equal(
    checked_rows$fodder_excess_ha,
    pmax(0, checked_rows$fodder_ha - checked_rows$arable_ha)
  )
  expect_equal(
    checked_rows$total_excess_ha,
    pmax(0, checked_rows$total_arable_crop_ha - checked_rows$arable_ha)
  )
  expect_true(all(
    checked_rows$total_excess_ha >= checked_rows$fodder_excess_ha
  ))
  expect_true(all(
    !checked_rows$exceeds_arable | checked_rows$total_exceeds_arable
  ))
  expect_true(all(
    !checked_rows$triggered_by_fodder | checked_rows$total_exceeds_arable
  ))

  # Quadrant-specific flags
  q_flag <- function(pol, col) {
    ex_tbl[[col]][match(pol, ex_tbl$polity_code)]
  }
  expect_true(q_flag("AUS-1901-2025", "exceeds_arable"))
  expect_false(q_flag("ESP-1978-2025", "exceeds_arable"))
  expect_true(q_flag("ESP-1978-2025", "total_exceeds_arable"))
  expect_true(q_flag("ESP-1978-2025", "triggered_by_fodder"))
  expect_true(q_flag("FRA-1958-2025", "total_exceeds_arable"))
  expect_false(q_flag("FRA-1958-2025", "triggered_by_fodder"))
  expect_false(q_flag("CAN-1949-2025", "total_exceeds_arable"))
  expect_true(is.na(q_flag("PRY-1938-2025", "arable_ha")))
  expect_true(is.na(q_flag("PRY-1938-2025", "fodder_excess_ha")))
  expect_false(q_flag("PRY-1938-2025", "exceeds_arable"))

  # Summary conservation and pmin() backfill attribution capping
  expect_equal(sum_tbl$n_polity_years_checked, 4L)
  expect_equal(sum_tbl$n_exceeds_arable, 1L)
  expect_equal(sum_tbl$n_exceeds_with_backfill, 1L)
  expect_equal(sum_tbl$total_fodder_excess_ha, 500)
  expect_equal(sum_tbl$backfill_driven_excess_ha, 500)
  expect_equal(sum_tbl$backfill_attrib_excess_ha, 300)
  expect_lte(
    sum_tbl$backfill_attrib_excess_ha,
    sum_tbl$backfill_driven_excess_ha
  )
  expect_lte(
    sum_tbl$backfill_driven_excess_ha,
    sum_tbl$total_fodder_excess_ha
  )
  expect_lte(sum_tbl$n_exceeds_with_backfill, sum_tbl$n_exceeds_arable)
  expect_lte(sum_tbl$n_exceeds_arable, sum_tbl$n_total_exceeds_arable)
  expect_lte(sum_tbl$n_total_exceeds_arable, sum_tbl$n_polity_years_checked)
  expect_equal(
    sum_tbl$total_backfilled_ha_yr,
    sum(res_quad$flat_backfills$backfilled_ha_yr)
  )

  # Row-order invariance and idempotency
  res_shuf <- whep:::.check_fodder_vs_arable(
    prod_quad[rev(seq_len(nrow(prod_quad))), ],
    arable_quad[rev(seq_len(nrow(arable_quad))), ],
    min_flat_years = 2L
  )
  res_again <- whep:::.check_fodder_vs_arable(
    prod_quad,
    arable_quad,
    min_flat_years = 2L
  )
  expect_identical(res_shuf, res_quad)
  expect_identical(res_again, res_quad)
})

test_that(".check_fodder_vs_arable flat_backfills handles monotonicity, branches, and tolerances", {
  prod_mono <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,     ~source,
    # Series A: untagged 3-year flat run + anchor + change (n_bf = 3)
    1980L, "PRY-1938-2025", "651",           2002L,          "ha",  1000,       "FAOSTAT_prod",
    1981L, "PRY-1938-2025", "651",           2002L,          "ha",  1000,       "FAOSTAT_prod",
    1982L, "PRY-1938-2025", "651",           2002L,          "ha",  1000,       "FAOSTAT_prod",
    1983L, "PRY-1938-2025", "651",           2002L,          "ha",  1000,       "FAOSTAT_prod",
    1984L, "PRY-1938-2025", "651",           2002L,          "ha",  900,        "FAOSTAT_prod",
    # Series B: untagged all-flat 4-year series (anchor_year = NA, n_bf = 3)
    1980L, "ARG-1861-2025", "645",           2003L,          "ha",  500,        "FAOSTAT_prod",
    1981L, "ARG-1861-2025", "645",           2003L,          "ha",  500,        "FAOSTAT_prod",
    1982L, "ARG-1861-2025", "645",           2003L,          "ha",  500,        "FAOSTAT_prod",
    1983L, "ARG-1861-2025", "645",           2003L,          "ha",  500,        "FAOSTAT_prod",
    # Series C: tagged non-flat carry-back (detected_by = "source_tag")
    1980L, "BRA-1889-2025", "645",           2003L,          "ha",  100,        "DM_yield_estimate_carried_backward",
    1981L, "BRA-1889-2025", "645",           2003L,          "ha",  120,        "DM_yield_estimate_carried_backward",
    1982L, "BRA-1889-2025", "645",           2003L,          "ha",  150,        "FAOSTAT_prod",
    # Series D: all-tagged flat carry-back with no later anchor (anchor_year = NA)
    1980L, "CHL-1818-2025", "645",           2003L,          "ha",  250,        "DM_yield_estimate_carried_backward",
    1981L, "CHL-1818-2025", "645",           2003L,          "ha",  250,        "DM_yield_estimate_carried_backward",
    1982L, "CHL-1818-2025", "645",           2003L,          "ha",  250,        "DM_yield_estimate_carried_backward"
  )
  arable_mono <- tibble::tibble(
    year = 1980L,
    polity_code = "PRY-1938-2025",
    arable_ha = 1e6
  )

  res_m2 <- whep:::.check_fodder_vs_arable(
    prod_mono,
    arable_mono,
    min_flat_years = 2L
  )
  res_m3 <- whep:::.check_fodder_vs_arable(
    prod_mono,
    arable_mono,
    min_flat_years = 3L
  )
  res_m5 <- whep:::.check_fodder_vs_arable(
    prod_mono,
    arable_mono,
    min_flat_years = 5L
  )

  # Monotonicity in min_flat_years
  expect_gte(nrow(res_m2$flat_backfills), nrow(res_m3$flat_backfills))
  expect_gte(nrow(res_m3$flat_backfills), nrow(res_m5$flat_backfills))
  expect_equal(nrow(res_m3$flat_backfills), 4L)
  expect_equal(nrow(res_m5$flat_backfills), 2L)

  bf_m3 <- res_m3$flat_backfills
  det_of <- function(tbl, pol) tbl$detected_by[match(pol, tbl$polity_code)]
  expect_equal(det_of(bf_m3, "PRY-1938-2025"), "flat_run")
  expect_equal(det_of(bf_m3, "ARG-1861-2025"), "flat_run")
  expect_true(is.na(bf_m3$anchor_year[match(
    "ARG-1861-2025",
    bf_m3$polity_code
  )]))
  expect_equal(det_of(bf_m3, "BRA-1889-2025"), "source_tag")
  expect_equal(det_of(bf_m3, "CHL-1818-2025"), "both")
  expect_true(is.na(bf_m3$anchor_year[match(
    "CHL-1818-2025",
    bf_m3$polity_code
  )]))
  # Raising min_flat_years above 3 downgrades CHL from "both" to "source_tag"
  expect_equal(det_of(res_m5$flat_backfills, "CHL-1818-2025"), "source_tag")

  # Relative tolerance boundary (1e-9): tiny jitter stays flat; larger breaks it
  prod_tol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,
    1980L, "URY-1828-2025", "645",           2003L,          "ha",  1000,
    1981L, "URY-1828-2025", "645",           2003L,          "ha",  1000 + 1e-8,
    1982L, "URY-1828-2025", "645",           2003L,          "ha",  1000 - 1e-8,
    1983L, "URY-1828-2025", "645",           2003L,          "ha",  1000,
    1984L, "URY-1828-2025", "645",           2003L,          "ha",  900,
    1980L, "BOL-1825-2025", "645",           2003L,          "ha",  1000,
    1981L, "BOL-1825-2025", "645",           2003L,          "ha",  1000.01,
    1982L, "BOL-1825-2025", "645",           2003L,          "ha",  1000,
    1983L, "BOL-1825-2025", "645",           2003L,          "ha",  1000
  )
  res_tol <- whep:::.check_fodder_vs_arable(
    prod_tol,
    arable_mono,
    min_flat_years = 2L
  )
  expect_equal(res_tol$flat_backfills$polity_code, "URY-1828-2025")
})

test_that(".check_fodder_vs_arable handles duplicates, NAs, zeros, warnings, dt, and mocks", {
  # Constant-zero and non-ha-only inputs return clean 0-row typed schemas
  prod_zero_neg <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value,
    1980L, "AUS-1901-2025", "645",           2003L,          "ha",     0,
    1981L, "AUS-1901-2025", "645",           2003L,          "tonnes", 500
  )
  arable_big <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1980L, "AUS-1901-2025", 10000
  )
  res_z <- whep:::.check_fodder_vs_arable(prod_zero_neg, arable_big)
  expect_equal(nrow(res_z$arable_excess), 0L)
  expect_equal(nrow(res_z$flat_backfills), 0L)
  expect_equal(res_z$summary$n_polity_years_checked, 0L)

  # Duplicate arable_land rows are summed; mixed NA + numeric keeps sum; all NA -> NA
  prod_dup <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    1980L, "AUS-1901-2025", "645",           2003L,          "ha",  400,    "FAOSTAT_prod",
    1980L, "AUS-1901-2025", "645",           2003L,          "ha",  200,    "FAOSTAT_prod",
    1980L, "NZL-1907-2025", "645",           2003L,          "ha",  300,    "FAOSTAT_prod",
    NA_integer_, "AUS-1901-2025", "645",     2003L,          "ha",  999,    "FAOSTAT_prod",
    1980L, NA_character_,   "645",           2003L,          "ha",  999,    "FAOSTAT_prod",
    1980L, "AUS-1901-2025", "645",           2003L,          "ha",  NaN,    "FAOSTAT_prod"
  )
  arable_dup <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1980L, "AUS-1901-2025", 300,
    1980L, "AUS-1901-2025", 200,
    1980L, "AUS-1901-2025", NA_real_,
    1980L, "NZL-1907-2025", NA_real_,
    1980L, "NZL-1907-2025", NaN
  )
  res_dup <- whep:::.check_fodder_vs_arable(prod_dup, arable_dup)
  aus_row <- dplyr::filter(
    res_dup$arable_excess,
    .data$polity_code == "AUS-1901-2025"
  )
  nzl_row <- dplyr::filter(
    res_dup$arable_excess,
    .data$polity_code == "NZL-1907-2025"
  )
  expect_equal(aus_row$fodder_ha, 600)
  expect_equal(aus_row$arable_ha, 500)
  expect_equal(aus_row$fodder_excess_ha, 100)
  expect_true(is.na(nzl_row$arable_ha))
  expect_false(nzl_row$exceeds_arable)

  # Warning fires on flat-backfills-only AND on excess-only, silent when neither
  prod_only_bf <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    1980L, "AUS-1901-2025", "645",           2003L,          "ha",  100,    "DM_yield_estimate_carried_backward",
    1981L, "AUS-1901-2025", "645",           2003L,          "ha",  100,    "FAOSTAT_prod"
  )
  expect_warning(
    whep:::.check_fodder_vs_arable(prod_only_bf, arable_big, warn = TRUE),
    class = "whep_warn_fodder_exceeds_arable"
  )
  prod_only_exc <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    1980L, "AUS-1901-2025", "645",           2003L,          "ha",  20000,  "FAOSTAT_prod"
  )
  expect_warning(
    whep:::.check_fodder_vs_arable(prod_only_exc, arable_big, warn = TRUE),
    class = "whep_warn_fodder_exceeds_arable"
  )
  prod_clean_tot <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    1980L, "AUS-1901-2025", "645",           2003L,          "ha",  4000,   "FAOSTAT_prod",
    1980L, "AUS-1901-2025", "15",            2511L,          "ha",  8000,   "FAOSTAT_prod"
  )
  expect_no_warning(
    whep:::.check_fodder_vs_arable(prod_clean_tot, arable_big, warn = TRUE)
  )

  # data.table inputs remain immutable and leak no selfref
  dt_prod <- data.table::as.data.table(prod_only_bf)
  dt_arable <- data.table::as.data.table(arable_big)
  snap_prod <- serialize(dt_prod, NULL)
  snap_arable <- serialize(dt_arable, NULL)
  res_dt <- whep:::.check_fodder_vs_arable(dt_prod, dt_arable)
  expect_identical(serialize(dt_prod, NULL), snap_prod)
  expect_identical(serialize(dt_arable, NULL), snap_arable)
  expect_null(attr(res_dt$arable_excess, ".internal.selfref"))
  expect_null(attr(res_dt$flat_backfills, ".internal.selfref"))
  expect_null(attr(res_dt$summary, ".internal.selfref"))

  # Restricted provenance propagates onto non-empty arable_excess
  r_prod <- whep::whep_carry_access(
    prod_only_exc,
    tibble::tibble(data_access = "restricted")
  )
  res_restr <- whep:::.check_fodder_vs_arable(r_prod, arable_big)
  expect_identical(
    whep::whep_data_access(res_restr$arable_excess),
    "restricted"
  )

  # Mocked .item_cbs_fodder() drives default fodder_cbs_codes resolution
  testthat::local_mocked_bindings(
    .item_cbs_fodder = function() 9999L,
    .package = "whep"
  )
  res_mock <- whep:::.check_fodder_vs_arable(prod_only_exc, arable_big)
  expect_equal(res_mock$arable_excess$fodder_ha, 0)
  expect_equal(res_mock$arable_excess$non_fodder_arable_ha, 20000)
})

test_that(".check_fodder_vs_arable fixes provenance, Inf, arg overflow, tbl_df, NA CBS, and mixed duplicates", {
  prod_base <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    1983L, "AUS-1901-2025", "645",           2003L,          "ha",  20e6,   "DM_yield_estimate_carried_backward",
    1984L, "AUS-1901-2025", "645",           2003L,          "ha",  20e6,   "DM_yield_estimate_carried_backward",
    1985L, "AUS-1901-2025", "645",           2003L,          "ha",  20e6,   "FAOSTAT_prod",
    1985L, "AUS-1901-2025", "15",            2511L,          "ha",  10e6,   "FAOSTAT_prod"
  )
  arable_base <- tibble::tribble(
    ~year, ~polity_code,    ~arable_ha,
    1983L, "AUS-1901-2025", 15e6,
    1984L, "AUS-1901-2025", 15e6,
    1985L, "AUS-1901-2025", 15e6
  )

  # Bug 1: restricted provenance carries onto all three tables (empty & RHS too)
  r_tag <- tibble::tibble(data_access = "restricted")
  r_prod <- whep::whep_carry_access(prod_base, r_tag)
  r_arable <- whep::whep_carry_access(arable_base, r_tag)

  out_r_prod <- whep:::.check_fodder_vs_arable(
    r_prod,
    arable_base,
    min_flat_years = 2L
  )
  out_r_rhs <- whep:::.check_fodder_vs_arable(
    prod_base,
    r_arable,
    min_flat_years = 2L
  )
  out_r_empty <- whep:::.check_fodder_vs_arable(r_prod[0L, ], arable_base)
  for (res_obj in list(out_r_prod, out_r_rhs, out_r_empty)) {
    expect_identical(
      whep::whep_data_access(res_obj$arable_excess),
      "restricted"
    )
    expect_identical(
      whep::whep_data_access(res_obj$flat_backfills),
      "restricted"
    )
    expect_identical(whep::whep_data_access(res_obj$summary), "restricted")
  }

  # Bug 2: Inf/-Inf in production$value neither crashes tagged nor false-flags untagged
  prod_inf_tag <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    1983L, "AUS-1901-2025", "645",           2003L,          "ha",  Inf,    "DM_yield_estimate_carried_backward",
    1984L, "AUS-1901-2025", "645",           2003L,          "ha",  Inf,    "DM_yield_estimate_carried_backward",
    1985L, "AUS-1901-2025", "645",           2003L,          "ha",  Inf,    "FAOSTAT_prod"
  )
  res_inf_tag <- whep:::.check_fodder_vs_arable(
    prod_inf_tag,
    arable_base,
    min_flat_years = 2L
  )
  expect_identical(nrow(res_inf_tag$arable_excess), 0L)
  expect_identical(nrow(res_inf_tag$flat_backfills), 0L)

  prod_inf_unt <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,
    1980L, "PRY-1938-2025", "651",           2002L,          "ha",  Inf,
    1981L, "PRY-1938-2025", "651",           2002L,          "ha",  100,
    1982L, "PRY-1938-2025", "651",           2002L,          "ha",  200,
    1983L, "PRY-1938-2025", "651",           2002L,          "ha",  300,
    1984L, "PRY-1938-2025", "651",           2002L,          "ha",  400
  )
  res_inf_unt <- whep:::.check_fodder_vs_arable(
    prod_inf_unt,
    arable_base,
    min_flat_years = 2L
  )
  expect_identical(nrow(res_inf_unt$flat_backfills), 0L)
  expect_true(all(is.finite(res_inf_unt$arable_excess$fodder_ha)))

  # Bug 3: integer-range overflow & non-finite / fractional fodder_cbs_codes abort cleanly
  expect_no_warning(expect_error(
    whep:::.check_fodder_vs_arable(
      prod_base,
      arable_base,
      min_flat_years = 1e12
    ),
    class = "whep_fodder_diag_invalid_arg"
  ))
  for (bad_codes in list(Inf, -Inf, 1e12, 2003.5)) {
    expect_no_warning(expect_error(
      whep:::.check_fodder_vs_arable(
        prod_base,
        arable_base,
        fodder_cbs_codes = bad_codes
      ),
      class = "whep_fodder_diag_invalid_arg"
    ))
  }

  # Bug 4: data.frame and data.table inputs return tbl_df without .internal.selfref
  res_df <- whep:::.check_fodder_vs_arable(
    as.data.frame(prod_base),
    as.data.frame(arable_base)
  )
  res_dt <- whep:::.check_fodder_vs_arable(
    data.table::as.data.table(prod_base),
    data.table::as.data.table(arable_base)
  )
  expect_s3_class(res_df$arable_excess, "tbl_df")
  expect_s3_class(res_dt$arable_excess, "tbl_df")
  expect_null(attr(res_dt$arable_excess, ".internal.selfref"))

  # Bug 5: NA item_cbs_code is not silently booked as non_fodder_arable_ha
  prod_na_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,
    1985L, "AUS-1901-2025", "15",            2511L,          "ha",  100,
    1985L, "AUS-1901-2025", "999",           NA_integer_,    "ha",  500
  )
  res_na_cbs <- whep:::.check_fodder_vs_arable(prod_na_cbs, arable_base)
  expect_equal(res_na_cbs$arable_excess$non_fodder_arable_ha, 100)
  expect_equal(res_na_cbs$arable_excess$total_arable_crop_ha, 100)

  res_only_na <- whep:::.check_fodder_vs_arable(
    prod_na_cbs[2L, ],
    arable_base
  )
  expect_identical(nrow(res_only_na$arable_excess), 0L)

  # Bug 6: mixed-source duplicates sum only carried-back ha in backfilled_ha_yr
  prod_mix <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value, ~source,
    1983L, "AUS-1901-2025", "645",           2003L,          "ha",  100,    "DM_yield_estimate_carried_backward",
    1984L, "AUS-1901-2025", "645",           2003L,          "ha",  100,    "DM_yield_estimate_carried_backward",
    1984L, "AUS-1901-2025", "645",           2003L,          "ha",  200,    "FAOSTAT_prod",
    1985L, "AUS-1901-2025", "645",           2003L,          "ha",  100,    "FAOSTAT_prod"
  )
  res_mix <- whep:::.check_fodder_vs_arable(
    prod_mix,
    arable_base,
    min_flat_years = 2L
  )
  expect_equal(res_mix$flat_backfills$backfilled_ha_yr, 200)
  expect_equal(sum(res_mix$arable_excess$fodder_carried_back_ha), 200)
  expect_equal(res_mix$summary$total_backfilled_ha_yr, 200)
  expect_identical(res_mix$flat_backfills$detected_by, "both")
})
