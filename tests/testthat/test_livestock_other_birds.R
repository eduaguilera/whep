test_that("catalog_audit and coef_gaps reflect live Policy 18 catalogs", {
  empty_stocks <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    unit = character(),
    value = numeric()
  )
  res <- whep::diagnose_other_birds_gap(empty_stocks)

  expect_named(
    res,
    c("by_polity_year", "summary", "catalog_audit", "coef_gaps")
  )
  expect_equal(nrow(res$by_polity_year), 0L)
  expect_equal(nrow(res$summary), 0L)

  audit <- res$catalog_audit
  ac <- dplyr::filter(audit, .data$catalog == "animals_codes")
  itf <- dplyr::filter(audit, .data$catalog == "items_full")
  ip <- dplyr::filter(audit, .data$catalog == "items_prod")
  ipf <- dplyr::filter(audit, .data$catalog == "items_prod_full")
  tc_1083 <- dplyr::filter(
    audit,
    .data$catalog == "cbs_trade_codes.csv",
    .data$faostat_item_code == 1083L
  )
  tc_1089 <- dplyr::filter(
    audit,
    .data$catalog == "cbs_trade_codes.csv",
    .data$faostat_item_code == 1089L
  )

  expect_false(ac$present)
  expect_true(ac$issue_flag)
  expect_false(itf$present)
  expect_true(itf$issue_flag)

  expect_true(ip$present)
  expect_false(ip$issue_flag)
  expect_true(ipf$present)
  expect_true(ipf$issue_flag)
  expect_match(ipf$mapped_target, "Ducks \\(1068\\)")

  expect_true(tc_1083$present)
  expect_equal(tc_1083$mapped_target, "Chickens, broilers")
  expect_true(tc_1083$broiler_contaminated)
  expect_true(tc_1083$issue_flag)

  expect_true(tc_1089$present)
  expect_equal(tc_1089$mapped_target, "Meat, Other")
  expect_false(tc_1089$broiler_contaminated)

  gaps <- res$coef_gaps
  expect_equal(nrow(gaps), 5L)
  expect_true(all(is.na(gaps$value)))
  expect_true(all(is.na(gaps$borrowed_from)))
  expect_true(all(gaps$status == "missing_unverified"))
  expect_setequal(
    gaps$parameter,
    c(
      "live_body_weight_kg",
      "n_excretion_rate",
      "volatile_solids_rate",
      "feed_intake_dm_day",
      "whole_body_nutrients"
    )
  )
})

test_that("head and mass unit conversions harmonize and mixed units abort", {
  stocks_k_an <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 12385,
    "HKG-1898-2025", 2020L, "1000 An",  6795
  )
  stocks_k_head <- dplyr::mutate(stocks_k_an, unit = "1000 Head")
  stocks_an <- dplyr::mutate(stocks_k_an, unit = "An", value = value * 1000)
  stocks_head <- dplyr::mutate(stocks_k_an, unit = "Head", value = value * 1000)

  poultry_head <- tibble::tribble(
    ~polity_code,    ~year, ~unit,  ~value,
    "EGY-1979-2025", 2020L, "Head", 262683000,
    "HKG-1898-2025", 2020L, "Head",   4629000
  )
  meat_kt <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "kt",  12.85,
    "MAC-1800-2025", 2020L, "kt",   0.013
  )
  meat_kg <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "kg",  12850000,
    "MAC-1800-2025", 2020L, "kg",     13000
  )

  r_k_an <- whep::diagnose_other_birds_gap(
    stocks_k_an,
    meat_1089 = meat_kt,
    poultry_stocks = poultry_head
  )
  r_k_head <- whep::diagnose_other_birds_gap(
    stocks_k_head,
    meat_1089 = meat_kg,
    poultry_stocks = poultry_head
  )
  r_an <- whep::diagnose_other_birds_gap(
    stocks_an,
    meat_1089 = meat_kt,
    poultry_stocks = poultry_head
  )
  r_head <- whep::diagnose_other_birds_gap(
    stocks_head,
    meat_1089 = meat_kg,
    poultry_stocks = poultry_head
  )

  expect_equal(
    r_k_an$by_polity_year,
    r_k_head$by_polity_year,
    tolerance = 1e-12
  )
  expect_equal(r_k_an$by_polity_year, r_an$by_polity_year, tolerance = 1e-12)
  expect_equal(r_k_an$by_polity_year, r_head$by_polity_year, tolerance = 1e-12)
  expect_equal(r_k_an$summary$stocks_1083_heads, 19180000, tolerance = 1e-12)
  expect_equal(r_k_an$summary$meat_1089_tonnes, 12863, tolerance = 1e-12)

  mixed_scale <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 12385,
    "HKG-1898-2025", 2020L, "An",      6795000
  )
  expect_error(
    whep::diagnose_other_birds_gap(mixed_scale),
    class = "whep_error_other_birds_unit"
  )

  mixed_head_mass <- tibble::tribble(
    ~polity_code,    ~year, ~unit,       ~value,
    "EGY-1979-2025", 2020L, "1000 Head", 129,
    "EGY-1979-2025", 2020L, "tonnes",     63
  )
  expect_error(
    whep::diagnose_other_birds_gap(stocks_k_an, trade_1083 = mixed_head_mass),
    class = "whep_error_other_birds_unit"
  )

  wrong_stock_unit <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "t",   12385
  )
  expect_error(
    whep::diagnose_other_birds_gap(wrong_stock_unit),
    class = "whep_error_other_birds_unit"
  )

  wrong_meat_unit <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 52126
  )
  expect_error(
    whep::diagnose_other_birds_gap(stocks_k_an, meat_1089 = wrong_meat_unit),
    class = "whep_error_other_birds_unit"
  )
})

test_that("poultry stock shares, broiler trade shares, and conservation hold", {
  stocks <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 12385,
    "HKG-1898-2025", 2020L, "1000 An",  6795
  )
  poultry <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 262683,
    "HKG-1898-2025", 2020L, "1000 An",   4629,
    "BRA-1903-2025", 2020L, "1000 An", 1500000
  )
  meat <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "t",   12850,
    "MAC-1800-2025", 2020L, "t",      13
  )
  trade_1083 <- tibble::tribble(
    ~polity_code,    ~year, ~element,          ~unit,       ~value,
    "EGY-1979-2025", 2020L, "Import Quantity", "1000 Head",   5,
    "EGY-1979-2025", 2020L, "Export Quantity", "1000 Head", 100,
    "EGY-1979-2025", 2020L, "Export Quantity", "1000 Head",  29,
    "KWT-1800-2025", 2020L, "Import Quantity", "1000 Head", 210
  )
  broiler_trade <- tibble::tribble(
    ~polity_code,    ~year, ~element,          ~unit, ~value,
    "EGY-1979-2025", 2020L, "import",          "An",  2345000,
    "EGY-1979-2025", 2020L, "export",          "An",   131000,
    "KWT-1800-2025", 2020L, "import",          "An",   364000,
    "NLD-1830-2025", 2020L, "export",          "An", 269872000
  )

  res <- whep::diagnose_other_birds_gap(
    stocks_1083 = stocks,
    meat_1089 = meat,
    trade_1083 = trade_1083,
    broiler_trade = broiler_trade,
    poultry_stocks = poultry
  )

  py <- res$by_polity_year
  sm <- res$summary

  expect_equal(nrow(sm), 1L)
  expect_equal(sm$n_polities_1083_stocks, 2L)
  expect_equal(sm$n_polities_1089_meat, 2L)
  expect_equal(sm$n_polities_1083_trade, 2L)

  # Per-polity exact arithmetic (< 1e-12)
  hkg <- dplyr::filter(py, .data$polity_code == "HKG-1898-2025")
  expect_equal(hkg$stocks_1083_heads, 6795000, tolerance = 1e-12)
  expect_equal(hkg$poultry_stocks_before_heads, 4629000, tolerance = 1e-12)
  expect_equal(hkg$poultry_stocks_after_heads, 11424000, tolerance = 1e-12)
  expect_equal(
    hkg$share_1083_of_poultry_heads,
    6795000 / 11424000,
    tolerance = 1e-12
  )

  egy <- dplyr::filter(py, .data$polity_code == "EGY-1979-2025")
  expect_false(egy$meat_1089_lacks_1083_stocks)
  expect_equal(egy$trade_1083_import_heads, 5000, tolerance = 1e-12)
  expect_equal(egy$trade_1083_export_heads, 129000, tolerance = 1e-12)
  expect_equal(egy$trade_1083_heads, 134000, tolerance = 1e-12)
  expect_equal(egy$broiler_trade_before_heads, 2476000, tolerance = 1e-12)
  expect_equal(egy$broiler_trade_after_heads, 2342000, tolerance = 1e-12)
  expect_equal(
    egy$share_1083_of_broiler_import,
    5000 / 2345000,
    tolerance = 1e-12
  )
  expect_equal(
    egy$share_1083_of_broiler_export,
    129000 / 131000,
    tolerance = 1e-12
  )
  expect_equal(
    egy$share_1083_of_broiler_trade,
    134000 / 2476000,
    tolerance = 1e-12
  )

  mac <- dplyr::filter(py, .data$polity_code == "MAC-1800-2025")
  expect_true(mac$meat_1089_lacks_1083_stocks)
  expect_equal(sm$meat_1089_no_1083_stocks_t, 13, tolerance = 1e-12)

  # Global shares include polities with zero 1083 (Brazil poultry, NLD trade)
  exp_poultry_before <- (262683 + 4629 + 1500000) * 1000
  exp_poultry_after <- exp_poultry_before + (12385 + 6795) * 1000
  expect_equal(
    sm$share_1083_of_poultry_heads,
    19180000 / exp_poultry_after,
    tolerance = 1e-12
  )

  exp_broil_imp <- 2345000 + 364000
  exp_broil_exp <- 131000 + 269872000
  expect_equal(
    sm$share_1083_of_broiler_import,
    215000 / exp_broil_imp,
    tolerance = 1e-12
  )
  expect_equal(
    sm$share_1083_of_broiler_export,
    129000 / exp_broil_exp,
    tolerance = 1e-12
  )
  expect_equal(
    sm$share_1083_of_broiler_trade,
    344000 / (exp_broil_imp + exp_broil_exp),
    tolerance = 1e-12
  )

  # Additive conservation across by_polity_year -> summary
  expect_equal(
    sum(py$stocks_1083_heads),
    sm$stocks_1083_heads,
    tolerance = 1e-12
  )
  expect_equal(
    py$poultry_stocks_after_heads,
    py$poultry_stocks_before_heads + py$stocks_1083_heads,
    tolerance = 1e-12
  )
  expect_equal(
    py$broiler_trade_after_heads,
    py$broiler_trade_before_heads - py$trade_1083_heads,
    tolerance = 1e-12
  )
})

test_that("undirected trade omits import/export split while keeping totals", {
  stocks <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "KWT-1800-2025", 2020L, "1000 An", 0
  )
  trade_1083 <- tibble::tribble(
    ~polity_code,    ~year, ~unit,       ~value,
    "KWT-1800-2025", 2020L, "1000 Head", 210
  )
  broiler_trade <- tibble::tribble(
    ~polity_code,    ~year, ~unit,       ~value,
    "KWT-1800-2025", 2020L, "1000 Head", 364
  )

  res <- whep::diagnose_other_birds_gap(
    stocks_1083 = stocks,
    trade_1083 = trade_1083,
    broiler_trade = broiler_trade
  )
  row <- res$by_polity_year
  expect_equal(row$trade_1083_heads, 210000, tolerance = 1e-12)
  expect_equal(row$broiler_trade_after_heads, 154000, tolerance = 1e-12)
  expect_equal(
    row$share_1083_of_broiler_trade,
    210000 / 364000,
    tolerance = 1e-12
  )
  expect_true(is.na(row$trade_1083_import_heads))
  expect_true(is.na(row$trade_1083_export_heads))
  expect_true(is.na(row$share_1083_of_broiler_import))
  expect_true(is.na(res$summary$share_1083_of_broiler_export))
})

test_that("reporting_polity_code and year-aware area_code fallbacks resolve", {
  stocks_rep <- tibble::tribble(
    ~reporting_polity_code, ~year, ~unit,     ~value,
    "EGY-1979-2025",        2020L, "1000 An", 12385
  )
  res_rep <- whep::diagnose_other_birds_gap(stocks_rep)
  expect_equal(res_rep$by_polity_year$polity_code, "EGY-1979-2025")
  expect_equal(
    res_rep$by_polity_year$stocks_1083_heads,
    12385000,
    tolerance = 1e-12
  )

  # Saudi Arabia (area_code 194) changes polity at the 2000 boundary treaty
  stocks_area <- tibble::tribble(
    ~area_code, ~year, ~unit,     ~value,
    59L,        2020L, "1000 An", 12385,
    194L,       1995L, "1000 An",  6000,
    194L,       2020L, "1000 An",  4600
  )
  res_area <- whep::diagnose_other_birds_gap(stocks_area)
  expect_setequal(
    res_area$by_polity_year$polity_code,
    c("EGY-1979-2025", "SAU-1924-2000", "SAU-2000-2025")
  )
  expect_equal(res_area$summary$year, c(1995L, 2020L))
  expect_equal(
    res_area$summary$stocks_1083_heads,
    c(6000000, 16985000),
    tolerance = 1e-12
  )
})

test_that("schema, value, element, and trade-bound errors abort cleanly", {
  good <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 12385
  )

  expect_error(
    whep::diagnose_other_birds_gap("not_a_df"),
    class = "whep_error_other_birds_schema"
  )
  expect_error(
    whep::diagnose_other_birds_gap(dplyr::select(good, -"unit")),
    class = "whep_error_other_birds_schema"
  )
  expect_error(
    whep::diagnose_other_birds_gap(dplyr::select(good, -c("unit", "value"))),
    class = "whep_error_other_birds_schema"
  )
  expect_error(
    whep::diagnose_other_birds_gap(dplyr::select(good, -"polity_code")),
    class = "whep_missing_polity_key"
  )
  expect_error(
    whep::diagnose_other_birds_gap(dplyr::mutate(good, value = -1)),
    class = "whep_error_other_birds_value"
  )
  expect_error(
    whep::diagnose_other_birds_gap(dplyr::mutate(good, year = NA_integer_)),
    class = "whep_error_other_birds_value"
  )
  expect_error(
    whep::diagnose_other_birds_gap(dplyr::mutate(good, unit = NA_character_)),
    class = "whep_error_other_birds_unit"
  )

  t_dir <- tibble::tribble(
    ~polity_code,    ~year, ~element,          ~unit,       ~value,
    "EGY-1979-2025", 2020L, "Import Quantity", "1000 Head", 5
  )
  t_undir <- dplyr::select(t_dir, -"element")
  expect_error(
    whep::diagnose_other_birds_gap(
      good,
      trade_1083 = t_dir,
      broiler_trade = t_undir
    ),
    class = "whep_error_other_birds_schema"
  )

  t_bad_el <- dplyr::mutate(t_dir, element = "Import Value")
  expect_error(
    whep::diagnose_other_birds_gap(good, trade_1083 = t_bad_el),
    class = "whep_error_other_birds_element"
  )
  t_two_bad_el <- dplyr::bind_rows(
    t_bad_el,
    dplyr::mutate(t_dir, element = "Export Value")
  )
  expect_error(
    whep::diagnose_other_birds_gap(good, trade_1083 = t_two_bad_el),
    class = "whep_error_other_birds_element"
  )

  t_too_small <- tibble::tribble(
    ~polity_code,    ~year, ~element,          ~unit,       ~value,
    "EGY-1979-2025", 2020L, "Import Quantity", "1000 Head", 3
  )
  expect_error(
    whep::diagnose_other_birds_gap(
      good,
      trade_1083 = t_dir,
      broiler_trade = t_too_small
    ),
    class = "whep_error_other_birds_trade_bounds"
  )
})

test_that("diagnose_other_birds_gap outputs satisfy pointblank column contracts", {
  testthat::skip_if_not_installed("pointblank")

  stocks <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 12385
  )
  poultry <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 262683
  )
  res <- whep::diagnose_other_birds_gap(stocks, poultry_stocks = poultry)

  pointblank::expect_col_exists(
    res$by_polity_year,
    c(
      "polity_code",
      "year",
      "stocks_1083_heads",
      "poultry_stocks_before_heads",
      "poultry_stocks_after_heads",
      "share_1083_of_poultry_heads"
    )
  )
  pointblank::expect_col_vals_between(
    res$by_polity_year,
    columns = "share_1083_of_poultry_heads",
    left = 0,
    right = 1
  )
  pointblank::expect_col_vals_not_null(
    res$catalog_audit,
    columns = c("catalog", "faostat_item_code", "present", "issue_flag")
  )
  pointblank::expect_col_vals_in_set(
    res$coef_gaps,
    columns = "status",
    set = "missing_unverified"
  )
})


testthat::test_that("diagnose_other_birds_gap keeps NA polities unjoined and carries restricted access", {
  stocks <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An",   100,
    "EGY-1979-2025", 2020L, "1000 An",    50,
    NA_character_,   2020L, "1000 An",    10
  )
  meat <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "t",     400,
    NA_character_,   2020L, "t",      20
  )

  res <- whep::diagnose_other_birds_gap(stocks_1083 = stocks, meat_1089 = meat)
  # NA polity_code rows never match across tables (na_matches = "never").
  testthat::expect_identical(nrow(res$by_polity_year), 3L)
  testthat::expect_identical(sum(is.na(res$by_polity_year$polity_code)), 2L)
  testthat::expect_equal(
    res$by_polity_year$stocks_1083_heads[
      !is.na(res$by_polity_year$polity_code)
    ],
    150000
  )
  testthat::expect_null(attr(res$by_polity_year, ".internal.selfref"))
  testthat::expect_null(attr(res$summary, ".internal.selfref"))

  r_stocks <- whep::whep_carry_access(
    dplyr::mutate(stocks, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  res_r <- whep::diagnose_other_birds_gap(
    stocks_1083 = r_stocks,
    meat_1089 = meat
  )
  testthat::expect_s3_class(res_r$by_polity_year, "whep_restricted_tbl")
  testthat::expect_s3_class(res_r$summary, "whep_restricted_tbl")
  testthat::expect_identical(
    whep::whep_data_access(res_r$by_polity_year),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(res_r$summary),
    "restricted"
  )
})
