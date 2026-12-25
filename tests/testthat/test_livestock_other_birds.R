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

testthat::test_that("tonnes, 1000 tonnes, padded units, data.frame, double year, and NA values work", {
  stocks_df <- as.data.frame(tibble::tribble(
    ~polity_code,    ~year, ~unit,       ~value,
    "EGY-1979-2025", 2020,  " 1000 An ", 100,
    "EGY-1979-2025", 2020,  " 1000 An ", NA_real_
  ))
  meat_tonnes <- tibble::tribble(
    ~polity_code,    ~year, ~unit,      ~value,
    "EGY-1979-2025", 2020L, " tonnes ", 2500
  )
  meat_1000t <- tibble::tribble(
    ~polity_code,    ~year, ~unit,         ~value,
    "EGY-1979-2025", 2020L, "1000 tonnes", 2.5
  )

  r_t <- whep::diagnose_other_birds_gap(stocks_df, meat_1089 = meat_tonnes)
  r_kt <- whep::diagnose_other_birds_gap(stocks_df, meat_1089 = meat_1000t)

  testthat::expect_true(is.integer(r_t$by_polity_year$year))
  testthat::expect_equal(r_t$by_polity_year$stocks_1083_heads, 100000)
  testthat::expect_equal(r_t$by_polity_year$meat_1089_tonnes, 2500)
  testthat::expect_equal(r_t$by_polity_year, r_kt$by_polity_year)
  testthat::expect_equal(r_t$summary, r_kt$summary)

  # All-NA value tables return typed zero-row outputs cleanly.
  na_stocks <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", NA_real_
  )
  na_meat <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "t",   NA_real_
  )
  na_trade <- tibble::tribble(
    ~polity_code,    ~year, ~element, ~unit,       ~value,
    "EGY-1979-2025", 2020L, "import", "1000 Head", NA_real_
  )
  r_all_na <- whep::diagnose_other_birds_gap(
    na_stocks,
    meat_1089 = na_meat,
    trade_1083 = na_trade
  )
  testthat::expect_equal(nrow(r_all_na$by_polity_year), 0L)
  testthat::expect_equal(nrow(r_all_na$summary), 0L)
})

testthat::test_that("partial optional arguments, zero denominators, and trade boundaries hold", {
  stocks <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 50
  )

  # stocks_1083 alone leaves all optional outputs NA.
  r_only <- whep::diagnose_other_birds_gap(stocks)
  py_o <- r_only$by_polity_year
  sm_o <- r_only$summary
  testthat::expect_true(is.na(py_o$poultry_stocks_before_heads))
  testthat::expect_true(is.na(py_o$poultry_stocks_after_heads))
  testthat::expect_true(is.na(py_o$meat_1089_tonnes))
  testthat::expect_true(is.na(py_o$meat_1089_lacks_1083_stocks))
  testthat::expect_true(is.na(py_o$trade_1083_heads))
  testthat::expect_true(is.na(py_o$broiler_trade_before_heads))
  testthat::expect_true(is.na(sm_o$n_polities_1089_meat))
  testthat::expect_true(is.na(sm_o$n_polities_1083_trade))

  # trade_1083 alone (directed with mixed case/whitespace) keeps broiler cols NA.
  t_case <- tibble::tribble(
    ~polity_code,    ~year, ~element,          ~unit,       ~value,
    "EGY-1979-2025", 2020L, " IMPORT ",        "1000 Head", 4,
    "EGY-1979-2025", 2020L, "Export",          "1000 Head", 6,
    "EGY-1979-2025", 2020L, "import quantity", "1000 Head", 1,
    "EGY-1979-2025", 2020L, "export quantity", "1000 Head", 2
  )
  r_t_only <- whep::diagnose_other_birds_gap(stocks, trade_1083 = t_case)
  testthat::expect_equal(r_t_only$by_polity_year$trade_1083_import_heads, 5000)
  testthat::expect_equal(r_t_only$by_polity_year$trade_1083_export_heads, 8000)
  testthat::expect_equal(r_t_only$by_polity_year$trade_1083_heads, 13000)
  testthat::expect_true(is.na(
    r_t_only$by_polity_year$broiler_trade_after_heads
  ))
  testthat::expect_true(is.na(r_t_only$summary$share_1083_of_broiler_trade))

  # broiler_trade alone populates before-heads and leaves 1083/after-heads NA.
  r_b_only <- whep::diagnose_other_birds_gap(stocks, broiler_trade = t_case)
  testthat::expect_equal(
    r_b_only$by_polity_year$broiler_trade_before_heads,
    13000
  )
  testthat::expect_equal(
    r_b_only$by_polity_year$broiler_trade_import_heads,
    5000
  )
  testthat::expect_true(is.na(r_b_only$by_polity_year$trade_1083_heads))
  testthat::expect_true(is.na(
    r_b_only$by_polity_year$broiler_trade_after_heads
  ))

  # Empty stocks_1083 with non-empty meat_1089 flags meat lacking 1083 stocks;
  # empty directed trade_1083 paired with broiler_trade gives 0 share.
  empty_st <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    unit = character(),
    value = numeric()
  )
  empty_t_dir <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    element = character(),
    unit = character(),
    value = numeric()
  )
  meat_only <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "t",   42
  )
  r_emp_st <- whep::diagnose_other_birds_gap(
    empty_st,
    meat_1089 = meat_only,
    trade_1083 = empty_t_dir,
    broiler_trade = t_case
  )
  testthat::expect_equal(r_emp_st$by_polity_year$stocks_1083_heads, 0)
  testthat::expect_true(r_emp_st$by_polity_year$meat_1089_lacks_1083_stocks)
  testthat::expect_equal(r_emp_st$summary$meat_1089_no_1083_stocks_t, 42)
  testthat::expect_equal(
    r_emp_st$by_polity_year$broiler_trade_after_heads,
    13000
  )
  testthat::expect_equal(r_emp_st$by_polity_year$share_1083_of_broiler_trade, 0)

  # Zero denominators produce NA shares (not NaN); exact equality gives after = 0.
  st_zero <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "An",  0
  )
  t_zero <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "An",  0
  )
  r_zero <- whep::diagnose_other_birds_gap(
    st_zero,
    poultry_stocks = st_zero,
    trade_1083 = t_zero,
    broiler_trade = t_zero
  )
  testthat::expect_true(is.na(
    r_zero$by_polity_year$share_1083_of_poultry_heads
  ))
  testthat::expect_true(is.na(
    r_zero$by_polity_year$share_1083_of_broiler_trade
  ))
  testthat::expect_true(is.na(r_zero$summary$share_1083_of_poultry_heads))

  r_eq <- whep::diagnose_other_birds_gap(
    stocks,
    trade_1083 = t_case,
    broiler_trade = t_case
  )
  testthat::expect_equal(r_eq$by_polity_year$broiler_trade_after_heads, 0)
  testthat::expect_equal(r_eq$by_polity_year$share_1083_of_broiler_trade, 1)
  testthat::expect_equal(r_eq$by_polity_year$share_1083_of_broiler_import, 1)
  testthat::expect_equal(r_eq$by_polity_year$share_1083_of_broiler_export, 1)
})

testthat::test_that("multi-year ordering, conservation, and all-NA finite polity rows hold", {
  # Unsorted years/polities with duplicates across multiple tables.
  stocks <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "HKG-1898-2025", 2021L, "1000 An", 6000,
    "EGY-1979-2025", 2019L, "1000 An", 11000,
    "EGY-1979-2025", 2021L, "1000 An", 12000,
    NA_character_,   2021L, "1000 An", 500
  )
  poultry <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2019L, "1000 An", 100000,
    "EGY-1979-2025", 2019L, "1000 An", 150000,
    "HKG-1898-2025", 2021L, "1000 An", 4000,
    NA_character_,   2021L, "1000 An", 1000
  )
  meat <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "MAC-1800-2025", 2019L, "t",   10,
    "MAC-1800-2025", 2019L, "t",   5,
    "EGY-1979-2025", 2021L, "t",   12000
  )
  t1083 <- tibble::tribble(
    ~polity_code,    ~year, ~element, ~unit,       ~value,
    "EGY-1979-2025", 2021L, "export", "1000 Head", 100,
    NA_character_,   2021L, "import", "1000 Head", 20
  )
  broil <- tibble::tribble(
    ~polity_code,    ~year, ~element, ~unit,       ~value,
    "EGY-1979-2025", 2021L, "export", "1000 Head", 150,
    "EGY-1979-2025", 2021L, "export", "1000 Head", 50
  )

  # Duplicate broiler_trade rows sum cleanly; NA polity in trade_1083 never
  # joins with broiler_trade and therefore trips the trade bounds check.
  r_dup_br <- whep::diagnose_other_birds_gap(
    stocks_1083 = stocks,
    trade_1083 = t1083[1L, ],
    broiler_trade = broil
  )
  testthat::expect_equal(
    r_dup_br$summary$broiler_trade_before_heads[r_dup_br$summary$year == 2021L],
    200000
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(
      stocks_1083 = stocks,
      trade_1083 = t1083,
      broiler_trade = broil
    ),
    class = "whep_error_other_birds_trade_bounds"
  )

  res <- whep::diagnose_other_birds_gap(
    stocks_1083 = stocks,
    meat_1089 = meat,
    trade_1083 = t1083,
    poultry_stocks = poultry
  )
  py <- res$by_polity_year
  sm <- res$summary

  testthat::expect_identical(sm$year, c(2019L, 2021L))
  testthat::expect_true(all(diff(py$year) >= 0L))
  # Within 2021, NA polities sort last and stay unjoined across 3 tables.
  py_21 <- dplyr::filter(py, .data$year == 2021L)
  testthat::expect_identical(sum(is.na(py_21$polity_code)), 3L)
  testthat::expect_true(all(is.na(utils::tail(py_21$polity_code, 3L))))

  # NA polities are excluded from polity counts but conserved in head sums.
  sm_21 <- dplyr::filter(sm, .data$year == 2021L)
  testthat::expect_identical(sm_21$n_polities_1083_stocks, 2L)
  testthat::expect_identical(sm_21$n_polities_1083_trade, 1L)
  testthat::expect_equal(sm_21$stocks_1083_heads, (6000 + 12000 + 500) * 1000)
  testthat::expect_equal(sm_21$trade_1083_heads, (100 + 20) * 1000)

  # Per-year additive conservation between by_polity_year and summary.
  for (yr in sm$year) {
    sub_py <- dplyr::filter(py, .data$year == yr)
    sub_sm <- dplyr::filter(sm, .data$year == yr)
    testthat::expect_equal(
      sum(sub_py$stocks_1083_heads),
      sub_sm$stocks_1083_heads
    )
    testthat::expect_equal(
      sum(sub_py$poultry_stocks_before_heads),
      sub_sm$poultry_stocks_before_heads
    )
    testthat::expect_equal(
      sum(sub_py$poultry_stocks_after_heads),
      sub_sm$poultry_stocks_after_heads
    )
    testthat::expect_equal(
      sum(sub_py$meat_1089_tonnes),
      sub_sm$meat_1089_tonnes
    )
    testthat::expect_equal(
      sum(sub_py$trade_1083_heads),
      sub_sm$trade_1083_heads
    )
  }

  # All-NA finite polities branch (!any(ok_all) in .ob_join_tables).
  st_na_fin <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", NA_real_,
    NA_character_,   2021L, "1000 An", 20,
    NA_character_,   2020L, "1000 An", 10
  )
  meat_na_fin <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "t",   NA_real_,
    NA_character_,   2020L, "t",   35
  )
  r_na <- whep::diagnose_other_birds_gap(st_na_fin, meat_1089 = meat_na_fin)
  testthat::expect_identical(nrow(r_na$by_polity_year), 3L)
  testthat::expect_identical(r_na$summary$year, c(2020L, 2021L))
  testthat::expect_identical(r_na$summary$n_polities_1083_stocks, c(0L, 0L))
  testthat::expect_equal(r_na$summary$stocks_1083_heads, c(10000, 20000))
  testthat::expect_equal(r_na$summary$meat_1089_tonnes, c(35, 0))
})

testthat::test_that("restricted provenance propagates from every optional input and empty tables", {
  base_st <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 100
  )
  base_p <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 200
  )
  base_m <- tibble::tribble(
    ~polity_code,    ~year, ~unit, ~value,
    "EGY-1979-2025", 2020L, "t",   50
  )
  base_t <- tibble::tribble(
    ~polity_code,    ~year, ~unit,       ~value,
    "EGY-1979-2025", 2020L, "1000 Head", 10
  )
  base_b <- tibble::tribble(
    ~polity_code,    ~year, ~unit,       ~value,
    "EGY-1979-2025", 2020L, "1000 Head", 30
  )
  mark_res <- function(df) {
    structure(df, whep_access = "restricted") |>
      whep::whep_carry_access()
  }

  cases <- list(
    whep::diagnose_other_birds_gap(base_st, meat_1089 = mark_res(base_m)),
    whep::diagnose_other_birds_gap(base_st, trade_1083 = mark_res(base_t)),
    whep::diagnose_other_birds_gap(base_st, broiler_trade = mark_res(base_b)),
    whep::diagnose_other_birds_gap(base_st, poultry_stocks = mark_res(base_p)),
    whep::diagnose_other_birds_gap(mark_res(base_st[0L, ]))
  )
  for (res in cases) {
    testthat::expect_identical(
      whep::whep_data_access(res$by_polity_year),
      "restricted"
    )
    testthat::expect_identical(
      whep::whep_data_access(res$summary),
      "restricted"
    )
    testthat::expect_error(
      whep::whep_assert_publishable(res$by_polity_year),
      class = "whep_restricted_publish"
    )
    testthat::expect_identical(
      whep::whep_data_access(res$catalog_audit),
      "unknown"
    )
    testthat::expect_identical(whep::whep_data_access(res$coef_gaps), "unknown")
  }
})

testthat::test_that("mocked cbs_trade_codes covers clean-routed and absent catalog branches", {
  empty_st <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    unit = character(),
    value = numeric()
  )

  # Case 1: item 1083 routed outside 'Chickens, broilers' and 1089 present.
  testthat::local_mocked_bindings(
    .ob_read_cbs_trade_csv = function() {
      tibble::tribble(
        ~item_code_trade, ~item_cbs,
        1083L,            "Other birds",
        1089L,            "Meat, Other"
      )
    },
    .package = "whep"
  )
  r_clean <- whep::diagnose_other_birds_gap(empty_st)
  tc1083 <- dplyr::filter(
    r_clean$catalog_audit,
    .data$catalog == "cbs_trade_codes.csv",
    .data$faostat_item_code == 1083L
  )
  testthat::expect_true(tc1083$present)
  testthat::expect_false(tc1083$broiler_contaminated)
  testthat::expect_false(tc1083$issue_flag)
  testthat::expect_match(tc1083$note, "outside 'Chickens, broilers'")

  # Case 2: both item 1083 and item 1089 absent from cbs_trade_codes.csv.
  testthat::local_mocked_bindings(
    .ob_read_cbs_trade_csv = function() {
      tibble::tibble(item_code_trade = integer(), item_cbs = character())
    },
    .package = "whep"
  )
  r_miss <- whep::diagnose_other_birds_gap(empty_st)
  tc_rows <- dplyr::filter(
    r_miss$catalog_audit,
    .data$catalog == "cbs_trade_codes.csv"
  )
  testthat::expect_equal(tc_rows$present, c(FALSE, FALSE))
  testthat::expect_equal(tc_rows$issue_flag, c(TRUE, TRUE))
  testthat::expect_true(all(is.na(tc_rows$mapped_target)))
})

testthat::test_that("remaining value, unit, element, and export/undirected trade-bound errors abort", {
  good <- tibble::tribble(
    ~polity_code,    ~year, ~unit,     ~value,
    "EGY-1979-2025", 2020L, "1000 An", 100
  )

  # Optional input not a data frame.
  testthat::expect_error(
    whep::diagnose_other_birds_gap(good, meat_1089 = "bad"),
    class = "whep_error_other_birds_schema"
  )
  # Invalid year/value/unit types and values.
  testthat::expect_error(
    whep::diagnose_other_birds_gap(dplyr::mutate(good, year = "2020")),
    class = "whep_error_other_birds_value"
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(dplyr::mutate(good, year = Inf)),
    class = "whep_error_other_birds_value"
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(dplyr::mutate(good, value = "100")),
    class = "whep_error_other_birds_value"
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(dplyr::mutate(good, value = Inf)),
    class = "whep_error_other_birds_value"
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(dplyr::mutate(good, unit = 1000)),
    class = "whep_error_other_birds_unit"
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(dplyr::mutate(good, unit = "   ")),
    class = "whep_error_other_birds_unit"
  )

  # Invalid element types: NA, numeric, and 0-row directed with non-char element.
  t_na_el <- tibble::tribble(
    ~polity_code,    ~year, ~element,      ~unit,       ~value,
    "EGY-1979-2025", 2020L, NA_character_, "1000 Head", 5
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(good, trade_1083 = t_na_el),
    class = "whep_error_other_birds_element"
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(
      good,
      trade_1083 = dplyr::mutate(t_na_el, element = 1L)
    ),
    class = "whep_error_other_birds_element"
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(
      good,
      trade_1083 = tibble::tibble(
        polity_code = character(),
        year = integer(),
        element = numeric(),
        unit = character(),
        value = numeric()
      )
    ),
    class = "whep_error_other_birds_element"
  )

  # Export-only trade bound violation (total OK: 6 <= 13, import OK: 1 <= 10,
  # export fails: 5 > 3).
  t_exp_bad <- tibble::tribble(
    ~polity_code,    ~year, ~element, ~unit,       ~value,
    "EGY-1979-2025", 2020L, "import", "1000 Head", 1,
    "EGY-1979-2025", 2020L, "export", "1000 Head", 5
  )
  b_exp_ok_tot <- tibble::tribble(
    ~polity_code,    ~year, ~element, ~unit,       ~value,
    "EGY-1979-2025", 2020L, "import", "1000 Head", 10,
    "EGY-1979-2025", 2020L, "export", "1000 Head", 3
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(
      good,
      trade_1083 = t_exp_bad,
      broiler_trade = b_exp_ok_tot
    ),
    class = "whep_error_other_birds_trade_bounds"
  )

  # Undirected trade bound violation and missing polity in broiler_trade.
  t_u <- tibble::tribble(
    ~polity_code,    ~year, ~unit,       ~value,
    "EGY-1979-2025", 2020L, "1000 Head", 10
  )
  b_u_small <- tibble::tribble(
    ~polity_code,    ~year, ~unit,       ~value,
    "EGY-1979-2025", 2020L, "1000 Head", 5
  )
  b_u_other <- tibble::tribble(
    ~polity_code,    ~year, ~unit,       ~value,
    "HKG-1898-2025", 2020L, "1000 Head", 50
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(
      good,
      trade_1083 = t_u,
      broiler_trade = b_u_small
    ),
    class = "whep_error_other_birds_trade_bounds"
  )
  testthat::expect_error(
    whep::diagnose_other_birds_gap(
      good,
      trade_1083 = t_u,
      broiler_trade = b_u_other
    ),
    class = "whep_error_other_birds_trade_bounds"
  )
})
