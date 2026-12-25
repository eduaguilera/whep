# Policy 11 polity_code-native tests for R/sjos_n_run.R helpers.

testthat::test_that(".sjr_cbs_food runs natively on polity_code with exact parity", {
  cbs_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit,    ~food, ~import,
    2010L, 68L,        2511L,          "tonnes", 25,    5,
    2010L, 68L,        2731L,          "tonnes", 2,     0,
    2010L, 87L,        2731L,          "tonnes", 2645,  0,
    2010L, 87L,        2744L,          "tonnes", 1661,  NA,
    2010L, 87L,        866L,           "heads",  0,     0
  )
  code_map <- c("68" = "FRA-1919-2025", "87" = "GLP-1816-2025")
  cbs_pol <- cbs_area |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")

  food_legacy <- suppressWarnings(whep:::.sjr_cbs_food(2010L, cbs_area))
  testthat::expect_warning(
    food_pol <- whep:::.sjr_cbs_food(2010L, cbs_pol),
    "Guadeloupe \\(GLP-1816-2025, 1 polity-year\\)"
  )
  testthat::expect_true("polity_code" %in% names(food_pol))
  testthat::expect_false("area_code" %in% names(food_pol))
  testthat::expect_equal(unique(food_pol$polity_code), "FRA-1919-2025")
  testthat::expect_equal(food_pol$food_t, food_legacy$food_t)
  testthat::expect_equal(food_pol$item_cbs_code, food_legacy$item_cbs_code)

  testthat::expect_error(
    whep:::.sjr_cbs_food(2010L, dplyr::select(cbs_pol, -"polity_code")),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that(".sjr_reconcile_band, .sjr_band_table, and .sjr_add_population run polity_code-only", {
  band_pol <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    floor_g_cap_day = c(50, 52),
    ceiling_g_cap_day = c(75, 78),
    prevalence_protein_deficit = c(0.1, 0.2),
    prevalence_protein_excess = c(0.3, 0.4),
    people_under = c(10, 40),
    people_over = c(30, 80),
    method_quality = "tier1a"
  )
  nour_pol <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    population = c(100, 200),
    method_population = "supplied"
  )
  country_pol <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    exceedance_n_t = c(5, 10)
  )

  with_pop <- whep:::.sjr_add_population(country_pol, nour_pol)
  testthat::expect_true("polity_code" %in% names(with_pop))
  testthat::expect_false("area_code" %in% names(with_pop))
  testthat::expect_equal(with_pop$population, c(100, 200))

  band_tbl <- whep:::.sjr_band_table(
    list(nourishment_band = band_pol, nourishment = nour_pol),
    whep:::.sjr_options()
  )
  testthat::expect_true("polity_code" %in% names(band_tbl))
  testthat::expect_false("area_code" %in% names(band_tbl))
  testthat::expect_equal(band_tbl$population, c(100, 200))

  check <- whep:::.sjr_reconcile_band(band_tbl, with_pop, 2015L)
  testthat::expect_equal(check$band_reconciliation_status, "pass")
  testthat::expect_equal(check$band_max_headcount_excess, -60)

  # Population mismatch aborts cleanly on polity_code
  testthat::expect_error(
    whep:::.sjr_reconcile_band(
      band_tbl,
      dplyr::mutate(with_pop, population = c(101, 200)),
      2015L
    ),
    class = "whep_sjr_unreconciled"
  )
})

testthat::test_that(".sjr_fbs_coverage filters year-aware polity_code coverage offline (#1563)", {
  cov <- tibble::tribble(
    ~year, ~polity_code,
    2010L, "ARM-1991-2025",
    2015L, "AFG-1919-2025"
  )
  out_2015 <- whep:::.sjr_fbs_coverage(2015L, fbs_coverage = cov)
  testthat::expect_equal(out_2015$year, 2015L)
  testthat::expect_equal(out_2015$polity_code, "AFG-1919-2025")
  out_1950 <- whep:::.sjr_fbs_coverage(1950L, fbs_coverage = cov)
  testthat::expect_equal(nrow(out_1950), 0L)
})

testthat::test_that(".sjr_drop_untraded_food ignores floating-point import dust (#1926)", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~food, ~import,
    2010L, "FRA-1919-2025", 2511L,          "tonnes", 25,    0.01,
    2010L, "FRA-1919-2025", 2731L,          "tonnes", 2,     0,
    2010L, "PRI-1800-2025", 2731L,          "tonnes", 2645,  0,
    2010L, "PRI-1800-2025", 2744L,          "tonnes", 1661,  0,
    2010L, "PRI-1800-2025", 2105L,          "tonnes", 0,     1.136868e-13,
    2010L, "GLP-1816-2025", 2731L,          "tonnes", 1000,  0,
    2010L, "GLP-1816-2025", 2105L,          "tonnes", 0,     -1e-13,
    2010L, "MTQ-1816-2025", 2731L,          "tonnes", 500,   NA_real_
  )

  testthat::expect_warning(
    food <- whep:::.sjr_cbs_food(2010L, cbs),
    class = "whep_sjr_food_untraded"
  )
  testthat::expect_setequal(food$polity_code, "FRA-1919-2025")
  testthat::expect_equal(sum(food$food_t), 27)
  testthat::expect_warning(
    whep:::.sjr_cbs_food(2010L, cbs),
    "Puerto Rico \\(PRI-1800-2025, 1 polity-year\\)"
  )
  testthat::expect_warning(
    whep:::.sjr_cbs_food(2010L, cbs),
    "Guadeloupe \\(GLP-1816-2025, 1 polity-year\\)"
  )
  testthat::expect_warning(
    whep:::.sjr_cbs_food(2010L, cbs),
    "Martinique \\(MTQ-1816-2025, 1 polity-year\\)"
  )
})

testthat::test_that(".sjr_reconcile handles NA states and .sjr_cbs_food preserves restricted provenance", {
  grid <- tibble::tribble(
    ~cell_id, ~coverage_state, ~attribution_record_type, ~cell_positive_overshoot_n_t, ~exceedance_n_t, ~unallocated_positive_overshoot_n_t,
    1L,       "valid",         "crop_allocation",        10,                           6,               0,
    1L,       "valid",         "crop_allocation",        10,                           2,               0,
    1L,       "valid",         "unallocated_residual",   10,                           0,               2,
    2L,       NA_character_,   "crop_allocation",        99,                           99,              0,
    3L,       "valid",         NA_character_,            5,                            99,              5
  )
  out <- list(
    boundary_surplus = list(
      grid = grid,
      country = tibble::tibble(exceedance_n_t = 8)
    ),
    country_table = list(
      country = tibble::tibble(exceedance_n_t = 8),
      diagnostics = tibble::tibble(
        year = 2015L,
        cell_exceedance_n_t = 15,
        unallocated_exceedance_n_t = 7,
        exceedance_gap_n_t = 0
      )
    ),
    sjos_class = tibble::tibble(exceedance_n_t = 8)
  )
  rec <- whep:::.sjr_reconcile(out, 2015L)
  testthat::expect_identical(rec$reconciliation_status, "pass")
  testthat::expect_equal(rec$reconciliation_cell_exceedance_n_t, 15)
  testthat::expect_equal(rec$reconciliation_crop_exceedance_n_t, 8)
  testthat::expect_equal(rec$reconciliation_unallocated_n_t, 7)

  cbs_r <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~food, ~import, ~data_access,
      2015L, "FRA-1919-2025", 2511L,          "tonnes", 100,   10,      "restricted",
      2015L, "GLP-1816-2025", 2511L,          "tonnes", 20,    0,       "restricted"
    )
  )
  food_r <- suppressWarnings(whep:::.sjr_cbs_food(2015L, cbs_r))
  testthat::expect_identical(whep::whep_data_access(food_r), "restricted")
  testthat::expect_identical(food_r$polity_code, "FRA-1919-2025")
  testthat::expect_equal(food_r$food_t, 100)
})
