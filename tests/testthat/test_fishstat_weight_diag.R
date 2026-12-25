# Offline unit tests for diagnose_fishstat_weight_basis() (whep#1617).

.fsw_fixture_peru <- function() {
  prod_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,  ~unit,    ~weight_basis,        ~source_measure,
    2017L, "PER-1942-2025", 2763L,          "export", 95380,   "tonnes", "net_product_weight", "Q_tpw",
    2017L, "PER-1942-2025", 2764L,          "export", 1253750, "tonnes", "net_product_weight", "Q_tpw",
    2017L, "PER-1942-2025", 2765L,          "export", 36420,   "tonnes", "net_product_weight", "Q_tpw",
    2017L, "PER-1942-2025", 2766L,          "export", 176062,  "tonnes", "net_product_weight", "Q_tpw",
    2017L, "PER-1942-2025", 2765L,          "import", 7651,    "tonnes", "net_product_weight", "Q_tpw",
    2017L, "JPN-1952-2025", 2763L,          "import", 500000,  "tonnes", "net_product_weight", "Q_tpw"
  )
  live_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value, ~unit,            ~weight_basis,            ~source_measure,
    2017L, "PER-1942-2025", 2763L,          "export",          4532,   "1000 t",         "live_weight_equivalent", "Q_tlw",
    2017L, "PER-1942-2025", 2764L,          "export",          0,      "1000 t",         "live_weight_equivalent", "Q_tlw",
    2017L, "PER-1942-2025", 2765L,          "export",          39,     "1000 t",         "live_weight_equivalent", "Q_tlw",
    2017L, "PER-1942-2025", 2766L,          "export",          284,    "1000 t",         "live_weight_equivalent", "Q_tlw",
    2017L, "PER-1942-2025", 2765L,          "import",          11,     "1000 t",         "live_weight_equivalent", "Q_tlw",
    2017L, "PER-1942-2025", 2781L,          "export",          171,    "1000 t",         "live_weight_equivalent", "Q_tlw",
    2017L, "PER-1942-2025", 2763L,          "stock_variation", -47,    "1000 t",         "live_weight_equivalent", "Q_tlw",
    2017L, "PER-1942-2025", 2763L,          "food_kcal",       12,     "kcal/capita/d",  "live_weight_equivalent", "Q_tlw"
  )
  list(prod = prod_tbl, live = live_tbl)
}

testthat::test_that("equal mass tonnes with different weight bases cannot join silently", {
  prod_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~source_measure,
    2020L, "NOR-1800-2025", 2762L,          "export", 1000,   "tonnes", "Q_tpw",
    2020L, "NOR-1800-2025", 2765L,          "export", 500,    "tonnes", "Q_tpw"
  )
  live_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~source_measure,
    2020L, "NOR-1800-2025", 2762L,          "export", 2500,   "tonnes", "Q_tlw",
    2020L, "NOR-1800-2025", 2765L,          "export", 800,    "tonnes", "Q_tlw"
  )

  res <- whep::diagnose_fishstat_weight_basis(prod_tbl, live_tbl)

  testthat::expect_identical(res$basis_check$basis_status, "mismatch_declared")
  testthat::expect_true(res$basis_check$basis_mismatch)
  testthat::expect_false(res$basis_check$basis_unverified)
  testthat::expect_true(res$basis_check$both_mass_units)
  testthat::expect_true(res$basis_check$same_mass_unit_label)
  testthat::expect_true(res$basis_check$equal_unit_different_basis)

  testthat::expect_equal(res$cells$live_to_product_ratio, c(2.5, 1.6))
  testthat::expect_equal(res$cells$implied_understatement_t, c(1500, 300))
  testthat::expect_equal(
    res$cells$implied_understatement_share,
    c(1500 / 2500, 300 / 800)
  )
  testthat::expect_true(all(res$cells$flag_unstandardized_ratio))
  testthat::expect_equal(res$summary$pooled_ratio_both, 3300 / 1500)

  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      prod_tbl,
      live_tbl,
      basis_policy = "abort"
    ),
    class = "whep_fishstat_weight_basis_mismatch"
  )

  # Same verified basis passes strict abort mode cleanly.
  live_same <- dplyr::mutate(prod_tbl, source_measure = "Q_tlw")
  res_same <- whep::diagnose_fishstat_weight_basis(
    live_same,
    live_tbl,
    basis_policy = "abort"
  )
  testthat::expect_identical(
    res_same$basis_check$basis_status,
    "same_declared_basis"
  )
  testthat::expect_false(res_same$basis_check$basis_mismatch)
  testthat::expect_false(res_same$basis_check$basis_unverified)
  testthat::expect_false(res_same$basis_check$equal_unit_different_basis)
})

testthat::test_that("unlabelled mass-only inputs flag unverified basis and abort in strict mode", {
  prod_legacy <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,
    2019L, "ESP-1800-2025", 2766L,          "import", 100,    "tonnes",
    2019L, "ESP-1800-2025", 2767L,          "import", 100,    "tonnes"
  )
  live_legacy <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,
    2019L, "ESP-1800-2025", 2766L,          "import", 102,    "tonnes",
    2019L, "ESP-1800-2025", 2767L,          "import", 320,    "tonnes"
  )

  res <- whep::diagnose_fishstat_weight_basis(prod_legacy, live_legacy)

  testthat::expect_identical(res$basis_check$basis_status, "both_unlabelled")
  testthat::expect_true(is.na(res$basis_check$basis_mismatch))
  testthat::expect_true(res$basis_check$basis_unverified)
  testthat::expect_equal(res$cells$flag_unstandardized_ratio, c(FALSE, TRUE))
  testthat::expect_equal(res$summary$n_ratio_flagged, 1L)
  testthat::expect_true(res$summary$flag_unstandardized_ratio)

  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      prod_legacy,
      live_legacy,
      basis_policy = "abort"
    ),
    class = "whep_fishstat_weight_basis_mismatch"
  )

  # One-sided unlabelled inputs report which side is missing basis metadata.
  live_tagged <- dplyr::mutate(
    live_legacy,
    unit_basis = "live_weight_equivalent"
  )
  res_one <- whep::diagnose_fishstat_weight_basis(prod_legacy, live_tagged)
  testthat::expect_identical(
    res_one$basis_check$basis_status,
    "unlabelled_product_basis"
  )
  testthat::expect_true(res_one$basis_check$basis_unverified)
})

testthat::test_that("mixed or contradictory basis metadata within an input is flagged and rejected", {
  prod_mixed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,            ~source_measure,
    2020L, "CHL-1902-2025", 2763L,          "export", 1000,   "tonnes", "live_weight_equivalent", "Q_tpw"
  )
  live_ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    2020L, "CHL-1902-2025", 2763L,          "export", 2000,   "tonnes", "live_weight_equivalent"
  )

  res <- whep::diagnose_fishstat_weight_basis(prod_mixed, live_ok)
  testthat::expect_identical(res$basis_check$product_weight_basis, "mixed")
  testthat::expect_identical(res$basis_check$basis_status, "mixed_within_input")
  testthat::expect_true(res$basis_check$basis_mismatch)

  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      prod_mixed,
      live_ok,
      basis_policy = "abort"
    ),
    class = "whep_fishstat_weight_basis_mismatch"
  )
})

testthat::test_that("unit scaling, non-trade FBS rows, rollups, and mass invariants hold", {
  testthat::skip_if_not_installed("pointblank")

  fx <- .fsw_fixture_peru()
  res <- whep::diagnose_fishstat_weight_basis(fx$prod, fx$live)

  pointblank::expect_col_exists(
    res$cells,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "item_cbs_name",
      "element",
      "product_weight_t",
      "live_weight_t",
      "cell_status",
      "live_to_product_ratio",
      "implied_understatement_t",
      "implied_understatement_share",
      "flag_unstandardized_ratio",
      "exposed_trade_fill"
    )
  )
  pointblank::expect_col_vals_not_null(
    res$summary,
    c("pooled_ratio_both", "pooled_ratio_all", "exposed_fill_t")
  )

  # Peru 2017 2764 Marine Fish Other export: FBS = 0 while FishStat = 1,253,750 t.
  per_2764 <- dplyr::filter(
    res$cells,
    .data$polity_code == "PER-1942-2025",
    .data$item_cbs_code == 2764L
  )
  testthat::expect_identical(per_2764$cell_status, "live_zero_prod_pos")
  testthat::expect_true(per_2764$exposed_trade_fill)
  testthat::expect_equal(per_2764$product_weight_t, 1253750)
  testthat::expect_equal(per_2764$live_weight_t, 0)
  testthat::expect_equal(per_2764$live_to_product_ratio, 0)

  # Japan 2017 absent from live_trade -> live_missing_prod_pos, exposed fill.
  jpn_row <- dplyr::filter(res$cells, .data$polity_code == "JPN-1952-2025")
  testthat::expect_identical(jpn_row$cell_status, "live_missing_prod_pos")
  testthat::expect_true(jpn_row$exposed_trade_fill)
  testthat::expect_equal(jpn_row$product_weight_t, 500000)

  # Peru 2017 2781 Fish, Body Oil absent from product_trade -> prod_absent_live_pos.
  oil_row <- dplyr::filter(res$cells, .data$item_cbs_code == 2781L)
  testthat::expect_identical(oil_row$cell_status, "prod_absent_live_pos")
  testthat::expect_false(oil_row$exposed_trade_fill)
  testthat::expect_equal(oil_row$live_weight_t, 171000)

  # Peru all-items polity rollup cancels cross-item swaps between 2763 & 2764.
  per_pol <- dplyr::filter(res$by_polity, .data$polity_code == "PER-1942-2025")
  expected_per_prod <- 95380 + 1253750 + 36420 + 176062 + 7651
  expected_per_live <- (4532 + 0 + 39 + 284 + 11 + 171) * 1000
  testthat::expect_equal(per_pol$product_weight_all_t, expected_per_prod)
  testthat::expect_equal(per_pol$live_weight_all_t, expected_per_live)
  testthat::expect_equal(
    per_pol$all_items_pooled_ratio,
    expected_per_live / expected_per_prod
  )
  testthat::expect_equal(per_pol$exposed_fill_t, 1253750)

  # Exact mass-conservation invariants across all rollup tables.
  tot_p <- sum(res$cells$product_weight_t, na.rm = TRUE)
  tot_l <- sum(res$cells$live_weight_t, na.rm = TRUE)
  tot_exp <- sum(
    res$cells$product_weight_t[res$cells$exposed_trade_fill],
    na.rm = TRUE
  )
  testthat::expect_equal(res$summary$product_weight_all_t, tot_p)
  testthat::expect_equal(sum(res$by_item$product_weight_all_t), tot_p)
  testthat::expect_equal(sum(res$by_polity$product_weight_all_t), tot_p)
  testthat::expect_equal(sum(res$by_year$product_weight_all_t), tot_p)

  testthat::expect_equal(res$summary$live_weight_all_t, tot_l)
  testthat::expect_equal(sum(res$by_item$live_weight_all_t), tot_l)
  testthat::expect_equal(sum(res$by_polity$live_weight_all_t), tot_l)
  testthat::expect_equal(sum(res$by_year$live_weight_all_t), tot_l)

  testthat::expect_equal(res$summary$exposed_fill_t, tot_exp)
  testthat::expect_equal(sum(res$by_item$exposed_fill_t), tot_exp)
  testthat::expect_equal(sum(res$by_polity$exposed_fill_t), tot_exp)
  testthat::expect_equal(sum(res$by_year$exposed_fill_t), tot_exp)

  # Verify kg scaling also converts cleanly to tonnes.
  prod_kg <- dplyr::mutate(fx$prod, value = .data$value * 1000, unit = "kg")
  res_kg <- whep::diagnose_fishstat_weight_basis(prod_kg, fx$live)
  testthat::expect_equal(
    res_kg$summary$product_weight_all_t,
    res$summary$product_weight_all_t
  )
})

testthat::test_that("classified raw FishStat candidate schema filters held rows and preserves all-NA groups", {
  candidate <- tibble::tribble(
    ~Year, ~`Polity Code`,  ~`Item Code`, ~Element,          ~Value,  ~Unit,    ~`Weight Basis`,      ~`Source Measure`, ~`Coverage Status`, ~`Classification Status`,
    2021L, "NOR-1800-2025", 2761L,        "Export quantity", 400,     "tonnes", "net_product_weight", "Q_tpw",           "adopted",          "classified",
    2021L, "NOR-1800-2025", 2761L,        "Export quantity", 600,     "tonnes", "net_product_weight", "Q_tpw",           "adopted",          "classified",
    2021L, "NOR-1800-2025", 2762L,        "Export quantity", NA_real_, "tonnes", "net_product_weight", "Q_tpw",           "adopted",          "classified",
    2021L, "NOR-1800-2025", NA_integer_,  "Export quantity", 5000,    "tonnes", "net_product_weight", "Q_tpw",           "adopted",          "held_scope",
    2021L, NA_character_,   2761L,        "Export quantity", 9000,    "tonnes", "net_product_weight", "Q_tpw",           "polity_not_live",  "classified"
  )
  live_tbl <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    2021L, "NOR-1800-2025",        2761L,          "export", 1500,   "tonnes", "live_weight_equivalent",
    2021L, "NOR-1800-2025",        2762L,          "export", 200,    "tonnes", "live_weight_equivalent"
  )

  res <- whep::diagnose_fishstat_weight_basis(candidate, live_tbl)

  testthat::expect_equal(res$summary$n_product_held_coverage, 1L)
  testthat::expect_equal(res$summary$n_product_held_class, 1L)

  row_2761 <- dplyr::filter(res$cells, .data$item_cbs_code == 2761L)
  testthat::expect_equal(row_2761$product_weight_t, 1000)
  testthat::expect_equal(row_2761$live_weight_t, 1500)
  testthat::expect_equal(row_2761$live_to_product_ratio, 1.5)

  # All-NA commodity group stays NA rather than silently becoming zero.
  row_2762 <- dplyr::filter(res$cells, .data$item_cbs_code == 2762L)
  testthat::expect_true(is.na(row_2762$product_weight_t))
  testthat::expect_identical(row_2762$cell_status, "prod_absent_live_pos")
})

testthat::test_that("years, items, ratio_bounds, and disjoint-year empty results work cleanly", {
  prod_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    2009L, "ESP-1800-2025", 2765L,          "import", 100,    "tonnes", "net_product_weight",
    2010L, "ESP-1800-2025", 2765L,          "import", 200,    "tonnes", "net_product_weight",
    2010L, "ESP-1800-2025", 2766L,          "import", 300,    "tonnes", "net_product_weight"
  )
  live_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    2010L, "ESP-1800-2025", 2765L,          "import", 240,    "tonnes", "live_weight_equivalent",
    2010L, "ESP-1800-2025", 2766L,          "import", 330,    "tonnes", "live_weight_equivalent"
  )

  # Default years = NULL restricts to overlapping year 2010 only.
  res_ov <- whep::diagnose_fishstat_weight_basis(prod_tbl, live_tbl)
  testthat::expect_equal(res_ov$summary$n_overlap_years, 1L)
  testthat::expect_equal(res_ov$by_year$year, 2010L)

  # Explicit years = 2009:2010 surfaces the non-overlapping 2009 row as missing.
  res_full <- whep::diagnose_fishstat_weight_basis(
    prod_tbl,
    live_tbl,
    years = 2009L:2010L,
    items = 2765L,
    ratio_bounds = c(0.8, 1.25)
  )
  testthat::expect_equal(res_full$by_year$year, c(2009L, 2010L))
  testthat::expect_equal(unique(res_full$cells$item_cbs_code), 2765L)
  testthat::expect_false(res_full$summary$flag_unstandardized_ratio)
  testthat::expect_equal(res_full$summary$exposed_fill_t, 100)

  # Disjoint years return typed zero-row frames and a 1-row summary.
  res_empty <- whep::diagnose_fishstat_weight_basis(
    dplyr::filter(prod_tbl, .data$year == 2009L),
    live_tbl
  )
  testthat::expect_equal(nrow(res_empty$cells), 0L)
  testthat::expect_equal(nrow(res_empty$by_item), 0L)
  testthat::expect_equal(nrow(res_empty$by_polity), 0L)
  testthat::expect_equal(nrow(res_empty$by_year), 0L)
  testthat::expect_equal(nrow(res_empty$summary), 1L)
  testthat::expect_equal(res_empty$summary$n_overlap_years, 0L)
  testthat::expect_true(res_empty$basis_check$basis_mismatch)
})

testthat::test_that("restricted provenance propagates from either input on non-empty and empty results", {
  fx <- .fsw_fixture_peru()

  # Public inputs remain unmarked and publishable.
  res_pub <- whep::diagnose_fishstat_weight_basis(fx$prod, fx$live)
  testthat::expect_identical(whep::whep_data_access(res_pub), "unknown")
  testthat::expect_silent(whep::whep_assert_publishable(res_pub))

  # Restricted right-hand input with data_access column already dropped.
  live_restr <- whep::whep_carry_access(
    dplyr::mutate(fx$live, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  testthat::expect_identical(whep::whep_data_access(live_restr), "restricted")

  res_r <- whep::diagnose_fishstat_weight_basis(fx$prod, live_restr)
  purrr::walk(res_r, function(tbl) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(tbl),
      class = "whep_restricted_publish"
    )
  })

  # Empty-overlap path also preserves restricted provenance on every table.
  res_r_empty <- whep::diagnose_fishstat_weight_basis(
    fx$prod,
    live_restr,
    years = 1999L
  )
  purrr::walk(res_r_empty, function(tbl) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(tbl),
      class = "whep_restricted_publish"
    )
  })
})

testthat::test_that("input validation aborts with classed errors on malformed arguments", {
  fx <- .fsw_fixture_peru()

  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis("not_a_df", fx$live),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      dplyr::select(fx$prod, -"polity_code"),
      fx$live
    ),
    class = "whep_fishstat_weight_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      dplyr::mutate(fx$prod, unit = "heads"),
      fx$live
    ),
    class = "whep_fishstat_weight_invalid_unit"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      dplyr::mutate(fx$prod, value = -10),
      fx$live
    ),
    class = "whep_fishstat_weight_invalid_value"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      dplyr::mutate(fx$prod, value = Inf),
      fx$live
    ),
    class = "whep_fishstat_weight_invalid_value"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      fx$prod,
      fx$live,
      ratio_bounds = c(1.2, 0.8)
    ),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      fx$prod,
      fx$live,
      years = 2017.5
    ),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      fx$prod,
      fx$live,
      basis_policy = "silently_ignore"
    )
  )
})
