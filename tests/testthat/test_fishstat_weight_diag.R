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

testthat::test_that("basis_check covers all remaining basis statuses, synonyms, and unit omissions", {
  base_p <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,
    2020L, "NOR-1800-2025", 2762L,          "export", 1000,   "tonnes"
  )
  base_l <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,
    2020L, "NOR-1800-2025", 2762L,          "export", 2000,   "tonnes"
  )

  # unlabelled_live_basis: product declared, live unlabelled
  p_decl <- dplyr::mutate(base_p, weight_basis = "net_product_weight")
  res_ul <- whep::diagnose_fishstat_weight_basis(p_decl, base_l)
  testthat::expect_identical(
    res_ul$basis_check$basis_status,
    "unlabelled_live_basis"
  )
  testthat::expect_true(is.na(res_ul$basis_check$basis_mismatch))
  testthat::expect_true(res_ul$basis_check$basis_unverified)
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      p_decl,
      base_l,
      basis_policy = "abort"
    ),
    class = "whep_fishstat_weight_basis_mismatch"
  )

  # unrecognised_basis: identical non-standard basis on both sides
  p_dry <- dplyr::mutate(base_p, weight_basis = "dry_weight")
  l_dry <- dplyr::mutate(base_l, weight_basis = "dry_weight")
  res_ur <- whep::diagnose_fishstat_weight_basis(p_dry, l_dry)
  testthat::expect_identical(
    res_ur$basis_check$basis_status,
    "unrecognised_basis"
  )
  testthat::expect_true(is.na(res_ur$basis_check$basis_mismatch))
  testthat::expect_true(res_ur$basis_check$basis_unverified)
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(p_dry, l_dry, basis_policy = "abort"),
    class = "whep_fishstat_weight_basis_mismatch"
  )

  # other_declared_mismatch: swapped known bases and custom vs known basis
  p_live <- dplyr::mutate(base_p, weight_basis = "live_weight_equivalent")
  l_prod <- dplyr::mutate(base_l, weight_basis = "net_product_weight")
  res_sw <- whep::diagnose_fishstat_weight_basis(p_live, l_prod)
  testthat::expect_identical(
    res_sw$basis_check$basis_status,
    "other_declared_mismatch"
  )
  testthat::expect_true(res_sw$basis_check$basis_mismatch)
  testthat::expect_false(res_sw$basis_check$basis_unverified)
  testthat::expect_true(res_sw$basis_check$equal_unit_different_basis)
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      p_live,
      l_prod,
      basis_policy = "abort"
    ),
    class = "whep_fishstat_weight_basis_mismatch"
  )

  # same_declared_basis on net_product_weight passes abort mode cleanly
  res_sb <- whep::diagnose_fishstat_weight_basis(
    p_decl,
    l_prod,
    basis_policy = "abort"
  )
  testthat::expect_identical(
    res_sb$basis_check$basis_status,
    "same_declared_basis"
  )
  testthat::expect_false(res_sb$basis_check$basis_mismatch)
  testthat::expect_false(res_sb$basis_check$basis_unverified)

  # mixed_within_input on live_trade side
  l_mix <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    2020L, "NOR-1800-2025", 2762L,          "export", 1000,   "tonnes", "live_weight_equivalent",
    2020L, "NOR-1800-2025", 2765L,          "export", 500,    "tonnes", "net_product_weight"
  )
  res_ml <- whep::diagnose_fishstat_weight_basis(p_decl, l_mix)
  testthat::expect_identical(res_ml$basis_check$live_weight_basis, "mixed")
  testthat::expect_identical(
    res_ml$basis_check$basis_status,
    "mixed_within_input"
  )
  testthat::expect_true(res_ml$basis_check$basis_mismatch)
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(p_decl, l_mix, basis_policy = "abort"),
    class = "whep_fishstat_weight_basis_mismatch"
  )

  # Token synonyms, Title Case Unit Basis, and multi-unit mass scaling
  prod_syn <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,              ~`Unit Basis`,
    2020L, "NOR-1800-2025", 2762L,          "e",      500000, "kilograms",        "Tonnes - net product weight",
    2020L, "NOR-1800-2025", 2762L,          "E",      500,    "metric tonnes",    "tpw",
    2020L, "NOR-1800-2025", 2765L,          "i",      0.5,    "thousand tonnes",  "product_weight"
  )
  live_syn <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value, ~unit,     ~`Unit Basis`,
    2020L, "NOR-1800-2025", 2762L,          "Export quantity", 2,      "kt",      "Tonnes - live weight",
    2020L, "NOR-1800-2025", 2765L,          "Import quantity", 750,    "tonne",   "fbs_live_weight"
  )
  res_syn <- whep::diagnose_fishstat_weight_basis(prod_syn, live_syn)
  testthat::expect_identical(
    res_syn$basis_check$basis_status,
    "mismatch_declared"
  )
  testthat::expect_true(res_syn$basis_check$both_mass_units)
  testthat::expect_false(res_syn$basis_check$same_mass_unit_label)
  testthat::expect_equal(res_syn$cells$product_weight_t, c(1000, 500))
  testthat::expect_equal(res_syn$cells$live_weight_t, c(2000, 750))
  testthat::expect_equal(res_syn$cells$live_to_product_ratio, c(2, 1.5))

  # Missing unit column sets both_mass_units = FALSE and keeps unit scale = 1
  p_no_u <- dplyr::select(p_decl, -"unit")
  l_no_u <- dplyr::mutate(
    dplyr::select(base_l, -"unit"),
    weight_basis = "live_weight_equivalent"
  )
  res_no_u <- whep::diagnose_fishstat_weight_basis(p_no_u, l_no_u)
  testthat::expect_false(res_no_u$basis_check$both_mass_units)
  testthat::expect_false(res_no_u$basis_check$same_mass_unit_label)
  testthat::expect_false(res_no_u$basis_check$equal_unit_different_basis)
  testthat::expect_true(is.na(res_no_u$basis_check$product_units))
  testthat::expect_equal(res_no_u$cells$live_to_product_ratio, 2)

  # basis_policy = "abort" fires before year filtering even on disjoint years
  l_disj <- dplyr::mutate(
    base_l,
    year = 2021L,
    weight_basis = "live_weight_equivalent"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      p_decl,
      l_disj,
      basis_policy = "abort"
    ),
    class = "whep_fishstat_weight_basis_mismatch"
  )
})

testthat::test_that("handles zero/NA cells, unknown items, empty/held paths, and schema parity", {
  # both_zero_or_na cells and unknown item_cbs_code (99999L)
  prod_z <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,   ~unit,    ~weight_basis,
    2020L, "PER-1942-2025", 2763L,          "export", 0,        "tonnes", "net_product_weight",
    2020L, "PER-1942-2025", 99999L,         "export", NA_real_, "tonnes", "net_product_weight"
  )
  live_z <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,   ~unit,    ~weight_basis,
    2020L, "PER-1942-2025", 2763L,          "export", 0,        "tonnes", "live_weight_equivalent",
    2020L, "PER-1942-2025", 99999L,         "export", 0,        "tonnes", "live_weight_equivalent"
  )
  res_z <- whep::diagnose_fishstat_weight_basis(prod_z, live_z)
  testthat::expect_true(all(res_z$cells$cell_status == "both_zero_or_na"))
  testthat::expect_true(all(is.na(res_z$cells$live_to_product_ratio)))
  testthat::expect_true(all(is.na(res_z$cells$implied_understatement_t)))
  testthat::expect_false(any(res_z$cells$flag_unstandardized_ratio))
  testthat::expect_false(any(res_z$cells$exposed_trade_fill))
  testthat::expect_true(is.na(
    res_z$cells$item_cbs_name[res_z$cells$item_cbs_code == 99999L]
  ))
  testthat::expect_equal(res_z$summary$n_both_positive, 0L)
  testthat::expect_true(is.na(res_z$summary$pooled_ratio_both))
  testthat::expect_true(is.na(res_z$summary$median_cell_ratio))
  testthat::expect_true(is.na(res_z$summary$share_live_gt_product))
  testthat::expect_false(res_z$summary$flag_unstandardized_ratio)

  # Duplicate key with mixed NA + numeric preserves numeric sum
  prod_dup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,   ~unit,    ~weight_basis,
    2020L, "PER-1942-2025", 2763L,          "export", NA_real_, "tonnes", "net_product_weight",
    2020L, "PER-1942-2025", 2763L,          "export", 400,      "tonnes", "net_product_weight"
  )
  live_dup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    2020L, "PER-1942-2025", 2763L,          "export", 600,    "tonnes", "live_weight_equivalent"
  )
  res_dup <- whep::diagnose_fishstat_weight_basis(prod_dup, live_dup)
  testthat::expect_equal(res_dup$cells$product_weight_t, 400)
  testthat::expect_equal(res_dup$cells$live_to_product_ratio, 1.5)

  # All-held candidate rows and invalid-key-only rows return typed empty frames
  all_held <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,        ~coverage_status,  ~classification_status,
    2020L, "NOR-1800-2025", 2763L,          "export", 100,    "tonnes", "net_product_weight", "polity_not_live", "classified",
    2020L, "NOR-1800-2025", 2763L,          "export", 200,    "tonnes", "net_product_weight", "adopted",         "held_scope"
  )
  res_held <- whep::diagnose_fishstat_weight_basis(all_held, live_dup)
  testthat::expect_equal(nrow(res_held$cells), 0L)
  testthat::expect_equal(res_held$summary$n_product_held_coverage, 1L)
  testthat::expect_equal(res_held$summary$n_product_held_class, 1L)

  bad_key <- tibble::tribble(
    ~year,         ~polity_code, ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    NA_integer_,   "PER-1942-2025", 2763L,       "export", 100,    "tonnes", "net_product_weight",
    2020L,         "   ",           2763L,       "export", 200,    "tonnes", "net_product_weight"
  )
  res_bk <- whep::diagnose_fishstat_weight_basis(bad_key, live_dup)
  testthat::expect_equal(nrow(res_bk$cells), 0L)

  # All-NA logical value column is accepted without aborting
  na_lgl <- tibble::tibble(
    year = 2020L,
    polity_code = "PER-1942-2025",
    item_cbs_code = 2763L,
    element = "export",
    value = NA,
    unit = "tonnes",
    weight_basis = "net_product_weight"
  )
  res_na_lgl <- whep::diagnose_fishstat_weight_basis(na_lgl, live_dup)
  testthat::expect_identical(
    res_na_lgl$cells$cell_status,
    "prod_absent_live_pos"
  )

  # 0-row inputs match non-empty schema names and column types exactly
  empty_p <- prod_dup[0L, , drop = FALSE]
  empty_l <- live_dup[0L, , drop = FALSE]
  res_e0 <- whep::diagnose_fishstat_weight_basis(empty_p, empty_l)
  for (nm in names(res_dup)) {
    testthat::expect_identical(names(res_e0[[nm]]), names(res_dup[[nm]]))
    testthat::expect_identical(
      vapply(res_e0[[nm]], typeof, character(1L)),
      vapply(res_dup[[nm]], typeof, character(1L))
    )
  }
})

testthat::test_that("multi-year multi-polity rollups satisfy quantiles, ordering, and invariants", {
  prod_m <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    2017L, "NOR-1800-2025", 2763L,          "export", 100,    "tonnes", "net_product_weight",
    2018L, "NOR-1800-2025", 2763L,          "export", 100,    "tonnes", "net_product_weight",
    2019L, "NOR-1800-2025", 2763L,          "export", 100,    "tonnes", "net_product_weight",
    2017L, "ESP-1800-2025", 2763L,          "export", 100,    "tonnes", "net_product_weight",
    2018L, "ESP-1800-2025", 2764L,          "export", 100,    "tonnes", "net_product_weight",
    2017L, "CHL-1902-2025", 2765L,          "import", 250,    "tonnes", "net_product_weight"
  )
  live_m <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    2017L, "NOR-1800-2025", 2763L,          "export", 120,    "tonnes", "live_weight_equivalent",
    2018L, "NOR-1800-2025", 2763L,          "export", 200,    "tonnes", "live_weight_equivalent",
    2019L, "NOR-1800-2025", 2763L,          "export", 400,    "tonnes", "live_weight_equivalent",
    2017L, "ESP-1800-2025", 2763L,          "export", 150,    "tonnes", "live_weight_equivalent",
    2018L, "ESP-1800-2025", 2764L,          "export", 50,     "tonnes", "live_weight_equivalent",
    2017L, "CHL-1902-2025", 2765L,          "import", 0,      "tonnes", "live_weight_equivalent"
  )

  res <- whep::diagnose_fishstat_weight_basis(prod_m, live_m)

  # Exact quantiles and share_live_gt_product on item 2763 export (4 cells)
  exp_r <- c(1.2, 1.5, 2.0, 4.0)
  row_2763 <- dplyr::filter(
    res$by_item,
    .data$item_cbs_code == 2763L,
    .data$element == "export"
  )
  testthat::expect_equal(row_2763$n_both_positive, 4L)
  testthat::expect_equal(
    row_2763$p25_cell_ratio,
    as.numeric(stats::quantile(exp_r, 0.25, names = FALSE))
  )
  testthat::expect_equal(
    row_2763$median_cell_ratio,
    as.numeric(stats::quantile(exp_r, 0.5, names = FALSE))
  )
  testthat::expect_equal(
    row_2763$p75_cell_ratio,
    as.numeric(stats::quantile(exp_r, 0.75, names = FALSE))
  )
  testthat::expect_equal(row_2763$share_live_gt_product, 1)

  # ESP cross-item swap cancels in all_items_pooled_ratio (200/200 = 1.0)
  esp_pol <- dplyr::filter(res$by_polity, .data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_pol$n_years, 2L)
  testthat::expect_equal(esp_pol$year_min, 2017L)
  testthat::expect_equal(esp_pol$year_max, 2018L)
  testthat::expect_equal(esp_pol$all_items_pooled_ratio, 1)
  testthat::expect_equal(esp_pol$implied_understatement_all_t, 0)
  testthat::expect_false(esp_pol$flag_unstandardized_ratio)

  # by_polity ordering: NOR (|420|), CHL (NA -> 0, exposed 250), ESP (0, exp 0)
  testthat::expect_identical(
    res$by_polity$polity_code,
    c("NOR-1800-2025", "CHL-1902-2025", "ESP-1800-2025")
  )
  nor_pol <- res$by_polity[1L, ]
  testthat::expect_equal(nor_pol$n_years, 3L)
  testthat::expect_equal(nor_pol$year_min, 2017L)
  testthat::expect_equal(nor_pol$year_max, 2019L)

  # Cross-table count and tonnage invariants
  sm <- res$summary
  testthat::expect_equal(sm$n_overlap_years, 3L)
  testthat::expect_equal(sm$year_min, 2017L)
  testthat::expect_equal(sm$year_max, 2019L)
  testthat::expect_equal(sum(res$by_item$n_cells), sm$n_cells)
  testthat::expect_equal(sum(res$by_polity$n_cells), sm$n_cells)
  testthat::expect_equal(sum(res$by_year$n_cells), sm$n_cells)
  testthat::expect_equal(
    sum(res$by_item$product_weight_both_t),
    sm$product_weight_both_t
  )
  testthat::expect_equal(
    sum(res$by_polity$live_weight_both_t),
    sm$live_weight_both_t
  )
  testthat::expect_equal(
    sum(res$by_year$exposed_fill_cells),
    sm$exposed_fill_cells
  )
  testthat::expect_equal(
    sm$n_both_positive +
      sm$n_live_zero_prod_pos +
      sm$n_live_missing_prod_pos +
      sm$n_prod_absent_live_pos,
    sm$n_cells
  )

  # Left-hand restricted product_trade propagates to all 6 outputs
  prod_r <- whep::whep_carry_access(
    dplyr::mutate(prod_m, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  res_lr <- whep::diagnose_fishstat_weight_basis(prod_r, live_m)
  purrr::walk(res_lr, function(tbl) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(tbl),
      class = "whep_restricted_publish"
    )
  })
})

testthat::test_that("additional argument and value validation guards abort with classed errors", {
  fx <- .fsw_fixture_peru()

  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(fx$prod, "not_a_df"),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      fx$prod,
      dplyr::select(fx$live, -"item_cbs_code")
    ),
    class = "whep_fishstat_weight_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      dplyr::mutate(fx$prod, value = as.character(.data$value)),
      fx$live
    ),
    class = "whep_fishstat_weight_invalid_value"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(fx$prod, fx$live, years = integer(0)),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(fx$prod, fx$live, years = c(2017, NA)),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(fx$prod, fx$live, items = integer(0)),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(fx$prod, fx$live, items = 2763.5),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(fx$prod, fx$live, items = "2763"),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      fx$prod,
      fx$live,
      ratio_bounds = c(0, 1.1)
    ),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      fx$prod,
      fx$live,
      ratio_bounds = c(1, 1)
    ),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      fx$prod,
      fx$live,
      ratio_bounds = c(0.9, Inf)
    ),
    class = "whep_fishstat_weight_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(
      fx$prod,
      fx$live,
      ratio_bounds = 0.95
    ),
    class = "whep_fishstat_weight_invalid_arg"
  )
})

testthat::test_that("rejects non-finite years cleanly and avoids 1000x distortion on mixed NA units", {
  fx <- .fsw_fixture_peru()

  # Non-finite years abort cleanly with no coercion warning
  for (bad_yr in c(Inf, -Inf)) {
    prod_inf <- dplyr::mutate(
      fx$prod,
      year = replace(as.double(.data$year), 1L, bad_yr)
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_fishstat_weight_basis(prod_inf, fx$live),
        class = "whep_fishstat_weight_invalid_value"
      )
    )
    live_inf <- dplyr::mutate(
      fx$live,
      year = replace(as.double(.data$year), 1L, bad_yr)
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_fishstat_weight_basis(fx$prod, live_inf),
        class = "whep_fishstat_weight_invalid_value"
      )
    )
  }

  # Mixing NA with single non-tonnes unit ("1000 t") inherits 1000x scale cleanly
  prod_kt <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
    2020L, "NOR-1800-2025", 2762L,          "export", 1,      "1000 t", "net_product_weight",
    2020L, "NOR-1800-2025", 2765L,          "export", 2,      "1000 t", "net_product_weight"
  )
  live_mix_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,         ~weight_basis,
    2020L, "NOR-1800-2025", 2762L,          "export", 2,      "1000 t",      "live_weight_equivalent",
    2020L, "NOR-1800-2025", 2765L,          "export", 3,      NA_character_, "live_weight_equivalent"
  )
  res_mix <- whep::diagnose_fishstat_weight_basis(prod_kt, live_mix_na)
  res_rev <- whep::diagnose_fishstat_weight_basis(
    prod_kt,
    live_mix_na[c(2L, 1L), ]
  )
  testthat::expect_equal(res_mix$cells$live_weight_t, c(2000, 3000))
  testthat::expect_equal(res_mix$cells$live_to_product_ratio, c(2, 1.5))
  testthat::expect_identical(res_mix$cells, res_rev$cells)
  testthat::expect_identical(res_mix$basis_check$live_units, "1000 t")

  # Same inheritance for kg + NA (no silent 1000x inflation to tonnes)
  prod_kg_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,  ~unit,         ~weight_basis,
    2020L, "NOR-1800-2025", 2762L,          "export", 1000000, "kg",          "net_product_weight",
    2020L, "NOR-1800-2025", 2765L,          "export", 2000000, NA_character_, "net_product_weight"
  )
  res_kg <- whep::diagnose_fishstat_weight_basis(prod_kg_na, live_mix_na)
  testthat::expect_equal(res_kg$cells$product_weight_t, c(1000, 2000))

  # Ambiguous NA alongside multiple distinct mass scales must abort loudly
  live_ambig <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,         ~weight_basis,
    2020L, "NOR-1800-2025", 2762L,          "export", 2,      "1000 t",      "live_weight_equivalent",
    2020L, "NOR-1800-2025", 2763L,          "export", 500,    "tonnes",      "live_weight_equivalent",
    2020L, "NOR-1800-2025", 2765L,          "export", 3,      NA_character_, "live_weight_equivalent"
  )
  testthat::expect_error(
    whep::diagnose_fishstat_weight_basis(prod_kt, live_ambig),
    class = "whep_fishstat_weight_invalid_unit"
  )
})

testthat::test_that("diagnose_fishstat_weight_basis rejects NaN value and year like Inf", {
  mk <- function(v, y) {
    tibble::tibble(
      polity_code = "ESP-1800-2025",
      year = y,
      item_cbs_code = 2761L,
      element = "import",
      value = v
    )
  }
  ok <- mk(10, 2000)
  for (bad_v in c(Inf, NaN)) {
    testthat::expect_error(
      whep::diagnose_fishstat_weight_basis(mk(bad_v, 2000), ok),
      class = "whep_fishstat_weight_invalid_value"
    )
  }
  for (bad_y in c(Inf, NaN)) {
    testthat::expect_error(
      whep::diagnose_fishstat_weight_basis(mk(10, bad_y), ok),
      class = "whep_fishstat_weight_invalid_value"
    )
  }
})
