# Offline tests for diagnose_zero_fills() (R/imputation_zeros_audit.R, J12)

.iza_test_check_invariants <- function(res) {
  testthat::expect_s3_class(res, "whep_zero_audit")
  testthat::expect_named(
    res,
    c("cells", "by_group", "interior_zero_runs", "rule_coverage", "summary")
  )
  purrr::walk(res, function(tbl) testthat::expect_s3_class(tbl, "tbl_df"))

  s <- res$summary
  bg <- res$by_group
  ir <- res$interior_zero_runs
  cells <- res$cells

  testthat::expect_equal(nrow(s), 1L)
  testthat::expect_equal(s$n_rows, nrow(cells))
  testthat::expect_equal(s$n_series, nrow(bg))
  testthat::expect_equal(sum(bg$n_rows), s$n_rows)

  cls_sum_global <- s$n_positive +
    s$n_negative +
    s$n_structural_zero_rule +
    s$n_explicit_observed_zero +
    s$n_undocumented_zero_fill +
    s$n_mnar_below_threshold +
    s$n_missing_na
  testthat::expect_equal(cls_sum_global, s$n_rows)

  if (nrow(bg) > 0L) {
    cls_sum_grp <- bg$n_positive +
      bg$n_negative +
      bg$n_structural_zero_rule +
      bg$n_explicit_observed_zero +
      bg$n_undocumented_zero_fill +
      bg$n_mnar_below_threshold +
      bg$n_missing_na
    testthat::expect_equal(cls_sum_grp, bg$n_rows)
  }

  testthat::expect_equal(sum(bg$n_interior_zero_runs), s$n_interior_zero_runs)
  testthat::expect_equal(nrow(ir), s$n_interior_zero_runs)
  testthat::expect_equal(sum(ir$run_length), s$n_interior_zero_cells)

  shares <- c(
    s$share_series_with_zeros,
    s$share_series_undocumented_zero,
    s$share_series_interior_zero_run,
    s$rule_coverage_share,
    s$zero_rule_coverage_share
  )
  fin_shares <- shares[!is.na(shares)]
  if (length(fin_shares) > 0L) {
    testthat::expect_true(all(fin_shares >= 0 & fin_shares <= 1))
  }
}

testthat::test_that("bundled structural_zeros.csv matches production and CBS rules", {
  prod_panel <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~element,         ~year, ~value,        ~fao_flag,
    "ISL-1800-2025", "254",           "Production",     2018L, 0,             NA_character_,
    "ISL-1800-2025", "254",           "Production",     2019L, NA_real_,      "M",
    "ISL-1800-2025", "254",           "Production",     2020L, 5,             "A",
    "ISL-1800-2025", "254",           "Area harvested", 2018L, 0,             NA_character_,
    "FIN-1944-2025", "656",           "Production",     1940L, 0,             NA_character_,
    "FIN-1944-2025", "656",           "Production",     1950L, 0,             NA_character_
  )

  res <- diagnose_zero_fills(
    prod_panel,
    value_col = value,
    flag_col = "fao_flag",
    group_cols = c("polity_code", "item_prod_code", "element"),
    year_col = "year"
  )
  .iza_test_check_invariants(res)

  cells <- res$cells
  isl_prod <- cells[
    cells$polity_code == "ISL-1800-2025" & cells$element == "Production",
  ]
  testthat::expect_equal(
    isl_prod$zero_class,
    c("structural_zero_rule", "structural_zero_rule", "positive")
  )
  testthat::expect_equal(isl_prod$rule_id, c("SZ_031", "SZ_031", "SZ_031"))
  testthat::expect_equal(isl_prod$rule_conflict, c(FALSE, FALSE, TRUE))

  isl_ha <- cells[cells$element == "Area harvested", ]
  testthat::expect_equal(isl_ha$zero_class, "undocumented_zero_fill")
  testthat::expect_false(isl_ha$rule_matched)

  fin_rows <- cells[cells$polity_code == "FIN-1944-2025", ]
  testthat::expect_equal(
    fin_rows$zero_class,
    c("undocumented_zero_fill", "structural_zero_rule")
  )
  testthat::expect_equal(fin_rows$rule_id, c(NA_character_, "SZ_043"))

  sz31 <- res$rule_coverage[res$rule_coverage$rule_id == "SZ_031", ]
  testthat::expect_equal(sz31$n_matched_cells, 3L)
  testthat::expect_equal(sz31$n_zero_cells, 1L)
  testthat::expect_equal(sz31$n_na_cells, 1L)
  testthat::expect_equal(sz31$n_conflict_positive_cells, 1L)
  testthat::expect_true(sz31$covered_in_panel)

  testthat::expect_equal(res$summary$n_rule_conflicts, 1L)
  testthat::expect_equal(
    res$summary$n_rules_total,
    nrow(read_structural_zeros())
  )
  testthat::expect_equal(res$summary$n_rules_matched, 2L)
  testthat::expect_equal(res$summary$zero_rule_coverage_share, 2 / 4)

  cbs_panel <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~element,     ~year, ~value,
    "CHE-1800-2025", 2762L,          "production", 2015L, 0,
    "CHE-1800-2025", 2762L,          "import",     2015L, 0,
    "ESP-1800-2025", 2576L,          "seed",       2015L, 0,
    "ESP-1800-2025", 2576L,          "food",       2015L, 0
  )
  res_cbs <- diagnose_zero_fills(
    cbs_panel,
    group_cols = c("polity_code", "item_cbs_code", "element")
  )
  .iza_test_check_invariants(res_cbs)
  c_cbs <- res_cbs$cells
  testthat::expect_equal(
    c_cbs$zero_class[c_cbs$element == "production"],
    "structural_zero_rule"
  )
  testthat::expect_equal(
    c_cbs$rule_id[c_cbs$element == "production"],
    "SZ_001"
  )
  testthat::expect_equal(
    c_cbs$zero_class[c_cbs$element == "import"],
    "undocumented_zero_fill"
  )
  testthat::expect_equal(
    c_cbs$zero_class[c_cbs$element == "seed"],
    "structural_zero_rule"
  )
  testthat::expect_equal(
    c_cbs$rule_decision[c_cbs$element == "seed"],
    "not_applicable"
  )
  testthat::expect_equal(
    c_cbs$zero_class[c_cbs$element == "food"],
    "undocumented_zero_fill"
  )
})

testthat::test_that("generic item_code panel without element matches production structural_zeros only", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value,
    "ISL-1800-2025", "254",      2020L, 0,
    "ESP-1800-2025", "2576",     2020L, 0
  )
  res <- diagnose_zero_fills(panel)
  .iza_test_check_invariants(res)
  c_isl <- res$cells[res$cells$polity_code == "ISL-1800-2025", ]
  c_esp <- res$cells[res$cells$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(c_isl$zero_class, "structural_zero_rule")
  testthat::expect_equal(c_isl$rule_id, "SZ_031")
  testthat::expect_equal(c_esp$zero_class, "undocumented_zero_fill")
  testthat::expect_false(c_esp$rule_matched)
})

testthat::test_that("official and observed flags preserve explicit_observed_zero", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value, ~fao_flag,
    "ESP-1800-2025", "15",       2010L, 100,    "A",
    "ESP-1800-2025", "15",       2011L, 0,      "A",
    "ESP-1800-2025", "15",       2012L, 0,      "Official",
    "ESP-1800-2025", "15",       2013L, 0,      "",
    "ESP-1800-2025", "15",       2014L, 0,      "X",
    "ESP-1800-2025", "15",       2015L, 0,      "*",
    "ESP-1800-2025", "15",       2016L, 0,      "E",
    "ESP-1800-2025", "15",       2017L, 0,      "I",
    "ESP-1800-2025", "15",       2018L, 0,      NA_character_,
    "ESP-1800-2025", "15",       2019L, 120,    "A"
  )

  res_sym <- diagnose_zero_fills(panel, value_col = value, flag_col = fao_flag)
  fc_var <- "fao_flag"
  res_var <- diagnose_zero_fills(panel, value_col = "value", flag_col = fc_var)
  testthat::expect_identical(res_sym$cells, res_var$cells)
  .iza_test_check_invariants(res_sym)

  testthat::expect_equal(
    res_sym$cells$zero_class,
    c(
      "positive",
      rep("explicit_observed_zero", 5L),
      rep("undocumented_zero_fill", 3L),
      "positive"
    )
  )
  testthat::expect_equal(res_sym$summary$n_explicit_observed_zero, 5L)
  testthat::expect_equal(res_sym$summary$n_undocumented_zero_fill, 3L)
  testthat::expect_equal(nrow(res_sym$interior_zero_runs), 1L)
  testthat::expect_true(res_sym$interior_zero_runs$any_official_flag)
  testthat::expect_equal(
    res_sym$interior_zero_runs$n_undocumented_zero_fill,
    3L
  )

  res_no_flag <- diagnose_zero_fills(panel, flag_col = NULL)
  testthat::expect_equal(res_no_flag$summary$n_explicit_observed_zero, 0L)
  testthat::expect_equal(res_no_flag$summary$n_undocumented_zero_fill, 8L)
})

testthat::test_that("interior single-year and multi-year zero runs isolate across groups", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value,
    # Series D (unsorted input): all zeros
    "DDD-1900-2025", "10",       2002L, 0,
    "DDD-1900-2025", "10",       2001L, 0,
    # Series A: leading zero, single-year interior zero, 2-year interior run, trailing zero
    "AAA-1900-2025", "10",       2000L, 0,
    "AAA-1900-2025", "10",       2001L, 100,
    "AAA-1900-2025", "10",       2002L, 0,
    "AAA-1900-2025", "10",       2003L, 110,
    "AAA-1900-2025", "10",       2004L, 0,
    "AAA-1900-2025", "10",       2006L, 0,
    "AAA-1900-2025", "10",       2007L, 150,
    "AAA-1900-2025", "10",       2008L, 0,
    # Series B: interior zero with NA neighbors
    "BBB-1900-2025", "10",       2000L, 50,
    "BBB-1900-2025", "10",       2001L, NA_real_,
    "BBB-1900-2025", "10",       2002L, 0,
    "BBB-1900-2025", "10",       2003L, NA_real_,
    "BBB-1900-2025", "10",       2004L, 60,
    # Series C: strictly positive + negative (no zeros)
    "CCC-1900-2025", "10",       2000L, 80,
    "CCC-1900-2025", "10",       2001L, -5
  )

  res <- diagnose_zero_fills(panel)
  .iza_test_check_invariants(res)

  c_a <- res$cells[res$cells$polity_code == "AAA-1900-2025", ]
  testthat::expect_equal(
    c_a$zero_position,
    c(
      "leading",
      NA_character_,
      "interior",
      NA_character_,
      "interior",
      "interior",
      NA_character_,
      "trailing"
    )
  )
  testthat::expect_equal(
    c_a$zero_run_id,
    c(1L, NA_integer_, 2L, NA_integer_, 3L, 3L, NA_integer_, 4L)
  )
  testthat::expect_equal(
    c_a$zero_run_length,
    c(1L, NA_integer_, 1L, NA_integer_, 2L, 2L, NA_integer_, 1L)
  )
  testthat::expect_equal(c_a$prev_pos_year[1L], NA_integer_)
  testthat::expect_equal(c_a$next_pos_year[1L], 2001L)
  testthat::expect_equal(c_a$prev_pos_year[8L], 2007L)
  testthat::expect_equal(c_a$next_pos_year[8L], NA_integer_)

  c_b <- res$cells[res$cells$polity_code == "BBB-1900-2025", ]
  testthat::expect_equal(
    c_b$zero_run_id,
    c(NA_integer_, NA_integer_, 1L, NA_integer_, NA_integer_)
  )
  testthat::expect_equal(c_b$zero_position[3L], "interior")
  testthat::expect_equal(c_b$prev_pos_year[3L], 2000L)
  testthat::expect_equal(c_b$next_pos_year[3L], 2004L)

  c_d <- res$cells[res$cells$polity_code == "DDD-1900-2025", ]
  testthat::expect_equal(c_d$zero_run_id, c(1L, 1L))
  testthat::expect_equal(c_d$zero_position, c("all_zero", "all_zero"))
  testthat::expect_true(all(is.na(c_d$prev_pos_year)))
  testthat::expect_true(all(is.na(c_d$next_pos_year)))

  ir <- res$interior_zero_runs
  testthat::expect_equal(nrow(ir), 3L)
  testthat::expect_equal(
    ir$polity_code,
    c("AAA-1900-2025", "AAA-1900-2025", "BBB-1900-2025")
  )
  testthat::expect_equal(ir$start_year, c(2002L, 2004L, 2002L))
  testthat::expect_equal(ir$end_year, c(2002L, 2006L, 2002L))
  testthat::expect_equal(ir$run_length, c(1L, 2L, 1L))
  testthat::expect_equal(ir$run_span_years, c(1L, 3L, 1L))
  testthat::expect_equal(ir$prev_pos_value, c(100, 110, 50))
  testthat::expect_equal(ir$next_pos_value, c(110, 150, 60))

  bg <- res$by_group
  testthat::expect_equal(bg$n_interior_zero_runs, c(2L, 1L, 0L, 0L))
  testthat::expect_equal(bg$max_interior_zero_run, c(2L, 1L, 0L, 0L))
  testthat::expect_equal(res$summary$n_series, 4L)
  testthat::expect_equal(res$summary$n_series_with_zeros, 3L)
  testthat::expect_equal(res$summary$n_series_interior_zero_run, 2L)
  testthat::expect_equal(res$summary$share_series_with_zeros, 3 / 4)
  testthat::expect_equal(res$summary$share_series_interior_zero_run, 2 / 4)
})

testthat::test_that("MNAR threshold classifies near-threshold zeros and respects precedence", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value,   ~fao_flag,
    # Near-threshold left-censored small series (threshold = 10 -> band <= 20)
    "AAA-1900-2025", "15",       2010L, 12,       "A",
    "AAA-1900-2025", "15",       2011L, 0,        NA_character_,
    "AAA-1900-2025", "15",       2012L, 15,       "A",
    "AAA-1900-2025", "15",       2013L, NA_real_, "M",
    # Official zero in near-threshold series stays explicit_observed_zero
    "BBB-1900-2025", "15",       2010L, 8,        "A",
    "BBB-1900-2025", "15",       2011L, 0,        "A",
    "BBB-1900-2025", "15",       2012L, 9,        "A",
    # Large series drop stays undocumented_zero_fill
    "CCC-1900-2025", "15",       2010L, 500,      "A",
    "CCC-1900-2025", "15",       2011L, 0,        NA_character_,
    "CCC-1900-2025", "15",       2012L, 550,      "A",
    # Declining series crossing threshold: zero bracketed by 12 and 8 -> MNAR
    "DDD-1900-2025", "15",       2010L, 500,      "A",
    "DDD-1900-2025", "15",       2011L, 12,       "A",
    "DDD-1900-2025", "15",       2012L, 0,        NA_character_,
    "DDD-1900-2025", "15",       2013L, 8,        "A",
    # Asymmetric drop from 500 to 10 -> not near threshold
    "EEE-1900-2025", "15",       2010L, 500,      "A",
    "EEE-1900-2025", "15",       2011L, 0,        NA_character_,
    "EEE-1900-2025", "15",       2012L, 10,       "A",
    # All-zero series -> not MNAR (no positive neighbors)
    "FFF-1900-2025", "15",       2010L, 0,        NA_character_,
    "FFF-1900-2025", "15",       2011L, 0,        NA_character_,
    # Rule-backed zero stays structural_zero_rule even if near threshold
    "ISL-1800-2025", "254",      2010L, 2,        "A",
    "ISL-1800-2025", "254",      2011L, 0,        NA_character_,
    "ISL-1800-2025", "254",      2012L, 3,        "A"
  )

  res <- diagnose_zero_fills(
    panel,
    flag_col = "fao_flag",
    threshold = 10
  )
  .iza_test_check_invariants(res)

  cells <- res$cells
  get_cls <- function(pol, yr) {
    cells$zero_class[cells$polity_code == pol & cells$year == yr]
  }
  testthat::expect_equal(
    get_cls("AAA-1900-2025", 2011L),
    "mnar_below_threshold"
  )
  testthat::expect_equal(get_cls("AAA-1900-2025", 2013L), "missing_na")
  testthat::expect_equal(
    get_cls("BBB-1900-2025", 2011L),
    "explicit_observed_zero"
  )
  testthat::expect_equal(
    get_cls("CCC-1900-2025", 2011L),
    "undocumented_zero_fill"
  )
  testthat::expect_equal(
    get_cls("DDD-1900-2025", 2012L),
    "mnar_below_threshold"
  )
  testthat::expect_equal(
    get_cls("EEE-1900-2025", 2011L),
    "undocumented_zero_fill"
  )
  testthat::expect_equal(
    get_cls("FFF-1900-2025", 2010L),
    "undocumented_zero_fill"
  )
  testthat::expect_equal(
    get_cls("ISL-1800-2025", 2011L),
    "structural_zero_rule"
  )

  testthat::expect_equal(res$summary$n_mnar_below_threshold, 2L)
  testthat::expect_equal(res$summary$threshold, 10)
})

testthat::test_that("custom rules, rule priority, empty rules, NULL group_cols, and data.table input work", {
  panel_dt <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "FRA-1919-2025"),
    item_code = c("999", "999", "999"),
    year = c(2000L, 2001L, 2000L),
    value = c(0, 10, 0)
  )
  panel_copy <- data.table::copy(panel_dt)

  custom_rules <- tibble::tribble(
    ~rule_id, ~polity_code,    ~item_code, ~start_year, ~end_year,
    "W_001",  "*",             "999",      1990L,       2010L,
    "S_001",  "ESP-1800-2025", "999",      1990L,       2010L
  )

  res <- diagnose_zero_fills(panel_dt, rules = custom_rules)
  .iza_test_check_invariants(res)
  testthat::expect_identical(panel_dt, panel_copy)

  # Specific polity rule takes precedence over wildcard rule on cells
  esp0 <- res$cells[
    res$cells$polity_code == "ESP-1800-2025" & res$cells$year == 2000L,
  ]
  fra0 <- res$cells[
    res$cells$polity_code == "FRA-1919-2025" & res$cells$year == 2000L,
  ]
  testthat::expect_equal(esp0$rule_id, "S_001")
  testthat::expect_equal(fra0$rule_id, "W_001")
  # Both rules count their matches in rule_coverage
  testthat::expect_equal(res$rule_coverage$n_matched_cells, c(3L, 2L))

  # Minimal 2-column custom rules
  min_rules <- tibble::tibble(polity_code = "FRA-1919-2025", item_code = "999")
  res_min <- diagnose_zero_fills(panel_dt, rules = min_rules)
  testthat::expect_equal(res_min$rule_coverage$rule_id, "CUSTOM_001")
  testthat::expect_equal(res_min$summary$n_structural_zero_rule, 1L)

  # Empty 0-row rules
  empty_rules <- tibble::tibble(
    polity_code = character(0),
    item_code = character(0)
  )
  res_no_rules <- diagnose_zero_fills(panel_dt, rules = empty_rules)
  .iza_test_check_invariants(res_no_rules)
  testthat::expect_equal(res_no_rules$summary$n_rules_total, 0L)
  testthat::expect_true(is.na(res_no_rules$summary$rule_coverage_share))

  # Ungrouped single series (group_cols = NULL) and single-row input
  single_series <- tibble::tibble(year = 2000:2002, value = c(10, 0, 12))
  res_null_grp <- diagnose_zero_fills(
    single_series,
    group_cols = NULL,
    rules = empty_rules
  )
  .iza_test_check_invariants(res_null_grp)
  testthat::expect_equal(res_null_grp$summary$n_series, 1L)
  testthat::expect_equal(res_null_grp$summary$n_interior_zero_runs, 1L)

  one_row <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_code = "15",
    year = 2020L,
    value = 0
  )
  res_one <- diagnose_zero_fills(one_row, rules = empty_rules)
  .iza_test_check_invariants(res_one)
  testthat::expect_equal(res_one$cells$zero_position, "all_zero")
  testthat::expect_equal(res_one$cells$zero_run_id, 1L)
})

testthat::test_that("empty panel returns exact schema matching non-empty output", {
  non_empty <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value, ~fao_flag,
    "ESP-1800-2025", "15",       2018L, 100,    "A",
    "ESP-1800-2025", "15",       2019L, 0,      NA_character_,
    "ESP-1800-2025", "15",       2020L, 120,    "A"
  )
  empty_panel <- non_empty[0L, , drop = FALSE]

  res_full <- diagnose_zero_fills(non_empty, flag_col = "fao_flag")
  res_empty <- diagnose_zero_fills(empty_panel, flag_col = "fao_flag")
  .iza_test_check_invariants(res_empty)

  purrr::walk(names(res_full), function(nm) {
    testthat::expect_named(res_empty[[nm]], names(res_full[[nm]]))
    testthat::expect_equal(
      vapply(res_empty[[nm]], typeof, character(1)),
      vapply(res_full[[nm]], typeof, character(1))
    )
  })
  testthat::expect_equal(nrow(res_empty$cells), 0L)
  testthat::expect_equal(nrow(res_empty$by_group), 0L)
  testthat::expect_equal(nrow(res_empty$interior_zero_runs), 0L)
  testthat::expect_equal(
    nrow(res_empty$rule_coverage),
    nrow(read_structural_zeros())
  )
  testthat::expect_equal(res_empty$summary$n_rows, 0L)
  testthat::expect_equal(res_empty$summary$rule_coverage_share, 0)
  testthat::expect_true(is.na(res_empty$summary$zero_rule_coverage_share))

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(res_full$cells, "zero_class")
    pointblank::expect_col_vals_in_set(
      res_full$cells,
      "zero_class",
      c(
        "positive",
        "negative",
        "structural_zero_rule",
        "explicit_observed_zero",
        "undocumented_zero_fill",
        "mnar_below_threshold",
        "missing_na"
      )
    )
    pointblank::expect_col_vals_not_null(res_full$summary, "n_rows")
  }
})

testthat::test_that("typed validation errors fire on invalid inputs, thresholds, duplicates, and rules", {
  good <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value, ~fao_flag,
    "ESP-1800-2025", "15",       2020L, 10,     "A"
  )

  testthat::expect_error(
    diagnose_zero_fills(list(a = 1)),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(good, value_col = missing_val),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(good, value_col = NULL),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(good, flag_col = "no_such_flag"),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(good, flag_col = 123),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(good, group_cols = character(0)),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(good, group_cols = c("polity_code", "year")),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(good, group_cols = c("polity_code", "value")),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(good, group_cols = c("polity_code", "missing_col")),
    class = "whep_zero_audit_input_error"
  )

  bad_val <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_code = "15",
    year = 2020L,
    value = "ten"
  )
  testthat::expect_error(
    diagnose_zero_fills(bad_val),
    class = "whep_zero_audit_input_error"
  )

  inf_val <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_code = "15",
    year = 2020L,
    value = Inf
  )
  testthat::expect_error(
    diagnose_zero_fills(inf_val),
    class = "whep_zero_audit_input_error"
  )

  bad_yr <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_code = "15",
    year = 2020.5,
    value = 10
  )
  testthat::expect_error(
    diagnose_zero_fills(bad_yr),
    class = "whep_zero_audit_input_error"
  )

  bad_flag <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_code = "15",
    year = 2020L,
    value = 10,
    fao_flag = 1L
  )
  testthat::expect_error(
    diagnose_zero_fills(bad_flag, flag_col = "fao_flag"),
    class = "whep_zero_audit_input_error"
  )

  list_grp <- tibble::tibble(
    polity_code = list("ESP-1800-2025"),
    item_code = "15",
    year = 2020L,
    value = 10
  )
  testthat::expect_error(
    diagnose_zero_fills(list_grp),
    class = "whep_zero_audit_input_error"
  )

  dup_tbl <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value,
    "ESP-1800-2025", "15",       2020L, 10,
    "ESP-1800-2025", "15",       2020L, 20
  )
  testthat::expect_error(
    diagnose_zero_fills(dup_tbl),
    class = "whep_zero_audit_duplicate_error"
  )

  purrr::walk(list(0, -5, NA_real_, Inf, c(1, 2), "5"), function(bad_t) {
    testthat::expect_error(
      diagnose_zero_fills(good, threshold = bad_t),
      class = "whep_zero_audit_threshold_error"
    )
  })

  testthat::expect_error(
    diagnose_zero_fills(good, rules = "not_a_df"),
    class = "whep_zero_audit_rules_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(
      good,
      rules = tibble::tibble(polity_code = "ESP-1800-2025")
    ),
    class = "whep_zero_audit_rules_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(
      good,
      rules = tibble::tibble(
        polity_code = "ESP-1800-2025",
        item_code = "15",
        start_year = 2020L,
        end_year = 2010L
      )
    ),
    class = "whep_zero_audit_rules_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(
      good,
      rules = tibble::tibble(
        polity_code = "ESP-1800-2025",
        item_code = "15",
        decision = "bogus"
      )
    ),
    class = "whep_zero_audit_rules_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(
      good,
      rules = tibble::tibble(
        polity_code = "ESP-1800-2025",
        item_code = "15",
        start_year = 1999.5
      )
    ),
    class = "whep_zero_audit_rules_error"
  )
  testthat::expect_error(
    diagnose_zero_fills(
      good,
      rules = tibble::tibble(polity_code = NA_character_, item_code = "15")
    ),
    class = "whep_zero_audit_rules_error"
  )
})

testthat::test_that("diagnose_zero_fills preserves restricted provenance without selfref", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value, ~fao_flag,
    "ESP-1800-2025", "15",       2018L, 100,    "A",
    "ESP-1800-2025", "15",       2019L, 0,      NA_character_,
    "ESP-1800-2025", "15",       2020L, 120,    "A"
  )
  r_panel <- whep::whep_carry_access(
    dplyr::mutate(panel, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  res <- diagnose_zero_fills(
    r_panel,
    value_col = value,
    flag_col = "fao_flag",
    threshold = 10
  )
  res_emp <- diagnose_zero_fills(
    r_panel[0L, ],
    value_col = value,
    flag_col = "fao_flag"
  )

  for (r in list(res, res_emp)) {
    for (tbl in r) {
      testthat::expect_s3_class(tbl, "whep_restricted_tbl")
      testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
      testthat::expect_null(attr(tbl, ".internal.selfref"))
    }
  }

  # data.table caller immutability & output isolation after setorderv()
  dt_in <- data.table::as.data.table(panel[c(3L, 2L, 1L), ])
  snap_dt <- serialize(dt_in, NULL)
  conv <- whep:::.iza_as_tibble(dt_in)
  aud <- diagnose_zero_fills(dt_in, value_col = value, flag_col = "fao_flag")
  testthat::expect_identical(serialize(dt_in, NULL), snap_dt)
  snap_conv <- serialize(conv, NULL)
  snap_aud <- serialize(aud, NULL)
  data.table::setorderv(dt_in, "year")
  testthat::expect_identical(serialize(conv, NULL), snap_conv)
  testthat::expect_identical(serialize(aud, NULL), snap_aud)
})

testthat::test_that("diagnose_zero_fills resolves NSE/expression columns and factor/all-NA inputs", {
  panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~yr_num, ~val_col, ~fao_flag,
    "ESP-1800-2025", "15",       2018,    100,      "A",
    "ESP-1800-2025", "15",       2019,    0,        "A",
    "ESP-1800-2025", "15",       2020,    120,      "A"
  )

  val_var <- "val_col"
  yr_var <- "yr_num"
  null_flag <- NULL
  res_ind <- whep::diagnose_zero_fills(
    panel,
    value_col = val_var,
    flag_col = paste0("fao_", "flag"),
    group_cols = c("polity_code", "polity_code", "item_code"),
    year_col = yr_var
  )
  .iza_test_check_invariants(res_ind)
  testthat::expect_equal(res_ind$summary$n_explicit_observed_zero, 1L)
  testthat::expect_type(res_ind$interior_zero_runs$start_year, "integer")
  testthat::expect_identical(res_ind$interior_zero_runs$start_year, 2019L)

  res_null_var <- whep::diagnose_zero_fills(
    panel,
    value_col = val_col,
    flag_col = null_flag,
    year_col = yr_num
  )
  testthat::expect_equal(res_null_var$summary$n_explicit_observed_zero, 0L)
  testthat::expect_equal(res_null_var$summary$n_undocumented_zero_fill, 1L)

  # Column name in panel_tbl takes precedence over a local variable of same name
  val_col <- "not_a_column"
  res_col_wins <- whep::diagnose_zero_fills(
    panel,
    value_col = val_col,
    flag_col = fao_flag,
    year_col = yr_num
  )
  testthat::expect_identical(res_col_wins$cells, res_ind$cells)

  # Factor group_cols and factor flag_col work cleanly
  fac_panel <- tibble::tibble(
    polity_code = factor(c("ESP-1800-2025", "ESP-1800-2025", "ESP-1800-2025")),
    item_code = factor(c("15", "15", "15")),
    year = c(2018L, 2019L, 2020L),
    value = c(100L, 0L, 120L),
    fao_flag = factor(c("A", "Official", "A"))
  )
  res_fac <- whep::diagnose_zero_fills(fac_panel, flag_col = fao_flag)
  .iza_test_check_invariants(res_fac)
  testthat::expect_equal(
    res_fac$cells$zero_class,
    c("positive", "explicit_observed_zero", "positive")
  )

  # All-NA logical value and flag columns classify as missing_na cleanly
  all_na <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_code = c("15", "15"),
    year = c(2018L, 2019L),
    value = c(NA, NA),
    fao_flag = c(NA, NA)
  )
  res_na <- whep::diagnose_zero_fills(all_na, flag_col = fao_flag)
  .iza_test_check_invariants(res_na)
  testthat::expect_equal(res_na$summary$n_missing_na, 2L)
  testthat::expect_true(is.na(res_na$summary$zero_rule_coverage_share))
  testthat::expect_true(is.na(res_na$by_group$undocumented_zero_share))
})

testthat::test_that("diagnose_zero_fills matches reporting_polity_code, domain, element, and typed item rules", {
  rules_tbl <- tibble::tribble(
    ~rule_id, ~domain,      ~polity_code,    ~item_code_type, ~item_code, ~element,     ~start_year, ~end_year, ~decision,
    "R_POL",  "production", "ESP-1800-2025", "item_code",     "15",       "production", 2000L,       2005L,     "structural_zero",
    "R_POL2", "production", "ESP-1800-2025", "item_code",     "15",       "production", 2000L,       2005L,     "not_applicable",
    "R_WILD", "*",          "*",             "item_code",     "99",       "*",          2000L,       2005L,     "structural_zero",
    "R_SEED", "*",          "ESP-1800-2025", "item_code",     "15",       "seed",       2000L,       2005L,     "not_applicable",
    "R_NAPP", "*",          "ESP-1800-2025", "item_code",     "77",       "production", 2000L,       2005L,     "not_applicable",
    "R_OUT",  "*",          "ESP-1800-2025", "item_code",     "15",       "*",          1900L,       1950L,     "structural_zero"
  )

  # reporting_polity_code fallback + case/whitespace-insensitive domain matching
  rep_panel <- tibble::tribble(
    ~reporting_polity_code, ~item_code, ~domain,          ~element,     ~year, ~value,
    "ESP-1800-2025",        "15",       " Production ",   "Production", 2000L, 0,
    "ESP-1800-2025",        "15",       "trade",          "Production", 2001L, 0,
    "ESP-1800-2025",        "15",       NA_character_,    "Production", 2002L, 0,
    "ESP-1800-2025",        "15",       "production",     "Production", 2005L, 0,
    "ESP-1800-2025",        "15",       "production",     "Production", 2006L, 0
  )
  res_rep <- whep::diagnose_zero_fills(
    rep_panel,
    group_cols = c("reporting_polity_code", "item_code", "domain", "element"),
    rules = rules_tbl
  )
  .iza_test_check_invariants(res_rep)
  c_rep <- res_rep$cells
  # 2000 and 2005 match R_POL (earlier specific rule wins over R_POL2)
  matched_yrs <- c_rep$year[c_rep$rule_matched]
  testthat::expect_setequal(matched_yrs, c(2000L, 2005L))
  testthat::expect_true(all(c_rep$rule_id[c_rep$rule_matched] == "R_POL"))
  # Both R_POL and R_POL2 count 2 matches in rule_coverage; R_OUT counts 0
  rc <- res_rep$rule_coverage
  testthat::expect_equal(rc$n_matched_cells[rc$rule_id == "R_POL"], 2L)
  testthat::expect_equal(rc$n_matched_cells[rc$rule_id == "R_POL2"], 2L)
  testthat::expect_equal(rc$n_matched_cells[rc$rule_id == "R_OUT"], 0L)

  # Panel without any polity column matches wildcard "*" polity rules only
  no_pol <- tibble::tribble(
    ~item_code, ~year, ~value,
    "99",       2002L, 0,
    "15",       2002L, 0
  )
  res_np <- whep::diagnose_zero_fills(
    no_pol,
    group_cols = "item_code",
    rules = rules_tbl
  )
  .iza_test_check_invariants(res_np)
  testthat::expect_equal(
    res_np$cells$rule_id[res_np$cells$item_code == "99"],
    "R_WILD"
  )
  testthat::expect_false(
    res_np$cells$rule_matched[res_np$cells$item_code == "15"]
  )

  # Without element column: value_col == "seed" matches element == "seed",
  # while value_col == "value" does not match not_applicable production rule
  seed_panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~seed, ~value,
    "ESP-1800-2025", "15",       2002L, 0,     0,
    "ESP-1800-2025", "77",       2002L, 0,     0
  )
  res_seed <- whep::diagnose_zero_fills(
    seed_panel,
    value_col = seed,
    rules = rules_tbl
  )
  testthat::expect_equal(
    res_seed$cells$rule_id[res_seed$cells$item_code == "15"],
    "R_SEED"
  )
  res_val <- whep::diagnose_zero_fills(
    seed_panel,
    value_col = value,
    rules = rules_tbl
  )
  testthat::expect_false(
    res_val$cells$rule_matched[res_val$cells$item_code == "77"]
  )

  # Typed item_code_type isolation & custom item_code_type & missing item col
  typed_rules <- tibble::tribble(
    ~rule_id,  ~polity_code,    ~item_code_type,  ~item_code,
    "T_PROD",  "ESP-1800-2025", "item_prod_code", "254",
    "T_GEN",   "ESP-1800-2025", "item_code",      "254",
    "T_CUST",  "ESP-1800-2025", "custom_item",    "X1"
  )
  cbs_only <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = "254",
    year = 2010L,
    value = 0
  )
  res_iso <- whep::diagnose_zero_fills(
    cbs_only,
    group_cols = c("polity_code", "item_cbs_code"),
    rules = typed_rules
  )
  # T_PROD must not match item_cbs_code; T_GEN falls back onto item_cbs_code
  testthat::expect_equal(res_iso$cells$rule_id, "T_GEN")
  testthat::expect_equal(
    res_iso$rule_coverage$n_matched_cells[
      res_iso$rule_coverage$rule_id == "T_PROD"
    ],
    0L
  )

  cust_panel <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    custom_item = "X1",
    year = 2010L,
    value = 0
  )
  res_cust <- whep::diagnose_zero_fills(
    cust_panel,
    group_cols = c("polity_code", "custom_item"),
    rules = typed_rules
  )
  testthat::expect_equal(res_cust$cells$rule_id, "T_CUST")

  no_item_panel <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2010L,
    value = 0
  )
  res_no_item <- whep::diagnose_zero_fills(
    no_item_panel,
    group_cols = "polity_code",
    rules = typed_rules
  )
  testthat::expect_equal(res_no_item$summary$n_rules_matched, 0L)

  # Optional rule columns with NA/blank fall back to defaults cleanly
  blank_opt <- tibble::tibble(
    rule_id = c(NA_character_, "  "),
    domain = c("", NA_character_),
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_code = c("15", "15"),
    element = c(" ", NA_character_),
    decision = c(NA_character_, "")
  )
  res_opt <- whep::diagnose_zero_fills(
    tibble::tibble(
      polity_code = "ESP-1800-2025",
      item_code = "15",
      year = 2020L,
      value = 0
    ),
    rules = blank_opt
  )
  testthat::expect_equal(
    res_opt$rule_coverage$rule_id,
    c("CUSTOM_001", "CUSTOM_002")
  )
  testthat::expect_equal(res_opt$cells$rule_decision, "structural_zero")
})

testthat::test_that("diagnose_zero_fills enforces MNAR boundaries, run splits, NA/negative rules, and NULL groups", {
  # Leading/trailing MNAR at exact 2*threshold boundary vs just above
  mnar_panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value,
    "LEAD-1900-2025", "15",      2010L, 0,
    "LEAD-1900-2025", "15",      2011L, 20,
    "TRAIL-1900-2025", "15",     2010L, 20,
    "TRAIL-1900-2025", "15",     2011L, 0,
    "ABOVE-1900-2025", "15",     2010L, 20.01,
    "ABOVE-1900-2025", "15",     2011L, 0
  )
  empty_rules <- tibble::tibble(
    polity_code = character(0),
    item_code = character(0)
  )
  res_thr <- whep::diagnose_zero_fills(
    mnar_panel,
    rules = empty_rules,
    threshold = 10
  )
  .iza_test_check_invariants(res_thr)
  z_rows <- res_thr$cells[res_thr$cells$value == 0, ]
  testthat::expect_equal(
    z_rows$zero_class[z_rows$polity_code == "LEAD-1900-2025"],
    "mnar_below_threshold"
  )
  testthat::expect_equal(
    z_rows$zero_class[z_rows$polity_code == "TRAIL-1900-2025"],
    "mnar_below_threshold"
  )
  testthat::expect_equal(
    z_rows$zero_class[z_rows$polity_code == "ABOVE-1900-2025"],
    "undocumented_zero_fill"
  )

  # Multi-run series: run lengths 1, 3, 2; mixed interior run; negative split
  run_panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value, ~fao_flag,
    "ESP-1800-2025", "15",       2000L, 15,     "A",
    "ESP-1800-2025", "15",       2001L, 0,      NA_character_,
    "ESP-1800-2025", "15",       2002L, -3,     "A",
    "ESP-1800-2025", "15",       2003L, 0,      "A",
    "ESP-1800-2025", "15",       2004L, 0,      NA_character_,
    "ESP-1800-2025", "15",       2005L, 0,      NA_character_,
    "ESP-1800-2025", "15",       2006L, 18,     "A",
    "ESP-1800-2025", "15",       2007L, 0,      NA_character_,
    "ESP-1800-2025", "15",       2008L, 0,      NA_character_,
    "ESP-1800-2025", "15",       2009L, 500,    "A"
  )
  one_yr_rule <- tibble::tibble(
    rule_id = "R_2004",
    polity_code = "ESP-1800-2025",
    item_code = "15",
    start_year = 2004L,
    end_year = 2004L
  )
  res_runs <- whep::diagnose_zero_fills(
    run_panel,
    flag_col = "fao_flag",
    rules = one_yr_rule,
    threshold = 10
  )
  .iza_test_check_invariants(res_runs)
  ir <- res_runs$interior_zero_runs
  testthat::expect_equal(nrow(ir), 3L)
  testthat::expect_equal(ir$run_length, c(1L, 3L, 2L))
  testthat::expect_equal(res_runs$by_group$max_interior_zero_run, 3L)
  # Second run (2003-2005): official flag (2003), rule-backed (2004), MNAR (2005)
  testthat::expect_true(ir$any_rule_backed[2L])
  testthat::expect_true(ir$any_official_flag[2L])
  testthat::expect_equal(ir$n_mnar_below_threshold[2L], 1L)
  testthat::expect_equal(ir$n_undocumented_zero_fill[2L], 0L)
  # Third run (2007-2008): next_pos = 500 > 20 -> undocumented
  testthat::expect_equal(ir$n_undocumented_zero_fill[3L], 2L)

  # NA + zero + negative matching a rule: zero_rule_coverage_share stays <= 1
  mixed_rule_panel <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value,
    "ISL-1800-2025", "254",      2018L, 0,
    "ISL-1800-2025", "254",      2019L, NA_real_,
    "ISL-1800-2025", "254",      2020L, NA_real_,
    "ISL-1800-2025", "254",      2021L, -2
  )
  res_mix <- whep::diagnose_zero_fills(mixed_rule_panel)
  .iza_test_check_invariants(res_mix)
  testthat::expect_equal(res_mix$summary$n_zero, 1L)
  testthat::expect_equal(res_mix$summary$n_structural_zero_rule, 3L)
  testthat::expect_equal(res_mix$summary$zero_rule_coverage_share, 1)
  neg_row <- res_mix$cells[res_mix$cells$year == 2021L, ]
  testthat::expect_equal(neg_row$zero_class, "negative")
  testthat::expect_true(neg_row$rule_matched)
  testthat::expect_false(neg_row$rule_conflict)

  # NA in group_cols and group_cols = NULL on empty & no-interior-run panels
  na_grp <- tibble::tribble(
    ~polity_code,    ~item_code, ~year, ~value,
    NA_character_,   "15",       2018L, 10,
    NA_character_,   "15",       2019L, 0,
    NA_character_,   "15",       2020L, 20,
    "ESP-1800-2025", "15",       2018L, 10,
    "ESP-1800-2025", "15",       2019L, 0,
    "ESP-1800-2025", "15",       2020L, 20
  )
  res_ng <- whep::diagnose_zero_fills(na_grp, rules = empty_rules)
  .iza_test_check_invariants(res_ng)
  testthat::expect_equal(res_ng$summary$n_series, 2L)
  testthat::expect_equal(res_ng$summary$n_interior_zero_runs, 2L)

  res_empty_ng <- whep::diagnose_zero_fills(
    tibble::tibble(year = integer(0), value = numeric(0)),
    group_cols = NULL,
    rules = empty_rules
  )
  .iza_test_check_invariants(res_empty_ng)
  testthat::expect_equal(nrow(res_empty_ng$cells), 0L)
  testthat::expect_equal(nrow(res_empty_ng$by_group), 0L)
})

testthat::test_that("diagnose_zero_fills carries restricted rules provenance and aborts on extra invalid inputs", {
  panel <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_code = "15",
    year = 2020L,
    value = 0,
    fao_flag = "A"
  )
  rules_dt <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    item_code = "15"
  )
  rules_snap <- serialize(rules_dt, NULL)
  r_rules <- whep::whep_carry_access(
    tibble::tibble(
      polity_code = "ESP-1800-2025",
      item_code = "15",
      data_access = "restricted"
    )
  )

  res_dt_r <- whep::diagnose_zero_fills(panel, rules = rules_dt)
  testthat::expect_identical(serialize(rules_dt, NULL), rules_snap)
  testthat::expect_equal(res_dt_r$summary$n_structural_zero_rule, 1L)

  res_rr <- whep::diagnose_zero_fills(panel, rules = r_rules)
  res_rr_emp <- whep::diagnose_zero_fills(panel[0L, ], rules = r_rules)
  for (res_obj in list(res_rr, res_rr_emp)) {
    for (tbl in res_obj) {
      testthat::expect_s3_class(tbl, "whep_restricted_tbl")
      testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
      testthat::expect_null(attr(tbl, ".internal.selfref"))
    }
  }

  null_v <- NULL
  bad_f <- 42
  testthat::expect_error(
    whep:::.iza_resolve_col(rlang::quo(), "value_col", names(panel)),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, value_col = ""),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, value_col = null_v),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, flag_col = ""),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, flag_col = bad_f),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, flag_col = stop("boom")),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, flag_col = c("a", "b")),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, year_col = NULL),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, group_cols = c("polity_code", NA)),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, group_cols = c("polity_code", "")),
    class = "whep_zero_audit_input_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(panel, group_cols = 1L),
    class = "whep_zero_audit_input_error"
  )

  for (bad_v in c(-Inf, NaN)) {
    p_bad <- dplyr::mutate(panel, value = bad_v)
    testthat::expect_error(
      whep::diagnose_zero_fills(p_bad),
      class = "whep_zero_audit_input_error"
    )
  }
  for (bad_y in list(NA_integer_, Inf, NaN, "2020")) {
    p_bad <- dplyr::mutate(panel, year = bad_y)
    testthat::expect_error(
      whep::diagnose_zero_fills(p_bad),
      class = "whep_zero_audit_input_error"
    )
  }

  testthat::expect_error(
    whep::diagnose_zero_fills(
      panel,
      rules = tibble::tibble(polity_code = "ESP-1800-2025", item_code = NA)
    ),
    class = "whep_zero_audit_rules_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(
      panel,
      rules = tibble::tibble(polity_code = "  ", item_code = "15")
    ),
    class = "whep_zero_audit_rules_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(
      panel,
      rules = tibble::tibble(
        polity_code = "ESP-1800-2025",
        item_code = "15",
        start_year = NA_integer_
      )
    ),
    class = "whep_zero_audit_rules_error"
  )
  testthat::expect_error(
    whep::diagnose_zero_fills(
      panel,
      rules = tibble::tibble(
        polity_code = "ESP-1800-2025",
        item_code = "15",
        end_year = Inf
      )
    ),
    class = "whep_zero_audit_rules_error"
  )
})

testthat::test_that("diagnose_zero_fills rejects whole doubles outside 32-bit integer range without warnings", {
  ovf_vals <- c(
    3e9,
    -3e9,
    as.double(.Machine$integer.max) + 1,
    -as.double(.Machine$integer.max) - 1
  )

  # Out-of-range panel year values (both 1-row and multi-row panels)
  for (bad_yr in ovf_vals) {
    p1 <- tibble::tibble(
      polity_code = "ESP-1800-2025",
      item_code = "15",
      year = bad_yr,
      value = 0
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_zero_fills(p1),
        class = "whep_zero_audit_input_error"
      )
    )

    p2 <- tibble::tibble(
      polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
      item_code = c("15", "15"),
      year = c(2020, bad_yr),
      value = c(10, 0)
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_zero_fills(p2),
        class = "whep_zero_audit_input_error"
      )
    )
  }

  # Out-of-range rule start_year / end_year values
  ok_panel <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_code = "15",
    year = 2020L,
    value = 0
  )
  for (bad_yr in ovf_vals) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_zero_fills(
          ok_panel,
          rules = tibble::tibble(
            polity_code = "ESP-1800-2025",
            item_code = "15",
            start_year = bad_yr,
            end_year = 2025
          )
        ),
        class = "whep_zero_audit_rules_error"
      )
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_zero_fills(
          ok_panel,
          rules = tibble::tibble(
            polity_code = "ESP-1800-2025",
            item_code = "15",
            start_year = 1900,
            end_year = bad_yr
          )
        ),
        class = "whep_zero_audit_rules_error"
      )
    )
  }

  # Exact 32-bit integer boundary doubles still succeed without warning
  edge_rules <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_code = "15",
    start_year = -as.double(.Machine$integer.max),
    end_year = as.double(.Machine$integer.max)
  )
  testthat::expect_no_warning(
    res_edge <- whep::diagnose_zero_fills(ok_panel, rules = edge_rules)
  )
  testthat::expect_identical(res_edge$summary$n_structural_zero_rule, 1L)
})
