# Tests for R/cbs_sources.R fast paths, parity with the multi-column fallback,
# and edge cases (empty inputs, duplicates, flags, overlap scaling, NA keys).

.cbs_sources_parity_compare <- function(actual, expected) {
  key_cols <- c("polity_code", "year", "item_cbs", "item_cbs_code", "element")
  a <- data.table::copy(data.table::as.data.table(actual))
  e <- data.table::copy(data.table::as.data.table(expected))
  data.table::setorderv(a, key_cols)
  data.table::setorderv(e, key_cols)

  testthat::expect_identical(names(a), names(e))
  testthat::expect_identical(nrow(a), nrow(e))
  for (col in setdiff(names(e), "value")) {
    testthat::expect_identical(a[[col]], e[[col]])
  }
  testthat::expect_identical(is.na(a[["value"]]), is.na(e[["value"]]))
  ok <- !is.na(e[["value"]])
  if (any(ok)) {
    testthat::expect_equal(
      a[["value"]][ok],
      e[["value"]][ok],
      tolerance = 1e-12
    )
  }
}

testthat::test_that(".select_best_source matches multi-column fallback across edge cases", {
  # Covers: primary precedence, duplicate summing, non-primary averaging,
  # all-NA primary falling through to mean, 2010-2013 overlap scaling (including
  # ratio == 1, ratio clamped to [0.2, 5], thin 1-year overlap left unscaled,
  # and Inf/Inf NaN overlap ratio), negative/Inf clamping, agreeing vs
  # disagreeing FAO flags, NA flags on non-NA rows, NA values with flags, and
  # periodized area labels.
  raw <- tibble::tribble(
    ~area,        ~polity_code,    ~year, ~item_cbs,  ~item_cbs_code, ~element,          ~source,            ~unit,    ~value,   ~fao_flag,
    "OldName",    "ARM-1991-2025", 2010L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "NewName",    "ARM-1991-2025", 2010L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 200,      "A",
    "OldName",    "ARM-1991-2025", 2011L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "NewName",    "ARM-1991-2025", 2011L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 200,      "A",
    "OldName",    "ARM-1991-2025", 2005L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 50,       "E",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "production",      "FAOSTAT_prod",     "tonnes", 30,       "A",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "production",      "FAOSTAT_prod",     "tonnes", 12,       "A",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "production",      "FAOSTAT_FBS_New",  "tonnes", 999,      "I",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "feed",            "FAOSTAT_CBS",      "tonnes", 10,       "E",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "feed",            "FAOSTAT_trade",    "tonnes", 20,       "I",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "seed",            "FAOSTAT_CBS",      "tonnes", 15,       "X",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "seed",            "FAOSTAT_trade",    "tonnes", 25,       "X",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "other_uses",      "FAOSTAT_FBS_New",  "tonnes", NA_real_, "A",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "other_uses",      "FAOSTAT_CBS",      "tonnes", NA_real_, "E",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "import",          "FAOSTAT_FBS_New",  "tonnes", -5,       "I",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "stock_variation", "FAOSTAT_FBS_New",  "tonnes", -12,      "I",
    "NewName",    "ARM-1991-2025", 2015L, "Wheat",    2511L,          "export",          "FAOSTAT_FBS_New",  "tonnes", Inf,      "I",
    "OtherArea",  "ESP-1800-2025", 2010L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "OtherArea",  "ESP-1800-2025", 2010L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 100,      "A",
    "OtherArea",  "ESP-1800-2025", 2011L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "OtherArea",  "ESP-1800-2025", 2011L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 100,      "A",
    "OtherArea",  "ESP-1800-2025", 2005L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 40,       "E",
    "OtherArea",  "ESP-1800-2025", 2010L, "Maize",    2514L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 10,       "E",
    "OtherArea",  "ESP-1800-2025", 2010L, "Maize",    2514L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 25,       "A",
    "OtherArea",  "ESP-1800-2025", 2005L, "Maize",    2514L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 40,       "E",
    "CustomFlag", "FRA-1919-2025", 2010L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_Old",  "tonnes", 10,       "Z_CUSTOM",
    "CustomFlag", "FRA-1919-2025", 2010L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_New",  "tonnes", 20,       "Z_CUSTOM",
    "CustomFlag", "FRA-1919-2025", 2011L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_Old",  "tonnes", Inf,      "Z_CUSTOM",
    "CustomFlag", "FRA-1919-2025", 2011L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_New",  "tonnes", Inf,      "Z_CUSTOM",
    "CustomFlag", "FRA-1919-2025", 2005L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_Old",  "tonnes", 5,        "Z_CUSTOM",
    NA_character_, "ITA-1946-2025", 2015L, "Wheat",   2511L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 10,       "A"
  )

  fast <- whep:::.select_best_source(raw)
  dt_filt <- data.table::as.data.table(raw)[!is.na(area)]
  key_cols <- c("polity_code", "year", "item_cbs", "item_cbs_code", "element")
  primary_sources <- c("FAOSTAT_prod", "FAOSTAT_FBS_New", "FAOSTAT_FBS_Old")
  fallback <- whep:::.cbs_select_best_fallback(
    dt_filt,
    key_cols,
    primary_sources,
    rebase = NULL
  )

  .cbs_sources_parity_compare(fast, fallback)

  # Verify specific semantic expectations on the fast path
  f_tbl <- tibble::as_tibble(fast)
  testthat::expect_equal(
    dplyr::filter(f_tbl, polity_code == "ARM-1991-2025", year == 2005L)$value,
    100
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, polity_code == "ARM-1991-2025", year == 2005L)$source,
    "FAOSTAT_FBS_Old_scaled"
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "ARM-1991-2025",
      element == "production"
    )$value,
    42
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "ARM-1991-2025",
      element == "feed"
    )$value,
    15
  )
  testthat::expect_true(is.na(
    dplyr::filter(
      f_tbl,
      polity_code == "ARM-1991-2025",
      element == "feed"
    )$fao_flag
  ))
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "ARM-1991-2025",
      element == "seed"
    )$fao_flag,
    "X"
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "ARM-1991-2025",
      element == "other_uses"
    )$fao_flag,
    "E"
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "ARM-1991-2025",
      element == "import"
    )$value,
    0
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "ARM-1991-2025",
      element == "stock_variation"
    )$value,
    -12
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "ARM-1991-2025",
      element == "export"
    )$value,
    0
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "ESP-1800-2025",
      year == 2005L,
      item_cbs == "Barley"
    )$source,
    "FAOSTAT_FBS_Old"
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "ESP-1800-2025",
      year == 2005L,
      item_cbs == "Maize"
    )$value,
    40
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, polity_code == "FRA-1919-2025", year == 2005L)$value,
    10
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      polity_code == "FRA-1919-2025",
      year == 2005L
    )$fao_flag,
    "Z_CUSTOM"
  )
})

testthat::test_that(".select_best_source handles empty inputs and exclude_elements", {
  empty <- data.table::data.table(
    area = character(),
    polity_code = character(),
    year = integer(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    source = character(),
    unit = character(),
    value = numeric()
  )
  out_empty <- whep:::.select_best_source(empty)
  testthat::expect_s3_class(out_empty, "data.table")
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(
    names(out_empty),
    c(
      "area",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "year",
      "source",
      "value",
      "fao_flag"
    )
  )

  # Mixed unit only on an excluded element must not abort, while a mixed unit
  # on a kept element must still abort.
  mixed_excl <- tibble::tribble(
    ~area,   ~polity_code,    ~year, ~item_cbs, ~item_cbs_code, ~element, ~source,           ~unit,    ~value,
    "Spain", "ESP-1800-2025", 2015L, "Wheat",   2511L,          "food",   "FAOSTAT_FBS_New", "tonnes", 100,
    "Spain", "ESP-1800-2025", 2015L, "Wheat",   2511L,          "losses", "FAOSTAT_FBS_New", "tonnes", 5,
    "Spain", "ESP-1800-2025", 2015L, "Wheat",   2511L,          "losses", "FAOSTAT_CBS",     "heads",  5
  )
  res_excl <- whep:::.select_best_source(
    mixed_excl,
    exclude_elements = c("losses", "residuals", "tourist")
  )
  testthat::expect_identical(nrow(res_excl), 1L)
  testthat::expect_identical(res_excl$element, "food")

  mixed_kept <- tibble::tribble(
    ~area,   ~polity_code,    ~year, ~item_cbs, ~item_cbs_code, ~element, ~source,           ~unit,    ~value,
    "Spain", "ESP-1800-2025", 2015L, "Wheat",   2511L,          "food",   "FAOSTAT_FBS_New", "tonnes", 100,
    "Spain", "ESP-1800-2025", 2015L, "Wheat",   2511L,          "food",   "FAOSTAT_CBS",     "heads",  100,
    "Spain", "ESP-1800-2025", 2015L, "Wheat",   2511L,          "losses", "FAOSTAT_FBS_New", "tonnes", 5
  )
  testthat::expect_error(
    whep:::.select_best_source(
      mixed_kept,
      exclude_elements = c("losses", "residuals", "tourist")
    ),
    "mixes 2 units"
  )
})

testthat::test_that(".cbs_area_labels matches deterministic order with NA years and missing cols", {
  # Missing source and year columns
  minimal <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ARM-1991-2025", "ARM-1991-2025"),
    area = c("Beta", "Zeta", "Alpha")
  )
  res_min <- whep:::.cbs_area_labels(minimal)
  testthat::expect_identical(
    res_min$polity_code,
    c("ARM-1991-2025", "ESP-1800-2025")
  )
  testthat::expect_identical(res_min$area, c("Alpha", "Beta"))

  # NA year sorts before finite years (matches setorderv na.last = FALSE)
  with_na_yr <- data.table::data.table(
    polity_code = c(
      "ARM-1991-2025",
      "ARM-1991-2025",
      "ESP-1800-2025",
      "ESP-1800-2025"
    ),
    year = c(2000L, NA_integer_, 2010L, 2005L),
    area = c("Later", "FromNAYear", "Newer", "Earlier"),
    source = c(
      "FAOSTAT_FBS_New",
      "FAOSTAT_FBS_New",
      "FAOSTAT_FBS_Old",
      "FAOSTAT_FBS_Old"
    )
  )
  res_na <- whep:::.cbs_area_labels(with_na_yr)
  testthat::expect_identical(res_na$area, c("FromNAYear", "Earlier"))

  # Empty frame
  empty <- data.table::data.table(
    polity_code = character(),
    year = integer(),
    area = character(),
    source = character()
  )
  res_empty <- whep:::.cbs_area_labels(empty)
  testthat::expect_identical(nrow(res_empty), 0L)
  testthat::expect_identical(names(res_empty), c("polity_code", "area"))
})

testthat::test_that(".get_traded_residues and .get_fiber_tobacco handle double/integer codes and empty matches", {
  cbs_trade <- tibble::tribble(
    ~item_code_trade, ~item_cbs,
    100,              "Molasses",
    200,              "Wheat and products",
    826,              "Tobacco"
  )
  items <- tibble::tribble(
    ~item_cbs,            ~item_cbs_code, ~comm_group,
    "Molasses",           2544L,          "Sweeteners",
    "Wheat and products", 2511L,          "Cereals",
    "Tobacco",            2659L,          "Stimulants"
  )

  # Integer item_code_trade vs double in cbs_trade + pre-2014 filtering
  trade <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_code_trade, ~element, ~unit, ~value,
    2013L, "Spain", "ESP-1800-2025", 100L,             "import", "t",   999,
    2015L, "Spain", "ESP-1800-2025", 100L,             "import", "t",   40,
    2015L, "Spain", "ESP-1800-2025", 100L,             "import", "t",   60,
    2015L, "Spain", "ESP-1800-2025", 200L,             "import", "t",   500
  )
  tr_out <- whep:::.get_traded_residues(trade, cbs_trade, items)
  testthat::expect_identical(nrow(tr_out), 1L)
  testthat::expect_equal(tr_out$value, 100)
  testthat::expect_identical(tr_out$item_cbs_code, 2544L)

  # Empty match still preserves schema (and aborts when unit column is absent)
  tr_empty <- whep:::.get_traded_residues(
    dplyr::filter(trade, year < 2014L),
    cbs_trade,
    items
  )
  testthat::expect_identical(nrow(tr_empty), 0L)
  testthat::expect_error(
    whep:::.get_traded_residues(
      dplyr::select(dplyr::filter(trade, year < 2014L), -"unit"),
      cbs_trade,
      items
    ),
    "unit"
  )

  # .get_fiber_tobacco filters pre-2014 and downstream production
  cbs_new <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_cbs,    ~item_cbs_code, ~element,     ~unit,  ~value,
    2012L, "Spain", "ESP-1800-2025", "Tobacco",    826L,           "production", "TRUE", 500,
    2015L, "Spain", "ESP-1800-2025", "Tobacco",    826L,           "production", "TRUE", 80,
    2015L, "Spain", "ESP-1800-2025", "Cigarettes", 828L,           "production", "TRUE", 50,
    2015L, "Spain", "ESP-1800-2025", "Cigarettes", 828L,           "import",     "TRUE", 12
  )
  ft_out <- whep:::.get_fiber_tobacco(cbs_new, cbs_trade, items)
  testthat::expect_identical(nrow(ft_out), 2L)
  testthat::expect_equal(
    dplyr::filter(ft_out, element == "production")$value,
    80
  )
  testthat::expect_equal(
    dplyr::filter(ft_out, element == "import")$value,
    12
  )
})

# -- Policy 11: native polity_code execution and 0-diff parity -----------------

.cbs_sources_polity_compare <- function(actual, expected, key_col) {
  key_cols <- c(key_col, "year", "item_cbs", "item_cbs_code", "element")
  a <- data.table::copy(data.table::as.data.table(actual))
  e <- data.table::copy(data.table::as.data.table(expected))
  data.table::setorderv(a, key_cols)
  data.table::setorderv(e, key_cols)

  testthat::expect_identical(names(a), names(e))
  testthat::expect_identical(nrow(a), nrow(e))
  num_cols <- intersect(c("value", "value_sd_log"), names(e))
  for (col in setdiff(names(e), num_cols)) {
    testthat::expect_identical(a[[col]], e[[col]])
  }
  for (col in num_cols) {
    testthat::expect_identical(is.na(a[[col]]), is.na(e[[col]]))
    ok <- !is.na(e[[col]])
    if (any(ok)) {
      testthat::expect_equal(a[[col]][ok], e[[col]][ok], tolerance = 1e-12)
    }
  }
}

testthat::test_that(".select_best_source runs natively on polity_code with 0-diff parity", {
  legacy <- tibble::tribble(
    ~area,        ~area_code, ~year, ~item_cbs,  ~item_cbs_code, ~element,          ~source,            ~unit,    ~value,   ~fao_flag,
    "OldSpain",   203L,       2010L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "NewSpain",   203L,       2010L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 200,      "A",
    "OldSpain",   203L,       2011L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "NewSpain",   203L,       2011L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 200,      "A",
    "OldSpain",   203L,       2005L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 50,       "E",
    "NewSpain",   203L,       2015L, "Wheat",    2511L,          "production",      "FAOSTAT_prod",     "tonnes", 30,       "A",
    "NewSpain",   203L,       2015L, "Wheat",    2511L,          "production",      "FAOSTAT_prod",     "tonnes", 12,       "A",
    "NewSpain",   203L,       2015L, "Wheat",    2511L,          "feed",            "FAOSTAT_CBS",      "tonnes", 10,       "E",
    "NewSpain",   203L,       2015L, "Wheat",    2511L,          "feed",            "FAOSTAT_trade",    "tonnes", 20,       "I",
    "NewSpain",   203L,       2015L, "Wheat",    2511L,          "stock_variation", "FAOSTAT_FBS_New",  "tonnes", -12,      "I",
    "NewSpain",   203L,       2015L, "Wheat",    2511L,          "import",          "FAOSTAT_FBS_New",  "tonnes", -5,       "I",
    "France",     68L,        2015L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 80,       "A"
  )
  pol_map <- c("203" = "ESP-1800-2025", "68" = "FRA-1800-2025")
  pol_with_area <- legacy |>
    dplyr::mutate(
      polity_code = unname(pol_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  pol_only <- dplyr::select(pol_with_area, -"area")

  res_leg <- whep:::.select_best_source(legacy)
  res_pol <- whep:::.select_best_source(pol_with_area)
  res_pol_only <- whep:::.select_best_source(pol_only)

  testthat::expect_false("area_code" %in% names(res_pol))
  testthat::expect_true("polity_code" %in% names(res_pol))
  testthat::expect_false("area" %in% names(res_pol_only))
  testthat::expect_false("area_code" %in% names(res_pol_only))

  # 0-diff parity between legacy area_code and native polity_code
  leg_as_pol <- data.table::copy(res_leg)
  data.table::set(
    leg_as_pol,
    j = "polity_code",
    value = unname(pol_map[as.character(leg_as_pol[["area_code"]])])
  )
  data.table::set(leg_as_pol, j = "area_code", value = NULL)
  data.table::setcolorder(leg_as_pol, names(res_pol))
  .cbs_sources_polity_compare(res_pol, leg_as_pol, "polity_code")

  # 0-diff parity with vs without optional display `area` column
  pol_no_area <- data.table::copy(res_pol)
  data.table::set(pol_no_area, j = "area", value = NULL)
  .cbs_sources_polity_compare(res_pol_only, pol_no_area, "polity_code")

  # Exact parity with fallback path on native polity_code (with and without area)
  key_cols <- c("polity_code", "year", "item_cbs", "item_cbs_code", "element")
  primary_sources <- c("FAOSTAT_prod", "FAOSTAT_FBS_New", "FAOSTAT_FBS_Old")
  fb_pol <- whep:::.cbs_select_best_fallback(
    data.table::as.data.table(pol_with_area),
    key_cols,
    primary_sources,
    rebase = NULL
  )
  fb_only <- whep:::.cbs_select_best_fallback(
    data.table::as.data.table(pol_only),
    key_cols,
    primary_sources,
    rebase = NULL
  )
  .cbs_sources_polity_compare(res_pol, fb_pol, "polity_code")
  .cbs_sources_polity_compare(res_pol_only, fb_only, "polity_code")

  # NA polity_code rows are dropped; empty polity_code input preserves schema
  with_na <- dplyr::bind_rows(
    pol_only,
    tibble::tibble(
      polity_code = NA_character_,
      year = 2015L,
      item_cbs = "Wheat",
      item_cbs_code = 2511L,
      element = "food",
      source = "FAOSTAT_FBS_New",
      unit = "tonnes",
      value = 999,
      fao_flag = "A"
    )
  )
  .cbs_sources_polity_compare(
    whep:::.select_best_source(with_na),
    res_pol_only,
    "polity_code"
  )

  empty_pol <- whep:::.select_best_source(pol_only[0L, ])
  testthat::expect_identical(nrow(empty_pol), 0L)
  testthat::expect_identical(
    names(empty_pol),
    c(
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "year",
      "source",
      "value",
      "fao_flag"
    )
  )
})

testthat::test_that("polity_code works across residue, fiber, label, collapse, and lookup helpers", {
  cbs_trade <- tibble::tribble(
    ~item_code_trade, ~item_cbs,
    100,              "Molasses",
    826,              "Tobacco"
  )
  items <- tibble::tribble(
    ~item_cbs,  ~item_cbs_code, ~comm_group,
    "Molasses", 2544L,          "Sweeteners",
    "Tobacco",  2659L,          "Stimulants"
  )

  trade_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_code_trade, ~element, ~unit, ~value,
    2015L, "ESP-1800-2025", 100L,             "import", "t",   40,
    2015L, "ESP-1800-2025", 100L,             "import", "t",   60
  )
  tr_pol <- whep:::.get_traded_residues(trade_pol, cbs_trade, items)
  testthat::expect_identical(nrow(tr_pol), 1L)
  testthat::expect_identical(tr_pol$polity_code, "ESP-1800-2025")
  testthat::expect_equal(tr_pol$value, 100)
  testthat::expect_false("area_code" %in% names(tr_pol))

  tr_pol_empty <- whep:::.get_traded_residues(trade_pol[0L, ], cbs_trade, items)
  testthat::expect_identical(nrow(tr_pol_empty), 0L)
  testthat::expect_true("polity_code" %in% names(tr_pol_empty))

  cbs_new_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,    ~item_cbs_code, ~element,     ~unit,  ~value,
    2015L, "ESP-1800-2025", "Tobacco",    826L,           "production", "TRUE", 80,
    2015L, "ESP-1800-2025", "Cigarettes", 828L,           "production", "TRUE", 50,
    2015L, "ESP-1800-2025", "Cigarettes", 828L,           "import",     "TRUE", 12
  )
  ft_pol <- whep:::.get_fiber_tobacco(cbs_new_pol, cbs_trade, items)
  testthat::expect_identical(nrow(ft_pol), 2L)
  testthat::expect_false("area_code" %in% names(ft_pol))
  testthat::expect_equal(
    dplyr::filter(ft_pol, element == "production")$value,
    80
  )
  ft_pol_empty <- whep:::.get_fiber_tobacco(
    dplyr::filter(cbs_new_pol, year < 2014L),
    cbs_trade,
    items
  )
  testthat::expect_identical(nrow(ft_pol_empty), 0L)
  testthat::expect_true("polity_code" %in% names(ft_pol_empty))

  # .cbs_area_labels and .attach_cbs_area_label on polity_code
  lbl_in <- data.table::data.table(
    polity_code = c("FRA-1800-2025", "ESP-1800-2025", "ESP-1800-2025"),
    year = c(2010L, 2010L, 2005L),
    area = c("France", "Spain New", "Spain Old"),
    source = c("FAOSTAT_FBS_Old", "FAOSTAT_FBS_New", "FAOSTAT_FBS_Old")
  )
  lbl_out <- whep:::.cbs_area_labels(lbl_in)
  testthat::expect_identical(
    lbl_out$polity_code,
    c("ESP-1800-2025", "FRA-1800-2025")
  )
  testthat::expect_identical(lbl_out$area, c("Spain New", "France"))

  attached <- whep:::.attach_cbs_area_label(
    data.table::data.table(
      year = 2010L,
      polity_code = c("ESP-1800-2025", "FRA-1800-2025"),
      value = c(1, 2)
    ),
    lbl_out
  )
  testthat::expect_identical(attached$area, c("Spain New", "France"))

  # .collapse_cbs_observations with and without `area`
  coll_in <- tibble::tribble(
    ~year, ~polity_code,    ~area,       ~item_cbs, ~item_cbs_code, ~element,     ~value, ~source,           ~fao_flag,
    1950L, "DZA-1919-1962", "Alg (old)", "Wheat",   2511L,          "production", 100,    "FAOSTAT_prod",    "A",
    1950L, "DZA-1919-1962", "Algeria",   "Wheat",   2511L,          "production", 140,    "historical_test", "E"
  )
  coll_area <- whep:::.collapse_cbs_observations(coll_in)
  testthat::expect_identical(nrow(coll_area), 1L)
  testthat::expect_equal(coll_area$value, 140)
  testthat::expect_identical(coll_area$source, "historical_test")
  testthat::expect_identical(coll_area$area, "Alg (old)")

  coll_no_area <- whep:::.collapse_cbs_observations(
    dplyr::select(coll_in, -"area")
  )
  testthat::expect_identical(nrow(coll_no_area), 1L)
  testthat::expect_equal(coll_no_area$value, 140)
  testthat::expect_false("area" %in% names(coll_no_area))

  # .extract_source_lookup on polity_code
  sl_pol <- whep:::.extract_source_lookup(coll_no_area)
  testthat::expect_identical(
    names(sl_pol),
    c("year", "polity_code", "item_cbs_code", "element", "source", "fao_flag")
  )

  # .cbs_source_rank ranks comma-joined precision sources alongside "mean"
  testthat::expect_identical(
    whep:::.cbs_source_rank(c("FAOSTAT_CBS,FAOSTAT_trade", "mean"), 2015L),
    c(9L, 9L)
  )
})

testthat::test_that(".cbs_combine_sources runs end-to-end on native polity_code and mixed legacy inputs", {
  empty_pol <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    unit = character(),
    value = numeric(),
    fao_flag = character()
  )
  inputs_pol <- list(
    fbs_new = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element, ~unit,    ~value, ~fao_flag,
      2015L, "ESP-1800-2025", "Wheat",   2511L,          "food",   "tonnes", 200,    "A"
    ),
    fbs_old = empty_pol,
    cbs_animals = empty_pol,
    cbs_crops = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element, ~unit,    ~value, ~fao_flag,
      2015L, "ESP-1800-2025", "Wheat",   2511L,          "feed",   "tonnes", 100,    "A"
    ),
    cbs_new = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs = character(),
      item_cbs_code = integer(),
      element = character(),
      unit = character(),
      value = numeric()
    ),
    fao_trade = tibble::tibble(
      year = 2015L,
      polity_code = "ESP-1800-2025",
      item_code_trade = 165L,
      element = "import",
      unit = "t",
      value = 50
    ),
    primary_cbs = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~unit,    ~value, ~fao_flag,
      2015L, "ESP-1800-2025", "Wheat",   2511L,          "production", "tonnes", 500,    "A"
    ),
    crop_residues = empty_pol,
    trade_hist = empty_pol,
    fbs_rebase = NULL
  )
  out_pol <- whep:::.cbs_combine_sources(inputs_pol)
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_equal(
    dplyr::filter(tibble::as_tibble(out_pol), element == "production")$value,
    500
  )
  testthat::expect_equal(
    dplyr::filter(tibble::as_tibble(out_pol), element == "food")$value,
    200
  )

  # Mixed legacy input: primary_cbs carries both polity_code & area_code while
  # fbs_new carries only area_code (the real build_commodity_balances() shape).
  # Must fall back cleanly to area_code without dropping fbs_new rows.
  mixed_raw <- tibble::tribble(
    ~area,   ~area_code, ~polity_code,    ~year, ~item_cbs, ~item_cbs_code, ~element,     ~source,           ~unit,    ~value, ~fao_flag,
    "Spain", 203L,       "ESP-1800-2025", 2015L, "Wheat",   2511L,          "production", "FAOSTAT_prod",    "tonnes", 500,    "A",
    "Spain", 203L,       NA_character_,   2015L, "Wheat",   2511L,          "food",       "FAOSTAT_FBS_New", "tonnes", 200,    "A"
  )
  out_mixed <- whep:::.select_best_source(mixed_raw)
  testthat::expect_identical(nrow(out_mixed), 2L)
  testthat::expect_true("area_code" %in% names(out_mixed))
  testthat::expect_equal(
    dplyr::filter(tibble::as_tibble(out_mixed), element == "food")$value,
    200
  )
})

# -- Policy 7/8: precision-weighted source pooling hook ------------------------

testthat::test_that(".select_best_source combine_mode = 'precision' pools multi-source cells with conflict flags", {
  raw <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs, ~item_cbs_code, ~element,          ~source,           ~unit,    ~value,   ~fao_flag,
    # Primary source keeps precedence over non-primary
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "production",      "FAOSTAT_prod",    "tonnes", 500,      "A",
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "production",      "FAOSTAT_CBS",     "tonnes", 900,      "I",
    # Multi-source non-primary: official A (sd=0.03) vs imputed I (sd=0.25), agrees (|z| <= 3)
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "feed",            "FAOSTAT_CBS",     "tonnes", 100,      "A",
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "feed",            "FAOSTAT_trade",   "tonnes", 150,      "I",
    # Multi-source non-primary with severe conflict: A (100) vs A (250) -> |z| = 21.6 > 3
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "import",          "FAOSTAT_CBS",     "tonnes", 100,      "A",
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "import",          "FAOSTAT_trade",   "tonnes", 250,      "A",
    # Single-source non-primary: exact passthrough (Policy 8) + dataset-specific source
    "ESP-1800-2025", 1950L, "Wheat",   2511L,          "export",          "trade_hist",      "tonnes", 77.125,   "E",
    # Negative multi-source stock_variation: pools on linear scale without error
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "stock_variation", "FAOSTAT_CBS",     "tonnes", -10,      "A",
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "stock_variation", "FAOSTAT_trade",   "tonnes", -30,      "I",
    # Duplicate same-source non-primary rows: pools via pool_sources_precision() without error
    "ESP-1800-2025", 2015L, "Barley",  2513L,          "feed",            "FAOSTAT_CBS",     "tonnes", 100,      "A",
    "ESP-1800-2025", 2015L, "Barley",  2513L,          "feed",            "FAOSTAT_CBS",     "tonnes", 120,      "E",
    # Zero + zero non-primary cell -> 0 with sd_log = 0
    "ESP-1800-2025", 2015L, "Barley",  2513L,          "seed",            "FAOSTAT_CBS",     "tonnes", 0,        "A",
    "ESP-1800-2025", 2015L, "Barley",  2513L,          "seed",            "FAOSTAT_trade",   "tonnes", 0,        "E",
    # All-NA cell -> NA value, NA sd_log, FALSE conflict
    "ESP-1800-2025", 2015L, "Barley",  2513L,          "other_uses",      "FAOSTAT_FBS_New", "tonnes", NA_real_, "A",
    "ESP-1800-2025", 2015L, "Barley",  2513L,          "other_uses",      "FAOSTAT_CBS",     "tonnes", NA_real_, "E"
  )

  # Default priority mode omits precision/uncertainty columns
  prio <- whep:::.select_best_source(raw)
  testthat::expect_false("method_consolidation" %in% names(prio))
  testthat::expect_false("conflict_flag" %in% names(prio))
  testthat::expect_false("value_sd_log" %in% names(prio))
  testthat::expect_equal(
    dplyr::filter(
      tibble::as_tibble(prio),
      item_cbs == "Wheat",
      element == "feed"
    )$value,
    125
  )

  # Precision mode without include_uncertainty keeps value_sd_log opt-in (Policy 8)
  prec_lean <- whep:::.select_best_source(raw, combine_mode = "precision")
  testthat::expect_true(all(
    c("method_consolidation", "conflict_flag") %in% names(prec_lean)
  ))
  testthat::expect_false("value_sd_log" %in% names(prec_lean))
  testthat::expect_true(all(prec_lean$method_consolidation == "precision"))

  # Precision mode with include_uncertainty = TRUE
  prec <- whep:::.select_best_source(
    raw,
    combine_mode = "precision",
    include_uncertainty = TRUE
  )
  p_tbl <- tibble::as_tibble(prec)

  # Analytical closed-form check for Wheat feed: A (sd=0.03) vs I (sd=0.25)
  w_a <- 1 / 0.03^2
  w_i <- 1 / 0.25^2
  exp_feed <- exp((w_a * log(100) + w_i * log(150)) / (w_a + w_i))
  exp_sd_feed <- 1 / sqrt(w_a + w_i)
  feed_row <- dplyr::filter(p_tbl, item_cbs == "Wheat", element == "feed")
  testthat::expect_equal(feed_row$value, exp_feed, tolerance = 1e-12)
  testthat::expect_equal(feed_row$value_sd_log, exp_sd_feed, tolerance = 1e-12)
  testthat::expect_lt(feed_row$value_sd_log, 0.03)
  testthat::expect_false(feed_row$conflict_flag)
  testthat::expect_identical(feed_row$source, "FAOSTAT_CBS,FAOSTAT_trade")
  testthat::expect_true(is.na(feed_row$fao_flag))

  # Direct agreement with consolidate_sources(mode = "precision")
  cs_ref <- whep::consolidate_sources(
    dplyr::filter(raw, item_cbs == "Wheat", element == "feed"),
    value_col = value,
    source_col = source,
    .by = c("polity_code", "item_cbs", "element"),
    mode = "precision",
    include_uncertainty = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(feed_row$value, cs_ref$value, tolerance = 1e-12)
  testthat::expect_equal(
    feed_row$value_sd_log,
    cs_ref$value_sd_log,
    tolerance = 1e-12
  )
  testthat::expect_identical(feed_row$conflict_flag, cs_ref$conflict_flag)

  # Conflicted multi-source cell: A (100) vs A (250) -> geometric mean + conflict TRUE
  imp_row <- dplyr::filter(p_tbl, item_cbs == "Wheat", element == "import")
  testthat::expect_equal(imp_row$value, sqrt(100 * 250), tolerance = 1e-12)
  testthat::expect_true(imp_row$conflict_flag)
  testthat::expect_identical(imp_row$fao_flag, "A")

  # Raising conflict_z above |z| (~21.6) clears the conflict flag
  prec_high_z <- whep:::.select_best_source(
    raw,
    combine_mode = "precision",
    conflict_z = 25
  )
  testthat::expect_false(
    dplyr::filter(
      tibble::as_tibble(prec_high_z),
      item_cbs == "Wheat",
      element == "import"
    )$conflict_flag
  )

  # Primary precedence intact
  prod_row <- dplyr::filter(p_tbl, item_cbs == "Wheat", element == "production")
  testthat::expect_equal(prod_row$value, 500)
  testthat::expect_identical(prod_row$source, "FAOSTAT_prod")
  testthat::expect_false(prod_row$conflict_flag)
  testthat::expect_equal(prod_row$value_sd_log, 0.03)

  # Single-source non-primary exact passthrough (Policy 8)
  exp_row <- dplyr::filter(p_tbl, item_cbs == "Wheat", element == "export")
  testthat::expect_identical(exp_row$value, 77.125)
  testthat::expect_identical(exp_row$source, "trade_hist")
  testthat::expect_false(exp_row$conflict_flag)
  testthat::expect_equal(exp_row$value_sd_log, 0.15)

  # Negative stock_variation pooled on linear scale, heavily favoring flag A (-10)
  sv_row <- dplyr::filter(
    p_tbl,
    item_cbs == "Wheat",
    element == "stock_variation"
  )
  testthat::expect_lt(sv_row$value, -10)
  testthat::expect_gt(sv_row$value, -11)

  # Duplicate same-source non-primary cell pooled cleanly
  dup_row <- dplyr::filter(p_tbl, item_cbs == "Barley", element == "feed")
  testthat::expect_gt(dup_row$value, 100)
  testthat::expect_lt(dup_row$value, 105)
  testthat::expect_identical(dup_row$source, "FAOSTAT_CBS")

  # Zero + zero -> 0 with sd_log = 0; all-NA -> NA value and NA sd_log
  seed_row <- dplyr::filter(p_tbl, item_cbs == "Barley", element == "seed")
  testthat::expect_equal(seed_row$value, 0)
  testthat::expect_equal(seed_row$value_sd_log, 0)
  na_row <- dplyr::filter(p_tbl, item_cbs == "Barley", element == "other_uses")
  testthat::expect_true(is.na(na_row$value))
  testthat::expect_true(is.na(na_row$value_sd_log))
  testthat::expect_false(na_row$conflict_flag)

  # Exact fast-path vs fallback-path parity in precision mode
  key_cols <- c("polity_code", "year", "item_cbs", "item_cbs_code", "element")
  primary_sources <- c("FAOSTAT_prod", "FAOSTAT_FBS_New", "FAOSTAT_FBS_Old")
  fb_prec <- whep:::.cbs_select_best_fallback(
    data.table::as.data.table(raw),
    key_cols,
    primary_sources,
    rebase = NULL,
    combine_mode = "precision",
    include_uncertainty = TRUE
  )
  .cbs_sources_polity_compare(prec, fb_prec, "polity_code")
})

testthat::test_that(".select_best_source precision mode respects custom reliability and validates args", {
  raw <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs, ~item_cbs_code, ~element, ~source,         ~unit,    ~value,
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "import", "FAOSTAT_CBS",   "tonnes", 100,
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "import", "FAOSTAT_trade", "tonnes", 200
  )
  # Custom source-keyed named numeric reliability: trust FAOSTAT_trade 10x more than FAOSTAT_CBS
  rel_vec <- c(FAOSTAT_CBS = 0.50, FAOSTAT_trade = 0.05)
  res_vec <- whep:::.select_best_source(
    raw,
    combine_mode = "precision",
    reliability = rel_vec,
    include_uncertainty = TRUE
  )
  w_cbs <- 1 / 0.50^2
  w_tr <- 1 / 0.05^2
  expected <- exp((w_cbs * log(100) + w_tr * log(200)) / (w_cbs + w_tr))
  testthat::expect_equal(res_vec$value, expected, tolerance = 1e-12)

  # Custom reliability as data frames: source-only, flag-only, and source+flag
  rel_src_df <- tibble::tribble(
    ~source,         ~obs_sd_log,
    "FAOSTAT_CBS",   0.50,
    "FAOSTAT_trade", 0.05
  )
  res_src_df <- whep:::.select_best_source(
    raw,
    combine_mode = "precision",
    reliability = rel_src_df
  )
  testthat::expect_equal(res_src_df$value, expected, tolerance = 1e-12)

  raw_flagged <- dplyr::mutate(raw, fao_flag = c("E", "A"))
  rel_flg_df <- tibble::tribble(
    ~flag, ~obs_sd_log,
    "E",   0.50,
    "A",   0.05
  )
  res_flg_df <- whep:::.select_best_source(
    raw_flagged,
    combine_mode = "precision",
    reliability = rel_flg_df
  )
  testthat::expect_equal(res_flg_df$value, expected, tolerance = 1e-12)

  rel_both_df <- tibble::tribble(
    ~source,         ~flag, ~obs_sd_log,
    "FAOSTAT_CBS",   "E",   0.50,
    "FAOSTAT_trade", "A",   0.05
  )
  res_both_df <- whep:::.select_best_source(
    raw_flagged,
    combine_mode = "precision",
    reliability = rel_both_df
  )
  testthat::expect_equal(res_both_df$value, expected, tolerance = 1e-12)

  # Priority mode with opt-in include_uncertainty attaches value_sd_log and conflict_flag
  prio_unc <- whep:::.select_best_source(
    raw_flagged,
    combine_mode = "priority",
    include_uncertainty = TRUE
  )
  testthat::expect_equal(prio_unc$value, 150)
  testthat::expect_false(prio_unc$conflict_flag)
  testthat::expect_equal(prio_unc$value_sd_log, 0.20)
  testthat::expect_false("method_consolidation" %in% names(prio_unc))

  # reporting_polity_code-only input works when polity_code and area_code are absent
  rpc_raw <- dplyr::rename(raw, reporting_polity_code = "polity_code")
  rpc_out <- whep:::.select_best_source(rpc_raw)
  testthat::expect_identical(
    rpc_out$reporting_polity_code,
    "ESP-1800-2025"
  )
  testthat::expect_equal(rpc_out$value, 150)

  # Empty input in precision + include_uncertainty preserves schema
  empty_prec <- whep:::.select_best_source(
    raw[0L, ],
    combine_mode = "precision",
    include_uncertainty = TRUE
  )
  testthat::expect_identical(nrow(empty_prec), 0L)
  testthat::expect_true(all(
    c("method_consolidation", "conflict_flag", "value_sd_log") %in%
      names(empty_prec)
  ))

  # Validation failure branches
  testthat::expect_error(
    whep:::.select_best_source(raw, combine_mode = "bogus"),
    "combine_mode"
  )
  testthat::expect_error(
    whep:::.select_best_source(raw, combine_mode = "precision", conflict_z = 0),
    "conflict_z"
  )
  testthat::expect_error(
    whep:::.select_best_source(raw, include_uncertainty = "yes"),
    "include_uncertainty"
  )
  testthat::expect_error(
    whep:::.select_best_source(
      raw,
      combine_mode = "precision",
      reliability = c(FAOSTAT_CBS = -0.1)
    ),
    "positive"
  )
})

testthat::test_that(".cbs_combine_sources forwards combine_mode = 'precision' end-to-end", {
  empty_pol <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    unit = character(),
    value = numeric(),
    fao_flag = character()
  )
  inputs <- list(
    fbs_new = empty_pol,
    fbs_old = empty_pol,
    cbs_animals = empty_pol,
    cbs_crops = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs,  ~item_cbs_code, ~element, ~unit,    ~value, ~fao_flag,
      2015L, "ESP-1800-2025", "Molasses", 2544L,          "import", "tonnes", 100,    "A"
    ),
    cbs_new = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs = character(),
      item_cbs_code = integer(),
      element = character(),
      unit = character(),
      value = numeric()
    ),
    fao_trade = tibble::tibble(
      year = 2015L,
      polity_code = "ESP-1800-2025",
      item_code_trade = 165L,
      element = "import",
      unit = "t",
      value = 250
    ),
    primary_cbs = empty_pol,
    crop_residues = empty_pol,
    trade_hist = empty_pol,
    fbs_rebase = NULL
  )
  out_prio <- whep:::.cbs_combine_sources(inputs)
  out_prec <- whep:::.cbs_combine_sources(
    inputs,
    combine_mode = "precision",
    include_uncertainty = TRUE
  )
  # Priority averages 100 and 250 equally (175); precision weights flag A (0.03)
  # heavily over unflagged FAOSTAT_trade (default 0.20) and flags conflict (|z|=4.5).
  testthat::expect_equal(out_prio$value, 175)
  testthat::expect_lt(out_prec$value, 105)
  testthat::expect_true(out_prec$conflict_flag)
  testthat::expect_identical(out_prec$method_consolidation, "precision")
  testthat::expect_identical(out_prec$source, "FAOSTAT_CBS,FAOSTAT_trade")
})

testthat::test_that(".select_best_source keeps caller DT immutable and carries access", {
  raw_dt <- data.table::data.table(
    polity_code = c("FRA-1958-2025", "ESP-1975-2025", "ESP-1975-2025"),
    year = c(2015L, 2015L, 2015L),
    item_cbs = c("Wheat", "Wheat", "Wheat"),
    item_cbs_code = c(2511L, 2511L, 2511L),
    element = c("food", "food", "food"),
    source = c("FAOSTAT_FBS_New", "FAOSTAT_FBS_Old", "FAOSTAT_CBS"),
    unit = c("tonnes", "tonnes", "tonnes"),
    value = c(200, 100, 120),
    fao_flag = c("A", "E", "I")
  )
  snap <- serialize(raw_dt, NULL)
  out_p <- whep:::.select_best_source(raw_dt, combine_mode = "priority")
  testthat::expect_identical(serialize(raw_dt, NULL), snap)
  out_pr <- whep:::.select_best_source(
    raw_dt,
    combine_mode = "precision",
    include_uncertainty = TRUE
  )
  testthat::expect_identical(serialize(raw_dt, NULL), snap)
  testthat::expect_equal(nrow(out_p), 2L)
  testthat::expect_equal(nrow(out_pr), 2L)

  raw_r <- whep:::.mark_restricted_derived(data.table::copy(raw_dt))
  out_r <- whep:::.select_best_source(raw_r)
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")

  col_r <- whep:::.collapse_cbs_observations(raw_r)
  testthat::expect_identical(whep::whep_data_access(col_r), "restricted")

  # .cbs_source_rank edge cases: empty, NA, scalar/vector year, comma sources
  testthat::expect_identical(
    whep:::.cbs_source_rank(character(0L), integer(0L)),
    integer(0L)
  )
  testthat::expect_identical(
    whep:::.cbs_source_rank(
      c(
        NA_character_,
        "historical_fill",
        "historical_fill",
        "FAOSTAT_prod",
        "FAOSTAT_CBS,FAOSTAT_trade",
        "other"
      ),
      c(1950L, 1950L, 1970L, 2015L, 2015L, 2015L)
    ),
    c(11L, 1L, 8L, 2L, 9L, 11L)
  )
})
