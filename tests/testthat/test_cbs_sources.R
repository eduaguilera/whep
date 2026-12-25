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

testthat::test_that(".assemble_cbs_sources filters tea/palm, copies pp production only, and handles hist/mixed keys", {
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
  fbs_new <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_cbs,      ~item_cbs_code, ~element,          ~unit,    ~value, ~fao_flag,
    2015L, "ESP-1800-2025", "Spain", "Tea",          2635L,          "processing",      "tonnes", 10,     "A",
    2015L, "ESP-1800-2025", "Spain", "Tea",          2635L,          "domestic_supply", "tonnes", 20,     "A",
    2015L, "ESP-1800-2025", "Spain", "Tea",          2635L,          "stock_variation", "tonnes", 5,      "A",
    2015L, "ESP-1800-2025", "Spain", "Tea",          2635L,          "food",            "tonnes", 30,     "A",
    2015L, "ESP-1800-2025", "Spain", "Palm kernels", 2562L,          "production",      "tonnes", 50,     "A",
    2015L, "ESP-1800-2025", "Spain", "Palm kernels", 2562L,          "food",            "tonnes", 15,     "A",
    2015L, "ESP-1800-2025", "Spain", "Palm kernels", 2562L,          "import",          "tonnes", 12,     "A",
    2015L, "ESP-1800-2025", "Spain", "Hops",         2659L,          "production",      "tonnes", 40,     "A",
    2015L, "ESP-1800-2025", "Spain", "Hops",         2659L,          "import",          "tonnes", 7,      "A"
  )
  # trade_hist carries pre-1961, 1961 boundary, post-1961, and NA year rows.
  trade_hist <- data.table::data.table(
    year = c(1950L, 1961L, 1970L, NA_integer_),
    polity_code = rep("ESP-1800-2025", 4L),
    item_cbs = rep("Wheat", 4L),
    item_cbs_code = rep(2511L, 4L),
    element = rep("import", 4L),
    unit = rep("tonnes", 4L),
    value = c(15, 25, 35, 45),
    fao_flag = rep("E", 4L)
  )
  th_snap <- serialize(trade_hist, NULL)

  inputs <- list(
    fbs_new = fbs_new,
    fbs_old = empty_pol,
    cbs_animals = empty_pol,
    cbs_crops = empty_pol,
    primary_cbs = empty_pol,
    crop_residues = empty_pol,
    trade_hist = trade_hist
  )
  asm <- whep:::.assemble_cbs_sources(
    inputs,
    palm_kernels = empty_pol,
    traded_res = empty_pol,
    fiber_tobacco = empty_pol,
    items = whep::items_full
  )
  testthat::expect_identical(serialize(trade_hist, NULL), th_snap)
  testthat::expect_false("area" %in% names(asm))

  # Tea drops processing/domestic_supply/stock_variation, keeps food.
  tea_el <- asm[item_cbs_code == 2635L]$element
  testthat::expect_identical(tea_el, "food")

  # Palm kernels drops production/food/etc., keeps import.
  pk_el <- asm[item_cbs == "Palm kernels"]$element
  testthat::expect_identical(pk_el, "import")

  # Hops (in .cbs_pp_items()) copies production -> processing_primary, not import.
  hops <- asm[item_cbs == "Hops"]
  testthat::expect_setequal(
    hops$element,
    c("production", "import", "processing_primary")
  )
  testthat::expect_equal(
    hops[element == "processing_primary"]$value,
    40
  )

  # trade_hist retains strictly year < 1961L and labels source = "trade_hist".
  th_rows <- asm[source == "trade_hist"]
  testthat::expect_identical(nrow(th_rows), 1L)
  testthat::expect_identical(th_rows$year, 1950L)
  testthat::expect_equal(th_rows$value, 15)

  # All-NULL / empty parts return an empty data.table.
  all_null <- whep:::.assemble_cbs_sources(
    list(
      fbs_new = data.table::data.table(),
      fbs_old = NULL,
      cbs_animals = NULL,
      cbs_crops = NULL,
      primary_cbs = NULL,
      crop_residues = NULL,
      trade_hist = NULL
    ),
    palm_kernels = NULL,
    traded_res = NULL,
    fiber_tobacco = NULL,
    items = whep::items_full
  )
  testthat::expect_s3_class(all_null, "data.table")
  testthat::expect_identical(nrow(all_null), 0L)

  # .cbs_prep_source_part edge cases: NULL, 0-col, source/area-only, missing keys, NA keys.
  testthat::expect_null(whep:::.cbs_prep_source_part(NULL))
  testthat::expect_null(whep:::.cbs_prep_source_part(tibble::tibble()))
  testthat::expect_null(whep:::.cbs_prep_source_part(
    tibble::tibble(area = "Spain", source = "FAOSTAT_prod")
  ))
  miss_key <- whep:::.cbs_prep_source_part(
    tibble::tibble(polity_code = "ESP-1800-2025", value = 10)
  )
  testthat::expect_identical(nrow(miss_key), 0L)
  na_key <- whep:::.cbs_prep_source_part(tibble::tribble(
    ~year,       ~polity_code,    ~element, ~value,
    2015L,       "ESP-1800-2025", "food",   10,
    NA_integer_, "ESP-1800-2025", "food",   20,
    2015L,       NA_character_,   "food",   30,
    2015L,       "ESP-1800-2025", NA_character_, 40
  ))
  testthat::expect_identical(nrow(na_key), 1L)
  testthat::expect_equal(na_key$value, 10)

  # Mixed polity-native + legacy area_code parts resolve legacy rows once.
  legacy_part <- tibble::tribble(
    ~year, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~unit,    ~value,
    2015L, 203L,       "Barley",  2513L,          "food",   "tonnes", 90
  )
  mixed_asm <- whep:::.assemble_cbs_sources(
    list(
      fbs_new = fbs_new[4L, ],
      fbs_old = legacy_part,
      cbs_animals = NULL,
      cbs_crops = NULL,
      primary_cbs = NULL,
      crop_residues = NULL,
      trade_hist = NULL
    ),
    palm_kernels = NULL,
    traded_res = NULL,
    fiber_tobacco = NULL,
    items = whep::items_full
  )
  testthat::expect_true("polity_code" %in% names(mixed_asm))
  testthat::expect_false(anyNA(mixed_asm$polity_code))
  testthat::expect_identical(nrow(mixed_asm), 2L)
})

testthat::test_that(".get_traded_residues and .get_fiber_tobacco cover cartesian joins, units, and access", {
  # Duplicate item_code_trade triggers cartesian join branch in both helpers.
  cbs_trade_dup <- tibble::tribble(
    ~item_code_trade, ~item_cbs,
    100,              "Soyabean cake",
    100,              "Molasses",
    837,              "Rubber",
    828,              "Tobacco",
    829,              "Tobacco",
    831,              "Tobacco",
    826,              "Tobacco"
  )
  items_dup <- tibble::tribble(
    ~item_cbs,       ~item_cbs_code, ~comm_group,
    "Soyabean cake", 2590L,          "Oil cakes",
    "Molasses",      2544L,          "Sweeteners",
    "Rubber",        2899L,          "Industrial",
    "Tobacco",       2659L,          "Stimulants"
  )

  # Non-mass units ("An", "No") are dropped; "t" survives; restricted access carries.
  trade_in <- whep::whep_carry_access(tibble::tribble(
    ~year, ~polity_code,    ~item_code_trade, ~element, ~unit, ~value, ~data_access,
    2015L, "ESP-1800-2025", 100L,             "import", "t",   25,     "restricted",
    2015L, "ESP-1800-2025", 100L,             "import", "An",  999,    "restricted",
    2015L, "ESP-1800-2025", 100L,             "import", "No",  888,    "restricted"
  ))
  testthat::expect_warning(
    whep:::.get_traded_residues(trade_in, cbs_trade_dup, items_dup),
    "not denominated in mass"
  )
  tr_dup <- suppressWarnings(whep:::.get_traded_residues(
    trade_in,
    cbs_trade_dup,
    items_dup
  ))
  testthat::expect_identical(nrow(tr_dup), 2L)
  testthat::expect_setequal(tr_dup$item_cbs, c("Soyabean cake", "Molasses"))
  testthat::expect_true(all(tr_dup$value == 25))
  testthat::expect_identical(whep::whep_data_access(tr_dup), "restricted")

  # Double item_code_trade in trade vs integer in cbs_trade_dup.
  cbs_trade_int <- dplyr::mutate(
    cbs_trade_dup,
    item_code_trade = as.integer(.data$item_code_trade)
  )
  trade_dbl <- dplyr::mutate(
    trade_in,
    item_code_trade = as.double(.data$item_code_trade)
  )
  testthat::expect_warning(
    whep:::.get_traded_residues(trade_dbl, cbs_trade_int, items_dup),
    "not denominated in mass"
  )
  tr_dbl <- suppressWarnings(whep:::.get_traded_residues(
    trade_dbl,
    cbs_trade_int,
    items_dup
  ))
  testthat::expect_equal(tr_dbl$value, c(25, 25))

  # Empty traded_residues still preserves restricted access.
  tr_empty_r <- whep:::.get_traded_residues(
    dplyr::filter(trade_in, .data$year < 2014L),
    cbs_trade_dup,
    items_dup
  )
  testthat::expect_identical(nrow(tr_empty_r), 0L)
  testthat::expect_identical(whep::whep_data_access(tr_empty_r), "restricted")

  # .get_fiber_tobacco drops production for all 4 downstream codes (837,828,829,831),
  # keeps trade for them, exercises cartesian join, and propagates restricted access.
  cbs_new_in <- whep::whep_carry_access(tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~unit,  ~value, ~data_access,
    2015L, "ESP-1800-2025", 837L,           "production", "TRUE", 500,    "restricted",
    2015L, "ESP-1800-2025", 837L,           "export",     "TRUE", 40,     "restricted",
    2015L, "ESP-1800-2025", 828L,           "production", "TRUE", 50,     "restricted",
    2015L, "ESP-1800-2025", 829L,           "production", "TRUE", 60,     "restricted",
    2015L, "ESP-1800-2025", 831L,           "production", "TRUE", 70,     "restricted",
    2015L, "ESP-1800-2025", 826L,           "production", "TRUE", 80,     "restricted"
  ))
  ft_dup <- whep:::.get_fiber_tobacco(cbs_new_in, cbs_trade_dup, items_dup)
  testthat::expect_identical(nrow(ft_dup), 2L)
  testthat::expect_equal(
    dplyr::filter(ft_dup, .data$element == "production")$value,
    80
  )
  testthat::expect_equal(
    dplyr::filter(ft_dup, .data$element == "export")$value,
    40
  )
  testthat::expect_identical(whep::whep_data_access(ft_dup), "restricted")

  # Mixed units in cbs_new abort cleanly.
  cbs_mixed_u <- dplyr::mutate(
    cbs_new_in[1:2, ],
    unit = c("tonnes", "heads")
  )
  testthat::expect_error(
    whep:::.get_fiber_tobacco(cbs_mixed_u, cbs_trade_dup, items_dup),
    "mixes 2 units"
  )
})

testthat::test_that(".select_best_source and fallback match on ratio clamps, rebase, wide keys, and non-primary edge cases", {
  # Covers: lower clamp (0.2 via ratio 0 and ratio 0.05), upper clamp (5.0 via
  # ratio 20), non-finite median (all Inf overlap ratios -> unscaled), double
  # year & wide year span (> 1000 yr), wide item_cbs_code span (> 50000),
  # unknown polity codes, factor item/element/flag, and rebase with custom SD.
  raw <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs,    ~item_cbs_code, ~element,          ~source,           ~unit,    ~value, ~fao_flag,
    # Lower clamp: ratio = 0 / 100 = 0 -> clamped to 0.2
    "ZZZ-1900-2025", 2010,  "LowerClamp", 10L,            "food",            "FAOSTAT_FBS_Old", "tonnes", 100,    "E",
    "ZZZ-1900-2025", 2010,  "LowerClamp", 10L,            "food",            "FAOSTAT_FBS_New", "tonnes", 0,      "A",
    "ZZZ-1900-2025", 2011,  "LowerClamp", 10L,            "food",            "FAOSTAT_FBS_Old", "tonnes", 100,    "E",
    "ZZZ-1900-2025", 2011,  "LowerClamp", 10L,            "food",            "FAOSTAT_FBS_New", "tonnes", 5,      "A",
    "ZZZ-1900-2025", 900,   "LowerClamp", 10L,            "food",            "FAOSTAT_FBS_Old", "tonnes", 50,     "E",
    # Upper clamp: ratio = 2000 / 100 = 20 -> clamped to 5.0
    "ZZZ-1900-2025", 2010,  "UpperClamp", 90000L,         "food",            "FAOSTAT_FBS_Old", "tonnes", 100,    "E",
    "ZZZ-1900-2025", 2010,  "UpperClamp", 90000L,         "food",            "FAOSTAT_FBS_New", "tonnes", 2000,   "A",
    "ZZZ-1900-2025", 2011,  "UpperClamp", 90000L,         "food",            "FAOSTAT_FBS_Old", "tonnes", 100,    "E",
    "ZZZ-1900-2025", 2011,  "UpperClamp", 90000L,         "food",            "FAOSTAT_FBS_New", "tonnes", 2000,   "A",
    "ZZZ-1900-2025", 2005,  "UpperClamp", 90000L,         "food",            "FAOSTAT_FBS_Old", "tonnes", 10,     "E",
    # Non-finite median (Inf/1 = Inf in both overlap years -> left unscaled)
    "ZZZ-1900-2025", 2010,  "InfMed",     2511L,          "food",            "FAOSTAT_FBS_Old", "tonnes", 1,      "E",
    "ZZZ-1900-2025", 2010,  "InfMed",     2511L,          "food",            "FAOSTAT_FBS_New", "tonnes", Inf,    "A",
    "ZZZ-1900-2025", 2011,  "InfMed",     2511L,          "food",            "FAOSTAT_FBS_Old", "tonnes", 1,      "E",
    "ZZZ-1900-2025", 2011,  "InfMed",     2511L,          "food",            "FAOSTAT_FBS_New", "tonnes", Inf,    "A",
    "ZZZ-1900-2025", 2005,  "InfMed",     2511L,          "food",            "FAOSTAT_FBS_Old", "tonnes", 7,      "E",
    # Mixed-sign non-primary cell (+10 vs -30) -> linear fallback in precision
    "ESP-1800-2025", 2015,  "Wheat",      2511L,          "stock_variation", "FAOSTAT_CBS",     "tonnes", 10,     "A",
    "ESP-1800-2025", 2015,  "Wheat",      2511L,          "stock_variation", "FAOSTAT_trade",   "tonnes", -30,    "I",
    # Single-source zero non-primary cell -> value 0 and sd_log 0
    "ESP-1800-2025", 2015,  "Wheat",      2511L,          "seed",            "FAOSTAT_CBS",     "tonnes", 0,      "E"
  )
  raw_fac <- dplyr::mutate(
    raw,
    item_cbs = factor(.data$item_cbs),
    element = factor(.data$element),
    fao_flag = factor(.data$fao_flag)
  )

  key_cols <- c("polity_code", "year", "item_cbs", "item_cbs_code", "element")
  prim <- c("FAOSTAT_prod", "FAOSTAT_FBS_New", "FAOSTAT_FBS_Old")

  for (mode in c("priority", "precision")) {
    fast <- whep:::.select_best_source(
      raw,
      combine_mode = mode,
      include_uncertainty = TRUE
    )
    fb <- whep:::.cbs_select_best_fallback(
      data.table::as.data.table(raw),
      key_cols,
      prim,
      rebase = NULL,
      combine_mode = mode,
      include_uncertainty = TRUE
    )
    .cbs_sources_polity_compare(fast, fb, "polity_code")
  }

  # Factor-encoded strings produce identical values to character strings.
  fast_chr <- whep:::.select_best_source(raw, combine_mode = "priority")
  fast_fac <- whep:::.select_best_source(raw_fac, combine_mode = "priority")
  .cbs_sources_polity_compare(fast_fac, fast_chr, "polity_code")

  f_tbl <- tibble::as_tibble(fast_chr)
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      .data$item_cbs == "LowerClamp",
      .data$year == 900
    )$value,
    10
  )
  testthat::expect_identical(
    dplyr::filter(
      f_tbl,
      .data$item_cbs == "LowerClamp",
      .data$year == 900
    )$source,
    "FAOSTAT_FBS_Old_scaled"
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      .data$item_cbs == "UpperClamp",
      .data$year == 2005
    )$value,
    50
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, .data$item_cbs == "InfMed", .data$year == 2005)$value,
    7
  )
  testthat::expect_identical(
    dplyr::filter(f_tbl, .data$item_cbs == "InfMed", .data$year == 2005)$source,
    "FAOSTAT_FBS_Old"
  )

  # Single-source zero non-primary gets sd_log = 0 in precision mode.
  p_tbl <- tibble::as_tibble(whep:::.select_best_source(
    raw,
    combine_mode = "precision",
    include_uncertainty = TRUE
  ))
  seed_r <- dplyr::filter(p_tbl, .data$element == "seed")
  testthat::expect_equal(seed_r$value, 0)
  testthat::expect_equal(seed_r$value_sd_log, 0)
  sv_r <- dplyr::filter(p_tbl, .data$element == "stock_variation")
  testthat::expect_gt(sv_r$value, 0)
  testthat::expect_lt(sv_r$value, 10)

  # Non-primary-only input exercises nrow(src_agg) == 0L in fallback & absent fao_flag.
  nonprim <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs, ~item_cbs_code, ~element, ~source,         ~unit,    ~value,
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "import", "FAOSTAT_CBS",   "tonnes", 40,
    "ESP-1800-2025", 2015L, "Wheat",   2511L,          "import", "FAOSTAT_trade", "tonnes", 60
  )
  .cbs_sources_polity_compare(
    whep:::.select_best_source(nonprim),
    whep:::.cbs_select_best_fallback(
      data.table::as.data.table(nonprim),
      key_cols,
      prim,
      rebase = NULL
    ),
    "polity_code"
  )

  # Rebase non-NULL parity + rebased source SD normalization (FAOSTAT_FBS_New_rebased).
  reb_raw <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs,           ~item_cbs_code, ~element,          ~source,           ~unit,    ~value, ~fao_flag,
    "ESP-1800-2025", 2015L, "Nuts and products", 2551L,          "import",          "FAOSTAT_FBS_New", "tonnes", 100,    "A",
    "ESP-1800-2025", 2015L, "Nuts and products", 2551L,          "export",          "FAOSTAT_FBS_New", "tonnes", 20,     "A",
    "ESP-1800-2025", 2015L, "Nuts and products", 2551L,          "domestic_supply", "FAOSTAT_FBS_New", "tonnes", 180,    "A",
    "ESP-1800-2025", 2015L, "Nuts and products", 2551L,          "food",            "FAOSTAT_FBS_New", "tonnes", 180,    "A"
  )
  reb_fac <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2551L,
    element = "import",
    rebase_old_new = 0.5
  )
  rel_src <- c(FAOSTAT_FBS_New = 0.07)
  reb_fast <- whep:::.select_best_source(
    reb_raw,
    rebase = reb_fac,
    combine_mode = "priority",
    reliability = rel_src,
    include_uncertainty = TRUE
  )
  reb_fb <- whep:::.cbs_select_best_fallback(
    data.table::as.data.table(reb_raw),
    key_cols,
    prim,
    rebase = reb_fac,
    combine_mode = "priority",
    reliability = rel_src,
    include_uncertainty = TRUE
  )
  .cbs_sources_polity_compare(reb_fast, reb_fb, "polity_code")
  imp_reb <- tibble::as_tibble(reb_fast) |>
    dplyr::filter(.data$element == "import")
  testthat::expect_identical(imp_reb$source, "FAOSTAT_FBS_New_rebased")
  testthat::expect_equal(imp_reb$value, 50)
  testthat::expect_equal(imp_reb$value_sd_log, 0.07)
})

testthat::test_that(".collapse_cbs_observations, .cbs_source_rank, .extract_source_lookup, and .cbs_combine_sources handle edge cases", {
  # Missing source, partial area (drops area per whep#731), all-NA value dropped,
  # all-NA fao_flag vs disagreeing fao_flag, and 0-row input.
  coll_edge <- tibble::tribble(
    ~year, ~polity_code,    ~area,         ~item_cbs, ~item_cbs_code, ~element, ~value,   ~fao_flag,
    2015L, "ESP-1800-2025", "Spain",       "Wheat",   2511L,          "food",   100,      "A",
    2015L, "ESP-1800-2025", NA_character_, "Wheat",   2511L,          "food",   200,      "E",
    2015L, "ESP-1800-2025", "Spain",       "Barley",  2513L,          "food",   NA_real_, "A"
  )
  res_edge <- whep:::.collapse_cbs_observations(coll_edge)
  testthat::expect_false("area" %in% names(res_edge))
  testthat::expect_identical(nrow(res_edge), 1L)
  testthat::expect_equal(res_edge$value, 150)
  testthat::expect_true(is.na(res_edge$source))
  testthat::expect_true(is.na(res_edge$fao_flag))

  # All-NA fao_flag branch and missing fao_flag branch.
  all_na_flg <- dplyr::mutate(coll_edge[1:2, ], fao_flag = NA_character_)
  res_naf <- whep:::.collapse_cbs_observations(all_na_flg)
  testthat::expect_true(is.na(res_naf$fao_flag))
  res_nof <- whep:::.collapse_cbs_observations(
    dplyr::select(coll_edge[1:2, ], -"fao_flag")
  )
  testthat::expect_false("fao_flag" %in% names(res_nof))

  # 0-row collapse returns clean 0-row tibble.
  res_zero <- whep:::.collapse_cbs_observations(coll_edge[0L, ])
  testthat::expect_identical(nrow(res_zero), 0L)

  # .cbs_source_rank scalar pre-1961 vs post-1961 year & all rank tiers.
  srcs <- c(
    "historical_mitchell",
    "FAOSTAT_prod",
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_New_rebased",
    "FAOSTAT_FBS_Old_scaled",
    "FAOSTAT_FBS_Old_rebased",
    "FAOSTAT_FBS_Old",
    "FAOSTAT_CBS",
    "FAOSTAT_trade",
    "mean",
    "FAOSTAT_CBS,FAOSTAT_trade",
    "unknown_src"
  )
  testthat::expect_identical(
    whep:::.cbs_source_rank(srcs, 1950L),
    c(1L, 2L, 3L, 3L, 4L, 4L, 5L, 6L, 7L, 9L, 9L, 11L)
  )
  testthat::expect_identical(
    whep:::.cbs_source_rank(srcs, 2015L),
    c(8L, 2L, 3L, 3L, 4L, 4L, 5L, 6L, 7L, 9L, 9L, 11L)
  )

  # .extract_source_lookup without fao_flag and deduplication.
  dup_src <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~source,
    2015L, "ESP-1800-2025", 2511L,          "food",   "FAOSTAT_FBS_New",
    2015L, "ESP-1800-2025", 2511L,          "food",   "FAOSTAT_FBS_Old"
  )
  sl <- whep:::.extract_source_lookup(dup_src)
  testthat::expect_identical(nrow(sl), 1L)
  testthat::expect_identical(sl$source, "FAOSTAT_FBS_New")
  testthat::expect_false("fao_flag" %in% names(sl))

  # .cbs_combine_sources parks account-only elements in source_accounts attr,
  # excludes them from selected rows, keeps DT inputs immutable, and carries data_access.
  empty_dt <- data.table::data.table(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    unit = character(),
    value = numeric(),
    fao_flag = character()
  )
  fbs_dt <- data.table::data.table(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs = c("Wheat", "Wheat"),
    item_cbs_code = c(2511L, 2511L),
    element = c("food", "losses"),
    unit = c("tonnes", "tonnes"),
    value = c(200, 15),
    fao_flag = c("A", "E"),
    data_access = c("restricted", "restricted")
  )
  fbs_snap <- serialize(fbs_dt, NULL)
  inputs <- list(
    fbs_new = fbs_dt,
    fbs_old = data.table::copy(empty_dt),
    cbs_animals = data.table::copy(empty_dt),
    cbs_crops = data.table::copy(empty_dt),
    cbs_new = data.table::data.table(
      year = integer(),
      polity_code = character(),
      item_cbs = character(),
      item_cbs_code = integer(),
      element = character(),
      unit = character(),
      value = numeric()
    ),
    fao_trade = data.table::data.table(
      year = integer(),
      polity_code = character(),
      item_code_trade = integer(),
      element = character(),
      unit = character(),
      value = numeric()
    ),
    primary_cbs = data.table::copy(empty_dt),
    crop_residues = data.table::copy(empty_dt),
    trade_hist = data.table::copy(empty_dt),
    fbs_rebase = NULL
  )
  comb <- whep:::.cbs_combine_sources(inputs)
  testthat::expect_identical(serialize(fbs_dt, NULL), fbs_snap)
  testthat::expect_identical(comb$element, "food")
  accts <- attr(comb, "source_accounts")
  testthat::expect_true(is.data.frame(accts))
  testthat::expect_true("losses" %in% accts$element)
  testthat::expect_identical(whep::whep_data_access(comb), "restricted")
})

testthat::test_that("cbs_sources carries restricted provenance across all return paths and strips selfref", {
  # Helper: class-marked restricted tibble with no data_access column (works on 0-row too).
  mark_only <- function(df) {
    whep:::.mark_restricted_derived(df)
  }

  cbs_trade <- tibble::tribble(
    ~item_code_trade, ~item_cbs,
    100L,             "Molasses",
    826L,             "Tobacco"
  )
  items_tbl <- tibble::tribble(
    ~item_cbs,  ~item_cbs_code, ~comm_group,
    "Molasses", 2544L,          "Sweeteners",
    "Tobacco",  2659L,          "Stimulants"
  )

  # 1. .get_fiber_tobacco empty return (year <= 2013) preserves restricted access.
  cbs_new_pre <- mark_only(tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 826L,
    element = "production",
    unit = "TRUE",
    value = 10
  ))
  ft_empty <- whep:::.get_fiber_tobacco(cbs_new_pre, cbs_trade, items_tbl)
  testthat::expect_identical(nrow(ft_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(ft_empty), "restricted")

  # 2. .assemble_cbs_sources preserves class-only restricted provenance on both
  # non-empty and all-empty returns, and via trade_hist / traded_res / fiber_tobacco.
  fbs_r <- mark_only(tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat",
    item_cbs_code = 2511L,
    element = "food",
    unit = "tonnes",
    value = 100,
    fao_flag = "A"
  ))
  empty_pub <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    unit = character(),
    value = numeric(),
    fao_flag = character()
  )
  asm_r <- whep:::.assemble_cbs_sources(
    list(
      fbs_new = fbs_r,
      fbs_old = empty_pub,
      cbs_animals = empty_pub,
      cbs_crops = empty_pub,
      primary_cbs = empty_pub,
      crop_residues = empty_pub,
      trade_hist = empty_pub
    ),
    palm_kernels = empty_pub,
    traded_res = empty_pub,
    fiber_tobacco = empty_pub,
    items = whep::items_full
  )
  testthat::expect_identical(whep::whep_data_access(asm_r), "restricted")

  asm_empty_r <- whep:::.assemble_cbs_sources(
    list(
      fbs_new = NULL,
      fbs_old = NULL,
      cbs_animals = NULL,
      cbs_crops = NULL,
      primary_cbs = NULL,
      crop_residues = NULL,
      trade_hist = mark_only(empty_pub)
    ),
    palm_kernels = NULL,
    traded_res = NULL,
    fiber_tobacco = NULL,
    items = whep::items_full
  )
  testthat::expect_identical(nrow(asm_empty_r), 0L)
  testthat::expect_identical(whep::whep_data_access(asm_empty_r), "restricted")

  th_r <- whep:::.prepare_trade_hist_source(mark_only(empty_pub))
  testthat::expect_identical(whep::whep_data_access(th_r), "restricted")

  # 3. .select_best_source preserves restricted provenance on empty returns,
  # fallback path, and restricted rebase input.
  raw_r <- mark_only(tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2015L,
    item_cbs = "Wheat",
    item_cbs_code = 2511L,
    element = "losses",
    source = "FAOSTAT_FBS_New",
    unit = "tonnes",
    value = 10,
    fao_flag = "A"
  ))
  sel_empty <- whep:::.select_best_source(raw_r, exclude_elements = "losses")
  testthat::expect_identical(nrow(sel_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(sel_empty), "restricted")

  sel_fb <- whep:::.cbs_select_best_fallback(
    data.table::as.data.table(raw_r),
    c("polity_code", "year", "item_cbs", "item_cbs_code", "element"),
    c("FAOSTAT_prod", "FAOSTAT_FBS_New", "FAOSTAT_FBS_Old"),
    rebase = NULL
  )
  testthat::expect_identical(whep::whep_data_access(sel_fb), "restricted")

  raw_pub <- whep:::.strip_restricted_class(raw_r) |>
    dplyr::mutate(element = "import")
  reb_r <- whep:::.mark_restricted_derived(data.table::data.table(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "import",
    rebase_old_new = 0.5
  ))
  sel_reb <- whep:::.select_best_source(raw_pub, rebase = reb_r)
  testthat::expect_identical(whep::whep_data_access(sel_reb), "restricted")

  # 4. .cbs_combine_sources propagates restricted provenance from class-marked
  # inputs (even without data_access col) and from empty/rebase inputs onto
  # both result and source_accounts attribute.
  empty_dt <- data.table::as.data.table(empty_pub)
  base_inputs <- list(
    fbs_new = data.table::copy(empty_dt),
    fbs_old = data.table::copy(empty_dt),
    cbs_animals = data.table::copy(empty_dt),
    cbs_crops = data.table::copy(empty_dt),
    cbs_new = data.table::data.table(
      year = integer(),
      polity_code = character(),
      item_cbs = character(),
      item_cbs_code = integer(),
      element = character(),
      unit = character(),
      value = numeric()
    ),
    fao_trade = data.table::data.table(
      year = integer(),
      polity_code = character(),
      item_code_trade = integer(),
      element = character(),
      unit = character(),
      value = numeric()
    ),
    primary_cbs = data.table::copy(empty_dt),
    crop_residues = data.table::copy(empty_dt),
    trade_hist = data.table::copy(empty_dt),
    fbs_rebase = NULL
  )

  in_fbs_r <- base_inputs
  in_fbs_r$fbs_new <- fbs_r
  comb_fbs <- whep:::.cbs_combine_sources(in_fbs_r)
  testthat::expect_identical(whep::whep_data_access(comb_fbs), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(attr(comb_fbs, "source_accounts")),
    "restricted"
  )

  in_cbsnew_r <- base_inputs
  in_cbsnew_r$fbs_new <- whep:::.strip_restricted_class(fbs_r)
  in_cbsnew_r$cbs_new <- cbs_new_pre
  comb_cn <- whep:::.cbs_combine_sources(in_cbsnew_r)
  testthat::expect_identical(whep::whep_data_access(comb_cn), "restricted")

  in_reb_r <- base_inputs
  in_reb_r$fbs_new <- whep:::.strip_restricted_class(fbs_r)
  in_reb_r$fbs_rebase <- reb_r
  comb_reb <- whep:::.cbs_combine_sources(in_reb_r)
  testthat::expect_identical(whep::whep_data_access(comb_reb), "restricted")

  # .extract_source_lookup carries restricted provenance too.
  sl_r <- whep:::.extract_source_lookup(comb_fbs)
  testthat::expect_identical(whep::whep_data_access(sl_r), "restricted")

  # .collapse_cbs_observations with area column strips data.table selfref.
  coll_area <- whep:::.collapse_cbs_observations(tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    area = "Spain",
    item_cbs = "Wheat",
    item_cbs_code = 2511L,
    element = "food",
    source = "FAOSTAT_FBS_New",
    value = 100
  ))
  testthat::expect_null(attr(coll_area, ".internal.selfref", exact = TRUE))
})
