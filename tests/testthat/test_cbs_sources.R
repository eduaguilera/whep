# Tests for R/cbs_sources.R fast paths, parity with the multi-column fallback,
# and edge cases (empty inputs, duplicates, flags, overlap scaling, NA keys).

.cbs_sources_parity_compare <- function(actual, expected) {
  key_cols <- c("area_code", "year", "item_cbs", "item_cbs_code", "element")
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
    ~area,        ~area_code, ~year, ~item_cbs,  ~item_cbs_code, ~element,          ~source,            ~unit,    ~value,   ~fao_flag,
    "OldName",    1L,         2010L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "NewName",    1L,         2010L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 200,      "A",
    "OldName",    1L,         2011L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "NewName",    1L,         2011L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 200,      "A",
    "OldName",    1L,         2005L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 50,       "E",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "production",      "FAOSTAT_prod",     "tonnes", 30,       "A",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "production",      "FAOSTAT_prod",     "tonnes", 12,       "A",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "production",      "FAOSTAT_FBS_New",  "tonnes", 999,      "I",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "feed",            "FAOSTAT_CBS",      "tonnes", 10,       "E",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "feed",            "FAOSTAT_trade",    "tonnes", 20,       "I",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "seed",            "FAOSTAT_CBS",      "tonnes", 15,       "X",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "seed",            "FAOSTAT_trade",    "tonnes", 25,       "X",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "other_uses",      "FAOSTAT_FBS_New",  "tonnes", NA_real_, "A",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "other_uses",      "FAOSTAT_CBS",      "tonnes", NA_real_, "E",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "import",          "FAOSTAT_FBS_New",  "tonnes", -5,       "I",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "stock_variation", "FAOSTAT_FBS_New",  "tonnes", -12,      "I",
    "NewName",    1L,         2015L, "Wheat",    2511L,          "export",          "FAOSTAT_FBS_New",  "tonnes", Inf,      "I",
    "OtherArea",  2L,         2010L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "OtherArea",  2L,         2010L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 100,      "A",
    "OtherArea",  2L,         2011L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 100,      "E",
    "OtherArea",  2L,         2011L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 100,      "A",
    "OtherArea",  2L,         2005L, "Barley",   2513L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 40,       "E",
    "OtherArea",  2L,         2010L, "Maize",    2514L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 10,       "E",
    "OtherArea",  2L,         2010L, "Maize",    2514L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 25,       "A",
    "OtherArea",  2L,         2005L, "Maize",    2514L,          "food",            "FAOSTAT_FBS_Old",  "tonnes", 40,       "E",
    "CustomFlag", 3L,         2010L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_Old",  "tonnes", 10,       "Z_CUSTOM",
    "CustomFlag", 3L,         2010L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_New",  "tonnes", 20,       "Z_CUSTOM",
    "CustomFlag", 3L,         2011L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_Old",  "tonnes", Inf,      "Z_CUSTOM",
    "CustomFlag", 3L,         2011L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_New",  "tonnes", Inf,      "Z_CUSTOM",
    "CustomFlag", 3L,         2005L, "Custom",   9999L,          "custom_el",       "FAOSTAT_FBS_Old",  "tonnes", 5,        "Z_CUSTOM",
    NA_character_, 4L,        2015L, "Wheat",    2511L,          "food",            "FAOSTAT_FBS_New",  "tonnes", 10,       "A"
  )

  fast <- whep:::.select_best_source(raw)
  dt_filt <- data.table::as.data.table(raw)[!is.na(area)]
  key_cols <- c("area_code", "year", "item_cbs", "item_cbs_code", "element")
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
    dplyr::filter(f_tbl, area_code == 1L, year == 2005L)$value,
    100
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 1L, year == 2005L)$source,
    "FAOSTAT_FBS_Old_scaled"
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 1L, element == "production")$value,
    42
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 1L, element == "feed")$value,
    15
  )
  testthat::expect_true(is.na(
    dplyr::filter(f_tbl, area_code == 1L, element == "feed")$fao_flag
  ))
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 1L, element == "seed")$fao_flag,
    "X"
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 1L, element == "other_uses")$fao_flag,
    "E"
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 1L, element == "import")$value,
    0
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 1L, element == "stock_variation")$value,
    -12
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 1L, element == "export")$value,
    0
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      area_code == 2L,
      year == 2005L,
      item_cbs == "Barley"
    )$source,
    "FAOSTAT_FBS_Old"
  )
  testthat::expect_equal(
    dplyr::filter(
      f_tbl,
      area_code == 2L,
      year == 2005L,
      item_cbs == "Maize"
    )$value,
    40
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 3L, year == 2005L)$value,
    10
  )
  testthat::expect_equal(
    dplyr::filter(f_tbl, area_code == 3L, year == 2005L)$fao_flag,
    "Z_CUSTOM"
  )
})

testthat::test_that(".select_best_source handles empty inputs and exclude_elements", {
  empty <- data.table::data.table(
    area = character(),
    area_code = integer(),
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
      "area_code",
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
    ~area,   ~area_code, ~year, ~item_cbs, ~item_cbs_code, ~element, ~source,           ~unit,    ~value,
    "Spain", 203L,       2015L, "Wheat",   2511L,          "food",   "FAOSTAT_FBS_New", "tonnes", 100,
    "Spain", 203L,       2015L, "Wheat",   2511L,          "losses", "FAOSTAT_FBS_New", "tonnes", 5,
    "Spain", 203L,       2015L, "Wheat",   2511L,          "losses", "FAOSTAT_CBS",     "heads",  5
  )
  res_excl <- whep:::.select_best_source(
    mixed_excl,
    exclude_elements = c("losses", "residuals", "tourist")
  )
  testthat::expect_identical(nrow(res_excl), 1L)
  testthat::expect_identical(res_excl$element, "food")

  mixed_kept <- tibble::tribble(
    ~area,   ~area_code, ~year, ~item_cbs, ~item_cbs_code, ~element, ~source,           ~unit,    ~value,
    "Spain", 203L,       2015L, "Wheat",   2511L,          "food",   "FAOSTAT_FBS_New", "tonnes", 100,
    "Spain", 203L,       2015L, "Wheat",   2511L,          "food",   "FAOSTAT_CBS",     "heads",  100,
    "Spain", 203L,       2015L, "Wheat",   2511L,          "losses", "FAOSTAT_FBS_New", "tonnes", 5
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
    area_code = c(2L, 1L, 1L),
    area = c("Beta", "Zeta", "Alpha")
  )
  res_min <- whep:::.cbs_area_labels(minimal)
  testthat::expect_identical(res_min$area_code, c(1L, 2L))
  testthat::expect_identical(res_min$area, c("Alpha", "Beta"))

  # NA year sorts before finite years (matches setorderv na.last = FALSE)
  with_na_yr <- data.table::data.table(
    area_code = c(1L, 1L, 2L, 2L),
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
    area_code = integer(),
    year = integer(),
    area = character(),
    source = character()
  )
  res_empty <- whep:::.cbs_area_labels(empty)
  testthat::expect_identical(nrow(res_empty), 0L)
  testthat::expect_identical(names(res_empty), c("area_code", "area"))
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
    ~year, ~area,   ~area_code, ~item_code_trade, ~element, ~unit, ~value,
    2013L, "Spain", 203L,       100L,             "import", "t",   999,
    2015L, "Spain", 203L,       100L,             "import", "t",   40,
    2015L, "Spain", 203L,       100L,             "import", "t",   60,
    2015L, "Spain", 203L,       200L,             "import", "t",   500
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
    ~year, ~area,   ~area_code, ~item_cbs,    ~item_cbs_code, ~element,     ~unit,  ~value,
    2012L, "Spain", 203L,       "Tobacco",    826L,           "production", "TRUE", 500,
    2015L, "Spain", 203L,       "Tobacco",    826L,           "production", "TRUE", 80,
    2015L, "Spain", 203L,       "Cigarettes", 828L,           "production", "TRUE", 50,
    2015L, "Spain", 203L,       "Cigarettes", 828L,           "import",     "TRUE", 12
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
