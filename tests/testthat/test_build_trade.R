# Helper fixtures --------------------------------------------------------------

.fake_bilateral_trade <- function() {
  data.table::data.table(
    `Reporter Country Code` = c(2L, 9L, 2L),
    `Partner Country Code` = c(9L, 2L, 9L),
    `Item Code` = c(15L, 15L, 15L),
    Element = c("Import Quantity", "Export Quantity", "Import Quantity"),
    Year = c(2020L, 2020L, 2021L),
    Unit = c("tonnes", "tonnes", "tonnes"),
    Value = c(100, 200, 150)
  )
}

# Unit tests -------------------------------------------------------------------

testthat::test_that("build_detailed_trade works with raw_trade input", {
  result <- build_detailed_trade(raw_trade = .fake_bilateral_trade())

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_named(
    result,
    c(
      "year",
      "area_code",
      "polity_area_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "area_code_partner",
      "partner_polity_code",
      "partner_polity_name",
      "partner_polity_has_geometry",
      "partner_polity_area_code",
      "element",
      "item_cbs",
      "item_cbs_code",
      "unit",
      "value",
      "country_share",
      "method_unbacked_quantity",
      "method_head_units",
      "method_time_coverage"
    )
  )

  # Wheat (trade code 15) maps to CBS code 2511
  testthat::expect_true(all(result$item_cbs_code == 2511))

  # AFG (code 2) and ARG (code 9) both map to themselves as polities
  testthat::expect_true(all(result$area_code %in% c(2, 9)))
  testthat::expect_true(all(result$area_code_partner %in% c(2, 9)))

  # No self-trade
  testthat::expect_true(all(result$area_code != result$area_code_partner))

  # Country shares sum to 1 within each group (only one partner each)
  testthat::expect_true(all(result$country_share == 1))
})

testthat::test_that("build_detailed_trade returns an integer year", {
  # The FAOSTAT pin stores `Year` as a double; the documented contract, and
  # the `bilateral_trade` pin built from this output, are integer.
  raw <- .fake_bilateral_trade()
  raw[, Year := as.double(Year)]

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_type(result$year, "integer")
  testthat::expect_setequal(result$year, c(2020L, 2021L))
})

testthat::test_that("build_detailed_trade computes correct shares", {
  # Two partners exporting to the same reporter
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 7L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(300, 700)
  )

  result <- build_detailed_trade(raw_trade = raw)

  imports <- result |>
    dplyr::filter(element == "import", year == 2020) |>
    dplyr::arrange(area_code_partner)

  # AGO (code 7) -> polity area_code 7, ARG (code 9) -> polity area_code 9
  testthat::expect_equal(imports$value, c(700, 300))
  testthat::expect_equal(imports$country_share, c(0.7, 0.3))
})

testthat::test_that("self-trade rows are removed", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(2L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(500, 300)
  )

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_true(all(result$area_code != result$area_code_partner))
})

testthat::test_that("multiple trade items mapping to same CBS item are summed", {
  # Trade codes 15 (Wheat) and 16 (Flour, wheat) both map to
  # "Wheat and products" (CBS code 2511)
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 16L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 50)
  )

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$value, 150)
  testthat::expect_equal(result$item_cbs_code, 2511)
})

testthat::test_that("unmapped trade items warn and are dropped", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 99999L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 200)
  )

  testthat::expect_warning(
    result <- build_detailed_trade(raw_trade = raw),
    "not found in CBS mapping"
  )

  # Only the mapped item (code 15) survives
  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$item_cbs_code, 2511)
})

testthat::test_that("unmapped item names warn and are dropped", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 9L),
    Item = c("Wheat", "Nonexistent Item XYZ"),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 200)
  )

  # Name-only input also triggers the brittle name-join fallback warning.
  testthat::expect_warning(
    testthat::expect_warning(
      result <- build_detailed_trade(raw_trade = raw),
      "by name"
    ),
    "not found in CBS mapping"
  )

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$item_cbs, "Wheat and products")
})

testthat::test_that("unmapped reporter codes warn and are dropped", {
  # Code 4444 is intentionally absent from WHEP area mappings.
  raw <- data.table::data.table(
    `Reporter Country Code` = c(4444L, 2L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 200)
  )

  testthat::expect_warning(
    result <- build_detailed_trade(raw_trade = raw),
    "Reporter.*not mapped to a polity"
  )

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$area_code, 2)
})

testthat::test_that("unmapped partner codes warn and are dropped", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(4444L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 200)
  )

  testthat::expect_warning(
    result <- build_detailed_trade(raw_trade = raw),
    "Partner.*not mapped to a polity"
  )

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$area_code_partner, 9)
})

testthat::test_that("non-quantity units are excluded", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Value"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "1000 US$"),
    Value = c(100, 5000)
  )

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$unit, "tonnes")
})

testthat::test_that("Head unit is standardised to heads", {
  # Item code 1171 (Animals live nes) maps to CBS and uses heads
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L),
    `Partner Country Code` = c(9L),
    `Item Code` = c(1171L),
    Element = c("Import Quantity"),
    Year = c(2020L),
    Unit = c("Head"),
    Value = c(50)
  )

  result <- build_detailed_trade(raw_trade = raw)

  if (nrow(result) > 0) {
    testthat::expect_equal(result$unit, "heads")
  }
})

testthat::test_that("short element names Import/Export are standardised", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import", "Export"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 200)
  )

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_setequal(result$element, c("import", "export"))
})

testthat::test_that("unfolded areas keep distinct reporting codes in trade", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(238L, 62L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 50)
  )

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_setequal(result$area_code, c(62L, 238L))
  testthat::expect_equal(sum(result$value), 150)
})

testthat::test_that("polity self-trade is removed after aggregation", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(238L),
    `Partner Country Code` = c(238L),
    `Item Code` = c(15L),
    Element = c("Import Quantity"),
    Year = c(2020L),
    Unit = c("tonnes"),
    Value = c(100)
  )

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_equal(nrow(result), 0)
})

testthat::test_that("former RoW member bilateral trade stays on own codes", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(5L),
    `Partner Country Code` = c(6L),
    `Item Code` = c(15L),
    Element = c("Import Quantity"),
    Year = c(2020L),
    Unit = c("tonnes"),
    Value = c(100)
  )

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_equal(result$area_code, 5L)
  testthat::expect_equal(result$area_code_partner, 6L)
  testthat::expect_equal(result$value, 100)
})

testthat::test_that("genuine self-trade within an aggregate is still removed", {
  # A flow from American Samoa (5) to itself is real self-trade and must be
  # dropped even though 5 collapses to the Rest of World aggregate (999).
  raw <- data.table::data.table(
    `Reporter Country Code` = c(5L),
    `Partner Country Code` = c(5L),
    `Item Code` = c(15L),
    Element = c("Import Quantity"),
    Year = c(2020L),
    Unit = c("tonnes"),
    Value = c(100)
  )

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_equal(nrow(result), 0)
})

testthat::test_that("zero-value rows are dropped", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 7L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 0)
  )

  result <- build_detailed_trade(raw_trade = raw)

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_true(all(result$value > 0))
})

testthat::test_that("item name column maps through cbs_trade_codes names", {
  # When raw data has an "Item" column instead of "Item Code"
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L),
    `Partner Country Code` = c(9L),
    Item = c("Wheat"),
    Element = c("Import Quantity"),
    Year = c(2020L),
    Unit = c("tonnes"),
    Value = c(100)
  )

  # The name-join path is a brittle fallback used only without item codes, so
  # it now warns (relates to #170).
  testthat::expect_warning(
    result <- build_detailed_trade(raw_trade = raw),
    "by name"
  )

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$item_cbs_code, 2511)
  testthat::expect_equal(result$item_cbs, "Wheat and products")
})

testthat::test_that("NA values in input are handled gracefully", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2021L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, NA)
  )

  result <- build_detailed_trade(raw_trade = raw)

  # NA value row should still produce a result (sum with na.rm = TRUE)
  testthat::expect_true(nrow(result) >= 1)
  testthat::expect_equal(
    result |> dplyr::filter(year == 2020) |> dplyr::pull(value),
    100
  )
})

# extend_time tests ------------------------------------------------------------

testthat::test_that("extend_time fills country shares with CBS years", {
  # DTM has data for 2019 only
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 7L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2019L, 2019L),
    Unit = c("tonnes", "tonnes"),
    Value = c(600, 400)
  )

  # CBS has import for 2019 and 2020 — so 2020 should be extended
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2019L, 2, 2511, 1000, NA,
    2020L, 2, 2511, 1200, NA
  )

  result <- build_detailed_trade(
    raw_trade = raw,
    cbs = cbs,
    extend_time = TRUE
  )

  # Should have rows for both 2019 and 2020
  testthat::expect_true(all(c(2019L, 2020L) %in% result$year))

  # Shares should be preserved (0.6 and 0.4) in extended year
  extended <- result |>
    dplyr::filter(year == 2020) |>
    dplyr::arrange(area_code_partner)

  testthat::expect_equal(extended$country_share, c(0.4, 0.6))
})

testthat::test_that("extend_time min_share drops small partners", {
  # Partner ARG has a tiny share (1 / 1001 ≈ 0.001)
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(7L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2019L, 2019L),
    Unit = c("tonnes", "tonnes"),
    Value = c(1000, 1)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2019L, 2, 2511, 1001, NA,
    2020L, 2, 2511, 1200, NA
  )

  # min_share = 0.01 should drop the partner with share ~0.001
  result <- build_detailed_trade(
    raw_trade = raw,
    cbs = cbs,
    min_share = 0.01,
    extend_time = TRUE
  )

  # Only AGO (area_code 7) should survive, ARG (area_code 9) is too small
  testthat::expect_true(all(result$area_code_partner == 7))
})

testthat::test_that("extend_time interpolates shares between known years", {
  # DTM has data for 2018 and 2020, CBS fills in 2019
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L, 2L, 2L),
    `Partner Country Code` = c(9L, 7L, 9L, 7L),
    `Item Code` = c(15L, 15L, 15L, 15L),
    Element = rep("Import Quantity", 4),
    Year = c(2018L, 2018L, 2020L, 2020L),
    Unit = rep("tonnes", 4),
    Value = c(400, 600, 600, 400)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2018L, 2, 2511, 1000, NA,
    2019L, 2, 2511, 1000, NA,
    2020L, 2, 2511, 1000, NA
  )

  result <- build_detailed_trade(
    raw_trade = raw,
    cbs = cbs,
    extend_time = TRUE
  )

  # 2019 shares should be interpolated: midpoint of (0.4, 0.6) and (0.6, 0.4)
  mid <- result |>
    dplyr::filter(year == 2019) |>
    dplyr::arrange(area_code_partner)

  testthat::expect_equal(mid$country_share, c(0.5, 0.5), tolerance = 1e-6)
})

testthat::test_that("extend_time accepts long-format CBS", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L),
    `Partner Country Code` = c(9L),
    `Item Code` = c(15L),
    Element = c("Import Quantity"),
    Year = c(2019L),
    Unit = c("tonnes"),
    Value = c(100)
  )

  cbs_long <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2019L, 2, 2511, "import", 1000,
    2020L, 2, 2511, "import", 1200
  )

  result <- build_detailed_trade(
    raw_trade = raw,
    cbs = cbs_long,
    extend_time = TRUE
  )

  testthat::expect_true(all(c(2019L, 2020L) %in% result$year))
})

testthat::test_that("extend_time produces no duplicate year+group rows", {
  # CBS has extra years (2017, 2021) not in DTM (2018-2020).
  # Before fix, the CBS merge created NA-keyed rows that duplicated
  # after tidyr::complete.
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L, 2L, 2L, 2L, 2L),
    `Partner Country Code` = c(9L, 7L, 9L, 7L, 9L, 7L),
    `Item Code` = rep(15L, 6),
    Element = rep("Import Quantity", 6),
    Year = c(2018L, 2018L, 2019L, 2019L, 2020L, 2020L),
    Unit = rep("tonnes", 6),
    Value = c(600, 400, 500, 500, 400, 600)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2017L, 2, 2511, 800, NA,
    2018L, 2, 2511, 1000, NA,
    2019L, 2, 2511, 1000, NA,
    2020L, 2, 2511, 1000, NA,
    2021L, 2, 2511, 1200, NA
  )

  result <- build_detailed_trade(
    raw_trade = raw,
    cbs = cbs,
    extend_time = TRUE
  )

  # No duplicate rows per year+group
  dupes <- result |>
    dplyr::count(year, area_code, area_code_partner, element, item_cbs_code) |>
    dplyr::filter(n > 1)
  testthat::expect_equal(nrow(dupes), 0)

  # Should cover the full CBS year range
  testthat::expect_true(all(2017:2021 %in% result$year))
})

testthat::test_that("extend_time errors on invalid CBS format", {
  raw <- .fake_bilateral_trade()

  bad_cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~production,
    2020L, 2, 2511, 1000
  )

  testthat::expect_error(
    build_detailed_trade(
      raw_trade = raw,
      cbs = bad_cbs,
      extend_time = TRUE
    ),
    "import.*export.*element"
  )
})

# CBS coverage granularity (#232) ----------------------------------------------

testthat::test_that(".extract_cbs_years_for_dtm returns reported years", {
  wide <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2019L, 2, 2511, 1000, NA,
    2020L, 2, 2511, NA, 500,
    2021L, 2, 2511, NA, NA
  )

  # 2021 reports neither flow, so it is not a CBS trade year.
  testthat::expect_equal(
    whep:::.extract_cbs_years_for_dtm(wide),
    c(2019L, 2020L)
  )

  long <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2019L, 2, 2511, "import", 1000,
    2020L, 2, 2511, "production", 700
  )

  # Only import/export rows count, so 2020 (production only) drops out.
  testthat::expect_equal(
    whep:::.extract_cbs_years_for_dtm(long),
    2019L
  )
})

testthat::test_that(".extract_cbs_years_for_dtm tolerates one flow only", {
  import_only <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import,
    1961L, 2, 2511, 1,
    1962L, 2, 2511, NA
  )

  testthat::expect_equal(
    whep:::.extract_cbs_years_for_dtm(import_only),
    1961L
  )
})

# Two reporters observed in 2019; CBS reports reporter 2 in 2019 and 2020 but
# reporter 7 only in 2019, so 2020 is a CBS year reporter 7 is not covered in.
.coverage_raw_trade <- function() {
  data.table::data.table(
    `Reporter Country Code` = c(2L, 7L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2019L, 2019L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 100)
  )
}

.coverage_cbs <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2019L, 2, 2511, 1000, NA,
    2020L, 2, 2511, 1200, NA,
    2019L, 7, 2511, 800, NA
  )
}

testthat::test_that("extend_time scopes shares to CBS-reported cells", {
  result <- build_detailed_trade(
    raw_trade = .coverage_raw_trade(),
    cbs = .coverage_cbs(),
    extend_time = TRUE
  )

  # Reporter 7 has no CBS import in 2020, so no 2020 share is invented.
  testthat::expect_equal(
    nrow(dplyr::filter(result, year == 2020, area_code == 7)),
    0L
  )
  # Reporter 2 is reported in 2020 and is still extended into it.
  covered <- dplyr::filter(result, year == 2020, area_code == 2)
  testthat::expect_equal(covered$country_share, 1)
  # Observed 2019 rows are kept for both reporters.
  testthat::expect_setequal(
    dplyr::filter(result, year == 2019)$area_code,
    c(2, 7)
  )
  testthat::expect_equal(unique(result$method_time_coverage), "cbs_cells")
})

testthat::test_that("extend_time 'cbs_years' keeps the uniform extension", {
  # The historical behaviour: the CBS year axis alone drives the extension,
  # so reporter 7 also gets a 2020 share CBS never reports.
  result <- build_detailed_trade(
    raw_trade = .coverage_raw_trade(),
    cbs = .coverage_cbs(),
    extend_time = TRUE,
    method_time_coverage = "cbs_years"
  )

  uncovered <- dplyr::filter(result, year == 2020, area_code == 7)
  testthat::expect_equal(nrow(uncovered), 1L)
  testthat::expect_equal(uncovered$country_share, 1)
  testthat::expect_equal(unique(result$method_time_coverage), "cbs_years")
})

testthat::test_that("the two coverage methods agree on every kept share", {
  cells <- build_detailed_trade(
    raw_trade = .coverage_raw_trade(),
    cbs = .coverage_cbs(),
    extend_time = TRUE
  )
  years <- build_detailed_trade(
    raw_trade = .coverage_raw_trade(),
    cbs = .coverage_cbs(),
    extend_time = TRUE,
    method_time_coverage = "cbs_years"
  )
  keys <- c("year", "area_code", "area_code_partner", "element")

  both <- dplyr::inner_join(cells, years, by = keys, suffix = c("_c", "_y"))
  # Scoping only removes rows; it never changes a surviving share.
  testthat::expect_equal(nrow(both), nrow(cells))
  testthat::expect_equal(both$country_share_c, both$country_share_y)
  testthat::expect_lt(nrow(cells), nrow(years))
})

testthat::test_that("coverage is checked per element, not per area", {
  # CBS reports reporter 2's import in 2020 but not its export, so the
  # export flow is not extended into 2020 while the import flow is.
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Export Quantity"),
    Year = c(2019L, 2019L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 50)
  )
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2019L, 2, 2511, 1000, 400,
    2020L, 2, 2511, 1200, NA
  )

  result <- build_detailed_trade(raw_trade = raw, cbs = cbs, extend_time = TRUE)

  testthat::expect_equal(
    dplyr::filter(result, year == 2020)$element,
    "import"
  )
})

testthat::test_that("coverage is checked per item, not per area", {
  # CBS reports reporter 2 in 2020, but for another item only.
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2019L, 2, 2511, 1000, NA,
    2020L, 2, 2513, 1200, NA
  )

  result <- build_detailed_trade(
    raw_trade = .coverage_raw_trade()[1],
    cbs = cbs,
    extend_time = TRUE
  )

  testthat::expect_false(2020L %in% result$year)
})

testthat::test_that("a zero CBS flow does not count as coverage", {
  cbs <- .coverage_cbs() |>
    dplyr::mutate(import = dplyr::if_else(year == 2020, 0, import))

  result <- build_detailed_trade(
    raw_trade = .coverage_raw_trade(),
    cbs = cbs,
    extend_time = TRUE
  )

  testthat::expect_false(2020L %in% result$year)
})

testthat::test_that("an observed trade row is kept outside CBS coverage", {
  # CBS reports nothing for reporter 7; its observed 2019 flow is data, not
  # an extension, and survives the scoping.
  cbs <- dplyr::filter(.coverage_cbs(), area_code == 2)

  result <- build_detailed_trade(
    raw_trade = .coverage_raw_trade(),
    cbs = cbs,
    extend_time = TRUE
  )

  kept <- dplyr::filter(result, area_code == 7)
  testthat::expect_equal(kept$year, 2019L)
})

testthat::test_that("coverage is read from long-format CBS too", {
  cbs_long <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2019L, 2, 2511, "import", 1000,
    2020L, 2, 2511, "import", 1200,
    2019L, 7, 2511, "import", 800,
    2020L, 7, 2511, "production", 500
  )

  result <- build_detailed_trade(
    raw_trade = .coverage_raw_trade(),
    cbs = cbs_long,
    extend_time = TRUE
  )

  testthat::expect_equal(
    dplyr::filter(result, year == 2020)$area_code,
    2
  )
})

testthat::test_that(".extract_cbs_cells_for_dtm returns reported cells", {
  wide <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2019L, 2, 2511, 1000, NA,
    2020L, 2, 2511, 0, 500,
    2021L, 2, 2511, NA, NA
  )

  cells <- whep:::.extract_cbs_cells_for_dtm(wide)

  testthat::expect_equal(
    dplyr::arrange(tibble::as_tibble(data.table::setDF(cells)), year),
    tibble::tribble(
      ~year, ~area_code, ~item_cbs_code, ~element,
      2019L, 2L, 2511L, "import",
      2020L, 2L, 2511L, "export"
    )
  )
})

testthat::test_that("CBS coverage is keyed on the polity bucket", {
  # The trade side is aggregated onto polity_area_code, so a CBS row whose
  # provenance area_code folds into another bucket (Sudan 276 into 206) must
  # cover that bucket, not its own provenance code.
  cbs <- tibble::tribble(
    ~year, ~area_code, ~polity_area_code, ~item_cbs_code, ~import, ~export,
    2020L, 276L, 206L, 2511, 1000, 0
  )

  cells <- whep:::.extract_cbs_cells_for_dtm(cbs)

  testthat::expect_equal(cells$area_code, 206L)
  testthat::expect_equal(cells$element, "import")
})

testthat::test_that("build_detailed_trade rejects an unknown coverage method", {
  testthat::expect_error(
    build_detailed_trade(
      raw_trade = .coverage_raw_trade(),
      cbs = .coverage_cbs(),
      extend_time = TRUE,
      method_time_coverage = "everything"
    ),
    class = "rlang_error"
  )
})

# Integration tests ------------------------------------------------------------

testthat::test_that("build_detailed_trade example returns expected structure", {
  result <- build_detailed_trade(example = TRUE)

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_named(
    result,
    c(
      "year",
      "area_code",
      "polity_area_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "area_code_partner",
      "partner_polity_code",
      "partner_polity_name",
      "partner_polity_has_geometry",
      "partner_polity_area_code",
      "element",
      "item_cbs",
      "item_cbs_code",
      "unit",
      "value",
      "country_share",
      "method_unbacked_quantity",
      "method_head_units",
      "method_time_coverage"
    )
  )
  testthat::expect_equal(nrow(result), 10)
  testthat::expect_type(result$year, "integer")
  testthat::expect_false(anyNA(result$item_cbs))
})

testthat::test_that("build_detailed_trade example has valid content", {
  result <- build_detailed_trade(example = TRUE)

  testthat::expect_true(all(result$element %in% c("import", "export")))
  testthat::expect_true(all(result$unit == "tonnes"))
  testthat::expect_true(all(result$value > 0))
  testthat::expect_true(all(
    result$country_share > 0 & result$country_share <= 1
  ))
  testthat::expect_true(all(
    result$area_code != result$area_code_partner
  ))
})

# tonnes that are not masses (whep#1023) --------------------------------------

.fake_unbacked_trade <- function() {
  # Trade item 1293 is FAOSTAT's "Crude organic material n.e.c.". Its
  # Detailed Trade Matrix tonnage is not a mass: FAOSTAT's aggregate domain
  # publishes no country-level quantity for it, and Colombia's 2004 export to
  # the United States is booked as 2,579,549,000 tonnes at USD 0.227/tonne.
  data.table::data.table(
    `Reporter Country Code` = c(2L, 44L),
    `Partner Country Code` = c(9L, 231L),
    `Item Code` = c(15L, 1293L),
    Element = c("Export Quantity", "Export Quantity"),
    Year = c(2004L, 2004L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 2579549000)
  )
}

testthat::test_that(".unbacked_mass_trade_items maps to CBS item 5001", {
  # The item list is a measurement (see the helper's comment); the CBS side
  # is derived from the shipped crosswalks, so guard the derivation.
  testthat::expect_equal(.unbacked_mass_trade_items(), 1293L)
  testthat::expect_equal(.unbacked_mass_cbs_items(), 5001)
  testthat::expect_true(
    "Crude materials" %in% .unbacked_mass_trade_names(1293L)
  )
})

testthat::test_that("build_detailed_trade drops unbacked tonnage by default", {
  testthat::expect_warning(
    result <- build_detailed_trade(raw_trade = .fake_unbacked_trade()),
    class = "whep_unbacked_mass_quantity"
  )

  testthat::expect_false(5001 %in% result$item_cbs_code)
  testthat::expect_equal(result$item_cbs_code, 2511)
  testthat::expect_equal(sum(result$value), 100)
  testthat::expect_true(all(result$method_unbacked_quantity == "drop"))
})

testthat::test_that("build_detailed_trade 'keep' carries unbacked tonnage", {
  # Asserted on the screen itself, because item 1293 never reaches the
  # output of `build_detailed_trade()` under any method: its CBS name
  # "Other" has no row in `whep::items_full`, so `.map_dtm_to_cbs_items()`
  # already loses it on the `items_bridge` merge. That is a separate,
  # unreported drop, and the screen must not be confused with it.
  dt <- .read_and_clean_dtm(.fake_unbacked_trade())

  testthat::expect_warning(
    kept <- .screen_unbacked_quantities(dt, "keep"),
    class = "whep_unbacked_mass_quantity"
  )
  testthat::expect_equal(nrow(kept), 2)
  testthat::expect_equal(max(kept$value), 2579549000)

  testthat::expect_warning(
    testthat::expect_warning(
      result <- build_detailed_trade(
        raw_trade = .fake_unbacked_trade(),
        method_unbacked_quantity = "keep"
      ),
      class = "whep_unbacked_mass_quantity"
    ),
    class = "whep_item_cbs_code_missing"
  )
  testthat::expect_true(all(result$method_unbacked_quantity == "keep"))
})

testthat::test_that("a CBS name with no item_cbs_code is warned, not silent", {
  # Found while tracing whep#1023: `whep::items_full` has no "Other" row, so
  # every item 1293 row left this producer with no message at all.
  raw <- .fake_unbacked_trade()

  testthat::expect_warning(
    testthat::expect_warning(
      build_detailed_trade(raw_trade = raw, method_unbacked_quantity = "keep"),
      class = "whep_unbacked_mass_quantity"
    ),
    class = "whep_item_cbs_code_missing"
  )
  testthat::expect_warning(
    testthat::expect_warning(
      build_detailed_trade(raw_trade = raw, method_unbacked_quantity = "keep"),
      class = "whep_unbacked_mass_quantity"
    ),
    "Other"
  )
})

testthat::test_that("the screen removes exactly the unbacked mass rows", {
  dt <- .read_and_clean_dtm(.fake_unbacked_trade())

  testthat::expect_warning(
    dropped <- .screen_unbacked_quantities(dt, "drop"),
    class = "whep_unbacked_mass_quantity"
  )
  testthat::expect_equal(nrow(dropped), 1)
  testthat::expect_equal(dropped$item_code_trade, 15)
  testthat::expect_equal(dropped$value, 100)
})

testthat::test_that("build_detailed_trade 'abort' refuses unbacked tonnage", {
  testthat::expect_error(
    build_detailed_trade(
      raw_trade = .fake_unbacked_trade(),
      method_unbacked_quantity = "abort"
    ),
    class = "whep_unbacked_mass_quantity"
  )
})

testthat::test_that("build_detailed_trade rejects an unknown method", {
  testthat::expect_error(
    build_detailed_trade(
      raw_trade = .fake_unbacked_trade(),
      method_unbacked_quantity = "rescale"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("the screen leaves a clean pin untouched", {
  result <- testthat::expect_no_warning(
    build_detailed_trade(raw_trade = .fake_bilateral_trade())
  )
  testthat::expect_equal(nrow(result), 3)
})

testthat::test_that("the screen also works on the name-keyed path", {
  # `.map_dtm_to_cbs_items()` falls back to joining on the item *name* when
  # no item code column is present; the screen must follow it there.
  raw <- .fake_unbacked_trade()
  raw[, `Item Code` := NULL]
  raw[, item := c("Wheat", "Crude materials")]
  dt <- .read_and_clean_dtm(raw)

  testthat::expect_warning(
    dropped <- .screen_unbacked_quantities(dt, "drop"),
    class = "whep_unbacked_mass_quantity"
  )
  testthat::expect_equal(dropped$item, "Wheat")
})

testthat::test_that("head-count rows are not screened as mass", {
  # The screen is scoped to `tonnes`: a head count for the same item is a
  # different quantity and is not what whep#1023 is about.
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 44L),
    `Partner Country Code` = c(9L, 231L),
    `Item Code` = c(15L, 1293L),
    Element = c("Export Quantity", "Export Quantity"),
    Year = c(2004L, 2004L),
    Unit = c("tonnes", "Head"),
    Value = c(100, 1e9)
  )
  dt <- .read_and_clean_dtm(raw)

  result <- testthat::expect_no_warning(
    .screen_unbacked_quantities(dt, "drop")
  )
  testthat::expect_setequal(result$unit, c("tonnes", "heads"))
  testthat::expect_equal(max(result$value), 1e9)
})

# whep#1092: FAOSTAT denominates live poultry, rabbit and rodent trade in
# `1000 Head`, a label the unit filter never covered, so every one of those
# rows left without a word -- 89,073 rows and 76,141,882 thousand head on the
# `faostat-trade-bilateral` pin `20260407T095142Z-b3f81`.
.fake_thousand_head_trade <- function() {
  data.table::data.table(
    `Reporter Country Code` = c(2L, 2L, 2L, 2L),
    `Partner Country Code` = c(9L, 9L, 9L, 9L),
    `Item Code` = c(15L, 866L, 1057L, 1181L),
    Element = rep("Export Quantity", 4),
    Year = rep(2010L, 4),
    Unit = c("tonnes", "Head", "1000 Head", "No"),
    Value = c(100, 50, 7, 3)
  )
}

testthat::test_that("'1000 Head' trade is rescaled onto heads", {
  testthat::expect_warning(
    dt <- .read_and_clean_dtm(.fake_thousand_head_trade()),
    class = "whep_unhandled_trade_unit"
  )

  testthat::expect_setequal(dt$unit, c("tonnes", "heads"))
  # 7 thousand head becomes 7,000 head; the `Head` row is untouched.
  testthat::expect_equal(sort(dt$value[dt$unit == "heads"]), c(50, 7000))
  testthat::expect_equal(dt$value[dt$unit == "tonnes"], 100)
})

testthat::test_that("'drop' keeps the historical head-unit filter", {
  testthat::expect_warning(
    dt <- .read_and_clean_dtm(
      .fake_thousand_head_trade(),
      method_head_units = "drop"
    ),
    class = "whep_unhandled_trade_unit"
  )

  testthat::expect_equal(nrow(dt), 2)
  testthat::expect_equal(dt$value[dt$unit == "heads"], 50)
})

testthat::test_that("'abort' refuses an unconvertible trade unit", {
  testthat::expect_error(
    build_detailed_trade(
      raw_trade = .fake_thousand_head_trade(),
      method_head_units = "abort"
    ),
    class = "whep_unhandled_trade_unit"
  )
})

testthat::test_that("an unrecognised trade unit is never dropped silently", {
  # The `No` row (bees or beehives -- FAOSTAT does not say which) has no
  # quantity this package can express, so it goes; it must not go quietly.
  testthat::expect_warning(
    .read_and_clean_dtm(.fake_thousand_head_trade()),
    "No"
  )
})

testthat::test_that("a monetary unit is dropped without a warning", {
  # Value rows are removed on purpose and must not be reported as an
  # unrecognised quantity, or every real pin read raises a false alarm.
  raw <- data.table::rbindlist(list(
    .fake_thousand_head_trade()[Unit != "No"],
    data.table::data.table(
      `Reporter Country Code` = 2L,
      `Partner Country Code` = 9L,
      `Item Code` = 15L,
      Element = "Export Value",
      Year = 2010L,
      Unit = "1000 US$",
      Value = 42
    )
  ))

  dt <- testthat::expect_no_warning(.read_and_clean_dtm(raw))
  testthat::expect_setequal(dt$unit, c("tonnes", "heads"))
})

testthat::test_that("build_detailed_trade records method_head_units", {
  testthat::expect_warning(
    result <- build_detailed_trade(raw_trade = .fake_thousand_head_trade()),
    class = "whep_unhandled_trade_unit"
  )

  testthat::expect_true(all(result$method_head_units == "convert"))
  # Trade item 1057 (Chickens) maps to CBS item 1053 (Chickens, broilers).
  chickens <- result[result$item_cbs_code == 1053, ]
  testthat::expect_equal(chickens$unit, "heads")
  testthat::expect_equal(chickens$value, 7000)
})

testthat::test_that("build_detailed_trade rejects an unknown head method", {
  testthat::expect_error(
    build_detailed_trade(
      raw_trade = .fake_bilateral_trade(),
      method_head_units = "rescale"
    ),
    class = "rlang_error"
  )
})

# Edge-case and non-mutation regression tests ----------------------------------

testthat::test_that("build_detailed_trade does not mutate caller raw_trade", {
  raw <- .fake_bilateral_trade()
  orig_names <- names(raw)
  orig_elements <- raw$Element

  build_detailed_trade(raw_trade = raw)

  testthat::expect_identical(names(raw), orig_names)
  testthat::expect_identical(raw$Element, orig_elements)
})

testthat::test_that("element standardisation handles custom, NA, empty values", {
  testthat::expect_identical(
    whep:::.standardise_trade_element(character(0)),
    character(0)
  )
  testthat::expect_identical(
    whep:::.standardise_trade_element(
      c(
        "Import Quantity",
        "Import",
        "Export Quantity",
        "Export",
        "Re-Export",
        "RE-EXPORT",
        NA_character_
      )
    ),
    c(
      "import",
      "import",
      "export",
      "export",
      "re-export",
      "re-export",
      NA_character_
    )
  )
})

testthat::test_that("self-trade with unhandled unit and NA codes are dropped", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L, NA_integer_, 2L),
    `Partner Country Code` = c(2L, 9L, 9L, NA_integer_),
    `Item Code` = c(1181L, 15L, 15L, 15L),
    Element = rep("Import Quantity", 4),
    Year = rep(2020L, 4),
    Unit = c("No", "tonnes", "tonnes", "tonnes"),
    Value = c(5, 100, 200, 300)
  )

  # Self-trade row carries unit "No" but is dropped before unit validation.
  result <- testthat::expect_no_warning(build_detailed_trade(raw_trade = raw))

  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_equal(result$area_code, 2L)
  testthat::expect_equal(result$area_code_partner, 9L)
  testthat::expect_equal(result$value, 100)
})

testthat::test_that("unused FAOSTAT columns alongside Item Code are ignored", {
  raw <- .fake_bilateral_trade()
  raw[, `:=`(
    `Reporter Countries` = "Country A",
    `Partner Countries` = "Country B",
    Item = "Wheat",
    Flag = "A"
  )]

  res_extra <- build_detailed_trade(raw_trade = raw)
  res_min <- build_detailed_trade(raw_trade = .fake_bilateral_trade())

  testthat::expect_identical(res_extra, res_min)
})

testthat::test_that("empty raw_trade returns valid 0-row tibble schema", {
  raw <- .fake_bilateral_trade()[0]
  result <- testthat::expect_no_warning(build_detailed_trade(raw_trade = raw))

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_equal(nrow(result), 0L)
  testthat::expect_type(result$year, "integer")
  testthat::expect_type(result$item_cbs_code, "double")
  testthat::expect_type(result$value, "double")
  testthat::expect_type(result$country_share, "double")
})

testthat::test_that("integer Value column yields numeric value after units", {
  raw <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 1057L),
    Element = c("Import Quantity", "Export Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "1000 Head"),
    Value = c(100L, 7L)
  )

  dt <- whep:::.read_and_clean_dtm(raw)
  testthat::expect_type(dt$value, "double")
  testthat::expect_equal(sort(dt$value), c(100, 7000))
})
