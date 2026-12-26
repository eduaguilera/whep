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
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "partner_polity_code",
      "partner_polity_name",
      "partner_polity_has_geometry",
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

  # AFG (code 2) and ARG (code 9) both map to their native polities
  testthat::expect_true(all(
    result$polity_code %in% c("AFG-1919-2025", "ARG-1902-2025")
  ))
  testthat::expect_true(all(
    result$partner_polity_code %in% c("AFG-1919-2025", "ARG-1902-2025")
  ))

  # No self-trade
  testthat::expect_true(all(result$polity_code != result$partner_polity_code))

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
    dplyr::arrange(partner_polity_code)

  # AGO-1975-2025 sorts before ARG-1902-2025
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
  testthat::expect_true(all(result$polity_code != result$partner_polity_code))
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
  testthat::expect_equal(result$polity_code, "AFG-1919-2025")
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
  testthat::expect_equal(result$partner_polity_code, "ARG-1902-2025")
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
  testthat::expect_setequal(
    result$polity_code,
    c("ETH-1952-1993", "ETH-1993-2025")
  )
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
  testthat::expect_equal(result$polity_code, "ASM-1900-2025")
  testthat::expect_equal(result$partner_polity_code, "AND-1800-2025")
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
    2019L, 2,          2511,           1000,    NA_real_,
    2020L, 2,          2511,           1200,    NA_real_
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
    dplyr::arrange(partner_polity_code)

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
    2019L, 2,          2511,           1001,    NA_real_,
    2020L, 2,          2511,           1200,    NA_real_
  )

  # min_share = 0.01 should drop the partner with share ~0.001
  result <- build_detailed_trade(
    raw_trade = raw,
    cbs = cbs,
    min_share = 0.01,
    extend_time = TRUE
  )

  # Only AGO should survive, ARG is too small
  testthat::expect_true(all(result$partner_polity_code == "AGO-1975-2025"))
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
    2018L, 2,          2511,           1000,    NA_real_,
    2019L, 2,          2511,           1000,    NA_real_,
    2020L, 2,          2511,           1000,    NA_real_
  )

  result <- build_detailed_trade(
    raw_trade = raw,
    cbs = cbs,
    extend_time = TRUE
  )

  # 2019 shares should be interpolated: midpoint of (0.4, 0.6) and (0.6, 0.4)
  mid <- result |>
    dplyr::filter(year == 2019) |>
    dplyr::arrange(partner_polity_code)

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
    2017L, 2,          2511,           800,     NA_real_,
    2018L, 2,          2511,           1000,    NA_real_,
    2019L, 2,          2511,           1000,    NA_real_,
    2020L, 2,          2511,           1000,    NA_real_,
    2021L, 2,          2511,           1200,    NA_real_
  )

  result <- build_detailed_trade(
    raw_trade = raw,
    cbs = cbs,
    extend_time = TRUE
  )

  # No duplicate rows per year+group
  dupes <- result |>
    dplyr::count(
      year,
      polity_code,
      partner_polity_code,
      element,
      item_cbs_code
    ) |>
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

testthat::test_that(".cbs_flow_cells returns reported years", {
  wide <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2019L, 2, 2511, 1000, NA,
    2020L, 2, 2511, NA, 500,
    2021L, 2, 2511, NA, NA
  )

  # 2021 reports neither flow, so it is not a CBS trade year.
  testthat::expect_equal(
    sort(unique(whep:::.cbs_flow_cells(wide)$year)),
    c(2019L, 2020L)
  )

  long <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2019L, 2, 2511, "import", 1000,
    2020L, 2, 2511, "production", 700
  )

  # Only import/export rows count, so 2020 (production only) drops out.
  testthat::expect_equal(
    sort(unique(whep:::.cbs_flow_cells(long)$year)),
    2019L
  )
})

testthat::test_that(".cbs_flow_cells tolerates one flow only", {
  import_only <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import,
    1961L, 2, 2511, 1,
    1962L, 2, 2511, NA
  )

  testthat::expect_equal(
    sort(unique(whep:::.cbs_flow_cells(import_only)$year)),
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
    2019L, 2,          2511,           1000,    NA_real_,
    2020L, 2,          2511,           1200,    NA_real_,
    2019L, 7,          2511,           800,     NA_real_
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
    nrow(dplyr::filter(result, year == 2020, polity_code == "AGO-1975-2025")),
    0L
  )
  # Reporter 2 is reported in 2020 and is still extended into it.
  covered <- dplyr::filter(result, year == 2020, polity_code == "AFG-1919-2025")
  testthat::expect_equal(covered$country_share, 1)
  # Observed 2019 rows are kept for both reporters.
  testthat::expect_setequal(
    dplyr::filter(result, year == 2019)$polity_code,
    c("AFG-1919-2025", "AGO-1975-2025")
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

  uncovered <- dplyr::filter(
    result,
    year == 2020,
    polity_code == "AGO-1975-2025"
  )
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
  keys <- c("year", "polity_code", "partner_polity_code", "element")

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
    2019L, 2,          2511,           1000,    NA_real_,
    2020L, 2,          2513,           1200,    NA_real_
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

  kept <- dplyr::filter(result, polity_code == "AGO-1975-2025")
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
    dplyr::filter(result, year == 2020)$polity_code,
    "AFG-1919-2025"
  )
})

testthat::test_that(".covered_cbs_cells returns reported cells", {
  wide <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2019L, 2, 2511, 1000, NA,
    2020L, 2, 2511, 0, 500,
    2021L, 2, 2511, NA, NA
  )

  cells <- whep:::.covered_cbs_cells(whep:::.cbs_flow_cells(wide))

  testthat::expect_equal(
    dplyr::arrange(tibble::as_tibble(data.table::setDF(cells)), year),
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~element,
      2019L, "AFG-1919-2025", 2511L,          "import",
      2020L, "AFG-1919-2025", 2511L,          "export"
    )
  )
})

testthat::test_that("CBS coverage resolves onto native polity_code", {
  # Legacy CBS carrying polity_area_code resolves that bucket onto polity_code.
  cbs_pac <- tibble::tribble(
    ~year, ~area_code, ~polity_area_code, ~item_cbs_code, ~import, ~export,
    2020L, 276L,       206L,              2511L,          1000,    0
  )
  cells_pac <- whep:::.covered_cbs_cells(whep:::.cbs_flow_cells(cbs_pac))
  testthat::expect_equal(cells_pac$polity_code, "SUD-1956-2011")
  testthat::expect_equal(cells_pac$element, "import")

  # Native polity_code / reporting_polity_code is used directly without area_code.
  cbs_pol <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~import, ~export,
    2020L, "SDN-2011-2025",        2511L,          1000,    0
  )
  cells_pol <- whep:::.covered_cbs_cells(whep:::.cbs_flow_cells(cbs_pol))
  testthat::expect_equal(cells_pol$polity_code, "SDN-2011-2025")
  testthat::expect_equal(cells_pol$element, "import")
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
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "partner_polity_code",
      "partner_polity_name",
      "partner_polity_has_geometry",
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
    result$polity_code != result$partner_polity_code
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
  testthat::expect_equal(result$polity_code, "AFG-1919-2025")
  testthat::expect_equal(result$partner_polity_code, "ARG-1902-2025")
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

# Policy 11: native (polity_code, partner_polity_code, year) parity ------------

testthat::test_that("pure polity_code trade matches FAOSTAT area_code parity", {
  raw_fao <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L, 2L, 9L, 2L),
    `Partner Country Code` = c(9L, 9L, 7L, 2L, 7L),
    `Item Code` = c(15L, 16L, 15L, 15L, 15L),
    Element = c(
      "Import Quantity",
      "Import Quantity",
      "Import Quantity",
      "Export Quantity",
      "Import Quantity"
    ),
    Year = c(2019L, 2019L, 2019L, 2019L, 2020L),
    Unit = rep("tonnes", 5L),
    Value = c(250, 50, 700, 200, 400)
  )
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2019L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 250,
    2019L, "AFG-1919-2025", "ARG-1902-2025",      16L,              "Import Quantity", "tonnes", 50,
    2019L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 700,
    2019L, "ARG-1902-2025", "AFG-1919-2025",      15L,              "Export Quantity", "tonnes", 200,
    2020L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 400
  )

  res_fao <- build_detailed_trade(raw_trade = raw_fao)
  res_pol <- build_detailed_trade(raw_trade = raw_pol)

  testthat::expect_false(any(
    c(
      "area_code",
      "polity_area_code",
      "area_code_partner",
      "partner_polity_area_code"
    ) %in%
      names(res_pol)
  ))
  testthat::expect_true(all(
    c(
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "partner_polity_code",
      "partner_polity_name",
      "partner_polity_has_geometry"
    ) %in%
      names(res_pol)
  ))

  shared_cols <- c(
    "year",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry",
    "partner_polity_code",
    "partner_polity_name",
    "partner_polity_has_geometry",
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
  ord_fao <- dplyr::arrange(
    res_fao[shared_cols],
    year,
    reporting_polity_code,
    partner_polity_code,
    element,
    item_cbs_code
  )
  ord_pol <- dplyr::arrange(
    res_pol[shared_cols],
    year,
    reporting_polity_code,
    partner_polity_code,
    element,
    item_cbs_code
  )
  testthat::expect_equal(ord_pol, ord_fao)
})

testthat::test_that("extend_time runs natively on polity_code with full parity", {
  raw_fao <- data.table::data.table(
    `Reporter Country Code` = c(2L, 2L, 2L, 2L),
    `Partner Country Code` = c(9L, 7L, 9L, 7L),
    `Item Code` = rep(15L, 4L),
    Element = rep("Import Quantity", 4L),
    Year = c(2018L, 2018L, 2020L, 2020L),
    Unit = rep("tonnes", 4L),
    Value = c(400, 600, 600, 400)
  )
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2018L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 400,
    2018L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 600,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 600,
    2020L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 400
  )
  cbs_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~import, ~export,
    2018L, 2L,         2511L,          1000,    NA_real_,
    2019L, 2L,         2511L,          1000,    NA_real_,
    2020L, 2L,         2511L,          1000,    NA_real_,
    2021L, 2L,         2511L,          1100,    NA_real_
  )
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2018L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2019L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2020L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2021L, "AFG-1919-2025", 2511L,          1100,    NA_real_
  )

  res_fao_area <- build_detailed_trade(
    raw_trade = raw_fao,
    cbs = cbs_area,
    extend_time = TRUE
  )
  res_fao_pol <- build_detailed_trade(
    raw_trade = raw_fao,
    cbs = cbs_pol,
    extend_time = TRUE
  )
  res_pol_pol <- build_detailed_trade(
    raw_trade = raw_pol,
    cbs = cbs_pol,
    extend_time = TRUE
  )

  # FAOSTAT trade with polity_code CBS is identical to FAOSTAT trade with
  # legacy area_code CBS.
  testthat::expect_identical(res_fao_pol, res_fao_area)

  # Pure polity_code trade + polity_code CBS matches numerically across all years
  # without carrying area_code columns.
  testthat::expect_false("area_code" %in% names(res_pol_pol))
  testthat::expect_false("area_code_partner" %in% names(res_pol_pol))
  cmp_cols <- c(
    "year",
    "reporting_polity_code",
    "partner_polity_code",
    "element",
    "item_cbs_code",
    "country_share",
    "source_country_share"
  )
  testthat::expect_equal(
    dplyr::arrange(
      res_pol_pol[cmp_cols],
      year,
      reporting_polity_code,
      partner_polity_code
    ),
    dplyr::arrange(
      res_fao_area[cmp_cols],
      year,
      reporting_polity_code,
      partner_polity_code
    )
  )
})

testthat::test_that(".aggregate_dtm_to_polities emits pure polity_code keys", {
  dt <- whep:::.read_and_clean_dtm(.fake_bilateral_trade()) |>
    whep:::.map_dtm_to_cbs_items()
  agg <- whep:::.aggregate_dtm_to_polities(dt)

  testthat::expect_false("area_code" %in% names(agg))
  testthat::expect_false("area_code_p" %in% names(agg))
  testthat::expect_false("area_code_partner" %in% names(agg))
  testthat::expect_true(all(
    c("polity_code", "partner_polity_code") %in% names(agg)
  ))
  testthat::expect_setequal(
    agg$polity_code,
    c("AFG-1919-2025", "ARG-1902-2025")
  )

  shares <- whep:::.compute_country_shares(agg)
  testthat::expect_equal(shares$country_share, rep(1, nrow(shares)))
})

testthat::test_that("polity-only historical polities work without area_code", {
  raw_hist <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element, ~unit,    ~value,
    1900L, "FRA-1871-1919", "GBR-1800-1921",      15L,              "Export", "tonnes", 80,
    1900L, "FRA-1871-1919", "ESP-1800-2025",      15L,              "Export", "tonnes", 20
  )

  result <- testthat::expect_no_warning(
    build_detailed_trade(raw_trade = raw_hist)
  )

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_false("area_code" %in% names(result))
  testthat::expect_equal(result$polity_code, rep("FRA-1871-1919", 2L))
  testthat::expect_false(anyNA(result$reporting_polity_name))
  testthat::expect_false(anyNA(result$partner_polity_name))
  testthat::expect_equal(sum(result$country_share), 1)
})

testthat::test_that("unpacked area codes and all-unmapped inputs degrade cleanly", {
  # Area code >= 100000 exercises the unpacked fallback in
  # .resolve_dtm_polity_codes().
  raw_large <- data.table::data.table(
    `Reporter Country Code` = c(444444L, 2L),
    `Partner Country Code` = c(9L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Import Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 200)
  )
  testthat::expect_warning(
    res_large <- build_detailed_trade(raw_trade = raw_large),
    "Reporter.*not mapped to a polity"
  )
  testthat::expect_equal(nrow(res_large), 1L)
  testthat::expect_equal(res_large$reporting_polity_code, "AFG-1919-2025")
  testthat::expect_equal(res_large$value, 200)

  # All rows unmapped returns a typed 0-row tibble with the native 17-col schema.
  raw_unmapped <- raw_large[1L]
  testthat::expect_warning(
    res_empty <- build_detailed_trade(raw_trade = raw_unmapped),
    "Reporter.*not mapped to a polity"
  )
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_equal(ncol(res_empty), 17L)
  testthat::expect_type(res_empty$polity_code, "character")
  testthat::expect_type(res_empty$reporting_polity_code, "character")
  testthat::expect_false("area_code" %in% names(res_empty))
})

testthat::test_that("empty polity_code input returns clean 0-row polity schema", {
  raw_pol_empty <- tibble::tibble(
    year = integer(0),
    polity_code = character(0),
    partner_polity_code = character(0),
    item_code_trade = integer(0),
    element = character(0),
    unit = character(0),
    value = numeric(0)
  )

  res <- testthat::expect_no_warning(
    build_detailed_trade(raw_trade = raw_pol_empty)
  )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), 0L)
  testthat::expect_false("area_code" %in% names(res))
  testthat::expect_true(all(
    c("polity_code", "partner_polity_code") %in% names(res)
  ))
  testthat::expect_type(res$polity_code, "character")
  testthat::expect_type(res$country_share, "double")
})

testthat::test_that(".cbs_flow_cells does not mutate a caller data.table", {
  cbs_dt <- data.table::data.table(
    Year = 2020L,
    Polity_Code = "AFG-1919-2025",
    Item_CBS_Code = 2511L,
    Import = 1000,
    Export = 0
  )
  orig_names <- names(cbs_dt)

  cells <- whep:::.covered_cbs_cells(whep:::.cbs_flow_cells(cbs_dt))

  testthat::expect_identical(names(cbs_dt), orig_names)
  testthat::expect_equal(cells$polity_code, "AFG-1919-2025")
})

testthat::test_that("aggregate polity self-loop survives while national self-loop drops", {
  dt <- data.table::data.table(
    year = c(2020L, 2020L, 2020L),
    polity_code = c("ROW-1850-2025", "AFG-1919-2025", NA_character_),
    partner_polity_code = c("ROW-1850-2025", "AFG-1919-2025", "ARG-1902-2025"),
    element = rep("import", 3L),
    item_cbs = rep("Wheat and products", 3L),
    item_cbs_code = rep(2511, 3L),
    unit = rep("tonnes", 3L),
    value = c(50, 75, 100)
  )

  agg <- whep:::.aggregate_dtm_to_polities(dt)

  testthat::expect_equal(nrow(agg), 1L)
  testthat::expect_equal(agg$polity_code, "ROW-1850-2025")
  testthat::expect_equal(agg$partner_polity_code, "ROW-1850-2025")
  testthat::expect_equal(agg$value, 50)
})

# Policy 9: bilateral mirror reconciliation (reconcile_mirror = TRUE) ----------

testthat::test_that("reconcile_mirror and extend_method validate arguments", {
  raw <- .fake_bilateral_trade()

  testthat::expect_error(
    build_detailed_trade(raw_trade = raw, reconcile_mirror = "yes"),
    "reconcile_mirror"
  )
  testthat::expect_error(
    build_detailed_trade(raw_trade = raw, reconcile_mirror = NA),
    "reconcile_mirror"
  )
  testthat::expect_error(
    build_detailed_trade(raw_trade = raw, reconcile_closure = "soft"),
    class = "rlang_error"
  )
  testthat::expect_error(
    build_detailed_trade(raw_trade = raw, extend_method = "unbounded"),
    class = "rlang_error"
  )
})

testthat::test_that("reconcile_mirror = FALSE preserves exact default parity", {
  raw_no_flag <- .fake_bilateral_trade()
  raw_with_flag <- data.table::copy(raw_no_flag)
  raw_with_flag[, Flag := c("A", "I", "E")]

  res_default <- build_detailed_trade(raw_trade = raw_no_flag)
  res_explicit <- build_detailed_trade(
    raw_trade = raw_with_flag,
    reconcile_mirror = FALSE,
    reconcile_closure = "exact",
    extend_method = "legacy"
  )

  testthat::expect_identical(res_explicit, res_default)
  testthat::expect_false("mirror_status" %in% names(res_default))
  testthat::expect_false("method_trade_reconcile" %in% names(res_default))
  testthat::expect_false("status" %in% names(res_default))
})

testthat::test_that("reconcile_mirror merges mirrors and recovers single-sided flows", {
  # 2020: ARG -> AFG reported on both sides (export 200, import 100).
  # 2021: ARG -> AFG reported only as AFG import (150); AGO -> AFG reported
  #       only as AGO export (50).
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 100,
    2020L, "ARG-1902-2025", "AFG-1919-2025",      15L,              "Export Quantity", "tonnes", 200,
    2021L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 150,
    2021L, "AGO-1975-2025", "AFG-1919-2025",      15L,              "Export Quantity", "tonnes", 50
  )

  res <- build_detailed_trade(raw_trade = raw_pol, reconcile_mirror = TRUE)

  testthat::expect_true(all(
    c(
      "mirror_status",
      "mirror_conflict",
      "reconcile_residual",
      "method_trade_reconcile"
    ) %in%
      names(res)
  ))
  testthat::expect_true(all(
    res$method_trade_reconcile == "ten_cate_stone_byron_soft"
  ))
  testthat::expect_false("area_code" %in% names(res))

  # 2020 bilateral mirror merges to geometric mean sqrt(100 * 200) on both sides
  y20 <- dplyr::filter(res, year == 2020L)
  testthat::expect_equal(nrow(y20), 2L)
  testthat::expect_equal(
    y20$value,
    rep(sqrt(100 * 200), 2L),
    tolerance = 1e-10
  )
  testthat::expect_true(all(y20$mirror_status == "both"))
  testthat::expect_true(all(y20$country_share == 1))

  # 2021 single-sided flows are recovered onto both sides; AFG imports sum to
  # 150 + 50 = 200 with shares 0.75 (ARG) and 0.25 (AGO).
  y21 <- dplyr::filter(res, year == 2021L)
  testthat::expect_equal(nrow(y21), 4L)
  afg_imp <- y21 |>
    dplyr::filter(
      reporting_polity_code == "AFG-1919-2025",
      element == "import"
    ) |>
    dplyr::arrange(partner_polity_code)
  testthat::expect_equal(
    afg_imp$partner_polity_code,
    c("AGO-1975-2025", "ARG-1902-2025")
  )
  testthat::expect_equal(afg_imp$value, c(50, 150), tolerance = 1e-12)
  testthat::expect_equal(
    afg_imp$country_share,
    c(0.25, 0.75),
    tolerance = 1e-12
  )
  testthat::expect_equal(afg_imp$mirror_status, c("export_only", "import_only"))

  # World balance holds in every year
  bal <- res |>
    dplyr::summarise(
      exp = sum(value[element == "export"]),
      imp = sum(value[element == "import"]),
      .by = year
    )
  testthat::expect_equal(bal$exp, bal$imp, tolerance = 1e-10)
})

testthat::test_that("reconcile_mirror propagates Flag reliability and flags conflicts", {
  # Official export ("A", sd = 0.03) vs imputed import ("I", sd = 0.25)
  raw_flag <- data.table::data.table(
    `Reporter Country Code` = c(9L, 2L),
    `Partner Country Code` = c(2L, 9L),
    `Item Code` = c(15L, 15L),
    Element = c("Export Quantity", "Import Quantity"),
    Year = c(2020L, 2020L),
    Unit = c("tonnes", "tonnes"),
    Value = c(100, 300),
    Flag = c("A", "I")
  )

  res <- build_detailed_trade(raw_trade = raw_flag, reconcile_mirror = TRUE)

  sx <- 0.03
  sm <- 0.25
  wx <- 1 / sx^2
  wm <- 1 / sm^2
  expected_val <- exp((wx * log(100) + wm * log(300)) / (wx + wm))

  testthat::expect_equal(nrow(res), 2L)
  testthat::expect_equal(
    res$value,
    rep(expected_val, 2L),
    tolerance = 1e-10
  )
  # Official "A" report dominates: reconciled value stays close to 100
  testthat::expect_lt(abs(res$value[1L] - 100), 2)
  # Large 3x disagreement triggers mirror_conflict (|z| > 3)
  testthat::expect_true(all(res$mirror_conflict))

  # Multi-item CBS aggregation combines flags via value-weighted obs_sd
  raw_multi <- data.table::data.table(
    `Reporter Country Code` = c(9L, 9L, 2L),
    `Partner Country Code` = c(2L, 2L, 9L),
    `Item Code` = c(15L, 16L, 15L),
    Element = c("Export Quantity", "Export Quantity", "Import Quantity"),
    Year = c(2020L, 2020L, 2020L),
    Unit = rep("tonnes", 3L),
    Value = c(100, 100, 400),
    Flag = c("A", "E", "I")
  )
  res_multi <- build_detailed_trade(
    raw_trade = raw_multi,
    reconcile_mirror = TRUE
  )
  sx_w <- (100 * 0.03 + 100 * 0.15) / 200
  wx_w <- 1 / sx_w^2
  expected_multi <- exp((wx_w * log(200) + wm * log(400)) / (wx_w + wm))
  testthat::expect_equal(
    res_multi$value,
    rep(expected_multi, 2L),
    tolerance = 1e-10
  )
})

testthat::test_that("reconcile_closure switches between discrepancy and exact closure", {
  # Unbalanced unspecified-partner flows (80 export vs 50 import) alongside a
  # bilateral pair.
  raw_unspec <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value, ~fao_flag,
    2020L, "ESP-1978-2025", "FRA-1958-2025",      15L,              "Export Quantity", "tonnes", 100,    "A",
    2020L, "FRA-1958-2025", "ESP-1978-2025",      15L,              "Import Quantity", "tonnes", 120,    "E",
    2020L, "ESP-1978-2025", "UNSPECIFIED",        15L,              "Export Quantity", "tonnes", 80,     "A",
    2020L, "DEU-1990-2025", "UNSPECIFIED",        15L,              "Import Quantity", "tonnes", 50,     "E"
  )

  res_disc <- build_detailed_trade(
    raw_trade = raw_unspec,
    reconcile_mirror = TRUE,
    reconcile_closure = "discrepancy"
  )
  res_exact <- build_detailed_trade(
    raw_trade = raw_unspec,
    reconcile_mirror = TRUE,
    reconcile_closure = "exact"
  )

  # Soft discrepancy closure emits explicit WORLD_RESIDUAL row with NA share
  testthat::expect_true(all(
    res_disc$method_trade_reconcile == "ten_cate_stone_byron_soft"
  ))
  res_row <- dplyr::filter(res_disc, element == "reconcile_residual")
  testthat::expect_equal(nrow(res_row), 1L)
  testthat::expect_equal(res_row$reporting_polity_code, "WORLD_RESIDUAL")
  testthat::expect_true(is.na(res_row$partner_polity_code))
  testthat::expect_true(is.na(res_row$country_share))
  testthat::expect_equal(res_row$mirror_status, "world_residual")
  testthat::expect_equal(res_row$item_cbs, "Wheat and products")

  disc_exp <- sum(res_disc$value[res_disc$element == "export"])
  disc_imp <- sum(res_disc$value[res_disc$element == "import"])
  testthat::expect_equal(disc_exp - disc_imp, res_row$value, tolerance = 1e-8)

  # Exact closure enforces zero world residual and omits residual row
  testthat::expect_true(all(
    res_exact$method_trade_reconcile == "ten_cate_stone_byron_exact"
  ))
  testthat::expect_false("reconcile_residual" %in% res_exact$element)
  exact_exp <- sum(res_exact$value[res_exact$element == "export"])
  exact_imp <- sum(res_exact$value[res_exact$element == "import"])
  testthat::expect_equal(exact_exp, exact_imp, tolerance = 1e-8)
  testthat::expect_equal(
    res_exact$reconcile_residual,
    rep(0, nrow(res_exact)),
    tolerance = 1e-10
  )
})

testthat::test_that("reconcile_mirror handles empty trade cleanly", {
  raw_empty <- .fake_bilateral_trade()[0]
  res <- testthat::expect_no_warning(
    build_detailed_trade(raw_trade = raw_empty, reconcile_mirror = TRUE)
  )
  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), 0L)
  testthat::expect_true(all(
    c(
      "mirror_status",
      "mirror_conflict",
      "reconcile_residual",
      "method_trade_reconcile"
    ) %in%
      names(res)
  ))
})

testthat::test_that("reconcile_mirror composes cleanly with extend_time", {
  raw_unspec <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value, ~fao_flag,
    2019L, "ESP-1978-2025", "FRA-1958-2025",      15L,              "Export Quantity", "tonnes", 100,    "A",
    2019L, "FRA-1958-2025", "ESP-1978-2025",      15L,              "Import Quantity", "tonnes", 120,    "E",
    2019L, "ESP-1978-2025", "UNSPECIFIED",        15L,              "Export Quantity", "tonnes", 80,     "A",
    2019L, "DEU-1990-2025", "UNSPECIFIED",        15L,              "Import Quantity", "tonnes", 50,     "E"
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import,  ~export,
    2019L, "ESP-1978-2025", 2511L,          NA_real_, 180,
    2020L, "ESP-1978-2025", 2511L,          NA_real_, 200,
    2019L, "FRA-1958-2025", 2511L,          120,      NA_real_,
    2020L, "FRA-1958-2025", 2511L,          130,      NA_real_,
    2019L, "DEU-1990-2025", 2511L,          50,       NA_real_
  )

  res_leg <- build_detailed_trade(
    raw_trade = raw_unspec,
    cbs = cbs,
    extend_time = TRUE,
    extend_method = "legacy",
    reconcile_mirror = TRUE,
    reconcile_closure = "discrepancy"
  )
  res_cls <- build_detailed_trade(
    raw_trade = raw_unspec,
    cbs = cbs,
    extend_time = TRUE,
    extend_method = "classified",
    reconcile_mirror = TRUE,
    reconcile_closure = "discrepancy"
  )

  for (res in list(res_leg, res_cls)) {
    # Residual row from 2019 survives extend_time untouched
    res_row <- dplyr::filter(res, element == "reconcile_residual")
    testthat::expect_equal(nrow(res_row), 1L)
    testthat::expect_equal(res_row$year, 2019L)
    testthat::expect_true(is.na(res_row$country_share))

    # Observed 2019 bilateral rows keep mirror_status; extended 2020 rows have
    # NA mirror_status and shares summing to 1 derived from reconciled flows.
    esp_2019 <- dplyr::filter(
      res,
      year == 2019L,
      reporting_polity_code == "ESP-1978-2025",
      element == "export"
    )
    esp_2020 <- dplyr::filter(
      res,
      year == 2020L,
      reporting_polity_code == "ESP-1978-2025",
      element == "export"
    )
    testthat::expect_false(anyNA(esp_2019$mirror_status))
    testthat::expect_true(all(is.na(esp_2020$mirror_status)))
    testthat::expect_equal(sum(esp_2019$country_share), 1, tolerance = 1e-12)
    testthat::expect_equal(sum(esp_2020$country_share), 1, tolerance = 1e-12)
    testthat::expect_equal(
      dplyr::arrange(esp_2020, partner_polity_code)$country_share,
      dplyr::arrange(esp_2019, partner_polity_code)$country_share,
      tolerance = 1e-12
    )
  }
})

# Classified time extension (extend_method = "classified") ---------------------

testthat::test_that("classified extend avoids blind zero-fill outside reporting windows", {
  # Reporter AFG reports ONLY in 2020; reporter BRA reports in 2010 and 2020.
  # Under legacy, tidyr::complete(..., fill = list(value = 0)) blindly coerces
  # AFG's unobserved 2010 trade-year value to 0 and extrapolates 10 years back.
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2020L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 600,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 400,
    2010L, "BRA-1889-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 500,
    2020L, "BRA-1889-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 500
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2010L, "AFG-1919-2025", 2511L,          900,     NA_real_,
    2018L, "AFG-1919-2025", 2511L,          950,     NA_real_,
    2020L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2010L, "BRA-1889-2025", 2511L,          500,     NA_real_,
    2020L, "BRA-1889-2025", 2511L,          500,     NA_real_
  )

  res_leg <- build_detailed_trade(
    raw_trade = raw_pol,
    cbs = cbs,
    extend_time = TRUE,
    extend_method = "legacy"
  )
  res_cls <- build_detailed_trade(
    raw_trade = raw_pol,
    cbs = cbs,
    extend_time = TRUE,
    extend_method = "classified"
  )

  # Confirm legacy bug: AFG 2010 value was blindly zero-filled and share
  # extrapolated 10 years back.
  leg_afg_2010 <- dplyr::filter(
    res_leg,
    reporting_polity_code == "AFG-1919-2025",
    year == 2010L
  )
  testthat::expect_true(all(leg_afg_2010$value == 0))
  testthat::expect_equal(sum(leg_afg_2010$country_share), 1)

  # Classified: AFG 2010 (distance = 10 > 5) stays NA value AND NA share
  cls_afg_2010 <- dplyr::filter(
    res_cls,
    reporting_polity_code == "AFG-1919-2025",
    year == 2010L
  )
  testthat::expect_equal(nrow(cls_afg_2010), 2L)
  testthat::expect_true(all(cls_afg_2010$status == "missing"))
  testthat::expect_true(all(is.na(cls_afg_2010$value)))
  testthat::expect_true(all(is.na(cls_afg_2010$country_share)))
  testthat::expect_true(all(cls_afg_2010$source_country_share == "Unfilled"))
  testthat::expect_true(all(cls_afg_2010$gap_position == "backward"))
  testthat::expect_true(all(cls_afg_2010$distance == 10L))

  # Classified: AFG 2018 (distance = 2 <= 5) keeps NA value (not 0!) and
  # carries bounded backward shares summing to 1.
  cls_afg_2018 <- dplyr::filter(
    res_cls,
    reporting_polity_code == "AFG-1919-2025",
    year == 2018L
  ) |>
    dplyr::arrange(partner_polity_code)
  testthat::expect_true(all(cls_afg_2018$status == "missing"))
  testthat::expect_true(all(is.na(cls_afg_2018$value)))
  testthat::expect_equal(cls_afg_2018$country_share, c(0.6, 0.4))
  testthat::expect_true(all(
    cls_afg_2018$source_country_share == "First value carried backwards"
  ))
  testthat::expect_true(all(cls_afg_2018$distance == 2L))
})

testthat::test_that("classified extend preserves structural zeros and interpolates interior gaps", {
  # AFG reports 2018 (AGO = 600, ARG = 400) and 2020 (AGO = 1000, ARG absent).
  # 2019 is an interior non-reporting gap (gap_length = 2 <= 10); 2021 is 1 yr
  # forward (<= 5).
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2018L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 600,
    2018L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 400,
    2020L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 1000
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2018L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2019L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2020L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2021L, "AFG-1919-2025", 2511L,          1100,    NA_real_
  )

  res <- build_detailed_trade(
    raw_trade = raw_pol,
    cbs = cbs,
    extend_time = TRUE,
    extend_method = "classified"
  )

  # 2020: ARG is an active-year structural zero left explicitly at 0
  y20 <- dplyr::filter(res, year == 2020L) |>
    dplyr::arrange(partner_polity_code)
  testthat::expect_equal(
    y20$partner_polity_code,
    c("AGO-1975-2025", "ARG-1902-2025")
  )
  testthat::expect_equal(y20$status, c("observed", "structural_zero"))
  testthat::expect_equal(y20$value, c(1000, 0))
  testthat::expect_equal(y20$country_share, c(1, 0))
  testthat::expect_equal(
    y20$source_country_share,
    c("Original", "Structural zero")
  )

  # 2019: interior gap interpolates between 2018 (0.6, 0.4) and 2020 (1.0, 0.0)
  # -> (0.8, 0.2), while keeping value = NA_real_ (not 0).
  y19 <- dplyr::filter(res, year == 2019L) |>
    dplyr::arrange(partner_polity_code)
  testthat::expect_equal(
    y19$partner_polity_code,
    c("AGO-1975-2025", "ARG-1902-2025")
  )
  testthat::expect_true(all(y19$status == "missing"))
  testthat::expect_true(all(is.na(y19$value)))
  testthat::expect_equal(y19$country_share, c(0.8, 0.2), tolerance = 1e-12)
  testthat::expect_true(all(y19$gap_position == "interior"))
  testthat::expect_true(all(y19$source_country_share == "Linear interpolation"))

  # 2021: forward carry from 2020 carries AGO = 1.0, omits 0-share ARG
  y21 <- dplyr::filter(res, year == 2021L)
  testthat::expect_equal(nrow(y21), 1L)
  testthat::expect_equal(y21$partner_polity_code, "AGO-1975-2025")
  testthat::expect_equal(y21$country_share, 1)
  testthat::expect_true(is.na(y21$value))
  testthat::expect_equal(
    y21$source_country_share,
    "Last value carried forward"
  )
})

testthat::test_that("classified extend enforces interior and extrapolation gap bounds", {
  # Observed in 2000 and 2015 (interior span 15 > 10).
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2000L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 600,
    2000L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 400,
    2015L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 400,
    2015L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 600
  )
  cbs <- tibble::tibble(
    year = c(1990L, 1996L, 2000L, 2008L, 2015L, 2019L, 2025L),
    polity_code = "AFG-1919-2025",
    item_cbs_code = 2511L,
    import = 1000,
    export = NA_real_
  )

  res <- build_detailed_trade(
    raw_trade = raw_pol,
    cbs = cbs,
    extend_time = TRUE,
    extend_method = "classified"
  )

  # Out-of-bound backward (1990, dist 10), wide interior (2008, span 15), and
  # out-of-bound forward (2025, dist 10) stay explicit NA with "Unfilled".
  for (yr in c(1990L, 2008L, 2025L)) {
    sub <- dplyr::filter(res, year == yr)
    testthat::expect_equal(nrow(sub), 2L)
    testthat::expect_true(all(sub$status == "missing"))
    testthat::expect_true(all(is.na(sub$value)))
    testthat::expect_true(all(is.na(sub$country_share)))
    testthat::expect_true(all(sub$source_country_share == "Unfilled"))
  }

  # Within-bound backward (1996, dist 4) and forward (2019, dist 4) fill cleanly
  y96 <- dplyr::filter(res, year == 1996L) |>
    dplyr::arrange(partner_polity_code)
  testthat::expect_equal(y96$country_share, c(0.6, 0.4))
  testthat::expect_true(all(
    y96$source_country_share == "First value carried backwards"
  ))

  y19 <- dplyr::filter(res, year == 2019L) |>
    dplyr::arrange(partner_polity_code)
  testthat::expect_equal(y19$country_share, c(0.4, 0.6))
  testthat::expect_true(all(
    y19$source_country_share == "Last value carried forward"
  ))
})

testthat::test_that("classified extend excludes not_applicable polity lifespans and renormalises", {
  # SSD-2011-2025 started in 2011; SUD-1956-2011 ended at succession in 2011.
  # 2010 is 3 years before 2013 (within max_extrap = 5), before SSD existed.
  # Policy 8: observed 2011 SUD handover row stays intact, unobserved 2012
  # post-succession SUD row is excluded as not_applicable.
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2011L, "AFG-1919-2025", "SUD-1956-2011",      15L,              "Import Quantity", "tonnes", 200,
    2011L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 800,
    2013L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 600,
    2013L, "AFG-1919-2025", "SSD-2011-2025",      15L,              "Import Quantity", "tonnes", 400
  )
  cbs <- tibble::tibble(
    year = c(2010L, 2011L, 2012L, 2013L),
    polity_code = "AFG-1919-2025",
    item_cbs_code = 2511L,
    import = 1000,
    export = NA_real_
  )

  res <- build_detailed_trade(
    raw_trade = raw_pol,
    cbs = cbs,
    extend_time = TRUE,
    extend_method = "classified"
  )

  # 2010: SSD-2011-2025 did not exist -> excluded (not 0, not carried back!)
  y10 <- dplyr::filter(res, year == 2010L)
  testthat::expect_false("SSD-2011-2025" %in% y10$partner_polity_code)
  testthat::expect_equal(sum(y10$country_share), 1, tolerance = 1e-12)

  # 2011: observed SUD handover row is preserved untouched (Policy 8)
  y11_sud <- dplyr::filter(
    res,
    year == 2011L,
    partner_polity_code == "SUD-1956-2011"
  )
  testthat::expect_equal(nrow(y11_sud), 1L)
  testthat::expect_equal(y11_sud$status, "observed")
  testthat::expect_equal(y11_sud$value, 200)

  # 2012: post-succession SUD-1956-2011 is not_applicable -> excluded;
  # surviving partners (AGO + SSD) renormalise to sum to 1.
  y12 <- dplyr::filter(res, year == 2012L)
  testthat::expect_false("SUD-1956-2011" %in% y12$partner_polity_code)
  testthat::expect_setequal(
    y12$partner_polity_code,
    c("AGO-1975-2025", "SSD-2011-2025")
  )
  testthat::expect_equal(sum(y12$country_share), 1, tolerance = 1e-12)
})

testthat::test_that("classified extend handles cbs_years coverage and all-pruned empty case", {
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2019L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 1000,
    2019L, "ARG-1902-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 500
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2019L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2020L, "AFG-1919-2025", 2511L,          1100,    NA_real_,
    2019L, "ARG-1902-2025", 2511L,          500,     NA_real_
  )

  res_cells <- build_detailed_trade(
    raw_trade = raw_pol,
    cbs = cbs,
    extend_time = TRUE,
    method_time_coverage = "cbs_cells",
    extend_method = "classified"
  )
  res_years <- build_detailed_trade(
    raw_trade = raw_pol,
    cbs = cbs,
    extend_time = TRUE,
    method_time_coverage = "cbs_years",
    extend_method = "classified"
  )

  # Under cbs_cells, ARG has no 2020 row; under cbs_years, ARG is carried to 2020
  testthat::expect_equal(
    nrow(dplyr::filter(
      res_cells,
      year == 2020L,
      reporting_polity_code == "ARG-1902-2025"
    )),
    0L
  )
  testthat::expect_equal(
    nrow(dplyr::filter(
      res_years,
      year == 2020L,
      reporting_polity_code == "ARG-1902-2025"
    )),
    1L
  )

  # When min_share prunes all rows, returns typed 0-row classified schema
  res_pruned <- build_detailed_trade(
    raw_trade = raw_pol,
    cbs = cbs,
    min_share = 1.5,
    extend_time = TRUE,
    extend_method = "classified"
  )
  testthat::expect_equal(nrow(res_pruned), 0L)
  testthat::expect_true(all(
    c("status", "gap_position", "distance") %in% names(res_pruned)
  ))
})

testthat::test_that("matrix trade extension handles multi-unit CBS cells and restricted provenance", {
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2010L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 600,
    2010L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 400,
    2013L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 800,
    2013L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 200,
    2010L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "heads",  100,
    2013L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "heads",  200
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2010L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2011L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2012L, "AFG-1919-2025", 2511L,          0,       NA_real_,
    2013L, "AFG-1919-2025", 2511L,          1000,    NA_real_
  )

  for (ext_m in c("legacy", "classified")) {
    res <- build_detailed_trade(
      raw_trade = raw_pol,
      cbs = cbs,
      extend_time = TRUE,
      method_time_coverage = "cbs_cells",
      extend_method = ext_m
    )
    testthat::expect_null(attr(res, ".internal.selfref"))
    # 2011 is CBS-covered for both units; 2012 has zero CBS import so omitted
    y11 <- dplyr::filter(res, year == 2011L)
    testthat::expect_setequal(unique(y11$unit), c("tonnes", "heads"))
    testthat::expect_equal(
      sum(dplyr::filter(y11, unit == "tonnes")$country_share),
      1,
      tolerance = 1e-12
    )
    testthat::expect_equal(nrow(dplyr::filter(res, year == 2012L)), 0L)
  }

  # Restricted provenance carries from raw_trade and cbs onto returned tibble
  raw_r <- whep:::.mark_restricted_derived(raw_pol)
  res_r <- build_detailed_trade(raw_trade = raw_r, extend_time = FALSE)
  testthat::expect_identical(whep::whep_data_access(res_r), "restricted")
  testthat::expect_null(attr(res_r, ".internal.selfref"))
})

# Offline invariant and edge-case tests ----------------------------------------

testthat::test_that("bilateral trade satisfies conservation, simplex, and mirror invariants", {
  # Multi-polity, multi-item (wheat 15 + wheat flour 16 -> 2511, maize 56 ->
  # 2514, chickens 1057 in 1000 Head -> 1053 heads), multi-year fixture with
  # duplicate rows, self-trade, and monetary value rows.
  raw <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,       ~value, ~Flag,
    2019L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes",    100,    "A",
    2019L, "AFG-1919-2025", "ARG-1902-2025",      16L,              "Import Quantity", "tonnes",    50,     "A",
    2019L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes",    350,    "E",
    2019L, "ARG-1902-2025", "AFG-1919-2025",      15L,              "Export Quantity", "tonnes",    200,    "A",
    2019L, "AGO-1975-2025", "AFG-1919-2025",      15L,              "Export Quantity", "tonnes",    300,    "E",
    2019L, "AFG-1919-2025", "AFG-1919-2025",      15L,              "Import Quantity", "tonnes",    999,    "A",
    2019L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Value",    "1000 US$",  500,    "A",
    2019L, "AFG-1919-2025", "ARG-1902-2025",      56L,              "Import Quantity", "tonnes",    80,     "Z",
    2019L, "ARG-1902-2025", "AFG-1919-2025",      56L,              "Export Quantity", "tonnes",    125,    NA,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      1057L,            "Import Quantity", "1000 Head", 4,      "A",
    2020L, "AFG-1919-2025", "ARG-1902-2025",      1057L,            "Import Quantity", "1000 Head", 1,      "A",
    2020L, "ARG-1902-2025", "AFG-1919-2025",      1057L,            "Export Quantity", "1000 Head", 8,      "A"
  )

  # Unreconciled conservation, zero-diagonal, non-negativity, share simplex,
  # and row-permutation invariance.
  res <- whep::build_detailed_trade(raw_trade = raw)
  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_null(attr(res, ".internal.selfref"))
  testthat::expect_true(all(res$value > 0))
  testthat::expect_true(all(res$polity_code != res$partner_polity_code))
  testthat::expect_true(all(
    res$country_share > 0 & res$country_share <= 1
  ))

  grp_shares <- res |>
    dplyr::summarise(
      share_sum = sum(.data$country_share),
      .by = c("year", "polity_code", "element", "item_cbs_code", "unit")
    )
  testthat::expect_equal(
    grp_shares$share_sum,
    rep(1, nrow(grp_shares)),
    tolerance = 1e-12
  )

  # Total tonnes match non-self positive tonnes (100+50+350+200+300+80+125)
  # and total heads match rescaled 1000 Head ((4+1+8) * 1000).
  testthat::expect_equal(
    sum(res$value[res$unit == "tonnes"]),
    1205,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(res$value[res$unit == "heads"]),
    13000,
    tolerance = 1e-12
  )

  # Permuting input rows produces identical sorted output.
  perm_idx <- c(12L, 3L, 9L, 1L, 7L, 5L, 11L, 2L, 8L, 4L, 10L, 6L)
  res_perm <- whep::build_detailed_trade(raw_trade = raw[perm_idx, ])
  key_cols <- c(
    "year",
    "polity_code",
    "partner_polity_code",
    "element",
    "item_cbs_code",
    "unit"
  )
  testthat::expect_equal(
    dplyr::arrange(res_perm, dplyr::across(dplyr::all_of(key_cols))),
    dplyr::arrange(res, dplyr::across(dplyr::all_of(key_cols)))
  )

  # Reconciled bilateral symmetry, world balance conservation per
  # (year, item_cbs_code, unit), and fallback default obs_sd for unknown/NA
  # flags (maize: sqrt(80 * 125) == 100).
  for (cl in c("discrepancy", "exact")) {
    rec <- whep::build_detailed_trade(
      raw_trade = raw,
      reconcile_mirror = TRUE,
      reconcile_closure = cl
    )
    testthat::expect_null(attr(rec, ".internal.selfref"))
    testthat::expect_true(all(rec$value > 0))
    testthat::expect_true(all(rec$polity_code != rec$partner_polity_code))

    # Every directed export (A -> B) equals mirror import (B <- A).
    exp_tbl <- rec |>
      dplyr::filter(.data$element == "export") |>
      dplyr::select(
        "year",
        "item_cbs_code",
        "unit",
        exporter = "polity_code",
        importer = "partner_polity_code",
        exp_val = "value"
      )
    imp_tbl <- rec |>
      dplyr::filter(.data$element == "import") |>
      dplyr::select(
        "year",
        "item_cbs_code",
        "unit",
        importer = "polity_code",
        exporter = "partner_polity_code",
        imp_val = "value"
      )
    mirrors <- dplyr::full_join(
      exp_tbl,
      imp_tbl,
      by = c("year", "item_cbs_code", "unit", "exporter", "importer")
    )
    testthat::expect_false(anyNA(mirrors$exp_val))
    testthat::expect_false(anyNA(mirrors$imp_val))
    testthat::expect_equal(
      mirrors$exp_val,
      mirrors$imp_val,
      tolerance = 1e-10
    )

    # World balance holds per (year, item_cbs_code, unit).
    bal <- rec |>
      dplyr::summarise(
        exp_tot = sum(.data$value[.data$element == "export"]),
        imp_tot = sum(.data$value[.data$element == "import"]),
        .by = c("year", "item_cbs_code", "unit")
      )
    testthat::expect_equal(bal$exp_tot, bal$imp_tot, tolerance = 1e-10)

    # Share simplex holds per (year, polity_code, element, item_cbs_code, unit).
    sh <- rec |>
      dplyr::summarise(
        share_sum = sum(.data$country_share),
        .by = c("year", "polity_code", "element", "item_cbs_code", "unit")
      )
    testthat::expect_equal(sh$share_sum, rep(1, nrow(sh)), tolerance = 1e-12)

    # Unknown ("Z") and NA flags share equal default precision -> geometric mean.
    maize <- dplyr::filter(rec, .data$item_cbs_code == 2514)
    testthat::expect_equal(
      maize$value,
      rep(sqrt(80 * 125), 2L),
      tolerance = 1e-10
    )
  }
})

testthat::test_that("build_detailed_trade is idempotent and parity-exact across container types", {
  raw_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2019L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 600,
    2019L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 400
  )
  raw_dt <- data.table::as.data.table(raw_tbl)
  raw_dt_snap <- data.table::copy(raw_dt)
  raw_df <- as.data.frame(raw_tbl)

  cbs_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2019L, "AFG-1919-2025", 2511L,          1000,    NA_real_,
    2020L, "AFG-1919-2025", 2511L,          1200,    NA_real_
  )
  cbs_dt <- data.table::as.data.table(cbs_tbl)
  cbs_dt_snap <- data.table::copy(cbs_dt)

  for (ext_m in c("legacy", "classified")) {
    out_tbl <- whep::build_detailed_trade(
      raw_trade = raw_tbl,
      cbs = cbs_tbl,
      extend_time = TRUE,
      extend_method = ext_m
    )
    out_tbl_2 <- whep::build_detailed_trade(
      raw_trade = raw_tbl,
      cbs = cbs_tbl,
      extend_time = TRUE,
      extend_method = ext_m
    )
    out_dt <- whep::build_detailed_trade(
      raw_trade = raw_dt,
      cbs = cbs_dt,
      extend_time = TRUE,
      extend_method = ext_m
    )
    out_df <- whep::build_detailed_trade(
      raw_trade = raw_df,
      cbs = as.data.frame(cbs_tbl),
      extend_time = TRUE,
      extend_method = ext_m
    )

    testthat::expect_identical(out_tbl, out_tbl_2)
    testthat::expect_identical(out_dt, out_tbl)
    testthat::expect_identical(out_df, out_tbl)
    testthat::expect_s3_class(out_dt, "tbl_df")
    testthat::expect_null(attr(out_dt, ".internal.selfref"))
  }

  # Caller data.tables are never mutated.
  testthat::expect_identical(raw_dt, raw_dt_snap)
  testthat::expect_identical(cbs_dt, cbs_dt_snap)
})

testthat::test_that("build_detailed_trade mocks pin reader and propagates restricted provenance", {
  raw_pub <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2019L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 100
  )
  cbs_pub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2019L, "AFG-1919-2025", 2511L,          100,     NA_real_,
    2020L, "AFG-1919-2025", 2511L,          120,     NA_real_
  )
  r_tag <- tibble::tibble(data_access = "restricted")

  # Public mocked pin read via raw_trade = NULL.
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      testthat::expect_identical(alias, "faostat-trade-bilateral")
      raw_pub
    }
  )
  out_pub <- whep::build_detailed_trade()
  testthat::expect_equal(nrow(out_pub), 1L)
  testthat::expect_identical(whep::whep_data_access(out_pub), "unknown")
  testthat::expect_no_error(whep::whep_assert_publishable(out_pub))

  # Restricted mocked pin read propagates provenance.
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      whep::whep_carry_access(raw_pub, r_tag)
    }
  )
  out_pin_r <- whep::build_detailed_trade()
  testthat::expect_identical(whep::whep_data_access(out_pin_r), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_pin_r),
    class = "whep_restricted_publish"
  )

  # Restricted cbs propagates provenance even when raw_trade is unmarked.
  cbs_r <- whep::whep_carry_access(cbs_pub, r_tag)
  for (ext_m in c("legacy", "classified")) {
    out_cbs_r <- whep::build_detailed_trade(
      raw_trade = raw_pub,
      cbs = cbs_r,
      extend_time = TRUE,
      extend_method = ext_m
    )
    testthat::expect_identical(whep::whep_data_access(out_cbs_r), "restricted")
  }

  # Restricted raw_trade propagates through reconcile_mirror = TRUE and 0-row.
  raw_r <- whep::whep_carry_access(raw_pub, r_tag)
  out_rec_r <- whep::build_detailed_trade(
    raw_trade = raw_r,
    reconcile_mirror = TRUE
  )
  testthat::expect_identical(whep::whep_data_access(out_rec_r), "restricted")

  out_empty_r <- whep::build_detailed_trade(
    raw_trade = whep::whep_carry_access(raw_pub[0L, ], r_tag)
  )
  testthat::expect_equal(nrow(out_empty_r), 0L)
  testthat::expect_identical(whep::whep_data_access(out_empty_r), "restricted")
})

testthat::test_that("build_detailed_trade handles 0-row, empty CBS, NULL CBS, and min_share edges", {
  raw_one <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 100
  )
  cbs_one <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2020L, "AFG-1919-2025", 2511L,          100,     NA_real_
  )

  # 0-row raw_trade across all (reconcile_mirror x extend_method x coverage).
  for (rec in c(FALSE, TRUE)) {
    for (ext_m in c("legacy", "classified")) {
      for (cov in c("cbs_cells", "cbs_years")) {
        out0 <- whep::build_detailed_trade(
          raw_trade = raw_one[0L, ],
          cbs = cbs_one,
          extend_time = TRUE,
          extend_method = ext_m,
          method_time_coverage = cov,
          reconcile_mirror = rec
        )
        testthat::expect_s3_class(out0, "tbl_df")
        testthat::expect_identical(nrow(out0), 0L)
        testthat::expect_null(attr(out0, ".internal.selfref"))
        testthat::expect_type(out0$year, "integer")
        if (rec) {
          testthat::expect_true("method_trade_reconcile" %in% names(out0))
        }
        if (ext_m == "classified") {
          testthat::expect_true(all(
            c("status", "gap_position", "distance") %in% names(out0)
          ))
        }
      }
    }
  }

  # 0-row polity-keyed CBS keeps observed trade rows untouched.
  for (ext_m in c("legacy", "classified")) {
    out_ec <- whep::build_detailed_trade(
      raw_trade = raw_one,
      cbs = cbs_one[0L, ],
      extend_time = TRUE,
      extend_method = ext_m
    )
    testthat::expect_identical(nrow(out_ec), 1L)
    testthat::expect_identical(out_ec$year, 2020L)
    testthat::expect_equal(out_ec$country_share, 1)
  }

  # extend_time = TRUE with cbs = NULL aborts clearly.
  testthat::expect_error(
    whep::build_detailed_trade(
      raw_trade = raw_one,
      cbs = NULL,
      extend_time = TRUE
    ),
    "import.*export.*element"
  )

  # Legacy min_share > 1 prunes all partners cleanly into a 0-row tibble.
  out_pruned <- whep::build_detailed_trade(
    raw_trade = raw_one,
    cbs = cbs_one,
    min_share = 1.5,
    extend_time = TRUE,
    extend_method = "legacy"
  )
  testthat::expect_s3_class(out_pruned, "tbl_df")
  testthat::expect_identical(nrow(out_pruned), 0L)

  # Long-format CBS without a value column: cbs_cells keeps observed year
  # only, while cbs_years extends across the CBS year axis.
  cbs_noval <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,
    2019L, "AFG-1919-2025", 2511L,          "import",
    2020L, "AFG-1919-2025", 2511L,          "import"
  )
  out_nv_cells <- whep::build_detailed_trade(
    raw_trade = raw_one,
    cbs = cbs_noval,
    extend_time = TRUE,
    method_time_coverage = "cbs_cells"
  )
  out_nv_years <- whep::build_detailed_trade(
    raw_trade = raw_one,
    cbs = cbs_noval,
    extend_time = TRUE,
    method_time_coverage = "cbs_years"
  )
  testthat::expect_identical(out_nv_cells$year, 2020L)
  testthat::expect_setequal(out_nv_years$year, c(2019L, 2020L))
})

testthat::test_that("classified extend enforces exact gap thresholds and reporter lifespans", {
  # Exact max_extrap = 5 boundary (1985 dist=5 fills; 1984 dist=6 Unfilled;
  # 2016 dist=5 fills; 2017 dist=6 Unfilled) and exact max_interior_gap = 10
  # boundary (1990..2000 span=10 fills; 2000..2011 span=11 Unfilled), all
  # inside AFG/AGO/ARG polity lifespans (1975..2025).
  raw_bnd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    1990L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 600,
    1990L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 400,
    2000L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 400,
    2000L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 600,
    2011L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 800,
    2011L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 200
  )
  cbs_bnd <- tibble::tibble(
    year = c(1984L, 1985L, 1990L, 1995L, 2000L, 2005L, 2011L, 2016L, 2017L),
    polity_code = "AFG-1919-2025",
    item_cbs_code = 2511L,
    import = 1000,
    export = NA_real_
  )

  res_bnd <- whep::build_detailed_trade(
    raw_trade = raw_bnd,
    cbs = cbs_bnd,
    extend_time = TRUE,
    extend_method = "classified"
  )

  # Boundary inside limits: 1985 (dist 5), 1995 (span 10), 2016 (dist 5).
  y85 <- dplyr::filter(res_bnd, .data$year == 1985L) |>
    dplyr::arrange(.data$partner_polity_code)
  testthat::expect_equal(y85$country_share, c(0.6, 0.4), tolerance = 1e-12)
  testthat::expect_true(all(
    y85$source_country_share == "First value carried backwards"
  ))

  y95 <- dplyr::filter(res_bnd, .data$year == 1995L) |>
    dplyr::arrange(.data$partner_polity_code)
  testthat::expect_equal(y95$country_share, c(0.5, 0.5), tolerance = 1e-12)
  testthat::expect_true(all(
    y95$source_country_share == "Linear interpolation"
  ))

  y16 <- dplyr::filter(res_bnd, .data$year == 2016L) |>
    dplyr::arrange(.data$partner_polity_code)
  testthat::expect_equal(y16$country_share, c(0.8, 0.2), tolerance = 1e-12)
  testthat::expect_true(all(
    y16$source_country_share == "Last value carried forward"
  ))

  # Just past limits: 1984 (dist 6), 2005 (span 11), 2017 (dist 6) -> Unfilled.
  for (yr in c(1984L, 2005L, 2017L)) {
    sub <- dplyr::filter(res_bnd, .data$year == yr)
    testthat::expect_equal(nrow(sub), 2L)
    testthat::expect_true(all(is.na(sub$country_share)))
    testthat::expect_true(all(sub$source_country_share == "Unfilled"))
  }

  # Reporter lifespan exclusion: SSD-2011-2025 started in 2011, so 2010 is
  # excluded as not_applicable while 2011 (dist 1) is filled.
  raw_ssd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2012L, "SSD-2011-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 500
  )
  cbs_ssd <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2010L, "SSD-2011-2025", 2511L,          400,     NA_real_,
    2011L, "SSD-2011-2025", 2511L,          450,     NA_real_,
    2012L, "SSD-2011-2025", 2511L,          500,     NA_real_
  )
  res_ssd <- whep::build_detailed_trade(
    raw_trade = raw_ssd,
    cbs = cbs_ssd,
    extend_time = TRUE,
    extend_method = "classified"
  )
  testthat::expect_identical(sort(res_ssd$year), c(2011L, 2012L))
  testthat::expect_false(2010L %in% res_ssd$year)
})

testthat::test_that("reconcile_mirror exact closure composes with extend_time and rejects invalid values", {
  raw_unspec <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value, ~fao_flag,
    2019L, "ESP-1978-2025", "FRA-1958-2025",      15L,              "Export Quantity", "tonnes", 100,    "A",
    2019L, "FRA-1958-2025", "ESP-1978-2025",      15L,              "Import Quantity", "tonnes", 120,    "E",
    2019L, "ESP-1978-2025", "UNSPECIFIED",        15L,              "Export Quantity", "tonnes", 80,     "A",
    2019L, "DEU-1990-2025", "UNSPECIFIED",        15L,              "Import Quantity", "tonnes", 50,     "E"
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import,  ~export,
    2019L, "ESP-1978-2025", 2511L,          NA_real_, 180,
    2020L, "ESP-1978-2025", 2511L,          NA_real_, 200
  )

  for (ext_m in c("legacy", "classified")) {
    res <- whep::build_detailed_trade(
      raw_trade = raw_unspec,
      cbs = cbs,
      extend_time = TRUE,
      extend_method = ext_m,
      reconcile_mirror = TRUE,
      reconcile_closure = "exact"
    )
    testthat::expect_false("reconcile_residual" %in% res$element)
    testthat::expect_true(all(
      res$method_trade_reconcile == "ten_cate_stone_byron_exact"
    ))
    esp_2020 <- dplyr::filter(
      res,
      .data$year == 2020L,
      .data$polity_code == "ESP-1978-2025",
      .data$element == "export"
    )
    testthat::expect_equal(sum(esp_2020$country_share), 1, tolerance = 1e-12)
  }

  # Unknown partner polity keeps NA metadata rather than dropping the row.
  raw_unk <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2020L, "ESP-1978-2025", "UNSPECIFIED",        15L,              "Export Quantity", "tonnes", 80
  )
  out_unk <- whep::build_detailed_trade(raw_trade = raw_unk)
  testthat::expect_identical(nrow(out_unk), 1L)
  testthat::expect_true(is.na(out_unk$partner_polity_name))
  testthat::expect_true(is.na(out_unk$partner_polity_has_geometry))

  # NaN values drop cleanly; cancelling partner flows produce NA share.
  raw_nan <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", NaN
  )
  testthat::expect_identical(
    nrow(whep::build_detailed_trade(raw_trade = raw_nan)),
    0L
  )

  raw_cancel <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", -100,
    2020L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "tonnes", 100
  )
  out_cancel <- whep::build_detailed_trade(raw_trade = raw_cancel)
  testthat::expect_true(all(is.na(out_cancel$country_share)))

  # reconcile_mirror = TRUE rejects negative and Inf flows loudly.
  testthat::expect_error(
    whep::build_detailed_trade(
      raw_trade = raw_cancel,
      reconcile_mirror = TRUE
    ),
    "non-negative"
  )
  raw_inf <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", Inf
  )
  testthat::expect_error(
    whep::build_detailed_trade(raw_trade = raw_inf, reconcile_mirror = TRUE),
    "finite"
  )

  # Name-keyed raw_trade with Flag propagates precision into reconciliation.
  raw_name_rec <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item,   ~element,          ~unit,    ~value, ~Flag,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      "Wheat", "Import Quantity", "tonnes", 100,    "A",
    2020L, "ARG-1902-2025", "AFG-1919-2025",      "Wheat", "Export Quantity", "tonnes", 200,    "E"
  )
  testthat::expect_warning(
    res_nr <- whep::build_detailed_trade(
      raw_trade = raw_name_rec,
      reconcile_mirror = TRUE
    ),
    "by name"
  )
  wx <- 1 / 0.15^2
  wm <- 1 / 0.03^2
  expected_nr <- exp((wx * log(200) + wm * log(100)) / (wx + wm))
  testthat::expect_equal(res_nr$value, rep(expected_nr, 2L), tolerance = 1e-10)
})

# Mechanical bug regression tests (PR #2155 catalog) ---------------------------

testthat::test_that("mixed-type wide CBS flow columns melt without warnings", {
  raw <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2019L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 100
  )
  cbs_lgl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2019L, "AFG-1919-2025", 2511L,          100,     NA,
    2020L, "AFG-1919-2025", 2511L,          120,     NA
  )
  cbs_int <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2019L, "AFG-1919-2025", 2511L,          100.5,   0L,
    2020L, "AFG-1919-2025", 2511L,          120.5,   0L
  )
  cbs_dbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2019L, "AFG-1919-2025", 2511L,          100,     NA_real_,
    2020L, "AFG-1919-2025", 2511L,          120,     NA_real_
  )

  cells_lgl <- testthat::expect_no_warning(whep:::.cbs_flow_cells(cbs_lgl))
  cells_int <- testthat::expect_no_warning(whep:::.cbs_flow_cells(cbs_int))
  testthat::expect_type(cells_lgl$value, "double")
  testthat::expect_type(cells_int$value, "double")

  cbs_dt <- data.table::as.data.table(cbs_lgl)
  cbs_dt_snap <- data.table::copy(cbs_dt)
  for (ext_m in c("legacy", "classified")) {
    out_lgl <- testthat::expect_no_warning(whep::build_detailed_trade(
      raw_trade = raw,
      cbs = cbs_lgl,
      extend_time = TRUE,
      extend_method = ext_m
    ))
    out_dbl <- whep::build_detailed_trade(
      raw_trade = raw,
      cbs = cbs_dbl,
      extend_time = TRUE,
      extend_method = ext_m
    )
    out_dt <- testthat::expect_no_warning(whep::build_detailed_trade(
      raw_trade = raw,
      cbs = cbs_dt,
      extend_time = TRUE,
      extend_method = ext_m
    ))
    testthat::expect_identical(out_lgl, out_dbl)
    testthat::expect_identical(out_dt, out_dbl)
  }
  testthat::expect_identical(cbs_dt, cbs_dt_snap)
})

testthat::test_that("build_detailed_trade validates required raw_trade columns", {
  base_raw <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 100
  )

  # Missing unit must abort cleanly rather than silently returning 0 rows.
  testthat::expect_error(
    whep::build_detailed_trade(raw_trade = dplyr::select(base_raw, -"unit")),
    regexp = "unit",
    class = "rlang_error"
  )
  # Missing value, year, element, item, or geography abort via cli_abort.
  for (col in c("value", "year", "element")) {
    testthat::expect_error(
      whep::build_detailed_trade(
        raw_trade = dplyr::select(base_raw, -dplyr::all_of(col))
      ),
      regexp = col,
      class = "rlang_error"
    )
  }
  testthat::expect_error(
    whep::build_detailed_trade(
      raw_trade = dplyr::select(base_raw, -"item_code_trade")
    ),
    regexp = "item_code_trade|item",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_detailed_trade(
      raw_trade = dplyr::select(base_raw, -"partner_polity_code")
    ),
    regexp = "polity_code|area_code",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_detailed_trade(raw_trade = list(year = 2020L)),
    regexp = "data frame",
    class = "rlang_error"
  )
})

testthat::test_that("NA trade unit codes are reported explicitly instead of dropped by sort", {
  raw_na <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,        ~value,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", NA_character_, 100
  )
  raw_mix <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,        ~value,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", NA_character_, 100,
    2020L, "AFG-1919-2025", "AGO-1975-2025",      15L,              "Import Quantity", "No",          25
  )

  testthat::expect_warning(
    out_na <- whep::build_detailed_trade(raw_trade = raw_na),
    regexp = "NA",
    class = "whep_unhandled_trade_unit"
  )
  testthat::expect_identical(nrow(out_na), 0L)

  testthat::expect_error(
    whep::build_detailed_trade(
      raw_trade = raw_na,
      method_head_units = "abort"
    ),
    regexp = "NA",
    class = "whep_unhandled_trade_unit"
  )

  testthat::expect_warning(
    whep::build_detailed_trade(raw_trade = raw_mix),
    regexp = "No.*NA",
    class = "whep_unhandled_trade_unit"
  )
})

testthat::test_that("unbacked quantities with all-NA years report cleanly without Inf warnings", {
  raw_na_yr <- tibble::tribble(
    ~year,       ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    NA_integer_, "AFG-1919-2025", "ARG-1902-2025",      1293L,            "Export Quantity", "tonnes", 100
  )

  # Must emit only the whep_unbacked_mass_quantity warning, with no base
  # min/max warnings and no "Inf" span.
  testthat::expect_no_warning(
    out <- suppressWarnings(
      whep::build_detailed_trade(raw_trade = raw_na_yr),
      classes = "whep_unbacked_mass_quantity"
    )
  )
  testthat::expect_identical(nrow(out), 0L)

  testthat::expect_warning(
    whep::build_detailed_trade(raw_trade = raw_na_yr),
    regexp = "unknown years",
    class = "whep_unbacked_mass_quantity"
  )
  testthat::expect_error(
    whep::build_detailed_trade(
      raw_trade = raw_na_yr,
      method_unbacked_quantity = "abort"
    ),
    regexp = "unknown years",
    class = "whep_unbacked_mass_quantity"
  )
})

testthat::test_that("all-NA polity_code CBS does not crash with internal ..whep_code", {
  raw <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2020L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 100
  )
  cbs_na_pol <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~import, ~export,
    2019L, NA_character_, 2511L,         900,     NA_real_,
    2020L, NA_character_, 2511L,         1000,    NA_real_
  )

  out_cells <- whep::build_detailed_trade(
    raw_trade = raw,
    cbs = cbs_na_pol,
    extend_time = TRUE,
    method_time_coverage = "cbs_cells"
  )
  out_years <- whep::build_detailed_trade(
    raw_trade = raw,
    cbs = cbs_na_pol,
    extend_time = TRUE,
    method_time_coverage = "cbs_years"
  )
  testthat::expect_identical(out_cells$year, 2020L)
  testthat::expect_setequal(out_years$year, c(2019L, 2020L))

  # CBS missing all geography columns aborts cleanly naming geography columns.
  cbs_no_geo <- tibble::tribble(
    ~year, ~item_cbs_code, ~import, ~export,
    2020L, 2511L,          1000,    NA_real_
  )
  testthat::expect_error(
    whep::build_detailed_trade(
      raw_trade = raw,
      cbs = cbs_no_geo,
      extend_time = TRUE
    ),
    regexp = "polity_code|area_code",
    class = "rlang_error"
  )
})

testthat::test_that("build_detailed_trade validates min_share and boolean flags upfront", {
  raw <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,          ~unit,    ~value,
    2019L, "AFG-1919-2025", "ARG-1902-2025",      15L,              "Import Quantity", "tonnes", 100
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2019L, "AFG-1919-2025", 2511L,          100,     NA_real_,
    2020L, "AFG-1919-2025", 2511L,          120,     NA_real_
  )

  bad_shares <- list(
    NA_real_,
    NA,
    NaN,
    Inf,
    -Inf,
    -0.01,
    c(0.1, 0.2),
    numeric(0),
    "0.1",
    NULL
  )
  for (ms in bad_shares) {
    for (ext_m in c("legacy", "classified")) {
      testthat::expect_error(
        whep::build_detailed_trade(
          raw_trade = raw,
          cbs = cbs,
          min_share = ms,
          extend_time = TRUE,
          extend_method = ext_m
        ),
        regexp = "min_share",
        class = "rlang_error"
      )
    }
  }

  testthat::expect_error(
    whep::build_detailed_trade(raw_trade = raw, extend_time = NA),
    regexp = "extend_time",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_detailed_trade(raw_trade = raw, example = NA),
    regexp = "example",
    class = "rlang_error"
  )
})
