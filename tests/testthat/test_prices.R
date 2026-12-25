# Helper fixtures --------------------------------------------------------------

# Minimal FAOSTAT trade totals data. The .read_fao_trade() output has
# columns: year, item_trade, item_code_trade, unit, element, value
# (plus area_code, area from polity aggregation — not needed for prices
# since .compute_trade_prices aggregates globally).
.fake_trade_totals <- function() {
  data.table::data.table(
    year = rep(2020L, 4),
    item_trade = rep("Wheat", 4),
    item_code_trade = rep(15, 4),
    unit = c("kdollars", "tonnes", "kdollars", "tonnes"),
    element = c("import", "import", "export", "export"),
    value = c(500, 1000, 300, 600)
  )
}

# Pre-computed trade prices (the output of build_trade_prices)
.fake_trade_prices <- function() {
  data.table::data.table(
    year = c(2020L, 2020L),
    item_trade = c("Wheat", "Wheat"),
    item_code_trade = c(15, 15),
    element = c("import", "export"),
    kdollars = c(500, 300),
    tonnes = c(1000, 600),
    price = c(0.5, 0.5)
  )
}

# build_trade_prices tests -----------------------------------------------------

testthat::test_that("build_trade_prices computes price from raw data", {
  result <- build_trade_prices(raw_trade = .fake_trade_totals())

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_true(all(
    c(
      "year",
      "item_trade",
      "item_code_trade",
      "element",
      "kdollars",
      "tonnes",
      "price"
    ) %in%
      names(result)
  ))

  import_row <- result |> dplyr::filter(element == "import")
  testthat::expect_equal(import_row$price, 0.5)

  export_row <- result |> dplyr::filter(element == "export")
  testthat::expect_equal(export_row$price, 0.5)
})

testthat::test_that("build_trade_prices drops zero and NA values", {
  raw <- data.table::data.table(
    year = rep(2020L, 6),
    item_trade = rep("Wheat", 6),
    item_code_trade = rep(15, 6),
    unit = c("kdollars", "tonnes", "kdollars", "tonnes", "kdollars", "tonnes"),
    element = rep("import", 6),
    value = c(500, 1000, 0, 0, NA, NA)
  )

  result <- build_trade_prices(raw_trade = raw)

  # Only the first pair (500/1000) should contribute
  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$kdollars, 500)
  testthat::expect_equal(result$tonnes, 1000)
})

testthat::test_that("build_trade_prices aggregates across countries", {
  raw <- data.table::data.table(
    year = rep(2020L, 4),
    item_trade = rep("Wheat", 4),
    item_code_trade = rep(15, 4),
    unit = c("kdollars", "tonnes", "kdollars", "tonnes"),
    element = rep("export", 4),
    value = c(100, 200, 300, 800),
    area_code = c(2, 2, 9, 9)
  )

  result <- build_trade_prices(raw_trade = raw)

  testthat::expect_equal(result$kdollars, 400)
  testthat::expect_equal(result$tonnes, 1000)
  testthat::expect_equal(result$price, 0.4)
})

testthat::test_that("build_trade_prices filters non-quantity units", {
  raw <- data.table::data.table(
    year = rep(2020L, 3),
    item_trade = rep("Wheat", 3),
    item_code_trade = rep(15, 3),
    unit = c("kdollars", "tonnes", "heads"),
    element = rep("import", 3),
    value = c(500, 1000, 50)
  )

  result <- build_trade_prices(raw_trade = raw)

  # heads should be dropped — only kdollars and tonnes kept
  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$price, 0.5)
})

testthat::test_that("build_trade_prices standardises unit names", {
  raw <- data.table::data.table(
    year = rep(2020L, 2),
    item_trade = rep("Wheat", 2),
    item_code_trade = rep(15, 2),
    unit = c("1000 US$", "tonnes"),
    element = rep("export", 2),
    value = c(300, 600)
  )

  result <- build_trade_prices(raw_trade = raw)

  testthat::expect_equal(result$kdollars, 300)
  testthat::expect_equal(result$price, 0.5)
})

testthat::test_that("build_trade_prices returns empty when no monetary data", {
  # Only quantity rows, no "1000 US$" or "kdollars" — should produce 0 rows
  raw <- data.table::data.table(
    year = c(2020L),
    item_trade = c("Wheat"),
    item_code_trade = c(15),
    unit = c("tonnes"),
    element = c("import"),
    value = c(1000)
  )

  result <- build_trade_prices(raw_trade = raw)

  testthat::expect_equal(nrow(result), 0)
})

testthat::test_that("build_trade_prices handles 1000 USD unit variant", {
  raw <- data.table::data.table(
    year = rep(2020L, 2),
    item_trade = rep("Wheat", 2),
    item_code_trade = rep(15, 2),
    unit = c("1000 USD", "tonnes"),
    element = rep("export", 2),
    value = c(300, 600)
  )

  result <- build_trade_prices(raw_trade = raw)

  testthat::expect_equal(result$kdollars, 300)
  testthat::expect_equal(result$price, 0.5)
})

testthat::test_that("build_trade_prices keeps multiple items separate", {
  raw <- data.table::data.table(
    year = rep(2020L, 4),
    item_trade = c("Wheat", "Wheat", "Rice", "Rice"),
    item_code_trade = c(15, 15, 27, 27),
    unit = c("kdollars", "tonnes", "kdollars", "tonnes"),
    element = rep("export", 4),
    value = c(500, 1000, 200, 100)
  )

  result <- build_trade_prices(raw_trade = raw)

  testthat::expect_equal(nrow(result), 2)
  wheat <- result |> dplyr::filter(item_code_trade == 15)
  rice <- result |> dplyr::filter(item_code_trade == 27)
  testthat::expect_equal(wheat$price, 0.5)
  testthat::expect_equal(rice$price, 2.0)
})

testthat::test_that("build_trade_prices drops infinite prices", {
  raw <- data.table::data.table(
    year = rep(2020L, 2),
    item_trade = rep("Wheat", 2),
    item_code_trade = rep(15, 2),
    unit = c("kdollars", "tonnes"),
    element = rep("export", 2),
    value = c(500, 0)
  )

  # 0 tonnes rows are dropped as zero values, leaving no tonnes →
  # no price row after dcast
  result <- build_trade_prices(raw_trade = raw)

  testthat::expect_equal(nrow(result), 0)
})

# build_primary_prices tests ---------------------------------------------------

testthat::test_that("build_primary_prices uses export trade prices", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2020L, 2, "15", "tonnes", 5000,
    2020L, 9, "15", "tonnes", 3000
  )

  trade_prices <- .fake_trade_prices()

  result <- build_primary_prices(
    primary_prod = primary_prod,
    trade_prices = trade_prices
  )

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_true(all(
    c("year", "item_prod_code", "price") %in%
      names(result)
  ))

  # Should use export price (0.5)
  wheat <- result |> dplyr::filter(item_prod_code == "15")
  testthat::expect_equal(wheat$price, 0.5)
})

testthat::test_that("build_primary_prices returns one row per year/item", {
  # Regression test for issue #229: .compute_primary_prices used to merge
  # a `prod_bridge` lookup (item_prod, item_cbs_code from items_prod_full)
  # whose added columns were never used downstream. If that lookup were
  # ever non-unique on item_prod_code, the merge would silently fan out
  # duplicate (year, item_prod_code) rows. Assert the invariant directly,
  # independent of whether items_prod_full happens to be unique today.
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2020L, 2, "15", "tonnes", 5000,
    2020L, 9, "15", "tonnes", 3000,
    2020L, 2, "1807", "tonnes", 1000
  )

  trade_prices <- .fake_trade_prices()

  result <- build_primary_prices(
    primary_prod = primary_prod,
    trade_prices = trade_prices
  )

  key_counts <- result |>
    dplyr::count(year, item_prod_code)

  testthat::expect_true(all(key_counts$n == 1))
})

testthat::test_that("build_primary_prices falls back to production value", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2020L, 2, "15", "tonnes", 5000
  )

  # No trade prices for this item
  trade_prices <- data.table::data.table(
    year = integer(),
    item_trade = character(),
    item_code_trade = numeric(),
    element = character(),
    kdollars = numeric(),
    tonnes = numeric(),
    price = numeric()
  )

  # Value of production with FAOSTAT column names
  vop <- data.table::data.table(
    Item.Code = "15",
    Area.Code = 2L,
    Element = "Gross Production Value (constant 2014-2016 thousand US$)",
    Unit = "1000 US$",
    Year = 2020L,
    Value = 2500
  )

  result <- build_primary_prices(
    primary_prod = primary_prod,
    value_of_production = vop,
    trade_prices = trade_prices
  )

  wheat <- result |> dplyr::filter(item_prod_code == "15")
  testthat::expect_equal(wheat$price, 0.5)
})

testthat::test_that("build_primary_prices drops infinite production price", {
  # Zero production tonnage with a non-zero production value used to divide
  # out to Inf, which is non-NA and survived the `!is.na(price)` filter
  # (whep#166): the trade path already guards this with `!is.infinite()`,
  # the primary-production path did not.
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2020L, 2, "15", "tonnes", 0
  )

  trade_prices <- data.table::data.table(
    year = integer(),
    item_trade = character(),
    item_code_trade = numeric(),
    element = character(),
    kdollars = numeric(),
    tonnes = numeric(),
    price = numeric()
  )

  vop <- data.table::data.table(
    Item.Code = "15",
    Area.Code = 2L,
    Element = "Gross Production Value (constant 2014-2016 thousand US$)",
    Unit = "1000 US$",
    Year = 2020L,
    Value = 2500
  )

  result <- build_primary_prices(
    primary_prod = primary_prod,
    value_of_production = vop,
    trade_prices = trade_prices
  )

  testthat::expect_false(any(is.infinite(result$price)))
  testthat::expect_true(all(is.na(result$price) | is.finite(result$price)))
})

testthat::test_that("build_primary_prices prefers export over production", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2020L, 2, "15", "tonnes", 5000
  )

  trade_prices <- .fake_trade_prices()

  vop <- data.table::data.table(
    Item.Code = "15",
    Area.Code = 2L,
    Element = "Gross Production Value (constant 2014-2016 thousand US$)",
    Unit = "1000 US$",
    Year = 2020L,
    Value = 10000
  )

  result <- build_primary_prices(
    primary_prod = primary_prod,
    value_of_production = vop,
    trade_prices = trade_prices
  )

  wheat <- result |> dplyr::filter(item_prod_code == "15")
  # Export price is 0.5, production price would be 10000/5000=2.0
  # Should prefer export
  testthat::expect_equal(wheat$price, 0.5)
})

testthat::test_that("build_primary_prices handles space-separated VoP columns", {
  # Pin data has "Item Code" not "Item.Code"
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2020L, 2, "15", "tonnes", 5000
  )

  trade_prices <- data.table::data.table(
    year = integer(),
    item_trade = character(),
    item_code_trade = numeric(),
    element = character(),
    kdollars = numeric(),
    tonnes = numeric(),
    price = numeric()
  )

  vop <- data.table::data.table(
    `Item Code` = 15L,
    `Area Code` = 2L,
    Element = "Gross Production Value (constant 2014-2016 thousand US$)",
    Unit = "1000 US$",
    Year = 2020L,
    Value = 2500
  )

  result <- build_primary_prices(
    primary_prod = primary_prod,
    value_of_production = vop,
    trade_prices = trade_prices
  )

  wheat <- result |> dplyr::filter(item_prod_code == "15")
  testthat::expect_equal(wheat$price, 0.5)
})

testthat::test_that("build_primary_prices does not mutate caller's VoP", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2020L, 2, "15", "tonnes", 5000
  )

  trade_prices <- data.table::data.table(
    year = integer(),
    item_trade = character(),
    item_code_trade = numeric(),
    element = character(),
    kdollars = numeric(),
    tonnes = numeric(),
    price = numeric()
  )

  vop <- tibble::tribble(
    ~`Item Code`, ~`Area Code`, ~Element, ~Unit, ~Year, ~Value,
    15L, 2L,
    "Gross Production Value (constant 2014-2016 thousand US$)",
    "1000 US$", 2020L, 2500
  )

  original_names <- names(vop)

  build_primary_prices(
    primary_prod = primary_prod,
    value_of_production = vop,
    trade_prices = trade_prices
  )

  # Caller's tibble should be unchanged
  testthat::expect_equal(names(vop), original_names)
})

testthat::test_that("build_primary_prices VoP works on second call", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2020L, 2, "15", "tonnes", 5000
  )

  trade_prices <- data.table::data.table(
    year = integer(),
    item_trade = character(),
    item_code_trade = numeric(),
    element = character(),
    kdollars = numeric(),
    tonnes = numeric(),
    price = numeric()
  )

  vop <- tibble::tribble(
    ~`Item Code`, ~`Area Code`, ~Element, ~Unit, ~Year, ~Value,
    15L, 2L,
    "Gross Production Value (constant 2014-2016 thousand US$)",
    "1000 US$", 2020L, 2500
  )

  # Call twice with same vop — second call should not fail
  r1 <- build_primary_prices(
    primary_prod = primary_prod,
    value_of_production = vop,
    trade_prices = trade_prices
  )
  r2 <- build_primary_prices(
    primary_prod = primary_prod,
    value_of_production = vop,
    trade_prices = trade_prices
  )

  testthat::expect_equal(r1, r2)
})

testthat::test_that("build_primary_prices gap-fills missing years", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2018L, 2, "15", "tonnes", 5000,
    2019L, 2, "15", "tonnes", 5000,
    2020L, 2, "15", "tonnes", 5000
  )

  trade_prices <- data.table::data.table(
    year = c(2018L, 2020L),
    item_trade = c("Wheat", "Wheat"),
    item_code_trade = c(15, 15),
    element = c("export", "export"),
    kdollars = c(2500, 5000),
    tonnes = c(5000, 5000),
    price = c(0.5, 1.0)
  )

  result <- build_primary_prices(
    primary_prod = primary_prod,
    trade_prices = trade_prices
  )

  prices <- result |> dplyr::arrange(year) |> dplyr::pull(price)
  # 2018=0.5, 2020=1.0 → 2019 interpolated to 0.75
  testthat::expect_equal(prices, c(0.5, 0.75, 1.0))
})

# build_cbs_prices tests -------------------------------------------------------

testthat::test_that("build_cbs_prices computes prices from trade prices", {
  trade_prices <- data.table::data.table(
    year = c(2020L, 2020L),
    item_trade = c("Wheat", "Wheat"),
    item_code_trade = c(15, 15),
    element = c("import", "export"),
    kdollars = c(500, 300),
    tonnes = c(1000, 600),
    price = c(0.5, 0.5)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2511
  )

  result <- build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices
  )

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_true(all(
    c("year", "element", "item_cbs_code", "price") %in% names(result)
  ))

  # Wheat and products (2511) should have prices
  wheat <- result[result$item_cbs_code == 2511, ]
  testthat::expect_true(nrow(wheat) > 0)
  testthat::expect_true(all(wheat$price > 0))
})

testthat::test_that("build_cbs_prices adds residue prices", {
  trade_prices <- data.table::data.table(
    year = c(2020L, 2020L),
    item_trade = c("Wheat", "Wheat"),
    item_code_trade = c(15, 15),
    element = c("import", "export"),
    kdollars = c(500, 300),
    tonnes = c(1000, 600),
    price = c(0.5, 0.5)
  )

  # Wheat is Cereals → residue is "Straw"
  straw_code <- whep::items_full |>
    dplyr::filter(item_cbs == "Straw") |>
    dplyr::pull(item_cbs_code) |>
    unique()

  # The real CBS carries a row for the residue item too (produced
  # alongside the parent crop), so it must be listed here for its
  # estimated price to survive `.finalise_cbs_prices()` (#230).
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2511,
    2020L, 2, straw_code
  )

  result <- build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices,
    residue_price_factor = 0.1
  )

  if (length(straw_code) > 0) {
    straw <- result[result$item_cbs_code == straw_code, ]
    testthat::expect_true(nrow(straw) > 0)
  }
})

testthat::test_that("build_cbs_prices residue_price_factor scales prices", {
  trade_prices <- data.table::data.table(
    year = c(2020L),
    item_trade = c("Wheat"),
    item_code_trade = c(15),
    element = c("export"),
    kdollars = c(500),
    tonnes = c(1000),
    price = c(0.5)
  )

  straw_code <- whep::items_full |>
    dplyr::filter(.data$item_cbs == "Straw") |>
    dplyr::pull("item_cbs_code") |>
    unique()

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2,          2511,
    2020L, 2,          straw_code
  )

  result_low <- build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices,
    residue_price_factor = 0.1
  )
  result_high <- build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices,
    residue_price_factor = 0.5
  )

  straw_low <- result_low |>
    dplyr::filter(.data$item_cbs_code == straw_code, .data$element == "export")
  straw_high <- result_high |>
    dplyr::filter(.data$item_cbs_code == straw_code, .data$element == "export")

  testthat::expect_equal(nrow(straw_low), 1L)
  testthat::expect_equal(nrow(straw_high), 1L)
  testthat::expect_equal(straw_low$price, 0.05)
  testthat::expect_equal(straw_high$price, 0.25)
  testthat::expect_true(straw_high$price > straw_low$price)
})

testthat::test_that("build_cbs_prices adds proxy prices for missing items", {
  # Wheat trade price should generate Brans proxy at 0.2x
  trade_prices <- data.table::data.table(
    year = c(2020L),
    item_trade = c("Wheat"),
    item_code_trade = c(15),
    element = c("export"),
    kdollars = c(500),
    tonnes = c(1000),
    price = c(0.5)
  )

  brans_code <- 2111L
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2511,
    2020L, 2, brans_code
  )

  result <- build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices
  )

  brans <- result[result$item_cbs_code == brans_code, ]
  testthat::expect_true(nrow(brans) > 0)
})

testthat::test_that("build_cbs_prices handles Fibres category without duplication", {
  # Fibres has both Woody and Herbaceous in items_prod_full.
  # This caused a cartesian join before the fix.
  # Cotton lint (item_code_trade 767) maps to CBS code 2661
  trade_prices <- data.table::data.table(
    year = c(2020L, 2020L),
    item_trade = c("Cotton lint", "Cotton lint"),
    item_code_trade = c(767, 767),
    element = c("import", "export"),
    kdollars = c(1000, 800),
    tonnes = c(500, 400),
    price = c(2.0, 2.0)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2661
  )

  # Should not error from cartesian join
  result <- build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices
  )

  # Cotton lint (2661) should appear without duplicate rows per element
  cotton <- result |>
    dplyr::filter(item_cbs_code == 2661)
  cotton_per_elem <- cotton |>
    dplyr::count(year, element)
  testthat::expect_true(all(cotton_per_elem$n == 1))
})

testthat::test_that("build_cbs_prices multiple trade items aggregate to CBS", {
  # Trade codes 15 (Wheat) and 16 (Flour, wheat) both map to
  # CBS "Wheat and products" (2511)
  trade_prices <- data.table::data.table(
    year = c(2020L, 2020L),
    item_trade = c("Wheat", "Flour, wheat"),
    item_code_trade = c(15, 16),
    element = c("export", "export"),
    kdollars = c(500, 300),
    tonnes = c(1000, 600),
    price = c(0.5, 0.5)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2511
  )

  result <- build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices
  )

  wheat <- result |>
    dplyr::filter(item_cbs_code == 2511, element == "export")
  # Should have one row with aggregated price = (500+300)/(1000+600) = 0.5
  testthat::expect_equal(nrow(wheat), 1)
  testthat::expect_equal(wheat$price, 0.5)
})

testthat::test_that("build_cbs_prices proxy prefers original over estimated", {
  # Provide both Wheat (source for Brans proxy) AND direct Brans trade data
  trade_prices <- data.table::data.table(
    year = c(2020L, 2020L),
    item_trade = c("Wheat", "Bran, wheat"),
    item_code_trade = c(15, 17),
    element = c("export", "export"),
    kdollars = c(500, 100),
    tonnes = c(1000, 200),
    price = c(0.5, 0.5)
  )

  brans_code <- 2111L
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2511,
    2020L, 2, brans_code
  )

  result <- build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices
  )

  brans <- result |>
    dplyr::filter(item_cbs_code == brans_code, element == "export")

  # Bran, wheat maps to "Wheat and products" via cbs_trade_codes,
  # not directly to Brans. So proxy (from Wheat @ 0.2x) should be used.
  # The key point: no duplication from both original + estimated existing.
  testthat::expect_equal(nrow(brans), 1)
})

testthat::test_that("build_cbs_prices gap-fills prices across years", {
  trade_prices <- data.table::data.table(
    year = c(2018L, 2020L),
    item_trade = c("Wheat", "Wheat"),
    item_code_trade = c(15, 15),
    element = c("export", "export"),
    kdollars = c(500, 1000),
    tonnes = c(1000, 1000),
    price = c(0.5, 1.0)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2018L, 2, 2511,
    2019L, 2, 2511,
    2020L, 2, 2511
  )

  result <- build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices
  )

  wheat <- result |>
    dplyr::filter(item_cbs_code == 2511, element == "export") |>
    dplyr::arrange(year)

  testthat::expect_equal(nrow(wheat), 3)
  # 2019 should be interpolated: 0.75
  testthat::expect_equal(wheat$price, c(0.5, 0.75, 1.0))
})

# Palm kernel price estimation -------------------------------------------------

testthat::test_that("build_cbs_prices estimates palm kernel from palm oil ratio", {
  # Palm Oil (CBS 2577, trade code 257) has prices for 2018-2020.

  # Palm kernels (CBS 2562, trade code 256) only for 2019-2020.
  # The 2018 palm kernel price should be estimated via the ratio.
  trade_prices <- data.table::data.table(
    year = c(2018L, 2019L, 2020L, 2018L, 2019L, 2020L, 2019L, 2020L),
    item_trade = c(
      rep("Oil, palm", 3),
      rep("Oil, palm", 3),
      rep("Palm kernels", 2)
    ),
    item_code_trade = c(rep(257, 3), rep(257, 3), rep(256, 2)),
    element = c(
      rep("export", 3),
      rep("export", 3),
      rep("export", 2)
    ),
    kdollars = c(1000, 1200, 1100, 1000, 1200, 1100, 300, 350),
    tonnes = c(2000, 2000, 2000, 2000, 2000, 2000, 600, 700),
    price = c(0.5, 0.6, 0.55, 0.5, 0.6, 0.55, 0.5, 0.5)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2018L, 2, 2577,
    2019L, 2, 2577,
    2020L, 2, 2577,
    2018L, 2, 2562,
    2019L, 2, 2562,
    2020L, 2, 2562
  )

  # Oil palm has no Herb_Woody in items_prod_full, so its residues take
  # the herbaceous default and .warn_missing_crop_habit() reports it.
  testthat::expect_warning(
    result <- build_cbs_prices(cbs = cbs, trade_prices = trade_prices),
    "habit"
  )

  pk <- result |> dplyr::filter(item_cbs_code == 2562)
  # Palm kernels should have prices for all 3 years (2018 estimated)
  testthat::expect_true(nrow(pk) >= 3)
  testthat::expect_true(all(pk$price > 0))
})

testthat::test_that(".estimate_missing_prices keeps untouched element-years", {
  # Asymmetric gaps: import 2562 missing 2018-2019, export missing only
  # 2018. The buggy cross-product filter (year %in% . & element %in% .)
  # would also delete the genuine 2019 export price, which is not among
  # the estimated pairs. A keyed anti-join must preserve it.
  dt <- data.table::data.table(
    year = c(
      2018L,
      2019L,
      2020L,
      2018L,
      2019L,
      2020L,
      2019L,
      2020L,
      2020L
    ),
    item_cbs = c(
      rep("Palm Oil", 6),
      rep("Palm kernels", 3)
    ),
    item_cbs_code = c(rep(2577L, 6), rep(2562L, 3)),
    element = c(
      "export",
      "export",
      "export",
      "import",
      "import",
      "import",
      "export",
      "export",
      "import"
    ),
    tonnes = rep(1000, 9),
    kdollars = c(
      500,
      600,
      550,
      450,
      500,
      500,
      500,
      500,
      400
    ),
    price = c(
      0.5,
      0.6,
      0.55,
      0.45,
      0.5,
      0.5,
      0.5,
      0.5,
      0.4
    )
  )

  result <- .estimate_missing_prices(dt)

  # Genuine 2019 export palm-kernel price must survive untouched.
  kept <- result |>
    dplyr::filter(
      item_cbs_code == 2562L,
      element == "export",
      year == 2019L
    )
  testthat::expect_equal(nrow(kept), 1)
  testthat::expect_equal(kept$price, 0.5)

  # Estimation still fills the genuinely missing 2018 export price.
  estimated <- result |>
    dplyr::filter(
      item_cbs_code == 2562L,
      element == "export",
      year == 2018L
    )
  testthat::expect_equal(nrow(estimated), 1)
  testthat::expect_true(estimated$price > 0)
})

# Proxy price tests ------------------------------------------------------------

testthat::test_that("build_cbs_prices creates soy hulls proxy from soyabean cake", {
  # Trade code 238 (Cake, soybeans) maps to CBS "Soyabean Cake" (2590)
  # Proxy: Soyabean Cake -> Soy hulls (2103) at factor 0.1
  trade_prices <- data.table::data.table(
    year = c(2020L),
    item_trade = c("Cake, soybeans"),
    item_code_trade = c(238),
    element = c("export"),
    kdollars = c(5000),
    tonnes = c(10000),
    price = c(0.5)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2590,
    2020L, 2, 2103
  )

  result <- build_cbs_prices(cbs = cbs, trade_prices = trade_prices)

  soy_hulls <- result |>
    dplyr::filter(item_cbs_code == 2103, element == "export")
  testthat::expect_true(nrow(soy_hulls) > 0)
})

testthat::test_that("build_cbs_prices creates alcohol proxy from sugar", {
  # Trade code 162 (Sugar Raw Centrifugal) maps to
  # CBS "Sugar (Raw Equivalent)" (2542)
  # Proxy: Sugar -> Alcohol, Non-Food (2659) at factor 1.0
  trade_prices <- data.table::data.table(
    year = c(2020L),
    item_trade = c("Sugar Raw Centrifugal"),
    item_code_trade = c(162),
    element = c("export"),
    kdollars = c(2000),
    tonnes = c(5000),
    price = c(0.4)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2542,
    2020L, 2, 2659
  )

  result <- build_cbs_prices(cbs = cbs, trade_prices = trade_prices)

  alcohol <- result |>
    dplyr::filter(item_cbs_code == 2659, element == "export")
  testthat::expect_true(nrow(alcohol) > 0)
})

testthat::test_that("build_cbs_prices creates DDGS proxies", {
  # Trade code 654 (Dregs from brewing, distillation) maps to
  # CBS "DDGS" (2101)
  # Proxies: DDGS -> DDGS Barley (2102) and Cake, maize (2109)
  trade_prices <- data.table::data.table(
    year = c(2020L),
    item_trade = c("Dregs from brewing, distillation"),
    item_code_trade = c(654),
    element = c("export"),
    kdollars = c(1000),
    tonnes = c(2000),
    price = c(0.5)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2101,
    2020L, 2, 2102,
    2020L, 2, 2109
  )

  result <- build_cbs_prices(cbs = cbs, trade_prices = trade_prices)

  ddgs_barley <- result |>
    dplyr::filter(item_cbs_code == 2102, element == "export")
  cake_maize <- result |>
    dplyr::filter(item_cbs_code == 2109, element == "export")

  testthat::expect_true(nrow(ddgs_barley) > 0)
  testthat::expect_true(nrow(cake_maize) > 0)
})

testthat::test_that("build_cbs_prices adds sugar non-centrifugal proxy", {
  # Wheat -> Brans (0.2x), Sugar -> Sugar non-centrifugal (1.0x),
  # Rice -> Ricebran Oil (1.0x) via .add_proxy_prices
  trade_prices <- data.table::data.table(
    year = c(2020L, 2020L, 2020L),
    item_trade = c("Wheat", "Sugar Raw Centrifugal", "Rice"),
    item_code_trade = c(15, 162, 27),
    element = c("export", "export", "export"),
    kdollars = c(500, 2000, 300),
    tonnes = c(1000, 5000, 600),
    price = c(0.5, 0.4, 0.5)
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2511,
    2020L, 2, 2542,
    2020L, 2, 2807,
    2020L, 2, 2541,
    2020L, 2, 2581
  )

  result <- build_cbs_prices(cbs = cbs, trade_prices = trade_prices)

  sugar_nc <- result |>
    dplyr::filter(item_cbs_code == 2541, element == "export")
  ricebran <- result |>
    dplyr::filter(item_cbs_code == 2581, element == "export")

  testthat::expect_true(nrow(sugar_nc) > 0)
  testthat::expect_true(nrow(ricebran) > 0)
})

# Residue bucket mapping -------------------------------------------------------

# CBS codes of the three residue buckets in whep::items_full.
.straw_code <- 2105
.other_residues_code <- 2106
.firewood_code <- 2107

testthat::test_that(".residue_item_cbs routes cereals and pulses to straw", {
  testthat::expect_equal(
    whep:::.residue_item_cbs(
      c("Cereals", "Pulses"),
      c("Herbaceous", NA_character_)
    ),
    c("Straw", "Straw")
  )
})

testthat::test_that(".residue_item_cbs routes woody crops to firewood", {
  testthat::expect_equal(
    whep:::.residue_item_cbs("Fruits", "Woody"),
    "Firewood"
  )
})

testthat::test_that(".residue_item_cbs defaults a missing habit", {
  # A missing Herb_Woody used to make the nested fifelse() return NA,
  # which collapsed every such item into one dropped bucket (#228).
  testthat::expect_equal(
    whep:::.residue_item_cbs(
      c("Oilseeds", "Oilseeds", NA_character_),
      c("Herbaceous", NA_character_, NA_character_)
    ),
    rep("Other crop residues", 3)
  )
})

testthat::test_that("build_cbs_prices keeps residues of a habitless crop", {
  # Cottonseed (trade code 329, CBS 2559) is a primary crop whose
  # Herb_Woody is missing in items_prod_full, so its residues used to
  # vanish instead of feeding "Other crop residues" (2106).
  trade_prices <- data.table::data.table(
    year = 2020L,
    item_trade = "Cottonseed",
    item_code_trade = 329,
    element = "export",
    kdollars = 500,
    tonnes = 1000,
    price = 0.5
  )

  # The residue's own item code must also be a CBS item for that year, as
  # it would be in the real CBS (#230).
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2559,
    2020L, 2, .other_residues_code
  )

  testthat::expect_warning(
    result <- whep::build_cbs_prices(
      cbs = cbs,
      trade_prices = trade_prices,
      residue_price_factor = 0.1
    ),
    "habit"
  )

  residues <- result |>
    dplyr::filter(item_cbs_code == .other_residues_code)
  testthat::expect_equal(nrow(residues), 1)
  # Residue price is the product price scaled by residue_price_factor.
  testthat::expect_equal(residues$price, 0.05)
})

testthat::test_that("build_cbs_prices keeps residues of a woody crop", {
  # Cotton lint (trade code 767, CBS 2661) is Herbaceous, oranges
  # (trade code 490, CBS 2611) are Woody: each keeps its own bucket.
  trade_prices <- data.table::data.table(
    year = c(2020L, 2020L),
    item_trade = c("Cotton lint", "Oranges"),
    item_code_trade = c(767, 490),
    element = c("export", "export"),
    kdollars = c(1000, 400),
    tonnes = c(500, 2000),
    price = c(2.0, 0.2)
  )

  # The residue codes must also be CBS items for that year, as they
  # would be in the real CBS (#230).
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2661,
    2020L, 2, 2611,
    2020L, 2, .firewood_code,
    2020L, 2, .other_residues_code
  )

  result <- whep::build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices,
    residue_price_factor = 0.1
  )

  firewood <- result |>
    dplyr::filter(item_cbs_code == .firewood_code)
  other <- result |>
    dplyr::filter(item_cbs_code == .other_residues_code)

  testthat::expect_equal(firewood$price, 0.02)
  testthat::expect_equal(other$price, 0.2)
})

testthat::test_that("build_cbs_prices gives no residues to animal products", {
  # Bovine Meat (trade code 867, CBS 2731) bears no crop residue, so no
  # residue bucket may pick up its mass or value.
  trade_prices <- data.table::data.table(
    year = 2020L,
    item_trade = "Meat, cattle",
    item_code_trade = 867,
    element = "export",
    kdollars = 8000,
    tonnes = 2000,
    price = 4.0
  )

  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2, 2731
  )

  result <- whep::build_cbs_prices(
    cbs = cbs,
    trade_prices = trade_prices
  )

  buckets <- c(.straw_code, .other_residues_code, .firewood_code)
  testthat::expect_equal(
    nrow(dplyr::filter(result, item_cbs_code %in% buckets)),
    0
  )
})

testthat::test_that(".add_residue_prices warns on items with no CBS code", {
  # An item absent from whep::items_full loses its code in the final
  # bridge join and is dropped downstream; that must not be silent.
  dt <- data.table::data.table(
    year = 2020L,
    element = "export",
    item_cbs = "Not a WHEP item",
    item_cbs_code = 99999,
    tonnes = 1000,
    kdollars = 500,
    price = 0.5
  )

  testthat::expect_warning(
    whep:::.add_residue_prices(dt, residue_price_factor = 0.1),
    "no CBS item code"
  )
})

# Integration tests (example mode) --------------------------------------------

testthat::test_that("build_trade_prices example returns expected structure", {
  result <- build_trade_prices(example = TRUE)

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_named(
    result,
    c(
      "year",
      "item_trade",
      "item_code_trade",
      "element",
      "kdollars",
      "tonnes",
      "price"
    )
  )
  testthat::expect_equal(nrow(result), 10)
})

testthat::test_that("build_trade_prices example has valid content", {
  result <- build_trade_prices(example = TRUE)

  testthat::expect_true(all(result$element %in% c("import", "export")))
  testthat::expect_true(all(result$price > 0))
  testthat::expect_true(all(result$tonnes > 0))
  testthat::expect_true(all(result$kdollars > 0))
})

testthat::test_that("build_primary_prices example returns expected structure", {
  result <- build_primary_prices(example = TRUE)

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_named(result, c("year", "item_prod_code", "price"))
  testthat::expect_equal(nrow(result), 10)
  testthat::expect_true(all(result$price > 0))
})

testthat::test_that("build_cbs_prices example returns expected structure", {
  result <- build_cbs_prices(example = TRUE)

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_named(
    result,
    c("year", "element", "item_cbs_code", "price")
  )
  testthat::expect_equal(nrow(result), 10)
  testthat::expect_true(all(result$element %in% c("import", "export")))
  testthat::expect_true(all(result$price > 0))
})

# .finalise_cbs_prices() ------------------------------------------------------

testthat::test_that(".finalise_cbs_prices never extrapolates outside an item's own CBS years", {
  # Item 1 is a CBS item only in 2010. Item 2 is a CBS item only for
  # 2000-2005. Before #230 was fixed, `tidyr::complete()` crossed the
  # union of every year seen anywhere with every item, so item 1's
  # single 2000 price got extrapolated across 2000-2010 and item 2 got
  # extrapolated out to 2010 as well, i.e. years neither item ever had
  # in the CBS.
  cbs <- tibble::tribble(
      ~year, ~item_cbs_code,
      2010L, 1L,
      2000L, 2L,
      2001L, 2L,
      2002L, 2L,
      2003L, 2L,
      2004L, 2L,
      2005L, 2L
    )

  dt <- data.table::data.table(
    year = c(2000L, 2005L),
    element = c("export", "export"),
    item_cbs = c("A", "B"),
    item_cbs_code = c(1L, 2L),
    price = c(10, 20)
  )

  result <- whep:::.finalise_cbs_prices(dt, cbs)

  item1 <- result[result$item_cbs_code == 1L, ]
  item2 <- result[result$item_cbs_code == 2L, ]

  testthat::expect_equal(item1$year, 2010L)
  testthat::expect_setequal(item2$year, 2000:2005)
})

testthat::test_that(".finalise_cbs_prices still interpolates within an item's CBS years", {
  cbs <- tibble::tribble(
      ~year, ~item_cbs_code,
      2000L, 3L,
      2001L, 3L,
      2002L, 3L,
      2003L, 3L,
      2004L, 3L
    )

  dt <- data.table::data.table(
    year = c(2000L, 2004L),
    element = c("export", "export"),
    item_cbs = c("C", "C"),
    item_cbs_code = c(3L, 3L),
    price = c(10, 20)
  )

  result <- whep:::.finalise_cbs_prices(dt, cbs)
  result <- result[order(result$year), ]

  testthat::expect_equal(result$year, 2000:2004)
  testthat::expect_equal(result$price, seq(10, 20, by = 2.5))
})

# Policy 11: pure polity_code operation and parity (#1674) --------------------

testthat::test_that("build_primary_prices and build_cbs_prices run on pure polity_code with parity", {
  prod_leg <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit,    ~value,
    2020L, 2L,         "15",            "tonnes", 5000
  )
  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2020L, "AFG-1919-2025", "15",            "tonnes", 5000
  )
  empty_trade <- data.table::data.table(
    year = integer(),
    item_trade = character(),
    item_code_trade = numeric(),
    element = character(),
    kdollars = numeric(),
    tonnes = numeric(),
    price = numeric()
  )
  vop_leg <- tibble::tibble(
    Item.Code = "15",
    Area.Code = 2L,
    Element = "Gross Production Value (constant 2014-2016 thousand US$)",
    Unit = "1000 US$",
    Year = 2020L,
    Value = 2500
  )
  vop_pol <- tibble::tibble(
    item_prod_code = "15",
    polity_code = "AFG-1919-2025",
    element = "Gross Production Value (constant 2014-2016 thousand US$)",
    unit = "1000 US$",
    year = 2020L,
    value = 2500
  )

  res_leg <- whep::build_primary_prices(
    primary_prod = prod_leg,
    value_of_production = vop_leg,
    trade_prices = empty_trade
  )
  res_pol <- whep::build_primary_prices(
    primary_prod = prod_pol,
    value_of_production = vop_pol,
    trade_prices = empty_trade
  )
  testthat::expect_identical(res_pol, res_leg)
  testthat::expect_equal(res_pol$price, 0.5)

  cbs_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code,
    2020L, 2L,         2511L
  )
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code,
    2020L, "AFG-1919-2025", 2511L
  )
  tp <- .fake_trade_prices()
  testthat::expect_identical(
    whep::build_cbs_prices(cbs = cbs_pol, trade_prices = tp),
    whep::build_cbs_prices(cbs = cbs_leg, trade_prices = tp)
  )
})

# Bounded gapfilling and panel-model options -----------------------------------

.px_cereal_trade_fixture <- function() {
  # Four cereal trade items (Wheat 15, Barley 44, Maize 56, Oats 75) with
  # co-moving prices over 2015-2020; Wheat has a 2-year interior gap
  # (2017-2018) so monotone_cubic, kalman_llt, and ssm_peer are all active.
  yrs <- 2015L:2020L
  factor_yr <- c(1.0, 1.1, 1.4, 1.6, 1.5, 1.8)
  items <- tibble::tribble(
    ~item_trade, ~item_code_trade, ~base_p,
    "Wheat",     15,               0.30,
    "Barley",    44,               0.25,
    "Maize",     56,               0.22,
    "Oats",      75,               0.28
  )
  rows <- purrr::map(seq_len(nrow(items)), function(i) {
    keep_yr <- if (i == 1L) c(2015L, 2016L, 2019L, 2020L) else yrs
    p_vals <- items$base_p[[i]] * factor_yr[match(keep_yr, yrs)]
    data.table::data.table(
      year = keep_yr,
      item_trade = items$item_trade[[i]],
      item_code_trade = items$item_code_trade[[i]],
      element = "export",
      kdollars = p_vals * 1000,
      tonnes = 1000,
      price = p_vals
    )
  })
  data.table::rbindlist(rows)
}

testthat::test_that("build_primary_prices legacy defaults match explicit legacy and enforce max_gap, max_jump, breaks", {
  tp <- .px_cereal_trade_fixture()
  prod_df <- tidyr::expand_grid(
    year = 2015L:2020L,
    polity_code = "ESP-1939-2025",
    item_prod_code = c("15", "44", "56", "75"),
    unit = "tonnes",
    value = 5000
  )

  def_res <- whep::build_primary_prices(prod_df, trade_prices = tp)
  leg_res <- whep::build_primary_prices(
    prod_df,
    trade_prices = tp,
    imputation_method = "legacy",
    max_gap = Inf,
    max_jump = Inf,
    breaks = NULL,
    include_uncertainty = FALSE
  )
  testthat::expect_identical(def_res, leg_res)
  testthat::expect_identical(
    names(def_res),
    c("year", "item_prod_code", "price")
  )

  # Wheat has a 2-year gap (2017-2018); max_gap = 1 leaves it unfilled.
  g1 <- whep::build_primary_prices(prod_df, trade_prices = tp, max_gap = 1)
  w_g1 <- g1$year[g1$item_prod_code == "15"]
  testthat::expect_identical(sort(w_g1), c(2015L, 2016L, 2019L, 2020L))

  # max_gap = 2 fills the 2-year gap.
  g2 <- whep::build_primary_prices(prod_df, trade_prices = tp, max_gap = 2)
  testthat::expect_identical(
    sort(g2$year[g2$item_prod_code == "15"]),
    2015L:2020L
  )

  # breaks = 2018 blocks bridging across 2018 (each side carries within its own
  # regime, wait: 2017 gets carried forward from 2016 and 2018 carried back
  # from 2019, never linearly interpolated across 2018!).
  brk <- whep::build_primary_prices(prod_df, trade_prices = tp, breaks = 2018)
  w_brk <- dplyr::arrange(
    dplyr::filter(brk, .data$item_prod_code == "15"),
    .data$year
  )
  testthat::expect_equal(
    w_brk$price[w_brk$year == 2017L],
    w_brk$price[w_brk$year == 2016L]
  )
  testthat::expect_equal(
    w_brk$price[w_brk$year == 2018L],
    w_brk$price[w_brk$year == 2019L]
  )

  # max_jump = 2 blocks interpolation across a 5x jump on Wheat.
  tp_jmp <- data.table::copy(tp)
  tp_jmp[item_code_trade == 15 & year >= 2019L, price := price * 5]
  jmp_res <- whep::build_primary_prices(
    prod_df,
    trade_prices = tp_jmp,
    max_jump = 2
  )
  testthat::expect_identical(
    sort(jmp_res$year[jmp_res$item_prod_code == "15"]),
    c(2015L, 2016L, 2019L, 2020L)
  )
})

testthat::test_that("build_primary_prices panel methods preserve observed prices and expose opt-in uncertainty", {
  tp <- .px_cereal_trade_fixture()
  prod_df <- tidyr::expand_grid(
    year = 2015L:2020L,
    polity_code = "ESP-1939-2025",
    item_prod_code = c("15", "44", "56", "75"),
    unit = "tonnes",
    value = 5000
  )
  obs_wheat <- tp[item_code_trade == 15][order(year)]

  for (m in c("monotone_cubic", "kalman_llt", "ssm_peer")) {
    res <- whep::build_primary_prices(
      prod_df,
      trade_prices = tp,
      imputation_method = m,
      include_uncertainty = TRUE
    )
    testthat::expect_true(all(
      c(
        "year",
        "item_prod_code",
        "price",
        "imputation_status",
        "value_sd_log",
        "value_lower",
        "value_upper"
      ) %in%
        names(res)
    ))
    w <- dplyr::arrange(
      dplyr::filter(res, .data$item_prod_code == "15"),
      .data$year
    )
    testthat::expect_identical(w$year, 2015L:2020L)
    # Policy 8: observed prices are never modified.
    w_obs <- dplyr::filter(w, .data$year %in% obs_wheat$year)
    testthat::expect_equal(w_obs$price, obs_wheat$price)
    testthat::expect_true(all(w_obs$imputation_status == "observed"))
    w_imp <- dplyr::filter(w, .data$year %in% c(2017L, 2018L))
    testthat::expect_true(all(w_imp$imputation_status == "imputed"))
    testthat::expect_true(all(w_imp$price > 0))
    if (m %in% c("kalman_llt", "ssm_peer")) {
      testthat::expect_true(all(
        is.finite(w_imp$value_sd_log) & w_imp$value_sd_log > 0
      ))
      testthat::expect_true(all(
        w_imp$value_lower < w_imp$price & w_imp$price < w_imp$value_upper
      ))
    }
  }

  # Panel methods also respect max_gap and max_jump.
  tp_jmp <- data.table::copy(tp)
  tp_jmp[item_code_trade == 15 & year >= 2019L, price := price * 6]
  kl_jmp <- whep::build_primary_prices(
    prod_df,
    trade_prices = tp_jmp,
    imputation_method = "kalman_llt",
    max_jump = 2
  )
  testthat::expect_identical(
    sort(kl_jmp$year[kl_jmp$item_prod_code == "15"]),
    c(2015L, 2016L, 2019L, 2020L)
  )
})

testthat::test_that("build_cbs_prices supports bounded guards, panel methods, palm-kernel bounds, and opt-in uncertainty", {
  tp <- .px_cereal_trade_fixture()
  cbs_df <- tidyr::expand_grid(
    year = 2015L:2020L,
    polity_code = "ESP-1939-2025",
    item_cbs_code = c(2511L, 2513L, 2514L, 2516L)
  )

  # Bitwise legacy parity on default arguments.
  def_res <- whep::build_cbs_prices(cbs = cbs_df, trade_prices = tp)
  leg_res <- whep::build_cbs_prices(
    cbs = cbs_df,
    trade_prices = tp,
    imputation_method = "legacy",
    max_gap = Inf,
    max_jump = Inf,
    breaks = NULL,
    include_uncertainty = FALSE
  )
  testthat::expect_identical(def_res, leg_res)
  testthat::expect_identical(
    names(def_res),
    c("year", "element", "item_cbs_code", "price")
  )

  # max_gap = 1 leaves the 2-year interior gap (2017-2018) on Wheat (2511) NA.
  g1 <- whep::build_cbs_prices(cbs = cbs_df, trade_prices = tp, max_gap = 1)
  w_g1 <- dplyr::filter(g1, .data$item_cbs_code == 2511L)
  testthat::expect_true(all(is.na(w_g1$price[w_g1$year %in% c(2017L, 2018L)])))
  testthat::expect_true(all(
    !is.na(w_g1$price[!w_g1$year %in% c(2017L, 2018L)])
  ))

  # Panel methods fill Wheat (2511) interior gap, keep observed untouched, and
  # emit Policy 8 uncertainty when requested.
  obs_w <- dplyr::filter(
    def_res,
    .data$item_cbs_code == 2511L,
    .data$year %in% c(2015L, 2016L, 2019L, 2020L)
  ) |>
    dplyr::arrange(.data$year)
  for (m in c("monotone_cubic", "kalman_llt", "ssm_peer")) {
    out <- whep::build_cbs_prices(
      cbs = cbs_df,
      trade_prices = tp,
      imputation_method = m,
      include_uncertainty = TRUE
    )
    w <- dplyr::arrange(
      dplyr::filter(out, .data$item_cbs_code == 2511L),
      .data$year
    )
    testthat::expect_equal(
      w$price[w$year %in% obs_w$year],
      obs_w$price
    )
    testthat::expect_true(all(
      w$imputation_status[w$year %in% obs_w$year] == "observed"
    ))
    w_imp <- dplyr::filter(w, .data$year %in% c(2017L, 2018L))
    testthat::expect_true(all(w_imp$imputation_status == "imputed"))
    testthat::expect_true(all(w_imp$price > 0))
    if (m %in% c("kalman_llt", "ssm_peer")) {
      testthat::expect_true(all(
        is.finite(w_imp$value_sd_log) & w_imp$value_sd_log > 0
      ))
      testthat::expect_true(all(
        w_imp$value_lower < w_imp$price & w_imp$price < w_imp$value_upper
      ))
    }
  }

  # Palm kernel (2562) / Palm oil (2577) ratio back-fill respects max_gap and
  # breaks under both legacy and panel methods.
  pk_dt <- data.table::data.table(
    year = c(2017L, 2018L, 2019L, 2020L, 2019L, 2020L),
    item_cbs = c(rep("Palm Oil", 4L), rep("Palm kernels", 2L)),
    item_cbs_code = c(rep(2577L, 4L), rep(2562L, 2L)),
    element = rep("export", 6L),
    tonnes = rep(1000, 6L),
    kdollars = c(480, 500, 600, 550, 300, 275),
    price = c(0.48, 0.50, 0.60, 0.55, 0.30, 0.275)
  )
  pk_b1 <- whep:::.estimate_missing_prices(
    pk_dt,
    gap_opts = list(
      method = "legacy",
      max_gap = 1,
      max_jump = Inf,
      breaks = NULL,
      include_uncertainty = FALSE
    )
  )
  pk_yrs <- sort(pk_b1$year[pk_b1$item_cbs_code == 2562L])
  # 2018 is 1 year before 2019 (filled); 2017 is 2 years before 2019 (blocked).
  testthat::expect_identical(pk_yrs, c(2018L, 2019L, 2020L))

  pk_brk <- whep:::.estimate_missing_prices(
    pk_dt,
    gap_opts = list(
      method = "kalman_llt",
      max_gap = Inf,
      max_jump = Inf,
      breaks = 2019,
      include_uncertainty = FALSE
    )
  )
  # Break at 2019 blocks back-filling into 2017-2018; observed 2019-2020 kept.
  testthat::expect_identical(
    sort(pk_brk$year[pk_brk$item_cbs_code == 2562L]),
    c(2019L, 2020L)
  )
  testthat::expect_equal(
    pk_brk$price[pk_brk$item_cbs_code == 2562L & pk_brk$year == 2019L],
    0.30
  )

  # Validation errors abort cleanly.
  testthat::expect_error(
    whep::build_cbs_prices(cbs = cbs_df, trade_prices = tp, max_gap = -2)
  )
  testthat::expect_error(
    whep::build_primary_prices(
      tibble::tibble(
        year = 2020L,
        polity_code = "ESP-1939-2025",
        item_prod_code = "15",
        unit = "tonnes",
        value = 100
      ),
      trade_prices = tp,
      imputation_method = "bogus"
    )
  )

  # 3-anchor constant price series does not crash under kalman_llt.
  tp_const3 <- data.table::data.table(
    year = c(2017L, 2018L, 2019L),
    item_trade = rep("Wheat", 3L),
    item_code_trade = rep(15, 3L),
    element = rep("export", 3L),
    kdollars = rep(500, 3L),
    tonnes = rep(1000, 3L),
    price = rep(0.5, 3L)
  )
  cbs_const3 <- tibble::tibble(
    year = 2016L:2020L,
    polity_code = "ESP-1939-2025",
    item_cbs_code = 2511L
  )
  res_c3 <- whep::build_cbs_prices(
    cbs = cbs_const3,
    trade_prices = tp_const3,
    imputation_method = "kalman_llt",
    include_uncertainty = TRUE
  )
  testthat::expect_equal(res_c3$price, rep(0.5, 5L), tolerance = 1e-6)
  testthat::expect_true(all(is.finite(res_c3$value_sd_log)))

  # Must match direct kalman_llt uncertainty rather than silently falling back
  # to ssm_local after whep#1786 fixed 3-anchor variance in R/panel_model.R.
  px_ref <- tibble::tibble(
    item_cbs_code = 2511L,
    element = "export",
    year = 2016L:2020L,
    price = c(NA_real_, 0.5, 0.5, 0.5, NA_real_)
  )
  direct_px <- whep::impute_whep_panel(
    px_ref,
    price,
    time_col = year,
    .by = c("item_cbs_code", "element"),
    method = "kalman_llt",
    options = list(denoise_observed = FALSE, beyond_cap = "leave_open")
  )
  imp_idx <- res_c3$year %in% c(2016L, 2020L)
  testthat::expect_equal(
    res_c3$value_sd_log[imp_idx],
    direct_px$sd_log[direct_px$year %in% c(2016L, 2020L)],
    tolerance = 1e-8
  )
})

testthat::test_that("build_primary_prices and build_cbs_prices handle zero-row inputs cleanly with typed Policy 8 columns", {
  empty_prod <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = character(),
    unit = character(),
    value = numeric()
  )
  empty_cbs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer()
  )
  nonempty_cbs <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1939-2025",
    item_cbs_code = 2511L
  )
  empty_tp <- data.table::data.table(
    year = integer(),
    item_trade = character(),
    item_code_trade = numeric(),
    element = character(),
    kdollars = numeric(),
    tonnes = numeric(),
    price = numeric()
  )

  for (m in c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer")) {
    p_lean <- whep::build_primary_prices(
      empty_prod,
      trade_prices = empty_tp,
      imputation_method = m,
      include_uncertainty = FALSE
    )
    testthat::expect_identical(nrow(p_lean), 0L)
    testthat::expect_identical(
      names(p_lean),
      c("year", "item_prod_code", "price")
    )

    p_unc <- whep::build_primary_prices(
      empty_prod,
      trade_prices = empty_tp,
      imputation_method = m,
      include_uncertainty = TRUE
    )
    testthat::expect_identical(nrow(p_unc), 0L)
    testthat::expect_true(is.character(p_unc$imputation_status))
    testthat::expect_true(is.double(p_unc$value_sd_log))
    testthat::expect_true(is.double(p_unc$value_lower))
    testthat::expect_true(is.double(p_unc$value_upper))

    for (cbs_in in list(empty_cbs, nonempty_cbs)) {
      c_lean <- whep::build_cbs_prices(
        cbs = cbs_in,
        trade_prices = empty_tp,
        imputation_method = m,
        include_uncertainty = FALSE
      )
      testthat::expect_identical(nrow(c_lean), 0L)
      testthat::expect_identical(
        names(c_lean),
        c("year", "element", "item_cbs_code", "price")
      )

      c_unc <- whep::build_cbs_prices(
        cbs = cbs_in,
        trade_prices = empty_tp,
        imputation_method = m,
        include_uncertainty = TRUE
      )
      testthat::expect_identical(nrow(c_unc), 0L)
      testthat::expect_true(is.character(c_unc$imputation_status))
      testthat::expect_true(is.double(c_unc$value_sd_log))
      testthat::expect_true(is.double(c_unc$value_lower))
      testthat::expect_true(is.double(c_unc$value_upper))
    }
  }
})

testthat::test_that("price builders preserve caller immutability, provenance, and clean tibble attrs", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )

  # build_trade_prices accepts tibble and data.table without mutating caller
  raw_tbl <- tibble::as_tibble(.fake_trade_totals())
  raw_dt <- data.table::copy(.fake_trade_totals())
  raw_dt_snap <- data.table::copy(raw_dt)
  r_raw <- whep::whep_carry_access(raw_dt, tag)

  tp_tbl <- suppressMessages(whep::build_trade_prices(raw_trade = raw_tbl))
  tp_dt <- suppressMessages(whep::build_trade_prices(raw_trade = r_raw))
  testthat::expect_identical(raw_dt, raw_dt_snap)
  testthat::expect_false(data.table::is.data.table(raw_tbl))
  testthat::expect_true(inherits(tp_dt, "whep_restricted_tbl"))
  testthat::expect_null(attr(tp_tbl, ".internal.selfref"))
  testthat::expect_null(attr(tp_dt, ".internal.selfref"))
  testthat::expect_equal(tp_tbl$price, tp_dt$price)

  # build_primary_prices does not convert caller's tibble to data.table
  pp_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2020L, "ESP-1939-2025", "15",            "tonnes", 5000
  )
  pp_cls <- class(pp_tbl)
  r_pp <- whep::whep_carry_access(pp_tbl, tag)
  res_pp <- suppressMessages(whep::build_primary_prices(
    primary_prod = r_pp,
    trade_prices = tp_tbl
  ))
  testthat::expect_identical(class(pp_tbl), pp_cls)
  testthat::expect_false(data.table::is.data.table(pp_tbl))
  testthat::expect_true(inherits(res_pp, "whep_restricted_tbl"))
  testthat::expect_null(attr(res_pp, ".internal.selfref"))

  # build_cbs_prices does not convert caller's tibble to data.table
  cbs_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code,
    2020L, "ESP-1939-2025", 2511L
  )
  cbs_cls <- class(cbs_tbl)
  r_cbs <- whep::whep_carry_access(cbs_tbl, tag)
  res_cbs <- suppressMessages(whep::build_cbs_prices(
    cbs = r_cbs,
    trade_prices = tp_tbl
  ))
  testthat::expect_identical(class(cbs_tbl), cbs_cls)
  testthat::expect_false(data.table::is.data.table(cbs_tbl))
  testthat::expect_true(inherits(res_cbs, "whep_restricted_tbl"))
  testthat::expect_null(attr(res_cbs, ".internal.selfref"))
})

# Invariant audit and mechanical regression suite ------------------------------

testthat::test_that("build_trade_prices sums mixed USD unit aliases without dcast length fallback", {
  raw <- tibble::tibble(
    year = rep(2020L, 4L),
    item_trade = rep("Wheat", 4L),
    item_code_trade = rep(15, 4L),
    unit = c("1000 USD", "1000 US$", "kdollars", "tonnes"),
    element = rep("export", 4L),
    value = c(200, 300, 100, 1000)
  )

  res <- testthat::expect_no_warning(
    suppressMessages(whep::build_trade_prices(raw_trade = raw))
  )
  testthat::expect_identical(nrow(res), 1L)
  testthat::expect_equal(res$kdollars, 600)
  testthat::expect_equal(res$tonnes, 1000)
  testthat::expect_equal(res$price, 0.6)
})

testthat::test_that("price sums avoid 32-bit integer overflow warnings", {
  raw_int <- tibble::tibble(
    year = rep(2020L, 4L),
    item_trade = rep("Wheat", 4L),
    item_code_trade = rep(15, 4L),
    unit = c("kdollars", "kdollars", "tonnes", "tonnes"),
    element = rep("export", 4L),
    value = c(2000000000L, 2000000000L, 2000000000L, 2000000000L)
  )
  tp_res <- testthat::expect_no_warning(
    suppressMessages(whep::build_trade_prices(raw_trade = raw_int))
  )
  testthat::expect_equal(tp_res$kdollars, 4e9)
  testthat::expect_equal(tp_res$tonnes, 4e9)
  testthat::expect_equal(tp_res$price, 1)

  pp_int <- tibble::tibble(
    year = c(2020L, 2020L),
    polity_code = c("ESP-1939-2025", "FRA-1945-2025"),
    item_prod_code = c("15", "15"),
    unit = c("tonnes", "tonnes"),
    value = c(2000000000L, 2000000000L)
  )
  vop_int <- tibble::tibble(
    item_prod_code = c("15", "15"),
    polity_code = c("ESP-1939-2025", "FRA-1945-2025"),
    element = rep(
      "Gross Production Value (constant 2014-2016 thousand US$)",
      2L
    ),
    unit = rep("1000 US$", 2L),
    year = c(2020L, 2020L),
    value = c(1000000000L, 1000000000L)
  )
  empty_tp <- tibble::tibble(
    year = integer(),
    item_trade = character(),
    item_code_trade = numeric(),
    element = character(),
    kdollars = numeric(),
    tonnes = numeric(),
    price = numeric()
  )
  pp_res <- testthat::expect_no_warning(
    suppressMessages(whep::build_primary_prices(
      primary_prod = pp_int,
      value_of_production = vop_int,
      trade_prices = empty_tp
    ))
  )
  testthat::expect_equal(pp_res$price, 0.5)

  res_dt <- data.table::data.table(
    year = c(2020L, 2020L),
    element = c("export", "export"),
    item_cbs = c("Wheat and products", "Barley and products"),
    item_cbs_code = c(2511, 2513),
    tonnes = c(2000000000L, 2000000000L),
    kdollars = c(1000000000L, 1000000000L),
    price = c(0.5, 0.5)
  )
  res_out <- testthat::expect_no_warning(
    suppressMessages(whep:::.add_residue_prices(res_dt, 0.1))
  )
  straw <- res_out[res_out$item_cbs == "Straw", ]
  testthat::expect_equal(straw$tonnes, 4e9)
  testthat::expect_equal(straw$price, 0.05)
})

testthat::test_that("build_trade_prices rejects Inf, NaN, and negative/zero denominator rows", {
  raw_bad <- tibble::tribble(
    ~year, ~item_trade, ~item_code_trade, ~unit,      ~element, ~value,
    2020L, "Wheat",     15,               "kdollars", "export", 500,
    2020L, "Wheat",     15,               "tonnes",   "export", Inf,
    2020L, "Barley",    44,               "kdollars", "export", -500,
    2020L, "Barley",    44,               "tonnes",   "export", 1000,
    2020L, "Maize",     56,               "kdollars", "export", 500,
    2020L, "Maize",     56,               "tonnes",   "export", -1000,
    2020L, "Oats",      75,               "kdollars", "export", Inf,
    2020L, "Oats",      75,               "tonnes",   "export", 1000,
    2020L, "Rice",      27,               "kdollars", "export", 300,
    2020L, "Rice",      27,               "tonnes",   "export", 600
  )

  res <- suppressMessages(whep::build_trade_prices(raw_trade = raw_bad))
  testthat::expect_identical(nrow(res), 1L)
  testthat::expect_identical(res$item_trade, "Rice")
  testthat::expect_true(all(is.finite(res$price) & res$price > 0))
  testthat::expect_equal(res$price, res$kdollars / res$tonnes)
})

testthat::test_that("build_primary_prices guards Inf/NaN/negative trade, production, and VoP values", {
  pp <- tibble::tibble(
    year = c(2019L, 2020L, 2021L),
    polity_code = rep("ESP-1939-2025", 3L),
    item_prod_code = rep("15", 3L),
    unit = rep("tonnes", 3L),
    value = c(5000, Inf, 5000)
  )
  tp_inf <- tibble::tibble(
    year = c(2019L, 2020L),
    item_trade = c("Wheat", "Wheat"),
    item_code_trade = c(15, 15),
    element = c("export", "export"),
    kdollars = c(500, -100),
    tonnes = c(0, 100),
    price = c(Inf, -1)
  )
  vop <- tibble::tibble(
    item_prod_code = rep("15", 3L),
    polity_code = rep("ESP-1939-2025", 3L),
    element = rep(
      "Gross Production Value (constant 2014-2016 thousand US$)",
      3L
    ),
    unit = rep("1000 US$", 3L),
    year = c(2019L, 2020L, 2021L),
    value = c(2500, 3000, Inf)
  )

  res <- suppressMessages(whep::build_primary_prices(
    primary_prod = pp,
    value_of_production = vop,
    trade_prices = tp_inf
  ))
  testthat::expect_true(all(is.finite(res$price) & res$price >= 0))
  # 2019 falls back cleanly from Inf trade price to VoP = 2500 / 5000 = 0.5
  # 2020 (Inf production) and 2021 (Inf VoP) are carried forward from 2019
  res <- dplyr::arrange(res, .data$year)
  testthat::expect_equal(res$price, c(0.5, 0.5, 0.5))
})

testthat::test_that("build_cbs_prices handles NaN, Inf, NA, and negative trade inputs across all methods", {
  tp_bad <- tibble::tribble(
    ~year, ~item_trade, ~item_code_trade, ~element, ~kdollars, ~tonnes, ~price,
    2018L, "Wheat",     15,               "export", 0,         0,       NaN,
    2019L, "Wheat",     15,               "export", NA_real_,  NA_real_, NA_real_,
    2020L, "Wheat",     15,               "export", 500,       1000,    0.5,
    2020L, "Barley",    44,               "export", 500,       Inf,     0,
    2020L, "Maize",     56,               "export", -500,      1000,    -0.5
  )
  cbs <- tibble::tibble(
    year = c(2018L, 2019L, 2020L, 2020L, 2020L),
    polity_code = rep("ESP-1939-2025", 5L),
    item_cbs_code = c(2511L, 2511L, 2511L, 2513L, 2514L)
  )

  for (m in c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer")) {
    res <- suppressMessages(whep::build_cbs_prices(
      cbs = cbs,
      trade_prices = tp_bad,
      imputation_method = m
    ))
    testthat::expect_false(any(is.nan(res$price) | is.infinite(res$price)))
    testthat::expect_false(any(res$item_cbs_code %in% c(2513L, 2514L)))
    wheat <- dplyr::arrange(
      dplyr::filter(res, .data$item_cbs_code == 2511L),
      .data$year
    )
    testthat::expect_equal(wheat$price, c(0.5, 0.5, 0.5))
  }
})

testthat::test_that("palm kernel estimation guards zero/NA palm oil and NaN prices across all methods", {
  pk_zero <- data.table::data.table(
    year = c(2018L, 2019L, 2020L, 2019L, 2020L),
    item_cbs = c(rep("Palm Oil", 3L), rep("Palm kernels", 2L)),
    item_cbs_code = c(rep(2577L, 3L), rep(2562L, 2L)),
    element = rep("export", 5L),
    tonnes = rep(1000, 5L),
    kdollars = c(500, 0, 550, 300, 275),
    price = c(0.50, 0, 0.55, 0.30, 0.275)
  )

  for (m in c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer")) {
    out <- suppressMessages(whep:::.estimate_missing_prices(
      data.table::copy(pk_zero),
      gap_opts = list(
        method = m,
        max_gap = Inf,
        max_jump = Inf,
        breaks = NULL,
        include_uncertainty = FALSE
      )
    ))
    testthat::expect_true(all(is.finite(out$price)))
    pk18 <- out[out$item_cbs_code == 2562L & out$year == 2018L, ]
    pk19 <- out[out$item_cbs_code == 2562L & out$year == 2019L, ]
    testthat::expect_identical(nrow(pk18), 1L)
    testthat::expect_equal(pk18$price, 0.25, tolerance = 1e-6)
    testthat::expect_identical(nrow(pk19), 1L)
    testthat::expect_equal(pk19$price, 0.30)
  }

  # NA palm oil price in 2018 must not inject an NA row for 2562
  pk_na <- data.table::data.table(
    year = c(2018L, 2019L, 2020L, 2019L, 2020L),
    item_cbs = c(rep("Palm Oil", 3L), rep("Palm kernels", 2L)),
    item_cbs_code = c(rep(2577L, 3L), rep(2562L, 2L)),
    element = rep("export", 5L),
    tonnes = rep(1000, 5L),
    kdollars = c(NA_real_, 600, 550, 300, 275),
    price = c(NA_real_, 0.60, 0.55, 0.30, 0.275)
  )
  out_na <- suppressMessages(whep:::.estimate_missing_prices(pk_na))
  testthat::expect_true(all(is.finite(out_na$price)))
  testthat::expect_false(any(
    out_na$item_cbs_code == 2562L & out_na$year == 2018L
  ))

  # Zero tonnes in .add_residue_prices yields NA_real_, never NaN
  dt_z <- data.table::data.table(
    item_cbs = "Wheat and products",
    year = 2020L,
    element = "export",
    tonnes = 0,
    kdollars = 0,
    price = 0.5,
    item_cbs_code = 2511
  )
  rz <- suppressMessages(whep:::.add_residue_prices(dt_z, 0.1))
  testthat::expect_false(any(is.nan(rz$price) | is.infinite(rz$price)))
  testthat::expect_true(all(is.na(rz$price)))
})

testthat::test_that("price builders preserve restricted provenance when loading bilateral trade via whep_read_file", {
  raw_bi <- whep::whep_carry_access(
    tibble::tibble(
      Year = c(2020L, 2020L),
      Item = c("Wheat", "Wheat"),
      `Item Code` = c(15, 15),
      Unit = c("1000 US$", "tonnes"),
      Element = c("Export Value", "Export Quantity"),
      Value = c(500, 1000),
      data_access = "restricted"
    )
  )
  pp <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1939-2025",
    item_prod_code = "15",
    unit = "tonnes",
    value = 5000
  )
  cbs <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1939-2025",
    item_cbs_code = 2511L
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(...) raw_bi,
    .package = "whep"
  )

  tp_out <- suppressMessages(whep::build_trade_prices(raw_trade = NULL))
  pp_out <- suppressMessages(whep::build_primary_prices(
    primary_prod = pp,
    trade_prices = NULL
  ))
  cbs_out <- suppressMessages(whep::build_cbs_prices(
    cbs = cbs,
    trade_prices = NULL
  ))

  testthat::expect_true(inherits(tp_out, "whep_restricted_tbl"))
  testthat::expect_true(inherits(pp_out, "whep_restricted_tbl"))
  testthat::expect_true(inherits(cbs_out, "whep_restricted_tbl"))
  for (obj in list(tp_out, pp_out, cbs_out)) {
    testthat::expect_null(attr(obj, ".internal.selfref"))
    testthat::expect_null(attr(obj, "sorted"))
    testthat::expect_null(attr(obj, "index"))
  }
})

testthat::test_that("price builders never match NA keys to lookup table NA rows or leak NA/Inf years", {
  # item_code_trade = NA must not match Marine Fish, Other (2764) in cbs_trade_codes
  tp_na_code <- tibble::tibble(
    year = 2020L,
    item_trade = "Bogus",
    item_code_trade = NA_real_,
    element = "export",
    kdollars = 500,
    tonnes = 1000,
    price = 0.5
  )
  raw_cbs <- suppressMessages(whep:::.compute_cbs_prices_raw(tp_na_code))
  testthat::expect_identical(nrow(raw_cbs), 0L)

  # item_trade = NA must not match 2105/2106/2107 in items_prod_full
  pp_res <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1939-2025",
    item_prod_code = c("2105", "2106", "2107"),
    unit = rep("tonnes", 3L),
    value = c(100, 200, 300)
  )
  tp_na_name <- tibble::tibble(
    year = 2020L,
    item_trade = NA_character_,
    item_code_trade = 99999,
    element = "export",
    kdollars = 99900,
    tonnes = 100,
    price = 999
  )
  out_pp_na <- suppressMessages(whep::build_primary_prices(
    primary_prod = pp_res,
    trade_prices = tp_na_name
  ))
  testthat::expect_identical(nrow(out_pp_na), 0L)

  # .px_peer_group maps NA codes to "__global__" rather than Ethanol / NA row
  testthat::expect_identical(
    whep:::.px_peer_group(
      data.table::data.table(item_cbs_code = NA_integer_),
      "cbs"
    ),
    "__global__"
  )
  testthat::expect_identical(
    whep:::.px_peer_group(
      data.table::data.table(item_prod_code = NA_character_),
      "prod"
    ),
    "__global__"
  )
  testthat::expect_identical(
    whep:::.px_peer_group(
      data.table::data.table(item_cbs_code = integer(0L)),
      "cbs"
    ),
    character(0L)
  )

  # NA and Inf years in raw_trade, primary_prod, and cbs are excluded cleanly
  raw_na_yr <- tibble::tibble(
    year = c(2020L, 2020L, NA_integer_, NA_integer_),
    item_trade = rep("Wheat", 4L),
    item_code_trade = rep(15, 4L),
    unit = c("kdollars", "tonnes", "kdollars", "tonnes"),
    element = rep("export", 4L),
    value = c(500, 1000, 300, 600)
  )
  tp_clean <- suppressMessages(whep::build_trade_prices(raw_trade = raw_na_yr))
  testthat::expect_identical(tp_clean$year, 2020L)

  pp_bad_yr <- tibble::tibble(
    year = c(2020, NA_real_, Inf, 2020),
    polity_code = rep("ESP-1939-2025", 4L),
    item_prod_code = c("15", "15", "15", NA_character_),
    unit = rep("tonnes", 4L),
    value = rep(5000, 4L)
  )
  cbs_bad_yr <- tibble::tibble(
    year = c(2020, NA_real_, Inf, 2020),
    polity_code = rep("ESP-1939-2025", 4L),
    item_cbs_code = c(2511L, 2511L, 2511L, NA_integer_)
  )
  for (m in c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer")) {
    p_m <- suppressMessages(whep::build_primary_prices(
      primary_prod = pp_bad_yr,
      trade_prices = tp_clean,
      imputation_method = m
    ))
    c_m <- suppressMessages(whep::build_cbs_prices(
      cbs = cbs_bad_yr,
      trade_prices = tp_clean,
      imputation_method = m
    ))
    testthat::expect_identical(p_m$year, 2020L)
    testthat::expect_identical(c_m$year, 2020L)
  }
})

testthat::test_that("build_primary_prices supports item_code_prod VoP and avoids all-NA zero prices", {
  pp <- tibble::tibble(
    year = c(2019L, 2020L, 2021L),
    polity_code = rep("AFG-1919-2025", 3L),
    item_prod_code = rep("15", 3L),
    unit = rep("tonnes", 3L),
    value = rep(5000, 3L)
  )
  empty_tp <- tibble::tibble(
    year = integer(),
    item_trade = character(),
    item_code_trade = numeric(),
    element = character(),
    kdollars = numeric(),
    tonnes = numeric(),
    price = numeric()
  )

  # Documented item_code_prod column name works
  vop_doc <- tibble::tibble(
    item_code_prod = "15",
    polity_code = "AFG-1919-2025",
    element = "Gross Production Value (constant 2014-2016 thousand US$)",
    unit = "1000 US$",
    year = 2020L,
    value = 2500
  )
  res_doc <- suppressMessages(whep::build_primary_prices(
    primary_prod = pp[2L, ],
    value_of_production = vop_doc,
    trade_prices = empty_tp
  ))
  testthat::expect_identical(nrow(res_doc), 1L)
  testthat::expect_equal(res_doc$price, 0.5)

  # All-NA VoP in 2020 stays NA (interpolated to 0.6), not fabricated 0
  vop_pol_na <- tibble::tibble(
    item_prod_code = rep("15", 3L),
    polity_code = rep("AFG-1919-2025", 3L),
    element = rep(
      "Gross Production Value (constant 2014-2016 thousand US$)",
      3L
    ),
    unit = rep("1000 US$", 3L),
    year = c(2019L, 2020L, 2021L),
    value = c(2500, NA_real_, 3500)
  )
  res_pol <- dplyr::arrange(
    suppressMessages(whep::build_primary_prices(
      primary_prod = pp,
      value_of_production = vop_pol_na,
      trade_prices = empty_tp
    )),
    .data$year
  )
  testthat::expect_equal(res_pol$price, c(0.5, 0.6, 0.7))

  vop_area_na <- tibble::tibble(
    Item.Code = rep("15", 3L),
    Area.Code = rep(2L, 3L),
    Element = rep(
      "Gross Production Value (constant 2014-2016 thousand US$)",
      3L
    ),
    Unit = rep("1000 US$", 3L),
    Year = c(2019L, 2020L, 2021L),
    Value = c(2500, NA_real_, 3500)
  )
  res_area <- dplyr::arrange(
    suppressMessages(whep::build_primary_prices(
      primary_prod = pp,
      value_of_production = vop_area_na,
      trade_prices = empty_tp
    )),
    .data$year
  )
  testthat::expect_equal(res_area$price, c(0.5, 0.6, 0.7))
})

testthat::test_that("price builders handle integer item_prod_code and character numeric item_cbs_code", {
  tp <- .fake_trade_prices()

  pp_int <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1939-2025",
    item_prod_code = 15L,
    unit = "tonnes",
    value = 5000
  )
  res_pp <- suppressMessages(whep::build_primary_prices(
    primary_prod = pp_int,
    trade_prices = tp
  ))
  testthat::expect_identical(res_pp$item_prod_code, "15")
  testthat::expect_equal(res_pp$price, 0.5)

  cbs_chr <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1939-2025",
    item_cbs_code = "2511"
  )
  res_cbs <- suppressMessages(whep::build_cbs_prices(
    cbs = cbs_chr,
    trade_prices = tp
  ))
  testthat::expect_equal(nrow(res_cbs), 2L)
  testthat::expect_true(all(res_cbs$item_cbs_code == 2511))
  testthat::expect_true(all(res_cbs$price == 0.5))

  cbs_bad_chr <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1939-2025",
    item_cbs_code = "not_a_code"
  )
  testthat::expect_error(
    suppressMessages(whep::build_cbs_prices(
      cbs = cbs_bad_chr,
      trade_prices = tp
    )),
    "item_cbs_code"
  )
})

testthat::test_that("duplicate keys in trade_prices and palm kernel inputs do not explode or corrupt prices", {
  pp <- tibble::tibble(
    year = c(2019L, 2020L, 2021L),
    polity_code = rep("ESP-1939-2025", 3L),
    item_prod_code = rep("15", 3L),
    unit = rep("tonnes", 3L),
    value = rep(5000, 3L)
  )
  tp_dup <- data.table::data.table(
    year = c(2019L, 2019L, 2021L),
    item_trade = rep("Wheat", 3L),
    item_code_trade = rep(15, 3L),
    element = rep("export", 3L),
    kdollars = c(300, 700, 1000),
    tonnes = c(600, 1400, 1000),
    price = c(0.5, 0.5, 1.0)
  )

  for (m in c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer")) {
    res <- testthat::expect_no_warning(
      suppressMessages(whep::build_primary_prices(
        primary_prod = pp,
        trade_prices = tp_dup,
        imputation_method = m
      ))
    )
    testthat::expect_identical(nrow(res), 3L)
    testthat::expect_identical(
      anyDuplicated(res[, c("year", "item_prod_code")]),
      0L
    )
  }

  # Duplicate palm-oil rows must not cause dcast to default to length()
  pk_dup <- data.table::data.table(
    year = c(2018L, 2018L, 2019L, 2020L, 2019L, 2020L),
    item_cbs = c(rep("Palm Oil", 4L), rep("Palm kernels", 2L)),
    item_cbs_code = c(rep(2577L, 4L), rep(2562L, 2L)),
    element = rep("export", 6L),
    tonnes = rep(1000, 6L),
    kdollars = c(500, 500, 600, 550, 300, 275),
    price = c(0.50, 0.50, 0.60, 0.55, 0.30, 0.275)
  )
  est_out <- testthat::expect_no_warning(
    suppressMessages(whep:::.estimate_missing_prices(pk_dup))
  )
  pk18 <- est_out[est_out$item_cbs_code == 2562L & est_out$year == 2018L, ]
  testthat::expect_identical(nrow(pk18), 1L)
  testthat::expect_equal(pk18$price, 0.25)
})

testthat::test_that(".add_proxy_prices prefers finite original over NA source and Inf original", {
  dt_na_src <- data.table::data.table(
    year = c(2020L, 2020L),
    element = c("export", "export"),
    item_cbs = c("Brans", "Brans"),
    item_cbs_code = c(2111, 2111),
    price = c(0.5, 0.1),
    source = c("original", NA_character_)
  )
  out_src <- suppressMessages(whep:::.add_proxy_prices(dt_na_src))
  testthat::expect_equal(out_src$price, 0.5)

  dt_inf <- data.table::data.table(
    year = c(2020L, 2020L),
    element = c("export", "export"),
    item_cbs = c("Brans", "Brans"),
    item_cbs_code = c(2111, 2111),
    price = c(Inf, 0.1),
    source = c("original", "estimated")
  )
  out_inf <- suppressMessages(whep:::.add_proxy_prices(dt_inf))
  testthat::expect_equal(out_inf$price, 0.1)
})

testthat::test_that("internal price helpers never mutate caller data.table via auto-indexing", {
  dt_est <- data.table::data.table(
    year = c(2019L, 2020L, 2019L, 2020L),
    item_cbs = c("Palm Oil", "Palm Oil", "Palm kernels", "Palm kernels"),
    item_cbs_code = c(2577L, 2577L, 2562L, 2562L),
    element = rep("export", 4L),
    tonnes = rep(1000, 4L),
    kdollars = c(500, 600, 300, 350),
    price = c(0.5, 0.6, 0.3, 0.35)
  )
  snap_est <- data.table::copy(dt_est)
  suppressMessages(whep:::.estimate_missing_prices(dt_est))
  testthat::expect_identical(dt_est, snap_est)
  testthat::expect_null(attr(dt_est, "index"))

  dt_prx <- data.table::data.table(
    year = 2020L,
    element = "export",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511,
    price = 0.5,
    source = "original"
  )
  snap_prx <- data.table::copy(dt_prx)
  suppressMessages(whep:::.add_proxy_prices(dt_prx))
  testthat::expect_identical(dt_prx, snap_prx)
  testthat::expect_null(attr(dt_prx, "index"))
})

testthat::test_that("public price builders validate arguments upfront before any pin read", {
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      cli::cli_abort("Unexpected pin read during invalid-argument test.")
    },
    .package = "whep"
  )

  # build_trade_prices validation
  testthat::expect_error(
    whep::build_trade_prices(example = NA),
    "example"
  )
  testthat::expect_error(
    whep::build_trade_prices(raw_trade = 1:3),
    "raw_trade"
  )
  testthat::expect_error(
    whep::build_trade_prices(raw_trade = tibble::tibble(year = 2020L)),
    "raw_trade"
  )

  # build_primary_prices validation fires before trade_prices = NULL read
  testthat::expect_error(
    whep::build_primary_prices(primary_prod = 1:3),
    "primary_prod"
  )
  testthat::expect_error(
    whep::build_primary_prices(
      primary_prod = tibble::tibble(
        year = 2020L,
        item_prod_code = "15",
        value = 100
      )
    ),
    "unit"
  )
  testthat::expect_error(
    whep::build_primary_prices(
      primary_prod = tibble::tibble(
        year = 2020L,
        item_prod_code = "15",
        unit = "tonnes",
        value = 100
      ),
      trade_prices = 1:3
    ),
    "trade_prices"
  )
  testthat::expect_error(
    whep::build_primary_prices(
      primary_prod = tibble::tibble(
        year = 2020L,
        item_prod_code = "15",
        unit = "tonnes",
        value = 100
      ),
      value_of_production = tibble::tibble(year = 2020L, value = 100)
    ),
    "value_of_production"
  )
  testthat::expect_error(
    whep::build_primary_prices(
      primary_prod = tibble::tibble(
        year = 2020L,
        item_prod_code = "15",
        unit = "tonnes",
        value = 100
      ),
      example = "yes"
    ),
    "example"
  )

  # build_cbs_prices validation fires before trade_prices = NULL read
  valid_cbs <- tibble::tibble(year = 2020L, item_cbs_code = 2511L)
  testthat::expect_error(
    whep::build_cbs_prices(cbs = 1:3),
    "cbs"
  )
  testthat::expect_error(
    whep::build_cbs_prices(cbs = tibble::tibble(year = 2020L)),
    "item_cbs_code"
  )
  testthat::expect_error(
    whep::build_cbs_prices(cbs = valid_cbs, trade_prices = 1:3),
    "trade_prices"
  )
  testthat::expect_error(
    whep::build_cbs_prices(cbs = valid_cbs, example = NA),
    "example"
  )
  for (bad_fac in list(
    -0.1,
    NA_real_,
    NaN,
    Inf,
    "0.1",
    c(0.1, 0.2),
    numeric()
  )) {
    testthat::expect_error(
      whep::build_cbs_prices(cbs = valid_cbs, residue_price_factor = bad_fac),
      "residue_price_factor"
    )
  }
})

testthat::test_that(".read_bilateral_for_prices handles dotted columns and lowercase element names", {
  bi_dot <- tibble::tibble(
    Year = c(2020L, 2020L, 2020L, 2020L),
    Item = rep("Wheat", 4L),
    Item.Code = rep(15, 4L),
    Unit = c("1000 US$", "tonnes", "1000 US$", "tonnes"),
    Element = c(
      "export value",
      "export quantity",
      "import value",
      "import quantity"
    ),
    Value = c(500, 1000, 600, 1000)
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(...) bi_dot,
    .package = "whep"
  )

  res <- suppressMessages(whep::build_trade_prices(raw_trade = NULL))
  testthat::expect_identical(nrow(res), 2L)
  testthat::expect_setequal(res$element, c("export", "import"))
  testthat::expect_equal(res$price[res$element == "export"], 0.5)
  testthat::expect_equal(res$price[res$element == "import"], 0.6)
})

testthat::test_that("price builders satisfy structural invariants across tibble and keyed data.table inputs", {
  raw_tbl <- tibble::tribble(
    ~year, ~item_trade, ~item_code_trade, ~unit,      ~element, ~value,
    2019L, "Wheat",     15,               "1000 US$", "export", 500,
    2019L, "Wheat",     15,               "tonnes",   "export", 1000,
    2020L, "Wheat",     15,               "1000 US$", "export", 600,
    2020L, "Wheat",     15,               "tonnes",   "export", 1000,
    2020L, "Wheat",     15,               "1000 US$", "import", 700,
    2020L, "Wheat",     15,               "tonnes",   "import", 1000
  )
  raw_dt <- data.table::as.data.table(raw_tbl)
  data.table::setkey(raw_dt, year, item_code_trade)
  raw_dt_snap <- data.table::copy(raw_dt)

  tp_tbl <- suppressMessages(whep::build_trade_prices(raw_trade = raw_tbl))
  tp_dt <- suppressMessages(whep::build_trade_prices(raw_trade = raw_dt))
  testthat::expect_identical(raw_dt, raw_dt_snap)
  testthat::expect_identical(tp_tbl, tp_dt)
  testthat::expect_identical(
    anyDuplicated(tp_tbl[, c(
      "year",
      "item_trade",
      "item_code_trade",
      "element"
    )]),
    0L
  )
  testthat::expect_equal(tp_tbl$price, tp_tbl$kdollars / tp_tbl$tonnes)

  cbs_tbl <- tibble::tibble(
    year = c(2019L, 2020L, 2019L, 2020L),
    polity_code = rep("ESP-1939-2025", 4L),
    item_cbs_code = c(2511L, 2511L, 2105L, 2105L)
  )
  cbs_dt <- data.table::as.data.table(cbs_tbl)
  data.table::setkey(cbs_dt, year, item_cbs_code)

  cbs_res_tbl <- suppressMessages(whep::build_cbs_prices(
    cbs = cbs_tbl,
    trade_prices = tp_tbl,
    residue_price_factor = 0
  ))
  cbs_res_dt <- suppressMessages(whep::build_cbs_prices(
    cbs = cbs_dt,
    trade_prices = data.table::as.data.table(tp_tbl),
    residue_price_factor = 0
  ))
  testthat::expect_identical(cbs_res_tbl, cbs_res_dt)
  testthat::expect_identical(
    anyDuplicated(cbs_res_tbl[, c("year", "element", "item_cbs_code")]),
    0L
  )
  straw_zero <- cbs_res_tbl[cbs_res_tbl$item_cbs_code == 2105L, ]
  testthat::expect_true(all(straw_zero$price == 0))
})
