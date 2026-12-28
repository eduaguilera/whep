# test_build_cbs.R — unit tests for R/build_cbs.R + R/read_raw_inputs.R helpers

# -- Fixtures ------------------------------------------------------------------

.make_cbs_afse <- function() {
  list(
    items_full = tibble::tribble(
      ~item_cbs, ~item_cbs_code, ~comm_group, ~group, ~default_destiny,
      "Wheat", 2511L, "Cereals", "Crop products", "Food",
      "Maize", 2514L, "Cereals", "Crop products", "Feed",
      "Rice", 2805L, "Cereals", "Crop products", "Food",
      "Flour", 2512L, "Flour", "Crop products", "Food"
    ),
    items_prod_full = tibble::tribble(
      ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code,
      "Wheat", 15L, "Wheat", 2511L,
      "Maize", 56L, "Maize", 2514L,
      "Rice", 27L, "Rice", 2805L
    ),
    regions_full = tibble::tribble(
      ~polity_name, ~polity_code, ~iso3c,
      "Spain", 203L, "ESP",
      "France", 68L, "FRA"
    ),
    polities_cats = tibble::tribble(
      ~polity_name, ~polity_code, ~dissolved,
      "Spain", 203L, FALSE,
      "France", 68L, FALSE
    ),
    CB_processing = tibble::tribble(
      ~year, ~ProcessedItem, ~item_cbs, ~Product_fraction, ~Value_fraction,
      2000L, "Flour", "Wheat", 0.8, 1.0,
      2001L, "Flour", "Wheat", 0.8, 1.0
    ),
    CBS_Trade_codes = tibble::tribble(
      ~item_code_trade, ~item_cbs,
      100L, "Wheat",
      200L, "Rice"
    ),
    NoDataProducts = character(),
    Primary_double = tibble::tibble(
      item_prod = character(),
      Item_area = character(),
      Multi_type = character()
    )
  )
}

.make_cbs_raw <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2000L, "Spain", 203L, "Wheat", 2511L, "production", 5000,
    2000L, "Spain", 203L, "Wheat", 2511L, "import", 1000,
    2000L, "Spain", 203L, "Wheat", 2511L, "export", 500,
    2000L, "Spain", 203L, "Wheat", 2511L, "food", 3000,
    2000L, "Spain", 203L, "Wheat", 2511L, "feed", 1500,
    2000L, "Spain", 203L, "Wheat", 2511L, "domestic_supply", 5500,
    2000L, "Spain", 203L, "Wheat", 2511L, "processing", 500,
    2000L, "Spain", 203L, "Wheat", 2511L, "seed", 200,
    2000L, "Spain", 203L, "Wheat", 2511L, "other_uses", 300,
    2000L, "Spain", 203L, "Wheat", 2511L, "processing_primary", 0,
    2000L, "Spain", 203L, "Wheat", 2511L, "stock_variation", 0
  )
}


# -- .harmonize_element_names -------------------------------------------------

test_that(".harmonize_element_names converts FAOSTAT element names", {
  df <- tibble::tribble(
    ~element, ~value,
    "Production", 1000,
    "Import Quantity", 500,
    "Export Quantity", 200,
    "Food supply quantity (tonnes)", 800,
    "Feed", 300,
    "Seed", 100,
    "Processing", 50,
    "Other uses (non-food)", 25,
    "Stock Variation", -10,
    "Domestic supply quantity", 1490
  )

  result <- whep:::.harmonize_element_names(df)
  expect_setequal(
    result$element,
    c(
      "production",
      "import",
      "export",
      "food",
      "feed",
      "seed",
      "processing",
      "other_uses",
      "stock_variation",
      "domestic_supply"
    )
  )
})


# -- .fix_item_codes -----------------------------------------------------------

test_that(".fix_item_codes remaps rice 2804 -> 2807", {
  df <- tibble::tribble(
    ~item_cbs_code, ~item_cbs, ~value,
    2804L, "Rice, paddy", 100,
    2511L, "Wheat", 200
  )

  result <- whep:::.fix_item_codes(df)
  expect_false(2804L %in% result$item_cbs_code)
  expect_true(2807L %in% result$item_cbs_code)
  expect_equal(
    result$value[result$item_cbs_code == 2807L],
    100 * whep:::.rice_milled_extraction_rate()
  )
  expect_equal(
    result$item_cbs[result$item_cbs_code == 2807L],
    "Rice and products"
  )
})

test_that(".fix_item_codes keeps milled rice when old CBS also has paddy equivalent", {
  df <- tibble::tribble(
    ~year, ~area_code, ~area, ~element, ~unit, ~item_cbs_code, ~item_cbs, ~value,
    2000L, 41L, "China", "food", "tonnes", 2805L, "Rice (Milled Equivalent)", 100,
    2000L, 41L, "China", "food", "tonnes", 2804L, "Rice (Paddy Equivalent)", 150,
    2000L, 41L, "China", "production", "tonnes", 2804L, "Rice, paddy", 200
  )

  result <- whep:::.fix_item_codes(df)

  food <- result |>
    dplyr::filter(.data$element == "food")
  testthat::expect_equal(nrow(food), 1)
  testthat::expect_equal(food$item_cbs_code, 2807L)
  testthat::expect_equal(food$item_cbs, "Rice and products")
  testthat::expect_equal(food$value, 100)

  production <- result |>
    dplyr::filter(.data$element == "production")
  testthat::expect_equal(production$item_cbs_code, 2807L)
  testthat::expect_equal(production$item_cbs, "Rice and products")
  testthat::expect_equal(
    production$value,
    200 * whep:::.rice_milled_extraction_rate()
  )
})

test_that(".fix_item_codes converts new-FBS rice, which is paddy basis", {
  # faostat-fbs-new reports item 2807 "Rice and products" in paddy (rough-rice)
  # equivalent: India 2010 production is 143,963 kt there against 96,023 kt for
  # the milled item 2805 in faostat-fbs-old. WHEP's contract for this item is
  # milled equivalent, so the extract path must convert it (#751).
  df <- tibble::tribble(
    ~item_cbs_code, ~item_cbs,           ~value,
    2807L,          "Rice and products", 100
  )

  result <- whep:::.fix_item_codes(
    df,
    paddy_rice_names = whep:::.paddy_rice_names("faostat")
  )

  expect_equal(result$item_cbs_code, 2807L)
  expect_equal(result$value, 100 * whep:::.rice_milled_extraction_rate())
})

test_that(".fix_item_codes leaves an already-labelled rice row alone", {
  # .prepare_historical_cbs() relabels rows from the items_full lookup before
  # calling this, so "Rice and products" there is the canonical label and says
  # nothing about the mass basis. The default must not convert it, or that path
  # would be double-converted at 0.67^2.
  df <- tibble::tribble(
    ~item_cbs_code, ~item_cbs,           ~value,
    2807L,          "Rice and products", 100
  )

  result <- whep:::.fix_item_codes(df)

  expect_equal(result$value, 100)
})

test_that(".fix_item_codes never converts milled rice", {
  df <- tibble::tribble(
    ~item_cbs_code, ~item_cbs,                  ~value,
    2805L,          "Rice (Milled Equivalent)", 100
  )

  result <- whep:::.fix_item_codes(
    df,
    paddy_rice_names = whep:::.paddy_rice_names("faostat")
  )

  expect_equal(result$item_cbs_code, 2807L)
  expect_equal(result$value, 100)
})

test_that(".fix_item_codes remaps FAOSTAT Meat Meal 2749 -> 2112", {
  # The old FAOSTAT commodity balances report Meat Meal as item 2749;
  # `items_full` carries it as 2112. Unmapped, the code-keyed join in
  # `.extract_cb()` dropped the item's whole balance, so Meat Meal had no CBS
  # row anywhere and its trade had nothing to land on (whep#1450).
  df <- tibble::tribble(
    ~item_cbs_code, ~item_cbs,   ~value,
    2749L,          "Meat Meal", 285000,
    2511L,          "Wheat",     200
  )

  result <- whep:::.fix_item_codes(df)

  expect_false(2749L %in% result$item_cbs_code)
  meal <- dplyr::filter(result, item_cbs_code == 2112L)
  expect_equal(meal$item_cbs, "Meat Meal")
  expect_equal(meal$value, 285000)
  whep::items_full |>
    dplyr::filter(item_cbs_code == 2112) |>
    dplyr::pull(item_cbs) |>
    expect_equal("Meat Meal")
})

test_that("a paddy source converts even once the row is relabelled", {
  # The complement of `.fix_item_codes leaves an already-labelled rice row
  # alone` (#778). `.prepare_historical_cbs()` relabels every 2807 row "Rice
  # and products", so the NAME cannot say what the basis is -- but the SOURCE
  # can, and at that ingest boundary it is the only thing that can. Keyed on
  # source, the row converts.
  df <- tibble::tribble(
    ~item_cbs_code, ~item_cbs,           ~source,               ~value,
    2807L,          "Rice and products", "historical_mysource", 100
  )

  result <- whep:::.fix_item_codes(df, paddy_by_source = TRUE)

  expect_equal(result$item_cbs_code, 2807L)
  expect_equal(
    result$value,
    100 * whep:::.rice_milled_extraction_rate()
  )
})

test_that("a milled-basis source is left alone when keying on source", {
  # `.rice_source_is_paddy()` is a whitelist, so a CBS-derived source -- which
  # is already milled equivalent -- must not be converted even with the
  # source rule switched on.
  df <- tibble::tribble(
    ~item_cbs_code, ~item_cbs,           ~source,             ~value,
    2807L,          "Rice and products", "FAOSTAT_FBS_Old",   100
  )

  result <- whep:::.fix_item_codes(df, paddy_by_source = TRUE)

  expect_equal(result$value, 100)
})

test_that("one historical rice row yields one tonnage in both pipelines", {
  # whep#778: `.read_historical_production` is the single reader behind the
  # public `historical_data` argument of BOTH `build_primary_production()` and
  # `build_commodity_balances()`. Item 2807 is milled equivalent throughout
  # WHEP (validation/rice_mass_basis.R enforces it across FBS vintages), so
  # the same input row must arrive at the same tonnage down either path.
  # Before the fix the production path returned 67 t and the CBS path 100 t.
  hist <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~element,     ~unit,    ~value, ~source,
    1900L, 100L,       "27",            "production", "tonnes", 100,    "mysource"
  )

  cbs <- whep:::.prepare_historical_cbs(hist, years = 1900L)
  prod <- whep:::.prepare_historical_production(hist, years = 1900L) |>
    whep:::.fix_rice_milled_equiv()

  expect_equal(cbs$item_cbs_code, 2807L)
  expect_equal(prod$item_cbs_code, 2807L)
  expect_equal(cbs$value, prod$value)
  expect_equal(cbs$value, 100 * whep:::.rice_milled_extraction_rate())
})

test_that("converting historical rice keeps the supply-use identity", {
  # whep#778: the conversion must be uniform across elements, or it turns a
  # balanced sheet into an unbalanced one. Scaling every element of a balanced
  # rice row by the same rate leaves supply == use exactly, which is the
  # invariant worth asserting rather than any single tonnage.
  hist <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~unit,    ~value, ~source,
    1900L, 100L,       2807L,          "production", "tonnes", 100,    "mysrc",
    1900L, 100L,       2807L,          "import",     "tonnes", 20,     "mysrc",
    1900L, 100L,       2807L,          "export",     "tonnes", 30,     "mysrc",
    1900L, 100L,       2807L,          "food",       "tonnes", 70,     "mysrc",
    1900L, 100L,       2807L,          "feed",       "tonnes", 20,     "mysrc"
  )

  wide <- whep:::.prepare_historical_cbs(hist, years = 1900L) |>
    tidyr::pivot_wider(
      id_cols = c("year", "area_code", "item_cbs_code"),
      names_from = "element",
      values_from = "value",
      values_fill = 0
    ) |>
    whep::ensure_columns(tibble::tibble(
      import = numeric(),
      export = numeric(),
      food = numeric(),
      feed = numeric(),
      seed = numeric(),
      processing = numeric(),
      other_uses = numeric(),
      stock_withdrawal = numeric(),
      stock_addition = numeric()
    )) |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      \(x) tidyr::replace_na(x, 0)
    ))

  rate <- whep:::.rice_milled_extraction_rate()
  expect_equal(wide$production, 100 * rate)
  expect_equal(wide$food, 70 * rate)

  balance <- whep::check_supply_use_balance(wide)
  expect_true(all(balance$balanced))
})

test_that("historical wheat is not rescaled by the rice rule", {
  # Control: the conversion must be keyed on the item as well as the source.
  hist <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~element,     ~unit,    ~value, ~source,
    1900L, 100L,       "15",            "production", "tonnes", 100,    "mysource"
  )

  cbs <- whep:::.prepare_historical_cbs(hist, years = 1900L)

  expect_equal(cbs$item_cbs_code, 2511L)
  expect_equal(cbs$value, 100)
})

test_that(".fix_item_codes remaps groundnuts 2820 -> 2552", {
  df <- tibble::tribble(
    ~item_cbs_code, ~item_cbs, ~value,
    2820L, "Groundnuts (in Shell Eq)", 100
  )

  result <- whep:::.fix_item_codes(df)
  expect_equal(result$item_cbs_code, 2552L)
  expect_equal(result$item_cbs, "Groundnuts")
})

test_that(".read_land_areas_wide tolerates missing LUH2 cropland and pasture rows", {
  # `iso3c` is in the mock because .read_land_areas_wide() now resolves the
  # LUH2 rows to a polity_code from it rather than carrying the area label
  # through; see .fill_with_proxies().
  local_mocked_bindings(
    .read_land_areas = function(years = NULL) {
      tibble::tibble(
        year = 2023L,
        iso3c = "ESP",
        area = "Spain",
        Land_Use = "urban",
        Area_Mha = 1
      )
    }
  )

  result <- whep:::.read_land_areas_wide(years = 2023L)

  expect_true(all(c("Cropland", "Pasture", "agriland") %in% names(result)))
  expect_equal(nrow(result), 0L)
})

test_that(".read_land_areas_wide keys its output on the reporting bucket", {
  # The frame this table feeds is labelled with `polity_name`, but
  # .read_land_areas() labels its rows with the crosswalk's STATIC `area_name`.
  # Those two vocabularies diverge for most territories -- FAO area 3 is
  # "Albania (1913-2025)" as a polity and "Albania" as an area -- so the old
  # `by = c("year", "area")` join in .fill_with_proxies() missed them: measured
  # on main, 96 of the LUH2 labels (41.7% of land rows) are names no builder
  # emits, and frame coverage of `agriland` over 1900-1902 was 402 of 606
  # (year, polity) cells against 567 once keyed on the polity.
  #
  # The key is `polity_area_code`, renamed to `area_code`, not `polity_code`:
  # the frame this fills is aggregated to buckets and its `area_code` IS the
  # bucket, so this is the key that needs no label to reach it (whep#698).
  local_mocked_bindings(
    .read_land_areas = function(years = NULL) {
      tibble::tibble(
        year = rep(1950L, 3),
        iso3c = c("ALB", "ALB", "ALB"),
        area = "Albania",
        Land_Use = c("c3ann", "pastr", "urban"),
        Area_Mha = c(2, 3, 9)
      )
    }
  )

  result <- whep:::.read_land_areas_wide(years = 1950L)

  expect_equal(result$area_code, 3L)
  expect_false("area" %in% names(result))
  expect_false("polity_code" %in% names(result))
  expect_equal(result$agriland, 5)
})

test_that(".read_land_areas_wide gives Rest of World its members' land", {
  # Bucket 999 is the territory of FABIO's Rest-of-World members, whatever the
  # fold mode: under the default every member reports as itself, but the
  # predecessor-built `crop_residues` pin still books all of them on one "RoW"
  # label, and that is what reaches bucket 999 (whep#724). Its growth proxy is
  # therefore the sum over those members -- Equatorial Guinea and Syria here --
  # and never Spain, which is no member.
  local_mocked_bindings(
    .read_land_areas = function(years = NULL) {
      tibble::tibble(
        year = rep(1950L, 3),
        iso3c = c("ESP", "GNQ", "SYR"),
        area = c("Spain", "Equatorial Guinea", "Syrian Arab Republic"),
        Land_Use = "c3ann",
        Area_Mha = c(10, 1, 2)
      )
    }
  )

  result <- whep:::.read_land_areas_wide(years = 1950L)

  expect_equal(sort(result$area_code), c(61L, 203L, 212L, 999L))
  expect_equal(result$agriland[result$area_code == 999L], 3)
  expect_equal(result$agriland[result$area_code == 212L], 2)
})

test_that(".fix_palm_kernels tolerates single-year inputs without old palm-kernel anchors", {
  empty_fbs <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    value = numeric(),
    unit = character()
  )
  inputs <- list(
    fbs_old = empty_fbs,
    fbs_new = tibble::tibble(
      year = 2023L,
      area = "Spain",
      area_code = 203L,
      item_cbs = "Palmkernel Oil",
      item_cbs_code = 2577L,
      element = "production",
      value = 10,
      unit = "tonnes"
    )
  )

  result <- whep:::.fix_palm_kernels(inputs)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0L)
})

test_that(".cbs_impute_trade tolerates missing destiny element columns", {
  raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source,
    2023L, "Spain", 203L, "Wheat", 2511L, "production", 100, "FAOSTAT_prod"
  )

  result <- whep:::.cbs_impute_trade(raw)

  expect_true(all(
    c(
      "food",
      "feed",
      "other_uses",
      "processing",
      "import",
      "export",
      "stock_variation"
    ) %in%
      result$element
  ))
})

test_that(".cbs_impute_trade imputes production from destinies when missing", {
  # Item with reported destinies + trade but NO production row: the
  # domestic-supply residual should be imputed into production, not
  # dumped into a large negative stock_variation (#142).
  raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source,
    2023L, "Spain", 203L, "Wheat", 2511L, "food", 3000, "FAOSTAT_FBS_New",
    2023L, "Spain", 203L, "Wheat", 2511L, "import", 500, "FAOSTAT_trade",
    2023L, "Spain", 203L, "Wheat", 2511L, "export", 200, "FAOSTAT_trade"
  )

  result <- whep:::.cbs_impute_trade(raw)

  production <- result |>
    dplyr::filter(element == "production") |>
    dplyr::pull(value)
  stock_variation <- result |>
    dplyr::filter(element == "stock_variation") |>
    dplyr::pull(value)

  # The imputed production is the domestic-supply residual: supply 3000, less
  # imports 500, plus exports 200, less a zero stock variation, giving 2700.
  expect_equal(production, 2700)
  # Balance closes: no spurious negative stock change.
  expect_equal(stock_variation, 0)
})

test_that(".cbs_impute_trade balances a traded item with no production row", {
  # Trade but neither a production row nor any destiny. `.reestimate_domestic
  # _supply()` derives the supply residual from `production + import - export`,
  # which is NA while production is, and `dplyr::if_else(NA, ...)` is NA, so
  # both `domestic_supply` and `stock_variation` came out NA. The rows then
  # vanished downstream on the `value != 0` filters instead of balancing.
  # This is the shape every row recovered from the trade record will have
  # (#762), so the hole has to close before those rows can be created.
  raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source,
    2023L, "Spain", 203L, "Wheat", 2511L, "import", 500, "FAOSTAT_trade",
    2023L, "Spain", 203L, "Wheat", 2511L, "export", 200, "FAOSTAT_trade"
  )

  result <- whep:::.cbs_impute_trade(raw)
  value_of <- function(x) {
    dplyr::pull(dplyr::filter(result, element == x), value)
  }

  expect_false(any(is.na(result$value)))
  # Nothing is produced and nothing is used, so the whole net import is the
  # domestic supply and the stock is untouched.
  expect_equal(value_of("domestic_supply"), 300)
  expect_equal(value_of("production"), 0)
  expect_equal(value_of("stock_variation"), 0)
})

test_that(".cbs_impute_trade balances a net-exported item with no production", {
  # Same hole, mirrored: a re-exporting row whose export exceeds its import.
  # The supply residual is negative, so domestic supply is zero and the
  # production imputation of #142 supplies the 30 the exports need. That
  # imputation is deliberate, and this test pins it only to keep the identity
  # closing; whether it should fire for a row recovered from trade alone is
  # the open question in #762, not something settled here.
  raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source,
    2023L, "Singapore", 200L, "Wheat", 2511L, "import", 50, "FAOSTAT_trade",
    2023L, "Singapore", 200L, "Wheat", 2511L, "export", 80, "FAOSTAT_trade"
  )

  result <- whep:::.cbs_impute_trade(raw)
  value_of <- function(x) {
    dplyr::pull(dplyr::filter(result, element == x), value)
  }

  expect_false(any(is.na(result$value)))
  expect_equal(value_of("domestic_supply"), 0)
  expect_equal(value_of("production"), 30)
  expect_equal(value_of("stock_variation"), 0)
})


# -- trade recovery (#762) -----------------------------------------------------

# Singapore wheat production in two years, and a trade record that reaches
# further than that row set does. Every exclusion the recovery makes is
# represented here, so a single fixture can pin all of them. The CBS covers
# 2009 as well as 2010 on purpose: without it, the year window would be
# unfalsifiable, because the area-label join would drop the 2009 row anyway.
.recovery_cbs <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source,
    2009, "Singapore", 200L, "Wheat and products", 2511, "production", 0, "FAOSTAT_prod",
    2010, "Singapore", 200L, "Wheat and products", 2511, "production", 0, "FAOSTAT_prod"
  )
}

# The record names its dataset, as `.cbs_all_trade()` does for the real one:
# a recovered row's `source` is read from it, not assumed (whep#1650).
.recovery_trade <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010, 200L, 2511, "import", 400617,
    2010, 200L, 2807, "import", 620863,
    2010, 200L, 2807, "export", 91318,
    2010, 200L, 2656, "import", 100,
    2010, 200L, 2656, "export", 5000,
    2010, 200L, 2602, "import", 5000,
    2010, 200L, 2602, "export", 5000,
    2010, 200L, 1049, "import", 290549,
    2010, 13L, 2807, "import", 1000,
    2009, 200L, 2531, "import", 700
  ) |>
    dplyr::mutate(source = "FAOSTAT_trade")
}

test_that(".cbs_trade_recovery_rows creates the row the trade join cannot", {
  # The defect: `.cbs_impute_trade()` LEFT-joins trade onto the CBS, so an
  # import whose (year, area, item) has no CBS row is dropped outright. Rice
  # is exactly that shape for Singapore, and it is the largest single item in
  # the 2010 measurement in #762. `"net_import"` isolates it from the net
  # exporters, which the next tests cover.
  result <- whep:::.cbs_trade_recovery_rows(
    .recovery_cbs(),
    .recovery_trade(),
    years = 2010,
    method = "net_import"
  )

  expect_equal(
    dplyr::arrange(result, element)$element,
    c("export", "import")
  )
  expect_equal(unique(result$item_cbs_code), 2807)
  expect_equal(sum(result$value), 620863 + 91318)
  # Provenance, so no consumer reads a recovered row as a balance-sheet one.
  expect_equal(unique(result$source), "FAOSTAT_trade")
})

test_that(".cbs_trade_recovery_rows leaves every excluded key alone", {
  result <- whep:::.cbs_trade_recovery_rows(
    .recovery_cbs(),
    .recovery_trade(),
    years = 2010,
    method = "net_import"
  )

  # Wheat: the CBS already carries the key, so the existing left join fills it.
  expect_false(2511 %in% result$item_cbs_code)
  # Beer: a net exporter. A created row has no production, so balancing would
  # invent some to cover the export; `"net_import"` does not create it.
  expect_false(2656 %in% result$item_cbs_code)
  # Onions: import and export are equal, so the row would carry no supply at
  # all. Under `"net_import"` the boundary is strict: a created row exists to
  # hold a net import.
  expect_false(2602 %in% result$item_cbs_code)
  # Pigs: `items_cbs$item_type` says live animals are counted in heads, and
  # `get_livestock_cbs()` already supplies that key in the wide CBS.
  expect_false(1049 %in% result$item_cbs_code)
  # Bahrain: no CBS row in 2010, so the bucket has no `area` label to read.
  expect_false(13L %in% result$area_code)
  # 2009 is outside the requested window, though the CBS does cover it.
  expect_false(2009 %in% result$year)
})

test_that("pass-through recovery caps a net exporter's export at its import", {
  # The default. A net exporter's row is created, but its export is cut to its
  # import: the row passes its imports on and has no supply of its own, so
  # nothing has to be invented to balance it. The cut export is reported, not
  # dropped silently. Net importers are identical under both methods.
  expect_message(
    result <- whep:::.cbs_trade_recovery_rows(
      .recovery_cbs(),
      .recovery_trade(),
      years = 2010,
      method = "pass_through"
    ),
    "4900 t of export"
  )
  value_of <- function(item, el) {
    dplyr::pull(
      dplyr::filter(result, item_cbs_code == item, element == el),
      value
    )
  }

  # Beer imports 100 t and exports 5,000 t: 100 t passes through.
  expect_equal(value_of(2656, "import"), 100)
  expect_equal(value_of(2656, "export"), 100)
  # Onions import and export the same 5,000 t, so nothing is cut.
  expect_equal(value_of(2602, "import"), 5000)
  expect_equal(value_of(2602, "export"), 5000)
  # Rice, a net importer, is exactly what `"net_import"` creates.
  expect_equal(
    dplyr::filter(result, item_cbs_code == 2807),
    whep:::.cbs_trade_recovery_rows(
      .recovery_cbs(),
      .recovery_trade(),
      years = 2010,
      method = "net_import"
    )
  )
  # The other exclusions hold under either method.
  expect_setequal(unique(result$item_cbs_code), c(2807, 2656, 2602))
})

test_that("a key that only exports is never created", {
  # Nothing to pass through: with no import the capped export is zero, and a
  # row made of zeros is not a row.
  trade <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010, 200L, 2112, "export", 5000
  )

  for (method in c("pass_through", "net_import")) {
    expect_equal(
      nrow(whep:::.cbs_trade_recovery_rows(
        .recovery_cbs(),
        trade,
        years = 2010,
        method = method
      )),
      0L
    )
  }
})

test_that("a passed-through row balances with no supply of its own", {
  # End to end through `.fix_cbs()`: the capped row closes the identity on
  # its own terms, so the cascade invents neither production nor a stock
  # draw to cover the export the record carries beyond the import.
  raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010, "Singapore", 200L, "Wheat and products", 2511, "production", 1000, "FAOSTAT_prod", "A",
    2010, "Singapore", 200L, "Wheat and products", 2511, "food", 800, "FAOSTAT_prod", "A"
  )
  attr(raw, ".years") <- 2010L
  attr(raw, ".fao_trade") <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source,
    2010, 200L, 2633, "import", 132832, "FAOSTAT_trade",
    2010, 200L, 2633, "export", 155467, "FAOSTAT_trade"
  )

  cocoa <- suppressMessages(whep:::.fix_cbs(raw)) |>
    dplyr::filter(item_cbs_code == 2633)
  skipped <- whep:::.fix_cbs(raw, trade_recovery = "net_import") |>
    dplyr::filter(item_cbs_code == 2633)

  expect_equal(nrow(skipped), 0L)
  expect_setequal(cocoa$element, c("import", "export"))
  expect_equal(cocoa$value, c(132832, 132832))
  # The capped export is no longer the record's number (whep#1650).
  expect_equal(
    cocoa$source[order(cocoa$element)],
    c("FAOSTAT_trade_capped_at_import", "FAOSTAT_trade")
  )
})

test_that("by-product recovery keeps Meat Meal's export beyond its import", {
  # whep#1450: from 2014 FAOSTAT publishes no Meat Meal balance, so a
  # rendering country's export has no row to land on. Capping it at the import
  # cut ~2 Mt a year of export; the default keeps it in full, export-only keys
  # included, while every other net exporter is still capped.
  trade <- dplyr::bind_rows(
    .recovery_trade(),
    tibble::tribble(
      ~year, ~area_code, ~item_cbs_code, ~element, ~value,
      2010, 200L, 2112, "import", 300,
      2010, 200L, 2112, "export", 2000,
      2010, 10L, 2112, "export", 7000
    )
  )
  cbs <- dplyr::bind_rows(
    .recovery_cbs(),
    dplyr::mutate(.recovery_cbs()[2, ], area_code = 10L, area = "Australia")
  )

  messages <- testthat::capture_messages(
    result <- whep:::.cbs_trade_recovery_rows(cbs, trade, years = 2010)
  )
  value_of <- function(code, item, el) {
    dplyr::pull(
      dplyr::filter(
        result,
        area_code == code,
        item_cbs_code == item,
        element == el
      ),
      value
    )
  }

  expect_equal(value_of(200L, 2112, "import"), 300)
  expect_equal(value_of(200L, 2112, "export"), 2000)
  expect_equal(value_of(10L, 2112, "export"), 7000)
  expect_length(value_of(10L, 2112, "import"), 0L)
  # Beer is no by-product: capped exactly as under `"pass_through"`.
  expect_equal(value_of(200L, 2656, "export"), 100)
  expect_match(messages, "4900 t of export", all = FALSE)
  expect_match(messages, "8700 t the balance books", all = FALSE)
  # Every non-by-product key is what `"pass_through"` creates.
  capped <- suppressMessages(whep:::.cbs_trade_recovery_rows(
    cbs,
    trade,
    years = 2010,
    method = "pass_through"
  ))
  expect_equal(
    dplyr::filter(result, item_cbs_code != 2112),
    dplyr::filter(capped, item_cbs_code != 2112)
  )
})

test_that("a recovered Meat Meal exporter balances on imputed production", {
  # End to end through `.fix_cbs()`: production is left missing on the
  # created row, so the residual rule books it as export - import -- the rule
  # FAOSTAT-era Meat Meal rows without a reported production already get.
  raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010, "Singapore", 200L, "Wheat and products", 2511, "production", 1000, "FAOSTAT_prod", "A",
    2010, "Singapore", 200L, "Wheat and products", 2511, "food", 800, "FAOSTAT_prod", "A"
  )
  attr(raw, ".years") <- 2010L
  attr(raw, ".fao_trade") <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010, 200L, 2112, "import", 300,
    2010, 200L, 2112, "export", 2000
  )

  value_of <- function(cbs, el) {
    cbs |>
      dplyr::filter(item_cbs_code == 2112, element == el) |>
      dplyr::pull(value) |>
      sum()
  }
  meal <- suppressMessages(whep:::.fix_cbs(raw))
  capped <- suppressMessages(
    whep:::.fix_cbs(raw, trade_recovery = "pass_through")
  )

  expect_equal(value_of(meal, "export"), 2000)
  expect_equal(value_of(meal, "production"), 1700)
  expect_equal(value_of(meal, "stock_variation"), 0)
  expect_equal(value_of(capped, "export"), 300)
  expect_equal(value_of(capped, "production"), 0)
})

test_that(".cbs_trade_recovery_rows labels rows from the right vocabulary", {
  # The `area` label is a property of the (year, area_code) bucket and is read
  # from the CBS itself; a year-free lookup would relabel a merged bucket
  # (whep#563). The item label is year-free, so it comes from `items_cbs` and
  # works for an item the CBS names nowhere -- after 2013, when FAOSTAT's
  # balance for it ends, Meat Meal is in ~85 areas' trade and in no CBS row.
  trade <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010, 200L, 2112, "import", 5000
  )

  result <- whep:::.cbs_trade_recovery_rows(
    .recovery_cbs(),
    trade,
    years = 2010
  )

  expect_equal(result$area, "Singapore")
  expect_equal(result$item_cbs, "Meat Meal")
})

test_that(".cbs_trade_recovery_rows tolerates an empty trade record", {
  empty <- .recovery_trade()[0, ]

  expect_equal(
    nrow(whep:::.cbs_trade_recovery_rows(.recovery_cbs(), NULL, 2010)),
    0L
  )
  expect_equal(
    nrow(whep:::.cbs_trade_recovery_rows(.recovery_cbs(), empty, 2010)),
    0L
  )
  # Non-empty, but every row excluded.
  expect_equal(
    nrow(whep:::.cbs_trade_recovery_rows(
      .recovery_cbs(),
      dplyr::filter(.recovery_trade(), item_cbs_code == 2511),
      2010
    )),
    0L
  )
})

test_that(".cbs_trade_recovery_rows aborts on a fanned-out trade key", {
  # A trade record with two rows on one (year, area, item, element) would be
  # summed into a single created row by the reshape, which is how a crosswalk
  # fan-out turns into a double count (whep#164, whep#240). It must abort
  # rather than reshape.
  fanned <- dplyr::bind_rows(
    .recovery_trade(),
    tibble::tibble(
      year = 2010,
      area_code = 200L,
      item_cbs_code = 2807,
      element = "import",
      value = 1
    )
  )

  expect_error(
    whep:::.cbs_trade_recovery_rows(.recovery_cbs(), fanned, 2010),
    "not unique"
  )
})

test_that(".cbs_trade_recovery_rows aborts on a split area label", {
  # One `area_code` must carry one `area` label (whep#563). If the CBS itself
  # disagrees, the inner join would emit the created row twice, once per label.
  split_cbs <- dplyr::bind_rows(
    .recovery_cbs(),
    dplyr::mutate(.recovery_cbs(), area = "Singapore (former)")
  )

  expect_error(
    whep:::.cbs_trade_recovery_rows(split_cbs, .recovery_trade(), 2010),
    "more than one"
  )
})

test_that("a recovered row balances and invents no production", {
  # End to end through the imputation the recovered rows feed. The created row
  # must close the balance identity on its own terms: its whole net import is
  # domestic supply, nothing is produced, and the stock is untouched. The
  # destiny split of that supply happens later, in `.cbs_fill_destinies()`.
  recovered <- whep:::.cbs_trade_recovery_rows(
    .recovery_cbs(),
    .recovery_trade(),
    years = 2010
  )
  bound <- whep:::.cbs_bind_recovered(.recovery_cbs(), recovered)

  result <- whep:::.cbs_impute_trade(bound)
  rice <- dplyr::filter(result, item_cbs_code == 2807)
  value_of <- function(x) dplyr::pull(dplyr::filter(rice, element == x), value)

  expect_false(any(is.na(result$value)))
  expect_equal(value_of("domestic_supply"), 620863 - 91318)
  # Nothing produced, and nothing taken from stock: the identity closes on the
  # trade record alone. A net-exported row is what would force the cascade to
  # invent one of these, which is why the recovery does not create those.
  expect_equal(value_of("production"), 0)
  expect_equal(value_of("stock_variation"), 0)
  expect_equal(
    value_of("production") +
      value_of("import") -
      value_of("export") -
      value_of("stock_variation"),
    value_of("domestic_supply")
  )
})

test_that("binding recovered rows adds keys and changes no existing one", {
  # Row-and-key accounting, not just tonnage: the recovery may only ADD keys.
  # A created key that already existed would double the item in the wide CBS.
  cbs <- .recovery_cbs()
  recovered <- whep:::.cbs_trade_recovery_rows(cbs, .recovery_trade(), 2010)
  bound <- tibble::as_tibble(whep:::.cbs_bind_recovered(cbs, recovered))

  key <- c("year", "area_code", "item_cbs_code", "element")
  expect_equal(nrow(bound), nrow(cbs) + nrow(recovered))
  expect_equal(
    nrow(dplyr::distinct(bound, dplyr::pick(dplyr::all_of(key)))),
    nrow(bound)
  )
  expect_equal(
    as.data.frame(dplyr::semi_join(bound, cbs, by = key)),
    as.data.frame(cbs),
    ignore_attr = TRUE
  )
})

test_that("recovered rows bind onto a CBS carrying fao_flag", {
  # The real `.read_cbs()` frame has carried `fao_flag` since whep#1037, and a
  # created row cannot have one: it is not a value FAOSTAT published under an
  # observation status. `rbindlist()` aborts on a column one side lacks, so
  # the recovery this fixture family covers went from working at whep#864 to
  # aborting on real data -- invisibly, because every fixture here is
  # flagless. The recovered rows must be completed to the CBS schema instead.
  cbs <- dplyr::mutate(.recovery_cbs(), fao_flag = "A")
  recovered <- whep:::.cbs_trade_recovery_rows(cbs, .recovery_trade(), 2010)
  bound <- tibble::as_tibble(whep:::.cbs_bind_recovered(cbs, recovered))

  expect_true("fao_flag" %in% names(bound))
  expect_equal(nrow(bound), nrow(cbs) + nrow(recovered))
  # The flag is NA on the created rows (their record supplies none) and
  # untouched on the existing ones.
  created <- dplyr::filter(bound, source != "FAOSTAT_prod")
  expect_equal(nrow(created), nrow(recovered))
  expect_true(all(is.na(created$fao_flag)))
  expect_true(all(
    dplyr::filter(bound, source == "FAOSTAT_prod")$fao_flag == "A"
  ))
})

test_that("recovered sources reach the frozen source lookup", {
  # `src_lookup` is extracted before the rows exist, so without this the
  # recovered rows -- and every element derived from them -- ship source NA.
  cbs <- .recovery_cbs()
  recovered <- whep:::.cbs_trade_recovery_rows(cbs, .recovery_trade(), 2010)
  src <- whep:::.extract_source_lookup(data.table::as.data.table(cbs))

  result <- tibble::as_tibble(whep:::.add_recovered_sources(src, recovered))

  key <- c("year", "area_code", "item_cbs_code", "element")
  expect_equal(nrow(result), nrow(src) + nrow(recovered))
  expect_equal(sum(duplicated(result[, key])), 0L)
  expect_equal(
    sort(unique(result$source)),
    c("FAOSTAT_prod", "FAOSTAT_trade", "FAOSTAT_trade_capped_at_import")
  )
  expect_equal(whep:::.add_recovered_sources(src, recovered[0, ]), src)
})

test_that("recovered sources reach a lookup carrying fao_flag", {
  # `.extract_source_lookup()` carries `fao_flag` whenever the CBS does
  # (whep#1037). The recovered rows never can, and the bind aborts on the
  # column one side lacks -- the same defect as the CBS bind, one frame along.
  cbs <- dplyr::mutate(.recovery_cbs(), fao_flag = "A")
  recovered <- whep:::.cbs_trade_recovery_rows(cbs, .recovery_trade(), 2010)
  src <- whep:::.extract_source_lookup(data.table::as.data.table(cbs))
  expect_true("fao_flag" %in% names(src))

  result <- tibble::as_tibble(whep:::.add_recovered_sources(src, recovered))

  expect_equal(nrow(result), nrow(src) + nrow(recovered))
  expect_true(all(
    is.na(dplyr::filter(result, source != "FAOSTAT_prod")$fao_flag)
  ))
})

# -- provenance of recovered rows (#1650) --------------------------------------

# Peru carries wheat and no Marine Fish, Other (2764), the issue's fixture:
# FishStat supplies the fish trade, FAOSTAT the maize, and Meat Meal (2112)
# is the residual by-product whose export is kept beyond its import.
.provenance_cbs <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2017L, "Peru", 170L, "Wheat and products", 2511, "production", 100, "FAOSTAT_prod", "A",
    2017L, "Peru", 170L, "Wheat and products", 2511, "food", 100, "FAOSTAT_prod", "A"
  )
}

.provenance_trade <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2017L, 170L, 2764, "import", 20, "FishStat_trade", NA,
    2017L, 170L, 2764, "export", 10, "FishStat_trade", NA,
    2017L, 170L, 2514, "import", 50, "FAOSTAT_trade", "A",
    2017L, 170L, 2514, "export", 80, "FAOSTAT_trade", "A",
    2017L, 170L, 2112, "import", 5, "FAOSTAT_trade", "E",
    2017L, 170L, 2112, "export", 40, "FAOSTAT_trade", "E"
  )
}

.provenance_of <- function(rows, item, el) {
  rows |>
    dplyr::filter(item_cbs_code == item, element == el) |>
    dplyr::select(value, source, fao_flag) |>
    as.list()
}

test_that("a recovered row names the dataset and flag that supplied it", {
  # The defect: every recovered row was labelled `"FAOSTAT_trade"` with no
  # flag, so FishStat's fish trade read as a FAOSTAT observation.
  rows <- suppressMessages(whep:::.cbs_trade_recovery_rows(
    .provenance_cbs(),
    .provenance_trade(),
    2017L
  ))

  # Net importer, unchanged: FishStat, and no flag because FishStat has none.
  expect_equal(
    .provenance_of(rows, 2764, "import"),
    list(value = 20, source = "FishStat_trade", fao_flag = NA_character_)
  )
  expect_equal(
    .provenance_of(rows, 2764, "export"),
    list(value = 10, source = "FishStat_trade", fao_flag = NA_character_)
  )
  # An unchanged FAOSTAT import keeps its supplied flag.
  expect_equal(
    .provenance_of(rows, 2514, "import"),
    list(value = 50, source = "FAOSTAT_trade", fao_flag = "A")
  )
  # The residual by-product's export is kept in full, so it is still the
  # record's observation, flag included.
  expect_equal(
    .provenance_of(rows, 2112, "export"),
    list(value = 40, source = "FAOSTAT_trade", fao_flag = "E")
  )
})

test_that("a capped recovered export is labelled derived, without a flag", {
  # Maize exports 80 against an import of 50: the 50 kept is not the number
  # FAOSTAT published, so it keeps the lineage but drops the claim of being an
  # observation. The import beside it is untouched.
  for (method in c("byproduct_residual", "pass_through")) {
    rows <- suppressMessages(whep:::.cbs_trade_recovery_rows(
      .provenance_cbs(),
      .provenance_trade(),
      2017L,
      method = method
    ))
    expect_equal(
      .provenance_of(rows, 2514, "export"),
      list(
        value = 50,
        source = "FAOSTAT_trade_capped_at_import",
        fao_flag = NA_character_
      )
    )
    expect_equal(.provenance_of(rows, 2514, "import")$fao_flag, "A")
  }
  # The issue's capped FishStat case: 30 t of export against 20 t of import.
  trade <- dplyr::mutate(
    .provenance_trade(),
    value = dplyr::if_else(
      item_cbs_code == 2764 & element == "export",
      30,
      value
    )
  )
  rows <- suppressMessages(
    whep:::.cbs_trade_recovery_rows(.provenance_cbs(), trade, 2017L)
  )
  expect_equal(
    .provenance_of(rows, 2764, "export"),
    list(
      value = 20,
      source = "FishStat_trade_capped_at_import",
      fao_flag = NA_character_
    )
  )
  # Under `"pass_through"` Meat Meal is capped like any other net exporter.
  capped <- suppressMessages(whep:::.cbs_trade_recovery_rows(
    .provenance_cbs(),
    .provenance_trade(),
    2017L,
    method = "pass_through"
  ))
  expect_equal(
    .provenance_of(capped, 2112, "export")$source,
    "FAOSTAT_trade_capped_at_import"
  )
})

test_that("net-import recovery carries the record's provenance unchanged", {
  rows <- whep:::.cbs_trade_recovery_rows(
    .provenance_cbs(),
    .provenance_trade(),
    2017L,
    method = "net_import"
  )

  expect_equal(unique(rows$item_cbs_code), 2764)
  expect_equal(unique(rows$source), "FishStat_trade")
  expect_true(all(is.na(rows$fao_flag)))
})

test_that("absent or mixed trade metadata is not invented", {
  bare <- dplyr::select(.provenance_trade(), -source, -fao_flag)
  rows <- suppressMessages(
    whep:::.cbs_trade_recovery_rows(.provenance_cbs(), bare, 2017L)
  )
  # An unlabelled record is unknown, not FAOSTAT; a changed value from it is
  # still declared derived.
  expect_true(all(is.na(rows$fao_flag)))
  expect_true(all(is.na(rows$source[
    rows$item_cbs_code != 2514 |
      rows$element == "import"
  ])))
  expect_equal(
    .provenance_of(rows, 2514, "export")$source,
    "trade_capped_at_import"
  )
  # Provenance moves no quantity: the same rows and values either way.
  labelled <- suppressMessages(whep:::.cbs_trade_recovery_rows(
    .provenance_cbs(),
    .provenance_trade(),
    2017L
  ))
  expect_equal(
    dplyr::select(rows, -source, -fao_flag),
    dplyr::select(labelled, -source, -fao_flag)
  )

  # A key summed from two datasets names both, each with its own suffix.
  mixed <- dplyr::mutate(
    .provenance_trade(),
    source = "FAOSTAT_trade + FishStat_trade"
  )
  rows <- suppressMessages(
    whep:::.cbs_trade_recovery_rows(.provenance_cbs(), mixed, 2017L)
  )
  expect_equal(
    .provenance_of(rows, 2764, "import")$source,
    "FAOSTAT_trade + FishStat_trade"
  )
  expect_equal(
    .provenance_of(rows, 2514, "export")$source,
    "FAOSTAT_trade_capped_at_import + FishStat_trade_capped_at_import"
  )
})

test_that("recovered rows bind onto a CBS without fao_flag", {
  # The recovered rows now carry a flag column; a flagless CBS frame must still
  # take them rather than abort on the column it lacks.
  cbs <- dplyr::select(.provenance_cbs(), -fao_flag)
  rows <- suppressMessages(
    whep:::.cbs_trade_recovery_rows(cbs, .provenance_trade(), 2017L)
  )
  bound <- tibble::as_tibble(suppressMessages(
    whep:::.cbs_bind_recovered(cbs, rows)
  ))

  expect_equal(nrow(bound), nrow(cbs) + nrow(rows))
  expect_setequal(names(bound), names(cbs))
})

test_that("recovered provenance survives the whole fixing cascade", {
  # Every balancing step pivots and rejoins the source lookup, so a label set
  # at recovery has to reach the published rows intact.
  raw <- .provenance_cbs()
  attr(raw, ".years") <- 2017L
  attr(raw, ".fao_trade") <- .provenance_trade()
  bare <- raw
  attr(bare, ".fao_trade") <- dplyr::select(
    .provenance_trade(),
    -source,
    -fao_flag
  )

  out <- suppressMessages(whep:::.fix_cbs(raw))
  traded <- dplyr::filter(
    out,
    item_cbs_code %in% c(2764, 2514, 2112),
    element %in% c("import", "export")
  )
  expect_equal(
    .provenance_of(traded, 2764, "import"),
    list(value = 20, source = "FishStat_trade", fao_flag = NA_character_)
  )
  expect_equal(
    .provenance_of(traded, 2514, "export"),
    list(
      value = 50,
      source = "FAOSTAT_trade_capped_at_import",
      fao_flag = NA_character_
    )
  )
  expect_equal(
    .provenance_of(traded, 2112, "export"),
    list(value = 40, source = "FAOSTAT_trade", fao_flag = "E")
  )
  # And moves no quantity anywhere in the cascade.
  unlabelled <- suppressMessages(whep:::.fix_cbs(bare))
  expect_equal(
    dplyr::select(out, -source, -fao_flag),
    dplyr::select(unlabelled, -source, -fao_flag)
  )
})

test_that(".cbs_all_trade names each dataset it combines", {
  fao <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~unit,
    2017L, 170L, 2514, "import", 50, "t"
  )
  fish <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~unit,
    2017L, 170L, 2764, "import", 20, "t",
    2017L, 170L, 2514, "import", 1, "t"
  )
  # The stub stands in for the item bridge only. It stamps the dataset label
  # the real aggregator stamps (whep#1647), which
  # test_cbs_trade_provenance.R checks against the unstubbed function.
  testthat::local_mocked_bindings(
    .aggregate_fao_trade_to_cbs = function(x) {
      data.table::as.data.table(x)[, source := "FAOSTAT_trade"][]
    },
    .package = "whep"
  )

  only_fao <- tibble::as_tibble(whep:::.cbs_all_trade(fao, NULL))
  expect_equal(only_fao$source, "FAOSTAT_trade")
  # The record carries no flag, so the aggregate states none rather than
  # inventing one (whep#1647 carries the column; it stays NA here).
  expect_identical(only_fao$fao_flag, NA_character_)

  both <- suppressMessages(whep:::.cbs_all_trade(fao, fish)) |>
    tibble::as_tibble() |>
    dplyr::arrange(item_cbs_code)
  expect_equal(both$value, c(51, 20))
  expect_equal(
    both$source,
    c("FAOSTAT_trade + FishStat_trade", "FishStat_trade")
  )
})

test_that(".fix_cbs wires trade recovery through the whole cascade", {
  # The only end-to-end coverage of `.fix_cbs()`, and the only place the
  # recovery's wiring is visible: its placement, the source lookup it has to
  # extend (frozen one step earlier, so without that every recovered element
  # ships `source = NA`), and what the destiny cascade does with the created
  # supply. No pin and no network -- the whole chain runs on this tribble.
  # `fao_flag` is carried because the real `.read_cbs()` frame carries it
  # (whep#1037) and the recovered rows cannot: a flagless fixture here is what
  # let the bind go from working to aborting on the real frame unnoticed.
  raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010, "Singapore", 200L, "Wheat and products", 2511, "production", 1000, "FAOSTAT_prod", "A",
    2010, "Singapore", 200L, "Wheat and products", 2511, "food", 800, "FAOSTAT_prod", "A"
  )
  attr(raw, ".years") <- 2010L
  attr(raw, ".fao_trade") <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source,
    2010, 200L, 2807, "import", 620863, "FAOSTAT_trade",
    2010, 200L, 2807, "export", 91318, "FAOSTAT_trade"
  )

  off <- whep:::.fix_cbs(raw, trade_recovery = "none")
  on <- whep:::.fix_cbs(raw, trade_recovery = "net_import")

  # The defect: the trade join can only fill, so rice never reaches the CBS.
  expect_false(2807 %in% off$item_cbs_code)
  rice <- dplyr::filter(on, item_cbs_code == 2807)
  value_of <- function(x) dplyr::pull(dplyr::filter(rice, element == x), value)
  expect_equal(value_of("import"), 620863)
  expect_equal(value_of("export"), 91318)
  expect_equal(value_of("domestic_supply"), 620863 - 91318)
  # Provenance survives the frozen source lookup, and the observation status
  # the created rows cannot have stays missing rather than inherited.
  traded <- dplyr::filter(rice, element %in% c("import", "export"))
  expect_equal(traded$source, c("FAOSTAT_trade", "FAOSTAT_trade"))
  expect_true(all(is.na(traded$fao_flag)))
  # The wheat rows the CBS already had are untouched.
  expect_equal(
    dplyr::filter(on, item_cbs_code == 2511),
    dplyr::filter(off, item_cbs_code == 2511)
  )
  # WHAT THE CASCADE DOES WITH THE CREATED SUPPLY WHEN NOTHING ELSE CAN SPLIT
  # IT, pinned because it is an allocation rule and not an identity. No area
  # in this fixture uses rice, so there is no world-average split either, and
  # the row falls through to the item's default destiny: processing, for rice.
  # On real data this branch is reached only by Meat Meal (2112), which no CBS
  # row anywhere carries, and its default is feed; every other created row
  # takes the world split pinned in the next test.
  expect_equal(value_of("processing"), 620863 - 91318)
})

test_that("a recovered row takes the item's world-average destiny split", {
  # The rule a created row actually meets on real data. It has no destiny of
  # its own and no other year to carry one from, so `.assemble_cbs_destinies()`
  # gives it the item's world-average split -- the fallback every CBS key with
  # no anchor already takes. Measured on a 2005-2015 build at 2010, 933 of the
  # 1,038 created keys (5.27 of 6.57 Mt of their domestic supply) are split this
  # way; the rest are Meat Meal on its default destiny, and 29 small keys that
  # the second processing round reshapes. Here the world is one area, Spain,
  # eating three quarters of its rice and feeding the rest.
  raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010, "Singapore", 200L, "Wheat and products", 2511, "production", 1000, "FAOSTAT_prod", "A",
    2010, "Singapore", 200L, "Wheat and products", 2511, "food", 800, "FAOSTAT_prod", "A",
    2010, "Spain", 203L, "Rice and products", 2807, "production", 1000, "FAOSTAT_prod", "A",
    2010, "Spain", 203L, "Rice and products", 2807, "food", 750, "FAOSTAT_FBS_New", "A",
    2010, "Spain", 203L, "Rice and products", 2807, "feed", 250, "FAOSTAT_FBS_New", "A"
  )
  attr(raw, ".years") <- 2010L
  attr(raw, ".fao_trade") <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source,
    2010, 200L, 2807, "import", 620863, "FAOSTAT_trade",
    2010, 200L, 2807, "export", 91318, "FAOSTAT_trade"
  )

  rice <- whep:::.fix_cbs(raw, trade_recovery = "net_import") |>
    dplyr::filter(area_code == 200L, item_cbs_code == 2807)
  value_of <- function(x) dplyr::pull(dplyr::filter(rice, element == x), value)

  supply <- 620863 - 91318
  expect_equal(value_of("domestic_supply"), supply)
  expect_equal(value_of("food"), 0.75 * supply)
  expect_equal(value_of("feed"), 0.25 * supply)
  expect_false(any(c("processing", "seed", "production") %in% rice$element))
})

test_that("build_commodity_balances validates trade_recovery", {
  expect_error(
    build_commodity_balances(
      example = TRUE,
      options = cbs_options(trade_recovery = "everything")
    ),
    class = "rlang_error"
  )
  expect_warning(
    build_commodity_balances(
      .fixed_data = tibble::tibble(
        year = c(2010L, 2011L),
        area = "Spain",
        area_code = 203L,
        item_cbs = "Wheat and products",
        item_cbs_code = 2511L,
        element = "import",
        value = c(1, 2),
        source = "FAOSTAT_trade"
      ),
      options = cbs_options(trade_recovery = "none")
    ),
    "ignored"
  )
})


# -- trade zeros vs a positive trade record (#866) -----------------------------

# One area, four items, one year. Every branch of the tier-1 fill is here: a
# CBS zero against a positive record, a CBS zero against a zero record, a
# missing CBS value (the case `coalesce()` already handled), and a non-zero CBS
# value that disagrees with the record and must never be overwritten.
.zero_trade_cbs <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source,
    2010, "Lebanon", 121L, "Beverages, Fermented", 2657, "import", 0, "FAOSTAT_FBS_New",
    2010, "Lebanon", 121L, "Beverages, Fermented", 2657, "production", 5000, "FAOSTAT_prod",
    2010, "Lebanon", 121L, "Barley and products", 2513, "import", 0, "FAOSTAT_FBS_New",
    2010, "Lebanon", 121L, "Barley and products", 2513, "production", 100, "FAOSTAT_prod",
    2010, "Lebanon", 121L, "Wheat and products", 2511, "production", 700, "FAOSTAT_prod",
    2010, "Lebanon", 121L, "Maize and products", 2514, "import", 200, "FAOSTAT_FBS_New",
    2010, "Lebanon", 121L, "Maize and products", 2514, "production", 300, "FAOSTAT_prod"
  )
}

.zero_trade_record <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010, 121L, 2657, "import", 366892,
    2010, 121L, 2513, "import", 0,
    2010, 121L, 2511, "import", 400,
    2010, 121L, 2514, "import", 9999
  )
}

.zero_trade_import_of <- function(result, code) {
  result |>
    dplyr::filter(item_cbs_code == code, element == "import") |>
    dplyr::pull(value)
}

test_that("a positive trade record outranks a CBS zero by default", {
  # The decision taken on #866: a CBS zero here is never an observation --
  # measured at 2010 every one carries FAO flag "I" (imputed) or the legacy
  # "S" (standardized), and neither food-balance vintage carries a single
  # official "A" on a trade row -- so the measured flow wins.
  result <- whep:::.cbs_impute_trade(
    .zero_trade_cbs(),
    .zero_trade_record()
  )
  import_of <- function(code) .zero_trade_import_of(result, code)

  # 366,892 t of a real trade record that used to be discarded.
  expect_equal(import_of(2657), 366892)
  # A zero record cannot overwrite a zero CBS value, so nothing is invented.
  expect_equal(import_of(2513), 0)
  # The case `coalesce()` already handled: no CBS row at all, so the record
  # fills it.
  expect_equal(import_of(2511), 400)
  # A non-zero CBS value always wins, whatever the record says.
  expect_equal(import_of(2514), 200)
})

test_that("trade_zero = 'keep' still reproduces the pre-#866 build", {
  # The old behaviour is a selectable alternative, not a removed one: it is
  # what reproduces a build made before the default changed, and what a
  # sensitivity run needs.
  result <- whep:::.cbs_impute_trade(
    .zero_trade_cbs(),
    .zero_trade_record(),
    trade_zero = "keep"
  )
  import_of <- function(code) .zero_trade_import_of(result, code)

  expect_equal(import_of(2657), 0)
  expect_equal(import_of(2513), 0)
  expect_equal(import_of(2511), 400)
  expect_equal(import_of(2514), 200)
})

test_that("the default of the whole cascade prefers the record", {
  # `.cbs_impute_trade()` is private; this pins the default a caller of the
  # exported build actually gets, through `.fix_cbs()`.
  raw <- .zero_trade_cbs()
  attr(raw, ".years") <- 2010
  attr(raw, ".fao_trade") <- .zero_trade_record()

  expect_equal(
    .zero_trade_import_of(whep:::.fix_cbs(raw), 2657),
    366892
  )
  # `sum()` rather than a bare comparison: the final balance drops a row whose
  # value is zero, so under `"keep"` the key is not merely zero, it is gone.
  expect_equal(
    sum(.zero_trade_import_of(whep:::.fix_cbs(raw, trade_zero = "keep"), 2657)),
    0
  )
})

test_that("preferring the record leaves the supply-use identity closed", {
  # The invariant, not a hand-picked total: whatever the branch does to
  # imports, `production + import - export - stock_variation` must still equal
  # domestic supply on every row. This is where the cost of the choice shows
  # up -- the extra import has to land in a destiny.
  purrr::walk(whep:::.cbs_trade_zero_choices(), function(choice) {
    wide <- whep:::.cbs_impute_trade(
      .zero_trade_cbs(),
      .zero_trade_record(),
      trade_zero = choice
    ) |>
      dplyr::select(year, area_code, item_cbs_code, element, value) |>
      tidyr::pivot_wider(names_from = element, values_from = value)

    expect_equal(
      wide$production + wide$import - wide$export - wide$stock_variation,
      wide$domestic_supply
    )
  })
})

test_that("every build says how much trade the zeros disputed", {
  # Reported under either setting: it is what the default recovered, and under
  # `"keep"` it is the only trace the discarded trade leaves -- the row stays,
  # at zero, indistinguishable from an area that genuinely imports nothing.
  expect_message(
    whep:::.cbs_impute_trade(.zero_trade_cbs(), .zero_trade_record()),
    "366892 tonnes"
  )
  # Nothing to say when no zero conflicts with a record.
  expect_no_message(
    whep:::.cbs_impute_trade(
      dplyr::filter(.zero_trade_cbs(), item_cbs_code != 2657),
      dplyr::filter(.zero_trade_record(), item_cbs_code != 2657)
    )
  )
})

test_that("the tier-1 fill counts both elements and validates its choice", {
  # Exports are the mirror case and the riskier half: a created export on a
  # row with no production forces the balancing cascade to invent some.
  expect_equal(
    whep:::.fill_tier1_trade(c(0, NA, 5, 0), c(10, 10, 10, 0), "keep"),
    c(0, 10, 5, 0)
  )
  expect_equal(
    whep:::.fill_tier1_trade(c(0, NA, 5, 0), c(10, 10, 10, 0), "prefer_record"),
    c(10, 10, 5, 0)
  )
  expect_error(
    whep:::.cbs_impute_trade(.zero_trade_cbs(), trade_zero = "always"),
    class = "rlang_error"
  )
  expect_error(
    build_commodity_balances(
      example = TRUE,
      options = cbs_options(trade_zero = "always")
    ),
    class = "rlang_error"
  )
})


# -- .select_best_source -------------------------------------------------------

test_that(".select_best_source prioritises FAOSTAT_prod source", {
  cbs_raw_all <- tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year, ~value, ~source, ~unit,
    "Spain", 203L, "Wheat", 2511L, "production", 2000L, 5000, "FAOSTAT_prod", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "production", 2000L, 4000, "FAOSTAT_FBS_New", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "production", 2000L, 3000, "FAOSTAT_FBS_Old", "tonnes"
  )

  result <- whep:::.select_best_source(cbs_raw_all)
  expect_equal(
    result$value[result$element == "production"],
    5000
  )
})

test_that(".select_best_source coalesces integer and double source values", {
  # Global sources disagree on storage type: the pivoted FAOSTAT_prod /
  # FAOSTAT_FBS_New inherit an integer raw `value`, while the scaled FBS_Old and
  # the other-source mean are doubles. fcoalesce() aborts on a mixed set, so the
  # sources must be coerced to a common numeric type first. Regression for the
  # global CBS build crashing in `Combining CBS sources`.
  cbs_raw_all <- tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year, ~value, ~source, ~unit,
    "China", 41L, "Wheat", 2511L, "production", 2000L, 100L, "FAOSTAT_prod", "tonnes",
    "China", 41L, "Wheat", 2511L, "production", 2000L, 90.5, "FAOSTAT_FBS_Old", "tonnes",
    "Brazil", 21L, "Maize", 2514L, "production", 2000L, 55.2, "FAOSTAT_FBS_Old", "tonnes"
  )
  result <- whep:::.select_best_source(cbs_raw_all)
  expect_type(result$value, "double")
  expect_equal(result$value[result$area_code == 41L], 100)
  expect_equal(result$value[result$area_code == 21L], 55.2)
})

test_that(".select_best_source keys on area_code, not periodized name", {
  # Sources disagree on the `area` name for the same `area_code` (plain name
  # vs periodized polity name). They must still compete on the integer code
  # instead of both surviving and being summed downstream (100 + 90 = 190).
  cbs_raw_all <- tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year, ~value, ~source, ~unit,
    "China, mainland", 41L, "Wheat", 2511L, "production", 2010L, 100, "FAOSTAT_prod", "tonnes",
    "China (PRC)", 41L, "Wheat", 2511L, "production", 2010L, 90, "FAOSTAT_FBS_New", "tonnes"
  )

  selected <- whep:::.select_best_source(cbs_raw_all)
  prod <- selected |> dplyr::filter(element == "production")
  expect_equal(nrow(prod), 1L)
  expect_equal(prod$value, 100)

  formatted <- whep:::.format_cbs_output(selected)
  prod_fmt <- formatted |> dplyr::filter(element == "production")
  expect_equal(nrow(prod_fmt), 1L)
  expect_equal(prod_fmt$value, 100)
})


# -- fao_flag provenance (whep#953) -------------------------------------------

.make_flagged_cbs_raw <- function() {
  tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year, ~value, ~source, ~unit, ~fao_flag,
    "Spain", 203L, "Wheat", 2511L, "production", 2010L, 5000, "FAOSTAT_prod", "tonnes", "A",
    "Spain", 203L, "Wheat", 2511L, "production", 2010L, 4000, "FAOSTAT_FBS_New", "tonnes", "I",
    "Spain", 203L, "Wheat", 2511L, "food", 2010L, 3000, "FAOSTAT_FBS_New", "tonnes", "I",
    "Spain", 203L, "Wheat", 2511L, "seed", 2010L, 100, "FAOSTAT_FBS_Old", "tonnes", "S"
  )
}

test_that(".select_best_source keeps the flag of the selected source", {
  # whep#953: the column was reduced away here, so the documented `fao_flag`
  # was NA in every row of every build. The flag has to follow the value: the
  # sources disagree about provenance on 28.6% of the selection keys of a real
  # 2010-2013 build, so an arbitrary pick would credit one vintage's
  # provenance to another vintage's number.
  selected <- whep:::.select_best_source(.make_flagged_cbs_raw())

  expect_true("fao_flag" %in% names(selected))
  flag_of <- function(el) {
    selected |> dplyr::filter(element == el) |> dplyr::pull(fao_flag)
  }
  # FAOSTAT_prod outranks FBS_New, so "A" wins over "I" on production.
  expect_equal(flag_of("production"), "A")
  expect_equal(flag_of("food"), "I")
  expect_equal(flag_of("seed"), "S")
})

test_that("a supplied flag survives to the long CBS output", {
  # The end-to-end claim of whep#953, over the two steps that dropped it.
  out <- .make_flagged_cbs_raw() |>
    whep:::.select_best_source() |>
    whep:::.format_cbs_output()

  expect_true("fao_flag" %in% names(out))
  expect_false(all(is.na(out$fao_flag)))
  expect_equal(
    out |> dplyr::filter(element == "production") |> dplyr::pull(fao_flag),
    "A"
  )
})

test_that(".select_best_source works when no source carries a flag", {
  # The other branch: nothing upstream reports a flag, so the column is
  # emitted as all-NA rather than being absent from a documented output.
  raw <- .make_flagged_cbs_raw() |> dplyr::select(-fao_flag)
  selected <- whep:::.select_best_source(raw)

  expect_true("fao_flag" %in% names(selected))
  expect_true(all(is.na(selected$fao_flag)))
  expect_equal(nrow(selected), 3L)

  # And the same when the column is there but every value in it is missing,
  # which is a different branch: the fold runs and matches nothing.
  all_na <- .make_flagged_cbs_raw() |>
    dplyr::mutate(fao_flag = NA_character_) |>
    whep:::.select_best_source()
  expect_true(all(is.na(all_na$fao_flag)))
  expect_equal(nrow(all_na), 3L)
})

test_that(".select_best_source folds the averaged sources' flags", {
  # The `mean` branch is the one that really does combine several sources.
  # Agreeing flags are kept; disagreeing ones are reported as NA rather than
  # having one of them stand for the average (whep#581).
  raw <- tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year, ~value, ~source, ~unit, ~fao_flag,
    "Spain", 203L, "Wheat", 2511L, "import", 2010L, 100, "FAOSTAT_CBS", "tonnes", "S",
    "Spain", 203L, "Wheat", 2511L, "import", 2010L, 200, "FAOSTAT_trade", "tonnes", "S",
    "Spain", 203L, "Barley", 2513L, "import", 2010L, 100, "FAOSTAT_CBS", "tonnes", "S",
    "Spain", 203L, "Barley", 2513L, "import", 2010L, 200, "FAOSTAT_trade", "tonnes", "A"
  )
  selected <- whep:::.select_best_source(raw)

  expect_equal(unique(selected$source), "mean")
  agree <- selected |> dplyr::filter(item_cbs_code == 2511L)
  disagree <- selected |> dplyr::filter(item_cbs_code == 2513L)
  expect_equal(agree$fao_flag, "S")
  expect_true(is.na(disagree$fao_flag))
})

test_that(".fold_flags_by is .fold_fao_flag applied per group", {
  # The grouped fold is written vectorised because calling the helper once per
  # group is most of what carrying the flag costs on a real build. It has to
  # be the same rule, so pin the equivalence rather than assert it in a
  # comment: agreeing groups keep their flag, disagreeing ones are absent
  # (which joins as NA), and NA rows never create a group of their own.
  flags <- tibble::tribble(
    ~key, ~fao_flag,
    "agree", "A",
    "agree", "A",
    "disagree", "A",
    "disagree", "E",
    "single", "S",
    "with_na", "I",
    "with_na", NA_character_,
    "all_na", NA_character_
  )
  dt <- data.table::as.data.table(flags)
  vectorised <- whep:::.fold_flags_by(dt[!is.na(fao_flag)], "key")
  per_group <- dt[,
    .(fao_flag = whep:::.fold_fao_flag(fao_flag)),
    by = "key"
  ][!is.na(fao_flag)]

  expect_equal(
    vectorised[order(key)],
    per_group[order(key)],
    ignore_attr = TRUE
  )
  expect_setequal(vectorised$key, c("agree", "single", "with_na"))
  expect_equal(vectorised$fao_flag[vectorised$key == "with_na"], "I")
})

test_that(".collapse_cbs_observations folds the flag with the mean", {
  # This collapse runs over every year of the frame when `historical_data` is
  # supplied, so dropping the flag here would put the whole build back to
  # all-NA on that path alone.
  frame <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    1990L, "Spain", 203L, "Wheat", 2511L, "production", 100, "FAOSTAT_prod", "A",
    1990L, "Spain", 203L, "Wheat", 2511L, "production", 120, "FAOSTAT_prod", "A",
    1991L, "Spain", 203L, "Wheat", 2511L, "production", 100, "FAOSTAT_prod", "A",
    1991L, "Spain", 203L, "Wheat", 2511L, "production", 120, "FAOSTAT_prod", "E"
  )
  result <- whep:::.collapse_cbs_observations(frame)

  expect_true("fao_flag" %in% names(result))
  expect_equal(
    result |> dplyr::filter(year == 1990L) |> dplyr::pull(fao_flag),
    "A"
  )
  expect_true(
    is.na(result |> dplyr::filter(year == 1991L) |> dplyr::pull(fao_flag))
  )

  # It also still works on a frame with no flag column at all.
  no_flag <- whep:::.collapse_cbs_observations(
    dplyr::select(frame, -fao_flag)
  )
  expect_false("fao_flag" %in% names(no_flag))
  expect_equal(nrow(no_flag), 2L)
})

test_that(".extract_source_lookup carries the flag with the source", {
  cbs <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010L, 203L, 2511L, "production", 5000, "FAOSTAT_prod", "A",
    2010L, 203L, 2511L, "food", 3000, "FAOSTAT_FBS_New", "I"
  )
  lookup <- whep:::.extract_source_lookup(data.table::as.data.table(cbs))

  expect_true("fao_flag" %in% names(lookup))
  expect_equal(
    lookup$fao_flag[lookup$element == "production"],
    "A"
  )

  # And it stays absent, rather than becoming NA columns, when the input has
  # no flag at all.
  no_flag <- whep:::.extract_source_lookup(
    data.table::as.data.table(dplyr::select(cbs, -fao_flag))
  )
  expect_false("fao_flag" %in% names(no_flag))
})

test_that(".format_cbs_output folds flags across a summed group", {
  # The output key is coarser than the input's: it drops `item_cbs` and
  # `source`, so several rows can be summed into one. The flag describes the
  # value, so it survives only if every part agrees.
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010L, "Spain", 203L, "Wheat", 2511L, "production", 100, "FAOSTAT_prod", "A",
    2010L, "Spain", 203L, "Wheat and products", 2511L, "production", 200, "FAOSTAT_CBS", "A",
    2010L, "Spain", 203L, "Barley", 2513L, "production", 100, "FAOSTAT_prod", "A",
    2010L, "Spain", 203L, "Barley and products", 2513L, "production", 200, "FAOSTAT_CBS", "S"
  )
  result <- whep:::.format_cbs_output(cbs)

  agree <- result |> dplyr::filter(item_cbs_code == 2511L)
  disagree <- result |> dplyr::filter(item_cbs_code == 2513L)
  expect_equal(agree$value, 300)
  expect_equal(agree$fao_flag, "A")
  expect_equal(disagree$value, 300)
  expect_true(is.na(disagree$fao_flag))
})

test_that("a duplicated (key, source) pair is summed, not counted", {
  # whep#557: with no `fun.aggregate`, dcast falls back to a row count, and it
  # applies that to EVERY cell, so one duplicate anywhere turns the whole table
  # into counts. The two buckets that used to duplicate, 206 and 999, no longer do,
  # which is why this guard is pinned by a test instead of by a measurement.
  cbs_raw_all <- tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year, ~value, ~source, ~unit,
    "Bucket", 206L, "Wheat", 2511L, "production", 2010L, 244000, "FAOSTAT_FBS_Old", "tonnes",
    "Bucket", 206L, "Wheat", 2511L, "production", 2010L, 3103000, "FAOSTAT_FBS_Old", "tonnes",
    "Bucket", 206L, "Maize", 2514L, "production", 2010L, 500, "FAOSTAT_FBS_Old", "tonnes"
  )

  result <- whep:::.select_best_source(cbs_raw_all)
  wheat <- result |> dplyr::filter(item_cbs_code == 2511L)
  maize <- result |> dplyr::filter(item_cbs_code == 2514L)

  expect_equal(nrow(wheat), 1L)
  expect_equal(wheat$value, 3347000)
  # The unduplicated key must keep its tonnes, not become its row count (1).
  expect_equal(maize$value, 500)
})


# -- .cbs_area_labels (whep#580) ----------------------------------------------

# One code, whose `area` label legitimately changes at a period boundary: `area`
# is the periodized polity name, so a multi-year build offers several labels for
# one code. On a real 1850-2023 `cbs_raw_all`, 75 of the 216 codes do (up to
# four labels each) and shuffling the rows flipped the label for 13.
.period_rows <- function() {
  tibble::tribble(
    ~area,                ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~year, ~value, ~source,           ~unit,
    "Utopia (1900-1950)", 300L,       "Wheat",   2511L,          "production", 1940L, 100,    "FAOSTAT_FBS_Old", "tonnes",
    "Utopia (1950-2025)", 300L,       "Wheat",   2511L,          "production", 1990L, 200,    "FAOSTAT_FBS_Old", "tonnes"
  )
}

test_that("a code's area label survives any reordering of the input", {
  # whep#580: the lookup kept the FIRST row seen for an `area_code`, so which
  # period named the code for the whole build was decided by what happened to
  # sort first, and nothing pinned it.
  rows <- .period_rows()

  forward <- whep:::.select_best_source(rows)
  reversed <- whep:::.select_best_source(rows[c(2L, 1L), ])

  expect_equal(unique(forward$area), "Utopia (1900-1950)")
  expect_equal(unique(reversed$area), unique(forward$area))
})

test_that("the label comes from the highest-priority source, not the first row", {
  # The order `.assemble_cbs_sources()` binds its sources in is what actually
  # decided the label, and it is now stated instead of implied: FBS_New outranks
  # FBS_Old wherever it reports the code, however the rows arrive.
  rows <- tibble::tribble(
    ~area,          ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~year, ~value, ~source,           ~unit,
    "Old vintage",  300L,       "Wheat",   2511L,          "production", 1990L, 100,    "FAOSTAT_FBS_Old", "tonnes",
    "New vintage",  300L,       "Wheat",   2511L,          "production", 1990L, 90,     "FAOSTAT_FBS_New", "tonnes"
  )

  expect_equal(unique(whep:::.select_best_source(rows)$area), "New vintage")
  expect_equal(
    unique(whep:::.select_best_source(rows[c(2L, 1L), ])$area),
    "New vintage"
  )
})

test_that("within one source the earliest year names the code", {
  # The second criterion, and the one whep#580 is about: a code's label is a
  # period name, so which YEAR is consulted decides it. Reversing the rows used
  # to swap the answer.
  rows <- tibble::tribble(
    ~area,                ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~year, ~value, ~source,           ~unit,
    "Utopia (1950-2025)", 300L,       "Wheat",   2511L,          "production", 1990L, 200,    "FAOSTAT_FBS_New", "tonnes",
    "Utopia (1900-1950)", 300L,       "Wheat",   2511L,          "production", 1940L, 100,    "FAOSTAT_FBS_New", "tonnes"
  )

  expect_equal(
    unique(whep:::.select_best_source(rows)$area),
    "Utopia (1900-1950)"
  )
  expect_equal(
    unique(whep:::.select_best_source(rows[c(2L, 1L), ])$area),
    "Utopia (1900-1950)"
  )
})

test_that("an unranked source still labels a code it alone reports", {
  # `trade_hist` is not in the source order, so it ranks last -- but a code only
  # that source reports must still come out labelled. `area` is a join key, and
  # an NA there drops the code from four inner joins.
  rows <- tibble::tribble(
    ~area,      ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year, ~value, ~source,      ~unit,
    "Zedland",  400L,       "Wheat",   2511L,          "import", 1950L, 100,    "trade_hist", "tonnes",
    "Aardland", 400L,       "Wheat",   2511L,          "import", 1950L, 90,     "trade_hist", "tonnes"
  )

  expect_equal(unique(whep:::.select_best_source(rows)$area), "Aardland")
  expect_equal(
    unique(whep:::.select_best_source(rows[c(2L, 1L), ])$area),
    "Aardland"
  )
})

test_that("one area_code still yields exactly one area label", {
  # The invariant the value-neutrality checks cannot see (whep#563): a second
  # label for one code splits every join keyed on the area label and its code,
  # without moving a single value.
  labels <- whep:::.cbs_area_labels(
    data.table::as.data.table(.period_rows())
  )

  expect_equal(nrow(labels), 1L)
  expect_equal(labels$area_code, 300L)
  expect_false(anyNA(labels$area))
})


# -- .test_cbs -----------------------------------------------------------------

test_that(".test_cbs adds balance check columns", {
  cbs <- .make_cbs_raw()

  result <- whep:::.test_cbs(cbs)
  expect_true("balance" %in% names(result))
  expect_true("check" %in% names(result))
  expect_true("domestic_supply" %in% names(result))
})

test_that(".test_cbs tolerates missing standard element columns", {
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2023L, "Spain", 203L, "Wheat", 2511L, "production", 100
  )

  result <- whep:::.test_cbs(cbs)

  expect_true(all(c("food", "feed", "import", "export") %in% names(result)))
  expect_equal(result$feed, 0)
  expect_true("check" %in% names(result))
})

test_that(".test_cbs handles empty input, multi_type, and fallback keys", {
  empty_in <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = double(),
    element = character(),
    value = double()
  )
  empty_res <- whep:::.test_cbs(empty_in)
  expect_equal(nrow(empty_res), 0L)
  expect_true(all(
    c(
      "domestic_supply",
      "production",
      "food",
      "feed",
      "ds_destinies",
      "balance",
      "balance2",
      "multi_type",
      "destiny_replacement",
      "check"
    ) %in%
      names(empty_res)
  ))

  # Multi-type item (328 = Primary_area in primary_double) vs Single item,
  # plus double item_cbs_code and factor element column.
  mixed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,         ~item_cbs_code, ~element,          ~value,
    2017L, "ESP-1800-2025", "Seed cotton",     328,            "production",      100,
    2017L, "ESP-1800-2025", "Seed cotton",     328,            "domestic_supply", 100,
    2017L, "ESP-1800-2025", "Palmkernel Cake", 2595,           "import",          500,
    2017L, "ESP-1800-2025", "Palmkernel Cake", 2595,           "domestic_supply", 500,
    2017L, "ESP-1800-2025", "Palmkernel Cake", 2595,           "food",            10
  ) |>
    dplyr::mutate(element = factor(.data$element))
  res_mix <- whep:::.test_cbs(mixed) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code)

  expect_equal(res_mix$multi_type, c("Primary_area", "Single"))
  expect_equal(res_mix$destiny_replacement, c("none", "default_prone"))
  expect_equal(res_mix$check, c(TRUE, FALSE))

  # Two distinct area labels sharing one code must not collapse into one row.
  split_lbl <- tibble::tribble(
    ~year, ~area,     ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~value,
    2017L, "Spain A", 203L,       "Wheat",   2511,           "production", 100,
    2017L, "Spain B", 203L,       "Wheat",   2511,           "production", 200
  )
  res_split <- whep:::.test_cbs(split_lbl)
  expect_equal(nrow(res_split), 2L)
  expect_equal(sort(res_split$production), c(100, 200))

  # Duplicate (id_cols, element) rows fall back to dcast with its warning.
  dup_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~value,
    2017L, "ESP-1800-2025", "Wheat",   2511,           "production", 100,
    2017L, "ESP-1800-2025", "Wheat",   2511,           "production", 50
  )
  expect_warning(
    res_dup <- whep:::.test_cbs(dup_in),
    "defaulting to length"
  )
  expect_equal(res_dup$production, 2)

  # NA key + non-standard element fall back cleanly without dropping rows.
  na_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,       ~value,
    2017L, NA_character_,   "Wheat",   2511,           "production",   40,
    2017L, "ESP-1800-2025", "Wheat",   2511,           "custom_elem",  15
  )
  res_na <- whep:::.test_cbs(na_in)
  expect_equal(nrow(res_na), 2L)
  expect_true("custom_elem" %in% names(res_na))
})


# -- .untest_cbs ---------------------------------------------------------------

test_that(".untest_cbs returns long format without check columns", {
  cbs <- .make_cbs_raw()

  wide <- whep:::.test_cbs(cbs)
  result <- whep:::.untest_cbs(wide)
  expect_true(all(c("element", "value") %in% names(result)))
  expect_false("check" %in% names(result))
  expect_false("balance" %in% names(result))
})


# -- .processed_raw ------------------------------------------------------------

test_that(".processed_raw creates value_proc column", {
  cbs <- .make_cbs_raw() |>
    dplyr::filter(element == "processing")

  cb_proc <- tibble::tribble(
    ~year, ~ProcessedItem, ~item_cbs, ~Product_fraction, ~Value_fraction,
    2000L, "Flour", "Wheat", 0.8, 1.0
  )

  result <- whep:::.processed_raw(cbs, cb_proc)
  expect_true("value_proc" %in% names(result))
  expect_true("processed_item" %in% names(result))
})

# -- Dairy processing pathway (#757) ------------------------------------------

# FAOSTAT's new FBS reports a `processing` destiny for milk that is the milk
# churned into butter and ghee. Without a pathway for it,
# .cbs_redistribute_notprocessed splits that mass onto food/feed/export and
# deletes the processing row, inflating 2010 world milk food by 30.5%.

test_that("cb_processing carries the milk to butter pathway (#757)", {
  dairy <- whep::cb_processing |>
    dplyr::filter(.data$ProcessedItem == "Milk - Excluding Butter")

  expect_equal(nrow(dairy), 1L)
  expect_equal(dairy$item_cbs, "Butter, Ghee")
  # FAO (1997) Technical Conversion Factors, "Butter of Cow Milk" extraction
  # rates: median 4.5% over 69 reporting countries (range 3.3-7.3%).
  expect_equal(dairy$Product_fraction, 0.045)
  expect_equal(dairy$Value_fraction, 1)
})

test_that(".processed_raw turns milk processing into butter (#757)", {
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2010L, "Spain", 203L, "Milk - Excluding Butter", 2848L, "processing", 1000,
    2010L, "Spain", 203L, "Milk - Excluding Butter", 2848L, "food", 4000
  )

  result <- whep:::.processed_raw(cbs, whep::cb_processing)

  expect_equal(nrow(result), 1L)
  expect_equal(result$item_cbs, "Butter, Ghee")
  expect_equal(result$element, "production")
  expect_equal(result$value_proc, 45)
})

test_that(".cbs_redistribute_notprocessed keeps matched processing (#757)", {
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2010L, "Spain", 203L, "Milk", 2848L, "processing", 200,
    2010L, "Spain", 203L, "Milk", 2848L, "food", 500,
    2010L, "Spain", 203L, "Milk", 2848L, "feed", 60,
    2010L, "Spain", 203L, "Milk", 2848L, "export", 240,
    2010L, "Spain", 203L, "Milk", 2848L, "domestic_supply", 760
  ) |>
    dplyr::mutate(source = "FAOSTAT_FBS_New")

  matched <- tibble::tribble(
    ~year, ~area, ~area_code, ~processed_item,
    2010L, "Spain", 203L, "Milk"
  )

  kept <- whep:::.cbs_redistribute_notprocessed(cbs, matched)

  expect_equal(
    dplyr::filter(kept, .data$element == "processing")$value,
    200
  )
  expect_equal(dplyr::filter(kept, .data$element == "food")$value, 500)
  expect_equal(dplyr::filter(kept, .data$element == "export")$value, 240)

  # Negative control: with no pathway the processing is split onto the other
  # destinies and the processing row disappears. This is the #757 mechanism,
  # and the reason the dairy pathway above has to exist. It is now the
  # opt-in "redistribute" treatment (#781).
  unmatched <- matched[0L, ]
  split <- whep:::.cbs_redistribute_notprocessed(
    cbs,
    unmatched,
    unmatched_processing = "redistribute"
  )

  expect_equal(nrow(dplyr::filter(split, .data$element == "processing")), 0L)
  expect_gt(dplyr::filter(split, .data$element == "food")$value, 500)
})

# -- Processing with no pathway (#781) -----------------------------------------

# A `processing` destiny whose item has no pathway in `cb_processing` (raw
# sugar, coconut oil, animal fats, ...) used to be split pro rata onto food,
# feed, other_uses and export, inflating FAOSTAT's food by up to 58% (coconut
# oil, 2010). The default now books it on `other_uses`, the destiny the
# `.cbs_reclassify_processing()` shortfall valve already uses.

.make_unmatched_cbs <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "processing", 200,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "food", 500,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "feed", 60,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "other_uses", 40,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "export", 200,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "production", 1000,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "domestic_supply", 800
  ) |>
    dplyr::mutate(source = "FAOSTAT_FBS_New")
}

.elem_value <- function(df, elem) {
  df |>
    dplyr::filter(.data$element == elem) |>
    dplyr::pull(value) |>
    sum()
}

test_that("unmatched processing goes to other_uses by default (#781)", {
  cbs <- .make_unmatched_cbs()
  no_pathway <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    processed_item = character()
  )

  out <- whep:::.cbs_redistribute_notprocessed(cbs, no_pathway)

  expect_equal(nrow(dplyr::filter(out, .data$element == "processing")), 0L)
  expect_equal(.elem_value(out, "other_uses"), 240)
  # Food, feed and export are what FAOSTAT reported, untouched.
  expect_equal(.elem_value(out, "food"), 500)
  expect_equal(.elem_value(out, "feed"), 60)
  expect_equal(.elem_value(out, "export"), 200)
  # No mass leaves the domestic uses: supply is unchanged.
  expect_equal(.elem_value(out, "domestic_supply"), 800)
})

test_that("unmatched processing keeps its row under 'processing' (#781)", {
  cbs <- .make_unmatched_cbs()
  no_pathway <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    processed_item = character()
  )

  out <- whep:::.cbs_redistribute_notprocessed(
    cbs,
    no_pathway,
    unmatched_processing = "processing"
  )

  expect_equal(.elem_value(out, "processing"), 200)
  expect_equal(.elem_value(out, "other_uses"), 40)
  expect_equal(.elem_value(out, "food"), 500)
  expect_equal(.elem_value(out, "domestic_supply"), 800)
})

test_that("'redistribute' splits unmatched processing pro rata (#781)", {
  cbs <- .make_unmatched_cbs()
  no_pathway <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    processed_item = character()
  )

  out <- whep:::.cbs_redistribute_notprocessed(
    cbs,
    no_pathway,
    unmatched_processing = "redistribute"
  )

  # Shares over food + feed + other_uses + export = 800.
  expect_equal(.elem_value(out, "food"), 500 + 200 * 500 / 800)
  expect_equal(.elem_value(out, "export"), 200 + 200 * 200 / 800)
  expect_equal(.elem_value(out, "other_uses"), 40 + 200 * 40 / 800)
  expect_equal(.elem_value(out, "processing"), 0)
})

test_that("unmatched processing with no other destiny keeps its mass (#781)", {
  # Under "redistribute" an item whose only destiny is processing has no
  # share to split on, and the processing mass vanished outright.
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "processing", 300,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "production", 300,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "domestic_supply", 300
  ) |>
    dplyr::mutate(source = "FAOSTAT_FBS_New")
  no_pathway <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    processed_item = character()
  )

  out <- whep:::.cbs_redistribute_notprocessed(cbs, no_pathway)

  expect_equal(.elem_value(out, "other_uses"), 300)
  expect_equal(.elem_value(out, "domestic_supply"), 300)
})

test_that("'redistribute' keeps mass when destiny shares are unusable (#179)", {
  no_pathway <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    processed_item = character()
  )
  base <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "processing", 300,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "production", 300
  )
  zero_dest <- dplyr::bind_rows(
    base,
    tibble::tribble(
      ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
      2010L, "Spain", 203L, "Coconut Oil", 2578L, "food", 0,
      2010L, "Spain", 203L, "Coconut Oil", 2578L, "export", 0
    )
  )
  none_dest <- base

  for (cbs in list(zero_dest, none_dest)) {
    cbs$source <- "FAOSTAT_FBS_New"
    out <- whep:::.cbs_redistribute_notprocessed(
      cbs,
      no_pathway,
      unmatched_processing = "redistribute"
    )
    destinies <- c("food", "feed", "other_uses", "export")
    expect_equal(
      sum(out$value[out$element %in% destinies]),
      300
    )
    expect_false(anyNA(out$value))
  }
})

test_that("'redistribute' does not duplicate mass on an NA destiny (#179)", {
  no_pathway <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    processed_item = character()
  )
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "processing", 300,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "production", 300,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "food", NA,
    2010L, "Spain", 203L, "Coconut Oil", 2578L, "export", 100
  ) |>
    dplyr::mutate(source = "FAOSTAT_FBS_New")
  out <- whep:::.cbs_redistribute_notprocessed(
    cbs,
    no_pathway,
    unmatched_processing = "redistribute"
  )
  destinies <- c("food", "feed", "other_uses", "export")
  # 100 booked export plus the 300 processed, all routed to export.
  expect_equal(sum(out$value[out$element %in% destinies]), 400)
  expect_equal(out$value[out$element == "export"], 400)
})

test_that("build_commodity_balances validates unmatched_processing", {
  expect_error(
    build_commodity_balances(
      example = TRUE,
      options = cbs_options(unmatched_processing = "food")
    ),
    class = "rlang_error"
  )
  expect_warning(
    build_commodity_balances(
      .fixed_data = tibble::tibble(
        year = c(2010L, 2011L),
        area = "Spain",
        area_code = 203L,
        item_cbs = "Wheat and products",
        item_cbs_code = 2511L,
        element = "import",
        value = c(1, 2),
        source = "FAOSTAT_trade"
      ),
      options = cbs_options(unmatched_processing = "redistribute")
    ),
    "ignored"
  )
})

test_that("unmatched_processing rejects an unknown choice (#781)", {
  expect_error(
    whep:::.cbs_redistribute_notprocessed(
      .make_unmatched_cbs(),
      tibble::tibble(
        year = integer(),
        area = character(),
        area_code = integer(),
        processed_item = character()
      ),
      unmatched_processing = "food"
    ),
    class = "rlang_error"
  )
})


test_that(".resolve_processed_production keeps read production (#757)", {
  items <- tibble::tribble(
    ~item_cbs, ~item_cbs_code, ~group,
    "Butter, Ghee", 2740L, "Livestock products",
    "Soyabean Oil", 2571L, "Crop products"
  )

  observed <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2000L, 203L, 2740L, "production", 7000,
    2010L, 203L, 2740L, "production", 9000
  )

  # The old FBS records a trace of milk processing, so the pathway emits a
  # butter row worth nothing in 2000. It must not cancel the read value.
  processed <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2000L, 203L, 2740L, "production", 0,
    2010L, 203L, 2740L, "production", 8900
  )

  result <- whep:::.resolve_processed_production(observed, processed, items)

  expect_equal(result$observed$year, 2000L)
  expect_equal(result$observed$value, 7000)
  expect_equal(result$processed$year, 2010L)
  expect_equal(result$processed$value, 8900)
})

test_that(".resolve_processed_production leaves crop products alone (#757)", {
  items <- tibble::tribble(
    ~item_cbs, ~item_cbs_code, ~group,
    "Soyabean Oil", 2571L, "Crop products"
  )

  # Crop production is already dropped wholesale upstream, so `observed` never
  # carries it. A zero-valued crop estimate must still survive, because that
  # is the pre-#757 behaviour for every existing pathway.
  processed <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010L, 203L, 2571L, "production", 0
  )

  result <- whep:::.resolve_processed_production(
    processed[0L, ],
    processed,
    items
  )

  expect_equal(nrow(result$processed), 1L)
  expect_equal(result$processed$value, 0)
})


test_that(".prepare_cb_processing_for_cbs excludes unconditional beer grains", {
  cb_proc <- tibble::tribble(
    ~ProcessedItem, ~item_cbs, ~Product_fraction, ~Value_fraction, ~Required,
    "Barley and products", "Beer", 6.55, 0.9, NA_real_,
    "Hops", "Beer", 0.28, NA_real_, NA_real_,
    "Maize and products", "Beer", 6.55, NA_real_, NA_real_,
    "Maize and products", "Sweeteners, Other", 0.3, NA_real_, NA_real_
  )

  result <- whep:::.prepare_cb_processing_for_cbs(cb_proc)

  beer_inputs <- result |>
    dplyr::filter(.data$item_cbs == "Beer") |>
    dplyr::pull(.data$ProcessedItem)

  expect_setequal(beer_inputs, c("Barley and products", "Hops"))
  expect_true(any(
    result$ProcessedItem == "Maize and products" &
      result$item_cbs == "Sweeteners, Other"
  ))
})


# -- .select_best_source FBS harmonization ------------------------------------

.make_select_best_source_input <- function() {
  tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year,
    ~value, ~source, ~unit,
    "Spain", 203L, "Wheat", 2511L, "food", 2010L,
    1000, "FAOSTAT_FBS_Old", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2010L,
    1050, "FAOSTAT_FBS_New", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2011L,
    1020, "FAOSTAT_FBS_Old", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2011L,
    1071, "FAOSTAT_FBS_New", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2005L,
    900, "FAOSTAT_FBS_Old", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2015L,
    1200, "FAOSTAT_FBS_New", "tonnes"
  )
}

test_that(".select_best_source scales FBS_Old to FBS_New level", {
  input <- .make_select_best_source_input()
  result <- whep:::.select_best_source(input)

  val_2005 <- result |>
    dplyr::filter(year == 2005) |>
    dplyr::pull(value)
  expect_true(val_2005 > 900)
  expect_true(val_2005 < 1000)

  val_2015 <- result |>
    dplyr::filter(year == 2015) |>
    dplyr::pull(value)
  expect_equal(val_2015, 1200)

  src_2005 <- result |>
    dplyr::filter(year == 2005) |>
    dplyr::pull(source)
  expect_equal(src_2005, "FAOSTAT_FBS_Old_scaled")

  src_2015 <- result |>
    dplyr::filter(year == 2015) |>
    dplyr::pull(source)
  expect_equal(src_2015, "FAOSTAT_FBS_New")
})

test_that("a scaled FBS_Old value keeps FBS_Old's flag (whep#953)", {
  # `FAOSTAT_FBS_Old_scaled` is FBS_Old's own number times an overlap ratio,
  # so it is the same observation and carries the same flag -- not FBS_New's,
  # even though FBS_New supplied the ratio.
  result <- .make_select_best_source_input() |>
    dplyr::mutate(
      fao_flag = dplyr::if_else(source == "FAOSTAT_FBS_New", "I", "S")
    ) |>
    whep:::.select_best_source()

  scaled <- result |> dplyr::filter(source == "FAOSTAT_FBS_Old_scaled")
  expect_gt(nrow(scaled), 0L)
  expect_true(all(scaled$fao_flag == "S"))
})

test_that(".select_best_source uses dataset-specific source names", {
  input <- tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year,
    ~value, ~source, ~unit,
    "Spain", 203L, "Wheat", 2511L, "production", 2010L,
    5000, "FAOSTAT_prod", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2010L,
    3000, "FAOSTAT_FBS_New", "tonnes"
  )

  result <- whep:::.select_best_source(input)

  valid_sources <- c(
    "FAOSTAT_prod",
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_Old",
    "FAOSTAT_FBS_Old_scaled",
    "FAOSTAT_CBS",
    "FAOSTAT_trade",
    "mean"
  )
  expect_true(all(result$source %in% valid_sources))
  expect_false(any(result$source %in% c("Primary", "FBS_New", "FBS_Old")))
})


# -- historical CBS rows -------------------------------------------------------

test_that(".prepare_historical_cbs reports rows with no area", {
  # whep#1489: the CBS reader shares the harmonized table with the production
  # reader, so a polity with no FAOSTAT area is skipped -- and reported --
  # here too, never routed to bucket 999.
  historical <- tibble::tribble(
    ~year, ~area_code, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    1950L, 203L,       "ESP-1800-2025", "15",            "tonnes", 100,
    1950L, NA,         "TAN-1922-1964", "15",            "tonnes", 40
  )

  expect_message(
    result <- whep:::.prepare_historical_cbs(historical, years = 1950L),
    class = "whep_inform_historical_no_area"
  )

  expect_equal(result$area_code, 203L)
  expect_equal(result$value, 100)
})

test_that(".prepare_historical_cbs accepts generic production-shaped rows", {
  historical <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value, ~source,
    1950L, 203L, "15.0", "tonnes", 100, "future_source",
    1950L, 203L, "15.0", "tonnes", 120, "historical_future_source",
    1950L, 203L, "15.0", "ha", 10, "future_source",
    1800L, 203L, "15.0", "tonnes", 999, "future_source"
  )

  result <- whep:::.prepare_historical_cbs(
    historical,
    years = 1950:1951
  )

  expect_equal(nrow(result), 1L)
  expect_equal(result$year, 1950L)
  expect_equal(result$area, "Spain")
  expect_equal(result$item_cbs, "Wheat and products")
  expect_equal(result$item_cbs_code, 2511L)
  expect_equal(result$element, "production")
  expect_equal(result$value, 110)
  expect_true(stringr::str_starts(result$source, "historical_"))
})

test_that(".prepare_historical_cbs names the 'Missing' bullet with an
  {.field x} cross, not a bare unnamed line", {
  # `"x" <- "Missing: ..."` inside the `c()` call passed to cli_abort() was
  # an assignment, not a named c() element, so the bullet lost its
  # cross-mark formatting (whep#172).
  cnd <- rlang::catch_cnd(
    whep:::.prepare_historical_cbs(
      data.frame(area_code = 1L),
      years = 1900:1901
    )
  )

  # The cross-mark bullet renders as unicode "✖" or ASCII "x" depending on
  # `cli.unicode`; either way it must be its own bulleted line, not appended
  # bare onto the message with no marker at all.
  expect_true(stringr::str_detect(
    rlang::cnd_message(cnd),
    "(✖|x) Missing: year and value\\."
  ))
})

test_that(".cbs_extend_historical preserves observed historical sources", {
  cbs_raw0 <- tibble::tibble(
    year = c(1950L, 1961L),
    area = "Spain",
    area_code = 203L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    element = "food",
    value = c(50, 100),
    source = c("historical_test", "FAOSTAT_FBS_Old")
  )
  inputs <- list(
    primary_cbs_area = tibble::tibble(
      year = 1950:1961,
      area = "Spain",
      area_code = 203L,
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      area_ha = 1
    ),
    # The gdp/population pin is keyed by ISO3 in a column called `area_code`,
    # and .read_land_areas_wide() emits the reporting bucket: both proxies are
    # resolved onto the frame's own `area_code` rather than joined on a label.
    gdp_pop = tibble::tibble(
      year = 1950:1961,
      area = "Spain",
      area_code = "ESP",
      pop = 1:12
    ),
    land_areas_wide = tibble::tibble(
      year = 1950:1961,
      area_code = 203L,
      Cropland = 1,
      Pasture = 0,
      agriland = 1
    )
  )

  result <- whep:::.cbs_extend_historical(cbs_raw0, inputs, 1950:1961)

  observed <- result |>
    dplyr::filter(.data$year == 1950L, .data$element == "food")
  filled <- result |>
    dplyr::filter(.data$year == 1951L, .data$element == "food")

  expect_equal(observed$value, 50)
  expect_equal(observed$source, "historical_test")
  expect_false(is.na(filled$value))
  expect_equal(filled$source, "historical_fill")
})

test_that(".fill_with_proxies keys its proxies on the polity, not the name", {
  # Three name vocabularies used to meet at this join. The frame carries
  # `polity_name` (.aggregate_to_polities() renames it to `area`), which is
  # periodized: FAO area 3 arrives as "Albania (1913-2025)". The gdp/population
  # pin calls it "Albania" and keys itself by ISO3; the LUH2 land table used to
  # carry the crosswalk's static "Albania" too. So `by = c("year", "area")`
  # matched neither, and the row kept its gaps. Measured on main: 57 of the pin's
  # 196 names (8,263 rows, 27.8%) and 96 of the LUH2 labels (41.7% of land rows)
  # are names no builder emits, and coverage of the pre-1962 frame's (year,
  # polity) cells was 13,664 of 22,624 for `pop` and 402 of 606 for `agriland`
  # over 1900-1902, against 18,480 and 567 once keyed on polity_code.
  #
  # Fixture rather than shipped data: neither proxy table is exported, both only
  # exist inside a build, and the frame they fill is assembled mid-pipeline.
  frame <- tibble::tibble(
    year = 1950:1953,
    area = "Albania (1913-2025)",
    area_code = 3L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    food = c(100, NA, NA, NA),
    other_uses = NA_real_,
    feed = c(10, NA, NA, NA),
    processing = NA_real_
  )
  gdp_pop <- tibble::tibble(
    year = 1950:1953,
    area = "Albania",
    area_code = "ALB",
    pop = c(1000, 1100, 1200, 1300)
  )
  land_wide <- tibble::tibble(
    year = 1950:1953,
    area_code = 3L,
    Cropland = 1,
    Pasture = 1,
    agriland = c(2, 2.2, 2.4, 2.6)
  )

  result <- whep:::.fill_with_proxies(frame, gdp_pop, land_wide)

  # Both destinies follow their proxy's growth rate: +10% a year for population,
  # +10% a year for agricultural land.
  expect_equal(result$food, c(100, 110, 120, 130))
  expect_equal(result$feed, c(10, 11, 12, 13))
  expect_equal(nrow(result), nrow(frame))
  expect_false("polity_code" %in% names(result))
})

test_that(".fill_with_proxies reaches a bucket its label misnames", {
  # whep#698. The frame's `area` is ONE label for the whole build, so it names
  # one period of a code; the proxy side resolves per year with the pre-1962
  # back-cast anchored at 1961. For FAO area 29 those are two different
  # polities -- the label says `BDI-1962-2025`, the anchor says
  # `BDI-1922-1962` -- and while the fill was keyed on `polity_code` the two
  # never met, so Burundi's whole pre-1962 series went through the historical
  # fill with no population proxy at all. Measured on a real
  # `build_commodity_balances(prim, 1955, 1965)` frame: 35 of 1,267
  # (`area_code`, `area`, `year`) keys resolved to a different polity that way
  # and 70 more to none.
  #
  # Keyed on the reporting bucket both sides say 29 and the label is not
  # consulted at all.
  frame <- tibble::tibble(
    year = 1955:1957,
    area = "Burundi",
    area_code = 29L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    food = c(100, NA, NA),
    other_uses = NA_real_,
    feed = NA_real_,
    processing = NA_real_
  )
  gdp_pop <- tibble::tibble(
    year = 1955:1957,
    area = "Burundi",
    area_code = "BDI",
    pop = c(1000, 1100, 1210)
  )
  land_wide <- tibble::tibble(
    year = 1955:1957,
    area_code = 29L,
    Cropland = 1,
    Pasture = 1,
    agriland = 2
  )

  result <- whep:::.fill_with_proxies(frame, gdp_pop, land_wide)

  expect_false(any(is.na(result$pop)))
  expect_equal(result$food, c(100, 110, 121))
})

test_that(".fill_with_proxies gives a promoted member its own population", {
  # The other half of whep#698, and the reason re-keying on `polity_code` would
  # have been wrong. `.unfold_rest_of_world()` promotes a member's
  # `polity_area_code` but NOT its `polity_code`, so every promoted member
  # still answers `ROW-1850-2025` and carries the shared label "Rest of World".
  # Keyed on the polity, all of them collapsed onto one proxy row holding the
  # SUM of their populations -- measured on the real pin, four pin rows shared
  # `(year, ROW-1850-2025)` while no two shared a `(year, polity_area_code)` --
  # and four buckets of a real 1955-1965 frame were being grown on that sum.
  #
  # Equatorial Guinea's population is flat here and Syria's quadruples, so the
  # bucket-keyed fill leaves food flat while the polity-keyed one would have
  # nearly doubled it.
  frame <- tibble::tibble(
    year = 1955:1957,
    area = "Rest of World",
    area_code = 61L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    food = c(100, NA, NA),
    other_uses = NA_real_,
    feed = NA_real_,
    processing = NA_real_
  )
  gdp_pop <- tibble::tibble(
    year = rep(1955:1957, 2L),
    area = rep(c("Equatorial Guinea", "Syria"), each = 3L),
    area_code = rep(c("GNQ", "SYR"), each = 3L),
    pop = c(100, 100, 100, 1000, 2000, 4000)
  )
  land_wide <- tibble::tibble(
    year = 1955:1957,
    area_code = 61L,
    Cropland = 1,
    Pasture = 1,
    agriland = 2
  )

  result <- whep:::.fill_with_proxies(frame, gdp_pop, land_wide)

  expect_equal(result$pop, c(100, 100, 100))
  expect_equal(result$food, c(100, 100, 100))
})

test_that(".fill_with_proxies grows Rest of World on its members' population", {
  # whep#724. Bucket 999 used to have no proxy at all, so its pre-1961 series
  # stopped dead at 1961. Its rows describe FABIO's Rest-of-World members, so
  # it grows on their summed population: 500, 600, 1200 here, which takes the
  # 1952 anchor of 120 back to 50 and 60. Spain is no member and must not
  # count, and the members' own buckets keep their own populations.
  frame <- tibble::tibble(
    year = 1950:1952,
    area = "Rest of World",
    area_code = 999L,
    item_cbs = "Straw",
    item_cbs_code = 2105L,
    food = NA_real_,
    other_uses = c(NA, NA, 120),
    feed = c(NA, NA, 30),
    processing = NA_real_
  )
  gdp_pop <- tibble::tibble(
    year = rep(1950:1952, 3L),
    area = rep(c("Equatorial Guinea", "Syria", "Spain"), each = 3L),
    area_code = rep(c("GNQ", "SYR", "ESP"), each = 3L),
    pop = c(100, 100, 100, 400, 500, 1100, 9000, 1, 9000)
  )
  land_wide <- tibble::tibble(
    year = 1950:1952,
    area_code = 999L,
    Cropland = 1,
    Pasture = 1,
    agriland = c(1, 2, 3)
  )

  result <- whep:::.fill_with_proxies(frame, gdp_pop, land_wide)

  expect_equal(result$pop, c(500, 600, 1200))
  expect_equal(result$other_uses, c(50, 60, 120))
  expect_equal(result$feed, c(10, 20, 30))
})

test_that(".fill_with_proxies leaves Rest of World unproxied under 'none'", {
  # The alternative stays selectable: no proxy, so bucket 999's pre-1962
  # series ends where its observations do.
  frame <- tibble::tibble(
    year = 1950:1952,
    area = "Rest of World",
    area_code = 999L,
    item_cbs = "Straw",
    item_cbs_code = 2105L,
    food = NA_real_,
    other_uses = c(NA, NA, 120),
    feed = c(NA, NA, 30),
    processing = NA_real_
  )
  gdp_pop <- tibble::tibble(
    year = 1950:1952,
    area = "Syria",
    area_code = "SYR",
    pop = c(1000, 1100, 1200)
  )
  land_wide <- tibble::tibble(
    year = 1950:1952,
    area_code = 999L,
    Cropland = 1,
    Pasture = 1,
    agriland = c(1, 2, 3)
  )

  result <- whep:::.fill_with_proxies(
    frame,
    gdp_pop,
    land_wide,
    aggregate_proxy = "none"
  )

  expect_true(all(is.na(result$pop)))
  expect_true(all(is.na(result$agriland)))
  expect_equal(result$other_uses, c(NA, NA, 120))
  expect_equal(result$feed, c(NA, NA, 30))
})

test_that(".fill_with_proxies rejects an unknown aggregate_proxy", {
  expect_error(
    whep:::.fill_with_proxies(
      tibble::tibble(),
      tibble::tibble(),
      tibble::tibble(),
      aggregate_proxy = "world"
    ),
    class = "rlang_error"
  )
})

# -- historical trade wiring (issue #141) -------------------------------------

.empty_cbs_component <- function() {
  # Internal CBS helpers receive data.tables in production; mirror that here.
  data.table::data.table(
    year = integer(),
    area = character(),
    area_code = integer(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    value = numeric(),
    unit = character()
  )
}

.make_trade_hist_inputs <- function(with_trade_hist = TRUE) {
  primary_cbs <- data.table::data.table(
    year = 1950L,
    area = "Spain",
    area_code = 203L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    element = "production",
    value = 5000,
    unit = "tonnes"
  )
  trade_hist <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    ~unit,
    1950L, "Spain", 203L, "Wheat and products", 2511L, "import", 700,
    "tonnes",
    1950L, "Spain", 203L, "Wheat and products", 2511L, "export", 200,
    "tonnes"
  ) |>
    data.table::as.data.table()
  list(
    fbs_new = .empty_cbs_component(),
    fbs_old = .empty_cbs_component(),
    cbs_animals = .empty_cbs_component(),
    cbs_crops = .empty_cbs_component(),
    primary_cbs = primary_cbs,
    crop_residues = .empty_cbs_component(),
    trade_hist = if (with_trade_hist) trade_hist else NULL
  )
}

test_that(".assemble_cbs_sources binds historical trade under its source", {
  inputs <- .make_trade_hist_inputs()
  empty <- .empty_cbs_component()

  result <- whep:::.assemble_cbs_sources(
    inputs,
    empty,
    empty,
    empty,
    whep::items_full
  )

  hist_rows <- result |>
    dplyr::filter(.data$source == "trade_hist")
  expect_equal(nrow(hist_rows), 2L)
  expect_setequal(hist_rows$element, c("import", "export"))
  expect_equal(
    hist_rows |> dplyr::filter(element == "import") |> dplyr::pull(value),
    700
  )
})

# A `.cbs_pp_items()` item reported by FAOSTAT_prod and FBS_New, with trade in
# FBS_New and FAOSTAT_trade too: every element a relabelled copy could come
# from (whep#1189).
.make_pp_item_inputs <- function(with_prod = TRUE) {
  pp_row <- function(element, value) {
    data.table::data.table(
      year = 2015L,
      area = "Spain",
      area_code = 203L,
      item_cbs = "Hops",
      item_cbs_code = 677L,
      element = element,
      value = value,
      unit = "tonnes"
    )
  }
  fbs_new <- data.table::rbindlist(list(
    pp_row("production", 100),
    pp_row("import", 30),
    pp_row("export", 50),
    pp_row("domestic_supply", 80)
  ))
  empty <- .empty_cbs_component()
  list(
    fbs_new = fbs_new,
    fbs_old = empty,
    cbs_animals = empty,
    cbs_crops = empty,
    primary_cbs = if (with_prod) pp_row("production", 100) else empty,
    crop_residues = empty,
    trade = data.table::rbindlist(list(
      pp_row("import", 31),
      pp_row("export", 49)
    ))
  )
}

.assemble_pp_item <- function(inputs) {
  empty <- .empty_cbs_component()
  whep:::.assemble_cbs_sources(
    inputs,
    empty,
    inputs$trade,
    empty,
    whep::items_full
  )
}

test_that(".assemble_cbs_sources copies only production to processing_primary", {
  result <- .assemble_pp_item(.make_pp_item_inputs()) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$element == "processing_primary")

  # One copy per source that reports production -- not one per element.
  expect_setequal(result$source, c("FAOSTAT_prod", "FAOSTAT_FBS_New"))
  expect_equal(nrow(result), 2L)
  expect_true(all(result$value == 100))
})

test_that("processing_primary equals production when FAOSTAT_prod is absent", {
  # Without the top-ranked source, selection falls through to FBS_New and to
  # the non-primary mean. A copy of every element would sum FBS_New's
  # production, trade and supply into one cell (260) and let FAOSTAT_trade's
  # import/export reach the key as well.
  selected <- .assemble_pp_item(.make_pp_item_inputs(with_prod = FALSE)) |>
    whep:::.select_best_source() |>
    tibble::as_tibble()
  value_of <- function(el) {
    selected |>
      dplyr::filter(.data$element == el) |>
      dplyr::pull(value)
  }

  expect_equal(value_of("processing_primary"), value_of("production"))
  expect_equal(value_of("processing_primary"), 100)
})

test_that("historical trade reaches pre-1961 CBS import/domestic supply", {
  ext_inputs <- list(
    primary_cbs_area = tibble::tibble(
      year = 1950L,
      area = "Spain",
      area_code = 203L,
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      area_ha = 1
    ),
    # Both proxies are resolved onto the frame's own `area_code`, not joined on
    # an area label: the gdp/population pin is keyed by ISO3 in `area_code`, and
    # .read_land_areas_wide() emits the reporting bucket.
    gdp_pop = tibble::tibble(
      year = 1950L,
      area = "Spain",
      area_code = "ESP",
      pop = 10
    ),
    land_areas_wide = tibble::tibble(
      year = 1950L,
      area_code = 203L,
      Cropland = 1,
      Pasture = 0,
      agriland = 1
    )
  )
  empty <- .empty_cbs_component()

  run_extension <- function(with_trade_hist) {
    inputs <- .make_trade_hist_inputs(with_trade_hist)
    whep:::.assemble_cbs_sources(
      inputs,
      empty,
      empty,
      empty,
      whep::items_full
    ) |>
      whep:::.select_best_source() |>
      tibble::as_tibble() |>
      whep:::.cbs_extend_historical(ext_inputs, 1950L)
  }

  value_1950 <- function(ext, el) {
    ext |>
      dplyr::filter(.data$year == 1950L, .data$element == el) |>
      dplyr::pull(value)
  }

  with_hist <- run_extension(TRUE)
  expect_equal(value_1950(with_hist, "import"), 700)
  expect_equal(value_1950(with_hist, "export"), 200)
  # Domestic supply is production plus imports minus exports: 5000 + 700 - 200.
  expect_equal(value_1950(with_hist, "domestic_supply"), 5500)

  # Without historical trade, pre-1961 has no import/export evidence at all.
  without_hist <- run_extension(FALSE)
  expect_length(value_1950(without_hist, "import"), 0L)
  expect_length(value_1950(without_hist, "domestic_supply"), 0L)
})


# -- .format_cbs_output -------------------------------------------------------

test_that(".format_cbs_output returns long format with source column", {
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element,
    ~value, ~source,
    2000L, "Spain", 203L, "Wheat", 2511L, "production", 5000, "FAOSTAT_prod",
    2000L, "Spain", 203L, "Wheat", 2511L, "food", 3000, "FAOSTAT_FBS_New",
    2000L, "Spain", 203L, "Wheat", 2511L, "feed", 1000, "FAOSTAT_FBS_New",
    2000L, "Spain", 203L, "Wheat", 2511L, "import", 500, "FAOSTAT_trade",
    2000L, "Spain", 203L, "Wheat", 2511L, "export", 200, "FAOSTAT_trade",
    2000L, "Spain", 203L, "Wheat", 2511L, "seed", 100, "FAOSTAT_FBS_Old",
    2000L, "Spain", 203L, "Wheat", 2511L, "other_uses", 50, "mean",
    2000L, "Spain", 203L, "Wheat", 2511L, "processing", 150, "Processed",
    2000L, "Spain", 203L, "Wheat", 2511L, "domestic_supply", 4300, "FAOSTAT_FBS_New",
    2000L, "Spain", 203L, "Wheat", 2511L, "stock_variation", 0, "mean"
  )

  result <- whep:::.format_cbs_output(cbs)

  expect_true("element" %in% names(result))
  expect_true("source" %in% names(result))
  expect_false("production" %in% names(result))

  prod_src <- result |>
    dplyr::filter(element == "production") |>
    dplyr::pull(source)
  expect_equal(prod_src, "FAOSTAT_prod")
})


test_that(".format_cbs_output keeps processing_primary (whep#143)", {
  # domestic_supply is built upstream to include processing_primary as one
  # of its summed destinies (.reestimate_domestic_supply(),
  # .apply_filled_shares()), so dropping the element here breaks
  # sum(uses) == domestic_supply for the pp_items whose entire domestic
  # supply is destined for processing (e.g. Seed cotton).
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element,
    ~value, ~source,
    2000L, "Spain", 203L, "Seed cotton", 2559L, "production",
    5000, "FAOSTAT_prod",
    2000L, "Spain", 203L, "Seed cotton", 2559L, "processing_primary",
    5000, "FAOSTAT_prod",
    2000L, "Spain", 203L, "Seed cotton", 2559L, "domestic_supply",
    5000, "FAOSTAT_prod"
  )

  result <- whep:::.format_cbs_output(cbs)

  expect_true("processing_primary" %in% result$element)
  pp_value <- result |>
    dplyr::filter(element == "processing_primary") |>
    dplyr::pull(value)
  expect_equal(pp_value, 5000)
})


# -- .wide_cbs_to_long ---------------------------------------------------------

test_that(".wide_cbs_to_long handles long format input", {
  long_input <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source,
    2000L, 203L, 2511L, "production", 5000, "FAOSTAT_prod",
    2000L, 203L, 2511L, "food", 3000, "FAOSTAT_FBS_New"
  )

  result <- whep:::.wide_cbs_to_long(long_input)
  expect_true("item_cbs" %in% names(result))
  expect_equal(nrow(result), 2L)
})


# -- trade imputation exclusions -----------------------------------------------

test_that("trade imputation excludes ethanol, sugar cane, sugar beet", {
  no_residual <- c(2659L, 2536L, 2537L)
  tradeable_items <- c(2511L, 2659L, 2536L, 2537L)

  is_tradeable <- tradeable_items %in%
    tradeable_items &
    !tradeable_items %in% no_residual

  expect_true(is_tradeable[1])
  expect_false(is_tradeable[2])
  expect_false(is_tradeable[3])
  expect_false(is_tradeable[4])
})


# -- year range defaults -------------------------------------------------------

test_that("build_commodity_balances defaults to end_year 2023", {
  formals_cbs <- formals(whep::build_commodity_balances)
  expect_equal(formals_cbs$end_year, 2023)
})


# -- deduplication --------------------------------------------------------------

test_that(".format_cbs_output removes duplicate rows", {
  df <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source,
    2000L, 203L, 2511L, "production", 100, "FAOSTAT_prod",
    2000L, 203L, 2511L, "production", 100, "FAOSTAT_prod",
    2000L, 203L, 2511L, "import", 50, "FAOSTAT_FBS_New"
  )

  result <- whep:::.format_cbs_output(df)
  prod_rows <- result |>
    dplyr::filter(
      year == 2000L,
      area_code == 203L,
      item_cbs_code == 2511L,
      element == "production"
    )
  expect_equal(nrow(prod_rows), 1L)
  expect_equal(prod_rows$value, 100)
})


# -- .resolve_hist_trade_polities ----------------------------------------------

test_that(".resolve_hist_trade_polities keys on the reported year, not today", {
  # The historical trade pins are a genuine historical source: 1746-1961 figures
  # reported under the borders in force at the time, unlike WHEP's pre-1962
  # FAOSTAT series which are back-cast onto ~1961 territory. Resolution used to
  # go through .current_area_lookup, which is deliberately year-insensitive, so
  # every row of an ISO3 got that ISO3's *present-day* polity: all 1,093 India
  # rows landed on IND-1949-2025 and all 9,522 UK rows on GBR-1921-2025.
  resolved <- whep:::.resolve_hist_trade_polities(data.table::data.table(
    iso3c = c("IND", "IND", "IND", "GBR", "GBR"),
    year = c(1885L, 1920L, 1961L, 1850L, 1961L),
    value = 1
  ))

  expect_equal(
    resolved$polity_code,
    c(
      # IND-1800-1893 is `superseded` upstream, replaced by the finer IND-1800-1886 /
      # IND-1886-1893 split. It was returned here until the FAOSTAT area map became the
      # resolution authority (#517); pinning a superseded polity was the bug, not the fix.
      "IND-1800-1886",
      "IND-1914-1937",
      "IND-1949-2025",
      "GBR-1800-1921",
      "GBR-1921-2025"
    )
  )

  # The FABIO aggregation bucket is period-invariant for both ISO3s, which is
  # why making the lookup year-aware moved no tonnage for them: over the full
  # pin the totals went 18,455,438,816 t -> 18,453,716,816 t (-0.0093%), and all
  # of that was the pre-1850 aggregate rows exercised in the next test.
  expect_equal(resolved$area_code, c(100L, 100L, 100L, 229L, 229L))
})

test_that(".resolve_hist_trade_polities drops pre-range aggregate rows", {
  # ROW-1850-2025 (area 999) is an aggregate polity starting in 1850:
  # .add_polity_columns_dt refuses to extend aggregates outside their range.
  resolved <- whep:::.resolve_hist_trade_polities(data.table::data.table(
    iso3c = c("ROW", "ROW"),
    year = c(1830L, 1900L),
    value = 1
  ))

  expect_true(is.na(resolved$polity_code[1]))
  expect_true(is.na(resolved$area_code[1]))
  expect_equal(resolved$polity_code[2], "ROW-1850-2025")
  expect_equal(resolved$area_code[2], 999L)
})

test_that("a promoted member's pre-1850 trade resolves instead of dropping", {
  # THE OTHER SIDE OF THE TEST ABOVE, under the default. The 64 rows the fold
  # drops are dropped because `ROW-1850-2025` starts in 1850 and is an
  # aggregate, which `.add_polity_columns_dt()` refuses to extend -- rightly, a
  # figure for 1830 Guadeloupe must not be booked to a bucket that did not
  # exist. Once Guadeloupe carries `GLP-1816-2025` (whep#717) the year is
  # inside a real period of its own and the row resolves.
  #
  # This is the one place the identity change moves a published quantity, and
  # the direction is recovery: the historical trade feed goes from
  # 18,453,716,816 t to 18,455,438,816 t (+0.0093%), all of it 64 pre-1850 rows
  # of Guadeloupe (87) and Martinique (135).
  resolved <- whep:::.resolve_hist_trade_polities(data.table::data.table(
    iso3c = c("GLP", "MTQ", "GLP"),
    year = c(1830L, 1830L, 1900L),
    value = 1
  ))

  expect_equal(
    resolved$polity_code,
    c(
      "GLP-1816-2025",
      "MTQ-1816-2025",
      "GLP-1816-2025"
    )
  )
  expect_equal(resolved$area_code, c(87L, 135L, 87L))
  # And a year before even the member's own period drops to NA, so this is not
  # a licence to back-fill: `GLP-1816-2025` starts in 1816, and Pakistan had no
  # polity in 1920.
  early <- whep:::.resolve_hist_trade_polities(data.table::data.table(
    iso3c = c("GLP", "PAK"),
    year = c(1700L, 1920L),
    value = 1
  ))
  expect_true(all(is.na(early$polity_code)))
  expect_true(all(is.na(early$area_code)))
})

test_that(".resolve_hist_trade_polities leaves unknown iso3 labels unresolved", {
  # The pins carry a handful of labels that are not ISO3 codes in the crosswalk
  # (a placeholder for unknown origin, "BEL-LUX", "CZH"). They stay NA so the
  # caller drops them instead of silently attaching them to a wrong polity;
  # resolving them needs new crosswalk aliases, not a change here.
  resolved <- whep:::.resolve_hist_trade_polities(data.table::data.table(
    iso3c = c("BEL-LUX", "ESP"),
    year = c(1900L, 1900L),
    value = 1
  ))

  expect_true(is.na(resolved$polity_code[1]))
  expect_false(is.na(resolved$polity_code[2]))
})

test_that("an ISO3 naming two areas resolves year-aware across Ethiopia's split", {
  resolved <- whep:::.resolve_hist_trade_polities(data.table::data.table(
    iso3c = c("ETH", "ETH"),
    year = c(1980L, 2015L),
    value = 1
  ))

  expect_equal(resolved$area_code, c(62L, 238L))
  expect_equal(resolved$polity_code, c("ETH-1952-1993", "ETH-1993-2025"))
  expect_false(any(resolved$area == "Ethiopia PDR"))
})

test_that("hist trade gives one area label per area_code and year", {
  # The invariant behind whep#719, over EVERY ISO3 the crosswalk knows rather
  # than the two that were measured. `area_code` here is the aggregation
  # bucket, so the label has to be a property of the bucket -- the rule
  # `.aggregate_to_polities()` and `.read_crop_residues()` already follow.
  # Carrying it in from the member row instead gave bucket 206 two labels in
  # the same year, "Sudan (former)" from SDN and "South Sudan" from SSD, which
  # is the vocabulary split that dropped 702,166 rows in whep#382.
  lookup <- whep:::.current_area_lookup(include_unmapped = FALSE)
  iso3 <- sort(unique(stats::na.omit(lookup$area_iso3c)))
  resolved <- whep:::.resolve_hist_trade_polities(data.table::data.table(
    expand.grid(
      iso3c = iso3,
      year = c(1900L, 1950L, 1980L, 2015L),
      stringsAsFactors = FALSE
    ),
    value = 1
  ))
  resolved <- resolved[!is.na(resolved$area_code), ]

  labels_per_key <- resolved |>
    dplyr::summarise(
      n_labels = dplyr::n_distinct(.data$area),
      .by = c("area_code", "year")
    ) |>
    dplyr::filter(.data$n_labels > 1L)

  expect_equal(labels_per_key$area_code, integer(0))
})

test_that("hist trade still returns the area column with nothing to label", {
  # The label now arrives by an update join on the resolved bucket, so the
  # branch where NO row resolves has to keep emitting `area` rather than drop
  # the column the caller's `keep` set names.
  none <- whep:::.resolve_hist_trade_polities(data.table::data.table(
    iso3c = c("BEL-LUX", "ZZZ"),
    year = c(1900L, 1900L),
    value = 1
  ))
  empty <- whep:::.resolve_hist_trade_polities(data.table::data.table(
    iso3c = character(0),
    year = integer(0),
    value = numeric(0)
  ))

  expect_true(all(is.na(none$area)))
  expect_true("area" %in% names(none))
  expect_true("area" %in% names(empty))
  expect_equal(nrow(empty), 0L)
})

test_that(".read_gdp_pop renames only the year column", {
  # whep#721. This reader used to relabel the pin's `area` into the polity-name
  # vocabulary for a name-keyed proxy join. That join is gone -- commit 2210d05d
  # keyed `.fill_with_proxies()` on the reporting bucket -- so the relabelling
  # rewrote a column no consumer reads. The reader now hands the pin over as
  # published, with `Year` renamed to `year` and nothing else touched.
  pin <- data.table::data.table(
    Year = rep(2000L, 4L),
    area = c("Lao", "Republic of Korea", "Albania", "Spain"),
    area_code = c("LAO", "KOR", "ALB", "ESP"),
    pop = 1:4
  )
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(pin)
    }
  )

  result <- whep:::.read_gdp_pop(years = 2000L)

  expect_identical(result$area, pin$area)
  expect_identical(names(result), c("year", "area", "area_code", "pop"))
  expect_identical(result$pop, pin$pop)
})

test_that(".fill_with_proxies ignores the population pin's area label", {
  # The guard that makes the relabelling's removal safe: the label is inert, so
  # garbling it must not move a filled number. If a future change keys a proxy
  # on the name again, this fails instead of silently going unfilled.
  frame <- tibble::tibble(
    year = 1950:1953,
    area = "Albania (1913-2025)",
    area_code = 3L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    food = c(100, NA, NA, NA),
    other_uses = NA_real_,
    feed = NA_real_,
    processing = NA_real_
  )
  gdp_pop <- tibble::tibble(
    year = 1950:1953,
    area = "Albania",
    area_code = "ALB",
    pop = c(1000, 1100, 1200, 1300)
  )
  land_wide <- tibble::tibble(
    year = 1950:1953,
    area_code = 3L,
    Cropland = 1,
    Pasture = 1,
    agriland = 2
  )

  canonical <- whep:::.fill_with_proxies(frame, gdp_pop, land_wide)
  garbled <- whep:::.fill_with_proxies(
    frame,
    gdp_pop |> dplyr::mutate(area = "not a polity name"),
    land_wide
  )

  expect_equal(canonical$food, c(100, 110, 120, 130))
  expect_equal(garbled$food, canonical$food)
  expect_equal(garbled$pop, canonical$pop)
})

test_that("build_commodity_balances defaults to the long format", {
  long <- whep::build_commodity_balances(example = TRUE)

  expect_true(rlang::has_name(long, "element"))
  expect_false(rlang::has_name(long, "production"))
})

test_that("build_commodity_balances format = 'wide' pivots the elements", {
  # Same dataset, one column per element instead of one row per element, with
  # stock_variation split into the two non-negative directions.
  wide <- whep::build_commodity_balances(example = TRUE, format = "wide")

  expect_false(rlang::has_name(wide, "element"))
  expect_true(all(
    c("production", "import", "food", "feed", "domestic_supply") %in%
      names(wide)
  ))
  expect_true(all(c("stock_addition", "stock_withdrawal") %in% names(wide)))
})

test_that("build_commodity_balances rejects an unknown format", {
  expect_error(
    whep::build_commodity_balances(example = TRUE, format = "matrix"),
    class = "rlang_error"
  )
})

test_that("build_commodity_balances needs primary_all for the wide format", {
  # The live-animal rows come from primary production, so the wide format
  # cannot be assembled from .fixed_data alone. Aborting beats silently
  # returning a sheet with no live animals in it.
  expect_error(
    whep::build_commodity_balances(
      format = "wide",
      .fixed_data = readRDS(
        testthat::test_path("fixtures", "cbs_fixed_small.rds")
      )
    ),
    "primary_all"
  )
})

# -- .cbs_fix_final_balance (issue #162) --------------------------------------

test_that(".cbs_fix_final_balance clamps DS then export, no negatives", {
  dt <- data.table::data.table(
    production = c(0, 100, 50),
    import = c(10, 5, 5),
    stock_variation = c(20, 0, 0),
    domestic_supply = c(-5, -30, 40),
    export = c(0, 10, 15),
    balance = c(-3, -2, 1)
  )

  result <- whep:::.cbs_fix_final_balance(dt)

  # Domestic supply is clamped at 0 before the export fix reads it.
  expect_true(all(result$domestic_supply >= 0))
  # No negative exports survive.
  expect_true(all(result$export >= 0))
  # Row 1: 0 + 10 - 20 - 0 = -10 -> clamped to 0.
  expect_equal(result$export[1], 0)
  # Row 2: reads clamped DS (0), 100 + 5 - 0 - 0 = 105 (not 135 pre-clamp).
  expect_equal(result$export[2], 105)
  # Row 3: balance >= 0, export left untouched.
  expect_equal(result$export[3], 15)
})


# -- Default-destiny replacement (whep#996) -----------------------------------

# `.cbs_final_balance()` repairs a `default_prone` row -- one whose supply side
# already agrees with `domestic_supply`, so only the destiny split is out of
# balance -- by booking the gap on the item's `default_destiny`. Palmkernel
# Cake (2595) defaulted to `Food` when this was found, so a row that already
# spent its whole domestic supply on `feed` ended up with `food` AND `feed`
# each holding the full supply: `use` came out at 2x `supply`. It defaults to
# `Feed` since whep#1066, so these fixtures now book the residual on `feed`.
.default_prone_cbs <- function(destinies) {
  tibble::tibble(
    element = c("import", "domestic_supply", names(destinies)),
    value = c(1000, 1000, unname(destinies))
  ) |>
    dplyr::mutate(
      year = 2017L,
      area = "Testland",
      area_code = 4L,
      item_cbs = "Palmkernel Cake",
      item_cbs_code = 2595L,
      source = "FAOSTAT_FBS_New"
    )
}

.default_prone_wide <- function(destinies) {
  .cbs_final_wide(.default_prone_cbs(destinies))
}

.cbs_final_wide <- function(cbs) {
  whep:::.cbs_final_balance(
    cbs,
    years = 2017L
  ) |>
    tibble::as_tibble() |>
    whep:::.pivot_cbs_wide() |>
    whep::ensure_columns(
      tibble::tibble(
        production = double(),
        import = double(),
        export = double(),
        food = double(),
        feed = double(),
        seed = double(),
        other_uses = double(),
        processing = double(),
        processing_primary = double()
      ),
      defaults = list(
        production = 0,
        import = 0,
        export = 0,
        food = 0,
        feed = 0,
        seed = 0,
        other_uses = 0,
        processing = 0,
        processing_primary = 0
      )
    )
}

test_that("the default destiny does not book domestic supply twice", {
  # The invariant, not a hand-picked number: supply must equal use. Before the
  # fix this row balanced at 2000 against 1000.
  result <- .default_prone_wide(c(feed = 1000, food = 5)) |>
    whep::check_supply_use_balance()

  expect_true(all(result$balanced))
})

test_that("the default destiny keeps the split the row reported", {
  # Which column the supply lands on: the residual goes to the item's default
  # destiny (`feed`) and the observed split stays. Clearing the other
  # destinies instead would drop the 5 t of `food` the row reported.
  result <- .default_prone_wide(c(feed = 1000, food = 5))

  expect_equal(result$feed, 995)
  expect_equal(result$food, 5)
})

test_that("a row with no destiny still gets the whole domestic supply", {
  # The case the repair was written for must not move: with nothing else
  # booked, the default destiny still takes all of `domestic_supply`.
  result <- .default_prone_wide(c(food = 0))

  expect_equal(result$feed, 1000)
  expect_equal(result$food, 0)
  expect_true(all(whep::check_supply_use_balance(result)$balanced))
})

test_that("an oilseed cake with no destiny is booked as feed (whep#1066)", {
  # Five oilseed cakes used to default to `Food`, so a row reporting no
  # destiny put its whole domestic supply into human food.
  cakes <- tibble::tribble(
    ~item_cbs,            ~item_cbs_code,
    "Groundnut Cake",     2591L,
    "Sunflowerseed Cake", 2592L,
    "Cottonseed Cake",    2594L,
    "Palmkernel Cake",    2595L,
    "Copra Cake",         2596L
  )
  cbs <- cakes |>
    dplyr::mutate(
      rows = purrr::map2(item_cbs, item_cbs_code, \(name, code) {
        .default_prone_cbs(c(food = 0)) |>
          dplyr::mutate(item_cbs = name, item_cbs_code = code)
      })
    ) |>
    dplyr::pull(rows) |>
    dplyr::bind_rows()

  result <- .cbs_final_wide(cbs)

  expect_setequal(result$item_cbs_code, cakes$item_cbs_code)
  expect_equal(result$feed, rep(1000, 5))
  expect_equal(result$food, rep(0, 5))
})


# -- Supply-side agreement is a magnitude test (whep#1111) ---------------------

# A row whose supply side reconstructs `domestic_supply` only up to the last
# bit must still be `default_prone`. `stock_variation` is defined as
# `production + import - export - domestic_supply`, so `production -
# stock_variation` returns `domestic_supply` in exact arithmetic but not in
# binary floating point: here it comes back 3.1e-11 t high -- 31 picograms --
# and that was enough for `round(ds_destinies, 4)` and `round(balance, 4)` to
# land on different multiples of 1e-4, because rounding relocates the knife
# edge rather than tolerating it.
.knife_edge_cbs <- function(supply = 1e6, domestic_supply = 1000.00005) {
  tibble::tibble(
    element = c("production", "stock_variation", "domestic_supply", "food"),
    value = c(supply, supply - domestic_supply, domestic_supply, 0)
  ) |>
    dplyr::mutate(
      year = 2017L,
      area = "Testland",
      area_code = 4L,
      item_cbs = "Palmkernel Cake",
      item_cbs_code = 2595L,
      source = "FAOSTAT_FBS_New"
    )
}

test_that("a last-bit supply residue still counts as agreement", {
  supply <- 1e6
  ds <- 1000.00005
  # The precondition: the two sides really are not bit-equal.
  expect_false(identical(supply - (supply - ds), ds))

  result <- .cbs_final_wide(.knife_edge_cbs(supply, ds))

  # The invariant, not a hand-picked number: supply must equal use. Before the
  # fix the repair did not fire and 1000 t of domestic supply went unbooked.
  expect_true(all(whep::check_supply_use_balance(result)$balanced))
  # Palmkernel Cake's default destiny is `feed` (whep#1066).
  expect_equal(result$feed, ds)
})

.agrees_supply <- function(production, stock_variation, domestic_supply) {
  whep:::.supply_sides_agree(
    production = production,
    import = 0,
    export = 0,
    stock_variation = stock_variation,
    domestic_supply = domestic_supply
  )
}

test_that(".supply_sides_agree separates noise from a real gap", {
  # Exact agreement, and agreement up to the accumulated rounding of a
  # 1e6-tonne row, both hold.
  expect_true(.agrees_supply(1000, 0, 1000))
  expect_true(.agrees_supply(1e6, 1e6 - 1000.00005, 1000.00005))

  # A real gap of 1 t on a 2e6 t row is 5e-7 of the row -- 500 times the
  # tolerance -- and must not be absorbed.
  expect_false(.agrees_supply(1e6, 0, 1e6 - 1))

  # An all-zero row has no supply to disagree about.
  expect_true(.agrees_supply(0, 0, 0))
})


# -- FBS scaling ratio bounds (issue #161) ------------------------------------

test_that(".select_best_source clamps extreme FBS scaling ratio", {
  input <- tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year,
    ~value, ~source, ~unit,
    "Spain", 203L, "Wheat", 2511L, "food", 2010L,
    10, "FAOSTAT_FBS_Old", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2010L,
    1000, "FAOSTAT_FBS_New", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2011L,
    10, "FAOSTAT_FBS_Old", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2011L,
    1000, "FAOSTAT_FBS_New", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2005L,
    100, "FAOSTAT_FBS_Old", "tonnes"
  )

  result <- whep:::.select_best_source(input)

  val_2005 <- result |>
    dplyr::filter(year == 2005) |>
    dplyr::pull(value)
  # Raw ratio is 100x; clamp caps it at 5x -> 100 * 5 = 500, not 10000.
  expect_equal(val_2005, 500)

  src_2005 <- result |>
    dplyr::filter(year == 2005) |>
    dplyr::pull(source)
  expect_equal(src_2005, "FAOSTAT_FBS_Old_scaled")
})

test_that(".select_best_source leaves FBS unscaled when overlap is thin", {
  input <- tibble::tribble(
    ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~year,
    ~value, ~source, ~unit,
    "Spain", 203L, "Wheat", 2511L, "food", 2010L,
    10, "FAOSTAT_FBS_Old", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2010L,
    1000, "FAOSTAT_FBS_New", "tonnes",
    "Spain", 203L, "Wheat", 2511L, "food", 2005L,
    100, "FAOSTAT_FBS_Old", "tonnes"
  )

  result <- whep:::.select_best_source(input)

  val_2005 <- result |>
    dplyr::filter(year == 2005) |>
    dplyr::pull(value)
  # A single overlap year is not extrapolated: value stays unscaled.
  expect_equal(val_2005, 100)

  src_2005 <- result |>
    dplyr::filter(year == 2005) |>
    dplyr::pull(source)
  expect_equal(src_2005, "FAOSTAT_FBS_Old")
})

# whep#709: `area` is the periodized polity name and it was a KEY in the
# pre-1962 extension. The public `historical_data` argument reaches that key --
# `.prepare_historical_cbs()` names its rows from the crosswalk's static
# `area_name` while `.select_best_source()` stamps the periodized polity name,
# and for 97 of the 262 codes in that lookup the static name is not any of the
# code's polity names. Two labels for one code, and the whep#563 shape follows.

.two_label_frame <- function() {
  dplyr::bind_rows(
    tibble::tribble(
      ~year, ~area,                 ~area_code, ~item_cbs,            ~item_cbs_code, ~element,     ~value, ~source,
      1950L, "Algeria (1919-1962)", 4L,         "Wheat and products", 2511L,          "production", 100,    "FAOSTAT_prod",
      1955L, "Algeria (1919-1962)", 4L,         "Wheat and products", 2511L,          "production", 200,    "FAOSTAT_prod"
    ),
    tibble::tribble(
      ~year, ~area,     ~area_code, ~item_cbs,            ~item_cbs_code, ~element,     ~value, ~source,
      1950L, "Algeria", 4L,         "Wheat and products", 2511L,          "production", 140,    "historical_test",
      1955L, "Algeria", 4L,         "Wheat and products", 2511L,          "production", 240,    "historical_test"
    )
  )
}

.algeria_hist_inputs <- function() {
  list(
    primary_cbs_area = tibble::tibble(
      year = integer(),
      area = character(),
      area_code = integer(),
      item_cbs = character(),
      item_cbs_code = integer(),
      area_ha = numeric()
    ),
    gdp_pop = tibble::tibble(
      year = 1950:1960,
      area = "Algeria",
      area_code = "DZA",
      pop = 1:11
    ),
    # Keyed on the reporting bucket, matching what `.read_land_areas_wide()`
    # emits since whep#698 re-keyed it off the label. `.two_label_frame()`'s
    # code is Algeria's 4, and the point of this fixture is that its TWO labels
    # must not split that one code -- so the land proxy has to reach it by code.
    land_areas_wide = tibble::tibble(
      year = 1950:1960,
      area_code = 4L,
      Cropland = 1,
      Pasture = 0,
      agriland = 1
    )
  )
}

test_that("two labels for one code collapse to one observation", {
  # Before whep#709 `.collapse_cbs_observations()` keyed on `area`, so the two
  # rows were two territories: nothing collapsed, both survived, and
  # `.format_cbs_output()` summed them into 240 t for a cell whose answer is
  # 140 t.
  result <- whep:::.collapse_cbs_observations(.two_label_frame())

  expect_equal(nrow(result), 2L)
  expect_equal(unique(result$area), "Algeria (1919-1962)")
  expect_equal(
    result |> dplyr::filter(.data$year == 1950L) |> dplyr::pull(.data$value),
    140
  )
  # Pre-1961 a `historical_` source outranks FAOSTAT (`.cbs_source_rank()`), so
  # reconciling on the code picks it rather than keeping both.
  expect_equal(
    result |> dplyr::filter(.data$year == 1950L) |> dplyr::pull(.data$source),
    "historical_test"
  )
})

test_that("a second area label does not double the historical skeleton", {
  # The whep#563 shape, and the one that multiplies rows rather than only
  # mislabelling them: `.complete_year_nesting_dt()` crosses its id_cols
  # with the year axis, so a code with two labels used to get two full year
  # skeletons -- 154 rows over 77 keys, every value counted twice.
  result <- whep:::.cbs_extend_historical(
    .two_label_frame(),
    .algeria_hist_inputs(),
    1950:1961
  )

  keys <- result |>
    dplyr::distinct(
      .data$year,
      .data$area_code,
      .data$item_cbs_code,
      .data$element
    )
  expect_equal(nrow(result), nrow(keys))

  production <- result |>
    dplyr::filter(.data$element == "production", .data$year == 1950L)
  expect_equal(nrow(production), 1L)
  expect_equal(production$value, 140)
})

test_that("the historical extension keeps one area label per code", {
  # The invariant a value comparison cannot see (whep#563). It has to hold on
  # the frame that leaves the extension, not only on the lookup that built it.
  result <- whep:::.cbs_extend_historical(
    .two_label_frame(),
    .algeria_hist_inputs(),
    1950:1961
  )

  per_code <- result |>
    dplyr::summarise(
      n_labels = dplyr::n_distinct(.data$area),
      .by = "area_code"
    )

  expect_equal(per_code$n_labels, 1L)
  expect_equal(unique(result$area), "Algeria (1919-1962)")
})

# -- Destiny-share interpolation (whep#691) ------------------------------------

# One code, two labels: the balance side carries the current FAOSTAT name and
# the destiny side the periodized one. Every real caller hands
# `.interpolate_destiny_shares()` two filters of ONE frame, so today the labels
# agree by construction -- but that is the caller's invariant, not this
# function's, and an unmatched key here is a dropped row, not an error.
.two_label_destiny_frames <- function() {
  balance <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2000L, "Algeria", 4L, "Wheat", 2511L, "domestic_supply", 100,
    2001L, "Algeria", 4L, "Wheat", 2511L, "domestic_supply", 200,
    2002L, "Algeria", 4L, "Wheat", 2511L, "domestic_supply", 300
  ) |>
    dplyr::mutate(elem_cat = "balance", source = "FAOSTAT_FBS_New")

  destiny <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    2000L, "Algeria (1919-1962)", 4L, "Wheat", 2511L, "food", 60,
    2000L, "Algeria (1919-1962)", 4L, "Wheat", 2511L, "feed", 40
  ) |>
    dplyr::mutate(
      elem_cat = "destiny",
      source = "FAOSTAT_FBS_New",
      dest_share = value / 100
    )

  list(balance = balance, destiny = destiny)
}

test_that("a second area label does not drop a destiny-share skeleton", {
  # Before whep#691 the skeleton join keyed on `area` as well as `area_code`,
  # so the two labels were two territories: no target year matched, the
  # skeleton collapsed to the single observed year and 2001-2002 lost their
  # shares entirely.
  frames <- .two_label_destiny_frames()

  result <- whep:::.interpolate_destiny_shares(
    frames$balance,
    frames$destiny
  )

  expect_equal(nrow(result), 6L)
  expect_setequal(unique(result$year), 2000:2002)
  expect_equal(
    result |>
      dplyr::filter(.data$element == "food") |>
      dplyr::arrange(.data$year) |>
      dplyr::pull(.data$dest_share),
    c(0.6, 0.6, 0.6)
  )
})

test_that("the destiny-share skeleton keeps one area label per code", {
  # The invariant a value comparison cannot see (whep#563): the label is
  # re-attached from the code once, so a disagreeing input label cannot leave
  # two territories behind.
  frames <- .two_label_destiny_frames()

  result <- whep:::.interpolate_destiny_shares(
    frames$balance,
    frames$destiny
  )

  per_code <- result |>
    dplyr::summarise(
      n_labels = dplyr::n_distinct(.data$area),
      .by = "area_code"
    )

  expect_equal(per_code$n_labels, 1L)
})

test_that("agreeing labels leave the destiny-share skeleton unchanged", {
  # What the real build hands it: one label per code on both sides. Dropping
  # the label from the key must move nothing here.
  frames <- .two_label_destiny_frames()
  frames$destiny$area <- "Algeria"

  result <- whep:::.interpolate_destiny_shares(
    frames$balance,
    frames$destiny
  )

  expect_equal(nrow(result), 6L)
  expect_equal(unique(result$area), "Algeria")
  expect_equal(
    result |>
      dplyr::filter(.data$year == 2002L) |>
      dplyr::arrange(.data$element) |>
      dplyr::pull(.data$dest_share),
    c(0.4, 0.6)
  )
})

# -- .cbs_safe_ratio division-by-zero guard (whep#166, whep#426) --------------

test_that(".cbs_safe_ratio returns NA, not Inf, on a zero denominator", {
  result <- whep:::.cbs_safe_ratio(
    num = c(10, 0, 5, NA_real_, 4),
    denom = c(0, 0, 2, 3, NA_real_)
  )

  expect_equal(result, c(NA_real_, NA_real_, 2.5, NA_real_, NA_real_))
  expect_false(any(is.infinite(result)))
  expect_false(any(is.nan(result)))
})

test_that(".fill_historical_destinies keeps a zero-supply share finite", {
  # Reproduces whep#426 at function scope: domestic_supply == 0 with a
  # non-zero destiny numerator used to divide out to Inf, and 0 * Inf (the
  # `.apply_filled_shares()` coalesce-back) reintroduced NaN as data, both of
  # which survive `!is.na()` filters.
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    1950L, "Algeria", 4L, "Wheat", 2511L, "production", 0,
    1950L, "Algeria", 4L, "Wheat", 2511L, "import", 0,
    1950L, "Algeria", 4L, "Wheat", 2511L, "export", 0,
    1950L, "Algeria", 4L, "Wheat", 2511L, "food", 10,
    1950L, "Algeria", 4L, "Wheat", 2511L, "seed", 5
  )

  primary_area <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    item_cbs = character(),
    item_cbs_code = integer(),
    area_ha = double()
  )
  gdp_pop <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = character(),
    pop = double()
  )
  land_wide <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    Cropland = double(),
    Pasture = double(),
    agriland = double()
  )
  items <- whep::items_full

  result <- whep:::.fill_historical_destinies(
    df,
    primary_area,
    gdp_pop,
    land_wide,
    items
  )

  numeric_cols <- result[vapply(result, is.numeric, logical(1L))]
  expect_true(all(vapply(
    numeric_cols,
    \(x) all(is.finite(x) | is.na(x)),
    TRUE
  )))
})

# -- .read_historical_trade row order ------------------------------------------

# The pre-1961 trade source. Its two pins are read through arrow's
# multi-threaded scanner and the aggregation at the end of
# `.read_historical_trade()` emits groups in order of first appearance, so the
# table came back in a session-dependent order: 2 distinct orders over 7
# sessions on the real pins at 1950-1965, always the same 45,871 rows with the
# same values (whep#420). Feeding the same rows in two orders reproduces that
# here with no pin and no network.
.hist_trade_fixture <- function() {
  tibble::tribble(
    ~iso3, ~year, ~item_code, ~measurement, ~value,
    "ESP", 1950L, 15,         "1000 MT",    10,
    "ESP", 1950L, 16,         "1000 MT",    4,
    "FRA", 1950L, 15,         "1000 MT",    7,
    "FRA", 1951L, 15,         "1000 MT",    8,
    "ESP", 1951L, 15,         "1000 MT",    11
  ) |>
    data.table::as.data.table()
}

test_that(".read_historical_trade row order does not depend on the read", {
  fixture <- .hist_trade_fixture()

  read_in_order <- function(rows) {
    testthat::local_mocked_bindings(
      .read_input = function(pin_alias, years = NULL, year_col = NULL) {
        data.table::copy(rows)
      }
    )
    whep:::.read_historical_trade() |>
      as.data.frame()
  }

  forward <- read_in_order(fixture)
  reversed <- read_in_order(fixture[rev(seq_len(nrow(fixture)))])

  expect_gt(nrow(forward), 1L)
  expect_identical(forward, reversed)
})

# whep#1409: the pins report live pigs (trade code 1034) in a mass
# measurement; stamped "tonnes" they sat beside the head counts
# `get_livestock_cbs()` books for item 1049 from 1961 on.
test_that(".read_historical_trade drops live-animal items from the mass record", {
  rows <- tibble::tribble(
    ~iso3, ~year, ~item_code, ~measurement, ~value,
    "ESP", 1931L, 15,         "1000 MT",    10,
    "ESP", 1931L, 1034,       "1000 MT",    4,
    "FRA", 1932L, 1034,       "1000 MT",    7
  ) |>
    data.table::as.data.table()
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(rows)
    }
  )

  expect_message(
    out <- whep:::.read_historical_trade(),
    "live-animal"
  )

  expect_false(1049L %in% out$item_cbs_code)
  expect_gt(nrow(out), 0L)
  expect_setequal(unique(out$unit), "tonnes")
  expect_false(any(out$item_cbs_code %in% whep:::.live_animal_cbs_codes()))
})

# Issue whep#833, the other half. `.cbs_fill_destinies()` splits domestic
# supply with the area's own observed split, carried across the year axis, and
# falls back to the world average split for a key that has no split anywhere
# in the frame. On a truncated axis a key whose only observation lies outside the
# window takes the fallback instead of its own answer, which hands it a
# `processing` destiny it never reported -- and `.cbs_second_processed_round()`
# turns that into oil and cake rows the full-range build does not have.
.destiny_axis_fixture <- function(years) {
  destinies <- c("food", "feed", "seed", "other_uses", "processing")
  anchor <- tidyr::expand_grid(year = years, element = destinies) |>
    dplyr::mutate(
      area = "Anchorland",
      area_code = 991L,
      item_cbs = "Coconuts - Incl Copra",
      item_cbs_code = 2560L,
      value = dplyr::if_else(year == 1995L & element == "food", 1000, 0),
      source = "FBS"
    )
  # A second area with a stable half-food, half-crush split, so the world
  # average the fallback reads is not the anchor area's own.
  world <- tidyr::expand_grid(year = years, element = destinies) |>
    dplyr::mutate(
      area = "Worldland",
      area_code = 992L,
      item_cbs = "Coconuts - Incl Copra",
      item_cbs_code = 2560L,
      value = dplyr::if_else(element %in% c("food", "processing"), 500, 0),
      source = "FBS"
    )
  supply <- tidyr::expand_grid(
    year = years,
    tibble::tribble(
      ~area, ~area_code,
      "Anchorland", 991L,
      "Worldland", 992L
    )
  ) |>
    dplyr::mutate(
      item_cbs = "Coconuts - Incl Copra",
      item_cbs_code = 2560L,
      element = "domestic_supply",
      value = 1000,
      source = "FBS"
    )
  dplyr::bind_rows(anchor, world, supply)
}

.destiny_axis_processing <- function(years) {
  whep:::.cbs_fill_destinies(.destiny_axis_fixture(years)) |>
    tibble::as_tibble() |>
    dplyr::filter(
      area_code == 991L,
      year == 2010L,
      element == "processing"
    ) |>
    dplyr::pull(value)
}

test_that(".cbs_fill_destinies carries one observed split across the axis", {
  expect_length(.destiny_axis_processing(1990:2015), 0L)
})

test_that(".cbs_fill_destinies invents a crush off-anchor (whep#833)", {
  # The defect, pinned offline: the same area and year gets no `processing` at
  # all on an axis holding its 1995 split, and half its domestic supply crushed
  # on one that does not. Fixing #833 makes both branches emit nothing, and
  # this expectation must then be replaced by the empty one above.
  expect_equal(.destiny_axis_processing(2005:2015), 500)
})


# -- trade units (#865) --------------------------------------------------------

# `.read_fao_trade()` carries `unit`, and the FAOSTAT trade record denominates
# live animals in `An` / `1000 An` and bees in `No`, not in tonnes. This fixture
# holds one row of each unit the real pin uses, on real crosswalk keys: trade
# item 15 -> CBS 2511 (wheat, `t`), 1034 -> 1049 (pigs, `An`), 1057 -> 1053
# (broilers, `1000 An`), 1181 -> 1181 (bees, `No`).
.trade_unit_rows <- function() {
  tibble::tribble(
    ~year, ~area_code, ~unit, ~element, ~item_trade, ~item_code_trade, ~value,
    2010, 200L, "t", "import", "Wheat", 15, 400617,
    2010, 200L, "An", "import", "Swine / pigs", 1034, 290549,
    2010, 200L, "1000 An", "import", "Chickens", 1057, 1500,
    2010, 200L, "No", "import", "Bees", 1181, 4645
  ) |>
    data.table::as.data.table()
}

test_that(".aggregate_fao_trade_to_cbs keeps the unit of what it sums", {
  # The defect: the aggregation dropped `unit` and summed across it, so head
  # counts landed in the same tonnes-denominated `value` column as mass. On the
  # real pin that is 135.3 M head/number against 2.85 Gt at 2010 (#865).
  result <- whep:::.aggregate_fao_trade_to_cbs(.trade_unit_rows())

  expect_true("unit" %in% names(result))
  expect_setequal(result$unit, c("t", "An", "An", "No"))
})

test_that(".aggregate_fao_trade_to_cbs rescales 1000 An to An", {
  # `.normalise_units()` rescales "1000 tonnes" but not "1000 An", so poultry
  # trade arrived a thousandfold low in its own unit. Item 1150 even switches
  # between the two labels across years on the real pin, which would put a
  # 1000x step in one series.
  result <- whep:::.aggregate_fao_trade_to_cbs(.trade_unit_rows())
  broilers <- result[result$item_cbs_code == 1053, ]

  expect_equal(broilers$unit, "An")
  expect_equal(broilers$value, 1500 * 1000)
})

test_that(".mass_only_trade keeps mass and drops the head counts", {
  agg <- whep:::.aggregate_fao_trade_to_cbs(.trade_unit_rows())

  expect_warning(
    kept <- whep:::.mass_only_trade(agg, "faostat-trade-totals"),
    "not denominated in mass"
  )
  expect_false("unit" %in% names(kept))
  expect_equal(kept$item_cbs_code, 2511)
  expect_equal(sum(kept$value), 400617)
})

test_that(".mass_only_trade accepts either mass label and stays keyed", {
  # FAOSTAT trade reports "t" and FishStat is normalised to "tonnes", so both
  # are mass; collapsing them must not leave two rows on one key.
  both <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~unit, ~value,
    2010, 200L, 2511, "import", "t", 10,
    2010, 200L, 2511, "import", "tonnes", 5
  ) |>
    data.table::as.data.table()

  kept <- whep:::.mass_only_trade(both, "test")

  expect_equal(nrow(kept), 1L)
  expect_equal(kept$value, 15)
})

test_that(".mass_only_trade is silent when everything is mass", {
  mass <- whep:::.aggregate_fao_trade_to_cbs(.trade_unit_rows()[unit == "t"])

  expect_no_warning(kept <- whep:::.mass_only_trade(mass, "test"))
  expect_equal(nrow(kept), 1L)
})

test_that(".mass_only_trade tolerates an empty record", {
  empty <- whep:::.aggregate_fao_trade_to_cbs(.trade_unit_rows()[0L])

  expect_no_warning(kept <- whep:::.mass_only_trade(empty, "test"))
  expect_equal(nrow(kept), 0L)
  expect_false("unit" %in% names(kept))
})

test_that(".mass_only_trade aborts on a frame with no unit", {
  # A trade aggregate that lost its unit is exactly the shape of #865, so this
  # is an abort and not a silent pass-through.
  unitless <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010, 200L, 2511, "import", 10
  ) |>
    data.table::as.data.table()

  expect_error(
    whep:::.mass_only_trade(unitless, "faostat-trade-totals"),
    "has no"
  )
})


# -- FAOSTAT group rows are not a commodity (#960) -----------------------------

# The `faostat-trade-totals` pin carries FAOSTAT's group totals alongside the
# items they sum. Group 1895 "Beverages" (beer, wine, spirits, soft drinks,
# waters, juices) was mapped onto CBS 2657 "Beverages, Fermented", so every
# member of the group was added a second time to the item: 62.5 Mt of world
# export at 2010 against 0.73 Mt from 2657's own members. The shape here is
# Italy at 2010 on the real pin: beer of maize (66) is a 2657 member, the
# group row is not.
.trade_group_rows <- function() {
  tibble::tribble(
    ~year, ~area_code, ~unit, ~element, ~item_trade, ~item_code_trade, ~value,
    2010, 106L, "t", "export", "Beer of maize", 66, 120,
    2010, 106L, "t", "export", "Beverages", 1895, 9620567,
    2010, 106L, "t", "export", "Alcoholic Beverages", 1907, 2500000,
    2010, 106L, "t", "export", "Tobacco, unmanufactured", 826, 300,
    2010, 106L, "t", "export", "Tobacco", 1896, 300
  ) |>
    data.table::as.data.table()
}

.group_rows_value <- function(result, code) {
  result$value[result$item_cbs_code == code]
}

test_that(".aggregate_fao_trade_to_cbs does not add a group to its members", {
  result <- whep:::.aggregate_fao_trade_to_cbs(.trade_group_rows())

  expect_equal(.group_rows_value(result, 2657), 120)
  expect_equal(.group_rows_value(result, 2671), 300)
  # Alcoholic Beverages has no member in the fixture, so the group must yield
  # no row at all rather than its own total.
  expect_length(.group_rows_value(result, 2658), 0L)
})


# -- trade recovery must not duplicate a territory (#884) ----------------------

# Belgium's shape: FishStat keys the territory 255 from 1976, while every
# FAOSTAT product keys it 15 (Belgium-Luxembourg) until 1999. The CBS here
# covers area 255 in 1990 on purpose -- that is what makes the restriction
# falsifiable, because the area-label join alone would otherwise drop the row
# and the test would pass for the wrong reason. It is also the state #867's
# proposal to create absent area-years would produce.
.belgium_cbs <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source,
    1990, "Belgium", 255L, "Wheat and products", 2511, "production", 0, "FAOSTAT_prod",
    2010, "Belgium", 255L, "Wheat and products", 2511, "production", 0, "FAOSTAT_prod"
  )
}

.belgium_trade <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    1990, 255L, 2761, "import", 265281,
    2010, 255L, 2761, "import", 300000
  )
}

test_that("trade recovery creates no row for an off-window area-year", {
  # 1990: FishStat says 255, the CBS vocabulary says 15, so a created 255 row
  # would sit beside the Belgium-Luxembourg row covering the same territory in
  # the same year -- a duplicated territory, not a filled gap (whep#884).
  result <- whep:::.cbs_trade_recovery_rows(
    .belgium_cbs(),
    .belgium_trade(),
    years = c(1990, 2010)
  )

  expect_equal(result$year, 2010)
  expect_false(1990 %in% result$year)
})

test_that("binding an off-window recovered row aborts", {
  # The filter above is the policy; this is the guard that makes lifting it
  # impossible to do silently.
  recovered <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~area, ~item_cbs, ~value, ~source,
    1990, 255L, 2761, "import", "Belgium", "Freshwater Fish", 265281, "FAOSTAT_trade"
  )

  expect_error(
    whep:::.cbs_bind_recovered(.belgium_cbs(), recovered),
    class = "whep_error_off_window_area_year"
  )
})

# ---- Crop residues enter the balance at their recovered mass ---------------
# Before this, .read_crop_residues() copied the whole residue PRODUCTION row
# and relabelled the copy as a use, so 100% of Straw and Other crop residue
# production was booked as feed: 7.21 Pg at 2020 (fresh matter, whep#1330)
# against the ~1.3 Pg the package's own recovery rates and regional feed-use
# fractions give.
# The CBS now carries only what leaves the field.

.rcr_row <- function(crop = 2511L, residue = 2105L, value = 1000, area = 203L) {
  tibble::tibble(
    year = 2020L,
    area_code = area,
    item_cbs_code_crop = crop,
    item_cbs_code_residue = residue,
    value = value
  )
}

testthat::test_that("the residue balance closes on the recovered mass", {
  # Spain: wheat recovery 0.7 (West Europe), feed share 0.05 of the
  # distributed straw (Wirsenius 2000 Table 3.20, West Europe), which is
  # 0.045 of the recovered straw (whep#1398). So 1000 t of straw leaves 700 t
  # in the balance, of which 31.5 t is feed.
  out <- whep:::.residue_cbs_elements(.rcr_row())
  value_of <- function(el) out$value[out$element == el]
  testthat::expect_equal(value_of("production"), 700)
  testthat::expect_equal(value_of("feed"), 31.5)
  testthat::expect_equal(value_of("other_uses"), 668.5)
  testthat::expect_equal(
    value_of("production"),
    value_of("feed") + value_of("other_uses")
  )
})

testthat::test_that("the residue balance stays in fresh matter", {
  # whep#1330: the CBS carries every item in fresh matter, residues included,
  # and `get_primary_residues()` now hands over `value_dm` as well. The
  # balance must be built from the fresh `value`; dry matter is for the
  # consumers that need it (feed, soil N), never the balance itself.
  fresh <- whep:::.residue_cbs_elements(.rcr_row())
  both <- whep:::.residue_cbs_elements(
    dplyr::mutate(.rcr_row(), value_dm = 500)
  )
  value_of <- function(out, el) out$value[out$element == el]
  testthat::expect_equal(value_of(both, "production"), 700)
  testthat::expect_equal(
    value_of(both, "production"),
    value_of(fresh, "production")
  )
  testthat::expect_equal(value_of(both, "feed"), value_of(fresh, "feed"))
})

testthat::test_that("a bedding destiny stays inside the CBS balance", {
  # whep#1005 adds a fourth residue destiny. It is carved out of the burn
  # share, so `recovered` has to sum ALL the removed destinies: summing only
  # feed and burn would drop the bedding mass out of residue `production`
  # while leaving `feed` alone, and `production = feed + other_uses` would
  # break silently, since other_uses is derived as recovered - feed.
  bare <- whep:::.residue_cbs_elements(.rcr_row(), bedding = "fraction")
  bedded <- whep:::.residue_cbs_elements(
    .rcr_row(),
    bedding = "fraction",
    bedding_fraction = 0.4
  )
  value_of <- function(out, el) out$value[out$element == el]

  testthat::expect_equal(value_of(bedded, "production"), 700)
  testthat::expect_equal(
    value_of(bedded, "production"),
    value_of(bedded, "feed") + value_of(bedded, "other_uses")
  )
  # Bedding is a non-feed use, so it moves nothing between CBS elements.
  testthat::expect_equal(value_of(bedded, "feed"), value_of(bare, "feed"))
  testthat::expect_equal(
    value_of(bedded, "other_uses"),
    value_of(bare, "other_uses")
  )
})

testthat::test_that("residue feed is far below the whole production", {
  # The defect this replaces: feed == production. Any future change that
  # reintroduces it fails here rather than only in a global total.
  out <- whep:::.residue_cbs_elements(.rcr_row())
  fed <- out$value[out$element == "feed"]
  grown <- 1000
  testthat::expect_lt(fed, 0.5 * grown)
})

testthat::test_that("firewood is recovered but never fed", {
  out <- whep:::.residue_cbs_elements(.rcr_row(residue = 2107L))
  testthat::expect_false("feed" %in% out$element)
  testthat::expect_equal(
    out$value[out$element == "production"],
    out$value[out$element == "other_uses"]
  )
})

testthat::test_that("the feed-use fraction is regional, not one constant", {
  # Northern America is 0.05 and Southern Asia 0.45, so the same straw must
  # not yield the same feed mass in both.
  usa <- whep:::.residue_cbs_elements(.rcr_row(area = 231L))
  ind <- whep:::.residue_cbs_elements(.rcr_row(area = 100L))
  fed <- function(x) x$value[x$element == "feed"]
  testthat::expect_true(fed(usa) != fed(ind))
})

testthat::test_that("residue that recovers nothing leaves the balance loudly", {
  # A crop with no Krausmann category gets recovery 0, so the whole residue
  # stays on the field. That is the right default, but it is mass leaving the
  # CBS and must not do so in silence.
  testthat::expect_warning(
    out <- whep:::.residue_cbs_elements(.rcr_row(crop = 999999L)),
    "recover nothing"
  )
  testthat::expect_identical(nrow(out), 0L)
})

testthat::test_that("one CBS crop spanning two categories splits its mass", {
  # 2570 is the only CBS crop item mapping to two Krausmann categories
  # (Castor Beans and Rapeseed). Its residue is split evenly between them
  # rather than assigned to whichever the join happened to return first, so
  # the result sits between the two single-category answers.
  bridge <- whep:::.residue_krausmann_bridge()
  two <- bridge[bridge$item_cbs_code_crop == 2570L, ]
  testthat::expect_identical(nrow(two), 2L)

  out <- whep:::.residue_cbs_elements(.rcr_row(crop = 2570L))
  prod <- out$value[out$element == "production"]

  # The balance identity is NOT evidence of a split: production, feed and
  # other_uses all derive from the same `recovered`, so it holds however the
  # mass is assigned -- including if the join were deduplicated and the whole
  # tonnage booked under whichever category the join returned first. Compare
  # against what EACH category alone gives, by restricting the bridge.
  testthat::expect_equal(
    prod,
    out$value[out$element == "feed"] + out$value[out$element == "other_uses"]
  )

  single <- function(i) {
    testthat::with_mocked_bindings(
      {
        one <- whep:::.residue_cbs_elements(.rcr_row(crop = 2570L))
        one$value[one$element == "production"]
      },
      .residue_krausmann_bridge = function(...) two[i, ],
      .package = "whep"
    )
  }
  a <- single(1L)
  b <- single(2L)
  # The split is weighted by how many PRODUCTION ITEMS each category covers,
  # not even: 2570 "Oilcrops, Other" is eleven items in one category and one
  # in the other, so an even split would hand the minority half the mass.
  w <- two$category_weight
  expected <- (a * w[1] + b * w[2]) / sum(w)
  testthat::expect_equal(prod, expected)
  # Weighted, so it must sit strictly between the two single-category answers
  # and NOT at their midpoint, unless the weights happen to be equal.
  if (!isTRUE(all.equal(a, b))) {
    testthat::expect_gt(prod, min(a, b))
    testthat::expect_lt(prod, max(a, b))
    if (w[1] != w[2]) {
      testthat::expect_false(isTRUE(all.equal(prod, (a + b) / 2)))
    }
  }
  # The weights are the item counts, and they are lopsided for this crop.
  testthat::expect_true(all(w >= 1))
  testthat::expect_gt(max(w), min(w))
})

testthat::test_that("the CBS records how its residue rows were produced", {
  # calculate_residue_destinies() is a documented multi-method function whose
  # stamp used to be discarded in the summarise, so the CBS carried no record
  # of the method its residue rows came from.
  out <- whep:::.residue_recovered_split(.rcr_row(crop = 15L), warn = FALSE)
  testthat::expect_true("method_residue_destiny" %in% names(out))
  testthat::expect_equal(out$method_residue_destiny, "recovery_regional")
  alt <- whep:::.residue_recovered_split(
    .rcr_row(crop = 15L),
    warn = FALSE,
    method_destiny = "shares"
  )
  testthat::expect_equal(alt$method_residue_destiny, "shares")
})

# -- Destiny shares above one (whep#980) ---------------------------------------

# One area, one item, two years. 1951 is the FAOSTAT-anchor shape that produces
# the real violation: an observed destiny larger than the observed
# `domestic_supply`. 1950 carries only production and trade, so it has no
# observed destiny of its own and is the year the 1951 share is carried back
# to -- which is how a share above one reaches a published number.
.share_overflow_frame <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value,
    1950L, "Kuwait", 118L, "Hides and skins", 2748L, "production", 100,
    1950L, "Kuwait", 118L, "Hides and skins", 2748L, "import", 20,
    1950L, "Kuwait", 118L, "Hides and skins", 2748L, "export", 0,
    1951L, "Kuwait", 118L, "Hides and skins", 2748L, "production", 100,
    1951L, "Kuwait", 118L, "Hides and skins", 2748L, "import", 23,
    1951L, "Kuwait", 118L, "Hides and skins", 2748L, "export", 0,
    1951L, "Kuwait", 118L, "Hides and skins", 2748L, "domestic_supply", 123,
    1951L, "Kuwait", 118L, "Hides and skins", 2748L, "other_uses", 1373
  )
}

.share_overflow_args <- function() {
  list(
    primary_area = tibble::tibble(
      year = integer(),
      area = character(),
      area_code = integer(),
      item_cbs = character(),
      item_cbs_code = integer(),
      area_ha = double()
    ),
    gdp_pop = tibble::tibble(
      year = integer(),
      area_code = character(),
      pop = double()
    ),
    land_wide = tibble::tibble(
      year = integer(),
      area_code = integer(),
      Cropland = double(),
      Pasture = double(),
      agriland = double()
    )
  )
}

.run_share_overflow <- function(method) {
  a <- .share_overflow_args()
  whep:::.fill_historical_destinies(
    .share_overflow_frame(),
    a$primary_area,
    a$gdp_pop,
    a$land_wide,
    whep::items_full,
    share_overflow = method
  )
}

.other_uses_at <- function(result, yr) {
  result |>
    dplyr::filter(.data$year == yr, .data$element == "other_uses") |>
    dplyr::pull(.data$value)
}

test_that(".destiny_shares_above_one finds only the violating destinies", {
  # The invariant, stated once: every destiny reported must actually exceed
  # the supply it was divided by, and every destiny that does must be
  # reported. An equality test on one row would not catch a share column
  # wired to the wrong element.
  wide <- tibble::tribble(
    ~year, ~area_code, ~item_cbs, ~item_cbs_code, ~domestic_supply,
    1951L, 118L, "Hides and skins", 2748L, 123,
    1951L, 4L, "Wheat", 2511L, 1000,
    1951L, 9L, "Bovine Meat", 2731L, 100
  ) |>
    dplyr::mutate(
      food = c(NA, 500, 120),
      feed = c(NA, NA, NA),
      other_uses = c(1373, NA, NA),
      processing = c(NA, NA, NA),
      processing_primary = c(NA, NA, NA),
      food_share = whep:::.cbs_safe_ratio(food, domestic_supply),
      feed_share = whep:::.cbs_safe_ratio(feed, domestic_supply),
      other_uses_share = whep:::.cbs_safe_ratio(
        other_uses,
        domestic_supply
      ),
      processing_share = whep:::.cbs_safe_ratio(
        processing,
        domestic_supply
      ),
      processing_primary_share = whep:::.cbs_safe_ratio(
        processing_primary,
        domestic_supply
      )
    )

  over <- whep:::.destiny_shares_above_one(wide)

  expect_true(all(over$value > over$domestic_supply))
  expect_true(all(over$share > 1))
  expect_setequal(over$destiny, c("other_uses", "food"))
  expect_setequal(over$area_code, c(118L, 9L))
})

test_that("a destiny share above one is reported, not passed in silence", {
  # whep#980, called the way the pipeline calls it -- no `share_overflow`
  # argument at all. Before this change the default path warned nothing: the
  # 11.16x share was carried to every other year of the key and multiplied
  # back by that year's supply without a word.
  a <- .share_overflow_args()

  expect_warning(
    whep:::.fill_historical_destinies(
      .share_overflow_frame(),
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full
    ),
    class = "whep_destiny_share_overflow"
  )
})

test_that("share_overflow = 'report' leaves every value where it was", {
  # The default must move no published number: the 1951 observation stays as
  # reported, and the 11.16x share still fills 1950.
  result <- suppressWarnings(.run_share_overflow("report"))

  expect_equal(.other_uses_at(result, 1951L), 1373)
  # 1950 supply is 100 + 20 - 0 = 120, filled at the 1951 share 1373/123.
  expect_equal(.other_uses_at(result, 1950L), 120 * 1373 / 123)
})

test_that("share_overflow = 'clamp' caps the filled destiny at the supply", {
  result <- suppressWarnings(.run_share_overflow("clamp"))

  # The observation itself is never overwritten -- `.apply_filled_shares()`
  # only coalesces into a gap -- but the year it fills now gets the whole
  # supply and no more.
  expect_equal(.other_uses_at(result, 1951L), 1373)
  expect_equal(.other_uses_at(result, 1950L), 120)
})

test_that("share_overflow = 'drop' refuses to fill from a violating share", {
  result <- suppressWarnings(.run_share_overflow("drop"))

  # 1951 is the only observation of this key, so dropping its share leaves
  # 1950 with nothing to fill from and `.finalise_historical()` books a zero.
  expect_equal(.other_uses_at(result, 1951L), 1373)
  expect_equal(.other_uses_at(result, 1950L), 0)
})

test_that("share_overflow = 'abort' refuses to build", {
  expect_error(
    .run_share_overflow("abort"),
    class = "whep_destiny_share_overflow"
  )
})

test_that("share_overflow rejects an unknown method", {
  expect_error(
    .run_share_overflow("renormalise"),
    class = "rlang_error"
  )
})

test_that("build_commodity_balances validates share_overflow", {
  expect_error(
    build_commodity_balances(
      example = TRUE,
      options = cbs_options(share_overflow = "renormalise")
    ),
    class = "rlang_error"
  )
  expect_warning(
    build_commodity_balances(
      .fixed_data = tibble::tibble(
        year = c(2010L, 2011L),
        area = "Spain",
        area_code = 203L,
        item_cbs = "Wheat and products",
        item_cbs_code = 2511L,
        element = "import",
        value = c(1, 2),
        source = "FAOSTAT_trade"
      ),
      options = cbs_options(share_overflow = "clamp")
    ),
    "ignored"
  )
})

test_that("a balanced frame reports nothing", {
  frame <- .share_overflow_frame() |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$element == "other_uses",
        100,
        .data$value
      )
    )
  a <- .share_overflow_args()

  expect_no_warning(
    whep:::.fill_historical_destinies(
      frame,
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full,
      share_overflow = "report"
    )
  )
})

# A `.cbs_pp_items()` row: its `processing_primary` is the copy of production
# that `.assemble_cbs_sources()` makes, so the share is
# production / (production + import - export) and exceeds 1 whenever the item
# is a net exporter. Nothing about the balance is wrong, which is why the
# report has to separate it from a source that does not close (whep#980).
.pp_overflow_frame <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs, ~item_cbs_code, ~domestic_supply,
    1952L, 68L, "Hops", 677L, 417,
    1951L, 118L, "Hides and skins", 2748L, 123
  ) |>
    dplyr::mutate(
      food = NA_real_,
      feed = NA_real_,
      other_uses = c(NA, 1373),
      processing = NA_real_,
      processing_primary = c(1417, NA),
      food_share = whep:::.cbs_safe_ratio(food, domestic_supply),
      feed_share = whep:::.cbs_safe_ratio(feed, domestic_supply),
      other_uses_share = whep:::.cbs_safe_ratio(
        other_uses,
        domestic_supply
      ),
      processing_share = whep:::.cbs_safe_ratio(
        processing,
        domestic_supply
      ),
      processing_primary_share = whep:::.cbs_safe_ratio(
        processing_primary,
        domestic_supply
      )
    )
}

test_that("the census separates a construction from a reported overflow", {
  over <- whep:::.destiny_shares_above_one(.pp_overflow_frame())

  expect_true("structural" %in% names(over))
  expect_setequal(over$destiny, c("other_uses", "processing_primary"))
  expect_true(over$structural[over$destiny == "processing_primary"])
  expect_false(over$structural[over$destiny == "other_uses"])
})

test_that("the overflow report names the construction subset", {
  # Without the split the maintainer reads 108 offenders where 19 of them are
  # a trade ratio no setting can move, which overstates what the choice of
  # `share_overflow` is about (whep#980).
  over <- whep:::.destiny_shares_above_one(.pp_overflow_frame())

  expect_warning(
    whep:::.report_share_overflow(over, "report"),
    "processing_primary.*construction"
  )
  # A frame with no construction case must not grow the extra bullet.
  reported <- tryCatch(
    whep:::.report_share_overflow(
      dplyr::filter(over, !.data$structural),
      "report"
    ),
    warning = conditionMessage
  )
  expect_false(grepl("construction", reported))
})


# -- .primary_to_cbs fao_flag (whep#1044) --------------------------------------

.make_flagged_primary_all <- function(flags) {
  tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value, ~source,
    2019L, 203L,       "15",            2511L,          NA_character_,   "tonnes", 3e6,    "FAOSTAT_prod",
    2019L, 203L,       "16",            2511L,          NA_character_,   "tonnes", 2e6,    "FAOSTAT_prod",
    2019L, 203L,       "44",            2513L,          NA_character_,   "tonnes", 1e6,    "FAOSTAT_prod",
    2019L, 203L,       "15",            2511L,          NA_character_,   "ha",     1e6,    "FAOSTAT_prod"
  ) |>
    dplyr::mutate(fao_flag = flags)
}

test_that(".primary_to_cbs carries the production flag through its sum", {
  # whep#1044: the CBS row is the sum of the production items that map to one
  # CBS item, so its flag is only defined when every one of them agrees. Before
  # this the column did not survive `.primary_to_cbs()` at all, so the
  # FAOSTAT_prod rows of the CBS were NA however faithfully
  # `build_primary_production()` reported the flag.
  result <- .make_flagged_primary_all(c("A", "A", "E", "I")) |>
    whep:::.primary_to_cbs() |>
    tibble::as_tibble()

  expect_true("fao_flag" %in% names(result))
  # Items 15 and 16 both map to CBS 2511 and both are "A", so the sum keeps it.
  wheat <- result |> dplyr::filter(item_cbs_code == 2511L)
  expect_equal(wheat$value, 5e6)
  expect_equal(wheat$fao_flag, "A")
  # A single-item CBS row keeps its own flag.
  barley <- result |> dplyr::filter(item_cbs_code == 2513L)
  expect_equal(barley$fao_flag, "E")
})

test_that(".primary_to_cbs drops a flag its parts disagree about", {
  result <- .make_flagged_primary_all(c("A", "E", "E", "I")) |>
    whep:::.primary_to_cbs() |>
    tibble::as_tibble()

  wheat <- result |> dplyr::filter(item_cbs_code == 2511L)
  expect_equal(wheat$value, 5e6)
  expect_true(is.na(wheat$fao_flag))
})

test_that(".primary_to_cbs does not credit an unflagged part's share", {
  # whep#1044: an `NA` flag on a production row means FAOSTAT published no
  # flag for that number -- it is WHEP's own estimate. A CBS sum over an "A"
  # item and an unflagged one is not an official measurement, but the fold
  # used to skip the `NA` and report "A": Argentina 2010 "Oilcrops, Other"
  # read "A" for 79,459 t of which 32,170 t carried no flag.
  result <- .make_flagged_primary_all(c("A", NA, "E", "I")) |>
    whep:::.primary_to_cbs() |>
    tibble::as_tibble()

  wheat <- result |> dplyr::filter(item_cbs_code == 2511L)
  expect_equal(wheat$value, 5e6)
  expect_true(is.na(wheat$fao_flag))
  # A single-item row is unaffected by the stricter rule.
  barley <- result |> dplyr::filter(item_cbs_code == 2513L)
  expect_equal(barley$fao_flag, "E")
})

test_that(".primary_to_cbs emits fao_flag when production carries none", {
  result <- .make_flagged_primary_all(NA_character_) |>
    dplyr::select(-fao_flag) |>
    whep:::.primary_to_cbs() |>
    tibble::as_tibble()

  expect_true("fao_flag" %in% names(result))
  expect_true(all(is.na(result$fao_flag)))
  # And the values are the ones the flag-free build produced.
  expect_equal(
    result |> dplyr::filter(item_cbs_code == 2511L) |> dplyr::pull(value),
    5e6
  )
})


# -- unit keying in the CBS sums (whep#1024) ----------------------------------

# The crosswalk `.get_traded_residues()` needs, hand-built so the test stays
# offline and independent of `whep::cbs_trade_codes` edits. Item 801 is an oil
# cake (kept by `comm_group`), item 866 is a live animal the same trade record
# reports in head counts.
.residue_crosswalk <- function() {
  list(
    cbs_trade = tibble::tribble(
      ~item_code_trade, ~item_cbs,
      801L,             "Cake, soybeans",
      866L,             "Cattle"
    ),
    items = tibble::tribble(
      ~item_cbs,        ~item_cbs_code, ~comm_group,
      "Cake, soybeans", 2590L,          "Oil cakes",
      "Cattle",         866L,           "Live animals"
    )
  )
}

.residue_trade_rows <- function() {
  tibble::tribble(
    ~year, ~area,   ~area_code, ~item_code_trade, ~element, ~unit, ~value,
    2015L, "Spain", 203L,       801L,             "import", "t",   100,
    2015L, "Spain", 203L,       801L,             "import", "t",   50
  ) |>
    data.table::as.data.table()
}

test_that(".get_traded_residues sums mass and says nothing when all is mass", {
  cw <- .residue_crosswalk()

  expect_no_warning(
    result <- whep:::.get_traded_residues(
      .residue_trade_rows(),
      cw$cbs_trade,
      cw$items
    )
  )

  expect_equal(nrow(result), 1L)
  expect_equal(result$value, 150)
})

test_that(".get_traded_residues drops head counts instead of summing them", {
  # The whep#865 shape one source over: `.read_fao_trade()` emits `An` and
  # `1000 An` and `No` beside `t`, and the summarise drops `unit` from the
  # key. Only a crosswalk edit or a FAOSTAT relabel stands between that and
  # head counts landing in a tonnes column, so the row has to go, and go
  # loudly. The crosswalk is bent here to put a head-count trade code onto a
  # residue item, which is exactly the edit the guard exists for.
  cw <- .residue_crosswalk()
  cw$cbs_trade$item_cbs[2] <- "Cake, soybeans"
  mixed <- data.table::rbindlist(list(
    .residue_trade_rows(),
    data.table::data.table(
      year = 2015L,
      area = "Spain",
      area_code = 203L,
      item_code_trade = 866L,
      element = "import",
      unit = "An",
      value = 4000
    )
  ))

  expect_warning(
    result <- whep:::.get_traded_residues(mixed, cw$cbs_trade, cw$items),
    "not denominated in mass"
  )

  expect_equal(nrow(result), 1L)
  expect_equal(result$value, 150)
})

test_that(".get_traded_residues aborts when the trade record lost its unit", {
  cw <- .residue_crosswalk()
  unitless <- .residue_trade_rows()
  unitless[, unit := NULL]

  expect_error(
    whep:::.get_traded_residues(unitless, cw$cbs_trade, cw$items),
    "has no"
  )
})

.fiber_rows <- function(units) {
  tibble::tibble(
    year = 2015L,
    area = "Spain",
    area_code = 203L,
    item_cbs = "Tobacco",
    item_cbs_code = 826L,
    element = "production",
    unit = units,
    value = c(10, 5)
  ) |>
    data.table::as.data.table()
}

.fiber_crosswalk <- function() {
  list(
    cbs_trade = tibble::tribble(
      ~item_code_trade, ~item_cbs,
      826L,             "Tobacco"
    ),
    items = tibble::tribble(
      ~item_cbs, ~item_cbs_code,
      "Tobacco", 826L
    )
  )
}

test_that(".get_fiber_tobacco sums a single-unit record unchanged", {
  # The `faostat-cbs-new` pin ships `Unit` as a logical column of a single
  # `TRUE`, which `.normalise_units()` stringifies (whep#1025). One unit is
  # one unit, so the guard has to pass it through untouched -- a mass-only
  # filter here would drop the whole record.
  cw <- .fiber_crosswalk()

  result <- whep:::.get_fiber_tobacco(
    .fiber_rows(c("TRUE", "TRUE")),
    cw$cbs_trade,
    cw$items
  )

  expect_equal(nrow(result), 1L)
  expect_equal(result$value, 15)
})

test_that(".get_fiber_tobacco aborts on a mixed-unit record", {
  cw <- .fiber_crosswalk()

  expect_error(
    whep:::.get_fiber_tobacco(
      .fiber_rows(c("tonnes", "1000 No")),
      cw$cbs_trade,
      cw$items
    ),
    "mixes 2 units"
  )
})

test_that(".get_fiber_tobacco aborts when the record has no unit column", {
  cw <- .fiber_crosswalk()
  unitless <- .fiber_rows(c("tonnes", "tonnes"))
  unitless[, unit := NULL]

  expect_error(
    whep:::.get_fiber_tobacco(unitless, cw$cbs_trade, cw$items),
    "has no"
  )
})

# whep#1250. FAOSTAT's CB reports rubber as a two-link chain: 836 hands its
# `Processed` (dropped by `.extract_fao()`, whep#811) to 837, which reports the
# same tonnage again as its own `production`. Both links map onto CBS Rubber,
# so summing their production counts it twice (Thailand 2020: 8.26 Mt against
# 4.86 Mt in FAOSTAT_prod), and a country that only processes imported rubber
# (Uzbekistan) is booked as a rubber producer.
test_that(".get_fiber_tobacco counts chain production once, at the first link", {
  cbs_new <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~element,          ~value,
    216L,       836L,           "production",      100,
    216L,       836L,           "import",          1,
    216L,       836L,           "export",          11,
    216L,       837L,           "production",      90,
    216L,       837L,           "export",          40,
    216L,       837L,           "stock_variation", 5,
    216L,       837L,           "other_uses",      45,
    235L,       836L,           "import",          10,
    235L,       837L,           "production",      10,
    235L,       837L,           "other_uses",      10
  ) |>
    dplyr::mutate(
      year = 2020L,
      area = as.character(area_code),
      item_cbs = "Natural rubber",
      unit = "TRUE"
    ) |>
    data.table::as.data.table()

  booked <- whep:::.get_fiber_tobacco(
    cbs_new,
    tibble::tribble(
      ~item_code_trade, ~item_cbs,
      836L,             "Rubber",
      837L,             "Rubber"
    ),
    tibble::tribble(
      ~item_cbs, ~item_cbs_code,
      "Rubber",  2672L
    )
  )
  wide <- booked |>
    tidyr::pivot_wider(
      id_cols = area_code,
      names_from = element,
      values_from = value,
      values_fill = 0
    ) |>
    dplyr::arrange(area_code)

  expect_equal(wide$production, c(100, 0))
  # The aggregated item balances once production is counted once: supply
  # (production + import - export - stock build-up) equals the last link's
  # use. Summing both links' production leaves it 90 and 10 t over.
  expect_equal(
    wide$production + wide$import - wide$export - wide$stock_variation,
    wide$other_uses
  )
})

# whep#1276. FAOSTAT's CB reports tobacco as unmanufactured leaf (826) and
# three manufactured products (828 cigarettes, 829 cigars, 831 other), all
# mapped onto CBS Tobacco. Only the leaf is a crop; the products are made from
# leaf that is already in the balance as 826 production or import. Summing
# their production booked the Netherlands 2019 -- no 826 production, 54.3 kt
# of 831 -- as a tobacco producer.
test_that(".get_fiber_tobacco books tobacco production from the leaf only", {
  cbs_new <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~element,     ~value,
    150L,       826L,           "import",     94,
    150L,       826L,           "export",     28,
    150L,       826L,           "other_uses", 66,
    150L,       831L,           "production", 54,
    150L,       831L,           "export",     64,
    230L,       826L,           "production", 2,
    230L,       828L,           "production", 55,
    230L,       829L,           "production", 1.5
  ) |>
    dplyr::mutate(
      year = 2019L,
      area = as.character(area_code),
      item_cbs = "Tobacco",
      unit = "TRUE"
    ) |>
    data.table::as.data.table()

  booked <- whep:::.get_fiber_tobacco(
    cbs_new,
    tibble::tribble(
      ~item_code_trade, ~item_cbs,
      826L,             "Tobacco",
      828L,             "Tobacco",
      829L,             "Tobacco",
      831L,             "Tobacco"
    ),
    tibble::tribble(
      ~item_cbs, ~item_cbs_code,
      "Tobacco", 2671L
    )
  )
  production <- booked |>
    dplyr::filter(element == "production") |>
    dplyr::arrange(area_code)

  expect_equal(production$area_code, 230L)
  expect_equal(production$value, 2)
  # Trade in the manufactured products is still booked.
  expect_equal(
    booked |>
      dplyr::filter(area_code == 150L, element == "export") |>
      dplyr::pull(value),
    92
  )
})

test_that(".select_best_source aborts when one key carries two units", {
  # `key_cols` excludes `unit`, and everything after it reads `value` with the
  # unit already gone: `fun.aggregate` sums a duplicated (key, source) pair and
  # `other_mean` averages across sources. Either way one key in two units
  # becomes one number denominated in neither.
  cbs_raw_all <- tibble::tribble(
    ~area,   ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~year, ~value, ~source,           ~unit,
    "Spain", 203L,       "Cattle",  866L,           "production", 2010L, 5000,   "FAOSTAT_FBS_Old", "tonnes",
    "Spain", 203L,       "Cattle",  866L,           "production", 2010L, 3000,   "FAOSTAT_FBS_Old", "1000 No"
  )

  expect_error(
    whep:::.select_best_source(cbs_raw_all),
    "mixes 2 units"
  )
})

test_that(".select_best_source allows two units on different keys", {
  # Two units are how a mixed-unit source is meant to travel -- one row per
  # unit. Only a unit split WITHIN one summed key is the defect, so the guard
  # must not reject a frame it would leave alone.
  cbs_raw_all <- tibble::tribble(
    ~area,   ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~year, ~value, ~source,        ~unit,
    "Spain", 203L,       "Wheat",   2511L,          "production", 2010L, 5000,   "FAOSTAT_prod", "tonnes",
    "Spain", 203L,       "Cattle",  866L,           "production", 2010L, 3000,   "FAOSTAT_prod", "1000 No"
  )

  result <- whep:::.select_best_source(cbs_raw_all)

  expect_equal(nrow(result), 2L)
  expect_setequal(result$value, c(5000, 3000))
})

test_that(".select_best_source tolerates a source that carries no unit", {
  # Crop residues and the pre-1961 historical trade arrive without the column,
  # so `rbindlist(fill = TRUE)` gives them `NA`. Counting `NA` as a unit of its
  # own would abort every real build without a number being wrong.
  cbs_raw_all <- tibble::tribble(
    ~area,   ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~year, ~value, ~source,           ~unit,
    "Spain", 203L,       "Wheat",   2511L,          "production", 2010L, 5000,   "FAOSTAT_prod",    "tonnes",
    "Spain", 203L,       "Wheat",   2511L,          "production", 2010L, 4000,   "FAOSTAT_FBS_New", NA_character_
  )

  result <- whep:::.select_best_source(cbs_raw_all)

  expect_equal(nrow(result), 1L)
  expect_equal(result$value, 5000)
})

test_that(".select_best_source aborts on a frame with no unit column", {
  cbs_raw_all <- tibble::tribble(
    ~area,   ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~year, ~value, ~source,
    "Spain", 203L,       "Wheat",   2511L,          "production", 2010L, 5000,   "FAOSTAT_prod"
  )

  expect_error(
    whep:::.select_best_source(cbs_raw_all),
    "has no"
  )
})

# -- Negative computed domestic supply (whep#1065) -----------------------------

# One area, one item, two years, and the whole mechanism.
#
# 1951 is the FAOSTAT-anchor shape: it reports a `domestic_supply` and two
# destinies that exhaust it, so it fixes `other_uses_share` at 0.8 and
# `food_share` at 0.2. 1950 reports only production and trade, so its supply
# has to be RECONSTRUCTED -- and its export exceeds production plus import, so
# the reconstruction is -300. That negative number is then multiplied by the
# 1951 shares, which is how a negative "other uses" reaches a published
# number.
.negative_supply_frame <- function() {
  tibble::tribble(
    ~year, ~area,           ~element,          ~value,
    1950L, "United States", "production",         100,
    1950L, "United States", "import",               0,
    1950L, "United States", "export",             400,
    1951L, "United States", "production",         100,
    1951L, "United States", "import",               0,
    1951L, "United States", "export",               0,
    1951L, "United States", "domestic_supply",    100,
    1951L, "United States", "other_uses",          80,
    1951L, "United States", "food",                20
  ) |>
    dplyr::mutate(
      area_code = 231L,
      item_cbs = "Tobacco",
      item_cbs_code = 2671L
    )
}

.negative_supply_args <- function() {
  list(
    primary_area = tibble::tibble(
      year = integer(),
      area = character(),
      area_code = integer(),
      item_cbs = character(),
      item_cbs_code = integer(),
      area_ha = double()
    ),
    gdp_pop = tibble::tibble(
      year = integer(),
      area_code = character(),
      pop = double()
    ),
    land_wide = tibble::tibble(
      year = integer(),
      area_code = integer(),
      Cropland = double(),
      Pasture = double(),
      agriland = double()
    )
  )
}

.run_negative_supply <- function(method) {
  a <- .negative_supply_args()
  whep:::.fill_historical_destinies(
    .negative_supply_frame(),
    a$primary_area,
    a$gdp_pop,
    a$land_wide,
    whep::items_full,
    negative_supply = method
  )
}

# The same run, warning muffled, built once per method and shared by the tests
# that read its values (#1349). Tests that assert the warning or the abort
# still call `.run_negative_supply()` themselves.
.negative_supply_quiet <- function(method) {
  memo_fixture(
    paste0("cbs_negative_supply_", method),
    \() suppressWarnings(.run_negative_supply(method))
  )
}

.destiny_elements <- function() {
  c("food", "feed", "other_uses", "processing", "processing_primary", "seed")
}

test_that("a reconstructed negative domestic supply is reported", {
  expect_warning(
    .run_negative_supply("report"),
    class = "whep_negative_supply"
  )
})

test_that("the reported row carries the negative supply and its keys", {
  reported <- whep:::.negative_computed_supply(
    tibble::tibble(
      year = c(1950L, 1951L),
      area_code = c(231L, 231L),
      item_cbs = c("Tobacco", "Tobacco"),
      item_cbs_code = c(2671L, 2671L),
      production = c(100, 100),
      import = c(0, 0),
      export = c(400, 0),
      domestic_supply = c(NA_real_, 100)
    ),
    computed = c(-300, 100)
  )

  expect_equal(nrow(reported), 1L)
  expect_equal(reported$year, 1950L)
  expect_equal(reported$computed_supply, -300)
})

test_that("an observed negative domestic supply is not reported", {
  # Only the reconstruction can be negative here: `.select_best_source()`
  # already clamps an observed one at zero. Reporting an observed value would
  # be reporting the wrong quantity.
  reported <- whep:::.negative_computed_supply(
    tibble::tibble(
      year = 1950L,
      area_code = 231L,
      item_cbs = "Tobacco",
      item_cbs_code = 2671L,
      production = 100,
      import = 0,
      export = 400,
      domestic_supply = -300
    ),
    computed = -300
  )

  expect_equal(nrow(reported), 0L)
})

test_that("the default floors the reconstruction", {
  # whep#1065: the default leaves no negative destiny. Pinned so that
  # switching back to passing negatives through is a visible change.
  a <- .negative_supply_args()
  out <- suppressWarnings(
    whep:::.fill_historical_destinies(
      .negative_supply_frame(),
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full
    )
  )

  expect_equal(out, suppressWarnings(.run_negative_supply("floor")))
  expect_equal(nrow(whep:::.negative_cbs_values(out)), 0L)
})

test_that("the default still warns about a negative reconstruction", {
  # Flooring rebooks the mass; it must not do so in silence.
  a <- .negative_supply_args()
  expect_warning(
    whep:::.fill_historical_destinies(
      .negative_supply_frame(),
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full
    ),
    regexp = "stock withdrawal",
    class = "whep_negative_supply"
  )
})

test_that("report passes the negative destinies through", {
  # The pre-whep#1065-default behaviour, pinned so `"report"` stays a faithful
  # sensitivity run against the old numbers. Asserted on the SIGN, because
  # the balance identity cannot see this: the same negative sits on both
  # sides of it.
  out <- .negative_supply_quiet("report")

  supply <- out |>
    dplyr::filter(year == 1950L, element == "domestic_supply") |>
    dplyr::pull(value)
  other_uses <- out |>
    dplyr::filter(year == 1950L, element == "other_uses") |>
    dplyr::pull(value)

  expect_equal(supply, -300)
  expect_equal(other_uses, -240)
})

test_that("the balance identity holds while a destiny is negative", {
  # Why a balance check cannot be the test for whep#1065: reconcile the row
  # and it reconciles, because `sum(destinies) == domestic_supply` is true of
  # a negative supply too. The sign is the only thing that shows the defect.
  out <- .negative_supply_quiet("report")

  row <- out |>
    dplyr::filter(year == 1950L) |>
    tidyr::pivot_wider(names_from = element, values_from = value)
  uses <- row |>
    dplyr::select(dplyr::all_of(.destiny_elements())) |>
    rowSums()

  expect_equal(unname(uses), row$domestic_supply)
  expect_lt(row$other_uses, 0)
})

test_that("flooring leaves no negative destiny", {
  # The invariant, not a hand-picked expectation: no use of any item in any
  # year may be negative.
  out <- .negative_supply_quiet("floor")
  destinies <- dplyr::filter(out, element %in% .destiny_elements())

  expect_gt(nrow(destinies), 0L)
  expect_true(all(destinies$value >= 0))
  expect_equal(
    out |>
      dplyr::filter(year == 1950L, element == "domestic_supply") |>
      dplyr::pull(value),
    0
  )
})

test_that("flooring leaves an observed supply and its destinies alone", {
  out <- .negative_supply_quiet("floor")

  expect_equal(
    out |>
      dplyr::filter(year == 1951L, element == "domestic_supply") |>
      dplyr::pull(value),
    100
  )
  expect_equal(
    out |>
      dplyr::filter(year == 1951L, element == "other_uses") |>
      dplyr::pull(value),
    80
  )
  expect_equal(
    out |>
      dplyr::filter(year == 1951L, element == "food") |>
      dplyr::pull(value),
    20
  )
})

test_that("flooring keeps the exported mass as a stock withdrawal", {
  # `"floor"` is also the stock-draw treatment: it books no negative use, and
  # the mass the reconstruction could not source stays visible as the
  # `production + import - export - domestic_supply` residual that
  # `.reestimate_domestic_supply()` computes and `.pivot_cbs_wide()` splits
  # into `stock_withdrawal`. Nothing is silently discarded.
  out <- .negative_supply_quiet("floor")
  row <- out |>
    dplyr::filter(year == 1950L) |>
    tidyr::pivot_wider(names_from = element, values_from = value)

  residual <- row$production + row$import - row$export - row$domestic_supply

  expect_equal(residual, -300)
  expect_equal(row$export, 400)
})

test_that("aborting refuses the build", {
  expect_error(
    .run_negative_supply("abort"),
    class = "whep_negative_supply"
  )
})

test_that("an unknown negative_supply method is rejected", {
  expect_error(.run_negative_supply("clamp"), class = "rlang_error")
})

test_that("a frame with no negative reconstruction is silent", {
  a <- .negative_supply_args()
  clean <- .negative_supply_frame() |>
    dplyr::mutate(
      value = dplyr::if_else(
        year == 1950L & element == "export",
        0,
        value
      )
    )

  expect_no_warning(
    whep:::.fill_historical_destinies(
      clean,
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full,
      negative_supply = "report"
    )
  )
})

# -- negative values reaching the published balance (#1065) --------------------

# The reconstruction report above names ONE cause of a negative use. The
# published balance can carry one from others -- the processed-products round
# books `production - export`, and user-supplied `historical_data` bypasses the
# observed-value clamp -- so the guard sits on the output, whatever the cause.
# Every element of the long balance is a non-negative mass except
# `stock_variation`, which is signed by definition.
.negative_output_frame <- function() {
  tibble::tribble(
    ~year, ~element,          ~value,
    1950L, "production",         100,
    1950L, "export",             400,
    1950L, "domestic_supply",      0,
    1950L, "other_uses",        -240,
    1950L, "food",               -60,
    1950L, "stock_variation",    -300,
    1962L, "production",         100,
    1962L, "domestic_supply",    100,
    1962L, "food",               100
  ) |>
    dplyr::mutate(
      area = "United States",
      area_code = 231L,
      item_cbs = "Tobacco",
      item_cbs_code = 2671L,
      source = "historical_fill"
    )
}

test_that("a negative use in the published balance is reported", {
  expect_warning(
    build_commodity_balances(.fixed_data = .negative_output_frame()),
    class = "whep_negative_cbs_value"
  )
})

test_that("the report names every negative non-stock row and nothing else", {
  negative <- .negative_output_frame() |>
    whep:::.negative_cbs_values()

  expect_setequal(negative$element, c("other_uses", "food"))
  expect_true(all(negative$value < 0))
  expect_false("stock_variation" %in% negative$element)
})

test_that("a negative stock variation alone is not reported", {
  # A stock draw is what `stock_variation < 0` means; it is not a defect.
  frame <- .negative_output_frame() |>
    dplyr::filter(!element %in% c("other_uses", "food"))

  expect_no_warning(
    build_commodity_balances(.fixed_data = frame),
    class = "whep_negative_cbs_value"
  )
})

test_that("the reported values are published unchanged", {
  # The guard reports; it does not alter. `negative_supply` is where the
  # treatment is chosen.
  out <- suppressWarnings(
    build_commodity_balances(.fixed_data = .negative_output_frame())
  )

  expect_equal(
    out |>
      dplyr::filter(year == 1950L, element == "other_uses") |>
      dplyr::pull(value),
    -240
  )
})

test_that("the report states which negative_supply produced it", {
  # The treatment is recorded in the message, so a log shows under which
  # setting a published negative was produced.
  expect_warning(
    whep:::.report_negative_cbs_values(
      .negative_output_frame(),
      negative_supply = "floor"
    ),
    "floor"
  )
})

test_that("a key with a negative reconstruction is stamped on its rows", {
  # The published row must carry its own provenance, not only the build log:
  # the 1950 key reconstructs -300, the observed 1951 key does not.
  out <- .negative_supply_quiet("report")

  expect_true(all(out$supply_negative[out$year == 1950L]))
  expect_false(any(out$supply_negative[out$year == 1951L]))
})

test_that("the stamp becomes a source label naming the treatment", {
  flag <- c(TRUE, FALSE, NA)

  expect_equal(
    whep:::.historical_fill_source(flag, "report"),
    c("historical_fill_negative_supply", "historical_fill", "historical_fill")
  )
  expect_equal(
    whep:::.historical_fill_source(flag, "floor"),
    c("historical_fill_floored_supply", "historical_fill", "historical_fill")
  )
})

test_that("the negative-supply labels rank as historical rows", {
  # They are assigned after every ranking runs, but if one ever met
  # `.cbs_source_rank()` it must rank where the plain back-cast does.
  labels <- c(
    "historical_fill_negative_supply",
    "historical_fill_floored_supply"
  )

  expect_equal(
    whep:::.cbs_source_rank(labels, 1950L),
    whep:::.cbs_source_rank(c("historical_fill", "historical_fill"), 1950L)
  )
})

test_that("flooring leaves nothing for the output guard to report", {
  # The invariant, end to end on the reconstruction fixture: under `"floor"`
  # no non-stock element of any row is negative.
  out <- .negative_supply_quiet("floor")

  expect_equal(nrow(whep:::.negative_cbs_values(out)), 0L)
  expect_gt(
    nrow(whep:::.negative_cbs_values(
      suppressWarnings(.run_negative_supply("report"))
    )),
    0L
  )
})

# -- historical trade scale screen ---------------------------------------------

# Issue whep#1085. The `historical-trade-*` pins carry a block of USA rows
# whose `value` is not the tonnage its `"1000 MT"` label claims: item 831,
# "Tobacco products nes", is published at 115,136 for 1951, i.e. 115.1 Mt of
# tobacco products exported by one country in a year. The screen bounds a single
# reporter's pre-1961 flow by the largest WORLD flow FAOSTAT has ever recorded
# for the same item, which is a measured bound rather than a chosen cap.
.hist_scale_rows <- function() {
  tibble::tribble(
    ~iso3, ~year, ~item_code, ~measurement, ~value,
    "USA", 1951L, 831,        "1000 MT",    115136,
    "USA", 1951L, 826,        "1000 MT",    248,
    "ESP", 1951L, 15,         "1000 MT",    10
  ) |>
    data.table::as.data.table()
}

.hist_scale_reference <- function() {
  tibble::tribble(
    ~item_code_trade, ~element, ~world_max,
    831L,             "export", 9e4,
    826L,             "export", 5e6,
    15L,              "export", 2e8
  ) |>
    data.table::as.data.table()
}

.hist_scale_raw <- function() {
  tibble::tribble(
    ~year, ~iso3c, ~item_code_trade, ~element, ~value,
    1951L, "USA",  831L,             "export", 115136e3,
    1951L, "USA",  826L,             "export", 248e3,
    1951L, "ESP",  15L,              "export", 10e3
  ) |>
    data.table::as.data.table()
}

test_that(".screen_hist_trade_scale reports impossible rows and keeps them", {
  expect_warning(
    kept <- whep:::.screen_hist_trade_scale(
      .hist_scale_raw(),
      .hist_scale_reference(),
      method = "report"
    ),
    "cannot be the tonnage"
  )

  expect_equal(nrow(kept), 3L)
  expect_equal(sum(kept$value), 115136e3 + 248e3 + 10e3)
})

test_that(".screen_hist_trade_scale drops only the flagged rows", {
  expect_warning(
    kept <- whep:::.screen_hist_trade_scale(
      .hist_scale_raw(),
      .hist_scale_reference(),
      method = "drop"
    ),
    "cannot be the tonnage"
  )

  expect_equal(nrow(kept), 2L)
  expect_false(831L %in% kept$item_code_trade)
  expect_setequal(kept$item_code_trade, c(826L, 15L))
})

test_that(".screen_hist_trade_scale aborts when asked to", {
  expect_error(
    whep:::.screen_hist_trade_scale(
      .hist_scale_raw(),
      .hist_scale_reference(),
      method = "abort"
    ),
    class = "whep_hist_trade_scale"
  )
})

test_that(".screen_hist_trade_scale is silent when nothing is impossible", {
  plausible <- .hist_scale_raw()[item_code_trade != 831L]

  expect_no_warning(
    kept <- whep:::.screen_hist_trade_scale(
      plausible,
      .hist_scale_reference(),
      method = "report"
    )
  )
  expect_equal(nrow(kept), 2L)
})

test_that(".screen_hist_trade_scale says so when it has no reference", {
  expect_warning(
    kept <- whep:::.screen_hist_trade_scale(
      .hist_scale_raw(),
      .hist_scale_reference()[0L],
      method = "report"
    ),
    "no FAOSTAT world reference"
  )
  expect_equal(nrow(kept), 3L)
})

test_that(".screen_hist_trade_scale rejects an unknown method", {
  expect_error(
    whep:::.screen_hist_trade_scale(
      .hist_scale_raw(),
      .hist_scale_reference(),
      method = "clamp"
    )
  )
})

test_that(".hist_trade_world_reference sums FAOSTAT over reporters", {
  fao_trade <- tibble::tribble(
    ~year, ~area_code, ~item_code_trade, ~element, ~unit, ~value,
    1961L, 231L,       831L,             "export", "t",   4722,
    1961L, 68L,        831L,             "export", "t",   1000,
    1990L, 231L,       831L,             "export", "t",   20000,
    1961L, 231L,       1057L,            "export", "An",  5e6,
    1961L, 231L,       831L,             "import", "t",   576
  ) |>
    data.table::as.data.table()

  ref <- whep:::.hist_trade_world_reference(fao_trade)

  exports <- ref[ref$item_code_trade == 831L & ref$element == "export", ]
  expect_equal(exports$world_max, 20000)
  # Head counts are not mass and must not become a tonnage bound.
  expect_false(1057L %in% ref$item_code_trade)
  expect_true("import" %in% ref$element)
})

test_that(".read_historical_trade screens against the reference given", {
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      if (pin_alias == "historical-trade-exports") {
        return(.hist_scale_rows())
      }
      .hist_scale_rows()[0L]
    }
  )

  expect_warning(
    dropped <- whep:::.read_historical_trade(
      reference = .hist_scale_reference(),
      scale_screen = "drop"
    ),
    "cannot be the tonnage"
  )

  usa_tobacco <- dropped[
    dropped$area_code == 231L & dropped$item_cbs == "Tobacco",
  ]
  expect_equal(sum(usa_tobacco$value), 248e3)
})

# -- Export share above one (whep#1086) ---------------------------------------

# Soyabean Cake 1956 is the worst real key measured on a 1950-1965 build: the
# world CBS carries no production for it at all before 1961, so the share is
# world export over world import alone. Wine 1965 is a compliant key, present
# so the tests can show that a policy touches only the violating one.
.export_overflow_glob <- function() {
  tibble::tribble(
    ~year, ~item_cbs,       ~element,      ~value,
    1956L, "Soyabean Cake", "import",        2000,
    1956L, "Soyabean Cake", "export",      886000,
    1956L, "Soyabean Cake", "feed",          1500,
    1956L, "Soyabean Cake", "other_uses",     500,
    1965L, "Wine",          "production",  100000,
    1965L, "Wine",          "import",       10000,
    1965L, "Wine",          "export",       20000,
    1965L, "Wine",          "food",         80000
  )
}

.export_overflow_processed <- function() {
  tibble::tribble(
    ~year, ~area,    ~area_code, ~item_cbs,       ~value_final,
    1956L, "Brazil", 21L,        "Soyabean Cake",         1000,
    1965L, "France", 68L,        "Wine",                  5000
  )
}

.run_export_overflow <- function(method) {
  whep:::.build_new_processed_balance(
    .export_overflow_processed(),
    .export_overflow_glob(),
    export_share_overflow = method
  )
}

# Shared like `.negative_supply_quiet()`: only for tests reading values.
.export_overflow_quiet <- function(method) {
  memo_fixture(
    paste0("cbs_export_overflow_", method),
    \() suppressWarnings(.run_export_overflow(method))
  )
}

.npb_value <- function(out, el, yr) {
  out |>
    dplyr::filter(.data$element == el, .data$year == yr) |>
    dplyr::pull(.data$value)
}

test_that(".export_shares_above_one reports every violating key and no other", {
  # The invariant, not three hand-picked rows: a key is reported if and only
  # if its share exceeds one, and the `applied` flag is true if and only if
  # the round has a row that the share will multiply.
  shares <- tibble::tribble(
    ~year, ~item_cbs,       ~export_share,
    1956L, "Soyabean Cake",         443.0,
    1956L, "Cotton lint",             1.5,
    1965L, "Wine",                    0.2,
    1965L, "Hops",                    1.0,
    1960L, "Tobacco",                 NA_real_
  )
  over <- whep:::.export_shares_above_one(
    shares,
    .export_overflow_processed()
  )

  expect_setequal(
    paste(over$year, over$item_cbs),
    c("1956 Soyabean Cake", "1956 Cotton lint")
  )
  expect_true(all(over$export_share > 1))
  expect_true(over$applied[over$item_cbs == "Soyabean Cake"])
  expect_false(over$applied[over$item_cbs == "Cotton lint"])
})

test_that("an export share above one is reported by the pipeline default", {
  # whep#1086, called the way the second processed round calls it, with no
  # export_share_overflow argument at all.
  expect_warning(
    whep:::.build_new_processed_balance(
      .export_overflow_processed(),
      .export_overflow_glob()
    ),
    class = "whep_export_share_overflow"
  )
})

test_that("export_share_overflow = 'report' leaves every value where it was", {
  out <- .export_overflow_quiet("report")

  expect_equal(.npb_value(out, "export", 1956L), 443000)
  expect_equal(.npb_value(out, "domestic_supply", 1956L), -442000)
})

test_that("export_share_overflow = 'drop' books no export on the key", {
  out <- .export_overflow_quiet("drop")

  expect_equal(.npb_value(out, "export", 1956L), 0)
  expect_equal(.npb_value(out, "domestic_supply", 1956L), 1000)
  expect_equal(.npb_value(out, "production", 1956L), 1000)
})

test_that("export_share_overflow = 'drop' leaves a compliant key alone", {
  out <- .export_overflow_quiet("drop")

  expect_equal(.npb_value(out, "export", 1965L), 5000 * 20000 / 110000)
  expect_equal(
    .npb_value(out, "domestic_supply", 1965L),
    5000 - 5000 * 20000 / 110000
  )
})

test_that("export_share_overflow = 'abort' refuses to build", {
  expect_error(
    .run_export_overflow("abort"),
    class = "whep_export_share_overflow"
  )
})

test_that("export_share_overflow rejects an unknown method", {
  expect_error(.run_export_overflow("clamp"), class = "rlang_error")
})

test_that("a share of exactly one is not an overflow", {
  glob <- .export_overflow_glob() |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$year == 1956L & .data$element == "export",
        2000,
        .data$value
      )
    )

  expect_no_warning(
    out <- whep:::.build_new_processed_balance(
      .export_overflow_processed(),
      glob
    )
  )
  expect_equal(.npb_value(out, "domestic_supply", 1956L), 0)
})

test_that("build_commodity_balances validates export_share_overflow", {
  expect_error(
    build_commodity_balances(
      example = TRUE,
      options = cbs_options(export_share_overflow = "clamp")
    ),
    class = "rlang_error"
  )
})

# -- Destiny split missing from the world sheet (whep#1144) -------------------

# `DDGS` is one of the five by-products measured on a real 1950-1965 build:
# the world sheet carries no `food`, `feed` or `other_uses` row for it at all,
# because the round that creates it has not run yet. `Wine` is the compliant
# neighbour, present so the tests can show that the guard touches only the key
# with no split. No share here exceeds 1, so nothing warns.
.no_destiny_glob <- function() {
  tibble::tribble(
    ~year, ~item_cbs, ~element,       ~value,
    1965L, "DDGS",    "production",    50000,
    1965L, "DDGS",    "import",         5000,
    1965L, "DDGS",    "export",         2000,
    1965L, "Wine",    "production",   100000,
    1965L, "Wine",    "import",        10000,
    1965L, "Wine",    "export",        20000,
    1965L, "Wine",    "food",          80000
  )
}

.no_destiny_processed <- function() {
  tibble::tribble(
    ~year, ~area,    ~area_code, ~item_cbs, ~value_final,
    1965L, "Brazil", 21L,        "DDGS",           1000,
    1965L, "France", 68L,        "Wine",           5000
  )
}

.run_no_destiny <- function() {
  whep:::.build_new_processed_balance(
    .no_destiny_processed(),
    .no_destiny_glob()
  )
}

.no_destiny_shared <- function() {
  memo_fixture("cbs_no_destiny", .run_no_destiny)
}

test_that("the new processed balance emits no row without an element", {
  # The invariant, not the five item names: every row this function returns is
  # a balance row, so it names an element and carries a finite value.
  out <- .no_destiny_shared()

  expect_false(any(is.na(out$element)))
  expect_true(all(is.finite(out$value)))
})

test_that("a product with no world destiny split keeps its supply side", {
  out <- .no_destiny_shared() |>
    dplyr::filter(.data$item_cbs == "DDGS")

  expect_setequal(
    out$element,
    c("production", "export", "domestic_supply")
  )
  expect_equal(.npb_value(out, "production", 1965L), 1000)
  expect_equal(.npb_value(out, "export", 1965L), 1000 * 2000 / 55000)
})

test_that("a product with a world destiny split still gets its destinies", {
  out <- .no_destiny_shared() |>
    dplyr::filter(.data$item_cbs == "Wine")

  # The world sheet books the whole of Wine on `food`, so the single destiny
  # row carries the whole domestic supply.
  expect_true("food" %in% out$element)
  expect_equal(
    .npb_value(out, "food", 1965L),
    .npb_value(out, "domestic_supply", 1965L)
  )
})

test_that("the new processed balance returns no share column", {
  expect_false("dest_share" %in% names(.run_no_destiny()))
})

# -- Export share denominator (whep#1143) -------------------------------------

# The second processed round apportions a new country's processed production
# into export and domestic supply by the WORLD export share. The step-4
# snapshot (`proc_result$cbs_glob`) predates the processed production that
# `.cbs_add_processed()` creates at step 5, so for a processed product it is
# world export over world import alone. Here the balance the round actually
# runs on (`cbs_raw5`) carries 1,000 t of Brazilian Soyabean Oil production
# that the snapshot lacks: the snapshot share is 300 / 200 = 1.5, the current
# one 300 / (1,000 + 200) = 0.25. Argentina is the new processor.
.soy_oil_code <- function() {
  whep::items_full |>
    dplyr::filter(.data$item_cbs == "Soyabean Oil") |>
    dplyr::pull(.data$item_cbs_code) |>
    unique()
}

.basis_cbs_raw5 <- function() {
  tibble::tribble(
    ~year, ~area,    ~area_code, ~item_cbs,      ~element,     ~value,
    1965L, "Brazil", 21L,        "Soyabean Oil", "production",   1000,
    1965L, "Brazil", 21L,        "Soyabean Oil", "export",        300,
    1965L, "Brazil", 21L,        "Soyabean Oil", "food",          700,
    1965L, "USA",    231L,       "Soyabean Oil", "import",        200,
    1965L, "USA",    231L,       "Soyabean Oil", "food",          200
  ) |>
    dplyr::mutate(item_cbs_code = .soy_oil_code(), source = "Processed")
}

.basis_proc_result <- function() {
  list(
    cb_processing_glo = NULL,
    cbs_glob = tibble::tribble(
      ~year, ~item_cbs,      ~element, ~value,
      1965L, "Soyabean Oil", "export",    300,
      1965L, "Soyabean Oil", "import",    200,
      1965L, "Soyabean Oil", "food",      900
    ),
    # Step 5: the processed production exists, the step-7 trade does not.
    cbs_glob_processed = tibble::tribble(
      ~year, ~item_cbs,      ~element,     ~value,
      1965L, "Soyabean Oil", "production",   1000,
      1965L, "Soyabean Oil", "export",        300,
      1965L, "Soyabean Oil", "import",        100
    ),
    processed_agg = tibble::tribble(
      ~year, ~area,    ~area_code, ~item_cbs,      ~value,
      1965L, "Brazil", 21L,        "Soyabean Oil",   1000
    ),
    no_data_products = character()
  )
}

.run_basis_round <- function(...) {
  testthat::local_mocked_bindings(
    .processed_raw = function(...) tibble::tibble(),
    .correct_processed = function(...) {
      tibble::tribble(
        ~year, ~area,       ~area_code, ~item_cbs,      ~element,
        1965L, "Argentina", 9L,         "Soyabean Oil", "production"
      ) |>
        dplyr::mutate(
          value_proc = 400,
          scaling_raw = NA_real_,
          source_scaling_raw = NA_character_
        )
    },
    .package = "whep"
  )
  whep:::.cbs_second_processed_round(
    .basis_cbs_raw5(),
    .basis_proc_result(),
    ...
  )
}

.argentina_value <- function(out, el) {
  out |>
    dplyr::filter(.data$area_code == 9L, .data$element == el) |>
    dplyr::pull(.data$value)
}

test_that("the export share divides by the balance the round runs on", {
  # Called the way `.fix_cbs()` calls it by default.
  out <- .run_basis_round()

  expect_equal(.argentina_value(out, "production"), 400)
  expect_equal(.argentina_value(out, "export"), 400 * 300 / 1200)
  expect_equal(.argentina_value(out, "domestic_supply"), 400 * 900 / 1200)
})

test_that("a balanced current sheet yields no export share above one", {
  # The invariant: every area of `cbs_raw5` exports no more than it produces
  # and imports, so neither does the world, and the round can book no
  # negative domestic supply. The snapshot basis breaks it on this fixture.
  expect_no_warning(out <- .run_basis_round())
  ds <- out |> dplyr::filter(.data$element == "domestic_supply")
  expect_true(all(ds$value >= 0))
})

test_that("export_share_basis = 'snapshot' keeps the step-4 world sheet", {
  expect_warning(
    out <- .run_basis_round(export_share_basis = "snapshot"),
    class = "whep_export_share_overflow"
  )
  expect_equal(.argentina_value(out, "export"), 400 * 1.5)
  expect_equal(.argentina_value(out, "domestic_supply"), 400 - 600)
})

test_that("export_share_basis = 'processed' reads the step-5 world sheet", {
  expect_no_warning(
    out <- .run_basis_round(export_share_basis = "processed")
  )
  expect_equal(.argentina_value(out, "export"), 400 * 300 / 1100)
})

test_that("the 'processed' basis refuses a result with no step-5 sheet", {
  pr <- .basis_proc_result()
  pr$cbs_glob_processed <- NULL
  expect_error(
    whep:::.export_share_world(.basis_cbs_raw5(), pr, "processed"),
    "step-5 world sheet"
  )
})

test_that("every export share basis emits the same production", {
  # The basis moves the export / domestic supply split, never the tonnage
  # being split.
  prod <- c("current", "processed", "snapshot") |>
    purrr::map_dbl(\(b) {
      suppressWarnings(.run_basis_round(export_share_basis = b)) |>
        .argentina_value("production")
    })
  expect_equal(prod, rep(400, 3))
})

test_that("export_share_basis rejects an unknown basis", {
  expect_error(
    .run_basis_round(export_share_basis = "world"),
    class = "rlang_error"
  )
})

test_that("build_commodity_balances validates export_share_basis", {
  expect_error(
    build_commodity_balances(
      example = TRUE,
      options = cbs_options(export_share_basis = "world")
    ),
    class = "rlang_error"
  )
})

# -- reporter-level bound on the historical trade screen -----------------------

# Issue whep#1117. The world bound above only catches a flow larger than every
# world flow FAOSTAT has ever recorded, which most of the ten-fold USA block is
# not: USA raw sugar imports (item 162) sit at 35-43 Mt over 1955-1959 against
# 4.7 Mt at 1960 and 3.7 Mt at 1961, while world raw sugar imports are larger
# still, so today nothing reports them. The reporter bound is the largest flow
# FAOSTAT records for the SAME reporter, item and element.
.hist_scale_reporter_reference <- function() {
  tibble::tribble(
    ~iso3c, ~item_code_trade, ~element, ~reporter_max,
    "USA",  162L,             "import", 4e6,
    "ESP",  15L,              "export", 2e7
  ) |>
    data.table::as.data.table()
}

.hist_scale_tenfold_raw <- function() {
  tibble::tribble(
    ~year, ~iso3c, ~item_code_trade, ~element, ~value,
    1958L, "USA",  162L,             "import", 43213e3,
    1960L, "USA",  162L,             "import", 4707e3,
    1951L, "ESP",  15L,              "export", 10e3
  ) |>
    data.table::as.data.table()
}

.hist_scale_world_only <- function() {
  tibble::tribble(
    ~item_code_trade, ~element, ~world_max,
    162L,             "import", 6e10,
    15L,              "export", 2e8
  ) |>
    data.table::as.data.table()
}

test_that(".screen_hist_trade_scale reports the reporter-level exceedance", {
  expect_warning(
    kept <- whep:::.screen_hist_trade_scale(
      .hist_scale_tenfold_raw(),
      .hist_scale_world_only(),
      method = "report",
      reporter_reference = .hist_scale_reporter_reference()
    ),
    "larger than any flow FAOSTAT records for the same reporter"
  )

  # Reported, never removed: the class provably holds genuine pre-modern
  # history alongside the ten-fold rows (whep#1117).
  expect_equal(nrow(kept), 3L)
  expect_equal(sum(kept$value), 43213e3 + 4707e3 + 10e3)
  expect_false("reporter_max" %in% names(kept))
})

test_that("the reporter bound never drops or aborts on its own", {
  expect_warning(
    kept <- whep:::.screen_hist_trade_scale(
      .hist_scale_tenfold_raw(),
      .hist_scale_world_only(),
      method = "drop",
      reporter_reference = .hist_scale_reporter_reference()
    ),
    "larger than any flow FAOSTAT records for the same reporter"
  )
  expect_equal(nrow(kept), 3L)

  expect_warning(
    whep:::.screen_hist_trade_scale(
      .hist_scale_tenfold_raw(),
      .hist_scale_world_only(),
      method = "abort",
      reporter_reference = .hist_scale_reporter_reference()
    ),
    "larger than any flow FAOSTAT records for the same reporter"
  )
})

test_that("the reporter bound is silent without a reporter reference", {
  expect_no_warning(
    kept <- whep:::.screen_hist_trade_scale(
      .hist_scale_tenfold_raw(),
      .hist_scale_world_only(),
      method = "report"
    )
  )
  expect_equal(nrow(kept), 3L)
})

test_that(".hist_trade_reporter_reference keys the bound on the reporter", {
  fao_trade <- tibble::tribble(
    ~year, ~area_code, ~item_code_trade, ~element, ~unit, ~value,
    1961L, 231L,       162L,             "import", "t",   3678e3,
    1970L, 231L,       162L,             "import", "t",   4e6,
    1961L, 68L,        162L,             "import", "t",   9e9,
    1961L, 231L,       1057L,            "import", "An",  5e6
  ) |>
    data.table::as.data.table()

  ref <- whep:::.hist_trade_reporter_reference(fao_trade)
  usa <- ref[ref$iso3c == "USA" & ref$item_code_trade == 162L, ]

  expect_equal(usa$reporter_max, 4e6)
  # France's much larger flow must not bound the USA row.
  expect_true("FRA" %in% ref$iso3c)
  # Head counts are not mass and cannot bound a tonnage (whep#865).
  expect_false(1057L %in% ref$item_code_trade)
})

test_that(".hist_trade_reporter_reference is empty without FAOSTAT trade", {
  ref <- whep:::.hist_trade_reporter_reference(NULL)

  expect_equal(nrow(ref), 0L)
  expect_true(all(
    c("iso3c", "item_code_trade", "element", "reporter_max") %in% names(ref)
  ))
})

# -- The pre-1962 seed back-cast (whep#699) ------------------------------------

# One crop, two pre-1962 years, in one area. 1950 reports seed; 1951 does not,
# so it is the year the back-cast has to fill. The harvested area is the same
# area code under a DIFFERENT display label, which is the whep#699 shape:
# `.cbs_area_labels()` names a code by source rank and first year while
# `add_area_name()` names it from its latest polity, so the two sides of the
# join disagree on the label for one code.
.seed_backcast_frame <- function() {
  tibble::tribble(
    ~year, ~area,            ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~value,
    1950L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "production", 100,
    1950L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "import",     0,
    1950L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "export",     0,
    1950L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "seed",       10,
    1951L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "production", 200,
    1951L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "import",     0,
    1951L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "export",     0,
    1952L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "production", 300,
    1952L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "import",     0,
    1952L, "Czechoslovakia", 51L,        "Wheat",   2511L,          "export",     0
  )
}

.seed_backcast_area <- function() {
  tibble::tribble(
    ~year, ~area,     ~area_code, ~item_cbs, ~item_cbs_code, ~area_ha,
    1950L, "Czechia", 51L,        "Wheat",   2511L,          50,
    1951L, "Czechia", 51L,        "Wheat",   2511L,          80,
    1952L, "Czechia", 51L,        "Wheat",   2511L,          100
  )
}

.run_seed_backcast <- function(...) {
  a <- .share_overflow_args()
  whep:::.fill_historical_destinies(
    .seed_backcast_frame(),
    .seed_backcast_area(),
    a$gdp_pop,
    a$land_wide,
    whep::items_full,
    ...
  )
}

.seed_at <- function(result, yr) {
  result |>
    dplyr::filter(.data$year == yr, .data$element == "seed") |>
    dplyr::pull(.data$value)
}

test_that("the seed back-cast joins its harvested area on the code", {
  # whep#699: the join carried `area` as well as `area_code`, and the two
  # sides label one code by different rules, so the harvested area never
  # arrived and the rate the fill exists to derive was never defined.
  result <- .run_seed_backcast()

  expect_equal(.seed_at(result, 1950L), 10)
  expect_gt(.seed_at(result, 1951L), 0)
})

test_that("the seed back-cast spends its rate on the basis it came from", {
  # `seed_rate` is t/ha under the default, so it is spent on hectares. The
  # shipped expression multiplied it by production instead, which is t x t/ha.
  # 10 t / 50 ha = 0.2 t/ha, carried to 1951 and spent on 80 ha = 16 t --
  # not the 200 t x 0.2 t/ha = 40 that the unit error produced.
  result <- .run_seed_backcast(seed_backcast = "area_rate")

  expect_equal(.seed_at(result, 1951L), 16)
})

test_that("production_share reads the same fill as a seed-to-output ratio", {
  # 10 t / 100 t = 0.1 t/t, spent on the 200 t of 1951 production = 20 t.
  result <- .run_seed_backcast(seed_backcast = "production_share")

  expect_equal(.seed_at(result, 1951L), 20)
})

test_that("the harvested-area table is keyed on the code, not the label", {
  # `.primary_to_cbs_area()` used to aggregate on `area` too, so a code
  # carrying two labels would reach the seed join as two rows for one
  # `(year, area_code, item_cbs_code)` and duplicate the CBS row it matched.
  result <- whep:::.primary_to_cbs_area(.make_flagged_primary_all("A"))

  expect_false("area" %in% names(result))
  expect_equal(nrow(result), 1L)
  expect_equal(result$area_ha, 1e6)
})

test_that("build_commodity_balances validates seed_backcast", {
  expect_error(
    build_commodity_balances(
      example = TRUE,
      options = cbs_options(seed_backcast = "production")
    ),
    class = "rlang_error"
  )
})

test_that("the seed back-cast names its method and its blocked rows", {
  expect_message(
    .run_seed_backcast(),
    class = "whep_seed_backcast"
  )
  # 1951 and 1952 are both filled, and the count has to read as a plural:
  # every `{}` substitution resets cli's pluralisation quantity, so a
  # `{cli::qty()}` placed before the count instead of before the marker
  # silently prints "2 row".
  expect_message(.run_seed_backcast(), "2 rows")
  # The rate is recovered from 1950, but the harvested area stops there, so
  # 1951 books no seed at all. That is an absent input becoming a zero, and
  # it is reported rather than left to be inferred from a missing row.
  no_area_1951 <- function() {
    a <- .share_overflow_args()
    whep:::.fill_historical_destinies(
      .seed_backcast_frame(),
      dplyr::filter(.seed_backcast_area(), .data$year == 1950L),
      a$gdp_pop,
      a$land_wide,
      whep::items_full
    )
  }

  expect_message(no_area_1951(), "booked as zero")
  expect_equal(.seed_at(suppressMessages(no_area_1951()), 1951L), 0)
})

test_that("cbs_options returns a validated options object and rejects raw lists", {
  opts <- whep::cbs_options()
  expect_s3_class(opts, "whep_cbs_options")
  expect_length(opts, 21L)
  expect_equal(opts$trade_recovery, "byproduct_residual")
  expect_equal(opts$method_cbs_account, "source")
  expect_equal(opts$method_balance, "legacy")
  expect_equal(opts$backcast_method, "legacy")
  expect_equal(opts$combine_mode, "priority")
  expect_false(opts$reconcile_mirror)
  expect_false(opts$include_uncertainty)

  expect_error(
    whep::build_commodity_balances(example = TRUE, options = list()),
    class = "whep_cbs_invalid_options"
  )
  expect_error(
    whep::cbs_options(method_balance = "unknown"),
    class = "rlang_error"
  )
  expect_error(
    whep::cbs_options(backcast_method = "kalman"),
    class = "rlang_error"
  )
  expect_error(
    whep::cbs_options(combine_mode = "average"),
    class = "rlang_error"
  )
  expect_error(
    whep::cbs_options(reconcile_mirror = "yes"),
    "reconcile_mirror"
  )
  expect_error(
    whep::cbs_options(reconcile_mirror = NA),
    "reconcile_mirror"
  )
  expect_error(
    whep::cbs_options(include_uncertainty = 1),
    "include_uncertainty"
  )
})

test_that(".resolve_hist_trade_polities and .hist_trade_reporter_reference work under un-fold (#680)", {
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")

  resolved <- suppressWarnings(whep:::.resolve_hist_trade_polities(
    data.table::data.table(
      iso3c = c("SDN", "SDN", "SSD"),
      year = c(2011L, 2012L, 2012L),
      value = c(10, 20, 5)
    )
  ))
  resolved <- resolved[order(resolved$year, resolved$iso3c), ]
  expect_equal(resolved$area_code, c(206L, 276L, 277L))
  expect_equal(
    resolved$polity_code,
    c("SUD-1956-2011", "SDN-2011-2025", "SSD-2011-2025")
  )

  fao_trade <- data.table::data.table(
    year = c(2011L, 2012L, 2012L),
    area_code = c(206L, 276L, 277L),
    item_code_trade = c(162L, 162L, 162L),
    element = c("import", "import", "import"),
    unit = c("t", "t", "t"),
    value = c(100, 150, 40)
  )
  ref <- suppressWarnings(whep:::.hist_trade_reporter_reference(fao_trade))
  expect_equal(ref$reporter_max[ref$iso3c == "SDN"], 150)
  expect_equal(ref$reporter_max[ref$iso3c == "SSD"], 40)
})

test_that(".hist_trade_reporter_reference handles folded many-to-many bridge keys", {
  # When a bridge maps one area_code to two ISO3 codes (e.g. a folded bucket
  # 206 -> SDN + SSD) and that bucket carries more rows than the bridge itself,
  # merge() must allow the intentional 1-to-2 expansion instead of throwing a
  # cartesian error.
  testthat::local_mocked_bindings(
    .iso3_year_area_bridge = function(...) {
      tibble::tibble(
        iso3c = c("SDN", "SSD"),
        year = c(2010L, 2010L),
        area_code = c(206L, 206L)
      )
    },
    .package = "whep"
  )
  n_items <- 400L
  fao_trade <- data.table::data.table(
    year = rep(2010L, n_items),
    area_code = rep(206L, n_items),
    item_code_trade = seq_len(n_items),
    element = rep("import", n_items),
    unit = rep("t", n_items),
    value = as.numeric(seq_len(n_items))
  )
  ref <- whep:::.hist_trade_reporter_reference(fao_trade)
  expect_equal(nrow(ref), 2L * n_items)
  expect_setequal(unique(ref$iso3c), c("SDN", "SSD"))
  expect_equal(
    ref[iso3c == "SDN"][order(item_code_trade)]$reporter_max,
    as.numeric(seq_len(n_items))
  )
  expect_equal(
    ref[iso3c == "SSD"][order(item_code_trade)]$reporter_max,
    as.numeric(seq_len(n_items))
  )
})

test_that(".cbs_final_balance Stone-Byron preserves official exports and closes balance", {
  cbs_raw7 <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "production",      1000,   "FAOSTAT_prod",    "A",
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "import",          200,    "FAOSTAT_trade",   "A",
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "export",          300,    "FAOSTAT_trade",   "A",
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "food",            800,    "FAOSTAT_FBS_New", "I",
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "other_uses",      250,    "FAOSTAT_FBS_New", "I",
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "domestic_supply", 1050,   "FAOSTAT_FBS_New", "I",
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "stock_variation", 0,      "FAOSTAT_FBS_New", "I"
  )

  leg <- whep:::.cbs_final_balance(
    cbs_raw7,
    years = 2012L,
    method_balance = "legacy"
  )
  sbd <- whep:::.cbs_final_balance(
    cbs_raw7,
    years = 2012L,
    method_balance = "stone_byron_discrepancy"
  )
  sbe <- whep:::.cbs_final_balance(
    cbs_raw7,
    years = 2012L,
    method_balance = "stone_byron_exact"
  )

  # Legacy cuts official "A" export from 300 down to 150 to absorb the 150 t gap.
  leg_exp <- leg$value[leg$element == "export"]
  sbd_exp <- sbd$value[sbd$element == "export"]
  sbe_exp <- sbe$value[sbe$element == "export"]
  expect_equal(leg_exp, 150)
  expect_gt(sbd_exp, 290)
  expect_gt(sbe_exp, 290)
  expect_lt(abs(sbd_exp - 300), abs(leg_exp - 300))

  # Stone-Byron never fabricates absent elements (seed, processing_primary).
  expect_false(any(c("seed", "processing_primary", "feed") %in% sbd$element))
  expect_false(any(c("seed", "processing_primary", "feed") %in% sbe$element))

  # Both Stone-Byron closures record method_balance and satisfy accounting balance.
  expect_true(all(sbd$method_balance == "stone_byron_discrepancy"))
  expect_true(all(sbe$method_balance == "stone_byron_exact"))
  expect_true("balance_discrepancy" %in% sbd$element)
  expect_false(is.na(sbd$value[sbd$element == "balance_discrepancy"]))

  bal_sbd <- whep:::.pivot_cbs_wide(sbd) |>
    whep:::.ensure_wide_cbs_destinies() |>
    whep::check_supply_use_balance()
  bal_sbe <- whep:::.pivot_cbs_wide(sbe) |>
    whep:::.ensure_wide_cbs_destinies() |>
    whep::check_supply_use_balance()
  expect_true(all(bal_sbd$accounting_balanced))
  expect_true(all(bal_sbe$accounting_balanced))
  expect_true(all(bal_sbe$balanced))
  expect_equal(bal_sbe$balance_discrepancy, 0, tolerance = 1e-9)
})

test_that(".cbs_reconcile_stone_byron handles empty input, default destiny, and infeasibility", {
  empty_in <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value = numeric(),
    source = character(),
    fao_flag = character()
  )
  empty_out <- whep:::.cbs_reconcile_stone_byron(
    empty_in,
    method_balance = "stone_byron_discrepancy"
  )
  expect_equal(nrow(empty_out), 0L)
  expect_true("method_balance" %in% names(empty_out))
  expect_equal(attr(empty_out, "balance_reconciliation")$n_rows, 0L)

  # A supply-only row for an item with default_destiny seeds that destiny
  # rather than zeroing production.
  food_code <- as.integer(
    whep::items_full$item_cbs_code[
      which(whep::items_full$default_destiny == "Food")[[1L]]
    ]
  )
  sup_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value, ~source,        ~fao_flag,
    2012L, "ESP-1800-2025", food_code,      "production", 500,    "FAOSTAT_prod", "A"
  )
  seeded <- whep:::.cbs_reconcile_stone_byron(
    sup_only,
    method_balance = "stone_byron_exact"
  )
  expect_equal(
    seeded$value[seeded$element == "production"],
    500,
    tolerance = 1e-6
  )
  expect_equal(seeded$value[seeded$element == "food"], 500, tolerance = 1e-6)
  expect_equal(
    seeded$source[seeded$element == "food"],
    "WHEP_default_destiny"
  )

  # An impossible exact closure (only use > 0 and positive RHS residual) warns loudly.
  infeas <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,    ~value, ~source,           ~fao_flag,
    2012L, "ESP-1800-2025", 2511L,          "food",      100,    "FAOSTAT_FBS_New", "I",
    2012L, "ESP-1800-2025", 2511L,          "residuals", 50,     "FAOSTAT_FBS_New", "I"
  )
  expect_warning(
    whep:::.cbs_reconcile_stone_byron(
      infeas,
      method_balance = "stone_byron_exact"
    ),
    class = "whep_cbs_reconcile_infeasible"
  )
})

test_that("build_commodity_balances wires Stone-Byron and include_uncertainty on .fixed_data", {
  fixed <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    2012L, "Spain", 203L,       "Wheat",   2511L,          "production",      1000,   "FAOSTAT_prod",    "A",
    2012L, "Spain", 203L,       "Wheat",   2511L,          "import",          100,    "FAOSTAT_trade",   "A",
    2012L, "Spain", 203L,       "Wheat",   2511L,          "export",          200,    "FAOSTAT_trade",   "A",
    2012L, "Spain", 203L,       "Wheat",   2511L,          "food",            750,    "FAOSTAT_FBS_New", "I",
    2012L, "Spain", 203L,       "Wheat",   2511L,          "domestic_supply", 750,    "FAOSTAT_FBS_New", "I",
    2012L, "Spain", 203L,       "Wheat",   2511L,          "stock_variation", 150,    "FAOSTAT_FBS_New", "I"
  )
  attr(fixed, "source_accounts") <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~element,    ~value, ~source,           ~fao_flag,
    2012L, "ESP-1800-2025",        2511L,          "losses",    40,     "FAOSTAT_FBS_New", "I",
    2012L, "ESP-1800-2025",        2511L,          "residuals", -10,    "FAOSTAT_FBS_New", "I"
  )

  leg <- whep::build_commodity_balances(.fixed_data = fixed)
  expect_false("method_balance" %in% names(leg))
  expect_false("value_sd_log" %in% names(leg))

  sbd <- whep::build_commodity_balances(
    .fixed_data = fixed,
    options = whep::cbs_options(
      method_balance = "stone_byron_discrepancy",
      include_uncertainty = TRUE
    )
  )
  sbe <- whep::build_commodity_balances(
    .fixed_data = fixed,
    options = whep::cbs_options(method_balance = "stone_byron_exact")
  )

  # Unobserved stock stays NA (never invented) while accounting closes cleanly.
  unobs_sbd <- sbd$element == "stock_variation"
  expect_true(all(is.na(sbd$value[unobs_sbd])))
  expect_equal(sbd$source[unobs_sbd], "unobserved_stock")
  expect_true(all(is.na(sbe$value[sbe$element == "stock_variation"])))

  bal_sbd <- whep:::.pivot_cbs_wide(sbd) |>
    whep:::.ensure_wide_cbs_destinies() |>
    whep::check_supply_use_balance()
  bal_sbe <- whep:::.pivot_cbs_wide(sbe) |>
    whep:::.ensure_wide_cbs_destinies() |>
    whep::check_supply_use_balance()
  expect_true(all(bal_sbd$accounting_balanced))
  expect_true(all(bal_sbe$accounting_balanced))
  expect_equal(bal_sbe$balance_discrepancy, 0, tolerance = 1e-8)

  # Uncertainty columns obey Policy 8 contracts.
  expect_true(all(
    c("imputation_status", "value_sd_log", "value_lower", "value_upper") %in%
      names(sbd)
  ))
  pos <- is.finite(sbd$value) &
    sbd$value > 0 &
    !sbd$element %in% c("residuals", "balance_discrepancy")
  expect_true(all(sbd$value_lower[pos] <= sbd$value[pos]))
  expect_true(all(sbd$value[pos] <= sbd$value_upper[pos]))
  expect_equal(sbd$imputation_status[unobs_sbd], "missing")
  expect_true(is.na(sbd$value_sd_log[unobs_sbd]))

  # Non-.fixed_data options still warn when .fixed_data is supplied.
  expect_warning(
    whep::build_commodity_balances(
      .fixed_data = fixed,
      options = whep::cbs_options(combine_mode = "precision")
    ),
    "combine_mode"
  )
  expect_warning(
    whep::build_commodity_balances(
      .fixed_data = fixed,
      options = whep::cbs_options(backcast_method = "ssm_proxy")
    ),
    "backcast_method"
  )
  expect_warning(
    whep::build_commodity_balances(
      .fixed_data = fixed,
      options = whep::cbs_options(reconcile_mirror = TRUE)
    ),
    "reconcile_mirror"
  )
})

test_that("build_commodity_balances wires combine_mode, backcast_method, and reconcile_mirror", {
  seen <- new.env(parent = emptyenv())
  seen$combine_mode <- NULL
  seen$backcast_method <- NULL
  seen$hist_unc <- NULL
  seen$bilat_called <- FALSE

  raw_tbl <- tibble::tribble(
    ~year, ~area,   ~area_code, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    2012L, "Spain", 203L,       "ESP-1800-2025", "Wheat",   2511L,          "production",      1000,   "FAOSTAT_prod",    "A",
    2012L, "Spain", 203L,       "ESP-1800-2025", "Wheat",   2511L,          "food",            850,    "FAOSTAT_FBS_New", "I",
    2012L, "Spain", 203L,       "ESP-1800-2025", "Wheat",   2511L,          "domestic_supply", 850,    "FAOSTAT_FBS_New", "I"
  )
  bilat_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~element, ~unit,    ~value, ~fao_flag,
    2012L, "ESP-1800-2025", "FRA-1919-2025",      2511L,          "export", "tonnes", 100,    "A",
    2012L, "FRA-1919-2025", "ESP-1800-2025",      2511L,          "import", "tonnes", 120,    "E"
  )

  testthat::local_mocked_bindings(
    .cbs_read_inputs = function(...) {
      list(
        fbs_new = tibble::tibble(),
        fbs_old = tibble::tibble(),
        cbs_crops = tibble::tibble(),
        cbs_animals = tibble::tibble(),
        cbs_new = tibble::tibble(),
        fao_trade = tibble::tibble(
          year = integer(),
          area_code = integer(),
          item_code_trade = integer(),
          element = character(),
          unit = character(),
          value = numeric()
        ),
        fishstat_trade = NULL,
        trade_hist = NULL,
        residue_feed_kgdm = NULL
      )
    },
    .cbs_combine_sources = function(
      inputs,
      combine_mode = "priority",
      include_uncertainty = FALSE,
      ...
    ) {
      seen$combine_mode <- combine_mode
      out <- raw_tbl
      if (identical(combine_mode, "precision")) {
        out$method_consolidation <- "precision"
        out$conflict_flag <- out$element == "food"
        out$value_sd_log <- ifelse(out$element == "production", 0.03, 0.18)
      }
      attr(out, "source_accounts") <- tibble::tibble(
        year = 2012L,
        polity_code = "ESP-1800-2025",
        reporting_polity_code = "ESP-1800-2025",
        item_cbs_code = 2511L,
        element = "stock_variation",
        source = "FAOSTAT_FBS_New",
        value = 0,
        fao_flag = "A"
      )
      out
    },
    .cbs_extend_historical = function(
      cbs_raw0,
      inputs,
      years,
      backcast_method = "legacy",
      include_uncertainty = FALSE,
      ...
    ) {
      seen$backcast_method <- backcast_method
      seen$hist_unc <- include_uncertainty
      out <- cbs_raw0
      if (isTRUE(include_uncertainty)) {
        out$imputation_status <- "observed"
        out$value_sd_log <- 0.15
        out$value_lower <- out$value * 0.8
        out$value_upper <- out$value * 1.2
      }
      out
    },
    .cbs_read_bilateral_trade = function(years, silk_basis) {
      seen$bilat_called <- TRUE
      bilat_tbl
    },
    .cbs_all_trade = function(...) tibble::tibble(),
    .package = "whep"
  )

  res <- suppressMessages(whep::build_commodity_balances(
    primary_all = tibble::tibble(),
    start_year = 2012L,
    end_year = 2012L,
    options = whep::cbs_options(
      combine_mode = "precision",
      backcast_method = "ssm_proxy",
      reconcile_mirror = TRUE,
      method_balance = "stone_byron_discrepancy",
      include_uncertainty = TRUE
    )
  ))

  expect_identical(seen$combine_mode, "precision")
  expect_identical(seen$backcast_method, "ssm_proxy")
  expect_true(seen$hist_unc)
  expect_true(seen$bilat_called)

  expect_true(all(res$method_consolidation == "precision"))
  expect_true(all(res$method_balance == "stone_byron_discrepancy"))
  expect_true(res$conflict_flag[
    res$reporting_polity_code == "ESP-1800-2025" & res$element == "food"
  ])
  # Precision-pooled value_sd_log (0.18 on food) survived .cbs_extend_historical()
  # overwriting post-1960 rows with 0.15.
  expect_equal(
    res$value_sd_log[
      res$reporting_polity_code == "ESP-1800-2025" & res$element == "food"
    ],
    0.18
  )
  expect_s3_class(attr(res, "trade_mirror_summary"), "tbl_df")
  expect_gt(nrow(attr(res, "trade_mirror_summary")), 0L)
  expect_true(
    "export" %in%
      res$element[
        res$reporting_polity_code == "ESP-1800-2025"
      ]
  )

  bal <- whep:::.pivot_cbs_wide(res) |>
    whep:::.ensure_wide_cbs_destinies() |>
    whep::check_supply_use_balance()
  expect_true(all(bal$accounting_balanced))
})

test_that(".fix_cbs aborts on direct reconcile_mirror = TRUE with unilateral trade", {
  df <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "production",      1000,   "FAOSTAT_prod",    "A",
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "food",            900,    "FAOSTAT_FBS_New", "I",
    2012L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "domestic_supply", 900,    "FAOSTAT_FBS_New", "I"
  )
  attr(df, ".years") <- 2012L
  attr(df, ".fao_trade") <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,
    2012L, "ESP-1800-2025", 2511L,          "export", 100,    "FAOSTAT_trade"
  )
  expect_error(
    suppressMessages(whep:::.fix_cbs(df, reconcile_mirror = TRUE)),
    "partner_polity_code"
  )
})

test_that(".cbs_reconcile_stone_byron applies unc_lookup across polity_code and reporting_polity_code", {
  # build_commodity_balances() passes reporting_polity_code after
  # .format_cbs_output(), whereas .cbs_park_unc_lookup() keys unc_lookup on
  # polity_code. Stone-Byron must match across those two column names rather
  # than silently dropping propagated value_sd_log priors.
  df_rep <- tibble::tribble(
    ~year, ~polity_code,    ~reporting_polity_code, ~item_cbs_code, ~element,     ~value, ~source,           ~fao_flag,
    2012L, "ESP-1800-2025", "ESP-1800-2025",          2511L,          "production", 1000,   "FAOSTAT_prod",    "A",
    2012L, "ESP-1800-2025", "ESP-1800-2025",          2511L,          "food",        900,   "FAOSTAT_FBS_New", "I"
  )
  unc_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value_sd_log,
    2012L, "ESP-1800-2025", 2511L,          "production", 0.80,
    2012L, "ESP-1800-2025", 2511L,          "food",       0.001
  )

  no_unc <- whep:::.cbs_reconcile_stone_byron(
    df_rep,
    method_balance = "stone_byron_exact",
    unc_lookup = NULL
  )
  with_unc <- whep:::.cbs_reconcile_stone_byron(
    df_rep,
    method_balance = "stone_byron_exact",
    unc_lookup = unc_pol
  )

  # Without unc_lookup, official "A" production dominates and food rises near 998.
  expect_gt(no_unc$value[no_unc$element == "food"], 990)
  # With tight food SD (0.001) and loose production SD (0.80), production absorbs
  # the imbalance and drops to ~900 while food stays anchored at ~900.
  expect_lt(with_unc$value[with_unc$element == "production"], 905)
  expect_lt(with_unc$value[with_unc$element == "food"], 905)

  # Reverse direction: df keyed on polity_code, unc_lookup on reporting_polity_code.
  df_pol <- dplyr::select(df_rep, -"reporting_polity_code")
  unc_rep <- dplyr::rename(unc_pol, reporting_polity_code = "polity_code")
  rev_unc <- whep:::.cbs_reconcile_stone_byron(
    df_pol,
    method_balance = "stone_byron_exact",
    unc_lookup = unc_rep
  )
  expect_equal(
    rev_unc$value[rev_unc$element == "production"],
    with_unc$value[with_unc$element == "production"],
    tolerance = 1e-8
  )
})

test_that(".cbs_reconcile_stone_byron accounts for stock_variation and avoids duplicating zero destinies", {
  food_code <- as.integer(
    whep::items_full$item_cbs_code[
      which(whep::items_full$default_destiny == "Food")[[1L]]
    ]
  )

  # 1. Production fully booked as stock addition is already balanced: must NOT
  # fabricate a default destiny row or move official production/stock values.
  stock_add <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    2012L, "ESP-1800-2025", food_code,      "production",      500,    "FAOSTAT_prod",    "A",
    2012L, "ESP-1800-2025", food_code,      "stock_variation", 500,    "FAOSTAT_FBS_New", "A"
  )
  r_add <- whep:::.cbs_reconcile_stone_byron(
    stock_add,
    method_balance = "stone_byron_discrepancy"
  )
  expect_false("food" %in% r_add$element)
  expect_equal(
    r_add$value[r_add$element == "production"],
    500,
    tolerance = 1e-8
  )
  expect_equal(
    r_add$value[r_add$element == "stock_variation"],
    500,
    tolerance = 1e-8
  )
  expect_equal(
    r_add$value[r_add$element == "balance_discrepancy"],
    0,
    tolerance = 1e-8
  )

  # 1b. Production fully explained by a source residual is also balanced: must
  # not fabricate a default destiny row.
  res_bal <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value, ~source,           ~fao_flag,
    2012L, "ESP-1800-2025", food_code,      "production", 500,    "FAOSTAT_prod",    "A",
    2012L, "ESP-1800-2025", food_code,      "residuals",  500,    "FAOSTAT_FBS_New", "I"
  )
  r_res <- whep:::.cbs_reconcile_stone_byron(
    res_bal,
    method_balance = "stone_byron_discrepancy"
  )
  expect_false("food" %in% r_res$element)
  expect_equal(
    r_res$value[r_res$element == "production"],
    500,
    tolerance = 1e-8
  )
  expect_equal(
    r_res$value[r_res$element == "balance_discrepancy"],
    0,
    tolerance = 1e-8
  )

  # 2. Pure stock withdrawal supplies domestic use: seed default destiny at 300.
  stock_draw <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    2012L, "ESP-1800-2025", food_code,      "production",      0,      "FAOSTAT_prod",    "A",
    2012L, "ESP-1800-2025", food_code,      "stock_variation", -300,   "FAOSTAT_FBS_New", "A"
  )
  r_draw <- whep:::.cbs_reconcile_stone_byron(
    stock_draw,
    method_balance = "stone_byron_exact"
  )
  expect_equal(r_draw$value[r_draw$element == "food"], 300, tolerance = 1e-6)
  expect_equal(
    r_draw$source[r_draw$element == "food"],
    "WHEP_default_destiny"
  )

  # 3. Existing explicit zero row for the item's default destiny must never be
  # duplicated (which crashes .pivot_cbs_wide()) or overwritten with fabricated
  # provenance.
  zero_food <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value, ~source,           ~fao_flag,
    2012L, "ESP-1800-2025", food_code,      "production", 500,    "FAOSTAT_prod",    "A",
    2012L, "ESP-1800-2025", food_code,      "food",       0,      "FAOSTAT_FBS_New", "I"
  )
  for (mb in c("stone_byron_discrepancy", "stone_byron_exact")) {
    r_zero <- whep:::.cbs_reconcile_stone_byron(zero_food, method_balance = mb)
    expect_equal(
      anyDuplicated(r_zero[, c(
        "year",
        "polity_code",
        "item_cbs_code",
        "element"
      )]),
      0L
    )
    expect_no_error(wide_z <- whep:::.pivot_cbs_wide(r_zero))
    bal_z <- wide_z |>
      whep:::.ensure_wide_cbs_destinies() |>
      whep::check_supply_use_balance()
    expect_true(all(bal_z$accounting_balanced))
  }
})

test_that("build_commodity_balances wires backcast_method and Stone-Byron end-to-end with Policy 8 invariance", {
  empty_src <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    unit = character(),
    value = numeric(),
    fao_flag = character()
  )
  fbs_old <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,           ~item_cbs_code, ~element,          ~unit,    ~value, ~fao_flag,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "production",      "tonnes", 4000,   "A",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "import",          "tonnes",  200,   "A",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "export",          "tonnes",  100,   "A",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "stock_variation", "tonnes",  -50,   "E",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "food",            "tonnes", 3000,   "I",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "feed",            "tonnes",  800,   "I",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "seed",            "tonnes",  200,   "I",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "losses",          "tonnes",  100,   "I",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "domestic_supply", "tonnes", 4100,   "I",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "production",      "tonnes", 4200,   "A",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "import",          "tonnes",  150,   "A",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "export",          "tonnes",  120,   "A",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "food",            "tonnes", 3050,   "I",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "feed",            "tonnes",  850,   "I",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "seed",            "tonnes",  210,   "I",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "losses",          "tonnes",  120,   "I",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "domestic_supply", "tonnes", 4230,   "I",
    1961L, "FRA-1919-2025", "Wheat and products", 2511L,         "production",      "tonnes", 9000,   "A",
    1961L, "FRA-1919-2025", "Wheat and products", 2511L,         "export",          "tonnes", 1000,   "A",
    1961L, "FRA-1919-2025", "Wheat and products", 2511L,         "food",            "tonnes", 5000,   "I",
    1961L, "FRA-1919-2025", "Wheat and products", 2511L,         "feed",            "tonnes", 2500,   "I",
    1961L, "FRA-1919-2025", "Wheat and products", 2511L,         "seed",            "tonnes",  500,   "I",
    1961L, "FRA-1919-2025", "Wheat and products", 2511L,         "domestic_supply", "tonnes", 8000,   "I",
    1962L, "FRA-1919-2025", "Wheat and products", 2511L,         "production",      "tonnes", 9500,   "A",
    1962L, "FRA-1919-2025", "Wheat and products", 2511L,         "export",          "tonnes", 1200,   "A",
    1962L, "FRA-1919-2025", "Wheat and products", 2511L,         "food",            "tonnes", 5200,   "I",
    1962L, "FRA-1919-2025", "Wheat and products", 2511L,         "feed",            "tonnes", 2600,   "I",
    1962L, "FRA-1919-2025", "Wheat and products", 2511L,         "seed",            "tonnes",  500,   "I",
    1962L, "FRA-1919-2025", "Wheat and products", 2511L,         "domestic_supply", "tonnes", 8300,   "I"
  )
  primary_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,           ~item_cbs_code, ~element,     ~unit,    ~value, ~fao_flag,
    1958L, "ESP-1800-2025", "Wheat and products", 2511L,         "production", "tonnes", 3700,   "A",
    1959L, "ESP-1800-2025", "Wheat and products", 2511L,         "production", "tonnes", 3800,   "A",
    1960L, "ESP-1800-2025", "Wheat and products", 2511L,         "production", "tonnes", 3900,   "A",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "production", "tonnes", 4000,   "A",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "production", "tonnes", 4200,   "A",
    1958L, "FRA-1919-2025", "Wheat and products", 2511L,         "production", "tonnes", 8200,   "A",
    1959L, "FRA-1919-2025", "Wheat and products", 2511L,         "production", "tonnes", 8500,   "A",
    1960L, "FRA-1919-2025", "Wheat and products", 2511L,         "production", "tonnes", 8700,   "A",
    1961L, "FRA-1919-2025", "Wheat and products", 2511L,         "production", "tonnes", 9000,   "A",
    1962L, "FRA-1919-2025", "Wheat and products", 2511L,         "production", "tonnes", 9500,   "A"
  )
  fake_inputs <- list(
    fbs_new = empty_src,
    fbs_old = fbs_old,
    cbs_animals = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs,           ~item_cbs_code, ~element, ~unit,    ~value, ~fao_flag,
      1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "feed",   "tonnes",  820,   "E"
    ),
    cbs_crops = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs,           ~item_cbs_code, ~element, ~unit,    ~value, ~fao_flag,
      1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "feed",   "tonnes",  780,   "I"
    ),
    cbs_new = empty_src,
    fao_trade = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_code_trade = integer(),
      element = character(),
      unit = character(),
      value = numeric()
    ),
    fishstat_trade = NULL,
    primary_cbs = primary_cbs,
    primary_cbs_area = tibble::tibble(
      year = rep(1958:1962, 2L),
      polity_code = rep(c("ESP-1800-2025", "FRA-1919-2025"), each = 5L),
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      area_ha = c(3700, 3800, 3900, 4000, 4200, 4100, 4250, 4350, 4500, 4750)
    ),
    crop_residues = empty_src,
    residue_backcast = NULL,
    residue_feed_kgdm = NULL,
    trade_hist = empty_src,
    fbs_rebase = NULL,
    gdp_pop = tibble::tibble(
      year = rep(1958:1962, 2L),
      polity_code = rep(c("ESP-1800-2025", "FRA-1919-2025"), each = 5L),
      pop = c(29.8, 30.1, 30.4, 30.7, 31.1, 44.8, 45.2, 45.7, 46.2, 47.0),
      gdppc = c(3100, 3200, 3300, 3500, 3700, 6200, 6400, 6800, 7100, 7500)
    ),
    land_areas_wide = tibble::tibble(
      year = rep(1958:1962, 2L),
      polity_code = rep(c("ESP-1800-2025", "FRA-1919-2025"), each = 5L),
      Cropland = rep(20, 10L),
      Pasture = rep(10, 10L),
      agriland = rep(30, 10L)
    )
  )
  primary_stub <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    live_anim_code = integer(),
    unit = character(),
    value = numeric()
  )

  testthat::local_mocked_bindings(
    .cbs_read_inputs = function(...) fake_inputs,
    .get_livestock_trade_totals = function(...) {
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs_code = integer(),
        import = numeric(),
        export = numeric()
      )
    },
    .package = "whep"
  )

  run_cbs <- function(opts, fmt = "long") {
    suppressMessages(whep::build_commodity_balances(
      primary_all = primary_stub,
      start_year = 1958L,
      end_year = 1962L,
      format = fmt,
      options = opts
    ))
  }

  # 1. Default legacy parity and lean schema.
  def <- run_cbs(whep::cbs_options())
  leg_explicit <- run_cbs(whep::cbs_options(
    backcast_method = "legacy",
    method_balance = "legacy",
    combine_mode = "priority",
    include_uncertainty = FALSE
  ))
  expect_identical(def, leg_explicit)
  expect_false("method_balance" %in% names(def))
  expect_false("value_sd_log" %in% names(def))

  # 2. Real backcast_method = "ssm_proxy" moves pre-1961 destinies while leaving
  # 1961-1962 observations untouched.
  ssm_leg <- run_cbs(whep::cbs_options(backcast_method = "ssm_proxy"))
  pre_def <- dplyr::filter(def, .data$year == 1958L, .data$element == "food") |>
    dplyr::arrange(.data$reporting_polity_code)
  pre_ssm <- dplyr::filter(
    ssm_leg,
    .data$year == 1958L,
    .data$element == "food"
  ) |>
    dplyr::arrange(.data$reporting_polity_code)
  expect_false(isTRUE(all.equal(pre_def$value, pre_ssm$value)))
  post_def <- dplyr::filter(def, .data$year >= 1961L) |>
    dplyr::arrange(
      .data$year,
      .data$reporting_polity_code,
      .data$item_cbs_code,
      .data$element
    )
  post_ssm <- dplyr::filter(ssm_leg, .data$year >= 1961L) |>
    dplyr::arrange(
      .data$year,
      .data$reporting_polity_code,
      .data$item_cbs_code,
      .data$element
    )
  expect_equal(post_def$value, post_ssm$value)

  # 3. Policy 8 point-estimate invariance: toggling include_uncertainty must
  # never alter reconciled point values for any combination of options.
  combos <- list(
    list(
      backcast_method = "legacy",
      method_balance = "stone_byron_discrepancy"
    ),
    list(
      backcast_method = "ssm_proxy",
      method_balance = "stone_byron_discrepancy"
    ),
    list(backcast_method = "ssm_proxy", method_balance = "stone_byron_exact"),
    list(
      combine_mode = "precision",
      backcast_method = "ssm_proxy",
      method_balance = "stone_byron_discrepancy"
    )
  )
  sort_key <- function(x) {
    dplyr::arrange(
      x,
      .data$year,
      .data$reporting_polity_code,
      .data$item_cbs_code,
      .data$element
    )
  }
  for (cfg in combos) {
    r_no <- sort_key(run_cbs(do.call(
      whep::cbs_options,
      c(cfg, list(include_uncertainty = FALSE))
    )))
    r_yes <- sort_key(run_cbs(do.call(
      whep::cbs_options,
      c(cfg, list(include_uncertainty = TRUE))
    )))
    expect_equal(r_no$value, r_yes$value, tolerance = 0)
    expect_true(all(
      c("imputation_status", "value_sd_log", "value_lower", "value_upper") %in%
        names(r_yes)
    ))
    expect_false("value_sd_log" %in% names(r_no))
  }

  # 4. Under ssm_proxy + Stone-Byron, propagated wide pre-1961 SSM value_sd_log
  # actually reaches the solver (1958 production stays closer to observed 3700
  # than if generic 0.25 fallback SDs were used on 1958 food).
  sbd_ssm <- run_cbs(whep::cbs_options(
    backcast_method = "ssm_proxy",
    method_balance = "stone_byron_discrepancy"
  ))
  sbe_ssm <- run_cbs(whep::cbs_options(
    backcast_method = "ssm_proxy",
    method_balance = "stone_byron_exact"
  ))
  # Compare against calling .cbs_reconcile_stone_byron without unc_lookup on
  # the exact same pre-balance 1958 ESP rows: with wide SSM food SD (~0.64 vs
  # fallback 0.25), food moves MORE and production moves LESS.
  sbd_ssm_no_unc <- whep:::.cbs_reconcile_stone_byron(
    ssm_leg,
    method_balance = "stone_byron_discrepancy",
    unc_lookup = NULL
  )
  esp58_prod_with <- sbd_ssm$value[
    sbd_ssm$year == 1958L &
      sbd_ssm$reporting_polity_code == "ESP-1800-2025" &
      sbd_ssm$element == "production"
  ]
  esp58_prod_without <- sbd_ssm_no_unc$value[
    sbd_ssm_no_unc$year == 1958L &
      sbd_ssm_no_unc$reporting_polity_code == "ESP-1800-2025" &
      sbd_ssm_no_unc$element == "production"
  ]
  expect_lt(abs(esp58_prod_with - 3700), abs(esp58_prod_without - 3700))

  # 5. Closure, non-negativity, wide format, and balance_residual compatibility.
  non_signed <- !sbd_ssm$element %in%
    c("stock_variation", "residuals", "balance_discrepancy")
  expect_true(all(sbd_ssm$value[non_signed] >= 0, na.rm = TRUE))
  expect_true(all(
    sbe_ssm$value[
      !sbe_ssm$element %in%
        c("stock_variation", "residuals", "balance_discrepancy")
    ] >=
      0,
    na.rm = TRUE
  ))

  bal_sbd <- whep:::.pivot_cbs_wide(sbd_ssm) |>
    whep:::.ensure_wide_cbs_destinies() |>
    whep::check_supply_use_balance()
  bal_sbe <- whep:::.pivot_cbs_wide(sbe_ssm) |>
    whep:::.ensure_wide_cbs_destinies() |>
    whep::check_supply_use_balance()
  expect_true(all(bal_sbd$accounting_balanced))
  expect_true(all(bal_sbe$accounting_balanced))
  expect_equal(
    bal_sbe$balance_discrepancy,
    rep(0, nrow(bal_sbe)),
    tolerance = 1e-8
  )

  wide_sbd <- run_cbs(
    whep::cbs_options(
      backcast_method = "ssm_proxy",
      method_balance = "stone_byron_discrepancy"
    ),
    fmt = "wide"
  )
  wide_sbe <- run_cbs(
    whep::cbs_options(
      backcast_method = "ssm_proxy",
      method_balance = "stone_byron_exact"
    ),
    fmt = "wide"
  )
  expect_true(all(wide_sbd$method_balance == "stone_byron_discrepancy"))
  expect_true(all(wide_sbe$method_balance == "stone_byron_exact"))
  expect_true(all(whep::check_supply_use_balance(wide_sbd)$accounting_balanced))
  expect_true(all(whep::check_supply_use_balance(wide_sbe)$accounting_balanced))

  br_sbe <- run_cbs(whep::cbs_options(
    method_cbs_account = "balance_residual",
    method_balance = "stone_byron_exact"
  ))
  bal_br <- whep:::.pivot_cbs_wide(br_sbe) |>
    whep:::.ensure_wide_cbs_destinies() |>
    whep::check_supply_use_balance()
  expect_true(all(bal_br$balanced))
})

test_that(".cbs_anchor_to_wide, .cbs_anchor_flag_vec, and .cbs_pop_primary preserve exact key matching", {
  work <- data.table::data.table(
    year = c(1960L, 1961L),
    polity_code = c("ESP-1939-1975", "ESP-1939-1975"),
    item_cbs = c("Wheat", "Wheat"),
    item_cbs_code = c(2511L, 2511L),
    food = c(NA_real_, 100)
  )
  # Supply double year/item_cbs_code in anchor_data to cover type alignment.
  anchor <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element, ~value,
    1961,  "ESP-1939-1975", "Wheat",   2511,           "food",   100,
    1962,  "ESP-1939-1975", "Wheat",   2511,           "food",   110,
    1962,  "FRA-1958-2025", "Wheat",   2511,           "food",   200
  )
  by_cols <- c("polity_code", "item_cbs", "item_cbs_code")
  anc_w <- whep:::.cbs_anchor_to_wide(anchor, work, by_cols)
  expect_equal(nrow(anc_w), 1L)
  expect_equal(anc_w$year, 1962)
  expect_equal(anc_w$food, 110)

  flag_data <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~fao_flag,
    1961,  "ESP-1939-1975", 2511,           "food",   "E",
    1961,  "ESP-1939-1975", 2511,           "food",   "I",
    1960,  "ESP-1939-1975", 2511,           "food",   "S"
  )
  flgs <- whep:::.cbs_anchor_flag_vec(work, "food", flag_data)
  expect_identical(flgs, c("A", "E"))

  box <- new.env(parent = emptyenv())
  box$primary_all <- tibble::tibble(year = 2010L)
  popped <- whep:::.cbs_pop_primary(box)
  expect_identical(popped, tibble::tibble(year = 2010L))
  expect_null(box$primary_all)
})

test_that(".cbs_sum_exact_dt matches base::sum across group sizes and NAs", {
  dt <- data.table::data.table(
    g = c("b", "a", "b", "c", "c", "c", "d", "d"),
    v = c(10.1, 5.5, 20.2, 1e8, 0.3, 0.7, NA_real_, NA_real_)
  )
  out0 <- whep:::.cbs_sum_exact_dt(dt, "g", val_col = "v", all_na_as_na = FALSE)
  expect_identical(out0$g, c("b", "a", "c", "d"))
  expect_identical(
    out0$v,
    c(
      base::sum(c(10.1, 20.2)),
      5.5,
      base::sum(c(1e8, 0.3, 0.7)),
      0
    )
  )
  out_na <- whep:::.cbs_sum_exact_dt(
    dt,
    "g",
    val_col = "v",
    all_na_as_na = TRUE
  )
  expect_true(is.na(out_na$v[4L]))
  expect_identical(out_na$v[1:3], out0$v[1:3])

  empty <- whep:::.cbs_sum_exact_dt(dt[0L], "g", val_col = "v")
  expect_equal(nrow(empty), 0L)
  expect_true(is.double(empty$v))
})

test_that("processing and uncertainty hot paths keep DT inputs immutable and carry access", {
  cbs_dt <- data.table::data.table(
    year = c(2015L, 2015L, 2015L, 2015L),
    polity_code = rep("ESP-1975-2025", 4L),
    item_cbs = c(
      "Soyabeans",
      "Soyabeans",
      "Soyabean Oil",
      "Wheat and products"
    ),
    item_cbs_code = c(2555L, 2555L, 2571L, 2511L),
    element = c("processing", "food", "production", "processing"),
    source = rep("FAOSTAT_FBS_New", 4L),
    fao_flag = rep("A", 4L),
    value = c(100, 20, 18, 50)
  )
  snap_in <- serialize(cbs_dt, NULL)
  cbs_r <- whep:::.mark_restricted_derived(data.table::copy(cbs_dt))

  proc_res <- whep:::.cbs_calibrate_processing(cbs_dt)
  out_add <- whep:::.cbs_add_processed(cbs_r, proc_res, 2015L)
  expect_identical(whep::whep_data_access(out_add), "restricted")

  lk <- whep:::.extract_source_lookup(cbs_dt)
  out_red <- whep:::.cbs_redistribute_notprocessed(
    cbs_r,
    proc_res$processd_raw,
    src_lookup = lk
  )
  expect_identical(whep::whep_data_access(out_red), "restricted")

  out_rec <- whep:::.cbs_reclassify_processing(
    cbs_dt,
    proc_res$cb_processing_glo,
    src_lookup = lk
  )
  expect_identical(serialize(cbs_dt, NULL), snap_in)
  rec_snap <- serialize(out_rec, NULL)
  data.table::setorderv(cbs_dt, "value")
  expect_identical(serialize(out_rec, NULL), rec_snap)

  out_rec_r <- whep:::.cbs_reclassify_processing(
    cbs_r,
    proc_res$cb_processing_glo,
    src_lookup = lk
  )
  expect_identical(whep::whep_data_access(out_rec_r), "restricted")

  cbs_no_nm <- cbs_r[, setdiff(names(cbs_r), "item_cbs"), with = FALSE]
  bpc <- whep::build_processing_coefs(
    cbs_no_nm,
    start_year = 2015L,
    end_year = 2015L
  )
  expect_identical(whep::whep_data_access(bpc), "restricted")

  # Uncertainty helpers preserve caller DT immutability, custom attrs, & access
  u_dt <- data.table::data.table(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1975-2025", "ESP-1975-2025"),
    item_cbs_code = c(2511L, 2555L),
    element = c("food", "production"),
    source = c("FAOSTAT_FBS_New", "FAOSTAT_prod"),
    fao_flag = c("A", "E"),
    value = c(100, 0),
    value_sd_log = c(0.1, 0.2),
    conflict_flag = c(FALSE, TRUE)
  )
  u_snap <- serialize(u_dt, NULL)
  parked <- whep:::.cbs_park_unc_lookup(u_dt)
  expect_identical(serialize(u_dt, NULL), u_snap)
  expect_equal(nrow(parked$lookup), 2L)

  u_tbl <- whep:::.mark_restricted_derived(tibble::as_tibble(u_dt))
  attr(u_tbl, "custom_tag") <- "keep_me"
  parked_t <- whep:::.cbs_park_unc_lookup(u_tbl)
  expect_identical(attr(parked_t$data, "custom_tag"), "keep_me")
  expect_identical(whep::whep_data_access(parked_t$data), "restricted")

  base_dt <- data.table::copy(u_dt[,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "element",
      "source",
      "fao_flag",
      "value"
    ),
    with = FALSE
  ])
  b_snap <- serialize(base_dt, NULL)
  fin <- whep:::.finalise_cbs_uncertainty(base_dt, parked$lookup)
  expect_identical(serialize(base_dt, NULL), b_snap)
  fin_snap <- serialize(fin, NULL)
  data.table::setorderv(base_dt, "value")
  expect_identical(serialize(fin, NULL), fin_snap)

  fin_r <- whep:::.finalise_cbs_uncertainty(parked_t$data, parked_t$lookup)
  expect_identical(whep::whep_data_access(fin_r), "restricted")
  con_r <- whep:::.cbs_attach_consolidation(parked_t$data, parked_t$lookup)
  expect_identical(whep::whep_data_access(con_r), "restricted")

  fin_empty <- whep:::.finalise_cbs_uncertainty(base_dt[0L], parked$lookup)
  expect_equal(nrow(fin_empty), 0L)
})

test_that(".cbs_match_unc_rows tolerates NA polity rows and matches polity_code <-> reporting_polity_code", {
  long_na <- tibble::tibble(
    year = c(2010L, 2010L),
    polity_code = c("ESP-1800-2025", NA_character_),
    item_cbs_code = c(2511L, 2511L),
    element = c("production", "production"),
    value = c(100, 50),
    source = c("FAOSTAT_Production", "FAOSTAT_Production")
  )
  unc_lk <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "production",
    value_sd_log = 0.05,
    imputation_status = "observed",
    conflict_flag = TRUE
  )

  # Case A: 1 NA polity row must not wipe uncertainty lookup for resolved rows.
  out_a <- whep:::.finalise_cbs_uncertainty(long_na, unc_lookup = unc_lk)
  expect_equal(out_a$value_sd_log, c(0.05, 0.15), tolerance = 1e-12)
  expect_true("conflict_flag" %in% names(out_a))
  expect_identical(out_a$conflict_flag, c(TRUE, FALSE))

  con_a <- whep:::.cbs_attach_consolidation(long_na, unc_lookup = unc_lk)
  expect_identical(con_a$conflict_flag, c(TRUE, FALSE))

  # Case B: long$polity_code matches unc_lookup$reporting_polity_code.
  unc_rep <- dplyr::rename(unc_lk, reporting_polity_code = "polity_code")
  out_b <- whep:::.finalise_cbs_uncertainty(long_na[1L, ], unc_lookup = unc_rep)
  expect_equal(out_b$value_sd_log, 0.05, tolerance = 1e-12)
  expect_true("conflict_flag" %in% names(out_b))
  expect_identical(out_b$conflict_flag, TRUE)

  # Case C: NA polity rows must never match NA polity rows in unc_lookup.
  unc_with_na <- dplyr::bind_rows(
    unc_lk,
    tibble::tibble(
      year = 2010L,
      polity_code = NA_character_,
      item_cbs_code = 2511L,
      element = "production",
      value_sd_log = 0.01,
      imputation_status = "imputed",
      conflict_flag = TRUE
    )
  )
  out_c <- whep:::.finalise_cbs_uncertainty(long_na, unc_lookup = unc_with_na)
  expect_equal(out_c$value_sd_log, c(0.05, 0.15), tolerance = 1e-12)
  expect_identical(out_c$conflict_flag, c(TRUE, FALSE))

  # Case D: all-NA reporting_polity_code falls through to populated polity_code.
  long_all_na_rep <- dplyr::mutate(
    long_na,
    reporting_polity_code = NA_character_
  )
  out_d <- whep:::.finalise_cbs_uncertainty(
    long_all_na_rep,
    unc_lookup = unc_lk
  )
  expect_equal(out_d$value_sd_log, c(0.05, 0.15), tolerance = 1e-12)
  expect_identical(out_d$conflict_flag, c(TRUE, FALSE))
})

test_that("the shared CBS runs were never mutated", {
  expect_memo_fixtures_untouched("cbs_")
})
