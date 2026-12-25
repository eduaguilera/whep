# test_read_raw_inputs.R — tests for R/read_raw_inputs.R helpers

# -- .aggregate_to_polities fao_flag handling ----------------------------------

# `.aggregate_to_polities()` resolves areas through `.polity_crosswalk()` (via
# `.add_polity_columns_dt()`), so that is the binding a hermetic test has to
# mock. These tests used to mock a `.polity_bridge()` helper that nothing
# called, and passed only because the shipped crosswalk happens to resolve area
# 203 to Spain (whep#590). The fixture below names the polity `Testland` so an
# inert mock cannot be mistaken for a live one.
.local_aggregator_crosswalk <- function(env = parent.frame()) {
  fixture <- data.table::data.table(
    area_code = 203L,
    area_name = "Testland",
    area_iso3c = "TST",
    polity_area_code = 203L,
    polity_code = "TST-1900-2025",
    polity_name = "Testland",
    polity_start_year = 1900L,
    polity_end_year = 2025L,
    polity_type = "national",
    mapping_status = "matched",
    has_geometry = TRUE
  )
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(fixture)
    },
    .env = env
  )
}

test_that(".aggregate_to_polities resolves through the mocked crosswalk", {
  dt <- data.table::data.table(
    area_code = 203L,
    year = 2000L,
    element = "production",
    unit = "tonnes",
    item_prod_code = "15",
    item_prod = "Wheat",
    value = 5000
  )

  .local_aggregator_crosswalk()

  result <- whep:::.aggregate_to_polities(dt, item_prod_code, item_prod)
  expect_equal(result$area, "Testland")
  expect_equal(result$reporting_polity_code, "TST-1900-2025")
})

test_that(".aggregate_to_polities preserves fao_flag when present", {
  dt <- data.table::data.table(
    area_code = c(203L, 203L),
    year = c(2000L, 2000L),
    element = c("production", "production"),
    unit = c("tonnes", "tonnes"),
    item_prod_code = c("15", "56"),
    item_prod = c("Wheat", "Maize"),
    value = c(5000, 3000),
    fao_flag = c("A", "E")
  )

  .local_aggregator_crosswalk()

  result <- whep:::.aggregate_to_polities(dt, item_prod_code, item_prod)
  expect_true("fao_flag" %in% names(result))
})

test_that(".aggregate_to_polities works without fao_flag", {
  dt <- data.table::data.table(
    area_code = 203L,
    year = 2000L,
    element = "production",
    unit = "tonnes",
    item_prod_code = "15",
    item_prod = "Wheat",
    value = 5000
  )

  .local_aggregator_crosswalk()

  result <- whep:::.aggregate_to_polities(dt, item_prod_code, item_prod)
  expect_false("fao_flag" %in% names(result))
  expect_true("value" %in% names(result))
})

.local_fold_crosswalk <- function(env = parent.frame()) {
  fixture <- data.table::data.table(
    area_code = c(991L, 992L),
    area_name = c("Testland North", "Testland South"),
    area_iso3c = c("TSN", "TSS"),
    polity_area_code = c(999L, 999L),
    polity_code = c("TST-1900-2025", "TST-1900-2025"),
    polity_name = c("Testland", "Testland"),
    polity_start_year = c(1900L, 1900L),
    polity_end_year = c(2025L, 2025L),
    polity_type = c("national", "national"),
    mapping_status = c("matched", "matched"),
    has_geometry = c(TRUE, TRUE)
  )
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(fixture)
    },
    .env = env
  )
}

test_that(".aggregate_to_polities combines agreeing flags within an area", {
  dt <- data.table::data.table(
    area_code = c(991L, 991L),
    year = c(2000L, 2000L),
    element = c("production", "production"),
    unit = c("tonnes", "tonnes"),
    item_prod_code = c("15", "15"),
    item_prod = c("Wheat", "Wheat"),
    value = c(5000, 3000),
    fao_flag = c("A", "A")
  )

  .local_fold_crosswalk()

  result <- suppressWarnings(
    whep:::.aggregate_to_polities(dt, item_prod_code, item_prod)
  )
  expect_equal(nrow(result), 1L)
  expect_equal(result$value, 8000)
  expect_equal(result$fao_flag, "A")
})

test_that(".aggregate_to_polities clears disagreeing flags within an area", {
  dt <- data.table::data.table(
    area_code = c(991L, 991L),
    year = c(2000L, 2000L),
    element = c("production", "production"),
    unit = c("tonnes", "tonnes"),
    item_prod_code = c("15", "15"),
    item_prod = c("Wheat", "Wheat"),
    value = c(5000, 3000),
    fao_flag = c("A", "E")
  )

  .local_fold_crosswalk()

  result <- suppressWarnings(
    whep:::.aggregate_to_polities(dt, item_prod_code, item_prod)
  )
  expect_equal(nrow(result), 1L)
  expect_equal(result$value, 8000)
  expect_true(is.na(result$fao_flag))
})

test_that(".fold_fao_flag: agree, disagree, all-NA and mixed-NA cases", {
  expect_equal(whep:::.fold_fao_flag(c("A", "A")), "A")
  expect_true(is.na(whep:::.fold_fao_flag(c("A", "E"))))
  expect_true(is.na(whep:::.fold_fao_flag(c(NA_character_, NA_character_))))
  expect_equal(whep:::.fold_fao_flag(c("A", NA_character_)), "A")
})

test_that("each unfolded area comes out of the aggregator under one area label", {
  raw <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~unit,    ~value,
    2015L, 276L,       2511,           "production", "tonnes", 100,
    2015L, 277L,       2511,           "production", "tonnes", 25,
    2015L, 40L,        2511,           "production", "tonnes", 7
  )

  out <- whep:::.aggregate_to_polities(
    data.table::as.data.table(raw),
    item_cbs_code
  )

  labels_per_code <- tapply(out$area, out$area_code, function(x) {
    length(unique(x))
  })
  expect_true(all(labels_per_code == 1L))
  expect_setequal(out$area_code, c(40L, 276L, 277L))
  expect_equal(out$value[out$area_code == 276L], 100)
  expect_equal(out$value[out$area_code == 277L], 25)
  expect_equal(sum(out$value), sum(raw$value))
})

test_that("Sudan (276) and South Sudan (277) stay unfolded after 2011", {
  raw <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~unit,    ~value,
    2015L, 276L,       2511,           "production", "tonnes", 100,
    2015L, 277L,       2511,           "production", "tonnes", 25,
    2005L, 206L,       2511,           "production", "tonnes", 90
  )

  out <- whep:::.aggregate_to_polities(
    data.table::as.data.table(raw),
    item_cbs_code
  )

  post <- out[out$year == 2015L, ]
  expect_equal(nrow(post), 2L)
  expect_setequal(post$area_code, c(276L, 277L))
  expect_equal(sum(post$value), 125)
  expect_equal(sum(out$value), sum(raw$value))
  expect_equal(out$area[out$year == 2005L], "Sudan (1956-2011)")
  expect_equal(
    out$reporting_polity_code[out$area_code == 276L],
    "SDN-2011-2025"
  )
  expect_equal(
    out$reporting_polity_code[out$area_code == 277L],
    "SSD-2011-2025"
  )
})

test_that("the aggregator labels South Sudan (277) with its own polity", {
  raw <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~unit,    ~value,
    2015L, 277L,       2511,           "production", "tonnes", 25
  )

  out <- whep:::.aggregate_to_polities(
    data.table::as.data.table(raw),
    item_cbs_code
  )

  expect_equal(out$area_code, 277L)
  expect_equal(out$area, "South Sudan")
  expect_equal(out$reporting_polity_code, "SSD-2011-2025")
})

# -- .iso3_to_fao_area_code tie-break (#586) -----------------------------------

test_that("an ISO3 naming two areas resolves to the latest live reporting area", {
  bridge <- whep:::.iso3_area_code_bridge()

  expect_equal(bridge$area_code_fao[bridge$iso3c == "ETH"], 238L)
  expect_equal(bridge$area_code_fao[bridge$iso3c == "SDN"], 276L)
  expect_equal(bridge$area_code_fao[bridge$iso3c == "SSD"], 277L)
})

test_that("the ISO3 bridge is one row per ISO3 and never the dissolved area", {
  bridge <- whep:::.iso3_area_code_bridge()
  expect_false(any(duplicated(bridge$iso3c)))
  expect_false(62L %in% bridge$area_code_fao)
  expect_false(206L %in% bridge$area_code_fao)
})

test_that(".iso3_to_fao_area_code stamps the canonical code on real rows", {
  dt <- data.table::data.table(
    area_code = c("ETH", "SDN", "ESP"),
    year = c(2000L, 2000L, 2000L),
    value = c(1, 2, 3)
  )

  out <- whep:::.iso3_to_fao_area_code(dt)
  out <- out[order(out$value), ]

  expect_equal(out$area_code, c(238L, 206L, 203L))
  # The values ride along untouched: this helper only restamps the key.
  expect_equal(out$value, c(1, 2, 3))
  expect_equal(nrow(out), 3L)
})

test_that("an ISO3 still ambiguous after the rule aborts instead of guessing", {
  # The ISO3 codes that fold into an aggregate have no canonical area at all,
  # so the rule cannot decide for them. Today each names exactly one area, but
  # that is a property of the data, not a guarantee -- so the function must
  # refuse rather than silently take whichever row came first.
  fake <- data.table::data.table(
    area_code = c(900L, 901L),
    area_iso3c = c("XXX", "XXX"),
    polity_area_code = c(999L, 999L),
    polity_code = c("ROW-1850-2025", "ROW-1850-2025")
  )
  testthat::local_mocked_bindings(
    .current_area_lookup = function(...) fake,
    .package = "whep"
  )

  expect_error(
    whep:::.iso3_area_code_bridge(),
    class = "whep_ambiguous_iso3_area"
  )
})

# -- .extract_cb row order -----------------------------------------------------

# The four CB extracts travel as the `.cb_extracts` attribute of
# `build_primary_production()`, so their row order is part of a published
# object. `.read_input()` reads the parquet through arrow's multi-threaded
# scanner, which hands back the same rows in a session-dependent order, and
# nothing downstream pinned one -- so the build was not `identical()` to itself
# across sessions (whep#747). Feeding the same rows in two orders reproduces
# that here without touching a pin or the network.
.cb_order_fixture <- function() {
  tibble::tribble(
    ~`Area Code`, ~Area,      ~`Item Code`, ~Item,                ~Element,     ~Unit,    ~Year, ~Value,
    203L,         "Testland", 2511,         "Wheat and products", "Production", "tonnes", 2000L, 100,
    203L,         "Testland", 2511,         "Wheat and products", "Food",       "tonnes", 2000L, 40,
    203L,         "Testland", 2514,         "Maize and products", "Production", "tonnes", 2000L, 70,
    203L,         "Testland", 2514,         "Maize and products", "Production", "tonnes", 2001L, 80,
    203L,         "Testland", 2511,         "Wheat and products", "Production", "tonnes", 2001L, 110
  ) |>
    data.table::as.data.table()
}

test_that(".extract_cb row order does not depend on the read order", {
  fixture <- .cb_order_fixture()
  .local_aggregator_crosswalk()

  extract_in_order <- function(rows) {
    testthat::local_mocked_bindings(
      .read_input = function(pin_alias, years = NULL, year_col = NULL) {
        data.table::copy(rows)
      }
    )
    whep:::.extract_cb("faostat-fbs-old") |>
      as.data.frame()
  }

  forward <- extract_in_order(fixture)
  reversed <- extract_in_order(fixture[rev(seq_len(nrow(fixture)))])

  expect_gt(nrow(forward), 1L)
  expect_identical(forward, reversed)
})

# -- .extract_cb keys items on the code ----------------------------------------

# The new Food Balances spell three items with a lower-case "other" --
# "Cereals, other" (2520), "Vegetables, other" (2605), "Fruits, other" (2625)
# -- where `items_full` and the old Food Balances write "Other". Keyed on the
# name as well as the code, every row of those three items fell out of the
# extract, so from 2010 on the CBS had their production but none of their food,
# feed, seed or processing (whep#961). Aggregates such as 2905 are not CBS
# items and must still be dropped.
test_that(".extract_cb keeps an item whose label differs only in case", {
  fixture <- tibble::tribble(
    ~`Area Code`, ~Area,      ~`Item Code`, ~Item,                      ~Element,     ~Unit,    ~Year, ~Value,
    203L,         "Testland", 2520,         "Cereals, other",           "Production", "tonnes", 2015L, 100,
    203L,         "Testland", 2520,         "Cereals, other",           "Feed",       "tonnes", 2015L, 60,
    203L,         "Testland", 2605,         "Vegetables, other",        "Food",       "tonnes", 2015L, 30,
    203L,         "Testland", 2625,         "Fruits, other",            "Food",       "tonnes", 2015L, 20,
    203L,         "Testland", 2511,         "Wheat and products",       "Food",       "tonnes", 2015L, 40,
    203L,         "Testland", 2905,         "Cereals - Excluding Beer", "Food",       "tonnes", 2015L, 999
  ) |>
    data.table::as.data.table()
  .local_aggregator_crosswalk()
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(fixture)
    }
  )

  out <- whep:::.extract_cb("faostat-fbs-new") |>
    tibble::as_tibble()

  expect_setequal(out$item_cbs_code, c(2511, 2520, 2605, 2625))
  labels <- dplyr::distinct(out, item_cbs_code, item_cbs)
  expected <- whep::items_full$item_cbs[
    match(labels$item_cbs_code, whep::items_full$item_cbs_code)
  ]
  expect_identical(labels$item_cbs, expected)
  expect_true("Cereals, Other" %in% labels$item_cbs)
  out |>
    dplyr::filter(item_cbs_code == 2520, element == "feed") |>
    dplyr::pull(value) |>
    expect_equal(60)
})

# -- .extract_cb keeps Meat Meal --------------------------------------------

# `faostat-cbs-old-animal` reports Meat Meal as item 2749, a code `items_full`
# does not carry (it books the item as 2112). Keyed on the code, every Meat
# Meal row fell out of the extract: in 2010 that is the 484 kt of production
# FAOSTAT reports (Australia 285 kt, New Zealand 140 kt, ...), the item's
# feed and the trade of ~150 areas (whep#1450).
test_that(".extract_cb keeps the old CBS Meat Meal balance", {
  fixture <- tibble::tribble(
    ~`Area Code`, ~Area,      ~`Item Code`, ~Item,         ~Element,          ~Unit,    ~Year, ~Value,
    203L,         "Testland", 2749,         "Meat Meal",   "Production",      "tonnes", 2010L, 285000,
    203L,         "Testland", 2749,         "Meat Meal",   "Export Quantity", "tonnes", 2010L, 262000,
    203L,         "Testland", 2749,         "Meat Meal",   "Feed",            "tonnes", 2010L, 23000,
    203L,         "Testland", 2855,         "Fish Meal",   "Feed",            "tonnes", 2010L, 999
  ) |>
    data.table::as.data.table()
  .local_aggregator_crosswalk()
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(fixture)
    }
  )

  out <- whep:::.extract_cb("faostat-cbs-old-animal") |>
    tibble::as_tibble()

  expect_setequal(out$item_cbs_code, 2112)
  expect_setequal(out$item_cbs, "Meat Meal")
  expect_setequal(out$element, c("production", "export", "feed"))
  out |>
    dplyr::filter(element == "production") |>
    dplyr::pull(value) |>
    expect_equal(285000)
})

# -- .extract_cb drops a pin code only on purpose ------------------------------

# Keyed on the code, `.extract_cb()` drops every row whose code `items_full`
# does not carry, and it did so without a word: Meat Meal (2749) lost its whole
# balance that way (whep#1450), and Brans, Whey and Fish Meal were found the
# same way (whep#1506). A code is now dropped only if it is a FAOSTAT group
# total (29xx) or listed in `.cb_codes_not_carried()` with the WHEP item that
# already holds its mass; anything else is a new vocabulary and aborts.
.cb_codes_fixture <- function(code, label) {
  tibble::tribble(
    ~`Area Code`, ~Area,      ~`Item Code`, ~Item,                      ~Element,     ~Unit,    ~Year, ~Value,
    203L,         "Testland", 2511,         "Wheat and products",       "Food",       "tonnes", 2010L, 445,
    203L,         "Testland", 2905,         "Cereals - Excluding Beer", "Food",       "tonnes", 2010L, 998,
    203L,         "Testland", code,         label,                      "Feed",       "tonnes", 2010L, 120
  ) |>
    data.table::as.data.table()
}

.extract_cb_from <- function(fixture, pin_alias) {
  .local_aggregator_crosswalk()
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(fixture)
    }
  )
  whep:::.extract_cb(pin_alias)
}

test_that(".extract_cb aborts on a pin code it neither maps nor excludes", {
  .cb_codes_fixture(2599, "Brand-new item") |>
    .extract_cb_from("faostat-cbs-old-crops") |>
    expect_error(class = "whep_error_cb_code_unmapped")
})

test_that(".extract_cb names the unmapped code and the pin", {
  err <- .cb_codes_fixture(2599, "Brand-new item") |>
    .extract_cb_from("faostat-cbs-old-crops") |>
    expect_error(class = "whep_error_cb_code_unmapped")
  expect_match(conditionMessage(err), "2599")
  expect_match(conditionMessage(err), "Brand-new item")
  expect_match(conditionMessage(err), "faostat-cbs-old-crops")
})

test_that(".extract_cb drops Brans, Whey and Fish Meal on purpose", {
  by_products <- tibble::tribble(
    ~code, ~label,      ~pin,
    2600,  "Brans",     "faostat-cbs-old-crops",
    2742,  "Whey",      "faostat-cbs-old-animal",
    2855,  "Fish Meal", "faostat-cbs-old-animal"
  )
  purrr::pwalk(by_products, function(code, label, pin) {
    out <- .cb_codes_fixture(code, label) |>
      .extract_cb_from(pin) |>
      expect_no_error()
    expect_setequal(out$item_cbs_code, 2511)
  })
})

test_that("every code .extract_cb drops on purpose names where its mass is", {
  testthat::skip_if_not_installed("pointblank")
  registry <- whep:::.cb_codes_not_carried()
  items <- whep::items_full

  pointblank::expect_col_vals_not_null(registry, "item_cbs_code")
  expect_false(anyDuplicated(registry$item_cbs_code) > 0L)
  # A code `items_full` carries is never dropped, so listing it here would be
  # dead; a group total is dropped by its range and needs no entry.
  expect_false(any(registry$item_cbs_code %in% items$item_cbs_code))
  expect_false(any(registry$item_cbs_code >= 2900))
  # The item said to hold the mass must exist, or the exclusion loses it.
  carried <- registry$carried_by[!is.na(registry$carried_by)]
  expect_true(all(carried %in% items$item_cbs_code))
  expect_true(all(c(2600, 2742, 2855) %in% registry$item_cbs_code))
})

# The registry says where a by-product's mass is; the trade vocabulary already
# says the same thing for the by-product's traded forms. If the two ever part
# -- bran trade booked as Brans while the CBS rows still fold into wheat -- one
# of them is double counting.
test_that("the by-product exclusions agree with the trade vocabulary", {
  trade <- whep::cbs_trade_codes |>
    dplyr::filter(
      stringr::str_detect(item_trade, "^Bran, |^Whey|Fish meal")
    ) |>
    dplyr::distinct(item_cbs) |>
    dplyr::pull(item_cbs)
  expect_false(any(c("Brans", "Whey", "Fish meal") %in% trade))

  carried <- whep:::.cb_codes_not_carried() |>
    dplyr::filter(item_cbs_code %in% c(2742, 2855)) |>
    dplyr::left_join(
      dplyr::distinct(whep::items_full, item_cbs_code, item_cbs),
      by = c(carried_by = "item_cbs_code")
    ) |>
    dplyr::pull(item_cbs)
  expect_true(all(carried %in% trade))
})

# -- .extract_fao row order ----------------------------------------------------

# The same defect one stage earlier, and the stage the CBS build consumes
# directly: `.read_fao_trade()` and the `faostat-cbs-new` extract stop at
# `.extract_fao()`, so `.extract_cb()`'s sort never reaches them. Measured on
# the real pins at 1950-1965, `.read_fao_trade()` came back in a different row
# order in every one of three sessions (339,220 rows, same rows and same
# values), because the `by=` aggregation in `.aggregate_to_polities()` emits
# groups in order of first appearance and arrow's multi-threaded scanner
# decides what appears first (whep#420).
test_that(".extract_fao row order does not depend on the read order", {
  fixture <- .cb_order_fixture()
  .local_aggregator_crosswalk()

  extract_in_order <- function(rows) {
    testthat::local_mocked_bindings(
      .read_input = function(pin_alias, years = NULL, year_col = NULL) {
        data.table::copy(rows)
      }
    )
    whep:::.extract_fao("faostat-trade-totals") |>
      as.data.frame()
  }

  forward <- extract_in_order(fixture)
  reversed <- extract_in_order(fixture[rev(seq_len(nrow(fixture)))])

  expect_gt(nrow(forward), 1L)
  expect_identical(forward, reversed)
})

# -- exact-set year filtering (whep#157) ----------------------------------------

# `.filter_years()`'s contiguous-range fast path compared `length(years)`
# against the range width without deduping first, so a duplicated request
# like c(2000, 2000, 2002) (length 3, range width 3) wrongly took the fast
# path and returned the unrequested in-between year 2001 too.
test_that(".filter_years returns the exact set, not a min/max range", {
  df <- data.frame(year = 2000:2005, value = 1)

  result <- whep:::.filter_years(df, years = c(2000, 2000, 2002))

  expect_equal(sort(result$year), c(2000, 2002))
})

test_that(".filter_years still uses the contiguous fast path for a range", {
  df <- data.frame(year = 2000:2005, value = 1)

  result <- whep:::.filter_years(df, years = c(2001, 2003, 2002))

  expect_equal(sort(result$year), 2001:2003)
})

# `.read_input()`'s arrow pushdown only narrows to [min(years), max(years)]
# (a row-group range filter); `.extract_fao()` used to never apply the exact
# set afterwards, so a non-contiguous request like c(1961, 2000) silently came
# back with all 40 years in between -- both a correctness bug (unrequested
# years reach every downstream aggregation) and a memory hazard (pulling a
# full range instead of two years can blow up RAM on a real pin).
test_that(".extract_fao returns exactly the requested years", {
  fixture <- data.table::data.table(
    `Area Code` = 203L,
    Area = "Testland",
    `Item Code` = 2511L,
    Item = "Wheat and products",
    Element = "Production",
    Unit = "tonnes",
    Year = 1961:2000,
    Value = 100
  )
  .local_aggregator_crosswalk()
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(fixture)
    }
  )

  out <- whep:::.extract_fao("faostat-cbs-new", years = c(1961, 2000))

  expect_equal(sort(unique(out$year)), c(1961, 2000))
  expect_equal(nrow(out), 2L)
})

# whep#811. CB's `Processed` element (5023) is the quantity handed to the next
# link of a chain (natural rubber 836 -> 837), which reports it again as its
# own `production`, and both links map onto CBS `Rubber`. The chain's use is
# the last link's `other_uses`; booking `Processed` too -- as `processing` or
# `other_uses` -- doubles it. This guard fails under that one-line mapping.
test_that("CB Processed is not booked as a use of the aggregated item", {
  fixture <- tibble::tribble(
    ~`Item Code`, ~Item,                             ~Element,               ~Value,
    836L,         "Natural rubber in primary forms", "Production",           100,
    836L,         "Natural rubber in primary forms", "Processed",            90,
    836L,         "Natural rubber in primary forms", "Export quantity",      10,
    837L,         "Natural rubber in other forms",   "Production",           90,
    837L,         "Natural rubber in other forms",   "Other uses (non-food)", 90,
    837L,         "Natural rubber in other forms",   "Residuals",            0
  ) |>
    dplyr::mutate(
      `Area Code` = 203L,
      Area = "Testland",
      Unit = "t",
      Year = 2020L
    ) |>
    data.table::as.data.table()
  .local_aggregator_crosswalk()
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(fixture)
    }
  )

  extracted <- whep:::.extract_fao("faostat-cbs-new")
  expect_false(any(c("Processed", "processed") %in% extracted$element))

  booked <- whep:::.get_fiber_tobacco(
    extracted,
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
  uses <- booked |>
    dplyr::filter(element %in% c("processing", "other_uses", "food", "feed"))

  expect_equal(uses$element, "other_uses")
  expect_equal(uses$value, 90)
})

# Issue whep#833. `.correct_processed()` calibrates a processing output by
# dividing the observed production of that output by the production its parent's
# `processing` implies, and then carries the one ratio it finds across the
# whole year axis. Where it finds none, `scaling` collapses to 0 for every item
# that is neither `Required` in `cb_processing` nor a `no_data_product`, and
# the output is deleted by the `value != 0` filters downstream. So the SPAN of
# the frame decides whether the row exists, which is how a year-scoped build
# loses 14 keys the full-range build has (Italy's Ricebran Oil at 2010 is
# calibrated off a single 1961 observation, 49 years away).
.processed_axis_fixture <- function(years) {
  key <- tibble::tibble(
    area = "Testland",
    area_code = 999L,
    item_cbs = "Ricebran Oil",
    element = "production"
  )
  list(
    processed = tidyr::expand_grid(year = years, key) |>
      dplyr::mutate(value_proc = 200),
    cbs = tidyr::expand_grid(year = years, key) |>
      dplyr::mutate(item_cbs_code = 2581L, value = 100) |>
      dplyr::filter(year == 2000L)
  )
}

.processed_axis_value <- function(years) {
  fixture <- .processed_axis_fixture(years)
  whep:::.correct_processed(fixture$processed, fixture$cbs) |>
    tibble::as_tibble() |>
    dplyr::filter(year == 2010L) |>
    dplyr::pull(value_final)
}

test_that(".correct_processed carries one anchor across the year axis", {
  expect_equal(.processed_axis_value(2000:2010), 100)
})

test_that(".correct_processed deletes the output off-anchor (whep#833)", {
  # The defect, pinned so it is reproducible without a pipeline build: the same
  # 2010 output is worth 100 t on an axis holding the 2000 anchor and 0 t on
  # one that does not. Fixing #833 makes these two agree, and this expectation
  # must then be replaced by an equality against the full-axis answer.
  expect_equal(.processed_axis_value(2005:2010), 0)
})


# -- grouped fao_flag fold (whep#1044) -----------------------------------------

test_that(".fold_fao_flag_by is .fold_fao_flag applied per group", {
  # The grouped fold is written vectorised because the production build folds
  # flags over millions of groups on the way from the pin to the CBS, and a
  # per-group call to the scalar helper is most of what carrying the flag would
  # cost. It has to be the same rule, so pin the equivalence rather than assert
  # it in a comment.
  flags <- tibble::tribble(
    ~key,       ~fao_flag,
    "agree",    "A",
    "agree",    "A",
    "disagree", "A",
    "disagree", "E",
    "single",   "S",
    "with_na",  "I",
    "with_na",  NA_character_,
    "all_na",   NA_character_
  )

  folded <- whep:::.fold_fao_flag_by(flags, "key")
  by_helper <- flags |>
    dplyr::summarise(
      expected = whep:::.fold_fao_flag(fao_flag),
      .by = key
    )
  got <- by_helper |>
    dplyr::left_join(
      tibble::as_tibble(folded),
      by = "key"
    )

  expect_equal(got$fao_flag_folded, got$expected)
  # A group that disagrees, or has no flag at all, is simply absent -- which is
  # what makes the re-join produce NA.
  expect_setequal(folded$key, c("agree", "single", "with_na"))
})

test_that(".fold_fao_flag_by lets an unflagged part block the flag", {
  # whep#1044: summed over production items or sources, an NA part is WHEP's
  # own estimate, so the sum is not the flagged part's measurement.
  flags <- tibble::tribble(
    ~key,      ~fao_flag,
    "agree",   "A",
    "agree",   "A",
    "with_na", "I",
    "with_na", NA_character_,
    "all_na",  NA_character_
  )

  folded <- whep:::.fold_fao_flag_by(flags, "key", unflagged = "blocks")

  expect_equal(folded$key, "agree")
  expect_equal(folded$fao_flag_folded, "A")
  expect_error(
    whep:::.fold_fao_flag_by(flags, "key", unflagged = "worst"),
    class = "rlang_error"
  )
})

test_that(".add_folded_fao_flags never moves a row", {
  # The production build's row order is part of its output, so attaching a
  # provenance column is an update-join rather than a `merge()`, which is free
  # to hand the rows back in another order.
  src <- tibble::tribble(
    ~key, ~fao_flag,
    "c",  "A",
    "b",  "E",
    "a",  "A"
  )
  out <- tibble::tibble(key = c("c", "b", "a"))

  result <- whep:::.add_folded_fao_flags(out, src, "key")

  expect_equal(result$key, c("c", "b", "a"))
  expect_equal(result$fao_flag, c("A", "E", "A"))
})

test_that(".add_folded_fao_flags emits an all-NA column with no flags", {
  out <- tibble::tibble(key = c("a", "b"))
  result <- whep:::.add_folded_fao_flags(
    out,
    tibble::tibble(key = c("a", "b")),
    "key"
  )

  expect_true("fao_flag" %in% names(result))
  expect_true(all(is.na(result$fao_flag)))
})

test_that(".ensure_fao_flag adds the column without touching its input", {
  df <- tibble::tibble(value = 1)
  expect_true("fao_flag" %in% names(whep:::.ensure_fao_flag(df)))
  expect_false("fao_flag" %in% names(df))

  dt <- data.table::data.table(value = 1)
  expect_true("fao_flag" %in% names(whep:::.ensure_fao_flag(dt)))
  expect_false("fao_flag" %in% names(dt))

  # A present column is left exactly as it is, whatever it holds.
  kept <- whep:::.ensure_fao_flag(tibble::tibble(fao_flag = "A"))
  expect_equal(kept$fao_flag, "A")
})

# -- unit-label coercion (whep#1025) -------------------------------------------

# The `faostat-cbs-new` pin was published with the boolean TRUE in the `Unit`
# column of every one of its 127,558 rows, because its producer read the
# FAOSTAT bulk CSV with readr's type guesser and readr parses "t" -- FAO's
# tonnes label -- as a logical. `.normalise_units()` then handed it on as the
# string "TRUE" without noticing, so the unit label of that whole source was
# gone and every unit-keyed guard downstream was inert while looking satisfied.
# `.extract_fao()` now refuses the coerced column instead of normalising it.
.unit_label_fixture <- function(unit) {
  data.table::data.table(
    `Area Code` = 203L,
    Area = "Testland",
    `Item Code` = 2511L,
    Item = "Wheat and products",
    Element = "Production",
    Unit = unit,
    Year = c(2010L, 2011L),
    Value = c(100, 200)
  )
}

.extract_with_unit <- function(unit, alias = "faostat-cbs-new") {
  fixture <- .unit_label_fixture(unit)
  .local_aggregator_crosswalk()
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(fixture)
    }
  )
  whep:::.extract_fao(alias)
}

test_that(".extract_fao aborts on a logical unit column (whep#1025)", {
  expect_error(
    .extract_with_unit(c(TRUE, TRUE)),
    class = "whep_unit_label_coerced"
  )
})

test_that(".extract_fao aborts on a blank or missing unit label", {
  expect_error(
    .extract_with_unit(c("t", NA_character_)),
    class = "whep_unit_label_missing"
  )
  expect_error(
    .extract_with_unit(c("t", "  ")),
    class = "whep_unit_label_missing"
  )
})

test_that(".extract_fao keeps a character unit label", {
  expect_equal(unique(.extract_with_unit(c("t", "t"))$unit), "t")
})

test_that(".assert_unit_labels names the pin it refused", {
  expect_error(
    whep:::.assert_unit_labels(c(TRUE, FALSE), "faostat-cbs-new"),
    "faostat-cbs-new"
  )
})

# -- Note column type (whep#1178) ----------------------------------------------

# The registered `faostat-fbs-new` pin carries `Note` as an all-NA logical --
# readr's type guess on a column FAO ships empty, the same mechanism as the
# `Unit` coercion above. Unlike `Unit` it is annotation, and `.extract_fao()`
# drops it; this pins that down, so the logical type cannot reach a consumer.
.extract_with_note <- function(note) {
  fixture <- .unit_label_fixture(c("t", "t"))
  fixture[, Note := note]
  .local_aggregator_crosswalk()
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(fixture)
    }
  )
  whep:::.extract_fao("faostat-fbs-new")
}

test_that(".extract_fao drops a logical Note and is unaffected by its type", {
  as_logical <- .extract_with_note(NA)
  expect_false("Note" %in% names(as_logical))
  expect_identical(as_logical, .extract_with_note(NA_character_))
})

# whep#834: the yield chain reads `production` over the whole span. `elements`
# must return exactly the rows a full extraction returns for that element,
# including the rice milled/paddy resolution, which is keyed by element.
test_that(".extract_fao elements = keeps exactly the full extraction's rows", {
  fixture <- data.table::data.table(
    `Area Code` = 203L,
    Area = "Testland",
    `Item Code` = c(2511L, 2511L, 2805L, 2807L, 2805L),
    Item = c(
      "Wheat and products",
      "Wheat and products",
      "Rice (Milled Equivalent)",
      "Rice (Paddy Equivalent)",
      "Rice (Milled Equivalent)"
    ),
    Element = c("Production", "Feed", "Production", "Production", "Feed"),
    Unit = "tonnes",
    Year = 2000L,
    Value = c(100, 40, 70, 100, 5)
  )
  .local_aggregator_crosswalk()
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(fixture)
    }
  )

  full <- whep:::.extract_fao("faostat-cbs-new")
  prod <- whep:::.extract_fao("faostat-cbs-new", elements = "production")

  expect_equal(unique(prod$element), "production")
  expect_equal(prod, full[element == "production"])
  # The paddy row is dropped in favour of the milled one either way.
  expect_equal(prod[item_cbs_code == 2807L, value], 70)
})


test_that(".iso3_area_code_bridge and .iso3_to_fao_area_code work under un-fold (#680)", {
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")

  # Live bridge must not abort with whep_ambiguous_iso3_area when 206 and 276
  # are both canonical.
  live <- suppressWarnings(whep:::.iso3_area_code_bridge())
  expect_false(anyDuplicated(live$iso3c) > 0L)
  expect_equal(live$area_code_fao[live$iso3c == "SDN"], 276L)
  expect_equal(live$area_code_fao[live$iso3c == "SSD"], 277L)
  expect_equal(live$area_code_fao[live$iso3c == "ETH"], 238L)

  # Year-aware stamping resolves SDN 2011 -> 206 and SDN 2012 -> 276.
  dt <- data.table::data.table(
    area_code = c("SDN", "SDN", "SSD", "ESP"),
    year = c(2011L, 2012L, 2012L, 2012L),
    value = c(1, 2, 3, 4)
  )
  out <- suppressWarnings(whep:::.iso3_to_fao_area_code(dt))
  out <- out[order(out$value), ]
  expect_equal(out$area_code, c(206L, 276L, 277L, 203L))
})

test_that(".raw_fao_elements maps harmonized elements back to raw FAO names", {
  expect_setequal(
    whep:::.raw_fao_elements("production"),
    c("Production", "production")
  )
  expect_true(all(
    c(
      "Stock Variation",
      "Losses",
      "Residuals",
      "Tourist consumption",
      "Domestic supply quantity"
    ) %in%
      whep:::.raw_fao_elements(c(
        "stock_variation",
        "losses",
        "residuals",
        "tourist_consumption",
        "domestic_supply"
      ))
  ))
})

test_that(".with_read_pushdown scopes pushdown spec and restores on error", {
  seen <- NULL
  testthat::local_mocked_bindings(
    .download_input = function(pin_alias) "dummy.parquet",
    .read_parquet_years = function(
      path,
      years = NULL,
      year_col = "year",
      col_select = NULL,
      row_filter = NULL
    ) {
      seen <<- list(col_select = col_select, row_filter = row_filter)
      tibble::tibble(Year = 2010L, Value = 1)
    }
  )

  whep:::.with_read_pushdown(
    suppressMessages(whep:::.read_input(
      "toy",
      years = 2010L,
      year_col = "Year"
    )),
    col_select = c("Year", "Value"),
    row_filter = list(list(Element = "Production"))
  )
  expect_equal(seen$col_select, c("Year", "Value"))
  expect_equal(seen$row_filter, list(list(Element = "Production")))
  expect_null(whep:::.read_pushdown_env$spec)

  expect_error(
    whep:::.with_read_pushdown(
      cli::cli_abort("boom"),
      col_select = "Year"
    ),
    "boom"
  )
  expect_null(whep:::.read_pushdown_env$spec)
})

test_that(".processed_raw and .correct_processed do not mutate inputs", {
  df <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs,     ~item_cbs_code, ~element,     ~value,
    2010L, "Spain", 203L,       "Soyabeans",   2555L,          "processing", 100,
    2010L, "Spain", 203L,       "Soyabeans",   2555L,          "food",       20,
    2010L, "Spain", 203L,       "Soyabean Oil", 2571L,         "production", 18,
    2010L, "Spain", 203L,       "Soyabean Oil", 2571L,         "food",       12
  )
  eq <- tibble::tibble(
    year = 2010L,
    ProcessedItem = "Soyabeans",
    item_cbs = "Soyabean Oil",
    Product_fraction = 0.2,
    Value_fraction = 0.5
  )
  df_frozen <- serialize(df, NULL)
  eq_frozen <- serialize(eq, NULL)

  raw_proc <- whep:::.processed_raw(df, eq)
  expect_identical(serialize(df, NULL), df_frozen)
  expect_identical(serialize(eq, NULL), eq_frozen)
  expect_equal(nrow(raw_proc), 1L)
  expect_equal(raw_proc$value_proc, 20)

  corr <- whep:::.correct_processed(raw_proc, df)
  expect_identical(serialize(df, NULL), df_frozen)
  expect_equal(corr$value_final, 18)
})

test_that(".aggregate_to_polities sort_by matches setorderv and clears key", {
  dt <- data.table::data.table(
    year = c(2015L, 2014L, 2014L),
    area_code = c(203L, 203L, 203L),
    item_cbs = c(
      "Wheat and products",
      "Wheat and products",
      "Wheat and products"
    ),
    item_cbs_code = c(2511L, 2511L, 2511L),
    element = c("food", "food", "food"),
    unit = c("tonnes", "tonnes", "tonnes"),
    value = c(10, 20, 30),
    fao_flag = c("A", "A", "A")
  )
  ord <- c("year", "area_code", "item_cbs_code", "item_cbs", "element", "unit")
  out_keyby <- whep:::.aggregate_to_polities(
    data.table::copy(dt),
    item_cbs,
    item_cbs_code,
    sort_by = ord
  )
  out_by <- whep:::.aggregate_to_polities(
    data.table::copy(dt),
    item_cbs,
    item_cbs_code
  )
  data.table::setorderv(out_by, ord)
  expect_null(data.table::key(out_keyby))
  expect_identical(out_keyby, out_by)
})

test_that(".filter_years avoids data.table copy for tibbles and preserves attributes", {
  tbl <- tibble::tibble(
    year = c(2005L, 2010L, 2015L),
    value = c(1, 2, 3)
  )
  attr(tbl, "provenance") <- "keep_me"

  # Contiguous full coverage returns the identical object without copying.
  out_all <- whep:::.filter_years(tbl, 2005:2015)
  expect_s3_class(out_all, "tbl_df")
  expect_identical(out_all, tbl)
  expect_identical(
    data.table::address(out_all$value),
    data.table::address(tbl$value)
  )

  # Proper subset keeps tbl_df class and custom attributes.
  out_sub <- whep:::.filter_years(tbl, 2005:2010)
  expect_s3_class(out_sub, "tbl_df")
  expect_false(data.table::is.data.table(out_sub))
  expect_equal(out_sub$year, c(2005L, 2010L))
  expect_identical(attr(out_sub, "provenance"), "keep_me")

  # Non-contiguous subset filters exact requested years only.
  out_gap <- whep:::.filter_years(tbl, c(2005L, 2015L))
  expect_s3_class(out_gap, "tbl_df")
  expect_equal(out_gap$year, c(2005L, 2015L))

  # data.table input still returns data.table.
  dt <- data.table::data.table(
    year = c(2005L, 2010L, 2015L),
    value = c(1, 2, 3)
  )
  out_dt <- whep:::.filter_years(dt, 2005:2010)
  expect_true(data.table::is.data.table(out_dt))
  expect_equal(out_dt$year, c(2005L, 2010L))
})

test_that(".fold_fao_flag_by matches .fold_fao_flag and preserves caller data.table", {
  dt <- data.table::data.table(
    g = c(1L, 1L, 2L, 2L, 3L, 3L, 4L, 4L, 5L),
    fao_flag = c(
      "A",
      "A",
      "A",
      "E",
      "A",
      NA_character_,
      NA_character_,
      NA_character_,
      "I"
    )
  )
  orig <- data.table::copy(dt)

  for (mode in c("ignore", "blocks")) {
    out <- whep:::.fold_fao_flag_by(dt, by_cols = "g", unflagged = mode)
    expect_identical(dt, orig)
    expect_true(data.table::is.data.table(dt))

    ref <- vapply(
      out$g,
      function(gv) {
        xs <- dt$fao_flag[dt$g == gv]
        if (identical(mode, "blocks") && anyNA(xs)) {
          NA_character_
        } else {
          whep:::.fold_fao_flag(xs)
        }
      },
      character(1L)
    )
    expect_identical(out$fao_flag_folded, ref)
  }

  empty_dt <- dt[0L]
  out_empty <- whep:::.fold_fao_flag_by(empty_dt, by_cols = "g")
  expect_equal(nrow(out_empty), 0L)
  expect_identical(names(out_empty), c("g", "fao_flag_folded"))

  all_na <- data.table::data.table(
    g = c(1L, 1L, 2L),
    fao_flag = c(NA_character_, NA_character_, NA_character_)
  )
  out_na <- whep:::.fold_fao_flag_by(
    all_na,
    by_cols = "g",
    unflagged = "ignore"
  )
  expect_true(all(is.na(out_na$fao_flag_folded)))
})

test_that(".harmonize_element_names, .normalise_units, .rice_source_is_paddy handle fast paths", {
  dt_el <- data.table::data.table(
    element = c("Production", "Domestic supply quantity", "Seed", "Other")
  )
  out_el <- whep:::.harmonize_element_names(dt_el)
  expect_identical(
    out_el$element,
    c("production", "domestic_supply", "seed", "Other")
  )
  expect_equal(nrow(whep:::.harmonize_element_names(dt_el[0L])), 0L)

  dt_noop <- data.table::data.table(
    unit = c("tonnes", "ha"),
    value = c(10, 20)
  )
  out_noop <- whep:::.normalise_units(data.table::copy(dt_noop))
  expect_identical(out_noop, dt_noop)

  dt_scale <- data.table::data.table(
    unit = c("1000 t", "1000 tonnes", "1000 US$", "ha"),
    value = c(2, 3, 4, 5)
  )
  out_scale <- whep:::.normalise_units(dt_scale)
  expect_equal(out_scale$value, c(2000, 3000, 4, 5))
  expect_identical(out_scale$unit, c("tonnes", "tonnes", "kdollars", "ha"))

  srcs <- c("FAOSTAT_prod", "EuropeAgriDB", "historical_x", "LUH2_cropland", NA)
  expect_identical(
    whep:::.rice_source_is_paddy(srcs),
    c(TRUE, FALSE, TRUE, TRUE, FALSE)
  )
  expect_identical(whep:::.rice_source_is_paddy(character()), logical())
})

test_that(".correct_processed does not mutate caller data.table", {
  proc <- data.table::data.table(
    year = 2010L,
    area = "Spain",
    area_code = 203L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Soyabean Oil",
    item_cbs_code = 2571L,
    element = "production",
    value_proc = 100
  )
  orig <- data.table::copy(proc)
  cbs <- tibble::tibble(
    year = 2010L,
    area = "Spain",
    area_code = 203L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Soyabeans",
    item_cbs_code = 2555L,
    element = "processing",
    value = 500
  )
  out <- whep:::.correct_processed(proc, cbs)
  expect_identical(proc, orig)
  expect_true(data.table::is.data.table(proc))
  expect_true(data.table::is.data.table(out))
})

test_that(".aggregate_to_polities singleton fast path matches grouped output and preserves caller data.table", {
  .local_aggregator_crosswalk()

  # All rows mapped (did_subset = FALSE), unique keys, NA double & integer
  # values, mixed and all-NA flags, and sort_by ordering.
  dt_dbl <- data.table::data.table(
    area_code = c(203L, 203L, 203L),
    year = c(2015L, 2010L, 2012L),
    element = c("production", "production", "production"),
    unit = c("t", "t", "t"),
    item_prod_code = c("15", "15", "56"),
    item_prod = c("Wheat", "Wheat", "Maize"),
    value = c(100, NA_real_, 250),
    fao_flag = c("A", NA_character_, "E")
  )
  orig_dbl <- data.table::copy(dt_dbl)

  ord <- c(
    "year",
    "area_code",
    "item_prod_code",
    "item_prod",
    "element",
    "unit"
  )
  out_s <- whep:::.aggregate_to_polities(
    dt_dbl,
    item_prod_code,
    item_prod,
    sort_by = ord
  )
  expect_identical(dt_dbl, orig_dbl)
  expect_null(data.table::key(out_s))
  expect_equal(out_s$year, c(2010L, 2012L, 2015L))
  expect_equal(out_s$value, c(0, 250, 100))
  expect_identical(out_s$fao_flag, c(NA_character_, "E", "A"))

  # Mutating the returned data.table must never alias caller's vectors or
  # alias `area` against `reporting_polity_name`.
  data.table::set(out_s, i = 1L, j = "value", value = -999)
  data.table::set(out_s, i = 1L, j = "area", value = "Mutated")
  expect_identical(dt_dbl, orig_dbl)
  expect_identical(out_s$reporting_polity_name[[1L]], "Testland")

  # Integer values with NA + unmapped area (did_subset = TRUE) + all-NA flags.
  dt_int <- data.table::data.table(
    area_code = c(203L, 203L, 99999L),
    year = c(2010L, 2011L, 2010L),
    element = c("production", "production", "production"),
    unit = c("t", "t", "t"),
    item_prod_code = c("15", "15", "15"),
    item_prod = c("Wheat", "Wheat", "Wheat"),
    value = c(10L, NA_integer_, 5L),
    fao_flag = c(NA, NA, NA)
  )
  out_int <- whep:::.aggregate_to_polities(dt_int, item_prod_code, item_prod)
  expect_identical(out_int$value, c(10L, 0L))
  expect_identical(out_int$fao_flag, c(NA_character_, NA_character_))

  # Singleton output matches duplicate-key grouped path schema & values.
  dt_dup <- rbind(
    dt_dbl,
    data.table::data.table(
      area_code = 203L,
      year = 2015L,
      element = "production",
      unit = "t",
      item_prod_code = "15",
      item_prod = "Wheat",
      value = 0,
      fao_flag = "A"
    )
  )
  out_dup <- whep:::.aggregate_to_polities(
    dt_dup,
    item_prod_code,
    item_prod,
    sort_by = ord
  )
  out_s2 <- whep:::.aggregate_to_polities(
    dt_dbl,
    item_prod_code,
    item_prod,
    sort_by = ord
  )
  expect_identical(out_s2, out_dup)
})
