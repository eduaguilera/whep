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

# ---- Hardened offline invariants and edge cases ------------------------------

testthat::test_that(".detect_year_col and .filter_years uphold priority, edge, and provenance contracts", {
  # Priority order: year > Year > year_code > Year.Code
  testthat::expect_identical(
    whep:::.detect_year_col(tibble::tibble(
      Year.Code = 1L,
      year_code = 1L,
      Year = 1L,
      year = 1L
    )),
    "year"
  )
  testthat::expect_identical(
    whep:::.detect_year_col(tibble::tibble(
      Year.Code = 1L,
      year_code = 1L,
      Year = 1L
    )),
    "Year"
  )
  testthat::expect_identical(
    whep:::.detect_year_col(tibble::tibble(Year.Code = 1L, year_code = 1L)),
    "year_code"
  )
  testthat::expect_identical(
    whep:::.detect_year_col(tibble::tibble(Year.Code = 1L)),
    "Year.Code"
  )
  testthat::expect_error(
    whep:::.detect_year_col(tibble::tibble(x = 1L)),
    "Could not find a year column"
  )

  # NULL years returns exact input unchanged
  tbl <- tibble::tibble(year = c(2000L, NA_integer_, 2001L, 2002L), v = 1:4)
  testthat::expect_identical(whep:::.filter_years(tbl, NULL), tbl)

  # NA rows in df$year are dropped under both contiguous and gapped requests
  c_out <- whep:::.filter_years(tbl, 2000L:2002L)
  g_out <- whep:::.filter_years(tbl, c(2002L, 2000L, 2002L))
  testthat::expect_identical(c_out$year, c(2000L, 2001L, 2002L))
  testthat::expect_identical(g_out$year, c(2000L, 2002L))

  # Single-year and out-of-range filters preserve class on tibble and data.table
  testthat::expect_identical(
    whep:::.filter_years(tbl, 2001L)$v,
    3L
  )
  testthat::expect_identical(nrow(whep:::.filter_years(tbl, 1999L)), 0L)
  tbl0 <- tbl[0L, ]
  testthat::expect_s3_class(whep:::.filter_years(tbl0, 2000L:2002L), "tbl_df")
  dt0 <- data.table::as.data.table(tbl0)
  testthat::expect_true(data.table::is.data.table(
    whep:::.filter_years(dt0, 2000L:2002L)
  ))

  # Restricted provenance survives subsetting in .filter_years
  tbl_r <- whep::whep_carry_access(
    tbl,
    tibble::tibble(data_access = "restricted")
  )
  sub_r <- whep:::.filter_years(tbl_r, c(2000L, 2002L))
  testthat::expect_identical(whep::whep_data_access(sub_r), "restricted")
  testthat::expect_identical(sub_r$year, c(2000L, 2002L))
})

testthat::test_that(".iso3_to_fao_area_code preserves row counts across yearless, unknown, and empty inputs", {
  # Yearless branch (has_year == FALSE) resolves canonical ISO3 codes
  dt_noyr <- data.table::data.table(
    area_code = c("ESP", "ETH", "ZZZ", NA_character_),
    value = c(10, 20, 30, 40)
  )
  out_noyr <- whep:::.iso3_to_fao_area_code(data.table::copy(dt_noyr))
  out_noyr <- out_noyr[order(out_noyr$value), ]
  testthat::expect_identical(nrow(out_noyr), nrow(dt_noyr))
  testthat::expect_identical(
    out_noyr$area_code,
    c(203L, 238L, NA_integer_, NA_integer_)
  )
  testthat::expect_equal(out_noyr$value, c(10, 20, 30, 40))

  # Year-aware branch keeps unknown / NA ISO3 as NA_integer_ without dropping
  dt_yr <- data.table::data.table(
    area_code = c("ESP", "ZZZ", NA_character_),
    year = c(2015L, 2015L, 2015L),
    value = c(1, 2, 3)
  )
  out_yr <- whep:::.iso3_to_fao_area_code(data.table::copy(dt_yr))
  out_yr <- out_yr[order(out_yr$value), ]
  testthat::expect_identical(nrow(out_yr), 3L)
  testthat::expect_identical(
    out_yr$area_code,
    c(203L, NA_integer_, NA_integer_)
  )

  # Zero-row inputs (with and without year) return typed 0-row data.tables
  dt0_yr <- data.table::data.table(
    area_code = character(),
    year = integer(),
    value = double()
  )
  dt0_noyr <- data.table::data.table(area_code = character(), value = double())
  out0_yr <- whep:::.iso3_to_fao_area_code(dt0_yr)
  out0_noyr <- whep:::.iso3_to_fao_area_code(dt0_noyr)
  testthat::expect_identical(nrow(out0_yr), 0L)
  testthat::expect_true("area_code" %in% names(out0_yr))
  testthat::expect_identical(nrow(out0_noyr), 0L)
  testthat::expect_true("area_code" %in% names(out0_noyr))
})

testthat::test_that(".harmonize_element_names and .raw_fao_elements satisfy full round-trip and idempotence", {
  lookup <- whep:::.fao_element_lookup()
  raw_names <- names(lookup)
  canon_names <- unname(lookup)

  # Every entry in lookup maps cleanly and round-trips through .raw_fao_elements
  dt_all <- data.table::data.table(
    element = c(raw_names, "Processed", NA_character_)
  )
  out_all <- whep:::.harmonize_element_names(dt_all)
  testthat::expect_identical(
    out_all$element,
    c(canon_names, "Processed", NA_character_)
  )
  # Idempotence: second pass is a strict no-op
  out_twice <- whep:::.harmonize_element_names(data.table::copy(out_all))
  testthat::expect_identical(out_twice, out_all)

  for (i in seq_along(raw_names)) {
    raw_set <- whep:::.raw_fao_elements(canon_names[[i]])
    testthat::expect_true(raw_names[[i]] %in% raw_set)
    testthat::expect_true(canon_names[[i]] %in% raw_set)
  }

  # Factor element column converts to character cleanly
  dt_fac <- data.table::data.table(
    element = factor(c("Import Quantity", "Import quantity", "Feed"))
  )
  out_fac <- whep:::.harmonize_element_names(dt_fac)
  testthat::expect_type(out_fac$element, "character")
  testthat::expect_identical(out_fac$element, c("import", "import", "feed"))
})

testthat::test_that(".assert_unit_labels and .normalise_units handle coercion, overflow, factors, and idempotence", {
  # .assert_unit_labels edge cases
  testthat::expect_no_error(whep:::.assert_unit_labels(character(0L), "pin"))
  testthat::expect_error(
    whep:::.assert_unit_labels(logical(0L), "pin"),
    class = "whep_unit_label_coerced"
  )
  testthat::expect_error(
    whep:::.assert_unit_labels(c("t", "\t\n "), "pin"),
    class = "whep_unit_label_missing"
  )
  testthat::expect_no_error(
    whep:::.assert_unit_labels(factor(c("t", "ha")), "pin")
  )
  testthat::expect_error(
    whep:::.assert_unit_labels(factor(c("t", "")), "pin"),
    class = "whep_unit_label_missing"
  )

  # Integer value promotion avoids 32-bit overflow (3,000,000 * 1,000 = 3e9)
  dt_int <- data.table::data.table(
    unit = c("1000 t", "1000 tonnes", "1000 US$"),
    value = c(3000000L, -5L, 42L)
  )
  out_int <- whep:::.normalise_units(dt_int)
  testthat::expect_type(out_int$value, "double")
  testthat::expect_equal(out_int$value, c(3e9, -5000, 42))
  testthat::expect_identical(out_int$unit, c("tonnes", "tonnes", "kdollars"))

  # Idempotence: second pass leaves scaled values & units untouched
  out_twice <- whep:::.normalise_units(data.table::copy(out_int))
  testthat::expect_identical(out_twice, out_int)

  # Factor unit, NA unit, NA value, and 0-row non-character unit
  dt_mix <- data.table::data.table(
    unit = factor(c("1000 t", NA_character_, "ha")),
    value = c(NA_real_, 7, 10)
  )
  out_mix <- whep:::.normalise_units(dt_mix)
  testthat::expect_type(out_mix$unit, "character")
  testthat::expect_identical(out_mix$unit, c("tonnes", NA_character_, "ha"))
  testthat::expect_true(is.na(out_mix$value[[1L]]))
  testthat::expect_equal(out_mix$value[2L:3L], c(7, 10))

  dt_empty_fac <- data.table::data.table(unit = factor(), value = double())
  out_empty <- whep:::.normalise_units(dt_empty_fac)
  testthat::expect_type(out_empty$unit, "character")
  testthat::expect_identical(nrow(out_empty), 0L)
})

testthat::test_that(".fix_item_codes and rice helpers enforce paddy conversion, dedup, and code remapping", {
  # .paddy_rice_names vintage dispatch
  testthat::expect_identical(
    whep:::.paddy_rice_names("labelled"),
    c("Rice, paddy", "Rice (Paddy Equivalent)")
  )
  testthat::expect_true(
    "Rice and products" %in% whep:::.paddy_rice_names("faostat")
  )
  testthat::expect_error(
    whep:::.paddy_rice_names("unknown"),
    class = "rlang_error"
  )

  # .rice_source_is_paddy covers all explicit sources, prefixes, tags, & factors
  paddy_srcs <- c(
    whep:::.paddy_rice_sources(),
    "imputed_yield_spline",
    "historical_custom",
    "LUH2_SSM_v1",
    "LUH2_polity_SSM_v2",
    "SSM_backcast",
    "FAOSTAT_prod:yield_spike_replaced"
  )
  testthat::expect_true(all(whep:::.rice_source_is_paddy(paddy_srcs)))
  testthat::expect_true(all(whep:::.rice_source_is_paddy(factor(paddy_srcs))))
  testthat::expect_identical(
    whep:::.rice_source_is_paddy(c("FAOSTAT_FBS_Old", "other", NA_character_)),
    c(FALSE, FALSE, FALSE)
  )

  # Combined dedup (milled wins over paddy on same key), paddy-only scaling,
  # paddy_by_source, Groundnuts (2820 -> 2552), and Meat Meal (2749 -> 2112)
  rate <- whep:::.rice_milled_extraction_rate()
  dt_rice <- data.table::data.table(
    year = c(2010L, 2010L, 2011L, 2012L, 2012L, 2010L, 2010L),
    area_code = rep(203L, 7L),
    area = rep("Spain", 7L),
    item_cbs_code = c(2805L, 2804L, 2807L, 2807L, 2807L, 2820L, 2749L),
    item_cbs = c(
      "Rice (Milled Equivalent)",
      "Rice (Paddy Equivalent)",
      "Rice, paddy",
      "Rice and products",
      "Rice and products",
      "Groundnuts (in shell)",
      "Meat Meal"
    ),
    element = rep("production", 7L),
    unit = rep("tonnes", 7L),
    source = c(
      "FAOSTAT_CBS",
      "FAOSTAT_CBS",
      "FAOSTAT_CBS",
      "FAOSTAT_prod",
      "FAOSTAT_FBS_Old",
      "FAOSTAT_CBS",
      "FAOSTAT_CBS"
    ),
    value = c(67, 100, 200, 100, 50, 80, 30)
  )
  out_rice <- whep:::.fix_item_codes(
    data.table::copy(dt_rice),
    paddy_by_source = TRUE
  )
  # Row 2 (paddy duplicate of 2010 milled row 1) is dropped -> 6 rows remain
  testthat::expect_identical(nrow(out_rice), 6L)
  testthat::expect_identical(
    out_rice$item_cbs_code,
    c(2807L, 2807L, 2807L, 2807L, 2552L, 2112L)
  )
  testthat::expect_identical(
    out_rice$item_cbs,
    c(
      "Rice and products",
      "Rice and products",
      "Rice and products",
      "Rice and products",
      "Groundnuts",
      "Meat Meal"
    )
  )
  testthat::expect_equal(
    out_rice$value,
    c(67, 200 * rate, 100 * rate, 50, 80, 30),
    tolerance = 1e-12
  )

  # Idempotence under default labelled vintage (paddy_by_source = FALSE)
  out_idem <- whep:::.fix_item_codes(data.table::copy(out_rice))
  testthat::expect_identical(out_idem, out_rice)

  # Preserves double storage mode on item_cbs_code and handles absent value/item
  dt_dbl_code <- data.table::data.table(item_cbs_code = c(2820, 2749))
  out_dbl_code <- whep:::.fix_item_codes(dt_dbl_code)
  testthat::expect_type(out_dbl_code$item_cbs_code, "double")
  testthat::expect_equal(out_dbl_code$item_cbs_code, c(2552, 2112))

  # Zero-row data.table returns 0 rows cleanly
  testthat::expect_identical(nrow(whep:::.fix_item_codes(dt_rice[0L])), 0L)
})

testthat::test_that("flag encoders, multi-column flag folding, and .aggregate_to_polities cover edge cases", {
  # .dt_encode_flag + .dt_decode_flag round-trip across edge patterns
  enc_empty <- whep:::.dt_encode_flag(c(NA_character_, NA_character_))
  testthat::expect_length(enc_empty$vocab, 0L)
  testthat::expect_identical(
    whep:::.dt_decode_flag(integer(2L), integer(2L), enc_empty$vocab),
    c(NA_character_, NA_character_)
  )
  enc <- whep:::.dt_encode_flag(c("A", NA_character_, "E", "A"))
  testthat::expect_identical(enc$vocab, c("A", "E"))
  # Agreeing group (A + NA): min(lo) = 1, max(hi) = 1 -> "A"
  # Disagreeing group (A + E): min(lo) = 1, max(hi) = 2 -> NA
  # All-NA group: min(lo) = int_max, max(hi) = 0 -> NA
  testthat::expect_identical(
    whep:::.dt_decode_flag(
      c(min(enc$lo[1L:2L]), min(enc$lo[c(1L, 3L)]), enc$lo[2L]),
      c(max(enc$hi[1L:2L]), max(enc$hi[c(1L, 3L)]), enc$hi[2L]),
      enc$vocab
    ),
    c("A", NA_character_, NA_character_)
  )

  # Multi-column by_cols, factor flags, and multiple flag_cols in .add_folded_fao_flags
  src_multi <- tibble::tribble(
    ~year, ~area_code, ~fao_flag, ~flag_b,
    2010L,       203L, "A",       "X",
    2010L,       203L, "A",       "Y",
    2011L,       203L, "E",       "Z",
    2011L,       203L, NA_character_, "Z"
  ) |>
    dplyr::mutate(fao_flag = factor(.data$fao_flag))
  out_multi <- tibble::tibble(year = c(2011L, 2010L), area_code = c(203L, 203L))
  res_multi <- whep:::.add_folded_fao_flags(
    out_multi,
    src_multi,
    by_cols = c("year", "area_code"),
    flag_cols = c("fao_flag", "flag_b", "absent_flag")
  )
  # Row order preserved exactly (2011 then 2010)
  testthat::expect_identical(res_multi$year, c(2011L, 2010L))
  testthat::expect_identical(res_multi$fao_flag, c("E", "A"))
  testthat::expect_identical(res_multi$flag_b, c("Z", NA_character_))
  testthat::expect_true(all(is.na(res_multi$absent_flag)))

  # .aggregate_to_polities: 0-row (with & without flag), all-unmapped, and
  # grouped all-NA flag alongside flagged group + mass conservation
  .local_aggregator_crosswalk()
  dt0_flag <- data.table::data.table(
    area_code = integer(),
    year = integer(),
    element = character(),
    unit = character(),
    item_cbs_code = integer(),
    value = double(),
    fao_flag = character()
  )
  agg0_f <- whep:::.aggregate_to_polities(dt0_flag, item_cbs_code)
  testthat::expect_identical(nrow(agg0_f), 0L)
  testthat::expect_true("fao_flag" %in% names(agg0_f))

  dt0_noflag <- dt0_flag[, -"fao_flag"]
  agg0_nf <- whep:::.aggregate_to_polities(dt0_noflag, item_cbs_code)
  testthat::expect_identical(nrow(agg0_nf), 0L)
  testthat::expect_false("fao_flag" %in% names(agg0_nf))

  dt_unmap <- data.table::data.table(
    area_code = 99999L,
    year = 2000L,
    element = "production",
    unit = "tonnes",
    item_cbs_code = 2511L,
    value = 50
  )
  testthat::expect_identical(
    nrow(whep:::.aggregate_to_polities(dt_unmap, item_cbs_code)),
    0L
  )

  # Duplicate groups: one with all-NA flags + NA values, one with agreeing flags
  dt_grp <- data.table::data.table(
    area_code = rep(203L, 4L),
    year = c(2000L, 2000L, 2001L, 2001L),
    element = rep("production", 4L),
    unit = rep("tonnes", 4L),
    item_cbs_code = rep(2511L, 4L),
    value = c(NA_real_, NA_real_, 120, 80),
    fao_flag = c(NA_character_, NA_character_, "A", NA_character_)
  )
  agg_grp <- whep:::.aggregate_to_polities(dt_grp, item_cbs_code)
  agg_grp <- agg_grp[order(agg_grp$year), ]
  testthat::expect_equal(agg_grp$value, c(0, 200))
  testthat::expect_identical(agg_grp$fao_flag, c(NA_character_, "A"))
  testthat::expect_equal(sum(agg_grp$value), sum(dt_grp$value, na.rm = TRUE))
})

testthat::test_that(".extract_fao, .extract_cb, and .read_input uphold schema, filtering, and stock-sign contracts", {
  .local_aggregator_crosswalk()

  # 1. Zero-row raw input returns typed 0-row tables with intact attributes
  raw0 <- data.table::data.table(
    `Area Code` = integer(),
    Area = character(),
    `Item Code` = integer(),
    Item = character(),
    Element = character(),
    Unit = character(),
    Year = integer(),
    Value = double(),
    Flag = character()
  )
  testthat::with_mocked_bindings(
    {
      ef0 <- whep:::.extract_fao("faostat-fbs-new")
      ec0 <- whep:::.extract_cb("faostat-fbs-new")
      testthat::expect_identical(nrow(ef0), 0L)
      testthat::expect_identical(nrow(ec0), 0L)
      testthat::expect_identical(
        attr(ef0, "stock_convention"),
        "addition_positive"
      )
      testthat::expect_identical(
        attr(ec0, "stock_convention"),
        "addition_positive"
      )
      testthat::expect_identical(nrow(attr(ef0, "source_accounts")), 0L)
      testthat::expect_identical(
        attr(ec0, "cbs_extract_query")$pin_alias,
        "faostat-fbs-new"
      )
      testthat::expect_true(attr(ec0, "cbs_extract_query")$all_years)
    },
    .read_input = function(...) data.table::copy(raw0),
    .package = "whep"
  )

  # 2. item_codes filter, keep_elements = "Processed", and stock sign normalization
  raw_mix <- tibble::tribble(
    ~`Area Code`, ~Area,      ~`Item Code`, ~Item,                ~Element,          ~Unit,    ~Year, ~Value, ~Flag,
    203L,         "Testland", 2511L,        "Wheat and products", "Production",      "1000 t", 2010L, 10,     "A",
    203L,         "Testland", 2511L,        "Wheat and products", "Stock Variation", "1000 t", 2010L, -3,     "E",
    203L,         "Testland", 2511L,        "Wheat and products", "Processed",       "1000 t", 2010L, 4,      "I",
    203L,         "Testland", 2514L,        "Maize and products", "Production",      "1000 t", 2010L, 20,     "A"
  ) |>
    data.table::as.data.table()

  seen <- new.env(parent = emptyenv())
  testthat::with_mocked_bindings(
    {
      ef_old <- whep:::.extract_fao(
        "faostat-fbs-old",
        years = 2010L,
        keep_elements = "Processed",
        item_codes = 2511L
      )
      ec_old <- whep:::.extract_cb(
        "faostat-fbs-old",
        years = 2010L,
        elements = c("production", "stock_variation"),
        item_codes = 2511L
      )
      # Old FBS stock variation (-3 kt) flips sign to +3000 t addition_positive
      testthat::expect_identical(unique(ef_old$item_cbs_code), 2511L)
      testthat::expect_setequal(
        ef_old$element,
        c("production", "stock_variation", "Processed")
      )
      testthat::expect_equal(
        ef_old[element == "stock_variation", value],
        3000
      )
      testthat::expect_equal(
        ef_old[element == "production", value],
        10000
      )
      # source_accounts retains pre-normalised source sign (-3) and unit (1000 t)
      sa <- attr(ef_old, "source_accounts")
      testthat::expect_equal(
        sa$source_value[sa$source_element == "Stock Variation"],
        -3
      )
      testthat::expect_identical(
        sa$source_unit[sa$source_element == "Stock Variation"],
        "1000 t"
      )
      # cbs_extract_query records exact query metadata
      q <- attr(ec_old, "cbs_extract_query")
      testthat::expect_false(q$all_years)
      testthat::expect_identical(q$years, 2010L)
      testthat::expect_identical(q$elements, c("production", "stock_variation"))
    },
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      seen$spec <- whep:::.read_pushdown_env$spec
      data.table::copy(raw_mix)
    },
    .package = "whep"
  )
  # Pushdown included Item Code filter
  testthat::expect_equal(seen$spec$row_filter[[2L]][["Item Code"]], 2511)

  # 3. .read_input parquet pushdown: year_col NULL suppresses year pushdown,
  #    and restricted path attribute marks returned data.table
  calls <- new.env(parent = emptyenv())
  pq_path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(
    tibble::tibble(Year = 2010L:2012L, Value = 1:3),
    pq_path
  )
  attr(pq_path, "data_access") <- "restricted"
  testthat::with_mocked_bindings(
    {
      dt_nocol <- suppressMessages(
        whep:::.read_input("toy", years = 2010L, year_col = NULL)
      )
      testthat::expect_true(data.table::is.data.table(dt_nocol))
      testthat::expect_identical(nrow(dt_nocol), 3L)
      testthat::expect_identical(whep::whep_data_access(dt_nocol), "restricted")

      dt_col <- suppressMessages(
        whep:::.read_input("toy", years = 2011L, year_col = "Year")
      )
      testthat::expect_identical(nrow(dt_col), 1L)
      testthat::expect_identical(dt_col$Year, 2011L)
      testthat::expect_identical(whep::whep_data_access(dt_col), "restricted")
    },
    .download_input = function(pin_alias) {
      calls$alias <- pin_alias
      pq_path
    },
    .package = "whep"
  )
  testthat::expect_identical(calls$alias, "toy")
})

testthat::test_that(".processed_raw and .correct_processed enforce scaling, clamping, and empty invariants", {
  # 1. Yearless cb_processing_eq joins across all years and drops NA fractions
  df_proc <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs,   ~element,     ~value,
    2009L, "Spain", 203L,       "Soyabeans", "processing", 100,
    2010L, "Spain", 203L,       "Soyabeans", "processing", 200,
    2010L, "Spain", 203L,       "Soyabeans", "food",        50
  )
  eq_noyr <- tibble::tribble(
    ~ProcessedItem, ~item_cbs,      ~Product_fraction, ~Value_fraction,
    "Soyabeans",    "Soyabean Oil", 0.2,               0.5,
    "Soyabeans",    "Ignored",      NA_real_,          0.5
  )
  raw_p <- whep:::.processed_raw(df_proc, eq_noyr)
  testthat::expect_identical(nrow(raw_p), 2L)
  testthat::expect_false("Value_fraction" %in% names(raw_p))
  testthat::expect_true(all(raw_p$element == "production"))
  testthat::expect_equal(raw_p$value_proc[order(raw_p$year)], c(20, 40))

  # Zero processing rows yields 0-row output cleanly
  raw_none <- whep:::.processed_raw(
    dplyr::filter(df_proc, .data$element == "food"),
    eq_noyr
  )
  testthat::expect_identical(nrow(raw_none), 0L)

  # 2. .correct_processed: Original scaling unclamped; interpolated clamped to
  #    [0.2, 5]; scaling_raw == 0 treated as NA; no_data_products -> scaling = 1
  req_item <- whep::cb_processing$item_cbs[
    !is.na(whep::cb_processing$Required) & whep::cb_processing$Required > 0
  ][[1L]]
  proc_in <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs,     ~element,     ~value_proc,
    # High original ratio (10) in 2010 -> carried to 2011 & clamped to 5
    2010L, "Spain", 203L,       "CustomHigh",  "production", 10,
    2011L, "Spain", 203L,       "CustomHigh",  "production", 10,
    # Low original ratio (0.05) in 2010 -> carried to 2011 & clamped to 0.2
    2010L, "Spain", 203L,       "CustomLow",   "production", 100,
    2011L, "Spain", 203L,       "CustomLow",   "production", 100,
    # Observed 0 in 2011 (scaling_raw == 0 -> NA) interpolates from 2010 & 2012
    2010L, "Spain", 203L,       "CustomZero",  "production", 100,
    2011L, "Spain", 203L,       "CustomZero",  "production", 100,
    2012L, "Spain", 203L,       "CustomZero",  "production", 100,
    # No anchor at all: Required item -> scaling 1; no_data_products -> 1; else 0
    2010L, "Spain", 203L,       req_item,      "production", 50,
    2010L, "Spain", 203L,       "NoDataProd",  "production", 50,
    2010L, "Spain", 203L,       "Unanchored",  "production", 50
  )
  cbs_in <- tibble::tribble(
    ~year, ~area_code, ~item_cbs,    ~element,     ~value,
    2010L, 203L,       "CustomHigh", "production", 100,
    2010L, 203L,       "CustomLow",  "production", 5,
    2010L, 203L,       "CustomZero", "production", 100,
    2011L, 203L,       "CustomZero", "production", 0,
    2012L, 203L,       "CustomZero", "production", 300
  )
  corr <- whep:::.correct_processed(
    proc_in,
    cbs_in,
    no_data_products = "NoDataProd"
  )
  get_scale <- function(it, yr) {
    corr[item_cbs == it & year == yr, scaling]
  }
  # Original ratios kept verbatim; extrapolated clamped to [0.2, 5]
  testthat::expect_equal(get_scale("CustomHigh", 2010L), 10)
  testthat::expect_equal(get_scale("CustomHigh", 2011L), 5)
  testthat::expect_equal(get_scale("CustomLow", 2010L), 0.05)
  testthat::expect_equal(get_scale("CustomLow", 2011L), 0.2)
  # Observed 0 at 2011 was cleared to NA and linearly filled to midpoint 2.0
  testthat::expect_equal(get_scale("CustomZero", 2011L), 2.0)
  # Unanchored items follow Required / no_data_products / default-0 rules
  testthat::expect_equal(get_scale(req_item, 2010L), 1)
  testthat::expect_equal(get_scale("NoDataProd", 2010L), 1)
  testthat::expect_equal(get_scale("Unanchored", 2010L), 0)
  testthat::expect_equal(corr$value_final, corr$value_proc * corr$scaling)

  # 3. Zero-row processed_df returns 0-row data.table cleanly
  corr0 <- whep:::.correct_processed(proc_in[0L, ], cbs_in)
  testthat::expect_true(data.table::is.data.table(corr0))
  testthat::expect_identical(nrow(corr0), 0L)
  testthat::expect_true("value_final" %in% names(corr0))
})

testthat::test_that(".supply_sides_agree, .test_cbs, and .untest_cbs satisfy balance and pivot invariants", {
  # 1. .supply_sides_agree tolerance boundary, scale invariance, and NA/Inf
  testthat::expect_true(whep:::.supply_sides_agree(0, 0, 0, 0, 0))
  testthat::expect_true(whep:::.supply_sides_agree(100, 20, 10, 5, 105))
  for (s in c(1e-3, 1, 1e6, 1e12)) {
    # Within 1e-12 relative noise -> agrees; above 1e-7 relative -> disagrees
    testthat::expect_true(
      whep:::.supply_sides_agree(s, 0, 0, 0, s * (1 + 1e-12))
    )
    testthat::expect_false(
      whep:::.supply_sides_agree(s, 0, 0, 0, s * (1 + 1e-7))
    )
  }
  testthat::expect_true(is.na(whep:::.supply_sides_agree(NA, 0, 0, 0, 0)))
  testthat::expect_true(is.na(whep:::.supply_sides_agree(Inf, 0, 0, 0, Inf)))

  # 2. .test_cbs scoring invariants across Single (balanced / destiny-gap /
  #    supply-gap) and Multi_type items, plus round-trip via .untest_cbs
  multi_code <- whep::primary_double |>
    dplyr::filter(is.na(.data$Item_area)) |>
    dplyr::inner_join(whep::items_prod_full, by = "item_prod") |>
    dplyr::filter(!is.na(.data$item_cbs_code)) |>
    dplyr::pull("item_cbs_code") |>
    utils::head(1L)

  long_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    # Single, balanced: supply=100, ds=100, food+feed=100
    2010L, "ESP-1800-2025", 2511L,          "production",      110,
    2010L, "ESP-1800-2025", 2511L,          "import",          20,
    2010L, "ESP-1800-2025", 2511L,          "export",          25,
    2010L, "ESP-1800-2025", 2511L,          "stock_variation", 5,
    2010L, "ESP-1800-2025", 2511L,          "domestic_supply", 100,
    2010L, "ESP-1800-2025", 2511L,          "food",            70,
    2010L, "ESP-1800-2025", 2511L,          "feed",            30,
    # Single, supply agrees (100==100) but destinies short (food=80)
    2011L, "ESP-1800-2025", 2511L,          "production",      100,
    2011L, "ESP-1800-2025", 2511L,          "domestic_supply", 100,
    2011L, "ESP-1800-2025", 2511L,          "food",            80,
    # Single, supply disagrees (100 != 90)
    2012L, "ESP-1800-2025", 2511L,          "production",      100,
    2012L, "ESP-1800-2025", 2511L,          "domestic_supply", 90,
    2012L, "ESP-1800-2025", 2511L,          "food",            90,
    # Multi-type item: supply agrees (100==100), balance != 0 -> check TRUE, none
    2010L, "ESP-1800-2025", multi_code,     "production",      100,
    2010L, "ESP-1800-2025", multi_code,     "domestic_supply", 100,
    2010L, "ESP-1800-2025", multi_code,     "food",            60
  )
  tbl_snap <- serialize(long_tbl, NULL)
  scored <- whep:::.test_cbs(long_tbl)
  testthat::expect_identical(serialize(long_tbl, NULL), tbl_snap)

  r2010 <- scored[year == 2010L & item_cbs_code == 2511L]
  testthat::expect_equal(r2010$balance, 0)
  testthat::expect_equal(r2010$balance2, 0)
  testthat::expect_equal(r2010$ds_destinies, 0)
  testthat::expect_identical(r2010$multi_type, "Single")
  testthat::expect_identical(r2010$destiny_replacement, "default_prone")
  testthat::expect_true(r2010$check)

  r2011 <- scored[year == 2011L & item_cbs_code == 2511L]
  testthat::expect_equal(r2011$balance, 20)
  testthat::expect_equal(r2011$balance2, 0)
  testthat::expect_identical(r2011$destiny_replacement, "default_prone")
  testthat::expect_false(r2011$check)

  r2012 <- scored[year == 2012L & item_cbs_code == 2511L]
  testthat::expect_equal(r2012$balance2, 10)
  testthat::expect_identical(r2012$destiny_replacement, "none")
  testthat::expect_false(r2012$check)

  rmulti <- scored[year == 2010L & item_cbs_code == multi_code]
  testthat::expect_false(identical(rmulti$multi_type, "Single"))
  testthat::expect_identical(rmulti$destiny_replacement, "none")
  testthat::expect_true(rmulti$check)

  # Round-trip .untest_cbs recovers every original input element value
  melted <- whep:::.untest_cbs(data.table::copy(scored))
  testthat::expect_false(any(
    c("ds_destinies", "balance", "balance2", "multi_type", "check") %in%
      names(melted)
  ))
  joined_rt <- dplyr::inner_join(
    long_tbl,
    dplyr::mutate(
      tibble::as_tibble(melted),
      element = as.character(.data$element)
    ),
    by = c("year", "polity_code", "item_cbs_code", "element"),
    suffix = c("_in", "_out")
  )
  testthat::expect_identical(nrow(joined_rt), nrow(long_tbl))
  testthat::expect_equal(joined_rt$value_out, joined_rt$value_in)

  # 3. .test_cbs_pivot_wide matches .test_cbs_dcast across dense, .GRP fallback,
  #    non-standard elements, factor elements, and 0-row inputs
  dt_extra <- data.table::data.table(
    year = c(2010L, 2010L, 2010L, 2010L),
    reporting_polity_code = rep("ESP-1800-2025", 4L),
    item_cbs_code = rep(2511L, 4L),
    unit = c("tonnes", "tonnes", "kg", "kg"),
    element = factor(c("production", "custom_el", "production", "custom_el")),
    value = c(100, 5, 200, 10)
  )
  id_cols <- c("year", "reporting_polity_code", "item_cbs_code", "unit")
  pw_fast <- whep:::.test_cbs_pivot_wide(dt_extra, id_cols)
  pw_ref <- whep:::.test_cbs_dcast(dt_extra, id_cols)
  data.table::setorderv(pw_fast, id_cols)
  data.table::setorderv(pw_ref, id_cols)
  data.table::setkey(pw_ref, NULL)
  testthat::expect_equal(pw_fast, pw_ref)

  # NA in multi_type with update_multi_type = FALSE exercises NA scoring branch
  w_na_mt <- data.table::data.table(
    year = 2010L,
    area_code = 203L,
    item_cbs_code = 2511L,
    production = 100,
    domestic_supply = 100,
    food = 100,
    multi_type = NA_character_
  )
  s_na_mt <- whep:::.test_cbs_score(w_na_mt, update_multi_type = FALSE)
  testthat::expect_true(is.na(s_na_mt$check))
  testthat::expect_true(is.na(s_na_mt$destiny_replacement))

  # Zero-row input to .test_cbs returns 0-row scored table cleanly
  scored0 <- whep:::.test_cbs(long_tbl[0L, ])
  testthat::expect_identical(nrow(scored0), 0L)
  testthat::expect_true(all(
    c("balance", "balance2", "ds_destinies", "multi_type", "check") %in%
      names(scored0)
  ))
})

# ---- Bugfix regression tests (whep#2168 bugs 9-14) ---------------------------

testthat::test_that(".filter_years handles NA/fractional years, character years, and empty years without warnings", {
  df <- tibble::tibble(year = 2000L:2002L, v = 1:3)
  out_na <- whep:::.filter_years(df, c(2000L, 2002L, NA_integer_))
  testthat::expect_identical(out_na$year, c(2000L, 2002L))

  out_frac <- whep:::.filter_years(df, c(2000, 2000.5, 2002))
  testthat::expect_identical(out_frac$year, c(2000L, 2002L))

  df_chr <- tibble::tibble(year = c("999", "1000", "1001"), v = 1:3)
  out_chr <- whep:::.filter_years(df_chr, 999:1001)
  testthat::expect_identical(out_chr$year, c("999", "1000", "1001"))

  testthat::expect_no_warning(
    out_empty <- whep:::.filter_years(df, integer(0L))
  )
  testthat::expect_identical(nrow(out_empty), 0L)

  testthat::expect_no_warning(
    out_all_na <- whep:::.filter_years(df, NA_integer_)
  )
  testthat::expect_identical(nrow(out_all_na), 0L)
})

testthat::test_that(".aggregate_to_polities, .extract_fao, and .extract_cb preserve restricted provenance", {
  mk_res <- function(x) {
    whep::whep_carry_access(x, tibble::tibble(data_access = "restricted"))
  }

  # Singleton fast path and multi-row aggregation path
  dt_single <- mk_res(data.table::data.table(
    area_code = 203L,
    year = 2015L,
    element = "production",
    unit = "tonnes",
    item_cbs_code = 2511L,
    value = 100
  ))
  dt_multi <- mk_res(data.table::data.table(
    area_code = c(203L, 203L),
    year = c(2015L, 2015L),
    element = c("production", "production"),
    unit = c("tonnes", "tonnes"),
    item_cbs_code = c(2511L, 2511L),
    value = c(60, 40)
  ))
  agg_s <- whep:::.aggregate_to_polities(dt_single, item_cbs_code)
  agg_m <- whep:::.aggregate_to_polities(dt_multi, item_cbs_code)
  testthat::expect_identical(whep::whep_data_access(agg_s), "restricted")
  testthat::expect_identical(whep::whep_data_access(agg_m), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(agg_s),
    class = "whep_restricted_publish"
  )

  raw_res <- whep:::.mark_access(
    data.table::data.table(
      `Area Code` = 203L,
      Area = "Spain",
      `Item Code` = 2511L,
      Item = "Wheat and products",
      Element = "Production",
      Unit = "tonnes",
      Year = 2015L,
      Value = 100.0,
      Flag = "A"
    ),
    "restricted"
  )
  testthat::with_mocked_bindings(
    {
      out_fao <- whep:::.extract_fao("faostat-fbs-new", years = 2015L)
      out_cb <- whep:::.extract_cb("faostat-fbs-new", years = 2015L)
      testthat::expect_identical(whep::whep_data_access(out_fao), "restricted")
      testthat::expect_identical(whep::whep_data_access(out_cb), "restricted")
      testthat::expect_error(
        whep::whep_assert_publishable(out_fao),
        class = "whep_restricted_publish"
      )
      testthat::expect_error(
        whep::whep_assert_publishable(out_cb),
        class = "whep_restricted_publish"
      )
    },
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(raw_res)
    },
    .package = "whep"
  )
})

testthat::test_that(".fix_item_codes promotes integer value before rice extraction scaling", {
  dt <- data.table::data.table(
    year = 2010L,
    area_code = 203L,
    area = "Spain",
    item_cbs_code = 2807L,
    item_cbs = "Rice, paddy",
    element = "production",
    unit = "tonnes",
    value = 10L
  )
  testthat::expect_no_warning(out <- whep:::.fix_item_codes(dt))
  testthat::expect_type(out$value, "double")
  testthat::expect_equal(out$value, 6.7)
})

testthat::test_that("read_raw_inputs helpers do not mutate caller data.table or tibble in place", {
  # 1. .iso3_to_fao_area_code (double year on data.table, and tibble input)
  dt_iso <- data.table::data.table(area_code = "ESP", year = 2015, value = 10)
  snap_iso_dt <- serialize(dt_iso, NULL)
  invisible(whep:::.iso3_to_fao_area_code(dt_iso))
  testthat::expect_identical(serialize(dt_iso, NULL), snap_iso_dt)

  tbl_iso <- tibble::tibble(area_code = "ESP", year = 2015L, value = 10)
  snap_iso_tbl <- serialize(tbl_iso, NULL)
  invisible(whep:::.iso3_to_fao_area_code(tbl_iso))
  testthat::expect_identical(serialize(tbl_iso, NULL), snap_iso_tbl)

  # 2. .untest_cbs on scored data.table and tibble
  wide <- whep:::.test_cbs(data.table::data.table(
    year = 2010L,
    area_code = 203L,
    item_cbs_code = 2511L,
    element = c("production", "domestic_supply", "food"),
    value = c(100, 100, 100)
  ))
  snap_wide <- serialize(wide, NULL)
  invisible(whep:::.untest_cbs(wide))
  testthat::expect_identical(serialize(wide, NULL), snap_wide)

  # 3. .harmonize_element_names on tibble and data.table
  tbl_el <- tibble::tibble(element = "Production", value = 1)
  snap_el_tbl <- serialize(tbl_el, NULL)
  invisible(whep:::.harmonize_element_names(tbl_el))
  testthat::expect_identical(serialize(tbl_el, NULL), snap_el_tbl)
  dt_el <- data.table::data.table(element = "Production", value = 1)
  snap_el_dt <- serialize(dt_el, NULL)
  invisible(whep:::.harmonize_element_names(dt_el))
  testthat::expect_identical(serialize(dt_el, NULL), snap_el_dt)

  # 4. .normalise_units on tibble and data.table
  tbl_u <- tibble::tibble(unit = "1000 tonnes", value = 2)
  snap_u_tbl <- serialize(tbl_u, NULL)
  invisible(whep:::.normalise_units(tbl_u))
  testthat::expect_identical(serialize(tbl_u, NULL), snap_u_tbl)
  dt_u <- data.table::data.table(unit = "1000 tonnes", value = 2)
  snap_u_dt <- serialize(dt_u, NULL)
  invisible(whep:::.normalise_units(dt_u))
  testthat::expect_identical(serialize(dt_u, NULL), snap_u_dt)

  # 5. .fix_item_codes on tibble and data.table
  tbl_ic <- tibble::tibble(
    year = 2010L,
    area_code = 203L,
    area = "Spain",
    item_cbs_code = c(2807L, 2820L, 2749L),
    item_cbs = c("Rice, paddy", "Groundnuts", "Meat Meal"),
    element = "production",
    unit = "tonnes",
    value = c(100, 50, 20)
  )
  snap_ic_tbl <- serialize(tbl_ic, NULL)
  invisible(whep:::.fix_item_codes(tbl_ic))
  testthat::expect_identical(serialize(tbl_ic, NULL), snap_ic_tbl)
  dt_ic <- data.table::as.data.table(tbl_ic)
  snap_ic_dt <- serialize(dt_ic, NULL)
  invisible(whep:::.fix_item_codes(dt_ic))
  testthat::expect_identical(serialize(dt_ic, NULL), snap_ic_dt)
})

testthat::test_that(".correct_processed avoids 0 * Inf = NaN when value_proc is zero", {
  proc <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs,      ~element,     ~value_proc,
    2010L, "Spain",       203L, "Soyabean Oil", "production",           0,
    2011L, "Spain",       203L, "Soyabean Oil", "production",          50,
    2012L, "Spain",       203L, "Soyabean Oil", "production",          60
  )
  cbs <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs,      ~element,     ~value,
    2010L, "Spain",       203L, "Soyabean Oil", "production",     50,
    2012L, "Spain",       203L, "Soyabean Oil", "production",     60
  )
  out <- whep:::.correct_processed(proc, cbs)
  testthat::expect_true(all(is.finite(out$value_final)))
  testthat::expect_equal(out$value_final[out$year == 2010L], 0)
  # Year 2011 carries the finite 2012 anchor (1.0), not an Inf anchor clamped to 5
  testthat::expect_equal(out$scaling[out$year == 2011L], 1)
  testthat::expect_equal(out$value_final[out$year == 2011L], 50)
})

testthat::test_that(".read_input falls back to CSV when no parquet file is present", {
  csv_path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(
    tibble::tibble(
      Year = c(2010L, 2011L, 2012L),
      Grp = c("a", "b", "a"),
      Val = 1:3
    ),
    csv_path
  )
  attr(csv_path, "data_access") <- "restricted"
  testthat::with_mocked_bindings(
    {
      dt <- suppressMessages(
        whep:::.with_read_pushdown(
          whep:::.read_input(
            "csv_only_pin",
            years = c(2010L, 2012L),
            year_col = "Year"
          ),
          col_select = c("Year", "Val"),
          row_filter = list(list(Grp = "a"))
        )
      )
      testthat::expect_true(data.table::is.data.table(dt))
      testthat::expect_identical(as.integer(dt$Year), c(2010L, 2012L))
      testthat::expect_equal(dt$Val, c(1, 3))
      testthat::expect_false("Grp" %in% names(dt))
      testthat::expect_identical(whep::whep_data_access(dt), "restricted")
    },
    .download_input = function(file_alias, ...) csv_path,
    .package = "whep"
  )
})

testthat::test_that(".paddy_rice_sources includes LUH2_polity_* legacy sources (#2256)", {
  pol_srcs <- c("LUH2_polity_cropland", "LUH2_polity_agriland")
  testthat::expect_true(all(pol_srcs %in% whep:::.paddy_rice_sources()))
  testthat::expect_true(all(whep:::.rice_source_is_paddy(pol_srcs)))
  testthat::expect_true(all(whep:::.rice_source_is_paddy(
    paste0(pol_srcs, ":yield_spike_replaced")
  )))
  testthat::expect_false(whep:::.rice_source_is_paddy("LUH2_grassland_held"))

  df <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~item_cbs,           ~source,                ~value,
    1900L, 203L,       2807L,          "Rice and products", "LUH2_polity_cropland", 100,
    1901L, 203L,       2807L,          "Rice and products", "LUH2_polity_agriland", 100
  )
  res <- whep:::.fix_item_codes(df, paddy_by_source = TRUE)
  testthat::expect_equal(
    res$value,
    rep(100 * whep:::.rice_milled_extraction_rate(), 2L)
  )
})
