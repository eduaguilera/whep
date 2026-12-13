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

test_that(".aggregate_to_polities folds a bucket flag: agreeing members", {
  # Two areas fold into one bucket (999) and agree on the flag: whep#581 --
  # the bucket honestly keeps it, not merely "one member's" flag by luck of
  # row order.
  dt <- data.table::data.table(
    area_code = c(991L, 992L),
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

test_that(".aggregate_to_polities folds a bucket flag: disagreeing members", {
  # Same fold, but the members disagree on provenance ("A" official vs
  # "E" estimated). Before whep#581 this silently kept whichever member's
  # flag sorted first into the group -- an accident of row order, not a
  # property of the sum. The bucket must not claim either parent's
  # provenance, so the flag comes out as NA.
  dt <- data.table::data.table(
    area_code = c(991L, 992L),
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

test_that("a bucket comes out of the aggregator under exactly one area label", {
  # THE INVARIANT THAT VALUE-NEUTRALITY CHECKS CANNOT SEE (whep#563).
  #
  # `.aggregate_to_polities()` renames `polity_area_code`/`polity_name` onto
  # `area_code`/`area`. A change that gives two members of one bucket different
  # polities splits the bucket's rows WITHOUT moving a value: mass conserves,
  # membership is unchanged, `polity_area_code` is untouched, and every check
  # anyone thought to run passes. What breaks is downstream -- `area` is a join
  # key, four inner joins use `c("area", "area_code")`, and duplicate
  # `(area_code, year, item)` keys are what fed the `dcast()` fallback in #425.
  #
  # KEYED ON BUCKET 206, not 999. The first version of this guard used areas 212
  # and 999, and both reviewers of #563 pointed out that it could not fail:
  # bucket 999's members all resolved to `Rest of World`, so the one bucket that
  # WAS splitting -- 206, folding Sudan and South Sudan -- went unnoticed while
  # it corrupted the published production series. 999 is now un-folded outright
  # (#459), so 206 is both the honest case and the only remaining one.
  raw <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~unit,    ~value,
    2015L, 276L,       2511,           "production", "tonnes", 100,
    2015L, 277L,       2511,           "production", "tonnes", 25,
    2015L, 40L,        2511,           "production", "tonnes", 7
  )

  out <- suppressWarnings(
    whep:::.aggregate_to_polities(
      data.table::as.data.table(raw),
      item_cbs_code
    )
  )

  # One label per bucket. This is the assertion the reverted #480 failed.
  labels_per_code <- tapply(out$area, out$area_code, function(x) {
    length(unique(x))
  })
  expect_true(all(labels_per_code == 1L))

  # And the fold therefore SUMS rather than merely conserving.
  expect_equal(nrow(out[out$area_code == 206L, ]), 1L)
  expect_equal(sum(out$value[out$area_code == 206L]), 125)

  # Mass conservation is asserted too, but note it holds either way -- which is
  # precisely why it is not sufficient on its own.
  expect_equal(sum(out$value), sum(raw$value))
})

test_that("the live Sudan bucket sums instead of splitting in two", {
  # The same defect, already live on the shipped crosswalk rather than
  # hypothetical: bucket 206 folds FAOSTAT areas 206 "Sudan (former)", 276
  # Sudan and 277 South Sudan, and the three resolve to three different
  # polities. Measured on `main` before this change, over the real pins, four
  # sources came out split on bucket 206 -- faostat-fbs-new (4 area-years,
  # 2,056 duplicate keys), faostat-production (13, 2,000),
  # faostat-trade-totals (13, 3,739) and faostat-emissions-livestock (12, 144).
  # Every one of those duplicate keys is a `(area_code, year, item, element)`
  # the cast in `.select_best_source()` has to disambiguate, which is the
  # class of defect whep#425 came from.
  raw <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~unit,    ~value,
    2015L, 276L,       2511,           "production", "tonnes", 100,
    2015L, 277L,       2511,           "production", "tonnes", 25,
    2005L, 206L,       2511,           "production", "tonnes", 90
  )

  out <- suppressWarnings(
    whep:::.aggregate_to_polities(
      data.table::as.data.table(raw),
      item_cbs_code
    )
  )

  post <- out[out$year == 2015L, ]
  expect_equal(nrow(post), 1L)
  expect_equal(post$value, 125)
  # ONE LABEL PER BUCKET-YEAR, which is the property whep#563 needs: the label
  # is attached after the sum, keyed on `(bucket, year)`, so it cannot re-split
  # a group. Asserted per year rather than across the series, because a bucket's
  # label legitimately changes when the polity its code resolves to changes --
  # 43 buckets do, `ETH-1952-1993` -> `ETH-1993-2025` among them, and bucket 206
  # joined them when whep#860 gave it `F206-2011-2025` from 2012. Requiring one
  # label across the whole series would forbid that, and it is not what makes
  # the sum safe.
  labels_per_bucket_year <- tapply(
    out$area,
    paste(out$area_code, out$year),
    function(x) length(unique(x))
  )
  expect_true(all(labels_per_bucket_year == 1L))
  expect_equal(sum(out$value), sum(raw$value))

  # And the change of label is at the secession, not anywhere else.
  expect_equal(out$area[out$year == 2005L], "Sudan (1956-2011)")
  expect_equal(
    out$area[out$year == 2015L],
    "Sudan and South Sudan (combined reporting)"
  )
})

test_that("the aggregator labels a bucket from the bucket's own code", {
  # Which label a fold carries is decided in exactly one place, and this is it:
  # the polity the BUCKET code resolves to for the year. `polity_bucket_coverage()`
  # already documents that as the label a fold carries and
  # `add_reporting_polity_columns()` already resolves the reporting columns from
  # the same code, so a member-derived label made the aggregator disagree with
  # both.
  raw <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~unit,    ~value,
    2015L, 277L,       2511,           "production", "tonnes", 25
  )

  out <- suppressWarnings(
    whep:::.aggregate_to_polities(
      data.table::as.data.table(raw),
      item_cbs_code
    )
  )

  # 277's own polity is South Sudan; the bucket it is summed into is not.
  expect_equal(out$area_code, 206L)
  expect_false(out$area == "South Sudan")
  expect_equal(
    out$area,
    whep::polity_area_crosswalk$polity_name[
      whep::polity_area_crosswalk$polity_code == "F206-2011-2025"
    ][[1]]
  )
})

# -- .iso3_to_fao_area_code tie-break (#586) -----------------------------------

test_that("an ISO3 naming two areas resolves to the canonical one", {
  # FAOSTAT keeps a pre-split entity beside its successor, so two ISO3 codes
  # name two reporting areas each: ETH is 62 ("Ethiopia PDR", dissolved 1993)
  # and 238 ("Ethiopia"); SDN is 206 ("Sudan (former)") and 276 ("Sudan").
  # The tie used to be broken by `unique(bridge, by = "iso3c")` -- row order --
  # and `.current_area_lookup()` orders by `area_code`, so it kept the LOWEST,
  # which for ETH is the dissolved 62, for every year.
  bridge <- whep:::.iso3_area_code_bridge()

  expect_equal(bridge$area_code_fao[bridge$iso3c == "ETH"], 238L)
  # 276 folds into bucket 206, so 206 is the canonical area for SDN and this
  # one was already right; it is pinned so the fix cannot move it.
  expect_equal(bridge$area_code_fao[bridge$iso3c == "SDN"], 206L)
  expect_equal(bridge$area_code_fao[bridge$iso3c == "SSD"], 277L)
})

test_that("the ISO3 bridge is one row per ISO3 and never the dissolved area", {
  # An invariant rather than two hand-picked codes: whenever an ISO3 names any
  # area that IS its polity's `polity_area_code`, that is the one chosen. This
  # is what row order got wrong, and it holds for every ISO3, not just ETH.
  bridge <- whep:::.iso3_area_code_bridge()
  expect_false(any(duplicated(bridge$iso3c)))

  lookup <- whep:::.current_area_lookup(include_unmapped = FALSE)
  lookup <- lookup[!is.na(lookup$area_iso3c), ]
  canonical <- lookup[
    !is.na(lookup$polity_area_code) &
      lookup$area_code == lookup$polity_area_code,
    c("area_iso3c", "area_code")
  ]
  data.table::setnames(
    canonical,
    c("area_iso3c", "area_code"),
    c("iso3c", "canonical_code")
  )
  checked <- merge(bridge, canonical, by = "iso3c")
  expect_gt(nrow(checked), 0L)
  expect_equal(checked$area_code_fao, checked$canonical_code)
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
