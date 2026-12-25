# Native `(polity_code, year)` execution and parity tests for `R/cbs_history.R`
# (Policy 11 / whep#1674, Policy 1 / PR #1724, #1713 wide-first parity).

.polity_hist_inputs <- function() {
  list(
    primary_cbs_area = tibble::tibble(
      year = 1950:1961,
      polity_code = "ESP-1800-2025",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      area_ha = seq(100, 210, by = 10)
    ),
    gdp_pop = tibble::tibble(
      year = 1950:1961,
      polity_code = "ESP-1800-2025",
      pop = seq(1000, 2100, by = 100)
    ),
    land_areas_wide = tibble::tibble(
      year = 1950:1961,
      polity_code = "ESP-1800-2025",
      Cropland = seq(1, 2.1, by = 0.1),
      Pasture = 1,
      agriland = seq(2, 3.1, by = 0.1)
    )
  )
}

.legacy_hist_inputs <- function() {
  list(
    primary_cbs_area = tibble::tibble(
      year = 1950:1961,
      area = "Spain",
      area_code = 203L,
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      area_ha = seq(100, 210, by = 10)
    ),
    gdp_pop = tibble::tibble(
      year = 1950:1961,
      area = "Spain",
      area_code = "ESP",
      pop = seq(1000, 2100, by = 100)
    ),
    land_areas_wide = tibble::tibble(
      year = 1950:1961,
      area_code = 203L,
      Cropland = seq(1, 2.1, by = 0.1),
      Pasture = 1,
      agriland = seq(2, 3.1, by = 0.1)
    )
  )
}

test_that(".prepare_historical_cbs runs natively on polity_code without area_code", {
  hist_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
    1950L, "ESP-1800-2025", "15",            "tonnes", 100,    "src_a",
    1950L, "ESP-1800-2025", "15",            "tonnes", 120,    "historical_src_a",
    1950L, "IND-1949-2025", "27",            "tonnes", 100,    "src_a",
    1950L, "ESP-1800-2025", "15",            "ha",     10,     "src_a",
    1800L, "ESP-1800-2025", "15",            "tonnes", 999,    "src_a"
  )
  hist_leg <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit,    ~value, ~source,
    1950L, 203L,       "15",            "tonnes", 100,    "src_a",
    1950L, 203L,       "15",            "tonnes", 120,    "historical_src_a",
    1950L, 100L,       "27",            "tonnes", 100,    "src_a",
    1950L, 203L,       "15",            "ha",     10,     "src_a",
    1800L, 203L,       "15",            "tonnes", 999,    "src_a"
  )

  res_pol <- whep:::.prepare_historical_cbs(hist_pol, years = 1950:1951)
  res_leg <- whep:::.prepare_historical_cbs(hist_leg, years = 1950:1951)

  expect_false("area_code" %in% names(res_pol))
  expect_true("polity_code" %in% names(res_pol))
  expect_equal(nrow(res_pol), 2L)

  pol_ord <- dplyr::arrange(res_pol, .data$polity_code, .data$item_cbs_code)
  leg_ord <- dplyr::arrange(res_leg, .data$polity_code, .data$item_cbs_code)
  expect_equal(pol_ord$polity_code, leg_ord$polity_code)
  expect_equal(pol_ord$item_cbs_code, leg_ord$item_cbs_code)
  expect_equal(pol_ord$element, leg_ord$element)
  expect_equal(pol_ord$source, leg_ord$source)
  expect_equal(pol_ord$value, leg_ord$value, tolerance = 1e-12)
})

test_that(".prepare_historical_cbs accepts reporting_polity_code and rejects missing geo", {
  hist_rep <- tibble::tibble(
    year = 1950L,
    reporting_polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "production",
    unit = "tonnes",
    value = 250,
    source = "test_src"
  )

  res <- whep:::.prepare_historical_cbs(hist_rep, years = 1950L)
  expect_false("area_code" %in% names(res))
  expect_equal(res$polity_code, "ESP-1800-2025")
  expect_equal(res$value, 250)

  empty_res <- whep:::.prepare_historical_cbs(hist_rep, years = 1955L)
  expect_equal(nrow(empty_res), 0L)
  expect_false("area_code" %in% names(empty_res))

  expect_error(
    whep:::.prepare_historical_cbs(
      tibble::tibble(year = 1950L, item_cbs_code = 2511L, value = 10),
      years = 1950L
    ),
    "missing required CBS columns"
  )
})

test_that(".cbs_extend_historical matches legacy area_code numerically without area_code", {
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_cbs,           ~item_cbs_code, ~element,          ~value, ~source,
    1950L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "production",      500,    "historical_test",
    1950L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "import",          50,     "historical_test",
    1950L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "export",          20,     "historical_test",
    1950L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "food",            300,    "historical_test",
    1961L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "production",      800,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "domestic_supply", 800,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "food",            500,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "feed",            120,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "seed",            42,     "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,         "other_uses",      80,     "FAOSTAT_FBS_Old"
  )
  cbs_leg <- cbs_pol |>
    dplyr::mutate(area_code = 203L) |>
    dplyr::select(-"polity_code")

  res_pol <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_pol,
    .polity_hist_inputs(),
    1950:1961
  ))
  res_leg <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_leg,
    .legacy_hist_inputs(),
    1950:1961
  ))

  expect_false("area_code" %in% names(res_pol))
  expect_true("polity_code" %in% names(res_pol))
  expect_equal(nrow(res_pol), nrow(res_leg))

  pol_ord <- dplyr::arrange(
    res_pol,
    .data$year,
    .data$item_cbs_code,
    .data$element
  )
  leg_ord <- dplyr::arrange(
    res_leg,
    .data$year,
    .data$item_cbs_code,
    .data$element
  )
  expect_equal(pol_ord$year, leg_ord$year)
  expect_equal(pol_ord$element, leg_ord$element)
  expect_equal(pol_ord$source, leg_ord$source)
  expect_equal(pol_ord$value, leg_ord$value, tolerance = 1e-12)

  # Also works with no `area` display label column at all.
  res_no_label <- suppressMessages(whep:::.cbs_extend_historical(
    dplyr::select(cbs_pol, -"area"),
    .polity_hist_inputs(),
    1950:1961
  ))
  expect_false("area_code" %in% names(res_no_label))
  expect_false("area" %in% names(res_no_label))
  nl_ord <- dplyr::arrange(
    res_no_label,
    .data$year,
    .data$item_cbs_code,
    .data$element
  )
  expect_equal(nl_ord$value, pol_ord$value, tolerance = 1e-12)
  expect_equal(nl_ord$source, pol_ord$source)
})

test_that(".cbs_extend_historical keeps one area label per polity_code", {
  cbs_two_labels <- tibble::tribble(
    ~year, ~polity_code,    ~area,                  ~item_cbs,           ~item_cbs_code, ~element,     ~value, ~source,
    1950L, "DZA-1919-1962", "Algeria",              "Wheat and products", 2511L,         "production", 140,    "historical_test",
    1950L, "DZA-1919-1962", "Algeria (1919-1962)",  "Wheat and products", 2511L,         "production", 100,    "FAOSTAT_FBS_Old",
    1961L, "DZA-1919-1962", "Algeria (1919-1962)",  "Wheat and products", 2511L,         "production", 200,    "FAOSTAT_FBS_Old"
  )
  inputs <- list(
    primary_cbs_area = tibble::tibble(
      year = 1950:1961,
      polity_code = "DZA-1919-1962",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      area_ha = 10
    ),
    gdp_pop = tibble::tibble(
      year = 1950:1961,
      polity_code = "DZA-1919-1962",
      pop = seq(100, 210, by = 10)
    ),
    land_areas_wide = tibble::tibble(
      year = 1950:1961,
      polity_code = "DZA-1919-1962",
      Cropland = 1,
      Pasture = 0,
      agriland = 1
    )
  )

  res <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_two_labels,
    inputs,
    1950:1961
  ))

  expect_false("area_code" %in% names(res))
  keys <- dplyr::distinct(
    res,
    .data$year,
    .data$polity_code,
    .data$item_cbs_code,
    .data$element
  )
  expect_equal(nrow(res), nrow(keys))
  expect_equal(unique(res$area), "Algeria (1919-1962)")
  prod_1950 <- res |>
    dplyr::filter(.data$year == 1950L, .data$element == "production")
  expect_equal(prod_1950$value, 140)
  expect_equal(prod_1950$source, "historical_test")
})

test_that(".fill_historical_destinies supports seed, overflow, and negative supply on polity_code", {
  df_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,          ~value,
    1950L, "F51-1947-1993", "Wheat",   2511L,          "production",      100,
    1950L, "F51-1947-1993", "Wheat",   2511L,          "import",          0,
    1950L, "F51-1947-1993", "Wheat",   2511L,          "export",          0,
    1950L, "F51-1947-1993", "Wheat",   2511L,          "seed",            10,
    1951L, "F51-1947-1993", "Wheat",   2511L,          "production",      200,
    1951L, "F51-1947-1993", "Wheat",   2511L,          "import",          0,
    1951L, "F51-1947-1993", "Wheat",   2511L,          "export",          0
  )
  pa_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~area_ha,
    1950L, "F51-1947-1993", "Wheat",   2511L,          50,
    1951L, "F51-1947-1993", "Wheat",   2511L,          80
  )
  empty_pop <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    pop = double()
  )
  empty_land <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    Cropland = double(),
    Pasture = double(),
    agriland = double()
  )

  res_area <- suppressMessages(whep:::.fill_historical_destinies(
    df_pol,
    pa_pol,
    empty_pop,
    empty_land,
    whep::items_full,
    seed_backcast = "area_rate"
  ))
  res_prod <- suppressMessages(whep:::.fill_historical_destinies(
    df_pol,
    pa_pol,
    empty_pop,
    empty_land,
    whep::items_full,
    seed_backcast = "production_share"
  ))

  expect_false("area_code" %in% names(res_area))
  expect_equal(
    res_area$value[res_area$year == 1951L & res_area$element == "seed"],
    16
  )
  expect_equal(
    res_prod$value[res_prod$year == 1951L & res_prod$element == "seed"],
    20
  )

  # Negative reconstructed supply reports polity_code without area_code.
  neg_df <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,          ~value,
    1950L, "USA-1959-2025", "Tobacco", 2671L,          "production",      100,
    1950L, "USA-1959-2025", "Tobacco", 2671L,          "import",          0,
    1950L, "USA-1959-2025", "Tobacco", 2671L,          "export",          400,
    1951L, "USA-1959-2025", "Tobacco", 2671L,          "domestic_supply", 100,
    1951L, "USA-1959-2025", "Tobacco", 2671L,          "other_uses",      80
  )
  expect_warning(
    neg_out <- suppressMessages(whep:::.fill_historical_destinies(
      neg_df,
      pa_pol[0, ],
      empty_pop,
      empty_land,
      whep::items_full,
      negative_supply = "floor"
    )),
    regexp = "USA-1959-2025",
    class = "whep_negative_supply"
  )
  expect_false("area_code" %in% names(neg_out))
  expect_equal(
    neg_out$value[neg_out$year == 1950L & neg_out$element == "domestic_supply"],
    0
  )

  # Overflow share reports polity_code without area_code.
  over_df <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,         ~item_cbs_code, ~element,          ~value,
    1950L, "KWT-1800-2025", "Hides and skins", 2748L,          "production",      120,
    1950L, "KWT-1800-2025", "Hides and skins", 2748L,          "import",          0,
    1950L, "KWT-1800-2025", "Hides and skins", 2748L,          "export",          0,
    1951L, "KWT-1800-2025", "Hides and skins", 2748L,          "domestic_supply", 100,
    1951L, "KWT-1800-2025", "Hides and skins", 2748L,          "other_uses",      250
  )
  expect_warning(
    over_out <- suppressMessages(whep:::.fill_historical_destinies(
      over_df,
      pa_pol[0, ],
      empty_pop,
      empty_land,
      whep::items_full,
      share_overflow = "clamp"
    )),
    regexp = "KWT-1800-2025",
    class = "whep_destiny_share_overflow"
  )
  expect_false("area_code" %in% names(over_out))
  expect_equal(
    over_out$value[over_out$year == 1950L & over_out$element == "other_uses"],
    120
  )
})

test_that(".fill_with_proxies runs natively on polity_code with RoW member_sum parity", {
  frame_pol <- tibble::tibble(
    year = rep(1950:1952, 2L),
    polity_code = rep(c("GNQ-1886-1968", "ROW-1850-2025"), each = 3L),
    item_cbs = rep(c("Wheat and products", "Straw"), each = 3L),
    item_cbs_code = rep(c(2511L, 2105L), each = 3L),
    food = c(100, NA, NA, NA, NA, NA),
    other_uses = c(NA, NA, NA, NA, NA, 120),
    feed = c(NA, NA, NA, NA, NA, 30),
    processing = NA_real_
  )
  gdp_pol <- tibble::tibble(
    year = rep(1950:1952, 3L),
    polity_code = rep(
      c("GNQ-1886-1968", "SYR-1946-1967", "ESP-1800-2025"),
      each = 3L
    ),
    pop = c(100, 100, 100, 400, 500, 1100, 9000, 1, 9000)
  )
  land_pol <- tibble::tibble(
    year = rep(1950:1952, 2L),
    polity_code = rep(c("GNQ-1886-1968", "ROW-1850-2025"), each = 3L),
    Cropland = 1,
    Pasture = 1,
    agriland = c(2, 2, 2, 1, 2, 3)
  )

  res_pol <- whep:::.fill_with_proxies(frame_pol, gdp_pol, land_pol)
  expect_false("area_code" %in% names(res_pol))
  expect_true("polity_code" %in% names(res_pol))

  gnq <- dplyr::filter(res_pol, .data$polity_code == "GNQ-1886-1968")
  row <- dplyr::filter(res_pol, .data$polity_code == "ROW-1850-2025")
  expect_equal(gnq$pop, c(100, 100, 100))
  expect_equal(gnq$food, c(100, 100, 100))
  expect_equal(row$pop, c(500, 600, 1200))
  expect_equal(row$other_uses, c(50, 60, 120))
  expect_equal(row$feed, c(10, 20, 30))

  # Legacy parity check against area_code + ISO3 gdp_pop.
  frame_leg <- frame_pol |>
    dplyr::mutate(
      area_code = dplyr::if_else(
        .data$polity_code == "GNQ-1886-1968",
        61L,
        999L
      )
    ) |>
    dplyr::select(-"polity_code")
  gdp_leg <- tibble::tibble(
    year = rep(1950:1952, 3L),
    area_code = rep(c("GNQ", "SYR", "ESP"), each = 3L),
    pop = gdp_pol$pop
  )
  land_leg <- land_pol |>
    dplyr::mutate(
      area_code = dplyr::if_else(
        .data$polity_code == "GNQ-1886-1968",
        61L,
        999L
      )
    ) |>
    dplyr::select(-"polity_code")

  res_leg <- whep:::.fill_with_proxies(frame_leg, gdp_leg, land_leg)
  expect_equal(res_pol$pop, res_leg$pop, tolerance = 1e-12)
  expect_equal(res_pol$food, res_leg$food, tolerance = 1e-12)
  expect_equal(res_pol$other_uses, res_leg$other_uses, tolerance = 1e-12)
  expect_equal(res_pol$feed, res_leg$feed, tolerance = 1e-12)

  # `aggregate_proxy = "none"` leaves ROW-1850-2025 unproxied.
  res_none <- whep:::.fill_with_proxies(
    frame_pol,
    gdp_pol,
    land_pol,
    aggregate_proxy = "none"
  )
  row_none <- dplyr::filter(res_none, .data$polity_code == "ROW-1850-2025")
  expect_true(all(is.na(row_none$pop)))
  expect_true(all(is.na(row_none$agriland)))
  expect_equal(row_none$other_uses, c(NA, NA, 120))
})

test_that(".resolve_area_year_polity respects Policy 1 and PR #1724", {
  # Unmapped / unknown area codes return NA, never fabricated polity strings.
  unmapped <- whep:::.resolve_area_year_polity(
    c(252L, 351L, 999999L, NA_integer_),
    c(1950L, 1950L, 1950L, 1950L)
  )
  expect_true(all(is.na(unmapped)))

  # Mapped pre-1961 areas resolve to their reporting-era anchor (1961L).
  anchored <- whep:::.resolve_area_year_polity(
    c(203L, 231L, 4L, 51L),
    c(1900L, 1950L, 1950L, 1950L)
  )
  expect_equal(
    anchored,
    c("ESP-1800-2025", "USA-1959-2025", "DZA-1919-1962", "F51-1947-1993")
  )
})

test_that(".fill_proxies_legacy_dt matches fallback bit-for-bit across gap shapes", {
  by_cols <- c("polity_code", "item_cbs", "item_cbs_code")
  dt <- data.table::data.table(
    polity_code = rep(c("ESP-1800-2025", "FRA-1919-2025"), each = 6L),
    item_cbs = rep(c("Wheat and products", "Barley and products"), each = 6L),
    item_cbs_code = rep(c(2511L, 2513L), each = 6L),
    year = rep(1956L:1961L, 2L),
    food = c(NA, NA, 100, NA, NA, 140, 10, 20, 30, 40, 50, 60),
    other_uses = c(NA, NA, NA, NA, NA, NA, 5, NA, NA, NA, NA, 15),
    feed = c(50, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, 80),
    processing = c(NA, 10, NA, 20, NA, NA, NA, NA, NA, NA, NA, NA),
    pop = c(100, 105, 110, 115, 120, 125, 200, 210, 220, 230, 240, 250),
    agriland = c(50, 51, 52, 53, 54, 55, 80, 82, 84, 86, 88, 90)
  )
  fast <- whep:::.fill_proxies_legacy_dt(data.table::copy(dt), by_cols)
  ref <- whep:::.fill_proxies_legacy_fallback(data.table::copy(dt), by_cols)
  expect_identical(names(fast), names(ref))
  for (col in c(
    "food",
    "other_uses",
    "feed",
    "processing",
    "source_food",
    "source_other_uses",
    "source_feed",
    "source_processing"
  )) {
    expect_identical(fast[[col]], ref[[col]])
  }

  # Missing agriland column still matches fallback (linear bridge intact).
  dt_no_land <- data.table::copy(dt)
  dt_no_land[, agriland := NULL]
  fast_nl <- suppressWarnings(
    whep:::.fill_proxies_legacy_dt(
      data.table::copy(dt_no_land),
      by_cols
    )
  )
  ref_nl <- suppressWarnings(
    whep:::.fill_proxies_legacy_fallback(data.table::copy(dt_no_land), by_cols)
  )
  expect_identical(fast_nl$feed, ref_nl$feed)
  expect_identical(fast_nl$source_feed, ref_nl$source_feed)
})
