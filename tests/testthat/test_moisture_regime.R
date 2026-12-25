# test_moisture_regime.R -------------------------------------------------------

# IPCC 2019 Refinement Vol. 4: Table 11.1 footnote 4 (p. 11.13) for the wet/dry
# rule, Figure 3A.5.2 (p. 3.48) for the tropical test. Every threshold below is
# written as a literal on purpose, so a changed constant in the classifier
# fails here instead of moving both sides at once.

# One cell, one climate per year. `prec` may be a scalar or one value per year.
.mr_panel <- function(
  years = 1901:1935,
  prec = 600,
  pet = 1000,
  mat = 12,
  frost = 40,
  lon = 0.25,
  lat = 45.25
) {
  tibble::tibble(
    lon = lon,
    lat = lat,
    year = as.integer(years),
    mat_c = mat,
    frost_days = frost,
    prec_mm = prec,
    pet_mm = pet
  )
}

# The classifier, quietly: tests that expect unclassified rows say so with
# `expect_message()` instead.
.mr_classify <- function(data, ...) {
  whep:::.classify_moisture_regime(data, ...)
}

# The precipitation-plus-irrigation water term, no longer the default (#1531).
.mr_classify_irrig <- function(data, ...) {
  .mr_classify(data, ..., water = "precip_irrig")
}

.mr_value <- function(result, column, at_year) {
  result |>
    dplyr::filter(year == at_year) |>
    dplyr::pull({{ column }})
}

# Output contract -------------------------------------------------------------

testthat::test_that("the output carries the documented columns", {
  testthat::skip_if_not_installed("pointblank")
  result <- .mr_classify(.mr_panel(), years = 1930:1935, water = "precip")

  result |>
    pointblank::expect_col_exists(
      c(
        "lon",
        "lat",
        "year",
        "mat_c",
        "frost_days",
        "prec_mm",
        "pet_mm",
        "water_mm",
        "moisture_ratio",
        "tropical",
        "moisture_regime",
        "method_moisture_regime"
      )
    )
  result |>
    pointblank::expect_col_vals_in_set("moisture_regime", c("wet", "dry"))
  result |>
    pointblank::expect_col_vals_not_null("method_moisture_regime")
  testthat::expect_equal(nrow(result), 6L)
})

testthat::test_that("the defaults are trailing_30 and precip", {
  # Issue #1531: precipitation alone is IPCC's definition, so the default
  # needs no irrigation column, and a row holding one does not use it.
  result <- .mr_classify(.mr_panel(), years = 1935L)
  testthat::expect_equal(
    result$method_moisture_regime,
    "ipcc2019_wet_dry;trailing_30;precip"
  )
  with_irrig <- .mr_classify(
    dplyr::mutate(.mr_panel(), irrig_mm = 5000),
    years = 1935L
  )
  testthat::expect_equal(with_irrig$water_mm, result$water_mm)
  testthat::expect_equal(with_irrig$moisture_regime, result$moisture_regime)
})

testthat::test_that("each row's ratio is its own water over its own PET", {
  fixture <- .mr_panel(prec = 400 + (1901:1935 - 1901) * 20)

  result <- .mr_classify(fixture, window = "trailing_30", water = "precip")

  testthat::expect_equal(result$moisture_ratio, result$water_mm / result$pet_mm)
  testthat::expect_equal(result$water_mm, result$prec_mm)
})

# Tropical test (Figure 3A.5.2) -----------------------------------------------

testthat::test_that("every branch of the tropical test is taken", {
  # Same water and PET on every row (1200 mm over 1500 mm, ratio 0.8): wet
  # under the tropical MAP rule, dry under the ratio rule. So the regime flips
  # exactly where the tropical test does.
  edges <- tibble::tribble(
    ~lon,  ~lat, ~year, ~mat_c, ~frost_days, ~prec_mm, ~pet_mm,
    0.25,  0.25, 2000L,   18.1,           0,     1200,    1500,
    0.75,  0.25, 2000L,   18.0,           0,     1200,    1500,
    1.25,  0.25, 2000L,   17.9,           0,     1200,    1500,
    1.75,  0.25, 2000L,   25.0,           7,     1200,    1500,
    2.25,  0.25, 2000L,   25.0,           8,     1200,    1500
  )

  result <- .mr_classify(edges, window = "annual", water = "precip") |>
    dplyr::arrange(lon)

  testthat::expect_equal(result$tropical, c(TRUE, FALSE, FALSE, TRUE, FALSE))
  testthat::expect_equal(
    result$moisture_regime,
    c("wet", "dry", "dry", "wet", "dry")
  )
})

testthat::test_that("a warm cell with frost is not tropical (no Warm reuse)", {
  frosty <- tibble::tribble(
    ~lon,  ~lat, ~year, ~mat_c, ~frost_days, ~prec_mm, ~pet_mm,
    0.25,  0.25, 2000L,   22.0,          30,     1200,    1500
  )

  result <- .mr_classify(frosty, window = "annual", water = "precip")

  # The manure zone helper calls this cell Warm; Figure 3A.5.2 does not call
  # it tropical.
  testthat::expect_equal(whep:::.climate_zone_from_mat(22), "Warm")
  testthat::expect_false(result$tropical)
  testthat::expect_equal(result$moisture_regime, "dry")
})

# Wet/dry rules (Table 11.1 footnote 4) ---------------------------------------

testthat::test_that("tropical rows are wet only above 1000 mm, 1000 is dry", {
  tropical <- tibble::tribble(
    ~lon,  ~lat, ~year, ~mat_c, ~frost_days, ~prec_mm, ~pet_mm,
    0.25,  0.25, 2000L,     25,           0,    999.9,    2000,
    0.75,  0.25, 2000L,     25,           0,   1000.0,    2000,
    1.25,  0.25, 2000L,     25,           0,   1000.1,    2000,
    1.75,  0.25, 2000L,     25,           0,   1200.0,    2000
  )

  result <- .mr_classify(tropical, window = "annual", water = "precip") |>
    dplyr::arrange(lon)

  testthat::expect_true(all(result$tropical))
  # The last row's ratio is 0.6: the tropical rule is MAP, not MAP:PET.
  testthat::expect_equal(result$moisture_regime, c("dry", "dry", "wet", "wet"))
})

testthat::test_that("other rows are wet only above a ratio of 1, 1 is dry", {
  temperate <- tibble::tribble(
    ~lon,  ~lat, ~year, ~mat_c, ~frost_days, ~prec_mm, ~pet_mm,
    0.25, 45.25, 2000L,     12,          60,      499,     500,
    0.75, 45.25, 2000L,     12,          60,      500,     500,
    1.25, 45.25, 2000L,     12,          60,      501,     500,
    1.75, 45.25, 2000L,     12,          60,     1500,    2000
  )

  result <- .mr_classify(temperate, window = "annual", water = "precip") |>
    dplyr::arrange(lon)

  testthat::expect_false(any(result$tropical))
  testthat::expect_equal(result$moisture_ratio, c(0.998, 1, 1.002, 0.75))
  # The last row has 1500 mm but a ratio of 0.75: dry outside the tropics.
  testthat::expect_equal(result$moisture_regime, c("dry", "dry", "wet", "dry"))
})

testthat::test_that("the edges hold on precipitation plus irrigation too", {
  edges <- tibble::tribble(
    ~lon,  ~lat, ~year, ~mat_c, ~frost_days, ~prec_mm, ~pet_mm, ~irrig_mm,
    0.25, 45.25, 2000L,     12,          60,      300,     500,       200,
    0.75, 45.25, 2000L,     12,          60,      300,     500,       201,
    1.25,  0.25, 2000L,     25,           0,      600,    2000,       400,
    1.75,  0.25, 2000L,     25,           0,      600,    2000,       401
  )

  result <- .mr_classify_irrig(edges, window = "annual") |>
    dplyr::arrange(lon)

  testthat::expect_equal(result$water_mm, c(500, 501, 1000, 1001))
  testthat::expect_equal(result$moisture_regime, c("dry", "wet", "dry", "wet"))
})

# Water basis -----------------------------------------------------------------

.mr_regimes <- function() {
  # One cell-year (MAT 15 degC, 30 frost days, 400 mm over 1000 mm PET) under
  # both regimes of one crop.
  tibble::tribble(
    ~water_regime, ~irrig_mm,
    "rainfed",             0,
    "irrigated",         700
  ) |>
    dplyr::mutate(
      lon = 0.25,
      lat = 40.25,
      year = 2000L,
      item_cbs_code = 2511L,
      mat_c = 15,
      frost_days = 30,
      prec_mm = 400,
      pet_mm = 1000
    )
}

testthat::test_that("irrigation turns a dry irrigated row wet", {
  with_irrig <- .mr_classify_irrig(.mr_regimes(), window = "annual") |>
    dplyr::arrange(water_regime)
  precip_only <- .mr_classify(
    .mr_regimes(),
    window = "annual",
    water = "precip"
  ) |>
    dplyr::arrange(water_regime)

  testthat::expect_equal(with_irrig$water_regime, c("irrigated", "rainfed"))
  testthat::expect_equal(with_irrig$water_mm, c(1100, 400))
  testthat::expect_equal(with_irrig$moisture_regime, c("wet", "dry"))
  testthat::expect_equal(precip_only$water_mm, c(400, 400))
  testthat::expect_equal(precip_only$moisture_regime, c("dry", "dry"))
  testthat::expect_true(
    all(stringr::str_detect(with_irrig$method_moisture_regime, ";precip_irrig"))
  )
  testthat::expect_true(
    all(stringr::str_detect(precip_only$method_moisture_regime, ";precip$"))
  )
  testthat::expect_false(rlang::has_name(precip_only, "irrig_mm"))
})

testthat::test_that("rainfed irrigation is a structural zero, never a value", {
  na_rainfed <- .mr_regimes() |>
    dplyr::mutate(
      irrig_mm = dplyr::if_else(water_regime == "rainfed", NA_real_, irrig_mm)
    )
  wet_rainfed <- .mr_regimes() |>
    dplyr::mutate(
      irrig_mm = dplyr::if_else(water_regime == "rainfed", 50, irrig_mm)
    )

  result <- .mr_classify_irrig(na_rainfed, window = "annual")

  testthat::expect_equal(
    .mr_value(dplyr::filter(result, water_regime == "rainfed"), irrig_mm, 2000),
    0
  )
  testthat::expect_false(anyNA(result$moisture_regime))
  testthat::expect_error(
    .mr_classify_irrig(wet_rainfed, window = "annual"),
    class = "whep_moisture_regime_domain"
  )
})

# Windows ---------------------------------------------------------------------

testthat::test_that("trailing_30 averages first, so one wet year stays dry", {
  # 29 years at 400 mm then one at 2000 mm, PET 1000 mm. The year alone is wet
  # (ratio 2); its 30-year mean is 453.3 mm (ratio 0.45), dry.
  fixture <- .mr_panel(years = 1971:2000, prec = c(rep(400, 29), 2000))

  annual <- .mr_classify(
    fixture,
    years = 2000L,
    window = "annual",
    water = "precip"
  )
  trailing <- .mr_classify(
    fixture,
    years = 2000L,
    window = "trailing_30",
    water = "precip"
  )

  testthat::expect_equal(annual$moisture_regime, "wet")
  testthat::expect_equal(trailing$moisture_regime, "dry")
  testthat::expect_equal(trailing$prec_mm, (29 * 400 + 2000) / 30)
})

testthat::test_that("trailing_30 classifies the mean, not the majority year", {
  # 16 dry years (ratio 0.9) and 14 wet ones (ratio 1.5). A majority vote over
  # annual classes says dry; the 30-year mean (1180 mm, ratio 1.18) is wet.
  fixture <- .mr_panel(
    years = 1971:2000,
    prec = c(rep(900, 16), rep(1500, 14))
  )

  annual <- .mr_classify(fixture, window = "annual", water = "precip")
  trailing <- .mr_classify(
    fixture,
    years = 2000L,
    window = "trailing_30",
    water = "precip"
  )

  testthat::expect_equal(sum(annual$moisture_regime == "dry"), 16L)
  testthat::expect_equal(trailing$prec_mm, 1180)
  testthat::expect_equal(trailing$moisture_regime, "wet")
})

testthat::test_that("the trailing window is exactly the 30 years y-29..y", {
  # A huge value in 1970 sits one year outside 2000's window and inside
  # 1999's. PET 1500 mm: 1000 mm alone is dry.
  prec <- dplyr::if_else(1960:2000 == 1970L, 1e5, 1000)
  fixture <- .mr_panel(years = 1960:2000, prec = prec, pet = 1500)

  result <- .mr_classify(
    fixture,
    years = c(1999L, 2000L),
    window = "trailing_30",
    water = "precip"
  )

  testthat::expect_equal(.mr_value(result, prec_mm, 2000L), 1000)
  testthat::expect_equal(.mr_value(result, moisture_regime, 2000L), "dry")
  testthat::expect_equal(
    .mr_value(result, prec_mm, 1999L),
    (29 * 1000 + 1e5) / 30
  )
  testthat::expect_equal(.mr_value(result, moisture_regime, 1999L), "wet")
})

testthat::test_that("every window input is averaged, temperature included", {
  # MAT crosses 18 degC only in the final year: the annual window calls 2000
  # tropical, the trailing mean (about 12.2 degC) does not.
  fixture <- .mr_panel(
    years = 1971:2000,
    mat = c(rep(12, 29), 19),
    frost = 0,
    prec = 1200,
    pet = 1500
  )

  annual <- .mr_classify(
    fixture,
    years = 2000L,
    window = "annual",
    water = "precip"
  )
  trailing <- .mr_classify(fixture, years = 2000L, water = "precip")

  testthat::expect_true(annual$tropical)
  testthat::expect_equal(annual$moisture_regime, "wet")
  testthat::expect_equal(trailing$mat_c, (29 * 12 + 19) / 30)
  testthat::expect_false(trailing$tropical)
  testthat::expect_equal(trailing$moisture_regime, "dry")
})

testthat::test_that("the normal window holds one fixed period for every year", {
  fixture <- .mr_panel(prec = 500 + (1901:1935 - 1901) * 10)

  result <- .mr_classify(
    fixture,
    years = c(1880L, 1920L, 1935L),
    window = "normal",
    water = "precip",
    normal_period = 1906:1915
  )

  testthat::expect_equal(result$prec_mm, rep(500 + 10 * 9.5, 3))
  testthat::expect_true(
    all(
      result$method_moisture_regime ==
        "ipcc2019_wet_dry;normal_1906_1915;precip"
    )
  )
})

testthat::test_that("the default normal is 1991-2020", {
  fixture <- .mr_panel(years = 1901:2020, prec = 300 + (1901:2020 - 1901))

  result <- .mr_classify(
    fixture,
    years = 2020L,
    window = "normal",
    water = "precip"
  )

  testthat::expect_equal(result$prec_mm, mean(300 + (1991:2020 - 1901)))
  testthat::expect_equal(
    result$method_moisture_regime,
    "ipcc2019_wet_dry;normal_1991_2020;precip"
  )
})

testthat::test_that("an invalid normal period aborts", {
  testthat::expect_error(
    .mr_classify(
      .mr_panel(),
      window = "normal",
      water = "precip",
      normal_period = c(1906L, 1910L)
    ),
    class = "whep_moisture_regime_period"
  )
  testthat::expect_error(
    .mr_classify(
      .mr_panel(),
      window = "normal",
      water = "precip",
      normal_period = integer()
    ),
    class = "whep_moisture_regime_period"
  )
})

testthat::test_that("an unknown window or water basis aborts", {
  testthat::expect_error(
    .mr_classify(.mr_panel(), window = "decadal", water = "precip"),
    class = "rlang_error"
  )
  testthat::expect_error(
    .mr_classify(.mr_panel(), water = "irrigation"),
    class = "rlang_error"
  )
})

# Years outside the record ----------------------------------------------------

.mr_ramp <- function() {
  # 500 mm in 1901 rising 10 mm a year, so every held climatology is a
  # distinct, checkable number: 1901-1930 averages 645 mm, 1906-1935 695 mm.
  .mr_panel(prec = 500 + (1901:1935 - 1901) * 10)
}

testthat::test_that("a year before the record takes the 1901-30 climatology", {
  result <- .mr_classify(
    .mr_ramp(),
    years = 1880L,
    window = "annual",
    water = "precip"
  )

  testthat::expect_equal(result$prec_mm, 645)
  testthat::expect_equal(
    result$method_moisture_regime,
    "ipcc2019_wet_dry;annual;precip;climatology_1901_1930_1of1"
  )
  testthat::expect_false(is.na(result$moisture_regime))
})

testthat::test_that("a trailing window reaching before 1901 is filled", {
  result <- .mr_classify(
    .mr_ramp(),
    years = c(1880L, 1910L, 1930L),
    water = "precip"
  )

  # 1910: 1881-1900 take the climatology (20 years at 645 mm); 1901-1910 are
  # measured (500..590 mm, mean 545 mm).
  testthat::expect_equal(
    .mr_value(result, prec_mm, 1910L),
    (20 * 645 + 10 * 545) / 30
  )
  testthat::expect_equal(
    .mr_value(result, method_moisture_regime, 1910L),
    "ipcc2019_wet_dry;trailing_30;precip;climatology_1901_1930_20of30"
  )
  testthat::expect_equal(.mr_value(result, prec_mm, 1880L), 645)
  testthat::expect_equal(
    .mr_value(result, method_moisture_regime, 1880L),
    "ipcc2019_wet_dry;trailing_30;precip;climatology_1901_1930_30of30"
  )
  # 1930's window is 1901-1930: fully measured, so no climatology label.
  testthat::expect_equal(.mr_value(result, prec_mm, 1930L), 645)
  testthat::expect_equal(
    .mr_value(result, method_moisture_regime, 1930L),
    "ipcc2019_wet_dry;trailing_30;precip"
  )
})

testthat::test_that("a year after the record holds the closing climatology", {
  result <- .mr_classify(
    .mr_ramp(),
    years = 1940L,
    window = "annual",
    water = "precip"
  )

  testthat::expect_equal(result$prec_mm, 695)
  testthat::expect_equal(
    result$method_moisture_regime,
    "ipcc2019_wet_dry;annual;precip;climatology_1906_1935_1of1"
  )
})

testthat::test_that("a hole in the climatology window is not averaged over", {
  # 1905 sits inside the 1901-1930 climatology. Averaging the other 29 years
  # would quietly hand 1880 a climatology one year short.
  holed <- .mr_ramp() |>
    dplyr::mutate(prec_mm = dplyr::if_else(year == 1905L, NA_real_, prec_mm))

  testthat::expect_message(
    result <- .mr_classify(
      holed,
      years = 1880L,
      window = "annual",
      water = "precip"
    ),
    class = "whep_moisture_regime_unclassified"
  )

  testthat::expect_true(is.na(result$prec_mm))
  testthat::expect_true(is.na(result$moisture_regime))
  testthat::expect_equal(
    result$method_moisture_regime,
    paste0(
      "ipcc2019_wet_dry;annual;precip;climatology_1901_1930_1of1;",
      "missing=prec_mm"
    )
  )
})

testthat::test_that("an interior hole in the record aborts", {
  gapped <- .mr_panel(years = c(1901:1910, 1912:1935))

  testthat::expect_error(
    .mr_classify(gapped, years = 1935L, water = "precip"),
    "no data for"
  )
})

testthat::test_that("years = NULL classifies every year of the record", {
  result <- .mr_classify(.mr_panel(), window = "annual", water = "precip")

  testthat::expect_equal(result$year, 1901:1935)
})

# Missing values: stamped, never zero-filled ----------------------------------

testthat::test_that("a missing climate value leaves the row unclassified", {
  fixture <- dplyr::bind_rows(
    .mr_panel(years = 1971:2000, lon = 0.25),
    .mr_panel(years = 1971:2000, lon = 0.75)
  ) |>
    dplyr::mutate(
      prec_mm = dplyr::if_else(lon == 0.25 & year == 1990L, NA_real_, prec_mm)
    )

  testthat::expect_message(
    annual <- .mr_classify(
      fixture,
      years = 1989:1991,
      window = "annual",
      water = "precip"
    ),
    class = "whep_moisture_regime_unclassified"
  )
  hole <- dplyr::filter(annual, lon == 0.25, year == 1990L)

  testthat::expect_true(is.na(hole$moisture_regime))
  testthat::expect_true(is.na(hole$water_mm))
  testthat::expect_equal(
    hole$method_moisture_regime,
    "ipcc2019_wet_dry;annual;precip;missing=prec_mm"
  )
  testthat::expect_equal(sum(is.na(annual$moisture_regime)), 1L)

  # The hole poisons every trailing window that contains 1990, and no other.
  testthat::expect_message(
    trailing <- .mr_classify(fixture, years = 2000L, water = "precip"),
    class = "whep_moisture_regime_unclassified"
  )
  testthat::expect_true(
    is.na(.mr_value(
      dplyr::filter(trailing, lon == 0.25),
      moisture_regime,
      2000
    ))
  )
  testthat::expect_false(
    is.na(.mr_value(
      dplyr::filter(trailing, lon == 0.75),
      moisture_regime,
      2000
    ))
  )
})

testthat::test_that("a cell-year with no row is missing, not zero", {
  fixture <- dplyr::bind_rows(
    .mr_panel(years = 1971:2000, lon = 0.25),
    .mr_panel(years = c(1971:1984, 1986:2000), lon = 0.75)
  )

  testthat::expect_message(
    result <- .mr_classify(fixture, years = 2000L, water = "precip"),
    class = "whep_moisture_regime_unclassified"
  )
  gap <- dplyr::filter(result, lon == 0.75)

  testthat::expect_true(is.na(gap$moisture_regime))
  testthat::expect_equal(
    gap$method_moisture_regime,
    paste0(
      "ipcc2019_wet_dry;trailing_30;precip;",
      "missing=mat_c+frost_days+prec_mm+pet_mm"
    )
  )
})

testthat::test_that("an irrigated series needs irrigation every window year", {
  # Rainfed wheat every year; irrigated wheat only in 2000. The cell climate is
  # complete, so the irrigated row classifies on precipitation alone but not on
  # precipitation plus a 30-year irrigation mean it does not have.
  rainfed <- .mr_panel(years = 1971:2000, prec = 400) |>
    dplyr::mutate(item_cbs_code = 2511L, water_regime = "rainfed", irrig_mm = 0)
  irrigated <- .mr_panel(years = 2000L, prec = 400) |>
    dplyr::mutate(
      item_cbs_code = 2511L,
      water_regime = "irrigated",
      irrig_mm = 700
    )
  fixture <- dplyr::bind_rows(rainfed, irrigated)

  testthat::expect_message(
    with_irrig <- .mr_classify_irrig(fixture, years = 2000L),
    class = "whep_moisture_regime_unclassified"
  )
  precip_only <- .mr_classify(fixture, years = 2000L, water = "precip")

  testthat::expect_equal(
    with_irrig |>
      dplyr::filter(water_regime == "irrigated") |>
      dplyr::pull(method_moisture_regime),
    "ipcc2019_wet_dry;trailing_30;precip_irrig;missing=irrig_mm"
  )
  testthat::expect_equal(
    with_irrig |>
      dplyr::filter(water_regime == "rainfed") |>
      dplyr::pull(moisture_regime),
    "dry"
  )
  testthat::expect_false(anyNA(precip_only$moisture_regime))
})

testthat::test_that("irrigation is averaged per crop and regime", {
  years <- 1971:2000
  rice <- .mr_panel(years = years, prec = 400) |>
    dplyr::mutate(item_cbs_code = 2807L, irrig_mm = 900)
  wheat <- .mr_panel(years = years, prec = 400) |>
    dplyr::mutate(item_cbs_code = 2511L, irrig_mm = c(rep(0, 29), 3000))
  fixture <- dplyr::bind_rows(rice, wheat) |>
    dplyr::mutate(water_regime = "irrigated")

  result <- .mr_classify_irrig(fixture, years = 2000L) |>
    dplyr::arrange(item_cbs_code)

  testthat::expect_equal(result$irrig_mm, c(100, 900))
  testthat::expect_equal(result$moisture_regime, c("dry", "wet"))
})

testthat::test_that("a separate record averages only the irrigated years", {
  # The record holds irrigated wheat in 12 of the 30 window years, 1989-2000,
  # at 10 mm a year more each year; precipitation rises by 20 mm a year.
  climate <- .mr_panel(years = 1971:2000, prec = 300 + 20 * (0:29)) |>
    dplyr::mutate(item_cbs_code = 2511L, water_regime = "irrigated")
  record <- tibble::tibble(
    lon = 0.25,
    lat = 45.25,
    item_cbs_code = 2511L,
    water_regime = "irrigated",
    year = 1989:2000,
    irrig_mm = 100 + 10 * (0:11)
  )

  result <- .mr_classify(
    climate,
    years = 2000L,
    water = "precip_irrig",
    irrigation = record
  )

  testthat::expect_equal(result$irrig_mm, mean(100 + 10 * (0:11)))
  # Climate stays the 30-year mean, not the mean of the irrigated years.
  testthat::expect_equal(result$prec_mm, mean(300 + 20 * (0:29)))
  testthat::expect_equal(result$moisture_ratio, (590 + 155) / 1000)
  testthat::expect_identical(result$moisture_regime, "dry")
  testthat::expect_identical(
    result$method_moisture_regime,
    "ipcc2019_wet_dry;trailing_30;precip_irrig;irrig_years_12of30"
  )

  # A full record carries no count, and an annual window counts 1 of 1.
  full <- dplyr::mutate(
    tidyr::expand_grid(record[1, -5], year = 1971:2000),
    irrig_mm = 100
  )
  testthat::expect_identical(
    .mr_classify_irrig(
      climate,
      years = 2000L,
      irrigation = full
    )$method_moisture_regime,
    "ipcc2019_wet_dry;trailing_30;precip_irrig"
  )
})

testthat::test_that("a held record year with no depth still fails closed", {
  climate <- .mr_panel(years = 1971:2000) |>
    dplyr::mutate(item_cbs_code = 2511L, water_regime = "irrigated")
  record <- tibble::tibble(
    lon = 0.25,
    lat = 45.25,
    item_cbs_code = 2511L,
    water_regime = "irrigated",
    year = 1989:2000,
    irrig_mm = c(NA, rep(700, 11))
  )

  testthat::expect_message(
    result <- .mr_classify_irrig(climate, years = 2000L, irrigation = record),
    class = "whep_moisture_regime_unclassified"
  )
  testthat::expect_true(is.na(result$moisture_regime))
  testthat::expect_true(is.na(result$irrig_mm))
  testthat::expect_match(result$method_moisture_regime, "missing=irrig_mm$")

  # A missing climate year is not excused by the irrigation rule.
  holed <- dplyr::mutate(
    climate,
    prec_mm = dplyr::if_else(year == 1975L, NA_real_, prec_mm)
  )
  testthat::expect_message(
    holed_result <- .mr_classify_irrig(
      holed,
      years = 2000L,
      irrigation = dplyr::mutate(record, irrig_mm = 700)
    ),
    class = "whep_moisture_regime_unclassified"
  )
  testthat::expect_true(is.na(holed_result$moisture_regime))
  testthat::expect_match(
    holed_result$method_moisture_regime,
    "irrig_years_12of30;missing=prec_mm$"
  )
})

testthat::test_that("a zero PET leaves the row unclassified, never Inf", {
  fixture <- tibble::tribble(
    ~lon,  ~lat, ~year, ~mat_c, ~frost_days, ~prec_mm, ~pet_mm,
    0.25, 45.25, 2000L,     12,          60,      500,       0,
    0.75, 45.25, 2000L,     12,          60,      500,     400
  )

  testthat::expect_message(
    result <- .mr_classify(fixture, window = "annual", water = "precip"),
    class = "whep_moisture_regime_unclassified"
  )
  result <- dplyr::arrange(result, lon)

  testthat::expect_true(is.na(result$moisture_ratio[1]))
  testthat::expect_true(is.na(result$moisture_regime[1]))
  testthat::expect_equal(
    result$method_moisture_regime[1],
    "ipcc2019_wet_dry;annual;precip;pet_not_positive"
  )
  testthat::expect_equal(result$moisture_regime[2], "wet")
})

# Contract aborts -------------------------------------------------------------

testthat::test_that("a missing required column aborts by class", {
  testthat::expect_error(
    .mr_classify(dplyr::select(.mr_panel(), -pet_mm), water = "precip"),
    class = "whep_moisture_regime_columns"
  )
  testthat::expect_error(
    .mr_classify(dplyr::select(.mr_panel(), -frost_days), water = "precip"),
    class = "whep_moisture_regime_columns"
  )
  # precip_irrig needs the irrigation column; precip does not.
  testthat::expect_error(
    .mr_classify(.mr_panel(), water = "precip_irrig"),
    class = "whep_moisture_regime_columns"
  )
  testthat::expect_no_error(.mr_classify(.mr_panel(), water = "precip"))
})

testthat::test_that("an empty table aborts", {
  testthat::expect_error(
    .mr_classify(.mr_panel()[0, ], water = "precip"),
    class = "whep_moisture_regime_empty"
  )
})

testthat::test_that("a duplicated key aborts", {
  doubled <- dplyr::bind_rows(.mr_panel(), .mr_panel())

  testthat::expect_error(
    .mr_classify(doubled, water = "precip"),
    class = "whep_moisture_regime_key"
  )
})

testthat::test_that("two climates for one cell-year abort", {
  clash <- .mr_regimes() |>
    dplyr::mutate(prec_mm = c(400, 410))

  testthat::expect_error(
    .mr_classify(clash, window = "annual"),
    class = "whep_moisture_regime_climate"
  )
})

testthat::test_that("out-of-domain inputs abort", {
  negative <- dplyr::mutate(.mr_panel(), prec_mm = -1)
  frost <- dplyr::mutate(.mr_panel(), frost_days = 400)
  label <- dplyr::mutate(.mr_regimes(), water_regime = c("rainfed", "flooded"))

  testthat::expect_error(
    .mr_classify(negative, water = "precip"),
    class = "whep_moisture_regime_domain"
  )
  testthat::expect_error(
    .mr_classify(frost, water = "precip"),
    class = "whep_moisture_regime_domain"
  )
  testthat::expect_error(
    .mr_classify(label, window = "annual"),
    class = "whep_moisture_regime_domain"
  )
})

testthat::test_that("a zero-filled PET column is refused, not classified wet", {
  vacuous <- dplyr::mutate(.mr_panel(), pet_mm = 0)

  expect_supplied_guard(
    identity = all(!is.na(vacuous$pet_mm)),
    guard = .mr_classify(vacuous, water = "precip")
  )
})

testthat::test_that("an all-zero irrigation layer is refused", {
  vacuous <- .mr_regimes() |>
    dplyr::mutate(irrig_mm = 0)

  expect_supplied_guard(
    identity = all(!is.na(vacuous$irrig_mm)),
    guard = .mr_classify_irrig(vacuous, window = "annual")
  )
})

testthat::test_that("classifier supports pure polity_code across shared cells with parity", {
  # Two polities sharing one cell (9.25, 47.75), zero area_code column.
  # Before Policy 11 migration, polity_code was omitted from .moisture_series_key()
  # so two polities sharing a cell triggered a duplicate-key abort.
  pol_base <- tibble::tribble(
    ~polity_code,    ~water_regime, ~irrig_mm,
    "DEU-1990-2025", "rainfed",     0,
    "DEU-1990-2025", "irrigated",   700,
    "CHE-1800-2025", "rainfed",     0,
    "CHE-1800-2025", "irrigated",   200
  ) |>
    dplyr::mutate(
      lon = 9.25,
      lat = 47.75,
      year = 2010L,
      item_cbs_code = 2514L,
      mat_c = 15,
      frost_days = 30,
      prec_mm = 400,
      pet_mm = 1000
    )
  out_pol <- .mr_classify_irrig(pol_base, window = "annual") |>
    dplyr::arrange(.data$polity_code, .data$water_regime)

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_equal(nrow(out_pol), 4L)
  testthat::expect_equal(
    out_pol$water_mm,
    c(600, 400, 1100, 400),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out_pol$moisture_regime,
    c("dry", "dry", "wet", "dry")
  )

  # Separate irrigation record on native polity_code without area_code.
  pol_climate <- dplyr::select(pol_base, -"irrig_mm")
  pol_irrig <- dplyr::select(
    pol_base,
    "lon",
    "lat",
    "polity_code",
    "item_cbs_code",
    "water_regime",
    "year",
    "irrig_mm"
  )
  out_sep <- .mr_classify(
    pol_climate,
    years = 2010L,
    window = "annual",
    water = "precip_irrig",
    irrigation = pol_irrig
  ) |>
    dplyr::arrange(.data$polity_code, .data$water_regime)
  testthat::expect_false("area_code" %in% names(out_sep))
  testthat::expect_equal(out_sep$water_mm, out_pol$water_mm, tolerance = 1e-12)
})

testthat::test_that("build_cell_moisture_regime succeeds when polycell_support has only polity_code (whep#1811)", {
  poly_support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    9.25, 47.75, "DEU-1990-2025", 1990L,       2025L,     3000,          3000
  )
  engine_inputs <- list(
    country_areas = tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
      2010L, "DEU-1990-2025", 56L,             100,                40
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
      9.25, 47.75, 56L,             1
    ),
    gridded_cropland = tibble::tribble(
      ~lon, ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
      9.25, 47.75, 2010L, 200,          100
    )
  )
  climate <- tibble::tribble(
    ~lon, ~lat,  ~year, ~mean_annual_temp_c, ~annual_precip_mm, ~annual_pet_mm, ~annual_frost_days,
    9.25, 47.75, 2010L, 12,                  400,               1000,           30
  )
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) poly_support,
    .sci_read_engine_inputs = function() engine_inputs,
    .package = "whep"
  )

  # Direct fallback in .cmr_regime_areas() (lines 1083-1088).
  areas <- suppressMessages(
    whep:::.cmr_regime_areas(list(), needed = 2010L)
  )
  testthat::expect_true("polity_code" %in% names(areas))
  testthat::expect_false("area_code" %in% names(areas))
  testthat::expect_equal(areas$irrigated_ha, 40, tolerance = 1e-12)

  # Full wrapper fallback in build_cell_moisture_regime() (lines 288-292).
  out <- suppressMessages(whep::build_cell_moisture_regime(
    years = 2010L,
    window = "annual",
    water = "precip",
    data = list(climate = climate)
  ))
  testthat::expect_identical(nrow(out), 2L)
  testthat::expect_true("polity_code" %in% names(out))
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_setequal(out$water_regime, c("rainfed", "irrigated"))
  testthat::expect_true(all(out$moisture_regime == "dry"))
})

# Partition, conservation, and edge-case invariants ---------------------------

.mr_wrap_climate <- function(years = 2001:2010) {
  tidyr::expand_grid(
    tibble::tribble(
      ~lon, ~lat,  ~annual_precip_mm, ~mean_annual_temp_c, ~annual_frost_days,
      9.25, 47.75, 600,               12,                  40,
      9.75, 47.75, 1200,              12,                  40
    ),
    year = as.integer(years)
  ) |>
    dplyr::mutate(annual_pet_mm = 1000)
}

.mr_wrap_crop <- function(years = 2001:2010) {
  tidyr::expand_grid(
    tibble::tribble(
      ~lon, ~lat,  ~lpjml_crop, ~irrig_mm_irrigated, ~stand_frac_irrigated,
      9.25, 47.75, "maize",     500,                 0.4,
      9.75, 47.75, "maize",     150,                 0.3
    ),
    year = as.integer(years)
  ) |>
    dplyr::mutate(
      irrig_mm_rainfed = 0,
      stand_frac_rainfed = 0.2,
      lpjml_version = "LPJmL 6.1.1",
      lpjml_git_hash = "0000000",
      lpjml_run = "fixture/test"
    )
}

.mr_wrap_areas <- function(years = 2001:2010) {
  tidyr::expand_grid(
    tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
      9.25, 47.75, "DEU-1990-2025", 56L,             30,          50,
      9.25, 47.75, "CHE-1800-2025", 56L,             20,          0,
      9.75, 47.75, "DEU-1990-2025", 56L,             40,          25
    ),
    year = as.integer(years)
  )
}

testthat::test_that("wet/dry partition, ratio identity, and irrigation monotonicity hold across windows", {
  # Four climate regimes (temperate dry, temperate wet, tropical dry,
  # tropical wet) under rainfed and irrigated rows across 35 years.
  cells <- tibble::tribble(
    ~lon, ~lat,  ~mat_c, ~frost_days, ~prec_mm, ~pet_mm,
    0.25, 45.25, 12,     40,          500,      1000,
    0.75, 45.25, 12,     40,          1200,     1000,
    1.25,  0.25, 25,      0,          800,      2000,
    1.75,  0.25, 25,      0,          1100,     2000
  )
  regimes <- tibble::tribble(
    ~water_regime, ~irrig_mm,
    "rainfed",     0,
    "irrigated",   600
  )
  panel <- tidyr::expand_grid(cells, regimes, year = 1971:2005) |>
    dplyr::mutate(
      polity_code = "ESP-1939-2025",
      item_cbs_code = 2511L
    )

  for (win in c("annual", "trailing_30", "normal")) {
    p_only <- .mr_classify(
      panel,
      years = c(2000L, 2005L),
      window = win,
      water = "precip",
      normal_period = 1981:2000
    )
    p_irr <- .mr_classify_irrig(
      panel,
      years = c(2000L, 2005L),
      window = win,
      normal_period = 1981:2000
    )

    # Exact partition and ratio identities on both bases.
    for (res in list(p_only, p_irr)) {
      n_wet <- sum(res$moisture_regime == "wet", na.rm = TRUE)
      n_dry <- sum(res$moisture_regime == "dry", na.rm = TRUE)
      n_na <- sum(is.na(res$moisture_regime))
      testthat::expect_identical(n_wet + n_dry + n_na, nrow(res))
      testthat::expect_identical(n_na, 0L)
      testthat::expect_equal(
        res$moisture_ratio,
        res$water_mm / res$pet_mm,
        tolerance = 1e-12
      )
      expected_wet <- dplyr::if_else(
        res$tropical,
        res$water_mm > 1000,
        res$moisture_ratio > 1
      )
      testthat::expect_identical(res$moisture_regime == "wet", expected_wet)
    }

    # Water accounting and monotonicity: irrigation never flips wet -> dry
    # and never changes the tropical flag.
    testthat::expect_equal(p_only$water_mm, p_only$prec_mm, tolerance = 1e-12)
    testthat::expect_equal(
      p_irr$water_mm,
      p_irr$prec_mm + p_irr$irrig_mm,
      tolerance = 1e-12
    )
    testthat::expect_identical(p_irr$tropical, p_only$tropical)
    testthat::expect_false(any(
      p_only$moisture_regime == "wet" & p_irr$moisture_regime == "dry"
    ))
    # Adding 600 mm flips the dry irrigated rows (both temperate and tropical).
    flipped <- p_only$moisture_regime == "dry" &
      p_irr$moisture_regime == "wet"
    testthat::expect_true(all(p_irr$water_regime[flipped] == "irrigated"))
    testthat::expect_gt(sum(flipped), 0L)
  }
})

testthat::test_that("tropical zero-PET and combined missing+zero-PET reasons are stamped cleanly", {
  fixture <- tibble::tribble(
    ~lon, ~lat,  ~year, ~mat_c,   ~frost_days, ~prec_mm, ~pet_mm,
    0.25,  0.25, 2000L, 25,       0,           1500,     0,
    0.75, 45.25, 2000L, NA_real_, 30,          600,      0,
    1.25, 45.25, 2000L, 12,       30,          600,      1000
  )

  testthat::expect_message(
    out <- .mr_classify(fixture, window = "annual", water = "precip"),
    class = "whep_moisture_regime_unclassified"
  )
  out <- dplyr::arrange(out, .data$lon)

  # Even for tropical water > 1000 mm, zero PET yields NA ratio and unclassified.
  testthat::expect_true(out$tropical[1])
  testthat::expect_true(is.na(out$moisture_ratio[1]))
  testthat::expect_true(is.na(out$moisture_regime[1]))
  testthat::expect_identical(
    out$method_moisture_regime[1],
    "ipcc2019_wet_dry;annual;precip;pet_not_positive"
  )
  # Combined missing climate variable + zero PET keeps exact reason ordering.
  testthat::expect_true(is.na(out$moisture_regime[2]))
  testthat::expect_identical(
    out$method_moisture_regime[2],
    "ipcc2019_wet_dry;annual;precip;missing=mat_c;pet_not_positive"
  )
  testthat::expect_identical(out$moisture_regime[3], "dry")
})

testthat::test_that("multi-cell multi-year trailing_30 fast path matches direct window means", {
  yrs <- 1960L:2005L
  c1 <- .mr_panel(
    years = yrs,
    prec = 400 + seq_along(yrs) * 15,
    pet = 900 + seq_along(yrs) * 5,
    mat = 10 + seq_along(yrs) * 0.05,
    frost = 50 - seq_along(yrs) * 0.5,
    lon = 0.25,
    lat = 45.25
  )
  c2 <- .mr_panel(
    years = yrs,
    prec = 1400 - seq_along(yrs) * 20,
    pet = 1100 + seq_along(yrs) * 2,
    mat = 20 - seq_along(yrs) * 0.1,
    frost = 5,
    lon = 0.75,
    lat = 10.25
  )
  panel <- dplyr::bind_rows(c1, c2)
  req <- c(1992L, 1998L, 2005L)

  out <- .mr_classify(
    panel,
    years = req,
    window = "trailing_30",
    water = "precip"
  )
  for (x_lon in c(0.25, 0.75)) {
    for (yr in req) {
      win <- (yr - 29L):yr
      sub <- panel[panel$lon == x_lon & panel$year %in% win, ]
      row <- out[out$lon == x_lon & out$year == yr, ]
      testthat::expect_equal(row$prec_mm, mean(sub$prec_mm), tolerance = 1e-12)
      testthat::expect_equal(row$pet_mm, mean(sub$pet_mm), tolerance = 1e-12)
      testthat::expect_equal(row$mat_c, mean(sub$mat_c), tolerance = 1e-12)
      testthat::expect_equal(
        row$frost_days,
        mean(sub$frost_days),
        tolerance = 1e-12
      )
    }
  }
})

testthat::test_that("trailing_30 window spanning past both record ends stamps both climatologies", {
  # 10-year record 1901-1910 (prec rises 100 mm/yr, mean 550 mm).
  # Year 1915's 30-year window (1886-1915) extends 15 yrs before and 5 after.
  short <- .mr_panel(
    years = 1901:1910,
    prec = 100 * (1:10),
    pet = 1000
  )
  out <- .mr_classify(
    short,
    years = c(1895L, 1915L),
    window = "trailing_30",
    water = "precip"
  ) |>
    dplyr::arrange(.data$year)

  testthat::expect_equal(out$prec_mm, c(550, 550), tolerance = 1e-12)
  testthat::expect_identical(
    out$method_moisture_regime[1],
    "ipcc2019_wet_dry;trailing_30;precip;climatology_1901_1910_30of30"
  )
  testthat::expect_identical(
    out$method_moisture_regime[2],
    paste0(
      "ipcc2019_wet_dry;trailing_30;precip;",
      "climatology_1901_1910_15of30;climatology_1901_1910_5of30"
    )
  )
})

testthat::test_that("all-rainfed precip_irrig succeeds with zero depth and bad keys/domains abort", {
  rf_only <- .mr_panel(years = 2000L) |>
    dplyr::mutate(water_regime = "rainfed", irrig_mm = 0)
  out <- .mr_classify_irrig(rf_only, window = "annual")
  testthat::expect_equal(out$irrig_mm, 0)
  testthat::expect_equal(out$water_mm, 600)
  testthat::expect_identical(out$moisture_regime, "dry")

  # Missing key value aborts with whep_moisture_regime_key.
  na_key <- dplyr::mutate(.mr_panel(years = 2000L), lon = NA_real_)
  testthat::expect_error(
    .mr_classify(na_key, window = "annual"),
    class = "whep_moisture_regime_key"
  )
  # Negative PET and negative irrigation abort with whep_moisture_regime_domain.
  neg_pet <- dplyr::mutate(.mr_panel(years = 2000L), pet_mm = -10)
  testthat::expect_error(
    .mr_classify(neg_pet, window = "annual"),
    class = "whep_moisture_regime_domain"
  )
  neg_irr <- .mr_regimes() |>
    dplyr::mutate(
      irrig_mm = dplyr::if_else(water_regime == "irrigated", -5, 0)
    )
  testthat::expect_error(
    .mr_classify_irrig(neg_irr, window = "annual"),
    class = "whep_moisture_regime_domain"
  )
})

testthat::test_that("build_cell_moisture_regime supports normal window, reporting_polity_code entry, and block parity", {
  yrs <- 2001:2005
  clim <- .mr_wrap_climate(yrs) |>
    dplyr::mutate(
      annual_precip_mm = .data$annual_precip_mm + 20 * (.data$year - 2001L)
    )
  crop <- .mr_wrap_crop(yrs)
  areas <- .mr_wrap_areas(yrs)
  d <- list(climate = clim, crop_depth = crop, regime_areas = areas)

  # Normal window over years inside normal_period gives identical climate mean.
  norm_p <- whep::build_cell_moisture_regime(
    years = c(2002L, 2004L),
    window = "normal",
    water = "precip",
    data = d,
    config = list(normal_period = 2001:2005)
  )
  testthat::expect_identical(
    unique(norm_p$method_moisture_regime),
    "ipcc2019_wet_dry;normal_2001_2005;precip"
  )
  y2002 <- norm_p[norm_p$year == 2002L, ]
  y2004 <- norm_p[norm_p$year == 2004L, ]
  testthat::expect_equal(y2002$prec_mm, y2004$prec_mm, tolerance = 1e-12)
  testthat::expect_equal(
    unique(y2002$prec_mm[y2002$lon == 9.25]),
    600 + 20 * mean(0:4),
    tolerance = 1e-12
  )

  # Same under precip_irrig with max_rows = 1 block parity.
  norm_i <- whep::build_cell_moisture_regime(
    years = c(2002L, 2004L),
    window = "normal",
    water = "precip_irrig",
    data = d,
    config = list(normal_period = 2001:2005, max_rows = 1e6)
  )
  norm_i_blk <- whep::build_cell_moisture_regime(
    years = c(2002L, 2004L),
    window = "normal",
    water = "precip_irrig",
    data = d,
    config = list(normal_period = 2001:2005, max_rows = 1)
  )
  testthat::expect_identical(norm_i_blk, norm_i)
  irr_a <- norm_i[
    norm_i$lon == 9.25 &
      norm_i$water_regime == "irrigated" &
      norm_i$year == 2002L,
  ]
  testthat::expect_equal(irr_a$water_mm, 640 + 500, tolerance = 1e-12)
  testthat::expect_identical(irr_a$moisture_regime, "wet")

  # reporting_polity_code-only regime_areas enters cleanly.
  rp_areas <- areas[areas$year == 2005L, ] |>
    dplyr::rename(reporting_polity_code = "polity_code")
  rp_out <- whep::build_cell_moisture_regime(
    years = 2005L,
    window = "annual",
    water = "precip",
    data = list(climate = clim[clim$year == 2005L, ], regime_areas = rp_areas)
  )
  testthat::expect_true("polity_code" %in% names(rp_out))
  testthat::expect_false("area_code" %in% names(rp_out))
  testthat::expect_setequal(
    rp_out$polity_code,
    c("DEU-1990-2025", "CHE-1800-2025")
  )
})

testthat::test_that("build_cell_moisture_regime handles 0-row, zero-ha, duplicate-area, and rainfed-only edge cases", {
  clim <- .mr_wrap_climate(2010L)

  # 0-row regime_areas emits area_years message and returns typed 0-row schema.
  empty_areas <- tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    item_prod_code = integer(),
    year = integer(),
    rainfed_ha = double(),
    irrigated_ha = double()
  )
  testthat::expect_message(
    out_empty <- whep::build_cell_moisture_regime(
      years = 2010L,
      window = "annual",
      water = "precip",
      data = list(climate = clim, regime_areas = empty_areas)
    ),
    class = "whep_moisture_regime_area_years"
  )
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_true(all(
    names(whep:::.cmr_prototype("polity_code")) %in% names(out_empty)
  ))

  # All-zero hectares returns 0-row tibble without error.
  zero_areas <- .mr_wrap_areas(2010L) |>
    dplyr::mutate(rainfed_ha = 0, irrigated_ha = 0)
  out_zero <- whep::build_cell_moisture_regime(
    years = 2010L,
    window = "annual",
    water = "precip",
    data = list(climate = clim, regime_areas = zero_areas)
  )
  testthat::expect_identical(nrow(out_zero), 0L)
  testthat::expect_identical(names(out_zero), names(out_empty))

  # All-rainfed areas abort under precip_irrig but succeed under precip.
  rf_areas <- .mr_wrap_areas(2010L) |>
    dplyr::mutate(irrigated_ha = 0)
  testthat::expect_error(
    whep::build_cell_moisture_regime(
      years = 2010L,
      window = "annual",
      water = "precip_irrig",
      data = list(climate = clim, regime_areas = rf_areas)
    ),
    class = "whep_absent_input"
  )
  out_rf <- whep::build_cell_moisture_regime(
    years = 2010L,
    window = "annual",
    water = "precip",
    data = list(climate = clim, regime_areas = rf_areas)
  )
  testthat::expect_true(all(out_rf$water_regime == "rainfed"))

  # Irrigated only in historical window year (not requested year): classifies
  # requested rainfed year cleanly without requiring crop_depth.
  hist_clim <- .mr_wrap_climate(1981:2010)
  hist_areas <- .mr_wrap_areas(1981:2010) |>
    dplyr::mutate(
      irrigated_ha = dplyr::if_else(.data$year == 1981L, 10, 0)
    )
  out_hist <- whep::build_cell_moisture_regime(
    years = 2010L,
    window = "trailing_30",
    water = "precip_irrig",
    data = list(climate = hist_clim, regime_areas = hist_areas)
  )
  testthat::expect_true(all(out_hist$water_regime == "rainfed"))
  testthat::expect_true(all(out_hist$irrig_mm == 0))

  # Duplicate area rows + 2-decimal coord rounding are summed cleanly.
  dup_areas <- tibble::tribble(
    ~lon,    ~lat,    ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    9.25001, 47.7499, "DEU-1990-2025", 56L,             2010L, 15,          20,
    9.24999, 47.7501, "DEU-1990-2025", 56L,             2010L, 15,          30
  )
  chk_dup <- whep:::.nblp_cmr_check_areas(dup_areas)
  testthat::expect_identical(nrow(chk_dup), 1L)
  testthat::expect_equal(chk_dup$rainfed_ha, 30)
  testthat::expect_equal(chk_dup$irrigated_ha, 50)
  out_dup <- whep::build_cell_moisture_regime(
    years = 2010L,
    window = "annual",
    water = "precip",
    data = list(climate = clim, regime_areas = dup_areas)
  )
  testthat::expect_identical(nrow(out_dup), 2L)
  testthat::expect_equal(unique(out_dup$lon), 9.25)
  testthat::expect_equal(unique(out_dup$lat), 47.75)
  testthat::expect_identical(unique(out_dup$item_cbs_code), 2514L)
})

testthat::test_that("build_cell_moisture_regime validates inputs, uses .cru_climate cache, and carries crop_depth access", {
  clim <- .mr_wrap_climate(2010L)
  crop <- .mr_wrap_crop(2010L)
  areas <- .mr_wrap_areas(2010L)
  d <- list(climate = clim, crop_depth = crop, regime_areas = areas)

  # Invalid years aborts.
  for (bad_yr in list(NULL, integer(), c(2010L, NA_integer_), "2010")) {
    testthat::expect_error(
      whep::build_cell_moisture_regime(years = bad_yr, data = d),
      class = "whep_moisture_regime_years"
    )
  }
  # Invalid config$max_rows and unknown config keys abort.
  for (bad_mr in list(0, -5, NA_real_, NaN, c(1, 2), "10")) {
    testthat::expect_error(
      whep::build_cell_moisture_regime(
        years = 2010L,
        window = "annual",
        data = d,
        config = list(max_rows = bad_mr)
      ),
      class = "whep_moisture_regime_config"
    )
  }

  # Duplicate (lon, lat, year, lpjml_crop) in crop_depth aborts.
  d_dup <- d
  d_dup$crop_depth <- dplyr::bind_rows(crop, crop[1L, ])
  testthat::expect_error(
    whep::build_cell_moisture_regime(
      years = 2010L,
      window = "annual",
      water = "precip_irrig",
      data = d_dup
    ),
    class = "whep_lpjml_irrig_depth_duplicate_crop"
  )

  # Pre-loaded data$.cru_climate skips .cmr_read_cru and matches data$climate.
  cached_tbl <- whep:::.cmr_rename_climate(clim)
  d_cache <- list(
    .cru_climate = list(table = cached_tbl, record = 2010L),
    regime_areas = areas
  )
  out_ref <- whep::build_cell_moisture_regime(
    years = 2010L,
    window = "annual",
    water = "precip",
    data = list(climate = clim, regime_areas = areas)
  )
  out_cache <- testthat::with_mocked_bindings(
    whep::build_cell_moisture_regime(
      years = 2010L,
      window = "annual",
      water = "precip",
      data = d_cache
    ),
    .cmr_read_cru = function(...) {
      cli::cli_abort("should not read CRU when .cru_climate is supplied")
    },
    .package = "whep"
  )
  testthat::expect_identical(out_cache, out_ref)

  # Restricted provenance on data$crop_depth propagates and blocks publishing.
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  d_rest <- d
  d_rest$crop_depth <- whep::whep_carry_access(crop, tag)
  out_rest <- whep::build_cell_moisture_regime(
    years = 2010L,
    window = "annual",
    water = "precip_irrig",
    data = d_rest
  )
  testthat::expect_identical(whep::whep_data_access(out_rest), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_rest),
    class = "whep_restricted_publish"
  )
})

testthat::test_that("mocked CRU and LPJmL reader branches wire into build_cell_moisture_regime offline", {
  clim_vars <- list(
    tmp = tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      year = 2010L,
      mean_annual_temp_c = 12
    ),
    pre = tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      year = 2010L,
      annual_precip_mm = 600
    ),
    pet = tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      year = 2010L,
      annual_pet_mm = 1000
    ),
    frs = tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      year = 2010L,
      annual_frost_days = 40
    )
  )
  areas <- .mr_wrap_areas(2010L) |>
    dplyr::filter(.data$lon == 9.25)
  crop_pin <- .mr_wrap_crop(2010L) |>
    dplyr::filter(.data$lon == 9.25)

  # Exercise .cmr_read_cru() and pin branch of .cmr_crop_depth() offline.
  out_pin <- testthat::with_mocked_bindings(
    whep::build_cell_moisture_regime(
      years = 2010L,
      window = "annual",
      water = "precip_irrig",
      data = list(regime_areas = areas)
    ),
    .resolve_cru_dir = function(cru_dir) "/mock/cru",
    .cru_covered_years = function(dir) 2010L,
    .cru_annual = function(dir, years, var) clim_vars[[var]],
    .lid_run_dir_or_pin = function(run_dir) NULL,
    .lid_crop_depth = function(years, run_dir = NULL) crop_pin,
    .package = "whep"
  )
  irr_row <- out_pin[out_pin$water_regime == "irrigated", ]
  testthat::expect_equal(irr_row$water_mm, 1100, tolerance = 1e-12)
  testthat::expect_identical(irr_row$moisture_regime, "wet")

  # Exercise local run_dir branch of .cmr_crop_depth(): intersecting and empty.
  cfg <- whep:::.cmr_config(list(run_dir = "/mock/lpjml"))
  hit_run <- testthat::with_mocked_bindings(
    whep:::.cmr_crop_depth(2010L, list(), cfg),
    .lid_run_dir_or_pin = function(run_dir) "/mock/lpjml",
    .lid_run_years = function(run_dir) 2000L:2010L,
    .lid_crop_depth = function(years, run_dir) crop_pin,
    .package = "whep"
  )
  testthat::expect_identical(hit_run$run_years, 2000L:2010L)
  testthat::expect_identical(nrow(hit_run$crop), 1L)

  miss_run <- testthat::with_mocked_bindings(
    whep:::.cmr_crop_depth(2020L, list(), cfg),
    .lid_run_dir_or_pin = function(run_dir) "/mock/lpjml",
    .lid_run_years = function(run_dir) 2000L:2010L,
    .lid_crop_depth = function(...) {
      cli::cli_abort("should not read crop depth when years do not overlap")
    },
    .package = "whep"
  )
  testthat::expect_identical(nrow(miss_run$crop), 0L)
  testthat::expect_identical(miss_run$run_years, 2000L:2010L)
})

testthat::test_that("great-circle distance, nearest-cell ties, stamp order, cell classes, crop collapse, and reporting hold invariants", {
  # Great-circle geometry invariants: zero self, symmetry, triangle inequality,
  # antipode, and antimeridian wraparound.
  d_self <- whep:::.great_circle_km(10, 45, 10, 45)
  d_ab <- whep:::.great_circle_km(-3.7, 40.4, 13.4, 52.5)
  d_ba <- whep:::.great_circle_km(13.4, 52.5, -3.7, 40.4)
  d_ac <- whep:::.great_circle_km(-3.7, 40.4, 2.35, 48.85)
  d_cb <- whep:::.great_circle_km(2.35, 48.85, 13.4, 52.5)
  d_anti <- whep:::.great_circle_km(0, 0, 180, 0)
  d_wrap <- whep:::.great_circle_km(179.75, 0, -179.75, 0)
  d_half <- whep:::.great_circle_km(0, 0, 0.5, 0)

  testthat::expect_equal(d_self, 0, tolerance = 1e-12)
  testthat::expect_equal(d_ab, d_ba, tolerance = 1e-12)
  testthat::expect_lte(d_ab, d_ac + d_cb)
  testthat::expect_equal(d_anti, pi * 6371.0088, tolerance = 1e-6)
  testthat::expect_equal(d_wrap, d_half, tolerance = 1e-9)

  # Nearest-cell tie-breaking picks first donor; 0-row missing is typed.
  donors <- tibble::tribble(
    ~lon, ~lat,
    0.0,  0.0,
    2.0,  0.0
  )
  tied <- whep:::.cmr_nearest_cells(
    tibble::tibble(lon = 1.0, lat = 0.0),
    donors
  )
  testthat::expect_equal(tied$donor_lon, 0.0)
  empty_near <- whep:::.cmr_nearest_cells(
    tibble::tibble(lon = double(), lat = double()),
    donors
  )
  testthat::expect_identical(nrow(empty_near), 0L)
  testthat::expect_true("climate_fill_km" %in% names(empty_near))

  # Combined nearest-cell fill + partial-year gap places nearest_cru_cell
  # strictly before missing= in method_moisture_regime.
  clim_mix <- tibble::tribble(
    ~lon, ~lat,  ~year, ~mean_annual_temp_c, ~annual_precip_mm, ~annual_pet_mm, ~annual_frost_days,
    9.25, 47.75, 2009L, 12,                  600,               1000,           40,
    9.25, 47.75, 2010L, 12,                  600,               1000,           40,
    9.75, 47.75, 2009L, 12,                  700,               NA_real_,       40,
    9.75, 47.75, 2010L, 12,                  NA_real_,          NA_real_,       40
  )
  areas_mix <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    9.25, 47.75, "DEU-1990-2025", 56L,             2010L, 20,          0,
    9.75, 47.75, "DEU-1990-2025", 56L,             2010L, 20,          0
  )
  out_mix <- suppressMessages(whep::build_cell_moisture_regime(
    years = 2010L,
    window = "annual",
    water = "precip",
    data = list(climate = clim_mix, regime_areas = areas_mix)
  ))
  row_mix <- out_mix[out_mix$lon == 9.75, ]
  testthat::expect_true(is.na(row_mix$moisture_regime))
  testthat::expect_gt(row_mix$climate_fill_km, 0)
  testthat::expect_identical(
    row_mix$method_moisture_regime,
    "ipcc2019_wet_dry;annual;precip;nearest_cru_cell=pet_mm;missing=prec_mm"
  )

  # .cmr_cell_classes() matches precip-only crop rows and block splitting.
  clim_cc <- .mr_wrap_climate(2010L)
  cells_cc <- tibble::tribble(
    ~lon,  ~lat,
    9.25,  47.75,
    9.75,  47.75,
    10.25, 47.75
  )
  spec1 <- whep:::.cmr_spec(2010L, "annual", "precip", list(max_rows = 1e6))
  spec2 <- whep:::.cmr_spec(2010L, "annual", "precip", list(max_rows = 1))
  cc1 <- suppressMessages(whep:::.cmr_cell_classes(
    cells_cc,
    spec1,
    list(climate = clim_cc)
  ))
  cc2 <- suppressMessages(whep:::.cmr_cell_classes(
    cells_cc,
    spec2,
    list(climate = clim_cc)
  ))
  testthat::expect_identical(
    dplyr::arrange(cc1, .data$lon),
    dplyr::arrange(cc2, .data$lon)
  )
  c_fill <- cc1[cc1$lon == 10.25, ]
  testthat::expect_identical(c_fill$moisture_regime, "wet")
  testthat::expect_gt(c_fill$climate_fill_km, 0)

  # .nblp_cmr_crop_collapse() edge cases.
  testthat::expect_identical(
    whep:::.nblp_cmr_crop_collapse(character(), integer(), 0L),
    character()
  )
  testthat::expect_identical(
    whep:::.nblp_cmr_crop_collapse(
      c(NA_character_, NA_character_),
      c(1L, 2L),
      2L
    ),
    c(NA_character_, NA_character_)
  )
  testthat::expect_identical(
    whep:::.nblp_cmr_crop_collapse(c("maize", "maize"), c(1L, 1L), 2L),
    c("maize", NA_character_)
  )
  testthat::expect_identical(
    whep:::.nblp_cmr_crop_collapse(
      c("wheat", "maize", "others", "maize", "rice"),
      c(1L, 1L, 1L, 2L, 3L),
      3L
    ),
    c("maize+others+wheat", "maize", "rice")
  )

  # .cmr_report_unclassified() groups reasons and stays silent when clean.
  clean_tbl <- tibble::tibble(
    water_regime = "rainfed",
    method_moisture_regime = "ipcc2019_wet_dry;annual;precip"
  )
  testthat::expect_no_message(whep:::.cmr_report_unclassified(clean_tbl))
  testthat::expect_no_message(whep:::.cmr_report_unclassified(clean_tbl[0L, ]))
  mixed_uncl <- tibble::tibble(
    water_regime = c("rainfed", "irrigated", "rainfed"),
    method_moisture_regime = c(
      "ipcc2019_wet_dry;annual;precip;pet_not_positive",
      "ipcc2019_wet_dry;annual;precip_irrig;missing=irrig_mm",
      "ipcc2019_wet_dry;annual;precip;missing=mat_c;pet_not_positive"
    )
  )
  testthat::expect_message(
    whep:::.cmr_report_unclassified(mixed_uncl),
    class = "whep_moisture_regime_unclassified"
  )
})

# Regression tests for mechanical bugs (normal window, stamps, block parity,
# non-finite domain/years, 0-row cell classes, restricted provenance) ---------

testthat::test_that("normal window classifies requested years outside normal_period with zero drift inside", {
  # Bug 1: regime_areas must be retained for spec$years while climate and
  # irrigation climatologies still average over config$normal_period.
  norm_yrs <- 2001L:2005L
  clim <- .mr_wrap_climate(norm_yrs) |>
    dplyr::mutate(
      annual_precip_mm = .data$annual_precip_mm + 20 * (.data$year - 2001L)
    )
  crop <- .mr_wrap_crop(norm_yrs)
  areas_all <- .mr_wrap_areas(c(1980L, norm_yrs))
  areas_1980 <- .mr_wrap_areas(1980L)

  # Precipitation-only: strictly outside normal_period (even when regime_areas
  # only covers 1980) and mixed (outside + inside normal_period).
  out_p_1980 <- whep::build_cell_moisture_regime(
    years = 1980L,
    window = "normal",
    water = "precip",
    data = list(climate = clim, regime_areas = areas_1980),
    config = list(normal_period = norm_yrs)
  )
  testthat::expect_identical(nrow(out_p_1980), 5L)
  testthat::expect_true(all(out_p_1980$year == 1980L))
  testthat::expect_identical(
    unique(out_p_1980$method_moisture_regime),
    "ipcc2019_wet_dry;normal_2001_2005;precip"
  )
  testthat::expect_equal(
    unique(out_p_1980$prec_mm[out_p_1980$lon == 9.25]),
    600 + 20 * mean(0:4),
    tolerance = 1e-12
  )

  out_p_inside <- whep::build_cell_moisture_regime(
    years = 2002L,
    window = "normal",
    water = "precip",
    data = list(climate = clim, regime_areas = areas_all),
    config = list(normal_period = norm_yrs)
  )
  out_p_mixed <- whep::build_cell_moisture_regime(
    years = c(1980L, 2002L),
    window = "normal",
    water = "precip",
    data = list(climate = clim, regime_areas = areas_all),
    config = list(normal_period = norm_yrs)
  )
  testthat::expect_identical(
    out_p_mixed[out_p_mixed$year == 2002L, ],
    out_p_inside
  )
  testthat::expect_identical(
    out_p_mixed[out_p_mixed$year == 1980L, ],
    out_p_1980
  )

  # Precipitation + irrigation: crop_depth covers ONLY normal_period (2001:2005),
  # never 1980, yet 1980 rows classify using the 2001:2005 normal climatology.
  out_i_inside <- whep::build_cell_moisture_regime(
    years = 2002L,
    window = "normal",
    water = "precip_irrig",
    data = list(climate = clim, crop_depth = crop, regime_areas = areas_all),
    config = list(normal_period = norm_yrs)
  )
  out_i_mixed <- whep::build_cell_moisture_regime(
    years = c(1980L, 2002L),
    window = "normal",
    water = "precip_irrig",
    data = list(climate = clim, crop_depth = crop, regime_areas = areas_all),
    config = list(normal_period = norm_yrs)
  )
  testthat::expect_identical(
    out_i_mixed[out_i_mixed$year == 2002L, ],
    out_i_inside
  )
  out_i_1980 <- out_i_mixed[out_i_mixed$year == 1980L, ]
  testthat::expect_identical(nrow(out_i_1980), 5L)
  irr_1980 <- out_i_1980[
    out_i_1980$lon == 9.25 & out_i_1980$water_regime == "irrigated",
  ]
  testthat::expect_equal(irr_1980$water_mm, 640 + 500, tolerance = 1e-12)
  testthat::expect_identical(irr_1980$moisture_regime, "wet")
  testthat::expect_identical(
    irr_1980$method_moisture_regime,
    "ipcc2019_wet_dry;normal_2001_2005;precip_irrig"
  )

  # Series irrigated in 1980 but never irrigated during normal_period stays
  # unclassified (missing=irrig_mm) identically under max_rows = 1 and 1e6.
  areas_no_norm_irr <- areas_all |>
    dplyr::mutate(
      irrigated_ha = dplyr::if_else(
        .data$lon == 9.75 & .data$year %in% norm_yrs,
        0,
        .data$irrigated_ha
      )
    )
  d_no_norm <- list(
    climate = clim,
    crop_depth = crop,
    regime_areas = areas_no_norm_irr
  )
  res_big <- suppressMessages(whep::build_cell_moisture_regime(
    years = 1980L,
    window = "normal",
    water = "precip_irrig",
    data = d_no_norm,
    config = list(normal_period = norm_yrs, max_rows = 1e6)
  ))
  res_one <- suppressMessages(whep::build_cell_moisture_regime(
    years = 1980L,
    window = "normal",
    water = "precip_irrig",
    data = d_no_norm,
    config = list(normal_period = norm_yrs, max_rows = 1)
  ))
  testthat::expect_identical(res_one, res_big)
  uncl_row <- res_big[
    res_big$lon == 9.75 & res_big$water_regime == "irrigated",
  ]
  testthat::expect_true(is.na(uncl_row$moisture_regime))
  testthat::expect_match(uncl_row$method_moisture_regime, "missing=irrig_mm$")
})

testthat::test_that(".cmr_stamp_fills omits NA prefix when base method is absent", {
  # Bug 2: series filled solely from outside-run country_mean has rank = 0L
  # (base method = NA), so method_irrig_depth must not start with literal "NA;".
  stamps <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~rank, ~recycled, ~n_window,
    9.25,  47.75, "DEU-1990-2025", 2514L,          2012L, 0L,    FALSE,     30L,
    9.75,  47.75, "DEU-1990-2025", 2514L,          2012L, 1L,    FALSE,     30L,
    10.25, 47.75, "DEU-1990-2025", 2514L,          2012L, 0L,    FALSE,     30L
  )
  fills <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~n_filled, ~fill,
    9.25, 47.75, "DEU-1990-2025", 2514L,          2L,        "country_mean",
    9.75, 47.75, "DEU-1990-2025", 2514L,          2L,        "series_mean"
  )
  stamped <- whep:::.cmr_stamp_fills(stamps, fills)
  testthat::expect_identical(
    stamped$method_irrig_depth,
    c(
      "outside_run_2of30_country_mean",
      "lpjml_airrig_stand;outside_run_2of30_series_mean",
      NA_character_
    )
  )

  # End-to-end via build_cell_moisture_regime(): cell 9.75 is irrigated only
  # outside lpjml_years (2011:2012), filled by country_mean from cell 9.25.
  yrs <- 1983L:2012L
  clim <- .mr_wrap_climate(yrs)
  crop <- .mr_wrap_crop(1983L:2010L)
  areas <- .mr_wrap_areas(yrs) |>
    dplyr::mutate(
      irrigated_ha = dplyr::if_else(
        .data$lon == 9.75 & .data$year <= 2010L,
        0,
        .data$irrigated_ha
      )
    )
  out <- whep::build_cell_moisture_regime(
    years = 2012L,
    window = "trailing_30",
    water = "precip_irrig",
    data = list(
      climate = clim,
      crop_depth = crop,
      lpjml_years = 1983L:2010L,
      regime_areas = areas
    )
  )
  c2_irr <- out[out$lon == 9.75 & out$water_regime == "irrigated", ]
  testthat::expect_identical(
    c2_irr$method_irrig_depth,
    "outside_run_2of30_country_mean"
  )
  testthat::expect_false(grepl("^NA;", c2_irr$method_irrig_depth))
})

testthat::test_that("block splitting is bit-exact invariant with desert (prec=0) and wet (irrig=0) cells", {
  # Bug 3: check_inputs_supplied() must run once globally, not per block.
  clim <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~mean_annual_temp_c, ~annual_precip_mm, ~annual_pet_mm, ~annual_frost_days,
    9.25,  47.75, 2010L, 12,                  600,               1000,           40,
    9.75,  47.75, 2010L, 24,                  0,                 1800,           0,
    10.25, 47.75, 2010L, 12,                  1500,              1000,           20
  )
  crop <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~lpjml_crop, ~irrig_mm_irrigated, ~stand_frac_irrigated,
    9.25,  47.75, 2010L, "maize",     500,                 0.4,
    9.75,  47.75, 2010L, "maize",     600,                 0.3,
    10.25, 47.75, 2010L, "maize",     0,                   0.3
  ) |>
    dplyr::mutate(
      irrig_mm_rainfed = 0,
      stand_frac_rainfed = 0.2,
      lpjml_version = "LPJmL 6.1.1",
      lpjml_git_hash = "0000000",
      lpjml_run = "fixture/test"
    )
  areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    9.25,  47.75, "DEU-1990-2025", 56L,             2010L, 30,          50,
    9.75,  47.75, "DEU-1990-2025", 56L,             2010L, 20,          25,
    10.25, 47.75, "DEU-1990-2025", 56L,             2010L, 40,          25
  )
  d <- list(climate = clim, crop_depth = crop, regime_areas = areas)

  for (w in c("precip", "precip_irrig")) {
    out_big <- whep::build_cell_moisture_regime(
      years = 2010L,
      window = "annual",
      water = w,
      data = d,
      config = list(max_rows = 1e6)
    )
    out_one <- whep::build_cell_moisture_regime(
      years = 2010L,
      window = "annual",
      water = w,
      data = d,
      config = list(max_rows = 1)
    )
    testthat::expect_identical(out_one, out_big)
  }

  # .cmr_cell_classes() is also invariant with a desert (prec_mm = 0) cell.
  cells <- dplyr::distinct(clim, .data$lon, .data$lat)
  spec_big <- whep:::.cmr_spec(2010L, "annual", "precip", list(max_rows = 1e6))
  spec_one <- whep:::.cmr_spec(2010L, "annual", "precip", list(max_rows = 1))
  cc_big <- whep:::.cmr_cell_classes(cells, spec_big, list(climate = clim))
  cc_one <- whep:::.cmr_cell_classes(cells, spec_one, list(climate = clim))
  testthat::expect_identical(
    dplyr::arrange(cc_one, .data$lon),
    dplyr::arrange(cc_big, .data$lon)
  )

  # Globally absent precip or irrigation still aborts regardless of max_rows.
  d_zero_irr <- d
  d_zero_irr$crop_depth$irrig_mm_irrigated <- 0
  for (mr in c(1, 1e6)) {
    testthat::expect_error(
      whep::build_cell_moisture_regime(
        years = 2010L,
        window = "annual",
        water = "precip_irrig",
        data = d_zero_irr,
        config = list(max_rows = mr)
      ),
      class = "whep_absent_input"
    )
  }
})

testthat::test_that(".check_moisture_domain rejects non-finite Inf/-Inf while keeping NA handling", {
  # Bug 4: Inf/-Inf in climate or water columns must abort cleanly.
  base <- .mr_panel(years = 2000L)
  bad_cases <- list(
    dplyr::mutate(base, prec_mm = Inf, pet_mm = Inf),
    dplyr::mutate(base, prec_mm = Inf),
    dplyr::mutate(base, pet_mm = Inf),
    dplyr::mutate(base, mat_c = Inf),
    dplyr::mutate(base, mat_c = -Inf),
    dplyr::mutate(base, frost_days = Inf)
  )
  for (tbl in bad_cases) {
    testthat::expect_error(
      .mr_classify(tbl, window = "annual", water = "precip"),
      class = "whep_moisture_regime_domain"
    )
  }

  # Non-finite irrig_mm aborts both inline and in a separate irrigation table.
  inf_irr <- .mr_regimes() |>
    dplyr::mutate(
      irrig_mm = dplyr::if_else(.data$water_regime == "irrigated", Inf, 0)
    )
  testthat::expect_error(
    .mr_classify_irrig(inf_irr, window = "annual"),
    class = "whep_moisture_regime_domain"
  )
  testthat::expect_error(
    .mr_classify_irrig(
      dplyr::select(inf_irr, -"irrig_mm"),
      window = "annual",
      irrigation = dplyr::select(
        inf_irr,
        "lon",
        "lat",
        "item_cbs_code",
        "water_regime",
        "year",
        "irrig_mm"
      )
    ),
    class = "whep_moisture_regime_domain"
  )

  # Legitimate NA still classifies without aborting and tags missing=.
  na_ok <- dplyr::bind_rows(
    .mr_panel(years = 2000L, lon = 0.25),
    .mr_panel(years = 2000L, lon = 0.75, prec = NA_real_)
  )
  testthat::expect_message(
    out_na <- .mr_classify(na_ok, window = "annual", water = "precip"),
    class = "whep_moisture_regime_unclassified"
  )
  testthat::expect_match(
    out_na$method_moisture_regime[out_na$lon == 0.75],
    "missing=prec_mm$"
  )
})

testthat::test_that(".cmr_check_years rejects Inf, -Inf, NaN, and fractional years without coercion warnings", {
  # Bug 5: non-finite and non-whole numbers must abort cleanly.
  for (bad in list(Inf, -Inf, NaN, 2010.5, c(2010, 2010.5), 1e20)) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep:::.cmr_check_years(bad),
        class = "whep_moisture_regime_years"
      )
    )
  }
  testthat::expect_identical(
    whep:::.cmr_check_years(c(2010, 2005, 2010)),
    c(2005L, 2010L)
  )
})

testthat::test_that(".cmr_cell_classes returns exact typed 0-row schema on empty cells", {
  # Bug 6: 0-row cells must return the full classified cell schema, not just
  # climate_fill_km.
  clim <- .mr_wrap_climate(2010L)
  spec <- whep:::.cmr_spec(2010L, "annual", "precip", list())
  nonempty <- whep:::.cmr_cell_classes(
    tibble::tibble(lon = 9.25, lat = 47.75),
    spec,
    list(climate = clim)
  )
  empty <- whep:::.cmr_cell_classes(
    tibble::tibble(lon = double(), lat = double()),
    spec,
    list(climate = clim)
  )
  testthat::expect_identical(nrow(empty), 0L)
  testthat::expect_identical(empty, nonempty[0L, ])
})

testthat::test_that("restricted provenance propagates through .classify_moisture_regime, .cmr_cell_classes, and build_cell_moisture_regime", {
  # Bug 7: whep_carry_access() across all classifier and wrapper inputs.
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")

  # .classify_moisture_regime(): restricted data and restricted irrigation.
  panel <- .mr_panel(years = 2000L)
  out_pub <- .mr_classify(panel, window = "annual", water = "precip")
  testthat::expect_identical(whep::whep_data_access(out_pub), "unknown")

  out_data_r <- .mr_classify(
    whep::whep_carry_access(panel, tag),
    window = "annual",
    water = "precip"
  )
  testthat::expect_identical(whep::whep_data_access(out_data_r), "restricted")

  reg_base <- .mr_regimes()
  irr_r <- reg_base |>
    dplyr::select(
      "lon",
      "lat",
      "item_cbs_code",
      "water_regime",
      "year",
      "irrig_mm"
    ) |>
    whep::whep_carry_access(tag)
  out_irr_r <- .mr_classify_irrig(
    dplyr::select(reg_base, -"irrig_mm"),
    window = "annual",
    irrigation = irr_r
  )
  testthat::expect_identical(whep::whep_data_access(out_irr_r), "restricted")

  # .cmr_cell_classes(): restricted climate, restricted cells, and 0-row cells.
  clim <- .mr_wrap_climate(2010L)
  spec <- whep:::.cmr_spec(2010L, "annual", "precip", list())
  cells <- tibble::tibble(lon = 9.25, lat = 47.75)

  cc_clim_r <- whep:::.cmr_cell_classes(
    cells,
    spec,
    list(climate = whep::whep_carry_access(clim, tag))
  )
  testthat::expect_identical(whep::whep_data_access(cc_clim_r), "restricted")

  cc_cells_r <- whep:::.cmr_cell_classes(
    whep::whep_carry_access(cells, tag),
    spec,
    list(climate = clim)
  )
  testthat::expect_identical(whep::whep_data_access(cc_cells_r), "restricted")

  cc_empty_r <- whep:::.cmr_cell_classes(
    cells[0L, ],
    spec,
    list(climate = whep::whep_carry_access(clim, tag))
  )
  testthat::expect_identical(whep::whep_data_access(cc_empty_r), "restricted")

  # build_cell_moisture_regime(): restricted reader-loaded crop_depth (when
  # data$crop_depth is NULL) and restricted reader-loaded CRU climate.
  areas <- .mr_wrap_areas(2010L) |> dplyr::filter(.data$lon == 9.25)
  crop_r <- .mr_wrap_crop(2010L) |>
    dplyr::filter(.data$lon == 9.25) |>
    whep::whep_carry_access(tag)
  out_pin_r <- testthat::with_mocked_bindings(
    whep::build_cell_moisture_regime(
      years = 2010L,
      window = "annual",
      water = "precip_irrig",
      data = list(climate = clim, regime_areas = areas)
    ),
    .lid_run_dir_or_pin = function(run_dir) NULL,
    .lid_crop_depth = function(years, run_dir = NULL) crop_r,
    .package = "whep"
  )
  testthat::expect_identical(whep::whep_data_access(out_pin_r), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_pin_r),
    class = "whep_restricted_publish"
  )

  clim_vars_r <- list(
    tmp = tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      year = 2010L,
      mean_annual_temp_c = 12
    ),
    pre = tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      year = 2010L,
      annual_precip_mm = 600
    ) |>
      whep::whep_carry_access(tag),
    pet = tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      year = 2010L,
      annual_pet_mm = 1000
    ),
    frs = tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      year = 2010L,
      annual_frost_days = 40
    )
  )
  out_cru_r <- testthat::with_mocked_bindings(
    whep::build_cell_moisture_regime(
      years = 2010L,
      window = "annual",
      water = "precip",
      data = list(regime_areas = areas)
    ),
    .resolve_cru_dir = function(cru_dir) "/mock/cru",
    .cru_covered_years = function(dir) 2010L,
    .cru_annual = function(dir, years, var) clim_vars_r[[var]],
    .package = "whep"
  )
  testthat::expect_identical(whep::whep_data_access(out_cru_r), "restricted")
})
