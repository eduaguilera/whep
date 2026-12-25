testthat::test_that("climate_mcf is a complete, well-formed 25-row tibble", {
  mcf <- whep::climate_mcf

  testthat::expect_s3_class(mcf, "tbl_df")
  testthat::expect_identical(
    names(mcf),
    c("mms_type", "climate_zone", "mcf_percent")
  )
  testthat::expect_equal(nrow(mcf), 25L)
  testthat::expect_false(anyNA(mcf))
  testthat::expect_true(all(is.finite(mcf$mcf_percent)))
  testthat::expect_equal(
    nrow(dplyr::distinct(mcf, .data$mms_type, .data$climate_zone)),
    nrow(mcf)
  )

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(mcf, "mms_type")
    pointblank::expect_col_exists(mcf, "climate_zone")
    pointblank::expect_col_exists(mcf, "mcf_percent")
    pointblank::expect_col_vals_not_null(mcf, "mms_type")
    pointblank::expect_col_vals_not_null(mcf, "climate_zone")
    pointblank::expect_col_vals_not_null(mcf, "mcf_percent")
    pointblank::expect_col_vals_in_set(
      mcf,
      "climate_zone",
      c("Cool", "Temperate", "Warm", "All")
    )
    pointblank::expect_col_vals_between(mcf, "mcf_percent", 0, 100)
  }
})

testthat::test_that("climate_mcf locks all 25 shipped MCF values unchanged", {
  expected <- tibble::tribble(
    ~mms_type,               ~climate_zone, ~mcf_percent,
    "Daily Spread",          "Cool",         0.1,
    "Daily Spread",          "Temperate",    0.5,
    "Daily Spread",          "Warm",         1.0,
    "Solid Storage",         "Cool",         2.0,
    "Solid Storage",         "Temperate",    4.0,
    "Solid Storage",         "Warm",         5.0,
    "Dry Lot",               "Cool",         1.5,
    "Dry Lot",               "Temperate",    2.5,
    "Dry Lot",               "Warm",         4.0,
    "Liquid/Slurry",         "Cool",        17.0,
    "Liquid/Slurry",         "Temperate",   35.0,
    "Liquid/Slurry",         "Warm",        80.0,
    "Anaerobic Lagoon",      "Cool",        66.0,
    "Anaerobic Lagoon",      "Temperate",   73.0,
    "Anaerobic Lagoon",      "Warm",        80.0,
    "Pasture/Range/Paddock", "Cool",         1.0,
    "Pasture/Range/Paddock", "Temperate",    1.5,
    "Pasture/Range/Paddock", "Warm",         2.0,
    "Poultry Manure",        "Cool",         1.5,
    "Poultry Manure",        "Temperate",    1.5,
    "Poultry Manure",        "Warm",         1.5,
    "Composting - Intensive", "All",         0.5,
    "Composting - Passive",   "All",         1.0,
    "Anaerobic Digester",     "All",         0.0,
    "Burned for Fuel",        "All",        10.0
  )

  actual <- whep::climate_mcf |>
    dplyr::arrange(.data$mms_type, .data$climate_zone)
  expected_sorted <- expected |>
    dplyr::arrange(.data$mms_type, .data$climate_zone)

  testthat::expect_equal(actual, expected_sorted, tolerance = 0)
})

testthat::test_that("climate_mcf unreachable systems stay absent from live MMS", {
  unreachable <- c(
    "Dry Lot",
    "Composting - Intensive",
    "Composting - Passive",
    "Anaerobic Digester",
    "Burned for Fuel"
  )
  live_systems <- unique(whep::regional_mms_distribution$mms_type)

  testthat::expect_true(all(unreachable %in% whep::climate_mcf$mms_type))
  testthat::expect_length(intersect(unreachable, live_systems), 0L)
  testthat::expect_setequal(
    setdiff(unique(whep::climate_mcf$mms_type), unreachable),
    live_systems
  )
})

testthat::test_that("calculate_manure_emissions honours mcf_source as_shipped", {
  herd <- tibble::tibble(
    species = "Dairy Cattle",
    cohort = "Adult Female",
    heads = 1000,
    weight = 600,
    diet_quality = "Medium",
    milk_yield_kg_day = 15
  )

  res_shipped <- whep::calculate_manure_emissions(
    herd,
    tier = 2,
    options = list(
      mcf_source = "as_shipped",
      assumed_climate_zone = "Temperate"
    )
  )
  res_2019 <- whep::calculate_manure_emissions(
    herd,
    tier = 2,
    options = list(mcf_source = "ipcc_2019", assumed_climate_zone = "Temperate")
  )
  res_2006 <- whep::calculate_manure_emissions(
    herd,
    tier = 2,
    options = list(mcf_source = "ipcc_2006", assumed_climate_zone = "Temperate")
  )

  testthat::expect_match(res_shipped$method_manure_ch4, "mcf_as_shipped")
  testthat::expect_match(res_2019$method_manure_ch4, "mcf_ipcc_2019")
  testthat::expect_match(res_2006$method_manure_ch4, "mcf_ipcc_2006")
  testthat::expect_gt(res_2006$manure_ch4_tier2, res_shipped$manure_ch4_tier2)
  testthat::expect_false(
    isTRUE(all.equal(res_shipped$manure_ch4_tier2, res_2019$manure_ch4_tier2))
  )
  testthat::expect_error(
    whep::calculate_manure_emissions(
      herd,
      tier = 2,
      options = list(mcf_source = "invalid_source")
    ),
    "mcf_source"
  )
})
