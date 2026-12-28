# Helper fixtures ---------------------------------------------------------------

two_country_fixture <- function() {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L,         1L,             15L,               1000,
    2000L,         2L,             15L,                500
  )

  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 0.8,
    0.75, 50.25, 15L, 0.2,
    1.25, 50.25, 15L, 0.5,
    1.75, 50.25, 15L, 0.5
  )

  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 600,
    0.75, 50.25, 2000L, 400,
    1.25, 50.25, 2000L, 300,
    1.75, 50.25, 2000L, 200
  )

  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1,
    0.75, 50.25, 1L, 1,
    1.25, 50.25, 2L, 1,
    1.75, 50.25, 2L, 1
  )

  list(
    country_areas = country_areas,
    crop_patterns = crop_patterns,
    gridded_cropland = gridded_cropland,
    country_grid = country_grid
  )
}

multi_crop_fixture <- function() {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L, 1L, 15L, 600,
    2000L, 1L, 44L, 400
  )

  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 0.6,
    0.75, 50.25, 15L, 0.4,
    0.25, 50.25, 44L, 0.3,
    0.75, 50.25, 44L, 0.7
  )

  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 500,
    0.75, 50.25, 2000L, 500
  )

  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1,
    0.75, 50.25, 1L, 1
  )

  list(
    country_areas = country_areas,
    crop_patterns = crop_patterns,
    gridded_cropland = gridded_cropland,
    country_grid = country_grid
  )
}

# build_gridded_landuse ---------------------------------------------------------

testthat::test_that("build_gridded_landuse returns one row per crop-cell with correct columns", {
  testthat::skip_if_not_installed("pointblank")
  fix <- two_country_fixture()
  result <- build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid
  )

  result |>
    pointblank::expect_col_exists(
      c("lon", "lat", "year", "item_prod_code", "rainfed_ha", "irrigated_ha")
    )

  testthat::expect_equal(nrow(result), 4L)
})

testthat::test_that("build_gridded_landuse conserves country totals", {
  fix <- two_country_fixture()
  result <- build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid
  )

  # Country 1 total should be 1000
  country1 <- result |>
    dplyr::filter(lon %in% c(0.25, 0.75)) |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(country1, 1000, tolerance = 1e-6)

  # Country 2 total should be 500
  country2 <- result |>
    dplyr::filter(lon %in% c(1.25, 1.75)) |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(country2, 500, tolerance = 1e-6)
})

testthat::test_that("country-crop with area but no grid cell warns and keeps others", {
  # area_code 3 has a national harvested area but no cell in country_grid,
  # so no grid cell can carry its area. It must not be dropped silently:
  # warn, while still allocating the country that does have cells.
  fix <- two_country_fixture()
  fix$country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L,         1L,             15L,               1000,
    2000L,         3L,             15L,                700
  )

  warnings <- testthat::capture_warnings(
    result <- build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid
    )
  )
  testthat::expect_match(warnings, "no allocatable grid cell", all = FALSE)
  # The grid has no cell for area 3 at all, so the per-call guard fires too.
  testthat::expect_match(warnings, "no cell in", all = FALSE)

  # Country 1 (has cells) is fully allocated; country 3 is not fabricated.
  total <- result |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(total, 1000, tolerance = 1e-4)
})

testthat::test_that("unallocated-crop warning survives several area codes", {
  # Two unallocatable area codes, not one. `area_code` is integer, and cli's
  # make_quantity() aborts on a numeric quantity of length > 1, so a plural
  # marker reading the code vector turned this warning into a hard error on
  # real data (where many countries are unallocatable) while the single-code
  # fixture above passed.
  fix <- two_country_fixture()
  fix$country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L,         1L,             15L,               1000,
    2000L,         3L,             15L,                700,
    2000L,         4L,             15L,                300
  )

  warnings <- testthat::capture_warnings(
    result <- build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid
    )
  )
  testthat::expect_match(warnings, "no allocatable grid cell", all = FALSE)

  # Both unallocatable codes are named, and the placeable country is intact.
  testthat::expect_match(
    warnings,
    "no allocatable grid cell[\\s\\S]*2 area_codes",
    all = FALSE,
    perl = TRUE
  )
  total <- result |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(total, 1000, tolerance = 1e-4)
})

testthat::test_that("build_gridded_landuse applies capacity constraint by default", {
  fix <- two_country_fixture()
  result <- build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid
  )

  # Country 1: patterns = 0.8, 0.2; cropland = 600, 400
  # Proportional unconstrained would be 857 / 143.
  # The default capacity constraint (mc = 1) redistributes excess.
  cell1 <- result |>
    dplyr::filter(lon == 0.25) |>
    dplyr::pull(rainfed_ha)
  cell2 <- result |>
    dplyr::filter(lon == 0.75) |>
    dplyr::pull(rainfed_ha)

  # Country total must still be conserved
  testthat::expect_equal(cell1 + cell2, 1000, tolerance = 1e-4)

  # Higher-pattern cell should still get more than lower-pattern cell
  testthat::expect_gt(cell1, cell2)

  # The capacity constraint should have shifted area from the overloaded
  # high-pattern cell to the underloaded low-pattern cell relative to
  # pure proportional allocation (857 / 143).
  testthat::expect_lt(cell1, 857)
  testthat::expect_gt(cell2, 143)
})

testthat::test_that("build_gridded_landuse keeps proportional allocation when multicropping permits it", {
  fix <- two_country_fixture()
  multicropping <- fix$gridded_cropland |>
    dplyr::select(lon, lat, year) |>
    dplyr::mutate(mc_rainfed = 2, mc_irrigated = 2)

  result <- build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(multicropping = multicropping)
  )

  cell1 <- result |>
    dplyr::filter(lon == 0.25) |>
    dplyr::pull(rainfed_ha)
  cell2 <- result |>
    dplyr::filter(lon == 0.75) |>
    dplyr::pull(rainfed_ha)

  expected_total <- 1000
  expected_c1 <- 480 / 560 * expected_total
  expected_c2 <- 80 / 560 * expected_total
  testthat::expect_equal(cell1, expected_c1, tolerance = 1e-6)
  testthat::expect_equal(cell2, expected_c2, tolerance = 1e-6)
})

testthat::test_that("build_gridded_landuse still constrains cells missing a multicropping row", {
  fix <- two_country_fixture()
  # Only the first cell has a multicropping row; the second cell of
  # country 1 (lon = 0.75) is absent from the layer altogether.
  multicropping <- tibble::tribble(
      ~lon, ~lat, ~mc_rainfed, ~mc_irrigated,
      0.25, 50.25, 1, 1
    )

  result <- build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(multicropping = multicropping)
  )

  cell1 <- result |>
    dplyr::filter(lon == 0.25) |>
    dplyr::pull(rainfed_ha)
  cell2 <- result |>
    dplyr::filter(lon == 0.75) |>
    dplyr::pull(rainfed_ha)

  # Country total must still be conserved.
  testthat::expect_equal(cell1 + cell2, 1000, tolerance = 1e-4)

  # Both cells must respect their supplied single-crop capacities. Their
  # capacities sum to the target, so 600/400 is the unique feasible result.
  testthat::expect_equal(cell1, 600, tolerance = 1e-4)
  testthat::expect_equal(cell2, 400, tolerance = 1e-4)
})

testthat::test_that("build_gridded_landuse distributes proportionally when within capacity", {
  # Single cell with plenty of cropland — no capacity pressure
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L, 1L, 15L, 500
  )
  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 1.0
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1
  )

  result <- build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid
  )

  testthat::expect_equal(result$rainfed_ha, 500, tolerance = 1e-6)
})

testthat::test_that("build_gridded_landuse handles multiple crops", {
  fix <- multi_crop_fixture()
  result <- build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid
  )

  # Should have 4 rows: 2 cells x 2 crops
  testthat::expect_equal(nrow(result), 4L)

  # Total wheat = 600, total barley = 400 → total = 1000
  total <- result |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(total, 1000, tolerance = 1e-6)
})

testthat::test_that("build_gridded_landuse handles irrigation split", {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code,
    ~harvested_area_ha, ~irrigated_area_ha,
    2000L, 1L, 15L,
    1000, 400
  )

  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 0.5,
    0.75, 50.25, 15L, 0.5
  )

  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, 500, 200,
    0.75, 50.25, 2000L, 500, 200
  )

  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1,
    0.75, 50.25, 1L, 1
  )

  result <- build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid
  )

  total_irrigated <- result |>
    dplyr::summarise(total = sum(irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(total_irrigated, 400, tolerance = 1e-6)

  total_rainfed <- result |>
    dplyr::summarise(total = sum(rainfed_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(total_rainfed, 600, tolerance = 1e-6)
})

# CFT aggregation ---------------------------------------------------------------

testthat::test_that("build_gridded_landuse aggregates to CFTs when mapping provided", {
  testthat::skip_if_not_installed("pointblank")
  fix <- multi_crop_fixture()
  cft_map <- tibble::tribble(
    ~item_prod_code, ~cft_name,
    15L, "temperate_cereals",
    44L, "temperate_cereals"
  )

  result <- build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(cft_mapping = cft_map)
  )

  # Should collapse 2 crops into 1 CFT per cell
  testthat::expect_equal(nrow(result), 2L)
  result |>
    pointblank::expect_col_exists("cft_name") |>
    pointblank::expect_col_vals_in_set(
      cft_name,
      "temperate_cereals"
    )

  # Total still conserved
  total <- result |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(total, 1000, tolerance = 1e-6)
})

testthat::test_that("aggregate_to_cft aborts instead of fanning out on a repeated code", {
  data <- tibble::tribble(
      ~lon,  ~lat,  ~year, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
      0.25, 50.25, 2000L,             15L,         100,             0
    )
  cft_map <- tibble::tribble(
      ~item_prod_code, ~cft_name,
                  15L, "temperate_cereals",
                  15L, "other_dup"
    )

  testthat::expect_error(
    whep:::.aggregate_to_cft(data, cft_map),
    class = "rlang_error"
  )
})

# Input validation ---------------------------------------------------------------

testthat::test_that("build_gridded_landuse errors on missing columns", {
  bad_areas <- tibble::tibble(year = 2000L, area_code = 1L)
  good_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 0.5
  )
  good_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 500
  )
  good_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1
  )

  testthat::expect_error(
    build_gridded_landuse(
      bad_areas,
      good_patterns,
      good_cropland,
      good_grid
    ),
    "item_prod_code"
  )
})

testthat::test_that("build_gridded_landuse handles cells with no pattern gracefully", {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L,         1L,             15L,                100
  )

  # Pattern only for one cell, but two cells in the grid
  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 1.0
  )

  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 500,
    0.75, 50.25, 2000L, 500
  )

  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1,
    0.75, 50.25, 1L, 1
  )

  result <- build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid
  )

  # Area should still be fully allocated
  total <- result |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(total, 100, tolerance = 1e-6)
})

# Type-aware allocation ---------------------------------------------------------

testthat::test_that("type-aware allocation excludes cells lacking the crop's LUH2 type", {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L,         1L,             15L,               1000
  )
  # Crop pattern is present in both cells.
  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25,             15L,               0.5,
    0.75, 50.25,             15L,               0.5
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 500,
    0.75, 50.25, 2000L, 500
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1,
    0.75, 50.25, 1L, 1
  )
  # Crop 15 maps to c3ann, present only in the first cell (sparse table:
  # the second cell has no c3ann row).
  type_mapping <- tibble::tribble(
    ~item_prod_code, ~luh2_type,
    15L, "c3ann"
  )
  type_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~luh2_type, ~type_ha, ~type_irrig_ha,
    0.25, 50.25, 2000L, "c3ann", 500, 0
  )

  testthat::expect_warning(
    result <- whep::build_gridded_landuse(
      country_areas,
      crop_patterns,
      gridded_cropland,
      country_grid,
      config = list(
        type_cropland = type_cropland,
        type_mapping = type_mapping
      )
    ),
    class = "whep_spatialize_capacity_breach"
  )

  # The cell lacking the crop's LUH2 type must get zero allocation.
  cell_lacking_type <- result |>
    dplyr::filter(lon == 0.75) |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(cell_lacking_type, 0, tolerance = 1e-6)

  # The full country total lands in the cell that has the type.
  cell_with_type <- result |>
    dplyr::filter(lon == 0.25) |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(cell_with_type, 1000, tolerance = 1e-6)
})

testthat::test_that("type-aware allocation falls back to total cropland when no cell has the type", {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L,         1L,             15L,               1000
  )
  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25,             15L,               0.5,
    0.75, 50.25,             15L,               0.5
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 500,
    0.75, 50.25, 2000L, 500
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1,
    0.75, 50.25, 1L, 1
  )
  type_mapping <- tibble::tribble(
    ~item_prod_code, ~luh2_type,
    15L, "c3ann"
  )
  # No cell has c3ann for this crop (a different type is present).
  type_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~luh2_type, ~type_ha, ~type_irrig_ha,
    0.25, 50.25, 2000L, "c4ann", 500, 0,
    0.75, 50.25, 2000L, "c4ann", 500, 0
  )

  result <- whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(
      type_cropland = type_cropland,
      type_mapping = type_mapping
    )
  )

  # Whole-group fallback: total is conserved via total cropland.
  total <- result |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(total, 1000, tolerance = 1e-6)
})

# Multiple years ----------------------------------------------------------------

testthat::test_that("build_gridded_landuse handles multiple years", {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L,         1L,             15L,               1000,
    2001L,         1L,             15L,               1200
  )

  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 0.5,
    0.75, 50.25, 15L, 0.5
  )

  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 500,
    0.75, 50.25, 2000L, 500,
    0.25, 50.25, 2001L, 600,
    0.75, 50.25, 2001L, 600
  )

  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1,
    0.75, 50.25, 1L, 1
  )

  result <- build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid
  )

  testthat::expect_equal(nrow(result), 4L)

  yr_2000 <- result |>
    dplyr::filter(year == 2000L) |>
    dplyr::summarise(total = sum(rainfed_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(yr_2000, 1000, tolerance = 1e-6)

  yr_2001 <- result |>
    dplyr::filter(year == 2001L) |>
    dplyr::summarise(total = sum(rainfed_ha)) |>
    dplyr::pull(total)
  testthat::expect_equal(yr_2001, 1200, tolerance = 1e-6)
})

# Years filter ------------------------------------------------------------------

testthat::test_that("build_gridded_landuse filters year-keyed inputs when years is set", {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L,         1L,             15L,               1000,
    2001L,         1L,             15L,               1200,
    2002L,         1L,             15L,               1400
  )

  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 0.5,
    0.75, 50.25, 15L, 0.5
  )

  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 500,
    0.75, 50.25, 2000L, 500,
    0.25, 50.25, 2001L, 600,
    0.75, 50.25, 2001L, 600,
    0.25, 50.25, 2002L, 700,
    0.75, 50.25, 2002L, 700
  )

  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25, 1L, 1,
    0.75, 50.25, 1L, 1
  )

  result <- whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(years = c(2000L, 2002L))
  )

  testthat::expect_setequal(unique(result$year), c(2000L, 2002L))
  testthat::expect_equal(nrow(result), 4L)
})

testthat::test_that("build_gridded_landuse warns for requested years missing in country_areas", {
  fix <- two_country_fixture()
  testthat::expect_warning(
    whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(years = c(2000L, 1999L))
    ),
    "1999"
  )
})

testthat::test_that("shared cells keep independent polity landuse compartments", {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2000L,         1L,             15L,                100,
    2000L,         2L,             15L,                200
  )
  crop_patterns <- tibble::tribble(
    ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25,             15L,               1.0
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  country_grid <- tibble::tribble(
    ~polycell_id, ~lon, ~lat, ~area_code, ~cell_area_frac,
    "a", 0.25, 50.25, 1L, 0.25,
    "b", 0.25, 50.25, 2L, 0.75
  )

  result <- whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid
  )

  totals <- result |>
    dplyr::summarise(
      total = sum(rainfed_ha + irrigated_ha),
      .by = area_code
    ) |>
    dplyr::arrange(area_code)

  testthat::expect_equal(result$polycell_id, c("a", "b"))
  testthat::expect_equal(totals$total, c(100, 200), tolerance = 1e-6)

  cft_map <- tibble::tibble(
    item_prod_code = 15L,
    cft_name = "temperate_cereals"
  )
  cft_result <- whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(cft_mapping = cft_map)
  )

  testthat::expect_equal(nrow(cft_result), 2L)
  testthat::expect_setequal(cft_result$area_code, c(1L, 2L))
})

# S-A6 -- every allocation is keyed on the polycell -----------------------------
#
# The border fixture the criterion asks for: two polities sharing one cell with
# deliberately incompatible national totals. It is built to be NON-degenerate,
# because a fixture with one key per cell, equal shares or equal totals cannot
# tell polycell keying apart from cell-then-split: two polycells per shared
# cell, unequal shares (10/90), totals differing 100-fold, and each polity also
# present in a cell it holds alone so its share denominator is testable.
.sa6_border_fixture <- function(area_1 = 1000, area_2 = 10) {
  list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             15L,             area_1,
      2000L,         2L,             15L,             area_2
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               0.5,
      0.75, 50.25,             15L,               0.5,
      1.25, 50.25,             15L,               0.5
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,       100000,
      0.75, 50.25, 2000L,       100000,
      1.25, 50.25, 2000L,       100000
    ),
    country_grid = tibble::tribble(
      ~polycell_id,  ~lon,  ~lat, ~area_code, ~cell_area_frac,
      "shared-1",   0.25, 50.25,         1L,             0.1,
      "shared-2",   0.25, 50.25,         2L,             0.9,
      "own-1",      0.75, 50.25,         1L,             1.0,
      "own-2",      1.25, 50.25,         2L,             1.0
    )
  )
}

testthat::test_that("a shared cell delivers only what each polycell carries", {
  fix <- .sa6_border_fixture()
  result <- do.call(whep::build_gridded_landuse, fix)

  # Every output row is polycell-keyed, and the shared cell carries two.
  testthat::expect_setequal(
    result$polycell_id,
    c("shared-1", "shared-2", "own-1", "own-2")
  )

  totals <- result |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha), .by = area_code) |>
    dplyr::arrange(area_code)
  testthat::expect_equal(totals$total, c(1000, 10), tolerance = 1e-9)

  # Each polity's share denominator is over ITS OWN polycells: polity 1 has
  # 0.5 * 100000 * 0.1 in the shared cell against 0.5 * 100000 in its own, so
  # it keeps 1000 * 5000 / 55000 there; polity 2 keeps 10 * 45000 / 95000.
  by_pc <- stats::setNames(
    result$rainfed_ha + result$irrigated_ha,
    result$polycell_id
  )
  testthat::expect_equal(
    unname(by_pc[["shared-1"]]),
    1000 * 5000 / 55000,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    unname(by_pc[["shared-2"]]),
    10 * 45000 / 95000,
    tolerance = 1e-9
  )

  # THE discriminating assertion. Computing the cell's allocation and splitting
  # it afterwards makes the two compartments' shares equal to the AREA shares,
  # 0.1 / 0.9. Keyed on the polycell they are 19.2, because the national totals
  # differ 100-fold. Conservation alone cannot tell these apart.
  ratio <- by_pc[["shared-1"]] / by_pc[["shared-2"]]
  testthat::expect_gt(ratio, 19)
  testthat::expect_false(isTRUE(all.equal(ratio, 0.1 / 0.9)))
})

testthat::test_that("a neighbour's national total cannot move a polycell", {
  # S-A3/S-A6 stated as an independence property rather than a number: change
  # ONLY polity 1's national area and polity 2's grid must be bit-identical.
  small <- do.call(whep::build_gridded_landuse, .sa6_border_fixture(1000, 10))
  # The large run breaches polity 1's own ceiling and says so; that warning is
  # incidental here and is pinned by its own test below.
  large <- suppressWarnings(do.call(
    whep::build_gridded_landuse,
    .sa6_border_fixture(50000000, 10)
  ))
  pick <- function(x) {
    x |>
      dplyr::filter(area_code == 2L) |>
      dplyr::arrange(polycell_id) |>
      dplyr::select(polycell_id, rainfed_ha, irrigated_ha)
  }
  testthat::expect_identical(pick(small), pick(large))
  # ... and polity 1 really did move, so the test is not vacuously satisfied.
  testthat::expect_gt(
    sum(dplyr::filter(large, area_code == 1L)$rainfed_ha),
    sum(dplyr::filter(small, area_code == 1L)$rainfed_ha)
  )
})

testthat::test_that("capacity is clipped per polycell, not per physical cell", {
  # The shared cell holds 1000 ha of cropland split 50/50, so each compartment
  # may carry 500 ha. Polity 1 is forced over its half; polity 2 must not be
  # rescaled by its neighbour's overload.
  fix <- .sa6_border_fixture()
  fix$gridded_cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25, 50.25, 2000L,         1000,
    0.75, 50.25, 2000L,          100,
    1.25, 50.25, 2000L,       100000
  )
  fix$country_grid$cell_area_frac <- c(0.5, 0.5, 1, 1)
  fix$country_areas$harvested_area_ha <- c(2000, 10)

  result <- suppressWarnings(do.call(whep::build_gridded_landuse, fix))
  totals <- result |>
    dplyr::summarise(total = sum(rainfed_ha + irrigated_ha), .by = area_code) |>
    dplyr::arrange(area_code)
  testthat::expect_equal(totals$total, c(2000, 10), tolerance = 1e-6)

  # Polity 2's own two compartments are untouched by polity 1's redistribution.
  reference <- fix
  reference$country_areas$harvested_area_ha <- c(600, 10)
  ref_result <- suppressWarnings(
    do.call(whep::build_gridded_landuse, reference)
  )
  pick <- function(x) {
    x |>
      dplyr::filter(area_code == 2L) |>
      dplyr::arrange(polycell_id) |>
      dplyr::pull(rainfed_ha)
  }
  testthat::expect_equal(pick(result), pick(ref_result), tolerance = 1e-12)
})

testthat::test_that("a breached capacity ceiling is reported, not absorbed", {
  # AM-5 risk 19. `.redistribute_country_dt()` rescales back to the national
  # target after the logit passes, so when a country's cells cannot hold its
  # total the per-cell ceiling gives way silently. Shrinking the land
  # denominator makes this strictly more common, so the breach is measured.
  fix <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             15L,                500
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               1.0
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,          100
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,         1L,               1
    )
  )
  testthat::expect_warning(
    result <- do.call(whep::build_gridded_landuse, fix),
    "more harvested area than their capacity"
  )
  # The magnitude is reported, and it is the real excess: 500 allocated into a
  # 100 ha ceiling.
  testthat::expect_warning(
    do.call(whep::build_gridded_landuse, fix),
    "400 ha over"
  )
  testthat::expect_equal(sum(result$rainfed_ha), 500, tolerance = 1e-6)

  # Halving the compartment's share halves the ceiling and the breach grows --
  # the mechanism the migration makes more common, pinned.
  tighter <- fix
  tighter$country_grid$cell_area_frac <- 0.5
  testthat::expect_warning(
    do.call(whep::build_gridded_landuse, tighter),
    "450 ha over"
  )

  # A country that fits inside its ceiling raises nothing.
  roomy <- fix
  roomy$gridded_cropland$cropland_ha <- 10000
  testthat::expect_no_warning(do.call(whep::build_gridded_landuse, roomy))
})

testthat::test_that("splitting a polycell in two changes no cell's allocation", {
  # The one S-A6 property the border fixtures above cannot reach: two polycells
  # of the SAME `area_code` inside one cell. That is not hypothetical -- DA-23
  # records `polity_area_crosswalk` folding 544 polity codes into 201 buckets,
  # with bucket 206 holding Sudan and South Sudan, so a cell on that border
  # yields exactly this shape.
  #
  # Both potential and capacity are linear in `cell_area_frac`, so splitting one
  # compartment into two whose shares sum to the original is EXACTLY neutral
  # under polycell-keyed redistribution. Grouping `.cell_group` on
  # (lon, lat) instead pools the two and then takes `first(rf_capacity)` --
  # one compartment's ceiling applied to both -- and the identity breaks.
  # The initial pattern overloads the first cell; the final allocation must
  # move land into the second cell while respecting the feasible ceiling.
  base_fix <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             15L,               1500
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               1.0,
      0.75, 50.25,             15L,               0.1
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,         1000,
      0.75, 50.25, 2000L,         1000
    )
  )
  whole <- c(
    base_fix,
    list(
      country_grid = tibble::tribble(
    ~polycell_id,  ~lon,  ~lat, ~area_code, ~cell_area_frac,
    "a",          0.25, 50.25,         1L,             1.0,
    "b",          0.75, 50.25,         1L,             1.0
  )
    )
  )
  split <- c(
    base_fix,
    list(
      country_grid = tibble::tribble(
    ~polycell_id,  ~lon,  ~lat, ~area_code, ~cell_area_frac,
    "a1",         0.25, 50.25,         1L,             0.4,
    "a2",         0.25, 50.25,         1L,             0.6,
    "b",          0.75, 50.25,         1L,             1.0
  )
    )
  )

  testthat::expect_no_warning(
    whole_out <- do.call(whep::build_gridded_landuse, whole)
  )
  testthat::expect_no_warning(
    split_out <- do.call(whep::build_gridded_landuse, split)
  )

  per_cell <- function(x) {
    x |>
      dplyr::summarise(
        total = sum(rainfed_ha + irrigated_ha),
        .by = c(lon, lat)
      ) |>
      dplyr::arrange(lon) |>
      dplyr::pull(total)
  }
  testthat::expect_equal(
    per_cell(split_out),
    per_cell(whole_out),
    tolerance = 1e-9
  )
  # Not vacuous: the two cells really do hold different amounts, and the
  # concentrated cell was brought back to its feasible ceiling.
  testthat::expect_gt(per_cell(whole_out)[[1L]], per_cell(whole_out)[[2L]])
  testthat::expect_lte(per_cell(whole_out)[[1L]], 1000 + 1e-4)
  # The split cell's two compartments keep their own shares of it.
  split_shared <- split_out |>
    dplyr::filter(lon == 0.25) |>
    dplyr::arrange(polycell_id)
  testthat::expect_equal(
    split_shared$rainfed_ha[[2L]] / split_shared$rainfed_ha[[1L]],
    0.6 / 0.4,
    tolerance = 1e-9
  )
})

testthat::test_that("a pattern cell no compartment claims gets no allocation", {
  # `.build_base_grid_cp()` keeps every `crop_patterns` cell, so a cell outside
  # `country_grid` used to arrive with an NA `area_code` and an NA share that
  # was replaced by 1 -- a whole-cell allocation to a polity that does not
  # exist, reachable whenever `country_areas` itself carries an NA code.
  fix <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             15L,                100,
      2000L,         NA_integer_,    15L,               9999
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               1.0,
      9.25,  9.25,             15L,               1.0
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,         1000,
      9.25,  9.25, 2000L,         1000
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,         1L,               1
    )
  )
  warnings <- testthat::capture_warnings(
    result <- do.call(whep::build_gridded_landuse, fix)
  )
  testthat::expect_match(warnings, "in no polity compartment", all = FALSE)
  testthat::expect_match(warnings, "no allocatable grid cell", all = FALSE)
  testthat::expect_false(any(is.na(result$area_code)))
  testthat::expect_false(any(result$lon == 9.25))
  # The unkeyed national total is not fabricated onto the orphan cell.
  testthat::expect_equal(
    sum(result$rainfed_ha + result$irrigated_ha),
    100,
    tolerance = 1e-9
  )
})

testthat::test_that("time-varying country grids select the valid polity year", {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    1990L,         1L,             15L,                100,
    2000L,         2L,             15L,                200
  )
  crop_patterns <- tibble::tribble(
    ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25,             15L,               1.0
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 1990L, 1000,
    0.25, 50.25, 2000L, 1000
  )
  country_grid <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~cell_area_frac, ~year,
    0.25, 50.25,         1L,               1, 1990L,
    0.25, 50.25,         2L,               1, 2000L
  )

  result <- whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid
  )

  actual <- result |>
    dplyr::arrange(year) |>
    dplyr::select(year, area_code, rainfed_ha)

  testthat::expect_equal(actual$year, c(1990L, 2000L))
  testthat::expect_equal(actual$area_code, c(1L, 2L))
  testthat::expect_equal(actual$rainfed_ha, c(100, 200), tolerance = 1e-6)
})

# area_key ----------------------------------------------------------------

# 276 Sudan and 277 South Sudan are both reporting areas of bucket 206, so a
# grid keyed on them cannot join a polity-keyed national table; 68 is its own
# bucket and stands in for the rest of the world, which must stay untouched.
off_bucket_fixture <- function() {
  list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,       276L,             15L,               1000,
      2000L,       277L,             15L,                500,
      2000L,        68L,             15L,                300
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               1.0,
      0.75, 50.25,             15L,               1.0,
      1.25, 50.25,             15L,               1.0
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat, ~year, ~cropland_ha,
      0.25, 50.25, 2000L,        10000,
      0.75, 50.25, 2000L,        10000,
      1.25, 50.25, 2000L,        10000
    ),
    # The middle cell is shared by two areas of one bucket: that is the fold
    # the re-key has to collapse without picking a winner.
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,       276L,             1.0,
      0.75, 50.25,       276L,             0.6,
      0.75, 50.25,       277L,             0.4,
      1.25, 50.25,        68L,             1.0
    )
  )
}

testthat::test_that("build_gridded_landuse keeps unfolded Sudan codes silent", {
  fix <- off_bucket_fixture()

  testthat::expect_no_warning(
    result <- whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid
    )
  )
  # With buckets unfolded (#680), 276 and 277 are their own polity_area_codes.
  testthat::expect_setequal(result$area_code, c(276L, 277L, 68L))
  testthat::expect_equal(
    sum(result$area_code != result$polity_area_code),
    0L
  )
  testthat::expect_false(rlang::has_name(result, "grid_area_code"))
})

testthat::test_that("build_gridded_landuse warns when a bucket lookup folds", {
  fix <- off_bucket_fixture()
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(68L, 276L, 277L),
        polity_area_code = c(68L, 206L, 206L)
      )
    },
    .package = "whep"
  )

  testthat::expect_warning(
    result <- whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid
    ),
    "cannot join"
  )
  testthat::expect_setequal(result$area_code, c(276L, 277L, 68L))
  testthat::expect_false(rlang::has_name(result, "grid_area_code"))
})

testthat::test_that("build_gridded_landuse keeps on-bucket grids silent", {
  fix <- off_bucket_fixture()
  on_bucket <- dplyr::filter(fix$country_grid, area_code == 68L)
  on_bucket_patterns <- dplyr::filter(fix$crop_patterns, lon == 1.25)
  on_bucket_cropland <- dplyr::filter(fix$gridded_cropland, lon == 1.25)

  testthat::expect_no_warning(
    whep::build_gridded_landuse(
      dplyr::filter(fix$country_areas, area_code == 68L),
      on_bucket_patterns,
      on_bucket_cropland,
      on_bucket
    )
  )
})

testthat::test_that("area_key = polity_area leaves no disagreeing key", {
  testthat::skip_if_not_installed("pointblank")
  fix <- off_bucket_fixture()
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(68L, 276L, 277L),
        polity_area_code = c(68L, 206L, 206L)
      )
    },
    .package = "whep"
  )

  result <- whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(area_key = "polity_area")
  )

  # The invariant #582 asks for: no row carries two territorial keys that
  # disagree, and every key is one a polity-keyed national table publishes.
  testthat::expect_equal(
    sum(result$area_code != result$polity_area_code),
    0L
  )
  testthat::expect_equal(whep:::.cell_polity_off_bucket(result), integer(0))
  pointblank::expect_col_vals_in_set(
    result,
    columns = "area_code",
    set = c(68L, 206L)
  )
  # One area_code carries one polity label.
  labels <- dplyr::distinct(
    result,
    area_code,
    reporting_polity_code,
    reporting_polity_name
  )
  testthat::expect_equal(nrow(labels), dplyr::n_distinct(result$area_code))
})

testthat::test_that("area_key = polity_area carries the raw code and mass", {
  fix <- off_bucket_fixture()
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(68L, 276L, 277L),
        polity_area_code = c(68L, 206L, 206L)
      )
    },
    .package = "whep"
  )

  keyed <- whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(area_key = "polity_area")
  )
  raw <- suppressWarnings(whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid
  ))

  testthat::expect_equal(
    sum(keyed$rainfed_ha + keyed$irrigated_ha),
    sum(raw$rainfed_ha + raw$irrigated_ha),
    tolerance = 1e-9
  )
  # The shared cell folds two reporting areas into one bucket row, and both
  # raw codes survive the fold rather than one being picked.
  shared <- dplyr::filter(keyed, lon == 0.75)
  testthat::expect_equal(nrow(shared), 1L)
  testthat::expect_equal(shared$grid_area_code, "276+277")
  testthat::expect_equal(
    shared$rainfed_ha + shared$irrigated_ha,
    sum(
      dplyr::filter(raw, lon == 0.75) |>
        dplyr::pull(rainfed_ha),
      dplyr::filter(raw, lon == 0.75) |>
        dplyr::pull(irrigated_ha)
    ),
    tolerance = 1e-9
  )
  # An area that is already its own bucket keeps its code unchanged.
  testthat::expect_equal(
    dplyr::filter(keyed, area_code == 68L)$grid_area_code,
    "68"
  )
})

testthat::test_that("build_gridded_landuse rejects an unknown area_key", {
  fix <- off_bucket_fixture()

  testthat::expect_error(
    whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(area_key = "polity")
    ),
    class = "rlang_error"
  )
})

testthat::test_that("the re-key keeps a code the crosswalk does not carry", {
  # A gap must stay visible as its own code rather than becoming an NA key.
  unknown <- tibble::tibble(
    year = 2000L,
    area_code = 99999L,
    lon = 0.25,
    lat = 50.25,
    rainfed_ha = 5,
    irrigated_ha = 1
  )

  out <- whep:::.spatialize_to_bucket(unknown, c("rainfed_ha", "irrigated_ha"))

  testthat::expect_equal(out$area_code, 99999L)
  testthat::expect_equal(out$grid_area_code, "99999")
  testthat::expect_equal(out$rainfed_ha, 5)
})

# --- Reporting areas the grid cannot represent at all (whep#461) ---------
#
# Substituting one cell-to-polity crosswalk for another is a data-wiring
# change with no engine change, so nothing in the engine notices when the two
# grids disagree about which reporting codes exist. On the deployed pair they
# do: the fractional crosswalk still keys Ethiopia 62 and Sudan 206 where the
# centroid grid uses 238 and 276, and swapping it in deletes both countries'
# whole national total. `.warn_unallocated_crops()` cannot show that -- it
# fires per (country, crop) per year and already names 178 codes on the
# unswapped grid, so two more codes in that list are invisible.
.grid_vintage_fixture <- function() {
  list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,       238L,             15L,               1000,
      2000L,        68L,             15L,                500
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,                 1,
      0.75, 50.25,             15L,                 1
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,          5000,
      0.75, 50.25, 2000L,          5000
    ),
    # `cell_area_frac` is explicit because C8/S-A5 forbids the share-less grid
    # this fixture arrived with: `.abort_missing_polity_share()` refuses a
    # crosswalk carrying no share rather than defaulting it to 1 and handing a
    # border cell wholly to one polity. `1` is the honest value here -- each of
    # these cells is owned outright by the single polity keyed on it -- so the
    # missing-reporter behaviour under test is unchanged and the guard is not
    # weakened to accommodate the fixture.
    live_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,       238L,               1,
      0.75, 50.25,        68L,               1
    ),
    retired_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,        62L,               1,
      0.75, 50.25,        68L,               1
    )
  )
}

testthat::test_that("a grid holding every reporting code warns about none", {
  fix <- .grid_vintage_fixture()

  testthat::expect_no_warning(
    whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$live_grid
    )
  )
})

testthat::test_that("a re-keyed grid names the reporting areas it deletes", {
  fix <- .grid_vintage_fixture()

  warnings <- testthat::capture_warnings(
    result <- whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$retired_grid
    )
  )

  testthat::expect_match(
    warnings,
    "no cell in .*country_grid.* at all",
    all = FALSE
  )
  # The quantity at stake is the discriminator: without it the message cannot
  # tell a deleted country from a deleted island.
  testthat::expect_match(warnings, "1000 ha of harvested area", all = FALSE)
  testthat::expect_false(238L %in% result$area_code)
})

testthat::test_that("the missing-reporter warning names every absent code", {
  fn <- whep:::.warn_grid_missing_reporters
  national <- tibble::tribble(
    ~area_code, ~harvested_area_ha,
    238L,                     1000,
    276L,                      500,
    68L,                        10
  )
  grid <- tibble::tibble(area_code = 68L)

  testthat::expect_warning(
    fn(national, grid, "harvested_area_ha", "ha of harvested area"),
    "238"
  )
  testthat::expect_warning(
    fn(national, grid, "harvested_area_ha", "ha of harvested area"),
    "1500 ha"
  )
  testthat::expect_no_warning(
    fn(
      national,
      tibble::tibble(area_code = c(68L, 238L, 276L)),
      "harvested_area_ha",
      "ha of harvested area"
    )
  )
})

testthat::test_that("a national table without the value column still warns", {
  fn <- whep:::.warn_grid_missing_reporters

  testthat::expect_warning(
    fn(
      tibble::tibble(area_code = 238L),
      tibble::tibble(area_code = 68L),
      "harvested_area_ha",
      "ha of harvested area"
    ),
    "238"
  )
})

# Float underflow treated as signal (issues 1070 and 985) ---------------------

# A (country, crop) whose whole EarthStat pattern is arithmetic residue. The
# weights below are the shape the real pin carries: `crop_patterns.parquet`
# holds 315,741 values under 1e-20, in a mode near 1e-25, and for 1,991 of its
# 14,322 (area_code, item_prod_code) pairs EVERY cell is in that mode.
underflow_pattern_fixture <- function(residue = c(3e-25, 1e-25)) {
  list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             15L,               1000
    ),
    crop_patterns = tibble::tibble(
      lon = c(0.25, 0.75),
      lat = c(50.25, 50.25),
      item_prod_code = c(15L, 15L),
      harvest_fraction = residue
    ),
    # Ten times the national harvested area, so no cell can hit the capacity
    # ceiling and the split under test is the placement itself.
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat, ~year, ~cropland_ha,
      0.25, 50.25, 2000L,         6000,
      0.75, 50.25, 2000L,         4000
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,         1L,               1,
      0.75, 50.25,         1L,               1
    )
  )
}

testthat::test_that("an all-underflow pattern falls back to uniform", {
  fx <- underflow_pattern_fixture()

  testthat::expect_message(
    build_gridded_landuse(
      fx$country_areas,
      fx$crop_patterns,
      fx$gridded_cropland,
      fx$country_grid,
      config = list(years = 2000L)
    ),
    "float underflow"
  )
  result <- suppressMessages(
    build_gridded_landuse(
      fx$country_areas,
      fx$crop_patterns,
      fx$gridded_cropland,
      fx$country_grid,
      config = list(years = 2000L)
    )
  )

  # Uniform means proportional to cropland (6000:4000), NOT to the residue
  # weighted by cropland (3e-25 * 6000 : 1e-25 * 4000 = 818.18:181.82).
  testthat::expect_equal(
    result$rainfed_ha[order(result$lon)],
    c(600, 400)
  )
  testthat::expect_equal(sum(result$rainfed_ha), 1000)
})

testthat::test_that("pattern_signal_floor = 0 keeps normalising the noise", {
  fx <- underflow_pattern_fixture()

  result <- build_gridded_landuse(
    fx$country_areas,
    fx$crop_patterns,
    fx$gridded_cropland,
    fx$country_grid,
    config = list(years = 2000L, pattern_signal_floor = 0)
  )

  # The whep#1070 behaviour, kept selectable for sensitivity work: the split is
  # decided by underflow, and the national total is conserved either way, which
  # is why no total-based check could see the defect.
  testthat::expect_equal(
    result$rainfed_ha[order(result$lon)],
    c(1000 * 1800 / 2200, 1000 * 400 / 2200)
  )
  testthat::expect_equal(sum(result$rainfed_ha), 1000)
})

testthat::test_that("a residue cell beside a signal cell gets nothing", {
  fx <- underflow_pattern_fixture(residue = c(0.5, 1e-25))

  result <- build_gridded_landuse(
    fx$country_areas,
    fx$crop_patterns,
    fx$gridded_cropland,
    fx$country_grid,
    config = list(years = 2000L)
  )

  # whep#985's half: without the floor the second cell is written with an
  # allocation of about 1.3e-22 ha, which is what puts denormal float32 crop
  # stands into the LPJmL landuse forcing file.
  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_equal(result$lon, 0.25)
  testthat::expect_equal(result$rainfed_ha, 1000)
})

testthat::test_that("the floor survives the parquet round trip", {
  # Written to disk and read back rather than passed in memory: the pin is a
  # parquet file, and whep#1068 showed an in-memory fixture can be exact where
  # the real I/O path is not. 1.401298e-45 is FLT_TRUE_MIN, the smallest
  # positive float32 denormal, and the smallest value whep#985 measured in the
  # landuse forcing file.
  fx <- underflow_pattern_fixture(residue = c(1.401298464324817e-45, 1e-30))
  path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(fx$crop_patterns, path)
  round_tripped <- nanoparquet::read_parquet(path)

  testthat::expect_true(min(round_tripped$harvest_fraction) > 0)

  result <- build_gridded_landuse(
    fx$country_areas,
    round_tripped,
    fx$gridded_cropland,
    fx$country_grid,
    config = list(years = 2000L)
  )

  testthat::expect_equal(
    result$rainfed_ha[order(result$lon)],
    c(600, 400)
  )
})

testthat::test_that(".zero_pattern_underflow refuses a bad floor", {
  base <- data.table::data.table(
    area_code = 1L,
    item_prod_code = 15L,
    harvest_fraction = 1e-25
  )

  testthat::expect_error(
    whep:::.zero_pattern_underflow(base, NA_real_),
    "pattern_signal_floor"
  )
  testthat::expect_error(
    whep:::.zero_pattern_underflow(base, c(1e-12, 1e-20)),
    "pattern_signal_floor"
  )
  testthat::expect_identical(
    whep:::.zero_pattern_underflow(base, 0)$harvest_fraction,
    1e-25
  )
})

testthat::test_that("the signal floor is below EarthStat's float32 precision", {
  signal_floor <- whep:::.crop_pattern_signal_floor()

  # The smallest per-crop float32 significance floor across the 147 crops in
  # the `spatialize-crop-patterns` pin is 7.16e-12 -- that crop's own raster
  # maximum times FLT_EPSILON. The floor must sit below it, or it would discard
  # signal for that crop.
  testthat::expect_true(signal_floor > 0)
  testthat::expect_true(signal_floor < 7.159938979837773e-12)
})
testthat::test_that("the duplicate-CFT abort names every code (#621)", {
  # `item_prod_code` is numeric, so with two duplicated codes the message's
  # plural marker had nothing numeric ahead of it and cli read the quantity
  # off the code vector, aborting inside its own formatter with
  # "length(object) == 1 is not TRUE". One duplicate hides the defect
  # entirely, which is why the fixture carries two.
  mapping <- tibble::tribble(
    ~item_prod_code, ~cft,
    15L,             "temperate_cereals",
    15L,             "wheat",
    27L,             "rice",
    27L,             "rice_irrigated"
  )
  cnd <- testthat::expect_error(
    whep:::.assert_unique_cft_mapping(mapping),
    class = "rlang_error"
  )
  testthat::expect_match(conditionMessage(cnd), "15")
  testthat::expect_match(conditionMessage(cnd), "27")
  testthat::expect_match(conditionMessage(cnd), "Duplicated code")
  # A unique mapping still passes through untouched.
  unique_mapping <- tibble::tribble(
    ~item_prod_code, ~cft,
    15L,             "temperate_cereals",
    27L,             "rice"
  )
  testthat::expect_identical(
    whep:::.assert_unique_cft_mapping(unique_mapping),
    unique_mapping
  )
})

testthat::test_that("a cell with no crop pattern does not vote (#1091)", {
  # One cell grows the crop on 1% of its area and yields 2 t/ha; the other
  # grows none of it -- EarthStat still publishes 10 t/ha there, because its
  # interpolated yield footprint is wider than its harvested-area footprint,
  # so the pattern table has no row for the cell and the join leaves
  # `harvest_fraction` missing.
  cells <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~yield_t_ha, ~harvest_fraction,
    0.25, 0.25, "BWA-1966-2025",             56L,         2.0,              0.01,
    0.75, 0.25, "BWA-1966-2025",             56L,        10.0,          NA_real_
  )
  testthat::expect_warning(
    whep:::.country_mean_yield(cells),
    class = "whep_patternless_cells"
  )
  out <- suppressWarnings(whep:::.country_mean_yield(cells))
  # The absent cell is excluded, so the mean is the growing cell's own yield.
  testthat::expect_equal(out$country_mean, 2.0)
  # `dplyr::coalesce(harvest_fraction, 1.0)` gave the absent cell weight 1.0
  # against the present cell's 0.01 -- a hundredfold say for a cell growing
  # nothing -- and returned 9.92 t/ha, 4.96 times the right answer.
  testthat::expect_false(
    isTRUE(all.equal(out$country_mean, 9.920792079207921))
  )
})

testthat::test_that(".country_mean_yield weights by harvested area (#1091)", {
  cells <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~yield_t_ha, ~harvest_fraction,
    "BWA-1966-2025",             56L,         2.0,              0.03,
    "BWA-1966-2025",             56L,         6.0,              0.01,
    "BRA-1889-2025",             56L,         5.0,              0.20
  )
  out <- whep:::.country_mean_yield(cells)
  testthat::expect_equal(
    out$country_mean[out$polity_code == "BWA-1966-2025"],
    (2 * 0.03 + 6 * 0.01) / 0.04
  )
  testthat::expect_equal(
    out$country_mean[out$polity_code == "BRA-1889-2025"],
    5.0
  )
})

testthat::test_that("a pair with no pattern at all falls back (#1070)", {
  # Every cell of the pair is absent or zero-weighted, so there is no pattern
  # to weight with. `weight_total` is a sum of non-negative terms, exactly
  # zero only if every term is zero, so the guard is sound on this shape.
  cells <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~yield_t_ha, ~harvest_fraction,
    "BWA-1966-2025",             56L,         2.0,          NA_real_,
    "BWA-1966-2025",             56L,         6.0,               0.0
  )
  testthat::expect_warning(
    whep:::.country_mean_yield(cells),
    class = "whep_patternless_cells"
  )
  out <- suppressWarnings(whep:::.country_mean_yield(cells))
  testthat::expect_equal(out$country_mean, 4.0)
})

testthat::test_that(".country_mean_yield names a crop with no pattern", {
  cells <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~yield_t_ha, ~harvest_fraction,
    "BWA-1966-2025",             44L,         2.0,          NA_real_,
    "BRA-1889-2025",             44L,         3.0,          NA_real_,
    "BWA-1966-2025",             56L,         2.0,              0.01
  )
  cnd <- testthat::expect_warning(
    whep:::.country_mean_yield(cells),
    class = "whep_patternless_crop"
  )
  # Barley 44 has no pattern row anywhere -- exactly how it went missing for a
  # whole pin vintage (whep#877) -- and is named.
  testthat::expect_match(conditionMessage(cnd), "44")
})

testthat::test_that(".country_mean_yield checks its columns", {
  testthat::expect_error(
    whep:::.country_mean_yield(tibble::tibble(polity_code = "BWA-1966-2025")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.country_mean_yield(tibble::tibble(
      area_code = 20L,
      item_prod_code = 56L,
      yield_t_ha = 2.0,
      harvest_fraction = 0.01
    )),
    "polity_code"
  )
})

# expansion_threshold (whep#1001) ----------------------------------------------

# Crop 15 has 900 ha and a pattern only in cell A (capacity 500); cell B has
# 500 ha of spare cropland and no crop-15 pattern. The LandInG-style expansion
# that `expansion_threshold` used to promise would seed crop 15 into B. WHEP
# never implemented it: B stays empty and the ceiling in A gives way instead.
.pattern_full_fixture <- function() {
  list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             15L,                900
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               1
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,          500,
      0.75, 50.25, 2000L,          500
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,         1L,               1,
      0.75, 50.25,         1L,               1
    )
  )
}

.run_pattern_full <- function(config = list()) {
  fix <- .pattern_full_fixture()
  whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = config
  )
}

testthat::test_that("a crop never expands outside its pattern cells", {
  out <- NULL
  testthat::expect_warning(out <- .run_pattern_full(), "capacity")
  cell_b <- dplyr::filter(out, lon == 0.75, item_prod_code == 15L)
  testthat::expect_equal(sum(cell_b$rainfed_ha), 0)
  testthat::expect_equal(sum(out$rainfed_ha), 900, tolerance = 1e-9)
})

testthat::test_that("expansion_threshold is not a live config key", {
  defaults <- whep:::.landuse_config_defaults()
  testthat::expect_false("expansion_threshold" %in% names(defaults))
  testthat::expect_false(
    "expansion_threshold" %in% names(formals(whep:::.redistribute_country_dt))
  )
})

testthat::test_that("a supplied expansion_threshold warns, changes nothing", {
  baseline <- suppressWarnings(.run_pattern_full())
  state <- new.env(parent = emptyenv())
  state$warned <- NULL
  out <- withCallingHandlers(
    .run_pattern_full(list(expansion_threshold = 1L)),
    whep_defunct_config_key = function(w) {
      state$warned <- w
      invokeRestart("muffleWarning")
    },
    warning = function(w) invokeRestart("muffleWarning")
  )
  testthat::expect_s3_class(state$warned, "whep_defunct_config_key")
  testthat::expect_equal(out, baseline)
})


testthat::test_that("the breached-capacity worst is one cell's one regime", {
  # `worst` is the largest SINGLE-REGIME excess of one polycell, which is
  # what the ceiling is a property of. Re-deriving it as the largest per-cell
  # SUM of the two regimes is a different statistic, and it silently moved
  # the printed figure (12670 -> 12808 ha on the two-country fixture) when
  # the breach became an item-attributed table. This fixture separates them:
  # cell A is 240 ha over rainfed and 160 over irrigated (sum 400), cell B is
  # 300 ha over rainfed and nothing irrigated. The total is 700 either way;
  # the worst is 300, not 400.
  fix <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      ~irrigated_area_ha,
      2000L,         1L,             15L,                500, 200,
      2000L,         2L,             15L,                400,   0
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               1.0,
      0.75, 50.25,             15L,               1.0
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
      0.25, 50.25, 2000L,           100,            40,
      0.75, 50.25, 2000L,           100,             0
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,         1L,               1,
      0.75, 50.25,         2L,               1
    )
  )
  testthat::expect_warning(
    do.call(whep::build_gridded_landuse, fix),
    "2 polycells hold more harvested area than their capacity"
  )
  testthat::expect_warning(
    do.call(whep::build_gridded_landuse, fix),
    "700 ha over, worst 300 ha"
  )
})


# --- T13: the engine at a granted depth --------------------------------------

# Two crops, both irrigated, in a country whose first cell cannot hold what
# the pattern sends it, so the capacity redistribution runs across crops and
# both water regimes; two years, so the year loop is exercised. Pinned from
# the engine BEFORE the T13 grouping change, at worktree 603932b8 on
# 2026-09-04, by `build_gridded_landuse()` on exactly these inputs.
.t13_level0_fixture <- function() {
  list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      ~irrigated_area_ha,
      2000L,         1L,             15L,               1200,   300,
      2000L,         1L,             44L,                400,   100,
      2001L,         1L,             15L,               1300,   250,
      2001L,         1L,             44L,                300,   150
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               0.9,
      0.75, 50.25,             15L,               0.1,
      0.25, 50.25,             44L,               0.2,
      0.75, 50.25,             44L,               0.8
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
      0.25, 50.25, 2000L,           800,           200,
      0.75, 50.25, 2000L,           700,           300,
      0.25, 50.25, 2001L,           800,           200,
      0.75, 50.25, 2001L,           700,           300
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,         1L,               1,
      0.75, 50.25,         1L,               1
    )
  )
}


.t13_level0_golden <- function() {
  tibble::tribble(
    ~year,  ~lon,  ~lat, ~item_prod_code,          ~rainfed_ha,
    ~irrigated_ha,
    2000L, 0.25, 50.25,             15L, 771.00469440499353,
    232.78858458742630,
    2000L, 0.25, 50.25,             44L,  56.80420445961712,
    10.67014272728195,
    2000L, 0.75, 50.25,             15L, 128.99530559500653,
    67.21141541257366,
    2000L, 0.75, 50.25,             44L, 243.19579554038282,
    89.32985727271804,
    2001L, 0.25, 50.25,             15L, 873.37863676567554,
    204.28853324913533,
    2001L, 0.25, 50.25,             44L,  25.19393998097628,
    18.38017929773454,
    2001L, 0.75, 50.25,             15L, 176.62136323432446,
    45.71146675086465,
    2001L, 0.75, 50.25,             44L, 124.80606001902370,
    131.61982070226543
  ) |>
    dplyr::mutate(area_code = 1L)
}


testthat::test_that("level-0 redistribution preserves targets and feasible water capacity", {
  # Retain the historical row-key contract, but do not pin the old
  # premature-convergence values. Rainfed demand is infeasible here, while
  # irrigation can fit; each crop/year target must still be preserved.
  fix <- .t13_level0_fixture()
  got <- suppressWarnings(do.call(whep::build_gridded_landuse, fix)) |>
    dplyr::arrange(year, lon, item_prod_code)
  want <- .t13_level0_golden() |>
    dplyr::arrange(year, lon, item_prod_code)

  testthat::expect_identical(
    got[c("year", "area_code", "lon", "lat", "item_prod_code")],
    want[c("year", "area_code", "lon", "lat", "item_prod_code")]
  )
  totals <- got |>
    dplyr::summarise(
      harvested = sum(rainfed_ha + irrigated_ha),
      irrigated = sum(irrigated_ha),
      .by = c(year, area_code, item_prod_code)
    ) |>
    dplyr::left_join(
      fix$country_areas,
      by = c("year", "area_code", "item_prod_code")
    )
  testthat::expect_equal(totals$harvested, totals$harvested_area_ha)
  testthat::expect_equal(totals$irrigated, totals$irrigated_area_ha)
  cells <- got |>
    dplyr::summarise(
      rainfed = sum(rainfed_ha),
      irrigated = sum(irrigated_ha),
      .by = c(year, lon, lat)
    ) |>
    dplyr::left_join(fix$gridded_cropland, by = c("year", "lon", "lat"))
  testthat::expect_lte(max(cells$irrigated - cells$irrigated_ha), 1e-4)
  # Rainfed targets total 1200 ha against 1000 ha in each year; the
  # unavoidable 200 ha excess remains visible instead of losing targets.
  excess <- cells |>
    dplyr::summarise(
      excess = sum(pmax(rainfed - (cropland_ha - irrigated_ha), 0)),
      .by = year
    )
  testthat::expect_equal(excess$excess, c(200, 200), tolerance = 1e-4)
  # Not vacuous: the ceiling really did bind, so the redistribution ran.
  # One year, because the warning fires once per year and
  # `expect_warning()` consumes only the first.
  testthat::expect_warning(
    whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(years = 2000L)
    ),
    "more harvested area than their capacity"
  )
})


testthat::test_that("unit targets on a grid with no unit are refused", {
  fix <- two_country_fixture()
  fix$country_areas$level_polity_code <- "A-A1-1900-2100"
  testthat::expect_error(
    do.call(whep::build_gridded_landuse, fix),
    "no unit to place them in"
  )
})


testthat::test_that("more irrigated than harvested is refused at depth only", {
  # The gate is on the CONSTRAINED path: a national table stating unit
  # targets, which is new code with nothing pinned behind it. Level 0 is
  # deliberately left as it was. Turning irrigated > harvested into an abort
  # there would stop inputs that produce output today from producing it,
  # which is a fail-loud-vs-continue decision on a published path and not
  # one this change is entitled to take.
  fix <- two_country_fixture()
  fix$country_areas$irrigated_area_ha <- c(1500, 0)
  level0 <- suppressWarnings(do.call(whep::build_gridded_landuse, fix))
  testthat::expect_gt(nrow(level0), 0L)

  deep <- fix
  deep$country_areas$level_polity_code <- "A-A1-1900-2100"
  deep$country_grid$level_polity_code <- "A-A1-1900-2100"
  deep$country_grid$level <- 1L
  testthat::expect_error(
    do.call(whep::build_gridded_landuse, deep),
    class = "whep_spatialize_irrigation_over_area"
  )
  # The boundary itself is legal: all of a crop's area may be irrigated.
  deep$country_areas$irrigated_area_ha <- c(1000, 0)
  testthat::expect_no_error(
    suppressWarnings(do.call(whep::build_gridded_landuse, deep))
  )
  # And the driver still refuses it on the container-keyed table it is
  # handed, before any unit split happens.
  testthat::expect_error(
    allocate_level_crops(
      tibble::tibble(
        year = 2000L,
        area_code = 1L,
        item_prod_code = 15L,
        harvested_area_ha = 250,
        irrigated_area_ha = 400
      ),
      tibble::tibble(
        lon = c(0.25, 0.75),
        lat = 50.25,
        item_prod_code = 15L,
        harvest_fraction = 0.5
      ),
      tibble::tibble(
        lon = c(0.25, 0.75),
        lat = 50.25,
        year = 2000L,
        cropland_ha = 1e4
      ),
      tibble::tribble(
        ~lon,   ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
        0.25,  50.25,         1L, "U1",                   1L,               1,
        0.75,  50.25,         1L, "U2",                   1L,               1
      ),
      NULL
    ),
    class = "whep_spatialize_irrigation_over_area"
  )
})


testthat::test_that("the unit multi-cropping factor moves only granted rows", {
  # T31(g). The `multicropping` layer's factor is a national figure
  # broadcast to every cell, so a unit asked to carry more than the country
  # average breaches by construction; the unit factor is its own implied
  # intensity, under which its aggregate ceiling equals its allocation.
  fix <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~level_polity_code, ~item_prod_code,
      ~harvested_area_ha,
      2000L,         1L, "A-A1-1900-2100",               15L, 150,
      2000L,         1L, "A-A2-1900-2100",               15L, 100
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               0.5,
      0.75, 50.25,             15L,               0.5
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,          100,
      0.75, 50.25, 2000L,         1000
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
      0.25, 50.25,         1L, "A-A1-1900-2100",       1L,               1,
      0.75, 50.25,         1L, "A-A2-1900-2100",       1L,               1
    )
  )
  parts_national <- suppressWarnings(whep:::.gridded_landuse_parts(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(mc_factor = "national")
  ))
  parts_unit <- whep:::.gridded_landuse_parts(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(mc_factor = "unit")
  )
  # The allocation is the same either way here -- the reported share binds
  # and the ceiling is soft -- but which ceiling was in force is not.
  testthat::expect_equal(
    parts_national$allocation$rainfed_ha,
    parts_unit$allocation$rainfed_ha,
    tolerance = 1e-9
  )
  in_force <- function(parts) {
    dplyr::filter(parts$breach, in_force)
  }
  testthat::expect_equal(in_force(parts_national)$rf_over, 50)
  testthat::expect_equal(nrow(in_force(parts_unit)), 0L)
  # BOTH bases are reported in both runs, which is what makes the change
  # measurable rather than merely adopted.
  testthat::expect_setequal(parts_unit$breach$mc_basis, "national")
  testthat::expect_false(any(parts_unit$breach$in_force))
  testthat::expect_equal(parts_unit$breach$rf_over, 50)
})


testthat::test_that("a cell's breach is attributed to its items pro rata", {
  fix <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             15L,                300,
      2000L,         1L,             44L,                100
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               1.0,
      0.25, 50.25,             44L,               1.0
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,          100
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,         1L,               1
    )
  )
  parts <- suppressWarnings(do.call(whep:::.gridded_landuse_parts, fix))
  breach <- dplyr::arrange(parts$breach, item_prod_code)
  # 400 ha allocated into a 100 ha ceiling: the cell is 300 ha over, and the
  # two items carry it in the 3:1 proportion of their own allocations.
  testthat::expect_equal(sum(breach$rf_over), 300, tolerance = 1e-9)
  testthat::expect_equal(breach$rf_over, c(225, 75), tolerance = 1e-9)
  testthat::expect_setequal(breach$item_prod_code, c(15L, 44L))
})


testthat::test_that("the pattern extension reaches granted units only", {
  # A layer holding one granted unit and one level-0 country in the SAME
  # cell. Neither has a `crop_patterns` row for item 44; only the unit gains
  # one, so the level-0 country's allocation cannot change.
  fix <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             44L,                100,
      2000L,         2L,             44L,                 80
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               1.0
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,        10000
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
      0.25, 50.25,         1L, "A-A1-1900-2100",       1L,             0.5,
      0.25, 50.25,         2L, NA_character_,          0L,             0.5
    )
  )
  plain <- suppressWarnings(do.call(whep::build_gridded_landuse, fix))
  extended <- suppressWarnings(do.call(
    whep::build_gridded_landuse,
    c(fix, list(config = list(pattern_extension = "granted_units")))
  ))
  # Without the extension neither country can place item 44 at all.
  testthat::expect_equal(nrow(plain), 0L)
  # With it, the granted unit places its 100 ha uniformly over its own
  # cropland and the level-0 country still places nothing.
  testthat::expect_equal(nrow(extended), 1L)
  testthat::expect_equal(extended$area_code, 1L)
  testthat::expect_equal(extended$rainfed_ha, 100, tolerance = 1e-9)
})

testthat::test_that("polity_support is a live config key", {
  # `.resolve_landuse_config()` ABORTS on a key it does not know, so adding the
  # argument to the call without adding it to the defaults would have aborted
  # every year-aware run on its first line -- and only there, because
  # `run_spatialize()` is the only caller that passes it.
  defaults <- whep:::.landuse_config_defaults()

  testthat::expect_true("polity_support" %in% names(defaults))
  testthat::expect_null(defaults$polity_support)
  testthat::expect_no_error(
    whep:::.resolve_landuse_config(list(polity_support = NULL))
  )
})

testthat::test_that("successors folded onto one polity keep their sum", {
  # whep#1367. `country_areas` reports successors on a constant-territory
  # basis -- Russia and Ukraine in 1961, Sudan and South Sudan in 2010 -- and
  # the lineage step keys every one of them onto the polity the year-aware
  # support holds that year (the USSR, Sudan 1956-2011). Left as separate
  # rows, each (area, crop) row was joined to the polity's cells once per
  # duplicate, so the share denominators doubled and each row placed half
  # its area: 2010 Sudan placed 5.74 of its 11.49 Mha. With fifteen USSR
  # successors the join outgrew data.table's cartesian limit and aborted.
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    1961L, 185L, 15L, 1000, 100,
    1961L, 230L, 15L, 500, 50
  )
  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    40.25, 55.25, 15L, 0.6,
    30.25, 50.25, 15L, 0.4
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha, ~irrigated_ha,
    40.25, 55.25, 1961L, 2000, 200,
    30.25, 50.25, 1961L, 2000, 200
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac, ~start_year, ~end_year,
    40.25, 55.25, 228L, 1, 1945L, 1992L,
    30.25, 50.25, 228L, 1, 1945L, 1992L
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year, ~area_code,
    "F228-1945-1991", 1945L, 1992L, 228L
  )

  result <- suppressWarnings(suppressMessages(build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(polity_support = support)
  )))

  testthat::expect_equal(
    sum(result$rainfed_ha + result$irrigated_ha),
    1500,
    tolerance = 1e-9
  )
  testthat::expect_equal(sum(result$irrigated_ha), 150, tolerance = 1e-9)
  testthat::expect_setequal(unique(result$area_code), 228L)
})

testthat::test_that("the missing-reporter guard is year-aware (whep#1319)", {
  fn <- whep:::.warn_grid_missing_reporters
  grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~start_year, ~end_year,
    10.25, 50.25, 228L, 1945L, 1991L
  )
  national <- tibble::tribble(
    ~area_code, ~year, ~heads,
    228L, 1990L, 1e9,
    228L, 1991L, 1.5e9
  )
  # The code-only comparison holds: 228 is in the grid in some epoch.
  expect_supplied_guard(
    identity = length(setdiff(national$area_code, grid$area_code)) == 0L,
    guard = fn(national, grid, "heads", "head"),
    class = "rlang_warning",
    condition = "warning"
  )
  warnings <- testthat::capture_warnings(fn(national, grid, "heads", "head"))
  testthat::expect_match(warnings, "228 in 1991", all = FALSE)
  testthat::expect_match(warnings, "1.5e\\+09|1500000000", all = FALSE)
  testthat::expect_no_match(warnings, "228 in 1990")
  testthat::expect_no_warning(fn(national[1, ], grid, "heads", "head"))
})

testthat::test_that("redistribution respects feasible capacity after restoring targets", {
  # Both cells already carry this crop: no pattern expansion is required.
  # A 50/50 allocation meets the 100 ha target and both physical ceilings.
  work <- tibble::tribble(
    ~area_code, ~lon, ~lat, ~item_prod_code, ~rainfed_ha,
    ~irrigated_ha, ~rf_capacity, ~ir_capacity,
    1L, 0.25, 50.25, 15L, 99, 99, 50, 50,
    1L, 0.75, 50.25, 15L, 1, 1, 50, 50
  ) |>
    data.table::as.data.table()
  result <- whep:::.redistribute_country_dt(
    work,
    list(alloc_cols = c("area_code", "item_prod_code"), max_iterations = 1000L)
  )
  testthat::expect_equal(sum(result$rainfed_ha), 100)
  testthat::expect_equal(sum(result$irrigated_ha), 100)
  # Use the existing engine's 1e-4 ha convergence tolerance.
  testthat::expect_lte(max(result$rainfed_ha - result$rf_capacity), 1e-4)
  testthat::expect_lte(max(result$irrigated_ha - result$ir_capacity), 1e-4)
})

# Pure polity_code parity and helper coverage (#1674) -------------------------

testthat::test_that("pure polity_code landuse matches legacy area_code bit-for-bit", {
  # Multi-year, multi-crop, irrigated + capacity-constrained fixture
  fix <- .t13_level0_fixture()
  native_areas <- fix$country_areas |>
    dplyr::mutate(polity_code = "ARM-1991-2025") |>
    dplyr::select(-"area_code")
  native_grid <- fix$country_grid |>
    dplyr::mutate(polity_code = "ARM-1991-2025") |>
    dplyr::select(-"area_code")

  legacy <- suppressWarnings(do.call(whep::build_gridded_landuse, fix)) |>
    dplyr::arrange(year, lon, lat, item_prod_code)
  native <- suppressWarnings(whep::build_gridded_landuse(
    native_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    native_grid
  )) |>
    dplyr::arrange(year, lon, lat, item_prod_code)

  testthat::expect_false("area_code" %in% names(native))
  testthat::expect_identical(unique(native$polity_code), "ARM-1991-2025")
  testthat::expect_equal(
    native[c(
      "year",
      "lon",
      "lat",
      "item_prod_code",
      "rainfed_ha",
      "irrigated_ha"
    )],
    legacy[c(
      "year",
      "lon",
      "lat",
      "item_prod_code",
      "rainfed_ha",
      "irrigated_ha"
    )],
    tolerance = 1e-12
  )

  # reporting_polity_code (no area_code) promotes via .ensure_polity_key()
  promoted <- suppressWarnings(whep::build_gridded_landuse(
    dplyr::rename(native_areas, reporting_polity_code = "polity_code"),
    fix$crop_patterns,
    fix$gridded_cropland,
    dplyr::rename(native_grid, reporting_polity_code = "polity_code")
  )) |>
    dplyr::arrange(year, lon, lat, item_prod_code)
  testthat::expect_identical(promoted, native)
})

testthat::test_that("spatialize helpers operate natively on pure polity_code", {
  cells <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~yield_t_ha, ~harvest_fraction,
    "ARM-1991-2025", 56L,             2.0,         0.03,
    "ARM-1991-2025", 56L,             6.0,         0.01,
    "AFG-1919-2025", 56L,             5.0,         0.20
  )
  yields <- whep:::.country_mean_yield(cells)
  testthat::expect_false("area_code" %in% names(yields))
  testthat::expect_equal(
    yields$country_mean[yields$polity_code == "ARM-1991-2025"],
    (2 * 0.03 + 6 * 0.01) / 0.04
  )

  rekeyed <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2000L, "ARM-1991-2025", 15L,             100,                20,
    2000L, "ARM-1991-2025", 15L,             50,                 10
  )
  summed <- whep:::.sum_rekeyed_national(rekeyed)
  testthat::expect_equal(nrow(summed), 1L)
  testthat::expect_equal(summed$harvested_area_ha, 150)
  testthat::expect_equal(summed$irrigated_area_ha, 30)

  bad_irrig <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 100,
    irrigated_area_ha = 150
  )
  cnd <- testthat::expect_error(
    whep:::.check_irrigation_within_area(bad_irrig),
    class = "whep_spatialize_irrigation_over_area"
  )
  testthat::expect_match(conditionMessage(cnd), "ARM-1991-2025")
})

testthat::test_that(".sum_by_group handles gaps, NAs, and empty vectors", {
  testthat::expect_identical(
    whep:::.sum_by_group(integer(0), numeric(0), 3L),
    c(0, 0, 0)
  )
  group <- c(3L, 1L, 3L, 1L)
  weights <- c(10, NA_real_, 2.5, 4)
  testthat::expect_equal(
    whep:::.sum_by_group(group, weights, 4L),
    c(4, 0, 12.5, 0)
  )
})

testthat::test_that(".redistribute_country_dt handles edge capacities, NAs, and zero iters", {
  # Rainfed-only overload with NA, Inf, and zero capacities alongside finite ones
  work <- data.table::data.table(
    area_code = 1L,
    lon = c(0.25, 0.75, 1.25, 1.75, 0.25, 0.75),
    lat = 50.25,
    item_prod_code = c(15L, 15L, 15L, 15L, 27L, 27L),
    rainfed_ha = c(90, 10, 5, 5, 40, 10),
    irrigated_ha = c(0, 0, 0, 0, 0, 0),
    rf_capacity = c(50, 200, 0, NA_real_, 50, 200),
    ir_capacity = c(0, 0, 0, 0, 0, 0)
  )
  opts <- list(
    alloc_cols = c("area_code", "item_prod_code"),
    max_iterations = 200L
  )
  res <- whep:::.redistribute_country_dt(data.table::copy(work), opts)
  testthat::expect_false(any(c(".cell_group", ".crop_group") %in% names(res)))
  # Crop targets conserved exactly
  by_crop <- res[, list(rf = sum(rainfed_ha)), keyby = item_prod_code]
  testthat::expect_equal(by_crop$rf, c(110, 50), tolerance = 1e-9)
  # Overloaded finite cell (0.25) brought within capacity tolerance
  cell1_rf <- sum(res$rainfed_ha[res$lon == 0.25])
  testthat::expect_lte(cell1_rf - 50, 1e-4)
  # Untouched irrigated vector remains exactly zero
  testthat::expect_identical(res$irrigated_ha, rep(0, nrow(work)))

  # max_iterations = 0L still runs final target restoration cleanly
  res0 <- whep:::.redistribute_country_dt(
    data.table::copy(work),
    list(alloc_cols = opts$alloc_cols, max_iterations = 0L)
  )
  testthat::expect_equal(res0$rainfed_ha, work$rainfed_ha)

  # NA weights in input do not produce NaN or crash the fast path
  work_na <- data.table::copy(work)
  work_na$rainfed_ha[3L] <- NA_real_
  res_na <- whep:::.redistribute_country_dt(work_na, opts)
  testthat::expect_true(is.na(res_na$rainfed_ha[3L]))
  testthat::expect_equal(
    sum(res_na$rainfed_ha[res_na$item_prod_code == 15L], na.rm = TRUE),
    105,
    tolerance = 1e-9
  )
})

# whep#1034: supplied multicropping layer that joins no cell -----------------

testthat::test_that("build_gridded_landuse refuses a multicropping layer that joins nothing", {
  fix <- two_country_fixture()
  # Shifted grid: multicropping is supplied with mc = 2, but on coordinates
  # sharing no cell with the cropland grid. Unguarded, every cell silently
  # defaults to mc = 1 and redistributes (600/400 instead of 857/143) while
  # national harvested area totals still conserve to the exact hectare.
  shifted_mc <- fix$gridded_cropland |>
    dplyr::transmute(
      lon = .data$lon + 10,
      lat = .data$lat,
      year = .data$year,
      mc_rainfed = 2,
      mc_irrigated = 2
    )
  unguarded <- testthat::with_mocked_bindings(
    whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(multicropping = shifted_mc)
    ),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  c1 <- unguarded |>
    dplyr::filter(.data$area_code == 1L) |>
    dplyr::summarise(total = sum(.data$rainfed_ha)) |>
    dplyr::pull("total")
  expect_supplied_guard(
    identity = isTRUE(all.equal(c1, 1000, tolerance = 1e-4)) &&
      isTRUE(all.equal(
        unguarded$rainfed_ha[unguarded$lon == 0.25],
        600,
        tolerance = 1e-4
      )),
    guard = whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(multicropping = shifted_mc)
    )
  )

  # A year-keyed multicropping table missing the spatialized year likewise
  # filters to 0 rows and joins nothing; it must abort rather than silently
  # capping every cell at 1.
  wrong_year_mc <- fix$gridded_cropland |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      year = 1999L,
      mc_rainfed = 2,
      mc_irrigated = 2
    )
  cnd <- testthat::expect_error(
    whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(multicropping = wrong_year_mc)
    ),
    class = "whep_absent_input"
  )
  testthat::expect_identical(
    cnd$absent %||% cnd$parent$absent,
    "multicropping"
  )
})


testthat::test_that(".aggregate_to_cft fast path matches dplyr on mixed/NA/wide labels and carries restricted access", {
  wide_labels <- sprintf("src_%02d", seq_len(32L))
  dat <- tibble::tibble(
    polity_code = c(
      rep("ARM-1991-2025", 4L),
      rep("GEO-1991-2025", 2L),
      rep("AZE-1991-2025", 32L)
    ),
    lon = c(rep(0.25, 4L), rep(0.75, 2L), rep(1.25, 32L)),
    lat = 40.25,
    year = 2000L,
    item_prod_code = c(15L, 44L, 71L, 75L, 15L, 44L, seq_len(32L)),
    rainfed_ha = seq_len(38L) * 1.5,
    irrigated_ha = seq_len(38L) * 0.25,
    method_weight_rainfed = c(
      "crop_pattern",
      "cropland_proportional",
      "crop_pattern",
      NA_character_,
      NA_character_,
      NA_character_,
      wide_labels
    ),
    method_weight_irrigated = c(
      rep("no_land", 4L),
      "crop_pattern",
      "no_land",
      rep("crop_pattern", 32L)
    )
  )
  cft_map <- tibble::tibble(
    item_prod_code = unique(c(15L, 44L, 71L, 75L, seq_len(32L))),
    cft_name = "cereals"
  )

  res <- whep:::.aggregate_to_cft(dat, cft_map)
  ref <- dat |>
    dplyr::inner_join(cft_map, by = "item_prod_code") |>
    dplyr::summarise(
      rainfed_ha = sum(rainfed_ha, na.rm = TRUE),
      irrigated_ha = sum(irrigated_ha, na.rm = TRUE),
      dplyr::across(
        dplyr::all_of(c("method_weight_rainfed", "method_weight_irrigated")),
        \(x) paste(sort(unique(x), method = "radix"), collapse = ";")
      ),
      .by = c("polity_code", "lon", "lat", "year", "cft_name")
    )
  testthat::expect_equal(res, ref, tolerance = 1e-12)

  # Empty match preserves schema and restricted provenance.
  restricted <- whep::whep_carry_access(
    dplyr::mutate(dat, data_access = "restricted")
  )
  res_r <- whep:::.aggregate_to_cft(restricted, cft_map)
  testthat::expect_identical(whep::whep_data_access(res_r), "restricted")

  empty_res <- whep:::.aggregate_to_cft(
    restricted,
    tibble::tibble(item_prod_code = 99999L, cft_name = "none")
  )
  testthat::expect_identical(nrow(empty_res), 0L)
  testthat::expect_identical(whep::whep_data_access(empty_res), "restricted")
})

testthat::test_that("build_gridded_landuse and .share_pattern_groups preserve restricted provenance", {
  ca <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~data_access,
      2000L, "ARM-1991-2025", 15L,             1000,               "restricted"
    )
  )
  cp <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 40.25, 15L,             0.6,
    0.75, 40.25, 15L,             0.4
  )
  cl <- tibble::tribble(
    ~lon, ~lat,  ~year, ~cropland_ha,
    0.25, 40.25, 2000L, 800,
    0.75, 40.25, 2000L, 500
  )
  cg <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_frac,
    0.25, 40.25, "ARM-1991-2025", 1,
    0.75, 40.25, "ARM-1991-2025", 1
  )
  cft <- tibble::tibble(item_prod_code = 15L, cft_name = "wheat")
  out <- suppressMessages(whep::build_gridded_landuse(
    ca,
    cp,
    cl,
    cg,
    config = list(years = 2000L, cft_mapping = cft)
  ))
  testthat::expect_identical(whep::whep_data_access(out), "restricted")

  # .share_pattern_groups preserves row order and restricted access
  pat_r <- whep::whep_carry_access(
    tibble::tribble(
      ~lon, ~lat,  ~item_prod_code, ~harvest_fraction, ~data_access,
      0.25, 40.25, 15L,             0.2,               "restricted",
      0.25, 40.25, 44L,             0.3,               "restricted",
      0.75, 40.25, 56L,             0.5,               "restricted"
    )
  )
  xw <- tibble::tribble(
    ~item_prod_code, ~pattern_group,
    15L,             "grp1",
    44L,             "grp1"
  )
  shared <- whep:::.share_pattern_groups(pat_r, xw)
  testthat::expect_identical(whep::whep_data_access(shared), "restricted")
  testthat::expect_equal(
    shared$harvest_fraction[shared$item_prod_code %in% c(15L, 44L)],
    c(0.5, 0.5),
    tolerance = 1e-12
  )
})

# Offline invariants, edge cases, data.table safety & provenance --------------

.inv_native_fixture <- function() {
  list(
    country_areas = tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
      2000L, "ARM-1991-2025", 15L,             900,                200,
      2000L, "ARM-1991-2025", 44L,             300,                 50,
      2000L, "GEO-1991-2025", 15L,             400,                100,
      2001L, "ARM-1991-2025", 15L,             950,                220,
      2001L, "ARM-1991-2025", 44L,             250,                 30,
      2001L, "GEO-1991-2025", 15L,             450,                120
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
      0.25,  40.25, 15L,             0.8,
      0.75,  40.25, 15L,             0.2,
      1.25,  40.25, 15L,             0.5,
      0.25,  40.25, 44L,             0.3,
      0.75,  40.25, 44L,             0.7
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
      0.25,  40.25, 2000L, 650,          180,
      0.75,  40.25, 2000L, 1200,         400,
      1.25,  40.25, 2000L, 900,          300,
      0.25,  40.25, 2001L, 650,          180,
      0.75,  40.25, 2001L, 1200,         400,
      1.25,  40.25, 2001L, 900,          300
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
      0.25,  40.25, "ARM-1991-2025", 1.0,
      0.75,  40.25, "ARM-1991-2025", 0.6,
      0.75,  40.25, "GEO-1991-2025", 0.4,
      1.25,  40.25, "GEO-1991-2025", 1.0
    )
  )
}

.mk_restricted_nocol <- function(df) {
  df |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")
}

testthat::test_that("native spatialization satisfies conservation, non-negativity, and provenance invariants", {
  testthat::skip_if_not_installed("pointblank")
  fix <- .inv_native_fixture()
  out <- suppressMessages(do.call(whep::build_gridded_landuse, fix))

  out |>
    pointblank::expect_col_exists(c(
      "year",
      "polity_code",
      "lon",
      "lat",
      "item_prod_code",
      "rainfed_ha",
      "irrigated_ha",
      "method_weight_rainfed",
      "method_weight_irrigated"
    )) |>
    pointblank::expect_col_vals_not_null(c(
      "year",
      "polity_code",
      "lon",
      "lat",
      "item_prod_code",
      "rainfed_ha",
      "irrigated_ha"
    )) |>
    pointblank::expect_col_vals_gte("rainfed_ha", 0) |>
    pointblank::expect_col_vals_gte("irrigated_ha", 0) |>
    pointblank::expect_col_vals_in_set(
      "method_weight_rainfed",
      c("crop_pattern", "cropland_proportional", "no_land")
    ) |>
    pointblank::expect_col_vals_in_set(
      "method_weight_irrigated",
      c("crop_pattern", "cropland_proportional", "no_land")
    )

  testthat::expect_true(all(is.finite(out$rainfed_ha)))
  testthat::expect_true(all(is.finite(out$irrigated_ha)))
  testthat::expect_false(
    anyDuplicated(
      out[c("year", "polity_code", "lon", "lat", "item_prod_code")]
    ) >
      0L
  )

  totals <- out |>
    dplyr::summarise(
      rf = sum(.data$rainfed_ha),
      ir = sum(.data$irrigated_ha),
      .by = c("year", "polity_code", "item_prod_code")
    ) |>
    dplyr::inner_join(
      fix$country_areas,
      by = c("year", "polity_code", "item_prod_code")
    )
  testthat::expect_equal(nrow(totals), nrow(fix$country_areas))
  testthat::expect_equal(
    totals$rf,
    totals$harvested_area_ha - totals$irrigated_area_ha,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    totals$ir,
    totals$irrigated_area_ha,
    tolerance = 1e-9
  )

  # All physical cell capacities were feasible, so every polycell stays within
  # tolerance after redistribution.
  caps <- fix$gridded_cropland |>
    dplyr::inner_join(
      fix$country_grid,
      by = c("lon", "lat"),
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      rf_cap = (.data$cropland_ha - .data$irrigated_ha) * .data$cell_area_frac,
      ir_cap = .data$irrigated_ha * .data$cell_area_frac
    )
  cell_tot <- out |>
    dplyr::summarise(
      rf = sum(.data$rainfed_ha),
      ir = sum(.data$irrigated_ha),
      .by = c("year", "polity_code", "lon", "lat")
    ) |>
    dplyr::inner_join(
      caps,
      by = c("year", "polity_code", "lon", "lat")
    )
  testthat::expect_lte(max(cell_tot$rf - cell_tot$rf_cap), 1e-4)
  testthat::expect_lte(max(cell_tot$ir - cell_tot$ir_cap), 1e-4)
})

testthat::test_that("spatialization obeys unconstrained scaling linearity and pattern-weight invariance", {
  fix <- .inv_native_fixture()
  fix$gridded_cropland <- fix$gridded_cropland |>
    dplyr::mutate(
      cropland_ha = .data$cropland_ha * 10,
      irrigated_ha = .data$irrigated_ha * 10
    )
  base <- suppressMessages(do.call(whep::build_gridded_landuse, fix)) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)

  for (scale_k in c(0.25, 2.5)) {
    scaled_fix <- fix
    scaled_fix$country_areas <- fix$country_areas |>
      dplyr::mutate(
        harvested_area_ha = .data$harvested_area_ha * scale_k,
        irrigated_area_ha = .data$irrigated_area_ha * scale_k
      )
    got <- suppressMessages(do.call(whep::build_gridded_landuse, scaled_fix)) |>
      dplyr::arrange(year, polity_code, lon, lat, item_prod_code)
    testthat::expect_equal(
      got$rainfed_ha,
      base$rainfed_ha * scale_k,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      got$irrigated_ha,
      base$irrigated_ha * scale_k,
      tolerance = 1e-12
    )
  }

  # Rescaling crop_patterns by any positive constant preserves exact placement.
  pat_fix <- fix
  pat_fix$crop_patterns <- fix$crop_patterns |>
    dplyr::mutate(harvest_fraction = .data$harvest_fraction * 7.3)
  got_pat <- suppressMessages(do.call(whep::build_gridded_landuse, pat_fix)) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)
  testthat::expect_equal(got_pat$rainfed_ha, base$rainfed_ha, tolerance = 1e-12)
  testthat::expect_equal(
    got_pat$irrigated_ha,
    base$irrigated_ha,
    tolerance = 1e-12
  )
})

testthat::test_that("joint target-and-cropland scaling is homogeneous under binding capacity", {
  fix <- .inv_native_fixture()
  base <- suppressMessages(do.call(whep::build_gridded_landuse, fix)) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)

  scale_k <- 3
  scaled <- fix
  scaled$country_areas <- fix$country_areas |>
    dplyr::mutate(
      harvested_area_ha = .data$harvested_area_ha * scale_k,
      irrigated_area_ha = .data$irrigated_area_ha * scale_k
    )
  scaled$gridded_cropland <- fix$gridded_cropland |>
    dplyr::mutate(
      cropland_ha = .data$cropland_ha * scale_k,
      irrigated_ha = .data$irrigated_ha * scale_k
    )
  got <- suppressMessages(do.call(whep::build_gridded_landuse, scaled)) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)

  testthat::expect_equal(
    got$rainfed_ha,
    base$rainfed_ha * scale_k,
    tolerance = 1e-3
  )
  testthat::expect_equal(
    got$irrigated_ha,
    base$irrigated_ha * scale_k,
    tolerance = 1e-3
  )
})

testthat::test_that("build_gridded_landuse is invariant to row permutations across all inputs", {
  fix <- .inv_native_fixture()
  cft_map <- tibble::tribble(
    ~item_prod_code, ~cft_name,
    15L,             "cereals",
    44L,             "cereals"
  )
  tc <- fix$gridded_cropland |>
    dplyr::mutate(
      luh2_type = "c3ann",
      type_ha = .data$cropland_ha,
      type_irrig_ha = .data$irrigated_ha
    ) |>
    dplyr::select("lon", "lat", "year", "luh2_type", "type_ha", "type_irrig_ha")
  tm <- tibble::tribble(
    ~item_prod_code, ~luh2_type,
    15L,             "c3ann",
    44L,             "c3ann"
  )
  mc <- fix$gridded_cropland |>
    dplyr::select("lon", "lat", "year") |>
    dplyr::mutate(mc_rainfed = 1.2, mc_irrigated = 1.2)

  rev_rows <- function(df) df[rev(seq_len(nrow(df))), , drop = FALSE]

  ref <- suppressMessages(whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(type_cropland = tc, type_mapping = tm, multicropping = mc)
  )) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)

  perm <- suppressMessages(whep::build_gridded_landuse(
    rev_rows(fix$country_areas),
    rev_rows(fix$crop_patterns),
    rev_rows(fix$gridded_cropland),
    rev_rows(fix$country_grid),
    config = list(
      type_cropland = rev_rows(tc),
      type_mapping = rev_rows(tm),
      multicropping = rev_rows(mc)
    )
  )) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)

  testthat::expect_equal(perm, ref, tolerance = 1e-12)

  # Permutation invariance holds through CFT aggregation as well.
  ref_cft <- suppressMessages(whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(cft_mapping = cft_map)
  )) |>
    dplyr::arrange(year, polity_code, lon, lat, cft_name)

  perm_cft <- suppressMessages(whep::build_gridded_landuse(
    rev_rows(fix$country_areas),
    rev_rows(fix$crop_patterns),
    rev_rows(fix$gridded_cropland),
    rev_rows(fix$country_grid),
    config = list(cft_mapping = rev_rows(cft_map))
  )) |>
    dplyr::arrange(year, polity_code, lon, lat, cft_name)

  testthat::expect_equal(perm_cft, ref_cft, tolerance = 1e-12)
})

testthat::test_that("polity, year, and CFT partition-recombination identities hold", {
  fix <- .inv_native_fixture()
  full <- suppressMessages(do.call(whep::build_gridded_landuse, fix)) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)

  # Partition by polity (even across shared cell 0.75 with binding capacity).
  pols <- c("ARM-1991-2025", "GEO-1991-2025")
  by_pol <- purrr::map(pols, \(p) {
    grid_p <- dplyr::filter(fix$country_grid, .data$polity_code == p)
    pat_p <- dplyr::semi_join(fix$crop_patterns, grid_p, by = c("lon", "lat"))
    suppressMessages(whep::build_gridded_landuse(
      dplyr::filter(fix$country_areas, .data$polity_code == p),
      pat_p,
      fix$gridded_cropland,
      grid_p
    ))
  }) |>
    dplyr::bind_rows() |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)
  testthat::expect_equal(by_pol, full, tolerance = 1e-12)

  # Partition by year (including with dynamic validity intervals + year-keyed mc).
  dyn_grid <- fix$country_grid |>
    dplyr::mutate(start_year = 1995L, end_year = 2005L)
  mc_yr <- fix$gridded_cropland |>
    dplyr::select("lon", "lat", "year") |>
    dplyr::mutate(
      mc_rainfed = dplyr::if_else(.data$year == 2000L, 1, 2),
      mc_irrigated = dplyr::if_else(.data$year == 2000L, 1, 2)
    )
  full_yr <- suppressMessages(whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    dyn_grid,
    config = list(multicropping = mc_yr)
  )) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)

  by_yr <- purrr::map(c(2000L, 2001L), \(yr) {
    suppressMessages(whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      dyn_grid,
      config = list(years = yr, multicropping = mc_yr)
    ))
  }) |>
    dplyr::bind_rows() |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)
  testthat::expect_equal(by_yr, full_yr, tolerance = 1e-12)

  # CFT aggregation conserves total rainfed and irrigated area identically.
  cft_map <- tibble::tribble(
    ~item_prod_code, ~cft_name,
    15L,             "cereals",
    44L,             "cereals"
  )
  cft_out <- suppressMessages(whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(cft_mapping = cft_map)
  ))
  testthat::expect_equal(
    sum(cft_out$rainfed_ha),
    sum(full$rainfed_ha),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(cft_out$irrigated_ha),
    sum(full$irrigated_ha),
    tolerance = 1e-12
  )
})

testthat::test_that("capacity redistribution and constraint application are idempotent", {
  work <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    lon = c(0.25, 0.75, 0.25, 0.75),
    lat = 40.25,
    item_prod_code = c(15L, 15L, 44L, 44L),
    rainfed_ha = c(700, 100, 150, 50),
    irrigated_ha = c(160, 40, 40, 10),
    rf_capacity = c(500, 800, 500, 800),
    ir_capacity = c(120, 200, 120, 200)
  )
  opts <- list(
    alloc_cols = c("polity_code", "item_prod_code"),
    max_iterations = 1000L,
    mc_factor = "unit",
    native = TRUE
  )
  once <- whep:::.redistribute_country_dt(data.table::copy(work), opts)
  twice <- whep:::.redistribute_country_dt(data.table::copy(once), opts)
  testthat::expect_equal(twice$rainfed_ha, once$rainfed_ha, tolerance = 1e-12)
  testthat::expect_equal(
    twice$irrigated_ha,
    once$irrigated_ha,
    tolerance = 1e-12
  )

  # Same idempotency at .apply_capacity_constraint() boundary.
  cl <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
    0.25,  40.25, 2000L, 620,          120,
    0.75,  40.25, 2000L, 1000,         200
  )
  cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  40.25, "ARM-1991-2025", 1,
    0.75,  40.25, "ARM-1991-2025", 1
  )
  alloc_in <- tibble::as_tibble(work[,
    c(
      "polity_code",
      "lon",
      "lat",
      "item_prod_code",
      "rainfed_ha",
      "irrigated_ha"
    )
  ])
  res1 <- whep:::.apply_capacity_constraint(alloc_in, cl, cg, NULL, opts)
  res2 <- whep:::.apply_capacity_constraint(
    res1$allocated,
    cl,
    cg,
    NULL,
    opts
  )
  testthat::expect_equal(
    res2$allocated$rainfed_ha,
    res1$allocated$rainfed_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res2$allocated$irrigated_ha,
    res1$allocated$irrigated_ha,
    tolerance = 1e-12
  )
  testthat::expect_identical(nrow(res2$breach), 0L)
})

testthat::test_that("multicropping relaxation monotonically reduces breach and preserves pro-rata breach sum", {
  ca <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2000L, "ARM-1991-2025", 15L,             450,                150,
    2000L, "ARM-1991-2025", 44L,             150,                 50
  )
  cp <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  40.25, 15L,             1.0,
    0.25,  40.25, 44L,             1.0
  )
  cl <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
    0.25,  40.25, 2000L, 250,          50
  )
  cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  40.25, "ARM-1991-2025", 1
  )

  breach_at <- function(mc_val) {
    mc <- tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      mc_rainfed = mc_val,
      mc_irrigated = mc_val
    )
    suppressWarnings(suppressMessages(whep:::.gridded_landuse_parts(
      ca,
      cp,
      cl,
      cg,
      config = list(multicropping = mc)
    )))
  }

  p1 <- breach_at(1)
  p15 <- breach_at(1.5)
  p4 <- breach_at(4)

  # At mc = 1: rainfed target 400 vs cap 200 -> 200 over (3:1 split -> 150, 50);
  # irrigated target 200 vs cap 50 -> 150 over (3:1 split -> 112.5, 37.5).
  b1 <- dplyr::arrange(p1$breach, item_prod_code)
  testthat::expect_equal(b1$rf_over, c(150, 50), tolerance = 1e-9)
  testthat::expect_equal(b1$ir_over, c(112.5, 37.5), tolerance = 1e-9)

  # Monotonicity across increasing mc factors.
  s1 <- sum(p1$breach$rf_over) + sum(p1$breach$ir_over)
  s15 <- sum(p15$breach$rf_over) + sum(p15$breach$ir_over)
  s4 <- if (nrow(p4$breach) == 0L) {
    0
  } else {
    sum(p4$breach$rf_over) + sum(p4$breach$ir_over)
  }
  testthat::expect_gt(s1, s15)
  testthat::expect_gt(s15, s4)
  testthat::expect_equal(s4, 0)
})

testthat::test_that("expansion_mode argument validation and expand_after_threshold invariants hold", {
  ca <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2000L, "ARM-1991-2025", 15L,             900,                250
  )
  cp <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  40.25, 15L,             1.0
  )
  cl <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
    0.25,  40.25, 2000L, 500,          100,
    0.75,  40.25, 2000L, 600,          200
  )
  cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  40.25, "ARM-1991-2025", 1,
    0.75,  40.25, "ARM-1991-2025", 1
  )

  # Conflicting top-level and config expansion_mode must abort.
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(expansion_mode = "expand_after_threshold"),
      expansion_mode = "none"
    ),
    class = "whep_spe_invalid_config"
  )

  # Invalid expansion_threshold values under expand_after_threshold abort.
  for (bad_thr in list(0L, -5L, 1.5, NA_integer_, "10")) {
    testthat::expect_error(
      whep::build_gridded_landuse(
        ca,
        cp,
        cl,
        cg,
        config = list(expansion_threshold = bad_thr),
        expansion_mode = "expand_after_threshold"
      ),
      class = "whep_spe_invalid_threshold"
    )
  }

  # Matching top-level and config expansion_mode relieves overflow and conserves
  # both rainfed and irrigated targets with capacity_expansion provenance.
  out <- suppressMessages(whep::build_gridded_landuse(
    ca,
    cp,
    cl,
    cg,
    config = list(
      expansion_mode = "expand_after_threshold",
      expansion_threshold = 5L
    ),
    expansion_mode = "expand_after_threshold"
  ))
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_equal(sum(out$rainfed_ha), 650, tolerance = 1e-9)
  testthat::expect_equal(sum(out$irrigated_ha), 250, tolerance = 1e-9)
  testthat::expect_true(all(out$rainfed_ha >= 0 & out$irrigated_ha >= 0))
  exp_cell <- dplyr::filter(out, .data$lon == 0.75)
  testthat::expect_equal(exp_cell$rainfed_ha, 250, tolerance = 1e-4)
  testthat::expect_equal(exp_cell$irrigated_ha, 150, tolerance = 1e-4)
  testthat::expect_identical(
    exp_cell$method_weight_rainfed,
    "capacity_expansion"
  )
  testthat::expect_identical(
    exp_cell$method_weight_irrigated,
    "capacity_expansion"
  )
})

testthat::test_that("zero targets, zero cropland, and empty helper inputs behave cleanly", {
  ca_zero <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    2000L, "ARM-1991-2025", 15L,             0
  )
  cp <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  40.25, 15L,             1.0
  )
  cl <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25,  40.25, 2000L, 500
  )
  cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  40.25, "ARM-1991-2025", 1
  )
  cft <- tibble::tibble(item_prod_code = 15L, cft_name = "wheat")

  testthat::expect_no_warning(
    res_zero <- suppressMessages(whep::build_gridded_landuse(
      ca_zero,
      cp,
      cl,
      cg
    ))
  )
  testthat::expect_identical(nrow(res_zero), 0L)
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "lon",
      "lat",
      "item_prod_code",
      "rainfed_ha",
      "irrigated_ha"
    ) %in%
      names(res_zero)
  ))

  testthat::expect_no_warning(
    res_zero_cft <- suppressMessages(whep::build_gridded_landuse(
      ca_zero,
      cp,
      cl,
      cg,
      config = list(cft_mapping = cft)
    ))
  )
  testthat::expect_identical(nrow(res_zero_cft), 0L)
  testthat::expect_true("cft_name" %in% names(res_zero_cft))

  # Zero cropland warns and drops cleanly.
  ca_pos <- dplyr::mutate(ca_zero, harvested_area_ha = 500)
  cl_zero <- dplyr::mutate(cl, cropland_ha = 0)
  testthat::expect_warning(
    res_cl0 <- suppressMessages(whep::build_gridded_landuse(
      ca_pos,
      cp,
      cl_zero,
      cg
    )),
    "no allocatable grid cell"
  )
  testthat::expect_identical(nrow(res_cl0), 0L)

  # Empty gridded_cropland for that year also warns and returns 0 rows.
  testthat::expect_warning(
    res_cl_empty <- suppressMessages(whep::build_gridded_landuse(
      ca_pos,
      cp,
      cl[0L, ],
      cg
    )),
    "no allocatable grid cell"
  )
  testthat::expect_identical(nrow(res_cl_empty), 0L)

  # 0-row .redistribute_country_dt()
  empty_work <- data.table::data.table(
    polity_code = character(),
    lon = numeric(),
    lat = numeric(),
    item_prod_code = integer(),
    rainfed_ha = numeric(),
    irrigated_ha = numeric(),
    rf_capacity = numeric(),
    ir_capacity = numeric()
  )
  res_rd0 <- whep:::.redistribute_country_dt(
    empty_work,
    list(alloc_cols = c("polity_code", "item_prod_code"), max_iterations = 10L)
  )
  testthat::expect_identical(nrow(res_rd0), 0L)

  # 0-row .country_mean_yield()
  empty_cy <- tibble::tibble(
    polity_code = character(),
    item_prod_code = integer(),
    yield_t_ha = numeric(),
    harvest_fraction = numeric()
  )
  testthat::expect_no_warning(
    res_cy0 <- whep:::.country_mean_yield(empty_cy)
  )
  testthat::expect_identical(nrow(res_cy0), 0L)
  testthat::expect_identical(
    names(res_cy0),
    c("polity_code", "item_prod_code", "country_mean")
  )

  # 0-row .share_pattern_groups() and non-matching crosswalk group
  xw <- tibble::tibble(item_prod_code = 99L, pattern_group = "g1")
  res_sp0 <- whep:::.share_pattern_groups(cp[0L, ], xw)
  testthat::expect_identical(nrow(res_sp0), 0L)
  res_sp_unmatched <- whep:::.share_pattern_groups(cp, xw)
  testthat::expect_equal(res_sp_unmatched, cp)
})

testthat::test_that("validation guards reject bad config, missing columns, and invalid native inputs", {
  fix <- .inv_native_fixture()
  ca <- fix$country_areas
  cp <- fix$crop_patterns
  cl <- fix$gridded_cropland
  cg <- fix$country_grid

  # Bad config structures and unknown/invalid keys.
  testthat::expect_error(
    whep:::.resolve_landuse_config("not-a-list"),
    "named list"
  )
  testthat::expect_error(
    whep:::.resolve_landuse_config(list(2000L)),
    "named list"
  )
  testthat::expect_error(
    whep:::.resolve_landuse_config(list(unknown_opt = TRUE)),
    "unknown_opt"
  )
  testthat::expect_error(
    whep:::.resolve_landuse_config(list(mc_factor = "bad")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.resolve_landuse_config(list(pattern_extension = "bad")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(area_key = "polity_area")
    ),
    class = "whep_polity_key"
  )

  # Missing required columns across all four core inputs.
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      dplyr::select(cp, -"harvest_fraction"),
      cl,
      cg
    ),
    "harvest_fraction"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(ca, cp, dplyr::select(cl, -"cropland_ha"), cg),
    "cropland_ha"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(ca, cp, cl, dplyr::select(cg, -"lat")),
    "lat"
  )

  # Native polity key, duplicate target, negative/non-finite target, missing
  # support, duplicate grid cell, and missing physical irrigation guards.
  cg_legacy <- dplyr::mutate(cg, area_code = 1L) |>
    dplyr::select(-"polity_code")
  testthat::expect_error(
    whep::build_gridded_landuse(ca, cp, cl, cg_legacy),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      dplyr::mutate(ca, polity_code = NA_character_),
      cp,
      cl,
      cg
    ),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      dplyr::bind_rows(ca[1L, ], ca[1L, ]),
      cp,
      cl,
      cg
    ),
    class = "whep_polity_key"
  )
  for (bad_area in c(-1, NA_real_, NaN, Inf)) {
    ca_bad <- ca[1L, ]
    ca_bad$harvested_area_ha <- bad_area
    testthat::expect_error(
      whep::build_gridded_landuse(ca_bad, cp, cl, cg),
      class = "whep_polity_key"
    )
  }
  testthat::expect_error(
    whep::build_gridded_landuse(
      dplyr::mutate(
        ca[1L, ],
        polity_code = "ZZZ-1900-2025",
        irrigated_area_ha = 0
      ),
      cp,
      cl,
      cg
    ),
    class = "whep_polity_support"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca[1L, ],
      cp,
      cl,
      dplyr::bind_rows(cg, cg[1L, ])
    ),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca[1L, ],
      cp,
      dplyr::mutate(cl, irrigated_ha = 0),
      cg
    ),
    class = "whep_polity_input_irrigation"
  )

  # .check_irrigation_within_area() tolerance boundary and 0-row guard.
  ok_tol <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 100,
    irrigated_area_ha = 100 + 5e-7
  )
  testthat::expect_no_error(whep:::.check_irrigation_within_area(ok_tol))
  testthat::expect_no_error(whep:::.check_irrigation_within_area(ok_tol[0L, ]))
  bad_tol <- dplyr::mutate(ok_tol, irrigated_area_ha = 100 + 2e-6)
  testthat::expect_error(
    whep:::.check_irrigation_within_area(bad_tol),
    class = "whep_spatialize_irrigation_over_area"
  )
})

testthat::test_that("NA, NaN, Inf, and numeric helper edge cases hold", {
  # NA and NaN harvest_fraction fall back to uniform cropland-proportional.
  ca <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    2000L, "ARM-1991-2025", 15L,             1000
  )
  cp_nan <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  40.25, 15L,             NA_real_,
    0.75,  40.25, 15L,             NaN
  )
  cl <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25,  40.25, 2000L, 750,
    0.75,  40.25, 2000L, 250
  )
  cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  40.25, "ARM-1991-2025", 1,
    0.75,  40.25, "ARM-1991-2025", 1
  )
  out_nan <- suppressMessages(whep::build_gridded_landuse(
    ca,
    cp_nan,
    cl,
    cg
  )) |>
    dplyr::arrange(lon)
  testthat::expect_equal(out_nan$rainfed_ha, c(750, 250), tolerance = 1e-12)
  testthat::expect_identical(
    unique(out_nan$method_weight_rainfed),
    "cropland_proportional"
  )

  # Unit intensity clamping helper.
  testthat::expect_equal(
    whep:::.safe_intensity(
      c(0, 10, 50, 150, NA_real_),
      c(0, 0, 100, 100, 100)
    ),
    c(1, 1, 1, 1.5, 1)
  )
  testthat::expect_identical(
    whep:::.safe_intensity(numeric(0), numeric(0)),
    numeric(0)
  )

  # Positive excess helper.
  testthat::expect_identical(
    whep:::.max_positive_diff(numeric(0), numeric(0)),
    0
  )
  testthat::expect_identical(whep:::.max_positive_diff(c(-5, -1), c(-2)), 0)
  testthat::expect_identical(
    whep:::.max_positive_diff(c(-Inf, NA_real_), c(-3, NA_real_)),
    0
  )
  testthat::expect_identical(
    whep:::.max_positive_diff(c(-1, 3.5), c(2.0, 5.25)),
    5.25
  )

  # .spatial_weight_method() covers every potential x land branch
  testthat::expect_identical(
    whep:::.spatial_weight_method(
      c(1, 0, 0, NA_real_, NA_real_, NA_real_, 0, 1),
      c(10, 10, 0, 10, 0, NA_real_, NA_real_, NA_real_)
    ),
    c(
      "crop_pattern",
      "cropland_proportional",
      "no_land",
      "cropland_proportional",
      "no_land",
      "no_land",
      "no_land",
      "crop_pattern"
    )
  )
  testthat::expect_identical(
    whep:::.spatial_weight_method(numeric(0), numeric(0)),
    character(0)
  )

  # .sum_by_matrix() and .sum_by_group() with NA / NaN / gaps
  grp <- c(2L, 4L, 2L, 1L)
  wts <- c(3, NaN, 7, NA_real_)
  mat <- whep:::.build_group_sum_matrix(grp, 4L)
  cp_fn <- methods::selectMethod(Matrix::crossprod, c("dgCMatrix", "numeric"))
  testthat::expect_equal(
    whep:::.sum_by_matrix(mat, wts, cp_fn, may_have_na = TRUE),
    c(0, 10, 0, 0)
  )
  testthat::expect_equal(whep:::.sum_by_group(grp, wts, 4L), c(0, 10, 0, 0))
  testthat::expect_identical(
    whep:::.sum_by_matrix(mat, numeric(0), cp_fn),
    c(0, 0, 0, 0)
  )

  # .ensure_irrigation_cols() and .ensure_gridded_irrigation()
  ca_no_ir <- tibble::tibble(year = 2000L, harvested_area_ha = 10)
  testthat::expect_identical(
    whep:::.ensure_irrigation_cols(ca_no_ir)$irrigated_area_ha,
    0
  )
  ca_has_ir <- dplyr::mutate(ca_no_ir, irrigated_area_ha = 4)
  testthat::expect_identical(
    whep:::.ensure_irrigation_cols(ca_has_ir)$irrigated_area_ha,
    4
  )
  cl_no_ir <- tibble::tibble(lon = 0.25, lat = 40.25, cropland_ha = 10)
  testthat::expect_identical(
    whep:::.ensure_gridded_irrigation(cl_no_ir)$irrigated_ha,
    0
  )
  cl_has_ir <- dplyr::mutate(cl_no_ir, irrigated_ha = 3)
  testthat::expect_identical(
    whep:::.ensure_gridded_irrigation(cl_has_ir)$irrigated_ha,
    3
  )

  # .warn_capacity_breach() silent on 0 rows and formats native/legacy/unit
  empty_br <- data.table::data.table(
    polity_code = character(),
    rf_over = numeric(),
    ir_over = numeric()
  )
  testthat::expect_no_warning(whep:::.warn_capacity_breach(
    empty_br,
    native = TRUE
  ))
  unit_br <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    level_polity_code = "ARM-U1-1991-2025",
    rf_over = 25,
    ir_over = 0
  )
  testthat::expect_warning(
    whep:::.warn_capacity_breach(unit_br, native = TRUE),
    "unit total was preserved"
  )
})

testthat::test_that("data.table inputs stay immutable and outputs leak no .internal.selfref", {
  fix <- .inv_native_fixture()
  cp_dt <- data.table::as.data.table(fix$crop_patterns)
  cl_dt <- data.table::as.data.table(fix$gridded_cropland)
  cg_dt <- data.table::as.data.table(fix$country_grid)
  tc_dt <- data.table::as.data.table(
    fix$gridded_cropland |>
      dplyr::transmute(
        lon = .data$lon,
        lat = .data$lat,
        year = .data$year,
        luh2_type = "c3ann",
        type_ha = .data$cropland_ha,
        type_irrig_ha = .data$irrigated_ha
      )
  )
  tm_dt <- data.table::data.table(
    item_prod_code = c(15L, 44L),
    luh2_type = c("c3ann", "c3ann")
  )
  mc_dt <- data.table::data.table(
    lon = c(0.25, 0.75, 1.25),
    lat = 40.25,
    mc_rainfed = 1.5,
    mc_irrigated = 1.5
  )
  cft_dt <- data.table::data.table(
    item_prod_code = c(15L, 44L),
    cft_name = "cereals"
  )

  snap_cp <- data.table::copy(cp_dt)
  snap_cl <- data.table::copy(cl_dt)
  snap_cg <- data.table::copy(cg_dt)
  snap_tc <- data.table::copy(tc_dt)
  snap_tm <- data.table::copy(tm_dt)
  snap_mc <- data.table::copy(mc_dt)
  snap_cft <- data.table::copy(cft_dt)

  ca_rf <- dplyr::select(fix$country_areas, -"irrigated_area_ha")
  parts <- suppressMessages(whep:::.gridded_landuse_parts(
    ca_rf,
    cp_dt,
    cl_dt,
    cg_dt,
    config = list(
      type_cropland = tc_dt,
      type_mapping = tm_dt,
      multicropping = mc_dt,
      cft_mapping = cft_dt
    )
  ))
  ref <- suppressMessages(whep::build_gridded_landuse(
    ca_rf,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(
      type_cropland = tibble::as_tibble(tc_dt),
      type_mapping = tibble::as_tibble(tm_dt),
      multicropping = tibble::as_tibble(mc_dt),
      cft_mapping = tibble::as_tibble(cft_dt)
    )
  ))

  testthat::expect_s3_class(parts$allocation, "tbl_df")
  testthat::expect_s3_class(parts$breach, "tbl_df")
  testthat::expect_null(attr(
    parts$allocation,
    ".internal.selfref",
    exact = TRUE
  ))
  testthat::expect_null(attr(parts$breach, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(parts$allocation, ref, tolerance = 1e-12)

  # Every caller data.table must be untouched.
  testthat::expect_identical(cp_dt, snap_cp)
  testthat::expect_identical(cl_dt, snap_cl)
  testthat::expect_identical(cg_dt, snap_cg)
  testthat::expect_identical(tc_dt, snap_tc)
  testthat::expect_identical(tm_dt, snap_tm)
  testthat::expect_identical(mc_dt, snap_mc)
  testthat::expect_identical(cft_dt, snap_cft)

  # Legacy country_areas as data.table also stays immutable with clean tibble out.
  ca_leg_dt <- data.table::data.table(
    year = 2000L,
    area_code = 1L,
    item_prod_code = 15L,
    harvested_area_ha = 400
  )
  cg_leg_dt <- data.table::data.table(
    lon = 0.25,
    lat = 40.25,
    area_code = 1L,
    cell_area_frac = 1
  )
  snap_leg <- data.table::copy(ca_leg_dt)
  out_leg <- suppressMessages(whep::build_gridded_landuse(
    ca_leg_dt,
    cp_dt[lon == 0.25 & item_prod_code == 15L],
    cl_dt[year == 2000L & lon == 0.25],
    cg_leg_dt
  ))
  testthat::expect_identical(ca_leg_dt, snap_leg)
  testthat::expect_s3_class(out_leg, "tbl_df")
  testthat::expect_null(attr(out_leg, ".internal.selfref", exact = TRUE))

  # .spatial_legacy_rename_in() / _out() do not mutate caller data.table.
  rn_dt <- data.table::data.table(area_code = 1L, x = 2)
  rn_snap <- data.table::copy(rn_dt)
  rn_in <- whep:::.spatial_legacy_rename_in(rn_dt)
  testthat::expect_identical(rn_dt, rn_snap)
  testthat::expect_true("polity_code" %in% names(rn_in))
  rn_in_snap <- data.table::copy(rn_in)
  rn_out <- whep:::.spatial_legacy_rename_out(rn_in)
  testthat::expect_identical(rn_in, rn_in_snap)
  testthat::expect_identical(names(rn_out), c("area_code", "x"))

  # .aggregate_to_cft() and .share_pattern_groups() keep caller data.table
  # immutable and strip .internal.selfref.
  alloc_dt <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    item_prod_code = c(15L, 44L),
    rainfed_ha = c(300, 200),
    irrigated_ha = c(50, 25)
  )
  alloc_snap <- data.table::copy(alloc_dt)
  cft_res <- whep:::.aggregate_to_cft(alloc_dt, cft_dt)
  testthat::expect_identical(alloc_dt, alloc_snap)
  testthat::expect_s3_class(cft_res, "tbl_df")
  testthat::expect_null(attr(cft_res, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(cft_res$rainfed_ha, 500)
  testthat::expect_equal(cft_res$irrigated_ha, 75)

  xw_grp <- tibble::tribble(
    ~item_prod_code, ~pattern_group,
    15L,             "grp_a",
    44L,             "grp_a"
  )
  shared_dt <- whep:::.share_pattern_groups(cp_dt, xw_grp)
  testthat::expect_identical(cp_dt, snap_cp)
  testthat::expect_s3_class(shared_dt, "tbl_df")
  testthat::expect_null(attr(shared_dt, ".internal.selfref", exact = TRUE))
  # Cell (0.25, 40.25) sums 0.8 + 0.3 = 1.1 for both 15 and 44; cell 1.25 has
  # only crop 15 (0.5), which now also populates crop 44.
  c025 <- dplyr::filter(shared_dt, .data$lon == 0.25)
  testthat::expect_equal(c025$harvest_fraction, c(1.1, 1.1), tolerance = 1e-12)
  c125 <- dplyr::filter(shared_dt, .data$lon == 1.25)
  testthat::expect_setequal(c125$item_prod_code, c(15L, 44L))
  testthat::expect_equal(c125$harvest_fraction, c(0.5, 0.5), tolerance = 1e-12)
})

testthat::test_that(".collapse_encoded_col matches radix sort across bitmask and wide boundaries", {
  # n_lev = 0 (all NA) and n_grp = 0
  testthat::expect_identical(
    whep:::.collapse_encoded_col(
      c(1L, 2L),
      c(NA_integer_, NA_integer_),
      character(0),
      2L
    ),
    c("", "")
  )
  testthat::expect_identical(
    whep:::.collapse_encoded_col(integer(0), integer(0), character(0), 0L),
    character(0)
  )

  # Homogeneous-only n_lev >= 2 takes fast path without mixed decoding.
  testthat::expect_identical(
    whep:::.collapse_encoded_col(
      c(1L, 1L, 2L, 3L),
      c(2L, 2L, 1L, NA_integer_),
      c("a", "b"),
      3L
    ),
    c("b", "a", "")
  )

  # Bitmask upper boundary (30L) and first non-bitmask level (31L), plus 1L.
  for (n_lev in c(1L, 2L, 30L, 31L)) {
    lv <- sprintf("m_%02d", seq_len(n_lev))
    gid <- c(rep.int(1L, n_lev), 2L, 3L, 3L)
    code <- c(rev(seq_len(n_lev)), NA_integer_, 1L, 1L)
    got <- whep:::.collapse_encoded_col(gid, code, lv, 3L)
    want <- c(paste(lv, collapse = ";"), "", lv[[1L]])
    testthat::expect_identical(got, want)
  }
})

testthat::test_that(".spatial_encode_legacy, .spatial_decode_legacy, and .sum_rekeyed_national preserve schema", {
  tbl <- tibble::tibble(
    year = c(2000L, 2000L),
    area_code = c(15L, 68L),
    lon = c(0.25, 0.75),
    rainfed_ha = c(10, 20)
  )
  enc <- whep:::.spatial_encode_legacy(tbl)
  testthat::expect_identical(
    names(enc),
    c("year", "polity_code", "lon", "rainfed_ha")
  )
  testthat::expect_identical(enc$polity_code, c("15", "68"))

  dec <- whep:::.spatial_decode_legacy(enc)
  testthat::expect_identical(dec, tbl)

  # .spatial_decode_legacy() is a no-op when polity_code is absent.
  no_pol <- tibble::tibble(year = 2000L, rainfed_ha = 5)
  testthat::expect_identical(whep:::.spatial_decode_legacy(no_pol), no_pol)

  # .sum_rekeyed_national() on unique keys returns unchanged; on unit-keyed
  # duplicates sums per (year, polity_code, level_polity_code, item_prod_code).
  uniq <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 100,
    irrigated_area_ha = 20
  )
  testthat::expect_identical(whep:::.sum_rekeyed_national(uniq), uniq)

  unit_dup <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2000L, "ARM-1991-2025", "U1",               15L,             100,                25,
    2000L, "ARM-1991-2025", "U1",               15L,              50,                10,
    2000L, "ARM-1991-2025", "U2",               15L,              80,                20
  )
  unit_sum <- whep:::.sum_rekeyed_national(unit_dup) |>
    dplyr::arrange(level_polity_code)
  testthat::expect_identical(unit_sum$level_polity_code, c("U1", "U2"))
  testthat::expect_equal(unit_sum$harvested_area_ha, c(150, 80))
  testthat::expect_equal(unit_sum$irrigated_area_ha, c(35, 20))
})

testthat::test_that("whep_restricted_tbl provenance propagates across all supported inputs even without data_access column", {
  fix <- .inv_native_fixture()
  tc <- fix$gridded_cropland |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      year = .data$year,
      luh2_type = "c3ann",
      type_ha = .data$cropland_ha,
      type_irrig_ha = .data$irrigated_ha
    )
  tm <- tibble::tribble(
    ~item_prod_code, ~luh2_type,
    15L,             "c3ann",
    44L,             "c3ann"
  )
  mc <- fix$gridded_cropland |>
    dplyr::select("lon", "lat", "year") |>
    dplyr::mutate(mc_rainfed = 1, mc_irrigated = 1)
  cft <- tibble::tribble(
    ~item_prod_code, ~cft_name,
    15L,             "cereals",
    44L,             "cereals"
  )

  # Public baseline stays unmarked ("unknown").
  pub <- suppressMessages(whep:::.gridded_landuse_parts(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(
      type_cropland = tc,
      type_mapping = tm,
      multicropping = mc,
      cft_mapping = cft
    )
  ))
  testthat::expect_identical(whep::whep_data_access(pub$allocation), "unknown")
  testthat::expect_identical(whep::whep_data_access(pub$breach), "unknown")

  # Each restricted input (with data_access column stripped) taints output.
  cases <- list(
    ca = list(ca = .mk_restricted_nocol(fix$country_areas)),
    cp = list(cp = .mk_restricted_nocol(fix$crop_patterns)),
    cl = list(cl = .mk_restricted_nocol(fix$gridded_cropland)),
    cg = list(cg = .mk_restricted_nocol(fix$country_grid)),
    tc = list(tc = .mk_restricted_nocol(tc)),
    mc = list(mc = .mk_restricted_nocol(mc)),
    cft = list(cft = .mk_restricted_nocol(cft))
  )
  for (nm in names(cases)) {
    cc <- cases[[nm]]
    parts <- suppressMessages(whep:::.gridded_landuse_parts(
      cc$ca %||% fix$country_areas,
      cc$cp %||% fix$crop_patterns,
      cc$cl %||% fix$gridded_cropland,
      cc$cg %||% fix$country_grid,
      config = list(
        type_cropland = cc$tc %||% tc,
        type_mapping = tm,
        multicropping = cc$mc %||% mc,
        cft_mapping = cc$cft %||% cft
      )
    ))
    testthat::expect_identical(
      whep::whep_data_access(parts$allocation),
      "restricted",
      info = nm
    )
    testthat::expect_error(
      whep::whep_assert_publishable(parts$allocation),
      class = "whep_restricted_publish"
    )
    if (nm != "cft") {
      testthat::expect_identical(
        whep::whep_data_access(parts$breach),
        "restricted",
        info = nm
      )
    }
  }

  # Legacy area_key = "polity_area" preserves restricted provenance too.
  leg <- off_bucket_fixture()
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(68L, 276L, 277L),
        polity_area_code = c(68L, 206L, 206L)
      )
    },
    .package = "whep"
  )
  leg_r <- suppressMessages(whep::build_gridded_landuse(
    .mk_restricted_nocol(leg$country_areas),
    leg$crop_patterns,
    leg$gridded_cropland,
    leg$country_grid,
    config = list(area_key = "polity_area")
  ))
  testthat::expect_identical(whep::whep_data_access(leg_r), "restricted")

  # Helper provenance propagation (without data_access column).
  r_enc <- whep:::.spatial_encode_legacy(
    .mk_restricted_nocol(leg$country_areas)
  )
  r_dec <- whep:::.spatial_decode_legacy(r_enc)
  testthat::expect_identical(whep::whep_data_access(r_enc), "restricted")
  testthat::expect_identical(whep::whep_data_access(r_dec), "restricted")

  r_sum <- whep:::.sum_rekeyed_national(
    dplyr::bind_rows(
      dplyr::mutate(r_enc[1L, ], irrigated_area_ha = 0),
      dplyr::mutate(r_enc[1L, ], irrigated_area_ha = 0)
    )
  )
  testthat::expect_identical(whep::whep_data_access(r_sum), "restricted")

  r_cy <- whep:::.country_mean_yield(.mk_restricted_nocol(tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    yield_t_ha = 4.0,
    harvest_fraction = 0.5
  )))
  testthat::expect_identical(whep::whep_data_access(r_cy), "restricted")
})

testthat::test_that("n_workers > 1 matches sequential multi-year output on Unix", {
  testthat::skip_if(.Platform$OS.type == "windows")
  fix <- .inv_native_fixture()
  seq_out <- suppressMessages(whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(n_workers = 1L)
  )) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)
  par_out <- suppressMessages(whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(n_workers = 2L)
  )) |>
    dplyr::arrange(year, polity_code, lon, lat, item_prod_code)

  testthat::expect_equal(par_out, seq_out, tolerance = 1e-12)
})

# Mechanical bugfix regression tests (audit #2183) -----------------------------

testthat::test_that("M1: zero cell capacity conserves crop target and warns", {
  ca <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 1000
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 500,
    irrigated_ha = 0
  )
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  mc <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    mc_rainfed = 0,
    mc_irrigated = 1
  )

  res <- NULL
  testthat::expect_warning(
    res <- suppressMessages(whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(multicropping = mc)
    )),
    class = "whep_spatialize_capacity_breach"
  )
  testthat::expect_equal(sum(res$rainfed_ha), 1000, tolerance = 1e-9)

  # Same zero-capacity cell paired with a second headroom cell under
  # expand_after_threshold expands instead of wiping mass on iteration 1.
  cl2 <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(500, 1200),
    irrigated_ha = c(0, 0)
  )
  cg2 <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  mc2 <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    mc_rainfed = c(0, 1),
    mc_irrigated = c(1, 1)
  )
  exp_res <- testthat::expect_no_warning(
    suppressMessages(whep::build_gridded_landuse(
      ca,
      cp,
      cl2,
      cg2,
      config = list(
        multicropping = mc2,
        max_iterations = 10L,
        expansion_threshold = 3L
      ),
      expansion_mode = "expand_after_threshold"
    ))
  )
  testthat::expect_equal(sum(exp_res$rainfed_ha), 1000, tolerance = 1e-9)
  testthat::expect_equal(
    exp_res$rainfed_ha[exp_res$lon == 0.75],
    1000,
    tolerance = 1e-9
  )

  # Two crops in zero-capacity cell: crop 15 stuck preserves 1000 ha, while
  # crop 44 with a second positive-capacity pattern cell shifts to cell 0.75.
  ca_two <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    2000L, "ARM-1991-2025", 15L,             1000,
    2000L, "ARM-1991-2025", 44L,             400
  )
  cp_two <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L,             1.0,
    0.25, 50.25, 44L,             0.5,
    0.75, 50.25, 44L,             0.5
  )
  res_two <- NULL
  testthat::expect_warning(
    res_two <- suppressMessages(whep::build_gridded_landuse(
      ca_two,
      cp_two,
      cl2,
      cg2,
      config = list(multicropping = mc2)
    )),
    class = "whep_spatialize_capacity_breach"
  )
  by_crop <- dplyr::summarise(
    res_two,
    total = sum(rainfed_ha),
    .by = "item_prod_code"
  ) |>
    dplyr::arrange(item_prod_code)
  testthat::expect_equal(by_crop$total, c(1000, 400), tolerance = 1e-6)
  testthat::expect_equal(
    res_two$rainfed_ha[res_two$item_prod_code == 44L & res_two$lon == 0.75],
    400,
    tolerance = 1e-6
  )
})

testthat::test_that("M3: .country_mean_yield excludes weights of NA yields", {
  cy <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    yield_t_ha = c(4.0, NA_real_),
    harvest_fraction = c(0.25, 0.75)
  )
  out <- whep:::.country_mean_yield(cy)
  testthat::expect_equal(out$country_mean, 4.0, tolerance = 1e-12)

  # When all positive-weight rows have NA yield, fall back to unweighted valid.
  cy_fb <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    yield_t_ha = c(NA_real_, 6.0),
    harvest_fraction = c(0.8, 0.0)
  )
  out_fb <- whep:::.country_mean_yield(cy_fb)
  testthat::expect_equal(out_fb$country_mean, 6.0, tolerance = 1e-12)
})

testthat::test_that("M4: .warn_unallocated_crops catches partial drops", {
  ca <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 1000,
    irrigated_area_ha = 400
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 1000,
    irrigated_ha = 1000
  )
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  testthat::expect_warning(
    suppressMessages(whep::build_gridded_landuse(ca, cp, cl, cg)),
    "600 ha dropped"
  )

  # Legacy mode with missing irrigated_ha drops irrigated target and warns.
  ca_leg <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    item_prod_code = 15L,
    harvested_area_ha = 1000,
    irrigated_area_ha = 400
  )
  cl_leg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 1000
  )
  cg_leg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 1L,
    cell_area_frac = 1
  )
  testthat::expect_warning(
    suppressMessages(whep::build_gridded_landuse(ca_leg, cp, cl_leg, cg_leg)),
    "400 ha dropped"
  )
})

testthat::test_that("M5: empty country_areas and unmatched years keep schema", {
  ca0 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    harvested_area_ha = numeric()
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 500
  )
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  cft <- tibble::tibble(item_prod_code = 15L, cft_name = "wheat")

  nat_empty <- whep::build_gridded_landuse(ca0, cp, cl, cg)
  testthat::expect_s3_class(nat_empty, "tbl_df")
  testthat::expect_identical(nrow(nat_empty), 0L)
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "lon",
      "lat",
      "item_prod_code",
      "rainfed_ha",
      "irrigated_ha",
      "method_weight_rainfed",
      "method_weight_irrigated"
    ) %in%
      names(nat_empty)
  ))

  nat_cft <- whep::build_gridded_landuse(
    ca0,
    cp,
    cl,
    cg,
    config = list(cft_mapping = cft)
  )
  testthat::expect_s3_class(nat_cft, "tbl_df")
  testthat::expect_identical(nrow(nat_cft), 0L)
  testthat::expect_true(all(
    c("year", "polity_code", "lon", "lat", "cft_name", "rainfed_ha") %in%
      names(nat_cft)
  ))

  ca_leg0 <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    item_prod_code = integer(),
    harvested_area_ha = numeric()
  )
  cg_leg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 1L,
    cell_area_frac = 1
  )
  leg_empty <- whep::build_gridded_landuse(ca_leg0, cp, cl, cg_leg)
  testthat::expect_s3_class(leg_empty, "tbl_df")
  testthat::expect_identical(nrow(leg_empty), 0L)
  testthat::expect_true(all(
    c("year", "area_code", "lon", "lat", "item_prod_code", "rainfed_ha") %in%
      names(leg_empty)
  ))

  leg_bkt <- whep::build_gridded_landuse(
    ca_leg0,
    cp,
    cl,
    cg_leg,
    config = list(area_key = "polity_area", cft_mapping = cft)
  )
  testthat::expect_s3_class(leg_bkt, "tbl_df")
  testthat::expect_identical(nrow(leg_bkt), 0L)
  testthat::expect_true(all(
    c("area_code", "grid_area_code", "cft_name") %in% names(leg_bkt)
  ))

  # Non-overlapping config$years matches the same empty-schema path.
  ca1 <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 100
  )
  unmatched <- suppressWarnings(whep::build_gridded_landuse(
    ca1,
    cp,
    cl,
    cg,
    config = list(years = 1999L, cft_mapping = cft)
  ))
  testthat::expect_identical(nrow(unmatched), 0L)
  testthat::expect_true("cft_name" %in% names(unmatched))
})

testthat::test_that("M6: n_workers > 1 aborts on worker failure", {
  testthat::skip_if(.Platform$OS.type == "windows")
  ca <- tibble::tibble(
    year = c(2000L, 2001L),
    area_code = 1L,
    item_prod_code = 15L,
    harvested_area_ha = c(100, 200)
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = c(2000L, 2001L),
    cropland_ha = 500
  )
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 1L,
    cell_area_frac = 1,
    year = 2000L
  )
  testthat::expect_error(
    suppressWarnings(suppressMessages(whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(n_workers = 2L)
    ))),
    class = "whep_spatialize_worker_error"
  )
})

testthat::test_that("M7: data.table inputs work across spatialize paths", {
  ca_dt <- data.table::data.table(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 500,
    irrigated_area_ha = 100
  )
  cp_dt <- data.table::data.table(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl_dt <- data.table::data.table(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 600,
    irrigated_ha = 200
  )
  cg_dt <- data.table::data.table(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  mc_dt <- data.table::data.table(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    mc_rainfed = 2,
    mc_irrigated = 2
  )

  res <- suppressMessages(whep::build_gridded_landuse(
    ca_dt,
    cp_dt,
    cl_dt,
    cg_dt,
    config = list(multicropping = mc_dt)
  ))
  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(res$rainfed_ha, 400, tolerance = 1e-12)
  testthat::expect_equal(res$irrigated_ha, 100, tolerance = 1e-12)

  rekey_dt <- data.table::data.table(
    year = c(2000L, 2000L),
    polity_code = c("206", "206"),
    item_prod_code = c(15L, 15L),
    harvested_area_ha = c(300, 200),
    irrigated_area_ha = c(50, 25)
  )
  summed <- whep:::.sum_rekeyed_national(rekey_dt)
  testthat::expect_s3_class(summed, "tbl_df")
  testthat::expect_equal(summed$harvested_area_ha, 500, tolerance = 1e-12)
  testthat::expect_equal(summed$irrigated_area_ha, 75, tolerance = 1e-12)
  testthat::expect_true(data.table::is.data.table(rekey_dt))
})

testthat::test_that("M8: integer multicropping factors avoid truncation", {
  ca <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    level_polity_code = c("U1", "U2"),
    item_prod_code = 15L,
    harvested_area_ha = c(150, 100)
  )
  cp <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 0.5
  )
  cl <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(100, 1000)
  )
  cg <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    area_code = 1L,
    level_polity_code = c("U1", "U2"),
    level = 1L,
    cell_area_frac = 1
  )
  mc_int <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    mc_rainfed = c(1L, 1L),
    mc_irrigated = c(1L, 1L)
  )
  parts <- testthat::expect_no_warning(
    suppressMessages(whep:::.gridded_landuse_parts(
      ca,
      cp,
      cl,
      cg,
      config = list(multicropping = mc_int, mc_factor = "unit")
    ))
  )
  testthat::expect_identical(nrow(dplyr::filter(parts$breach, in_force)), 0L)
})

testthat::test_that("M9: helpers keep data.table immutable and clean", {
  dt_dec <- data.table::data.table(polity_code = "1", rainfed_ha = 10)
  out_dec <- whep:::.spatial_decode_legacy(dt_dec)
  testthat::expect_true(data.table::is.data.table(dt_dec))
  testthat::expect_s3_class(out_dec, "tbl_df")
  testthat::expect_null(attr(out_dec, ".internal.selfref"))

  alloc_dt <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    lon = c(0.25, 0.75),
    lat = 50.25,
    item_prod_code = 15L,
    rainfed_ha = c(800, 200),
    irrigated_ha = c(0, 0)
  )
  cap_dt <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    lon = c(0.25, 0.75),
    lat = 50.25,
    rf_capacity = c(600, 400),
    ir_capacity = c(0, 0)
  )
  opts <- list(
    alloc_cols = c("polity_code", "item_prod_code"),
    max_iterations = 100L,
    mc_factor = "unit",
    native = TRUE
  )
  invisible(whep:::.redistribute_countries_dt(
    alloc_dt,
    cap_dt,
    "ARM-1991-2025",
    opts
  ))
  testthat::expect_null(data.table::indices(alloc_dt))
  testthat::expect_null(data.table::indices(cap_dt))

  work_dt <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    lon = c(0.25, 0.75),
    lat = 50.25,
    item_prod_code = 15L,
    rainfed_ha = c(800, 200),
    irrigated_ha = c(0, 0),
    rf_capacity = c(600, 400),
    ir_capacity = c(0, 0)
  )
  work_orig <- data.table::copy(work_dt)
  invisible(whep:::.redistribute_country_dt(work_dt, opts))
  testthat::expect_equal(work_dt$rainfed_ha, work_orig$rainfed_ha)

  gcp_dt <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1,
    cell_area_frac = 1,
    cropland_ha = 500,
    irrigated_ha = 0,
    rainfed_ha = 500,
    luh2_type = "c3ann"
  )
  gcp_names <- names(gcp_dt)
  tc <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    luh2_type = "c3ann",
    type_ha = 500,
    type_irrig_ha = 0
  )
  invisible(whep:::.spatialize_type_cropland(
    gcp_dt,
    tc,
    c("polity_code", "item_prod_code")
  ))
  testthat::expect_identical(names(gcp_dt), gcp_names)

  cl <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(600, 400),
    irrigated_ha = 0
  )
  cg <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  cap_res <- whep:::.apply_capacity_constraint(
    tibble::as_tibble(alloc_dt),
    cl,
    cg,
    NULL,
    opts
  )
  testthat::expect_null(attr(cap_res$allocated, ".internal.selfref"))
  testthat::expect_null(attr(cap_res$breach, ".internal.selfref"))

  pat_dt <- data.table::data.table(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 0.5
  )
  xw_na <- tibble::tibble(
    item_prod_code = 15L,
    pattern_group = NA_character_
  )
  sp_early <- whep:::.share_pattern_groups(pat_dt, xw_na)
  testthat::expect_s3_class(sp_early, "tbl_df")
  testthat::expect_false(data.table::is.data.table(sp_early))
  testthat::expect_null(attr(sp_early, ".internal.selfref"))

  cy_dt <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    yield_t_ha = 4.0,
    harvest_fraction = 0.5
  )
  cy_out <- whep:::.country_mean_yield(cy_dt)
  testthat::expect_s3_class(cy_out, "tbl_df")
  testthat::expect_null(attr(cy_out, ".internal.selfref"))
})

testthat::test_that("M10: restricted provenance propagates on all inputs", {
  mk_r <- function(df) {
    whep::whep_carry_access(
      df,
      tibble::tibble(data_access = "restricted")
    )
  }
  ca <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 500
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 600,
    irrigated_ha = 0
  )
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  tc <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    luh2_type = "c3ann",
    type_ha = 600,
    type_irrig_ha = 0
  )
  tm_r <- mk_r(tibble::tibble(item_prod_code = 15L, luh2_type = "c3ann"))
  parts_tm <- suppressMessages(whep:::.gridded_landuse_parts(
    ca,
    cp,
    cl,
    cg,
    config = list(type_cropland = tc, type_mapping = tm_r)
  ))
  testthat::expect_identical(
    whep::whep_data_access(parts_tm$allocation),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(parts_tm$breach),
    "restricted"
  )

  # Restricted polity_support in legacy mode propagates to allocation & breach.
  ca_l <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    item_prod_code = 15L,
    harvested_area_ha = 500
  )
  cg_l <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 1L,
    cell_area_frac = 1
  )
  ps_r <- mk_r(tibble::tibble(
    polity_code = "ARM-1991-2025",
    start_year = 1991L,
    end_year = 2025L
  ))
  parts_ps <- suppressMessages(whep:::.gridded_landuse_parts(
    ca_l,
    cp,
    cl,
    cg_l,
    config = list(polity_support = ps_r)
  ))
  testthat::expect_identical(
    whep::whep_data_access(parts_ps$allocation),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(parts_ps$breach),
    "restricted"
  )

  # .share_pattern_groups() early return carries restricted xwalk provenance.
  pat <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 0.5
  )
  xw_r <- mk_r(tibble::tibble(
    item_prod_code = 15L,
    pattern_group = NA_character_
  ))
  testthat::expect_identical(
    whep::whep_data_access(whep:::.share_pattern_groups(pat, xw_r)),
    "restricted"
  )

  # .apply_capacity_constraint() carries restricted cropland/grid/mc provenance.
  alloc <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    lon = c(0.25, 0.75),
    lat = 50.25,
    item_prod_code = 15L,
    rainfed_ha = c(800, 200),
    irrigated_ha = 0
  )
  cl_cap <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(600, 400),
    irrigated_ha = 0
  )
  cg_cap <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  opts <- list(
    alloc_cols = c("polity_code", "item_prod_code"),
    max_iterations = 100L,
    mc_factor = "unit",
    native = TRUE
  )
  cap_r <- whep:::.apply_capacity_constraint(
    alloc,
    mk_r(cl_cap),
    cg_cap,
    NULL,
    opts
  )
  testthat::expect_identical(
    whep::whep_data_access(cap_r$allocated),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(cap_r$breach),
    "restricted"
  )
})

testthat::test_that("M11: .warn_unallocated_crops keeps NA codes", {
  dat <- data.table::data.table(
    polity_code = NA_character_,
    item_prod_code = 15L,
    harvested_area_ha = 9999,
    allocated_rf = 0,
    allocated_ir = 0
  )
  testthat::expect_warning(
    whep:::.warn_unallocated_crops(
      dat,
      2000L,
      c("polity_code", "item_prod_code"),
      native = FALSE
    ),
    "1 area_code:"
  )
})

testthat::test_that("M12: missing columns and bad config abort cleanly", {
  ca <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 500
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 600
  )
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )

  # cft_mapping missing cft_name or item_prod_code
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(cft_mapping = tibble::tibble(item_prod_code = 15L))
    ),
    "cft_name"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(cft_mapping = tibble::tibble(cft_name = "wheat"))
    ),
    "item_prod_code"
  )

  # multicropping missing mc_rainfed or mc_irrigated
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(multicropping = tibble::tibble(lon = 0.25, lat = 50.25))
    ),
    "mc_rainfed"
  )

  # Invalid max_iterations and n_workers (including NULL)
  for (bad_it in list(NULL, -1L, NA_integer_, 1.5, "10", Inf)) {
    testthat::expect_error(
      whep::build_gridded_landuse(
        ca,
        cp,
        cl,
        cg,
        config = list(max_iterations = bad_it)
      ),
      "max_iterations"
    )
  }
  for (bad_w in list(NULL, 0L, -2L, NA_integer_, 1.5, "2", Inf)) {
    testthat::expect_error(
      whep::build_gridded_landuse(
        ca,
        cp,
        cl,
        cg,
        config = list(n_workers = bad_w)
      ),
      "n_workers"
    )
  }

  # config$years = NA and legacy country_areas$year = NA abort cleanly
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(years = NA_integer_)
    ),
    "years"
  )
  ca_leg_na <- tibble::tibble(
    year = c(2000L, NA_integer_),
    area_code = 1L,
    item_prod_code = 15L,
    harvested_area_ha = c(100, 200)
  )
  cg_leg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 1L,
    cell_area_frac = 1
  )
  testthat::expect_error(
    whep::build_gridded_landuse(ca_leg_na, cp, cl, cg_leg),
    "year"
  )
})

testthat::test_that("M13: duplicate keys in gridded inputs abort loudly", {
  ca <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 500
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 600
  )
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )

  mc_dup <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = 50.25,
    mc_rainfed = 1,
    mc_irrigated = 1
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(multicropping = mc_dup)
    ),
    class = "whep_spatialize_duplicate_key"
  )

  cl_dup <- dplyr::bind_rows(cl, cl)
  testthat::expect_error(
    whep::build_gridded_landuse(ca, cp, cl_dup, cg),
    class = "whep_spatialize_duplicate_key"
  )

  cp_dup <- dplyr::bind_rows(cp, cp)
  testthat::expect_error(
    whep::build_gridded_landuse(ca, cp_dup, cl, cg),
    class = "whep_spatialize_duplicate_key"
  )

  tc_dup <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = 50.25,
    year = 2000L,
    luh2_type = "c3ann",
    type_ha = c(300, 300),
    type_irrig_ha = c(0, 0)
  )
  tm <- tibble::tibble(item_prod_code = 15L, luh2_type = "c3ann")
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl,
      cg,
      config = list(type_cropland = tc_dup, type_mapping = tm)
    ),
    class = "whep_spatialize_duplicate_key"
  )
})

testthat::test_that("M14: irrigated > cropland and negative inputs abort", {
  ca <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 1000
  )
  cp <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = c(0.6, 0.4)
  )
  cl_over <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(300, 600),
    irrigated_ha = c(500, 100)
  )
  cg <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  testthat::expect_error(
    whep::build_gridded_landuse(ca, cp, cl_over, cg),
    class = "whep_spatialize_invalid_cropland"
  )

  cl_neg <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(-10, 600),
    irrigated_ha = c(0, 0)
  )
  testthat::expect_error(
    whep::build_gridded_landuse(ca, cp, cl_neg, cg),
    class = "whep_spatialize_invalid_cropland"
  )

  cl_ok <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(500, 600),
    irrigated_ha = c(0, 0)
  )
  mc_neg <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    mc_rainfed = c(-1, 1),
    mc_irrigated = c(1, 1)
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl_ok,
      cg,
      config = list(multicropping = mc_neg)
    ),
    class = "whep_spatialize_invalid_mc"
  )

  tc_over <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    luh2_type = "c3ann",
    type_ha = c(100, 500),
    type_irrig_ha = c(200, 0)
  )
  tm <- tibble::tibble(item_prod_code = 15L, luh2_type = "c3ann")
  testthat::expect_error(
    whep::build_gridded_landuse(
      ca,
      cp,
      cl_ok,
      cg,
      config = list(type_cropland = tc_over, type_mapping = tm)
    ),
    class = "whep_spatialize_invalid_cropland"
  )
})

testthat::test_that("M15: .share_pattern_groups ignores NA members", {
  pat <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = c(15L, 44L),
    harvest_fraction = c(0.4, NA_real_)
  )
  xw <- tibble::tibble(
    item_prod_code = c(15L, 44L),
    pattern_group = "g1"
  )
  out <- whep:::.share_pattern_groups(pat, xw)
  testthat::expect_equal(out$harvest_fraction, c(0.4, 0.4), tolerance = 1e-12)
})

testthat::test_that("M16: 0-row breach keeps full 9-column schema", {
  ca <- tibble::tibble(
    year = 2000L,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    harvested_area_ha = 200
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 600
  )
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  parts <- suppressMessages(whep:::.gridded_landuse_parts(ca, cp, cl, cg))
  testthat::expect_identical(nrow(parts$breach), 0L)
  testthat::expect_identical(
    names(parts$breach),
    c(
      "year",
      "polity_code",
      "lon",
      "lat",
      "item_prod_code",
      "rf_over",
      "ir_over",
      "mc_basis",
      "in_force"
    )
  )
})

testthat::test_that("M17: .max_positive_diff is silent on all-NA", {
  val <- testthat::expect_no_warning(
    whep:::.max_positive_diff(c(-Inf, NA_real_), c(NA_real_))
  )
  testthat::expect_identical(val, 0)
  val2 <- testthat::expect_no_warning(
    whep:::.max_positive_diff(c(NA_real_, NA_real_), numeric(0))
  )
  testthat::expect_identical(val2, 0)
})

testthat::test_that("S1 mech: native irrigated_area_ha rejects <0/non-finite", {
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 1
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 1000,
    irrigated_ha = 500
  )
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  for (bad_ir in c(-100, NA_real_, NaN, Inf, -Inf)) {
    ca_bad <- tibble::tibble(
      year = 2000L,
      polity_code = "ARM-1991-2025",
      item_prod_code = 15L,
      harvested_area_ha = 1000,
      irrigated_area_ha = bad_ir
    )
    testthat::expect_error(
      whep::build_gridded_landuse(ca_bad, cp, cl, cg),
      class = "whep_polity_key"
    )
  }
})

testthat::test_that(".extend_base_grid_pattern preserves luh2_type from type_mapping for patternless items", {
  # Item 15 exists in crop_patterns (and base_grid_cp); item 44 is globally
  # absent from crop_patterns but defined in type_mapping; item 999 is unmapped.
  type_mapping <- tibble::tribble(
    ~item_prod_code, ~luh2_type,
    15L,             "c3ann",
    44L,             "c4ann"
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    0.25, 50.25, "ESP-1800-2025", "ESP-A1-1900-2025", 1L,     1.0
  )
  crop_patterns <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L,             1.0
  )
  ca <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2000L, "ESP-1800-2025", "ESP-A1-1900-2025", 15L,             100,                0,
    2000L, "ESP-1800-2025", "ESP-A1-1900-2025", 44L,             100,                0,
    2000L, "ESP-1800-2025", "ESP-A1-1900-2025", 999L,            50,                 0
  )

  base_cp <- whep:::.build_base_grid_cp(
    country_grid,
    crop_patterns,
    type_mapping
  )
  ext <- suppressMessages(whep:::.extend_base_grid_pattern(
    base_cp,
    country_grid,
    ca,
    list(pattern_extension = "granted_units", type_lookup = type_mapping)
  ))
  testthat::expect_identical(
    ext$luh2_type[ext$item_prod_code == 15L],
    "c3ann"
  )
  testthat::expect_identical(
    ext$luh2_type[ext$item_prod_code == 44L],
    "c4ann"
  )
  testthat::expect_true(is.na(ext$luh2_type[ext$item_prod_code == 999L]))

  # Also works via opts$type_mapping and when base_grid_cp has zero rows.
  empty_base <- base_cp[0L, ]
  ext_empty <- suppressMessages(whep:::.extend_base_grid_pattern(
    empty_base,
    country_grid,
    ca,
    list(pattern_extension = "granted_units", type_mapping = type_mapping)
  ))
  testthat::expect_identical(
    ext_empty$luh2_type[ext_empty$item_prod_code == 44L],
    "c4ann"
  )

  # Default level-0 build (pattern_extension = "none") stays untouched.
  ext_none <- whep:::.extend_base_grid_pattern(
    base_cp,
    country_grid,
    ca,
    list(pattern_extension = "none", type_lookup = type_mapping)
  )
  testthat::expect_identical(ext_none, base_cp)
})
