testthat::test_that("make_lpjml_covariate returns custom functions unchanged", {
  custom <- function(centroids_sf, year) rep(year, nrow(centroids_sf))
  testthat::expect_identical(
    whep::make_lpjml_covariate(weighting = custom),
    custom
  )
})

.lpjml_covariate_points <- function() {
  testthat::skip_if_not_installed("sf")
  sf::st_as_sf(
    tibble::tibble(
      lon = c(0.26, 0.74, 9),
      lat = c(50.24, 50.25, 50.25)
    ),
    coords = c("lon", "lat"),
    crs = 4326
  )
}

.write_lpjml_covariate_inputs <- function(dir) {
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L,         100,
    0.75, 50.25, 2000L,         200,
    0.25, 50.75, 2000L,          50,
    0.75, 50.75, 2000L,          50
  )
  type_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~luh2_type, ~type_ha,
    0.25, 50.25, 2000L, "c3ann",      100,
    0.75, 50.25, 2000L, "c3ann",      100,
    0.25, 50.75, 2000L, "c3ann",       50,
    0.75, 50.75, 2000L, "c3ann",       50,
    0.25, 50.25, 2000L, "c4ann",      500,
    0.75, 50.25, 2000L, "c4ann",      500
  )
  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25,             15L,              0.25,
    0.75, 50.25,             15L,              0.75,
    0.25, 50.75,             15L,              0.10,
    0.75, 50.75,             15L,              0.10
  )
  nanoparquet::write_parquet(
    gridded_cropland,
    file.path(dir, "gridded_cropland.parquet")
  )
  nanoparquet::write_parquet(
    type_cropland,
    file.path(dir, "type_cropland.parquet")
  )
  nanoparquet::write_parquet(
    crop_patterns,
    file.path(dir, "crop_patterns.parquet")
  )
}

testthat::test_that("total cropland covariate reads local prepared inputs", {
  tmp <- withr::local_tempdir()
  .write_lpjml_covariate_inputs(tmp)

  covariate <- whep::make_lpjml_covariate(
    input_dir = tmp,
    years = 2000L,
    weighting = "total_cropland"
  )
  values <- covariate(.lpjml_covariate_points(), 2000L)

  testthat::expect_length(values, 3L)
  testthat::expect_gt(values[[1]], 0)
  testthat::expect_gt(values[[2]], values[[1]])
  testthat::expect_equal(values[[3]], 0)
})

testthat::test_that("covariate defaults to total cropland when weighting omitted", {
  tmp <- withr::local_tempdir()
  .write_lpjml_covariate_inputs(tmp)

  covariate <- whep::make_lpjml_covariate(
    input_dir = tmp,
    years = 2000L
  )
  values <- covariate(.lpjml_covariate_points(), 2000L)

  testthat::expect_length(values, 3L)
  testthat::expect_gt(values[[1]], 0)
  testthat::expect_gt(values[[2]], values[[1]])
  testthat::expect_equal(values[[3]], 0)
})

testthat::test_that("crop-pattern covariate combines LUH2 type and crop pattern", {
  tmp <- withr::local_tempdir()
  .write_lpjml_covariate_inputs(tmp)
  cft_mapping <- tibble::tibble(
    item_prod_code = 15L,
    item_prod_name = "Wheat",
    luh2_type = "c3ann"
  )

  covariate <- whep::make_lpjml_covariate(
    input_dir = tmp,
    years = 2000L,
    weighting = "crop_pattern",
    item_prod_code = 15L,
    cft_mapping = cft_mapping
  )
  values <- covariate(.lpjml_covariate_points(), 2000L)

  testthat::expect_length(values, 3L)
  testthat::expect_gt(values[[1]], 0)
  testthat::expect_gt(values[[2]], values[[1]])
  testthat::expect_equal(values[[3]], 0)
  testthat::expect_match(attr(covariate, "label"), "Wheat")
})

testthat::test_that("crop-pattern covariate requires an item code", {
  testthat::expect_error(
    whep::make_lpjml_covariate(weighting = "crop_pattern"),
    "item_prod_code"
  )
})

testthat::test_that("covariate factory can read pinned spatialization inputs", {
  pins <- list(
    "spatialize-gridded-cropland" = tibble::tribble(
      ~lon, ~lat, ~year, ~cropland_ha,
      0.25, 50.25, 2000L,         100,
      0.75, 50.25, 2000L,         200,
      0.25, 50.75, 2000L,          50,
      0.75, 50.75, 2000L,          50
    )
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) pins[[file_alias]],
    .package = "whep"
  )

  covariate <- whep::make_lpjml_covariate(
    years = 2000L,
    weighting = "total_cropland"
  )
  values <- covariate(.lpjml_covariate_points(), 2000L)

  testthat::expect_gt(values[[1]], 0)
  testthat::expect_gt(values[[2]], values[[1]])
})

testthat::test_that("LPJmL covariate checks sf via rlang::check_installed", {
  tmp <- withr::local_tempdir()
  .write_lpjml_covariate_inputs(tmp)
  record <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      record$pkg <- pkg
      cli::cli_abort("Stub guard.", class = "whep_test_stub_guard")
    },
    .package = "rlang"
  )

  testthat::expect_error(
    whep::make_lpjml_covariate(
      input_dir = tmp,
      years = 2000L,
      weighting = "total_cropland"
    ),
    class = "whep_test_stub_guard"
  )
  testthat::expect_equal(record$pkg, "sf")

  record$pkg <- NULL
  testthat::expect_error(
    whep:::.lpjml_eval_covariate(NULL, 2000L, NULL, NULL, 2000L),
    class = "whep_test_stub_guard"
  )
  testthat::expect_equal(record$pkg, "sf")
})

testthat::test_that("density scaling, partition conservation, spherical area, and CRS parity hold", {
  testthat::skip_if_not_installed("sf")
  tmp <- withr::local_tempdir()
  .write_lpjml_covariate_inputs(tmp)
  pts <- .lpjml_covariate_points()

  cov_base <- whep::make_lpjml_covariate(
    input_dir = tmp,
    years = 2000L,
    weighting = "total_cropland"
  )
  vals_base <- cov_base(pts, 2000L)

  # Exact density identity: density * cell_area_ha == cropland_ha.
  cell_ha <- whep:::.lpjml_grid_cell_area_ha(50.25, 0.5, 0.5)
  testthat::expect_equal(vals_base[[1L]] * cell_ha, 100, tolerance = 1e-12)
  testthat::expect_equal(vals_base[[2L]] * cell_ha, 200, tolerance = 1e-12)
  testthat::expect_identical(vals_base[[3L]], 0)
  testthat::expect_identical(attr(cov_base, "label"), "lpjml_total_cropland")

  # Idempotency and CRS invariance (EPSG:3857 -> identical densities).
  testthat::expect_identical(cov_base(pts, 2000L), vals_base)
  pts_3857 <- sf::st_transform(pts, 3857)
  testthat::expect_identical(cov_base(pts_3857, 2000L), vals_base)

  # Positive homogeneity: scaling cropland_ha by k scales densities by k.
  k <- 3.5
  surf <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 100,
    0.75, 50.25, 2000L, 200,
    0.25, 50.75, 2000L, 50,
    0.75, 50.75, 2000L, 50
  )
  cov_k <- whep:::.lpjml_surface_covariate(
    dplyr::mutate(surf, cropland_ha = .data$cropland_ha * k),
    value_col = "cropland_ha"
  )
  testthat::expect_equal(cov_k(pts, 2000L), vals_base * k, tolerance = 1e-12)

  # Partition conservation: two crops whose harvest_fraction sum to 1.0 on
  # every cell of the same luh2_type sum to the exact type_ha density.
  tmp_part <- withr::local_tempdir()
  type_tbl <- tibble::tribble(
    ~lon, ~lat, ~year, ~luh2_type, ~type_ha,
    0.25, 50.25, 2000L, "c3ann", 120,
    0.75, 50.25, 2000L, "c3ann", 240,
    0.25, 50.75, 2000L, "c3ann", 60,
    0.75, 50.75, 2000L, "c3ann", 80
  )
  pat_tbl <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 0.25,
    0.75, 50.25, 15L, 0.60,
    0.25, 50.75, 15L, 0.50,
    0.75, 50.75, 15L, 0.10,
    0.25, 50.25, 44L, 0.75,
    0.75, 50.25, 44L, 0.40,
    0.25, 50.75, 44L, 0.50,
    0.75, 50.75, 44L, 0.90
  )
  nanoparquet::write_parquet(
    dplyr::rename(type_tbl, cropland_ha = "type_ha"),
    file.path(tmp_part, "gridded_cropland.parquet")
  )
  nanoparquet::write_parquet(
    type_tbl,
    file.path(tmp_part, "type_cropland.parquet")
  )
  nanoparquet::write_parquet(
    pat_tbl,
    file.path(tmp_part, "crop_patterns.parquet")
  )
  cft_two <- tibble::tribble(
    ~item_prod_code, ~item_prod_name, ~luh2_type,
    15L, "Wheat", "c3ann",
    44L, "Barley", "c3ann"
  )
  cov_tot <- whep::make_lpjml_covariate(
    input_dir = tmp_part,
    years = 2000L,
    weighting = "total_cropland"
  )
  cov_w <- whep::make_lpjml_covariate(
    input_dir = tmp_part,
    years = 2000L,
    weighting = "crop_pattern",
    item_prod_code = 15L,
    cft_mapping = cft_two
  )
  cov_b <- whep::make_lpjml_covariate(
    input_dir = tmp_part,
    years = 2000L,
    weighting = "crop_pattern",
    item_prod_code = 44L,
    cft_mapping = cft_two
  )
  testthat::expect_equal(
    cov_w(pts, 2000L) + cov_b(pts, 2000L),
    cov_tot(pts, 2000L),
    tolerance = 1e-12
  )

  # Spherical cell area symmetry: area(-lat) == area(+lat), and smaller cells
  # at high latitude yield strictly higher density for equal cropland_ha.
  testthat::expect_equal(
    whep:::.lpjml_grid_cell_area_ha(-50.25, 0.5, 0.5),
    whep:::.lpjml_grid_cell_area_ha(50.25, 0.5, 0.5),
    tolerance = 1e-12
  )
  lat_surf <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 0.25, 2000L, 100,
    0.75, 0.25, 2000L, 100,
    0.25, 60.25, 2000L, 100,
    0.75, 60.25, 2000L, 100
  )
  cov_lat <- whep:::.lpjml_surface_covariate(lat_surf, "cropland_ha")
  lat_pts <- sf::st_as_sf(
    tibble::tibble(lon = c(0.25, 0.25), lat = c(0.25, 60.25)),
    coords = c("lon", "lat"),
    crs = 4326
  )
  lat_dens <- cov_lat(lat_pts, 2000L)
  testthat::expect_gt(lat_dens[[2L]], lat_dens[[1L]])
  testthat::expect_equal(
    lat_dens[[2L]] / lat_dens[[1L]],
    whep:::.lpjml_grid_cell_area_ha(0.25, 0.5, 0.5) /
      whep:::.lpjml_grid_cell_area_ha(60.25, 0.5, 0.5),
    tolerance = 1e-12
  )

  # Duplicate (lon, lat, year) rows in surface accumulate additively; zero and
  # negative rows are dropped and evaluate to 0.
  dup_surf <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 40,
    0.25, 50.25, 2000L, 60,
    0.75, 50.25, 2000L, 0,
    0.25, 50.75, 2000L, -10,
    0.75, 50.75, 2000L, 50
  )
  cov_dup <- whep:::.lpjml_surface_covariate(dup_surf, "cropland_ha")
  dup_vals <- cov_dup(pts, 2000L)
  testthat::expect_equal(dup_vals[[1L]] * cell_ha, 100, tolerance = 1e-12)
  testthat::expect_identical(dup_vals[[2L]], 0)
  testthat::expect_identical(dup_vals[[3L]], 0)
})

testthat::test_that("multi-year nearest lookup, double years, pinned crop_pattern, and dt hold", {
  testthat::skip_if_not_installed("sf")
  pts <- .lpjml_covariate_points()

  # Multi-year nearest-year lookup, extrapolation, unsorted/duplicated years,
  # and double-typed year column.
  multi <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000, 100,
    0.75, 50.25, 2000, 100,
    0.25, 50.75, 2000, 100,
    0.75, 50.75, 2000, 100,
    0.25, 50.25, 2010, 300,
    0.75, 50.25, 2010, 300,
    0.25, 50.75, 2010, 300,
    0.75, 50.75, 2010, 300
  )
  tmp <- withr::local_tempdir()
  nanoparquet::write_parquet(multi, file.path(tmp, "gridded_cropland.parquet"))
  cov_my <- whep::make_lpjml_covariate(
    input_dir = tmp,
    years = c(2010L, 2000L, 2000L),
    weighting = "total_cropland"
  )
  v_2000 <- cov_my(pts, 2000L)
  v_2010 <- cov_my(pts, 2010L)
  testthat::expect_equal(v_2010[[1L]], v_2000[[1L]] * 3, tolerance = 1e-12)
  testthat::expect_identical(cov_my(pts, 1950L), v_2000)
  testthat::expect_identical(cov_my(pts, 2002L), v_2000)
  testthat::expect_identical(cov_my(pts, 2008L), v_2010)
  testthat::expect_identical(cov_my(pts, 2050L), v_2010)

  # years = NULL retains all years from the parquet.
  cov_all <- whep::make_lpjml_covariate(
    input_dir = tmp,
    years = NULL,
    weighting = "total_cropland"
  )
  testthat::expect_identical(cov_all(pts, 2010L), v_2010)

  # Pinned crop_pattern mode with data.table inputs and no item_prod_name
  # falls back to numeric item_prod_code in label and keeps dt unmutated.
  type_dt <- data.table::data.table(
    lon = c(0.25, 0.75, 0.25, 0.75),
    lat = c(50.25, 50.25, 50.75, 50.75),
    year = 2000L,
    luh2_type = "c3ann",
    type_ha = c(100, 100, 50, 50)
  )
  # Omit (0.75, 50.25) from crop_patterns to confirm missing pattern -> 0.
  pat_dt <- data.table::data.table(
    lon = c(0.25, 0.25, 0.75),
    lat = c(50.25, 50.75, 50.75),
    item_prod_code = 15L,
    harvest_fraction = c(0.5, 0.2, 0.2)
  )
  type_snap <- data.table::copy(type_dt)
  pat_snap <- data.table::copy(pat_dt)
  pins <- list(
    "spatialize-type-cropland" = type_dt,
    "spatialize-crop-patterns" = pat_dt
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) pins[[file_alias]],
    .package = "whep"
  )
  cft_no_name <- tibble::tibble(item_prod_code = 15L, luh2_type = "c3ann")
  cov_pin_cp <- whep::make_lpjml_covariate(
    years = 2000L,
    weighting = "crop_pattern",
    item_prod_code = 15L,
    cft_mapping = cft_no_name
  )
  testthat::expect_identical(type_dt, type_snap)
  testthat::expect_identical(pat_dt, pat_snap)
  testthat::expect_identical(
    attr(cov_pin_cp, "label"),
    "lpjml_15_c3ann_crop_pattern"
  )
  vals_cp <- cov_pin_cp(pts, 2000L)
  testthat::expect_gt(vals_cp[[1L]], 0)
  testthat::expect_identical(vals_cp[[2L]], 0)
  testthat::expect_identical(vals_cp[[3L]], 0)
})

testthat::test_that("covariate aborts cleanly on invalid args, missing inputs, and bad grids", {
  testthat::skip_if_not_installed("sf")
  tmp <- withr::local_tempdir()
  .write_lpjml_covariate_inputs(tmp)

  # Invalid weighting type or value.
  testthat::expect_error(
    whep::make_lpjml_covariate(weighting = 123),
    "weighting"
  )
  testthat::expect_error(
    whep::make_lpjml_covariate(weighting = "not_a_mode")
  )

  # Missing parquet file in input_dir.
  empty_dir <- withr::local_tempdir()
  testthat::expect_error(
    whep::make_lpjml_covariate(input_dir = empty_dir, years = 2000L),
    "gridded_cropland.parquet"
  )

  # Pinned read failure wraps underlying error with alias and input_dir hint.
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      cli::cli_abort("simulated pin failure")
    },
    .package = "whep"
  )
  testthat::expect_error(
    whep::make_lpjml_covariate(years = 2000L, weighting = "total_cropland"),
    "spatialize-gridded-cropland"
  )

  # Requested year absent from gridded_cropland.
  testthat::expect_error(
    whep::make_lpjml_covariate(input_dir = tmp, years = 1999L),
    "No rows available"
  )

  # crop_pattern validation: unknown item, duplicate item, NA/blank luh2_type,
  # missing luh2_type in type_cropland, missing item in crop_patterns, and
  # zero spatial overlap.
  cft_dup <- tibble::tribble(
    ~item_prod_code, ~item_prod_name, ~luh2_type,
    15L, "Wheat A", "c3ann",
    15L, "Wheat B", "c3ann"
  )
  testthat::expect_error(
    whep::make_lpjml_covariate(
      input_dir = tmp,
      years = 2000L,
      weighting = "crop_pattern",
      item_prod_code = 999L,
      cft_mapping = cft_dup
    ),
    "found 0"
  )
  testthat::expect_error(
    whep::make_lpjml_covariate(
      input_dir = tmp,
      years = 2000L,
      weighting = "crop_pattern",
      item_prod_code = 15L,
      cft_mapping = cft_dup
    ),
    "found 2"
  )
  for (bad_luh in c(NA_character_, "")) {
    cft_bad <- tibble::tibble(item_prod_code = 15L, luh2_type = bad_luh)
    testthat::expect_error(
      whep::make_lpjml_covariate(
        input_dir = tmp,
        years = 2000L,
        weighting = "crop_pattern",
        item_prod_code = 15L,
        cft_mapping = cft_bad
      ),
      "luh2_type"
    )
  }
  cft_miss_type <- tibble::tibble(item_prod_code = 15L, luh2_type = "c3per")
  testthat::expect_error(
    whep::make_lpjml_covariate(
      input_dir = tmp,
      years = 2000L,
      weighting = "crop_pattern",
      item_prod_code = 15L,
      cft_mapping = cft_miss_type
    ),
    "type_cropland"
  )
  cft_miss_pat <- tibble::tibble(item_prod_code = 27L, luh2_type = "c3ann")
  testthat::expect_error(
    whep::make_lpjml_covariate(
      input_dir = tmp,
      years = 2000L,
      weighting = "crop_pattern",
      item_prod_code = 27L,
      cft_mapping = cft_miss_pat
    ),
    "crop_patterns"
  )

  # Zero overlap between type_cropland and crop_patterns aborts cleanly.
  tmp_noov <- withr::local_tempdir()
  .write_lpjml_covariate_inputs(tmp_noov)
  nanoparquet::write_parquet(
    tibble::tibble(
      lon = 9.25,
      lat = 10.25,
      item_prod_code = 15L,
      harvest_fraction = 0.5
    ),
    file.path(tmp_noov, "crop_patterns.parquet")
  )
  cft_ok <- tibble::tibble(
    item_prod_code = 15L,
    item_prod_name = "Wheat",
    luh2_type = "c3ann"
  )
  testthat::expect_error(
    whep::make_lpjml_covariate(
      input_dir = tmp_noov,
      years = 2000L,
      weighting = "crop_pattern",
      item_prod_code = 15L,
      cft_mapping = cft_ok
    ),
    "No rows available"
  )

  # Surface validation: missing required column, all-zero/negative values, and
  # degenerate single-lon or single-lat grids.
  testthat::expect_error(
    whep:::.lpjml_surface_covariate(
      tibble::tibble(lon = c(0.25, 0.75), lat = c(50.25, 50.75)),
      value_col = "cropland_ha"
    ),
    "missing required"
  )
  testthat::expect_error(
    whep:::.lpjml_surface_covariate(
      tibble::tibble(
        lon = c(0.25, 0.75),
        lat = c(50.25, 50.75),
        year = 2000L,
        cropland_ha = c(0, -5)
      ),
      value_col = "cropland_ha"
    ),
    "No rows available"
  )
  testthat::expect_error(
    whep:::.lpjml_surface_covariate(
      tibble::tibble(
        lon = c(0.25, 0.25),
        lat = c(50.25, 50.75),
        year = 2000L,
        cropland_ha = c(10, 20)
      ),
      value_col = "cropland_ha"
    ),
    "at least two longitude and latitude"
  )
  testthat::expect_error(
    whep:::.lpjml_surface_covariate(
      tibble::tibble(
        lon = c(0.25, 0.75),
        lat = c(50.25, 50.25),
        year = 2000L,
        cropland_ha = c(10, 20)
      ),
      value_col = "cropland_ha"
    ),
    "at least two longitude and latitude"
  )
})

testthat::test_that("NA surface coords never leak to out-of-bounds points", {
  testthat::skip_if_not_installed("sf")
  surf <- tibble::tribble(
    ~lon,     ~lat,    ~year, ~cropland_ha,
    0.25,     50.25,   2000L,          100,
    0.75,     50.25,   2000L,          200,
    0.25,     50.75,   2000L,           50,
    0.75,     50.75,   2000L,           50,
    NA_real_, 50.25,   2000L,          999,
    0.25,     NA_real_, 2000L,         888
  )
  cov <- whep:::.lpjml_surface_covariate(surf, "cropland_ha")
  pts <- sf::st_as_sf(
    tibble::tibble(lon = c(0.25, 9, 0.25), lat = c(50.25, 50.25, 89)),
    coords = c("lon", "lat"),
    crs = 4326
  )
  vals <- cov(pts, 2000L)
  testthat::expect_gt(vals[[1L]], 0)
  testthat::expect_identical(vals[[2L]], 0)
  testthat::expect_identical(vals[[3L]], 0)
})

testthat::test_that("0-row centroids_sf returns numeric(0)", {
  testthat::skip_if_not_installed("sf")
  surf <- tibble::tribble(
    ~lon, ~lat,  ~year, ~cropland_ha,
    0.25, 50.25, 2000L,          100,
    0.75, 50.25, 2000L,          200,
    0.25, 50.75, 2000L,           50,
    0.75, 50.75, 2000L,           50
  )
  cov <- whep:::.lpjml_surface_covariate(surf, "cropland_ha")
  pts <- .lpjml_covariate_points()

  testthat::expect_identical(cov(pts[0L, ], 2000L), numeric(0L))
})

testthat::test_that("invalid scalar year in covariate eval aborts", {
  testthat::skip_if_not_installed("sf")
  surf <- tibble::tribble(
    ~lon, ~lat,  ~year, ~cropland_ha,
    0.25, 50.25, 2000L,          100,
    0.75, 50.25, 2000L,          200,
    0.25, 50.75, 2000L,           50,
    0.75, 50.75, 2000L,           50
  )
  cov <- whep:::.lpjml_surface_covariate(surf, "cropland_ha")
  pts <- .lpjml_covariate_points()

  for (bad_yr in list(
    NA_integer_,
    NA_real_,
    Inf,
    integer(0L),
    c(2000L, 2001L)
  )) {
    testthat::expect_error(
      cov(pts, bad_yr),
      class = "whep_lpjml_covariate_year"
    )
  }
})

testthat::test_that("grid_index handles Inf and extreme coords cleanly", {
  idx <- testthat::expect_no_warning(
    whep:::.lpjml_grid_index(
      c(0.25, 1e20, Inf, -Inf, NA_real_),
      0.25,
      0.75,
      0.5
    )
  )
  testthat::expect_identical(
    idx,
    c(0L, NA_integer_, NA_integer_, NA_integer_, NA_integer_)
  )
})

testthat::test_that("cft_mapping NA item_prod_code row does not break lookup", {
  testthat::skip_if_not_installed("sf")
  tmp <- withr::local_tempdir()
  .write_lpjml_covariate_inputs(tmp)
  pts <- .lpjml_covariate_points()

  cft_clean <- tibble::tibble(
    item_prod_code = 15L,
    item_prod_name = "Wheat",
    luh2_type = "c3ann"
  )
  cft_na <- tibble::tribble(
    ~item_prod_code, ~item_prod_name, ~luh2_type,
    15L,             "Wheat",         "c3ann",
    NA_integer_,     "Unmapped",      "c3ann"
  )
  cov_ref <- whep::make_lpjml_covariate(
    input_dir = tmp,
    years = 2000L,
    weighting = "crop_pattern",
    item_prod_code = 15L,
    cft_mapping = cft_clean
  )
  cov_na <- whep::make_lpjml_covariate(
    input_dir = tmp,
    years = 2000L,
    weighting = "crop_pattern",
    item_prod_code = 15L,
    cft_mapping = cft_na
  )
  testthat::expect_identical(cov_na(pts, 2000L), cov_ref(pts, 2000L))
})

testthat::test_that("duplicate (lon, lat) in crop_patterns aborts cleanly", {
  testthat::skip_if_not_installed("sf")
  tmp_dup <- withr::local_tempdir()
  .write_lpjml_covariate_inputs(tmp_dup)
  dup_pat <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 50.25,             15L,              0.20,
    0.25, 50.25,             15L,              0.30,
    0.75, 50.25,             15L,              0.75,
    0.25, 50.75,             15L,              0.10,
    0.75, 50.75,             15L,              0.10
  )
  nanoparquet::write_parquet(
    dup_pat,
    file.path(tmp_dup, "crop_patterns.parquet")
  )
  cft_clean <- tibble::tibble(
    item_prod_code = 15L,
    item_prod_name = "Wheat",
    luh2_type = "c3ann"
  )
  testthat::expect_error(
    whep::make_lpjml_covariate(
      input_dir = tmp_dup,
      years = 2000L,
      weighting = "crop_pattern",
      item_prod_code = 15L,
      cft_mapping = cft_clean
    ),
    class = "whep_lpjml_covariate_dups"
  )
})

testthat::test_that("Inf or NaN surface values abort cleanly", {
  testthat::skip_if_not_installed("sf")
  for (bad_v in c(Inf, -Inf, NaN)) {
    surf_bad <- tibble::tribble(
      ~lon, ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,        bad_v,
      0.75, 50.25, 2000L,          200,
      0.25, 50.75, 2000L,           50,
      0.75, 50.75, 2000L,           50
    )
    testthat::expect_error(
      whep:::.lpjml_surface_covariate(surf_bad, "cropland_ha"),
      class = "whep_lpjml_covariate_input"
    )
  }
})

testthat::test_that("restricted provenance propagates to covariate", {
  testthat::skip_if_not_installed("sf")
  cft_clean <- tibble::tibble(
    item_prod_code = 15L,
    item_prod_name = "Wheat",
    luh2_type = "c3ann"
  )
  grid_res <- tibble::tribble(
    ~lon, ~lat,  ~year, ~cropland_ha,
    0.25, 50.25, 2000L,          100,
    0.75, 50.25, 2000L,          200,
    0.25, 50.75, 2000L,           50,
    0.75, 50.75, 2000L,           50
  ) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  type_pub <- tibble::tribble(
    ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
    0.25, 50.25, 2000L, "c3ann",         100,
    0.75, 50.25, 2000L, "c3ann",         100,
    0.25, 50.75, 2000L, "c3ann",          50,
    0.75, 50.75, 2000L, "c3ann",          50
  )
  pat_res <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 50.25,             15L,              0.25,
    0.75, 50.25,             15L,              0.75,
    0.25, 50.75,             15L,              0.10,
    0.75, 50.75,             15L,              0.10
  ) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  pins <- list(
    "spatialize-gridded-cropland" = grid_res,
    "spatialize-type-cropland" = type_pub,
    "spatialize-crop-patterns" = pat_res
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) pins[[file_alias]],
    .package = "whep"
  )
  cov_tot_res <- whep::make_lpjml_covariate(
    years = 2000L,
    weighting = "total_cropland"
  )
  cov_cp_res <- whep::make_lpjml_covariate(
    years = 2000L,
    weighting = "crop_pattern",
    item_prod_code = 15L,
    cft_mapping = cft_clean
  )
  testthat::expect_identical(whep::whep_data_access(cov_tot_res), "restricted")
  testthat::expect_identical(whep::whep_data_access(cov_cp_res), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(cov_cp_res),
    class = "whep_restricted_publish"
  )
})
