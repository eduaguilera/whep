# Fixture mimicking hwsd_data.csv's real columns: one map unit per group of
# rows, each row one USDA texture class' share and pH within that unit.
.hwsd_attr_fixture <- function() {
  tibble::tribble(
    ~mu_global, ~t_usda_tex, ~share, ~t_ph_h2o,
    # Unit 1: texture 7 dominates (60%), so its pH (6.5) is picked, not the
    # higher-share-weighted average with texture 9's pH (5.0).
    1L, 7L, 60, 6.5,
    1L, 9L, 40, 5.0,
    # Unit 2: dominant texture's pH is missing -> the unit carries no pH.
    2L, 12L, 80, NA_real_,
    2L, 1L, 20, 8.2,
    # Unit 3: single texture class, single row.
    3L, 3L, 100, 4.9
  )
}

# ---- hwsd_data.csv column contract (whep#596) --------------------------

# hwsd_data.csv is derived locally, so an extract written before a column the
# reader needs existed is an ordinary state. It must be named as such, not
# surface as a dplyr missing-column error deep inside a reader.
.write_hwsd_extract <- function(dir, attr = .hwsd_attr_fixture()) {
  readr::write_csv(attr, file.path(dir, "hwsd_data.csv"))
  dir
}

testthat::test_that(".hwsd_missing_columns reports an absent extract", {
  empty <- withr::local_tempdir()

  testthat::expect_equal(
    whep:::.hwsd_missing_columns(empty, whep:::.hwsd_clay_columns()),
    "hwsd_data.csv"
  )
  testthat::expect_equal(
    whep:::.hwsd_missing_columns("", whep:::.hwsd_clay_columns()),
    "hwsd_data.csv"
  )
})

testthat::test_that(".hwsd_missing_columns reports only absent columns", {
  dir <- .write_hwsd_extract(withr::local_tempdir())

  # The fixture carries the pH reader's columns but no t_clay.
  testthat::expect_equal(
    whep:::.hwsd_missing_columns(dir, whep:::.hwsd_ph_columns()),
    character()
  )
  testthat::expect_equal(
    whep:::.hwsd_missing_columns(dir, whep:::.hwsd_clay_columns()),
    "t_clay"
  )
})

testthat::test_that(".read_hwsd_attributes_local names the missing column", {
  dir <- .write_hwsd_extract(withr::local_tempdir())

  testthat::expect_error(
    whep:::.read_hwsd_attributes_local(
      dir,
      required = whep:::.hwsd_clay_columns()
    ),
    "t_clay"
  )
  # ... and points at the script that writes a complete extract.
  testthat::expect_error(
    whep:::.read_hwsd_attributes_local(dir, required = "t_clay"),
    "export_hwsd_attributes"
  )
})

testthat::test_that(".read_hwsd_attributes_local reads a complete extract", {
  testthat::skip_if_not_installed("pointblank")
  dir <- .write_hwsd_extract(withr::local_tempdir())

  out <- whep:::.read_hwsd_attributes_local(
    dir,
    required = whep:::.hwsd_ph_columns()
  )

  pointblank::expect_col_exists(out, whep:::.hwsd_ph_columns())
  testthat::expect_equal(nrow(out), nrow(.hwsd_attr_fixture()))
})

testthat::test_that("read_soil_hydraulic names a missing texture column", {
  testthat::skip_if_not_installed("terra")
  attr <- .hwsd_attr_fixture() |> dplyr::select(-"t_usda_tex")
  dir <- .write_hwsd_extract(withr::local_tempdir(), attr)

  testthat::expect_error(
    whep::read_soil_hydraulic(hwsd_dir = dir),
    "t_usda_tex"
  )
})

# ---- .derive_dominant_soil() -------------------------------------------

testthat::test_that(".derive_dominant_soil picks dominant texture's pH", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep:::.derive_dominant_soil(.hwsd_attr_fixture())

  pointblank::expect_col_exists(result, c("mu_global", "t_ph_h2o"))
  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_equal(
    result$t_ph_h2o[result$mu_global == 1L],
    6.5
  )
  testthat::expect_equal(
    result$t_ph_h2o[result$mu_global == 3L],
    4.9
  )
})

# A unit whose dominant texture has no pH used to be handed a neutral 7.0,
# which then averaged into its block as if it had been measured (whep#1034).
# It is left out instead, as the hydraulic lookup already leaves out a unit its
# crosswalk cannot reach: the block mean is taken over the pixels that do carry
# a pH, and a cell with none is gap-filled from its neighbours.
testthat::test_that(".derive_dominant_soil leaves out a unit with no pH", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep:::.derive_dominant_soil(.hwsd_attr_fixture())

  testthat::expect_false(2L %in% result$mu_global)
  pointblank::expect_col_vals_not_null(result, "t_ph_h2o")
})

testthat::test_that(".derive_dominant_soil drops rows with NA texture", {
  attr <- tibble::tribble(
    ~mu_global, ~t_usda_tex, ~share, ~t_ph_h2o,
    4L, NA_integer_, 100, 6.0,
    4L, 2L, 50, 5.5
  )
  result <- whep:::.derive_dominant_soil(attr)

  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_equal(result$t_ph_h2o, 5.5)
})

# ---- .derive_dominant_texture() / read_soil_hydraulic() ----------------

testthat::test_that(".derive_dominant_texture picks the largest-share class", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep:::.derive_dominant_texture(.hwsd_attr_fixture())

  pointblank::expect_col_exists(result, c("mu_global", "t_usda_tex"))
  testthat::expect_equal(result$t_usda_tex[result$mu_global == 1L], 7L)
  testthat::expect_equal(result$t_usda_tex[result$mu_global == 2L], 12L)
  testthat::expect_equal(result$t_usda_tex[result$mu_global == 3L], 3L)
})

testthat::test_that("read_soil_hydraulic example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_soil_hydraulic(example = TRUE)

  pointblank::expect_col_exists(
    out,
    c("lon", "lat", "t_field", "t_wilt", "porosity")
  )
  testthat::expect_true(all(out$t_field > out$t_wilt))
  testthat::expect_true(all(out$porosity > out$t_field))
})

testthat::test_that("read_soil_hydraulic maps dominant texture to hydraulics", {
  testthat::skip_if_not_installed("pointblank")
  testthat::skip_if_not_installed("terra")
  dir <- withr::local_tempdir()
  # Map unit 1 is dominantly texture 13 (sand): sand hydraulics are porosity
  # 0.43, field capacity 0.08, wilting point 0.03.
  attr <- tibble::tribble(
    ~mu_global, ~t_usda_tex, ~share, ~t_ph_h2o,
    1L, 13L, 100, 6.5
  )
  readr::write_csv(attr, file.path(dir, "hwsd_data.csv"))

  rast <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = -1,
    xmax = 1,
    ymin = -1,
    ymax = 1,
    resolution = 1 / 6
  )
  terra::values(rast) <- 1L
  terra::writeRaster(
    rast,
    file.path(dir, "hwsd.bil"),
    filetype = "EHdr",
    overwrite = TRUE
  )

  result <- whep::read_soil_hydraulic(hwsd_dir = dir)

  pointblank::expect_col_exists(
    result,
    c("lon", "lat", "t_field", "t_wilt", "porosity")
  )
  testthat::expect_true(all(abs(result$porosity - 0.43) < 1e-9))
  testthat::expect_true(all(abs(result$t_field - 0.08) < 1e-9))
  testthat::expect_true(all(abs(result$t_wilt - 0.03) < 1e-9))
  testthat::expect_true(all(
    result$t_field > result$t_wilt & result$porosity > result$t_field
  ))
})

# ---- .gapfill_soil() ---------------------------------------------------

testthat::test_that(".gapfill_soil fills a missing cell from a neighbour", {
  testthat::skip_if_not_installed("pointblank")
  soil_grid <- tibble::tribble(
    ~lon, ~lat, ~soil_ph,
    -0.25, -0.25, 6.0
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat,
    -0.25, -0.25,
    0.25, -0.25
  )
  result <- whep:::.gapfill_soil(soil_grid, country_grid)

  pointblank::expect_col_exists(result, c("lon", "lat", "soil_ph"))
  testthat::expect_equal(nrow(result), 2L)
  filled <- result[result$lon == 0.25 & result$lat == -0.25, ]
  testthat::expect_equal(filled$soil_ph, 6.0)
})

testthat::test_that(".gapfill_soil skips cells already present", {
  soil_grid <- tibble::tribble(
    ~lon, ~lat, ~soil_ph,
    -0.25, -0.25, 6.0
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat,
    -0.25, -0.25
  )
  result <- whep:::.gapfill_soil(soil_grid, country_grid)

  testthat::expect_equal(nrow(result), 1L)
})

testthat::test_that(".gapfill_soil fills a border coordinate only once", {
  soil_grid <- tibble::tribble(
    ~lon, ~lat, ~soil_ph,
    -0.25, -0.25, 6.0
  )
  # The missing coordinate occurs twice because two polities overlap it.
  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code,
    -0.25, -0.25, 1L,
    0.25, -0.25, 1L,
    0.25, -0.25, 2L
  )

  result <- whep:::.gapfill_soil(soil_grid, country_grid)

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_equal(
    sum(result$lon == 0.25 & result$lat == -0.25),
    1L
  )
})

testthat::test_that(".gapfill_soil uses the caller's fallback, not pH 7.0", {
  soil_grid <- tibble::tribble(
    ~lon, ~lat, ~soil_ph,
    -0.25, -0.25, 0.29
  )
  # A cell with no neighbour within the search window must take the caller's
  # domain-neutral fallback (here the loam field capacity, 0.29), never the
  # pH-domain 7.0.
  country_grid <- tibble::tribble(
    ~lon, ~lat,
    -0.25, -0.25,
    89.75, 89.75
  )
  result <- whep:::.gapfill_soil(
    soil_grid,
    country_grid,
    max_search = 1L,
    fallback = 0.29,
    label = "soil hydraulic"
  )
  far <- result[result$lon == 89.75, ]
  testthat::expect_equal(far$soil_ph, 0.29)
})

testthat::test_that(".gapfill_soil_hydraulic falls back to loam, not pH 7.0", {
  # An isolated target cell far from any aggregated hydraulic data must fall
  # back per-property to the central-texture (loam) reference values, never the
  # pH reader's 7.0 (impossible for a volumetric fraction in (0, 1)).
  loam <- whep::soil_hydraulic_by_texture |>
    dplyr::filter(usda_texture_class == "loam")
  grid <- tibble::tribble(
    ~lon, ~lat, ~t_field, ~t_wilt, ~porosity,
    -0.25, -0.25, 0.21, 0.09, 0.40
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat,
    -0.25, -0.25,
    89.75, 89.75
  )
  result <- whep:::.gapfill_soil_hydraulic(grid, country_grid)
  far <- result[result$lon == 89.75, ]
  testthat::expect_equal(far$t_field, loam$field_capacity)
  testthat::expect_equal(far$t_wilt, loam$wilting_point)
  testthat::expect_equal(far$porosity, loam$porosity)
  # Never the impossible pH-domain fallback.
  testthat::expect_true(all(
    far$t_field < 1 & far$t_wilt < 1 & far$porosity < 1
  ))
})

# ---- read_soil_ph() -----------------------------------------------------

testthat::test_that("read_soil_ph example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_soil_ph(example = TRUE)

  pointblank::expect_col_exists(out, c("lon", "lat", "soil_ph"))
  pointblank::expect_col_vals_between(out, "soil_ph", 0, 14)
})

testthat::test_that("read_soil_ph aggregates HWSD raster + attributes", {
  testthat::skip_if_not_installed("pointblank")
  testthat::skip_if_not_installed("terra")
  dir <- withr::local_tempdir()
  readr::write_csv(.hwsd_attr_fixture(), file.path(dir, "hwsd_data.csv"))

  rast <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = -1,
    xmax = 1,
    ymin = -1,
    ymax = 1,
    resolution = 1 / 6
  )
  terra::values(rast) <- 1L
  terra::writeRaster(
    rast,
    file.path(dir, "hwsd.bil"),
    filetype = "EHdr",
    overwrite = TRUE
  )

  result <- whep::read_soil_ph(hwsd_dir = dir)

  pointblank::expect_col_exists(result, c("lon", "lat", "soil_ph"))
  testthat::expect_true(all(result$soil_ph == 6.5))
})

# A 2 x 2 degree HWSD fixture at 1/6 degree, one map-unit id per pixel, laid
# out by `values` (row-major, 12 x 12).
.write_hwsd_raster <- function(dir, values) {
  rast <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = -1,
    xmax = 1,
    ymin = -1,
    ymax = 1,
    resolution = 1 / 6
  )
  terra::values(rast) <- values
  terra::writeRaster(
    rast,
    file.path(dir, "hwsd.bil"),
    filetype = "EHdr",
    overwrite = TRUE
  )
  dir
}

testthat::test_that("a unit with no pH does not pull its block towards 7", {
  testthat::skip_if_not_installed("terra")
  dir <- .write_hwsd_extract(withr::local_tempdir())
  # Every 0.5-degree block mixes unit 1 (pH 6.5) with unit 2 (no pH).
  .write_hwsd_raster(dir, rep(c(1L, 2L), 72))

  result <- whep::read_soil_ph(hwsd_dir = dir)

  testthat::expect_equal(nrow(result), 16L)
  testthat::expect_true(all(result$soil_ph == 6.5))
})

testthat::test_that("a block with no pH at all is gap-filled, not set to 7", {
  testthat::skip_if_not_installed("terra")
  dir <- .write_hwsd_extract(withr::local_tempdir())
  # Western half unit 1 (pH 6.5), eastern half unit 2 (no pH).
  .write_hwsd_raster(dir, rep(rep(c(1L, 2L), each = 6), 12))
  cells <- tidyr::expand_grid(
    lon = c(-0.75, -0.25, 0.25, 0.75),
    lat = c(-0.75, -0.25, 0.25, 0.75)
  )

  result <- whep::read_soil_ph(hwsd_dir = dir, data = list(cell_polity = cells))

  testthat::expect_equal(nrow(result), 16L)
  testthat::expect_true(all(result$soil_ph == 6.5))
})

testthat::test_that(".hwsd_target_extent pads the target grid's bounding box", {
  testthat::skip_if_not_installed("terra")
  rast <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = -3,
    xmax = 3,
    ymin = -3,
    ymax = 3,
    resolution = 0.5
  )
  target <- tibble::tibble(lon = c(-0.25, 0.25), lat = c(-0.25, 0.25))

  ext <- whep:::.hwsd_target_extent(rast, target, target_res = 0.5)

  testthat::expect_equal(unname(ext$xmin), -0.5)
  testthat::expect_equal(unname(ext$xmax), 0.5)
  testthat::expect_equal(unname(ext$ymin), -0.5)
  testthat::expect_equal(unname(ext$ymax), 0.5)
})

testthat::test_that(".hwsd_target_extent falls back to the whole raster", {
  testthat::skip_if_not_installed("terra")
  rast <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = -3,
    xmax = 3,
    ymin = -3,
    ymax = 3,
    resolution = 0.5
  )

  ext <- whep:::.hwsd_target_extent(rast, NULL, target_res = 0.5)

  testthat::expect_equal(as.vector(ext), as.vector(terra::ext(rast)))
})

# Banding is only safe because each band is a whole number of target rows: an
# aggregated cell's source pixels then lie inside exactly one band, so no
# aggregated value can straddle a boundary. Tile the extent exactly, with no
# gap and no overlap, or the result changes.
testthat::test_that(".hwsd_band_extents tiles the extent in whole target rows", {
  testthat::skip_if_not_installed("terra")
  res <- 0.5
  extent <- terra::ext(-10, 10, -25, 25)

  bands <- whep:::.hwsd_band_extents(extent, target_res = res)
  tops <- vapply(bands, function(b) b$ymax, numeric(1))
  bottoms <- vapply(bands, function(b) b$ymin, numeric(1))

  # every band spans a whole number of target rows
  rows <- (tops - bottoms) / res
  testthat::expect_equal(rows, round(rows))
  # contiguous, no gaps or overlaps, covering the extent exactly
  testthat::expect_equal(max(tops), unname(extent$ymax))
  testthat::expect_equal(min(bottoms), unname(extent$ymin))
  testthat::expect_equal(bottoms[-length(bottoms)], tops[-1])
  # longitude is never split
  testthat::expect_true(all(
    vapply(bands, function(b) b$xmin, numeric(1)) == extent$xmin
  ))
  testthat::expect_true(all(
    vapply(bands, function(b) b$xmax, numeric(1)) == extent$xmax
  ))
})

testthat::test_that(".hwsd_band_extents handles an extent shorter than one band", {
  testthat::skip_if_not_installed("terra")
  extent <- terra::ext(-10, 10, 0, 1)

  bands <- whep:::.hwsd_band_extents(extent, target_res = 0.5)

  testthat::expect_length(bands, 1L)
  testthat::expect_equal(unname(bands[[1]]$ymin), 0)
  testthat::expect_equal(unname(bands[[1]]$ymax), 1)
})

# A full collection costs the same whatever the band's size, so it is spent
# only where the band's rasters are big enough to be worth returning -- and
# never skipped on a band of the real archive.
testthat::test_that(".hwsd_release_band collects only a large band", {
  calls <- 0L
  count <- function() calls <<- calls + 1L
  threshold <- whep:::.hwsd_release_min_cells()

  testthat::expect_null(whep:::.hwsd_release_band(144, collect = count))
  testthat::expect_equal(calls, 0L)
  whep:::.hwsd_release_band(threshold, collect = count)
  testthat::expect_equal(calls, 1L)

  # One band of the global 30-arc-second raster at 0.5 degrees: 32 target
  # rows of 60 native rows each, by 43,200 native columns.
  real_band <- 32 * 60 * 43200
  testthat::expect_gte(real_band, threshold)
})

# ---- .hwsd_agg_factor() (whep#1043) -------------------------------------

# The two resolutions that decide the aggregation, as doubles rather than as
# expressions, because the expressions are exactly what hides the defect: every
# exact-ratio form of one sixth (1/6, 360/2160, 180/1080) is the same double
# 0.16666666666666666, and 0.5 over that is exactly 3. The perturbed values
# below are what `terra::res()` actually returns after an EHdr header round
# trip, which is where the residue enters.
testthat::test_that(".hwsd_agg_factor rounds a header round trip's residue", {
  # 0.5 / 0.16666666666666699 = 2.99999999999999423: as.integer() takes 2.
  testthat::expect_identical(
    whep:::.hwsd_agg_factor(0.5, 0.16666666666666699),
    3L
  )
  # HWSD's own header, which rounds the other way. Pinned so the fix is shown
  # not to move the factor the real archive aggregates at.
  testthat::expect_identical(
    whep:::.hwsd_agg_factor(0.5, 0.00833333333333332975),
    60L
  )
  testthat::expect_identical(whep:::.hwsd_agg_factor(0.5, 1 / 6), 3L)
})

testthat::test_that(".hwsd_agg_factor refuses a non-whole multiple", {
  # 0.5 / 0.3 is 1.667 -- a real mismatch, not a residue, and rounding it to 2
  # would aggregate over blocks that are not the target cell.
  testthat::expect_error(
    whep:::.hwsd_agg_factor(0.5, 0.3),
    "whole multiple"
  )
  # A source coarser than the target cannot be aggregated at all.
  testthat::expect_error(
    whep:::.hwsd_agg_factor(0.5, 2),
    "whole multiple"
  )
})

# The residue is reported, not divided by: a reader has to be able to see how
# far off the ratio was and judge whether it is a rounding artefact or a real
# resolution mismatch.
testthat::test_that(".hwsd_agg_factor reports the residue it refused", {
  testthat::expect_error(
    whep:::.hwsd_agg_factor(0.5, 0.3),
    "residue"
  )
})

# THE FIXTURE MUST BE WRITTEN TO DISK AND READ BACK. A SpatRaster held in
# memory has resolution 0.16666666666666666 exactly, 0.5 over which is exactly
# 3, so this test passes on the buggy code if the raster never round trips
# through an EHdr header. It is the 15-significant-digit header that perturbs
# the resolution to 0.16666666666666699 and pushes the quotient below 3.
testthat::test_that("read_soil_ph aggregates at the target support", {
  testthat::skip_if_not_installed("terra")
  dir <- withr::local_tempdir()
  readr::write_csv(.hwsd_attr_fixture(), file.path(dir, "hwsd_data.csv"))

  rast <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = -1,
    xmax = 1,
    ymin = -1,
    ymax = 1,
    resolution = 1 / 6
  )
  terra::values(rast) <- 1L
  terra::writeRaster(
    rast,
    file.path(dir, "hwsd.bil"),
    filetype = "EHdr",
    overwrite = TRUE
  )

  result <- whep::read_soil_ph(hwsd_dir = dir)

  # 12 source cells over 2 degrees aggregated 3x3 give a 4x4 half-degree grid.
  # Truncating the factor to 2 gives a complete, plausible 6x6 grid at a third
  # of a degree instead -- the same columns, the same value range, no warning.
  testthat::expect_equal(nrow(result), 16L)
  testthat::expect_equal(sort(unique(result$lon)), c(-0.75, -0.25, 0.25, 0.75))
  testthat::expect_equal(sort(unique(result$lat)), c(-0.75, -0.25, 0.25, 0.75))
})

testthat::test_that("read_soil_ph reads real local HWSD data (smoke)", {
  testthat::skip_if_not_installed("pointblank")
  testthat::skip_if_not_installed("terra")
  .skip_unless_hwsd_columns(whep:::.hwsd_ph_columns())

  # Crop to a small Iberian target grid: classifying the full-resolution
  # global HWSD raster whole exhausts memory and crashes the R session.
  target <- tidyr::expand_grid(
    lon = seq(-9.75, 3.75, by = 0.5),
    lat = seq(36.25, 43.75, by = 0.5)
  )

  result <- whep::read_soil_ph(data = list(cell_polity = target))

  pointblank::expect_col_exists(result, c("lon", "lat", "soil_ph"))
  testthat::expect_gt(nrow(result), 0L)
  testthat::expect_true(all(result$soil_ph >= 3.5 & result$soil_ph <= 10))
})

# ---- observed topsoil carbon benchmark ---------------------------------

# Fixture mimicking the carbon columns of hwsd_data.csv. Unit 1 exercises
# share weighting and the measured/reference bulk-density switch; unit 2 is
# an organic soil, where the two densities diverge most; unit 3 has a
# component with no carbon at all.
.hwsd_soc_fixture <- function() {
  tibble::tribble(
    ~mu_global,
    ~share,
    ~t_oc,
    ~t_bulk_density,
    ~t_ref_bulk_density,
    ~t_gravel,
    ~topsoil_depth_cm,
    1L, 75, 1.0, 1.30, 1.40, 10, 30,
    1L, 25, 2.0, 1.20, 1.40, 0, 30,
    2L, 100, 30.0, 0.25, 1.30, 0, 30,
    3L, 50, 1.5, 1.50, 1.50, 0, 30,
    3L, 50, NA, 1.50, 1.50, 0, 30
  )
}

testthat::test_that(".hwsd_soc_columns tracks the bulk-density method", {
  testthat::expect_true(
    "t_bulk_density" %in% whep:::.hwsd_soc_columns("measured")
  )
  # "reference" never reads t_bulk_density, so requiring it would refuse an
  # extract that is perfectly adequate for that method.
  testthat::expect_false(
    "t_bulk_density" %in% whep:::.hwsd_soc_columns("reference")
  )
  testthat::expect_true(
    all(
      c("mu_global", "share", "t_oc", "t_gravel") %in%
        whep:::.hwsd_soc_columns("reference")
    )
  )
})

testthat::test_that(".derive_map_unit_soc computes the documented stock", {
  soc <- whep:::.derive_map_unit_soc(.hwsd_soc_fixture(), "measured")

  # t_oc * bulk * 30 * (1 - gravel), share-weighted within the map unit. The
  # fixture holds two components: three quarters at 1.0 percent carbon, bulk
  # 1.30 and a tenth gravel, one quarter at 2.0 percent, bulk 1.20 and no
  # gravel.
  expected <- 0.75 * (1.0 * 1.30 * 30 * 0.9) + 0.25 * (2.0 * 1.20 * 30)
  testthat::expect_equal(
    soc$soc_obs_mgc_ha[soc$mu_global == 1L],
    expected
  )
})

testthat::test_that("the bulk-density method changes an organic soil most", {
  measured <- whep:::.derive_map_unit_soc(.hwsd_soc_fixture(), "measured")
  reference <- whep:::.derive_map_unit_soc(.hwsd_soc_fixture(), "reference")
  peat <- \(x) x$soc_obs_mgc_ha[x$mu_global == 2L]

  testthat::expect_equal(peat(measured), 30 * 0.25 * 30)
  testthat::expect_equal(peat(reference), 30 * 1.30 * 30)
  # This ratio is the whole reason "measured" is the default: a texture-
  # derived density knows nothing about organic matter.
  testthat::expect_gt(peat(reference) / peat(measured), 5)
})

testthat::test_that(".derive_map_unit_soc drops components with no carbon", {
  soc <- whep:::.derive_map_unit_soc(.hwsd_soc_fixture(), "measured")

  # Unit 3's second component reports no t_oc. It must not be counted as a
  # zero-carbon soil, which would halve the unit's stock.
  testthat::expect_equal(
    soc$soc_obs_mgc_ha[soc$mu_global == 3L],
    1.5 * 1.50 * 30
  )
})

testthat::test_that(".derive_map_unit_soc falls back on reference density", {
  attr <- .hwsd_soc_fixture()
  attr$t_bulk_density[attr$mu_global == 2L] <- NA_real_

  soc <- whep:::.derive_map_unit_soc(attr, "measured")
  testthat::expect_equal(
    soc$soc_obs_mgc_ha[soc$mu_global == 2L],
    30 * 1.30 * 30
  )
})

testthat::test_that("missing gravel is treated as stone-free, not dropped", {
  attr <- .hwsd_soc_fixture()
  attr$t_gravel <- NA_real_

  soc <- whep:::.derive_map_unit_soc(attr, "measured")
  testthat::expect_equal(
    soc$soc_obs_mgc_ha[soc$mu_global == 3L],
    1.5 * 1.50 * 30
  )
})

testthat::test_that("read_hwsd_topsoil_soc names a stale extract", {
  # The pH-era fixture carries none of the carbon columns.
  dir <- .write_hwsd_extract(withr::local_tempdir())

  testthat::expect_error(
    whep:::.read_hwsd_attributes_local(
      dir,
      required = whep:::.hwsd_soc_columns("measured")
    ),
    "t_oc"
  )
})

testthat::test_that("read_hwsd_topsoil_soc rejects an unknown method", {
  testthat::expect_error(
    whep::read_hwsd_topsoil_soc(bulk_density = "guessed"),
    class = "rlang_error"
  )
})

testthat::test_that("read_hwsd_topsoil_soc example is self-contained", {
  out <- whep::read_hwsd_topsoil_soc(example = TRUE)

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(
    out,
    columns = c("lon", "lat", "soc_obs_mgc_ha", "method_soc_obs")
  )
  pointblank::expect_col_vals_not_null(out, columns = "soc_obs_mgc_ha")
  # A topsoil carbon stock is a positive density; the fixture must stay a
  # plausible mineral soil so it reads as a real value, not a placeholder.
  pointblank::expect_col_vals_between(
    out,
    columns = "soc_obs_mgc_ha",
    left = 1,
    right = 600
  )
})

# ---- the topsoil depth comes from the artifact, not from a constant ----

testthat::test_that("the SOC reader requires the depth stamp", {
  # Two scripts write hwsd_data.csv: download_hwsd.R from HWSD2 (D1 =
  # 0-20 cm) and export_hwsd_attributes.R from HWSD v1.2 (0-30 cm). Nothing
  # else distinguishes them, so a reader that multiplies by a hardcoded 30
  # would overstate an HWSD2 extract by half (whep#851).
  testthat::expect_true(
    "topsoil_depth_cm" %in% whep:::.hwsd_soc_columns("measured")
  )
  testthat::expect_true(
    "topsoil_depth_cm" %in% whep:::.hwsd_soc_columns("reference")
  )
})

testthat::test_that("the stock scales with the stamped depth", {
  base <- tibble::tribble(
    ~mu_global, ~share, ~t_oc, ~t_bulk_density, ~t_ref_bulk_density,
    ~t_gravel, ~topsoil_depth_cm,
    1L, 100, 1.5, 1.4, 1.4, 0, 30
  )
  shallow <- dplyr::mutate(base, topsoil_depth_cm = 20)

  deep_soc <- whep:::.derive_map_unit_soc(base, "measured")$soc_obs_mgc_ha
  shallow_soc <- whep:::.derive_map_unit_soc(
    shallow,
    "measured"
  )$soc_obs_mgc_ha

  testthat::expect_equal(deep_soc, 1.5 * 1.4 * 30)
  testthat::expect_equal(shallow_soc, 1.5 * 1.4 * 20)
  # Exactly two thirds - the depth is genuinely load-bearing, not decorative.
  testthat::expect_equal(shallow_soc / deep_soc, 2 / 3)
})

testthat::test_that("an extract with no depth stamp is named, not guessed", {
  dir <- withr::local_tempdir()
  attr <- tibble::tribble(
    ~mu_global, ~share, ~t_oc, ~t_bulk_density, ~t_ref_bulk_density, ~t_gravel,
    1L, 100, 1.5, 1.4, 1.4, 0
  )
  readr::write_csv(attr, file.path(dir, "hwsd_data.csv"))

  testthat::expect_error(
    whep:::.read_hwsd_attributes_local(
      dir,
      required = whep:::.hwsd_soc_columns("measured")
    ),
    "topsoil_depth_cm"
  )
})

# -- Derived HWSD grid cache ---------------------------------------------------

# The derived grids are a pure function of the archive and the target grid, but
# were recomputed from an ~11 GB raster on every build: `.socd_soil_hydraulic()`
# alone measured over 35 minutes. Caching is only safe if the key covers
# everything the answer depends on, so that is what these pin.

# A REAL pair of files, because the key fingerprints them by size and mtime.
# The previous version of this helper defaulted to a non-existent `tempfile()`,
# so its "separates every input" test compared two paths that BOTH failed to
# stat and hashed identically -- it would have passed no matter what the key
# contained.
.fake_hwsd <- function(bil_bytes = 10L, hdr_text = "NROWS 4") {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  bil <- file.path(dir, "hwsd.bil")
  writeBin(as.raw(seq_len(bil_bytes)), bil)
  writeLines(hdr_text, file.path(dir, "hwsd.hdr"))
  bil
}

.cache_key_args <- function(...) {
  defaults <- list(
    hwsd_path = .fake_hwsd(),
    target_res = 0.5,
    cols = c(t_field = "t_field"),
    target_grid = tibble::tibble(lon = c(0.25, 0.75), lat = c(1.25, 1.75)),
    mu_soils = tibble::tibble(mu_global = 1:2, t_field = c(0.3, 0.4))
  )
  do.call(whep:::.hwsd_cache_key, utils::modifyList(defaults, list(...)))
}

testthat::test_that(".hwsd_cache_key separates every input it depends on", {
  path <- .fake_hwsd()
  base <- .cache_key_args(hwsd_path = path)

  testthat::expect_equal(.cache_key_args(hwsd_path = path), base)
  testthat::expect_false(
    .cache_key_args(hwsd_path = path, target_res = 0.25) == base
  )
  testthat::expect_false(
    .cache_key_args(hwsd_path = path, cols = c(t_wilt = "t_wilt")) == base
  )
  testthat::expect_false(
    .cache_key_args(
      hwsd_path = path,
      target_grid = tibble::tibble(lon = 9.25, lat = 9.75)
    ) ==
      base
  )
  # mu_soils carries the DERIVED attribute values, so a change in how they are
  # derived must invalidate every grid built from them.
  testthat::expect_false(
    .cache_key_args(
      hwsd_path = path,
      mu_soils = tibble::tibble(mu_global = 1:2, t_field = c(0.3, 0.9))
    ) ==
      base
  )
})

testthat::test_that(".hwsd_cache_key separates two different archives", {
  # The dependency that matters most, and the one the old test could not see.
  a <- .fake_hwsd(bil_bytes = 10L)
  b <- .fake_hwsd(bil_bytes = 11L)

  testthat::expect_false(
    .cache_key_args(hwsd_path = a) == .cache_key_args(hwsd_path = b)
  )
})

testthat::test_that(".hwsd_cache_key covers the .hdr sidecar", {
  # terra reads the grid geometry -- rows, columns, corners, byte order --
  # from the header. A corrected header with an untouched .bil changes every
  # aggregated cell, so it has to be part of the fingerprint.
  path <- .fake_hwsd(hdr_text = "NROWS 4")
  before <- .cache_key_args(hwsd_path = path)
  writeLines("NROWS 8", sub("bil$", "hdr", path))

  testthat::expect_false(.cache_key_args(hwsd_path = path) == before)
})

testthat::test_that(".hwsd_cache_key refuses an unstattable archive", {
  # file.info() returns NA size and mtime for a path it cannot stat, and those
  # hash happily -- so every such directory would share one key and be served
  # each other's grids.
  testthat::expect_error(
    .cache_key_args(hwsd_path = file.path(tempfile(), "hwsd.bil")),
    "Cannot fingerprint"
  )
})

testthat::test_that(".hwsd_cache_key changes with the algorithm version", {
  # An algorithm change leaves every user's archive untouched, so without this
  # they would keep being served grids computed by the old code.
  path <- .fake_hwsd()
  before <- .cache_key_args(hwsd_path = path)
  testthat::local_mocked_bindings(
    .hwsd_cache_algo_version = function() "different",
    .package = "whep"
  )

  testthat::expect_false(.cache_key_args(hwsd_path = path) == before)
})

testthat::test_that(".hwsd_cache_write and read round-trip a grid", {
  dir <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    .hwsd_cache_dir = function() dir,
    .package = "whep"
  )
  grid <- tibble::tibble(lon = c(0.25, 0.75), lat = 1.25, t_field = c(0.3, 0.4))

  testthat::expect_null(whep:::.hwsd_cache_read("nothing-here"))
  whep:::.hwsd_cache_write("abc", grid)

  testthat::expect_equal(whep:::.hwsd_cache_read("abc"), grid)
})

testthat::test_that(".hwsd_cache_read treats a corrupt entry as a miss", {
  dir <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    .hwsd_cache_dir = function() dir,
    .package = "whep"
  )
  writeLines("not a parquet", file.path(dir, "abc.parquet"))

  # The grid is always recomputable, so a damaged cache must never fail a
  # build -- it must simply miss.
  testthat::expect_null(whep:::.hwsd_cache_read("abc"))
})

testthat::test_that(".hwsd_cache_write warns rather than aborting", {
  testthat::local_mocked_bindings(
    .hwsd_cache_dir = function() file.path(tempfile(), "no", "such", "tree"),
    .package = "whep"
  )
  testthat::local_mocked_bindings(
    write_parquet = function(...) stop("disk full"),
    .package = "nanoparquet"
  )
  grid <- tibble::tibble(lon = 0.25, lat = 1.25, t_field = 0.3)

  testthat::expect_warning(
    whep:::.hwsd_cache_write("abc", grid),
    "Could not cache"
  )
})

testthat::test_that(".hwsd_cache_dir honours the test override", {
  withr::local_envvar(WHEP_HWSD_CACHE_DIR = "")
  testthat::expect_match(whep:::.hwsd_cache_dir(), "hwsd$")

  withr::local_envvar(WHEP_HWSD_CACHE_DIR = "some/where")
  testthat::expect_equal(whep:::.hwsd_cache_dir(), "some/where")
})

testthat::test_that(".hwsd_cache_read treats a zero-row entry as a miss", {
  dir <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    .hwsd_cache_dir = function() dir,
    .package = "whep"
  )
  empty <- tibble::tibble(
    lon = numeric(0),
    lat = numeric(0),
    t_field = numeric(0)
  )
  nanoparquet::write_parquet(empty, file.path(dir, "abc.parquet"))

  # An empty grid is indistinguishable downstream from soil that happens to be
  # constant everywhere: `.gapfill_soil()` fills a cell with no neighbour from
  # a constant, so zero cells becomes plausible loam covering the world.
  testthat::expect_null(whep:::.hwsd_cache_read("abc"))
})

# ---- texture class counts ------------------------------------------------

# The published artifact carries per-class PIXEL COUNTS, not the hydraulic
# values, because the values are counts multiplied by
# `whep::soil_hydraulic_by_texture` -- a package coefficient table that must
# stay revisable in code rather than frozen inside a data artifact. These pin
# that the two routes agree, so that choice costs nothing.

.two_texture_hwsd <- function(dir) {
  # Two map units with DIFFERENT dominant textures, so a cell mixing them has
  # a mean that no single class produces -- which a counts grid must still
  # reproduce exactly. 13 = sand, 1 = clay.
  attr <- tibble::tribble(
    ~mu_global, ~t_usda_tex, ~share, ~t_ph_h2o,
    1L, 13L, 100, 6.5,
    2L, 1L, 100, 6.5
  )
  readr::write_csv(attr, file.path(dir, "hwsd_data.csv"))
  rast <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = -1,
    xmax = 1,
    ymin = -1,
    ymax = 1,
    resolution = 1 / 6
  )
  # A deterministic mix of the two units within every aggregated cell.
  terra::values(rast) <- rep(c(1L, 2L), length.out = terra::ncell(rast))
  terra::writeRaster(
    rast,
    file.path(dir, "hwsd.bil"),
    filetype = "EHdr",
    overwrite = TRUE
  )
  dir
}

testthat::test_that("class counts reproduce the hydraulic means exactly", {
  testthat::skip_if_not_installed("terra")
  dir <- .two_texture_hwsd(withr::local_tempdir())
  attr_tbl <- whep:::.read_hwsd_attributes_local(
    dir,
    required = whep:::.hwsd_texture_columns()
  )

  by_value <- whep:::.aggregate_hwsd_hydraulic(
    dir,
    whep:::.derive_map_unit_hydraulic(attr_tbl),
    target_grid = NULL
  )

  mu_class <- attr_tbl |>
    whep:::.derive_dominant_texture() |>
    dplyr::inner_join(whep::hwsd_texture_usda, by = "t_usda_tex") |>
    dplyr::select("mu_global", "usda_texture_class") |>
    dplyr::distinct()
  by_counts <- whep:::.aggregate_hwsd_classes(dir, mu_class) |>
    whep:::.hydraulic_from_class_counts()

  joined <- dplyr::inner_join(
    by_value,
    by_counts,
    by = c("lon", "lat"),
    suffix = c("_v", "_c")
  )
  testthat::expect_equal(nrow(joined), nrow(by_value))
  for (col in c("t_field", "t_wilt", "porosity")) {
    testthat::expect_equal(
      joined[[paste0(col, "_v")]],
      joined[[paste0(col, "_c")]]
    )
  }
  # The mixture is real, not a single class dressed up as one.
  testthat::expect_gt(
    max(joined$t_field_v) - min(whep::soil_hydraulic_by_texture$field_capacity),
    0
  )
})

testthat::test_that("class counts are pure HWSD, free of the coefficients", {
  testthat::skip_if_not_installed("terra")
  dir <- .two_texture_hwsd(withr::local_tempdir())
  mu_class <- whep:::.read_hwsd_attributes_local(
    dir,
    required = whep:::.hwsd_texture_columns()
  ) |>
    whep:::.derive_dominant_texture() |>
    dplyr::inner_join(whep::hwsd_texture_usda, by = "t_usda_tex") |>
    dplyr::select("mu_global", "usda_texture_class") |>
    dplyr::distinct()

  counts <- whep:::.aggregate_hwsd_classes(dir, mu_class)

  # Every class gets a column, in a fixed order, so a grid means the same
  # thing wherever it was produced.
  testthat::expect_setequal(
    setdiff(names(counts), c("lon", "lat")),
    paste0("n_", whep:::.hwsd_texture_classes())
  )
  # Counts are pixel tallies: integral, non-negative, and summing to the
  # pixels per aggregated cell (a 12x12 raster at 1/6 degree into 0.5-degree
  # cells is 9 pixels each).
  m <- as.matrix(counts[, paste0("n_", whep:::.hwsd_texture_classes())])
  m[is.na(m)] <- 0
  testthat::expect_true(all(m >= 0))
  # A 12x12 raster at 1/6 degree aggregates 3x3 native pixels into each
  # 0.5-degree cell, so 9. It was 4 until `.hwsd_agg_factor()` stopped
  # truncating. The fixture is written to disk and read back deliberately: in
  # memory `0.5 / (1/6)` is exactly 3 and nothing truncates, but the EHdr
  # header stores the decimal `0.166666666666667`, and reading THAT back gives
  # `0.5 / res` = 2.99999999999999422, which `as.integer()` floored to 2.
  # Asserting against an in-memory raster would pass on the buggy code.
  testthat::expect_equal(unique(rowSums(m)), 9)
})

testthat::test_that("a revised coefficient table moves the reconstruction", {
  # This is the whole reason counts are pinned rather than values: a later
  # revision of soil_hydraulic_by_texture must reach users who read the pin,
  # not only those who derive locally.
  counts <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in whep:::.hwsd_texture_classes()) {
    counts[[paste0("n_", cl)]] <- if (cl == "sand") 10 else 0
  }

  base <- whep:::.hydraulic_from_class_counts(counts)

  bumped <- whep::soil_hydraulic_by_texture
  bumped$field_capacity[bumped$usda_texture_class == "sand"] <- 0.5

  testthat::expect_equal(
    whep:::.hydraulic_from_class_counts(counts, coef = bumped)$t_field,
    0.5
  )
  testthat::expect_false(base$t_field == 0.5)
})

# ---- pin versus local resolution ------------------------------------------

# The pinned grid exists so that nobody re-aggregates an 11 GB archive and,
# more importantly, so that everyone reads ONE vintage of it. That is only
# safe if the two routes are indistinguishable, so these pin both the
# resolution ORDER and the agreement.

testthat::test_that("read_soil_hydraulic reads the pin by default", {
  testthat::skip_if_not_installed("terra")
  withr::local_envvar(WHEP_HWSD_DIR = "")
  seen <- NULL
  counts <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in whep:::.hwsd_texture_classes()) {
    counts[[paste0("n_", cl)]] <- if (cl == "sand") 4 else 0
  }
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      seen <<- file_alias
      counts
    },
    .package = "whep"
  )

  out <- whep::read_soil_hydraulic()

  testthat::expect_equal(seen, "hwsd-texture-class-grid")
  testthat::expect_equal(out$t_field, 0.08)
})

testthat::test_that("source = 'local' never reaches the pin", {
  testthat::skip_if_not_installed("terra")
  dir <- .two_texture_hwsd(withr::local_tempdir())
  testthat::local_mocked_bindings(
    whep_read_file = function(...) stop("the pin must not be read here"),
    .package = "whep"
  )

  testthat::expect_no_error(
    whep::read_soil_hydraulic(hwsd_dir = dir, source = "local")
  )
  # An explicit directory alone is enough: naming an archive IS the request.
  testthat::expect_no_error(whep::read_soil_hydraulic(hwsd_dir = dir))
})

testthat::test_that("naming an archive and demanding the pin is refused", {
  testthat::expect_error(
    whep::read_soil_hydraulic(hwsd_dir = "somewhere", source = "pin"),
    "cannot be combined"
  )
})

testthat::test_that("the pin and the local archive agree exactly", {
  testthat::skip_if_not_installed("terra")
  dir <- .two_texture_hwsd(withr::local_tempdir())
  cell_polity <- tibble::tibble(
    lon = c(-0.75, -0.25, 0.25, 0.75),
    lat = c(0.25, 0.25, 0.25, 0.25),
    area_code = 1L
  )

  local <- whep::read_soil_hydraulic(
    hwsd_dir = dir,
    data = list(cell_polity = cell_polity),
    source = "local"
  )

  # Feed the locally derived counts back as the pin: identical inputs must
  # give an identical answer all the way through gap-filling, which is where
  # a route difference would otherwise hide behind a constant fallback.
  pinned_counts <- whep:::.derive_hwsd_texture_counts(dir, NULL)
  testthat::local_mocked_bindings(
    whep_read_file = function(...) pinned_counts,
    .package = "whep"
  )
  pinned <- whep::read_soil_hydraulic(
    data = list(cell_polity = cell_polity),
    source = "pin"
  )

  testthat::expect_equal(pinned, local)
})

testthat::test_that("a pinned grid off the half-degree centres is refused", {
  bad <- tibble::tibble(lon = 0.3, lat = 0.25, clay_pct = 20)

  testthat::expect_error(
    whep:::.check_hwsd_grid(bad, "clay_pct", "test grid"),
    "not on"
  )
})

testthat::test_that(".hwsd_crop_to_target keeps the padded bounding box", {
  grid <- tidyr::expand_grid(
    lon = seq(-1.75, 1.75, by = 0.5),
    lat = seq(-1.75, 1.75, by = 0.5)
  ) |>
    dplyr::mutate(clay_pct = 20)
  target <- tibble::tibble(lon = c(0.25, 0.75), lat = c(0.25, 0.75))

  out <- whep:::.hwsd_crop_to_target(grid, target)

  # The local route crops to the target's bounding box padded by half a cell
  # and returns EVERY HWSD cell inside it, so the pin route must too. Cropping
  # to target-cell membership instead would shrink `.gapfill_soil()`'s
  # neighbour pool, and where that pool empties it substitutes a constant --
  # so the two routes would differ only at the edges and look plausible both
  # ways.
  testthat::expect_setequal(unique(out$lon), c(0.25, 0.75))
  testthat::expect_setequal(unique(out$lat), c(0.25, 0.75))
  testthat::expect_equal(nrow(out), 4L)
  testthat::expect_equal(whep:::.hwsd_crop_to_target(grid, NULL), grid)
})

testthat::test_that("the reconstruction keeps the 0.01 quantisation", {
  counts <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in whep:::.hwsd_texture_classes()) {
    counts[[paste0("n_", cl)]] <- if (cl %in% c("sand", "clay")) 3 else 0
  }

  out <- whep:::.hydraulic_from_class_counts(counts)

  # The previous route aggregated the values and rounded to 2 dp, so the
  # quantisation is preserved rather than silently improved: dropping it would
  # move every cell by up to 0.005, where keeping it moves only the ~0.05% of
  # cells whose unrounded value sits exactly on a .xx5 rounding boundary.
  for (col in c("t_field", "t_wilt", "porosity")) {
    testthat::expect_equal(out[[col]], round(out[[col]], 2))
  }
})

testthat::test_that("a target cell with no coordinate is refused", {
  grid <- tibble::tibble(lon = c(0.25, 0.75), lat = 0.25, clay_pct = 20)
  target <- tibble::tibble(lon = c(0.25, NA), lat = c(0.25, 0.25))

  # The LOCAL route aborts on this at terra::ext(). The pin route used to
  # tolerate it, keep the NA row, and let `.gapfill_soil()` stamp it with the
  # loam constant -- plausible soil at a place that is not on the map.
  testthat::expect_error(
    whep:::.hwsd_crop_to_target(grid, target),
    "missing coordinate"
  )
})

testthat::test_that("a repeated cell in the grid is refused", {
  # Duplicates recombine across the three per-property gap-fills and can
  # produce t_wilt above t_field: impossible soil from a grid that passes
  # every range and geometry check.
  doubled <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(0.25, 0.25),
    clay_pct = c(20, 90)
  )

  testthat::expect_error(
    whep:::.check_hwsd_grid(doubled, "clay_pct", "test grid"),
    "repeats"
  )
})

testthat::test_that("the reconstruction rounds a value that needs rounding", {
  # The earlier version of this test used counts whose unrounded mean was
  # already exactly representable at 2 dp, so it passed with the rounding
  # deleted. These counts give 1/3 of the way between two classes, which is not.
  counts <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in whep:::.hwsd_texture_classes()) {
    counts[[paste0("n_", cl)]] <- switch(cl, sand = 1, clay = 2, 0)
  }

  out <- whep:::.hydraulic_from_class_counts(counts)

  coef <- whep::soil_hydraulic_by_texture
  raw <- (coef$field_capacity[coef$usda_texture_class == "sand"] +
    2 * coef$field_capacity[coef$usda_texture_class == "clay"]) /
    3
  testthat::expect_false(isTRUE(all.equal(raw, round(raw, 2))))
  testthat::expect_equal(out$t_field, round(raw, 2))
})

# ---- drainage and FAO texture classes ------------------------------------

# The two readers classify HWSD v1.2 soil components. Every column they read is
# in the fixture, as the HWSD export script writes hwsd_data.csv.
.class_attr_fixture <- function(source = "hwsd_v1.2") {
  attr <- tibble::tribble(
    ~mu_global, ~share, ~drainage, ~t_clay, ~t_sand, ~t_usda_tex, ~su_symbol74, ~su_symbol90,
    # Unit 1: a coarse, somewhat excessively drained soil beats the 40% medium,
    # moderately well drained one on summed share.
    1L,         60,     6L,        10,      80,      12L,         NA,           "LPe",
    1L,         40,     4L,        30,      40,      9L,          NA,           "LPe",
    # Unit 2: a Histosol (zero fractions, no USDA class) with the wettest
    # drainage code beats a fine mineral soil.
    2L,         70,     1L,        0,       0,       NA,          NA,           "HSf",
    2L,         30,     4L,        50,      20,      1L,          NA,           "GLe",
    # Unit 3: both components sit on a printed boundary (35% clay; 65% sand
    # with under 18% clay) and carry no drainage class.
    3L,         50,     NA,        35,      30,      5L,          "Be",         NA,
    3L,         50,     NA,        10,      65,      9L,          "Be",         NA
  )
  attr$source <- source
  attr
}

# A 12 x 12 raster of map units over [-1, 1]: with the pattern c(1, 2) the
# 0.5-degree cells alternate between six pixels of unit 1 and three of unit 2,
# and the reverse. Written to disk and read back, as the other raster fixtures
# are, so the aggregation sees the header's decimal resolution.
.write_class_hwsd <- function(dir, pattern = c(1L, 2L), attr = NULL) {
  attr <- attr %||% .class_attr_fixture()
  readr::write_csv(attr, file.path(dir, "hwsd_data.csv"))
  rast <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = -1,
    xmax = 1,
    ymin = -1,
    ymax = 1,
    resolution = 1 / 6
  )
  terra::values(rast) <- rep(pattern, length.out = terra::ncell(rast))
  terra::writeRaster(
    rast,
    file.path(dir, "hwsd.bil"),
    filetype = "EHdr",
    overwrite = TRUE
  )
  dir
}

testthat::test_that(".hwsd_texture_fao_class applies the printed limits", {
  cases <- tibble::tribble(
    ~clay, ~sand, ~usda, ~histosol, ~expected, ~why,
    10,    80,    12L,   FALSE,     "coarse",  "sandy loam, under 18% clay",
    17,    66,    12L,   FALSE,     "coarse",  "just inside both coarse limits",
    10,    65,    9L,    FALSE,     "medium",  "65% sand is not MORE than 65",
    18,    70,    10L,   FALSE,     "medium",  "18% clay is not under 18",
    18,    82,    11L,   FALSE,     "medium",  "sand up to 82% with 18% clay",
    10,    40,    9L,    FALSE,     "medium",  "loam",
    35,    30,    5L,    FALSE,     "medium",  "35% clay is not MORE than 35",
    36,    20,    5L,    FALSE,     "fine",    "just over 35% clay",
    70,    10,    1L,    FALSE,     "fine",    "very fine soils are fine",
    NA,    50,    9L,    FALSE,     NA,        "no clay",
    20,    NA,    9L,    FALSE,     NA,        "no sand",
    0,     0,     NA,    FALSE,     NA,        "zero fractions, no USDA class",
    0,     0,     NA,    TRUE,      "organic", "Histosol with no fractions",
    50,    20,    1L,    TRUE,      "organic", "Histosol whatever its clay"
  )

  out <- whep:::.hwsd_texture_fao_class(
    cases$clay,
    cases$sand,
    cases$usda,
    cases$histosol
  )

  testthat::expect_equal(out, cases$expected)
})

testthat::test_that(".hwsd_is_histosol finds Histosols under either legend", {
  out <- whep:::.hwsd_is_histosol(
    symbol74 = c("Od", NA, "Be", NA, NA),
    symbol90 = c(NA, "HSf", NA, "LPe", NA)
  )

  testthat::expect_equal(out, c(TRUE, TRUE, FALSE, FALSE, FALSE))
  # Every symbol of the documentation's Histosol lists is known.
  units <- whep:::.hwsd_histosol_units()
  testthat::expect_setequal(
    units$symbol[units$symbol_column == "su_symbol90"],
    c("HS", "HSl", "HSs", "HSf", "HSt", "HSi")
  )
  testthat::expect_setequal(
    units$symbol[units$symbol_column == "su_symbol74"],
    c("O", "Oe", "Od", "Ox")
  )
})

testthat::test_that("the class vocabularies are Table 2 classes", {
  table2 <- whep::image_gnm_leaching_factors
  texture <- table2$class[table2$factor == "texture"]
  drainage <- table2$class[table2$factor == "drainage"]

  testthat::expect_true(all(whep:::.hwsd_texture_fao_classes() %in% texture))
  # HWSD v1.2 defines no very fine class, and no other class is unreachable.
  testthat::expect_equal(
    setdiff(texture, whep:::.hwsd_texture_fao_classes()),
    "very_fine"
  )
  # Every Table 2 drainage class is reached by one HWSD code, once.
  testthat::expect_setequal(whep:::.hwsd_drainage_classes(), drainage)
  testthat::expect_false(anyDuplicated(whep:::.hwsd_drainage_classes()) > 0)
})

testthat::test_that("the drainage crosswalk holds the verified codes", {
  # Codes and labels as D_DRAINAGE of the official HWSD.mdb and HWSD_META.mdb
  # give them (read 2026-10-12). The HWSD.SQLite conversion calls code 1
  # "* TRIAL *", which is why the crosswalk is not read from it.
  expected <- tibble::tribble(
    ~drainage_code, ~hwsd_label,          ~soil_drainage_class,
    1L,             "Very Poor",          "very_poorly_drained",
    2L,             "Poor",               "poorly_drained",
    3L,             "Imperfectly",        "imperfectly_drained",
    4L,             "Moderately Well",    "moderately_well_drained",
    5L,             "Well",               "well_drained",
    6L,             "Somewhat Excessive", "somewhat_excessively_drained",
    7L,             "Excessive",          "excessively_drained"
  )

  out <- whep:::.hwsd_drainage_crosswalk() |>
    dplyr::select("drainage_code", "hwsd_label", "soil_drainage_class")

  testthat::expect_equal(out, expected)
})

testthat::test_that("the map unit classes follow the largest summed share", {
  attr <- .class_attr_fixture()

  drainage <- whep:::.derive_mu_drainage_class(attr)
  texture <- whep:::.derive_mu_texture_fao(attr)

  testthat::expect_equal(
    drainage$soil_drainage_class[order(drainage$mu_global)],
    c("somewhat_excessively_drained", "very_poorly_drained")
  )
  # Unit 3 has no drainage class on any component, so it has no class.
  testthat::expect_equal(drainage$mu_global[order(drainage$mu_global)], 1:2)
  testthat::expect_equal(
    texture$soil_texture_fao[order(texture$mu_global)],
    c("coarse", "organic", "medium")
  )
})

testthat::test_that("a tied map unit goes to the first class, in any order", {
  tied <- tibble::tribble(
    ~mu_global, ~share, ~drainage,
    1L,         50,     6L,
    1L,         50,     2L
  )

  forward <- whep:::.derive_mu_drainage_class(tied)
  backward <- whep:::.derive_mu_drainage_class(tied[2:1, ])

  # Poor (code 2) is listed before somewhat excessive (code 6).
  testthat::expect_equal(forward$soil_drainage_class, "poorly_drained")
  testthat::expect_equal(backward, forward)
})

testthat::test_that("an unknown drainage code aborts", {
  attr <- .class_attr_fixture()
  attr$drainage[1] <- 9L

  testthat::expect_error(
    whep:::.derive_mu_drainage_class(attr),
    class = "whep_hwsd_drainage_code"
  )
})

testthat::test_that("an extract that is not HWSD v1.2 is refused", {
  testthat::expect_error(
    whep:::.check_hwsd_v12(.class_attr_fixture(source = "hwsd2")),
    class = "whep_hwsd_version"
  )
  # An extract with no stamp on some row is no more acceptable.
  unstamped <- .class_attr_fixture()
  unstamped$source[2] <- NA
  testthat::expect_error(
    whep:::.check_hwsd_v12(unstamped),
    class = "whep_hwsd_version"
  )
  testthat::expect_equal(
    whep:::.check_hwsd_v12(.class_attr_fixture()),
    .class_attr_fixture()
  )
})

testthat::test_that("a clay or sand fraction outside 0-100 is refused", {
  attr <- .class_attr_fixture()
  attr$t_clay[1] <- 150

  testthat::expect_error(
    whep:::.derive_mu_texture_fao(attr),
    class = "whep_hwsd_value"
  )
  # Fractions that sum to more than 100 cannot both be right.
  attr <- .class_attr_fixture()
  attr$t_sand[1] <- 95
  testthat::expect_error(
    whep:::.derive_mu_texture_fao(attr),
    class = "whep_hwsd_value"
  )
})

testthat::test_that(".modal_class_from_counts takes the most pixels", {
  classes <- c("a", "b", "c")
  counts <- tibble::tribble(
    ~lon, ~lat, ~n_a, ~n_b, ~n_c,
    0.25, 0.25, 1,    5,    3,
    0.75, 0.25, 4,    4,    1,
    1.25, 0.25, NA,   NA,   2
  )

  out <- whep:::.modal_class_from_counts(
    counts,
    classes,
    class_col = "cls",
    method_col = "method_cls",
    method = "m"
  )

  testthat::expect_equal(out$cls, c("b", "a", "c"))
  # A tie goes to the first class and says so; a clear majority does not.
  testthat::expect_equal(
    out$method_cls,
    c("m", "m;tied_dominant_class", "m")
  )
})

testthat::test_that(".modal_class_from_counts stamps by class", {
  counts <- tibble::tribble(
    ~lon, ~lat, ~n_a, ~n_b,
    0.25, 0.25, 3,    1,
    0.75, 0.25, 1,    3
  )

  out <- whep:::.modal_class_from_counts(
    counts,
    c("a", "b"),
    class_col = "cls",
    method_col = "method_cls",
    method = c(a = "from_a", b = "from_b")
  )

  testthat::expect_equal(out$method_cls, c("from_a", "from_b"))
})

testthat::test_that(".modal_class_from_counts refuses a cell with no pixel", {
  counts <- tibble::tribble(
    ~lon, ~lat, ~n_a, ~n_b,
    0.25, 0.25, 0,    0
  )

  testthat::expect_error(
    whep:::.modal_class_from_counts(counts, c("a", "b"), "c", "m", "s"),
    "no classified"
  )
  testthat::expect_error(
    whep:::.modal_class_from_counts(counts[, 1:3], c("a", "b"), "c", "m", "s"),
    "n_b"
  )
})

testthat::test_that("drainage and texture counts tally the pixels per class", {
  testthat::skip_if_not_installed("terra")
  dir <- .write_class_hwsd(withr::local_tempdir())

  drainage <- whep:::.derive_drainage_counts(dir, NULL)
  texture <- whep:::.derive_texture_fao_counts(dir, NULL)

  drainage_n <- paste0("n_", whep:::.hwsd_drainage_classes())
  texture_n <- paste0("n_", whep:::.hwsd_texture_fao_classes())
  testthat::expect_setequal(names(drainage), c("lon", "lat", drainage_n))
  testthat::expect_setequal(names(texture), c("lon", "lat", texture_n))
  # Unit 1 covers six of the nine pixels of the western cell and three of the
  # next; unit 2 the rest.
  west <- drainage[drainage$lon == -0.75 & drainage$lat == 0.25, ]
  testthat::expect_equal(west$n_somewhat_excessively_drained, 6)
  testthat::expect_equal(west$n_very_poorly_drained, 3)
  west_texture <- texture[texture$lon == -0.75 & texture$lat == 0.25, ]
  testthat::expect_equal(west_texture$n_coarse, 6)
  testthat::expect_equal(west_texture$n_organic, 3)
  m <- as.matrix(drainage[, drainage_n])
  m[is.na(m)] <- 0
  testthat::expect_equal(unique(rowSums(m)), 9)
})

testthat::test_that("the readers return the modal class with a stamp", {
  testthat::skip_if_not_installed("pointblank")
  testthat::skip_if_not_installed("terra")
  dir <- .write_class_hwsd(withr::local_tempdir())

  drainage <- whep::read_soil_drainage(hwsd_dir = dir)
  texture <- whep::read_soil_texture_fao(hwsd_dir = dir)

  testthat::expect_equal(nrow(drainage), 16L)
  pointblank::expect_col_exists(
    drainage,
    c("lon", "lat", "soil_drainage_class", "method_soil_drainage")
  )
  pointblank::expect_col_exists(
    texture,
    c("lon", "lat", "soil_texture_fao", "method_soil_texture_fao")
  )
  # Cells alternate between the two units, west to east.
  by_lon <- function(x, col) {
    row <- x$lat == 0.25
    x[[col]][row][order(x$lon[row])]
  }
  testthat::expect_equal(
    by_lon(drainage, "soil_drainage_class"),
    rep(c("somewhat_excessively_drained", "very_poorly_drained"), 2)
  )
  testthat::expect_equal(
    by_lon(texture, "soil_texture_fao"),
    rep(c("coarse", "organic"), 2)
  )
  testthat::expect_equal(
    by_lon(texture, "method_soil_texture_fao"),
    rep(c("hwsd_v1.2_fao3_clay_sand", "hwsd_v1.2_histosol_unit"), 2)
  )
  testthat::expect_true(
    all(drainage$method_soil_drainage == "hwsd_v1.2_drainage_code")
  )
  # Every class the readers return is a Table 2 class.
  table2 <- whep::image_gnm_leaching_factors
  testthat::expect_true(
    all(
      drainage$soil_drainage_class %in%
        table2$class[table2$factor == "drainage"]
    )
  )
  testthat::expect_true(
    all(
      texture$soil_texture_fao %in% table2$class[table2$factor == "texture"]
    )
  )
})

testthat::test_that("a three-way cell is tied and a classless unit not counted", {
  testthat::skip_if_not_installed("terra")
  dir <- .write_class_hwsd(withr::local_tempdir(), pattern = c(1L, 2L, 3L))

  drainage <- whep::read_soil_drainage(hwsd_dir = dir)
  texture <- whep::read_soil_texture_fao(hwsd_dir = dir)

  # Three pixels each of units 1, 2 and 3. Unit 3 has no drainage class, so no
  # drainage class counts it and units 1 and 2 tie, the wetter class first.
  testthat::expect_equal(
    unique(drainage$soil_drainage_class),
    "very_poorly_drained"
  )
  testthat::expect_equal(
    unique(drainage$method_soil_drainage),
    "hwsd_v1.2_drainage_code;tied_dominant_class"
  )
  # Texture ties three ways, and coarse is the first class.
  testthat::expect_equal(unique(texture$soil_texture_fao), "coarse")
  testthat::expect_equal(
    unique(texture$method_soil_texture_fao),
    "hwsd_v1.2_fao3_clay_sand;tied_dominant_class"
  )
  counts <- whep:::.derive_drainage_counts(dir, NULL)
  m <- as.matrix(counts[, paste0("n_", whep:::.hwsd_drainage_classes())])
  m[is.na(m)] <- 0
  testthat::expect_equal(unique(rowSums(m)), 6)
})

testthat::test_that("the readers refuse an extract that is not HWSD v1.2", {
  testthat::skip_if_not_installed("terra")
  dir <- .write_class_hwsd(
    withr::local_tempdir(),
    attr = .class_attr_fixture(source = "hwsd2")
  )

  testthat::expect_error(
    whep::read_soil_drainage(hwsd_dir = dir),
    class = "whep_hwsd_version"
  )
  testthat::expect_error(
    whep::read_soil_texture_fao(hwsd_dir = dir),
    class = "whep_hwsd_version"
  )
})

testthat::test_that("the readers name a column an old extract lacks", {
  testthat::skip_if_not_installed("terra")
  attr <- .class_attr_fixture() |>
    dplyr::select(-"drainage", -"su_symbol90")
  dir <- .write_class_hwsd(withr::local_tempdir(), attr = attr)

  testthat::expect_error(
    whep::read_soil_drainage(hwsd_dir = dir),
    "drainage"
  )
  testthat::expect_error(
    whep::read_soil_texture_fao(hwsd_dir = dir),
    "su_symbol90"
  )
  # ... and point at the script that writes a complete extract.
  testthat::expect_error(
    whep::read_soil_drainage(hwsd_dir = dir),
    "export_hwsd_attributes"
  )
})

testthat::test_that("the class readers read their pins by default", {
  withr::local_envvar(WHEP_HWSD_DIR = "")
  seen <- character()
  counts <- function(classes, winner) {
    out <- tibble::tibble(lon = 0.25, lat = 0.25)
    for (cl in classes) {
      out[[paste0("n_", cl)]] <- if (cl == winner) 5 else 1
    }
    out
  }
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      seen <<- c(seen, file_alias)
      if (file_alias == "hwsd-drainage-class-grid") {
        counts(whep:::.hwsd_drainage_classes(), "well_drained")
      } else {
        counts(whep:::.hwsd_texture_fao_classes(), "fine")
      }
    },
    .package = "whep"
  )

  drainage <- whep::read_soil_drainage()
  texture <- whep::read_soil_texture_fao()

  testthat::expect_equal(
    seen,
    c("hwsd-drainage-class-grid", "hwsd-texture-fao-grid")
  )
  testthat::expect_equal(drainage$soil_drainage_class, "well_drained")
  testthat::expect_equal(texture$soil_texture_fao, "fine")
})

# The mocked reads above never touch the registry, so a pin the readers name
# but `whep_inputs` does not list would pass every test here and then abort
# for the first user without an HWSD archive.
testthat::test_that("every HWSD pin the readers name is registered", {
  pins <- c(
    whep:::.hwsd_texture_pin(),
    whep:::.hwsd_clay_pin(),
    whep:::.hwsd_drainage_pin(),
    whep:::.hwsd_texture_fao_pin()
  )
  registered <- whep::whep_inputs |>
    dplyr::filter(.data$alias %in% pins)

  testthat::expect_setequal(registered$alias, pins)
  testthat::expect_true(all(nzchar(registered$version)))
  testthat::expect_false(anyDuplicated(registered$alias) > 0L)
})

testthat::test_that("the pin and the local archive agree for both readers", {
  testthat::skip_if_not_installed("terra")
  dir <- .write_class_hwsd(withr::local_tempdir())
  # Two cells with a gap between them: both routes return every cell of the
  # padded bounding box, three, not the two the target names.
  cell_polity <- tibble::tibble(
    lon = c(-0.75, 0.25),
    lat = 0.25,
    area_code = 1L
  )
  data <- list(cell_polity = cell_polity)

  local_drainage <- whep::read_soil_drainage(
    hwsd_dir = dir,
    data = data,
    source = "local"
  )
  local_texture <- whep::read_soil_texture_fao(
    hwsd_dir = dir,
    data = data,
    source = "local"
  )
  pinned <- list(
    "hwsd-drainage-class-grid" = whep:::.derive_drainage_counts(dir, NULL),
    "hwsd-texture-fao-grid" = whep:::.derive_texture_fao_counts(dir, NULL)
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) pinned[[file_alias]],
    .package = "whep"
  )

  testthat::expect_equal(nrow(local_drainage), 3L)
  testthat::expect_equal(
    whep::read_soil_drainage(data = data, source = "pin"),
    local_drainage
  )
  testthat::expect_equal(
    whep::read_soil_texture_fao(data = data, source = "pin"),
    local_texture
  )
})

testthat::test_that("the class readers have runnable examples", {
  testthat::skip_if_not_installed("pointblank")
  drainage <- whep::read_soil_drainage(example = TRUE)
  texture <- whep::read_soil_texture_fao(example = TRUE)

  pointblank::expect_col_exists(
    drainage,
    c("lon", "lat", "soil_drainage_class", "method_soil_drainage")
  )
  pointblank::expect_col_exists(
    texture,
    c("lon", "lat", "soil_texture_fao", "method_soil_texture_fao")
  )
})

# ---- topsoil soil mass, the denominator of the soil organic matter share ----

testthat::test_that(".derive_map_unit_soil_mass computes the documented mass", {
  mass <- whep:::.derive_map_unit_soil_mass(.hwsd_soc_fixture(), "measured")
  # bulk [g/cm3 = Mg/m3] x depth [cm] x 100 x (1 - gravel) Mg per ha,
  # share-weighted within the map unit, as the carbon stock beside it.
  expected <- 0.75 * (1.30 * 30 * 100 * 0.9) + 0.25 * (1.20 * 30 * 100)
  testthat::expect_equal(
    mass$soil_mass_mg_ha[mass$mu_global == 1L],
    expected
  )
  # The carbon stock over the same components rides along, so a cell's
  # organic carbon fraction is the stock over this mass.
  testthat::expect_equal(
    mass$soc_obs_mgc_ha[mass$mu_global == 1L],
    0.75 * (1.0 * 1.30 * 30 * 0.9) + 0.25 * (2.0 * 1.20 * 30)
  )
})

testthat::test_that("the soil mass keeps components without carbon", {
  mass <- whep:::.derive_map_unit_soil_mass(.hwsd_soc_fixture(), "measured")
  # Unit 3's second component reports no t_oc but has a density: it is soil,
  # so it counts towards the mass and only the carbon stock drops it.
  testthat::expect_equal(mass$soil_mass_mg_ha[mass$mu_global == 3L], 1.5 * 3000)
  testthat::expect_equal(
    mass$soc_obs_mgc_ha[mass$mu_global == 3L],
    1.5 * 1.5 * 30
  )
})

testthat::test_that("the soil mass follows the bulk-density method", {
  reference <- whep:::.derive_map_unit_soil_mass(
    .hwsd_soc_fixture(),
    "reference"
  )
  testthat::expect_equal(
    reference$soil_mass_mg_ha[reference$mu_global == 2L],
    1.30 * 30 * 100
  )
})

testthat::test_that("read_hwsd_topsoil_mass example is self-contained", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_hwsd_topsoil_mass(example = TRUE)
  pointblank::expect_col_exists(
    out,
    columns = c(
      "lon",
      "lat",
      "soil_mass_mg_ha",
      "soc_obs_mgc_ha",
      "method_soil_mass"
    )
  )
  pointblank::expect_col_vals_between(
    out,
    columns = "soil_mass_mg_ha",
    left = 500,
    right = 6000
  )
})

testthat::test_that("read_hwsd_topsoil_mass rejects an unknown method", {
  testthat::expect_error(
    whep::read_hwsd_topsoil_mass(bulk_density = "guessed"),
    class = "rlang_error"
  )
})

testthat::test_that(".gapfill_soil_hydraulic matches IDW interpolation and skips NA coords", {
  grid <- tibble::tribble(
    ~lon,      ~lat,  ~t_field, ~t_wilt, ~porosity,
    0.25,      0.25,  0.20,     0.10,    0.40,
    1.25,      0.25,  0.40,     0.20,    0.50,
    0.75,      0.75,  0.30,     0.15,    0.45,
    NA_real_,  0.25,  0.99,     0.99,    0.99
  )
  country <- tibble::tribble(
    ~lon, ~lat,
    0.25, 0.25,
    0.75, 0.25,
    89.75, 89.75
  )
  out <- suppressMessages(whep:::.gapfill_soil_hydraulic(grid, country))
  near <- dplyr::filter(out, .data$lon == 0.75, .data$lat == 0.25)
  testthat::expect_equal(near$t_field, round((0.20 + 0.40 + 0.30) / 3, 2))
  testthat::expect_equal(near$t_wilt, round((0.10 + 0.20 + 0.15) / 3, 2))
  testthat::expect_equal(near$porosity, round((0.40 + 0.50 + 0.45) / 3, 2))
  loam <- whep::soil_hydraulic_by_texture |>
    dplyr::filter(.data$usda_texture_class == "loam")
  far <- dplyr::filter(out, .data$lon == 89.75, .data$lat == 89.75)
  testthat::expect_equal(far$t_field, loam$field_capacity)
  testthat::expect_equal(far$t_wilt, loam$wilting_point)
  testthat::expect_equal(far$porosity, loam$porosity)
})

# ---- HWSD2 negative sentinel guards and cache bump (whep#1922) --------------

# HWSD2_LAYERS encodes missing attributes on non-soil units as negative codes
# (-9 to -1). Left unrecoded, t_oc = -9 and t_bulk_density = -9 multiplied to
# (-9) * (-9) * 30 = +2,430 Mg C/ha, t_bulk_density = -9 yielded -27,000 Mg/ha
# soil mass, and t_ph_h2o = -9 polluted map-unit pH. Every attribute reader
# must refuse out-of-range values with class "whep_hwsd_value".

testthat::test_that(".derive_map_unit_soc refuses HWSD2 negative sentinels", {
  # The exact double-negative failure mode: (-9) * (-9) * 30 = +2,430 Mg C/ha.
  both_neg <- .hwsd_soc_fixture()
  both_neg$t_oc[1] <- -9
  both_neg$t_bulk_density[1] <- -9
  testthat::expect_error(
    whep:::.derive_map_unit_soc(both_neg, "measured"),
    class = "whep_hwsd_value"
  )

  # Single negative or out-of-range fields.
  for (case in list(
    list(col = "t_oc", val = -4, method = "measured"),
    list(col = "t_oc", val = 105, method = "measured"),
    list(col = "t_bulk_density", val = -9, method = "measured"),
    list(col = "t_bulk_density", val = 0, method = "measured"),
    list(col = "t_ref_bulk_density", val = -9, method = "measured"),
    list(col = "t_ref_bulk_density", val = 0, method = "reference"),
    list(col = "t_gravel", val = -9, method = "measured"),
    list(col = "t_gravel", val = 105, method = "measured"),
    list(col = "topsoil_depth_cm", val = -20, method = "measured"),
    list(col = "topsoil_depth_cm", val = 0, method = "measured"),
    list(col = "share", val = -1, method = "measured"),
    list(col = "share", val = 0, method = "measured"),
    list(col = "share", val = 110, method = "measured")
  )) {
    bad <- .hwsd_soc_fixture()
    bad[[case$col]][1] <- case$val
    testthat::expect_error(
      whep:::.derive_map_unit_soc(bad, case$method),
      class = "whep_hwsd_value"
    )
  }

  # Legitimate boundary values (0% OC, 0% or 100% gravel) stay accepted.
  edge <- tibble::tribble(
    ~mu_global, ~share, ~t_oc, ~t_bulk_density, ~t_ref_bulk_density,
    ~t_gravel, ~topsoil_depth_cm,
    1L,         100,    0.0,   1.4,             1.4,
    0,         30,
    2L,         100,    2.0,   1.4,             1.4,
    100,       30
  )
  out <- whep:::.derive_map_unit_soc(edge, "measured")
  testthat::expect_equal(out$soc_obs_mgc_ha, c(0, 0))
})

testthat::test_that(".derive_map_unit_soil_mass refuses negative sentinels", {
  # Before the fix, bulk = -9 gave -27,000 Mg/ha soil mass.
  neg_bulk <- .hwsd_soc_fixture()
  neg_bulk$t_bulk_density[1] <- -9
  testthat::expect_error(
    whep:::.derive_map_unit_soil_mass(neg_bulk, "measured"),
    class = "whep_hwsd_value"
  )

  zero_bulk <- .hwsd_soc_fixture()
  zero_bulk$t_ref_bulk_density[1] <- 0
  testthat::expect_error(
    whep:::.derive_map_unit_soil_mass(zero_bulk, "reference"),
    class = "whep_hwsd_value"
  )

  neg_gravel <- .hwsd_soc_fixture()
  neg_gravel$t_gravel[1] <- -3
  testthat::expect_error(
    whep:::.derive_map_unit_soil_mass(neg_gravel, "measured"),
    class = "whep_hwsd_value"
  )
})

testthat::test_that("read_hwsd_topsoil_soc and mass abort on -9 CSV", {
  testthat::skip_if_not_installed("terra")
  bad <- .hwsd_soc_fixture()
  bad$t_oc[1] <- -9
  bad$t_bulk_density[1] <- -9
  dir <- .write_hwsd_extract(withr::local_tempdir(), bad)
  .write_hwsd_raster(dir, rep(1L, 144))

  testthat::expect_error(
    whep::read_hwsd_topsoil_soc(hwsd_dir = dir),
    class = "whep_hwsd_value"
  )
  testthat::expect_error(
    whep::read_hwsd_topsoil_mass(hwsd_dir = dir),
    class = "whep_hwsd_value"
  )
})

testthat::test_that("pH, texture, clay, and class derivations refuse sentinels", {
  # pH < 0 (both textured and untextured rows) and pH > 14.
  for (bad_ph in c(-9, -1, 14.5)) {
    attr <- .hwsd_attr_fixture()
    attr$t_ph_h2o[1] <- bad_ph
    testthat::expect_error(
      whep:::.derive_dominant_soil(attr),
      class = "whep_hwsd_value"
    )
  }
  untex_neg_ph <- tibble::tribble(
    ~mu_global, ~t_usda_tex, ~share, ~t_ph_h2o,
    1L,         7L,          50,     6.5,
    1L,         NA_integer_, 50,     -9
  )
  testthat::expect_error(
    whep:::.derive_dominant_soil(untex_neg_ph),
    class = "whep_hwsd_value"
  )

  # Negative or zero texture code and non-positive share.
  neg_tex <- .hwsd_attr_fixture()
  neg_tex$t_usda_tex[1] <- -9L
  testthat::expect_error(
    whep:::.derive_dominant_texture(neg_tex),
    class = "whep_hwsd_value"
  )
  testthat::expect_error(
    whep:::.derive_dominant_soil(neg_tex),
    class = "whep_hwsd_value"
  )

  bad_share <- .hwsd_attr_fixture()
  bad_share$share[1] <- 0
  testthat::expect_error(
    whep:::.derive_dominant_texture(bad_share),
    class = "whep_hwsd_value"
  )

  # Clay derivation (used by .cb_hwsd_clay() / .derive_hwsd_clay()).
  clay_ok <- tibble::tribble(
    ~mu_global, ~share, ~t_clay,
    1L,         75,     20,
    1L,         25,     40,
    2L,         100,    0
  )
  testthat::expect_equal(
    whep:::.derive_map_unit_clay(clay_ok)$clay_pct,
    c(25, 0)
  )
  clay_neg <- dplyr::mutate(clay_ok, t_clay = c(-9, 40, 0))
  testthat::expect_error(
    whep:::.derive_map_unit_clay(clay_neg),
    class = "whep_hwsd_value"
  )
  clay_over <- dplyr::mutate(clay_ok, t_clay = c(105, 40, 0))
  testthat::expect_error(
    whep:::.derive_map_unit_clay(clay_over),
    class = "whep_hwsd_value"
  )

  # Drainage and FAO texture class share / negative texture checks.
  cls_bad_share <- .class_attr_fixture()
  cls_bad_share$share[1] <- -5
  testthat::expect_error(
    whep:::.derive_mu_drainage_class(cls_bad_share),
    class = "whep_hwsd_value"
  )
  testthat::expect_error(
    whep:::.derive_mu_texture_fao(cls_bad_share),
    class = "whep_hwsd_value"
  )
  cls_neg_tex <- .class_attr_fixture()
  cls_neg_tex$t_usda_tex[1] <- -4L
  testthat::expect_error(
    whep:::.derive_mu_texture_fao(cls_neg_tex),
    class = "whep_hwsd_value"
  )
})

testthat::test_that("read_soil_ph aborts on a CSV holding -9 pH sentinels", {
  testthat::skip_if_not_installed("terra")
  bad <- .hwsd_attr_fixture()
  bad$t_ph_h2o[1] <- -9
  dir <- .write_hwsd_extract(withr::local_tempdir(), bad)
  .write_hwsd_raster(dir, rep(1L, 144))

  testthat::expect_error(
    whep::read_soil_ph(hwsd_dir = dir),
    class = "whep_hwsd_value"
  )
})

testthat::test_that("HWSD cache algo version invalidates pre-fix caches", {
  path <- .fake_hwsd()
  current <- .cache_key_args(hwsd_path = path)
  testthat::expect_false(
    identical(whep:::.hwsd_cache_algo_version(), "2026-09-08.1")
  )
  testthat::local_mocked_bindings(
    .hwsd_cache_algo_version = function() "2026-09-08.1",
    .package = "whep"
  )
  stale <- .cache_key_args(hwsd_path = path)
  testthat::expect_false(identical(current, stale))
})

# ---- inst/scripts/download/download_hwsd.R (whep#1922) ----------------------

.download_hwsd_env <- function() {
  path <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "download",
    "download_hwsd.R"
  )
  if (!file.exists(path)) {
    testthat::skip(paste(
      "inst/scripts/download/download_hwsd.R is not in the built package",
      "(`^inst/scripts$` is in .Rbuildignore)."
    ))
  }
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)
  env
}

testthat::test_that("download_hwsd keeps LAYERS.SHARE and recodes sentinels", {
  env <- .download_hwsd_env()

  # download_hwsd() must read HWSD2_LAYERS directly without joining HWSD2_SMU
  # (whose single dominant SHARE per SMU overwrote 48.2% of D1 rows).
  body_text <- paste(deparse(body(env$download_hwsd)), collapse = "\n")
  testthat::expect_false(grepl("\\bHWSD2_SMU\\b", body_text))
  testthat::expect_true(grepl("FROM HWSD2_LAYERS", body_text, fixed = TRUE))

  layers <- tibble::tribble(
    ~HWSD2_SMU_ID, ~LAYER, ~SHARE, ~WRB2, ~SAND, ~SILT, ~CLAY, ~TEXTURE_USDA,
    ~PH_WATER, ~ORG_CARBON, ~BULK, ~REF_BULK, ~COARSE,
    2L, "D1", 50, "AC", 56, 20, 24, 10L, 5.3, 1.40, 1.34, 1.78, 21,
    2L, "D1", 30, "LV", 62, 22, 16, 11L, 6.3, 1.01, 1.48, 1.65, 2,
    2L, "D1", 10, "LP", 51, 29, 20, 9L,  6.7, 3.16, 1.37, 1.72, 36,
    2L, "D1", 10, "GL", 35, 31, 34, 5L,  5.6, 1.78, 1.33, 1.89, 10,
    # D2 layer must be ignored.
    2L, "D2", 50, "AC", 40, 30, 30, 5L,  5.0, 0.50, 1.50, 1.80, 15,
    # Negative sentinel codes (-9 to -1) and non-positive TEXTURE_USDA.
    3L, "D1", 60, "TC", -9, -9, -9, -9L, -9,  -9,   -9,   -9,   -9,
    3L, "D1", 40, "WR", -1, -1, -1, 0L,  -1,  -1,   -1,   NA,   -1,
    # Valid 0% gravel must stay 0, not become NA.
    4L, "D1", 100, "CM", 40, 40, 20, 9L, 6.8, 2.00, 1.30, 1.50, 0
  )

  out <- env$extract_hwsd2_topsoil(layers)

  expected_cols <- c(
    "mu_global",
    "share",
    "t_sand",
    "t_silt",
    "t_clay",
    "t_usda_tex",
    "t_ph_h2o",
    "t_oc",
    "t_bulk_density",
    "t_ref_bulk_density",
    "t_gravel",
    "wrb2",
    "source",
    "topsoil_depth_cm"
  )
  testthat::expect_true(all(expected_cols %in% names(out)))
  testthat::expect_equal(nrow(out), 7L)
  testthat::expect_true(all(out$source == "hwsd2"))
  testthat::expect_true(all(out$topsoil_depth_cm == 20))

  # SMU 2 keeps its true 50/30/10/10 component shares (sum = 100).
  smu2 <- dplyr::filter(out, .data$mu_global == 2L)
  testthat::expect_equal(sort(smu2$share, decreasing = TRUE), c(50, 30, 10, 10))
  testthat::expect_equal(sum(smu2$share), 100)

  # SMU 3 negative sentinels and TEXTURE_USDA <= 0 are recoded to NA.
  smu3 <- dplyr::filter(out, .data$mu_global == 3L)
  testthat::expect_equal(nrow(smu3), 2L)
  for (col in c(
    "t_sand",
    "t_silt",
    "t_clay",
    "t_usda_tex",
    "t_ph_h2o",
    "t_oc",
    "t_bulk_density",
    "t_ref_bulk_density",
    "t_gravel"
  )) {
    testthat::expect_true(all(is.na(smu3[[col]])), info = col)
  }

  # Valid 0% gravel is preserved as 0.
  smu4 <- dplyr::filter(out, .data$mu_global == 4L)
  testthat::expect_equal(smu4$t_gravel, 0)

  # Exported CSV feeds every HWSD derivation cleanly with no sentinel errors.
  soc <- whep:::.derive_map_unit_soc(out, "measured")
  mass <- whep:::.derive_map_unit_soil_mass(out, "measured")
  ph <- whep:::.derive_dominant_soil(out)
  clay <- whep:::.derive_map_unit_clay(out)
  testthat::expect_setequal(soc$mu_global, c(2L, 4L))
  testthat::expect_setequal(mass$mu_global, c(2L, 4L))
  testthat::expect_setequal(ph$mu_global, c(2L, 4L))
  testthat::expect_setequal(clay$mu_global, c(2L, 4L))
  testthat::expect_equal(
    clay$clay_pct[clay$mu_global == 2L],
    0.5 * 24 + 0.3 * 16 + 0.1 * 20 + 0.1 * 34
  )
})


testthat::test_that(".fill_soil_cells_multi lattice fast path matches exact scan including .xx5 rounding ties and off-grid fallback", {
  # Construct a regular 0.5-deg grid with deliberate .xx5 tie boundaries
  known <- tibble::tribble(
    ~lon, ~lat,  ~t_field, ~t_wilt, ~porosity,
    0.25, 0.25,  0.34,     0.15,    0.45,
    1.25, 0.25,  0.35,     0.16,    0.46,
    0.25, 1.25,  0.35,     0.15,    0.46,
    1.25, 1.25,  0.34,     0.16,    0.45,
    5.25, 5.25,  0.29,     0.14,    0.43
  )
  miss <- tibble::tribble(
    ~lon, ~lat,
    0.75, 0.75,
    1.75, 0.75,
    3.25, 3.25
  )
  vals <- as.list(known[, c("t_field", "t_wilt", "porosity")])
  fb <- c(t_field = 0.29, t_wilt = 0.14, porosity = 0.43)
  fast <- whep:::.fill_soil_cells_multi(
    miss$lon,
    miss$lat,
    known$lon,
    known$lat,
    vals,
    max_search = 100L,
    fallbacks = fb
  )
  ref_out <- lapply(names(vals), \(nm) rep(as.numeric(fb[[nm]]), nrow(miss)))
  names(ref_out) <- names(vals)
  exact <- whep:::.fill_soil_cells_scan(
    miss$lon,
    miss$lat,
    seq_len(nrow(miss)),
    known$lon,
    known$lat,
    vals,
    max_search = 100L,
    out = ref_out
  )
  testthat::expect_identical(fast, exact)

  # Off-grid coordinates fall back cleanly to exact scan
  off_fast <- whep:::.fill_soil_cells_multi(
    0.6,
    0.6,
    known$lon,
    known$lat,
    vals,
    max_search = 100L,
    fallbacks = fb
  )
  off_ref <- lapply(names(vals), \(nm) as.numeric(fb[[nm]]))
  names(off_ref) <- names(vals)
  off_exact <- whep:::.fill_soil_cells_scan(
    0.6,
    0.6,
    1L,
    known$lon,
    known$lat,
    vals,
    max_search = 100L,
    out = off_ref
  )
  testthat::expect_identical(off_fast, off_exact)

  # Restricted provenance preserved across HWSD derivation and gapfill helpers
  known_r <- whep::whep_carry_access(
    dplyr::mutate(known, data_access = "restricted")
  )
  gf_r <- suppressMessages(whep:::.gapfill_soil_hydraulic(
    known_r,
    dplyr::bind_rows(known[, c("lon", "lat")], miss)
  ))
  testthat::expect_identical(whep::whep_data_access(gf_r), "restricted")

  attr_r <- whep::whep_carry_access(
    tibble::tibble(
      mu_global = c(1L, 1L, 2L),
      share = c(60, 40, 100),
      t_clay = c(20, 30, 15),
      t_usda_tex = c(9L, 10L, 9L),
      t_ph_h2o = c(6.2, 6.8, 7.1),
      t_oc = c(1.5, 2.0, 1.0),
      t_bulk_density = c(1.3, 1.2, 1.4),
      t_ref_bulk_density = c(1.35, 1.35, 1.4),
      t_gravel = c(5, 0, 10),
      topsoil_depth_cm = c(30, 30, 30),
      drainage = c(4L, 5L, 4L),
      data_access = "restricted"
    )
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.derive_map_unit_clay(attr_r)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.derive_map_unit_soc(attr_r, "measured")),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.derive_map_unit_soil_mass(attr_r, "measured")
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.derive_dominant_soil(attr_r)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.derive_mu_drainage_class(attr_r)),
    "restricted"
  )
})

testthat::test_that(".hwsd_band_counts and .hwsd_band_means match terra::classify+aggregate on odd dimensions", {
  testthat::skip_if_not_installed("terra")
  r <- terra::rast(
    nrows = 11L,
    ncols = 13L,
    xmin = 0,
    xmax = 13 / 6,
    ymin = 0,
    ymax = 11 / 6,
    crs = "EPSG:4326"
  )
  terra::values(r) <- rep(c(1L, 2L, 3L, 99L, NA_integer_), length.out = 143L)
  out_cols <- c("n_clay", "n_loam", "n_sand")
  rcl_cls <- cbind(c(1L, 2L, 3L), c(1L, 2L, 3L))
  counts <- whep:::.hwsd_band_counts(r, rcl_cls, out_cols, agg_factor = 3L)

  # Reference via terra::classify + terra::aggregate
  cl_r <- terra::classify(r, rcl_cls, others = NA)
  ref_parts <- lapply(seq_along(out_cols), function(k) {
    agg <- terra::aggregate(cl_r == k, fact = 3L, fun = "sum", na.rm = TRUE)
    df <- terra::as.data.frame(agg, xy = TRUE, na.rm = FALSE)
    names(df) <- c("lon", "lat", out_cols[[k]])
    dplyr::mutate(df, lon = round(.data$lon, 2), lat = round(.data$lat, 2))
  })
  ref_counts <- purrr::reduce(ref_parts, dplyr::full_join, by = c("lon", "lat"))
  ref_counts <- tibble::as_tibble(
    ref_counts[rowSums(as.matrix(ref_counts[, out_cols]), na.rm = TRUE) > 0, ]
  )
  testthat::expect_equal(counts, ref_counts, tolerance = 0)

  # Mean path parity with NA in one attribute column
  rcls_mean <- list(
    v1 = cbind(c(1L, 2L, 3L), c(0.2, 0.35, 0.5)),
    v2 = cbind(c(1L, 2L, 3L), c(0.1, NA_real_, 0.25))
  )
  fast_m <- whep:::.hwsd_band_means(
    r,
    rcls_mean,
    c("v1", "v2"),
    agg_factor = 3L
  )
  ref_m <- purrr::imap(
    rcls_mean,
    \(rcl, nm) whep:::.hwsd_band_column(r, rcl, nm, agg_factor = 3L)
  ) |>
    purrr::reduce(dplyr::inner_join, by = c("lon", "lat")) |>
    tibble::as_tibble()
  testthat::expect_equal(fast_m, ref_m, tolerance = 0)
})

# ---- Offline invariants, edge cases, and mocked readers --------------------

testthat::test_that("HWSD map-unit derivations satisfy share-scaling, depth, gravel, and ratio invariants", {
  # Scale all component shares by 0.4 (unnormalized sum = 40) and by 0.8:
  # every weighted mean and dominant-class derivation is homogeneous of degree 0.
  soc_base <- .hwsd_soc_fixture()
  soc_scaled <- dplyr::mutate(soc_base, share = .data$share * 0.4)
  for (bd in c("measured", "reference")) {
    soc_a <- whep:::.derive_map_unit_soc(soc_base, bd)
    soc_b <- whep:::.derive_map_unit_soc(soc_scaled, bd)
    testthat::expect_equal(soc_b, soc_a, tolerance = 1e-12)

    mass_a <- whep:::.derive_map_unit_soil_mass(soc_base, bd)
    mass_b <- whep:::.derive_map_unit_soil_mass(soc_scaled, bd)
    testthat::expect_equal(mass_b, mass_a, tolerance = 1e-12)

    # Exact parity: soc_obs_mgc_ha in soil_mass matches .derive_map_unit_soc().
    joined <- dplyr::inner_join(
      soc_a,
      mass_a,
      by = "mu_global",
      suffix = c("_soc", "_mass")
    )
    testthat::expect_equal(nrow(joined), nrow(soc_a))
    testthat::expect_equal(
      joined$soc_obs_mgc_ha_mass,
      joined$soc_obs_mgc_ha_soc,
      tolerance = 1e-12
    )
    # Organic carbon cannot exceed fine-earth mass (t_oc <= 100%).
    testthat::expect_true(all(
      joined$soc_obs_mgc_ha_mass <= joined$soil_mass_mg_ha + 1e-12
    ))
    testthat::expect_true(all(joined$soil_mass_mg_ha >= 0))
    testthat::expect_true(all(joined$soc_obs_mgc_ha_mass >= 0))
  }

  # Depth linearity: scaling topsoil_depth_cm scales mass and SOC identically
  # while keeping the observed carbon fraction soc_obs_mgc_ha / soil_mass_mg_ha
  # strictly invariant (20 cm HWSD2 vs 30 cm HWSD v1.2).
  soc_20 <- dplyr::mutate(soc_base, topsoil_depth_cm = 20)
  m30 <- whep:::.derive_map_unit_soil_mass(soc_base, "measured")
  m20 <- whep:::.derive_map_unit_soil_mass(soc_20, "measured")
  testthat::expect_equal(
    m20$soil_mass_mg_ha / m30$soil_mass_mg_ha,
    rep(2 / 3, nrow(m30)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    m20$soc_obs_mgc_ha / m30$soc_obs_mgc_ha,
    rep(2 / 3, nrow(m30)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    m20$soc_obs_mgc_ha / m20$soil_mass_mg_ha,
    m30$soc_obs_mgc_ha / m30$soil_mass_mg_ha,
    tolerance = 1e-12
  )

  # Single-component identity: soc / soil_mass == t_oc / 100 for all gravel < 100.
  gravel_seq <- c(0, 15, 50, 90)
  grav_tbl <- tibble::tibble(
    mu_global = seq_along(gravel_seq),
    share = 100,
    t_oc = 2.4,
    t_bulk_density = 1.35,
    t_ref_bulk_density = 1.40,
    t_gravel = gravel_seq,
    topsoil_depth_cm = 30
  )
  grav_out <- whep:::.derive_map_unit_soil_mass(grav_tbl, "measured")
  testthat::expect_true(all(diff(grav_out$soil_mass_mg_ha) < 0))
  testthat::expect_true(all(diff(grav_out$soc_obs_mgc_ha) < 0))
  testthat::expect_equal(
    grav_out$soc_obs_mgc_ha / grav_out$soil_mass_mg_ha,
    rep(0.024, length(gravel_seq)),
    tolerance = 1e-12
  )

  # Clay convex hull and share-scaling invariance.
  clay_in <- tibble::tribble(
    ~mu_global, ~share, ~t_clay,
    1L,         70,     12,
    1L,         30,     48,
    2L,         40,     NA_real_,
    2L,         60,     33
  )
  clay_a <- whep:::.derive_map_unit_clay(clay_in)
  clay_b <- whep:::.derive_map_unit_clay(
    dplyr::mutate(clay_in, share = .data$share * 0.5)
  )
  testthat::expect_equal(clay_b, clay_a, tolerance = 1e-12)
  testthat::expect_true(all(clay_a$clay_pct >= 0 & clay_a$clay_pct <= 100))
  testthat::expect_gte(clay_a$clay_pct[clay_a$mu_global == 1L], 12)
  testthat::expect_lte(clay_a$clay_pct[clay_a$mu_global == 1L], 48)
  testthat::expect_equal(clay_a$clay_pct[clay_a$mu_global == 2L], 33)

  # Share-scaling invariance for dominant texture, pH, drainage, and FAO texture.
  attr_base <- .hwsd_attr_fixture()
  attr_sc <- dplyr::mutate(attr_base, share = .data$share * 0.25)
  testthat::expect_identical(
    whep:::.derive_dominant_texture(attr_sc),
    whep:::.derive_dominant_texture(attr_base)
  )
  testthat::expect_identical(
    whep:::.derive_dominant_soil(attr_sc),
    whep:::.derive_dominant_soil(attr_base)
  )
  cls_base <- .class_attr_fixture()
  cls_sc <- dplyr::mutate(cls_base, share = .data$share * 0.5)
  testthat::expect_identical(
    whep:::.derive_mu_drainage_class(cls_sc),
    whep:::.derive_mu_drainage_class(cls_base)
  )
  testthat::expect_identical(
    whep:::.derive_mu_texture_fao(cls_sc),
    whep:::.derive_mu_texture_fao(cls_base)
  )
})

testthat::test_that("hydraulic and modal count reconstructions satisfy bounds, homogeneity, and NA/0 parity", {
  classes <- whep:::.hwsd_texture_classes()
  coef <- whep::soil_hydraulic_by_texture

  # One pure row per USDA class plus two mixed rows.
  n_cls <- length(classes)
  mat <- diag(10, nrow = n_cls, ncol = n_cls)
  mix1 <- rep(0, n_cls)
  mix1[c(1L, n_cls)] <- c(3, 7)
  mix2 <- rep(1, n_cls)
  all_m <- rbind(mat, mix1, mix2)
  counts <- tibble::tibble(
    lon = -0.25 + (seq_len(nrow(all_m)) - 1L) * 0.5,
    lat = 0.25
  )
  for (j in seq_along(classes)) {
    counts[[paste0("n_", classes[[j]])]] <- all_m[, j]
  }

  hyd <- whep:::.hydraulic_from_class_counts(counts)
  # Physical water-retention ordering across every pure and mixed cell.
  testthat::expect_true(all(hyd$t_wilt > 0))
  testthat::expect_true(all(hyd$t_field > hyd$t_wilt))
  testthat::expect_true(all(hyd$porosity > hyd$t_field))
  testthat::expect_true(all(hyd$porosity < 1))
  testthat::expect_true(all(
    hyd$t_field >= round(min(coef$field_capacity), 2) &
      hyd$t_field <= round(max(coef$field_capacity), 2)
  ))
  testthat::expect_true(all(
    hyd$porosity >= round(min(coef$porosity), 2) &
      hyd$porosity <= round(max(coef$porosity), 2)
  ))

  # Homogeneity of degree 0: scaling pixel counts leaves outputs unchanged.
  counts_x7 <- counts
  for (cl in classes) {
    counts_x7[[paste0("n_", cl)]] <- counts_x7[[paste0("n_", cl)]] * 7
  }
  testthat::expect_identical(
    whep:::.hydraulic_from_class_counts(counts_x7),
    hyd
  )

  # NA counts in absent classes match explicit 0 counts identically.
  counts_na <- counts
  for (cl in classes) {
    col_nm <- paste0("n_", cl)
    counts_na[[col_nm]][counts_na[[col_nm]] == 0] <- NA_real_
  }
  testthat::expect_identical(
    whep:::.hydraulic_from_class_counts(counts_na),
    hyd
  )

  # Error branches: zero-pixel cell and missing count column.
  zero_row <- counts[1L, ]
  for (cl in classes) {
    zero_row[[paste0("n_", cl)]] <- 0
  }
  testthat::expect_error(
    whep:::.hydraulic_from_class_counts(zero_row),
    "no classified"
  )
  testthat::expect_error(
    whep:::.hydraulic_from_class_counts(
      dplyr::select(counts, -paste0("n_", classes[[1L]]))
    ),
    classes[[1L]]
  )

  # Modal class count scaling preserves winning class and tie marker.
  d_cls <- c("coarse", "medium", "fine", "organic")
  d_cnt <- tibble::tribble(
    ~lon, ~lat, ~n_coarse, ~n_medium, ~n_fine, ~n_organic,
    0.25, 0.25, 0,         4,         4,       NA_real_,
    0.75, 0.25, 1,         0,         5,       2
  )
  d_x5 <- dplyr::mutate(
    d_cnt,
    dplyr::across(dplyr::starts_with("n_"), \(v) v * 5)
  )
  m_base <- whep:::.modal_class_from_counts(d_cnt, d_cls, "cls", "m", "src")
  m_x5 <- whep:::.modal_class_from_counts(d_x5, d_cls, "cls", "m", "src")
  testthat::expect_identical(m_x5, m_base)
  testthat::expect_identical(m_base$cls, c("medium", "fine"))
  testthat::expect_identical(
    m_base$m,
    c("src;tied_dominant_class", "src")
  )
})

testthat::test_that("0-row, all-NA, single-row, and data.table attribute inputs return clean tibbles", {
  # 0-row inputs preserve exact schemas and leak no data.table selfref.
  empty_soc <- tibble::tibble(
    mu_global = integer(),
    share = numeric(),
    t_oc = numeric(),
    t_bulk_density = numeric(),
    t_ref_bulk_density = numeric(),
    t_gravel = numeric(),
    topsoil_depth_cm = numeric()
  )
  out_soc0 <- whep:::.derive_map_unit_soc(empty_soc, "measured")
  testthat::expect_identical(nrow(out_soc0), 0L)
  testthat::expect_identical(names(out_soc0), c("mu_global", "soc_obs_mgc_ha"))
  testthat::expect_null(attr(out_soc0, ".internal.selfref"))

  out_mass0 <- whep:::.derive_map_unit_soil_mass(empty_soc, "reference")
  testthat::expect_identical(nrow(out_mass0), 0L)
  testthat::expect_identical(
    names(out_mass0),
    c("mu_global", "soil_mass_mg_ha", "soc_obs_mgc_ha")
  )
  testthat::expect_null(attr(out_mass0, ".internal.selfref"))

  empty_clay <- tibble::tibble(
    mu_global = integer(),
    share = numeric(),
    t_clay = numeric()
  )
  out_clay0 <- whep:::.derive_map_unit_clay(empty_clay)
  testthat::expect_identical(nrow(out_clay0), 0L)
  testthat::expect_identical(names(out_clay0), c("mu_global", "clay_pct"))
  testthat::expect_null(attr(out_clay0, ".internal.selfref"))

  empty_ph <- .hwsd_attr_fixture()[0L, ]
  testthat::expect_identical(
    nrow(whep:::.derive_dominant_texture(empty_ph)),
    0L
  )
  testthat::expect_identical(nrow(whep:::.derive_dominant_soil(empty_ph)), 0L)

  empty_cls <- .class_attr_fixture()[0L, ]
  testthat::expect_identical(
    nrow(whep:::.derive_mu_drainage_class(empty_cls)),
    0L
  )
  testthat::expect_identical(
    nrow(whep:::.derive_mu_texture_fao(empty_cls)),
    0L
  )

  # 0-row count tables return exact 0-row schemas.
  tex_cls <- whep:::.hwsd_texture_classes()
  empty_cnt <- tibble::tibble(lon = numeric(), lat = numeric())
  for (cl in tex_cls) {
    empty_cnt[[paste0("n_", cl)]] <- numeric()
  }
  hyd0 <- whep:::.hydraulic_from_class_counts(empty_cnt)
  testthat::expect_identical(nrow(hyd0), 0L)
  testthat::expect_identical(
    names(hyd0),
    c("lon", "lat", "t_field", "t_wilt", "porosity")
  )
  mod0 <- whep:::.modal_class_from_counts(
    tibble::tibble(lon = numeric(), lat = numeric(), n_a = numeric()),
    "a",
    "cls",
    "m",
    "src"
  )
  testthat::expect_identical(nrow(mod0), 0L)
  testthat::expect_identical(names(mod0), c("lon", "lat", "cls", "m"))

  # All-NA attributes drop out cleanly without error.
  na_soc <- dplyr::mutate(
    .hwsd_soc_fixture(),
    t_bulk_density = NA_real_,
    t_ref_bulk_density = NA_real_
  )
  testthat::expect_identical(
    nrow(whep:::.derive_map_unit_soc(na_soc, "measured")),
    0L
  )
  testthat::expect_identical(
    nrow(whep:::.derive_map_unit_soil_mass(na_soc, "measured")),
    0L
  )
  # All-NA t_oc with valid bulk keeps soil_mass_mg_ha and stamps NA carbon.
  na_oc <- dplyr::mutate(.hwsd_soc_fixture(), t_oc = NA_real_)
  mass_na_oc <- whep:::.derive_map_unit_soil_mass(na_oc, "measured")
  testthat::expect_equal(nrow(mass_na_oc), 3L)
  testthat::expect_true(all(is.finite(mass_na_oc$soil_mass_mg_ha)))
  testthat::expect_true(all(is.na(mass_na_oc$soc_obs_mgc_ha)))

  na_ph <- dplyr::mutate(.hwsd_attr_fixture(), t_ph_h2o = NA_real_)
  testthat::expect_identical(nrow(whep:::.derive_dominant_soil(na_ph)), 0L)

  # data.table inputs produce identical tibbles to tibble inputs with no selfref.
  soc_tbl <- .hwsd_soc_fixture()
  soc_dt <- data.table::as.data.table(soc_tbl)
  res_soc_dt <- whep:::.derive_map_unit_soc(soc_dt, "measured")
  testthat::expect_identical(
    res_soc_dt,
    whep:::.derive_map_unit_soc(soc_tbl, "measured")
  )
  testthat::expect_s3_class(res_soc_dt, "tbl_df")
  testthat::expect_null(attr(res_soc_dt, ".internal.selfref"))

  res_mass_dt <- whep:::.derive_map_unit_soil_mass(soc_dt, "measured")
  testthat::expect_identical(
    res_mass_dt,
    whep:::.derive_map_unit_soil_mass(soc_tbl, "measured")
  )
  testthat::expect_null(attr(res_mass_dt, ".internal.selfref"))

  attr_tbl <- .hwsd_attr_fixture()
  attr_dt <- data.table::as.data.table(attr_tbl)
  testthat::expect_identical(
    whep:::.derive_dominant_soil(attr_dt),
    whep:::.derive_dominant_soil(attr_tbl)
  )
  testthat::expect_identical(
    whep:::.derive_dominant_texture(attr_dt),
    whep:::.derive_dominant_texture(attr_tbl)
  )

  cls_tbl <- .class_attr_fixture()
  cls_dt <- data.table::as.data.table(cls_tbl)
  testthat::expect_identical(
    whep:::.derive_mu_drainage_class(cls_dt),
    whep:::.derive_mu_drainage_class(cls_tbl)
  )
  testthat::expect_identical(
    whep:::.derive_mu_texture_fao(cls_dt),
    whep:::.derive_mu_texture_fao(cls_tbl)
  )
})

testthat::test_that("HWSD range, fraction, grid, and missing-file validation covers Inf and boundary guards", {
  # Inf and -Inf values abort with whep_hwsd_value.
  for (inf_val in c(Inf, -Inf)) {
    bad_soc <- .hwsd_soc_fixture()
    bad_soc$t_oc[1L] <- inf_val
    testthat::expect_error(
      whep:::.derive_map_unit_soc(bad_soc, "measured"),
      class = "whep_hwsd_value"
    )
    bad_clay <- tibble::tibble(mu_global = 1L, share = 100, t_clay = inf_val)
    testthat::expect_error(
      whep:::.derive_map_unit_clay(bad_clay),
      class = "whep_hwsd_value"
    )
    bad_ph <- .hwsd_attr_fixture()
    bad_ph$t_ph_h2o[1L] <- inf_val
    testthat::expect_error(
      whep:::.derive_dominant_soil(bad_ph),
      class = "whep_hwsd_value"
    )
  }

  # Inclusive pH endpoints (0 and 14) pass; outside fails.
  ph_edge <- tibble::tribble(
    ~mu_global, ~t_usda_tex, ~share, ~t_ph_h2o,
    1L,         7L,          100,    0,
    2L,         7L,          100,    14
  )
  testthat::expect_equal(
    whep:::.derive_dominant_soil(ph_edge)$t_ph_h2o,
    c(0, 14)
  )

  # .check_hwsd_fractions() rejects negative, >100, and Inf clay/sand.
  for (bad_pair in list(
    c(-0.1, 50),
    c(50, -0.1),
    c(0, 100.1),
    c(Inf, 0),
    c(0, Inf),
    c(60, 40.1)
  )) {
    bad_f <- tibble::tibble(t_clay = bad_pair[[1L]], t_sand = bad_pair[[2L]])
    testthat::expect_error(
      whep:::.check_hwsd_fractions(bad_f),
      class = "whep_hwsd_value"
    )
  }
  ok_f <- tibble::tibble(t_clay = c(0, 100, 35), t_sand = c(100, 0, 65))
  testthat::expect_identical(whep:::.check_hwsd_fractions(ok_f), ok_f)

  # .check_hwsd_grid() rejects empty grid, missing column, and off-grid lat.
  testthat::expect_error(
    whep:::.check_hwsd_grid(
      tibble::tibble(lon = numeric(), lat = numeric(), clay_pct = numeric()),
      "clay_pct",
      "empty grid"
    ),
    "no cells"
  )
  testthat::expect_error(
    whep:::.check_hwsd_grid(
      tibble::tibble(lon = 0.25, lat = 0.25),
      "clay_pct",
      "missing col"
    ),
    "clay_pct"
  )
  testthat::expect_error(
    whep:::.check_hwsd_grid(
      tibble::tibble(lon = 0.25, lat = 0.1, clay_pct = 20),
      "clay_pct",
      "bad lat"
    ),
    "not on"
  )

  # Missing hwsd_data.csv and missing hwsd.bil abort cleanly.
  empty_dir <- withr::local_tempdir()
  testthat::expect_error(
    whep:::.read_hwsd_attributes_local(empty_dir),
    "HWSD CSV not found"
  )
  testthat::expect_error(
    whep:::.aggregate_hwsd_multi(
      empty_dir,
      tibble::tibble(mu_global = 1L, t_ph_h2o = 6.5),
      target_res = 0.5
    ),
    "HWSD raster not found"
  )
})

testthat::test_that("read_hwsd_topsoil_soc and mass work end-to-end offline and handle empty rasters", {
  testthat::skip_if_not_installed("terra")
  testthat::skip_if_not_installed("pointblank")

  dir <- .write_hwsd_extract(withr::local_tempdir(), .hwsd_soc_fixture())
  # Uniform map unit 1 everywhere on the 2x2 degree raster (16 half-degree cells).
  .write_hwsd_raster(dir, rep(1L, 144L))

  soc_m <- whep::read_hwsd_topsoil_soc(
    hwsd_dir = dir,
    bulk_density = "measured"
  )
  soc_r <- whep::read_hwsd_topsoil_soc(
    hwsd_dir = dir,
    bulk_density = "reference"
  )
  mass_m <- whep::read_hwsd_topsoil_mass(
    hwsd_dir = dir,
    bulk_density = "measured"
  )

  testthat::expect_equal(nrow(soc_m), 16L)
  testthat::expect_equal(nrow(mass_m), 16L)
  testthat::expect_true(all(soc_m$method_soc_obs == "measured"))
  testthat::expect_true(all(soc_r$method_soc_obs == "reference"))
  testthat::expect_true(all(mass_m$method_soil_mass == "measured"))
  testthat::expect_equal(mass_m$soc_obs_mgc_ha, soc_m$soc_obs_mgc_ha)

  expected_mass <- 0.75 * (1.30 * 30 * 100 * 0.9) + 0.25 * (1.20 * 30 * 100)
  expected_soc <- 0.75 * (1.0 * 1.30 * 30 * 0.9) + 0.25 * (2.0 * 1.20 * 30)
  testthat::expect_equal(
    mass_m$soil_mass_mg_ha,
    rep(expected_mass, 16L),
    tolerance = 0.01
  )
  testthat::expect_equal(
    mass_m$soc_obs_mgc_ha,
    rep(expected_soc, 16L),
    tolerance = 0.01
  )
  # Reference density (1.40) exceeds measured (1.30/1.20) on unit 1.
  testthat::expect_true(all(soc_r$soc_obs_mgc_ha > soc_m$soc_obs_mgc_ha))

  # Target-grid cropping returns only cells inside the padded target bbox.
  sub_target <- tibble::tibble(lon = c(-0.25, 0.25), lat = c(-0.25, 0.25))
  soc_sub <- whep::read_hwsd_topsoil_soc(
    hwsd_dir = dir,
    data = list(cell_polity = sub_target)
  )
  testthat::expect_equal(nrow(soc_sub), 4L)
  testthat::expect_setequal(unique(soc_sub$lon), c(-0.25, 0.25))
  testthat::expect_setequal(unique(soc_sub$lat), c(-0.25, 0.25))

  # A raster whose map units have no matching attributes aborts and never caches.
  cache_dir <- withr::local_tempdir()
  withr::local_envvar(WHEP_HWSD_CACHE_DIR = cache_dir)
  dir_empty <- .write_hwsd_extract(withr::local_tempdir(), .hwsd_soc_fixture())
  .write_hwsd_raster(dir_empty, rep(999L, 144L))
  testthat::expect_error(
    whep::read_hwsd_topsoil_soc(hwsd_dir = dir_empty),
    "produced no cells"
  )
  testthat::expect_length(list.files(cache_dir), 0L)

  # High map-unit ID (> 500000L) exercises non-LUT match() fallback identically.
  hi_soc <- dplyr::mutate(
    .hwsd_soc_fixture(),
    mu_global = .data$mu_global + 600000L
  )
  dir_hi <- .write_hwsd_extract(withr::local_tempdir(), hi_soc)
  .write_hwsd_raster(dir_hi, rep(600001L, 144L))
  soc_hi <- whep::read_hwsd_topsoil_soc(hwsd_dir = dir_hi)
  testthat::expect_equal(soc_hi$soc_obs_mgc_ha, soc_m$soc_obs_mgc_ha)
})

testthat::test_that("HWSD resolution precedence, mocked pin errors, cache-key invariance, and gapfill edge paths hold", {
  # Explicit data_grid short-circuits both pin and local archive.
  classes <- whep:::.hwsd_texture_classes()
  cnt <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in classes) {
    cnt[[paste0("n_", cl)]] <- if (cl == "loam") 5 else 0
  }
  state <- new.env(parent = emptyenv())
  state$pin_calls <- 0L
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      state$pin_calls <- state$pin_calls + 1L
      stop("pin must not be called")
    },
    .package = "whep"
  )
  out_data <- whep::read_soil_hydraulic(data = list(texture_counts = cnt))
  testthat::expect_identical(state$pin_calls, 0L)
  testthat::expect_equal(out_data$t_field, 0.29)

  # Invalid source arg aborts; combining hwsd_dir + source = "pin" aborts.
  testthat::expect_error(
    whep::read_soil_hydraulic(source = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::read_soil_drainage(hwsd_dir = "x", source = "pin"),
    "cannot be combined"
  )
  testthat::expect_error(
    whep::read_soil_texture_fao(hwsd_dir = "x", source = "pin"),
    "cannot be combined"
  )

  # Failed pin read reports both alias and local fallback instruction.
  withr::local_envvar(WHEP_HWSD_DIR = "")
  testthat::expect_error(
    whep::read_soil_hydraulic(source = "pin"),
    "hwsd-texture-class-grid"
  )
  testthat::expect_error(
    whep::read_soil_hydraulic(source = "pin"),
    "WHEP_HWSD_DIR"
  )

  # source = "auto" with WHEP_HWSD_DIR set informs and still reads the pin.
  withr::local_envvar(WHEP_HWSD_DIR = withr::local_tempdir())
  testthat::local_mocked_bindings(
    whep_read_file = function(...) cnt,
    .package = "whep"
  )
  testthat::expect_message(
    out_auto <- whep::read_soil_hydraulic(),
    "WHEP_HWSD_DIR"
  )
  testthat::expect_equal(out_auto$t_field, 0.29)

  # Cache key invariance to target_grid row order, duplicate coords, extra cols,
  # and sensitivity to `reduce`.
  bil <- .fake_hwsd()
  tg_a <- tibble::tibble(lon = c(0.25, 0.75), lat = c(1.25, 1.75))
  tg_b <- tibble::tibble(
    lon = c(0.75, 0.25, 0.75),
    lat = c(1.75, 1.25, 1.75),
    polity_code = c("AAA", "BBB", "CCC")
  )
  mu_ex <- tibble::tibble(mu_global = c(1L, 2L), t_field = c(0.3, 0.4))
  k_a <- whep:::.hwsd_cache_key(
    bil,
    0.5,
    c(t_field = "t_field"),
    tg_a,
    mu_ex,
    reduce = "mean"
  )
  k_b <- whep:::.hwsd_cache_key(
    bil,
    0.5,
    c(t_field = "t_field"),
    tg_b,
    mu_ex,
    reduce = "mean"
  )
  k_c <- whep:::.hwsd_cache_key(
    bil,
    0.5,
    c(t_field = "t_field"),
    tg_a,
    mu_ex,
    reduce = "counts"
  )
  testthat::expect_identical(k_a, k_b)
  testthat::expect_false(identical(k_a, k_c))

  # Gapfill idempotency, empty/zero-search/far-ring/duplicate-source scan parity,
  # and restricted provenance propagation from either input.
  soil <- tibble::tribble(
    ~lon, ~lat, ~soil_ph,
    0.25, 0.25, 6.2
  )
  cg <- tibble::tribble(
    ~lon, ~lat,
    0.25, 0.25,
    0.75, 0.25,
    7.75, 0.25
  )
  gf1 <- suppressMessages(whep:::.gapfill_soil(soil, cg, max_search = 20L))
  gf2 <- suppressMessages(whep:::.gapfill_soil(gf1, cg, max_search = 20L))
  testthat::expect_identical(gf2, gf1)
  # Ring 15 (> 12 lattice cap) still fills via scan handoff to 6.2.
  testthat::expect_equal(gf1$soil_ph[gf1$lon == 7.75], 6.2)

  # max_search = 0L, 0 missing cells, 0 source cells, and all-NA coords.
  fb <- c(soil_ph = 7.0)
  testthat::expect_equal(
    whep:::.fill_soil_cells_multi(
      0.75,
      0.25,
      0.25,
      0.25,
      list(soil_ph = 5.5),
      max_search = 0L,
      fallbacks = fb
    )$soil_ph,
    7.0
  )
  testthat::expect_equal(
    whep:::.fill_soil_cells_multi(
      numeric(),
      numeric(),
      0.25,
      0.25,
      list(soil_ph = 5.5),
      max_search = 10L,
      fallbacks = fb
    )$soil_ph,
    numeric()
  )
  testthat::expect_equal(
    whep:::.fill_soil_cells_multi(
      0.75,
      0.25,
      numeric(),
      numeric(),
      list(soil_ph = numeric()),
      max_search = 10L,
      fallbacks = fb
    )$soil_ph,
    7.0
  )
  testthat::expect_equal(
    whep:::.fill_soil_cells_multi(
      NA_real_,
      0.25,
      0.25,
      0.25,
      list(soil_ph = 5.5),
      max_search = 10L,
      fallbacks = fb
    )$soil_ph,
    7.0
  )
  # Duplicate source coords trigger scan fallback cleanly.
  dup_s <- whep:::.fill_soil_cells_multi(
    0.75,
    0.25,
    c(0.25, 0.25),
    c(0.25, 0.25),
    list(soil_ph = c(5.0, 7.0)),
    max_search = 5L,
    fallbacks = fb
  )
  testthat::expect_equal(dup_s$soil_ph, 6.0)

  # Restricted provenance propagates from country_grid or soil_grid and from
  # texture/FAO derivation helpers.
  cg_r <- whep::whep_carry_access(dplyr::mutate(cg, data_access = "restricted"))
  cg_r$data_access <- NULL
  gf_r <- suppressMessages(whep:::.gapfill_soil(soil, cg_r))
  testthat::expect_identical(whep::whep_data_access(gf_r), "restricted")

  hyd_in <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    t_field = 0.29,
    t_wilt = 0.14,
    porosity = 0.43
  )
  gfh_r <- suppressMessages(whep:::.gapfill_soil_hydraulic(hyd_in, cg_r))
  testthat::expect_identical(whep::whep_data_access(gfh_r), "restricted")

  cls_r <- whep::whep_carry_access(
    dplyr::mutate(.class_attr_fixture(), data_access = "restricted")
  )
  cls_r$data_access <- NULL
  testthat::expect_identical(
    whep::whep_data_access(whep:::.derive_mu_texture_fao(cls_r)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.derive_dominant_texture(cls_r)),
    "restricted"
  )
})

testthat::test_that(".check_hwsd_grid handles negative-side tolerance and non-finite coords (H1)", {
  # Within 1e-6 on the negative side of a 0.5-degree centre must pass.
  near_neg <- tibble::tibble(
    lon = c(0.25 - 1e-12, -0.25 - 1e-12),
    lat = c(0.25 - 1e-12, -0.25 - 1e-12),
    clay_pct = c(20, 30)
  )
  checked <- whep:::.check_hwsd_grid(near_neg, "clay_pct", "near_neg")
  testthat::expect_s3_class(checked, "tbl_df")
  testthat::expect_identical(nrow(checked), 2L)

  # Outside 1e-6 on the negative side must still abort as off-grid.
  off_neg <- tibble::tibble(lon = 0.25 - 2e-6, lat = 0.25, clay_pct = 20)
  testthat::expect_error(
    whep:::.check_hwsd_grid(off_neg, "clay_pct", "off_neg"),
    "degree centres",
    class = "rlang_error"
  )

  # NA, Inf, and NaN coordinates abort cleanly via cli, not base-R if(any(NA)).
  for (bad_v in c(NA_real_, Inf, -Inf, NaN)) {
    bad_lon <- tibble::tibble(lon = bad_v, lat = 0.25, clay_pct = 20)
    bad_lat <- tibble::tibble(lon = 0.25, lat = bad_v, clay_pct = 20)
    testthat::expect_error(
      whep:::.check_hwsd_grid(bad_lon, "clay_pct", "bad_lon"),
      "non-finite",
      class = "rlang_error"
    )
    testthat::expect_error(
      whep:::.check_hwsd_grid(bad_lat, "clay_pct", "bad_lat"),
      "non-finite",
      class = "rlang_error"
    )
  }
})

testthat::test_that("HWSD readers and helpers accept data.table inputs cleanly (H2)", {
  tex_cls <- whep:::.hwsd_texture_classes()
  tex_tbl <- tibble::tibble(lon = c(0.25, 0.75), lat = c(0.25, 0.25))
  for (cl in tex_cls) {
    tex_tbl[[paste0("n_", cl)]] <- if (cl == "sand") c(4, 2) else c(0, 1)
  }
  tex_dt <- data.table::as.data.table(tex_tbl)
  cg_tbl <- tibble::tibble(lon = c(0.25, 0.75, 1.25), lat = c(0.25, 0.25, 0.25))
  cg_dt <- data.table::as.data.table(cg_tbl)

  hyd_tbl <- suppressMessages(whep::read_soil_hydraulic(
    data = list(texture_counts = tex_tbl, cell_polity = cg_tbl)
  ))
  hyd_dt <- suppressMessages(whep::read_soil_hydraulic(
    data = list(texture_counts = tex_dt, cell_polity = cg_dt)
  ))
  testthat::expect_identical(hyd_dt, hyd_tbl)
  testthat::expect_null(attr(hyd_dt, ".internal.selfref"))

  dr_cls <- whep:::.hwsd_drainage_classes()
  dr_tbl <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in dr_cls) {
    dr_tbl[[paste0("n_", cl)]] <- if (cl == "well_drained") 5 else 0
  }
  dr_dt <- data.table::as.data.table(dr_tbl)
  testthat::expect_identical(
    whep::read_soil_drainage(data = list(drainage_counts = dr_dt)),
    whep::read_soil_drainage(data = list(drainage_counts = dr_tbl))
  )

  fao_cls <- whep:::.hwsd_texture_fao_classes()
  fao_tbl <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in fao_cls) {
    fao_tbl[[paste0("n_", cl)]] <- if (cl == "coarse") 5 else 0
  }
  fao_dt <- data.table::as.data.table(fao_tbl)
  testthat::expect_identical(
    whep::read_soil_texture_fao(data = list(texture_fao_counts = fao_dt)),
    whep::read_soil_texture_fao(data = list(texture_fao_counts = fao_tbl))
  )

  ph_tbl <- tibble::tibble(lon = 0.25, lat = 0.25, soil_ph = 6.4)
  ph_dt <- data.table::as.data.table(ph_tbl)
  checked_dt <- whep:::.check_hwsd_grid(ph_dt, "soil_ph", "ph_dt")
  testthat::expect_identical(checked_dt, ph_tbl)
  testthat::expect_null(attr(checked_dt, ".internal.selfref"))

  gf_tbl <- suppressMessages(whep:::.gapfill_soil(ph_tbl, cg_tbl))
  gf_dt <- suppressMessages(whep:::.gapfill_soil(ph_dt, cg_dt))
  testthat::expect_identical(gf_dt, gf_tbl)
  testthat::expect_null(attr(gf_dt, ".internal.selfref"))

  fake_bil <- .fake_hwsd()
  mu_tbl <- tibble::tibble(mu_global = 1L, t_ph_h2o = 6.5)
  testthat::expect_identical(
    whep:::.hwsd_cache_key(
      fake_bil,
      0.5,
      c(soil_ph = "t_ph_h2o"),
      cg_dt,
      mu_tbl
    ),
    whep:::.hwsd_cache_key(
      fake_bil,
      0.5,
      c(soil_ph = "t_ph_h2o"),
      cg_tbl,
      mu_tbl
    )
  )

  if (requireNamespace("terra", quietly = TRUE)) {
    withr::local_envvar(WHEP_HWSD_CACHE_DIR = withr::local_tempdir())
    rdir <- withr::local_tempdir()
    .write_hwsd_raster(rdir, rep(1L, 144L))
    mu_dt <- data.table::data.table(mu_global = 1L, t_ph_h2o = 6.5)
    agg_dt <- whep:::.aggregate_hwsd_multi(
      rdir,
      mu_dt,
      target_res = 0.5,
      cols = c(soil_ph = "t_ph_h2o")
    )
    testthat::expect_s3_class(agg_dt, "tbl_df")
    testthat::expect_equal(agg_dt$soil_ph, rep(6.5, 16L))
  }
})

testthat::test_that("HWSD count helpers reject negative, Inf, and NaN pixel counts (H3)", {
  tex_cls <- whep:::.hwsd_texture_classes()
  mk_tex <- function(sand_v, clay_v) {
    tbl <- tibble::tibble(lon = 0.25, lat = 0.25)
    for (cl in tex_cls) {
      tbl[[paste0("n_", cl)]] <- switch(cl, sand = sand_v, clay = clay_v, 0)
    }
    tbl
  }
  for (bad in list(c(10, -9), c(Inf, 0), c(-Inf, 10), c(NaN, 5))) {
    testthat::expect_error(
      whep:::.hydraulic_from_class_counts(mk_tex(bad[[1L]], bad[[2L]])),
      class = "whep_hwsd_value"
    )
  }

  dr_cls <- whep:::.hwsd_drainage_classes()
  mk_dr <- function(v1, v2) {
    tbl <- tibble::tibble(lon = 0.25, lat = 0.25)
    for (cl in dr_cls) {
      tbl[[paste0("n_", cl)]] <- switch(
        cl,
        well_drained = v1,
        poorly_drained = v2,
        0
      )
    }
    tbl
  }
  for (bad in list(c(10, -9), c(Inf, 0), c(NaN, 5))) {
    testthat::expect_error(
      whep:::.modal_class_from_counts(
        mk_dr(bad[[1L]], bad[[2L]]),
        dr_cls,
        "soil_drainage_class",
        "method_soil_drainage",
        "hwsd_v1.2_drainage_code"
      ),
      class = "whep_hwsd_value"
    )
  }
})

testthat::test_that("HWSD count-to-value readers preserve restricted provenance (H4)", {
  mark_restricted <- function(tbl) {
    out <- whep::whep_carry_access(
      dplyr::mutate(tbl, data_access = "restricted")
    )
    out$data_access <- NULL
    out
  }

  tex_tbl <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in whep:::.hwsd_texture_classes()) {
    tex_tbl[[paste0("n_", cl)]] <- if (cl == "sand") 4 else 0
  }
  tex_r <- mark_restricted(tex_tbl)
  testthat::expect_identical(
    whep::whep_data_access(whep:::.hydraulic_from_class_counts(tex_r)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep::read_soil_hydraulic(data = list(texture_counts = tex_r))
    ),
    "restricted"
  )

  dr_tbl <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in whep:::.hwsd_drainage_classes()) {
    dr_tbl[[paste0("n_", cl)]] <- if (cl == "well_drained") 4 else 0
  }
  dr_r <- mark_restricted(dr_tbl)
  testthat::expect_identical(
    whep::whep_data_access(
      whep::read_soil_drainage(data = list(drainage_counts = dr_r))
    ),
    "restricted"
  )

  fao_tbl <- tibble::tibble(lon = 0.25, lat = 0.25)
  for (cl in whep:::.hwsd_texture_fao_classes()) {
    fao_tbl[[paste0("n_", cl)]] <- if (cl == "coarse") 4 else 0
  }
  fao_r <- mark_restricted(fao_tbl)
  testthat::expect_identical(
    whep::whep_data_access(
      whep::read_soil_texture_fao(data = list(texture_fao_counts = fao_r))
    ),
    "restricted"
  )
})

testthat::test_that(".hwsd_agg_factor aborts cleanly on non-positive, non-finite, or overflowing ratios (H5)", {
  bad_pairs <- list(
    c(0.5, 0),
    c(0.5, -0.5),
    c(0.5, NA_real_),
    c(0.5, NaN),
    c(0.5, Inf),
    c(NA_real_, 0.5),
    c(0, 0.5),
    c(Inf, 0.5),
    c(1, 1e-12)
  )
  for (pair in bad_pairs) {
    testthat::expect_error(
      whep:::.hwsd_agg_factor(pair[[1L]], pair[[2L]]),
      class = "rlang_error"
    )
  }
})

testthat::test_that(".hwsd_crop_to_target handles 0-row target_grid without warnings (H6)", {
  grid <- tibble::tibble(lon = 0.25, lat = 0.25, clay_pct = 20)
  grid_r <- whep::whep_carry_access(
    dplyr::mutate(grid, data_access = "restricted")
  )
  grid_r$data_access <- NULL
  empty_target <- tibble::tibble(lon = numeric(), lat = numeric())

  cropped <- testthat::expect_no_warning(
    whep:::.hwsd_crop_to_target(grid_r, empty_target)
  )
  testthat::expect_s3_class(cropped, "tbl_df")
  testthat::expect_identical(nrow(cropped), 0L)
  testthat::expect_identical(names(cropped), names(grid_r))
  testthat::expect_identical(whep::whep_data_access(cropped), "restricted")

  bad_inf <- tibble::tibble(lon = Inf, lat = 0.25)
  testthat::expect_error(
    whep:::.hwsd_crop_to_target(grid, bad_inf),
    class = "rlang_error"
  )
})

testthat::test_that(".fill_soil_cells_multi validates max_search and ignores NA source values (H8)", {
  for (bad_ms in list(NA_integer_, NA_real_, Inf, -Inf, NaN, "10")) {
    testthat::expect_error(
      whep:::.fill_soil_cells_multi(
        0.75,
        0.25,
        0.25,
        0.25,
        list(a = 6),
        max_search = bad_ms,
        fallbacks = c(a = 7)
      ),
      class = "rlang_error"
    )
  }

  # Large finite max_search > .Machine$integer.max runs cleanly without warning.
  big_res <- testthat::expect_no_warning(
    whep:::.fill_soil_cells_multi(
      0.75,
      0.25,
      0.25,
      0.25,
      list(a = 6),
      max_search = 3e9,
      fallbacks = c(a = 7)
    )
  )
  testthat::expect_equal(big_res$a, 6)

  # NA source cell does not poison valid neighbor in the same ring.
  res_one <- whep:::.fill_soil_cells_multi(
    0.75,
    0.25,
    c(0.25, 1.25),
    c(0.25, 0.25),
    list(a = c(6, NA_real_)),
    max_search = 10L,
    fallbacks = c(a = 7)
  )
  testthat::expect_equal(res_one$a, 6)

  # Multi-column: NA in column a does not exclude cell 2 from column b.
  res_two <- whep:::.fill_soil_cells_multi(
    0.75,
    0.25,
    c(0.25, 1.25),
    c(0.25, 0.25),
    list(a = c(6, NA_real_), b = c(1, 3)),
    max_search = 10L,
    fallbacks = c(a = 7, b = 9)
  )
  testthat::expect_equal(res_two$a, 6)
  testthat::expect_equal(res_two$b, 2)

  # All-NA source column falls back cleanly.
  res_all_na <- whep:::.fill_soil_cells_multi(
    0.75,
    0.25,
    c(0.25, 1.25),
    c(0.25, 0.25),
    list(a = c(NA_real_, NA_real_)),
    max_search = 10L,
    fallbacks = c(a = 7)
  )
  testthat::expect_equal(res_all_na$a, 7)
})
