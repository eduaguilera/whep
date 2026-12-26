# Natural-land soil cover from LPJmL foliar projective cover.

# Monthly drivers for two cells, warm enough that the RothC temperature term
# is well away from its floor, so a cover change shows up in the modifier.
.fpc_drivers <- function() {
  tidyr::expand_grid(
    lon = c(-0.25, 12.25),
    lat = 5.25,
    area_code = 1L,
    year = 2010L,
    month = 1:12
  ) |>
    dplyr::mutate(
      temp_c = 22,
      precip_mm = 90,
      pet_mm = 80,
      clay_pct = 25,
      water_minus_pet_mm = precip_mm - pet_mm
    )
}

testthat::test_that("read_lpjml_natural_cover example is self-contained", {
  out <- whep::read_lpjml_natural_cover(example = TRUE)

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(
    out,
    columns = c("lon", "lat", "year", "natural_stand_frac", "natural_cover")
  )
  pointblank::expect_col_vals_between(
    out,
    columns = "natural_cover",
    left = 0,
    right = 1
  )
})

testthat::test_that(".fpc_year_index refuses a year the file cannot hold", {
  # Reading whatever sits at an out-of-range offset is the failure mode that
  # made a 1750 start silently run on 1851 land use in LPJmL itself.
  testthat::expect_equal(whep:::.fpc_year_index(NULL, 1901L, 3L), 1:3)
  testthat::expect_equal(whep:::.fpc_year_index(1902L, 1901L, 3L), 2L)
  testthat::expect_error(
    whep:::.fpc_year_index(1899L, 1901L, 3L),
    "outside"
  )
  testthat::expect_error(
    whep:::.fpc_year_index(1950L, 1901L, 3L),
    "outside"
  )
})

testthat::test_that("a NULL cover layer leaves every class on the curve", {
  prepared <- whep:::.cb_attach_soil_cover(
    .fpc_drivers(),
    c("cropland", "grassland", "natural")
  )
  with_null <- whep:::.cb_attach_soil_cover(
    .fpc_drivers(),
    c("cropland", "grassland", "natural"),
    natural_cover = NULL
  )
  testthat::expect_identical(prepared, with_null)

  # And the curve really is a constant for natural land, which is the thing
  # being replaced.
  nat <- prepared[prepared$land_use == "natural", ]
  testthat::expect_length(unique(nat$soil_cover), 1L)
})

testthat::test_that("a supplied layer replaces natural cover only", {
  cover <- tibble::tribble(
    ~lon, ~lat, ~year, ~natural_cover,
    -0.25, 5.25, 2010L, 0.99,
    12.25, 5.25, 2010L, 0.04
  )
  classes <- c("cropland", "grassland", "natural")
  base <- whep:::.cb_attach_soil_cover(.fpc_drivers(), classes)
  out <- whep:::.cb_attach_soil_cover(.fpc_drivers(), classes, cover)

  nat <- out[out$land_use == "natural", ]
  testthat::expect_setequal(unique(nat$soil_cover), c(0.99, 0.04))

  # Cropland and managed grassland must be untouched: fpc.nc carries the
  # natural stand only, so there is no measured cover for them.
  for (cl in c("cropland", "grassland")) {
    testthat::expect_equal(
      out$soil_cover[out$land_use == cl],
      base$soil_cover[base$land_use == cl]
    )
  }
})

testthat::test_that("a cell missing from the layer keeps the curve value", {
  # A partial layer is an ordinary state; it must not blank the cells it
  # does not cover.
  cover <- tibble::tribble(
    ~lon, ~lat, ~year, ~natural_cover,
    -0.25, 5.25, 2010L, 0.99
  )
  classes <- c("natural")
  base <- whep:::.cb_attach_soil_cover(.fpc_drivers(), classes)
  out <- whep:::.cb_attach_soil_cover(.fpc_drivers(), classes, cover)

  testthat::expect_true(all(out$soil_cover[out$lon == -0.25] == 0.99))
  testthat::expect_equal(
    out$soil_cover[out$lon == 12.25],
    base$soil_cover[base$lon == 12.25]
  )
})

testthat::test_that("bare natural land decomposes faster than the constant", {
  # The whole point: 0.6 + 0.4 * (1 - cover) sends a near-bare cell from
  # 0.66 to ~1.00, so the modifier RISES and equilibrium carbon - which
  # scales as 1 / modifier - falls.
  keys <- c("lon", "lat", "area_code", "year", "land_use")
  bare <- tibble::tribble(
    ~lon, ~lat, ~year, ~natural_cover,
    -0.25, 5.25, 2010L, 0.02,
    12.25, 5.25, 2010L, 0.02
  )
  curve_mod <- whep:::.cb_rothc_modifier_vectorised(
    whep:::.cb_attach_soil_cover(.fpc_drivers(), "natural"),
    "hsoc",
    keys
  )
  bare_mod <- whep:::.cb_rothc_modifier_vectorised(
    whep:::.cb_attach_soil_cover(.fpc_drivers(), "natural", bare),
    "hsoc",
    keys
  )
  testthat::expect_true(
    all(bare_mod$climate_modifier > curve_mod$climate_modifier)
  )

  # A fully vegetated cell goes the other way.
  full <- dplyr::mutate(bare, natural_cover = 1)
  full_mod <- whep:::.cb_rothc_modifier_vectorised(
    whep:::.cb_attach_soil_cover(.fpc_drivers(), "natural", full),
    "hsoc",
    keys
  )
  testthat::expect_true(
    all(full_mod$climate_modifier < curve_mod$climate_modifier)
  )
})

testthat::test_that("a cover layer missing its columns is named", {
  testthat::expect_error(
    whep:::.cb_attach_soil_cover(
      .fpc_drivers(),
      "natural",
      tibble::tibble(lon = 1, lat = 2)
    ),
    "natural_cover"
  )
})

# ---- the grid must not expand on a real read -------------------------------

# This reader had the same latent defect as the litterfall one: inside
# `tibble()`, `each = length(lon)` resolved to the lon COLUMN rather than the
# axis, so a 720x277 read tried to build 55 million rows. Every existing test
# here injects a tibble and so never touched the NetCDF path that has the bug.
.write_fpc_nc <- function(path, nlon, nlat, nband, nyear) {
  testthat::skip_if_not_installed("ncdf4")
  lon <- ncdf4::ncdim_def("lon", "degrees_east", seq_len(nlon) - 0.25)
  lat <- ncdf4::ncdim_def("lat", "degrees_north", seq_len(nlat) - 0.25)
  pft <- ncdf4::ncdim_def("pft", "", seq_len(nband))
  nch <- ncdf4::ncdim_def("nchar", "", seq_len(8))
  tm <- ncdf4::ncdim_def("time", "years", seq_len(nyear), unlim = TRUE)
  v <- ncdf4::ncvar_def("FPC", "-", list(lon, lat, pft, tm), -9999)
  nm <- ncdf4::ncvar_def("NamePFT", "", list(nch, pft), prec = "char")
  nc <- ncdf4::nc_create(path, list(v, nm))
  on.exit(ncdf4::nc_close(nc))
  # Band 1 is the stand fraction; the rest are PFT covers summing under 1.
  a <- array(0.2, c(nlon, nlat, nband, nyear))
  a[,, 1, ] <- 0.5
  ncdf4::ncvar_put(nc, v, a)
  ncdf4::ncvar_put(nc, nm, c("stand", paste0("pft", seq_len(nband - 1))))
}

testthat::test_that("a real fpc read returns nlon * nlat rows per year", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  .write_fpc_nc(
    file.path(dir, "fpc.nc"),
    nlon = 5,
    nlat = 3,
    nband = 4,
    nyear = 2
  )

  x <- whep::read_lpjml_natural_cover(
    run_dir = dir,
    years = 1901L,
    first_year = 1901L
  )
  testthat::expect_identical(nrow(x), 15L)
  testthat::expect_identical(sort(unique(x$lat)), c(0.75, 1.75, 2.75))
  # Band 1 is the stand fraction, never part of the cover.
  testthat::expect_true(all(x$natural_stand_frac == 0.5))
  # Three PFT bands at 0.2 each; float32 storage costs the last digits.
  testthat::expect_equal(unique(x$natural_cover), 0.6, tolerance = 1e-6)

  both <- whep::read_lpjml_natural_cover(run_dir = dir, first_year = 1901L)
  testthat::expect_identical(nrow(both), 30L)
})

testthat::test_that("coexisting PFTs cannot push cover above 1", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  # Eight PFT bands at 0.2 sum to 1.6 before the cap.
  .write_fpc_nc(
    file.path(dir, "fpc.nc"),
    nlon = 2,
    nlat = 2,
    nband = 9,
    nyear = 1
  )
  x <- whep::read_lpjml_natural_cover(run_dir = dir, first_year = 1901L)
  testthat::expect_true(all(x$natural_cover == 1))
})

# ---- mechanical invariant & edge-case regressions ---------------------------

testthat::test_that("1D spatial grids and 2-band fpc files do not crash", {
  testthat::skip_if_not_installed("ncdf4")
  for (shape in list(c(1L, 1L, 2L), c(1L, 3L, 4L), c(3L, 1L, 2L))) {
    dir <- withr::local_tempdir()
    .write_fpc_nc(
      file.path(dir, "fpc.nc"),
      nlon = shape[1L],
      nlat = shape[2L],
      nband = shape[3L],
      nyear = 2L
    )
    out <- whep::read_lpjml_natural_cover(run_dir = dir, first_year = 1901L)
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_identical(
      nrow(out),
      as.integer(shape[1L] * shape[2L] * 2L)
    )
    testthat::expect_null(dim(out$lon))
    testthat::expect_null(dim(out$lat))
    testthat::expect_true(all(out$natural_stand_frac == 0.5))
    testthat::expect_equal(
      unique(out$natural_cover),
      min(0.2 * (shape[3L] - 1L), 1),
      tolerance = 1e-6
    )
  }
})

testthat::test_that("empty years and all-ocean fpc return typed 5-col tibble", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  .write_fpc_nc(
    file.path(dir, "fpc.nc"),
    nlon = 2L,
    nlat = 2L,
    nband = 3L,
    nyear = 2L
  )
  empty_yr <- whep::read_lpjml_natural_cover(
    run_dir = dir,
    years = integer(0),
    first_year = 1901L
  )
  testthat::expect_s3_class(empty_yr, "tbl_df")
  testthat::expect_identical(nrow(empty_yr), 0L)
  testthat::expect_identical(
    names(empty_yr),
    c("lon", "lat", "year", "natural_stand_frac", "natural_cover")
  )
  testthat::expect_identical(
    vapply(empty_yr, typeof, character(1L)),
    c(
      lon = "double",
      lat = "double",
      year = "integer",
      natural_stand_frac = "double",
      natural_cover = "double"
    )
  )

  # All-ocean (all fill values) returns the same typed 0-row tibble.
  dir_oc <- withr::local_tempdir()
  lon <- ncdf4::ncdim_def("lon", "degrees_east", c(0.75, 1.75))
  lat <- ncdf4::ncdim_def("lat", "degrees_north", c(0.75, 1.75))
  pft <- ncdf4::ncdim_def("pft", "", 1:2)
  nch <- ncdf4::ncdim_def("nchar", "", 1:8)
  tm <- ncdf4::ncdim_def("time", "days since 1901-01-01", 0, unlim = TRUE)
  v <- ncdf4::ncvar_def("FPC", "-", list(lon, lat, pft, tm), -9999)
  nm <- ncdf4::ncvar_def("NamePFT", "", list(nch, pft), prec = "char")
  nc <- ncdf4::nc_create(file.path(dir_oc, "fpc.nc"), list(v, nm))
  ncdf4::ncvar_put(nc, v, array(-9999, c(2L, 2L, 2L, 1L)))
  ncdf4::ncvar_put(nc, nm, c("stand", "pft1"))
  ncdf4::nc_close(nc)
  out_oc <- whep::read_lpjml_natural_cover(run_dir = dir_oc)
  testthat::expect_s3_class(out_oc, "tbl_df")
  testthat::expect_identical(nrow(out_oc), 0L)
  testthat::expect_identical(
    names(out_oc),
    c("lon", "lat", "year", "natural_stand_frac", "natural_cover")
  )
})

testthat::test_that("duplicate years deduplicate and invalid args abort", {
  testthat::expect_identical(
    whep:::.fpc_year_index(c(1902L, 1902L, 1901L), 1901L, 3L),
    c(2L, 1L)
  )
  testthat::expect_error(
    whep:::.fpc_year_index(1901.5, 1901L, 3L),
    "years"
  )
  testthat::expect_error(
    whep:::.fpc_year_index(c(1901L, NA), 1901L, 3L),
    "years"
  )
  testthat::expect_error(
    whep:::.fpc_year_index(Inf, 1901L, 3L),
    "years"
  )
  testthat::expect_error(
    whep:::.fpc_year_index("1901", 1901L, 3L),
    "years"
  )
  testthat::expect_error(
    whep:::.fpc_year_index(TRUE, 1901L, 3L),
    "years"
  )
  testthat::expect_error(
    whep:::.fpc_year_index(1901L, c(1901L, 1902L), 3L),
    "first_year"
  )
  testthat::expect_error(
    whep:::.fpc_year_index(1901L, NA_integer_, 3L),
    "first_year"
  )
  testthat::expect_error(
    whep:::.fpc_year_index(1901L, 1901.5, 3L),
    "first_year"
  )
  testthat::expect_error(
    whep:::.fpc_year_index(1901L, 1901L, -1L),
    "steps"
  )
  testthat::expect_error(
    whep:::.fpc_year_index(1901L, 1901L, NA_integer_),
    "steps"
  )

  testthat::expect_error(
    whep::read_lpjml_natural_cover(example = NA),
    "example"
  )
  testthat::expect_error(
    whep::read_lpjml_natural_cover(example = c(TRUE, FALSE)),
    "example"
  )
  testthat::expect_error(
    whep::read_lpjml_natural_cover(run_dir = c("a", "b")),
    "run_dir"
  )
  testthat::expect_error(
    whep::read_lpjml_natural_cover(run_dir = 123),
    "run_dir"
  )
})

testthat::test_that("directory-as-file and malformed fpc.nc abort cleanly", {
  testthat::skip_if_not_installed("ncdf4")
  dir_d <- withr::local_tempdir()
  dir.create(file.path(dir_d, "fpc.nc"))
  testthat::expect_error(
    whep::read_lpjml_natural_cover(run_dir = dir_d, first_year = 1901L),
    "not found|directory"
  )

  # Duplicate years do not duplicate rows in a real read.
  dir_dup <- withr::local_tempdir()
  .write_fpc_nc(file.path(dir_dup, "fpc.nc"), 2L, 2L, 3L, 2L)
  out_dup <- whep::read_lpjml_natural_cover(
    run_dir = dir_dup,
    years = c(1901L, 1901L),
    first_year = 1901L
  )
  testthat::expect_identical(nrow(out_dup), 4L)

  # Invalid first_year passed to read_lpjml_natural_cover aborts cleanly.
  testthat::expect_error(
    whep::read_lpjml_natural_cover(
      run_dir = dir_dup,
      first_year = c(1901L, 1902L)
    ),
    "first_year"
  )

  # fpc.nc missing NamePFT aborts cleanly.
  dir_nonm <- withr::local_tempdir()
  lon <- ncdf4::ncdim_def("lon", "degrees_east", c(0.75, 1.75))
  lat <- ncdf4::ncdim_def("lat", "degrees_north", c(0.75, 1.75))
  pft <- ncdf4::ncdim_def("pft", "", 1:2)
  tm <- ncdf4::ncdim_def("time", "days since 1901-01-01", 0, unlim = TRUE)
  v <- ncdf4::ncvar_def("FPC", "-", list(lon, lat, pft, tm), -9999)
  nc1 <- ncdf4::nc_create(file.path(dir_nonm, "fpc.nc"), list(v))
  ncdf4::ncvar_put(nc1, v, array(0.5, c(2L, 2L, 2L, 1L)))
  ncdf4::nc_close(nc1)
  testthat::expect_error(
    whep::read_lpjml_natural_cover(run_dir = dir_nonm),
    "NamePFT"
  )

  # fpc.nc with no data variable (only NamePFT) aborts cleanly.
  dir_nodata <- withr::local_tempdir()
  nch <- ncdf4::ncdim_def("nchar", "", 1:8)
  nm <- ncdf4::ncvar_def("NamePFT", "", list(nch, pft), prec = "char")
  nc2 <- ncdf4::nc_create(file.path(dir_nodata, "fpc.nc"), list(nm))
  ncdf4::ncvar_put(nc2, nm, c("stand", "pft1"))
  ncdf4::nc_close(nc2)
  testthat::expect_error(
    whep::read_lpjml_natural_cover(run_dir = dir_nodata, first_year = 1901L),
    "data variable|dimension"
  )
})
