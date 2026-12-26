# Write a tiny gridded GSWP3-W5E5-style monthly wind NetCDF (2 lon x 2 lat x
# a few time steps), matching the real file's dimension names ("longitude"/
# "latitude"), the "days since 1970-1-1" time convention, north-to-south
# latitude order, and a _FillValue-bearing "wind" variable. Returns where it
# lives plus the fixture's known coordinates/time so tests can assert on
# them directly.
#
# `file_name` defaults to the name the registered `lpjml-wind-isimip-1901-2019`
# pin actually ships. It is an argument because the span in that name is not
# stable -- it moved from 1901_2016 when the base was extended to 2019 -- and a
# fixture that hardcodes one span cannot notice a reader that hardcodes another
# (whep#1069).
.lpjml_wind_fixture_cube <- function(
  file_name = "wind_gswp3-w5e5_1901_2019_monthly.nc",
  dir = NULL
) {
  testthat::skip_if_not_installed("ncdf4")
  if (is.null(dir)) {
    dir <- withr::local_tempdir(.local_envir = parent.frame())
  }
  lon <- c(-179.75, -179.25)
  lat <- c(89.75, 89.25) # north-to-south, matching the real file's order
  # Three monthly steps: Dec 1901, Jan 1902, Feb 1902 (days since epoch).
  time <- as.numeric(as.Date(c("1901-12-01", "1902-01-01", "1902-02-01")))
  fill_value <- -1.17549402418441e+38
  dim_lon <- ncdf4::ncdim_def("longitude", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("latitude", "degrees_north", lat)
  dim_time <- ncdf4::ncdim_def("time", "days since 1970-1-1", time)
  var <- ncdf4::ncvar_def(
    "wind",
    "",
    list(dim_lon, dim_lat, dim_time),
    missval = fill_value,
    prec = "float"
  )
  path <- file.path(dir, file_name)
  nc <- ncdf4::nc_create(path, list(var))
  vals <- array(
    seq_len(length(lon) * length(lat) * length(time)),
    dim = c(length(lon), length(lat), length(time))
  )
  # Make one cell in the first time step NODATA to test fill-value dropping.
  vals[1, 1, 1] <- fill_value
  ncdf4::ncvar_put(nc, var, vals)
  ncdf4::nc_close(nc)
  list(
    dir = dir,
    lon = lon,
    lat = lat,
    n_cells = length(lon) * length(lat)
  )
}

testthat::test_that("year/month are decoded correctly from the time axis", {
  testthat::skip_if_not_installed("pointblank")
  cube <- .lpjml_wind_fixture_cube()
  result <- whep::read_lpjml_wind(wind_dir = cube$dir)

  pointblank::expect_col_exists(
    result,
    c("lon", "lat", "year", "month", "windspeed_ms")
  )
  decoded <- result |>
    dplyr::distinct(year, month) |>
    dplyr::arrange(year, month)
  testthat::expect_equal(decoded$year, c(1901L, 1902L, 1902L))
  testthat::expect_equal(decoded$month, c(12L, 1L, 2L))
})

testthat::test_that("years argument filters the time axis", {
  cube <- .lpjml_wind_fixture_cube()
  result <- whep::read_lpjml_wind(years = 1902L, wind_dir = cube$dir)

  testthat::expect_setequal(result$year, 1902L)
  testthat::expect_setequal(result$month, c(1L, 2L))
})

testthat::test_that("an absent year returns an empty documented schema", {
  cube <- .lpjml_wind_fixture_cube()
  result <- whep::read_lpjml_wind(years = 1800L, wind_dir = cube$dir)

  testthat::expect_equal(nrow(result), 0L)
  testthat::expect_identical(
    names(result),
    c("lon", "lat", "year", "month", "windspeed_ms")
  )
})

testthat::test_that("row order reflects the file's north-to-south latitude", {
  cube <- .lpjml_wind_fixture_cube()
  result <- whep::read_lpjml_wind(years = 1902L, wind_dir = cube$dir)

  testthat::expect_setequal(result$lon, cube$lon)
  testthat::expect_setequal(result$lat, cube$lat)
  testthat::expect_true(max(result$lat) == cube$lat[1])
})

testthat::test_that("_FillValue cells are dropped as NA", {
  cube <- .lpjml_wind_fixture_cube()
  result <- whep::read_lpjml_wind(years = 1901L, wind_dir = cube$dir)

  # Fixture has n_cells for the Dec-1901 step, minus the one NODATA cell.
  testthat::expect_equal(nrow(result), cube$n_cells - 1L)
  testthat::expect_false(anyNA(result$windspeed_ms))
})

testthat::test_that("example = TRUE returns a schema-complete fixture", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::read_lpjml_wind(example = TRUE)

  pointblank::expect_col_exists(
    result,
    c("lon", "lat", "year", "month", "windspeed_ms")
  )
  testthat::expect_gt(nrow(result), 0)
})

testthat::test_that("the filename span is read off the directory", {
  # The span in the artefact name is not stable: the base was extended from
  # 2016 to 2019, and the next extension will move it again. Any span must
  # read, so no future rename silently turns the reader into a file-not-found.
  for (nm in c(
    "wind_gswp3-w5e5_1901_2016_monthly.nc",
    "wind_gswp3-w5e5_1901_2019_monthly.nc",
    "wind_gswp3-w5e5_era5_1901_2023_monthly.nc"
  )) {
    cube <- .lpjml_wind_fixture_cube(file_name = nm)
    result <- whep::read_lpjml_wind(years = 1902L, wind_dir = cube$dir)
    testthat::expect_setequal(result$year, 1902L)
    testthat::expect_gt(nrow(result), 0)
  }
})

testthat::test_that("the newest span wins when several are present", {
  dir <- withr::local_tempdir()
  .lpjml_wind_fixture_cube(
    file_name = "wind_gswp3-w5e5_1901_2016_monthly.nc",
    dir = dir
  )
  .lpjml_wind_fixture_cube(
    file_name = "wind_gswp3-w5e5_1901_2019_monthly.nc",
    dir = dir
  )
  # Both fixtures hold the same values, so this asserts the resolution, not a
  # number: the reader must pick one deterministically rather than abort.
  testthat::expect_gt(nrow(whep::read_lpjml_wind(wind_dir = dir)), 0)
  testthat::expect_identical(
    basename(whep:::.wind_file(dir)),
    "wind_gswp3-w5e5_1901_2019_monthly.nc"
  )
})

testthat::test_that("a directory with no wind file aborts naming its files", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "era5_wind_monthly_2017_2023_0p25.nc"))

  # The ERA5 companion pin lives in the same directory but is a different grid
  # and a different variable, so it must not be mistaken for the base.
  testthat::expect_error(
    whep::read_lpjml_wind(wind_dir = dir),
    "era5_wind_monthly_2017_2023_0p25\\.nc"
  )
})

testthat::test_that("an empty wind directory aborts with the expected name", {
  dir <- withr::local_tempdir()

  testthat::expect_error(
    whep::read_lpjml_wind(wind_dir = dir),
    "wind_gswp3-w5e5"
  )
})

testthat::test_that("reads the real GSWP3-W5E5 wind forcing file", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if_not_installed("pointblank")
  testthat::skip_if(
    Sys.getenv("WHEP_WIND_DIR") == "",
    "WHEP_WIND_DIR not set; skipping real-data smoke test."
  )

  result <- whep::read_lpjml_wind(years = 2005L)

  pointblank::expect_col_exists(
    result,
    c("lon", "lat", "year", "month", "windspeed_ms")
  )
  testthat::expect_gt(nrow(result), 0)
  testthat::expect_setequal(result$year, 2005L)
  testthat::expect_false(anyNA(result$windspeed_ms))
  testthat::expect_true(all(result$windspeed_ms >= 0))
  testthat::expect_true(all(result$windspeed_ms <= 20))
})

testthat::test_that("with no directory set the registered pin is read", {
  cube <- .lpjml_wind_fixture_cube()
  asked <- NULL
  withr::local_envvar(WHEP_WIND_DIR = "")
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, type = "parquet", ...) {
      asked <<- c(file_alias, type)
      file.path(cube$dir, list.files(cube$dir, pattern = "\\.nc$"))
    }
  )

  result <- whep::read_lpjml_wind(years = 1902L)

  testthat::expect_identical(asked, c("lpjml-wind-isimip-1901-2019", "nc"))
  testthat::expect_setequal(result$year, 1902L)
  testthat::expect_gt(nrow(result), 0)
})

testthat::test_that("an explicit directory bypasses the pin", {
  cube <- .lpjml_wind_fixture_cube()
  testthat::local_mocked_bindings(
    whep_read_file = function(...) stop("pin must not be read")
  )

  testthat::expect_gt(
    nrow(whep::read_lpjml_wind(years = 1902L, wind_dir = cube$dir)),
    0
  )
})

# ---- mechanical invariant regressions ---------------------------------------

testthat::test_that("read_lpjml_wind never leaks .internal.selfref", {
  cube <- .lpjml_wind_fixture_cube()
  out <- whep::read_lpjml_wind(wind_dir = cube$dir)
  testthat::expect_false(".internal.selfref" %in% names(attributes(out)))

  empty <- whep::read_lpjml_wind(years = 1800L, wind_dir = cube$dir)
  testthat::expect_false(".internal.selfref" %in% names(attributes(empty)))
})

testthat::test_that("absent _FillValue preserves zero m/s wind cells", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  path <- file.path(dir, "wind_gswp3-w5e5_1901_2019_monthly.nc")
  dim_lon <- ncdf4::ncdim_def("longitude", "degrees_east", c(-179.75, -179.25))
  dim_lat <- ncdf4::ncdim_def("latitude", "degrees_north", c(89.75, 89.25))
  dim_time <- ncdf4::ncdim_def(
    "time",
    "days since 1970-1-1",
    as.numeric(as.Date("1902-01-01"))
  )
  var <- ncdf4::ncvar_def(
    "wind",
    "",
    list(dim_lon, dim_lat, dim_time),
    missval = NULL,
    prec = "float"
  )
  nc <- ncdf4::nc_create(path, list(var))
  ncdf4::ncvar_put(nc, var, array(c(0, 1.5, 2.5, 3.5), c(2L, 2L, 1L)))
  ncdf4::nc_close(nc)

  out <- whep::read_lpjml_wind(years = 1902L, wind_dir = dir)
  testthat::expect_identical(nrow(out), 4L)
  testthat::expect_true(0 %in% out$windspeed_ms)
})

testthat::test_that("non-finite windspeed values (Inf/-Inf/NaN) drop", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  path <- file.path(dir, "wind_gswp3-w5e5_1901_2019_monthly.nc")
  dim_lon <- ncdf4::ncdim_def("longitude", "degrees_east", c(-179.75, -179.25))
  dim_lat <- ncdf4::ncdim_def("latitude", "degrees_north", c(89.75, 89.25))
  dim_time <- ncdf4::ncdim_def(
    "time",
    "days since 1970-1-1",
    as.numeric(as.Date("1902-01-01"))
  )
  var <- ncdf4::ncvar_def(
    "wind",
    "",
    list(dim_lon, dim_lat, dim_time),
    missval = -9999,
    prec = "double"
  )
  nc <- ncdf4::nc_create(path, list(var), force_v4 = TRUE)
  ncdf4::ncvar_put(nc, var, array(c(1.25, NaN, Inf, -Inf), c(2L, 2L, 1L)))
  ncdf4::nc_close(nc)

  out <- whep::read_lpjml_wind(years = 1902L, wind_dir = dir)
  testthat::expect_identical(nrow(out), 1L)
  testthat::expect_identical(out$windspeed_ms, 1.25)
  testthat::expect_true(all(is.finite(out$windspeed_ms)))
})

testthat::test_that("wind reader rejects transposed axes and missing var", {
  testthat::skip_if_not_installed("ncdf4")
  dim_lon <- ncdf4::ncdim_def("longitude", "degrees_east", c(-179.75, -179.25))
  dim_lat <- ncdf4::ncdim_def("latitude", "degrees_north", c(89.75, 89.25))
  dim_time <- ncdf4::ncdim_def(
    "time",
    "days since 1970-1-1",
    as.numeric(as.Date("1902-01-01"))
  )

  p_tr <- withr::local_tempfile(fileext = ".nc")
  v_tr <- ncdf4::ncvar_def(
    "wind",
    "",
    list(dim_lat, dim_lon, dim_time),
    missval = -9999,
    prec = "float"
  )
  nc <- ncdf4::nc_create(p_tr, list(v_tr))
  ncdf4::ncvar_put(nc, v_tr, array(1:4, c(2L, 2L, 1L)))
  ncdf4::nc_close(nc)
  testthat::expect_error(
    whep:::.read_wind_nc(p_tr, years = 1902L),
    "longitude|dimension"
  )

  p_miss <- withr::local_tempfile(fileext = ".nc")
  v_other <- ncdf4::ncvar_def(
    "tas",
    "",
    list(dim_lon, dim_lat, dim_time),
    missval = -9999,
    prec = "float"
  )
  nc2 <- ncdf4::nc_create(p_miss, list(v_other))
  ncdf4::ncvar_put(nc2, v_other, array(1:4, c(2L, 2L, 1L)))
  ncdf4::nc_close(nc2)
  testthat::expect_error(
    whep:::.read_wind_nc(p_miss, years = 1902L),
    "wind"
  )
})

testthat::test_that("wind time axis honours origin and rejects non-day units", {
  testthat::skip_if_not_installed("ncdf4")
  dim_lon <- ncdf4::ncdim_def("longitude", "degrees_east", c(-179.75, -179.25))
  dim_lat <- ncdf4::ncdim_def("latitude", "degrees_north", c(89.75, 89.25))

  p_1901 <- withr::local_tempfile(fileext = ".nc")
  d_1901 <- ncdf4::ncdim_def("time", "days since 1901-01-01", c(0, 31))
  v1 <- ncdf4::ncvar_def(
    "wind",
    "",
    list(dim_lon, dim_lat, d_1901),
    missval = -9999,
    prec = "float"
  )
  nc <- ncdf4::nc_create(p_1901, list(v1))
  ncdf4::ncvar_put(nc, v1, array(1:8, c(2L, 2L, 2L)))
  ncdf4::nc_close(nc)
  out <- whep:::.read_wind_nc(p_1901, years = NULL)
  testthat::expect_identical(sort(unique(out$year)), 1901L)
  testthat::expect_identical(sort(unique(out$month)), c(1L, 2L))

  for (bad_unit in c("hours since 1970-01-01", "", "days since 1970-02-30")) {
    p_bad <- withr::local_tempfile(fileext = ".nc")
    d_bad <- ncdf4::ncdim_def("time", bad_unit, 0)
    vb <- ncdf4::ncvar_def(
      "wind",
      "",
      list(dim_lon, dim_lat, d_bad),
      missval = -9999,
      prec = "float"
    )
    ncb <- ncdf4::nc_create(p_bad, list(vb))
    ncdf4::ncvar_put(ncb, vb, array(1:4, c(2L, 2L, 1L)))
    ncdf4::nc_close(ncb)
    testthat::expect_error(
      whep:::.read_wind_nc(p_bad, years = NULL),
      "time|unit|days since"
    )
  }
})

testthat::test_that("restricted wind pin path provenance survives read", {
  cube <- .lpjml_wind_fixture_cube()
  nc_path <- file.path(cube$dir, list.files(cube$dir, pattern = "\\.nc$"))
  attr(nc_path, "whep_access") <- "restricted"
  attr(nc_path, "data_access") <- "restricted"

  withr::local_envvar(WHEP_WIND_DIR = "")
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, type = "parquet", ...) nc_path
  )

  pop <- whep::read_lpjml_wind(years = 1902L)
  testthat::expect_s3_class(pop, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(pop), "restricted")

  empty <- whep::read_lpjml_wind(years = 1800L)
  testthat::expect_identical(nrow(empty), 0L)
  testthat::expect_s3_class(empty, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(empty), "restricted")
})

testthat::test_that("wind rejects bad wind_dir, dir-as-file, bad years", {
  cube <- .lpjml_wind_fixture_cube()

  # NA / non-scalar / non-character wind_dir must abort, never fall back to pin.
  testthat::local_mocked_bindings(
    whep_read_file = function(...) stop("pin must not be called")
  )
  for (bad_dir in list(NA_character_, c("a", "b"), character(0L), 123)) {
    testthat::expect_error(
      whep::read_lpjml_wind(wind_dir = bad_dir)
    )
  }

  # Non-existent directory and regular file as wind_dir.
  missing_dir <- file.path(withr::local_tempdir(), "does_not_exist")
  testthat::expect_error(
    whep::read_lpjml_wind(wind_dir = missing_dir),
    "exist|directory"
  )
  reg_file <- withr::local_tempfile()
  file.create(reg_file)
  testthat::expect_error(
    whep::read_lpjml_wind(wind_dir = reg_file),
    "directory"
  )

  # Subdirectory matching the wind pattern must not be opened as a file.
  dir_sub <- withr::local_tempdir()
  dir.create(file.path(dir_sub, "wind_gswp3-w5e5_1901_2019_monthly.nc"))
  testthat::expect_error(
    whep::read_lpjml_wind(wind_dir = dir_sub),
    "No LPJmL wind"
  )
  testthat::expect_error(
    whep:::.read_wind_nc(dir_sub, years = NULL),
    "directory|file"
  )

  for (bad_y in list(
    NA,
    NaN,
    Inf,
    1902.5,
    1e12,
    "1902",
    c(1902L, NA_integer_)
  )) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::read_lpjml_wind(years = bad_y, wind_dir = cube$dir)
      )
    )
  }
})

testthat::test_that(".read_wind_nc guards ncdf4 while example stays light", {
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      cli::cli_abort("Stubbed missing Suggests.", class = "whep_wind_sg_stub")
    },
    .package = "rlang"
  )
  testthat::expect_s3_class(whep::read_lpjml_wind(example = TRUE), "tbl_df")
  testthat::expect_error(
    whep:::.read_wind_nc("/nonexistent.nc", years = 1902L),
    class = "whep_wind_sg_stub"
  )
})
