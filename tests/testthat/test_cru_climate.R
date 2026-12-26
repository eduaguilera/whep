test_that("read_cru_climate example returns the tidy schema", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_cru_climate(example = TRUE)
  pointblank::expect_col_exists(
    out,
    columns = c("lon", "lat", "year", "month", "value", "var")
  )
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_gt(nrow(out), 0)
  testthat::expect_true(all(out$month %in% 1:12))
})

test_that("read_cru_climate uses injected data and returns tidy schema", {
  testthat::skip_if_not_installed("pointblank")
  injected <- tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~value,
    -0.25, 51.75, 2000L, 1L, 4.2,
    -0.25, 51.75, 2000L, 7L, 17.8
  )
  out <- whep::read_cru_climate(var = "tmp", data = injected)
  pointblank::expect_col_exists(
    out,
    columns = c("lon", "lat", "year", "month", "value", "var")
  )
  testthat::expect_equal(nrow(out), 2)
  testthat::expect_true(all(out$var == "tmp"))
  testthat::expect_equal(sort(out$value), c(4.2, 17.8))
})

test_that("read_cru_climate filters injected data by year", {
  injected <- tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~value,
    -0.25, 51.75, 1999L, 1L, 3.1,
    -0.25, 51.75, 2000L, 1L, 4.2
  )
  out <- whep::read_cru_climate(var = "pre", years = 2000, data = injected)
  testthat::expect_equal(nrow(out), 1)
  testthat::expect_equal(out$year, 2000L)
})

# Write a tiny synthetic CRU-style monthly NetCDF (3 lon x 2 lat x 3 month)
# mirroring the real file's conventions the reader parses: a "days since
# 1900-1-1" time axis holding mid-month day stamps, dimension names lon/lat/
# time, one named variable, and an ncdf4 _FillValue marking ocean cells. Each
# land cell's value encodes its own (lon index, lat index, month) as
# li*100 + lj*10 + month so the reshape/pairing can be asserted exactly, and
# the (lon[1], lat[1]) cell of every month is set to the fill value (ocean).
# Returns the file directory plus the coordinate vectors and encoded months.
#
# NOTE: real CRU stamps sit near the 15th/16th of each month; the exact
# mid-month day is irrelevant to the year/month decode (any day within a month
# decodes to that month), so representative mid-month dates are used.
.cru_fixture_cube <- function(var_name = "tmp", file = NULL) {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  lon <- c(-179.75, -179.25, -178.75)
  lat <- c(-89.75, -89.25)
  encoded <- tibble::tribble(
    ~date, ~year, ~month,
    "2000-01-16", 2000L, 1L,
    "2000-02-15", 2000L, 2L,
    "2001-07-16", 2001L, 7L
  )
  day_stamps <- as.integer(as.Date(encoded$date) - as.Date("1900-01-01"))
  fill <- 9.96921e36
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  dim_time <- ncdf4::ncdim_def("time", "days since 1900-1-1", day_stamps)
  var <- ncdf4::ncvar_def(
    var_name,
    "degrees Celsius",
    list(dim_lon, dim_lat, dim_time),
    missval = fill
  )
  file <- file %||% paste0("cru_ts4.09.1901.2024.", var_name, ".dat.nc")
  path <- file.path(dir, file)
  nc <- ncdf4::nc_create(path, list(var))
  nlon <- length(lon)
  nlat <- length(lat)
  # Column-major array: lon varies fastest, matching as.vector(slab) in the
  # reader. Value = li*100 + lj*10 + month, with (li=1, lj=1) forced to fill.
  vals <- array(dim = c(nlon, nlat, nrow(encoded)))
  for (ti in seq_len(nrow(encoded))) {
    for (li in seq_len(nlon)) {
      for (lj in seq_len(nlat)) {
        vals[li, lj, ti] <- li * 100L + lj * 10L + encoded$month[ti]
      }
    }
    vals[1L, 1L, ti] <- fill
  }
  ncdf4::ncvar_put(nc, var, vals)
  ncdf4::nc_close(nc)
  list(
    dir = dir,
    lon = lon,
    lat = lat,
    year = encoded$year,
    month = encoded$month,
    n_land_per_month = nlon * nlat - 1L
  )
}

test_that("read_cru_climate parses a synthetic CRU NetCDF end to end", {
  testthat::skip_if_not_installed("pointblank")
  cube <- .cru_fixture_cube()
  out <- whep::read_cru_climate(var = "tmp", cru_dir = cube$dir)

  pointblank::expect_col_exists(
    out,
    columns = c("lon", "lat", "year", "month", "value", "var")
  )
  testthat::expect_true(all(out$var == "tmp"))

  # (a) days-since-1900 decode: encoded (year, month) pairs recovered exactly,
  # including the year that rolls over into 2001.
  testthat::expect_setequal(
    paste(out$year, out$month),
    paste(cube$year, cube$month)
  )
  testthat::expect_setequal(out$year, c(2000L, 2001L))
  testthat::expect_setequal(out$month, c(1L, 2L, 7L))

  # (b) lon/lat reshape row count: one row per land cell-month (ocean dropped).
  testthat::expect_equal(nrow(out), cube$n_land_per_month * length(cube$month))

  # (c) ocean fill cell is dropped, not returned as a bogus row.
  testthat::expect_false(any(out$value > 1e30))
  testthat::expect_true(all(is.finite(out$value)))
})

test_that("read_cru_climate reshape pairs lon/lat without transposing", {
  cube <- .cru_fixture_cube()
  out <- whep::read_cru_climate(var = "tmp", cru_dir = cube$dir)

  # Each value encodes li*100 + lj*10 + month; recovering the lon/lat indices
  # from the value and comparing to the reported lon/lat proves the rep()
  # reshape pairs coordinates correctly (a transpose would swap li and lj).
  decoded_li <- out$value %/% 100
  decoded_lj <- (out$value %% 100) %/% 10
  decoded_month <- out$value %% 10
  testthat::expect_equal(out$lon, cube$lon[decoded_li])
  testthat::expect_equal(out$lat, cube$lat[decoded_lj])
  testthat::expect_equal(out$month, decoded_month)

  # The dropped ocean cell is exactly (lon[1], lat[1]); it must never appear.
  ocean <- out$lon == cube$lon[1] & out$lat == cube$lat[1]
  testthat::expect_false(any(ocean))
})

test_that("read_cru_climate slices the requested year from the NetCDF", {
  cube <- .cru_fixture_cube()
  out <- whep::read_cru_climate(var = "tmp", years = 2001, cru_dir = cube$dir)

  testthat::expect_setequal(out$year, 2001L)
  testthat::expect_setequal(out$month, 7L)
  testthat::expect_equal(nrow(out), cube$n_land_per_month)
  # A real synthetic value survives the slice unchanged: (lon[3], lat[2]) in
  # July encodes 3*100 + 2*10 + 7 = 327.
  target <- out[out$lon == cube$lon[3] & out$lat == cube$lat[2], ]
  testthat::expect_equal(nrow(target), 1L)
  testthat::expect_equal(target$value, 327)
})

test_that("read_cru_climate keeps its schema when no requested year exists", {
  cube <- .cru_fixture_cube()
  out <- whep::read_cru_climate(var = "tmp", years = 1999L, cru_dir = cube$dir)

  testthat::expect_equal(nrow(out), 0L)
  testthat::expect_identical(
    names(out),
    c("lon", "lat", "year", "month", "value", "var")
  )
})

test_that("read_cru_climate reads a real CRU file (smoke)", {
  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if_not_installed("pointblank")
  cru_dir <- Sys.getenv("WHEP_CRU_DIR", "")
  testthat::skip_if(!dir.exists(cru_dir))
  out <- whep::read_cru_climate(var = "tmp", years = 2000, cru_dir = cru_dir)
  pointblank::expect_col_exists(
    out,
    columns = c("lon", "lat", "year", "month", "value", "var")
  )
  testthat::expect_true(all(out$lon >= -180 & out$lon <= 180))
  testthat::expect_true(all(out$lat >= -90 & out$lat <= 90))
  testthat::expect_true(all(out$month %in% 1:12))
  testthat::expect_true(all(out$year == 2000L))
  testthat::expect_true(all(is.finite(out$value)))
  mean_temp <- mean(out$value)
  testthat::expect_gt(mean_temp, -40)
  testthat::expect_lt(mean_temp, 40)
})

test_that(".cru_file matches any CRU version and prefers the newest", {
  dir <- withr::local_tempdir()
  # only 4.07 present -> version-agnostic match (old code hardcoded 4.09)
  file.create(file.path(dir, "cru_ts4.07.1901.2022.tmp.dat.nc"))
  testthat::expect_equal(
    basename(.cru_file("tmp", dir)),
    "cru_ts4.07.1901.2022.tmp.dat.nc"
  )
  # both versions present -> newest wins
  file.create(file.path(dir, "cru_ts4.09.1901.2024.tmp.dat.nc"))
  testthat::expect_equal(
    basename(.cru_file("tmp", dir)),
    "cru_ts4.09.1901.2024.tmp.dat.nc"
  )
  # no file for the variable -> clear error
  testthat::expect_error(.cru_file("pet", dir), "No CRU file")
  # ... that says how to get the file
  testthat::expect_error(.cru_file("pet", dir), "download_climate\\.R")
})

# ---- mechanical invariant & edge-case regressions ---------------------------

test_that("read_cru_climate overwrites any pre-existing var column in data", {
  injected <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month, ~value, ~var,
    -0.25, 51.75, 2000L, 1L,     4.2,    "pre",
    -0.25, 51.75, 2000L, 7L,     17.8,   "pre"
  )
  out <- whep::read_cru_climate(var = "tmp", data = injected)
  testthat::expect_identical(out$var, c("tmp", "tmp"))
})

test_that("read_cru_climate never leaks .internal.selfref and ungroups", {
  injected <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month, ~value,
    -0.25, 51.75, 2000L, 1L,     4.2,
    -0.25, 51.75, 2001L, 7L,     17.8
  )
  out_dt <- whep::read_cru_climate(
    var = "tmp",
    data = data.table::as.data.table(injected)
  )
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out_dt))
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  out_grp <- whep::read_cru_climate(
    var = "tmp",
    data = dplyr::group_by(injected, year)
  )
  testthat::expect_false(dplyr::is_grouped_df(out_grp))
  testthat::expect_null(attr(out_grp, ".internal.selfref"))

  cube <- .cru_fixture_cube()
  out_nc <- whep::read_cru_climate(var = "tmp", cru_dir = cube$dir)
  testthat::expect_null(attr(out_nc, ".internal.selfref"))
})

test_that("read_cru_climate preserves restricted provenance across inputs", {
  injected <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month, ~value,
    -0.25, 51.75, 2000L, 1L,     4.2,
    -0.25, 51.75, 2001L, 7L,     17.8
  )
  r_tbl <- whep::whep_carry_access(
    dplyr::mutate(injected, data_access = "restricted")
  ) |>
    dplyr::select(-data_access)
  r_dt <- data.table::as.data.table(r_tbl)
  r_grp <- dplyr::group_by(r_tbl, year)

  for (inp in list(r_tbl, r_dt, r_grp)) {
    out_all <- whep::read_cru_climate(var = "tmp", data = inp)
    testthat::expect_identical(whep::whep_data_access(out_all), "restricted")
    testthat::expect_s3_class(out_all, "whep_restricted_tbl")
    testthat::expect_null(attr(out_all, ".internal.selfref"))
    testthat::expect_false(dplyr::is_grouped_df(out_all))

    out_empty <- whep::read_cru_climate(
      var = "tmp",
      years = 1990L,
      data = inp
    )
    testthat::expect_identical(nrow(out_empty), 0L)
    testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")
    testthat::expect_s3_class(out_empty, "whep_restricted_tbl")
  }
})

test_that("read_cru_climate validates example, data, years, and cru_dir", {
  injected <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month, ~value,
    -0.25, 51.75, 2000L, 1L,     4.2
  )
  testthat::expect_error(whep::read_cru_climate(example = NA), "example")
  testthat::expect_error(
    whep::read_cru_climate(example = c(TRUE, FALSE)),
    "example"
  )
  testthat::expect_error(whep::read_cru_climate(example = "yes"), "example")

  testthat::expect_error(whep::read_cru_climate(data = 1:3), "data")
  testthat::expect_error(
    whep::read_cru_climate(data = tibble::tibble(lon = 0, lat = 0)),
    "year"
  )

  testthat::expect_error(
    whep::read_cru_climate(years = 2000.5, data = injected),
    "years"
  )
  testthat::expect_error(
    whep::read_cru_climate(years = c(2000, NA), data = injected),
    "years"
  )
  testthat::expect_error(
    whep::read_cru_climate(years = Inf, data = injected),
    "years"
  )
  testthat::expect_error(
    whep::read_cru_climate(years = "2000", data = injected),
    "years"
  )
  testthat::expect_error(
    whep::read_cru_climate(years = TRUE, data = injected),
    "years"
  )
  out_zero <- whep::read_cru_climate(years = integer(0), data = injected)
  testthat::expect_identical(nrow(out_zero), 0L)
  testthat::expect_identical(
    names(out_zero),
    c("lon", "lat", "year", "month", "value", "var")
  )

  testthat::expect_error(
    whep::read_cru_climate(cru_dir = c("a", "b")),
    "cru_dir"
  )
  testthat::expect_error(
    whep::read_cru_climate(cru_dir = 123),
    "cru_dir"
  )
})

test_that(".cru_file ignores directories, escapes regex, and rejects files", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "cru_ts4.09.1901.2024.tmp.dat.nc"))
  testthat::expect_error(whep:::.cru_file("tmp", dir), "No CRU file")

  older <- file.path(dir, "cru_ts4.07.1901.2022.tmp.dat.nc")
  file.create(older)
  testthat::expect_identical(
    basename(whep:::.cru_file("tmp", dir)),
    "cru_ts4.07.1901.2022.tmp.dat.nc"
  )

  # Regex metacharacters in var must not act as wildcards.
  file.create(file.path(dir, "cru_ts4.09.1901.2024.axb.dat.nc"))
  testthat::expect_error(whep:::.cru_file("a.b", dir), "No CRU file")
  testthat::expect_error(whep:::.cru_file("", dir), "var")
  testthat::expect_error(whep:::.cru_file(c("tmp", "pre"), dir), "var")

  # A regular file passed as cru_dir aborts as not a directory.
  testthat::expect_error(whep:::.cru_file("tmp", older), "directory")
})

test_that("CRU NetCDF reader handles 1x1 grid, all-ocean, units, and errors", {
  testthat::skip_if_not_installed("ncdf4")

  # 1x1 grid with non-1900 days-since origin.
  dir1 <- withr::local_tempdir()
  d_lon <- ncdf4::ncdim_def("lon", "degrees_east", -0.25)
  d_lat <- ncdf4::ncdim_def("lat", "degrees_north", 51.25)
  d_day <- as.integer(as.Date("1905-03-16") - as.Date("1850-01-01"))
  d_tim <- ncdf4::ncdim_def("time", "days since 1850-01-01", d_day)
  v_tmp <- ncdf4::ncvar_def(
    "tmp",
    "degrees Celsius",
    list(d_lon, d_lat, d_tim),
    missval = 9.96921e36
  )
  nc1 <- ncdf4::nc_create(
    file.path(dir1, "cru_ts4.09.1901.2024.tmp.dat.nc"),
    list(v_tmp)
  )
  ncdf4::ncvar_put(nc1, v_tmp, array(12.5, dim = c(1L, 1L, 1L)))
  ncdf4::nc_close(nc1)

  out1 <- whep::read_cru_climate(var = "tmp", cru_dir = dir1)
  testthat::expect_identical(nrow(out1), 1L)
  testthat::expect_identical(out1$year, 1905L)
  testthat::expect_identical(out1$month, 3L)
  testthat::expect_null(dim(out1$lon))
  testthat::expect_null(dim(out1$lat))
  testthat::expect_null(attr(out1, ".internal.selfref"))

  # Non-days time units abort loudly instead of misdecoding.
  dir_badu <- withr::local_tempdir()
  d_tim_bad <- ncdf4::ncdim_def("time", "months since 1900-01-01", 1L)
  v_bad <- ncdf4::ncvar_def(
    "tmp",
    "degrees Celsius",
    list(d_lon, d_lat, d_tim_bad),
    missval = 9.96921e36
  )
  nc_bad <- ncdf4::nc_create(
    file.path(dir_badu, "cru_ts4.09.1901.2024.tmp.dat.nc"),
    list(v_bad)
  )
  ncdf4::ncvar_put(nc_bad, v_bad, array(10, dim = c(1L, 1L, 1L)))
  ncdf4::nc_close(nc_bad)
  testthat::expect_error(
    whep::read_cru_climate(var = "tmp", cru_dir = dir_badu),
    "days since"
  )

  # All-ocean slice returns typed 0-row tibble without .internal.selfref.
  dir_oc <- withr::local_tempdir()
  nc_oc <- ncdf4::nc_create(
    file.path(dir_oc, "cru_ts4.09.1901.2024.tmp.dat.nc"),
    list(v_tmp)
  )
  ncdf4::ncvar_put(nc_oc, v_tmp, array(9.96921e36, dim = c(1L, 1L, 1L)))
  ncdf4::nc_close(nc_oc)
  out_oc <- whep::read_cru_climate(var = "tmp", cru_dir = dir_oc)
  testthat::expect_identical(nrow(out_oc), 0L)
  testthat::expect_identical(
    names(out_oc),
    c("lon", "lat", "year", "month", "value", "var")
  )
  testthat::expect_null(attr(out_oc, ".internal.selfref"))

  # Transposed (lat, lon, time) variable aborts instead of transposing coords.
  dir_tr <- withr::local_tempdir()
  v_tr <- ncdf4::ncvar_def(
    "tmp",
    "degrees Celsius",
    list(d_lat, d_lon, d_tim),
    missval = 9.96921e36
  )
  nc_tr <- ncdf4::nc_create(
    file.path(dir_tr, "cru_ts4.09.1901.2024.tmp.dat.nc"),
    list(v_tr)
  )
  ncdf4::ncvar_put(nc_tr, v_tr, array(10, dim = c(1L, 1L, 1L)))
  ncdf4::nc_close(nc_tr)
  testthat::expect_error(
    whep::read_cru_climate(var = "tmp", cru_dir = dir_tr),
    "dimension"
  )
})
