# Write a tiny gridded LPJmL-style monthly NetCDF (2 lon x 2 lat x 12 month)
# holding one positive flux variable, and return where it lives plus the
# expected per-month cell count.
.lpjml_hydro_fixture_cube <- function(
  var_name = "seepage",
  file = "mseepage.nc",
  env = parent.frame()
) {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir(.local_envir = env)
  lon <- c(-179.75, -179.25)
  lat <- c(0.25, 0.75)
  time <- 1:12
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  dim_time <- ncdf4::ncdim_def("time", "months", time)
  var <- ncdf4::ncvar_def(
    var_name,
    "mm",
    list(dim_lon, dim_lat, dim_time),
    missval = -9999
  )
  path <- file.path(dir, file)
  nc <- ncdf4::nc_create(path, list(var))
  vals <- array(
    seq_len(length(lon) * length(lat) * length(time)),
    dim = c(length(lon), length(lat), length(time))
  )
  ncdf4::ncvar_put(nc, var, vals)
  ncdf4::nc_close(nc)
  list(dir = dir, file = file, n_cells = length(lon) * length(lat))
}

testthat::test_that("monthly read returns one tidy row per cell-month", {
  testthat::skip_if_not_installed("pointblank")
  cube <- .lpjml_hydro_fixture_cube()
  result <- whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = 1901L,
    first_year = 1901L,
    monthly = TRUE
  )

  pointblank::expect_col_exists(
    result,
    c("lon", "lat", "year", "month", "value")
  )
  testthat::expect_equal(nrow(result), cube$n_cells * 12)
  pointblank::expect_col_vals_gte(result, "value", 0)
  testthat::expect_setequal(result$month, 1:12)
})

# Write a multi-year gridded LPJmL-style monthly NetCDF (2 lon x 2 lat x
# n_years*12 month), 3-D (lon, lat, time) or 4-D (lon, lat, layer, time) when
# n_layer > 1. Values encode (year_offset, month[, layer]) as
# year_offset*100 + month (+ layer*10000 for the 4-D case), where
# year_offset = year - first_year -- small enough to stay well within
# float32's exact-integer range (NetCDF stores as float by default), unlike
# the raw calendar year, so decoding the value is exact, not just close.
.lpjml_hydro_multiyear_fixture <- function(
  var_name = "seepage",
  file = "mseepage.nc",
  first_year = 1900L,
  n_years = 3L,
  n_layer = 1L
) {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  lon <- c(-179.75, -179.25)
  lat <- c(0.25, 0.75)
  n_time <- n_years * 12L
  time <- seq_len(n_time)
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  dim_time <- ncdf4::ncdim_def("time", "months", time)
  dims <- if (n_layer > 1L) {
    dim_layer <- ncdf4::ncdim_def("layer", "level", seq_len(n_layer))
    list(dim_lon, dim_lat, dim_layer, dim_time)
  } else {
    list(dim_lon, dim_lat, dim_time)
  }
  var <- ncdf4::ncvar_def(var_name, "mm", dims, missval = -9999)
  path <- file.path(dir, file)
  nc <- ncdf4::nc_create(path, list(var))
  year_offset <- (seq_len(n_time) - 1L) %/% 12L
  months <- ((seq_len(n_time) - 1L) %% 12L) + 1L
  code <- year_offset * 100L + months
  n_cell <- length(lon) * length(lat)
  vals <- if (n_layer > 1L) {
    # dim order (lon, lat, layer, time), column-major: layer varies fastest
    # within each time step. Every (lon, lat) cell of a given (layer, time)
    # slice shares the same layer*10000 + year_offset*100 + month code.
    layer_code <- rep(code, each = n_layer) +
      rep(seq_len(n_layer) * 10000L, times = n_time)
    array(
      rep(layer_code, each = n_cell),
      dim = c(length(lon), length(lat), n_layer, n_time)
    )
  } else {
    array(
      rep(code, each = n_cell),
      dim = c(length(lon), length(lat), n_time)
    )
  }
  ncdf4::ncvar_put(nc, var, vals)
  ncdf4::nc_close(nc)
  list(
    dir = dir,
    file = file,
    first_year = first_year,
    n_years = n_years,
    n_layer = n_layer,
    n_cells = length(lon) * length(lat)
  )
}

testthat::test_that("years= reads only the requested year's NetCDF slice", {
  cube <- .lpjml_hydro_multiyear_fixture(first_year = 1900L, n_years = 3L)
  result <- whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = 1901L,
    first_year = cube$first_year,
    monthly = TRUE
  )

  testthat::expect_equal(nrow(result), cube$n_cells * 12)
  testthat::expect_setequal(result$year, 1901L)
  testthat::expect_setequal(result$month, 1:12)
  # Value encodes year_offset*100 + month; decoding it independently must
  # match the year/month columns exactly -- this is the check that would have
  # caught an off-by-one in the adjusted first_year passed into
  # .hydro_slab_to_long() for the sliced (non-NULL years) read.
  decoded_year <- cube$first_year + result$value %/% 100
  decoded_month <- result$value %% 100
  testthat::expect_equal(decoded_year, result$year)
  testthat::expect_equal(decoded_month, result$month)
})

testthat::test_that("years= subsets a 4-D (layered) variable correctly", {
  cube <- .lpjml_hydro_multiyear_fixture(
    var_name = "SWC",
    file = "mswc.nc",
    first_year = 1900L,
    n_years = 3L,
    n_layer = 2L
  )
  result <- whep::read_lpjml_hydrology(
    "swc",
    run_dir = cube$dir,
    years = 1901L,
    first_year = cube$first_year,
    monthly = TRUE
  )

  testthat::expect_equal(nrow(result), cube$n_cells * 12 * cube$n_layer)
  testthat::expect_setequal(result$year, 1901L)
  testthat::expect_setequal(result$layer, seq_len(cube$n_layer))
  decoded_layer <- result$value %/% 10000
  remainder <- result$value %% 10000
  decoded_year <- cube$first_year + remainder %/% 100
  decoded_month <- remainder %% 100
  testthat::expect_equal(decoded_layer, result$layer)
  testthat::expect_equal(decoded_year, result$year)
  testthat::expect_equal(decoded_month, result$month)
})

testthat::test_that("cft_nir exposes and preserves a CFT band, not a soil layer", {
  injected <- tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    month = 1:2,
    layer = 1:2
  ) |>
    dplyr::mutate(value = layer * 10 + month)

  monthly <- whep::read_lpjml_hydrology(
    "cft_nir",
    data = injected,
    monthly = TRUE
  )
  annual <- whep::read_lpjml_hydrology(
    "cft_nir",
    data = injected,
    monthly = FALSE
  )

  testthat::expect_true("band" %in% names(monthly))
  testthat::expect_false("layer" %in% names(monthly))
  testthat::expect_setequal(monthly$band, 1:2)
  testthat::expect_equal(nrow(annual), 2L)
  testthat::expect_setequal(annual$band, 1:2)
  testthat::expect_equal(
    dplyr::arrange(annual, band)$value,
    c(23, 43)
  )
})

testthat::test_that("years=NULL still reads every year (regression guard)", {
  cube <- .lpjml_hydro_multiyear_fixture(first_year = 1900L, n_years = 3L)
  result <- whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = NULL,
    first_year = cube$first_year,
    monthly = TRUE
  )

  testthat::expect_equal(nrow(result), cube$n_cells * 12 * cube$n_years)
  testthat::expect_setequal(result$year, 1900:1902)
})

testthat::test_that("non-contiguous years still returns only those years", {
  cube <- .lpjml_hydro_multiyear_fixture(first_year = 1900L, n_years = 3L)
  result <- whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = c(1900L, 1902L),
    first_year = cube$first_year,
    monthly = TRUE
  )

  # The NetCDF-level slice over-fetches 1900:1902 (the covering contiguous
  # range), but .filter_years_if_present() narrows it back down to exactly
  # the requested non-contiguous years.
  testthat::expect_setequal(result$year, c(1900L, 1902L))
  testthat::expect_equal(nrow(result), cube$n_cells * 12 * 2)
})

testthat::test_that("annual read sums the 12 months per cell", {
  testthat::skip_if_not_installed("pointblank")
  cube <- .lpjml_hydro_fixture_cube()
  result <- whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = 1901L,
    first_year = 1901L,
    monthly = FALSE
  )

  pointblank::expect_col_exists(result, c("lon", "lat", "year", "value"))
  testthat::expect_false("month" %in% names(result))
  testthat::expect_equal(nrow(result), cube$n_cells)
  pointblank::expect_col_vals_gt(result, "value", 0)

  monthly <- whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = 1901L,
    first_year = 1901L,
    monthly = TRUE
  )
  annual_from_monthly <- monthly |>
    dplyr::summarise(value = sum(value), .by = c(lon, lat, year)) |>
    dplyr::arrange(lon, lat)
  result <- dplyr::arrange(result, lon, lat)
  testthat::expect_equal(result$value, annual_from_monthly$value)
})

# LPJmL 6.x renamed mprec.nc's variable from `prec` to its CF short name `pr`.
# Both must read, because both versions' output can sit side by side on one
# machine and a run directory carries no version stamp to branch on.
testthat::test_that("precipitation reads under the 5.x name `prec`", {
  testthat::skip_if_not_installed("pointblank")
  cube <- .lpjml_hydro_fixture_cube(var_name = "prec", file = "mprec.nc")
  result <- whep::read_lpjml_hydrology(
    "prec",
    run_dir = cube$dir,
    years = 1901L,
    first_year = 1901L,
    monthly = TRUE
  )

  testthat::expect_equal(nrow(result), cube$n_cells * 12)
  pointblank::expect_col_vals_gte(result, "value", 0)
})

testthat::test_that("precipitation reads under the 6.x name `pr`", {
  testthat::skip_if_not_installed("pointblank")
  cube <- .lpjml_hydro_fixture_cube(var_name = "pr", file = "mprec.nc")
  result <- whep::read_lpjml_hydrology(
    "prec",
    run_dir = cube$dir,
    years = 1901L,
    first_year = 1901L,
    monthly = TRUE
  )

  testthat::expect_equal(nrow(result), cube$n_cells * 12)
  pointblank::expect_col_vals_gte(result, "value", 0)
})

# The failure this replaces was `argument is of length zero`, which named
# neither the variable nor the file. Listing what the file does contain is what
# makes the next rename cost one run to diagnose.
testthat::test_that("an unresolvable variable name aborts naming the file", {
  cube <- .lpjml_hydro_fixture_cube(var_name = "totally_new", file = "mprec.nc")

  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "prec",
      run_dir = cube$dir,
      years = 1901L,
      first_year = 1901L,
      monthly = TRUE
    ),
    "totally_new"
  )
})

# Write a tiny annual per-CFT NetCDF (2 lon x 2 lat x 3 band x n_years), the
# shape LPJmL writes for cft_consump_water_*: one time step per year, mm/yr,
# with the band names carried in NamePFT the way a real run does.
.lpjml_hydro_cft_fixture <- function(
  var_name = "consump_water_g",
  file = "cft_consump_water_g.nc",
  first_year = 1901L,
  n_years = 3L,
  band_names = c("rainfed maize", "rainfed grassland", "irrigated grassland")
) {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  lon <- c(-179.75, -179.25)
  lat <- c(0.25, 0.75)
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  dim_pft <- ncdf4::ncdim_def("pft", "", seq_along(band_names))
  dim_len <- ncdf4::ncdim_def("len", "", seq_len(max(nchar(band_names))))
  dim_time <- ncdf4::ncdim_def("time", "years", seq_len(n_years))
  var <- ncdf4::ncvar_def(
    var_name,
    "mm/yr",
    list(dim_lon, dim_lat, dim_pft, dim_time),
    missval = -9999
  )
  name_var <- ncdf4::ncvar_def(
    "NamePFT",
    "",
    list(dim_len, dim_pft),
    prec = "char"
  )
  path <- file.path(dir, file)
  nc <- ncdf4::nc_create(path, list(var, name_var))
  # value = band * 100 + year offset, so band and year are both identifiable.
  vals <- array(
    rep(seq_along(band_names) * 100, each = length(lon) * length(lat)) +
      rep(
        seq_len(n_years) - 1L,
        each = length(lon) * length(lat) * length(band_names)
      ),
    dim = c(length(lon), length(lat), length(band_names), n_years)
  )
  ncdf4::ncvar_put(nc, var, vals)
  ncdf4::ncvar_put(nc, name_var, band_names)
  ncdf4::nc_close(nc)
  list(dir = dir, n_cells = length(lon) * length(lat), band_names = band_names)
}

testthat::test_that("annual per-CFT cube decodes years, not months", {
  cube <- .lpjml_hydro_cft_fixture(n_years = 3L)

  result <- whep::read_lpjml_hydrology(
    "cft_consump_water_g",
    run_dir = cube$dir,
    first_year = 1901L
  )

  # One row per cell-band-year, and no month axis invented from an annual file.
  testthat::expect_false("month" %in% names(result))
  testthat::expect_setequal(result$year, 1901:1903)
  testthat::expect_equal(nrow(result), cube$n_cells * 3L * 3L)
})

testthat::test_that("per-CFT bands are named from the file, not by index", {
  cube <- .lpjml_hydro_cft_fixture()

  result <- whep::read_lpjml_hydrology(
    "cft_consump_water_g",
    run_dir = cube$dir,
    first_year = 1901L
  )

  testthat::expect_true(all(c("band", "band_name") %in% names(result)))
  testthat::expect_setequal(result$band_name, cube$band_names)
  # Band 2 is grassland here; its value encodes band 2 (200 + year offset).
  grass <- dplyr::filter(
    result,
    band_name == "rainfed grassland",
    year == 1901L
  )
  testthat::expect_equal(unique(grass$value), 200)
  testthat::expect_equal(unique(grass$band), 2L)
})

testthat::test_that("years= slices an annual cube on the annual time axis", {
  cube <- .lpjml_hydro_cft_fixture(first_year = 1901L, n_years = 5L)

  result <- whep::read_lpjml_hydrology(
    "cft_consump_water_g",
    run_dir = cube$dir,
    first_year = 1901L,
    years = 1903L
  )

  # A monthly time index would have read the wrong slice entirely.
  testthat::expect_setequal(result$year, 1903L)
  grass <- dplyr::filter(result, band_name == "rainfed grassland")
  testthat::expect_equal(unique(grass$value), 202)
})

testthat::test_that("a year past the run's end aborts naming the coverage", {
  # WHEP's LPJmL runs end in 2009, 2018 and 2023 and sit side by side, so
  # whether a year exists depends on which run `run_dir` names. Before #598
  # this reached ncdf4 as an out-of-bounds start=/count= and died with
  # "NetCDF: Start+count exceeds dimension bound", naming neither the run,
  # the coverage, nor the offending years.
  cube <- .lpjml_hydro_multiyear_fixture(first_year = 1900L, n_years = 3L)

  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = cube$dir,
      years = 1905L,
      first_year = cube$first_year
    ),
    "1900-1902"
  )
  # A partially covered request is caught too: the covered part must not come
  # back as a silently truncated series.
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = cube$dir,
      years = 1901:1905,
      first_year = cube$first_year
    ),
    "3 requested years outside the run's coverage"
  )
  # Years before the run starts are equally out of coverage.
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = cube$dir,
      years = c(1850L, 1901L),
      first_year = cube$first_year
    ),
    "1 requested year outside the run's coverage"
  )
})

testthat::test_that("coverage is read from the annual axis for annual cubes", {
  # steps_per_year = 1 for the per-CFT consumptive-water cubes: dividing the
  # 5-step time axis by 12 would report a one-year run and reject year 2.
  cube <- .lpjml_hydro_cft_fixture(first_year = 1901L, n_years = 5L)

  testthat::expect_no_error(
    whep::read_lpjml_hydrology(
      "cft_consump_water_g",
      run_dir = cube$dir,
      first_year = 1901L,
      years = 1905L
    )
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "cft_consump_water_g",
      run_dir = cube$dir,
      first_year = 1901L,
      years = 1906L
    ),
    "1901-1905"
  )
})

# Write the three actual-evapotranspiration component cubes into one run
# directory, each holding a single constant value, so "aet" must come back as
# their sum.
.lpjml_hydro_aet_fixture <- function(first_year = 1900L, n_years = 3L) {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  lon <- c(-179.75, -179.25)
  lat <- c(0.25, 0.75)
  n_time <- n_years * 12L
  spec <- tibble::tribble(
    ~var_name, ~file, ~value,
    "transp", "mtransp.nc", 1,
    "evap", "mevap.nc", 2,
    "interc", "minterc.nc", 4
  )
  purrr::pwalk(spec, function(var_name, file, value) {
    dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
    dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
    dim_time <- ncdf4::ncdim_def("time", "months", seq_len(n_time))
    var <- ncdf4::ncvar_def(
      var_name,
      "mm",
      list(dim_lon, dim_lat, dim_time),
      missval = -9999
    )
    nc <- ncdf4::nc_create(file.path(dir, file), list(var))
    ncdf4::ncvar_put(
      nc,
      var,
      array(value, dim = c(length(lon), length(lat), n_time))
    )
    ncdf4::nc_close(nc)
  })
  list(dir = dir, n_cells = length(lon) * length(lat), sum = 7)
}

testthat::test_that("aet sums its three components, and checks coverage", {
  # The synthetic "aet" reads three files rather than one, so the coverage
  # check has to fire per component; distinct constants make a dropped or
  # double-counted component visible in the sum.
  cube <- .lpjml_hydro_aet_fixture(first_year = 1900L, n_years = 3L)

  result <- whep::read_lpjml_hydrology(
    "aet",
    run_dir = cube$dir,
    years = 1901L,
    first_year = 1900L
  )
  testthat::expect_equal(nrow(result), cube$n_cells * 12)
  testthat::expect_equal(unique(result$value), cube$sum)

  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "aet",
      run_dir = cube$dir,
      years = 1905L,
      first_year = 1900L
    ),
    "outside the run's coverage"
  )
})

# ---- deriving the run's first year from the file's own time axis ------------

testthat::test_that(".lpjml_first_year decodes the LPJmL time stamp", {
  mk <- function(units, vals) {
    list(dim = list(time = list(units = units, vals = vals)))
  }
  # Annual output: mid-year offsets on a noleap calendar.
  testthat::expect_identical(
    whep:::.lpjml_first_year(mk("days since 1750-1-1 0:0:0", c(182, 547))),
    1750L
  )
  testthat::expect_identical(
    whep:::.lpjml_first_year(mk("days since 1901-1-1 0:0:0", 182)),
    1901L
  )
  # Monthly output starts 15 days in, still the reference year.
  testthat::expect_identical(
    whep:::.lpjml_first_year(mk("days since 1750-1-1 0:0:0", c(15, 45))),
    1750L
  )
  # No reference date, and no usable values: unanswerable, so NULL.
  testthat::expect_null(whep:::.lpjml_first_year(mk("years", 1)))
  testthat::expect_null(
    whep:::.lpjml_first_year(mk("days since 1750-1-1", numeric(0)))
  )
})

testthat::test_that(".lpjml_resolve_first_year prefers the caller", {
  mk <- function(units, vals) {
    list(dim = list(time = list(units = units, vals = vals)))
  }
  nc <- mk("days since 1750-1-1 0:0:0", 182)
  # An explicit value wins even when the file disagrees, so an odd file stays
  # readable.
  testthat::expect_identical(
    whep:::.lpjml_resolve_first_year(nc, 1901L),
    1901L
  )
  testthat::expect_identical(
    whep:::.lpjml_resolve_first_year(nc, NULL),
    1750L
  )
  # Unanswerable and unspecified must abort rather than fall back to a year
  # that is right for one run and wrong by 151 for another.
  testthat::expect_error(
    whep:::.lpjml_resolve_first_year(mk("years", 1), NULL, "mprec.nc"),
    "Cannot tell which year"
  )
})

# ---- a per-CFT cube whose water is all on one band is refused --------------

testthat::test_that("a single-band per-CFT cube aborts", {
  # cft_airrig_month as written on 2026-08-27 puts every crop's applied
  # irrigation on band 29. Summing over bands would hide it; charging one crop
  # for every crop's water would not be detectable downstream.
  broken <- tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~band, ~band_name, ~value,
    0.25, 0.25, 2010L, 7L, 29L, "irrigated others", 12.0,
    0.25, 0.25, 2010L, 7L, 2L, "irrigated rice", 0,
    0.25, 0.25, 2010L, 7L, 3L, "irrigated maize", 0
  )
  testthat::expect_error(
    whep:::.hydro_check_band_spread(broken, "cft_airrig_month"),
    "single band"
  )
  testthat::expect_error(
    whep:::.hydro_check_band_spread(broken, "cft_airrig_month"),
    "cft_nir"
  )
})

testthat::test_that("a properly split per-CFT cube passes", {
  ok <- tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~band, ~band_name, ~value,
    0.25, 0.25, 2010L, 7L, 29L, "irrigated others", 12.0,
    0.25, 0.25, 2010L, 7L, 2L, "irrigated rice", 40.0,
    0.25, 0.25, 2010L, 7L, 3L, "irrigated maize", 0
  )
  testthat::expect_no_error(
    whep:::.hydro_check_band_spread(ok, "cft_airrig_month")
  )
})

testthat::test_that("the guard leaves non-band variables alone", {
  # A crop-less monthly cube has one value per cell-month and no band at all.
  plain <- tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~value,
    0.25, 0.25, 2010L, 7L, 12.0
  )
  testthat::expect_no_error(whep:::.hydro_check_band_spread(plain, "irrig"))
  # And a single-band cube of a variable that is not per-CFT is not its
  # business either.
  one <- tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~band, ~value,
    0.25, 0.25, 2010L, 7L, 1L, 12.0
  )
  testthat::expect_no_error(whep:::.hydro_check_band_spread(one, "swc"))
})
# ---- partial years (whep#1073) ----------------------------------------
#
# Write a monthly cube whose time axis stops mid-year, the shape an
# interrupted or still-running LPJmL simulation leaves on disk. `n_steps` is
# deliberately not a multiple of 12.
.lpjml_hydro_partial_cube <- function(n_steps = 23L) {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  lon <- c(-179.75, -179.25)
  lat <- c(0.25, 0.75)
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  dim_time <- ncdf4::ncdim_def("time", "months", seq_len(n_steps))
  var <- ncdf4::ncvar_def(
    "seepage",
    "mm",
    list(dim_lon, dim_lat, dim_time),
    missval = -9999
  )
  path <- file.path(dir, "mseepage.nc")
  nc <- ncdf4::nc_create(path, list(var))
  ncdf4::ncvar_put(
    nc,
    var,
    array(1, dim = c(length(lon), length(lat), n_steps))
  )
  ncdf4::nc_close(nc)
  list(dir = dir, n_cells = length(lon) * length(lat))
}

testthat::test_that("an eleven-month year aborts rather than being summed", {
  cube <- .lpjml_hydro_partial_cube()

  expect_lattice_guard(
    # The short annual read is perfectly well-formed: the same row count as a
    # complete one, no NA, every value finite. Nothing but the lattice can
    # tell the second year is eleven months of seepage.
    well_formed = {
      short <- suppressWarnings(
        whep::read_lpjml_hydrology(
          "drainage",
          run_dir = cube$dir,
          first_year = 1901L,
          monthly = FALSE,
          partial_year = "warn"
        )
      )
      nrow(short) == cube$n_cells * 2L &&
        !anyNA(short$value) &&
        all(is.finite(short$value)) &&
        all(short$value[short$year == 1902L] == 11)
    },
    guard = whep::read_lpjml_hydrology(
      "drainage",
      run_dir = cube$dir,
      first_year = 1901L,
      monthly = FALSE
    )
  )
})

testthat::test_that("the abort names the absent cell-month and the remedy", {
  cube <- .lpjml_hydro_partial_cube()
  cnd <- rlang::catch_cnd(
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = cube$dir,
      first_year = 1901L,
      monthly = FALSE
    ),
    classes = "error"
  )
  testthat::expect_s3_class(cnd, "whep_incomplete_lattice")
  testthat::expect_setequal(cnd$missing$month, 12L)
  testthat::expect_setequal(cnd$missing$year, 1902L)
  testthat::expect_equal(nrow(cnd$missing), cube$n_cells)
  testthat::expect_match(conditionMessage(cnd), "drainage")
  testthat::expect_match(conditionMessage(cnd), "partial_year")
})

testthat::test_that("drop excludes the partial year and leaves the rest", {
  cube <- .lpjml_hydro_partial_cube()
  read_dropped <- function() {
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = cube$dir,
      first_year = 1901L,
      monthly = FALSE,
      partial_year = "drop"
    )
  }
  testthat::expect_message(read_dropped(), "Dropped")
  dropped <- suppressMessages(read_dropped())
  testthat::expect_equal(nrow(dropped), cube$n_cells)
  testthat::expect_setequal(dropped$year, 1901L)
  testthat::expect_true(all(dropped$value == 12))
})

testthat::test_that("a complete run is untouched by every policy", {
  cube <- .lpjml_hydro_fixture_cube()
  policies <- c("abort", "warn", "drop")
  results <- purrr::map(policies, function(policy) {
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = cube$dir,
      first_year = 1901L,
      monthly = FALSE,
      partial_year = policy
    )
  })
  testthat::expect_silent(
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = cube$dir,
      first_year = 1901L,
      monthly = FALSE
    )
  )
  testthat::expect_equal(results[[2]], results[[1]])
  testthat::expect_equal(results[[3]], results[[1]])
})

testthat::test_that("a monthly read is not judged against the lattice", {
  # The reader returns what the file holds; the caller of a monthly read is
  # the one who decides what a complete lattice means for its own aggregate.
  cube <- .lpjml_hydro_partial_cube()
  monthly <- whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    first_year = 1901L,
    monthly = TRUE
  )
  testthat::expect_equal(nrow(monthly), cube$n_cells * 23L)
})

testthat::test_that("an unknown partial_year policy is rejected", {
  cube <- .lpjml_hydro_fixture_cube()
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = cube$dir,
      first_year = 1901L,
      monthly = FALSE,
      partial_year = "ignore"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("fill-valued ocean cells are dropped, as in the CRU reader", {
  testthat::skip_if_not_installed("ncdf4")
  cube <- .lpjml_hydro_fixture_cube()
  path <- file.path(cube$dir, cube$file)
  nc <- ncdf4::nc_open(path, write = TRUE)
  # Cell (lon 2, lat 2) is ocean at every month: LPJmL's fill value.
  ncdf4::ncvar_put(
    nc,
    "seepage",
    rep(-9999, 12),
    start = c(2, 2, 1),
    count = c(1, 1, 12)
  )
  # Cell (lon 1, lat 1) is missing in one month only: still land.
  ncdf4::ncvar_put(nc, "seepage", -9999, start = c(1, 1, 1), count = c(1, 1, 1))
  ncdf4::nc_close(nc)

  result <- whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = 1901L,
    first_year = 1901L,
    monthly = TRUE
  )

  testthat::expect_equal(nrow(dplyr::distinct(result, lon, lat)), 3L)
  testthat::expect_false(any(result$lon == -179.25 & result$lat == 0.75))
})

# -- Pinned deep seepage (whep#1528) ------------------------------------------

# The fixture cube with the global attributes and the dated time axis every
# LPJmL output carries.
.lpjml_hydro_stamped_cube <- function(
  source = "LPJmL C Version 6.1.1",
  env = parent.frame()
) {
  testthat::skip_if_not_installed("ncdf4")
  cube <- .lpjml_hydro_fixture_cube(env = env)
  nc <- ncdf4::nc_open(file.path(cube$dir, cube$file), write = TRUE)
  if (!is.null(source)) {
    ncdf4::ncatt_put(nc, 0, "source", source)
  }
  ncdf4::ncatt_put(nc, "time", "units", "days since 1901-1-1 0:0:0")
  ncdf4::ncatt_put(nc, 0, "GIT_hash", "e6e6c42b")
  ncdf4::ncatt_put(nc, 0, "history", "Mon Aug 31 14:13:10 2026: ./bin/lpjml")
  ncdf4::nc_close(nc)
  cube
}

testthat::test_that("drainage without a run reads the seepage pin", {
  cube <- .lpjml_hydro_stamped_cube()
  pin <- whep:::.hydro_seepage_layer(cube$dir, years = 1901L)
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  requested <- NULL
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(alias, envvar, years = NULL) {
      requested <<- alias
      pin
    },
    .package = "whep"
  )

  from_pin <- whep::read_lpjml_hydrology(
    "drainage",
    years = 1901L,
    monthly = FALSE
  )
  from_run <- whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = 1901L,
    first_year = 1901L,
    monthly = FALSE
  )

  testthat::expect_identical(requested, "lpjml-seepage")
  testthat::expect_named(from_pin, c("lon", "lat", "year", "value"))
  testthat::expect_equal(
    dplyr::arrange(from_pin, lon, lat),
    dplyr::arrange(dplyr::select(from_run, lon, lat, year, value), lon, lat),
    ignore_attr = TRUE
  )
})

testthat::test_that("the seepage layer carries the run's vintage", {
  testthat::skip_if_not_installed("pointblank")
  cube <- .lpjml_hydro_stamped_cube()
  layer <- whep:::.hydro_seepage_layer(cube$dir, years = 1901L)

  pointblank::expect_col_vals_in_set(
    layer,
    "lpjml_version",
    "LPJmL C Version 6.1.1"
  )
  pointblank::expect_col_vals_in_set(layer, "lpjml_git_hash", "e6e6c42b")
  testthat::expect_match(
    unique(layer$lpjml_run),
    "started Mon Aug 31 14:13:10 2026$"
  )
  testthat::expect_equal(nrow(layer), cube$n_cells)
  pointblank::expect_col_vals_gt(layer, "seepage_mm", 0)
})

testthat::test_that("a run file with no source stamp is refused", {
  cube <- .lpjml_hydro_stamped_cube(source = NULL)
  testthat::expect_error(
    whep:::.hydro_seepage_layer(cube$dir, years = 1901L),
    class = "whep_lpjml_irrig_depth_vintage"
  )
})

testthat::test_that("a named run is never swapped for the seepage pin", {
  cube <- .lpjml_hydro_stamped_cube()
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(...) stop("pin must not be read"),
    .package = "whep"
  )
  withr::local_envvar(WHEP_LPJML_RUN_DIR = cube$dir)

  result <- whep::read_lpjml_hydrology(
    "drainage",
    years = 1901L,
    first_year = 1901L,
    monthly = FALSE
  )
  testthat::expect_equal(nrow(result), cube$n_cells)
})

testthat::test_that("the annual seepage pin refuses a monthly read", {
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(...) stop("pin must not be read"),
    .package = "whep"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology("drainage", years = 2010L, monthly = TRUE),
    class = "whep_lpjml_seepage_pin_annual"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      years = 2010L,
      monthly = FALSE,
      agg = "mean"
    ),
    class = "whep_lpjml_seepage_pin_annual"
  )
})

testthat::test_that("other variables still need a run", {
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(...) stop("pin must not be read"),
    .package = "whep"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology("runoff", years = 2010L, monthly = FALSE),
    "No LPJmL run directory available"
  )
})

testthat::test_that("a year outside the seepage pin aborts naming coverage", {
  pin <- tibble::tribble(
    ~lon, ~lat, ~year, ~seepage_mm, ~lpjml_version, ~lpjml_git_hash, ~lpjml_run,
    0.25, 0.25, 2010L, 120, "6.1.1", "e6e6c42b", "run"
  )
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(...) pin,
    .package = "whep"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      years = c(1840L, 2010L),
      monthly = FALSE
    ),
    class = "whep_lpjml_seepage_pin_coverage"
  )
})

testthat::test_that("an all-zero seepage pin is refused, not read as dry", {
  pin <- tibble::tribble(
    ~lon, ~lat, ~year, ~seepage_mm, ~lpjml_version, ~lpjml_git_hash, ~lpjml_run,
    0.25, 0.25, 2010L, 0, "6.1.1", "e6e6c42b", "run",
    0.75, 0.25, 2010L, 0, "6.1.1", "e6e6c42b", "run"
  )
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(...) pin,
    .package = "whep"
  )
  # Every cell-year is present, so a row-count check passes; the guard must
  # fire anyway.
  expect_supplied_guard(
    identity = nrow(pin) == 2L,
    guard = whep::read_lpjml_hydrology(
      "drainage",
      years = 2010L,
      monthly = FALSE
    )
  )
})

test_that(".read_hydro_one keeps each value at its own cell (#1643)", {
  skip_if_not_installed("ncdf4")
  purrr::walk(c(1L, 2L, 3L), function(n_lat) {
    lat <- 0.25 + (seq_len(n_lat) - 1) * 0.5
    four <- .test_lpjml_band_file(n_lat = n_lat) |>
      whep:::.read_hydro_one("depth", 1750L, 1750L, 1L) |>
      dplyr::filter(layer == 1L)
    three <- .test_lpjml_band_file(c("lon", "lat", "time"), n_lat) |>
      whep:::.read_hydro_one("depth", 1750L, 1750L, 1L)
    expected <- tidyr::expand_grid(lat = lat, lon = c(0.25, 0.75))
    for (out in list(four, three)) {
      expect_identical(out$lon, expected$lon)
      expect_identical(out$lat, expected$lat)
      expect_identical(out$value, as.numeric(seq_len(2L * n_lat)))
    }
    expect_identical(four$band_name, rep("rainfed grassland", 2L * n_lat))
  })
})

test_that(".read_hydro_one rejects reordered or unrecognized axes (#1643)", {
  skip_if_not_installed("ncdf4")
  layouts <- list(
    c("lat", "lon", "pft", "time"),
    c("lat", "lon", "time"),
    c("lon", "lat", "time", "pft"),
    c("x", "lat", "pft", "time")
  )
  purrr::walk(layouts, function(layout) {
    path <- .test_lpjml_band_file(layout)
    expect_error(
      whep:::.read_hydro_one(path, "depth", 1750L, 1750L, 1L),
      class = "whep_lpjml_band_dimensions"
    )
  })
  path <- .test_lpjml_band_file(c("lat", "lon", "pft", "time"), n_lat = 3L)
  expect_error(
    whep:::.read_hydro_one(path, "depth", 1750L, 1750L, 1L),
    class = "whep_lpjml_band_dimensions"
  )
})

test_that(".hydro_slab_to_long land filtering handles partial-NA and all-ocean slabs", {
  lon <- c(-1.75, -1.25, -0.75)
  lat <- c(40.25, 40.75)
  slab <- array(NA_real_, dim = c(3L, 2L, 2L, 2L))
  # Cell (1, 1) present at slice 1; cell (3, 2) only present at last slice.
  slab[1L, 1L, 1L, 1L] <- 10
  slab[3L, 2L, 2L, 2L] <- 25
  dt <- whep:::.hydro_slab_to_long(
    slab,
    lon,
    lat,
    n_time = 2L,
    first_year = 2000L,
    steps_per_year = 12L
  )
  expect_s3_class(dt, "data.table")
  expect_identical(nrow(dt), 2L * 2L * 2L)
  expect_identical(unique(dt$lon), c(-1.75, -0.75))
  expect_identical(unique(dt$lat), c(40.25, 40.75))
  expect_identical(sum(dt$value, na.rm = TRUE), 35)

  empty_slab <- array(NA_real_, dim = c(3L, 2L, 2L, 2L))
  empty_dt <- whep:::.hydro_slab_to_long(
    empty_slab,
    lon,
    lat,
    n_time = 2L,
    first_year = 2000L,
    steps_per_year = 12L
  )
  expect_identical(nrow(empty_dt), 0L)
})

test_that("read_lpjml_hydrology annual aggregation carries restricted access without selfref", {
  monthly_tbl <- tibble::tibble(
    lon = rep(c(-3.75, -3.25), each = 12L),
    lat = rep(c(40.25, 40.75), each = 12L),
    year = rep(2010L, 24L),
    month = rep(1L:12L, times = 2L),
    value = seq_len(24L) * 1.5
  )
  restricted <- whep::whep_carry_access(
    dplyr::mutate(monthly_tbl, data_access = "restricted")
  )
  out_sum <- whep::read_lpjml_hydrology(
    "drainage",
    data = restricted,
    monthly = FALSE,
    agg = "sum"
  )
  expect_identical(whep::whep_data_access(out_sum), "restricted")
  expect_null(attr(out_sum, ".internal.selfref"))
  expect_equal(out_sum$value, c(sum(1:12 * 1.5), sum(13:24 * 1.5)))

  partial_res <- restricted[-24L, ]
  out_drop <- suppressMessages(whep::read_lpjml_hydrology(
    "drainage",
    data = partial_res,
    monthly = FALSE,
    partial_year = "drop"
  ))
  expect_identical(whep::whep_data_access(out_drop), "restricted")
  expect_null(attr(out_drop, ".internal.selfref"))
  expect_identical(nrow(out_drop), 1L)
  expect_equal(out_drop$value, sum(1:12 * 1.5))

  empty_res <- restricted[0L, ]
  out_empty <- whep::read_lpjml_hydrology(
    "drainage",
    data = empty_res,
    monthly = FALSE,
    partial_year = "drop"
  )
  expect_identical(whep::whep_data_access(out_empty), "restricted")
  expect_identical(nrow(out_empty), 0L)
})

# -- Offline invariants, multi-cube conservation, edge cases, and mocks -------

.lh_write_nc <- function(
  dir,
  file,
  var_name,
  vals,
  lon,
  lat,
  time_vals,
  time_units = "days since 1901-1-1 0:0:0",
  band_names = NULL,
  missval = -9999
) {
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  dim_time <- ncdf4::ncdim_def("time", time_units, time_vals)
  is_4d <- length(dim(vals)) == 4L
  if (is_4d) {
    n_b <- dim(vals)[[3L]]
    dim_b <- ncdf4::ncdim_def("pft", "", seq_len(n_b))
    dims <- list(dim_lon, dim_lat, dim_b, dim_time)
  } else {
    dims <- list(dim_lon, dim_lat, dim_time)
  }
  v_def <- ncdf4::ncvar_def(var_name, "mm", dims, missval = missval)
  vars <- list(v_def)
  if (is_4d && !is.null(band_names)) {
    dim_len <- ncdf4::ncdim_def("len", "", seq_len(max(nchar(band_names))))
    nm_def <- ncdf4::ncvar_def(
      "NamePFT",
      "",
      list(dim_len, dim_b),
      prec = "char"
    )
    vars <- list(v_def, nm_def)
  }
  path <- file.path(dir, file)
  nc <- ncdf4::nc_create(path, vars)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  ncdf4::ncvar_put(nc, v_def, vals)
  if (is_4d && !is.null(band_names)) {
    ncdf4::ncvar_put(nc, nm_def, band_names)
  }
  path
}

testthat::test_that("read_lpjml_hydrology example = TRUE returns valid fixture", {
  ex <- whep::read_lpjml_hydrology(example = TRUE)
  testthat::expect_s3_class(ex, "tbl_df")
  testthat::expect_null(attr(ex, ".internal.selfref"))
  testthat::expect_named(ex, c("lon", "lat", "year", "month", "value"))
  testthat::expect_gt(nrow(ex), 0L)
  testthat::expect_true(all(is.finite(ex$value) & ex$value >= 0))
  testthat::expect_identical(whep::whep_data_access(ex), "unknown")
})

testthat::test_that("hydrology annual aggregation conserves water mass and linearity", {
  monthly <- tidyr::expand_grid(
    lon = c(-5.75, -5.25),
    lat = c(38.25, 38.75),
    year = c(2000L, 2001L),
    month = 1L:12L
  ) |>
    dplyr::mutate(
      value = (lon + 6) * 10 + (lat - 38) * 5 + (year - 1999) + month * 0.5
    )

  ann_sum <- whep::read_lpjml_hydrology(
    "drainage",
    data = monthly,
    monthly = FALSE,
    agg = "sum"
  )
  ann_mean <- whep::read_lpjml_hydrology(
    "drainage",
    data = monthly,
    monthly = FALSE,
    agg = "mean"
  )

  # Total water conservation and exact sum = 12 * mean identity per cell-year.
  testthat::expect_equal(
    sum(ann_sum$value),
    sum(monthly$value),
    tolerance = 1e-12
  )
  testthat::expect_equal(ann_sum$value, 12 * ann_mean$value, tolerance = 1e-12)
  testthat::expect_true(all(ann_sum$value >= 0))
  testthat::expect_true(all(ann_mean$value >= 0))

  # Scaling linearity: scaling monthly fluxes by k scales sum and mean by k.
  scale_k <- 2.75
  scaled <- dplyr::mutate(monthly, value = value * scale_k)
  ann_sum_s <- whep::read_lpjml_hydrology(
    "drainage",
    data = scaled,
    monthly = FALSE,
    agg = "sum"
  )
  ann_mean_s <- whep::read_lpjml_hydrology(
    "drainage",
    data = scaled,
    monthly = FALSE,
    agg = "mean"
  )
  testthat::expect_equal(
    ann_sum_s$value,
    scale_k * ann_sum$value,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ann_mean_s$value,
    scale_k * ann_mean$value,
    tolerance = 1e-12
  )

  # Zero-flux preservation.
  zeroed <- dplyr::mutate(monthly, value = 0)
  ann_zero <- whep::read_lpjml_hydrology(
    "drainage",
    data = zeroed,
    monthly = FALSE,
    agg = "sum"
  )
  testthat::expect_true(all(ann_zero$value == 0))

  # Row-order invariance (determinism).
  perm <- c(seq(2L, nrow(monthly), by = 2L), seq(1L, nrow(monthly), by = 2L))
  ann_perm <- whep::read_lpjml_hydrology(
    "drainage",
    data = monthly[perm, ],
    monthly = FALSE,
    agg = "sum"
  )
  testthat::expect_equal(
    dplyr::arrange(ann_perm, lon, lat, year),
    dplyr::arrange(ann_sum, lon, lat, year),
    tolerance = 1e-12
  )
})

testthat::test_that("AET satisfies cell-month and annual additivity across varying cubes", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  lon <- c(-3.75, -3.25)
  lat <- c(40.25, 40.75)
  n_time <- 24L
  t_vals <- seq(15, by = 30, length.out = n_time)
  base_idx <- seq_len(length(lon) * length(lat) * n_time)
  tr_arr <- array(base_idx * 0.25, dim = c(2L, 2L, n_time))
  ev_arr <- array(base_idx * 0.15 + 1, dim = c(2L, 2L, n_time))
  in_arr <- array(base_idx * 0.05 + 0.5, dim = c(2L, 2L, n_time))

  .lh_write_nc(dir, "mtransp.nc", "transp", tr_arr, lon, lat, t_vals)
  .lh_write_nc(dir, "mevap.nc", "evap", ev_arr, lon, lat, t_vals)
  .lh_write_nc(dir, "minterc.nc", "interc", in_arr, lon, lat, t_vals)

  aet_m <- whep::read_lpjml_hydrology("aet", run_dir = dir, monthly = TRUE) |>
    dplyr::arrange(lon, lat, year, month)
  tr_m <- whep::read_lpjml_hydrology("transp", run_dir = dir, monthly = TRUE) |>
    dplyr::arrange(lon, lat, year, month)
  ev_m <- whep::read_lpjml_hydrology("evap", run_dir = dir, monthly = TRUE) |>
    dplyr::arrange(lon, lat, year, month)
  in_m <- whep::read_lpjml_hydrology("interc", run_dir = dir, monthly = TRUE) |>
    dplyr::arrange(lon, lat, year, month)

  testthat::expect_equal(
    aet_m$value,
    tr_m$value + ev_m$value + in_m$value,
    tolerance = 1e-5
  )
  testthat::expect_true(all(aet_m$value >= 0))
  testthat::expect_null(attr(aet_m, ".internal.selfref"))

  # Annual AET sum equals sum of annual component sums.
  aet_y <- whep::read_lpjml_hydrology("aet", run_dir = dir, monthly = FALSE) |>
    dplyr::arrange(lon, lat, year)
  tr_y <- whep::read_lpjml_hydrology(
    "transp",
    run_dir = dir,
    monthly = FALSE
  ) |>
    dplyr::arrange(lon, lat, year)
  ev_y <- whep::read_lpjml_hydrology("evap", run_dir = dir, monthly = FALSE) |>
    dplyr::arrange(lon, lat, year)
  in_y <- whep::read_lpjml_hydrology(
    "interc",
    run_dir = dir,
    monthly = FALSE
  ) |>
    dplyr::arrange(lon, lat, year)

  testthat::expect_equal(
    aet_y$value,
    tr_y$value + ev_y$value + in_y$value,
    tolerance = 1e-4
  )
  testthat::expect_equal(sum(aet_y$value), sum(aet_m$value), tolerance = 1e-4)
})

testthat::test_that("stand-weighted cft_airrig_month closes against whole-cell irrig", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  lon <- c(-3.75, -3.25)
  lat <- c(40.25, 40.75)
  bands <- c("rainfed rice", "irrigated maize", "irrigated wheat")
  t_m <- seq(15, by = 30, length.out = 12L)
  t_y <- 182

  # Stand fractions per cell-band summing to <= 1.
  frac_arr <- array(0, dim = c(2L, 2L, 3L, 1L))
  frac_arr[,, 1L, 1L] <- 0.2
  frac_arr[,, 2L, 1L] <- 0.3
  frac_arr[,, 3L, 1L] <- 0.5

  # Per-stand monthly applied irrigation (mm/month on own stand).
  cft_arr <- array(0, dim = c(2L, 2L, 3L, 12L))
  for (m in 1L:12L) {
    cft_arr[,, 1L, m] <- 5 + m
    cft_arr[,, 2L, m] <- 10 + 2 * m
    cft_arr[,, 3L, m] <- 2 + 0.5 * m
  }

  # Whole-cell applied irrigation = stand-weighted sum over bands.
  cell_arr <- array(0, dim = c(2L, 2L, 12L))
  for (m in 1L:12L) {
    cell_arr[,, m] <- frac_arr[,, 1L, 1L] *
      cft_arr[,, 1L, m] +
      frac_arr[,, 2L, 1L] * cft_arr[,, 2L, m] +
      frac_arr[,, 3L, 1L] * cft_arr[,, 3L, m]
  }

  .lh_write_nc(
    dir,
    "cftfrac.nc",
    "CFTfrac",
    frac_arr,
    lon,
    lat,
    t_y,
    band_names = bands
  )
  .lh_write_nc(
    dir,
    "cft_airrig_month.nc",
    "irrig",
    cft_arr,
    lon,
    lat,
    t_m,
    band_names = bands
  )
  .lh_write_nc(dir, "mirrig.nc", "irrig", cell_arr, lon, lat, t_m)

  sf_tbl <- whep::read_lpjml_hydrology("stand_frac", run_dir = dir)
  cft_tbl <- whep::read_lpjml_hydrology(
    "cft_airrig_month",
    run_dir = dir,
    monthly = TRUE
  )
  irr_tbl <- whep::read_lpjml_hydrology("irrig", run_dir = dir, monthly = TRUE)

  testthat::expect_false("month" %in% names(sf_tbl))
  testthat::expect_true(all(
    c("month", "band", "band_name") %in% names(cft_tbl)
  ))
  testthat::expect_setequal(cft_tbl$band_name, bands)

  weighted <- cft_tbl |>
    dplyr::inner_join(
      dplyr::rename(sf_tbl, stand_frac = "value"),
      by = c("lon", "lat", "year", "band", "band_name")
    ) |>
    dplyr::summarise(
      value = sum(.data$value * .data$stand_frac),
      .by = c("lon", "lat", "year", "month")
    ) |>
    dplyr::arrange(lon, lat, year, month)
  irr_ord <- dplyr::arrange(irr_tbl, lon, lat, year, month)
  testthat::expect_equal(weighted$value, irr_ord$value, tolerance = 1e-5)

  # Annual aggregation of cft_airrig_month preserves band and band_name.
  cft_ann <- whep::read_lpjml_hydrology(
    "cft_airrig_month",
    run_dir = dir,
    monthly = FALSE
  )
  testthat::expect_false("month" %in% names(cft_ann))
  testthat::expect_true(all(c("band", "band_name") %in% names(cft_ann)))
  testthat::expect_equal(nrow(cft_ann), length(lon) * length(lat) * 3L)
})

testthat::test_that("6.x variable aliases and mapped soil/runoff variables read cleanly", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  lon <- c(0.25, 0.75)
  lat <- c(40.25, 40.75)
  t_m <- seq(15, by = 30, length.out = 12L)
  t_y <- c(182, 547)
  bands <- c("rainfed wheat", "irrigated rice")

  arr_m <- array(seq_len(2L * 2L * 12L) * 0.5, dim = c(2L, 2L, 12L))
  arr_temp <- array(seq(-5, 18.5, length.out = 48L), dim = c(2L, 2L, 12L))
  arr_cft <- array(seq_len(2L * 2L * 2L * 2L), dim = c(2L, 2L, 2L, 2L))

  .lh_write_nc(dir, "mrunoff_surf.nc", "runoff_surf", arr_m, lon, lat, t_m)
  .lh_write_nc(dir, "mrunoff_lat.nc", "runoff_lat", arr_m, lon, lat, t_m)
  .lh_write_nc(dir, "pet.nc", "PET", arr_m, lon, lat, t_m)
  .lh_write_nc(dir, "soiltemp1.nc", "soiltemp1", arr_temp, lon, lat, t_m)
  .lh_write_nc(dir, "soiltemp2.nc", "soiltemp2", arr_temp, lon, lat, t_m)
  .lh_write_nc(
    dir,
    "cft_nir.nc",
    "cft_nir",
    arr_cft,
    lon,
    lat,
    t_y,
    band_names = bands
  )
  .lh_write_nc(
    dir,
    "cft_consump_water_b.nc",
    "cft_consump_water_b",
    arr_cft,
    lon,
    lat,
    t_y,
    band_names = bands
  )
  .lh_write_nc(
    dir,
    "cft_consump_water_g.nc",
    "cft_consump_water_g",
    arr_cft,
    lon,
    lat,
    t_y,
    band_names = bands
  )

  for (v in c("runoff_surf", "runoff_lat", "pet", "soiltemp1", "soiltemp2")) {
    out <- whep::read_lpjml_hydrology(v, run_dir = dir, monthly = TRUE)
    testthat::expect_equal(nrow(out), 48L)
    testthat::expect_setequal(out$year, 1901L)
  }
  st1_ann <- whep::read_lpjml_hydrology(
    "soiltemp1",
    run_dir = dir,
    monthly = FALSE,
    agg = "mean"
  )
  testthat::expect_true(all(is.finite(st1_ann$value)))

  for (v in c("cft_nir", "cft_consump_water_b", "cft_consump_water_g")) {
    out <- whep::read_lpjml_hydrology(v, run_dir = dir, monthly = FALSE)
    testthat::expect_false("month" %in% names(out))
    testthat::expect_setequal(out$year, c(1901L, 1902L))
    testthat::expect_setequal(out$band_name, bands)
    testthat::expect_equal(nrow(out), 16L)
  }
})

testthat::test_that("swc defaults to annual mean and respects explicit agg = sum", {
  swc <- tidyr::expand_grid(
    lon = -3.75,
    lat = 40.25,
    year = 2010L,
    layer = 1L:2L,
    month = 1L:12L
  ) |>
    dplyr::mutate(value = dplyr::if_else(layer == 1L, 0.25, 0.5 + month * 0.02))

  ann_default <- whep::read_lpjml_hydrology("swc", data = swc, monthly = FALSE)
  ann_mean <- whep::read_lpjml_hydrology(
    "swc",
    data = swc,
    monthly = FALSE,
    agg = "mean"
  )
  ann_sum <- whep::read_lpjml_hydrology(
    "swc",
    data = swc,
    monthly = FALSE,
    agg = "sum"
  )

  testthat::expect_identical(ann_default, ann_mean)
  testthat::expect_equal(ann_default$value, c(0.25, 0.63), tolerance = 1e-12)
  testthat::expect_equal(
    ann_sum$value,
    12 * ann_default$value,
    tolerance = 1e-12
  )
  testthat::expect_true(all(ann_default$value >= 0 & ann_default$value <= 1))

  # Partial layer triggers partial_year policy per (lon, lat, year, layer).
  swc_partial <- swc[!(swc$layer == 2L & swc$month == 12L), ]
  testthat::expect_error(
    whep::read_lpjml_hydrology("swc", data = swc_partial, monthly = FALSE),
    class = "whep_incomplete_lattice"
  )
  testthat::expect_warning(
    warned <- whep::read_lpjml_hydrology(
      "swc",
      data = swc_partial,
      monthly = FALSE,
      partial_year = "warn"
    ),
    class = "whep_incomplete_lattice"
  )
  testthat::expect_equal(nrow(warned), 2L)
  dropped <- suppressMessages(whep::read_lpjml_hydrology(
    "swc",
    data = swc_partial,
    monthly = FALSE,
    partial_year = "drop"
  ))
  testthat::expect_identical(dropped$layer, 1L)
  testthat::expect_equal(dropped$value, 0.25)
})

testthat::test_that("per-CFT partial_year and band-spread edge cases behave strictly", {
  # Partial month on one band only aborts or drops solely that band-year.
  cft_m <- dplyr::bind_rows(
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      year = 2010L,
      month = 1L:12L,
      band = 1L,
      band_name = "rainfed rice",
      value = 2
    ),
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      year = 2010L,
      month = 1L:11L,
      band = 2L,
      band_name = "irrigated maize",
      value = 5
    )
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "cft_airrig_month",
      data = cft_m,
      monthly = FALSE
    ),
    class = "whep_incomplete_lattice"
  )
  dropped <- suppressMessages(whep::read_lpjml_hydrology(
    "cft_airrig_month",
    data = cft_m,
    monthly = FALSE,
    partial_year = "drop"
  ))
  testthat::expect_identical(dropped$band, 1L)
  testthat::expect_equal(dropped$value, 24)

  # Single-band guard edge cases: all-zero, all-NA, single-band pass;
  # multi-band with only one positive band (even without band_name or via layer)
  # aborts.
  all_zero <- tibble::tribble(
    ~lon, ~lat, ~year, ~band, ~value,
    0.25, 0.25, 2010L, 1L, 0,
    0.25, 0.25, 2010L, 2L, 0
  )
  testthat::expect_no_error(
    whep::read_lpjml_hydrology("cft_nir", data = all_zero, monthly = TRUE)
  )
  all_na <- dplyr::mutate(all_zero, value = NA_real_)
  testthat::expect_no_error(
    whep::read_lpjml_hydrology("cft_nir", data = all_na, monthly = TRUE)
  )
  single_band <- all_zero[1L, ] |> dplyr::mutate(value = 15)
  testthat::expect_no_error(
    whep::read_lpjml_hydrology("cft_nir", data = single_band, monthly = TRUE)
  )
  one_live_layer <- tibble::tribble(
    ~lon, ~lat, ~year, ~layer, ~value,
    0.25, 0.25, 2010L, 1L, 15,
    0.25, 0.25, 2010L, 2L, 0
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "cft_nir",
      data = one_live_layer,
      monthly = TRUE
    ),
    "single band"
  )
})

testthat::test_that("edge cases: all-ocean, 1x1 NetCDF, 0-row, NA/Inf/negative values", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  t_m <- seq(15, by = 30, length.out = 12L)

  # All-ocean NetCDF returns typed 0-row tibble in both monthly & annual modes.
  ocean <- array(-9999, dim = c(2L, 2L, 12L))
  .lh_write_nc(
    dir,
    "mseepage.nc",
    "seepage",
    ocean,
    c(0.25, 0.75),
    c(0.25, 0.75),
    t_m
  )
  oc_m <- whep::read_lpjml_hydrology("drainage", run_dir = dir, monthly = TRUE)
  oc_a <- whep::read_lpjml_hydrology("drainage", run_dir = dir, monthly = FALSE)
  testthat::expect_identical(nrow(oc_m), 0L)
  testthat::expect_named(oc_m, c("lon", "lat", "year", "month", "value"))
  testthat::expect_identical(nrow(oc_a), 0L)
  testthat::expect_named(oc_a, c("lon", "lat", "year", "value"))
  testthat::expect_null(attr(oc_m, ".internal.selfref"))
  testthat::expect_null(attr(oc_a, ".internal.selfref"))

  # Single-cell (1x1) 3-D monthly and 4-D single-year annual NetCDF cubes.
  dir1 <- withr::local_tempdir()
  arr1_m <- array(seq_len(12L) * 1.5, dim = c(1L, 1L, 12L))
  .lh_write_nc(dir1, "mprec.nc", "pr", arr1_m, 0.25, 40.25, t_m)
  out1_m <- whep::read_lpjml_hydrology("prec", run_dir = dir1, monthly = TRUE)
  testthat::expect_identical(nrow(out1_m), 12L)
  testthat::expect_equal(out1_m$value, seq_len(12L) * 1.5)

  arr1_cft <- array(c(10, 20), dim = c(1L, 1L, 2L, 1L))
  .lh_write_nc(
    dir1,
    "cft_consump_water_b.nc",
    "consump_water_b",
    arr1_cft,
    0.25,
    40.25,
    182,
    band_names = c("rainfed maize", "irrigated maize")
  )
  out1_cft <- whep::read_lpjml_hydrology(
    "cft_consump_water_b",
    run_dir = dir1,
    years = 1901L
  )
  testthat::expect_identical(nrow(out1_cft), 2L)
  testthat::expect_equal(out1_cft$value, c(10, 20))

  # 0-row injected data for monthly and annual variables across all policies.
  empty_m <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    month = integer(),
    value = numeric()
  )
  for (pol in c("abort", "warn", "drop")) {
    res0 <- whep::read_lpjml_hydrology(
      "drainage",
      data = empty_m,
      monthly = FALSE,
      partial_year = pol
    )
    testthat::expect_identical(nrow(res0), 0L)
    testthat::expect_named(res0, c("lon", "lat", "year", "value"))
  }
  empty_cft <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    band = integer(),
    value = numeric()
  )
  res0_cft <- whep::read_lpjml_hydrology(
    "cft_consump_water_g",
    data = empty_cft,
    monthly = FALSE
  )
  testthat::expect_identical(nrow(res0_cft), 0L)
  testthat::expect_named(res0_cft, c("lon", "lat", "year", "band", "value"))

  # NA, NaN, Inf, and negative values propagate accurately in complete years.
  spec_tbl <- dplyr::bind_rows(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      year = 2000L,
      month = 1L:12L,
      value = c(NA_real_, rep(2, 11L))
    ),
    tibble::tibble(
      lon = 0.75,
      lat = 40.25,
      year = 2000L,
      month = 1L:12L,
      value = c(Inf, rep(2, 11L))
    ),
    tibble::tibble(
      lon = 1.25,
      lat = 40.25,
      year = 2000L,
      month = 1L:12L,
      value = c(NaN, rep(2, 11L))
    ),
    tibble::tibble(
      lon = 1.75,
      lat = 40.25,
      year = 2000L,
      month = 1L:12L,
      value = seq(-6, 5, by = 1)
    )
  )
  spec_sum <- whep::read_lpjml_hydrology(
    "soiltemp1",
    data = spec_tbl,
    monthly = FALSE,
    agg = "sum"
  ) |>
    dplyr::arrange(lon)
  spec_mean <- whep::read_lpjml_hydrology(
    "soiltemp1",
    data = spec_tbl,
    monthly = FALSE,
    agg = "mean"
  ) |>
    dplyr::arrange(lon)
  testthat::expect_true(is.na(spec_sum$value[[1L]]))
  testthat::expect_true(is.infinite(spec_sum$value[[2L]]))
  testthat::expect_true(is.nan(spec_sum$value[[3L]]))
  testthat::expect_equal(spec_sum$value[[4L]], -6)
  testthat::expect_equal(spec_mean$value[[4L]], -0.5)
})

testthat::test_that("validation aborts, time-axis offsets, and mocked restricted pin work", {
  testthat::skip_if_not_installed("ncdf4")
  # Invalid var and agg abort with rlang_error.
  testthat::expect_error(
    whep::read_lpjml_hydrology("not_a_var", data = tibble::tibble()),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      data = tibble::tibble(),
      agg = "median"
    ),
    class = "rlang_error"
  )

  # Missing NetCDF file in run_dir aborts naming the file.
  empty_dir <- withr::local_tempdir()
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = empty_dir,
      first_year = 1901L
    ),
    "not found"
  )

  # Time axis with non-zero first offset and 3-digit year reference.
  mk <- function(units, vals) {
    list(dim = list(time = list(units = units, vals = vals)))
  }
  testthat::expect_identical(
    whep:::.lpjml_first_year(mk("days since 1750-1-1 0:0:0", c(365, 730))),
    1751L
  )
  testthat::expect_identical(
    whep:::.lpjml_first_year(mk("days since 850-1-1 0:0:0", 15)),
    850L
  )
  testthat::expect_null(
    whep:::.lpjml_first_year(mk("days since 1901-1-1 0:0:0", NA_real_))
  )

  # Mocked seepage pin via local env: restricted provenance, missing vintage col,
  # years = NULL, years subset, and NA year abort.
  pin_base <- tibble::tribble(
    ~lon, ~lat, ~year, ~seepage_mm, ~lpjml_version, ~lpjml_git_hash, ~lpjml_run,
    0.25, 0.25, 2009L, 80, "6.1.1", "e6e6c42b", "run",
    0.25, 0.25, 2010L, 120, "6.1.1", "e6e6c42b", "run"
  )
  pin_res <- pin_base |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")
  call_log <- new.env(parent = emptyenv())
  call_log$n <- 0L

  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(alias, years = NULL) {
      call_log$n <- call_log$n + 1L
      call_log$alias <- alias
      call_log$years <- years
      pin_res
    },
    .package = "whep"
  )

  all_yrs <- whep::read_lpjml_hydrology(
    "drainage",
    years = NULL,
    monthly = FALSE
  )
  testthat::expect_identical(call_log$alias, "lpjml-seepage")
  testthat::expect_null(call_log$years)
  testthat::expect_equal(nrow(all_yrs), 2L)
  testthat::expect_identical(whep::whep_data_access(all_yrs), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(all_yrs),
    class = "whep_restricted_publish"
  )
  testthat::expect_null(attr(all_yrs, ".internal.selfref"))

  one_yr <- whep::read_lpjml_hydrology(
    "drainage",
    years = 2010L,
    monthly = FALSE
  )
  testthat::expect_identical(one_yr$year, 2010L)
  testthat::expect_equal(one_yr$value, 120)
  testthat::expect_identical(whep::whep_data_access(one_yr), "restricted")

  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      years = NA_integer_,
      monthly = FALSE
    ),
    class = "whep_lpjml_seepage_pin_coverage"
  )

  # Pin missing required vintage column aborts cleanly.
  pin_bad <- dplyr::select(pin_base, -"lpjml_git_hash")
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(alias, years = NULL) pin_bad,
    .package = "whep"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology("drainage", years = 2010L, monthly = FALSE),
    "lpjml_git_hash"
  )
})

testthat::test_that("restricted provenance survives monthly filtering and all-dropped partial years", {
  tbl <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    year = c(rep(2010L, 11L), rep(2011L, 11L)),
    month = c(1L:11L, 1L:11L),
    value = seq_len(22L) * 0.5,
    data_access = "restricted"
  ) |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")

  m_sub <- whep::read_lpjml_hydrology(
    "drainage",
    data = tbl,
    years = 2010L,
    monthly = TRUE
  )
  testthat::expect_identical(nrow(m_sub), 11L)
  testthat::expect_identical(whep::whep_data_access(m_sub), "restricted")

  m_none <- whep::read_lpjml_hydrology(
    "drainage",
    data = tbl,
    years = 2099L,
    monthly = TRUE
  )
  testthat::expect_identical(nrow(m_none), 0L)
  testthat::expect_identical(whep::whep_data_access(m_none), "restricted")

  # All cell-years incomplete + partial_year = "drop" -> 0 rows, restricted kept.
  all_drop <- suppressMessages(whep::read_lpjml_hydrology(
    "drainage",
    data = tbl,
    monthly = FALSE,
    partial_year = "drop"
  ))
  testthat::expect_identical(nrow(all_drop), 0L)
  testthat::expect_named(all_drop, c("lon", "lat", "year", "value"))
  testthat::expect_identical(whep::whep_data_access(all_drop), "restricted")
  testthat::expect_null(attr(all_drop, ".internal.selfref"))
})

testthat::test_that("data.table injected data strips selfref and aggregates (#2162)", {
  tbl <- tibble::tibble(
    lon = rep(c(-3.75, -3.25), each = 12L),
    lat = rep(c(40.25, 40.75), each = 12L),
    year = 2010L,
    month = rep(1L:12L, 2L),
    value = seq_len(24L) * 0.5
  )
  dt <- data.table::as.data.table(tbl)
  dt_snap <- data.table::copy(dt)

  out_m <- whep::read_lpjml_hydrology("drainage", data = dt, monthly = TRUE)
  out_a <- whep::read_lpjml_hydrology("drainage", data = dt, monthly = FALSE)
  out_mean <- whep::read_lpjml_hydrology(
    "drainage",
    data = dt,
    monthly = FALSE,
    agg = "mean"
  )
  out_0 <- whep::read_lpjml_hydrology(
    "drainage",
    data = dt[0L, ],
    monthly = FALSE
  )

  testthat::expect_identical(dt, dt_snap)
  for (obj in list(out_m, out_a, out_mean, out_0)) {
    testthat::expect_s3_class(obj, "tbl_df")
    testthat::expect_false(inherits(obj, "data.table"))
    testthat::expect_null(attr(obj, ".internal.selfref"))
  }
  testthat::expect_identical(
    out_m,
    whep::read_lpjml_hydrology("drainage", data = tbl, monthly = TRUE)
  )
  testthat::expect_identical(
    out_a,
    whep::read_lpjml_hydrology("drainage", data = tbl, monthly = FALSE)
  )
  testthat::expect_identical(
    out_mean,
    whep::read_lpjml_hydrology(
      "drainage",
      data = tbl,
      monthly = FALSE,
      agg = "mean"
    )
  )
})

testthat::test_that("seepage pin data.table strips selfref (#2162)", {
  pin_dt <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    year = 2010L,
    seepage_mm = 120,
    lpjml_version = "6.1.1",
    lpjml_git_hash = "e6e6c42b",
    lpjml_run = "run"
  )
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(...) pin_dt,
    .package = "whep"
  )
  pin_out <- whep::read_lpjml_hydrology(
    "drainage",
    years = 2010L,
    monthly = FALSE
  )
  testthat::expect_s3_class(pin_out, "tbl_df")
  testthat::expect_false(inherits(pin_out, "data.table"))
  testthat::expect_null(attr(pin_out, ".internal.selfref"))
  testthat::expect_equal(pin_out$value, 120)
})

testthat::test_that("NetCDF reads handle years = integer(0) without warnings (#2162)", {
  testthat::skip_if_not_installed("ncdf4")

  cube <- .lpjml_hydro_multiyear_fixture(first_year = 1901L, n_years = 1L)
  m0 <- testthat::expect_no_warning(whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = integer(0),
    first_year = 1901L,
    monthly = TRUE
  ))
  a0 <- testthat::expect_no_warning(whep::read_lpjml_hydrology(
    "drainage",
    run_dir = cube$dir,
    years = integer(0),
    first_year = 1901L,
    monthly = FALSE
  ))
  testthat::expect_identical(nrow(m0), 0L)
  testthat::expect_named(m0, c("lon", "lat", "year", "month", "value"))
  testthat::expect_identical(nrow(a0), 0L)
  testthat::expect_named(a0, c("lon", "lat", "year", "value"))
  testthat::expect_null(attr(m0, ".internal.selfref"))

  swc_cube <- .lpjml_hydro_multiyear_fixture(
    var_name = "SWC",
    file = "mswc.nc",
    first_year = 1901L,
    n_years = 1L,
    n_layer = 2L
  )
  s0 <- testthat::expect_no_warning(whep::read_lpjml_hydrology(
    "swc",
    run_dir = swc_cube$dir,
    years = integer(0),
    first_year = 1901L,
    monthly = TRUE
  ))
  testthat::expect_identical(nrow(s0), 0L)
  testthat::expect_named(
    s0,
    c("lon", "lat", "year", "month", "layer", "value")
  )

  cft_cube <- .lpjml_hydro_cft_fixture(first_year = 1901L, n_years = 1L)
  c0 <- testthat::expect_no_warning(whep::read_lpjml_hydrology(
    "cft_consump_water_g",
    run_dir = cft_cube$dir,
    years = integer(0),
    first_year = 1901L,
    monthly = FALSE
  ))
  testthat::expect_identical(nrow(c0), 0L)
  testthat::expect_named(
    c0,
    c("lon", "lat", "year", "band", "band_name", "value")
  )
})

testthat::test_that("sub-year NetCDF file reports coverage without Inf--Inf warnings (#2162)", {
  testthat::skip_if_not_installed("ncdf4")

  short_dir <- withr::local_tempdir()
  dlon <- ncdf4::ncdim_def("lon", "degrees_east", c(0.25, 0.75))
  dlat <- ncdf4::ncdim_def("lat", "degrees_north", c(0.25, 0.75))
  dt <- ncdf4::ncdim_def(
    "time",
    "days since 1901-1-1 0:0:0",
    seq(15, by = 30, length.out = 6L)
  )
  v <- ncdf4::ncvar_def("seepage", "mm", list(dlon, dlat, dt), missval = -9999)
  nc <- ncdf4::nc_create(file.path(short_dir, "mseepage.nc"), list(v))
  ncdf4::ncvar_put(nc, v, array(1, dim = c(2L, 2L, 6L)))
  ncdf4::nc_close(nc)

  err <- testthat::expect_no_warning(testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      run_dir = short_dir,
      years = 1901L,
      monthly = TRUE
    ),
    "no complete years"
  ))
  testthat::expect_false(grepl("Inf--Inf", conditionMessage(err), fixed = TRUE))
})

testthat::test_that("annual aggregation rejects invalid and duplicate months (#2162)", {
  bad_m <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    year = 2010L,
    month = c(1L:12L, 13L),
    value = c(rep(1, 12L), 100)
  )
  na_m <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    year = 2010L,
    month = c(1L:12L, NA_integer_),
    value = c(rep(1, 12L), 1000)
  )
  dup_m <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    year = 2010L,
    month = c(1L:12L, 1L),
    value = rep(1, 13L)
  )
  frac_m <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    year = 2010L,
    month = c(1:11, 1.5),
    value = rep(1, 12L)
  )
  chr_m <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    year = 2010L,
    month = as.character(1L:12L),
    value = rep(1, 12L)
  )
  for (pol in c("abort", "warn", "drop")) {
    testthat::expect_error(
      whep::read_lpjml_hydrology(
        "drainage",
        data = bad_m,
        monthly = FALSE,
        partial_year = pol
      ),
      class = "whep_lpjml_invalid_month"
    )
    testthat::expect_error(
      whep::read_lpjml_hydrology(
        "drainage",
        data = na_m,
        monthly = FALSE,
        partial_year = pol
      ),
      class = "whep_lpjml_invalid_month"
    )
    testthat::expect_error(
      whep::read_lpjml_hydrology(
        "drainage",
        data = dup_m,
        monthly = FALSE,
        partial_year = pol
      ),
      class = "whep_lpjml_duplicate_month"
    )
  }
  testthat::expect_error(
    whep::read_lpjml_hydrology("drainage", data = frac_m, monthly = FALSE),
    class = "whep_lpjml_invalid_month"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology("drainage", data = chr_m, monthly = FALSE),
    class = "whep_lpjml_invalid_month"
  )
})

testthat::test_that("injected data validates data.frame and required columns (#2162)", {
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      data = list(lon = 1),
      monthly = TRUE
    ),
    "data frame"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      data = tibble::tibble(x = 1),
      monthly = TRUE
    ),
    "Missing columns"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      data = tibble::tibble(x = 1),
      monthly = FALSE
    ),
    "Missing columns"
  )
})
