# Offline tests for HWSD soil pH handling in `prepare_soil_inputs()` in
# inst/scripts/prepare_spatialize_all.R (whep#1034, matching whep#1546).

.load_prep_soil_env <- function() {
  path <- .prepare_spatialize_path()
  if (!nzchar(path)) {
    .skip_no_prepare_spatialize()
  }
  testthat::skip_if_not_installed("ncdf4")
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)
  env
}

.make_soil_fixture <- function(tmp_dir, hwsd_attr) {
  l_files_dir <- file.path(tmp_dir, "l_files")
  hwsd_dir <- file.path(l_files_dir, "HWSD")
  output_dir <- file.path(tmp_dir, "out")
  lpjml_out_dir <- file.path(tmp_dir, "lpjml")
  dir.create(hwsd_dir, recursive = TRUE)
  dir.create(output_dir, recursive = TRUE)
  dir.create(lpjml_out_dir, recursive = TRUE)

  readr::write_csv(hwsd_attr, file.path(hwsd_dir, "hwsd_data.csv"))

  # 4 cols x 2 rows at 0.25 deg covering two 0.5 deg blocks:
  # Block 1 (lon = 0.25, lat = 0.25): 3 pixels of mu=1, 1 pixel of mu=2
  # Block 2 (lon = 0.75, lat = 0.25): 4 pixels of mu=2
  r <- terra::rast(
    nrows = 2L,
    ncols = 4L,
    xmin = 0,
    xmax = 1,
    ymin = 0,
    ymax = 0.5,
    crs = "EPSG:4326",
    vals = c(1L, 1L, 2L, 2L, 1L, 2L, 2L, 2L)
  )
  terra::writeRaster(
    r,
    file.path(hwsd_dir, "hwsd.bil"),
    filetype = "EHdr",
    overwrite = TRUE
  )

  country_grid <- tibble::tribble(
    ~lon, ~lat, ~polity_code,
    0.25, 0.25, "ESP-1800-2025",
    0.75, 0.25, "ESP-1800-2025"
  )
  nanoparquet::write_parquet(
    country_grid,
    file.path(output_dir, "country_grid.parquet")
  )

  list(
    l_files_dir = l_files_dir,
    output_dir = output_dir,
    lpjml_out_dir = lpjml_out_dir
  )
}

testthat::test_that("prepare_soil_inputs does not invent pH 7.0 for missing HWSD pH (#1034)", {
  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if_not_installed("terra")
  testthat::skip_if_not_installed("nanoparquet")
  env <- .load_prep_soil_env()

  tmp_dir <- withr::local_tempdir()
  hwsd_attr <- tibble::tribble(
    ~mu_global, ~t_usda_tex, ~share, ~t_ph_h2o,
    1L,         9L,          100,    5.0,
    2L,         9L,          100,    NA_real_
  )
  fx <- .make_soil_fixture(tmp_dir, hwsd_attr)

  suppressMessages(
    env$prepare_soil_inputs(
      l_files_dir = fx$l_files_dir,
      output_dir = fx$output_dir,
      lpjml_out_dir = fx$lpjml_out_dir,
      target_res = 0.5
    )
  )

  nc_path <- file.path(fx$lpjml_out_dir, "soil", "soil_pH_30arcmin.nc")
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  lon <- ncdf4::ncvar_get(nc, "longitude")
  lat <- ncdf4::ncvar_get(nc, "latitude")
  ph_mat <- ncdf4::ncvar_get(nc, "soil_pH")

  c1 <- which.min(abs(lon - 0.25))
  c2 <- which.min(abs(lon - 0.75))
  r1 <- which.min(abs(lat - 0.25))

  # Mixed block (3x 5.0 + 1x NA) must average only measured pixels (5.0),
  # not be pulled toward 7.0 (5.5).
  testthat::expect_equal(ph_mat[c1, r1], 5.0, tolerance = 1e-5)
  # All-NA block must be gap-filled from neighbour (5.0), not invented 7.0.
  testthat::expect_equal(ph_mat[c2, r1], 5.0, tolerance = 1e-5)
})

testthat::test_that("prepare_soil_inputs aborts when no map unit carries pH (#1034)", {
  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if_not_installed("terra")
  testthat::skip_if_not_installed("nanoparquet")
  env <- .load_prep_soil_env()

  tmp_dir <- withr::local_tempdir()
  hwsd_attr <- tibble::tribble(
    ~mu_global, ~t_usda_tex, ~share, ~t_ph_h2o,
    1L,         9L,          100,    NA_real_,
    2L,         9L,          100,    NA_real_
  )
  fx <- .make_soil_fixture(tmp_dir, hwsd_attr)

  testthat::expect_error(
    suppressMessages(
      env$prepare_soil_inputs(
        l_files_dir = fx$l_files_dir,
        output_dir = fx$output_dir,
        lpjml_out_dir = fx$lpjml_out_dir,
        target_res = 0.5
      )
    ),
    "soil pH"
  )
})
