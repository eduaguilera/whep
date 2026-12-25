.gwlp_test_inputs <- function() {
  cells <- tibble::tribble(
    ~lon, ~lat, ~year, ~band_name,
    0.25, 0.25, 2010L, "rainfed grassland",
    0.25, 0.25, 2010L, "irrigated grassland",
    0.25, 50.25, 2010L, "rainfed grassland",
    0.25, 50.25, 2010L, "irrigated grassland"
  )
  list(
    green = dplyr::mutate(cells, value = c(100, NA, 200, 300)),
    blue = dplyr::mutate(cells, value = c(5, NA, 10, 20)),
    stand_frac = dplyr::mutate(cells, value = c(0.25, 0, 0.5, 0.1)),
    vintage = tibble::tribble(
      ~input, ~units, ~lpjml_version, ~lpjml_git_hash, ~lpjml_run,
      "green", "mm/yr", "synthetic", "fixture", "scenario_fixture",
      "blue", "mm/yr", "synthetic", "fixture", "scenario_fixture",
      "stand_frac", "", "synthetic", "fixture", "scenario_fixture"
    ) |>
      dplyr::mutate(
        spatial_basis = c("stand", "stand", "cell_fraction"),
        source_basis = "Explicit synthetic stand-depth fixture"
      )
  )
}

testthat::test_that("native ET preserves stand and component accounting", {
  out <- whep:::.gwlp_assemble(.gwlp_test_inputs(), 2010L)
  testthat::expect_equal(nrow(out), 8L)
  testthat::expect_setequal(out$component, c("green", "blue"))
  positive <- dplyr::filter(out, grass_area_ha > 0)
  testthat::expect_equal(
    positive$grass_water_m3,
    positive$water_mm * positive$grass_area_ha * 10
  )
  testthat::expect_equal(
    out$grass_area_ha,
    out$stand_frac * out$cell_area_ha
  )
  absent <- dplyr::filter(out, stand_frac == 0)
  testthat::expect_true(all(is.na(absent$water_mm)))
  testthat::expect_true(all(absent$grass_water_m3 == 0))
  testthat::expect_true(all(absent$water_input_status == "no_grass_stand"))
  testthat::expect_true(all(out$water_scenario == "scenario_fixture"))
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_false("quantity_basis" %in% names(out))
})

testthat::test_that("named bands and row order cannot move grazing water", {
  input <- .gwlp_test_inputs()
  expected <- whep:::.gwlp_assemble(input, 2010L)
  input$green <- dplyr::mutate(input$green[4:1, ], band = 1:4)
  input$blue <- dplyr::mutate(input$blue[c(2, 4, 1, 3), ], band = 4:1)
  actual <- whep:::.gwlp_assemble(input, 2010L)
  testthat::expect_identical(actual, expected)
})

testthat::test_that("absent input rows cannot be repaired with zeros", {
  input <- .gwlp_test_inputs()
  input$blue <- input$blue[-2, ]
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_coverage"
  )
  input <- .gwlp_test_inputs()
  input$green$value[1] <- NA_real_
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_coverage"
  )
  input <- .gwlp_test_inputs()
  input$stand_frac$value[1] <- NA_real_
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_input"
  )
})

testthat::test_that("run identity and physical units are required per cube", {
  input <- .gwlp_test_inputs()
  input$vintage$lpjml_git_hash[2] <- "another_run"
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_vintage"
  )
  input <- .gwlp_test_inputs()
  input$vintage <- input$vintage[-2, ]
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_vintage"
  )
  input <- .gwlp_test_inputs()
  input$vintage$units[1] <- "m3"
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_input"
  )
})

testthat::test_that("invalid grids, fractions and duplicates fail", {
  input <- .gwlp_test_inputs()
  input$blue <- dplyr::bind_rows(input$blue, input$blue[1, ])
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_input"
  )
  input <- .gwlp_test_inputs()
  input$stand_frac$value[3:4] <- c(0.8, 0.8)
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_input"
  )
  input <- .gwlp_test_inputs()
  input$blue$lon[1] <- 0.1
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_input"
  )
})

testthat::test_that("requested years and both grassland bands need coverage", {
  input <- .gwlp_test_inputs()
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2009:2010),
    class = "whep_grazing_water_coverage"
  )
  input$green <- dplyr::filter(input$green, band_name == "rainfed grassland")
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_coverage"
  )
})

testthat::test_that("depth units alone cannot establish the spatial basis", {
  input <- .gwlp_test_inputs()
  input$vintage$spatial_basis <- NULL
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_input"
  )
  input <- .gwlp_test_inputs()
  input$vintage$spatial_basis[1] <- "cell"
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_input"
  )
  input <- .gwlp_test_inputs()
  input$vintage$source_basis <- ""
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010L),
    class = "whep_grazing_water_input"
  )
})

testthat::test_that("shared cell-year omissions do not pass coverage checks", {
  input <- .gwlp_test_inputs()
  input[c("green", "blue", "stand_frac")] <- purrr::map(
    input[c("green", "blue", "stand_frac")],
    function(x) dplyr::bind_rows(x, dplyr::mutate(x[1:2, ], year = 2011L))
  )
  testthat::expect_error(
    whep:::.gwlp_assemble(input, 2010:2011),
    class = "whep_grazing_water_coverage"
  )
})

.gwlp_test_file <- function(spec, run_dir, swap = FALSE) {
  testthat::skip_if_not_installed("ncdf4")
  bands <- c("irrigated grassland", "rainfed grassland")
  lon <- ncdf4::ncdim_def("lon", "degrees_east", c(0.25, 0.75))
  lat <- ncdf4::ncdim_def("lat", "degrees_north", c(0.25, 0.75))
  pft <- ncdf4::ncdim_def("pft", "", 1:2)
  len <- ncdf4::ncdim_def("len", "", 1:19)
  time <- ncdf4::ncdim_def("time", "days since 1750-1-1 0:0:0", (0:2) * 365)
  dims <- if (swap) list(lat, lon, pft, time) else list(lon, lat, pft, time)
  value <- ncdf4::ncvar_def(
    spec$var,
    spec$units,
    dims,
    missval = -9999
  )
  name <- ncdf4::ncvar_def("NamePFT", "", list(len, pft), prec = "char")
  nc <- ncdf4::nc_create(file.path(run_dir, spec$file), list(value, name))
  on.exit(ncdf4::nc_close(nc))
  ncdf4::ncvar_put(nc, name, bands)
  values <- rep(c(spec$zero, NA, NA, NA, spec$positive, NA, NA, NA), 3L)
  ncdf4::ncvar_put(nc, value, array(values, dim = c(2, 2, 2, 3)))
  ncdf4::ncatt_put(nc, 0, "source", "Synthetic LPJmL fixture")
  ncdf4::ncatt_put(nc, 0, "GIT_hash", "fixture")
  ncdf4::ncatt_put(nc, 0, "history", "Mon Aug 31 14:13:10 2026: fixture.json")
  ncdf4::ncatt_put(nc, "time", "calendar", "noleap")
}

.gwlp_test_run <- function() {
  path <- withr::local_tempdir(.local_envir = parent.frame())
  specs <- tibble::tribble(
    ~file, ~var, ~units, ~zero, ~positive,
    "cft_consump_water_g.nc", "consump_water_g", "mm/yr", NA_real_, 100,
    "cft_consump_water_b.nc", "consump_water_b", "mm/yr", NA_real_, 5,
    "cftfrac.nc", "CFTfrac", "", 0, 0.25
  )
  purrr::walk(seq_len(nrow(specs)), function(i) {
    .gwlp_test_file(specs[i, ], path)
  })
  config <- file.path(path, "fixture.json")
  jsonlite::write_json(list(grid_scaled = FALSE), config, auto_unbox = TRUE)
  list(run_dir = path, config = config)
}

testthat::test_that("injected cubes need no run or implicit external read", {
  testthat::local_mocked_bindings(
    .gwlp_read = function(...) testthat::fail("injected inputs read a run"),
    .package = "whep"
  )
  out <- whep::build_grazing_water_lpjml(data = .gwlp_test_inputs())
  testthat::expect_identical(
    out,
    whep:::.gwlp_assemble(.gwlp_test_inputs(), 2010L)
  )
})

testthat::test_that("run reads require bounded years and an area basis", {
  testthat::expect_error(
    whep::build_grazing_water_lpjml(),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::build_grazing_water_lpjml(years = 1750L),
    class = "whep_grazing_water_input"
  )
})

testthat::test_that("native files preserve names, years and provenance", {
  testthat::skip_if_not_installed("ncdf4")
  run <- .gwlp_test_run()
  out <- whep::build_grazing_water_lpjml(
    run$run_dir,
    years = c(1750L, 1752L),
    config = run$config
  )
  testthat::expect_setequal(out$year, c(1750L, 1752L))
  testthat::expect_equal(nrow(out), 8L)
  testthat::expect_true(all(out$lon == 0.25))
  zero <- dplyr::filter(out, stand_frac == 0)
  testthat::expect_equal(nrow(zero), 4L)
  testthat::expect_true(all(is.na(zero$water_mm)))
  testthat::expect_true(all(zero$grass_water_m3 == 0))
  testthat::expect_true(all(out$lpjml_git_hash == "fixture"))
  testthat::expect_true(all(out$water_input_basis == "stand"))
  testthat::expect_true(all(grepl(
    unname(tools::sha256sum(run$config)),
    out$source_water_basis,
    fixed = TRUE
  )))
})

testthat::test_that("mixed runs and grid-scaled depths fail", {
  testthat::skip_if_not_installed("ncdf4")
  run <- .gwlp_test_run()
  nc <- ncdf4::nc_open(
    file.path(run$run_dir, "cft_consump_water_b.nc"),
    write = TRUE
  )
  ncdf4::ncatt_put(nc, 0, "GIT_hash", "different")
  ncdf4::nc_close(nc)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, run$config),
    class = "whep_grazing_water_vintage"
  )
  jsonlite::write_json(list(grid_scaled = TRUE), run$config, auto_unbox = TRUE)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, run$config),
    class = "whep_grazing_water_input"
  )
})

testthat::test_that("time indices cannot relabel a discontinuous source", {
  testthat::skip_if_not_installed("ncdf4")
  run <- .gwlp_test_run()
  nc <- ncdf4::nc_open(
    file.path(run$run_dir, "cft_consump_water_b.nc"),
    write = TRUE
  )
  ncdf4::ncvar_put(nc, "time", c(0, 365, 1095))
  ncdf4::nc_close(nc)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1752L, run$config),
    class = "whep_grazing_water_coverage"
  )
})

testthat::test_that("non-native time units and calendars cannot be assumed", {
  testthat::skip_if_not_installed("ncdf4")
  run <- .gwlp_test_run()
  nc <- ncdf4::nc_open(
    file.path(run$run_dir, "cft_consump_water_g.nc"),
    write = TRUE
  )
  ncdf4::ncatt_put(nc, "time", "units", "hours since 1750-1-1 0:0:0")
  ncdf4::nc_close(nc)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, run$config),
    class = "whep_grazing_water_coverage"
  )
  nc <- ncdf4::nc_open(
    file.path(run$run_dir, "cft_consump_water_g.nc"),
    write = TRUE
  )
  ncdf4::ncatt_put(nc, "time", "units", "days since 1750-1-1 0:0:0")
  ncdf4::ncatt_put(nc, "time", "calendar", "gregorian")
  ncdf4::nc_close(nc)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, run$config),
    class = "whep_grazing_water_coverage"
  )
})

testthat::test_that("each component retains its own spatial-basis evidence", {
  input <- .gwlp_test_inputs()
  input$vintage$source_basis <- c(
    "Green evidence",
    "Blue evidence",
    "Area evidence"
  )
  out <- whep::build_grazing_water_lpjml(data = input)
  testthat::expect_true(all(
    out$source_water_basis[out$component == "blue"] == "Blue evidence"
  ))
  testthat::expect_true(all(
    out$source_water_basis[out$component == "green"] == "Green evidence"
  ))
  testthat::expect_identical(
    out$source_fraction_basis,
    rep("Area evidence", 8L)
  )
})

testthat::test_that("native provenance and area support are required", {
  testthat::skip_if_not_installed("ncdf4")
  run <- .gwlp_test_run()
  path <- file.path(run$run_dir, "cft_consump_water_b.nc")
  nc <- ncdf4::nc_open(path, write = TRUE)
  ncdf4::ncatt_put(nc, 0, "history", " ")
  ncdf4::nc_close(nc)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, run$config),
    class = "whep_grazing_water_vintage"
  )
  nc <- ncdf4::nc_open(path, write = TRUE)
  ncdf4::ncatt_put(nc, 0, "history", "Mon Aug 31 14:13:10 2026: fixture.json")
  ncdf4::ncvar_put(
    nc,
    "consump_water_b",
    1,
    start = c(2, 1, 1, 1),
    count = c(1, 1, 1, 1)
  )
  ncdf4::nc_close(nc)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, run$config),
    class = "whep_grazing_water_coverage"
  )
})

testthat::test_that("invalid depths and missing columns do not become zeros", {
  input <- .gwlp_test_inputs()
  input$green$value[1] <- -1
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = input),
    class = "whep_grazing_water_input"
  )
  input$green$value[1] <- Inf
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = input),
    class = "whep_grazing_water_input"
  )
  input$green$value <- NULL
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = input),
    class = "whep_grazing_water_input"
  )
})

testthat::test_that("native dimensions cannot silently transpose grass cells", {
  testthat::skip_if_not_installed("ncdf4")
  run <- .gwlp_test_run()
  spec <- tibble::tibble(
    file = "cft_consump_water_g.nc",
    var = "consump_water_g",
    units = "mm/yr",
    zero = NA_real_,
    positive = 100
  )
  .gwlp_test_file(spec, run$run_dir, swap = TRUE)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, run$config),
    class = "whep_grazing_water_input"
  )
})

testthat::test_that("pre-fix LPJmL 6.1.1 rainfed blue water aborts", {
  input <- .gwlp_test_inputs()
  # Measured pre-fix 6.1.1 rainfed grassland split (whep#710): 134.2 mm green,
  # 382.2 mm blue (74.0% blue on a rainfed stand).
  rf <- input$green$band_name == "rainfed grassland"
  input$green$value[rf] <- 134.2
  input$blue$value[rf] <- 382.2
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = input),
    class = "whep_lpjml_rainfed_blue_water"
  )
})

testthat::test_that("on-disk NetCDF with pre-fix rainfed blue water aborts", {
  testthat::skip_if_not_installed("ncdf4")
  run <- .gwlp_test_run()
  specs <- tibble::tribble(
    ~file,                    ~var,              ~units,  ~zero,    ~positive,
    "cft_consump_water_g.nc", "consump_water_g", "mm/yr", NA_real_, 134.2,
    "cft_consump_water_b.nc", "consump_water_b", "mm/yr", NA_real_, 382.2
  )
  purrr::walk(seq_len(nrow(specs)), function(i) {
    .gwlp_test_file(specs[i, ], run$run_dir)
  })
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, run$config),
    class = "whep_lpjml_rainfed_blue_water"
  )
})

testthat::test_that("rainfed blue guard passes clean runs and handles edges", {
  # Post-fix LPJmL 6.1.1 split (p71_eq: 503.6 mm green, 0.001 mm blue) passes
  # even when irrigated grassland is heavily blue.
  clean <- .gwlp_test_inputs()
  rf <- clean$green$band_name == "rainfed grassland"
  ir <- clean$green$band_name == "irrigated grassland"
  clean$green$value[rf] <- 503.6
  clean$blue$value[rf] <- 0.001
  clean$green$value[ir] <- c(NA_real_, 100)
  clean$blue$value[ir] <- c(NA_real_, 400)
  out <- whep::build_grazing_water_lpjml(data = clean)
  testthat::expect_equal(nrow(out), 8L)

  # Boundary around tol = 0.10: 10% passes, 11% aborts.
  at_tol <- .gwlp_test_inputs()
  at_tol$green$value[rf] <- 90
  at_tol$blue$value[rf] <- 10
  testthat::expect_no_error(whep::build_grazing_water_lpjml(data = at_tol))
  over_tol <- at_tol
  over_tol$green$value[rf] <- 89
  over_tol$blue$value[rf] <- 11
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = over_tol),
    class = "whep_lpjml_rainfed_blue_water"
  )

  # One corrupted year among clean years is not diluted below the threshold.
  multi <- clean
  bad_yr <- clean
  bad_yr$green$value[rf] <- 134.2
  bad_yr$blue$value[rf] <- 382.2
  cubes <- c("green", "blue", "stand_frac")
  multi[cubes] <- purrr::map2(
    clean[cubes],
    bad_yr[cubes],
    function(ok, bad) dplyr::bind_rows(ok, dplyr::mutate(bad, year = 2011L))
  )
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = multi),
    class = "whep_lpjml_rainfed_blue_water"
  )

  # Zero-area and zero-ET rainfed stands do not trigger division-by-zero errors.
  zero_area <- clean
  zero_area$stand_frac$value[rf] <- 0
  zero_area$green$value[rf] <- NA_real_
  zero_area$blue$value[rf] <- NA_real_
  testthat::expect_no_error(whep::build_grazing_water_lpjml(data = zero_area))

  zero_et <- clean
  zero_et$green$value[rf] <- 0
  zero_et$blue$value[rf] <- 0
  testthat::expect_no_error(whep::build_grazing_water_lpjml(data = zero_et))
})

testthat::test_that("grazing water preserves dt immutability, access, factor bands, and extra years", {
  inp <- .gwlp_test_inputs()
  expected <- whep::build_grazing_water_lpjml(data = inp)

  # Caller data.table inputs remain unmutated and output has no selfref
  dt_inp <- inp
  dt_inp$green <- data.table::as.data.table(inp$green[c(4L, 2L, 1L, 3L), ])
  dt_inp$blue <- data.table::as.data.table(inp$blue)
  dt_inp$blue[, year := as.numeric(year)]
  dt_inp$stand_frac <- data.table::as.data.table(inp$stand_frac)
  dt_inp$stand_frac[, band_name := factor(band_name)]
  g_snap <- data.table::copy(dt_inp$green)
  b_snap <- data.table::copy(dt_inp$blue)
  s_snap <- data.table::copy(dt_inp$stand_frac)

  out_dt <- whep::build_grazing_water_lpjml(data = dt_inp, years = 2010L)
  testthat::expect_identical(dt_inp$green, g_snap)
  testthat::expect_identical(dt_inp$blue, b_snap)
  testthat::expect_identical(dt_inp$stand_frac, s_snap)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_equal(out_dt$grass_water_m3, expected$grass_water_m3)

  # Extra non-grassland bands and unrequested years are filtered out cleanly
  extra_inp <- inp
  for (nm in c("green", "blue", "stand_frac")) {
    extra_yr <- dplyr::mutate(inp[[nm]], year = 2011L)
    extra_band <- dplyr::mutate(inp[[nm]][1L, ], band_name = "rainfed maize")
    extra_inp[[nm]] <- dplyr::bind_rows(extra_yr, extra_band, inp[[nm]])
  }
  out_extra <- whep::build_grazing_water_lpjml(data = extra_inp, years = 2010L)
  testthat::expect_identical(out_extra, expected)

  # Restricted provenance propagates from input cubes
  res_inp <- inp
  res_inp$green <- inp$green |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  out_res <- whep::build_grazing_water_lpjml(data = res_inp)
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
  testthat::expect_s3_class(out_res, "whep_restricted_tbl")
  testthat::expect_null(attr(out_res, ".internal.selfref"))
})
