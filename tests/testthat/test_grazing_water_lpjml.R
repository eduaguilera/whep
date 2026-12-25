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

testthat::test_that("water conservation, scaling, symmetry, bounds, and example invariants hold", {
  inp <- .gwlp_test_inputs()
  base <- whep::build_grazing_water_lpjml(data = inp)

  # Idempotency across repeated calls.
  testthat::expect_identical(whep::build_grazing_water_lpjml(data = inp), base)

  # Blue + green conservation equals rainfed + irrigated partition total.
  by_comp <- dplyr::summarise(
    base,
    m3 = sum(.data$grass_water_m3),
    .by = "component"
  )
  by_band <- dplyr::summarise(
    base,
    m3 = sum(.data$grass_water_m3),
    .by = "band_name"
  )
  testthat::expect_equal(
    sum(by_comp$m3),
    sum(by_band$m3),
    tolerance = 1e-12
  )
  per_stand <- base |>
    dplyr::filter(.data$stand_frac > 0) |>
    dplyr::summarise(
      tot_mm = sum(.data$water_mm),
      tot_m3 = sum(.data$grass_water_m3),
      area_ha = .data$grass_area_ha[1L],
      .by = c("lon", "lat", "year", "band_name")
    )
  testthat::expect_equal(
    per_stand$tot_m3,
    per_stand$tot_mm * per_stand$area_ha * 10,
    tolerance = 1e-12
  )

  # Linear scaling of depths scales grass_water_m3 by k, leaving areas fixed.
  k <- 2.5
  scaled_d <- inp
  scaled_d$green <- dplyr::mutate(inp$green, value = .data$value * k)
  scaled_d$blue <- dplyr::mutate(inp$blue, value = .data$value * k)
  out_d <- whep::build_grazing_water_lpjml(data = scaled_d)
  testthat::expect_identical(out_d$grass_area_ha, base$grass_area_ha)
  testthat::expect_equal(
    out_d$grass_water_m3,
    base$grass_water_m3 * k,
    tolerance = 1e-12
  )

  # Linear scaling of stand_frac scales both grass_area_ha and grass_water_m3.
  c_fac <- 0.5
  scaled_sf <- inp
  scaled_sf$stand_frac <- dplyr::mutate(
    inp$stand_frac,
    value = .data$value * c_fac
  )
  out_sf <- whep::build_grazing_water_lpjml(data = scaled_sf)
  testthat::expect_identical(out_sf$water_mm, base$water_mm)
  testthat::expect_equal(
    out_sf$grass_area_ha,
    base$grass_area_ha * c_fac,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_sf$grass_water_m3,
    base$grass_water_m3 * c_fac,
    tolerance = 1e-12
  )

  # Zero ET on positive stand yields 0 m3 with status == "supplied".
  zero_et <- inp
  zero_et$green$value <- c(0, NA_real_, 0, 0)
  zero_et$blue$value <- c(0, NA_real_, 0, 0)
  out_z <- whep::build_grazing_water_lpjml(data = zero_et)
  pos_z <- dplyr::filter(out_z, .data$stand_frac > 0)
  testthat::expect_true(all(pos_z$grass_water_m3 == 0))
  testthat::expect_true(all(pos_z$grass_area_ha > 0))
  testthat::expect_true(all(pos_z$water_input_status == "supplied"))

  # Spherical area symmetry (+lat vs -lat) and equator > mid-latitude.
  sym_cells <- tibble::tribble(
    ~lon, ~lat, ~year, ~band_name,
    0.25, 50.25, 2010L, "rainfed grassland",
    0.25, 50.25, 2010L, "irrigated grassland",
    0.25, -50.25, 2010L, "rainfed grassland",
    0.25, -50.25, 2010L, "irrigated grassland"
  )
  sym_inp <- inp
  sym_inp$green <- dplyr::mutate(sym_cells, value = c(200, 100, 200, 100))
  sym_inp$blue <- dplyr::mutate(sym_cells, value = c(5, 50, 5, 50))
  sym_inp$stand_frac <- dplyr::mutate(sym_cells, value = c(0.6, 0.4, 0.6, 0.4))
  out_sym <- whep::build_grazing_water_lpjml(data = sym_inp)
  north <- dplyr::filter(out_sym, .data$lat > 0)
  south <- dplyr::filter(out_sym, .data$lat < 0)
  testthat::expect_equal(
    north$cell_area_ha,
    south$cell_area_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    north$grass_water_m3,
    south$grass_water_m3,
    tolerance = 1e-12
  )
  # Combined stand_frac == 1.0 exactly conserves full cell area.
  north_once <- dplyr::filter(north, .data$component == "green")
  testthat::expect_equal(
    sum(north_once$grass_area_ha),
    north_once$cell_area_ha[1L],
    tolerance = 1e-12
  )
  # Equator cell area strictly exceeds mid-latitude cell area.
  eq_area <- base$cell_area_ha[base$lat == 0.25][1L]
  mid_area <- base$cell_area_ha[base$lat == 50.25][1L]
  testthat::expect_gt(eq_area, mid_area)

  # Rainfed blue guard weights by extensive grass_water_m3 across cells.
  wt_inp <- inp
  wt_inp$green$value <- c(80, NA_real_, 100, 300)
  wt_inp$blue$value <- c(20, NA_real_, 0, 20)
  wt_inp$stand_frac$value <- c(0.05, 0, 0.95, 0.05)
  testthat::expect_no_error(whep::build_grazing_water_lpjml(data = wt_inp))

  # Example fixture satisfies physical identities and idempotency.
  ex <- whep::build_grazing_water_lpjml(example = TRUE)
  testthat::expect_identical(
    whep::build_grazing_water_lpjml(example = TRUE),
    ex
  )
  testthat::expect_equal(
    ex$grass_area_ha,
    ex$stand_frac * ex$cell_area_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ex$grass_water_m3,
    ex$water_mm * ex$grass_area_ha * 10,
    tolerance = 1e-10
  )
  testthat::expect_true(all(ex$grass_water_m3 >= 0))
})

testthat::test_that("edge cases: bounds, 0-row, mixed types, provenance slots, and aborts", {
  inp <- .gwlp_test_inputs()

  # Single-cell, single-year, boundary coordinates (-179.75, -89.75), integer
  # water depths, and units = "1" for stand_frac all succeed.
  edge_cells <- tibble::tribble(
    ~lon, ~lat, ~year, ~band_name,
    -179.75, -89.75, 2010L, "rainfed grassland",
    -179.75, -89.75, 2010L, "irrigated grassland"
  )
  edge_inp <- list(
    green = dplyr::mutate(edge_cells, value = c(100L, NA_integer_)),
    blue = dplyr::mutate(edge_cells, value = c(2, NA_real_)),
    stand_frac = dplyr::mutate(edge_cells, value = c(0.5, 0)),
    vintage = dplyr::mutate(
      inp$vintage,
      units = c("mm/yr", "mm/yr", "1")
    )
  )
  out_edge <- whep::build_grazing_water_lpjml(data = edge_inp)
  testthat::expect_identical(nrow(out_edge), 4L)
  testthat::expect_true(all(out_edge$lon == -179.75))
  testthat::expect_true(all(out_edge$lat == -89.75))

  # Multi-year auto-discovery (years = NULL) and duplicate/unsorted years arg.
  multi <- inp
  for (nm in c("green", "blue", "stand_frac")) {
    yr2 <- dplyr::mutate(inp[[nm]], year = 2011L)
    multi[[nm]] <- dplyr::bind_rows(yr2, inp[[nm]])
  }
  out_auto <- whep::build_grazing_water_lpjml(data = multi)
  out_dup_yr <- whep::build_grazing_water_lpjml(
    data = multi,
    years = c(2011L, 2010L, 2010L)
  )
  testthat::expect_identical(out_auto, out_dup_yr)
  testthat::expect_setequal(out_auto$year, c(2010L, 2011L))

  # Out-of-range / non-finite coordinates, bad stand_frac, NaN on positive
  # stand, fractional/empty years, 0-row cube, and vintage defects abort.
  bad_lon <- inp
  bad_lon$green$lon[1L] <- 180.25
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = bad_lon),
    class = "whep_grazing_water_input"
  )
  bad_lat <- inp
  bad_lat$green$lat[1L] <- -90.25
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = bad_lat),
    class = "whep_grazing_water_input"
  )
  for (bad_sf in c(-0.01, 1.01, Inf)) {
    x_sf <- inp
    x_sf$stand_frac$value[1L] <- bad_sf
    testthat::expect_error(
      whep::build_grazing_water_lpjml(data = x_sf),
      class = "whep_grazing_water_input"
    )
  }
  nan_pos <- inp
  nan_pos$green$value[1L] <- NaN
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = nan_pos),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = inp, years = 2010.5),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = inp, years = NA_integer_),
    class = "whep_grazing_water_input"
  )
  empty_sf <- inp
  empty_sf$stand_frac <- inp$stand_frac[0L, ]
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = empty_sf),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = empty_sf, years = 2010L),
    class = "whep_grazing_water_coverage"
  )
  missing_blue <- inp
  missing_blue$blue <- NULL
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = missing_blue),
    class = "whep_grazing_water_input"
  )
  blank_ver <- inp
  blank_ver$vintage$lpjml_version <- "   "
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = blank_ver),
    class = "whep_grazing_water_vintage"
  )
  dup_vint <- inp
  dup_vint$vintage$input <- c("green", "green", "stand_frac")
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = dup_vint),
    class = "whep_grazing_water_vintage"
  )

  # Restricted provenance propagates from blue, stand_frac, vintage, and dt.
  for (slot in c("blue", "stand_frac", "vintage")) {
    r_inp <- inp
    r_inp[[slot]] <- whep::whep_carry_access(
      dplyr::mutate(inp[[slot]], data_access = "restricted")
    )
    r_out <- whep::build_grazing_water_lpjml(data = r_inp)
    testthat::expect_identical(whep::whep_data_access(r_out), "restricted")
    testthat::expect_s3_class(r_out, "whep_restricted_tbl")
  }
  dt_res <- inp
  dt_res$stand_frac <- whep::whep_carry_access(
    data.table::as.data.table(
      dplyr::mutate(inp$stand_frac, data_access = "restricted")
    )
  )
  out_dt_res <- whep::build_grazing_water_lpjml(data = dt_res)
  testthat::expect_identical(whep::whep_data_access(out_dt_res), "restricted")
  testthat::expect_null(attr(out_dt_res, ".internal.selfref"))
})

testthat::test_that("NetCDF and config edges: 1-yr 365_day, unsorted years, bad metadata", {
  testthat::skip_if_not_installed("ncdf4")
  run <- .gwlp_test_run()

  # Unsorted requested years on NetCDF match sorted years identically.
  sorted_out <- whep::build_grazing_water_lpjml(
    run$run_dir,
    years = c(1750L, 1752L),
    config = run$config
  )
  unsorted_out <- whep::build_grazing_water_lpjml(
    run$run_dir,
    years = c(1752L, 1750L),
    config = run$config
  )
  testthat::expect_identical(unsorted_out, sorted_out)

  # Bad config inputs (missing path, NA, length > 1, missing grid_scaled key).
  testthat::expect_error(
    whep::build_grazing_water_lpjml(
      run$run_dir,
      1750L,
      file.path(run$run_dir, "absent.json")
    ),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, NA_character_),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::build_grazing_water_lpjml(
      run$run_dir,
      1750L,
      c(run$config, run$config)
    ),
    class = "whep_grazing_water_input"
  )
  cfg_nokey <- file.path(run$run_dir, "nokey.json")
  jsonlite::write_json(list(other = 1L), cfg_nokey, auto_unbox = TRUE)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, cfg_nokey),
    class = "whep_grazing_water_input"
  )

  # Wrong lon units aborts with whep_grazing_water_input.
  nc <- ncdf4::nc_open(
    file.path(run$run_dir, "cft_consump_water_g.nc"),
    write = TRUE
  )
  ncdf4::ncatt_put(nc, "lon", "units", "degrees")
  ncdf4::nc_close(nc)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run$run_dir, 1750L, run$config),
    class = "whep_grazing_water_input"
  )

  # Single-year NetCDF with 365_day calendar, zero-padded date, and units = "1".
  run1 <- withr::local_tempdir()
  write_1yr <- function(spec) {
    bands <- c("irrigated grassland", "rainfed grassland")
    lon <- ncdf4::ncdim_def("lon", "degrees_east", c(-179.75, 179.75))
    lat <- ncdf4::ncdim_def("lat", "degrees_north", c(-89.75, 89.75))
    pft <- ncdf4::ncdim_def("pft", "", seq_len(2L))
    len <- ncdf4::ncdim_def("len", "", seq_len(19L))
    time <- ncdf4::ncdim_def("time", "days since 2000-01-01", 0)
    val_v <- ncdf4::ncvar_def(
      spec$var,
      spec$units,
      list(lon, lat, pft, time),
      missval = -9999
    )
    nm_v <- ncdf4::ncvar_def("NamePFT", "", list(len, pft), prec = "char")
    nc_f <- ncdf4::nc_create(file.path(run1, spec$file), list(val_v, nm_v))
    on.exit(ncdf4::nc_close(nc_f))
    ncdf4::ncvar_put(nc_f, nm_v, bands)
    vals <- c(spec$zero, NA, NA, NA, spec$positive, NA, NA, NA)
    ncdf4::ncvar_put(nc_f, val_v, array(vals, dim = c(2, 2, 2, 1)))
    ncdf4::ncatt_put(nc_f, 0, "source", "Synthetic LPJmL fixture")
    ncdf4::ncatt_put(nc_f, 0, "GIT_hash", "fixture")
    ncdf4::ncatt_put(nc_f, 0, "history", "Mon Aug 31 14:13:10 2026: cfg.json")
    ncdf4::ncatt_put(nc_f, "time", "calendar", "365_day")
  }
  specs1 <- tibble::tribble(
    ~file,                    ~var,              ~units,  ~zero,    ~positive,
    "cft_consump_water_g.nc", "consump_water_g", "mm/yr", NA_real_, 100,
    "cft_consump_water_b.nc", "consump_water_b", "mm/yr", NA_real_, 5,
    "cftfrac.nc",             "CFTfrac",         "1",     0,        0.25
  )
  purrr::walk(seq_len(nrow(specs1)), function(i) write_1yr(specs1[i, ]))
  cfg1 <- file.path(run1, "cfg.json")
  jsonlite::write_json(list(grid_scaled = FALSE), cfg1, auto_unbox = TRUE)
  out1 <- whep::build_grazing_water_lpjml(run1, years = 2000L, config = cfg1)
  testthat::expect_identical(nrow(out1), 4L)
  testthat::expect_true(all(out1$year == 2000L))
  testthat::expect_true(all(out1$lon == -179.75))

  # Cell with one grassland band present and the other NA in cftfrac.nc aborts.
  nc_sf <- ncdf4::nc_open(file.path(run1, "cftfrac.nc"), write = TRUE)
  ncdf4::ncvar_put(
    nc_sf,
    "CFTfrac",
    NA_real_,
    start = c(1, 1, 1, 1),
    count = c(1, 1, 1, 1)
  )
  ncdf4::nc_close(nc_sf)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(run1, years = 2000L, config = cfg1),
    class = "whep_grazing_water_input"
  )
})

testthat::test_that("NaN water_mm on zero-area stand aborts cleanly", {
  inp <- .gwlp_test_inputs()

  nan_green <- inp
  nan_green$green$value[2L] <- NaN
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = nan_green),
    class = "whep_grazing_water_input"
  )

  nan_blue <- inp
  nan_blue$blue$value[2L] <- NaN
  testthat::expect_error(
    whep::build_grazing_water_lpjml(data = nan_blue),
    class = "whep_grazing_water_input"
  )
})
