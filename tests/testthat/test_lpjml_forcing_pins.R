# Offline regression tests for the climate-forcing pin guard,
# `validation/lpjml_forcing_pins.R` (#824).
#
# What is exercised here is the comparison, baseline contract, and NetCDF
# sweeping logic over synthetic offline fixtures -- never the remote pins board
# (#490). Reading the real pins is what `Rscript validation/lpjml_forcing_pins.R`
# does.
#
# `validation/` is in `.Rbuildignore`, so these tests skip cleanly under
# `R CMD check` (built tarball) and run in `devtools::test()` and the CI
# `offline-tests` workflow against the source tree.

.lpjml_forcing_pins_env <- function() {
  path <- testthat::test_path("..", "..", "validation", "lpjml_forcing_pins.R")
  testthat::skip_if_not(
    file.exists(path),
    "validation/ is .Rbuildignore'd, so it is absent from a built package"
  )
  env <- new.env(parent = globalenv())
  source(path, local = env)
  env
}

.forcing_baseline <- function() {
  path <- testthat::test_path(
    "..",
    "..",
    "validation",
    "gt_lpjml_forcing_pins.json"
  )
  testthat::skip_if_not(
    file.exists(path),
    "validation/ is .Rbuildignore'd, so it is absent from a built package"
  )
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

# Recorded `lpjml-rsds-era5-2017-2023` negative count from #824.
.rsds_era5_below <- 1823843

.forcing_observed <- function(...) {
  utils::modifyList(
    list(
      alias = "lpjml-rsds-era5-2017-2023",
      fatal = NULL,
      variable = "rsds",
      dims = "1440x721x84",
      n_steps = 84L,
      below = .rsds_era5_below,
      above = 0,
      bad_steps = 24L,
      n_missing = 0,
      minimum = -3.968253804487e-05,
      maximum = 468.413635253906
    ),
    list(...)
  )
}

.forcing_expected <- function(...) {
  utils::modifyList(
    list(
      variable = "rsds",
      dims = "1440x721x84",
      below = .rsds_era5_below,
      above = 0,
      bad_steps = 24L,
      n_missing = 0,
      minimum = -3.968253804487e-05,
      maximum = 468.413635253906
    ),
    list(...)
  )
}

.write_forcing_nc <- function(
  path,
  var_name,
  values,
  add_crs = FALSE,
  include_time = TRUE
) {
  d_lon <- ncdf4::ncdim_def("lon", "degrees_east", c(0, 1))
  d_lat <- ncdf4::ncdim_def("lat", "degrees_north", c(0, 1))
  dims <- if (include_time) {
    n_t <- dim(values)[[3L]]
    d_time <- ncdf4::ncdim_def("time", "months", seq_len(n_t))
    list(d_lon, d_lat, d_time)
  } else {
    list(d_lon, d_lat)
  }

  data_var <- ncdf4::ncvar_def(
    name = var_name,
    units = "1",
    dim = dims,
    missval = -9999,
    prec = "double"
  )
  vars <- if (add_crs) {
    crs_var <- ncdf4::ncvar_def(
      name = "crs",
      units = "",
      dim = list(),
      missval = NULL,
      prec = "integer"
    )
    list(crs_var, data_var)
  } else {
    list(data_var)
  }

  nc <- ncdf4::nc_create(path, vars)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  if (add_crs) {
    ncdf4::ncvar_put(nc, "crs", 4326L)
  }
  ncdf4::ncvar_put(nc, var_name, values)
  invisible(path)
}

test_that("committed baseline matches all 6 forcing pins and passes check_one", {
  env <- .lpjml_forcing_pins_env()
  baseline <- .forcing_baseline()

  spec_aliases <- vapply(env$PIN_SPECS, function(s) s$alias, character(1))
  spec_vars <- vapply(env$PIN_SPECS, function(s) s$variable, character(1))

  expect_length(spec_aliases, 6L)
  expect_setequal(names(baseline$pins), spec_aliases)

  # Non-negativity floor must be inclusive 0 for every forcing variable.
  for (v in unique(spec_vars)) {
    expect_true(v %in% names(env$BOUNDS))
    expect_equal(env$BOUNDS[[v]][[1L]], 0)
    expect_gt(env$BOUNDS[[v]][[2L]], 0)
  }

  # Exact recorded counts from the #824 census.
  rsds_era5 <- baseline$pins[["lpjml-rsds-era5-2017-2023"]]
  expect_equal(rsds_era5$below, .rsds_era5_below)
  expect_equal(rsds_era5$above, 0)
  expect_equal(rsds_era5$bad_steps, 24)
  expect_equal(rsds_era5$n_missing, 0)
  expect_equal(rsds_era5$dims, "1440x721x84")

  clean_aliases <- setdiff(spec_aliases, "lpjml-rsds-era5-2017-2023")
  expect_length(clean_aliases, 5L)
  for (alias in clean_aliases) {
    rec <- baseline$pins[[alias]]
    expect_equal(rec$below, 0)
    expect_equal(rec$above, 0)
    expect_equal(rec$bad_steps, 0)
    expect_equal(rec$n_missing, 0)
  }

  # Every pin passes check_one() when observed matches the recorded baseline:
  # KNOWN for rsds-era5 (known #824 violation) and ok for the 5 clean pins.
  for (alias in spec_aliases) {
    rec <- baseline$pins[[alias]]
    obs <- utils::modifyList(rec, list(alias = alias, fatal = NULL))
    row <- env$check_one(obs, rec)
    if (identical(alias, "lpjml-rsds-era5-2017-2023")) {
      expect_equal(row$verdict, "KNOWN")
      expect_match(row$detail, "1823843 impossible values, unchanged")
    } else {
      expect_equal(row$verdict, "ok")
    }
  }
})

test_that("rising negative count on rsds-era5 is flagged as DEVIATES (ROSE)", {
  env <- .lpjml_forcing_pins_env()

  row <- env$check_one(
    .forcing_observed(below = .rsds_era5_below + 1),
    .forcing_expected()
  )

  expect_equal(row$verdict, "DEVIATES")
  expect_match(row$detail, "1,823,844 vs recorded 1,823,843")
  expect_match(row$detail, "ROSE: new corruption")
})

test_that("rising negative count on a clean pin is flagged as DEVIATES (ROSE)", {
  env <- .lpjml_forcing_pins_env()
  clean_obs <- .forcing_observed(
    alias = "lpjml-rsds-isimip-1901-2019",
    dims = "720x360x1428",
    below = 1,
    minimum = -1e-6,
    maximum = 475.035
  )
  clean_exp <- .forcing_expected(
    dims = "720x360x1428",
    below = 0,
    bad_steps = 0L,
    minimum = 0,
    maximum = 475.035
  )

  row <- env$check_one(clean_obs, clean_exp)

  expect_equal(row$verdict, "DEVIATES")
  expect_match(row$detail, "below 1 vs recorded 0")
  expect_match(row$detail, "ROSE: new corruption")
})

# Bidirectional guarantee (#824): rebuilding lpjml-rsds-era5-2017-2023 drops
# its negative count to 0 (or below 1,823,843) and must fail loudly so the
# baseline is explicitly re-recorded to 0 rather than passing quietly.
test_that("falling negative count on rsds-era5 is flagged as DEVIATES (FELL)", {
  env <- .lpjml_forcing_pins_env()

  rebuilt <- env$check_one(
    .forcing_observed(below = 0, bad_steps = 0L, minimum = 0),
    .forcing_expected()
  )
  expect_equal(rebuilt$verdict, "DEVIATES")
  expect_match(rebuilt$detail, "below 0 vs recorded 1,823,843")
  expect_match(rebuilt$detail, "FELL: pin rebuilt\\?")

  partial <- env$check_one(
    .forcing_observed(below = .rsds_era5_below - 1),
    .forcing_expected()
  )
  expect_equal(partial$verdict, "DEVIATES")
  expect_match(partial$detail, "1,823,842 vs recorded 1,823,843")
  expect_match(partial$detail, "FELL: pin rebuilt\\?")
})

test_that("above and n_missing counts are checked bidirectionally", {
  env <- .lpjml_forcing_pins_env()

  above_rose <- env$check_one(
    .forcing_observed(above = 2),
    .forcing_expected(above = 0)
  )
  expect_equal(above_rose$verdict, "DEVIATES")
  expect_match(above_rose$detail, "above 2 vs recorded 0 \\(ROSE:")

  above_fell <- env$check_one(
    .forcing_observed(above = 0),
    .forcing_expected(above = 2)
  )
  expect_equal(above_fell$verdict, "DEVIATES")
  expect_match(above_fell$detail, "above 0 vs recorded 2 \\(FELL:")

  miss_rose <- env$check_one(
    .forcing_observed(n_missing = 5),
    .forcing_expected(n_missing = 0)
  )
  expect_equal(miss_rose$verdict, "DEVIATES")
  expect_match(miss_rose$detail, "n_missing 5 vs recorded 0 \\(ROSE:")

  miss_fell <- env$check_one(
    .forcing_observed(n_missing = 0),
    .forcing_expected(n_missing = 5)
  )
  expect_equal(miss_fell$verdict, "DEVIATES")
  expect_match(miss_fell$detail, "n_missing 0 vs recorded 5 \\(FELL:")
})

test_that("changed or missing grid dims is flagged as DEVIATES", {
  env <- .lpjml_forcing_pins_env()

  regridded <- env$check_one(
    .forcing_observed(dims = "720x360x84"),
    .forcing_expected(dims = "1440x721x84")
  )
  expect_equal(regridded$verdict, "DEVIATES")
  expect_match(regridded$detail, "grid 720x360x84 vs recorded 1440x721x84")

  # Missing/NULL/NA/empty dims must never pass silently via sprintf(..., NULL).
  exp_missing <- .forcing_expected()
  exp_missing$dims <- NULL
  row_exp_null <- env$check_one(.forcing_observed(), exp_missing)
  expect_equal(row_exp_null$verdict, "DEVIATES")
  expect_match(row_exp_null$detail, "grid invalid/missing")

  obs_missing <- .forcing_observed()
  obs_missing$dims <- NULL
  row_obs_null <- env$check_one(obs_missing, .forcing_expected())
  expect_equal(row_obs_null$verdict, "DEVIATES")
  expect_match(row_obs_null$detail, "grid invalid/missing")

  row_both_null <- env$check_one(obs_missing, exp_missing)
  expect_equal(row_both_null$verdict, "DEVIATES")
  expect_match(row_both_null$detail, "grid invalid/missing")

  row_both_na <- env$check_one(
    .forcing_observed(dims = NA_character_),
    .forcing_expected(dims = NA_character_)
  )
  expect_equal(row_both_na$verdict, "DEVIATES")
  expect_match(row_both_na$detail, "grid invalid/missing")

  row_both_empty <- env$check_one(
    .forcing_observed(dims = ""),
    .forcing_expected(dims = "")
  )
  expect_equal(row_both_empty$verdict, "DEVIATES")
  expect_match(row_both_empty$detail, "grid invalid/missing")
})

test_that("fatal measurement error yields SCHEMA and unrecorded pin yields NEW", {
  env <- .lpjml_forcing_pins_env()

  schema_row <- env$check_one(
    list(
      alias = "lpjml-rsds-era5-2017-2023",
      fatal = "variable rsds absent; file carries: crs"
    ),
    .forcing_expected()
  )
  expect_equal(schema_row$verdict, "SCHEMA")
  expect_match(schema_row$detail, "variable rsds absent")

  new_row <- env$check_one(.forcing_observed(), NULL)
  expect_equal(new_row$verdict, "NEW")
  expect_match(new_row$detail, "record it")
})

test_that("measure_pin enforces inclusive >= 0 floor, ceiling, and n_missing", {
  testthat::skip_if_not_installed("ncdf4")
  env <- .lpjml_forcing_pins_env()

  # 2 x 2 x 3 rsds grid:
  #   step 1: exact 0 (night) and exact ceiling 1500 -> 0 violations
  #   step 2: two negative values and one above 1500 -> 2 below, 1 above
  #   step 3: all non-finite (NA, NaN, Inf, -Inf) -> 4 n_missing, 0 bound hits
  vals <- array(
    c(
      0,
      100,
      468,
      1500,
      -3.968254e-05,
      -0.01,
      200,
      1500.1,
      NA_real_,
      NaN,
      Inf,
      -Inf
    ),
    dim = c(2L, 2L, 3L)
  )
  nc_path <- withr::local_tempfile(fileext = ".nc")
  .write_forcing_nc(nc_path, "rsds", vals)

  testthat::local_mocked_bindings(
    whep_read_file = function(...) nc_path,
    .package = "whep"
  )

  res <- env$measure_pin(
    list(alias = "lpjml-rsds-era5-2017-2023", variable = "rsds")
  )
  expect_null(res$fatal)
  expect_equal(res$dims, "2x2x3")
  expect_equal(res$n_steps, 3L)
  expect_equal(res$below, 2)
  expect_equal(res$above, 1)
  expect_equal(res$bad_steps, 1L)
  expect_equal(res$n_missing, 4)
  expect_equal(res$minimum, -0.01, tolerance = 1e-12)
  expect_equal(res$maximum, 1500.1, tolerance = 1e-12)

  # All-NA grid yields NA_real_ min/max and non-zero n_missing, never Inf/-Inf.
  na_path <- withr::local_tempfile(fileext = ".nc")
  .write_forcing_nc(
    na_path,
    "rsds",
    array(NA_real_, dim = c(2L, 2L, 1L))
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(...) na_path,
    .package = "whep"
  )
  na_res <- env$measure_pin(
    list(alias = "lpjml-rsds-era5-2017-2023", variable = "rsds")
  )
  expect_null(na_res$fatal)
  expect_equal(na_res$below, 0)
  expect_equal(na_res$above, 0)
  expect_equal(na_res$n_missing, 4)
  expect_true(is.na(na_res$minimum))
  expect_true(is.na(na_res$maximum))
})

test_that("measure_pin selects variable by name and flags schema errors", {
  testthat::skip_if_not_installed("ncdf4")
  env <- .lpjml_forcing_pins_env()

  # Dimensionless `crs` placed BEFORE `wind` mirrors real ERA5/ISIMIP files.
  wind_vals <- array(c(0, 0.5, 5, 10, 1, 2, 3, 20), dim = c(2L, 2L, 2L))
  nc_crs <- withr::local_tempfile(fileext = ".nc")
  .write_forcing_nc(nc_crs, "wind", wind_vals, add_crs = TRUE)

  testthat::local_mocked_bindings(
    whep_read_file = function(...) nc_crs,
    .package = "whep"
  )

  ok_res <- env$measure_pin(
    list(alias = "lpjml-wind-era5-2017-2023", variable = "wind")
  )
  expect_null(ok_res$fatal)
  expect_equal(ok_res$dims, "2x2x2")
  expect_equal(ok_res$below, 0)
  expect_equal(ok_res$above, 0)

  # Missing variable name returns fatal SCHEMA error.
  missing_res <- env$measure_pin(
    list(alias = "lpjml-wind-era5-2017-2023", variable = "notavar")
  )
  expect_match(missing_res$fatal, "variable notavar absent")

  # Variable present in NetCDF (even with negative values) but absent from
  # BOUNDS returns fatal SCHEMA rather than silently counting 0 violations.
  nc_unknown <- withr::local_tempfile(fileext = ".nc")
  .write_forcing_nc(
    nc_unknown,
    "tas",
    array(c(-10, -5, -1, 0, -2, -3, -4, -5), dim = c(2L, 2L, 2L))
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(...) nc_unknown,
    .package = "whep"
  )
  nobounds_res <- env$measure_pin(
    list(alias = "lpjml-tas-test", variable = "tas")
  )
  expect_match(nobounds_res$fatal, "no configured bounds")

  # Variable lacking a `time` dimension returns fatal SCHEMA error.
  nc_notime <- withr::local_tempfile(fileext = ".nc")
  .write_forcing_nc(
    nc_notime,
    "rsds",
    matrix(c(0, 10, 20, 30), nrow = 2L, ncol = 2L),
    include_time = FALSE
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(...) nc_notime,
    .package = "whep"
  )
  notime_res <- env$measure_pin(
    list(alias = "lpjml-rsds-era5-2017-2023", variable = "rsds")
  )
  expect_match(notime_res$fatal, "expected exactly one time dimension")
})

test_that("report summarizes clean/KNOWN state and flags deviations loudly", {
  env <- .lpjml_forcing_pins_env()
  baseline <- .forcing_baseline()

  observed <- lapply(names(baseline$pins), function(alias) {
    utils::modifyList(baseline$pins[[alias]], list(alias = alias, fatal = NULL))
  })
  names(observed) <- names(baseline$pins)

  out_ok <- paste(
    utils::capture.output(
      suppressMessages(env$report(observed, baseline)),
      type = "output"
    ),
    collapse = "\n"
  )
  expect_match(out_ok, "lpjml-rsds-era5-2017-2023")
  expect_match(out_ok, "KNOWN")

  # Simulate rebuilding lpjml-rsds-era5-2017-2023 cleanly (below -> 0).
  observed_rebuilt <- observed
  observed_rebuilt[["lpjml-rsds-era5-2017-2023"]]$below <- 0
  observed_rebuilt[["lpjml-rsds-era5-2017-2023"]]$minimum <- 0

  msgs <- character()
  out_dev <- paste(
    utils::capture.output(
      withCallingHandlers(
        env$report(observed_rebuilt, baseline),
        message = function(m) {
          msgs <<- c(msgs, conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      ),
      type = "output"
    ),
    collapse = "\n"
  )
  all_txt <- paste(c(out_dev, msgs), collapse = "\n")
  expect_match(all_txt, "DEVIATES")
  expect_match(all_txt, "1 of 6 forcing pins deviate")
  expect_match(all_txt, "FELL: pin rebuilt\\?")
  expect_match(all_txt, "--record")
})
