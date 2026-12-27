# The LPJmL-derived-pin tripwire, `validation/lpjml_pins.R` (#559).
#
# What is exercised here is the COMPARISON, not the pins. `check_one()` and the
# four detectors it composes are pure functions over two lists, so they can be
# driven from hand-built fixtures. Reading a pin is what
# `Rscript validation/lpjml_pins.R` does, and it needs the pins board -- which
# is the one thing a test may not touch (#490).
#
# `validation/` is in `.Rbuildignore`, so this file is absent from the built
# tarball and these tests skip under `R CMD check`. They are not thereby
# unrun: `offline-tests.yaml` checks the repository out and calls
# `devtools::test()` against the source tree, where `validation/` is present.

.lpjml_pins_env <- function() {
  path <- testthat::test_path("..", "..", "validation", "lpjml_pins.R")
  testthat::skip_if_not(
    file.exists(path),
    "validation/ is .Rbuildignore'd, so it is absent from a built package"
  )
  env <- new.env(parent = globalenv())
  # Sourcing runs nothing. Both the package load at the head of the script and
  # the `main()` call at its foot are guarded on `sys.nframe() == 0L`, which is
  # true only under `Rscript` and false inside `source()`.
  source(path, local = env)
  env
}

.lpjml_pins_baseline <- function() {
  path <- testthat::test_path("..", "..", "validation", "gt_lpjml_pins.json")
  testthat::skip_if_not(
    file.exists(path),
    "validation/ is .Rbuildignore'd, so it is absent from a built package"
  )
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

# The recorded lpjml-grass-productivity row of `gt_lpjml_pins.json`, so the
# fixtures below deviate from a real baseline rather than a made-up one.
.recorded_mean <- 183.282239534719

.pin_observed <- function(...) {
  utils::modifyList(
    list(
      alias = "lpjml-grass-productivity",
      fatal = NULL,
      n_rows = 6809325,
      first_year = 1901,
      last_year = 2023,
      n_window = 611000,
      mean = .recorded_mean,
      median = 102.713092803955,
      violations = tibble::tibble(
        column = "grass_npp",
        below = 0L,
        above = 0L,
        n_missing = 0L
      )
    ),
    list(...)
  )
}

.pin_expected <- function(...) {
  utils::modifyList(
    list(
      n_rows = 6809325,
      first_year = 1901,
      last_year = 2023,
      mean = .recorded_mean,
      median = 102.713092803955
    ),
    list(...)
  )
}

test_that("a pin matching its recorded baseline passes", {
  env <- .lpjml_pins_env()

  row <- env$check_one(.pin_observed(), .pin_expected())

  expect_equal(row$verdict, "ok")
  expect_equal(row$pin, "lpjml-grass-productivity")
})

# The headline guarantee of #559: a pin swap must not pass quietly. 1e-4 is two
# orders below the 1.7% hydrology shift that slipped through at the 2% tolerance
# the script was originally written with, and one order above MAGNITUDE_TOL.
test_that("a recorded mean off by 1e-4 relative is flagged", {
  env <- .lpjml_pins_env()

  row <- env$check_one(
    .pin_observed(mean = .recorded_mean * (1 + 1e-4)),
    .pin_expected()
  )

  expect_equal(row$verdict, "DEVIATES")
  expect_match(row$detail, "vs recorded")
})

test_that("the flagging is two-sided", {
  env <- .lpjml_pins_env()

  row <- env$check_one(
    .pin_observed(mean = .recorded_mean * (1 - 1e-4)),
    .pin_expected()
  )

  expect_equal(row$verdict, "DEVIATES")
})

# Pins the tolerance itself. Without this the test above would still pass if
# MAGNITUDE_TOL were tightened to 0, which would make every run flag on
# floating-point summation order alone.
test_that("drift within MAGNITUDE_TOL is not flagged", {
  env <- .lpjml_pins_env()

  expect_equal(env$MAGNITUDE_TOL, 1e-5)
  row <- env$check_one(
    .pin_observed(mean = .recorded_mean * (1 + 1e-6)),
    .pin_expected()
  )

  expect_equal(row$verdict, "ok")
})

test_that("a changed row count is flagged", {
  env <- .lpjml_pins_env()

  row <- env$check_one(.pin_observed(n_rows = 6809324), .pin_expected())

  expect_equal(row$verdict, "DEVIATES")
  expect_match(row$detail, "rows 6809324 vs recorded 6809325")
})

test_that("a changed year span is flagged", {
  env <- .lpjml_pins_env()

  row <- env$check_one(.pin_observed(last_year = 2019), .pin_expected())

  expect_equal(row$verdict, "DEVIATES")
  expect_match(row$detail, "span 1901-2019 vs recorded 1901-2023")
})

# An impossibility violation says something different from baseline drift --
# a broken layer rather than a changed model -- so it must survive into the
# detail even when the magnitudes are untouched.
test_that("an impossible value is flagged as such, not as drift", {
  env <- .lpjml_pins_env()

  row <- env$check_one(
    .pin_observed(
      violations = tibble::tibble(
        column = "grass_npp",
        below = 3L,
        above = 0L,
        n_missing = 0L
      )
    ),
    .pin_expected()
  )

  expect_equal(row$verdict, "DEVIATES")
  expect_match(row$detail, "IMPOSSIBLE VALUES: grass_npp 3 below/0 above")
})

test_that("a pin missing a required column is a schema failure", {
  env <- .lpjml_pins_env()

  row <- env$check_one(
    list(
      alias = "lpjml-grass-productivity",
      fatal = "missing columns: grass_npp",
      n_rows = 6809325
    ),
    .pin_expected()
  )

  expect_equal(row$verdict, "SCHEMA")
  expect_match(row$detail, "missing columns: grass_npp")
})

test_that("a pin absent from the baseline is reported, not skipped", {
  env <- .lpjml_pins_env()

  row <- env$check_one(.pin_observed(), NULL)

  expect_equal(row$verdict, "NEW")
  expect_match(row$detail, "record it")
})

# The contract between the two files: `validate_all.R` folds this check into
# its scorecard by parsing one METRIC line, exactly as it does for
# `stability.R` and `nourishment_axis.R`. If either side of that line moves,
# the sweep silently scores the tripwire as unavailable -- the failure mode
# #559 exists to remove.
test_that("the METRIC line is the one validate_all.R parses", {
  env <- .lpjml_pins_env()
  table <- tibble::tibble(
    pin = c("a", "b", "c", "d", "e"),
    n_rows = c(1, 2, 3, 4, 5),
    verdict = c("ok", "ok", "DEVIATES", "SCHEMA", "NEW"),
    detail = c(
      "mean 1",
      "mean 2",
      "IMPOSSIBLE VALUES: swc_topsoil 0 below/7 above",
      "missing columns: year",
      "not in the baseline; record it"
    )
  )

  metric <- grep(
    "^METRIC",
    capture.output(env$emit_metric(table)),
    value = TRUE
  )
  # The parser `validate_all.R` applies, character for character.
  pin_num <- function(key) {
    as.numeric(sub(paste0(".*", key, "=([0-9]+).*"), "\\1", metric))
  }

  expect_length(metric, 1L)
  expect_equal(pin_num("pins_checked"), 5)
  expect_equal(pin_num("pins_ok"), 2)
  expect_equal(pin_num("deviating"), 1)
  expect_equal(pin_num("schema"), 2)
  expect_equal(pin_num("impossible"), 1)
})

test_that("committed baseline records full compare_years and valid 4-pin schema", {
  env <- .lpjml_pins_env()
  baseline <- .lpjml_pins_baseline()

  expect_identical(as.integer(env$COMPARE_YEARS), 2000:2010)

  # Regression guard: gt_lpjml_pins.json previously stored range(COMPARE_YEARS)
  # = [2000, 2010], which looked like a 2-year set and led commit ddea1044 to
  # record 2-year endpoint stats for lpjml-grass-natural-net-c while
  # measure_pin() aggregates all 11 years in 2000:2010.
  recorded_years <- unlist(baseline$compare_years, use.names = FALSE)
  expect_identical(as.integer(recorded_years), as.integer(env$COMPARE_YEARS))
  expect_length(recorded_years, 11L)

  spec_aliases <- vapply(env$PIN_SPECS, function(s) s$alias, character(1))
  expect_length(spec_aliases, 4L)
  expect_setequal(names(baseline$pins), spec_aliases)

  req_fields <- c("n_rows", "first_year", "last_year", "mean", "median")
  for (alias in spec_aliases) {
    rec <- baseline$pins[[alias]]
    expect_true(all(req_fields %in% names(rec)))
    for (fld in req_fields) {
      val <- rec[[fld]]
      expect_true(is.numeric(val) && length(val) == 1L && is.finite(val))
    }
    expect_gt(rec$n_rows, 0)
    expect_lte(rec$first_year, min(env$COMPARE_YEARS))
    expect_gte(rec$last_year, max(env$COMPARE_YEARS))
  }

  # Verified 11-year (2000:2010) stats on lpjml-grass-natural-net-c pin
  # version 20260904T134731Z-30ee1 (hash 30ee1fd4ba5d83da, 27,753,566 rows).
  net_c <- baseline$pins[["lpjml-grass-natural-net-c"]]
  expect_equal(net_c$n_rows, 27753566)
  expect_equal(net_c$first_year, 1750)
  expect_equal(net_c$last_year, 2023)
  expect_equal(net_c$mean, 6.609501901707, tolerance = 1e-9)
  expect_equal(net_c$median, 5.11118093262, tolerance = 1e-9)
  # Explicitly not the erroneous 2-year c(2000, 2010) endpoint averages.
  expect_gt(abs(net_c$mean - 6.64090015807), 0.02)
  expect_gt(abs(net_c$median - 5.15889831543), 0.02)
})

test_that("write_baseline writes full COMPARE_YEARS sequence, not endpoints", {
  env <- .lpjml_pins_env()
  tmp <- withr::local_tempfile(fileext = ".json")
  env$BASELINE_PATH <- tmp

  obs <- list(
    "lpjml-grass-natural-net-c" = list(
      n_rows = 27753566,
      first_year = 1750,
      last_year = 2023,
      mean = 6.609501901707,
      median = 5.11118093262
    )
  )
  suppressMessages(env$write_baseline(obs))

  recorded <- env$read_baseline()
  recorded_years <- unlist(recorded$compare_years, use.names = FALSE)
  expect_identical(as.integer(recorded_years), as.integer(env$COMPARE_YEARS))
  expect_length(recorded_years, length(env$COMPARE_YEARS))
  expect_equal(
    recorded$pins[["lpjml-grass-natural-net-c"]]$mean,
    6.609501901707,
    tolerance = 1e-11
  )
  expect_equal(
    recorded$pins[["lpjml-grass-natural-net-c"]]$median,
    5.11118093262,
    tolerance = 1e-11
  )
})

test_that("measure_pin evaluates all years in seq(lo, hi), not just endpoints", {
  env <- .lpjml_pins_env()
  spec <- Filter(
    function(s) identical(s$alias, "lpjml-grass-natural-net-c"),
    env$PIN_SPECS
  )[[1L]]

  lo <- min(env$COMPARE_YEARS)
  hi <- max(env$COMPARE_YEARS)
  full_seq <- seq.int(lo, hi)
  expect_length(full_seq, 11L)

  # Out-of-window years carry 50; endpoints carry 10; interior 9 years carry 1.
  # An endpoint-only bug c(lo, hi) would yield mean = 10 and median = 10, while
  # evaluating all 11 years yields mean = (2 * 10 + 9 * 1) / 11 and median = 1.
  years <- seq.int(lo - 1L, hi + 1L)
  npp_vals <- dplyr::case_when(
    years < lo | years > hi ~ 50,
    years %in% c(lo, hi) ~ 10,
    .default = 1
  )
  synth <- tibble::tibble(
    lon = 0,
    lat = 0,
    year = years,
    land_use = "natural",
    npp_c_mgc_ha_yr = npp_vals,
    net_c_mgc_ha_yr = npp_vals * 0.8
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(...) synth,
    .package = "whep"
  )

  obs <- env$measure_pin(spec)

  expect_null(obs$fatal)
  expect_equal(obs$n_rows, length(years))
  expect_equal(obs$first_year, lo - 1L)
  expect_equal(obs$last_year, hi + 1L)
  expect_equal(obs$n_window, length(full_seq))
  expect_equal(
    obs$mean,
    (2 * 10 + (length(full_seq) - 2) * 1) / length(full_seq)
  )
  expect_gt(abs(obs$mean - 10), 1)
  expect_equal(obs$median, 1)
  expect_true(all(obs$violations$below == 0L))
  expect_true(all(obs$violations$above == 0L))

  # An impossible negative value occurring only in an interior year (2005)
  # must also be caught, confirming bounds run over the full sequence.
  synth_bad <- synth
  synth_bad$net_c_mgc_ha_yr[synth_bad$year == 2005L] <- -0.5
  testthat::local_mocked_bindings(
    whep_read_file = function(...) synth_bad,
    .package = "whep"
  )
  obs_bad <- env$measure_pin(spec)
  net_viol <- obs_bad$violations[
    obs_bad$violations$column == "net_c_mgc_ha_yr",
  ]
  expect_equal(net_viol$below, 1L)
  row_bad <- env$check_one(
    obs_bad,
    list(
      n_rows = obs_bad$n_rows,
      first_year = obs_bad$first_year,
      last_year = obs_bad$last_year,
      mean = obs_bad$mean,
      median = obs_bad$median
    )
  )
  expect_equal(row_bad$verdict, "DEVIATES")
  expect_match(
    row_bad$detail,
    "IMPOSSIBLE VALUES: net_c_mgc_ha_yr 1 below/0 above"
  )

  # Missing required column returns a fatal SCHEMA error.
  synth_missing <- dplyr::select(synth, -"net_c_mgc_ha_yr")
  testthat::local_mocked_bindings(
    whep_read_file = function(...) synth_missing,
    .package = "whep"
  )
  obs_missing <- env$measure_pin(spec)
  expect_match(obs_missing$fatal, "missing columns: net_c_mgc_ha_yr")
})

test_that("report flags baseline compare_years mismatch against COMPARE_YEARS", {
  env <- .lpjml_pins_env()
  baseline <- .lpjml_pins_baseline()

  observed <- lapply(env$PIN_SPECS, function(spec) {
    rec <- baseline$pins[[spec$alias]]
    list(
      alias = spec$alias,
      fatal = NULL,
      n_rows = rec$n_rows,
      first_year = rec$first_year,
      last_year = rec$last_year,
      n_window = 100L,
      mean = rec$mean,
      median = rec$median,
      violations = tibble::tibble(
        column = names(spec$bounds),
        below = 0L,
        above = 0L,
        n_missing = 0L,
        n_finite = 100L
      )
    )
  })
  names(observed) <- vapply(env$PIN_SPECS, function(s) s$alias, character(1))

  baseline_ok <- baseline
  baseline_ok$compare_years <- as.list(as.integer(env$COMPARE_YEARS))
  out_ok <- utils::capture.output(
    suppressMessages(env$report(observed, baseline_ok))
  )
  metric_ok <- grep("^METRIC", out_ok, value = TRUE)
  expect_match(metric_ok, "pins_checked=4 pins_ok=4 deviating=0")

  # Old ambiguous 2-element range [2000, 2010] must be flagged as deviating
  # even when the numeric means agree.
  baseline_endpoints <- baseline
  baseline_endpoints$compare_years <- list(2000L, 2010L)
  out_bad <- utils::capture.output(
    suppressMessages(env$report(observed, baseline_endpoints))
  )
  metric_bad <- grep("^METRIC", out_bad, value = TRUE)
  expect_match(metric_bad, "pins_checked=4 pins_ok=0 deviating=4")
  expect_match(paste(out_bad, collapse = "\n"), "compare_years")

  # Missing compare_years is also flagged rather than silently passing.
  baseline_missing <- baseline
  baseline_missing$compare_years <- NULL
  out_null <- utils::capture.output(
    suppressMessages(env$report(observed, baseline_missing))
  )
  metric_null <- grep("^METRIC", out_null, value = TRUE)
  expect_match(metric_null, "pins_checked=4 pins_ok=0 deviating=4")

  # Unit coverage of compare_years_problem() edge cases.
  expect_length(
    env$compare_years_problem(list(compare_years = 2000:2010)),
    0L
  )
  expect_match(
    env$compare_years_problem(list(compare_years = list(2000.5, 2001L))),
    "missing or non-integer"
  )
  expect_match(
    env$compare_years_problem(list(compare_years = list(2000L, NULL))),
    "missing or non-integer"
  )
  expect_match(
    env$compare_years_problem(list(compare_years = c(TRUE, FALSE))),
    "missing or non-integer"
  )
  expect_match(
    env$compare_years_problem(list(compare_years = rev(2000:2010))),
    "!= COMPARE_YEARS"
  )
})
