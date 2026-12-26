# All fixtures are injected, so the suite never reaches FAOSTAT.

.id_cv <- function() {
  tibble::tribble(
    ~year, ~area_code, ~cv,
    2001L, 10L,        0.25,
    2002L, 10L,        0.24,
    2001L, 20L,        0.17
  )
}

testthat::test_that("the CV becomes a log-SD, not a raw standard deviation", {
  # sigma = sqrt(log(1 + cv^2)), the conversion FAO performs itself. Treating a
  # raw CV as a log-SD errs about 1.5% at a CV of 0.25, which is the median
  # country -- small, systematic, and free to get right.
  out <- whep::build_intake_dispersion(
    data = list(habitual_cv = .id_cv()),
    nutrient = "energy"
  )
  cv25 <- dplyr::filter(out, .data$area_code == 10L, .data$year == 2001L)
  testthat::expect_equal(cv25$sigma, sqrt(log(1 + 0.25^2)))
  testthat::expect_lt(cv25$sigma, 0.25)
})

testthat::test_that("protein scales the log-SD, not the CV", {
  # The 1.062 ratio was measured on log-SDs, so it must be applied there. Doing
  # it to the CV first and converting after would give a different number.
  energy <- whep::build_intake_dispersion(
    data = list(habitual_cv = .id_cv()),
    nutrient = "energy"
  )
  protein <- whep::build_intake_dispersion(
    data = list(habitual_cv = .id_cv()),
    nutrient = "protein"
  )
  testthat::expect_equal(protein$sigma, energy$sigma * 1.062)
  testthat::expect_false(
    isTRUE(all.equal(
      protein$sigma,
      sqrt(log(1 + (energy$cv * 1.062)^2))
    ))
  )
})

testthat::test_that("calibrated raises the dispersion and is not the default", {
  base <- whep::build_intake_dispersion(data = list(habitual_cv = .id_cv()))
  cal <- whep::build_intake_dispersion(
    data = list(habitual_cv = .id_cv()),
    estimand = "calibrated"
  )
  testthat::expect_equal(cal$sigma, base$sigma * 1.477)
  testthat::expect_equal(unique(base$method_dispersion), "protein_faostat")
  testthat::expect_equal(unique(cal$method_dispersion), "protein_calibrated")
})

testthat::test_that("years before the series are carried back and stamped", {
  out <- whep::build_intake_dispersion(
    data = list(habitual_cv = .id_cv()),
    years = 1999:2002
  )
  a10 <- dplyr::filter(out, .data$area_code == 10L) |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(a10$year, 1999:2002)
  # 1999 and 2000 take 2001's value, and say so.
  testthat::expect_equal(a10$cv, c(0.25, 0.25, 0.25, 0.24))
  testthat::expect_equal(
    a10$method_cv_year,
    c("hold_constant", "hold_constant", "faostat_observed", "faostat_observed")
  )
})

testthat::test_that("observed_only refuses to fill instead of filling", {
  out <- whep::build_intake_dispersion(
    data = list(habitual_cv = .id_cv()),
    years = 1999:2002,
    temporal = "observed_only"
  )
  testthat::expect_false(any(out$year < 2001L))
  testthat::expect_equal(unique(out$method_cv_year), "faostat_observed")
})

testthat::test_that("each area carries back its OWN earliest value", {
  # Area 20 starts at 0.17 and area 10 at 0.25; a global earliest value would
  # give both the same number.
  out <- whep::build_intake_dispersion(
    data = list(habitual_cv = .id_cv()),
    years = 2000L
  )
  testthat::expect_equal(
    dplyr::filter(out, .data$area_code == 10L)$cv,
    0.25
  )
  testthat::expect_equal(
    dplyr::filter(out, .data$area_code == 20L)$cv,
    0.17
  )
})

testthat::test_that("a missing input column aborts", {
  testthat::expect_error(
    whep::build_intake_dispersion(
      data = list(habitual_cv = dplyr::select(.id_cv(), -"cv"))
    ),
    "cv"
  )
})

testthat::test_that("unknown method values are rejected", {
  testthat::expect_error(
    whep::build_intake_dispersion(
      data = list(habitual_cv = .id_cv()),
      nutrient = "fat"
    ),
    "arg_match|must be one of|fat"
  )
  testthat::expect_error(
    whep::build_intake_dispersion(
      data = list(habitual_cv = .id_cv()),
      estimand = "nope"
    ),
    "arg_match|must be one of|nope"
  )
})

testthat::test_that("read_habitual_cv keeps only item 21058", {
  # The FAOSTAT food-security file carries dozens of indicators in one long
  # table. An unfiltered read would mix undernourishment prevalence into a
  # dispersion column without any error.
  raw <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Year, ~Value,
    2L,           21058L,       2010L, 0.25,
    2L,           21001L,       2010L, 18.6,
    4L,           21058L,       2010L, 0.31
  )
  out <- whep::read_habitual_cv(data = raw)
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_setequal(out$cv, c(0.25, 0.31))
  testthat::expect_false(any(out$cv > 1))
})

testthat::test_that("a manifest mismatch aborts and discards the file", {
  dir <- withr::local_tempdir()
  fetch <- function(url, path) writeLines("not the real zip", path)
  testthat::expect_error(
    whep:::.fs_download(dir, fetch = fetch),
    "manifest"
  )
  testthat::expect_false(file.exists(file.path(dir, whep:::.fs_file_name())))
})

testthat::test_that("read_habitual_cv emits native polity_code and drops aggregates", {
  raw <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Year, ~Value,
    2L,           21058L,       2010L, 0.25,
    4L,           21058L,       2010L, 0.31,
    351L,         21058L,       2010L, 0.22,
    5000L,        21058L,       2010L, 0.28
  )
  out <- whep::read_habitual_cv(data = raw)
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_setequal(
    out$polity_code,
    c("AFG-1919-2025", "DZA-1962-2025")
  )
  testthat::expect_equal(nrow(out), 2L)
})

testthat::test_that("build_intake_dispersion runs purely on polity_code with exact parity", {
  cv_pol <- tibble::tribble(
    ~year, ~polity_code,    ~cv,
    2001L, "AUS-1901-2025", 0.25,
    2002L, "AUS-1901-2025", 0.24,
    2001L, "BWA-1966-2025", 0.17
  )
  out_pol <- whep::build_intake_dispersion(
    data = list(habitual_cv = cv_pol),
    years = 1999:2002,
    nutrient = "protein",
    estimand = "calibrated"
  )
  out_area <- whep::build_intake_dispersion(
    data = list(habitual_cv = .id_cv()),
    years = 1999:2002,
    nutrient = "protein",
    estimand = "calibrated"
  )

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_equal(
    dplyr::arrange(out_pol, .data$polity_code, .data$year)$sigma,
    dplyr::arrange(out_area, .data$polity_code, .data$year)$sigma
  )
  testthat::expect_equal(
    dplyr::arrange(out_pol, .data$polity_code, .data$year)$cv,
    dplyr::arrange(out_area, .data$polity_code, .data$year)$cv
  )
  testthat::expect_equal(
    dplyr::arrange(out_pol, .data$polity_code, .data$year)$method_cv_year,
    dplyr::arrange(out_area, .data$polity_code, .data$year)$method_cv_year
  )
  testthat::expect_equal(
    dplyr::arrange(
      out_pol,
      .data$polity_code,
      .data$year
    )$reporting_polity_code,
    dplyr::arrange(
      out_area,
      .data$polity_code,
      .data$year
    )$reporting_polity_code
  )

  # Missing territorial key aborts cleanly at Boundary 1.
  testthat::expect_error(
    whep::build_intake_dispersion(
      data = list(habitual_cv = dplyr::select(cv_pol, -"polity_code"))
    ),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that("intake dispersion handles empty, NA, data.table, and restricted inputs", {
  empty_raw <- tibble::tibble(
    `Area Code` = integer(0L),
    `Item Code` = character(0L),
    Year = integer(0L),
    Value = numeric(0L)
  )
  out_empty_cv <- whep::read_habitual_cv(data = empty_raw)
  testthat::expect_identical(nrow(out_empty_cv), 0L)
  testthat::expect_null(attr(out_empty_cv, ".internal.selfref"))

  raw_na <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Year,       ~Value,
    2L,           "21058",      2010L,       0.25,
    NA_integer_,  "21058",      2010L,       0.25,
    2L,           "nonnum",     2010L,       0.25,
    2L,           NA_character_, 2010L,      0.25,
    2L,           "21058",      NA_integer_, 0.25
  )
  dt_raw <- data.table::as.data.table(raw_na)
  dt_raw_snap <- data.table::copy(dt_raw)
  out_raw <- whep::read_habitual_cv(data = dt_raw)
  testthat::expect_identical(dt_raw, dt_raw_snap)
  testthat::expect_identical(nrow(out_raw), 2L)
  testthat::expect_identical(out_raw$year, c(2010L, NA_integer_))
  testthat::expect_null(attr(out_raw, ".internal.selfref"))
  out_raw_2010 <- whep::read_habitual_cv(years = 2010L, data = dt_raw)
  testthat::expect_identical(nrow(out_raw_2010), 1L)

  restr_raw <- whep::whep_carry_access(
    raw_na,
    tibble::tibble(data_access = "restricted")
  )
  out_restr_cv <- whep::read_habitual_cv(data = restr_raw)
  testthat::expect_identical(whep::whep_data_access(out_restr_cv), "restricted")

  empty_pol <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    cv = numeric(0L)
  )
  out_empty_disp <- whep::build_intake_dispersion(
    data = list(habitual_cv = empty_pol),
    years = 1999:2002
  )
  testthat::expect_identical(nrow(out_empty_disp), 0L)

  dt_cv <- data.table::as.data.table(tibble::tribble(
    ~year, ~polity_code,    ~cv,
    2001L, "AUS-1901-2025", 0.25,
    2002L, "AUS-1901-2025", 0.24
  ))
  dt_cv_snap <- data.table::copy(dt_cv)
  out_dt_disp <- whep::build_intake_dispersion(
    data = list(habitual_cv = dt_cv),
    years = 1999:2002
  )
  testthat::expect_identical(dt_cv, dt_cv_snap)
  testthat::expect_null(attr(out_dt_disp, ".internal.selfref"))

  restr_cv <- whep::whep_carry_access(
    .id_cv(),
    tibble::tibble(data_access = "restricted")
  )
  out_restr_disp <- whep::build_intake_dispersion(
    data = list(habitual_cv = restr_cv),
    years = 1999:2002
  )
  testthat::expect_identical(
    whep::whep_data_access(out_restr_disp),
    "restricted"
  )
})

testthat::test_that("sigma bounds, monotonicity, factorization, and idempotency hold", {
  cv_grid <- tibble::tibble(
    year = 2001L:2006L,
    polity_code = "AUS-1901-2025",
    cv = c(0.01, 0.1, 0.25, 0.5, 1.0, 2.0)
  )

  e_fao <- whep::build_intake_dispersion(
    data = list(habitual_cv = cv_grid),
    nutrient = "energy",
    estimand = "faostat"
  )
  e_cal <- whep::build_intake_dispersion(
    data = list(habitual_cv = cv_grid),
    nutrient = "energy",
    estimand = "calibrated"
  )
  p_fao <- whep::build_intake_dispersion(
    data = list(habitual_cv = cv_grid),
    nutrient = "protein",
    estimand = "faostat"
  )
  p_cal <- whep::build_intake_dispersion(
    data = list(habitual_cv = cv_grid),
    nutrient = "protein",
    estimand = "calibrated"
  )

  # Exact lognormal formula and strict bounds for positive cv
  expected_e <- sqrt(log(1 + cv_grid$cv^2))
  testthat::expect_equal(e_fao$sigma, expected_e)
  testthat::expect_true(all(e_fao$sigma > 0 & e_fao$sigma < cv_grid$cv))
  testthat::expect_true(all(diff(e_fao$sigma) > 0))
  testthat::expect_true(all(diff(p_cal$sigma) > 0))

  # Exact multiplicative factorization across nutrient and estimand
  testthat::expect_equal(p_fao$sigma / e_fao$sigma, rep(1.062, nrow(cv_grid)))
  testthat::expect_equal(p_cal$sigma / e_cal$sigma, rep(1.062, nrow(cv_grid)))
  testthat::expect_equal(e_cal$sigma / e_fao$sigma, rep(1.477, nrow(cv_grid)))
  testthat::expect_equal(p_cal$sigma / p_fao$sigma, rep(1.477, nrow(cv_grid)))
  testthat::expect_equal(p_cal$sigma, e_fao$sigma * 1.062 * 1.477)

  # Method labels cover all four combinations
  testthat::expect_identical(unique(e_fao$method_dispersion), "energy_faostat")
  testthat::expect_identical(
    unique(e_cal$method_dispersion),
    "energy_calibrated"
  )
  testthat::expect_identical(unique(p_fao$method_dispersion), "protein_faostat")
  testthat::expect_identical(
    unique(p_cal$method_dispersion),
    "protein_calibrated"
  )

  # cv = 0 gives sigma = 0; NA/NaN/Inf propagate cleanly without crashing
  cv_special <- tibble::tribble(
    ~year, ~polity_code,    ~cv,
    2001L, "AUS-1901-2025", 0,
    2002L, "AUS-1901-2025", NA_real_,
    2003L, "AUS-1901-2025", NaN,
    2004L, "AUS-1901-2025", Inf
  )
  out_sp <- whep::build_intake_dispersion(
    data = list(habitual_cv = cv_special),
    nutrient = "energy"
  )
  testthat::expect_equal(out_sp$sigma[[1L]], 0)
  testthat::expect_true(is.na(out_sp$sigma[[2L]]))
  testthat::expect_true(is.nan(out_sp$sigma[[3L]]))
  testthat::expect_true(is.infinite(out_sp$sigma[[4L]]))

  # Row-order invariance and idempotency
  out_rev <- whep::build_intake_dispersion(
    data = list(habitual_cv = cv_grid[rev(seq_len(nrow(cv_grid))), ]),
    years = rev(1999L:2006L)
  )
  out_fwd <- whep::build_intake_dispersion(
    data = list(habitual_cv = cv_grid),
    years = 1999L:2006L
  )
  testthat::expect_identical(out_rev, out_fwd)
  testthat::expect_identical(
    whep::build_intake_dispersion(
      data = list(habitual_cv = cv_grid),
      years = 1999L:2006L
    ),
    out_fwd
  )
})

testthat::test_that("temporal extension handles gaps, post-series years, single rows, and subsetting", {
  # Staggered start years and internal gap (AUS missing 2002)
  staggered <- tibble::tribble(
    ~year, ~polity_code,    ~cv,
    2001L, "AUS-1901-2025", 0.25,
    2003L, "AUS-1901-2025", 0.23,
    2004L, "BWA-1966-2025", 0.19
  )

  held <- whep::build_intake_dispersion(
    data = list(habitual_cv = staggered),
    years = 1999L:2006L,
    temporal = "hold_constant"
  )
  obs <- whep::build_intake_dispersion(
    data = list(habitual_cv = staggered),
    years = 1999L:2006L,
    temporal = "observed_only"
  )

  # AUS fills 1999-2000 only; internal gap 2002 and post-series 2004-2006 stay absent
  aus <- dplyr::filter(held, .data$polity_code == "AUS-1901-2025")
  testthat::expect_identical(aus$year, c(1999L, 2000L, 2001L, 2003L))
  testthat::expect_equal(aus$cv, c(0.25, 0.25, 0.25, 0.23))
  testthat::expect_identical(
    aus$method_cv_year,
    c("hold_constant", "hold_constant", "faostat_observed", "faostat_observed")
  )

  # BWA carries 2004 back across 1999-2003, not forward to 2005-2006
  bwa <- dplyr::filter(held, .data$polity_code == "BWA-1966-2025")
  testthat::expect_identical(bwa$year, 1999L:2004L)
  testthat::expect_equal(bwa$cv, rep(0.19, 6L))
  testthat::expect_identical(
    bwa$method_cv_year,
    c(rep("hold_constant", 5L), "faostat_observed")
  )

  # observed_only matches the faostat_observed subset of hold_constant identically
  held_obs <- dplyr::filter(held, .data$method_cv_year == "faostat_observed") |>
    dplyr::arrange(.data$polity_code, .data$year)
  obs_ord <- dplyr::arrange(obs, .data$polity_code, .data$year)
  testthat::expect_identical(obs_ord, held_obs)

  # Post-series years only -> 0 rows; empty years -> 0 rows; NA in years ignored
  out_after <- whep::build_intake_dispersion(
    data = list(habitual_cv = staggered),
    years = 2005L:2006L
  )
  out_zero_yr <- whep::build_intake_dispersion(
    data = list(habitual_cv = staggered),
    years = integer(0L)
  )
  out_na_yr <- whep::build_intake_dispersion(
    data = list(habitual_cv = staggered[1L, ]),
    years = c(NA_integer_, 2000L, 2001L)
  )
  testthat::expect_identical(nrow(out_after), 0L)
  testthat::expect_identical(nrow(out_zero_yr), 0L)
  testthat::expect_identical(out_na_yr$year, c(2000L, 2001L))
  testthat::expect_identical(
    out_na_yr$method_cv_year,
    c("hold_constant", "faostat_observed")
  )

  # Validation abort paths for temporal and missing year column
  testthat::expect_error(
    whep::build_intake_dispersion(
      data = list(habitual_cv = staggered),
      temporal = "interpolate"
    ),
    "arg_match|must be one of|interpolate"
  )
  testthat::expect_error(
    whep::build_intake_dispersion(
      data = list(habitual_cv = dplyr::select(staggered, -"year"))
    ),
    "year"
  )

  # data.table immutability across all temporal modes
  dt_stag <- data.table::as.data.table(staggered)
  for (tmp_mode in c("null", "observed_only", "hold_constant")) {
    snap <- serialize(dt_stag, NULL)
    yrs <- if (tmp_mode == "null") NULL else 1999L:2005L
    t_arg <- if (tmp_mode == "null") "hold_constant" else tmp_mode
    out_dt <- whep::build_intake_dispersion(
      data = list(habitual_cv = dt_stag),
      years = yrs,
      temporal = t_arg
    )
    testthat::expect_identical(serialize(dt_stag, NULL), snap)
    testthat::expect_null(attr(out_dt, ".internal.selfref"))
    testthat::expect_s3_class(out_dt, "tbl_df")
  }
})

testthat::test_that("read_habitual_cv filters non-positive/non-finite values and validates schema", {
  raw_mixed <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Year, ~Value,
    2L,           "21058",      2010L, 0.25,
    4L,           " 21058",     2011L, 0.31,
    2L,           "21058",      2012L, 0,
    2L,           "21058",      2013L, -0.15,
    2L,           "21058",      2014L, NA_real_,
    2L,           "21058",      2015L, NaN,
    2L,           "21058",      2016L, Inf,
    2L,           "21058",      2017L, -Inf
  )
  out_mix <- whep::read_habitual_cv(data = raw_mixed)
  testthat::expect_identical(nrow(out_mix), 2L)
  testthat::expect_equal(sort(out_mix$cv), c(0.25, 0.31))

  # Double Item Code works without warnings
  raw_dbl <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Year, ~Value,
    2L,           21058,        2010L, 0.25
  )
  testthat::expect_no_warning(out_dbl <- whep::read_habitual_cv(data = raw_dbl))
  testthat::expect_identical(nrow(out_dbl), 1L)

  # Early-return zero-row paths preserve restricted provenance
  restr_none <- whep::whep_carry_access(
    tibble::tribble(
      ~`Area Code`, ~`Item Code`, ~Year, ~Value,
      2L,           21001L,       2010L, 18.6
    ),
    tibble::tibble(data_access = "restricted")
  )
  out_no_item <- whep::read_habitual_cv(data = restr_none)
  testthat::expect_identical(nrow(out_no_item), 0L)
  testthat::expect_identical(whep::whep_data_access(out_no_item), "restricted")

  restr_yr_miss <- whep::whep_carry_access(
    raw_dbl,
    tibble::tibble(data_access = "restricted")
  )
  out_no_yr <- whep::read_habitual_cv(years = 1990L, data = restr_yr_miss)
  testthat::expect_identical(nrow(out_no_yr), 0L)
  testthat::expect_identical(whep::whep_data_access(out_no_yr), "restricted")

  # Missing required columns abort cleanly
  for (col in c("Area Code", "Item Code", "Year", "Value")) {
    testthat::expect_error(
      whep::read_habitual_cv(
        data = dplyr::select(raw_dbl, -dplyr::all_of(col))
      ),
      col
    )
  }
})

testthat::test_that(".fs_read_file and default build_intake_dispersion work offline via mocks", {
  testthat::skip_if_not_installed("zip")

  # 1. Valid archive with extra lookup CSV picks only the Normalized CSV
  dir_ok <- withr::local_tempdir()
  stage_ok <- withr::local_tempdir()
  norm_csv <- file.path(
    stage_ok,
    "Food_Security_Data_E_All_Data_(Normalized).csv"
  )
  code_csv <- file.path(stage_ok, "AreaCodes.csv")
  writeLines(
    c(
      "Area Code,Item Code,Year,Value",
      "2,21058,2010,0.25",
      "2,21001,2010,12.1"
    ),
    norm_csv
  )
  writeLines(c("Area Code,Area", "2,Afghanistan"), code_csv)
  zip_ok <- file.path(dir_ok, whep:::.fs_file_name())
  withr::with_dir(
    stage_ok,
    zip::zip(zip_ok, files = c(basename(norm_csv), basename(code_csv)))
  )

  testthat::local_mocked_bindings(
    .fs_manifest_ok = function(path) file.exists(path),
    .package = "whep"
  )
  parsed_zip <- whep::read_habitual_cv(dir = dir_ok)
  testthat::expect_identical(nrow(parsed_zip), 1L)
  testthat::expect_identical(parsed_zip$polity_code, "AFG-1919-2025")
  testthat::expect_equal(parsed_zip$cv, 0.25)

  # 2. Missing manifest triggers download callback
  dl_env <- new.env(parent = emptyenv())
  dl_env$called <- FALSE
  dir_dl <- withr::local_tempdir()
  raw_dl <- whep:::.fs_read_file(
    dir = dir_dl,
    download = function(d) {
      dl_env$called <- TRUE
      zip_ok
    }
  )
  testthat::expect_true(dl_env$called)
  testthat::expect_identical(nrow(raw_dl), 2L)

  # 3. Archive with 0 or 2 Normalized CSVs aborts rather than guessing
  stage_bad0 <- withr::local_tempdir()
  f_other <- file.path(stage_bad0, "AreaCodes.csv")
  writeLines("a,b\n1,2", f_other)
  zip_bad0 <- file.path(withr::local_tempdir(), whep:::.fs_file_name())
  withr::with_dir(stage_bad0, zip::zip(zip_bad0, files = basename(f_other)))
  testthat::expect_error(
    whep:::.fs_read_file(dir = dirname(zip_bad0)),
    "Expected one normalized data file"
  )

  stage_bad2 <- withr::local_tempdir()
  f_n1 <- file.path(stage_bad2, "A_(Normalized).csv")
  f_n2 <- file.path(stage_bad2, "B_(Normalized).csv")
  writeLines("a,b\n1,2", f_n1)
  writeLines("a,b\n1,2", f_n2)
  zip_bad2 <- file.path(withr::local_tempdir(), whep:::.fs_file_name())
  withr::with_dir(
    stage_bad2,
    zip::zip(zip_bad2, files = c(basename(f_n1), basename(f_n2)))
  )
  testthat::expect_error(
    whep:::.fs_read_file(dir = dirname(zip_bad2)),
    "Expected one normalized data file"
  )

  # 4. Default data = list() path in build_intake_dispersion uses read_habitual_cv
  mock_cv <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~cv,
      2001L, "AUS-1901-2025", 0.25
    ),
    tibble::tibble(data_access = "restricted")
  )
  testthat::local_mocked_bindings(
    read_habitual_cv = function(...) mock_cv,
    .package = "whep"
  )
  out_mock <- whep::build_intake_dispersion(years = 2000L:2001L)
  testthat::expect_identical(nrow(out_mock), 2L)
  testthat::expect_identical(whep::whep_data_access(out_mock), "restricted")
})

testthat::test_that("intake dispersion guards duplicate/fractional years, negative cv, and character markers", {
  cv_pol <- tibble::tribble(
    ~year, ~polity_code,    ~cv,
    2001L, "AUS-1901-2025", 0.25,
    2002L, "AUS-1901-2025", 0.24
  )

  # Bug 7: duplicate years do not emit duplicate hold_constant rows
  out_dup_yr <- whep::build_intake_dispersion(
    data = list(habitual_cv = cv_pol),
    years = c(2000L, 2000L, 2001L, 2001L)
  )
  testthat::expect_identical(out_dup_yr$year, c(2000L, 2001L))
  testthat::expect_identical(
    out_dup_yr$method_cv_year,
    c("hold_constant", "faostat_observed")
  )

  # Bug 8: negative cv aborts instead of being squared into positive sigma
  cv_neg <- tibble::tribble(
    ~year, ~polity_code,    ~cv,
    2001L, "AUS-1901-2025", -0.25
  )
  testthat::expect_error(
    whep::build_intake_dispersion(data = list(habitual_cv = cv_neg)),
    class = "whep_intake_dispersion_invalid_cv"
  )
  cv_ninf <- tibble::tribble(
    ~year, ~polity_code,    ~cv,
    2001L, "AUS-1901-2025", -Inf
  )
  testthat::expect_error(
    whep::build_intake_dispersion(data = list(habitual_cv = cv_ninf)),
    class = "whep_intake_dispersion_invalid_cv"
  )

  # Bug 9: fractional, non-finite, out-of-range, or non-numeric years abort
  for (bad_yr in list(
    c(2000.5, 2001),
    c(Inf, 2001),
    c(-Inf, 2001),
    NaN,
    1e12,
    "2001"
  )) {
    testthat::expect_no_warning(testthat::expect_error(
      whep::build_intake_dispersion(
        data = list(habitual_cv = cv_pol),
        years = bad_yr
      ),
      class = "whep_intake_dispersion_invalid_years"
    ))
  }
  raw_one <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Year, ~Value,
    2L,           21058L,       2010L, 0.25
  )
  testthat::expect_error(
    whep::read_habitual_cv(years = c(2009.5, 2010), data = raw_one),
    class = "whep_intake_dispersion_invalid_years"
  )

  # Bug 10: FAOSTAT character markers like "<0.1" parse without coercion warning
  raw_char <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Year,       ~Value,
    2L,           "21058",      "2010",      "0.25",
    4L,           "21058",      "2010",      "<0.1",
    4L,           "21058",      "2010-2012", "0.30"
  )
  testthat::expect_no_warning(
    out_char <- whep::read_habitual_cv(data = raw_char)
  )
  testthat::expect_identical(nrow(out_char), 2L)
  testthat::expect_equal(out_char$cv, c(0.25, 0.30))
  testthat::expect_identical(out_char$year, c(2010L, NA_integer_))
})
