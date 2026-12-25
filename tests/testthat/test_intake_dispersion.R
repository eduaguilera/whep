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
