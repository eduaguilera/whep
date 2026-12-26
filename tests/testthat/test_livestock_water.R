.water_cohort_fixture <- function() {
  tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~cohort,
    ~production_system, ~animal_days, ~rate_id,
    2010L, "fixture-polity", 961L, "adult", "mixed", 100, "measured-adult",
    2010L, "fixture-polity", 961L, "calf", "mixed", 40, "measured-calf"
  ) |>
    dplyr::mutate(
      assessment_period = "synthetic annual interval",
      exposure_source = "synthetic fixture",
      exposure_basis = "assumed"
    )
}
.water_rates_fixture <- function() {
  tibble::tribble(
    ~rate_id, ~item_cbs_code, ~cohort, ~production_system,
    ~drinking_l_day, ~service_l_day, ~rate_source, ~rate_basis, ~quantity_basis,
    "measured-adult", 961L, "adult", "mixed", 30, 8, "synthetic fixture", "assumed", "withdrawal",
    "measured-calf", 961L, "calf", "mixed", 5, 1, "synthetic fixture", "assumed", "withdrawal"
  )
}

testthat::test_that("cohort exposure does not silently become adult head-years", {
  x <- .water_cohort_fixture()
  out <- whep::calculate_livestock_water(x, .water_rates_fixture())
  testthat::expect_equal(out$drinking_m3, c(3, 0.2))
  testthat::expect_equal(out$service_m3, c(0.8, 0.04))
  testthat::expect_identical(out$animal_days, x$animal_days)
  testthat::expect_identical(out$cohort, x$cohort)
  testthat::expect_true(all(is.na(out$consumption_m3)))
  testthat::expect_identical(out$rate_source, rep("synthetic fixture", 2))
})

.dairy_water_fixture <- function() {
  # Cardot et al. 2008, Tables 1 and 4, rounded study means; not raw cow data.
  tibble::tibble(
    animal_days = 1837,
    item_cbs_code = 960L,
    cohort = "lactating",
    production_system = "free_stall_tmr",
    dry_matter_intake_kg_day = 20.6,
    milk_kg_day = 26.5,
    diet_dry_matter_percent = 48.1,
    minimum_temperature_c = 0.1,
    rainfall_mm_day = 1.3
  )
}

testthat::test_that("actual published cow-day exposure has explicit alternatives", {
  x <- .dairy_water_fixture()
  table5 <- whep::estimate_dairy_drinking(x)
  abstract <- whep::estimate_dairy_drinking(x, "cardot_abstract")
  legacy <- whep::estimate_dairy_drinking(x, "legacy_adult")
  testthat::expect_equal(table5$drinking_l_day, 83.796)
  testthat::expect_equal(abstract$drinking_l_day, 83.589)
  testthat::expect_equal(legacy$drinking_l_day, 55)
  testthat::expect_equal(table5$drinking_m3, 83.796 * 1837 / 1000)
  testthat::expect_equal(table5$drinking_l_day - abstract$drinking_l_day, 0.207)
  testthat::expect_identical(table5$quantity_basis, "free_drinking_intake")
  testthat::expect_identical(legacy$quantity_basis, "requirement")
  testthat::expect_false(table5$water_extrapolated)
})

testthat::test_that("splitting exposure conserves extensive water", {
  x <- .dairy_water_fixture()
  split <- dplyr::bind_rows(x, x) |>
    dplyr::mutate(animal_days = .data$animal_days / 2)
  testthat::expect_equal(
    sum(whep::estimate_dairy_drinking(split)$drinking_m3),
    whep::estimate_dairy_drinking(x)$drinking_m3
  )
  rates <- .water_rates_fixture()
  exposure <- .water_cohort_fixture()
  split <- dplyr::bind_rows(exposure, exposure) |>
    dplyr::mutate(animal_days = .data$animal_days / 2)
  testthat::expect_equal(
    sum(whep::calculate_livestock_water(split, rates)$direct_water_m3),
    sum(whep::calculate_livestock_water(exposure, rates)$direct_water_m3)
  )
})

testthat::test_that("coverage and invalid source rows cannot cancel or vanish", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates[1, ]),
    class = "whep_livestock_water_coverage"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, dplyr::bind_rows(rates, rates)),
    class = "whep_livestock_water_input"
  )
  rates$cohort[1] <- "calf"
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates),
    class = "whep_livestock_water_coverage"
  )
  rates <- .water_rates_fixture()
  rates$drinking_l_day[1] <- -1
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates),
    class = "whep_livestock_water_input"
  )
  x$animal_days[1] <- NA_real_
  testthat::expect_error(
    whep::calculate_livestock_water(x, .water_rates_fixture()),
    class = "whep_livestock_water_input"
  )
})

testthat::test_that("consumption requires explicit fractions and withdrawal basis", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "Wisser 2024 assumption, scenario fixture only",
    consumption_basis = "assumed"
  )
  out <- whep::calculate_livestock_water(x, rates, fractions)
  testthat::expect_equal(out$consumption_m3, c(2.44, 0.162))
  testthat::expect_true(all(out$consumption_m3 <= out$direct_water_m3))
  testthat::expect_identical(out$consumption_basis, rep("assumed", 2))
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates, fractions[1, ]),
    class = "whep_livestock_water_consumption"
  )
  fractions$service_fraction[1] <- 1.1
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates, fractions),
    class = "whep_livestock_water_consumption"
  )
  fractions$service_fraction[1] <- 0.05
  rates$quantity_basis <- "requirement"
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates, fractions),
    class = "whep_livestock_water_consumption"
  )
})

testthat::test_that("source scope and extrapolation are explicit", {
  x <- .dairy_water_fixture()
  x$cohort <- "calf"
  testthat::expect_error(
    whep::estimate_dairy_drinking(x),
    class = "whep_livestock_water_scope"
  )
  x <- .dairy_water_fixture()
  x$minimum_temperature_c <- 20
  testthat::expect_error(
    whep::estimate_dairy_drinking(x),
    class = "whep_livestock_water_extrapolation"
  )
  testthat::expect_warning(
    out <- whep::estimate_dairy_drinking(x, extrapolation = "allow"),
    class = "whep_livestock_water_extrapolation"
  )
  testthat::expect_true(out$water_extrapolated)
  testthat::expect_error(whep::estimate_dairy_drinking(x, method = "unknown"))
  x$animal_days <- Inf
  testthat::expect_error(
    whep::estimate_dairy_drinking(x, "legacy_adult"),
    class = "whep_livestock_water_input"
  )
})

testthat::test_that("empty, zero and provenance inputs preserve their meaning", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  testthat::expect_equal(
    nrow(whep::calculate_livestock_water(x[0, ], rates)),
    0
  )
  x$animal_days <- 0
  testthat::expect_equal(
    whep::calculate_livestock_water(x, rates)$direct_water_m3,
    c(0, 0)
  )
  x$exposure_source <- " "
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates),
    class = "whep_livestock_water_input"
  )
  x <- .water_cohort_fixture()
  x$rate_source <- "conflicts with rate table"
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates),
    class = "whep_livestock_water_input"
  )
  x <- .dairy_water_fixture()
  x$rainfall_mm_day <- -1
  testthat::expect_error(
    whep::estimate_dairy_drinking(x, extrapolation = "allow"),
    class = "whep_livestock_water_input"
  )
})

.water_intake_case <- function() {
  .dairy_water_fixture() |>
    dplyr::mutate(
      rate_id = "study_means",
      assessment_period = "2003–2005 winter trials",
      exposure_source = "Cardot 2008 Tables 1 and 3",
      exposure_basis = "observed cow-days"
    )
}
.water_intake_rates <- function(x) {
  whep::estimate_dairy_drinking(x) |>
    dplyr::transmute(
      rate_id,
      item_cbs_code,
      cohort,
      production_system,
      drinking_l_day,
      service_l_day = NA_real_,
      rate_source = "Cardot 2008 Table 5",
      rate_basis = "modelled",
      quantity_basis
    )
}

testthat::test_that("empirical intake composes without invented annual attribution", {
  x <- .water_intake_case()
  rates <- .water_intake_rates(x)
  out <- whep::calculate_livestock_water(x, rates)
  testthat::expect_identical(out$quantity_basis, "free_drinking_intake")
  testthat::expect_identical(out$assessment_period, x$assessment_period)
  testthat::expect_identical(out$animal_days, x$animal_days)
  testthat::expect_false(any(
    c("year", "reporting_polity_code") %in% names(out)
  ))
  testthat::expect_equal(out$drinking_m3, 153.933252)
  testthat::expect_true(is.na(out$service_m3))
  testthat::expect_true(is.na(out$direct_water_m3))
  testthat::expect_true(is.na(out$consumption_m3))
  testthat::expect_identical(out$coverage_direct_water, "service_unknown")
})

testthat::test_that("optional unresolved identities stay unresolved", {
  x <- .water_intake_case() |>
    dplyr::mutate(year = NA_integer_, reporting_polity_code = NA_character_)
  out <- whep::calculate_livestock_water(x, .water_intake_rates(x))
  testthat::expect_identical(out$year, x$year)
  testthat::expect_identical(out$reporting_polity_code, x$reporting_polity_code)
})

testthat::test_that("intake cannot be combined with a service or consumption basis", {
  x <- .water_intake_case()
  rates <- .water_intake_rates(x)
  rates$service_l_day <- 0
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates),
    class = "whep_livestock_water_input"
  )
  rates$service_l_day <- NA_real_
  fractions <- tibble::tibble(
    rate_id = "study_means",
    drinking_fraction = 0.8,
    service_fraction = 0.05,
    consumption_source = "assumed fixture",
    consumption_basis = "assumed"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates, fractions),
    class = "whep_livestock_water_consumption"
  )
  rates$quantity_basis <- "withdrawal"
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates),
    class = "whep_livestock_water_input"
  )
})

testthat::test_that("empirical rates retain their own source and modelling basis", {
  out <- whep::estimate_dairy_drinking(.water_intake_case())
  testthat::expect_match(
    out$drinking_rate_source,
    "10.3168/jds.2007-0204",
    fixed = TRUE
  )
  testthat::expect_identical(out$drinking_rate_basis, "modelled")
  legacy <- whep::estimate_dairy_drinking(.water_intake_case(), "legacy_adult")
  testthat::expect_identical(legacy$drinking_rate_basis, "assumed")
})

testthat::test_that("accounting refuses to erase supplied output quantities", {
  outputs <- c(
    "drinking_m3",
    "service_m3",
    "direct_water_m3",
    "consumption_m3",
    "coverage_direct_water"
  )
  purrr::walk(outputs, function(column) {
    x <- .water_cohort_fixture()
    x[[column]] <- 777
    testthat::expect_error(
      whep::calculate_livestock_water(x, .water_rates_fixture()),
      class = "whep_livestock_water_input"
    )
    rates <- .water_rates_fixture()
    rates[[column]] <- 999
    testthat::expect_error(
      whep::calculate_livestock_water(.water_cohort_fixture(), rates),
      class = "whep_livestock_water_input"
    )
  })
})

testthat::test_that("estimation refuses to erase supplied rates or their basis", {
  outputs <- c(
    "drinking_l_day",
    "drinking_m3",
    "water_extrapolated",
    "method_drinking_water",
    "drinking_rate_source",
    "drinking_rate_basis",
    "quantity_basis"
  )
  purrr::walk(outputs, function(column) {
    x <- .dairy_water_fixture()
    x[[column]] <- 777
    testthat::expect_error(
      whep::estimate_dairy_drinking(x),
      class = "whep_livestock_water_input"
    )
    testthat::expect_error(
      whep::estimate_dairy_drinking(x, "legacy_adult"),
      class = "whep_livestock_water_input"
    )
  })
})

testthat::test_that("consumption joins reject conflicting quantities and context", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = 0.8,
    service_fraction = 0.05,
    consumption_source = "Assumed fixture",
    consumption_basis = "assumed"
  )
  purrr::walk(
    c(
      "consumption_m3",
      "drinking_m3",
      "year",
      "animal_days",
      "quantity_basis",
      "coverage_direct_water"
    ),
    function(column) {
      conflicting <- fractions
      conflicting[[column]] <- 999
      testthat::expect_error(
        whep::calculate_livestock_water(x, rates, conflicting),
        class = "whep_livestock_water_input"
      )
    }
  )
  x$consumption_source <- "Existing source must not be replaced"
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates, fractions),
    class = "whep_livestock_water_input"
  )
})

testthat::test_that("livestock water preserves dt immutability, access, factors, and empty inputs", {
  x_dt <- data.table::as.data.table(.water_cohort_fixture())
  r_dt <- data.table::as.data.table(.water_rates_fixture())
  r_dt[, item_cbs_code := as.numeric(item_cbs_code)]
  c_dt <- data.table::data.table(
    rate_id = r_dt$rate_id,
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )
  x_snap <- data.table::copy(x_dt)
  r_snap <- data.table::copy(r_dt)
  c_snap <- data.table::copy(c_dt)

  out_dt <- whep::calculate_livestock_water(x_dt, r_dt, c_dt)
  testthat::expect_identical(x_dt, x_snap)
  testthat::expect_identical(r_dt, r_snap)
  testthat::expect_identical(c_dt, c_snap)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_equal(out_dt$consumption_m3, c(2.44, 0.162))

  # Empty exposure with consumption returns typed 0-row tibble
  empty_c <- whep::calculate_livestock_water(x_dt[0L], r_dt, c_dt)
  testthat::expect_identical(nrow(empty_c), 0L)
  testthat::expect_true("consumption_m3" %in% names(empty_c))
  testthat::expect_null(attr(empty_c, ".internal.selfref"))

  # Factor provenance checks observed levels only
  x_fac <- .water_cohort_fixture()
  x_fac$exposure_source <- factor(
    x_fac$exposure_source,
    levels = c("synthetic fixture", "   ")
  )
  testthat::expect_no_error(
    whep::calculate_livestock_water(x_fac, .water_rates_fixture())
  )
  x_fac$exposure_source[[1L]] <- "   "
  testthat::expect_error(
    whep::calculate_livestock_water(x_fac, .water_rates_fixture()),
    class = "whep_livestock_water_input"
  )

  # Restricted provenance propagates through calculate_livestock_water and estimate_dairy_drinking
  x_res <- .water_cohort_fixture() |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  out_res <- whep::calculate_livestock_water(x_res, .water_rates_fixture())
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
  testthat::expect_s3_class(out_res, "whep_restricted_tbl")

  d_dt <- data.table::as.data.table(.dairy_water_fixture())
  d_snap <- data.table::copy(d_dt)
  d_out <- whep::estimate_dairy_drinking(d_dt)
  testthat::expect_identical(d_dt, d_snap)
  testthat::expect_null(attr(d_out, ".internal.selfref"))
  testthat::expect_identical(nrow(whep::estimate_dairy_drinking(d_dt[0L])), 0L)
  testthat::expect_identical(
    nrow(whep::estimate_dairy_drinking(d_dt[0L], method = "legacy_adult")),
    0L
  )

  d_res <- .dairy_water_fixture() |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  testthat::expect_identical(
    whep::whep_data_access(whep::estimate_dairy_drinking(d_res)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep::estimate_dairy_drinking(
      d_res,
      "legacy_adult"
    )),
    "restricted"
  )
})

# -- Red-before-fix mechanical bug regression tests ---------------------------

testthat::test_that("integer animal_days and rates do not overflow 32-bit multiplication", {
  x <- .water_cohort_fixture() |>
    dplyr::mutate(animal_days = c(100000000L, 200000000L))
  rates <- .water_rates_fixture() |>
    dplyr::mutate(
      drinking_l_day = c(30L, 15L),
      service_l_day = c(25L, 12L)
    )
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0.8, 0.5),
    service_fraction = c(0.1, 0.25),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )
  testthat::expect_no_warning(
    out <- whep::calculate_livestock_water(x, rates, fractions)
  )
  testthat::expect_equal(out$drinking_m3, c(3000000, 3000000))
  testthat::expect_equal(out$service_m3, c(2500000, 2400000))
  testthat::expect_equal(out$direct_water_m3, c(5500000, 5400000))
  testthat::expect_equal(out$consumption_m3, c(2650000, 2100000))
  testthat::expect_true(all(is.finite(out$direct_water_m3)))
})

testthat::test_that("floating-point overflow aborts instead of leaking Inf or NaN", {
  x <- .water_cohort_fixture()
  x$animal_days[[1L]] <- 1e308
  rates <- .water_rates_fixture()
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates, fractions),
    class = "whep_livestock_water_input"
  )

  # Direct water sum overflow when individual components are finite
  x_sum <- .water_cohort_fixture()[1L, ]
  x_sum$animal_days <- 1e306
  r_sum <- .water_rates_fixture()[1L, ]
  r_sum$drinking_l_day <- 1000
  r_sum$service_l_day <- 1000
  testthat::expect_error(
    whep::calculate_livestock_water(x_sum, r_sum),
    class = "whep_livestock_water_input"
  )

  # Overflow in .livestock_water_consumption() directly
  out_huge <- whep::calculate_livestock_water(
    .water_cohort_fixture()[1L, ],
    rates
  )
  out_huge$drinking_m3 <- 1e308
  out_huge$service_m3 <- 1e308
  f_one <- tibble::tibble(
    rate_id = rates$rate_id[[1L]],
    drinking_fraction = 1,
    service_fraction = 1,
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )
  testthat::expect_error(
    whep:::.livestock_water_consumption(out_huge, f_one),
    class = "whep_livestock_water_input"
  )

  # Overflow in estimate_dairy_drinking()
  d <- .dairy_water_fixture()
  d$animal_days <- 1e308
  testthat::expect_error(
    whep::estimate_dairy_drinking(d, method = "legacy_adult"),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::estimate_dairy_drinking(d, method = "cardot_table5"),
    class = "whep_livestock_water_input"
  )
})

testthat::test_that("factor keys with different level sets align without Ops.factor crashes", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  x$cohort <- factor(x$cohort, levels = c("adult", "calf"))
  rates$cohort <- factor(rates$cohort, levels = c("calf", "adult", "heifer"))
  x$production_system <- factor(
    x$production_system,
    levels = c("mixed", "grazing")
  )
  rates$production_system <- factor(
    rates$production_system,
    levels = c("industrial", "mixed")
  )
  x$rate_id <- factor(x$rate_id, levels = c("measured-adult", "measured-calf"))
  rates$rate_id <- factor(
    rates$rate_id,
    levels = c("measured-calf", "measured-adult", "unused-rate")
  )
  fractions <- tibble::tibble(
    rate_id = factor(
      c("measured-adult", "measured-calf"),
      levels = c("measured-adult", "measured-calf", "extra-cons")
    ),
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )

  out <- whep::calculate_livestock_water(x, rates, fractions)
  testthat::expect_equal(out$direct_water_m3, c(3.8, 0.24))
  testthat::expect_equal(out$consumption_m3, c(2.44, 0.162))
  testthat::expect_true("heifer" %in% levels(out$cohort))
  testthat::expect_true("industrial" %in% levels(out$production_system))
  testthat::expect_true(all(
    c("unused-rate", "extra-cons") %in% levels(out$rate_id)
  ))

  # Zero-row exposure with factor keys having different level sets
  out0 <- whep::calculate_livestock_water(x[0L, ], rates, fractions)
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_true("heifer" %in% levels(out0$cohort))

  # Incompatible key types abort with whep_livestock_water_input (not raw vctrs)
  x_bad <- .water_cohort_fixture()
  x_bad$item_cbs_code <- as.character(x_bad$item_cbs_code)
  testthat::expect_error(
    whep::calculate_livestock_water(x_bad, .water_rates_fixture()),
    class = "whep_livestock_water_input"
  )
  c_bad <- tibble::tibble(
    rate_id = c(1L, 2L),
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(
      .water_cohort_fixture(),
      .water_rates_fixture(),
      c_bad
    ),
    class = "whep_livestock_water_input"
  )
})

testthat::test_that("grouped, rowwise, and attributed inputs never leak stray attributes", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )
  ref <- whep::calculate_livestock_water(x, rates)
  ref_c <- whep::calculate_livestock_water(x, rates, fractions)

  out_grp <- whep::calculate_livestock_water(
    dplyr::group_by(x, .data$cohort),
    rates
  )
  out_rw <- whep::calculate_livestock_water(dplyr::rowwise(x), rates)
  out_grp_c <- whep::calculate_livestock_water(
    dplyr::group_by(x, .data$cohort),
    rates,
    fractions
  )
  out_grp0 <- whep::calculate_livestock_water(
    dplyr::group_by(x[0L, ], .data$cohort),
    rates
  )

  testthat::expect_null(attr(out_grp, "groups"))
  testthat::expect_null(attr(out_rw, "groups"))
  testthat::expect_null(attr(out_grp_c, "groups"))
  testthat::expect_null(attr(out_grp0, "groups"))
  testthat::expect_identical(out_grp, ref)
  testthat::expect_identical(out_rw, ref)
  testthat::expect_identical(out_grp_c, ref_c)

  # Keyed and indexed data.table with custom attribute
  x_dt <- data.table::as.data.table(x)
  data.table::setkey(x_dt, rate_id)
  data.table::setindex(x_dt, cohort)
  data.table::setattr(x_dt, "custom_tag", "drop_me")
  out_dt <- whep::calculate_livestock_water(x_dt, rates)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_null(attr(out_dt, "sorted"))
  testthat::expect_null(attr(out_dt, "index"))
  testthat::expect_null(attr(out_dt, "custom_tag"))

  # Grouped restricted tibble preserves restricted class without leaking groups
  x_rg <- x |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access() |>
    dplyr::group_by(.data$cohort)
  out_rg <- whep::calculate_livestock_water(x_rg, rates)
  testthat::expect_s3_class(out_rg, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_rg), "restricted")
  testthat::expect_null(attr(out_rg, "groups"))

  # estimate_dairy_drinking() on grouped_df and rowwise_df
  d <- .dairy_water_fixture()
  d_ref <- whep::estimate_dairy_drinking(d)
  d_grp <- whep::estimate_dairy_drinking(dplyr::group_by(d, .data$cohort))
  d_rw <- whep::estimate_dairy_drinking(dplyr::rowwise(d))
  d_grp0 <- whep::estimate_dairy_drinking(dplyr::group_by(
    d[0L, ],
    .data$cohort
  ))
  testthat::expect_null(attr(d_grp, "groups"))
  testthat::expect_null(attr(d_rw, "groups"))
  testthat::expect_null(attr(d_grp0, "groups"))
  testthat::expect_identical(d_grp, d_ref)
  testthat::expect_identical(d_rw, d_ref)
})

testthat::test_that("non-data.frame inputs abort cleanly with whep_livestock_water_input", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )
  rates_short <- as.list(rates)
  rates_short$drinking_l_day <- 30

  testthat::expect_error(
    whep::calculate_livestock_water(as.list(x), rates),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, as.list(rates)),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates_short),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates, as.list(fractions)),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates, consumption = 1),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::estimate_dairy_drinking(as.list(.dairy_water_fixture())),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::estimate_dairy_drinking(NULL),
    class = "whep_livestock_water_input"
  )
})

testthat::test_that("duplicate, empty, and NA column names are rejected", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )

  x_dup <- tibble::as_tibble(
    c(as.list(x), list(animal_days = c(-500, -10))),
    .name_repair = "minimal"
  )
  r_dup <- tibble::as_tibble(
    c(as.list(rates), list(drinking_l_day = c(-99, -1))),
    .name_repair = "minimal"
  )
  c_dup <- tibble::as_tibble(
    c(as.list(fractions), list(drinking_fraction = c(5, 5))),
    .name_repair = "minimal"
  )
  d_dup <- tibble::as_tibble(
    c(as.list(.dairy_water_fixture()), list(extra = 1, extra = 2)),
    .name_repair = "minimal"
  )
  x_empty_nm <- as.data.frame(x)
  x_empty_nm$z <- c(1, 2)
  names(x_empty_nm)[[ncol(x_empty_nm)]] <- ""
  x_na_nm <- as.data.frame(x)
  x_na_nm$z <- c(1, 2)
  names(x_na_nm)[[ncol(x_na_nm)]] <- NA_character_

  testthat::expect_error(
    whep::calculate_livestock_water(x_dup, rates),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, r_dup),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x, rates, c_dup),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_dup),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x_empty_nm, rates),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(x_na_nm, rates),
    class = "whep_livestock_water_input"
  )
})

testthat::test_that("nested data.frame and matrix extra columns slice rows cleanly", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  rates$meta <- tibble::tibble(a = c(10L, 20L), b = c(30L, 40L))
  rates$mat <- matrix(c(1L, 2L, 3L, 4L), nrow = 2L, ncol = 2L)
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )
  fractions$c_meta <- tibble::tibble(k = c("x", "y"), v = c(1, 2))
  fractions$c_mat <- matrix(c(10, 20, 30, 40), nrow = 2L, ncol = 2L)

  out1 <- whep::calculate_livestock_water(x[1L, ], rates, fractions)
  testthat::expect_identical(nrow(out1), 1L)
  testthat::expect_identical(out1$meta, tibble::tibble(a = 10L, b = 30L))
  testthat::expect_identical(out1$mat, matrix(c(1L, 3L), nrow = 1L, ncol = 2L))
  testthat::expect_identical(out1$c_meta, tibble::tibble(k = "x", v = 1))
  testthat::expect_identical(
    out1$c_mat,
    matrix(c(10, 30), nrow = 1L, ncol = 2L)
  )

  out3 <- whep::calculate_livestock_water(x[c(2L, 1L, 2L), ], rates, fractions)
  testthat::expect_identical(nrow(out3), 3L)
  testthat::expect_identical(nrow(out3$meta), 3L)
  testthat::expect_identical(out3$meta$a, c(20L, 10L, 20L))
  testthat::expect_identical(dim(out3$mat), c(3L, 2L))
  testthat::expect_identical(out3$c_meta$k, c("y", "x", "y"))
  testthat::expect_identical(dim(out3$c_mat), c(3L, 2L))

  out0 <- whep::calculate_livestock_water(x[0L, ], rates, fractions)
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_identical(nrow(out0$meta), 0L)
  testthat::expect_identical(dim(out0$mat), c(0L, 2L))
})

testthat::test_that("observed NA factor levels, Unicode blanks, list/matrix cols, and Inf keys abort", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()

  # Factor with observed NA level (exclude = NULL)
  x_fna <- x
  x_fna$exposure_source <- factor(c("synthetic fixture", NA), exclude = NULL)
  testthat::expect_error(
    whep::calculate_livestock_water(x_fna, rates),
    class = "whep_livestock_water_input"
  )

  # Factor with unused NA level stays allowed (matches unused blank level policy)
  x_fna_unused <- x
  x_fna_unused$exposure_source <- factor(
    c("synthetic fixture", "synthetic fixture"),
    levels = c("synthetic fixture", NA),
    exclude = NULL
  )
  testthat::expect_no_error(
    whep::calculate_livestock_water(x_fna_unused, rates)
  )

  # Unicode-only whitespace in character and factor provenance
  x_nbsp <- x
  x_nbsp$exposure_source <- c("synthetic fixture", "\u00a0")
  testthat::expect_error(
    whep::calculate_livestock_water(x_nbsp, rates),
    class = "whep_livestock_water_input"
  )
  x_fnbsp <- x
  x_fnbsp$exposure_source <- factor(c("synthetic fixture", "\u2003"))
  testthat::expect_error(
    whep::calculate_livestock_water(x_fnbsp, rates),
    class = "whep_livestock_water_input"
  )

  # List-columns in required provenance or key columns
  x_list <- x
  x_list$exposure_source <- list(NULL, NULL)
  testthat::expect_error(
    whep::calculate_livestock_water(x_list, rates),
    class = "whep_livestock_water_input"
  )
  x_lkey <- x
  r_lkey <- rates
  x_lkey$cohort <- as.list(x$cohort)
  r_lkey$cohort <- as.list(rates$cohort)
  testthat::expect_error(
    whep::calculate_livestock_water(x_lkey, r_lkey),
    class = "whep_livestock_water_input"
  )

  # Matrix-columns in numeric fields (including allow_na service_l_day)
  x_mat <- x
  x_mat$animal_days <- matrix(c(100, 40, 200, 80), nrow = 2L, ncol = 2L)
  testthat::expect_error(
    whep::calculate_livestock_water(x_mat, rates),
    class = "whep_livestock_water_input"
  )
  r_smat <- rates
  r_smat$quantity_basis <- "free_drinking_intake"
  r_smat$service_l_day <- matrix(NA_real_, nrow = 2L, ncol = 1L)
  testthat::expect_error(
    whep::calculate_livestock_water(x, r_smat),
    class = "whep_livestock_water_input"
  )
  d_mat <- .dairy_water_fixture()
  d_mat$dry_matter_intake_kg_day <- matrix(20.6, nrow = 1L, ncol = 1L)
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_mat),
    class = "whep_livestock_water_input"
  )

  # Non-finite numeric keys (Inf / -Inf)
  x_inf <- x
  r_inf <- rates
  x_inf$item_cbs_code <- c(Inf, Inf)
  r_inf$item_cbs_code <- c(Inf, Inf)
  testthat::expect_error(
    whep::calculate_livestock_water(x_inf, r_inf),
    class = "whep_livestock_water_input"
  )

  # Observed NA factor level in estimate_dairy_drinking()
  d_fna <- .dairy_water_fixture()
  d_fna$production_system <- factor(NA, exclude = NULL)
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_fna, method = "legacy_adult"),
    class = "whep_livestock_water_input"
  )
})

testthat::test_that("wrong-typed scope and basis columns abort cleanly on non-empty and 0-row inputs", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()

  # Date quantity_basis previously crashed in charToDate
  r_date <- rates
  r_date$quantity_basis <- as.Date(c("2020-01-01", "2020-01-02"))
  testthat::expect_error(
    whep::calculate_livestock_water(x, r_date),
    class = "whep_livestock_water_input"
  )

  # 0-row rates with wrong-typed basis columns
  r0_bad <- rates[0L, ]
  r0_bad$rate_basis <- integer(0L)
  r0_bad$quantity_basis <- logical(0L)
  testthat::expect_error(
    whep::calculate_livestock_water(x[0L, ], r0_bad),
    class = "whep_livestock_water_input"
  )

  # Date cohort / production_system in estimate_dairy_drinking()
  d_dc <- .dairy_water_fixture()
  d_dc$cohort <- as.Date("2020-01-01")
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_dc),
    class = "whep_livestock_water_scope"
  )
  d_dp <- .dairy_water_fixture()
  d_dp$production_system <- as.Date("2020-01-01")
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_dp),
    class = "whep_livestock_water_scope"
  )

  # Character / factor item_cbs_code rejected in estimate_dairy_drinking()
  d_chr <- .dairy_water_fixture()
  d_chr$item_cbs_code <- "960"
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_chr),
    class = "whep_livestock_water_scope"
  )
  d_fac <- .dairy_water_fixture()
  d_fac$item_cbs_code <- factor("960")
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_fac),
    class = "whep_livestock_water_scope"
  )

  # 0-row estimate_dairy_drinking() with wrong-typed scope columns
  d0_bad <- .dairy_water_fixture()[0L, ]
  d0_bad$item_cbs_code <- character(0L)
  testthat::expect_error(
    whep::estimate_dairy_drinking(d0_bad),
    class = "whep_livestock_water_scope"
  )
  d0_bad2 <- .dairy_water_fixture()[0L, ]
  d0_bad2$cohort <- integer(0L)
  testthat::expect_error(
    whep::estimate_dairy_drinking(d0_bad2),
    class = "whep_livestock_water_scope"
  )
  d0_bad3 <- .dairy_water_fixture()[0L, ]
  d0_bad3$production_system <- logical(0L)
  testthat::expect_error(
    whep::estimate_dairy_drinking(d0_bad3),
    class = "whep_livestock_water_scope"
  )
})

testthat::test_that("negative Cardot prediction aborts cleanly without spurious warning", {
  d_neg <- .dairy_water_fixture()
  d_neg$dry_matter_intake_kg_day <- 0
  d_neg$milk_kg_day <- 0
  d_neg$diet_dry_matter_percent <- 0
  d_neg$minimum_temperature_c <- 0
  d_neg$rainfall_mm_day <- 0

  testthat::expect_no_warning(
    testthat::expect_error(
      whep::estimate_dairy_drinking(d_neg, extrapolation = "allow"),
      class = "whep_livestock_water_input"
    )
  )
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_neg, extrapolation = "abort"),
    class = "whep_livestock_water_extrapolation"
  )
})

# -- Comprehensive offline invariants and edge-case tests ---------------------

testthat::test_that("water balance, scaling, permutation, and consumption bounds hold", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0.8, 0.25),
    service_fraction = c(0.05, 0.9),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )

  out <- whep::calculate_livestock_water(x, rates, fractions)
  testthat::expect_equal(
    out$drinking_m3,
    x$animal_days * rates$drinking_l_day / 1000
  )
  testthat::expect_equal(
    out$service_m3,
    x$animal_days * rates$service_l_day / 1000
  )
  testthat::expect_equal(out$direct_water_m3, out$drinking_m3 + out$service_m3)
  testthat::expect_true(all(out$drinking_m3 >= 0 & out$service_m3 >= 0))
  testthat::expect_true(all(
    out$consumption_m3 >= 0 & out$consumption_m3 <= out$direct_water_m3
  ))
  testthat::expect_identical(out$coverage_direct_water, rep("complete", 2L))

  # Boundary fractions: 0 -> 0 consumption; 1 -> full direct_water_m3
  f0 <- dplyr::mutate(fractions, drinking_fraction = 0, service_fraction = 0)
  f1 <- dplyr::mutate(fractions, drinking_fraction = 1, service_fraction = 1)
  out_f0 <- whep::calculate_livestock_water(x, rates, f0)
  out_f1 <- whep::calculate_livestock_water(x, rates, f1)
  testthat::expect_equal(out_f0$consumption_m3, c(0, 0))
  testthat::expect_equal(out_f1$consumption_m3, out_f1$direct_water_m3)

  # Positive homogeneity (scaling exposure by k scales extensive outputs by k)
  k <- 3.5
  out_k <- whep::calculate_livestock_water(
    dplyr::mutate(x, animal_days = .data$animal_days * k),
    rates,
    fractions
  )
  testthat::expect_equal(out_k$drinking_m3, out$drinking_m3 * k)
  testthat::expect_equal(out_k$service_m3, out$service_m3 * k)
  testthat::expect_equal(out_k$direct_water_m3, out$direct_water_m3 * k)
  testthat::expect_equal(out_k$consumption_m3, out$consumption_m3 * k)
  testthat::expect_identical(out_k$drinking_l_day, out$drinking_l_day)

  # Row permutation equivariance across exposure, rates, and consumption
  out_perm <- whep::calculate_livestock_water(
    x[c(2L, 1L), ],
    rates[c(2L, 1L), ],
    fractions[c(2L, 1L), ]
  )
  testthat::expect_identical(out_perm, out[c(2L, 1L), ])

  # Many-to-one exposures referencing the same rate_id
  x_rep <- x[c(1L, 1L, 2L, 1L), ]
  out_rep <- whep::calculate_livestock_water(x_rep, rates, fractions)
  testthat::expect_identical(nrow(out_rep), 4L)
  testthat::expect_equal(
    sum(out_rep$direct_water_m3),
    3 * out$direct_water_m3[[1L]] + out$direct_water_m3[[2L]]
  )
  testthat::expect_equal(
    sum(out_rep$consumption_m3),
    3 * out$consumption_m3[[1L]] + out$consumption_m3[[2L]]
  )
})

testthat::test_that("mixed quantity_basis rows preserve complete vs service_unknown semantics", {
  x <- tibble::tribble(
    ~item_cbs_code, ~cohort, ~production_system, ~animal_days, ~rate_id, ~assessment_period, ~exposure_source, ~exposure_basis,
    961L, "adult", "mixed", 100, "r-w", "2020", "s", "measured",
    961L, "calf", "mixed", 40, "r-req", "2020", "s", "assumed",
    960L, "lactating", "free_stall_tmr", 0, "r-int", "2020", "s", "observed"
  )
  rates <- tibble::tribble(
    ~rate_id, ~item_cbs_code, ~cohort, ~production_system, ~drinking_l_day, ~service_l_day, ~rate_source, ~rate_basis, ~quantity_basis,
    "r-w", 961L, "adult", "mixed", 30, 8, "s1", "measured", "withdrawal",
    "r-req", 961L, "calf", "mixed", 5, 1, "s2", "assumed", "requirement",
    "r-int", 960L, "lactating", "free_stall_tmr", 80, NA_real_, "s3", "modelled", "free_drinking_intake"
  )
  out <- whep::calculate_livestock_water(x, rates)
  testthat::expect_identical(
    out$coverage_direct_water,
    c("complete", "complete", "service_unknown")
  )
  testthat::expect_equal(out$drinking_m3, c(3, 0.2, 0))
  testthat::expect_equal(out$service_m3[c(1L, 2L)], c(0.8, 0.04))
  testthat::expect_true(is.na(out$service_m3[[3L]]))
  testthat::expect_true(is.na(out$direct_water_m3[[3L]]))
  testthat::expect_true(all(is.na(out$consumption_m3)))

  # Unused intake/requirement rows in rates do not block consumption for withdrawal exposure
  cons <- tibble::tibble(
    rate_id = "r-w",
    drinking_fraction = 0.5,
    service_fraction = 0.25,
    consumption_source = "s",
    consumption_basis = "assumed"
  )
  out_w <- whep::calculate_livestock_water(x[1L, ], rates, cons)
  testthat::expect_equal(out_w$consumption_m3, 1.7)
})

testthat::test_that("Cardot Table 4 marginal bounds, monotonicity, and mixed-row flags hold", {
  # Exact lower and upper corners are NOT extrapolated
  corners <- tibble::tribble(
    ~animal_days, ~item_cbs_code, ~cohort, ~production_system, ~dry_matter_intake_kg_day, ~milk_kg_day, ~diet_dry_matter_percent, ~minimum_temperature_c, ~rainfall_mm_day,
    100, 960L, "lactating", "free_stall_tmr", 5.4, 7.3, 36.3, -11.1, 0,
    100, 960L, "lactating", "free_stall_tmr", 33.9, 46.3, 57, 9.1, 33.2
  )
  testthat::expect_no_warning(
    out_c <- whep::estimate_dairy_drinking(corners)
  )
  testthat::expect_identical(out_c$water_extrapolated, c(FALSE, FALSE))
  testthat::expect_true(all(out_c$drinking_l_day > 0))

  # Table 5 vs Abstract difference equals 0.01 * dmi + 0.01 * tmin
  out_abs <- whep::estimate_dairy_drinking(corners, method = "cardot_abstract")
  testthat::expect_equal(
    out_c$drinking_l_day - out_abs$drinking_l_day,
    0.01 *
      corners$dry_matter_intake_kg_day +
      0.01 * corners$minimum_temperature_c
  )

  # Monotonicity in each predictor (positive for dmi, milk, ddm, tmin; negative for rain)
  base <- .dairy_water_fixture()
  ref <- whep::estimate_dairy_drinking(base)$drinking_l_day
  testthat::expect_gt(
    whep::estimate_dairy_drinking(
      dplyr::mutate(base, dry_matter_intake_kg_day = 25)
    )$drinking_l_day,
    ref
  )
  testthat::expect_gt(
    whep::estimate_dairy_drinking(
      dplyr::mutate(base, milk_kg_day = 30)
    )$drinking_l_day,
    ref
  )
  testthat::expect_gt(
    whep::estimate_dairy_drinking(
      dplyr::mutate(base, diet_dry_matter_percent = 52)
    )$drinking_l_day,
    ref
  )
  testthat::expect_gt(
    whep::estimate_dairy_drinking(
      dplyr::mutate(base, minimum_temperature_c = 5)
    )$drinking_l_day,
    ref
  )
  testthat::expect_lt(
    whep::estimate_dairy_drinking(
      dplyr::mutate(base, rainfall_mm_day = 10)
    )$drinking_l_day,
    ref
  )

  # Mixed in-bounds and out-of-bounds rows mark only extrapolated rows TRUE
  mixed <- dplyr::bind_rows(
    base,
    dplyr::mutate(base, dry_matter_intake_kg_day = 34.0),
    dplyr::mutate(base, rainfall_mm_day = 33.3)
  )
  testthat::expect_error(
    whep::estimate_dairy_drinking(mixed, extrapolation = "abort"),
    class = "whep_livestock_water_extrapolation"
  )
  testthat::expect_warning(
    out_m <- whep::estimate_dairy_drinking(mixed, extrapolation = "allow"),
    class = "whep_livestock_water_extrapolation"
  )
  testthat::expect_identical(out_m$water_extrapolated, c(FALSE, TRUE, TRUE))

  # Physical bounds still abort even with extrapolation = "allow"
  bad_phys <- list(
    dplyr::mutate(base, dry_matter_intake_kg_day = -0.1),
    dplyr::mutate(base, milk_kg_day = -0.1),
    dplyr::mutate(base, diet_dry_matter_percent = -1),
    dplyr::mutate(base, diet_dry_matter_percent = 100.1),
    dplyr::mutate(base, rainfall_mm_day = -0.1)
  )
  purrr::walk(bad_phys, function(df) {
    testthat::expect_error(
      whep::estimate_dairy_drinking(df, extrapolation = "allow"),
      class = "whep_livestock_water_input"
    )
  })

  # Non-finite Cardot predictors preserve whep_livestock_water_scope class
  d_inf <- dplyr::mutate(base, dry_matter_intake_kg_day = Inf)
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_inf),
    class = "whep_livestock_water_scope"
  )
  d_ps <- dplyr::mutate(base, production_system = "grazing")
  testthat::expect_error(
    whep::estimate_dairy_drinking(d_ps),
    class = "whep_livestock_water_scope"
  )

  # legacy_adult does not require free_stall_tmr or Cardot predictor columns
  d_leg <- tibble::tibble(
    animal_days = c(0, 100),
    item_cbs_code = c(960L, 960L),
    cohort = c("lactating", "lactating"),
    production_system = c("grazing", "mixed")
  )
  out_leg <- whep::estimate_dairy_drinking(d_leg, method = "legacy_adult")
  testthat::expect_equal(out_leg$drinking_l_day, c(55, 55))
  testthat::expect_equal(out_leg$drinking_m3, c(0, 5.5))
  testthat::expect_identical(out_leg$water_extrapolated, c(FALSE, FALSE))
})

testthat::test_that("zero-row schemas, post-call dt isolation, and multi-input restricted provenance hold", {
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )

  # Zero-row schema & column types across all combinations
  e0 <- whep::calculate_livestock_water(x[0L, ], rates[0L, ], fractions[0L, ])
  testthat::expect_identical(nrow(e0), 0L)
  testthat::expect_type(e0$drinking_m3, "double")
  testthat::expect_type(e0$service_m3, "double")
  testthat::expect_type(e0$direct_water_m3, "double")
  testthat::expect_type(e0$consumption_m3, "double")
  testthat::expect_type(e0$coverage_direct_water, "character")

  d0 <- whep::estimate_dairy_drinking(.dairy_water_fixture()[0L, ])
  testthat::expect_identical(nrow(d0), 0L)
  testthat::expect_type(d0$drinking_l_day, "double")
  testthat::expect_type(d0$drinking_m3, "double")
  testthat::expect_type(d0$water_extrapolated, "logical")
  testthat::expect_type(d0$method_drinking_water, "character")
  testthat::expect_type(d0$drinking_rate_source, "character")
  testthat::expect_type(d0$drinking_rate_basis, "character")
  testthat::expect_type(d0$quantity_basis, "character")

  # Post-call data.table in-place mutation does not alias returned tibble
  x_dt <- data.table::as.data.table(x)
  r_dt <- data.table::as.data.table(rates)
  c_dt <- data.table::as.data.table(fractions)
  out_dt <- whep::calculate_livestock_water(x_dt, r_dt, c_dt)
  x_dt[, animal_days := 99999]
  r_dt[, rate_source := "mutated"]
  c_dt[, consumption_source := "mutated"]
  testthat::expect_identical(out_dt$animal_days, x$animal_days)
  testthat::expect_identical(out_dt$rate_source, rates$rate_source)
  testthat::expect_identical(
    out_dt$consumption_source,
    fractions$consumption_source
  )

  # Restricted provenance propagates from rates, consumption, and whep_restricted_dt
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1L, data_access = "restricted")
  )
  r_res <- whep::whep_carry_access(rates, tag)
  c_res <- whep::whep_carry_access(fractions, tag)
  x_rdt <- whep::whep_carry_access(data.table::as.data.table(x), tag)

  out_r <- whep::calculate_livestock_water(x, r_res)
  out_c <- whep::calculate_livestock_water(x, rates, c_res)
  out_c0 <- whep::calculate_livestock_water(x[0L, ], rates, c_res)
  out_rdt <- whep::calculate_livestock_water(x_rdt, rates)
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_c), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_c0), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_rdt), "restricted")
  testthat::expect_s3_class(out_rdt, "whep_restricted_tbl")
  testthat::expect_null(attr(out_rdt, ".internal.selfref"))
})

testthat::test_that("pointblank column expectations hold on livestock water outputs", {
  testthat::skip_if_not_installed("pointblank")
  x <- .water_cohort_fixture()
  rates <- .water_rates_fixture()
  fractions <- tibble::tibble(
    rate_id = rates$rate_id,
    drinking_fraction = c(0.8, 0.8),
    service_fraction = c(0.05, 0.05),
    consumption_source = "synthetic fixture",
    consumption_basis = "assumed"
  )
  out <- whep::calculate_livestock_water(x, rates, fractions)
  pointblank::expect_col_exists(
    out,
    c(
      "drinking_m3",
      "service_m3",
      "direct_water_m3",
      "consumption_m3",
      "coverage_direct_water"
    )
  )
  pointblank::expect_col_vals_not_null(
    out,
    c("drinking_m3", "service_m3", "direct_water_m3", "consumption_m3")
  )
  pointblank::expect_col_vals_gte(
    out,
    c("drinking_m3", "service_m3", "direct_water_m3", "consumption_m3"),
    value = 0
  )
  pointblank::expect_col_vals_in_set(
    out,
    "coverage_direct_water",
    set = c("complete", "service_unknown")
  )

  d_out <- whep::estimate_dairy_drinking(.dairy_water_fixture())
  pointblank::expect_col_exists(
    d_out,
    c(
      "drinking_l_day",
      "drinking_m3",
      "water_extrapolated",
      "method_drinking_water",
      "drinking_rate_source",
      "drinking_rate_basis",
      "quantity_basis"
    )
  )
  pointblank::expect_col_vals_not_null(
    d_out,
    c("drinking_l_day", "drinking_m3")
  )
  pointblank::expect_col_vals_gte(d_out, c("drinking_l_day", "drinking_m3"), 0)
  pointblank::expect_col_vals_in_set(
    d_out,
    "method_drinking_water",
    set = c("cardot_table5", "cardot_abstract", "legacy_adult")
  )
})
