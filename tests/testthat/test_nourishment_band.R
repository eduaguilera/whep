# Every fixture is injected, so the suite is offline.

.nb_inputs <- function(
  sigma = 0.26,
  omega = 0.02,
  average = 32,
  safe = 40,
  population = 1e6
) {
  list(
    requirement = tibble::tribble(
      ~year, ~polity_code,    ~requirement_g_cap_day, ~population,
      2010L, "AUS-1901-2025", average,                population
    ),
    requirement_safe = tibble::tribble(
      ~year, ~polity_code,    ~requirement_g_cap_day,
      2010L, "AUS-1901-2025", safe
    ),
    dispersion = tibble::tribble(
      ~year, ~polity_code,    ~sigma,
      2010L, "AUS-1901-2025", sigma
    ),
    loss_wedge = tibble::tribble(
      ~year, ~polity_code,    ~omega,
      2010L, "AUS-1901-2025", omega
    )
  )
}

.nb_supply <- function(value) {
  tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", value
  )
}

testthat::test_that("TRS 935 Table 2 reproduces at the printed S_I values", {
  # The report's own worked case: a population whose MEDIAN intake sits at the
  # 0.83 safe level, i.e. M_D = 1.96 * S_R = 0.2352 in logs, printed as 0.24.
  # TRS 935 Table 2 (p.45) gives 7.9% below requirement at S_I = 0.12 and 18.2%
  # at the printed S_I of 0.24 (really 0.2352).
  s_r <- 0.12
  low <- whep:::.nb_prevalence(0.24, whep:::.nb_deficit_sd(0.12, s_r))
  high <- whep:::.nb_prevalence(0.24, whep:::.nb_deficit_sd(0.2352, s_r))
  testthat::expect_equal(round(100 * low, 1), 7.9)
  testthat::expect_equal(round(100 * high, 1), 18.2)
})

testthat::test_that("the deficit SD is a quadrature sum, not a geometric mean", {
  s_d <- whep:::.nb_deficit_sd(0.30, 0.12)
  testthat::expect_gte(s_d, 0.30)
  testthat::expect_gte(s_d, 0.12)
  testthat::expect_equal(s_d, sqrt(0.30^2 + 0.12^2))
})

testthat::test_that("supply at the floor gives exactly the tolerated shortfall", {
  out <- whep::build_nourishment_band(data = .nb_inputs())
  round_trip <- whep::build_nourishment_band(
    data = c(.nb_inputs(), list(supply = .nb_supply(out$floor_g_cap_day)))
  )
  testthat::expect_equal(
    round_trip$prevalence_protein_deficit,
    0.025,
    tolerance = 1e-8
  )
})

testthat::test_that("supply at the ceiling gives exactly the tolerated share", {
  # The upper round trip, and the mirror of the one above. It is what catches a
  # sign slip in the ceiling's own z, which is qnorm(share) and NOT
  # qnorm(1 - share) -- the two differ for every share except 0.5, so a default
  # of 0.5 would hide the error.
  out <- whep::build_nourishment_band(
    data = .nb_inputs(),
    ceiling = list(multiple = 2, share = 0.25)
  )
  round_trip <- whep::build_nourishment_band(
    data = c(.nb_inputs(), list(supply = .nb_supply(out$ceiling_g_cap_day))),
    ceiling = list(multiple = 2, share = 0.25)
  )
  testthat::expect_equal(
    round_trip$prevalence_protein_excess,
    0.25,
    tolerance = 1e-8
  )
})

testthat::test_that("the band does not invert on realistic inputs", {
  # At the default share of 0.5 the lowest ceiling still sits above the highest
  # floor, measured across the 2010 build (74.81 against 73.75). Here: the two
  # extremes of the observed dispersion range must both keep floor < ceiling.
  for (s in c(0.18, 0.38)) {
    out <- whep::build_nourishment_band(data = .nb_inputs(sigma = s))
    testthat::expect_lt(out$floor_g_cap_day, out$ceiling_g_cap_day)
  }
})

testthat::test_that("a symmetric tolerance inverts the band, which is why 0.5", {
  # Demanding that only 2.5% exceed the upper limit -- mirroring the floor's
  # shortfall -- puts the ceiling BELOW the floor. That is not a tuning problem:
  # TRS 935 calls intakes below requirement harmful and twice the safe level
  # "unlikely to be associated with any risk", so the two tails are not the same
  # kind of risk and cannot carry the same tolerance.
  out <- whep::build_nourishment_band(
    data = .nb_inputs(),
    ceiling = list(multiple = 2, share = 0.025)
  )
  testthat::expect_gt(out$floor_g_cap_day, out$ceiling_g_cap_day)
})

testthat::test_that("the ceiling scales with the multiple of the safe level", {
  # TRS 935 names 2x as "previously identified as a safe upper limit" and 3-4x
  # as approaching the tolerable upper limit. Both stay selectable.
  two <- whep::build_nourishment_band(data = .nb_inputs())
  three <- whep::build_nourishment_band(
    data = .nb_inputs(),
    ceiling = list(multiple = 3, share = 0.5)
  )
  testthat::expect_equal(
    three$ceiling_g_cap_day,
    two$ceiling_g_cap_day * 1.5
  )
})

testthat::test_that("a larger tolerated share raises the ceiling", {
  strict <- whep::build_nourishment_band(
    data = .nb_inputs(),
    ceiling = list(multiple = 2, share = 0.25)
  )
  loose <- whep::build_nourishment_band(
    data = .nb_inputs(),
    ceiling = list(multiple = 2, share = 0.75)
  )
  testthat::expect_gt(loose$ceiling_g_cap_day, strict$ceiling_g_cap_day)
})

testthat::test_that("headcounts are the prevalences times population", {
  # The whole point of reporting them: a country is not uniformly under or over,
  # and the number of people on each side is the quantity a reader can act on.
  out <- whep::build_nourishment_band(
    data = c(.nb_inputs(population = 5e7), list(supply = .nb_supply(60)))
  )
  testthat::expect_equal(
    out$people_under,
    out$prevalence_protein_deficit * 5e7
  )
  testthat::expect_equal(
    out$people_over,
    out$prevalence_protein_excess * 5e7
  )
  # Both tails are populated at a supply inside the band: this is a
  # distribution, not a switch.
  testthat::expect_gt(out$people_under, 0)
  testthat::expect_gt(out$people_over, 0)
})

testthat::test_that("a lower tolerated shortfall raises the floor", {
  strict <- whep::build_nourishment_band(data = .nb_inputs())
  loose <- whep::build_nourishment_band(
    data = .nb_inputs(),
    shortfall = 0.05
  )
  testthat::expect_gt(strict$floor_g_cap_day, loose$floor_g_cap_day)
})

testthat::test_that("the floor rises with intake dispersion", {
  equal <- whep::build_nourishment_band(data = .nb_inputs(sigma = 0.10))
  unequal <- whep::build_nourishment_band(data = .nb_inputs(sigma = 0.40))
  testthat::expect_gt(unequal$floor_g_cap_day, equal$floor_g_cap_day)
})

testthat::test_that("the mean/median term is present and raises the floor", {
  inputs <- .nb_inputs(sigma = 0.3, average = 50, omega = 0.02)
  out <- whep::build_nourishment_band(data = inputs)
  median_only <- 50 *
    exp(stats::qnorm(0.975) * whep:::.nb_deficit_sd(0.3, 0.12)) /
    (1 - 0.02)
  testthat::expect_gt(out$floor_g_cap_day, median_only)
  testthat::expect_equal(out$floor_g_cap_day, median_only * exp(0.3^2 / 2))
})

testthat::test_that("the loss wedge divides and the requirement scales", {
  base <- whep::build_nourishment_band(data = .nb_inputs(omega = 0))
  wedged <- whep::build_nourishment_band(data = .nb_inputs(omega = 0.02))
  testthat::expect_equal(wedged$floor_g_cap_day, base$floor_g_cap_day / 0.98)
  testthat::expect_equal(
    wedged$ceiling_g_cap_day,
    base$ceiling_g_cap_day / 0.98
  )
  doubled <- whep::build_nourishment_band(
    data = .nb_inputs(omega = 0, average = 64)
  )
  testthat::expect_equal(doubled$floor_g_cap_day, base$floor_g_cap_day * 2)
})

testthat::test_that("both method choices are stamped", {
  out <- whep::build_nourishment_band(data = .nb_inputs())
  testthat::expect_equal(out$method_quality, "none")
  testthat::expect_equal(out$method_ceiling, "2x_safe_level_at_50pct")
})

testthat::test_that("quality divides BOTH bounds, not only the floor", {
  # Correcting only the floor would leave the ceiling on crude protein and put
  # the two bounds on different bases -- the defect the diet-side correction
  # exists to avoid.
  crude <- whep::build_nourishment_band(data = .nb_inputs())
  q <- tibble::tribble(
    ~year, ~polity_code,    ~quality, ~method_quality,
    2010L, "AUS-1901-2025", 0.86,     "digestibility_share"
  )
  corrected <- whep::build_nourishment_band(
    data = c(.nb_inputs(), list(quality = q))
  )
  testthat::expect_equal(
    corrected$floor_g_cap_day,
    crude$floor_g_cap_day / 0.86
  )
  testthat::expect_equal(
    corrected$ceiling_g_cap_day,
    crude$ceiling_g_cap_day / 0.86
  )
  testthat::expect_equal(corrected$method_quality, "digestibility_share")
})

testthat::test_that("the round trip survives the quality correction", {
  # The prevalence must multiply the supply by the same q the bounds divide by,
  # or supply at the floor stops returning `shortfall`.
  q <- tibble::tribble(
    ~year, ~polity_code,    ~quality,
    2010L, "AUS-1901-2025", 0.86
  )
  out <- whep::build_nourishment_band(
    data = c(.nb_inputs(), list(quality = q))
  )
  round_trip <- whep::build_nourishment_band(
    data = c(
      .nb_inputs(),
      list(quality = q, supply = .nb_supply(out$floor_g_cap_day))
    )
  )
  testthat::expect_equal(
    round_trip$prevalence_protein_deficit,
    0.025,
    tolerance = 1e-8
  )
})

testthat::test_that("a safe-level average requirement is refused", {
  inputs <- .nb_inputs()
  inputs$requirement <- dplyr::mutate(
    inputs$requirement,
    method_requirement = "safe"
  )
  testthat::expect_warning(
    whep::build_nourishment_band(data = inputs),
    "safe"
  )
})

testthat::test_that("a missing input aborts naming the table", {
  testthat::expect_error(
    whep::build_nourishment_band(
      data = .nb_inputs()[c("requirement", "requirement_safe")]
    ),
    "dispersion"
  )
  testthat::expect_error(
    whep::build_nourishment_band(
      data = .nb_inputs()[c("requirement", "dispersion", "loss_wedge")]
    ),
    "requirement_safe"
  )
  inputs <- .nb_inputs()
  inputs$loss_wedge <- dplyr::select(inputs$loss_wedge, -"omega")
  testthat::expect_error(whep::build_nourishment_band(data = inputs), "omega")
})

testthat::test_that("out-of-range tolerances are rejected", {
  testthat::expect_error(
    whep::build_nourishment_band(data = .nb_inputs(), shortfall = 0),
    "shortfall"
  )
  testthat::expect_error(
    whep::build_nourishment_band(
      data = .nb_inputs(),
      ceiling = list(multiple = 2, share = 1.5)
    ),
    "share"
  )
  testthat::expect_error(
    whep::build_nourishment_band(
      data = .nb_inputs(),
      ceiling = list(multiple = -1, share = 0.5)
    ),
    "multiple"
  )
})

testthat::test_that("a country-year missing any term gets no band", {
  inputs <- .nb_inputs()
  inputs$dispersion <- tibble::tribble(
    ~year, ~polity_code,    ~sigma,
    2010L, "ISL-1800-2025", 0.2
  )
  out <- whep::build_nourishment_band(data = inputs)
  testthat::expect_setequal(
    out$polity_code,
    c("AUS-1901-2025", "ISL-1800-2025")
  )
  testthat::expect_true(all(is.na(out$floor_g_cap_day)))
  testthat::expect_true(all(is.na(out$ceiling_g_cap_day)))
})

testthat::test_that("a duplicated country-year key aborts, never fans out", {
  # FAOSTAT publishes per-capita protein supply (element 674) PER ITEM, so a
  # supply table that forgot to filter to the Grand Total carries ~90 rows per
  # country. Joined, that multiplies every headcount by ~90 silently -- it read
  # as 713 billion people under requirement before this guard existed.
  inputs <- .nb_inputs()
  inputs$supply <- dplyr::bind_rows(.nb_supply(60), .nb_supply(70))
  testthat::expect_error(
    whep::build_nourishment_band(data = inputs),
    "one row per"
  )
  inputs2 <- .nb_inputs()
  inputs2$dispersion <- dplyr::bind_rows(
    inputs2$dispersion,
    inputs2$dispersion
  )
  testthat::expect_error(
    whep::build_nourishment_band(data = inputs2),
    "one row per"
  )
})

testthat::test_that("requirement_safe is never read as requirement (#1214)", {
  # R's `$` partially matches list names: without a `requirement` entry,
  # `data$requirement` returned `requirement_safe`, so the safe level was
  # silently used as the average requirement.
  inputs <- .nb_inputs()
  inputs$requirement <- NULL
  testthat::expect_error(
    whep::build_nourishment_band(data = inputs),
    "data\\$requirement"
  )
})

testthat::test_that("build_nourishment_band runs natively on pure polity_code with exact parity", {
  q_pol <- tibble::tribble(
    ~year, ~polity_code,    ~quality, ~method_quality,
    2010L, "AUS-1901-2025", 0.86,     "digestibility_share"
  )
  pol_data <- c(
    .nb_inputs(population = 5e7),
    list(quality = q_pol, supply = .nb_supply(60))
  )
  to_area <- function(df) {
    df |>
      dplyr::mutate(area_code = 10L) |>
      dplyr::select(-"polity_code")
  }
  area_data <- purrr::map(pol_data, to_area)

  out_area <- whep::build_nourishment_band(data = area_data)
  out_pol <- whep::build_nourishment_band(data = pol_data)

  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_identical(out_pol$polity_code, "AUS-1901-2025")
  testthat::expect_identical(out_pol$reporting_polity_code, "AUS-1901-2025")

  numeric_cols <- c(
    "floor_g_cap_day",
    "ceiling_g_cap_day",
    "requirement_g_cap_day",
    "safe_g_cap_day",
    "sigma_intake",
    "sigma_deficit",
    "omega",
    "quality",
    "prevalence_protein_deficit",
    "prevalence_protein_excess",
    "people_under",
    "people_over"
  )
  for (col in numeric_cols) {
    testthat::expect_identical(out_pol[[col]], out_area[[col]])
  }

  # Missing-term rows preserve NA bounds and duplicate keys abort on polity_code
  partial <- pol_data[c("requirement", "requirement_safe", "loss_wedge")]
  partial$dispersion <- tibble::tibble(
    year = 2010L,
    polity_code = "ISL-1800-2025",
    sigma = 0.2
  )
  out_partial <- whep::build_nourishment_band(data = partial)
  testthat::expect_setequal(
    out_partial$polity_code,
    c("AUS-1901-2025", "ISL-1800-2025")
  )
  testthat::expect_true(all(is.na(out_partial$floor_g_cap_day)))

  dup <- pol_data
  dup$supply <- dplyr::bind_rows(pol_data$supply, pol_data$supply)
  testthat::expect_error(
    whep::build_nourishment_band(data = dup),
    "one row per.*polity_code"
  )
})

testthat::test_that("build_nourishment_band handles empty inputs, mixed year types, dt immutability, and provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  base_in <- .nb_inputs()
  empty_in <- purrr::map(base_in, \(df) df[0L, ])
  empty_in$requirement <- whep::whep_carry_access(empty_in$requirement, tag)

  out_empty <- whep::build_nourishment_band(data = empty_in)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_true(inherits(out_empty, "whep_restricted_tbl"))
  testthat::expect_null(attr(out_empty, ".internal.selfref"))

  # Mixed integer/double years and caller data.table immutability
  dt_req <- data.table::as.data.table(base_in$requirement)
  dt_snap <- data.table::copy(dt_req)
  mix_in <- base_in
  mix_in$requirement <- whep::whep_carry_access(dt_req, tag)
  mix_in$dispersion <- dplyr::mutate(
    mix_in$dispersion,
    year = as.double(.data$year)
  )
  mix_in$supply <- .nb_supply(60)

  out_mix <- whep::build_nourishment_band(data = mix_in)
  testthat::expect_identical(dt_req, dt_snap)
  testthat::expect_true(inherits(out_mix, "whep_restricted_tbl"))
  testthat::expect_null(attr(out_mix, ".internal.selfref"))
  testthat::expect_identical(nrow(out_mix), 1L)
  testthat::expect_true(is.finite(out_mix$floor_g_cap_day))
})
