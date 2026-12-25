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

testthat::test_that("build_nourishment_band enforces tail-sum conservation, monotonicity, quality ceiling round-trip, and zero supply", {
  multi <- list(
    requirement = tibble::tribble(
      ~year, ~polity_code,    ~requirement_g_cap_day, ~population,
      2005L, "AUS-1901-2025", 32,                     2.0e7,
      2010L, "AUS-1901-2025", 33,                     2.2e7,
      2010L, "ESP-1800-2025", 34,                     4.6e7,
      2010L, "JPN-1952-2025", 31,                     1.2e8
    ),
    requirement_safe = tibble::tribble(
      ~year, ~polity_code,    ~requirement_g_cap_day,
      2005L, "AUS-1901-2025", 40,
      2010L, "AUS-1901-2025", 41,
      2010L, "ESP-1800-2025", 42,
      2010L, "JPN-1952-2025", 39
    ),
    dispersion = tibble::tribble(
      ~year, ~polity_code,    ~sigma,
      2005L, "AUS-1901-2025", 0.22,
      2010L, "AUS-1901-2025", 0.26,
      2010L, "ESP-1800-2025", 0.30,
      2010L, "JPN-1952-2025", 0.20
    ),
    loss_wedge = tibble::tribble(
      ~year, ~polity_code,    ~omega,
      2005L, "AUS-1901-2025", 0.02,
      2010L, "AUS-1901-2025", 0.03,
      2010L, "ESP-1800-2025", 0.05,
      2010L, "JPN-1952-2025", 0.01
    ),
    quality = tibble::tribble(
      ~year, ~polity_code,    ~quality,
      2005L, "AUS-1901-2025", 0.90,
      2010L, "AUS-1901-2025", 0.88,
      2010L, "ESP-1800-2025", 0.85,
      2010L, "JPN-1952-2025", 0.92
    ),
    supply = tibble::tribble(
      ~year, ~polity_code,    ~protein_g_cap_day,
      2005L, "AUS-1901-2025", 45,
      2010L, "AUS-1901-2025", 80,
      2010L, "ESP-1800-2025", 105,
      2010L, "JPN-1952-2025", 0
    )
  )

  out <- whep::build_nourishment_band(data = multi)
  testthat::expect_equal(nrow(out), 4L)
  testthat::expect_true(all(out$floor_g_cap_day > 0))
  testthat::expect_true(all(out$floor_g_cap_day < out$ceiling_g_cap_day))
  testthat::expect_true(all(out$method_quality == "supplied"))

  # Exact probability & headcount conservation: deficit + excess <= 1
  testthat::expect_true(all(
    out$prevalence_protein_deficit >= 0 & out$prevalence_protein_deficit <= 1
  ))
  testthat::expect_true(all(
    out$prevalence_protein_excess >= 0 & out$prevalence_protein_excess <= 1
  ))
  testthat::expect_true(all(
    out$prevalence_protein_deficit + out$prevalence_protein_excess <= 1 + 1e-12
  ))
  pop_vec <- multi$requirement$population
  testthat::expect_true(all(
    out$people_under + out$people_over <= pop_vec * (1 + 1e-12)
  ))

  # Zero supply limit: 100% deficit, 0% excess
  jpn_row <- out[out$polity_code == "JPN-1952-2025", ]
  testthat::expect_equal(jpn_row$prevalence_protein_deficit, 1)
  testthat::expect_equal(jpn_row$prevalence_protein_excess, 0)
  testthat::expect_equal(jpn_row$people_under, 1.2e8)
  testthat::expect_equal(jpn_row$people_over, 0)

  # Monotonicity across supply levels
  sup_grid <- c(25, 50, 75, 110, 160)
  defs <- vapply(
    sup_grid,
    function(s) {
      whep::build_nourishment_band(
        data = c(.nb_inputs(), list(supply = .nb_supply(s)))
      )$prevalence_protein_deficit
    },
    numeric(1L)
  )
  excs <- vapply(
    sup_grid,
    function(s) {
      whep::build_nourishment_band(
        data = c(.nb_inputs(), list(supply = .nb_supply(s)))
      )$prevalence_protein_excess
    },
    numeric(1L)
  )
  testthat::expect_true(all(diff(defs) < 0))
  testthat::expect_true(all(diff(excs) > 0))

  # Ceiling round-trip with quality correction and non-0.5 share
  q_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~quality,
    2010L, "AUS-1901-2025", 0.82
  )
  ceil_cfg <- list(multiple = 2, share = 0.3)
  base_q <- whep::build_nourishment_band(
    data = c(.nb_inputs(), list(quality = q_tbl)),
    ceiling = ceil_cfg
  )
  rt_q <- whep::build_nourishment_band(
    data = c(
      .nb_inputs(),
      list(quality = q_tbl, supply = .nb_supply(base_q$ceiling_g_cap_day))
    ),
    ceiling = ceil_cfg
  )
  testthat::expect_equal(
    rt_q$prevalence_protein_excess,
    0.3,
    tolerance = 1e-8
  )
  testthat::expect_identical(rt_q$method_ceiling, "2x_safe_level_at_30pct")
  testthat::expect_identical(rt_q$method_quality, "supplied")

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(out, "floor_g_cap_day")
  pointblank::expect_col_exists(out, "ceiling_g_cap_day")
  pointblank::expect_col_vals_between(
    out,
    "prevalence_protein_deficit",
    left = 0,
    right = 1
  )
  pointblank::expect_col_vals_between(
    out,
    "prevalence_protein_excess",
    left = 0,
    right = 1
  )
})

testthat::test_that("build_nourishment_band requirement_sd sensitivity follows tail sign rules", {
  sds <- c(0, 0.12, 0.24)
  res_half <- lapply(
    sds,
    function(sd_v) {
      whep::build_nourishment_band(data = .nb_inputs(), requirement_sd = sd_v)
    }
  )
  testthat::expect_equal(res_half[[1L]]$sigma_deficit, 0.26)
  floors <- vapply(res_half, `[[`, numeric(1L), "floor_g_cap_day")
  ceils_half <- vapply(res_half, `[[`, numeric(1L), "ceiling_g_cap_day")
  testthat::expect_true(all(diff(floors) > 0))
  # At share = 0.5, qnorm(0.5) == 0 so ceiling is invariant to requirement_sd
  testthat::expect_equal(ceils_half, rep(ceils_half[[1L]], 3L))

  ceils_low <- vapply(
    sds,
    function(sd_v) {
      whep::build_nourishment_band(
        data = .nb_inputs(),
        ceiling = list(multiple = 2, share = 0.25),
        requirement_sd = sd_v
      )$ceiling_g_cap_day
    },
    numeric(1L)
  )
  ceils_high <- vapply(
    sds,
    function(sd_v) {
      whep::build_nourishment_band(
        data = .nb_inputs(),
        ceiling = list(multiple = 2, share = 0.75),
        requirement_sd = sd_v
      )$ceiling_g_cap_day
    },
    numeric(1L)
  )
  testthat::expect_true(all(diff(ceils_low) < 0))
  testthat::expect_true(all(diff(ceils_high) > 0))
})

testthat::test_that("build_nourishment_band handles reordered keys, partial/0-row joins, population priority, and mixed keys", {
  aligned <- list(
    requirement = tibble::tribble(
      ~year, ~polity_code,    ~requirement_g_cap_day, ~population,
      2010L, "AUS-1901-2025", 32,                     2e7,
      2010L, "ESP-1800-2025", 34,                     4e7
    ),
    requirement_safe = tibble::tribble(
      ~year, ~polity_code,    ~requirement_g_cap_day,
      2010L, "AUS-1901-2025", 40,
      2010L, "ESP-1800-2025", 42
    ),
    dispersion = tibble::tribble(
      ~year, ~polity_code,    ~sigma,
      2010L, "AUS-1901-2025", 0.26,
      2010L, "ESP-1800-2025", 0.30
    ),
    loss_wedge = tibble::tribble(
      ~year, ~polity_code,    ~omega,
      2010L, "AUS-1901-2025", 0.02,
      2010L, "ESP-1800-2025", 0.05
    ),
    quality = tibble::tribble(
      ~year, ~polity_code,    ~quality, ~method_quality,
      2010L, "AUS-1901-2025", 0.90,     "digestibility_share",
      2010L, "ESP-1800-2025", 0.85,     "digestibility_share"
    ),
    supply = tibble::tribble(
      ~year, ~polity_code,    ~protein_g_cap_day,
      2010L, "AUS-1901-2025", 80,
      2010L, "ESP-1800-2025", 95
    )
  )

  # Reordered tables + extra rows in optional quality/supply match aligned parity
  perm <- aligned
  perm$requirement_safe <- aligned$requirement_safe[c(2L, 1L), ]
  perm$dispersion <- aligned$dispersion[c(2L, 1L), ]
  perm$loss_wedge <- aligned$loss_wedge[c(2L, 1L), ]
  perm$quality <- dplyr::bind_rows(
    aligned$quality[c(2L, 1L), ],
    tibble::tibble(
      year = 2010L,
      polity_code = "ISL-1800-2025",
      quality = 0.95,
      method_quality = "digestibility_share"
    )
  )
  perm$supply <- dplyr::bind_rows(
    aligned$supply[c(2L, 1L), ],
    tibble::tibble(
      year = 2010L,
      polity_code = "ISL-1800-2025",
      protein_g_cap_day = 120
    )
  )

  out_al <- whep::build_nourishment_band(data = aligned) |>
    dplyr::arrange(.data$year, .data$polity_code)
  out_pm <- whep::build_nourishment_band(data = perm) |>
    dplyr::arrange(.data$year, .data$polity_code)
  testthat::expect_identical(out_pm, out_al)

  # Partial quality coverage and NA method_quality default cleanly to "none"
  part_q <- aligned[c(
    "requirement",
    "requirement_safe",
    "dispersion",
    "loss_wedge"
  )]
  part_q$quality <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    quality = 0.90,
    method_quality = NA_character_
  )
  out_pq <- whep::build_nourishment_band(data = part_q)
  testthat::expect_identical(out_pq$method_quality, c("none", "none"))
  testthat::expect_true(is.finite(out_pq$floor_g_cap_day[1L]))
  testthat::expect_true(is.na(out_pq$floor_g_cap_day[2L]))

  # 0-row optional supply/quality and 0-row requirement against non-empty tables
  out_0opt <- whep::build_nourishment_band(
    data = c(
      .nb_inputs(),
      list(
        quality = aligned$quality[0L, ],
        supply = aligned$supply[0L, ]
      )
    )
  )
  testthat::expect_true(is.na(out_0opt$floor_g_cap_day))
  testthat::expect_identical(out_0opt$method_quality, "none")
  testthat::expect_true(is.na(out_0opt$prevalence_protein_deficit))

  zero_req <- .nb_inputs()
  zero_req$requirement <- zero_req$requirement[0L, ]
  out_0req <- whep::build_nourishment_band(data = zero_req)
  testthat::expect_equal(nrow(out_0req), 1L)
  testthat::expect_true(is.na(out_0req$floor_g_cap_day))
  testthat::expect_true(is.finite(out_0req$ceiling_g_cap_day))

  # Population precedence: supply > requirement > NA when absent
  both_pop <- c(
    .nb_inputs(population = 1e6),
    list(supply = dplyr::mutate(.nb_supply(60), population = 5e6))
  )
  out_bp <- whep::build_nourishment_band(data = both_pop)
  testthat::expect_equal(
    out_bp$people_under,
    out_bp$prevalence_protein_deficit * 5e6
  )

  no_pop <- .nb_inputs()
  no_pop$requirement <- dplyr::select(no_pop$requirement, -"population")
  out_np <- whep::build_nourishment_band(
    data = c(no_pop, list(supply = .nb_supply(60)))
  )
  testthat::expect_true(is.finite(out_np$prevalence_protein_deficit))
  testthat::expect_true(is.na(out_np$people_under))
  testthat::expect_true(is.na(out_np$people_over))

  # Without supply, prevalence and headcount columns are absent
  out_nosup <- whep::build_nourishment_band(data = .nb_inputs())
  testthat::expect_false(any(
    c(
      "prevalence_protein_deficit",
      "prevalence_protein_excess",
      "people_under",
      "people_over"
    ) %in%
      names(out_nosup)
  ))

  # Mixed polity_code + area_code preserves both columns on exit
  mixed_geo <- .nb_inputs()
  mixed_geo$dispersion <- tibble::tibble(
    year = 2010L,
    area_code = 10L,
    sigma = 0.26
  )
  out_mg <- whep::build_nourishment_band(data = mixed_geo)
  testthat::expect_identical(out_mg$polity_code, "AUS-1901-2025")
  testthat::expect_identical(out_mg$area_code, 10L)

  # method_requirement == "average" or NA emits no warning
  avg_in <- .nb_inputs()
  avg_in$requirement <- dplyr::mutate(
    avg_in$requirement,
    method_requirement = "average"
  )
  testthat::expect_no_warning(whep::build_nourishment_band(data = avg_in))
  na_mr_in <- .nb_inputs()
  na_mr_in$requirement <- dplyr::mutate(
    na_mr_in$requirement,
    method_requirement = NA_character_
  )
  testthat::expect_no_warning(whep::build_nourishment_band(data = na_mr_in))
})

testthat::test_that("build_nourishment_band carries restricted provenance from every slot, protects data.tables, and validates edge errors", {
  full_in <- c(
    .nb_inputs(),
    list(
      quality = tibble::tribble(
        ~year, ~polity_code,    ~quality,
        2010L, "AUS-1901-2025", 0.90
      ),
      supply = .nb_supply(65)
    )
  )
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )

  # Restricted provenance from each individual slot propagates to output
  for (slot in names(full_in)) {
    tagged_in <- full_in
    tagged_in[[slot]] <- whep::whep_carry_access(tagged_in[[slot]], tag)
    out_r <- whep::build_nourishment_band(data = tagged_in)
    testthat::expect_s3_class(out_r, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(out_r),
      class = "whep_restricted_publish"
    )
  }

  # data.table in all 6 slots: zero mutation, zero leaked selfref
  dt_in <- lapply(full_in, data.table::as.data.table)
  snaps <- lapply(dt_in, serialize, connection = NULL)
  out_dt <- whep::build_nourishment_band(data = dt_in)
  for (slot in names(dt_in)) {
    testthat::expect_identical(serialize(dt_in[[slot]], NULL), snaps[[slot]])
  }
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  # Complete argument & schema validation errors
  testthat::expect_error(
    whep::build_nourishment_band(data = list()),
    "data\\$requirement"
  )
  testthat::expect_error(
    whep::build_nourishment_band(
      data = .nb_inputs()[c("requirement", "requirement_safe", "dispersion")]
    ),
    "loss_wedge"
  )
  for (bad_sf in list(1, -0.05, NA_real_, Inf, c(0.025, 0.05), "0.025")) {
    testthat::expect_error(
      whep::build_nourishment_band(data = .nb_inputs(), shortfall = bad_sf),
      "shortfall"
    )
  }
  testthat::expect_error(
    whep::build_nourishment_band(
      data = .nb_inputs(),
      ceiling = list(multiple = 2)
    ),
    "share"
  )
  testthat::expect_error(
    whep::build_nourishment_band(
      data = .nb_inputs(),
      ceiling = list(share = 0.5)
    ),
    "multiple"
  )
  for (bad_sh in list(0, 1, NA_real_, Inf, c(0.2, 0.5))) {
    testthat::expect_error(
      whep::build_nourishment_band(
        data = .nb_inputs(),
        ceiling = list(multiple = 2, share = bad_sh)
      ),
      "share"
    )
  }
  for (bad_mult in list(0, NA_real_, Inf, c(2, 3), "2")) {
    testthat::expect_error(
      whep::build_nourishment_band(
        data = .nb_inputs(),
        ceiling = list(multiple = bad_mult, share = 0.5)
      ),
      "multiple"
    )
  }

  # Duplicate key guards across requirement, requirement_safe, loss_wedge, quality
  for (slot in c("requirement", "requirement_safe", "loss_wedge", "quality")) {
    dup_in <- full_in
    dup_in[[slot]] <- dplyr::bind_rows(dup_in[[slot]], dup_in[[slot]])
    testthat::expect_error(
      whep::build_nourishment_band(data = dup_in),
      "one row per"
    )
  }
})

testthat::test_that("build_nourishment_band accepts integer ceiling$multiple", {
  base_2 <- whep::build_nourishment_band(
    data = .nb_inputs(),
    ceiling = list(multiple = 2, share = 0.5)
  )
  int_2 <- whep::build_nourishment_band(
    data = .nb_inputs(),
    ceiling = list(multiple = 2L, share = 0.5)
  )
  testthat::expect_identical(int_2, base_2)

  base_3 <- whep::build_nourishment_band(
    data = .nb_inputs(),
    ceiling = list(multiple = 3, share = 0.25)
  )
  int_3 <- whep::build_nourishment_band(
    data = .nb_inputs(),
    ceiling = list(multiple = 3L, share = 0.25)
  )
  testthat::expect_identical(int_3, base_3)

  for (bad_int_mult in list(0L, -2L, NA_integer_, c(2L, 3L))) {
    testthat::expect_error(
      whep::build_nourishment_band(
        data = .nb_inputs(),
        ceiling = list(multiple = bad_int_mult, share = 0.5)
      ),
      "multiple"
    )
  }
})

testthat::test_that("build_nourishment_band validates requirement_sd and 0-row quality", {
  # Integer 0L requirement_sd matches double 0 bit-for-bit
  sd_dbl <- whep::build_nourishment_band(
    data = .nb_inputs(),
    requirement_sd = 0
  )
  sd_int <- whep::build_nourishment_band(
    data = .nb_inputs(),
    requirement_sd = 0L
  )
  testthat::expect_identical(sd_int, sd_dbl)

  # Invalid requirement_sd values abort cleanly instead of building corrupt tibbles
  bad_sds <- list(
    c(0.1, 0.2),
    numeric(0),
    NULL,
    -0.1,
    -1L,
    NA,
    NA_real_,
    NaN,
    Inf,
    -Inf,
    "0.12",
    TRUE
  )
  for (bad_sd in bad_sds) {
    testthat::expect_error(
      whep::build_nourishment_band(
        data = .nb_inputs(),
        requirement_sd = bad_sd
      ),
      "requirement_sd"
    )
  }

  # 0-row inputs with quality lacking method_quality keep character column type
  empty_in <- purrr::map(.nb_inputs(), \(df) df[0L, ])
  empty_in$quality <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    quality = numeric()
  )
  out_empty_q <- whep::build_nourishment_band(data = empty_in)
  testthat::expect_identical(nrow(out_empty_q), 0L)
  testthat::expect_type(out_empty_q$method_quality, "character")
})
