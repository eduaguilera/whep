# Tests for R/admin_reconcile.R (#1000, T14).
#
# Every fixture here is hand-built: the reconciliation reads the tables
# `allocate_level_crops()` RETURNS, so a report can be built from a stored
# coverage row without re-running an engine, and the tests say so by never
# needing one. The three end-to-end cases that do call the allocator are
# marked; they exist because the machine criterion is about what the
# allocation does, not only about what the report prints.

.t14_coverage <- function(
  national = 250,
  admin_sum = 225,
  basis = "admin_sum",
  n_units = 2L,
  n_units_reporting = 2L
) {
  tibble::tibble(
    year = 2000L,
    area_code = 1L,
    item_prod_code = 15L,
    n_units = n_units,
    n_units_reporting = n_units_reporting,
    coverage = n_units_reporting / n_units,
    basis = basis,
    national_total_ha = national,
    admin_sum = admin_sum
  )
}

.t14_targets <- function(
  share = c(0.6, 0.4),
  national = 250,
  clipped = 0,
  units = c("A1", "A2")
) {
  tibble::tibble(
    year = 2000L,
    area_code = 1L,
    level_polity_code = units,
    item_prod_code = 15L,
    share = share,
    target_ha = share * national,
    irrigated_target_ha = 0,
    rainfed_target_ha = share * national,
    irrigation_clipped_ha = clipped,
    method_crop_alloc = "admin_area_shares",
    national_total_ha = national
  )
}

.t14_breach <- function() {
  tibble::tibble(
    year = integer(),
    area_code = integer(),
    level_polity_code = character(),
    item_prod_code = integer(),
    mc_basis = character(),
    in_force = logical(),
    over_ha = numeric()
  )
}

.t14_allocation <- function(
  coverage = .t14_coverage(),
  targets = .t14_targets(),
  breach = .t14_breach()
) {
  list(coverage = coverage, targets = targets, breach = breach)
}

.t14_shares <- function(
  indicator = "area_harvested",
  value = c(135, 90),
  units = c("A1", "A2"),
  year = 2000L
) {
  tibble::tibble(
    area_code = 1L,
    level_polity_code = units,
    level = 1L,
    item_prod_code = 15L,
    indicator_used = indicator,
    year = year,
    value = value,
    share = NA_real_,
    treatment = "observed"
  )
}

# --- The reported group table ------------------------------------------------

testthat::test_that("the group report carries every locked column", {
  out <- reconcile_admin_allocation(.t14_allocation(), .t14_shares())
  testthat::expect_true(all(
    c(
      "national_total",
      "admin_sum",
      "n_units_reporting",
      "n_units_valid",
      "coverage",
      "residual_target",
      "discrepancy",
      "discrepancy_frac",
      "indicator"
    ) %in%
      names(out$groups)
  ))
  testthat::expect_equal(nrow(out$groups), 1L)
  testthat::expect_equal(out$groups$indicator, "area_harvested")
  testthat::expect_equal(out$groups$n_units_valid, 2L)
  testthat::expect_equal(out$groups$national_total, 250)
  testthat::expect_equal(out$groups$admin_sum, 225)
  testthat::expect_equal(out$groups$discrepancy, 25)
  testthat::expect_equal(out$groups$discrepancy_frac, 0.1)
  # Complete coverage rescales; there is no residual pseudo-unit, so the
  # residual target is NOT zero -- it does not exist (decision T31(a)).
  testthat::expect_true(is.na(out$groups$residual_target))
})

testthat::test_that("the residual target appears only under partial cover", {
  out <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(
        national = 250,
        admin_sum = 150,
        basis = "residual",
        n_units = 3L,
        n_units_reporting = 2L
      )
    ),
    .t14_shares()
  )
  testthat::expect_equal(out$groups$residual_target, 100)
  testthat::expect_equal(out$groups$discrepancy, 100)
  # `n_units_valid` is the layer's valid units -- the denominator the
  # coverage decision used -- and NOT the reporting count beside it.
  testthat::expect_equal(out$groups$n_units_valid, 3L)
  testthat::expect_equal(out$groups$n_units_reporting, 2L)
  testthat::expect_false(out$groups$coverage_complete)
  testthat::expect_equal(out$groups$coverage, 2 / 3)
})

testthat::test_that("an over-reporting residual group floors at zero", {
  # `max(national - admin_sum, 0)`: the reported units already exceed the
  # national total, so the residual pseudo-unit carries nothing while the
  # discrepancy keeps its sign and stays visible.
  out <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(
        national = 250,
        admin_sum = 400,
        basis = "residual",
        n_units = 3L,
        n_units_reporting = 2L
      )
    ),
    .t14_shares()
  )
  testthat::expect_equal(out$groups$residual_target, 0)
  testthat::expect_equal(out$groups$discrepancy, -150)
})

testthat::test_that("a zero national total gives NA fraction, real absolute", {
  out <- reconcile_admin_allocation(
    .t14_allocation(coverage = .t14_coverage(national = 0, admin_sum = 40)),
    .t14_shares()
  )
  testthat::expect_true(is.na(out$groups$discrepancy_frac))
  testthat::expect_equal(out$groups$discrepancy, -40)
  # An unevaluable fraction cannot be breached, so the group is not refused
  # however large the absolute discrepancy is.
  testthat::expect_false(out$groups$beyond_tolerance)
})

testthat::test_that("a shares-only group has no admin sum to compare", {
  # `.alloc_coverage()` reports `admin_sum = 0` for a group where no unit
  # gave an absolute area, because the sum of nothing is zero. Read as a
  # discrepancy that is 100% of the national total, and both tolerances
  # would be breached on every consented shares-only family in the pin.
  # Nothing was reported in hectares, so there is nothing to compare.
  out <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(
        national = 1e6,
        admin_sum = 0,
        basis = "share_normalised"
      )
    ),
    .t14_shares(value = c(NA_real_, NA_real_))
  )
  testthat::expect_true(is.na(out$groups$admin_sum))
  testthat::expect_true(is.na(out$groups$discrepancy))
  testthat::expect_true(is.na(out$groups$discrepancy_frac))
  testthat::expect_false(out$groups$beyond_tolerance)
})

testthat::test_that("a group with no admin row at all reports no indicator", {
  out <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(national = 250, admin_sum = 0, basis = "pattern")
    ),
    admin_shares = NULL
  )
  testthat::expect_true(is.na(out$groups$indicator))
  testthat::expect_true(is.na(out$groups$admin_sum))
  testthat::expect_equal(nrow(out$bridges), 0L)
})

testthat::test_that("a basis with no hectares is not complete coverage", {
  # `coverage_complete` is the refusal gate: `.recon_refuse()` reads only
  # the groups it marks. A pattern group had no unit report at all and a
  # share-normalised group had none report in hectares, so neither has two
  # sides to compare; reading "not residual" as complete would gate them
  # exactly as a group every unit reported in hectares is gated.
  pattern <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(national = 250, admin_sum = 0, basis = "pattern")
    ),
    admin_shares = NULL
  )
  testthat::expect_false(pattern$groups$coverage_complete)
  normalised <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(
        national = 1e6,
        admin_sum = 0,
        basis = "share_normalised"
      )
    ),
    .t14_shares(value = c(NA_real_, NA_real_))
  )
  testthat::expect_false(normalised$groups$coverage_complete)
  # The hectare basis is what the column marks, and nothing else.
  hectares <- reconcile_admin_allocation(.t14_allocation(), .t14_shares())
  testthat::expect_true(hectares$groups$coverage_complete)
})

testthat::test_that("a group mixing indicators says so and is counted", {
  shares <- dplyr::bind_rows(
    .t14_shares(indicator = "area_harvested", value = 135, units = "A1"),
    .t14_shares(indicator = "area_planted_or_sown", value = 90, units = "A2")
  )
  out <- NULL
  testthat::expect_warning(
    out <- reconcile_admin_allocation(.t14_allocation(), shares),
    "more than one area indicator"
  )
  testthat::expect_equal(out$groups$indicator, "mixed")
  testthat::expect_equal(out$groups$n_indicators, 2L)
})

# --- Refusal -----------------------------------------------------------------

testthat::test_that("both tolerances breached under full cover refuses", {
  testthat::expect_error(
    reconcile_admin_allocation(
      .t14_allocation(
        coverage = .t14_coverage(national = 1e6, admin_sum = 5e5)
      ),
      .t14_shares()
    ),
    class = "whep_recon_admin_discrepancy"
  )
})

testthat::test_that("the refusal quotes the worst group, not the mildest", {
  # Two groups breach both tolerances and the message quotes one of them.
  # Quoting the milder would send the reader to the lesser of two
  # problems, and the number they would then go and check is the wrong
  # one. Item 27 is off by 9,000 ha against item 15's 2,000, so the
  # national total the message must carry is 12,000.
  coverage <- dplyr::bind_rows(
    .t14_coverage(national = 3000, admin_sum = 1000),
    .t14_coverage(national = 12000, admin_sum = 3000) |>
      dplyr::mutate(item_prod_code = 27L)
  )
  targets <- dplyr::bind_rows(
    .t14_targets(),
    .t14_targets() |> dplyr::mutate(item_prod_code = 27L)
  )
  testthat::expect_error(
    reconcile_admin_allocation(
      .t14_allocation(coverage = coverage, targets = targets),
      admin_shares = NULL
    ),
    regexp = "12000",
    class = "whep_recon_admin_discrepancy"
  )
})

testthat::test_that("past the fraction but under the floor does not refuse", {
  # 20% of 1000 ha is 200 ha: the relative tolerance is breached and the
  # absolute floor is not, so decision T31(d) reports rather than refuses.
  out <- reconcile_admin_allocation(
    .t14_allocation(coverage = .t14_coverage(national = 1000, admin_sum = 800)),
    .t14_shares()
  )
  testthat::expect_equal(out$groups$discrepancy_frac, 0.2)
  testthat::expect_equal(out$groups$discrepancy, 200)
  testthat::expect_false(out$groups$beyond_tolerance)
})

testthat::test_that("past the floor but under the fraction does not refuse", {
  out <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(national = 1e6, admin_sum = 9.5e5)
    ),
    .t14_shares()
  )
  testthat::expect_equal(out$groups$discrepancy, 5e4)
  testthat::expect_equal(out$groups$discrepancy_frac, 0.05)
  testthat::expect_false(out$groups$beyond_tolerance)
})

testthat::test_that("a discrepancy at the relative tolerance is not past it", {
  # The rule is strict, `|discrepancy_frac| > tolerance_relative`, as the
  # docstring states it. Off by exactly 10% of a million hectares the
  # group is 100,000 ha past the absolute floor, so this boundary alone
  # decides whether the run is refused.
  out <- NULL
  testthat::expect_no_error(
    out <- reconcile_admin_allocation(
      .t14_allocation(
        coverage = .t14_coverage(national = 1e6, admin_sum = 9e5)
      ),
      .t14_shares()
    )
  )
  testthat::expect_true(out$groups$coverage_complete)
  testthat::expect_equal(out$groups$discrepancy_frac, 0.1)
  testthat::expect_equal(out$groups$discrepancy, 1e5)
  testthat::expect_false(out$groups$beyond_tolerance)
})

testthat::test_that("a discrepancy at the absolute floor is not past it", {
  # The sibling boundary: 20% of 5,000 ha is exactly the 1,000 ha floor.
  # The fraction is past its tolerance, so the floor alone decides, and
  # `|discrepancy| > tolerance_absolute` is strict too.
  out <- NULL
  testthat::expect_no_error(
    out <- reconcile_admin_allocation(
      .t14_allocation(
        coverage = .t14_coverage(national = 5000, admin_sum = 4000)
      ),
      .t14_shares()
    )
  )
  testthat::expect_equal(out$groups$discrepancy, 1000)
  testthat::expect_equal(out$groups$discrepancy_frac, 0.2)
  testthat::expect_false(out$groups$beyond_tolerance)
})

testthat::test_that("incomplete coverage never refuses, however large", {
  # The same numbers that refuse above, under partial coverage: the
  # difference is the residual pseudo-unit's own target and is not a
  # discrepancy at all (decision T31(a)). It stays visible as
  # `beyond_tolerance` so the exemption is measured, not hidden.
  out <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(
        national = 1e6,
        admin_sum = 1,
        basis = "residual",
        n_units = 3L,
        n_units_reporting = 1L
      )
    ),
    .t14_shares()
  )
  testthat::expect_true(out$groups$beyond_tolerance)
  testthat::expect_false(out$groups$coverage_complete)
  testthat::expect_equal(out$groups$residual_target, 1e6 - 1)
})

testthat::test_that("the tolerances are arguments, not constants", {
  alloc <- .t14_allocation(
    coverage = .t14_coverage(national = 1e6, admin_sum = 9.5e5)
  )
  # Under the locked 10% this group passes (tested above). Tighten the
  # relative tolerance alone and the same group refuses.
  testthat::expect_error(
    reconcile_admin_allocation(alloc, .t14_shares(), tolerance_relative = 0.01),
    class = "whep_recon_admin_discrepancy"
  )
  # Raise the floor past the discrepancy and it passes again.
  testthat::expect_no_error(
    reconcile_admin_allocation(
      alloc,
      .t14_shares(),
      tolerance_relative = 0.01,
      tolerance_absolute = 1e5
    )
  )
})

# --- The production-implied divergence ---------------------------------------

testthat::test_that("production shares diverge from the shares that bind", {
  # Production never anchors (decision T31(i)), so the information it
  # carries has to stay visible somewhere: area 50/50 against production
  # 75/25 is a unit yielding half again the container mean and one at half.
  shares <- dplyr::bind_rows(
    .t14_shares(value = c(125, 125)),
    .t14_shares(indicator = "production", value = c(300, 100))
  )
  out <- reconcile_admin_allocation(
    .t14_allocation(targets = .t14_targets(share = c(0.5, 0.5))),
    shares
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$production_share, c(0.75, 0.25))
  testthat::expect_equal(units$area_share_renorm, c(0.5, 0.5))
  testthat::expect_equal(units$share_divergence, c(0.25, -0.25))
  testthat::expect_equal(units$implied_yield_ratio, c(1.5, 0.5))
  testthat::expect_equal(units$production_basis, c("value", "value"))
  testthat::expect_equal(out$groups$production_divergence_tvd, 0.25)
  testthat::expect_equal(out$groups$n_units_production, 2L)
})

testthat::test_that("a declared production share is used where no value is", {
  shares <- dplyr::bind_rows(
    .t14_shares(value = c(125, 125)),
    .t14_shares(indicator = "production", value = c(NA_real_, NA_real_)) |>
      dplyr::mutate(share = c(0.9, 0.1))
  )
  out <- reconcile_admin_allocation(
    .t14_allocation(targets = .t14_targets(share = c(0.5, 0.5))),
    shares
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$production_basis, c("declared", "declared"))
  testthat::expect_equal(units$production_share, c(0.9, 0.1))
  testthat::expect_equal(units$implied_yield_ratio, c(1.8, 0.2))
})

testthat::test_that("a measured production value outranks a declared share", {
  # A family shipping BOTH: 300 and 100 tonnes measured, and declared
  # shares of 0.9 and 0.1 that do not agree with them. `production_basis`
  # exists to say which of the two the report read, and reading the
  # declaration over the measurement would make the column a label for a
  # precedence that is not the one in force. The measured 300/400 stands.
  shares <- dplyr::bind_rows(
    .t14_shares(value = c(125, 125)),
    .t14_shares(indicator = "production", value = c(300, 100)) |>
      dplyr::mutate(share = c(0.9, 0.1))
  )
  out <- reconcile_admin_allocation(
    .t14_allocation(targets = .t14_targets(share = c(0.5, 0.5))),
    shares
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$production_basis, c("value", "value"))
  testthat::expect_equal(units$production_share, c(0.75, 0.25))
  testthat::expect_equal(units$share_divergence, c(0.25, -0.25))
  testthat::expect_equal(units$implied_yield_ratio, c(1.5, 0.5))
})

testthat::test_that("zero production values fall back to the declared shares", {
  # A production series that is all zeros, shipped beside declared shares
  # of 0.9 and 0.1. A sum of zero is no measurement: dividing by it would
  # make every share `NaN`, and "value" would then name a basis the report
  # could not read. The declared shares are read instead, and the basis
  # says so.
  shares <- dplyr::bind_rows(
    .t14_shares(value = c(125, 125)),
    .t14_shares(indicator = "production", value = c(0, 0)) |>
      dplyr::mutate(share = c(0.9, 0.1))
  )
  out <- reconcile_admin_allocation(
    .t14_allocation(targets = .t14_targets(share = c(0.5, 0.5))),
    shares
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$production_basis, c("declared", "declared"))
  testthat::expect_equal(units$production_share, c(0.9, 0.1))
  testthat::expect_equal(units$share_divergence, c(0.4, -0.4))
  testthat::expect_equal(out$groups$production_divergence_tvd, 0.4)
})

testthat::test_that("a production row is not read as an area indicator", {
  # The group reports one area indicator and a production series beside
  # it. Counting the production row as an indicator would mark the group
  # `"mixed"` -- claiming hectares of two different area definitions had
  # been added together -- and warn about a resolution failure that never
  # happened.
  shares <- dplyr::bind_rows(
    .t14_shares(value = c(125, 125)),
    .t14_shares(indicator = "production", value = c(300, 100))
  )
  out <- NULL
  testthat::expect_no_warning(
    out <- reconcile_admin_allocation(
      .t14_allocation(targets = .t14_targets(share = c(0.5, 0.5))),
      shares
    )
  )
  testthat::expect_equal(out$groups$indicator, "area_harvested")
  testthat::expect_equal(out$groups$n_indicators, 1L)
})

testthat::test_that("production without an allocated area has no yield ratio", {
  # A unit the area shares put at zero, which the production series says
  # produced two thirds of the crop: the ratio is undefined and must not be
  # invented as `Inf`, while the divergence carries the whole signal.
  shares <- dplyr::bind_rows(
    .t14_shares(value = c(250, 0)),
    .t14_shares(indicator = "production", value = c(100, 200))
  )
  out <- reconcile_admin_allocation(
    .t14_allocation(targets = .t14_targets(share = c(1, 0))),
    shares
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$implied_yield_ratio, c(1 / 3, NA_real_))
  testthat::expect_equal(units$share_divergence, c(-2 / 3, 2 / 3))
})

testthat::test_that("units outside the common set carry no divergence", {
  # Only A1 reports production. Renormalising over a set of one would make
  # its production share 1 and its divergence an artefact of the missing
  # sibling, so the comparison needs at least two common units.
  shares <- dplyr::bind_rows(
    .t14_shares(value = c(125, 125)),
    .t14_shares(indicator = "production", value = c(300, NA_real_))
  )
  out <- reconcile_admin_allocation(
    .t14_allocation(targets = .t14_targets(share = c(0.5, 0.5))),
    shares
  )
  testthat::expect_true(all(is.na(out$units$share_divergence)))
  testthat::expect_equal(out$groups$n_units_production, 1L)
  testthat::expect_true(is.na(out$groups$production_divergence_tvd))
  # `production_basis` names the evidence a reported `production_share`
  # came from. Where no share is reported it must name nothing: a row
  # reading "value" beside an empty share advertises a comparison the
  # report refused to make.
  testthat::expect_true(all(is.na(out$units$production_basis)))
})

testthat::test_that("the area indicators read here are the ones that bind", {
  # A vocabulary copied into a second file drifts from the first. This
  # walks the whole closed vocabulary of `admin_shares_schema()` and
  # asserts the reconciliation's classification agrees, indicator by
  # indicator, with the allocator's own `.alloc_drop_non_area()` -- so a
  # new member of the vocabulary fails here rather than being silently
  # binned by one of the two.
  vocab <- purrr::keep(
    admin_shares_schema()$columns,
    \(col) identical(col$name, "indicator_used")
  )[[1L]]$allowed
  testthat::expect_gt(length(vocab), 2L)
  kept_by_allocator <- purrr::map_lgl(vocab, function(ind) {
    row <- .t14_shares(indicator = ind, value = 1, units = "A1")
    nrow(suppressWarnings(whep:::.alloc_drop_non_area(row))) == 1L
  })
  testthat::expect_equal(
    whep:::.recon_is_area_indicator(vocab),
    kept_by_allocator
  )
})

# --- Interior bridges --------------------------------------------------------

.t14_bridge_shares <- function(observed, carried) {
  dplyr::bind_rows(
    tibble::tibble(year = observed, treatment = "observed"),
    tibble::tibble(year = carried, treatment = "backcast_t0_geometry")
  ) |>
    dplyr::mutate(
      area_code = 1L,
      level_polity_code = "A1",
      level = 1L,
      item_prod_code = 15L,
      indicator_used = "area_harvested",
      value = 1,
      share = NA_real_,
      year = as.integer(year)
    )
}

testthat::test_that("the longest interior bridge is not the longest run", {
  # A ten-year back-cast BEFORE the first observation and a five-year gap
  # between two observations. Both are runs of carried years; only the
  # second is a bridge, and reporting the longer number would say the
  # series was interpolated across a decade it was never observed in.
  out <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_bridge_shares(
      observed = c(1950:1959, 1965:1970),
      carried = 1960:1964
    )
  )
  testthat::expect_equal(nrow(out$bridges), 1L)
  testthat::expect_equal(out$bridges$longest_run, 5L)
  testthat::expect_equal(out$bridges$longest_interior_run, 5L)

  out2 <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_bridge_shares(
      observed = c(1960:1961, 1967:1970),
      carried = c(1950:1959, 1962:1966)
    )
  )
  testthat::expect_equal(out2$bridges$longest_run, 10L)
  testthat::expect_equal(out2$bridges$longest_interior_run, 5L)
  testthat::expect_equal(out2$bridges$interior_run_start, 1962L)
  testthat::expect_equal(out2$bridges$interior_run_end, 1966L)
  testthat::expect_equal(out2$bridges$n_years_carried, 15L)
  testthat::expect_equal(out2$bridges$n_years_observed, 6L)
})

testthat::test_that("a sixty-year bridge is legible, not merely legal", {
  # Decision T31(e) admits a proxy bridge of ANY length. The number is what
  # makes it reviewable.
  out <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_bridge_shares(observed = c(1900, 1961), carried = 1901:1960)
  )
  testthat::expect_equal(out$bridges$longest_interior_run, 60L)
  testthat::expect_equal(out$bridges$interior_run_start, 1901L)
  testthat::expect_equal(out$bridges$interior_run_end, 1960L)
  testthat::expect_equal(
    out$bridges$interior_run_treatment,
    "backcast_t0_geometry"
  )
})

testthat::test_that("a year some unit observed is not a bridged year", {
  # Two units, one back-cast across 1962-1964 and one observed throughout.
  # The series is observed in those years; only the unit is not, and the
  # per-(country, item) bridge the plan asks for must not report a gap the
  # container never had.
  shares <- dplyr::bind_rows(
    .t14_bridge_shares(observed = c(1960:1961, 1965), carried = 1962:1964),
    .t14_bridge_shares(observed = 1960:1965, carried = integer()) |>
      dplyr::mutate(level_polity_code = "A2")
  )
  out <- reconcile_admin_allocation(.t14_allocation(), shares)
  testthat::expect_equal(nrow(out$bridges), 0L)
})

testthat::test_that("a run carried by two units counts years, not rows", {
  # Both units back-cast across 1961-1963 between the same observations.
  # The series was carried for three years, not six. Every other bridge
  # fixture here has one unit, where a count of rows and a count of years
  # agree; a real shares table has many units per container, and a per-row
  # count would inflate every bridge by the unit count without a fixture
  # noticing.
  shares <- dplyr::bind_rows(
    .t14_bridge_shares(observed = c(1960L, 1964L), carried = 1961:1963),
    .t14_bridge_shares(observed = c(1960L, 1964L), carried = 1961:1963) |>
      dplyr::mutate(level_polity_code = "A2")
  )
  out <- reconcile_admin_allocation(.t14_allocation(), shares)
  testthat::expect_equal(nrow(out$bridges), 1L)
  testthat::expect_equal(out$bridges$n_years_carried, 3L)
  testthat::expect_equal(out$bridges$longest_run, 3L)
  testthat::expect_equal(out$bridges$longest_interior_run, 3L)
  testthat::expect_equal(out$bridges$interior_run_start, 1961L)
  testthat::expect_equal(out$bridges$interior_run_end, 1963L)
  testthat::expect_equal(out$bridges$n_years_observed, 2L)
})

testthat::test_that("an unfilled year is carried and labelled as such", {
  shares <- .t14_bridge_shares(observed = c(1960, 1964), carried = 1961:1963) |>
    dplyr::mutate(
      treatment = dplyr::if_else(year == 1962L, NA_character_, treatment)
    )
  out <- reconcile_admin_allocation(.t14_allocation(), shares)
  testthat::expect_equal(out$bridges$longest_interior_run, 3L)
  testthat::expect_equal(
    out$bridges$interior_run_treatment,
    "<NA>|backcast_t0_geometry"
  )
})

testthat::test_that("a leading carried run is no bridge, and counts zero", {
  # A pre-seam back-cast and nothing else: five carried years before the
  # first observation. The docstring's convention is that no interior
  # bridge is 0, not NA -- NA would read as "not evaluated" and hide the
  # one series shape the length is meant to distinguish, while the run
  # itself stays visible in `longest_run`.
  out <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_bridge_shares(observed = 1960:1961, carried = 1955:1959)
  )
  testthat::expect_equal(nrow(out$bridges), 1L)
  testthat::expect_equal(out$bridges$longest_run, 5L)
  testthat::expect_equal(out$bridges$longest_interior_run, 0L)
  testthat::expect_false(is.na(out$bridges$longest_interior_run))
  testthat::expect_true(is.na(out$bridges$interior_run_start))
  testthat::expect_equal(out$bridges$n_years_carried, 5L)
  testthat::expect_equal(out$bridges$n_years_observed, 2L)
})

testthat::test_that("a production row does not observe a carried year", {
  # The series is an AREA series. A production row reported in the very
  # years the area series was carried across would, if it were read as an
  # area observation, erase the bridge entirely.
  shares <- dplyr::bind_rows(
    .t14_bridge_shares(observed = c(1960L, 1964L), carried = 1961:1963),
    .t14_bridge_shares(observed = 1961:1963, carried = integer()) |>
      dplyr::mutate(indicator_used = "production")
  )
  out <- NULL
  testthat::expect_no_warning(
    out <- reconcile_admin_allocation(.t14_allocation(), shares)
  )
  testthat::expect_equal(nrow(out$bridges), 1L)
  testthat::expect_equal(out$bridges$longest_interior_run, 3L)
  testthat::expect_equal(out$bridges$interior_run_start, 1961L)
  testthat::expect_equal(out$bridges$interior_run_end, 1963L)
})

testthat::test_that("shares with no treatment column report no bridges", {
  shares <- dplyr::select(.t14_shares(), -"treatment")
  out <- NULL
  testthat::expect_message(
    out <- reconcile_admin_allocation(.t14_allocation(), shares),
    "treatment"
  )
  testthat::expect_equal(nrow(out$bridges), 0L)
})

# --- The unit companion ------------------------------------------------------

testthat::test_that("the irrigation floor is counted per unit and per year", {
  targets <- dplyr::bind_rows(
    .t14_targets(clipped = c(12, 0)),
    .t14_targets(clipped = c(3, 0)) |>
      dplyr::mutate(item_prod_code = 27L)
  )
  out <- reconcile_admin_allocation(
    .t14_allocation(targets = targets),
    .t14_shares()
  )
  units <- dplyr::arrange(out$units, level_polity_code, item_prod_code)
  testthat::expect_equal(units$floor_binding, c(TRUE, TRUE, FALSE, FALSE))
  testthat::expect_equal(units$floor_binding_ha, c(12, 3, 0, 0))
  # Per unit-year: both of A1's items bound the floor, neither of A2's.
  testthat::expect_equal(units$n_floor_binding, c(2L, 2L, 0L, 0L))
})

testthat::test_that("the implied cropping intensity needs a stated extent", {
  # No extent supplied: the intensity is not evaluable and is NA, rather
  # than being computed against an invented denominator.
  out <- reconcile_admin_allocation(.t14_allocation(), .t14_shares())
  testthat::expect_true(all(is.na(out$units$cropping_intensity)))
  testthat::expect_true(all(is.na(out$units$intensity_exceeds_mc)))
})

testthat::test_that("the implied cropping intensity is flagged past the mc", {
  targets <- dplyr::bind_rows(
    .t14_targets(share = c(0.6, 0.4)),
    .t14_targets(share = c(0.6, 0.4)) |>
      dplyr::mutate(item_prod_code = 27L)
  )
  extent <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    level_polity_code = c("A1", "A2"),
    cropland_ha = c(100, 500)
  )
  out <- reconcile_admin_allocation(
    .t14_allocation(targets = targets),
    .t14_shares(),
    intensity = list(
      unit_cropland = extent,
      mc_national = tibble::tibble(
        year = 2000L,
        area_code = 1L,
        mc_factor = 1.5
      )
    )
  )
  units <- dplyr::arrange(out$units, level_polity_code, item_prod_code)
  # A1 sows 2 x 150 ha on 100 ha of cropland; A2 sows 2 x 100 on 500.
  testthat::expect_equal(units$sown_ha, c(300, 300, 200, 200))
  testthat::expect_equal(units$cropping_intensity, c(3, 3, 0.4, 0.4))
  testthat::expect_equal(
    units$intensity_exceeds_mc,
    c(TRUE, TRUE, FALSE, FALSE)
  )
  testthat::expect_equal(units$mc_factor_national, rep(1.5, 4))
})

testthat::test_that("a single multicropping factor may be given as a number", {
  out <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_shares(),
    intensity = list(
      unit_cropland = tibble::tibble(
        year = 2000L,
        area_code = 1L,
        level_polity_code = c("A1", "A2"),
        cropland_ha = c(100, 500)
      ),
      mc_national = 1
    )
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$cropping_intensity, c(1.5, 0.2))
  testthat::expect_equal(units$intensity_exceeds_mc, c(TRUE, FALSE))
})

testthat::test_that("an unknown intensity key is refused, not ignored", {
  testthat::expect_error(
    reconcile_admin_allocation(
      .t14_allocation(),
      .t14_shares(),
      intensity = list(unit_cropland_ha = tibble::tibble())
    ),
    class = "whep_recon_unknown_key"
  )
})

testthat::test_that("an unnamed intensity list is refused, not positional", {
  # `list(1)` has no names, so the keys cannot be told apart and the one
  # number would have to be guessed into a slot. Silently taking the
  # defaults instead would report every intensity as NA while the caller
  # believed a factor had been supplied.
  testthat::expect_error(
    reconcile_admin_allocation(
      .t14_allocation(),
      .t14_shares(),
      intensity = list(1)
    ),
    class = "whep_recon_bad_intensity"
  )
  testthat::expect_error(
    reconcile_admin_allocation(
      .t14_allocation(),
      .t14_shares(),
      intensity = "mc_national"
    ),
    class = "whep_recon_bad_intensity"
  )
})

testthat::test_that("a multicropping factor is one number or a table", {
  # The factor is a ceiling a unit is judged against, so an ambiguous one
  # is refused rather than recycled: `c(1, 2)` would silently flag the
  # units on alternating rows.
  testthat::expect_error(
    reconcile_admin_allocation(
      .t14_allocation(),
      .t14_shares(),
      intensity = list(mc_national = c(1, 2))
    ),
    class = "whep_recon_bad_mc"
  )
  testthat::expect_error(
    reconcile_admin_allocation(
      .t14_allocation(),
      .t14_shares(),
      intensity = list(mc_national = NA_real_)
    ),
    class = "whep_recon_bad_mc"
  )
  testthat::expect_error(
    reconcile_admin_allocation(
      .t14_allocation(),
      .t14_shares(),
      intensity = list(mc_national = "1.5")
    ),
    class = "whep_recon_bad_mc"
  )
})

testthat::test_that("an intensity at the multicropping factor is not over", {
  # The flag is `>`, not `>=`: a unit sowing exactly the ceiling has not
  # exceeded it, and `.apply_capacity_constraint()` would not have
  # redistributed a hectare of it.
  out <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_shares(),
    intensity = list(
      unit_cropland = tibble::tibble(
        year = 2000L,
        area_code = 1L,
        level_polity_code = c("A1", "A2"),
        cropland_ha = c(100, 50)
      ),
      mc_national = 1.5
    )
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  # A1 sows 150 ha on 100 ha of cropland, exactly 1.5; A2 sows 100 on 50.
  testthat::expect_equal(units$cropping_intensity, c(1.5, 2))
  testthat::expect_equal(units$intensity_exceeds_mc, c(FALSE, TRUE))
})

testthat::test_that("the unit breach is reported at both mc factors", {
  breach <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    level_polity_code = c("A1", "A1"),
    item_prod_code = 15L,
    mc_basis = c("national", "unit"),
    in_force = c(FALSE, TRUE),
    over_ha = c(50, 12)
  )
  out <- reconcile_admin_allocation(
    .t14_allocation(breach = breach),
    .t14_shares()
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$breach_national_ha, c(50, 0))
  testthat::expect_equal(units$breach_unit_ha, c(12, 0))
  testthat::expect_equal(units$breach_in_force_basis, c("unit", "unit"))
})

testthat::test_that("a level-0 row has no unit factor, so its breach is NA", {
  # Zero would claim the unit basis was scored and found clean. It does not
  # exist: `.capacity_bases()` builds it only where a granted depth does.
  out <- reconcile_admin_allocation(
    .t14_allocation(
      targets = .t14_targets(
        share = 1,
        units = NA_character_
      )[1L, ]
    ),
    .t14_shares()
  )
  testthat::expect_equal(out$units$breach_national_ha, 0)
  testthat::expect_true(is.na(out$units$breach_unit_ha))
})

testthat::test_that("an empty breach at a granted depth is zero, not NA", {
  out <- reconcile_admin_allocation(.t14_allocation(), .t14_shares())
  testthat::expect_equal(out$units$breach_unit_ha, c(0, 0))
  testthat::expect_equal(out$units$breach_national_ha, c(0, 0))
  testthat::expect_true(all(is.na(out$units$breach_in_force_basis)))
})

# --- Input contract ----------------------------------------------------------

testthat::test_that("a report needs the tables the allocator returns", {
  testthat::expect_error(
    reconcile_admin_allocation(list(targets = .t14_targets())),
    class = "whep_recon_missing_table"
  )
  testthat::expect_error(
    reconcile_admin_allocation(
      .t14_allocation(coverage = dplyr::select(.t14_coverage(), -"admin_sum"))
    ),
    "admin_sum"
  )
})

# --- The land the ceiling uses -----------------------------------------------

testthat::test_that("the unit extent weights each cell by its own fraction", {
  layer <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
    0.25, 50.25,         1L,               "A1",     1L,             1.0,
    0.75, 50.25,         1L,               "A1",     1L,             0.25,
    0.75, 50.25,         1L,               "A2",     1L,             0.75
  )
  cropland <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(100, 400)
  )
  out <- dplyr::arrange(
    unit_cropland_extent(layer, cropland),
    level_polity_code
  )
  testthat::expect_equal(out$cropland_ha, c(200, 300))
  testthat::expect_equal(out$n_cells, c(2L, 1L))
  testthat::expect_equal(out$year, c(2000L, 2000L))
  # The physical cell is not double-counted: the two units' extents in the
  # shared cell add up to the cell's own cropland.
  testthat::expect_equal(sum(out$cropland_ha), 100 + 400)
})

testthat::test_that("a level-0 layer still has a container extent", {
  layer <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    area_code = 1L,
    cell_area_frac = c(1, 0.5)
  )
  cropland <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(100, 400)
  )
  out <- unit_cropland_extent(layer, cropland)
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_true(is.na(out$level_polity_code))
  testthat::expect_equal(out$cropland_ha, 300)
})

testthat::test_that("a layer cell the cropland does not cover is not land", {
  # The cropland raster covers one of the layer's three cells. A unit with
  # no covered cell has an UNKNOWN extent, not an extent of zero, and a
  # covered unit's `n_cells` counts the cells that carried cropland -- so
  # the intensity denominator and the count beside it describe the same
  # cells. Carrying the uncovered cells through would report A2 at 0 ha,
  # which divides into an infinite cropping intensity.
  layer <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
    0.25, 50.25,         1L,               "A1",     1L,               1,
    0.75, 50.25,         1L,               "A1",     1L,               1,
    1.25, 50.25,         1L,               "A2",     1L,               1
  )
  cropland <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    cropland_ha = 100
  )
  out <- unit_cropland_extent(layer, cropland)
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$level_polity_code, "A1")
  testthat::expect_equal(out$n_cells, 1L)
  testthat::expect_equal(out$cropland_ha, 100)
  testthat::expect_false("A2" %in% out$level_polity_code)
})

testthat::test_that("the unit extent follows the layer's validity years", {
  layer <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
    ~valid_from, ~valid_to,
    0.25, 50.25, 1L, "A1", 1L, 1, 1900L, 1950L,
    0.25, 50.25, 1L, "A2", 1L, 1, 1950L, 2100L
  )
  cropland <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = c(1940L, 2000L),
    cropland_ha = c(100, 400)
  )
  out <- dplyr::arrange(unit_cropland_extent(layer, cropland), year)
  testthat::expect_equal(out$level_polity_code, c("A1", "A2"))
  testthat::expect_equal(out$cropland_ha, c(100, 400))
})

# --- The common set is the denominator, on both sides ------------------------

testthat::test_that("the area share is renormalised over the common set", {
  # A1 and A2 report production and A3 does not, so the common set is a
  # strict subset of the group and the binding area shares over it sum to
  # 0.8, not 1. Comparing a production share taken over two units with an
  # area share taken over three would read the difference in denominator as
  # a divergence in shape.
  out <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(
        national = 250,
        admin_sum = 250,
        n_units = 3L,
        n_units_reporting = 3L
      ),
      targets = .t14_targets(
        share = c(0.5, 0.3, 0.2),
        units = c("A1", "A2", "A3")
      )
    ),
    dplyr::bind_rows(
      .t14_shares(value = c(125, 75, 50), units = c("A1", "A2", "A3")),
      .t14_shares(indicator = "production", value = c(300, 100))
    )
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  # 0.5 / 0.8 and 0.3 / 0.8 -- not the raw 0.5 and 0.3 the allocator used.
  testthat::expect_equal(units$area_share_renorm, c(0.625, 0.375, NA_real_))
  testthat::expect_equal(units$production_share, c(0.75, 0.25, NA_real_))
  # Both sides sum to one over the common set: that is what makes them
  # comparable, and the raw shares would sum to 0.8.
  testthat::expect_equal(sum(units$area_share_renorm, na.rm = TRUE), 1)
  testthat::expect_equal(units$share_divergence, c(0.125, -0.125, NA_real_))
  testthat::expect_equal(units$implied_yield_ratio, c(1.2, 2 / 3, NA_real_))
  testthat::expect_equal(out$groups$production_divergence_tvd, 0.125)
  testthat::expect_equal(out$groups$n_units_production, 2L)
})

testthat::test_that("a declared production share is renormalised too", {
  # The same strict subset on the other side: a consented shares-only
  # family declares production shares for two of three units, so they sum
  # to 0.9. Read raw, that 0.9 would be compared with an area share
  # renormalised to 1 and every unit would look short.
  out <- reconcile_admin_allocation(
    .t14_allocation(
      coverage = .t14_coverage(
        national = 250,
        admin_sum = 250,
        n_units = 3L,
        n_units_reporting = 3L
      ),
      targets = .t14_targets(
        share = c(0.5, 0.3, 0.2),
        units = c("A1", "A2", "A3")
      )
    ),
    dplyr::bind_rows(
      .t14_shares(value = c(125, 75, 50), units = c("A1", "A2", "A3")),
      .t14_shares(indicator = "production", value = c(NA_real_, NA_real_)) |>
        dplyr::mutate(share = c(0.6, 0.3))
    )
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(
    units$production_basis,
    c("declared", "declared", NA_character_)
  )
  testthat::expect_equal(units$production_share, c(2 / 3, 1 / 3, NA_real_))
  testthat::expect_equal(sum(units$production_share, na.rm = TRUE), 1)
  testthat::expect_equal(units$area_share_renorm, c(0.625, 0.375, NA_real_))
  testthat::expect_equal(
    units$implied_yield_ratio,
    c((2 / 3) / 0.625, (1 / 3) / 0.375, NA_real_)
  )
})

testthat::test_that("an all-zero area shape supports no comparison", {
  # Every unit's binding share is zero, so the common set's area
  # denominator is zero and the renormalised share would be `NaN` -- a
  # value the evidence never carried. Neither side is reported.
  out <- reconcile_admin_allocation(
    .t14_allocation(targets = .t14_targets(share = c(0, 0))),
    dplyr::bind_rows(
      .t14_shares(value = c(0, 0)),
      .t14_shares(indicator = "production", value = c(300, 100))
    )
  )
  testthat::expect_true(all(is.na(out$units$production_share)))
  testthat::expect_true(all(is.na(out$units$area_share_renorm)))
  testthat::expect_false(any(is.nan(out$units$area_share_renorm)))
  testthat::expect_true(is.na(out$groups$production_divergence_tvd))
  # The production values are real and would carry a basis of their own.
  # Nothing is reported from them here, so nothing names their source.
  testthat::expect_true(all(is.na(out$units$production_basis)))
})

testthat::test_that("a unit with no cropland has no intensity, not Inf", {
  # Dividing a sown area by an extent of zero is `Inf`, which would read as
  # the most over-cropped unit in the run rather than as an unmeasured one.
  out <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_shares(),
    intensity = list(
      unit_cropland = tibble::tibble(
        year = 2000L,
        area_code = 1L,
        level_polity_code = c("A1", "A2"),
        cropland_ha = c(0, 500)
      ),
      mc_national = 1
    )
  )
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$cropping_intensity, c(NA_real_, 0.2))
  testthat::expect_equal(units$intensity_exceeds_mc, c(NA, FALSE))
})

testthat::test_that("the interior bridge reported is the longest one", {
  # Two interior runs, the shorter one first. Reporting the first would
  # understate the longest stretch the series was carried across.
  out <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_bridge_shares(
      observed = c(1950L, 1953L, 1959L),
      carried = c(1951:1952, 1954:1958)
    )
  )
  testthat::expect_equal(out$bridges$longest_interior_run, 5L)
  testthat::expect_equal(out$bridges$interior_run_start, 1954L)
  testthat::expect_equal(out$bridges$interior_run_end, 1958L)
  testthat::expect_equal(out$bridges$n_years_carried, 7L)
})

# --- Two bases in force at once ----------------------------------------------

testthat::test_that("two bases in force at once is refused as an answer", {
  # Unreachable from today's engine -- `.apply_capacity_constraint()` marks
  # one basis -- but the column encodes a claim about the run, and a stored
  # breach table is a valid input. Naming one of the two would attribute
  # every unit's judgement to a ceiling half of them were not judged
  # against.
  breach <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    level_polity_code = "A1",
    item_prod_code = 15L,
    mc_basis = c("national", "unit"),
    in_force = c(TRUE, TRUE),
    over_ha = c(50, 12)
  )
  out <- NULL
  testthat::expect_warning(
    out <- reconcile_admin_allocation(
      .t14_allocation(breach = breach),
      .t14_shares()
    ),
    class = "whep_recon_in_force_ambiguous"
  )
  testthat::expect_true(all(is.na(out$units$breach_in_force_basis)))
  # The breach hectares themselves still read back at both bases.
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$breach_national_ha, c(50, 0))
  testthat::expect_equal(units$breach_unit_ha, c(12, 0))
})

testthat::test_that("no basis in force is unknown, and says nothing", {
  breach <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    level_polity_code = "A1",
    item_prod_code = 15L,
    mc_basis = "national",
    in_force = FALSE,
    over_ha = 50
  )
  out <- NULL
  testthat::expect_no_warning(
    out <- reconcile_admin_allocation(
      .t14_allocation(breach = breach),
      .t14_shares()
    )
  )
  testthat::expect_true(all(is.na(out$units$breach_in_force_basis)))
})

testthat::test_that("an unmarked in-force flag names no basis either", {
  # A stored breach table whose `in_force` was never filled in. An
  # unmarked row is not a marked one: reading it as in force would name a
  # ceiling the run was never said to have used, and the column claims
  # exactly that the redistribution ran against it.
  breach <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    level_polity_code = "A1",
    item_prod_code = 15L,
    mc_basis = "national",
    in_force = NA,
    over_ha = 50
  )
  out <- NULL
  testthat::expect_no_warning(
    out <- reconcile_admin_allocation(
      .t14_allocation(breach = breach),
      .t14_shares()
    )
  )
  testthat::expect_true(all(is.na(out$units$breach_in_force_basis)))
  # The hectares themselves are still read back: only the claim about
  # which ceiling was in force is withheld.
  units <- dplyr::arrange(out$units, level_polity_code)
  testthat::expect_equal(units$breach_national_ha, c(50, 0))
})

# --- Shares the allocation never saw -----------------------------------------

testthat::test_that("shares matching no allocation group say so", {
  # An all-NA report is what a run carrying no admin evidence looks like,
  # so a key mismatch that produces one is invisible: a real run has
  # NA-indicator groups wherever the basis is pattern.
  out <- NULL
  testthat::expect_warning(
    out <- reconcile_admin_allocation(
      .t14_allocation(),
      dplyr::mutate(.t14_shares(), area_code = 999L)
    ),
    class = "whep_recon_shares_unmatched"
  )
  testthat::expect_true(is.na(out$groups$indicator))
  testthat::expect_equal(nrow(out$bridges), 0L)
})

testthat::test_that("a partial key match reports how much matched", {
  shares <- dplyr::bind_rows(
    .t14_shares(),
    dplyr::mutate(.t14_shares(), area_code = 999L)
  )
  testthat::expect_warning(
    reconcile_admin_allocation(.t14_allocation(), shares),
    "2 of 4",
    class = "whep_recon_shares_partial"
  )
})

testthat::test_that("shares carrying pre-allocation years are not a mismatch", {
  # The key is (container, item), never the year: a shares table
  # legitimately carries the back-cast years the allocation never ran, and
  # the bridge report is about exactly those.
  testthat::expect_no_warning(
    reconcile_admin_allocation(
      .t14_allocation(),
      .t14_bridge_shares(observed = c(1900L, 1961L), carried = 1901:1960)
    )
  )
})

# --- The reported shape ------------------------------------------------------

testthat::test_that("the three tables report a locked column order", {
  # A report is read by a person and diffed against a stored one. Order is
  # part of what it says: the measure sits beside the denominator it was
  # taken over, the production block sits together, and the breach columns
  # end the unit row. A column that moves rewrites every stored report
  # without changing a number in it, so the order is pinned here and not
  # left to whichever `select()` ran last.
  out <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_shares(),
    intensity = list(
      unit_cropland = tibble::tibble(
        year = 2000L,
        area_code = 1L,
        level_polity_code = c("A1", "A2"),
        cropland_ha = c(100, 500)
      ),
      mc_national = 1
    )
  )
  testthat::expect_equal(
    names(out$groups),
    c(
      "year",
      "polity_code",
      "item_prod_code",
      "indicator",
      "n_indicators",
      "national_total",
      "admin_sum",
      "n_units_reporting",
      "n_units_valid",
      "coverage",
      "coverage_complete",
      "basis",
      "residual_target",
      "discrepancy",
      "discrepancy_frac",
      "beyond_tolerance",
      "n_units_production",
      "production_divergence_tvd"
    )
  )
  testthat::expect_equal(
    names(out$units),
    c(
      "year",
      "polity_code",
      "level_polity_code",
      "item_prod_code",
      "method_crop_alloc",
      "target_ha",
      "area_share",
      "area_share_renorm",
      "production_share",
      "production_basis",
      "share_divergence",
      "implied_yield_ratio",
      "floor_binding",
      "floor_binding_ha",
      "n_floor_binding",
      "sown_ha",
      "cropland_ha",
      "cropping_intensity",
      "mc_factor_national",
      "intensity_exceeds_mc",
      "breach_national_ha",
      "breach_unit_ha",
      "breach_in_force_basis"
    )
  )
  bridges <- reconcile_admin_allocation(
    .t14_allocation(),
    .t14_bridge_shares(observed = c(1960L, 1964L), carried = 1961:1963)
  )$bridges
  testthat::expect_equal(
    names(bridges),
    c(
      "polity_code",
      "item_prod_code",
      "n_years_observed",
      "n_years_carried",
      "longest_run",
      "longest_interior_run",
      "interior_run_start",
      "interior_run_end",
      "interior_run_treatment"
    )
  )
})

# --- End to end, through the allocator ---------------------------------------

testthat::test_that("a fabricated discrepancy surfaces and moves no total", {
  # THE MACHINE CRITERION (plan T14). The units report 225 ha where the
  # national total is 250 -- a fabricated 10% discrepancy. It must appear
  # in the report, and the allocation must still place exactly 250 ha,
  # because the national total binds and the shares only set the shape.
  layer <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
    0.25, 50.25,         1L,               "A1",     1L,               1,
    0.75, 50.25,         1L,               "A2",     1L,               1
  )
  patterns <- tibble::tribble(
    ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25,             15L,               0.5,
    0.75, 50.25,             15L,               0.5
  )
  cropland <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = 10000
  )
  national <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    item_prod_code = 15L,
    harvested_area_ha = 250
  )
  shares <- .t14_shares(value = c(135, 90))
  out <- allocate_level_crops(national, patterns, cropland, layer, shares)
  report <- reconcile_admin_allocation(out, shares)

  testthat::expect_equal(report$groups$admin_sum, 225)
  testthat::expect_equal(report$groups$discrepancy, 25)
  testthat::expect_equal(report$groups$discrepancy_frac, 0.1)
  testthat::expect_true(report$groups$coverage_complete)

  allocated <- sum(out$allocation$rainfed_ha + out$allocation$irrigated_ha)
  testthat::expect_equal(allocated, 250, tolerance = 1e-9)
  testthat::expect_equal(report$groups$national_total, 250)
  # The shape is the reported one, rescaled onto the binding total.
  units <- dplyr::arrange(report$units, level_polity_code)
  testthat::expect_equal(units$target_ha, c(150, 100), tolerance = 1e-9)
  testthat::expect_equal(units$area_share, c(0.6, 0.4), tolerance = 1e-9)
})

testthat::test_that("the allocator's own breach table reads back per unit", {
  # Consumes the table `allocate_level_crops()` returns; the warning text
  # it also emits is never parsed.
  layer <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~level_polity_code, ~level, ~cell_area_frac,
    0.25, 50.25,         1L,               "A1",     1L,               1,
    0.75, 50.25,         1L,               "A2",     1L,               1
  )
  patterns <- tibble::tribble(
    ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25,             15L,               0.5,
    0.75, 50.25,             15L,               0.5
  )
  cropland <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(100, 1000)
  )
  national <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    item_prod_code = 15L,
    harvested_area_ha = 250
  )
  shares <- .t14_shares(value = c(150, 100))
  out <- NULL
  testthat::expect_warning(
    out <- allocate_level_crops(
      national,
      patterns,
      cropland,
      layer,
      shares,
      config = list(mc_factor = "national")
    ),
    "50 ha over"
  )
  report <- reconcile_admin_allocation(out, shares)
  units <- dplyr::arrange(report$units, level_polity_code)
  testthat::expect_equal(units$breach_national_ha, c(50, 0), tolerance = 1e-6)
  testthat::expect_equal(units$breach_in_force_basis, c("national", "national"))
  # The reported share bound: the breach was measured, not rescaled away.
  testthat::expect_equal(units$target_ha, c(150, 100), tolerance = 1e-9)
})

# --- Native polity_code execution and parity (Policy 11, #1674) --------------

testthat::test_that("reconcile_admin_allocation runs natively on polity_code with parity", {
  legacy_breach <- tibble::tibble(
    year = 2000L,
    area_code = 203L,
    level_polity_code = c("ES-1", "ES-1"),
    item_prod_code = 15L,
    mc_basis = c("national", "unit"),
    in_force = c(FALSE, TRUE),
    over_ha = c(25, 10)
  )
  legacy_alloc <- list(
    coverage = .t14_coverage(national = 250, admin_sum = 225) |>
      dplyr::mutate(area_code = 203L),
    targets = .t14_targets(
      share = c(0.6, 0.4),
      units = c("ES-1", "ES-2"),
      clipped = c(5, 0)
    ) |>
      dplyr::mutate(area_code = 203L),
    breach = legacy_breach
  )
  legacy_shares <- dplyr::bind_rows(
    .t14_shares(value = c(135, 90), units = c("ES-1", "ES-2")) |>
      dplyr::mutate(area_code = 203L),
    .t14_shares(
      indicator = "production",
      value = c(300, 100),
      units = c("ES-1", "ES-2")
    ) |>
      dplyr::mutate(area_code = 203L),
    .t14_bridge_shares(observed = c(1995L, 1999L), carried = 1996:1998) |>
      dplyr::mutate(area_code = 203L, level_polity_code = "ES-1")
  )
  legacy_intensity <- list(
    unit_cropland = tibble::tibble(
      year = 2000L,
      area_code = 203L,
      level_polity_code = c("ES-1", "ES-2"),
      cropland_ha = c(100, 200)
    ),
    mc_national = tibble::tibble(
      year = 2000L,
      area_code = 203L,
      mc_factor = 1.4
    )
  )

  to_polity <- function(tbl) {
    tbl |>
      dplyr::mutate(polity_code = "ESP-1800-2025") |>
      dplyr::select(-"area_code")
  }
  polity_alloc <- purrr::map(legacy_alloc, to_polity)
  polity_shares <- to_polity(legacy_shares)
  polity_intensity <- purrr::map(legacy_intensity, to_polity)

  out_polity <- reconcile_admin_allocation(
    polity_alloc,
    polity_shares,
    intensity = polity_intensity
  )
  out_legacy <- reconcile_admin_allocation(
    legacy_alloc,
    legacy_shares,
    intensity = legacy_intensity
  )

  testthat::expect_false("area_code" %in% names(out_polity$groups))
  testthat::expect_false("area_code" %in% names(out_polity$units))
  testthat::expect_false("area_code" %in% names(out_polity$bridges))
  testthat::expect_identical(out_polity$groups$polity_code, "ESP-1800-2025")
  testthat::expect_identical(out_polity, out_legacy)

  # Share conservation per (year, polity_code, item_prod_code).
  share_sums <- out_polity$units |>
    dplyr::summarise(
      area_sum = sum(area_share),
      renorm_sum = sum(area_share_renorm, na.rm = TRUE),
      prod_sum = sum(production_share, na.rm = TRUE),
      .by = c("year", "polity_code", "item_prod_code")
    )
  testthat::expect_equal(share_sums$area_sum, 1, tolerance = 1e-12)
  testthat::expect_equal(share_sums$renorm_sum, 1, tolerance = 1e-12)
  testthat::expect_equal(share_sums$prod_sum, 1, tolerance = 1e-12)
})

testthat::test_that("unit_cropland_extent runs natively on polity_code with parity", {
  layer_polity <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~level_polity_code, ~level, ~cell_area_frac,
    0.25, 50.25, "ESP-1800-2025", "ES-1", 1L, 1.0,
    0.75, 50.25, "ESP-1800-2025", "ES-1", 1L, 0.25,
    0.75, 50.25, "ESP-1800-2025", "ES-2", 1L, 0.75
  )
  layer_legacy <- layer_polity |>
    dplyr::mutate(area_code = 203L) |>
    dplyr::select(-"polity_code")
  cropland <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    year = 2000L,
    cropland_ha = c(100, 400)
  )

  out_polity <- dplyr::arrange(
    unit_cropland_extent(layer_polity, cropland),
    level_polity_code
  )
  out_legacy <- dplyr::arrange(
    unit_cropland_extent(layer_legacy, cropland),
    level_polity_code
  )

  testthat::expect_false("area_code" %in% names(out_polity))
  testthat::expect_identical(
    unique(out_polity$polity_code),
    "ESP-1800-2025"
  )
  testthat::expect_identical(out_polity, out_legacy)
  testthat::expect_equal(sum(out_polity$cropland_ha), 500)
})

testthat::test_that("reconcile_admin_allocation aborts when territorial key is absent", {
  bad_alloc <- .t14_allocation(
    coverage = dplyr::select(.t14_coverage(), -"area_code")
  )
  testthat::expect_error(
    reconcile_admin_allocation(bad_alloc),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that("unit_cropland_extent handles multi-breakpoint intervals and restricted provenance", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  layer <- tibble::tibble(
    lon = c(0.25, 0.25, 0.25),
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    level_polity_code = c("U1", "U2", "U3"),
    level = 1L,
    cell_area_frac = c(0.5, 0.75, 1.0),
    start_year = c(1980L, 1990L, 2000L),
    end_year = c(1990L, 2000L, 2010L)
  )
  cropland <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = c(1989L, 1990L, 1999L, 2000L),
    cropland_ha = c(100, 100, 100, 100)
  )
  out <- whep::unit_cropland_extent(layer, cropland)
  testthat::expect_null(attr(out, ".internal.selfref"))
  testthat::expect_equal(out$year, c(1989L, 1990L, 1999L, 2000L))
  testthat::expect_equal(out$level_polity_code, c("U1", "U2", "U2", "U3"))
  testthat::expect_equal(out$cropland_ha, c(50, 75, 75, 100))

  out_res <- whep::unit_cropland_extent(layer, mark_res(cropland))
  testthat::expect_null(attr(out_res, ".internal.selfref"))
  testthat::expect_equal(whep::whep_data_access(out_res), "restricted")
})

testthat::test_that("reconcile_admin_allocation preserves restricted provenance and counts 3 mixed indicators", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  alloc <- .t14_allocation()
  alloc$coverage <- mark_res(alloc$coverage)
  alloc$targets <- mark_res(alloc$targets)
  shares <- tibble::tibble(
    year = 2000L,
    area_code = 1L,
    level_polity_code = c("U1", "U2", "U3"),
    item_prod_code = 15L,
    indicator_used = c(
      "area_harvested",
      "area_planted_or_sown",
      "area_cultivated"
    ),
    value = c(60, 40, 20),
    treatment = "observed"
  )
  out <- NULL
  testthat::expect_warning(
    out <- whep::reconcile_admin_allocation(
      alloc,
      admin_shares = mark_res(shares)
    ),
    "more than one"
  )
  testthat::expect_equal(out$groups$n_indicators, 3L)
  testthat::expect_equal(out$groups$indicator, "mixed")
  for (nm in c("groups", "units", "bridges")) {
    testthat::expect_null(attr(out[[nm]], ".internal.selfref"))
    testthat::expect_equal(whep::whep_data_access(out[[nm]]), "restricted")
  }
})

# --- Offline invariants, edge cases, data.table parity, and provenance -------

.t14_polity_alloc <- function(
  coverage = NULL,
  targets = NULL,
  breach = NULL
) {
  if (is.null(coverage)) {
    coverage <- tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~n_units, ~n_units_reporting,
      ~coverage, ~basis,             ~national_total_ha, ~admin_sum,
      2000L, "ESP-1800-2025", 15L,             3L,       3L,
      1.0,       "admin_sum",        300,                285,
      2000L, "ESP-1800-2025", 27L,             3L,       2L,
      2 / 3,     "residual",         200,                120,
      2001L, "FRA-1871-2025", 15L,             2L,       0L,
      0.0,       "pattern",          500,                0,
      2001L, "FRA-1871-2025", 27L,             2L,       2L,
      1.0,       "share_normalised", 400,                0
    )
  }
  if (is.null(targets)) {
    targets <- tibble::tribble(
      ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~share,
      ~target_ha, ~irrigation_clipped_ha, ~method_crop_alloc,
      2000L, "ESP-1800-2025", "ES-1",             15L,             0.5,
      150,        10,                     "admin_area_shares",
      2000L, "ESP-1800-2025", "ES-2",             15L,             0.3,
      90,         0,                      "admin_area_shares",
      2000L, "ESP-1800-2025", "ES-3",             15L,             0.2,
      60,         0,                      "admin_area_shares",
      2000L, "ESP-1800-2025", "ES-1",             27L,             0.4,
      80,         2,                      "admin_area_shares",
      2000L, "ESP-1800-2025", "ES-2",             27L,             0.2,
      40,         0,                      "admin_area_shares",
      2000L, "ESP-1800-2025", "ES-3",             27L,             0.4,
      80,         0,                      "residual_pattern",
      2001L, "FRA-1871-2025", "FR-1",             15L,             0.6,
      300,        0,                      "pattern",
      2001L, "FRA-1871-2025", "FR-2",             15L,             0.4,
      200,        0,                      "pattern",
      2001L, "FRA-1871-2025", "FR-1",             27L,             0.75,
      300,        0,                      "admin_area_shares",
      2001L, "FRA-1871-2025", "FR-2",             27L,             0.25,
      100,        0,                      "admin_area_shares"
    )
  }
  if (is.null(breach)) {
    breach <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      item_prod_code = integer(),
      mc_basis = character(),
      in_force = logical(),
      over_ha = numeric()
    )
  }
  list(coverage = coverage, targets = targets, breach = breach)
}

testthat::test_that("reconcile_admin_allocation obeys accounting, divergence, and sown-area invariants", {
  alloc <- .t14_polity_alloc()
  shares <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~item_prod_code,
    ~indicator_used,   ~value, ~share,   ~treatment,
    2000L, "ESP-1800-2025", "ES-1",             15L,
    "area_harvested",  140,    NA_real_, "observed",
    2000L, "ESP-1800-2025", "ES-2",             15L,
    "area_harvested",  85,     NA_real_, "observed",
    2000L, "ESP-1800-2025", "ES-3",             15L,
    "area_harvested",  60,     NA_real_, "observed",
    2000L, "ESP-1800-2025", "ES-1",             15L,
    "production",      500,    NA_real_, "observed",
    2000L, "ESP-1800-2025", "ES-2",             15L,
    "production",      300,    NA_real_, "observed",
    2000L, "ESP-1800-2025", "ES-3",             15L,
    "production",      200,    NA_real_, "observed",
    2000L, "ESP-1800-2025", "ES-1",             27L,
    "area_harvested",  80,     NA_real_, "observed",
    2000L, "ESP-1800-2025", "ES-2",             27L,
    "area_harvested",  40,     NA_real_, "observed",
    2000L, "ESP-1800-2025", "ES-1",             27L,
    "production",      600,    NA_real_, "observed",
    2000L, "ESP-1800-2025", "ES-2",             27L,
    "production",      200,    NA_real_, "observed",
    2001L, "FRA-1871-2025", "FR-1",             27L,
    "production",      0,      NA_real_, "observed",
    2001L, "FRA-1871-2025", "FR-2",             27L,
    "production",      400,    NA_real_, "observed"
  )
  ext <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~cropland_ha,
    2000L, "ESP-1800-2025", "ES-1",             200,
    2000L, "ESP-1800-2025", "ES-2",             200,
    2000L, "ESP-1800-2025", "ES-3",             100,
    2001L, "FRA-1871-2025", "FR-1",             400,
    2001L, "FRA-1871-2025", "FR-2",             400
  )

  out <- whep::reconcile_admin_allocation(
    alloc,
    shares,
    intensity = list(unit_cropland = ext, mc_national = 1.2)
  )

  # Group-level accounting invariants across all four bases.
  g <- out$groups
  is_ha <- !(g$basis %in% c("pattern", "share_normalised"))
  testthat::expect_true(all(is.na(g$admin_sum[!is_ha])))
  testthat::expect_equal(
    g$discrepancy[is_ha],
    g$national_total[is_ha] - g$admin_sum[is_ha],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    g$discrepancy_frac[is_ha],
    g$discrepancy[is_ha] / g$national_total[is_ha],
    tolerance = 1e-12
  )
  is_res <- g$basis == "residual"
  testthat::expect_equal(
    g$residual_target[is_res],
    pmax(g$national_total[is_res] - g$admin_sum[is_res], 0)
  )
  testthat::expect_true(all(is.na(g$residual_target[!is_res])))
  testthat::expect_identical(g$coverage_complete, g$basis == "admin_sum")

  # Divergence invariants per group with production shares.
  u <- out$units
  div_chk <- u |>
    dplyr::filter(!is.na(.data$share_divergence)) |>
    dplyr::summarise(
      sum_prod = sum(.data$production_share),
      sum_area = sum(.data$area_share_renorm),
      sum_div = sum(.data$share_divergence),
      tvd = 0.5 * sum(abs(.data$share_divergence)),
      wt_yield = sum(.data$area_share_renorm * .data$implied_yield_ratio),
      .by = c("year", "polity_code", "item_prod_code")
    )
  testthat::expect_equal(
    div_chk$sum_prod,
    rep(1, nrow(div_chk)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    div_chk$sum_area,
    rep(1, nrow(div_chk)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    div_chk$sum_div,
    rep(0, nrow(div_chk)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    div_chk$wt_yield,
    rep(1, nrow(div_chk)),
    tolerance = 1e-12
  )
  testthat::expect_true(all(div_chk$tvd >= 0 & div_chk$tvd <= 1))

  # Identical shapes (ESP item 15: 0.5/0.3/0.2 on both area and production)
  # yield exact TVD = 0 and implied_yield_ratio = 1 for all units.
  esp15_g <- g[g$polity_code == "ESP-1800-2025" & g$item_prod_code == 15L, ]
  esp15_u <- u[u$polity_code == "ESP-1800-2025" & u$item_prod_code == 15L, ]
  testthat::expect_equal(
    esp15_g$production_divergence_tvd,
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    esp15_u$implied_yield_ratio,
    c(1, 1, 1),
    tolerance = 1e-12
  )

  # Production scaling invariance: scaling all production values by k leaves
  # shares, yield ratios, and TVD strictly invariant.
  shares_k <- dplyr::mutate(
    shares,
    value = dplyr::if_else(
      .data$indicator_used == "production",
      .data$value * 7.3,
      .data$value
    )
  )
  out_k <- whep::reconcile_admin_allocation(
    alloc,
    shares_k,
    intensity = list(unit_cropland = ext, mc_national = 1.2)
  )
  testthat::expect_equal(out_k$units, out$units, tolerance = 1e-12)
  testthat::expect_equal(out_k$groups, out$groups, tolerance = 1e-12)

  # Unit-year sown_ha conservation and cropping_intensity identity.
  uy_chk <- u |>
    dplyr::summarise(
      sum_target = sum(.data$target_ha),
      sown = dplyr::first(.data$sown_ha),
      n_floor = sum(.data$floor_binding),
      rep_floor = dplyr::first(.data$n_floor_binding),
      crop = dplyr::first(.data$cropland_ha),
      ci = dplyr::first(.data$cropping_intensity),
      .by = c("year", "polity_code", "level_polity_code")
    )
  testthat::expect_equal(uy_chk$sown, uy_chk$sum_target, tolerance = 1e-12)
  testthat::expect_identical(uy_chk$rep_floor, uy_chk$n_floor)
  testthat::expect_equal(
    uy_chk$ci,
    uy_chk$sown / uy_chk$crop,
    tolerance = 1e-12
  )
  testthat::expect_true(all(uy_chk$ci >= 0))

  # Disjoint support (area 1/0 vs production 0/1) hits exact upper bound TVD = 1.
  disjoint_alloc <- list(
    coverage = alloc$coverage[1L, ] |>
      dplyr::mutate(
        n_units = 2L,
        n_units_reporting = 2L,
        national_total_ha = 100,
        admin_sum = 100
      ),
    targets = alloc$targets[1L:2L, ] |>
      dplyr::mutate(share = c(1, 0), target_ha = c(100, 0)),
    breach = alloc$breach
  )
  disjoint_sh <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~indicator_used, ~value, ~treatment,
    2000L, "ESP-1800-2025", "ES-1",             15L,             "production",    0,      "observed",
    2000L, "ESP-1800-2025", "ES-2",             15L,             "production",    100,    "observed"
  )
  disjoint_out <- whep::reconcile_admin_allocation(disjoint_alloc, disjoint_sh)
  testthat::expect_equal(
    disjoint_out$groups$production_divergence_tvd,
    1,
    tolerance = 1e-12
  )
})

testthat::test_that("reconcile_admin_allocation is row-order invariant and matches data.table inputs", {
  alloc <- .t14_polity_alloc(
    breach = tibble::tribble(
      ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~mc_basis,  ~in_force, ~over_ha,
      2000L, "ESP-1800-2025", "ES-1",             15L,             "national", TRUE,      10,
      2000L, "ESP-1800-2025", "ES-1",             15L,             "national", TRUE,      5,
      2000L, "ESP-1800-2025", "ES-1",             15L,             "unit",     FALSE,     4,
      2000L, "ESP-1800-2025", "ES-2",             15L,             "other",    FALSE,     99
    )
  )
  shares <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~indicator_used,  ~value, ~treatment,
    2000L, "ESP-1800-2025", "ES-1",             15L,             "area_harvested", 140,    "observed",
    2000L, "ESP-1800-2025", "ES-2",             15L,             "area_harvested", 85,     "observed",
    2000L, "ESP-1800-2025", "ES-1",             15L,             "production",     400,    "observed",
    2000L, "ESP-1800-2025", "ES-2",             15L,             "production",     100,    "observed",
    1995L, "ESP-1800-2025", "ES-1",             15L,             "area_harvested", 130,    "observed",
    1996L, "ESP-1800-2025", "ES-1",             15L,             "area_harvested", 132,    "backcast_t0_geometry",
    1997L, "ESP-1800-2025", "ES-1",             15L,             "area_harvested", 134,    "backcast_t0_geometry",
    1998L, "ESP-1800-2025", "ES-1",             15L,             "area_harvested", 136,    "observed"
  )
  ext <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~cropland_ha,
    2000L, "ESP-1800-2025", "ES-1",             200,
    2000L, "ESP-1800-2025", "ES-2",             200
  )
  mc_tbl <- tibble::tibble(
    year = c(2000L, 2001L),
    polity_code = c("ESP-1800-2025", "FRA-1871-2025"),
    mc_factor = c(1.5, 1.3)
  )

  base <- whep::reconcile_admin_allocation(
    alloc,
    shares,
    intensity = list(unit_cropland = ext, mc_national = mc_tbl)
  )
  # Multiple breach rows for same key sum (10 + 5 = 15); unknown basis ignored.
  es1_15 <- base$units[
    base$units$level_polity_code == "ES-1" & base$units$item_prod_code == 15L,
  ]
  es2_15 <- base$units[
    base$units$level_polity_code == "ES-2" & base$units$item_prod_code == 15L,
  ]
  testthat::expect_equal(es1_15$breach_national_ha, 15)
  testthat::expect_equal(es1_15$breach_unit_ha, 4)
  testthat::expect_equal(es2_15$breach_national_ha, 0)
  testthat::expect_identical(es1_15$breach_in_force_basis, "national")

  # Reversing all input tables yields bitwise-identical output.
  rev_df <- function(df) df[rev(seq_len(nrow(df))), , drop = FALSE]
  out_rev <- whep::reconcile_admin_allocation(
    purrr::map(alloc, rev_df),
    rev_df(shares),
    intensity = list(unit_cropland = rev_df(ext), mc_national = rev_df(mc_tbl))
  )
  testthat::expect_identical(out_rev, base)

  # data.table inputs match tibble inputs with no selfref leaks and no mutation.
  alloc_dt <- purrr::map(alloc, data.table::as.data.table)
  shares_dt <- data.table::as.data.table(shares)
  ext_dt <- data.table::as.data.table(ext)
  mc_dt <- data.table::as.data.table(mc_tbl)
  snap_cov <- data.table::copy(alloc_dt$coverage)
  out_dt <- whep::reconcile_admin_allocation(
    alloc_dt,
    shares_dt,
    intensity = list(unit_cropland = ext_dt, mc_national = mc_dt)
  )
  testthat::expect_identical(out_dt, base)
  testthat::expect_identical(alloc_dt$coverage, snap_cov)
  for (nm in c("groups", "units", "bridges")) {
    testthat::expect_s3_class(out_dt[[nm]], "tbl_df")
    testthat::expect_null(attr(out_dt[[nm]], ".internal.selfref"))
  }
})

testthat::test_that("reconcile_admin_allocation handles 0-row, over-reporting, NA, and bridge edge cases", {
  alloc <- .t14_polity_alloc()

  # All-empty allocation produces locked-schema 0-row outputs.
  empty_alloc <- purrr::map(alloc, \(df) df[0L, ])
  out0 <- whep::reconcile_admin_allocation(empty_alloc)
  testthat::expect_identical(nrow(out0$groups), 0L)
  testthat::expect_identical(nrow(out0$units), 0L)
  testthat::expect_identical(nrow(out0$bridges), 0L)
  testthat::expect_identical(ncol(out0$groups), 18L)
  testthat::expect_identical(ncol(out0$units), 23L)
  testthat::expect_identical(ncol(out0$bridges), 9L)

  # 0-row targets with non-empty coverage; 0-row admin_shares; 0-row intensity.
  out_no_tgt <- whep::reconcile_admin_allocation(
    list(
      coverage = alloc$coverage[1L, ],
      targets = alloc$targets[0L, ],
      breach = alloc$breach
    ),
    admin_shares = tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      item_prod_code = integer(),
      indicator_used = character(),
      value = numeric(),
      treatment = character()
    ),
    intensity = list(
      unit_cropland = tibble::tibble(
        year = integer(),
        polity_code = character(),
        level_polity_code = character(),
        cropland_ha = numeric()
      ),
      mc_national = tibble::tibble(
        year = integer(),
        polity_code = character(),
        mc_factor = numeric()
      )
    )
  )
  testthat::expect_identical(nrow(out_no_tgt$groups), 1L)
  testthat::expect_identical(nrow(out_no_tgt$units), 0L)
  testthat::expect_identical(nrow(out_no_tgt$bridges), 0L)

  # Over-reporting (negative discrepancy) past both tolerances STILL refuses.
  over_alloc <- list(
    coverage = alloc$coverage[1L, ] |>
      dplyr::mutate(national_total_ha = 10000, admin_sum = 15000),
    targets = alloc$targets[1L:3L, ],
    breach = alloc$breach
  )
  testthat::expect_error(
    whep::reconcile_admin_allocation(over_alloc),
    class = "whep_recon_admin_discrepancy"
  )

  # Negative / NA national_total_ha produce NA discrepancy_frac and do not
  # refuse; NA irrigation_clipped_ha & threshold 1e-9; NA target_ha -> 0 sown.
  edge_alloc <- list(
    coverage = tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~n_units, ~n_units_reporting,
      ~coverage, ~basis,      ~national_total_ha, ~admin_sum,
      2000L, "ESP-1800-2025", 15L,             2L,       2L,
      1.0,       "admin_sum", -100,               50,
      2000L, "ESP-1800-2025", 27L,             2L,       2L,
      1.0,       "admin_sum", NA_real_,           50
    ),
    targets = tibble::tribble(
      ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~share,
      ~target_ha, ~irrigation_clipped_ha, ~method_crop_alloc,
      2000L, "ESP-1800-2025", "ES-1",             15L,             0.5,
      NA_real_,   NA_real_,               "admin_area_shares",
      2000L, "ESP-1800-2025", "ES-2",             15L,             0.5,
      100,        1e-10,                  "admin_area_shares",
      2000L, "ESP-1800-2025", "ES-2",             27L,             0.5,
      50,         1e-8,                   "admin_area_shares"
    ),
    breach = alloc$breach
  )
  edge_out <- whep::reconcile_admin_allocation(edge_alloc)
  testthat::expect_true(all(is.na(edge_out$groups$discrepancy_frac)))
  testthat::expect_true(all(!edge_out$groups$beyond_tolerance))
  es1_e <- edge_out$units[edge_out$units$level_polity_code == "ES-1", ]
  es2_e <- edge_out$units[edge_out$units$level_polity_code == "ES-2", ]
  testthat::expect_false(es1_e$floor_binding)
  testthat::expect_equal(es1_e$floor_binding_ha, 0)
  testthat::expect_equal(es1_e$sown_ha, 0)
  testthat::expect_identical(es2_e$floor_binding, c(FALSE, TRUE))
  testthat::expect_identical(es2_e$n_floor_binding, c(1L, 1L))
  testthat::expect_equal(es2_e$sown_ha, c(150, 150))

  # Bridges: all-carried (0 observed), trailing carried, gapped carried, and
  # tied longest interior runs.
  br_shares <- dplyr::bind_rows(
    tibble::tibble(
      year = 1990L:1993L,
      polity_code = "ESP-1800-2025",
      level_polity_code = "ES-1",
      item_prod_code = 15L,
      indicator_used = "area_harvested",
      value = 10,
      treatment = "backcast_t0_geometry"
    ),
    tibble::tibble(
      year = 1990L:1995L,
      polity_code = "ESP-1800-2025",
      level_polity_code = "ES-1",
      item_prod_code = 27L,
      indicator_used = "area_harvested",
      value = 10,
      treatment = c("observed", "observed", rep("carried_forward", 4L))
    ),
    tibble::tibble(
      year = c(1990L, 1991L, 1992L, 1993L, 1994L, 1995L, 1996L),
      polity_code = "FRA-1871-2025",
      level_polity_code = "FR-1",
      item_prod_code = 15L,
      indicator_used = "area_harvested",
      value = 10,
      treatment = c(
        "observed",
        "proxy",
        "proxy",
        "observed",
        "proxy",
        "proxy",
        "observed"
      )
    ),
    tibble::tibble(
      year = c(1990L, 1991L, 1993L, 1994L),
      polity_code = "FRA-1871-2025",
      level_polity_code = "FR-1",
      item_prod_code = 27L,
      indicator_used = "area_harvested",
      value = 10,
      treatment = c("observed", "proxy", "proxy", "observed")
    )
  )
  br <- whep::reconcile_admin_allocation(alloc, br_shares)$bridges
  testthat::expect_identical(nrow(br), 4L)
  b_all <- br[br$polity_code == "ESP-1800-2025" & br$item_prod_code == 15L, ]
  testthat::expect_identical(b_all$n_years_observed, 0L)
  testthat::expect_identical(b_all$longest_run, 4L)
  testthat::expect_identical(b_all$longest_interior_run, 0L)
  testthat::expect_true(is.na(b_all$interior_run_start))

  b_trail <- br[br$polity_code == "ESP-1800-2025" & br$item_prod_code == 27L, ]
  testthat::expect_identical(b_trail$longest_run, 4L)
  testthat::expect_identical(b_trail$longest_interior_run, 0L)

  b_tie <- br[br$polity_code == "FRA-1871-2025" & br$item_prod_code == 15L, ]
  testthat::expect_identical(b_tie$longest_interior_run, 2L)
  testthat::expect_identical(b_tie$interior_run_start, 1991L)
  testthat::expect_identical(b_tie$interior_run_end, 1992L)

  b_gap <- br[br$polity_code == "FRA-1871-2025" & br$item_prod_code == 27L, ]
  testthat::expect_identical(b_gap$longest_interior_run, 1L)
  testthat::expect_identical(b_gap$n_years_carried, 2L)
})

testthat::test_that("unit_cropland_extent conserves cell cropland across intervals, year-keyed, and data.table", {
  # Spatial conservation and scaling linearity across shared cells.
  layer <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    0.25, 40.25, "ESP-1800-2025", "ES-1",             1L,     0.3,
    0.25, 40.25, "ESP-1800-2025", "ES-2",             1L,     0.7,
    0.75, 40.25, "ESP-1800-2025", "ES-1",             1L,     0.6,
    0.75, 40.25, "ESP-1800-2025", "ES-2",             1L,     0.4
  )
  crop <- tibble::tribble(
    ~lon, ~lat,  ~year, ~cropland_ha,
    0.25, 40.25, 2000L, 100,
    0.75, 40.25, 2000L, 250,
    0.25, 40.25, 2001L, 120,
    0.75, 40.25, 2001L, 280
  )

  ext <- whep::unit_cropland_extent(layer, crop) |>
    dplyr::arrange(year, level_polity_code)
  per_yr <- dplyr::summarise(ext, total = sum(.data$cropland_ha), .by = "year")
  crop_yr <- dplyr::summarise(
    crop,
    total = sum(.data$cropland_ha),
    .by = "year"
  )
  testthat::expect_equal(per_yr$total, crop_yr$total, tolerance = 1e-12)
  testthat::expect_true(all(ext$cropland_ha >= 0))

  # Scaling linearity.
  ext_scaled <- whep::unit_cropland_extent(
    layer,
    dplyr::mutate(crop, cropland_ha = .data$cropland_ha * 2.5)
  ) |>
    dplyr::arrange(year, level_polity_code)
  testthat::expect_equal(ext_scaled$cropland_ha, 2.5 * ext$cropland_ha)
  testthat::expect_identical(ext_scaled$n_cells, ext$n_cells)

  # data.table parity (static, year-keyed, and interval layers).
  ext_dt <- whep::unit_cropland_extent(
    data.table::as.data.table(layer),
    data.table::as.data.table(crop)
  ) |>
    dplyr::arrange(year, level_polity_code)
  testthat::expect_identical(ext_dt, ext)
  testthat::expect_null(attr(ext_dt, ".internal.selfref"))

  # Year-keyed layer + data.table.
  layer_yr <- data.table::data.table(
    lon = c(0.25, 0.25),
    lat = c(40.25, 40.25),
    year = c(2000L, 2001L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    level_polity_code = c("ES-1", "ES-2"),
    cell_area_frac = c(0.5, 1.0)
  )
  ext_yr <- whep::unit_cropland_extent(layer_yr, crop)
  testthat::expect_equal(ext_yr$cropland_ha, c(50, 120))
  testthat::expect_identical(ext_yr$level_polity_code, c("ES-1", "ES-2"))
  testthat::expect_null(attr(ext_yr, ".internal.selfref"))

  # Open-ended intervals (valid_from only, valid_to only, NA bounds).
  l_from <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    level_polity_code = "U1",
    cell_area_frac = 1,
    valid_from = 2001L
  )
  l_to <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    level_polity_code = "U1",
    cell_area_frac = 1,
    valid_to = 2001L
  )
  l_na <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    level_polity_code = "U1",
    cell_area_frac = 1,
    from_year = NA_integer_,
    to_year = NA_integer_
  )
  testthat::expect_identical(
    whep::unit_cropland_extent(l_from, crop)$year,
    2001L
  )
  testthat::expect_identical(whep::unit_cropland_extent(l_to, crop)$year, 2000L)
  testthat::expect_identical(
    whep::unit_cropland_extent(l_na, crop)$year,
    c(2000L, 2001L)
  )

  # 0-row layer and non-overlapping coordinates return typed 5-column 0-row tbl.
  e_layer <- whep::unit_cropland_extent(layer[0L, ], crop)
  e_miss <- whep::unit_cropland_extent(
    layer,
    tibble::tibble(lon = 99.25, lat = 40.25, year = 2000L, cropland_ha = 100)
  )
  expected_cols <- c(
    "year",
    "polity_code",
    "level_polity_code",
    "cropland_ha",
    "n_cells"
  )
  testthat::expect_identical(nrow(e_layer), 0L)
  testthat::expect_named(e_layer, expected_cols)
  testthat::expect_identical(nrow(e_miss), 0L)
  testthat::expect_named(e_miss, expected_cols)

  # Missing required columns abort cleanly.
  testthat::expect_error(
    whep::unit_cropland_extent(layer, dplyr::select(crop, -"cropland_ha")),
    "cropland_ha"
  )
})

testthat::test_that("reconcile_admin_allocation validates duplicates, missing columns, and per-input access", {
  alloc <- .t14_polity_alloc()
  mark_res <- function(df) {
    df |>
      dplyr::mutate(data_access = "restricted") |>
      whep::whep_carry_access() |>
      dplyr::select(-"data_access")
  }

  # Non-list allocation aborts with whep_recon_missing_table.
  testthat::expect_error(
    whep::reconcile_admin_allocation("not_a_list"),
    class = "whep_recon_missing_table"
  )

  # Missing column in targets, non-empty breach, admin_shares, intensity tables.
  testthat::expect_error(
    whep::reconcile_admin_allocation(list(
      coverage = alloc$coverage,
      targets = dplyr::select(alloc$targets, -"target_ha"),
      breach = alloc$breach
    )),
    "target_ha"
  )
  bad_br <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    level_polity_code = "ES-1",
    item_prod_code = 15L,
    mc_basis = "national"
  )
  testthat::expect_error(
    whep::reconcile_admin_allocation(list(
      coverage = alloc$coverage,
      targets = alloc$targets,
      breach = bad_br
    )),
    "over_ha"
  )
  testthat::expect_error(
    whep::reconcile_admin_allocation(
      alloc,
      admin_shares = tibble::tibble(
        year = 2000L,
        polity_code = "ESP-1800-2025",
        level_polity_code = "ES-1",
        item_prod_code = 15L
      )
    ),
    "indicator_used"
  )

  # Duplicate matched keys in production, unit_cropland, and mc_national abort,
  # while unmatched duplicate keys in another year do not falsely abort.
  dup_crop <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    level_polity_code = c("ES-1", "ES-1"),
    cropland_ha = c(100, 200)
  )
  testthat::expect_error(
    whep::reconcile_admin_allocation(
      alloc,
      intensity = list(unit_cropland = dup_crop)
    ),
    class = "dplyr_error_join_relationship_many_to_one"
  )
  unmatched_dup <- dplyr::mutate(dup_crop, year = 1950L)
  testthat::expect_no_error(
    whep::reconcile_admin_allocation(
      alloc,
      intensity = list(unit_cropland = unmatched_dup)
    )
  )

  dup_mc <- tibble::tibble(
    year = 2000L,
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    mc_factor = c(1.2, 1.4)
  )
  testthat::expect_error(
    whep::reconcile_admin_allocation(
      alloc,
      intensity = list(mc_national = dup_mc)
    ),
    class = "dplyr_error_join_relationship_many_to_one"
  )

  dup_prod <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~indicator_used, ~value, ~treatment,
    2000L, "ESP-1800-2025", "ES-1",             15L,             "production",    100,    "observed",
    2000L, "ESP-1800-2025", "ES-1",             15L,             "production",    200,    "observed"
  )
  testthat::expect_error(
    whep::reconcile_admin_allocation(alloc, dup_prod),
    class = "dplyr_error_join_relationship_many_to_one"
  )

  # Per-input restricted provenance propagation & open unmarked control.
  open_res <- whep::reconcile_admin_allocation(alloc)
  for (nm in c("groups", "units", "bridges")) {
    testthat::expect_identical(
      whep::whep_data_access(open_res[[nm]]),
      "unknown"
    )
    testthat::expect_no_error(whep::whep_assert_publishable(open_res[[nm]]))
  }

  # Restricted ONLY in breach -> units restricted, groups & bridges stay open.
  res_br <- whep::reconcile_admin_allocation(list(
    coverage = alloc$coverage,
    targets = alloc$targets,
    breach = mark_res(tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      level_polity_code = "ES-1",
      item_prod_code = 15L,
      mc_basis = "national",
      in_force = TRUE,
      over_ha = 5
    ))
  ))
  testthat::expect_identical(whep::whep_data_access(res_br$units), "restricted")
  testthat::expect_identical(whep::whep_data_access(res_br$groups), "unknown")
  testthat::expect_identical(whep::whep_data_access(res_br$bridges), "unknown")

  # Restricted ONLY in intensity$mc_national -> units restricted.
  res_mc <- whep::reconcile_admin_allocation(
    alloc,
    intensity = list(
      mc_national = mark_res(tibble::tibble(
        year = 2000L,
        polity_code = "ESP-1800-2025",
        mc_factor = 1.5
      ))
    )
  )
  testthat::expect_identical(whep::whep_data_access(res_mc$units), "restricted")
  testthat::expect_identical(whep::whep_data_access(res_mc$groups), "unknown")

  # Restricted 0-row admin_shares -> all three outputs restricted.
  sh_res0 <- mark_res(tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    level_polity_code = "ES-1",
    item_prod_code = 15L,
    indicator_used = "area_harvested",
    value = 10,
    treatment = "observed"
  ))[0L, ]
  res_sh0 <- whep::reconcile_admin_allocation(alloc, sh_res0)
  for (nm in c("groups", "units", "bridges")) {
    testthat::expect_identical(
      whep::whep_data_access(res_sh0[[nm]]),
      "restricted"
    )
  }

  # unit_cropland_extent propagates restricted from allocation_layer alone.
  ly_r <- mark_res(tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    level_polity_code = "ES-1",
    cell_area_frac = 1
  ))
  cr_open <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    cropland_ha = 100
  )
  ext_r <- whep::unit_cropland_extent(ly_r, cr_open)
  testthat::expect_identical(whep::whep_data_access(ext_r), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(ext_r),
    class = "whep_restricted_publish"
  )
})

testthat::test_that("unit_cropland_extent preserves 5-column schema on empty or NA-year cropland (#2162)", {
  layer <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    level_polity_code = "ES-1",
    cell_area_frac = 1
  )
  crop0 <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    cropland_ha = numeric()
  )
  crop_na <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = NA_integer_,
    cropland_ha = 100
  )
  expected_cols <- c(
    "year",
    "polity_code",
    "level_polity_code",
    "cropland_ha",
    "n_cells"
  )
  ext0 <- whep::unit_cropland_extent(layer, crop0)
  ext_na <- whep::unit_cropland_extent(layer, crop_na)
  testthat::expect_named(ext0, expected_cols)
  testthat::expect_named(ext_na, expected_cols)
  testthat::expect_identical(nrow(ext0), 0L)
  testthat::expect_identical(ext0, ext_na)
  testthat::expect_identical(
    ext0,
    whep::unit_cropland_extent(layer[0L, ], crop_na)
  )

  alloc <- list(
    coverage = tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      item_prod_code = 15L,
      n_units = 1L,
      n_units_reporting = 1L,
      coverage = 1,
      basis = "admin_sum",
      national_total_ha = 100,
      admin_sum = 100
    ),
    targets = tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      level_polity_code = "ES-1",
      item_prod_code = 15L,
      share = 1,
      target_ha = 100,
      irrigation_clipped_ha = 0,
      method_crop_alloc = "admin_area_shares"
    ),
    breach = tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      item_prod_code = integer(),
      mc_basis = character(),
      in_force = logical(),
      over_ha = numeric()
    )
  )
  rec0 <- whep::reconcile_admin_allocation(
    alloc,
    intensity = list(unit_cropland = ext0)
  )
  testthat::expect_true(is.na(rec0$units$cropland_ha))
})

testthat::test_that("reconcile_admin_allocation rejects NULL or non-data.frame tables (#2162)", {
  alloc <- list(
    coverage = tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      item_prod_code = 15L,
      n_units = 1L,
      n_units_reporting = 1L,
      coverage = 1,
      basis = "admin_sum",
      national_total_ha = 100,
      admin_sum = 100
    ),
    targets = tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      level_polity_code = "ES-1",
      item_prod_code = 15L,
      share = 1,
      target_ha = 100,
      irrigation_clipped_ha = 0,
      method_crop_alloc = "admin_area_shares"
    ),
    breach = tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      item_prod_code = integer(),
      mc_basis = character(),
      in_force = logical(),
      over_ha = numeric()
    )
  )
  for (bad_el in list(NULL, "bad", 1:3)) {
    testthat::expect_error(
      whep::reconcile_admin_allocation(list(
        coverage = alloc$coverage,
        targets = alloc$targets,
        breach = bad_el
      )),
      class = "whep_recon_missing_table"
    )
    testthat::expect_error(
      whep::reconcile_admin_allocation(list(
        coverage = bad_el,
        targets = alloc$targets,
        breach = alloc$breach
      )),
      class = "whep_recon_missing_table"
    )
    testthat::expect_error(
      whep::reconcile_admin_allocation(list(
        coverage = alloc$coverage,
        targets = bad_el,
        breach = alloc$breach
      )),
      class = "whep_recon_missing_table"
    )
  }
})

testthat::test_that("reconcile_admin_allocation validates tolerance_relative and tolerance_absolute (#2162)", {
  alloc_bad <- list(
    coverage = tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      item_prod_code = 15L,
      n_units = 1L,
      n_units_reporting = 1L,
      coverage = 1,
      basis = "admin_sum",
      national_total_ha = 1e6,
      admin_sum = 100
    ),
    targets = tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      level_polity_code = "ES-1",
      item_prod_code = 15L,
      share = 1,
      target_ha = 1e6,
      irrigation_clipped_ha = 0,
      method_crop_alloc = "admin_area_shares"
    ),
    breach = tibble::tibble(
      year = integer(),
      polity_code = character(),
      level_polity_code = character(),
      item_prod_code = integer(),
      mc_basis = character(),
      in_force = logical(),
      over_ha = numeric()
    )
  )
  for (bad_tol in list(
    NA_real_,
    NA,
    NaN,
    -0.1,
    Inf,
    NULL,
    "0.1",
    c(0.1, 0.2)
  )) {
    testthat::expect_error(
      whep::reconcile_admin_allocation(alloc_bad, tolerance_relative = bad_tol),
      class = "whep_recon_bad_tolerance"
    )
    testthat::expect_error(
      whep::reconcile_admin_allocation(alloc_bad, tolerance_absolute = bad_tol),
      class = "whep_recon_bad_tolerance"
    )
  }
})
