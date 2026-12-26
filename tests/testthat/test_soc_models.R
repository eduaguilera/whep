# Tests for the five soil-organic-carbon turnover models (Module B, Task B4):
# calculate_soc_hsoc, calculate_soc_rothc, calculate_soc_icbm,
# calculate_soc_amg, calculate_soc_century. The analytical models (ICBM, AMG)
# are checked against their closed-form steady states; the iterative models
# (HSOC, RothC) against convergence, positivity and monotonicity; Century
# against pool positivity and the total identity.

test_that("ICBM old pool converges to its analytical steady state", {
  # Old-pool steady state is h * input / k_O (Ultuna defaults h = 0.13,
  # k_O = 0.00605). Over a long horizon the old pool relaxes onto it.
  out <- whep::calculate_soc_icbm(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 2000
  )
  target <- 0.13 * 2 / 0.00605
  testthat::expect_equal(utils::tail(out$o, 1), target, tolerance = 0.01)
})

test_that("ICBM steady state scales inversely with the climate modifier", {
  # Doubling the climate modifier doubles both rates, halving the old-pool
  # steady state h * input / (k_O * modifier).
  out <- whep::calculate_soc_icbm(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 2000,
    climate_modifier = 2
  )
  target <- 0.13 * 2 / (0.00605 * 2)
  testthat::expect_equal(utils::tail(out$o, 1), target, tolerance = 0.01)
})

test_that("ICBM degenerate branch stays finite when rates coincide", {
  # The |k_O - k_Y| < 1e-8 fallback must return finite, positive carbon.
  out <- whep::calculate_soc_icbm(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 10
  )
  testthat::expect_true(all(is.finite(out$o)))
  testthat::expect_true(all(out$soc_total > 0))
})

test_that("ICBM accumulates inputs when climate stops decomposition", {
  out <- whep::calculate_soc_icbm(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 5,
    climate_modifier = 0
  )

  testthat::expect_equal(out$soc_total, 50 + 2 * (0:5))
})

test_that("ICBM old-pool solution follows its transfer ODE", {
  # For dO/dt = h*k_y*Y - k_o*O, the derivative at t = 0 must have
  # this sign and magnitude. This catches a reversal of the two transient
  # exponential terms while remaining independent of the steady state.
  k_y <- 0.8
  k_o <- 0.2
  h <- 0.1
  y_ss <- 2
  y_0 <- 5
  o_ss <- h * k_y * y_ss / k_o
  o_0 <- 3
  dt <- 1e-6
  series <- whep:::.icbm_old_series(
    c(0, dt),
    o_ss,
    o_0,
    y_ss,
    y_0,
    k_y,
    k_o,
    h
  )
  observed <- (series[2] - series[1]) / dt
  expected <- h * k_y * y_0 - k_o * o_0
  testthat::expect_equal(observed, expected, tolerance = 1e-5)
})

test_that("AMG active pool converges to its analytical steady state", {
  # Active-pool steady state is h * input / k. Default h = 0.15 (unrecognised
  # input type), k = 0.165.
  out <- whep::calculate_soc_amg(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 2000
  )
  target <- 0.15 * 2 / 0.165
  testthat::expect_equal(utils::tail(out$ca, 1), target, tolerance = 1e-4)
})

test_that("AMG humification coefficient follows the input type", {
  # A manure input type maps to h = 0.40, raising the active steady state.
  out <- whep::calculate_soc_amg(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 2000,
    c_input_type = "manure"
  )
  target <- 0.40 * 2 / 0.165
  testthat::expect_equal(utils::tail(out$ca, 1), target, tolerance = 1e-4)
})

test_that("AMG stable pool is constant and the init mode is validated", {
  out <- whep::calculate_soc_amg(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 20
  )
  testthat::expect_equal(length(unique(out$cs)), 1L)
  # fixed_iom default: stable pool is 0.65 of initial carbon.
  testthat::expect_equal(out$cs[1], 0.65 * 50)
  testthat::expect_error(
    whep::calculate_soc_amg(50, 2, 5, init_mode = "bogus"),
    class = "rlang_error"
  )
})

test_that("AMG accumulates humified inputs when decomposition is zero", {
  out <- whep::calculate_soc_amg(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 5,
    climate_modifier = 0
  )
  expected <- 50 + 0.15 * 2 * (0:5)

  testthat::expect_equal(out$soc_total, expected)
})

test_that("AMG steady_state equals ca_ss / (1 - f_iom) and ignores the seed", {
  # steady_state mode derives its own equilibrium total analytically from the
  # active steady state and the stable fraction, independent of the supplied
  # initial stock. Default h = 0.15, k = 0.165, f_iom = 0.65.
  target <- (0.15 * 2 / 0.165) / (1 - 0.65)
  finals <- purrr::map_dbl(c(10, 40, 80, 1000), \(s0) {
    out <- whep::calculate_soc_amg(
      initial_soc_mgc_ha = s0,
      c_input_mgc_ha_yr = 2,
      years = 20,
      climate_modifier = 1,
      init_mode = "steady_state"
    )
    utils::tail(out$soc_total, 1)
  })
  # Every seed lands on the identical analytical equilibrium.
  testthat::expect_equal(length(unique(round(finals, 8))), 1L)
  testthat::expect_equal(finals[1], target, tolerance = 1e-8)
  # The trajectory is flat: it starts at equilibrium and stays there.
  out <- whep::calculate_soc_amg(
    initial_soc_mgc_ha = 40,
    c_input_mgc_ha_yr = 2,
    years = 20,
    climate_modifier = 1,
    init_mode = "steady_state"
  )
  testthat::expect_equal(out$ca[1], 0.15 * 2 / 0.165, tolerance = 1e-8)
  testthat::expect_equal(out$cs[1], target - 0.15 * 2 / 0.165, tolerance = 1e-8)
  testthat::expect_equal(length(unique(round(out$soc_total, 8))), 1L)
})

test_that("HSOC returns the three pools and conserves", {
  out <- whep::calculate_soc_hsoc(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 10
  )
  # Wide, like the four sibling models: one row per year, its own pool columns
  # and a soc_total (#350).
  testthat::expect_named(out, c("year", "fresh", "humus", "iom", "soc_total"))
  testthat::expect_equal(nrow(out), 11L)
  testthat::expect_true(all(out$soc_total > 0))
  testthat::expect_equal(out$soc_total, out$fresh + out$humus + out$iom)
})

test_that("HSOC is stationary when opened exactly at its equilibrium", {
  # The equilibrium is a genuine fixed point: seeded with the stock that solves
  # active + Falloon(total) = total, the trajectory is flat. Asserting this on
  # a stock the caller chose (rather than on any stock the caller passes) is
  # what distinguishes a fixed point from an ignored argument (#348).
  eq_active <- 3.5 / 0.48 + 1.5 / 0.02
  total <- stats::uniroot(
    \(x) x - 0.049 * x^1.139 - eq_active,
    c(eq_active, 10 * eq_active)
  )$root
  out <- whep::calculate_soc_hsoc(
    initial_soc_mgc_ha = total,
    c_input_mgc_ha_yr = 5,
    years = 100
  )
  testthat::expect_true(all(out$soc_total > 0))
  testthat::expect_true(all(abs(diff(out$fresh)) < 1e-8))
  testthat::expect_true(all(abs(diff(out$humus)) < 1e-8))
  # Humified fraction 0.3: fresh input 3.5, humus input 1.5; k = 0.48 / 0.02.
  testthat::expect_equal(out$fresh[1], 3.5 / 0.48, tolerance = 1e-6)
  testthat::expect_equal(out$humus[1], 1.5 / 0.02, tolerance = 1e-6)
})

test_that("RothC stock is positive, converges and is monotone", {
  out <- whep::calculate_soc_rothc(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 300,
    clay_pct = 20
  )
  testthat::expect_equal(nrow(out), 301L)
  testthat::expect_true(all(out$soc_total > 0))
  steps <- diff(out$soc_total)
  # Constant input and modifier: the total moves one direction throughout.
  testthat::expect_equal(length(unique(sign(round(steps, 8)))), 1L)
  # Late steps are smaller than early steps: it is converging.
  testthat::expect_lt(abs(utils::tail(steps, 1)), abs(steps[1]))
})

test_that("RothC stays bounded under aggressive climate modifiers", {
  # The fast DPM pool (k = 10/yr) makes the monthly explicit-Euler step diverge
  # once k * climate_modifier / 12 exceeds 1; adaptive sub-stepping must keep
  # the trajectory finite and physically plausible instead of exploding.
  cases <- c(2, 3.69, 5, 10)
  for (cm in cases) {
    out <- whep::calculate_soc_rothc(
      initial_soc_mgc_ha = 60,
      c_input_mgc_ha_yr = 3,
      years = 50,
      clay_pct = 20,
      climate_modifier = cm
    )
    ceiling_stock <- 60 + 3 * 50
    testthat::expect_true(all(is.finite(out$soc_total)))
    testthat::expect_true(all(out$soc_total > 0))
    testthat::expect_true(all(out$soc_total < ceiling_stock))
  }
})

test_that("RothC converges to a finite steady state at the reproduction case", {
  # The hot/wet tropical cell that diverged before the sub-stepping guard.
  out <- whep::calculate_soc_rothc(
    initial_soc_mgc_ha = 60,
    c_input_mgc_ha_yr = 3,
    years = 50,
    clay_pct = 20,
    climate_modifier = 3.69
  )
  final <- utils::tail(out$soc_total, 1)
  testthat::expect_true(is.finite(final))
  testthat::expect_gt(final, 0)
  # The stock relaxes monotonically and the annual flux collapses toward zero:
  # the late-year step is a small fraction of the first-year step (converging,
  # not diverging), and a long horizon settles onto a finite asymptote.
  steps <- diff(out$soc_total)
  testthat::expect_true(all(steps < 0))
  testthat::expect_lt(abs(utils::tail(steps, 1)), 0.05 * abs(steps[1]))
  long <- whep::calculate_soc_rothc(
    initial_soc_mgc_ha = 60,
    c_input_mgc_ha_yr = 3,
    years = 300,
    clay_pct = 20,
    climate_modifier = 3.69
  )
  testthat::expect_true(is.finite(utils::tail(long$soc_total, 1)))
  testthat::expect_lt(abs(utils::tail(diff(long$soc_total), 1)), 1e-4)
})

test_that("RothC total equals the sum of its five pools", {
  out <- whep::calculate_soc_rothc(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 10,
    clay_pct = 20
  )
  testthat::expect_equal(
    out$soc_total,
    out$dpm + out$rpm + out$bio + out$hum + out$iom
  )
})

test_that("Century returns five positive pools summing to the total", {
  testthat::skip_if_not_installed("deSolve")
  out <- whep::calculate_soc_century(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 50,
    clay_pct = 20
  )
  testthat::expect_equal(nrow(out), 51L)
  pool_sum <- out$str + out$met + out$act + out$slw + out$pas
  testthat::expect_equal(out$soc_total, pool_sum)
  testthat::expect_true(all(out$soc_total > 0))
  testthat::expect_true(all(out$act >= 0))
})

test_that("Century metabolic fraction uses L/N in the tens, not its reciprocal", {
  # Fm = 0.85 - 0.018 * (L/N). With the corrected LN = 40 most litter is
  # structural (Fm ~ 0.13, Fs ~ 0.87); the old reciprocal 0.025 gave Fm ~ 0.85.
  tx <- .century_texture(clay_pct = 20, silt_pct = 45, ls = 0.5, ln = 40)
  testthat::expect_equal(tx$fm, 0.85 - 0.018 * 40)
  testthat::expect_lt(tx$fm, 0.2)
  testthat::expect_equal(tx$fm + tx$fs, 1)
})

test_that("Century silt+clay texture is capped so es / f_txtr stay non-negative", {
  # clay 90% + silt 45% would sum to 1.35 unclamped, driving es and f_txtr
  # negative (respiration < 0 creates carbon); the fraction is capped at 1.
  tx <- .century_texture(clay_pct = 90, silt_pct = 45, ls = 0.5, ln = 40)
  testthat::expect_gte(tx$es, 0)
  testthat::expect_gte(tx$f_txtr, 0)
})

test_that("every model starts its trajectory at initial_soc_mgc_ha", {
  # Cross-model invariant, not a hand-picked expectation: a turnover model is
  # given a measured starting stock and must begin there. HSOC used to discard
  # the argument and start both pools at their own equilibrium input / k, so
  # calculate_soc_hsoc(initial = 200, input = 2) opened at 53 Mg C/ha (#348).
  # That made the default model the only one unable to march from an observed
  # stock, which is what the carbon balance needs to stop initialising cells
  # at a computed equilibrium (#799).
  run <- function(model, s0) {
    traj <- whep::calculate_soc_dynamics(
      model = model,
      data = list(
        initial_soc_mgc_ha = s0,
        c_input_mgc_ha_yr = 2,
        years = 3,
        clay_pct = 20,
        # The invariant is about pool INITIALISATION, not climate. "lpjml"
        # refuses to run without its drivers, so declare the neutral.
        climate_modifier = 1
      )
    )
    unique(traj$soc_total[traj$year == 0])
  }
  # "lpjml" is exported and selectable by calculate_soc_dynamics() on this
  # branch, so it belongs in the invariant that caught whep#348: a model that
  # initialises its pools at their own steady state instead of splitting the
  # SUPPLIED stock opens at the wrong number, and nothing else would notice.
  models <- c("hsoc", "rothc", "icbm", "amg", "lpjml")
  if (requireNamespace("deSolve", quietly = TRUE)) {
    models <- c(models, "century")
  }
  for (model in models) {
    for (s0 in c(10, 50, 200)) {
      testthat::expect_equal(
        run(model, s0),
        s0,
        tolerance = 1e-8,
        label = paste(model, "year-0 stock at initial", s0)
      )
    }
  }
})

# #348 item 3: `clay_pct` was accepted and never read, so this function and
# `build_carbon_balance(model = "hsoc")` returned different stocks for the same
# soil -- the balance scaled the humification coefficient by the Aguilera
# et al. (2018) Eq. 5-6 texture modifier and the exported function did not.
test_that("HSOC scales humification by soil texture", {
  # d runs 0.72 at 5% clay to 1.13 at 60%: coarse soils stabilise less of the
  # same carbon input, so the humus pool -- which holds most of the stock --
  # is smaller there.
  coarse <- whep::calculate_soc_hsoc(50, 3, years = 500, clay_pct = 5)
  fine <- whep::calculate_soc_hsoc(50, 3, years = 500, clay_pct = 60)

  testthat::expect_false(isTRUE(all.equal(coarse$soc_total, fine$soc_total)))
  testthat::expect_lt(
    dplyr::last(coarse$soc_total),
    dplyr::last(fine$soc_total)
  )
})

test_that("HSOC applies the documented texture modifier, not merely some", {
  # Pinning the modifier itself, so a future change to `.cb_texture_modifier()`
  # cannot pass by staying monotone in clay. 3.51 normalises d to 1 at RothC's
  # Rothamsted reference of 23.4% clay.
  d <- function(clay) 3.51 / (1.67 * (1.85 + 1.60 * exp(-0.0786 * clay)))
  h <- 0.3

  for (clay in c(5, 23.4, 60)) {
    out <- whep::calculate_soc_hsoc(
      initial_soc_mgc_ha = 50,
      c_input_mgc_ha_yr = 2,
      years = 0,
      clay_pct = clay
    )
    hf <- min(h * d(clay), 1)
    # Year 0 splits the active stock in the proportion of the pools' steady
    # states, which is where the effective fraction shows up first.
    testthat::expect_equal(
      out$humus[1] / (out$fresh[1] + out$humus[1]),
      (2 * hf / 0.02) / (2 * (1 - hf) / 0.48 + 2 * hf / 0.02),
      tolerance = 1e-10
    )
  }
})

test_that("HSOC applies no texture adjustment when clay is unknown", {
  # `clay_pct = NA` is the shared call contract's "not supplied", and means no
  # texture adjustment rather than an NA trajectory. It is what every existing
  # direct caller gets, so it must reproduce the tabulated coefficient exactly.
  out <- whep::calculate_soc_hsoc(50, 2, years = 5, clay_pct = NA)

  testthat::expect_false(anyNA(out$soc_total))
  testthat::expect_equal(
    out$humus[1] / (out$fresh[1] + out$humus[1]),
    (2 * 0.3 / 0.02) / (2 * 0.7 / 0.48 + 2 * 0.3 / 0.02),
    tolerance = 1e-10
  )
})

# The point of the fix: one model, one answer. The exported spin-up and the
# closed form `build_carbon_balance()` actually evaluates must agree, and they
# must agree because both scale exactly once -- `.cb_steady_state()` hands over
# the UNSCALED tabulated fraction now that the function scales it itself.
test_that("HSOC agrees with the balance closed form at every clay", {
  input <- 3
  h <- 0.325
  cm <- 1

  for (clay in c(5, 15, 23.4, 40, 60)) {
    seed <- whep:::.cb_seed_stock(
      "hsoc",
      input,
      whep:::.cb_hsoc_hf(h, clay),
      cm
    )
    spin_up <- whep::calculate_soc_hsoc(
      initial_soc_mgc_ha = seed,
      c_input_mgc_ha_yr = input,
      years = 5000L,
      clay_pct = clay,
      climate_modifier = cm,
      humification_fraction = h
    )
    closed <- whep:::.cb_hsoc_equilibrium(input, h, cm, clay)

    testthat::expect_equal(dplyr::last(spin_up$soc_total), closed)
    testthat::expect_equal(
      whep:::.cb_steady_state("hsoc", input, h, cm, clay),
      closed
    )
  }
})

test_that("HSOC carves the inert pool out of the stock, as RothC does", {
  # Falloon (1998) estimates IOM as a component of *measured total* soil organic
  # carbon, so it must be subtracted from the initial stock, not added on top of
  # it. calculate_soc_rothc() already does this
  # (`.rothc_init_pools(initial_soc_mgc_ha - iom)`); HSOC applied the same
  # equation additively, so the two models disagreed on the same coefficient.
  out <- whep::calculate_soc_hsoc(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2,
    years = 0
  )
  testthat::expect_equal(out$iom[1], 0.049 * 50^1.139, tolerance = 1e-8)
  testthat::expect_equal(out$fresh[1] + out$humus[1], 50 - out$iom[1])
})

test_that("HSOC relaxes from an initial stock toward its equilibrium", {
  # Started above equilibrium the stock must fall toward it and stay above it;
  # started below, rise toward it. This is the transient the carbon balance's
  # forward march depends on, and it is unreachable while the pools are pinned
  # at equilibrium from year 0.
  eq_fresh <- 2 * (1 - 0.3) / 0.48
  eq_humus <- 2 * 0.3 / 0.02
  # The humus pool turns over in 1 / 0.02 = 50 years, so convergence to within
  # 1e-6 of the fixed point needs a horizon many multiples of that.
  above <- whep::calculate_soc_hsoc(200, 2, years = 2000)
  below <- whep::calculate_soc_hsoc(5, 2, years = 2000)
  # Monotone throughout, and strictly moving over the first century, where the
  # transient is still resolvable in double precision (it is exactly flat once
  # converged, so a strict test over the whole horizon would fail on zeros).
  testthat::expect_true(all(diff(above$fresh + above$humus) <= 0))
  testthat::expect_true(all(diff(below$fresh + below$humus) >= 0))
  testthat::expect_true(all(diff(head(above$fresh + above$humus, 100)) < 0))
  testthat::expect_true(all(diff(head(below$fresh + below$humus, 100)) > 0))
  testthat::expect_equal(
    utils::tail(above$fresh + above$humus, 1),
    eq_fresh + eq_humus,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    utils::tail(below$fresh + below$humus, 1),
    eq_fresh + eq_humus,
    tolerance = 1e-6
  )
})

# ---- Century silt is measured, not a signature default -----------------

testthat::test_that(".century_silt falls back EXACTLY to the table", {
  # Any drift here silently moves every existing Century result, so the
  # fallback has to be the tabulated value itself, not a copy of it.
  tabulated <- whep:::.soc_param("century", "defaults", "silt_pct")
  testthat::expect_identical(whep:::.century_silt(NA), tabulated)
  testthat::expect_identical(whep:::.century_silt(NA_real_), tabulated)
  testthat::expect_identical(whep:::.century_silt(28.2), 28.2)
})

testthat::test_that("a Century run with no silt reproduces the old value", {
  # 7.296 yr per unit input at clay 25, cm 1 was the shipped behaviour.
  combos <- tibble::tibble(
    c_input_mgc_ha_yr = 2,
    humified_fraction = 0.13,
    climate_modifier = 1,
    clay_pct = 25
  )
  # No silt_pct column at all: must not warn, must not move.
  testthat::expect_no_warning(
    eq <- whep:::.cb_closed_form_equilibrium("century", combos)
  )
  testthat::expect_equal(eq, 2 * 7.296, tolerance = 1e-4)
})

testthat::test_that("silt is as load-bearing as clay in Century", {
  # Both texture terms are functions of clay PLUS silt, so a silt change
  # must move the equilibrium. HWSD's global mean is 28.2% against the
  # shipped placeholder of 45%.
  ref <- whep:::.cb_century_equilibrium(2, 1, 25, 45)
  real <- whep:::.cb_century_equilibrium(2, 1, 25, 28.2)
  testthat::expect_lt(real, ref)
  testthat::expect_equal(real / ref, 0.891, tolerance = 1e-2)

  # Monotone: more silt, more protection, larger equilibrium.
  silts <- c(5, 20, 35, 50, 70)
  eqs <- vapply(
    silts,
    \(x) whep:::.cb_century_equilibrium(2, 1, 25, x),
    numeric(1)
  )
  testthat::expect_true(all(diff(eqs) > 0))
})

testthat::test_that("calculate_soc_century honours silt_pct", {
  testthat::skip_if_not_installed("deSolve")
  a <- whep::calculate_soc_century(50, 2, 5, clay_pct = 25)
  b <- whep::calculate_soc_century(50, 2, 5, clay_pct = 25, silt_pct = 28.2)
  testthat::expect_false(
    isTRUE(all.equal(dplyr::last(a$soc_total), dplyr::last(b$soc_total)))
  )
  # And the default reproduces the tabulated silt exactly.
  tabulated <- whep:::.soc_param("century", "defaults", "silt_pct")
  c_ <- whep::calculate_soc_century(
    50,
    2,
    5,
    clay_pct = 25,
    silt_pct = tabulated
  )
  testthat::expect_equal(a$soc_total, c_$soc_total)
})


testthat::test_that("RothC affine annual march matches explicit monthly substeps", {
  # Independent reference implementation of Coleman & Jenkinson monthly substeps
  ref_rothc <- function(soc0, c_in, years, clay, cm) {
    iom <- 0.049 * soc0^1.139
    active <- soc0 - iom
    fracs <- whep:::.soc_rates_named("rothc", "init_active_fraction")
    rates <- whep:::.soc_rates("rothc", c("dpm", "rpm", "bio", "hum"))
    splits <- whep:::.rothc_splits(clay)
    d <- active * fracs[["dpm"]]
    r <- active * fracs[["rpm"]]
    b <- active * fracs[["bio"]]
    h <- active * fracs[["hum"]]
    dt <- 1 / 12
    n_sub <- whep:::.rothc_substeps(rates, cm, dt)
    dt_s <- dt / n_sub
    cd <- c_in / 12 * splits$frac_dpm / n_sub
    cr <- c_in / 12 * splits$frac_rpm / n_sub
    dpm <- numeric(years + 1L)
    rpm <- numeric(years + 1L)
    bio <- numeric(years + 1L)
    hum <- numeric(years + 1L)
    dpm[1L] <- d
    rpm[1L] <- r
    bio[1L] <- b
    hum[1L] <- h
    for (yr in seq_len(years)) {
      for (m in seq_len(12L * n_sub)) {
        dd <- d * (1 - exp(-rates[["dpm"]] * cm * dt_s))
        dr <- r * (1 - exp(-rates[["rpm"]] * cm * dt_s))
        db <- b * (1 - exp(-rates[["bio"]] * cm * dt_s))
        dh <- h * (1 - exp(-rates[["hum"]] * cm * dt_s))
        tot <- dd + dr + db + dh
        d <- d - dd + cd
        r <- r - dr + cr
        b <- b - db + tot * splits$frac_bio
        h <- h - dh + tot * splits$frac_hum
      }
      dpm[yr + 1L] <- d
      rpm[yr + 1L] <- r
      bio[yr + 1L] <- b
      hum[yr + 1L] <- h
    }
    tibble::tibble(
      year = 0:years,
      dpm = dpm,
      rpm = rpm,
      bio = bio,
      hum = hum,
      iom = iom,
      soc_total = dpm + rpm + bio + hum + iom
    )
  }

  cases <- list(
    list(soc0 = 50, c_in = 2, years = 0L, clay = 20, cm = 1),
    list(soc0 = 50, c_in = 2, years = 40L, clay = 20, cm = 0),
    list(soc0 = 60, c_in = 3, years = 50L, clay = 10, cm = 3.69),
    list(soc0 = 35, c_in = 4.5, years = 80L, clay = 55, cm = 1.8)
  )
  for (cs in cases) {
    got <- whep::calculate_soc_rothc(
      cs$soc0,
      cs$c_in,
      cs$years,
      cs$clay,
      cs$cm
    )
    exp <- ref_rothc(cs$soc0, cs$c_in, cs$years, cs$clay, cs$cm)
    testthat::expect_equal(got, exp, tolerance = 1e-12)
    testthat::expect_null(attr(got, ".internal.selfref"))
  }

  na_clay <- whep::calculate_soc_rothc(50, 2, 5, clay_pct = NA)
  testthat::expect_true(all(is.na(na_clay$soc_total[-1L])))
  testthat::expect_identical(
    whep:::.soc_param("nonexistent", "x", "y"),
    numeric(0L)
  )
  testthat::expect_identical(
    whep:::.century_silt(c(NA, 25, NA)),
    c(
      whep:::.soc_param("century", "defaults", "silt_pct"),
      25,
      whep:::.soc_param("century", "defaults", "silt_pct")
    )
  )
})

testthat::test_that("LPJmL SOC model matches analytical equilibrium, stationarity, and edge cases", {
  atm <- whep:::.soc_param("lpjml", "litter", "atmosphere_fraction")
  f_fast <- whep:::.soc_param("lpjml", "soil", "fast_fraction")
  k_fast <- whep:::.soc_param("lpjml", "fast", "decomposition_rate")
  k_slow <- whep:::.soc_param("lpjml", "slow", "decomposition_rate")

  c_in <- 2
  soil_in <- c_in * (1 - atm)
  fast_ss <- soil_in * f_fast / k_fast
  slow_ss <- soil_in * (1 - f_fast) / k_slow
  eq_total <- fast_ss + slow_ss

  # Seeded exactly at equilibrium: trajectory is flat for both pools
  stat <- whep::calculate_soc_lpjml(eq_total, c_in, years = 100)
  testthat::expect_named(stat, c("year", "fast", "slow", "soc_total"))
  testthat::expect_identical(nrow(stat), 101L)
  testthat::expect_null(attr(stat, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(stat$soc_total, stat$fast + stat$slow)
  testthat::expect_equal(stat$fast, rep(fast_ss, 101L), tolerance = 1e-10)
  testthat::expect_equal(stat$slow, rep(slow_ss, 101L), tolerance = 1e-10)

  # Monotone relaxation from above and below toward analytical equilibrium
  above <- whep::calculate_soc_lpjml(200, c_in, years = 8000)
  below <- whep::calculate_soc_lpjml(5, c_in, years = 8000)
  testthat::expect_true(all(diff(above$soc_total) <= 0))
  testthat::expect_true(all(diff(below$soc_total) >= 0))
  testthat::expect_equal(
    utils::tail(above$soc_total, 1L),
    eq_total,
    tolerance = 0.05
  )
  testthat::expect_equal(
    utils::tail(below$soc_total, 1L),
    eq_total,
    tolerance = 0.05
  )

  # Matches carbon_balance closed-form equilibrium and scales inversely with cm
  combos <- tibble::tibble(
    c_input_mgc_ha_yr = c_in,
    humified_fraction = 0.3,
    climate_modifier = 2,
    clay_pct = 25
  )
  eq_cm2 <- whep:::.cb_closed_form_equilibrium("lpjml", combos)
  testthat::expect_equal(eq_cm2, eq_total / 2, tolerance = 1e-10)
  stat_cm2 <- whep::calculate_soc_lpjml(
    eq_cm2,
    c_in,
    years = 50,
    climate_modifier = 2
  )
  testthat::expect_equal(
    stat_cm2$soc_total,
    rep(eq_cm2, 51L),
    tolerance = 1e-10
  )

  # Zero decomposition: linear accumulation of soil-bound input (after atm loss)
  zero_cm <- whep::calculate_soc_lpjml(
    50,
    c_in,
    years = 5,
    climate_modifier = 0
  )
  testthat::expect_equal(zero_cm$soc_total, 50 + soil_in * seq.int(0L, 5L))

  # Zero carbon input: 100% opens in slow pool, fast stays 0, slow decays
  zero_in <- whep::calculate_soc_lpjml(50, 0, years = 10, climate_modifier = 1)
  testthat::expect_true(all(zero_in$fast == 0))
  testthat::expect_equal(
    zero_in$slow,
    50 * (1 - k_slow)^seq.int(0L, 10L),
    tolerance = 1e-12
  )

  # years = 0 and clay invariance
  yr0 <- whep::calculate_soc_lpjml(42, c_in, years = 0)
  testthat::expect_identical(nrow(yr0), 1L)
  testthat::expect_equal(yr0$soc_total, 42)
  testthat::expect_identical(
    whep::calculate_soc_lpjml(50, c_in, years = 10, clay_pct = 5),
    whep::calculate_soc_lpjml(50, c_in, years = 10, clay_pct = 60)
  )
})

testthat::test_that("all six SOC models conserve carbon at climate_modifier = 0 and decay at input = 0", {
  testthat::skip_if_not_installed("deSolve")

  t_seq <- seq.int(0L, 5L)
  # Zero-decomposition conservation
  hsoc_z <- whep::calculate_soc_hsoc(
    50,
    2,
    5,
    clay_pct = 20,
    climate_modifier = 0
  )
  roth_z <- whep::calculate_soc_rothc(
    50,
    2,
    5,
    clay_pct = 20,
    climate_modifier = 0
  )
  icbm_z <- whep::calculate_soc_icbm(
    50,
    2,
    5,
    clay_pct = 20,
    climate_modifier = 0
  )
  amg_z <- whep::calculate_soc_amg(
    50,
    2,
    5,
    clay_pct = 20,
    climate_modifier = 0
  )
  cent_z <- whep::calculate_soc_century(
    50,
    2,
    5,
    clay_pct = 20,
    climate_modifier = 0
  )
  lpj_z <- whep::calculate_soc_lpjml(
    50,
    2,
    5,
    clay_pct = 20,
    climate_modifier = 0
  )

  testthat::expect_equal(hsoc_z$soc_total, 50 + 2 * t_seq, tolerance = 1e-10)
  testthat::expect_equal(roth_z$soc_total, 50 + 2 * t_seq, tolerance = 1e-10)
  testthat::expect_equal(icbm_z$soc_total, 50 + 2 * t_seq, tolerance = 1e-10)
  testthat::expect_equal(
    amg_z$soc_total,
    50 + 0.15 * 2 * t_seq,
    tolerance = 1e-10
  )
  testthat::expect_equal(cent_z$soc_total, 50 + 2 * t_seq, tolerance = 1e-10)
  testthat::expect_equal(
    lpj_z$soc_total,
    50 + 0.5 * 2 * t_seq,
    tolerance = 1e-10
  )

  # Zero-input decay monotonicity and non-negativity across all 6 models
  models <- list(
    hsoc = whep::calculate_soc_hsoc,
    rothc = whep::calculate_soc_rothc,
    icbm = whep::calculate_soc_icbm,
    amg = whep::calculate_soc_amg,
    century = whep::calculate_soc_century,
    lpjml = whep::calculate_soc_lpjml
  )
  iom50 <- 0.049 * 50^1.139
  for (nm in names(models)) {
    fn <- models[[nm]]
    dec <- fn(50, 0, years = 30, clay_pct = 20, climate_modifier = 1)
    testthat::expect_true(all(dec$soc_total >= 0), label = paste(nm, "nonneg"))
    testthat::expect_true(
      all(diff(dec$soc_total) <= 1e-12),
      label = paste(nm, "monotone decay")
    )
    if (nm %in% c("hsoc", "rothc")) {
      testthat::expect_true(all(dec$soc_total >= iom50 - 1e-12))
    }
    if (nm == "amg") {
      testthat::expect_true(all(dec$soc_total >= 0.65 * 50 - 1e-12))
    }
  }
})

testthat::test_that("all six SOC models are monotone in carbon input, climate modifier, and zero-seed growth", {
  testthat::skip_if_not_installed("deSolve")
  models <- list(
    hsoc = whep::calculate_soc_hsoc,
    rothc = whep::calculate_soc_rothc,
    icbm = whep::calculate_soc_icbm,
    amg = whep::calculate_soc_amg,
    century = whep::calculate_soc_century,
    lpjml = whep::calculate_soc_lpjml
  )

  for (nm in names(models)) {
    fn <- models[[nm]]

    # Higher C input strictly increases final SOC
    in_finals <- vapply(
      c(1, 3, 6),
      \(ci) utils::tail(fn(50, ci, years = 40, clay_pct = 20)$soc_total, 1L),
      numeric(1L)
    )
    testthat::expect_true(
      all(diff(in_finals) > 0),
      label = paste(nm, "input monotonicity")
    )

    # Higher climate modifier strictly decreases final SOC (within HSOC stability)
    cm_finals <- vapply(
      c(0.5, 1, 1.8),
      \(cm) {
        utils::tail(
          fn(50, 2, years = 40, clay_pct = 20, climate_modifier = cm)$soc_total,
          1L
        )
      },
      numeric(1L)
    )
    testthat::expect_true(
      all(diff(cm_finals) < 0),
      label = paste(nm, "climate monotonicity")
    )

    # Zero initial stock grows monotonically from 0 under positive C input
    from0 <- fn(0, 2, years = 10, clay_pct = 20)
    testthat::expect_equal(from0$soc_total[1L], 0, tolerance = 1e-12)
    testthat::expect_true(all(from0$soc_total >= -1e-12))
    testthat::expect_true(all(diff(from0$soc_total) > 0))
  }

  # years = 0 returns single year-0 row for all non-ODE models
  for (nm in c("hsoc", "rothc", "icbm", "amg", "lpjml")) {
    yr0 <- models[[nm]](37.5, 2, years = 0, clay_pct = 20)
    testthat::expect_identical(nrow(yr0), 1L, label = paste(nm, "years=0"))
    testthat::expect_equal(yr0$year, 0)
    testthat::expect_equal(yr0$soc_total, 37.5, tolerance = 1e-10)
  }

  # Texture sensitivity: RothC & Century increase with clay; ICBM & AMG invariant
  for (nm in c("rothc", "century")) {
    clay_finals <- vapply(
      c(5, 20, 60),
      \(cl) {
        utils::tail(
          models[[nm]](50, 2, years = 200, clay_pct = cl)$soc_total,
          1L
        )
      },
      numeric(1L)
    )
    testthat::expect_true(
      all(diff(clay_finals) > 0),
      label = paste(nm, "clay monotonicity")
    )
  }
  for (nm in c("icbm", "amg")) {
    testthat::expect_identical(
      models[[nm]](50, 2, years = 15, clay_pct = 5),
      models[[nm]](50, 2, years = 15, clay_pct = 60)
    )
  }
})

testthat::test_that("ICBM degenerate k_y == k_o branch is continuous and satisfies its ODE", {
  k <- 0.4
  h <- 0.13
  c_in <- 2
  soc0 <- 50

  deg <- whep:::.icbm_trajectory(
    soc0,
    c_in,
    years = 30,
    k_y = k,
    k_o = k,
    h = h
  )
  near <- whep:::.icbm_trajectory(
    soc0,
    c_in,
    years = 30,
    k_y = k,
    k_o = k + 1e-6,
    h = h
  )

  testthat::expect_true(all(is.finite(deg$soc_total)))
  testthat::expect_true(all(deg$y >= 0 & deg$o >= 0))
  testthat::expect_equal(deg$soc_total, deg$y + deg$o)
  testthat::expect_equal(deg$soc_total[1L], soc0, tolerance = 1e-12)
  # Continuity as k_o -> k_y
  testthat::expect_equal(deg$o, near$o, tolerance = 1e-4)

  # Converges to analytical steady state (1 + h) * c_in / k
  long_deg <- whep:::.icbm_trajectory(
    soc0,
    c_in,
    years = 200,
    k_y = k,
    k_o = k,
    h = h
  )
  testthat::expect_equal(
    utils::tail(long_deg$soc_total, 1L),
    (1 + h) * c_in / k,
    tolerance = 1e-8
  )

  # Derivative check at t = 3 on degenerate branch: dO/dt = h * k * Y(t) - k * O(t)
  y_ss <- c_in / k
  o_ss <- h * c_in / k
  y_0 <- soc0 / (1 + h)
  o_0 <- soc0 - y_0
  dt <- 1e-6
  t0 <- 3
  o_pair <- whep:::.icbm_old_series(
    c(t0, t0 + dt),
    o_ss,
    o_0,
    y_ss,
    y_0,
    k,
    k,
    h
  )
  y_t0 <- y_ss + (y_0 - y_ss) * exp(-k * t0)
  testthat::expect_equal(
    (o_pair[2L] - o_pair[1L]) / dt,
    h * k * y_t0 - k * o_pair[1L],
    tolerance = 1e-5
  )
})

testthat::test_that("AMG pattern precedence, exact trajectory, steady_state at cm=0, and f_iom guard work", {
  # Every row in whep::amg_h_by_input_type obeys documented precedence
  testthat::expect_equal(whep:::.amg_h("green manure"), 0.20)
  testthat::expect_equal(whep:::.amg_h("mineral + manure"), 0.30)
  testthat::expect_equal(whep:::.amg_h("manure and mineral"), 0.30)
  testthat::expect_equal(whep:::.amg_h("no_straw_no_fym"), 0.10)
  testthat::expect_equal(whep:::.amg_h("FYM"), 0.40)
  testthat::expect_equal(whep:::.amg_h("Compost"), 0.40)
  testthat::expect_equal(whep:::.amg_h("slurry"), 0.40)
  testthat::expect_equal(whep:::.amg_h("straw_returned"), 0.13)
  testthat::expect_equal(whep:::.amg_h("mineral"), 0.13)
  testthat::expect_equal(whep:::.amg_h("unrecognised_woodchips"), 0.15)
  testthat::expect_equal(whep:::.amg_h(NULL), 0.15)
  testthat::expect_equal(whep:::.amg_h(NA_character_), 0.15)

  # .amg_init aborts when f_iom >= 1 under steady_state
  testthat::expect_error(
    whep:::.amg_init(50, 10, 1, "steady_state"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.amg_init(50, 10, 1.2, "steady_state"),
    class = "rlang_error"
  )

  # steady_state with climate_modifier = 0 starts at 0 and accumulates h * input * t
  ss_cm0 <- whep::calculate_soc_amg(
    50,
    2,
    years = 5,
    climate_modifier = 0,
    init_mode = "steady_state"
  )
  testthat::expect_true(all(ss_cm0$cs == 0))
  testthat::expect_equal(ss_cm0$ca, 0.15 * 2 * seq.int(0L, 5L))
})

testthat::test_that("HSOC clamping, recurrence identity, RothC operators, and Century ODE equilibrium hold", {
  testthat::skip_if_not_installed("deSolve")

  # HSOC humification_fraction > 1 clamped to 1 => fresh_in == 0, fresh == 0
  hf_hi <- whep::calculate_soc_hsoc(
    50,
    2,
    years = 10,
    humification_fraction = 1.5
  )
  testthat::expect_true(all(hf_hi$fresh == 0))
  testthat::expect_true(all(hf_hi$humus > 0))
  # humification_fraction == 0 => humus == 0
  hf_lo <- whep::calculate_soc_hsoc(
    50,
    2,
    years = 10,
    humification_fraction = 0
  )
  testthat::expect_true(all(hf_lo$humus == 0))
  testthat::expect_true(all(hf_lo$fresh > 0))
  # Exact annual linear recurrence on both pools
  tr <- whep::calculate_soc_hsoc(50, 2, years = 10, humification_fraction = 0.3)
  k_f <- whep:::.soc_param("hsoc", "fresh", "decomposition_rate")
  k_h <- whep:::.soc_param("hsoc", "humus", "decomposition_rate")
  testthat::expect_equal(
    tr$fresh[-1L],
    tr$fresh[-11L] * (1 - k_f) + 2 * 0.7,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    tr$humus[-1L],
    tr$humus[-11L] * (1 - k_h) + 2 * 0.3,
    tolerance = 1e-12
  )

  # RothC splits satisfy mass-partition and BIO:HUM = 46:54 invariants across clays
  for (cl in c(0, 10, 23.4, 50, 100)) {
    sp <- whep:::.rothc_splits(cl)
    testthat::expect_equal(sp$frac_dpm + sp$frac_rpm, 1)
    testthat::expect_equal(
      sp$frac_bio / sp$frac_hum,
      46 / 54,
      tolerance = 1e-12
    )
    testthat::expect_gt(sp$frac_bio + sp$frac_hum, 0)
    testthat::expect_lt(sp$frac_bio + sp$frac_hum, 1)
  }

  # RothC active-pool equilibrium is independent of initial stock seed
  rc_lo <- whep::calculate_soc_rothc(10, 2, years = 2000, clay_pct = 20)
  rc_hi <- whep::calculate_soc_rothc(200, 2, years = 2000, clay_pct = 20)
  act_lo <- utils::tail(rc_lo$dpm + rc_lo$rpm + rc_lo$bio + rc_lo$hum, 1L)
  act_hi <- utils::tail(rc_hi$dpm + rc_hi$rpm + rc_hi$bio + rc_hi$hum, 1L)
  testthat::expect_equal(act_lo, act_hi, tolerance = 1e-6)

  # .rothc_affine_power: 0 steps gives identity; 7 steps matches explicit iteration
  mat <- diag(c(0.5, 0.8, 0.9, 0.99))
  vec <- c(1, 2, 0, 0)
  p0 <- whep:::.rothc_affine_power(mat, vec, 0L)
  testthat::expect_equal(p0$mat, diag(4))
  testthat::expect_equal(p0$vec, numeric(4L))
  p7 <- whep:::.rothc_affine_power(mat, vec, 7L)
  s <- c(10, 20, 5, 30)
  s_ref <- s
  for (i in seq_len(7L)) {
    s_ref <- as.numeric(mat %*% s_ref) + vec
  }
  testthat::expect_equal(
    as.numeric(p7$mat %*% s) + p7$vec,
    s_ref,
    tolerance = 1e-12
  )

  # Century texture clamping on out-of-range clay/silt and ODE convergence to closed form
  tx_neg <- whep:::.century_texture(-10, -5, ls = 0.5, ln = 40)
  tx_zero <- whep:::.century_texture(0, 0, ls = 0.5, ln = 40)
  testthat::expect_equal(tx_neg, tx_zero)
  tx_hi <- whep:::.century_texture(120, 0, ls = 0.5, ln = 40)
  tx_100 <- whep:::.century_texture(100, 0, ls = 0.5, ln = 40)
  testthat::expect_equal(tx_hi, tx_100)

  cent_long <- whep::calculate_soc_century(
    50,
    2,
    years = 5000,
    clay_pct = 25,
    silt_pct = 28.2,
    climate_modifier = 1
  )
  cent_eq <- whep:::.cb_century_equilibrium(2, 1, 25, 28.2)
  testthat::expect_equal(
    utils::tail(cent_long$soc_total, 1L),
    cent_eq,
    tolerance = 1e-8
  )
  # Century stays positive and bounded under aggressive climate modifiers
  for (cm in c(5, 10)) {
    c_aggr <- whep::calculate_soc_century(
      60,
      3,
      years = 50,
      clay_pct = 20,
      climate_modifier = cm
    )
    testthat::expect_true(all(is.finite(c_aggr$soc_total)))
    testthat::expect_true(all(c_aggr$soc_total > 0))
    testthat::expect_true(all(c_aggr$soc_total < 60 + 3 * 50))
  }

  # Unknown parameter lookup returns empty named vector
  testthat::expect_identical(
    whep:::.soc_rates_named("nonexistent", "x"),
    stats::setNames(numeric(0L), character(0L))
  )
})

testthat::test_that("calculate_soc_century handles years = 0 and default clay_pct = NA cleanly", {
  testthat::skip_if_not_installed("deSolve")

  # years = 0 returns 1-row year-0 tibble matching all 5 sibling models
  yr0 <- testthat::expect_no_warning(
    whep::calculate_soc_century(37.5, 2, years = 0, clay_pct = 20)
  )
  testthat::expect_identical(nrow(yr0), 1L)
  testthat::expect_named(
    yr0,
    c("year", "str", "met", "act", "slw", "pas", "soc_total")
  )
  testthat::expect_equal(yr0$year, 0)
  testthat::expect_equal(yr0$soc_total, 37.5, tolerance = 1e-10)
  testthat::expect_equal(
    yr0$str + yr0$met + yr0$act + yr0$slw + yr0$pas,
    37.5,
    tolerance = 1e-10
  )

  # years = 0 with default clay_pct = NA still returns clean year-0 row
  yr0_na <- testthat::expect_no_warning(
    whep::calculate_soc_century(37.5, 2, years = 0, clay_pct = NA)
  )
  testthat::expect_identical(nrow(yr0_na), 1L)
  testthat::expect_equal(yr0_na$soc_total, 37.5, tolerance = 1e-10)

  # Default clay_pct = NA returns clean (years + 1)-row NA trajectory matching RothC
  na_cent <- testthat::expect_no_warning(
    whep::calculate_soc_century(50, 2, years = 5)
  )
  testthat::expect_identical(nrow(na_cent), 6L)
  testthat::expect_equal(na_cent$year, seq.int(0L, 5L))
  testthat::expect_equal(na_cent$soc_total[1L], 50, tolerance = 1e-10)
  testthat::expect_true(all(is.na(na_cent$soc_total[-1L])))
  testthat::expect_true(all(is.na(na_cent$str[-1L])))
  testthat::expect_true(all(is.na(na_cent$met[-1L])))
  testthat::expect_true(all(is.na(na_cent$act[-1L])))
  testthat::expect_true(all(is.na(na_cent$slw[-1L])))
  testthat::expect_true(all(is.na(na_cent$pas[-1L])))
})

testthat::test_that("all six SOC models reject invalid years, invalid climate_modifier, and malformed AMG c_input_type", {
  testthat::skip_if_not_installed("deSolve")
  models <- list(
    hsoc = whep::calculate_soc_hsoc,
    rothc = whep::calculate_soc_rothc,
    icbm = whep::calculate_soc_icbm,
    amg = whep::calculate_soc_amg,
    century = whep::calculate_soc_century,
    lpjml = whep::calculate_soc_lpjml
  )

  bad_years <- list(-1, -5L, NA_real_, Inf, 1.5, c(1, 2), numeric(0L), "5")
  bad_cm <- list(NA, NA_real_, NaN, Inf, -0.1, c(1, 2), numeric(0L), "1")

  for (nm in names(models)) {
    fn <- models[[nm]]
    for (y in bad_years) {
      testthat::expect_error(
        fn(50, 2, years = y, clay_pct = 20),
        class = "whep_soc_invalid_input",
        label = paste(nm, "bad years")
      )
    }
    for (cm in bad_cm) {
      testthat::expect_error(
        fn(50, 2, years = 3, clay_pct = 20, climate_modifier = cm),
        class = "whep_soc_invalid_input",
        label = paste(nm, "bad climate_modifier")
      )
    }
  }

  # .amg_h rejects length-0, length > 1, and non-character c_input_type
  testthat::expect_error(
    whep:::.amg_h(character(0L)),
    class = "whep_soc_invalid_input"
  )
  testthat::expect_error(
    whep:::.amg_h(c("manure", "straw")),
    class = "whep_soc_invalid_input"
  )
  testthat::expect_error(
    whep:::.amg_h(123),
    class = "whep_soc_invalid_input"
  )
  testthat::expect_error(
    whep::calculate_soc_amg(
      50,
      2,
      years = 3,
      c_input_type = c("manure", "straw")
    ),
    class = "whep_soc_invalid_input"
  )
})
