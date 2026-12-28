test_that("soc_rate_modifier_rothc matches a hand-computed value at 15 C", {
  # Single month, temp 15 C, positive water surplus (so TSMD stays 0, b = 1),
  # bare soil (cover = 0, so c = 1). a = 47.91 / (1 + exp(106.06 / 33.27)).
  a <- 47.91 / (1 + exp(106.06 / (15 + 18.27)))
  out <- whep::soc_rate_modifier_rothc(
    temp_c = 15,
    water_minus_pet_mm = 20,
    clay_pct = 20,
    soil_cover = 0
  )
  testthat::expect_equal(out, a)
  testthat::expect_equal(out, 1.898446, tolerance = 1e-5)
})

test_that("soc_rate_modifier_rothc cover and deficit lower the modifier", {
  covered <- whep::soc_rate_modifier_rothc(
    temp_c = 15,
    water_minus_pet_mm = 20,
    clay_pct = 20,
    soil_cover = 1
  )
  bare <- whep::soc_rate_modifier_rothc(
    temp_c = 15,
    water_minus_pet_mm = 20,
    clay_pct = 20,
    soil_cover = 0
  )
  # c = 0.6 when fully covered, 1.0 when bare.
  testthat::expect_equal(covered / bare, 0.6, tolerance = 1e-8)
  # A sustained moisture deficit drives b below 1, lowering abc.
  dry <- whep::soc_rate_modifier_rothc(
    temp_c = rep(15, 6),
    water_minus_pet_mm = rep(-60, 6),
    clay_pct = 20,
    soil_cover = 0
  )
  testthat::expect_lt(dry, bare)
})

test_that("soc_rate_modifier_rothc is zero below its temperature domain", {
  out <- whep::soc_rate_modifier_rothc(
    temp_c = c(-30, -18.27),
    water_minus_pet_mm = c(20, 20),
    clay_pct = 20,
    soil_cover = 0
  )
  testthat::expect_equal(out, rep(0, length(out)))
})

test_that("soc_rate_modifier_icbm re_temp equals 1 at 30 C", {
  # Normalization property (reclim 30-degree anchor): with theta in the plateau
  # and temp at 30 C, re = re_wat * re_temp / 0.1056855 reduces to re_temp = 1
  # divided by the normalizer when re_wat = 1.
  out <- whep::soc_rate_modifier_icbm(
    temp_c = 30,
    theta = 0.30,
    t_field = 0.30,
    t_wilt = 0.10,
    porosity = 0.45
  )
  testthat::expect_equal(out, 1 / 0.1056855, tolerance = 1e-6)
})

test_that("soc_rate_modifier_icbm zeroes below Tmin", {
  out <- whep::soc_rate_modifier_icbm(
    temp_c = -5,
    theta = 0.30,
    t_field = 0.30,
    t_wilt = 0.10,
    porosity = 0.45
  )
  testthat::expect_equal(out, 0)
})

test_that("soc_rate_modifier_amg f_t equals 1 at 15 C", {
  # Normalization property: f(T) is normalized so f(T_Ref = 15) = 1. With the
  # zero water-balance moisture term factored out, the modifier at 15 C is
  # f_h(0) = 1 / (1 + 0.03). The temperature factor alone must be exactly 1.
  out <- whep::soc_rate_modifier_amg(temp_c = 15, water_balance_mm = 0)
  f_h0 <- 1 / (1 + 0.03)
  testthat::expect_equal(out / f_h0, 1, tolerance = 1e-6)
})

test_that("soc_rate_modifier_amg zeroes below 0 C", {
  out <- whep::soc_rate_modifier_amg(temp_c = -2, water_balance_mm = 100)
  testthat::expect_equal(out, 0)
})

test_that("soc_rate_modifier_century t_factor equals 1 at 35 C", {
  # Normalization property: the Poisson temperature factor peaks at 1 at the
  # 35-degree optimum. Pick precip = pet so the moisture logistic is constant,
  # then divide it out.
  out <- whep::soc_rate_modifier_century(
    temp_c = 35,
    precip_mm = 50,
    pet_mm = 50
  )
  w <- 1 / (1 + 30 * exp(-8.5))
  testthat::expect_equal(out / w, 1, tolerance = 1e-8)
})

test_that("soc_rate_modifier_century moisture rises with precip", {
  wet <- whep::soc_rate_modifier_century(
    temp_c = 35,
    precip_mm = 100,
    pet_mm = 50
  )
  dry <- whep::soc_rate_modifier_century(
    temp_c = 35,
    precip_mm = 20,
    pet_mm = 50
  )
  testthat::expect_gt(wet, dry)
})

test_that("soc_rate_modifier_century is finite above its maximum temperature", {
  out <- whep::soc_rate_modifier_century(
    temp_c = c(45, 46, 60),
    precip_mm = c(50, 50, 50),
    pet_mm = c(50, 50, 50)
  )
  testthat::expect_true(all(is.finite(out)))
  testthat::expect_equal(out, rep(0, length(out)))
})

test_that("the LPJmL temperature response is 1 at its 10-degree reference", {
  # LPJmL's rate constants are quoted "at 10 degrees C", and that phrase is only
  # meaningful because g(10) = exp(0) = 1 identically: the 10 added to the 46.02
  # temp_response parameter is what makes 56.02 the reciprocal reference.
  testthat::expect_equal(whep:::.lpjml_temperature_factor(10), 1)
  # Unbounded above, and steep: Schaphoff et al. (2018) Eq. 45.
  testthat::expect_equal(
    whep:::.lpjml_temperature_factor(20),
    2.3032,
    tolerance = 1e-4
  )
  testthat::expect_equal(
    whep:::.lpjml_temperature_factor(30),
    4.2593,
    tolerance = 1e-4
  )
  # Held flat above 40 and off below -15, as the source does.
  testthat::expect_equal(
    whep:::.lpjml_temperature_factor(50),
    whep:::.lpjml_temperature_factor(40)
  )
  testthat::expect_equal(whep:::.lpjml_temperature_factor(-20), 0)
})

test_that("the LPJmL moisture response is not normalised and peaks below 1", {
  # Unlike the temperature term this one is normalised at nothing: it peaks at
  # 0.937 near a degree of saturation of 0.64, so the nominal decomposition rate
  # is never actually attained.
  theta <- seq(0, 1, by = 1e-4)
  f <- whep:::.lpjml_moisture_factor(theta)
  testthat::expect_equal(max(f), 0.93706, tolerance = 1e-4)
  testthat::expect_lt(max(f), 1)
  testthat::expect_equal(whep:::.lpjml_moisture_factor(0), 0.04021601)
})

test_that("the LPJmL response is capped at 1, per step and not on the mean", {
  # The cap is in LPJmL's source, not in its published equations, and it binds
  # from about 10.7 degrees at optimal moisture -- so every warm, well-watered
  # cell decomposes at exactly its nominal rate.
  testthat::expect_equal(whep::soc_rate_modifier_lpjml(25, 0.6431), 1)
  testthat::expect_equal(whep::soc_rate_modifier_lpjml(40, 0.6431), 1)
  # Capping each step then averaging is a different function from averaging then
  # capping: a cold month cannot be offset by an uncapped hot one.
  per_step <- whep::soc_rate_modifier_lpjml(c(0, 30), c(0.6431, 0.6431))
  on_mean <- min(
    mean(
      whep:::.lpjml_temperature_factor(c(0, 30)) *
        whep:::.lpjml_moisture_factor(c(0.6431, 0.6431))
    ),
    1
  )
  testthat::expect_false(isTRUE(all.equal(per_step, on_mean)))
  testthat::expect_lt(per_step, on_mean)
})

test_that("soc_rate_modifier_rothc rescales TSMD with depth and clay", {
  testthat::expect_identical(whep:::.soc_topsoil_depth_m(), 0.3)

  # Canonical 0-23 cm RothC depth has a smaller moisture buffer than 0-30 cm,
  # so the same sustained deficit drives b lower at 0.23 m than at 0.30 m.
  deficit <- rep(-15, 4)
  temps <- rep(15, 4)
  mod_23 <- whep::soc_rate_modifier_rothc(
    temp_c = temps,
    water_minus_pet_mm = deficit,
    clay_pct = 20,
    soil_cover = 0,
    soil_depth_m = 0.23
  )
  mod_30 <- whep::soc_rate_modifier_rothc(
    temp_c = temps,
    water_minus_pet_mm = deficit,
    clay_pct = 20,
    soil_cover = 0,
    soil_depth_m = 0.30
  )
  testthat::expect_lt(mod_23, mod_30)

  # Higher clay (up to 65%) deepens max_tsmd, increasing moisture retention.
  mod_sandy <- whep::soc_rate_modifier_rothc(
    temp_c = temps,
    water_minus_pet_mm = deficit,
    clay_pct = 5,
    soil_cover = 0
  )
  mod_clay <- whep::soc_rate_modifier_rothc(
    temp_c = temps,
    water_minus_pet_mm = deficit,
    clay_pct = 50,
    soil_cover = 0
  )
  testthat::expect_lt(mod_sandy, mod_clay)
})

test_that("soc_rate_modifier_rothc TSMD floors at 0.2, recovers, and respects cover vector", {
  # Extreme drought pushes TSMD to max_tsmd and floors b at 0.2.
  max_tsmd <- 0.3 * 100 * (-(20 + 1.3 * 20 - 0.01 * 20^2)) / 23
  b_dry <- whep:::.rothc_moisture_factor(rep(-500, 6), max_tsmd)
  testthat::expect_equal(b_dry, rep(0.2, 6), tolerance = 1e-12)

  # Positive water surplus restores TSMD back to 0 (never above 0) so b = 1.
  tsmd_seq <- whep:::.rothc_accumulate_tsmd(c(-30, -30, 100, -10), max_tsmd)
  testthat::expect_equal(tsmd_seq, c(-30, max(-60, max_tsmd), 0, -10))
  testthat::expect_true(all(tsmd_seq <= 0 & tsmd_seq >= max_tsmd))
  b_seq <- whep:::.rothc_moisture_factor(c(-30, -30, 100, -10), max_tsmd)
  testthat::expect_true(all(b_seq >= 0.2 & b_seq <= 1))
  testthat::expect_equal(b_seq[3L], 1)

  # Monthly varying soil_cover and NA temperature handling.
  a15 <- 47.91 / (1 + exp(106.06 / (15 + 18.27)))
  out_cov <- whep::soc_rate_modifier_rothc(
    temp_c = c(15, 15, 15),
    water_minus_pet_mm = c(10, 10, 10),
    clay_pct = 20,
    soil_cover = c(0, 0.5, 1)
  )
  testthat::expect_equal(
    out_cov,
    a15 * mean(c(1.0, 0.8, 0.6)),
    tolerance = 1e-12
  )

  out_na <- whep::soc_rate_modifier_rothc(
    temp_c = c(15, NA_real_, 15),
    water_minus_pet_mm = c(10, 10, 10),
    clay_pct = 20,
    soil_cover = 0
  )
  testthat::expect_equal(out_na, a15, tolerance = 1e-12)

  # Monotonicity in temperature and universal non-negativity.
  t_grid <- c(-50, -18.27, -10, 0, 10, 20, 35, 50)
  vals <- vapply(
    t_grid,
    \(t) whep::soc_rate_modifier_rothc(t, 10, 20, 0),
    numeric(1L)
  )
  testthat::expect_true(all(is.finite(vals) & vals >= 0))
  testthat::expect_true(all(diff(vals[-1L]) > 0))
})

test_that("soc_rate_modifier_icbm covers all four moisture regimes and temperature curve", {
  # Cover both orderings of topt and t_field: at 0.30 topt exceeds t_field,
  # while at 0.40 t_field exceeds topt.
  for (tf in c(0.30, 0.40)) {
    tw <- 0.10
    por <- 0.50
    topt <- 0.2 + 1.26 * tf^2.03
    tth <- 0.0965 * log(tw) + 0.3
    lo <- min(topt, tf)
    hi <- max(topt, tf)

    theta_dry <- tth - 0.02
    theta_ramp <- (tth + lo) / 2
    theta_plat <- (lo + hi) / 2
    theta_wet <- (hi + por) / 2
    thetas <- c(theta_dry, theta_ramp, theta_plat, theta_wet, por, 1.5)
    f <- whep:::.icbm_moisture_factor(thetas, tf, tw, por)

    testthat::expect_equal(f[1L], 0, tolerance = 1e-12)
    testthat::expect_equal(f[2L], 0.5, tolerance = 1e-12)
    testthat::expect_equal(f[3L], 1, tolerance = 1e-12)
    testthat::expect_equal(f[4L], 0.75, tolerance = 1e-12)
    testthat::expect_equal(f[5L], 0.5, tolerance = 1e-12)
    testthat::expect_equal(f[6L], 0, tolerance = 1e-12)
    testthat::expect_true(all(f >= 0 & f <= 1))
  }

  # Exact temperature threshold at -3.78 C, quadratic scaling, and NA skipping.
  at_tmin <- whep::soc_rate_modifier_icbm(-3.78, 0.30, 0.30, 0.10, 0.45)
  testthat::expect_equal(at_tmin, 0, tolerance = 1e-12)

  m10 <- whep::soc_rate_modifier_icbm(10, 0.30, 0.30, 0.10, 0.45)
  m20 <- whep::soc_rate_modifier_icbm(20, 0.30, 0.30, 0.10, 0.45)
  testthat::expect_equal(
    m20 / m10,
    ((20 + 3.78) / (10 + 3.78))^2,
    tolerance = 1e-12
  )

  multi <- whep::soc_rate_modifier_icbm(
    temp_c = c(10, NA_real_, 20),
    theta = c(0.30, 0.30, 0.30),
    t_field = 0.30,
    t_wilt = 0.10,
    porosity = 0.45
  )
  testthat::expect_equal(multi, (m10 + m20) / 2, tolerance = 1e-12)
})

test_that("soc_rate_modifier_amg respects 0 C boundary, monotonicity, and bounds", {
  # Below 0 C is zero; at 0 C the logistic is strictly positive.
  testthat::expect_equal(whep::soc_rate_modifier_amg(-1e-6, 0), 0)
  at_zero <- whep::soc_rate_modifier_amg(0, 0)
  exp_zero <- (25 / (1 + 24 * exp(0.120 * 15))) * (1 / 1.03)
  testthat::expect_equal(at_zero, exp_zero, tolerance = 1e-12)
  testthat::expect_gt(at_zero, 0)

  # Temperature factor strictly increases on [0, 50] and stays in [0, 25).
  t_seq <- c(0, 5, 15, 25, 40, 60)
  ft <- whep:::.amg_temperature_factor(t_seq)
  testthat::expect_true(all(ft > 0 & ft < 25))
  testthat::expect_true(all(diff(ft) > 0))

  # Moisture factor strictly increases with water balance and stays in (0, 1).
  wb_seq <- c(-1000, -500, 0, 500, 1000)
  fh <- whep:::.amg_moisture_factor(wb_seq)
  testthat::expect_true(all(fh > 0 & fh < 1))
  testthat::expect_true(all(diff(fh) > 0))

  # Multi-step average ignores NA entries.
  m1 <- whep::soc_rate_modifier_amg(10, -200)
  m2 <- whep::soc_rate_modifier_amg(20, 200)
  avg <- whep::soc_rate_modifier_amg(c(10, NA_real_, 20), c(-200, 0, 200))
  testthat::expect_equal(avg, (m1 + m2) / 2, tolerance = 1e-12)
})

test_that("soc_rate_modifier_century obeys [0, 1] bounds, unimodal optimum, and NA handling", {
  # Unimodal temperature curve peaks at 1 at 35 C and is strictly lower on both sides.
  t_grid <- c(-20, 0, 15, 25, 35, 40, 44, 45, 55)
  tf <- whep:::.century_temperature_factor(t_grid)
  testthat::expect_true(all(is.finite(tf) & tf >= 0 & tf <= 1))
  testthat::expect_equal(tf[t_grid == 35], 1, tolerance = 1e-12)
  testthat::expect_lt(tf[t_grid == 25], 1)
  testthat::expect_lt(tf[t_grid == 40], 1)
  testthat::expect_equal(tf[t_grid >= 45], c(0, 0))

  # Zero precipitation gives moisture factor 1 / (1 + 30) = 1/31.
  dry0 <- whep::soc_rate_modifier_century(35, precip_mm = 0, pet_mm = 50)
  testthat::expect_equal(dry0, 1 / 31, tolerance = 1e-12)

  # Universal [0, 1] bound over a temperature x precip grid.
  grid <- tidyr::expand_grid(
    temp_c = c(-15, 5, 20, 35, 44, 50),
    precip_mm = c(0, 20, 80, 300),
    pet_mm = c(10, 100)
  )
  mods <- purrr::pmap_dbl(
    grid,
    \(temp_c, precip_mm, pet_mm) {
      whep::soc_rate_modifier_century(temp_c, precip_mm, pet_mm)
    }
  )
  testthat::expect_true(all(is.finite(mods) & mods >= 0 & mods <= 1))

  # Multi-month mean with NA skipping.
  c1 <- whep::soc_rate_modifier_century(20, 40, 60)
  c2 <- whep::soc_rate_modifier_century(30, 80, 60)
  c_avg <- whep::soc_rate_modifier_century(
    c(20, NA_real_, 30),
    c(40, 50, 80),
    c(60, 60, 60)
  )
  testthat::expect_equal(c_avg, (c1 + c2) / 2, tolerance = 1e-12)
})

test_that("soc_rate_modifier_lpjml stays in [0, 1] across boundaries and extreme inputs", {
  # Exact -15 C lower cutoff: -15 is positive, -15.01 is zero.
  testthat::expect_gt(whep:::.lpjml_temperature_factor(-15), 0)
  testthat::expect_equal(whep:::.lpjml_temperature_factor(-15.01), 0)

  # Waterlogged saturation (theta = 1) matches Eq. 96 constant ~0.02344221.
  testthat::expect_equal(
    whep:::.lpjml_moisture_factor(1),
    0.04021601 - 5.00505434 + 4.26937932 + 0.71890122,
    tolerance = 1e-12
  )

  # Uncapped exact match at T = 10 C (g = 1) and theta = 0.5 (f < 1).
  testthat::expect_equal(
    whep::soc_rate_modifier_lpjml(10, 0.5),
    whep:::.lpjml_moisture_factor(0.5),
    tolerance = 1e-12
  )

  # Oversaturated theta > 1 produces negative cubic clamped to 0.
  testthat::expect_lt(whep:::.lpjml_moisture_factor(1.2), 0)
  testthat::expect_equal(whep::soc_rate_modifier_lpjml(20, 1.2), 0)

  # Universal [0, 1] invariant over extreme grid and NA skipping.
  grid <- tidyr::expand_grid(
    temp_soil_c = c(-30, -15.01, -15, 0, 10, 25, 40, 80),
    theta = c(0, 0.25, 0.64, 1.0, 1.2)
  )
  vals <- purrr::pmap_dbl(
    grid,
    \(temp_soil_c, theta) whep::soc_rate_modifier_lpjml(temp_soil_c, theta)
  )
  testthat::expect_true(all(is.finite(vals) & vals >= 0 & vals <= 1))

  m1 <- whep::soc_rate_modifier_lpjml(5, 0.4)
  m2 <- whep::soc_rate_modifier_lpjml(10, 0.5)
  testthat::expect_equal(
    whep::soc_rate_modifier_lpjml(c(5, NA_real_, 10), c(0.4, 0.5, 0.5)),
    (m1 + m2) / 2,
    tolerance = 1e-12
  )
})

test_that("empty vectors preserve double type and zero length in SOC helpers", {
  testthat::expect_identical(
    whep:::.amg_temperature_factor(numeric(0)),
    numeric(0)
  )
  testthat::expect_identical(
    whep:::.lpjml_temperature_factor(numeric(0)),
    numeric(0)
  )
  testthat::expect_identical(
    whep:::.century_temperature_factor(numeric(0)),
    numeric(0)
  )
  testthat::expect_identical(
    whep:::.rothc_accumulate_tsmd(numeric(0), -50),
    numeric(0)
  )
  testthat::expect_identical(
    whep:::.rothc_moisture_factor(numeric(0), -50),
    numeric(0)
  )
  testthat::expect_identical(
    whep:::.icbm_moisture_factor(numeric(0), 0.30, 0.10, 0.45),
    numeric(0)
  )
  testthat::expect_identical(
    whep:::.icbm_moisture_factor(0.25, numeric(0), 0.10, 0.45),
    numeric(0)
  )
})

test_that("RothC TSMD handles vector max_tsmd and rejects invalid depth or floor", {
  # Per-step max_tsmd must apply month-by-month rather than collapsing via max().
  tsmd_vec <- whep:::.rothc_accumulate_tsmd(
    c(-10, -50, -10),
    c(-30, -80, -40)
  )
  testthat::expect_equal(tsmd_vec, c(-10, -60, -40), tolerance = 1e-12)

  # An NA max_tsmd in month 2 must not poison month 1.
  tsmd_na <- whep:::.rothc_accumulate_tsmd(c(-10, -20), c(-50, NA_real_))
  testthat::expect_equal(tsmd_na[1L], -10, tolerance = 1e-12)
  testthat::expect_true(is.na(tsmd_na[2L]))

  # Non-negative or non-finite max_tsmd aborts cleanly.
  purrr::walk(list(0, 10, Inf, -Inf), function(bad_floor) {
    testthat::expect_error(
      whep:::.rothc_moisture_factor(c(10, -20), bad_floor),
      class = "whep_soc_climate_input"
    )
  })

  # Invalid soil_depth_m or out-of-domain clay yielding max_tsmd >= 0 aborts.
  bad_depths <- list(0, -0.3, NA_real_, Inf, c(0.2, 0.3), "0.3")
  purrr::walk(bad_depths, function(d) {
    testthat::expect_error(
      whep::soc_rate_modifier_rothc(15, 20, 20, 0, soil_depth_m = d),
      class = "whep_soc_climate_input"
    )
  })
  testthat::expect_error(
    whep::soc_rate_modifier_rothc(15, 20, 200, 0),
    class = "whep_soc_climate_input"
  )
})

test_that(".icbm_moisture_factor() recycles mixed scalar/vector inputs cleanly", {
  res_tf <- whep:::.icbm_moisture_factor(0.25, c(0.20, 0.30), 0.10, 0.45)
  exp_tf <- c(
    whep:::.icbm_moisture_factor(0.25, 0.20, 0.10, 0.45),
    whep:::.icbm_moisture_factor(0.25, 0.30, 0.10, 0.45)
  )
  testthat::expect_equal(res_tf, exp_tf, tolerance = 1e-12)

  res_por <- whep:::.icbm_moisture_factor(0.40, 0.30, 0.10, c(0.45, 0.50))
  exp_por <- c(
    whep:::.icbm_moisture_factor(0.40, 0.30, 0.10, 0.45),
    whep:::.icbm_moisture_factor(0.40, 0.30, 0.10, 0.50)
  )
  testthat::expect_equal(res_por, exp_por, tolerance = 1e-12)

  res_tw <- whep:::.icbm_moisture_factor(0.25, 0.30, c(0.05, 0.10), 0.45)
  exp_tw <- c(
    whep:::.icbm_moisture_factor(0.25, 0.30, 0.05, 0.45),
    whep:::.icbm_moisture_factor(0.25, 0.30, 0.10, 0.45)
  )
  testthat::expect_equal(res_tw, exp_tw, tolerance = 1e-12)

  testthat::expect_error(
    whep:::.icbm_moisture_factor(
      c(0.25, 0.35),
      0.30,
      c(0.05, 0.10, 0.15),
      0.45
    ),
    class = "whep_soc_climate_input"
  )
})

test_that("SOC rate modifiers reject mismatched lengths and non-numeric drivers", {
  # Silent multiple-length recycling (4 vs 2), non-multiple (3 vs 2), empty vs
  # non-empty (2 vs 0), and non-numeric strings must all abort loudly.
  testthat::expect_error(
    whep::soc_rate_modifier_rothc(rep(15, 4L), c(10, -10), 20, 0),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_rothc(c(10, 15, 20), c(10, 20), 20, 0),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_rothc(c(10, 15), numeric(0), 20, 0),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_rothc("15", 20, 20, 0),
    class = "whep_soc_climate_input"
  )

  testthat::expect_error(
    whep::soc_rate_modifier_icbm(rep(15, 4L), c(0.2, 0.3), 0.30, 0.10, 0.45),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_icbm("15", 0.25, 0.30, 0.10, 0.45),
    class = "whep_soc_climate_input"
  )

  testthat::expect_error(
    whep::soc_rate_modifier_amg(rep(15, 4L), c(-100, 100)),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_amg("15", 0),
    class = "whep_soc_climate_input"
  )

  testthat::expect_error(
    whep::soc_rate_modifier_century(rep(20, 4L), c(40, 60), c(50, 70)),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_century("20", 40, 50),
    class = "whep_soc_climate_input"
  )

  testthat::expect_error(
    whep::soc_rate_modifier_lpjml(rep(10, 4L), c(0.3, 0.5)),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_lpjml("10", 0.5),
    class = "whep_soc_climate_input"
  )
})

test_that(".century_temperature_factor() evaluates cleanly to 0 at -Inf", {
  testthat::expect_identical(whep:::.century_temperature_factor(-Inf), 0)
  testthat::expect_identical(
    whep::soc_rate_modifier_century(-Inf, 50, 50),
    0
  )
})

test_that(".icbm_moisture_factor() rejects non-positive or non-finite t_wilt (whep#2233)", {
  bad_tw <- list(
    0,
    -0.05,
    -Inf,
    Inf,
    NaN,
    "0.10",
    c(0.10, 0),
    c(0.10, -0.02),
    c(0.10, Inf),
    c(0.10, NaN)
  )
  purrr::walk(bad_tw, function(tw) {
    testthat::expect_error(
      whep:::.icbm_moisture_factor(
        c(0.05, 0.25),
        t_field = 0.30,
        t_wilt = tw,
        porosity = 0.45
      ),
      class = "whep_soc_climate_input"
    )
    testthat::expect_error(
      whep::soc_rate_modifier_icbm(
        c(15, 20),
        c(0.05, 0.25),
        t_field = 0.30,
        t_wilt = tw,
        porosity = 0.45
      ),
      class = "whep_soc_climate_input"
    )
  })

  # Invalid t_wilt still aborts even when theta is empty.
  testthat::expect_error(
    whep:::.icbm_moisture_factor(numeric(0), 0.30, 0, 0.45),
    class = "whep_soc_climate_input"
  )

  # Missing NA_real_ entries are tolerated (matching .check_max_tsmd()).
  res_na <- whep:::.icbm_moisture_factor(
    c(0.25, 0.25),
    t_field = 0.30,
    t_wilt = c(0.10, NA_real_),
    porosity = 0.45
  )
  exp_valid <- whep:::.icbm_moisture_factor(0.25, 0.30, 0.10, 0.45)
  testthat::expect_equal(res_na[1L], exp_valid, tolerance = 1e-12)

  # All 12 mineral USDA soil classes remain valid and produce finite [0, 1] values.
  hyd <- whep::soil_hydraulic_by_texture
  testthat::expect_true(all(hyd$wilting_point >= 0.03))
  re_mineral <- whep:::.icbm_moisture_factor(
    theta = hyd$field_capacity,
    t_field = hyd$field_capacity,
    t_wilt = hyd$wilting_point,
    porosity = hyd$porosity
  )
  testthat::expect_true(all(
    is.finite(re_mineral) & re_mineral >= 0 & re_mineral <= 1
  ))
})

test_that(".check_max_tsmd() and soc_rate_modifier_rothc() reject NaN and non-finite clay_pct", {
  for (bad_tsmd in list(NaN, c(-30, NaN), Inf, -Inf, 0, 15, "bad")) {
    testthat::expect_error(
      whep:::.check_max_tsmd(bad_tsmd),
      class = "whep_soc_climate_input"
    )
  }

  # Plain NA_real_ remains tolerated (missing clay cells).
  testthat::expect_no_error(whep:::.check_max_tsmd(c(-30, NA_real_)))

  for (bad_clay in list(Inf, -Inf, NaN, 200, c(20, NaN))) {
    testthat::expect_error(
      whep::soc_rate_modifier_rothc(
        temp_c = rep(15, length(bad_clay)),
        water_minus_pet_mm = rep(-10, length(bad_clay)),
        clay_pct = bad_clay,
        soil_cover = 1
      ),
      class = "whep_soc_climate_input"
    )
  }

  # Valid [0, 100] clay_pct boundaries produce finite positive modifiers.
  for (ok_clay in c(0, 20, 65, 100)) {
    m <- whep::soc_rate_modifier_rothc(
      temp_c = rep(15, 12L),
      water_minus_pet_mm = rep(-10, 12L),
      clay_pct = ok_clay,
      soil_cover = 1
    )
    testthat::expect_true(is.finite(m) && m > 0)
  }
})
