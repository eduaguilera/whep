# Offline cross-module property and invariant test suite for the Soil Organic
# Carbon (SOC) modeling subsystem:
#   - R/soc_models.R and R/soc_dynamics.R (all 6 turnover models)
#   - R/soc_climate.R (all 5 climate rate modifiers)
#   - R/soil_carbon_inputs.R, R/carbon_inputs.R, R/soc_crop_groups.R
#   - R/carbon_humification_cn.R and R/carbon_depth_profile.R
#   - R/carbon_balance.R (multi-model gridded and polity balance)
#
# Strictly offline: zero network calls, zero pin reads, zero WHEP_* env vars.

# -- Offline fixtures & helpers -----------------------------------------------

.s6_models <- function() {
  list(
    hsoc = list(
      fn = whep::calculate_soc_hsoc,
      pools = c("fresh", "humus", "iom"),
      active = c("fresh", "humus")
    ),
    rothc = list(
      fn = whep::calculate_soc_rothc,
      pools = c("dpm", "rpm", "bio", "hum", "iom"),
      active = c("dpm", "rpm", "bio", "hum")
    ),
    icbm = list(
      fn = whep::calculate_soc_icbm,
      pools = c("y", "o"),
      active = c("y", "o")
    ),
    amg = list(
      fn = whep::calculate_soc_amg,
      pools = c("ca", "cs"),
      active = c("ca")
    ),
    century = list(
      fn = whep::calculate_soc_century,
      pools = c("str", "met", "act", "slw", "pas"),
      active = c("str", "met", "act", "slw", "pas")
    ),
    lpjml = list(
      fn = whep::calculate_soc_lpjml,
      pools = c("fast", "slow"),
      active = c("fast", "slow")
    )
  )
}

.s6_clim_drivers <- function(regime = c("warm", "cold")) {
  regime <- rlang::arg_match(regime)
  mo <- 1L:12L
  if (identical(regime, "warm")) {
    temp <- 18 + 6 * sin((mo - 4) * pi / 6)
    temp_soil <- 16 + 5 * sin((mo - 5) * pi / 6)
    precip <- rep(85, 12L)
    pet <- rep(55, 12L)
    wmp <- precip - pet
    theta_v <- rep(0.30, 12L)
    theta_sat <- rep(0.62, 12L)
  } else {
    temp <- 1 + 4 * sin((mo - 4) * pi / 6)
    temp_soil <- 0 + 3 * sin((mo - 5) * pi / 6)
    precip <- rep(18, 12L)
    pet <- rep(75, 12L)
    wmp <- precip - pet
    theta_v <- rep(0.14, 12L)
    theta_sat <- rep(0.15, 12L)
  }
  list(
    temp_c = temp,
    temp_soil_c = temp_soil,
    precip_mm = precip,
    pet_mm = pet,
    water_minus_pet_mm = wmp,
    water_balance_mm = rep(sum(wmp), 12L),
    theta = theta_v,
    theta_sat = theta_sat,
    t_field = 0.32,
    t_wilt = 0.12,
    porosity = 0.46,
    clay_pct = 24,
    soil_cover = 0.4
  )
}

.s6_cb_data <- function(
  years = 2000L:2002L,
  vanish = TRUE,
  scale_c = 1,
  raw_clim = FALSE
) {
  lu <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use,   ~area_ha,
    0.25, 0.25, 1L,         2000L, "cropland",  60,
    0.25, 0.25, 1L,         2000L, "grassland", 40,
    0.25, 0.25, 1L,         2001L, "cropland",  45,
    0.25, 0.25, 1L,         2001L, "grassland", 55,
    0.25, 0.25, 1L,         2002L, "cropland",  0,
    0.25, 0.25, 1L,         2002L, "grassland", 100,
    0.75, 0.25, 1L,         2000L, "cropland",  30,
    0.75, 0.25, 1L,         2000L, "natural",   70,
    0.75, 0.25, 1L,         2001L, "cropland",  30,
    0.75, 0.25, 1L,         2001L, "natural",   70,
    0.75, 0.25, 1L,         2002L, "cropland",  30,
    0.75, 0.25, 1L,         2002L, "natural",   70
  )
  if (!isTRUE(vanish)) {
    lu <- lu |>
      dplyr::mutate(
        area_ha = dplyr::case_when(
          lon == 0.25 & land_use == "cropland" ~ 60,
          lon == 0.25 & land_use == "grassland" ~ 40,
          .default = area_ha
        )
      )
  }
  lu <- dplyr::filter(lu, year %in% years)

  c_inputs <- lu |>
    dplyr::select("lon", "lat", "area_code", "year", "land_use") |>
    dplyr::mutate(
      c_input_mgc_ha_yr = dplyr::case_when(
        land_use == "cropland" ~ 2.8 * scale_c,
        land_use == "grassland" ~ 4.0 * scale_c,
        .default = 6.2 * scale_c
      ),
      humified_fraction = dplyr::case_when(
        land_use == "cropland" ~ 0.18,
        land_use == "grassland" ~ 0.12,
        .default = 0.325
      ),
      input_cn = dplyr::case_when(
        land_use == "cropland" ~ 45,
        land_use == "grassland" ~ 30,
        .default = 65
      )
    )

  cells <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~clay_pct,
    0.25, 0.25, 1L,         24,
    0.75, 0.25, 1L,         35
  )

  if (isTRUE(raw_clim)) {
    clim <- tidyr::expand_grid(cells, year = years, month = 1L:12L) |>
      dplyr::mutate(
        temp_c = 12 + 7 * sin((month - 4) * pi / 6),
        temp_soil_c = 11 + 5 * sin((month - 5) * pi / 6),
        precip_mm = 55 + 15 * cos(month * pi / 6),
        pet_mm = 42 + 20 * sin((month - 3) * pi / 6),
        water_minus_pet_mm = precip_mm - pet_mm,
        theta = 0.28 + 0.03 * cos(month * pi / 6),
        swc_topsoil = 0.56 + 0.06 * cos(month * pi / 6),
        t_field = 0.32,
        t_wilt = 0.12,
        porosity = 0.46
      ) |>
      dplyr::mutate(
        water_balance_mm = sum(water_minus_pet_mm),
        .by = c("lon", "lat", "area_code", "year")
      )
    return(list(land_use = lu, c_inputs = c_inputs, climate = clim))
  }

  clim <- tidyr::expand_grid(
    dplyr::select(cells, "lon", "lat", "area_code"),
    year = years
  ) |>
    dplyr::mutate(
      climate_modifier = dplyr::if_else(lon == 0.25, 0.90, 0.75)
    )
  clay <- dplyr::select(cells, "lon", "lat", "clay_pct")
  list(land_use = lu, c_inputs = c_inputs, climate = clim, clay = clay)
}

.s6_sci_data <- function(scale_c = 1, zero_crop2 = FALSE, all_zero = FALSE) {
  s1 <- if (isTRUE(all_zero)) 0 else scale_c
  s2 <- if (isTRUE(all_zero) || isTRUE(zero_crop2)) 0 else scale_c

  npp <- tibble::tibble(
    area_code = c(1L, 1L),
    item_prod_code = c("15", "27"),
    year = c(2020L, 2020L),
    residue_c_t = c(100 * s1, 50 * s2),
    residue_soil_c_t = c(60 * s1, 30 * s2),
    residue_soil_n_t = c(1.0 * s1, 0.6 * s2),
    root_c_t = c(40 * s1, 10 * s2),
    root_n_t = c(0.8 * s1, 0.2 * s2),
    weed_npp_c_t = c(10 * s1, 5 * s2),
    weed_npp_n_t = c(0.4 * s1, 0.2 * s2)
  )
  manure <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~applied_c, ~applied_n,
    2020L, "1", NA_character_, "Cropland", "15", 20 * s1, 1.2 * s1,
    2020L, "1", NA_character_, "Cropland", "27", 10 * s2, 0.6 * s2
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 0.25, 1L,         1,
    0.75, 0.25, 1L,         1
  )
  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction, ~crop_area_ha,
    0.25, 0.25, "15",            0.75,              30,
    0.75, 0.25, "15",            0.25,              10,
    0.25, 0.25, "27",            0.25,               5,
    0.75, 0.25, "27",            0.75,              15
  )
  fodder_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
    0.25, 0.25, "641",           5
  )
  list(
    npp = npp,
    manure = manure,
    country_grid = country_grid,
    crop_patterns = crop_patterns,
    fodder_patterns = fodder_patterns,
    residue_humification = whep::residue_humification
  )
}

.s6_cn_panel <- function(scale_c = 1, k_val = 0.03) {
  yrs <- c(1950L, 1951L, 1954L, 1960L, 1970L)
  tibble::tibble(
    polity_code = rep(c("ESP-1975-2025", "FRA-1945-2025"), each = length(yrs)),
    year = rep(yrs, times = 2L),
    land_use = rep(c("cropland", "natural"), each = length(yrs)),
    c_input_t_ha = rep(c(3.2, 5.4), each = length(yrs)) * scale_c,
    h_base = rep(c(0.20, 0.325), each = length(yrs)),
    k_rate = rep(k_val, 2L * length(yrs)),
    cn_ratio = c(
      seq(42, 54, length.out = length(yrs)),
      seq(65, 78, length.out = length(yrs))
    )
  )
}

# =============================================================================
# 1. ALL SIX SOC MODELS: STEADY STATE, LINEARITY, DECAY & PROVENANCE
# =============================================================================

testthat::test_that("all six SOC models converge to unique steady states", {
  reg <- .s6_models()
  c_in <- 3.0
  clay <- 25
  cm <- 1.0
  hf <- 0.3

  combos <- tibble::tibble(
    c_input_mgc_ha_yr = c_in,
    humified_fraction = hf,
    climate_modifier = cm,
    clay_pct = clay
  )
  combos_cm2 <- dplyr::mutate(combos, climate_modifier = 2 * cm)

  # Horizon long enough for every model's slowest pool to converge cleanly.
  horizons <- c(
    hsoc = 1500L,
    rothc = 1500L,
    icbm = 3000L,
    amg = 500L,
    century = 3000L,
    lpjml = 10000L
  )

  purrr::iwalk(reg, \(spec, nm) {
    yrs <- horizons[[nm]]
    lo <- spec$fn(5, c_in, years = yrs, clay_pct = clay, climate_modifier = cm)
    hi <- spec$fn(
      180,
      c_in,
      years = yrs,
      clay_pct = clay,
      climate_modifier = cm
    )

    # Active-pool steady state is unique and independent of opening stock.
    act_lo <- sum(purrr::map_dbl(spec$active, \(p) utils::tail(lo[[p]], 1L)))
    act_hi <- sum(purrr::map_dbl(spec$active, \(p) utils::tail(hi[[p]], 1L)))
    testthat::expect_equal(
      act_lo,
      act_hi,
      tolerance = 1e-3,
      label = paste(nm, "unique active steady state")
    )

    # Closed-form equilibrium in R/carbon_balance.R matches long-run limit.
    eq_cf <- whep:::.cb_closed_form_equilibrium(nm, combos)
    eq_cm2 <- whep:::.cb_closed_form_equilibrium(nm, combos_cm2)
    testthat::expect_gt(eq_cf, 0, label = paste(nm, "positive equilibrium"))
    testthat::expect_lt(
      eq_cm2,
      eq_cf,
      label = paste(nm, "higher cm lowers equilibrium")
    )

    if (nm %in% c("icbm", "century", "lpjml")) {
      testthat::expect_equal(
        utils::tail(lo$soc_total, 1L),
        eq_cf,
        tolerance = 1e-2,
        label = paste(nm, "low seed converges to closed form")
      )
      testthat::expect_equal(
        utils::tail(hi$soc_total, 1L),
        eq_cf,
        tolerance = 1e-2,
        label = paste(nm, "high seed converges to closed form")
      )
      # Exact inverse scaling of equilibrium with climate modifier.
      testthat::expect_equal(
        eq_cm2,
        eq_cf / 2,
        tolerance = 1e-11,
        label = paste(nm, "inverse cm scaling")
      )
    }

    if (nm == "amg") {
      amg_ss <- whep::calculate_soc_amg(
        50,
        c_in,
        years = 20L,
        climate_modifier = cm,
        init_mode = "steady_state"
      )
      testthat::expect_equal(
        amg_ss$soc_total,
        rep(eq_cf, 21L),
        tolerance = 1e-11
      )
      testthat::expect_equal(eq_cm2, eq_cf / 2, tolerance = 1e-11)
    }

    if (nm == "hsoc") {
      hf_eff <- whep:::.cb_hsoc_hf(hf, clay)
      k_f <- whep:::.soc_param("hsoc", "fresh", "decomposition_rate") * cm
      k_h <- whep:::.soc_param("hsoc", "humus", "decomposition_rate") * cm
      act_eq <- c_in * (1 - hf_eff) / k_f + c_in * hf_eff / k_h
      testthat::expect_equal(act_lo, act_eq, tolerance = 1e-6)
      # Seeded at exact fixed point solving active + Falloon(total) = total.
      tot_fp <- stats::uniroot(
        \(x) x - 0.049 * x^1.139 - act_eq,
        c(act_eq, 10 * act_eq)
      )$root
      stat <- whep::calculate_soc_hsoc(
        tot_fp,
        c_in,
        years = 50L,
        clay_pct = clay,
        climate_modifier = cm,
        humification_fraction = hf
      )
      testthat::expect_equal(stat$soc_total, rep(tot_fp, 51L), tolerance = 1e-8)
    }

    if (nm == "rothc") {
      act_cf <- whep:::.cdp_rothc_active_eq(c_in, cm, clay)
      testthat::expect_equal(act_lo, act_cf, tolerance = 1e-5)
    }
  })

  # Exact stationarity when seeded at steady state for linear-init models.
  for (nm in c("icbm", "lpjml")) {
    eq_val <- whep:::.cb_closed_form_equilibrium(nm, combos)
    stat <- reg[[nm]]$fn(eq_val, c_in, years = 30L, climate_modifier = cm)
    testthat::expect_equal(
      stat$soc_total,
      rep(eq_val, 31L),
      tolerance = 1e-10,
      label = paste(nm, "exact fixed-point stationarity")
    )
  }
})

testthat::test_that("all six SOC models obey linearity and physical bounds", {
  reg <- .s6_models()
  scales <- c(0.5, 2.5, 4.0)

  purrr::iwalk(reg, \(spec, nm) {
    base <- spec$fn(0, 2.0, years = 40L, clay_pct = 25, climate_modifier = 1.0)
    tol <- if (nm == "century") 1e-4 else 1e-11
    purrr::walk(scales, \(alpha) {
      scaled <- spec$fn(
        0,
        2.0 * alpha,
        years = 40L,
        clay_pct = 25,
        climate_modifier = 1.0
      )
      testthat::expect_equal(
        scaled$soc_total,
        alpha * base$soc_total,
        tolerance = tol,
        label = paste(nm, "homogeneity alpha =", alpha)
      )
      purrr::walk(spec$pools, \(p) {
        testthat::expect_equal(
          scaled[[p]],
          alpha * base[[p]],
          tolerance = tol,
          label = paste(nm, p, "pool homogeneity")
        )
      })
    })
  })

  # Linear superposition: SOC(s1 + s2, i1 + i2) == SOC(s1, i1) + SOC(s2, i2)
  # for models whose initial partition and dynamics are strictly linear.
  for (nm in c("icbm", "amg", "century", "lpjml")) {
    fn <- reg[[nm]]$fn
    r1 <- fn(20, 1.5, years = 35L, clay_pct = 25, climate_modifier = 1.1)
    r2 <- fn(45, 3.0, years = 35L, clay_pct = 25, climate_modifier = 1.1)
    r12 <- fn(65, 4.5, years = 35L, clay_pct = 25, climate_modifier = 1.1)
    tol <- if (nm == "century") 1e-4 else 1e-11
    testthat::expect_equal(
      r12$soc_total,
      r1$soc_total + r2$soc_total,
      tolerance = tol,
      label = paste(nm, "linear superposition")
    )
  }

  # Unconditionally stable models remain finite, positive, and bounded under
  # aggressive climate modifiers (cm = 4.5); HSOC tested within its discrete
  # stability domain cm < 1 / 0.48 (see eduaguilera/whep#2133).
  for (nm in c("rothc", "icbm", "amg", "century", "lpjml")) {
    out <- reg[[nm]]$fn(
      60,
      3.0,
      years = 40L,
      clay_pct = 22,
      climate_modifier = 4.5
    )
    purrr::walk(reg[[nm]]$pools, \(p) {
      testthat::expect_true(
        all(is.finite(out[[p]]) & out[[p]] >= -1e-12),
        label = paste(nm, p, "high cm non-negative")
      )
    })
    testthat::expect_true(all(out$soc_total <= 60 + 3.0 * out$year + 1e-8))
  }
  hsoc_ok <- whep::calculate_soc_hsoc(
    60,
    3.0,
    years = 40L,
    clay_pct = 22,
    climate_modifier = 1.8
  )
  testthat::expect_true(all(
    hsoc_ok$fresh >= 0 & hsoc_ok$humus >= 0 & hsoc_ok$iom >= 0
  ))
})

testthat::test_that("all six SOC models decay monotonically under zero input", {
  reg <- .s6_models()
  soc0 <- 75
  iom75 <- 0.049 * soc0^1.139
  f_iom <- whep:::.soc_param("amg", "stable", "inert_fraction")

  purrr::iwalk(reg, \(spec, nm) {
    # Zero initial stock + zero input stays identically zero forever.
    z0 <- spec$fn(0, 0, years = 25L, clay_pct = 25, climate_modifier = 1.0)
    testthat::expect_equal(z0$soc_total, rep(0, 26L), tolerance = 1e-14)

    # Positive initial stock with zero input decays toward inert pool.
    dec <- spec$fn(soc0, 0, years = 120L, clay_pct = 25, climate_modifier = 1.2)
    testthat::expect_true(all(diff(dec$soc_total) <= 1e-12))
    testthat::expect_lt(utils::tail(dec$soc_total, 1L), dec$soc_total[[1L]])

    floor_val <- switch(
      nm,
      hsoc = iom75,
      rothc = iom75,
      amg = f_iom * soc0,
      0
    )
    testthat::expect_true(
      all(dec$soc_total >= floor_val - 1e-10),
      label = paste(nm, "above inert floor")
    )

    # Long-horizon active pools vanish toward 0 (checking fast/moderate models
    # to tight tolerance and ultra-slow passive pools strictly shrinking).
    long <- spec$fn(
      soc0,
      0,
      years = 800L,
      clay_pct = 25,
      climate_modifier = 1.2
    )
    end_act <- sum(purrr::map_dbl(spec$active, \(p) utils::tail(long[[p]], 1L)))
    testthat::expect_lt(end_act, 0.5 * (soc0 - floor_val))
    if (nm %in% c("hsoc", "rothc", "amg")) {
      testthat::expect_equal(
        utils::tail(long$soc_total, 1L),
        floor_val,
        tolerance = 1e-3,
        label = paste(nm, "asymptotes to inert floor")
      )
    }
  })

  # Exact closed-form exponential zero-input decay identities.
  yr <- 0:30
  k_h <- whep:::.soc_param("hsoc", "humus", "decomposition_rate")
  h_dec <- whep::calculate_soc_hsoc(soc0, 0, years = 30L, climate_modifier = 1)
  testthat::expect_equal(h_dec$fresh, rep(0, 31L))
  testthat::expect_equal(
    h_dec$humus,
    (soc0 - iom75) * (1 - k_h)^yr,
    tolerance = 1e-12
  )

  k_amg <- whep:::.soc_param("amg", "active", "decomposition_rate")
  a_dec <- whep::calculate_soc_amg(soc0, 0, years = 30L, climate_modifier = 1)
  testthat::expect_equal(
    a_dec$ca,
    (1 - f_iom) * soc0 * exp(-k_amg * yr),
    tolerance = 1e-12
  )

  k_slow <- whep:::.soc_param("lpjml", "slow", "decomposition_rate")
  l_dec <- whep::calculate_soc_lpjml(soc0, 0, years = 30L, climate_modifier = 1)
  testthat::expect_equal(l_dec$fast, rep(0, 31L))
  testthat::expect_equal(l_dec$slow, soc0 * (1 - k_slow)^yr, tolerance = 1e-12)
})

testthat::test_that("calculate_soc_dynamics stamps method_soc and climate", {
  models <- names(.s6_models())
  warm <- .s6_clim_drivers("warm")
  cold <- .s6_clim_drivers("cold")
  schema <- c("year", "pool", "stock_mgc_ha", "soc_total", "method_soc")

  # Pick drivers per model (note LPJmL uses degree of saturation theta_sat).
  model_drivers <- function(m, drv) {
    base <- list(
      initial_soc_mgc_ha = 55,
      c_input_mgc_ha_yr = 2.5,
      years = 25L,
      clay_pct = drv$clay_pct
    )
    extra <- switch(
      m,
      hsoc = ,
      rothc = list(
        temp_c = drv$temp_c,
        water_minus_pet_mm = drv$water_minus_pet_mm,
        soil_cover = drv$soil_cover
      ),
      icbm = list(
        temp_c = drv$temp_c,
        theta = drv$theta,
        t_field = drv$t_field,
        t_wilt = drv$t_wilt,
        porosity = drv$porosity
      ),
      amg = list(
        temp_c = drv$temp_c,
        water_balance_mm = drv$water_balance_mm
      ),
      century = list(
        temp_c = drv$temp_c,
        precip_mm = drv$precip_mm,
        pet_mm = drv$pet_mm
      ),
      lpjml = list(
        temp_soil_c = drv$temp_soil_c,
        theta = drv$theta_sat
      )
    )
    c(base, extra)
  }

  stacked <- purrr::map(models, \(m) {
    out_w <- whep::calculate_soc_dynamics(
      model = m,
      data = model_drivers(m, warm)
    )
    out_c <- whep::calculate_soc_dynamics(
      model = m,
      data = model_drivers(m, cold)
    )
    testthat::expect_named(out_w, schema)
    testthat::expect_true(all(out_w$method_soc == m))
    testthat::expect_true(all(out_c$method_soc == m))

    # Pool conservation per year.
    chk <- out_w |>
      dplyr::summarise(
        s = sum(stock_mgc_ha),
        tot = dplyr::first(soc_total),
        .by = year
      )
    testthat::expect_equal(chk$s, chk$tot, tolerance = 1e-11)

    # Cold/dry climate slows decomposition => strictly higher ending SOC.
    end_w <- dplyr::last(out_w$soc_total)
    end_c <- dplyr::last(out_c$soc_total)
    testthat::expect_gt(end_c, end_w, label = paste(m, "cold > warm SOC"))
    out_w
  }) |>
    dplyr::bind_rows()

  testthat::expect_setequal(unique(stacked$method_soc), models)
})

testthat::test_that("build_carbon_balance conserves mass across six models", {
  testthat::local_mocked_bindings(
    .collect_garbage = function() invisible(NULL),
    .package = "whep"
  )

  models <- names(.s6_models())
  d_raw <- .s6_cb_data(years = 2000L:2002L, vanish = TRUE, raw_clim = TRUE)
  d_static <- .s6_cb_data(years = 2000L:2002L, vanish = FALSE, raw_clim = FALSE)

  purrr::walk(models, \(m) {
    grid <- whep::build_carbon_balance(
      model = m,
      resolution = "grid",
      data = d_raw,
      crop_groups = list(method = "none"),
      method_grazing = "lpjml",
      block_years = Inf
    )
    pol <- whep::build_carbon_balance(
      model = m,
      resolution = "polity",
      data = d_raw,
      crop_groups = list(method = "none"),
      method_grazing = "lpjml",
      block_years = Inf
    )
    blocked <- whep::build_carbon_balance(
      model = m,
      resolution = "grid",
      data = d_raw,
      crop_groups = list(method = "none"),
      method_grazing = "lpjml",
      block_years = 1L
    )

    # Provenance columns recorded identically on grid and polity outputs.
    testthat::expect_true(all(grid$method_soc == m))
    testthat::expect_true(all(pol$method_soc == m))
    testthat::expect_true(all(grid$method_soc_init == "own_equilibrium"))
    testthat::expect_true(all(grid$method_grazing == "lpjml"))
    testthat::expect_true(all(grid$method_crop_groups == "none"))

    # Block-splitting invariance: block_years = 1L matches single pass.
    testthat::expect_equal(blocked, grid, tolerance = 1e-12)

    # Non-negative stocks & fluxes.
    testthat::expect_true(all(is.finite(grid$stock_mgc_ha)))
    testthat::expect_true(all(grid$stock_mgc_ha >= 0))
    testthat::expect_true(all(grid$mineralization_mgc_ha >= 0))

    # Exact LUC carbon mass conservation per cell-year (even with 0-ha vanish).
    luc_cell <- grid |>
      dplyr::summarise(
        luc_mass = sum(luc_transfer_mgc),
        .by = c("lon", "lat", "year")
      )
    testthat::expect_equal(
      luc_cell$luc_mass,
      rep(0, nrow(luc_cell)),
      tolerance = 1e-10,
      label = paste(m, "LUC mass conservation")
    )

    # Exact grid-to-polity carbon stock mass and area conservation.
    grid_tot <- grid |>
      dplyr::summarise(
        mass_c = sum(stock_mgc_ha * area_ha),
        tot_area = sum(area_ha),
        luc_m = sum(luc_transfer_mgc),
        .by = year
      ) |>
      dplyr::arrange(year)
    pol_ord <- dplyr::arrange(pol, year)
    testthat::expect_equal(
      grid_tot$mass_c,
      pol_ord$stock_mgc_ha * pol_ord$area_ha,
      tolerance = 1e-9,
      label = paste(m, "grid->polity C mass conservation")
    )
    testthat::expect_equal(
      grid_tot$tot_area,
      pol_ord$area_ha,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      grid_tot$luc_m,
      pol_ord$luc_transfer_mgc,
      tolerance = 1e-10
    )

    # Stationarity under own_equilibrium with constant area/climate/inputs.
    st <- whep::build_carbon_balance(
      model = m,
      resolution = "grid",
      init = "own_equilibrium",
      data = d_static,
      crop_groups = list(method = "none"),
      method_grazing = "lpjml"
    )
    testthat::expect_equal(
      st$rate_mgc_ha,
      rep(0, nrow(st)),
      tolerance = 1e-10,
      label = paste(m, "own_equilibrium stationarity")
    )
    testthat::expect_equal(
      st$son_change_kgn_ha,
      rep(0, nrow(st)),
      tolerance = 1e-10
    )
  })

  # Opening-mode conservation: cell_average preserves opening cell C mass;
  # supplied opens at exact supplied stocks; method_som_cn never moves SOC.
  own <- whep::build_carbon_balance(
    model = "hsoc",
    init = "own_equilibrium",
    data = d_static,
    crop_groups = list(method = "none"),
    method_grazing = "lpjml"
  )
  avg <- whep::build_carbon_balance(
    model = "hsoc",
    init = "cell_average",
    data = d_static,
    crop_groups = list(method = "none"),
    method_grazing = "lpjml"
  )
  own_m0 <- own |>
    dplyr::filter(year == 2000L) |>
    dplyr::summarise(m = sum(stock_mgc_ha * area_ha), .by = c("lon", "lat"))
  avg_m0 <- avg |>
    dplyr::filter(year == 2000L) |>
    dplyr::summarise(m = sum(stock_mgc_ha * area_ha), .by = c("lon", "lat"))
  testthat::expect_equal(own_m0$m, avg_m0$m, tolerance = 1e-10)

  init_tbl <- tibble::tribble(
    ~lon, ~lat, ~stock_mgc_ha,
    0.25, 0.25, 42.5,
    0.75, 0.25, 88.0
  )
  sup <- whep::build_carbon_balance(
    model = "hsoc",
    init = "supplied",
    data = c(d_static, list(initial_soc = init_tbl)),
    crop_groups = list(method = "none"),
    method_grazing = "lpjml"
  )
  sup_y0 <- dplyr::filter(sup, year == 2000L)
  testthat::expect_equal(
    sup_y0$stock_mgc_ha[sup_y0$lon == 0.25],
    rep(42.5, 2L),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sup_y0$stock_mgc_ha[sup_y0$lon == 0.75],
    rep(88.0, 2L),
    tolerance = 1e-12
  )

  # method_som_cn moves SON only, leaving SOC stocks bit-identical.
  som_j <- whep::build_carbon_balance(
    model = "hsoc",
    init = "cell_average",
    method_som_cn = "justes_2009",
    data = d_static,
    crop_groups = list(method = "none"),
    method_grazing = "lpjml"
  )
  som_n <- whep::build_carbon_balance(
    model = "hsoc",
    init = "cell_average",
    method_som_cn = "nicolardot_2001",
    data = d_static,
    crop_groups = list(method = "none"),
    method_grazing = "lpjml"
  )
  som_c <- whep::build_carbon_balance(
    model = "hsoc",
    init = "cell_average",
    method_som_cn = "century",
    data = d_static,
    crop_groups = list(method = "none"),
    method_grazing = "lpjml"
  )
  testthat::expect_identical(som_j$stock_mgc_ha, som_n$stock_mgc_ha)
  testthat::expect_identical(som_j$stock_mgc_ha, som_c$stock_mgc_ha)
  testthat::expect_true(all(som_j$method_som_cn == "justes_2009"))
  testthat::expect_true(all(som_n$method_som_cn == "nicolardot_2001"))
  testthat::expect_true(all(som_c$method_som_cn == "century"))
})

# =============================================================================
# 2. CLIMATE RESPONSE MODIFIERS (R/soc_climate.R)
# =============================================================================

testthat::test_that("five SOC climate modifiers obey gradient monotonicity", {
  # -- RothC / HSOC --
  t_rothc <- c(-18, -10, 0, 10, 20, 30, 45)
  m_rothc <- purrr::map_dbl(
    t_rothc,
    \(t) whep::soc_rate_modifier_rothc(t, 20, clay_pct = 20, soil_cover = 0)
  )
  testthat::expect_true(all(diff(m_rothc) > 0))
  testthat::expect_true(all(m_rothc >= 0 & m_rothc < 47.91))

  # RothC moisture, clay (0..65%), depth, and cover gradients.
  wmp_seq <- c(-80, -40, -15, 0, 25)
  m_wmp <- purrr::map_dbl(
    wmp_seq,
    \(w) {
      whep::soc_rate_modifier_rothc(
        rep(15, 4L),
        rep(w, 4L),
        clay_pct = 20,
        soil_cover = 0
      )
    }
  )
  testthat::expect_true(all(diff(m_wmp) >= 0))
  testthat::expect_gt(utils::tail(m_wmp, 1L), m_wmp[[1L]])

  clay_seq <- c(0, 10, 25, 45, 65)
  m_clay <- purrr::map_dbl(
    clay_seq,
    \(cl) {
      whep::soc_rate_modifier_rothc(
        rep(15, 6L),
        rep(-15, 6L),
        clay_pct = cl,
        soil_cover = 0
      )
    }
  )
  testthat::expect_true(all(diff(m_clay) > 0))

  depth_seq <- c(0.15, 0.23, 0.30, 0.50)
  m_depth <- purrr::map_dbl(
    depth_seq,
    \(d) {
      whep::soc_rate_modifier_rothc(
        rep(15, 6L),
        rep(-15, 6L),
        clay_pct = 20,
        soil_cover = 0,
        soil_depth_m = d
      )
    }
  )
  testthat::expect_true(all(diff(m_depth) > 0))

  cov_seq <- seq(0, 1, by = 0.25)
  m_cov <- purrr::map_dbl(
    cov_seq,
    \(cv) whep::soc_rate_modifier_rothc(15, 20, clay_pct = 20, soil_cover = cv)
  )
  testthat::expect_true(all(diff(m_cov) < 0))
  testthat::expect_equal(m_cov / m_cov[[1L]], 0.6 + 0.4 * (1 - cov_seq))

  # Seasonal TSMD path dependence: clustered drought compounds deficit more
  # strongly than the same monthly deficits alternated with wet months.
  clustered <- whep::soc_rate_modifier_rothc(
    rep(15, 4L),
    c(-40, -40, 80, 80),
    20,
    0
  )
  alternating <- whep::soc_rate_modifier_rothc(
    rep(15, 4L),
    c(-40, 80, -40, 80),
    20,
    0
  )
  testthat::expect_lt(clustered, alternating)

  # -- ICBM --
  t_icbm <- c(-3.78, 0, 10, 20, 30, 40)
  m_icbm <- purrr::map_dbl(
    t_icbm,
    \(t) whep::soc_rate_modifier_icbm(t, 0.30, 0.30, 0.10, 0.45)
  )
  testthat::expect_equal(m_icbm[[1L]], 0)
  testthat::expect_true(all(diff(m_icbm) > 0))

  # Across all 12 USDA mineral soil textures, moisture response stays in [0, 1]
  # and hits 1 at field capacity and 0.5 at saturation.
  purrr::pwalk(
    whep::soil_hydraulic_by_texture,
    \(usda_texture_class, porosity, field_capacity, wilting_point) {
      grid_th <- seq(0, porosity, length.out = 25L)
      fw <- whep:::.icbm_moisture_factor(
        grid_th,
        field_capacity,
        wilting_point,
        porosity
      )
      testthat::expect_true(
        all(is.finite(fw) & fw >= 0 & fw <= 1),
        label = paste("ICBM moisture bounds:", usda_texture_class)
      )
      fc_val <- whep:::.icbm_moisture_factor(
        field_capacity,
        field_capacity,
        wilting_point,
        porosity
      )
      sat_val <- whep:::.icbm_moisture_factor(
        porosity,
        field_capacity,
        wilting_point,
        porosity
      )
      testthat::expect_equal(fc_val, 1, tolerance = 1e-12)
      testthat::expect_equal(sat_val, 0.5, tolerance = 1e-12)
    }
  )

  # -- AMG --
  t_amg <- c(0, 5, 15, 25, 35, 50)
  m_amg_t <- purrr::map_dbl(t_amg, \(t) whep::soc_rate_modifier_amg(t, 0))
  testthat::expect_true(all(diff(m_amg_t) > 0))
  testthat::expect_true(all(m_amg_t > 0 & m_amg_t < 25))

  wb_amg <- c(-1500, -500, 0, 500, 1500)
  m_amg_w <- purrr::map_dbl(wb_amg, \(w) whep::soc_rate_modifier_amg(15, w))
  testthat::expect_true(all(diff(m_amg_w) > 0))
  testthat::expect_true(all(m_amg_w > 0 & m_amg_w < 1))

  # -- Century --
  t_rise <- c(-10, 0, 10, 20, 30, 35)
  t_fall <- c(35, 38, 41, 44, 45)
  m_cr <- purrr::map_dbl(t_rise, \(t) {
    whep::soc_rate_modifier_century(t, 60, 60)
  })
  m_cf <- purrr::map_dbl(t_fall, \(t) {
    whep::soc_rate_modifier_century(t, 60, 60)
  })
  testthat::expect_true(all(diff(m_cr) > 0))
  testthat::expect_true(all(diff(m_cf) < 0))
  testthat::expect_equal(utils::tail(m_cf, 1L), 0)

  pr_seq <- c(0, 20, 60, 150, 400)
  m_cw <- purrr::map_dbl(pr_seq, \(p) {
    whep::soc_rate_modifier_century(35, p, 60)
  })
  testthat::expect_true(all(diff(m_cw) > 0))
  testthat::expect_true(all(m_cw >= 1 / 31 - 1e-12 & m_cw <= 1))

  # -- LPJmL --
  t_lpj <- c(-15, -5, 0, 10, 20, 30, 40)
  g_lpj <- whep:::.lpjml_temperature_factor(t_lpj)
  testthat::expect_true(all(diff(g_lpj) > 0))
  testthat::expect_equal(
    whep:::.lpjml_temperature_factor(c(40, 55, 80)),
    rep(utils::tail(g_lpj, 1L), 3L)
  )
  f_rise <- whep:::.lpjml_moisture_factor(seq(0, 0.60, by = 0.15))
  f_fall <- whep:::.lpjml_moisture_factor(seq(0.68, 1.0, by = 0.08))
  testthat::expect_true(all(diff(f_rise) > 0))
  testthat::expect_true(all(diff(f_fall) < 0))
})

testthat::test_that("SOC climate modifiers stay finite on extreme inputs", {
  temps <- c(-100, -50, -20, 0, 20, 60, 100)
  wmp_ext <- c(-1e5, -500, 0, 500, 1e5)

  # RothC across extreme T x WMP x clay x cover.
  rc_grid <- tidyr::expand_grid(
    t = temps,
    w = wmp_ext,
    cl = c(0, 20, 65),
    cv = c(0, 1)
  )
  rc_vals <- purrr::pmap_dbl(
    rc_grid,
    \(t, w, cl, cv) whep::soc_rate_modifier_rothc(t, w, cl, cv)
  )
  testthat::expect_true(all(
    is.finite(rc_vals) & rc_vals >= 0 & rc_vals < 47.91
  ))

  # ICBM across extreme T x theta.
  ic_grid <- tidyr::expand_grid(t = temps, th = c(0, 0.05, 0.30, 0.45, 1.2))
  ic_vals <- purrr::pmap_dbl(
    ic_grid,
    \(t, th) whep::soc_rate_modifier_icbm(t, th, 0.30, 0.10, 0.45)
  )
  testthat::expect_true(all(is.finite(ic_vals) & ic_vals >= 0))

  # AMG across extreme T x water balance.
  am_grid <- tidyr::expand_grid(t = temps, wb = c(-1e5, -1000, 0, 1000, 1e5))
  am_vals <- purrr::pmap_dbl(
    am_grid,
    \(t, wb) whep::soc_rate_modifier_amg(t, wb)
  )
  testthat::expect_true(all(is.finite(am_vals) & am_vals >= 0 & am_vals < 25))

  # Century across extreme T x precip with strictly positive PET (note:
  # precip = 0 & pet = 0 is a known 0/0 NaN decision in eduaguilera/whep#2232).
  ce_grid <- tidyr::expand_grid(
    t = temps,
    p = c(0, 10, 500, 1e5),
    pet = c(1e-3, 50, 1e4)
  )
  ce_vals <- purrr::pmap_dbl(
    ce_grid,
    \(t, p, pet) whep::soc_rate_modifier_century(t, p, pet)
  )
  testthat::expect_true(all(is.finite(ce_vals) & ce_vals >= 0 & ce_vals <= 1))

  # LPJmL across extreme soil T x saturation.
  lp_grid <- tidyr::expand_grid(t = temps, th = c(-0.2, 0, 0.5, 1.0, 1.5))
  lp_vals <- purrr::pmap_dbl(
    lp_grid,
    \(t, th) whep::soc_rate_modifier_lpjml(t, th)
  )
  testthat::expect_true(all(is.finite(lp_vals) & lp_vals >= 0 & lp_vals <= 1))

  # Constant-vector recycling identity: length-1 equals length-12 constant.
  testthat::expect_equal(
    whep::soc_rate_modifier_rothc(15, 10, 20, 0.5),
    whep::soc_rate_modifier_rothc(rep(15, 12L), rep(10, 12L), 20, 0.5),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    whep::soc_rate_modifier_amg(15, -100),
    whep::soc_rate_modifier_amg(rep(15, 12L), rep(-100, 12L)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    whep::soc_rate_modifier_lpjml(8, 0.5),
    whep::soc_rate_modifier_lpjml(rep(8, 12L), rep(0.5, 12L)),
    tolerance = 1e-12
  )
})

# =============================================================================
# 3. CARBON INPUTS, CROP GROUPS & HUMIFICATION C:N INVARIANTS
# =============================================================================

testthat::test_that("build_soil_carbon_inputs conserves mass and scaling", {
  d1 <- .s6_sci_data(scale_c = 1)
  d_scl <- .s6_sci_data(scale_c = 2.75)

  grid1 <- whep::build_soil_carbon_inputs(
    resolution = "grid",
    data = d1,
    method_crop_weights = "static",
    method_manure_placement = "crop_area"
  )
  pol1 <- whep::build_soil_carbon_inputs(
    resolution = "polity",
    data = d1,
    method_crop_weights = "static",
    method_manure_placement = "crop_area"
  )
  grid_s <- whep::build_soil_carbon_inputs(
    resolution = "grid",
    data = d_scl,
    method_crop_weights = "static",
    method_manure_placement = "crop_area"
  )

  # Exact component sum conservation at both resolutions.
  for (tbl in list(grid1, pol1)) {
    comp_sum <- tbl$residue_c_mgc_ha_yr +
      tbl$root_c_mgc_ha_yr +
      tbl$weed_c_mgc_ha_yr +
      tbl$manure_c_mgc_ha_yr
    testthat::expect_equal(
      tbl$total_c_input_mgc_ha_yr,
      comp_sum,
      tolerance = 1e-12
    )
    testthat::expect_true(all(
      tbl$humified_fraction >= 0 & tbl$humified_fraction <= 1
    ))
    testthat::expect_true(all(tbl$input_cn > 0 & is.finite(tbl$input_cn)))
    # Every component carries N => input_cn * input_n == total_c.
    testthat::expect_equal(
      tbl$input_cn * tbl$input_n_mgn_ha_yr,
      tbl$total_c_input_mgc_ha_yr,
      tolerance = 1e-11
    )
  }

  # Humification bounds: every shipped coefficient in (0, 1), and blended
  # crop humification lies within convex hull of the four component h values.
  h_tbl <- whep::residue_humification
  testthat::expect_true(all(
    h_tbl$humified_fraction > 0 & h_tbl$humified_fraction < 1
  ))
  h_four <- h_tbl$humified_fraction[
    h_tbl$input_type %in% c("crop_residue", "root", "weed", "manure")
  ]
  testthat::expect_true(all(
    grid1$humified_fraction >= min(h_four) - 1e-12 &
      grid1$humified_fraction <= max(h_four) + 1e-12
  ))

  # Grid-to-polity mass conservation for total, component, and humified C.
  g_mass <- grid1 |>
    dplyr::summarise(
      tot_c = sum(total_c_input_mgc_ha_yr * crop_area_ha),
      hum_c = sum(total_c_input_mgc_ha_yr * humified_fraction * crop_area_ha),
      res_c = sum(residue_c_mgc_ha_yr * crop_area_ha),
      rot_c = sum(root_c_mgc_ha_yr * crop_area_ha),
      wed_c = sum(weed_c_mgc_ha_yr * crop_area_ha),
      man_c = sum(manure_c_mgc_ha_yr * crop_area_ha),
      area = sum(crop_area_ha),
      .by = "item_prod_code"
    ) |>
    dplyr::arrange(item_prod_code)
  p_ord <- dplyr::arrange(pol1, item_prod_code)

  testthat::expect_equal(g_mass$area, p_ord$crop_area_ha, tolerance = 1e-12)
  testthat::expect_equal(
    g_mass$tot_c,
    p_ord$total_c_input_mgc_ha_yr * p_ord$crop_area_ha,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    g_mass$hum_c,
    p_ord$total_c_input_mgc_ha_yr *
      p_ord$humified_fraction *
      p_ord$crop_area_ha,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    g_mass$res_c,
    p_ord$residue_c_mgc_ha_yr * p_ord$crop_area_ha,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    g_mass$rot_c,
    p_ord$root_c_mgc_ha_yr * p_ord$crop_area_ha,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    g_mass$wed_c,
    p_ord$weed_c_mgc_ha_yr * p_ord$crop_area_ha,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    g_mass$man_c,
    p_ord$manure_c_mgc_ha_yr * p_ord$crop_area_ha,
    tolerance = 1e-11
  )

  # Degree-1 scaling linearity of C/N densities; invariance of hf and C:N.
  testthat::expect_equal(
    grid_s$total_c_input_mgc_ha_yr,
    2.75 * grid1$total_c_input_mgc_ha_yr,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    grid_s$humified_fraction,
    grid1$humified_fraction,
    tolerance = 1e-12
  )
  testthat::expect_equal(grid_s$input_cn, grid1$input_cn, tolerance = 1e-12)

  # Zero-input crop identity (zero NPP + zero manure -> exact 0 densities).
  d_z2 <- .s6_sci_data(zero_crop2 = TRUE)
  grid_z2 <- whep::build_soil_carbon_inputs(
    resolution = "grid",
    data = d_z2,
    method_crop_weights = "static",
    method_manure_placement = "crop_area"
  )
  c2 <- dplyr::filter(grid_z2, item_prod_code == "27")
  testthat::expect_equal(c2$total_c_input_mgc_ha_yr, rep(0, nrow(c2)))
  testthat::expect_equal(c2$residue_c_mgc_ha_yr, rep(0, nrow(c2)))
  testthat::expect_equal(c2$root_c_mgc_ha_yr, rep(0, nrow(c2)))
  testthat::expect_equal(c2$weed_c_mgc_ha_yr, rep(0, nrow(c2)))
  testthat::expect_equal(c2$manure_c_mgc_ha_yr, rep(0, nrow(c2)))
  testthat::expect_true(all(is.finite(c2$humified_fraction)))

  # All-zero table emits documented zero-weed warning and finite zero outputs.
  rlang::reset_warning_verbosity("sci_zero_weeds")
  grid_zall <- NULL
  testthat::expect_warning(
    grid_zall <- whep::build_soil_carbon_inputs(
      resolution = "grid",
      data = .s6_sci_data(all_zero = TRUE),
      method_crop_weights = "static",
      method_manure_placement = "crop_area"
    ),
    "Weed carbon is zero"
  )
  testthat::expect_equal(
    grid_zall$total_c_input_mgc_ha_yr,
    rep(0, nrow(grid_zall))
  )
  testthat::expect_true(all(is.finite(grid_zall$humified_fraction)))

  # Spatialized vs static weights with equal areas conserve polity mass.
  gridded_crops <- d1$crop_patterns |>
    dplyr::transmute(
      lon = lon,
      lat = lat,
      area_code = 1L,
      item_prod_code = item_prod_code,
      year = 2020L,
      rainfed_ha = 0.6 * crop_area_ha,
      irrigated_ha = 0.4 * crop_area_ha
    )
  d_sp <- d1
  d_sp$crop_patterns <- NULL
  d_sp$gridded_crops <- gridded_crops
  pol_sp <- whep::build_soil_carbon_inputs(
    resolution = "polity",
    data = d_sp,
    method_crop_weights = "spatialized",
    method_manure_placement = "crop_area"
  )
  testthat::expect_equal(
    dplyr::arrange(pol_sp, item_prod_code)$total_c_input_mgc_ha_yr,
    p_ord$total_c_input_mgc_ha_yr,
    tolerance = 1e-11
  )
})

testthat::test_that("soc_crop_group and build_carbon_inputs conserve mass", {
  # Exhaustive vocabulary invariants across classified items_prod_full crops.
  voc <- whep::items_prod_full |>
    dplyr::mutate(code_int = suppressWarnings(as.integer(item_prod_code))) |>
    dplyr::filter(!is.na(code_int), Herb_Woody %in% c("Herbaceous", "Woody")) |>
    dplyr::distinct(code_int, .keep_all = TRUE)

  rf_labs <- whep::soc_crop_group(voc$code_int, irrigated = FALSE)
  ir_labs <- whep::soc_crop_group(voc$code_int, irrigated = TRUE)
  testthat::expect_true(all(stringr::str_starts(rf_labs, "cropland_rainfed_")))
  testthat::expect_true(all(stringr::str_starts(
    ir_labs,
    "cropland_irrigated_"
  )))
  testthat::expect_true(all(whep:::.soc_is_cropland(c(rf_labs, ir_labs))))
  testthat::expect_true(all(!whep:::.soc_is_irrigated_class(rf_labs)))
  testthat::expect_true(all(whep:::.soc_is_irrigated_class(ir_labs)))
  # Switching irrigation swaps only the rainfed/irrigated prefix.
  testthat::expect_identical(
    stringr::str_replace(rf_labs, "^cropland_rainfed_", ""),
    stringr::str_replace(ir_labs, "^cropland_irrigated_", "")
  )
  # All herbaceous crops pool into a single slug per regime.
  herb_idx <- voc$Herb_Woody == "Herbaceous"
  testthat::expect_true(all(rf_labs[herb_idx] == "cropland_rainfed_herbaceous"))
  testthat::expect_true(all(
    ir_labs[herb_idx] == "cropland_irrigated_herbaceous"
  ))

  # Multi-crop (herbaceous wheat 15 + woody olive 260) mass/area/humification
  # conservation across single-class ("none") and "rotation_groups".
  cropland <- tibble::tibble(
    lon = c(0.25, 0.25, 0.75),
    lat = c(0.25, 0.25, 0.25),
    area_code = c(1L, 1L, 1L),
    item_prod_code = c("15", "260", "15"),
    year = c(2000L, 2000L, 2000L),
    total_c_input_mgc_ha_yr = c(3.0, 2.2, 4.5),
    humified_fraction = c(0.16, 0.30, 0.20),
    method_c_input = rep("humified_weighted", 3L),
    crop_area_ha = c(60, 40, 20)
  )
  shares <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_prod_code, ~year, ~irrigated_share,
    0.25, 0.25, 1L, "15",  2000L, 0.25,
    0.25, 0.25, 1L, "260", 2000L, 0.50,
    0.75, 0.25, 1L, "15",  2000L, 0.00
  )
  gn <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~c_input_mgc_ha_yr,
    ~humified_fraction, ~method_c_input,
    0.25, 0.25, 1L, 2000L, "grassland", 4.0, 0.12,  "lpjml_npp_minus_harvest",
    0.25, 0.25, 1L, 2000L, "natural",   6.0, 0.325, "lpjml_npp_minus_harvest",
    0.75, 0.25, 1L, 2000L, "grassland", 3.0, 0.12,  "lpjml_npp_minus_harvest",
    0.75, 0.25, 1L, 2000L, "natural",   5.0, 0.325, "lpjml_npp_minus_harvest"
  )
  lu_area <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, 1L, 2000L, "grassland", 50,
    0.25, 0.25, 1L, 2000L, "natural",   30,
    0.75, 0.25, 1L, 2000L, "grassland", 150,
    0.75, 0.25, 1L, 2000L, "natural",   70
  )

  d_ci <- list(
    cropland = cropland,
    grass_natural = gn,
    crop_regime_share = shares,
    land_use = lu_area
  )
  out_none <- whep::build_carbon_inputs(
    resolution = "grid",
    data = d_ci,
    crop_groups = list(method = "none")
  )
  out_grp <- whep::build_carbon_inputs(
    resolution = "grid",
    data = d_ci,
    crop_groups = list(method = "rotation_groups", regime = "area_split")
  )
  out_pol <- whep::build_carbon_inputs(
    resolution = "polity",
    data = d_ci,
    crop_groups = list(method = "none")
  )

  # Per-cell total cropland area, C mass, and humified C mass are conserved
  # across raw per-crop table, single-class collapse, and rotation_groups split.
  raw_cell <- cropland |>
    dplyr::summarise(
      area = sum(crop_area_ha),
      c_mass = sum(total_c_input_mgc_ha_yr * crop_area_ha),
      h_mass = sum(total_c_input_mgc_ha_yr * humified_fraction * crop_area_ha),
      .by = c("lon", "lat")
    ) |>
    dplyr::arrange(lon, lat)

  none_cell <- out_none |>
    dplyr::filter(land_use == "cropland") |>
    dplyr::inner_join(
      dplyr::select(raw_cell, "lon", "lat", "area"),
      by = c("lon", "lat")
    ) |>
    dplyr::transmute(
      lon = lon,
      lat = lat,
      area = area,
      c_mass = c_input_mgc_ha_yr * area,
      h_mass = c_input_mgc_ha_yr * humified_fraction * area
    ) |>
    dplyr::arrange(lon, lat)

  grp_cell <- out_grp |>
    dplyr::filter(whep:::.soc_is_cropland(land_use)) |>
    dplyr::summarise(
      area = sum(group_area_ha),
      c_mass = sum(c_input_mgc_ha_yr * group_area_ha),
      h_mass = sum(c_input_mgc_ha_yr * humified_fraction * group_area_ha),
      .by = c("lon", "lat")
    ) |>
    dplyr::arrange(lon, lat)

  testthat::expect_equal(none_cell, raw_cell, tolerance = 1e-11)
  testthat::expect_equal(grp_cell, raw_cell, tolerance = 1e-11)

  # Grid-to-polity conservation for cropland, grassland, and natural.
  pol_crop <- dplyr::filter(out_pol, land_use == "cropland")
  testthat::expect_equal(
    pol_crop$c_input_mgc_ha_yr * sum(raw_cell$area),
    sum(raw_cell$c_mass),
    tolerance = 1e-11
  )
  pol_gr <- dplyr::filter(out_pol, land_use == "grassland")
  testthat::expect_equal(
    pol_gr$c_input_mgc_ha_yr,
    (4.0 * 50 + 3.0 * 150) / 200,
    tolerance = 1e-11
  )

  # Scaling linearity and zero-input identity in build_carbon_inputs().
  d_scaled <- d_ci
  d_scaled$cropland$total_c_input_mgc_ha_yr <- 3.2 *
    d_ci$cropland$total_c_input_mgc_ha_yr
  d_scaled$grass_natural$c_input_mgc_ha_yr <- 3.2 *
    d_ci$grass_natural$c_input_mgc_ha_yr
  out_scl <- whep::build_carbon_inputs(
    resolution = "grid",
    data = d_scaled,
    crop_groups = list(method = "none")
  )
  testthat::expect_equal(
    out_scl$c_input_mgc_ha_yr,
    3.2 * out_none$c_input_mgc_ha_yr,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    out_scl$humified_fraction,
    out_none$humified_fraction,
    tolerance = 1e-12
  )

  d_zero <- d_ci
  d_zero$cropland$total_c_input_mgc_ha_yr <- 0
  d_zero$grass_natural$c_input_mgc_ha_yr <- 0
  out_zero <- whep::build_carbon_inputs(
    resolution = "grid",
    data = d_zero,
    crop_groups = list(method = "none")
  )
  testthat::expect_equal(
    out_zero$c_input_mgc_ha_yr,
    rep(0, nrow(out_zero)),
    tolerance = 1e-14
  )
  testthat::expect_true(all(is.finite(out_zero$humified_fraction)))
})

testthat::test_that("humification C:N drift obeys bounds and mass balance", {
  # -- adjust_humification_for_cn() invariants --
  for (resp in c("power", "linear")) {
    # Exact identity at sensitivity = 0 or cn_ratio = cn_ref.
    id_s0 <- whep::adjust_humification_for_cn(
      h_base = c(0.1, 0.3, 0.7),
      cn_ratio = c(20, 50, 90),
      cn_ref = 40,
      sensitivity = 0,
      response = resp
    )
    testthat::expect_equal(id_s0$h_adjusted, id_s0$h_base, tolerance = 1e-14)
    testthat::expect_true(all(!id_s0$clamped))

    id_ref <- whep::adjust_humification_for_cn(
      h_base = c(0.1, 0.3, 0.7),
      cn_ratio = c(40, 40, 40),
      cn_ref = 40,
      sensitivity = c(-1, 0.5, 2),
      response = resp
    )
    testthat::expect_equal(id_ref$h_adjusted, id_ref$h_base, tolerance = 1e-14)

    # Universal clamping within custom bounds and exact clamped flag.
    bnds <- c(0.05, 0.60)
    clamped_tbl <- whep::adjust_humification_for_cn(
      h_base = c(0.1, 0.5, 0.3),
      cn_ratio = c(200, 200, 45),
      cn_ref = 40,
      sensitivity = c(-3, 2, -0.2),
      response = resp,
      bounds = bnds
    )
    testthat::expect_true(all(
      clamped_tbl$h_adjusted >= bnds[[1L]] &
        clamped_tbl$h_adjusted <= bnds[[2L]]
    ))
    testthat::expect_identical(clamped_tbl$clamped, c(TRUE, TRUE, FALSE))

    # Zero h_base stays identically 0 with NA relative change.
    z_h <- whep::adjust_humification_for_cn(
      h_base = 0,
      cn_ratio = 80,
      cn_ref = 40,
      sensitivity = 1.5,
      response = resp
    )
    testthat::expect_equal(z_h$h_adjusted, 0)
    testthat::expect_true(is.na(z_h$h_rel_change))
  }

  # Power-law multiplicative reciprocity: h(r * ref) * h(ref / r) == h_base^2.
  r <- 1.4
  p_hi <- whep::adjust_humification_for_cn(0.3, 50 * r, 50, -0.6, "power")
  p_lo <- whep::adjust_humification_for_cn(0.3, 50 / r, 50, -0.6, "power")
  testthat::expect_equal(
    p_hi$h_adjusted * p_lo$h_adjusted,
    0.3^2,
    tolerance = 1e-12
  )

  # -- diagnose_humification_cn_drift() invariants --
  panel <- .s6_cn_panel(scale_c = 1, k_val = 0.03)
  sens <- c(-1, -0.5, 0, 0.5)
  diag1 <- whep::diagnose_humification_cn_drift(panel, sensitivities = sens)

  # Exact step-by-step mass conservation on every row (including dt_yr > 1).
  tr <- diag1$trajectories |>
    dplyr::left_join(
      dplyr::select(
        diag1$series,
        "polity_code",
        "land_use",
        "sensitivity",
        "soc_init_t_ha"
      ),
      by = c("polity_code", "land_use", "sensitivity")
    ) |>
    dplyr::mutate(
      soc_start = dplyr::lag(soc_t_ha, default = dplyr::first(soc_init_t_ha)),
      .by = c("polity_code", "land_use", "sensitivity")
    )
  testthat::expect_equal(
    tr$soc_t_ha - tr$soc_start,
    tr$humified_c_t_ha * tr$dt_yr - tr$mineralized_c_t_ha,
    tolerance = 1e-11
  )
  testthat::expect_true(all(tr$h_adjusted >= 0 & tr$h_adjusted <= 1))
  testthat::expect_true(all(tr$soc_t_ha >= 0 & tr$mineralized_c_t_ha >= 0))

  # Horizon telescoping mass conservation across entire series.
  tele <- tr |>
    dplyr::summarise(
      tot_min = sum(mineralized_c_t_ha),
      tot_hum = sum(humified_c_t_ha * dt_yr),
      .by = c("polity_code", "land_use", "sensitivity")
    ) |>
    dplyr::left_join(
      diag1$series,
      by = c("polity_code", "land_use", "sensitivity")
    )
  testthat::expect_equal(
    (tele$final_soc_t_ha - tele$soc_init_t_ha) + tele$tot_min,
    tele$cum_humified_c_t_ha,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    tele$tot_hum,
    tele$cum_humified_c_t_ha,
    tolerance = 1e-10
  )

  # Exact zero-shift identity at sensitivity == 0 and monotonic order across
  # sensitivities under rising C:N drift.
  s0 <- dplyr::filter(diag1$series, sensitivity == 0)
  testthat::expect_equal(
    s0$final_soc_diff_t_ha,
    rep(0, nrow(s0)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    s0$cum_humified_c_diff_t_ha,
    rep(0, nrow(s0)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    s0$steady_state_ratio,
    rep(1, nrow(s0)),
    tolerance = 1e-12
  )

  ord_chk <- diag1$series |>
    dplyr::arrange(polity_code, land_use, sensitivity) |>
    dplyr::summarise(
      monotone = all(diff(final_soc_t_ha) > 0),
      .by = c("polity_code", "land_use")
    )
  testthat::expect_true(all(ord_chk$monotone))

  # Scaling homogeneity in c_input_t_ha + row-permutation invariance.
  diag_scl <- whep::diagnose_humification_cn_drift(
    .s6_cn_panel(scale_c = 2.5, k_val = 0.03),
    sensitivities = sens
  )
  testthat::expect_equal(
    diag_scl$series$final_soc_t_ha,
    2.5 * diag1$series$final_soc_t_ha,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    diag_scl$series$steady_state_ratio,
    diag1$series$steady_state_ratio,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    diag_scl$series$final_soc_diff_pct,
    diag1$series$final_soc_diff_pct,
    tolerance = 1e-11
  )

  perm <- rev(seq_len(nrow(panel)))
  diag_perm <- whep::diagnose_humification_cn_drift(
    panel[perm, ],
    sensitivities = sens
  )
  testthat::expect_equal(
    dplyr::arrange(diag_perm$series, polity_code, land_use, sensitivity),
    dplyr::arrange(diag1$series, polity_code, land_use, sensitivity),
    tolerance = 1e-12
  )

  # Zero-decay (k_rate = 0) with supplied opening stock conserves accumulation.
  p_k0 <- .s6_cn_panel(scale_c = 1, k_val = 0) |>
    dplyr::mutate(soc_init_t_ha = 25)
  diag_k0 <- whep::diagnose_humification_cn_drift(
    p_k0,
    sensitivities = c(-0.5, 0)
  )
  testthat::expect_equal(
    diag_k0$trajectories$mineralized_c_t_ha,
    rep(0, nrow(diag_k0$trajectories))
  )
  testthat::expect_equal(
    diag_k0$series$final_soc_t_ha - 25,
    diag_k0$series$cum_humified_c_t_ha,
    tolerance = 1e-11
  )

  # Zero-input identity with zero initial stock stays identically zero.
  p_z0 <- .s6_cn_panel(scale_c = 0, k_val = 0.03) |>
    dplyr::mutate(soc_init_t_ha = 0)
  diag_z0 <- whep::diagnose_humification_cn_drift(
    p_z0,
    sensitivities = c(-0.5, 0)
  )
  testthat::expect_equal(
    diag_z0$trajectories$soc_t_ha,
    rep(0, nrow(diag_z0$trajectories))
  )
})

# =============================================================================
# 4. DEPTH PROFILE REDISTRIBUTION & END-TO-END CHAIN (R/carbon_depth_profile.R)
# =============================================================================

testthat::test_that("split_soc_inputs_by_depth conserves mass and ordering", {
  inp <- tibble::tribble(
    ~row_id, ~land_use,   ~c_input_t_ha,
    1L,      "cropland",  2.5,
    2L,      "grassland", 4.0,
    3L,      "natural",   7.3,
    4L,      "cropland",  0.0
  )
  uni_shares <- c("0-30 cm" = 0.45, "30-100 cm" = 0.35, "100-300 cm" = 0.20)
  cls_shares <- list(
    cropland = c("0-30 cm" = 0.55, "30-100 cm" = 0.30, "100-300 cm" = 0.15),
    grassland = c("0-30 cm" = 0.48, "30-100 cm" = 0.32, "100-300 cm" = 0.20),
    natural = c(
      "0-30 cm" = 0.42,
      "30-100 cm" = 0.33,
      "100-200 cm" = 0.15,
      "200-300 cm" = 0.10
    )
  )

  sp_uni <- whep::split_soc_inputs_by_depth(inp, depth_shares = uni_shares)
  sp_cls <- whep::split_soc_inputs_by_depth(inp, depth_shares = cls_shares)

  testthat::expect_true(all(
    sp_uni$method_depth_split == "uniform_depth_shares"
  ))
  testthat::expect_true(all(sp_cls$method_depth_split == "class_depth_shares"))

  for (sp in list(sp_uni, sp_cls)) {
    testthat::expect_true(all(sp$depth_share >= 0 & sp$depth_share <= 1))
    testthat::expect_true(all(
      sp$horizon_c_input >= 0 & is.finite(sp$horizon_c_input)
    ))

    # Exact total-carbon mass conservation per original input row.
    rec <- sp |>
      dplyr::summarise(
        sum_c = sum(horizon_c_input),
        sum_sh = sum(depth_share),
        orig_c = dplyr::first(c_input_t_ha),
        .by = "row_id"
      )
    testthat::expect_equal(rec$sum_c, rec$orig_c, tolerance = 1e-12)
    testthat::expect_equal(rec$sum_sh, rep(1, nrow(rec)), tolerance = 1e-12)

    # Zero-input row produces exact zero in every horizon.
    z_rows <- dplyr::filter(sp, row_id == 4L)
    testthat::expect_equal(z_rows$horizon_c_input, rep(0, nrow(z_rows)))

    # Monotonic depth ordering: strictly decreasing layers for positive inputs.
    mono <- sp |>
      dplyr::filter(c_input_t_ha > 0) |>
      dplyr::summarise(
        strictly_dec = all(diff(horizon_c_input) < 0),
        .by = "row_id"
      )
    testthat::expect_true(all(mono$strictly_dec))
  }

  # Exact scaling linearity in carbon input.
  inp_scl <- dplyr::mutate(inp, c_input_t_ha = 4.5 * c_input_t_ha)
  sp_scl <- whep::split_soc_inputs_by_depth(inp_scl, depth_shares = cls_shares)
  testthat::expect_equal(
    sp_scl$horizon_c_input,
    4.5 * sp_cls$horizon_c_input,
    tolerance = 1e-11
  )
})

testthat::test_that("diagnose_soc_depth_profile obeys conservation", {
  bal <- tibble::tibble(
    lon = rep(0.25, 6L),
    lat = rep(0.25, 6L),
    year = rep(2000L:2002L, times = 2L),
    land_use = rep(c("cropland", "natural"), each = 3L),
    area_ha = rep(c(60, 40), each = 3L),
    stock_mgc_ha = rep(c(50, 90), each = 3L),
    c_input_mgc_ha = rep(c(2.5, 4.5), each = 3L),
    mineralization_mgc_ha = rep(c(2.5, 4.5), each = 3L),
    clay_pct = rep(22, 6L)
  )
  depth_df <- tibble::tribble(
    ~profile_depth, ~topsoil_stock_ratio,
    "0-100 cm",     0.65,
    "0-300 cm",     0.45
  )

  for (kin in c("first_order", "rothc")) {
    for (imode in c("fixed_opening", "scaled_equilibrium")) {
      opts <- list(init_mode = imode)

      # Exact identity when topsoil_input_share == 1.
      id_out <- whep::diagnose_soc_depth_profile(
        bal,
        topsoil_input_share = 1.0,
        depth_stock_ratios = depth_df,
        kinetics = kin,
        options = opts
      )
      testthat::expect_equal(
        id_out$eq_stock_shift_mgc_ha,
        rep(0, nrow(id_out)),
        tolerance = 1e-10
      )
      testthat::expect_equal(
        id_out$stock_shift_mgc_ha,
        rep(0, nrow(id_out)),
        tolerance = 1e-10
      )
      testthat::expect_equal(
        id_out$adjusted_stock_mgc_ha,
        id_out$stock_mgc_ha,
        tolerance = 1e-10
      )
      testthat::expect_true(all(id_out$method_depth_kinetics == kin))
      testthat::expect_true(all(id_out$method_depth_init == imode))

      # Reduced topsoil share: exact input split, profile closure, area mass,
      # and strict monotonicity across topsoil shares.
      d_hi <- whep::diagnose_soc_depth_profile(
        bal,
        topsoil_input_share = 0.70,
        depth_stock_ratios = depth_df,
        kinetics = kin,
        options = opts
      )
      d_lo <- whep::diagnose_soc_depth_profile(
        bal,
        topsoil_input_share = 0.42,
        depth_stock_ratios = depth_df,
        kinetics = kin,
        options = opts
      )

      testthat::expect_equal(
        d_lo$topsoil_c_input_mgc_ha + d_lo$subsoil_c_input_mgc_ha,
        d_lo$c_input_mgc_ha,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        d_lo$input_overallocation_ratio * d_lo$topsoil_input_share,
        rep(1, nrow(d_lo)),
        tolerance = 1e-12
      )
      testthat::expect_equal(
        d_lo$stock_mgc_ha + d_lo$unmodelled_subsoil_mgc_ha,
        d_lo$implied_profile_stock_mgc_ha,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        d_lo$adjusted_stock_mgc - d_lo$baseline_stock_mgc,
        d_lo$stock_shift_mgc,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        d_lo$unmodelled_subsoil_mgc,
        d_lo$unmodelled_subsoil_mgc_ha * d_lo$area_ha,
        tolerance = 1e-10
      )
      testthat::expect_true(all(
        d_lo$adjusted_eq_stock_mgc_ha < d_hi$adjusted_eq_stock_mgc_ha
      ))

      # Deeper profile (0-300 cm, smaller topsoil_stock_ratio) implies strictly
      # larger unmodelled subsoil pool than 0-100 cm.
      p100 <- dplyr::filter(d_lo, profile_depth == "0-100 cm")
      p300 <- dplyr::filter(d_lo, profile_depth == "0-300 cm")
      testthat::expect_true(all(
        p300$unmodelled_subsoil_mgc_ha > p100$unmodelled_subsoil_mgc_ha
      ))
    }
  }

  # Cross-module parity: RothC equilibrium in diagnose_soc_depth_profile()
  # matches calculate_soc_rothc() long-run spin-up.
  rc_diag <- whep::diagnose_soc_depth_profile(
    dplyr::slice(bal, 1L),
    topsoil_input_share = 0.5,
    kinetics = "rothc"
  )
  rc_spin <- whep::calculate_soc_rothc(
    initial_soc_mgc_ha = 50,
    c_input_mgc_ha_yr = 2.5,
    years = 1500L,
    clay_pct = 22,
    climate_modifier = 1
  )
  testthat::expect_equal(
    rc_diag$baseline_eq_stock_mgc_ha,
    utils::tail(rc_spin$soc_total, 1L),
    tolerance = 1e-5
  )
})

testthat::test_that("end-to-end offline SOC chain conserves carbon", {
  testthat::local_mocked_bindings(
    .collect_garbage = function() invisible(NULL),
    .package = "whep"
  )

  # 1. Per-crop cropland soil C inputs (R/soil_carbon_inputs.R).
  sci <- whep::build_soil_carbon_inputs(
    resolution = "grid",
    data = .s6_sci_data(scale_c = 1),
    method_crop_weights = "static",
    method_manure_placement = "crop_area"
  )

  # 2. Per-land-use class C inputs (R/carbon_inputs.R).
  gn <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~c_input_mgc_ha_yr,
    ~humified_fraction, ~method_c_input,
    0.25, 0.25, 1L, 2020L, "grassland", 4.0, 0.12,  "lpjml_npp_minus_harvest",
    0.75, 0.25, 1L, 2020L, "grassland", 3.5, 0.12,  "lpjml_npp_minus_harvest"
  )
  ci <- whep::build_carbon_inputs(
    resolution = "grid",
    data = list(cropland = sci, grass_natural = gn),
    crop_groups = list(method = "none")
  )

  # Mass closure between build_soil_carbon_inputs() and build_carbon_inputs().
  sci_cell_area <- sci |>
    dplyr::summarise(
      crop_ha = sum(crop_area_ha),
      sci_mass = sum(total_c_input_mgc_ha_yr * crop_area_ha),
      .by = c("lon", "lat")
    )
  ci_crop <- ci |>
    dplyr::filter(land_use == "cropland") |>
    dplyr::inner_join(sci_cell_area, by = c("lon", "lat"))
  testthat::expect_equal(
    ci_crop$c_input_mgc_ha_yr * ci_crop$crop_ha,
    ci_crop$sci_mass,
    tolerance = 1e-11
  )

  # 3. Carbon balance over a 2-year horizon (R/carbon_balance.R).
  ci_2yr <- dplyr::bind_rows(ci, dplyr::mutate(ci, year = 2021L))
  lu_2yr <- ci_2yr |>
    dplyr::left_join(
      dplyr::select(sci_cell_area, "lon", "lat", "crop_ha"),
      by = c("lon", "lat")
    ) |>
    dplyr::transmute(
      lon = lon,
      lat = lat,
      area_code = 1L,
      year = year,
      land_use = land_use,
      area_ha = dplyr::if_else(land_use == "cropland", crop_ha, 50)
    )
  clim_2yr <- tidyr::expand_grid(
    lon = c(0.25, 0.75),
    lat = 0.25,
    area_code = 1L,
    year = c(2020L, 2021L)
  ) |>
    dplyr::mutate(climate_modifier = 0.95)
  clay_2yr <- tibble::tibble(lon = c(0.25, 0.75), lat = 0.25, clay_pct = 24)

  cb <- whep::build_carbon_balance(
    model = "rothc",
    resolution = "grid",
    data = list(
      c_inputs = ci_2yr,
      land_use = lu_2yr,
      climate = clim_2yr,
      clay = clay_2yr
    ),
    crop_groups = list(method = "none"),
    method_grazing = "lpjml"
  )
  testthat::expect_true(all(cb$method_soc == "rothc"))
  testthat::expect_true(all(cb$stock_mgc_ha > 0))

  # 4. Depth split and profile diagnostic consuming build_carbon_balance().
  shares <- c("0-30 cm" = 0.46, "30-100 cm" = 0.34, "100-300 cm" = 0.20)
  sp_cb <- whep::split_soc_inputs_by_depth(
    cb,
    depth_shares = shares,
    input_col = c_input_mgc_ha
  )
  sp_sum <- sp_cb |>
    dplyr::summarise(
      tot_h = sum(horizon_c_input),
      orig = dplyr::first(c_input_mgc_ha),
      .by = c("lon", "lat", "year", "land_use")
    )
  testthat::expect_equal(sp_sum$tot_h, sp_sum$orig, tolerance = 1e-12)

  dp_cb <- whep::diagnose_soc_depth_profile(
    cb,
    topsoil_input_share = 0.46,
    depth_stock_ratios = c(cropland = 0.47, grassland = 0.453),
    kinetics = "first_order"
  )
  testthat::expect_equal(
    dp_cb$topsoil_c_input_mgc_ha + dp_cb$subsoil_c_input_mgc_ha,
    dp_cb$c_input_mgc_ha,
    tolerance = 1e-12
  )
  testthat::expect_true(all(dp_cb$adjusted_eq_stock_mgc_ha > 0))
})

# =============================================================================
# 5. EDGE CASES, EMPTY TIBBLES, VALIDATION CONTRACTS & POINTBLANK CHECKS
# =============================================================================

testthat::test_that("SOC subsystem validates empty, NA, and invalid inputs", {
  # -- Empty 0-row inputs preserve schemas without crashing --
  empty_in <- tibble::tibble(land_use = character(), c_input_t_ha = numeric())
  empty_sp <- whep::split_soc_inputs_by_depth(
    empty_in,
    depth_shares = c("0-30 cm" = 0.5, "30-100 cm" = 0.5)
  )
  testthat::expect_identical(nrow(empty_sp), 0L)
  testthat::expect_true(all(
    c(
      "depth_horizon",
      "depth_share",
      "horizon_c_input",
      "method_depth_split"
    ) %in%
      names(empty_sp)
  ))

  empty_soc <- tibble::tibble(
    land_use = character(),
    area_ha = numeric(),
    stock_mgc_ha = numeric(),
    c_input_mgc_ha = numeric(),
    mineralization_mgc_ha = numeric()
  )
  empty_dp <- whep::diagnose_soc_depth_profile(
    empty_soc,
    topsoil_input_share = 0.5
  )
  testthat::expect_identical(nrow(empty_dp), 0L)
  testthat::expect_true("unmodelled_subsoil_mgc" %in% names(empty_dp))

  empty_adj <- whep::adjust_humification_for_cn(
    numeric(),
    numeric(),
    40,
    sensitivity = -0.5
  )
  testthat::expect_identical(nrow(empty_adj), 0L)

  empty_panel <- .s6_cn_panel()[0L, ]
  empty_dr <- whep::diagnose_humification_cn_drift(empty_panel)
  testthat::expect_identical(nrow(empty_dr$series), 0L)
  testthat::expect_identical(nrow(empty_dr$summary), 0L)
  testthat::expect_identical(nrow(empty_dr$trajectories), 0L)

  testthat::expect_identical(whep::soc_crop_group(integer(0L)), character(0L))

  empty_ci <- whep::build_carbon_inputs(
    data = list(
      cropland = tibble::tibble(
        lon = numeric(),
        lat = numeric(),
        area_code = integer(),
        item_prod_code = character(),
        year = integer(),
        total_c_input_mgc_ha_yr = numeric(),
        humified_fraction = numeric(),
        method_c_input = character(),
        crop_area_ha = numeric()
      ),
      grass_natural = tibble::tibble(
        lon = numeric(),
        lat = numeric(),
        area_code = integer(),
        year = integer(),
        land_use = character(),
        c_input_mgc_ha_yr = numeric(),
        humified_fraction = numeric(),
        method_c_input = character()
      )
    ),
    crop_groups = list(method = "none")
  )
  testthat::expect_identical(nrow(empty_ci), 0L)

  # -- NA clay handling contract across models --
  testthat::expect_false(anyNA(
    whep::calculate_soc_hsoc(50, 2, 5, clay_pct = NA)$soc_total
  ))
  testthat::expect_true(all(is.na(whep::calculate_soc_rothc(
    50,
    2,
    5,
    clay_pct = NA
  )$soc_total[-1L])))
  testthat::expect_true(all(is.na(whep::calculate_soc_century(
    50,
    2,
    5,
    clay_pct = NA
  )$soc_total[-1L])))

  # -- Invalid model & driver validation aborts (cli_abort / rlang_error) --
  testthat::expect_error(
    whep::calculate_soc_dynamics(
      model = "not_a_model",
      data = list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 3)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_soc_dynamics(
      model = "lpjml",
      data = list(initial_soc_mgc_ha = 50, c_input_mgc_ha_yr = 2, years = 3)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_soc_dynamics(
      model = "rothc",
      data = list(
        initial_soc_mgc_ha = 50,
        c_input_mgc_ha_yr = 2,
        years = 3,
        temp_c = 15
      )
    ),
    class = "whep_absent_input"
  )

  # Invalid years & climate_modifier across all 6 models.
  purrr::iwalk(.s6_models(), \(spec, nm) {
    testthat::expect_error(
      spec$fn(50, 2, years = -1, clay_pct = 20),
      class = "whep_soc_invalid_input",
      label = paste(nm, "negative years")
    )
    testthat::expect_error(
      spec$fn(50, 2, years = NA_real_, clay_pct = 20),
      class = "whep_soc_invalid_input",
      label = paste(nm, "NA years")
    )
    testthat::expect_error(
      spec$fn(50, 2, years = 3, clay_pct = 20, climate_modifier = -0.5),
      class = "whep_soc_invalid_input",
      label = paste(nm, "negative cm")
    )
    testthat::expect_error(
      spec$fn(50, 2, years = 3, clay_pct = 20, climate_modifier = NA_real_),
      class = "whep_soc_invalid_input",
      label = paste(nm, "NA cm")
    )
  })

  # build_carbon_balance() argument validation contracts.
  testthat::expect_error(
    whep::build_carbon_balance(model = "unknown_soc"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(init = "invalid_init"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(block_years = 0),
    class = "whep_bad_block_years"
  )
  testthat::expect_error(
    whep::build_carbon_balance(
      class_water = "regime",
      crop_groups = list(method = "none")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(
      init = "supplied",
      data = .s6_cb_data(vanish = FALSE),
      crop_groups = list(method = "none"),
      method_grazing = "lpjml"
    ),
    class = "rlang_error"
  )

  # Climate modifier input guards.
  testthat::expect_error(
    whep::soc_rate_modifier_rothc("hot", 10, 20, 0),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_rothc(c(10, 20), c(1, 2, 3), 20, 0),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_rothc(15, 10, 20, 0, soil_depth_m = 0),
    class = "whep_soc_climate_input"
  )
  testthat::expect_error(
    whep::soc_rate_modifier_icbm(15, 0.25, 0.30, t_wilt = 0, porosity = 0.45),
    class = "whep_soc_climate_input"
  )

  # Humification C:N drift guards.
  testthat::expect_error(
    whep::adjust_humification_for_cn(0.3, 50, 40),
    class = "whep_chc_invalid_arg"
  )
  testthat::expect_error(
    whep::adjust_humification_for_cn(1.2, 50, 40, sensitivity = -0.5),
    class = "whep_chc_invalid_range"
  )
  testthat::expect_error(
    whep::adjust_humification_for_cn(0.3, -5, 40, sensitivity = -0.5),
    class = "whep_chc_invalid_range"
  )
  testthat::expect_error(
    whep::adjust_humification_for_cn(0.3, 50, 40, -0.5, bounds = c(0.6, 0.2)),
    class = "whep_chc_invalid_bounds"
  )
  testthat::expect_error(
    whep::diagnose_humification_cn_drift(
      dplyr::bind_rows(.s6_cn_panel(), dplyr::slice(.s6_cn_panel(), 1L))
    ),
    class = "whep_chc_duplicate_year"
  )
  testthat::expect_error(
    whep::diagnose_humification_cn_drift(.s6_cn_panel(k_val = 0)),
    class = "whep_chc_zero_k_init"
  )

  # Depth-profile guards.
  ok_tbl <- tibble::tibble(land_use = "cropland", c_input_t_ha = 3.0)
  testthat::expect_error(
    whep::split_soc_inputs_by_depth(
      ok_tbl,
      depth_shares = c("0-30 cm" = 0.6, "30-100 cm" = 0.6)
    ),
    class = "whep_cdp_bad_depth_shares"
  )
  testthat::expect_error(
    whep::split_soc_inputs_by_depth(
      tibble::tibble(land_use = "cropland", c_input_t_ha = NA_real_),
      depth_shares = c("0-30 cm" = 0.5, "30-100 cm" = 0.5)
    ),
    class = "whep_cdp_bad_input_values"
  )
  testthat::expect_error(
    whep::split_soc_inputs_by_depth(
      ok_tbl,
      depth_shares = list(natural = c("0-30 cm" = 0.5, "30-100 cm" = 0.5))
    ),
    class = "whep_cdp_unmatched_land_use"
  )
  testthat::expect_error(
    whep::diagnose_soc_depth_profile(
      tibble::tibble(
        stock_mgc_ha = 50,
        c_input_mgc_ha = 2,
        mineralization_mgc_ha = 2
      ),
      topsoil_input_share = 0
    ),
    class = "whep_cdp_bad_topsoil_share"
  )
  testthat::expect_error(
    whep::diagnose_soc_depth_profile(
      tibble::tibble(stock_mgc_ha = 50, c_input_mgc_ha = 2),
      topsoil_input_share = 0.5,
      kinetics = "first_order"
    ),
    class = "whep_cdp_missing_decay_rate"
  )
  testthat::expect_error(
    whep::diagnose_soc_depth_profile(
      tibble::tibble(stock_mgc_ha = 50, c_input_mgc_ha = 2),
      topsoil_input_share = 0.5,
      kinetics = "rothc"
    ),
    class = "whep_cdp_missing_rothc_inputs"
  )

  # Crop-group guards.
  testthat::expect_error(
    whep::soc_crop_group(999999L),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::soc_crop_group(15L, irrigated = NA),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::soc_crop_group(15.5),
    class = "rlang_error"
  )
})

testthat::test_that("pointblank invariants hold across SOC subsystem outputs", {
  testthat::skip_if_not_installed("pointblank")
  testthat::local_mocked_bindings(
    .collect_garbage = function() invisible(NULL),
    .package = "whep"
  )

  models <- names(.s6_models())
  stacked <- purrr::map(models, \(m) {
    whep::calculate_soc_dynamics(
      model = m,
      data = list(
        initial_soc_mgc_ha = 55,
        c_input_mgc_ha_yr = 2.5,
        years = 15L,
        clay_pct = 24,
        climate_modifier = 1.0
      )
    )
  }) |>
    dplyr::bind_rows()

  stacked |>
    pointblank::expect_col_exists(c(
      "year",
      "pool",
      "stock_mgc_ha",
      "soc_total",
      "method_soc"
    )) |>
    pointblank::expect_col_vals_not_null(c(
      "year",
      "pool",
      "stock_mgc_ha",
      "soc_total",
      "method_soc"
    )) |>
    pointblank::expect_col_vals_gte(
      c("stock_mgc_ha", "soc_total"),
      value = 0
    ) |>
    pointblank::expect_col_vals_in_set("method_soc", set = models)

  bal <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = .s6_cb_data(vanish = TRUE, raw_clim = FALSE),
    crop_groups = list(method = "none"),
    method_grazing = "lpjml"
  )
  bal |>
    pointblank::expect_col_exists(c(
      "stock_mgc_ha",
      "mineralization_mgc_ha",
      "c_input_mgc_ha",
      "luc_transfer_mgc",
      "method_soc",
      "method_soc_init"
    )) |>
    pointblank::expect_col_vals_not_null(c(
      "stock_mgc_ha",
      "mineralization_mgc_ha",
      "c_input_mgc_ha",
      "luc_transfer_mgc"
    )) |>
    pointblank::expect_col_vals_gte(
      c("stock_mgc_ha", "mineralization_mgc_ha", "c_input_mgc_ha"),
      value = 0
    ) |>
    pointblank::expect_col_vals_in_set("method_soc", set = "hsoc")

  dp <- whep::diagnose_soc_depth_profile(
    bal,
    topsoil_input_share = 0.45,
    depth_stock_ratios = 0.46,
    kinetics = "first_order"
  )
  dp |>
    pointblank::expect_col_vals_between(
      "topsoil_input_share",
      left = 0,
      right = 1
    ) |>
    pointblank::expect_col_vals_gte(
      c(
        "topsoil_c_input_mgc_ha",
        "subsoil_c_input_mgc_ha",
        "adjusted_stock_mgc_ha",
        "unmodelled_subsoil_mgc_ha"
      ),
      value = 0
    )

  cn_dr <- whep::diagnose_humification_cn_drift(.s6_cn_panel())
  cn_dr$trajectories |>
    pointblank::expect_col_vals_between("h_adjusted", left = 0, right = 1) |>
    pointblank::expect_col_vals_gte(
      c("humified_c_t_ha", "mineralized_c_t_ha", "soc_t_ha"),
      value = 0
    )
})
