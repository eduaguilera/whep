# Offline physical conservation, non-negativity, boundary, and monotonicity
# invariant tests for the six soil organic carbon turnover models in
# R/soc_models.R (HSOC, RothC, ICBM, AMG, Century, LPJmL) and the water-balance
# functions and pure helpers in R/water_balance.R.
#
# Every test is 100% self-contained and offline: no pins, no network calls, and
# no WHEP_* environment variables are touched.

.inv_soc_registry <- function() {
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

# Exact substep-integrated annual CO2 respiration for RothC, computed from the
# same Coleman & Jenkinson decomposition-and-recycling substep in soc_models.R.
.inv_rothc_annual_resp <- function(soc0, c_in, years, clay, cm) {
  iom <- 0.049 * soc0^1.139
  pools <- whep:::.rothc_init_pools(soc0 - iom)
  splits <- whep:::.rothc_splits(clay)
  rates <- whep:::.soc_rates("rothc", c("dpm", "rpm", "bio", "hum"))
  dt <- 1 / 12
  n_sub <- whep:::.rothc_substeps(rates, cm, dt)
  dt_sub <- dt / n_sub
  f_vec <- 1 - exp(-unname(rates) * cm * dt_sub)
  resp_frac <- 1 - splits$frac_bio - splits$frac_hum
  r_vec <- resp_frac * f_vec
  fb <- splits$frac_bio
  fh <- splits$frac_hum
  mat <- matrix(
    c(
      1 - f_vec[[1L]],
      0,
      fb * f_vec[[1L]],
      fh * f_vec[[1L]],
      0,
      1 - f_vec[[2L]],
      fb * f_vec[[2L]],
      fh * f_vec[[2L]],
      0,
      0,
      1 - f_vec[[3L]] + fb * f_vec[[3L]],
      fh * f_vec[[3L]],
      0,
      0,
      fb * f_vec[[4L]],
      1 - f_vec[[4L]] + fh * f_vec[[4L]]
    ),
    nrow = 4L,
    ncol = 4L
  )
  in_vec <- c(
    c_in / 12 * splits$frac_dpm / n_sub,
    c_in / 12 * splits$frac_rpm / n_sub,
    0,
    0
  )
  state <- c(pools$dpm, pools$rpm, pools$bio, pools$hum)
  purrr::reduce(
    seq_len(years),
    \(acc, yr_idx) {
      res <- purrr::reduce(
        seq_len(12L * n_sub),
        \(st, sub_idx) {
          resp <- sum(r_vec * st$v)
          v_next <- as.numeric(mat %*% st$v) + in_vec
          list(v = v_next, resp = st$resp + resp)
        },
        .init = list(v = acc$v, resp = 0)
      )
      list(v = res$v, annual = c(acc$annual, res$resp))
    },
    .init = list(v = state, annual = numeric(0L))
  )$annual
}

# Exact continuous-time annual respiration for ICBM via numerical integration
# of R(t) = (1 - h) * k_y * Y(t) + k_o * O(t) over each [t, t + 1] interval.
.inv_icbm_annual_resp <- function(soc0, c_in, years, cm) {
  k_y <- whep:::.soc_param("icbm", "young", "decomposition_rate") * cm
  k_o <- whep:::.soc_param("icbm", "old", "decomposition_rate") * cm
  h <- whep:::.soc_param("icbm", "transfer", "humification_coefficient")
  y_ss <- if (k_y > 0) c_in / k_y else 0
  o_ss <- if (k_o > 0) h * c_in / k_o else 0
  y_frac <- if (k_o > 0 && k_y > 0) 1 / (1 + h * k_y / k_o) else 0
  y_0 <- y_frac * soc0
  o_0 <- max(soc0 - y_0, 0)
  purrr::map_dbl(seq_len(years), \(yr) {
    stats::integrate(
      \(tau) {
        y_t <- if (k_y > 0) {
          y_ss + (y_0 - y_ss) * exp(-k_y * tau)
        } else {
          y_0 + c_in * tau
        }
        o_t <- whep:::.icbm_old_series(tau, o_ss, o_0, y_ss, y_0, k_y, k_o, h)
        (1 - h) * k_y * y_t + k_o * o_t
      },
      lower = yr - 1,
      upper = yr,
      rel.tol = 1e-11
    )$value
  })
}

# Exact continuous-time annual respiration for AMG: immediate humification loss
# (1 - h) * I plus active-pool mineralization k * integral(Ca(t) dt).
.inv_amg_annual_resp <- function(traj, c_in, cm, c_input_type = NA) {
  k <- whep:::.soc_param("amg", "active", "decomposition_rate") * cm
  h <- whep:::.amg_h(c_input_type)
  n_yr <- nrow(traj) - 1L
  if (k == 0) {
    return(rep((1 - h) * c_in, n_yr))
  }
  ca_ss <- h * c_in / k
  ca_start <- traj$ca[seq_len(n_yr)]
  (1 - h) * c_in + k * ca_ss + (ca_start - ca_ss) * (1 - exp(-k))
}

# Century per-pool respired fraction of decomposition outflow.
.inv_century_resp_fracs <- function(params) {
  c(
    str = 1 - params$a_str_act - params$a_str_slw,
    met = 1 - params$a_met_act,
    act = 1 - params$a_act_slw - params$a_act_pas,
    slw = 1 - params$a_slw_act - params$a_slw_pas,
    pas = 1 - params$a_pas_act
  )
}

# Parameter vector layout consumed by whep:::.century_rhs().
.inv_century_pvec <- function(params, c_in) {
  c(
    params$k_str,
    params$k_met,
    params$k_act,
    params$k_slw,
    params$k_pas,
    params$a_str_act,
    params$a_str_slw,
    params$a_met_act,
    params$a_act_slw,
    params$a_act_pas,
    params$a_slw_act,
    params$a_slw_pas,
    params$a_pas_act,
    params$fs * c_in,
    params$fm * c_in
  )
}

.inv_wb_select_var <- function(flux, var) {
  dplyr::select(
    flux,
    "lon",
    "lat",
    "year",
    "month",
    value = dplyr::all_of(var)
  )
}

# Build a multi-cell, multi-polity, multi-year offline water-balance fixture
# that closes the 4-term water budget exactly for every cell-year.
.inv_wb_fixture <- function(
  years = 2000L:2002L,
  zero_water = FALSE,
  drydown = FALSE,
  prec_scale = 1,
  irrig_scale = 1,
  area_scale = 1,
  with_cft = TRUE
) {
  cells <- tibble::tribble(
    ~lon,   ~lat,   ~area_code, ~polity_frac, ~cell_area_ha,
     9.25,  47.75,  11L,        1.0,          25000,
    10.25,  47.75,  11L,        0.5,          40000,
   -55.25, -12.25,  21L,        1.0,          35000
  ) |>
    dplyr::mutate(
      cell_area_ha = cell_area_ha * area_scale,
      aet_base = c(55, 42, 85),
      irrig_base = c(6, 12, 18),
      surf_base = c(4, 3, 8),
      lat_base = c(6, 5, 9),
      seep_base = c(9, 7, 14)
    )

  thickness_mm <- c(200, 300, 500, 1000, 1000, 10000)
  porosity <- 0.4

  # Build continuous multi-year monthly saturation per cell and layer so that
  # year-to-year December lags are physically meaningful and non-trivial.
  swc <- tidyr::expand_grid(
    dplyr::select(cells, "lon", "lat"),
    year = years,
    month = 1L:12L,
    layer = 1L:6L
  ) |>
    dplyr::mutate(
      yr_idx = match(year, years) - 1L,
      base_sat = 0.48 - 0.03 * (layer - 1L) + ifelse(lon < 0, 0.04, 0),
      step_mo = if (isTRUE(zero_water)) {
        0
      } else if (isTRUE(drydown)) {
        -0.002
      } else {
        -0.001 * (1 + 0.25 * yr_idx)
      },
      value = base_sat + step_mo * (12L * yr_idx + (month - 1L))
    ) |>
    dplyr::select("lon", "lat", "year", "month", "layer", "value")

  # Compute exact soil-water storage change per cell-year to close the budget.
  swc_chg <- whep:::.wb_swc_change(swc)

  grid_ym <- tidyr::expand_grid(cells, year = years, month = 1L:12L) |>
    dplyr::left_join(swc_chg, by = c("lon", "lat", "year"))

  flux <- if (isTRUE(zero_water)) {
    dplyr::mutate(
      grid_ym,
      transp = 0,
      evap = 0,
      interc = 0,
      irrig = 0,
      runoff_surf = 0,
      runoff_lat = 0,
      seepage = 0,
      runoff = 0,
      prec = 0
    )
  } else if (isTRUE(drydown)) {
    # Zero precipitation and zero irrigation; AET draws strictly from soil-water
    # storage depletion (-soil_water_change_mm > 0) so the 4-term budget closes.
    dplyr::mutate(
      grid_ym,
      aet_mo = pmax(-soil_water_change_mm / 12, 0),
      transp = 0.7 * aet_mo,
      evap = 0.2 * aet_mo,
      interc = 0.1 * aet_mo,
      irrig = 0,
      runoff_surf = 0,
      runoff_lat = 0,
      seepage = 0,
      runoff = 0,
      prec = 0
    )
  } else {
    dplyr::mutate(
      grid_ym,
      yr_mult = 1 + 0.05 * (year - min(years)),
      transp = 0.65 * aet_base * yr_mult,
      evap = 0.25 * aet_base * yr_mult,
      interc = 0.10 * aet_base * yr_mult,
      runoff_surf = surf_base * yr_mult,
      runoff_lat = lat_base * yr_mult,
      seepage = seep_base * yr_mult,
      runoff = runoff_surf + runoff_lat + seepage,
      need_yr = 12 *
        (transp + evap + interc + runoff_surf + runoff_lat + seepage) +
        soil_water_change_mm,
      irrig_yr = 12 * irrig_base * yr_mult * irrig_scale,
      prec_yr = pmax(need_yr - irrig_yr, 0) * prec_scale,
      # When prec_scale == 0 (pure irrigated boundary), shift full need to irrig
      irrig = if (prec_scale == 0) need_yr / 12 else irrig_yr / 12,
      prec = if (prec_scale == 0) 0 else prec_yr / 12
    )
  }

  cell_polity <- dplyr::select(
    cells,
    "lon",
    "lat",
    "area_code",
    "polity_frac",
    "cell_area_ha"
  )

  flux_vars <- c(
    "transp",
    "evap",
    "interc",
    "prec",
    "irrig",
    "runoff",
    "runoff_surf",
    "runoff_lat",
    "seepage"
  )
  inputs <- c(
    purrr::map(
      stats::setNames(flux_vars, flux_vars),
      \(v) .inv_wb_select_var(flux, v)
    ),
    list(swc = swc, cell_polity = cell_polity)
  )

  if (isTRUE(with_cft)) {
    bands_tbl <- tibble::tribble(
      ~band, ~band_name,          ~sf_val, ~blue_val, ~green_val,
      1L,    "rainfed maize",     0.25,    0,         320,
      2L,    "irrigated maize",   0.15,    240,       180,
      3L,    "rainfed grassland", 0.30,    0,         260
    )
    cft_grid <- tidyr::expand_grid(
      dplyr::select(cells, "lon", "lat"),
      year = years,
      bands_tbl
    ) |>
      dplyr::mutate(
        blue_val = if (isTRUE(zero_water) || irrig_scale == 0) 0 else blue_val,
        green_val = if (isTRUE(zero_water)) 0 else green_val
      )
    inputs$stand_frac <- dplyr::transmute(
      cft_grid,
      lon = lon,
      lat = lat,
      year = year,
      band = band,
      band_name = band_name,
      value = sf_val
    )
    inputs$cft_consump_water_b <- dplyr::transmute(
      cft_grid,
      lon = lon,
      lat = lat,
      year = year,
      band = band,
      band_name = band_name,
      value = blue_val
    )
    inputs$cft_consump_water_g <- dplyr::transmute(
      cft_grid,
      lon = lon,
      lat = lat,
      year = year,
      band = band,
      band_name = band_name,
      value = green_val
    )
  }

  list(inputs = inputs, thickness_mm = thickness_mm, porosity = porosity)
}

# =============================================================================
# 1. SOC MODEL PHYSICAL INVARIANTS (all 6 models in R/soc_models.R)
# =============================================================================

testthat::test_that("all six SOC models maintain non-negative pools over multi-decade runs", {
  reg <- .inv_soc_registry()
  scenarios <- tibble::tribble(
    ~soc0, ~c_in, ~years, ~clay, ~cm,
    0,     0,     60L,    20,    1.0,
    0,     3,     60L,    10,    1.0,
    25,    0,     80L,    5,     1.8,
    50,    2,     100L,   20,    1.0,
    120,   0.5,   80L,    60,    0.4,
    200,   8,     60L,    35,    1.5,
    50,    2,     50L,    20,    0.0
  )

  purrr::iwalk(reg, \(spec, nm) {
    purrr::pwalk(scenarios, \(soc0, c_in, years, clay, cm) {
      out <- spec$fn(
        initial_soc_mgc_ha = soc0,
        c_input_mgc_ha_yr = c_in,
        years = years,
        clay_pct = clay,
        climate_modifier = cm
      )
      testthat::expect_identical(
        nrow(out),
        years + 1L,
        label = paste(nm, "row count")
      )
      purrr::walk(spec$pools, \(p) {
        vals <- out[[p]]
        testthat::expect_true(
          all(is.finite(vals)),
          label = paste(nm, p, "finite")
        )
        testthat::expect_true(
          all(vals >= -1e-12),
          label = paste(nm, p, "non-negative")
        )
      })
      testthat::expect_true(
        all(is.finite(out$soc_total) & out$soc_total >= -1e-12),
        label = paste(nm, "soc_total non-negative")
      )
      # Upper bound: SOC cannot exceed initial stock plus cumulative C input.
      upper <- soc0 + c_in * out$year
      testthat::expect_true(
        all(out$soc_total <= upper + 1e-8),
        label = paste(nm, "no spontaneous carbon creation")
      )
    })
  })
})

testthat::test_that("zero C input yields strictly non-increasing SOC bounded by inert stock", {
  reg <- .inv_soc_registry()
  soc0 <- 80
  iom80 <- 0.049 * soc0^1.139
  f_iom_amg <- whep:::.soc_param("amg", "stable", "inert_fraction")

  purrr::iwalk(reg, \(spec, nm) {
    out <- spec$fn(
      initial_soc_mgc_ha = soc0,
      c_input_mgc_ha_yr = 0,
      years = 80L,
      clay_pct = 25,
      climate_modifier = 1
    )
    steps <- diff(out$soc_total)
    testthat::expect_true(
      all(steps <= 1e-12),
      label = paste(nm, "non-increasing under zero input")
    )
    testthat::expect_lt(
      utils::tail(out$soc_total, 1L),
      out$soc_total[[1L]],
      label = paste(nm, "strictly loses carbon over 80 years")
    )

    inert_floor <- switch(
      nm,
      hsoc = iom80,
      rothc = iom80,
      amg = f_iom_amg * soc0,
      0
    )
    testthat::expect_true(
      all(out$soc_total >= inert_floor - 1e-10),
      label = paste(nm, "bounded below by inert floor")
    )
    if (nm %in% c("hsoc", "rothc")) {
      testthat::expect_equal(out$iom, rep(iom80, nrow(out)), tolerance = 1e-12)
    }
    if (nm == "amg") {
      testthat::expect_equal(
        out$cs,
        rep(f_iom_amg * soc0, nrow(out)),
        tolerance = 1e-12
      )
    }
  })
})

testthat::test_that("all six SOC models are strictly monotone in annual C input", {
  reg <- .inv_soc_registry()
  # Strictly positive inputs keep identical steady-state initial pool fractions
  # in HSOC and LPJmL (at c_input = 0 both place 100% of soc0 in the slow/humus
  # pool, creating a discontinuous initial-partition shift when soc0 > 0).
  pos_inputs <- c(0.5, 2, 5, 10)
  bare_inputs <- c(0, 0.5, 2, 5, 10)

  purrr::iwalk(reg, \(spec, nm) {
    runs <- purrr::map(pos_inputs, \(ci) {
      spec$fn(
        initial_soc_mgc_ha = 50,
        c_input_mgc_ha_yr = ci,
        years = 50L,
        clay_pct = 25,
        climate_modifier = 1
      )
    })
    end_totals <- purrr::map_dbl(runs, \(df) utils::tail(df$soc_total, 1L))
    testthat::expect_true(
      all(diff(end_totals) > 0),
      label = paste(nm, "ending soc_total strictly increasing in c_input")
    )
    # Every active/decomposing pool must also strictly increase with c_input.
    purrr::walk(spec$active, \(p) {
      end_p <- purrr::map_dbl(runs, \(df) utils::tail(df[[p]], 1L))
      testthat::expect_true(
        all(diff(end_p) > 0),
        label = paste(nm, p, "strictly increasing in c_input")
      )
    })

    # From bare soil (soc0 = 0), strict monotonicity holds from c_in = 0.
    bare_totals <- purrr::map_dbl(bare_inputs, \(ci) {
      out <- spec$fn(
        initial_soc_mgc_ha = 0,
        c_input_mgc_ha_yr = ci,
        years = 50L,
        clay_pct = 25,
        climate_modifier = 1
      )
      utils::tail(out$soc_total, 1L)
    })
    testthat::expect_true(
      all(diff(bare_totals) > 0),
      label = paste(nm, "bare-soil ending soc_total strictly increasing from 0")
    )
  })

  # AMG steady_state is also strictly increasing in C input and humification.
  amg_ss_in <- purrr::map_dbl(c(0.5, 2, 5), \(ci) {
    out <- whep::calculate_soc_amg(
      50,
      ci,
      years = 30L,
      init_mode = "steady_state"
    )
    utils::tail(out$soc_total, 1L)
  })
  testthat::expect_true(all(diff(amg_ss_in) > 0))

  amg_types <- c(
    "none",
    "straw_returned",
    NA_character_,
    "green manure",
    "manure"
  )
  amg_by_type <- purrr::map_dbl(amg_types, \(tp) {
    out <- whep::calculate_soc_amg(50, 3, years = 50L, c_input_type = tp)
    utils::tail(out$soc_total, 1L)
  })
  testthat::expect_true(all(diff(amg_by_type) > 0))
})

testthat::test_that("all six SOC models preserve initial-stock order and bare-soil linearity", {
  reg <- .inv_soc_registry()

  purrr::iwalk(reg, \(spec, nm) {
    # Comparison principle: s0_lo < s0_hi implies SOC_lo(t) < SOC_hi(t).
    lo <- spec$fn(20, 2.5, years = 50L, clay_pct = 25, climate_modifier = 1)
    hi <- spec$fn(120, 2.5, years = 50L, clay_pct = 25, climate_modifier = 1)
    testthat::expect_true(
      all(hi$soc_total > lo$soc_total),
      label = paste(nm, "strictly preserves initial-stock ordering")
    )

    # Homogeneity of degree 1 from bare soil (soc0 = 0): doubling C input
    # exactly doubles every pool and total SOC across all years.
    # Century uses deSolve::lsoda (default rtol/atol = 1e-6), so allow 1e-4
    # relative tolerance on its small fast-turning metabolic pool (~0.028).
    base <- spec$fn(0, 2, years = 40L, clay_pct = 25, climate_modifier = 1)
    dbl <- spec$fn(0, 4, years = 40L, clay_pct = 25, climate_modifier = 1)
    tol <- if (nm == "century") 1e-4 else 1e-12
    testthat::expect_equal(
      dbl$soc_total,
      2 * base$soc_total,
      tolerance = tol,
      label = paste(nm, "bare-soil homogeneity in c_input")
    )
    purrr::walk(spec$pools, \(p) {
      testthat::expect_equal(
        dbl[[p]],
        2 * base[[p]],
        tolerance = tol,
        label = paste(nm, p, "bare-soil pool homogeneity")
      )
    })
  })
})

testthat::test_that("multi-pool sum equals soc_total across all six models and dynamics wrapper", {
  reg <- .inv_soc_registry()

  purrr::iwalk(reg, \(spec, nm) {
    wide <- spec$fn(
      initial_soc_mgc_ha = 65,
      c_input_mgc_ha_yr = 3.2,
      years = 50L,
      clay_pct = 22,
      climate_modifier = 1.15
    )
    pool_sum <- purrr::reduce(purrr::map(spec$pools, \(p) wide[[p]]), `+`)
    testthat::expect_equal(
      pool_sum,
      wide$soc_total,
      tolerance = 1e-12,
      label = paste(nm, "wide sum(pools) == soc_total")
    )

    long <- whep::calculate_soc_dynamics(
      model = nm,
      data = list(
        initial_soc_mgc_ha = 65,
        c_input_mgc_ha_yr = 3.2,
        years = 50L,
        clay_pct = 22,
        climate_modifier = 1.15
      )
    )
    by_yr <- long |>
      dplyr::summarise(
        pool_sum = sum(stock_mgc_ha),
        soc_total = dplyr::first(soc_total),
        n_tot = dplyr::n_distinct(soc_total),
        min_pool = min(stock_mgc_ha),
        .by = year
      )
    testthat::expect_true(all(by_yr$n_tot == 1L))
    testthat::expect_true(all(by_yr$min_pool >= -1e-12))
    testthat::expect_equal(
      by_yr$pool_sum,
      by_yr$soc_total,
      tolerance = 1e-12,
      label = paste(nm, "long sum(pools) == soc_total")
    )
    testthat::expect_equal(
      by_yr$soc_total,
      wide$soc_total,
      tolerance = 1e-12,
      label = paste(nm, "dynamics wrapper matches direct model")
    )
  })
})

testthat::test_that("exact mass balance delta_soc == c_input - respiration holds for all six SOC models", {
  soc0 <- 60
  c_in <- 3.0
  years <- 40L
  clay <- 25
  cm <- 1.1

  # 1. HSOC: discrete annual recurrence.
  hsoc <- whep::calculate_soc_hsoc(
    soc0,
    c_in,
    years,
    clay_pct = clay,
    climate_modifier = cm
  )
  k_f <- whep:::.soc_param("hsoc", "fresh", "decomposition_rate") * cm
  k_h <- whep:::.soc_param("hsoc", "humus", "decomposition_rate") * cm
  resp_hsoc <- k_f *
    hsoc$fresh[seq_len(years)] +
    k_h * hsoc$humus[seq_len(years)]
  testthat::expect_true(all(resp_hsoc > 0))
  testthat::expect_equal(
    diff(hsoc$soc_total),
    c_in - resp_hsoc,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    (utils::tail(hsoc$soc_total, 1L) - hsoc$soc_total[[1L]]) + sum(resp_hsoc),
    c_in * years,
    tolerance = 1e-11
  )

  # 2. RothC: substep-integrated CO2 flux matches annual affine step.
  rothc <- whep::calculate_soc_rothc(
    soc0,
    c_in,
    years,
    clay_pct = clay,
    climate_modifier = cm
  )
  resp_rothc <- .inv_rothc_annual_resp(soc0, c_in, years, clay, cm)
  testthat::expect_true(all(resp_rothc > 0))
  testthat::expect_equal(
    diff(rothc$soc_total),
    c_in - resp_rothc,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    (utils::tail(rothc$soc_total, 1L) - rothc$soc_total[[1L]]) +
      sum(resp_rothc),
    c_in * years,
    tolerance = 1e-10
  )

  # 3. ICBM: continuous-time integral of (1 - h)*k_y*Y(t) + k_o*O(t).
  icbm <- whep::calculate_soc_icbm(soc0, c_in, years, climate_modifier = cm)
  resp_icbm <- .inv_icbm_annual_resp(soc0, c_in, years, cm)
  testthat::expect_true(all(resp_icbm > 0))
  testthat::expect_equal(
    diff(icbm$soc_total),
    c_in - resp_icbm,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    (utils::tail(icbm$soc_total, 1L) - icbm$soc_total[[1L]]) + sum(resp_icbm),
    c_in * years,
    tolerance = 1e-8
  )

  # 4. AMG: immediate humification loss (1 - h)*I + active mineralization.
  amg_fixed <- whep::calculate_soc_amg(soc0, c_in, years, climate_modifier = cm)
  resp_amg_f <- .inv_amg_annual_resp(amg_fixed, c_in, cm)
  testthat::expect_true(all(resp_amg_f > 0))
  testthat::expect_equal(
    diff(amg_fixed$soc_total),
    c_in - resp_amg_f,
    tolerance = 1e-12
  )

  amg_ss <- whep::calculate_soc_amg(
    soc0,
    c_in,
    years,
    climate_modifier = cm,
    c_input_type = "manure",
    init_mode = "steady_state"
  )
  resp_amg_ss <- .inv_amg_annual_resp(amg_ss, c_in, cm, c_input_type = "manure")
  testthat::expect_equal(resp_amg_ss, rep(c_in, years), tolerance = 1e-12)
  testthat::expect_equal(
    diff(amg_ss$soc_total),
    c_in - resp_amg_ss,
    tolerance = 1e-12
  )

  # 5. Century: dissipative transfers + instantaneous & integrated ODE balance.
  cent <- whep::calculate_soc_century(
    soc0,
    c_in,
    years,
    clay_pct = clay,
    climate_modifier = cm
  )
  params <- whep:::.century_params(clay, cm)
  r_fracs <- .inv_century_resp_fracs(params)
  testthat::expect_true(all(r_fracs > 0 & r_fracs < 1))
  p_vec <- .inv_century_pvec(params, c_in)
  k_vec <- p_vec[1L:5L]
  probe_state <- c(str = 3.5, met = 1.2, act = 4.0, slw = 22.0, pas = 30.0)
  rhs_probe <- whep:::.century_rhs(0, probe_state, p_vec)[[1L]]
  inst_resp <- sum(r_fracs * k_vec * probe_state)
  testthat::expect_equal(sum(rhs_probe), c_in - inst_resp, tolerance = 1e-12)

  aug_sol <- deSolve::lsoda(
    y = c(whep:::.century_init(soc0), r_cum = 0),
    times = seq.int(0L, years),
    func = \(t, st, parms) {
      d_pools <- whep:::.century_rhs(t, st[1L:5L], parms)[[1L]]
      d_resp <- sum(r_fracs * k_vec * st[1L:5L])
      list(c(d_pools, d_resp))
    },
    parms = p_vec
  )
  aug_tot <- rowSums(aug_sol[, 2L:6L])
  resp_cent <- diff(as.double(aug_sol[, 7L]))
  testthat::expect_true(all(resp_cent > 0))
  # Same ODE run conserves total carbon + cumulative respiration to ~1e-10;
  # cross-run comparison with calculate_soc_century() matches within lsoda tol.
  testthat::expect_equal(diff(aug_tot), c_in - resp_cent, tolerance = 1e-10)
  testthat::expect_equal(
    diff(cent$soc_total),
    c_in - resp_cent,
    tolerance = 1e-5
  )
  testthat::expect_equal(
    (utils::tail(cent$soc_total, 1L) - cent$soc_total[[1L]]) + sum(resp_cent),
    c_in * years,
    tolerance = 1e-5
  )

  # 6. LPJmL: litter atmospheric respiration + fast/slow mineral decay.
  lpjml <- whep::calculate_soc_lpjml(soc0, c_in, years, climate_modifier = cm)
  atm <- whep:::.soc_param("lpjml", "litter", "atmosphere_fraction")
  k_fast <- whep:::.soc_param("lpjml", "fast", "decomposition_rate") * cm
  k_slow <- whep:::.soc_param("lpjml", "slow", "decomposition_rate") * cm
  resp_lpj <- atm *
    c_in +
    k_fast * lpjml$fast[seq_len(years)] +
    k_slow * lpjml$slow[seq_len(years)]
  testthat::expect_true(all(resp_lpj > 0))
  testthat::expect_equal(
    diff(lpjml$soc_total),
    c_in - resp_lpj,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    (utils::tail(lpjml$soc_total, 1L) - lpjml$soc_total[[1L]]) + sum(resp_lpj),
    c_in * years,
    tolerance = 1e-11
  )
})

# =============================================================================
# 2. WATER BALANCE PHYSICAL CONSERVATION, BOUNDARY & VALIDATION INVARIANTS
# =============================================================================

testthat::test_that("water balance rejects invalid methods, incompatible pairs, and invalid layers", {
  defaults <- whep:::.wb_resolve_method(list())
  testthat::expect_identical(
    defaults,
    list(
      aet = "components",
      drainage = "seepage",
      runoff = "total_minus_seepage",
      blue_green = "cft_native",
      partial_year = "abort"
    )
  )

  # Malformed method container or unknown keys.
  bad_containers <- list(
    "seepage",
    42,
    tibble::tibble(drainage = "seepage"),
    list("seepage"),
    list(unknown_term = "foo")
  )
  purrr::walk(bad_containers, \(m) {
    testthat::expect_error(
      whep:::.wb_resolve_method(m),
      class = "whep_wb_invalid_method"
    )
  })

  # Invalid member values for each of the five method entries.
  bad_values <- list(
    list(aet = "penman"),
    list(drainage = "magic"),
    list(runoff = "raw_total"),
    list(blue_green = "fifty_fifty"),
    list(partial_year = "silently_sum")
  )
  purrr::walk(bad_values, \(m) {
    testthat::expect_error(
      whep:::.wb_resolve_method(m),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::build_water_balance(method = m, example = TRUE),
      class = "rlang_error"
    )
  })

  # Residual drainage is incompatible with total_minus_seepage runoff.
  testthat::expect_error(
    whep:::.wb_resolve_method(list(drainage = "residual")),
    class = "whep_wb_runoff_drainage"
  )
  testthat::expect_error(
    whep::build_water_balance(
      method = list(drainage = "residual", runoff = "total_minus_seepage"),
      example = TRUE
    ),
    class = "whep_wb_runoff_drainage"
  )

  # Invalid resolution / polity_validity arguments abort cleanly.
  testthat::expect_error(
    whep::build_water_balance(resolution = "basin", example = TRUE),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_water_balance(polity_validity = "ignore", example = TRUE),
    class = "rlang_error"
  )

  # Invalid soil-layer indices abort in .wb_layer_thickness_mm().
  bad_layers <- list(0L, 7L, -1L, 1.5, NA_real_, Inf, "1")
  purrr::walk(bad_layers, \(lay) {
    testthat::expect_error(
      whep:::.wb_layer_thickness_mm(tibble::tibble(layer = lay)),
      class = "whep_wb_invalid_layer"
    )
  })
})

testthat::test_that("zero precipitation and irrigation boundaries stay finite, non-negative, and closed", {
  # Case A: completely zero fluxes and constant soil moisture.
  zero_fx <- .inv_wb_fixture(years = 2000L, zero_water = TRUE, with_cft = FALSE)
  methods <- list(
    list(
      drainage = "seepage",
      runoff = "total_minus_seepage",
      blue_green = "irrig_share"
    ),
    list(
      drainage = "seepage",
      runoff = "surface_lateral",
      blue_green = "irrig_share"
    ),
    list(
      drainage = "residual",
      runoff = "surface_lateral",
      blue_green = "irrig_share"
    )
  )
  purrr::walk(methods, \(m) {
    purrr::walk(c("grid", "polity"), \(res) {
      out <- whep::build_water_balance(
        method = m,
        resolution = res,
        data = zero_fx$inputs
      )
      zero_cols <- c(
        "water_input_mm",
        "prec_mm",
        "irrig_mm",
        "aet_mm",
        "aet_blue_mm",
        "aet_green_mm",
        "blue_consump_mm",
        "green_consump_mm",
        "drainage_mm",
        "runoff_mm",
        "soil_water_change_mm"
      )
      purrr::walk(zero_cols, \(col) {
        testthat::expect_true(all(is.finite(out[[col]])))
        testthat::expect_equal(out[[col]], rep(0, nrow(out)), tolerance = 1e-12)
      })
    })
  })

  # Case B: zero precipitation and zero irrigation with soil-storage dry-down.
  dry_fx <- .inv_wb_fixture(years = 2000L, drydown = TRUE, with_cft = FALSE)
  dry_seep <- whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "grid",
    data = dry_fx$inputs
  )
  dry_resid <- whep::build_water_balance(
    method = list(
      drainage = "residual",
      runoff = "surface_lateral",
      blue_green = "irrig_share"
    ),
    resolution = "grid",
    data = dry_fx$inputs
  )
  testthat::expect_equal(dry_seep$water_input_mm, rep(0, nrow(dry_seep)))
  testthat::expect_true(all(dry_seep$aet_mm > 0))
  testthat::expect_true(all(dry_seep$soil_water_change_mm < 0))
  testthat::expect_equal(dry_seep$aet_blue_mm, rep(0, nrow(dry_seep)))
  testthat::expect_equal(
    dry_seep$aet_green_mm,
    dry_seep$aet_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    dry_seep$drainage_mm,
    dry_resid$drainage_mm,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    dry_seep$aet_mm +
      dry_seep$runoff_mm +
      dry_seep$drainage_mm +
      dry_seep$soil_water_change_mm,
    dry_seep$water_input_mm,
    tolerance = 1e-11
  )
})

testthat::test_that("blue/green partition respects rainfed, irrigated, and monotonicity bounds", {
  # Pure rainfed (irrig = 0): 100% green AET, 0% blue AET.
  rf_fx <- .inv_wb_fixture(years = 2000L, irrig_scale = 0, with_cft = FALSE)
  rf <- whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    data = rf_fx$inputs
  )
  testthat::expect_equal(rf$irrig_mm, rep(0, nrow(rf)))
  testthat::expect_equal(rf$water_input_mm, rf$prec_mm, tolerance = 1e-12)
  testthat::expect_equal(rf$aet_blue_mm, rep(0, nrow(rf)))
  testthat::expect_equal(rf$aet_green_mm, rf$aet_mm, tolerance = 1e-12)

  # Pure irrigated (prec = 0): 100% blue AET, 0% green AET.
  ir_fx <- .inv_wb_fixture(years = 2000L, prec_scale = 0, with_cft = FALSE)
  ir <- whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    data = ir_fx$inputs
  )
  testthat::expect_equal(ir$prec_mm, rep(0, nrow(ir)))
  testthat::expect_equal(ir$water_input_mm, ir$irrig_mm, tolerance = 1e-12)
  testthat::expect_equal(ir$aet_blue_mm, ir$aet_mm, tolerance = 1e-12)
  testthat::expect_equal(ir$aet_green_mm, rep(0, nrow(ir)), tolerance = 1e-12)

  # Direct pure helper tests: monotonicity in irrigation & zero-total safety.
  irrig_vals <- c(0, 50, 200, 600)
  terms_ig <- tibble::tibble(
    prec = rep(400, length(irrig_vals)),
    irrig = irrig_vals,
    water_input_mm = 400 + irrig_vals,
    aet_mm = rep(300, length(irrig_vals))
  )
  bg_ig <- whep:::.wb_blue_green_irrig_share(
    terms_ig,
    list(blue_green = "irrig_share")
  )
  testthat::expect_equal(
    bg_ig$aet_blue_mm + bg_ig$aet_green_mm,
    bg_ig$aet_mm,
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    bg_ig$aet_blue_mm >= 0 & bg_ig$aet_blue_mm <= bg_ig$aet_mm
  ))
  testthat::expect_true(all(diff(bg_ig$aet_blue_mm) > 0))
  testthat::expect_true(all(diff(bg_ig$aet_green_mm) < 0))

  # Zero consumptive total in .wb_blue_green_cft() yields 0 blue share, not NaN.
  terms_cft <- tibble::tibble(
    aet_mm = c(0, 250, 400),
    consump_blue_mm = c(0, 0, 120),
    consump_green_mm = c(0, 0, 280),
    consump_blue_all_mm = c(0, 0, 120),
    consump_green_all_mm = c(0, 0, 280)
  )
  bg_cft <- whep:::.wb_blue_green_cft(terms_cft)
  testthat::expect_true(all(is.finite(bg_cft$aet_blue_mm)))
  testthat::expect_true(all(is.finite(bg_cft$aet_green_mm)))
  testthat::expect_equal(
    bg_cft$aet_blue_mm + bg_cft$aet_green_mm,
    bg_cft$aet_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(bg_cft$aet_blue_mm[1L:2L], c(0, 0))
  testthat::expect_equal(bg_cft$aet_green_mm[1L:2L], c(0, 250))
})

testthat::test_that("water budget conserves across all six valid methods, both resolutions, and area scaling", {
  fx <- .inv_wb_fixture(years = 2000L:2002L, with_cft = TRUE)
  fx_scaled <- .inv_wb_fixture(
    years = 2000L:2002L,
    area_scale = 17.5,
    with_cft = TRUE
  )

  method_grid <- list(
    list(
      drainage = "seepage",
      runoff = "total_minus_seepage",
      blue_green = "irrig_share"
    ),
    list(
      drainage = "seepage",
      runoff = "surface_lateral",
      blue_green = "irrig_share"
    ),
    list(
      drainage = "residual",
      runoff = "surface_lateral",
      blue_green = "irrig_share"
    ),
    list(
      drainage = "seepage",
      runoff = "total_minus_seepage",
      blue_green = "cft_native"
    ),
    list(
      drainage = "seepage",
      runoff = "surface_lateral",
      blue_green = "cft_native"
    ),
    list(
      drainage = "residual",
      runoff = "surface_lateral",
      blue_green = "cft_native"
    )
  )

  nonneg_cols <- c(
    "water_input_mm",
    "prec_mm",
    "irrig_mm",
    "aet_mm",
    "aet_blue_mm",
    "aet_green_mm",
    "blue_consump_mm",
    "green_consump_mm",
    "drainage_mm",
    "runoff_mm"
  )

  grid_runs <- purrr::map(method_grid, \(m) {
    whep::build_water_balance(method = m, resolution = "grid", data = fx$inputs)
  })
  polity_runs <- purrr::map(method_grid, \(m) {
    whep::build_water_balance(
      method = m,
      resolution = "polity",
      data = fx$inputs
    )
  })

  purrr::walk2(grid_runs, polity_runs, \(g, p) {
    purrr::walk(list(g, p), \(tbl) {
      # Additive input & AET splits.
      testthat::expect_equal(
        tbl$prec_mm + tbl$irrig_mm,
        tbl$water_input_mm,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        tbl$aet_blue_mm + tbl$aet_green_mm,
        tbl$aet_mm,
        tolerance = 1e-10
      )
      # 4-term physical water-budget closure.
      rhs <- tbl$aet_mm +
        tbl$runoff_mm +
        tbl$drainage_mm +
        tbl$soil_water_change_mm
      testthat::expect_equal(rhs, tbl$water_input_mm, tolerance = 1e-10)
      # Non-negativity of physical fluxes.
      purrr::walk(nonneg_cols, \(col) {
        testthat::expect_true(all(is.finite(tbl[[col]]) & tbl[[col]] >= -1e-12))
      })
    })

    # Polity weighted means must sit inside the [min, max] hull of grid cells.
    bounds <- g |>
      dplyr::summarise(
        min_in = min(water_input_mm),
        max_in = max(water_input_mm),
        min_aet = min(aet_mm),
        max_aet = max(aet_mm),
        min_dr = min(drainage_mm),
        max_dr = max(drainage_mm),
        .by = c(year, area_code)
      ) |>
      dplyr::inner_join(p, by = c("year", "area_code"))
    testthat::expect_true(all(bounds$water_input_mm >= bounds$min_in - 1e-10))
    testthat::expect_true(all(bounds$water_input_mm <= bounds$max_in + 1e-10))
    testthat::expect_true(all(bounds$aet_mm >= bounds$min_aet - 1e-10))
    testthat::expect_true(all(bounds$aet_mm <= bounds$max_aet + 1e-10))
    testthat::expect_true(all(bounds$drainage_mm >= bounds$min_dr - 1e-10))
    testthat::expect_true(all(bounds$drainage_mm <= bounds$max_dr + 1e-10))
  })

  # Under steady groundwater (runoff = surf + lat + seepage), all three
  # runoff/drainage methods recover identical runoff_mm and drainage_mm.
  testthat::expect_equal(
    grid_runs[[1L]]$runoff_mm,
    grid_runs[[2L]]$runoff_mm,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    grid_runs[[1L]]$drainage_mm,
    grid_runs[[3L]]$drainage_mm,
    tolerance = 1e-11
  )

  # Uniformly scaling cell areas leaves polity-level depths strictly unchanged.
  p_ref <- polity_runs[[4L]]
  p_scl <- whep::build_water_balance(
    method = method_grid[[4L]],
    resolution = "polity",
    data = fx_scaled$inputs
  )
  purrr::walk(c(nonneg_cols, "soil_water_change_mm"), \(col) {
    testthat::expect_equal(p_scl[[col]], p_ref[[col]], tolerance = 1e-11)
  })
})

testthat::test_that("soil-water storage change obeys exact depth integral and multi-year telescoping", {
  thickness <- c(200, 300, 500, 1000, 1000, 10000)
  porosity <- whep:::.wb_soil_porosity_factor()
  years <- 2000L:2004L

  # Constant saturation -> exact zero storage change.
  const_swc <- tidyr::expand_grid(
    lon = 9.25,
    lat = 47.75,
    year = years,
    month = c(1L, 12L),
    layer = 1L:6L
  ) |>
    dplyr::mutate(value = 0.35)
  const_chg <- whep:::.wb_swc_change(const_swc)
  testthat::expect_equal(const_chg$soil_water_change_mm, rep(0, length(years)))

  # Varying multi-year saturation: sum of annual changes must telescope exactly
  # to final December storage minus initial January storage.
  sat_seq <- seq(0.45, 0.25, length.out = length(years) * 2L)
  vary_swc <- tidyr::expand_grid(
    lon = 9.25,
    lat = 47.75,
    year = years,
    month = c(1L, 12L),
    layer = 1L:6L
  ) |>
    dplyr::mutate(
      step_idx = (year - min(years)) * 2L + ifelse(month == 1L, 1L, 2L),
      value = sat_seq[step_idx] - 0.01 * (layer - 1L)
    ) |>
    dplyr::select("lon", "lat", "year", "month", "layer", "value")

  col_state <- whep:::.wb_swc_column_state(vary_swc, bounds_complete = TRUE)
  chg <- whep:::.wb_swc_change(vary_swc)

  # Verify year-1 storage against sum(swc * thickness * porosity).
  y0_jan <- dplyr::filter(vary_swc, year == 2000L, month == 1L)
  y0_dec <- dplyr::filter(vary_swc, year == 2000L, month == 12L)
  exp_jan <- sum(y0_jan$value * thickness[y0_jan$layer] * porosity)
  exp_dec <- sum(y0_dec$value * thickness[y0_dec$layer] * porosity)
  testthat::expect_equal(
    col_state$storage_jan_mm[[1L]],
    exp_jan,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    col_state$storage_dec_mm[[1L]],
    exp_dec,
    tolerance = 1e-11
  )

  # Multi-year telescoping conservation law.
  telescoped <- utils::tail(col_state$storage_dec_mm, 1L) -
    col_state$storage_jan_mm[[1L]]
  testthat::expect_equal(
    sum(chg$soil_water_change_mm),
    telescoped,
    tolerance = 1e-10
  )
  # Monotonic drying -> every annual storage change is strictly negative.
  testthat::expect_true(all(chg$soil_water_change_mm < 0))

  # Monotonicity in December saturation: raising Dec saturation raises delta_S.
  wetter <- dplyr::mutate(
    vary_swc,
    value = ifelse(year == 2000L & month == 12L, value + 0.05, value)
  )
  chg_wet <- whep:::.wb_swc_change(wetter)
  testthat::expect_gt(
    chg_wet$soil_water_change_mm[[1L]],
    chg$soil_water_change_mm[[1L]]
  )
})

testthat::test_that("pure water helpers satisfy convexity, scale invariance, and calendar identities", {
  # .wb_weighted_mean(): convexity, constants, and weight-scale invariance.
  vals <- c(100, 250, 500, 900)
  wts <- c(1.5, 4.0, 0.5, 2.0)
  wm <- whep:::.wb_weighted_mean(vals, wts)
  testthat::expect_gte(wm, min(vals))
  testthat::expect_lte(wm, max(vals))
  testthat::expect_equal(whep:::.wb_weighted_mean(rep(42, 4L), wts), 42)
  testthat::expect_equal(
    whep:::.wb_weighted_mean(vals, 13.7 * wts),
    wm,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    whep:::.wb_weighted_mean(vals, c(0, -1, NA, 0)),
    NA_real_
  )
  testthat::expect_identical(
    whep:::.wb_weighted_mean(rep(NA_real_, 4L), wts),
    NA_real_
  )

  # .days_in_month(): exact Gregorian leap-year rules.
  testthat::expect_equal(sum(whep:::.days_in_month(1900L, 1L:12L)), 365)
  testthat::expect_equal(sum(whep:::.days_in_month(2000L, 1L:12L)), 366)
  testthat::expect_equal(sum(whep:::.days_in_month(2001L, 1L:12L)), 365)
  testthat::expect_equal(sum(whep:::.days_in_month(2020L, 1L:12L)), 366)
  testthat::expect_equal(sum(whep:::.days_in_month(2100L, 1L:12L)), 365)

  # Offline get_soc_climate_drivers(): surplus, annual balance, theta bounds.
  months <- 1L:12L
  base_grid <- tibble::tibble(
    lon = 9.25,
    lat = 47.75,
    year = 2000L,
    month = months
  )
  porosity_val <- 0.45
  swc_vals <- seq(0.20, 0.75, length.out = 12L)
  drv_data <- list(
    temp = dplyr::mutate(base_grid, value = 10 + 8 * sin(months * pi / 6)),
    pet = dplyr::mutate(base_grid, value = 2.5),
    prec = dplyr::mutate(base_grid, value = 60),
    irrig = dplyr::mutate(base_grid, value = 15),
    swc = dplyr::mutate(base_grid, layer = 1L, value = swc_vals),
    clay = tibble::tibble(lon = 9.25, lat = 47.75, clay_pct = 24),
    cell_polity = tibble::tibble(lon = 9.25, lat = 47.75, area_code = 11L),
    soil_hydraulic = tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      t_field = 0.32,
      t_wilt = 0.12,
      porosity = porosity_val
    )
  )
  drv <- whep::get_soc_climate_drivers(data = drv_data)
  days_2000 <- whep:::.days_in_month(2000L, drv$month)
  testthat::expect_equal(drv$pet_mm, 2.5 * days_2000, tolerance = 1e-12)
  testthat::expect_equal(
    drv$water_minus_pet_mm,
    (drv$precip_mm + 15) - drv$pet_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    drv$water_balance_mm,
    rep(sum(drv$water_minus_pet_mm), 12L),
    tolerance = 1e-11
  )
  testthat::expect_equal(
    drv$theta,
    drv$swc_topsoil * drv$porosity,
    tolerance = 1e-12
  )
  testthat::expect_true(all(drv$theta >= 0 & drv$theta <= porosity_val))

  # Zero water and zero PET boundary in get_soc_climate_drivers().
  zero_drv_data <- drv_data
  zero_drv_data$pet$value <- 0
  zero_drv_data$prec$value <- 0
  zero_drv_data$irrig$value <- 0
  zero_drv <- whep::get_soc_climate_drivers(data = zero_drv_data)
  testthat::expect_equal(zero_drv$pet_mm, rep(0, 12L))
  testthat::expect_equal(zero_drv$water_minus_pet_mm, rep(0, 12L))
  testthat::expect_equal(zero_drv$water_balance_mm, rep(0, 12L))
})

testthat::test_that("pointblank column invariants hold on SOC and water balance outputs", {
  testthat::skip_if_not_installed("pointblank")

  soc_out <- whep::calculate_soc_dynamics(
    model = "rothc",
    data = list(
      initial_soc_mgc_ha = 55,
      c_input_mgc_ha_yr = 2.5,
      years = 30L,
      clay_pct = 20,
      climate_modifier = 1
    )
  )
  soc_out |>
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
      "soc_total"
    )) |>
    pointblank::expect_col_vals_gte(
      c("stock_mgc_ha", "soc_total"),
      value = 0
    ) |>
    pointblank::expect_col_vals_in_set("method_soc", set = "rothc")

  fx <- .inv_wb_fixture(years = 2000L:2001L, with_cft = TRUE)
  wb_out <- whep::build_water_balance(
    method = list(blue_green = "cft_native"),
    resolution = "grid",
    data = fx$inputs
  )
  wb_out |>
    pointblank::expect_col_exists(c(
      "water_input_mm",
      "prec_mm",
      "irrig_mm",
      "aet_mm",
      "aet_blue_mm",
      "aet_green_mm",
      "drainage_mm",
      "runoff_mm",
      "soil_water_change_mm"
    )) |>
    pointblank::expect_col_vals_not_null(c(
      "water_input_mm",
      "aet_mm",
      "drainage_mm",
      "runoff_mm",
      "soil_water_change_mm"
    )) |>
    pointblank::expect_col_vals_gte(
      c(
        "water_input_mm",
        "prec_mm",
        "irrig_mm",
        "aet_mm",
        "drainage_mm",
        "runoff_mm"
      ),
      value = 0
    )
})
