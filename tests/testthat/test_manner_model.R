testthat::test_that("calculate_manner_nh3 matches a hand-computed synthetic ef", {
  # Fertiliser Urea with a soil pH of 6 falls in the "pH<7" class (also the
  # non-calcareous soil type for the rate table, since non-calcareous maps
  # to the same "pH<7" class, as in the source implementation). Hand-derived
  # factors for this scenario:
  # - the soil-pH factor for Urea at "pH<7" is 1.00
  # - the fertiliser NH3 ceiling for Urea is 0.45
  # - the land-use factor is the fixed synthetic-path constant, 0.70
  # - an application rate of 50 kilograms N per hectare falls in the
  #   "30-60" rate bin (above 30, not above 60), whose Urea/non-calcareous
  #   factor is 0.45285
  # - zero rainfall and no irrigation give zero rain-days, hence the "dry"
  #   wetness class and the "norain" rain level, together the
  #   "noraindry" rainfall class, whose Urea/"pH<7" factor is 0.7
  # - a period temperature equal to the 8.4 degree Celsius reference used
  #   by the Urea/AN temperature response puts the exponential term at its
  #   baseline, so the temperature factor reduces to one third
  # Multiplying every factor above together gives the expected ef.
  expected_ef <- 1.00 * 0.45285 * 0.45 * 0.70 * 0.7 * (1 / 3)
  testthat::expect_equal(expected_ef, 0.033284475, tolerance = 1e-9)

  out <- whep::calculate_manner_nh3(
    n_applied_t = 10,
    fertiliser = "Urea",
    drivers = list(
      soil_ph = 6,
      rate_kg_ha = 50,
      rainfall_mm = 0,
      irrigated = FALSE,
      temp_c = 8.4,
      temp_c_annual_mean = 8.4
    )
  )

  testthat::expect_equal(out$ef, expected_ef, tolerance = 1e-6)
  testthat::expect_equal(out$nh3_n_t, 10 * expected_ef, tolerance = 1e-6)
  testthat::expect_equal(out$method_manner, "manner_synthetic_Urea")
})

testthat::test_that("synthetic ef never exceeds max_nh3 at warm temperatures", {
  testthat::skip_if_not_installed("pointblank")
  # whep#1333: the synthetic temperature factor was an unbounded exponential,
  # so warm application months returned ef above 1 (more NH3-N than N
  # applied). Sweep temp_c over 0-45 deg C against every pH, rate and rain
  # class, with cold and warm annual means for the anomaly form.
  grid <- tidyr::expand_grid(
    fertiliser = c("Urea", "AN", "CAN", "AS"),
    soil_ph = c(6, 7.8),
    rate_kg_ha = c(20, 50, 100, 250),
    rainfall_mm = c(0, 40, 200),
    temp_c = seq(0, 45, by = 5),
    temp_c_annual_mean = c(0, 10, 25)
  )
  ef <- purrr::pmap_dbl(grid, .manner_grid_ef)
  max_nh3 <- whep::manner_params |>
    dplyr::filter(.data$category == "max_nh3") |>
    dplyr::select(fertiliser = "key", max_nh3 = "factor")
  out <- grid |>
    dplyr::mutate(ef = .env$ef) |>
    dplyr::left_join(max_nh3, by = "fertiliser")

  pointblank::expect_col_vals_not_null(out, "ef")
  pointblank::expect_col_vals_lte(out, "ef", pointblank::vars(max_nh3))
})

testthat::test_that("synthetic temperature factor is capped at 1", {
  drivers <- list(soil_ph = 6, rate_kg_ha = 250, rainfall_mm = 0)
  # Absolute form at 30 deg C: exp(0.1386 * (30 - 8.4)) / 3 = 6.4 raw.
  testthat::expect_equal(
    whep:::.manner_synth_temp_factor("Urea", "pH<7", c(drivers, temp_c = 30)),
    1
  )
  # Anomaly form at a 20 deg C anomaly: exp(0.2197225 * 20) / 3 = 27 raw.
  testthat::expect_equal(
    whep:::.manner_synth_temp_factor(
      "CAN",
      "pH<7",
      c(drivers, temp_c = 30, temp_c_annual_mean = 10)
    ),
    1
  )
})

testthat::test_that("synthetic temperature factor is unchanged below the cap", {
  # Inside the UK-calibrated range the cap must not move anything.
  testthat::expect_equal(
    whep:::.manner_synth_temp_factor("Urea", "pH<7", list(temp_c = 15)),
    exp(0.1386 * (15 - 8.4)) / 3
  )
  testthat::expect_equal(
    whep:::.manner_synth_temp_factor(
      "AS",
      "pH<7",
      list(temp_c = 12, temp_c_annual_mean = 8)
    ),
    exp(0.2197225 * 4) / 3
  )
})

testthat::test_that("synthetic temperature form follows Misselbrook 2004 by default", {
  # whep#1370: Misselbrook et al. (2004, p. 367) put AN on the anomaly form
  # (eq. 3) and AS on calcareous soil on the absolute urea form (eq. 4). A 12 deg C month in a 12 deg C year has
  # zero anomaly, so eq. 3 gives exactly one third; eq. 4 gives the
  # absolute urea factor at 12 deg C.
  drivers <- list(temp_c = 12, temp_c_annual_mean = 12)
  absolute <- exp(0.1386 * (12 - 8.4)) / 3
  forms <- tibble::tribble(
    ~fertiliser, ~ph_class,  ~expected,
    "Urea",      "pH<7",     absolute,
    "Urea",      "other pH", absolute,
    "AN",        "pH<7",     1 / 3,
    "AN",        "other pH", 1 / 3,
    "CAN",       "pH<7",     1 / 3,
    "CAN",       "other pH", 1 / 3,
    "AS",        "pH<7",     1 / 3,
    "AS",        "other pH", absolute
  )
  got <- purrr::map2_dbl(
    forms$fertiliser,
    forms$ph_class,
    \(f, p) whep:::.manner_synth_temp_factor(f, p, drivers)
  )
  testthat::expect_equal(got, forms$expected)
})

testthat::test_that("source_port keeps the pre-#1370 temperature forms", {
  drivers <- list(temp_c = 12, temp_c_annual_mean = 12)
  absolute <- exp(0.1386 * (12 - 8.4)) / 3
  got <- purrr::map_dbl(
    c("Urea", "AN", "CAN", "AS"),
    \(f) {
      whep:::.manner_synth_temp_factor(
        f,
        "other pH",
        drivers,
        temp_method = "source_port"
      )
    }
  )
  testthat::expect_equal(got, c(absolute, absolute, 1 / 3, 1 / 3))
})

testthat::test_that("AN ef responds to the annual mean temperature", {
  # Before whep#1370 AN ignored temp_c_annual_mean entirely.
  an_ef <- function(annual, method) {
    whep::calculate_manner_nh3(
      n_applied_t = 1,
      fertiliser = "AN",
      drivers = list(
        soil_ph = 6,
        rate_kg_ha = 100,
        rainfall_mm = 0,
        irrigated = FALSE,
        temp_c = 12,
        temp_c_annual_mean = annual
      ),
      temp_method = method
    )
  }
  warm_year <- an_ef(12, "misselbrook_2004")
  cold_year <- an_ef(8, "misselbrook_2004")
  testthat::expect_lt(warm_year$ef, cold_year$ef)
  testthat::expect_equal(warm_year$method_manner_temp, "misselbrook_2004")
  testthat::expect_equal(
    an_ef(12, "source_port")$ef,
    an_ef(8, "source_port")$ef
  )
  testthat::expect_equal(
    an_ef(8, "source_port")$method_manner_temp,
    "source_port"
  )
})

testthat::test_that("calculate_manner_nh3 rejects an unknown temp_method", {
  testthat::expect_error(
    whep::calculate_manner_nh3(
      n_applied_t = 1,
      fertiliser = "AN",
      drivers = list(),
      temp_method = "inventory_2015"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("calculate_manner_nh3 dispatches every fertiliser/manure to the right path", {
  testthat::skip_if_not_installed("pointblank")
  synthetic_drivers <- list(
    soil_ph = 7.5,
    rate_kg_ha = 100,
    rainfall_mm = 40,
    irrigated = FALSE,
    temp_c = 15,
    temp_c_annual_mean = 15
  )
  organic_drivers <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf,
    species = "Cattle"
  )

  synth_out <- purrr::map(
    c("Urea", "AN", "CAN", "AS"),
    \(f) {
      whep::calculate_manner_nh3(
        n_applied_t = 1,
        fertiliser = f,
        drivers = synthetic_drivers
      )
    }
  ) |>
    purrr::list_rbind()

  pointblank::expect_col_exists(
    synth_out,
    c("n_applied_t", "ef", "nh3_n_t", "method_manner")
  )
  testthat::expect_equal(
    synth_out$method_manner,
    c(
      "manner_synthetic_Urea",
      "manner_synthetic_AN",
      "manner_synthetic_CAN",
      "manner_synthetic_AS"
    )
  )

  organic_out <- purrr::map(
    c("cattle_slurry", "pig_slurry", "FYM", "poultry_manure"),
    \(f) {
      whep::calculate_manner_nh3(
        n_applied_t = 1,
        fertiliser = f,
        drivers = organic_drivers
      )
    }
  ) |>
    purrr::list_rbind()

  pointblank::expect_col_exists(
    organic_out,
    c("n_applied_t", "ef", "nh3_n_t", "method_manner")
  )
  testthat::expect_equal(
    organic_out$method_manner,
    c(
      "manner_organic_cattle_slurry",
      "manner_organic_pig_slurry",
      "manner_organic_FYM",
      "manner_organic_poultry_manure"
    )
  )
})

testthat::test_that("calculate_manner_nh3 clamps the AE climate factor to [0.6, 1.5]", {
  # precip_mm_period = 0 (falls into the "default" <= 15 branch) and
  # temp_c = 0: climate_factor_AE = 0.0431*0 + 1.5936 = 1.5936, which must
  # be clamped down to 1.5.
  out <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "cattle_slurry",
    drivers = list(
      rainfall_mm = 0,
      irrigated = FALSE,
      windspeed_ms = 3,
      technique = "Broadcast",
      system = "Arable",
      temp_c = 0,
      incorporation_delay_h = Inf,
      species = "Cattle"
    )
  )
  # AG = AE(clamped 1.5) * manure_coef(0.324) * dm_factor(1.0)
  # rain_wet_factor(noraindry) = 1.0, technique(Broadcast) = 1.0,
  # windspeed(nowind, 3 <= 4) = 1.0, system_factor(Arable) = 0.85,
  # incorporation_factor(No incorporation) = 1.0
  expected_ef <- 1.0 * (1.5 * 0.324 * 1.0) * 1.0 * 1.0 * 0.85 * 1.0
  testthat::expect_equal(out$ef, expected_ef, tolerance = 1e-6)
})

testthat::test_that("calculate_manner_nh3 rejects an unknown land system", {
  drivers <- list(
    rainfall_mm = 0,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arabale",
    temp_c = 15,
    incorporation_delay_h = Inf,
    species = "Cattle"
  )

  testthat::expect_error(
    whep::calculate_manner_nh3(
      n_applied_t = 1,
      fertiliser = "cattle_slurry",
      drivers = drivers
    ),
    "system"
  )
})

testthat::test_that("incorporation delay beyond the largest bin clamps, not zero rows", {
  drivers <- list(
    rainfall_mm = 0,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    species = "Cattle"
  )
  beyond_ceiling <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "cattle_slurry",
    drivers = c(drivers, list(incorporation_delay_h = 20000))
  )
  at_ceiling <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "cattle_slurry",
    drivers = c(drivers, list(incorporation_delay_h = 10000))
  )
  testthat::expect_equal(nrow(beyond_ceiling), 1L)
  testthat::expect_equal(beyond_ceiling$ef, at_ceiling$ef, tolerance = 1e-6)
})

testthat::test_that("calculate_manner_nh3 applies the FYM 0.4 correction", {
  drivers <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf,
    species = "Cattle"
  )
  fym_out <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "FYM",
    drivers = drivers
  )
  cattle_out <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "cattle_slurry",
    drivers = drivers
  )
  # FYM and cattle_slurry share the same dm_factor (both use the "x6"
  # multiplier, ((8.3*6)+50.2)/100), so it cancels in the ratio: the only
  # differences between the two ef's are the manure_coef
  # (0.683 vs 0.324) and the FYM-only 0.4 correction applied on top.
  expected_ratio <- (0.683 / 0.324) * 0.4
  testthat::expect_equal(
    fym_out$ef,
    cattle_out$ef * expected_ratio,
    tolerance = 1e-6
  )
})

testthat::test_that("calculate_manner_nh3 urban maps to the FYM class and fixes inorganic_n_fraction at 0.5 without species", {
  drivers <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf
  )
  out <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "urban",
    drivers = drivers
  )
  fym_out <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "FYM",
    drivers = c(drivers, list(species = "Cattle"))
  )
  cattle_out <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "cattle_slurry",
    drivers = c(drivers, list(species = "Cattle"))
  )
  # The source coefficient table maps Urban to the FYM MANNER class, so urban
  # shares FYM's AG (manure_coef 0.683), the 0.4 Org_ef correction and the FYM
  # incorporation factors: its ef must match the FYM path and must NOT match
  # cattle_slurry's. It keeps its own fixed inorganic_n_fraction = 0.5 override
  # (independent of species), so nh3_n_t = ef * n_applied_t * 0.5 and no species
  # driver is required.
  testthat::expect_equal(out$method_manner, "manner_organic_urban")
  testthat::expect_equal(out$ef, fym_out$ef, tolerance = 1e-9)
  testthat::expect_false(isTRUE(all.equal(out$ef, cattle_out$ef)))
  testthat::expect_equal(out$nh3_n_t, out$ef * 1 * 0.5, tolerance = 1e-9)
})

testthat::test_that("calculate_manner_nh3 FYM inorganic_n_fraction tracks the actual species driver", {
  drivers <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf
  )
  # The source implementation maps every species' solid stream to the FYM MANNER
  # class but looks the ammoniacal fraction up per real species, so nh3_n_t must
  # scale by each species' Solid-stream inorganic_n_fraction (whereas ef,
  # computed before that scaling, stays constant across species). A regression
  # to the old hardcoded Cattle-Solid (0.225) would make every species
  # identical.
  expected_solid_fraction <- c(
    Cattle = 0.225,
    Sheep = 0.2,
    Goats = 0.2,
    Horses = 0.15,
    Donkeys_mules = 0.15,
    Rabbits = 0.15,
    Poultry = 0.325,
    Pigs = 0.275
  )
  outs <- purrr::map(
    names(expected_solid_fraction),
    \(sp) {
      whep::calculate_manner_nh3(
        n_applied_t = 1,
        fertiliser = "FYM",
        drivers = c(drivers, list(species = sp))
      )
    }
  )
  ef_values <- purrr::map_dbl(outs, "ef")
  nh3_values <- purrr::map_dbl(outs, "nh3_n_t")
  testthat::expect_equal(
    diff(range(ef_values)),
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    nh3_values,
    ef_values * unname(expected_solid_fraction),
    tolerance = 1e-9
  )
  # A property that MUST hold once species matters: the two extreme fractions
  # give measurably different loss (guards against silent species drop).
  testthat::expect_gt(
    nh3_values[[which(names(expected_solid_fraction) == "Poultry")]],
    nh3_values[[which(names(expected_solid_fraction) == "Horses")]]
  )
})

testthat::test_that("calculate_manner_nh3 FYM falls back to Cattle Solid when species is omitted", {
  drivers <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf
  )
  no_species <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "FYM",
    drivers = drivers
  )
  cattle <- whep::calculate_manner_nh3(
    n_applied_t = 1,
    fertiliser = "FYM",
    drivers = c(drivers, list(species = "Cattle"))
  )
  # A direct caller may omit species; the FYM default species is Cattle, so
  # nh3_n_t must equal the explicit Cattle call (Solid fraction 0.225).
  testthat::expect_equal(no_species$nh3_n_t, cattle$nh3_n_t, tolerance = 1e-9)
  testthat::expect_equal(
    no_species$nh3_n_t,
    no_species$ef * 0.225,
    tolerance = 1e-9
  )
})

testthat::test_that("calculate_manner_nh3 example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::calculate_manner_nh3(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c("n_applied_t", "ef", "nh3_n_t", "method_manner")
  )
  pointblank::expect_col_vals_gte(out, "ef", 0)
})

testthat::test_that("calculate_manner_nh3 aborts on an invalid fertiliser", {
  testthat::expect_error(
    whep::calculate_manner_nh3(
      n_applied_t = 1,
      fertiliser = "not_a_real_fertiliser",
      drivers = list()
    )
  )
})

# ---- calculate_manner_nh3_default -----------------------------------------

testthat::test_that("calculate_manner_nh3_default blends strictly within the 4 blend bins' bounds", {
  drivers <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    system = "Arable",
    temp_c = 15,
    species = "Cattle"
  )
  bin_efs <- purrr::map_dbl(
    list(NA, 2, 24, 48),
    \(delay_h) {
      whep::calculate_manner_nh3(
        n_applied_t = 10,
        fertiliser = "cattle_slurry",
        drivers = c(
          drivers,
          list(technique = "Broadcast", incorporation_delay_h = delay_h)
        )
      )$ef
    }
  )
  default_out <- whep::calculate_manner_nh3_default(
    n_applied_t = 10,
    fertiliser = "cattle_slurry",
    drivers = drivers
  )

  testthat::expect_gt(default_out$ef, min(bin_efs))
  testthat::expect_lt(default_out$ef, max(bin_efs))
})

testthat::test_that("calculate_manner_nh3_default matches a hand-computed share-weighted blend", {
  drivers <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    system = "Arable",
    temp_c = 15,
    species = "Cattle"
  )
  no_incorporation <- whep::calculate_manner_nh3(
    n_applied_t = 10,
    fertiliser = "cattle_slurry",
    drivers = c(
      drivers,
      list(technique = "Broadcast", incorporation_delay_h = NA)
    )
  )
  within_2h <- whep::calculate_manner_nh3(
    n_applied_t = 10,
    fertiliser = "cattle_slurry",
    drivers = c(
      drivers,
      list(technique = "Broadcast", incorporation_delay_h = 2)
    )
  )
  within_24h <- whep::calculate_manner_nh3(
    n_applied_t = 10,
    fertiliser = "cattle_slurry",
    drivers = c(
      drivers,
      list(technique = "Broadcast", incorporation_delay_h = 24)
    )
  )
  within_48h <- whep::calculate_manner_nh3(
    n_applied_t = 10,
    fertiliser = "cattle_slurry",
    drivers = c(
      drivers,
      list(technique = "Broadcast", incorporation_delay_h = 48)
    )
  )
  expected_ef <- 0.25 *
    no_incorporation$ef +
    0.25 * within_2h$ef +
    0.25 * within_24h$ef +
    0.25 * within_48h$ef
  expected_nh3_n_t <- 0.25 *
    no_incorporation$nh3_n_t +
    0.25 * within_2h$nh3_n_t +
    0.25 * within_24h$nh3_n_t +
    0.25 * within_48h$nh3_n_t

  default_out <- whep::calculate_manner_nh3_default(
    n_applied_t = 10,
    fertiliser = "cattle_slurry",
    drivers = drivers
  )

  testthat::expect_equal(default_out$ef, expected_ef, tolerance = 1e-9)
  testthat::expect_equal(
    default_out$nh3_n_t,
    expected_nh3_n_t,
    tolerance = 1e-9
  )
  testthat::expect_equal(default_out$n_applied_t, 10)
})

testthat::test_that("calculate_manner_nh3_default stamps method_manner as manner_default_<fertiliser>", {
  drivers <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    system = "Arable",
    temp_c = 15,
    species = "Pigs"
  )
  out <- whep::calculate_manner_nh3_default(
    n_applied_t = 5,
    fertiliser = "pig_slurry",
    drivers = drivers
  )
  testthat::expect_equal(out$method_manner, "manner_default_pig_slurry")
})

testthat::test_that("calculate_manner_nh3_default does not require technique/incorporation_delay_h drivers", {
  drivers <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    system = "Arable",
    temp_c = 15,
    species = "Cattle"
  )
  testthat::expect_no_error(
    whep::calculate_manner_nh3_default(
      n_applied_t = 10,
      fertiliser = "cattle_slurry",
      drivers = drivers
    )
  )
})

testthat::test_that("calculate_manner_nh3_default aborts on a synthetic fertiliser", {
  drivers <- list(
    soil_ph = 6.5,
    rate_kg_ha = 100,
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    system = "Arable",
    temp_c = 15,
    temp_c_annual_mean = 12,
    species = "Cattle"
  )
  testthat::expect_error(
    whep::calculate_manner_nh3_default(
      n_applied_t = 10,
      fertiliser = "Urea",
      drivers = drivers
    ),
    regexp = "cattle_slurry"
  )
})

testthat::test_that("calculate_manner_nh3_default example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::calculate_manner_nh3_default(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c("n_applied_t", "ef", "nh3_n_t", "method_manner")
  )
  pointblank::expect_col_vals_gte(out, "ef", 0)
})

testthat::test_that("manner_default_technique_mix has the 4 expected rows summing to 1", {
  testthat::skip_if_not_installed("pointblank")
  mix <- whep::manner_default_technique_mix
  pointblank::expect_col_exists(
    mix,
    c("technique", "delay_bin", "incorporation_delay_h", "share")
  )
  testthat::expect_equal(nrow(mix), 4L)
  testthat::expect_true(all(mix$technique == "Broadcast"))
  testthat::expect_setequal(
    mix$delay_bin,
    c("No incorporation", "<2 h", "12-24 h", "1-2 days")
  )
  testthat::expect_equal(sum(mix$share), 1.0, tolerance = 1e-9)
  testthat::expect_true(all(mix$share == 0.25))
  testthat::expect_true(is.na(
    mix$incorporation_delay_h[mix$delay_bin == "No incorporation"]
  ))
  testthat::expect_equal(
    mix$incorporation_delay_h[mix$delay_bin == "<2 h"],
    2
  )
  testthat::expect_equal(
    mix$incorporation_delay_h[mix$delay_bin == "12-24 h"],
    24
  )
  testthat::expect_equal(
    mix$incorporation_delay_h[mix$delay_bin == "1-2 days"],
    48
  )
})

test_that("pH exactly 7 is non-calcareous (paper: calcareous is pH > 7)", {
  # Misselbrook et al. (2004, p. 366): calcareous means "pH > 7".
  expect_equal(whep:::.manner_ph_class(7), "pH<7")
  expect_equal(whep:::.manner_ph_class(7.01), "other pH")
  expect_equal(whep:::.manner_ph_class(6.5), "pH<7")
})

testthat::test_that("cached MANNER lookups match direct tables and reject NA fertiliser", {
  testthat::expect_error(
    whep::calculate_manner_nh3(
      n_applied_t = 10,
      fertiliser = NA_character_,
      drivers = list()
    )
  )
  testthat::expect_error(
    whep::calculate_manner_nh3_default(
      n_applied_t = 10,
      fertiliser = NA_character_,
      drivers = list()
    )
  )

  # Verify default blend matches explicit 4-row share-weighted sum across all organic keys.
  org_species <- c(
    cattle_slurry = "Cattle",
    pig_slurry = "Pigs",
    FYM = "Sheep",
    poultry_manure = "Poultry",
    urban = "Cattle"
  )
  mix <- whep::manner_default_technique_mix
  for (fk in names(org_species)) {
    drv <- list(
      rainfall_mm = 75,
      irrigated = FALSE,
      windspeed_ms = 6.5,
      system = "Grassland",
      temp_c = 18,
      species = org_species[[fk]]
    )
    got <- whep::calculate_manner_nh3_default(12.5, fk, drv)
    parts <- purrr::pmap(
      mix,
      function(technique, incorporation_delay_h, share, ...) {
        res <- whep::calculate_manner_nh3(
          12.5,
          fk,
          c(
            drv,
            list(
              technique = technique,
              incorporation_delay_h = incorporation_delay_h
            )
          )
        )
        list(ef = res$ef * share, nh3 = res$nh3_n_t * share)
      }
    )
    testthat::expect_equal(
      got$ef,
      sum(purrr::map_dbl(parts, "ef")),
      tolerance = 1e-15
    )
    testthat::expect_equal(
      got$nh3_n_t,
      sum(purrr::map_dbl(parts, "nh3")),
      tolerance = 1e-15
    )
    testthat::expect_null(attr(got, ".internal.selfref"))
  }
})

# Offline mathematical invariants, monotonicity, and edge cases ----------------

testthat::test_that("MANNER obeys linearity in n_applied_t, zero-N closure, bounds, and idempotency", {
  synth_drv <- list(
    soil_ph = 7.5,
    rate_kg_ha = 120,
    rainfall_mm = 30,
    irrigated = FALSE,
    temp_c = 18,
    temp_c_annual_mean = 12
  )
  org_drv <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 5,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = 24,
    species = "Cattle"
  )

  # Exact linearity, zero closure, [0, max_nh3] <= 1 bounds, and idempotency
  # across all synthetic fertilisers and both temp_method variants
  max_tbl <- whep::manner_params |>
    dplyr::filter(.data$category == "max_nh3")
  max_map <- stats::setNames(max_tbl$factor, max_tbl$key)

  for (tm in c("misselbrook_2004", "source_port")) {
    for (fk in c("Urea", "AN", "CAN", "AS")) {
      r0 <- whep::calculate_manner_nh3(0, fk, synth_drv, temp_method = tm)
      r1 <- whep::calculate_manner_nh3(10, fk, synth_drv, temp_method = tm)
      r1_b <- whep::calculate_manner_nh3(10, fk, synth_drv, temp_method = tm)
      rk <- whep::calculate_manner_nh3(35, fk, synth_drv, temp_method = tm)

      testthat::expect_identical(r1, r1_b)
      testthat::expect_equal(r0$nh3_n_t, 0)
      testthat::expect_equal(r0$ef, r1$ef)
      testthat::expect_equal(rk$ef, r1$ef)
      testthat::expect_equal(rk$nh3_n_t, 3.5 * r1$nh3_n_t, tolerance = 1e-12)
      testthat::expect_equal(r1$nh3_n_t, r1$ef * 10, tolerance = 1e-12)
      testthat::expect_gte(r1$ef, 0)
      testthat::expect_lte(r1$ef, max_map[[fk]])
      testthat::expect_lte(r1$ef, 1)
      testthat::expect_lte(r1$nh3_n_t, 10)
    }
  }

  # Exact linearity, zero closure, and idempotency across all organic fertilisers
  # (direct and default blend)
  org_types <- c(
    "cattle_slurry",
    "pig_slurry",
    "FYM",
    "poultry_manure",
    "urban"
  )
  def_drv <- org_drv[setdiff(
    names(org_drv),
    c("technique", "incorporation_delay_h")
  )]
  for (fk in org_types) {
    d_use <- if (fk == "pig_slurry") {
      utils::modifyList(org_drv, list(species = "Pigs"))
    } else if (fk == "poultry_manure") {
      utils::modifyList(org_drv, list(species = "Poultry"))
    } else {
      org_drv
    }
    dd_use <- d_use[setdiff(
      names(d_use),
      c("technique", "incorporation_delay_h")
    )]

    o0 <- whep::calculate_manner_nh3(0, fk, d_use)
    o1 <- whep::calculate_manner_nh3(10, fk, d_use)
    o1_b <- whep::calculate_manner_nh3(10, fk, d_use)
    ok <- whep::calculate_manner_nh3(25, fk, d_use)

    testthat::expect_identical(o1, o1_b)
    testthat::expect_equal(o0$nh3_n_t, 0)
    testthat::expect_equal(o0$ef, o1$ef)
    testthat::expect_equal(ok$ef, o1$ef)
    testthat::expect_equal(ok$nh3_n_t, 2.5 * o1$nh3_n_t, tolerance = 1e-12)
    testthat::expect_gte(o1$nh3_n_t, 0)
    testthat::expect_lte(o1$nh3_n_t, 10)

    b0 <- whep::calculate_manner_nh3_default(0, fk, dd_use)
    b1 <- whep::calculate_manner_nh3_default(10, fk, dd_use)
    b1_b <- whep::calculate_manner_nh3_default(10, fk, dd_use)
    bk <- whep::calculate_manner_nh3_default(25, fk, dd_use)

    testthat::expect_identical(b1, b1_b)
    testthat::expect_equal(b0$nh3_n_t, 0)
    testthat::expect_equal(b0$ef, b1$ef)
    testthat::expect_equal(bk$ef, b1$ef)
    testthat::expect_equal(bk$nh3_n_t, 2.5 * b1$nh3_n_t, tolerance = 1e-12)
    testthat::expect_gte(b1$nh3_n_t, 0)
    testthat::expect_lte(b1$nh3_n_t, 10)
  }

  # Full organic grid bound: nh3_n_t stays strictly within [0, n_applied_t] for
  # all 5 organic types, and ef stays within [0, 1] for cattle/pig/FYM/urban.
  org_grid <- tidyr::expand_grid(
    fertiliser = org_types,
    rainfall_mm = c(0, 60, 150),
    irrigated = c(FALSE, TRUE),
    windspeed_ms = c(0, 6, 10),
    technique = c("Broadcast", "deep injection", "Band spread-trailing hose"),
    system = c("Arable", "Grassland"),
    temp_c = c(-10, 15, 40),
    incorporation_delay_h = c(1, 24, Inf)
  )
  org_sweep <- purrr::pmap(
    org_grid,
    function(
      fertiliser,
      rainfall_mm,
      irrigated,
      windspeed_ms,
      technique,
      system,
      temp_c,
      incorporation_delay_h
    ) {
      whep::calculate_manner_nh3(
        n_applied_t = 1,
        fertiliser = fertiliser,
        drivers = list(
          rainfall_mm = rainfall_mm,
          irrigated = irrigated,
          windspeed_ms = windspeed_ms,
          technique = technique,
          system = system,
          temp_c = temp_c,
          incorporation_delay_h = incorporation_delay_h
        )
      )
    }
  ) |>
    purrr::list_rbind()

  testthat::expect_true(all(is.finite(org_sweep$ef) & org_sweep$ef > 0))
  testthat::expect_true(all(
    org_sweep$nh3_n_t >= 0 & org_sweep$nh3_n_t <= 1
  ))
  non_poultry <- org_grid$fertiliser != "poultry_manure"
  testthat::expect_true(all(org_sweep$ef[non_poultry] <= 1))
})

testthat::test_that("MANNER obeys biophysical monotonicity in temperature, wind, pH, rate, rain, delay, system, and technique", {
  # 1. Synthetic temperature monotonicity (non-decreasing from -10 to 45 C)
  temps <- seq(-10, 45, by = 5)
  for (fk in c("Urea", "AN", "CAN", "AS")) {
    for (ph in c(6, 7.8)) {
      efs <- vapply(
        temps,
        \(tc) {
          whep::calculate_manner_nh3(
            1,
            fk,
            list(
              soil_ph = ph,
              rate_kg_ha = 100,
              rainfall_mm = 0,
              irrigated = FALSE,
              temp_c = tc,
              temp_c_annual_mean = 10
            )
          )$ef
        },
        numeric(1L)
      )
      testthat::expect_true(all(diff(efs) >= -1e-12))
      testthat::expect_gt(efs[[length(efs)]], efs[[1L]])
    }
  }

  # 2. Synthetic soil pH monotonicity: calcareous (>7) >= non-calcareous (<=7)
  # for AS; neutral pH factor for Urea, AN, CAN at matched temp anomaly
  for (fk in c("Urea", "AN", "CAN", "AS")) {
    ef_lo <- whep::calculate_manner_nh3(
      1,
      fk,
      list(
        soil_ph = 6.5,
        rate_kg_ha = 250,
        rainfall_mm = 0,
        irrigated = FALSE,
        temp_c = 12,
        temp_c_annual_mean = 12
      )
    )$ef
    ef_hi <- whep::calculate_manner_nh3(
      1,
      fk,
      list(
        soil_ph = 7.8,
        rate_kg_ha = 250,
        rainfall_mm = 0,
        irrigated = FALSE,
        temp_c = 12,
        temp_c_annual_mean = 12
      )
    )$ef
    if (fk == "AS") {
      testthat::expect_gt(ef_hi, ef_lo)
    } else {
      testthat::expect_equal(ef_hi, ef_lo)
    }
  }

  # 3. Synthetic application-rate monotonicity across all 8 bins
  rates <- c(10, 45, 75, 105, 135, 165, 190, 250)
  urea_r <- vapply(
    rates,
    \(r) {
      whep::calculate_manner_nh3(
        1,
        "Urea",
        list(
          soil_ph = 6.5,
          rate_kg_ha = r,
          rainfall_mm = 0,
          irrigated = FALSE,
          temp_c = 10,
          temp_c_annual_mean = 10
        )
      )$ef
    },
    numeric(1L)
  )
  testthat::expect_true(all(diff(urea_r) > 0))

  as_calc_r <- vapply(
    rates,
    \(r) {
      whep::calculate_manner_nh3(
        1,
        "AS",
        list(
          soil_ph = 7.8,
          rate_kg_ha = r,
          rainfall_mm = 0,
          irrigated = FALSE,
          temp_c = 10,
          temp_c_annual_mean = 10
        )
      )$ef
    },
    numeric(1L)
  )
  testthat::expect_true(all(diff(as_calc_r) > 0))

  # 4. Organic windspeed monotonicity (exact 1.0 : 1.2 : 1.6 ratio)
  base_org <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf
  )
  for (fk in c(
    "cattle_slurry",
    "pig_slurry",
    "FYM",
    "poultry_manure",
    "urban"
  )) {
    w_efs <- vapply(
      c(2, 6, 10),
      \(ws) {
        whep::calculate_manner_nh3(
          1,
          fk,
          c(base_org, list(windspeed_ms = ws))
        )$ef
      },
      numeric(1L)
    )
    testthat::expect_equal(w_efs / w_efs[[1L]], c(1.0, 1.2, 1.6))
  }

  # 5. Organic temperature monotonicity (clamped [0.6, 1.5])
  # Cold + heavy rain hits lower clamp 0.6; warm + dry hits upper clamp 1.5
  testthat::expect_equal(
    whep:::.manner_climate_factor_ae(150, 0),
    0.6
  )
  testthat::expect_equal(
    whep:::.manner_climate_factor_ae(0, 30),
    1.5
  )
  org_t_efs <- vapply(
    seq(-10, 40, by = 5),
    \(tc) {
      whep::calculate_manner_nh3(
        1,
        "cattle_slurry",
        utils::modifyList(base_org, list(windspeed_ms = 3, temp_c = tc))
      )$ef
    },
    numeric(1L)
  )
  testthat::expect_true(all(diff(org_t_efs) >= -1e-12))

  # 6. Organic rainfall monotonicity (non-increasing) & irrigation reduction
  rain_efs <- vapply(
    c(0, 40, 80, 150),
    \(rn) {
      whep::calculate_manner_nh3(
        1,
        "cattle_slurry",
        utils::modifyList(base_org, list(windspeed_ms = 3, rainfall_mm = rn))
      )$ef
    },
    numeric(1L)
  )
  testthat::expect_true(all(diff(rain_efs) <= 1e-12))
  testthat::expect_lt(rain_efs[[4L]], rain_efs[[1L]])

  dry_unirr <- whep::calculate_manner_nh3(
    1,
    "cattle_slurry",
    utils::modifyList(
      base_org,
      list(windspeed_ms = 3, rainfall_mm = 0, irrigated = FALSE)
    )
  )$ef
  dry_irr <- whep::calculate_manner_nh3(
    1,
    "cattle_slurry",
    utils::modifyList(
      base_org,
      list(windspeed_ms = 3, rainfall_mm = 0, irrigated = TRUE)
    )
  )$ef
  testthat::expect_lt(dry_irr, dry_unirr)

  # 7. Organic incorporation-delay monotonicity & NA == Inf equivalence
  delays <- c(0.5, 2, 4, 6, 12, 24, 48, 72, 168, Inf)
  for (fk in c(
    "cattle_slurry",
    "pig_slurry",
    "FYM",
    "poultry_manure",
    "urban"
  )) {
    d_efs <- vapply(
      delays,
      \(dh) {
        whep::calculate_manner_nh3(
          1,
          fk,
          utils::modifyList(
            base_org,
            list(windspeed_ms = 3, incorporation_delay_h = dh)
          )
        )$ef
      },
      numeric(1L)
    )
    testthat::expect_true(all(diff(d_efs) >= -1e-12))
    testthat::expect_gt(d_efs[[length(d_efs)]], d_efs[[1L]])

    na_ef <- whep::calculate_manner_nh3(
      1,
      fk,
      utils::modifyList(
        base_org,
        list(windspeed_ms = 3, incorporation_delay_h = NA_real_)
      )
    )$ef
    testthat::expect_equal(na_ef, d_efs[[length(d_efs)]])
  }

  # 8. System ratio (Grassland / Arable = 1.15 / 0.85) and technique ordering
  ar_ef <- whep::calculate_manner_nh3(
    1,
    "cattle_slurry",
    c(base_org, list(windspeed_ms = 3))
  )$ef
  gr_ef <- whep::calculate_manner_nh3(
    1,
    "cattle_slurry",
    utils::modifyList(
      base_org,
      list(windspeed_ms = 3, system = "Grassland")
    )
  )$ef
  testthat::expect_equal(gr_ef / ar_ef, 1.15 / 0.85, tolerance = 1e-12)

  techs <- c(
    "deep injection",
    "shallow injection",
    "Band spread-trailing hose (long grass)",
    "Band spread-trailing hose",
    "Band spread-trailing hose (short grass)",
    "Broadcast"
  )
  t_efs <- vapply(
    techs,
    \(tk) {
      whep::calculate_manner_nh3(
        1,
        "cattle_slurry",
        utils::modifyList(base_org, list(windspeed_ms = 3, technique = tk))
      )$ef
    },
    numeric(1L)
  )
  testthat::expect_equal(
    unname(t_efs / t_efs[[length(t_efs)]]),
    c(0.1, 0.3, 0.4, 0.7, 0.7, 1.0)
  )
})

testthat::test_that("MANNER bin helpers, species fallbacks, vector/0-row n_applied_t, and validation aborts", {
  # Rate bin exact thresholds + scalar-vs-vector parity + NA/Inf handling
  r_vals <- c(
    -5,
    0,
    30,
    30.01,
    60,
    60.01,
    90,
    90.01,
    120,
    120.01,
    150,
    150.01,
    180,
    180.01,
    200,
    200.01,
    Inf,
    NA_real_
  )
  r_exp <- c(
    "0-30",
    "0-30",
    "0-30",
    "30-60",
    "30-60",
    "60-90",
    "60-90",
    "90-120",
    "90-120",
    "120-150",
    "120-150",
    "150-180",
    "150-180",
    "180-200",
    "180-200",
    ">200",
    ">200",
    "0-30"
  )
  r_sca <- vapply(r_vals, whep:::.manner_rate_bin, character(1L))
  r_vec <- whep:::.manner_rate_bin(r_vals)
  testthat::expect_identical(r_sca, r_exp)
  testthat::expect_identical(r_vec, r_exp)

  # Windspeed class exact thresholds + scalar-vs-vector parity + NA/Inf
  w_vals <- c(-1, 0, 4, 4.01, 8, 8.01, Inf, NA_real_)
  w_exp <- c(
    "nowind",
    "nowind",
    "nowind",
    "moderawind",
    "moderawind",
    "strongwind",
    "strongwind",
    "nowind"
  )
  w_sca <- vapply(w_vals, whep:::.manner_windspeed_class, character(1L))
  w_vec <- whep:::.manner_windspeed_class(w_vals)
  testthat::expect_identical(w_sca, w_exp)
  testthat::expect_identical(w_vec, w_exp)

  # Scalar rainfall class covers all 9 combinations + irrigated + NA
  testthat::expect_identical(
    whep:::.manner_rainfall_class(0, FALSE),
    "noraindry"
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(40, FALSE),
    "norainmoderate"
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(0, TRUE),
    "norainwet"
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(60, FALSE),
    "lightrainmoderate"
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(80, FALSE),
    "lightrainwet"
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(60, TRUE),
    "lightrainwet"
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(120, FALSE),
    "heavyrainwet"
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(120, TRUE),
    "heavyrainwet"
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(NA_real_, FALSE),
    "noraindry"
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(NA_real_, TRUE),
    "norainwet"
  )

  # AE climate factor scalar-vs-vector parity across precip bands & Inf/NA
  p_vec <- c(
    0,
    15,
    15.01,
    30,
    30.01,
    60,
    60.01,
    90,
    90.01,
    120,
    120.01,
    NA_real_
  )
  t_vec <- rep(15, length(p_vec))
  ae_sca <- purrr::map2_dbl(p_vec, t_vec, whep:::.manner_climate_factor_ae)
  ae_vec <- whep:::.manner_climate_factor_ae(p_vec, t_vec)
  testthat::expect_equal(ae_vec, ae_sca, tolerance = 1e-12)
  testthat::expect_true(all(ae_sca >= 0.6 & ae_sca <= 1.5))
  testthat::expect_true(is.na(whep:::.manner_climate_factor_ae(40, NA_real_)))
  testthat::expect_true(is.na(whep:::.manner_climate_factor_ae(40, NaN)))
  testthat::expect_equal(whep:::.manner_climate_factor_ae(40, Inf), 1.5)
  testthat::expect_equal(whep:::.manner_climate_factor_ae(40, -Inf), 0.6)

  # Synthetic temp factor edge values: NA, NaN, Inf, -Inf, and vector parity
  testthat::expect_true(is.na(
    whep:::.manner_synth_temp_factor("Urea", "pH<7", list(temp_c = NA_real_))
  ))
  testthat::expect_equal(
    whep:::.manner_synth_temp_factor("Urea", "pH<7", list(temp_c = Inf)),
    1
  )
  testthat::expect_equal(
    whep:::.manner_synth_temp_factor("Urea", "pH<7", list(temp_c = -Inf)),
    0
  )
  tf_vec <- whep:::.manner_synth_temp_factor(
    "Urea",
    "pH<7",
    list(temp_c = c(0, 8.4, 15, 35))
  )
  tf_sca <- vapply(
    c(0, 8.4, 15, 35),
    \(tc) whep:::.manner_synth_temp_factor("Urea", "pH<7", list(temp_c = tc)),
    numeric(1L)
  )
  testthat::expect_equal(tf_vec, tf_sca, tolerance = 1e-12)

  # Default species fallbacks for all organic manure types (NULL and NA)
  # and urban ignoring arbitrary/unknown species
  org_d <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf
  )
  def_sp <- c(
    cattle_slurry = "Cattle",
    pig_slurry = "Pigs",
    FYM = "Cattle",
    poultry_manure = "Poultry"
  )
  for (fk in names(def_sp)) {
    r_null <- whep::calculate_manner_nh3(10, fk, org_d)
    r_na <- whep::calculate_manner_nh3(
      10,
      fk,
      c(org_d, list(species = NA_character_))
    )
    r_exp_sp <- whep::calculate_manner_nh3(
      10,
      fk,
      c(org_d, list(species = def_sp[[fk]]))
    )
    testthat::expect_identical(r_null, r_exp_sp)
    testthat::expect_identical(r_na, r_exp_sp)
  }
  urb_no_sp <- whep::calculate_manner_nh3(10, "urban", org_d)
  urb_unk_sp <- whep::calculate_manner_nh3(
    10,
    "urban",
    c(org_d, list(species = "UnknownSpecies"))
  )
  testthat::expect_identical(urb_unk_sp, urb_no_sp)

  # 0-row, vector, and NA n_applied_t in calculate_manner_nh3()
  synth_d <- list(
    soil_ph = 6,
    rate_kg_ha = 50,
    rainfall_mm = 0,
    irrigated = FALSE,
    temp_c = 8.4,
    temp_c_annual_mean = 8.4
  )
  empty_s <- whep::calculate_manner_nh3(numeric(0), "Urea", synth_d)
  testthat::expect_identical(nrow(empty_s), 0L)
  testthat::expect_named(
    empty_s,
    c("n_applied_t", "ef", "nh3_n_t", "method_manner", "method_manner_temp")
  )
  empty_o <- whep::calculate_manner_nh3(numeric(0), "cattle_slurry", org_d)
  testthat::expect_identical(nrow(empty_o), 0L)
  testthat::expect_named(
    empty_o,
    c("n_applied_t", "ef", "nh3_n_t", "method_manner")
  )
  empty_d <- whep::calculate_manner_nh3_default(
    numeric(0),
    "cattle_slurry",
    org_d[setdiff(names(org_d), c("technique", "incorporation_delay_h"))]
  )
  testthat::expect_identical(nrow(empty_d), 0L)

  vec_s <- whep::calculate_manner_nh3(c(0, 10, NA_real_), "Urea", synth_d)
  testthat::expect_identical(nrow(vec_s), 3L)
  testthat::expect_equal(vec_s$nh3_n_t[1:2], c(0, 10 * vec_s$ef[[2L]]))
  testthat::expect_true(is.na(vec_s$nh3_n_t[[3L]]))
  testthat::expect_true(is.finite(vec_s$ef[[3L]]))

  # Validation aborts on invalid fertiliser & system values
  for (bad_f in list(
    NULL,
    123,
    character(0),
    c("Urea", "AN"),
    "",
    NA_character_
  )) {
    testthat::expect_error(whep::calculate_manner_nh3(10, bad_f, list()))
    testthat::expect_error(whep::calculate_manner_nh3_default(
      10,
      bad_f,
      list()
    ))
  }
  for (syn_f in c("Urea", "AN", "CAN", "AS")) {
    testthat::expect_error(whep::calculate_manner_nh3_default(
      10,
      syn_f,
      list()
    ))
  }
  for (bad_sys in list(
    NULL,
    NA_character_,
    "Forest",
    c("Arable", "Grassland")
  )) {
    testthat::expect_error(
      whep::calculate_manner_nh3(
        10,
        "cattle_slurry",
        utils::modifyList(org_d, list(system = bad_sys))
      )
    )
    testthat::expect_error(
      whep::calculate_manner_nh3_default(
        10,
        "cattle_slurry",
        utils::modifyList(
          org_d[setdiff(names(org_d), c("technique", "incorporation_delay_h"))],
          list(system = bad_sys)
        )
      )
    )
  }
})

# Regression tests for mechanical bugs (W679 Bugs 8-12, 14) ------------------

testthat::test_that(".manner_rainfall_class vectorizes rainfall_mm and irrigated identically to scalar", {
  r_vec <- c(0, 40, 80, 150)
  testthat::expect_identical(
    whep:::.manner_rainfall_class(r_vec, FALSE),
    c("noraindry", "norainmoderate", "lightrainwet", "heavyrainwet")
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(r_vec, FALSE),
    vapply(r_vec, \(r) whep:::.manner_rainfall_class(r, FALSE), character(1L))
  )

  # Elementwise irrigated (vector irrigated with vector and scalar rainfall_mm)
  testthat::expect_identical(
    whep:::.manner_rainfall_class(c(0, 0, 60, 60), c(TRUE, FALSE, TRUE, FALSE)),
    c("norainwet", "noraindry", "lightrainwet", "lightrainmoderate")
  )
  testthat::expect_identical(
    whep:::.manner_rainfall_class(40, c(TRUE, FALSE)),
    c("norainwet", "norainmoderate")
  )

  # NA handling matches scalar branch elementwise
  testthat::expect_identical(
    whep:::.manner_rainfall_class(
      c(NA_real_, NA_real_, 40),
      c(FALSE, TRUE, NA)
    ),
    c("noraindry", "norainwet", "norainmoderate")
  )

  # Incompatible non-unit lengths abort cleanly
  testthat::expect_error(
    whep:::.manner_rainfall_class(c(0, 40), c(TRUE, FALSE, TRUE)),
    class = "rlang_error"
  )
})

testthat::test_that("calculate_manner_nh3_default scales vector n_applied_t linearly without corruption", {
  drv <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    system = "Arable",
    temp_c = 15,
    species = "Cattle"
  )
  r10 <- whep::calculate_manner_nh3_default(10, "cattle_slurry", drv)
  r20 <- whep::calculate_manner_nh3_default(20, "cattle_slurry", drv)
  r30 <- whep::calculate_manner_nh3_default(30, "cattle_slurry", drv)

  testthat::expect_no_warning(
    out2 <- whep::calculate_manner_nh3_default(c(10, 20), "cattle_slurry", drv)
  )
  testthat::expect_identical(nrow(out2), 2L)
  testthat::expect_equal(out2$ef, c(r10$ef, r20$ef), tolerance = 1e-12)
  testthat::expect_equal(
    out2$nh3_n_t,
    c(r10$nh3_n_t, r20$nh3_n_t),
    tolerance = 1e-12
  )

  # Length 3 (not a divisor of 4-row mix) must emit zero recycling warnings
  testthat::expect_no_warning(
    out3 <- whep::calculate_manner_nh3_default(
      c(10, 20, 30),
      "cattle_slurry",
      drv
    )
  )
  testthat::expect_identical(nrow(out3), 3L)
  testthat::expect_equal(
    out3$nh3_n_t,
    c(r10$nh3_n_t, r20$nh3_n_t, r30$nh3_n_t),
    tolerance = 1e-12
  )

  # NA element stays NA without corrupting sibling elements
  out_na <- whep::calculate_manner_nh3_default(
    c(0, 10, NA_real_),
    "cattle_slurry",
    drv
  )
  testthat::expect_equal(out_na$nh3_n_t[1:2], c(0, r10$nh3_n_t))
  testthat::expect_true(is.na(out_na$nh3_n_t[[3L]]))
})

testthat::test_that("unknown or missing technique and species abort loudly in MANNER", {
  org_d <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf,
    species = "Cattle"
  )
  def_d <- org_d[setdiff(names(org_d), c("technique", "incorporation_delay_h"))]

  # Unknown, omitted (NULL), and NA technique must abort
  for (bad_tech in list("Broadcats", NULL, NA_character_, "", 123)) {
    drv_bad <- org_d
    drv_bad$technique <- bad_tech
    testthat::expect_error(
      whep::calculate_manner_nh3(10, "cattle_slurry", drv_bad),
      class = "rlang_error"
    )
  }

  # Unknown species (and species absent from Liquid stream) must abort in both
  for (bad_sp in list("Alpaca", "", 123, c("Cattle", "Pigs"))) {
    drv_o <- org_d
    drv_o$species <- bad_sp
    drv_d <- def_d
    drv_d$species <- bad_sp
    testthat::expect_error(
      whep::calculate_manner_nh3(10, "FYM", drv_o),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::calculate_manner_nh3_default(10, "FYM", drv_d),
      class = "rlang_error"
    )
  }
  testthat::expect_error(
    whep::calculate_manner_nh3(
      10,
      "cattle_slurry",
      utils::modifyList(org_d, list(species = "Sheep"))
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_manner_nh3_default(
      10,
      "cattle_slurry",
      utils::modifyList(def_d, list(species = "Sheep"))
    ),
    class = "rlang_error"
  )
})

testthat::test_that("omitted temp_c_annual_mean aborts for anomaly-form synthetic fertilisers", {
  no_tca <- list(
    soil_ph = 6,
    rate_kg_ha = 50,
    rainfall_mm = 0,
    irrigated = FALSE,
    temp_c = 12
  )
  for (fk in c("AN", "CAN", "AS")) {
    testthat::expect_error(
      whep::calculate_manner_nh3(10, fk, no_tca),
      class = "rlang_error"
    )
  }
  # Calcareous AS under source_port uses anomaly form and must also abort
  testthat::expect_error(
    whep::calculate_manner_nh3(
      10,
      "AS",
      utils::modifyList(no_tca, list(soil_ph = 7.8)),
      temp_method = "source_port"
    ),
    class = "rlang_error"
  )
  # Absolute-form Urea and calcareous AS (misselbrook_2004) do not require it
  testthat::expect_identical(
    nrow(whep::calculate_manner_nh3(10, "Urea", no_tca)),
    1L
  )
  testthat::expect_identical(
    nrow(whep::calculate_manner_nh3(
      10,
      "AS",
      utils::modifyList(no_tca, list(soil_ph = 7.8))
    )),
    1L
  )
})

testthat::test_that(".manner_ph_class and .manner_inc_from_entry validate invalid inputs cleanly", {
  for (bad_ph in list(NA_real_, NaN, NULL, numeric(0L), Inf, c(6, 8), "6")) {
    testthat::expect_error(
      whep:::.manner_ph_class(bad_ph),
      class = "rlang_error"
    )
  }

  # Omitted incorporation_delay_h and invalid values abort with cli::cli_abort
  org_no_inc <- list(
    rainfall_mm = 40,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    species = "Cattle"
  )
  testthat::expect_error(
    whep::calculate_manner_nh3(10, "cattle_slurry", org_no_inc),
    class = "rlang_error"
  )
  for (bad_inc in list(NULL, NaN, -Inf, -1, "24", c(2, 24), TRUE)) {
    drv <- org_no_inc
    drv$incorporation_delay_h <- bad_inc
    testthat::expect_error(
      whep::calculate_manner_nh3(10, "cattle_slurry", drv),
      class = "rlang_error"
    )
  }
})

testthat::test_that("calculate_manner_nh3(example = TRUE) matches real synthetic schema including method_manner_temp", {
  ex <- whep::calculate_manner_nh3(example = TRUE)
  real <- whep::calculate_manner_nh3(
    10,
    "Urea",
    list(
      soil_ph = 6,
      rate_kg_ha = 50,
      rainfall_mm = 0,
      irrigated = FALSE,
      temp_c = 8.4,
      temp_c_annual_mean = 8.4
    )
  )
  testthat::expect_identical(names(ex), names(real))
  testthat::expect_identical(ex$method_manner_temp, "misselbrook_2004")
  testthat::expect_equal(ex$ef, real$ef, tolerance = 1e-9)
  testthat::expect_equal(ex$nh3_n_t, real$nh3_n_t, tolerance = 1e-9)
})
