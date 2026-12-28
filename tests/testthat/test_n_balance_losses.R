# Tests for R/n_balance_losses.R (Module C, Task C5): calculate_nh3(),
# calculate_soil_n2o(), calculate_n_leaching(), calculate_indirect_n2o_nh3().

# ---- calculate_nh3 -------------------------------------------------------

testthat::test_that("calculate_nh3(method = \"ipcc\") applies the right fraction per fert_type", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type,
    10, "Synthetic",
    10, "Excreta_cattle_monog",
    10, "Recycling"
  )
  out <- whep::calculate_nh3(x, method = "ipcc")

  testthat::expect_equal(out$nh3_n_t[1], 10 * 0.11)
  testthat::expect_equal(out$nh3_n_t[2], 10 * 0.21)
  testthat::expect_equal(out$nh3_n_t[3], 0)
  testthat::expect_true(all(out$method_nh3 == "ipcc"))
})

testthat::test_that("calculate_nh3(method = \"manner\") aborts when a driver column is missing", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~manner_fertiliser,
    10, "Synthetic", "Urea"
  )
  testthat::expect_error(
    whep::calculate_nh3(x, method = "manner"),
    class = "whep_error_nh3_missing_driver"
  )
})

testthat::test_that("calculate_nh3(method = \"manner\") matches calculate_manner_nh3 directly", {
  x <- tibble::tribble(
    ~n_input_t,
    ~fert_type,
    ~manner_fertiliser,
    ~soil_ph,
    ~rate_kg_ha,
    ~rainfall_mm,
    ~irrigated,
    ~temp_c,
    ~temp_c_annual_mean,
    10,
    "Synthetic",
    "Urea",
    6,
    50,
    0,
    FALSE,
    8.4,
    8.4
  )
  out <- whep::calculate_nh3(x, method = "manner")
  direct <- whep::calculate_manner_nh3(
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

  testthat::expect_true(is.finite(out$nh3_n_t))
  testthat::expect_true(out$nh3_n_t > 0)
  testthat::expect_equal(out$nh3_n_t, direct$nh3_n_t, tolerance = 1e-9)
  testthat::expect_equal(out$method_nh3, "manner")
})

testthat::test_that("calculate_nh3 preserves MANNER's organic inorganic-N scaling", {
  x <- tibble::tribble(
    ~n_input_t,
    ~fert_type,
    ~manner_fertiliser,
    ~rainfall_mm,
    ~irrigated,
    ~windspeed_ms,
    ~technique,
    ~system,
    ~temp_c,
    ~incorporation_delay_h,
    ~species,
    10,
    "Liquid",
    "cattle_slurry",
    40,
    FALSE,
    3,
    "Broadcast",
    "Arable",
    15,
    Inf,
    "Cattle"
  )
  out <- whep::calculate_nh3(x, method = "manner")
  direct <- whep::calculate_manner_nh3(
    n_applied_t = 10,
    fertiliser = "cattle_slurry",
    drivers = list(
      rainfall_mm = 40,
      irrigated = FALSE,
      windspeed_ms = 3,
      technique = "Broadcast",
      system = "Arable",
      temp_c = 15,
      incorporation_delay_h = Inf,
      species = "Cattle"
    )
  )

  testthat::expect_equal(out$nh3_n_t, direct$nh3_n_t, tolerance = 1e-9)
  testthat::expect_false(isTRUE(all.equal(out$nh3_n_t, direct$ef * 10)))
})

testthat::test_that("calculate_nh3(method = \"manner_default\") aborts when a driver column is missing", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~manner_fertiliser,
    10, "Solid", "cattle_slurry"
  )
  testthat::expect_error(
    whep::calculate_nh3(x, method = "manner_default"),
    class = "whep_error_nh3_missing_driver"
  )
})

testthat::test_that("a missing windspeed_ms names the one reader that supplies it", {
  # whep#1078: the LPJmL wind reader is the only in-package source of the
  # driver and nothing wires it in, so the abort is where a user learns of it.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~manner_fertiliser, ~rainfall_mm, ~irrigated,
    ~system, ~temp_c, ~species,
    10, "Solid", "cattle_slurry", 40, FALSE, "Arable", 15, "Cattle"
  )
  err <- rlang::catch_cnd(
    whep::calculate_nh3(x, method = "manner_default"),
    classes = "whep_error_nh3_missing_driver"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  testthat::expect_match(msg, "windspeed_ms", fixed = TRUE)
  testthat::expect_match(msg, "read_lpjml_wind", fixed = TRUE)
})

testthat::test_that("calculate_nh3(method = \"manner_default\") dispatches without technique/incorporation_delay_h columns", {
  x <- tibble::tribble(
    ~n_input_t,
    ~fert_type,
    ~manner_fertiliser,
    ~rainfall_mm,
    ~irrigated,
    ~windspeed_ms,
    ~system,
    ~temp_c,
    ~species,
    10,
    "Solid",
    "cattle_slurry",
    40,
    FALSE,
    3,
    "Arable",
    15,
    "Cattle"
  )
  # A transform must overwrite a pre-existing result column, not let dplyr's
  # data mask shadow the newly computed local vector.
  x$nh3_n_t <- -999
  testthat::expect_false(rlang::has_name(x, "technique"))
  testthat::expect_false(rlang::has_name(x, "incorporation_delay_h"))

  out <- whep::calculate_nh3(x, method = "manner_default")
  direct <- whep::calculate_manner_nh3_default(
    n_applied_t = 10,
    fertiliser = "cattle_slurry",
    drivers = list(
      rainfall_mm = 40,
      irrigated = FALSE,
      windspeed_ms = 3,
      system = "Arable",
      temp_c = 15,
      species = "Cattle"
    )
  )

  testthat::expect_true(is.finite(out$nh3_n_t))
  testthat::expect_true(out$nh3_n_t > 0)
  testthat::expect_equal(out$nh3_n_t, direct$nh3_n_t, tolerance = 1e-9)
  testthat::expect_equal(out$method_nh3, "manner_default")
})

testthat::test_that("calculate_nh3 example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::calculate_nh3(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c("n_input_t", "fert_type", "nh3_n_t", "method_nh3")
  )
})

# ---- calculate_soil_n2o --------------------------------------------------

testthat::test_that("calculate_soil_n2o(method = \"aguilera\") matches a hand-computed ef*mf", {
  # Solid / MED / Drip: ef = 0.0051, mf = 0.38.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type,
    10, "Solid", "MED", "Drip"
  )
  out <- whep::calculate_soil_n2o(x, method = "aguilera")

  expected <- 10 * 0.0051 * 0.38
  testthat::expect_equal(out$n2o_direct_n_t, expected, tolerance = 1e-9)
  testthat::expect_equal(out$method_soil_n2o, "aguilera")
})

testthat::test_that("aguilera blends the excreta modifier by the species share", {
  # MED / Drip: ef 0.0051, mf 0.20 (cattle/monogastric) and 0.30 (other), so
  # a 0.4 CPP share gives 0.4 * 0.20 + 0.6 * 0.30 = 0.26. ATL / Tier_1: ef
  # 0.010, mf 0.60 and 0.30, so 0.4 * 0.60 + 0.6 * 0.30 = 0.42. A row already
  # labelled by species keeps its own modifier and needs no share.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type, ~excreta_cpp_share,
    10, "Excreta", "MED", "Drip", 0.4,
    10, "Excreta", "ATL", "Tier_1", 0.4,
    10, "Excreta_other", "MED", "Drip", NA
  )
  out <- whep::calculate_soil_n2o(x, method = "aguilera")

  testthat::expect_equal(
    out$n2o_direct_n_t,
    c(10 * 0.0051 * 0.26, 10 * 0.010 * 0.42, 10 * 0.0051 * 0.30),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$method_soil_n2o,
    c("aguilera_excreta_blend", "aguilera_excreta_blend", "aguilera")
  )
})

testthat::test_that("aguilera refuses blended excreta with no species share", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type, ~excreta_cpp_share,
    10, "Excreta", "MED", "Drip", NA
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "aguilera"),
    class = "whep_excreta_share_missing"
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(
      dplyr::select(x, -"excreta_cpp_share"),
      method = "aguilera"
    ),
    class = "whep_excreta_share_missing"
  )
})

testthat::test_that("aguilera_excreta defaults to species_blend and leaves other methods unchanged", {
  x_ag <- tibble::tribble(
    ~n_input_t, ~fert_type,             ~climate, ~irrig_type, ~excreta_cpp_share, ~method_excreta_species,
    10,         "Excreta",              "ATL",    "Tier_1",    0.75,               "engine_livestock_category",
    10,         "Excreta",              "MED",    "Rainfed",   0.75,               "engine_livestock_category",
    10,         "Excreta",              "ATL",    "Tier_1",    NA,                 "fallback_label_no_species",
    10,         "Excreta_cattle_monog", "ATL",    "Tier_1",    NA,                 NA,
    10,         "Excreta_other",        "MED",    "Drip",      NA,                 NA,
    10,         "Synthetic",            "MED",    "Drip",      NA,                 NA
  )
  testthat::expect_identical(
    whep::calculate_soil_n2o(x_ag, method = "aguilera"),
    whep::calculate_soil_n2o(
      x_ag,
      method = "aguilera",
      aguilera_excreta = "species_blend"
    )
  )

  # aguilera_excreta does not alter ipcc2019, ipcc2019_atl_med or ipcc2006.
  x_ipcc <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime, ~climate, ~irrig_type, ~excreta_cpp_share,
    10,         "Excreta",  3000L,          "wet",            "ATL",    "Tier_1",    1.0,
    10,         "Excreta",  3000L,          "dry",            "MED",    "Rainfed",   1.0,
    10,         "Synthetic", 2511L,         "wet",            "ATL",    "Tier_1",    NA
  )
  for (meth in c("ipcc2019", "ipcc2019_atl_med", "ipcc2006")) {
    testthat::expect_identical(
      whep::calculate_soil_n2o(x_ipcc, method = meth),
      whep::calculate_soil_n2o(
        x_ipcc,
        method = meth,
        aguilera_excreta = "excreta_other"
      )
    )
  }
})

testthat::test_that("aguilera_excreta = 'excreta_other' restores pre-#1526 Excreta_other modifiers", {
  # whep#1533: pre-#1526 priced all grazing excreta with Excreta_other
  # (mf = 0.30 in both ATL and MED) regardless of excreta_cpp_share.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type,             ~climate, ~irrig_type, ~excreta_cpp_share, ~method_excreta_species,
    10,         "Excreta",              "ATL",    "Tier_1",    1.0,                "engine_livestock_category",
    10,         "Excreta",              "MED",    "Rainfed",   1.0,                "engine_livestock_category",
    10,         "Excreta",              "MED",    "Drip",      0.4,                "engine_livestock_category",
    10,         "Excreta",              "ATL",    "Tier_1",    NA,                 "engine_livestock_category",
    10,         "Excreta",              "ATL",    "Tier_1",    NA,                 "fallback_label_no_species",
    10,         "Excreta",              "MED",    "Rainfed",   NA,                 "fallback_label_no_species",
    10,         "Excreta_cattle_monog", "ATL",    "Tier_1",    NA,                 NA,
    10,         "Solid",                "MED",    "Drip",      NA,                 NA
  )
  out <- whep::calculate_soil_n2o(
    x,
    method = "aguilera",
    aguilera_excreta = "excreta_other"
  )
  # ATL / Tier_1 ef = 0.010; MED / Rainfed ef = 0.0027; MED / Drip ef = 0.0051.
  # Excreta_other mf = 0.30 (ATL & MED); Solid mf = 0.60 (ATL), 0.38 (MED);
  # Excreta_cattle_monog mf = 0.60 (ATL).
  expected <- c(
    10 * 0.010 * 0.30,
    10 * 0.0027 * 0.30,
    10 * 0.0051 * 0.30,
    10 * 0.010 * 0.30,
    10 * 0.010 * 0.60,
    10 * 0.0027 * 0.38,
    10 * 0.010 * 0.60,
    10 * 0.0051 * 0.38
  )
  expected_stamp <- c(
    rep("aguilera_excreta_other", 4L),
    rep("aguilera_fallback_applied_manure", 2L),
    "aguilera",
    "aguilera"
  )
  testthat::expect_equal(out$n2o_direct_n_t, expected, tolerance = 1e-12)
  testthat::expect_identical(out$method_soil_n2o, expected_stamp)

  # Exact parity with pre-labelled Excreta_other and without excreta_cpp_share.
  no_share <- dplyr::select(x[1:3, ], -"excreta_cpp_share")
  out_no_share <- whep::calculate_soil_n2o(
    no_share,
    method = "aguilera",
    aguilera_excreta = "excreta_other"
  )
  pre_labelled <- dplyr::mutate(no_share, fert_type = "Excreta_other") |>
    whep::calculate_soil_n2o(method = "aguilera")
  testthat::expect_equal(
    out_no_share$n2o_direct_n_t,
    pre_labelled$n2o_direct_n_t,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out_no_share$method_soil_n2o,
    rep("aguilera_excreta_other", 3L)
  )

  # Contrast with default species_blend at share = 1.0:
  # ATL doubles (0.030 -> 0.060), MED falls (0.0081 -> 0.0054).
  blended <- whep::calculate_soil_n2o(x[1:2, ], method = "aguilera")
  testthat::expect_equal(
    blended$n2o_direct_n_t,
    c(10 * 0.010 * 0.60, 10 * 0.0027 * 0.20),
    tolerance = 1e-12
  )
  testthat::expect_gt(blended$n2o_direct_n_t[1], out$n2o_direct_n_t[1])
  testthat::expect_lt(blended$n2o_direct_n_t[2], out$n2o_direct_n_t[2])
})

testthat::test_that("aguilera_excreta validates its argument and handles empty input", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type, ~excreta_cpp_share,
    10,         "Excreta",  "ATL",    "Tier_1",    1.0
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(
      x,
      method = "aguilera",
      aguilera_excreta = "cpp_only"
    ),
    class = "rlang_error"
  )

  empty <- x[0L, ]
  out_empty <- whep::calculate_soil_n2o(
    empty,
    method = "aguilera",
    aguilera_excreta = "excreta_other"
  )
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_type(out_empty$n2o_direct_n_t, "double")
  testthat::expect_type(out_empty$method_soil_n2o, "character")
})

testthat::test_that("calculate_soil_n2o defaults to the IPCC 2019 wet/dry method", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    10, "Synthetic", 2511L, "dry"
  )
  out <- whep::calculate_soil_n2o(x)
  testthat::expect_equal(out$method_soil_n2o, "ipcc2019_wet_dry")
  # IPCC 2019 Table 11.1 dry-climate EF1 is 0.005 for all N inputs.
  testthat::expect_equal(out$n2o_direct_n_t, 10 * 0.005, tolerance = 1e-12)
})

testthat::test_that("ipcc2019 splits EF1 into synthetic and other N in wet climates only", {
  # Table 11.1 (Updated), p. 11.13: wet 0.016 synthetic, 0.006 other N
  # inputs; dry 0.005 for all N inputs.
  other <- c("Solid", "Liquid", "Human", "Recycling", "SOM")
  x <- tidyr::expand_grid(
    moisture_regime = c("wet", "dry"),
    fert_type = c("Synthetic", other)
  ) |>
    dplyr::mutate(n_input_t = 10, item_cbs_code = 2511L)
  out <- whep::calculate_soil_n2o(x, method = "ipcc2019")
  ef <- out$n2o_direct_n_t / out$n_input_t
  wet <- out$moisture_regime == "wet"
  testthat::expect_equal(ef[wet & out$fert_type == "Synthetic"], 0.016)
  testthat::expect_equal(
    ef[wet & out$fert_type != "Synthetic"],
    rep(0.006, length(other))
  )
  testthat::expect_equal(ef[!wet], rep(0.005, length(other) + 1L))
  testthat::expect_true(all(out$method_soil_n2o == "ipcc2019_wet_dry"))
})

testthat::test_that("ipcc2019 prices every rice row with EF1FR in both regimes", {
  # Table 11.1: EF1FR 0.004 (aggregated). Rice is every CBS item of the
  # production items classed `Crop_irrig == "Rice"`: 2807, rice and products.
  testthat::expect_identical(whep:::.n_rice_item_cbs_codes(), 2807L)
  x <- tidyr::expand_grid(
    moisture_regime = c("wet", "dry"),
    water_regime = c("rainfed", "irrigated"),
    fert_type = c("Synthetic", "Solid", "Recycling")
  ) |>
    dplyr::mutate(n_input_t = 10, item_cbs_code = 2807L)
  out <- whep::calculate_soil_n2o(x, method = "ipcc2019")
  out_explicit <- whep::calculate_soil_n2o(
    x,
    method = "ipcc2019",
    rice_ef_regime = "all_flooded"
  )
  testthat::expect_identical(out, out_explicit)
  testthat::expect_equal(out$n2o_direct_n_t, rep(10 * 0.004, nrow(x)))
  testthat::expect_true(all(out$method_soil_n2o == "ipcc2019_ef1fr"))
})

testthat::test_that("ipcc2019 rice_ef_regime = 'irrigated_flooded' prices rainfed rice at EF1", {
  # IPCC 2019 Table 11.1 (Updated) p. 11.13 footnote 7: EF1 for upland rice.
  # Opt-in upper-bound sensitivity (whep#1534): irrigated rice keeps EF1FR
  # (0.004); rainfed rice takes wet/dry EF1 (0.016 wet synthetic, 0.006 wet
  # other N, 0.005 dry all N); grazing excreta keeps EF3PRP; non-rice is
  # untouched.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime, ~water_regime,
    ~excreta_cpp_share, ~method_excreta_species,
    10, "Synthetic", 2807L, "wet", "irrigated", NA, NA,
    10, "Solid",     2807L, "wet", "irrigated", NA, NA,
    10, "Synthetic", 2807L, "dry", "irrigated", NA, NA,
    10, "Synthetic", 2807L, "wet", "rainfed",   NA, NA,
    10, "Solid",     2807L, "wet", "rainfed",   NA, NA,
    10, "Recycling", 2807L, "wet", "rainfed",   NA, NA,
    10, "Synthetic", 2807L, "dry", "rainfed",   NA, NA,
    10, "Solid",     2807L, "dry", "rainfed",   NA, NA,
    10, "Excreta",   2807L, "wet", "rainfed",   1.0, "engine_livestock_category",
    10, "Excreta",   2807L, "dry", "irrigated", 0.5, "engine_livestock_category",
    10, "Excreta",   2807L, "wet", "irrigated", NA, "fallback_label_no_species",
    10, "Excreta",   2807L, "wet", "rainfed",   NA, "fallback_label_no_species",
    10, "Excreta",   2807L, "dry", "rainfed",   NA, "fallback_label_no_species",
    10, "Synthetic", 2511L, "wet", "rainfed",   NA, NA
  )
  out <- whep::calculate_soil_n2o(
    x,
    method = "ipcc2019",
    rice_ef_regime = "irrigated_flooded"
  )
  expected_ef <- c(
    0.004,
    0.004,
    0.004,
    0.016,
    0.006,
    0.006,
    0.005,
    0.005,
    0.006,
    0.5 * 0.002 + 0.5 * 0.003,
    0.004,
    0.006,
    0.005,
    0.016
  )
  expected_stamp <- c(
    "ipcc2019_ef1fr",
    "ipcc2019_ef1fr",
    "ipcc2019_ef1fr",
    "ipcc2019_ef1_rainfed_rice",
    "ipcc2019_ef1_rainfed_rice",
    "ipcc2019_ef1_rainfed_rice",
    "ipcc2019_ef1_rainfed_rice",
    "ipcc2019_ef1_rainfed_rice",
    "ipcc2019_ef3prp_blend",
    "ipcc2019_ef3prp_blend",
    "ipcc2019_fallback_applied_manure",
    "ipcc2019_fallback_applied_manure",
    "ipcc2019_fallback_applied_manure",
    "ipcc2019_wet_dry"
  )
  testthat::expect_equal(
    out$n2o_direct_n_t,
    10 * expected_ef,
    tolerance = 1e-12
  )
  testthat::expect_identical(out$method_soil_n2o, expected_stamp)

  # Non-rice rows are bit-for-bit identical across rice_ef_regime choices.
  base <- whep::calculate_soil_n2o(x, method = "ipcc2019")
  testthat::expect_identical(out[14L, ], base[14L, ])
})

testthat::test_that("rice_ef_regime = 'irrigated_flooded' aborts on absent or invalid water_regime", {
  no_col <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    10, "Synthetic", 2807L, "wet"
  )
  err <- testthat::expect_error(
    whep::calculate_soil_n2o(
      no_col,
      method = "ipcc2019",
      rice_ef_regime = "irrigated_flooded"
    ),
    class = "whep_missing_water_regime"
  )
  testthat::expect_s3_class(err, "whep_absent_input")

  na_regime <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime, ~water_regime,
    10, "Synthetic", 2807L, "wet", NA_character_,
    10, "Solid",     2807L, "dry", "upland",
    10, "Synthetic", 2807L, "wet", "irrigated"
  )
  err_val <- testthat::expect_error(
    whep::calculate_soil_n2o(
      na_regime,
      method = "ipcc2019",
      rice_ef_regime = "irrigated_flooded"
    ),
    class = "whep_water_regime_value"
  )
  testthat::expect_match(
    cli::ansi_strip(conditionMessage(err_val)),
    "2 rice rows"
  )

  testthat::expect_error(
    whep::calculate_soil_n2o(
      no_col,
      method = "ipcc2019",
      rice_ef_regime = "upland_only"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("rice_ef_regime = 'irrigated_flooded' passes through empty and non-rice inputs", {
  empty <- tibble::tibble(
    n_input_t = double(),
    fert_type = character(),
    item_cbs_code = integer(),
    moisture_regime = character()
  )
  out_empty <- whep::calculate_soil_n2o(
    empty,
    method = "ipcc2019",
    rice_ef_regime = "irrigated_flooded"
  )
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_type(out_empty$n2o_direct_n_t, "double")
  testthat::expect_type(out_empty$method_soil_n2o, "character")

  non_rice <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    10, "Synthetic", 2511L, "wet",
    10, "Solid",     2511L, "dry"
  )
  testthat::expect_identical(
    whep::calculate_soil_n2o(
      non_rice,
      method = "ipcc2019",
      rice_ef_regime = "irrigated_flooded"
    ),
    whep::calculate_soil_n2o(non_rice, method = "ipcc2019")
  )
})

testthat::test_that("ipcc2019 blends EF3PRP by the CPP share, worked by hand", {
  # Table 11.1: EF3PRP,CPP 0.006 wet, 0.002 dry; EF3PRP,SO 0.003.
  # Row 1, wet, share 0.25: 0.25 * 0.006 + 0.75 * 0.003 = 0.00375.
  # Row 2, dry, share 0.8: 0.8 * 0.002 + 0.2 * 0.003 = 0.0022.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime, ~excreta_cpp_share,
            40, "Excreta",         3000L,             "wet",               0.25,
            20, "Excreta",         3000L,             "dry",                0.8
  )
  out <- whep::calculate_soil_n2o(x, method = "ipcc2019")
  testthat::expect_equal(
    out$n2o_direct_n_t,
    c(40 * 0.00375, 20 * 0.0022),
    tolerance = 1e-12
  )
  testthat::expect_true(all(out$method_soil_n2o == "ipcc2019_ef3prp_blend"))
})

testthat::test_that("ipcc2019 keeps excreta on EF3PRP even on a rice row", {
  # Equation 11.1 prices F_PRP with EF3PRP whatever the crop; EF1FR covers
  # the N applied to flooded rice (synthetic, organic, residue, SOM).
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime, ~excreta_cpp_share,
            10, "Excreta",         2807L,             "wet",                  1
  )
  out <- whep::calculate_soil_n2o(x, method = "ipcc2019")
  testthat::expect_equal(out$n2o_direct_n_t, 10 * 0.006, tolerance = 1e-12)
  testthat::expect_equal(out$method_soil_n2o, "ipcc2019_ef3prp_blend")
})

testthat::test_that("ipcc2019 prices fallback-labelled excreta as applied manure", {
  # Manure labelled excreta only as the fallback of a manure-type split is
  # collected manure, not grazing deposition: EF1 for other N inputs, 0.006
  # wet and 0.005 dry (Table 11.1, p. 11.13), whatever its missing mix, and
  # EF1FR on a rice item like any other applied input.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    ~excreta_cpp_share, ~method_excreta_species,
    10, "Excreta", 2511L, "wet", NA, "fallback_label_no_species",
    10, "Excreta", 2511L, "dry", NA, "fallback_label_no_species",
    10, "Excreta", 2807L, "wet", NA, "fallback_label_no_species",
    10, "Excreta", 3000L, "wet", 0.5, "engine_livestock_category"
  )
  out <- whep::calculate_soil_n2o(x, method = "ipcc2019")
  testthat::expect_equal(
    out$n2o_direct_n_t,
    c(0.06, 0.05, 0.04, 10 * (0.5 * 0.006 + 0.5 * 0.003)),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out$method_soil_n2o,
    c(
      rep("ipcc2019_fallback_applied_manure", 3L),
      "ipcc2019_ef3prp_blend"
    )
  )
})

testthat::test_that("aguilera prices fallback-labelled excreta as Solid", {
  # Collected manure with no type split is applied manure, not grazing
  # deposition: it takes the Solid modifier, 0.38 on MED and 0.60 on ATL.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type, ~excreta_cpp_share,
    ~method_excreta_species,
    10, "Excreta", "MED", "Rainfed", NA, "fallback_label_no_species",
    10, "Excreta", "ATL", "Tier_1", NA, "fallback_label_no_species",
    10, "Solid", "MED", "Rainfed", NA, NA,
    10, "Solid", "ATL", "Tier_1", NA, NA
  )
  out <- whep::calculate_soil_n2o(x, method = "aguilera")
  # MED / Rainfed ef 0.0027 x mf 0.38; ATL / Tier_1 ef 0.010 x mf 0.60.
  testthat::expect_equal(
    out$n2o_direct_n_t[1:2],
    c(10 * 0.0027 * 0.38, 10 * 0.010 * 0.60),
    tolerance = 1e-12
  )
  # The same emission as the Solid rows of that climate and irrigation type.
  testthat::expect_equal(out$n2o_direct_n_t[1:2], out$n2o_direct_n_t[3:4])
  testthat::expect_true(all(
    out$method_soil_n2o[1:2] == "aguilera_fallback_applied_manure"
  ))
  testthat::expect_identical(out$method_soil_n2o[3:4], rep("aguilera", 2L))
})

testthat::test_that("ipcc2019 reads the species of a species-labelled row", {
  # Table 11.1: EF3PRP,CPP 0.006 wet and 0.002 dry for cattle, poultry and
  # pigs; EF3PRP,SO 0.003 for sheep and other animals. The label is the
  # species, so no share column is needed, and a share that agrees with it
  # is accepted.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    10, "Excreta_cattle_monog", 3000L, "wet",
    10, "Excreta_cattle_monog", 3000L, "dry",
    10, "Excreta_other", 3000L, "wet",
    10, "Excreta_other", 3000L, "dry"
  )
  expected <- c(0.06, 0.02, 0.03, 0.03)
  out <- whep::calculate_soil_n2o(x, method = "ipcc2019")
  testthat::expect_equal(out$n2o_direct_n_t, expected, tolerance = 1e-12)
  testthat::expect_true(all(out$method_soil_n2o == "ipcc2019_ef3prp_blend"))
  agreeing <- dplyr::mutate(x, excreta_cpp_share = c(1, NA, 0, NA))
  out <- whep::calculate_soil_n2o(agreeing, method = "ipcc2019")
  testthat::expect_equal(out$n2o_direct_n_t, expected, tolerance = 1e-12)
})

testthat::test_that("ipcc2019 refuses a share that contradicts the label", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    ~excreta_cpp_share,
    10, "Excreta_cattle_monog", 3000L, "wet", 0,
    10, "Excreta_other", 3000L, "wet", 1,
    10, "Excreta_other", 3000L, "wet", 0
  )
  err <- testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019"),
    class = "whep_excreta_share_label_conflict"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  testthat::expect_match(msg, "2 excreta rows", fixed = TRUE)
  testthat::expect_match(msg, "Excreta_cattle_monog", fixed = TRUE)
})

testthat::test_that("a duplicated IPCC 2019 factor row aborts the lookup", {
  # A factor table holding the wet EF1 for other N twice: two values for one
  # factor is a broken table, never one to pick from.
  table <- whep::ipcc_2019_soil_n_ef
  twice <- table$parameter == "EF1" & table$disaggregation == "other_wet"
  testthat::local_mocked_bindings(
    .ipcc2019_soil_ef_table = function() dplyr::bind_rows(table, table[twice, ])
  )
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    10, "Solid", 2511L, "wet"
  )
  err <- testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019"),
    class = "whep_ipcc2019_ef_lookup"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  testthat::expect_match(msg, "2 values", fixed = TRUE)
  testthat::expect_match(msg, "other_wet", fixed = TRUE)
})

testthat::test_that("ipcc2019 refuses excreta N with no species share", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime, ~excreta_cpp_share,
            10, "Excreta",         3000L,             "wet",                 NA,
             5, "Synthetic",       2511L,             "wet",                 NA
  )
  err <- testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019"),
    class = "whep_excreta_share_missing"
  )
  testthat::expect_s3_class(err, "whep_absent_input")
  testthat::expect_match(cli::ansi_strip(conditionMessage(err)), "1 excreta")
  testthat::expect_error(
    whep::calculate_soil_n2o(
      dplyr::select(x, -"excreta_cpp_share"),
      method = "ipcc2019"
    ),
    class = "whep_excreta_share_missing"
  )
})

testthat::test_that("ipcc2019 refuses an excreta share outside [0, 1]", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime, ~excreta_cpp_share,
            10, "Excreta",         3000L,             "wet",                1.2
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019"),
    class = "whep_excreta_share_invalid"
  )
})

testthat::test_that("ipcc2019 emits nothing from an excreta row with no N", {
  # A row with no excreta N has no mix to know (method_excreta_species
  # "no_excreta_n"), and zero N emits zero whatever the mix.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime, ~excreta_cpp_share,
             0, "Excreta",         3000L,             "dry",                 NA
  )
  out <- whep::calculate_soil_n2o(x, method = "ipcc2019")
  testthat::expect_identical(out$n2o_direct_n_t, 0)
})

testthat::test_that("ipcc2019 refuses an absent moisture regime", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code,
    10, "Synthetic", 2511L
  )
  err <- testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019"),
    class = "whep_missing_moisture_regime"
  )
  testthat::expect_s3_class(err, "whep_absent_input")
  # The abort names the ATL/MED variant, which needs no moisture regime.
  testthat::expect_match(conditionMessage(err), "ipcc2019_atl_med")
})

testthat::test_that("ipcc2019 names the count of rows with no moisture regime", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    10, "Synthetic", 2511L, NA,
    10, "Solid", 2511L, NA,
    10, "Solid", 2511L, "wet"
  )
  err <- testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019"),
    class = "whep_moisture_regime_na"
  )
  testthat::expect_s3_class(err, "whep_absent_input")
  testthat::expect_match(cli::ansi_strip(conditionMessage(err)), "2 rows")
})

testthat::test_that("ipcc2019 refuses a moisture regime outside wet/dry", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    10, "Synthetic", 2511L, "humid"
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019"),
    class = "whep_moisture_regime_value"
  )
})

testthat::test_that("ipcc2019 refuses an input it has no direct factor for", {
  # BNF and deposition are not direct N2O sources in Equation 11.1.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    10, "BNF", 2511L, "wet"
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019"),
    class = "whep_soil_n2o_fert_type"
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(
      dplyr::select(x, -"item_cbs_code"),
      method = "ipcc2019"
    ),
    class = "whep_soil_n2o_columns"
  )
})

testthat::test_that("ipcc2019_atl_med reproduces the former ipcc2019 output", {
  # Golden values from `calculate_soil_n2o(method = "ipcc2019")` at commit
  # bb604f8b, before the wet/dry method took the name: ATL 0.010, MED 0.005.
  x <- tidyr::expand_grid(
    climate = c("ATL", "MED"),
    fert_type = c(
      "Synthetic",
      "Solid",
      "Liquid",
      "Excreta_other",
      "Human",
      "Recycling",
      "SOM"
    )
  ) |>
    dplyr::mutate(
      n_input_t = seq_len(dplyr::n()) * 3.7,
      irrig_type = dplyr::if_else(.data$climate == "ATL", "Tier_1", "Drip")
    )
  golden <- c(
    0.037000000000000005,
    0.07400000000000001,
    0.11100000000000002,
    0.14800000000000002,
    0.185,
    0.22200000000000003,
    0.25900000000000001,
    0.14800000000000002,
    0.16650000000000004,
    0.185,
    0.20350000000000001,
    0.22200000000000003,
    0.24050000000000002,
    0.25900000000000001
  )
  out <- whep::calculate_soil_n2o(x, method = "ipcc2019_atl_med")
  # Tolerance, not identical: macOS arm64 differs in the last bit.
  testthat::expect_equal(out$n2o_direct_n_t, golden, tolerance = 1e-12)
  testthat::expect_true(all(out$method_soil_n2o == "ipcc2019_atl_med"))
})

testthat::test_that("calculate_soil_n2o(method = \"aguilera\") aborts on unsupported ATL irrig_type", {
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type,
    10, "Solid", "ATL", "Drip"
  )
  testthat::expect_error(whep::calculate_soil_n2o(x, method = "aguilera"))
})

testthat::test_that("calculate_soil_n2o aguilera aborts on unsupported MED irrig_type", {
  # Every supported Mediterranean irrigation key has a finite EF. An
  # unmatched key must not disappear in a downstream na.rm sum.
  x <- tibble::tribble(
      ~n_input_t, ~fert_type, ~climate, ~irrig_type,
      10, "Solid", "MED", "not_a_real_irrigation_type"
    )
  testthat::expect_error(whep::calculate_soil_n2o(x, method = "aguilera"))
})

testthat::test_that("calculate_soil_n2o(method = \"aguilera\") aborts on a missing fertiliser modifier", {
  # A fert_type with no fertiliser_n2o_modifiers row (BNF) yields NA mf; the
  # aguilera path must abort rather than multiply ef by NA and let a
  # downstream na.rm sum silently drop the term.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type,
    10, "BNF", "MED", "Drip"
  )
  testthat::expect_error(whep::calculate_soil_n2o(x, method = "aguilera"))
})

testthat::test_that("calculate_soil_n2o(method = \"aguilera\") never returns a silent NA modifier for MED SOM/Human/Recycling", {
  # Invariant across the fertiliser_n2o_modifiers CSV state: these MED rows
  # are NA before the CSV fix and 0.00 after it, so the result must be EITHER
  # a clean abort (NA modifier) OR a finite value (0.00 -> 0), never a silent
  # NA n2o_direct_n_t.
  x <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type,
    10, "SOM", "MED", "Drip",
    10, "Human", "MED", "Drip",
    10, "Recycling", "MED", "Drip"
  )
  out <- tryCatch(
    whep::calculate_soil_n2o(x, method = "aguilera"),
    error = function(e) NULL
  )
  if (!is.null(out)) {
    testthat::expect_false(anyNA(out$n2o_direct_n_t))
  } else {
    testthat::succeed("aborted on NA modifier (pre-CSV-fix state)")
  }
})

testthat::test_that("calculate_soil_n2o(method = \"ipcc2019_atl_med\") uses the climate-level rows regardless of irrig_type", {
  x <- tibble::tribble(
    ~n_input_t, ~climate, ~irrig_type,
    10, "MED", "Drip",
    10, "MED", "Flooded",
    10, "ATL", "Tier_1"
  )
  out <- whep::calculate_soil_n2o(x, method = "ipcc2019_atl_med")

  testthat::expect_equal(out$n2o_direct_n_t[1], 10 * 0.005)
  testthat::expect_equal(out$n2o_direct_n_t[2], 10 * 0.005)
  testthat::expect_equal(out$n2o_direct_n_t[3], 10 * 0.01)
  testthat::expect_true(all(out$method_soil_n2o == "ipcc2019_atl_med"))

  # The ATL value must equal build_crop_soil_n2o_extension()'s documented
  # EF1 = 0.010 literal (same underlying n2o_efs_disaggregated Tier_1 row).
  testthat::expect_equal(out$n2o_direct_n_t[3] / 10, 0.010)
})

testthat::test_that("calculate_soil_n2o(method = \"ipcc2019_atl_med\") rejects an unknown climate", {
  x <- tibble::tibble(n_input_t = 10, climate = "MDE")
  testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019_atl_med"),
    "climate"
  )
})

testthat::test_that("calculate_soil_n2o(method = \"ipcc2019_atl_med\") aborts on a missing climate column", {
  x <- tibble::tibble(n_input_t = 10)
  testthat::expect_error(
    whep::calculate_soil_n2o(x, method = "ipcc2019_atl_med"),
    class = "whep_missing_climate"
  )
})

testthat::test_that("calculate_soil_n2o(method = \"ipcc2006\") distinguishes flooded from rainfed MED", {
  x <- tibble::tribble(
    ~n_input_t, ~climate, ~irrig_type,
    10, "MED", "Flooded",
    10, "MED", "Rainfed"
  )
  out <- whep::calculate_soil_n2o(x, method = "ipcc2006")
  out_explicit <- whep::calculate_soil_n2o(
    x,
    method = "ipcc2006",
    rice_ef_regime = "all_flooded"
  )

  testthat::expect_identical(out, out_explicit)
  testthat::expect_equal(out$n2o_direct_n_t[1], 10 * 0.003)
  testthat::expect_equal(out$n2o_direct_n_t[2], 10 * 0.010)
  testthat::expect_true(all(out$method_soil_n2o == "ipcc2006"))
})

testthat::test_that("ipcc2006 rice_ef_regime = 'irrigated_flooded' prices rainfed flooded rows at 0.010", {
  x <- tibble::tribble(
    ~n_input_t, ~climate, ~irrig_type, ~water_regime,
    10, "ATL", "Flooded", "irrigated",
    10, "MED", "Flooded", "irrigated",
    10, "ATL", "Flooded", "rainfed",
    10, "MED", "Flooded", "rainfed",
    10, "ATL", "Tier_1",  "rainfed",
    10, "MED", "Rainfed", "rainfed"
  )
  out <- whep::calculate_soil_n2o(
    x,
    method = "ipcc2006",
    rice_ef_regime = "irrigated_flooded"
  )
  testthat::expect_equal(
    out$n2o_direct_n_t,
    10 * c(0.003, 0.003, 0.010, 0.010, 0.010, 0.010),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out$method_soil_n2o,
    c(
      "ipcc2006",
      "ipcc2006",
      "ipcc2006_ef1_rainfed_rice",
      "ipcc2006_ef1_rainfed_rice",
      "ipcc2006",
      "ipcc2006"
    )
  )

  # Missing or NA water_regime on a Flooded row aborts loudly.
  testthat::expect_error(
    whep::calculate_soil_n2o(
      dplyr::select(x[1:2, ], -"water_regime"),
      method = "ipcc2006",
      rice_ef_regime = "irrigated_flooded"
    ),
    class = "whep_missing_water_regime"
  )
  bad <- dplyr::mutate(x[1L, ], water_regime = NA_character_)
  testthat::expect_error(
    whep::calculate_soil_n2o(
      bad,
      method = "ipcc2006",
      rice_ef_regime = "irrigated_flooded"
    ),
    class = "whep_water_regime_value"
  )

  # Zero-row and non-flooded pass-through need no water_regime.
  empty <- tibble::tibble(
    n_input_t = double(),
    climate = character(),
    irrig_type = character()
  )
  out_empty <- whep::calculate_soil_n2o(
    empty,
    method = "ipcc2006",
    rice_ef_regime = "irrigated_flooded"
  )
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_type(out_empty$n2o_direct_n_t, "double")
  testthat::expect_type(out_empty$method_soil_n2o, "character")
})

testthat::test_that("calculate_soil_n2o(method = \"ipcc2006\") aborts on an unsupported lookup", {
  x <- tibble::tribble(
    ~n_input_t, ~climate, ~irrig_type,
    10, "MED", "not_a_real_irrigation_type"
  )
  testthat::expect_error(whep::calculate_soil_n2o(x, method = "ipcc2006"))
})

testthat::test_that("calculate_soil_n2o example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::calculate_soil_n2o(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c(
      "n_input_t",
      "fert_type",
      "item_cbs_code",
      "moisture_regime",
      "n2o_direct_n_t",
      "method_soil_n2o"
    )
  )
  # The fixture is what the default method returns for its own inputs.
  inputs <- dplyr::select(out, -"n2o_direct_n_t", -"method_soil_n2o")
  testthat::expect_equal(whep::calculate_soil_n2o(inputs), out)
})

# ---- calculate_n_leaching ------------------------------------------------

# Meisinger leaching rows: solid manure (fert_cat Manure, so the tillage join
# is "Not_specified"), MED climate, rainfed cropland, C:N at the A_CN floor
# (cn_input NA coalesces to 15, so a_cn = 0) and High soil organic matter
# (som_share 0.06 > 0.05), on a 100 cm root zone of porosity 0.45 and field
# capacity 0.30 at 15 degC. From the tables: d = 0.12 in the High drainage
# class, 0.08 in Very_high, 0.5 in Very_low and 1 in None; the subsoil
# reduction of Solid/MED/Rainfed is 0.35.
.leach_rows <- function(n = 1L, ...) {
  base <- tibble::tibble(
    n_surplus_t = 100,
    fert_type = "Solid",
    climate = "MED",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = NA_real_,
    tillage = "Not_specified",
    som_share = 0.06
  )
  base[rep(1L, n), ] |>
    .leach_soil() |>
    dplyr::mutate(...)
}

.leach_soil <- function(x) {
  dplyr::mutate(
    x,
    root_depth_cm = 100,
    soil_porosity = 0.45,
    soil_field_capacity = 0.30,
    temp_c_annual_mean = 15
  )
}

# SWAT well-mixed transport for porosity 0.45 and a 100 cm (1,000 mm) root
# zone, theta_e 0.5: the mixing volume is 0.5 * 0.45 * 1000 = 225 mm.
.leach_f_swat_600 <- function() 1 - exp(-600 / 225)

# Every Meisinger row must close its own partition, carried-in pool included.
.expect_leaching_closes <- function(out) {
  testthat::expect_equal(
    out$n_surplus_t + out$retained_carried_in_n_t,
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    tolerance = 1e-12
  )
  testthat::expect_true(all(out$denitrification_n_t >= -1e-12))
  testthat::expect_true(all(out$retained_profile_n_t >= 0))
}

testthat::test_that("the SWAT mixing transport matches a hand computation", {
  # f = 1 - exp(-D / ((1 - 0.5) * porosity * h)), D and h in mm.
  f <- whep:::.leaching_f_swat(
    drainage_mm = c(600, 50),
    soil_porosity = c(0.45, 0.40),
    root_depth_cm = c(100, 30)
  )
  testthat::expect_equal(
    f,
    c(1 - exp(-600 / (0.5 * 0.45 * 1000)), 1 - exp(-50 / (0.5 * 0.40 * 300))),
    tolerance = 1e-12
  )
  testthat::expect_equal(f, c(0.930516549, 0.565401804), tolerance = 1e-8)
  # D -> 0 gives f -> 0; a large D gives f -> 1; no drainage, no transport.
  limits <- whep:::.leaching_f_swat(c(1e-9, 1e6, 0, -0.05), 0.45, 100)
  testthat::expect_lt(limits[1], 1e-11)
  testthat::expect_equal(limits[2], 1, tolerance = 1e-12)
  testthat::expect_identical(limits[3:4], c(0, 0))
})

testthat::test_that("the Burns transport matches a hand computation", {
  # f = (P / (P + theta_fc))^(h / 2), P and h in cm.
  f <- whep:::.leaching_f_burns(
    drainage_mm = c(600, 50),
    soil_field_capacity = c(0.30, 0.25),
    root_depth_cm = c(100, 30)
  )
  testthat::expect_equal(
    f,
    c((60 / 60.3)^50, (5 / 5.25)^15),
    tolerance = 1e-12
  )
  testthat::expect_equal(f, c(0.779286, 0.481017), tolerance = 1e-5)
  limits <- whep:::.leaching_f_burns(c(1e-6, 1e7, 0, -0.05), 0.30, 100)
  testthat::expect_lt(limits[1], 1e-100)
  testthat::expect_equal(limits[2], 1, tolerance = 1e-3)
  testthat::expect_identical(limits[3:4], c(0, 0))
})

testthat::test_that("the residence_time transport is gone and aborts as unknown", {
  testthat::expect_error(
    whep::calculate_n_leaching(
      .leach_rows(),
      drainage_mm = 600,
      transport = "residence_time"
    ),
    regexp = "must be one of"
  )
})

testthat::test_that("a first-year row starts at the steady-state pool, by hand", {
  # D = 600 mm (High class, d = 0.12), red = 0.35, a_cn = 0. The pool's
  # input keeps r = (1 - d)(1 - f) of itself, so the steady state is
  # S r / (1 - r), and the row then retains exactly that pool again.
  x <- .leach_rows()
  x$no3_n_t <- -999
  out <- whep::calculate_n_leaching(x, drainage_mm = 600)
  f <- .leach_f_swat_600()
  r <- 0.88 * (1 - f)
  pool <- 100 * r / (1 - r)
  testthat::expect_equal(pool, 6.51277, tolerance = 1e-5)
  testthat::expect_equal(out$retained_carried_in_n_t, pool, tolerance = 1e-12)
  testthat::expect_equal(
    out$no3_n_t,
    (100 + pool) * 0.88 * f * 0.65,
    tolerance = 1e-12
  )
  testthat::expect_equal(out$no3_n_t, 56.6920, tolerance = 1e-5)
  testthat::expect_equal(out$retained_profile_n_t, pool, tolerance = 1e-12)
  testthat::expect_equal(
    out$denitrification_n_t,
    100 + pool - out$no3_n_t - pool,
    tolerance = 1e-12
  )
  testthat::expect_equal(out$n2o_indirect_no3_n_t, out$no3_n_t * 0.011)
  testthat::expect_equal(
    out$method_leaching,
    "meisinger_drainage;swat_mixing;none_retention;initial_pool_steady_state"
  )
  .expect_leaching_closes(out)
})

# SWAT 2009 eqs. 4:2.1.2 to 4:2.1.8 are daily: each day the layer's mobile
# water M mixes with the day's percolation w and carries 1 - exp(-w / M) of
# its nitrate away. A season of daily percolation, mostly in the wet months.
.leach_daily_percolation <- function() {
  c(rep(0, 150), rep(4, 60), rep(0.5, 90), rep(1.5, 65))
}

testthat::test_that("swat_mixing is the daily SWAT equation on a pool present before drainage", {
  # A pool with no new input loses exp(-w / M) of itself each day; the daily
  # losses compound to the annual form on the season's total percolation.
  daily <- .leach_daily_percolation()
  mobile <- 0.5 * 0.45 * 1000
  kept <- purrr::reduce(daily, \(pool, w) pool * exp(-w / mobile), .init = 1)
  testthat::expect_equal(
    whep:::.leaching_f_swat(sum(daily), 0.45, 100),
    1 - kept,
    tolerance = 1e-12
  )
})

testthat::test_that("swat_uniform is the daily SWAT equation on input arriving with the drainage", {
  # Nitrate supplied in proportion to each day's percolation (1 / D per mm)
  # mixes as it arrives. Integrated exactly within each day, the pool ends
  # the day at p exp(-w / M) + (w / D) (M / w) (1 - exp(-w / M)), whatever
  # the daily split; the season's leached share is the annual form
  # 1 - (1 - exp(-D / M)) / (D / M).
  daily <- .leach_daily_percolation()
  total <- sum(daily)
  mobile <- 0.5 * 0.45 * 1000
  day <- function(pool, w) {
    if (w == 0) {
      return(pool)
    }
    pool * exp(-w / mobile) + (mobile / total) * (1 - exp(-w / mobile))
  }
  kept <- purrr::reduce(daily, day, .init = 0)
  f <- whep:::.leaching_f_swat_uniform(total, 0.45, 100)
  testthat::expect_equal(f, 1 - kept, tolerance = 1e-12)
  ratio <- total / mobile
  testthat::expect_equal(f, 1 - (1 - exp(-ratio)) / ratio, tolerance = 1e-12)
  # Below the pulse form, and both vanish without drainage.
  testthat::expect_lt(f, whep:::.leaching_f_swat(total, 0.45, 100))
  testthat::expect_identical(
    whep:::.leaching_f_swat_uniform(c(0, -0.05), 0.45, 100),
    c(0, 0)
  )
  # A vanishing drainage leaches a vanishing share, without 0 / 0.
  testthat::expect_lt(whep:::.leaching_f_swat_uniform(1e-9, 0.45, 100), 1e-11)
})

testthat::test_that("swat_uniform leaches the surplus uniformly and the pool as a pulse", {
  # D = 600 mm (High class, d = 0.12), red = 0.35, a_cn = 0. From a zero
  # pool only the year's surplus moves: S (1 - d) f_u (1 - red).
  x <- .leach_rows()
  f_u <- whep:::.leaching_f_swat_uniform(600, 0.45, 100)
  out <- whep::calculate_n_leaching(
    x,
    drainage_mm = 600,
    transport = "swat_uniform",
    initial_pool = "zero"
  )
  testthat::expect_equal(out$retained_carried_in_n_t, 0)
  testthat::expect_equal(
    out$no3_n_t,
    100 * 0.88 * f_u * 0.65,
    tolerance = 1e-12
  )
  testthat::expect_equal(out$retained_profile_n_t, 100 * 0.88 * (1 - f_u))
  testthat::expect_equal(
    out$method_leaching,
    "meisinger_drainage;swat_uniform;none_retention;initial_pool_zero"
  )
  .expect_leaching_closes(out)
  # The steady state of the two transports: the pool is fed by the
  # surplus's unleached share and drained as a pulse,
  # C = S (1 - d)(1 - f_u) / (1 - (1 - d)(1 - f)), and the row retains it.
  steady <- whep::calculate_n_leaching(
    x,
    drainage_mm = 600,
    transport = "swat_uniform"
  )
  f <- .leach_f_swat_600()
  pool <- 100 * 0.88 * (1 - f_u) / (1 - 0.88 * (1 - f))
  testthat::expect_equal(
    steady$retained_carried_in_n_t,
    pool,
    tolerance = 1e-12
  )
  testthat::expect_equal(steady$retained_profile_n_t, pool, tolerance = 1e-12)
  testthat::expect_equal(
    steady$no3_n_t,
    (100 * f_u + pool * f) * 0.88 * 0.65,
    tolerance = 1e-12
  )
  .expect_leaching_closes(steady)
})

testthat::test_that("unlimited transport is the Meisinger cascade without a root-zone limit", {
  # Every drained row loses all its available nitrate: no3 = S (1 - d)
  # (1 - red) and nothing is retained, the cascade before transport.
  x <- .leach_rows(2L, n_surplus_t = c(100, 40))
  out <- whep::calculate_n_leaching(
    x,
    drainage_mm = c(600, 0),
    transport = "unlimited"
  )
  testthat::expect_equal(out$no3_n_t[1], 100 * 0.88 * 0.65, tolerance = 1e-12)
  testthat::expect_equal(out$retained_profile_n_t[1], 0)
  testthat::expect_equal(out$retained_carried_in_n_t[1], 0)
  testthat::expect_equal(
    out$method_leaching[1],
    "meisinger_drainage;unlimited;none_retention;initial_pool_steady_state"
  )
  # Without drainage nothing moves, whatever the transport.
  testthat::expect_equal(out$no3_n_t[2], 0)
  testthat::expect_equal(out$retained_profile_n_t[2], 20, tolerance = 1e-12)
  .expect_leaching_closes(out)
})

testthat::test_that("a zero initial pool starts every key empty and says so", {
  x <- .leach_rows()
  out <- whep::calculate_n_leaching(x, drainage_mm = 600, initial_pool = "zero")
  f <- .leach_f_swat_600()
  testthat::expect_equal(out$retained_carried_in_n_t, 0)
  testthat::expect_equal(out$no3_n_t, 100 * 0.88 * f * 0.65, tolerance = 1e-12)
  testthat::expect_equal(
    out$method_leaching,
    "meisinger_drainage;swat_mixing;none_retention;initial_pool_zero"
  )
  .expect_leaching_closes(out)
  # Later years of a key still carry their pool.
  three <- .leach_rows(
    2L,
    cell = "a",
    year = c(2001L, 2002L)
  )
  run <- whep::calculate_n_leaching(
    three,
    drainage_mm = 600,
    initial_pool = "zero",
    carry_over_by = "cell"
  )
  testthat::expect_equal(run$retained_carried_in_n_t[1], 0)
  testthat::expect_equal(
    run$retained_carried_in_n_t[2],
    run$retained_profile_n_t[1]
  )
  testthat::expect_match(run$method_leaching[2], "carried_pool")
  testthat::expect_error(
    whep::calculate_n_leaching(x, drainage_mm = 600, initial_pool = "spun"),
    class = "rlang_error"
  )
})

testthat::test_that("the composition identity holds for every transport", {
  x <- .leach_rows(4L, n_surplus_t = c(100, 0, 37.5, 250))
  drainage <- c(600, 0.05, 2500, 40)
  for (transport in c("swat_mixing", "swat_uniform", "burns", "unlimited")) {
    out <- whep::calculate_n_leaching(
      x,
      drainage_mm = drainage,
      transport = transport
    )
    .expect_leaching_closes(out)
  }
})

testthat::test_that("a key whose first year does not drain starts its vadose store at zero", {
  # D = 0 falls in the None class, which takes the Very_low share 0.5 under
  # the default retention: half the surplus denitrifies, half is retained,
  # nothing leaches.
  out <- whep::calculate_n_leaching(.leach_rows(), drainage_mm = 0)
  testthat::expect_equal(out$retained_carried_in_n_t, 0)
  testthat::expect_equal(out$no3_n_t, 0)
  testthat::expect_equal(out$denitrification_n_t, 50, tolerance = 1e-12)
  testthat::expect_equal(out$retained_profile_n_t, 50, tolerance = 1e-12)
  testthat::expect_equal(
    out$method_leaching,
    paste0(
      "meisinger_drainage;swat_mixing;none_retention;initial_vadose_zero;",
      "vadose_storage"
    )
  )
})

# Key "a" drains, then does not, then drains again; key "b" is absent from
# 2002. Rows are given out of year order on purpose.
.leach_three_years <- function() {
  .leach_rows(
    5L,
    cell = c("a", "b", "a", "a", "b"),
    year = c(2003L, 2001L, 2001L, 2002L, 2003L),
    n_surplus_t = c(80, 100, 100, 60, 40),
    drainage_mm = c(600, 600, 600, 0, 600)
  )
}

testthat::test_that("carried nitrate is held through a dry year and re-enters the next drained one", {
  x <- .leach_three_years()
  out <- whep::calculate_n_leaching(
    x,
    drainage_mm = "drainage_mm",
    carry_over_by = "cell"
  )
  .expect_leaching_closes(out)
  a <- out[out$cell == "a", ]
  a <- a[order(a$year), ]
  f <- .leach_f_swat_600()
  r <- 0.88 * (1 - f)
  pool_2001 <- 100 * r / (1 - r)
  testthat::expect_equal(a$retained_carried_in_n_t[1], pool_2001)
  # 2002 does not drain: the pool carried in is neither leached nor
  # denitrified; only the year's own surplus meets the Very_low share 0.5.
  testthat::expect_equal(
    a$retained_carried_in_n_t[2],
    a$retained_profile_n_t[1]
  )
  testthat::expect_equal(a$no3_n_t[2], 0)
  testthat::expect_equal(a$denitrification_n_t[2], 60 * 0.5, tolerance = 1e-12)
  testthat::expect_equal(
    a$retained_profile_n_t[2],
    a$retained_carried_in_n_t[2] + 60 * 0.5,
    tolerance = 1e-12
  )
  # 2003 drains: the stored pool re-enters the cascade with the year's
  # surplus.
  c_in <- a$retained_profile_n_t[2]
  testthat::expect_equal(a$retained_carried_in_n_t[3], c_in)
  testthat::expect_equal(
    a$no3_n_t[3],
    (80 + c_in) * 0.88 * f * 0.65,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    a$retained_profile_n_t[3],
    (80 + c_in) * 0.88 * (1 - f),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    a$method_leaching,
    c(
      "meisinger_drainage;swat_mixing;none_retention;initial_pool_steady_state",
      paste0(
        "meisinger_drainage;swat_mixing;none_retention;carried_pool;",
        "vadose_storage"
      ),
      "meisinger_drainage;swat_mixing;none_retention;carried_pool"
    )
  )
})

testthat::test_that("a key absent from a year keeps its pool and is stamped", {
  out <- whep::calculate_n_leaching(
    .leach_three_years(),
    drainage_mm = "drainage_mm",
    carry_over_by = "cell"
  )
  b <- out[out$cell == "b", ]
  b <- b[order(b$year), ]
  # The 2001 pool waits through 2002 on its own key and re-enters in 2003.
  testthat::expect_equal(
    b$retained_carried_in_n_t[2],
    b$retained_profile_n_t[1]
  )
  testthat::expect_equal(
    b$method_leaching,
    c(
      paste0(
        "meisinger_drainage;swat_mixing;none_retention;",
        "initial_pool_steady_state;pool_held_absent_key"
      ),
      "meisinger_drainage;swat_mixing;none_retention;carried_pool"
    )
  )
  # Nothing vanishes over the run: the surplus is the leached and denitrified
  # nitrogen plus the final pools minus the initial ones.
  first <- out |> dplyr::slice_min(.data$year, by = "cell")
  last <- out |> dplyr::slice_max(.data$year, by = "cell")
  testthat::expect_equal(
    sum(out$n_surplus_t),
    sum(out$no3_n_t) +
      sum(out$denitrification_n_t) +
      sum(last$retained_profile_n_t) -
      sum(first$retained_carried_in_n_t),
    tolerance = 1e-12
  )
})

testthat::test_that("the order of the rows does not change the carry-over", {
  x <- .leach_three_years()
  out <- whep::calculate_n_leaching(
    x,
    drainage_mm = "drainage_mm",
    carry_over_by = "cell"
  )
  reversed <- whep::calculate_n_leaching(
    x[rev(seq_len(nrow(x))), ],
    drainage_mm = "drainage_mm",
    carry_over_by = "cell"
  )
  testthat::expect_equal(reversed[rev(seq_len(nrow(x))), ], out)
})

testthat::test_that("none_class prices the None drainage class both ways", {
  # D = 0.05 mm lies in the None class (-0.1 < D < 0.1). Retention takes the
  # Very_low share 0.5; waterlogged keeps the table's literal d = 1.
  x <- .leach_rows()
  retention <- whep::calculate_n_leaching(x, drainage_mm = 0.05)
  f <- 1 - exp(-0.05 / 225)
  r <- 0.5 * (1 - f)
  pool <- 100 * r / (1 - r)
  testthat::expect_equal(
    retention$no3_n_t,
    (100 + pool) * 0.5 * f * 0.65,
    tolerance = 1e-12
  )
  testthat::expect_gt(retention$no3_n_t, 0)
  waterlogged <- whep::calculate_n_leaching(
    x,
    drainage_mm = 0.05,
    none_class = "waterlogged"
  )
  testthat::expect_equal(waterlogged$no3_n_t, 0)
  testthat::expect_equal(waterlogged$retained_profile_n_t, 0)
  testthat::expect_equal(waterlogged$denitrification_n_t, 100)
  testthat::expect_equal(
    waterlogged$method_leaching,
    "meisinger_drainage;swat_mixing;none_waterlogged;initial_pool_steady_state"
  )
})

testthat::test_that("calculate_n_leaching(meisinger_drainage) resolves near-zero drainage to full denitrification for MED and ATL when waterlogged", {
  # Regression for the Meisinger join fan-out: a cell with drainage in the
  # "None" bin (-0.1 < S < 0.1) under the literal waterlogged table must
  # resolve to denit_share = 1 (whole surplus denitrified) for BOTH climates.
  # The table's "None" rows all carry climate_cat = "Semiarid", so the join
  # must key on climate (MED/ATL), not on a derived Semiarid/Humid
  # climate_cat: keying on the latter fans a MED cell onto two rows (crash)
  # and leaves an ATL cell unmatched (abort).
  x <- .leach_rows(2L, climate = c("MED", "ATL"))
  out <- whep::calculate_n_leaching(
    x,
    drainage_mm = c(0.05, 0.05),
    none_class = "waterlogged"
  )
  testthat::expect_equal(out$no3_n_t, c(0, 0), tolerance = 1e-9)
  testthat::expect_equal(out$denitrification_n_t, c(100, 100), tolerance = 1e-9)
  testthat::expect_equal(out$n2o_indirect_no3_n_t, c(0, 0), tolerance = 1e-9)
})

testthat::test_that("drainage above 3,000 mm falls in the open top bin", {
  # Very_high is 1000 < D < 3000 in drainage_ranges; above it the share is
  # still Very_high's (0.08), instead of an unmatched-row abort.
  x <- .leach_rows(3L)
  d <- whep:::.leaching_denit_share(
    x,
    rep("Manure", 3),
    c(2000, 3000, 5000),
    "retention"
  )
  very_high <- whep::meisinger_denitrification |>
    dplyr::filter(
      .data$fert_cat == "Manure",
      .data$tillage == "Not_specified",
      .data$som_content == "High",
      .data$drainage_rate == "Very_high",
      .data$climate == "MED"
    ) |>
    dplyr::pull("denit_share")
  testthat::expect_equal(very_high, 0.08)
  testthat::expect_equal(d, rep(0.08, 3))
  out <- whep::calculate_n_leaching(x, drainage_mm = c(2000, 3000, 5000))
  .expect_leaching_closes(out)
})

testthat::test_that("calculate_n_leaching(meisinger_drainage) drops a value exactly on a shared drainage edge", {
  # S = 1000 is the shared High/Very_high edge; strictly-open bins match
  # neither, so the row is unmatched and aborts.
  testthat::expect_error(
    whep::calculate_n_leaching(.leach_rows(), drainage_mm = 1000)
  )
})

testthat::test_that("a missing leaching driver aborts with a condition class", {
  x <- .leach_rows()
  for (col in c("root_depth_cm", "soil_porosity")) {
    err <- testthat::expect_error(
      whep::calculate_n_leaching(x[setdiff(names(x), col)], drainage_mm = 600),
      class = "whep_missing_leaching_driver"
    )
    testthat::expect_s3_class(err, "whep_absent_input")
    testthat::expect_match(conditionMessage(err), col, fixed = TRUE)
  }
  # Each transport requires only the columns it reads.
  testthat::expect_error(
    whep::calculate_n_leaching(
      x[setdiff(names(x), "soil_field_capacity")],
      drainage_mm = 600,
      transport = "burns"
    ),
    class = "whep_missing_leaching_driver"
  )
  testthat::expect_no_error(
    whep::calculate_n_leaching(
      x[setdiff(names(x), "soil_field_capacity")],
      drainage_mm = 600
    )
  )
  # A missing value is as absent as a missing column, and so is drainage.
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::mutate(x, root_depth_cm = NA_real_),
      drainage_mm = 600
    ),
    class = "whep_missing_leaching_driver"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x, drainage_mm = NA_real_),
    class = "whep_missing_leaching_driver"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x),
    class = "whep_missing_leaching_driver"
  )
})

testthat::test_that("an impossible soil or drainage value aborts", {
  x <- .leach_rows()
  bad <- list(
    dplyr::mutate(x, root_depth_cm = 0),
    dplyr::mutate(x, soil_porosity = 1.2),
    dplyr::mutate(x, soil_porosity = 0)
  )
  for (row in bad) {
    testthat::expect_error(
      whep::calculate_n_leaching(row, drainage_mm = 600),
      class = "whep_leaching_driver_value"
    )
  }
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::mutate(x, soil_field_capacity = -0.1),
      drainage_mm = 600,
      transport = "burns"
    ),
    class = "whep_leaching_driver_value"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x, drainage_mm = -5),
    class = "whep_leaching_driver_value"
  )
})

testthat::test_that("a carry-over key must be present and unique per year", {
  x <- .leach_three_years()
  testthat::expect_error(
    whep::calculate_n_leaching(
      x,
      drainage_mm = "drainage_mm",
      carry_over_by = "plot"
    ),
    class = "whep_leaching_carry_key"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::select(x, -"year"),
      drainage_mm = "drainage_mm",
      carry_over_by = "cell"
    ),
    class = "whep_leaching_carry_key"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::bind_rows(x, x[1, ]),
      drainage_mm = "drainage_mm",
      carry_over_by = "cell"
    ),
    class = "whep_leaching_carry_key"
  )
})

testthat::test_that("calculate_n_leaching(meisinger_drainage) aborts on No_tillage for synthetic rows", {
  x <- .leach_rows(fert_type = "Synthetic", tillage = "No_tillage")
  testthat::expect_error(
    whep::calculate_n_leaching(x, drainage_mm = 600),
    "No_tillage"
  )
})

testthat::test_that("calculate_n_leaching(meisinger_drainage) aborts on an unmapped fert_type", {
  # "Recycling" is a real fert_type elsewhere in this file's aguilera join
  # but has no row in subsoil_no3_reduction, so it must abort rather than
  # silently propagate NA through no3_n_t/denitrification_n_t.
  x <- .leach_rows(fert_type = "Recycling", som_share = 0.03)
  testthat::expect_error(
    whep::calculate_n_leaching(x, drainage_mm = 600),
    "subsoil_no3_reduction"
  )
})

testthat::test_that("calculate_n_leaching(meisinger_drainage) aborts on an out-of-range som_share", {
  x <- .leach_rows(
    fert_type = "Synthetic",
    tillage = "Tillage",
    som_share = -0.01
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x, drainage_mm = 600),
    "meisinger_denitrification"
  )
})

testthat::test_that("calculate_n_leaching(method = \"ipcc_fracleach\") applies FracLEACH-(H) by wet/dry class", {
  # Section 11.2.2.2, p. 11.25: FracLEACH-(H) 0.24 in wet climates and in
  # dry climates under irrigation other than drip (all irrigation counts as
  # non-drip), zero in dry climates otherwise. EF5 0.011 (Table 11.3).
  # Eq. 11.10 applies it to the N added (100 t), not the surplus (60 t).
  x <- tibble::tribble(
    ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime, ~water_regime,
    60, 100, "wet", "rainfed",
    60, 100, "wet", "irrigated",
    60, 100, "dry", "irrigated",
    60, 100, "dry", "rainfed"
  )
  out <- whep::calculate_n_leaching(x, method = "ipcc_fracleach")

  testthat::expect_equal(out$no3_n_t, c(24, 24, 24, 0), tolerance = 1e-12)
  # Dry rainfed land leaches nothing, and its surplus is not estimated to
  # denitrify either: it is booked as retained in the profile.
  testthat::expect_equal(
    out$denitrification_n_t,
    c(36, 36, 36, 0),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$retained_profile_n_t,
    c(0, 0, 0, 60),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    out$n_surplus_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$n2o_indirect_no3_n_t,
    c(24, 24, 24, 0) * 0.011,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$method_leaching,
    c(
      "ipcc_fracleach_wet",
      "ipcc_fracleach_wet",
      "ipcc_fracleach_dry_irrigated",
      "ipcc_fracleach_dry_rainfed_retained"
    )
  )
})

testthat::test_that("ipcc_fracleach caps leaching at the surplus and says so", {
  x <- tibble::tribble(
    ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime, ~water_regime,
    10, 100, "wet", "rainfed",
    0, 50, "dry", "irrigated",
    30, 100, "wet", "rainfed",
    5, 100, "dry", "rainfed"
  )
  out <- whep::calculate_n_leaching(x, method = "ipcc_fracleach")

  testthat::expect_equal(out$no3_n_t, c(10, 0, 24, 0), tolerance = 1e-12)
  testthat::expect_true(all(out$denitrification_n_t >= 0))
  testthat::expect_equal(
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    out$n_surplus_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$method_leaching,
    c(
      "ipcc_fracleach_wet_capped_surplus",
      "ipcc_fracleach_dry_irrigated_capped_surplus",
      "ipcc_fracleach_wet",
      "ipcc_fracleach_dry_rainfed_retained"
    )
  )
})

testthat::test_that("ipcc_fracleach refuses to run without the N added", {
  x <- tibble::tribble(~n_surplus_t, ~moisture_regime, 100, "wet")
  testthat::expect_error(
    whep::calculate_n_leaching(x, method = "ipcc_fracleach"),
    class = "whep_missing_n_added"
  )
  # Read as zero, a missing N added leaches nothing and the partition still
  # closes (100 = 0 leached + 100 denitrified), so the identity cannot see it.
  vacuous <- tibble::tribble(
    ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime,
    100, 0, "wet"
  ) |>
    whep::calculate_n_leaching(method = "ipcc_fracleach")
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      vacuous$no3_n_t + vacuous$denitrification_n_t,
      vacuous$n_surplus_t
    )),
    guard = whep::calculate_n_leaching(
      tibble::tribble(
        ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime,
        100, NA_real_, "wet"
      ),
      method = "ipcc_fracleach"
    )
  )
})

testthat::test_that("fracleach_surplus keeps the surplus basis selectable", {
  x <- tibble::tribble(
    ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime, ~water_regime,
    100, 500, "wet", "rainfed",
    100, 500, "dry", "rainfed"
  )
  out <- whep::calculate_n_leaching(x, method = "fracleach_surplus")

  testthat::expect_equal(out$no3_n_t, c(24, 0), tolerance = 1e-12)
  testthat::expect_equal(out$denitrification_n_t, c(76, 0), tolerance = 1e-12)
  testthat::expect_equal(out$retained_profile_n_t, c(0, 100), tolerance = 1e-12)
  testthat::expect_equal(
    out$method_leaching,
    c("fracleach_surplus_wet", "fracleach_surplus_dry_rainfed_retained")
  )
  # The surplus basis needs no N added.
  testthat::expect_no_error(whep::calculate_n_leaching(
    dplyr::select(x, -"n_input_for_n2o_t"),
    method = "fracleach_surplus"
  ))
})

testthat::test_that("ipcc_fracleach needs no water regime on wet rows", {
  x <- tibble::tribble(
    ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime,
    100, 100, "wet"
  )
  out <- whep::calculate_n_leaching(x, method = "ipcc_fracleach")
  testthat::expect_equal(out$no3_n_t, 24, tolerance = 1e-12)
})

testthat::test_that("ipcc_fracleach refuses a dry row whose water regime is unknown", {
  # Dry irrigated and dry rainfed land leach 0.24 and 0 of their surplus, so
  # a dry row without a water regime has no defensible fraction.
  x <- tibble::tribble(~n_surplus_t, ~moisture_regime, 100, "dry")
  err <- testthat::expect_error(
    whep::calculate_n_leaching(x, method = "ipcc_fracleach"),
    class = "whep_missing_water_regime"
  )
  testthat::expect_s3_class(err, "whep_absent_input")
  x_na <- tibble::tribble(
    ~n_surplus_t, ~moisture_regime, ~water_regime,
    100, "dry", NA,
    100, "wet", NA
  )
  err_na <- testthat::expect_error(
    whep::calculate_n_leaching(x_na, method = "ipcc_fracleach"),
    class = "whep_water_regime_value"
  )
  testthat::expect_match(cli::ansi_strip(conditionMessage(err_na)), "1 dry")
})

testthat::test_that("ipcc_fracleach refuses an absent or incomplete moisture regime", {
  x <- tibble::tribble(~n_surplus_t, 100)
  testthat::expect_error(
    whep::calculate_n_leaching(x, method = "ipcc_fracleach"),
    class = "whep_missing_moisture_regime"
  )
  x_na <- tibble::tribble(~n_surplus_t, ~moisture_regime, 100, NA)
  testthat::expect_error(
    whep::calculate_n_leaching(x_na, method = "ipcc_fracleach"),
    class = "whep_moisture_regime_na"
  )
})

testthat::test_that("calculate_n_leaching example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::calculate_n_leaching(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c(
      "n_surplus_t",
      "no3_n_t",
      "denitrification_n_t",
      "retained_profile_n_t",
      "n2o_indirect_no3_n_t",
      "method_leaching"
    )
  )
  inputs <- dplyr::select(
    out,
    "n_surplus_t",
    "moisture_regime",
    "n_input_for_n2o_t"
  )
  testthat::expect_equal(
    whep::calculate_n_leaching(inputs, method = "ipcc_fracleach"),
    out
  )
})

# ---- calculate_n_leaching(method = "image_gnm") --------------------------

# IMAGE-GNM rows (Beusen et al. 2015, eqs. 10-14 and Table 2): a loam (field
# capacity 0.29 and wilting point 0.14, the loam row of
# soil_hydraulic_by_texture) at 15 degC with a total runoff of 100 mm/yr, so
# the top 1 m holds tawc = 0.15 x 1,000 = 150 mm and T_r = 150 / 100 =
# 1.5 yr, with f_K(15 degC) = 0.216327. Medium texture (f_text 0.1),
# moderately well drained (f_drain 0.1) and 2% organic carbon (f_soc 0.1). A
# surface runoff fraction of 0 runs no nitrogen off (eq. 9) and leaves the
# whole runoff as excess water (eq. 5, q_eff = q_tot), so the leaching tests
# below read eqs. 10-14 alone; 100 ha on a flat cell erode a little soil,
# which eq. 10 does not take from the budget.
.gnm_rows <- function(n = 1L, ...) {
  base <- tibble::tibble(
    n_surplus_t = 100,
    n_input_std_t = 150,
    nh3_n_t = 10,
    area_ha = 100,
    runoff_mm = 100,
    surface_runoff_fraction = 0,
    slope_m_per_km = 0,
    land_use = "Cropland",
    temp_c_annual_mean = 15,
    soil_field_capacity = 0.29,
    soil_wilting_point = 0.14,
    soil_texture_class = "medium",
    soil_drainage_class = "moderately_well_drained",
    soil_organic_carbon_pct = 2
  )
  dplyr::mutate(base[rep(1L, n), ], ...)
}

.gnm_f_k <- function(temp_c) {
  7.94e12 * exp(-74830 / (8.3144 * (temp_c + 273.15)))
}

# Every image_gnm row closes eq. 10: the budget less surface runoff is leached
# or denitrified, and nothing is carried (IMAGE-GNM has no pool). Surface
# runoff is a share of the inputs (eq. 9), so it can exceed the surplus; the
# budget left is then 0, as in the authors' code, and the row books the
# larger of the two. On grassland and natural land with a total runoff below
# 3 mm/yr (n_nowater.py) the surplus is held as inactive N in
# retained_profile_n_t instead, nothing leaches or denitrifies, and the
# grassland runoff, a share of the N the grass took up, is booked beside it.
.expect_gnm_closes <- function(out) {
  nowater <- grepl("nowater_inactive_n", out$method_leaching, fixed = TRUE)
  booked <- out$surface_runoff_n_t +
    out$no3_n_t +
    out$denitrification_n_t +
    out$retained_profile_n_t
  testthat::expect_equal(
    booked,
    dplyr::if_else(
      nowater,
      pmax(out$n_surplus_t, 0) + out$surface_runoff_n_t,
      pmax(out$n_surplus_t, out$surface_runoff_n_t)
    ),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out$retained_profile_n_t,
    dplyr::if_else(nowater, pmax(out$n_surplus_t, 0), 0)
  )
  testthat::expect_true(all(out$no3_n_t[nowater] == 0))
  testthat::expect_true(all(out$denitrification_n_t[nowater] == 0))
  testthat::expect_identical(out$retained_carried_in_n_t, rep(0, nrow(out)))
  testthat::expect_true(all(out$no3_n_t >= 0 & out$denitrification_n_t >= 0))
}

testthat::test_that("image_gnm follows eq. 11 by hand on a loam at 15 degC", {
  f_k <- .gnm_f_k(15)
  testthat::expect_equal(f_k, 0.216327, tolerance = 1e-5)
  x <- .gnm_rows(3L, land_use = c("Cropland", "Grassland", "Natural"))
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  # Cropland: T_r = min(1, 1.5) = 1 and f_landuse = 1. Grassland and natural
  # vegetation: T_r = 1.5 yr and f_landuse = 0.36.
  crop <- 1 - min(f_k * 1 + 0.1 + 0.1 + 0.1, 1)
  grass <- (1 - min(f_k * 1.5 + 0.1 + 0.1 + 0.1, 1)) * 0.36
  testthat::expect_equal(
    out$no3_n_t,
    100 * c(crop, grass, grass),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$no3_n_t,
    c(48.3673, 13.5183, 13.5183),
    tolerance = 1e-5
  )
  testthat::expect_equal(
    out$denitrification_n_t,
    100 - out$no3_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(out$n2o_indirect_no3_n_t, out$no3_n_t * 0.011)
  testthat::expect_identical(
    out$method_leaching,
    c(
      "image_gnm;tawc_top_1m;crop_residence_cap_1yr",
      "image_gnm;tawc_top_1m",
      "image_gnm;tawc_top_1m"
    )
  )
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm splits the total runoff by eq. 5 into q_eff", {
  # Eq. 5 as the authors' code computes it (n_soil_denitrification.py lines
  # 356, 376 and 399): q_eff = (1 - f_qsro(landuse) f_qsro) q_tot, with
  # f_qsro(landuse) 1, 0.25 and 0.125 on crops, grassland and natural
  # vegetation. f_qsro 0.4 and q_tot 300 mm leave 180, 270 and 285 mm, so
  # T_r = 150 / q_eff is 0.833, 0.556 and 0.526 yr, all below the cropland
  # cap. Eq. 9 runs off 0.3 x f_qsro(landuse) x 0.4 of 140 t (crops,
  # grassland) and of the 100 t surplus (natural): 16.8, 4.2 and 1.5 t.
  f_k <- .gnm_f_k(15)
  x <- .gnm_rows(
    3L,
    land_use = c("Cropland", "Grassland", "Natural"),
    surface_runoff_fraction = 0.4,
    runoff_mm = 300
  )
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  q_eff <- c(180, 270, 285)
  f_leach <- (1 - (f_k * 150 / q_eff + 0.3)) * c(1, 0.36, 0.36)
  testthat::expect_equal(
    out$surface_runoff_n_t,
    c(16.8, 4.2, 1.5),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$no3_n_t,
    (100 - c(16.8, 4.2, 1.5)) * f_leach,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$no3_n_t,
    c(43.2413410772, 19.9967782938, 20.7846585622),
    tolerance = 1e-10
  )
  # The whole runoff as q_eff (300 mm, T_r 0.5 yr) would leach more: the
  # part surface runoff carries off never enters the root zone.
  whole <- (1 - (f_k * 0.5 + 0.3)) * c(1, 0.36, 0.36)
  testthat::expect_true(all(out$no3_n_t < (100 - c(16.8, 4.2, 1.5)) * whole))
  testthat::expect_identical(
    out$method_leaching,
    rep("image_gnm;tawc_top_1m", 3)
  )
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm does not read drainage_mm", {
  # Eq. 14's water flow is the eq. 5 split of the total runoff; nothing else
  # in the method reads the deep seepage.
  x <- .gnm_rows(2L, land_use = c("Cropland", "Grassland"))
  bare <- whep::calculate_n_leaching(x, method = "image_gnm")
  testthat::expect_identical(
    whep::calculate_n_leaching(x, drainage_mm = 5, method = "image_gnm"),
    bare
  )
  from_column <- whep::calculate_n_leaching(
    dplyr::mutate(x, drainage_mm = c(0, 5000)),
    drainage_mm = "drainage_mm",
    method = "image_gnm"
  )
  testthat::expect_identical(dplyr::select(from_column, -"drainage_mm"), bare)
})

testthat::test_that("image_gnm caps the cropland residence time at one year", {
  f_k <- .gnm_f_k(15)
  # 10 mm/yr gives T_r = 15 yr. Cropland takes min(1, 15) = 1; grassland
  # keeps 15 yr, so f_climate = 3.24 saturates MIN(..., 1) and nothing
  # leaches.
  dry <- whep::calculate_n_leaching(
    .gnm_rows(2L, land_use = c("Cropland", "Grassland"), runoff_mm = 10),
    method = "image_gnm"
  )
  capped <- 100 * (1 - (f_k + 0.3))
  testthat::expect_equal(dry$no3_n_t, c(capped, 0), tolerance = 1e-12)
  testthat::expect_equal(dry$denitrification_n_t, c(100 - capped, 100))
  # Any T_r above one year gives the cropland row the same leaching; below
  # it (300 mm/yr, T_r = 0.5 yr) the cap does not bind.
  out <- whep::calculate_n_leaching(
    .gnm_rows(3L, runoff_mm = c(10, 75, 300)),
    method = "image_gnm"
  )
  testthat::expect_equal(
    out$no3_n_t,
    c(capped, capped, 100 * (1 - (f_k * 0.5 + 0.3))),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out$method_leaching,
    c(
      rep("image_gnm;tawc_top_1m;crop_residence_cap_1yr", 2),
      "image_gnm;tawc_top_1m"
    )
  )
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm scales grassland leaching by f_landuse 0.36", {
  # Coarse texture, well drained and 0.5% organic carbon take 0 from Table 2
  # (well drained from the authors' code), and 1,500 mm/yr gives T_r = 0.1 yr,
  # below the cropland cap, so the two rows differ only by f_landuse.
  x <- .gnm_rows(
    2L,
    land_use = c("Cropland", "Grassland"),
    soil_texture_class = "coarse",
    soil_drainage_class = "well_drained",
    soil_organic_carbon_pct = 0.5,
    runoff_mm = 1500
  )
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  f_leach <- 1 - .gnm_f_k(15) * 0.1
  testthat::expect_equal(
    out$no3_n_t,
    100 * f_leach * c(1, 0.36),
    tolerance = 1e-12
  )
  testthat::expect_equal(out$no3_n_t[2] / out$no3_n_t[1], 0.36)
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm reads every Table 2 class and SOC bin", {
  testthat::expect_equal(
    whep:::.gnm_class_factor(
      c("coarse", "medium", "fine", "very_fine", "organic"),
      "texture"
    ),
    c(0, 0.1, 0.2, 0.3, 0)
  )
  testthat::expect_equal(
    whep:::.gnm_class_factor(
      c(
        "excessively_drained",
        "somewhat_excessively_drained",
        "well_drained",
        "moderately_well_drained",
        "imperfectly_drained",
        "poorly_drained",
        "very_poorly_drained"
      ),
      "drainage"
    ),
    c(0, 0, 0, 0.1, 0.2, 0.3, 0.4)
  )
  testthat::expect_equal(
    whep:::.gnm_class_factor(c("Cropland", "Grassland", "Natural"), "land_use"),
    c(1, 0.36, 0.36)
  )
  # Each class holds its lower bound: 1-3% starts at 1, as in the authors'
  # class code.
  testthat::expect_equal(
    whep:::.gnm_soc_factor(c(0, 0.99, 1, 2.99, 3, 5.99, 6, 49.9, 50, 80)),
    c(0, 0, 0.1, 0.1, 0.2, 0.2, 0.3, 0.3, 0.3, 0.3)
  )
})

testthat::test_that("image_gnm takes a 100-year residence time without excess water", {
  # The authors' trzd(): T_r = 100 yr where q_eff is 0 (lines 179-182). On
  # cropland it is then capped at 1 yr (lines 377-378); grassland and natural
  # land with no water never reach eq. 14 (n_nowater.py, tested below).
  out <- whep::calculate_n_leaching(
    .gnm_rows(runoff_mm = 0),
    method = "image_gnm"
  )
  testthat::expect_equal(
    out$no3_n_t,
    100 * (1 - (.gnm_f_k(15) + 0.3)),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out$method_leaching,
    paste0(
      "image_gnm;tawc_top_1m;no_excess_water_residence_100yr;",
      "crop_residence_cap_1yr"
    )
  )
  .expect_gnm_closes(out)
  # q_eff is also 0 where surface runoff takes the whole flow: a cropland
  # f_qsro of 1 leaves (1 - 1 x 1) x 500 = 0 mm in the root zone.
  sealed <- whep::calculate_n_leaching(
    .gnm_rows(runoff_mm = 500, surface_runoff_fraction = 1),
    method = "image_gnm"
  )
  testthat::expect_identical(
    sealed$method_leaching,
    paste0(
      "image_gnm;tawc_top_1m;no_excess_water_residence_100yr;",
      "crop_residence_cap_1yr"
    )
  )
})

testthat::test_that("image_gnm sets a total runoff below 3 mm/yr to 0", {
  # The authors' code moves no water below a net precipitation of 3 mm/yr
  # (n_soil_denitrification.py lines 341-344; minimal_soil_infiltration = 3.0
  # mm/yr, parameters_history_100.ini line 204). A 1 mm tawc makes the cut
  # visible on cropland: at 3 mm, T_r = 1 / 3 yr; at 2.99 mm the flow is 0
  # and T_r = 100 yr, held at 1. A float residue of LPJmL's runoff (-1e-13)
  # is cut to 0 as well; a runoff of exactly 0 needs no cut.
  x <- .gnm_rows(
    4L,
    soil_wilting_point = 0.289,
    runoff_mm = c(3, 2.99, -1e-13, 0)
  )
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  f_k <- .gnm_f_k(15)
  testthat::expect_equal(
    out$no3_n_t,
    100 * c(1 - (f_k / 3 + 0.3), rep(1 - (f_k + 0.3), 3)),
    tolerance = 1e-12
  )
  cut <- "image_gnm;tawc_top_1m;runoff_below_min_infiltration"
  dry <- ";no_excess_water_residence_100yr;crop_residence_cap_1yr"
  testthat::expect_identical(
    out$method_leaching,
    c(
      "image_gnm;tawc_top_1m",
      paste0(cut, dry),
      paste0(cut, dry),
      paste0("image_gnm;tawc_top_1m", dry)
    )
  )
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm holds dry grassland and natural surpluses as inactive N", {
  # The authors' n_nowater.py (lines 31-46, called before surface runoff and
  # denitrification, N-model.py lines 210-214) sets the grassland and natural
  # balances to 0 where the net precipitation is below 3 mm/yr and books
  # them as inactive N; cropland is left alone ("there is always enough
  # water", line 19). Here that N is retained_profile_n_t: nothing leaches or
  # denitrifies. Surface runoff then reads the zeroed balance
  # (n_surface_runoff.py lines 96 and 128): natural land runs off
  # max(0, 0) = 0, and grassland a share of balance + uptake = uptake, the
  # input net of ammonia less the surplus, 140 - 100 = 40 t:
  # 0.3 x 0.25 x 0.5 x 40 = 1.5 t, booked beside the inactive N.
  x <- .gnm_rows(
    4L,
    land_use = c("Cropland", "Grassland", "Natural", "Grassland"),
    surface_runoff_fraction = 0.5,
    runoff_mm = c(2, 2, 2, 3)
  )
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  testthat::expect_equal(
    out$surface_runoff_n_t,
    c(21, 1.5, 0, 0.3 * 0.25 * 0.5 * 140),
    tolerance = 1e-12
  )
  testthat::expect_identical(out$retained_profile_n_t, c(0, 100, 100, 0))
  testthat::expect_identical(out$no3_n_t[2:3], c(0, 0))
  testthat::expect_identical(out$denitrification_n_t[2:3], c(0, 0))
  # Cropland keeps eq. 10: a budget of 100 - 21 = 79 t, T_r held at 1 yr.
  testthat::expect_equal(
    out$no3_n_t[1],
    79 * (1 - (.gnm_f_k(15) + 0.3)),
    tolerance = 1e-12
  )
  # At 3 mm/yr grassland is active again: q_eff = (1 - 0.25 x 0.5) x 3 mm.
  testthat::expect_equal(
    out$no3_n_t[4],
    (100 - 5.25) *
      (1 - min(.gnm_f_k(15) * 150 / (0.875 * 3) + 0.3, 1)) *
      0.36,
    tolerance = 1e-12
  )
  nowater <- "image_gnm;tawc_top_1m;runoff_below_min_infiltration"
  testthat::expect_identical(
    out$method_leaching,
    c(
      paste0(
        nowater,
        ";no_excess_water_residence_100yr;crop_residence_cap_1yr"
      ),
      paste0(nowater, ";nowater_inactive_n"),
      paste0(nowater, ";nowater_inactive_n"),
      "image_gnm;tawc_top_1m"
    )
  )
  .expect_gnm_closes(out)
  # A runoff of exactly 0 is dry without a cut, and a deficit is held as no
  # inactive N: the uptake share still runs off, 0.3 x 0.25 x 0.5 x 145.
  deficit <- whep::calculate_n_leaching(
    .gnm_rows(
      2L,
      land_use = "Grassland",
      n_surplus_t = c(50, -5),
      surface_runoff_fraction = 0.5,
      runoff_mm = 0
    ),
    method = "image_gnm"
  )
  testthat::expect_identical(deficit$retained_profile_n_t, c(50, 0))
  testthat::expect_equal(
    deficit$surface_runoff_n_t,
    0.3 * 0.25 * 0.5 * c(90, 145),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    deficit$method_leaching,
    c(
      "image_gnm;tawc_top_1m;nowater_inactive_n",
      "image_gnm;tawc_top_1m;nowater_inactive_n;negative_surplus_budget_0"
    )
  )
  .expect_gnm_closes(deficit)
})

testthat::test_that("image_gnm caps the temperature effect at one", {
  # f_K reaches 1 near 30 degC. At 35 degC the uncapped 1.64 is held at 1:
  # with T_r = 150 / 300 = 0.5 yr, f_climate = 0.5 and 20 t leach, where the
  # uncapped 0.82 + 0.3 would saturate MIN(..., 1) and leach nothing. At
  # 25 degC f_K = 0.6167 is kept.
  testthat::expect_gt(.gnm_f_k(35), 1)
  out <- whep::calculate_n_leaching(
    .gnm_rows(2L, temp_c_annual_mean = c(35, 25), runoff_mm = 300),
    method = "image_gnm"
  )
  testthat::expect_equal(
    out$no3_n_t,
    c(100 * (1 - (0.5 + 0.3)), 100 * (1 - (.gnm_f_k(25) * 0.5 + 0.3))),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out$method_leaching,
    c("image_gnm;tawc_top_1m;temperature_effect_cap_1", "image_gnm;tawc_top_1m")
  )
})

testthat::test_that("image_gnm leaches only the budget surface runoff leaves (eq. 10)", {
  # Cropland, f_qsro 0.5 and 210 - 10 = 200 t of input net of ammonia:
  # N_sro = 0.3 x 1 x 0.5 x 200 = 30 t (eq. 9), so 70 of the 100 t surplus
  # is the budget of eq. 10. q_eff = 0.5 x 100 = 50 mm, so T_r = 3 yr, held
  # at 1 on cropland.
  out <- whep::calculate_n_leaching(
    .gnm_rows(n_input_std_t = 210, surface_runoff_fraction = 0.5),
    method = "image_gnm"
  )
  testthat::expect_equal(out$surface_runoff_n_t, 30, tolerance = 1e-12)
  f_leach <- 1 - (.gnm_f_k(15) + 0.3)
  testthat::expect_equal(out$no3_n_t, 70 * f_leach, tolerance = 1e-12)
  testthat::expect_equal(
    out$denitrification_n_t,
    70 * (1 - f_leach),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out$method_leaching,
    "image_gnm;tawc_top_1m;crop_residence_cap_1yr"
  )
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm books the runoff when it exceeds the surplus (D66)", {
  # Surface runoff is a share of the input (eq. 9), so on crops and grassland
  # it can exceed the surplus; eq. 10 is then negative. The authors' code
  # sets the budget to 0 (n_surface_runoff.py lines 106 and 122), so nothing
  # leaches or denitrifies and the row books max(surplus, runoff) = runoff.
  # Crops run off 0.3 x 1 x 0.5 x 140 = 21 t and grassland 0.3 x 0.25 x 0.5 x
  # 140 = 5.25 t against a 2 t surplus. Natural vegetation runs off a share of
  # its surplus (line 128), 0.3 x 0.125 x 0.5 x 2 = 0.0375 t, which never
  # exceeds it.
  x <- .gnm_rows(
    3L,
    land_use = c("Cropland", "Grassland", "Natural"),
    n_surplus_t = 2,
    surface_runoff_fraction = 0.5
  )
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  testthat::expect_equal(
    out$surface_runoff_n_t,
    c(21, 5.25, 0.0375),
    tolerance = 1e-12
  )
  testthat::expect_identical(out$no3_n_t[1:2], c(0, 0))
  testthat::expect_identical(out$denitrification_n_t[1:2], c(0, 0))
  booked <- out$surface_runoff_n_t + out$no3_n_t + out$denitrification_n_t
  testthat::expect_equal(booked, c(21, 5.25, 2), tolerance = 1e-12)
  testthat::expect_equal(
    booked,
    pmax(out$n_surplus_t, out$surface_runoff_n_t),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    endsWith(out$method_leaching, ";surface_runoff_exceeds_budget"),
    c(TRUE, TRUE, FALSE)
  )
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm floors a negative surplus at a budget of 0", {
  # A direct caller may pass a deficit. The authors' code floors the balance
  # at 0 (n_surface_runoff.py lines 106, 122 and 136) and runs natural
  # vegetation off max(0, balance) (line 128): nothing leaches or
  # denitrifies, the deficit is booked as no loss, and the row says so.
  # Grassland still runs off its input net of ammonia, 0.3 x 0.25 x 0.5 x
  # 140 = 5.25 t, so it carries both fields.
  x <- .gnm_rows(
    3L,
    land_use = c("Cropland", "Natural", "Grassland"),
    n_surplus_t = -5,
    surface_runoff_fraction = c(0, 0.5, 0.5)
  )
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  testthat::expect_equal(out$surface_runoff_n_t, c(0, 0, 5.25))
  testthat::expect_identical(out$no3_n_t, c(0, 0, 0))
  testthat::expect_identical(out$denitrification_n_t, c(0, 0, 0))
  base <- "image_gnm;tawc_top_1m"
  testthat::expect_identical(
    out$method_leaching,
    c(
      paste0(base, ";crop_residence_cap_1yr;negative_surplus_budget_0"),
      paste0(base, ";negative_surplus_budget_0"),
      paste0(
        base,
        ";negative_surplus_budget_0;surface_runoff_exceeds_budget"
      )
    )
  )
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm computes surface runoff N by eq. 9 on two authors' cells", {
  # f_qsro of two cells of the authors' 0.5-degree layer
  # (water_input/pcrglobwb_100/fQsro.map of the paper's supplement): 5.25E
  # 52.25N, 0.0135612, and 10.25E 46.25N, 0.524785. Eq. 9 (p. 4052):
  # N_sro = f_cal f_qsro(landuse) f_qsro N_inp, with f_cal 0.3 and
  # f_qsro(landuse) 1 on crops and 0.25 on grassland (Table 3, p. 4056).
  # N_inp is the input net of ammonia, 200 - 20 and 80 - 8 t.
  x <- .gnm_rows(
    2L,
    land_use = c("Cropland", "Grassland"),
    surface_runoff_fraction = c(0.0135612, 0.524785),
    n_input_std_t = c(200, 80),
    nh3_n_t = c(20, 8)
  )
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  testthat::expect_equal(
    out$surface_runoff_n_t,
    c(0.3 * 1 * 0.0135612 * 180, 0.3 * 0.25 * 0.524785 * 72),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$surface_runoff_n_t,
    c(0.7323048, 2.833839),
    tolerance = 1e-7
  )
  # The budget of eq. 10 is the surplus less that runoff. Eq. 5 leaves the
  # grassland cell (1 - 0.25 x 0.524785) x 100 = 86.88 mm of excess water,
  # T_r = 1.7265 yr; the cropland cell's T_r is held at 1.
  f_k <- .gnm_f_k(15)
  q_eff_grass <- 100 * (1 - 0.25 * 0.524785)
  f_leach <- c(1 - (f_k + 0.3), (1 - (f_k * 150 / q_eff_grass + 0.3)) * 0.36)
  testthat::expect_equal(f_leach[2], 0.1175433081, tolerance = 1e-9)
  testthat::expect_equal(
    out$no3_n_t,
    (100 - out$surface_runoff_n_t) * f_leach,
    tolerance = 1e-12
  )
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm takes N_inp by land use as the authors' code does", {
  # Natural vegetation runs off a share of its balance, f_qsro(nat) 0.125
  # (n_surface_runoff.py line 128); crops and grassland a share of the input
  # net of ammonia, floored at 0 (lines 96 and 112).
  x <- .gnm_rows(
    3L,
    land_use = c("Natural", "Cropland", "Grassland"),
    n_surplus_t = c(10, 100, 100),
    surface_runoff_fraction = 0.111708,
    n_input_std_t = c(500, 5, 40),
    nh3_n_t = c(0, 8, 4)
  )
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  testthat::expect_equal(
    out$surface_runoff_n_t,
    c(0.3 * 0.125 * 0.111708 * 10, 0, 0.3 * 0.25 * 0.111708 * 36),
    tolerance = 1e-12
  )
  testthat::expect_equal(out$surface_runoff_n_t[1], 0.0418905, tolerance = 1e-9)
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm computes erosion N on each land use (eq. 8)", {
  # The authors' code (n_erosion.py lines 50-55, 88-135): erodibility
  # -1.5 + 17 / (1 + exp(2.3 - 6.1 S / 1000)) times the texture factor
  # (texture_erosion.vat: 1.5 medium, 0.5 coarse), soil loss per km2 of
  # 1151, 99 and 29 t times it on crops, grassland and natural vegetation,
  # and N = topsoil organic carbon x soil loss / C:N (12, 14, 14).
  slope_factor <- function(s) -1.5 + 17 / (1 + exp(2.3 - 6.1 * s / 1000))
  x <- .gnm_rows(
    3L,
    land_use = c("Cropland", "Grassland", "Natural"),
    slope_m_per_km = c(1.2113556, 220.75122, 11.114079),
    soil_texture_class = c("medium", "coarse", "medium"),
    soil_organic_carbon_pct = c(2, 4, 1),
    area_ha = c(1000, 500, 2000)
  )
  out <- whep::calculate_n_leaching(x, method = "image_gnm")
  testthat::expect_equal(
    out$erosion_n_t,
    c(
      slope_factor(1.2113556) * 1.5 * 1151 * 10 * 0.02 / 12,
      slope_factor(220.75122) * 0.5 * 99 * 5 * 0.04 / 14,
      slope_factor(11.114079) * 1.5 * 29 * 20 * 0.01 / 14
    ),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$erosion_n_t,
    c(1.7128436874917512, 2.2836236181895324, 0.09148988379762495),
    tolerance = 1e-12
  )
  # Erosion is the soil's long-term memory (eq. 8), not the year's budget:
  # the authors' code adds it to the river load and never takes it from the
  # balance (N-model.py lines 242-243 and 307), so leaching is unchanged.
  flat <- whep::calculate_n_leaching(
    dplyr::mutate(x, area_ha = 0),
    method = "image_gnm"
  )
  testthat::expect_identical(flat$erosion_n_t, c(0, 0, 0))
  testthat::expect_identical(flat$no3_n_t, out$no3_n_t)
  testthat::expect_identical(flat$denitrification_n_t, out$denitrification_n_t)
  .expect_gnm_closes(out)
})

testthat::test_that("image_gnm reads every erosion texture class", {
  testthat::expect_equal(
    whep:::.gnm_runoff_factor(
      c("coarse", "medium", "fine", "very_fine", "organic"),
      "erosion_texture"
    ),
    c(0.5, 1.5, 1.5, 0.5, 0.5)
  )
  testthat::expect_equal(
    whep:::.gnm_runoff_factor(
      c("Cropland", "Grassland", "Natural"),
      "runoff_land_use"
    ),
    c(1, 0.25, 0.125)
  )
  testthat::expect_error(
    whep:::.gnm_runoff_factor("loam", "erosion_texture"),
    class = "whep_leaching_class_value"
  )
})

testthat::test_that("image_gnm refuses a supplied surface runoff", {
  testthat::expect_error(
    whep::calculate_n_leaching(
      .gnm_rows(surface_runoff_n_t = 5),
      method = "image_gnm"
    ),
    class = "whep_gnm_runoff_supplied"
  )
})

testthat::test_that("image_gnm keeps no pool across years", {
  x <- .gnm_rows(3L, year = 2000:2002, key = "a", runoff_mm = c(100, 0, 100))
  threaded <- whep::calculate_n_leaching(
    x,
    method = "image_gnm",
    carry_over_by = "key"
  )
  single <- whep::calculate_n_leaching(x, method = "image_gnm")
  testthat::expect_identical(threaded, single)
  testthat::expect_equal(threaded$no3_n_t[1], threaded$no3_n_t[3])
  .expect_gnm_closes(threaded)
})

testthat::test_that("image_gnm aborts on an absent or missing driver", {
  x <- .gnm_rows()
  needed <- c(
    "n_input_std_t",
    "nh3_n_t",
    "area_ha",
    "runoff_mm",
    "surface_runoff_fraction",
    "slope_m_per_km",
    "land_use",
    "temp_c_annual_mean",
    "soil_field_capacity",
    "soil_wilting_point",
    "soil_texture_class",
    "soil_drainage_class",
    "soil_organic_carbon_pct"
  )
  for (col in needed) {
    err <- testthat::expect_error(
      whep::calculate_n_leaching(
        x[setdiff(names(x), col)],
        method = "image_gnm"
      ),
      class = "whep_missing_leaching_driver"
    )
    testthat::expect_s3_class(err, "whep_absent_input")
    testthat::expect_match(conditionMessage(err), col, fixed = TRUE)
  }
  for (col in c("soil_wilting_point", "runoff_mm")) {
    err <- testthat::expect_error(
      whep::calculate_n_leaching(
        dplyr::mutate(x, "{col}" := NA_real_),
        method = "image_gnm"
      ),
      class = "whep_missing_leaching_driver"
    )
    testthat::expect_s3_class(err, "whep_absent_input")
    testthat::expect_match(conditionMessage(err), col, fixed = TRUE)
  }
})

testthat::test_that("image_gnm aborts on an impossible driver value", {
  x <- .gnm_rows()
  bad <- list(
    dplyr::mutate(x, soil_wilting_point = 0.29),
    dplyr::mutate(x, soil_wilting_point = 0),
    dplyr::mutate(x, soil_field_capacity = 1.2),
    dplyr::mutate(x, soil_organic_carbon_pct = -1),
    dplyr::mutate(x, temp_c_annual_mean = Inf),
    dplyr::mutate(x, surface_runoff_fraction = -0.1),
    dplyr::mutate(x, surface_runoff_fraction = 1.2),
    dplyr::mutate(x, slope_m_per_km = -1),
    dplyr::mutate(x, area_ha = -1),
    dplyr::mutate(x, n_input_std_t = -1),
    dplyr::mutate(x, nh3_n_t = -1),
    dplyr::mutate(x, runoff_mm = -0.1),
    dplyr::mutate(x, runoff_mm = Inf)
  )
  for (row in bad) {
    testthat::expect_error(
      whep::calculate_n_leaching(row, method = "image_gnm"),
      class = "whep_leaching_driver_value"
    )
  }
})

testthat::test_that("the default Meisinger path is unchanged by IMAGE-GNM runoff", {
  # Golden values from calculate_n_leaching() at commit 8ab9ea6d, before
  # IMAGE-GNM computed its own surface runoff: the default
  # meisinger_drainage with swat_mixing, threaded and single-year, and the
  # burns transport.
  rows <- tibble::tibble(
    n_surplus_t = c(80, 100, 100, 60, 40, 55),
    fert_type = c(
      "Solid",
      "Synthetic",
      "Solid",
      "Liquid",
      "Synthetic",
      "Solid"
    ),
    climate = c("MED", "ATL", "MED", "ATL", "MED", "ATL"),
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = c(NA, 20, 40, NA, 12, 90),
    tillage = c(
      "Not_specified",
      "Tillage",
      "Not_specified",
      "Not_specified",
      "Tillage",
      "Not_specified"
    ),
    som_share = c(0.06, 0.015, 0.04, 0.03, 0.06, 0.03),
    root_depth_cm = c(100, 60, 120, 90, 100, 40),
    soil_porosity = c(0.45, 0.40, 0.5, 0.42, 0.45, 0.38),
    soil_field_capacity = 0.30,
    temp_c_annual_mean = 15,
    cell = c("a", "b", "a", "a", "b", "c"),
    year = c(2003L, 2001L, 2001L, 2002L, 2003L, 2001L),
    drainage_mm = c(600, 250, 900, 0, 45, 3500)
  )
  threaded <- whep::calculate_n_leaching(
    rows,
    drainage_mm = "drainage_mm",
    carry_over_by = "cell"
  )
  testthat::expect_equal(
    threaded$no3_n_t,
    c(
      47.776632259147078,
      40.202953823230345,
      46.677254954609317,
      0,
      5.594215086321622,
      5.9193750000000005
    ),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    threaded$retained_profile_n_t,
    c(
      5.4885731545569296,
      11.435596323446291,
      3.762595820994898,
      9.7625958209948962,
      31.583928384682689,
      0
    ),
    tolerance = 1e-14
  )
  single <- whep::calculate_n_leaching(rows, drainage_mm = "drainage_mm")
  testthat::expect_equal(
    single$denitrification_n_t,
    c(
      34.646396839747325,
      59.797046176769655,
      53.32274504539069,
      54,
      28.727969652569072,
      49.080624999999998
    ),
    tolerance = 1e-14
  )
  burns <- whep::calculate_n_leaching(
    rows,
    drainage_mm = "drainage_mm",
    transport = "burns"
  )
  testthat::expect_equal(
    burns$no3_n_t,
    c(
      44.255871371805469,
      38.310016919174416,
      44.660373594788638,
      0,
      3.4040056852627241,
      5.8493663043936923
    ),
    tolerance = 1e-14
  )
  testthat::expect_false(rlang::has_name(threaded, "surface_runoff_n_t"))
  testthat::expect_false(rlang::has_name(threaded, "erosion_n_t"))
})

testthat::test_that("image_gnm aborts on a class outside its tables", {
  x <- .gnm_rows()
  bad <- list(
    dplyr::mutate(x, soil_texture_class = "loam"),
    dplyr::mutate(x, soil_drainage_class = "Well"),
    dplyr::mutate(x, land_use = "Forest")
  )
  for (row in bad) {
    testthat::expect_error(
      whep::calculate_n_leaching(row, method = "image_gnm"),
      class = "whep_leaching_class_value"
    )
  }
})

# ---- calculate_indirect_n2o_nh3 ------------------------------------------

testthat::test_that("calculate_indirect_n2o_nh3 defaults to EF4 by wet/dry class", {
  # Table 11.3 (Updated), p. 11.26: EF4 0.014 wet, 0.005 dry.
  x <- tibble::tribble(
    ~nh3_n_t, ~moisture_regime,
    2, "wet",
    3, "dry"
  )
  out <- whep::calculate_indirect_n2o_nh3(x)
  testthat::expect_equal(
    out$n2o_indirect_nh3_n_t,
    c(2 * 0.014, 3 * 0.005),
    tolerance = 1e-12
  )
  testthat::expect_true(all(out$method_n2o_indirect_nh3 == "ipcc2019_wet_dry"))
})

testthat::test_that("calculate_indirect_n2o_nh3 refuses an absent or incomplete moisture regime", {
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(tibble::tibble(nh3_n_t = 1)),
    class = "whep_missing_moisture_regime"
  )
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(
      tibble::tibble(nh3_n_t = 1, moisture_regime = NA_character_)
    ),
    class = "whep_moisture_regime_na"
  )
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(tibble::tibble(nh3_n_t = 1), method = "x")
  )
})

testthat::test_that("calculate_indirect_n2o_nh3 ipcc2019_atl_med reproduces the former output", {
  # Golden values from `calculate_indirect_n2o_nh3()` at commit bb604f8b,
  # before the method argument existed: ATL flat EF4 0.014, MED the
  # n2o_efs_disaggregated ef on irrig_type.
  x <- tibble::tribble(
    ~nh3_n_t, ~climate, ~irrig_type,
         1.3,    "ATL",    "Tier_1",
         2.9,    "ATL",          NA,
         4.1,    "MED",   "Rainfed",
         5.3,    "MED", "Traditional",
         6.7,    "MED",      "Drip",
         7.9,    "MED", "Sprinkler",
         8.3,    "MED",   "Flooded",
         9.7,    "MED", "Med_average"
  )
  golden <- c(
    0.018200000000000001,
    0.040599999999999997,
    0.01107,
    0.024910000000000002,
    0.034170000000000006,
    0.071890000000000009,
    0.015770000000000003,
    0.048499999999999995
  )
  out <- whep::calculate_indirect_n2o_nh3(x, method = "ipcc2019_atl_med")
  # Tolerance, not identical: macOS arm64 differs in the last bit.
  testthat::expect_equal(out$n2o_indirect_nh3_n_t, golden, tolerance = 1e-12)
  testthat::expect_true(all(out$method_n2o_indirect_nh3 == "ipcc2019_atl_med"))
})

testthat::test_that("calculate_indirect_n2o_nh3 applies EF4 for Atlantic rows", {
  x <- tibble::tribble(
    ~nh3_n_t, ~climate, ~fert_type, ~irrig_type,
    1, "ATL", "Solid", "Tier_1"
  )
  out <- whep::calculate_indirect_n2o_nh3(x, method = "ipcc2019_atl_med")

  testthat::expect_equal(out$n2o_indirect_nh3_n_t, 1 * 0.014, tolerance = 1e-9)
})

testthat::test_that("calculate_indirect_n2o_nh3 applies EF4 for Atlantic rows without touching the EF lookup", {
  # The ATL branch is a flat nh3 * 0.014 that needs no emission factor or
  # irrig_type column at all.
  x <- tibble::tribble(
    ~nh3_n_t, ~climate, ~fert_type,
    1, "ATL", "Solid"
  )
  out <- whep::calculate_indirect_n2o_nh3(x, method = "ipcc2019_atl_med")

  testthat::expect_equal(out$n2o_indirect_nh3_n_t, 1 * 0.014, tolerance = 1e-9)
})

testthat::test_that("calculate_indirect_n2o_nh3 uses the disaggregated ef (no mf) for Mediterranean rows", {
  # Same Solid / MED / Drip combination as the calculate_soil_n2o aguilera test
  # (ef = 0.0051), but the indirect NH3-N2O term is NH3_MgN * N2O_EF as in the
  # source implementation: the disaggregated ef ALONE, WITHOUT the fertiliser
  # modifier mf = 0.38 that only applies to the direct-N2O term.
  x <- tibble::tribble(
    ~nh3_n_t, ~climate, ~fert_type, ~irrig_type,
    1, "MED", "Solid", "Drip"
  )
  out <- whep::calculate_indirect_n2o_nh3(x, method = "ipcc2019_atl_med")

  testthat::expect_equal(
    out$n2o_indirect_nh3_n_t,
    1 * 0.0051,
    tolerance = 1e-9
  )
})

testthat::test_that("calculate_indirect_n2o_nh3 aborts on an unsupported MED irrig_type", {
  x <- tibble::tribble(
    ~nh3_n_t, ~climate, ~irrig_type,
    1, "MED", "not_a_real_irrigation_type"
  )
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(x, method = "ipcc2019_atl_med")
  )
})

testthat::test_that("calculate_indirect_n2o_nh3 rejects an unknown climate", {
  x <- tibble::tibble(nh3_n_t = 1, climate = "MDE")
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(x, method = "ipcc2019_atl_med"),
    "climate"
  )
})

testthat::test_that("calculate_indirect_n2o_nh3 aborts on a missing climate column", {
  x <- tibble::tibble(nh3_n_t = 1)
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(x, method = "ipcc2019_atl_med"),
    class = "whep_missing_climate"
  )
})

testthat::test_that("calculate_indirect_n2o_nh3 example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::calculate_indirect_n2o_nh3(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c(
      "nh3_n_t",
      "moisture_regime",
      "n2o_indirect_nh3_n_t",
      "method_n2o_indirect_nh3"
    )
  )
  inputs <- dplyr::select(out, "nh3_n_t", "moisture_regime")
  testthat::expect_equal(whep::calculate_indirect_n2o_nh3(inputs), out)
})

testthat::test_that("the former Urban key gets the Human coefficients, with a warning", {
  # "Urban" was renamed "Human". A table built before the rename must neither
  # lose its modifier (NA, then an abort) nor get a different one.
  human <- tibble::tribble(
    ~n_input_t, ~fert_type, ~climate, ~irrig_type, ~irrig_cat,
    10, "Human", "MED", "Drip", "Irrigated",
    10, "Human", "ATL", "Tier_1", "Rainfed"
  )
  legacy <- dplyr::mutate(human, fert_type = "Urban")
  testthat::expect_warning(
    old_mf <- whep:::.soil_n2o_ef_mf_aguilera(legacy),
    class = "whep_urban_fert_type_deprecated"
  )
  testthat::expect_identical(old_mf, whep:::.soil_n2o_ef_mf_aguilera(human))
  testthat::expect_false(anyNA(old_mf))
  testthat::expect_warning(
    old_red <- whep:::.leaching_no3_red(legacy),
    class = "whep_urban_fert_type_deprecated"
  )
  testthat::expect_identical(old_red, whep:::.leaching_no3_red(human))
  testthat::expect_equal(old_red, c(0.65, 0.70))
})

testthat::test_that("the vectorised bin lookup equals the per-value filter", {
  # The per-value filter it replaced: the first bin in table order whose
  # strictly-open range holds the value, NA on an edge, outside or NA.
  reference <- function(values, ranges, label_col, min_col, max_col) {
    purrr::map_chr(values, function(v) {
      hit <- ranges[
        v > ranges[[min_col]] & v < ranges[[max_col]],
        ,
        drop = FALSE
      ]
      hit[[label_col]][1]
    })
  }
  withr::local_seed(1)
  drainage <- c(
    -0.2,
    -0.1,
    0,
    0.1,
    50,
    200,
    500,
    1000,
    3000,
    4000,
    NA,
    stats::runif(200, -1, 3500)
  )
  som <- c(0, 0.02, 0.05, 1, 1.2, NA, stats::runif(200, -0.1, 1.1))
  bins <- list(
    list(drainage, whep::drainage_ranges, "drainage_rate", "s_min", "s_max"),
    list(som, whep::som_ranges, "som_content", "som_min", "som_max")
  )
  for (b in bins) {
    testthat::expect_identical(
      whep:::.bin_range(b[[1]], b[[2]], b[[3]], b[[4]], b[[5]]),
      reference(b[[1]], b[[2]], b[[3]], b[[4]], b[[5]])
    )
  }
})

testthat::test_that("pooled excreta reads the species' shared subsoil reduction", {
  x <- tibble::tibble(
    fert_type = c("Excreta", "Excreta_other", "Synthetic"),
    climate = "ATL",
    irrig_cat = "Rainfed"
  )
  testthat::expect_equal(whep:::.leaching_no3_red(x), c(0.70, 0.70, 0.50))
  diverged <- dplyr::mutate(
    whep::subsoil_no3_reduction,
    no3_red = dplyr::if_else(
      .data$fert_type == "Excreta_other",
      .data$no3_red + 0.01,
      .data$no3_red
    )
  )
  testthat::expect_error(
    whep:::.leaching_subsoil_excreta("Excreta", diverged),
    class = "whep_leaching_excreta_species"
  )
})

# Native polity_code execution and parity (Policy 11 / #1674) -----------------

testthat::test_that("loss cascade runs natively on polity_code without area_code and preserves parity", {
  pol_rows <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,  ~n_input_t, ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime, ~water_regime, ~climate, ~irrig_cat, ~land_use,  ~cn_input, ~tillage,        ~som_share, ~root_depth_cm, ~soil_porosity, ~soil_field_capacity, ~drainage_mm,
    -3.75, 40.25, "ESP-1800-2025", 2511L,          2010L, "Synthetic", 100,        40,           100,                "dry",            "irrigated",   "MED",    "Rainfed",  "Cropland", 15,        "Tillage",       0.03,       100,            0.45,           0.30,                 250,
    -3.75, 40.25, "ESP-1800-2025", 2511L,          2011L, "Synthetic", 110,        50,           110,                "dry",            "irrigated",   "MED",    "Rainfed",  "Cropland", 15,        "Tillage",       0.03,       100,            0.45,           0.30,                 300,
    0.25,  50.25, "FRA-1945-2025", 2511L,          2010L, "Solid",     80,         35,           80,                 "wet",            "rainfed",     "ATL",    "Rainfed",  "Cropland", 25,        "Not_specified", 0.04,       80,             0.42,           0.28,                 600,
    0.25,  50.25, "FRA-1945-2025", 2511L,          2011L, "Solid",     90,         45,           90,                 "wet",            "rainfed",     "ATL",    "Rainfed",  "Cropland", 25,        "Not_specified", 0.04,       80,             0.42,           0.28,                 0
  )
  area_rows <- pol_rows |>
    dplyr::mutate(
      area_code = dplyr::if_else(
        .data$polity_code == "ESP-1800-2025",
        203L,
        68L
      )
    ) |>
    dplyr::select(-"polity_code")

  pol_nh3 <- whep::calculate_nh3(pol_rows, method = "ipcc")
  area_nh3 <- whep::calculate_nh3(area_rows, method = "ipcc")
  testthat::expect_false("area_code" %in% names(pol_nh3))
  testthat::expect_identical(pol_nh3$nh3_n_t, area_nh3$nh3_n_t)

  pol_n2o <- whep::calculate_soil_n2o(pol_nh3, method = "ipcc2019")
  area_n2o <- whep::calculate_soil_n2o(area_nh3, method = "ipcc2019")
  testthat::expect_false("area_code" %in% names(pol_n2o))
  testthat::expect_identical(pol_n2o$n2o_direct_n_t, area_n2o$n2o_direct_n_t)

  pol_ind <- whep::calculate_indirect_n2o_nh3(pol_n2o, method = "ipcc2019")
  area_ind <- whep::calculate_indirect_n2o_nh3(area_n2o, method = "ipcc2019")
  testthat::expect_false("area_code" %in% names(pol_ind))
  testthat::expect_identical(
    pol_ind$n2o_indirect_nh3_n_t,
    area_ind$n2o_indirect_nh3_n_t
  )

  # Multi-year Meisinger carry-over keyed directly on (lon, lat, polity_code,
  # item_cbs_code) with exact mass conservation and parity.
  pol_leach <- whep::calculate_n_leaching(
    pol_ind,
    drainage_mm = "drainage_mm",
    method = "meisinger_drainage",
    carry_over_by = c("lon", "lat", "polity_code", "item_cbs_code")
  )
  area_leach <- whep::calculate_n_leaching(
    area_ind,
    drainage_mm = "drainage_mm",
    method = "meisinger_drainage",
    carry_over_by = c("lon", "lat", "area_code", "item_cbs_code")
  )
  testthat::expect_false("area_code" %in% names(pol_leach))
  testthat::expect_true("polity_code" %in% names(pol_leach))
  testthat::expect_identical(pol_leach$no3_n_t, area_leach$no3_n_t)
  testthat::expect_identical(
    pol_leach$denitrification_n_t,
    area_leach$denitrification_n_t
  )
  testthat::expect_identical(
    pol_leach$retained_profile_n_t,
    area_leach$retained_profile_n_t
  )
  testthat::expect_identical(
    pol_leach$retained_carried_in_n_t,
    area_leach$retained_carried_in_n_t
  )
  # Row-wise mass conservation invariant: surplus plus carried-in pool equals
  # leached, denitrified, and retained nitrate.
  testthat::expect_equal(
    pol_leach$n_surplus_t + pol_leach$retained_carried_in_n_t,
    pol_leach$no3_n_t +
      pol_leach$denitrification_n_t +
      pol_leach$retained_profile_n_t,
    tolerance = 1e-12
  )

  # IPCC FracLEACH on pure polity_code rows.
  pol_fl <- whep::calculate_n_leaching(pol_ind, method = "ipcc_fracleach")
  area_fl <- whep::calculate_n_leaching(area_ind, method = "ipcc_fracleach")
  testthat::expect_false("area_code" %in% names(pol_fl))
  testthat::expect_identical(pol_fl$no3_n_t, area_fl$no3_n_t)
  testthat::expect_equal(
    pol_fl$no3_n_t + pol_fl$denitrification_n_t + pol_fl$retained_profile_n_t,
    pol_fl$n_surplus_t,
    tolerance = 1e-12
  )
})

testthat::test_that("calculate_n_leaching(meisinger_drainage) threads initial_retained_pool identically to a multi-year call (#1532)", {
  # Four keys covering:
  # - "a": wet (2001) -> zero drainage vadose storage (2002) -> wet flush (2003)
  # - "b": zero drainage in year 1 (2001) -> wet flush (2002) -> wet (2003)
  # - "c": newly appearing wet key in 2002 -> carried in 2003
  # - "d": newly appearing zero-drainage key in 2002 -> wet flush in 2003
  x <- .leach_rows(
    10L,
    cell = c("a", "b", "a", "b", "c", "d", "a", "b", "c", "d"),
    year = c(
      2001L,
      2001L,
      2002L,
      2002L,
      2002L,
      2002L,
      2003L,
      2003L,
      2003L,
      2003L
    ),
    n_surplus_t = c(100, 75, 60, 50, 90, 40, 80, 70, 55, 65),
    drainage_mm = c(600, 0, 0, 450, 600, 0, 300, 400, 400, 450)
  )

  for (transport in c("swat_mixing", "swat_uniform", "burns", "unlimited")) {
    for (init_mode in c("steady_state", "zero")) {
      multi <- whep::calculate_n_leaching(
        x,
        drainage_mm = "drainage_mm",
        method = "meisinger_drainage",
        transport = transport,
        carry_over_by = "cell",
        initial_pool = init_mode
      )

      y1 <- whep::calculate_n_leaching(
        dplyr::filter(x, .data$year == 2001L),
        drainage_mm = "drainage_mm",
        method = "meisinger_drainage",
        transport = transport,
        carry_over_by = "cell",
        initial_pool = init_mode
      )
      pool_1 <- dplyr::select(y1, "cell", "retained_profile_n_t")

      y2 <- whep::calculate_n_leaching(
        dplyr::filter(x, .data$year == 2002L),
        drainage_mm = "drainage_mm",
        method = "meisinger_drainage",
        transport = transport,
        carry_over_by = "cell",
        initial_pool = init_mode,
        initial_retained_pool = pool_1
      )
      pool_2 <- dplyr::select(y2, "cell", "retained_profile_n_t")

      y3 <- whep::calculate_n_leaching(
        dplyr::filter(x, .data$year == 2003L),
        drainage_mm = "drainage_mm",
        method = "meisinger_drainage",
        transport = transport,
        carry_over_by = "cell",
        initial_pool = init_mode,
        initial_retained_pool = pool_2
      )

      stepped <- dplyr::bind_rows(y1, y2, y3)
      .expect_leaching_closes(stepped)

      for (col in c(
        "no3_n_t",
        "denitrification_n_t",
        "retained_profile_n_t",
        "retained_carried_in_n_t",
        "n2o_indirect_no3_n_t"
      )) {
        testthat::expect_equal(
          stepped[[col]],
          multi[[col]],
          tolerance = 1e-12,
          info = paste(transport, init_mode, col)
        )
      }
      testthat::expect_identical(
        stepped$method_leaching,
        multi$method_leaching
      )
    }
  }

  # Also accepts retained_carried_in_n_t as the pool value column, and
  # initial_retained_pool = NULL is bit-for-bit identical to the default.
  y1_base <- whep::calculate_n_leaching(
    dplyr::filter(x, .data$year == 2001L),
    drainage_mm = "drainage_mm",
    carry_over_by = "cell"
  )
  y1_null <- whep::calculate_n_leaching(
    dplyr::filter(x, .data$year == 2001L),
    drainage_mm = "drainage_mm",
    carry_over_by = "cell",
    initial_retained_pool = NULL
  )
  testthat::expect_identical(y1_base, y1_null)

  y2_from_profile <- whep::calculate_n_leaching(
    dplyr::filter(x, .data$year == 2002L),
    drainage_mm = "drainage_mm",
    carry_over_by = "cell",
    initial_retained_pool = dplyr::select(
      y1_base,
      "cell",
      "retained_profile_n_t"
    )
  )
  y2_from_carried <- whep::calculate_n_leaching(
    dplyr::filter(x, .data$year == 2002L),
    drainage_mm = "drainage_mm",
    carry_over_by = "cell",
    initial_retained_pool = dplyr::transmute(
      y1_base,
      cell = .data$cell,
      retained_carried_in_n_t = .data$retained_profile_n_t
    )
  )
  testthat::expect_identical(y2_from_profile, y2_from_carried)

  # Passing the full year-1 output (which has both retained_profile_n_t and
  # retained_carried_in_n_t) reads end-of-year retained_profile_n_t.
  y2_from_full <- whep::calculate_n_leaching(
    dplyr::filter(x, .data$year == 2002L),
    drainage_mm = "drainage_mm",
    carry_over_by = "cell",
    initial_retained_pool = y1_base
  )
  testthat::expect_identical(y2_from_profile, y2_from_full)

  # New keys in year 2 take initial provenance while carried keys stamp carried.
  testthat::expect_match(
    y2_from_profile$method_leaching[y2_from_profile$cell == "a"],
    ";carried_pool;vadose_storage$"
  )
  testthat::expect_match(
    y2_from_profile$method_leaching[y2_from_profile$cell == "b"],
    ";carried_pool$"
  )
  testthat::expect_match(
    y2_from_profile$method_leaching[y2_from_profile$cell == "c"],
    ";initial_pool_steady_state$"
  )
  testthat::expect_match(
    y2_from_profile$method_leaching[y2_from_profile$cell == "d"],
    ";initial_vadose_zero;vadose_storage$"
  )

  # ipcc_fracleach stays bit-for-bit unchanged.
  fl_x <- tibble::tibble(
    n_surplus_t = c(100, 50),
    n_input_for_n2o_t = c(120, 60),
    moisture_regime = c("wet", "dry"),
    water_regime = c("rainfed", "rainfed")
  )
  testthat::expect_identical(
    whep::calculate_n_leaching(fl_x, method = "ipcc_fracleach"),
    whep::calculate_n_leaching(
      fl_x,
      method = "ipcc_fracleach",
      initial_retained_pool = NULL
    )
  )
})

testthat::test_that("calculate_n_leaching(meisinger_drainage) validates initial_retained_pool at boundary (#1532)", {
  x <- .leach_rows(2L, cell = c("a", "b"), year = c(2002L, 2002L))

  # Non-data-frame.
  testthat::expect_error(
    whep::calculate_n_leaching(
      x,
      drainage_mm = 600,
      carry_over_by = "cell",
      initial_retained_pool = 10
    ),
    class = "whep_leaching_initial_pool"
  )

  # Missing carry_over_by.
  testthat::expect_error(
    whep::calculate_n_leaching(
      x,
      drainage_mm = 600,
      initial_retained_pool = tibble::tibble(
        cell = "a",
        retained_profile_n_t = 10
      )
    ),
    class = "whep_leaching_initial_pool"
  )

  # Missing key column.
  testthat::expect_error(
    whep::calculate_n_leaching(
      x,
      drainage_mm = 600,
      carry_over_by = "cell",
      initial_retained_pool = tibble::tibble(
        plot = "a",
        retained_profile_n_t = 10
      )
    ),
    class = "whep_leaching_initial_pool"
  )

  # Missing pool column.
  testthat::expect_error(
    whep::calculate_n_leaching(
      x,
      drainage_mm = 600,
      carry_over_by = "cell",
      initial_retained_pool = tibble::tibble(cell = "a", pool_n_t = 10)
    ),
    class = "whep_leaching_initial_pool"
  )

  # Duplicate key.
  testthat::expect_error(
    whep::calculate_n_leaching(
      x,
      drainage_mm = 600,
      carry_over_by = "cell",
      initial_retained_pool = tibble::tibble(
        cell = c("a", "a"),
        retained_profile_n_t = c(10, 20)
      )
    ),
    class = "whep_leaching_initial_pool"
  )

  # Negative, NA, Inf, and non-numeric values.
  for (bad_val in list(-1, NA_real_, Inf, "10")) {
    testthat::expect_error(
      whep::calculate_n_leaching(
        x,
        drainage_mm = 600,
        carry_over_by = "cell",
        initial_retained_pool = tibble::tibble(
          cell = "a",
          retained_profile_n_t = bad_val
        )
      ),
      class = "whep_leaching_initial_pool"
    )
  }

  # Empty valid initial_retained_pool matches NULL.
  empty_pool <- tibble::tibble(
    cell = character(),
    retained_profile_n_t = numeric()
  )
  testthat::expect_identical(
    whep::calculate_n_leaching(
      x,
      drainage_mm = 600,
      carry_over_by = "cell",
      initial_retained_pool = empty_pool
    ),
    whep::calculate_n_leaching(
      x,
      drainage_mm = 600,
      carry_over_by = "cell"
    )
  )
})

testthat::test_that("vectorized MANNER NH3 matches row-wise MANNER across all fertiliser types", {
  both <- tibble::tribble(
    ~manner_fertiliser, ~species, ~n_input_t, ~soil_ph, ~rate_kg_ha,
    ~rainfall_mm, ~irrigated, ~temp_c, ~temp_c_annual_mean, ~windspeed_ms,
    ~technique, ~system, ~incorporation_delay_h,
    "Urea", NA_character_, 100, 7.2, 120, 0, FALSE, 15, 13, 3.0,
    "Broadcast", "Arable", NA_real_,
    "Urea", NA_character_, 80, 6.1, 80, 12, TRUE, 22, 18, 5.5,
    "Broadcast", "Grassland", 0,
    "AN", NA_character_, 60, 7.8, 150, 25, FALSE, 12, 11, 2.0,
    "Broadcast", "Arable", 24,
    "CAN", NA_character_, 55, 6.5, 90, 5, TRUE, 16, 14, 4.0,
    "Broadcast", "Arable", 4,
    "AS", NA_character_, 50, 8.1, 100, 0, FALSE, 25, 20, 6.0,
    "Broadcast", "Arable", Inf,
    "cattle_slurry", "Cattle", 100, 7.0, 100, 0, FALSE, 15, 13, 4.5,
    "Broadcast", "Arable", 2,
    "cattle_slurry", NA_character_, 90, 7.0, 100, 8, TRUE, 12, 11, 1.5,
    "Band spread-trailing hose", "Grassland", 48,
    "pig_slurry", "Pigs", 70, 7.0, 100, 20, FALSE, 18, 15, 3.0,
    "shallow injection", "Arable", 12,
    "FYM", "Cattle", 110, 7.0, 100, 0, FALSE, 14, 12, 2.0,
    "Broadcast", "Arable", 240,
    "FYM", NA_character_, 45, 7.0, 100, 5, FALSE, 10, 10, 1.0,
    "Broadcast", "Grassland", NA_real_,
    "poultry_manure", "Poultry", 65, 7.0, 100, 0, FALSE, 20, 16, 3.5,
    "Broadcast", "Arable", 20000,
    "urban", NA_character_, 55, 7.0, 100, 10, TRUE, 16, 14, 2.5,
    "Broadcast", "Arable", Inf
  )

  res <- whep::calculate_nh3(both, method = "manner")
  expected <- vapply(
    seq_len(nrow(both)),
    function(i) {
      r <- both[i, ]
      whep::calculate_manner_nh3(
        n_applied_t = r$n_input_t,
        fertiliser = r$manner_fertiliser,
        drivers = list(
          soil_ph = r$soil_ph,
          rate_kg_ha = r$rate_kg_ha,
          rainfall_mm = r$rainfall_mm,
          irrigated = r$irrigated,
          temp_c = r$temp_c,
          temp_c_annual_mean = r$temp_c_annual_mean,
          windspeed_ms = r$windspeed_ms,
          technique = r$technique,
          system = r$system,
          incorporation_delay_h = r$incorporation_delay_h,
          species = r$species
        )
      )$nh3_n_t
    },
    numeric(1L)
  )
  testthat::expect_equal(res$nh3_n_t, expected, tolerance = 1e-12)
  testthat::expect_identical(res$method_nh3, rep("manner", nrow(both)))

  org_only <- dplyr::filter(
    both,
    .data$manner_fertiliser %in%
      c("cattle_slurry", "pig_slurry", "FYM", "poultry_manure", "urban")
  )
  res_def <- whep::calculate_nh3(org_only, method = "manner_default")
  expected_def <- vapply(
    seq_len(nrow(org_only)),
    function(i) {
      r <- org_only[i, ]
      whep::calculate_manner_nh3_default(
        n_applied_t = r$n_input_t,
        fertiliser = r$manner_fertiliser,
        drivers = list(
          rainfall_mm = r$rainfall_mm,
          irrigated = r$irrigated,
          windspeed_ms = r$windspeed_ms,
          system = r$system,
          temp_c = r$temp_c,
          species = r$species
        )
      )$nh3_n_t
    },
    numeric(1L)
  )
  testthat::expect_equal(res_def$nh3_n_t, expected_def, tolerance = 1e-12)
  testthat::expect_identical(
    res_def$method_nh3,
    rep("manner_default", nrow(org_only))
  )

  empty_out <- whep::calculate_nh3(both[0L, ], method = "manner")
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_true(all(c("nh3_n_t", "method_nh3") %in% names(empty_out)))
})

testthat::test_that("loss functions preserve restricted-access provenance", {
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  mark <- function(df) whep::whep_carry_access(df, tag)

  nh3_in <- tibble::tibble(
    fert_type = c("Synthetic", "Solid"),
    manner_fertiliser = c("cattle_slurry", "FYM"),
    species = c("Cattle", "Cattle"),
    n_input_t = c(100, 50),
    rainfall_mm = c(0, 5),
    irrigated = c(FALSE, FALSE),
    windspeed_ms = c(2.5, 3.0),
    technique = c("Broadcast", "Broadcast"),
    system = c("Arable", "Grassland"),
    temp_c = c(15, 14),
    incorporation_delay_h = c(24, NA_real_)
  )
  for (m in c("ipcc", "manner", "manner_default")) {
    out <- whep::calculate_nh3(mark(nh3_in), method = m)
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
  }

  n2o_in <- tibble::tibble(
    fert_type = c("Synthetic", "Solid"),
    item_cbs_code = c(2511L, 2511L),
    n_input_t = c(100, 50),
    nh3_n_t = c(11, 10),
    moisture_regime = c("wet", "dry"),
    climate = c("ATL", "MED"),
    irrig_type = c("Tier_1", "Drip")
  )
  for (m in c("ipcc2019", "aguilera", "ipcc2006")) {
    out <- whep::calculate_soil_n2o(mark(n2o_in), method = m)
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
  }
  for (m in c("ipcc2019", "ipcc2019_atl_med")) {
    out <- whep::calculate_indirect_n2o_nh3(mark(n2o_in), method = m)
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
  }

  leach_in <- tibble::tibble(
    cell = "a",
    year = 2010L,
    n_surplus_t = 40,
    n_input_for_n2o_t = 100,
    fert_type = "Synthetic",
    moisture_regime = "wet",
    climate = "ATL",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = 15,
    tillage = "Tillage",
    som_share = 0.03,
    root_depth_cm = 100,
    soil_porosity = 0.45
  )
  for (m in c("meisinger_drainage", "ipcc_fracleach")) {
    out <- whep::calculate_n_leaching(
      mark(leach_in),
      drainage_mm = 300,
      method = m
    )
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
  }

  # Restricted initial_retained_pool marks a public leaching input.
  pool_r <- mark(tibble::tibble(cell = "a", retained_profile_n_t = 5))
  out_pool <- whep::calculate_n_leaching(
    leach_in,
    drainage_mm = 300,
    method = "meisinger_drainage",
    carry_over_by = "cell",
    initial_retained_pool = pool_r
  )
  testthat::expect_identical(whep::whep_data_access(out_pool), "restricted")

  gnm_out <- whep::calculate_n_leaching(mark(.gnm_rows()), method = "image_gnm")
  testthat::expect_identical(whep::whep_data_access(gnm_out), "restricted")
})

# Offline invariants, bounds, scaling, idempotency, and edge cases -------------

testthat::test_that("all loss example fixtures run offline without remote reads", {
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      cli::cli_abort("Unexpected remote read during example = TRUE.")
    },
    .package = "whep"
  )

  for (fn in list(
    whep::calculate_nh3,
    whep::calculate_soil_n2o,
    whep::calculate_n_leaching,
    whep::calculate_indirect_n2o_nh3
  )) {
    ex <- fn(example = TRUE)
    testthat::expect_s3_class(ex, "tbl_df")
    testthat::expect_gt(nrow(ex), 0L)
    testthat::expect_null(attr(ex, ".internal.selfref", exact = TRUE))
  }
})

testthat::test_that("zero-row and zero-N inputs work cleanly across all loss functions and methods", {
  empty_nh3 <- tibble::tibble(
    lon = double(),
    lat = double(),
    year = integer(),
    n_input_t = double(),
    fert_type = character(),
    manner_fertiliser = character(),
    soil_ph = double(),
    rate_kg_ha = double(),
    rainfall_mm = double(),
    irrigated = logical(),
    temp_c = double(),
    temp_c_annual_mean = double(),
    windspeed_ms = double(),
    technique = character(),
    system = character(),
    incorporation_delay_h = double(),
    species = character()
  )
  for (m in c("ipcc", "manner", "manner_default")) {
    out <- whep::calculate_nh3(empty_nh3, method = m)
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_identical(nrow(out), 0L)
    testthat::expect_type(out$nh3_n_t, "double")
    testthat::expect_type(out$method_nh3, "character")
  }
  out_lpjml_0 <- whep::calculate_nh3(
    dplyr::select(empty_nh3, -"windspeed_ms"),
    method = "manner",
    wind_source = "lpjml"
  )
  testthat::expect_identical(nrow(out_lpjml_0), 0L)
  testthat::expect_true(all(
    c("nh3_n_t", "method_nh3", "windspeed_ms", "method_windspeed") %in%
      names(out_lpjml_0)
  ))

  empty_n2o <- tibble::tibble(
    n_input_t = double(),
    fert_type = character(),
    item_cbs_code = integer(),
    moisture_regime = character(),
    climate = character(),
    irrig_type = character(),
    water_regime = character(),
    excreta_cpp_share = double(),
    nh3_n_t = double()
  )
  for (m in c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006")) {
    out <- whep::calculate_soil_n2o(empty_n2o, method = m)
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_identical(nrow(out), 0L)
    testthat::expect_type(out$n2o_direct_n_t, "double")
    testthat::expect_type(out$method_soil_n2o, "character")
  }
  for (m in c("ipcc2019", "ipcc2019_atl_med")) {
    out <- whep::calculate_indirect_n2o_nh3(empty_n2o, method = m)
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_identical(nrow(out), 0L)
    testthat::expect_type(out$n2o_indirect_nh3_n_t, "double")
    testthat::expect_type(out$method_n2o_indirect_nh3, "character")
  }

  empty_leach <- tibble::tibble(
    cell = character(),
    year = integer(),
    n_surplus_t = double(),
    n_input_for_n2o_t = double(),
    n_input_std_t = double(),
    nh3_n_t = double(),
    area_ha = double(),
    runoff_mm = double(),
    surface_runoff_fraction = double(),
    slope_m_per_km = double(),
    land_use = character(),
    temp_c_annual_mean = double(),
    soil_field_capacity = double(),
    soil_wilting_point = double(),
    soil_texture_class = character(),
    soil_drainage_class = character(),
    soil_organic_carbon_pct = double(),
    fert_type = character(),
    moisture_regime = character(),
    water_regime = character(),
    climate = character(),
    irrig_cat = character(),
    cn_input = double(),
    tillage = character(),
    som_share = double(),
    root_depth_cm = double(),
    soil_porosity = double()
  )
  for (m in c(
    "meisinger_drainage",
    "ipcc_fracleach",
    "fracleach_surplus",
    "image_gnm"
  )) {
    out <- whep::calculate_n_leaching(
      empty_leach,
      drainage_mm = double(),
      method = m
    )
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_identical(nrow(out), 0L)
    testthat::expect_type(out$no3_n_t, "double")
    testthat::expect_type(out$denitrification_n_t, "double")
    testthat::expect_type(out$retained_profile_n_t, "double")
    testthat::expect_type(out$n2o_indirect_no3_n_t, "double")
    testthat::expect_type(out$method_leaching, "character")
  }
  for (tr in c("swat_mixing", "swat_uniform", "burns", "unlimited")) {
    out_tr <- whep::calculate_n_leaching(
      empty_leach,
      drainage_mm = 600,
      method = "meisinger_drainage",
      transport = tr,
      carry_over_by = "cell"
    )
    testthat::expect_identical(nrow(out_tr), 0L)
  }

  # Zero-N single-row inputs produce exact zero losses everywhere.
  z_nh3 <- tibble::tibble(
    n_input_t = 0,
    fert_type = "Liquid",
    manner_fertiliser = "cattle_slurry",
    rainfall_mm = 20,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = 24,
    species = "Cattle"
  )
  for (m in c("ipcc", "manner", "manner_default")) {
    testthat::expect_identical(
      whep::calculate_nh3(z_nh3, method = m)$nh3_n_t,
      0
    )
  }
  z_n2o <- tibble::tibble(
    n_input_t = 0,
    nh3_n_t = 0,
    fert_type = "Solid",
    item_cbs_code = 2511L,
    moisture_regime = "wet",
    climate = "MED",
    irrig_type = "Drip"
  )
  for (m in c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006")) {
    testthat::expect_identical(
      whep::calculate_soil_n2o(z_n2o, method = m)$n2o_direct_n_t,
      0
    )
  }
  for (m in c("ipcc2019", "ipcc2019_atl_med")) {
    testthat::expect_identical(
      whep::calculate_indirect_n2o_nh3(z_n2o, method = m)$n2o_indirect_nh3_n_t,
      0
    )
  }
  z_ms <- .leach_rows(1L, n_surplus_t = 0)
  o_zms <- whep::calculate_n_leaching(z_ms, drainage_mm = 600)
  testthat::expect_identical(o_zms$no3_n_t, 0)
  testthat::expect_identical(o_zms$denitrification_n_t, 0)
  testthat::expect_identical(o_zms$retained_profile_n_t, 0)
  testthat::expect_identical(o_zms$n2o_indirect_no3_n_t, 0)

  z_fl <- tibble::tibble(
    n_surplus_t = 0,
    n_input_for_n2o_t = 0,
    moisture_regime = "wet"
  )
  for (m in c("ipcc_fracleach", "fracleach_surplus")) {
    o_zfl <- whep::calculate_n_leaching(z_fl, method = m)
    testthat::expect_identical(o_zfl$no3_n_t, 0)
    testthat::expect_identical(o_zfl$denitrification_n_t, 0)
    testthat::expect_identical(o_zfl$retained_profile_n_t, 0)
    testthat::expect_identical(o_zfl$n2o_indirect_no3_n_t, 0)
  }
  z_gnm <- .gnm_rows(
    1L,
    n_surplus_t = 0,
    n_input_std_t = 0,
    nh3_n_t = 0,
    surface_runoff_fraction = 0.5
  )
  o_zgnm <- whep::calculate_n_leaching(z_gnm, method = "image_gnm")
  testthat::expect_identical(o_zgnm$surface_runoff_n_t, 0)
  testthat::expect_identical(o_zgnm$no3_n_t, 0)
  testthat::expect_identical(o_zgnm$denitrification_n_t, 0)
  testthat::expect_identical(o_zgnm$retained_profile_n_t, 0)
  testthat::expect_identical(o_zgnm$n2o_indirect_no3_n_t, 0)
})

testthat::test_that("all loss pathways respect non-negativity, physical upper bounds, and cascade closure", {
  # NH3 bounds across synthetic + organic MANNER parameter sweep (0 <= nh3 <= n_input_t)
  synth_grid <- tidyr::expand_grid(
    manner_fertiliser = c("Urea", "AN", "CAN", "AS"),
    soil_ph = c(5.5, 8.2),
    rate_kg_ha = c(30, 200),
    rainfall_mm = c(0, 120),
    irrigated = c(FALSE, TRUE),
    temp_c = c(5, 35)
  ) |>
    dplyr::mutate(
      n_input_t = 100,
      fert_type = "Synthetic",
      temp_c_annual_mean = 14
    )
  out_ms <- whep::calculate_nh3(synth_grid, method = "manner")
  testthat::expect_true(all(is.finite(out_ms$nh3_n_t)))
  testthat::expect_true(all(out_ms$nh3_n_t >= 0))
  testthat::expect_true(all(out_ms$nh3_n_t <= out_ms$n_input_t))

  org_grid <- tidyr::expand_grid(
    manner_fertiliser = c(
      "cattle_slurry",
      "pig_slurry",
      "FYM",
      "poultry_manure",
      "urban"
    ),
    rainfall_mm = c(0, 120),
    windspeed_ms = c(0.5, 10),
    system = c("Arable", "Grassland"),
    temp_c = c(2, 35)
  ) |>
    dplyr::mutate(
      n_input_t = 100,
      fert_type = "Solid",
      irrigated = FALSE,
      technique = "Broadcast",
      incorporation_delay_h = Inf,
      species = NA_character_
    )
  for (m in c("manner", "manner_default")) {
    out_mo <- whep::calculate_nh3(org_grid, method = m)
    testthat::expect_true(all(is.finite(out_mo$nh3_n_t)))
    testthat::expect_true(all(out_mo$nh3_n_t >= 0))
    testthat::expect_true(all(out_mo$nh3_n_t <= out_mo$n_input_t))
  }

  # Full end-to-end cascade mass closure on a single-year zero-pool budget:
  # all gaseous, leached, retained, and crop-uptake sinks sum to n_input_t.
  budget <- tibble::tribble(
    ~n_input_t, ~crop_uptake_t, ~fert_type,  ~item_cbs_code, ~moisture_regime,
    ~water_regime, ~climate, ~irrig_type, ~irrig_cat,  ~land_use,  ~cn_input,
    ~tillage,        ~som_share, ~root_depth_cm, ~soil_porosity,
    ~soil_field_capacity, ~excreta_cpp_share,
    120,        55,             "Synthetic", 2511L,          "wet",
    "rainfed",     "ATL",    "Tier_1",    "Rainfed",   "Cropland", 12,
    "Tillage",       0.03,       100,            0.45,
    0.30,                 NA_real_,
    90,         40,             "Solid",     2511L,          "dry",
    "irrigated",   "MED",    "Drip",      "Irrigated", "Cropland", 22,
    "Not_specified", 0.06,       80,             0.42,
    0.28,                 NA_real_,
    60,         20,             "Excreta",   3000L,          "dry",
    "rainfed",     "MED",    "Rainfed",   "Rainfed",   "Other",    18,
    "Not_specified", 0.03,       60,             0.40,
    0.26,                 0.7
  )
  casc <- budget |>
    whep::calculate_nh3(method = "ipcc") |>
    whep::calculate_soil_n2o(method = "ipcc2019") |>
    whep::calculate_indirect_n2o_nh3(method = "ipcc2019") |>
    dplyr::mutate(
      n_input_for_n2o_t = .data$n_input_t,
      n_surplus_t = .data$n_input_t -
        .data$nh3_n_t -
        .data$n2o_direct_n_t -
        .data$crop_uptake_t
    )
  testthat::expect_true(all(casc$n_surplus_t > 0))
  testthat::expect_true(all(
    casc$n2o_direct_n_t >= 0 & casc$n2o_direct_n_t < 0.05 * casc$n_input_t
  ))
  testthat::expect_true(all(
    casc$n2o_indirect_nh3_n_t >= 0 & casc$n2o_indirect_nh3_n_t <= casc$nh3_n_t
  ))

  for (tr in c("swat_mixing", "swat_uniform", "burns", "unlimited")) {
    leached <- whep::calculate_n_leaching(
      casc,
      drainage_mm = c(400, 150, 0),
      method = "meisinger_drainage",
      transport = tr,
      initial_pool = "zero"
    )
    .expect_leaching_closes(leached)
    total_accounted <- leached$crop_uptake_t +
      leached$nh3_n_t +
      leached$n2o_direct_n_t +
      leached$no3_n_t +
      leached$denitrification_n_t +
      leached$retained_profile_n_t
    testthat::expect_equal(
      total_accounted,
      leached$n_input_t,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      leached$n2o_indirect_no3_n_t,
      leached$no3_n_t * 0.011,
      tolerance = 1e-12
    )
  }

  for (m in c("ipcc_fracleach", "fracleach_surplus")) {
    leached <- whep::calculate_n_leaching(casc, method = m)
    testthat::expect_true(all(leached$no3_n_t >= 0))
    testthat::expect_true(all(leached$denitrification_n_t >= 0))
    testthat::expect_true(all(leached$retained_profile_n_t >= 0))
    testthat::expect_true(all(leached$no3_n_t <= leached$n_surplus_t + 1e-12))
    testthat::expect_equal(
      leached$no3_n_t +
        leached$denitrification_n_t +
        leached$retained_profile_n_t,
      leached$n_surplus_t,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      leached$n2o_indirect_no3_n_t,
      leached$no3_n_t * 0.011,
      tolerance = 1e-12
    )
  }
})

testthat::test_that("all loss functions are homogeneous of degree 1 in nitrogen inputs", {
  k <- 3.7

  # NH3 (all 3 methods)
  x_nh3 <- tibble::tibble(
    n_input_t = c(40, 80),
    fert_type = c("Liquid", "Solid"),
    manner_fertiliser = c("cattle_slurry", "FYM"),
    rainfall_mm = c(10, 45),
    irrigated = c(FALSE, TRUE),
    windspeed_ms = c(2.5, 4.5),
    technique = c("Broadcast", "Broadcast"),
    system = c("Arable", "Grassland"),
    temp_c = c(14, 18),
    incorporation_delay_h = c(12, Inf),
    species = c("Cattle", "Cattle")
  )
  for (m in c("ipcc", "manner", "manner_default")) {
    o1 <- whep::calculate_nh3(x_nh3, method = m)
    o2 <- whep::calculate_nh3(
      dplyr::mutate(x_nh3, n_input_t = .data$n_input_t * k),
      method = m
    )
    testthat::expect_equal(o2$nh3_n_t, o1$nh3_n_t * k, tolerance = 1e-12)
  }

  # Direct and indirect N2O (all methods)
  x_n2o <- tibble::tribble(
    ~n_input_t, ~nh3_n_t, ~fert_type,  ~item_cbs_code, ~moisture_regime,
    ~climate, ~irrig_type, ~excreta_cpp_share,
    50,         5.5,      "Synthetic", 2511L,          "wet",
    "ATL",    "Tier_1",    NA_real_,
    75,         15.75,    "Excreta",   3000L,          "dry",
    "MED",    "Drip",      0.6
  )
  for (m in c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006")) {
    o1 <- whep::calculate_soil_n2o(x_n2o, method = m)
    o2 <- whep::calculate_soil_n2o(
      dplyr::mutate(x_n2o, n_input_t = .data$n_input_t * k),
      method = m
    )
    testthat::expect_equal(
      o2$n2o_direct_n_t,
      o1$n2o_direct_n_t * k,
      tolerance = 1e-12
    )
  }
  for (m in c("ipcc2019", "ipcc2019_atl_med")) {
    o1 <- whep::calculate_indirect_n2o_nh3(x_n2o, method = m)
    o2 <- whep::calculate_indirect_n2o_nh3(
      dplyr::mutate(x_n2o, nh3_n_t = .data$nh3_n_t * k),
      method = m
    )
    testthat::expect_equal(
      o2$n2o_indirect_nh3_n_t,
      o1$n2o_indirect_nh3_n_t * k,
      tolerance = 1e-12
    )
  }

  # Leaching: Meisinger (with carry-over & pool), FracLEACH, and IMAGE-GNM
  x_ms <- .leach_rows(
    2L,
    cell = "c1",
    year = c(2010L, 2011L),
    n_surplus_t = c(80, 120)
  )
  pool1 <- tibble::tibble(cell = "c1", retained_profile_n_t = 15)
  pool2 <- tibble::tibble(cell = "c1", retained_profile_n_t = 15 * k)
  for (tr in c("swat_mixing", "swat_uniform", "burns", "unlimited")) {
    o1 <- whep::calculate_n_leaching(
      x_ms,
      drainage_mm = c(300, 600),
      transport = tr,
      carry_over_by = "cell",
      initial_retained_pool = pool1
    )
    o2 <- whep::calculate_n_leaching(
      dplyr::mutate(x_ms, n_surplus_t = .data$n_surplus_t * k),
      drainage_mm = c(300, 600),
      transport = tr,
      carry_over_by = "cell",
      initial_retained_pool = pool2
    )
    testthat::expect_equal(o2$no3_n_t, o1$no3_n_t * k, tolerance = 1e-12)
    testthat::expect_equal(
      o2$denitrification_n_t,
      o1$denitrification_n_t * k,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      o2$retained_profile_n_t,
      o1$retained_profile_n_t * k,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      o2$n2o_indirect_no3_n_t,
      o1$n2o_indirect_no3_n_t * k,
      tolerance = 1e-12
    )
  }

  x_fl <- tibble::tribble(
    ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime, ~water_regime,
    30,           100,                "wet",            "rainfed",
    10,           100,                "dry",            "irrigated",
    50,           100,                "dry",            "rainfed"
  )
  for (m in c("ipcc_fracleach", "fracleach_surplus")) {
    o1 <- whep::calculate_n_leaching(x_fl, method = m)
    o2 <- whep::calculate_n_leaching(
      dplyr::mutate(
        x_fl,
        n_surplus_t = .data$n_surplus_t * k,
        n_input_for_n2o_t = .data$n_input_for_n2o_t * k
      ),
      method = m
    )
    testthat::expect_equal(o2$no3_n_t, o1$no3_n_t * k, tolerance = 1e-12)
    testthat::expect_equal(
      o2$denitrification_n_t,
      o1$denitrification_n_t * k,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      o2$retained_profile_n_t,
      o1$retained_profile_n_t * k,
      tolerance = 1e-12
    )
  }

  x_gnm <- .gnm_rows(
    2L,
    land_use = c("Cropland", "Grassland"),
    surface_runoff_fraction = c(0.2, 0.3),
    slope_m_per_km = c(10, 15)
  )
  g1 <- whep::calculate_n_leaching(x_gnm, method = "image_gnm")
  g2 <- whep::calculate_n_leaching(
    dplyr::mutate(
      x_gnm,
      n_surplus_t = .data$n_surplus_t * k,
      n_input_std_t = .data$n_input_std_t * k,
      nh3_n_t = .data$nh3_n_t * k
    ),
    method = "image_gnm"
  )
  testthat::expect_equal(g2$no3_n_t, g1$no3_n_t * k, tolerance = 1e-12)
  testthat::expect_equal(
    g2$surface_runoff_n_t,
    g1$surface_runoff_n_t * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    g2$denitrification_n_t,
    g1$denitrification_n_t * k,
    tolerance = 1e-12
  )
  # Erosion depends on area and SOC, not N inputs.
  testthat::expect_identical(g2$erosion_n_t, g1$erosion_n_t)
  g_area <- whep::calculate_n_leaching(
    dplyr::mutate(x_gnm, area_ha = .data$area_ha * k),
    method = "image_gnm"
  )
  testthat::expect_equal(
    g_area$erosion_n_t,
    g1$erosion_n_t * k,
    tolerance = 1e-12
  )
})

testthat::test_that("transport ordering, monotonicity, steady-state fixed point, and vadose rules hold", {
  # SWAT uniform < SWAT mixing < 1 for all positive drainage, ratio -> 0.5 as D -> 0+
  d_vals <- c(1e-7, 1, 50, 200, 600, 2000)
  f_mix <- whep:::.leaching_f_swat(
    d_vals,
    rep(0.45, length(d_vals)),
    rep(100, length(d_vals))
  )
  f_uni <- whep:::.leaching_f_swat_uniform(
    d_vals,
    rep(0.45, length(d_vals)),
    rep(100, length(d_vals))
  )
  f_brn <- whep:::.leaching_f_burns(
    d_vals,
    rep(0.30, length(d_vals)),
    rep(100, length(d_vals))
  )

  testthat::expect_true(all(f_uni > 0 & f_uni < f_mix & f_mix < 1))
  testthat::expect_true(all(f_brn >= 0 & f_brn < 1))
  testthat::expect_true(all(diff(f_mix) > 0))
  testthat::expect_true(all(diff(f_uni) > 0))
  testthat::expect_true(all(diff(f_brn) > 0))
  testthat::expect_equal(f_uni[[1L]] / f_mix[[1L]], 0.5, tolerance = 1e-6)

  # Deeper root zone strictly decreases transport across all three finite models.
  depths <- c(30, 60, 100, 150)
  d200 <- rep(200, length(depths))
  testthat::expect_true(all(
    diff(whep:::.leaching_f_swat(d200, 0.45, depths)) < 0
  ))
  testthat::expect_true(all(
    diff(whep:::.leaching_f_swat_uniform(d200, 0.45, depths)) < 0
  ))
  testthat::expect_true(all(
    diff(whep:::.leaching_f_burns(d200, 0.30, depths)) < 0
  ))

  # Steady-state fixed-point invariant and zero-start monotonic convergence
  # across all finite transports.
  x_5yr <- .leach_rows(5L, cell = "a", year = seq.int(2010L, 2014L))
  for (tr in c("swat_mixing", "swat_uniform", "burns")) {
    ss <- whep::calculate_n_leaching(
      x_5yr,
      drainage_mm = 250,
      transport = tr,
      carry_over_by = "cell",
      initial_pool = "steady_state"
    )
    .expect_leaching_closes(ss)
    testthat::expect_equal(
      ss$retained_profile_n_t,
      ss$retained_carried_in_n_t,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      ss$no3_n_t,
      rep(ss$no3_n_t[[1L]], 5L),
      tolerance = 1e-12
    )

    z0 <- whep::calculate_n_leaching(
      x_5yr,
      drainage_mm = 250,
      transport = tr,
      carry_over_by = "cell",
      initial_pool = "zero"
    )
    .expect_leaching_closes(z0)
    testthat::expect_true(all(diff(z0$no3_n_t) >= -1e-12))
    testthat::expect_true(all(diff(z0$retained_profile_n_t) >= -1e-12))
    testthat::expect_true(all(z0$no3_n_t <= ss$no3_n_t + 1e-12))
    # Multi-year telescope mass closure.
    testthat::expect_equal(
      sum(z0$n_surplus_t) + z0$retained_carried_in_n_t[[1L]],
      sum(z0$no3_n_t + z0$denitrification_n_t) + z0$retained_profile_n_t[[5L]],
      tolerance = 1e-12
    )
  }

  # Transport leaching ordering on a single-year zero-start drained row:
  # swat_uniform < swat_mixing < unlimited.
  x1 <- .leach_rows(1L)
  l_uni <- whep::calculate_n_leaching(
    x1,
    drainage_mm = 250,
    transport = "swat_uniform",
    initial_pool = "zero"
  )$no3_n_t
  l_mix <- whep::calculate_n_leaching(
    x1,
    drainage_mm = 250,
    transport = "swat_mixing",
    initial_pool = "zero"
  )$no3_n_t
  l_unl <- whep::calculate_n_leaching(
    x1,
    drainage_mm = 250,
    transport = "unlimited",
    initial_pool = "zero"
  )$no3_n_t
  testthat::expect_lt(l_uni, l_mix)
  testthat::expect_lt(l_mix, l_unl)

  # LPJmL negative float residue (-0.05 mm) matches exact 0 mm drainage under
  # both none_class options, and deep vadose storage survives a waterlogged dry year.
  for (nc in c("retention", "waterlogged")) {
    o_neg <- whep::calculate_n_leaching(
      x1,
      drainage_mm = -0.05,
      none_class = nc
    )
    o_zero <- whep::calculate_n_leaching(x1, drainage_mm = 0, none_class = nc)
    testthat::expect_identical(o_neg, o_zero)
  }
  x_wl <- .leach_rows(2L, cell = "a", year = c(2010L, 2011L))
  o_wl <- whep::calculate_n_leaching(
    x_wl,
    drainage_mm = c(0, 600),
    none_class = "waterlogged",
    carry_over_by = "cell",
    initial_retained_pool = tibble::tibble(
      cell = "a",
      retained_profile_n_t = 25
    )
  )
  .expect_leaching_closes(o_wl)
  testthat::expect_equal(o_wl$no3_n_t[[1L]], 0)
  testthat::expect_equal(o_wl$denitrification_n_t[[1L]], 100)
  testthat::expect_equal(o_wl$retained_profile_n_t[[1L]], 25)
  testthat::expect_equal(o_wl$retained_carried_in_n_t[[2L]], 25)

  # C:N attenuation monotonicity, bounds, and land_use span difference.
  cn_crop <- tibble::tibble(
    land_use = "Cropland",
    cn_input = c(NA_real_, 10, 15, 25, 45, 500)
  )
  cn_other <- dplyr::mutate(cn_crop, land_use = "Other")
  a_crop <- whep:::.leaching_a_cn(cn_crop)
  a_other <- whep:::.leaching_a_cn(cn_other)
  testthat::expect_identical(a_crop[1:3], c(0, 0, 0))
  testthat::expect_true(all(diff(a_crop) >= 0))
  testthat::expect_true(all(a_crop >= 0 & a_crop <= 0.98))
  testthat::expect_equal(a_crop[[6L]], 0.98, tolerance = 1e-12)
  # Other land use has the steeper span (60 vs 120), doubling attenuation before cap.
  testthat::expect_equal(a_other[[4L]], 2 * a_crop[[4L]], tolerance = 1e-12)
})

testthat::test_that("loss functions are idempotent, permutation-invariant, and accept drainage column names", {
  # NH3 idempotency (pre-existing nh3_n_t is overwritten identically)
  x_nh3 <- tibble::tibble(
    n_input_t = c(25, 60, 15),
    fert_type = c("Synthetic", "Solid", "Recycling")
  )
  nh3_1 <- whep::calculate_nh3(x_nh3, method = "ipcc")
  nh3_2 <- whep::calculate_nh3(nh3_1, method = "ipcc")
  testthat::expect_identical(nh3_2, nh3_1)

  # Direct and indirect N2O idempotency & permutation invariance
  x_n2o <- tibble::tribble(
    ~id, ~n_input_t, ~nh3_n_t, ~fert_type,  ~item_cbs_code, ~moisture_regime,
    ~climate, ~irrig_type, ~excreta_cpp_share,
    1L,  30,         3.3,      "Synthetic", 2511L,          "wet",
    "ATL",    "Tier_1",    NA_real_,
    2L,  45,         9.45,     "Solid",     2807L,          "dry",
    "MED",    "Drip",      NA_real_,
    3L,  20,         4.2,      "Excreta",   3000L,          "wet",
    "ATL",    "Tier_1",    0.35
  )
  perm <- c(3L, 1L, 2L)
  for (m in c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006")) {
    o1 <- whep::calculate_soil_n2o(x_n2o, method = m)
    o2 <- whep::calculate_soil_n2o(o1, method = m)
    testthat::expect_identical(o2, o1)
    op <- whep::calculate_soil_n2o(x_n2o[perm, ], method = m)
    testthat::expect_identical(
      dplyr::arrange(op, .data$id),
      dplyr::arrange(o1, .data$id)
    )
  }
  for (m in c("ipcc2019", "ipcc2019_atl_med")) {
    o1 <- whep::calculate_indirect_n2o_nh3(x_n2o, method = m)
    o2 <- whep::calculate_indirect_n2o_nh3(o1, method = m)
    testthat::expect_identical(o2, o1)
    op <- whep::calculate_indirect_n2o_nh3(x_n2o[perm, ], method = m)
    testthat::expect_identical(
      dplyr::arrange(op, .data$id),
      dplyr::arrange(o1, .data$id)
    )
  }

  # Leaching: drainage_mm as column name equals vector, idempotency on Meisinger
  # & FracLEACH, and IMAGE-GNM refuses re-run on its own output.
  x_ms <- .leach_rows(
    4L,
    id = seq_len(4L),
    cell = c("a", "b", "a", "b"),
    year = c(2010L, 2010L, 2011L, 2011L),
    n_surplus_t = c(80, 50, 90, 40),
    drain_col = c(300, 150, 600, 0)
  )
  pool <- tibble::tibble(cell = c("a", "b"), retained_profile_n_t = c(10, 5))
  o_vec <- whep::calculate_n_leaching(
    x_ms,
    drainage_mm = x_ms$drain_col,
    carry_over_by = "cell",
    initial_retained_pool = pool
  )
  o_col <- whep::calculate_n_leaching(
    x_ms,
    drainage_mm = "drain_col",
    carry_over_by = "cell",
    initial_retained_pool = pool
  )
  testthat::expect_identical(o_col, o_vec)
  testthat::expect_identical(
    whep::calculate_n_leaching(
      o_col,
      drainage_mm = "drain_col",
      carry_over_by = "cell",
      initial_retained_pool = pool
    ),
    o_col
  )
  p4 <- c(4L, 2L, 1L, 3L)
  o_perm <- whep::calculate_n_leaching(
    x_ms[p4, ],
    drainage_mm = "drain_col",
    carry_over_by = "cell",
    initial_retained_pool = pool
  )
  testthat::expect_identical(
    dplyr::arrange(o_perm, .data$id),
    dplyr::arrange(o_col, .data$id)
  )

  # Non-existent drainage_mm column name aborts cleanly.
  testthat::expect_error(
    whep::calculate_n_leaching(x_ms, drainage_mm = "no_such_col"),
    class = "whep_missing_leaching_driver"
  )

  # IMAGE-GNM explicitly refuses re-running on output containing surface_runoff_n_t.
  g1 <- whep::calculate_n_leaching(.gnm_rows(), method = "image_gnm")
  testthat::expect_error(
    whep::calculate_n_leaching(g1, method = "image_gnm"),
    class = "whep_gnm_runoff_supplied"
  )
})

testthat::test_that("calculate_nh3 wind_source = 'lpjml' works offline via preloaded or mocked wind", {
  x_mix <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(50.25, 50.25),
    year = c(2010L, 2010L),
    n_input_t = c(100, 50),
    fert_type = c("Synthetic", "Liquid"),
    manner_fertiliser = c("Urea", "cattle_slurry"),
    soil_ph = c(6.5, NA_real_),
    rate_kg_ha = c(100, NA_real_),
    rainfall_mm = c(0, 40),
    irrigated = c(FALSE, FALSE),
    temp_c = c(15, 15),
    temp_c_annual_mean = c(13, 13),
    technique = c(NA_character_, "Broadcast"),
    system = c(NA_character_, "Arable"),
    incorporation_delay_h = c(NA_real_, Inf),
    species = c(NA_character_, "Cattle")
  )
  wind_tbl <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2010L,
    month = seq_len(12L),
    windspeed_ms = rep(3.0, 12L)
  )

  # Preloaded wind matches explicit windspeed_ms on organic row and ignores on synthetic.
  out_lp <- whep::calculate_nh3(
    x_mix,
    method = "manner",
    wind_source = "lpjml",
    wind = wind_tbl
  )
  out_ref <- whep::calculate_nh3(
    dplyr::mutate(x_mix, windspeed_ms = c(NA_real_, 3.0)),
    method = "manner"
  )
  testthat::expect_equal(out_lp$nh3_n_t, out_ref$nh3_n_t, tolerance = 1e-12)
  testthat::expect_identical(
    out_lp$method_windspeed,
    c("not_used_synthetic", "lpjml_annual_mean")
  )

  # Restricted wind marks a public x as restricted.
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  out_rw <- whep::calculate_nh3(
    x_mix,
    method = "manner",
    wind_source = "lpjml",
    wind = whep::whep_carry_access(wind_tbl, tag)
  )
  testthat::expect_identical(whep::whep_data_access(out_rw), "restricted")

  # Mocked read_lpjml_wind works offline with wind = NULL.
  called <- new.env(parent = emptyenv())
  called$n <- 0L
  testthat::local_mocked_bindings(
    read_lpjml_wind = function(...) {
      called$n <- called$n + 1L
      wind_tbl
    },
    .package = "whep"
  )
  out_mock <- whep::calculate_nh3(
    x_mix[2L, ],
    method = "manner_default",
    wind_source = "lpjml"
  )
  testthat::expect_identical(called$n, 1L)
  testthat::expect_equal(
    out_mock$nh3_n_t,
    whep::calculate_nh3(
      dplyr::mutate(x_mix[2L, ], windspeed_ms = 3.0),
      method = "manner_default"
    )$nh3_n_t,
    tolerance = 1e-12
  )

  # method = "ipcc" ignores wind_source = "lpjml" without calling read_lpjml_wind.
  out_ipcc <- whep::calculate_nh3(
    tibble::tibble(n_input_t = 10, fert_type = "Synthetic"),
    method = "ipcc",
    wind_source = "lpjml"
  )
  testthat::expect_identical(called$n, 1L)
  testthat::expect_equal(out_ipcc$nh3_n_t, 1.1, tolerance = 1e-12)
})

testthat::test_that("loss functions validate arguments, keep data.table inputs immutable, and preserve access", {
  x_min <- tibble::tibble(n_input_t = 10, fert_type = "Synthetic")

  # Invalid enum arguments abort via rlang::arg_match.
  testthat::expect_error(
    whep::calculate_nh3(x_min, method = "bad_method"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_nh3(x_min, wind_source = "era5"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(x_min, method = "bad_method"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x_min, method = "bad_method"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x_min, transport = "bad_transport"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x_min, none_class = "bad_none"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x_min, initial_pool = "bad_pool"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(x_min, method = "bad_method"),
    class = "rlang_error"
  )

  # data.table parity and zero in-place mutation across loss functions.
  tbl_nh3 <- tibble::tibble(
    n_input_t = c(40, 80),
    fert_type = c("Liquid", "Solid"),
    manner_fertiliser = c("cattle_slurry", "FYM"),
    rainfall_mm = c(10, 40),
    irrigated = c(FALSE, FALSE),
    windspeed_ms = c(2.5, 3.5),
    technique = c("Broadcast", "Broadcast"),
    system = c("Arable", "Grassland"),
    temp_c = c(15, 16),
    incorporation_delay_h = c(24, Inf),
    species = c("Cattle", "Cattle")
  )
  dt_nh3 <- data.table::as.data.table(tbl_nh3)
  h_nh3 <- rlang::hash(dt_nh3)
  for (m in c("ipcc", "manner", "manner_default")) {
    o_dt <- whep::calculate_nh3(dt_nh3, method = m)
    o_tb <- whep::calculate_nh3(tbl_nh3, method = m)
    testthat::expect_s3_class(o_dt, "tbl_df")
    testthat::expect_equal(o_dt$nh3_n_t, o_tb$nh3_n_t, tolerance = 1e-12)
    testthat::expect_identical(o_dt$method_nh3, o_tb$method_nh3)
  }
  testthat::expect_identical(rlang::hash(dt_nh3), h_nh3)

  tbl_n2o <- tibble::tibble(
    n_input_t = c(50, 30),
    nh3_n_t = c(5.5, 6.3),
    fert_type = c("Synthetic", "Solid"),
    item_cbs_code = c(2511L, 2511L),
    moisture_regime = c("wet", "dry"),
    climate = c("ATL", "MED"),
    irrig_type = c("Tier_1", "Drip")
  )
  dt_n2o <- data.table::as.data.table(tbl_n2o)
  h_n2o <- rlang::hash(dt_n2o)
  for (m in c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006")) {
    o_dt <- whep::calculate_soil_n2o(dt_n2o, method = m)
    o_tb <- whep::calculate_soil_n2o(tbl_n2o, method = m)
    testthat::expect_s3_class(o_dt, "tbl_df")
    testthat::expect_equal(
      o_dt$n2o_direct_n_t,
      o_tb$n2o_direct_n_t,
      tolerance = 1e-12
    )
  }
  for (m in c("ipcc2019", "ipcc2019_atl_med")) {
    o_dt <- whep::calculate_indirect_n2o_nh3(dt_n2o, method = m)
    o_tb <- whep::calculate_indirect_n2o_nh3(tbl_n2o, method = m)
    testthat::expect_s3_class(o_dt, "tbl_df")
    testthat::expect_equal(
      o_dt$n2o_indirect_nh3_n_t,
      o_tb$n2o_indirect_nh3_n_t,
      tolerance = 1e-12
    )
  }
  testthat::expect_identical(rlang::hash(dt_n2o), h_n2o)

  tbl_leach <- .gnm_rows(2L, cell = "a", year = c(2010L, 2011L)) |>
    dplyr::mutate(
      n_input_for_n2o_t = 150,
      fert_type = "Solid",
      moisture_regime = "wet",
      climate = "MED",
      irrig_cat = "Rainfed",
      cn_input = NA_real_,
      tillage = "Not_specified",
      som_share = 0.06,
      root_depth_cm = 100,
      soil_porosity = 0.45
    )
  dt_leach <- data.table::as.data.table(tbl_leach)
  h_leach <- rlang::hash(dt_leach)
  for (m in c(
    "meisinger_drainage",
    "ipcc_fracleach",
    "fracleach_surplus",
    "image_gnm"
  )) {
    cb <- if (m == "meisinger_drainage") "cell" else NULL
    o_dt <- whep::calculate_n_leaching(
      dt_leach,
      drainage_mm = 600,
      method = m,
      carry_over_by = cb
    )
    o_tb <- whep::calculate_n_leaching(
      tbl_leach,
      drainage_mm = 600,
      method = m,
      carry_over_by = cb
    )
    testthat::expect_s3_class(o_dt, "tbl_df")
    testthat::expect_equal(o_dt$no3_n_t, o_tb$no3_n_t, tolerance = 1e-12)
  }
  testthat::expect_identical(rlang::hash(dt_leach), h_leach)

  # Restricted provenance via data_access column and remaining methods,
  # plus unmarked public inputs stay "unknown".
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  mark <- function(df) whep::whep_carry_access(df, tag)

  testthat::expect_identical(
    whep::whep_data_access(
      whep::calculate_soil_n2o(mark(tbl_n2o), method = "ipcc2019_atl_med")
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep::calculate_n_leaching(mark(tbl_leach), method = "fracleach_surplus")
    ),
    "restricted"
  )
  col_r <- dplyr::mutate(tbl_n2o, data_access = "restricted")
  testthat::expect_identical(
    whep::whep_data_access(whep::calculate_nh3(col_r, method = "ipcc")),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep::calculate_soil_n2o(
      col_r,
      method = "ipcc2019"
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep::calculate_indirect_n2o_nh3(col_r, method = "ipcc2019")
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep::calculate_nh3(tbl_n2o, method = "ipcc")),
    "unknown"
  )
})

testthat::test_that("calculate_n_leaching(meisinger_drainage) handles data.table x and initial_retained_pool", {
  x_tbl <- tibble::tibble(
    cell = c("a", "a"),
    year = c(2010L, 2011L),
    n_surplus_t = c(100, 100),
    fert_type = "Solid",
    climate = "MED",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = NA_real_,
    tillage = "Not_specified",
    som_share = 0.06,
    root_depth_cm = 100,
    soil_porosity = 0.45
  )
  pool_tbl <- tibble::tibble(cell = "a", retained_profile_n_t = 5)
  x_dt <- data.table::as.data.table(x_tbl)
  pool_dt <- data.table::as.data.table(pool_tbl)
  h_x <- rlang::hash(x_dt)
  h_p <- rlang::hash(pool_dt)

  ref <- whep::calculate_n_leaching(
    x_tbl,
    600,
    carry_over_by = "cell",
    initial_retained_pool = pool_tbl
  )
  got_p <- whep::calculate_n_leaching(
    x_tbl,
    600,
    carry_over_by = "cell",
    initial_retained_pool = pool_dt
  )
  got_x <- whep::calculate_n_leaching(
    x_dt,
    600,
    carry_over_by = "cell",
    initial_retained_pool = pool_tbl
  )
  got_both <- whep::calculate_n_leaching(
    x_dt,
    600,
    carry_over_by = "cell",
    initial_retained_pool = pool_dt
  )

  testthat::expect_identical(got_p, ref)
  testthat::expect_identical(got_x, ref)
  testthat::expect_identical(got_both, ref)
  testthat::expect_identical(rlang::hash(x_dt), h_x)
  testthat::expect_identical(rlang::hash(pool_dt), h_p)
})

testthat::test_that("loss functions strip .internal.selfref on data.table inputs", {
  nh3_tbl <- tibble::tibble(
    n_input_t = 10,
    fert_type = "Liquid",
    manner_fertiliser = "cattle_slurry",
    rainfall_mm = 10,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf,
    species = "Cattle"
  )
  nh3_dt <- data.table::as.data.table(nh3_tbl)
  for (m in c("ipcc", "manner", "manner_default")) {
    o_dt <- whep::calculate_nh3(nh3_dt, method = m)
    o_tb <- whep::calculate_nh3(nh3_tbl, method = m)
    testthat::expect_null(attr(o_dt, ".internal.selfref", exact = TRUE))
    testthat::expect_identical(o_dt, o_tb)
  }

  n2o_tbl <- tibble::tibble(
    n_input_t = 10,
    nh3_n_t = 2.1,
    fert_type = "Solid",
    item_cbs_code = 2511L,
    moisture_regime = "wet",
    climate = "MED",
    irrig_type = "Drip"
  )
  n2o_dt <- data.table::as.data.table(n2o_tbl)
  for (m in c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006")) {
    o_dt <- whep::calculate_soil_n2o(n2o_dt, method = m)
    o_tb <- whep::calculate_soil_n2o(n2o_tbl, method = m)
    testthat::expect_null(attr(o_dt, ".internal.selfref", exact = TRUE))
    testthat::expect_identical(o_dt, o_tb)
  }
  for (m in c("ipcc2019", "ipcc2019_atl_med")) {
    o_dt <- whep::calculate_indirect_n2o_nh3(n2o_dt, method = m)
    o_tb <- whep::calculate_indirect_n2o_nh3(n2o_tbl, method = m)
    testthat::expect_null(attr(o_dt, ".internal.selfref", exact = TRUE))
    testthat::expect_identical(o_dt, o_tb)
  }

  leach_tbl <- tibble::tibble(
    cell = "a",
    year = 2010L,
    n_surplus_t = 80,
    n_input_for_n2o_t = 100,
    n_input_std_t = 100,
    nh3_n_t = 10,
    area_ha = 100,
    runoff_mm = 200,
    surface_runoff_fraction = 0.2,
    slope_m_per_km = 5,
    moisture_regime = "wet",
    water_regime = "rainfed",
    fert_type = "Solid",
    climate = "MED",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = NA_real_,
    tillage = "Not_specified",
    som_share = 0.06,
    root_depth_cm = 100,
    soil_porosity = 0.45,
    temp_c_annual_mean = 15,
    soil_field_capacity = 0.29,
    soil_wilting_point = 0.14,
    soil_texture_class = "medium",
    soil_drainage_class = "moderately_well_drained",
    soil_organic_carbon_pct = 2
  )
  leach_dt <- data.table::as.data.table(leach_tbl)
  for (m in c(
    "meisinger_drainage",
    "ipcc_fracleach",
    "fracleach_surplus",
    "image_gnm"
  )) {
    o_dt <- whep::calculate_n_leaching(leach_dt, drainage_mm = 600, method = m)
    o_tb <- whep::calculate_n_leaching(leach_tbl, drainage_mm = 600, method = m)
    testthat::expect_null(attr(o_dt, ".internal.selfref", exact = TRUE))
    testthat::expect_identical(o_dt, o_tb)
  }
})

testthat::test_that("meisinger_drainage aborts cleanly on NA tillage for Synthetic rows", {
  x <- tibble::tibble(
    n_surplus_t = 100,
    fert_type = "Synthetic",
    climate = "MED",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = NA_real_,
    tillage = NA_character_,
    som_share = 0.06,
    root_depth_cm = 100,
    soil_porosity = 0.45
  )
  err <- testthat::expect_error(
    whep::calculate_n_leaching(x, drainage_mm = 600),
    "Tillage"
  )
  testthat::expect_false(
    grepl("missing value where TRUE/FALSE needed", conditionMessage(err))
  )
})

testthat::test_that("meisinger_drainage rejects empty or NA carry_over_by with whep_leaching_carry_key", {
  x <- tibble::tibble(
    year = 2010L,
    n_surplus_t = 100,
    fert_type = "Solid",
    climate = "MED",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = NA_real_,
    tillage = "Not_specified",
    som_share = 0.06,
    root_depth_cm = 100,
    soil_porosity = 0.45
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x, 600, carry_over_by = character(0)),
    class = "whep_leaching_carry_key"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x, 600, carry_over_by = NA_character_),
    class = "whep_leaching_carry_key"
  )
})

testthat::test_that("leaching driver checks reject Inf and sub-0 K values", {
  x_meis <- tibble::tibble(
    n_surplus_t = 100,
    fert_type = "Solid",
    climate = "MED",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = NA_real_,
    tillage = "Not_specified",
    som_share = 0.06,
    root_depth_cm = 100,
    soil_porosity = 0.45,
    soil_field_capacity = 0.30
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::mutate(x_meis, root_depth_cm = Inf),
      drainage_mm = 600
    ),
    class = "whep_leaching_driver_value"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::mutate(x_meis, soil_porosity = Inf),
      drainage_mm = 600
    ),
    class = "whep_leaching_driver_value"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::mutate(x_meis, soil_field_capacity = Inf),
      drainage_mm = 600,
      transport = "burns"
    ),
    class = "whep_leaching_driver_value"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(x_meis, drainage_mm = Inf),
    class = "whep_leaching_driver_value"
  )

  x_gnm <- tibble::tibble(
    n_surplus_t = 100,
    n_input_std_t = 120,
    nh3_n_t = 10,
    area_ha = 100,
    runoff_mm = 100,
    surface_runoff_fraction = 0.2,
    slope_m_per_km = 5,
    land_use = "Cropland",
    temp_c_annual_mean = 15,
    soil_field_capacity = 0.29,
    soil_wilting_point = 0.14,
    soil_texture_class = "medium",
    soil_drainage_class = "moderately_well_drained",
    soil_organic_carbon_pct = 2
  )
  for (col in c(
    "n_surplus_t",
    "n_input_std_t",
    "nh3_n_t",
    "area_ha",
    "soil_organic_carbon_pct",
    "slope_m_per_km"
  )) {
    bad_tbl <- x_gnm
    bad_tbl[[col]] <- Inf
    testthat::expect_error(
      whep::calculate_n_leaching(bad_tbl, method = "image_gnm"),
      class = "whep_leaching_driver_value"
    )
  }
  for (bad_t in c(-273.15, -300)) {
    testthat::expect_error(
      whep::calculate_n_leaching(
        dplyr::mutate(x_gnm, temp_c_annual_mean = bad_t),
        method = "image_gnm"
      ),
      class = "whep_leaching_driver_value"
    )
  }
})

testthat::test_that("loss functions abort clearly on missing required columns including 0-row inputs", {
  # calculate_indirect_n2o_nh3
  for (m in c("ipcc2019", "ipcc2019_atl_med")) {
    x0 <- tibble::tibble(moisture_regime = character(), climate = character())
    x1 <- tibble::tibble(moisture_regime = "wet", climate = "ATL")
    testthat::expect_error(
      whep::calculate_indirect_n2o_nh3(x0, method = m),
      class = "whep_indirect_n2o_columns"
    )
    testthat::expect_error(
      whep::calculate_indirect_n2o_nh3(x1, method = m),
      class = "whep_indirect_n2o_columns"
    )
  }

  # calculate_nh3
  testthat::expect_error(
    whep::calculate_nh3(
      tibble::tibble(fert_type = character()),
      method = "ipcc"
    ),
    class = "whep_nh3_columns"
  )
  testthat::expect_error(
    whep::calculate_nh3(tibble::tibble(n_input_t = double()), method = "ipcc"),
    class = "whep_nh3_columns"
  )
  x_man <- tibble::tibble(
    manner_fertiliser = "cattle_slurry",
    rainfall_mm = 10,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf,
    species = "Cattle"
  )
  testthat::expect_error(
    whep::calculate_nh3(x_man[0L, ], method = "manner"),
    class = "whep_nh3_columns"
  )
  testthat::expect_error(
    whep::calculate_nh3(x_man, method = "manner"),
    class = "whep_nh3_columns"
  )
  testthat::expect_error(
    whep::calculate_nh3(x_man[0L, ], method = "manner_default"),
    class = "whep_nh3_columns"
  )

  # calculate_soil_n2o
  x_n2o <- tibble::tibble(
    fert_type = "Solid",
    item_cbs_code = 2511L,
    moisture_regime = "wet",
    climate = "MED",
    irrig_type = "Drip"
  )
  for (m in c("ipcc2019", "ipcc2019_atl_med", "aguilera", "ipcc2006")) {
    testthat::expect_error(
      whep::calculate_soil_n2o(x_n2o[0L, ], method = m),
      class = "whep_soil_n2o_columns"
    )
    testthat::expect_error(
      whep::calculate_soil_n2o(x_n2o, method = m),
      class = "whep_soil_n2o_columns"
    )
  }
  x_n2o_full <- dplyr::mutate(x_n2o, n_input_t = 10)
  for (col in c("fert_type", "climate", "irrig_type")) {
    testthat::expect_error(
      whep::calculate_soil_n2o(
        dplyr::select(x_n2o_full, -dplyr::all_of(col)),
        method = "aguilera"
      ),
      class = "whep_soil_n2o_columns"
    )
  }
  for (col in c("climate", "irrig_type")) {
    testthat::expect_error(
      whep::calculate_soil_n2o(
        dplyr::select(x_n2o_full, -dplyr::all_of(col)),
        method = "ipcc2006"
      ),
      class = "whep_soil_n2o_columns"
    )
  }

  # calculate_n_leaching
  x_fl <- tibble::tibble(
    moisture_regime = "wet",
    n_input_for_n2o_t = 100
  )
  for (m in c("ipcc_fracleach", "fracleach_surplus")) {
    testthat::expect_error(
      whep::calculate_n_leaching(x_fl[0L, ], method = m),
      class = "whep_leaching_columns"
    )
    testthat::expect_error(
      whep::calculate_n_leaching(x_fl, method = m),
      class = "whep_leaching_columns"
    )
  }
  x_meis <- tibble::tibble(
    n_surplus_t = 100,
    fert_type = "Solid",
    climate = "MED",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = NA_real_,
    tillage = "Not_specified",
    som_share = 0.06,
    root_depth_cm = 100,
    soil_porosity = 0.45
  )
  for (col in c(
    "n_surplus_t",
    "fert_type",
    "climate",
    "irrig_cat",
    "land_use",
    "cn_input",
    "tillage",
    "som_share"
  )) {
    testthat::expect_error(
      whep::calculate_n_leaching(
        dplyr::select(x_meis[0L, ], -dplyr::all_of(col)),
        drainage_mm = numeric()
      ),
      class = "whep_leaching_columns"
    )
    testthat::expect_error(
      whep::calculate_n_leaching(
        dplyr::select(x_meis, -dplyr::all_of(col)),
        drainage_mm = 600
      ),
      class = "whep_leaching_columns"
    )
  }
})

testthat::test_that("MANNER organic path aborts cleanly on unsupported (species, manure_stream) pairs", {
  x <- tibble::tibble(
    n_input_t = 100,
    fert_type = "Liquid",
    manner_fertiliser = "cattle_slurry",
    rainfall_mm = 10,
    irrigated = FALSE,
    windspeed_ms = 3,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = Inf,
    species = "Sheep"
  )
  testthat::expect_error(
    whep::calculate_nh3(x, method = "manner"),
    class = "whep_error_nh3_species_stream"
  )
  testthat::expect_error(
    whep::calculate_nh3(
      dplyr::select(x, -"technique", -"incorporation_delay_h"),
      method = "manner_default"
    ),
    class = "whep_error_nh3_species_stream"
  )
})

testthat::test_that("calculate_nh3(method = \"ipcc\") preserves NA on Recycling/SOM and validates fert_type", {
  na_tbl <- tibble::tribble(
    ~n_input_t, ~fert_type,
    10,         "Recycling",
    0,          "SOM",
    NA_real_,   "Recycling",
    NA_real_,   "SOM",
    10,         "Synthetic",
    10,         "Solid",
    10,         "Liquid",
    10,         "Human",
    10,         "Excreta",
    10,         "Excreta_cattle_monog",
    10,         "Excreta_other"
  )
  out <- whep::calculate_nh3(na_tbl, method = "ipcc")
  testthat::expect_equal(
    out$nh3_n_t,
    c(0, 0, NA_real_, NA_real_, 1.1, rep(2.1, 6L))
  )

  # 0-row tibble passes cleanly with expected schema.
  out0 <- whep::calculate_nh3(na_tbl[0L, ], method = "ipcc")
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_identical(out0$nh3_n_t, double())

  # Legacy "Urban" maps to "Human" with deprecation warning.
  leg <- tibble::tibble(n_input_t = 10, fert_type = "Urban")
  testthat::expect_warning(
    out_leg <- whep::calculate_nh3(leg, method = "ipcc"),
    class = "whep_urban_fert_type_deprecated"
  )
  testthat::expect_equal(out_leg$nh3_n_t, 2.1)

  # NA, non-volatilising inputs outside Eq. 11.9, and typos abort cleanly.
  for (bad_ft in c(NA_character_, "BNF", "Deposition", "synthetic", "Bogus")) {
    bad_tbl <- tibble::tibble(n_input_t = 10, fert_type = bad_ft)
    testthat::expect_error(
      whep::calculate_nh3(bad_tbl, method = "ipcc"),
      class = "whep_nh3_fert_type"
    )
  }
})

testthat::test_that("calculate_nh3(method = 'manner') fast paths match canonical validation on incorporation_delay_h and soil_ph", {
  org_base <- tibble::tibble(
    n_input_t = 10,
    manner_fertiliser = "cattle_slurry",
    species = "Cattle",
    rainfall_mm = 30,
    irrigated = FALSE,
    windspeed_ms = 2,
    technique = "Broadcast",
    system = "Arable",
    temp_c = 15,
    incorporation_delay_h = 24
  )

  # Invalid organic incorporation_delay_h values must abort as in
  # calculate_manner_nh3().
  for (bad_d in list(-5, -0.1, NaN, -Inf, "2", TRUE)) {
    bad_row <- org_base
    bad_row$incorporation_delay_h <- bad_d
    testthat::expect_error(
      whep::calculate_nh3(bad_row, method = "manner"),
      regexp = "incorporation_delay_h"
    )
    if (is.numeric(bad_d)) {
      mixed <- dplyr::bind_rows(org_base, bad_row)
      testthat::expect_error(
        whep::calculate_nh3(mixed, method = "manner"),
        regexp = "incorporation_delay_h"
      )
    }
  }

  # Valid organic delays (including NA, logical NA, +Inf, 0, finite) still match
  # canonical calculate_manner_nh3() exactly.
  valid_delays <- c(NA_real_, Inf, 0, 2, 24, 48, 100)
  org_valid <- org_base[rep(1L, length(valid_delays)), , drop = FALSE]
  org_valid$incorporation_delay_h <- valid_delays
  got_org <- whep::calculate_nh3(org_valid, method = "manner")$nh3_n_t
  ref_org <- vapply(
    seq_len(nrow(org_valid)),
    function(i) {
      row <- as.list(org_valid[i, , drop = FALSE])
      whep::calculate_manner_nh3(
        n_applied_t = row$n_input_t,
        fertiliser = row$manner_fertiliser,
        drivers = row[setdiff(names(row), c("n_input_t", "manner_fertiliser"))]
      )$nh3_n_t
    },
    numeric(1L)
  )
  testthat::expect_equal(got_org, ref_org, tolerance = 1e-12)

  # Logical NA column for incorporation_delay_h is also valid (no incorporation).
  org_lgl_na <- org_base
  org_lgl_na$incorporation_delay_h <- NA
  testthat::expect_equal(
    whep::calculate_nh3(org_lgl_na, method = "manner")$nh3_n_t,
    ref_org[[1L]],
    tolerance = 1e-12
  )

  # Invalid synthetic soil_ph values must abort as in calculate_manner_nh3().
  synth_base <- tibble::tibble(
    n_input_t = 10,
    manner_fertiliser = "Urea",
    soil_ph = 6.5,
    rate_kg_ha = 100,
    rainfall_mm = 30,
    irrigated = FALSE,
    temp_c = 15,
    temp_c_annual_mean = 12
  )
  for (bad_ph in list(Inf, -Inf, NaN, NA_real_, "7")) {
    bad_row <- synth_base
    bad_row$soil_ph <- bad_ph
    testthat::expect_error(
      whep::calculate_nh3(bad_row, method = "manner"),
      regexp = "soil_ph"
    )
    if (is.numeric(bad_ph)) {
      mixed <- dplyr::bind_rows(synth_base, bad_row)
      testthat::expect_error(
        whep::calculate_nh3(mixed, method = "manner"),
        regexp = "soil_ph"
      )
    }
  }

  # Valid finite soil_ph matches canonical calculate_manner_nh3().
  synth_valid <- synth_base[rep(1L, 3L), , drop = FALSE]
  synth_valid$soil_ph <- c(6.5, 7.0, 8.2)
  got_synth <- whep::calculate_nh3(synth_valid, method = "manner")$nh3_n_t
  ref_synth <- vapply(
    seq_len(nrow(synth_valid)),
    function(i) {
      row <- as.list(synth_valid[i, , drop = FALSE])
      whep::calculate_manner_nh3(
        n_applied_t = row$n_input_t,
        fertiliser = row$manner_fertiliser,
        drivers = row[setdiff(names(row), c("n_input_t", "manner_fertiliser"))]
      )$nh3_n_t
    },
    numeric(1L)
  )
  testthat::expect_equal(got_synth, ref_synth, tolerance = 1e-12)
})
