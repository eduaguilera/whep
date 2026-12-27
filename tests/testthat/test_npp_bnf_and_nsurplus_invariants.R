# Offline physical, mathematical, accounting, and boundary-threshold invariant
# tests for WHEP's NPP -> C/N -> residue destiny -> BNF pipeline, nitrogen
# surplus and NUE accounting, and SJOS-N classification modules.

# ---- Local offline fixtures ------------------------------------------------

.inv_npp_bnf_crops <- function() {
  tibble::tribble(
    ~row_id, ~item_prod_code, ~production_t, ~area_ha, ~year,
    ~region_krausmann, ~region_hanpp, ~region_un_sub,
    ~land_use, ~legumes_seeded, ~seeded_cover_crop_share,
    ~temp_c, ~water_input_mm, ~pet_mm, ~aet_mm,
    ~n_synth_kg_ha, ~n_org_kg_ha, ~som_pct, ~soil_ph, ~clay_pct,
    1L,  "15",  1200, 300, 2000L,
    "West Europe", "West Europe", "Western Europe",
    "Cropland", 0.25, 0.20,
    14, 750, 1000, 620,
    110, 30, 2.6, 6.8, 26,
    2L,  "27",  900,  180, 2000L,
    "South and Central Asia", "South and Central Asia", "Southern Asia",
    "Cropland", 0.10, 0.10,
    24, 1400, 1500, 1100,
    90,  20, 2.0, 6.2, 32,
    3L,  "44",  640,  200, 2000L,
    "West Europe", "West Europe", "Western Europe",
    "Cropland", 0.00, 0.00,
    12, 620, 900, 520,
    70,  25, 2.3, 7.1, 22,
    4L,  "56",  1800, 250, 2000L,
    "North America and Oceania", "North America and Oceania",
    "Northern America",
    "Cropland", 0.15, 0.10,
    16, 850, 1100, 720,
    140, 15, 3.0, 6.5, 28,
    5L,  "116", 1500, 60,  2000L,
    "West Europe", "West Europe", "Western Europe",
    "Cropland", 0.00, 0.00,
    13, 700, 950, 600,
    100, 40, 2.8, 6.4, 20,
    6L,  "156", 4200, 70,  2000L,
    "Latin America and Caribbean", "Latin America and Caribbean",
    "Latin America and the Caribbean",
    "Cropland", 0.05, 0.05,
    25, 1600, 1700, 1250,
    80,  10, 2.2, 6.0, 35,
    7L,  "176", 240,  120, 2000L,
    "West Europe", "West Europe", "Western Europe",
    "Cropland", 0.20, 0.15,
    16, 680, 1050, 580,
    20,  10, 2.4, 6.7, 24,
    8L,  "181", 210,  90,  2000L,
    "West Europe", "West Europe", "Western Europe",
    "Cropland", 0.30, 0.20,
    15, 650, 1000, 550,
    15,  5,  2.5, 6.9, 25,
    9L,  "187", 300,  100, 2000L,
    "North America and Oceania", "North America and Oceania",
    "Northern America",
    "Cropland", 0.10, 0.10,
    14, 520, 950, 460,
    10,  10, 2.9, 6.8, 27,
    10L, "191", 150,  110, 2000L,
    "South and Central Asia", "South and Central Asia", "Southern Asia",
    "Cropland", 0.00, 0.00,
    23, 550, 1400, 490,
    12,  8,  1.8, 7.2, 29,
    11L, "201", 130,  95,  2000L,
    "North Africa and West Asia", "North Africa and West Asia", "Western Asia",
    "Cropland", 0.00, 0.00,
    18, 420, 1200, 380,
    5,   5,  1.6, 7.5, 23,
    12L, "236", 540,  200, 2000L,
    "North America and Oceania", "North America and Oceania",
    "Northern America",
    "Cropland", 0.25, 0.15,
    18, 900, 1150, 760,
    15,  10, 3.1, 6.6, 30,
    13L, "242", 260,  130, 2000L,
    "Sub-saharan Africa", "Sub-saharan Africa", "Sub-Saharan Africa",
    "Cropland", 0.00, 0.00,
    26, 780, 1600, 680,
    8,   6,  1.5, 6.3, 21
  )
}

.inv_run_npp_bnf_chain <- function(crops, with_weeds = TRUE) {
  npp <- whep::calculate_crop_npp(crops)
  if (isTRUE(with_weeds)) {
    npp <- suppressWarnings(
      whep::calculate_crop_npp_components(
        npp,
        potential = list(method = "miami")
      )
    )
  } else {
    npp <- whep::calculate_npp_carbon_nitrogen(npp)
  }
  npp |>
    whep::calculate_residue_destinies() |>
    whep::calculate_npp_carbon_nitrogen() |>
    whep::calculate_bnf()
}

.inv_surplus_balance <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha,
    ~n_input_std_t, ~prod_n_t, ~used_residue_n_t, ~grazed_weeds_n_t,
    ~burnt_residue_n_t, ~bedding_residue_n_t, ~nh3_n_t, ~no3_n_t,
    ~n2o_direct_n_t, ~denitrification_n_t, ~som_sequestration_n_t,
    ~n_balance_t,
    # Positive surplus (inputs > harvest exports)
    0.25, 0.25, "ESP-1800-2025", 2511L, 2010L, 120,
    60, 24, 6, 2, 3, 1.5, 4, 8, 0.5, 5, 1, 10.5,
    # Exact zero surplus (inputs == harvest exports)
    0.25, 0.25, "ESP-1800-2025", 2513L, 2010L, 80,
    20, 15, 4, 1, 2, 0.5, 1, 0, 0.1, 0, 0, -1.1,
    # Negative surplus / soil mining deficit (inputs < harvest exports)
    0.75, 0.25, "ESP-1800-2025", 2555L, 2010L, 50,
    8,  10, 2, 0, 0, 0,   0.4, 0, 0.1, 0, 0, -4.5,
    # Second polity, shared border cell (0.25, 0.25), positive surplus
    0.25, 0.25, "FRA-1919-2025", 2511L, 2010L, 100,
    45, 18, 5, 2, 1, 1,   3, 6, 0.4, 4, 0, 6.6,
    # Second polity, positive inputs & zero harvest exports
    0.75, 0.75, "FRA-1919-2025", 2514L, 2010L, 60,
    18, 0,  0, 0, 1, 0,   2, 5, 0.3, 4, 0, 6.7,
    # Third polity, exact 0 inputs and 0 outputs
    1.25, 0.25, "AUS-1901-2025", 2511L, 2010L, 40,
    0,  0,  0, 0, 0, 0,   0, 0, 0,   0, 0, 0,
    # Third polity, 0 inputs with positive harvest export (pure mining)
    1.25, 0.75, "AUS-1901-2025", 2555L, 2010L, 30,
    0,  4,  1, 0, 0, 0,   0, 0, 0,   0, 0, -5,
    # Multi-year row
    0.25, 0.25, "ESP-1800-2025", 2511L, 2011L, 140,
    70, 28, 7, 3, 2, 2,   5, 9, 0.6, 6, 1, 11.4
  )
}

.inv_grid_boundary_pair <- function() {
  balance <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha,
    ~n_input_std_t, ~prod_n_t, ~used_residue_n_t, ~grazed_weeds_n_t,
    ~burnt_residue_n_t, ~n_balance_t,
    # Shared cell (0.25, 0.25): total surplus = 12 + 8 = 20 t, crit = 10 t
    0.25, 0.25, "ARM-1991-2025", 2511L, 2010L, 60,  22, 8,  2, 0, 1, 10,
    0.25, 0.25, "AFG-1919-2025", 2511L, 2010L, 40,  14, 5,  1, 0, 1, 6,
    # Exceeding cell (0.75, 0.25): ARM surplus = 15 t, crit = 5 t
    0.75, 0.25, "ARM-1991-2025", 2513L, 2010L, 100, 25, 8,  2, 0, 1, 12,
    # Safe cell (0.25, 0.75): AFG surplus = 10 t, crit = 50 t
    0.25, 0.75, "AFG-1919-2025", 2513L, 2010L, 500, 30, 15, 5, 0, 1, 8,
    # Safe cell (0.75, 0.75): ESP surplus = 6 t, crit = 20 t
    0.75, 0.75, "ESP-1800-2025", 2511L, 2010L, 200, 16, 8,  2, 0, 0, 5
  )
  surplus <- whep::calculate_n_surplus(balance, method = "harvest_removal")
  critical <- tibble::tribble(
    ~lon, ~lat, ~value, ~source_area_ha, ~image_region,
    0.25, 0.25, 100, 100, 11L,
    0.75, 0.25, 50,  100, 11L,
    0.25, 0.75, 100, 500, 11L,
    0.75, 0.75, 100, 200, 11L
  ) |>
    dplyr::mutate(
      critical_var = "critical_n_surplus",
      critical_land_use = "all",
      critical_threshold = "mi",
      critical_year = 2010L
    )
  ag_land <- tibble::tribble(
    ~polity_code,    ~year, ~area_ha,
    "ARM-1991-2025", 2010L, 160,
    "AFG-1919-2025", 2010L, 540,
    "ESP-1800-2025", 2010L, 200
  )
  list(surplus = surplus, critical = critical, ag_land = ag_land)
}

# ---- Part 1: NPP / C-N / Residue Destiny / BNF pipeline invariants ---------

testthat::test_that("NPP -> C/N -> residue -> BNF conserves all masses", {
  crops <- .inv_npp_bnf_crops()
  res <- .inv_run_npp_bnf_chain(crops, with_weeds = TRUE)

  # Dry-matter partition conservation
  testthat::expect_equal(
    res$crop_npp_dm_t,
    res$product_dm_t + res$residue_dm_t + res$root_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$weed_npp_dm_t,
    res$weed_ag_dm_t + res$weed_bg_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$total_npp_dm_t,
    res$crop_npp_dm_t + res$weed_npp_dm_t,
    tolerance = 1e-12
  )

  # Nitrogen and carbon partition conservation
  testthat::expect_equal(
    res$crop_npp_n_t,
    res$product_n_t + res$residue_n_t + res$root_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$crop_npp_c_t,
    res$product_c_t + res$residue_c_t + res$root_c_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$weed_npp_n_t,
    res$weed_ag_n_t + res$weed_bg_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$weed_npp_c_t,
    res$weed_ag_c_t + res$weed_bg_c_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$total_npp_n_t,
    res$crop_npp_n_t + res$weed_npp_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$total_npp_c_t,
    res$crop_npp_c_t + res$weed_npp_c_t,
    tolerance = 1e-12
  )
  testthat::expect_true(all(res$method_weed_npp == "supplied"))

  # 4-way residue destiny conservation and soil-returned N/C proportionality
  testthat::expect_equal(
    res$residue_feed_dm_t +
      res$residue_bedding_dm_t +
      res$residue_burn_dm_t +
      res$residue_soil_dm_t,
    res$residue_dm_t,
    tolerance = 1e-12
  )
  pos_res <- res$residue_dm_t > 0
  testthat::expect_equal(
    res$residue_soil_n_t[pos_res] / res$residue_n_t[pos_res],
    res$residue_soil_dm_t[pos_res] / res$residue_dm_t[pos_res],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$residue_soil_c_t[pos_res] / res$residue_c_t[pos_res],
    res$residue_soil_dm_t[pos_res] / res$residue_dm_t[pos_res],
    tolerance = 1e-12
  )

  # 3-way BNF additivity and grouped/global summary conservation
  testthat::expect_equal(
    res$bnf_t,
    res$crop_bnf_t + res$weed_bnf_t + res$nonsymbiotic_bnf_t,
    tolerance = 1e-12
  )
  testthat::expect_true(all(res$fert_type == "BNF"))

  by_reg <- whep::summarize_bnf(res, group_by = "region_krausmann")
  overall <- whep::summarize_bnf(res, group_by = NULL)
  testthat::expect_equal(sum(by_reg$n), nrow(res))
  testthat::expect_equal(overall$n, nrow(res))
  testthat::expect_equal(
    sum(by_reg$total_crop_bnf_t),
    sum(res$crop_bnf_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(by_reg$total_weed_bnf_t),
    sum(res$weed_bnf_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(by_reg$total_nonsymbiotic_bnf_t),
    sum(res$nonsymbiotic_bnf_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(by_reg$total_bnf_t),
    overall$total_bnf_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    by_reg$pct_crop_bnf + by_reg$pct_weed_bnf + by_reg$pct_nonsymbiotic_bnf,
    rep(100, nrow(by_reg)),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    overall$pct_crop_bnf +
      overall$pct_weed_bnf +
      overall$pct_nonsymbiotic_bnf,
    100,
    tolerance = 1e-10
  )
})

testthat::test_that("residue destinies conserve mass across options", {
  npp <- .inv_npp_bnf_crops() |> whep::calculate_crop_npp()
  combos <- tibble::tribble(
      ~recovery,   ~feed_share, ~bedding,    ~bed_frac,
      "wirsenius", "wirsenius", "wirsenius", 0,
      "wirsenius", "legacy",    "wirsenius", 0,
      "legacy",    "wirsenius", "wirsenius", 0,
      "legacy",    "legacy",    "fraction",  0,
      "wirsenius", "wirsenius", "fraction",  0.25,
      "wirsenius", "legacy",    "fraction",  1.0
    )
  for (i in seq_len(nrow(combos))) {
    out <- suppressWarnings(
      whep::calculate_residue_destinies(
        npp,
        recovery = combos$recovery[[i]],
        feed_share = combos$feed_share[[i]],
        bedding = combos$bedding[[i]],
        bedding_fraction = combos$bed_frac[[i]]
      )
    )
    parts <- cbind(
      out$residue_feed_dm_t,
      out$residue_bedding_dm_t,
      out$residue_burn_dm_t,
      out$residue_soil_dm_t
    )
    testthat::expect_true(all(is.finite(parts) & parts >= 0))
    testthat::expect_equal(
      rowSums(parts),
      out$residue_dm_t,
      tolerance = 1e-12
    )
    testthat::expect_true(
      all(out$method_residue_bedding == combos$bedding[[i]])
    )
    testthat::expect_true(
      all(out$method_residue_recovery == combos$recovery[[i]])
    )
  }
})

testthat::test_that("zero legume area/yield gives zero symbiotic BNF", {
  crops <- .inv_npp_bnf_crops()
  legumes <- c("176", "181", "187", "191", "201", "236", "242")
  non_legumes <- c("15", "27", "44", "56", "116", "156")

  # Zero production AND zero area -> strictly zero everywhere in the chain
  zero_both <- dplyr::mutate(crops, production_t = 0, area_ha = 0)
  res_zero <- .inv_run_npp_bnf_chain(zero_both, with_weeds = TRUE)
  zero_cols <- c(
    "product_dm_t",
    "residue_dm_t",
    "root_dm_t",
    "crop_npp_dm_t",
    "weed_npp_dm_t",
    "total_npp_dm_t",
    "crop_npp_n_t",
    "crop_npp_c_t",
    "residue_feed_dm_t",
    "residue_bedding_dm_t",
    "residue_burn_dm_t",
    "residue_soil_dm_t",
    "crop_bnf_t",
    "crop_bnf_anglade_t",
    "weed_bnf_t",
    "nonsymbiotic_bnf_t",
    "bnf_t"
  )
  for (col in zero_cols) {
    testthat::expect_equal(res_zero[[col]], rep(0, nrow(crops)))
  }
  testthat::expect_true(all(is.na(res_zero$bnf_product_ratio_npp)))
  testthat::expect_true(all(is.na(res_zero$bnf_product_ratio_anglade)))

  # Zero production with positive area under ratio + root_shoot -> zero crop
  # NPP and zero symbiotic BNF, while nonsymbiotic BNF stays area-positive
  zero_prod <- dplyr::mutate(crops, production_t = 0)
  res_zp_ratio <- zero_prod |>
    whep::calculate_crop_npp(
      residue_method = "ratio",
      root_method = "root_shoot"
    ) |>
    whep::calculate_npp_carbon_nitrogen() |>
    whep::calculate_bnf()
  testthat::expect_equal(res_zp_ratio$crop_npp_dm_t, rep(0, nrow(crops)))
  testthat::expect_equal(res_zp_ratio$crop_npp_n_t, rep(0, nrow(crops)))
  testthat::expect_equal(res_zp_ratio$crop_bnf_t, rep(0, nrow(crops)))
  testthat::expect_equal(res_zp_ratio$crop_bnf_anglade_t, rep(0, nrow(crops)))
  testthat::expect_true(all(res_zp_ratio$nonsymbiotic_bnf_t > 0))
  testthat::expect_true(all(res_zp_ratio$method_weed_npp == "absent_zero"))
  testthat::expect_equal(res_zp_ratio$weed_bnf_t, rep(0, nrow(crops)))

  # Under default ensemble, zero production still forces Anglade BNF == 0
  # and non-legume symbiotic BNF == 0; legume ensemble BNF scales linearly
  # with area_ha alone.
  res_zp_ens_1 <- .inv_run_npp_bnf_chain(zero_prod, with_weeds = FALSE)
  res_zp_ens_2 <- .inv_run_npp_bnf_chain(
    dplyr::mutate(zero_prod, area_ha = .data$area_ha * 2),
    with_weeds = FALSE
  )
  testthat::expect_equal(res_zp_ens_1$crop_bnf_anglade_t, rep(0, nrow(crops)))
  nl_mask <- res_zp_ens_1$item_prod_code %in% non_legumes
  leg_mask <- res_zp_ens_1$item_prod_code %in% legumes
  testthat::expect_equal(res_zp_ens_1$crop_bnf_t[nl_mask], rep(0, sum(nl_mask)))
  testthat::expect_equal(
    res_zp_ens_2$crop_bnf_t[leg_mask],
    2 * res_zp_ens_1$crop_bnf_t[leg_mask],
    tolerance = 1e-12
  )

  # Positive-yield non-legumes always have 0 symbiotic BNF; rice & sugarcane
  # carry their elevated crop-specific nonsymbiotic base rates (33, 25 kg/ha).
  res_pos <- .inv_run_npp_bnf_chain(crops, with_weeds = FALSE)
  testthat::expect_equal(res_pos$crop_bnf_t[nl_mask], rep(0, sum(nl_mask)))
  testthat::expect_equal(
    res_pos$crop_bnf_anglade_t[nl_mask],
    rep(0, sum(nl_mask))
  )
  testthat::expect_true(all(res_pos$crop_bnf_t[leg_mask] > 0))
  testthat::expect_true(all(res_pos$crop_bnf_anglade_t[leg_mask] > 0))
  testthat::expect_equal(
    res_pos$nonsymbiotic_base_kg_ha[res_pos$item_prod_code == "27"],
    33
  )
  testthat::expect_equal(
    res_pos$nonsymbiotic_base_kg_ha[res_pos$item_prod_code == "156"],
    25
  )

  # Exact weed-component additivity: (with weeds) - (without weeds) == weed
  res_with_w <- .inv_run_npp_bnf_chain(crops, with_weeds = TRUE)
  testthat::expect_equal(
    res_with_w$bnf_t - res_pos$bnf_t,
    res_with_w$weed_bnf_t,
    tolerance = 1e-12
  )
})

testthat::test_that("NPP -> residue -> BNF obeys joint & partial scaling", {
  crops <- .inv_npp_bnf_crops()
  base <- .inv_run_npp_bnf_chain(crops, with_weeds = TRUE)

  extensive_cols <- c(
    "product_dm_t",
    "residue_dm_t",
    "root_dm_t",
    "crop_npp_dm_t",
    "weed_ag_dm_t",
    "weed_bg_dm_t",
    "weed_npp_dm_t",
    "total_npp_dm_t",
    "product_n_t",
    "residue_n_t",
    "root_n_t",
    "crop_npp_n_t",
    "weed_npp_n_t",
    "total_npp_n_t",
    "product_c_t",
    "residue_c_t",
    "root_c_t",
    "crop_npp_c_t",
    "weed_npp_c_t",
    "total_npp_c_t",
    "residue_feed_dm_t",
    "residue_bedding_dm_t",
    "residue_burn_dm_t",
    "residue_soil_dm_t",
    "residue_soil_n_t",
    "residue_soil_c_t",
    "crop_bnf_t",
    "crop_bnf_anglade_t",
    "weed_bnf_t",
    "nonsymbiotic_bnf_t",
    "bnf_t"
  )
  intensive_cols <- c(
    "yield_dm_t_ha",
    "ndfa_adj",
    "f_env_symbiotic",
    "f_env_nonsymbiotic",
    "weed_ndfa",
    "weed_leg_share",
    "bnf_product_ratio_npp",
    "bnf_product_ratio_anglade"
  )

  for (k in c(0.25, 2, 3.5)) {
    scaled_in <- dplyr::mutate(
      crops,
      production_t = .data$production_t * k,
      area_ha = .data$area_ha * k
    )
    scaled <- .inv_run_npp_bnf_chain(scaled_in, with_weeds = TRUE)
    for (col in extensive_cols) {
      testthat::expect_equal(
        scaled[[col]],
        k * base[[col]],
        tolerance = 1e-11
      )
    }
    for (col in intensive_cols) {
      testthat::expect_equal(
        scaled[[col]],
        base[[col]],
        tolerance = 1e-12
      )
    }
  }

  # Pure harvested-biomass scaling under ratio + root_shoot at fixed area_ha
  rat_base <- crops |>
    whep::calculate_crop_npp(
      residue_method = "ratio",
      root_method = "root_shoot"
    ) |>
    whep::calculate_npp_carbon_nitrogen() |>
    whep::calculate_residue_destinies() |>
    whep::calculate_bnf()
  rat_3x <- crops |>
    dplyr::mutate(production_t = .data$production_t * 3) |>
    whep::calculate_crop_npp(
      residue_method = "ratio",
      root_method = "root_shoot"
    ) |>
    whep::calculate_npp_carbon_nitrogen() |>
    whep::calculate_residue_destinies() |>
    whep::calculate_bnf()
  for (col in c(
    "product_dm_t",
    "residue_dm_t",
    "root_dm_t",
    "crop_npp_dm_t",
    "crop_npp_n_t",
    "crop_npp_c_t",
    "residue_feed_dm_t",
    "residue_bedding_dm_t",
    "residue_burn_dm_t",
    "residue_soil_dm_t",
    "crop_bnf_t",
    "crop_bnf_anglade_t"
  )) {
    testthat::expect_equal(
      rat_3x[[col]],
      3 * rat_base[[col]],
      tolerance = 1e-11
    )
  }
  testthat::expect_equal(
    rat_3x$nonsymbiotic_bnf_t,
    rat_base$nonsymbiotic_bnf_t,
    tolerance = 1e-12
  )

  # Pure area scaling at fixed crop_npp_n_t, product_n_t, weed_npp_n_t
  bnf_1x <- whep::calculate_bnf(
    dplyr::select(
      base,
      "item_prod_code",
      "crop_npp_n_t",
      "product_n_t",
      "weed_npp_n_t",
      "land_use",
      "legumes_seeded",
      "seeded_cover_crop_share",
      "area_ha",
      "n_synth_kg_ha",
      "n_org_kg_ha",
      "temp_c",
      "water_input_mm",
      "pet_mm",
      "som_pct",
      "soil_ph",
      "clay_pct"
    )
  )
  bnf_4x <- whep::calculate_bnf(
    dplyr::mutate(
      dplyr::select(
        base,
        "item_prod_code",
        "crop_npp_n_t",
        "product_n_t",
        "weed_npp_n_t",
        "land_use",
        "legumes_seeded",
        "seeded_cover_crop_share",
        "area_ha",
        "n_synth_kg_ha",
        "n_org_kg_ha",
        "temp_c",
        "water_input_mm",
        "pet_mm",
        "som_pct",
        "soil_ph",
        "clay_pct"
      ),
      area_ha = .data$area_ha * 4
    )
  )
  testthat::expect_equal(
    bnf_4x$nonsymbiotic_bnf_t,
    4 * bnf_1x$nonsymbiotic_bnf_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(bnf_4x$crop_bnf_t, bnf_1x$crop_bnf_t)
  testthat::expect_equal(bnf_4x$weed_bnf_t, bnf_1x$weed_bnf_t)
})

testthat::test_that("NPP/BNF obeys non-negativity, bounds, & monotonicity", {
  crops <- .inv_npp_bnf_crops() |>
    dplyr::mutate(
      water_regime = rep_len(c("Irrigated", "Rainfed", "Mixed"), dplyr::n()),
      climate_type = rep_len(
        c("Temperate", "Tropical", "Mediterranean", NA_character_),
        dplyr::n()
      )
    )
  res <- .inv_run_npp_bnf_chain(crops, with_weeds = TRUE)

  # Non-negativity and finiteness of all mass and BNF quantities
  nonneg_cols <- c(
    "product_dm_t",
    "residue_dm_t",
    "root_dm_t",
    "crop_npp_dm_t",
    "weed_ag_dm_t",
    "weed_bg_dm_t",
    "weed_npp_dm_t",
    "total_npp_dm_t",
    "product_n_t",
    "residue_n_t",
    "root_n_t",
    "crop_npp_n_t",
    "weed_npp_n_t",
    "total_npp_n_t",
    "product_c_t",
    "residue_c_t",
    "root_c_t",
    "crop_npp_c_t",
    "weed_npp_c_t",
    "total_npp_c_t",
    "residue_feed_dm_t",
    "residue_bedding_dm_t",
    "residue_burn_dm_t",
    "residue_soil_dm_t",
    "crop_bnf_t",
    "crop_bnf_anglade_t",
    "weed_bnf_t",
    "nonsymbiotic_bnf_t",
    "bnf_t"
  )
  for (col in nonneg_cols) {
    testthat::expect_true(all(is.finite(res[[col]]) & res[[col]] >= 0))
  }

  # Physical bounds on DM, C, N, NDFA, environmental modifiers, and BNF
  testthat::expect_true(all(res$product_dm_t <= res$production_t))
  testthat::expect_true(all(res$product_c_t < res$product_dm_t))
  testthat::expect_true(all(res$product_n_t < res$product_dm_t))
  testthat::expect_true(all(res$crop_npp_c_t > res$crop_npp_n_t))
  testthat::expect_true(all(res$crop_bnf_t <= res$crop_npp_n_t))
  testthat::expect_true(all(res$weed_bnf_t <= res$weed_npp_n_t))

  has_ndfa <- !is.na(res$ndfa)
  testthat::expect_true(
    all(res$ndfa_adj[has_ndfa] >= 0 & res$ndfa_adj[has_ndfa] <= 1)
  )
  testthat::expect_true(
    all(res$ndfa_adj[has_ndfa] <= res$ndfa[has_ndfa] + 1e-12)
  )
  testthat::expect_true(
    all(res$f_nitrogen_symbiotic > 0 & res$f_nitrogen_symbiotic <= 1)
  )
  testthat::expect_true(
    all(res$f_temperature_symbiotic > 0 & res$f_temperature_symbiotic <= 1)
  )
  testthat::expect_true(
    all(res$f_water_symbiotic >= 0.35 - 1e-12 & res$f_water_symbiotic <= 1)
  )
  testthat::expect_true(
    all(res$f_env_symbiotic > 0 & res$f_env_symbiotic <= 1)
  )
  testthat::expect_true(
    all(res$f_nitrogen_nonsymbiotic <= res$f_nitrogen_symbiotic + 1e-12)
  )

  # Climate potential-NPP methods are non-negative and monotone in drivers
  clim_grid <- tibble::tibble(
    temp_c = c(2, 10, 18, 26),
    water_input_mm = c(150, 500, 1000, 2000),
    aet_mm = c(100, 400, 800, 1400)
  )
  for (meth in c("miami", "nceas", "rosenzweig")) {
    pot <- whep::calculate_potential_npp(clim_grid, method = meth)
    testthat::expect_true(all(pot$method_npp_potential == meth))
    testthat::expect_true(
      all(is.finite(pot$npp_potential_dm_t_ha) & pot$npp_potential_dm_t_ha > 0)
    )
    testthat::expect_true(all(diff(pot$npp_potential_dm_t_ha) > 0))
  }

  # Ensemble weight convexity bounds for residues and roots
  r_ipcc <- whep::calculate_crop_residues(crops, method = "ipcc")
  r_rat <- whep::calculate_crop_residues(crops, method = "ratio")
  r_ens <- whep::calculate_crop_residues(
    crops,
    method = "ensemble",
    weights = list(w_ipcc = 0.3)
  )
  testthat::expect_true(
    all(
      r_ens$residue_dm_t >=
        pmin(r_ipcc$residue_dm_t, r_rat$residue_dm_t) -
          1e-12
    )
  )
  testthat::expect_true(
    all(
      r_ens$residue_dm_t <=
        pmax(r_ipcc$residue_dm_t, r_rat$residue_dm_t) +
          1e-12
    )
  )

  # Nitrogen inhibition strictly lowers total BNF; synthetic > organic effect
  leg_row <- dplyr::filter(crops, .data$item_prod_code == "236") |>
    dplyr::select(-"climate_type")
  n_grid <- dplyr::bind_rows(
    dplyr::mutate(leg_row, n_synth_kg_ha = 0, n_org_kg_ha = 0),
    dplyr::mutate(leg_row, n_synth_kg_ha = 0, n_org_kg_ha = 100),
    dplyr::mutate(leg_row, n_synth_kg_ha = 100, n_org_kg_ha = 0),
    dplyr::mutate(leg_row, n_synth_kg_ha = 250, n_org_kg_ha = 0)
  )
  n_res <- .inv_run_npp_bnf_chain(n_grid, with_weeds = TRUE)
  testthat::expect_true(all(diff(n_res$crop_bnf_t) < 0))
  testthat::expect_true(all(diff(n_res$weed_bnf_t) < 0))
  testthat::expect_true(all(diff(n_res$nonsymbiotic_bnf_t) < 0))
  testthat::expect_true(all(diff(n_res$bnf_t) < 0))

  # Water modifier rises linearly up to ai_threshold * pet_mm then saturates
  w_grid <- dplyr::bind_rows(
    dplyr::mutate(leg_row, water_input_mm = 100, pet_mm = 1000),
    dplyr::mutate(leg_row, water_input_mm = 300, pet_mm = 1000),
    dplyr::mutate(leg_row, water_input_mm = 450, pet_mm = 1000),
    dplyr::mutate(leg_row, water_input_mm = 900, pet_mm = 1000)
  )
  w_res <- .inv_run_npp_bnf_chain(w_grid, with_weeds = FALSE)
  testthat::expect_lt(w_res$crop_bnf_t[[1L]], w_res$crop_bnf_t[[2L]])
  testthat::expect_lt(w_res$crop_bnf_t[[2L]], w_res$crop_bnf_t[[3L]])
  testthat::expect_equal(
    w_res$crop_bnf_t[[3L]],
    w_res$crop_bnf_t[[4L]],
    tolerance = 1e-12
  )
  testthat::expect_equal(w_res$f_water_symbiotic[[3L]], 1)
  testthat::expect_equal(w_res$f_water_symbiotic[[4L]], 1)
})

testthat::test_that("NPP/BNF obeys permutation, 0-row, & column contracts", {
  crops <- .inv_npp_bnf_crops()
  fwd <- .inv_run_npp_bnf_chain(crops, with_weeds = TRUE)
  rev_in <- crops[rev(seq_len(nrow(crops))), ]
  bwd <- .inv_run_npp_bnf_chain(rev_in, with_weeds = TRUE) |>
    dplyr::arrange(.data$row_id)
  testthat::expect_equal(bwd, fwd, tolerance = 1e-12)

  # 0-row pipeline contract preserves zero rows and numeric/char column types
  empty_in <- crops[0L, ]
  empty_npp <- empty_in |>
    whep::calculate_crop_npp() |>
    whep::calculate_npp_carbon_nitrogen() |>
    whep::calculate_residue_destinies()
  testthat::expect_identical(nrow(empty_npp), 0L)
  testthat::expect_true(is.double(empty_npp$crop_npp_n_t))
  testthat::expect_true(is.double(empty_npp$residue_soil_dm_t))

  empty_bnf <- suppressWarnings(whep::calculate_bnf(empty_npp))
  testthat::expect_identical(nrow(empty_bnf), 0L)
  testthat::expect_true(is.double(empty_bnf$bnf_t))
  testthat::expect_true(is.character(empty_bnf$fert_type))

  # Missing required columns abort cleanly at every pipeline step
  testthat::expect_error(
    whep::calculate_crop_npp(dplyr::select(crops, -"production_t")),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_crop_residues(dplyr::select(crops, -"area_ha")),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_crop_roots(dplyr::select(crops, -"item_prod_code")),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_npp_carbon_nitrogen(
      dplyr::select(fwd, -"root_dm_t")
    ),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      dplyr::select(fwd, -"residue_dm_t")
    ),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_crop_bnf(dplyr::select(fwd, -"crop_npp_n_t")),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_weed_bnf(dplyr::select(fwd, -"weed_npp_n_t")),
    "missing required"
  )
  testthat::expect_error(
    whep::calculate_nonsymbiotic_bnf(dplyr::select(fwd, -"area_ha")),
    "missing required"
  )
  testthat::expect_error(
    whep::summarize_bnf(dplyr::select(fwd, -"bnf_t")),
    "missing required"
  )
})

# ---- Part 2: N surplus, NUE, and polity-aggregation invariants -------------

testthat::test_that("calculate_n_surplus obeys accounting, sign & scaling", {
  bal <- .inv_surplus_balance()
  hr <- whep::calculate_n_surplus(bal, method = "harvest_removal")
  fb <- whep::calculate_n_surplus(bal, method = "full_balance")

  # Exact accounting identity: surplus + harvest_exports == inputs
  exports <- bal$prod_n_t + bal$used_residue_n_t + bal$grazed_weeds_n_t
  testthat::expect_equal(hr$production_n_t, exports, tolerance = 1e-12)
  testthat::expect_equal(fb$production_n_t, exports, tolerance = 1e-12)
  testthat::expect_equal(
    hr$surplus_n_t + hr$production_n_t,
    bal$n_input_std_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    hr$surplus_kgn_ha,
    hr$surplus_n_t * 1000 / bal$area_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(fb$surplus_n_t, bal$n_balance_t, tolerance = 1e-12)
  testthat::expect_equal(
    fb$surplus_kgn_ha,
    bal$n_balance_t * 1000 / bal$area_ha,
    tolerance = 1e-12
  )

  # Exact sign consistency across positive, zero, and deficit rows
  testthat::expect_identical(
    sign(hr$surplus_n_t),
    sign(bal$n_input_std_t - exports)
  )
  testthat::expect_identical(
    sign(hr$surplus_kgn_ha),
    sign(hr$surplus_n_t)
  )
  testthat::expect_true(any(hr$surplus_n_t > 0))
  testthat::expect_true(any(hr$surplus_n_t == 0))
  testthat::expect_true(any(hr$surplus_n_t < 0))
  # Zero inputs and zero outputs yield exact zero surplus and zero kg/ha
  z_row <- hr[bal$n_input_std_t == 0 & exports == 0, ]
  testthat::expect_equal(z_row$surplus_n_t, 0)
  testthat::expect_equal(z_row$production_n_t, 0)
  testthat::expect_equal(z_row$surplus_kgn_ha, 0)

  # Invariance of harvest_removal surplus to all non-harvest loss/pool cols
  perturbed <- dplyr::mutate(
    bal,
    burnt_residue_n_t = .data$burnt_residue_n_t + 500,
    bedding_residue_n_t = .data$bedding_residue_n_t + 250,
    nh3_n_t = .data$nh3_n_t + 100,
    no3_n_t = .data$no3_n_t + 200,
    n2o_direct_n_t = .data$n2o_direct_n_t + 50,
    denitrification_n_t = .data$denitrification_n_t + 300,
    som_sequestration_n_t = .data$som_sequestration_n_t - 150,
    n_balance_t = .data$n_balance_t - 999
  )
  hr_pert <- whep::calculate_n_surplus(perturbed, method = "harvest_removal")
  testthat::expect_identical(hr_pert$surplus_n_t, hr$surplus_n_t)
  testthat::expect_identical(hr_pert$production_n_t, hr$production_n_t)
  testthat::expect_identical(hr_pert$surplus_kgn_ha, hr$surplus_kgn_ha)

  # Homogeneity: scaling flows and area by k leaves surplus_kgn_ha invariant;
  # scaling flows alone by k scales both surplus_n_t and surplus_kgn_ha by k.
  flow_cols <- c(
    "n_input_std_t",
    "prod_n_t",
    "used_residue_n_t",
    "grazed_weeds_n_t",
    "n_balance_t"
  )
  for (k in c(0.5, 2, 5)) {
    both_k <- bal |>
      dplyr::mutate(
        dplyr::across(dplyr::all_of(flow_cols), ~ .x * k),
        area_ha = .data$area_ha * k
      ) |>
      whep::calculate_n_surplus(method = "harvest_removal")
    testthat::expect_equal(both_k$surplus_n_t, k * hr$surplus_n_t)
    testthat::expect_equal(both_k$production_n_t, k * hr$production_n_t)
    testthat::expect_equal(
      both_k$surplus_kgn_ha,
      hr$surplus_kgn_ha,
      tolerance = 1e-12
    )

    flow_k <- bal |>
      dplyr::mutate(dplyr::across(dplyr::all_of(flow_cols), ~ .x * k)) |>
      whep::calculate_n_surplus(method = "harvest_removal")
    testthat::expect_equal(flow_k$surplus_n_t, k * hr$surplus_n_t)
    testthat::expect_equal(
      flow_k$surplus_kgn_ha,
      k * hr$surplus_kgn_ha,
      tolerance = 1e-12
    )
  }
})

testthat::test_that("NUE lies in [0, Inf), couples surplus, guards zero", {
  # Direct contract on .nb_ratio(): zero/negative/NA denominators -> NA_real_
  r <- whep:::.nb_ratio(
    c(0, 10, 25, 0, 10, 10, NA_real_, 10),
    c(20, 20, 10, 0, 0, -5, 20, NA_real_)
  )
  testthat::expect_equal(r[1:3], c(0, 0.5, 2.5))
  testthat::expect_true(all(is.na(r[4:8])))
  testthat::expect_false(any(is.nan(r) | is.infinite(r)))

  # Coupling of .nb_nue() and calculate_n_surplus() across balance rows
  nb_tbl <- tibble::tribble(
      ~polity_code,    ~year, ~area_ha,
      ~n_input_std_t, ~n_input_full_t, ~n_input_som_t,
      ~prod_n_t, ~used_residue_n_t, ~grazed_weeds_n_t,
      ~n_output_residues_t, ~n_output_som_t, ~n_output_useful_t,
      ~n_output_full_t,
      # Normal positive surplus (NUE < 1)
      "ESP-1800-2025", 2010L, 100,
      50, 60, 55,  20, 5, 0,  25, 22, 27, 29,
      # Exact balance (harvest NUE == 1)
      "ESP-1800-2025", 2010L, 80,
      20, 25, 22,  20, 0, 0,  20, 20, 20, 20,
      # Soil-mining deficit (NUE > 1)
      "FRA-1919-2025", 2010L, 60,
      10, 12, 11,  15, 0, 0,  15, 16, 16, 17,
      # Zero outputs, positive inputs (NUE == 0)
      "FRA-1919-2025", 2010L, 40,
      30, 35, 32,  0,  0, 0,  0,  0,  0,  0,
      # Zero inputs, zero outputs (all NUEs NA, never NaN/Inf)
      "AUS-1901-2025", 2010L, 50,
      0,  0,  0,   0,  0, 0,  0,  0,  0,  0,
      # Zero inputs, positive outputs (all NUEs NA, never Inf)
      "AUS-1901-2025", 2010L, 50,
      0,  0,  0,   8,  2, 0,  10, 8,  10, 10
    )

  nue_out <- whep:::.nb_nue(nb_tbl)
  surp_out <- whep::calculate_n_surplus(nb_tbl, method = "harvest_removal")

  nue_cols <- c("nue_std", "nue_residues", "nue_som", "nue_useful", "nue_full")
  for (col in nue_cols) {
    v <- nue_out[[col]]
    testthat::expect_false(any(is.nan(v) | is.infinite(v)))
    testthat::expect_true(all(v[!is.na(v)] >= 0))
    # Zero-input rows 5 and 6 must be NA_real_
    testthat::expect_true(all(is.na(v[5:6])))
  }

  # Exact identity: 1 - harvest_nue == surplus_n_t / n_input_std_t
  pos_in <- nb_tbl$n_input_std_t > 0
  harvest_nue <- whep:::.nb_ratio(
    surp_out$production_n_t,
    surp_out$n_input_std_t
  )
  testthat::expect_true(all(is.na(harvest_nue[!pos_in])))
  testthat::expect_true(all(harvest_nue[pos_in] >= 0))
  testthat::expect_equal(
    1 - harvest_nue[pos_in],
    surp_out$surplus_n_t[pos_in] / surp_out$n_input_std_t[pos_in],
    tolerance = 1e-12
  )
  # Sign coupling: NUE < 1 <=> surplus > 0, NUE == 1 <=> 0, NUE > 1 <=> < 0
  testthat::expect_identical(
    harvest_nue[pos_in] < 1,
    surp_out$surplus_n_t[pos_in] > 0
  )
  testthat::expect_identical(
    harvest_nue[pos_in] == 1,
    surp_out$surplus_n_t[pos_in] == 0
  )
  testthat::expect_identical(
    harvest_nue[pos_in] > 1,
    surp_out$surplus_n_t[pos_in] < 0
  )

  # With only grain exported, surplus matches inputs times one minus NUE.
  pure_prod <- pos_in &
    nb_tbl$used_residue_n_t == 0 &
    nb_tbl$grazed_weeds_n_t == 0
  testthat::expect_equal(
    surp_out$surplus_n_t[pure_prod],
    nb_tbl$n_input_std_t[pure_prod] * (1 - nue_out$nue_std[pure_prod]),
    tolerance = 1e-12
  )

  # Scale invariance of all 5 NUE columns under k > 0 flow scaling
  flow_names <- setdiff(names(nb_tbl), c("polity_code", "year", "area_ha"))
  nue_scaled <- nb_tbl |>
    dplyr::mutate(dplyr::across(dplyr::all_of(flow_names), ~ .x * 7.5)) |>
    whep:::.nb_nue()
  for (col in nue_cols) {
    testthat::expect_equal(nue_scaled[[col]], nue_out[[col]], tolerance = 1e-12)
  }

  # Livestock NUE & mass-balance helper guards feed_n == 0 and avoids
  # double-counting category excretion across multiple products.
  intake <- tibble::tribble(
      ~year, ~province_name, ~livestock_cat, ~feed_n,
      2010L, "Madrid",       "Cattle",       100,
      2010L, "Madrid",       "Sheep",        0
    )
  prod <- tibble::tribble(
      ~year, ~province_name, ~livestock_cat, ~item,  ~prod_n,
      2010L, "Madrid",       "Cattle",       "Milk", 15,
      2010L, "Madrid",       "Cattle",       "Meat", 10,
      2010L, "Madrid",       "Sheep",        "Meat", 5
    )
  excr <- tibble::tribble(
      ~year, ~province_name, ~livestock_cat, ~excretion_n,
      2010L, "Madrid",       "Cattle",       75,
      2010L, "Madrid",       "Sheep",        10
    )
  l_nue <- whep:::.combine_nue_livestock(intake, prod, excr)
  cattle <- dplyr::filter(l_nue, .data$livestock_cat == "Cattle")
  sheep <- dplyr::filter(l_nue, .data$livestock_cat == "Sheep")
  testthat::expect_equal(cattle$nue, c(15, 10))
  testthat::expect_equal(cattle$mass_balance, c(1, 1), tolerance = 1e-12)
  testthat::expect_true(is.na(sheep$nue))
  testthat::expect_true(is.na(sheep$mass_balance))
})

testthat::test_that("surplus & exceedance conserve across polities", {
  bal <- .inv_surplus_balance()
  surp <- whep::calculate_n_surplus(bal, method = "harvest_removal")

  # Polity-year aggregation conserves surplus = sum(inputs) - sum(exports)
  # and area-weighted surplus_kgn_ha equals total_surplus * 1000 / total_area
  by_pol <- surp |>
    dplyr::summarise(
      surplus_sum = sum(.data$surplus_n_t),
      input_sum = sum(.data$n_input_std_t),
      prod_sum = sum(.data$production_n_t),
      area_sum = sum(.data$area_ha),
      wt_kgn_ha = sum(.data$surplus_kgn_ha * .data$area_ha) /
        sum(.data$area_ha),
      .by = c("polity_code", "year")
    )
  testthat::expect_equal(
    by_pol$surplus_sum,
    by_pol$input_sum - by_pol$prod_sum,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    by_pol$wt_kgn_ha,
    by_pol$surplus_sum * 1000 / by_pol$area_sum,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(by_pol$surplus_sum),
    sum(surp$surplus_n_t),
    tolerance = 1e-12
  )

  # Legacy area_code with an unmapped/NA code drops zero rows and preserves
  # global surplus total exactly.
  bal_area <- tibble::tribble(
      ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~area_ha,
      ~n_input_std_t, ~prod_n_t, ~used_residue_n_t, ~grazed_weeds_n_t,
      0.25, 0.25, 203L,       2511L,          2010L, 100, 50, 20, 5, 0,
      0.75, 0.25, 10L,        2511L,          2010L, 80,  30, 12, 3, 0,
      1.25, 0.25, NA_integer_, 2513L,         2010L, 40,  16, 6,  2, 0
    )
  surp_area <- whep::calculate_n_surplus(bal_area)
  testthat::expect_identical(nrow(surp_area), 3L)
  testthat::expect_true(is.na(surp_area$reporting_polity_code[[3L]]))
  testthat::expect_equal(
    sum(surp_area$surplus_n_t),
    sum(bal_area$n_input_std_t) -
      sum(
        bal_area$prod_n_t +
          bal_area$used_residue_n_t +
          bal_area$grazed_weeds_n_t
      ),
    tolerance = 1e-12
  )

  # End-to-end conservation: calculate_n_surplus -> grid/country exceedance
  # -> build_n_boundary_country (shared border cell + safe & exceeding cells)
  pair <- .inv_grid_boundary_pair()
  for (neg_mode in c("keep", "clamp")) {
    grid <- whep::build_n_boundary_exceedance(
      surplus = pair$surplus,
      critical = pair$critical,
      land_use = "all",
      resolution = "grid",
      metric = "surplus",
      actual_year = 2010L,
      critical_reference_year = 2010L,
      grassland_split = "none",
      negative_critical = neg_mode
    )
    ctry_crop <- whep::build_n_boundary_exceedance(
      surplus = pair$surplus,
      critical = pair$critical,
      land_use = "all",
      resolution = "country",
      metric = "surplus",
      actual_year = 2010L,
      critical_reference_year = 2010L,
      grassland_split = "none",
      negative_critical = neg_mode
    )
    ctry_sum <- whep::build_n_boundary_country(
      grid,
      pair$surplus,
      pair$ag_land
    )

    # Algebraic decomposition holds on every grid and country-crop row
    testthat::expect_equal(
      grid$within_boundary_n_t + grid$exceedance_n_t,
      grid$actual_n_t,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      ctry_crop$within_boundary_n_t + ctry_crop$exceedance_n_t,
      ctry_crop$actual_n_t,
      tolerance = 1e-12
    )

    # Exact conservation from surplus -> grid -> country_crop -> country_table
    testthat::expect_equal(
      sum(grid$actual_n_t),
      sum(pair$surplus$surplus_n_t),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      sum(ctry_crop$actual_n_t),
      sum(grid$actual_n_t),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      sum(ctry_crop$exceedance_n_t),
      sum(grid$exceedance_n_t),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      sum(ctry_sum$country$exceedance_n_t),
      sum(grid$exceedance_n_t),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      ctry_sum$diagnostics$exceedance_gap_n_t,
      0,
      tolerance = 1e-9
    )
    testthat::expect_equal(
      ctry_sum$diagnostics$input_std_n_t,
      sum(pair$surplus$n_input_std_t),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      ctry_sum$diagnostics$positive_surplus_n_t,
      sum(ctry_sum$country$positive_surplus_n_t),
      tolerance = 1e-12
    )
    # Non-negative crop surpluses under clamp keep all ratios inside [0, 1]
    if (neg_mode == "clamp") {
      c_tbl <- ctry_sum$country
      testthat::expect_true(all(!c_tbl$ratio_outside_unit))
      testthat::expect_true(
        all(
          c_tbl$exceedance_share_of_positive_surplus <=
            c_tbl$beyond_share + 1e-12
        )
      )
    }
  }
})

testthat::test_that("calculate_n_surplus enforces column, NA & class rules", {
  bal <- .inv_surplus_balance()

  # Every required column of harvest_removal aborts when omitted
  for (col in c(
    "n_input_std_t",
    "prod_n_t",
    "used_residue_n_t",
    "grazed_weeds_n_t"
  )) {
    testthat::expect_error(
      whep::calculate_n_surplus(
        dplyr::select(bal, -dplyr::all_of(col)),
        method = "harvest_removal"
      ),
      col
    )
  }
  testthat::expect_error(
    whep::calculate_n_surplus(
      dplyr::select(bal, -"n_balance_t"),
      method = "full_balance"
    ),
    "n_balance_t"
  )

  # Single-cell NA propagates to that row only without tainting neighbors
  for (col in c(
    "n_input_std_t",
    "prod_n_t",
    "used_residue_n_t",
    "grazed_weeds_n_t"
  )) {
    bal_na <- bal
    bal_na[[col]][[2L]] <- NA_real_
    out_na <- whep::calculate_n_surplus(bal_na, method = "harvest_removal")
    testthat::expect_true(is.na(out_na$surplus_n_t[[2L]]))
    testthat::expect_true(is.na(out_na$surplus_kgn_ha[[2L]]))
    testthat::expect_true(all(is.finite(out_na$surplus_n_t[-2L])))
  }

  bal_fb_na <- bal
  bal_fb_na$n_balance_t[[1L]] <- NA_real_
  out_fb_na <- whep::calculate_n_surplus(bal_fb_na, method = "full_balance")
  testthat::expect_true(is.na(out_fb_na$surplus_n_t[[1L]]))
  testthat::expect_true(is.na(out_fb_na$surplus_kgn_ha[[1L]]))
  testthat::expect_true(is.finite(out_fb_na$production_n_t[[1L]]))

  # data.table, grouped_df, and row-order permutation parity
  base <- whep::calculate_n_surplus(bal)
  dt_out <- whep::calculate_n_surplus(data.table::as.data.table(bal))
  grp_out <- whep::calculate_n_surplus(
    dplyr::group_by(bal, .data$polity_code)
  )
  testthat::expect_s3_class(dt_out, "tbl_df")
  testthat::expect_false(data.table::is.data.table(dt_out))
  testthat::expect_null(attr(dt_out, ".internal.selfref", exact = TRUE))
  testthat::expect_false(dplyr::is_grouped_df(grp_out))
  testthat::expect_identical(dt_out, base)
  testthat::expect_identical(grp_out, base)

  perm <- rev(seq_len(nrow(bal)))
  perm_out <- whep::calculate_n_surplus(bal[perm, ])
  testthat::expect_identical(perm_out, base[perm, ])
})

# ---- Part 3: SJOS nitrogen classification & boundary-threshold invariants --

testthat::test_that("classify_sjos_n maps 6 classes with threshold order", {
  # Structural invariants on packaged level tables
  testthat::expect_identical(
    whep::sjos_levels$order,
    seq_len(nrow(whep::sjos_levels))
  )
  testthat::expect_identical(nrow(whep::sjos_levels), 6L)
  testthat::expect_identical(
    whep::nourish_levels$order,
    seq_len(nrow(whep::nourish_levels))
  )
  testthat::expect_identical(nrow(whep::nourish_levels), 3L)

  # Exhaustive 2 x 3 = 6 classification matrix
  exc_6 <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code,
      ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
      2010L, "USA-1959-2025", 2511L,  5,  3, 8,
      2010L, "ESP-1800-2025", 2511L,  5,  3, 8,
      2010L, "BWA-1966-2025", 2511L,  5,  3, 8,
      2010L, "USA-1959-2025", 2513L,  0,  4, 4,
      2010L, "ESP-1800-2025", 2513L,  0,  4, 4,
      2010L, "BWA-1966-2025", 2513L,  0,  4, 4
    )
  nour_3 <- tibble::tribble(
      ~year, ~polity_code,    ~nourish,
      2010L, "USA-1959-2025", "Over",
      2010L, "ESP-1800-2025", "Adequate",
      2010L, "BWA-1966-2025", "Under"
    )
  out_6 <- whep::classify_sjos_n(exc_6, nour_3)
  testthat::expect_identical(
    as.character(out_6$sjos_class),
    whep::sjos_levels$level
  )
  testthat::expect_identical(as.integer(out_6$sjos_class), 1:6)

  # Edge-threshold sweep around exceedance_n_t == 0 and threshold monotonicity
  sweep_vals <- c(-10, -1e-12, 0, 1e-12, 1e-6, 1, 100)
  for (nour_lbl in c("Under", "Adequate", "Over")) {
    exc_sw <- tibble::tibble(
      year = 2010L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2500L + seq_along(sweep_vals),
      exceedance_n_t = sweep_vals,
      within_boundary_n_t = 5,
      actual_n_t = 5 + sweep_vals
    )
    nour_one <- tibble::tibble(
      year = 2010L,
      polity_code = "ESP-1800-2025",
      nourish = nour_lbl
    )
    res_sw <- whep::classify_sjos_n(exc_sw, nour_one)
    testthat::expect_identical(
      res_sw$boundary_side,
      c(rep("Within_boundary", 3L), rep("Exceedance", 4L))
    )
    # In sjos_levels order (1 = Exceedance Over .. 6 = Within_boundary Under),
    # increasing exceedance_n_t moves monotonically toward lower rank index.
    ranks <- as.integer(res_sw$sjos_class)
    testthat::expect_true(all(diff(ranks) <= 0L))
    testthat::expect_identical(ranks[[3L]] - ranks[[4L]], 3L)

    # Positive scale invariance: multiplying all mass cols by k > 0 preserves
    # boundary_side and sjos_class identically.
    res_k <- whep::classify_sjos_n(
      dplyr::mutate(
        exc_sw,
        exceedance_n_t = .data$exceedance_n_t * 1000,
        within_boundary_n_t = .data$within_boundary_n_t * 1000,
        actual_n_t = .data$actual_n_t * 1000
      ),
      nour_one
    )
    testthat::expect_identical(res_k$boundary_side, res_sw$boundary_side)
    testthat::expect_identical(res_k$sjos_class, res_sw$sjos_class)
  }
})

testthat::test_that("nourishment thresholds compose monotonically in SJOS", {
  # Default protein thresholds from whep::nourishment_thresholds
  nt <- whep::nourishment_thresholds
  fl <- nt$value[nt$metric == "protein" & nt$bound == "floor"]
  ce <- nt$value[nt$metric == "protein" & nt$bound == "ceiling"]
  eps <- 1e-9

  probe <- tibble::tibble(
    year = 2010L,
    polity_code = sprintf("POL-%02d", seq_len(9L)),
    protein_g_cap_day = c(
      0,
      fl / 2,
      fl - eps,
      fl,
      (fl + ce) / 2,
      ce - eps,
      ce,
      ce + eps,
      2 * ce
    )
  )
  normed <- whep::normalize_nourishment(probe)

  # Exact values and right-continuous class edges at floor (1) and ceiling (2)
  testthat::expect_equal(normed$value_norm[[1L]], 0)
  testthat::expect_equal(normed$value_norm[[2L]], 0.5)
  testthat::expect_equal(normed$value_norm[[4L]], 1, tolerance = 1e-12)
  testthat::expect_equal(normed$value_norm[[5L]], 1.5, tolerance = 1e-12)
  testthat::expect_equal(normed$value_norm[[7L]], 2, tolerance = 1e-12)
  testthat::expect_equal(normed$value_norm[[9L]], 3, tolerance = 1e-12)
  testthat::expect_identical(
    normed$nourish,
    c(
      "Under",
      "Under",
      "Under",
      "Adequate",
      "Adequate",
      "Adequate",
      "Over",
      "Over",
      "Over"
    )
  )

  # Continuity across both threshold boundaries and strict score monotonicity
  testthat::expect_lt(
    abs(normed$value_norm[[4L]] - normed$value_norm[[3L]]),
    1e-6
  )
  testthat::expect_lt(
    abs(normed$value_norm[[8L]] - normed$value_norm[[6L]]),
    1e-6
  )
  testthat::expect_true(all(diff(normed$value_norm) > 0))

  # Coupling into classify_sjos_n: increasing protein moves monotonically
  # from Under -> Adequate -> Over (strictly non-increasing sjos_levels rank)
  exc_grid <- tibble::tibble(
    year = 2010L,
    polity_code = probe$polity_code,
    item_cbs_code = 2511L,
    exceedance_n_t = 0,
    within_boundary_n_t = 4,
    actual_n_t = 4
  )
  sjos_within <- whep::classify_sjos_n(exc_grid, normed)
  testthat::expect_true(all(diff(as.integer(sjos_within$sjos_class)) <= 0L))
  testthat::expect_identical(
    as.character(sjos_within$sjos_class[c(1L, 4L, 7L)]),
    c(
      "Within_boundary Under",
      "Within_boundary Adequate",
      "Within_boundary Over"
    )
  )

  # NA protein input -> NA value_norm, NA nourish, NA sjos_class (valid side)
  na_in <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    protein_g_cap_day = NA_real_
  )
  na_norm <- whep::normalize_nourishment(na_in)
  testthat::expect_true(is.na(na_norm$value_norm))
  testthat::expect_true(is.na(na_norm$nourish))
  na_sjos <- whep::classify_sjos_n(
    tibble::tibble(
      year = 2010L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      exceedance_n_t = 3,
      within_boundary_n_t = 2,
      actual_n_t = 5
    ),
    na_norm
  )
  testthat::expect_identical(na_sjos$boundary_side, "Exceedance")
  testthat::expect_true(is.na(na_sjos$sjos_class))

  # Per-polity-year band data frame: unbanded polity warns & gives NA;
  # duplicate key and missing band columns abort cleanly.
  bands <- tibble::tribble(
      ~year, ~polity_code,    ~floor_g_cap_day, ~ceiling_g_cap_day,
      2010L, "ESP-1800-2025", 50,               80
    )
  supp <- tibble::tribble(
      ~year, ~polity_code,    ~protein_g_cap_day,
      2010L, "ESP-1800-2025", 65,
      2010L, "FRA-1919-2025", 65
    )
  testthat::expect_warning(
    banded <- whep::normalize_nourishment(supp, thresholds = bands),
    "no threshold band"
  )
  testthat::expect_identical(banded$nourish, c("Adequate", NA_character_))

  dup_bands <- dplyr::bind_rows(bands, bands)
  testthat::expect_error(
    whep::normalize_nourishment(supp, thresholds = dup_bands),
    "duplicate key"
  )
  testthat::expect_error(
    whep::normalize_nourishment(
      supp,
      thresholds = dplyr::select(bands, -"ceiling_g_cap_day")
    ),
    "floor and a ceiling"
  )
})

testthat::test_that("planetary & country N bounds order safe/uncert/high", {
  # With world_pop = 5e9 and default params (boundary_low = 60 Tg,
  # boundary_high = 125 Tg, per_capita_cap = 40 kg):
  # low_pc = 12 kg/cap/yr, high_pc = min(25, 40) = 25 kg/cap/yr.
  # Safe: [0, 12] -> [0, 1]
  # Zone of uncertainty: (12, 25] -> (1, 2]
  # High risk: (25, Inf) -> (2, 6] capped at 6 when value >= 125.
  kg_grid <- c(0, 6, 12, 18.5, 25, 50, 125, 400)
  pols <- sprintf("P%02d-2000-2025", seq_along(kg_grid))
  npc <- tibble::tibble(
    year = 2010L,
    polity_code = pols,
    n_percapita_kg = kg_grid
  )
  nour <- tibble::tibble(
    year = 2010L,
    polity_code = pols,
    value_norm = 1.5,
    population = rep(5e9 / length(kg_grid), length(kg_grid))
  )

  unscaled <- whep::build_n_boundary_percapita(npc, nour, afs_share = 1)
  scaled <- whep::build_n_boundary_percapita(npc, nour, afs_share = 0.8)
  zero_afs <- whep::build_n_boundary_percapita(npc, nour, afs_share = 0)

  # Exact piecewise boundary values & safe < uncertain < high-risk <= cap
  expected <- c(0, 0.5, 1, 1.5, 2, 3, 6, 6)
  testthat::expect_equal(unscaled$boundary_norm, expected, tolerance = 1e-12)
  testthat::expect_equal(
    scaled$boundary_norm,
    0.8 * unscaled$boundary_norm,
    tolerance = 1e-12
  )
  testthat::expect_equal(zero_afs$boundary_norm, rep(0, length(kg_grid)))
  testthat::expect_true(all(diff(unscaled$boundary_norm) >= 0))
  testthat::expect_true(all(unscaled$boundary_norm[1:2] < 1))
  testthat::expect_true(
    unscaled$boundary_norm[[4L]] > 1 && unscaled$boundary_norm[[4L]] < 2
  )
  testthat::expect_true(all(unscaled$boundary_norm[6:8] > 2))
  testthat::expect_true(all(unscaled$boundary_norm <= 6))

  # NA n_percapita_kg yields NA_real_ without tainting finite rows
  npc_na <- npc
  npc_na$n_percapita_kg[[2L]] <- NA_real_
  out_na <- whep::build_n_boundary_percapita(npc_na, nour, afs_share = 1)
  testthat::expect_true(is.na(out_na$boundary_norm[[2L]]))
  testthat::expect_equal(out_na$boundary_norm[-2L], expected[-2L])

  # Validation aborts on missing columns, bad afs_share, non-finite, bad pop
  testthat::expect_error(
    whep::build_n_boundary_percapita(
      dplyr::select(npc, -"n_percapita_kg"),
      nour
    ),
    "n_percapita_kg"
  )
  testthat::expect_error(
    whep::build_n_boundary_percapita(npc, dplyr::select(nour, -"value_norm")),
    "value_norm"
  )
  testthat::expect_error(
    whep::build_n_boundary_percapita(npc, nour, afs_share = 1.2),
    class = "whep_n_boundary_invalid_afs_share"
  )
  testthat::expect_error(
    whep::build_n_boundary_percapita(npc, nour, afs_share = -0.1),
    class = "whep_n_boundary_invalid_afs_share"
  )
  testthat::expect_error(
    whep::build_n_boundary_percapita(
      dplyr::mutate(npc, n_percapita_kg = Inf),
      nour
    ),
    class = "whep_n_boundary_nonfinite_input"
  )
  testthat::expect_error(
    whep::build_n_boundary_percapita(
      npc,
      dplyr::mutate(nour, population = -1)
    ),
    class = "whep_n_boundary_invalid_population"
  )
  bad_params <- dplyr::mutate(
    whep::n_boundary_params,
    value = dplyr::if_else(.data$parameter == "boundary_low", 200, .data$value)
  )
  testthat::expect_error(
    whep::build_n_boundary_percapita(npc, nour, params = bad_params),
    class = "whep_n_boundary_invalid_params"
  )

  # Country boundary_side monotonicity & exact edge in beyond_share_cut
  pair <- .inv_grid_boundary_pair()
  grid <- whep::build_n_boundary_exceedance(
    surplus = pair$surplus,
    critical = pair$critical,
    land_use = "all",
    resolution = "grid",
    metric = "surplus",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    grassland_split = "none",
    negative_critical = "clamp"
  )
  # AFG has positive_surplus = 8 + 10 = 18, exceeding_surplus = 8 =>
  # beyond_share = 8 / 18 = 4/9 (~0.4444). ARM has 1.0; ESP has 0.0.
  cut_exact <- 8 / 18
  res_hi <- whep::build_n_boundary_country(
    grid,
    pair$surplus,
    pair$ag_land,
    beyond_share_cut = 0.8
  )$country
  res_eq <- whep::build_n_boundary_country(
    grid,
    pair$surplus,
    pair$ag_land,
    beyond_share_cut = cut_exact
  )$country
  res_lo <- whep::build_n_boundary_country(
    grid,
    pair$surplus,
    pair$ag_land,
    beyond_share_cut = 0.2
  )$country

  afg_eq <- dplyr::filter(res_eq, .data$polity_code == "AFG-1919-2025")
  afg_lo <- dplyr::filter(res_lo, .data$polity_code == "AFG-1919-2025")
  # Strict '>' cut: beyond_share == cut stays Within_boundary
  testthat::expect_identical(afg_eq$boundary_side, "Within_boundary")
  testthat::expect_identical(afg_lo$boundary_side, "Exceedance")

  # Exceedance set never shrinks as beyond_share_cut decreases
  is_exc_hi <- res_hi$boundary_side == "Exceedance"
  is_exc_eq <- res_eq$boundary_side == "Exceedance"
  is_exc_lo <- res_lo$boundary_side == "Exceedance"
  testthat::expect_true(all(!is_exc_hi | is_exc_eq))
  testthat::expect_true(all(!is_exc_eq | is_exc_lo))
  testthat::expect_error(
    whep::build_n_boundary_country(
      grid,
      pair$surplus,
      pair$ag_land,
      beyond_share_cut = 1
    )
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      grid,
      pair$surplus,
      pair$ag_land,
      beyond_share_cut = -0.05
    )
  )
})

testthat::test_that("classify_sjos_n enforces NA, 0-row, dedup & aborts", {
  exc <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code,
      ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
      2010L, "AUS-1901-2025", 2511L, 5,        3,        8,
      2010L, "AUS-1901-2025", 2513L, 0,        4,        4,
      2010L, "BWA-1966-2025", 2511L, 2,        1,        3,
      2010L, "ESP-1800-2025", 2511L, NA_real_, 2,        2,
      2010L, "ESP-1800-2025", 2513L, 0,        NA_real_, 2,
      2010L, "ESP-1800-2025", 2514L, 0,        2,        NA_real_,
      NA_integer_, "AUS-1901-2025", 2511L, 5,  3,        8
    )
  nour <- tibble::tribble(
      ~year,       ~polity_code,    ~nourish,
      2010L,       "AUS-1901-2025", "Over",
      2010L,       "AUS-1901-2025", "Over",
      2010L,       "ESP-1800-2025", "Adequate",
      NA_integer_, "AUS-1901-2025", "Under"
    )

  out <- whep::classify_sjos_n(exc, nour)

  # Row-count preservation even with duplicate identical nourishment rows
  testthat::expect_identical(nrow(out), nrow(exc))
  # Unmatched BWA retains valid boundary_side, NA nourish & sjos_class
  testthat::expect_identical(out$boundary_side[[3L]], "Exceedance")
  testthat::expect_true(is.na(out$nourish[[3L]]))
  testthat::expect_true(is.na(out$sjos_class[[3L]]))
  # NA in ANY of the three mass columns yields NA side & class
  testthat::expect_true(all(is.na(out$boundary_side[4:6])))
  testthat::expect_true(all(is.na(out$sjos_class[4:6])))
  # NA year never joins NA year in nourishment (na_matches = "never")
  testthat::expect_true(is.na(out$nourish[[7L]]))
  testthat::expect_true(is.na(out$sjos_class[[7L]]))

  # Unrecognized nourish label produces NA sjos_class over exact 6 levels
  weird_nour <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    nourish = "Extreme"
  )
  out_weird <- whep::classify_sjos_n(exc[1:2, ], weird_nour)
  testthat::expect_true(all(is.na(out_weird$sjos_class)))
  testthat::expect_identical(
    levels(out_weird$sjos_class),
    whep::sjos_levels$level
  )

  # All-NA logical mass column is accepted and yields NA boundary_side/class
  exc_lgl_na <- dplyr::mutate(exc[1L, ], exceedance_n_t = NA)
  out_lgl <- whep::classify_sjos_n(exc_lgl_na, nour[1L, ])
  testthat::expect_true(is.na(out_lgl$boundary_side))
  testthat::expect_true(is.na(out_lgl$sjos_class))

  # 0-row exceedance and 0-row nourishment preserve exact 9-col schema
  expected_cols <- c(
    "year",
    "polity_code",
    "item_cbs_code",
    "exceedance_n_t",
    "within_boundary_n_t",
    "actual_n_t",
    "nourish",
    "boundary_side",
    "sjos_class"
  )
  out_empty_exc <- whep::classify_sjos_n(exc[0L, ], nour)
  testthat::expect_identical(nrow(out_empty_exc), 0L)
  testthat::expect_identical(names(out_empty_exc), expected_cols)
  testthat::expect_identical(
    levels(out_empty_exc$sjos_class),
    whep::sjos_levels$level
  )
  out_empty_nour <- whep::classify_sjos_n(exc[1:2, ], nour[0L, ])
  testthat::expect_identical(nrow(out_empty_nour), 2L)
  testthat::expect_true(all(is.na(out_empty_nour$nourish)))
  testthat::expect_true(all(is.na(out_empty_nour$sjos_class)))

  # Row-order permutation invariance
  perm <- rev(seq_len(nrow(exc)))
  out_perm <- whep::classify_sjos_n(
    exc[perm, ],
    nour[rev(seq_len(nrow(nour))), ]
  )
  testthat::expect_identical(out_perm, out[perm, ])

  # Missing-column aborts for every required column of exceedance & nourish
  valid_exc <- exc[1:2, ]
  valid_nour <- nour[1L, ]
  for (col in c(
    "year",
    "item_cbs_code",
    "exceedance_n_t",
    "within_boundary_n_t",
    "actual_n_t"
  )) {
    testthat::expect_error(
      whep::classify_sjos_n(
        dplyr::select(valid_exc, -dplyr::all_of(col)),
        valid_nour
      ),
      col
    )
  }
  for (col in c("year", "nourish")) {
    testthat::expect_error(
      whep::classify_sjos_n(
        valid_exc,
        dplyr::select(valid_nour, -dplyr::all_of(col))
      ),
      col
    )
  }
  testthat::expect_error(
    whep::classify_sjos_n(
      valid_exc,
      dplyr::select(valid_nour, -"polity_code")
    ),
    class = "whep_missing_polity_key"
  )

  # Non-numeric within_boundary_n_t and actual_n_t abort cleanly
  testthat::expect_error(
    whep::classify_sjos_n(
      dplyr::mutate(valid_exc, within_boundary_n_t = "3"),
      valid_nour
    ),
    class = "whep_sjos_class_input_error"
  )
  testthat::expect_error(
    whep::classify_sjos_n(
      dplyr::mutate(valid_exc, actual_n_t = "8"),
      valid_nour
    ),
    class = "whep_sjos_class_input_error"
  )

  # Every reserved fixed column name is rejected as level_col
  reserved <- c(
    "year",
    "polity_code",
    "area_code",
    "item_cbs_code",
    "exceedance_n_t",
    "within_boundary_n_t",
    "actual_n_t",
    "nourish",
    "boundary_side"
  )
  for (nm in reserved) {
    testthat::expect_error(
      whep::classify_sjos_n(valid_exc, valid_nour, level_col = !!nm),
      class = "whep_sjos_class_input_error"
    )
  }
})

testthat::test_that("surplus -> exceedance -> nourish -> classify_sjos_n", {
  pair <- .inv_grid_boundary_pair()
  ctry_exc <- whep::build_n_boundary_exceedance(
    surplus = pair$surplus,
    critical = pair$critical,
    land_use = "all",
    resolution = "country",
    metric = "surplus",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    grassland_split = "none",
    negative_critical = "clamp"
  )
  supply <- tibble::tribble(
      ~year, ~polity_code,    ~protein_g_cap_day,
      2010L, "ARM-1991-2025", 95,
      2010L, "AFG-1919-2025", 45,
      2010L, "ESP-1800-2025", 75
    )
  nour <- whep::normalize_nourishment(supply)
  sjos <- whep::classify_sjos_n(ctry_exc, nour)

  # Mass conservation persists straight into the final classification table
  testthat::expect_equal(
    sjos$within_boundary_n_t + sjos$exceedance_n_t,
    sjos$actual_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(sjos$actual_n_t),
    sum(pair$surplus$surplus_n_t),
    tolerance = 1e-12
  )

  # Verify each country-crop lands in the exact expected 2-way SJOS class:
  # ARM (Over): both 2511 & 2513 exceed -> Exceedance Over
  # AFG (Under): 2511 in shared exceeding cell -> Exceedance Under;
  #              2513 in safe cell -> Within_boundary Under
  # ESP (Adequate): 2511 in safe cell -> Within_boundary Adequate
  arm <- dplyr::filter(sjos, .data$polity_code == "ARM-1991-2025")
  afg_exc <- dplyr::filter(
    sjos,
    .data$polity_code == "AFG-1919-2025",
    .data$item_cbs_code == 2511L
  )
  afg_safe <- dplyr::filter(
    sjos,
    .data$polity_code == "AFG-1919-2025",
    .data$item_cbs_code == 2513L
  )
  esp <- dplyr::filter(sjos, .data$polity_code == "ESP-1800-2025")

  testthat::expect_true(all(as.character(arm$sjos_class) == "Exceedance Over"))
  testthat::expect_identical(
    as.character(afg_exc$sjos_class),
    "Exceedance Under"
  )
  testthat::expect_identical(
    as.character(afg_safe$sjos_class),
    "Within_boundary Under"
  )
  testthat::expect_identical(
    as.character(esp$sjos_class),
    "Within_boundary Adequate"
  )
})
