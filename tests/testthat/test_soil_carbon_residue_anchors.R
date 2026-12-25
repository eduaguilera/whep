# Offline tests for opt-in CBS-anchored sugar cane and oil palm residue pricing
# (whep#1653). Kept separate from test_soil_carbon_inputs.R to avoid merge
# conflicts with concurrent soil-carbon test edits.

.ra_production_fixture <- function() {
  # Brazil sugar cane (156), Malaysia oil palm fruit (254), plus reference
  # cereal (wheat 15, milled rice 27), IPCC-lined non-cereal (soybean 236), and
  # unlined other crop (rapeseed 270) in Spain.
  tibble::tribble(
    ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code,
    ~year, ~unit,    ~value,
    "BRA-1909-2025", 156L,            2536L,          NA_integer_,
    2010L, "tonnes", 717462101,
    "BRA-1909-2025", 156L,            2536L,          NA_integer_,
    2010L, "ha",     9076706,
    "MYS-1965-2025", 254L,            254L,           NA_integer_,
    2010L, "tonnes", 83090935,
    "MYS-1965-2025", 254L,            254L,           NA_integer_,
    2010L, "ha",     4850000,
    "ESP-1800-2025", 15L,             2511L,          NA_integer_,
    2010L, "tonnes", 100,
    "ESP-1800-2025", 15L,             2511L,          NA_integer_,
    2010L, "ha",     40,
    "ESP-1800-2025", 27L,             2807L,          NA_integer_,
    2010L, "tonnes", 67,
    "ESP-1800-2025", 27L,             2807L,          NA_integer_,
    2010L, "ha",     20,
    "ESP-1800-2025", 236L,            2555L,          NA_integer_,
    2010L, "tonnes", 50,
    "ESP-1800-2025", 236L,            2555L,          NA_integer_,
    2010L, "ha",     20,
    "ESP-1800-2025", 270L,            2558L,          NA_integer_,
    2010L, "tonnes", 30,
    "ESP-1800-2025", 270L,            2558L,          NA_integer_,
    2010L, "ha",     10
  )
}

.ra_grid_fixture <- function() {
  country_grid <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,    ~cell_area_frac,
    -47.25, -21.25, "BRA-1909-2025", 1,
    -47.75, -21.25, "BRA-1909-2025", 1,
    102.25,   3.25, "MYS-1965-2025", 1,
    102.75,   3.25, "MYS-1965-2025", 1,
     -3.75,  40.25, "ESP-1800-2025", 1
  )
  crop_patterns <- tibble::tribble(
    ~lon,   ~lat,  ~item_prod_code, ~crop_area_ha,
    -47.25, -21.25, "156",          6000000,
    -47.75, -21.25, "156",          3076706,
    102.25,   3.25, "254",          3000000,
    102.75,   3.25, "254",          1850000,
     -3.75,  40.25, "15",           40,
     -3.75,  40.25, "27",           20,
     -3.75,  40.25, "236",          20,
     -3.75,  40.25, "270",          10
  )
  manure <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_c, ~applied_n,
    2010L, "ESP-1800-2025", NA_character_,  "Cropland", "15",  5,          0.5
  )
  fodder_patterns <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~crop_area_ha,
    -3.75, 40.25, "641",           1
  )
  list(
    country_grid = country_grid,
    crop_patterns = crop_patterns,
    manure = manure,
    fodder_patterns = fodder_patterns,
    residue_humification = whep::residue_humification
  )
}

testthat::test_that("default residue_anchor = 'ensemble' is bit-for-bit invariant", {
  prod <- .ra_production_fixture()
  wide <- whep:::.sci_crop_prod_wide(prod)

  res_default <- whep::calculate_crop_residues(wide)
  res_explicit <- whep::calculate_crop_residues(
    wide,
    residue_anchor = "ensemble"
  )
  testthat::expect_identical(res_default, res_explicit)
  testthat::expect_true(all(res_default$method_residue_anchor == "ensemble"))
  testthat::expect_true(all(res_default$method_residue == "ensemble"))

  npp_default <- whep::calculate_crop_npp(wide)
  npp_explicit <- whep::calculate_crop_npp(wide, residue_anchor = "ensemble")
  testthat::expect_identical(npp_default, npp_explicit)
  testthat::expect_true(all(npp_default$method_residue_anchor == "ensemble"))

  sci_default <- whep:::.sci_crop_npp(wide)
  sci_explicit <- whep:::.sci_crop_npp(wide, residue_anchor = "ensemble")
  testthat::expect_identical(sci_default, sci_explicit)

  chain_default <- suppressWarnings(whep:::.sci_npp_from_primary_prod(prod))
  chain_explicit <- suppressWarnings(
    whep:::.sci_npp_from_primary_prod(prod, residue_anchor = "ensemble")
  )
  testthat::expect_identical(chain_default, chain_explicit)
})

testthat::test_that("cbs_anchored matches build_crop_residues() exactly for sugar cane and oil palm", {
  prod <- .ra_production_fixture()
  wide <- whep:::.sci_crop_prod_wide(prod)
  cbs <- whep::build_crop_residues(production = prod)

  res_ens <- whep::calculate_crop_residues(wide, residue_anchor = "ensemble")
  res_anc <- whep::calculate_crop_residues(
    wide,
    residue_anchor = "cbs_anchored"
  )
  # Row order is preserved across interleaved crops.
  testthat::expect_identical(res_anc$item_prod_code, wide$item_prod_code)
  testthat::expect_identical(res_anc$polity_code, wide$polity_code)
  testthat::expect_true(all(res_anc$method_residue_anchor == "cbs_anchored"))

  # Exact parity with CBS build_crop_residues() DM totals and method stamps.
  cbs_cane <- cbs$value_dm[cbs$item_cbs_code_crop == 2536L]
  cbs_palm <- cbs$value_dm[cbs$item_cbs_code_crop == 254L]
  cane_row <- res_anc[res_anc$item_prod_code == "156", ]
  palm_row <- res_anc[res_anc$item_prod_code == "254", ]

  testthat::expect_equal(cane_row$residue_dm_t, cbs_cane, tolerance = 1e-12)
  testthat::expect_equal(
    cane_row$residue_dm_t,
    0.14 * 717462101,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    cane_row$method_residue,
    "hassuani_2005_provisional"
  )

  testthat::expect_equal(palm_row$residue_dm_t, cbs_palm, tolerance = 1e-12)
  testthat::expect_equal(palm_row$residue_dm_t, 60e6, tolerance = 1e-12)
  testthat::expect_identical(
    palm_row$method_residue,
    "malaysia_nbs_per_product"
  )

  # Non-vacuous: CBS anchor strictly lowers both crops relative to ensemble.
  testthat::expect_lt(
    cane_row$residue_dm_t,
    res_ens$residue_dm_t[res_ens$item_prod_code == "156"]
  )
  testthat::expect_lt(
    palm_row$residue_dm_t,
    res_ens$residue_dm_t[res_ens$item_prod_code == "254"]
  )

  # Every other crop is bit-for-bit untouched.
  other <- !wide$item_prod_code %in% c("156", "254")
  testthat::expect_identical(
    res_anc$residue_dm_t[other],
    res_ens$residue_dm_t[other]
  )
  testthat::expect_identical(
    res_anc$product_dm_t,
    res_ens$product_dm_t
  )
  testthat::expect_identical(
    res_anc$method_residue[other],
    res_ens$method_residue[other]
  )
})

testthat::test_that(".sci_crop_npp propagates cbs_anchored residues into roots and NPP closure", {
  prod <- .ra_production_fixture()
  wide <- whep:::.sci_crop_prod_wide(prod)
  cbs <- whep::build_crop_residues(production = prod)

  sci_ens <- whep:::.sci_crop_npp(wide, residue_anchor = "ensemble")
  sci_anc <- whep:::.sci_crop_npp(wide, residue_anchor = "cbs_anchored")

  by_code <- function(df, code) df[df$item_prod_code == code, ]

  # Exact NPP dry-matter closure on every row.
  testthat::expect_equal(
    sci_anc$crop_npp_dm_t,
    sci_anc$product_dm_t + sci_anc$residue_dm_t + sci_anc$root_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_true(all(sci_anc$method_residue_anchor == "cbs_anchored"))

  # Sugar cane and oil palm match CBS residue DM and have lower root DM.
  testthat::expect_equal(
    by_code(sci_anc, "156")$residue_dm_t,
    cbs$value_dm[cbs$item_cbs_code_crop == 2536L],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    by_code(sci_anc, "254")$residue_dm_t,
    cbs$value_dm[cbs$item_cbs_code_crop == 254L],
    tolerance = 1e-12
  )
  testthat::expect_lt(
    by_code(sci_anc, "156")$root_dm_t,
    by_code(sci_ens, "156")$root_dm_t
  )
  testthat::expect_lt(
    by_code(sci_anc, "254")$root_dm_t,
    by_code(sci_ens, "254")$root_dm_t
  )
  testthat::expect_identical(
    by_code(sci_anc, "156")$product_dm_t,
    by_code(sci_ens, "156")$product_dm_t
  )
  testthat::expect_identical(
    by_code(sci_anc, "254")$product_dm_t,
    by_code(sci_ens, "254")$product_dm_t
  )

  # Cereals, lined non-cereals, and unlined other crops stay identical.
  for (code in c("15", "27", "236", "270")) {
    testthat::expect_identical(
      by_code(sci_anc, code)$residue_dm_t,
      by_code(sci_ens, code)$residue_dm_t
    )
    testthat::expect_identical(
      by_code(sci_anc, code)$root_dm_t,
      by_code(sci_ens, code)$root_dm_t
    )
    testthat::expect_identical(
      by_code(sci_anc, code)$method_residue,
      by_code(sci_ens, code)$method_residue
    )
  }
})

testthat::test_that("build_soil_carbon_inputs conserves mass and stamps method_residue_anchor", {
  prod <- .ra_production_fixture()
  grid_data <- .ra_grid_fixture()

  testthat::local_mocked_bindings(
    get_primary_production = function(years = NULL, example = FALSE) prod,
    .package = "whep"
  )

  run_sci <- function(...) {
    suppressWarnings(suppressMessages(
      whep::build_soil_carbon_inputs(
        resolution = "grid",
        data = grid_data,
        method_crop_weights = "static",
        method_manure_placement = "crop_area",
        ...
      )
    ))
  }

  out_def <- run_sci()
  out_ens <- run_sci(residue_anchor = "ensemble")
  out_anc <- run_sci(residue_anchor = "cbs_anchored")

  # Default is bit-for-bit identical to explicit "ensemble".
  testthat::expect_identical(out_def, out_ens)
  testthat::expect_true(all(out_ens$method_residue_anchor == "ensemble"))
  testthat::expect_true(all(out_anc$method_residue_anchor == "cbs_anchored"))

  # Mass closure holds per cell-crop under cbs_anchored.
  testthat::expect_equal(
    out_anc$total_c_input_mgc_ha_yr,
    out_anc$residue_c_mgc_ha_yr +
      out_anc$root_c_mgc_ha_yr +
      out_anc$weed_c_mgc_ha_yr +
      out_anc$manure_c_mgc_ha_yr,
    tolerance = 1e-12
  )

  # Gridded totals conserve national soil-returned C and N per crop.
  npp_anc <- suppressWarnings(
    whep:::.sci_npp_from_primary_prod(prod, residue_anchor = "cbs_anchored")
  )
  gridded_totals <- out_anc |>
    dplyr::summarise(
      res_c = sum(.data$residue_c_mgc_ha_yr * .data$crop_area_ha),
      root_c = sum(.data$root_c_mgc_ha_yr * .data$crop_area_ha),
      res_n = sum(.data$residue_n_mgn_ha_yr * .data$crop_area_ha),
      root_n = sum(.data$root_n_mgn_ha_yr * .data$crop_area_ha),
      .by = c("polity_code", "item_prod_code", "year")
    ) |>
    dplyr::inner_join(
      npp_anc,
      by = c("polity_code", "item_prod_code", "year")
    )

  testthat::expect_equal(
    gridded_totals$res_c,
    gridded_totals$residue_soil_c_t,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    gridded_totals$root_c,
    gridded_totals$root_c_t,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    gridded_totals$res_n,
    gridded_totals$residue_soil_n_t,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    gridded_totals$root_n,
    gridded_totals$root_n_t,
    tolerance = 1e-6
  )

  # Non-anchored crops are bit-for-bit identical in gridded output; sugar cane
  # and oil palm drop strictly in both residue and root carbon/nitrogen.
  other_ens <- out_ens[!out_ens$item_prod_code %in% c("156", "254"), ]
  other_anc <- out_anc[!out_anc$item_prod_code %in% c("156", "254"), ]
  for (col in c(
    "residue_c_mgc_ha_yr",
    "root_c_mgc_ha_yr",
    "residue_n_mgn_ha_yr",
    "root_n_mgn_ha_yr",
    "total_c_input_mgc_ha_yr"
  )) {
    testthat::expect_identical(other_anc[[col]], other_ens[[col]])
  }
  for (code in c("156", "254")) {
    e_sub <- out_ens[out_ens$item_prod_code == code, ]
    a_sub <- out_anc[out_anc$item_prod_code == code, ]
    testthat::expect_true(all(
      a_sub$residue_c_mgc_ha_yr < e_sub$residue_c_mgc_ha_yr
    ))
    testthat::expect_true(all(
      a_sub$root_c_mgc_ha_yr < e_sub$root_c_mgc_ha_yr
    ))
    testthat::expect_true(all(
      a_sub$residue_n_mgn_ha_yr < e_sub$residue_n_mgn_ha_yr
    ))
  }
})

testthat::test_that("cbs_anchored is yield-evaluable on 1 ha for regime splits", {
  # Evaluating at rainfed and irrigated yields on 1 ha: per-product anchors are
  # strictly linear in yield, so the residue ratio equals the yield ratio.
  parts <- tibble::tribble(
    ~item_prod_code, ~polity_code,    ~year, ~region_hanpp,                 ~production_t, ~area_ha, ~water_regime,
    "156",           "BRA-1909-2025", 2010L, "Latin America and Caribbean", 60,            1,        "Rainfed",
    "156",           "BRA-1909-2025", 2010L, "Latin America and Caribbean", 90,            1,        "Irrigated",
    "254",           "MYS-1965-2025", 2010L, "East Asia",                   12,            1,        "Rainfed",
    "254",           "MYS-1965-2025", 2010L, "East Asia",                   18,            1,        "Irrigated"
  )
  out <- whep:::.sci_crop_npp(parts, residue_anchor = "cbs_anchored")
  cane <- out[out$item_prod_code == "156", ]
  palm <- out[out$item_prod_code == "254", ]

  testthat::expect_equal(
    cane$residue_dm_t[2] / cane$residue_dm_t[1],
    90 / 60,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    palm$residue_dm_t[2] / palm$residue_dm_t[1],
    18 / 12,
    tolerance = 1e-12
  )

  # Under per_hectare oil palm anchor, 1 ha residue is yield-invariant (ratio 1).
  testthat::local_mocked_bindings(
    .cbs_palm_residue_method = function() "per_hectare",
    .package = "whep"
  )
  out_ha <- whep:::.sci_crop_npp(parts, residue_anchor = "cbs_anchored")
  palm_ha <- out_ha[out_ha$item_prod_code == "254", ]
  testthat::expect_equal(
    palm_ha$residue_dm_t[2] / palm_ha$residue_dm_t[1],
    1,
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    palm_ha$method_residue == "malaysia_nbs_per_hectare"
  ))
})

testthat::test_that("per_hectare oil palm guard, unsupported CBS defaults, supplied NPP, and invalid args abort cleanly", {
  prod <- .ra_production_fixture()
  wide <- whep:::.sci_crop_prod_wide(prod)

  # Invalid residue_anchor aborts at every entry point.
  testthat::expect_error(
    whep::calculate_crop_residues(wide, residue_anchor = "invalid")
  )
  testthat::expect_error(
    whep::calculate_crop_npp(wide, residue_anchor = "invalid")
  )
  testthat::expect_error(
    whep:::.sci_crop_npp(wide, residue_anchor = "invalid")
  )
  testthat::expect_error(
    whep:::.sci_npp_from_primary_prod(prod, residue_anchor = "invalid")
  )
  testthat::expect_error(
    whep::build_soil_carbon_inputs(residue_anchor = "invalid")
  )

  # Supplied data$npp stamps "supplied" on default and aborts if combined with
  # residue_anchor = "cbs_anchored".
  grid_data <- .ra_grid_fixture()
  grid_data$npp <- suppressWarnings(whep:::.sci_npp_from_primary_prod(prod))
  out_sup <- suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "polity",
      data = grid_data,
      method_crop_weights = "static",
      method_manure_placement = "crop_area"
    )
  ))
  testthat::expect_true(all(out_sup$method_residue_anchor == "supplied"))
  testthat::expect_error(
    whep::build_soil_carbon_inputs(
      resolution = "polity",
      data = grid_data,
      method_crop_weights = "static",
      method_manure_placement = "crop_area",
      residue_anchor = "cbs_anchored"
    ),
    class = "whep_sci_residue_anchor_conflict"
  )

  # Oil palm per_hectare aborts on positive production with zero area.
  palm_zero_ha <- tibble::tibble(
    item_prod_code = "254",
    production_t = 1000,
    area_ha = 0
  )
  testthat::with_mocked_bindings(
    .cbs_palm_residue_method = function() "per_hectare",
    .package = "whep",
    {
      testthat::expect_error(
        whep::calculate_crop_residues(
          palm_zero_ha,
          residue_anchor = "cbs_anchored"
        ),
        class = "whep_oil_palm_no_product"
      )
    }
  )

  # Unsupported CBS anchor defaults (e.g. "pin" or "supplied") abort loudly.
  testthat::with_mocked_bindings(
    .cbs_palm_residue_method = function() "pin",
    .package = "whep",
    {
      testthat::expect_error(
        whep::calculate_crop_residues(wide, residue_anchor = "cbs_anchored"),
        class = "whep_soil_residue_method"
      )
    }
  )
  testthat::with_mocked_bindings(
    .cbs_cane_residue_method = function() "supplied",
    .package = "whep",
    {
      testthat::expect_error(
        whep::calculate_crop_residues(wide, residue_anchor = "cbs_anchored"),
        class = "whep_soil_residue_method"
      )
    }
  )

  # Zero-row input preserves schema cleanly under both modes.
  empty_ens <- whep::calculate_crop_residues(
    wide[0L, ],
    residue_anchor = "ensemble"
  )
  empty_anc <- whep::calculate_crop_residues(
    wide[0L, ],
    residue_anchor = "cbs_anchored"
  )
  testthat::expect_identical(nrow(empty_ens), 0L)
  testthat::expect_identical(nrow(empty_anc), 0L)
  testthat::expect_true("method_residue_anchor" %in% names(empty_ens))
  testthat::expect_true("method_residue_anchor" %in% names(empty_anc))
})
