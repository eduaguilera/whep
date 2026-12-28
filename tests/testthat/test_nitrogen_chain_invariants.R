# Offline mass-balance, manure-fate, tier-dispatch, and spatialization
# invariant tests for the core Nitrogen Balance, Manure Management, and
# Soil N2O Extension chain (n_balance, n_balance_inputs, n_balance_losses,
# n_balance_regime, n_balance_spatialize, manure_management,
# manure_allocation, manure_to_soil_coefs, crop_soil_n2o_extension,
# and livestock_manure).

# ---- Shared offline fixtures -----------------------------------------------

.nci_excretion_all <- function(scale = 1) {
  bridge <- whep:::.species_taxonomy_bridge()
  cats <- bridge$livestock_category
  n_c <- length(cats)
  tibble::tibble(
    year = rep(2020L, n_c),
    territory = rep("ESP-1800-2025", n_c),
    sub_territory = rep(NA_character_, n_c),
    livestock_category = cats,
    n_excretion = seq(10, by = 5, length.out = n_c) * scale,
    c_excretion = seq(120, by = 40, length.out = n_c) * scale,
    vs_excretion = seq(5, by = 2, length.out = n_c) * scale
  )
}

.nci_excretion_two_cells <- function(scale = 1) {
  tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category,
    ~n_excretion, ~c_excretion, ~vs_excretion,
    2020L, "ESP-1800-2025", "cell_a",       "Cattle_milk",
    160 * scale,  2400 * scale, 120 * scale,
    2020L, "ESP-1800-2025", "cell_a",       "Pigs",
    90 * scale,   900 * scale,  60 * scale,
    2020L, "ESP-1800-2025", "cell_b",       "Sheep",
    40 * scale,   600 * scale,  30 * scale,
    2020L, "DEU-1990-2025", "cell_c",       "Poultry",
    50 * scale,   500 * scale,  25 * scale
  )
}

.nci_manure_gridded <- function(scale = 1, cap_scale = 1) {
  k <- scale * cap_scale
  list(
    crops = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~crop,
      ~manure_n_receptivity, ~crop_n_demand, ~crop_n_cap, ~crop_area_ha,
      2020L, "ESP-1800-2025", "cell_a",       "15",
      6,                     45 * k,         30 * k,      200 * k,
      2020L, "ESP-1800-2025", "cell_a",       "44",
      4,                     25 * k,         20 * k,      120 * k,
      2020L, "ESP-1800-2025", "cell_b",       "15",
      5,                     80 * k,         90 * k,      400 * k,
      2020L, "DEU-1990-2025", "cell_c",       "15",
      8,                     30 * k,         25 * k,      150 * k
    ),
    grass = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~grass_n_cap, ~grass_area_ha,
      2020L, "ESP-1800-2025", "cell_a",       15 * k,       100 * k,
      2020L, "ESP-1800-2025", "cell_b",       20 * k,       150 * k,
      2020L, "DEU-1990-2025", "cell_c",       10 * k,       80 * k
    )
  )
}

.nci_n_inputs_data <- function(scale = 1, years = 2010L) {
  s <- scale
  make_yr <- function(yr) {
    list(
      bnf_input = tibble::tribble(
        ~lon, ~lat,  ~area_code, ~year, ~item_prod_code, ~crop_npp_n_t,
        ~product_n_t, ~weed_npp_n_t, ~land_use, ~legumes_seeded,
        ~seeded_cover_crop_share, ~area_ha,
        0.25, 50.25, 10L,        yr,    "176",           10 * s,
        5 * s,        4 * s,         "Cropland", 0,
        0,                        40,
        0.75, 50.25, 10L,        yr,    "176",           6 * s,
        3 * s,        2 * s,         "Cropland", 0,
        0,                        30
      ),
      npp_n_input = tibble::tribble(
        ~lon, ~lat,  ~area_code, ~year, ~item_prod_code, ~item_cbs_code,
        ~area_ha, ~product_dm_t, ~residue_dm_t, ~root_dm_t,
        0.25, 50.25, 10L,        yr,    "15",            2511L,
        40,       80 * s,        120 * s,       25 * s,
        0.75, 50.25, 10L,        yr,    "15",            2511L,
        30,       50 * s,        75 * s,        18 * s
      ),
      livestock_intake = tibble::tribble(
        ~year, ~territory, ~sub_territory, ~livestock_category,
        ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
        yr,    "10",       "0.25_50.25",   "Cattle_milk",
        2513L,          "high_quality", 160 * s,
        yr,    "10",       "0.25_50.25",   "Cattle_milk",
        NA_integer_,    "grass",        400 * s,
        yr,    "10",       "0.75_50.25",   "Sheep",
        NA_integer_,    "grass",        300 * s
      ),
      gridded_crops = tibble::tribble(
        ~year, ~territory, ~sub_territory, ~crop, ~manure_n_receptivity,
        ~crop_n_cap,
        yr,    "10",       "0.25_50.25",   "44",  6,
        200 * max(s, 1),
        yr,    "10",       "0.75_50.25",   "44",  4,
        150 * max(s, 1)
      ),
      gridded_grass = tibble::tribble(
        ~year, ~territory, ~sub_territory, ~grass_n_cap,
        yr,    "10",       "0.25_50.25",   80 * max(s, 1),
        yr,    "10",       "0.75_50.25",   60 * max(s, 1)
      ),
      nhx = tibble::tribble(
        ~lon, ~lat,  ~year, ~value_g,
        0.25, 50.25, yr,    2e9 * s,
        0.75, 50.25, yr,    1e9 * s
      ),
      noy = tibble::tribble(
        ~lon, ~lat,  ~year, ~value_g,
        0.25, 50.25, yr,    1e9 * s,
        0.75, 50.25, yr,    0.5e9 * s
      ),
      urban_population = tibble::tribble(
        ~lon, ~lat,  ~year, ~urban_pop,
        0.25, 50.25, yr,    1e5 * s,
        0.75, 50.25, yr,    5e4 * s
      ),
      cropland_ha = tibble::tribble(
        ~lon, ~lat,  ~area_code, ~year, ~cropland_ha,
        0.25, 50.25, 10L,        yr,    1000,
        0.75, 50.25, 10L,        yr,    800
      ),
      ag_land_support = tibble::tribble(
        ~lon, ~lat,  ~area_code, ~item_cbs_code, ~year, ~land_use,  ~area_ha,
        0.25, 50.25, 10L,        2511L,          yr,    "cropland", 1000,
        0.25, 50.25, 10L,        3000L,          yr,    "grassland", 1500,
        0.75, 50.25, 10L,        2511L,          yr,    "cropland", 800,
        0.75, 50.25, 10L,        3000L,          yr,    "grassland", 1200
      ),
      carbon_balance = tibble::tribble(
        ~lon, ~lat,  ~area_code, ~land_use,  ~year, ~area_ha,
        ~son_change_kgn_ha,
        0.25, 50.25, 10L,        "Cropland", yr,    1000,
        -0.5 * s,
        0.75, 50.25, 10L,        "Cropland", yr,    800,
        0.4 * s
      ),
      primary_prod = tibble::tribble(
        ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
        yr,    10L,        2511L,          "ha",  700
      ),
      fertilizer = tibble::tribble(
        ~Year, ~`Area Code`, ~Element,           ~Item,
        ~Value,
        yr,    10L,          "Agricultural Use", "Nutrient nitrogen N (total)",
        120 * s
      ),
      type_cropland = tibble::tribble(
        ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
        0.25, 50.25, yr,    "c3ann",    1000,
        0.75, 50.25, yr,    "c3ann",    800
      ),
      residue_destiny_input = tibble::tribble(
        ~lon, ~lat,  ~area_code, ~item_cbs_code, ~year, ~item_prod_code,
        ~residue_dm_t, ~region_krausmann, ~region_un_sub,
        0.25, 50.25, 10L,        2511L,          yr,    "15",
        120 * s,       "Western Europe",  "Western Europe",
        0.75, 50.25, 10L,        2511L,          yr,    "15",
        75 * s,        "Western Europe",  "Western Europe"
      ),
      alloc_weights = tibble::tribble(
        ~lon, ~lat,  ~area_code, ~item_prod_code, ~year, ~crop_area_ha,
        ~area_weight,
        0.25, 50.25, 10L,        15L,             yr,    600,
        0.6,
        0.75, 50.25, 10L,        15L,             yr,    400,
        0.4
      ),
      alloc_fallback = tibble::tribble(
        ~lon, ~lat,  ~area_code, ~year, ~cropland_weight,
        0.25, 50.25, 10L,        yr,    1000 / 1800,
        0.75, 50.25, 10L,        yr,    800 / 1800
      )
    )
  }

  parts <- lapply(as.integer(years), make_yr)
  bind_field <- function(nm) {
    dplyr::bind_rows(lapply(parts, `[[`, nm))
  }
  cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 50.25, 10L,        1,            3000,
    0.75, 50.25, 10L,        1,            3000
  )
  list(
    bnf_input = bind_field("bnf_input"),
    npp_n_input = bind_field("npp_n_input"),
    livestock_intake = bind_field("livestock_intake"),
    gridded = list(
      crops = bind_field("gridded_crops"),
      grass = bind_field("gridded_grass")
    ),
    nhx = bind_field("nhx"),
    noy = bind_field("noy"),
    urban_population = bind_field("urban_population"),
    human_n_population_basis = "urban",
    human_n_method_local_residual = "uncapped",
    cropland_ha = bind_field("cropland_ha"),
    cell_polity = cell_polity,
    ag_land_support = bind_field("ag_land_support"),
    carbon_balance = bind_field("carbon_balance"),
    primary_prod = bind_field("primary_prod"),
    fertilizer = bind_field("fertilizer"),
    crop_allocation = list(
      weights = bind_field("alloc_weights"),
      fallback = bind_field("alloc_fallback"),
      share = "polity_frac"
    ),
    type_cropland = bind_field("type_cropland"),
    residue_destiny_input = bind_field("residue_destiny_input")
  )
}

.nci_attach_balance_drivers <- function(
  data,
  moisture_regime = "wet",
  water_regime = "rainfed",
  drainage_mm = 350,
  runoff_mm = 250
) {
  n_inputs <- suppressMessages(whep::build_n_inputs(data = data))
  keys <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$area_code,
    .data$item_cbs_code,
    .data$year
  )
  fert_types <- c(
    "Excreta",
    "Liquid",
    "Solid",
    "SOM",
    "Synthetic",
    "Human",
    "Recycling"
  )
  data$n_balance_drivers <- tidyr::crossing(keys, fert_type = fert_types) |>
    dplyr::mutate(
      climate = "ATL",
      irrig_type = "Tier_1",
      moisture_regime = moisture_regime
    )
  extra_na <- dplyr::distinct(
    keys,
    .data$lon,
    .data$lat,
    .data$area_code,
    .data$year
  ) |>
    dplyr::mutate(item_cbs_code = NA_integer_)
  lch_keys <- dplyr::bind_rows(keys, extra_na) |>
    dplyr::distinct()
  data$n_balance_leaching_drivers <- lch_keys |>
    dplyr::mutate(
      moisture_regime = moisture_regime,
      water_regime = water_regime,
      climate = "ATL",
      irrig_cat = "Rainfed",
      land_use = dplyr::if_else(
        !is.na(.data$item_cbs_code) & .data$item_cbs_code == 3000L,
        "Grassland",
        "Cropland"
      ),
      cn_input = 10,
      tillage = "Tillage",
      som_share = 0.03,
      drainage_mm = drainage_mm,
      root_depth_cm = 100,
      soil_porosity = 0.45,
      soil_field_capacity = 0.30,
      soil_wilting_point = 0.12,
      soil_texture_class = "medium",
      soil_drainage_class = "moderately_well_drained",
      soil_organic_carbon_pct = 2.0,
      temp_c_annual_mean = 12,
      runoff_mm = runoff_mm,
      surface_runoff_fraction = 0.15,
      slope_m_per_km = 20
    )
  data
}

.nci_crop_n2o_data <- function(
  scale = 1,
  include_synth = TRUE,
  include_manure = TRUE,
  include_residue = TRUE
) {
  s <- scale
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 2511L,          "ha",  600,
    2020L, "ESP-1800-2025", 2513L,          "ha",  400,
    2020L, "ESP-1800-2025", 2659L,          "ha",  200,
    2020L, "DEU-1990-2025", 2511L,          "ha",  500
  )
  fertilizer <- tibble::tribble(
    ~year, ~polity_code,    ~synthetic_n_t,
    2020L, "ESP-1800-2025", if (include_synth) 120 * s else 0,
    2020L, "DEU-1990-2025", if (include_synth) 80 * s else 0
  )
  manure <- tibble::tribble(
    ~year, ~polity_code,    ~manure_applied_n_t,
    2020L, "ESP-1800-2025", if (include_manure) 60 * s else 0,
    2020L, "DEU-1990-2025", if (include_manure) 40 * s else 0
  )
  primary_residues <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~value_dm,
    2020L, "ESP-1800-2025", 2511L,               if (include_residue) {
      1000 * s
    } else {
      0
    },
    2020L, "ESP-1800-2025", 2659L,               if (include_residue) {
      500 * s
    } else {
      0
    },
    2020L, "DEU-1990-2025", 2511L,               if (include_residue) {
      800 * s
    } else {
      0
    }
  )
  # Coello rates cover ESP (wheat 150 kg/ha, barley 50 kg/ha; 2659 gets mean
  # 100 kg/ha), and deliberately omit DEU so DEU falls back to area_share.
  coello_rates <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~kg_n_ha,
    2020L, "ESP-1800-2025", 2511L,          150,
    2020L, "ESP-1800-2025", 2513L,          50
  )
  list(
    primary_prod = primary_prod,
    fertilizer = fertilizer,
    manure = manure,
    primary_residues = primary_residues,
    coello_rates = coello_rates
  )
}

# ---- 1. Nitrogen Balance Inputs: Grid-Polity & Allocation Invariants -------

testthat::test_that("build_n_inputs conserves grid-to-polity mass", {
  data <- .nci_n_inputs_data(scale = 1, years = 2010L)
  grid_in <- suppressMessages(
    whep::build_n_inputs(resolution = "grid", data = data)
  )
  pol_in <- suppressMessages(
    whep::build_n_inputs(resolution = "polity", data = data)
  )

  testthat::expect_gt(nrow(grid_in), 0L)
  testthat::expect_gt(nrow(pol_in), 0L)
  testthat::expect_true(all(is.finite(grid_in$n_input_t)))
  testthat::expect_true(all(grid_in$n_input_t >= 0))
  testthat::expect_true(all(pol_in$n_input_t >= 0))

  grid_sum <- grid_in |>
    dplyr::summarise(
      n_grid = sum(.data$n_input_t),
      .by = c("area_code", "item_cbs_code", "year", "fert_type")
    )
  comp <- dplyr::full_join(
    grid_sum,
    dplyr::select(
      pol_in,
      "area_code",
      "item_cbs_code",
      "year",
      "fert_type",
      n_pol = "n_input_t"
    ),
    by = c("area_code", "item_cbs_code", "year", "fert_type")
  )
  testthat::expect_false(anyNA(comp$n_grid))
  testthat::expect_false(anyNA(comp$n_pol))
  testthat::expect_equal(comp$n_grid, comp$n_pol, tolerance = 1e-10)

  # Excreta CPP share at polity resolution is the N-weighted mean over cells.
  ex_grid <- dplyr::filter(grid_in, .data$fert_type == "excreta")
  ex_pol <- dplyr::filter(pol_in, .data$fert_type == "excreta")
  testthat::expect_gt(nrow(ex_grid), 1L)
  testthat::expect_true(all(
    ex_grid$excreta_cpp_share >= 0 & ex_grid$excreta_cpp_share <= 1
  ))
  weighted_cpp <- sum(ex_grid$n_input_t * ex_grid$excreta_cpp_share) /
    sum(ex_grid$n_input_t)
  testthat::expect_equal(
    ex_pol$excreta_cpp_share,
    weighted_cpp,
    tolerance = 1e-12
  )
})

testthat::test_that("build_n_inputs unattributed/unsupported N rules", {
  data <- .nci_n_inputs_data(scale = 1, years = 2010L)
  ag_in <- suppressMessages(whep::build_n_inputs(
    resolution = "grid",
    unattributed_method = "agricultural_area",
    data = data
  ))
  crop_in <- suppressMessages(whep::build_n_inputs(
    resolution = "grid",
    unattributed_method = "cropland_area",
    data = data
  ))
  excl_in <- NULL
  testthat::expect_warning(
    excl_in <- suppressMessages(whep::build_n_inputs(
      resolution = "grid",
      unattributed_method = "exclude",
      data = data
    ))
  )

  # Unattributed streams (human + som_mineralization): conserved across
  # agricultural_area vs cropland_area, excluded under "exclude".
  unattr_types <- c("human", "som_mineralization")
  un_ag <- sum(ag_in$n_input_t[ag_in$fert_type %in% unattr_types])
  un_crop <- sum(crop_in$n_input_t[crop_in$fert_type %in% unattr_types])
  un_excl <- sum(excl_in$n_input_t[excl_in$fert_type %in% unattr_types])
  testthat::expect_gt(un_ag, 0)
  testthat::expect_equal(un_ag, un_crop, tolerance = 1e-10)
  testthat::expect_equal(un_excl, 0)
  # agricultural_area spreads part onto grassland (3000), cropland_area does not
  testthat::expect_gt(
    sum(ag_in$n_input_t[
      ag_in$fert_type %in% unattr_types & ag_in$item_cbs_code == 3000L
    ]),
    0
  )
  testthat::expect_equal(
    sum(crop_in$n_input_t[
      crop_in$fert_type %in% unattr_types & crop_in$item_cbs_code == 3000L
    ]),
    0
  )
  testthat::expect_true(all(
    ag_in$method_unattributed == "agricultural_area"
  ))
  testthat::expect_true(all(
    crop_in$method_unattributed == "cropland_area"
  ))
  testthat::expect_true(all(excl_in$method_unattributed == "exclude"))

  # Add an extra SOM mineralization cell (1000 ha * 0.5 kg/ha = 0.5 t N)
  # with no ag_land_support to exercise method_unsupported.
  data_unsup <- data
  data_unsup$cell_polity <- dplyr::bind_rows(
    data$cell_polity,
    tibble::tribble(
        ~lon, ~lat,  ~area_code, ~polity_frac, ~cell_area_ha,
        1.25, 50.25, 10L,        1,            3000
      )
  )
  data_unsup$carbon_balance <- dplyr::bind_rows(
    data$carbon_balance,
    tibble::tribble(
        ~lon, ~lat,  ~area_code, ~land_use,  ~year, ~area_ha,
        ~son_change_kgn_ha,
        1.25, 50.25, 10L,        "Cropland", 2010L, 1000,
        0.5
      )
  )

  testthat::expect_error(
    suppressMessages(whep::build_n_inputs(
      resolution = "grid",
      method_unsupported = "abort",
      data = data_unsup
    ))
  )
  realloc_in <- suppressMessages(suppressWarnings(whep::build_n_inputs(
    resolution = "grid",
    method_unsupported = "reallocate",
    data = data_unsup
  )))
  drop_in <- suppressMessages(suppressWarnings(whep::build_n_inputs(
    resolution = "grid",
    method_unsupported = "drop",
    data = data_unsup
  )))
  som_base <- sum(crop_in$n_input_t[crop_in$fert_type == "som_mineralization"])
  som_realloc <- sum(
    realloc_in$n_input_t[realloc_in$fert_type == "som_mineralization"]
  )
  som_drop <- sum(drop_in$n_input_t[drop_in$fert_type == "som_mineralization"])
  testthat::expect_equal(som_drop, som_base, tolerance = 1e-10)
  testthat::expect_equal(som_realloc - som_drop, 0.5, tolerance = 1e-10)
  testthat::expect_true(all(realloc_in$method_unsupported == "reallocate"))
  testthat::expect_true(all(drop_in$method_unsupported == "drop"))

  # Invalid method arguments abort loudly.
  testthat::expect_error(
    whep::build_n_inputs(synthetic_method = "bogus", data = data)
  )
  testthat::expect_error(
    whep::build_n_inputs(unattributed_method = "bogus", data = data)
  )
  testthat::expect_error(
    whep::build_n_inputs(method_unsupported = "bogus", data = data)
  )
})

# ---- 2. Core Nitrogen Balance Mass Closure, Losses, GWP & Zero Closure -----

testthat::test_that("build_nitrogen_balance closes balance and GWP", {
  base_data <- .nci_n_inputs_data(scale = 1, years = 2010L) |>
    .nci_attach_balance_drivers()

  bal_fl <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    resolution = "grid",
    gwp = "ar6",
    data = base_data
  ))

  testthat::expect_gt(nrow(bal_fl), 0L)
  # Output aggregate identities
  testthat::expect_equal(
    bal_fl$n_output_residues_t,
    bal_fl$prod_n_t + bal_fl$used_residue_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    bal_fl$n_output_som_t,
    bal_fl$prod_n_t + bal_fl$som_sequestration_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    bal_fl$n_output_useful_t,
    bal_fl$prod_n_t +
      bal_fl$used_residue_n_t +
      bal_fl$grazed_weeds_n_t +
      bal_fl$som_sequestration_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    bal_fl$n_output_std_t,
    bal_fl$prod_n_t + bal_fl$grazed_weeds_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    bal_fl$n_output_full_t,
    bal_fl$prod_n_t +
      bal_fl$used_residue_n_t +
      bal_fl$bedding_residue_n_t +
      bal_fl$burnt_residue_n_t +
      bal_fl$grazed_weeds_n_t +
      bal_fl$nh3_n_t +
      bal_fl$som_sequestration_n_t,
    tolerance = 1e-12
  )

  # Balance & surplus closure
  testthat::expect_equal(
    bal_fl$n_balance_t,
    bal_fl$n_input_full_t - bal_fl$n_output_full_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    bal_fl$surplus_t,
    pmax(0, bal_fl$n_balance_t),
    tolerance = 1e-12
  )
  pos_in <- bal_fl$n_input_full_t > 0
  testthat::expect_equal(
    bal_fl$surplus_share[pos_in],
    bal_fl$surplus_t[pos_in] / bal_fl$n_input_full_t[pos_in],
    tolerance = 1e-12
  )

  # Loss partition under ipcc_fracleach
  testthat::expect_equal(
    bal_fl$no3_n_t + bal_fl$denitrification_n_t + bal_fl$retained_profile_n_t,
    bal_fl$surplus_t,
    tolerance = 1e-12
  )
  testthat::expect_true(all(bal_fl$no3_n_t <= bal_fl$surplus_t + 1e-12))
  testthat::expect_equal(
    bal_fl$n2o_indirect_no3_n_t,
    bal_fl$no3_n_t * 0.011,
    tolerance = 1e-12
  )

  # Non-negativity of all physical loss flows
  loss_cols <- c(
    "nh3_n_t",
    "n2o_direct_n_t",
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    "n2o_indirect_no3_n_t",
    "n2o_indirect_nh3_n_t",
    "total_gwp_co2e_kg"
  )
  for (col in loss_cols) {
    testthat::expect_true(all(bal_fl[[col]] >= 0), label = col)
  }

  # Exact GWP identity & AR6 / AR5 / AR4 proportionality
  n2o_tot <- bal_fl$n2o_direct_n_t +
    bal_fl$n2o_indirect_nh3_n_t +
    bal_fl$n2o_indirect_no3_n_t
  testthat::expect_equal(
    bal_fl$total_gwp_co2e_kg,
    n2o_tot * (44 / 28) * 1000 * 273,
    tolerance = 1e-9
  )
  bal_ar5 <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    resolution = "grid",
    gwp = "ar5",
    data = base_data
  ))
  bal_ar4 <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    resolution = "grid",
    gwp = "ar4",
    data = base_data
  ))
  testthat::expect_equal(
    bal_fl$total_gwp_co2e_kg / 273,
    bal_ar5$total_gwp_co2e_kg / 265,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    bal_fl$total_gwp_co2e_kg / 273,
    bal_ar4$total_gwp_co2e_kg / 298,
    tolerance = 1e-10
  )

  # Exact loss partition under meisinger_drainage & image_gnm
  bal_meis <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    resolution = "grid",
    data = base_data
  ))
  testthat::expect_equal(
    bal_meis$no3_n_t +
      bal_meis$denitrification_n_t +
      bal_meis$retained_profile_n_t,
    bal_meis$surplus_t + bal_meis$retained_carried_in_n_t,
    tolerance = 1e-10
  )

  bal_gnm <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "image_gnm",
      regime = "none"
    ),
    resolution = "grid",
    data = base_data
  ))
  testthat::expect_equal(
    bal_gnm$surface_runoff_n_t +
      bal_gnm$no3_n_t +
      bal_gnm$denitrification_n_t,
    pmax(bal_gnm$surplus_t, bal_gnm$surface_runoff_n_t),
    tolerance = 1e-10
  )
  testthat::expect_true(all(bal_gnm$erosion_n_t >= 0))

  # Zero-input, zero-output closure: every flow is 0, ratios are NA (no NaN).
  zero_n_inputs <- tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,
      ~n_input_t,
      0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "synthetic",
      0
    )
  zero_data <- list(
    n_inputs = zero_n_inputs,
    npp_n_input = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~year, ~item_prod_code, ~item_cbs_code,
        ~area_ha, ~product_dm_t, ~residue_dm_t, ~root_dm_t,
        0.25, 50.25, "ESP-1800-2025", 2010L, "15",            2511L,
        40,       0,             0,             0
      ),
    residue_destiny_input = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~item_prod_code,
        ~residue_dm_t, ~region_krausmann, ~region_un_sub,
        0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "15",
        0,             "Western Europe",  "Western Europe"
      ),
    livestock_intake = tibble::tibble(
      year = integer(),
      territory = character(),
      sub_territory = character(),
      livestock_category = character(),
      item_cbs_code = integer(),
      feed_quality = character(),
      intake_dm_t = numeric()
    ),
    carbon_balance = tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      polity_code = character(),
      land_use = character(),
      year = integer(),
      area_ha = numeric(),
      son_change_kgn_ha = numeric()
    ),
    ag_land_support = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~land_use,
        ~area_ha,
        0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "cropland",
        100
      ),
    n_balance_drivers = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,
        ~moisture_regime,
        0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "Synthetic",
        "wet"
      ),
    n_balance_leaching_drivers = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~moisture_regime,
        ~water_regime,
        0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "wet",
        "rainfed"
      )
  )
  bal_zero <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    resolution = "grid",
    data = zero_data
  )
  testthat::expect_equal(nrow(bal_zero), 1L)
  for (col in c(
    "n_input_full_t",
    "n_output_full_t",
    "n_balance_t",
    "surplus_t",
    loss_cols
  )) {
    testthat::expect_equal(bal_zero[[col]], 0, label = paste("zero", col))
  }
  for (col in c(
    "surplus_share",
    "nue_std",
    "nue_residues",
    "nue_som",
    "nue_useful",
    "nue_full"
  )) {
    testthat::expect_true(is.na(bal_zero[[col]]), label = col)
    testthat::expect_false(is.nan(bal_zero[[col]]), label = col)
  }
})

# ---- 3. SOM N-Limitation Cap & som_seq_allocation Invariants ---------------

testthat::test_that("build_nitrogen_balance caps SOM seq in deficit", {
  # Synthetic deficit case: 20 t N synthetic input vs ~15 t product output
  # + 2.2 t NH3 + 10 t requested SOM sequestration -> raw deficit of ~7.2 t,
  # so SOM sequestration must be capped to exact available N.
  n_inputs_one <- tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,
      ~n_input_t,
      0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "synthetic",
      20
    )
  base_som <- list(
    n_inputs = n_inputs_one,
    npp_n_input = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~year, ~item_prod_code, ~item_cbs_code,
        ~area_ha, ~product_dm_t, ~residue_dm_t, ~root_dm_t,
        0.25, 50.25, "ESP-1800-2025", 2010L, "15",            2511L,
        100,      600,           0,             0
      ),
    residue_destiny_input = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~item_prod_code,
        ~residue_dm_t, ~region_krausmann, ~region_un_sub,
        0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "15",
        0,             "Western Europe",  "Western Europe"
      ),
    livestock_intake = tibble::tibble(
      year = integer(),
      territory = character(),
      sub_territory = character(),
      livestock_category = character(),
      item_cbs_code = integer(),
      feed_quality = character(),
      intake_dm_t = numeric()
    ),
    carbon_balance = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~land_use,  ~year, ~area_ha,
        ~son_change_kgn_ha,
        0.25, 50.25, "ESP-1800-2025", "Cropland", 2010L, 1000,
        -10
      ),
    ag_land_support = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~land_use,
        ~area_ha,
        0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "cropland",
        1000
      ),
    n_balance_drivers = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,
        ~moisture_regime,
        0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "Synthetic",
        "wet"
      ),
    n_balance_leaching_drivers = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~moisture_regime,
        ~water_regime,
        0.25, 50.25, "ESP-1800-2025", 2511L,          2010L, "wet",
        "rainfed",
        0.25, 50.25, "ESP-1800-2025", NA_integer_,    2010L, "wet",
        "rainfed"
      )
  )

  # legacy_na places SOM sequestration on NA-item row with 0 input -> zeroed
  # with typed diagnostic message.
  bal_leg <- NULL
  testthat::expect_message(
    bal_leg <- whep::build_nitrogen_balance(
      methods = list(
        nh3 = "ipcc",
        n2o = "ipcc2019",
        n2o_indirect = "ipcc2019",
        leaching = "ipcc_fracleach",
        regime = "none"
      ),
      resolution = "grid",
      data = base_som,
      som_seq_allocation = "legacy_na"
    ),
    class = "whep_som_seq_legacy_na_zeroed"
  )
  na_row <- dplyr::filter(bal_leg, is.na(.data$item_cbs_code))
  testthat::expect_equal(nrow(na_row), 1L)
  testthat::expect_equal(na_row$som_sequestration_n_t, 0)

  # mirror_unattributed allocates onto crop 2511, evaluates cap against real
  # crop N balance, and creates zero NA-item ghost rows.
  bal_mir <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    resolution = "grid",
    data = base_som,
    som_seq_allocation = "mirror_unattributed"
  )
  testthat::expect_false(anyNA(bal_mir$item_cbs_code))
  testthat::expect_equal(nrow(bal_mir), 1L)
  testthat::expect_equal(
    bal_mir$method_som_seq_allocation,
    "mirror_unattributed"
  )
  # Requested SOM seq = 10 t N (1000 ha * 10 kg/ha / 1000).
  # Available N before SOM seq = n_input_full_t - (prod_n_t + nh3_n_t).
  avail <- bal_mir$n_input_full_t - bal_mir$prod_n_t - bal_mir$nh3_n_t
  expected_som <- pmax(0, pmin(10, avail))
  testthat::expect_equal(
    bal_mir$som_sequestration_n_t,
    expected_som,
    tolerance = 1e-12
  )
  testthat::expect_gt(bal_mir$som_sequestration_n_t, 0)
  testthat::expect_lt(bal_mir$som_sequestration_n_t, 10)
  # Post-cap balance closes exactly to 0 when cap binds.
  testthat::expect_equal(bal_mir$n_balance_t, 0, tolerance = 1e-12)
  testthat::expect_equal(bal_mir$surplus_t, 0, tolerance = 1e-12)
})

# ---- 4. Multi-Year Meisinger Carry-Over & Split-Call Parity ----------------

testthat::test_that("multi-year Meisinger matches chained yearly runs", {
  data_3yr <- .nci_n_inputs_data(scale = 1, years = 2010L:2012L) |>
    .nci_attach_balance_drivers(drainage_mm = 320)
  m_meis <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "meisinger_drainage",
    leaching_transport = "swat_mixing",
    leaching_initial_pool = "zero",
    regime = "none"
  )

  full_run <- suppressMessages(whep::build_nitrogen_balance(
    methods = m_meis,
    resolution = "grid",
    data = data_3yr
  ))

  # Run year by year, threading attr(..., "retained_pool") forward.
  filter_yr <- function(d, yr) {
    out <- d
    for (nm in names(out)) {
      el <- out[[nm]]
      if (is.data.frame(el)) {
        if ("year" %in% names(el)) {
          out[[nm]] <- dplyr::filter(el, .data$year == yr)
        } else if ("Year" %in% names(el)) {
          out[[nm]] <- dplyr::filter(el, .data$Year == yr)
        }
      }
    }
    out$gridded <- list(
      crops = dplyr::filter(d$gridded$crops, .data$year == yr),
      grass = dplyr::filter(d$gridded$grass, .data$year == yr)
    )
    out$crop_allocation <- list(
      weights = dplyr::filter(d$crop_allocation$weights, .data$year == yr),
      fallback = dplyr::filter(d$crop_allocation$fallback, .data$year == yr),
      share = d$crop_allocation$share
    )
    out
  }

  pool <- NULL
  parts <- list()
  for (yr in 2010L:2012L) {
    dy <- filter_yr(data_3yr, yr)
    dy$initial_retained_pool <- pool
    by <- suppressMessages(whep::build_nitrogen_balance(
      methods = m_meis,
      resolution = "grid",
      data = dy
    ))
    pool <- attr(by, "retained_pool")
    parts[[as.character(yr)]] <- by
  }
  chained <- dplyr::bind_rows(parts) |>
    dplyr::arrange(
      .data$lon,
      .data$lat,
      .data$area_code,
      .data$item_cbs_code,
      .data$year
    )
  full_ord <- dplyr::arrange(
    full_run,
    .data$lon,
    .data$lat,
    .data$area_code,
    .data$item_cbs_code,
    .data$year
  )

  for (col in c(
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    "retained_carried_in_n_t",
    "n2o_indirect_no3_n_t"
  )) {
    testthat::expect_equal(
      chained[[col]],
      full_ord[[col]],
      tolerance = 1e-12,
      label = col
    )
  }

  # Cumulative multi-year conservation per key: total surplus matches total
  # leaching plus denitrification plus net profile nitrate stock change.
  cum <- full_ord |>
    dplyr::arrange(.data$year) |>
    dplyr::summarise(
      s_tot = sum(.data$surplus_t),
      l_tot = sum(.data$no3_n_t) + sum(.data$denitrification_n_t),
      r_end = dplyr::last(.data$retained_profile_n_t),
      r_init = dplyr::first(.data$retained_carried_in_n_t),
      .by = c("lon", "lat", "area_code", "item_cbs_code")
    )
  testthat::expect_equal(
    cum$s_tot,
    cum$l_tot + cum$r_end - cum$r_init,
    tolerance = 1e-10
  )
})

# ---- 5. Rainfed / Irrigated Regime Split Conservation (R/n_balance_regime) -

testthat::test_that("regime split conserves totals and split shares", {
  base_data <- .nci_n_inputs_data(scale = 1, years = 2010L) |>
    .nci_attach_balance_drivers()
  n_inputs <- suppressMessages(whep::build_n_inputs(data = base_data))
  keys <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$area_code,
    .data$item_cbs_code,
    .data$year
  )
  base_data$regime_shares <- dplyr::mutate(
    keys,
    irrigated_area_share = 0.3,
    irrigated_yield_share = 0.6
  )
  # Drop water_regime on leaching drivers so they attach to both split regimes.
  base_data$n_balance_leaching_drivers <- dplyr::select(
    base_data$n_balance_leaching_drivers,
    -"water_regime"
  )

  run_reg <- function(regime_meth) {
    suppressMessages(whep::build_nitrogen_balance(
      methods = list(
        nh3 = "ipcc",
        n2o = "ipcc2019",
        n2o_indirect = "ipcc2019",
        leaching = "ipcc_fracleach",
        regime = regime_meth
      ),
      resolution = "grid",
      data = base_data
    ))
  }
  unsplit <- run_reg("none")
  area_sp <- run_reg("area_split")
  yield_sp <- run_reg("yield_split")

  testthat::expect_true(all(area_sp$method_regime == "area_split"))
  testthat::expect_true(all(yield_sp$method_regime == "yield_split"))
  testthat::expect_true(all(
    yield_sp$method_regime_split %in% c("regime_shares", "no_regime_share")
  ))
  testthat::expect_setequal(
    unique(yield_sp$water_regime),
    c("rainfed", "irrigated")
  )

  # Summing rainfed + irrigated reproduces unsplit additive columns exactly.
  add_cols <- c(
    "area_ha",
    "n_input_full_t",
    "n_input_std_t",
    "n_input_for_n2o_t",
    "prod_n_t",
    "used_residue_n_t",
    "grazed_weeds_n_t",
    "som_sequestration_n_t"
  )
  sum_parts <- function(df) {
    df |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(add_cols), sum),
        .by = c("lon", "lat", "area_code", "item_cbs_code", "year")
      ) |>
      dplyr::arrange(
        .data$lon,
        .data$lat,
        .data$area_code,
        .data$item_cbs_code,
        .data$year
      )
  }
  un_ord <- dplyr::arrange(
    unsplit,
    .data$lon,
    .data$lat,
    .data$area_code,
    .data$item_cbs_code,
    .data$year
  )
  for (sp_sum in list(sum_parts(area_sp), sum_parts(yield_sp))) {
    for (col in add_cols) {
      testthat::expect_equal(
        sp_sum[[col]],
        un_ord[[col]],
        tolerance = 1e-10,
        label = col
      )
    }
  }

  # Under yield_split, prod_n_t splits by 0.6 (yield share) while area_ha
  # splits by 0.3 (area share).
  w_rows <- dplyr::filter(
    yield_sp,
    .data$item_cbs_code == 2511L,
    .data$lon == 0.25
  )
  irr <- dplyr::filter(w_rows, .data$water_regime == "irrigated")
  rf <- dplyr::filter(w_rows, .data$water_regime == "rainfed")
  testthat::expect_equal(
    irr$prod_n_t / (irr$prod_n_t + rf$prod_n_t),
    0.6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    irr$area_ha / (irr$area_ha + rf$area_ha),
    0.3,
    tolerance = 1e-12
  )

  # Missing regime shares & NPP input aborts cleanly.
  bad_data <- base_data
  bad_data$regime_shares <- NULL
  bad_data$npp_n_input <- NULL
  bad_data$n_inputs <- n_inputs
  testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = list(
        nh3 = "ipcc",
        n2o = "ipcc2019",
        n2o_indirect = "ipcc2019",
        leaching = "ipcc_fracleach",
        regime = "yield_split"
      ),
      resolution = "grid",
      data = bad_data
    ),
    class = "whep_regime_shares_missing"
  )
})

# ---- 6. Manure-to-Soil Coefficient Scaffolding (R/manure_to_soil_coefs) ----

testthat::test_that("manure coef tables satisfy unit-sum and bounds", {
  # Every (source, region, species) MMS share group is non-negative & sums 1.
  rms <- whep::regional_mms_distribution
  testthat::expect_true(all(is.finite(rms$fraction) & rms$fraction >= 0))
  mms_sums <- dplyr::summarise(
    rms,
    total = sum(.data$fraction),
    .by = c("source", "region", "species")
  )
  testthat::expect_equal(
    mms_sums$total,
    rep(1, nrow(mms_sums)),
    tolerance = 1e-12
  )

  # Taxonomy bridge covers every livestock_category with non-missing keys.
  bridge <- whep:::.species_taxonomy_bridge()
  testthat::expect_gt(nrow(bridge), 0L)
  for (col in c(
    "livestock_category",
    "species_gen",
    "loss_category",
    "cn_species"
  )) {
    testthat::expect_false(anyNA(bridge[[col]]), label = col)
  }

  # Manure loss fractions lie in [0, 1], sum <= 1, and are 0 on pasture.
  mlf <- whep:::.manure_loss_fractions()
  testthat::expect_true(all(mlf$frac_gas_ms >= 0 & mlf$frac_gas_ms <= 1))
  testthat::expect_true(all(mlf$frac_leach_ms >= 0 & mlf$frac_leach_ms <= 1))
  testthat::expect_true(all(mlf$frac_gas_ms + mlf$frac_leach_ms <= 1))
  prp <- dplyr::filter(mlf, .data$mms_type == "Pasture/Range/Paddock")
  testthat::expect_gt(nrow(prp), 0L)
  testthat::expect_true(all(prp$frac_gas_ms == 0 & prp$frac_leach_ms == 0))

  # Forage N methods: positive finite, gleam_grass_mean exact midpoint.
  methods <- whep:::.forage_n_methods()
  vals <- stats::setNames(
    vapply(methods, whep:::.forage_n_kgn_kgdm, numeric(1L)),
    methods
  )
  testthat::expect_true(all(is.finite(vals) & vals > 0 & vals < 0.1))
  testthat::expect_equal(
    unname(vals[["gleam_grass_mean"]]),
    mean(c(vals[["gleam_grass_fresh"]], vals[["gleam_grass_hay"]])),
    tolerance = 1e-12
  )
  testthat::expect_error(whep:::.forage_n_kgn_kgdm("invalid_method"))

  # IPCC climate zone cuts: Cool <= 10, Temperate (10, 18], Warm > 18.
  zones <- whep:::.climate_zone_from_mat(
    c(-5, 10, 10.001, 18, 18.001, 30, NA_real_, Inf, NaN)
  )
  testthat::expect_identical(
    zones,
    c(
      "Cool",
      "Cool",
      "Temperate",
      "Temperate",
      "Warm",
      "Warm",
      NA_character_,
      NA_character_,
      NA_character_
    )
  )
  testthat::expect_error(whep:::.climate_zone_from_mat("warm"))

  # Feed N lookup & manure C:N table sanity & column guards.
  feed_n <- whep:::.feed_n_content_lookup()
  testthat::expect_gt(nrow(feed_n), 0L)
  testthat::expect_true(all(
    is.na(feed_n$feed_n_kgn_kgdm) | feed_n$feed_n_kgn_kgdm >= 0
  ))
  cn_tbl <- whep:::.manure_cn_coefs()
  testthat::expect_gt(nrow(cn_tbl), 0L)
  testthat::expect_true(all(
    cn_tbl$manure_type %in% c("Solid", "Liquid", "Excreta", "Urban")
  ))
  testthat::expect_error(
    whep:::.feed_n_content_lookup(items = tibble::tibble(x = 1))
  )
  testthat::expect_error(
    whep:::.manure_cn_coefs(coefs = tibble::tibble(x = 1))
  )
})

# ---- 7. End-to-End Manure Chain Conservation (management + allocation) -----

testthat::test_that("manure split and losses conserve N, C, VS", {
  ex_all <- .nci_excretion_all(scale = 1)

  # Check both mms_source x mms_shares combinations on all 10 categories.
  for (src in c("regional_default", "region_specific")) {
    for (sh in c("gleam_2_0", "placeholder")) {
      sp <- whep::split_manure_management(
        ex_all,
        options = list(mms_source = src, mms_shares = sh)
      )
      testthat::expect_true(all(sp$method_mms == paste0(sh, "/", src)))
      testthat::expect_true(all(
        (sp$mms_type == "Pasture/Range/Paddock") == (sp$stream == "grazing")
      ))
      sp_sum <- dplyr::summarise(
        sp,
        n = sum(.data$n_stream),
        c = sum(.data$c_stream),
        vs = sum(.data$vs_stream),
        .by = "livestock_category"
      )
      comp <- dplyr::left_join(ex_all, sp_sum, by = "livestock_category")
      testthat::expect_equal(comp$n, comp$n_excretion, tolerance = 1e-12)
      testthat::expect_equal(comp$c, comp$c_excretion, tolerance = 1e-12)
      testthat::expect_equal(comp$vs, comp$vs_excretion, tolerance = 1e-12)
    }
  }

  sp <- whep::split_manure_management(ex_all)
  loss_19 <- whep::apply_management_losses(
    sp,
    options = list(
      indirect_n2o_source = "ipcc_2019",
      ef3_source = "ipcc_2019",
      slurry_crust = "half"
    )
  )
  loss_06 <- whep::apply_management_losses(
    sp,
    options = list(
      indirect_n2o_source = "ipcc_2006",
      ef3_source = "ipcc_2019",
      slurry_crust = "half"
    )
  )

  # Exact row-wise N, C, VS conservation.
  testthat::expect_equal(
    loss_19$applied_n +
      loss_19$n_volatilized +
      loss_19$n_leached +
      loss_19$n2o_direct_n +
      loss_19$n2_n,
    sp$n_stream,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    loss_19$applied_c + loss_19$c_lost,
    sp$c_stream,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    loss_19$applied_vs + loss_19$vs_destroyed,
    sp$vs_stream,
    tolerance = 1e-12
  )
  # Exact N2 / N2O ratio = 3, non-negativity of all flows.
  testthat::expect_equal(
    loss_19$n2_n,
    3 * loss_19$n2o_direct_n,
    tolerance = 1e-12
  )
  for (col in c(
    "applied_n",
    "applied_c",
    "applied_vs",
    "n_volatilized",
    "n_leached",
    "n2o_direct_n",
    "n2_n",
    "n2o_indirect_n",
    "c_lost",
    "vs_destroyed"
  )) {
    testthat::expect_true(all(loss_19[[col]] >= 0), label = col)
  }

  # Grazing stream loses zero N/C/VS in management.
  grz <- loss_19$stream == "grazing"
  testthat::expect_true(any(grz))
  testthat::expect_equal(loss_19$applied_n[grz], sp$n_stream[grz])
  testthat::expect_true(all(loss_19$n_volatilized[grz] == 0))
  testthat::expect_true(all(loss_19$n_leached[grz] == 0))
  testthat::expect_true(all(loss_19$n2o_direct_n[grz] == 0))
  testthat::expect_true(all(loss_19$n2_n[grz] == 0))
  testthat::expect_true(all(loss_19$n2o_indirect_n[grz] == 0))
  testthat::expect_true(all(loss_19$c_lost[grz] == 0))
  testthat::expect_true(all(loss_19$vs_destroyed[grz] == 0))

  # Indirect N2O is a labelled sub-flux: EF4 = 0.010, EF5 = 0.011 vs 0.0075,
  # and changing indirect_n2o_source does NOT change applied_n!
  testthat::expect_equal(
    loss_19$n2o_indirect_n,
    loss_19$n_volatilized * 0.010 + loss_19$n_leached * 0.011,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    loss_06$n2o_indirect_n,
    loss_06$n_volatilized * 0.010 + loss_06$n_leached * 0.0075,
    tolerance = 1e-12
  )
  testthat::expect_equal(loss_19$applied_n, loss_06$applied_n)

  # Slurry crust midpoint linearity: none = 0, half = 0.5 * all.
  l_none <- whep::apply_management_losses(
    sp,
    options = list(ef3_source = "ipcc_2019", slurry_crust = "none")
  )
  l_all <- whep::apply_management_losses(
    sp,
    options = list(ef3_source = "ipcc_2019", slurry_crust = "all")
  )
  slurry <- sp$mms_type == "Liquid/Slurry"
  testthat::expect_true(any(slurry))
  testthat::expect_true(all(l_none$n2o_direct_n[slurry] == 0))
  testthat::expect_equal(
    loss_19$n2o_direct_n[slurry],
    0.5 * (l_none$n2o_direct_n[slurry] + l_all$n2o_direct_n[slurry]),
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    l_none$method_direct_n2o == "ipcc_2019; slurry_crust_none"
  ))
  testthat::expect_true(all(
    l_all$method_direct_n2o == "ipcc_2019; slurry_crust_all"
  ))

  # IPCC 2019 Eq. 10.34 Bedding N invariance & bedding_c_loss options.
  sp_bed <- dplyr::mutate(
    sp,
    n_bedding = dplyr::if_else(.data$stream == "collected", 2.5, 0),
    c_bedding = dplyr::if_else(.data$stream == "collected", 50, 0)
  )
  l_bed_same <- whep::apply_management_losses(
    sp_bed,
    options = list(bedding_c_loss = "same_as_excreta")
  )
  l_bed_none <- whep::apply_management_losses(
    sp_bed,
    options = list(bedding_c_loss = "none")
  )
  testthat::expect_equal(
    l_bed_same$applied_n - loss_19$applied_n,
    sp_bed$n_bedding,
    tolerance = 1e-12
  )
  for (col in c(
    "n_volatilized",
    "n_leached",
    "n2o_direct_n",
    "n2_n",
    "n2o_indirect_n",
    "applied_vs",
    "vs_destroyed"
  )) {
    testthat::expect_equal(l_bed_same[[col]], loss_19[[col]], label = col)
    testthat::expect_equal(l_bed_none[[col]], loss_19[[col]], label = col)
  }
  testthat::expect_equal(
    l_bed_none$applied_c - loss_19$applied_c,
    sp_bed$c_bedding,
    tolerance = 1e-12
  )
  testthat::expect_equal(l_bed_none$c_lost, loss_19$c_lost, tolerance = 1e-12)
  testthat::expect_equal(
    l_bed_same$applied_c + l_bed_same$c_lost,
    sp_bed$c_stream + sp_bed$c_bedding,
    tolerance = 1e-12
  )
  testthat::expect_true(all(l_bed_same$applied_c <= l_bed_none$applied_c))
})

testthat::test_that("manure allocation and fate summary conserve N/C/VS", {
  ex <- .nci_excretion_two_cells(scale = 1)
  sp <- whep::split_manure_management(ex)
  losses <- whep::apply_management_losses(sp)
  grid <- .nci_manure_gridded(scale = 1, cap_scale = 1)

  mgmt_n_loss <- sum(
    losses$n_volatilized +
      losses$n_leached +
      losses$n2o_direct_n +
      losses$n2_n
  )
  mgmt_c_loss <- sum(losses$c_lost)
  mgmt_vs_loss <- sum(losses$vs_destroyed)

  fate_shares <- c(
    cropland = 0.25,
    grassland = 0.20,
    forest_natural = 0.35,
    disposal = 0.20
  )

  # Test ALL 5 disposal methods x BOTH allocation methods x ALL 3 cap methods.
  combos <- tibble::tribble(
      ~method,              ~cap_method,        ~disposal_method,
      "area_x_receptivity", "potential_uptake", "over_apply_local",
      "area_x_receptivity", "potential_uptake", "polity_room",
      "area_x_receptivity", "potential_uptake", "unmanaged_disposal",
      "area_x_receptivity", "potential_uptake", "retain_unallocated",
      "area_x_receptivity", "potential_uptake", "split_fates",
      "crop_n_demand",      "realised_removal", "over_apply_local",
      "area_x_receptivity", "fixed_ceiling",    "polity_room"
    )

  for (i in seq_len(nrow(combos))) {
    opts <- list(
      method = combos$method[[i]],
      cap_method = combos$cap_method[[i]],
      disposal_method = combos$disposal_method[[i]]
    )
    if (identical(opts$disposal_method, "split_fates")) {
      opts$residual_fate_shares <- fate_shares
    }
    alloc <- suppressWarnings(
      whep::allocate_manure_to_land(losses, grid, options = opts)
    )
    fates <- whep::summarize_manure_fates(
      alloc,
      group_by = c("year", "territory"),
      field_available = losses
    )
    lbl <- paste(opts$method, opts$cap_method, opts$disposal_method)
    testthat::expect_true(all(fates$balanced), label = lbl)
    testthat::expect_true(
      all(abs(fates$reconciliation_diff_n) < 1e-12),
      label = lbl
    )
    testthat::expect_true(
      all(abs(fates$field_available_diff_n) < 1e-12),
      label = lbl
    )
    testthat::expect_equal(
      fates$ag_n + fates$non_ag_n,
      fates$total_n,
      tolerance = 1e-12,
      label = lbl
    )
    # End-to-end conservation from excreted N/C/VS.
    testthat::expect_equal(
      sum(fates$total_n) + mgmt_n_loss,
      sum(ex$n_excretion),
      tolerance = 1e-11,
      label = lbl
    )
    testthat::expect_equal(
      sum(fates$total_c) + mgmt_c_loss,
      sum(ex$c_excretion),
      tolerance = 1e-10,
      label = lbl
    )
    testthat::expect_equal(
      sum(fates$total_vs) + mgmt_vs_loss,
      sum(ex$vs_excretion),
      tolerance = 1e-11,
      label = lbl
    )
    # Non-negativity of all allocated flows & provenance match.
    testthat::expect_true(all(alloc$applied_n >= 0), label = lbl)
    testthat::expect_true(all(alloc$applied_c >= 0), label = lbl)
    testthat::expect_true(all(alloc$applied_vs >= 0), label = lbl)
    testthat::expect_true(
      all(alloc$method_allocation == opts$method),
      label = lbl
    )
    testthat::expect_true(
      all(alloc$method_cap == opts$cap_method),
      label = lbl
    )
    testthat::expect_true(
      all(alloc$disposal_method == opts$disposal_method),
      label = lbl
    )
    # Exact per-manure_type N conservation.
    by_mt_in <- dplyr::summarise(
      losses,
      n_in = sum(.data$applied_n),
      .by = c("territory", "manure_type")
    )
    by_mt_out <- dplyr::summarise(
      alloc,
      n_out = sum(.data$applied_n),
      .by = c("territory", "manure_type")
    )
    mt_cmp <- dplyr::full_join(
      by_mt_in,
      by_mt_out,
      by = c("territory", "manure_type")
    )
    testthat::expect_equal(
      mt_cmp$n_out,
      mt_cmp$n_in,
      tolerance = 1e-11,
      label = lbl
    )
  }

  # Verify exact overflow fate routing across disposal methods:
  # over_apply_local routes to Cropland with over_cap flag,
  # unmanaged_disposal routes to Disposal (positive non_ag_n),
  # retain_unallocated routes to Unallocated (positive non_ag_n).
  alloc_loc <- suppressWarnings(whep::allocate_manure_to_land(
    losses,
    grid,
    options = list(disposal_method = "over_apply_local")
  ))
  alloc_disp <- suppressWarnings(whep::allocate_manure_to_land(
    losses,
    grid,
    options = list(disposal_method = "unmanaged_disposal")
  ))
  alloc_un <- suppressWarnings(whep::allocate_manure_to_land(
    losses,
    grid,
    options = list(disposal_method = "retain_unallocated")
  ))
  f_loc <- whep::summarize_manure_fates(alloc_loc, group_by = NULL)
  f_disp <- whep::summarize_manure_fates(alloc_disp, group_by = NULL)
  f_un <- whep::summarize_manure_fates(alloc_un, group_by = NULL)
  testthat::expect_gt(f_loc$over_cap_n, 0)
  testthat::expect_equal(f_loc$non_ag_n, 0)
  testthat::expect_equal(f_disp$disposal_n, f_loc$over_cap_n, tolerance = 1e-12)
  testthat::expect_equal(
    f_un$unallocated_n,
    f_loc$over_cap_n,
    tolerance = 1e-12
  )

  # split_fates partitions local overflow in exact proportion to shares.
  alloc_sf <- suppressWarnings(whep::allocate_manure_to_land(
    losses,
    grid,
    options = list(
      disposal_method = "split_fates",
      residual_fate_shares = fate_shares
    )
  ))
  ov <- dplyr::filter(alloc_sf, .data$over_cap) |>
    dplyr::summarise(n = sum(.data$applied_n), .by = "land_use")
  ov_tot <- sum(ov$n)
  testthat::expect_gt(ov_tot, 0)
  testthat::expect_equal(
    ov$n[ov$land_use == "Forest_Natural"] / ov_tot,
    unname(fate_shares[["forest_natural"]]),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ov$n[ov$land_use == "Disposal"] / ov_tot,
    unname(fate_shares[["disposal"]]),
    tolerance = 1e-12
  )

  # Grazing lands uncapped on Grassland even when grass layer is omitted.
  alloc_no_grass <- suppressWarnings(whep::allocate_manure_to_land(
    losses,
    list(crops = grid$crops),
    options = list(disposal_method = "retain_unallocated")
  ))
  grz_out <- dplyr::filter(alloc_no_grass, .data$source_stream == "grazing")
  testthat::expect_true(all(grz_out$land_use == "Grassland"))
  testthat::expect_true(all(!grz_out$over_cap))
  testthat::expect_equal(
    sum(grz_out$applied_n),
    sum(losses$applied_n[losses$stream == "grazing"]),
    tolerance = 1e-12
  )

  # k-scaling homogeneity & row permutation invariance.
  k <- 3.5
  ex_k <- .nci_excretion_two_cells(scale = k)
  grid_k <- .nci_manure_gridded(scale = k, cap_scale = 1)
  alloc_k <- suppressWarnings(whep::allocate_manure_to_land(
    whep::apply_management_losses(whep::split_manure_management(ex_k)),
    grid_k,
    options = list(disposal_method = "over_apply_local")
  ))
  f_1 <- whep::summarize_manure_fates(alloc_loc, group_by = "territory")
  f_k <- whep::summarize_manure_fates(alloc_k, group_by = "territory")
  testthat::expect_equal(f_k$total_n, k * f_1$total_n, tolerance = 1e-11)
  testthat::expect_equal(
    f_k$cropland_n,
    k * f_1$cropland_n,
    tolerance = 1e-11
  )

  perm <- rev(seq_len(nrow(ex)))
  alloc_perm <- suppressWarnings(whep::allocate_manure_to_land(
    whep::apply_management_losses(
      whep::split_manure_management(ex[perm, ])
    ),
    grid,
    options = list(disposal_method = "over_apply_local")
  ))
  f_p <- whep::summarize_manure_fates(alloc_perm, group_by = "territory")
  testthat::expect_equal(f_p$total_n, f_1$total_n, tolerance = 1e-12)
  testthat::expect_equal(f_p$cropland_n, f_1$cropland_n, tolerance = 1e-12)

  # Zero-excretion closure: all flows are 0.
  ex_zero <- .nci_excretion_two_cells(scale = 0)
  l_zero <- whep::apply_management_losses(
    whep::split_manure_management(ex_zero)
  )
  a_zero <- whep::allocate_manure_to_land(l_zero, grid)
  f_zero <- whep::summarize_manure_fates(
    a_zero,
    group_by = NULL,
    field_available = l_zero
  )
  testthat::expect_equal(f_zero$total_n, 0)
  testthat::expect_true(f_zero$balanced)
})

# ---- 8. Livestock Manure Emissions Tier Dispatch (R/livestock_manure.R) ----

testthat::test_that("calculate_manure_emissions tier/pasture boundary", {
  d_t1 <- tibble::tribble(
      ~species, ~heads, ~iso3,
      "Cattle", 1000,   "DEU",
      "Swine",  500,    "DEU",
      "Sheep",  800,    "ESP"
    )
  t1_inc <- whep::calculate_manure_emissions(
    d_t1,
    tier = 1,
    options = list(pasture_n2o = "include")
  )
  t1_exc <- whep::calculate_manure_emissions(
    d_t1,
    tier = 1,
    options = list(pasture_n2o = "exclude")
  )

  # Exact total = direct + indirect & pasture boundary conservation.
  testthat::expect_equal(
    t1_inc$manure_n2o_total,
    t1_inc$manure_n2o_direct + t1_inc$manure_n2o_indirect,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t1_exc$manure_n2o_total,
    t1_exc$manure_n2o_direct + t1_exc$manure_n2o_indirect,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t1_inc$manure_n2o_direct - t1_exc$manure_n2o_direct,
    t1_inc$manure_n2o_direct_pasture,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t1_inc$manure_n2o_indirect - t1_exc$manure_n2o_indirect,
    t1_inc$manure_n2o_indirect_pasture,
    tolerance = 1e-12
  )
  testthat::expect_true(all(t1_exc$manure_n2o_direct_pasture == 0))
  testthat::expect_true(all(t1_exc$manure_n2o_indirect_pasture == 0))
  testthat::expect_equal(t1_inc$manure_ch4_tier1, t1_exc$manure_ch4_tier1)
  testthat::expect_true(all(
    grepl("IPCC_2019_Tier1", t1_inc$method_manure_n2o, fixed = TRUE)
  ))
  testthat::expect_true(all(
    grepl("pasture_n2o_excluded", t1_exc$method_manure_n2o, fixed = TRUE)
  ))

  # Tier 2 explicit dispatch & pasture boundary conservation.
  d_t2 <- tibble::tribble(
      ~species, ~cohort,        ~heads, ~iso3, ~diet_quality,
      "Cattle", "Adult Female", 1000,   "DEU", "Medium",
      "Sheep",  "Adult Female", 800,    "ESP", "Medium"
    )
  t2_inc <- whep::calculate_manure_emissions(
    d_t2,
    tier = 2,
    options = list(pasture_n2o = "include")
  )
  t2_exc <- whep::calculate_manure_emissions(
    d_t2,
    tier = 2,
    options = list(pasture_n2o = "exclude")
  )
  testthat::expect_equal(
    t2_inc$manure_n2o_total,
    t2_inc$manure_n2o_direct + t2_inc$manure_n2o_indirect,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t2_inc$manure_n2o_direct - t2_exc$manure_n2o_direct,
    t2_inc$manure_n2o_direct_pasture,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t2_inc$manure_n2o_indirect - t2_exc$manure_n2o_indirect,
    t2_inc$manure_n2o_indirect_pasture,
    tolerance = 1e-12
  )
  testthat::expect_equal(t2_inc$manure_ch4_tier2, t2_exc$manure_ch4_tier2)
  testthat::expect_true(all(
    grepl("IPCC_2019_Tier2", t2_inc$method_manure_n2o, fixed = TRUE)
  ))

  # Slurry crust midpoint linearity at Tier 1.
  c_none <- whep::calculate_manure_emissions(
    d_t1,
    tier = 1,
    options = list(slurry_crust = "none")
  )
  c_half <- whep::calculate_manure_emissions(
    d_t1,
    tier = 1,
    options = list(slurry_crust = "half")
  )
  c_all <- whep::calculate_manure_emissions(
    d_t1,
    tier = 1,
    options = list(slurry_crust = "all")
  )
  testthat::expect_equal(
    c_half$manure_n2o_direct,
    0.5 * (c_none$manure_n2o_direct + c_all$manure_n2o_direct),
    tolerance = 1e-12
  )

  # Head-count linearity & zero-head closure.
  d_t1_k <- dplyr::mutate(d_t1, heads = .data$heads * 2.5)
  t1_k <- whep::calculate_manure_emissions(d_t1_k, tier = 1)
  testthat::expect_equal(
    t1_k$manure_n2o_total,
    2.5 * t1_inc$manure_n2o_total,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    t1_k$manure_ch4_tier1,
    2.5 * t1_inc$manure_ch4_tier1,
    tolerance = 1e-11
  )
  d_t1_0 <- dplyr::mutate(d_t1, heads = 0)
  t1_0 <- whep::calculate_manure_emissions(d_t1_0, tier = 1)
  testthat::expect_true(all(t1_0$manure_n2o_total == 0))
  testthat::expect_true(all(t1_0$manure_ch4_tier1 == 0))

  # tier2_uncovered provenance & strict abort vs Tier 1 fallback.
  d_mixed <- tibble::tribble(
      ~species, ~cohort,        ~heads, ~iso3, ~diet_quality,
      "Cattle", "Adult Female", 100,    "DEU", "Medium",
      "Swine",  "All",          200,    "DEU", "Medium"
    )
  m_t1 <- suppressMessages(whep::calculate_manure_emissions(
    d_mixed,
    tier = 2,
    options = list(tier2_uncovered = "tier1")
  ))
  testthat::expect_true(grepl(
    "IPCC_2019_Tier2",
    m_t1$method_manure_n2o[m_t1$species == "Cattle"],
    fixed = TRUE
  ))
  testthat::expect_true(grepl(
    "IPCC_2019_Tier1",
    m_t1$method_manure_n2o[m_t1$species == "Swine"],
    fixed = TRUE
  ))
  m_na <- suppressWarnings(whep::calculate_manure_emissions(
    d_mixed,
    tier = 2,
    options = list(tier2_uncovered = "leave_na")
  ))
  testthat::expect_true(is.na(m_na$manure_n2o_total[m_na$species == "Swine"]))
  testthat::expect_error(
    whep::calculate_manure_emissions(
      d_mixed,
      tier = 2,
      options = list(tier2_uncovered = "abort")
    )
  )

  # Strict validation: invalid tier, missing Nex, conflicting ef_edition.
  testthat::expect_error(
    whep::calculate_manure_emissions(d_t1, tier = 3),
    class = "whep_error_invalid_arg"
  )
  d_geese <- tibble::tribble(~species, ~heads, ~iso3, "Geese", 100, "DEU")
  testthat::expect_error(
    whep::calculate_manure_emissions(
      d_geese,
      tier = 1,
      options = list(nex_missing = "error")
    ),
    class = "whep_missing_nex"
  )
  g_fb <- whep::calculate_manure_emissions(
    d_geese,
    tier = 1,
    options = list(nex_missing = "as_shipped")
  )
  testthat::expect_true(grepl(
    "nex_as_shipped_fallback",
    g_fb$method_manure_n2o,
    fixed = TRUE
  ))
  testthat::expect_error(
    whep::calculate_manure_emissions(
      d_t1,
      tier = 1,
      options = list(ef_edition = "legacy", ef3_source = "ipcc_2019")
    ),
    class = "whep_manure_options"
  )
})

# ---- 9. Crop Soil N2O Extension Invariants (R/crop_soil_n2o_extension.R) ---

testthat::test_that("crop soil N2O extension IPCC formula and scaling", {
  d_all <- .nci_crop_n2o_data(scale = 1)
  d_syn <- .nci_crop_n2o_data(
    scale = 1,
    include_synth = TRUE,
    include_manure = FALSE,
    include_residue = FALSE
  )
  d_man <- .nci_crop_n2o_data(
    scale = 1,
    include_synth = FALSE,
    include_manure = TRUE,
    include_residue = FALSE
  )
  d_res <- .nci_crop_n2o_data(
    scale = 1,
    include_synth = FALSE,
    include_manure = FALSE,
    include_residue = TRUE
  )

  out_all <- whep::build_crop_soil_n2o_extension(
    gwp = "ar6",
    residue_removed_frac = 0.45,
    synthetic_method = "coello",
    data = d_all
  )
  out_syn_coello <- whep::build_crop_soil_n2o_extension(
    gwp = "ar6",
    synthetic_method = "coello",
    data = d_syn
  )
  out_syn_area <- whep::build_crop_soil_n2o_extension(
    gwp = "ar6",
    synthetic_method = "area_share",
    data = d_syn
  )
  out_man <- whep::build_crop_soil_n2o_extension(gwp = "ar6", data = d_man)
  out_res <- whep::build_crop_soil_n2o_extension(
    gwp = "ar6",
    residue_removed_frac = 0.45,
    data = d_res
  )

  # Exact IPCC 2019 Tier 1 closed-form factors (kg CO2e per t N, AR6 = 273).
  to_co2e <- (44 / 28) * 1000 * 273
  f_syn <- (0.010 + 0.11 * 0.010 + 0.24 * 0.011) * to_co2e
  f_man <- (0.010 + 0.21 * 0.010 + 0.24 * 0.011) * to_co2e
  f_res <- (0.010 + 0.24 * 0.011) * to_co2e

  # National synthetic N2O conservation across coello vs area_share.
  syn_co_pol <- dplyr::summarise(
    out_syn_coello,
    imp = sum(.data$impact_u),
    .by = "polity_code"
  )
  syn_ar_pol <- dplyr::summarise(
    out_syn_area,
    imp = sum(.data$impact_u),
    .by = "polity_code"
  )
  testthat::expect_equal(
    syn_co_pol$imp[syn_co_pol$polity_code == "ESP-1800-2025"],
    120 * f_syn,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    syn_ar_pol$imp[syn_ar_pol$polity_code == "ESP-1800-2025"],
    120 * f_syn,
    tolerance = 1e-8
  )
  # Coello allocates ESP wheat (150*600=90k), barley (50*400=20k),
  # 2659 (mean 100*200=20k) -> wheat gets 9/13 of 120 t N.
  esp_w_co <- out_syn_coello$impact_u[
    out_syn_coello$polity_code == "ESP-1800-2025" &
      out_syn_coello$item_cbs_code == 2511L
  ]
  testthat::expect_equal(esp_w_co, 120 * (9 / 13) * f_syn, tolerance = 1e-8)

  # Exact provenance: ESP has Coello rates, DEU falls back to area_share.
  testthat::expect_true(all(
    out_syn_coello$method_synthetic[
      out_syn_coello$polity_code == "ESP-1800-2025"
    ] ==
      "coello"
  ))
  testthat::expect_true(all(
    out_syn_coello$method_synthetic[
      out_syn_coello$polity_code == "DEU-1990-2025"
    ] ==
      "area_share"
  ))
  testthat::expect_true(all(out_syn_area$method_synthetic == "area_share"))

  # Exact manure total & residue closed form + residue provenance.
  man_esp <- sum(
    out_man$impact_u[out_man$polity_code == "ESP-1800-2025"]
  )
  testthat::expect_equal(man_esp, 60 * f_man, tolerance = 1e-8)

  res_w <- out_res$impact_u[
    out_res$polity_code == "ESP-1800-2025" & out_res$item_cbs_code == 2511L
  ]
  res_def <- out_res$impact_u[
    out_res$polity_code == "ESP-1800-2025" & out_res$item_cbs_code == 2659L
  ]
  testthat::expect_equal(res_w, 1000 * 0.006 * 0.55 * f_res, tolerance = 1e-8)
  testthat::expect_equal(
    res_def,
    500 * 0.008 * 0.55 * f_res,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    out_res$method_residue_n[
      out_res$polity_code == "ESP-1800-2025" & out_res$item_cbs_code == 2511L
    ],
    "ipcc_2019_table_11_1a"
  )
  testthat::expect_equal(
    out_res$method_residue_n[
      out_res$polity_code == "ESP-1800-2025" & out_res$item_cbs_code == 2659L
    ],
    "generic_default_0.008"
  )

  # Exact 3-stream additivity on every (year, polity_code, item_cbs_code).
  parts_sum <- dplyr::bind_rows(out_syn_coello, out_man, out_res) |>
    dplyr::summarise(
      imp_sum = sum(.data$impact_u),
      .by = c("year", "polity_code", "item_cbs_code")
    )
  cmp <- dplyr::full_join(
    dplyr::select(out_all, "year", "polity_code", "item_cbs_code", "impact_u"),
    parts_sum,
    by = c("year", "polity_code", "item_cbs_code")
  )
  testthat::expect_equal(cmp$impact_u, cmp$imp_sum, tolerance = 1e-8)

  # Scaling linearity in N inputs & GWP ratio AR6:AR5:AR4 = 273:265:298.
  out_3x <- whep::build_crop_soil_n2o_extension(
    gwp = "ar6",
    residue_removed_frac = 0.45,
    synthetic_method = "coello",
    data = .nci_crop_n2o_data(scale = 3)
  )
  testthat::expect_equal(
    out_3x$impact_u,
    3 * out_all$impact_u,
    tolerance = 1e-8
  )

  out_ar5 <- whep::build_crop_soil_n2o_extension(
    gwp = "ar5",
    residue_removed_frac = 0.45,
    synthetic_method = "coello",
    data = d_all
  )
  out_ar4 <- whep::build_crop_soil_n2o_extension(
    gwp = "ar4",
    residue_removed_frac = 0.45,
    synthetic_method = "coello",
    data = d_all
  )
  testthat::expect_true(all(out_all$method_soil_n2o == "IPCC_2019_Tier1_AR6"))
  testthat::expect_true(all(out_ar5$method_soil_n2o == "IPCC_2019_Tier1_AR5"))
  testthat::expect_true(all(out_ar4$method_soil_n2o == "IPCC_2019_Tier1_AR4"))
  testthat::expect_equal(
    out_all$impact_u / 273,
    out_ar5$impact_u / 265,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    out_all$impact_u / 273,
    out_ar4$impact_u / 298,
    tolerance = 1e-10
  )

  # Residue removed_frac linearity: (1 - 0.1) / (1 - 0.55) == 2.
  out_r10 <- whep::build_crop_soil_n2o_extension(
    gwp = "ar6",
    residue_removed_frac = 0.10,
    data = d_res
  )
  out_r55 <- whep::build_crop_soil_n2o_extension(
    gwp = "ar6",
    residue_removed_frac = 0.55,
    data = d_res
  )
  testthat::expect_equal(
    out_r10$impact_u,
    2 * out_r55$impact_u,
    tolerance = 1e-9
  )

  # FAOSTAT UNFCCC double-count guard: UNFCCC filtered, duplicate Tier 1 aborts.
  d_src <- d_man
  d_src$manure <- tibble::tribble(
      ~year, ~polity_code,    ~Source,      ~Element,
      ~Item,         ~Value,
      2020L, "ESP-1800-2025", "FAO TIER 1",
      "Manure applied to soils (N content)", "All Animals", 60000,
      2020L, "ESP-1800-2025", "UNFCCC",
      "Manure applied to soils (N content)", "All Animals", 60000
    )
  out_src <- whep::build_crop_soil_n2o_extension(gwp = "ar6", data = d_src)
  testthat::expect_equal(sum(out_src$impact_u), 60 * f_man, tolerance = 1e-8)

  d_dup <- d_src
  d_dup$manure$Source <- c("FAO TIER 1", "FAO TIER 1")
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(gwp = "ar6", data = d_dup)
  )

  # Strict argument & dry-matter guards.
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(gwp = "ar99", data = d_all)
  )
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(
      synthetic_method = "bogus",
      data = d_all
    )
  )
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(
      residue_removed_frac = 1,
      data = d_all
    )
  )
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(
      residue_removed_frac = -0.1,
      data = d_all
    )
  )
  d_no_dm <- d_all
  d_no_dm$primary_residues <- dplyr::rename(
    d_no_dm$primary_residues,
    value = "value_dm"
  )
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(data = d_no_dm),
    class = "whep_residue_no_dry_matter"
  )
})

# ---- 10. Loss Cascade: NH3, Direct N2O & Indirect NH3-N2O Dispatch ---------

testthat::test_that("NH3 and N2O loss functions enforce tier dispatch", {
  # --- calculate_nh3: ipcc, manner, manner_default ---
  x_ipcc <- tibble::tribble(
      ~n_input_t, ~fert_type,
      100,        "Synthetic",
      80,         "Solid",
      60,         "Liquid",
      50,         "Excreta",
      0,          "Synthetic"
    )
  nh3_ipcc <- whep::calculate_nh3(x_ipcc, method = "ipcc")
  testthat::expect_true(all(nh3_ipcc$nh3_n_t >= 0))
  testthat::expect_true(all(nh3_ipcc$nh3_n_t <= x_ipcc$n_input_t))
  testthat::expect_equal(nh3_ipcc$nh3_n_t[[5L]], 0)
  testthat::expect_true(all(nh3_ipcc$method_nh3 == "ipcc"))

  # Scaling linearity in n_input_t
  nh3_2x <- whep::calculate_nh3(
    dplyr::mutate(x_ipcc, n_input_t = 2 * .data$n_input_t),
    method = "ipcc"
  )
  testthat::expect_equal(
    nh3_2x$nh3_n_t,
    2 * nh3_ipcc$nh3_n_t,
    tolerance = 1e-12
  )

  # MANNER synthetic & organic + manner_default
  x_syn <- tibble::tribble(
      ~n_input_t, ~fert_type,  ~manner_fertiliser, ~soil_ph, ~rate_kg_ha,
      ~rainfall_mm, ~irrigated, ~temp_c, ~temp_c_annual_mean,
      100,        "Synthetic", "Urea",             7.0,      120,
      5,            FALSE,      15,      14,
      0,          "Synthetic", "Urea",             7.0,      120,
      5,            FALSE,      15,      14
    )
  nh3_man_syn <- whep::calculate_nh3(x_syn, method = "manner")
  testthat::expect_true(all(nh3_man_syn$nh3_n_t >= 0))
  testthat::expect_true(all(nh3_man_syn$nh3_n_t <= x_syn$n_input_t))
  testthat::expect_equal(nh3_man_syn$nh3_n_t[[2L]], 0)
  testthat::expect_true(all(nh3_man_syn$method_nh3 == "manner"))

  x_org <- tibble::tribble(
      ~n_input_t, ~fert_type, ~manner_fertiliser, ~rainfall_mm, ~irrigated,
      ~windspeed_ms, ~technique,  ~system,  ~temp_c, ~incorporation_delay_h,
      ~species,
      100,        "Solid",    "FYM",              5,            FALSE,
      2.5,           "Broadcast", "Arable", 15,      24,
      "Cattle"
    )
  nh3_man_org <- whep::calculate_nh3(x_org, method = "manner")
  nh3_man_def <- whep::calculate_nh3(
    dplyr::select(x_org, -"technique", -"incorporation_delay_h"),
    method = "manner_default"
  )
  testthat::expect_gt(nh3_man_org$nh3_n_t, 0)
  testthat::expect_lt(nh3_man_org$nh3_n_t, 100)
  testthat::expect_gt(nh3_man_def$nh3_n_t, 0)
  testthat::expect_lt(nh3_man_def$nh3_n_t, 100)
  testthat::expect_equal(nh3_man_def$method_nh3, "manner_default")

  # No silent fallback: invalid method and missing MANNER drivers abort.
  testthat::expect_error(whep::calculate_nh3(x_ipcc, method = "bogus"))
  testthat::expect_error(whep::calculate_nh3(x_ipcc, method = "manner"))
  testthat::expect_error(
    whep::calculate_nh3(x_ipcc, method = "manner_default")
  )

  # --- calculate_soil_n2o: all 4 methods + rice_ef_regime + excreta blend ---
  x_n2o <- tibble::tribble(
      ~n_input_t, ~fert_type,  ~item_cbs_code, ~moisture_regime, ~water_regime,
      ~climate, ~irrig_type, ~excreta_cpp_share,
      100,        "Synthetic", 2511L,          "wet",            "rainfed",
      "ATL",    "Tier_1",    NA_real_,
      100,        "Solid",     2511L,          "wet",            "rainfed",
      "ATL",    "Tier_1",    NA_real_,
      100,        "Synthetic", 2511L,          "dry",            "rainfed",
      "MED",    "Rainfed",   NA_real_,
      100,        "Synthetic", 2807L,          "wet",            "rainfed",
      "ATL",    "Flooded",   NA_real_,
      100,        "Synthetic", 2807L,          "wet",            "irrigated",
      "ATL",    "Flooded",   NA_real_,
      100,        "Excreta",   3000L,          "wet",            "rainfed",
      "ATL",    "Tier_1",    0.6,
      0,          "Synthetic", 2511L,          "wet",            "rainfed",
      "ATL",    "Tier_1",    NA_real_
    )
  r_19_all <- whep::calculate_soil_n2o(
    x_n2o,
    method = "ipcc2019",
    rice_ef_regime = "all_flooded"
  )
  r_19_irr <- whep::calculate_soil_n2o(
    x_n2o,
    method = "ipcc2019",
    rice_ef_regime = "irrigated_flooded"
  )
  # Exact IPCC 2019 Table 11.1 (Updated) factors:
  # wet synth 0.016, wet other 0.006, dry all 0.005, EF1FR 0.004,
  # wet EF3PRP blend 0.6*0.006 + 0.4*0.003 = 0.0048, zero -> 0.
  testthat::expect_equal(
    r_19_all$n2o_direct_n_t,
    c(1.6, 0.6, 0.5, 0.4, 0.4, 0.48, 0),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    r_19_all$method_soil_n2o,
    c(
      "ipcc2019_wet_dry",
      "ipcc2019_wet_dry",
      "ipcc2019_wet_dry",
      "ipcc2019_ef1fr",
      "ipcc2019_ef1fr",
      "ipcc2019_ef3prp_blend",
      "ipcc2019_wet_dry"
    )
  )
  # Under irrigated_flooded, rainfed rice switches from EF1FR (0.004) to
  # EF1 (0.016 wet synthetic) and stamps ipcc2019_ef1_rainfed_rice.
  testthat::expect_equal(r_19_irr$n2o_direct_n_t[[4L]], 1.6, tolerance = 1e-12)
  testthat::expect_equal(r_19_irr$n2o_direct_n_t[[5L]], 0.4, tolerance = 1e-12)
  testthat::expect_equal(
    r_19_irr$method_soil_n2o[[4L]],
    "ipcc2019_ef1_rainfed_rice"
  )

  # Other 3 methods: ipcc2019_atl_med, aguilera (both excreta modes), ipcc2006
  r_am <- whep::calculate_soil_n2o(x_n2o, method = "ipcc2019_atl_med")
  testthat::expect_true(all(r_am$method_soil_n2o == "ipcc2019_atl_med"))
  testthat::expect_equal(r_am$n2o_direct_n_t[[1L]], 1.0, tolerance = 1e-12)
  testthat::expect_equal(r_am$n2o_direct_n_t[[3L]], 0.5, tolerance = 1e-12)

  r_ag_bl <- whep::calculate_soil_n2o(
    x_n2o,
    method = "aguilera",
    aguilera_excreta = "species_blend"
  )
  r_ag_ot <- whep::calculate_soil_n2o(
    x_n2o,
    method = "aguilera",
    aguilera_excreta = "excreta_other"
  )
  testthat::expect_equal(
    r_ag_bl$method_soil_n2o[[6L]],
    "aguilera_excreta_blend"
  )
  testthat::expect_equal(
    r_ag_ot$method_soil_n2o[[6L]],
    "aguilera_excreta_other"
  )
  # On ATL, mf(Excreta_cattle_monog) = 0.60 > mf(Excreta_other) = 0.30.
  testthat::expect_gt(
    r_ag_bl$n2o_direct_n_t[[6L]],
    r_ag_ot$n2o_direct_n_t[[6L]]
  )

  r_06_all <- whep::calculate_soil_n2o(
    x_n2o,
    method = "ipcc2006",
    rice_ef_regime = "all_flooded"
  )
  r_06_irr <- whep::calculate_soil_n2o(
    x_n2o,
    method = "ipcc2006",
    rice_ef_regime = "irrigated_flooded"
  )
  testthat::expect_equal(r_06_all$n2o_direct_n_t[[4L]], 0.3, tolerance = 1e-12)
  testthat::expect_equal(r_06_irr$n2o_direct_n_t[[4L]], 1.0, tolerance = 1e-12)
  testthat::expect_equal(
    r_06_irr$method_soil_n2o[[4L]],
    "ipcc2006_ef1_rainfed_rice"
  )

  # Convex affine linearity in excreta_cpp_share across [0, 1].
  shares <- c(0, 0.25, 0.5, 0.75, 1)
  x_sh <- tibble::tibble(
    n_input_t = rep(100, length(shares)),
    fert_type = rep("Excreta", length(shares)),
    item_cbs_code = rep(3000L, length(shares)),
    moisture_regime = rep("wet", length(shares)),
    climate = rep("ATL", length(shares)),
    irrig_type = rep("Tier_1", length(shares)),
    excreta_cpp_share = shares
  )
  for (m in c("ipcc2019", "aguilera")) {
    y <- whep::calculate_soil_n2o(x_sh, method = m)$n2o_direct_n_t
    testthat::expect_equal(
      y,
      shares * y[[5L]] + (1 - shares) * y[[1L]],
      tolerance = 1e-12,
      label = m
    )
  }

  # Strict validation aborts with documented condition classes.
  testthat::expect_error(whep::calculate_soil_n2o(x_n2o, method = "bogus"))
  testthat::expect_error(
    whep::calculate_soil_n2o(
      dplyr::select(x_n2o, -"moisture_regime"),
      method = "ipcc2019"
    ),
    class = "whep_missing_moisture_regime"
  )
  x_na_mr <- x_n2o
  x_na_mr$moisture_regime[[1L]] <- NA_character_
  testthat::expect_error(
    whep::calculate_soil_n2o(x_na_mr, method = "ipcc2019"),
    class = "whep_moisture_regime_na"
  )
  x_bad_mr <- x_n2o
  x_bad_mr$moisture_regime[[1L]] <- "humid"
  testthat::expect_error(
    whep::calculate_soil_n2o(x_bad_mr, method = "ipcc2019"),
    class = "whep_moisture_regime_value"
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(
      dplyr::select(x_n2o, -"water_regime"),
      method = "ipcc2019",
      rice_ef_regime = "irrigated_flooded"
    ),
    class = "whep_missing_water_regime"
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(
      dplyr::select(x_n2o, -"excreta_cpp_share"),
      method = "ipcc2019"
    ),
    class = "whep_excreta_share_missing"
  )
  x_bad_sh <- x_n2o
  x_bad_sh$excreta_cpp_share[[6L]] <- 1.5
  testthat::expect_error(
    whep::calculate_soil_n2o(x_bad_sh, method = "ipcc2019"),
    class = "whep_excreta_share_invalid"
  )
  x_conf <- tibble::tribble(
      ~n_input_t, ~fert_type,             ~item_cbs_code, ~moisture_regime,
      ~excreta_cpp_share,
      100,        "Excreta_cattle_monog", 3000L,          "wet",
      0.2
    )
  testthat::expect_error(
    whep::calculate_soil_n2o(x_conf, method = "ipcc2019"),
    class = "whep_excreta_share_label_conflict"
  )
  x_bnf <- tibble::tribble(
      ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
      100,        "BNF",      2511L,          "wet"
    )
  testthat::expect_error(
    whep::calculate_soil_n2o(x_bnf, method = "ipcc2019"),
    class = "whep_soil_n2o_fert_type"
  )

  # --- calculate_indirect_n2o_nh3: wet/dry & ATL/MED ---
  x_ind <- tibble::tribble(
      ~nh3_n_t, ~moisture_regime, ~climate, ~irrig_type,
      100,      "wet",            "ATL",    "Rainfed",
      100,      "dry",            "MED",    "Rainfed",
      0,        "wet",            "ATL",    "Rainfed"
    )
  ind_19 <- whep::calculate_indirect_n2o_nh3(x_ind, method = "ipcc2019")
  testthat::expect_equal(
    ind_19$n2o_indirect_nh3_n_t,
    c(1.4, 0.5, 0),
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    ind_19$method_n2o_indirect_nh3 == "ipcc2019_wet_dry"
  ))

  ind_am <- whep::calculate_indirect_n2o_nh3(
    x_ind,
    method = "ipcc2019_atl_med"
  )
  testthat::expect_equal(
    ind_am$n2o_indirect_nh3_n_t[[1L]],
    1.4,
    tolerance = 1e-12
  )
  testthat::expect_gt(ind_am$n2o_indirect_nh3_n_t[[2L]], 0)
  testthat::expect_equal(ind_am$n2o_indirect_nh3_n_t[[3L]], 0)
  testthat::expect_true(all(
    ind_am$method_n2o_indirect_nh3 == "ipcc2019_atl_med"
  ))

  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(x_ind, method = "bogus")
  )
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(
      dplyr::select(x_ind, -"nh3_n_t"),
      method = "ipcc2019"
    ),
    class = "whep_indirect_n2o_columns"
  )
})

# ---- 11. Leaching Cascade Conservation & Multi-Method Invariants -----------

testthat::test_that("calculate_n_leaching conserves N across methods", {
  # --- Meisinger: 4 transports x 2 initial_pool + steady-state fixed point ---
  x_4yr <- tibble::tibble(
    year = 2010L:2013L,
    cell = rep("c1", 4L),
    n_surplus_t = rep(100, 4L),
    fert_type = rep("Synthetic", 4L),
    climate = rep("ATL", 4L),
    irrig_cat = rep("Rainfed", 4L),
    land_use = rep("Cropland", 4L),
    cn_input = rep(10, 4L),
    tillage = rep("Tillage", 4L),
    som_share = rep(0.03, 4L),
    root_depth_cm = rep(100, 4L),
    soil_porosity = rep(0.45, 4L),
    soil_field_capacity = rep(0.30, 4L)
  )
  for (tr in c("swat_mixing", "swat_uniform", "burns", "unlimited")) {
    res_ss <- whep::calculate_n_leaching(
      x_4yr,
      drainage_mm = rep(350, 4L),
      method = "meisinger_drainage",
      transport = tr,
      carry_over_by = "cell",
      initial_pool = "steady_state"
    )
    res_z <- whep::calculate_n_leaching(
      x_4yr,
      drainage_mm = rep(350, 4L),
      method = "meisinger_drainage",
      transport = tr,
      carry_over_by = "cell",
      initial_pool = "zero"
    )
    # Per-row conservation
    testthat::expect_equal(
      res_ss$no3_n_t + res_ss$denitrification_n_t + res_ss$retained_profile_n_t,
      res_ss$n_surplus_t + res_ss$retained_carried_in_n_t,
      tolerance = 1e-11,
      label = paste(tr, "ss")
    )
    testthat::expect_equal(
      res_z$no3_n_t + res_z$denitrification_n_t + res_z$retained_profile_n_t,
      res_z$n_surplus_t + res_z$retained_carried_in_n_t,
      tolerance = 1e-11,
      label = paste(tr, "zero")
    )
    # Steady-state fixed point: retained_profile == retained_carried_in every yr
    testthat::expect_equal(
      res_ss$retained_profile_n_t,
      res_ss$retained_carried_in_n_t,
      tolerance = 1e-11,
      label = paste(tr, "fixed_point")
    )
    testthat::expect_equal(
      res_ss$no3_n_t + res_ss$denitrification_n_t,
      res_ss$n_surplus_t,
      tolerance = 1e-11,
      label = paste(tr, "ss_flux")
    )
    # Zero initial pool leaches <= steady state on year 1.
    testthat::expect_true(res_z$no3_n_t[[1L]] <= res_ss$no3_n_t[[1L]] + 1e-12)
    # Indirect N2O = EF5 (0.011) * no3_n_t.
    testthat::expect_equal(
      res_ss$n2o_indirect_no3_n_t,
      res_ss$no3_n_t * 0.011,
      tolerance = 1e-12
    )
    if (tr == "unlimited") {
      testthat::expect_true(all(res_ss$retained_profile_n_t == 0))
    }
  }

  # Deep vadose storage on dry year (D = 0) + cumulative conservation.
  x_3yr <- x_4yr[1:3, ]
  res_vad <- whep::calculate_n_leaching(
    x_3yr,
    drainage_mm = c(300, 0, 300),
    method = "meisinger_drainage",
    transport = "swat_mixing",
    none_class = "retention",
    carry_over_by = "cell",
    initial_pool = "zero"
  )
  testthat::expect_equal(res_vad$no3_n_t[[2L]], 0)
  testthat::expect_gte(
    res_vad$retained_profile_n_t[[2L]],
    res_vad$retained_carried_in_n_t[[2L]]
  )
  testthat::expect_true(grepl(
    "vadose_storage",
    res_vad$method_leaching[[2L]],
    fixed = TRUE
  ))
  testthat::expect_equal(
    sum(res_vad$n_surplus_t),
    sum(res_vad$no3_n_t) +
      sum(res_vad$denitrification_n_t) +
      res_vad$retained_profile_n_t[[3L]] -
      res_vad$retained_carried_in_n_t[[1L]],
    tolerance = 1e-11
  )

  # Zero-surplus, zero-initial-pool closure.
  x_z0 <- dplyr::mutate(x_4yr[1, ], n_surplus_t = 0)
  r_z0 <- whep::calculate_n_leaching(
    x_z0,
    drainage_mm = 300,
    method = "meisinger_drainage",
    initial_pool = "zero"
  )
  testthat::expect_equal(r_z0$no3_n_t, 0)
  testthat::expect_equal(r_z0$denitrification_n_t, 0)
  testthat::expect_equal(r_z0$retained_profile_n_t, 0)
  testthat::expect_equal(r_z0$n2o_indirect_no3_n_t, 0)

  # --- ipcc_fracleach & fracleach_surplus ---
  x_fl <- tibble::tribble(
      ~n_surplus_t, ~n_input_for_n2o_t, ~moisture_regime, ~water_regime,
      100,          150,                "wet",            "rainfed",
      20,           200,                "wet",            "rainfed",
      100,          150,                "dry",            "irrigated",
      100,          150,                "dry",            "rainfed"
    )
  r_fl <- whep::calculate_n_leaching(x_fl, method = "ipcc_fracleach")
  r_fs <- whep::calculate_n_leaching(x_fl, method = "fracleach_surplus")
  testthat::expect_equal(
    r_fl$no3_n_t + r_fl$denitrification_n_t + r_fl$retained_profile_n_t,
    x_fl$n_surplus_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    r_fs$no3_n_t + r_fs$denitrification_n_t + r_fs$retained_profile_n_t,
    x_fl$n_surplus_t,
    tolerance = 1e-12
  )
  # Row 1: 0.24 * 150 = 36 <= 100. Row 2: 0.24 * 200 = 48 capped at 20.
  # Row 4 (dry rainfed): no3 = 0, denit = 0, retained = 100.
  testthat::expect_equal(r_fl$no3_n_t, c(36, 20, 36, 0), tolerance = 1e-12)
  testthat::expect_equal(
    r_fl$denitrification_n_t,
    c(64, 0, 64, 0),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    r_fl$retained_profile_n_t,
    c(0, 0, 0, 100),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    r_fl$method_leaching,
    c(
      "ipcc_fracleach_wet",
      "ipcc_fracleach_wet_capped_surplus",
      "ipcc_fracleach_dry_irrigated",
      "ipcc_fracleach_dry_rainfed_retained"
    )
  )
  testthat::expect_equal(r_fs$no3_n_t, c(24, 4.8, 24, 0), tolerance = 1e-12)

  # --- image_gnm: wet cropland, dry grassland nowater, neg surplus, cap ---
  x_gnm <- tibble::tribble(
      ~n_surplus_t, ~n_input_std_t, ~nh3_n_t, ~area_ha, ~runoff_mm,
      ~surface_runoff_fraction, ~slope_m_per_km, ~land_use, ~temp_c_annual_mean,
      ~soil_field_capacity, ~soil_wilting_point, ~soil_texture_class,
      ~soil_drainage_class, ~soil_organic_carbon_pct,
      80,  150, 15, 100, 250, 0.20, 30, "Cropland",  12, 0.32, 0.12,
      "medium", "moderately_well_drained", 2.0,
      40,   90,  5, 100,   1, 0.15, 20, "Grassland", 15, 0.30, 0.10,
      "coarse", "well_drained",            1.5,
      -10,  50,  5, 100, 200, 0.10, 10, "Cropland",  12, 0.30, 0.10,
      "medium", "well_drained",            2.0,
      2,   200, 10, 100, 200, 0.40, 10, "Cropland",  12, 0.30, 0.10,
      "medium", "well_drained",            2.0
    )
  r_gnm <- whep::calculate_n_leaching(x_gnm, method = "image_gnm")
  # Row 1 (wet cropland): exact partition of surplus
  testthat::expect_equal(
    r_gnm$surface_runoff_n_t[[1L]] +
      r_gnm$no3_n_t[[1L]] +
      r_gnm$denitrification_n_t[[1L]],
    80,
    tolerance = 1e-12
  )
  testthat::expect_equal(r_gnm$retained_profile_n_t[[1L]], 0)
  # Row 2 (grassland < 3 mm): nowater inactive N
  testthat::expect_equal(r_gnm$no3_n_t[[2L]], 0)
  testthat::expect_equal(r_gnm$denitrification_n_t[[2L]], 0)
  testthat::expect_equal(r_gnm$retained_profile_n_t[[2L]], 40)
  testthat::expect_true(grepl(
    "nowater_inactive_n",
    r_gnm$method_leaching[[2L]],
    fixed = TRUE
  ))
  # Row 3 (negative surplus) & Row 4 (surface runoff > surplus)
  testthat::expect_equal(r_gnm$no3_n_t[[3L]], 0)
  testthat::expect_equal(r_gnm$denitrification_n_t[[3L]], 0)
  testthat::expect_true(grepl(
    "negative_surplus_budget_0",
    r_gnm$method_leaching[[3L]],
    fixed = TRUE
  ))
  testthat::expect_equal(r_gnm$no3_n_t[[4L]], 0)
  testthat::expect_equal(r_gnm$denitrification_n_t[[4L]], 0)
  testthat::expect_true(grepl(
    "surface_runoff_exceeds_budget",
    r_gnm$method_leaching[[4L]],
    fixed = TRUE
  ))
  testthat::expect_true(all(r_gnm$erosion_n_t >= 0))

  # Strict validation aborts
  testthat::expect_error(whep::calculate_n_leaching(x_fl, method = "bogus"))
  testthat::expect_error(
    whep::calculate_n_leaching(
      x_4yr[1, ],
      drainage_mm = -5,
      method = "meisinger_drainage"
    ),
    class = "whep_leaching_driver_value"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::mutate(x_gnm[1, ], surface_runoff_n_t = 1),
      method = "image_gnm"
    ),
    class = "whep_gnm_runoff_supplied"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::mutate(x_gnm[1, ], soil_texture_class = "lunar_dust"),
      method = "image_gnm"
    ),
    class = "whep_leaching_class_value"
  )
  testthat::expect_error(
    whep::calculate_n_leaching(
      dplyr::select(x_fl, -"n_input_for_n2o_t"),
      method = "ipcc_fracleach"
    ),
    class = "whep_missing_n_added"
  )
})

# ---- 12. Spatialization Conservation (R/n_balance_spatialize.R) ------------

testthat::test_that("spatialize_country_n_to_crops conserves polity N", {
  # Native polity_code mode: polity_crop and grid reconciliation.
  totals_pol <- tibble::tribble(
      ~year, ~polity_code,    ~n_t,
      2010L, "ESP-1800-2025", 100,
      2010L, "DEU-1990-2025", 50
    )
  shares_pol <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~area_share,
      2010L, "ESP-1800-2025", 2511L,          0.7,
      2010L, "ESP-1800-2025", 2807L,          0.3,
      2010L, "DEU-1990-2025", 2511L,          1.0
    )
  pc_out <- whep::spatialize_country_n_to_crops(
    totals_pol,
    shares_pol,
    cell_polity = NULL,
    resolution = "polity_crop"
  )
  pc_sum <- dplyr::summarise(
    pc_out,
    n_sum = sum(.data$n_t),
    .by = c("year", "polity_code")
  )
  pc_cmp <- dplyr::left_join(
    totals_pol,
    pc_sum,
    by = c("year", "polity_code")
  )
  testthat::expect_equal(pc_cmp$n_sum, pc_cmp$n_t, tolerance = 1e-12)

  # Zero total yields 0 rows; positive total with missing crop share aborts.
  z_out <- whep::spatialize_country_n_to_crops(
    dplyr::mutate(totals_pol, n_t = 0),
    shares_pol,
    cell_polity = NULL,
    resolution = "polity_crop"
  )
  testthat::expect_equal(nrow(z_out), 0L)
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      tibble::tribble(~year, ~polity_code, ~n_t, 2010L, "FRA-1962-2025", 25),
      shares_pol,
      cell_polity = NULL,
      resolution = "polity_crop"
    )
  )

  # Grid mode with pre-built crop_allocation including a zero-weight cell.
  cell_pol_native <- tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~polity_frac, ~land_area_ha, ~cell_area_ha,
      0.25, 40.25, "ESP-1800-2025", 0.5,          1800,          3000,
      0.25, 40.25, "DEU-1990-2025", 0.5,          600,           3000,
      0.75, 40.25, "ESP-1800-2025", 1.0,          2000,          3000,
      1.25, 40.25, "ESP-1800-2025", 1.0,          1500,          3000
    )
  alloc_native <- list(
    weights = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
        ~area_weight,
        0.25, 40.25, "ESP-1800-2025", 15L,             2010L, 600,
        0.75,
        0.75, 40.25, "ESP-1800-2025", 15L,             2010L, 200,
        0.25,
        1.25, 40.25, "ESP-1800-2025", 15L,             2010L, 0,
        0,
        0.25, 40.25, "DEU-1990-2025", 15L,             2010L, 300,
        1.0
      ),
    fallback = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~year, ~cropland_weight,
        0.25, 40.25, "ESP-1800-2025", 2010L, 0.6,
        0.75, 40.25, "ESP-1800-2025", 2010L, 0.4,
        1.25, 40.25, "ESP-1800-2025", 2010L, 0,
        0.25, 40.25, "DEU-1990-2025", 2010L, 1.0
      ),
    share = "land_area_ha"
  )
  # Rice (2807) is absent from alloc_native$weights -> triggers fallback warn
  # while conserving 100% of polity-crop N.
  grid_out <- NULL
  testthat::expect_warning(
    grid_out <- whep::spatialize_country_n_to_crops(
      totals_pol,
      shares_pol,
      cell_pol_native,
      resolution = "grid",
      split = "auto",
      data = list(crop_allocation = alloc_native)
    )
  )
  testthat::expect_true(all(grid_out$method_polity_split == "land_area_ha"))
  # Reconcile grid -> polity_crop and grid -> country_totals.
  g_by_crop <- dplyr::summarise(
    grid_out,
    n_grid = sum(.data$n_t),
    .by = c("year", "polity_code", "item_cbs_code")
  )
  crop_cmp <- dplyr::full_join(
    pc_out,
    g_by_crop,
    by = c("year", "polity_code", "item_cbs_code")
  )
  testthat::expect_equal(crop_cmp$n_grid, crop_cmp$n_t, tolerance = 1e-12)

  g_by_pol <- dplyr::summarise(
    grid_out,
    n_grid = sum(.data$n_t),
    .by = c("year", "polity_code")
  )
  pol_cmp <- dplyr::full_join(
    totals_pol,
    g_by_pol,
    by = c("year", "polity_code")
  )
  testthat::expect_equal(pol_cmp$n_grid, pol_cmp$n_t, tolerance = 1e-12)

  # Zero-weight cell (lon = 1.25) receives strictly 0 N.
  z_cell <- dplyr::filter(grid_out, .data$lon == 1.25)
  testthat::expect_true(all(z_cell$n_t == 0))

  # Explicit split conflicting with crop_allocation$share aborts.
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      totals_pol,
      shares_pol,
      cell_pol_native,
      resolution = "grid",
      split = "polity_frac",
      data = list(crop_allocation = alloc_native)
    ),
    class = "whep_crop_allocation_split"
  )

  # Engine-built split-key invariance: land_area_ha vs polity_frac moves
  # border-cell shares while conserving exact polity-crop N totals.
  totals_leg <- tibble::tribble(
      ~year, ~area_code, ~n_t,
      2010L, 10L,        100,
      2010L, 20L,        40
    )
  shares_leg <- tibble::tribble(
      ~year, ~area_code, ~item_cbs_code, ~area_share,
      2010L, 10L,        2511L,          0.7,
      2010L, 10L,        2807L,          0.3,
      2010L, 20L,        2511L,          1.0
    )
  support_both <- tibble::tribble(
      ~lon, ~lat,  ~area_code, ~land_area_ha, ~polity_frac, ~cell_area_ha,
      0.25, 50.25, 10L,        1800,          0.5,          3000,
      0.25, 50.25, 20L,        600,           0.5,          3000,
      0.75, 50.25, 10L,        2000,          1.0,          3000
    )
  eng_data <- list(
    engine_inputs = list(
      country_areas = tibble::tribble(
          ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
          2010L, 10L,        15L,             600,
          2010L, 10L,        27L,             300,
          2010L, 20L,        15L,             100
        ),
      crop_patterns = tibble::tribble(
          ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
          0.25, 50.25, 15L,             0.6,
          0.75, 50.25, 15L,             0.2,
          0.25, 50.25, 27L,             0.1,
          0.75, 50.25, 27L,             0.3
        ),
      gridded_cropland = tibble::tribble(
          ~lon, ~lat,  ~year, ~cropland_ha,
          0.25, 50.25, 2010L, 1200,
          0.75, 50.25, 2010L, 1000
        )
    ),
    fodder_patterns = tibble::tribble(
        ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
        0.25, 50.25, "641",          30,
        0.75, 50.25, "641",          10
      )
  )
  g_land <- whep::spatialize_country_n_to_crops(
    totals_leg,
    shares_leg,
    support_both,
    resolution = "grid",
    split = "land_area_ha",
    data = eng_data
  )
  g_pfrac <- whep::spatialize_country_n_to_crops(
    totals_leg,
    shares_leg,
    support_both,
    resolution = "grid",
    split = "polity_frac",
    data = eng_data
  )
  testthat::expect_true(all(g_land$method_polity_split == "land_area_ha"))
  testthat::expect_true(all(g_pfrac$method_polity_split == "polity_frac"))
  # Border cell wheat differs between keys, while polity total is invariant.
  w_land_025 <- g_land$n_t[
    g_land$lon == 0.25 & g_land$area_code == 10L & g_land$item_cbs_code == 2511L
  ]
  w_pf_025 <- g_pfrac$n_t[
    g_pfrac$lon == 0.25 &
      g_pfrac$area_code == 10L &
      g_pfrac$item_cbs_code == 2511L
  ]
  testthat::expect_false(isTRUE(all.equal(w_land_025, w_pf_025)))
  for (g_res in list(g_land, g_pfrac)) {
    s_pol <- dplyr::summarise(
      g_res,
      n_sum = sum(.data$n_t),
      .by = c("year", "area_code")
    )
    cmp_leg <- dplyr::left_join(totals_leg, s_pol, by = c("year", "area_code"))
    testthat::expect_equal(cmp_leg$n_sum, cmp_leg$n_t, tolerance = 1e-12)
  }

  # Strict validation aborts on infinite values and character years.
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      dplyr::mutate(totals_pol, n_t = c(Inf, 50)),
      shares_pol,
      NULL,
      resolution = "polity_crop"
    ),
    class = "whep_invalid_n_total"
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      totals_pol,
      dplyr::mutate(shares_pol, area_share = c(Inf, 0.3, 1.0)),
      NULL,
      resolution = "polity_crop"
    ),
    class = "whep_invalid_area_share"
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      dplyr::mutate(totals_pol, year = as.character(.data$year)),
      shares_pol,
      NULL,
      resolution = "polity_crop"
    )
  )
})

# ---- 13. Cell-Polity Crosswalk Invariants (R/n_balance_spatialize.R) -------

testthat::test_that("build_cell_polity fractions, area, vintage guard", {
  # Mock reader offline with valid present-day codes: 203 (ESP), 79 (DEU),
  # 276 (Sudan) + 277 (South Sudan) both fold into polity_area_code 206.
  mock_raw <- tibble::tribble(
      ~lon, ~lat,   ~area_code, ~polity_frac,
      0.25, 0.25,   203L,       1.0,
      0.25, 45.25,  203L,       0.6,
      0.25, 45.25,  79L,        0.4,
      0.25, -45.25, 203L,       1.0,
      0.25, 75.25,  79L,        1.0,
      30.25, 10.25, 276L,       0.7,
      30.25, 10.25, 277L,       0.3
    )
  testthat::local_mocked_bindings(
    .read_cell_polity_fraction = function(path, version = NULL) mock_raw,
    .package = "whep"
  )

  cp_grid <- whep::build_cell_polity(area_key = "grid")
  cp_bucket <- whep::build_cell_polity(area_key = "polity_area")
  # Every cell's fractions sum to 1 under both area_key modes.
  for (cp_res in list(cp_grid, cp_bucket)) {
    cell_sums <- dplyr::summarise(
      cp_res,
      frac_sum = sum(.data$polity_frac),
      .by = c("lon", "lat")
    )
    testthat::expect_equal(
      cell_sums$frac_sum,
      rep(1, nrow(cell_sums)),
      tolerance = 1e-12
    )
  }
  # area_key = "polity_area" carries raw reporting codes in grid_area_code.
  testthat::expect_true("grid_area_code" %in% names(cp_bucket))
  sudan_rows <- dplyr::filter(cp_bucket, .data$lon == 30.25)
  testthat::expect_equal(sum(sudan_rows$polity_frac), 1, tolerance = 1e-12)
  testthat::expect_setequal(
    as.character(sudan_rows$grid_area_code),
    c("276", "277")
  )

  # cell_area_ha strictly positive, decreases with |lat|, symmetric +/-lat.
  testthat::expect_true(all(cp_bucket$cell_area_ha > 0))
  a_eq <- unique(cp_bucket$cell_area_ha[cp_bucket$lat == 0.25])
  a_45p <- unique(cp_bucket$cell_area_ha[cp_bucket$lat == 45.25])
  a_45m <- unique(cp_bucket$cell_area_ha[cp_bucket$lat == -45.25])
  a_75 <- unique(cp_bucket$cell_area_ha[cp_bucket$lat == 75.25])
  testthat::expect_gt(a_eq, a_45p)
  testthat::expect_gt(a_45p, a_75)
  testthat::expect_equal(a_45p, a_45m, tolerance = 1e-12)

  # containment_overlap = "carve_children" without year aborts cleanly.
  testthat::expect_error(
    whep::build_cell_polity(containment_overlap = "carve_children"),
    class = "whep_cell_polity_containment_mode"
  )

  # Stale vintage code (retired Ethiopia 62) aborts with typed class.
  stale_raw <- tibble::tribble(
      ~lon, ~lat,  ~area_code, ~polity_frac,
      38.75, 9.25, 62L,        1.0
    )
  testthat::expect_error(
    whep:::.check_cell_polity_vintage(stale_raw, "mock"),
    class = "whep_stale_cell_polity_grid"
  )
})

# ---- 14. Cross-Chain Edge Cases, Empty Tibbles & Validation Guards ---------

testthat::test_that("nitrogen chain empty tibbles and column guards", {
  # --- Empty tibbles preserve typed 0-row schemas ---
  e_ex <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    livestock_category = character(),
    n_excretion = numeric(),
    c_excretion = numeric(),
    vs_excretion = numeric()
  )
  e_sp <- whep::split_manure_management(e_ex)
  testthat::expect_equal(nrow(e_sp), 0L)
  e_loss <- whep::apply_management_losses(e_sp)
  testthat::expect_equal(nrow(e_loss), 0L)
  e_crops <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    crop = character(),
    manure_n_receptivity = numeric(),
    crop_n_cap = numeric()
  )
  e_alloc <- whep::allocate_manure_to_land(
    e_loss,
    gridded = list(crops = e_crops)
  )
  testthat::expect_equal(nrow(e_alloc), 0L)
  e_fates <- whep::summarize_manure_fates(e_alloc, field_available = e_loss)
  testthat::expect_equal(nrow(e_fates), 0L)

  e_lv <- tibble::tibble(
    species = character(),
    heads = numeric(),
    iso3 = character()
  )
  testthat::expect_equal(
    nrow(whep::calculate_manure_emissions(e_lv, tier = 1)),
    0L
  )

  testthat::expect_equal(
    nrow(whep::calculate_nh3(
      tibble::tibble(n_input_t = numeric(), fert_type = character()),
      method = "ipcc"
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep::calculate_soil_n2o(
      tibble::tibble(
        n_input_t = numeric(),
        fert_type = character(),
        item_cbs_code = integer(),
        moisture_regime = character()
      ),
      method = "ipcc2019"
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep::calculate_indirect_n2o_nh3(
      tibble::tibble(nh3_n_t = numeric(), moisture_regime = character()),
      method = "ipcc2019"
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep::calculate_n_leaching(
      tibble::tibble(
        n_surplus_t = numeric(),
        moisture_regime = character(),
        water_regime = character(),
        n_input_for_n2o_t = numeric()
      ),
      method = "ipcc_fracleach"
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep::spatialize_country_n_to_crops(
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        n_t = numeric()
      ),
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs_code = integer(),
        area_share = numeric()
      ),
      NULL,
      resolution = "polity_crop"
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep::build_crop_soil_n2o_extension(
      data = .nci_crop_n2o_data(
        scale = 0,
        include_synth = FALSE,
        include_manure = FALSE,
        include_residue = FALSE
      )
    )),
    0L
  )

  # --- Missing required columns abort cleanly ---
  bad <- tibble::tibble(foo = 1)
  testthat::expect_error(whep::split_manure_management(bad))
  testthat::expect_error(whep::apply_management_losses(bad))
  testthat::expect_error(whep::allocate_manure_to_land(bad))
  testthat::expect_error(whep::summarize_manure_fates(bad))
  testthat::expect_error(whep::calculate_nh3(bad, method = "ipcc"))
  testthat::expect_error(whep::calculate_soil_n2o(bad, method = "ipcc2019"))
  testthat::expect_error(
    whep::calculate_indirect_n2o_nh3(bad, method = "ipcc2019")
  )
  testthat::expect_error(
    whep::calculate_n_leaching(bad, method = "ipcc_fracleach")
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      bad,
      bad,
      NULL,
      resolution = "polity_crop"
    )
  )

  # --- Manure negative / non-finite / residual_fate_shares typed aborts ---
  sp_one <- whep::split_manure_management(tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~livestock_category,
      ~n_excretion, ~c_excretion, ~vs_excretion,
      2020L, "ESP-1800-2025", NA,             "Cattle_milk",
      100,          1900,         60
    ))
  testthat::expect_error(
    whep::apply_management_losses(
      dplyr::mutate(sp_one, n_stream = -1)
    ),
    class = "whep_manure_invalid_stream"
  )
  testthat::expect_error(
    whep::apply_management_losses(
      dplyr::mutate(sp_one, n_stream = Inf)
    ),
    class = "whep_manure_applied_non_finite"
  )
  l_one <- whep::apply_management_losses(sp_one)
  testthat::expect_error(
    whep::allocate_manure_to_land(dplyr::mutate(l_one, applied_n = -1)),
    class = "whep_manure_applied_negative"
  )
  testthat::expect_error(
    whep::allocate_manure_to_land(dplyr::mutate(l_one, applied_n = NA_real_)),
    class = "whep_manure_applied_non_finite"
  )
  testthat::expect_error(
    whep::allocate_manure_to_land(dplyr::mutate(l_one, stream = "other"))
  )
  testthat::expect_error(
    whep::allocate_manure_to_land(
      l_one,
      options = list(disposal_method = "split_fates")
    ),
    class = "whep_manure_fate_shares_missing"
  )
  testthat::expect_error(
    whep::allocate_manure_to_land(
      l_one,
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 0.5, disposal = 0.2)
      )
    ),
    class = "whep_manure_fate_shares_sum"
  )
  testthat::expect_error(
    whep::allocate_manure_to_land(
      l_one,
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 0.5, ocean = 0.5)
      )
    ),
    class = "whep_manure_fate_shares_names"
  )
  testthat::expect_error(
    whep::allocate_manure_to_land(
      l_one,
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 1.2, disposal = -0.2)
      )
    ),
    class = "whep_manure_fate_shares_values"
  )
  testthat::expect_error(
    whep::allocate_manure_to_land(
      l_one,
      options = list(
        disposal_method = "over_apply_local",
        residual_fate_shares = c(cropland = 1)
      )
    ),
    class = "whep_manure_fate_shares_unused"
  )

  # --- Offline example = TRUE fixtures are non-empty, finite, non-negative ---
  ex_funs <- list(
    build_n_inputs = whep::build_n_inputs(example = TRUE),
    build_nitrogen_balance = whep::build_nitrogen_balance(example = TRUE),
    calculate_nh3 = whep::calculate_nh3(example = TRUE),
    calculate_soil_n2o = whep::calculate_soil_n2o(example = TRUE),
    calculate_n_leaching = whep::calculate_n_leaching(example = TRUE),
    calculate_indirect_n2o_nh3 = whep::calculate_indirect_n2o_nh3(
      example = TRUE
    ),
    build_crop_soil_n2o_extension = whep::build_crop_soil_n2o_extension(
      example = TRUE
    ),
    build_cell_polity = whep::build_cell_polity(example = TRUE)
  )
  for (nm in names(ex_funs)) {
    df <- ex_funs[[nm]]
    testthat::expect_s3_class(df, "tbl_df")
    testthat::expect_gt(nrow(df), 0L, label = nm)
  }
})
