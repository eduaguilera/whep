# Offline mass-conservation, linearity, provenance, and edge-case invariant
# tests for WHEP's livestock emissions and manure nutrient-flow pipeline.

# Local offline fixtures -------------------------------------------------------

.inv_t1_multi_herd <- function() {
  tibble::tribble(
    ~id, ~polity_code,    ~species,             ~heads,
    1L,  "DEU-1990-2025", "Dairy Cattle",       100,
    2L,  "USA-1959-2025", "Beef Cattle",        250,
    3L,  "IND-1949-2025", "Buffalo",            180,
    4L,  "AUS-1901-2025", "Sheep",              600,
    5L,  "KEN-1963-2025", "Goats",              400,
    6L,  "BRA-1909-2025", "Swine - Market",     500,
    7L,  "DEU-1990-2025", "Swine - Breeding",   120,
    8L,  "USA-1959-2025", "Chickens, layers",   2000,
    9L,  "BRA-1909-2025", "Chickens, broilers", 3000,
    10L, "FRA-1919-2025", "Horses",             80,
    11L, "KEN-1963-2025", "Camels",             40,
    12L, "IND-1949-2025", "Mules and Asses",    60
  )
}

.inv_t2_ruminant_herd <- function() {
  tibble::tribble(
    ~id, ~polity_code,    ~species,       ~cohort,        ~weight,
    ~milk_yield_kg_day, ~fat_percent, ~diet_quality, ~climate_zone,
    ~temperature_c, ~heads,
    1L,  "DEU-1990-2025", "Dairy Cattle", "Adult Female", 600,
    22,                 4.0,          "High",        "Cool",
    9,              100,
    2L,  "BRA-1909-2025", "Beef Cattle",  "Adult Male",   500,
    0,                  NA_real_,     "Medium",      "Warm",
    24,             200,
    3L,  "IND-1949-2025", "Buffalo",      "Adult Female", 450,
    5,                  6.5,          "Low",         "Warm",
    25,             150,
    4L,  "ESP-1800-2025", "Sheep",        "Adult Female", 55,
    0.5,                7.0,          "Medium",      "Temperate",
    15,             400,
    5L,  "KEN-1963-2025", "Goats",        "Adult Female", 40,
    0.4,                3.8,          "Low",         "Warm",
    22,             300
  )
}

.inv_t2_mixed_herd <- function() {
  dplyr::bind_rows(
    .inv_t2_ruminant_herd(),
    tibble::tribble(
      ~id, ~polity_code,    ~species,           ~cohort,       ~weight,
      ~milk_yield_kg_day, ~fat_percent, ~diet_quality, ~climate_zone,
      ~temperature_c, ~heads,
      6L,  "USA-1959-2025", "Pigs",             NA_character_, NA_real_,
      NA_real_,           NA_real_,     "High",        "Temperate",
      14,             500,
      7L,  "DEU-1990-2025", "Chickens, layers", NA_character_, NA_real_,
      NA_real_,           NA_real_,     "High",        "Cool",
      10,             2500,
      8L,  "FRA-1919-2025", "Horses",           NA_character_, NA_real_,
      NA_real_,           NA_real_,     "Medium",      "Temperate",
      13,             60
    )
  )
}

.inv_intake_multi <- function() {
  tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",
    2513L,          "high_quality", 120,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",
    NA_integer_,    "grass",        480,
    2020L, "USA-1959-2025", NA_character_,  "Cattle_meat",
    2514L,          "high_quality", 80,
    2020L, "USA-1959-2025", NA_character_,  "Cattle_meat",
    NA_integer_,    "residues",     200,
    2020L, "ESP-1800-2025", NA_character_,  "Sheep",
    NA_integer_,    "grass",        150,
    2020L, "KEN-1963-2025", NA_character_,  "Goats",
    NA_integer_,    "grass",        100,
    2020L, "USA-1959-2025", NA_character_,  "Pigs",
    2514L,          "high_quality", 90,
    2020L, "ESP-1800-2025", NA_character_,  "Poultry",
    2514L,          "high_quality", 60,
    2020L, "ESP-1800-2025", NA_character_,  "Poultry",
    NA_integer_,    "scavenging",   20,
    2020L, "ESP-1800-2025", NA_character_,  "Horses",
    NA_integer_,    "grass",        50
  )
}

.inv_gridded_land <- function(cap_scale = 1) {
  list(
    crops = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~crop, ~manure_n_receptivity,
      ~crop_n_cap,
      2020L, "ESP-1800-2025", NA_character_,  "44",  6,
      50 * cap_scale,
      2020L, "ESP-1800-2025", NA_character_,  "15",  4,
      40 * cap_scale,
      2020L, "USA-1959-2025", NA_character_,  "56",  7,
      60 * cap_scale,
      2020L, "USA-1959-2025", NA_character_,  "15",  3,
      40 * cap_scale,
      2020L, "KEN-1963-2025", NA_character_,  "56",  5,
      20 * cap_scale
    ),
    grass = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~grass_n_cap,
      2020L, "ESP-1800-2025", NA_character_,  30 * cap_scale,
      2020L, "USA-1959-2025", NA_character_,  40 * cap_scale,
      2020L, "KEN-1963-2025", NA_character_,  15 * cap_scale
    )
  )
}

.inv_primary_prod <- function(head_scale = 1) {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2020L, "DEU-1990-2025", 960L,           "heads",  1000 * head_scale,
    2020L, "DEU-1990-2025", 960L,           "t_head", 7.3,
    2020L, "DEU-1990-2025", 961L,           "heads",  2000 * head_scale,
    2020L, "DEU-1990-2025", 976L,           "heads",  1500 * head_scale,
    2020L, "USA-1959-2025", 1049L,          "heads",  3000 * head_scale,
    2020L, "BRA-1909-2025", 1052L,          "heads",  5000 * head_scale
  )
}

.inv_assert_zero_finite <- function(x) {
  testthat::expect_true(all(is.finite(x)))
  testthat::expect_false(any(is.nan(x)))
  testthat::expect_true(all(x == 0))
}

# 1. Zero-head boundary and non-negativity ------------------------------------

testthat::test_that("zero heads give exact zero emissions across tiers", {
  testthat::skip_if_not_installed("pointblank")

  t1_pos <- whep::calculate_livestock_emissions(.inv_t1_multi_herd(), tier = 1)
  t1_zero <- .inv_t1_multi_herd() |>
    dplyr::mutate(heads = 0) |>
    whep::calculate_livestock_emissions(tier = 1)

  t1_ext <- c(
    "enteric_ch4_tier1",
    "manure_ch4_tier1",
    "manure_n2o_direct",
    "manure_n2o_indirect",
    "manure_n2o_direct_pasture",
    "manure_n2o_indirect_pasture",
    "manure_n2o_total"
  )
  for (col in t1_ext) {
    .inv_assert_zero_finite(t1_zero[[col]])
  }
  .inv_assert_zero_finite(t1_zero$heads * t1_zero$n_excretion)
  testthat::expect_identical(t1_zero$enteric_ef_kgch4, t1_pos$enteric_ef_kgch4)
  testthat::expect_identical(t1_zero$manure_ef_kgch4, t1_pos$manure_ef_kgch4)
  testthat::expect_identical(t1_zero$n_excretion, t1_pos$n_excretion)

  # Positive Tier 1 herds are strictly non-negative and uncertainty-ordered.
  t1_unc <- whep::calculate_uncertainty_bounds(t1_pos)
  t1_unc |>
    pointblank::expect_col_vals_not_null(dplyr::all_of(t1_ext)) |>
    pointblank::expect_col_vals_gte(dplyr::all_of(t1_ext), 0)
  for (col in c("enteric_ch4_tier1", "manure_ch4_tier1", "manure_n2o_total")) {
    testthat::expect_true(all(
      t1_unc[[paste0(col, "_lower")]] <= t1_unc[[col]] + 1e-12 &
        t1_unc[[col]] <= t1_unc[[paste0(col, "_upper")]] + 1e-12
    ))
  }

  # Zero-head Tier 1 propagates exact zeros into kt and uncertainty helpers.
  t1_kt0 <- whep::livestock_emissions_to_kt(t1_zero, tier = 1)
  t1_unc0 <- whep::calculate_uncertainty_bounds(t1_zero)
  for (col in c("enteric_ch4_kt", "manure_ch4_kt", "manure_n2o_kt")) {
    .inv_assert_zero_finite(t1_kt0[[col]])
  }
  for (col in c(
    "enteric_ch4_tier1_lower",
    "enteric_ch4_tier1_upper",
    "manure_ch4_tier1_lower",
    "manure_ch4_tier1_upper",
    "manure_n2o_total_lower",
    "manure_n2o_total_upper"
  )) {
    .inv_assert_zero_finite(t1_unc0[[col]])
  }

  # Tier 2 covered and mixed herds at heads = 0: zero totals, invariant rates.
  t2_pos <- suppressMessages(
    whep::calculate_livestock_emissions(.inv_t2_mixed_herd(), tier = 2)
  )
  t2_zero <- suppressMessages(
    .inv_t2_mixed_herd() |>
      dplyr::mutate(heads = 0) |>
      whep::calculate_livestock_emissions(tier = 2)
  )
  t2_ext <- c(
    "enteric_ch4_tier2",
    "manure_ch4_tier2",
    "manure_n2o_direct",
    "manure_n2o_indirect",
    "manure_n2o_direct_pasture",
    "manure_n2o_indirect_pasture",
    "manure_n2o_total"
  )
  for (col in t2_ext) {
    .inv_assert_zero_finite(t2_zero[[col]])
  }
  .inv_assert_zero_finite(t2_zero$heads * t2_zero$n_excretion)
  testthat::expect_equal(t2_zero$gross_energy, t2_pos$gross_energy)
  testthat::expect_equal(t2_zero$volatile_solids, t2_pos$volatile_solids)
  testthat::expect_equal(
    t2_zero$enteric_ch4_per_head,
    t2_pos$enteric_ch4_per_head
  )
  testthat::expect_equal(
    t2_zero$manure_ch4_per_head,
    t2_pos$manure_ch4_per_head
  )
  testthat::expect_equal(t2_zero$n_excretion, t2_pos$n_excretion)

  t2_kt0 <- whep::livestock_emissions_to_kt(t2_zero, tier = 2)
  t2_unc0 <- whep::calculate_uncertainty_bounds(t2_zero)
  for (col in c("enteric_ch4_kt", "manure_ch4_kt", "manure_n2o_kt")) {
    .inv_assert_zero_finite(t2_kt0[[col]])
  }
  for (col in c(
    "enteric_ch4_tier2_lower",
    "enteric_ch4_tier2_upper",
    "manure_ch4_tier2_lower",
    "manure_ch4_tier2_upper",
    "manure_n2o_total_lower",
    "manure_n2o_total_upper"
  )) {
    .inv_assert_zero_finite(t2_unc0[[col]])
  }

  # Cohort-expanded Tier 2 herd at heads = 0 yields zero cohort emissions.
  coh_zero <- tibble::tribble(
    ~polity_code,    ~species,            ~milk_yield_kg_day,
    ~diet_quality, ~heads,
    "DEU-1990-2025", "Cattle, dairy",     20,
    "High",        0,
    "BRA-1909-2025", "Cattle, non-dairy", 0,
    "Medium",      0,
    "ESP-1800-2025", "Sheep",             0.4,
    "Medium",      0
  ) |>
    whep::calculate_cohorts_systems() |>
    whep::calculate_livestock_emissions(tier = 2)

  .inv_assert_zero_finite(coh_zero$cohort_heads)
  for (col in t2_ext) {
    .inv_assert_zero_finite(coh_zero[[col]])
  }
  .inv_assert_zero_finite(coh_zero$cohort_heads * coh_zero$n_excretion)

  # GHG extension and gridded emissions with zero heads return 0 rows cleanly.
  ghg0_t1 <- whep::build_livestock_ghg_extension(
    tier = 1,
    data = list(primary_prod = .inv_primary_prod(head_scale = 0))
  )
  ghg0_t2 <- suppressMessages(whep::build_livestock_ghg_extension(
    tier = 2,
    method_diet = "uniform_medium",
    data = list(primary_prod = .inv_primary_prod(head_scale = 0))
  ))
  testthat::expect_identical(nrow(ghg0_t1), 0L)
  testthat::expect_identical(nrow(ghg0_t2), 0L)

  grid0 <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    year = 2020L,
    polity_code = "DEU-1990-2025",
    species = "Sheep",
    heads = 0
  )
  clim <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    year = 2020L,
    mean_annual_temp_c = 10,
    climate_zone = "Cool",
    method_climate_zone = "cru_ts_annual"
  )
  grid_out0 <- whep::build_gridded_livestock_emissions(
    grid0,
    method_diet = "uniform_medium",
    tier = 2,
    data = list(cell_climate = clim)
  )
  testthat::expect_identical(nrow(grid_out0), 0L)
})

testthat::test_that("zero intake gives exact zero excretion and losses", {
  testthat::skip_if_not_installed("pointblank")

  in_pos <- .inv_intake_multi()
  in_zero <- dplyr::mutate(in_pos, intake_dm_t = 0)

  ex0 <- whep::estimate_n_excretion(in_zero)
  for (col in c("n_intake", "n_excretion", "c_excretion", "vs_excretion")) {
    .inv_assert_zero_finite(ex0[[col]])
  }

  for (src in c("regional_default", "region_specific")) {
    sp0 <- whep::split_manure_management(ex0, options = list(mms_source = src))
    for (col in c("n_stream", "c_stream", "vs_stream")) {
      .inv_assert_zero_finite(sp0[[col]])
    }
    lo0 <- whep::apply_management_losses(sp0)
    loss_cols <- c(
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
    )
    for (col in loss_cols) {
      .inv_assert_zero_finite(lo0[[col]])
    }
  }

  nf0 <- whep::build_livestock_nutrient_flows(
    in_zero,
    resolution = "national",
    gridded = .inv_gridded_land()
  )
  .inv_assert_zero_finite(nf0$excretion$n_excretion)
  .inv_assert_zero_finite(nf0$losses$n_volatilized)
  .inv_assert_zero_finite(nf0$losses$n2o_direct_n)
  testthat::expect_identical(nrow(nf0$applied), 0L)

  # Positive intake obeys strict non-negativity and retention bounds.
  ex_pos <- whep::estimate_n_excretion(in_pos)
  ex_pos |>
    pointblank::expect_col_vals_not_null(
      c("n_intake", "n_excretion", "c_excretion", "vs_excretion")
    ) |>
    pointblank::expect_col_vals_gt(
      c("n_intake", "n_excretion", "c_excretion", "vs_excretion"),
      0
    )
  testthat::expect_true(all(ex_pos$n_excretion < ex_pos$n_intake))
  testthat::expect_true(all(ex_pos$c_excretion < ex_pos$vs_excretion))
})

# 2. Exact linearity and superposition in head count and intake ----------------

testthat::test_that("2x heads exactly doubles emissions, excretion, and CO2e", {
  # Tier 1 full pipeline: 2x heads -> exact 2x emissions and herd N excretion.
  t1_1x <- whep::calculate_livestock_emissions(.inv_t1_multi_herd(), tier = 1)
  t1_2x <- .inv_t1_multi_herd() |>
    dplyr::mutate(heads = .data$heads * 2) |>
    whep::calculate_livestock_emissions(tier = 1)

  t1_ext <- c(
    "enteric_ch4_tier1",
    "manure_ch4_tier1",
    "manure_n2o_direct",
    "manure_n2o_indirect",
    "manure_n2o_direct_pasture",
    "manure_n2o_indirect_pasture",
    "manure_n2o_total"
  )
  for (col in t1_ext) {
    testthat::expect_equal(t1_2x[[col]], 2 * t1_1x[[col]], tolerance = 1e-12)
  }
  testthat::expect_equal(
    t1_2x$heads * t1_2x$n_excretion,
    2 * (t1_1x$heads * t1_1x$n_excretion),
    tolerance = 1e-12
  )
  testthat::expect_identical(t1_2x$enteric_ef_kgch4, t1_1x$enteric_ef_kgch4)
  testthat::expect_identical(t1_2x$manure_ef_kgch4, t1_1x$manure_ef_kgch4)
  testthat::expect_identical(t1_2x$n_excretion, t1_1x$n_excretion)

  # Tier 2 mixed covered + uncovered pipeline: 2x heads -> exact 2x totals.
  t2_1x <- suppressMessages(
    whep::calculate_livestock_emissions(.inv_t2_mixed_herd(), tier = 2)
  )
  t2_2x <- suppressMessages(
    .inv_t2_mixed_herd() |>
      dplyr::mutate(heads = .data$heads * 2) |>
      whep::calculate_livestock_emissions(tier = 2)
  )
  t2_ext <- c(
    "enteric_ch4_tier2",
    "manure_ch4_tier2",
    "manure_n2o_direct",
    "manure_n2o_indirect",
    "manure_n2o_direct_pasture",
    "manure_n2o_indirect_pasture",
    "manure_n2o_total"
  )
  for (col in t2_ext) {
    testthat::expect_equal(t2_2x[[col]], 2 * t2_1x[[col]], tolerance = 1e-12)
  }
  testthat::expect_equal(
    t2_2x$heads * t2_2x$n_excretion,
    2 * (t2_1x$heads * t2_1x$n_excretion),
    tolerance = 1e-12
  )
  testthat::expect_equal(t2_2x$gross_energy, t2_1x$gross_energy)
  testthat::expect_equal(t2_2x$volatile_solids, t2_1x$volatile_solids)
  testthat::expect_equal(
    t2_2x$enteric_ch4_per_head,
    t2_1x$enteric_ch4_per_head
  )
  testthat::expect_equal(t2_2x$manure_ch4_per_head, t2_1x$manure_ch4_per_head)
  testthat::expect_equal(t2_2x$n_excretion, t2_1x$n_excretion)

  # Downstream kt conversion and uncertainty intervals scale identically by 2x.
  kt_1x <- whep::livestock_emissions_to_kt(t2_1x, tier = 2)
  kt_2x <- whep::livestock_emissions_to_kt(t2_2x, tier = 2)
  for (col in c("enteric_ch4_kt", "manure_ch4_kt", "manure_n2o_kt")) {
    testthat::expect_equal(kt_2x[[col]], 2 * kt_1x[[col]], tolerance = 1e-12)
  }

  unc_1x <- whep::calculate_uncertainty_bounds(t2_1x)
  unc_2x <- whep::calculate_uncertainty_bounds(t2_2x)
  for (col in c(
    "enteric_ch4_tier2_lower",
    "enteric_ch4_tier2_upper",
    "manure_ch4_tier2_lower",
    "manure_ch4_tier2_upper",
    "manure_n2o_total_lower",
    "manure_n2o_total_upper"
  )) {
    testthat::expect_equal(unc_2x[[col]], 2 * unc_1x[[col]], tolerance = 1e-12)
  }

  # Cohort-expanded herds conserve heads and double emissions in both modes.
  raw_herd <- tibble::tribble(
    ~polity_code,    ~species,            ~milk_yield_kg_day,
    ~diet_quality, ~heads,
    "DEU-1990-2025", "Cattle, dairy",     20,
    "High",        100,
    "BRA-1909-2025", "Cattle, non-dairy", 0,
    "Medium",      250,
    "ESP-1800-2025", "Sheep",             0.4,
    "Medium",      400
  )
  for (mc in c("milk_animals", "uniform")) {
    exp_1x <- whep::calculate_cohorts_systems(raw_herd, method_cohorts = mc)
    exp_2x <- raw_herd |>
      dplyr::mutate(heads = .data$heads * 2) |>
      whep::calculate_cohorts_systems(method_cohorts = mc)

    # Head conservation across cohorts for every input species.
    head_sums <- exp_1x |>
      dplyr::summarise(
        coh_sum = sum(.data$cohort_heads),
        .by = c("polity_code", "species")
      ) |>
      dplyr::left_join(raw_herd, by = c("polity_code", "species"))
    testthat::expect_equal(
      head_sums$coh_sum,
      head_sums$heads,
      tolerance = 1e-12
    )

    em_1x <- whep::calculate_livestock_emissions(exp_1x, tier = 2)
    em_2x <- whep::calculate_livestock_emissions(exp_2x, tier = 2)
    for (col in c(
      "enteric_ch4_tier2",
      "manure_ch4_tier2",
      "manure_n2o_total"
    )) {
      testthat::expect_equal(em_2x[[col]], 2 * em_1x[[col]], tolerance = 1e-12)
    }
    testthat::expect_equal(
      sum(em_2x$cohort_heads * em_2x$n_excretion),
      2 * sum(em_1x$cohort_heads * em_1x$n_excretion),
      tolerance = 1e-12
    )
  }

  # GHG extension CO2e doubles identically across all GWP standards and tiers.
  for (gwp in c("ar6", "ar5", "ar4")) {
    g1_1x <- whep::build_livestock_ghg_extension(
      tier = 1,
      gwp = gwp,
      data = list(primary_prod = .inv_primary_prod(1))
    ) |>
      dplyr::arrange(.data$polity_code, .data$item_cbs_code)
    g1_2x <- whep::build_livestock_ghg_extension(
      tier = 1,
      gwp = gwp,
      data = list(primary_prod = .inv_primary_prod(2))
    ) |>
      dplyr::arrange(.data$polity_code, .data$item_cbs_code)
    testthat::expect_equal(
      g1_2x$impact_u,
      2 * g1_1x$impact_u,
      tolerance = 1e-11
    )
  }

  g2_1x <- suppressMessages(whep::build_livestock_ghg_extension(
    tier = 2,
    gwp = "ar6",
    method_diet = "uniform_medium",
    data = list(primary_prod = .inv_primary_prod(1))
  )) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  g2_2x <- suppressMessages(whep::build_livestock_ghg_extension(
    tier = 2,
    gwp = "ar6",
    method_diet = "uniform_medium",
    data = list(primary_prod = .inv_primary_prod(2))
  )) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  testthat::expect_equal(g2_2x$impact_u, 2 * g2_1x$impact_u, tolerance = 1e-11)

  # Additive superposition: f(H_a + H_b) == f(H_a) + f(H_b).
  ha <- .inv_t2_ruminant_herd() |> dplyr::mutate(heads = .data$heads * 0.3)
  hb <- .inv_t2_ruminant_herd() |> dplyr::mutate(heads = .data$heads * 0.7)
  h_sum <- whep::calculate_livestock_emissions(
    .inv_t2_ruminant_herd(),
    tier = 2
  )
  h_a <- whep::calculate_livestock_emissions(ha, tier = 2)
  h_b <- whep::calculate_livestock_emissions(hb, tier = 2)
  for (col in t2_ext) {
    testthat::expect_equal(
      h_a[[col]] + h_b[[col]],
      h_sum[[col]],
      tolerance = 1e-12
    )
  }
})

testthat::test_that("2x intake doubles excretion and manure flows", {
  in_1x <- .inv_intake_multi()
  in_2x <- dplyr::mutate(in_1x, intake_dm_t = .data$intake_dm_t * 2)
  grid_hi <- .inv_gridded_land(cap_scale = 100)

  nf_1x <- whep::build_livestock_nutrient_flows(
    in_1x,
    resolution = "national",
    gridded = grid_hi
  )
  nf_2x <- whep::build_livestock_nutrient_flows(
    in_2x,
    resolution = "national",
    gridded = grid_hi
  )

  for (col in c("n_intake", "n_excretion", "c_excretion", "vs_excretion")) {
    testthat::expect_equal(
      nf_2x$excretion[[col]],
      2 * nf_1x$excretion[[col]],
      tolerance = 1e-12
    )
  }
  for (col in c(
    "n_volatilized",
    "n_leached",
    "n2o_direct_n",
    "n2_n",
    "n2o_indirect_n",
    "c_lost",
    "vs_destroyed"
  )) {
    testthat::expect_equal(
      nf_2x$losses[[col]],
      2 * nf_1x$losses[[col]],
      tolerance = 1e-12
    )
  }
  for (col in c("applied_n", "applied_c", "applied_vs")) {
    testthat::expect_equal(
      nf_2x$applied[[col]],
      2 * nf_1x$applied[[col]],
      tolerance = 1e-12
    )
  }

  # Joint 2x scaling of intake and product_n under intake_minus_product_n.
  prod_1x <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~product_n,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       2.5,
    2020L, "USA-1959-2025", NA_character_,  "Pigs",              0.4
  )
  ex_p1 <- whep::estimate_n_excretion(
    in_1x,
    options = list(method = "intake_minus_product_n", product_n = prod_1x)
  )
  ex_p2 <- whep::estimate_n_excretion(
    in_2x,
    options = list(
      method = "intake_minus_product_n",
      product_n = dplyr::mutate(prod_1x, product_n = .data$product_n * 2)
    )
  )
  for (col in c("n_intake", "n_excretion", "c_excretion", "vs_excretion")) {
    testthat::expect_equal(ex_p2[[col]], 2 * ex_p1[[col]], tolerance = 1e-12)
  }
})

# 3. Method and tier provenance recording & strict validation ------------------

testthat::test_that("tier auto-selection and method provenance are recorded", {
  testthat::skip_if_not_installed("pointblank")

  # Auto-tier resolves Tier 2 when cohort is paired with polity_code or
  # reporting_polity_code (even without weight or iso3).
  base_pol <- tibble::tibble(
    species = "Dairy Cattle",
    cohort = "Adult Female",
    polity_code = "DEU-1990-2025",
    diet_quality = "High",
    milk_yield_kg_day = 20,
    heads = 100
  )
  auto_pol <- whep::calculate_livestock_emissions(base_pol)
  auto_rep <- base_pol |>
    dplyr::rename(reporting_polity_code = "polity_code") |>
    whep::calculate_livestock_emissions()
  testthat::expect_true("enteric_ch4_tier2" %in% names(auto_pol))
  testthat::expect_true("enteric_ch4_tier2" %in% names(auto_rep))
  testthat::expect_equal(
    auto_pol$enteric_ch4_tier2,
    auto_rep$enteric_ch4_tier2,
    tolerance = 1e-12
  )

  # Without cohort, auto-tier selects Tier 1 even when weight and diet exist.
  no_cohort <- dplyr::mutate(
    dplyr::select(base_pol, -"cohort"),
    weight = 600
  )
  auto_t1 <- whep::calculate_livestock_emissions(no_cohort)
  testthat::expect_true("enteric_ch4_tier1" %in% names(auto_t1))
  testthat::expect_true(startsWith(auto_t1$method_enteric, "IPCC_2019_Tier1"))
  testthat::expect_true(startsWith(
    auto_t1$method_manure_ch4,
    "IPCC_2019_Tier1"
  ))
  testthat::expect_true(startsWith(
    auto_t1$method_manure_n2o,
    "IPCC_2019_Tier1"
  ))

  # Explicit tier = 1 overrides Tier-2-capable schema and stamps Tier 1.
  forced_t1 <- whep::calculate_livestock_emissions(
    .inv_t2_ruminant_herd(),
    tier = 1
  )
  forced_t1 |>
    pointblank::expect_col_exists(c(
      "method_enteric",
      "method_manure_ch4",
      "method_manure_n2o",
      "method_mms"
    )) |>
    pointblank::expect_col_vals_not_null(c(
      "method_enteric",
      "method_manure_ch4",
      "method_manure_n2o",
      "method_mms"
    ))
  testthat::expect_true(all(
    startsWith(forced_t1$method_enteric, "IPCC_2019_Tier1")
  ))
  testthat::expect_true(all(
    startsWith(forced_t1$method_manure_ch4, "IPCC_2019_Tier1")
  ))
  testthat::expect_true(all(
    startsWith(forced_t1$method_manure_n2o, "IPCC_2019_Tier1")
  ))

  # Mixed Tier 2 stamps Tier 2 on ruminants and Tier 1 on uncovered species.
  mix_t2 <- suppressMessages(whep::calculate_livestock_emissions(
    .inv_t2_mixed_herd(),
    tier = 2,
    options = list(mms_region = "resolve", pasture_n2o = "exclude")
  ))
  mix_t2 |>
    pointblank::expect_col_exists(c(
      "method_energy",
      "method_lactation",
      "method_pregnancy",
      "method_enteric",
      "method_manure_ch4",
      "method_manure_n2o",
      "method_mms"
    )) |>
    pointblank::expect_col_vals_not_null(c(
      "method_enteric",
      "method_manure_ch4",
      "method_manure_n2o",
      "method_mms"
    ))
  testthat::expect_true(all(
    startsWith(mix_t2$method_enteric[1:5], "IPCC_2019_Tier2")
  ))
  testthat::expect_true(all(
    startsWith(mix_t2$method_enteric[6:8], "IPCC_2019_Tier1")
  ))
  testthat::expect_true(all(
    grepl("pasture_n2o_excluded", mix_t2$method_manure_n2o, fixed = TRUE)
  ))
  testthat::expect_true(all(mix_t2$method_mms == "gleam_2_0/region_specific"))

  # GHG extension records exact method_ghg, method_mms, and method_manure_ch4.
  ghg_t1 <- whep::build_livestock_ghg_extension(
    tier = 1,
    gwp = "ar5",
    data = list(primary_prod = .inv_primary_prod())
  )
  testthat::expect_true(all(ghg_t1$method_ghg == "IPCC_2019_Tier1_AR5"))

  ghg_t2 <- suppressMessages(whep::build_livestock_ghg_extension(
    tier = 2,
    gwp = "ar6",
    method_diet = "uniform_medium",
    data = list(primary_prod = .inv_primary_prod())
  ))
  testthat::expect_true(all(
    ghg_t2$method_ghg == "IPCC_2019_Tier2_AR6_diet_uniform_medium"
  ))

  # Nutrient-flow pipeline stamps every non-default stage option faithfully.
  nf <- whep::build_livestock_nutrient_flows(
    .inv_intake_multi(),
    resolution = "national",
    gridded = .inv_gridded_land(),
    methods = list(
      excretion = list(
        forage_n = "gleam_grass_fresh",
        method_digestibility = "feed_quality"
      ),
      split = list(
        mms_source = "region_specific",
        mms_shares = "placeholder"
      ),
      losses = list(
        indirect_n2o_source = "ipcc_2006",
        ef3_source = "ipcc_2019",
        slurry_crust = "all",
        bedding_c_loss = "none"
      ),
      allocation = list(disposal_method = "retain_unallocated")
    )
  )
  app <- nf$applied
  testthat::expect_true(all(app$resolution == "national"))
  testthat::expect_true(all(app$method_forage_n == "gleam_grass_fresh"))
  testthat::expect_true(all(app$method_digestibility == "feed_quality"))
  testthat::expect_true(all(app$method_mms == "placeholder/region_specific"))
  testthat::expect_true(all(app$method_indirect_n2o == "ipcc_2006"))
  testthat::expect_true(all(
    app$method_direct_n2o == "ipcc_2019; slurry_crust_all"
  ))
  testthat::expect_true(all(app$method_bedding_c == "none"))
  testthat::expect_true(all(app$disposal_method == "retain_unallocated"))
})

testthat::test_that("invalid tier and method or option selectors abort", {
  t1 <- .inv_t1_multi_herd()[1L, ]
  t2 <- .inv_t2_ruminant_herd()[1L, ]
  ex <- whep::estimate_n_excretion(.inv_intake_multi()[1:2, ])
  sp <- whep::split_manure_management(ex)
  lo <- whep::apply_management_losses(sp)

  # Invalid tier values abort across every tier-taking entry point.
  for (bad_tier in list(0, 3, -1, 1.5, NA_real_, "tier1", "3")) {
    testthat::expect_error(
      whep::calculate_livestock_emissions(t1, tier = bad_tier),
      "tier"
    )
    testthat::expect_error(
      whep::calculate_enteric_ch4(t1, tier = bad_tier),
      "tier"
    )
    testthat::expect_error(
      whep::calculate_manure_emissions(t1, tier = bad_tier),
      "tier"
    )
    testthat::expect_error(
      whep::livestock_emissions_to_kt(
        tibble::tibble(
          enteric_ch4_tier1 = 1,
          manure_ch4_tier1 = 1,
          manure_n2o_total = 1
        ),
        tier = bad_tier
      ),
      "tier"
    )
    testthat::expect_error(
      whep::build_livestock_ghg_extension(
        tier = bad_tier,
        data = list(primary_prod = .inv_primary_prod())
      ),
      "tier"
    )
  }

  # Invalid rlang::arg_match() method arguments abort with rlang_error.
  testthat::expect_error(
    whep::estimate_energy_demand(t2, method = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::estimate_energy_demand(t2, lactation_method = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_cohorts_systems(t1, method_cohorts = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::get_ipcc_2019_refinement_coefs("bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_livestock_ghg_extension(
      tier = 1,
      method_diet = "bogus",
      data = list(primary_prod = .inv_primary_prod())
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_livestock_ghg_extension(
      tier = 1,
      gwp = "ar3",
      data = list(primary_prod = .inv_primary_prod())
    )
  )
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(method_diet = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(method_species = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(method_climate_gap = "bogus"),
    class = "rlang_error"
  )

  # Every arg_match-validated option in .manure_options() aborts via
  # calculate_livestock_emissions().
  bad_opts <- list(
    mms_shares = "bogus",
    mms_region = "bogus",
    mcf_source = "bogus",
    climate_source = "bogus",
    assumed_climate_zone = "Subarctic",
    tier2_uncovered = "bogus",
    pasture_bo = "bogus",
    indirect_n2o_source = "ipcc_1996",
    enteric_ef_source = "bogus",
    ef3_source = "bogus",
    ef_edition = "bogus",
    slurry_crust = "quarter",
    indirect_n2o_fractions = "bogus",
    pasture_n2o = "bogus",
    nex_source = "bogus",
    nex_missing = "bogus",
    camelid_mapping = "bogus"
  )
  for (nm in names(bad_opts)) {
    opt <- stats::setNames(list(bad_opts[[nm]]), nm)
    testthat::expect_error(
      whep::calculate_livestock_emissions(t1, tier = 1, options = opt),
      class = "rlang_error",
      label = nm
    )
  }

  # Unknown manure option name and conflicting ef_edition abort with class.
  testthat::expect_error(
    whep::calculate_livestock_emissions(
      t1,
      tier = 1,
      options = list(nonexistent_opt = TRUE)
    ),
    class = "whep_manure_options"
  )
  testthat::expect_error(
    whep::calculate_livestock_emissions(
      t1,
      tier = 1,
      options = list(ef_edition = "legacy", enteric_ef_source = "ipcc_2019")
    ),
    class = "whep_manure_options"
  )

  # Invalid options in excretion, split, losses, allocation, and nutrient flows.
  for (nm in c("method_vs", "method_digestibility", "method_c", "forage_n")) {
    opt <- stats::setNames(list("bogus"), nm)
    testthat::expect_error(
      whep::estimate_n_excretion(.inv_intake_multi()[1L, ], options = opt),
      class = "rlang_error",
      label = nm
    )
  }
  testthat::expect_error(
    whep::estimate_n_excretion(
      .inv_intake_multi()[1L, ],
      options = list(method = "bogus")
    ),
    "Unknown"
  )
  for (nm in c("mms_source", "mms_shares")) {
    opt <- stats::setNames(list("bogus"), nm)
    testthat::expect_error(
      whep::split_manure_management(ex, options = opt),
      class = "rlang_error",
      label = nm
    )
  }
  for (nm in c(
    "bedding_c_loss",
    "indirect_n2o_source",
    "ef3_source",
    "slurry_crust"
  )) {
    opt <- stats::setNames(list("bogus"), nm)
    testthat::expect_error(
      whep::apply_management_losses(sp, options = opt),
      class = "rlang_error",
      label = nm
    )
  }
  testthat::expect_error(
    whep::apply_management_losses(sp, options = list(method = "bogus")),
    "Unknown"
  )
  for (nm in c("method", "cap_method", "disposal_method")) {
    opt <- stats::setNames(list("bogus"), nm)
    testthat::expect_error(
      whep::allocate_manure_to_land(lo, .inv_gridded_land(), options = opt),
      "Unknown",
      label = nm
    )
  }
  testthat::expect_error(
    whep::build_livestock_nutrient_flows(
      .inv_intake_multi(),
      resolution = "continental",
      gridded = .inv_gridded_land()
    ),
    "resolution"
  )
  testthat::expect_error(
    whep::build_livestock_nutrient_flows(
      .inv_intake_multi(),
      methods = list(unknown_stage = list()),
      gridded = .inv_gridded_land()
    ),
    class = "whep_invalid_manure_methods"
  )
})

# 4. Manure management partition conservation & cross-engine parity -----------

testthat::test_that("custom 5-way MMS partition conserves N, C, VS, and N2O", {
  custom_mms <- tibble::tribble(
    ~species, ~mms_type,               ~fraction,
    "Cattle", "Pasture/Range/Paddock", 0.25,
    "Cattle", "Solid Storage",         0.30,
    "Cattle", "Daily Spread",          0.10,
    "Cattle", "Liquid/Slurry",         0.20,
    "Cattle", "Anaerobic Lagoon",      0.15
  )
  testthat::expect_equal(sum(custom_mms$fraction), 1, tolerance = 1e-15)

  testthat::local_mocked_bindings(
    .mms_global_shares = function(shares = "gleam_2_0") custom_mms,
    .package = "whep"
  )

  ex <- tibble::tibble(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    n_excretion = 1000,
    c_excretion = 15000,
    vs_excretion = 800
  )
  sp <- whep::split_manure_management(ex)
  testthat::expect_identical(nrow(sp), 5L)
  testthat::expect_equal(sum(sp$n_stream), 1000, tolerance = 1e-12)
  testthat::expect_equal(sum(sp$c_stream), 15000, tolerance = 1e-12)
  testthat::expect_equal(sum(sp$vs_stream), 800, tolerance = 1e-12)
  testthat::expect_equal(
    sum(sp$n_stream[sp$stream == "grazing"]) +
      sum(sp$n_stream[sp$stream == "collected"]),
    1000,
    tolerance = 1e-12
  )

  # Weighted MCF lies inside convex hull of pathway MCFs and equals convex sum.
  t2_row <- .inv_t2_ruminant_herd()[1L, ] |>
    dplyr::mutate(heads = 10, climate_zone = "Temperate")
  em_t2 <- whep::calculate_livestock_emissions(
    t2_row,
    tier = 2,
    options = list(mms_region = "global", mcf_source = "ipcc_2019")
  )
  mcf_tbl <- whep:::.mcf_table("ipcc_2019") |>
    dplyr::filter(.data$climate_zone == "Temperate") |>
    dplyr::inner_join(custom_mms, by = "mms_type")
  exp_mcf <- sum(mcf_tbl$fraction * mcf_tbl$mcf_percent / 100)
  testthat::expect_equal(em_t2$weighted_mcf, exp_mcf, tolerance = 1e-12)
  testthat::expect_gte(em_t2$weighted_mcf, min(mcf_tbl$mcf_percent / 100))
  testthat::expect_lte(em_t2$weighted_mcf, max(mcf_tbl$mcf_percent / 100))

  # Cross-engine Ch. 10 managed N2O parity across editions and slurry crusts.
  lvst_n2o_in <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    heads = 1,
    n_excretion = 1000
  )
  for (ed in c("ipcc_2019", "ipcc_2006")) {
    for (crust in c("none", "half", "all")) {
      lo <- whep::apply_management_losses(
        sp,
        options = list(indirect_n2o_source = ed, slurry_crust = crust)
      )
      # Pathway mass conservation for N, C, VS; indirect N2O is a sub-flux.
      testthat::expect_equal(
        sum(
          lo$applied_n +
            lo$n_volatilized +
            lo$n_leached +
            lo$n2o_direct_n +
            lo$n2_n
        ),
        1000,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        sum(lo$applied_c + lo$c_lost),
        15000,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        sum(lo$applied_vs + lo$vs_destroyed),
        800,
        tolerance = 1e-10
      )
      testthat::expect_true(all(
        lo$n2o_indirect_n >= 0 &
          lo$n2o_indirect_n <= lo$n_volatilized + lo$n_leached
      ))

      opts_eng <- list(
        mms_region = "global",
        pasture_n2o = "exclude",
        indirect_n2o_source = ed,
        slurry_crust = crust
      )
      eng <- lvst_n2o_in |>
        whep:::.calc_direct_n2o(opts_eng) |>
        whep:::.calc_indirect_n2o(opts_eng)

      testthat::expect_equal(
        sum(lo$n2o_direct_n) * (44 / 28),
        eng$manure_n2o_direct,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        sum(lo$n2o_indirect_n) * (44 / 28),
        eng$manure_n2o_indirect,
        tolerance = 1e-10
      )
    }
  }
})

testthat::test_that("MMS tables normalize and full ledger conserves mass", {
  # Both shipped halves normalize every (region, species) partition to 1.
  for (half in c("gleam_2_0", "placeholder")) {
    g_sum <- whep:::.mms_global_shares(half) |>
      dplyr::summarise(s = sum(.data$fraction), .by = "species")
    r_sum <- whep:::.mms_regional_shares(half) |>
      dplyr::summarise(s = sum(.data$fraction), .by = c("region", "species"))
    testthat::expect_equal(g_sum$s, rep(1, nrow(g_sum)), tolerance = 1e-12)
    testthat::expect_equal(r_sum$s, rep(1, nrow(r_sum)), tolerance = 1e-12)
  }

  # Closed-loop conservation from intake -> excretion -> split -> bedding ->
  # losses -> allocation -> summarize_manure_fates() across disposal modes.
  ex <- whep::estimate_n_excretion(.inv_intake_multi())
  grid_tight <- .inv_gridded_land(cap_scale = 0.05)

  for (src in c("regional_default", "region_specific")) {
    sp <- whep::split_manure_management(ex, options = list(mms_source = src))
    sp_bed <- dplyr::mutate(
      sp,
      n_bedding = dplyr::if_else(.data$mms_type == "Solid Storage", 1.5, 0),
      c_bedding = dplyr::if_else(.data$mms_type == "Solid Storage", 75, 0)
    )
    for (bcl in c("same_as_excreta", "none")) {
      lo <- whep::apply_management_losses(
        sp_bed,
        options = list(bedding_c_loss = bcl)
      )
      disp_cases <- list(
        list(disposal_method = "over_apply_local"),
        list(disposal_method = "unmanaged_disposal"),
        list(disposal_method = "retain_unallocated"),
        list(
          disposal_method = "split_fates",
          residual_fate_shares = c(
            cropland = 0.25,
            grassland = 0.25,
            forest_natural = 0.30,
            disposal = 0.20
          )
        )
      )
      for (opt_a in disp_cases) {
        alloc <- suppressWarnings(
          whep::allocate_manure_to_land(lo, grid_tight, options = opt_a)
        )
        fates <- whep::summarize_manure_fates(
          alloc,
          group_by = c("year", "territory"),
          field_available = lo
        )
        testthat::expect_true(all(fates$balanced))
        testthat::expect_equal(
          sum(fates$ag_n + fates$non_ag_n),
          sum(lo$applied_n),
          tolerance = 1e-10
        )
        testthat::expect_equal(
          sum(fates$total_n) +
            sum(
              lo$n_volatilized +
                lo$n_leached +
                lo$n2o_direct_n +
                lo$n2_n
            ),
          sum(ex$n_excretion) + sum(lo$n_bedding),
          tolerance = 1e-10
        )
        testthat::expect_equal(
          sum(fates$total_c) + sum(lo$c_lost),
          sum(ex$c_excretion) + sum(lo$c_bedding),
          tolerance = 1e-9
        )
        testthat::expect_equal(
          sum(fates$total_vs) + sum(lo$vs_destroyed),
          sum(ex$vs_excretion),
          tolerance = 1e-10
        )
      }
    }
  }

  # Ch. 10 / Ch. 11 grazing N2O conservation in calculate_livestock_emissions()
  # and build_livestock_ghg_extension() across Tier 1 and Tier 2.
  for (tr in c(1L, 2L)) {
    herd <- if (tr == 1L) .inv_t1_multi_herd() else .inv_t2_ruminant_herd()
    ch4_e <- paste0("enteric_ch4_tier", tr)
    ch4_m <- paste0("manure_ch4_tier", tr)
    inc <- whep::calculate_livestock_emissions(
      herd,
      tier = tr,
      options = list(pasture_n2o = "include")
    )
    exc <- whep::calculate_livestock_emissions(
      herd,
      tier = tr,
      options = list(pasture_n2o = "exclude")
    )
    testthat::expect_identical(inc[[ch4_e]], exc[[ch4_e]])
    testthat::expect_identical(inc[[ch4_m]], exc[[ch4_m]])
    .inv_assert_zero_finite(exc$manure_n2o_direct_pasture)
    .inv_assert_zero_finite(exc$manure_n2o_indirect_pasture)
    testthat::expect_equal(
      exc$manure_n2o_direct + inc$manure_n2o_direct_pasture,
      inc$manure_n2o_direct,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      exc$manure_n2o_indirect + inc$manure_n2o_indirect_pasture,
      inc$manure_n2o_indirect,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      exc$manure_n2o_total +
        inc$manure_n2o_direct_pasture +
        inc$manure_n2o_indirect_pasture,
      inc$manure_n2o_total,
      tolerance = 1e-12
    )
  }

  # Exact CO2e grazing-N2O difference in build_livestock_ghg_extension().
  gwp_n2o <- c(ar6 = 273, ar5 = 265, ar4 = 298)
  prod_t1 <- .inv_primary_prod()
  prep_t1 <- whep::prepare_livestock_emissions(prod_t1, expand_cohorts = FALSE)
  em_inc <- whep::calculate_livestock_emissions(
    prep_t1,
    tier = 1,
    options = list(pasture_n2o = "include")
  )
  prp_n2o_tot <- sum(
    em_inc$manure_n2o_direct_pasture + em_inc$manure_n2o_indirect_pasture
  )
  for (gwp in names(gwp_n2o)) {
    g_inc <- whep::build_livestock_ghg_extension(
      tier = 1,
      gwp = gwp,
      options = list(pasture_n2o = "include"),
      data = list(primary_prod = prod_t1)
    )
    g_exc <- whep::build_livestock_ghg_extension(
      tier = 1,
      gwp = gwp,
      options = list(pasture_n2o = "exclude"),
      data = list(primary_prod = prod_t1)
    )
    testthat::expect_equal(
      sum(g_inc$impact_u) - sum(g_exc$impact_u),
      prp_n2o_tot * unname(gwp_n2o[[gwp]]),
      tolerance = 1e-9
    )
  }
})

# 5. Missing required column and empty-input handling -------------------------

testthat::test_that("missing required columns abort across livestock APIs", {
  # Tier 2 energy and emission wrappers require species (and gross_energy/DE).
  testthat::expect_error(
    whep::estimate_energy_demand(tibble::tibble(heads = 10, weight = 600)),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    suppressWarnings(whep::calculate_livestock_emissions(
      tibble::tibble(cohort = "Adult Female", weight = 600, heads = 10),
      tier = 2
    )),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    suppressWarnings(whep::calculate_livestock_emissions(
      tibble::tibble(heads = 10, iso3 = "DEU"),
      tier = 1
    ))
  )
  testthat::expect_error(
    suppressWarnings(whep::calculate_livestock_emissions(
      tibble::tibble(species = "Dairy Cattle", iso3 = "DEU"),
      tier = 1
    ))
  )
  testthat::expect_error(
    suppressWarnings(whep::calculate_livestock_emissions(
      tibble::tibble(
        species = "Dairy Cattle",
        cohort = "Adult Female",
        weight = 600,
        diet_quality = "High"
      ),
      tier = 2
    ))
  )

  # Internal Tier 2 stages reject missing gross_energy or de_percent.
  no_ge <- tibble::tibble(
    species = "Dairy Cattle",
    species_gen = "Cattle",
    heads = 10
  )
  testthat::expect_error(whep:::.calc_enteric_ch4_tier2(no_ge), "gross_energy")
  testthat::expect_error(whep:::.calc_manure_ch4_tier2(no_ge), "gross_energy")
  testthat::expect_error(whep:::.calc_manure_n2o(no_ge), "gross_energy")
  testthat::expect_error(
    whep:::.calc_volatile_solids(dplyr::mutate(no_ge, gross_energy = 200)),
    class = "whep_missing_column"
  )

  # Cohort expansion requires species, heads, and system_shares schema.
  testthat::expect_error(
    whep::calculate_cohorts_systems(tibble::tibble(heads = 10)),
    "species"
  )
  testthat::expect_error(
    whep::calculate_cohorts_systems(tibble::tibble(species = "Cattle")),
    "heads"
  )
  testthat::expect_error(
    whep::calculate_cohorts_systems(
      tibble::tibble(species = "Cattle", heads = 10),
      system_shares = tibble::tibble(species_gen = "Cattle", system = "Dairy")
    ),
    "system_share"
  )

  # Kilotonne bridge, production bridge, and gridded emissions check columns.
  for (tr in c(1L, 2L)) {
    full_kg <- tibble::tibble(
      enteric_ch4_tier1 = 100,
      manure_ch4_tier1 = 50,
      enteric_ch4_tier2 = 100,
      manure_ch4_tier2 = 50,
      manure_n2o_total = 10
    )
    req_kg <- c(
      paste0("enteric_ch4_tier", tr),
      paste0("manure_ch4_tier", tr),
      "manure_n2o_total"
    )
    for (col in req_kg) {
      testthat::expect_error(
        whep::livestock_emissions_to_kt(
          dplyr::select(full_kg, -dplyr::all_of(col)),
          tier = tr
        ),
        col
      )
    }
  }

  for (col in c("item_cbs_code", "unit", "value")) {
    bad_p <- dplyr::select(.inv_primary_prod(), -dplyr::all_of(col))
    testthat::expect_error(whep::prepare_livestock_emissions(bad_p), col)
  }

  grid_ok <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    year = 2020L,
    polity_code = "DEU-1990-2025",
    species = "Sheep",
    heads = 10
  )
  for (col in c("lon", "lat", "year", "heads")) {
    testthat::expect_error(
      whep::build_gridded_livestock_emissions(
        dplyr::select(grid_ok, -dplyr::all_of(col)),
        method_diet = "uniform_medium"
      ),
      col
    )
  }
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      dplyr::select(grid_ok, -"species"),
      method_diet = "uniform_medium"
    ),
    "species"
  )

  # Manure nutrient-flow functions abort on every missing required column.
  in_ok <- .inv_intake_multi()[1:2, ]
  for (col in c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "item_cbs_code",
    "feed_quality",
    "intake_dm_t"
  )) {
    testthat::expect_error(
      whep::estimate_n_excretion(dplyr::select(in_ok, -dplyr::all_of(col))),
      class = "whep_error_schema_violation",
      label = col
    )
  }

  ex_ok <- whep::estimate_n_excretion(in_ok)
  for (col in c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "n_excretion",
    "c_excretion",
    "vs_excretion"
  )) {
    testthat::expect_error(
      whep::split_manure_management(dplyr::select(ex_ok, -dplyr::all_of(col))),
      col
    )
  }

  sp_ok <- whep::split_manure_management(ex_ok)
  for (col in c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "species_gen",
    "mms_type",
    "loss_category",
    "cn_species",
    "stream",
    "n_stream",
    "c_stream",
    "vs_stream"
  )) {
    testthat::expect_error(
      whep::apply_management_losses(dplyr::select(sp_ok, -dplyr::all_of(col))),
      col
    )
  }

  lo_ok <- whep::apply_management_losses(sp_ok)
  for (col in c(
    "year",
    "territory",
    "sub_territory",
    "stream",
    "applied_n",
    "applied_c",
    "applied_vs"
  )) {
    testthat::expect_error(
      whep::allocate_manure_to_land(
        dplyr::select(lo_ok, -dplyr::all_of(col)),
        .inv_gridded_land()
      ),
      col
    )
  }

  src_ok <- tibble::tibble(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = "1.25_40.25",
    surplus_n = 10,
    surplus_c = 90,
    surplus_vs = 6
  )
  snk_ok <- tibble::tibble(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = "1.75_40.25",
    room_n = 10
  )
  for (col in c("surplus_n", "surplus_c", "surplus_vs")) {
    testthat::expect_error(
      whep::allocate_manure_transport(
        dplyr::select(src_ok, -dplyr::all_of(col)),
        snk_ok
      ),
      col
    )
  }
  testthat::expect_error(
    whep::allocate_manure_transport(src_ok, dplyr::select(snk_ok, -"room_n")),
    "room_n"
  )
})

testthat::test_that("0-row inputs preserve schema, types, and bind cleanly", {
  # 0-row livestock emission chain (Tier 1 & Tier 2 + cohorts + kt + bounds).
  e_t1 <- .inv_t1_multi_herd()[0L, ]
  e_t2 <- .inv_t2_ruminant_herd()[0L, ]

  en0 <- whep::estimate_energy_demand(e_t2)
  coh0_m <- whep::calculate_cohorts_systems(
    e_t1,
    method_cohorts = "milk_animals"
  )
  coh0_u <- whep::calculate_cohorts_systems(e_t1, method_cohorts = "uniform")
  ent0_1 <- whep::calculate_enteric_ch4(e_t1, tier = 1)
  ent0_2 <- whep::calculate_enteric_ch4(e_t2, tier = 2)
  man0_1 <- whep::calculate_manure_emissions(e_t1, tier = 1)
  man0_2 <- whep::calculate_manure_emissions(e_t2, tier = 2)
  all0_1 <- whep::calculate_livestock_emissions(e_t1, tier = 1)
  all0_2 <- whep::calculate_livestock_emissions(e_t2, tier = 2)
  kt0_1 <- whep::livestock_emissions_to_kt(all0_1, tier = 1)
  kt0_2 <- whep::livestock_emissions_to_kt(all0_2, tier = 2)
  unc0_1 <- whep::calculate_uncertainty_bounds(all0_1)
  unc0_2 <- whep::calculate_uncertainty_bounds(all0_2)

  for (res in list(
    en0,
    coh0_m,
    coh0_u,
    ent0_1,
    ent0_2,
    man0_1,
    man0_2,
    all0_1,
    all0_2,
    kt0_1,
    kt0_2,
    unc0_1,
    unc0_2
  )) {
    testthat::expect_s3_class(res, "tbl_df")
    testthat::expect_identical(nrow(res), 0L)
    testthat::expect_null(attr(res, ".internal.selfref"))
  }

  # 0-row outputs bind cleanly with non-empty outputs (matching types).
  all1_1 <- whep::calculate_livestock_emissions(.inv_t1_multi_herd(), tier = 1)
  all1_2 <- whep::calculate_livestock_emissions(
    .inv_t2_ruminant_herd(),
    tier = 2
  )
  testthat::expect_no_error(dplyr::bind_rows(all0_1, all1_1))
  testthat::expect_no_error(dplyr::bind_rows(all0_2, all1_2))
  testthat::expect_no_error(dplyr::bind_rows(
    unc0_2,
    whep::calculate_uncertainty_bounds(all1_2)
  ))

  # 0-row manure nutrient-flow pipeline: excretion -> split -> losses ->
  # allocation -> fate summary, transport, and top-level driver.
  e_in <- .inv_intake_multi()[0L, ]
  e_grid <- list(
    crops = .inv_gridded_land()$crops[0L, ],
    grass = .inv_gridded_land()$grass[0L, ]
  )
  ex0 <- whep::estimate_n_excretion(e_in)
  sp0 <- whep::split_manure_management(ex0)
  lo0 <- whep::apply_management_losses(sp0)
  al0 <- whep::allocate_manure_to_land(lo0, e_grid)
  fa0 <- whep::summarize_manure_fates(al0, field_available = lo0)

  tr0 <- whep::allocate_manure_transport(
    tibble::tibble(
      year = integer(),
      territory = character(),
      sub_territory = character(),
      surplus_n = numeric(),
      surplus_c = numeric(),
      surplus_vs = numeric()
    ),
    tibble::tibble(
      year = integer(),
      territory = character(),
      sub_territory = character(),
      room_n = numeric()
    )
  )

  nf0_nat <- whep::build_livestock_nutrient_flows(
    e_in,
    resolution = "national",
    gridded = e_grid
  )
  nf0_sub <- whep::build_livestock_nutrient_flows(
    e_in,
    resolution = "subnational",
    gridded = e_grid
  )

  for (res in list(
    ex0,
    sp0,
    lo0,
    al0,
    fa0,
    tr0,
    nf0_nat$applied,
    nf0_nat$losses,
    nf0_nat$excretion,
    nf0_sub$applied,
    nf0_sub$losses,
    nf0_sub$excretion
  )) {
    testthat::expect_s3_class(res, "tbl_df")
    testthat::expect_identical(nrow(res), 0L)
    testthat::expect_null(attr(res, ".internal.selfref"))
  }

  # 0-row manure outputs bind cleanly with non-empty outputs.
  nf1 <- whep::build_livestock_nutrient_flows(
    .inv_intake_multi(),
    resolution = "national",
    gridded = .inv_gridded_land()
  )
  testthat::expect_no_error(dplyr::bind_rows(nf0_nat$excretion, nf1$excretion))
  testthat::expect_no_error(dplyr::bind_rows(nf0_nat$losses, nf1$losses))
  testthat::expect_no_error(dplyr::bind_rows(nf0_nat$applied, nf1$applied))
})
