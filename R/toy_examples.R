#' Toy example outputs for documentation
#'
#' @description
#' Internal functions that return small example tibbles for documentation
#' and testing purposes. These avoid the need to download remote data during
#' CRAN checks and allow users to see function outputs quickly.
#'
#' @keywords internal
#' @noRd

# One row per (proc_group, type) combination the real builder emits, sampled
# from a real build_supply_use() run over 1967, 1978, 1985, 1996, 2003, 2010,
# 2011 and 2021. The fixture this replaced showed only three of the five
# documented process groups, and one of its ten rows had no `area_code` at all
# (whep#417). The real builder does still emit area-less rows -- 515 of
# 1,211,820 in that run, all of them crop-residue supply from a name-keyed
# join, whep#684 -- but they are a defect to fix at the source, not a shape to
# teach the reader in the documented example.
.example_build_supply_use <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~proc_group,      ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    1967L, "AUT-1919-2025", "processing",     2543L,          2543L,          "use",    8000,
    1978L, "MWI-1964-2025", "crop_production", 2536L,         2106L,          "supply", 393876,
    1985L, "BRN-1888-2025", "husbandry",      1053L,          2763L,          "use",    466.613,
    1985L, "SUD-1956-2011", "animal_draught", 1126L,          4000L,          "supply", 2949.67,
    2003L, "IRN-1828-2025", "crop_production", 2517L,         2517L,          "use",    500,
    2003L, "NZL-1840-2025", "slaughtering",   961L,           2737L,          "supply", 227298,
    2011L, "FRS-1977-2025", "husbandry",      1016L,          1016L,          "supply", 512000,
    2011L, "PRT-1800-2025", "processing",     2617L,          2543L,          "supply", 14.5604,
    2021L, "HKG-1898-2025", "slaughtering",   1049L,          1049L,          "use",    1538870
  ) |>
    .add_reporting_polity_columns()
}

# `has_cbs_totals` and `method_items_not_in_cbs` reflect the default
# `method_items_not_in_cbs = "drop"` run: every surviving item is anchored on
# CBS export/import totals, so the flag is TRUE throughout (whep#943).
.example_get_bilateral_trade <- function() {
  tibble::tribble(
    ~year, ~item_cbs_code, ~bilateral_trade,
    2003L, 2552, matrix(1, nrow = 187, ncol = 187),
    2015L, 2672, matrix(1, nrow = 187, ncol = 187),
    2015L, 2664, matrix(1, nrow = 187, ncol = 187),
    2011L, 2543, matrix(1, nrow = 187, ncol = 187),
    1991L, 2613, matrix(1, nrow = 187, ncol = 187),
    1999L, 2578, matrix(1, nrow = 187, ncol = 187),
    2001L, 2590, matrix(1, nrow = 187, ncol = 187),
    2003L, 2613, matrix(1, nrow = 187, ncol = 187),
    2018L, 2671, matrix(1, nrow = 187, ncol = 187),
    2021L, 2582, matrix(1, nrow = 187, ncol = 187)
  ) |>
    dplyr::mutate(
      has_cbs_totals = TRUE,
      method_items_not_in_cbs = "drop",
      unit = "tonnes",
      seed_unit = "tonnes",
      method_seed_unit = "target"
    )
}

# Example outputs for get_feed_intake():
# - format = "redistribute" (default): ten rows in the canonical
#   redistribute_feed() schema (national grain, IPCC demand tier, historical
#   feed mode) covering grass, high_quality, residues and scavenging across
#   Spain (203) and Germany (79) in 2010, passing directly into
#   estimate_n_excretion().
# - format = "cbs": eleven rows sampled from a real get_feed_intake() run
#   (national grain, IPCC demand tier, historical feed mode) over 1967-2021,
#   covering all five feed types. `loss` and `loss_share` are zero because the
#   redistribute-feed allocator is demand-pull: every allocated tonne is eaten.
.example_get_feed_intake <- function(format = c("redistribute", "cbs")) {
  format <- rlang::arg_match(format)
  if (format == "redistribute") {
    return(
      tibble::tribble(
        ~year, ~polity_code,    ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group,  ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand, ~method_feed_eligibility,
        2010L, "ESP-1800-2025", "ESP-1800-2025", NA_character_,  "Cattle_meat",       2105L,          "Straw",      "residues",    6032744,      2419836,      0.401117,        "3_feed_quality_sub",    NA_integer_,     NA_character_,       FALSE,         "feed_table",
        2010L, "ESP-1800-2025", "ESP-1800-2025", NA_character_,  "Cattle_meat",       2514L,          "Cereals",    "high_quality", 1978102,     559134,       0.548682,        "3_feed_quality_sub",    NA_integer_,     NA_character_,       FALSE,         "feed_table",
        2010L, "ESP-1800-2025", "ESP-1800-2025", NA_character_,  "Cattle_meat",       NA_integer_,    "grass",      "grass",       8010847,      8010847,      1.0,             "6_grassland_unlimited", NA_integer_,     NA_character_,       TRUE,          "feed_table",
        2010L, "ESP-1800-2025", "ESP-1800-2025", NA_character_,  "Cattle_milk",       2513L,          "Cereals",    "high_quality", 453500,      120640,       0.548682,        "3_feed_quality_sub",    NA_integer_,     NA_character_,       FALSE,         "feed_table",
        2010L, "ESP-1800-2025", "ESP-1800-2025", NA_character_,  "Cattle_milk",       NA_integer_,    "grass",      "grass",       1224377,      1224377,      1.0,             "6_grassland_unlimited", NA_integer_,     NA_character_,       TRUE,          "feed_table",
        2010L, "ESP-1800-2025", "ESP-1800-2025", NA_character_,  "Pigs",              2514L,          "Cereals",    "high_quality", 12688800,    3586636,      0.548682,        "3_feed_quality_sub",    NA_integer_,     NA_character_,       FALSE,         "feed_table",
        2010L, "ESP-1800-2025", "ESP-1800-2025", NA_character_,  "Pigs",              3500L,          "scavenging", "scavenging",  50000,        50000,        1.0,             "3_feed_quality_sub",    NA_integer_,     NA_character_,       FALSE,         "feed_table",
        2010L, "ESP-1800-2025", "ESP-1800-2025", NA_character_,  "Poultry",           2513L,          "Cereals",    "high_quality", 3032250,     806639,       0.548682,        "3_feed_quality_sub",    NA_integer_,     NA_character_,       FALSE,         "feed_table",
        2010L, "ESP-1800-2025", "ESP-1800-2025", NA_character_,  "Sheep",             NA_integer_,    "grass",      "grass",       5279340,      5279340,      1.0,             "6_grassland_unlimited", NA_integer_,     NA_character_,       TRUE,          "feed_table",
        2010L, "DEU-1990-2025", "DEU-1990-2025", NA_character_,  "Cattle_milk",       2511L,          "Cereals",    "high_quality", 2240822,     615701,       0.274766,        "3_feed_quality_sub",    NA_integer_,     NA_character_,       FALSE,         "feed_table"
      ) |>
        .add_reporting_polity_columns()
    )
  }
  tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~feed_type,   ~supply,  ~intake,  ~intake_dry_matter, ~loss, ~loss_share,
    1967L, "HKG-1898-2025", 976L,            3500L,          "scavenging", 2.83572,  2.83572,  0.567144,           0,     0,
    1978L, "CAN-1949-2025", 1052L,           2736L,          "animals",    72.575,   72.575,   21.7725,            0,     0,
    1978L, "UGA-1962-2025", 1016L,           3500L,          "scavenging", 432336,   432336,   86467.3,            0,     0,
    1978L, "URY-1828-2025", 1096L,           2533L,          "crops",      492.388,  492.388,  127.036,            0,     0,
    1985L, "FRS-1977-2025", 961L,            2106L,          "residues",   5806.92,  5806.92,  5224.29,            0,     0,
    1996L, "AUS-1901-2025", 961L,            2101L,          "crops",      15982.3,  15982.3,  14479.9,            0,     0,
    1996L, "WSM-1900-2025", 960L,            3000L,          "grass",      10249.1,  10249.1,  2049.82,            0,     0,
    2003L, "VCT-1833-2025", 1049L,           2514L,          "crops",      338.62,   338.62,   291.891,            0,     0,
    2010L, "PER-1942-2025", 960L,            3000L,          "grass",      2844900,  2844900,  568980,             0,     0,
    2010L, "UZB-1991-2025", 961L,            2763L,          "animals",    1852.27,  1852.27,  463.068,            0,     0,
    2021L, "EGY-1979-2025", 1016L,           2104L,          "residues",   169951,   169951,   151766,             0,     0
  ) |>
    .add_reporting_polity_columns()
}

.example_grassland_extension <- function() {
  out <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u, ~method_grassland, ~luh2_horizon_source,
    1986L, "AUS-1901-2025", 3000L,          2.5e7,     "occupation",      "observed",
    1986L, "IND-1949-2025", 3000L,          8.0e6,     "occupation",      "observed",
    1987L, "AUS-1901-2025", 3000L,          2.5e7,     "occupation",      "observed",
    1987L, "IND-1949-2025", 3000L,          8.1e6,     "occupation",      "observed"
  ) |>
    .add_reporting_polity_columns()
  attr(out, "held_years") <- integer(0L)
  out
}

.example_ghg_extension <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,   ~method_ghg,           ~method_mms,                ~method_manure_ch4,
    1986L, "AUS-1901-2025", 960L,           6.156e8,     "IPCC_2019_Tier1_AR6", "gleam_2_0/region_specific", "IPCC_2019_Tier1",
    1986L, "AUS-1901-2025", 961L,           3.078e9,     "IPCC_2019_Tier1_AR6", "gleam_2_0/region_specific", "IPCC_2019_Tier1",
    1986L, "AUS-1901-2025", 976L,           1.10565e9,   "IPCC_2019_Tier1_AR6", "gleam_2_0/region_specific", "IPCC_2019_Tier1",
    1986L, "IND-1949-2025", 961L,           2.2464e9,    "IPCC_2019_Tier1_AR6", "gleam_2_0/region_specific", "IPCC_2019_Tier1",
    1987L, "AUS-1901-2025", 961L,           3.10878e9,   "IPCC_2019_Tier1_AR6", "gleam_2_0/region_specific", "IPCC_2019_Tier1",
    1987L, "IND-1949-2025", 960L,           8.424e8,     "IPCC_2019_Tier1_AR6", "gleam_2_0/region_specific", "IPCC_2019_Tier1"
  ) |>
    .add_reporting_polity_columns()
}

.example_energy_co2_extension <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,  ~method_energy,
    2010L, "BRA-1909-2025", 961L,           1.7669e9,   "GLEAM_3.0_energy_meat",
    2010L, "BRA-1909-2025", 1053L,          3.4077e9,   "GLEAM_3.0_energy_meat",
    2010L, "USA-1959-2025", 961L,           8.3289e9,   "GLEAM_3.0_energy_meat",
    2010L, "USA-1959-2025", 976L,           5.7395e7,   "GLEAM_3.0_energy_meat",
    2010L, "USA-1959-2025", 1016L,          1.7517e7,   "GLEAM_3.0_energy_meat",
    2010L, "USA-1959-2025", 1049L,          1.9281e9,   "GLEAM_3.0_energy_meat",
    2010L, "USA-1959-2025", 1051L,          2.1423e8,   "GLEAM_3.0_energy_meat",
    2010L, "USA-1959-2025", 1053L,          1.1171e10,  "GLEAM_3.0_energy_meat"
  ) |>
    .add_reporting_polity_columns()
}

.example_soil_n2o_extension <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,  ~method_soil_n2o,
    ~method_synthetic, ~method_residue_n,
    2010L, "AUS-1901-2025", 2511L,          4.126122e8, "IPCC_2019_Tier1_AR6", "coello", NA,
    2010L, "AUS-1901-2025", 2513L,          1.768338e8, "IPCC_2019_Tier1_AR6", "coello", NA
  ) |>
    dplyr::mutate(method_residue_n = as.character(method_residue_n)) |>
    .add_reporting_polity_columns()
}

.example_soil_carbon_inputs <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    ~residue_c_mgc_ha_yr, ~root_c_mgc_ha_yr, ~weed_c_mgc_ha_yr,
    ~manure_c_mgc_ha_yr, ~total_c_input_mgc_ha_yr, ~humified_fraction,
    0.25, 0.25, "ARM-1991-2025", "15", 2020L, 100, 1.5, 1.0, 0.25, 0.5, 3.25, 0.156083313609467,
    0.75, 0.25, "ARM-1991-2025", "15", 2020L, 50,  1.5, 1.0, 0.25, 0.5, 3.25, 0.156083313609467,
    0.25, 0.25, "ARM-1991-2025", "27", 2020L, 60,  1.5, 0.5, 0.25, 0.5, 2.75, 0.152053748675567,
    0.75, 0.25, "ARM-1991-2025", "27", 2020L, 40,  1.5, 0.5, 0.25, 0.5, 2.75, 0.152053748675567
  ) |>
    dplyr::mutate(
      method_c_input = "humified_weighted",
      method_unspatialized = "fodder_pattern",
      method_crop_weights = "spatialized",
      method_manure_placement = "livestock"
    ) |>
    .add_reporting_polity_columns()
}

.ex_get_primary_prod <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    1969,  "THA-1909-2025", 1049,            1049,           NA,              "heads",  4326071.,
    2018,  "IND-1949-2025", 265,             2570,           NA,              "tonnes", 1567560.,
    1962,  "BGD-1947-1971", 987,             2746,           976,             "t_LU",   0.0138,
    1974,  "IDN-1963-1976", 1091,            2744,           1068,            "tonnes", 37200.,
    1990,  "ARE-1892-2025", 960,             960,            NA,              "LU",     23894.,
    2005,  "DZA-1962-2025", 406,             2605,           NA,              "ha",     10848.,
    1988,  "MUS-1800-2025", 1052,            1052,           NA,              "heads",  460.,
    1981,  "MWI-1964-2025", 486,             2615,           NA,              "ha",     17600.,
    1962,  "PHL-1800-2025", 122,             2533,           NA,              "t_ha",   5.15,
    1964,  "POL-1945-2025", 1037,            2737,           1049,            "t_head", 0.0167
  ) |>
    .add_reporting_polity_columns()
}

.example_get_primary_residues <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,    ~value_dm, ~method_residue,
    1986,  "MEX-1848-2025", 2518,                2105,                   8227331.,  7157778.,  "ipcc",
    1979,  "PER-1942-2025", 2513,                2105,                   311579.,   269205.,   "ipcc",
    1963,  "GRC-1947-2025", 2518,                2105,                   68412.,    59518.,    "ipcc",
    2002,  "MEX-1848-2025", 2514,                2105,                   29991428., 26422448., "ipcc",
    2020,  "MAR-1979-2025", 2807,                2105,                   80150.,    72937.,    "ipcc",
    1991,  "ROU-1947-2025", 2645,                2106,                   75664.,    68097.,    "pin",
    2006,  "MYS-1965-2025", 2612,                2107,                   1718.,     1074.,     "pin",
    2002,  "MMR-1885-2025", 248,                 2107,                   469675.,   178769.,   "pin",
    1965,  "BDI-1962-2025", 2570,                2106,                   102.,      98.6,      "pin",
    1966,  "NZL-1840-2025", 2547,                2105,                   56796.,    51097.,    "pin"
  ) |>
    dplyr::mutate(residue_kgdm_kgfm = .data$value_dm / .data$value) |>
    .add_reporting_polity_columns()
}

.example_get_processing_coefs <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_to_process, ~value_to_process, ~item_cbs_code_processed, ~initial_conversion_factor, ~initial_value_processed, ~conversion_factor_scaling, ~final_conversion_factor, ~final_value_processed,
    1974,  "ESP-1800-2025", 2617,                      1118.,             2659,                     0.00767,                    8.6,                      1.0,                        0.00767,                  8.6,
    1991,  "MMR-1885-2025", 2536,                      1928388.,          2542,                     0.102,                      196696.,                  1.0,                        0.102,                    196696.,
    1983,  "FRA-1919-2025", 2555,                      836000.,           2590,                     0.791,                      661276.,                  1.0,                        0.791,                    661276.,
    1999,  "FRA-1919-2025", 2559,                      768.,              2594,                     0.506,                      388.6,                    1.0,                        0.506,                    388.6,
    2020,  "ZAF-1910-2025", 2561,                      1000.,             2597,                     0.63,                       630.,                     1.0,                        0.63,                     630.,
    2010,  "BWA-1966-2025", 2513,                      8183.,             2102,                     0.28,                       2291.2,                   1.0,                        0.28,                     2291.2,
    1972,  "UGA-1962-2025", 2559,                      143074.,           2575,                     0.161,                      23035.,                   1.0,                        0.161,                    23035.,
    1974,  "IRQ-1932-2025", 2570,                      874.,              2586,                     0.397,                      347.,                     1.0,                        0.397,                    347.,
    1995,  "UKR-1991-2014", 2625,                      59452.,            2658,                     0.0201,                     1195.,                    1.0,                        0.0201,                   1195.,
    1970,  "TUR-1920-2025", 2511,                      6.80,              2656,                     4.74,                       32.2,                     1.0,                        4.74,                     32.2
  ) |>
    .add_reporting_polity_columns()
}

.example_get_wide_cbs <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~food,  ~production, ~feed,  ~seed, ~import, ~export, ~other_uses, ~processing, ~stock_withdrawal, ~stock_addition,
    1987L, "COD-1960-2025", 2106,           13741247.,        0.,     13741247.,   1.37e7, 0.,    0.,      0.,      0.,          0.,          0.,                0.,
    2012L, "CHN-1950-2025", 2633,           82000.,           82000., 0.,          0.,     0.,    1.46e5,  68158.,  0.,          0.,          0.,                0.,
    1984L, "LBR-1847-2025", 2595,           1207.,            0.,     3854.,       1.21e3, 0.,    0.,      4147.,   0.,          0.,          0.,                0.,
    1982L, "PAK-1971-2025", 2633,           86.5,             86.5,   0.,          0.,     0.,    8.75e1,  1.,      0.,          0.,          0.,                0.,
    1977L, "NGA-1961-2025", 2658,           2218.,            2218.,  0.,          0.,     0.,    2.22e3,  0.,      0.,          0.,          0.,                0.,
    1995L, "URY-1828-2025", 2671,           4312.,            0.,     2500.,       0.,     0.,    1.99e3,  178.,    4312.,       0.,          0.,                0.,
    1975L, "AUS-1901-2025", 677L,           2270.,            2270.,  2270.,       0.,     0.,    0.,      0.,      0.,          0.,          0.,                0.,
    1961L, "NZL-1840-2025", 2658,           6877.,            6877.,  2000.,       0.,     0.,    4.88e3,  0.,      0.,          0.,          0.,                0.,
    1961L, "VEN-1830-2025", 2620,           11177.,           11177., 0.,          0.,     0.,    1.12e4,  0.,      0.,          0.,          0.,                0.,
    1995L, "CUB-1800-2025", 2734,           71117.,           71117., 56724.,      0.,     0.,    1.48e4,  0.,      0.,          0.,          0.,                0.
  ) |>
    dplyr::mutate(unit = "tonnes", .after = "item_cbs_code") |>
    .add_reporting_polity_columns()
}

.example_create_n_prov_destiny <- function() {
  tibble::tribble(
    ~year, ~province_name, ~item, ~irrig_cat, ~box, ~origin, ~destiny, ~mg_n,
    1865, "Huesca", "Sugarbeet pulp", NA, "Cropland", "Outside", "livestock_mono", 4.52e-3,
    1929, "Tarragona", "Olives (including preserved)", "Irrigated", "Cropland", "Cropland", "export", 6.92e+1,
    1955, "Albacete", "Wheat and products", "Rainfed", NA, "Synthetic", "Cropland", 6.16e+2,
    1957, "Gipuzkoa", "Wheat and products", NA, "Cropland", "Outside", "population_food", 8.17e-1,
    1862, "Huesca", "Grapes and products (excl wine)", "Irrigated", "Cropland", "Cropland", "population_food", 8.451e-2,
    1862, "Huesca", "Grapes and products (excl wine)", "Irrigated", "Cropland", "Cropland", "population_food_inedible", 9.39e-3,
    1980, "Lleida", "Wheat and products", "Irrigated", NA, "Fixation", "Cropland", 1.71e+2,
    1863, "A_Coruna", "Millet and products", "Rainfed", NA, "Fixation", "Cropland", 9.95e-3,
    1987, "Lugo", "Tomatoes and products", "Irrigated", "Cropland", "Cropland", "livestock_mono", 1.29e-3,
    1950, "Castello", "Apples and products", "Irrigated", "Cropland", "Cropland", "livestock_mono", 1.96e-2,
    1988, "Zaragoza", "Grassland", NA, "semi_natural_agroecosystems", "semi_natural_agroecosystems", "livestock_rum", 1.32e+3
  )
}

.example_create_n_soil_inputs <- function() {
  tibble::tribble(
    ~year, ~province_name, ~item, ~irrig_cat, ~box, ~deposition, ~fixation, ~synthetic, ~manure, ~urban,
    1976, "Burgos", "Wheat and products", "Irrigated", "Cropland", 16.5, 13.0, 184., 2.04e+1, 0.509,
    1912, "Alicante", "Apples and products", "Irrigated", "Cropland", 0.0198, 0.159, 0.0132, 2.54e-2, 0.0208,
    1974, "Lleida", "Fallow", "Rainfed", "Cropland", 263., 151., 0., 0., 8.35,
    1947, "Caceres", "Fodder cereal and grass", "Rainfed", "Cropland", 27.5, 80.0, 0.0214, 1.17e+2, 3.20,
    1924, "Huesca", "Wheat and products", "Irrigated", "Cropland", 34.2, 157., 156., 5.14e+2, 6.80,
    1953, "Huesca", "Apples and products", "Rainfed", "Cropland", 0.441, 1.04, 3.35, 4.91e-1, 0.0419,
    1901, "Avila", "Cereals, Other", "Rainfed", "Cropland", 0.164, 0.729, 0.0448, 9.07e-2, 0.0386,
    1909, "Cordoba", "Beans", "Irrigated", "Cropland", 0.207, 4.86, 0.0818, 6.94e-1, 0.0605,
    1931, "Leon", "Pulses, Other and products", "Rainfed", "Cropland", 8.04, 148., 3.11, 1.37e+1, 2.06,
    1950, "Navarra", "Apples and products", "Irrigated", "Cropland", 0.806, 2.40, 1.34, 3.44e-1, 0.171
  )
}

.example_create_n_production <- function() {
  tibble::tribble(
    ~year, ~province_name, ~item, ~box, ~prod,
    1931, "Valencia", "Meat, Other", "Livestock", 36.5,
    1990, "Granada", "Nuts and products", "Cropland", 532.,
    1957, "Teruel", "Tomatoes and products", "Cropland", 9.19,
    1898, "Barcelona", "Brans", "Cropland", 0.518,
    1943, "Barcelona", "Urea", "Agro-industry", 1.66,
    1953, "Lleida", "Demersal Fish", "Fish", 0.,
    1904, "Salamanca", "Wheat and products", "Cropland", 1840.,
    2015, "Burgos", "Sweet potatoes", "Cropland", 0.00461,
    1988, "Zaragoza", "DDGS Barley", "Cropland", 619.,
    2014, "Soria", "Crustaceans", "Fish", 0.
  )
}

.example_calculate_nue_crops <- function() {
  tibble::tribble(
    ~year, ~province_name, ~item, ~box, ~nue,
    1937, "Tenerife", "Oranges, Mandarines", "Cropland", 97.3,
    1905, "Cantabria", "Apples and products", "Cropland", 59.8,
    2005, "Badajoz", "Firewood", "semi_natural_agroecosystems", 0.345,
    1968, "Murcia", "Millet and products", "Cropland", 746.,
    1943, "Gipuzkoa", "Hard Fibres, Other", "Cropland", 59.4,
    1954, "Malaga", "Firewood", "semi_natural_agroecosystems", 0.491,
    1973, "Lugo", "Tomatoes and products", "Cropland", 28.4,
    1953, "Almeria", "Lemons, Limes and products", "Cropland", 24.4,
    1860, "Lleida", "Pulses, Other and products", "Cropland", 68.3,
    2015, "Valencia", "Grapefruit and products", "Cropland", 6.39
  )
}

.ex_calc_nue_livestock <- function() {
  tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~item, ~prod_n, ~feed_n, ~excretion_n, ~nue, ~mass_balance,
    1921, "Lugo", "Horses", "Meat, Other", 7.28, 1078., 1158., 0.675, 1.08,
    1994, "Huelva", "Horses", "Offals, Edible", 0.921, 397., 423., 0.232, 1.07,
    2001, "Cuenca", "Goats", "Mutton & Goat Meat", 4.22, 347., 355., 1.22, 1.04,
    1876, "Avila", "Cattle_milk", "Milk - Excluding Butter", 40.4, 179., 147., 22.6, 1.05,
    1918, "Malaga", "Horses", "Meat, Other", 4.30, 635., 684., 0.678, 1.08,
    1902, "Madrid", "Cattle_meat", "Fats, Animals, Raw", 0., 654., 599., 0., 0.916,
    1926, "Zaragoza", "Sheep", "Hides and skins", 119., 8965., 8454., 1.33, 0.956,
    2017, "Badajoz", "Pigs", "Offals, Edible", 581., 21434., 15567., 2.71, 0.753,
    1928, "Leon", "Poultry", "Poultry Meat", 10.6, 177., 127., 6.00, 0.780,
    1861, "Girona", "Horses", "Meat, Other", 5.23, 842., 832., 0.621, 0.994
  )
}

.example_calculate_system_nue <- function() {
  tibble::tribble(
    ~year, ~province_name, ~total_prod, ~inputs, ~nue_system,
    1917, "Tarragona", 4740., 9924., 47.8,
    1989, "A_Coruna", 27403., 52128., 52.6,
    1967, "Tenerife", 2080., 11614., 17.9,
    2010, "Albacete", 18671., 70849., 26.4,
    1923, "Albacete", 8767., 19187., 45.7,
    1968, "Salamanca", 11821., 34294., 34.5,
    1932, "Palencia", 6206., 15537., 39.9,
    1944, "Almeria", 2538., 12783., 19.9,
    1911, "Avila", 4112., 16873., 24.4,
    1893, "Malaga", 3296., 13713., 24.0
  )
}

.example_create_n_nat_destiny <- function() {
  tibble::tribble(
    ~year, ~item, ~irrig_cat, ~box, ~origin, ~destiny, ~mg_n, ~province_name,
    1863, "Hard Fibres, Other", "Irrigated", NA, "Livestock", "Cropland", 52.1, "Spain",
    2012, "Nuts and products", "Irrigated", NA, "People", "Cropland", 212., "Spain",
    1955, "Pulses, Other and products", "Irrigated", "Cropland", "Cropland", "export", 502., "Spain",
    1976, "Sorghum and products", "Irrigated", "Cropland", "Cropland", "population_other_uses", 24.7, "Spain",
    1901, "Pulses, Other and products", "Irrigated", "Cropland", "Cropland", "livestock_mono", 35.4, "Spain",
    1922, "Nuts and products", "Rainfed", NA, "Fixation", "Cropland", 2481., "Spain",
    1993, "Oats", "Irrigated", NA, "People", "Cropland", 5.65, "Spain",
    1874, "Fodder mix", "Rainfed", "Cropland", "Cropland", "livestock_rum", 605., "Spain",
    1983, "Oranges, Mandarines", "Irrigated", NA, "Livestock", "Cropland", 5290., "Spain",
    1997, "Barley and products", "Rainfed", "Cropland", "Cropland", "livestock_rum", 17549., "Spain",
    # Every other row's destiny/origin is Cropland-only; these four add the
    # semi_natural_agroecosystems box on both sides (input and output) across
    # two years so geom_area() in plot_input_output(system =
    # "semi_natural_agroecosystems", example = TRUE) renders polygons without
    # single-observation warnings.
    1958, "Grasses, Other", NA, NA, "Fixation", "semi_natural_agroecosystems", 812., "Spain",
    1958, "Grasses, Other", NA, "semi_natural_agroecosystems", "semi_natural_agroecosystems", "livestock_rum", 1340., "Spain",
    1988, "Grasses, Other", NA, NA, "Fixation", "semi_natural_agroecosystems", 910., "Spain",
    1988, "Grasses, Other", NA, "semi_natural_agroecosystems", "semi_natural_agroecosystems", "livestock_rum", 1210., "Spain"
  )
}

# The two `fao_flag` values are not invented. Each is the flag the
# `faostat-production` pin carries on the row whose value this fixture holds:
# Comoros 1979 "Meat of sheep" Production 33 t and Argentina 2000 "Mangoes,
# guavas and mangosteens" Area harvested 236 ha are both `I` there. The other
# eight rows are `NA` because their values are not figures FAOSTAT published
# under a flag -- an LUH2 back-cast, a WHEP-computed yield, or a stock with no
# source at all (whep#1044).
.example_build_primary_prod <- function() {
  tibble::tribble(
    ~year, ~polity_code,       ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,    ~source,         ~fao_flag,
    1912,  "PAK-WP-1949-1971", "772",           772,            NA_character_,   "tonnes", 325.,      "LUH2_cropland", NA_character_,
    2012,  "JOR-1946-2025",    "982",           2848,           "976",           "t_head", 0.0268,    "FAOSTAT_prod",  NA_character_,
    1943,  "CHN-1950-2025",    "515",           2617,           NA_character_,   "t_ha",   0.600,     "LUH2_cropland", NA_character_,
    1979,  "COM-1975-2025",    "977",           2732,           "976",           "tonnes", 33.,       "FAOSTAT_prod",  "I",
    1910,  "MNG-1921-2025",    "1098",          2736,           "1096",          "t_LU",   0.00186,   "LUH2_agriland", NA_character_,
    1867,  "GIN-1958-2025",    "976",           976,            NA_character_,   "heads",  111941.,   NA_character_,   NA_character_,
    1939,  "BLX-1850-1999",    "157",           2537,           NA_character_,   "ha",     45921.,    "LUH2_cropland", NA_character_,
    1935,  "CHE-1800-2025",    "270",           2558,           NA_character_,   "ha",     4018.,     "LUH2_cropland", NA_character_,
    1937,  "ARG-1902-2025",    "772",           772,            NA_character_,   "ha",     785953.,   "LUH2_cropland", NA_character_,
    2000,  "ARG-1902-2025",    "571",           2625,           NA_character_,   "ha",     236.,      "FAOSTAT_prod",  "I"
  ) |>
    .add_reporting_polity_columns()
}

.example_build_commodity_bal <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,    ~source,           ~fao_flag,
    2010,  "LAO-1954-2025", 2731,           "import",          1.76e3,    "FAOSTAT_FBS_New", NA_character_,
    1981,  "TUN-1881-2025", 2734,           "domestic_supply", 4.10e4,    "FAOSTAT_FBS_Old", NA_character_,
    1906,  "ESP-1800-2025", 2655,           "processing",      6.35e4,    "historical_fill", NA_character_,
    1899,  "GNB-1886-1974", 2744,           "food",            7.26e1,    "historical_fill", NA_character_,
    2018,  "CRI-1800-2025", 2562,           "domestic_supply", 1.20e5,    "FAOSTAT_FBS_New", NA_character_,
    1871,  "AUS-1901-2025", 2746,           "stock_variation", -7.28e-12, NA_character_,     NA_character_,
    1938,  "UGA-1926-1962", 2848,           "production",      1.51e5,    "historical_fill", NA_character_,
    1924,  "AUT-1919-2025", 2557,           "production",      1.61e2,    "historical_fill", NA_character_,
    1928,  "HKG-1898-2025", 2625,           "domestic_supply", 1.85e4,    NA_character_,     NA_character_,
    1879,  "VEN-1830-2025", 2547,           "seed",            3.83e-8,   "historical_fill", NA_character_
  ) |>
    .add_reporting_polity_columns()
}

.example_build_proc_coefs <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_to_process, ~value_to_process, ~item_cbs_code_processed, ~initial_conversion_factor, ~initial_value_processed, ~conversion_factor_scaling, ~final_conversion_factor, ~final_value_processed,
    2012,  "NLD-1830-2025", 2570,                      3000.,             2598,                     0.163,                      489.,                     0.0542,                     0.00883,                  26.5,
    1968,  "POL-1945-2025", 2537,                      14230000.,         2544,                     0.0320,                     455762.,                  1.19,                       0.0380,                   540700.,
    2015,  "NLD-1830-2025", 2558,                      462000.,           2574,                     0.412,                      190460.,                  0.845,                      0.348,                    161000.,
    1885,  "F248-1947-1991", 2807,                     0.138,             2657,                     0.0824,                     0.0114,                   0.213,                      0.0175,                   0.00243,
    1896,  "VCT-1833-2025", 2544,                      116.,              2543,                     0.0822,                     9.57,                     1.16,                       0.0954,                   11.1,
    1873,  "FIN-1944-2025", 2514,                      354.,              2598,                     0.169,                      59.7,                     3.09,                       0.522,                    185.,
    1987,  "DEU-1949-1990", 2537,                      25142000.,         2659,                     0.00386,                    97129.,                   0.750,                      0.00290,                  72852.,
    2007,  "BOL-1938-2025", 2615,                      1044.,             2657,                     0.00841,                    8.78,                     0.415,                      0.00349,                  3.64,
    1969,  "F51-1947-1993", 2537,                      5589000.,          2542,                     0.119,                      667851.,                  1.07,                       0.128,                    716000.,
    1984,  "PHL-1800-2025", 2513,                      104400.,           2659,                     0.0240,                     2501.,                    0.0575,                     0.00138,                  144.
  ) |>
    .add_reporting_polity_columns()
}

.example_build_detailed_trade <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~element,
    ~item_cbs_code, ~unit,    ~value,  ~country_share,
    2010L, "DZA-1962-2025", "IND-1949-2025",      "import",
    2511L,          "tonnes", 125000., 0.35,
    2010L, "DZA-1962-2025", "DEU-1990-2025",      "import",
    2511L,          "tonnes", 89000.,  0.25,
    2015L, "IND-1949-2025", "DZA-1962-2025",      "export",
    2536L,          "tonnes", 45000.,  0.18,
    2015L, "IND-1949-2025", "DEU-1990-2025",      "export",
    2536L,          "tonnes", 72000.,  0.29,
    2018L, "DEU-1990-2025", "DZA-1962-2025",      "import",
    2807L,          "tonnes", 310000., 0.42,
    2018L, "DEU-1990-2025", "IND-1949-2025",      "import",
    2807L,          "tonnes", 150000., 0.20,
    2005L, "DZA-1962-2025", "DEU-1990-2025",      "export",
    2555L,          "tonnes", 63000.,  0.55,
    2005L, "DZA-1962-2025", "IND-1949-2025",      "export",
    2555L,          "tonnes", 28000.,  0.24,
    2012L, "IND-1949-2025", "DZA-1962-2025",      "import",
    2570L,          "tonnes", 98000.,  0.31,
    2012L, "IND-1949-2025", "DEU-1990-2025",      "import",
    2570L,          "tonnes", 54000.,  0.17
  ) |>
    add_item_cbs_name(name_column = "item_cbs") |>
    dplyr::relocate(item_cbs, .before = item_cbs_code) |>
    .add_trade_polity_columns() |>
    dplyr::mutate(
      method_unbacked_quantity = "drop",
      method_head_units = "convert",
      method_time_coverage = NA_character_
    )
}

.example_build_trade_prices <- function() {
  tibble::tribble(
    ~year, ~item_trade, ~item_code_trade, ~element,
    ~kdollars, ~tonnes, ~price,
    2010L, "Wheat", 15L, "export", 3.5e7, 1.2e8, 0.292,
    2010L, "Wheat", 15L, "import", 3.8e7, 1.3e8, 0.292,
    2015L, "Rice", 31L, "export", 1.9e7, 4.5e7, 0.422,
    2015L, "Rice", 31L, "import", 2.0e7, 4.7e7, 0.426,
    2010L, "Maize", 56L, "export", 2.8e7, 1.1e8, 0.255,
    2010L, "Maize", 56L, "import", 3.0e7, 1.2e8, 0.250,
    2018L, "Soybeans", 236L, "export", 5.2e7, 1.5e8, 0.347,
    2018L, "Soybeans", 236L, "import", 5.5e7, 1.6e8, 0.344,
    2015L, "Sugar", 162L, "export", 1.1e7, 5.5e7, 0.200,
    2015L, "Sugar", 162L, "import", 1.2e7, 5.8e7, 0.207
  )
}

.example_build_primary_prices <- function() {
  tibble::tribble(
    ~year, ~item_prod_code, ~price,
    2010L, "15", 0.292,
    2015L, "15", 0.210,
    2010L, "56", 0.255,
    2015L, "56", 0.185,
    2010L, "236", 0.410,
    2015L, "236", 0.347,
    2010L, "31", 0.395,
    2015L, "31", 0.422,
    2018L, "406", 0.330,
    2018L, "486", 0.180
  )
}

.example_build_cbs_prices <- function() {
  tibble::tribble(
    ~year, ~element, ~item_cbs_code, ~price,
    2010L, "export", 2511L, 0.292,
    2010L, "import", 2511L, 0.295,
    2015L, "export", 2807L, 0.422,
    2015L, "import", 2807L, 0.426,
    2010L, "export", 2536L, 0.255,
    2010L, "import", 2536L, 0.250,
    2018L, "export", 2555L, 0.347,
    2018L, "import", 2555L, 0.344,
    2015L, "export", 2105L, 0.029,
    2015L, "import", 2105L, 0.030
  )
}

.example_feed_demand <- function() {
  tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2000L, "ESP", "prov_a", "cattle", 2514L, "cereals", "high_quality", 100, TRUE,
    2000L, "ESP", "prov_a", "cattle", 2555L, "grass", "grass", 50, TRUE,
    2000L, "ESP", "prov_b", "pigs", 2514L, "cereals", "high_quality", 30, TRUE
  )
}

.example_feed_avail <- function() {
  tibble::tribble(
    ~year, ~sub_territory, ~item_cbs_code, ~feed_group, ~feed_quality,
    ~avail_dm_t, ~feed_scale,
    2000L, "prov_a", 2514L, "cereals", "high_quality", 80, "national",
    2000L, "prov_a", 2555L, "grass", "grass", 40, "provincial",
    2000L, "prov_b", 2514L, "cereals", "high_quality", 100, "national",
    2000L, "prov_b", 2555L, "grass", "grass", 60, "provincial"
  )
}

.example_crop_land_extension <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u, ~method_land,
    2000L, "CAN-1949-2025", 2511L,          17562678,  "cropland_apportion",
    2000L, "CAN-1949-2025", 2514L,          2159391,   "cropland_apportion",
    2000L, "CAN-1949-2025", 2516L,          3206883,   "cropland_apportion",
    2000L, "CAN-1949-2025", 2555L,          7782531,   "cropland_apportion",
    2000L, "IND-1949-2025", 2511L,          27345112,  "cropland_apportion",
    2000L, "IND-1949-2025", 2513L,          9810455,   "cropland_apportion",
    2000L, "IND-1949-2025", 2531L,          1204599,   "cropland_apportion",
    2000L, "IND-1949-2025", 2555L,          7218004,   "cropland_apportion",
    2000L, "JPN-1952-2025", 2511L,          1188233,   "cropland_apportion",
    2000L, "JPN-1952-2025", 2805L,          1503221,   "cropland_apportion"
  ) |>
    .add_reporting_polity_columns()
}

# afsetools parity fixtures were removed: afsetools::load_general_data() reads
# Codes_coefs.xlsx via openxlsx (segfaults intermittently on R 4.5.x) and is not
# a CI dependency, so the live parity test is not run. See test_redistribute_feed.R.

# Three 0.5-degree cells around Madrid (Spain, `ESP-1800-2025`).
.example_local_intake <- function(format = c("cbs", "redistribute")) {
  format <- rlang::arg_match(format)
  if (format == "redistribute") {
    return(
      tibble::tribble(
        ~year, ~polity_code,    ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group,  ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand, ~method_feed_eligibility, ~method_grass_shortage,
        2000L, "ESP-1800-2025", "ESP-1800-2025", "-3.75_40.25",  "Cattle_milk",       NA_integer_,    "grass",      "grass",       250,          250,          1.0,             "6_grassland_unlimited", NA_integer_,     "-3.75_40.25",       TRUE,          "feed_table",             "drop",
        2000L, "ESP-1800-2025", "ESP-1800-2025", "-3.75_40.25",  "Cattle_milk",       2591L,          "Oilcakes",   "high_quality", 10,          10,           1.0,             "3_feed_quality_sub",    NA_integer_,     NA_character_,       FALSE,         "feed_table",             "drop",
        2000L, "ESP-1800-2025", "ESP-1800-2025", "-3.25_40.25",  "Cattle_meat",       NA_integer_,    "grass",      "grass",       180,          180,          1.0,             "6_grassland_unlimited", NA_integer_,     "-3.25_40.25",       TRUE,          "feed_table",             "drop",
        2000L, "ESP-1800-2025", "ESP-1800-2025", "-3.25_40.75",  "Pigs",              2591L,          "Oilcakes",   "high_quality", 20,          20,           1.0,             "3_feed_quality_sub",    NA_integer_,     NA_character_,       FALSE,         "feed_table",             "drop"
      ) |>
        .add_reporting_polity_columns()
    )
  }
  tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~live_anim_code, ~item_cbs_code,
    ~feed_type,   ~supply, ~intake, ~intake_dry_matter, ~loss, ~loss_share, ~method_grass_shortage,
    2000L, "ESP-1800-2025", "-3.75_40.25",  960L,            3000L,
    "grass",      1250,    1250,    250,                0,     0,           "drop",
    2000L, "ESP-1800-2025", "-3.75_40.25",  960L,            2591L,
    "crops",      11,      11,      10,                 0,     0,           "drop",
    2000L, "ESP-1800-2025", "-3.25_40.25",  961L,            3000L,
    "grass",      900,     900,     180,                0,     0,           "drop",
    2000L, "ESP-1800-2025", "-3.25_40.25",  976L,            3500L,
    "scavenging", 0,       0,       0,                  0,     0,           "drop",
    2000L, "ESP-1800-2025", "-3.25_40.75",  1049L,           2591L,
    "crops",      22,      22,      20,                 0,     0,           "drop"
  ) |>
    .add_reporting_polity_columns()
}

.example_build_feed_demand <- function(by = "category") {
  if (by == "feed_type") {
    return(tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code,
      ~feed_group,   ~feed_quality,  ~demand_dm_t, ~fixed_demand,
      2000L, "DEU-1990-2025", NA_character_,  "Cattle_milk",       NA_integer_,
      NA_character_, "grass",        1800000,      TRUE,
      2000L, "DEU-1990-2025", NA_character_,  "Cattle_milk",       NA_integer_,
      NA_character_, "high_quality", 2800000,      FALSE,
      2000L, "DEU-1990-2025", NA_character_,  "Cattle_milk",       NA_integer_,
      NA_character_, "residues",     1200000,      FALSE,
      2000L, "DEU-1990-2025", NA_character_,  "Pigs",              NA_integer_,
      NA_character_, "high_quality", 7400000,      FALSE,
      2000L, "DEU-1990-2025", NA_character_,  "Pigs",              NA_integer_,
      NA_character_, "scavenging",   1300000,      FALSE
    ))
  }
  tibble::tribble(
    ~year, ~polity_code,    ~livestock_category, ~demand_dm_t, ~method_demand,
    2000L, "DEU-1990-2025", "Cattle_milk",       5.8e6,        "ipcc_tier2_energy",
    2000L, "DEU-1990-2025", "Cattle_meat",       9.4e6,        "ipcc_tier2_energy",
    2000L, "DEU-1990-2025", "Sheep",             1.1e6,        "ipcc_tier2_energy",
    2000L, "DEU-1990-2025", "Goats",             2.0e5,        "ipcc_tier2_energy",
    2000L, "DEU-1990-2025", "Pigs",              8.7e6,        "bouwman_fcr",
    2000L, "DEU-1990-2025", "Poultry",           3.9e6,        "bouwman_fcr",
    2000L, "DEU-1990-2025", "Horses",            1.5e5,        "krausmann_per_head",
    2000L, "DEU-1990-2025", "Other",             3.0e4,        "krausmann_per_head"
  ) |>
    .add_reporting_polity_columns()
}

.ex_land_balance_footprint <- function() {
  tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,    ~method,
    "AUS-1901-2025", 3000L,          328899491, "land_balance",
    "CHN-1950-2025", 3000L,          391524410, "land_balance",
    "IDN-2002-2025", 2615L,          109730,    "land_balance",
    "KEN-1963-2025", 772L,           962,       "land_balance",
    "LSO-1966-2025", 2520L,          3865,      "land_balance",
    "LTU-1991-2025", 2617L,          6491,      "land_balance",
    "MUS-1800-2025", 2613L,          40.6,      "land_balance",
    "QAT-1800-2025", 2514L,          5009,      "land_balance",
    "KNA-1800-2025", 2535L,          1.83,      "land_balance",
    "VEN-1830-2025", 2537L,          1304,      "land_balance"
  )
}

# Gridded water-balance fixture. Constructed so that, for every row, the 4-term
# identity water_input_mm == aet_mm + runoff_mm + drainage_mm +
# soil_water_change_mm holds exactly (and aet_mm == aet_blue_mm + aet_green_mm),
# and the additive identity water_input_mm == prec_mm + irrig_mm holds exactly,
# letting both the closure and prec/irrig-split tests pass. drainage_mm =
# water_input - aet - runoff - soil_water_change for each row. blue/green
# consumptive water mirror the blue/green AET (the per-CFT inputs are absent in
# the fixture); cft_nir_mm is NA (no net-irrigation-requirement input).
# method_water carries the default cft_native blue/green label. Each cell's
# polity_code matches the country grid owner (whep#686): Germany, Brazil,
# Kenya, Spain.
.example_water_balance <- function() {
  label <- paste0(
    "aet:components|drain:seepage|runoff:total_minus_seepage|",
    "bg:cft_native"
  )
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~water_input_mm, ~prec_mm, ~irrig_mm,
    ~pet_mm, ~aet_mm, ~aet_blue_mm, ~aet_green_mm, ~blue_consump_mm,
    ~green_consump_mm, ~cft_nir_mm, ~drainage_mm, ~runoff_mm,
    ~soil_water_change_mm, ~method_water, ~polity_frac, ~cell_area_ha,
    9.25, 47.75, "DEU-1990-2025", 2000L, 1200, 950, 250, NA, 800, 200, 600, 200, 600, NA,
    300, 50, 50, label, 1, 30100,
    9.75, 47.75, "DEU-1990-2025", 2000L, 1100, 880, 220, NA, 760, 180, 580, 180, 580, NA,
    260, 40, 40, label, 1, 30100,
    -55.25, -12.25, "BRA-1909-2025", 2000L, 1800, 1300, 500, NA, 1300, 400, 900, 400, 900,
    NA, 400, 80, 20, label, 1, 33500,
    -55.75, -12.25, "BRA-1909-2025", 2000L, 1750, 1270, 480, NA, 1260, 380, 880, 380, 880,
    NA, 400, 70, 20, label, 1, 33500,
    35.75, -1.25, "KEN-1963-2025", 2000L, 900, 720, 180, NA, 650, 150, 500, 150, 500, NA,
    170, 30, 50, label, 1, 30900,
    35.25, -1.25, "KEN-1963-2025", 2000L, 950, 760, 190, NA, 690, 160, 530, 160, 530, NA,
    190, 30, 40, label, 1, 30900,
    -3.75, 40.25, "ESP-1800-2025", 2000L, 600, 500, 100, NA, 420, 80, 340, 80, 340, NA,
    130, 20, 30, label, 1, 27500,
    -3.25, 40.25, "ESP-1800-2025", 2000L, 650, 540, 110, NA, 460, 90, 370, 90, 370, NA,
    140, 20, 30, label, 1, 27500
  )
}

# Monthly SOC climate-driver fixture (one cell, three months). Temperature and
# topsoil soil-water saturation drive the SOC decomposition modifiers; clay is a
# soil-texture covariate. precip_mm and pet_mm (monthly) drive the Century
# modifier; water_minus_pet_mm is the monthly RothC/HSOC surplus (here
# precip_mm - pet_mm, irrigation zero); water_balance_mm is the annual sum of
# that surplus (-10 + 5 + 20 = 15), repeated on every month for the AMG modifier.
# theta/t_field/t_wilt/porosity drive the ICBM moisture response: t_field, t_wilt
# and porosity are the loam-class references (0.29/0.14/0.43) and theta is the
# monthly volumetric water content swc_topsoil * porosity. The cell's polity_code
# matches the country grid owner (whep#686): Germany.
.example_soc_climate_drivers <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~month, ~temp_c, ~swc_topsoil, ~precip_mm,
    ~pet_mm, ~water_minus_pet_mm, ~water_balance_mm, ~clay_pct, ~theta,
    ~t_field, ~t_wilt, ~porosity, ~method_water_input,
    9.25, 47.75, "DEU-1990-2025", 2000L, 1L, 1.2, 0.62, 45, 55, -10, 15, 18, 0.2666,
    0.29, 0.14, 0.43, "lpjml_prec_irrig",
    9.25, 47.75, "DEU-1990-2025", 2000L, 2L, 3.4, 0.58, 50, 45, 5, 15, 18, 0.2494,
    0.29, 0.14, 0.43, "lpjml_prec_irrig",
    9.25, 47.75, "DEU-1990-2025", 2000L, 3L, 7.8, 0.51, 60, 40, 20, 15, 18, 0.2193,
    0.29, 0.14, 0.43, "lpjml_prec_irrig"
  ) |>
    .add_reporting_polity_columns()
}

# SOC dynamics selector output (ICBM model, six years x two pools) in the
# uniform long schema: the young and old pool stocks, the year's total repeated
# on each pool row, and the method_soc stamp naming the model that ran.
.example_soc_dynamics <- function() {
  tibble::tribble(
    ~year, ~pool, ~stock_mgc_ha, ~soc_total, ~method_soc,
    0L, "y", 2.748751, 50.000000, "icbm",
    0L, "o", 47.251249, 50.000000, "icbm",
    1L, "y", 2.611771, 49.854975, "icbm",
    1L, "o", 47.243204, 49.854975, "icbm",
    2L, "y", 2.550222, 49.775657, "icbm",
    2L, "o", 47.225435, 49.775657, "icbm",
    3L, "y", 2.522566, 49.725947, "icbm",
    3L, "o", 47.203381, 49.725947, "icbm",
    4L, "y", 2.510140, 49.689628, "icbm",
    4L, "o", 47.179488, 49.689628, "icbm",
    5L, "y", 2.504556, 49.659408, "icbm",
    5L, "o", 47.154852, 49.659408, "icbm"
  )
}

# Historical gridded SOC balance fixture (one cell, two land-use classes, three
# years). Generated from a real build_carbon_balance(model = "hsoc") run: each
# class starts at its own equilibrium density, so both sit still with a zero net
# rate until 2001, when Cropland shrinks and NonCropland grows. The transfer
# (luc_transfer_mgc_ha) sums to zero across the cell, and NonCropland -- having
# absorbed carbon at Cropland's richer density -- then relaxes back toward its
# own equilibrium, which is what makes its rate and son_change non-zero.
.example_carbon_balance <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~land_use, ~year, ~area_ha, ~stock_mgc_ha,
    ~mineralization_mgc_ha, ~c_input_mgc_ha, ~luc_transfer_mgc_ha,
    ~rate_mgc_ha, ~son_change_kgn_ha, ~method_soc, ~method_soc_init,
    0.250000, 0.250000, "ARM-1991-2025", "Cropland", 2000L, 60.000000, 43.077946,
    2.500000, 2.500000, 0.000000, 0.000000, 0.000000, "hsoc", "own_equilibrium",
    0.250000, 0.250000, "ARM-1991-2025", "NonCropland", 2000L, 40.000000, 25.712848,
    1.500000, 1.500000, 0.000000, 0.000000, 0.000000, "hsoc", "own_equilibrium",
    0.250000, 0.250000, "ARM-1991-2025", "Cropland", 2001L, 50.000000, 43.077946,
    2.500000, 2.500000, -8.615589, 0.000000, 0.000000, "hsoc",
    "own_equilibrium",
    0.250000, 0.250000, "ARM-1991-2025", "NonCropland", 2001L, 50.000000, 29.185868,
    1.702604, 1.500000, 8.615589, -0.202604, 18.418557, "hsoc",
    "own_equilibrium",
    0.250000, 0.250000, "ARM-1991-2025", "Cropland", 2002L, 50.000000, 43.077946,
    2.500000, 2.500000, 0.000000, 0.000000, 0.000000, "hsoc", "own_equilibrium",
    0.250000, 0.250000, "ARM-1991-2025", "NonCropland", 2002L, 50.000000, 28.983264,
    1.690785, 1.500000, 0.000000, -0.190785, 17.344081, "hsoc",
    "own_equilibrium"
  ) |>
    dplyr::mutate(
      method_class_water = "cell",
      # No class vanishes in the toy, so the mass is exactly density x area.
      luc_transfer_mgc = luc_transfer_mgc_ha * area_ha,
      .after = "luc_transfer_mgc_ha"
    ) |>
    .add_reporting_polity_columns()
}

# Toy fixture for read_cru_climate (sampled from a real CRU 4.09 tmp read,
# degrees Celsius, year 2000).
.example_cru_climate <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~value, ~var,
    22.75, -31.25, 2000L, 7L, 8.6, "tmp",
    49.25, -14.25, 2000L, 1L, 20.8, "tmp",
    109.75, 1.25, 2000L, 1L, 26.2, "tmp",
    57.25, 25.75, 2000L, 1L, 20.7, "tmp",
    -1.75, 27.25, 2000L, 1L, 12.7, "tmp",
    68.25, 27.25, 2000L, 1L, 16.2, "tmp",
    -92.75, 38.75, 2000L, 1L, -0.1, "tmp",
    42.25, 58.75, 2000L, 7L, 19.0, "tmp",
    18.75, 66.25, 2000L, 7L, 13.0, "tmp",
    80.75, 72.75, 2000L, 7L, 5.6, "tmp"
  )
}

# Gridded LUH2 land-use-class fixture: three 0.5-degree cells, one year, the
# four carbon-balance classes. Sampled from a real
# read_luh2_landuse(resolution = "grid", years = 2015) run on the LUH2-GCB2022
# states and the polycell support, so it shows what the schema really looks
# like: cell (9.25, 47.75) is a BORDER cell, shared between Germany (79) and
# Switzerland (211), whose two polycells carry the SAME `fraction` -- LUH2's
# share of the whole cell -- and different `area_ha`, each class's share of that
# cell's LUH2 land spread over its own polycell's measured land.
.example_luh2_landuse <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~fraction, ~area_ha,  ~method_land_area,
    -3.25, 40.25, "ESP-1800-2025", 2015L, "cropland",  0.4717921, 111305.54, "polycell_land",
    -3.25, 40.25, "ESP-1800-2025", 2015L, "grassland", 0.2671119, 63017.22,  "polycell_land",
    -3.25, 40.25, "ESP-1800-2025", 2015L, "natural",   0.2285400, 53917.33,  "polycell_land",
    -3.25, 40.25, "ESP-1800-2025", 2015L, "urban",     0.0325560, 7680.63,   "polycell_land",
    9.25,  47.75, "DEU-1990-2025", 2015L, "cropland",  0.2331222, 33737.83,  "polycell_land",
    9.25,  47.75, "DEU-1990-2025", 2015L, "grassland", 0.2005688, 29026.65,  "polycell_land",
    9.25,  47.75, "DEU-1990-2025", 2015L, "natural",   0.3654755, 52892.21,  "polycell_land",
    9.25,  47.75, "DEU-1990-2025", 2015L, "urban",     0.0498313, 7211.67,   "polycell_land",
    9.25,  47.75, "CHE-1800-2025", 2015L, "cropland",  0.2331222, 14178.27,  "polycell_land",
    9.25,  47.75, "CHE-1800-2025", 2015L, "grassland", 0.2005688, 12198.40,  "polycell_land",
    9.25,  47.75, "CHE-1800-2025", 2015L, "natural",   0.3654755, 22227.86,  "polycell_land",
    9.25,  47.75, "CHE-1800-2025", 2015L, "urban",     0.0498313, 3030.69,   "polycell_land",
    35.25, -1.25, "KEN-1963-2025", 2015L, "cropland",  0.1634304, 50505.91,  "polycell_land",
    35.25, -1.25, "KEN-1963-2025", 2015L, "grassland", 0.4838348, 149522.47, "polycell_land",
    35.25, -1.25, "KEN-1963-2025", 2015L, "natural",   0.3527347, 109007.80, "polycell_land",
    35.25, -1.25, "KEN-1963-2025", 2015L, "urban",     0.0000000, 0.00,      "polycell_land"
  ) |>
    .add_reporting_polity_columns()
}

# Per-PFT annual LPJmL NPP fixture: two 0.5-degree cells, one year, a handful
# of PFT bands (one natural tree, one natural grass, the two managed
# grasslands). Values are per-PFT-stand gC/m2/yr. Mirrors read_lpjml_npp()
# output. Sampled from the real pft_npp.nc (year 2000, indicative magnitudes).
.example_lpjml_npp <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft, ~value,
    26.25, 35.25, 2000L, 3L, "temperate needleleaved evergreen tree", 48.6,
    26.25, 35.25, 2000L, 9L, "Tropical C4 grass", 325.0,
    26.25, 35.25, 2000L, 10L, "Temperate C3 grass", 66.9,
    26.25, 35.25, 2000L, 25L, "rainfed grassland", 496.0,
    -64.25, -35.75, 2000L, 3L, "temperate needleleaved evergreen tree", 699.0,
    -64.25, -35.75, 2000L, 10L, "Temperate C3 grass", 96.2,
    -64.25, -35.75, 2000L, 25L, "rainfed grassland", 910.0,
    -74.75, -52.25, 2000L, 10L, "Temperate C3 grass", 279.0,
    -74.75, -52.25, 2000L, 25L, "rainfed grassland", 325.0,
    -74.75, -52.25, 2000L, 41L, "irrigated grassland", 0.0
  )
}

# LPJmL rainfed and irrigated crop yield fixture: six cells, one year, four
# items. Yields are harvested carbon per m2 of each regime's own stand
# (gC/m2/yr); NA where the regime has no stand in the cell. Mirrors
# read_lpjml_regime_yield() output. Sampled from the real
# global_1750-2023_spinup_300_our_inputs_lpjml611_preindustrial_v2 run at
# 2010 (values rounded to two decimals).
.example_lpjml_regime_yield <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~item_prod_code, ~item_cbs_code, ~lpjml_crop,
    ~yield_rainfed, ~yield_irrigated, ~method_regime_yield,
    80.75, 21.75, 2010L, 56L, 2514L, "maize",
    85.47, 84.82, "lpjml_band_harvest",
    -93.75, 33.25, 2010L, 15L, 2511L, "temperate cereals",
    282.72, 400.58, "lpjml_band_harvest",
    113.25, 35.25, 2010L, 236L, 2555L, "oil crops soybean",
    11.20, 85.79, "lpjml_band_harvest",
    106.75, 39.25, 2010L, 27L, 2807L, "rice",
    70.82, 70.82, "lpjml_band_harvest",
    -100.25, 36.25, 2010L, 15L, 2511L, "temperate cereals",
    147.86, NA, "lpjml_band_harvest",
    69.25, 23.75, 2010L, 15L, 2511L, "temperate cereals",
    15.49, NA, "lpjml_band_harvest"
  )
}

# build_regime_yield_ratio() fixture: ten 2010 cell-crops sampled from a real
# run (gridded land use of the spatialization pins, SPAM2010 v2.0, the
# faostat-fertilizer-nutrients and faostat-landuse pins, and the LPJmL 6.1.1
# run of read_lpjml_regime_yield()), each in a cell its country owns alone in
# the `spatialize-country-grid` pin. They show each stamp: a missing 2010 N
# value (Somalia seed cotton), an anchor floor (China oil palm on the global
# SPAM `oilp` ratio of 0.89), a level cap (Mexico rapeseed, SPAM 12.9), good
# years that shrink the excess (Spain maize, Thailand sesame) and LPJmL
# spatial and temporal anomalies.
.example_regime_yield_ratio <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_prod_code, ~year, ~ratio_spam, ~ratio_anchor,
    ~ratio_level, ~ratio_spatial, ~ratio_long_term, ~ratio_temporal,
    ~ratio_anomaly, ~ratio_unbounded, ~spam_crop_used, ~method_ratio_anchor,
    ~method_ratio_trend, ~method_ratio_n_2010, ~method_ratio_cropland,
    ~method_dominance, ~method_ratio_spatial, ~method_ratio_temporal,
    ~method_regime_yield,
    44.25, 40.75, "ARM-1991-2025", 15L, 2010L, 2.04114, 2.04114, 2.04114, 0.790811, 1.82335,
    0.866441, 0.685191, 1.71338, "whea", "spam_country", "faostat", "own",
    "own", "not_applicable", "lpjml", "lpjml", "none",
    133.25, 34.75, "JPN-1952-2025", 15L, 2010L, 1.47077, 1.47077, 1.47077, 0.8531, 1.40162,
    0.978875, 0.835079, 1.39313, "whea", "spam_country", "faostat", "own",
    "own", "not_applicable", "lpjml", "lpjml", "none",
    108.75, 30.25, "CHN-1950-2025", 27L, 2010L, 1.40231, 1.40231, 1.40231, 1.07851, 1.4339,
    1.00398, 1.0828, 1.43562, "rice", "spam_country", "faostat", "own", "own",
    "not_applicable", "lpjml", "lpjml", "none",
    0.75, 41.75, "ESP-1800-2025", 56L, 2010L, 1.51748, 1.51748, 1.51748, 0.89204, 1.46162,
    0.577519, 0.51517, 1.26659, "maiz", "spam_global", "faostat", "own", "own",
    "not_applicable", "lpjml", "lpjml", "none",
    116.25, 32.75, "CHN-1950-2025", 254L, 2010L, 0.891805, 1, 1, 0.803664, 1, 0.793528,
    0.63773, 1, "oilp", "spam_global", "faostat", "own", "own",
    "not_applicable", "lpjml", "lpjml", "anchor_floor",
    -100.75, 21.75, "MEX-1848-2025", 270L, 2010L, 12.8699, 12.8699, 12.8699, 2.02428, 10,
    0.813501, 1.64675, 8.32151, "rape", "spam_country", "faostat", "own", "own",
    "not_applicable", "lpjml", "lpjml", "level_cap",
    102.75, 15.25, "THA-1909-2025", 289L, 2010L, 1.0266, 1.0266, 1.0266, 0.854807, 1.02274,
    1.00089, 0.855569, 1.02276, "sesa", "spam_global", "faostat", "own", "own",
    "not_applicable", "lpjml", "lpjml", "none",
    42.25, 0.25, "SOM-1960-2025", 328L, 2010L, 2.27919, 2.27919, NA, 1, NA, 1, 1, NA,
    "cott", "spam_country", "no_n_2010", "none", "none", "not_applicable",
    "no_cell_normal", "no_cell_ratio", "none",
    103.75, 26.25, "CHN-1950-2025", 603L, 2010L, 1.31215, 1.31215, 1.31215, 1, 1.31215, 1,
    1, 1.31215, "trof", "spam_global", "faostat", "own", "own",
    "not_applicable", "no_cell_normal", "no_cell_ratio", "none",
    6.25, 7.25, "NGA-1961-2025", 723L, 2010L, 1.98677, 1.98677, 1.98677, 1, 1.98677, 1, 1,
    1.98677, "rest", "spam_country", "faostat", "own", "own", "not_applicable",
    "no_cell_normal", "no_cell_ratio", "none"
  ) |>
    .add_reporting_polity_columns()
}

# SPAM2010 v2.0 harvested area, production and yield fixture: six pixels
# (Russia, Afghanistan, USA, India, Mali, Gambia), one crop each, both
# technologies (12 rows). Mirrors read_spam_yields() output. Sampled from
# the real spam2010v2r0_global_{harv_area,prod,yield}.csv.zip download
# (doi:10.7910/DVN/PRFF8V), values as published. Two pairs are legitimately
# all-zero on one technology (USA on both; Russia and Afghanistan on
# rainfed only) -- SPAM's overwhelmingly common case, not a parsing gap.
.example_spam_yields <- function() {
  tibble::tribble(
    ~cell5m, ~lon, ~lat, ~iso3, ~name_cntr, ~name_adm1, ~name_adm2,
    ~alloc_key, ~spam_crop, ~technology, ~harvested_area_ha, ~production_t,
    ~yield_kg_ha, ~vintage, ~method_spam_source,
    1652909L, 42.458333, 58.125000, "RUS", "Russian Federation",
    "Kostromskaya Oblast", "Administrative unit not availa", 3832670L,
    "ocer", "I", 10.3, 18.3, 1772.7, "2010", "cache",
    1652909L, 42.458333, 58.125000, "RUS", "Russian Federation",
    "Kostromskaya Oblast", "Administrative unit not availa", 3832670L,
    "ocer", "R", 0, 0, 0, "2010", "cache",
    2737530L, 67.541667, 37.208333, "AFG", "Afghanistan", "Balkh",
    "Kaldar", 6342971L, "vege", "I", 35.4, 318.9, 9006.9, "2010", "cache",
    2737530L, 67.541667, 37.208333, "AFG", "Afghanistan", "Balkh",
    "Kaldar", 6342971L, "vege", "R", 0, 0, 0, "2010", "cache",
    2968820L, -98.291667, 32.708333, "USA", "United States Of America",
    "Texas", "Palo Pinto", 6880981L, "ocer", "I", 0, 0, 0, "2010", "cache",
    2968820L, -98.291667, 32.708333, "USA", "United States Of America",
    "Texas", "Palo Pinto", 6880981L, "ocer", "R", 0, 0, 0, "2010", "cache",
    3342453L, 77.791667, 25.541667, "IND", "India", "Madhya Pradesh",
    "Shivpuri", 7743094L, "opul", "I", 15.8, 9.3, 590.6, "2010", "cache",
    3342453L, 77.791667, 25.541667, "IND", "India", "Madhya Pradesh",
    "Shivpuri", 7743094L, "opul", "R", 15.0, 7.8, 520.0, "2010", "cache",
    3851276L, -0.291667, 15.708333, "MLI", "Mali", "Gao", "Gao", 8922157L,
    "rice", "I", 0, 0, 0, "2010", "cache",
    3851276L, -0.291667, 15.708333, "MLI", "Mali", "Gao", "Gao", 8922157L,
    "rice", "R", 25.5, 27.4, 1074.5, "2010", "cache",
    3967747L, -14.375000, 13.458333, "GMB", "Gambia", "Upper River",
    "Sandu", 9191988L, "sorg", "I", 0, 0, 0, "2010", "cache",
    3967747L, -14.375000, 13.458333, "GMB", "Gambia", "Upper River",
    "Sandu", 9191988L, "sorg", "R", 614.2, 604.1, 983.6, "2010", "cache"
  )
}

# Grassland + natural soil carbon input fixture: two cells, one year, the two
# carbon-balance classes. c_input_mgc_ha_yr is (NPP - harvest) in MgC/ha/yr
# (grassland also adds grazing excreta); humified_fraction is the weed value for
# grassland and the woody value for natural. Mirrors
# build_grass_natural_carbon_inputs() output at "grid" resolution. `area_code`
# is the FAOSTAT area code the cell grid assigns to each cell: 84 (Greece) for
# the Crete cell and 9 (Argentina) for the pampas cell. Their ISO-3166 numeric
# codes (300, 32) do not belong in this column -- 300 resolves to no polity at
# all and 32 is FAOSTAT's code for Cameroon.
# nolint start: object_length_linter.
.example_grass_natural_carbon_inputs <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~land_use,
    ~c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input,
    ~method_excreta_area, ~method_grazed_area,
    26.25, 35.25, "GRC-1947-2025", 2000L, "grassland",
    4.631947, 0.1153467, "lpjml_npp_minus_harvest",
    "luh2_grassland", "luh2_grassland",
    26.25, 35.25, "GRC-1947-2025", 2000L, "natural",
    5.089049, 0.2955049, "lpjml_litterfall",
    "luh2_grassland", "luh2_grassland",
    -64.25, -35.75, "ARG-1902-2025", 2000L, "grassland",
    8.740661, 0.1153467, "lpjml_npp_minus_harvest",
    "luh2_grassland", "luh2_grassland",
    -64.25, -35.75, "ARG-1902-2025", 2000L, "natural",
    8.989904, 0.3168902, "lpjml_litterfall",
    "luh2_grassland", "luh2_grassland"
  ) |>
    .add_reporting_polity_columns()
}
# nolint end

# Per-land-use-class carbon inputs mirroring build_carbon_inputs() output at
# "grid" resolution: the cropland class (aggregated from per-crop inputs) plus
# the grassland and natural classes, keyed (lon, lat, polity_code, year,
# land_use) with c_input_mgc_ha_yr and the carbon-weighted humified_fraction.
.example_carbon_inputs <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~land_use,
    ~c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input,
    ~method_unspatialized,
    0.25, 0.25, "ARM-1991-2025", 2000L, "cropland", 2.75, 0.1818182, "humified_weighted",
    "fodder_pattern",
    0.25, 0.25, "ARM-1991-2025", 2000L, "grassland", 4.0, 0.1153467,
    "lpjml_npp_minus_harvest", NA,
    0.25, 0.25, "ARM-1991-2025", 2000L, "natural", 6.0, 0.325,
    "lpjml_litterfall", NA
  ) |>
    .add_reporting_polity_columns()
}

.ex_grazing_feed_footprint <- function() {
  tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~value,    ~method,
    "AUS-1901-2025", 2848L,          184625300, "grazing_feed_allocation",
    "AUS-1901-2025", 2731L,          71204900,  "grazing_feed_allocation",
    "CHN-1950-2025", 2731L,          38950100,  "grazing_feed_allocation",
    "CAN-1949-2025", 2848L,          24310700,  "grazing_feed_allocation",
    "CAN-1949-2025", 2732L,          9875400,   "grazing_feed_allocation",
    "IND-1949-2025", 2731L,          6420300,   "grazing_feed_allocation",
    "DEU-1990-2025", 2848L,          3155800,   "grazing_feed_allocation",
    "QAT-1800-2025", 2735L,          812600,    "grazing_feed_allocation",
    "LSO-1966-2025", 2740L,          49120,     "grazing_feed_allocation",
    "MUS-1800-2025", 2732L,          18430,     "grazing_feed_allocation"
  )
}

.example_create_grafs_plot_df <- function() {
  tibble::tribble(
    ~province, ~year, ~label, ~data, ~align, ~arrowColor,
    "Huesca", 2000, "{ARAiN}", "12.34", "R", "",
    "Huesca", 2000, "{CROPS_TO_LIVESTOCK}", "45.6", "L", "",
    "Huesca", 2000, "{POPULATIONM}", "0.22", "L", "",
    "Huesca", 2000, "{PROVINCE_NAME}", "Huesca", "L", "",
    "Huesca", 2000, "{WIDTH_MAX}", "1500", "L", "",
    "Huesca", 2000, "{YEAR}", "2000", "L", "",
    "Lleida", 2000, "{ARArN}", "8.9", "R", "",
    "Lleida", 2000, "{LVSTCKTOTN}", "3.21", "L", "",
    "Spain", 2000, "{CRPLNDTOTN}", "120.5", "R", "",
    "Spain", 2000, "{POPULATIONM}", "40.1", "L", ""
  )
}

.example_decomp_cropland <- function() {
  tibble::tribble(
    ~period, ~period_years, ~factor_label, ~component_type, ~additive, ~multiplicative, ~multiplicative_log,
    "1860-1861",       1, "Size", "factor", 1004.17,  1.0064,  0.0064,
    "1860-1861",       1, "Intensity", "factor", -171.365,  0.9989, -0.0011,
    "1860-1861",       1, "Inefficiency", "factor", -17200.1,  0.8969, -0.1088,
    "1860-1861",       1, "Cropland N surplus", "target", -16367.3,  0.9016, -0.1035,
    "1861-1862",       1, "Size", "factor", 1082.17,  1.0063,  0.0063,
    "1861-1862",       1, "Intensity", "factor", 13085.2,  1.0788,  0.0758,
    "1861-1862",       1, "Inefficiency", "factor", 32978.6,  1.2106,  0.1911,
    "1861-1862",       1, "Cropland N surplus", "target",   47146,  1.3142,  0.2732
  )
}

.example_decomp_seminat <- function() {
  tibble::tribble(
    ~period, ~period_years, ~factor_label, ~component_type, ~additive, ~multiplicative, ~multiplicative_log,
    "1860-1861",       1, "Size", "factor", -287.436,  0.9969, -0.0032,
    "1860-1861",       1, "Intensity", "factor", -3264.71,  0.9648, -0.0358,
    "1860-1861",       1, "Inefficiency", "factor", -10384.2,  0.8924, -0.1138,
    "1860-1861",       1, "Semi-natural N surplus", "target", -13936.4,  0.8583, -0.1528,
    "1861-1862",       1, "Size", "factor", -400.827,  0.9969, -0.0031,
    "1861-1862",       1, "Intensity", "factor", 30173.8,  1.2667,  0.2364,
    "1861-1862",       1, "Inefficiency", "factor", 69339.4,  1.7216,  0.5432,
    "1861-1862",       1, "Semi-natural N surplus", "target", 99112.4,  2.1738,  0.7765
  )
}

.example_decomp_manure <- function() {
  tibble::tribble(
    ~period, ~period_years, ~factor_label, ~component_type, ~additive, ~multiplicative, ~multiplicative_log,
    "1860-1861",       1, "Herd size", "factor",       0,       1,       0,
    "1860-1861",       1, "Feed intensity", "factor",  1.7821,       1,       0,
    "1860-1861",       1, "Excreted feed fraction", "factor", 16.7154,  1.0003,  0.0003,
    "1860-1861",       1, "Management loss fraction", "factor", 56.3402,   1.001,   0.001,
    "1860-1861",       1, "Manure management loss", "target", 74.8377,  1.0014,  0.0014,
    "1861-1862",       1, "Herd size", "factor",       0,       1,       0,
    "1861-1862",       1, "Feed intensity", "factor", 80.0949,  1.0015,  0.0015,
    "1861-1862",       1, "Excreted feed fraction", "factor", -25.0364,  0.9995, -0.0005,
    "1861-1862",       1, "Management loss fraction", "factor", -126.289,  0.9977, -0.0023,
    "1861-1862",       1, "Manure management loss", "target", -71.2302,  0.9987, -0.0013
  )
}

.example_decomp_urban <- function() {
  tibble::tribble(
    ~period, ~period_years, ~factor_label, ~component_type, ~additive, ~multiplicative, ~multiplicative_log,
    "1860-1861",       1, "Population", "factor",  392.95,  1.0037,  0.0037,
    "1860-1861",       1, "Per-capita excretion", "factor", -388.044,  0.9963, -0.0037,
    "1860-1861",       1, "Non-recycled fraction", "factor", -17.5196,  0.9998, -0.0002,
    "1860-1861",       1, "Urban N loss", "target", -12.6135,  0.9999, -0.0001,
    "1861-1862",       1, "Population", "factor", 391.454,  1.0037,  0.0037,
    "1861-1862",       1, "Per-capita excretion", "factor", -386.549,  0.9964, -0.0036,
    "1861-1862",       1, "Non-recycled fraction", "factor", -17.4596,  0.9998, -0.0002,
    "1861-1862",       1, "Urban N loss", "target", -12.5543,  0.9999, -0.0001
  )
}

.example_decomp_terr <- function() {
  list(
    detail = tibble::tribble(
      ~period, ~factor_label, ~component_type, ~additive, ~compartment, ~mechanism, ~t0,
      "1860-1861", "Size", "factor", 1004.17, "cropland", "Size",    1860,
      "1860-1861", "Intensity", "factor", -171.365, "cropland", "Intensification",    1860,
      "1860-1861", "Inefficiency", "factor", -17200.1, "cropland", "Inefficiency",    1860,
      "1860-1861", "Cropland N surplus", "target", -16367.3, "cropland", "Total",    1860,
      "1861-1862", "Size", "factor", 1082.17, "cropland", "Size",    1861,
      "1861-1862", "Intensity", "factor", 13085.2, "cropland", "Intensification",    1861,
      "1861-1862", "Inefficiency", "factor", 32978.6, "cropland", "Inefficiency",    1861,
      "1861-1862", "Cropland N surplus", "target",   47146, "cropland", "Total",    1861,
      "1860-1861", "Size", "factor", -287.436, "semi_natural", "Size",    1860,
      "1860-1861", "Intensity", "factor", -3264.71, "semi_natural", "Intensification",    1860
    ),
    by_compartment = tibble::tribble(
      ~t0, ~compartment, ~contribution_mgn, ~cumulative_mgn,
         1860, "cropland", -16367.3, -16367.3,
         1860, "semi_natural", -13936.4, -13936.4,
         1860, "manure", 74.8377, 74.8377,
         1860, "urban", -12.6135, -12.6135,
         1861, "cropland",   47146, 30778.7,
         1861, "semi_natural", 99112.4,   85176,
         1861, "manure", -71.2302,  3.6075,
         1861, "urban", -12.5543, -25.1678
    ),
    by_mechanism = tibble::tribble(
      ~t0, ~mechanism, ~contribution_mgn, ~cumulative_mgn,
         1860, "Size",  721.64,  721.64,
         1860, "Intensification", -3434.29, -3434.29,
         1860, "Inefficiency", -27528.8, -27528.8,
         1861, "Size", 686.249, 1407.89,
         1861, "Intensification", 43339.1, 39904.8,
         1861, "Inefficiency",  102149, 74620.4
    )
  )
}

.example_decomp_terr_periods <- function() {
  list(
    detail = tibble::tribble(
      ~period, ~factor_label, ~component_type, ~additive, ~compartment, ~mechanism,
      "1860-1920", "Size", "factor", 33252.6, "cropland", "Size",
      "1860-1920", "Intensity", "factor", 16267.7, "cropland", "Intensification",
      "1860-1920", "Inefficiency", "factor", -53899.3, "cropland", "Inefficiency",
      "1860-1920", "Cropland N surplus", "target", -4379.08, "cropland", "Total",
      "1860-1920", "Size", "factor", -15149.5, "semi_natural", "Size",
      "1860-1920", "Intensity", "factor",  9235.5, "semi_natural", "Intensification",
      "1860-1920", "Inefficiency", "factor", 53368.2, "semi_natural", "Inefficiency",
      "1860-1920", "Semi-natural N surplus", "target", 47454.1, "semi_natural", "Total"
    ),
    by_compartment = tibble::tribble(
      ~period, ~compartment, ~contribution_mgn, ~period_years, ~contribution_per_yr_mgn,
            1, "cropland", -4379.08,      60, -72.9846,
            2, "cropland",  395464,      40,  9886.6,
            1, "semi_natural", 47454.1,      60, 790.903,
            2, "semi_natural",  163739,      40, 4093.48,
            1, "manure", -1648.74,      60, -27.4789,
            2, "manure", 33042.9,      40, 826.073,
            1, "urban", 62451.4,      60, 1040.86,
            2, "urban",   33567,      40, 839.176
    ),
    by_mechanism = tibble::tribble(
      ~period, ~mechanism, ~contribution_mgn, ~period_years, ~contribution_per_yr_mgn,
            1, "Size", 80495.6,      60, 1341.59,
            1, "Intensification", 25861.2,      60, 431.021,
            1, "Inefficiency", -2600.95,      60, -43.3492,
            2, "Size", 39875.3,      40, 996.884,
            2, "Intensification",  364865,      40, 9121.62,
            2, "Inefficiency",  221223,      40, 5530.57
    )
  )
}

.example_decomp_spec_cov <- function() {
  list(
    cropland_province = tibble::tribble(
      ~year, ~covariance,
         1900, -0.0009,
         1950, -0.0031,
         2000, -0.0152
    ),
    cropland_destiny = tibble::tribble(
      ~year, ~covariance,
         1900,  0.0026,
         1950,  0.0002,
         2000, -0.0178
    ),
    livestock_species = tibble::tribble(
      ~year, ~covariance,
         1900, -0.0007,
         1950, -0.0006,
         2000, -0.0041
    )
  )
}

.example_decomp_cl_conn <- function() {
  list(
    by_province = tibble::tribble(
      ~year, ~province_name, ~self_sufficiency, ~recycling_ratio,
         2000, "A_Coruna",  0.4829,  0.3742,
         2000, "Albacete",  0.6437,  0.0821,
         2000, "Alicante",  0.3179,    0.07
    ),
    national = tibble::tribble(
      ~year, ~self_sufficiency, ~recycling_ratio,
         1900,  0.7726,  0.2523,
         1950,  0.7636,  0.3825,
         2000,   0.465,  0.2254
    )
  )
}

.example_finn_indicator <- function() {
  tibble::tribble(
    ~year, ~province_name, ~finn_index,
       1900, "A_Coruna",  0.0942,
       1900, "Albacete",  0.0765,
       1900, "Alicante",  0.0476,
       1900, "Almeria",   0.115,
       1900, "Araba",  0.1124,
       1900, "Asturias",  0.1368,
       1900, "Avila",  0.1938,
       1900, "Badajoz",  0.1127
  )
}


.example_decomp_destiny <- function() {
  tibble::tribble(
    ~year, ~destiny_grp, ~output_mg, ~share,
       1960, "exported", 54087.1,  0.1548,
       1960, "feed",  188775,  0.5404,
       1960, "domestic_food",  101884,  0.2917,
       1960, "non_food", 4554.32,   0.013,
       2000, "feed",  426311,  0.5564,
       2000, "domestic_food",  119629,  0.1561,
       2000, "exported",  205771,  0.2686,
       2000, "non_food", 14475.5,  0.0189
  )
}

.example_trade_flows_raw <- function() {
  tibble::tribble(
    ~year, ~item, ~source, ~category, ~flow, ~value_n,
       1930, "Nuts and products", "FAO (raw)", "Crop", "Export", 824.538,
       1931, "Nuts and products", "FAO (raw)", "Crop", "Export", 966.218,
       1932, "Nuts and products", "FAO (raw)", "Crop", "Export", 849.856,
       1933, "Nuts and products", "FAO (raw)", "Crop", "Export", 927.754,
       1934, "Nuts and products", "FAO (raw)", "Crop", "Export", 1049.56,
       1935, "Nuts and products", "FAO (raw)", "Crop", "Export", 1312.26,
       1904, "Barley and products", "FAO (raw)", "Crop", "Import",  584.41,
       1905, "Barley and products", "FAO (raw)", "Crop", "Import", 1227.82
  )
}

.example_nat_trade <- function() {
  tibble::tribble(
    ~year, ~item, ~net_prov, ~net_fao, ~diff_net,
       2000, "Barley and products", 56942.7,  2175.4, 54767.3,
       2000, "Beans", -1235.75, -1459.2, 223.451,
       2000, "Bovine Meat", 1601.15,  1568.8, 32.3528,
       2000, "Cassava and products", -1672.78, -1738.01, 65.2269,
       2000, "Cereals, Other", 1634.53, -176.255, 1810.78,
       2000, "Coffee and products",   -2009, -2328.2, 319.204
  )
}

.example_nat_trade_raw <- function() {
  tibble::tribble(
    ~year, ~item, ~net_fao, ~net_prov, ~diff_net,
       1930, "Nuts and products", 820.371, -19777.4, -20597.8,
       1931, "Nuts and products",  963.93, -19818.1,  -20782,
       1932, "Nuts and products", 849.632, -19843.9, -20693.6,
       1933, "Nuts and products", 927.024,  -18580,  -19507,
       1934, "Nuts and products", 1048.54, -17606.1, -18654.6,
       1935, "Nuts and products",  1311.6, -18917.9, -20229.5
  )
}

.example_critical_n <- function() {
  tibble::tribble(
    ~lon, ~lat, ~value,
    -0.75, 51.75, 9,
    -0.25, 51.75, 84,
    0.25, 51.75, 12,
    -0.75, 51.25, 120,
    -0.25, 51.25, 47,
    0.25, 51.25, 63
  )
}

# Four cells of the Schulte-Uebbing et al. (2022) archive's 2010 Input_files
# (Zenodo doi:10.5281/zenodo.6395016), as .critn_read_inputs() returns them,
# rounded to six significant digits: arable land only (India), arable land
# with extensive grassland (USA), arable land with intensive grassland
# (China) and intensive grassland only (Western Europe). Run through
# calculate_critical_n(), they reach every rule: an environmental threshold,
# the non-agricultural floor and the yield-potential cut-off.
.example_critical_n_inputs <- function() {
  tibble::tibble(
    cell_id = c(89786L, 61368L, 59642L, 61591L),
    lon = c(72.75, -96.25, 120.75, 15.25),
    lat = c(27.75, 47.25, 48.75, 47.25),
    area_total_ha = c(274200, 210316, 204288, 210316),
    area_arable_ha = c(45604.3, 49086.4, 28095, 0),
    area_intensive_ha = c(0, 0, 118959, 59438.1),
    area_extensive_ha = c(0, 2997.87, 0, 0),
    area_natural_ha = c(228596, 158232, 57234.3, 150878),
    biome = c(16L, 12L, 10L, 12L),
    image_region = c(18L, 2L, 20L, 11L),
    runoff_l = c(2664790000, 120163000000, 467349000000, 1069320000000),
    fertilizer_net_arable_kg = c(4508190, 2500680, 3340920, 0),
    fertilizer_net_grass_kg = c(0, 0, 0, 896432),
    manure_net_arable_kg = c(788521, 1167740, 367744, 0),
    manure_net_intensive_kg = c(0, 0, 1674720, 3821920),
    manure_net_extensive_kg = c(0, 297675, 0, 0),
    nh3_fertilizer_arable_kg = c(1092290, 256617, 387930, 0),
    nh3_fertilizer_intensive_kg = c(0, 0, 0, 49204.5),
    nh3_fertilizer_extensive_kg = c(0, 0, 0, 0),
    nh3_spreading_arable_kg = c(158038, 233480, 36408, 0),
    nh3_spreading_intensive_kg = c(0, 0, 2844.12, 269293),
    nh3_spreading_extensive_kg = c(0, 66364.2, 0, 0),
    nh3_grazing_intensive_kg = c(0, 0, 197319, 213038),
    nh3_grazing_extensive_kg = c(0, 10695.2, 0, 0),
    nh3_storage_kg = c(191682, 461704, 189442, 459987),
    deposition_kg = c(2593710, 1644710, 1207620, 3410680),
    fixation_arable_kg = c(228022, 2421170, 684146, 0.415817),
    fixation_intensive_kg = c(0, 0, 594794, 297191),
    fixation_extensive_kg = c(0, 14989.4, 0, 0),
    fixation_natural_kg = c(1102830, 1036100, 89612.3, 916355),
    uptake_arable_kg = c(2545950, 5113530, 2098860, 0),
    uptake_intensive_kg = c(0, 0, 2080900, 4185610),
    uptake_extensive_kg = c(0, 235275, 0, 0),
    surface_runoff_ag_kg = c(13666.2, 43534.2, 365922, 204315),
    surface_runoff_natural_kg = c(0, 1879.37, 3631.64, 52317.8),
    leaching_ag_kg = c(864734, 853014, 1495280, 518478),
    leaching_natural_kg = c(0, 387870, 125560, 899268),
    groundwater_ag_kg = c(0, 653062, 1138490, 466509),
    groundwater_natural_kg = c(0, 296951, 95600.1, 809131),
    groundwater_recent_ag = c(0.000461625, 0.0271388, 0.108666, 0.241506),
    groundwater_recent_natural = c(0.000461625, 0.0271388, 0.108666, 0.241506),
    erosion_ag_kg = c(6197.16, 89285.9, 345584, 83771.6),
    erosion_natural_kg = c(668.69, 6148.44, 11482.2, 57408.1),
    wastewater_kg = c(0, 0, 0, 483317),
    allochthonous_kg = c(531.493, 8.16156, 22.3819, 0),
    aquaculture_kg = c(0, 0, 0, 5650.56),
    deposition_water_kg = c(321.869, 786.276, 476.68, 14978.6)
  )
}

# Five cells run through the real build_critical_n_binding(): one per single
# binding threshold and two with all three surfaces equal, one of each source
# rule. The yield-potential-cap cell exceeds no threshold (negative
# exceedances); the non-agricultural-floor cell exceeds all three. The
# supplied "mi" surface equals the minimum everywhere except the groundwater
# cell, where it is lower: the undetermined mismatch found in 1,540 of the
# 28,881 deposited "all" cells.
.example_critical_n_binding <- function() {
  cells <- tibble::tribble(
    ~lon, ~lat, ~de, ~gw, ~sw, ~mi, ~exc,
    0.25, 0.25,  12,  40,  35,  12,    6,
    0.75, 0.25,  60,  18,  25,  15,   -4,
    0.25, 0.75,  50,  45, -20, -20,   30,
    0.75, 0.75,  90,  90,  90,  90,  -35,
    1.25, 0.75,   4,   4,   4,   4,   22
  )
  thresholds <- c("de", "gw", "sw", "mi")
  critical <- purrr::map(
    rlang::set_names(thresholds),
    \(threshold) {
      .example_binding_layer(cells, threshold, "critical_n_surplus", threshold)
    }
  )
  exceedance <- purrr::map(
    rlang::set_names(thresholds[1:3]),
    \(threshold) .example_binding_layer(cells, threshold, "exceedance", "exc")
  )
  build_critical_n_binding(critical, exceedance, land_use = "ara")
}

.example_binding_layer <- function(cells, threshold, var, column) {
  dplyr::transmute(
    cells,
    lon = .data$lon,
    lat = .data$lat,
    value = .data[[column]],
    critical_var = .env$var,
    critical_threshold = .env$threshold,
    critical_land_use = "ara"
  )
}

# A small build_nitrogen_balance()-shaped fixture (8 crop-cell-year rows, two
# cells, a nitrogen deficit and a zero-surplus row included) constructed so the
# harvest-removal surplus is exactly checkable. burnt_residue_n_t varies but
# does not enter the surplus.
.example_n_surplus_balance <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~n_input_std_t, ~prod_n_t, ~used_residue_n_t, ~grazed_weeds_n_t, ~burnt_residue_n_t, ~n_balance_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      50,             20,        5,                 0,                 3,                  22,
    0.25, 0.25, "ARM-1991-2025", 2513L,          2010L, 50,       10,             8,         1,                 0,                 1,                  0,
    0.25, 0.25, "ARM-1991-2025", 2555L,          2010L, 40,       4,              6,         0,                 0,                 0,                  -2,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 200,      120,            40,        10,                8,                 5,                  55,
    0.75, 0.25, "ARM-1991-2025", 2513L,          2010L, 80,       30,             12,        3,                 0,                 2,                  12,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2011L, 100,      60,             25,        5,                 2,                 4,                  20,
    0.75, 0.25, "ARM-1991-2025", 3000L,          2010L, 300,      15,             5,         0,                 10,                0,                  -3,
    0.25, 0.25, "ARM-1991-2025", 2555L,          2011L, 20,       8,              3,         1,                 0,                 1,                  3
  )
}

.example_n_surplus <- function() {
  calculate_n_surplus(.example_n_surplus_balance())
}

# A shared 2x2-cell surplus + critical pair, run through the real
# build_n_boundary_exceedance() at grid resolution (surplus metric), spanning a
# crop above the critical value and one below it.
.example_n_boundary_exceedance <- function() {
  surplus <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~n_input_std_t, ~surplus_kgn_ha,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      12,             80,
    0.25, 0.25, "ARM-1991-2025", 2513L,          2010L, 50,       4,              30,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 200,      30,             90,
    0.25, 0.75, "ARM-1991-2025", 2511L,          2010L, 40,       6,              60,
    0.75, 0.75, "ARM-1991-2025", 2555L,          2010L, 10,       3,              150
  )
  critical <- tibble::tribble(
    ~lon, ~lat, ~value, ~source_area_ha, ~image_region,
    0.25, 0.25, 50, 100, 11L,
    0.75, 0.25, 120, 100, 11L,
    0.25, 0.75, 40, 100, 11L,
    0.75, 0.75, 100, 100, 11L
  ) |>
    dplyr::mutate(
      critical_var = "critical_n_surplus",
      critical_land_use = "all",
      critical_threshold = "mi",
      critical_year = 2010L
    )
  build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = "all",
    resolution = "grid",
    metric = "surplus",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    grassland_split = "none"
  )
}

# A shared-border-cell fixture run through the real
# build_n_boundary_exceedance() (grid, negative critical surpluses clamped) and
# then build_n_boundary_country(): cell (0.25, 0.25) is shared by Armenia and
# Afghanistan and exceeds its allowance, cell (0.75, 0.25) is a deficit cell
# that Armenia cannot use to offset it, and cell (0.25, 0.75) lies within its
# allowance.
.example_n_boundary_country <- function() {
  surplus <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~n_input_std_t, ~surplus_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 60,       20,             12,
    0.25, 0.25, "AFG-1919-2025", 2511L,          2010L, 40,       10,             8,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      6,              -4,
    0.25, 0.75, "AFG-1919-2025", 2513L,          2010L, 500,      40,             30
  )
  critical <- tibble::tribble(
    ~lon, ~lat, ~value, ~source_area_ha, ~image_region,
    0.25, 0.25, 100, 100, 11L,
    0.75, 0.25, 100, 100, 11L,
    0.25, 0.75, 100, 500, 11L
  ) |>
    dplyr::mutate(
      critical_var = "critical_n_surplus",
      critical_land_use = "all",
      critical_threshold = "mi",
      critical_year = 2010L
    )
  grid <- build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = "all",
    resolution = "grid",
    metric = "surplus",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    grassland_split = "none",
    negative_critical = "clamp"
  )
  ag_land <- tibble::tribble(
    ~polity_code,    ~year, ~area_ha,
    "ARM-1991-2025", 2010L, 160,
    "AFG-1919-2025", 2010L, 540
  )
  build_n_boundary_country(grid, surplus, ag_land)
}

# The embodied-nitrogen trade footprint fixture (fp_all + fp_food). Produced by
# tracing the exceedance category of a minimal 2-region x 2-item scenario through
# build_sjos_n_footprint(): area 1 exports part of its item-10 nitrogen to area
# 2's food demand (the single traded flow), everything else is consumed
# domestically. Total fp_all embodied N (175 t) equals the extension total; the
# food subset drops area 1's item-20 other-uses flow (20 t).
.ex_build_sjos_n_footprint <- function() {
  fp_all <- tibble::tribble(
    ~year, ~origin_area, ~origin_item, ~target_area, ~target_item, ~target_fd,
    ~origin, ~impact_u, ~item_cbs_code, ~category,
    2000L, 1L, 10L, 1L, 10L, "food",
    "Domestic consumption", 60, 10L, "exceedance",
    2000L, 1L, 20L, 1L, 20L, "other_uses",
    "Domestic consumption", 20, 20L, "exceedance",
    2000L, 1L, 10L, 2L, 10L, "food",
    "Traded", 40, 10L, "exceedance",
    2000L, 2L, 10L, 2L, 10L, "food",
    "Domestic consumption", 40, 10L, "exceedance",
    2000L, 2L, 20L, 2L, 20L, "food",
    "Domestic consumption", 15, 20L, "exceedance"
  )
  fp_food <- tibble::tribble(
    ~year, ~origin_area, ~origin_item, ~target_area, ~target_item, ~target_fd,
    ~origin, ~impact_u, ~item_cbs_code, ~category,
    2000L, 1L, 10L, 1L, 10L, "food",
    "Domestic consumption", 60, 10L, "exceedance",
    2000L, 1L, 10L, 2L, 10L, "food",
    "Traded", 40, 10L, "exceedance",
    2000L, 2L, 10L, 2L, 10L, "food",
    "Domestic consumption", 40, 10L, "exceedance",
    2000L, 2L, 20L, 2L, 20L, "food",
    "Domestic consumption", 15, 20L, "exceedance"
  )
  list(fp_all = fp_all, fp_food = fp_food)
}

.example_n_pathway_exceedance <- function() {
  balance <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      3.0,      5.0,
    0.25, 0.25, "ARM-1991-2025", 2513L,          2010L, 50,       0.5,      0.8,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 200,      8.0,      4.0,
    0.25, 0.75, "ARM-1991-2025", 2555L,          2010L, 40,       1.2,      3.0
  )
  critical_loads <- list(
    crit_nh3_emission = tibble::tribble(
      ~lon, ~lat, ~value,
      0.25, 0.25, 20,
      0.75, 0.25, 25,
      0.25, 0.75, 15
    ) |>
      dplyr::mutate(critical_var = "crit_nh3_emission"),
    crit_leaching_gw = tibble::tribble(
      ~lon, ~lat, ~value,
      0.25, 0.25, 30,
      0.75, 0.25, 40,
      0.25, 0.75, 50
    ) |>
      dplyr::mutate(critical_var = "crit_leaching_gw"),
    crit_load_sw = tibble::tribble(
      ~lon, ~lat, ~value,
      0.25, 0.25, 40,
      0.75, 0.25, 20,
      0.25, 0.75, 60
    ) |>
      dplyr::mutate(critical_var = "crit_load_sw")
  )
  build_n_pathway_exceedance(
    balance = balance,
    critical_loads = critical_loads,
    nh3_source = "soil",
    resolution = "grid"
  )
}

# Per-capita food-supply fixture (whep_native path, default "edible_portion"
# protein basis). Taken from a real build_food_supply() run on this input set,
# so it can be regenerated by pasting it back in:
#
#   coefs <- tibble::tribble(
#     ~Name_biomass, ~N_kgN_kgFM, ~Product_kgN_kgDM, ~Product_kgDM_kgFM,
#     ~Edible_portion, ~GE_product_edible_portion_MJ_kgFM, ~GE_product_MJ_kgFM,
#     "Wheat",  0.019,    0.020, 0.87, 1.00, 13.0,     14.0,
#     "Potato", NA_real_, 0.014, 0.21, 0.85, NA_real_,  3.5
#   )
#   items <- tibble::tribble(
#     ~item_cbs_code, ~Name_biomass, 2511L, "Wheat", 2531L, "Potato"
#   )
#   cbs <- tibble::tribble(
#     ~year, ~area_code, ~item_cbs_code, ~food_t,
#     2010L, 10L, 2511L, 1200, 2010L, 10L, 2531L, 800,
#     2010L, 32L, 2511L,  400,
#     2011L, 10L, 2511L, 1000, 2011L, 10L, 2531L, 600
#   )
#   pop <- tibble::tribble(
#     ~year, ~area_code, ~population,
#     2010L, 10L, 10000, 2010L, 32L, 5000, 2011L, 10L, 10200
#   )
#
# Wheat exercises the N_kgN_kgFM branch with no inedible fraction; Potato the
# product-nitrogen fallback scaled by an Edible_portion below 1, and the
# energy coalesce from edible to whole product.
.example_build_food_supply <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day, ~energy_kcal_cap_day,
    ~population, ~food_item_count, ~food_balance_source,
    ~fbs_protein_density_share, ~method_food_supply, ~method_protein_basis,
    ~method_basket,
    2010L, "AUS-1901-2025", 42.4643835616,      1204.850834228,
    10000,       2L,               "unknown",
    NA_real_,                   "whep_native",       "edible_portion",
    "fao_composition",
    2010L, "CMR-1961-2025", 26.0273972603,      681.002645433,
    5000,        1L,               "unknown",
    NA_real_,                   "whep_native",       "edible_portion",
    "fao_composition",
    2011L, "AUS-1901-2025", 34.4134434596,      969.375937598,
    10200,       2L,               "unknown",
    NA_real_,                   "whep_native",       "edible_portion",
    "fao_composition"
  ) |>
    .add_reporting_polity_columns()
}

# Real 2010 faostat-fbs-new implied protein densities (g protein per kg food)
# sampled directly from build_fbs_protein_density(years = 2010L) (#1593).
.example_fbs_protein_density <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_g_kg_fm, ~fbs_density_source,
    2010L, "ESP-1800-2025", 2511L,          80.6,             "FAOSTAT FBS new",
    2010L, "GTM-1821-2025", 2514L,          71.5,             "FAOSTAT FBS new",
    2010L, "MEX-1848-2025", 2514L,          62.5,             "FAOSTAT FBS new",
    2010L, "MWI-1964-2025", 2514L,          65.7,             "FAOSTAT FBS new",
    2010L, "USA-1959-2025", 2514L,          46.4,             "FAOSTAT FBS new"
  ) |>
    .add_reporting_polity_columns()
}

# The single coherent input set that drives build_sjos_nitrogen(example = TRUE)
# end to end. Two countries (1, 2), one year (2010), four 0.5-degree cells and
# three crops, laid out so every module join is non-empty and consistent: the
# balance grid keys match the critical and critical-load cells; the balance
# country/year keys match the commodity-balance food, population and
# nitrogen-input keys; and the biomass_coefs / items_full bridge covers every
# food item. The surplus, ammonia and nitrate values put some crop-cells above
# and some below their critical value so the exceedance, pathway and
# classification tables each carry both outcomes. Populations and input masses
# are world-country scale so the per-capita boundary and nourishment scores land
# in a sensible range. A single named list, one entry per injected module input.
.sjos_n_example_data <- function() {
  list(
    balance = .sjos_n_balance_fixture(),
    critical = .sjos_n_critical_fixture(),
    critical_loads = .sjos_n_crit_loads_fixture(),
    cbs_food = .sjos_n_cbs_food_fixture(),
    population = .sjos_n_pop_fixture(),
    population_age = .sjos_n_pop_age_fixture(),
    habitual_cv = .sjos_n_habitual_cv_fixture(),
    n_inputs = .sjos_n_inputs_fixture(),
    biomass_coefs = .sjos_n_coefs_fixture(),
    items_full = .sjos_n_items_fixture(),
    ag_land = .sjos_n_ag_land_fixture()
  )
}

# Agricultural land support at the balance cells, read only when the driver is
# asked for its country table (build_sjos_nitrogen(country_table = TRUE)).
.sjos_n_ag_land_fixture <- function() {
  tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_cbs_code, ~year, ~land_use,  ~area_ha,
    0.25,  0.25, "ARM-1991-2025", 2511L,          2010L, "cropland", 100,
    0.25,  0.25, "ARM-1991-2025", 2513L,          2010L, "cropland", 50,
    0.75,  0.25, "ARM-1991-2025", 2511L,          2010L, "cropland", 200,
    0.75,  0.25, "ARM-1991-2025", 2555L,          2010L, "cropland", 40,
    10.25, 5.25, "AFG-1919-2025", 2511L,          2010L, "cropland", 80,
    10.25, 5.25, "AFG-1919-2025", 2513L,          2010L, "cropland", 60,
    10.75, 5.25, "AFG-1919-2025", 2555L,          2010L, "cropland", 20
  )
}

# Gridded nitrogen-balance fixture carrying both the surplus terms (net input
# and the harvested-nitrogen exports) and the pathway losses (ammonia, nitrate),
# so the one balance feeds calculate_n_surplus() and build_n_pathway_exceedance()
# alike.
.sjos_n_balance_fixture <- function() {
  tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~n_input_std_t, ~prod_n_t, ~used_residue_n_t, ~grazed_weeds_n_t, ~burnt_residue_n_t, ~n_balance_t, ~nh3_n_t, ~no3_n_t,
    0.25,  0.25, "ARM-1991-2025", 2511L,          2010L, 100,      50,             20,        5,                 0,                 3,                  22,           3.0,      5.0,
    0.25,  0.25, "ARM-1991-2025", 2513L,          2010L, 50,       10,             8,         1,                 0,                 1,                  0,            0.5,      0.8,
    0.75,  0.25, "ARM-1991-2025", 2511L,          2010L, 200,      120,            40,        10,                8,                 5,                  55,           8.0,      4.0,
    0.75,  0.25, "ARM-1991-2025", 2555L,          2010L, 40,       4,              6,         0,                 0,                 0,                  -2,           1.2,      3.0,
    10.25, 5.25, "AFG-1919-2025", 2511L,          2010L, 80,       30,             12,        3,                 0,                 2,                  12,           2.5,      6.0,
    10.25, 5.25, "AFG-1919-2025", 2513L,          2010L, 60,       8,              6,         1,                 0,                 0,                  1,            0.4,      0.5,
    10.75, 5.25, "AFG-1919-2025", 2555L,          2010L, 20,       8,              3,         1,                 0,                 1,                  3,            0.6,      2.0
  )
}

# Critical nitrogen surplus (kg N/ha/yr) at the four balance cells.
.sjos_n_critical_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~value, ~source_area_ha, ~image_region,
    0.25, 0.25, 50, 150, 11L,
    0.75, 0.25, 300, 240, 11L,
    10.25, 5.25, 200, 140, 20L,
    10.75, 5.25, 300, 20, 20L
  ) |>
    dplyr::mutate(
      critical_var = "critical_n_surplus",
      critical_land_use = "ara",
      critical_threshold = "mi",
      critical_year = 2010L
    )
}

# The three medium-specific critical loads (kg N/ha/yr) at the four balance
# cells: ammonia emission (air), groundwater leaching and surface-water load.
.sjos_n_crit_loads_fixture <- function() {
  list(
    crit_nh3_emission = tibble::tribble(
      ~lon, ~lat, ~value,
      0.25, 0.25, 20,
      0.75, 0.25, 25,
      10.25, 5.25, 20,
      10.75, 5.25, 15
    ) |>
      dplyr::mutate(critical_var = "crit_nh3_emission"),
    crit_leaching_gw = tibble::tribble(
      ~lon, ~lat, ~value,
      0.25, 0.25, 30,
      0.75, 0.25, 40,
      10.25, 5.25, 30,
      10.75, 5.25, 50
    ) |>
      dplyr::mutate(critical_var = "crit_leaching_gw"),
    crit_load_sw = tibble::tribble(
      ~lon, ~lat, ~value,
      0.25, 0.25, 40,
      0.75, 0.25, 20,
      10.25, 5.25, 40,
      10.75, 5.25, 60
    ) |>
      dplyr::mutate(critical_var = "crit_load_sw")
  )
}

# Commodity-balance food tonnes per country-crop, sized so the per-capita
# protein lands under the floor for country 1 and over the ceiling for country
# 2 (an Under and an Over nourishment class).
.sjos_n_cbs_food_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "ARM-1991-2025", 2511L,          5.0e8,
    2010L, "ARM-1991-2025", 2513L,          1.0e8,
    2010L, "ARM-1991-2025", 2555L,          4.0e7,
    2010L, "AFG-1919-2025", 2511L,          6.0e8,
    2010L, "AFG-1919-2025", 2513L,          8.0e7,
    2010L, "AFG-1919-2025", 2555L,          4.0e7
  )
}

# National populations (absolute persons), world-country scale so the per-capita
# boundary bounds are realistic.
.sjos_n_pop_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ARM-1991-2025", 4.0e9,
    2010L, "AFG-1919-2025", 3.0e9
  )
}

# Population by age and sex, for the nourishment band's requirement terms. Two
# classes per area is enough to exercise the demographic weighting while keeping
# the fixture readable, and the totals match .sjos_n_pop_fixture() so the band
# and the per-capita supply share one denominator. It is here, rather than being
# read, because build_sjos_nitrogen() now composes the band by default and the
# suite must never reach UN DESA (#490).
.sjos_n_pop_age_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2010L, "ARM-1991-2025", 0L,         5L,        "m",  0.6e9,
    2010L, "ARM-1991-2025", 0L,         5L,        "f",  0.6e9,
    2010L, "ARM-1991-2025", 30L,        5L,        "m",  1.4e9,
    2010L, "ARM-1991-2025", 30L,        5L,        "f",  1.4e9,
    2010L, "AFG-1919-2025", 0L,         5L,        "m",  0.3e9,
    2010L, "AFG-1919-2025", 0L,         5L,        "f",  0.3e9,
    2010L, "AFG-1919-2025", 30L,        5L,        "m",  1.2e9,
    2010L, "AFG-1919-2025", 30L,        5L,        "f",  1.2e9
  )
}

# Habitual-intake coefficients of variation for the band's dispersion term, at
# the two ends of FAOSTAT item 21058's observed range so the fixture exercises
# an equal and an unequal population. Injected for the same offline reason as
# the age structure above.
.sjos_n_habitual_cv_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~cv,
    2010L, "ARM-1991-2025", 0.20,
    2010L, "AFG-1919-2025", 0.35
  )
}

# Long-format nitrogen inputs for the per-capita reactive-nitrogen axis: the
# synthetic and biological-fixation terms feed the anthropogenic total; the
# manure term is present to confirm it is excluded by the framing.
.sjos_n_inputs_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~fert_type,  ~n_input_t,
    2010L, "ARM-1991-2025", "synthetic", 4.0e7,
    2010L, "ARM-1991-2025", "bnf",       2.0e7,
    2010L, "ARM-1991-2025", "manure",    1.0e7,
    2010L, "AFG-1919-2025", "synthetic", 3.4e7,
    2010L, "AFG-1919-2025", "bnf",       1.7e7,
    2010L, "AFG-1919-2025", "manure",    1.0e7
  )
}

# Nutrition coefficients for the three food items (protein via Edible_N_kgFM x
# 6.25, gross energy via GE_product_edible_portion_MJ_kgFM). The other columns of
# the coalesce chains are present but unused here.
# Nitrogen sits in N_kgN_kgFM with a fully edible fraction, so the protein
# values are the same as when this fixture carried them in Edible_N_kgFM, which
# build_food_supply() no longer reads (#361).
.sjos_n_coefs_fixture <- function() {
  tibble::tribble(
    ~Name_biomass,
    ~N_kgN_kgFM,
    ~Product_kgN_kgDM,
    ~Product_kgDM_kgFM,
    ~Edible_portion,
    ~GE_product_edible_portion_MJ_kgFM,
    ~GE_product_MJ_kgFM,
    "Wheat", 0.020, NA, NA, 1, 13.0, NA,
    "Barley", 0.018, NA, NA, 1, 12.5, NA,
    "Soybeans", 0.055, NA, NA, 1, 17.0, NA
  )
}

# The item_cbs_code to Name_biomass bridge for the three food items.
.sjos_n_items_fixture <- function() {
  tibble::tribble(
    ~item_cbs_code, ~Name_biomass,
    2511L, "Wheat",
    2513L, "Barley",
    2555L, "Soybeans"
  )
}

# Ten of the 50 provinces returned by create_typologies_grafs_spain() for its
# default map_year of 1980, sampled from a real run.
.ex_typologies_grafs_spain <- function() {
  tibble::tribble(
    ~Province_name, ~Typologie,
    "Albacete", "Extensive cropping system",
    "Alicante", "Extensive cropping system",
    "Araba", "Extensive cropping system",
    "Asturias", "Specialized livestock-farming system",
    "Avila", "Extensive cropping system",
    "Huelva", "Extensive cropping system",
    "Jaen", "Extensive cropping system",
    "Leon", "Extensive cropping system",
    "Lleida", "Specialized livestock-farming system",
    "Teruel", "Extensive cropping system"
  )
}

# The three data elements create_typologies_of_josette() returns, sampled from
# a real run at year 2020 over the first ten provinces alphabetically. The
# fourth element of the real output is a ggplot, which is left out so the
# example needs no plotting package.
.example_typologies_josette <- function() {
  list(
    typologies_df = .ex_josette_typologies(),
    n_input_df = .ex_josette_n_inputs(),
    imported_feed_share_df = .ex_josette_feed_share()
  )
}

.ex_josette_typologies <- function() {
  tibble::tribble(
    ~Year, ~Province_name, ~Typology,
    2020, "A_Coruna", "Forage-based crop & livestock system",
    2020, "Albacete", "Specialized stockless cropping system",
    2020, "Alicante", "Urban system",
    2020, "Almeria", "Forage-based crop & livestock system",
    2020, "Araba", "Specialized stockless cropping system",
    2020, "Asturias", "Grass-based crop & livestock system",
    2020, "Avila", "Forage-based crop & livestock system",
    2020, "Badajoz", "Forage-based crop & livestock system",
    2020, "Barcelona", "Urban system",
    2020, "Bizkaia", "Urban system"
  )
}

.ex_josette_n_inputs <- function() {
  tibble::tribble(
    ~Year, ~Province_name, ~item, ~irrig_cat, ~Box, ~MgN_dep, ~MgN_fix, ~MgN_syn, ~MgN_manure, ~MgN_urban,
    2020, "A_Coruna", "Fodder vegetables and roots", "Irrigated", "Cropland", 1.99, 1.06, 10.2, 0., 1.32,
    2020, "Albacete", "Nuts and products", "Irrigated", "Cropland", 116., 85.1, 2190., 676., 11.4,
    2020, "Albacete", "Maize and products", "Irrigated", "Cropland", 39.4, 16.6, 2070., 25.4, 3.87,
    2020, "Albacete", "Peas", "Irrigated", "Cropland", 2.90, 33.5, 14.9, 0., 0.284,
    2020, "Almeria", "Grapes and products (excl wine)", "Irrigated", "Cropland", 1.12, 1.00, 39.0, 0., 0.971,
    2020, "Araba", "Beans", "Irrigated", "Cropland", 1.48, 7.46, 6.21, 0., 0.764,
    2020, "Araba", "Soyabeans", "Rainfed", "Cropland", 0.0215, 0.146, 0.0798, 0., 0.0111,
    2020, "Avila", "Rye and products", "Irrigated", "Cropland", 0.411, 0.242, 8.06, 0., 0.0729,
    2020, "Badajoz", "Fodder legumes", "Rainfed", "Cropland", 65.9, 1660., 13.1, 212., 12.3,
    2020, "Badajoz", "Firewood", "Rainfed", "semi_natural_agroecosystems", 6490., 12500., 0., 16400., 0.
  )
}

# Ten rows of a real build_historical_land_areas(1850:1961) run at its DEFAULT
# `boundary_step = "level_step"`, sampled across the span and across the cases
# that make this method differ from the present-day one: Ethiopia either side of
# the 1952 Eritrea handover, the dissolved federations the method reaches
# without a successor union, and Belgium, which the raster route halved by
# splitting its cells with the overlapping Belgium-Luxembourg polygon
# (whep#800).
#
# The rows this replaces were taken from a `"relink"` run, so they disagreed
# with the pin the default produces: Ethiopia 1850 read 3.2414 Mha of cropland
# where both the shipped pin and this run read 1.5174.
.example_historical_land_areas <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~Cropland, ~Pasture, ~agriland,
    1961L, "BEL-1831-2025", 1.0152,    0.7175,   1.7327,
    1961L, "F51-1947-1993", 5.3510,    1.8063,   7.1573,
    1900L, "ESP-1800-2025", 16.1664,   8.2025,   24.3689,
    1961L, "F228-1945-1991", 237.9367, 331.9592, 569.8959,
    1850L, "ETH-1800-1889", 1.5174,    1.8841,   3.4015,
    1900L, "ETH-1897-1902", 6.0023,    13.5575,  19.5598,
    1951L, "ETH-1941-1952", 9.4543,    22.9532,  32.4075,
    1952L, "ETH-1952-1993", 10.2061,   30.0426,  40.2487,
    1961L, "ETH-1952-1993", 11.9517,   29.5874,  41.5391,
    1961L, "F248-1947-1991", 8.3956,   6.4600,   14.8556
  )
}

.ex_josette_feed_share <- function() {
  tibble::tribble(
    ~Year, ~Province_name, ~LU_total, ~Feed_import_MgN, ~Domestic_feed_MgN, ~Total_feed_MgN, ~Imported_feed_share,
    2020, "A_Coruna", 414814., 365672., 29936.3, 395608., 0.924,
    2020, "Albacete", 178482., 157337., 8753.91, 166091., 0.947,
    2020, "Alicante", 57203.3, 50426.5, 2561.46, 52987.9, 0.952,
    2020, "Almeria", 224946., 198297., 11141.4, 209439., 0.947,
    2020, "Araba", 87341.1, 76993.9, 2576.11, 79570.0, 0.968,
    2020, "Asturias", 407178., 358940., 15068.6, 374009., 0.960,
    2020, "Avila", 339709., 299464., 14377.8, 313842., 0.954,
    2020, "Badajoz", 1005423., 886311., 37603.4, 923915., 0.959,
    2020, "Barcelona", 776463., 684476., 39563.0, 724039., 0.945,
    2020, "Bizkaia", 106968., 94295.4, 3505.52, 97800.9, 0.964
  )
}

# Three polycells over two polities that share one cell, at the default
# `overfull_method`. Each polycell's classes sum exactly to its land area
# (60, 40 and 100 ha), which is the partition invariant the producer exists to
# hold. The constant and polity columns are attached rather than repeated, so
# the tribble shows only what varies per row.
.example_polycell_land_uses <- function() {
  tibble::tribble(
    ~polycell_id, ~lon, ~lat, ~polity_code, ~year,
    ~land_use, ~area_ha, ~area_source, ~level_source,
    ~allocation_status, ~statistical_pattern_disagreement_ha, ~coverage_status,
    "A-X", 0.25, 0.25, "X-1900-2025", 2000L,
    "cropland", 36, "anchored", "fao_cropland", "ok", 6, "observed",
    "A-X", 0.25, 0.25, "X-1900-2025", 2000L,
    "grassland", 6, "anchored", "faostat_pasture", "ok", -6, "observed",
    "A-X", 0.25, 0.25, "X-1900-2025", 2000L,
    "natural", 15, "residual", NA, "ok", NA, "observed",
    "A-X", 0.25, 0.25, "X-1900-2025", 2000L,
    "urban", 3, "pattern_only", "luh2", "no_level_source", NA, "observed",
    "A-Y", 0.25, 0.25, "Y-1900-2025", 2000L,
    "cropland", 10, "anchored", "fao_cropland", "ok", -10, "observed",
    "A-Y", 0.25, 0.25, "Y-1900-2025", 2000L,
    "grassland", 4, "anchored", "faostat_pasture", "ok", -4, "observed",
    "A-Y", 0.25, 0.25, "Y-1900-2025", 2000L,
    "natural", 24, "residual", NA, "ok", NA, "observed",
    "A-Y", 0.25, 0.25, "Y-1900-2025", 2000L,
    "urban", 2, "pattern_only", "luh2", "no_level_source", NA, "observed",
    "B-X", 0.75, 0.25, "X-1900-2025", 2000L,
    "cropland", 24, "anchored", "fao_cropland", "ok", 4, "observed",
    "B-X", 0.75, 0.25, "X-1900-2025", 2000L,
    "grassland", 20, "anchored", "faostat_pasture", "ok", -20, "observed",
    "B-X", 0.75, 0.25, "X-1900-2025", 2000L,
    "natural", 56, "residual", NA, "ok", NA, "observed"
  ) |>
    dplyr::mutate(
      pattern_source = "luh2",
      unplaceable_statistical_ha = 0,
      method_overfull = "spillover",
      spillover_max_ring = NA_integer_,
      reporting_polity_code = .data$polity_code,
      reporting_polity_name = paste(
        "Polity",
        stringr::str_sub(.data$polity_code, 1L, 1L)
      ),
      reporting_polity_has_geometry = TRUE
    ) |>
    dplyr::select(dplyr::all_of(.plu_output_cols()))
}

# Three adjacent cells of the real cell-polity crosswalk (the
# spatialize-cell-polity-fraction pin), chosen so the fixture shows all three
# shapes a cell can take: whole (Ghana 81), split between two polities
# (81 / Togo 217) and between three (Burkina Faso 233 / 81 / 217). The
# fractions are written as their subcell counts over 36 because that is what
# the producer measures, and so each cell still sums to exactly 1.
.example_cell_polity <- function() {
  tibble::tribble(
    ~lon,   ~lat, ~area_code, ~polity_frac,
    -0.25, 10.25,        81L,            1,
    -0.25, 10.75,        81L,        33 / 36,
    -0.25, 10.75,       217L,         3 / 36,
    -0.25, 11.25,       233L,        28 / 36,
    -0.25, 11.25,        81L,         7 / 36,
    -0.25, 11.25,       217L,         1 / 36
  ) |>
    dplyr::mutate(cell_area_ha = .cell_area_ha_lat(.data$lat))
}

# Six rows of a real `build_cell_climate_zone()` run over CRU TS 4.07: three
# cells around Lake Victoria in 1961 (measured) and the same three in 1880
# (backcast from the 1901-1930 climatology), so the fixture shows both
# `method_climate_zone` values and both sides of the 18 degC Temperate/Warm cut.
.example_cell_climate_zone <- function() {
  tibble::tribble(
    ~lon,   ~lat, ~year, ~mean_annual_temp_c, ~climate_zone,
    ~method_climate_zone,
    34.25, -0.25, 1880L,            21.61694,        "Warm",
    "climatology_1901_1930",
    34.75,  0.25, 1880L,            20.00972,        "Warm",
    "climatology_1901_1930",
    35.25,  0.75, 1880L,            17.16806,   "Temperate",
    "climatology_1901_1930",
    34.25, -0.25, 1961L,            22.51667,        "Warm",
    "cru_ts_annual",
    34.75,  0.25, 1961L,            20.90833,        "Warm",
    "cru_ts_annual",
    35.25,  0.75, 1961L,            16.97500,   "Temperate",
    "cru_ts_annual"
  )
}

# nolint start: object_length_linter.
# Three real Tier 2 rows from a `build_gridded_livestock_emissions()` run on a
# three-row Kenyan herd: one dairy herd split between a Warm lowland cell and a
# Temperate highland cell (the 1961 CRU means either side of the 18 degC cut),
# plus a non-dairy herd confined to the lowland cell. The dairy manure CH4
# therefore diverges from its national-mean-temperature counterpart (0.868)
# while the single-cell non-dairy herd cannot diverge (1). Cells and their
# `area_code` are the real `spatialize-country-grid` rows, registered in
# `tests/testthat/fixtures/country_grid_example_cells.csv`. The dairy herd is
# run at an illustrative 5 kg of milk per cow and day (assumed, not a Kenyan
# measurement): without a milk yield a dairy row aborts (whep#1439).
# Since whep#1127 the dairy heads are milking cows rather than six equal
# cohorts.
.example_gridded_livestock_emissions <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~lon,  ~lat,  ~species,            ~heads,
    ~mean_annual_temp_c, ~climate_zone, ~diet_quality,
    ~enteric_ch4_kt, ~manure_ch4_kt, ~manure_n2o_kt,
    ~divergence_enteric_ch4, ~divergence_manure_ch4, ~divergence_manure_n2o,
    1961L, "KEN-1926-1963", 34.25, -0.25, "Cattle, dairy",     120000,
    22.51667, "Warm", "Medium",
    7.049756616, 1.817992819, 0.08262846017,
    1, 0.86768667, 1,
    1961L, "KEN-1926-1963", 35.25,  0.75, "Cattle, dairy",      80000,
    16.97500, "Temperate", "Medium",
    4.699837744, 0.8110874039, 0.05508564011,
    1, 0.86768667, 1,
    1961L, "KEN-1926-1963", 34.25, -0.25, "Cattle, non-dairy",  50000,
    22.51667, "Warm", "Medium",
    2.445679957, 0.4757207761, 0.03545822608,
    1, 1.00000000, 1
  ) |>
    dplyr::mutate(
      enteric_ch4_national_kt = enteric_ch4_kt / divergence_enteric_ch4,
      manure_ch4_national_kt = manure_ch4_kt / divergence_manure_ch4,
      manure_n2o_national_kt = manure_n2o_kt / divergence_manure_n2o,
      species_group = dplyr::if_else(
        species == "Cattle, dairy",
        "cattle_dairy",
        "cattle_non_dairy"
      ),
      method_species = "one_to_one",
      method_climate_zone = "cru_ts_annual",
      method_diet = "uniform_medium",
      method_enteric = "IPCC_2019_Tier2",
      method_manure_ch4 = paste(
        "IPCC_2019_Tier2; climate_from_data; mcf_ipcc_2019;",
        "pasture_bo_paired"
      ),
      method_manure_n2o = paste(
        "IPCC_2019_Tier2; ef3_ipcc_2019; slurry_crust_half;",
        "indirect_ipcc_2019_per_mms"
      )
    ) |>
    .add_reporting_polity_columns()
}

# Per-CFT water inputs for build_crop_water_consumption(example = TRUE): two cells, one
# year, three bands, in the reader's shape (per-STAND densities, mm/yr) with
# their stand fractions and a cell-polity crosswalk. The example runs the real
# weighting and aggregation over these rather than returning a frozen output.
# The values are illustrative, not taken from a run.
.example_cft_water_inputs <- function() {
  list(
    cft_consump_water_b = .example_cft_cube(c(0, 0, 180, 0, 0, 350)),
    cft_consump_water_g = .example_cft_cube(c(420, 510, 260, 280, 330, 190)),
    cft_nir = .example_cft_cube(c(0, 0, 150, 0, 0, 320)),
    stand_frac = .example_cft_cube(c(0.30, 0.40, 0.05, 0.20, 0.25, 0.10)),
    cell_polity = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~polity_frac, ~cell_area_ha,
      9.25,  47.75, "DEU-1990-2025", 1,            30100,
      -3.25, 40.25, "ESP-1800-2025", 1,            27500
    )
  )
}

# One per-CFT cube over the example's two cells and three bands.
.example_cft_cube <- function(values) {
  tibble::tribble(
    ~lon,   ~lat,  ~year, ~band, ~band_name,
    9.25,   47.75, 2000L, 1L,    "rainfed temperate cereals",
    9.25,   47.75, 2000L, 14L,   "rainfed grassland",
    9.25,   47.75, 2000L, 17L,   "irrigated temperate cereals",
    -3.25,  40.25, 2000L, 1L,    "rainfed temperate cereals",
    -3.25,  40.25, 2000L, 14L,   "rainfed grassland",
    -3.25,  40.25, 2000L, 17L,   "irrigated temperate cereals"
  ) |>
    dplyr::mutate(value = values)
}

# A small build_grassland_intensity_classes()-shaped fixture, hand-built to
# be self-consistent: country 9 has 70,000 of 120,000 IMAGE grassland ha
# intensive (share 7/12); a 1961 density ratio of 0.6 sets a target of
# 42,000 ha, so the lower-manure intensive cell 179521 is demoted and the
# nearest prefix keeps 40,000 ha. Country 185 (a 1.2 ratio, target 24,000
# ha) keeps its 20,000 intensive ha: promoting the 60,000 ha extensive cell
# would land further from the target. Cell 179523 has WHEP grassland only.
.example_grassland_intensity_classes <- function() {
  tibble::tribble(
    ~cell_id, ~lon, ~lat, ~year, ~country_2010, ~image_region,
    ~a_crop_ha, ~grass_ha_image, ~whep_grass_ha, ~image_class_2010,
    ~grassland_class, ~density_ratio, ~target_share,
    ~method_grassland_split,
    50131L, 45.25, 55.25, 1961L, 185L, 15L,
    5000, 20000, 18000, "intensive",
    "intensive", 1.2, 0.3, "image2010_density_rank",
    50131L, 45.25, 55.25, 2010L, 185L, 15L,
    5000, 20000, 19000, "intensive",
    "intensive", 1, 0.25, "image2010_density_rank",
    50132L, 45.75, 55.25, 1961L, 185L, 15L,
    2000, 60000, 55000, "extensive",
    "extensive", 1.2, 0.3, "image2010_density_rank",
    50132L, 45.75, 55.25, 2010L, 185L, 15L,
    2000, 60000, 58000, "extensive",
    "extensive", 1, 0.25, "image2010_density_rank",
    179520L, -60.25, -34.75, 1961L, 9L, 5L,
    10000, 40000, 42000, "intensive",
    "intensive", 0.6, 0.35, "image2010_density_rank",
    179520L, -60.25, -34.75, 2010L, 9L, 5L,
    10000, 40000, 39000, "intensive",
    "intensive", 1, 7 / 12, "image2010_density_rank",
    179521L, -59.75, -34.75, 1961L, 9L, 5L,
    8000, 30000, 31000, "intensive",
    "extensive", 0.6, 0.35, "image2010_density_rank",
    179521L, -59.75, -34.75, 2010L, 9L, 5L,
    8000, 30000, 29000, "intensive",
    "intensive", 1, 7 / 12, "image2010_density_rank",
    179522L, -59.25, -34.75, 1961L, 9L, 5L,
    0, 50000, 52000, "extensive",
    "extensive", 0.6, 0.35, "image2010_density_rank",
    179522L, -59.25, -34.75, 2010L, 9L, 5L,
    0, 50000, 50000, "extensive",
    "extensive", 1, 7 / 12, "image2010_density_rank",
    179523L, -58.75, -34.75, 1961L, 9L, NA_integer_,
    0, 0, 12000, NA_character_,
    "extensive", 0.6, NA_real_, "no_image_grassland",
    179523L, -58.75, -34.75, 2010L, 9L, NA_integer_,
    0, 0, 10000, NA_character_,
    "extensive", 1, NA_real_, "no_image_grassland"
  ) |>
    dplyr::mutate(
      # Russia (185) reported as the USSR in 1961: its density that year is
      # the USSR's trend chained onto Russia's own level.
      density_basis = dplyr::if_else(
        .data$country_2010 == 185L & .data$year == 1961L,
        "chained_predecessor_trend",
        "own"
      ),
      method_cell_polity = "year_aware"
    )
}
# nolint end

# ---- admin_stats_nass.R (#1000) ------------------------------------------------------

# Ten rows of one read_admin_stats_nass("crops") run over the test fixture,
# which itself holds verbatim rows of the 2026-09-02 dump, so every value
# here is a published NASS figure converted by this reader. The last row is
# NASS's OTHER STATES residual, kept to show the flag.
.example_admin_stats_nass <- function() {
  tibble::tibble(
    source = "USDA_NASS",
    source_native_unit_id = c(
      "55",
      "04",
      "04",
      "06",
      "26",
      "22",
      "05",
      "34",
      "45",
      "98"
    ),
    source_native_unit_name = c(
      "WISCONSIN",
      "ARIZONA",
      "ARIZONA",
      "CALIFORNIA",
      "MICHIGAN",
      "LOUISIANA",
      "ARKANSAS",
      "NEW JERSEY",
      "SOUTH CAROLINA",
      "OTHER STATES"
    ),
    source_native_item_code = NA_character_,
    source_native_item_name = c(
      "OATS - ACRES HARVESTED",
      "WHEAT - ACRES HARVESTED",
      "OATS - ACRES HARVESTED",
      "BARLEY - ACRES HARVESTED",
      "OATS - ACRES HARVESTED",
      "OATS - ACRES HARVESTED",
      "WHEAT - ACRES HARVESTED",
      "CORN, GRAIN - ACRES HARVESTED",
      "SOYBEANS - ACRES HARVESTED",
      "BEANS, DRY EDIBLE, GREAT NORTHERN - ACRES HARVESTED"
    ),
    indicator_used = "area_harvested",
    quantity = "area",
    year = c(
      1876L,
      1913L,
      1923L,
      1927L,
      1944L,
      1956L,
      1982L,
      1998L,
      2007L,
      2022L
    ),
    value = c(
      337912.5112704,
      9307.76977152,
      6070.2846336,
      363003.02108928,
      529733.50569216,
      38040.45037056,
      768902.720256,
      39659.19293952,
      178061.6825856,
      526.091334912
    ),
    value_unit = "ha",
    value_flag = c(rep(NA_character_, 9), "residual"),
    grain = "admin1",
    nuts_version = NA_character_,
    source_version = "20260902",
    recorded_at = "2026-09-02T00:00:00Z"
  )
}


# ---- admin_stats_eurostat.R (#1000) --------------------------------------------------

# Ten rows taken from a real read of all four tables on 2026-09-02, after
# the vintage dedupe: FRF2 keeps the 1990 wheat area that FR21 also
# reported, and FR21 keeps 1989, which no newer code covers. FI20's swine
# row is Eurostat's confidentiality suppression -- flag kept, value gone.
.example_admin_stats_eurostat <- function() {
  tibble::tribble(
    ~source, ~source_native_unit_id, ~source_native_unit_name, ~source_native_item_code, ~source_native_item_name, ~quantity, ~indicator_used, ~year, ~value, ~value_unit, ~value_flag, ~concept_break, ~grain, ~nuts_level, ~nuts_version, ~source_version, ~recorded_at,
    "Eurostat_apro_cpnhr_h", "FR21", "Champagne-Ardenne (NUTS 2013)", "C1110", "Common wheat and spelt", "area", "area_harvested", 1989L, 413100, "ha", NA_character_, FALSE, "admin1", 2L, "2013", "01/08/23 23:00:00", "2026-09-02T00:00:00Z",
    "Eurostat_apro_cpnhr_h", "FRF2", "Champagne-Ardenne", "C1110", "Common wheat and spelt", "area", "area_harvested", 1990L, 417100, "ha", NA_character_, FALSE, "admin1", 2L, "2024", "01/08/23 23:00:00", "2026-09-02T00:00:00Z",
    "Eurostat_apro_cpnhr_h", "FRF2", "Champagne-Ardenne", "C1110", "Common wheat and spelt", "production", "production", 1990L, 3423200, "tonnes", NA_character_, FALSE, "admin1", 2L, "2024", "01/08/23 23:00:00", "2026-09-02T00:00:00Z",
    "Eurostat_apro_cpnhr_h", "FRF1", "Alsace", "C1300", "Barley", "area", "area_harvested", 1995L, 7400, "ha", NA_character_, FALSE, "admin1", 2L, "2024", "01/08/23 23:00:00", "2026-09-02T00:00:00Z",
    "Eurostat_apro_cpshr", "ES51", "Catalu\u00f1a", "C1110", "Common wheat and spelt", "area", "area_harvested", 2020L, 90660, "ha", NA_character_, FALSE, "admin1", 2L, "2024", "28/05/26 23:00:00", "2026-09-02T00:00:00Z",
    "Eurostat_apro_cpshr", "DE11", "Stuttgart", "C1110", "Common wheat and spelt", "area", "area_harvested", 2003L, 85500, "ha", NA_character_, FALSE, "admin1", 2L, "2024", "28/05/26 23:00:00", "2026-09-02T00:00:00Z",
    "Eurostat_apro_mt_ls_r", "FRF2", "Champagne-Ardenne", "A2000", "Live bovine animals", "heads", NA_character_, 2020L, 547520, "heads", NA_character_, FALSE, "admin1", 2L, "2024", "31/07/26 23:00:00", "2026-09-02T00:00:00Z",
    "Eurostat_apro_mt_ls_r", "FRF2", "Champagne-Ardenne", "A2300F", "Dairy cows", "heads", NA_character_, 2020L, 86390, "heads", NA_character_, FALSE, "admin1", 2L, "2024", "31/07/26 23:00:00", "2026-09-02T00:00:00Z",
    "Eurostat_apro_mt_ls_r", "FI20", "\u00c5land", "A3100", "Live swine, domestic species", "heads", NA_character_, 2020L, NA_real_, "heads", "C", FALSE, "admin1", 2L, "2024", "31/07/26 23:00:00", "2026-09-02T00:00:00Z",
    "Eurostat_ef_lsk_poultry", "FRF2", "Champagne-Ardenne", "A5000", "Live poultry", "heads", NA_character_, 2020L, 6600200, "heads", NA_character_, FALSE, "admin1", 2L, "2024", "17/06/26 23:00:00", "2026-09-02T00:00:00Z"
  )
}


# ---- admin_stats_sidra.R (#1000) -----------------------------------------------------

# Ten rows the API served on 2026-09-02, values unmodified: 2020 crop rows
# for Sao Paulo, Parana and Rio Grande do Sul (harvested area, planted area
# and production), the 1985 Rondonia wheat absolute zero, the 1985 Tocantins
# not-available code from before that state existed, and three head-count
# rows (PPM sheep, PPM poultry, milked cows).
.example_admin_stats_sidra <- function() {
  tibble::tribble(
    ~source,
    ~source_native_unit_id,
    ~source_native_unit_name,
    ~source_native_item_code,
    ~source_native_item_name,
    ~indicator_used,
    ~quantity,
    ~year,
    ~value,
    ~value_unit,
    ~value_flag,
    "IBGE_PAM", "17", "Tocantins", "40122", "Milho (em gr\u00e3o)",
    "area_harvested", "area", 1985L, NA_real_, "ha", "...",
    "IBGE_PAM", "11", "Rond\u00f4nia", "40127", "Trigo (em gr\u00e3o)",
    "area_harvested", "area", 1985L, 0, "ha", NA_character_,
    "IBGE_PAM", "35", "S\u00e3o Paulo", "40122", "Milho (em gr\u00e3o)",
    "area_harvested", "area", 2020L, 810278, "ha", NA_character_,
    "IBGE_PAM", "35", "S\u00e3o Paulo", "40122", "Milho (em gr\u00e3o)",
    "area_planted_or_sown", "area", 2020L, 810287, "ha", NA_character_,
    "IBGE_PAM", "35", "S\u00e3o Paulo", "40122", "Milho (em gr\u00e3o)",
    "production", "production", 2020L, 4503594, "tonnes", NA_character_,
    "IBGE_PAM", "41", "Paran\u00e1", "40127", "Trigo (em gr\u00e3o)",
    "area_harvested", "area", 2020L, 1117241, "ha", NA_character_,
    "IBGE_PAM", "43", "Rio Grande do Sul", "40102", "Arroz (em casca)",
    "area_harvested", "area", 2020L, 949613, "ha", NA_character_,
    "IBGE_PPM", "43", "Rio Grande do Sul", "2677", "Ovino",
    NA_character_, "heads", 2020L, 2950926, "heads", NA_character_,
    "IBGE_PPM", "35", "S\u00e3o Paulo", "32796", "Galin\u00e1ceos - total",
    NA_character_, "heads", 2020L, 200339119, "heads", NA_character_,
    "IBGE_PPM", "35", "S\u00e3o Paulo", NA_character_, "Vacas ordenhadas",
    NA_character_, "heads", 2020L, 1008099, "heads", NA_character_
  ) |>
    dplyr::mutate(
      grain = "admin1",
      nuts_version = NA_character_,
      source_version = NA_character_,
      recorded_at = "2026-09-02T00:00:00Z"
    )
}


# ---- admin_shares_pins.R (#1000) -----------------------------------------------------

# Ten rows of the 2026-09-03 staged build: the five largest Japanese
# rice-area prefectures of 2000, and the complete Bolivian cocoa-bean
# harvested-area group of 2023, whose five shares sum to 1. Three
# families are reported absent, which is the state of the board until the
# pins are registered.
.example_admin_family <- function() {
  list(
    "admin-stats-japan" = tibble::tribble(
      ~source_native_unit_id, ~source_native_unit_name, ~value,
      "JPN-HOKKAIDO", "Hokkaido", 134900,
      "JPN-NIIGATA", "Niigata", 120700,
      "JPN-AKITA", "Akita", 95600,
      "JPN-MIYAGI", "Miyagi", 84300,
      "JPN-FUKUSHIMA", "Fukushima", 82300
    ) |>
      dplyr::mutate(
        source = "admin-stats-japan",
        source_native_item_code = "27",
        source_native_item_name = "Rice",
        indicator_used = "area_harvested",
        quantity = "area",
        year = 2000L,
        value_unit = "ha",
        value_flag = NA_character_,
        grain = "admin1",
        nuts_version = NA_character_,
        source_version = "NATIONAL_OFFICIAL:JPN:MAFF",
        recorded_at = "2026-09-03T06:21:54Z"
      ) |>
      dplyr::select(dplyr::all_of(.admin_family_shape("admin-stats-japan"))),
    "admin-stats-latam" = tibble::tribble(
      ~source_native_unit_id, ~source_native_unit_name, ~share,
      "BOL-LAPAZ", "La Paz", 0.792032501,
      "BOL-COCHABAMBA", "Cochabamba", 0.091117913,
      "BOL-BEN", "Beni", 0.089528663,
      "BOL-PANDO", "Pando", 0.018272781,
      "BOL-SANTACRUZ", "Santa Cruz", 0.009048142
    ) |>
      dplyr::mutate(
        source = "admin-stats-latam",
        source_native_item_code = "661",
        source_native_item_name = "Cocoa beans",
        indicator_used = "area_harvested",
        quantity = "area",
        year = 2023L,
        value_unit = "ha",
        value_flag = NA_character_,
        grain = "admin1",
        nuts_version = NA_character_,
        source_version = "2026-05-21",
        recorded_at = "2026-09-03T06:21:54Z"
      ) |>
      dplyr::select(dplyr::all_of(.admin_family_shape("admin-stats-latam"))),
    not_shipped = c(
      "admin-stats-spain-provinces",
      "admin-stats-australia",
      "admin-stats-france-livestock"
    )
  )
}


# Illustrative, NOT sampled from GLW3: the rasters need a WHEP_GLW3_DIR
# tree, which the example surface may not have. The shape is exact -- the
# four contract columns, one row per cell and group, cattle_dairy and
# cattle_non_dairy carrying identical counts as the crosswalk's
# replication rule requires -- and the magnitudes are of the right order
# for a 0.5-degree cell, but no value here is a GLW3 measurement.
.example_glw_density <- function() {
  tibble::tribble(
    ~lon,    ~lat, ~species_group,      ~density, ~glw_variant,
    -3.75,  40.25, "cattle_dairy",         12400, "DA",
    -3.25,  40.25, "cattle_dairy",          8150, "DA",
    -3.75,  40.25, "cattle_non_dairy",     12400, "DA",
    -3.25,  40.25, "cattle_non_dairy",      8150, "DA",
    -3.75,  40.25, "chickens_broilers",   870000, "DA",
    -3.25,  40.25, "chickens_broilers",   642000, "DA",
    -3.75,  40.25, "chickens_layers",     870000, "DA",
    -3.25,  40.25, "chickens_layers",     642000, "DA",
    -3.75,  40.25, "pigs",                 61200, "DA",
    -3.25,  40.25, "pigs",                 44800, "DA",
    -3.75,  40.25, "poultry",              25300, "DA",
    -3.25,  40.25, "poultry",              18100, "DA",
    -3.75,  40.25, "sheep_goats",         143000, "DA",
    -3.25,  40.25, "sheep_goats",          97600, "DA"
  )
}


# `.example_admin_family()`; it is defined here only because that file was
# out of bounds to the wave that wrote `read_admin_shares()`. Sampled from
# the 2026-09-03 staged families -- two Japanese prefectures shipping
# values and two Bolivian departments shipping shares -- so the shape and
# the magnitudes are real, and the shares-only case is visible in the
# example itself.
#
# `excluded` is built by the real reporter over the real consent manifest
# rather than transcribed. A hardcoded copy drifted the moment `detail`
# changed, and it advertised the wrong contract while every test passed.
.example_admin_shares <- function() {
  japan <- "admin-stats-japan"
  latam <- "admin-stats-latam"
  france <- "admin-stats-france-livestock"
  # Five rows, covering the three shapes the contract admits: a crop row
  # carrying a value, a consented shares-only crop row, and a LIVESTOCK row.
  # The livestock one keys on `species_group` instead of `item_prod_code` and
  # measures `head_count`; its value is the `admin-stats-france-livestock`
  # pin's own figure for Seine-et-Marne dairy cattle in 2000, not a made-up
  # one.
  #
  # `treatment_value` is `NA` on every row, and that is the point of it: none
  # of these three sources ships a column saying whether a value was reported
  # or reconstructed, so the honest record is that they did not say. A source
  # that does say carries "observed" or "reconstructed" here.
  shares <- tibble::tibble(
    area_code = c(110L, 110L, 19L, 19L, 68L),
    level_polity_code = NA_character_,
    level = 1L,
    item_prod_code = c(27L, 27L, 661L, 661L, NA_integer_),
    species_group = c(rep(NA_character_, 4L), "cattle_dairy"),
    indicator_used = c(rep("area_harvested", 4L), "head_count"),
    year = c(2000L, 2000L, 2023L, 2023L, 2000L),
    value = c(134900, 120700, NA, NA, 5153.002),
    share = c(NA, NA, 0.792032501, 0.009048142, NA),
    source = c(japan, japan, latam, latam, france),
    tier = c(2L, 2L, 3L, 3L, 2L),
    grain = "admin1",
    concept_break = FALSE,
    nuts_version = NA_character_,
    source_native_id = c(
      "JPN-HOKKAIDO",
      "JPN-NIIGATA",
      "BOL-LAPAZ",
      "BOL-SANTACRUZ",
      "FRA-FR102"
    ),
    source_native_name = c(
      "Hokkaido",
      "Niigata",
      "La Paz",
      "Santa Cruz",
      "FR102"
    ),
    source_id = c(japan, japan, latam, latam, france),
    source_version = c(
      "NATIONAL_OFFICIAL:JPN:MAFF",
      "NATIONAL_OFFICIAL:JPN:MAFF",
      "2026-05-21",
      "2026-05-21",
      "PI_COMPILATION:MEDITERRANEAN_SUBNATIONAL"
    ),
    recorded_at = "2026-09-03T06:21:54Z",
    treatment_year = "observed",
    treatment_value = NA_character_,
    value_flag = NA_character_
  )
  list(
    shares = shares,
    excluded = .admin_shares_excluded(shares),
    not_shipped = character()
  )
}

# Ten rows of `build_cell_moisture_regime(years = 2009:2010)` run on the
# offline fixture of its tests: one cell shared by two polities, a second
# cell, maize and a vegetables item pooling green corn with cabbages. The
# default water term is precipitation alone, so the irrigation and LPJmL
# columns are empty and irrigated rows take their cell's class. The columns
# the fixture holds constant (latitude, temperature, frost days, PET, the
# rule and window) are set once below.
.example_cell_moisture_regime <- function() {
  tibble::tribble(
    ~lon, ~polity_code,    ~item_cbs_code, ~water_regime, ~year, ~prec_mm, ~moisture_regime,
    9.25, "DEU-1990-2025", 2514L,          "irrigated",   2009L, 600,      "dry",
    9.25, "DEU-1990-2025", 2514L,          "rainfed",     2009L, 600,      "dry",
    9.25, "DEU-1990-2025", 2605L,          "irrigated",   2009L, 600,      "dry",
    9.25, "DEU-1990-2025", 2605L,          "rainfed",     2009L, 600,      "dry",
    9.25, "CHE-1800-2025", 2514L,          "rainfed",     2009L, 600,      "dry",
    9.75, "DEU-1990-2025", 2514L,          "rainfed",     2009L, 1200,     "wet",
    9.25, "DEU-1990-2025", 2514L,          "irrigated",   2010L, 600,      "dry",
    9.25, "DEU-1990-2025", 2514L,          "rainfed",     2010L, 600,      "dry",
    9.25, "DEU-1990-2025", 2605L,          "irrigated",   2010L, 600,      "dry",
    9.25, "CHE-1800-2025", 2514L,          "rainfed",     2010L, 600,      "dry"
  ) |>
    dplyr::mutate(
      lat = 47.75,
      mat_c = 12,
      frost_days = 40,
      pet_mm = 1000,
      water_mm = .data$prec_mm,
      moisture_ratio = .data$water_mm / .data$pet_mm,
      tropical = FALSE,
      method_moisture_regime = "ipcc2019_wet_dry;trailing_30;precip"
    ) |>
    ensure_columns(.cmr_prototype(geo_col = "polity_code"), extra = "drop") |>
    .add_reporting_polity_columns() |>
    dplyr::arrange(
      .data$year,
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$item_cbs_code,
      .data$water_regime
    ) |>
    tibble::as_tibble()
}

# Five balance keys of build_n_loss_drivers() on the offline three-cell
# fixture of its tests (2010, annual window): irrigated maize in a dry cell,
# a row with no crop, grass and rice rows with no regime land, and maize in a
# cell off CRU's land mask that took its climate from its nearest CRU cell.
# The loss table carries each key with its synthetic N row.
.example_n_loss_drivers <- function() {
  leaching <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~water_regime,
    ~moisture_regime, ~method_moisture_regime, ~climate_fill_km,
    9.25, 47.75, "DEU-1990-2025", 2514L, 2010L, "irrigated", "dry",
    "ipcc2019_wet_dry;annual;precip", NA,
    9.25, 47.75, "DEU-1990-2025", NA, 2010L, "rainfed", "dry",
    "ipcc2019_wet_dry;annual;precip;cell_rainfed_class=no_crop_item", NA,
    9.75, 47.75, "DEU-1990-2025", 3000L, 2010L, "rainfed", "wet",
    "ipcc2019_wet_dry;annual;precip;cell_rainfed_class=no_regime_area", NA,
    9.75, 47.75, "DEU-1990-2025", 2807L, 2010L, "irrigated", "wet",
    "ipcc2019_wet_dry;annual;precip;cell_rainfed_class=no_regime_area", NA,
    10.25, 47.75, "DEU-1990-2025", 2514L, 2010L, "rainfed", "wet",
    paste0(
      "ipcc2019_wet_dry;annual;precip;",
      "nearest_cru_cell=mat_c+frost_days+prec_mm+pet_mm"
    ), 37.38188
  ) |>
    dplyr::mutate(climate_fill_km = as.numeric(.data$climate_fill_km))
  loss <- leaching |>
    dplyr::mutate(
      fert_type = "Synthetic",
      climate = c("MED", "MED", "ATL", "ATL", "ATL"),
      irrig_type = c("Med_average", "Rainfed", "Tier_1", "Flooded", "Tier_1"),
      method_climate = "from_moisture_regime"
    ) |>
    dplyr::select(
      "lon",
      "lat",
      "polity_code",
      "item_cbs_code",
      "year",
      "water_regime",
      "fert_type",
      "moisture_regime",
      "climate",
      "irrig_type",
      "method_moisture_regime",
      "method_climate",
      "climate_fill_km"
    )
  list(n_balance_drivers = loss, n_balance_leaching_drivers = leaching)
}

# Eight cells of the IMAGE-GNM supplement's two runoff layers
# (doi:10.5194/gmd-8-4045-2015-supplement), as read_image_gnm_runoff()
# returns them: flat to mountainous cells in the Netherlands, the Alps, Iowa,
# central Spain, the Nile delta, Sichuan, central India and Amazonia.
.example_image_gnm_runoff <- function() {
  tibble::tribble(
    ~lon,    ~lat,  ~surface_runoff_fraction, ~slope_m_per_km,
    5.25,    52.25, 0.0135612,                1.2113556,
    10.25,   46.25, 0.5247850,                220.75122,
    -93.25,  41.75, 0.0532064,                6.0198779,
    -3.75,   40.25, 0.1117080,                11.114079,
    31.25,   30.25, 0.0339244,                3.1460800,
    100.25,  30.25, 0.5223400,                114.84342,
    78.25,   22.25, 0.2886630,                26.057310,
    -60.25,  -3.25, 0.0485854,                3.6591377
  ) |>
    dplyr::mutate(source_image_gnm = "doi:10.5194/gmd-8-4045-2015-supplement")
}

# Native 2010 readback from LPJmL 6.1.1, commit e6e6c42b. The small blue
# depths are retained as recorded, including on rainfed grass stands.
.example_grazing_water_lpjml <- function() {
  run <- paste0(
    "global_1750-2023_spinup_300_our_inputs_lpjml611_preindus",
    "trial_v2/scenario_1, started Mon Aug 31 14:13:10 2026"
  )
  basis <- paste0(
    "grid_scaled=false; config SHA-256 be1e9ca7224aafa63faa60",
    "354649ddd8e6acffaeb0ac91ffb9e8db6652af083a"
  )
  tibble::tribble(
    ~component,
    ~lon,
    ~lat,
    ~water_mm,
    ~stand_frac,
    ~cell_area_ha,
    ~grass_area_ha,
    ~grass_water_m3,
    "blue", -176.25, -43.75,
    2.3827470487132463e-13, 0.009115466848015785,
    223287.6213862137, 2035.3709103183314, 4.849774029597797e-9,
    "green", -176.25, -43.75,
    576.3916015625, 0.009115466848015785,
    223287.6213862137, 2035.3709103183314, 11731706.987721065,
    "blue", -172.25, -13.75,
    3.4847024896721146e-13, 0.007305257022380829,
    300248.4505214371, 2193.3921016306913, 7.64331891737962e-9,
    "green", -172.25, -13.75,
    1257.2015380859375, 0.007305257022380829,
    300248.4505214371, 2193.3921016306913, 27575359.23795652,
    "blue", -156.25, 20.75,
    0.0001253153313882649, 0.15165260434150696,
    289056.66341646475, 43836.195809373276, 54.933474046524815,
    "green", -156.25, 20.75,
    1126.78564453125, 0.15165260434150696,
    289056.66341646475, 43836.195809373276, 493939961.4886275
  ) |>
    dplyr::mutate(
      year = 2010L,
      band_name = "rainfed grassland",
      water_input_status = "supplied",
      source_water = "LPJmL_native_grassland_ET",
      lpjml_version = "LPJmL C Version 6.1.1",
      lpjml_git_hash = "e6e6c42b88354f4a0df945e55f2ccf3c4a3cb605",
      lpjml_run = run,
      water_input_basis = "stand",
      source_water_basis = basis,
      water_scenario = run,
      source_fraction_basis = basis
    ) |>
    dplyr::relocate("year", "band_name", .after = "lat")
}

# Moved from R/n_balance_losses.R and R/lpjml_wind.R ---------------------------

.example_nh3 <- function() {
  tibble::tribble(
    ~n_input_t, ~fert_type, ~nh3_n_t, ~method_nh3,
    10, "Synthetic", 1.1, "ipcc"
  )
}

# Wet synthetic N at EF1 0.016, dry other N at 0.005, flooded rice at EF1FR
# 0.004, and grazing excreta at the EF3PRP blend 0.5 * 0.006 + 0.5 * 0.003.
.example_soil_n2o <- function() {
  tibble::tribble(
    ~n_input_t, ~fert_type, ~item_cbs_code, ~moisture_regime,
    ~excreta_cpp_share, ~n2o_direct_n_t, ~method_soil_n2o,
    10, "Synthetic", 2511L, "wet", NA, 0.16, "ipcc2019_wet_dry",
    10, "Solid", 2511L, "dry", NA, 0.05, "ipcc2019_wet_dry",
    10, "Synthetic", 2807L, "wet", NA, 0.04, "ipcc2019_ef1fr",
    10, "Excreta", 3000L, "wet", 0.5, 0.045, "ipcc2019_ef3prp_blend"
  )
}

.example_n_leaching <- function() {
  tibble::tribble(
    ~n_surplus_t, ~moisture_regime, ~n_input_for_n2o_t, ~no3_n_t,
    ~denitrification_n_t, ~retained_profile_n_t, ~n2o_indirect_no3_n_t,
    ~method_leaching,
    60, "wet", 100, 24, 36, 0, 0.264, "ipcc_fracleach_wet"
  )
}

.example_indirect_n2o_nh3 <- function() {
  tibble::tribble(
    ~nh3_n_t, ~moisture_regime, ~n2o_indirect_nh3_n_t,
    ~method_n2o_indirect_nh3,
    1.1, "wet", 0.0154, "ipcc2019_wet_dry",
    1.1, "dry", 0.0055, "ipcc2019_wet_dry"
  )
}

# Toy fixture for a runnable example (one cell, one month).
.example_lpjml_wind <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~windspeed_ms,
    -179.75, 89.75, 1901L, 1L, 3.2
  )
}

# Toy fixture for read_fishstat_production(example = TRUE) (whep#1577).
.example_fishstat_production <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~coverage_status, ~polity_source,   ~reporter_code, ~reporter_name,             ~species_code, ~species_name,       ~isscaap_group_name,             ~fishing_area_code, ~production_source, ~production_source_detail, ~value,   ~unit,                ~source_measure, ~source_flag, ~source,                      ~method_fish_prod,
    1950L, "JPN-1945-1952", "adopted",        "polity_label",   "392",          "Japan",                    "JPS",         "Japanese pilchard", "Herrings, sardines, anchovies", "61",               "capture",          "capture",                 1050000,  "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight",
    1955L, "JPN-1952-2025", "adopted",        "area_crosswalk", "392",          "Japan",                    "JPS",         "Japanese pilchard", "Herrings, sardines, anchovies", "61",               "capture",          "capture",                 1800000,  "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight",
    1960L, "JPN-1952-2025", "adopted",        "area_crosswalk", "392",          "Japan",                    "JPS",         "Japanese pilchard", "Herrings, sardines, anchovies", "61",               "capture",          "capture",                 2400000,  "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight",
    1961L, "JPN-1952-2025", "adopted",        "area_crosswalk", "392",          "Japan",                    "JPS",         "Japanese pilchard", "Herrings, sardines, anchovies", "61",               "capture",          "capture",                 2767000,  "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight",
    1950L, "PER-1942-2025", "adopted",        "area_crosswalk", "604",          "Peru",                     "VET",         "Anchoveta",         "Herrings, sardines, anchovies", "87",               "capture",          "capture",                 73000,    "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight",
    1955L, "PER-1942-2025", "adopted",        "area_crosswalk", "604",          "Peru",                     "VET",         "Anchoveta",         "Herrings, sardines, anchovies", "87",               "capture",          "capture",                 184000,   "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight",
    1960L, "PER-1942-2025", "adopted",        "area_crosswalk", "604",          "Peru",                     "VET",         "Anchoveta",         "Herrings, sardines, anchovies", "87",               "capture",          "capture",                 3500000,  "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight",
    1961L, "PER-1942-2025", "adopted",        "area_crosswalk", "604",          "Peru",                     "VET",         "Anchoveta",         "Herrings, sardines, anchovies", "87",               "capture",          "capture",                 5200000,  "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight",
    1955L, "USA-1867-1959", "adopted",        "polity_label",   "840",          "United States of America", "COD",         "Atlantic cod",      "Cods, hakes, haddocks",         "21",               "capture",          "capture",                 860000,   "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight",
    1961L, "USA-1959-2025", "adopted",        "area_crosswalk", "840",          "United States of America", "COD",         "Atlantic cod",      "Cods, hakes, haddocks",         "21",               "capture",          "capture",                 900000,   "tonnes_live_weight", "Q_tlw",         "A",          "fishstat_global_production", "fishstat_live_weight"
  )
}
