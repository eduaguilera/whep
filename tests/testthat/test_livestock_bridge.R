# Tests for prepare_livestock_emissions() bridge function

test_that("validates required columns", {
  bad_data <- tibble::tibble(x = 1)
  expect_error(
    prepare_livestock_emissions(bad_data),
    "Missing required column"
  )
})

test_that("filters to heads only", {
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value,
    960L,           "heads",  1000,
    960L,           "LU",     1000,
    960L,           "tonnes", 5000
  )
  result <- prepare_livestock_emissions(data)
  expect_equal(nrow(result), 1)
  expect_equal(result$heads, 1000)
})

test_that("excludes non-IPCC species", {
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value,
    960L,           "heads", 1000,
    1181L,          "heads", 500,
    1190L,          "heads", 200
  )
  expect_message(
    result <- prepare_livestock_emissions(data),
    "Excluded"
  )
  expect_equal(nrow(result), 1)
  expect_equal(result$item_cbs_code, 960L)
})

test_that("maps species via animals_codes", {
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value,
    960L,           "heads", 1000,
    961L,           "heads", 2000,
    946L,           "heads", 500,
    976L,           "heads", 300
  )
  result <- prepare_livestock_emissions(data)
  expect_true(rlang::has_name(result, "species"))
  expect_equal(
    result$species,
    c("Cattle, dairy", "Cattle, non-dairy", "Buffalo", "Sheep")
  )
})

test_that("maps polity_code to iso3 via polities", {
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value, ~polity_code,
    960L,           "heads", 1000,   "DZA-1962-2025"
  )
  result <- prepare_livestock_emissions(data)
  expect_true(rlang::has_name(result, "iso3"))
  expect_equal(result$iso3, "DZA")
})

test_that("unknown polity_code produces iso3 = NA", {
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value, ~polity_code,
    960L,           "heads", 1000,   "ZZZ-2020-2025"
  )
  result <- prepare_livestock_emissions(data)
  expect_true(is.na(result$iso3))
})

test_that("extracts milk yield and converts to kg/day", {
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,
    ~live_anim_code, ~item_prod_code,
    960L,  "heads",  1000, 2020L, "DZA-1962-2025", NA_character_, "960",
    960L,  "t_head", 5.0,  2020L, "DZA-1962-2025", "960",         "882"
  )
  result <- prepare_livestock_emissions(data)
  expect_true(rlang::has_name(result, "milk_yield_kg_day"))
  expected_milk <- 5.0 * 1000 / 365
  expect_equal(result$milk_yield_kg_day, expected_milk, tolerance = 0.01)
})

test_that("meat yield is converted to weight_gain_kg_day for energy model", {
  # Non-dairy cattle (961): carcass 0.2 t/head => live 0.2/0.55*1000 = 364 kg
  # weight_gain = (364 - 40) / 547.5 = 0.592 kg/day (IPCC cattle defaults).
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,
    ~live_anim_code, ~item_prod_code,
    961L,  "heads",  2000, 2020L, "DZA-1962-2025", NA_character_, "961",
    961L,  "t_head", 0.2,  2020L, "DZA-1962-2025", "961",         "867"
  )
  result <- prepare_livestock_emissions(data)
  expect_true(rlang::has_name(result, "weight_gain_kg_day"))
  expect_equal(
    result$weight_gain_kg_day,
    (0.2 * 1000 / 0.55 - 40) / 547.5,
    tolerance = 0.01
  )
})

test_that("the meat-derived gain reaches growing cohorts only", {
  # The gain is a growth rate to slaughter weight. Breeding cows and bulls are
  # mature and gain nothing over a year (IPCC 2019 Vol 4 Ch 10 p. 10.18).
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,
    ~live_anim_code, ~item_prod_code,
    961L,  "heads",  2000, 2020L, "DZA-1962-2025", NA_character_, "961",
    961L,  "t_head", 0.2,  2020L, "DZA-1962-2025", "961",         "867"
  )
  result <- prepare_livestock_emissions(data, expand_cohorts = TRUE)
  gain <- (0.2 * 1000 / 0.55 - 40) / 547.5
  mature <- dplyr::filter(result, cohort %in% c("Adult Female", "Adult Male"))
  growing <- dplyr::filter(
    result,
    !cohort %in% c("Adult Female", "Adult Male")
  )

  expect_equal(nrow(mature), 2)
  expect_equal(mature$weight_gain_kg_day, c(0, 0))
  expect_equal(
    growing$weight_gain_kg_day,
    rep(gain, nrow(growing)),
    tolerance = 0.01
  )
  expect_equal(sum(result$cohort_heads), 2000)
})

test_that("secondary products under one live_anim_code do not duplicate heads", {
  # Production reports several t_head products for one animal (e.g. raw milk
  # plus a minor dairy product), all sharing the animal's live_anim_code. Only
  # the animal's designated product (Item_Code_product 882 for dairy cattle)
  # must drive the yield; the head row must not fan out across the others.
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,
    ~live_anim_code, ~item_prod_code,
    960L,  "heads",  1000,  2020L, "DZA-1962-2025", NA_character_, "960",
    960L,  "t_head", 5.0,   2020L, "DZA-1962-2025", "960",         "882",
    960L,  "t_head", 0.01,  2020L, "DZA-1962-2025", "960",         "886"
  )
  result <- prepare_livestock_emissions(data)
  expect_equal(nrow(result), 1)
  expect_equal(result$milk_yield_kg_day, 5.0 * 1000 / 365, tolerance = 0.01)
})

test_that("preserves extra columns from input", {
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value, ~weight, ~diet_quality,
    960L,           "heads", 1000,   600,     "High"
  )
  result <- prepare_livestock_emissions(data)
  expect_true(rlang::has_name(result, "weight"))
  expect_true(rlang::has_name(result, "diet_quality"))
  expect_equal(result$weight, 600)
  expect_equal(result$diet_quality, "High")
})

test_that("cohort expansion works", {
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value,
    946L,           "heads", 1000
  )
  result <- prepare_livestock_emissions(
    data,
    expand_cohorts = TRUE
  )
  expect_true(rlang::has_name(result, "cohort"))
  expect_true(rlang::has_name(result, "system"))
  expect_true(nrow(result) > 1)
})

test_that("result pipes to .calc_enteric_ch4_tier1", {
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value,
    960L,           "heads", 1000,
    976L,           "heads", 500
  )
  result <- data |>
    prepare_livestock_emissions() |>
    whep:::.calc_enteric_ch4_tier1()
  expect_true(rlang::has_name(result, "enteric_ch4_tier1"))
  expect_true(all(result$enteric_ch4_tier1 > 0))
})

# whep#1136: a year-scoped primary-production read hands back a data.table,
# because .filter_years() converts, and every dplyr verb in this bridge keeps
# that class, so the frame reached the emission engines as a data.table and
# aborted there. This is an exported function, and the package contract is that
# one returns a tibble; a tibble fixture cannot catch the regression.
test_that("a data.table production table comes back as a tibble", {
  data <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,   ~value,
    2000L, "AUS-1901-2025", 960L,           "heads", 1000,
    2000L, "AUS-1901-2025", 961L,           "heads", 2000
  )

  from_tibble <- prepare_livestock_emissions(data)
  from_dt <- prepare_livestock_emissions(data.table::as.data.table(data))

  expect_true(tibble::is_tibble(from_dt))
  expect_false(data.table::is.data.table(from_dt))
  expect_equal(as.data.frame(from_dt), as.data.frame(from_tibble))
})

# ---- whep#1034: a moved head unit --------------------------------------------

test_that("a moved head unit cannot ship as no livestock", {
  # Same herd, the unit spelled in another vocabulary ("Head").
  # Unguarded, no row passes the head filter and every emission engine
  # downstream receives no animals: the herd sums to exactly zero heads.
  relabelled <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value,
    960L,           "Head",   1000,
    976L,           "Head",   500,
    960L,           "tonnes", 5000
  )
  unguarded <- testthat::with_mocked_bindings(
    prepare_livestock_emissions(relabelled),
    check_labels_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = nrow(unguarded) == 0L && sum(unguarded$heads) == 0,
    guard = prepare_livestock_emissions(relabelled),
    class = "whep_absent_label"
  )
})

test_that("yield rows that tag to no product cannot fall back to defaults", {
  # The milk row's product code arrives in another vocabulary (the CBS milk
  # item rather than FAOSTAT's 882). Unguarded, no yield joins, the head row
  # goes on unchanged, and the energy model would take the species default.
  recoded <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,
    ~live_anim_code, ~item_prod_code,
    960L,  "heads",  1000, 2020L, "DZA-1962-2025", NA_character_, "960",
    960L,  "t_head", 5.0,  2020L, "DZA-1962-2025", "960",         "2848"
  )
  unguarded <- testthat::with_mocked_bindings(
    prepare_livestock_emissions(recoded),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  keyed <- prepare_livestock_emissions(
    dplyr::mutate(recoded, item_prod_code = c("960", "882"))
  )
  expect_true(rlang::has_name(keyed, "milk_yield_kg_day"))
  expect_supplied_guard(
    identity = nrow(unguarded) == 1L &&
      unguarded$heads == 1000 &&
      !rlang::has_name(unguarded, "milk_yield_kg_day"),
    guard = prepare_livestock_emissions(recoded)
  )
})

test_that("a production table with no yield rows is not judged", {
  heads_only <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value, ~live_anim_code, ~item_prod_code,
    960L,           "heads", 1000,   NA_character_,   "960"
  )
  expect_no_error(prepare_livestock_emissions(heads_only))
})

testthat::test_that("weight gain is NA for a species without fattening params", {
  # Poultry has no row in the dressing-fraction table. It must come out NA
  # rather than borrow cattle's 0.55 / 547.5 d (whep#1034). Cattle: live
  # weight 0.3 t / 0.55 = 545.45 kg, gain (545.45 - 40) / 547.5 kg/day.
  animals <- tibble::tribble(
    ~item_cbs_code, ~item_cbs,
    866L, "Cattle",
    1057L, "Poultry Birds"
  )
  meat_yields <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~meat_yield_t_head,
    2010L, "AUS-1901-2025", 866L,           0.3,
    2010L, "AUS-1901-2025", 1057L,          0.002
  )
  result <- whep:::.meat_to_weight_gain(meat_yields, animals)

  testthat::expect_equal(
    result$weight_gain_kg_day[result$item_cbs_code == 866L],
    (300 / 0.55 - 40) / 547.5
  )
  testthat::expect_true(
    is.na(result$weight_gain_kg_day[result$item_cbs_code == 1057L])
  )
})

# whep#1472: sheep, goats and buffalo are designated to their meat (or to no
# product), so their milk `t_head` rows used to be dropped and every milking
# ewe, doe and buffalo cow reached the energy balance with no lactation energy.
.milked_species_fixture <- function() {
  tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,
    ~live_anim_code, ~item_prod_code,
    976L,  "heads",  1000,   2020L, "DZA-1962-2025", NA_character_, "976",
    976L,  "t_head", 0.12,   2020L, "DZA-1962-2025", "976",         "982",
    976L,  "t_head", 0.015,  2020L, "DZA-1962-2025", "976",         "977",
    1016L, "heads",  2000,   2020L, "DZA-1962-2025", NA_character_, "1016",
    1016L, "t_head", 0.06,   2020L, "DZA-1962-2025", "1016",        "1020",
    946L,  "heads",  500,    2020L, "DZA-1962-2025", NA_character_, "946",
    946L,  "t_head", 0.8,    2020L, "DZA-1962-2025", "946",         "951",
    946L,  "t_head", 0.05,   2020L, "DZA-1962-2025", "946",         "947"
  )
}

test_that("sheep, goat and buffalo milk yields are read (whep#1472)", {
  result <- prepare_livestock_emissions(.milked_species_fixture())

  expect_equal(nrow(result), 3L)
  milk <- rlang::set_names(result$milk_yield_kg_day, result$item_cbs_code)
  expect_equal(
    unname(milk[c("976", "1016", "946")]),
    c(0.12, 0.06, 0.8) * 1000 / 365
  )
  # Sheep keep the realised gain of their designated meat.
  expect_equal(
    result$weight_gain_kg_day[result$item_cbs_code == 976L],
    (0.015 * 1000 / 0.45 - 4) / 365
  )
  # Buffalo have no designated product; their meat now gives a realised gain.
  expect_equal(
    result$weight_gain_kg_day[result$item_cbs_code == 946L],
    (0.05 * 1000 / 0.55 - 40) / 547.5
  )
  expect_equal(unique(result$method_milk_yield), "whole_herd")
})

test_that("reported milk goes to the milked cohort and is conserved", {
  result <- prepare_livestock_emissions(
    .milked_species_fixture(),
    expand_cohorts = TRUE
  )
  milked <- result$system %in% "Dairy" & result$cohort %in% "Adult Female"

  # Only milking ewes, does and buffalo cows carry milk.
  expect_true(all(result$milk_yield_kg_day[milked] > 0))
  expect_true(all(result$milk_yield_kg_day[!milked] == 0))
  expect_equal(
    unique(result$method_milk_yield[milked]),
    "milked_cohort"
  )
  # The milk the cohorts carry is the milk FAOSTAT reports, per species.
  carried <- result |>
    dplyr::summarise(
      milk_t = sum(cohort_heads * milk_yield_kg_day) * 365 / 1000,
      .by = item_cbs_code
    ) |>
    dplyr::arrange(item_cbs_code)
  expect_equal(carried$item_cbs_code, c(946L, 976L, 1016L))
  expect_equal(carried$milk_t, c(500 * 0.8, 1000 * 0.12, 2000 * 0.06))
})

test_that("the milking cohorts reach the energy balance with lactation", {
  energy <- .milked_species_fixture() |>
    dplyr::mutate(diet_quality = "Medium") |>
    prepare_livestock_emissions(expand_cohorts = TRUE) |>
    estimate_energy_demand()
  milked <- energy$system %in% "Dairy" & energy$cohort %in% "Adult Female"

  expect_true(all(energy$ne_lactation[milked] > 0))
  expect_true(all(energy$ne_lactation[!milked] == 0))
})

test_that("reported milk with no milked cohort to carry it aborts", {
  shares <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Sheep",      "Meat",  1
  )
  sheep <- .milked_species_fixture() |>
    dplyr::filter(item_cbs_code == 976L)
  expect_error(
    prepare_livestock_emissions(
      sheep,
      expand_cohorts = TRUE,
      system_shares = shares
    ),
    class = "whep_milk_without_milked_cohort"
  )
})

test_that("a species with no cohorts keeps its whole-herd milk yield", {
  camels <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,
    ~live_anim_code, ~item_prod_code,
    1126L, "heads",  100,  2020L, "DZA-1962-2025", NA_character_, "1126",
    1126L, "t_head", 0.4,  2020L, "DZA-1962-2025", "1126",        "1130"
  )
  result <- prepare_livestock_emissions(camels, expand_cohorts = TRUE)

  expect_equal(nrow(result), 1L)
  expect_equal(result$milk_yield_kg_day, 0.4 * 1000 / 365)
  expect_equal(result$method_milk_yield, "whole_herd")
})

test_that("without product codes only the designated product is tagged", {
  # A t_head row with no item_prod_code cannot say whether it is milk or meat,
  # so the co-products added for whep#1472 must not fan it out.
  data <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,    ~live_anim_code,
    976L,           "heads",  1000,   2020L, "DZA-1962-2025", NA_character_,
    976L,           "t_head", 0.015,  2020L, "DZA-1962-2025", "976"
  )
  result <- prepare_livestock_emissions(data)
  expect_equal(nrow(result), 1L)
  expect_false(rlang::has_name(result, "milk_yield_kg_day"))
})

test_that("prepare_livestock_emissions runs purely on polity_code with yields", {
  # Multi-polity milk AND meat yields with zero area_code column. Regression for
  # .meat_to_weight_gain() previously dropping polity_code and causing
  # cross-polity yield fan-out.
  pol_data <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,    ~live_anim_code, ~item_prod_code,
    960L,           "heads",  1000,   2020L, "AUS-1901-2025", NA_character_,   "960",
    960L,           "t_head", 6.0,    2020L, "AUS-1901-2025", "960",           "882",
    961L,           "heads",  2000,   2020L, "AUS-1901-2025", NA_character_,   "961",
    961L,           "t_head", 0.25,   2020L, "AUS-1901-2025", "961",           "867",
    960L,           "heads",  500,    2020L, "IND-1949-2025", NA_character_,   "960",
    960L,           "t_head", 2.0,    2020L, "IND-1949-2025", "960",           "882",
    961L,           "heads",  1500,   2020L, "IND-1949-2025", NA_character_,   "961",
    961L,           "t_head", 0.15,   2020L, "IND-1949-2025", "961",           "867"
  )
  area_map <- c("AUS-1901-2025" = 10L, "IND-1949-2025" = 100L)
  area_data <- pol_data |>
    dplyr::mutate(area_code = unname(area_map[.data$polity_code])) |>
    dplyr::select(-"polity_code")

  res_pol <- prepare_livestock_emissions(pol_data) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  res_area <- prepare_livestock_emissions(area_data) |>
    dplyr::mutate(
      polity_code = ifelse(
        .data$area_code == 10L,
        "AUS-1901-2025",
        "IND-1949-2025"
      )
    ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)

  expect_false("area_code" %in% names(res_pol))
  expect_equal(nrow(res_pol), 4L)
  expect_equal(res_pol$iso3, c("AUS", "AUS", "IND", "IND"))
  expect_equal(res_pol$milk_yield_kg_day, res_area$milk_yield_kg_day)
  expect_equal(res_pol$weight_gain_kg_day, res_area$weight_gain_kg_day)

  # Cohort expansion on pure polity_code matches area_code numerically.
  coh_pol <- prepare_livestock_emissions(pol_data, expand_cohorts = TRUE) |>
    dplyr::arrange(
      .data$polity_code,
      .data$item_cbs_code,
      .data$system,
      .data$cohort
    )
  coh_area <- prepare_livestock_emissions(area_data, expand_cohorts = TRUE) |>
    dplyr::mutate(
      polity_code = ifelse(
        .data$area_code == 10L,
        "AUS-1901-2025",
        "IND-1949-2025"
      )
    ) |>
    dplyr::arrange(
      .data$polity_code,
      .data$item_cbs_code,
      .data$system,
      .data$cohort
    )
  expect_false("area_code" %in% names(coh_pol))
  expect_equal(coh_pol$cohort_heads, coh_area$cohort_heads, tolerance = 1e-12)
  expect_equal(
    coh_pol$weight_gain_kg_day,
    coh_area$weight_gain_kg_day,
    tolerance = 1e-12
  )

  # Boundary-1 promotion of reporting_polity_code without area_code.
  rep_data <- dplyr::rename(pol_data, reporting_polity_code = "polity_code")
  res_rep <- prepare_livestock_emissions(rep_data) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  expect_false("area_code" %in% names(res_rep))
  expect_equal(res_rep$iso3, res_pol$iso3)
  expect_equal(res_rep$weight_gain_kg_day, res_pol$weight_gain_kg_day)

  # Direct regression for .meat_to_weight_gain(): preserves polity_code and
  # reporting_polity_code with zero area_code column.
  animals <- tibble::tribble(~item_cbs_code, ~item_cbs, 961L, "Cattle, non-dairy")
  meat_pol <- tibble::tribble(
    ~year, ~polity_code,    ~reporting_polity_code, ~item_cbs_code, ~meat_yield_t_head,
    2020L, "AUS-1901-2025", "AUS-1901-2025",        961L,           0.25,
    2020L, "IND-1949-2025", "IND-1949-2025",        961L,           0.15
  )
  wg <- whep:::.meat_to_weight_gain(meat_pol, animals)
  expect_true(all(c("polity_code", "reporting_polity_code") %in% names(wg)))
  expect_false("area_code" %in% names(wg))
  expect_equal(wg$polity_code, c("AUS-1901-2025", "IND-1949-2025"))
  expect_equal(wg$reporting_polity_code, c("AUS-1901-2025", "IND-1949-2025"))
  expect_equal(
    wg$weight_gain_kg_day,
    (c(250, 150) / 0.55 - 40) / 547.5,
    tolerance = 1e-12
  )
})

test_that("prepare_livestock_emissions preserves restricted provenance and matches polity ISO3", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value, ~live_anim_code, ~item_prod_code,
    2020L, "DEU-1990-2025", 961L,           "heads",  1000,   NA_integer_,     NA_integer_,
    2020L, "DEU-1990-2025", 961L,           "t_head", 0.30,   961L,            867L,
    2020L, "ESP-1800-2025", 1049L,          "heads",  2000,   NA_integer_,     NA_integer_,
    2020L, "ESP-1800-2025", 1049L,          "t_head", 0.09,   1049L,           1035L
  )
  prod_r <- whep::whep_carry_access(
    dplyr::mutate(prod, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  out_leg <- prepare_livestock_emissions(prod_r, dressing_source = "legacy")
  out_gf <- prepare_livestock_emissions(prod_r, dressing_source = "gleam_fao")
  expect_identical(whep::whep_data_access(out_leg), "restricted")
  expect_identical(whep::whep_data_access(out_gf), "restricted")
  expect_null(attr(out_leg, ".internal.selfref"))
  expect_null(attr(out_gf, ".internal.selfref"))
  expect_equal(out_leg$iso3, c("DEU", "ESP"))

  # Verify .bridge_polity_iso3 parity against polity_regions and polities.
  test_codes <- c(
    "DEU-1990-2025",
    "ESP-1800-2025",
    "F228-1922-1991",
    "NOPE",
    NA
  )
  iso <- whep:::.bridge_polity_iso3(test_codes)
  expect_equal(iso[1:2], c("DEU", "ESP"))
  expect_true(all(is.na(iso[4:5])))
})

# Extended offline bridge, yield-join, and dressing-percentage coverage -------

test_that("prepare_livestock_emissions validates args, preserves iso3, and forwards cohort options", {
  base_d <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value, ~year, ~polity_code,
    960L,           "heads", 1000,   2020L, "DEU-1990-2025"
  )

  expect_error(
    whep::prepare_livestock_emissions(base_d, method_cohorts = "bad"),
    "must be one of"
  )
  expect_error(
    whep::prepare_livestock_emissions(base_d, dressing_source = "bad"),
    "must be one of"
  )

  # Pre-existing iso3 column is preserved without overwriting
  with_iso <- dplyr::mutate(base_d, iso3 = "CUSTOM")
  res_iso <- whep::prepare_livestock_emissions(with_iso)
  expect_identical(res_iso$iso3, "CUSTOM")

  # Legacy area_code + year drops temporary polity_code while setting iso3;
  # area_code without year skips polity resolution and adds no iso3.
  area_yr <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value, ~year, ~area_code,
    960L,           "heads", 1000,   2020L, 79L
  )
  res_ay <- whep::prepare_livestock_emissions(area_yr)
  expect_false("polity_code" %in% names(res_ay))
  expect_identical(res_ay$iso3, "DEU")

  area_no_yr <- dplyr::select(area_yr, -"year")
  res_any <- whep::prepare_livestock_emissions(area_no_yr)
  expect_false("polity_code" %in% names(res_any))
  expect_false("iso3" %in% names(res_any))

  # method_cohorts = "uniform" conserves heads and forwards args cleanly
  res_unif <- whep::prepare_livestock_emissions(
    base_d,
    expand_cohorts = TRUE,
    method_cohorts = "uniform"
  )
  expect_equal(sum(res_unif$cohort_heads), 1000, tolerance = 1e-12)

  # Restricted system_shares propagates restricted access on public data
  sh_rest <- whep::whep_carry_access(
    tibble::tribble(
      ~species_gen, ~system, ~system_share, ~data_access,
      "Cattle",     "Dairy", 1,             "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  res_sh_r <- whep::prepare_livestock_emissions(
    base_d,
    expand_cohorts = TRUE,
    system_shares = sh_rest
  )
  expect_identical(whep::whep_data_access(res_sh_r), "restricted")

  # Mock calculate_cohorts_systems() to verify forwarding without global state
  captured <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    calculate_cohorts_systems = function(
      data,
      system_shares = NULL,
      method_cohorts = "milk_animals"
    ) {
      captured$method <- method_cohorts
      captured$shares <- system_shares
      dplyr::mutate(
        data,
        cohort = "Adult Female",
        system = "Dairy",
        cohort_heads = .data$heads
      )
    }
  )
  out_mock <- whep::prepare_livestock_emissions(
    base_d,
    expand_cohorts = TRUE,
    system_shares = sh_rest,
    method_cohorts = "uniform"
  )
  expect_identical(captured$method, "uniform")
  expect_identical(captured$shares, sh_rest)
  expect_equal(out_mock$cohort_heads, 1000)

  # .as_livestock_tibble() converts plain data.frame and strips .internal.selfref
  df_plain <- as.data.frame(base_d)
  tb_plain <- whep:::.as_livestock_tibble(df_plain)
  expect_true(tibble::is_tibble(tb_plain))
  expect_null(attr(tb_plain, ".internal.selfref"))

  tb_dirty <- base_d
  attr(tb_dirty, ".internal.selfref") <- "stale_ptr"
  tb_clean <- whep:::.as_livestock_tibble(tb_dirty)
  expect_null(attr(tb_clean, ".internal.selfref"))
})

test_that("heads extraction, yield joins, tagging, and mature-gain helpers cover edge branches", {
  # All 5 excluded livestock codes drop cleanly with message
  excl_all <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value,
    1140L,          "heads", 10,
    1150L,          "heads", 20,
    1171L,          "heads", 30,
    1181L,          "heads", 40,
    1190L,          "heads", 50,
    960L,           NA_character_, 99
  )
  expect_message(
    res_ex0 <- whep::prepare_livestock_emissions(excl_all),
    "Excluded 5 rows"
  )
  expect_equal(nrow(res_ex0), 0L)
  expect_true(all(c("heads", "species") %in% names(res_ex0)))

  # 0-row heads + valid t_head yields attaches typed 0-length yield columns
  excl_with_y <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,    ~live_anim_code, ~item_prod_code,
    1181L,          "heads",  500,    2020L, "DEU-1990-2025", NA_character_,   "1181",
    960L,           "t_head", 5.0,    2020L, "DEU-1990-2025", "960",           "882"
  )
  res_ey <- suppressMessages(whep::prepare_livestock_emissions(excl_with_y))
  expect_equal(nrow(res_ey), 0L)
  expect_true(is.double(res_ey$milk_yield_kg_day))
  expect_true(is.character(res_ey$method_milk_yield))

  # Yield extraction without year/polity_code joins on item_cbs_code alone
  no_geo <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~live_anim_code, ~item_prod_code,
    960L,           "heads",  1000,   NA_integer_,     960L,
    960L,           "t_head", 4.0,    960L,            882L
  )
  res_ng <- whep::prepare_livestock_emissions(no_geo)
  expect_equal(res_ng$milk_yield_kg_day, 4.0 * 1000 / 365, tolerance = 1e-12)

  # .join_heads_yields() branches: no extra cols, overlapping col, dup yield keys
  h_base <- tibble::tibble(item_cbs_code = 960L, heads = 1000)
  y_none <- tibble::tibble(item_cbs_code = 960L)
  expect_identical(whep:::.join_heads_yields(h_base, y_none), h_base)

  h_ov <- tibble::tibble(
    item_cbs_code = 960L,
    heads = 1000,
    milk_yield_kg_day = 1.0
  )
  y_ov <- tibble::tibble(item_cbs_code = 960L, milk_yield_kg_day = 2.0)
  res_ov <- whep:::.join_heads_yields(h_ov, y_ov)
  expect_true(all(
    c("milk_yield_kg_day.x", "milk_yield_kg_day.y") %in% names(res_ov)
  ))

  y_dup <- tibble::tibble(
    item_cbs_code = c(960L, 960L),
    milk_yield_kg_day = c(10, 12)
  )
  res_dup <- whep:::.join_heads_yields(h_base, y_dup)
  expect_equal(nrow(res_dup), 2L)
  expect_equal(res_dup$milk_yield_kg_day, c(10, 12))

  # .tag_yields_to_animal_product(): numeric vs character + duplicate map fallback
  pm_std <- whep:::.yield_product_map(whep::animals_codes)
  yr_num <- tibble::tribble(
    ~live_anim_code, ~item_prod_code, ~value,
    960,             882,             5.0,
    976,             982,             0.12
  )
  yr_chr <- dplyr::mutate(
    yr_num,
    live_anim_code = as.character(.data$live_anim_code),
    item_prod_code = as.character(.data$item_prod_code)
  )
  t_num <- whep:::.tag_yields_to_animal_product(yr_num, pm_std)
  t_chr <- whep:::.tag_yields_to_animal_product(yr_chr, pm_std)
  expect_identical(t_num$Liv_prod_cat, t_chr$Liv_prod_cat)

  pm_dup <- dplyr::bind_rows(pm_std[1L, ], pm_std[1L, ])
  yr_nopr <- tibble::tibble(
    live_anim_code = pm_std$item_cbs_code[1L],
    value = 1.0
  )
  t_dup_np <- whep:::.tag_yields_to_animal_product(
    yr_nopr,
    dplyr::mutate(pm_dup, designated = TRUE)
  )
  expect_equal(nrow(t_dup_np), 2L)

  yr_pr <- tibble::tibble(
    live_anim_code = pm_std$item_cbs_code[1L],
    item_prod_code = pm_std$Item_Code_product[1L],
    value = 1.0
  )
  t_dup_pr <- whep:::.tag_yields_to_animal_product(yr_pr, pm_dup)
  expect_equal(nrow(t_dup_pr), 2L)

  # .drop_mature_weight_gain(): missing col early return & growing-only pass
  no_wg <- tibble::tibble(
    cohort = c("Adult Female", "Calves"),
    heads = c(10, 5)
  )
  expect_identical(whep:::.drop_mature_weight_gain(no_wg), no_wg)

  grow_only <- tibble::tibble(
    cohort = c("Calves", "Heifers"),
    weight_gain_kg_day = c(0.6, 0.5)
  )
  res_go <- whep:::.drop_mature_weight_gain(grow_only)
  expect_equal(res_go$weight_gain_kg_day, c(0.6, 0.5))
})

test_that(".meat_to_weight_gain and .resolve_dressing_meat handle birth-weight floor, NAs, and reporting_polity_code", {
  # Live weight <= birth weight (0.01 t / 0.55 = 18.18 kg <= 40 kg) -> NA gain;
  # NA meat yield -> NA gain; unknown item_cbs_code -> NA dressing & unsourced
  meat_edge <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~meat_yield_t_head,
    2020L, "DEU-1990-2025", 961L,           0.01,
    2020L, "DEU-1990-2025", 961L,           NA_real_,
    2020L, "DEU-1990-2025", 99999L,         0.20,
    2020L, NA_character_,   961L,           0.30,
    2020L, "",              1049L,          0.09
  )
  out_leg <- whep:::.meat_to_weight_gain(
    meat_edge,
    whep::animals_codes,
    dressing_source = "legacy"
  )
  expect_equal(out_leg$dressing_pct[1:2], c(0.55, 0.55))
  expect_true(all(is.na(out_leg$weight_gain_kg_day[1:3])))
  expect_true(is.na(out_leg$dressing_pct[3L]))
  expect_identical(out_leg$method_dressing_pct[3L], "unsourced")
  expect_gt(out_leg$weight_gain_kg_day[4L], 0)

  out_gf <- whep:::.meat_to_weight_gain(
    meat_edge,
    whep::animals_codes,
    dressing_source = "gleam_fao"
  )
  expect_true(all(is.na(out_gf$weight_gain_kg_day[1:3])))
  expect_identical(
    out_gf$method_dressing_pct,
    c(
      "gleam_region",
      "gleam_region",
      "unsourced",
      "gleam_global_median",
      "gleam_global_median"
    )
  )

  # reporting_polity_code drives country/region dressing lookup without polity_code
  meat_rep <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~meat_yield_t_head,
    2020L, "DEU-1990-2025",        1049L,          0.095,
    2020L, "NGA-1961-2025",        961L,           0.130
  )
  out_rep <- whep:::.meat_to_weight_gain(
    meat_rep,
    whep::animals_codes,
    dressing_source = "gleam_fao"
  )
  expect_equal(out_rep$dressing_pct, c(0.774, 0.47), tolerance = 1e-12)
  expect_identical(
    out_rep$method_dressing_pct,
    c("gleam_country", "gleam_region")
  )

  # gleam_fao + expand_cohorts zeroes mature cohorts and conserves heads
  prod_gf <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,    ~live_anim_code, ~item_prod_code,
    961L,           "heads",  1200,   2020L, "NGA-1961-2025", NA_character_,   "961",
    961L,           "t_head", 0.130,  2020L, "NGA-1961-2025", "961",           "867"
  )
  exp_gf <- whep::prepare_livestock_emissions(
    prod_gf,
    expand_cohorts = TRUE,
    dressing_source = "gleam_fao"
  )
  expected_g <- (0.130 * 1000 / 0.47 - 40) / 547.5
  mat_rows <- dplyr::filter(
    exp_gf,
    .data$cohort %in% c("Adult Female", "Adult Male")
  )
  grw_rows <- dplyr::filter(
    exp_gf,
    !.data$cohort %in% c("Adult Female", "Adult Male")
  )
  expect_equal(sum(exp_gf$cohort_heads), 1200, tolerance = 1e-12)
  expect_equal(mat_rows$weight_gain_kg_day, c(0, 0))
  expect_equal(
    grw_rows$weight_gain_kg_day,
    rep(expected_g, nrow(grw_rows)),
    tolerance = 1e-12
  )
  expect_true(all(exp_gf$method_dressing_pct == "gleam_region"))
})

test_that("get_carcass_dressing_pct direct schema, 5-tier lookup, aliases, and helper invariants hold", {
  # Catalog structural invariants
  cat_gf <- whep::get_carcass_dressing_pct(source = "gleam_fao")
  cat_lg <- whep::get_carcass_dressing_pct(source = "legacy")
  expect_equal(nrow(cat_lg), 5L)
  expect_setequal(
    unique(cat_gf$species),
    whep:::.canonical_dressing_species()
  )

  # All 6 GLEAM species carry exactly 10 GLEAM regional rows; WE pig regional
  # value equals the median of the WE country pig rows (with U.K. -> GBR).
  reg_rows <- dplyr::filter(
    cat_gf,
    .data$dressing_source_scope == "gleam_region"
  )
  reg_counts <- dplyr::count(reg_rows, .data$species)
  expect_true(all(reg_counts$n == 10L))
  we_cty <- dplyr::filter(
    cat_gf,
    .data$species == "Pigs",
    .data$dressing_source_scope == "country",
    .data$gleam_region == "Western Europe"
  )
  we_reg <- dplyr::filter(
    reg_rows,
    .data$species == "Pigs",
    .data$gleam_region == "Western Europe"
  )
  expect_true("GBR-1921-2025" %in% we_cty$polity_code)
  expect_equal(
    we_reg$dressing_pct,
    stats::median(we_cty$dressing_pct),
    tolerance = 1e-12
  )

  # species = NULL with polity_code resolves all 16 canonical species
  all_deu <- whep::get_carcass_dressing_pct(polity_code = "DEU-1990-2025")
  expect_equal(nrow(all_deu), 16L)
  expect_setequal(all_deu$species, whep:::.canonical_dressing_species())

  # Empty species or empty polity_code returns typed 0-row result
  e_sp <- whep::get_carcass_dressing_pct(species = character(0))
  e_pl <- whep::get_carcass_dressing_pct(
    species = "Cattle",
    polity_code = character(0)
  )
  expect_equal(nrow(e_sp), 0L)
  expect_equal(nrow(e_pl), 0L)
  expect_identical(names(e_sp), names(cat_gf))

  # Blank / NA polity_code resolves to GLOBAL, and duplicate normalized aliases
  # hit .resolve_dressing_pairs() deduplication (nu < n) with exact parity.
  glob_na <- whep::get_carcass_dressing_pct(
    species = c("Cattle", "Cattle, dairy", "Pigs", "Swine"),
    polity_code = c(NA_character_, "")
  )
  expect_equal(nrow(glob_na), 8L)
  expect_true(all(glob_na$polity_code == "GLOBAL"))
  expect_true(all(glob_na$dressing_source_scope == "global_median"))
  expect_equal(glob_na$dressing_pct[1L], glob_na$dressing_pct[3L])
  expect_equal(glob_na$dressing_pct[5L], glob_na$dressing_pct[7L])

  # 5-tier lookup order: country exact, ISO3 epoch, gleam_region,
  # global_median, then unsourced.
  tier_check <- whep::get_carcass_dressing_pct(
    species = c("Pigs", "Cattle", "Ducks", "Asses"),
    polity_code = c(
      "DEU-1990-2025",
      "DEU-1949-1990",
      "IRN-1828-2025",
      "ZZZ-2020-2025"
    )
  )
  pick_scope <- function(sp, pol) {
    dplyr::filter(
      tier_check,
      .data$species == sp,
      .data$polity_code == pol
    )$dressing_source_scope
  }
  expect_identical(pick_scope("Pigs", "DEU-1990-2025"), "country")
  expect_identical(pick_scope("Pigs", "DEU-1949-1990"), "country")
  expect_identical(pick_scope("Cattle", "DEU-1990-2025"), "gleam_region")
  expect_identical(pick_scope("Cattle", "ZZZ-2020-2025"), "global_median")
  expect_identical(pick_scope("Ducks", "IRN-1828-2025"), "country")
  expect_identical(pick_scope("Ducks", "ZZZ-2020-2025"), "global_median")
  expect_identical(pick_scope("Asses", "DEU-1990-2025"), "unsourced")

  # Direct helper checks: .dressing_species_key, .dressing_method_label,
  # and .bridge_polity_iso3 empty + .polity_iso3_vec() fallback
  expect_identical(whep:::.dressing_species_key(character(0)), character(0))
  expect_identical(
    whep:::.dressing_species_key(c(
      "  buffalo ",
      "Goose",
      "Rabbits and hares",
      "Llamas",
      "Alpacas",
      "Camels",
      "Donkeys",
      "Mules",
      "Mules and asses",
      "Rodents, other",
      NA_character_
    )),
    c(
      "Buffaloes",
      "Geese",
      "Rabbits",
      "Camelids, other",
      "Camelids, other",
      "Camels",
      "Asses",
      "Mules",
      "Mules and asses",
      "Rodents, other",
      NA_character_
    )
  )

  lbl_in <- tibble::tribble(
    ~dressing_source_scope, ~source,
    "country",              "FAO (2022) GLEAM 3.0 Supplement S1",
    "gleam_region",         "FAO (2022) GLEAM 3.0 Supplement S1",
    "global_median",        "FAO (2022) GLEAM 3.0 Supplement S1",
    "country",              "FAO (2000) Technical Conversion Factors",
    "global_median",        "FAO (2000) Technical Conversion Factors",
    "unsourced",            "none"
  )
  expect_identical(
    whep:::.dressing_method_label(lbl_in, "gleam_fao"),
    c(
      "gleam_country",
      "gleam_region",
      "gleam_global_median",
      "fao_tcf_country",
      "fao_tcf_global_median",
      "unsourced"
    )
  )
  expect_identical(
    whep:::.dressing_method_label(
      tibble::tibble(
        dressing_source_scope = c("legacy_species", "unsourced"),
        source = c("legacy", "none")
      ),
      "legacy"
    ),
    c("legacy", "unsourced")
  )

  expect_identical(whep:::.bridge_polity_iso3(character(0)), character(0))
  testthat::local_mocked_bindings(
    .polity_iso3_vec = function(x) {
      ifelse(x == "SYN-1900-1950", "SYN", NA_character_)
    }
  )
  expect_identical(
    whep:::.bridge_polity_iso3(c("DEU-1990-2025", "SYN-1900-1950", NA)),
    c("DEU", "SYN", NA_character_)
  )

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(cat_gf, "species")
  pointblank::expect_col_exists(cat_gf, "dressing_pct")
  pointblank::expect_col_exists(cat_gf, "dressing_source_scope")
  pointblank::expect_col_vals_in_set(
    cat_gf,
    "dressing_source_scope",
    c("country", "gleam_region", "global_median", "unsourced")
  )
  pointblank::expect_col_vals_between(
    dplyr::filter(cat_gf, !is.na(.data$dressing_pct)),
    "dressing_pct",
    left = 0,
    right = 1,
    inclusive = c(FALSE, FALSE)
  )
  pointblank::expect_col_vals_in_set(
    cat_lg,
    "dressing_source_scope",
    "legacy_species"
  )
})

test_that("prepare_livestock_emissions overwrites pre-existing species cleanly", {
  base_in <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,    ~live_anim_code, ~item_prod_code,
    946L,           "heads",  1000,   2020L, "DEU-1990-2025", NA_character_,   "946",
    961L,           "heads",  2000,   2020L, "DEU-1990-2025", NA_character_,   "961",
    961L,           "t_head", 0.25,   2020L, "DEU-1990-2025", "961",           "867"
  )
  with_sp <- dplyr::mutate(
    base_in,
    species = c("stale_buffalo", NA_character_, "unused_yield")
  )

  res_plain <- whep::prepare_livestock_emissions(base_in)
  res_with <- whep::prepare_livestock_emissions(with_sp)

  expect_true("species" %in% names(res_with))
  expect_false(any(c("species.x", "species.y") %in% names(res_with)))
  expect_identical(res_with, res_plain)
  expect_identical(res_with$species, c("Buffalo", "Cattle, non-dairy"))

  coh_plain <- whep::prepare_livestock_emissions(base_in, expand_cohorts = TRUE)
  coh_with <- whep::prepare_livestock_emissions(with_sp, expand_cohorts = TRUE)
  expect_false(any(c("species.x", "species.y") %in% names(coh_with)))
  expect_equal(coh_with, coh_plain)
  expect_equal(sum(coh_with$cohort_heads), 3000, tolerance = 1e-12)

  # 0-row kept output with pre-existing species also keeps single typed column
  excl_sp <- tibble::tibble(
    item_cbs_code = 1181L,
    unit = "heads",
    value = 50,
    species = "Bees"
  )
  res_empty <- suppressMessages(whep::prepare_livestock_emissions(excl_sp))
  expect_equal(nrow(res_empty), 0L)
  expect_true("species" %in% names(res_empty))
  expect_false(any(c("species.x", "species.y") %in% names(res_empty)))
  expect_true(is.character(res_empty$species))
})

test_that(".dressing_species_key guards guinea pigs, horse beans, and all non-animal items", {
  canon <- whep:::.canonical_dressing_species()

  # Guinea pigs are Andean rodents (FAOSTAT 1151), never Pigs.
  gp_labels <- c(
    "Guinea pig",
    "Guinea pigs",
    "guinea-pig",
    "Meat of guinea pigs"
  )
  expect_identical(
    whep:::.dressing_species_key(gp_labels),
    rep("Rodents, other", length(gp_labels))
  )
  gp_gf <- whep::get_carcass_dressing_pct(
    species = "Guinea pigs",
    polity_code = "DEU-1990-2025",
    source = "gleam_fao"
  )
  gp_lg <- whep::get_carcass_dressing_pct(
    species = "Guinea pigs",
    polity_code = "DEU-1990-2025",
    source = "legacy"
  )
  expect_identical(gp_gf$species, "Rodents, other")
  expect_true(is.na(gp_gf$dressing_pct))
  expect_identical(gp_gf$dressing_source_scope, "unsourced")
  expect_identical(gp_lg$species, "Rodents, other")
  expect_true(is.na(gp_lg$dressing_pct))
  expect_identical(gp_lg$dressing_source_scope, "unsourced")

  # Plant/crop compound names containing "horse" or "pigeon" stay non-canonical.
  crop_traps <- c(
    "Broad beans and horse beans, dry",
    "Broad beans and horse beans, green",
    "Broad beans, horse beans, dry",
    "Horse beans",
    "Horse gram",
    "Horse radish",
    "Horse chestnut",
    "Pigeon peas, dry"
  )
  crop_keys <- whep:::.dressing_species_key(crop_traps)
  expect_false(any(crop_keys %in% canon))
  expect_identical(crop_keys, crop_traps)
  crop_gf <- whep::get_carcass_dressing_pct(
    species = crop_traps[c(1L, 2L, 8L)],
    polity_code = "DEU-1990-2025",
    source = "gleam_fao"
  )
  expect_true(all(is.na(crop_gf$dressing_pct)))
  expect_true(all(crop_gf$dressing_source_scope == "unsourced"))

  # Legitimate livestock/meat/carcass labels stay identical.
  expect_identical(
    whep:::.dressing_species_key(c(
      "Horses",
      "Horse meat, fresh or chilled",
      "Pigs",
      "Pigmeat",
      "Meat of pig with the bone, fresh or chilled",
      "Rodents, other"
    )),
    c("Horses", "Horses", "Pigs", "Pigs", "Pigs", "Rodents, other")
  )

  # Package-wide sweep: zero non-animal crop/plant labels across items_prod,
  # items_full, cft_mapping, and crops_manure_n match any livestock species.
  if_non <- whep::items_full[
    !(whep::items_full$group %in%
      c("Livestock", "Livestock products", "Draught")),
    ,
    drop = FALSE
  ]
  non_animal <- unique(stats::na.omit(c(
    whep::items_prod$item_prod_name[
      whep::items_prod$item_type == "crop_product"
    ],
    if_non$item_cbs,
    if_non$proc,
    if_non$Name_biomass,
    whep::cft_mapping$item_prod_name,
    whep::cft_mapping$cft_name,
    whep::crops_manure_n$Crop_name
  )))
  expect_gt(length(non_animal), 500L)
  na_keys <- whep:::.dressing_species_key(non_animal)
  expect_identical(non_animal[na_keys %in% canon], character(0))
})

test_that(".extract_production_yields excludes Eggs from meat-yield routing", {
  egg_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2010L, "DEU-1990-2025", 1052L,          NA_integer_,     1052L,           "heads",  1000,
    2010L, "DEU-1990-2025", 2744L,          1052L,           1062L,           "t_head", 0.015
  )
  expect_null(
    whep:::.extract_production_yields(
      egg_only,
      whep::animals_codes,
      dressing_source = "legacy"
    )
  )
  expect_null(
    whep:::.extract_production_yields(
      egg_only,
      whep::animals_codes,
      dressing_source = "gleam_fao"
    )
  )

  # Mixed production table: cattle meat and duck meat still route as meat,
  # while layer egg yield is never given Chicken dressing_pct or weight gain.
  mixed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2010L, "DEU-1990-2025", 961L,           NA_integer_,     961L,            "heads",  500,
    2010L, "DEU-1990-2025", 2731L,          961L,            867L,            "t_head", 0.30,
    2010L, "DEU-1990-2025", 1068L,          NA_integer_,     1068L,           "heads",  200,
    2010L, "DEU-1990-2025", 2734L,          1068L,           1069L,           "t_head", 0.002,
    2010L, "DEU-1990-2025", 1052L,          NA_integer_,     1052L,           "heads",  1000,
    2010L, "DEU-1990-2025", 2744L,          1052L,           1062L,           "t_head", 0.015
  )
  for (src in c("legacy", "gleam_fao")) {
    out <- whep::prepare_livestock_emissions(mixed, dressing_source = src)
    layer_row <- out[out$item_cbs_code == 1052L, , drop = FALSE]
    cattle_row <- out[out$item_cbs_code == 961L, , drop = FALSE]
    duck_row <- out[out$item_cbs_code == 1068L, , drop = FALSE]

    expect_true(is.na(layer_row$dressing_pct))
    expect_true(is.na(layer_row$weight_gain_kg_day))
    expect_true(is.na(layer_row$method_dressing_pct))
    expect_true(is.finite(cattle_row$dressing_pct))
    expect_true(is.finite(cattle_row$weight_gain_kg_day))
    if (identical(src, "gleam_fao")) {
      expect_true(is.finite(duck_row$dressing_pct))
    }
  }
})
