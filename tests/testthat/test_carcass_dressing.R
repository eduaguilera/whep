# Tests for unified carcass dressing percentages (whep#1937) and opt-in
# dressing_source in prepare_livestock_emissions() / .meat_to_weight_gain().

test_that("carcass_dressing_percentages.csv satisfies integrity invariants", {
  tbl <- whep::whep_coef_table("carcass_dressing_percentages")

  required <- c(
    "species",
    "polity_code",
    "dressing_pct",
    "source",
    "source_page_or_table",
    "n_countries",
    "notes"
  )
  expect_true(all(required %in% names(tbl)))
  expect_false(any(is.na(tbl$species) | tbl$species == ""))
  expect_false(any(is.na(tbl$polity_code) | tbl$polity_code == ""))
  expect_equal(
    nrow(tbl),
    nrow(dplyr::distinct(tbl, species, polity_code))
  )

  # Every non-NA row is strictly inside (0, 1) and carries real provenance.
  sourced <- dplyr::filter(tbl, !is.na(dressing_pct))
  expect_gt(nrow(sourced), 200L)
  expect_true(all(sourced$dressing_pct > 0 & sourced$dressing_pct < 1))
  expect_false(any(is.na(sourced$source) | sourced$source %in% c("", "none")))
  expect_false(any(
    is.na(sourced$source_page_or_table) |
      sourced$source_page_or_table %in% c("", "none")
  ))
  expect_true(all(sourced$n_countries >= 1L))

  # Every country row's polity_code is a verified whep::polities code.
  country_rows <- dplyr::filter(tbl, polity_code != "GLOBAL")
  expect_true(all(country_rows$polity_code %in% whep::polities$polity_code))
  expect_true(all(country_rows$n_countries == 1L))
  expect_false(any(is.na(country_rows$dressing_pct)))

  # Every sourced GLOBAL row equals the exact median of its country rows.
  global_sourced <- dplyr::filter(
    tbl,
    polity_code == "GLOBAL",
    !is.na(dressing_pct)
  )
  recomputed <- country_rows |>
    dplyr::summarise(
      expected_pct = round(stats::median(dressing_pct), 4),
      expected_n = dplyr::n(),
      .by = species
    )
  joined <- dplyr::inner_join(global_sourced, recomputed, by = "species")
  expect_equal(nrow(joined), 6L)
  expect_equal(joined$dressing_pct, joined$expected_pct, tolerance = 1e-12)
  expect_equal(joined$n_countries, joined$expected_n)

  # Exact verified FAO TCF country counts for the six minor species.
  counts <- rlang::set_names(joined$n_countries, joined$species)
  expect_equal(
    counts[c("Ducks", "Geese", "Turkeys", "Rabbits", "Camels", "Horses")],
    c(
      Ducks = 7L,
      Geese = 4L,
      Turkeys = 57L,
      Rabbits = 50L,
      Camels = 32L,
      Horses = 72L
    )
  )

  # Unsourced species are declared explicitly as NA with n_countries == 0.
  unsourced <- dplyr::filter(tbl, is.na(dressing_pct))
  expect_setequal(
    unsourced$species,
    c("Asses", "Mules", "Camelids, other", "Rodents, other")
  )
  expect_true(all(unsourced$polity_code == "GLOBAL"))
  expect_true(all(unsourced$n_countries == 0L))
})

test_that("get_carcass_dressing_pct() returns the full unified catalog", {
  cat_tbl <- whep::get_carcass_dressing_pct()

  expect_s3_class(cat_tbl, "tbl_df")
  expect_setequal(
    unique(cat_tbl$species),
    c(
      "Cattle",
      "Buffaloes",
      "Sheep",
      "Goats",
      "Pigs",
      "Chicken",
      "Ducks",
      "Geese",
      "Turkeys",
      "Rabbits",
      "Camels",
      "Horses",
      "Asses",
      "Mules",
      "Camelids, other",
      "Rodents, other"
    )
  )
  non_na <- dplyr::filter(cat_tbl, !is.na(dressing_pct))
  expect_true(all(non_na$dressing_pct > 0 & non_na$dressing_pct < 1))
  # Monaco's 0% placeholder in GLEAM was mapped to NA (#1572) and must not
  # enter country-specific pig rows.
  mco_country <- dplyr::filter(
    cat_tbl,
    polity_code == "MCO-1800-2025",
    dressing_source_scope == "country"
  )
  expect_equal(nrow(mco_country), 0L)
})

test_that("get_carcass_dressing_pct() uses country and regional GLEAM values", {
  # Country-specific Western European industrial pigs from GLEAM Table S.9.1.
  pigs <- whep::get_carcass_dressing_pct(
    species = "Pigs",
    polity_code = c(
      "BEL-1831-2025",
      "AUT-1919-2025",
      "DEU-1990-2025",
      "FRA-1919-2025",
      "ESP-1800-2025",
      "GBR-1921-2025",
      "SWE-1905-2025",
      "USA-1959-2025"
    )
  )
  expect_equal(
    pigs$dressing_pct,
    c(0.800, 0.781, 0.774, 0.765, 0.756, 0.759, 0.746, 0.750),
    tolerance = 1e-12
  )
  expect_equal(
    pigs$dressing_source_scope,
    c(rep("country", 7L), "gleam_region")
  )

  # Regional GLEAM variation for Cattle (Beef mean), Sheep, Goats, Chicken.
  cattle <- whep::get_carcass_dressing_pct(
    species = "Cattle, non-dairy",
    polity_code = c("DEU-1990-2025", "IND-1949-2025", "NGA-1961-2025")
  )
  expect_equal(
    cattle$dressing_pct,
    c(mean(c(55, 55, 60)), mean(c(50, 50, 55)), 47) / 100,
    tolerance = 1e-12
  )
  expect_equal(cattle$dressing_source_scope, rep("gleam_region", 3L))

  sheep <- whep::get_carcass_dressing_pct(
    species = "Sheep",
    polity_code = c("USA-1959-2025", "DEU-1990-2025", "NGA-1961-2025")
  )
  expect_equal(sheep$dressing_pct, c(0.55, 0.48, 0.45), tolerance = 1e-12)

  # Historical epoch of a reported country resolves via ISO3 to country row.
  hist_pig <- whep::get_carcass_dressing_pct("Swine", "DEU-1949-1990")
  expect_equal(hist_pig$dressing_pct, 0.774, tolerance = 1e-12)
  expect_equal(hist_pig$dressing_source_scope, "country")

  # Unmapped/RoW polity falls back cleanly to global median.
  row_cattle <- whep::get_carcass_dressing_pct("Cattle", "ROW-1850-2025")
  expect_equal(row_cattle$dressing_source_scope, "global_median")
  expect_equal(row_cattle$dressing_pct, mean(c(50, 50, 55)) / 100)
})

test_that("get_carcass_dressing_pct() returns verified FAO TCF minor values", {
  # Spot-check primary FAO TCF country pages verified from tcf.pdf.
  iran <- whep::get_carcass_dressing_pct(
    species = c("Ducks", "Geese", "Turkeys", "Camels"),
    polity_code = "IRN-1828-2025"
  )
  expect_equal(iran$dressing_pct, c(0.80, 0.78, 0.75, 0.50), tolerance = 1e-12)
  expect_true(all(iran$dressing_source_scope == "country"))
  expect_true(all(iran$source_page_or_table == "p. 386"))

  egypt <- whep::get_carcass_dressing_pct(
    species = c("Turkeys", "Rabbits and hares", "Camels"),
    polity_code = "EGY-1979-2025"
  )
  expect_equal(egypt$dressing_pct, c(0.74, 0.66, 0.47), tolerance = 1e-12)
  expect_true(all(egypt$dressing_source_scope == "country"))
  expect_true(all(egypt$source_page_or_table == "p. 45"))

  # Historical epoch matching for FAO TCF (SAU-2000-2025 -> SAU-1924-2000 p.459)
  sau_camel <- whep::get_carcass_dressing_pct("Camels", "SAU-2000-2025")
  expect_equal(sau_camel$dressing_pct, 0.49, tolerance = 1e-12)
  expect_equal(sau_camel$dressing_source_scope, "country")
  expect_equal(sau_camel$source_page_or_table, "p. 459")

  # Global medians for countries not reporting that minor species in FAO TCF.
  globals <- whep::get_carcass_dressing_pct(
    species = c("Ducks", "Geese", "Turkeys", "Rabbits", "Camels", "Horses")
  )
  expect_equal(
    globals$dressing_pct,
    c(0.75, 0.75, 0.76, 0.675, 0.47, 0.50),
    tolerance = 1e-12
  )
  expect_true(all(globals$dressing_source_scope == "global_median"))
})

test_that("unsourced species return explicit NA and never borrow siblings", {
  unsourced <- whep::get_carcass_dressing_pct(
    species = c(
      "Asses",
      "Donkeys",
      "Mules",
      "Mules and Asses",
      "Camelids, other",
      "Llamas",
      "Alpacas",
      "Rodents, other",
      "Poultry Birds"
    ),
    polity_code = "PER-1942-2025"
  )
  expect_true(all(is.na(unsourced$dressing_pct)))
  expect_true(all(unsourced$dressing_source_scope == "unsourced"))
  expect_true(all(unsourced$source == "none"))

  # Confirm Camels itself IS sourced while Camelids, other stays NA.
  both <- whep::get_carcass_dressing_pct(
    species = c("Camels", "Camelids, other"),
    polity_code = "EGY-1979-2025"
  )
  expect_equal(both$dressing_pct[1], 0.47)
  expect_true(is.na(both$dressing_pct[2]))
})

test_that("get_carcass_dressing_pct() validates arguments and legacy mode", {
  leg <- whep::get_carcass_dressing_pct(source = "legacy")
  expect_equal(nrow(leg), 5L)
  expect_equal(
    rlang::set_names(leg$dressing_pct, leg$species)[
      c("Cattle", "Buffaloes", "Sheep", "Goats", "Pigs")
    ],
    c(Cattle = 0.55, Buffaloes = 0.55, Sheep = 0.45, Goats = 0.45, Pigs = 0.75)
  )

  leg_duck <- whep::get_carcass_dressing_pct("Ducks", source = "legacy")
  expect_true(is.na(leg_duck$dressing_pct))
  expect_equal(leg_duck$dressing_source_scope, "unsourced")

  expect_error(
    whep::get_carcass_dressing_pct(source = "invalid_source"),
    "must be one of"
  )
  expect_error(
    whep::get_carcass_dressing_pct(species = 123),
    "character vector"
  )
  expect_error(
    whep::get_carcass_dressing_pct(polity_code = 123),
    "character vector"
  )
  expect_equal(nrow(whep::get_carcass_dressing_pct(species = character(0))), 0L)
})

test_that("legacy default keeps bit-for-bit parity with origin/main formula", {
  meat <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~meat_yield_t_head,
    2020L, "DEU-1990-2025", 961L,           0.320,
    2020L, "NGA-1961-2025", 961L,           0.130,
    2020L, "IND-1949-2025", 946L,           0.140,
    2020L, "USA-1959-2025", 976L,           0.030,
    2020L, "DEU-1990-2025", 1016L,          0.016,
    2020L, "BEL-1831-2025", 1049L,          0.095,
    2020L, "IRN-1828-2025", 1068L,          0.002,
    2020L, "PER-1942-2025", 1157L,          0.035
  )

  # Exact origin/main formula for the 5 legacy species.
  expected_wg <- c(
    (0.320 * 1000 / 0.55 - 40) / 547.5,
    (0.130 * 1000 / 0.55 - 40) / 547.5,
    (0.140 * 1000 / 0.55 - 40) / 547.5,
    (0.030 * 1000 / 0.45 - 4) / 365.0,
    (0.016 * 1000 / 0.45 - 3) / 365.0,
    (0.095 * 1000 / 0.75 - 1.5) / 183.0,
    NA_real_,
    NA_real_
  )

  res_default <- whep:::.meat_to_weight_gain(meat, whep::animals_codes)
  res_legacy <- whep:::.meat_to_weight_gain(
    meat,
    whep::animals_codes,
    dressing_source = "legacy"
  )

  expect_identical(res_default, res_legacy)
  expect_identical(res_default$weight_gain_kg_day, expected_wg)
  expect_equal(
    res_default$method_dressing_pct,
    c(rep("legacy", 6L), "unsourced", "unsourced")
  )
})

test_that("opt-in gleam_fao flows through bridge and Tier 2 energy model", {
  prod <- tibble::tribble(
    ~item_cbs_code, ~unit,    ~value, ~year, ~polity_code,    ~live_anim_code, ~item_prod_code, ~diet_quality,
    961L,           "heads",  1000,   2020L, "DEU-1990-2025", NA_character_,   "961",           "High",
    961L,           "t_head", 0.320,  2020L, "DEU-1990-2025", "961",           "867",           "High",
    961L,           "heads",  1000,   2020L, "NGA-1961-2025", NA_character_,   "961",           "Low",
    961L,           "t_head", 0.130,  2020L, "NGA-1961-2025", "961",           "867",           "Low",
    1049L,          "heads",  500,    2020L, "BEL-1831-2025", NA_character_,   "1049",          "High",
    1049L,          "t_head", 0.095,  2020L, "BEL-1831-2025", "1049",          "1035",          "High",
    1049L,          "heads",  500,    2020L, "SWE-1905-2025", NA_character_,   "1049",          "High",
    1049L,          "t_head", 0.090,  2020L, "SWE-1905-2025", "1049",          "1035",          "High",
    1068L,          "heads",  200,    2020L, "IRN-1828-2025", NA_character_,   "1068",          "High",
    1068L,          "t_head", 0.002,  2020L, "IRN-1828-2025", "1068",          "1069",          "High"
  )

  prep_leg <- whep::prepare_livestock_emissions(
    prod,
    dressing_source = "legacy"
  )
  prep_gf <- whep::prepare_livestock_emissions(
    prod,
    dressing_source = "gleam_fao"
  )

  # Different countries get distinct GLEAM / FAO TCF dressing percentages.
  gf_key <- rlang::set_names(
    prep_gf$dressing_pct,
    paste(prep_gf$polity_code, prep_gf$item_cbs_code, sep = "_")
  )
  expect_equal(unname(gf_key["DEU-1990-2025_961"]), mean(c(55, 55, 60)) / 100)
  expect_equal(unname(gf_key["NGA-1961-2025_961"]), 0.47)
  expect_equal(unname(gf_key["BEL-1831-2025_1049"]), 0.80)
  expect_equal(unname(gf_key["SWE-1905-2025_1049"]), 0.746)
  expect_equal(unname(gf_key["IRN-1828-2025_1068"]), 0.80)

  # Ducks get sourced dressing_pct under gleam_fao, NA weight_gain (no invented
  # fattening days), and fao_tcf_country provenance.
  duck_gf <- dplyr::filter(prep_gf, item_cbs_code == 1068L)
  expect_equal(duck_gf$dressing_pct, 0.80)
  expect_true(is.na(duck_gf$weight_gain_kg_day))
  expect_equal(duck_gf$method_dressing_pct, "fao_tcf_country")

  # Tier 2 NE_growth and Gross Energy shift in expected directions for Cattle:
  # NGA (0.55 -> 0.47) gains higher inferred live weight and higher NE_g / GE;
  # DEU (0.55 -> 0.567) shifts slightly lower.
  cattle_only <- dplyr::filter(prod, item_cbs_code == 961L)
  e_leg <- cattle_only |>
    whep::prepare_livestock_emissions(
      expand_cohorts = TRUE,
      dressing_source = "legacy"
    ) |>
    whep::estimate_energy_demand()
  e_gf <- cattle_only |>
    whep::prepare_livestock_emissions(
      expand_cohorts = TRUE,
      dressing_source = "gleam_fao"
    ) |>
    whep::estimate_energy_demand()

  nga_leg <- dplyr::filter(
    e_leg,
    polity_code == "NGA-1961-2025",
    cohort_life_stage == "growing"
  )
  nga_gf <- dplyr::filter(
    e_gf,
    polity_code == "NGA-1961-2025",
    cohort_life_stage == "growing"
  )
  expect_true(all(nga_gf$ne_growth > nga_leg$ne_growth))
  expect_true(all(nga_gf$gross_energy > nga_leg$gross_energy))

  deu_leg <- dplyr::filter(
    e_leg,
    polity_code == "DEU-1990-2025",
    cohort_life_stage == "growing"
  )
  deu_gf <- dplyr::filter(
    e_gf,
    polity_code == "DEU-1990-2025",
    cohort_life_stage == "growing"
  )
  expect_true(all(deu_gf$ne_growth < deu_leg$ne_growth))
  expect_true(all(deu_gf$gross_energy < deu_leg$gross_energy))
})

test_that("dressing_source validates via arg_match and handles edge cases", {
  prod <- tibble::tribble(
    ~item_cbs_code, ~unit,   ~value,
    961L,           "heads", 100
  )
  expect_error(
    whep::prepare_livestock_emissions(prod, dressing_source = "bogus"),
    "must be one of"
  )

  meat <- tibble::tribble(
    ~item_cbs_code, ~meat_yield_t_head,
    961L,           0.25,
    1068L,          0.002,
    1107L,          0.08
  )
  expect_error(
    whep:::.meat_to_weight_gain(
      meat,
      whep::animals_codes,
      dressing_source = "bogus"
    ),
    "must be one of"
  )

  # Without polity_code, gleam_fao cleanly falls back to global medians.
  no_pol <- whep:::.meat_to_weight_gain(
    meat,
    whep::animals_codes,
    dressing_source = "gleam_fao"
  )
  expect_equal(
    no_pol$method_dressing_pct,
    c("gleam_global_median", "fao_tcf_global_median", "unsourced")
  )
  expect_equal(no_pol$dressing_pct[2], 0.75)
  expect_true(is.na(no_pol$dressing_pct[3]))

  # Empty meat table returns 0 rows cleanly.
  empty_meat <- meat[0, ]
  res_empty <- whep:::.meat_to_weight_gain(
    empty_meat,
    whep::animals_codes,
    dressing_source = "gleam_fao"
  )
  expect_equal(nrow(res_empty), 0L)

  # biomass_coefs$Carcass_to_LW remains unmodified pending maintainer sign-off.
  expect_equal(sum(!is.na(whep::biomass_coefs$Carcass_to_LW)), 0L)
})

test_that(".dressing_species_key() anchors words so pigeons do not match Pigs", {
  pigeon_labels <- c(
    "Pigeons and other birds",
    "Pigeons",
    "Meat of pigeons",
    "Meat of pigeons and other birds n.e.c., fresh, chilled or frozen"
  )
  keys <- whep:::.dressing_species_key(pigeon_labels)
  expect_false(any(keys == "Pigs"))
  expect_identical(keys, pigeon_labels)

  res_gf <- whep::get_carcass_dressing_pct(
    species = pigeon_labels,
    polity_code = "DEU-1990-2025"
  )
  expect_false(any(res_gf$species == "Pigs"))
  expect_true(all(is.na(res_gf$dressing_pct)))
  expect_true(all(res_gf$dressing_source_scope == "unsourced"))

  res_leg <- whep::get_carcass_dressing_pct(
    species = "Pigeons and other birds",
    source = "legacy"
  )
  expect_false(identical(res_leg$species, "Pigs"))
  expect_true(is.na(res_leg$dressing_pct))
  expect_equal(res_leg$dressing_source_scope, "unsourced")

  # Even if an animals table carries 1089 ("Pigeons and other birds"),
  # .meat_to_weight_gain() must leave dressing_pct and weight_gain NA.
  meat_1089 <- tibble::tibble(
    year = 2020L,
    polity_code = "DEU-1990-2025",
    item_cbs_code = 1089L,
    meat_yield_t_head = 0.002
  )
  ac_pigeon <- dplyr::bind_rows(
    whep::animals_codes,
    tibble::tibble(item_cbs_code = 1089, item_cbs = "Pigeons and other birds")
  )
  out_leg <- whep:::.meat_to_weight_gain(
    meat_1089,
    ac_pigeon,
    dressing_source = "legacy"
  )
  expect_true(is.na(out_leg$dressing_pct))
  expect_true(is.na(out_leg$weight_gain_kg_day))
  expect_equal(out_leg$method_dressing_pct, "unsourced")

  out_gf <- whep:::.meat_to_weight_gain(
    meat_1089,
    ac_pigeon,
    dressing_source = "gleam_fao"
  )
  expect_true(is.na(out_gf$dressing_pct))
  expect_true(is.na(out_gf$weight_gain_kg_day))
  expect_equal(out_gf$method_dressing_pct, "unsourced")
})

test_that(".dressing_species_key() blocks false substrings and keeps aliases", {
  canon <- whep:::.canonical_dressing_species()

  # False-substring traps across every regex arm plus unsourced categories.
  false_hits <- c(
    "Pigeons and other birds",
    "Meat of pigeons",
    "Meat of pigeons and other birds n.e.c., fresh, chilled or frozen",
    "Pigeon peas, dry",
    "Pigment",
    "Hedgehog",
    "Warthog",
    "Groundhog",
    "Mahogany",
    "Market share",
    "Harem",
    "Gooseberries",
    "Duckweed",
    "Geoduck",
    "Horseradish",
    "Camelina",
    "Camellia",
    "Rodenticide",
    "Mullet",
    "Cassava",
    "Molasses",
    "Grassland",
    "Scapegoat",
    "VEZA HENO PROMEDIO",
    "Player",
    "Game",
    "Other meat n.e.c.",
    "Mules and Asses",
    "Donkeys_mules",
    "Sheep_goats"
  )
  false_keys <- whep:::.dressing_species_key(false_hits)
  expect_false(any(false_keys %in% canon))
  expect_identical(false_keys, false_hits)

  # Legitimate species labels and aliases map cleanly onto canonical keys.
  expected_map <- c(
    "Cattle" = "Cattle",
    "Cattle, dairy" = "Cattle",
    "Cattle, non-dairy" = "Cattle",
    "Buffalo" = "Buffaloes",
    "Buffaloes" = "Buffaloes",
    "Sheep" = "Sheep",
    "Goats" = "Goats",
    "Mutton & Goat Meat" = "Goats",
    "Pig" = "Pigs",
    "Pigs" = "Pigs",
    "Pigmeat" = "Pigs",
    "Pig meat" = "Pigs",
    "Meat of pig with the bone, fresh or chilled" = "Pigs",
    "Swine" = "Pigs",
    "Hogs" = "Pigs",
    "Chicken" = "Chicken",
    "Chickens, broilers" = "Chicken",
    "Chickens, layers" = "Chicken",
    "Hen" = "Chicken",
    "Hens" = "Chicken",
    "Ducks" = "Ducks",
    "Goose" = "Geese",
    "Geese" = "Geese",
    "Turkeys" = "Turkeys",
    "Rabbits and hares" = "Rabbits",
    "Meat of rabbits and hares, fresh or chilled" = "Rabbits",
    "Camelids, other" = "Camelids, other",
    "Camelids_other" = "Camelids, other",
    "Llamas" = "Camelids, other",
    "Alpacas" = "Camelids, other",
    "Camels" = "Camels",
    "Horses" = "Horses",
    "Horse meat, fresh or chilled" = "Horses",
    "Mules" = "Mules",
    "Meat of mules, fresh or chilled" = "Mules",
    "Asses" = "Asses",
    "Donkeys" = "Asses",
    "Meat of asses, fresh or chilled" = "Asses",
    "Rodents, other" = "Rodents, other",
    "Meat of other domestic rodents, fresh or chilled" = "Rodents, other"
  )
  expect_identical(
    whep:::.dressing_species_key(names(expected_map)),
    unname(expected_map)
  )

  # Package-wide invariant: no pigeon/pigment/gooseberry item across package
  # vocabularies ever maps to a canonical dressing species.
  pkg_labels <- unique(c(
    whep::items_full$item_cbs,
    whep::items_full$Name_biomass,
    whep::items_prod$item_prod_name,
    whep::animals_codes$item_cbs,
    whep::biomass_coefs$Name_biomass
  ))
  suspect <- pkg_labels[grepl(
    "(?i)pigeon|pigment|gooseberr",
    pkg_labels,
    perl = TRUE
  )]
  expect_gt(length(suspect), 0L)
  expect_false(any(whep:::.dressing_species_key(suspect) %in% canon))
})
