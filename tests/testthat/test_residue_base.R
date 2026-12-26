# The gross residue base `get_primary_residues()` builds from the pin
# (whep#1448).

# Wirsenius (2000) Table 3.16 residue:product ratio, as shipped.
wirsenius_ratio <- function(cat, region) {
  rates <- whep::whep_coef_table("residue_recovery")
  rates$residue_dm_product_dm[
    rates$cat_krausmann == cat & rates$region_krausmann == region
  ]
}

# The legacy recovery rate the pin's residue rows carry (whep#1195).
legacy_rate <- function(cat, region) {
  rates <- whep::whep_coef_table("residue_recovery")
  rates$recovery_rates[
    rates$cat_krausmann == cat & rates$region_krausmann == region
  ]
}

biomass_coef <- function(name, column) {
  coefs <- whep::biomass_coefs
  coefs[[column]][coefs$Name_biomass == name][[1]]
}

# A pin of residue rows plus the `Product` rows cereal residue is recomputed
# from. Areas are given by their canonical names, as the pin does.
residue_pin <- function(residue, product = NULL) {
  dplyr::bind_rows(
    dplyr::mutate(residue, Product_residue = "Residue"),
    if (!is.null(product)) dplyr::mutate(product, Product_residue = "Product")
  ) |>
    dplyr::mutate(Year = 2000L)
}

wheat_rows <- function(area, value) {
  tibble::tibble(
    Area = area,
    Item_prod = "Wheat",
    Item_cbs = "Straw",
    Item_cbs_crop = "Wheat and products",
    Name_biomass = "Wheat",
    Prod_ygpit_Mg = value
  )
}

wheat_product <- function(area, tonnes, hectares) {
  dplyr::mutate(
    wheat_rows(area, tonnes),
    Item_cbs = "Wheat and products",
    Area_ygpit_ha = hectares
  )
}

testthat::test_that("the pin's ratio follows Wirsenius's region membership", {
  # whep#1430, whep#1448. The predecessor looked the regional ratio up by the
  # HANPP label, which files Russia and Belarus under South & Central Asia;
  # Wirsenius (2000) Table 3.1 has them in East Europe. Pulses carry 0.4 there
  # under the HANPP label and 1.0 in East Europe.
  pea <- tibble::tibble(
    Area = c("Russian Federation", "Spain"),
    Item_prod = "Peas, dry",
    Item_cbs = "Straw",
    Item_cbs_crop = "Peas",
    Name_biomass = "Pea",
    Prod_ygpit_Mg = c(90, 70)
  )
  local_mocked_bindings(whep_read_file = function(name, ...) {
    residue_pin(pea)
  })

  # Peas have an IPCC line and are estimated from yield by default
  # (whep#1518); the pin's ratio, which this re-keys, is still selectable.
  out <- whep::get_primary_residues(source = "pin", non_cereal_residue = "pin")

  russia <- out[out$polity_code == "RUS-1991-2014", ]
  spain <- out[out$polity_code == "ESP-1800-2025", ]
  # The recovery is undone on the HANPP region the pin was WRITTEN with ...
  gross <- 90 / legacy_rate("Pulses", "South and Central Asia")
  # ... and only then is the ratio re-keyed on Wirsenius's own region.
  testthat::expect_equal(
    russia$value,
    gross *
      wirsenius_ratio("Pulses", "East Europe") /
      wirsenius_ratio("Pulses", "South and Central Asia")
  )
  testthat::expect_equal(spain$value, 70 / legacy_rate("Pulses", "West Europe"))
  testthat::expect_equal(unique(out$method_residue), "pin")
})

testthat::test_that("cereal residue is estimated from production and area", {
  # whep#1448. The pin's cereal ratio (Wirsenius's early-1990s regional
  # ratios on a mis-anchored base) put world cereal residue 16% above
  # Smerald et al. (2023). Cereal residue is now WHEP's own estimator,
  # `calculate_crop_residues()`, run on the pin's production and area, so the
  # pin's residue figure no longer matters for a cereal.
  pin <- residue_pin(
    wheat_rows("Spain", 999),
    wheat_product("Spain", 1000, 400)
  )
  local_mocked_bindings(whep_read_file = function(name, ...) pin)

  out <- whep::get_primary_residues(source = "pin")

  expected <- whep::calculate_crop_residues(
    tibble::tibble(
      item_prod_code = "15",
      production_t = 1000,
      area_ha = 400,
      year = 2000L,
      region_hanpp = "West Europe"
    ),
    method = "ipcc"
  )$residue_dm_t
  testthat::expect_equal(out$value_dm, expected)
  testthat::expect_equal(
    out$value,
    expected / biomass_coef("Wheat", "Residue_kgDM_kgFM")
  )
  testthat::expect_equal(out$item_cbs_code_residue, 2105)
  testthat::expect_equal(out$method_residue, "ipcc")

  # The pin's own cereal residue figure does not enter.
  pin$Prod_ygpit_Mg[pin$Product_residue == "Residue"] <- 5
  local_mocked_bindings(whep_read_file = function(name, ...) pin)
  testthat::expect_equal(
    whep::get_primary_residues(source = "pin")$value_dm,
    expected
  )
})

testthat::test_that("every cereal method is selectable and recorded", {
  pin <- residue_pin(
    wheat_rows("Spain", 999),
    wheat_product("Spain", 1000, 400)
  )
  local_mocked_bindings(whep_read_file = function(name, ...) pin)
  x <- tibble::tibble(
    item_prod_code = "15",
    production_t = 1000,
    area_ha = 400,
    year = 2000L,
    region_hanpp = "West Europe"
  )

  for (method in c("ipcc", "ensemble", "ratio")) {
    out <- whep::get_primary_residues(source = "pin", cereal_residue = method)
    testthat::expect_equal(
      out$value_dm,
      whep::calculate_crop_residues(x, method = method)$residue_dm_t
    )
    testthat::expect_equal(out$method_residue, method)
  }
  testthat::expect_error(
    whep::get_primary_residues(cereal_residue = "smerald"),
    class = "rlang_error"
  )
})

testthat::test_that("the wirsenius method applies Table 3.16 directly", {
  # whep#1448. The predecessor scaled the `biomass_coefs` ratio by the
  # region's Wirsenius ratio over West Europe's, which presumes
  # `biomass_coefs` holds the West Europe ratio; for wheat it holds 1.34 kg DM
  # per kg DM against Wirsenius's 1.0. Applied directly, residue dry matter
  # is product dry matter times the Wirsenius ratio of the area's own
  # Wirsenius region, times the pin's harvest-index factor.
  product_fm <- 1000
  hi_factor <- 1.05
  hanpp <- "South and Central Asia"
  pinned <- product_fm *
    biomass_coef("Wheat", "kg_residue_kg_product_FM") *
    hi_factor *
    wirsenius_ratio("Wheat, other cereals", hanpp) /
    wirsenius_ratio("Wheat, other cereals", "West Europe") *
    legacy_rate("Wheat, other cereals", hanpp)
  local_mocked_bindings(whep_read_file = function(name, ...) {
    residue_pin(
      wheat_rows("Russian Federation", pinned),
      wheat_product("Russian Federation", product_fm, 400)
    )
  })

  out <- whep::get_primary_residues(
    source = "pin",
    cereal_residue = "wirsenius"
  )

  testthat::expect_equal(
    out$value_dm,
    product_fm *
      biomass_coef("Wheat", "Product_kgDM_kgFM") *
      wirsenius_ratio("Wheat, other cereals", "East Europe") *
      hi_factor
  )
  testthat::expect_equal(out$method_residue, "wirsenius")
})

testthat::test_that("a cereal without production or area is refused", {
  # Without its production row, or with no harvested area, a cereal's
  # residue would be estimated as zero and dropped: an absent input read as
  # no residue. The sum still reconciles on such an input, which is why the
  # guard is needed.
  no_area <- residue_pin(
    wheat_rows("Spain", 999),
    wheat_product("Spain", 1000, 0)
  )
  vacuous <- whep::calculate_crop_residues(
    tibble::tibble(item_prod_code = "15", production_t = 1000, area_ha = 0),
    method = "ipcc"
  )$residue_dm_t
  local_mocked_bindings(whep_read_file = function(name, ...) no_area)
  expect_supplied_guard(
    identity = isTRUE(all.equal(vacuous, 0)),
    guard = whep::get_primary_residues(source = "pin"),
    class = "whep_residue_no_product"
  )

  local_mocked_bindings(whep_read_file = function(name, ...) {
    residue_pin(wheat_rows("Spain", 999))
  })
  testthat::expect_error(
    whep::get_primary_residues(source = "pin"),
    class = "whep_residue_no_product"
  )

  local_mocked_bindings(whep_read_file = function(name, ...) {
    dplyr::select(
      residue_pin(wheat_rows("Spain", 9), wheat_product("Spain", 10, 4)),
      -"Area_ygpit_ha"
    )
  })
  testthat::expect_error(
    whep::get_primary_residues(source = "pin"),
    class = "whep_residue_no_product"
  )
})

testthat::test_that("a cereal split over two residue items is refused", {
  split <- dplyr::bind_rows(
    wheat_rows("Spain", 5),
    dplyr::mutate(wheat_rows("Spain", 5), Item_cbs = "Other crop residues")
  )
  local_mocked_bindings(whep_read_file = function(name, ...) {
    residue_pin(split, wheat_product("Spain", 1000, 400))
  })
  testthat::expect_error(
    whep::get_primary_residues(source = "pin"),
    class = "whep_residue_split_items"
  )
})

# A non-cereal crop's residue and production rows, as the pin names them.
crop_rows <- function(crop, area, value) {
  names <- switch(
    crop,
    soybean = c("Soya beans", "Other crop residues", "Soyabeans", "Soyabeans"),
    potato = c(
      "Potatoes",
      "Other crop residues",
      "Potatoes and products",
      "Potato"
    ),
    rapeseed = c(
      "Rape or colza seed",
      "Other crop residues",
      "Rape and Mustardseed",
      "Rape"
    )
  )
  tibble::tibble(
    Area = area,
    Item_prod = names[[1]],
    Item_cbs = names[[2]],
    Item_cbs_crop = names[[3]],
    Name_biomass = names[[4]],
    Prod_ygpit_Mg = value
  )
}

crop_product <- function(crop, area, tonnes, hectares) {
  rows <- crop_rows(crop, area, tonnes)
  dplyr::mutate(rows, Item_cbs = rows$Item_cbs_crop, Area_ygpit_ha = hectares)
}

ipcc_residue_dm <- function(code, tonnes, hectares, method = "ipcc") {
  whep::calculate_crop_residues(
    tibble::tibble(
      item_prod_code = code,
      production_t = tonnes,
      area_ha = hectares,
      year = 2000L,
      region_hanpp = "West Europe"
    ),
    method = method
  )$residue_dm_t
}

testthat::test_that("a non-cereal with an IPCC line is estimated from yield", {
  # whep#1518. The pin's ratio put world soybean residue 1.4 times above the
  # IPCC (2006) Table 11.2 soybean line, potato 1.4-1.6 times and cassava 1.9
  # times above the tuber line, while the pulses sat at a third to a half of
  # theirs. Those crops are now estimated from yield as cereals are, so the
  # pin's own residue figure no longer matters for them.
  pin <- residue_pin(
    crop_rows("soybean", "Spain", 999),
    crop_product("soybean", "Spain", 1000, 400)
  )
  local_mocked_bindings(whep_read_file = function(name, ...) pin)

  out <- whep::get_primary_residues(source = "pin")

  expected <- ipcc_residue_dm("236", 1000, 400)
  testthat::expect_equal(out$value_dm, expected)
  testthat::expect_equal(
    out$value,
    expected / biomass_coef("Soyabeans", "Residue_kgDM_kgFM")
  )
  testthat::expect_equal(out$item_cbs_code_residue, 2106)
  testthat::expect_equal(out$method_residue, "ipcc")

  pin$Prod_ygpit_Mg[pin$Product_residue == "Residue"] <- 5
  local_mocked_bindings(whep_read_file = function(name, ...) pin)
  testthat::expect_equal(
    whep::get_primary_residues(source = "pin")$value_dm,
    expected
  )
})

testthat::test_that("every non-cereal method is selectable and recorded", {
  local_mocked_bindings(whep_read_file = function(name, ...) {
    residue_pin(
      crop_rows("soybean", "Spain", 999),
      crop_product("soybean", "Spain", 1000, 400)
    )
  })

  for (method in c("ipcc", "ensemble", "ratio")) {
    out <- whep::get_primary_residues(
      source = "pin",
      non_cereal_residue = method
    )
    testthat::expect_equal(
      out$value_dm,
      ipcc_residue_dm("236", 1000, 400, method = method)
    )
    testthat::expect_equal(out$method_residue, method)
  }
  # The pin's ratio stays selectable: the recovery undone, nothing else.
  out <- whep::get_primary_residues(source = "pin", non_cereal_residue = "pin")
  testthat::expect_equal(
    out$value,
    999 / legacy_rate("Soybeans", "West Europe")
  )
  testthat::expect_equal(out$method_residue, "pin")
  testthat::expect_error(
    whep::get_primary_residues(
      source = "pin",
      non_cereal_residue = "wirsenius"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("a crop with no Table 11.2 line keeps the pin's ratio", {
  # The `ipcc_residue_coefs.csv` line for rapeseed (1.58, 0.3) is not in IPCC
  # (2006) or (2019) Table 11.2, so rapeseed is not estimated from yield.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    residue_pin(
      crop_rows("rapeseed", "Spain", 70),
      crop_product("rapeseed", "Spain", 1000, 400)
    )
  })

  out <- whep::get_primary_residues(source = "pin")

  testthat::expect_equal(
    out$value,
    70 / legacy_rate("Rapeseed, oil crops", "West Europe")
  )
  testthat::expect_equal(out$method_residue, "pin")
})

testthat::test_that("a zero-recovery crop gets the residue it produced", {
  # The predecessor's recovery rate for roots and tubers in West Europe is 0,
  # so the pin holds 0 there and the gross residue cannot be read back from
  # it. Estimated from yield, the potato haulm exists; how much of it leaves
  # the field is the recovery rate's business downstream.
  testthat::expect_equal(legacy_rate("Roots and Tubers", "West Europe"), 0)
  local_mocked_bindings(whep_read_file = function(name, ...) {
    residue_pin(
      crop_rows("potato", "Spain", 0),
      crop_product("potato", "Spain", 30000, 1000)
    )
  })

  out <- whep::get_primary_residues(source = "pin")

  testthat::expect_equal(out$value_dm, ipcc_residue_dm("116", 30000, 1000))
  testthat::expect_gt(out$value_dm, 0)
  testthat::expect_equal(
    whep::get_primary_residues(source = "pin", non_cereal_residue = "pin") |>
      nrow(),
    0L
  )
})

testthat::test_that("a non-cereal without production or area is refused", {
  no_area <- residue_pin(
    crop_rows("soybean", "Spain", 999),
    crop_product("soybean", "Spain", 1000, 0)
  )
  vacuous <- ipcc_residue_dm("236", 1000, 0)
  local_mocked_bindings(whep_read_file = function(name, ...) no_area)
  expect_supplied_guard(
    identity = isTRUE(all.equal(vacuous, 0)),
    guard = whep::get_primary_residues(source = "pin"),
    class = "whep_residue_no_product"
  )

  local_mocked_bindings(whep_read_file = function(name, ...) {
    residue_pin(crop_rows("soybean", "Spain", 999))
  })
  testthat::expect_error(
    whep::get_primary_residues(source = "pin"),
    class = "whep_residue_no_product"
  )
  # The pin's ratio needs no production row.
  testthat::expect_equal(
    whep::get_primary_residues(
      source = "pin",
      non_cereal_residue = "pin"
    )$method_residue,
    "pin"
  )
})

testthat::test_that("the shipped non-cereal lines are IPCC Table 11.2's", {
  # IPCC (2006) Vol. 4 Ch. 11 Table 11.2, pp. 11.17-11.18, repeated in the
  # 2019 Refinement's Table 11.2 (updated), p. 11.19. A later edit to
  # `ipcc_residue_coefs.csv` must not move these crops off the printed line.
  lines <- whep:::.residue_ipcc_lines()
  shipped <- whep::whep_coef_table("ipcc_residue_coefs") |>
    dplyr::select("ipcc_crop", "slope_ag", "intercept_ag_dm_t_ha")
  both <- dplyr::inner_join(lines, shipped, by = "ipcc_crop")
  testthat::expect_setequal(both$ipcc_crop, lines$ipcc_crop)
  testthat::expect_equal(both$slope_ag.y, both$slope_ag.x)
  testthat::expect_equal(
    both$intercept_ag_dm_t_ha.y,
    both$intercept_ag_dm_t_ha.x
  )
  # Every crop of the list is reached by at least one production item.
  mapped <- whep::whep_coef_table("ipcc_crop_mapping")$ipcc_crop
  testthat::expect_true(all(lines$ipcc_crop %in% mapped))
})

testthat::test_that("the Wirsenius region keeps every other HANPP label", {
  region <- whep:::.residue_wirsenius_region(
    c(
      "South and Central Asia",
      "South and Central Asia",
      "South and Central Asia",
      "South and Central Asia",
      "West Europe"
    ),
    c(
      "South-eastern Asia",
      "Eastern Europe",
      "Southern Asia",
      NA,
      "Southern Europe"
    )
  )
  testthat::expect_equal(
    region,
    c(
      "East Asia",
      "East Europe",
      "South and Central Asia",
      "East Europe",
      "West Europe"
    )
  )
  # Every polity with a HANPP region reaches one of the eight table regions.
  pr <- whep::polity_regions |>
    dplyr::filter(!is.na(.data$region_hanpp))
  wirs <- whep:::.residue_wirsenius_region(pr$region_hanpp, pr$region_un_sub)
  testthat::expect_true(all(
    wirs %in% whep::whep_coef_table("residue_recovery")$region_krausmann
  ))
})

# Oil palm residue (whep#1424) ------------------------------------------------

# Malaysia 2010 as the pin carries it: FAOSTAT's fruit tonnes and hectares,
# and the pin's recovered residue. A Spanish rapeseed row stands for every
# other non-cereal crop that reads the pin's ratio.
oil_palm_pin <- function() {
  palm <- tibble::tibble(
    Area = "Malaysia",
    Item_prod = "Oil palm fruit",
    Item_cbs_crop = "Oil, palm fruit",
    Name_biomass = "Oil palm"
  )
  residue_pin(
    dplyr::bind_rows(
      dplyr::mutate(palm, Item_cbs = "Firewood", Prod_ygpit_Mg = 318806798),
      crop_rows("rapeseed", "Spain", 70)
    ),
    dplyr::mutate(
      palm,
      Item_cbs = "Oil, palm fruit",
      Prod_ygpit_Mg = 83090935,
      Area_ygpit_ha = 4853766
    )
  ) |>
    dplyr::mutate(Year = 2010L)
}

# Malaysia's 2010 fronds and trunks, National Biomass Strategy 2020, Exhibit 1.
malaysia_2010_dm <- 46e6 + 14e6

testthat::test_that("oil palm residue is Malaysia's fronds and trunks per t", {
  # whep#1424. Read as gross residue, the pin's oil palm residue is more than a
  # plantation's whole above-ground production. The default anchors it per
  # tonne of fruit on Malaysia 2010, so Malaysia 2010 must come out at exactly
  # the 60 Mt DM the anchor is built from: not divided by the pin's recovery
  # rate (0.9 here) on top, and not re-keyed on another region's ratio.
  local_mocked_bindings(whep_read_file = function(name, ...) oil_palm_pin())

  out <- whep::get_primary_residues(source = "pin")

  palm <- out[out$item_cbs_code_crop == 254, ]
  testthat::expect_equal(palm$value_dm, malaysia_2010_dm)
  testthat::expect_equal(
    palm$value,
    malaysia_2010_dm / biomass_coef("Oil palm", "Residue_kgDM_kgFM")
  )
  testthat::expect_equal(palm$item_cbs_code_residue, 2107)
  testthat::expect_equal(palm$method_residue, "malaysia_nbs_per_product")
  rape <- out[out$item_cbs_code_crop != 254, ]
  testthat::expect_equal(
    rape$value,
    70 / legacy_rate("Rapeseed, oil crops", "West Europe")
  )
  testthat::expect_equal(rape$method_residue, "pin")
})

testthat::test_that("the anchored oil palm residue survives into the CBS", {
  # The commodity balance books the recovered share of the gross residue as
  # Firewood production. Malaysia is East Asia in Wirsenius's membership
  # (whep#1430), where Permanent crops recover 0.8 of their residue: the
  # anchor must arrive whole and be recovered once.
  local_mocked_bindings(whep_read_file = function(name, ...) oil_palm_pin())

  cbs <- suppressMessages(whep:::.read_crop_residues(
    years = 2010,
    residues = whep::get_primary_residues(source = "pin")
  )) |>
    tibble::as_tibble()

  firewood <- cbs[cbs$item_cbs == "Firewood" & cbs$element == "production", ]
  rates <- whep::whep_coef_table("residue_recovery")
  east_asia <- rates$recovery_rates_wirsenius[
    rates$cat_krausmann == "Permanent crops" &
      rates$region_krausmann == "East Asia"
  ]
  testthat::expect_equal(
    firewood$value,
    east_asia * malaysia_2010_dm / biomass_coef("Oil palm", "Residue_kgDM_kgFM")
  )
})

testthat::test_that("oil palm residue can be anchored per hectare", {
  local_mocked_bindings(whep_read_file = function(name, ...) oil_palm_pin())

  out <- whep::get_primary_residues(
    source = "pin",
    oil_palm_residue = "per_hectare"
  )

  palm <- out[out$item_cbs_code_crop == 254, ]
  testthat::expect_equal(palm$value_dm, 4853766 * 60e6 / 4.85e6)
  testthat::expect_equal(palm$method_residue, "malaysia_nbs_per_hectare")
})

testthat::test_that("oil palm residue can be kept as the pin's", {
  local_mocked_bindings(whep_read_file = function(name, ...) oil_palm_pin())

  out <- whep::get_primary_residues(source = "pin", oil_palm_residue = "pin")

  palm <- out[out$item_cbs_code_crop == 254, ]
  # The pin's recovery undone, as for every non-cereal crop; Permanent crops
  # carry one Wirsenius ratio in every region, so the re-keying is neutral.
  testthat::expect_equal(
    palm$value,
    318806798 / legacy_rate("Permanent crops", "South and Central Asia")
  )
  testthat::expect_equal(unique(out$method_residue), "pin")
})

testthat::test_that("oil palm residue without its fruit row aborts", {
  # The anchor needs the fruit row. Without it the residue would come out NA,
  # then be summed to zero and dropped: a missing input turned into none.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    dplyr::filter(oil_palm_pin(), Product_residue == "Residue")
  })

  testthat::expect_error(
    whep::get_primary_residues(source = "pin"),
    class = "whep_oil_palm_no_product"
  )
})

testthat::test_that("only the per-hectare anchor needs the hectares", {
  local_mocked_bindings(whep_read_file = function(name, ...) {
    dplyr::select(oil_palm_pin(), -"Area_ygpit_ha")
  })

  testthat::expect_error(
    whep::get_primary_residues(
      source = "pin",
      oil_palm_residue = "per_hectare"
    ),
    class = "whep_oil_palm_no_product"
  )
  out <- whep::get_primary_residues(source = "pin")
  testthat::expect_equal(
    out$value_dm[out$item_cbs_code_crop == 254],
    malaysia_2010_dm
  )
})

testthat::test_that("get_primary_residues rejects an unknown oil palm method", {
  testthat::expect_error(
    whep::get_primary_residues(oil_palm_residue = "fronds"),
    class = "rlang_error"
  )
})

# Sugar cane trash (whep#1551) -------------------------------------------------

# Brazil 2010 as the pin carries it: a recovered trash row and FAOSTAT's cane
# tonnes. A Spanish rapeseed row stands for every other crop on the pin.
sugar_cane_pin <- function(residue = 150e6) {
  cane <- tibble::tibble(
    Area = "Brazil",
    Item_prod = "Sugar cane",
    Item_cbs_crop = "Sugar cane",
    Name_biomass = "Sugarcane"
  )
  residue_pin(
    dplyr::bind_rows(
      dplyr::mutate(
        cane,
        Item_cbs = "Other crop residues",
        Prod_ygpit_Mg = residue
      ),
      crop_rows("rapeseed", "Spain", 70)
    ),
    dplyr::mutate(
      cane,
      Item_cbs = "Sugar cane",
      Prod_ygpit_Mg = 717462101,
      Area_ygpit_ha = 9076706
    )
  ) |>
    dplyr::mutate(Year = 2010L)
}

testthat::test_that("sugar cane trash is 0.14 t of dry matter per t of cane", {
  # whep#1551. The pin's ratio put world cane trash at 0.206 t DM per t of
  # cane, 1.47 times Hassuani et al. (2005). The default anchors it on their
  # 140 kg DM per t of stalk, whatever the pin's own residue figure, and the
  # anchor is not divided by the pin's recovery rate on top.
  local_mocked_bindings(whep_read_file = function(name, ...) sugar_cane_pin())

  out <- whep::get_primary_residues(source = "pin")

  cane <- out[out$item_cbs_code_crop == 2536, ]
  testthat::expect_equal(cane$value_dm, 0.14 * 717462101)
  testthat::expect_equal(
    cane$value,
    0.14 * 717462101 / biomass_coef("Sugarcane", "Residue_kgDM_kgFM")
  )
  testthat::expect_equal(cane$item_cbs_code_residue, 2106)
  testthat::expect_equal(cane$method_residue, "hassuani_2005_provisional")
  rape <- out[out$item_cbs_code_crop != 2536, ]
  testthat::expect_equal(rape$method_residue, "pin")

  # The pin's residue figure does not reach the anchored rows.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    sugar_cane_pin(residue = 1)
  })
  testthat::expect_equal(
    whep::get_primary_residues(
      source = "pin"
    )$value_dm[out$item_cbs_code_crop == 2536],
    0.14 * 717462101
  )
})

testthat::test_that("sugar cane trash can be kept as the pin's", {
  local_mocked_bindings(whep_read_file = function(name, ...) sugar_cane_pin())

  out <- whep::get_primary_residues(source = "pin", sugar_cane_residue = "pin")

  cane <- out[out$item_cbs_code_crop == 2536, ]
  testthat::expect_equal(cane$method_residue, "pin")
  testthat::expect_false(isTRUE(all.equal(cane$value_dm, 0.14 * 717462101)))
})

testthat::test_that("the anchored sugar cane trash survives into the CBS", {
  # whep#1551. The CBS books the recovered share of gross trash as Other crop
  # residues (2106) production. Brazil is in Latin America and Caribbean, where
  # Sugar Cane recovers 0.9: the 0.14 t DM / t cane anchor must arrive gross
  # and be recovered exactly once.
  local_mocked_bindings(whep_read_file = function(name, ...) sugar_cane_pin())

  cbs <- suppressMessages(whep:::.read_crop_residues(
    years = 2010L,
    residues = whep::get_primary_residues(source = "pin")
  )) |>
    tibble::as_tibble()

  bra_res <- cbs[
    cbs$polity_code == "BRA-1909-2025" &
      cbs$item_cbs_code == 2106L &
      cbs$element == "production",
  ]
  rates <- whep::whep_coef_table("residue_recovery")
  lac_rate <- rates$recovery_rates_wirsenius[
    rates$cat_krausmann == "Sugar Cane" &
      rates$region_krausmann == "Latin America and Caribbean"
  ]
  testthat::expect_equal(
    bra_res$value,
    lac_rate *
      (0.14 * 717462101) /
      biomass_coef("Sugarcane", "Residue_kgDM_kgFM")
  )
})

testthat::test_that("sugar cane trash without its cane row aborts", {
  # Without the cane row the anchor would come out NA, then be summed to zero
  # and dropped: a missing input turned into no residue.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    dplyr::filter(sugar_cane_pin(), Product_residue == "Residue")
  })

  testthat::expect_error(
    whep::get_primary_residues(source = "pin"),
    class = "whep_residue_anchor_no_product"
  )
  out <- whep::get_primary_residues(source = "pin", sugar_cane_residue = "pin")
  testthat::expect_true(any(out$item_cbs_code_crop == 2536))
})

testthat::test_that("get_primary_residues rejects an unknown cane method", {
  testthat::expect_error(
    whep::get_primary_residues(sugar_cane_residue = "per_hectare"),
    class = "rlang_error"
  )
})

# A source-specific gross-trash estimate must cover the requested polity/year;
# it must not fall back to a global coefficient when local evidence is absent.
.cane_supplied_fixture <- function() {
  tibble::tibble(
    reporting_polity_code = "BRA-1909-2025",
    year = 2010L,
    residue_dm_t = 123,
    source = "offline_field_survey"
  )
}

testthat::test_that("supplied cane gross DM is used once with provenance", {
  local_mocked_bindings(whep_read_file = function(name, ...) sugar_cane_pin())
  supplied <- .cane_supplied_fixture()
  out <- whep::get_primary_residues(
    source = "pin",
    sugar_cane_residue = "supplied",
    sugar_cane_data = supplied
  )
  cane <- dplyr::filter(out, item_cbs_code_crop == 2536)
  testthat::expect_equal(cane$value_dm, 123)
  testthat::expect_equal(
    cane$method_residue,
    "supplied_gross_dm:offline_field_survey"
  )
  testthat::expect_identical(
    cane$reporting_polity_code,
    supplied$reporting_polity_code
  )
})

testthat::test_that("supplied cane rejects missing and duplicate coverage", {
  local_mocked_bindings(whep_read_file = function(name, ...) sugar_cane_pin())
  supplied <- .cane_supplied_fixture()
  testthat::expect_error(
    whep::get_primary_residues(
      source = "pin",
      sugar_cane_residue = "supplied",
      sugar_cane_data = supplied[0, ]
    ),
    class = "whep_cane_missing_data"
  )
  testthat::expect_error(
    whep::get_primary_residues(
      source = "pin",
      sugar_cane_residue = "supplied",
      sugar_cane_data = dplyr::bind_rows(supplied, supplied)
    ),
    class = "whep_cane_invalid_data"
  )
  supplied$residue_dm_t <- NA_real_
  testthat::expect_error(
    whep::get_primary_residues(
      source = "pin",
      sugar_cane_residue = "supplied",
      sugar_cane_data = supplied
    ),
    class = "whep_cane_invalid_data"
  )
})

testthat::test_that("unused supplied cane data is never silently ignored", {
  testthat::expect_error(
    whep::get_primary_residues(sugar_cane_data = .cane_supplied_fixture()),
    class = "whep_cane_unused_data"
  )
})

testthat::test_that("residue anchors match resolved polities not names", {
  pin <- sugar_cane_pin() |>
    dplyr::rename_with(tolower) |>
    dplyr::filter(name_biomass == "Sugarcane") |>
    dplyr::mutate(polity_code = "BRA-1909-2025")
  product <- dplyr::filter(pin, product_residue == "Product") |>
    dplyr::mutate(area = "another display label")
  residue <- dplyr::filter(pin, product_residue == "Residue")
  out <- whep:::.residue_sugar_cane_anchored(residue, product, "per_product")
  testthat::expect_equal(
    out$prod_ygpit_mg * biomass_coef("Sugarcane", "Residue_kgDM_kgFM"),
    product$prod_ygpit_mg * 0.14
  )
})

.cane_anchor_fixture <- function() {
  tibble::tibble(
    name_biomass = "Sugarcane",
    year = 2010L,
    area = "Brazil",
    polity_code = "BRA-1909-2025",
    prod_ygpit_mg = 100
  )
}

testthat::test_that("anchor cannot turn missing product into missing trash", {
  residue <- .cane_anchor_fixture()
  product <- residue
  product$prod_ygpit_mg <- NA_real_
  testthat::expect_error(
    whep:::.residue_sugar_cane_anchored(residue, product, "per_product"),
    class = "whep_residue_anchor_bad_product"
  )
})

testthat::test_that("supplied cane source and year must be meaningful", {
  supplied <- .cane_supplied_fixture()
  supplied$year <- Inf
  testthat::expect_error(
    whep:::.check_cane_supplied_data(supplied),
    class = "whep_cane_invalid_data"
  )
  supplied <- .cane_supplied_fixture()
  supplied$source <- " "
  testthat::expect_error(
    whep:::.check_cane_supplied_data(supplied),
    class = "whep_cane_invalid_data"
  )
})

testthat::test_that("anchors retain distinct unresolved source keys visibly", {
  rows <- .cane_anchor_fixture() |>
    dplyr::mutate(polity_code = NA_character_, area = "unresolved source A")
  rows <- dplyr::bind_rows(
    rows,
    dplyr::mutate(rows, area = "unresolved source B", prod_ygpit_mg = 200)
  )
  testthat::expect_warning(
    out <- whep:::.residue_sugar_cane_anchored(rows, rows, "per_product"),
    class = "whep_residue_anchor_source_identity"
  )
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_true(all(is.na(out$polity_code)))
  testthat::expect_equal(
    out$prod_ygpit_mg * biomass_coef("Sugarcane", "Residue_kgDM_kgFM"),
    c(14, 28)
  )
})

testthat::test_that("duplicate canonical anchor rows cannot double totals", {
  residue <- .cane_anchor_fixture()
  testthat::expect_error(
    whep:::.residue_sugar_cane_anchored(
      dplyr::bind_rows(residue, dplyr::mutate(residue, area = "alias")),
      residue,
      "per_product"
    ),
    class = "whep_residue_anchor_duplicate"
  )
})

testthat::test_that("supplied zero is retained and non-cane rows stay unchanged", {
  supplied <- .cane_supplied_fixture()
  supplied$residue_dm_t <- 0
  rows <- .cane_anchor_fixture()
  out <- whep:::.residue_cane_supplied(rows, supplied)
  testthat::expect_equal(out$prod_ygpit_mg, 0)
  other <- dplyr::mutate(rows, name_biomass = "Wheat")
  testthat::expect_equal(whep:::.residue_cane_supplied(other, supplied), other)
})

testthat::test_that("an anonymous unresolved source is never an identity", {
  rows <- .cane_anchor_fixture() |>
    dplyr::mutate(area = NA_character_, polity_code = NA_character_)
  testthat::expect_error(
    whep:::.residue_sugar_cane_anchored(rows, rows, "per_product"),
    class = "whep_residue_anchor_missing_identity"
  )
  # A canonical identity does not require a display name.
  rows$polity_code <- "BRA-1909-2025"
  out <- whep:::.residue_sugar_cane_anchored(rows, rows, "per_product")
  testthat::expect_equal(
    out$prod_ygpit_mg * biomass_coef("Sugarcane", "Residue_kgDM_kgFM"),
    14
  )
})

.expect_bad_anchor_year <- function(year) {
  r <- dplyr::mutate(.cane_anchor_fixture(), year = .env$year)
  testthat::expect_error(
    whep:::.residue_sugar_cane_anchored(r, r, "per_product"),
    class = "whep_residue_anchor_bad_year"
  )
}

.expect_bad_anchor_fraction <- function(fraction) {
  coefs <- tibble::tibble(
    Name_biomass = "Sugarcane",
    Residue_kgDM_kgFM = fraction
  )
  testthat::expect_error(whep:::.residue_anchor_kgdm("Sugarcane", coefs))
}

testthat::test_that("canonical product aliases cannot double anchor inputs", {
  r <- .cane_anchor_fixture()
  p <- dplyr::bind_rows(r, dplyr::mutate(r, area = "another source label"))
  testthat::expect_error(
    whep:::.residue_sugar_cane_anchored(r, p, "per_product"),
    class = "whep_residue_anchor_duplicate"
  )
})

testthat::test_that("anchor years are supplied finite annual identifiers", {
  purrr::walk(c(NA_real_, Inf, 2010.5), .expect_bad_anchor_year)
})

testthat::test_that("anchor dry matter fractions obey physical bounds", {
  purrr::walk(c(Inf, 1.2), .expect_bad_anchor_fraction)
})

testthat::test_that("canonical anchor identities respect annual intervals", {
  rows <- dplyr::bind_rows(
    dplyr::mutate(
      .cane_anchor_fixture(),
      polity_code = "DZA-1919-1962",
      year = 1961L
    ),
    dplyr::mutate(
      .cane_anchor_fixture(),
      polity_code = "DZA-1962-2025",
      year = 1963L
    )
  )
  keyed <- whep:::.residue_anchor_keys(rows, rows)
  testthat::expect_equal(
    keyed$residue$anchor_polity_code,
    c("DZA-1919-1962", "DZA-1962-2025")
  )
  testthat::expect_equal(keyed$residue$anchor_source_code, c(0L, 0L))
  testthat::expect_equal(nrow(keyed$residue), 2L)
})

testthat::test_that("supplied coverage cannot borrow another year or source key", {
  rows <- .cane_anchor_fixture()
  supplied <- .cane_supplied_fixture()
  wrong_year <- dplyr::mutate(supplied, year = year + 1L)
  testthat::expect_error(
    whep:::.residue_cane_supplied(rows, wrong_year),
    class = "whep_cane_missing_data"
  )
  unresolved <- dplyr::mutate(rows, polity_code = NA_character_)
  testthat::expect_error(
    whep:::.residue_cane_supplied(unresolved, supplied),
    class = "whep_cane_missing_data"
  )
  extra <- dplyr::bind_rows(supplied, wrong_year)
  testthat::expect_equal(
    whep:::.residue_cane_supplied(rows, extra),
    whep:::.residue_cane_supplied(rows, supplied)
  )
})

testthat::test_that("display label columns are optional only for resolved keys", {
  rows <- dplyr::select(.cane_anchor_fixture(), -area)
  out <- whep:::.residue_sugar_cane_anchored(rows, rows, "per_product")
  testthat::expect_equal(
    out$prod_ygpit_mg * biomass_coef("Sugarcane", "Residue_kgDM_kgFM"),
    14
  )
  rows$polity_code <- NA_character_
  testthat::expect_error(
    whep:::.residue_sugar_cane_anchored(rows, rows, "per_product"),
    class = "whep_residue_anchor_missing_identity"
  )
})

testthat::test_that("residue base helpers run natively on polity_code without area_code", {
  residues_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod, ~item_cbs,            ~item_cbs_crop,         ~name_biomass, ~product_residue, ~prod_ygpit_mg,
    2010L, "ESP-1800-2025", "Wheat",    "Straw",              "Wheat and products",   "Wheat",       "Residue",        500,
    2010L, "IND-1949-2025", "Wheat",    "Straw",              "Wheat and products",   "Wheat",       "Residue",        800,
    2010L, "ESP-1800-2025", "Tomatoes", "Other crop residues", "Tomatoes and products", "Tomatoes",   "Residue",        200
  )
  products_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod, ~prod_ygpit_mg, ~area_ygpit_ha,
    2010L, "ESP-1800-2025", "Wheat",    400,            100,
    2010L, "IND-1949-2025", "Wheat",    600,            200,
    2010L, "ESP-1800-2025", "Tomatoes", 300,            10
  )

  for (m in c("ipcc", "wirsenius")) {
    out_pol <- whep:::.residue_ratio_corrected(residues_pol, products_pol, m)
    testthat::expect_false("area_code" %in% names(out_pol))
    testthat::expect_true("polity_code" %in% names(out_pol))
    testthat::expect_identical(nrow(out_pol), 3L)
    testthat::expect_true(all(out_pol$prod_ygpit_mg > 0))
  }

  cane_pol <- tibble::tibble(
    name_biomass = "Sugarcane",
    year = 2010L,
    polity_code = "BRA-1909-2025",
    prod_ygpit_mg = 100
  )
  cane_out <- whep:::.residue_sugar_cane_anchored(
    cane_pol,
    cane_pol,
    "per_product"
  )
  testthat::expect_false("area_code" %in% names(cane_out))
  testthat::expect_equal(
    cane_out$prod_ygpit_mg * biomass_coef("Sugarcane", "Residue_kgDM_kgFM"),
    14
  )
})

# Live build_crop_residues() builder (Policy 5, whep#1676) ---------------------

testthat::test_that("build_crop_residues matches .sci_crop_npp paddy rice rescaling", {
  # get_primary_production() carries rice (item 27) milled at 0.67 extraction;
  # build_crop_residues() must rescale to paddy (100 t) before pricing straw,
  # matching .sci_crop_npp() identically.
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             2511L,          "tonnes", 1000,
    2010L, "ESP-1800-2025", 15L,             2511L,          "ha",     400,
    2010L, "ESP-1800-2025", 27L,             2807L,          "tonnes", 67,
    2010L, "ESP-1800-2025", 27L,             2807L,          "ha",     20,
    2010L, "ESP-1800-2025", 236L,            2555L,          "tonnes", 500,
    2010L, "ESP-1800-2025", 236L,            2555L,          "ha",     200,
    2010L, "ESP-1800-2025", 270L,            2558L,          "tonnes", 300,
    2010L, "ESP-1800-2025", 270L,            2558L,          "ha",     100
  ) |>
    dplyr::mutate(live_anim_code = NA_integer_)

  live <- whep::build_crop_residues(production = prod)
  sci <- prod |>
    whep:::.sci_crop_prod_wide() |>
    whep:::.sci_crop_npp()

  for (pair in list(
    c("15", 2511L),
    c("27", 2807L),
    c("236", 2555L),
    c("270", 2558L)
  )) {
    got <- live$value_dm[live$item_cbs_code_crop == as.integer(pair[[2]])]
    exp <- sci$residue_dm_t[sci$item_prod_code == pair[[1]]]
    testthat::expect_equal(got, exp)
  }
  testthat::expect_equal(live$value_dm, live$value * live$residue_kgdm_kgfm)
  # Cereals (wheat, rice) book to Straw (2105); soybean and rapeseed to 2106.
  testthat::expect_equal(
    live$item_cbs_code_residue[live$item_cbs_code_crop == 2807L],
    2105L
  )
  testthat::expect_equal(
    live$item_cbs_code_residue[live$item_cbs_code_crop == 2555L],
    2106L
  )
})

testthat::test_that("build_crop_residues matches oil palm and sugar cane anchors", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value,
    2010L, "MYS-1965-2025", 254L,            254L,           "tonnes", 83090935,
    2010L, "MYS-1965-2025", 254L,            254L,           "ha",     4850000,
    2010L, "BRA-1909-2025", 156L,            2536L,          "tonnes", 717462101,
    2010L, "BRA-1909-2025", 156L,            2536L,          "ha",     9076706
  )

  out <- whep::build_crop_residues(production = prod)
  palm <- out[out$item_cbs_code_crop == 254L, ]
  cane <- out[out$item_cbs_code_crop == 2536L, ]

  testthat::expect_equal(palm$value_dm, malaysia_2010_dm)
  testthat::expect_equal(
    palm$value,
    malaysia_2010_dm / biomass_coef("Oil palm", "Residue_kgDM_kgFM")
  )
  testthat::expect_equal(palm$item_cbs_code_residue, 2107L)
  testthat::expect_equal(palm$method_residue, "malaysia_nbs_per_product")

  testthat::expect_equal(cane$value_dm, 0.14 * 717462101)
  testthat::expect_equal(
    cane$value,
    0.14 * 717462101 / biomass_coef("Sugarcane", "Residue_kgDM_kgFM")
  )
  testthat::expect_equal(cane$item_cbs_code_residue, 2106L)
  testthat::expect_equal(cane$method_residue, "hassuani_2005_provisional")

  # Per-hectare oil palm anchor & supplied sugar cane gross DM
  supplied <- tibble::tibble(
    reporting_polity_code = "BRA-1909-2025",
    year = 2010L,
    residue_dm_t = 123,
    source = "offline_field_survey"
  )
  out_alt <- whep::build_crop_residues(
    production = prod,
    oil_palm_residue = "per_hectare",
    sugar_cane_residue = "supplied",
    sugar_cane_data = supplied
  )
  testthat::expect_equal(
    out_alt$value_dm[out_alt$item_cbs_code_crop == 254L],
    60e6
  )
  testthat::expect_equal(
    out_alt$method_residue[out_alt$item_cbs_code_crop == 254L],
    "malaysia_nbs_per_hectare"
  )
  testthat::expect_equal(
    out_alt$value_dm[out_alt$item_cbs_code_crop == 2536L],
    123
  )
  testthat::expect_equal(
    out_alt$method_residue[out_alt$item_cbs_code_crop == 2536L],
    "supplied_gross_dm:offline_field_survey"
  )
})

testthat::test_that("build_crop_residues supports wirsenius, other_residue, and years filter", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2000L, "RUS-1991-2014", 15L,             "tonnes", 1000,
    2000L, "RUS-1991-2014", 15L,             "ha",     400,
    2000L, "ESP-1800-2025", 270L,            "tonnes", 500,
    2000L, "ESP-1800-2025", 270L,            "ha",     200,
    2010L, "ESP-1800-2025", 270L,            "tonnes", 600,
    2010L, "ESP-1800-2025", 270L,            "ha",     200
  )

  wirs <- whep::build_crop_residues(
    production = prod,
    years = 2000L,
    cereal_residue = "wirsenius",
    other_residue = "ratio"
  )
  testthat::expect_identical(unique(wirs$year), 2000L)
  rus <- wirs[wirs$polity_code == "RUS-1991-2014", ]
  testthat::expect_equal(
    rus$value_dm,
    1000 *
      biomass_coef("Wheat", "Product_kgDM_kgFM") *
      wirsenius_ratio("Wheat, other cereals", "East Europe")
  )
  testthat::expect_identical(rus$method_residue, "wirsenius")
  esp <- wirs[wirs$polity_code == "ESP-1800-2025", ]
  testthat::expect_identical(esp$method_residue, "ratio")
})

testthat::test_that("build_crop_residues validates required inputs and edge cases", {
  testthat::expect_error(
    whep::build_crop_residues(production = tibble::tibble(year = 2010L)),
    class = "whep_residue_missing_columns"
  )
  testthat::expect_error(
    whep::build_crop_residues(
      production = tibble::tibble(
        year = 2010L,
        item_prod_code = 15L,
        unit = "tonnes",
        value = 100
      )
    ),
    class = "whep_residue_missing_columns"
  )
  # Oil palm per-hectare without harvested area aborts
  palm_no_ha <- tibble::tibble(
    year = 2010L,
    polity_code = "MYS-1965-2025",
    item_prod_code = 254L,
    unit = "tonnes",
    value = 1000
  )
  testthat::expect_error(
    whep::build_crop_residues(
      production = palm_no_ha,
      oil_palm_residue = "per_hectare"
    ),
    class = "whep_oil_palm_no_product"
  )
  # Supplied cane missing coverage aborts
  cane_prod <- tibble::tibble(
    year = 2010L,
    polity_code = "BRA-1909-2025",
    item_prod_code = 156L,
    unit = "tonnes",
    value = 1000
  )
  testthat::expect_error(
    whep::build_crop_residues(
      production = cane_prod,
      sugar_cane_residue = "supplied",
      sugar_cane_data = tibble::tibble(
        reporting_polity_code = character(),
        year = integer(),
        residue_dm_t = numeric(),
        source = character()
      )
    ),
    class = "whep_cane_missing_data"
  )
  # Empty crop production returns zero-row schema cleanly
  empty_out <- whep::build_crop_residues(
    production = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_prod_code = integer(),
      unit = character(),
      value = numeric()
    )
  )
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_true(all(
    c("year", "polity_code", "value", "value_dm", "residue_kgdm_kgfm") %in%
      names(empty_out)
  ))
  # example = TRUE works offline
  ex <- whep::build_crop_residues(example = TRUE)
  testthat::expect_gt(nrow(ex), 0L)
  testthat::expect_equal(ex$value_dm, ex$value * ex$residue_kgdm_kgfm)
})

testthat::test_that(".collapse_residue_destiny handles empty, NA, and mixed rows", {
  empty <- whep:::.collapse_residue_destiny(tibble::tibble(), 0L)
  testthat::expect_identical(empty$recovered, double())
  testthat::expect_identical(empty$method_residue_destiny, character())

  mixed <- tibble::tibble(
    .residue_row = c(2L, 1L, 2L, 3L),
    residue_feed_dm_t = c(10, NA_real_, 5, 2),
    residue_bedding_dm_t = c(1, 0, 2, 0),
    residue_burn_dm_t = c(3, 0, 4, 1),
    method_residue_destiny = c("m2a", "m1", "m2b", "m3"),
    method_residue_recovery = c("r2a", NA_character_, "r2b", "r3")
  )
  out <- whep:::.collapse_residue_destiny(mixed, 3L)
  testthat::expect_equal(out$recovered, c(0, 25, 3))
  testthat::expect_equal(out$feed_dm_t, c(0, 15, 2))
  testthat::expect_identical(out$method_residue_destiny, c("m1", "m2a", "m3"))
  testthat::expect_identical(
    out$method_residue_recovery,
    c(NA_character_, "r2a", "r3")
  )
})

testthat::test_that(".live_crop_prod_wide sums duplicates without mutating data.table input", {
  dt_in <- data.table::data.table(
    year = c(2010, 2010, 2010, 2010),
    polity_code = rep("ESP-1800-2025", 4L),
    item_prod_code = c(15L, 15L, 15L, 15L),
    unit = c("tonnes", "tonnes", "ha", "tonnes"),
    value = c(100, 50, 40, NA_real_)
  )
  orig_year_type <- typeof(dt_in$year)
  wide <- whep:::.live_crop_prod_wide(dt_in)
  testthat::expect_identical(typeof(dt_in$year), orig_year_type)
  testthat::expect_false("area_code" %in% names(wide))
  testthat::expect_identical(nrow(wide), 1L)
  testthat::expect_identical(wide$polity_code, "ESP-1800-2025")
  testthat::expect_equal(wide$production_t, 150)
  testthat::expect_equal(wide$area_ha, 40)
})

testthat::test_that("build_crop_residues matches across polity_code, reporting_polity_code, and legacy area_code", {
  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             2511L,          "tonnes", 1000,
    2010L, "ESP-1800-2025", 15L,             2511L,          "ha",     400,
    2010L, "RUS-1991-2014", 15L,             2511L,          "tonnes", 800,
    2010L, "RUS-1991-2014", 15L,             2511L,          "ha",     300,
    2010L, "MYS-1965-2025", 254L,            254L,           "tonnes", 83090935,
    2010L, "MYS-1965-2025", 254L,            254L,           "ha",     4850000,
    2010L, "BRA-1909-2025", 156L,            2536L,          "tonnes", 10000,
    2010L, "BRA-1909-2025", 156L,            2536L,          "ha",     120
  )
  prod_rep <- dplyr::rename(prod_pol, reporting_polity_code = "polity_code")
  pol_map <- c(
    "ESP-1800-2025" = 203L,
    "RUS-1991-2014" = 185L,
    "MYS-1965-2025" = 131L,
    "BRA-1909-2025" = 21L
  )
  prod_area <- prod_pol |>
    dplyr::mutate(area_code = unname(pol_map[.data$polity_code])) |>
    dplyr::select(-"polity_code")
  supplied <- tibble::tibble(
    reporting_polity_code = "BRA-1909-2025",
    year = 2010L,
    residue_dm_t = 999,
    source = "polity_survey"
  )

  run_live <- function(df) {
    whep::build_crop_residues(
      production = df,
      cereal_residue = "wirsenius",
      oil_palm_residue = "per_hectare",
      sugar_cane_residue = "supplied",
      sugar_cane_data = supplied
    ) |>
      dplyr::arrange(.data$polity_code, .data$item_cbs_code_crop)
  }

  out_pol <- run_live(prod_pol)
  out_rep <- run_live(prod_rep)
  out_area <- run_live(prod_area)

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_rep))
  testthat::expect_false("area_code" %in% names(out_area))
  testthat::expect_equal(out_pol, out_rep)
  testthat::expect_equal(out_pol, out_area)
  testthat::expect_equal(
    out_pol$value_dm,
    out_pol$value * out_pol$residue_kgdm_kgfm
  )
})

testthat::test_that(".residue_wirsenius_region handles empty, recycled, and NA sub-region keys", {
  testthat::expect_identical(
    whep:::.residue_wirsenius_region(character(), character()),
    character()
  )
  testthat::expect_identical(
    whep:::.residue_wirsenius_region(
      "South and Central Asia",
      c("Eastern Europe", "South-eastern Asia", NA_character_, "Southern Asia")
    ),
    c("East Europe", "East Asia", "East Europe", "South and Central Asia")
  )
  testthat::expect_identical(
    whep:::.residue_wirsenius_region(
      c("South and Central Asia", "West Europe", "East Asia", NA_character_),
      NA_character_
    ),
    c("East Europe", "East Europe", "East Asia", NA_character_)
  )
})

testthat::test_that("build_crop_residues retains area-free cane and drops zero production", {
  # whep#1551. Sugar cane per-product and supplied anchors depend only on fresh
  # stalk mass, so rows with area_ha == 0 stay eligible while zero-production
  # rows are dropped and non-cane rows remain untouched.
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value,
    2010L, "BRA-1909-2025", 156L,            2536L,          "tonnes", 1000,
    2010L, "IND-1949-2025", 156L,            2536L,          "tonnes", 0,
    2010L, "ESP-1800-2025", 270L,            2558L,          "tonnes", 500,
    2010L, "ESP-1800-2025", 270L,            2558L,          "ha",     200
  )
  out_def <- whep::build_crop_residues(production = prod)
  cane <- out_def[out_def$item_cbs_code_crop == 2536L, ]
  testthat::expect_identical(nrow(cane), 1L)
  testthat::expect_identical(cane$polity_code, "BRA-1909-2025")
  testthat::expect_equal(cane$value_dm, 140)
  testthat::expect_equal(
    cane$value,
    140 / biomass_coef("Sugarcane", "Residue_kgDM_kgFM")
  )
  testthat::expect_identical(cane$method_residue, "hassuani_2005_provisional")

  supplied <- tibble::tibble(
    reporting_polity_code = "BRA-1909-2025",
    year = 2010L,
    residue_dm_t = 150,
    source = "mitchell_larsen_2000"
  )
  out_sup <- whep::build_crop_residues(
    production = prod,
    sugar_cane_residue = "supplied",
    sugar_cane_data = supplied
  )
  testthat::expect_identical(
    out_def[out_def$item_cbs_code_crop != 2536L, ],
    out_sup[out_sup$item_cbs_code_crop != 2536L, ]
  )
  testthat::expect_equal(
    out_sup$value_dm[out_sup$item_cbs_code_crop == 2536L],
    150
  )
  testthat::expect_error(
    whep::build_crop_residues(
      production = prod,
      sugar_cane_residue = "hassuani_2005"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("build_crop_residues and .residue_ratio_corrected preserve restricted provenance", {
  prod_r <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value, ~data_access,
      2010L, "ESP-1800-2025", 15L,             2511L,          "tonnes", 1000,   "restricted",
      2010L, "ESP-1800-2025", 15L,             2511L,          "ha",     400,    "restricted"
    )
  )
  out_ipcc <- whep::build_crop_residues(
    production = prod_r,
    cereal_residue = "ipcc"
  )
  out_wirs <- whep::build_crop_residues(
    production = prod_r,
    cereal_residue = "wirsenius"
  )
  testthat::expect_identical(whep::whep_data_access(out_ipcc), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_wirs), "restricted")
  testthat::expect_gt(out_ipcc$value_dm, 0)
  testthat::expect_gt(out_wirs$value_dm, 0)

  # Duplicate product rows aggregate identically with first area label kept
  dup_prod <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_prod, ~prod_ygpit_mg, ~area_ygpit_ha,
    2010L, "Spain", "ESP-1800-2025", "Wheat",    600,            250,
    2010L, "ESP",   "ESP-1800-2025", "Wheat",    400,            150
  )
  yp <- whep:::.residue_yield_production(dup_prod, "Wheat")
  testthat::expect_identical(nrow(yp), 1L)
  testthat::expect_identical(yp$area, "Spain")
  testthat::expect_equal(yp$production_t, 1000)
  testthat::expect_equal(yp$area_ha, 400)
})

# Offline mathematical invariants, edge cases, and mocked readers --------------

testthat::test_that("build_crop_residues obeys DM conservation, scaling, yield monotonicity, and idempotency", {
  make_prod <- function(scale_p = 1, scale_a = 1) {
    tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
      2010L, "ESP-1800-2025", 15L,             "tonnes", 1000 * scale_p,
      2010L, "ESP-1800-2025", 15L,             "ha",     400 * scale_a,
      2010L, "ESP-1800-2025", 236L,            "tonnes", 500 * scale_p,
      2010L, "ESP-1800-2025", 236L,            "ha",     200 * scale_a,
      2010L, "MYS-1965-2025", 254L,            "tonnes", 10000 * scale_p,
      2010L, "MYS-1965-2025", 254L,            "ha",     500 * scale_a,
      2010L, "BRA-1909-2025", 156L,            "tonnes", 20000 * scale_p,
      2010L, "BRA-1909-2025", 156L,            "ha",     300 * scale_a,
      2010L, "ESP-1800-2025", 270L,            "tonnes", 400 * scale_p,
      2010L, "ESP-1800-2025", 270L,            "ha",     150 * scale_a
    )
  }

  base_p <- make_prod(1, 1)
  scaled_p <- make_prod(3.5, 3.5)

  for (cm in c("ipcc", "ensemble", "ratio", "wirsenius")) {
    out1 <- whep::build_crop_residues(production = base_p, cereal_residue = cm)
    out2 <- whep::build_crop_residues(production = base_p, cereal_residue = cm)
    out_sc <- whep::build_crop_residues(
      production = scaled_p,
      cereal_residue = cm
    )

    # Idempotency
    testthat::expect_identical(out1, out2)

    # DM conservation and physical bounds on every row
    testthat::expect_true(all(out1$value > 0))
    testthat::expect_true(all(out1$value_dm > 0))
    testthat::expect_true(all(
      out1$residue_kgdm_kgfm > 0 & out1$residue_kgdm_kgfm <= 1
    ))
    testthat::expect_equal(
      out1$value_dm,
      out1$value * out1$residue_kgdm_kgfm,
      tolerance = 1e-12
    )

    # Degree-1 homogeneity when production and area scale together (fixed yield)
    out1_o <- dplyr::arrange(out1, .data$polity_code, .data$item_cbs_code_crop)
    out_so <- dplyr::arrange(
      out_sc,
      .data$polity_code,
      .data$item_cbs_code_crop
    )
    testthat::expect_equal(out_so$value_dm, 3.5 * out1_o$value_dm)
    testthat::expect_equal(out_so$value, 3.5 * out1_o$value)
    testthat::expect_equal(out_so$residue_kgdm_kgfm, out1_o$residue_kgdm_kgfm)
  }

  # Monotonicity with production (yield) at fixed area and HI RPR behaviour
  p_levels <- c(500, 1000, 2000)
  for (cm in c("ipcc", "ensemble", "ratio", "wirsenius")) {
    dms <- vapply(
      p_levels,
      \(p) {
        whep::build_crop_residues(
          production = tibble::tribble(
            ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
            2010L, "ESP-1800-2025", 15L,             "tonnes", p,
            2010L, "ESP-1800-2025", 15L,             "ha",     400
          ),
          cereal_residue = cm
        )$value_dm
      },
      numeric(1L)
    )
    testthat::expect_true(all(diff(dms) > 0))
    rpr <- dms / p_levels
    if (cm %in% c("ipcc", "ensemble")) {
      # Positive intercept -> residue:product ratio falls as yield rises
      testthat::expect_true(all(diff(rpr) < 0))
    } else {
      # Pure mass-ratio methods hold residue:product ratio constant
      testthat::expect_equal(diff(rpr), c(0, 0), tolerance = 1e-12)
    }
  }

  # Area monotonicity at fixed production: positive for ipcc/ensemble/per_ha,
  # invariant for ratio/wirsenius/per_product
  w_lo <- make_prod(1, 1)
  w_hi <- make_prod(1, 2)
  dm_ipcc_lo <- whep::build_crop_residues(w_lo, cereal_residue = "ipcc")
  dm_ipcc_hi <- whep::build_crop_residues(w_hi, cereal_residue = "ipcc")
  testthat::expect_gt(
    dm_ipcc_hi$value_dm[dm_ipcc_hi$item_cbs_code_crop == 2511L],
    dm_ipcc_lo$value_dm[dm_ipcc_lo$item_cbs_code_crop == 2511L]
  )
  # Per-product oil palm & cane are invariant to area; per-hectare doubles
  testthat::expect_equal(
    dm_ipcc_hi$value_dm[dm_ipcc_hi$item_cbs_code_crop == 254L],
    dm_ipcc_lo$value_dm[dm_ipcc_lo$item_cbs_code_crop == 254L]
  )
  testthat::expect_equal(
    dm_ipcc_hi$value_dm[dm_ipcc_hi$item_cbs_code_crop == 2536L],
    dm_ipcc_lo$value_dm[dm_ipcc_lo$item_cbs_code_crop == 2536L]
  )
  palm_ha_lo <- whep::build_crop_residues(
    w_lo,
    oil_palm_residue = "per_hectare"
  )
  palm_ha_hi <- whep::build_crop_residues(
    w_hi,
    oil_palm_residue = "per_hectare"
  )
  testthat::expect_equal(
    palm_ha_hi$value_dm[palm_ha_hi$item_cbs_code_crop == 254L],
    2 * palm_ha_lo$value_dm[palm_ha_lo$item_cbs_code_crop == 254L]
  )

  # Ensemble is the exact midpoint of ipcc and ratio on wheat & soybean
  dm_i <- whep::build_crop_residues(
    w_lo,
    cereal_residue = "ipcc",
    non_cereal_residue = "ipcc"
  )
  dm_e <- whep::build_crop_residues(
    w_lo,
    cereal_residue = "ensemble",
    non_cereal_residue = "ensemble"
  )
  dm_r <- whep::build_crop_residues(
    w_lo,
    cereal_residue = "ratio",
    non_cereal_residue = "ratio"
  )
  for (code in c(2511L, 2555L)) {
    testthat::expect_equal(
      dm_e$value_dm[dm_e$item_cbs_code_crop == code],
      0.5 *
        (dm_i$value_dm[dm_i$item_cbs_code_crop == code] +
          dm_r$value_dm[dm_r$item_cbs_code_crop == code]),
      tolerance = 1e-12
    )
  }
})

testthat::test_that("build_crop_residues routes crop classes, filters non-crops, and aggregates shared CBS items", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 176L,            2546L,          NA_integer_,     "tonnes", 200,
    2010L, "ESP-1800-2025", 176L,            2546L,          NA_integer_,     "ha",     100,
    2010L, "ESP-1800-2025", 221L,            2551L,          NA_integer_,     "tonnes", 100,
    2010L, "ESP-1800-2025", 221L,            2551L,          NA_integer_,     "ha",     50,
    2010L, "ESP-1800-2025", 222L,            2551L,          NA_integer_,     "tonnes", 120,
    2010L, "ESP-1800-2025", 222L,            2551L,          NA_integer_,     "ha",     60,
    # Rows that must be excluded:
    2010L, "ESP-1800-2025", 15L,             2511L,          866L,            "tonnes", 999,
    2010L, "ESP-1800-2025", 15L,             2511L,          866L,            "ha",     999,
    2010L, "ESP-1800-2025", 15L,             3000L,          NA_integer_,     "tonnes", 500,
    2010L, "ESP-1800-2025", 15L,             3000L,          NA_integer_,     "ha",     100,
    2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "hg/ha",  25000,
    2010L, "ESP-1800-2025", NA_integer_,     2511L,          NA_integer_,     "tonnes", 300,
    2010L, "ESP-1800-2025", 767L,            2662L,          NA_integer_,     "tonnes", 400
  )

  out <- whep::build_crop_residues(production = prod)
  testthat::expect_identical(nrow(out), 2L)

  # Pulses (176 dry beans) route to Straw (2105)
  beans <- out[out$item_cbs_code_crop == 2546L, ]
  testthat::expect_identical(beans$item_cbs_code_residue, 2105L)

  # Woody tree nuts (221 almonds + 222 walnuts) route to Firewood (2107) and
  # aggregate additively onto shared CBS code 2551 with weighted kgdm inside
  # [0.687, 0.832]
  nuts <- out[out$item_cbs_code_crop == 2551L, ]
  testthat::expect_identical(nuts$item_cbs_code_residue, 2107L)
  alm <- whep::build_crop_residues(production = prod[3:4, ])
  wal <- whep::build_crop_residues(production = prod[5:6, ])
  testthat::expect_equal(nuts$value_dm, alm$value_dm + wal$value_dm)
  testthat::expect_equal(nuts$value, alm$value + wal$value)
  testthat::expect_equal(nuts$residue_kgdm_kgfm, nuts$value_dm / nuts$value)
  testthat::expect_gt(nuts$residue_kgdm_kgfm, 0.687)
  testthat::expect_lt(nuts$residue_kgdm_kgfm, 0.832)

  # All-excluded input yields clean 0-row schema
  excl_only <- whep::build_crop_residues(production = prod[7:13, ])
  testthat::expect_identical(nrow(excl_only), 0L)
  testthat::expect_named(excl_only, names(out))
})

testthat::test_that("build_crop_residues handles edge cases, abort branches, and mocked get_primary_production", {
  # Single-row area-free oil palm (per_product) and sugar cane (per_product)
  palm_1 <- tibble::tibble(
    year = 2010L,
    polity_code = "MYS-1965-2025",
    item_prod_code = 254L,
    unit = "tonnes",
    value = 83090935
  )
  out_p1 <- whep::build_crop_residues(production = palm_1)
  testthat::expect_identical(nrow(out_p1), 1L)
  testthat::expect_equal(out_p1$value_dm, malaysia_2010_dm)

  # Negative, zero, and NA values return 0-row schema cleanly
  bad_vals <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             "tonnes", -100,
    2010L, "ESP-1800-2025", 15L,             "ha",     400,
    2010L, "ESP-1800-2025", 27L,             "tonnes", 0,
    2010L, "ESP-1800-2025", 27L,             "ha",     50,
    2010L, "ESP-1800-2025", 236L,            "tonnes", NA_real_,
    2010L, "ESP-1800-2025", 236L,            "ha",     100
  )
  testthat::expect_identical(
    nrow(whep::build_crop_residues(production = bad_vals)),
    0L
  )

  # Years filter with zero matches returns 0-row schema
  testthat::expect_identical(
    nrow(whep::build_crop_residues(production = palm_1, years = 1990L)),
    0L
  )

  # Non-data-frame production aborts
  testthat::expect_error(
    whep::build_crop_residues(production = list(year = 2010L)),
    class = "whep_residue_missing_columns"
  )

  # Invalid method choices across all 5 method args
  testthat::expect_error(
    whep::build_crop_residues(production = palm_1, cereal_residue = "bad"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_crop_residues(production = palm_1, oil_palm_residue = "bad"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_crop_residues(production = palm_1, non_cereal_residue = "bad"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_crop_residues(production = palm_1, other_residue = "bad"),
    class = "rlang_error"
  )

  # Duplicate live sugar cane polity-year (distinct item_cbs_code) aborts
  dup_cane <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value,
    2010L, "BRA-1909-2025", 156L,            2536L,          "tonnes", 500,
    2010L, "BRA-1909-2025", 156L,            2537L,          "tonnes", 500
  )
  testthat::expect_error(
    whep::build_crop_residues(
      production = dup_cane,
      sugar_cane_residue = "supplied",
      sugar_cane_data = .cane_supplied_fixture()
    ),
    class = "whep_residue_anchor_duplicate"
  )

  # Unknown polity_code under wirsenius cereal method aborts cleanly
  unk_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "ZZZ-1900-2025", 15L,             "tonnes", 1000,
    2010L, "ZZZ-1900-2025", 15L,             "ha",     400
  )
  testthat::expect_error(
    whep::build_crop_residues(
      production = unk_pol,
      cereal_residue = "wirsenius"
    ),
    class = "whep_residue_pin_ratio"
  )

  # Mocked get_primary_production() when production = NULL (no network, no <<-)
  mock_env <- new.env(parent = emptyenv())
  mock_env$calls <- 0L
  mock_env$years <- NULL
  mock_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             "tonnes", 1000,
    2010L, "ESP-1800-2025", 15L,             "ha",     400
  )
  testthat::local_mocked_bindings(
    get_primary_production = function(years = NULL, ...) {
      mock_env$calls <- mock_env$calls + 1L
      mock_env$years <- years
      mock_prod
    }
  )
  via_mock <- whep::build_crop_residues(years = 2010L)
  via_direct <- whep::build_crop_residues(production = mock_prod, years = 2010L)
  testthat::expect_identical(mock_env$calls, 1L)
  testthat::expect_identical(mock_env$years, 2010L)
  testthat::expect_identical(via_mock, via_direct)
})

testthat::test_that("build_crop_residues has data.table parity, immutability, and full restricted propagation", {
  prod_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             "tonnes", 1000,
    2010L, "ESP-1800-2025", 15L,             "ha",     400,
    2010L, "BRA-1909-2025", 156L,            "tonnes", 2000,
    2010L, "MYS-1965-2025", 254L,            "tonnes", 5000,
    2010L, "MYS-1965-2025", 254L,            "ha",     250
  )
  prod_dt <- data.table::as.data.table(prod_tbl)
  snap_cols <- names(prod_dt)
  snap_nrow <- nrow(prod_dt)

  out_tbl <- whep::build_crop_residues(production = prod_tbl)
  out_dt <- whep::build_crop_residues(production = prod_dt)

  testthat::expect_identical(out_dt, out_tbl)
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_false(inherits(out_dt, "data.table"))
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_identical(names(prod_dt), snap_cols)
  testthat::expect_identical(nrow(prod_dt), snap_nrow)

  # Restricted provenance propagates from sugar_cane_data even when production
  # is public (both non-empty and 0-row filtered outputs)
  r_tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  sup_r <- whep::whep_carry_access(.cane_supplied_fixture(), r_tag)
  out_sup_r <- whep::build_crop_residues(
    production = prod_tbl,
    sugar_cane_residue = "supplied",
    sugar_cane_data = sup_r
  )
  testthat::expect_identical(whep::whep_data_access(out_sup_r), "restricted")
  testthat::expect_true(inherits(out_sup_r, "whep_restricted_tbl"))
  testthat::expect_null(attr(out_sup_r, ".internal.selfref"))

  out_empty_r <- whep::build_crop_residues(
    production = prod_tbl,
    years = 1999L,
    sugar_cane_residue = "supplied",
    sugar_cane_data = sup_r
  )
  testthat::expect_identical(nrow(out_empty_r), 0L)
  testthat::expect_identical(whep::whep_data_access(out_empty_r), "restricted")
})

testthat::test_that("pin-path residue helpers cover NA polities, abort guards, and empty yields", {
  # .residue_ratio_membership with all-NA polities returns input untouched
  na_pol <- tibble::tibble(
    year = 2010L,
    polity_code = NA_character_,
    item_prod = "Wheat",
    prod_ygpit_mg = 500
  )
  testthat::expect_identical(whep:::.residue_ratio_membership(na_pol), na_pol)

  # Unknown non-NA polity aborts in .residue_ratio_membership
  unk_res <- dplyr::mutate(na_pol, polity_code = "ZZZ-1900-2025")
  testthat::expect_error(
    whep:::.residue_ratio_membership(unk_res),
    class = "whep_residue_pin_ratio"
  )

  # .residue_cereal_wirsenius aborts on unknown name_biomass
  bad_bm <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_prod = "Wheat",
    name_biomass = "Not_a_biomass_name",
    prod_ygpit_mg = 500
  )
  testthat::expect_error(
    whep:::.residue_cereal_wirsenius(bad_bm),
    class = "whep_residue_cereal_unpriced"
  )

  # .check_yield_priced aborts when production_t > 0 gets zero or NA residue
  testthat::expect_error(
    whep:::.check_yield_priced(tibble::tibble(
      item_prod = "Wheat",
      production_t = 100,
      residue_dm_t = 0
    )),
    class = "whep_residue_unpriced"
  )
  testthat::expect_error(
    whep:::.check_yield_priced(tibble::tibble(
      item_prod = "Wheat",
      production_t = 100,
      residue_dm_t = NA_real_
    )),
    class = "whep_residue_unpriced"
  )

  # .residue_yield_production on 0 matching crops preserves schema and access
  r_tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  prod_w <- whep::whep_carry_access(
    tibble::tibble(
      year = 2010L,
      area = "Spain",
      polity_code = "ESP-1800-2025",
      item_prod = "Wheat",
      prod_ygpit_mg = 100,
      area_ygpit_ha = 40
    ),
    r_tag
  )
  yp_empty <- whep:::.residue_yield_production(prod_w, "Barley")
  testthat::expect_identical(nrow(yp_empty), 0L)
  testthat::expect_true("area" %in% names(yp_empty))
  testthat::expect_identical(whep::whep_data_access(yp_empty), "restricted")

  yp_no_area <- whep:::.residue_yield_production(
    dplyr::select(prod_w, -"area"),
    "Barley"
  )
  testthat::expect_identical(nrow(yp_no_area), 0L)
  testthat::expect_false("area" %in% names(yp_no_area))

  # .residue_anchor_basis rejects negative, Inf, and non-numeric values
  anchor <- list(
    basis = "prod_ygpit_mg",
    label = "sugar cane",
    arg = "sugar_cane_residue",
    class = "whep_sugar_cane_no_product"
  )
  base_p <- tibble::tibble(
    year = 2010L,
    anchor_polity_code = "BRA-1909-2025",
    anchor_source_code = 0L,
    prod_ygpit_mg = 100
  )
  for (bad_v in list(-1, Inf, "100")) {
    testthat::expect_error(
      whep:::.residue_anchor_basis(
        dplyr::mutate(base_p, prod_ygpit_mg = bad_v),
        anchor
      ),
      class = "whep_residue_anchor_bad_product"
    )
  }

  # .residue_anchor_kgdm rejects 0, negative, NA, missing, and duplicate rows
  for (bad_f in c(0, -0.2, NA_real_)) {
    testthat::expect_error(whep:::.residue_anchor_kgdm(
      "Sugarcane",
      tibble::tibble(Name_biomass = "Sugarcane", Residue_kgDM_kgFM = bad_f)
    ))
  }
  testthat::expect_error(whep:::.residue_anchor_kgdm(
    "Sugarcane",
    tibble::tibble(
      Name_biomass = c("Sugarcane", "Sugarcane"),
      Residue_kgDM_kgFM = c(0.48, 0.48)
    )
  ))

  # .residue_anchored is a no-op without name_biomass column or matching rows
  no_bm <- tibble::tibble(year = 2010L, prod_ygpit_mg = 10)
  testthat::expect_identical(
    whep:::.residue_anchored(no_bm, no_bm, list(name_biomass = "Sugarcane")),
    no_bm
  )

  # .check_cane_supplied_data rejects non-df, missing col, fractional year,
  # negative/Inf DM, blank polity_code, non-char source
  sup <- .cane_supplied_fixture()
  testthat::expect_error(
    whep:::.check_cane_supplied_data(list(year = 2010L)),
    class = "whep_cane_invalid_data"
  )
  testthat::expect_error(
    whep:::.check_cane_supplied_data(dplyr::select(sup, -"source")),
    class = "whep_cane_invalid_data"
  )
  testthat::expect_error(
    whep:::.check_cane_supplied_data(dplyr::mutate(sup, year = 2010.5)),
    class = "whep_cane_invalid_data"
  )
  testthat::expect_error(
    whep:::.check_cane_supplied_data(dplyr::mutate(sup, residue_dm_t = -5)),
    class = "whep_cane_invalid_data"
  )
  testthat::expect_error(
    whep:::.check_cane_supplied_data(dplyr::mutate(sup, residue_dm_t = Inf)),
    class = "whep_cane_invalid_data"
  )
  testthat::expect_error(
    whep:::.check_cane_supplied_data(
      dplyr::mutate(sup, reporting_polity_code = "  ")
    ),
    class = "whep_cane_invalid_data"
  )
  testthat::expect_error(
    whep:::.check_cane_supplied_data(dplyr::mutate(sup, source = 123L)),
    class = "whep_cane_invalid_data"
  )
})

# Regression tests for mechanical bugs (W679 Bugs 1-4) -----------------------

testthat::test_that("cane supplied validation and anchor uniqueness accept data.table inputs", {
  sup_tbl <- .cane_supplied_fixture()
  sup_dt <- data.table::as.data.table(sup_tbl)
  snap_names <- names(sup_dt)

  testthat::expect_no_error(whep:::.check_cane_supplied_data(sup_dt))
  testthat::expect_identical(names(sup_dt), snap_names)

  # Duplicate key inside data.table must still abort cleanly
  dup_dt <- data.table::rbindlist(list(sup_dt, sup_dt))
  testthat::expect_error(
    whep:::.check_cane_supplied_data(dup_dt),
    class = "whep_cane_invalid_data"
  )

  # NA inside data.table must still abort cleanly
  na_dt <- data.table::copy(sup_dt)
  na_dt[1L, source := NA_character_]
  testthat::expect_error(
    whep:::.check_cane_supplied_data(na_dt),
    class = "whep_cane_invalid_data"
  )

  # End-to-end build_crop_residues with data.table sugar_cane_data
  prod_cane <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "BRA-1909-2025", 156L,            "tonnes", 2000
  )
  out_tbl <- whep::build_crop_residues(
    production = prod_cane,
    sugar_cane_residue = "supplied",
    sugar_cane_data = sup_tbl
  )
  out_dt <- whep::build_crop_residues(
    production = prod_cane,
    sugar_cane_residue = "supplied",
    sugar_cane_data = sup_dt
  )
  testthat::expect_identical(out_dt, out_tbl)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_identical(names(sup_dt), snap_names)

  # .check_anchor_unique accepts data.table and catches duplicates
  anc_dt <- data.table::data.table(
    year = c(2010L, 2011L),
    anchor_polity_code = c("BRA-1909-2025", "BRA-1909-2025"),
    anchor_source_code = c(0L, 0L)
  )
  testthat::expect_no_error(whep:::.check_anchor_unique(anc_dt))
  testthat::expect_error(
    whep:::.check_anchor_unique(data.table::rbindlist(list(anc_dt, anc_dt))),
    class = "whep_residue_anchor_duplicate"
  )

  # .residue_sugar_cane_anchored accepts data.table inputs and returns tibble
  res_dt <- data.table::data.table(
    year = 2010L,
    area = "Brazil",
    polity_code = "BRA-1909-2025",
    name_biomass = "Sugarcane",
    prod_ygpit_mg = 100
  )
  prod_dt <- data.table::data.table(
    year = 2010L,
    area = "Brazil",
    polity_code = "BRA-1909-2025",
    name_biomass = "Sugarcane",
    prod_ygpit_mg = 1000
  )
  out_anc <- whep:::.residue_sugar_cane_anchored(
    res_dt,
    prod_dt,
    method = "per_product"
  )
  testthat::expect_s3_class(out_anc, "tbl_df")
  testthat::expect_false(inherits(out_anc, "data.table"))
  testthat::expect_null(attr(out_anc, ".internal.selfref"))
})

testthat::test_that("build_crop_residues aborts loudly on non-finite production values", {
  # Inf + -Inf -> NaN on duplicate cereal rows must abort with structured class
  inf_cancel <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             "tonnes", Inf,
    2010L, "ESP-1800-2025", 15L,             "tonnes", -Inf,
    2010L, "ESP-1800-2025", 15L,             "ha",     400
  )
  testthat::expect_error(
    whep::build_crop_residues(production = inf_cancel),
    class = "whep_residue_bad_value"
  )

  # Single Inf must abort rather than producing residue_kgdm_kgfm = NaN
  single_inf <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             "tonnes", Inf,
    2010L, "ESP-1800-2025", 15L,             "ha",     400
  )
  testthat::expect_error(
    whep::build_crop_residues(production = single_inf),
    class = "whep_residue_bad_value"
  )

  # NaN value must also abort loudly
  nan_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             "tonnes", NaN,
    2010L, "ESP-1800-2025", 15L,             "ha",     400
  )
  testthat::expect_error(
    whep::build_crop_residues(production = nan_prod),
    class = "whep_residue_bad_value"
  )

  # Oil palm per_hectare with Inf + -Inf must abort cleanly (no base-R crash)
  palm_inf <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "MYS-1965-2025", 254L,            "tonnes", Inf,
    2010L, "MYS-1965-2025", 254L,            "tonnes", -Inf,
    2010L, "MYS-1965-2025", 254L,            "ha",     500
  )
  testthat::expect_error(
    whep::build_crop_residues(
      production = palm_inf,
      oil_palm_residue = "per_hectare"
    ),
    class = "whep_residue_bad_value"
  )
})

testthat::test_that(".residue_anchored and .residue_cane_supplied propagate restricted provenance", {
  r_tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  cane_res <- tibble::tibble(
    name_biomass = "Sugarcane",
    year = 2010L,
    area = "Brazil",
    polity_code = "BRA-1909-2025",
    prod_ygpit_mg = 100
  )
  cane_prod_r <- whep::whep_carry_access(
    tibble::tibble(
      name_biomass = "Sugarcane",
      year = 2010L,
      area = "Brazil",
      polity_code = "BRA-1909-2025",
      prod_ygpit_mg = 1000
    ),
    r_tag
  )
  sup_r <- whep::whep_carry_access(
    tibble::tibble(
      reporting_polity_code = "BRA-1909-2025",
      year = 2010L,
      residue_dm_t = 123,
      source = "s"
    ),
    r_tag
  )

  out_anc <- whep:::.residue_sugar_cane_anchored(
    cane_res,
    cane_prod_r,
    method = "per_product"
  )
  testthat::expect_identical(whep::whep_data_access(out_anc), "restricted")
  testthat::expect_true(inherits(out_anc, "whep_restricted_tbl"))

  out_sup <- whep:::.residue_cane_supplied(cane_res, sup_r)
  testthat::expect_identical(whep::whep_data_access(out_sup), "restricted")
  testthat::expect_true(inherits(out_sup, "whep_restricted_tbl"))

  # Also when residues carries restricted access and products/supplied is public
  cane_res_r <- whep::whep_carry_access(cane_res, r_tag)
  cane_prod_pub <- tibble::tibble(
    name_biomass = "Sugarcane",
    year = 2010L,
    area = "Brazil",
    polity_code = "BRA-1909-2025",
    prod_ygpit_mg = 1000
  )
  out_anc_res_r <- whep:::.residue_sugar_cane_anchored(
    cane_res_r,
    cane_prod_pub,
    method = "per_product"
  )
  testthat::expect_identical(
    whep::whep_data_access(out_anc_res_r),
    "restricted"
  )
})

testthat::test_that(".residue_wirsenius_region aborts on incompatible non-unit lengths", {
  testthat::expect_error(
    whep:::.residue_wirsenius_region(
      c("South and Central Asia", "West Europe"),
      c("Eastern Europe", "Southern Europe", "South-eastern Asia")
    ),
    class = "whep_residue_region_length"
  )
  testthat::expect_error(
    whep:::.residue_wirsenius_region(
      c("South and Central Asia", "West Europe", "East Asia"),
      c("Eastern Europe", "Southern Europe")
    ),
    class = "whep_residue_region_length"
  )
  testthat::expect_error(
    whep:::.residue_wirsenius_region(
      character(0L),
      c("Eastern Europe", "Southern Europe")
    ),
    class = "whep_residue_region_length"
  )
})
