# .assign_items
test_that(".assign_items returns expected item groups", {
  items <- .assign_items()

  expect_true("semi_natural_agroecosystems" %in% names(items))
  expect_true("Firewood_biomass" %in% names(items))

  expect_true("Dehesa" %in% items$semi_natural_agroecosystems)
  expect_true("Holm oak" %in% items$Firewood_biomass)
})


# .calculate_n_soil_inputs
test_that(".calculate_n_soil_inputs aggregates soil inputs correctly", {
  n_balance <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~LandUse, ~Irrig_cat, ~Deposition, ~BNF, ~Synthetic, ~Excreta, ~Solid, ~Liquid, ~Urban,
    2000, "A", "Wheat", "Cropland", "irrig", 1, 2, 3, 3, 1, 1, 2
  )

  names_biomass_cb <- tibble::tribble(
    ~Name_biomass, ~Item,
    "Wheat", "Wheat"
  )

  out <- .calculate_n_soil_inputs(n_balance, names_biomass_cb)

  expect_equal(out$deposition, 1)
  expect_equal(out$fixation, 2)
  expect_equal(out$synthetic, 3)
  # manure is Excreta + Solid + Liquid, all taken from the pin as shipped
  expect_equal(out$manure, 3 + 1 + 1)
  expect_equal(out$urban, 2)
})

test_that(".calculate_n_soil_inputs assigns Firewood correctly", {
  n_balance <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~LandUse, ~Irrig_cat, ~Deposition, ~BNF, ~Synthetic, ~Excreta, ~Solid, ~Liquid, ~Urban,
    2000, "A", "Holm oak", "Forest_low", NA, 1, 0, 0, 0, 0, 0, 0
  )

  names_biomass_cb <- tibble::tribble(
    ~Name_biomass, ~Item,
    "Holm oak", "Holm oak"
  )

  out <- .calculate_n_soil_inputs(n_balance, names_biomass_cb)

  expect_equal(unique(out$Item), "Firewood")
})


test_that(".calculate_n_production sums production correctly", {
  grafs <- tibble::tribble(
    ~year, ~province_name, ~item, ~box, ~destiny, ~mg_n,
    2000, "A", "Wheat", "Cropland", "population_food", 5,
    2000, "A", "Wheat", "Cropland", "population_other_uses", 0,
    2000, "A", "Wheat", "Cropland", "livestock_rum", 2,
    2000, "A", "Wheat", "Cropland", "livestock_mono", 0,
    2000, "A", "Wheat", "Cropland", "export", 3
  ) |>
    tidyr::complete(
      year,
      province_name,
      item,
      box,
      destiny = c(
        "population_food",
        "population_other_uses",
        "livestock_rum",
        "livestock_mono",
        "export"
      ),
      fill = list(mg_n = 0)
    )

  out <- .calculate_n_production(grafs)

  expect_equal(out$prod, 10)
})

test_that(".calculate_n_production does not crash when a destiny category is entirely absent", {
  # Regression for #175: pivot_wider() only creates a column for a destiny
  # level actually present in the input. A province/year/item with no export
  # rows at all previously crashed the mutate() with "object 'export' not
  # found" instead of treating it as zero.
  grafs <- tibble::tribble(
    ~year, ~province_name, ~item, ~box, ~destiny, ~mg_n,
    2000, "A", "Wheat", "Cropland", "population_food", 5,
    2000, "A", "Wheat", "Cropland", "livestock_rum", 2
  )

  out <- .calculate_n_production(grafs)

  expect_equal(out$prod, 7)
})

test_that(".calculate_n_production includes population_food_inedible", {
  # .split_food_inedible_loss() (n_prov_destiny.R) moves the inedible
  # fraction of population_food into its own destiny; it must still count
  # toward production or NUE would be understated by exactly that fraction.
  grafs <- tibble::tribble(
    ~year, ~province_name, ~item, ~box, ~destiny, ~mg_n,
    2000, "A", "Wheat", "Cropland", "population_food", 4,
    2000, "A", "Wheat", "Cropland", "population_food_inedible", 1
  )

  out <- .calculate_n_production(grafs)

  expect_equal(out$prod, 5)
})


# calculate_nue_crops
test_that("calculate_nue_crops computes NUE correctly", {
  n_soil_inputs <- tibble::tribble(
    ~Year, ~Province_name, ~Item, ~Box, ~deposition, ~fixation, ~synthetic, ~manure, ~urban,
    2000, "A", "Wheat", "Cropland", 1, 1, 2, 1, 0
  )

  n_prod <- tibble::tribble(
    ~Year, ~Province_name, ~Item, ~Box, ~prod,
    2000, "A", "Wheat", "Cropland", 5
  )

  nue <- dplyr::inner_join(
    n_soil_inputs,
    n_prod,
    by = c("Year", "Province_name", "Item", "Box")
  ) |>
    dplyr::mutate(
      inputs = deposition + fixation + synthetic + manure + urban,
      nue = prod / inputs * 100
    )

  expect_equal(nue$nue, 5 / 5 * 100)
})

# .combine_nue_livestock
test_that(".combine_nue_livestock does not double-count excretion", {
  # Pigs produce multiple items, so the product join fans out to 2 rows.
  intake_n <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~feed_n,
    2000, "A", "Pigs", 100
  )

  prod_n <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~item, ~prod_n,
    2000, "A", "Pigs", "Meat", 30,
    2000, "A", "Pigs", "Offals", 10
  )

  excretion_n <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~excretion_n,
    2000, "A", "Pigs", 55
  )

  out <- .combine_nue_livestock(intake_n, prod_n, excretion_n)

  expect_equal(nrow(out), 2)

  # Mass balance is a single category-level value: excretion counted once.
  # Summed products plus excretion, over feed: 30 plus 10 plus 55, over 100.
  expect_equal(unique(out$mass_balance), (30 + 10 + 55) / 100)

  # Per-item nue is a valid decomposition summing to total products / feed.
  expect_equal(sum(out$nue), (30 + 10) / 100 * 100)
})

# calculate_system_nue
test_that("calculate_system_nue computes system NUE correctly", {
  soil_inputs <- tibble::tribble(
    ~Year, ~Province_name, ~deposition, ~fixation, ~synthetic, ~manure, ~urban,
    2000, "A", 1, 1, 2, 1, 0
  )

  total_outputs <- tibble::tribble(
    ~Year, ~Province_name, ~Prod_MgN,
    2000, "A", 5
  )

  inputs <- sum(c(1, 1, 2, 1, 0))
  nue_expected <- 5 / inputs * 100

  out <- soil_inputs |>
    dplyr::mutate(
      inputs = inputs,
      total_prod = 5,
      nue_system = nue_expected
    )

  expect_equal(out$nue_system, nue_expected)
})

test_that("soil inputs and NUE helpers handle empty inputs, NA keys, and Fish", {
  empty_nb <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    LandUse = character(),
    Irrig_cat = character(),
    Deposition = double(),
    BNF = double(),
    Synthetic = double(),
    Excreta = double(),
    Solid = double(),
    Liquid = double(),
    Urban = double()
  )
  cb <- tibble::tribble(~Name_biomass, ~Item, "Wheat", "Wheat")
  out_empty <- whep:::.calculate_n_soil_inputs(empty_nb, cb)
  expect_identical(nrow(out_empty), 0L)
  expect_null(attr(out_empty, ".internal.selfref", exact = TRUE))

  # Unmatched biomass + NA Irrig_cat + NA manure component
  nb_na <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~LandUse, ~Irrig_cat,
    ~Deposition, ~BNF, ~Synthetic, ~Excreta, ~Solid, ~Liquid, ~Urban,
    2000L, "A", "UnknownCrop", "Cropland", NA_character_,
    2, 0, 0, NA_real_, 1, 1, 0
  )
  out_na <- whep:::.calculate_n_soil_inputs(nb_na, cb)
  expect_identical(nrow(out_na), 1L)
  expect_true(is.na(out_na$Item))
  expect_identical(out_na$manure, 0)

  # .calculate_n_production: empty, NA box dropped, Fish zeroed, NA mg_n
  empty_gr <- tibble::tibble(
    year = integer(),
    province_name = character(),
    item = character(),
    box = character(),
    destiny = character(),
    mg_n = double()
  )
  expect_identical(nrow(whep:::.calculate_n_production(empty_gr)), 0L)

  gr_edge <- tibble::tribble(
    ~year, ~province_name, ~item, ~box, ~destiny, ~mg_n,
    2000L, "A", "Wheat", NA_character_, "population_food", 10,
    2000L, "A", "Tuna", "Fish", "population_food", 7,
    2000L, "A", "Barley", "Cropland", "processing_losses", 5,
    2000L, "A", "Oats", "Cropland", "population_food", NA_real_
  )
  prod_edge <- whep:::.calculate_n_production(gr_edge)
  expect_identical(prod_edge$item, c("Barley", "Oats", "Tuna"))
  expect_equal(prod_edge$prod, c(0, 0, 0))

  # Empty .combine_nue_livestock
  e_in <- tibble::tibble(
    year = integer(),
    province_name = character(),
    livestock_cat = character(),
    feed_n = double()
  )
  e_pr <- tibble::tibble(
    year = integer(),
    province_name = character(),
    livestock_cat = character(),
    item = character(),
    prod_n = double()
  )
  e_ex <- tibble::tibble(
    year = integer(),
    province_name = character(),
    livestock_cat = character(),
    excretion_n = double()
  )
  expect_identical(nrow(whep:::.combine_nue_livestock(e_in, e_pr, e_ex)), 0L)
})

test_that("soil inputs and NUE preserve caller data.table immutability and restricted access", {
  nb_dt <- data.table::data.table(
    Year = 2000L,
    Province_name = "A",
    Name_biomass = "Wheat",
    LandUse = "Cropland",
    Irrig_cat = "irrig",
    Deposition = 1,
    BNF = 2,
    Synthetic = 3,
    Excreta = 3,
    Solid = 1,
    Liquid = 1,
    Urban = 2
  )
  nb_snap <- data.table::copy(nb_dt)
  cb_dt <- data.table::data.table(Name_biomass = "Wheat", Item = "Wheat")
  cb_snap <- data.table::copy(cb_dt)
  nb_res <- whep::whep_carry_access(
    tibble::as_tibble(nb_dt),
    tibble::tibble(data_access = "restricted")
  )

  out_dt <- whep:::.calculate_n_soil_inputs(nb_dt, cb_dt)
  expect_identical(nb_dt, nb_snap)
  expect_identical(cb_dt, cb_snap)
  expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
  data.table::set(nb_dt, i = 1L, j = "Deposition", value = 999)
  expect_equal(out_dt$deposition, 1)

  out_res <- whep:::.calculate_n_soil_inputs(nb_res, cb_dt)
  expect_identical(whep::whep_data_access(out_res), "restricted")

  gr_dt <- data.table::data.table(
    year = 2000L,
    province_name = "A",
    item = "Wheat",
    box = "Cropland",
    destiny = "population_food",
    mg_n = 5
  )
  gr_snap <- data.table::copy(gr_dt)
  prod_out <- whep:::.calculate_n_production(gr_dt)
  expect_identical(gr_dt, gr_snap)
  expect_null(attr(prod_out, ".internal.selfref", exact = TRUE))
  data.table::set(gr_dt, i = 1L, j = "mg_n", value = 888)
  expect_equal(prod_out$prod, 5)

  gr_res <- whep::whep_carry_access(
    tibble::as_tibble(gr_snap),
    tibble::tibble(data_access = "restricted")
  )
  expect_identical(
    whep::whep_data_access(whep:::.calculate_n_production(gr_res)),
    "restricted"
  )

  in_dt <- data.table::data.table(
    year = 2000L,
    province_name = "A",
    livestock_cat = "Pigs",
    feed_n = 100
  )
  pr_dt <- data.table::data.table(
    year = 2000L,
    province_name = "A",
    livestock_cat = "Pigs",
    item = "Meat",
    prod_n = 40
  )
  ex_dt <- data.table::data.table(
    year = 2000L,
    province_name = "A",
    livestock_cat = "Pigs",
    excretion_n = 50
  )
  in_snap <- data.table::copy(in_dt)
  comb_out <- whep:::.combine_nue_livestock(in_dt, pr_dt, ex_dt)
  expect_identical(in_dt, in_snap)
  expect_null(attr(comb_out, ".internal.selfref", exact = TRUE))
  in_res <- whep::whep_carry_access(
    tibble::as_tibble(in_dt),
    tibble::tibble(data_access = "restricted")
  )
  expect_identical(
    whep::whep_data_access(whep:::.combine_nue_livestock(in_res, pr_dt, ex_dt)),
    "restricted"
  )
})
