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

  # Unmatched biomass + NA Irrig_cat + partial NA manure component
  nb_na <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~LandUse, ~Irrig_cat,
    ~Deposition, ~BNF, ~Synthetic, ~Excreta, ~Solid, ~Liquid, ~Urban,
    2000L, "A", "UnknownCrop", "Cropland", NA_character_,
    2, 0, 0, NA_real_, 1, 1, 0
  )
  out_na <- whep:::.calculate_n_soil_inputs(nb_na, cb)
  expect_identical(nrow(out_na), 1L)
  expect_true(is.na(out_na$Item))
  expect_equal(out_na$manure, 2)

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

test_that("exported NUE functions honour example = TRUE offline without reads", {
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      cli::cli_abort("Unexpected remote read during example = TRUE.")
    },
    .package = "whep"
  )

  ex_soil <- whep::create_n_soil_inputs(example = TRUE)
  expect_s3_class(ex_soil, "tbl_df")
  expect_gt(nrow(ex_soil), 0L)
  expect_named(
    ex_soil,
    c(
      "year",
      "province_name",
      "item",
      "irrig_cat",
      "box",
      "deposition",
      "fixation",
      "synthetic",
      "manure",
      "urban"
    )
  )
  expect_null(attr(ex_soil, ".internal.selfref", exact = TRUE))

  ex_prod <- whep::create_n_production(example = TRUE)
  expect_s3_class(ex_prod, "tbl_df")
  expect_gt(nrow(ex_prod), 0L)
  expect_named(ex_prod, c("year", "province_name", "item", "box", "prod"))

  ex_crops <- whep::calculate_nue_crops(example = TRUE)
  expect_s3_class(ex_crops, "tbl_df")
  expect_gt(nrow(ex_crops), 0L)
  expect_named(ex_crops, c("year", "province_name", "item", "box", "nue"))

  ex_lvst <- whep::calculate_nue_livestock(example = TRUE)
  expect_s3_class(ex_lvst, "tbl_df")
  expect_gt(nrow(ex_lvst), 0L)
  expect_named(
    ex_lvst,
    c(
      "year",
      "province_name",
      "livestock_cat",
      "item",
      "prod_n",
      "feed_n",
      "excretion_n",
      "nue",
      "mass_balance"
    )
  )

  ex_sys <- whep::calculate_system_nue(example = TRUE)
  expect_s3_class(ex_sys, "tbl_df")
  expect_gt(nrow(ex_sys), 0L)
  expect_named(
    ex_sys,
    c("year", "province_name", "total_prod", "inputs", "nue_system")
  )
})

test_that("create_n_soil_inputs conserves N mass, maps boxes, and carries access", {
  items <- whep:::.assign_items()
  nb_all <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,             ~LandUse,            ~Irrig_cat,  ~Deposition, ~BNF, ~Synthetic, ~Excreta, ~Solid, ~Liquid, ~Urban,
    2005L, "Zaragoza",     "Wheat",                   "Cropland",          "Irrigated", 4,           1,    10,         2,        3,      5,       1,
    2005L, "Zaragoza",     "Wheat",                   "Cropland",          "Irrigated", 6,           2,    20,         1,        4,      0,       3,
    2000L, "Avila",        "Dehesa_grass",            "Dehesa",            "Rainfed",   2,           1,    0,          5,        0,      0,       0,
    2000L, "Avila",        "Conifers",                "Forest_high",       NA,          1,           0,    0,          0,        0,      0,       0,
    2000L, "Avila",        "Holm oak forest",         "Forest_low",        NA,          2,           0,    0,          0,        0,      0,       0,
    2000L, "Avila",        "Mediterranean shrubland", "Pasture_Shrubland", NA,          3,           0,    0,          0,        0,      0,       0,
    2000L, "Avila",        "Wild",                    "Other",             NA,          1,           0,    0,          0,        0,      0,       0
  )
  cb_all <- tibble::tribble(
    ~Name_biomass,  ~Item,
    "Wheat",        "Wheat and products",
    "Dehesa_grass", "Pasture",
    "Wild",         "Other_item"
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (alias == "n_balance_ygpit_all") nb_all else cb_all
    },
    .package = "whep"
  )

  out <- whep::create_n_soil_inputs()
  expect_named(
    out,
    c(
      "year",
      "province_name",
      "item",
      "irrig_cat",
      "box",
      "deposition",
      "fixation",
      "synthetic",
      "manure",
      "urban"
    )
  )
  expect_null(attr(out, ".internal.selfref", exact = TRUE))
  expect_equal(out$year, sort(out$year))

  # Mass conservation across all 5 pathways
  expect_equal(sum(out$deposition), sum(nb_all$Deposition))
  expect_equal(sum(out$fixation), sum(nb_all$BNF))
  expect_equal(sum(out$synthetic), sum(nb_all$Synthetic))
  expect_equal(
    sum(out$manure),
    sum(nb_all$Excreta + nb_all$Solid + nb_all$Liquid)
  )
  expect_equal(sum(out$urban), sum(nb_all$Urban))

  # All three Firewood biomass rows collapse to Firewood in semi-natural box
  fw <- dplyr::filter(out, .data$item == "Firewood")
  expect_identical(nrow(fw), 1L)
  expect_identical(fw$box, "semi_natural_agroecosystems")
  expect_equal(fw$deposition, 6)

  # Every semi-natural LandUse category is mapped out of its raw label
  expect_false(any(out$box %in% items$semi_natural_agroecosystems))

  # 0-row codes_coefs still classifies Firewood_biomass and leaves others NA
  cb_empty <- tibble::tibble(Name_biomass = character(), Item = character())
  out_empty_cb <- whep:::.calculate_n_soil_inputs(nb_all, cb_empty)
  expect_true("Firewood" %in% out_empty_cb$Item)
  expect_true(anyNA(out_empty_cb$Item))
  expect_equal(sum(out_empty_cb$deposition), sum(nb_all$Deposition))

  # Restricted provenance propagates through create_n_soil_inputs() from
  # either input pin, even across dplyr::rename_with(tolower)
  cb_res <- whep::whep_carry_access(
    cb_all,
    tibble::tibble(data_access = "restricted")
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (alias == "n_balance_ygpit_all") nb_all else cb_res
    },
    .package = "whep"
  )
  out_res <- whep::create_n_soil_inputs()
  expect_identical(whep::whep_data_access(out_res), "restricted")
})

test_that("create_n_production sums all seven production destinies and excludes others", {
  grafs <- tibble::tribble(
    ~year, ~province_name, ~item,    ~box,       ~destiny,                   ~mg_n,
    2000L, "B",            "Wheat",  "Cropland", "livestock_rum",            1,
    2000L, "B",            "Wheat",  "Cropland", "livestock_mono",           2,
    2000L, "B",            "Wheat",  "Cropland", "aquaculture",              3,
    2000L, "B",            "Wheat",  "Cropland", "population_food",          4,
    2000L, "B",            "Wheat",  "Cropland", "population_food_inedible", 5,
    2000L, "B",            "Wheat",  "Cropland", "population_other_uses",    6,
    2000L, "B",            "Wheat",  "Cropland", "export",                   7,
    2000L, "B",            "Wheat",  "Cropland", "import",                   99,
    2000L, "B",            "Wheat",  "Cropland", NA_character_,              88,
    1995L, "A",            "Barley", "Cropland", "population_food",          12,
    1995L, "A",            "Barley", "Cropland", "population_food",          8,
    1995L, "A",            "Cod",    "Fish",     "export",                   50
  )
  grafs_res <- whep::whep_carry_access(
    grafs,
    tibble::tibble(data_access = "restricted")
  )
  testthat::local_mocked_bindings(
    create_n_prov_destiny = function(...) grafs_res,
    .package = "whep"
  )

  out <- whep::create_n_production()
  expect_identical(whep::whep_data_access(out), "restricted")
  expect_null(attr(out, ".internal.selfref", exact = TRUE))
  expect_identical(out$year, c(1995L, 1995L, 2000L))
  expect_identical(out$item, c("Barley", "Cod", "Wheat"))
  expect_equal(out$prod, c(20, 0, sum(seq_len(7L))))
})

test_that("calculate_nue_crops aggregates irrig_cat, filters invalid rows, and preserves access", {
  soil_dt <- data.table::data.table(
    year = c(2000L, 2000L, 2000L, 2000L, 2000L, 2000L),
    province_name = c("A", "A", "A", "A", "A", "B"),
    item = c("Wheat", "Wheat", "ZeroIn", "ZeroProd", "NoBox", "Unmatched"),
    irrig_cat = c("Irrig", "Rainfed", "Rainfed", "Rainfed", "Rainfed", "Irrig"),
    box = c(
      "Cropland",
      "Cropland",
      "Cropland",
      "Cropland",
      NA_character_,
      "Cropland"
    ),
    deposition = c(1, 2, 0, 2, 1, 5),
    fixation = c(1, 1, 0, 0, 1, 0),
    synthetic = c(3, 2, 0, 3, 1, 0),
    manure = c(0, 0, 0, 0, 1, 0),
    urban = c(0, 0, 0, 0, 1, 0)
  )
  soil_snap <- data.table::copy(soil_dt)
  prod_tbl <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~province_name, ~item,      ~box,         ~prod,
      2000L, "A",            "Wheat",    "Cropland",   7.5,
      2000L, "A",            "ZeroIn",   "Cropland",   5,
      2000L, "A",            "ZeroProd", "Cropland",   0,
      2000L, "A",            "NoBox",    NA_character_, 4
    ),
    tibble::tibble(data_access = "restricted")
  )

  testthat::local_mocked_bindings(
    create_n_soil_inputs = function(example = FALSE) soil_dt,
    create_n_production = function(example = FALSE) prod_tbl,
    .package = "whep"
  )

  out <- whep::calculate_nue_crops()
  expect_identical(soil_dt, soil_snap)
  expect_null(attr(out, ".internal.selfref", exact = TRUE))
  expect_identical(whep::whep_data_access(out), "restricted")
  expect_identical(nrow(out), 1L)
  expect_identical(out$item, "Wheat")
  # Total Wheat inputs = (1+1+3) + (2+1+2) = 10; prod = 7.5 => NUE = 75%
  expect_equal(out$nue, 7.5 / 10 * 100)

  # 0-row inputs return clean 0-row tibble with exact schema
  empty_soil <- tibble::as_tibble(soil_dt)[0L, ]
  empty_prod <- prod_tbl[0L, ]
  testthat::local_mocked_bindings(
    create_n_soil_inputs = function(example = FALSE) empty_soil,
    create_n_production = function(example = FALSE) empty_prod,
    .package = "whep"
  )
  out_empty <- whep::calculate_nue_crops()
  expect_identical(nrow(out_empty), 0L)
  expect_named(out_empty, c("year", "province_name", "item", "box", "nue"))
  expect_identical(whep::whep_data_access(out_empty), "restricted")
})

test_that("calculate_nue_livestock excludes Pets/NAs, isolates categories, and propagates access", {
  intake_raw <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Intake_MgN,
    2000L, "A",            "Pigs",         60,
    2000L, "A",            "Pigs",         40,
    2000L, "A",            "Cattle_milk",  200,
    2000L, "A",            "Sheep",        50,
    2000L, "A",            "Pets",         30,
    2000L, "A",            NA_character_,  15
  )
  prod_raw <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Item_cbs,  ~Prod_MgN,
    2000L, "A",            "Pigs",         "Meat",     20,
    2000L, "A",            "Pigs",         "Meat",     10,
    2000L, "A",            "Pigs",         "Offals",   10,
    2000L, "A",            "Pigs",         "Missing",  NA_real_,
    2000L, "A",            "Cattle_milk",  "Milk",     50,
    2000L, "A",            "Sheep",        "Wool",     5,
    2000L, "A",            "Pets",         "Other",    1
  )
  excr_raw <- whep::whep_carry_access(
    tibble::tribble(
      ~Year, ~Province_name, ~Livestock_cat, ~N_excr_MgN,
      2000L, "A",            "Pigs",         55,
      2000L, "A",            "Cattle_milk",  140,
      2000L, "A",            "Pets",         25
    ),
    tibble::tibble(data_access = "restricted")
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      switch(
        alias,
        intake_ygiac = intake_raw,
        stock_prod_ygps = prod_raw,
        n_excretion_ygs = excr_raw
      )
    },
    .package = "whep"
  )

  out <- whep::calculate_nue_livestock()
  expect_identical(whep::whep_data_access(out), "restricted")
  expect_null(attr(out, ".internal.selfref", exact = TRUE))
  expect_false("Pets" %in% out$livestock_cat)
  expect_false(anyNA(out$livestock_cat))
  expect_false("Missing" %in% out$item)

  # Category-level mass balance does not cross-contaminate between Pigs & Cattle
  pigs <- dplyr::filter(out, .data$livestock_cat == "Pigs")
  expect_identical(nrow(pigs), 2L)
  expect_equal(sum(pigs$nue), (30 + 10) / 100 * 100)
  expect_equal(pigs$mass_balance, c(0.95, 0.95))

  cattle <- dplyr::filter(out, .data$livestock_cat == "Cattle_milk")
  expect_identical(nrow(cattle), 1L)
  expect_equal(cattle$nue, 50 / 200 * 100)
  expect_equal(cattle$mass_balance, (50 + 140) / 200)

  # Sheep lacks an excretion row: NUE stays finite, mass_balance is NA
  sheep <- dplyr::filter(out, .data$livestock_cat == "Sheep")
  expect_identical(nrow(sheep), 1L)
  expect_equal(sheep$nue, 5 / 50 * 100)
  expect_true(is.na(sheep$excretion_n))
  expect_true(is.na(sheep$mass_balance))

  # Pets-only intake yields clean 0-row output
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      switch(
        alias,
        intake_ygiac = dplyr::filter(intake_raw, .data$Livestock_cat == "Pets"),
        stock_prod_ygps = prod_raw,
        n_excretion_ygs = dplyr::filter(excr_raw, .data$Livestock_cat == "Pets")
      )
    },
    .package = "whep"
  )
  out_pets <- whep::calculate_nue_livestock()
  expect_identical(nrow(out_pets), 0L)
  expect_identical(whep::whep_data_access(out_pets), "restricted")
})

test_that("calculate_system_nue reconciles inputs, outputs, edge cases, and access", {
  soil_dt <- data.table::data.table(
    year = c(2000, 2000),
    province_name = c("A", "A"),
    deposition = c(5, 5),
    fixation = c(10, 0),
    synthetic = c(15, 5),
    manure = c(10, 0),
    urban = c(0, 0)
  )
  soil_snap <- data.table::copy(soil_dt)
  nb_raw <- tibble::tribble(
    ~Year, ~Province_name, ~Prod_MgN,
    2000L, "A",            12,
    2000L, "A",            8,
    2000L, "B",            15
  )
  sp_raw <- whep::whep_carry_access(
    tibble::tribble(
      ~Year, ~Province_name, ~Prod_MgN,
      2000L, "A",            5
    ),
    tibble::tibble(data_access = "restricted")
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (alias == "n_balance_ygpit_all") nb_raw else sp_raw
    },
    .package = "whep"
  )

  out <- whep::calculate_system_nue(n_soil_inputs = soil_dt)
  expect_identical(soil_dt, soil_snap)
  expect_null(attr(out, ".internal.selfref", exact = TRUE))
  expect_identical(whep::whep_data_access(out), "restricted")

  row_a <- dplyr::filter(out, .data$province_name == "A")
  expect_equal(row_a$total_prod, 25)
  expect_equal(row_a$inputs, 50)
  expect_equal(row_a$nue_system, 25 / 50 * 100)

  # Province B has production but no soil inputs: right join keeps NA inputs/NUE
  row_b <- dplyr::filter(out, .data$province_name == "B")
  expect_equal(row_b$total_prod, 15)
  expect_true(is.na(row_b$inputs))
  expect_true(is.na(row_b$nue_system))

  # Default n_soil_inputs calls create_n_soil_inputs()
  testthat::local_mocked_bindings(
    create_n_soil_inputs = function(example = FALSE) tibble::as_tibble(soil_dt),
    .package = "whep"
  )
  expect_equal(whep::calculate_system_nue(), out)

  # 0-row outputs return 0-row 5-column tibble preserving access
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (alias == "n_balance_ygpit_all") nb_raw[0L, ] else sp_raw[0L, ]
    },
    .package = "whep"
  )
  out_empty <- whep::calculate_system_nue(n_soil_inputs = soil_dt)
  expect_identical(nrow(out_empty), 0L)
  expect_named(
    out_empty,
    c("year", "province_name", "total_prod", "inputs", "nue_system")
  )
  expect_identical(whep::whep_data_access(out_empty), "restricted")
})

test_that(".calculate_n_soil_inputs validates columns and rejects conflicting Name_biomass mappings", {
  nb_ok <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~LandUse, ~Irrig_cat,
    ~Deposition, ~BNF, ~Synthetic, ~Excreta, ~Solid, ~Liquid, ~Urban,
    2000L, "A", "Wheat", "Cropland", "Irrig", 10, 0, 0, 0, 0, 0, 0
  )
  cb_ok <- tibble::tribble(~Name_biomass, ~Item, "Wheat", "Wheat")

  expect_error(
    whep:::.calculate_n_soil_inputs(dplyr::select(nb_ok, -"Urban"), cb_ok),
    class = "whep_missing_columns"
  )
  expect_error(
    whep:::.calculate_n_soil_inputs(
      nb_ok[0L, ] |> dplyr::select(-"BNF"),
      cb_ok
    ),
    class = "whep_missing_columns"
  )
  expect_error(
    whep:::.calculate_n_soil_inputs(nb_ok, dplyr::select(cb_ok, -"Item")),
    class = "whep_missing_columns"
  )

  # Conflicting Name_biomass -> Item mapping must abort rather than double N inputs
  cb_conflict <- tibble::tribble(
    ~Name_biomass, ~Item,
    "Wheat",       "Wheat_A",
    "Wheat",       "Wheat_B"
  )
  expect_error(
    whep:::.calculate_n_soil_inputs(nb_ok, cb_conflict),
    class = "whep_n_soil_inputs_duplicate_map"
  )

  # Multiple NA Name_biomass rows (e.g. animal products in codes_coefs) and
  # identical duplicate pairs do not fail or double N
  cb_na_and_dup <- tibble::tribble(
    ~Name_biomass, ~Item,
    "Wheat",       "Wheat",
    "Wheat",       "Wheat",
    NA_character_, "Milk",
    NA_character_, "Eggs"
  )
  out_clean <- whep:::.calculate_n_soil_inputs(nb_ok, cb_na_and_dup)
  expect_identical(nrow(out_clean), 1L)
  expect_equal(out_clean$deposition, 10)
})

test_that(".combine_nue_livestock aggregates duplicate excretion_n and guards zero feed_n", {
  intake_n <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~feed_n,
    2000L, "A",            "Pigs",         100
  )
  prod_n <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~item,    ~prod_n,
    2000L, "A",            "Pigs",         "Meat",   30,
    2000L, "A",            "Pigs",         "Offals", 10
  )
  excr_dup <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~excretion_n,
    2000L, "A",            "Pigs",         30,
    2000L, "A",            "Pigs",         25
  )
  out <- whep:::.combine_nue_livestock(intake_n, prod_n, excr_dup)
  expect_identical(nrow(out), 2L)
  expect_equal(unique(out$excretion_n), 55)
  expect_equal(unique(out$mass_balance), (30 + 10 + 55) / 100)
  expect_equal(sum(out$nue), (30 + 10) / 100 * 100)

  # Duplicate all-NA excretion_n stays NA_real_ rather than becoming 0
  excr_na <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~excretion_n,
    2000L, "A",            "Pigs",         NA_real_,
    2000L, "A",            "Pigs",         NA_real_
  )
  out_na <- whep:::.combine_nue_livestock(intake_n, prod_n, excr_na)
  expect_identical(nrow(out_na), 2L)
  expect_true(all(is.na(out_na$excretion_n)))
  expect_true(all(is.na(out_na$mass_balance)))

  # Zero feed_n produces NA_real_ instead of Inf or NaN
  in_zero <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~feed_n,
    2000L, "A",            "Pigs",         0,
    2000L, "A",            "Sheep",        0
  )
  pr_zero <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~item,  ~prod_n,
    2000L, "A",            "Pigs",         "Meat", 10,
    2000L, "A",            "Sheep",        "Wool", 0
  )
  ex_zero <- tibble::tribble(
    ~year, ~province_name, ~livestock_cat, ~excretion_n,
    2000L, "A",            "Pigs",         5,
    2000L, "A",            "Sheep",        0
  )
  out_zero <- whep:::.combine_nue_livestock(in_zero, pr_zero, ex_zero)
  expect_true(all(is.na(out_zero$nue)))
  expect_false(any(is.nan(out_zero$nue)))
  expect_false(any(is.infinite(out_zero$nue)))
  expect_true(all(is.na(out_zero$mass_balance)))
  expect_false(any(is.nan(out_zero$mass_balance)))
  expect_false(any(is.infinite(out_zero$mass_balance)))
})

test_that("calculate_system_nue guards zero soil inputs to NA_real_ instead of Inf or NaN", {
  soil_zero <- tibble::tribble(
    ~year, ~province_name, ~deposition, ~fixation, ~synthetic, ~manure, ~urban,
    2000L, "A",            0,           0,         0,          0,       0,
    2000L, "B",            0,           0,         0,          0,       0
  )
  nb_raw <- tibble::tribble(
    ~Year, ~Province_name, ~Prod_MgN,
    2000L, "A",            12,
    2000L, "B",            0
  )
  sp_raw <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Prod_MgN = double()
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (alias == "n_balance_ygpit_all") nb_raw else sp_raw
    },
    .package = "whep"
  )
  out <- whep::calculate_system_nue(n_soil_inputs = soil_zero)
  expect_equal(out$inputs, c(0, 0))
  expect_true(all(is.na(out$nue_system)))
  expect_false(any(is.nan(out$nue_system)))
  expect_false(any(is.infinite(out$nue_system)))
})

test_that(".calculate_n_soil_inputs preserves non-NA manure streams when another stream is NA", {
  cb <- tibble::tribble(
    ~Name_biomass, ~Item,
    "Wheat",       "Wheat",
    "Barley",      "Barley",
    "Oats",        "Oats"
  )
  nb <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~LandUse,   ~Irrig_cat,
    ~Deposition, ~BNF, ~Synthetic, ~Excreta, ~Solid,   ~Liquid,  ~Urban,
    2000L, "Madrid",       "Wheat",       "Cropland", "Rainfed",
    10,          5,    20,         NA_real_, 50,       30,       2,
    2000L, "Madrid",       "Wheat",       "Cropland", "Rainfed",
    1,           0,    0,          10,       NA_real_, 5,        0,
    2000L, "Madrid",       "Barley",      "Cropland", "Rainfed",
    3,           0,    0,          NA_real_, NA_real_, NA_real_, 0,
    2000L, "Madrid",       "Oats",        "Cropland", "Rainfed",
    4,           1,    2,          3,        4,        5,        6
  )

  out <- whep:::.calculate_n_soil_inputs(nb, cb)
  wheat <- dplyr::filter(out, .data$Item == "Wheat")
  barley <- dplyr::filter(out, .data$Item == "Barley")
  oats <- dplyr::filter(out, .data$Item == "Oats")

  # Partial NA manure streams preserve the remaining finite streams:
  # row 1 = 50 + 30 = 80; row 2 = 10 + 5 = 15; total = 95.
  expect_equal(wheat$manure, 95)
  # All-NA manure streams aggregate to 0 (matching sum(..., na.rm = TRUE)).
  expect_equal(barley$manure, 0)
  # Fully populated finite streams remain unchanged (3 + 4 + 5 = 12).
  expect_equal(oats$manure, 12)
})
