# A tiny biomass_coefs fixture exercising each protein branch: Wheat carries
# N_kgN_kgFM and is fully edible, Maize carries N_kgN_kgFM with an inedible
# fraction (so the edible scaling bites), Soybeans only
# Product_kgN_kgDM * Product_kgDM_kgFM, and Spices no nitrogen at all (dropped).
# Wheat additionally carries an edible-portion gross energy so the energy
# coalesce (edible -> whole product) is exercised too.
# Edible_N_kgFM is deliberately absent: it is empty in the real coefficients and
# build_food_supply() no longer reads it (#361).
.food_coefs <- function() {
  tibble::tribble(
    ~Name_biomass,
    ~N_kgN_kgFM,
    ~Product_kgN_kgDM,
    ~Product_kgDM_kgFM,
    ~Edible_portion,
    ~GE_product_edible_portion_MJ_kgFM,
    ~GE_product_MJ_kgFM,
    "Wheat", 0.019, 0.020, 0.87, 1.0, 13.0, 14.0,
    "Maize", 0.016, 0.018, 0.88, 0.75, NA_real_, 15.0,
    "Soybeans", NA_real_, 0.050, 0.90, 0.80, NA_real_, 16.0,
    "Spices", NA_real_, NA_real_, NA_real_, NA_real_, NA_real_, 8.0
  )
}

.food_items <- function() {
  tibble::tribble(
    ~item_cbs_code, ~Name_biomass,
    2511L, "Wheat",
    2513L, "Maize",
    2555L, "Soybeans",
    9999L, "Spices"
  )
}

# AUS mixes all three matched crops (sum + every branch); BWA isolates the
# N_kgN_kgFM branch with an inedible fraction; ESP isolates the
# product-nitrogen branch.
.food_cbs <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "AUS-1901-2025", 2511L,          1000,
    2010L, "AUS-1901-2025", 2513L,          500,
    2010L, "AUS-1901-2025", 2555L,          200,
    2010L, "BWA-1966-2025", 2513L,          600,
    2010L, "ESP-1800-2025", 2555L,          400
  )
}

.food_pop <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "AUS-1901-2025", 10000,
    2010L, "BWA-1966-2025", 8000,
    2010L, "ESP-1800-2025", 4000
  )
}

.food_data <- function(cbs = .food_cbs()) {
  list(
    cbs_food = cbs,
    population = .food_pop(),
    biomass_coefs = .food_coefs(),
    items_full = .food_items()
  )
}

# Protein grams per capita per day from summed nitrogen tonnes.
.food_g_day <- function(nitrogen_t, population) {
  nitrogen_t * 6.25 * 1e6 / population / 365
}

testthat::test_that("edible_portion scales nitrogen by the edible fraction", {
  out <- whep::build_food_supply(data = .food_data())
  a10 <- dplyr::filter(out, .data$polity_code == "AUS-1901-2025")
  expected <- .food_g_day(
    1000 * 0.019 * 1.0 + 500 * 0.016 * 0.75 + 200 * (0.050 * 0.90) * 0.80,
    10000
  )
  testthat::expect_equal(a10$protein_g_cap_day, expected)
  # Realistic magnitude (tens of g protein per cap per day).
  testthat::expect_gt(a10$protein_g_cap_day, 20)
  testthat::expect_lt(a10$protein_g_cap_day, 90)
})

testthat::test_that("whole_commodity reproduces the pre-#361 behaviour", {
  out <- whep::build_food_supply(
    data = .food_data(),
    protein_basis = "whole_commodity"
  )
  a10 <- dplyr::filter(out, .data$polity_code == "AUS-1901-2025")
  expected <- .food_g_day(
    1000 * 0.019 + 500 * 0.016 + 200 * (0.050 * 0.90),
    10000
  )
  testthat::expect_equal(a10$protein_g_cap_day, expected)
})

testthat::test_that("edible_portion never exceeds whole_commodity", {
  edible <- whep::build_food_supply(data = .food_data())
  whole <- whep::build_food_supply(
    data = .food_data(),
    protein_basis = "whole_commodity"
  )
  # Every fixture item has Edible_portion <= 1, so scaling can only reduce.
  testthat::expect_true(
    all(edible$protein_g_cap_day <= whole$protein_g_cap_day)
  )
  # BWA (Maize, Edible_portion 0.75) must strictly drop.
  testthat::expect_lt(
    dplyr::filter(
      edible,
      .data$polity_code == "BWA-1966-2025"
    )$protein_g_cap_day,
    dplyr::filter(whole, .data$polity_code == "BWA-1966-2025")$protein_g_cap_day
  )
})

testthat::test_that("product_nitrogen ignores N_kgN_kgFM", {
  out <- whep::build_food_supply(
    data = .food_data(),
    protein_basis = "product_nitrogen"
  )
  # BWA is Maize: the agronomic product nitrogen (0.018 * 0.88), not the
  # 0.016 edible value, scaled by the 0.75 edible fraction.
  a20 <- dplyr::filter(out, .data$polity_code == "BWA-1966-2025")
  testthat::expect_equal(
    a20$protein_g_cap_day,
    .food_g_day(600 * (0.018 * 0.88) * 0.75, 8000)
  )
})

testthat::test_that("nitrogen falls back to product N when N_kgN_kgFM is NA", {
  out <- whep::build_food_supply(data = .food_data())
  # ESP is Soybeans: only Product_kgN_kgDM * Product_kgDM_kgFM exists,
  # scaled by the 0.80 edible fraction.
  a30 <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(
    a30$protein_g_cap_day,
    .food_g_day(400 * (0.050 * 0.90) * 0.80, 4000)
  )
})

testthat::test_that("a missing Edible_portion counts as fully edible", {
  data <- .food_data()
  data$biomass_coefs$Edible_portion <- NA_real_
  scaled <- whep::build_food_supply(data = data)
  whole <- whep::build_food_supply(
    data = .food_data(),
    protein_basis = "whole_commodity"
  )
  testthat::expect_equal(scaled$protein_g_cap_day, whole$protein_g_cap_day)
})

testthat::test_that("energy uses MJ / 0.004184 and the edible->whole coalesce", {
  out <- whep::build_food_supply(data = .food_data())
  a10 <- dplyr::filter(out, .data$polity_code == "AUS-1901-2025")
  # Wheat uses the edible gross energy (13); Maize and Soybeans the whole one.
  # Energy is not edible-scaled.
  expected <- (1000 * 13.0 + 500 * 15.0 + 200 * 16.0) *
    1000 /
    0.004184 /
    10000 /
    365
  testthat::expect_equal(a10$energy_kcal_cap_day, expected)
})

testthat::test_that("an unmatched food item warns and is excluded", {
  cbs <- dplyr::bind_rows(
    .food_cbs(),
    tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      item_cbs_code = 9999L,
      food_t = 300
    )
  )
  testthat::expect_warning(
    out <- whep::build_food_supply(data = .food_data(cbs)),
    "Excluding 1 food item"
  )
  # Spices (9999) has no nitrogen coefficient, so AUS protein is unchanged
  # from the matched-only fixture (the item is excluded, not zero-filled).
  matched <- whep::build_food_supply(data = .food_data())
  testthat::expect_equal(
    dplyr::filter(out, .data$polity_code == "AUS-1901-2025")$protein_g_cap_day,
    dplyr::filter(
      matched,
      .data$polity_code == "AUS-1901-2025"
    )$protein_g_cap_day
  )
})

testthat::test_that("an area with food but no population is named, not silent", {
  # The inner join in .food_per_capita() makes such a polity vanish from the
  # output rather than appear wrong in it, which is why the loss has to be
  # reported here (#543). Bhutan is one of the real polities the
  # gdp-population pin gives no denominator to.
  cbs <- dplyr::bind_rows(
    .food_cbs(),
    tibble::tibble(
      year = 2010L,
      polity_code = "BTN-1800-2025",
      item_cbs_code = 2511L,
      food_t = 800
    )
  )
  testthat::expect_warning(
    out <- whep::build_food_supply(data = .food_data(cbs)),
    "Bhutan \\(BTN-1800-2025, 1 polity-year\\)"
  )
  # Reported AND still dropped: the warning is about visibility, and does not
  # invent a denominator.
  testthat::expect_false("BTN-1800-2025" %in% out$polity_code)
  testthat::expect_setequal(
    out$polity_code,
    c("AUS-1901-2025", "BWA-1966-2025", "ESP-1800-2025")
  )
})

testthat::test_that("the food-supply coverage warning can be switched off", {
  withr::local_options(whep.warn_missing_population = FALSE)
  cbs <- dplyr::bind_rows(
    .food_cbs(),
    tibble::tibble(
      year = 2010L,
      polity_code = "BTN-1800-2025",
      item_cbs_code = 2511L,
      food_t = 800
    )
  )
  testthat::expect_no_warning(whep::build_food_supply(data = .food_data(cbs)))
})

testthat::test_that("faostat_fbs passes the injected supply through", {
  fbs <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day, ~energy_kcal_cap_day, ~population,
    2010L, "AUS-1901-2025", 80.0,               2900.0,               1e6,
    2010L, "CMR-1961-2025", 55.0,               2400.0,               5e5
  )
  out <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_supply = fbs)
  )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_equal(
    dplyr::select(out, dplyr::all_of(names(fbs))),
    fbs
  )
  testthat::expect_true(all(out$method_food_supply == "faostat_fbs"))
  # The protein basis does not apply to a pass-through supply.
  testthat::expect_true(all(is.na(out$method_protein_basis)))
})

testthat::test_that("the chosen protein basis is recorded in the output", {
  bases <- c("edible_portion", "whole_commodity", "product_nitrogen")
  recorded <- purrr::map_chr(bases, function(basis) {
    out <- whep::build_food_supply(
      data = .food_data(),
      protein_basis = basis
    )
    unique(out$method_protein_basis)
  })
  testthat::expect_equal(recorded, bases)
})

testthat::test_that("build_food_supply rejects an unknown method", {
  testthat::expect_error(
    whep::build_food_supply(method = "not_a_method", data = list()),
    "arg_match|must be one of|not_a_method"
  )
})

testthat::test_that("build_food_supply rejects an unknown protein basis", {
  testthat::expect_error(
    whep::build_food_supply(data = .food_data(), protein_basis = "nope"),
    "arg_match|must be one of|nope"
  )
})

testthat::test_that("build_food_supply aborts on a missing input column", {
  bad <- .food_data()
  bad$cbs_food <- dplyr::select(bad$cbs_food, -"food_t")
  testthat::expect_error(
    whep::build_food_supply(data = bad),
    "food_t"
  )
})

testthat::test_that("population_age is never read as the population (#1214)", {
  # R's `$` partially matches list names: with no `population` entry,
  # `data$population` returned `population_age`, which carries the same key
  # columns, so food was divided by age-group head counts, one row per group.
  data <- .food_data()
  data$population_age <- tidyr::crossing(.food_pop(), age = c("0-4", "5-9"))
  data$population <- NULL
  testthat::expect_error(
    whep::build_food_supply(data = data),
    "data\\$population"
  )
})

testthat::test_that("build_food_supply aborts on a missing coefficient", {
  bad <- .food_data()
  bad$biomass_coefs <- dplyr::select(bad$biomass_coefs, -"Edible_portion")
  testthat::expect_error(
    whep::build_food_supply(data = bad),
    "Edible_portion"
  )
})

testthat::test_that("the packaged coefficients give the shipped protein", {
  # Every other arithmetic test here injects its own biomass_coefs fixture, so
  # a change to the PACKAGED coefficients would break none of them -- which is
  # exactly the surface #500 moves. This test runs the shipped lookup over
  # whep::biomass_coefs and whep::items_full and pins the four items that
  # dominate the WHEP-vs-FAOSTAT residual, so a coefficient edit has to be
  # deliberate and has to state its effect.
  lookup <- whep:::.food_nutrition_lookup(
    whep::items_full,
    whep::biomass_coefs,
    "edible_portion"
  )
  # which() rather than a bare logical: items_full carries one row with an NA
  # item_cbs_code, and NA == code subsets in an NA element rather than dropping
  # the row.
  protein_of <- function(code) {
    unique(lookup$protein_frac_kgfm[which(lookup$item_cbs_code == code)])
  }

  # kg protein per kg fresh matter = N_kgN_kgFM * 6.25 * Edible_portion.
  # Wheat was 0.11844577745690253 until whep#796: the agronomic whole-grain
  # nitrogen, 1.27x FAOSTAT FBS world wheat protein on a 2010 build. It is now
  # the workbook's own wheat-flour figure, 93 g of protein per kg.
  testthat::expect_equal(protein_of(2511), 0.093) # Wheat, flour basis
  testthat::expect_equal(protein_of(2807), 0.0743119266055046) # Rice, milled
  # Nuts were 0.2 until whep#797 (almond kernel protein on an in-shell
  # quantity) and 0.08 until whep#1453 (almonds in shell standing in for ten
  # species). They are now FAO's in-shell basket, 64.7 g of protein per kg.
  testthat::expect_equal(protein_of(2551), 0.0647040, tolerance = 1e-6)
  testthat::expect_equal(protein_of(2848), 0.033) # Milk excl. Butter
})

testthat::test_that("nuts take FAO's ten-species in-shell basket (#1453)", {
  # FBS 2551 `Nuts and products` is ten species. Reached through Almonds alone
  # it carried 80 g of protein per kg in shell, near the top of FAO's own
  # in-shell range (1.8 chestnuts to 10.3 pistachios, g per 100 g). The basket
  # weights FAO's factors by 2010 world production and comes to 64.7 g/kg.
  species <- whep:::.nut_basket_species()
  testthat::expect_equal(nrow(species), 10L)
  testthat::expect_setequal(
    species$item_prod_code,
    whep::items_prod_full |>
      dplyr::filter(.data$item_cbs_code == 2551) |>
      dplyr::pull("item_prod_code") |>
      as.integer()
  )
  basket <- whep:::.food_nutrition_lookup(
    whep::items_full,
    whep::biomass_coefs,
    "edible_portion"
  ) |>
    dplyr::filter(.data$item_cbs_code == 2551)
  testthat::expect_equal(nrow(basket), 1L)
  testthat::expect_equal(basket$protein_frac_kgfm, 0.0647040, tolerance = 1e-6)
  # The representative species stays selectable, unchanged.
  almonds <- whep:::.food_nutrition_lookup(
    whep::items_full,
    whep::biomass_coefs,
    "edible_portion",
    "representative_species"
  ) |>
    dplyr::filter(.data$item_cbs_code == 2551)
  testthat::expect_equal(almonds$protein_frac_kgfm, 0.08)
  # Only protein moves: the energy density is the representative row's.
  testthat::expect_equal(basket$energy_mj_kgfm, almonds$energy_mj_kgfm)
})

testthat::test_that("the nut basket applies on the edible-portion basis only", {
  # FAO's factor is edible protein per kg in shell, which is what the
  # edible_portion basis means. The other two bases are defined on the
  # coefficient row's own nitrogen, so the basket must not leak into them.
  lookup_of <- function(basis, basket) {
    whep:::.food_nutrition_lookup(
      whep::items_full,
      whep::biomass_coefs,
      basis,
      basket
    ) |>
      dplyr::filter(.data$item_cbs_code == 2551) |>
      dplyr::pull("protein_frac_kgfm")
  }
  for (basis in c("whole_commodity", "product_nitrogen")) {
    testthat::expect_equal(
      lookup_of(basis, "fao_composition"),
      lookup_of(basis, "representative_species")
    )
  }
})

testthat::test_that("the chosen basket is recorded and validated", {
  cbs_food <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "ARM-1991-2025", 2551,           1e6
  )
  population <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ARM-1991-2025", 1e6
  )
  supply_of <- function(basket) {
    whep::build_food_supply(
      data = list(cbs_food = cbs_food, population = population),
      basket = basket
    )
  }
  basket <- supply_of("fao_composition")
  almonds <- supply_of("representative_species")
  testthat::expect_equal(basket$method_basket, "fao_composition")
  testthat::expect_equal(almonds$method_basket, "representative_species")
  # One million tonnes for one million people: 0.0647 kg/kg x 1e6 g / 365.
  testthat::expect_equal(
    basket$protein_g_cap_day,
    0.0647040 * 1e6 / 365,
    tolerance = 1e-6
  )
  testthat::expect_equal(almonds$protein_g_cap_day, 0.08 * 1e6 / 365)
  testthat::expect_error(
    supply_of("not_a_basket"),
    "must be one of|not_a_basket"
  )
  fbs <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(
      fbs_supply = tibble::tribble(
        ~year, ~polity_code,    ~protein_g_cap_day, ~energy_kcal_cap_day,
        ~population,
        2010L, "ARM-1991-2025", 80,                 2800,
        1e6
      )
    )
  )
  # The basket does not apply to a pass-through supply.
  testthat::expect_true(all(is.na(fbs$method_basket)))
})

testthat::test_that("every food item resolves to one coefficient row", {
  # .food_nutrition_lookup() de-duplicates on Name_biomass because duplicate
  # names would fan out and double-count food_t. Pin that the bridge really is
  # one row per item, so a future items_full edit cannot silently reintroduce
  # the fan-out.
  lookup <- whep:::.food_nutrition_lookup(
    whep::items_full,
    whep::biomass_coefs,
    "edible_portion"
  )
  testthat::expect_equal(
    nrow(lookup),
    dplyr::n_distinct(lookup$item_cbs_code)
  )
})

testthat::test_that("build_food_supply(example = TRUE) has the contract shape", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_food_supply(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  pointblank::expect_col_exists(
    out,
    c(
      "year",
      "polity_code",
      "protein_g_cap_day",
      "energy_kcal_cap_day",
      "population",
      "food_item_count",
      "food_balance_source",
      "method_food_supply",
      "method_protein_basis",
      "method_basket"
    )
  )
  testthat::expect_type(out$food_item_count, "integer")
  testthat::expect_true(all(out$food_balance_source == "unknown"))
})

testthat::test_that("wheat food protein is on the flour basis (#796)", {
  # End to end on the PACKAGED coefficients, so what moves here is the
  # published number. One country, one million tonnes of wheat food, one
  # million people: protein per head follows the wheat coefficient directly.
  cbs_food <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "ESP-1800-2025", 2511,           1e6
  )
  population <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ESP-1800-2025", 1e6
  )
  data <- list(cbs_food = cbs_food, population = population)
  flour <- whep::build_food_supply(data = data)
  grain <- whep::build_food_supply(
    data = data,
    protein_basis = "product_nitrogen"
  )
  # 1e6 t x 0.093 kg protein per kg = 93,000 t, over 1e6 people, 365 days.
  testthat::expect_equal(flour$protein_g_cap_day, 1e6 * 0.093 * 1e6 / 1e6 / 365)
  # The agronomic whole-grain route -- the pre-#796 value -- stays selectable,
  # so this is a change of default, not a removal (the multi-method rule).
  testthat::expect_equal(
    grain$protein_g_cap_day / flour$protein_g_cap_day,
    0.11844577745690253 / 0.093
  )
})

# ---- faostat_fbs read from the FBS pins (#413) ------------------------------

# The pins' own long FAOSTAT layout, real `faostat-fbs-old` values: Spain in
# 2000 and 2010, the four China members in 2000 with the area 351 aggregate
# over them (#939), the `World` aggregate, and one leaf item (2511 Wheat) that
# must not be mistaken for the Grand Total. Population is in thousands.
.fbs413_old <- function() {
  tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2501L,        511L,            2000L, 40283,
    203L,         2901L,        664L,            2000L, 3360,
    203L,         2901L,        674L,            2000L, 112.25,
    203L,         2511L,        674L,            2000L, 30.0,
    203L,         2501L,        511L,            2010L, 46182,
    203L,         2901L,        664L,            2010L, 3183,
    203L,         2901L,        674L,            2010L, 106.96,
    41L,          2501L,        511L,            2000L, 1280429,
    41L,          2901L,        664L,            2000L, 2808,
    41L,          2901L,        674L,            2000L, 83.71,
    96L,          2501L,        511L,            2000L, 6835,
    96L,          2901L,        664L,            2000L, 3049,
    96L,          2901L,        674L,            2000L, 100.67,
    128L,         2501L,        511L,            2000L, 432,
    128L,         2901L,        664L,            2000L, 2474,
    128L,         2901L,        674L,            2000L, 71.30,
    214L,         2501L,        511L,            2000L, 21935,
    214L,         2901L,        664L,            2000L, 3119,
    214L,         2901L,        674L,            2000L, 94.47,
    351L,         2501L,        511L,            2000L, 1309631,
    351L,         2901L,        664L,            2000L, 2814,
    351L,         2901L,        674L,            2000L, 83.97,
    5000L,        2501L,        511L,            2000L, 6018298,
    5000L,        2901L,        664L,            2000L, 2727,
    5000L,        2901L,        674L,            2000L, 75.04
  )
}

# Real `faostat-fbs-new` Spain 2010, which must win over the old vintage, plus
# a logical Note column of the kind #1178 describes, which must not matter.
.fbs413_new <- function() {
  tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,   ~Note,
    203L,         2501L,        511L,            2010L, 46840.47, NA,
    203L,         2901L,        664L,            2010L, 3181.45,  NA,
    203L,         2901L,        674L,            2010L, 109.69,   TRUE
  )
}

.fbs413_build <- function(old = .fbs413_old(), new = .fbs413_new()) {
  suppressMessages(
    whep::build_food_supply(
      method = "faostat_fbs",
      data = list(fbs_old = old, fbs_new = new)
    )
  )
}

testthat::test_that("faostat_fbs reads the Grand Total from the pins", {
  out <- .fbs413_build()
  testthat::expect_false("area_code" %in% names(out))
  spain_2000 <- dplyr::filter(
    out,
    .data$polity_code == "ESP-1800-2025",
    .data$year == 2000L
  )
  testthat::expect_equal(spain_2000$protein_g_cap_day, 112.25)
  testthat::expect_equal(spain_2000$energy_kcal_cap_day, 3360)
  testthat::expect_equal(spain_2000$population, 40283 * 1000)
  testthat::expect_true(all(out$method_food_supply == "faostat_fbs"))
  testthat::expect_true(all(is.na(out$method_protein_basis)))
  testthat::expect_equal(anyDuplicated(out[c("year", "polity_code")]), 0L)
})

testthat::test_that("faostat_fbs prefers the new vintage in an overlap", {
  spain_2010 <- .fbs413_build() |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025", .data$year == 2010L)
  testthat::expect_equal(nrow(spain_2010), 1L)
  testthat::expect_equal(spain_2010$protein_g_cap_day, 109.69)
  testthat::expect_equal(spain_2010$population, 46840.47 * 1000)
})

testthat::test_that("faostat_fbs drops the China and World aggregates", {
  in_2000 <- dplyr::filter(.fbs413_build(), .data$year == 2000L)
  # Spain plus the four China members, and nothing else: the 351 aggregate
  # (#939) and World (5000) are not polities.
  testthat::expect_equal(nrow(in_2000), 5L)
  testthat::expect_setequal(
    in_2000$polity_code,
    c(
      "CHN-1950-2025",
      "ESP-1800-2025",
      "HKG-1898-2025",
      "MAC-1800-2025",
      "TWN-1945-2025"
    )
  )
  members <- (1280429 + 6835 + 432 + 21935) * 1000
  testthat::expect_equal(sum(in_2000$population), members + 40283 * 1000)
  testthat::expect_message(
    whep::build_food_supply(
      method = "faostat_fbs",
      data = list(fbs_old = .fbs413_old(), fbs_new = .fbs413_new())
    ),
    "351"
  )
})

testthat::test_that("faostat_fbs population agrees with read_fbs_population", {
  data <- list(fbs_old = .fbs413_old(), fbs_new = .fbs413_new())
  supply <- .fbs413_build()
  pop <- suppressMessages(whep::read_fbs_population(data = data))
  joined <- dplyr::inner_join(
    dplyr::select(supply, "year", "polity_code", "population"),
    dplyr::select(pop, "year", "polity_code", population_ref = "population"),
    by = c("year", "polity_code")
  )
  testthat::expect_equal(nrow(joined), nrow(supply))
  testthat::expect_equal(nrow(joined), nrow(pop))
  testthat::expect_equal(joined$population, joined$population_ref)
})

testthat::test_that("faostat_fbs keeps unfolded Sudan and South Sudan separate", {
  # With buckets unfolded (#680), 276 Sudan and 277 South Sudan stay separate
  # polities in 2015 instead of folding into 206.
  shared <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    276L,         2501L,        511L,            2015L, 30000,
    276L,         2901L,        664L,            2015L, 2400,
    276L,         2901L,        674L,            2015L, 70,
    277L,         2501L,        511L,            2015L, 10000,
    277L,         2901L,        664L,            2015L, 2000,
    277L,         2901L,        674L,            2015L, 50
  )
  out <- dplyr::filter(.fbs413_build(new = shared), .data$year == 2015L) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_equal(out$polity_code, c("SDN-2011-2025", "SSD-2011-2025"))
  testthat::expect_equal(out$population, c(30000, 10000) * 1000)
  testthat::expect_equal(out$protein_g_cap_day, c(70, 50))
  testthat::expect_equal(out$energy_kcal_cap_day, c(2400, 2000))
})

testthat::test_that("faostat_fbs aborts on a pin with no Grand Total protein", {
  no_protein <- dplyr::filter(.fbs413_new(), `Element Code` != 674L)
  testthat::expect_error(.fbs413_build(new = no_protein), "protein_g_cap_day")
  testthat::expect_error(
    .fbs413_build(new = dplyr::select(.fbs413_new(), -"Value")),
    "Value"
  )
})

testthat::test_that("an injected fbs_supply still wins over the pins", {
  fbs <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day, ~energy_kcal_cap_day, ~population,
    2010L, "ESP-1800-2025", 1,                  2,                    3
  )
  out <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_supply = fbs, fbs_old = .fbs413_old())
  )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_equal(out$protein_g_cap_day, 1)
})

testthat::test_that("build_food_supply preserves exact totals on polity_code-only inputs", {
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "ESP-1800-2025", 2511L,          1000,
    2010L, "DEU-1990-2025", 2511L,          2000
  )
  pop_pol <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ESP-1800-2025", 4.6e7,
    2010L, "DEU-1990-2025", 8.1e7
  )
  cbs_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~food_t,
    2010L, 203L,       2511L,          1000,
    2010L, 79L,        2511L,          2000
  )
  pop_area <- tibble::tribble(
    ~year, ~area_code, ~population,
    2010L, 203L,       4.6e7,
    2010L, 79L,        8.1e7
  )

  out_pol <- whep::build_food_supply(
    data = list(cbs_food = cbs_pol, population = pop_pol)
  )
  out_area <- whep::build_food_supply(
    data = list(cbs_food = cbs_area, population = pop_area)
  )

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_equal(
    dplyr::arrange(out_pol, .data$reporting_polity_code)$protein_g_cap_day,
    dplyr::arrange(out_area, .data$reporting_polity_code)$protein_g_cap_day
  )
  testthat::expect_equal(
    dplyr::arrange(out_pol, .data$reporting_polity_code)$energy_kcal_cap_day,
    dplyr::arrange(out_area, .data$reporting_polity_code)$energy_kcal_cap_day
  )

  # Missing polity denominator still warns cleanly without requiring area_code.
  testthat::expect_warning(
    whep::build_food_supply(
      data = list(cbs_food = cbs_pol, population = pop_pol[1L, ])
    ),
    "no population"
  )

  # faostat_fbs passthrough also accepts polity_code-only tables.
  fbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day, ~energy_kcal_cap_day, ~population,
    2010L, "ESP-1800-2025", 95,                 3100,                 4.6e7
  )
  fbs_out <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_supply = fbs_pol)
  )
  testthat::expect_false("area_code" %in% names(fbs_out))
  testthat::expect_equal(fbs_out$polity_code, "ESP-1800-2025")
  testthat::expect_equal(fbs_out$protein_g_cap_day, 95)

  # Mixed Boundary-1 inputs (polity_code cbs_food + legacy area_code population)
  # converge onto native (polity_code, year) with identical totals.
  out_mixed <- whep::build_food_supply(
    data = list(cbs_food = cbs_pol, population = pop_area)
  )
  testthat::expect_false("area_code" %in% names(out_mixed))
  testthat::expect_equal(
    dplyr::arrange(out_mixed, .data$polity_code)$protein_g_cap_day,
    dplyr::arrange(out_pol, .data$polity_code)$protein_g_cap_day
  )

  # Missing both polity_code and area_code aborts cleanly at Boundary 1.
  testthat::expect_error(
    whep::build_food_supply(
      data = list(
        cbs_food = dplyr::select(cbs_pol, -"polity_code"),
        population = pop_pol
      )
    ),
    class = "whep_missing_polity_key"
  )
})

# ---- Offline food-nitrogen fallback diagnostic (#1096) ----------------------

testthat::test_that(".diagnose_food_n_fallbacks classifies every N_kgN_kgFM branch", {
  coefs <- tibble::tribble(
    ~Name_biomass,     ~N_kgN_kgFM, ~Product_kgN_kgDM, ~Product_kgDM_kgFM, ~Edible_portion,
    "ANIMAL PRODUCTS", 3,           3,                 1,                  4,
    "Wheat",           0.01488,     0.02156,           0.879,              1.0,
    "Barley",          0.016,       0.02,              0.8,                1.0,
    "Honey_zero",      0,           0,                 0.785,              1.0,
    "Whey_na",         NA_real_,    0.025,             0.9,                1.0,
    "Spices_empty",    NA_real_,    NA_real_,          NA_real_,           NA_real_,
    "Unmapped_eq",     0.01,        0.02,              0.5,                0.8
  )
  items <- tibble::tribble(
    ~item_cbs_code, ~Name_biomass,
    2511L,          "Wheat",
    2513L,          "Barley",
    2745L,          "Honey_zero",
    2110L,          "Whey_na",
    9999L,          "Spices_empty",
    NA_integer_,    "Unmapped_eq"
  )

  diag <- whep:::.diagnose_food_n_fallbacks(coefs = coefs, items = items)

  testthat::expect_false("ANIMAL PRODUCTS" %in% diag$Name_biomass)
  testthat::expect_false("Wheat" %in% diag$Name_biomass)
  testthat::expect_setequal(
    diag$Name_biomass,
    c("Barley", "Honey_zero", "Whey_na", "Spices_empty", "Unmapped_eq")
  )

  status_of <- function(nm) {
    diag$n_status[diag$Name_biomass == nm]
  }
  reach_of <- function(nm) {
    diag$cbs_reachable[diag$Name_biomass == nm]
  }

  testthat::expect_equal(status_of("Barley"), "equals_product_n")
  testthat::expect_true(reach_of("Barley"))
  testthat::expect_equal(status_of("Unmapped_eq"), "equals_product_n")
  testthat::expect_false(reach_of("Unmapped_eq"))
  testthat::expect_equal(status_of("Honey_zero"), "zero_food_n")
  testthat::expect_equal(status_of("Whey_na"), "na_fallback_product_n")
  testthat::expect_equal(status_of("Spices_empty"), "missing_all_n")

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      diag,
      c(
        "Name_biomass",
        "cbs_reachable",
        "N_kgN_kgFM",
        "product_n_kgfm",
        "edible_portion",
        "n_status",
        "protein_g_kgfm"
      )
    )
    pointblank::expect_col_vals_in_set(
      diag,
      "n_status",
      c(
        "equals_product_n",
        "missing_all_n",
        "na_fallback_product_n",
        "zero_food_n"
      )
    )
  }
})

testthat::test_that(".diagnose_food_n_fallbacks validates inputs and tolerance", {
  testthat::expect_error(
    whep:::.diagnose_food_n_fallbacks(
      coefs = dplyr::select(.food_coefs(), -"N_kgN_kgFM"),
      items = .food_items()
    ),
    "N_kgN_kgFM"
  )
  testthat::expect_error(
    whep:::.diagnose_food_n_fallbacks(
      coefs = .food_coefs(),
      items = dplyr::select(.food_items(), -"item_cbs_code")
    ),
    "item_cbs_code"
  )
  for (bad_tol in list(-1e-6, NA_real_, Inf, "1e-12", c(1e-12, 1e-6))) {
    testthat::expect_error(
      whep:::.diagnose_food_n_fallbacks(
        coefs = .food_coefs(),
        items = .food_items(),
        tol = bad_tol
      ),
      class = "whep_invalid_tolerance"
    )
  }
})

testthat::test_that("packaged biomass_coefs food-N fallback rows are pinned (#1096)", {
  diag <- whep:::.diagnose_food_n_fallbacks()

  # The six #1096 food rows settled in PRs #1090, #1204, #1594, and #1667 now
  # carry distinct positive food-composition N and must not appear here.
  settled <- c("Wheat", "Maize", "Oats", "Rye", "Olive", "Honey")
  testthat::expect_false(any(settled %in% diag$Name_biomass))

  # No CBS-reachable row lacks both N_kgN_kgFM and agronomic product N.
  missing_cbs <- diag |>
    dplyr::filter(.data$cbs_reachable, .data$n_status == "missing_all_n")
  testthat::expect_equal(nrow(missing_cbs), 0L)

  # The remaining CBS-reachable agronomic-formula food rows and Rice stay
  # visible as equals_product_n, alongside unreachable Vegetables, other.
  eq_cbs <- diag |>
    dplyr::filter(.data$cbs_reachable, .data$n_status == "equals_product_n") |>
    dplyr::pull(.data$Name_biomass)
  testthat::expect_true(all(
    c("Barley", "Millet", "Canary grass", "Rape", "Rice") %in% eq_cbs
  ))

  veg <- dplyr::filter(diag, .data$Name_biomass == "Vegetables, other")
  testthat::expect_equal(nrow(veg), 1L)
  testthat::expect_equal(veg$n_status, "equals_product_n")
  testthat::expect_false(veg$cbs_reachable)

  # All 30 CBS-reachable NA-fallback rows are non-food items (cakes, brans,
  # whey, crop residues, grass, wood, wool, fodder).
  na_cbs <- diag |>
    dplyr::filter(
      .data$cbs_reachable,
      .data$n_status == "na_fallback_product_n"
    )
  testthat::expect_equal(nrow(na_cbs), 30L)

  # Honey is no longer zero; the remaining zero-N CBS food rows are the
  # refined sugars, oils, fats, and alcoholic beverages.
  zero_cbs <- diag |>
    dplyr::filter(.data$cbs_reachable, .data$n_status == "zero_food_n") |>
    dplyr::pull(.data$Name_biomass)
  testthat::expect_false("Honey" %in% zero_cbs)
  testthat::expect_true(all(
    c(
      "White sugar",
      "Brown sugar",
      "Beverages, alcoholic",
      "Fats, animals, raw"
    ) %in%
      zero_cbs
  ))
})

# ---- FBS-anchor provenance and non_fbs switch (#1563) -----------------------

testthat::test_that("food_item_count and food_balance_source stamp default keep output", {
  cbs <- dplyr::bind_rows(
    .food_cbs(),
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~food_t,
      2010L, "AUS-1901-2025", 2511L,          100,
      2010L, "BWA-1966-2025", 2511L,          0,
      2010L, "BWA-1966-2025", 2555L,          NA_real_,
      2010L, "ESP-1800-2025", 9999L,          50
    )
  )
  base <- suppressWarnings(whep::build_food_supply(data = .food_data(cbs)))
  testthat::expect_type(base$food_item_count, "integer")
  testthat::expect_true(all(base$food_balance_source == "unknown"))
  counts <- stats::setNames(base$food_item_count, base$polity_code)
  testthat::expect_identical(
    counts[c("AUS-1901-2025", "BWA-1966-2025", "ESP-1800-2025")],
    c("AUS-1901-2025" = 3L, "BWA-1966-2025" = 1L, "ESP-1800-2025" = 1L)
  )

  # Supplying fbs_coverage under default non_fbs = "keep" stamps provenance
  # while keeping every numeric output bit-for-bit identical.
  cov <- tibble::tribble(
    ~year, ~polity_code,
    2010L, "AUS-1901-2025",
    2010L, "ESP-1800-2025"
  )
  with_cov <- suppressWarnings(whep::build_food_supply(
    data = c(.food_data(cbs), list(fbs_coverage = cov))
  ))
  testthat::expect_identical(with_cov$polity_code, base$polity_code)
  testthat::expect_identical(with_cov$protein_g_cap_day, base$protein_g_cap_day)
  testthat::expect_identical(
    with_cov$energy_kcal_cap_day,
    base$energy_kcal_cap_day
  )
  testthat::expect_identical(with_cov$population, base$population)
  testthat::expect_identical(with_cov$food_item_count, base$food_item_count)
  src <- stats::setNames(with_cov$food_balance_source, with_cov$polity_code)
  testthat::expect_identical(
    src[c("AUS-1901-2025", "BWA-1966-2025", "ESP-1800-2025")],
    c(
      "AUS-1901-2025" = "fbs_anchored",
      "BWA-1966-2025" = "whep_assembled",
      "ESP-1800-2025" = "fbs_anchored"
    )
  )
})

testthat::test_that("non_fbs = 'exclude' drops whep_assembled and conserves FBS totals", {
  cov <- tibble::tribble(
    ~year, ~polity_code,    ~has_fbs,
    2010L, "AUS-1901-2025", TRUE,
    2010L, "BWA-1966-2025", FALSE,
    2010L, "ESP-1800-2025", TRUE
  )
  data <- c(.food_data(), list(fbs_coverage = cov))
  kept <- whep::build_food_supply(data = data, non_fbs = "keep")
  excl <- whep::build_food_supply(data = data, non_fbs = "exclude")

  testthat::expect_setequal(
    excl$polity_code,
    c("AUS-1901-2025", "ESP-1800-2025")
  )
  testthat::expect_true(all(excl$food_balance_source == "fbs_anchored"))
  kept_fbs <- dplyr::filter(kept, .data$food_balance_source == "fbs_anchored")
  testthat::expect_identical(excl, kept_fbs)
  testthat::expect_equal(
    sum(excl$protein_g_cap_day * excl$population),
    sum(kept_fbs$protein_g_cap_day * kept_fbs$population)
  )
})

testthat::test_that("non_fbs = 'exclude' does not warn on missing population of dropped polities", {
  cbs <- dplyr::bind_rows(
    .food_cbs(),
    tibble::tibble(
      year = 2010L,
      polity_code = "BTN-1800-2025",
      item_cbs_code = 2511L,
      food_t = 800
    )
  )
  cov <- tibble::tribble(
    ~year, ~polity_code,
    2010L, "AUS-1901-2025",
    2010L, "ESP-1800-2025"
  )
  data <- c(.food_data(cbs), list(fbs_coverage = cov))
  testthat::expect_no_warning(
    excl <- whep::build_food_supply(data = data, non_fbs = "exclude")
  )
  testthat::expect_setequal(
    excl$polity_code,
    c("AUS-1901-2025", "ESP-1800-2025")
  )
})

testthat::test_that("fbs_coverage joins year-aware on (year, polity_code) and accepts legacy area_code", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2000L, "ESP-1800-2025", 2511L,          1000,
    2010L, "ESP-1800-2025", 2511L,          1000
  )
  pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "ESP-1800-2025", 4e7,
    2010L, "ESP-1800-2025", 4.6e7
  )
  # Spain (area 203) covered in 2010 only, supplied via legacy area_code.
  cov_legacy <- tibble::tribble(
    ~year, ~area_code,
    2010L, 203L
  )
  out <- whep::build_food_supply(
    data = list(
      cbs_food = cbs,
      population = pop,
      biomass_coefs = .food_coefs(),
      items_full = .food_items(),
      fbs_coverage = cov_legacy
    )
  ) |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(out$year, c(2000L, 2010L))
  testthat::expect_equal(
    out$food_balance_source,
    c("whep_assembled", "fbs_anchored")
  )
  testthat::expect_type(out$year, "integer")
})

testthat::test_that("non_fbs = 'exclude' aborts loudly when fbs_coverage is absent and rejects invalid args", {
  testthat::expect_error(
    whep::build_food_supply(data = .food_data(), non_fbs = "exclude"),
    class = "whep_food_missing_fbs_coverage"
  )
  testthat::expect_error(
    whep::build_food_supply(data = .food_data(), non_fbs = "drop_all"),
    "must be one of|drop_all"
  )
  testthat::expect_error(
    whep::build_food_supply(
      data = c(.food_data(), list(fbs_coverage = "not_a_df"))
    ),
    class = "whep_food_invalid_fbs_coverage"
  )
  testthat::expect_error(
    whep::build_food_supply(
      data = c(
        .food_data(),
        list(
          fbs_coverage = tibble::tibble(
            year = "2010",
            polity_code = "AUS-1901-2025"
          )
        )
      )
    ),
    class = "whep_food_invalid_fbs_coverage"
  )
  testthat::expect_error(
    whep::build_food_supply(
      data = c(
        .food_data(),
        list(
          fbs_coverage = tibble::tibble(
            year = 2010L,
            polity_code = "AUS-1901-2025",
            has_fbs = "yes"
          )
        )
      )
    ),
    class = "whep_food_invalid_fbs_coverage"
  )
  testthat::expect_error(
    whep::build_food_supply(
      data = c(
        .food_data(),
        list(fbs_coverage = tibble::tibble(year = 2010L))
      )
    ),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that("faostat_fbs stamps fbs_anchored with NA food_item_count and works with .food_fbs_coverage", {
  out <- .fbs413_build()
  testthat::expect_true(all(out$food_balance_source == "fbs_anchored"))
  testthat::expect_type(out$food_item_count, "integer")
  testthat::expect_true(all(is.na(out$food_item_count)))

  excl <- suppressMessages(whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_old = .fbs413_old(), fbs_new = .fbs413_new()),
    non_fbs = "exclude"
  ))
  testthat::expect_identical(excl, out)

  cov_2010 <- suppressMessages(whep:::.food_fbs_coverage(
    years = 2010L,
    data = list(fbs_old = .fbs413_old(), fbs_new = .fbs413_new())
  ))
  testthat::expect_equal(names(cov_2010), c("year", "polity_code"))
  testthat::expect_equal(cov_2010$year, 2010L)
  testthat::expect_equal(cov_2010$polity_code, "ESP-1800-2025")

  # Pre-1961 year returns 0 coverage rows cleanly rather than aborting.
  cov_1950 <- suppressMessages(whep:::.food_fbs_coverage(
    years = 1950L,
    data = list(fbs_old = .fbs413_old(), fbs_new = .fbs413_new())
  ))
  testthat::expect_equal(nrow(cov_1950), 0L)
  testthat::expect_equal(names(cov_1950), c("year", "polity_code"))
})

testthat::test_that("build_food_supply preserves full schema on zero-row inputs and empty coverage", {
  empty_cbs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    food_t = numeric()
  )
  empty_cov <- tibble::tibble(
    year = integer(),
    polity_code = character()
  )
  out_empty <- whep::build_food_supply(data = .food_data(empty_cbs))
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "protein_g_cap_day",
      "energy_kcal_cap_day",
      "population",
      "food_item_count",
      "food_balance_source",
      "method_food_supply",
      "method_protein_basis",
      "method_basket"
    ) %in%
      names(out_empty)
  ))
  testthat::expect_type(out_empty$food_item_count, "integer")
  testthat::expect_type(out_empty$food_balance_source, "character")

  # Missing fbs_coverage still aborts on non_fbs = "exclude" even at zero rows.
  testthat::expect_error(
    whep::build_food_supply(
      data = .food_data(empty_cbs),
      non_fbs = "exclude"
    ),
    class = "whep_food_missing_fbs_coverage"
  )

  # Empty fbs_coverage (e.g. pre-1961): keep -> all whep_assembled, exclude -> 0 rows.
  kept_pre <- whep::build_food_supply(
    data = c(.food_data(), list(fbs_coverage = empty_cov)),
    non_fbs = "keep"
  )
  testthat::expect_true(all(kept_pre$food_balance_source == "whep_assembled"))
  excl_pre <- whep::build_food_supply(
    data = c(.food_data(), list(fbs_coverage = empty_cov)),
    non_fbs = "exclude"
  )
  testthat::expect_equal(nrow(excl_pre), 0L)
  testthat::expect_identical(names(excl_pre), names(out_empty))
  testthat::expect_type(excl_pre$food_item_count, "integer")
  testthat::expect_type(excl_pre$food_balance_source, "character")
})
