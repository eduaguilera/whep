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
  bases <- c(
    "edible_portion",
    "whole_commodity",
    "product_nitrogen",
    "fbs_polity"
  )
  fbs_dens <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_g_kg_fm,
    2010L, "AUS-1901-2025", 2511L,          93.0
  )
  recorded <- purrr::map_chr(bases, function(basis) {
    dat <- if (basis == "fbs_polity") {
      c(.food_data(), list(fbs_protein_density = fbs_dens))
    } else {
      .food_data()
    }
    out <- whep::build_food_supply(
      data = dat,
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
      "fbs_protein_density_share",
      "method_food_supply",
      "method_protein_basis",
      "method_basket"
    )
  )
  testthat::expect_type(out$food_item_count, "integer")
  testthat::expect_true(all(out$food_balance_source == "unknown"))
  testthat::expect_type(out$fbs_protein_density_share, "double")
  testthat::expect_true(all(is.na(out$fbs_protein_density_share)))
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
  testthat::expect_type(excl_pre$fbs_protein_density_share, "double")
})

# ---- Per-polity FBS protein density (#1593) ---------------------------------

.fbs1593_old <- function() {
  tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    # Guatemala 2010 maize (old vintage: 89.3 g/kg; overridden by new vintage)
    89L,          2514L,        645L,            2010L, 100.0,
    89L,          2514L,        674L,            2010L, 89.3 * 100.0 / 365,
    # Guatemala 2005 maize (old vintage only)
    89L,          2514L,        645L,            2005L, 100.0,
    89L,          2514L,        674L,            2005L, 88.0 * 100.0 / 365,
    # Spain 2005 milled rice (2805 -> 2807 on milled basis, unchanged density)
    203L,         2805L,        645L,            2005L, 10.0,
    203L,         2805L,        674L,            2005L, 70.0 * 10.0 / 365,
    # Aggregates that must be dropped: 351 China (#939), 5000 World, item 2901
    351L,         2514L,        645L,            2010L, 10.0,
    351L,         2514L,        674L,            2010L, 62.9 * 10.0 / 365,
    5000L,        2514L,        645L,            2010L, 18.0,
    5000L,        2514L,        674L,            2010L, 71.9 * 18.0 / 365,
    89L,          2901L,        645L,            2010L, 400.0,
    89L,          2901L,        674L,            2010L, 70.0,
    89L,          2501L,        511L,            2010L, 14630.0
  )
}

.fbs1593_new <- function() {
  tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    # Guatemala 2010 maize (new vintage: 71.5 g/kg; wins over old vintage)
    89L,          2514L,        645L,            2010L, 100.0,
    89L,          2514L,        674L,            2010L, 71.5 * 100.0 / 365,
    # USA 2010 maize (new vintage: 46.4 g/kg)
    231L,         2514L,        645L,            2010L, 12.0,
    231L,         2514L,        674L,            2010L, 46.4 * 12.0 / 365,
    # Spain 2010 paddy rice (2807: 46.9 g/kg paddy -> 46.9 / 0.67 milled)
    203L,         2807L,        645L,            2010L, 15.0,
    203L,         2807L,        674L,            2010L, 46.9 * 15.0 / 365,
    # India 2010 oats: 674 rounded to 0, positive protein in 671/5142 (75.74 g/kg)
    100L,         2516L,        645L,            2010L, 0.02,
    100L,         2516L,        674L,            2010L, 0.0,
    100L,         2516L,        5142L,           2010L, 19.0,
    100L,         2516L,        671L,            2010L, 1439.0,
    # Genuine zero-protein item (sugar 2542)
    203L,         2542L,        645L,            2010L, 25.0,
    203L,         2542L,        674L,            2010L, 0.0,
    # Implausible > 1000 g/kg artifact (Saudi Arabia soybeans 1582 g/kg -> dropped)
    194L,         2555L,        645L,            2010L, 0.03,
    194L,         2555L,        674L,            2010L, 0.13,
    # Division by zero (food == 0 -> dropped)
    203L,         2511L,        645L,            2010L, 0.0,
    203L,         2511L,        674L,            2010L, 10.0,
    # Unfolded Sudan + South Sudan in 2015
    276L,         2514L,        645L,            2015L, 20.0,
    276L,         2514L,        674L,            2015L, 65.0 * 20.0 / 365,
    277L,         2514L,        645L,            2015L, 30.0,
    277L,         2514L,        674L,            2015L, 75.0 * 30.0 / 365
  )
}

testthat::test_that("build_fbs_protein_density resolves polities, rice basis, and bounds (#1593)", {
  dens <- suppressMessages(whep::build_fbs_protein_density(
    data = list(fbs_old = .fbs1593_old(), fbs_new = .fbs1593_new())
  ))

  testthat::expect_s3_class(dens, "tbl_df")
  testthat::expect_false("area_code" %in% names(dens))
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "protein_g_kg_fm",
      "fbs_density_source",
      "reporting_polity_code"
    ) %in%
      names(dens)
  ))
  testthat::expect_equal(
    anyDuplicated(dens[c("year", "polity_code", "item_cbs_code")]),
    0L
  )
  # Physical bounds: finite and within [0, 1000] g protein / kg food.
  testthat::expect_true(all(
    is.finite(dens$protein_g_kg_fm) &
      dens$protein_g_kg_fm >= 0 &
      dens$protein_g_kg_fm <= 1000
  ))

  # New vintage wins over old on overlapping (2010, GTM, 2514); 2005 stays old.
  gtm_2010 <- dplyr::filter(
    dens,
    .data$year == 2010L,
    .data$polity_code == "GTM-1821-2025",
    .data$item_cbs_code == 2514L
  )
  testthat::expect_equal(nrow(gtm_2010), 1L)
  testthat::expect_equal(gtm_2010$protein_g_kg_fm, 71.5)
  testthat::expect_equal(gtm_2010$fbs_density_source, "FAOSTAT FBS new")

  gtm_2005 <- dplyr::filter(
    dens,
    .data$year == 2005L,
    .data$polity_code == "GTM-1821-2025",
    .data$item_cbs_code == 2514L
  )
  testthat::expect_equal(gtm_2005$protein_g_kg_fm, 88.0)
  testthat::expect_equal(gtm_2005$fbs_density_source, "FAOSTAT FBS old")

  # USA 2010 maize matches 46.4 g/kg.
  usa_2010 <- dplyr::filter(
    dens,
    .data$year == 2010L,
    .data$polity_code == "USA-1959-2025",
    .data$item_cbs_code == 2514L
  )
  testthat::expect_equal(usa_2010$protein_g_kg_fm, 46.4)

  # Default milled rice basis: old 2805 -> 2807 unchanged, new 2807 / 0.67.
  esp_rice_2005 <- dplyr::filter(
    dens,
    .data$year == 2005L,
    .data$polity_code == "ESP-1800-2025",
    .data$item_cbs_code == 2807L
  )
  testthat::expect_equal(esp_rice_2005$protein_g_kg_fm, 70.0)

  esp_rice_2010 <- dplyr::filter(
    dens,
    .data$year == 2010L,
    .data$polity_code == "ESP-1800-2025",
    .data$item_cbs_code == 2807L
  )
  testthat::expect_equal(esp_rice_2010$protein_g_kg_fm, 46.9 / 0.67)

  # Raw rice basis leaves item codes and paddy density untouched.
  dens_raw <- suppressMessages(whep::build_fbs_protein_density(
    data = list(fbs_old = .fbs1593_old(), fbs_new = .fbs1593_new()),
    rice_basis = "raw"
  ))
  testthat::expect_equal(
    dplyr::filter(
      dens_raw,
      .data$year == 2010L,
      .data$polity_code == "ESP-1800-2025",
      .data$item_cbs_code == 2807L
    )$protein_g_kg_fm,
    46.9
  )
  testthat::expect_true(2805L %in% dens_raw$item_cbs_code)

  # Tonnage recovery when 674 rounded to 0 (India oats).
  ind_oats <- dplyr::filter(
    dens,
    .data$year == 2010L,
    .data$polity_code == "IND-1949-2025",
    .data$item_cbs_code == 2516L
  )
  testthat::expect_equal(ind_oats$protein_g_kg_fm, 1439.0 / 19.0)

  # Genuine zero-protein item kept at 0; >1000 g/kg and food==0 dropped.
  esp_sugar <- dplyr::filter(
    dens,
    .data$year == 2010L,
    .data$polity_code == "ESP-1800-2025",
    .data$item_cbs_code == 2542L
  )
  testthat::expect_equal(esp_sugar$protein_g_kg_fm, 0)
  testthat::expect_false("SAU-2000-2025" %in% dens$polity_code)
  testthat::expect_equal(
    nrow(dplyr::filter(
      dens,
      .data$polity_code == "ESP-1800-2025",
      .data$item_cbs_code == 2511L
    )),
    0L
  )

  # Aggregates dropped: 2901 Grand Total, 2501 Population, World, 351 China.
  testthat::expect_false(any(dens$item_cbs_code %in% c(2501L, 2901L)))
  testthat::expect_setequal(
    dplyr::filter(dens, .data$year == 2015L)$polity_code,
    c("SDN-2011-2025", "SSD-2011-2025")
  )
})

testthat::test_that("build_fbs_protein_density filters years, validates layouts, and ships example", {
  # Year outside fbs_old span returns clean rows from fbs_new without erroring.
  d2015 <- suppressMessages(whep::build_fbs_protein_density(
    years = 2015L,
    data = list(fbs_old = .fbs1593_old(), fbs_new = .fbs1593_new())
  ))
  testthat::expect_true(all(d2015$year == 2015L))
  testthat::expect_equal(nrow(d2015), 2L)

  # Non-empty pin carrying no food/protein elements aborts loudly (#1034).
  broken <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2511L,        5511L,           2010L, 6000
  )
  testthat::expect_error(
    whep::build_fbs_protein_density(
      data = list(fbs_old = broken, fbs_new = .fbs1593_new())
    ),
    class = "whep_absent_input"
  )

  # Example path carries the contract columns and resolves every polity.
  ex <- whep::build_fbs_protein_density(example = TRUE)
  testthat::expect_s3_class(ex, "tbl_df")
  testthat::expect_gt(nrow(ex), 0L)
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "protein_g_kg_fm",
      "fbs_density_source",
      "reporting_polity_code"
    ) %in%
      names(ex)
  ))
  testthat::expect_false(anyNA(ex$reporting_polity_code))
})

testthat::test_that("protein_basis = 'fbs_polity' applies polity densities, world fallback, and provenance (#1593)", {
  # Three polities:
  # - GTM: maize (2514, FBS matched 71.5 g/kg) + wheat (2511, unmatched -> world fallback)
  # - USA: maize (2514, FBS matched 46.4 g/kg) only -> 100% FBS share
  # - ESP: wheat (2511, unmatched -> world fallback) only -> 0% FBS share
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "GTM-1821-2025", 2514L,          1000,
    2010L, "GTM-1821-2025", 2511L,          500,
    2010L, "USA-1959-2025", 2514L,          1000,
    2010L, "ESP-1800-2025", 2511L,          500
  )
  pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "GTM-1821-2025", 10000,
    2010L, "USA-1959-2025", 10000,
    2010L, "ESP-1800-2025", 10000
  )
  fbs_dens <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_g_kg_fm,
    2010L, "GTM-1821-2025", 2514L,          71.5,
    2010L, "USA-1959-2025", 2514L,          46.4
  )
  data <- list(
    cbs_food = cbs,
    population = pop,
    fbs_protein_density = fbs_dens
  )

  base <- whep::build_food_supply(
    data = list(cbs_food = cbs, population = pop)
  )
  pol <- whep::build_food_supply(
    data = data,
    protein_basis = "fbs_polity"
  )

  # Default basis is unchanged and stamps NA share.
  testthat::expect_true(all(base$method_protein_basis == "edible_portion"))
  testthat::expect_true(all(is.na(base$fbs_protein_density_share)))
  testthat::expect_true(all(pol$method_protein_basis == "fbs_polity"))

  # Energy is unaffected by protein_basis.
  testthat::expect_identical(
    dplyr::arrange(pol, .data$polity_code)$energy_kcal_cap_day,
    dplyr::arrange(base, .data$polity_code)$energy_kcal_cap_day
  )

  # USA (100% FBS maize 46.4 g/kg): exact protein and share = 1.
  usa <- dplyr::filter(pol, .data$polity_code == "USA-1959-2025")
  testthat::expect_equal(
    usa$protein_g_cap_day,
    1000 * 0.0464 * 1e6 / 10000 / 365
  )
  testthat::expect_equal(usa$fbs_protein_density_share, 1.0)

  # GTM (maize 71.5 g/kg FBS + wheat 93 g/kg world fallback): exact sum & share.
  gtm <- dplyr::filter(pol, .data$polity_code == "GTM-1821-2025")
  gtm_fbs_t <- 1000 * 0.0715
  gtm_fb_t <- 500 * 0.093
  testthat::expect_equal(
    gtm$protein_g_cap_day,
    (gtm_fbs_t + gtm_fb_t) * 1e6 / 10000 / 365
  )
  testthat::expect_equal(
    gtm$fbs_protein_density_share,
    gtm_fbs_t / (gtm_fbs_t + gtm_fb_t)
  )

  # On identical maize tonnage, GTM / USA maize protein == 71.5 / 46.4.
  gtm_maize_only <- whep::build_food_supply(
    data = list(
      cbs_food = dplyr::filter(cbs, .data$item_cbs_code == 2514L),
      population = pop,
      fbs_protein_density = fbs_dens
    ),
    protein_basis = "fbs_polity"
  )
  testthat::expect_equal(
    dplyr::filter(
      gtm_maize_only,
      .data$polity_code == "GTM-1821-2025"
    )$protein_g_cap_day /
      dplyr::filter(
        gtm_maize_only,
        .data$polity_code == "USA-1959-2025"
      )$protein_g_cap_day,
    71.5 / 46.4
  )

  # ESP (0% matched -> world fallback): matches default bit-for-bit, share = 0.
  esp_pol <- dplyr::filter(pol, .data$polity_code == "ESP-1800-2025")
  esp_base <- dplyr::filter(base, .data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_pol$protein_g_cap_day, esp_base$protein_g_cap_day)
  testthat::expect_equal(esp_pol$fbs_protein_density_share, 0.0)

  # Invariants: positivity and share within [0, 1].
  testthat::expect_true(all(pol$protein_g_cap_day >= 0))
  testthat::expect_true(all(
    pol$fbs_protein_density_share >= 0 & pol$fbs_protein_density_share <= 1
  ))

  # Zero-protein polity produces NA share rather than NaN.
  zero_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "ESP-1800-2025", 2542L,          500
  )
  zero_dens <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_g_kg_fm,
    2010L, "ESP-1800-2025", 2542L,          0
  )
  zero_out <- whep::build_food_supply(
    data = list(
      cbs_food = zero_cbs,
      population = pop,
      fbs_protein_density = zero_dens
    ),
    protein_basis = "fbs_polity"
  )
  testthat::expect_equal(zero_out$protein_g_cap_day, 0)
  testthat::expect_true(is.na(zero_out$fbs_protein_density_share))
})

testthat::test_that("fbs_polity works from injected raw FBS pins and resolves legacy area_code", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "GTM-1821-2025", 2514L,          1000,
    2010L, "USA-1959-2025", 2514L,          1000
  )
  pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "GTM-1821-2025", 10000,
    2010L, "USA-1959-2025", 10000
  )
  out_pins <- suppressMessages(whep::build_food_supply(
    data = list(
      cbs_food = cbs,
      population = pop,
      fbs_old = .fbs1593_old(),
      fbs_new = .fbs1593_new()
    ),
    protein_basis = "fbs_polity"
  ))
  testthat::expect_equal(
    dplyr::filter(
      out_pins,
      .data$polity_code == "GTM-1821-2025"
    )$protein_g_cap_day,
    1000 * 0.0715 * 1e6 / 10000 / 365
  )
  testthat::expect_equal(
    dplyr::filter(
      out_pins,
      .data$polity_code == "USA-1959-2025"
    )$protein_g_cap_day,
    1000 * 0.0464 * 1e6 / 10000 / 365
  )

  # Legacy area_code in data$fbs_protein_density resolves year-aware at
  # Boundary 1 and never calls whep_read_file() when densities are supplied.
  dens_legacy <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~protein_g_kg_fm,
    2010L, 89L,        2514L,          71.5,
    2010L, 231L,       2514L,          46.4
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      testthat::fail(
        "whep_read_file() must not run when fbs_protein_density is supplied"
      )
    },
    .package = "whep"
  )
  out_legacy <- whep::build_food_supply(
    data = list(
      cbs_food = cbs,
      population = pop,
      fbs_protein_density = dens_legacy
    ),
    protein_basis = "fbs_polity"
  )
  testthat::expect_equal(
    out_legacy$protein_g_cap_day,
    out_pins$protein_g_cap_day
  )
})

testthat::test_that("fbs_polity aborts with whep_absent_input on unmatched density and guards schema (#1034, #1593)", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "GTM-1821-2025", 2514L,          1000
  )
  pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "GTM-1821-2025", 10000
  )
  wrong_year <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_g_kg_fm,
    2005L, "GTM-1821-2025", 2514L,          71.5
  )
  # Even though world fallback would produce a positive, consistent protein
  # figure, supplying a density table that matches zero rows must abort (#1034).
  fallback <- whep::build_food_supply(
    data = list(cbs_food = cbs, population = pop)
  )
  expect_supplied_guard(
    identity = all(
      is.finite(fallback$protein_g_cap_day) & fallback$protein_g_cap_day > 0
    ),
    guard = whep::build_food_supply(
      data = list(
        cbs_food = cbs,
        population = pop,
        fbs_protein_density = wrong_year
      ),
      protein_basis = "fbs_polity"
    ),
    class = "whep_absent_input"
  )

  # Out-of-range densities (> 1000 g/kg) warn and are dropped; when none
  # survive, the absent-input guard fires.
  bad_range <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_g_kg_fm,
    2010L, "GTM-1821-2025", 2514L,          1582.0
  )
  testthat::expect_warning(
    testthat::expect_error(
      whep::build_food_supply(
        data = list(
          cbs_food = cbs,
          population = pop,
          fbs_protein_density = bad_range
        ),
        protein_basis = "fbs_polity"
      ),
      class = "whep_absent_input"
    ),
    "outside \\[0, 1000\\]"
  )

  # Empty fbs_protein_density with non-empty cbs_food also aborts loudly.
  empty_dens <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    protein_g_kg_fm = numeric()
  )
  testthat::expect_error(
    whep::build_food_supply(
      data = list(
        cbs_food = cbs,
        population = pop,
        fbs_protein_density = empty_dens
      ),
      protein_basis = "fbs_polity"
    ),
    class = "whep_absent_input"
  )

  # Invalid density schema or duplicate keys abort cleanly at Boundary 1.
  testthat::expect_error(
    whep::build_food_supply(
      data = list(
        cbs_food = cbs,
        population = pop,
        fbs_protein_density = "not_a_df"
      ),
      protein_basis = "fbs_polity"
    ),
    class = "whep_food_invalid_fbs_density"
  )
  dup_dens <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_g_kg_fm,
    2010L, "GTM-1821-2025", 2514L,          71.5,
    2010L, "GTM-1821-2025", 2514L,          72.0
  )
  testthat::expect_error(
    whep::build_food_supply(
      data = list(
        cbs_food = cbs,
        population = pop,
        fbs_protein_density = dup_dens
      ),
      protein_basis = "fbs_polity"
    ),
    class = "whep_food_invalid_fbs_density"
  )

  # Zero-row cbs_food preserves full schema under fbs_polity.
  empty_cbs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    food_t = numeric()
  )
  out_empty_pol <- whep::build_food_supply(
    data = list(
      cbs_food = empty_cbs,
      population = pop,
      fbs_protein_density = empty_dens
    ),
    protein_basis = "fbs_polity"
  )
  testthat::expect_equal(nrow(out_empty_pol), 0L)
  testthat::expect_type(out_empty_pol$fbs_protein_density_share, "double")
  testthat::expect_type(out_empty_pol$method_protein_basis, "character")
})

testthat::test_that("food supply builders preserve restricted provenance without selfref leaks", {
  cbs_pub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food_t,
    2010L, "ESP-1800-2025", 2511L,          1000,
    2010L, "ESP-1800-2025", 2514L,          500,
    2010L, "ESP-1800-2025", 2517L,          0
  )
  pop_pub <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "ESP-1800-2025", 46000000
  )
  dens_pub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_g_kg_fm,
    2010L, "ESP-1800-2025", 2511L,          95
  )
  cbs_res <- whep::whep_carry_access(
    dplyr::mutate(cbs_pub, data_access = "restricted")
  )
  dens_res <- whep::whep_carry_access(
    dplyr::mutate(dens_pub, data_access = "restricted")
  )

  out_edible <- whep::build_food_supply(
    data = list(cbs_food = cbs_res, population = pop_pub),
    protein_basis = "edible_portion"
  )
  testthat::expect_identical(whep::whep_data_access(out_edible), "restricted")
  testthat::expect_null(attr(out_edible, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(out_edible$food_item_count, 2L)

  out_pol <- whep::build_food_supply(
    data = list(
      cbs_food = cbs_pub,
      population = pop_pub,
      fbs_protein_density = dens_res
    ),
    protein_basis = "fbs_polity"
  )
  testthat::expect_identical(whep::whep_data_access(out_pol), "restricted")
  testthat::expect_null(attr(out_pol, ".internal.selfref", exact = TRUE))

  raw_fbs <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2901L,        674L,            2010L, 102.0,
    203L,         2901L,        664L,            2010L, 3200.0,
    203L,         2501L,        511L,            2010L, 46000.0,
    203L,         2511L,        645L,            2010L, 90.0,
    203L,         2511L,        674L,            2010L, 24.0
  )
  raw_fbs_res <- whep::whep_carry_access(
    dplyr::mutate(raw_fbs, data_access = "restricted")
  )
  out_fbs <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_old = raw_fbs_res, fbs_new = raw_fbs)
  )
  testthat::expect_identical(whep::whep_data_access(out_fbs), "restricted")
  testthat::expect_null(attr(out_fbs, ".internal.selfref", exact = TRUE))

  out_dens <- whep::build_fbs_protein_density(
    data = list(fbs_old = raw_fbs_res, fbs_new = raw_fbs)
  )
  testthat::expect_identical(whep::whep_data_access(out_dens), "restricted")
  testthat::expect_null(attr(out_dens, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(out_dens$fbs_density_source, "FAOSTAT FBS new")
})

# ---- Offline mathematical invariants and edge cases -------------------------

testthat::test_that("whep_native satisfies scaling, mass linearity, and order invariance", {
  base_data <- .food_data()
  base <- whep::build_food_supply(data = base_data)
  again <- whep::build_food_supply(data = base_data)
  testthat::expect_identical(again, base)

  # Exact national protein and gross-energy mass conservation against coefs.
  lookup <- whep:::.food_nutrition_lookup(
    base_data$items_full,
    base_data$biomass_coefs,
    "edible_portion"
  )
  expected_totals <- base_data$cbs_food |>
    dplyr::left_join(lookup, by = "item_cbs_code") |>
    dplyr::summarise(
      prot_t = sum(.data$food_t * .data$protein_frac_kgfm),
      ener_mj = sum(.data$food_t * 1000 * .data$energy_mj_kgfm),
      .by = c("year", "polity_code")
    ) |>
    dplyr::arrange(.data$polity_code)
  actual_totals <- base |>
    dplyr::arrange(.data$polity_code) |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      prot_t = .data$protein_g_cap_day * .data$population * 365 / 1e6,
      ener_mj = .data$energy_kcal_cap_day *
        .data$population *
        365 *
        0.004184
    )
  testthat::expect_equal(
    actual_totals$prot_t,
    expected_totals$prot_t,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    actual_totals$ener_mj,
    expected_totals$ener_mj,
    tolerance = 1e-10
  )

  # Population scaling by k scales per-capita protein and energy by 1 / k.
  k_pop <- 2.5
  pop_scaled <- base_data
  pop_scaled$population <- dplyr::mutate(
    base_data$population,
    population = .data$population * k_pop
  )
  out_pop <- whep::build_food_supply(data = pop_scaled) |>
    dplyr::arrange(.data$polity_code)
  base_ord <- dplyr::arrange(base, .data$polity_code)
  testthat::expect_equal(
    out_pop$protein_g_cap_day * k_pop,
    base_ord$protein_g_cap_day,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_pop$energy_kcal_cap_day * k_pop,
    base_ord$energy_kcal_cap_day,
    tolerance = 1e-12
  )
  testthat::expect_identical(out_pop$food_item_count, base_ord$food_item_count)

  # Food tonnage scaling by c scales per-capita protein and energy by c.
  c_food <- 3.0
  food_scaled <- base_data
  food_scaled$cbs_food <- dplyr::mutate(
    base_data$cbs_food,
    food_t = .data$food_t * c_food
  )
  out_food <- whep::build_food_supply(data = food_scaled) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(
    out_food$protein_g_cap_day,
    base_ord$protein_g_cap_day * c_food,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_food$energy_kcal_cap_day,
    base_ord$energy_kcal_cap_day * c_food,
    tolerance = 1e-12
  )

  # Splitting one item's tonnage across two rows is strictly additive.
  split_cbs <- base_data$cbs_food |>
    dplyr::filter(
      !(.data$polity_code == "AUS-1901-2025" &
        .data$item_cbs_code == 2511L)
    ) |>
    dplyr::bind_rows(tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~food_t,
      2010L, "AUS-1901-2025", 2511L,          600,
      2010L, "AUS-1901-2025", 2511L,          400
    ))
  out_split <- whep::build_food_supply(data = .food_data(split_cbs)) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(
    out_split$protein_g_cap_day,
    base_ord$protein_g_cap_day,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_split$energy_kcal_cap_day,
    base_ord$energy_kcal_cap_day,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out_split$food_item_count,
    base_ord$food_item_count
  )

  # Input row-order invariance across reversed cbs_food and population.
  shuf_data <- base_data
  shuf_data$cbs_food <- dplyr::slice(
    base_data$cbs_food,
    rev(seq_len(nrow(base_data$cbs_food)))
  )
  shuf_data$population <- dplyr::slice(
    base_data$population,
    rev(seq_len(nrow(base_data$population)))
  )
  out_shuf <- whep::build_food_supply(data = shuf_data) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(out_shuf, base_ord, tolerance = 1e-12)
})

testthat::test_that("whep_native handles zero food, missing energy coefs, and cross-basis invariants", {
  # Zero food_t produces zero protein/energy, 0 items, and NA share (not NaN).
  zero_cbs <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    food_t = 0
  )
  zero_pop <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    population = 10000
  )
  zero_out <- whep::build_food_supply(
    data = list(
      cbs_food = zero_cbs,
      population = zero_pop,
      biomass_coefs = .food_coefs(),
      items_full = .food_items()
    )
  )
  testthat::expect_identical(nrow(zero_out), 1L)
  testthat::expect_equal(zero_out$protein_g_cap_day, 0)
  testthat::expect_equal(zero_out$energy_kcal_cap_day, 0)
  testthat::expect_identical(zero_out$food_item_count, 0L)
  testthat::expect_true(is.na(zero_out$fbs_protein_density_share))
  testthat::expect_false(is.nan(zero_out$fbs_protein_density_share))

  # Missing gross energy contributes 0 kcal while still counting protein & item.
  no_ge_coefs <- .food_coefs() |>
    dplyr::mutate(
      GE_product_edible_portion_MJ_kgFM = NA_real_,
      GE_product_MJ_kgFM = NA_real_
    )
  one_cbs <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    food_t = 1000
  )
  out_no_ge <- whep::build_food_supply(
    data = list(
      cbs_food = one_cbs,
      population = zero_pop,
      biomass_coefs = no_ge_coefs,
      items_full = .food_items()
    )
  )
  testthat::expect_equal(
    out_no_ge$protein_g_cap_day,
    .food_g_day(1000 * 0.019, 10000)
  )
  testthat::expect_equal(out_no_ge$energy_kcal_cap_day, 0)
  testthat::expect_identical(out_no_ge$food_item_count, 1L)

  # Cross-basis invariance: energy, population, item count, and source match.
  fbs_dens <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    protein_g_kg_fm = 88.0
  )
  bases <- c(
    "edible_portion",
    "whole_commodity",
    "product_nitrogen",
    "fbs_polity"
  )
  res_list <- purrr::map(bases, function(b) {
    dat <- if (b == "fbs_polity") {
      c(.food_data(), list(fbs_protein_density = fbs_dens))
    } else {
      .food_data()
    }
    whep::build_food_supply(data = dat, protein_basis = b) |>
      dplyr::arrange(.data$polity_code)
  })
  ref <- res_list[[1L]]
  for (i in seq_along(res_list)) {
    cur <- res_list[[i]]
    testthat::expect_identical(cur$energy_kcal_cap_day, ref$energy_kcal_cap_day)
    testthat::expect_identical(cur$population, ref$population)
    testthat::expect_identical(cur$food_item_count, ref$food_item_count)
    testthat::expect_identical(cur$food_balance_source, ref$food_balance_source)
    testthat::expect_true(all(cur$protein_g_cap_day >= 0))
  }
})

testthat::test_that("faostat_fbs population-weights multi-area polities and handles absent energy", {
  # Two FAOSTAT areas mapped to one polity-year plus one standalone polity.
  raw_multi <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2501L,        511L,            2010L, 30000,
    203L,         2901L,        674L,            2010L, 100,
    203L,         2901L,        664L,            2010L, 3200,
    11L,          2501L,        511L,            2010L, 10000,
    11L,          2901L,        674L,            2010L, 60,
    11L,          2901L,        664L,            2010L, 2400,
    79L,          2501L,        511L,            2010L, 80000,
    79L,          2901L,        674L,            2010L, 95,
    79L,          2901L,        664L,            2010L, 3400
  )
  testthat::local_mocked_bindings(
    add_polity_code = function(df, code_column = "area_code", ...) {
      codes <- df[[code_column]]
      dplyr::mutate(
        df,
        polity_code = dplyr::if_else(
          codes %in% c(203L, 11L),
          "ESP-1800-2025",
          "DEU-1990-2025"
        ),
        polity_area_code = dplyr::if_else(codes %in% c(203L, 11L), 203L, 79L)
      )
    },
    .package = "whep"
  )
  out <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_old = raw_multi, fbs_new = raw_multi)
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(nrow(out), 2L)
  esp <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp$population, 40000 * 1000)
  testthat::expect_equal(esp$protein_g_cap_day, (100 * 30 + 60 * 10) / 40)
  testthat::expect_equal(esp$energy_kcal_cap_day, (3200 * 30 + 2400 * 10) / 40)
  # Total national protein conserved across folding.
  testthat::expect_equal(
    esp$protein_g_cap_day * esp$population,
    (100 * 30000 + 60 * 10000) * 1000,
    tolerance = 1e-8
  )

  # Absent energy element (664) returns NA_real_ energy cleanly; absent pop aborts.
  no_ener <- dplyr::filter(raw_multi, .data$`Element Code` != 664L)
  out_no_ener <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_old = no_ener, fbs_new = no_ener)
  )
  testthat::expect_true(all(is.na(out_no_ener$energy_kcal_cap_day)))
  testthat::expect_true(all(is.finite(out_no_ener$protein_g_cap_day)))

  no_pop <- dplyr::filter(raw_multi, .data$`Element Code` != 511L)
  testthat::expect_error(
    whep::build_food_supply(
      method = "faostat_fbs",
      data = list(fbs_old = no_pop, fbs_new = no_pop)
    ),
    "population_thousands"
  )
})

testthat::test_that("build_fbs_protein_density handles tonnage-only, bounds, rice cap, and food weights", {
  # Tonnage-only layout (5142/671), exact bounds [0, 1000], and invalid filters.
  raw_ton <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    # Valid tonnage-only item (100 g/kg)
    203L,         2511L,        5142L,           2010L, 50.0,
    203L,         2511L,        671L,            2010L, 5000.0,
    # Exact boundary 0 g/kg (kept)
    203L,         2542L,        5142L,           2010L, 20.0,
    203L,         2542L,        671L,            2010L, 0.0,
    # Exact boundary 1000 g/kg (kept)
    203L,         2555L,        5142L,           2010L, 10.0,
    203L,         2555L,        671L,            2010L, 10000.0,
    # Just above 1000 g/kg (dropped)
    203L,         2556L,        5142L,           2010L, 10.0,
    203L,         2556L,        671L,            2010L, 10001.0,
    # Negative food, negative protein, Inf food, Inf protein (all dropped)
    203L,         2514L,        5142L,           2010L, -10.0,
    203L,         2514L,        671L,            2010L, 500.0,
    203L,         2517L,        5142L,           2010L, 10.0,
    203L,         2517L,        671L,            2010L, -5.0,
    203L,         2520L,        5142L,           2010L, Inf,
    203L,         2520L,        671L,            2010L, 100.0,
    203L,         2531L,        5142L,           2010L, 10.0,
    203L,         2531L,        671L,            2010L, Inf,
    # Paddy rice 700 g/kg: 700 / 0.67 = 1044.78 > 1000 on milled, 700 on raw
    203L,         2807L,        5142L,           2010L, 10.0,
    203L,         2807L,        671L,            2010L, 7000.0
  )
  empty_fbs <- raw_ton[0L, ]
  d_milled <- whep::build_fbs_protein_density(
    data = list(fbs_old = empty_fbs, fbs_new = raw_ton),
    rice_basis = "milled"
  )
  testthat::expect_identical(
    d_milled,
    whep::build_fbs_protein_density(
      data = list(fbs_old = empty_fbs, fbs_new = raw_ton),
      rice_basis = "milled"
    )
  )
  testthat::expect_setequal(d_milled$item_cbs_code, c(2511L, 2542L, 2555L))
  vals_m <- stats::setNames(d_milled$protein_g_kg_fm, d_milled$item_cbs_code)
  testthat::expect_equal(unname(vals_m["2511"]), 100)
  testthat::expect_equal(unname(vals_m["2542"]), 0)
  testthat::expect_equal(unname(vals_m["2555"]), 1000)

  d_raw <- whep::build_fbs_protein_density(
    data = list(fbs_old = empty_fbs, fbs_new = raw_ton),
    rice_basis = "raw"
  )
  testthat::expect_true(2807L %in% d_raw$item_cbs_code)
  testthat::expect_equal(
    d_raw$protein_g_kg_fm[d_raw$item_cbs_code == 2807L],
    700
  )

  # Empty years filter returns typed 0-row tibble.
  d_none <- whep::build_fbs_protein_density(
    years = integer(0L),
    data = list(fbs_old = empty_fbs, fbs_new = raw_ton)
  )
  testthat::expect_identical(nrow(d_none), 0L)
  testthat::expect_type(d_none$protein_g_kg_fm, "double")

  # fbs_old with both 2805 and 2807 folds onto 2807 by food weight, no dups.
  raw_both_rice <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2501L,        511L,            2005L, 40000,
    203L,         2805L,        645L,            2005L, 30.0,
    203L,         2805L,        674L,            2005L, 60.0 * 30.0 / 365,
    203L,         2807L,        645L,            2005L, 10.0,
    203L,         2807L,        674L,            2005L, 100.0 * 10.0 / 365
  )
  d_fold <- whep::build_fbs_protein_density(
    data = list(fbs_old = raw_both_rice, fbs_new = empty_fbs),
    rice_basis = "milled"
  )
  testthat::expect_identical(nrow(d_fold), 1L)
  testthat::expect_identical(d_fold$item_cbs_code, 2807L)
  testthat::expect_equal(
    d_fold$protein_g_kg_fm,
    (60.0 * 30.0 + 100.0 * 10.0) / 40.0,
    tolerance = 1e-12
  )

  # Multi-area -> single polity food-weighted mean using pop * food_kg_cap_yr.
  raw_two_area <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2501L,        511L,            2010L, 30000,
    203L,         2511L,        645L,            2010L, 100.0,
    203L,         2511L,        674L,            2010L, 90.0 * 100.0 / 365,
    11L,          2501L,        511L,            2010L, 10000,
    11L,          2511L,        645L,            2010L, 100.0,
    11L,          2511L,        674L,            2010L, 50.0 * 100.0 / 365
  )
  testthat::local_mocked_bindings(
    add_polity_code = function(df, ...) {
      dplyr::mutate(df, polity_code = "ESP-1800-2025", polity_area_code = 203L)
    },
    .package = "whep"
  )
  d_multi <- whep::build_fbs_protein_density(
    data = list(fbs_old = empty_fbs, fbs_new = raw_two_area)
  )
  testthat::expect_identical(nrow(d_multi), 1L)
  testthat::expect_equal(
    d_multi$protein_g_kg_fm,
    (90.0 * 30000 * 100 + 50.0 * 10000 * 100) / (40000 * 100),
    tolerance = 1e-12
  )
})

testthat::test_that("food supply readers mock whep_read_file offline and enforce error contracts", {
  rec <- new.env(parent = emptyenv())
  rec$aliases <- character(0L)
  raw_pin <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2501L,        511L,            2010L, 46000,
    203L,         2901L,        674L,            2010L, 105,
    203L,         2901L,        664L,            2010L, 3200,
    203L,         2511L,        645L,            2010L, 90,
    203L,         2511L,        674L,            2010L, 90 * 92 / 365
  )
  raw_pin_res <- whep::whep_carry_access(
    dplyr::mutate(raw_pin, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      rec$aliases <- c(rec$aliases, alias)
      if (identical(alias, "faostat-fbs-old")) raw_pin_res else raw_pin
    },
    .package = "whep"
  )
  sup <- whep::build_food_supply(method = "faostat_fbs", data = list())
  testthat::expect_identical(
    rec$aliases,
    c("faostat-fbs-old", "faostat-fbs-new")
  )
  testthat::expect_equal(sup$protein_g_cap_day, 105)
  testthat::expect_identical(whep::whep_data_access(sup), "restricted")

  rec$aliases <- character(0L)
  dens <- whep::build_fbs_protein_density(data = list())
  testthat::expect_identical(
    rec$aliases,
    c("faostat-fbs-old", "faostat-fbs-new")
  )
  testthat::expect_equal(dens$protein_g_kg_fm, 92, tolerance = 1e-10)
  testthat::expect_identical(whep::whep_data_access(dens), "restricted")

  # Error contracts for build_fbs_protein_density() and density/coverage args.
  testthat::expect_error(
    whep::build_fbs_protein_density(data = "not_a_list"),
    class = "whep_food_invalid_fbs_density"
  )
  for (bad_yr in list(c(2010, NA), Inf, "2010")) {
    testthat::expect_error(
      whep::build_fbs_protein_density(years = bad_yr, data = list()),
      class = "whep_food_invalid_fbs_density"
    )
  }
  testthat::expect_error(
    whep::build_fbs_protein_density(rice_basis = "paddy", data = list()),
    class = "rlang_error"
  )

  cbs1 <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    food_t = 100
  )
  pop1 <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    population = 10000
  )
  bad_dens_cases <- list(
    tibble::tibble(
      year = "2010",
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      protein_g_kg_fm = 90
    ),
    tibble::tibble(
      year = 2010L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = "2511",
      protein_g_kg_fm = 90
    ),
    tibble::tibble(
      year = 2010L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      protein_g_kg_fm = "90"
    )
  )
  for (bd in bad_dens_cases) {
    testthat::expect_error(
      whep::build_food_supply(
        data = list(
          cbs_food = cbs1,
          population = pop1,
          fbs_protein_density = bd
        ),
        protein_basis = "fbs_polity"
      ),
      class = "whep_food_invalid_fbs_density"
    )
  }
  testthat::expect_error(
    whep::build_food_supply(
      method = "faostat_fbs",
      data = list(
        fbs_supply = tibble::tibble(
          year = 2010L,
          polity_code = "ESP-1800-2025",
          protein_g_cap_day = 90
        )
      )
    ),
    "energy_kcal_cap_day"
  )

  # Duplicate fbs_coverage rows deduplicate cleanly; NA has_fbs is not anchored.
  dup_cov <- tibble::tribble(
    ~year, ~polity_code,    ~has_fbs,
    2010L, "AUS-1901-2025", TRUE,
    2010L, "AUS-1901-2025", TRUE,
    2010L, "BWA-1966-2025", NA,
    2010L, "ESP-1800-2025", FALSE
  )
  out_cov <- whep::build_food_supply(
    data = c(.food_data(), list(fbs_coverage = dup_cov))
  )
  testthat::expect_identical(nrow(out_cov), 3L)
  src <- stats::setNames(out_cov$food_balance_source, out_cov$polity_code)
  testthat::expect_identical(
    unname(src[c("AUS-1901-2025", "BWA-1966-2025", "ESP-1800-2025")]),
    c("fbs_anchored", "whep_assembled", "whep_assembled")
  )
})

testthat::test_that("food supply preserves data.table immutability and restricted access across inputs", {
  cbs_dt <- data.table::as.data.table(.food_cbs())
  pop_dt <- data.table::as.data.table(.food_pop())
  coefs_dt <- data.table::as.data.table(.food_coefs())
  items_dt <- data.table::as.data.table(.food_items())
  cov_dt <- data.table::data.table(year = 2010L, polity_code = "AUS-1901-2025")
  dens_dt <- data.table::data.table(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    protein_g_kg_fm = 95
  )
  snaps <- lapply(
    list(cbs_dt, pop_dt, coefs_dt, items_dt, cov_dt, dens_dt),
    data.table::copy
  )

  out_nat <- whep::build_food_supply(
    data = list(
      cbs_food = cbs_dt,
      population = pop_dt,
      biomass_coefs = coefs_dt,
      items_full = items_dt,
      fbs_coverage = cov_dt,
      fbs_protein_density = dens_dt
    ),
    protein_basis = "fbs_polity"
  )
  testthat::expect_s3_class(out_nat, "tbl_df")
  testthat::expect_false(inherits(out_nat, "data.table"))
  testthat::expect_null(attr(out_nat, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(whep::whep_data_access(out_nat), "unknown")
  testthat::expect_no_error(whep::whep_assert_publishable(out_nat))
  cur_dts <- list(cbs_dt, pop_dt, coefs_dt, items_dt, cov_dt, dens_dt)
  for (i in seq_along(cur_dts)) {
    testthat::expect_identical(cur_dts[[i]], snaps[[i]])
  }

  raw_dt <- data.table::as.data.table(.fbs413_new())
  raw_snap <- data.table::copy(raw_dt)
  out_fbs_dt <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_old = raw_dt, fbs_new = raw_dt)
  )
  testthat::expect_s3_class(out_fbs_dt, "tbl_df")
  testthat::expect_false(inherits(out_fbs_dt, "data.table"))
  testthat::expect_null(attr(out_fbs_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(raw_dt, raw_snap)

  # Restricted provenance propagates from population, coverage, coefs, items,
  # and pre-marked fbs_supply.
  mk_rest <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  base_d <- .food_data()
  for (slot in c("population", "biomass_coefs", "items_full")) {
    d_r <- base_d
    d_r[[slot]] <- mk_rest(base_d[[slot]])
    out_r <- whep::build_food_supply(data = d_r)
    testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(out_r),
      class = "whep_restricted_publish"
    )
  }
  cov_r <- mk_rest(tibble::tibble(year = 2010L, polity_code = "AUS-1901-2025"))
  out_cov_r <- whep::build_food_supply(
    data = c(base_d, list(fbs_coverage = cov_r))
  )
  testthat::expect_identical(whep::whep_data_access(out_cov_r), "restricted")

  fbs_sup_r <- mk_rest(tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    protein_g_cap_day = 95,
    energy_kcal_cap_day = 3100,
    population = 4.6e7
  ))
  out_sup_r <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_supply = fbs_sup_r)
  )
  testthat::expect_identical(whep::whep_data_access(out_sup_r), "restricted")
})

testthat::test_that("NA item_cbs_code does not match Ethanol in items_full (FS-1)", {
  out <- NULL
  testthat::expect_warning(
    out <- whep::build_food_supply(
      data = list(
        cbs_food = tibble::tibble(
          year = 2010L,
          polity_code = "ESP-1800-2025",
          item_cbs_code = NA_integer_,
          food_t = 1000
        ),
        population = tibble::tibble(
          year = 2010L,
          polity_code = "ESP-1800-2025",
          population = 10000
        )
      )
    ),
    "Excluding 1 food item"
  )
  testthat::expect_identical(nrow(out), 0L)

  nut_na <- tibble::tibble(
    item_cbs_code = c(NA_integer_, 2511L),
    protein_frac_kgfm = c(0.5, 0.1),
    energy_mj_kgfm = c(26.8, 14)
  )
  attached <- whep:::.food_attach_lookup(
    tibble::tibble(
      year = 2010L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = NA_integer_,
      food_t = 100
    ),
    nut_na
  )
  testthat::expect_true(is.na(attached$protein_frac_kgfm))
  testthat::expect_true(is.na(attached$energy_mj_kgfm))
})

testthat::test_that("build_food_supply rejects non-positive, non-finite, and duplicate population keys (FS-2)", {
  cbs <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    food_t = 1000
  )
  for (bad_pop in c(0, -1000, NA_real_, Inf, -Inf)) {
    testthat::expect_error(
      whep::build_food_supply(
        data = list(
          cbs_food = cbs,
          population = tibble::tibble(
            year = 2010L,
            polity_code = "ESP-1800-2025",
            population = bad_pop
          )
        )
      ),
      class = "whep_food_invalid_population"
    )
  }
  testthat::expect_error(
    whep::build_food_supply(
      data = list(
        cbs_food = cbs,
        population = tibble::tibble(
          year = c(2010L, 2010L),
          polity_code = "ESP-1800-2025",
          population = c(10000, 10000)
        )
      )
    ),
    class = "whep_food_invalid_population"
  )
})

testthat::test_that("restricted provenance propagates from fbs_supply column and duplicate nutrition lookup (FS-3)", {
  fbs_col <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    protein_g_cap_day = 90,
    energy_kcal_cap_day = 3000,
    population = 1e6,
    data_access = "restricted"
  )
  out_fbs <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_supply = fbs_col)
  )
  testthat::expect_identical(whep::whep_data_access(out_fbs), "restricted")

  cbs <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    food_t = 1000
  )
  nut_dup <- whep::whep_carry_access(
    tibble::tibble(
      item_cbs_code = c(2511L, 2511L),
      protein_frac_kgfm = c(0.1, 0.1),
      energy_mj_kgfm = c(14, 14),
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  out_att <- whep:::.food_attach_lookup(cbs, nut_dup)
  testthat::expect_identical(whep::whep_data_access(out_att), "restricted")
})

testthat::test_that(".fbs_supply_resolve drops non-finite and negative protein_g_cap_day (FS-4b)", {
  raw_bad <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2501L,        511L,            2000L, 40000,
    203L,         2901L,        674L,            2000L, -10,
    203L,         2501L,        511L,            2001L, 40000,
    203L,         2901L,        674L,            2001L, Inf,
    203L,         2501L,        511L,            2002L, 40000,
    203L,         2901L,        674L,            2002L, 95
  )
  out <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_old = raw_bad, fbs_new = raw_bad)
  )
  testthat::expect_identical(out$year, 2002L)
  testthat::expect_equal(out$protein_g_cap_day, 95)
})

testthat::test_that("faostat_fbs accepts a valid-schema 0-row vintage while rejecting missing elements on non-empty input (FS-5)", {
  raw_ok <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2501L,        511L,            2000L, 40000,
    203L,         2901L,        674L,            2000L, 100
  )
  out_new0 <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_old = raw_ok, fbs_new = raw_ok[0L, ])
  )
  testthat::expect_identical(nrow(out_new0), 1L)
  testthat::expect_equal(out_new0$protein_g_cap_day, 100)

  out_old0 <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_old = raw_ok[0L, ], fbs_new = raw_ok)
  )
  testthat::expect_identical(nrow(out_old0), 1L)
  testthat::expect_equal(out_old0$protein_g_cap_day, 100)

  res_parent <- whep::whep_carry_access(
    dplyr::mutate(raw_ok, data_access = "restricted")
  )
  raw_res0 <- whep::whep_carry_access(raw_ok[0L, ], res_parent)
  out_res0 <- whep::build_food_supply(
    method = "faostat_fbs",
    data = list(fbs_old = raw_ok, fbs_new = raw_res0)
  )
  testthat::expect_identical(whep::whep_data_access(out_res0), "restricted")
})
