# test_Typologies_Josette.R — tests for R/Typologies_Josette.R
#
# Every helper takes its inputs as arguments, so the indicator chain and the
# decision tree run offline from tribble fixtures.

# N flows in the legacy vocabulary the helpers consume. "Seed" is a destiny the
# production identity does not know about, and is there to be excluded.
josette_flows_fixture <- function() {
  tibble::tribble(
    ~Province_name, ~Box,       ~Destiny,     ~MgN,
    "Lugo",         "Cropland", "Food",       30,
    "Lugo",         "Cropland", "Feed",       20,
    "Lugo",         "Cropland", "Other_uses", 5,
    "Lugo",         "Cropland", "Export",     10,
    "Lugo",         "Cropland", "Import",     15,
    "Lugo",         "Cropland", "Seed",       100,
    "Lugo",         "Semi_nat", "Feed",       8,
    "Soria",        "Cropland", "Food",       10
  ) |>
    dplyr::mutate(
      Year = 2000,
      Item = "Wheat",
      Box = dplyr::if_else(
        Box == "Semi_nat",
        "Semi_natural_agroecosystems",
        Box
      )
    )
}

# .calculate_consumption_prod -------------------------------------------------

test_that(".calculate_consumption_prod nets imports out of production", {
  out <- whep:::.calculate_consumption_prod(josette_flows_fixture())

  expect_named(out, c("food_consumption", "production"))
  expect_equal(
    out$food_consumption |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Food_Consumption_MgN),
    30
  )
  # Production is Food + Feed + Other_uses + Export - Import, over every box:
  # (30 + 28 + 5 + 10) - 15. The 100 MgN of "Seed" is not in the identity.
  expect_equal(
    out$production |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Production_MgN),
    58
  )
  expect_equal(
    out$production |>
      dplyr::filter(Province_name == "Soria") |>
      dplyr::pull(Production_MgN),
    10
  )
})

# .calculate_crop_prod_feed ---------------------------------------------------

test_that(".calculate_crop_prod_feed separates cropland from all feed", {
  out <- whep:::.calculate_crop_prod_feed(josette_flows_fixture())

  expect_named(out, c("cropland_prod", "animal_ingestion"))
  # Cropland only, so the 8 MgN of semi-natural feed is out: 30+20+5+10-15.
  expect_equal(
    out$cropland_prod |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Cropland_Production_MgN),
    50
  )
  # Animal ingestion is every Feed row, both boxes included.
  expect_equal(
    out$animal_ingestion |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Animal_Ingestion_MgN),
    28
  )
  # Soria has a Food row only, so the missing destinies are filled with zero
  # rather than dropping the province.
  expect_equal(
    out$cropland_prod |>
      dplyr::filter(Province_name == "Soria") |>
      dplyr::pull(Cropland_Production_MgN),
    10
  )
})

# .calculate_natural_feed_share -----------------------------------------------

test_that(".calculate_natural_feed_share shares over all feed", {
  out <- whep:::.calculate_natural_feed_share(josette_flows_fixture())

  expect_equal(out$Province_name, "Lugo")
  expect_equal(out$SemiNatural_feed_MgN, 8)
  expect_equal(out$Total_feed_MgN, 28)
  expect_equal(out$SemiNatural_feed_share, 8 / 28)
  # A province with no semi-natural feed is absent rather than zero, because
  # the semi-natural table is the left-hand side of the join.
  expect_false("Soria" %in% out$Province_name)
})

# .calculate_manure_share -----------------------------------------------------

test_that(".calculate_manure_share uses cropland inputs only", {
  n_input_df <- tibble::tribble(
    ~Province_name, ~Box,       ~MgN_dep, ~MgN_fix, ~MgN_syn, ~MgN_manure,
    "Lugo",         "Cropland", 1,        2,        3,        4,
    "Lugo",         "Cropland", 1,        0,        0,        1,
    "Lugo",         "Pasture",  100,      100,      100,      100,
    "Soria",        "Cropland", 0,        0,        5,        5
  ) |>
    dplyr::mutate(Year = 2000, MgN_urban = 0)

  out <- whep:::.calculate_manure_share(n_input_df)

  # Lugo's two cropland rows sum to 2 + 2 + 3 + 5 + 0 = 12 MgN of input, of
  # which 5 is manure. The pasture row would have swamped both.
  lugo <- out |> dplyr::filter(Province_name == "Lugo")
  expect_equal(lugo$MgN_total, 12)
  expect_equal(lugo$Manure_share, 5 / 12)
  expect_equal(
    out |> dplyr::filter(Province_name == "Soria") |> dplyr::pull(Manure_share),
    0.5
  )
})

# .assign_typologies ----------------------------------------------------------

test_that(".assign_typologies reaches every typology in order", {
  # One province per branch, named after the branch it should take. The tree is
  # ordered, so each province must also fail every earlier test.
  indicators <- tibble::tribble(
    ~Province_name, ~Food_Consumption_MgN, ~Production_MgN,
    "Urban",        100,                   50,
    "Stockless",    10,                    100,
    "SpecLivest",   10,                    100,
    "Grass",        10,                    100,
    "Forage",       10,                    100,
    "Disconnected", 10,                    100
  ) |>
    dplyr::mutate(
      Year = 2000,
      Cropland_Production_MgN = c(0, 100, 10, 10, 10, 10),
      Animal_Ingestion_MgN = c(10, 10, 100, 100, 100, 100),
      Livestock_density = c(0, 0, 2, 2, 0, 0),
      Imported_feed_share = c(0, 0, 0.5, 0.1, 0, 0),
      SemiNatural_feed_share = c(0, 0, 0.8, 0.8, 0.2, 0.2),
      local_feed_share = c(0, 0, 0.5, 0.5, 0.5, 0),
      Manure_share = c(0, 0, 0.5, 0.5, 0.5, 0)
    )

  out <- whep:::.assign_typologies(indicators)

  expect_named(out, c("Year", "Province_name", "Typology"))
  expect_equal(
    out$Typology,
    c(
      "Urban system",
      "Specialized stockless cropping system",
      "Specialized livestock system",
      "Grass-based crop & livestock system",
      "Forage-based crop & livestock system",
      "Disconnected crop & livestock system"
    )
  )
})

test_that(".assign_typologies puts the stockless test above livestock", {
  # Cropland production above 1.5x ingestion wins even when the province also
  # looks like a specialized livestock system.
  indicators <- tibble::tibble(
    Year = 2000,
    Province_name = "Both",
    Food_Consumption_MgN = 10,
    Production_MgN = 100,
    Cropland_Production_MgN = 100,
    Animal_Ingestion_MgN = 10,
    Livestock_density = 2,
    Imported_feed_share = 0.9,
    SemiNatural_feed_share = 0.9,
    local_feed_share = 0.9,
    Manure_share = 0.9
  )

  expect_equal(
    whep:::.assign_typologies(indicators)$Typology,
    "Specialized stockless cropping system"
  )
})

# .calculate_imported_feed ----------------------------------------------------

test_that(".calculate_imported_feed chains LU, density and import share", {
  livestock_df <- tibble::tribble(
    ~Province_name, ~Livestock_cat,  ~Stock_Number,
    "Lugo",         "Dairy_cattle",  600,
    "Soria",        "Dairy_cattle",  200
  ) |>
    dplyr::mutate(Year = 2000)
  livestock_units_df <- tibble::tribble(
    ~Livestock_cat,  ~Animal_class, ~LU_head,
    "Dairy_cattle",  "Cattle",      1
  )
  npp_df <- tibble::tribble(
    ~Province_name, ~LandUse,   ~Area_ygpit_ha,
    "Lugo",         "Cropland", 300,
    "Soria",        "Cropland", 400
  ) |>
    dplyr::mutate(Year = 2000)
  feed_df <- tibble::tribble(
    ~Element,  ~Destiny, ~Value_destiny,
    "Import",  "Feed",   400,
    "Import",  "Food",   9000
  ) |>
    dplyr::mutate(Year = 2000, Item = "Soy")

  out <- whep:::.calculate_imported_feed(
    livestock_df,
    livestock_units_df,
    npp_df,
    feed_df,
    josette_flows_fixture()
  )

  expect_named(
    out,
    c("lu_totals", "livestock_density_df", "imported_feed_share_df")
  )
  # 600 LU over 300 ha of agricultural area.
  expect_equal(
    out$livestock_density_df |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Livestock_density),
    2
  )
  # Lugo holds 600 of the 800 national LU, so 75% of the 400 MgN of imported
  # feed. Its domestic feed here is cropland feed only, 20 MgN.
  share <- out$imported_feed_share_df |>
    dplyr::filter(Province_name == "Lugo")
  expect_equal(share$Feed_import_MgN, 300)
  expect_equal(share$Domestic_feed_MgN, 20)
  expect_equal(share$Imported_feed_share, 300 / 320)
})

# .calculate_feed_domestic_share -----------------------------------------------

test_that(".calculate_feed_domestic_share returns one row per year-province", {
  # Two items (Wheat, Barley) both destined as Feed for the same year. Before
  # aggregating feed_summary over Item, pivot_wider() leaves one row per
  # Year x Item, and joining that against province-level LU shares by Year
  # alone fans every province out once per item.
  feed_df <- tibble::tribble(
    ~Year, ~Item, ~Element, ~Destiny, ~Value_destiny,
    2000, "Wheat", "Production", "Feed", 100,
    2000, "Wheat", "Export", "Feed", 20,
    2000, "Wheat", "Import", "Feed", 10,
    2000, "Barley", "Production", "Feed", 50,
    2000, "Barley", "Export", "Feed", 0,
    2000, "Barley", "Import", "Feed", 5
  )

  lu_df <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total,
    2000, "A", 60,
    2000, "B", 40
  )

  codes_coefs_item <- tibble::tribble(
    ~item, ~Name_biomass,
    "Wheat", "Cereal",
    "Barley", "Cereal"
  )

  biomass_coefs <- tibble::tribble(
    ~Name_biomass, ~Product_kgDM_kgFM, ~Product_kgN_kgDM,
    "Cereal", 1, 1
  )

  out <- .calculate_feed_domestic_share(
    feed_df,
    lu_df,
    codes_coefs_item,
    biomass_coefs
  )

  # No fan-out: exactly one row per Year x Province_name.
  expect_equal(nrow(out), 2)
  expect_equal(nrow(dplyr::distinct(out, Year, Province_name)), 2)

  # National totals are summed across items (Production 150, Export 20,
  # Import 15) before being split by province LU share.
  expected_share <- (150 - 20) / ((150 - 20) + 15)
  expect_equal(
    out$local_feed_share,
    rep(expected_share, 2),
    tolerance = 1e-12
  )
})

# Edge cases, data.table immutability & provenance ----------------------------

test_that("Josette helpers handle empty inputs, NA keys, and grouped_df", {
  empty_flows <- josette_flows_fixture()[0L, ]
  cp0 <- whep:::.calculate_consumption_prod(empty_flows)
  expect_equal(nrow(cp0$food_consumption), 0L)
  expect_equal(nrow(cp0$production), 0L)

  cf0 <- whep:::.calculate_crop_prod_feed(empty_flows)
  expect_equal(nrow(cf0$cropland_prod), 0L)
  expect_equal(nrow(cf0$animal_ingestion), 0L)

  nf0 <- whep:::.calculate_natural_feed_share(empty_flows)
  expect_equal(nrow(nf0), 0L)

  na_flows <- josette_flows_fixture() |>
    dplyr::bind_rows(tibble::tibble(
      Province_name = NA_character_,
      Box = "Cropland",
      Destiny = "Food",
      MgN = 15,
      Year = 2000,
      Item = "Wheat"
    ))
  cp_na <- whep:::.calculate_consumption_prod(na_flows)
  expect_true(anyNA(cp_na$food_consumption$Province_name))
  expect_equal(
    cp_na$food_consumption$Food_Consumption_MgN[
      is.na(cp_na$food_consumption$Province_name)
    ],
    15
  )

  # .calculate_manure_share preserves grouped_df grouped by Year.
  n_in <- tibble::tribble(
    ~Year, ~Province_name, ~Box,       ~MgN_dep, ~MgN_fix, ~MgN_syn, ~MgN_manure, ~MgN_urban,
    2000,  "Lugo",         "Cropland", 1,        2,        3,        4,           0
  )
  ms <- whep:::.calculate_manure_share(n_in)
  expect_s3_class(ms, "grouped_df")
  expect_equal(dplyr::group_vars(ms), "Year")
})

test_that("Josette helpers preserve caller data.table immutability and provenance", {
  dt_flows <- data.table::as.data.table(josette_flows_fixture())
  snap <- serialize(dt_flows, NULL)

  cp <- whep:::.calculate_consumption_prod(dt_flows)
  expect_identical(serialize(dt_flows, NULL), snap)
  expect_null(attr(cp$production, ".internal.selfref"))

  prod_snap <- serialize(cp$production, NULL)
  data.table::setorderv(dt_flows, c("Province_name", "MgN"), c(-1L, -1L))
  expect_identical(serialize(cp$production, NULL), prod_snap)

  # .assign_typologies on data.table isolates caller mutations.
  dt_ind <- data.table::data.table(
    Year = c(2000, 2001),
    Province_name = c("A", "B"),
    Food_Consumption_MgN = c(100, 10),
    Production_MgN = c(50, 100),
    Cropland_Production_MgN = c(0, 100),
    Animal_Ingestion_MgN = c(10, 10),
    Livestock_density = c(0, 0),
    Imported_feed_share = c(0, 0),
    SemiNatural_feed_share = c(0, 0),
    local_feed_share = c(0, 0),
    Manure_share = c(0, 0)
  )
  snap_ind <- serialize(dt_ind, NULL)
  typ <- whep:::.assign_typologies(dt_ind)
  expect_identical(serialize(dt_ind, NULL), snap_ind)
  typ_snap <- serialize(typ, NULL)
  data.table::setorderv(dt_ind, "Year", -1L)
  expect_identical(serialize(typ, NULL), typ_snap)

  # Restricted provenance propagates.
  restr <- whep::whep_carry_access(
    josette_flows_fixture() |> dplyr::mutate(data_access = "restricted")
  )
  expect_equal(
    whep::whep_data_access(
      whep:::.calculate_consumption_prod(restr)$production
    ),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep:::.calculate_natural_feed_share(restr)),
    "restricted"
  )
})

# Boundary thresholds, precedence & partition completeness --------------------

testthat::test_that(".assign_typologies enforces strict boundaries & order", {
  valid_typs <- c(
    "Urban system",
    "Specialized stockless cropping system",
    "Specialized livestock system",
    "Grass-based crop & livestock system",
    "Forage-based crop & livestock system",
    "Disconnected crop & livestock system"
  )

  # Exact equality at every strict '>' threshold falls through to the next rule
  # or to "Disconnected crop & livestock system"; epsilon above enters branch
  bnd <- tibble::tribble(
    ~Province_name, ~Food_Consumption_MgN, ~Production_MgN, ~Cropland_Production_MgN, ~Animal_Ingestion_MgN, ~Livestock_density, ~Imported_feed_share, ~SemiNatural_feed_share, ~local_feed_share, ~Manure_share,
    "eq_urban",     100,                   100,             15,                       10,                    1.0,                0.33,                 0.5,                     0.05,              0.05,
    "gt_urban",     100.001,               100,             150,                      10,                    5.0,                0.90,                 0.9,                     0.90,              0.90,
    "eq_stock",     10,                    100,             15,                       10,                    1.0,                0.33,                 0.5,                     0.05,              0.05,
    "gt_stock",     10,                    100,             15.001,                   10,                    5.0,                0.90,                 0.9,                     0.90,              0.90,
    "eq_ld",        10,                    100,             10,                       10,                    1.0,                0.90,                 0.5,                     0.05,              0.05,
    "eq_imp",       10,                    100,             10,                       10,                    2.0,                0.33,                 0.5,                     0.05,              0.05,
    "gt_livest",    10,                    100,             10,                       10,                    1.001,              0.331,                0.9,                     0.90,              0.90,
    "eq_grass",     10,                    100,             10,                       10,                    0.5,                0.10,                 0.5,                     0.05,              0.05,
    "gt_grass",     10,                    100,             10,                       10,                    0.5,                0.10,                 0.501,                   0.90,              0.90,
    "eq_loc",       10,                    100,             10,                       10,                    0.5,                0.10,                 0.2,                     0.05,              0.50,
    "eq_man",       10,                    100,             10,                       10,                    0.5,                0.10,                 0.2,                     0.50,              0.05,
    "gt_forage",    10,                    100,             10,                       10,                    0.5,                0.10,                 0.2,                     0.051,             0.051,
    "all_na",       NA_real_,              NA_real_,        NA_real_,                 NA_real_,              NA_real_,           NA_real_,             NA_real_,                NA_real_,          NA_real_
  ) |>
    dplyr::mutate(Year = 2000)

  out <- whep:::.assign_typologies(bnd)
  got <- stats::setNames(out$Typology, out$Province_name)

  testthat::expect_true(all(out$Typology %in% valid_typs))
  testthat::expect_false(anyNA(out$Typology))
  testthat::expect_identical(
    got[["eq_urban"]],
    "Disconnected crop & livestock system"
  )
  testthat::expect_identical(got[["gt_urban"]], "Urban system")
  testthat::expect_identical(
    got[["eq_stock"]],
    "Disconnected crop & livestock system"
  )
  testthat::expect_identical(
    got[["gt_stock"]],
    "Specialized stockless cropping system"
  )
  testthat::expect_identical(
    got[["eq_ld"]],
    "Disconnected crop & livestock system"
  )
  testthat::expect_identical(
    got[["eq_imp"]],
    "Disconnected crop & livestock system"
  )
  testthat::expect_identical(got[["gt_livest"]], "Specialized livestock system")
  testthat::expect_identical(
    got[["eq_grass"]],
    "Disconnected crop & livestock system"
  )
  testthat::expect_identical(
    got[["gt_grass"]],
    "Grass-based crop & livestock system"
  )
  testthat::expect_identical(
    got[["eq_loc"]],
    "Disconnected crop & livestock system"
  )
  testthat::expect_identical(
    got[["eq_man"]],
    "Disconnected crop & livestock system"
  )
  testthat::expect_identical(
    got[["gt_forage"]],
    "Forage-based crop & livestock system"
  )
  testthat::expect_identical(
    got[["all_na"]],
    "Disconnected crop & livestock system"
  )

  # 0-row input preserves exact output schema
  out0 <- whep:::.assign_typologies(bnd[0L, ])
  testthat::expect_equal(nrow(out0), 0L)
  testthat::expect_named(out0, c("Year", "Province_name", "Typology"))
  testthat::expect_null(attr(out0, ".internal.selfref"))
})

# Mass conservation, multi-year, order invariance & provenance ----------------

testthat::test_that("Josette flow & share helpers conserve totals and order", {
  flows <- tibble::tribble(
    ~Year, ~Province_name, ~Box,                          ~Destiny,     ~MgN,
    2000,  "Lugo",         "Cropland",                    "Food",       30,
    2000,  "Lugo",         "Cropland",                    "Feed",       20,
    2000,  "Lugo",         "Cropland",                    "Import",     5,
    2000,  "Lugo",         "Semi_natural_agroecosystems", "Feed",       15,
    2000,  "Lugo",         "Agro-industry",               "Feed",       5,
    2000,  "Lugo",         NA_character_,                 "Feed",       10,
    2000,  "Lugo",         "Cropland",                    NA_character_, 99,
    2000,  "Soria",        "Cropland",                    "Import",     12,
    2001,  "Lugo",         "Semi_natural_agroecosystems", "Feed",       25
  ) |>
    dplyr::mutate(Item = "Mix")

  # Row-order invariance for consumption/production and natural feed share
  rev_flows <- flows[rev(seq_len(nrow(flows))), ]
  cp1 <- whep:::.calculate_consumption_prod(flows)
  cp2 <- whep:::.calculate_consumption_prod(rev_flows)
  testthat::expect_identical(cp1, cp2)

  # Import-only Soria has negative net production and is absent from food
  testthat::expect_false("Soria" %in% cp1$food_consumption$Province_name)
  testthat::expect_equal(
    cp1$production$Production_MgN[cp1$production$Province_name == "Soria"],
    -12
  )

  # .calculate_natural_feed_share includes ALL Feed boxes in Total_feed_MgN
  nf1 <- whep:::.calculate_natural_feed_share(flows)
  nf2 <- whep:::.calculate_natural_feed_share(rev_flows)
  testthat::expect_identical(nf1, nf2)
  lugo_2000 <- nf1[nf1$Year == 2000 & nf1$Province_name == "Lugo", ]
  testthat::expect_equal(lugo_2000$SemiNatural_feed_MgN, 15)
  testthat::expect_equal(lugo_2000$Total_feed_MgN, 50)
  testthat::expect_equal(lugo_2000$SemiNatural_feed_share, 15 / 50)
  # 100% semi-natural feed yields share == 1
  lugo_2001 <- nf1[nf1$Year == 2001 & nf1$Province_name == "Lugo", ]
  testthat::expect_equal(lugo_2001$SemiNatural_feed_share, 1)
  testthat::expect_true(all(
    nf1$SemiNatural_feed_share > 0 & nf1$SemiNatural_feed_share <= 1
  ))

  # .calculate_crop_prod_feed when zero Cropland rows exist keeps Feed rows
  semi_only <- flows[flows$Year == 2001, ]
  cf_semi <- whep:::.calculate_crop_prod_feed(semi_only)
  testthat::expect_equal(nrow(cf_semi$cropland_prod), 0L)
  testthat::expect_equal(nrow(cf_semi$animal_ingestion), 1L)
  testthat::expect_equal(cf_semi$animal_ingestion$Animal_Ingestion_MgN, 25)
})

testthat::test_that(".calculate_feed_domestic_share conserves mass & access", {
  feed_df <- tibble::tribble(
    ~Year, ~Item,    ~Element,     ~Destiny, ~Value_destiny,
    2000,  "Wheat",  "Production", "Feed",   100,
    2000,  "Wheat",  "Export",     "Feed",   20,
    2000,  "Wheat",  "Import",     "Feed",   30,
    2000,  "Barley", "Production", "Feed",   50,
    2000,  "Barley", "Production", "Food",   999,
    2000,  "Ghost",  "Production", "Feed",   500,
    2001,  "Wheat",  "Production", "Feed",   200,
    2001,  "Wheat",  "Import",     "Feed",   50
  )
  lu_df <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total,
    2000,  "Lugo",         60,
    2000,  "Soria",        40,
    2001,  "Lugo",         25,
    2001,  "Soria",        75,
    2002,  "Lugo",         10
  )
  codes_df <- tibble::tribble(
    ~item,    ~Name_biomass,
    "Wheat",  "Cereal",
    "Barley", "Cereal"
  )
  bio_df <- tibble::tribble(
    ~Name_biomass, ~Product_kgDM_kgFM, ~Product_kgN_kgDM,
    "Cereal",      0.5,                0.2
  )

  out <- whep:::.calculate_feed_domestic_share(
    feed_df,
    lu_df,
    codes_df,
    bio_df
  )
  testthat::expect_equal(nrow(out), nrow(lu_df))
  testthat::expect_null(attr(out, ".internal.selfref"))

  # Per-year mass conservation: LU_share sums to 1; provincial totals sum to
  # national N totals (scale factor 0.5 * 0.2 = 0.1)
  y2000 <- out[out$Year == 2000, ]
  testthat::expect_equal(sum(y2000$LU_share), 1, tolerance = 1e-14)
  testthat::expect_equal(sum(y2000$Production_prov), 15, tolerance = 1e-12)
  testthat::expect_equal(sum(y2000$Export_prov), 2, tolerance = 1e-12)
  testthat::expect_equal(sum(y2000$Import_prov), 3, tolerance = 1e-12)
  testthat::expect_equal(sum(y2000$Net_feed_import), 1, tolerance = 1e-12)

  y2001 <- out[out$Year == 2001, ]
  testthat::expect_equal(sum(y2001$LU_share), 1, tolerance = 1e-14)
  testthat::expect_equal(sum(y2001$Production_prov), 20, tolerance = 1e-12)
  testthat::expect_equal(sum(y2001$Import_prov), 5, tolerance = 1e-12)
  testthat::expect_equal(sum(y2001$Export_prov), 0, tolerance = 1e-12)

  # Year 2002 absent from feed_df retains LU row with NA feed shares
  y2002 <- out[out$Year == 2002, ]
  testthat::expect_equal(nrow(y2002), 1L)
  testthat::expect_equal(y2002$LU_share, 1)
  testthat::expect_true(is.na(y2002$local_feed_share))

  # Empty feed_df with non-empty lu_df and empty lu_df both succeed cleanly
  out_f0 <- whep:::.calculate_feed_domestic_share(
    feed_df[0L, ],
    lu_df,
    codes_df,
    bio_df
  )
  testthat::expect_equal(nrow(out_f0), nrow(lu_df))
  testthat::expect_true(all(is.na(out_f0$local_feed_share)))

  out_l0 <- whep:::.calculate_feed_domestic_share(
    feed_df,
    lu_df[0L, ],
    codes_df,
    bio_df
  )
  testthat::expect_equal(nrow(out_l0), 0L)

  # Caller data.table immutability across all 4 arguments
  dt_f <- data.table::as.data.table(feed_df)
  dt_l <- data.table::as.data.table(lu_df)
  dt_c <- data.table::as.data.table(codes_df)
  dt_b <- data.table::as.data.table(bio_df)
  snaps <- lapply(list(dt_f, dt_l, dt_c, dt_b), serialize, connection = NULL)
  out_dt <- whep:::.calculate_feed_domestic_share(dt_f, dt_l, dt_c, dt_b)
  testthat::expect_identical(out_dt, out)
  testthat::expect_identical(
    lapply(list(dt_f, dt_l, dt_c, dt_b), serialize, connection = NULL),
    snaps
  )

  # Restricted provenance propagates from ANY of the 4 inputs
  mk_r <- function(x) {
    whep::whep_carry_access(dplyr::mutate(x, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.calculate_feed_domestic_share(
        mk_r(feed_df),
        lu_df,
        codes_df,
        bio_df
      )
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.calculate_feed_domestic_share(
        feed_df,
        mk_r(lu_df),
        codes_df,
        bio_df
      )
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.calculate_feed_domestic_share(
        feed_df,
        lu_df,
        mk_r(codes_df),
        bio_df
      )
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.calculate_feed_domestic_share(
        feed_df,
        lu_df,
        codes_df,
        mk_r(bio_df)
      )
    ),
    "restricted"
  )
})

testthat::test_that(".calculate_manure_share invariants, empty & provenance", {
  n_in <- tibble::tribble(
    ~Year, ~Province_name, ~Box,         ~MgN_dep, ~MgN_fix, ~MgN_syn, ~MgN_manure, ~MgN_urban,
    2001,  "Soria",        "Cropland",   2,        NA_real_, 3,        5,           0,
    2000,  "Lugo",         "Cropland",   1,        2,        3,        4,           10,
    2000,  "Lugo",         NA_character_, 99,      99,       99,       99,          99,
    2000,  "Soria",        "Pasture",    50,       50,       50,       50,          50
  )
  out <- whep:::.calculate_manure_share(n_in)
  testthat::expect_equal(out$Year, c(2000, 2001))
  testthat::expect_equal(
    out$MgN_total,
    out$MgN_dep + out$MgN_fix + out$MgN_syn + out$MgN_manure + out$MgN_urban
  )
  testthat::expect_true(all(out$Manure_share >= 0 & out$Manure_share <= 1))
  testthat::expect_equal(out$Manure_share, c(4 / 20, 5 / 10), tolerance = 1e-14)
  testthat::expect_null(attr(out, ".internal.selfref"))

  # 0-row and non-Cropland-only inputs return 0-row grouped_df
  out0 <- whep:::.calculate_manure_share(n_in[0L, ])
  testthat::expect_equal(nrow(out0), 0L)
  testthat::expect_s3_class(out0, "grouped_df")
  out_nc <- whep:::.calculate_manure_share(n_in[n_in$Box == "Pasture", ])
  testthat::expect_equal(nrow(out_nc), 0L)

  # Restricted provenance survives even when data_access column is stripped
  n_r <- whep::whep_carry_access(
    dplyr::mutate(n_in, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  out_r <- whep:::.calculate_manure_share(n_r)
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  testthat::expect_s3_class(out_r, "whep_restricted_tbl")
})

# Exported create_typologies_of_josette() offline & mocked tests --------------

testthat::test_that("create_typologies_of_josette(example = TRUE) contract", {
  ex <- whep::create_typologies_of_josette(example = TRUE)
  testthat::expect_named(
    ex,
    c("typologies_df", "n_input_df", "imported_feed_share_df")
  )
  testthat::expect_s3_class(ex$typologies_df, "tbl_df")
  testthat::expect_gt(nrow(ex$typologies_df), 0L)
  testthat::expect_named(
    ex$typologies_df,
    c("Year", "Province_name", "Typology")
  )
  valid_typs <- c(
    "Urban system",
    "Specialized stockless cropping system",
    "Specialized livestock system",
    "Grass-based crop & livestock system",
    "Forage-based crop & livestock system",
    "Disconnected crop & livestock system"
  )
  testthat::expect_true(all(ex$typologies_df$Typology %in% valid_typs))
  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_vals_in_set(
      ex$typologies_df,
      "Typology",
      valid_typs
    )
  }
})

testthat::test_that("create_typologies_of_josette runs offline with mocks", {
  testthat::skip_if_not_installed("ggplot2")

  mock_ls <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Stock_Number, ~Product,
    1980,  "Alava",        "Dairy_cattle", 600,           "Milk",
    1980,  "Lugo",         "Dairy_cattle", 200,           "Milk"
  )
  mock_lu <- tibble::tribble(
    ~Livestock_cat, ~Animal_class, ~LU_head,
    "Dairy_cattle", "Cattle",      1.0
  )
  mock_npp <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse,   ~Prod_MgN, ~Area_ygpit_ha,
    1980,  "Alava",        "Cropland", 20,        200,
    1980,  "Lugo",         "Cropland", 80,        1000
  )
  mock_dest <- tibble::tribble(
    ~province_name, ~year, ~item,       ~irrig_cat, ~box,                          ~origin,    ~destiny,          ~mg_n,
    "Alava",        1980,  "Wheat",     "Rainfed",  "Cropland",                    "Cropland", "population_food", 10,
    "Alava",        1980,  "Barley",    "Rainfed",  "Cropland",                    "Cropland", "livestock_rum",   20,
    "Alava",        1980,  "Grassland", "Rainfed",  "semi_natural_agroecosystems", "semi_nat", "livestock_rum",   5,
    "Lugo",         1980,  "Wheat",     "Rainfed",  "Cropland",                    "Cropland", "population_food", 5,
    "Lugo",         1980,  "Barley",    "Rainfed",  "Cropland",                    "Cropland", "livestock_rum",   10,
    "Lugo",         1980,  "Grassland", "Rainfed",  "semi_natural_agroecosystems", "semi_nat", "livestock_rum",   30
  )
  mock_pie <- tibble::tribble(
    ~Year, ~Item,   ~Element,     ~Destiny, ~Value_destiny,
    1980,  "Wheat", "Production", "Feed",   100,
    1980,  "Wheat", "Import",     "Feed",   200,
    1980,  "Wheat", "Export",     "Feed",   10
  )
  mock_codes <- tibble::tribble(
    ~item,   ~Name_biomass,
    "Wheat", "Wheat and products"
  )
  mock_nsoil <- tibble::tribble(
    ~year, ~province_name, ~box,       ~deposition, ~fixation, ~synthetic, ~manure, ~urban,
    1980,  "Alava",        "Cropland", 5,           5,         10,         10,      0,
    1980,  "Lugo",         "Cropland", 5,           5,         10,         20,      0
  )

  # Suppress plot output to a null PDF device during test execution
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      switch(
        alias,
        livestock_prod_ygps = mock_ls,
        livestock_units = mock_lu,
        codes_coefs_items_full = mock_codes,
        npp_ygpit = mock_npp,
        pie_full_destinies_fm = mock_pie,
        stop("unexpected alias: ", alias)
      )
    },
    create_n_prov_destiny = function(...) mock_dest,
    create_n_soil_inputs = function(...) mock_nsoil,
    .package = "whep"
  )

  res <- whep::create_typologies_of_josette(make_map = FALSE, map_year = 1980)
  testthat::expect_named(
    res,
    c(
      "typologies_df",
      "n_input_df",
      "imported_feed_share_df",
      "df_inputs_plots"
    )
  )
  testthat::expect_equal(nrow(res$typologies_df), 2L)
  tmap <- stats::setNames(
    res$typologies_df$Typology,
    res$typologies_df$Province_name
  )
  testthat::expect_identical(tmap[["Alava"]], "Specialized livestock system")
  testthat::expect_identical(
    tmap[["Lugo"]],
    "Grass-based crop & livestock system"
  )
  testthat::expect_s3_class(res$df_inputs_plots, "ggplot")
  testthat::expect_null(attr(res$typologies_df, ".internal.selfref"))

  # Restricted provenance from an upstream input propagates to typologies_df
  npp_r <- whep::whep_carry_access(
    dplyr::mutate(mock_npp, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      switch(
        alias,
        livestock_prod_ygps = mock_ls,
        livestock_units = mock_lu,
        codes_coefs_items_full = mock_codes,
        npp_ygpit = npp_r,
        pie_full_destinies_fm = mock_pie,
        stop("unexpected alias: ", alias)
      )
    },
    .package = "whep"
  )
  res_r <- whep::create_typologies_of_josette(make_map = FALSE, map_year = 1980)
  testthat::expect_identical(
    whep::whep_data_access(res_r$typologies_df),
    "restricted"
  )
  testthat::expect_identical(whep::whep_data_access(res_r), "restricted")

  # make_map = TRUE works offline with mocked sf polygons
  testthat::skip_if_not_installed("sf")
  sf_mock <- sf::st_sf(
    NAME_1 = c("Álava", "Lugo", "Las Palmas", "Illes Balears"),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      sf::st_point(c(2, 2)),
      sf::st_point(c(3, 3))
    )
  )
  testthat::local_mocked_bindings(
    .provinces_shapefile = function(path = NULL) "mock.shp",
    .read_spain_provinces = function(path) sf_mock,
    .package = "whep"
  )
  res_map <- whep::create_typologies_of_josette(
    make_map = TRUE,
    map_year = 1980
  )
  testthat::expect_equal(nrow(res_map$typologies_df), 2L)
})

# Regression tests for TJ-1 and TJ-2 ------------------------------------------

testthat::test_that("TJ-1: .create_bar_plots_inputs handles 0-row inputs cleanly", {
  testthat::skip_if_not_installed("ggplot2")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  typ0 <- tibble::tibble(
    Year = numeric(0),
    Province_name = character(0),
    Typology = character(0)
  )
  nin0 <- tibble::tibble(
    Year = numeric(0),
    Province_name = character(0),
    MgN_dep = numeric(0),
    MgN_fix = numeric(0),
    MgN_syn = numeric(0)
  )
  imp0 <- tibble::tibble(
    Year = numeric(0),
    Province_name = character(0),
    Net_feed_import = numeric(0)
  )

  p0 <- testthat::expect_no_error(
    whep:::.create_bar_plots_inputs(typ0, nin0, imp0)
  )
  testthat::expect_s3_class(p0, "ggplot")
  testthat::expect_no_error(print(p0))
})

testthat::test_that("TJ-2: zero denominators return NA_real_ in Josette helpers", {
  # .calculate_natural_feed_share: Total_feed_MgN == 0 (0/0 and cancelling)
  nf <- whep:::.calculate_natural_feed_share(
    tibble::tribble(
      ~Year, ~Province_name, ~Box,                          ~Destiny, ~MgN,
      1980,  "ZeroZero",     "Semi_natural_agroecosystems", "Feed",   0,
      1980,  "Cancel",       "Semi_natural_agroecosystems", "Feed",   10,
      1980,  "Cancel",       "Cropland",                    "Feed",   -10,
      1980,  "Valid",        "Semi_natural_agroecosystems", "Feed",   15,
      1980,  "Valid",        "Cropland",                    "Feed",   35
    )
  )
  nf_map <- stats::setNames(nf$SemiNatural_feed_share, nf$Province_name)
  testthat::expect_true(is.na(nf_map[["ZeroZero"]]))
  testthat::expect_false(is.nan(nf_map[["ZeroZero"]]))
  testthat::expect_true(is.na(nf_map[["Cancel"]]))
  testthat::expect_false(is.nan(nf_map[["Cancel"]]))
  testthat::expect_equal(nf_map[["Valid"]], 15 / 50)

  # Domestic feed share returns NA_real_ on zero LU or zero denominator
  codes_df <- tibble::tibble(item = "Wheat", Name_biomass = "Cereal")
  bio_df <- tibble::tibble(
    Name_biomass = "Cereal",
    Product_kgDM_kgFM = 0.5,
    Product_kgN_kgDM = 0.2
  )
  feed_df <- tibble::tribble(
    ~Year, ~Item,   ~Element,     ~Destiny, ~Value_destiny,
    1980,  "Wheat", "Production", "Feed",   100,
    1981,  "Wheat", "Production", "Feed",   100,
    1981,  "Wheat", "Export",     "Feed",   100,
    1982,  "Wheat", "Export",     "Feed",   50,
    1982,  "Wheat", "Import",     "Feed",   50,
    1983,  "Wheat", "Production", "Feed",   100,
    1983,  "Wheat", "Import",     "Feed",   100
  )
  lu_df <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total,
    1980,  "ZeroLU",       0,
    1981,  "ZeroDom",      10,
    1982,  "CancelDom",    10,
    1983,  "Valid",        10
  )
  fd <- whep:::.calculate_feed_domestic_share(
    feed_df,
    lu_df,
    codes_df,
    bio_df
  )
  r80 <- fd[fd$Year == 1980, ]
  testthat::expect_true(is.na(r80$LU_share))
  testthat::expect_false(is.nan(r80$LU_share))
  testthat::expect_true(is.na(r80$local_feed_share))
  testthat::expect_false(is.nan(r80$local_feed_share))

  r81 <- fd[fd$Year == 1981, ]
  testthat::expect_true(is.na(r81$local_feed_share))
  testthat::expect_false(is.nan(r81$local_feed_share))

  r82 <- fd[fd$Year == 1982, ]
  testthat::expect_true(is.na(r82$local_feed_share))
  testthat::expect_false(is.nan(r82$local_feed_share))

  r83 <- fd[fd$Year == 1983, ]
  testthat::expect_equal(r83$LU_share, 1)
  testthat::expect_equal(r83$local_feed_share, 0.5)

  # .calculate_manure_share: MgN_total == 0 (0/0 and cancelling)
  ms <- whep:::.calculate_manure_share(
    tibble::tribble(
      ~Year, ~Province_name, ~Box,       ~MgN_dep, ~MgN_fix, ~MgN_syn, ~MgN_manure, ~MgN_urban,
      1980,  "ZeroZero",     "Cropland", 0,        0,        0,        0,           0,
      1980,  "Cancel",       "Cropland", 0,        0,        -5,       5,           0,
      1980,  "Valid",        "Cropland", 1,        2,        3,        4,           10
    )
  )
  ms_map <- stats::setNames(ms$Manure_share, ms$Province_name)
  testthat::expect_true(is.na(ms_map[["ZeroZero"]]))
  testthat::expect_false(is.nan(ms_map[["ZeroZero"]]))
  testthat::expect_true(is.na(ms_map[["Cancel"]]))
  testthat::expect_false(is.nan(ms_map[["Cancel"]]))
  testthat::expect_equal(ms_map[["Valid"]], 4 / 20)
})
