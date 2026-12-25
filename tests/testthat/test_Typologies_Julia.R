# test_Typologies_Julia.R — tests for R/Typologies_Julia.R
#
# Every helper here takes its inputs as arguments, so the whole decision chain
# (livestock units -> density -> feed shares -> decision tree) is reachable
# offline from tribble fixtures. No pin read, no shapefile download.

# Flows in the schema `create_n_prov_destiny()` emits, i.e. the input
# `.grafs_prod_destiny_legacy()` translates. Kept narrow so the interesting
# columns fit on one line.
julia_prov_destiny_fixture <- function() {
  tibble::tribble(
    ~item,       ~box,                          ~origin,      ~destiny,
    "Wheat",     "Cropland",                    "Cropland",   "population_food",
    "Wheat",     "Cropland",                    "Cropland",   "population_food",
    "Barley",    "Cropland",                    "Cropland",   "livestock_rum",
    "Barley",    "Cropland",                    "Cropland",   "livestock_mono",
    "Grassland", "semi_natural_agroecosystems", "semi_nat",   "livestock_rum",
    "Soy",       "Cropland",                    "Outside",    "livestock_mono",
    "Olives",    "Cropland",                    "Cropland",   "export",
    "Wheat",     "Cropland",                    "Synthetic",  "Cropland"
  ) |>
    dplyr::mutate(
      mg_n = c(10, 5, 7, 3, 4, 6, 8, 99),
      year = 2000,
      province_name = "Lugo",
      irrig_cat = "rainfed"
    )
}

# The legacy-vocabulary view the aggregation helpers consume.
julia_legacy_feed_fixture <- function() {
  tibble::tribble(
    ~Province_name, ~Box,                          ~Destiny, ~MgN,
    "Lugo",         "Semi_natural_agroecosystems", "Feed",   30,
    "Lugo",         "Cropland",                    "Feed",   10,
    "Lugo",         "Cropland",                    "Food",   77,
    "Lugo",         "Agro-industry",               "Feed",   5,
    "Soria",        "Cropland",                    "Feed",   40
  ) |>
    dplyr::mutate(Year = 2000)
}

# .prepare_lu_coefs ------------------------------------------------------------

test_that(".prepare_lu_coefs keeps one row per livestock category", {
  livestock_units <- tibble::tribble(
    ~Livestock_cat,  ~Animal_class, ~LU_head, ~Region,
    "Dairy_cattle",  "Cattle",      1.0,      "north",
    "Dairy_cattle",  "Cattle",      1.0,      "south",
    "Sheep",         "Small_rum",   0.1,      "north"
  )

  out <- whep:::.prepare_lu_coefs(livestock_units)

  # Only the three coefficient columns survive, so the duplicated pair of
  # Dairy_cattle rows collapses instead of fanning the later join out.
  expect_equal(names(out), c("Livestock_cat", "Animal_class", "LU_head"))
  expect_equal(nrow(out), 2)
  expect_equal(
    out |> dplyr::filter(Livestock_cat == "Sheep") |> dplyr::pull(LU_head),
    0.1
  )
})

# .calculate_lu_totals --------------------------------------------------------

test_that(".calculate_lu_totals multiplies heads by the LU coefficient", {
  livestock_df <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat,  ~Stock_Number, ~Source,
    2000,  "Lugo",         "Dairy_cattle",  100,           "census",
    2000,  "Lugo",         "Sheep",         200,           "census",
    2000,  "Lugo",         "Horses",        10,            "census"
  )
  lu_coefs_df <- tibble::tribble(
    ~Livestock_cat,  ~Animal_class, ~LU_head,
    "Dairy_cattle",  "Cattle",      1.0,
    "Sheep",         "Small_rum",   0.1
  )

  out <- whep:::.calculate_lu_totals(livestock_df, lu_coefs_df)

  expect_equal(
    out |>
      dplyr::filter(Livestock_cat == "Dairy_cattle") |>
      dplyr::pull(LU_total),
    100
  )
  expect_equal(
    out |> dplyr::filter(Livestock_cat == "Sheep") |> dplyr::pull(LU_total),
    20
  )
  # A category with no coefficient keeps its heads but gets no LU. It is left
  # as NA rather than dropped, so the row stays visible downstream.
  expect_true(
    out |>
      dplyr::filter(Livestock_cat == "Horses") |>
      dplyr::pull(LU_total) |>
      is.na()
  )
  expect_false("Source" %in% names(out))
})

# .aggregate_lu_totals / .aggregate_area_aa -----------------------------------

test_that(".aggregate_lu_totals sums categories and sorts by year-province", {
  lu_detailed <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total,
    2001,  "Soria",        5,
    2000,  "Lugo",         100,
    2000,  "Lugo",         20,
    2000,  "Soria",        NA
  )

  out <- whep:::.aggregate_lu_totals(lu_detailed)

  expect_equal(out$Year, c(2000, 2000, 2001))
  expect_equal(out$Province_name, c("Lugo", "Soria", "Soria"))
  # NA-only groups sum to 0 because na.rm = TRUE, not to NA.
  expect_equal(out$LU_total, c(120, 0, 5))
})

test_that(".aggregate_area_aa sums every land use in the province", {
  npp_df <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse,            ~Area_ygpit_ha,
    2000,  "Lugo",         "Cropland",          200,
    2000,  "Lugo",         "Pasture_Shrubland", 300,
    2000,  "Soria",        "Cropland",          50
  )

  out <- whep:::.aggregate_area_aa(npp_df)

  expect_equal(
    out |> dplyr::filter(Province_name == "Lugo") |> dplyr::pull(Area_ha),
    500
  )
  expect_equal(nrow(out), 2)
})

# .calculate_livestock_density ------------------------------------------------

test_that(".calculate_livestock_density divides LU by agricultural area", {
  lu_totals_df <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total,
    2000,  "Lugo",         120,
    2000,  "Soria",        10
  )
  area_df <- tibble::tribble(
    ~Year, ~Province_name, ~Area_ha,
    2000,  "Lugo",         600
  )

  out <- whep:::.calculate_livestock_density(lu_totals_df, area_df)

  expect_equal(
    out |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Livestock_density),
    0.2
  )
  # A province with no area row keeps its LU but has no density.
  expect_true(
    out |>
      dplyr::filter(Province_name == "Soria") |>
      dplyr::pull(Livestock_density) |>
      is.na()
  )
})

# .aggregate_crop_productivity ------------------------------------------------

test_that(".aggregate_crop_productivity uses cropland only, in kgN per ha", {
  npp_df <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse,            ~Prod_MgN, ~Area_ygpit_ha,
    2000,  "Lugo",         "Cropland",          8,         100,
    2000,  "Lugo",         "Cropland",          4,         100,
    2000,  "Lugo",         "Pasture_Shrubland", 500,       900
  )

  out <- whep:::.aggregate_crop_productivity(npp_df)

  expect_equal(out$Prod_MgN_total, 12)
  expect_equal(out$Area_ha_cropland, 200)
  # 12 MgN over 200 ha is 0.06 MgN/ha, i.e. 60 kgN/ha. The pasture row, which
  # would have swamped both totals, must not be in there.
  expect_equal(out$Productivity_kgN_ha, 60)
})

# feed aggregation ------------------------------------------------------------

test_that("feed aggregation splits semi-natural from cropland", {
  df <- julia_legacy_feed_fixture()

  semi_nat <- whep:::.aggregate_semi_nat_feed_mgn(df)
  cropland <- whep:::.aggregate_cropland_feed_mgn(df)
  total <- whep:::.aggregate_total_feed_mgn(df)

  # Only Lugo has semi-natural feed, so Soria is absent rather than zero.
  expect_equal(semi_nat$Province_name, "Lugo")
  expect_equal(semi_nat$Semi_nat_feed_MgN, 30)
  expect_equal(
    cropland |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Cropland_feed_MgN),
    10
  )
  # The Food row and the Agro-industry box are both outside the total: it is
  # semi-natural + cropland feed only.
  expect_equal(
    total |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Total_feed_MgN),
    40
  )
})

test_that(".calculate_semi_nat_feed_share treats no semi-natural as zero", {
  out <- whep:::.calculate_semi_nat_feed_share(julia_legacy_feed_fixture())

  expect_equal(
    out |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Semi_nat_share),
    30 / 40
  )
  # Soria has cropland feed only. The share is 0, not a missing value, which
  # is what the decision tree's `Semi_nat_share > 0.6` test relies on.
  expect_equal(
    out |>
      dplyr::filter(Province_name == "Soria") |>
      dplyr::pull(Semi_nat_share),
    0
  )
})

# .calculate_feed_domest_supply -----------------------------------------------

test_that(".calculate_feed_domest_supply totals feed and attaches LU", {
  lu_df <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total, ~Area_ha,
    2000,  "Lugo",         120,       600
  )

  out <- whep:::.calculate_feed_domest_supply(
    julia_legacy_feed_fixture(),
    lu_df
  )

  # Every Feed row counts here, including the Agro-industry box that
  # .aggregate_total_feed_mgn() excludes: 30 + 10 + 5.
  expect_equal(
    out |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Domestic_feed_MgN),
    45
  )
  expect_equal(
    out |> dplyr::filter(Province_name == "Lugo") |> dplyr::pull(LU_total),
    120
  )
  expect_false("Area_ha" %in% names(out))
})

# .calculate_feed_import_share ------------------------------------------------

test_that(".calculate_feed_import_share splits imports by LU share", {
  feed_df <- tibble::tribble(
    ~Year, ~Item,    ~Element,     ~Destiny, ~Value_destiny,
    2000,  "Soy",    "Import",     "Feed",   800,
    2000,  "Maize",  "Import",     "Feed",   200,
    2000,  "Maize",  "Import",     "Food",   5000,
    2000,  "Maize",  "Production", "Feed",   5000
  )
  lu_df <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total,
    2000,  "Lugo",         750,
    2000,  "Soria",        250
  )

  out <- whep:::.calculate_feed_import_share(feed_df, lu_df)

  # Shares are a partition of national LU.
  expect_equal(sum(out$LU_share), 1)
  # Only Element == "Import" & Destiny == "Feed" is the national pool: 1000,
  # not the 5000 Food import nor the 5000 Production.
  expect_equal(sum(out$Feed_import_MgN), 1000)
  expect_equal(
    out |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Feed_import_MgN),
    750
  )
})

# .calculate_imported_feed_share ----------------------------------------------

test_that(".calculate_imported_feed_share keeps a single LU_total column", {
  # Both inputs carry LU_total from the same aggregated table. An unsuffixed
  # join would leave LU_total.x / LU_total.y and the select() would fail.
  feed_import_by_province <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total, ~LU_share, ~Feed_import_MgN,
    2000,  "Lugo",         750,       0.75,      750,
    2000,  "Soria",        250,       0.25,      250
  )
  domestic_feed_by_province <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total, ~Domestic_feed_MgN,
    2000,  "Lugo",         750,       250,
    2000,  "Soria",        250,       750
  )

  out <- whep:::.calculate_imported_feed_share(
    feed_import_by_province,
    domestic_feed_by_province
  )

  expect_true("LU_total" %in% names(out))
  expect_false(any(grepl("LU_total\\.", names(out))))
  expect_equal(
    out |> dplyr::filter(Province_name == "Lugo") |> dplyr::pull(LU_total),
    750
  )
  expect_equal(
    out |>
      dplyr::filter(Province_name == "Lugo") |>
      dplyr::pull(Imported_feed_share),
    0.75
  )
  expect_equal(
    out |>
      dplyr::filter(Province_name == "Soria") |>
      dplyr::pull(Imported_feed_share),
    0.25
  )
})

test_that(".calculate_imported_feed_share reports no feed at all as NA", {
  feed_import_by_province <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total, ~LU_share, ~Feed_import_MgN,
    2000,  "Lugo",         0,         0,         0
  )
  domestic_feed_by_province <- tibble::tribble(
    ~Year, ~Province_name, ~Domestic_feed_MgN,
    2000,  "Lugo",         0
  )

  out <- whep:::.calculate_imported_feed_share(
    feed_import_by_province,
    domestic_feed_by_province
  )

  # 0 / 0 would be NaN, which compares FALSE against every threshold without
  # saying so. It is turned into NA instead.
  expect_true(is.na(out$Imported_feed_share))
  expect_false(is.nan(out$Imported_feed_share))
})

# .grafs_prod_destiny_legacy --------------------------------------------------

test_that(".grafs_prod_destiny_legacy maps to the legacy vocabulary", {
  out <- whep:::.grafs_prod_destiny_legacy(julia_prov_destiny_fixture())

  expect_setequal(
    out$Destiny,
    c("Food", "Feed", "Export", "Import")
  )
  # The two irrigation categories of Wheat collapse into one Food row.
  expect_equal(
    out |>
      dplyr::filter(Item == "Wheat", Destiny == "Food") |>
      dplyr::pull(MgN),
    15
  )
  # Ruminant and monogastric feed become one "Feed" row.
  expect_equal(
    out |> dplyr::filter(Item == "Barley") |> dplyr::pull(MgN),
    10
  )
  expect_equal(
    out |> dplyr::filter(Item == "Grassland") |> dplyr::pull(Box),
    "Semi_natural_agroecosystems"
  )
})

test_that(".grafs_prod_destiny_legacy folds population_food_inedible into Food", {
  # population_food_inedible is the remainder .split_food_inedible_loss()
  # (n_prov_destiny.R) split out of population_food; the legacy vocabulary
  # predates that split and must see the same undivided "Food" total, not a
  # row silently dropped by the names(legacy_destiny) filter.
  flows <- tibble::tribble(
    ~item, ~box, ~origin, ~destiny,
    "Wheat", "Cropland", "Cropland", "population_food",
    "Wheat", "Cropland", "Cropland", "population_food_inedible"
  ) |>
    dplyr::mutate(
      mg_n = c(80, 20),
      year = 2000,
      province_name = "Lugo",
      irrig_cat = "rainfed"
    )

  out <- whep:::.grafs_prod_destiny_legacy(flows)

  expect_equal(unique(out$Destiny), "Food")
  expect_equal(sum(out$MgN), 100)
})

test_that(".grafs_prod_destiny_legacy drops soil inputs, repeats imports", {
  out <- whep:::.grafs_prod_destiny_legacy(julia_prov_destiny_fixture())

  # The Synthetic -> Cropland soil-input row (99 MgN) was never in the legacy
  # file, so it must not appear under any destiny.
  expect_equal(sum(out$MgN), 15 + 10 + 4 + 6 + 8 + 6)
  expect_false(any(out$MgN == 99))

  # Imported flows are emitted twice, once under their real destiny and once
  # as "Import", which is the legacy convention downstream code inverts by
  # subtracting the import rows from the sum of the use rows.
  imports <- out |> dplyr::filter(Destiny == "Import")
  expect_equal(imports$Item, "Soy")
  expect_equal(imports$MgN, 6)
  expect_equal(
    out |> dplyr::filter(Item == "Soy", Destiny == "Feed") |> dplyr::pull(MgN),
    6
  )
})

# .assign_decision_tree -------------------------------------------------------

test_that(".assign_decision_tree reaches every typology branch", {
  skip_if_not_installed("sf")
  skip_if_not_installed("ggplot2")

  # One province per branch of the tree, plus a province whose density is
  # unknown so the fall-through NA is exercised too.
  indicators <- tibble::tribble(
    ~Province_name, ~Livestock_density, ~Productivity_kgN_ha,
    "SpecCrop",     0.1,                90,
    "ExtCrop",      0.1,                40,
    "ExtMixed",     1.0,                50,
    "IntMixed",     1.0,                50,
    "SpecLivest",   1.0,                50,
    "Unknown",      NA,                 50
  ) |>
    dplyr::mutate(
      Year = 1980,
      Semi_nat_share = c(0, 0, 0.8, 0.2, 0.2, 0.2),
      Imported_feed_share = c(0, 0, 0.1, 0.1, 0.9, 0.1)
    )

  density <- indicators |>
    dplyr::select(Year, Province_name, Livestock_density) |>
    dplyr::mutate(LU_total = 1, Area_ha = 1)
  productivity <- indicators |>
    dplyr::select(Year, Province_name, Productivity_kgN_ha)
  semi_nat <- indicators |>
    dplyr::select(Year, Province_name, Semi_nat_share)
  imported <- indicators |>
    dplyr::select(Year, Province_name, Imported_feed_share)

  provinces <- sf::st_sf(
    name = indicators$Province_name,
    geometry = sf::st_sfc(lapply(
      seq_len(nrow(indicators)),
      function(i) sf::st_point(c(i, i))
    ))
  )

  out <- whep:::.assign_decision_tree(
    density,
    productivity,
    semi_nat,
    imported,
    sf_provinces = provinces,
    year = 1980
  )

  expect_equal(
    out$Typologies |> dplyr::arrange(Province_name) |> dplyr::pull(Typologie),
    c(
      "Extensive cropping system",
      "Extensive mixed crop-livestock system",
      "Intensive mixed crop-livestock system",
      "Specialized cropping system",
      "Specialized livestock-farming system",
      NA
    )
  )
  expect_s3_class(out$Typologies_map, "ggplot")
})

test_that(".assign_decision_tree filters the map year but keeps the series", {
  skip_if_not_installed("sf")
  skip_if_not_installed("ggplot2")

  indicators <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_density, ~Productivity_kgN_ha,
    1980,  "Lugo",         0.1,                90,
    2000,  "Lugo",         1.0,                50
  ) |>
    dplyr::mutate(Semi_nat_share = c(0, 0.8), Imported_feed_share = c(0, 0.1))

  provinces <- sf::st_sf(
    name = "Lugo",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  )

  out <- whep:::.assign_decision_tree(
    indicators |> dplyr::select(Year, Province_name, Livestock_density),
    indicators |> dplyr::select(Year, Province_name, Productivity_kgN_ha),
    indicators |> dplyr::select(Year, Province_name, Semi_nat_share),
    indicators |> dplyr::select(Year, Province_name, Imported_feed_share),
    sf_provinces = provinces,
    year = 1980
  )

  expect_equal(nrow(out$Typologies), 1)
  expect_equal(out$Typologies$Typologie, "Specialized cropping system")
  # The all-years table is not filtered, and the same province changes class
  # between the two years.
  expect_equal(out$Typologies_all_years$Year, c(1980, 2000))
  expect_equal(
    out$Typologies_all_years$Typologie,
    c(
      "Specialized cropping system",
      "Extensive mixed crop-livestock system"
    )
  )
})

# Edge cases, data.table immutability & provenance ----------------------------

test_that("Julia helpers handle empty inputs and NA keys cleanly", {
  empty_flows <- julia_prov_destiny_fixture()[0L, ]
  leg_empty <- whep:::.grafs_prod_destiny_legacy(empty_flows)
  expect_s3_class(leg_empty, "tbl_df")
  expect_equal(nrow(leg_empty), 0L)
  expect_named(
    leg_empty,
    c("Year", "Province_name", "Item", "Box", "Destiny", "MgN")
  )

  na_flows <- julia_legacy_feed_fixture() |>
    dplyr::bind_rows(tibble::tibble(
      Province_name = NA_character_,
      Box = "Cropland",
      Destiny = "Feed",
      MgN = 12,
      Year = NA_real_
    ))
  sn_out <- whep:::.calculate_semi_nat_feed_share(na_flows)
  expect_true(anyNA(sn_out$Province_name))
  expect_equal(sn_out$Total_feed_MgN[is.na(sn_out$Province_name)], 12)
  expect_equal(sn_out$Semi_nat_share[is.na(sn_out$Province_name)], 0)

  empty_lu <- tibble::tibble(
    Year = numeric(0L),
    Province_name = character(0L),
    Livestock_cat = character(0L),
    Stock_Number = numeric(0L)
  )
  coefs <- tibble::tibble(
    Livestock_cat = "Sheep",
    Animal_class = "Small_rum",
    LU_head = 0.1
  )
  lu_empty <- whep:::.calculate_lu_totals(empty_lu, coefs)
  expect_equal(nrow(lu_empty), 0L)
  expect_named(
    lu_empty,
    c(
      "Year",
      "Province_name",
      "Livestock_cat",
      "Animal_class",
      "Stock_Number",
      "LU_head",
      "LU_total"
    )
  )
})

test_that("Julia helpers preserve caller data.table immutability and provenance", {
  dt_in <- data.table::as.data.table(julia_prov_destiny_fixture())
  snap <- serialize(dt_in, NULL)

  leg <- whep:::.grafs_prod_destiny_legacy(dt_in)
  expect_identical(serialize(dt_in, NULL), snap)
  expect_null(attr(leg, ".internal.selfref"))

  leg_snap <- serialize(leg, NULL)
  data.table::setorderv(dt_in, c("item", "mg_n"), c(-1L, -1L))
  expect_identical(serialize(leg, NULL), leg_snap)

  # Restricted provenance propagates through the helper chain.
  restr_flows <- whep::whep_carry_access(
    julia_prov_destiny_fixture() |> dplyr::mutate(data_access = "restricted")
  )
  leg_r <- whep:::.grafs_prod_destiny_legacy(restr_flows)
  expect_equal(whep::whep_data_access(leg_r), "restricted")

  sn_r <- whep:::.calculate_semi_nat_feed_share(leg_r)
  expect_equal(whep::whep_data_access(sn_r), "restricted")
})

# Boundary thresholds & partition completeness in .assign_decision_tree -------

testthat::test_that(".assign_decision_tree enforces exact boundaries & NAs", {
  valid_typs <- c(
    "Specialized cropping system",
    "Extensive cropping system",
    "Extensive mixed crop-livestock system",
    "Intensive mixed crop-livestock system",
    "Specialized livestock-farming system"
  )

  # Exact threshold boundaries: ld = 0.4, prod = 60, sn = 0.6, imp = 0.5
  # plus NA in required vs unused branches
  ind <- tibble::tribble(
    ~Province_name, ~Livestock_density, ~Productivity_kgN_ha, ~Semi_nat_share, ~Imported_feed_share,
    "ld_lt_p_gt",   0.3999,             60.001,               NA_real_,        NA_real_,
    "ld_lt_p_eq",   0.3999,             60.0,                 NA_real_,        NA_real_,
    "ld_lt_p_na",   0.3999,             NA_real_,             0.2,             0.1,
    "ld_eq_sn_gt",  0.4,                NA_real_,             0.6001,          NA_real_,
    "ld_eq_sn_eq",  0.4,                NA_real_,             0.6,             0.4999,
    "ld_eq_imp_eq", 0.4,                NA_real_,             0.6,             0.5,
    "ld_ge_sn_na",  0.8,                80,                   NA_real_,        0.1,
    "ld_ge_imp_na", 0.8,                80,                   0.3,             NA_real_
  ) |>
    dplyr::mutate(Year = 1980)

  out <- whep:::.assign_decision_tree(
    dplyr::select(ind, Year, Province_name, Livestock_density),
    dplyr::select(ind, Year, Province_name, Productivity_kgN_ha),
    dplyr::select(ind, Year, Province_name, Semi_nat_share),
    dplyr::select(ind, Year, Province_name, Imported_feed_share),
    sf_provinces = NULL,
    year = 1980
  )

  testthat::expect_null(out$Typologies_map)
  got <- stats::setNames(out$Typologies$Typologie, out$Typologies$Province_name)
  testthat::expect_identical(
    got[["ld_lt_p_gt"]],
    "Specialized cropping system"
  )
  testthat::expect_identical(got[["ld_lt_p_eq"]], "Extensive cropping system")
  testthat::expect_true(is.na(got[["ld_lt_p_na"]]))
  testthat::expect_identical(
    got[["ld_eq_sn_gt"]],
    "Extensive mixed crop-livestock system"
  )
  testthat::expect_identical(
    got[["ld_eq_sn_eq"]],
    "Intensive mixed crop-livestock system"
  )
  testthat::expect_identical(
    got[["ld_eq_imp_eq"]],
    "Specialized livestock-farming system"
  )
  testthat::expect_true(is.na(got[["ld_ge_sn_na"]]))
  testthat::expect_true(is.na(got[["ld_ge_imp_na"]]))

  # Dense finite grid: every finite tuple maps to exactly one valid category
  grid <- tidyr::expand_grid(
    Livestock_density = c(0, 0.39, 0.4, 1.5),
    Productivity_kgN_ha = c(0, 60, 60.1),
    Semi_nat_share = c(0, 0.6, 0.61),
    Imported_feed_share = c(0, 0.49, 0.5, 1.0)
  ) |>
    dplyr::mutate(
      Year = 1980,
      Province_name = paste0("P", seq_len(dplyr::n()))
    )
  out_g <- whep:::.assign_decision_tree(
    dplyr::select(grid, Year, Province_name, Livestock_density),
    dplyr::select(grid, Year, Province_name, Productivity_kgN_ha),
    dplyr::select(grid, Year, Province_name, Semi_nat_share),
    dplyr::select(grid, Year, Province_name, Imported_feed_share),
    sf_provinces = NULL,
    year = 1980
  )
  testthat::expect_equal(nrow(out_g$Typologies), nrow(grid))
  testthat::expect_false(anyNA(out_g$Typologies$Typologie))
  testthat::expect_true(all(out_g$Typologies$Typologie %in% valid_typs))
  testthat::expect_setequal(unique(out_g$Typologies$Typologie), valid_typs)

  # Absent year yields 0-row Typologies while Typologies_all_years keeps all
  out_miss_yr <- whep:::.assign_decision_tree(
    dplyr::select(ind, Year, Province_name, Livestock_density),
    dplyr::select(ind, Year, Province_name, Productivity_kgN_ha),
    dplyr::select(ind, Year, Province_name, Semi_nat_share),
    dplyr::select(ind, Year, Province_name, Imported_feed_share),
    sf_provinces = NULL,
    year = 1999
  )
  testthat::expect_equal(nrow(out_miss_yr$Typologies), 0L)
  testthat::expect_equal(nrow(out_miss_yr$Typologies_all_years), nrow(ind))

  # 0-row inputs succeed cleanly
  ind0 <- ind[0L, ]
  out0 <- whep:::.assign_decision_tree(
    dplyr::select(ind0, Year, Province_name, Livestock_density),
    dplyr::select(ind0, Year, Province_name, Productivity_kgN_ha),
    dplyr::select(ind0, Year, Province_name, Semi_nat_share),
    dplyr::select(ind0, Year, Province_name, Imported_feed_share),
    sf_provinces = NULL,
    year = 1980
  )
  testthat::expect_equal(nrow(out0$Typologies), 0L)
  testthat::expect_equal(nrow(out0$Typologies_all_years), 0L)

  # LHS restricted provenance propagates to Typologies & Typologies_all_years
  ld_r <- whep::whep_carry_access(
    dplyr::select(ind, Year, Province_name, Livestock_density) |>
      dplyr::mutate(data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  out_r <- whep:::.assign_decision_tree(
    ld_r,
    dplyr::select(ind, Year, Province_name, Productivity_kgN_ha),
    dplyr::select(ind, Year, Province_name, Semi_nat_share),
    dplyr::select(ind, Year, Province_name, Imported_feed_share),
    sf_provinces = NULL,
    year = 1980
  )
  testthat::expect_identical(
    whep::whep_data_access(out_r$Typologies),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(out_r$Typologies_all_years),
    "restricted"
  )
})

# .clean_spain_provinces ------------------------------------------------------

testthat::test_that(".clean_spain_provinces normalizes names & drops islands", {
  prov_in <- tibble::tibble(
    NAME_1 = c(
      "La Rioja",
      "Álava",
      "Lérida",
      "Castellón",
      "La Coruña",
      "Orense",
      "Gerona",
      "Jaén",
      "Las Palmas",
      "Tenerife",
      "Illes Balears"
    )
  )

  kept <- whep:::.clean_spain_provinces(
    prov_in,
    out_col = "clean_nm",
    drop_balears = FALSE
  )
  testthat::expect_equal(
    kept$clean_nm,
    c(
      "Rioja",
      "Araba",
      "Lleida",
      "Castello",
      "A_Coruna",
      "Ourense",
      "Girona",
      "Jaen",
      "Illes_Balears"
    )
  )
  testthat::expect_false(any(c("Las_Palmas", "Tenerife") %in% kept$clean_nm))

  dropped <- whep:::.clean_spain_provinces(
    prov_in,
    out_col = "clean_nm",
    drop_balears = TRUE
  )
  testthat::expect_false("Illes_Balears" %in% dropped$clean_nm)
  testthat::expect_equal(nrow(dropped), 8L)

  # Column detection priority: NAME_1 > name > NAME > province, plus 0-row
  alt_in <- tibble::tibble(province = c("Álava", "Lugo"))
  alt_out <- whep:::.clean_spain_provinces(alt_in)
  testthat::expect_equal(alt_out$name_clean, c("Araba", "Lugo"))

  emp_out <- whep:::.clean_spain_provinces(tibble::tibble(name = character(0)))
  testthat::expect_equal(nrow(emp_out), 0L)
  testthat::expect_true("name_clean" %in% names(emp_out))
})

# Conservation, 0-row, duplicate-key & provenance across Julia helpers --------

testthat::test_that("Julia helpers satisfy conservation, 0-row & access", {
  # .grafs_prod_destiny_legacy: net domestic production identity across all
  # 6 mapped destinies + Outside imports; soil-only -> 0-row; missing col -> err
  flows <- tibble::tribble(
    ~item,    ~box,                          ~origin,    ~destiny,                  ~mg_n,
    "Wheat",  "Cropland",                    "Cropland", "population_food",         40,
    "Wheat",  "Cropland",                    "Cropland", "population_food_inedible", 10,
    "Flax",   "Cropland",                    "Cropland", "population_other_uses",   5,
    "Barley", "Cropland",                    "Cropland", "livestock_rum",           15,
    "Barley", "Cropland",                    "Cropland", "livestock_mono",          5,
    "Olives", "Cropland",                    "Cropland", "export",                  12,
    "Soy",    "Cropland",                    "Outside",  "livestock_mono",          20,
    "N_in",   "Cropland",                    "Outside",  "Cropland",                99
  ) |>
    dplyr::mutate(year = 2000, province_name = "Lugo", irrig_cat = "Rainfed")

  leg <- whep:::.grafs_prod_destiny_legacy(flows)
  net_use <- sum(leg$MgN[leg$Destiny != "Import"]) -
    sum(leg$MgN[leg$Destiny == "Import"])
  dom_expected <- 40 + 10 + 5 + 15 + 5 + 12
  testthat::expect_equal(net_use, dom_expected, tolerance = 1e-12)
  testthat::expect_true("Other_uses" %in% leg$Destiny)

  # No-Outside branch & soil-only 0-row branch & missing-column error
  dom_only <- flows[flows$origin != "Outside", ]
  leg_dom <- whep:::.grafs_prod_destiny_legacy(dom_only)
  testthat::expect_false("Import" %in% leg_dom$Destiny)
  testthat::expect_equal(sum(leg_dom$MgN), dom_expected)

  soil_only <- flows[flows$destiny == "Cropland", ]
  testthat::expect_equal(nrow(whep:::.grafs_prod_destiny_legacy(soil_only)), 0L)
  testthat::expect_error(
    whep:::.grafs_prod_destiny_legacy(tibble::tibble(year = 2000))
  )

  # .calculate_lu_totals deduplicates identical product rows and handles
  # both unique and duplicated Livestock_cat coefficient tables
  ls_dup <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Stock_Number, ~Product,
    2000,  "Lugo",         "Dairy_cattle", 100,           "Milk",
    2000,  "Lugo",         "Dairy_cattle", 100,           "Meat",
    2000,  "Lugo",         "Sheep",        200,           "Wool"
  )
  coefs_uniq <- tibble::tribble(
    ~Livestock_cat, ~Animal_class, ~LU_head,
    "Dairy_cattle", "Cattle",      1.0,
    "Sheep",        "Small_rum",   0.1
  )
  lu_u <- whep:::.calculate_lu_totals(ls_dup, coefs_uniq)
  testthat::expect_equal(nrow(lu_u), 2L)
  testthat::expect_equal(sum(lu_u$LU_total), 120)

  coefs_dup <- dplyr::bind_rows(
    coefs_uniq,
    tibble::tibble(
      Livestock_cat = "Sheep",
      Animal_class = "Small_rum_alt",
      LU_head = 0.2
    )
  )
  lu_d <- whep:::.calculate_lu_totals(ls_dup, coefs_dup)
  testthat::expect_equal(nrow(lu_d), 3L)

  # Multi-year .calculate_feed_import_share conserves LU_share == 1 & national
  # imports per year; missing feed year leaves NA without dropping LU rows
  feed_my <- tibble::tribble(
    ~Year, ~Element, ~Destiny, ~Value_destiny,
    2000,  "Import", "Feed",   1000,
    2001,  "Import", "Feed",   400
  )
  lu_my <- tibble::tribble(
    ~Year, ~Province_name, ~LU_total,
    2000,  "Lugo",         300,
    2000,  "Soria",        100,
    2001,  "Lugo",         50,
    2001,  "Soria",        150,
    2002,  "Lugo",         80
  )
  fi_out <- whep:::.calculate_feed_import_share(feed_my, lu_my)
  testthat::expect_equal(nrow(fi_out), 5L)
  testthat::expect_equal(sum(fi_out$LU_share[fi_out$Year == 2000]), 1)
  testthat::expect_equal(sum(fi_out$Feed_import_MgN[fi_out$Year == 2000]), 1000)
  testthat::expect_equal(sum(fi_out$LU_share[fi_out$Year == 2001]), 1)
  testthat::expect_equal(sum(fi_out$Feed_import_MgN[fi_out$Year == 2001]), 400)
  testthat::expect_true(is.na(fi_out$Feed_import_MgN[fi_out$Year == 2002]))

  # .calculate_imported_feed_share int/double Year join & Total_feed identity
  imp_int <- tibble::tibble(
    Year = 2000L,
    Province_name = "Lugo",
    LU_total = 300,
    Feed_import_MgN = 750
  )
  dom_dbl <- tibble::tibble(
    Year = 2000,
    Province_name = "Lugo",
    Domestic_feed_MgN = 250
  )
  ifs <- whep:::.calculate_imported_feed_share(imp_int, dom_dbl)
  testthat::expect_equal(
    ifs$Total_feed_MgN,
    ifs$Domestic_feed_MgN + ifs$Feed_import_MgN
  )
  testthat::expect_equal(ifs$Imported_feed_share, 0.75)

  # 0-row contracts across every remaining Julia helper
  testthat::expect_equal(
    nrow(whep:::.calculate_livestock_density(
      tibble::tibble(
        Year = numeric(0),
        Province_name = character(0),
        LU_total = numeric(0)
      ),
      tibble::tibble(
        Year = numeric(0),
        Province_name = character(0),
        Area_ha = numeric(0)
      )
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep:::.aggregate_crop_productivity(
      tibble::tibble(
        Year = numeric(0),
        Province_name = character(0),
        LandUse = character(0),
        Prod_MgN = numeric(0),
        Area_ygpit_ha = numeric(0)
      )
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep:::.calculate_semi_nat_feed_share(
      tibble::tibble(
        Year = numeric(0),
        Province_name = character(0),
        Box = character(0),
        Destiny = character(0),
        MgN = numeric(0)
      )
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep:::.calculate_feed_domest_supply(
      tibble::tibble(
        Year = numeric(0),
        Province_name = character(0),
        Destiny = character(0),
        MgN = numeric(0)
      ),
      tibble::tibble(
        Year = numeric(0),
        Province_name = character(0),
        LU_total = numeric(0)
      )
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep:::.calculate_feed_import_share(feed_my[0L, ], lu_my[0L, ])),
    0L
  )
  testthat::expect_equal(
    nrow(whep:::.calculate_imported_feed_share(imp_int[0L, ], dom_dbl[0L, ])),
    0L
  )

  # Restricted provenance propagates from RHS as well as LHS on binary helpers
  mk_r <- function(x) {
    whep::whep_carry_access(dplyr::mutate(x, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  area_tbl <- tibble::tibble(Year = 2000, Province_name = "Lugo", Area_ha = 500)
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.calculate_livestock_density(lu_my[1L, ], mk_r(area_tbl))
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.calculate_imported_feed_share(imp_int, mk_r(dom_dbl))
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.calculate_feed_import_share(feed_my, mk_r(lu_my))
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.calculate_lu_totals(ls_dup, mk_r(coefs_uniq))
    ),
    "restricted"
  )
})

# Exported create_typologies_grafs_spain() offline & mocked tests -------------

testthat::test_that("create_typologies_grafs_spain(example = TRUE) contract", {
  ex <- whep::create_typologies_grafs_spain(example = TRUE)
  testthat::expect_s3_class(ex, "tbl_df")
  testthat::expect_gt(nrow(ex), 0L)
  testthat::expect_named(ex, c("Province_name", "Typologie"))
  valid_typs <- c(
    "Specialized cropping system",
    "Extensive cropping system",
    "Extensive mixed crop-livestock system",
    "Intensive mixed crop-livestock system",
    "Specialized livestock-farming system"
  )
  testthat::expect_true(all(ex$Typologie %in% valid_typs))
  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_vals_in_set(ex, "Typologie", valid_typs)
  }
})

testthat::test_that("create_typologies_grafs_spain runs offline with mocks", {
  # Includes accented "Álava" to verify Latin-ASCII transliteration and covers
  # multiple years to verify map_year filtering
  mock_ls <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Stock_Number, ~Product,
    1980,  "Álava",        "Dairy_cattle", 600,           "Milk",
    1980,  "Álava",        "Dairy_cattle", 600,           "Meat",
    1980,  "Lugo",         "Dairy_cattle", 200,           "Milk",
    1990,  "Lugo",         "Dairy_cattle", 500,           "Milk"
  )
  mock_lu <- tibble::tribble(
    ~Livestock_cat, ~Animal_class, ~LU_head,
    "Dairy_cattle", "Cattle",      1.0
  )
  mock_npp <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse,   ~Prod_MgN, ~Area_ygpit_ha,
    1980,  "Alava",        "Cropland", 20,        200,
    1980,  "Lugo",         "Cropland", 80,        1000,
    1990,  "Lugo",         "Cropland", 40,        1000
  )
  mock_dest <- tibble::tribble(
    ~province_name, ~year, ~item,       ~irrig_cat, ~box,                          ~origin,    ~destiny,          ~mg_n,
    "Alava",        1980,  "Barley",    "Rainfed",  "Cropland",                    "Cropland", "livestock_rum",   20,
    "Alava",        1980,  "Grassland", "Rainfed",  "semi_natural_agroecosystems", "semi_nat", "livestock_rum",   5,
    "Lugo",         1980,  "Barley",    "Rainfed",  "Cropland",                    "Cropland", "livestock_rum",   10,
    "Lugo",         1980,  "Grassland", "Rainfed",  "semi_natural_agroecosystems", "semi_nat", "livestock_rum",   30,
    "Lugo",         1990,  "Grassland", "Rainfed",  "semi_natural_agroecosystems", "semi_nat", "livestock_rum",   40
  )
  mock_pie <- tibble::tribble(
    ~Year, ~Element, ~Destiny, ~Value_destiny,
    1980,  "Import", "Feed",   200,
    1990,  "Import", "Feed",   10
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      switch(
        alias,
        livestock_prod_ygps = mock_ls,
        livestock_units = mock_lu,
        npp_ygpit = mock_npp,
        pie_full_destinies_fm = mock_pie,
        stop("unexpected alias: ", alias)
      )
    },
    create_n_prov_destiny = function(...) mock_dest,
    .package = "whep"
  )

  res80 <- whep::create_typologies_grafs_spain(
    make_map = FALSE,
    map_year = 1980
  )
  testthat::expect_s3_class(res80, "tbl_df")
  testthat::expect_named(res80, c("Province_name", "Typologie"))
  testthat::expect_equal(nrow(res80), 2L)
  got80 <- stats::setNames(res80$Typologie, res80$Province_name)
  testthat::expect_identical(
    got80[["Alava"]],
    "Specialized livestock-farming system"
  )
  testthat::expect_identical(got80[["Lugo"]], "Specialized cropping system")
  testthat::expect_null(attr(res80, ".internal.selfref"))

  # Selecting map_year = 1990 returns only 1990's classification
  res90 <- whep::create_typologies_grafs_spain(
    make_map = FALSE,
    map_year = 1990
  )
  testthat::expect_equal(nrow(res90), 1L)
  testthat::expect_identical(res90$Province_name, "Lugo")
  testthat::expect_identical(
    res90$Typologie,
    "Extensive mixed crop-livestock system"
  )

  # Restricted provenance on npp_ygpit propagates end-to-end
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
        npp_ygpit = npp_r,
        pie_full_destinies_fm = mock_pie,
        stop("unexpected alias: ", alias)
      )
    },
    .package = "whep"
  )
  res_r <- whep::create_typologies_grafs_spain(
    make_map = FALSE,
    map_year = 1980
  )
  testthat::expect_identical(whep::whep_data_access(res_r), "restricted")

  # All-0-row inputs return a typed 0-row tibble cleanly
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      switch(
        alias,
        livestock_prod_ygps = mock_ls[0L, ],
        livestock_units = mock_lu,
        npp_ygpit = mock_npp[0L, ],
        pie_full_destinies_fm = mock_pie[0L, ],
        stop("unexpected alias: ", alias)
      )
    },
    create_n_prov_destiny = function(...) mock_dest[0L, ],
    .package = "whep"
  )
  res0 <- whep::create_typologies_grafs_spain(make_map = FALSE, map_year = 1980)
  testthat::expect_equal(nrow(res0), 0L)
  testthat::expect_named(res0, c("Province_name", "Typologie"))

  # make_map = TRUE works offline with mocked sf polygons
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_not_installed("ggplot2")
  sf_mock <- sf::st_sf(
    NAME_1 = c("Álava", "Lugo", "Las Palmas"),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      sf::st_point(c(2, 2))
    )
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      switch(
        alias,
        livestock_prod_ygps = mock_ls,
        livestock_units = mock_lu,
        npp_ygpit = mock_npp,
        pie_full_destinies_fm = mock_pie,
        stop("unexpected alias: ", alias)
      )
    },
    create_n_prov_destiny = function(...) mock_dest,
    .provinces_shapefile = function(path = NULL) "mock.shp",
    .read_spain_provinces = function(path) sf_mock,
    .package = "whep"
  )
  res_map <- whep::create_typologies_grafs_spain(
    make_map = TRUE,
    map_year = 1980
  )
  testthat::expect_equal(nrow(res_map), 2L)
})

# Regression tests for TU-1, TU-2, TU-3, TU-4 ---------------------------------

testthat::test_that("TU-1: .assign_decision_tree carries RHS restricted access", {
  mk_r <- function(x) {
    whep::whep_carry_access(dplyr::mutate(x, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  ld <- tibble::tibble(
    Year = 1980,
    Province_name = "Lugo",
    Livestock_density = 0.5
  )
  pr <- tibble::tibble(
    Year = 1980,
    Province_name = "Lugo",
    Productivity_kgN_ha = 80
  )
  sn <- tibble::tibble(
    Year = 1980,
    Province_name = "Lugo",
    Semi_nat_share = 0.7
  )
  im <- tibble::tibble(
    Year = 1980,
    Province_name = "Lugo",
    Imported_feed_share = 0.2
  )

  # Unmarked inputs remain unknown
  out_pub <- whep:::.assign_decision_tree(ld, pr, sn, im, year = 1980)
  testthat::expect_identical(
    whep::whep_data_access(out_pub$Typologies),
    "unknown"
  )
  testthat::expect_identical(
    whep::whep_data_access(out_pub$Typologies_all_years),
    "unknown"
  )

  # Each RHS table independently propagates "restricted" to both outputs
  cases <- list(
    prod = list(ld, mk_r(pr), sn, im),
    semi = list(ld, pr, mk_r(sn), im),
    imp = list(ld, pr, sn, mk_r(im))
  )
  for (args in cases) {
    res <- whep:::.assign_decision_tree(
      args[[1L]],
      args[[2L]],
      args[[3L]],
      args[[4L]],
      sf_provinces = NULL,
      year = 1980
    )
    testthat::expect_identical(
      whep::whep_data_access(res$Typologies),
      "restricted"
    )
    testthat::expect_identical(
      whep::whep_data_access(res$Typologies_all_years),
      "restricted"
    )
  }
})

testthat::test_that("TU-2: zero denominators return NA_real_ and prevent misclassification", {
  # .calculate_livestock_density: Area_ha == 0 -> NA_real_, not Inf/NaN
  ld_tbl <- whep:::.calculate_livestock_density(
    tibble::tribble(
      ~Year, ~Province_name, ~LU_total,
      1980,  "ZeroPos",      10,
      1980,  "ZeroZero",     0,
      1980,  "Valid",        25
    ),
    tibble::tribble(
      ~Year, ~Province_name, ~Area_ha,
      1980,  "ZeroPos",      0,
      1980,  "ZeroZero",     0,
      1980,  "Valid",        50
    )
  )
  ld_map <- stats::setNames(ld_tbl$Livestock_density, ld_tbl$Province_name)
  testthat::expect_true(is.na(ld_map[["ZeroPos"]]))
  testthat::expect_false(is.nan(ld_map[["ZeroPos"]]))
  testthat::expect_true(is.na(ld_map[["ZeroZero"]]))
  testthat::expect_false(is.nan(ld_map[["ZeroZero"]]))
  testthat::expect_equal(ld_map[["Valid"]], 0.5)

  # Crop productivity returns NA_real_ when cropland area is zero
  pr_tbl <- whep:::.aggregate_crop_productivity(
    tibble::tribble(
      ~Year, ~Province_name, ~LandUse,   ~Prod_MgN, ~Area_ygpit_ha,
      1980,  "ZeroPos",      "Cropland", 10,        0,
      1980,  "ZeroZero",     "Cropland", 0,         0,
      1980,  "Valid",        "Cropland", 3,         50
    )
  )
  pr_map <- stats::setNames(pr_tbl$Productivity_kgN_ha, pr_tbl$Province_name)
  testthat::expect_true(is.na(pr_map[["ZeroPos"]]))
  testthat::expect_false(is.nan(pr_map[["ZeroPos"]]))
  testthat::expect_true(is.na(pr_map[["ZeroZero"]]))
  testthat::expect_false(is.nan(pr_map[["ZeroZero"]]))
  testthat::expect_equal(pr_map[["Valid"]], 60)

  # Semi-natural feed share returns NA_real_ when total feed is zero
  sn_tbl <- whep:::.calculate_semi_nat_feed_share(
    tibble::tribble(
      ~Year, ~Province_name, ~Box,                          ~Destiny, ~MgN,
      1980,  "ZeroZero",     "Semi_natural_agroecosystems", "Feed",   0,
      1980,  "ZeroCancel",   "Semi_natural_agroecosystems", "Feed",   10,
      1980,  "ZeroCancel",   "Cropland",                    "Feed",   -10,
      1980,  "Valid",        "Semi_natural_agroecosystems", "Feed",   30,
      1980,  "Valid",        "Cropland",                    "Feed",   20
    )
  )
  sn_map <- stats::setNames(sn_tbl$Semi_nat_share, sn_tbl$Province_name)
  testthat::expect_true(is.na(sn_map[["ZeroZero"]]))
  testthat::expect_false(is.nan(sn_map[["ZeroZero"]]))
  testthat::expect_true(is.na(sn_map[["ZeroCancel"]]))
  testthat::expect_false(is.nan(sn_map[["ZeroCancel"]]))
  testthat::expect_equal(sn_map[["Valid"]], 0.6)

  # .calculate_feed_import_share: national sum(LU_total) == 0 -> NA_real_
  fi_tbl <- whep:::.calculate_feed_import_share(
    tibble::tribble(
      ~Year, ~Element, ~Destiny, ~Value_destiny,
      1980,  "Import", "Feed",   100,
      1981,  "Import", "Feed",   200
    ),
    tibble::tribble(
      ~Year, ~Province_name, ~LU_total,
      1980,  "ZeroAll",      0,
      1981,  "Valid",        40
    )
  )
  r80 <- fi_tbl[fi_tbl$Year == 1980, ]
  testthat::expect_true(is.na(r80$LU_share))
  testthat::expect_false(is.nan(r80$LU_share))
  testthat::expect_true(is.na(r80$Feed_import_MgN))
  testthat::expect_false(is.nan(r80$Feed_import_MgN))
  r81 <- fi_tbl[fi_tbl$Year == 1981, ]
  testthat::expect_equal(r81$LU_share, 1)
  testthat::expect_equal(r81$Feed_import_MgN, 200)

  # .calculate_imported_feed_share: cancelling zero denominator -> NA_real_
  ifs_zero <- whep:::.calculate_imported_feed_share(
    tibble::tibble(
      Year = 1980,
      Province_name = "Cancel",
      LU_total = 10,
      Feed_import_MgN = 10
    ),
    tibble::tibble(
      Year = 1980,
      Province_name = "Cancel",
      Domestic_feed_MgN = -10
    )
  )
  testthat::expect_true(is.na(ifs_zero$Imported_feed_share))
  testthat::expect_false(is.nan(ifs_zero$Imported_feed_share))

  # Downstream decision tree does NOT misclassify zero-area provinces via Inf
  tree_zero_ld <- whep:::.assign_decision_tree(
    ld_tbl[ld_tbl$Province_name == "ZeroPos", ],
    tibble::tibble(
      Year = 1980,
      Province_name = "ZeroPos",
      Productivity_kgN_ha = 80
    ),
    tibble::tibble(
      Year = 1980,
      Province_name = "ZeroPos",
      Semi_nat_share = 0.8
    ),
    tibble::tibble(
      Year = 1980,
      Province_name = "ZeroPos",
      Imported_feed_share = 0.1
    ),
    year = 1980
  )
  testthat::expect_true(is.na(tree_zero_ld$Typologies$Typologie))

  tree_zero_pr <- whep:::.assign_decision_tree(
    tibble::tibble(
      Year = 1980,
      Province_name = "ZeroPos",
      Livestock_density = 0.2
    ),
    pr_tbl[pr_tbl$Province_name == "ZeroPos", ],
    tibble::tibble(
      Year = 1980,
      Province_name = "ZeroPos",
      Semi_nat_share = 0.2
    ),
    tibble::tibble(
      Year = 1980,
      Province_name = "ZeroPos",
      Imported_feed_share = 0.1
    ),
    year = 1980
  )
  testthat::expect_true(is.na(tree_zero_pr$Typologies$Typologie))
})

testthat::test_that("TU-3: .typo_dt_left_join keeps inputs immutable & schema consistent", {
  # Caller x_dt and y_dt must not be mutated when numeric key types differ
  x_int <- data.table::data.table(
    Year = 2000L,
    Province_name = "Lugo",
    shared = 1,
    x_val = 10
  )
  y_dbl <- data.table::data.table(
    Province_name = "Lugo",
    y_val = 20,
    shared = 2,
    Year = 2000
  )
  snap_x <- serialize(x_int, NULL)
  snap_y <- serialize(y_dbl, NULL)

  j_uniq <- whep:::.typo_dt_left_join(x_int, y_dbl, c("Year", "Province_name"))
  testthat::expect_identical(serialize(x_int, NULL), snap_x)
  testthat::expect_identical(serialize(y_dbl, NULL), snap_y)
  testthat::expect_identical(typeof(x_int$Year), "integer")
  testthat::expect_identical(
    names(j_uniq),
    c("Year", "Province_name", "shared", "x_val", "y_val")
  )
  testthat::expect_equal(j_uniq$shared, 2)

  # Duplicate RHS keys keep identical column names/order, no i.<col>, no mutation
  y_dup <- data.table::data.table(
    Province_name = c("Lugo", "Lugo"),
    y_val = c(20, 30),
    shared = c(2, 3),
    Year = c(2000, 2000)
  )
  snap_yd <- serialize(y_dup, NULL)
  j_dup <- whep:::.typo_dt_left_join(x_int, y_dup, c("Year", "Province_name"))
  testthat::expect_identical(serialize(x_int, NULL), snap_x)
  testthat::expect_identical(serialize(y_dup, NULL), snap_yd)
  testthat::expect_identical(names(j_dup), names(j_uniq))
  testthat::expect_false(any(startsWith(names(j_dup), "i.")))
  testthat::expect_equal(nrow(j_dup), 2L)
  testthat::expect_equal(j_dup$shared, c(2, 3))
  testthat::expect_equal(j_dup$y_val, c(20, 30))
  testthat::expect_equal(j_dup$x_val, c(10, 10))
})

testthat::test_that("TU-4: .clean_spain_provinces aborts clearly on missing province col", {
  testthat::expect_error(
    whep:::.clean_spain_provinces(tibble::tibble(foo = "Madrid")),
    regexp = "NAME_1.*name.*NAME.*province"
  )
  testthat::expect_error(
    whep:::.clean_spain_provinces(data.frame(foo = "Madrid")),
    regexp = "NAME_1.*name.*NAME.*province"
  )
})
