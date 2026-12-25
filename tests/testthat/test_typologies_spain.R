# .calculate_lu_total --------------------------------------------------------

test_that(".calculate_lu_total deduplicates repeated per-product stock rows", {
  # stock_prod_ygps carries one row per derived product, each repeating the
  # same province-level Stock_Number (e.g. Pigs: offal, fat, meat, lard).
  # Summing without deduplicating first inflates the head count by however
  # many product rows exist for that Livestock_cat.
  livestock_prod_ygps <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~item_prod, ~Stock_Number,
    2020, "A", "Pigs", "Offals, Edible", 1000,
    2020, "A", "Pigs", "Fats, Animals, Raw", 1000,
    2020, "A", "Pigs", "Pigmeat", 1000,
    2020, "A", "Pigs", "Fats, Animals, Raw (rendered)", 1000,
    2020, "A", "Sheep", "Meat", 200,
    2020, "A", "Sheep", "Offal", 200
  )

  livestockcat_to_class <- tibble::tribble(
    ~Livestock_cat, ~Animal_class,
    "Pigs", "Pigs",
    "Sheep", "Sheep_goats"
  )

  lu_mapping <- tibble::tribble(
    ~Animal_class, ~LU_head,
    "Pigs", 0.3,
    "Sheep_goats", 0.1
  )

  out <- .calculate_lu_total(
    livestock_prod_ygps,
    livestockcat_to_class,
    lu_mapping
  )

  # 1000 head * 0.3 + 200 head * 0.1 = 320, not (1000*4)*0.3 + (200*2)*0.1
  expect_equal(out$LU_total[out$Province_name == "A"], 1000 * 0.3 + 200 * 0.1)
})

test_that(".calculate_lu_total handles unmapped Livestock_cat as zero LU", {
  livestock_prod_ygps <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Stock_Number,
    2020, "A", "Other_birds", 5000
  )

  livestockcat_to_class <- tibble::tribble(
    ~Livestock_cat, ~Animal_class,
    "Pigs", "Pigs"
  )

  lu_mapping <- tibble::tribble(
    ~Animal_class, ~LU_head,
    "Pigs", 0.3
  )

  out <- .calculate_lu_total(
    livestock_prod_ygps,
    livestockcat_to_class,
    lu_mapping
  )

  expect_equal(out$LU_total, 0)
})

# .clean_spain_provinces & .spain_typology_colors ----------------------------

test_that(".clean_spain_provinces normalises names and drops island rows", {
  provs <- tibble::tibble(
    name = c(
      "La Rioja",
      "Álava",
      "Lérida",
      "Castellón",
      "La Coruña",
      "Orense",
      "Gerona",
      "Las Palmas",
      "Tenerife",
      "Illes Balears"
    )
  )

  kept_balears <- whep:::.clean_spain_provinces(provs)
  expect_equal(
    kept_balears$name_clean,
    c(
      "Rioja",
      "Araba",
      "Lleida",
      "Castello",
      "A_Coruna",
      "Ourense",
      "Girona",
      "Illes_Balears"
    )
  )

  dropped_balears <- whep:::.clean_spain_provinces(
    provs,
    out_col = "name",
    drop_balears = TRUE
  )
  expect_false("Illes_Balears" %in% dropped_balears$name)
  expect_equal(nrow(dropped_balears), 7L)
})

test_that(".spain_typology_colors covers all 10 typology classes", {
  pal <- whep:::.spain_typology_colors()
  expect_length(pal, 10L)
  expect_true("Urban systems" %in% names(pal))
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", pal)))
})

# Edge cases, data.table immutability & provenance ----------------------------

test_that("create_typologies_spain and helpers handle empty, DT, and restricted inputs", {
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,          ~box,       ~mg_n,
    2000,  "Lugo",         "Cropland",  "population_food", "Cropland", 80,
    2000,  "Lugo",         "Synthetic", "Cropland",        "Cropland", 50,
    2000,  "Lugo",         "Cropland",  "livestock_rum",   "Cropland", 20,
    2000,  "Soria",        "Outside",   "population_food", "Cropland", 100
  )
  stock_df <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Stock_Number,
    2000,  "Lugo",         "Pigs",         1000,
    2000,  "Soria",        "Sheep",        500
  )
  npp_df <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse,   ~Prod_MgN, ~Area_ygpit_ha,
    2000,  "Lugo",         "Cropland", 100,       1000,
    2000,  "Soria",        "Forest",   10,        500
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      if (alias == "stock_prod_ygps") stock_df else npp_df
    }
  )

  # Restricted provenance and grouped_df class preserved.
  restr_flows <- whep::whep_carry_access(
    flows |> dplyr::mutate(data_access = "restricted")
  )
  out <- whep:::create_typologies_spain(
    n_prov_destiny = restr_flows,
    make_map = FALSE
  )
  expect_s3_class(out, "grouped_df")
  expect_equal(dplyr::group_vars(out), "year")
  expect_equal(whep::whep_data_access(out), "restricted")
  expect_null(attr(out, ".internal.selfref"))
  expect_equal(out$Typology[out$province_name == "Soria"], "Urban systems")

  # Empty flows return 0-row grouped tibble with full schema.
  empty_out <- whep:::create_typologies_spain(
    n_prov_destiny = flows[0L, ],
    make_map = FALSE
  )
  expect_equal(nrow(empty_out), 0L)
  expect_true(all(
    c("year", "province_name", "Typology_base", "Typology") %in%
      names(empty_out)
  ))

  # .classify_typology_base does not mutate caller data.table.
  dt_ind <- data.table::as.data.table(dplyr::ungroup(out))
  snap_dt <- serialize(dt_ind, NULL)
  cls_dt <- whep:::.classify_typology_base(
    dt_ind,
    whep:::.typology_thresholds()
  )
  expect_identical(serialize(dt_ind, NULL), snap_dt)
  expect_equal(cls_dt$Typology_base, out$Typology_base)

  # .calculate_lu_total preserves caller data.table immutability & empty input.
  dt_stk <- data.table::as.data.table(stock_df)
  snap_stk <- serialize(dt_stk, NULL)
  cat_map <- tibble::tibble(
    Livestock_cat = c("Pigs", "Sheep"),
    Animal_class = c("Pigs", "Sheep_goats")
  )
  lu_map <- tibble::tibble(
    Animal_class = c("Pigs", "Sheep_goats"),
    LU_head = c(0.3, 0.1)
  )
  lu_out <- whep:::.calculate_lu_total(dt_stk, cat_map, lu_map)
  expect_identical(serialize(dt_stk, NULL), snap_stk)
  lu_snap <- serialize(lu_out, NULL)
  data.table::setorderv(dt_stk, "Stock_Number")
  expect_identical(serialize(lu_out, NULL), lu_snap)
  expect_equal(
    nrow(whep:::.calculate_lu_total(dt_stk[0L], cat_map, lu_map)),
    0L
  )
})

# .calculate_lu_total edge cases ---------------------------------------------

test_that(".calculate_lu_total handles NA stocks, unmapped classes, and ordering", {
  livestock_prod_ygps <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat,  ~Stock_Number,
    2010,  "Zaragoza",     "Sheep",         100,
    2010,  "Zaragoza",     "Goats",         50,
    2010,  "Zaragoza",     "Horses",        NA_real_,
    2000,  "Avila",        "Donkeys_mules", 20,
    2000,  "Avila",        "Mystery_cat",   999
  )
  cat_map <- tibble::tribble(
    ~Livestock_cat,  ~Animal_class,
    "Sheep",         "Sheep_goats",
    "Goats",         "Sheep_goats",
    "Horses",        "Equines",
    "Donkeys_mules", "Equines",
    "Mystery_cat",   "Unmapped_class"
  )
  lu_map <- tibble::tribble(
    ~Animal_class, ~LU_head,
    "Sheep_goats", 0.1,
    "Equines",     0.8
  )

  out <- whep:::.calculate_lu_total(livestock_prod_ygps, cat_map, lu_map)

  expect_equal(out$Year, c(2000, 2010))
  expect_equal(out$Province_name, c("Avila", "Zaragoza"))
  # Avila: 20 * 0.8 + 999 * 0 (unmapped class) = 16
  expect_equal(out$LU_total[1L], 16)
  # Zaragoza: (100 + 50) * 0.1 + 0 (NA stock) = 15
  expect_equal(out$LU_total[2L], 15)
})

# .spain_aggregate_npp -------------------------------------------------------

test_that(".spain_aggregate_npp separates total area from cropland totals", {
  npp_ygpit <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse,            ~Prod_MgN, ~Area_ygpit_ha,
    2000,  "Lugo",         "Cropland",          12,        100,
    2000,  "Lugo",         "Cropland",          8,         50,
    2000,  "Lugo",         "Dehesa",            30,        200,
    2000,  "Lugo",         NA_character_,       99,        25,
    2000,  "Lugo",         "Cropland",          NA_real_,  NA_real_,
    2000,  "Soria",        "Pasture_Shrubland", 40,        300
  )

  out <- whep:::.spain_aggregate_npp(npp_ygpit)
  lugo <- out[out$Province_name == "Lugo", ]
  soria <- out[out$Province_name == "Soria", ]

  expect_equal(lugo$Area_ha, 375)
  expect_equal(lugo$Prod_MgN_total, 20)
  expect_equal(lugo$Area_ha_crops, 150)
  expect_equal(lugo$n_crop, 3L)

  expect_equal(soria$Area_ha, 300)
  expect_equal(soria$Prod_MgN_total, 0)
  expect_equal(soria$Area_ha_crops, 0)
  expect_equal(soria$n_crop, 0L)

  empty <- whep:::.spain_aggregate_npp(npp_ygpit[0L, ])
  expect_equal(nrow(empty), 0L)
  expect_named(
    empty,
    c(
      "Year",
      "Province_name",
      "Area_ha",
      "Prod_MgN_total",
      "Area_ha_crops",
      "n_crop"
    )
  )
})

# .spain_compute_indicators --------------------------------------------------

test_that(".spain_compute_indicators matches accounting formulas and invariants", {
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,                       ~destiny,                      ~box,       ~mg_n,
    2000,  "Lugo",         "Cropland",                    "population_food",             "Cropland", 50,
    2000,  "Lugo",         "Cropland",                    "population_food_inedible",    "Cropland", 10,
    2000,  "Lugo",         "Cropland",                    "livestock_rum",               "Cropland", 20,
    2000,  "Lugo",         "Cropland",                    "export",                      "Cropland", 5,
    2000,  "Lugo",         "semi_natural_agroecosystems", "livestock_rum",               "SemiNat",  30,
    2000,  "Lugo",         "Outside",                     "livestock_mono",              "Outside",  50,
    2000,  "Lugo",         "Outside",                     "population_food",             "Outside",  15,
    2000,  "Lugo",         "Livestock",                   "population_food",             "Lvstk",    12,
    2000,  "Lugo",         "Livestock",                   "Cropland",                    "Lvstk",    25,
    2000,  "Lugo",         "Synthetic",                   "Cropland",                    "Synth",    40,
    2000,  "Lugo",         "Synthetic",                   "semi_natural_agroecosystems", "Synth",    15,
    2000,  "Lugo",         "Deposition",                  "Cropland",                    "Dep",      20,
    2000,  "Lugo",         "People",                      "Cropland",                    "People",   15,
    2000,  "Lugo",         NA_character_,                 "Cropland",                    "NA",       99,
    2000,  "Lugo",         "Cropland",                    NA_character_,                 "NA",       0
  )

  out <- whep:::.spain_compute_indicators(flows)

  expect_equal(nrow(out), 1L)
  expect_equal(out$production_crops, 85)
  expect_equal(out$production_seminatural, 30)
  # Cropland (50+10+20+5) + SemiNat (30) + Livestock food (12); excludes
  # Livestock->Cropland manure and Outside->population_food
  expect_equal(out$production_total, 127)
  # Edible food only (50 + 15 + 12), excluding population_food_inedible (10)
  expect_equal(out$pop_consumption, 77)
  # Total feed from Cropland, semi-natural, and Outside sums to 100 Mg N.
  expect_equal(out$animal_ingestion, 100)
  expect_equal(out$imported_feed_share, 50 / 100)
  expect_equal(out$local_feed_share, (20 + 30) / 100)
  expect_equal(out$feed_from_seminatural_share, 30 / 100)
  expect_equal(out$imported_feed_share + out$local_feed_share, 1)
  expect_true(out$feed_from_seminatural_share <= out$local_feed_share)
  # Manure share: Livestock->land (25) / (Lv 25 + Syn 40 + Syn_sn 15 + Dep 20)
  # Excludes People (15) from denominator.
  expect_equal(out$Manure_share, 25 / 100)
  # Synthetic share: Synthetic->Cropland (40) / (Lv 25 + Syn 40 + Dep 20 + People 15)
  # Excludes Synthetic->semi_natural (15), includes People->Cropland (15).
  expect_equal(out$synthetic_share, 40 / 100)
})

test_that(".spain_compute_indicators handles zero denominators and empty input", {
  flows_min <- tibble::tribble(
    ~year, ~province_name, ~origin,    ~destiny,          ~box,      ~mg_n,
    2000,  "Avila",        "Cropland", "population_food", "Cropland", 10,
    2000,  "Avila",        "Cropland", "population_food", "Cropland", 5
  )
  out <- whep:::.spain_compute_indicators(flows_min)
  expect_equal(out$production_crops, 15)
  expect_true(is.nan(out$imported_feed_share))
  expect_true(is.nan(out$Manure_share))
  expect_true(is.nan(out$synthetic_share))

  empty <- whep:::.spain_compute_indicators(flows_min[0L, ])
  expect_equal(nrow(empty), 0L)
  expect_equal(ncol(empty), 12L)
})

# .typology_thresholds & .classify_typology_base -----------------------------

test_that(".typology_thresholds returns all 16 positive finite cutoffs", {
  th <- whep:::.typology_thresholds()
  expect_type(th, "list")
  expect_length(th, 16L)
  vals <- unlist(th, use.names = FALSE)
  expect_true(all(is.finite(vals) & vals > 0))
})

test_that(".classify_typology_base covers all 9 branches, precedence, and boundaries", {
  th <- whep:::.typology_thresholds()

  ind <- tibble::tribble(
    ~case_id,  ~production_seminatural, ~production_crops, ~animal_ingestion, ~synthetic_share, ~crop_productivity, ~Livestock_density, ~imported_feed_share, ~feed_from_seminatural_share, ~local_feed_share, ~Manure_share,
    "sn_top",  200,                     100,               10,                0.9,              50,                 0.9,                0.9,                  0.1,                          0.9,               0.9,
    "sn_tie",  100,                     100,               50,                0.5,              15,                 0.1,                0.1,                  0.1,                          0.1,               0.1,
    "cr_int",  10,                      100,               50,                0.41,             10,                 0.1,                0.1,                  0.1,                          0.1,               0.1,
    "cr_ext",  10,                      100,               50,                0.4,              9.9,                0.1,                0.1,                  0.1,                          0.1,               0.1,
    "cr_gap",  10,                      100,               50,                0.5,              9.9,                0.1,                0.1,                  0.1,                          0.1,               0.1,
    "lv_int",  10,                      50,                100,               0.1,              5,                  0.31,               0.61,                 0.39,                         0.1,               0.1,
    "lv_ext",  10,                      50,                100,               0.1,              5,                  0.3,                0.61,                 0.39,                         0.1,               0.1,
    "lv_lo",   10,                      50,                100,               0.1,              5,                  0.25,               0.61,                 0.39,                         0.1,               0.1,
    "lv_fsn",  10,                      50,                100,               0.1,              5,                  0.5,                0.61,                 0.4,                          0.1,               0.1,
    "cn_int",  10,                      50,                100,               0.1,              30,                 0.25,               0.2,                  0.2,                          0.31,              0.26,
    "cn_ext",  10,                      50,                100,               0.1,              29.9,               0.2,                0.2,                  0.2,                          0.31,              0.26,
    "cn_tie",  10,                      50,                100,               0.1,              40,                 0.2,                0.2,                  0.2,                          0.3,               0.26,
    "dc_int",  10,                      50,                100,               0.1,              15,                 0.2,                0.2,                  0.2,                          0.59,              0.25,
    "dc_ext",  10,                      50,                100,               0.1,              15,                 0.2,                0.2,                  0.2,                          0.6,               0.2,
    "na_row",  NA_real_,                NA_real_,          NA_real_,          NA_real_,         NA_real_,           NA_real_,           NA_real_,             NA_real_,                     NA_real_,          NA_real_
  )

  out <- whep:::.classify_typology_base(ind, th)

  expected <- c(
    sn_top = "Semi-natural agroecosystems",
    sn_tie = "Specialized cropping systems (intensive)",
    cr_int = "Specialized cropping systems (intensive)",
    cr_ext = "Specialized cropping systems (extensive)",
    cr_gap = "Disconnected crop-livestock systems (intensive)",
    lv_int = "Specialized livestock systems (intensive)",
    lv_ext = "Specialized livestock systems (extensive)",
    lv_lo = "Disconnected crop-livestock systems (intensive)",
    lv_fsn = "Disconnected crop-livestock systems (intensive)",
    cn_int = "Connected crop-livestock systems (intensive)",
    cn_ext = "Connected crop-livestock systems (extensive)",
    cn_tie = "Disconnected crop-livestock systems (intensive)",
    dc_int = "Disconnected crop-livestock systems (intensive)",
    dc_ext = "Disconnected crop-livestock systems (extensive)",
    na_row = "Disconnected crop-livestock systems (extensive)"
  )
  expect_identical(
    stats::setNames(out$Typology_base, out$case_id),
    expected
  )

  # Custom threshold shifts cr_int out of specialized cropping (intensive)
  th_strict <- th
  th_strict$crop_productivity_int <- 20
  out_strict <- whep:::.classify_typology_base(
    ind[ind$case_id == "cr_int", ],
    th_strict
  )
  expect_identical(
    out_strict$Typology_base,
    "Disconnected crop-livestock systems (intensive)"
  )

  # Empty input returns 0-row table with Typology_base column
  out_empty <- whep:::.classify_typology_base(ind[0L, ], th)
  expect_equal(nrow(out_empty), 0L)
  expect_type(out_empty$Typology_base, "character")
})

# create_typologies_spain end-to-end branches --------------------------------

test_that("create_typologies_spain computes densities, productivities, Urban ties, and NULL loader", {
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,          ~box,       ~mg_n,
    2005,  "Zaragoza",     "Cropland",  "population_food", "Cropland", 50,
    2005,  "Zaragoza",     "Synthetic", "Cropland",        "Cropland", 40,
    2000,  "Avila",        "Cropland",  "population_food", "Cropland", 60,
    2000,  "Avila",        "Synthetic", "Cropland",        "Cropland", 30,
    2000,  "Avila",        "Outside",   "population_food", "Outside",  1,
    2000,  "Soria",        "Cropland",  "population_food", "Cropland", 20
  )
  stock_df <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Stock_Number,
    2005,  "Zaragoza",     "Cattle_milk",  200,
    2000,  "Avila",        "Pigs",         100,
    2000,  "Soria",        "Sheep",        100
  )
  npp_df <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse,   ~Prod_MgN, ~Area_ygpit_ha,
    2005,  "Zaragoza",     "Cropland", 25,        500,
    2005,  "Zaragoza",     "Dehesa",   5,         500,
    2000,  "Avila",        "Cropland", 10,        1000,
    2000,  "Soria",        "Forest",   5,         0
  )

  testthat::local_mocked_bindings(
    create_n_prov_destiny = function() flows,
    whep_read_file = function(alias) {
      if (alias == "stock_prod_ygps") stock_df else npp_df
    }
  )

  out <- whep:::create_typologies_spain(n_prov_destiny = NULL, make_map = FALSE)

  # Sorted by (year, province_name)
  expect_equal(out$year, c(2000, 2000, 2005))
  expect_equal(out$province_name, c("Avila", "Soria", "Zaragoza"))

  # Zaragoza: pop_consumption == production_total (50 == 50) -> NOT Urban systems
  zgz <- out[out$province_name == "Zaragoza", ]
  expect_equal(zgz$LU_total, 200 * 1.0)
  expect_equal(zgz$Area_ha, 1000)
  expect_equal(zgz$Livestock_density, 200 / 1000)
  expect_equal(zgz$crop_productivity, 25 / 500 * 1000)
  expect_identical(zgz$Typology, zgz$Typology_base)

  # Avila: pop_consumption (61) > production_total (60) -> Urban systems
  avi <- out[out$province_name == "Avila", ]
  expect_identical(avi$Typology, "Urban systems")
  expect_identical(
    avi$Typology_base,
    "Specialized cropping systems (intensive)"
  )

  # Soria: zero Area_ha yields Livestock_density = 0 and crop_productivity = 0
  sor <- out[out$province_name == "Soria", ]
  expect_equal(sor$Livestock_density, 0)
  expect_equal(sor$crop_productivity, 0)
})

test_that("create_typologies_spain renders map offline when make_map = TRUE", {
  skip_if_not_installed("sf")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("ggpattern")

  poly1 <- sf::st_polygon(list(rbind(
    c(0, 0),
    c(1, 0),
    c(1, 1),
    c(0, 1),
    c(0, 0)
  )))
  poly2 <- sf::st_polygon(list(rbind(
    c(1, 0),
    c(2, 0),
    c(2, 1),
    c(1, 1),
    c(1, 0)
  )))
  sf_mock <- sf::st_sf(
    name = c("La Coruña", "Soria"),
    geometry = sf::st_sfc(poly1, poly2, crs = 4326)
  )
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,          ~box,       ~mg_n,
    2000,  "A_Coruna",     "Cropland",  "population_food", "Cropland", 80,
    2000,  "A_Coruna",     "Synthetic", "Cropland",        "Cropland", 50,
    2000,  "Soria",        "Outside",   "population_food", "Outside",  100
  )
  stock_df <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Stock_Number,
    2000,  "A_Coruna",     "Pigs",         100,
    2000,  "Soria",        "Sheep",        50
  )
  npp_df <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse,   ~Prod_MgN, ~Area_ygpit_ha,
    2000,  "A_Coruna",     "Cropland", 100,       1000,
    2000,  "Soria",        "Forest",   10,        500
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      if (alias == "stock_prod_ygps") stock_df else npp_df
    },
    .provinces_shapefile = function(path) path,
    .read_spain_provinces = function(path) sf_mock
  )

  withr::local_pdf(NULL)
  out <- expect_no_message(
    whep:::create_typologies_spain(
      n_prov_destiny = flows,
      make_map = TRUE,
      shapefile_path = "mock.shp",
      map_year = 2000
    )
  )

  expect_s3_class(out, "grouped_df")
  expect_equal(dplyr::group_vars(out), "year")
  expect_equal(nrow(out), 2L)
  expect_identical(
    out$Typology[out$province_name == "Soria"],
    "Urban systems"
  )
  expect_identical(
    out$Typology[out$province_name == "A_Coruna"],
    "Specialized cropping systems (intensive)"
  )
})

test_that("create_typologies_spain guards zero cropland area against Inf crop_productivity", {
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,          ~box,       ~mg_n,
    2000,  "ZeroPos",      "Cropland",  "population_food", "Cropland", 60,
    2000,  "ZeroPos",      "Synthetic", "Cropland",        "Cropland", 50,
    2000,  "ZeroZero",     "Cropland",  "population_food", "Cropland", 60,
    2000,  "ZeroZero",     "Synthetic", "Cropland",        "Cropland", 50,
    2000,  "NaAreaPos",    "Cropland",  "population_food", "Cropland", 60,
    2000,  "NaAreaPos",    "Synthetic", "Cropland",        "Cropland", 50,
    2000,  "PosCtrl",      "Cropland",  "population_food", "Cropland", 60,
    2000,  "PosCtrl",      "Synthetic", "Cropland",        "Cropland", 50
  )
  stock_df <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Stock_Number,
    2000,  "ZeroPos",      "Sheep",        100,
    2000,  "ZeroZero",     "Sheep",        100,
    2000,  "NaAreaPos",    "Sheep",        100,
    2000,  "PosCtrl",      "Sheep",        100
  )
  npp_df <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse,   ~Prod_MgN, ~Area_ygpit_ha,
    2000,  "ZeroPos",      "Cropland", 10,        0,
    2000,  "ZeroPos",      "Forest",   5,         100,
    2000,  "ZeroZero",     "Cropland", 0,         0,
    2000,  "ZeroZero",     "Forest",   5,         100,
    2000,  "NaAreaPos",    "Cropland", 12,        NA_real_,
    2000,  "PosCtrl",      "Cropland", 10,        500,
    2000,  "PosCtrl",      "Forest",   5,         500
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      if (alias == "stock_prod_ygps") stock_df else npp_df
    }
  )

  out <- expect_no_message(
    whep:::create_typologies_spain(
      n_prov_destiny = flows,
      make_map = FALSE
    )
  )

  expect_true(all(is.finite(out$crop_productivity)))

  zero_pos <- out[out$province_name == "ZeroPos", ]
  expect_equal(zero_pos$Area_ha_crops, 0)
  expect_equal(zero_pos$Prod_MgN_total, 10)
  expect_equal(zero_pos$crop_productivity, 0)
  expect_false(
    identical(
      zero_pos$Typology_base,
      "Specialized cropping systems (intensive)"
    )
  )
  expect_identical(
    zero_pos$Typology_base,
    "Disconnected crop-livestock systems (intensive)"
  )
  expect_identical(zero_pos$Typology, zero_pos$Typology_base)

  zero_zero <- out[out$province_name == "ZeroZero", ]
  expect_equal(zero_zero$Area_ha_crops, 0)
  expect_equal(zero_zero$Prod_MgN_total, 0)
  expect_equal(zero_zero$crop_productivity, 0)
  expect_identical(
    zero_zero$Typology_base,
    "Disconnected crop-livestock systems (intensive)"
  )

  na_area <- out[out$province_name == "NaAreaPos", ]
  expect_equal(na_area$Area_ha_crops, 0)
  expect_equal(na_area$crop_productivity, 0)
  expect_identical(
    na_area$Typology_base,
    "Disconnected crop-livestock systems (intensive)"
  )

  pos_ctrl <- out[out$province_name == "PosCtrl", ]
  expect_equal(pos_ctrl$crop_productivity, 10 / 500 * 1000)
  expect_identical(
    pos_ctrl$Typology_base,
    "Specialized cropping systems (intensive)"
  )
})
