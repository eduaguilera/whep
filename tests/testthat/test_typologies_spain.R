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
