# Tests for grafs_plot_df.R functions
testthat::local_edition(3)


# helper fixtures --------------------------------------------------------------

.fixture_prov_destiny <- function() {
  tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Box, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Wheat and products", "Irrigated", "Cropland", "Cropland", "export", 100,
    "Huesca", 2000, "Wheat and products", "Irrigated", "Cropland", "Cropland", "population_food", 40,
    "Huesca", 2000, "Wheat and products", "Rainfed", "Cropland", "Cropland", "livestock_rum", 30,
    "Huesca", 2000, "Barley and products", "Rainfed", "Cropland", "Cropland", "livestock_mono", 20,
    "Huesca", 2000, "Bovine Meat", NA, "Livestock", "Livestock", "population_food", 15,
    "Huesca", 2000, "Wool (Clean Eq.)", NA, "Livestock", "Livestock", "population_food", 5,
    "Huesca", 2000, "Bovine Meat", NA, "Livestock", "Livestock", "export", 8,
    "Huesca", 2000, "Grassland", NA, "semi_natural_agroecosystems", "semi_natural_agroecosystems", "livestock_rum", 25,
    "Huesca", 2000, "Wheat and products", "Irrigated", "Cropland", "Synthetic", "Cropland", 60,
    "Huesca", 2000, "Wheat and products", "Irrigated", "Cropland", "Fixation", "Cropland", 10,
    "Huesca", 2000, "Bovine Meat", NA, "Livestock", "Outside", "population_food", 3
  )
}


# .rename_destiny_pascal -------------------------------------------------------

test_that(".rename_destiny_pascal maps snake_case flow columns to PascalCase", {
  snake <- tibble::tribble(
    ~year, ~province_name, ~item, ~irrig_cat, ~box, ~origin, ~destiny, ~mg_n,
    2000, "Huesca", "Wheat", "Rainfed", "Cropland", "Cropland", "export", 1
  )

  out <- .rename_destiny_pascal(snake)

  expect_true(
    all(
      c(
        "Province_name",
        "Year",
        "Item",
        "Irrig_cat",
        "Box",
        "Origin",
        "Destiny",
        "MgN"
      ) %in%
        names(out)
    )
  )
  expect_equal(out$MgN, 1)
})


# .create_n_flow_df ------------------------------------------------------------

test_that(".create_n_flow_df labels and sums crop and livestock flows", {
  out <- .create_n_flow_df(.fixture_prov_destiny())

  expect_setequal(
    names(out),
    c("province", "year", "label", "data", "align")
  )

  crop_export <- out |>
    dplyr::filter(label == "{CROP_EXPORT}") |>
    dplyr::pull(data)
  expect_equal(crop_export, 100)

  crops_to_livestock <- out |>
    dplyr::filter(label == "{CROPS_TO_LIVESTOCK}") |>
    dplyr::pull(data)
  expect_equal(crops_to_livestock, 50)

  # all seven flow labels are always present (completed with zeros), even
  # though this fixture has no aquaculture rows
  expect_setequal(
    unique(out$label),
    c(
      "{CROP_EXPORT}",
      "{CROPS_TO_POP}",
      "{CROPS_TO_LIVESTOCK}",
      "{CROPS_TO_AQUACULTURE}",
      "{LIVESTOCK_TO_HUMAN}",
      "{GRASS_TO_LIVESTOCK}",
      "{GRASS_TO_AQUACULTURE}"
    )
  )
})

test_that(".create_n_flow_df labels aquaculture feed separately from livestock feed (#379)", {
  fixture <- .fixture_prov_destiny() |>
    dplyr::bind_rows(
      tibble::tribble(
        ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Box, ~Origin, ~Destiny, ~MgN,
        "Huesca", 2000, "Fishmeal", NA, "Agro-industry", "Cropland", "aquaculture", 12,
        "Huesca", 2000, "Grassland", NA, "semi_natural_agroecosystems", "semi_natural_agroecosystems", "aquaculture", 4
      )
    )

  out <- .create_n_flow_df(fixture)

  crops_to_aqua <- out |>
    dplyr::filter(label == "{CROPS_TO_AQUACULTURE}") |>
    dplyr::pull(data)
  expect_equal(crops_to_aqua, 12)

  grass_to_aqua <- out |>
    dplyr::filter(label == "{GRASS_TO_AQUACULTURE}") |>
    dplyr::pull(data)
  expect_equal(grass_to_aqua, 4)

  # Aquaculture feed must not also be counted as livestock feed.
  crops_to_livestock <- out |>
    dplyr::filter(label == "{CROPS_TO_LIVESTOCK}") |>
    dplyr::pull(data)
  expect_equal(crops_to_livestock, 50)
})


# .create_livestock_df ---------------------------------------------------------

test_that(".create_livestock_df splits edible and non-edible products", {
  out <- .create_livestock_df(.fixture_prov_destiny())

  edible <- out |>
    dplyr::filter(label == "{LV_EDBL}") |>
    dplyr::pull(data)
  non_edible <- out |>
    dplyr::filter(label == "{LVSTCK_NOEDIBLE}") |>
    dplyr::pull(data)

  expect_equal(edible, 15)
  expect_equal(non_edible, 5)
})


# .create_feed_df --------------------------------------------------------------

test_that(".create_feed_df separates ruminant and monogastric feed", {
  out <- .create_feed_df(.fixture_prov_destiny())

  rum <- out |>
    dplyr::filter(label == "{RCRTOLVSTCK_R}") |>
    dplyr::pull(data)
  mono <- out |>
    dplyr::filter(label == "{MCRTOLVSTCK_M}") |>
    dplyr::pull(data)

  expect_equal(rum, 30)
  expect_equal(mono, 20)
})


# .create_livestock_total_df ---------------------------------------------------

test_that(".create_livestock_total_df sums livestock output to a single label", {
  out <- .create_livestock_total_df(.fixture_prov_destiny())

  expect_equal(unique(out$label), "{LVSTCKTOTN}")
  # two food rows and one export row for livestock sum to twenty-eight
  expect_equal(out$data, 28)
})

test_that(".create_livestock_total_df includes population_food_inedible", {
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Livestock", "population_food", 10,
    "Huesca", 2000, "Livestock", "population_food_inedible", 5,
    "Huesca", 2000, "Cropland", "population_food_inedible", 999
  )

  out <- .create_livestock_total_df(prov_destiny_df)

  expect_equal(out$data, 15)
})


# .create_land_surplus_df ------------------------------------------------------

test_that(".create_land_surplus_df computes inputs minus outputs", {
  out <- .create_land_surplus_df(.fixture_prov_destiny())

  crop_surplus <- out |>
    dplyr::filter(label == "{CROP_SURPLUS}") |>
    dplyr::pull(data)

  # crop inputs are synthetic and fixation; crop outputs are export, food,
  # ruminant feed and monogastric feed
  expect_equal(crop_surplus, (60 + 10) - (100 + 40 + 30 + 20))
})

test_that(".create_land_surplus_df counts population_food_inedible as output", {
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Synthetic", "Cropland", 100,
    "Huesca", 2000, "Cropland", "population_food", 30,
    "Huesca", 2000, "Cropland", "population_food_inedible", 10
  )

  out <- .create_land_surplus_df(prov_destiny_df) |>
    dplyr::filter(label == "{CROP_SURPLUS}")

  # 100 input - (30 + 10) output = 60, not 70.
  expect_equal(out$data, 60)
})

test_that(".create_land_surplus_df counts aquaculture as output (#379)", {
  # aquaculture is a known, tracked destiny (unlike processing_losses
  # below), so it belongs in output even though it has no arrow of its
  # own in the GRAFS diagram.
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Synthetic", "Cropland", 100,
    "Huesca", 2000, "Cropland", "population_food", 30,
    "Huesca", 2000, "Cropland", "aquaculture", 10
  )

  out <- .create_land_surplus_df(prov_destiny_df) |>
    dplyr::filter(label == "{CROP_SURPLUS}")

  # 100 input - (30 + 10) output = 60, not 70.
  expect_equal(out$data, 60)
})

test_that(".create_land_surplus_df leaves processing_losses in surplus", {
  # Per .compute_processing_losses() (n_prov_destiny.R), processing_losses
  # is deliberately NOT a tracked output: it falls into surplus rather than
  # counting as product, pending explicit by-product items. It still gets
  # its own display arrow ({CRP_PROCLOSS}), but that is a separate concern
  # from this residual.
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Synthetic", "Cropland", 100,
    "Huesca", 2000, "Cropland", "population_food", 30,
    "Huesca", 2000, "Cropland", "processing_losses", 15
  )

  out <- .create_land_surplus_df(prov_destiny_df) |>
    dplyr::filter(label == "{CROP_SURPLUS}")

  # 100 input - 30 output = 70; processing_losses stays inside surplus.
  expect_equal(out$data, 70)
})


# .create_land_df helpers ------------------------------------------------------

test_that(".is_crop matches land use, biomass set and irrigation", {
  mask <- .is_crop(
    land_use = c("Cropland", "Cropland", "Forest_low"),
    biomass = c("Olive", "Wheat", "Olive"),
    biomass_set = c("Olive"),
    irrig_cat = c("Irrigated", "Irrigated", "Irrigated"),
    irrig = "Irrigated"
  )
  expect_equal(mask, c(TRUE, FALSE, FALSE))
})

test_that(".sum_land_n sums the three N components under a mask", {
  total <- .sum_land_n(
    prod_n = c(1, 10),
    residue_n = c(2, 20),
    grazed_n = c(3, 30),
    mask = c(TRUE, FALSE)
  )
  expect_equal(total, 6)
})


# .create_land_df --------------------------------------------------------------

test_that(".create_land_df aggregates area from n_balance and N from destiny data", {
  local_mocked_bindings(
    whep_read_file = function(alias) {
      if (alias == "n_balance_ygpit_all") {
        return(
          tibble::tribble(
            ~Province_name, ~Year, ~LandUse, ~Name_biomass, ~Irrig_cat, ~Area_ygpit_ha, ~Prod_MgN, ~UsedResidue_MgN, ~GrazedWeeds_MgN,
            "Huesca", 2000, "Cropland", "Olive", "Irrigated", 100, 5, 1, 0,
            "Huesca", 2000, "Cropland", "Wheat", "Rainfed", 200, 8, 2, 0,
            "Huesca", 2000, "Forest_low", "Oak", NA, 500, 3, 0, 1
          )
        )
      }
      if (alias == "grafs_crop_categories") {
        return(
          tibble::tribble(
            ~crop_type, ~Name_biomass,
            "permanent", "Olive",
            "non_permanent", "Wheat"
          )
        )
      }
      # codes_coefs_items_full: bridges prov_destiny_df$Item to Name_biomass.
      tibble::tribble(
        ~item, ~Name_biomass,
        "Olives (including preserved)", "Olive",
        "Wheat and products", "Wheat"
      )
    },
    # Both fixture items are primary crops (their own Name_biomass already
    # resolves), so no processed item needs a parent-crop share here.
    .processing_item_shares = function(...) {
      tibble::tibble(
        Item = character(),
        Name_biomass = character(),
        share = double()
      )
    }
  )

  # No residue-item rows here, so .compute_residue_shares()'s reallocation
  # contributes zero and the PERiN/NPErN totals below come only from the
  # matching Cropland rows.
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Olives (including preserved)", "Irrigated", "Cropland", "export", 40,
    "Huesca", 2000, "Wheat and products", "Rainfed", "Cropland", "export", 60
  )

  out <- dplyr::filter(.create_land_df(prov_destiny_df), province == "Huesca")

  peri_ha <- out |>
    dplyr::filter(label == "{PERiha}") |>
    dplyr::pull(data)
  expect_equal(peri_ha, 100)

  forn <- out |>
    dplyr::filter(label == "{FORN}") |>
    dplyr::pull(data)
  expect_equal(forn, 3 + 0 + 1)

  peri_n <- out |>
    dplyr::filter(label == "{PERiN}") |>
    dplyr::pull(data)
  expect_equal(peri_n, 40)

  nper_n <- out |>
    dplyr::filter(label == "{NPErN}") |>
    dplyr::pull(data)
  expect_equal(nper_n, 60)
})


# .create_crop_type_n_df: horticulture folding and byproduct remap ------------

test_that(".create_crop_type_n_df folds horticulture into non-permanent", {
  local_mocked_bindings(
    whep_read_file = function(alias) {
      tibble::tribble(
        ~item, ~Name_biomass,
        "Tomatoes and products", "Tomato"
      )
    },
    # Tomato is a primary crop (its own Name_biomass already resolves), so
    # no processed item needs a parent-crop share here.
    .processing_item_shares = function(...) {
      tibble::tibble(
        Item = character(),
        Name_biomass = character(),
        share = double()
      )
    }
  )
  crop_lookup <- tibble::tribble(
    ~crop_type, ~Name_biomass,
    "horticulture", "Tomato"
  )
  n_balance <- tibble::tibble(
    Province_name = character(),
    Year = numeric(),
    LandUse = character(),
    Name_biomass = character(),
    Irrig_cat = character(),
    Prod_MgN = numeric(),
    UsedResidue_MgN = numeric(),
    GrazedWeeds_MgN = numeric()
  )
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Tomatoes and products", "Irrigated", "Cropland", "export", 70
  )

  out <- .create_crop_type_n_df(prov_destiny_df, crop_lookup, n_balance)
  huesca <- dplyr::filter(out, province == "Huesca")

  # Tomato has no permanent/non_permanent crop_type of its own -- only
  # "horticulture" -- so it must land in {NPEiN}, not vanish.
  expect_equal(
    dplyr::pull(dplyr::filter(huesca, label == "{NPEiN}"), data),
    70
  )
  expect_false(any(huesca$data[huesca$label == "{PERiN}"] > 0))
})

test_that(".create_crop_type_n_df remaps a processed byproduct to its parent crop", {
  local_mocked_bindings(
    whep_read_file = function(alias) {
      tibble::tribble(
        ~item, ~Name_biomass,
        "Soyabean Cake", "Soyabean cake biomass"
      )
    },
    # Real get_processing_coefs()-derived share: Soyabean Cake comes 100%
    # from Soyabeans. .processing_item_shares() itself is tested separately.
    .processing_item_shares = function(...) {
      tibble::tribble(
        ~Item, ~Name_biomass, ~share,
        "Soyabean Cake", "Soyabeans", 1
      )
    }
  )
  crop_lookup <- tibble::tribble(
    ~crop_type, ~Name_biomass,
    "non_permanent", "Soyabeans"
  )
  # Soyabeans production is 100% Irrigated for this province/year (the
  # explicit zero Rainfed row matters: an absent row, rather than a zero
  # one, would leave .compute_irrigation_shares() with nothing to join
  # against and fall back to 0.5 for that combination), so the byproduct
  # (which carries Irrig_cat = NA) must be allocated fully to {NPEiN}, none
  # to {NPErN}.
  n_balance <- tibble::tribble(
    ~Province_name, ~Year, ~LandUse, ~Name_biomass, ~Irrig_cat, ~Prod_MgN, ~UsedResidue_MgN, ~GrazedWeeds_MgN,
    "Huesca", 2000, "Cropland", "Soyabeans", "Irrigated", 50, 0, 0,
    "Huesca", 2000, "Cropland", "Soyabeans", "Rainfed", 0, 0, 0
  )
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Soyabean Cake", NA_character_, "Cropland", "export", 20
  )

  out <- .create_crop_type_n_df(prov_destiny_df, crop_lookup, n_balance)
  huesca <- dplyr::filter(out, province == "Huesca")

  expect_equal(
    dplyr::pull(dplyr::filter(huesca, label == "{NPEiN}"), data),
    20
  )
  expect_equal(
    sum(dplyr::filter(huesca, label == "{NPErN}")$data),
    0
  )
})


# .processing_item_shares -------------------------------------------------------

test_that(".processing_item_shares computes real parent-crop shares from processed volumes", {
  local_mocked_bindings(
    get_processing_coefs = function(years) {
      tibble::tribble(
        ~polity_code,    ~item_cbs_code_to_process, ~item_cbs_code_processed, ~value_to_process,
        "ESP-1800-2025", 1L,                        100L,                     75,
        "ESP-1800-2025", 2L,                        100L,                     25,
        "ESP-1800-2025", 3L,                        200L,                     10,
        # A different polity must not leak into Spain's shares.
        "FRA-1962-2025", 1L,                        100L,                     999
      )
    },
    add_item_cbs_name = function(table, code_column, name_column) {
      dplyr::mutate(
        table,
        "{name_column}" := paste0("code_", .data[[code_column]])
      )
    }
  )
  item_lookup <- tibble::tribble(
    ~Item, ~Name_biomass,
    "code_1", "CropA",
    "code_2", "CropB",
    "code_3", "CropC"
  )

  out <- .processing_item_shares(item_lookup, exclude_items = character())
  processed_100 <- dplyr::filter(out, Item == "code_100")

  expect_equal(nrow(processed_100), 2)
  expect_equal(
    dplyr::pull(dplyr::filter(processed_100, Name_biomass == "CropA"), share),
    0.75
  )
  expect_equal(
    dplyr::pull(dplyr::filter(processed_100, Name_biomass == "CropB"), share),
    0.25
  )
  # code_200's only parent gets share 1, same as a single-source byproduct.
  expect_equal(
    dplyr::pull(dplyr::filter(out, Item == "code_200"), share),
    1
  )
})

test_that(".processing_item_shares drops excluded output items and unresolved parents", {
  local_mocked_bindings(
    get_processing_coefs = function(years) {
      tibble::tribble(
        ~polity_code,    ~item_cbs_code_to_process, ~item_cbs_code_processed, ~value_to_process,
        "ESP-1800-2025", 1L,                        100L,                     50,
        "ESP-1800-2025", 1L,                        300L,                     50,
        # code_4 has no Name_biomass in item_lookup below -- must be
        # dropped rather than leaving a Name_biomass = NA row.
        "ESP-1800-2025", 4L,                        400L,                     999
      )
    },
    add_item_cbs_name = function(table, code_column, name_column) {
      dplyr::mutate(
        table,
        "{name_column}" := paste0("code_", .data[[code_column]])
      )
    }
  )
  item_lookup <- tibble::tribble(
    ~Item, ~Name_biomass,
    "code_1", "CropA"
  )

  out <- .processing_item_shares(item_lookup, exclude_items = "code_300")

  expect_false("code_300" %in% out$Item)
  expect_true("code_100" %in% out$Item)
  expect_false("code_400" %in% out$Item)
})

test_that(".processing_item_shares resolves cached area_code tables via Boundary 1", {
  item_lookup <- tibble::tribble(
    ~Item,    ~Name_biomass,
    "code_1", "CropA",
    "code_2", "CropB"
  )
  stub_name <- function(table, code_column, name_column) {
    dplyr::mutate(
      table,
      "{name_column}" := paste0("code_", .data[[code_column]])
    )
  }
  out_polity <- local({
    local_mocked_bindings(
      get_processing_coefs = function(years) {
        tibble::tribble(
          ~year, ~polity_code,    ~item_cbs_code_to_process, ~item_cbs_code_processed, ~value_to_process,
          2000L, "ESP-1800-2025", 1L,                        100L,                     75,
          2000L, "ESP-1800-2025", 2L,                        100L,                     25,
          2000L, "FRA-1962-2025", 1L,                        100L,                     999
        )
      },
      add_item_cbs_name = stub_name
    )
    .processing_item_shares(item_lookup, exclude_items = character())
  })
  out_cached <- local({
    local_mocked_bindings(
      get_processing_coefs = function(years) {
        tibble::tribble(
          ~year, ~area_code, ~item_cbs_code_to_process, ~item_cbs_code_processed, ~value_to_process,
          2000L, 203L,       1L,                        100L,                     75,
          2000L, 203L,       2L,                        100L,                     25,
          2000L, 68L,        1L,                        100L,                     999
        )
      },
      add_item_cbs_name = stub_name
    )
    .processing_item_shares(item_lookup, exclude_items = character())
  })
  expect_identical(out_polity, out_cached)
})


# .add_national_n_balance ------------------------------------------------------

test_that(".add_national_n_balance sums provinces into a Spain row", {
  n_balance <- tibble::tribble(
    ~Province_name, ~Year, ~LandUse, ~Name_biomass, ~Irrig_cat, ~Prod_MgN, ~UsedResidue_MgN, ~GrazedWeeds_MgN,
    "Huesca", 2000, "Cropland", "Wheat", "Irrigated", 10, 1, 0,
    "Teruel", 2000, "Cropland", "Wheat", "Irrigated", 5, 2, 0
  )

  out <- .add_national_n_balance(n_balance)
  spain <- dplyr::filter(out, Province_name == "Spain")

  expect_equal(nrow(spain), 1)
  expect_equal(spain$Prod_MgN, 15)
  expect_equal(spain$UsedResidue_MgN, 3)
  # Provincial rows survive unchanged alongside the new Spain row.
  expect_equal(nrow(out), 3)
})


# .compute_irrigation_shares ----------------------------------------------

test_that(".compute_irrigation_shares falls back to 0.5 with no production", {
  n_balance_full <- tibble::tribble(
    ~Province_name, ~Year, ~LandUse, ~Name_biomass, ~Irrig_cat, ~Prod_MgN,
    "Huesca", 2000, "Cropland", "Wheat", "Irrigated", 30,
    "Huesca", 2000, "Cropland", "Wheat", "Rainfed", 10,
    "Huesca", 2000, "Cropland", "Barley", "Irrigated", 0,
    "Huesca", 2000, "Cropland", "Barley", "Rainfed", 0
  )

  out <- .compute_irrigation_shares(n_balance_full)
  wheat_irrig <- out |>
    dplyr::filter(Name_biomass == "Wheat", Irrig_cat == "Irrigated") |>
    dplyr::pull(share)
  barley_irrig <- out |>
    dplyr::filter(Name_biomass == "Barley", Irrig_cat == "Irrigated") |>
    dplyr::pull(share)

  expect_equal(wheat_irrig, 0.75)
  # Zero total production for Barley -> 50/50 fallback, not NaN or 0.
  expect_equal(barley_irrig, 0.5)
})


# create_grafs_plot_df (example) -----------------------------------------------

test_that("create_grafs_plot_df(example = TRUE) returns the documented schema", {
  out <- whep::create_grafs_plot_df(example = TRUE)

  expect_s3_class(out, "tbl_df")
  expect_setequal(
    names(out),
    c(
      "province",
      "year",
      "label",
      "data",
      "align",
      "arrowColor",
      "method_crop_allocation"
    )
  )
  expect_type(out$data, "character")
})


# .create_n_import_df ----------------------------------------------------------

test_that(".create_n_import_df labels, aggregates and aligns import flows", {
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      tibble::tribble(
        ~item, ~group,
        "Soybean cake", "Agro-industry",
        "Bovine Meat", "Livestock products",
        "Wheat and products", "Crop products"
      )
    }
  )

  prov <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Box, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Soybean cake", NA, "Agro-industry", "Outside", "livestock_rum", 40,
    "Huesca", 2000, "Soybean cake", NA, "Agro-industry", "Outside", "livestock_mono", 20,
    "Huesca", 2000, "Bovine Meat", NA, "Livestock", "Outside", "population_food", 15,
    "Huesca", 2000, "Wheat and products", NA, "Cropland", "Outside", "livestock_rum", 10,
    "Huesca", 2000, "Wheat and products", NA, "Cropland", "Synthetic", "Cropland", 60,
    "Huesca", 2000, "Wheat and products", NA, "Cropland", "Deposition", "Cropland", 5,
    "Huesca", 2000, "Wheat and products", NA, "Cropland", "Fixation", "Cropland", 8,
    "Huesca", 2000, "Wheat and products", NA, "Cropland", "People", "Cropland", 3,
    "Huesca", 2000, "Wheat and products", NA, "Cropland", "People", "population_other_uses", 7,
    "Huesca", 2000, "Wheat and products", NA, "Cropland", "Outside", "population_food", 12
  )

  out <- .create_n_import_df(prov)
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)
  align_of <- function(l) dplyr::pull(dplyr::filter(out, label == l), align)

  expect_equal(pick("{IMANOTR}"), 40)
  expect_equal(pick("{IMANOTM}"), 20)
  expect_equal(pick("{IMANOT}"), 60)
  expect_equal(pick("{IMPHUMANMEAT}"), 15)
  expect_equal(pick("{IMPHMANA}"), 15)
  expect_equal(pick("{IMPORT_ANIMALCR_RUM}"), 10)
  expect_equal(pick("{IMPORT_ANIMALCR}"), 10)
  expect_equal(pick("{SYNTHF}"), 60)
  expect_equal(pick("{SYNTHF_TOTAL}"), 60)
  expect_equal(pick("{OXDEPCROPS}"), 5)
  expect_equal(pick("{FIXCR}"), 8)
  expect_equal(pick("{FIX_DEP_CR}"), 13)
  # People-origin N to Cropland specifically is {ORGOT} (organic-other reuse).
  # {WASTEWATER} is not a destiny lookup at all -- it's the residual
  # .create_wastewater_surplus_df() computes -- so a People-origin row to any
  # other destiny (population_other_uses here) is simply unclassified.
  expect_equal(pick("{ORGOT}"), 3)
  expect_equal(pick("{CROP_POPIMPORT}"), 12)

  expect_equal(align_of("{CROP_POPIMPORT}"), "R")
  expect_equal(align_of("{IMANOTR}"), "R")
  expect_equal(align_of("{IMPORT_ANIMALCR}"), "R")
  expect_equal(align_of("{SYNTHF}"), "L")
  expect_equal(align_of("{ORGOT}"), "R")
  expect_equal(align_of("{IMPHUMANMEAT}"), "L")

  expect_false("{IMPORT_ANIMALCR_MONOG}" %in% out$label)
  expect_false("{WASTEWATER}" %in% out$label)
})


# .create_animal_losses_df -----------------------------------------------------

test_that(".create_animal_losses_df sums excreted N as animal losses", {
  # n_excretion_ygs reports excreted N directly in MgN (N_excr_MgN); it no
  # longer carries the Gross_Prod_GgN / Net_Prod_GgN pair.
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      tibble::tribble(
        ~Year, ~Province_name, ~Livestock_cat, ~N_excr_MgN,
        2000, "Huesca", "Cattle", 500,
        2000, "Huesca", "Pigs", 200
      )
    }
  )

  prov <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Box, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Bovine Meat", NA, "Livestock", "Livestock", "population_other_uses", 50
  )

  out <- .create_animal_losses_df(prov)
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)

  expect_equal(pick("{AN_LS}"), 700)
  expect_equal(pick("{AN_OTH}"), 50)
  expect_equal(pick("{AN_LS_OTH}"), 750)
  expect_true(all(out$align == "R"))
})


# .create_livestock_lu_df ------------------------------------------------------

test_that(".create_livestock_lu_df computes LU and million-LU per system", {
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      if (alias == "livestock_prod_ygps") {
        return(
          tibble::tribble(
            ~Province_name, ~Year, ~Livestock_cat, ~Stock_Number,
            "Huesca", 2000, "Cattle", 1000000,
            "Huesca", 2000, "Pigs", 2000000
          )
        )
      }
      tibble::tribble(
        ~Livestock_cat, ~LU_head, ~system,
        "Cattle", 0.8, "ruminant",
        "Pigs", 0.3, "monogastric"
      )
    }
  )

  out <- .create_livestock_lu_df()
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)

  expect_equal(pick("{RUMIANTSLU}"), 800000)
  expect_equal(pick("{RUMIANTSMLU}"), 0.8)
  expect_equal(pick("{MONOGLU}"), 600000)
  expect_equal(pick("{MONOGMLU}"), 0.6)
  expect_true(all(out$align == "R"))
})


# .create_n_input_df -----------------------------------------------------------

test_that(".create_n_input_df aggregates greenhouse, grass, area and km2", {
  n_balance <- tibble::tribble(
    ~Province_name, ~Year, ~LandUse, ~Irrig_cat, ~Area_ygpit_ha, ~Prod_MgN, ~UsedResidue_MgN, ~GrazedWeeds_MgN,
    "Huesca", 2000, "Cropland", "Greenhouse", 50, 4, 1, 0,
    "Huesca", 2000, "Cropland", "Irrigated", 100, 8, 2, 0,
    "Huesca", 2000, "Forest_low", NA, 500, 0, 0, 0
  )
  # {GREHN} now comes from prov_destiny_df (Origin == Cropland, Irrig_cat ==
  # Greenhouse), not from n_balance's Prod/Residue/Grazed columns.
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Origin, ~Irrig_cat, ~Destiny, ~MgN,
    "Huesca", 2000, "Cropland", "Greenhouse", "population_food", 9,
    "Huesca", 2000, "Cropland", "Greenhouse", "aquaculture", 2,
    "Huesca", 2000, "Cropland", "Irrigated", "population_food", 999
  )

  out <- .create_n_input_df(n_balance, prov_destiny_df)
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)

  expect_equal(pick("{GREHha}"), 50)
  expect_equal(pick("{GREHN}"), 9)
  expect_equal(pick("{HAGRASS}"), 500)
  expect_equal(pick("{HACULT}"), 150)
  expect_equal(pick("{KM2_PROVINCE}"), 6.5)
  expect_equal(pick("{GREHMha}"), 5e-05)
  expect_true(all(out$align == "L"))
})


# .rescale_grafs_labels --------------------------------------------------------

test_that(".rescale_grafs_labels divides N labels by 1000, leaves others", {
  df_final <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align, ~arrowColor,
    "Huesca", 2000, "{ARAiN}", "2000", "R", "",
    "Huesca", 2000, "{POPULATIONM}", "0.22", "L", "",
    "Huesca", 2000, "{KM2_PROVINCE}", "6.5", "L", ""
  )

  out <- .rescale_grafs_labels(df_final)
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)

  expect_equal(pick("{ARAiN}"), "2")
  expect_equal(pick("{POPULATIONM}"), "0.22")
  expect_equal(pick("{KM2_PROVINCE}"), "6.5")
  expect_type(out$data, "character")
})


# .add_spain_totals ------------------------------------------------------------

test_that(".add_spain_totals sums provinces into Spain for missing_labels", {
  df_final <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align, ~arrowColor,
    "Huesca", 2000, "{FORN}", "10", "R", "",
    "Teruel", 2000, "{FORN}", "5", "R", "",
    "Huesca", 2000, "{POPULATIONM}", "0.2", "L", "",
    "Teruel", 2000, "{POPULATIONM}", "0.1", "L", "",
    "Huesca", 2000, "{CROP_EXPORT}", "100", "L", ""
  )

  out <- .add_spain_totals(df_final)
  spain <- function(l) {
    dplyr::pull(dplyr::filter(out, province == "Spain", label == l), data)
  }

  expect_equal(spain("{FORN}"), "15")
  expect_equal(spain("{POPULATIONM}"), "0.3")
  expect_equal(
    nrow(dplyr::filter(out, province == "Spain", label == "{CROP_EXPORT}")),
    0
  )
  expect_equal(nrow(out), 7)
})


# .collapse_grafs_labels -------------------------------------------------------

test_that(".collapse_grafs_labels takes first for non-additive, sums additive", {
  df_final <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align, ~arrowColor,
    "Spain", 2000, "{POPULATIONM}", "0.2", "L", "",
    "Spain", 2000, "{POPULATIONM}", "0.3", "L", "",
    "Spain", 2000, "{FORN}", "10", "R", "",
    "Spain", 2000, "{FORN}", "5", "R", "",
    "Huesca", 2000, "{WIDTH_MAX}", "1500", "L", ""
  )

  out <- .collapse_grafs_labels(df_final)
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)

  expect_equal(pick("{POPULATIONM}"), "0.2")
  expect_equal(pick("{FORN}"), "15")
  expect_equal(pick("{WIDTH_MAX}"), "1500")
  expect_equal(nrow(out), 3)
  expect_true(all(out$arrowColor == ""))
})


# .create_livestock_surplus_df -------------------------------------------------

test_that(".create_livestock_surplus_df computes LIVGASLOSS as inputs - outputs", {
  df_all_flows <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align,
    "Huesca", 2000, "{CROPS_TO_LIVESTOCK}", "50", "L",
    "Huesca", 2000, "{GRASS_TO_LIVESTOCK}", "25", "L",
    "Huesca", 2000, "{LIVESTOCK_TO_HUMAN}", "20", "L",
    "Huesca", 2000, "{AN_OTH}", "5", "R",
    "Huesca", 2000, "{CROP_EXPORT}", "999", "L"
  )

  out <- .create_livestock_surplus_df(df_all_flows)

  expect_equal(unique(out$label), "{LIVGASLOSS}")
  expect_equal(out$data, 50)
  expect_equal(out$align, "R")
})

test_that(".create_livestock_surplus_df counts LVSTCK_INEDIBLE as output", {
  # LVSTCK_INEDIBLE (.create_livestock_inedible_df()) is the non-edible
  # remainder .split_food_inedible_loss() (n_prov_destiny.R) split out of
  # population_food -- it left Livestock like any other named output, so it
  # must count toward output or it would inflate LIVGASLOSS instead.
  df_all_flows <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align,
    "Huesca", 2000, "{CROPS_TO_LIVESTOCK}", "50", "L",
    "Huesca", 2000, "{LIVESTOCK_TO_HUMAN}", "20", "L",
    "Huesca", 2000, "{LVSTCK_INEDIBLE}", "5", "L"
  )

  out <- .create_livestock_surplus_df(df_all_flows)

  # input 50 - output (20 + 5 inedible) = 25, not 30.
  expect_equal(out$data, 25)
})


# .create_wastewater_surplus_df -------------------------------------------------

test_that(".create_wastewater_surplus_df computes consumption minus returned N", {
  df_all_flows <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align,
    "Huesca", 2000, "{CROPS_TO_POP}", "80", "L",
    "Huesca", 2000, "{LIVESTOCK_TO_HUMAN}", "20", "L",
    "Huesca", 2000, "{CROP_EXPORT}", "999", "L"
  )
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "People", "Cropland", 30,
    "Huesca", 2000, "People", "semi_natural_agroecosystems", 5,
    "Huesca", 2000, "People", "population_other_uses", 999,
    "Huesca", 2000, "Synthetic", "Cropland", 999
  )

  out <- .create_wastewater_surplus_df(df_all_flows, prov_destiny_df)

  # input totals 100 (80 crops-to-pop plus 20 livestock-to-human); returned
  # totals 35 (30 Cropland plus 5 semi_natural), leaving a residual of 65.
  expect_equal(unique(out$label), "{WASTEWATER}")
  expect_equal(out$data, 65)
  expect_equal(out$align, "R")
})

test_that(".create_wastewater_surplus_df ignores population_food_inedible", {
  # The inedible remainder now has its own arrows ({CRP_PROCLOSS},
  # {LVSTCK_INEDIBLE}) leaving Cropland/Livestock directly, so it must not
  # also inflate this residual -- it never reaches the population in the
  # model at all.
  df_all_flows <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align,
    "Huesca", 2000, "{CROPS_TO_POP}", "80", "L"
  )
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Cropland", "population_food_inedible", 999,
    "Huesca", 2000, "Livestock", "population_food_inedible", 999
  )

  out <- .create_wastewater_surplus_df(df_all_flows, prov_destiny_df)

  expect_equal(out$data, 80)
})

test_that(".create_wastewater_surplus_df treats a missing side as zero", {
  df_all_flows <- tibble::tibble(
    province = character(),
    year = numeric(),
    label = character(),
    data = character(),
    align = character()
  )
  prov_destiny_df <- tibble::tribble(
    ~Province_name, ~Year, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "People", "Cropland", 12
  )

  out <- .create_wastewater_surplus_df(df_all_flows, prov_destiny_df)

  # No consumption labels at all -> input = 0, returned = 12 -> data = -12.
  expect_equal(out$data, -12)
})


# .create_cropland_total_df ----------------------------------------------------

test_that(".create_cropland_total_df sums the four cropland-output labels", {
  df_flow <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align,
    "Huesca", 2000, "{CROP_EXPORT}", 100, "L",
    "Huesca", 2000, "{CROPS_TO_POP}", 40, "L",
    "Huesca", 2000, "{CROPS_TO_LIVESTOCK}", 50, "L",
    "Huesca", 2000, "{LIVESTOCK_TO_HUMAN}", 15, "L",
    "Spain", 2000, "{CROP_EXPORT}", 10, "L"
  )
  df_processing_losses <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align,
    "Huesca", 2000, "{CRP_PROCLOSS}", 20, "L"
  )

  out <- .create_cropland_total_df(df_flow, df_processing_losses)
  pick <- function(prov) {
    dplyr::pull(
      dplyr::filter(out, province == prov, label == "{CRPLNDTOTN}"),
      data
    )
  }

  # Huesca: export + pop + livestock + processing losses.
  expect_equal(pick("Huesca"), 210)
  expect_equal(pick("Spain"), 10)
  expect_true(all(out$align == "R"))
  expect_equal(unique(out$label), "{CRPLNDTOTN}")
})

test_that(".create_cropland_total_df counts CRP_PROCLOSS as-is", {
  # {CRP_PROCLOSS} (.create_processing_losses_df()) already folds in the
  # population_food_inedible remainder for Cropland-origin items, so
  # {CRPLNDTOTN} does not need its own separate add-back any more.
  df_flow <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align,
    "Huesca", 2000, "{CROPS_TO_POP}", 40, "L"
  )
  df_processing_losses <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align,
    "Huesca", 2000, "{CRP_PROCLOSS}", 10, "L"
  )

  out <- .create_cropland_total_df(df_flow, df_processing_losses)

  expect_equal(out$data[out$province == "Huesca"], 50)
})


# .fill_finalize_labels --------------------------------------------------------

test_that(".fill_finalize_labels injects meta rows and zero-fills missing", {
  df_combi <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align,
    "Huesca", 2000, "{CROP_EXPORT}", "100", "L"
  )

  out <- .fill_finalize_labels(df_combi)
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)
  align_of <- function(l) dplyr::pull(dplyr::filter(out, label == l), align)

  expect_equal(pick("{WIDTH_MAX}"), "1500")
  expect_equal(pick("{YEAR}"), "2000")
  expect_equal(pick("{PROVINCE_NAME}"), "Huesca")
  expect_equal(pick("{CRPNOLV}"), "0")
  expect_equal(pick("{IMPHUMHONEY}"), "0")
  expect_equal(pick("{CROP_EXPORT}"), "100")
  expect_equal(align_of("{WIDTH_MAX}"), "L")
  expect_equal(align_of("{NCONTCROP}"), "R")
})


# .combine_and_finalize_df -----------------------------------------------------

test_that(".combine_and_finalize_df binds flow dfs and finalizes", {
  empty <- tibble::tibble(
    province = character(),
    year = numeric(),
    label = character(),
    data = numeric(),
    align = character()
  )
  f1 <- tibble::tibble(
    province = "Huesca",
    year = 2000,
    label = "{CROP_EXPORT}",
    data = 100,
    align = "L"
  )
  f2 <- tibble::tibble(
    province = "Huesca",
    year = 2000,
    label = "{LV_EDBL}",
    data = 15,
    align = "L"
  )

  out <- .combine_and_finalize_df(
    crop_livestock_flows = f1,
    df_livestock = f2,
    df_lv_r_m = empty,
    df_crop_losses = empty,
    df_processing_losses = empty,
    df_animal_losses = empty,
    df_livestock_total = empty,
    df_livestock_surplus = empty,
    df_land_surplus = empty,
    df_livestock_inedible = empty
  )
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)

  expect_equal(names(out), c("province", "year", "label", "data", "align"))
  expect_equal(pick("{WIDTH_MAX}"), "1500")
  expect_true("{YEAR}" %in% out$label)
  expect_true("{PROVINCE_NAME}" %in% out$label)
  expect_equal(pick("{CROP_EXPORT}"), "100")
  expect_equal(pick("{LV_EDBL}"), "15")
})


# .create_milk_df --------------------------------------------------------------

test_that(".create_milk_df sums dairy items to LVST_MILK", {
  prov <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Box, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Milk - Excluding Butter", NA, "Livestock", "Livestock", "population_food", 12,
    "Huesca", 2000, "Butter, Ghee", NA, "Livestock", "Livestock", "population_food", 3,
    "Huesca", 2000, "Milk - Excluding Butter", NA, "Livestock", "Livestock", "export", 99,
    "Huesca", 2000, "Bovine Meat", NA, "Livestock", "Livestock", "population_food", 50
  )

  out <- .create_milk_df(prov)

  expect_equal(unique(out$label), "{LVST_MILK}")
  expect_equal(out$data, 15)
  expect_equal(out$align, "L")
})


# .create_livestock_export_df --------------------------------------------------

test_that(".create_livestock_export_df sums exported livestock N", {
  out <- .create_livestock_export_df(.fixture_prov_destiny())

  expect_equal(unique(out$label), "{LIVESTOCK_EXPORTED}")
  expect_equal(out$data, 8)
  expect_equal(out$align, "L")
})


# .create_livestock_inedible_df -------------------------------------------------

test_that(".create_livestock_inedible_df sums the non-edible remainder", {
  prov <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Box, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Bovine Meat", NA, "Livestock", "Livestock", "population_food_inedible", 6,
    "Huesca", 2000, "Bovine Meat", NA, "Livestock", "Livestock", "population_food", 40,
    # A Cropland-origin inedible row must not leak into the livestock total.
    "Huesca", 2000, "Wheat and products", NA, "Cropland", "Cropland", "population_food_inedible", 999
  )

  out <- .create_livestock_inedible_df(prov)

  expect_equal(unique(out$label), "{LVSTCK_INEDIBLE}")
  expect_equal(out$data, 6)
  expect_equal(out$align, "L")
})


# .create_processing_losses_df ---------------------------------------------------

test_that(".create_processing_losses_df sums processing losses and the inedible remainder", {
  prov <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Box, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Olives", NA, "Cropland", "Cropland", "processing_losses", 20,
    "Huesca", 2000, "Potato", NA, "Cropland", "Cropland", "population_food_inedible", 10,
    "Huesca", 2000, "Wheat and products", NA, "Cropland", "Cropland", "population_food", 40,
    # A Livestock-origin inedible row must not leak into the crop total.
    "Huesca", 2000, "Bovine Meat", NA, "Livestock", "Livestock", "population_food_inedible", 999
  )

  out <- .create_processing_losses_df(prov)

  expect_equal(unique(out$label), "{CRP_PROCLOSS}")
  expect_equal(out$data, 30)
  expect_equal(out$align, "L")
})


# .create_crop_losses_df -------------------------------------------------------

test_that(".create_crop_losses_df sums cropland other-uses to CRP_OTHUSES", {
  prov <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Box, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "Wheat and products", "Irrigated", "Cropland", "Cropland", "population_other_uses", 7,
    "Huesca", 2000, "Wheat and products", "Irrigated", "Cropland", "Cropland", "population_food", 40
  )

  out <- .create_crop_losses_df(prov)

  expect_equal(unique(out$label), "{CRP_OTHUSES}")
  expect_equal(out$data, 7)
  expect_equal(out$align, "L")
  expect_true(all(c("province", "year") %in% names(out)))
})


# .create_population_df --------------------------------------------------------

test_that(".create_population_df maps Pop_Mpeop_yg to POPULATIONM", {
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      tibble::tribble(
        ~Province_name, ~Year, ~Pop_Mpeop_yg,
        "Huesca", 2000, 0.22
      )
    }
  )

  out <- .create_population_df()

  expect_equal(unique(out$label), "{POPULATIONM}")
  expect_equal(out$data, 0.22)
  expect_equal(out$align, "L")
  expect_equal(names(out), c("province", "year", "label", "data", "align"))
})


# .select_flow_cols ------------------------------------------------------------

test_that(".select_flow_cols keeps the five canonical flow columns", {
  df <- tibble::tibble(
    province = "Huesca",
    year = 2000,
    label = "{X}",
    data = "1",
    align = "L",
    extra = "drop_me"
  )

  out <- .select_flow_cols(df)

  expect_equal(names(out), c("province", "year", "label", "data", "align"))
  expect_false("extra" %in% names(out))
})


# create_n_nat_destiny vocabulary contract -------------------------------------

test_that("create_n_nat_destiny(example) stays within the grafs filter vocab", {
  out <- whep::create_n_nat_destiny(example = TRUE)

  expect_true(all(
    unique(out$destiny) %in%
      c(
        "population_food",
        "population_other_uses",
        "livestock_rum",
        "livestock_mono",
        "aquaculture",
        "export",
        "Cropland",
        "semi_natural_agroecosystems"
      )
  ))
  expect_true(all(
    unique(out$origin) %in%
      c(
        "Cropland",
        "semi_natural_agroecosystems",
        "Livestock",
        "Fish",
        "Agro-industry",
        "Deposition",
        "Fixation",
        "Synthetic",
        "People",
        "Outside"
      )
  ))
  expect_true(all(
    unique(out$box) %in%
      c(
        "Cropland",
        "semi_natural_agroecosystems",
        "Livestock",
        "Fish",
        "Agro-industry",
        NA
      )
  ))
})


# .create_n_flow_df noise handling ---------------------------------------------

test_that(".create_n_flow_df drops unmapped rows without leaking NA labels", {
  prov <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Box, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2000, "X", NA, "Cropland", "Cropland", "export", 100,
    "Huesca", 2000, "X", NA, "Fish", "Fish", "export", 999
  )

  out <- .create_n_flow_df(prov)

  expect_false(any(is.na(out$label)))
  expect_equal(
    dplyr::pull(dplyr::filter(out, label == "{CROP_EXPORT}"), data),
    100
  )
})


# .rescale_grafs_labels: text tokens preserved -------------------------------

test_that(".rescale_grafs_labels preserves non-numeric label values", {
  df_final <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align, ~arrowColor,
    "Huesca", 2000, "{PROVINCE_NAME}", "Huesca", "L", "",
    "Huesca", 2000, "{YEAR}", "2000", "L", "",
    "Huesca", 2000, "{ARAiN}", "12340", "R", "",
    "Huesca", 2000, "{POPULATIONM}", "0.22", "L", ""
  )

  out <- .rescale_grafs_labels(df_final)
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)

  # {PROVINCE_NAME} must survive (as.numeric("Huesca") would give NA)
  expect_equal(pick("{PROVINCE_NAME}"), "Huesca")
  expect_equal(pick("{YEAR}"), "2000")
  expect_equal(pick("{ARAiN}"), "12.34")
  expect_equal(pick("{POPULATIONM}"), "0.22")
})


# assemble chain keeps meta rows intact end-to-end ---------------------------

test_that("rescale -> add_spain_totals -> collapse keeps meta rows", {
  df_final <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align, ~arrowColor,
    "Huesca", 2000, "{PROVINCE_NAME}", "Huesca", "L", "",
    "Huesca", 2000, "{YEAR}", "2000", "L", "",
    "Huesca", 2000, "{FORN}", "10", "R", "",
    "Teruel", 2000, "{FORN}", "5", "R", ""
  )

  out <- df_final |>
    .rescale_grafs_labels() |>
    .add_spain_totals() |>
    .collapse_grafs_labels()
  pick <- function(prov, l) {
    dplyr::pull(dplyr::filter(out, province == prov, label == l), data)
  }

  expect_equal(pick("Huesca", "{PROVINCE_NAME}"), "Huesca")
  expect_equal(pick("Huesca", "{YEAR}"), "2000")
  expect_setequal(
    names(out),
    c("province", "year", "label", "data", "align", "arrowColor")
  )
})


# .collapse_grafs_labels: non-additive with leading NA -----------------------

test_that(".collapse_grafs_labels returns first non-NA for non-additive labels", {
  df_final <- tibble::tribble(
    ~province, ~year, ~label, ~data, ~align, ~arrowColor,
    "Spain", 2000, "{FORha}", NA_character_, "R", "",
    "Spain", 2000, "{FORha}", "10", "R", ""
  )

  out <- .collapse_grafs_labels(df_final)

  expect_equal(nrow(out), 1)
  expect_equal(out$data, "10")
})


# .create_livestock_lu_df: single system present ------------------------------

test_that(".create_livestock_lu_df tolerates a single livestock system", {
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      if (alias == "livestock_prod_ygps") {
        return(
          tibble::tribble(
            ~Province_name, ~Year, ~Livestock_cat, ~Stock_Number,
            "Huesca", 2000, "Cattle", 1000000
          )
        )
      }
      tibble::tribble(
        ~Livestock_cat, ~LU_head, ~system,
        "Cattle", 0.8, "ruminant"
      )
    }
  )

  out <- .create_livestock_lu_df()
  pick <- function(l) dplyr::pull(dplyr::filter(out, label == l), data)

  expect_equal(pick("{RUMIANTSLU}"), 800000)
  expect_equal(pick("{MONOGLU}"), 0)
  expect_equal(pick("{MONOGMLU}"), 0)
})

.test_crop_support <- function(item, biomass, n_balance) {
  local_mocked_bindings(
    whep_read_file = function(...) {
      tibble::tibble(item = item, Name_biomass = biomass)
    },
    .processing_item_shares = function(item_lookup, exclude_items) {
      tibble::tibble(Item = item, Name_biomass = "Wheat", share = 1) |>
        dplyr::filter(!Item %in% exclude_items)
    }
  )
  .create_crop_type_n_df(
    tibble::tibble(
      Province_name = "Huesca",
      Year = 2000,
      Item = item,
      Irrig_cat = NA_character_,
      Origin = "Cropland",
      Destiny = "export",
      MgN = 20
    ),
    tibble::tibble(crop_type = "non_permanent", Name_biomass = "Wheat"),
    n_balance
  )
}

test_that("one observed irrigation regime cannot create byproduct nitrogen", {
  balance <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2000,
    LandUse = "Cropland",
    Name_biomass = "Wheat",
    Irrig_cat = "Irrigated",
    Prod_MgN = 50,
    UsedResidue_MgN = 0,
    GrazedWeeds_MgN = 0
  )
  out <- .test_crop_support("Wheat flour", "Flour", balance)
  expect_equal(sum(out$data[out$province == "Huesca"]), 20)
})

test_that("positive residue targets cannot disappear without local support", {
  balance <- tibble::tibble(
    Province_name = "Teruel",
    Year = 2000,
    LandUse = "Cropland",
    Name_biomass = "Wheat",
    Irrig_cat = "Irrigated",
    Prod_MgN = 50,
    UsedResidue_MgN = 5,
    GrazedWeeds_MgN = 0
  )
  expect_error(
    .test_crop_support("Straw", "Straw", balance),
    class = "whep_grafs_missing_support"
  )
})

test_that("GRAFS support joins resolve province aliases to period-valid codes", {
  targets <- tibble::tibble(Province_name = "Araba", Year = 2000, value = 2)
  support <- tibble::tibble(
    Province_name = "Araba/\u00c1lava (province of Spain)",
    Year = 2000,
    share = 1
  )
  out <- .grafs_join_support(targets, support)
  expect_equal(out$share, 1)
  expect_equal(out$Province_name, "Araba")
  keys <- .grafs_province_keys(tibble::tibble(
    Province_name = c("Tenerife", "Tenerife", "Tenerife"),
    Year = c(1859, 1926, 1927)
  ))
  expect_true(is.na(keys$reporting_polity_code[1]))
  expect_identical(keys$reporting_polity_code[2], "ESP-38-1927-2025")
  expect_identical(keys$reporting_polity_code[3], "ESP-38-1927-2025")
})

test_that("GRAFS rejects duplicate territorial support and invalid years", {
  target <- tibble::tibble(Province_name = "Araba", Year = 2000)
  support <- tibble::tibble(
    Province_name = c("Araba", "Araba/\u00c1lava (province of Spain)"),
    Year = 2000,
    share = c(0.5, 0.5)
  )
  expect_error(
    .grafs_join_support(target, support),
    class = "dplyr_error_join_relationship_many_to_one"
  )
  expect_error(
    .grafs_join_support(dplyr::mutate(target, Year = NA_real_), support),
    class = "whep_grafs_geography"
  )
})

test_that("residue allocation matches two names for the same province", {
  balance <- tibble::tibble(
    Province_name = "Huesca (province of Spain)",
    Year = 2000,
    LandUse = "Cropland",
    Name_biomass = "Wheat",
    Irrig_cat = "Irrigated",
    Prod_MgN = 50,
    UsedResidue_MgN = 5,
    GrazedWeeds_MgN = 0
  )
  out <- .test_crop_support("Straw", "Straw", balance)
  expect_equal(sum(out$data[out$province == "Huesca"]), 20)
})

test_that("crop processing allocation requires local year-specific support", {
  targets <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~MgN,
    "Huesca", 2020, "Flour", NA_character_, 12
  )
  support <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Name_biomass, ~Irrig_cat, ~support_n,
    "Huesca", 2020, "Flour", "Wheat", "Rainfed", 3,
    "Huesca", 2020, "Flour", "Maize", "Irrigated", 1,
    "Huesca", 2015, "Flour", "Maize", "Irrigated", 100
  )
  result <- whep:::.allocate_processing_origin(targets, support)
  expect_equal(sum(result$MgN), 12)
  expect_equal(
    result |> dplyr::filter(Name_biomass == "Wheat") |> dplyr::pull(MgN),
    9
  )
  expect_error(
    whep:::.allocate_processing_origin(
      dplyr::mutate(targets, Year = 2019),
      support
    ),
    class = "whep_grafs_missing_support"
  )
})

test_that("crop diagram retains supported greenhouse processing nitrogen", {
  local_mocked_bindings(whep_read_file = function(...) {
    tibble::tibble(item = "Flour", Name_biomass = "Flour")
  })
  flows <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2020,
    Item = "Flour",
    Irrig_cat = NA_character_,
    Origin = "Cropland",
    Destiny = "export",
    MgN = 12
  )
  balance <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2020,
    LandUse = "Cropland",
    Name_biomass = "Wheat",
    Irrig_cat = "Rainfed",
    Prod_MgN = 100,
    UsedResidue_MgN = 0,
    GrazedWeeds_MgN = 0
  )
  support <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Name_biomass, ~Irrig_cat, ~support_n,
    "Huesca", 2020, "Flour", "Wheat", "Rainfed", 3,
    "Huesca", 2020, "Flour", "Wheat", "Greenhouse", 1
  )
  lookup <- tibble::tibble(Name_biomass = "Wheat", crop_type = "non_permanent")
  out <- .create_crop_type_n_df(
    flows,
    lookup,
    balance,
    support,
    "processing_origin"
  )
  expect_equal(sum(out$data), 12)
  expect_equal(out |> dplyr::filter(label == "{GREHN}") |> dplyr::pull(data), 3)
  expect_error(
    .create_crop_type_n_df(
      flows,
      lookup,
      balance,
      dplyr::mutate(support, Year = 2019),
      "processing_origin"
    ),
    class = "whep_grafs_missing_support"
  )
})

test_that("crop category coverage cannot silently omit a positive target", {
  targets <- tibble::tribble(
    ~Province_name, ~Year, ~MgN,
    "Huesca", 2020, 12,
    "Teruel", 2020, 5
  )
  booked <- tibble::tribble(
    ~Province_name, ~Year, ~data,
    "Huesca", 2020, 9,
    "Huesca", 2020, 3
  )
  expect_error(
    whep:::.check_crop_type_coverage(targets, booked),
    class = "whep_grafs_missing_support"
  )
  expect_no_error(whep:::.check_crop_type_coverage(
    dplyr::filter(targets, Province_name == "Huesca"),
    booked
  ))
})
testthat::test_that("known crop regimes are retained in origin allocation", {
  targets <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2020,
    Item = "Straw",
    Irrig_cat = "Rainfed",
    MgN = 12
  )
  support <- tibble::tribble(
    ~Province_name, ~Year, ~Item,   ~Name_biomass, ~Irrig_cat, ~support_n,
    "Huesca",       2020,  "Straw", "Wheat",       "Rainfed",   3,
    "Huesca",       2020,  "Straw", "Maize",       "Irrigated", 1
  )
  out <- whep:::.allocate_processing_origin(targets, support)
  testthat::expect_equal(out$Irrig_cat, "Rainfed")
  testthat::expect_equal(out$MgN, 12)
})

testthat::test_that("crop categories retain each residue item origin", {
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      tibble::tribble(
        ~item,      ~Name_biomass,
        "Straw",    "Straw",
        "Firewood", "Average wood",
        "Brans",    "Brans"
      )
    },
    .package = "whep"
  )
  flows <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Irrig_cat, ~Origin, ~Destiny, ~MgN,
    "Huesca", 2020, "Straw",    "Rainfed",     "Cropland", "export", 10,
    "Huesca", 2020, "Firewood", "Rainfed",     "Cropland", "export", 20,
    "Huesca", 2020, "Brans",    NA_character_, "Cropland", "export",  6
  )
  support <- tibble::tribble(
    ~Province_name, ~Year, ~Item, ~Name_biomass, ~Irrig_cat, ~support_n,
    "Huesca", 2020, "Straw",    "Wheat", "Rainfed", 10,
    "Huesca", 2020, "Firewood", "Olive", "Rainfed", 20,
    "Huesca", 2020, "Brans",    "Wheat", "Rainfed",  6
  )
  balance <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2020,
    LandUse = "Cropland",
    Name_biomass = "Olive",
    Irrig_cat = "Rainfed",
    Prod_MgN = 100,
    UsedResidue_MgN = 100,
    GrazedWeeds_MgN = 0
  )
  lookup <- tibble::tribble(
    ~Name_biomass, ~crop_type,
    "Wheat",      "non_permanent",
    "Olive",      "permanent"
  )
  out <- whep:::.create_crop_type_n_df(
    flows,
    lookup,
    balance,
    support,
    "processing_origin"
  )
  testthat::expect_equal(
    out |> dplyr::filter(label == "{NPErN}") |> dplyr::pull(data),
    16
  )
  testthat::expect_equal(
    out |> dplyr::filter(label == "{PERrN}") |> dplyr::pull(data),
    20
  )
  testthat::expect_equal(sum(out$data), 36)
})
testthat::test_that("historical chicory root residue has a crop category", {
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      tibble::tibble(
        item = "Other crop residues",
        Name_biomass = "Other residues"
      )
    },
    .package = "whep"
  )
  flows <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2000,
    Item = "Other crop residues",
    Irrig_cat = "Rainfed",
    Origin = "Cropland",
    Destiny = "export",
    MgN = 12
  )
  support <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2000,
    Item = "Other crop residues",
    Name_biomass = "Chicory roots",
    Irrig_cat = "Rainfed",
    support_n = 12
  )
  balance <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2000,
    LandUse = "Cropland",
    Name_biomass = "Chicory roots",
    Irrig_cat = "Rainfed",
    Prod_MgN = 12,
    UsedResidue_MgN = 12,
    GrazedWeeds_MgN = 0
  )
  lookup <- tibble::tibble(
    Name_biomass = "Roots, other",
    crop_type = "non_permanent"
  )
  out <- whep:::.create_crop_type_n_df(
    flows,
    lookup,
    balance,
    support,
    "processing_origin"
  )
  testthat::expect_equal(
    out |> dplyr::filter(label == "{NPErN}") |> dplyr::pull(data),
    12
  )
})

testthat::test_that("GRAFS fast helpers preserve empty schemas, dt immutability, NA handling, and provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )

  # Empty .collapse_grafs_labels and all-NA additive group
  empty_df <- whep::whep_carry_access(
    tibble::tibble(
      province = character(),
      year = integer(),
      label = character(),
      data = character(),
      align = character(),
      arrowColor = character()
    ),
    tag
  )
  col_empty <- whep:::.collapse_grafs_labels(empty_df)
  testthat::expect_identical(nrow(col_empty), 0L)
  testthat::expect_identical(
    names(col_empty),
    c("province", "year", "label", "data", "align", "arrowColor")
  )
  testthat::expect_true(inherits(col_empty, "whep_restricted_tbl"))
  testthat::expect_null(attr(col_empty, ".internal.selfref"))

  mixed_dt <- data.table::data.table(
    province = c("Huesca", "Huesca", "Huesca", "Huesca"),
    year = c(2000L, 2000L, 2000L, 2000L),
    label = c("{FORN}", "{FORN}", "{PROVINCE_NAME}", "{CROP_EXPORT}"),
    data = c("10", "5", "Huesca", NA_character_),
    align = c("R", "R", "L", "L"),
    arrowColor = rep("", 4L)
  )
  snap_dt <- data.table::copy(mixed_dt)
  r_dt <- whep::whep_carry_access(mixed_dt, tag)

  rescaled <- whep:::.rescale_grafs_labels(r_dt)
  testthat::expect_identical(mixed_dt, snap_dt)
  testthat::expect_identical(whep::whep_data_access(rescaled), "restricted")

  collapsed <- whep:::.collapse_grafs_labels(r_dt)
  testthat::expect_identical(mixed_dt, snap_dt)
  testthat::expect_true(inherits(collapsed, "whep_restricted_tbl"))
  testthat::expect_null(attr(collapsed, ".internal.selfref"))
  testthat::expect_identical(
    collapsed$data[collapsed$label == "{FORN}"],
    "15"
  )
  testthat::expect_identical(
    collapsed$data[collapsed$label == "{PROVINCE_NAME}"],
    "Huesca"
  )
  testthat::expect_true(
    is.na(collapsed$data[collapsed$label == "{CROP_EXPORT}"])
  )

  # .grafs_province_keys and .grafs_join_support keep caller dt immutable
  x_dt <- data.table::data.table(
    Province_name = "Araba",
    Year = 2000L,
    value = 2
  )
  y_dt <- data.table::data.table(
    Province_name = "Araba/\u00c1lava (province of Spain)",
    Year = 2000L,
    share = 1
  )
  x_snap <- data.table::copy(x_dt)
  y_snap <- data.table::copy(y_dt)
  joined <- whep:::.grafs_join_support(x_dt, y_dt)
  testthat::expect_identical(x_dt, x_snap)
  testthat::expect_identical(y_dt, y_snap)
  testthat::expect_equal(joined$share, 1)

  # .compute_irrigation_shares and .compute_residue_shares empty + provenance
  empty_nb <- whep::whep_carry_access(
    tibble::tibble(
      Province_name = character(),
      Year = integer(),
      LandUse = character(),
      Name_biomass = character(),
      Irrig_cat = character(),
      Prod_MgN = numeric(),
      UsedResidue_MgN = numeric(),
      GrazedWeeds_MgN = numeric()
    ),
    tag
  )
  irr_empty <- whep:::.compute_irrigation_shares(empty_nb)
  res_empty <- whep:::.compute_residue_shares(
    empty_nb,
    tibble::tibble(crop_type = "non_permanent", Name_biomass = "Wheat")
  )
  testthat::expect_identical(nrow(irr_empty), 0L)
  testthat::expect_identical(nrow(res_empty), 0L)
  testthat::expect_true(inherits(irr_empty, "whep_restricted_tbl"))
  testthat::expect_true(inherits(res_empty, "whep_restricted_tbl"))
})

# ---- Expanded coverage: end-to-end, conservation, branches & edge cases ------

.grafs_e2e_mocks <- function(restrict = "none") {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  prov_rows <- tibble::tribble(
    ~Province_name, ~Year, ~Item,                ~Irrig_cat,   ~Box,      ~Origin,     ~Destiny,                   ~MgN,
    "Huesca",       2000L, "Wheat and products", "Rainfed",    "Cropland","Cropland",  "export",                   100,
    "Huesca",       2000L, "Wheat and products", "Rainfed",    "Cropland","Cropland",  "population_food",           40,
    "Huesca",       2000L, "Wheat and products", "Rainfed",    "Cropland","Cropland",  "livestock_rum",             30,
    "Huesca",       2000L, "Flour",              NA_character_,"Cropland","Cropland",  "population_food",           20,
    "Huesca",       2000L, "Tomatoes",           "Greenhouse", "Cropland","Cropland",  "population_food",           10,
    "Huesca",       2000L, "Wheat and products", "Rainfed",    "Cropland","Cropland",  "population_food_inedible",   5,
    "Huesca",       2000L, "Wheat and products", "Rainfed",    "Cropland","Synthetic", "Cropland",                 250,
    "Huesca",       2000L, "Bovine Meat",        NA_character_,"Livestock","Livestock","population_food",           15,
    "Huesca",       2000L, "Bovine Meat",        NA_character_,"Livestock","Livestock","population_food_inedible",   3,
    "Huesca",       2000L, "Bovine Meat",        NA_character_,"Livestock","Livestock","export",                     5,
    "Huesca",       2000L, "Wheat and products", NA_character_,"Cropland","People",    "Cropland",                   8,
    "Teruel",       2000L, "Wheat and products", "Rainfed",    "Cropland","Cropland",  "export",                    50,
    "Teruel",       2000L, "Wheat and products", "Rainfed",    "Cropland","Synthetic", "Cropland",                  80
  )
  spain_rows <- prov_rows |>
    dplyr::summarise(
      MgN = sum(.data$MgN),
      .by = c("Year", "Item", "Irrig_cat", "Box", "Origin", "Destiny")
    ) |>
    dplyr::mutate(Province_name = "Spain")
  flows <- dplyr::bind_rows(prov_rows, spain_rows)

  # Flour splits 75% Rainfed Wheat (15 MgN) + 25% Greenhouse Tomato (5 MgN).
  sup_prov <- tibble::tribble(
    ~Province_name, ~Year, ~Item,   ~Name_biomass, ~Irrig_cat,   ~support_n,
    "Huesca",       2000L, "Flour", "Wheat",       "Rainfed",    15,
    "Huesca",       2000L, "Flour", "Tomato",      "Greenhouse",  5
  )
  sup_nat <- dplyr::mutate(sup_prov, Province_name = "Spain")
  support <- dplyr::bind_rows(sup_prov, sup_nat)

  n_bal <- tibble::tribble(
    ~Province_name, ~Year, ~LandUse,     ~Name_biomass, ~Irrig_cat,   ~Area_ygpit_ha, ~Prod_MgN, ~UsedResidue_MgN, ~GrazedWeeds_MgN,
    "Huesca",       2000L, "Cropland",   "Wheat",       "Rainfed",    1000,           150,       20,               0,
    "Huesca",       2000L, "Cropland",   "Tomato",      "Greenhouse",   50,            10,        0,               0,
    "Huesca",       2000L, "Forest_low", "Oak",         NA_character_,2000,            12,        0,               3,
    "Teruel",       2000L, "Cropland",   "Wheat",       "Rainfed",     500,            50,        5,               0,
    "Teruel",       2000L, "Forest_low", "Oak",         NA_character_,1000,             5,        0,               0
  )

  if (restrict == "flows") {
    flows <- whep::whep_carry_access(flows, tag)
  }
  if (restrict == "n_bal") {
    n_bal <- whep::whep_carry_access(n_bal, tag)
  }

  list(flows = flows, support = support, n_bal = n_bal)
}

testthat::test_that("create_grafs_plot_df(example = FALSE) conserves GRAFS balances end-to-end", {
  m <- .grafs_e2e_mocks()
  testthat::local_mocked_bindings(
    .combine_prov_nat_destiny = function(return_support = FALSE) {
      if (return_support) {
        list(flows = m$flows, processing_support = m$support)
      } else {
        m$flows
      }
    },
    .processing_item_shares = function(...) {
      tibble::tribble(
        ~Item,   ~Name_biomass, ~share,
        "Flour", "Wheat",       1
      )
    },
    whep_read_file = function(alias) {
      switch(
        alias,
        n_balance_ygpit_all = m$n_bal,
        grafs_crop_categories = tibble::tribble(
          ~crop_type,      ~Name_biomass,
          "non_permanent", "Wheat",
          "horticulture",  "Tomato"
        ),
        codes_coefs_items_full = tibble::tribble(
          ~item,                ~Name_biomass, ~group,
          "Wheat and products", "Wheat",       "Crop products",
          "Flour",              "Flour",       "Crop products",
          "Tomatoes",           "Tomato",      "Crop products",
          "Bovine Meat",        "Bovine Meat", "Livestock products"
        ),
        livestock_prod_ygps = tibble::tribble(
          ~Province_name, ~Year, ~Livestock_cat, ~Stock_Number,
          "Huesca",       2000L, "Cattle",       10000
        ),
        livestock_units = tibble::tribble(
          ~Livestock_cat, ~LU_head, ~system,
          "Cattle",       0.8,      "ruminant"
        ),
        population_yg = tibble::tribble(
          ~Province_name, ~Year, ~Pop_Mpeop_yg,
          "Huesca",       2000L, 0.22,
          "Teruel",       2000L, 0.14
        ),
        n_excretion_ygs = tibble::tribble(
          ~Year, ~Province_name, ~Livestock_cat, ~N_excr_MgN,
          2000L, "Huesca",       "Cattle",       40,
          2000L, "Teruel",       "Cattle",       10
        )
      )
    },
    .package = "whep"
  )

  # Invalid method_crop_allocation aborts loudly.
  testthat::expect_error(
    whep::create_grafs_plot_df(
      example = FALSE,
      method_crop_allocation = "unknown_method"
    )
  )

  out_po <- whep::create_grafs_plot_df(
    example = FALSE,
    method_crop_allocation = "processing_origin"
  )
  testthat::expect_identical(
    unique(out_po$method_crop_allocation),
    "processing_origin"
  )
  testthat::expect_false(vctrs::vec_duplicate_any(out_po[c(
    "province",
    "year",
    "label"
  )]))

  num <- function(df, prov, lbl) {
    as.numeric(df$data[df$province == prov & df$label == lbl])
  }
  txt <- function(df, prov, lbl) {
    df$data[df$province == prov & df$label == lbl]
  }

  # Exact Huesca GRAFS conservation (all N values rescaled MgN -> GgN / 1000):
  # Cropland total = 100 + (40 + 20 + 10) + 30 + 5 = 205 MgN = 0.205 GgN.
  # Crop types: NPErN = (175 + 15) / 1000 = 0.190; GREHN = (10 + 5) / 1000 = 0.015.
  testthat::expect_equal(num(out_po, "Huesca", "{CRPLNDTOTN}"), 0.205)
  testthat::expect_equal(num(out_po, "Huesca", "{NPErN}"), 0.190)
  testthat::expect_equal(num(out_po, "Huesca", "{GREHN}"), 0.015)
  testthat::expect_equal(
    num(out_po, "Huesca", "{NPErN}") + num(out_po, "Huesca", "{GREHN}"),
    num(out_po, "Huesca", "{CRPLNDTOTN}")
  )
  # Cropland surplus = (250 - 205) / 1000 = 0.045 GgN.
  testthat::expect_equal(num(out_po, "Huesca", "{CROP_SURPLUS}"), 0.045)
  # Livestock gaseous loss = (30 - (15 + 3 + 5)) / 1000 = 0.007 GgN.
  testthat::expect_equal(num(out_po, "Huesca", "{LIVGASLOSS}"), 0.007)
  # Wastewater = ((40 + 20 + 10 + 15) - 8) / 1000 = 0.077 GgN.
  testthat::expect_equal(num(out_po, "Huesca", "{WASTEWATER}"), 0.077)
  # Non-N labels stay unscaled (population, width, province/year text).
  testthat::expect_equal(num(out_po, "Huesca", "{POPULATIONM}"), 0.22)
  testthat::expect_identical(txt(out_po, "Huesca", "{WIDTH_MAX}"), "1500")
  testthat::expect_identical(txt(out_po, "Huesca", "{PROVINCE_NAME}"), "Huesca")
  testthat::expect_identical(txt(out_po, "Huesca", "{YEAR}"), "2000")

  # Spain totals sum provincial values for missing_labels without rescaling twice.
  testthat::expect_equal(num(out_po, "Spain", "{POPULATIONM}"), 0.36)
  testthat::expect_equal(num(out_po, "Spain", "{FORN}"), 0.020)
  testthat::expect_equal(num(out_po, "Spain", "{AN_LS}"), 0.050)
  testthat::expect_equal(num(out_po, "Spain", "{CRPLNDTOTN}"), 0.255)

  # pooled_equal routes Flour 100% to Rainfed Wheat (no greenhouse split).
  out_pe <- whep::create_grafs_plot_df(
    example = FALSE,
    method_crop_allocation = "pooled_equal"
  )
  testthat::expect_identical(
    unique(out_pe$method_crop_allocation),
    "pooled_equal"
  )
  testthat::expect_equal(num(out_pe, "Huesca", "{NPErN}"), 0.195)
  testthat::expect_equal(num(out_pe, "Huesca", "{GREHN}"), 0.010)
  testthat::expect_equal(
    num(out_pe, "Huesca", "{NPErN}") + num(out_pe, "Huesca", "{GREHN}"),
    num(out_pe, "Huesca", "{CRPLNDTOTN}")
  )
})

testthat::test_that("create_grafs_plot_df(example = FALSE) carries restricted provenance from flows and n_balance", {
  for (which_r in c("flows", "n_bal")) {
    m <- .grafs_e2e_mocks(restrict = which_r)
    testthat::local_mocked_bindings(
      .combine_prov_nat_destiny = function(return_support = FALSE) {
        list(flows = m$flows, processing_support = m$support)
      },
      whep_read_file = function(alias) {
        switch(
          alias,
          n_balance_ygpit_all = m$n_bal,
          grafs_crop_categories = tibble::tribble(
            ~crop_type,      ~Name_biomass,
            "non_permanent", "Wheat",
            "horticulture",  "Tomato"
          ),
          codes_coefs_items_full = tibble::tribble(
            ~item,                ~Name_biomass, ~group,
            "Wheat and products", "Wheat",       "Crop products",
            "Flour",              "Flour",       "Crop products",
            "Tomatoes",           "Tomato",      "Crop products",
            "Bovine Meat",        "Bovine Meat", "Livestock products"
          ),
          livestock_prod_ygps = tibble::tribble(
            ~Province_name, ~Year, ~Livestock_cat, ~Stock_Number,
            "Huesca",       2000L, "Cattle",       10000
          ),
          livestock_units = tibble::tribble(
            ~Livestock_cat, ~LU_head, ~system,
            "Cattle",       0.8,      "ruminant"
          ),
          population_yg = tibble::tribble(
            ~Province_name, ~Year, ~Pop_Mpeop_yg,
            "Huesca",       2000L, 0.22
          ),
          n_excretion_ygs = tibble::tribble(
            ~Year, ~Province_name, ~Livestock_cat, ~N_excr_MgN,
            2000L, "Huesca",       "Cattle",       40
          )
        )
      },
      .package = "whep"
    )
    out <- whep::create_grafs_plot_df(
      example = FALSE,
      method_crop_allocation = "processing_origin"
    )
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
  }
})

testthat::test_that(".combine_prov_nat_destiny and .grafs_destiny_bundle assemble provincial and Spain rows", {
  # return_support = FALSE drops any Spain row from prov and binds national.
  testthat::local_mocked_bindings(
    create_n_prov_destiny = function() {
      tibble::tribble(
        ~year, ~province_name, ~item,   ~irrig_cat, ~box,      ~origin,    ~destiny, ~mg_n,
        2000L, "Huesca",       "Wheat", "Rainfed",  "Cropland","Cropland", "export", 10,
        2000L, "Spain",        "Wheat", "Rainfed",  "Cropland","Cropland", "export", 999
      )
    },
    create_n_nat_destiny = function() {
      tibble::tribble(
        ~year, ~province_name, ~item,   ~irrig_cat, ~box,      ~origin,    ~destiny, ~mg_n,
        2000L, "National",     "Wheat", "Rainfed",  "Cropland","Cropland", "export", 25
      )
    },
    .package = "whep"
  )
  combined <- whep:::.combine_prov_nat_destiny(return_support = FALSE)
  testthat::expect_identical(combined$Province_name, c("Huesca", "Spain"))
  testthat::expect_equal(combined$MgN, c(10, 25))

  # return_support = TRUE delegates to .grafs_destiny_bundle(), excluding
  # "National" from provincial flows and summing support_n into "Spain".
  testthat::local_mocked_bindings(
    .build_n_prov_destiny_raw = function(return_support = FALSE) {
      list(
        flows = tibble::tribble(
          ~province_name, ~year, ~item,   ~irrig_cat, ~box,      ~origin,    ~destiny,          ~mg_n,
          "Huesca",       2000L, "Wheat", "Rainfed",  "Cropland","Cropland", "population_food", 100,
          "Teruel",       2000L, "Wheat", "Rainfed",  "Cropland","Cropland", "population_food",  50,
          "National",     2000L, "Wheat", "Rainfed",  "Cropland","Cropland", "population_food", 150
        ),
        processing_support = tibble::tribble(
          ~Province_name, ~Year, ~Item,   ~Name_biomass, ~Irrig_cat, ~support_n,
          "Huesca",       2000L, "Flour", "Wheat",       "Rainfed",  10,
          "Teruel",       2000L, "Flour", "Wheat",       "Rainfed",   5
        )
      )
    },
    .assemble_n_nat_destiny = function(raw_flows) {
      dplyr::filter(raw_flows, .data$province_name == "National")
    },
    .split_food_inedible_loss = function(df) df,
    .package = "whep"
  )
  bundle <- whep:::.combine_prov_nat_destiny(return_support = TRUE)
  testthat::expect_setequal(
    bundle$flows$Province_name,
    c("Huesca", "Teruel", "Spain")
  )
  testthat::expect_equal(
    bundle$flows$MgN[bundle$flows$Province_name == "Spain"],
    150
  )
  testthat::expect_equal(
    bundle$processing_support$support_n[
      bundle$processing_support$Province_name == "Spain"
    ],
    15
  )
})

testthat::test_that(".assemble_grafs_df drops NA keys, handles empty inputs, and carries access", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  comp_a <- tibble::tribble(
    ~province,     ~year, ~label,    ~data, ~align,
    "Huesca",      2000L, "{FORN}",  2000,  "R",
    "Teruel",      2000L, "{FORN}",  1000,  "R",
    NA_character_, 2000L, "{FORN}",  9999,  "R",
    "Huesca",      NA,    "{FORN}",  9999,  "R"
  )
  comp_b <- whep::whep_carry_access(
    tibble::tribble(
      ~province, ~year, ~label,          ~data,  ~align,
      "Huesca",  2000L, "{POPULATIONM}", "0.22", "L"
    ),
    tag
  )
  out <- whep:::.assemble_grafs_df(list(a = comp_a, b = comp_b))
  testthat::expect_false(anyNA(out$province))
  testthat::expect_false(anyNA(out$year))
  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  # FORN rescaled (/ 1000) and summed into Spain = 2 + 1 = 3.
  testthat::expect_equal(
    as.numeric(out$data[out$province == "Spain" & out$label == "{FORN}"]),
    3
  )
  testthat::expect_true(all(out$arrowColor == ""))

  empty_c <- whep::whep_carry_access(
    tibble::tibble(
      province = character(),
      year = integer(),
      label = character(),
      data = numeric(),
      align = character()
    ),
    tag
  )
  out_empty <- whep:::.assemble_grafs_df(list(a = empty_c))
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(
    names(out_empty),
    c("province", "year", "label", "data", "align", "arrowColor")
  )
  testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")
})

testthat::test_that(".create_n_import_df covers all import, dairy, egg, fish, and grass soil-input branches", {
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      tibble::tribble(
        ~item,                    ~group,
        "Milk - Excluding Butter","Livestock products",
        "Eggs",                   "Livestock products",
        "Marine fish",            "Fish",
        "Barley",                 "Primary crops"
      )
    },
    .package = "whep"
  )
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  prov <- whep::whep_carry_access(
    tibble::tribble(
      ~Province_name, ~Year, ~Item,                    ~Irrig_cat,   ~Box,                         ~Origin,      ~Destiny,                      ~MgN,
      "Huesca",       2000L, "Milk - Excluding Butter",NA_character_,"Livestock",                  "Outside",    "population_food",             10,
      "Huesca",       2000L, "Eggs",                   NA_character_,"Livestock",                  "Outside",    "population_food",              4,
      "Huesca",       2000L, "Marine fish",            NA_character_,"Fish",                       "Outside",    "population_food",              6,
      "Huesca",       2000L, "Barley",                 NA_character_,"Cropland",                   "Outside",    "livestock_mono",              12,
      "Huesca",       2000L, "Holm oak",               NA_character_,NA_character_,                "Outside",    "livestock_rum",                3,
      "Huesca",       2000L, "Fallow",                 NA_character_,NA_character_,                "Livestock",  "Cropland",                    20,
      "Huesca",       2000L, "Unlisted item",          NA_character_,"semi_natural_agroecosystems","Livestock",  "semi_natural_agroecosystems",  7,
      "Huesca",       2000L, "Unlisted item",          NA_character_,"semi_natural_agroecosystems","Deposition", "semi_natural_agroecosystems",  5,
      "Huesca",       2000L, "Unlisted item",          NA_character_,"semi_natural_agroecosystems","Fixation",   "semi_natural_agroecosystems",  9,
      "Huesca",       2000L, "Unlisted item",          NA_character_,"semi_natural_agroecosystems","Synthetic",  "semi_natural_agroecosystems",  2,
      "Teruel",       2000L, "Eggs",                   NA_character_,"Livestock",                  "Outside",    "population_food",              1
    ),
    tag
  )
  out <- whep:::.create_n_import_df(prov)
  testthat::expect_identical(whep::whep_data_access(out), "restricted")

  pick <- function(p, l) {
    out$data[out$province == p & out$label == l]
  }
  testthat::expect_equal(pick("Huesca", "{IMPHUMMILK}"), 10)
  testthat::expect_equal(pick("Huesca", "{IMPHUMANEGGS}"), 4)
  testthat::expect_equal(pick("Huesca", "{IMPHUMFISH}"), 6)
  testthat::expect_equal(pick("Huesca", "{IMPHMANA}"), 20)
  testthat::expect_equal(pick("Huesca", "{IMPORT_ANIMALCR_MONOG}"), 12)
  testthat::expect_equal(pick("Huesca", "{IMPORT_ANIMALCR_RUM}"), 3)
  testthat::expect_equal(pick("Huesca", "{IMPORT_ANIMALCR}"), 15)
  testthat::expect_equal(pick("Huesca", "{LIVESTOCK_TO_CROPS}"), 20)
  testthat::expect_equal(pick("Huesca", "{LIVESTOCK_TO_GRASS}"), 7)
  testthat::expect_equal(pick("Huesca", "{OXDEPGRASS}"), 5)
  testthat::expect_equal(pick("Huesca", "{FIXGR}"), 9)
  testthat::expect_equal(pick("Huesca", "{SYF_GRASS}"), 2)
  testthat::expect_equal(pick("Huesca", "{FIX_DEP_GRASS}"), 14)
  # Grid completion zero-fills labels absent in Teruel.
  testthat::expect_equal(pick("Teruel", "{IMPHUMMILK}"), 0)
  testthat::expect_equal(pick("Teruel", "{IMPHUMANEGGS}"), 1)
})

testthat::test_that(".create_land_area_df, .create_n_input_df, and .complete_grafs_crop_types cover edge paths", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  nb <- whep::whep_carry_access(
    tibble::tribble(
      ~Province_name, ~Year, ~LandUse,     ~Name_biomass, ~Irrig_cat,   ~Area_ygpit_ha, ~Prod_MgN, ~UsedResidue_MgN, ~GrazedWeeds_MgN,
      "Huesca",       2000L, "Cropland",   "Olive",       "Irrigated",  1000,           10,        2,                1,
      "Huesca",       2000L, "Cropland",   "Olive",       "Rainfed",    2000,            5,        1,                0,
      "Huesca",       2000L, "Cropland",   "Tomato",      "Irrigated",   500,            8,        2,                0,
      "Huesca",       2000L, "Cropland",   "Tomato",      "Rainfed",     250,            3,        1,                0,
      "Huesca",       2000L, "Cropland",   "Wheat",       "Irrigated",  3000,           20,        5,                0,
      "Huesca",       2000L, "Cropland",   "Wheat",       "Rainfed",    4000,           15,        3,                0,
      "Huesca",       2000L, "Dehesa",     "Oak",         NA_character_,5000,            6,        0,                4
    ),
    tag
  )
  area_out <- whep:::.create_land_area_df(
    nb,
    forest_land = c("Forest_low", "Forest_high", "Dehesa"),
    permanent_biomass = "Olive",
    horticulture_biomass = "Tomato",
    non_permanent_biomass = "Wheat"
  )
  testthat::expect_identical(nrow(area_out), 17L)
  testthat::expect_identical(whep::whep_data_access(area_out), "restricted")
  ap <- function(l) area_out$data[area_out$label == l]
  testthat::expect_equal(ap("{FORha}"), 5000)
  testthat::expect_equal(ap("{FORMha}"), 5000 / 1e6)
  testthat::expect_equal(ap("{FORN}"), 10)
  testthat::expect_equal(ap("{HORiN}"), 10)
  testthat::expect_equal(ap("{HORrN}"), 4)
  testthat::expect_equal(ap("{PERiMha}"), ap("{PERiha}") / 1e6)
  testthat::expect_equal(ap("{PERrMha}"), ap("{PERrha}") / 1e6)
  testthat::expect_equal(ap("{NPEiMha}"), ap("{NPEiha}") / 1e6)
  testthat::expect_equal(ap("{NPErMha}"), ap("{NPErha}") / 1e6)

  # Non-matching LandUse yields 0-row schema preserving restricted provenance.
  area_empty <- whep:::.create_land_area_df(
    dplyr::mutate(nb, LandUse = "Urban"),
    forest_land = c("Forest_low", "Forest_high", "Dehesa"),
    permanent_biomass = "Olive",
    horticulture_biomass = "Tomato",
    non_permanent_biomass = "Wheat"
  )
  testthat::expect_identical(nrow(area_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(area_empty), "restricted")

  # .create_n_input_df with 0-row n_balance still emits {GREHN} from destiny.
  pd_gh <- whep::whep_carry_access(
    tibble::tribble(
      ~Province_name, ~Year, ~Origin,    ~Irrig_cat,   ~Destiny,          ~MgN,
      "Huesca",       2000L, "Cropland", "Greenhouse", "population_food", 14
    ),
    tag
  )
  inp_empty_nb <- whep:::.create_n_input_df(nb[0L, ], pd_gh)
  testthat::expect_identical(inp_empty_nb$label, "{GREHN}")
  testthat::expect_equal(inp_empty_nb$data, 14)
  testthat::expect_identical(whep::whep_data_access(inp_empty_nb), "restricted")

  # .complete_grafs_crop_types keeps an explicit Chicory roots entry intact.
  existing_lu <- tibble::tibble(
    Name_biomass = "Chicory roots",
    crop_type = "permanent"
  )
  kept_lu <- whep:::.complete_grafs_crop_types(existing_lu)
  testthat::expect_identical(kept_lu, existing_lu)
  filled_lu <- whep:::.complete_grafs_crop_types(
    tibble::tibble(Name_biomass = "Wheat", crop_type = "non_permanent")
  )
  testthat::expect_true("Chicory roots" %in% filled_lu$Name_biomass)
})

testthat::test_that(".allocate_processing_origin, .crop_origin_shares, and .create_crop_type_n_df guard errors and conserve mass", {
  targets <- tibble::tribble(
    ~Province_name, ~Year, ~Item,   ~Irrig_cat,   ~MgN,
    "Huesca",       2020L, "Flour", NA_character_, 12,
    "Huesca",       2020L, "Straw", "Rainfed",      8
  )
  support <- tibble::tribble(
    ~Province_name, ~Year, ~Item,   ~Name_biomass, ~Irrig_cat, ~support_n,
    "Huesca",       2020L, "Flour", "Wheat",       "Rainfed",  3,
    "Huesca",       2020L, "Flour", "Maize",       "Irrigated",1,
    "Huesca",       2020L, "Straw", "Wheat",       "Rainfed",  4,
    "Huesca",       2020L, "Straw", "Maize",       "Irrigated",4
  )

  # NULL support aborts with whep_grafs_missing_support.
  testthat::expect_error(
    whep:::.allocate_processing_origin(targets, NULL),
    class = "whep_grafs_missing_support"
  )

  # Zero total support_n produces NaN share -> aborts for positive MgN.
  zero_sup <- dplyr::mutate(support, support_n = 0)
  testthat::expect_error(
    whep:::.allocate_processing_origin(targets, zero_sup),
    class = "whep_grafs_missing_support"
  )

  # Mixed unknown + known Irrig_cat targets allocate simultaneously and conserve
  # exact total MgN (12 + 8 = 20).
  alloc <- whep:::.allocate_processing_origin(targets, support)
  testthat::expect_equal(sum(alloc$MgN), 20)
  testthat::expect_equal(alloc$MgN[alloc$Item == "Straw"], 8)
  testthat::expect_identical(alloc$Irrig_cat[alloc$Item == "Straw"], "Rainfed")

  # Empty targets & empty support return valid 0-row schemas; provenance stays.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  alloc_empty <- whep:::.allocate_processing_origin(targets[0L, ], support)
  testthat::expect_identical(nrow(alloc_empty), 0L)
  testthat::expect_true("Name_biomass" %in% names(alloc_empty))
  sh_empty <- whep:::.crop_origin_shares(support[0L, ], FALSE)
  testthat::expect_identical(nrow(sh_empty), 0L)
  testthat::expect_true("share" %in% names(sh_empty))
  sh_r <- whep:::.crop_origin_shares(
    whep::whep_carry_access(support, tag),
    FALSE
  )
  testthat::expect_identical(whep::whep_data_access(sh_r), "restricted")

  # Unclassified processed crop origin & primary crop with missing Irrig_cat
  # both abort under processing_origin.
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      tibble::tribble(
        ~item,   ~Name_biomass,
        "Flour", "Flour",
        "Wheat", "Wheat"
      )
    },
    .package = "whep"
  )
  nb <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2020L,
    LandUse = "Cropland",
    Name_biomass = "Wheat",
    Irrig_cat = "Rainfed",
    Prod_MgN = 10,
    UsedResidue_MgN = 0,
    GrazedWeeds_MgN = 0
  )
  lookup <- tibble::tibble(Name_biomass = "Wheat", crop_type = "non_permanent")

  bad_proc_flows <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2020L,
    Item = "Flour",
    Irrig_cat = NA_character_,
    Origin = "Cropland",
    Destiny = "export",
    MgN = 10
  )
  bad_proc_sup <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2020L,
    Item = "Flour",
    Name_biomass = "UnknownCrop",
    Irrig_cat = "Rainfed",
    support_n = 10
  )
  testthat::expect_error(
    whep:::.create_crop_type_n_df(
      bad_proc_flows,
      lookup,
      nb,
      bad_proc_sup,
      "processing_origin"
    ),
    class = "whep_grafs_missing_support"
  )

  # Primary crop with Irrig_cat = NA is caught by .check_crop_type_coverage().
  bad_prim_flows <- tibble::tibble(
    Province_name = "Huesca",
    Year = 2020L,
    Item = "Wheat",
    Irrig_cat = NA_character_,
    Origin = "Cropland",
    Destiny = "export",
    MgN = 10
  )
  testthat::expect_error(
    whep:::.create_crop_type_n_df(
      bad_prim_flows,
      lookup,
      nb,
      support[0L, ],
      "processing_origin"
    ),
    class = "whep_grafs_missing_support"
  )

  # .compute_residue_shares excludes Greenhouse from denominator so shares sum
  # strictly to 1 across the 4 tracked crop-type/irrigation categories.
  nb_gh <- tibble::tribble(
    ~Province_name, ~Year, ~LandUse,   ~Name_biomass, ~Irrig_cat,   ~UsedResidue_MgN,
    "Huesca",       2020L, "Cropland", "Wheat",       "Irrigated",  30,
    "Huesca",       2020L, "Cropland", "Wheat",       "Rainfed",    70,
    "Huesca",       2020L, "Cropland", "Wheat",       "Greenhouse", 999
  )
  rs <- whep:::.compute_residue_shares(nb_gh, lookup)
  testthat::expect_equal(sum(rs$share), 1)
  testthat::expect_equal(rs$share[rs$crop_group == "NPEiN"], 0.3)
  testthat::expect_equal(rs$share[rs$crop_group == "NPErN"], 0.7)

  # .add_national_n_balance returns 0-row input untouched and carries access.
  nb_r <- whep::whep_carry_access(nb, tag)
  testthat::expect_identical(nrow(whep:::.add_national_n_balance(nb[0L, ])), 0L)
  testthat::expect_identical(
    whep::whep_data_access(whep:::.add_national_n_balance(nb_r)),
    "restricted"
  )
})

testthat::test_that(".grafs_province_keys, .grafs_join_support, and .grafs_validate_prov_year handle all aliases and bad inputs", {
  # All six Spain province spelling aliases resolve in one vectorized call;
  # an unknown label stays NA in reporting_polity_code with an explicit
  # unresolved join key.
  provs <- tibble::tibble(
    Province_name = c(
      "Alicante",
      "Araba",
      "Castello",
      "Rioja",
      "Tenerife",
      "Valencia",
      "Atlantis"
    ),
    Year = rep.int(2000L, 7L)
  )
  keys <- whep:::.grafs_province_keys(provs)
  testthat::expect_true(all(!is.na(keys$reporting_polity_code[1:6])))
  testthat::expect_true(all(grepl("^ESP-", keys$reporting_polity_code[1:6])))
  testthat::expect_true(is.na(keys$reporting_polity_code[7L]))
  testthat::expect_identical(
    keys$grafs_geography_key[7L],
    "unresolved:nitrogen-spain:Atlantis"
  )

  # Unresolved labels still join deterministically on their explicit key.
  unres_x <- tibble::tibble(Province_name = "Atlantis", Year = 2000L)
  unres_y <- tibble::tibble(Province_name = "Atlantis", Year = 2000L, v = 42)
  testthat::expect_equal(whep:::.grafs_join_support(unres_x, unres_y)$v, 42)

  # 0-row paths for keys and joins.
  z <- tibble::tibble(Province_name = character(), Year = integer())
  zk <- whep:::.grafs_province_keys(z)
  testthat::expect_identical(nrow(zk), 0L)
  testthat::expect_true(all(
    c("reporting_polity_code", "grafs_geography_key") %in% names(zk)
  ))
  j_x0 <- whep:::.grafs_join_support(z, unres_y)
  j_y0 <- whep:::.grafs_join_support(
    unres_x,
    tibble::tibble(Province_name = character(), Year = integer(), v = numeric())
  )
  testthat::expect_identical(nrow(j_x0), 0L)
  testthat::expect_true(is.na(j_y0$v))

  # Validation aborts with whep_grafs_geography on invalid labels / years.
  bad_cases <- list(
    tibble::tibble(Province_name = NA_character_, Year = 2000L),
    tibble::tibble(Province_name = "", Year = 2000L),
    tibble::tibble(Province_name = "Huesca", Year = "2000"),
    tibble::tibble(Province_name = "Huesca", Year = Inf),
    tibble::tibble(Province_name = "Huesca", Year = 2000.5)
  )
  for (bc in bad_cases) {
    testthat::expect_error(
      whep:::.grafs_validate_prov_year(bc),
      class = "whep_grafs_geography"
    )
  }
})

testthat::test_that("GRAFS flow and surplus helpers handle empty inputs, missing sides, and restricted access", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  empty_pd <- whep::whep_carry_access(
    tibble::tibble(
      Province_name = character(),
      Year = integer(),
      Item = character(),
      Irrig_cat = character(),
      Box = character(),
      Origin = character(),
      Destiny = character(),
      MgN = numeric()
    ),
    tag
  )
  empty_fl <- whep::whep_carry_access(
    tibble::tibble(
      province = character(),
      year = integer(),
      label = character(),
      data = numeric(),
      align = character()
    ),
    tag
  )

  # Empty inputs return 0 rows and preserve restricted provenance.
  for (fn in list(
    whep:::.create_n_flow_df,
    whep:::.create_livestock_df,
    whep:::.create_milk_df,
    whep:::.create_livestock_export_df,
    whep:::.create_livestock_inedible_df,
    whep:::.create_crop_losses_df,
    whep:::.create_processing_losses_df,
    whep:::.create_livestock_total_df,
    whep:::.create_livestock_surplus_df
  )) {
    inp <- if (identical(fn, whep:::.create_livestock_surplus_df)) {
      empty_fl
    } else {
      empty_pd
    }
    res <- fn(inp)
    testthat::expect_identical(nrow(res), 0L)
    testthat::expect_identical(whep::whep_data_access(res), "restricted")
  }

  # .create_cropland_total_df: 0-row, Spain-only, and string-numeric data.
  ct0 <- whep:::.create_cropland_total_df(empty_fl, empty_fl)
  testthat::expect_identical(nrow(ct0), 0L)
  testthat::expect_identical(whep::whep_data_access(ct0), "restricted")
  ct_str <- whep:::.create_cropland_total_df(
    tibble::tibble(
      province = "Spain",
      year = 2000L,
      label = "{CROP_EXPORT}",
      data = "42.5",
      align = "L"
    ),
    tibble::tibble(
      province = "Spain",
      year = 2000L,
      label = "{CRP_PROCLOSS}",
      data = "7.5",
      align = "L"
    )
  )
  testthat::expect_equal(ct_str$data, 50)
  testthat::expect_identical(ct_str$province, "Spain")

  # Missing-side surpluses produce exact signed residuals: outputs-only gives
  # negative surplus, inputs-only gives positive surplus.
  grass_out_only <- tibble::tribble(
    ~Province_name, ~Year, ~Origin,                       ~Destiny,        ~MgN,
    "Huesca",       2000L, "semi_natural_agroecosystems", "livestock_rum", 18
  )
  ls_neg <- whep:::.create_land_surplus_df(grass_out_only)
  testthat::expect_identical(ls_neg$label, "{GRASS_SURPLUS}")
  testthat::expect_equal(ls_neg$data, -18)

  lv_out_only <- tibble::tibble(
    province = "Huesca",
    year = 2000L,
    label = "{LIVESTOCK_EXPORTED}",
    data = 9,
    align = "L"
  )
  lv_neg <- whep:::.create_livestock_surplus_df(lv_out_only)
  testthat::expect_equal(lv_neg$data, -9)

  # .combine_and_finalize_df on all-empty inputs keeps schema and provenance.
  cf0 <- whep:::.combine_and_finalize_df(
    empty_fl,
    empty_fl,
    empty_fl,
    empty_fl,
    empty_fl,
    empty_fl,
    empty_fl,
    empty_fl,
    empty_fl,
    empty_fl
  )
  testthat::expect_identical(nrow(cf0), 0L)
  testthat::expect_identical(whep::whep_data_access(cf0), "restricted")

  # .add_spain_totals with no matching missing_labels returns input unchanged.
  no_miss <- tibble::tibble(
    province = "Huesca",
    year = 2000L,
    label = "{CROP_EXPORT}",
    data = "10",
    align = "L",
    arrowColor = ""
  )
  testthat::expect_identical(whep:::.add_spain_totals(no_miss), no_miss)

  # .create_livestock_lu_df and .create_animal_losses_df tolerate 0-row pins.
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      if (alias == "livestock_prod_ygps") {
        return(tibble::tibble(
          Province_name = character(),
          Year = integer(),
          Livestock_cat = character(),
          Stock_Number = numeric()
        ))
      }
      if (alias == "livestock_units") {
        return(tibble::tibble(
          Livestock_cat = "Cattle",
          LU_head = 0.8,
          system = "ruminant"
        ))
      }
      tibble::tibble(
        Year = integer(),
        Province_name = character(),
        Livestock_cat = character(),
        N_excr_MgN = numeric()
      )
    },
    .package = "whep"
  )
  testthat::expect_identical(nrow(whep:::.create_livestock_lu_df()), 0L)
  testthat::expect_identical(
    nrow(whep:::.create_animal_losses_df(empty_pd)),
    0L
  )
})
