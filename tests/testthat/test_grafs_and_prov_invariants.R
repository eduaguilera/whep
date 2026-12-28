# Offline mass-balance, accounting, visual-dataflow, and diagnostic invariant
# tests for GRAFS plot assembly (R/grafs_plot_df.R, R/grafs_crop_categories.R,
# R/input_output_plots.R), provincial/national N destiny accounting
# (R/n_prov_destiny.R, R/n_soil_inputs_nue.R), and Spain/N-balance diagnostics
# (R/spain_grafs_diag.R, R/n_balance_regime.R).

# ---- Shared offline fixtures -----------------------------------------------

.gpi_grafs_bundle <- function(scale = 1, sup_scale = 1, bal_scale = 1) {
  s <- scale
  make_yr <- function(yr, yf) {
    k <- s * yf
    tibble::tribble(
      ~Year, ~Province_name, ~Item,                     ~Irrig_cat,
      ~Box,                          ~Origin,
      ~Destiny,                   ~MgN,
      # Huesca cropland soil inputs (Synth + Fix + Dep + Lv = 310 * k)
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      NA_character_,                 "Synthetic",
      "Cropland",                 120 * k,
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      NA_character_,                 "Fixation",
      "Cropland",                 40 * k,
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      NA_character_,                 "Deposition",
      "Cropland",                 30 * k,
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      NA_character_,                 "Livestock",
      "Cropland",                 120 * k,
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      NA_character_,                 "People",
      "Cropland",                 12 * k,
      # Huesca grassland soil inputs (Synth + Fix + Dep + Lv = 75 * k)
      yr,    "Huesca",       "Grassland",               "Rainfed",
      NA_character_,                 "Synthetic",
      "semi_natural_agroecosystems", 10 * k,
      yr,    "Huesca",       "Grassland",               "Rainfed",
      NA_character_,                 "Fixation",
      "semi_natural_agroecosystems", 15 * k,
      yr,    "Huesca",       "Grassland",               "Rainfed",
      NA_character_,                 "Deposition",
      "semi_natural_agroecosystems", 20 * k,
      yr,    "Huesca",       "Grassland",               "Rainfed",
      NA_character_,                 "Livestock",
      "semi_natural_agroecosystems", 30 * k,
      # Huesca cropland outputs
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      "Cropland",                    "Cropland",
      "export",                   70 * k,
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      "Cropland",                    "Cropland",
      "population_food",          40 * k,
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      "Cropland",                    "Cropland",
      "population_other_uses",    10 * k,
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      "Cropland",                    "Cropland",
      "livestock_rum",            25 * k,
      yr,    "Huesca",       "Wheat and products",      "Irrigated",
      "Cropland",                    "Cropland",
      "livestock_mono",           15 * k,
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      "Cropland",                    "Cropland",
      "aquaculture",              4 * k,
      yr,    "Huesca",       "Wheat and products",      "Rainfed",
      "Cropland",                    "Cropland",
      "processing_losses",        8 * k,
      yr,    "Huesca",       "Olives",                  "Irrigated",
      "Cropland",                    "Cropland",
      "population_food",          18 * k,
      yr,    "Huesca",       "Olives",                  "Rainfed",
      "Cropland",                    "Cropland",
      "population_food_inedible", 6 * k,
      yr,    "Huesca",       "Tomatoes",                "Greenhouse",
      "Cropland",                    "Cropland",
      "population_food",          14 * k,
      yr,    "Huesca",       "Flour",                   NA_character_,
      "Cropland",                    "Cropland",
      "population_food",          20 * k,
      # Huesca grassland outputs
      yr,    "Huesca",       "Grassland",               NA_character_,
      "semi_natural_agroecosystems", "semi_natural_agroecosystems",
      "livestock_rum",            35 * k,
      yr,    "Huesca",       "Grassland",               NA_character_,
      "semi_natural_agroecosystems", "semi_natural_agroecosystems",
      "aquaculture",              2 * k,
      yr,    "Huesca",       "Grassland",               NA_character_,
      "semi_natural_agroecosystems", "semi_natural_agroecosystems",
      "export",                   3 * k,
      # Huesca livestock outputs (food + milk + inedible + export)
      yr,    "Huesca",       "Bovine Meat",             NA_character_,
      "Livestock",                   "Livestock",
      "population_food",          16 * k,
      yr,    "Huesca",       "Milk - Excluding Butter", NA_character_,
      "Livestock",                   "Livestock",
      "population_food",          14 * k,
      yr,    "Huesca",       "Bovine Meat",             NA_character_,
      "Livestock",                   "Livestock",
      "population_food_inedible", 5 * k,
      yr,    "Huesca",       "Bovine Meat",             NA_character_,
      "Livestock",                   "Livestock",
      "export",                   10 * k,
      # Huesca outside imports (feed + agro-ind + crop food + animal food)
      yr,    "Huesca",       "Feed additive",           NA_character_,
      "Agro-industry",               "Outside",
      "livestock_rum",            6 * k,
      yr,    "Huesca",       "Feed additive",           NA_character_,
      "Agro-industry",               "Outside",
      "livestock_mono",           4 * k,
      yr,    "Huesca",       "Wheat and products",      NA_character_,
      "Cropland",                    "Outside",
      "livestock_rum",            12 * k,
      yr,    "Huesca",       "Wheat and products",      NA_character_,
      "Cropland",                    "Outside",
      "livestock_mono",           8 * k,
      yr,    "Huesca",       "Wheat and products",      NA_character_,
      "Cropland",                    "Outside",
      "population_food",          9 * k,
      yr,    "Huesca",       "Bovine Meat",             NA_character_,
      "Livestock",                   "Outside",
      "population_food",          5 * k,
      yr,    "Huesca",       "Milk - Excluding Butter", NA_character_,
      "Livestock",                   "Outside",
      "population_food",          3 * k,
      yr,    "Huesca",       "Eggs",                    NA_character_,
      "Livestock",                   "Outside",
      "population_food",          2 * k,
      yr,    "Huesca",       "Marine fish",             NA_character_,
      "Fish",                        "Outside",
      "population_food",          7 * k,
      # Teruel flows
      yr,    "Teruel",       "Wheat and products",      "Rainfed",
      NA_character_,                 "Synthetic",
      "Cropland",                 90 * k,
      yr,    "Teruel",       "Wheat and products",      "Rainfed",
      NA_character_,                 "Deposition",
      "Cropland",                 15 * k,
      yr,    "Teruel",       "Wheat and products",      "Rainfed",
      NA_character_,                 "Livestock",
      "Cropland",                 25 * k,
      yr,    "Teruel",       "Wheat and products",      "Rainfed",
      NA_character_,                 "People",
      "Cropland",                 5 * k,
      yr,    "Teruel",       "Wheat and products",      "Rainfed",
      "Cropland",                    "Cropland",
      "export",                   30 * k,
      yr,    "Teruel",       "Wheat and products",      "Rainfed",
      "Cropland",                    "Cropland",
      "population_food",          25 * k,
      yr,    "Teruel",       "Wheat and products",      "Rainfed",
      "Cropland",                    "Cropland",
      "livestock_rum",            20 * k,
      yr,    "Teruel",       "Bovine Meat",             NA_character_,
      "Livestock",                   "Livestock",
      "population_food",          8 * k,
      yr,    "Teruel",       "Grassland",               NA_character_,
      "semi_natural_agroecosystems", "semi_natural_agroecosystems",
      "livestock_rum",            22 * k,
      yr,    "Teruel",       "Grassland",               "Rainfed",
      NA_character_,                 "Deposition",
      "semi_natural_agroecosystems", 35 * k
    )
  }

  prov_flows <- dplyr::bind_rows(make_yr(1990L, 1.0), make_yr(2000L, 1.4))
  spain_flows <- prov_flows |>
    dplyr::mutate(Province_name = "Spain") |>
    dplyr::summarise(
      MgN = sum(.data$MgN),
      .by = c(
        "Year",
        "Province_name",
        "Item",
        "Irrig_cat",
        "Box",
        "Origin",
        "Destiny"
      )
    )
  flows <- dplyr::bind_rows(prov_flows, spain_flows)

  make_sup <- function(yr, yf) {
    w <- sup_scale * yf
    tibble::tribble(
      ~Year, ~Province_name, ~Item,   ~Name_biomass, ~Irrig_cat,   ~support_n,
      yr,    "Huesca",       "Flour", "Wheat",       "Rainfed",    60 * w,
      yr,    "Huesca",       "Flour", "Wheat",       "Irrigated",  20 * w,
      yr,    "Huesca",       "Flour", "Tomato",      "Greenhouse", 20 * w,
      yr,    "Spain",        "Flour", "Wheat",       "Rainfed",    60 * w,
      yr,    "Spain",        "Flour", "Wheat",       "Irrigated",  20 * w,
      yr,    "Spain",        "Flour", "Tomato",      "Greenhouse", 20 * w
    )
  }
  support <- dplyr::bind_rows(make_sup(1990L, 1.0), make_sup(2000L, 1.4))

  make_nbal <- function(yr, yf) {
    bk <- bal_scale * yf
    tibble::tribble(
      ~Province_name, ~Year, ~LandUse,      ~Name_biomass, ~Irrig_cat,
      ~Area_ygpit_ha, ~Prod_MgN, ~UsedResidue_MgN, ~GrazedWeeds_MgN,
      "Huesca",       yr,    "Cropland",    "Wheat",       "Rainfed",
      5000,           60 * bk,   12 * bk,          3 * bk,
      "Huesca",       yr,    "Cropland",    "Wheat",       "Irrigated",
      1500,           30 * bk,   6 * bk,           1 * bk,
      "Huesca",       yr,    "Cropland",    "Olive",       "Irrigated",
      800,            18 * bk,   4 * bk,           0,
      "Huesca",       yr,    "Cropland",    "Olive",       "Rainfed",
      1200,           12 * bk,   3 * bk,           0,
      "Huesca",       yr,    "Cropland",    "Tomato",      "Irrigated",
      400,            20 * bk,   2 * bk,           0,
      "Huesca",       yr,    "Cropland",    "Tomato",      "Greenhouse",
      100,            14 * bk,   1 * bk,           0,
      "Huesca",       yr,    "Forest_high", "Conifers",    "Rainfed",
      3000,           10 * bk,   5 * bk,           2 * bk,
      "Teruel",       yr,    "Cropland",    "Wheat",       "Rainfed",
      4000,           45 * bk,   9 * bk,           1 * bk,
      "Teruel",       yr,    "Forest_low",  "Holm oak",    "Rainfed",
      2000,           6 * bk,    3 * bk,           1 * bk
    )
  }
  n_bal <- dplyr::bind_rows(make_nbal(1990L, 1.0), make_nbal(2000L, 1.4))

  crop_lookup <- tibble::tribble(
    ~crop_type,      ~Name_biomass,
    "permanent",     "Olive",
    "non_permanent", "Wheat",
    "horticulture",  "Tomato"
  )

  items_full <- tibble::tribble(
    ~item,                     ~Name_biomass, ~group,
    "Wheat and products",      "Wheat",       "Crop products",
    "Olives",                  "Olive",       "Primary crops",
    "Tomatoes",                "Tomato",      "Primary crops",
    "Flour",                   "Flour",       "Crop products",
    "Grassland",               "Grass",       "Primary crops",
    "Bovine Meat",             "Bovine Meat", "Livestock products",
    "Milk - Excluding Butter", "Milk",        "Livestock products",
    "Eggs",                    "Eggs",        "Livestock products",
    "Hides and skins",         "Hides",       "Livestock products",
    "Feed additive",           "Additive",    "Agro-industry",
    "Marine fish",             "Fish",        "Fish"
  )

  stock_lu <- tibble::tribble(
    ~Province_name, ~Year, ~Livestock_cat, ~Stock_Number,
    "Huesca",       1990L, "Cattle_meat",  10000,
    "Huesca",       1990L, "Pigs",         25000,
    "Huesca",       2000L, "Cattle_meat",  12000,
    "Huesca",       2000L, "Pigs",         30000,
    "Teruel",       1990L, "Cattle_meat",  6000,
    "Teruel",       2000L, "Pigs",         15000
  )

  lu_lookup <- tibble::tribble(
    ~Livestock_cat, ~LU_head, ~system,
    "Cattle_meat",  0.8,      "ruminant",
    "Pigs",         0.3,      "monogastric"
  )

  pop_df <- tibble::tribble(
    ~Province_name, ~Year, ~Pop_Mpeop_yg,
    "Huesca",       1990L, 0.21,
    "Huesca",       2000L, 0.22,
    "Teruel",       1990L, 0.14,
    "Teruel",       2000L, 0.15
  )

  excr_df <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~N_excr_MgN,
    1990L, "Huesca",       "Cattle_meat",  40 * s,
    1990L, "Huesca",       "Pigs",         15 * s,
    2000L, "Huesca",       "Cattle_meat",  56 * s,
    2000L, "Huesca",       "Pigs",         21 * s,
    1990L, "Teruel",       "Cattle_meat",  18 * s,
    2000L, "Teruel",       "Cattle_meat",  25.2 * s
  )

  list(
    flows = flows,
    support = support,
    n_bal = n_bal,
    crop_lookup = crop_lookup,
    items_full = items_full,
    stock_lu = stock_lu,
    lu_lookup = lu_lookup,
    pop_df = pop_df,
    excr_df = excr_df
  )
}

.gpi_run_grafs <- function(
  m,
  method = "processing_origin",
  proc_shares = NULL
) {
  ps <- proc_shares %||%
    tibble::tribble(
      ~Item,   ~Name_biomass, ~share,
      "Flour", "Wheat",       1
    )
  testthat::local_mocked_bindings(
    .combine_prov_nat_destiny = function(return_support = FALSE) {
      if (return_support) {
        list(flows = m$flows, processing_support = m$support)
      } else {
        m$flows
      }
    },
    .processing_item_shares = function(...) ps,
    whep_read_file = function(alias) {
      switch(
        alias,
        n_balance_ygpit_all = m$n_bal,
        grafs_crop_categories = m$crop_lookup,
        codes_coefs_items_full = m$items_full,
        livestock_prod_ygps = m$stock_lu,
        livestock_units = m$lu_lookup,
        population_yg = m$pop_df,
        n_excretion_ygs = m$excr_df
      )
    },
    .package = "whep"
  )
  whep::create_grafs_plot_df(
    example = FALSE,
    method_crop_allocation = method
  )
}

.gpi_val <- function(df, prov, yr, lbl) {
  hit <- df$province == prov & df$year == yr & df$label == lbl
  if (!any(hit)) {
    return(0)
  }
  as.numeric(df$data[hit])[[1L]]
}

.gpi_shuffle <- function(df, seed) {
  n <- nrow(df)
  if (n <= 1L) {
    return(df)
  }
  ord <- withr::with_seed(seed, sample.int(n))
  df[ord, , drop = FALSE]
}

.gpi_proc_coefs <- function() {
  list(
    items = tibble::tribble(
      ~item,               ~Name_biomass, ~group,
      "Wheat",             "Wheat",       "Primary crops",
      "Wheat flour",       "Wheat flour", "Crop products",
      "Wheat bran",        "Wheat bran",  "Crop products",
      "Olives",            "Olive",       "Primary crops",
      "Olive Oil",         "Olive Oil",   "Crop products"
    ),
    biomass = tibble::tribble(
      ~Name_biomass, ~Product_kgDM_kgFM, ~Product_kgN_kgDM,
      ~Residue_kgDM_kgFM, ~Residue_kgN_kgDM, ~N_kgN_kgFM, ~Edible_portion,
      "Wheat",       0.86,               0.020,
      0.86,               0.006,             NA_real_,    1.0,
      "Wheat flour", 0.86,               0.018,
      NA_real_,           NA_real_,          NA_real_,    1.0,
      "Wheat bran",  0.88,               0.026,
      NA_real_,           NA_real_,          NA_real_,    1.0,
      "Olive",       0.45,               0.010,
      0.70,               0.008,             NA_real_,    0.8,
      "Olive Oil",   1.00,               0.0005,
      NA_real_,           NA_real_,          NA_real_,    1.0
    )
  )
}

.gpi_spain_diag_fix <- function(scale = 1) {
  k <- scale
  crop_df <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,   ~Product_residue,
    ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    1990L, "Sevilla",      "Cotton fiber",  "Product",
    100 * k,        400 * k,
    1990L, "Sevilla",      "Cotton fiber",  "Residue",
    50 * k,         400 * k,
    1990L, "Cordoba",      "Cotton fiber",  "Product",
    60 * k,         240 * k,
    1990L, "Sevilla",      "Cottonseed",    "Product",
    180 * k,        400 * k,
    1990L, "Cordoba",      "Cottonseed",    "Product",
    108 * k,        240 * k,
    1991L, "Sevilla",      "Cotton fiber",  "Product",
    120 * k,        420 * k,
    1991L, "Cordoba",      "Cotton fiber",  "Product",
    80 * k,         280 * k,
    1991L, "Sevilla",      "Cottonseed",    "Product",
    216 * k,        420 * k,
    1991L, "Cordoba",      "Cottonseed",    "Product",
    144 * k,        280 * k
  )
  npp_df <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Area_ygpit_ha,
    ~Prod_ygpit_Mg, ~Prod_MgN,
    1990L, "Sevilla",      "Cotton fiber", 400 * k,
    100 * k,        1.5 * k,
    1990L, "Cordoba",      "Cotton fiber", 240 * k,
    60 * k,         0.9 * k,
    1990L, "Sevilla",      "Cottonseed",   400 * k,
    180 * k,        6.3 * k,
    1990L, "Cordoba",      "Cottonseed",   240 * k,
    108 * k,        3.78 * k,
    1991L, "Sevilla",      "Cotton fiber", 420 * k,
    120 * k,        1.8 * k,
    1991L, "Cordoba",      "Cotton fiber", 280 * k,
    80 * k,         1.2 * k,
    1991L, "Sevilla",      "Cottonseed",   420 * k,
    216 * k,        7.56 * k,
    1991L, "Cordoba",      "Cottonseed",   280 * k,
    144 * k,        5.04 * k
  )
  nbal_df <- npp_df |>
    dplyr::select(
      "Year",
      "Province_name",
      "Name_biomass",
      "Area_ygpit_ha",
      "Prod_MgN"
    )
  parent_df <- tibble::tribble(
    ~year, ~parent_area_ha,
    1990L, 1280 * k,
    1991L, 1400 * k
  )
  list(
    crop_df = crop_df,
    npp_df = npp_df,
    nbal_df = nbal_df,
    parent_df = parent_df
  )
}

.gpi_io_flows <- function(scale = 1) {
  make_yr <- function(yr, yf) {
    k <- scale * yf
    tibble::tribble(
      ~Year, ~Province_name, ~Item,            ~Irrig_cat,
      ~Box,                          ~Origin,
      ~Destiny,                   ~MgN,
      yr,    "Spain",        "Wheat",          "Rainfed",
      NA_character_,                 "Synthetic",
      "Cropland",                 200 * k,
      yr,    "Spain",        "Wheat",          "Rainfed",
      NA_character_,                 "Fixation",
      "Cropland",                 50 * k,
      yr,    "Spain",        "Wheat",          "Rainfed",
      NA_character_,                 "Deposition",
      "Cropland",                 30 * k,
      yr,    "Spain",        "Wheat",          "Rainfed",
      NA_character_,                 "Livestock",
      "Cropland",                 60 * k,
      yr,    "Spain",        "Wheat",          "Rainfed",
      NA_character_,                 "People",
      "Cropland",                 10 * k,
      yr,    "Spain",        "Grassland",      "Rainfed",
      NA_character_,                 "Deposition",
      "semi_natural_agroecosystems", 45 * k,
      yr,    "Spain",        "Grassland",      "Rainfed",
      NA_character_,                 "Livestock",
      "semi_natural_agroecosystems", 25 * k,
      yr,    "Spain",        "Wheat",          "Rainfed",
      "Cropland",                    "Cropland",
      "population_food",          80 * k,
      yr,    "Spain",        "Wheat",          "Rainfed",
      "Cropland",                    "Cropland",
      "population_food_inedible", 10 * k,
      yr,    "Spain",        "Wheat",          "Rainfed",
      "Cropland",                    "Cropland",
      "livestock_rum",            70 * k,
      yr,    "Spain",        "Straw",          "Rainfed",
      "Cropland",                    "Cropland",
      "livestock_mono",           25 * k,
      yr,    "Spain",        "Wheat",          "Rainfed",
      "Cropland",                    "Cropland",
      "export",                   35 * k,
      yr,    "Spain",        "Grassland",      NA_character_,
      "semi_natural_agroecosystems", "semi_natural_agroecosystems",
      "livestock_rum",            40 * k,
      yr,    "Spain",        "Bovine Meat",    NA_character_,
      "Livestock",                   "Livestock",
      "population_food",          30 * k,
      yr,    "Spain",        "Pigmeat",        NA_character_,
      "Livestock",                   "Livestock",
      "export",                   15 * k,
      yr,    "Spain",        "Soyabeans",      NA_character_,
      "Cropland",                    "Outside",
      "livestock_mono",           55 * k,
      yr,    "Spain",        "Wheat",          NA_character_,
      "Cropland",                    "Outside",
      "population_food",          20 * k
    )
  }
  flows <- dplyr::bind_rows(make_yr(1980L, 1.0), make_yr(2000L, 1.3))
  n_bal <- tibble::tribble(
    ~Year, ~LandUse,            ~Area_ygpit_ha,
    1980L, "Cropland",          10000,
    1980L, "Pasture_Shrubland", 6000,
    2000L, "Cropland",          12000,
    2000L, "Pasture_Shrubland", 8000
  )
  stock_prod <- tibble::tribble(
    ~item_cbs,     ~Livestock_cat,
    "Bovine Meat", "Cattle_meat",
    "Pigmeat",     "Pigs"
  )
  list(flows = flows, n_bal = n_bal, stock_prod = stock_prod)
}

# ---- A. GRAFS Box Accounting & Visual-Dataflow Invariants ------------------

testthat::test_that("GRAFS box accounting conserves inputs - outputs", {
  testthat::skip_if_not_installed("pointblank")

  m <- .gpi_grafs_bundle()
  out <- .gpi_run_grafs(m, method = "processing_origin")

  pointblank::expect_col_exists(
    out,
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
  pointblank::expect_col_vals_not_null(out, c("province", "year", "label"))
  pointblank::expect_col_vals_in_set(out, "align", c("L", "R"))
  testthat::expect_false(vctrs::vec_duplicate_any(out[c(
    "province",
    "year",
    "label"
  )]))

  # Non-negativity of all gross flow labels (every numeric non-residual).
  residuals <- c(
    "{CROP_SURPLUS}",
    "{GRASS_SURPLUS}",
    "{LIVGASLOSS}",
    "{WASTEWATER}"
  )
  text_lbls <- c("{PROVINCE_NAME}", "{YEAR}", "{WIDTH_MAX}")
  gross <- out |>
    dplyr::filter(!.data$label %in% c(residuals, text_lbls)) |>
    dplyr::mutate(num = as.numeric(.data$data))
  testthat::expect_true(all(is.finite(gross$num)))
  testthat::expect_true(all(gross$num >= 0))

  # Multi-province, multi-year exact box conservation (all N in GgN).
  for (yr in c(1990L, 2000L)) {
    for (prov in c("Huesca", "Teruel", "Spain")) {
      v <- function(lbl) .gpi_val(out, prov, yr, lbl)

      # Cropland throughput == sum of drawn cropland arrows
      testthat::expect_equal(
        v("{CRPLNDTOTN}"),
        v("{CROP_EXPORT}") +
          v("{CROPS_TO_POP}") +
          v("{CROPS_TO_LIVESTOCK}") +
          v("{CRP_PROCLOSS}"),
        tolerance = 1e-12
      )

      # Crop-type partition == cropland throughput
      testthat::expect_equal(
        v("{PERiN}") +
          v("{PERrN}") +
          v("{NPEiN}") +
          v("{NPErN}") +
          v("{GREHN}"),
        v("{CRPLNDTOTN}"),
        tolerance = 1e-12
      )

      # Cropland feed ruminant + monogastric == total crops-to-livestock
      testthat::expect_equal(
        v("{RCRTOLVSTCK_R}") + v("{MCRTOLVSTCK_M}"),
        v("{CROPS_TO_LIVESTOCK}"),
        tolerance = 1e-12
      )

      # Cropland surplus: inputs - tracked outputs (processing_losses kept
      # in surplus, aquaculture subtracted)
      proc_loss_gg <- sum(
        m$flows$MgN[
          m$flows$Province_name == prov &
            m$flows$Year == yr &
            m$flows$Origin == "Cropland" &
            m$flows$Destiny == "processing_losses"
        ]
      ) /
        1000
      crop_in <- v("{SYNTHF}") + v("{FIX_DEP_CR}") + v("{LIVESTOCK_TO_CROPS}")
      crop_tracked_out <- v("{CRPLNDTOTN}") +
        v("{CROPS_TO_AQUACULTURE}") -
        proc_loss_gg
      testthat::expect_equal(
        v("{CROP_SURPLUS}"),
        crop_in - crop_tracked_out,
        tolerance = 1e-12
      )

      # Grassland surplus: inputs - tracked outputs
      grass_exp_gg <- sum(
        m$flows$MgN[
          m$flows$Province_name == prov &
            m$flows$Year == yr &
            m$flows$Origin == "semi_natural_agroecosystems" &
            m$flows$Destiny == "export"
        ]
      ) /
        1000
      grass_in <- v("{SYF_GRASS}") +
        v("{FIX_DEP_GRASS}") +
        v("{LIVESTOCK_TO_GRASS}")
      grass_out <- v("{GRASS_TO_LIVESTOCK}") +
        v("{GRASS_TO_AQUACULTURE}") +
        grass_exp_gg
      testthat::expect_equal(
        v("{GRASS_SURPLUS}"),
        grass_in - grass_out,
        tolerance = 1e-12
      )

      # Livestock throughput and product partition
      testthat::expect_equal(
        v("{LV_EDBL}") + v("{LVSTCK_NOEDIBLE}"),
        v("{LIVESTOCK_TO_HUMAN}"),
        tolerance = 1e-12
      )
      testthat::expect_lte(v("{LVST_MILK}"), v("{LV_EDBL}") + 1e-12)
      testthat::expect_equal(
        v("{LVSTCKTOTN}"),
        v("{LIVESTOCK_TO_HUMAN}") +
          v("{LIVESTOCK_EXPORTED}") +
          v("{LVSTCK_INEDIBLE}"),
        tolerance = 1e-12
      )

      # Livestock gaseous loss: inputs - outputs
      lv_in <- v("{CROPS_TO_LIVESTOCK}") +
        v("{GRASS_TO_LIVESTOCK}") +
        v("{IMANOT}") +
        v("{IMPORT_ANIMALCR}")
      lv_out <- v("{LIVESTOCK_TO_HUMAN}") +
        v("{LIVESTOCK_EXPORTED}") +
        v("{LIVESTOCK_TO_CROPS}") +
        v("{LIVESTOCK_TO_GRASS}") +
        v("{LVSTCK_INEDIBLE}")
      testthat::expect_equal(
        v("{LIVGASLOSS}"),
        lv_in - lv_out,
        tolerance = 1e-12
      )

      # Wastewater surplus: population consumption - People->Cropland
      pop_in <- v("{CROPS_TO_POP}") +
        v("{CROP_POPIMPORT}") +
        v("{LIVESTOCK_TO_HUMAN}") +
        v("{IMPHMANA}")
      testthat::expect_equal(
        v("{WASTEWATER}"),
        pop_in - v("{ORGOT}"),
        tolerance = 1e-12
      )

      # Import roll-up identities and animal losses roll-up
      testthat::expect_equal(
        v("{FIX_DEP_CR}"),
        v("{OXDEPCROPS}") + v("{FIXCR}"),
        tolerance = 1e-12
      )
      testthat::expect_equal(
        v("{FIX_DEP_GRASS}"),
        v("{OXDEPGRASS}") + v("{FIXGR}"),
        tolerance = 1e-12
      )
      testthat::expect_equal(
        v("{IMPORT_ANIMALCR}"),
        v("{IMPORT_ANIMALCR_RUM}") + v("{IMPORT_ANIMALCR_MONOG}"),
        tolerance = 1e-12
      )
      testthat::expect_equal(
        v("{IMANOT}"),
        v("{IMANOTR}") + v("{IMANOTM}"),
        tolerance = 1e-12
      )
      testthat::expect_equal(
        v("{AN_LS_OTH}"),
        v("{AN_LS}") + v("{AN_OTH}"),
        tolerance = 1e-12
      )
    }

    # Provincial area and LU unit conversions (ha -> Mha, LU -> MLU, km2)
    for (prov in c("Huesca", "Teruel")) {
      v <- function(lbl) .gpi_val(out, prov, yr, lbl)
      testthat::expect_equal(v("{FORMha}"), v("{FORha}") / 1e6)
      testthat::expect_equal(v("{PERiMha}"), v("{PERiha}") / 1e6)
      testthat::expect_equal(v("{PERrMha}"), v("{PERrha}") / 1e6)
      testthat::expect_equal(v("{HORiMha}"), v("{HORiha}") / 1e6)
      testthat::expect_equal(v("{HORrMha}"), v("{HORrha}") / 1e6)
      testthat::expect_equal(v("{NPEiMha}"), v("{NPEiha}") / 1e6)
      testthat::expect_equal(v("{NPErMha}"), v("{NPErha}") / 1e6)
      testthat::expect_equal(v("{GREHMha}"), v("{GREHha}") / 1e6)
      testthat::expect_equal(v("{GRASSMha}"), v("{HAGRASS}") / 1e6)
      testthat::expect_equal(v("{RUMIANTSMLU}"), v("{RUMIANTSLU}") / 1e6)
      testthat::expect_equal(v("{MONOGMLU}"), v("{MONOGLU}") / 1e6)
      tot_ha <- sum(
        m$n_bal$Area_ygpit_ha[
          m$n_bal$Province_name == prov & m$n_bal$Year == yr
        ]
      )
      testthat::expect_equal(v("{KM2_PROVINCE}"), tot_ha / 100)
    }
  }
})

testthat::test_that("GRAFS zero-flow closure zeroes all N tokens", {
  m <- .gpi_grafs_bundle(scale = 0, sup_scale = 1, bal_scale = 0)
  out <- .gpi_run_grafs(m, method = "processing_origin")

  n_tokens <- c(
    "{CRPLNDTOTN}",
    "{CROP_EXPORT}",
    "{CROPS_TO_POP}",
    "{CROPS_TO_LIVESTOCK}",
    "{CRP_PROCLOSS}",
    "{CROP_SURPLUS}",
    "{GRASS_SURPLUS}",
    "{LIVGASLOSS}",
    "{WASTEWATER}",
    "{LVSTCKTOTN}",
    "{PERiN}",
    "{PERrN}",
    "{NPEiN}",
    "{NPErN}",
    "{GREHN}",
    "{FORN}",
    "{AN_LS}",
    "{AN_LS_OTH}",
    "{SYNTHF}",
    "{FIX_DEP_CR}",
    "{FIX_DEP_GRASS}",
    "{IMPORT_ANIMALCR}",
    "{IMANOT}",
    "{ORGOT}"
  )
  sub <- out |>
    dplyr::filter(.data$label %in% n_tokens) |>
    dplyr::mutate(num = as.numeric(.data$data))

  testthat::expect_gt(nrow(sub), 0L)
  testthat::expect_true(all(is.finite(sub$num)))
  testthat::expect_true(all(sub$num == 0))
})

testthat::test_that("GRAFS satisfies k-scaling and weight invariance", {
  m1 <- .gpi_grafs_bundle(scale = 1, sup_scale = 1, bal_scale = 1)
  mk <- .gpi_grafs_bundle(scale = 3.5, sup_scale = 1, bal_scale = 3.5)
  mw <- .gpi_grafs_bundle(scale = 1, sup_scale = 7.2, bal_scale = 1)

  out1 <- .gpi_run_grafs(m1, method = "processing_origin")
  outk <- .gpi_run_grafs(mk, method = "processing_origin")
  outw <- .gpi_run_grafs(mw, method = "processing_origin")

  # Scaling processing_support weights by c > 0 leaves every GRAFS output
  # strictly unchanged (degree-0 homogeneity).
  testthat::expect_equal(outw, out1)

  non_n_labels <- c(
    "{YEAR}",
    "{PROVINCE_NAME}",
    "{WIDTH_MAX}",
    "{FORha}",
    "{FORMha}",
    "{HAGRASS}",
    "{HACULT}",
    "{GREHha}",
    "{GREHMha}",
    "{PERiha}",
    "{PERrha}",
    "{HORiha}",
    "{HORrha}",
    "{NPEiha}",
    "{NPErha}",
    "{PERiMha}",
    "{PERrMha}",
    "{HORiMha}",
    "{HORrMha}",
    "{NPEiMha}",
    "{NPErMha}",
    "{RUMIANTSLU}",
    "{RUMIANTSMLU}",
    "{MONOGLU}",
    "{MONOGMLU}",
    "{POPULATIONM}",
    "{KM2_PROVINCE}",
    "{GRASSMha}"
  )
  joined <- dplyr::inner_join(
    out1 |> dplyr::rename(d1 = "data"),
    outk |> dplyr::rename(dk = "data"),
    by = c("province", "year", "label")
  )
  testthat::expect_identical(nrow(joined), nrow(out1))

  fixed_rows <- dplyr::filter(joined, .data$label %in% non_n_labels)
  testthat::expect_identical(fixed_rows$dk, fixed_rows$d1)

  n_rows <- dplyr::filter(joined, !.data$label %in% non_n_labels) |>
    dplyr::mutate(v1 = as.numeric(.data$d1), vk = as.numeric(.data$dk))
  testthat::expect_gt(sum(abs(n_rows$v1) > 0), 30L)
  testthat::expect_equal(n_rows$vk, 3.5 * n_rows$v1, tolerance = 1e-10)

  # Share helpers are degree-0 homogeneous and sum to 1 per group.
  sh_sup1 <- whep:::.crop_origin_shares(m1$support, by_regime = FALSE)
  sh_supw <- whep:::.crop_origin_shares(mw$support, by_regime = FALSE)
  testthat::expect_equal(sh_supw$share, sh_sup1$share, tolerance = 1e-12)
  sup_sums <- sh_sup1 |>
    dplyr::summarise(
      tot = sum(.data$share),
      .by = c("Province_name", "Year", "Item")
    )
  testthat::expect_equal(sup_sums$tot, rep(1, nrow(sup_sums)))

  nb_full1 <- whep:::.add_national_n_balance(m1$n_bal)
  nb_fullk <- whep:::.add_national_n_balance(mk$n_bal)
  irr1 <- whep:::.compute_irrigation_shares(nb_full1)
  irrk <- whep:::.compute_irrigation_shares(nb_fullk)
  testthat::expect_equal(irrk$share, irr1$share, tolerance = 1e-12)
  irr_sums <- irr1 |>
    dplyr::summarise(
      tot = sum(.data$share),
      .by = c("Province_name", "Year", "Name_biomass")
    )
  testthat::expect_equal(irr_sums$tot, rep(1, nrow(irr_sums)))

  res1 <- whep:::.compute_residue_shares(nb_full1, m1$crop_lookup)
  resk <- whep:::.compute_residue_shares(nb_fullk, m1$crop_lookup)
  testthat::expect_equal(resk$share, res1$share, tolerance = 1e-12)
  res_sums <- res1 |>
    dplyr::summarise(
      tot = sum(.data$share),
      .by = c("Province_name", "Year")
    )
  testthat::expect_equal(res_sums$tot, rep(1, nrow(res_sums)))
})

testthat::test_that("GRAFS pipeline is invariant to row permutation", {
  m_base <- .gpi_grafs_bundle()
  m_perm <- list(
    flows = .gpi_shuffle(m_base$flows, 101L),
    support = .gpi_shuffle(m_base$support, 102L),
    n_bal = .gpi_shuffle(m_base$n_bal, 103L),
    crop_lookup = .gpi_shuffle(m_base$crop_lookup, 104L),
    items_full = .gpi_shuffle(m_base$items_full, 105L),
    stock_lu = .gpi_shuffle(m_base$stock_lu, 106L),
    lu_lookup = .gpi_shuffle(m_base$lu_lookup, 107L),
    pop_df = .gpi_shuffle(m_base$pop_df, 108L),
    excr_df = .gpi_shuffle(m_base$excr_df, 109L)
  )

  out_base <- .gpi_run_grafs(m_base, method = "processing_origin")
  out_perm <- .gpi_run_grafs(m_perm, method = "processing_origin")

  testthat::expect_identical(nrow(out_perm), nrow(out_base))
  testthat::expect_identical(out_perm$province, out_base$province)
  testthat::expect_identical(out_perm$year, out_base$year)
  testthat::expect_identical(out_perm$label, out_base$label)
  testthat::expect_identical(out_perm$align, out_base$align)
  is_txt <- out_base$label %in% c("{PROVINCE_NAME}", "{YEAR}", "{WIDTH_MAX}")
  testthat::expect_identical(out_perm$data[is_txt], out_base$data[is_txt])
  testthat::expect_equal(
    as.numeric(out_perm$data[!is_txt]),
    as.numeric(out_base$data[!is_txt]),
    tolerance = 1e-12
  )
})

testthat::test_that("GRAFS crop allocation conserves N and guards gaps", {
  m <- .gpi_grafs_bundle()
  out_po <- .gpi_run_grafs(m, method = "processing_origin")
  out_pe <- .gpi_run_grafs(m, method = "pooled_equal")

  # Both allocation methods conserve total cropland N == {CRPLNDTOTN},
  # while shifting Flour's greenhouse share only under processing_origin.
  for (yr in c(1990L, 2000L)) {
    po_sum <- sum(vapply(
      c("{PERiN}", "{PERrN}", "{NPEiN}", "{NPErN}", "{GREHN}"),
      \(lbl) .gpi_val(out_po, "Huesca", yr, lbl),
      numeric(1L)
    ))
    pe_sum <- sum(vapply(
      c("{PERiN}", "{PERrN}", "{NPEiN}", "{NPErN}", "{GREHN}"),
      \(lbl) .gpi_val(out_pe, "Huesca", yr, lbl),
      numeric(1L)
    ))
    tot_cr <- .gpi_val(out_po, "Huesca", yr, "{CRPLNDTOTN}")
    testthat::expect_equal(po_sum, tot_cr, tolerance = 1e-12)
    testthat::expect_equal(pe_sum, tot_cr, tolerance = 1e-12)
    testthat::expect_gt(
      .gpi_val(out_po, "Huesca", yr, "{GREHN}"),
      .gpi_val(out_pe, "Huesca", yr, "{GREHN}")
    )
  }

  # Missing processing_support aborts loudly under processing_origin.
  m_nosup <- m
  m_nosup$support <- m$support[0L, ]
  testthat::expect_error(
    .gpi_run_grafs(m_nosup, method = "processing_origin"),
    class = "whep_grafs_missing_support"
  )

  # Curated grafs_crop_categories invariants: valid CSV, no remapping,
  # explicit coverage failure on planted uncovered crop.
  cur <- whep:::.read_grafs_crop_categories()
  testthat::expect_no_error(whep:::.check_grafs_crop_categories(cur))
  built <- whep:::.build_grafs_crop_categories()
  testthat::expect_false(anyDuplicated(built$Name_biomass) > 0L)
  testthat::expect_true(all(
    built$crop_type %in% c("permanent", "horticulture", "non_permanent")
  ))

  # Planted missing crop aborts coverage check.
  testthat::expect_error(
    whep:::.check_grafs_crop_coverage(
      built,
      list(test_src = c("Wheat", "Synthetic Unmapped Crop"))
    ),
    class = "whep_grafs_crop_coverage_error"
  )

  # Planted remap of an existing crop aborts legacy check.
  altered <- built
  altered$crop_type[1L] <- setdiff(
    c("permanent", "horticulture", "non_permanent"),
    altered$crop_type[1L]
  )[1L]
  testthat::expect_error(
    whep:::.check_grafs_crop_legacy(altered, built),
    class = "whep_grafs_crop_remap_error"
  )
})

testthat::test_that("Input-output plots keep vertical zero-sum balance", {
  testthat::skip_if_not_installed("ggplot2")

  io1 <- .gpi_io_flows(scale = 1)
  iok <- .gpi_io_flows(scale = 2.5)
  io_perm <- list(
    flows = .gpi_shuffle(io1$flows, 202L),
    n_bal = .gpi_shuffle(io1$n_bal, 203L),
    stock_prod = io1$stock_prod
  )

  # 1. Cropland, semi-natural, and system plots: stacked areas sum to 0/yr.
  for (sys in c("Cropland", "semi_natural_agroecosystems")) {
    p_tot <- whep:::.build_plot_input_output(sys, FALSE, io1$flows, NULL)
    p_ha <- whep:::.build_plot_input_output(sys, TRUE, io1$flows, io1$n_bal)
    p_k <- whep:::.build_plot_input_output(sys, FALSE, iok$flows, NULL)
    p_pm <- whep:::.build_plot_input_output(sys, FALSE, io_perm$flows, NULL)

    testthat::expect_s3_class(p_tot, "ggplot")
    testthat::expect_identical(p_tot$labels$y, "Gg N")
    testthat::expect_identical(p_ha$labels$y, "kg N/ha")

    # Vertical zero-sum balance per year on both total and per-ha plots.
    tot_bal <- p_tot$data |>
      dplyr::summarise(net = sum(.data$MgN), .by = "Year")
    ha_bal <- p_ha$data |>
      dplyr::summarise(net = sum(.data$MgN), .by = "Year")
    testthat::expect_equal(
      tot_bal$net,
      rep(0, nrow(tot_bal)),
      tolerance = 1e-12
    )
    testthat::expect_equal(ha_bal$net, rep(0, nrow(ha_bal)), tolerance = 1e-12)

    # Exact unit conversion: (kg N/ha) * area_ha == (Gg N) * 1e6.
    lu <- whep:::.system_landuse(io1$n_bal, sys)
    ar <- whep:::.national_area(io1$n_bal, TRUE, lu)
    cmp <- dplyr::inner_join(
      p_tot$data |> dplyr::rename(gg = "MgN"),
      p_ha$data |> dplyr::rename(kgha = "MgN"),
      by = c("Year", "Type")
    ) |>
      dplyr::left_join(ar, by = "Year")
    testthat::expect_equal(
      cmp$kgha * cmp$area_ha,
      cmp$gg * 1e6,
      tolerance = 1e-9
    )

    # Linear k-scaling equivariance and permutation invariance.
    testthat::expect_equal(
      p_k$data$MgN,
      2.5 * p_tot$data$MgN,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      dplyr::arrange(p_pm$data, .data$Year, .data$Type),
      dplyr::arrange(p_tot$data, .data$Year, .data$Type),
      tolerance = 1e-12
    )

    built <- ggplot2::ggplot_build(p_tot)
    testthat::expect_gte(length(built$data), 2L)
  }

  # 2. Agro-food system plot and livestock example plot zero-sum balance.
  p_sys <- whep:::.build_plot_system(io1$flows, FALSE, NULL)
  p_sys_ha <- whep:::.build_plot_system(io1$flows, TRUE, io1$n_bal)
  sys_bal <- p_sys$data |>
    dplyr::summarise(net = sum(.data$MgN), .by = "Year")
  testthat::expect_equal(sys_bal$net, rep(0, nrow(sys_bal)), tolerance = 1e-12)
  testthat::expect_identical(p_sys$labels$y, "Gg N")
  testthat::expect_identical(p_sys_ha$labels$y, "kg N/ha")

  p_lv <- whep:::.plot_livestock_example(io1$flows)
  lv_bal <- p_lv$data |>
    dplyr::summarise(net = sum(.data$MgN), .by = "Year")
  testthat::expect_equal(lv_bal$net, rep(0, nrow(lv_bal)), tolerance = 1e-12)

  # Livestock feed by origin == livestock feed by destiny; split == unsplit
  # when each item belongs to one livestock system.
  f_dest <- whep:::.livestock_feed_inputs(io1$flows) |>
    dplyr::summarise(tot = sum(.data$MgN), .by = "Year")
  f_orig <- whep:::.livestock_feed_by_origin(io1$flows) |>
    dplyr::summarise(tot = sum(.data$MgN), .by = "Year")
  testthat::expect_equal(f_orig$tot, f_dest$tot, tolerance = 1e-12)

  imap <- whep:::.livestock_prod_type_map(io1$stock_prod)
  p_unsplit <- whep:::.livestock_production(io1$flows)
  p_split <- whep:::.livestock_production_split(io1$flows, imap) |>
    dplyr::summarise(MgN = sum(.data$MgN), .by = "Year")
  testthat::expect_equal(p_split$MgN, p_unsplit$MgN, tolerance = 1e-12)

  # Patchwork panel label truthfulness when per_ha applies vs falls back.
  if (requireNamespace("patchwork", quietly = TRUE)) {
    p_cr_ha <- whep:::.build_plot_input_output(
      "Cropland",
      TRUE,
      io1$flows,
      io1$n_bal
    )
    p_sn_ha <- whep:::.build_plot_input_output(
      "semi_natural_agroecosystems",
      TRUE,
      io1$flows,
      io1$n_bal
    )
    lbl_ok <- whep:::.label_input_output_panels(
      p_cr_ha,
      p_sn_ha,
      c("cropland", "semi-natural")
    )
    testthat::expect_true(lbl_ok$applied)
    testthat::expect_identical(lbl_ok$p1$labels$y, "kg N / ha cropland")
    testthat::expect_identical(lbl_ok$p2$labels$y, "kg N / ha semi-natural")

    p_cr_gg <- whep:::.build_plot_input_output(
      "Cropland",
      FALSE,
      io1$flows,
      NULL
    )
    lbl_no <- whep:::.label_input_output_panels(
      p_cr_gg,
      p_sn_ha,
      c("cropland", "semi-natural")
    )
    testthat::expect_false(lbl_no$applied)
  }
})

# ---- B. Provincial & National N Destiny Mass-Conservation Invariants -------

testthat::test_that("Processing substitution conserves element N", {
  coefs <- .gpi_proc_coefs()
  make_prod <- function(k) {
    tibble::tribble(
      ~Year, ~Province_name, ~Name_biomass, ~Item,    ~prod_type, ~LandUse,
      ~Irrig_cat,  ~production_fm, ~Box,
      # Wheat: over-producing cf (flour 0.9 + bran 0.5 -> n_out > n_in)
      2000L, "Huesca",       "Wheat",       "Wheat",  "Product",  "Cropland",
      "Rainfed",   100 * k,        "Cropland",
      2000L, "Huesca",       "Wheat",       "Wheat",  "Product",  "Cropland",
      "Irrigated", 50 * k,         "Cropland",
      # Olives: N-poor output (oil cf 0.2 -> positive processing_losses)
      2000L, "Huesca",       "Olive",       "Olives", "Product",  "Cropland",
      "Rainfed",   80 * k,         "Cropland",
      2000L, "Huesca",       "Olive",       "Olives", "Product",  "Cropland",
      "Irrigated", 40 * k,         "Cropland",
      # Livestock box passes through completely unprocessed
      2000L, "Huesca",       "Wheat",       "Wheat",  "Product",  "Livestock",
      NA_character_, 25 * k,       "Livestock"
    )
  }
  make_sc <- function(k) {
    tibble::tribble(
        ~Year, ~Item,    ~ProcessedItem, ~value_to_process, ~cf,
        2000L, "Wheat",  "Wheat flour",  120 * k,           0.90,
        2000L, "Wheat",  "Wheat bran",   120 * k,           0.50,
        2000L, "Olives", "Olive Oil",    90 * k,            0.20
      )
  }

  prod1 <- make_prod(1)
  sc1 <- make_sc(1)
  nat1 <- whep:::.national_item_production(
    dplyr::filter(prod1, .data$Box == "Cropland")
  )
  sh1 <- whep:::.calculate_processing_shares(sc1, nat1)
  res1 <- whep:::.calculate_processed_amounts(
    prod1,
    sh1,
    sc1,
    coefs,
    include_support = TRUE
  )

  # Price primary production before and after processing using the exact
  # same N density helper.
  n_before <- whep:::.add_product_n_per_fm(
    dplyr::filter(prod1, .data$Box == "Cropland"),
    coefs
  ) |>
    dplyr::summarise(
      n_before = sum(.data$production_fm * .data$n_per_fm),
      .by = c("Year", "Province_name", "Name_biomass")
    )
  n_nonproc <- whep:::.add_product_n_per_fm(
    dplyr::filter(res1$non_processed, .data$Box == "Cropland"),
    coefs
  ) |>
    dplyr::summarise(
      n_nonproc = sum(.data$production_fm * .data$n_per_fm),
      .by = c("Year", "Province_name", "Name_biomass")
    )
  n_out <- whep:::.add_product_n_per_fm(res1$processed_items, coefs) |>
    dplyr::summarise(
      n_proc_out = sum(.data$production_fm * .data$n_per_fm),
      .by = c("Year", "Province_name", "Name_biomass")
    )
  n_loss <- res1$processing_losses |>
    dplyr::left_join(
      coefs$items |> dplyr::select(Item = "item", "Name_biomass"),
      by = "Item"
    ) |>
    dplyr::summarise(
      n_loss = sum(.data$MgN),
      .by = c("Year", "Province_name", "Name_biomass")
    )

  bal <- n_before |>
    dplyr::left_join(
      n_nonproc,
      by = c("Year", "Province_name", "Name_biomass")
    ) |>
    dplyr::left_join(n_out, by = c("Year", "Province_name", "Name_biomass")) |>
    dplyr::left_join(n_loss, by = c("Year", "Province_name", "Name_biomass")) |>
    dplyr::mutate(n_loss = dplyr::coalesce(.data$n_loss, 0))

  # Exact element-level N conservation for BOTH Wheat and Olive!
  testthat::expect_equal(
    bal$n_nonproc + bal$n_proc_out + bal$n_loss,
    bal$n_before,
    tolerance = 1e-12
  )
  # Wheat over-produced -> zero loss; Olive N-poor -> positive loss.
  testthat::expect_equal(bal$n_loss[bal$Name_biomass == "Wheat"], 0)
  testthat::expect_gt(bal$n_loss[bal$Name_biomass == "Olive"], 0)

  # Non-cropland (Livestock) row untouched.
  lv_after <- dplyr::filter(res1$non_processed, .data$Box == "Livestock")
  testthat::expect_equal(lv_after$production_fm, 25)

  # Processing crop support conserves exact processed output N per Item.
  sup_tot <- res1$processing_support |>
    dplyr::summarise(sup_n = sum(.data$support_n), .by = "Item") |>
    dplyr::arrange(.data$Item)
  out_tot <- whep:::.add_product_n_per_fm(res1$processed_items, coefs) |>
    dplyr::summarise(
      out_n = sum(.data$production_fm * .data$n_per_fm),
      .by = "Item"
    ) |>
    dplyr::arrange(.data$Item)
  testthat::expect_equal(sup_tot$sup_n, out_tot$out_n, tolerance = 1e-12)

  # Zero-input closure.
  prod0 <- make_prod(0)
  res0 <- whep:::.calculate_processed_amounts(
    prod0,
    sh1,
    sc1,
    coefs,
    include_support = TRUE
  )
  testthat::expect_true(all(res0$non_processed$production_fm == 0))
  testthat::expect_true(all(res0$processed_items$production_fm == 0))
  testthat::expect_identical(nrow(res0$processing_losses), 0L)
  testthat::expect_identical(nrow(res0$processing_support), 0L)

  # Linear k-scaling equivariance.
  prodk <- make_prod(4.2)
  sck <- make_sc(4.2)
  natk <- whep:::.national_item_production(
    dplyr::filter(prodk, .data$Box == "Cropland")
  )
  shk <- whep:::.calculate_processing_shares(sck, natk)
  testthat::expect_equal(shk$share_processing, sh1$share_processing)
  resk <- whep:::.calculate_processed_amounts(
    prodk,
    shk,
    sck,
    coefs,
    include_support = TRUE
  )
  testthat::expect_equal(
    resk$non_processed$production_fm,
    4.2 * res1$non_processed$production_fm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    resk$processed_items$production_fm,
    4.2 * res1$processed_items$production_fm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    resk$processing_losses$MgN,
    4.2 * res1$processing_losses$MgN,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    resk$processing_support$support_n,
    4.2 * res1$processing_support$support_n,
    tolerance = 1e-12
  )

  # Contract error guards: unscaled output and duplicate scaling keys.
  bad_out <- tibble::tibble(
    Year = 2000L,
    Province_name = "Huesca",
    Name_biomass = "Wheat",
    Item = "Wheat flour",
    from_item = "Unmatched",
    Box = "Cropland",
    production_fm = 10,
    prod_type = "Product"
  )
  empty_scale <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    Item = character(),
    output_scale = double(),
    remove_mass = double(),
    processing_loss_n = double()
  )
  testthat::expect_error(
    whep:::.scale_processed_items(bad_out, empty_scale),
    class = "whep_processing_scale_missing"
  )

  dup_scale <- tibble::tibble(
    Year = c(2000L, 2000L),
    Province_name = c("Huesca", "Huesca"),
    Name_biomass = c("Wheat", "Wheat"),
    Item = c("Wheat", "Wheat"),
    output_scale = c(0.8, 0.9)
  )
  cand <- dplyr::mutate(
    dplyr::filter(prod1, .data$Item == "Wheat", .data$Box == "Cropland"),
    processed_fm = 0.5 * .data$production_fm
  )
  outs <- whep:::.expand_processed_items(cand, sc1, coefs$items)
  testthat::expect_error(
    whep:::.processing_crop_support(cand, outs, dup_scale, coefs),
    class = "whep_duplicate_processing_scaling"
  )
})

testthat::test_that("Provincial feed, pop, and destiny shares sum to 1", {
  # 1. Feed shares across all 14 recognised livestock categories + zero case.
  intake <- tibble::tribble(
      ~Year, ~Province_name, ~item_cbs, ~Livestock_cat,  ~intake_MgFM,
      2000L, "Huesca",       "Barley",  "Cattle_meat",   30,
      2000L, "Huesca",       "Barley",  "Cattle_milk",   15,
      2000L, "Huesca",       "Barley",  "Sheep",         10,
      2000L, "Huesca",       "Barley",  "Goats",         5,
      2000L, "Huesca",       "Barley",  "Horses",        3,
      2000L, "Huesca",       "Barley",  "Donkeys_mules", 2,
      2000L, "Huesca",       "Barley",  "Pigs",          20,
      2000L, "Huesca",       "Barley",  "Poultry",       10,
      2000L, "Huesca",       "Barley",  "Rabbits",       4,
      2000L, "Huesca",       "Barley",  "Fur animals",   1,
      2000L, "Huesca",       "Barley",  "Other",         2,
      2000L, "Huesca",       "Barley",  "Other_birds",   3,
      2000L, "Huesca",       "Barley",  "Aquaculture",   15,
      2000L, "Huesca",       "Barley",  "Pets",          8,
      2000L, "Teruel",       "Barley",  "Pets",          12
    )
  fd <- whep:::.add_feed(intake)
  # Mass conservation: feed + food_pets == total intake per province-item.
  tot_in <- intake |>
    dplyr::summarise(
      tot = sum(.data$intake_MgFM),
      .by = c("Year", "Province_name", "item_cbs")
    ) |>
    dplyr::rename(Item = "item_cbs")
  cmp_fd <- dplyr::inner_join(
    fd$feed_intake,
    tot_in,
    by = c("Year", "Province_name", "Item")
  )
  testthat::expect_equal(
    cmp_fd$feed + cmp_fd$food_pets,
    cmp_fd$tot,
    tolerance = 1e-12
  )

  sh <- dplyr::inner_join(
    fd$feed_intake,
    fd$feed_share_rum_mono,
    by = c("Year", "Province_name", "Item")
  )
  pos_sh <- dplyr::filter(sh, .data$feed > 0)
  zero_sh <- dplyr::filter(sh, .data$feed == 0)
  testthat::expect_equal(
    pos_sh$share_rum + pos_sh$share_mono + pos_sh$share_aqua,
    rep(1, nrow(pos_sh)),
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    zero_sh$share_rum == 0 &
      zero_sh$share_mono == 0 &
      zero_sh$share_aqua == 0
  ))

  # 2. Population shares sum to 1 per year, scale-invariant, and conserve
  # national food and other_uses totals when disaggregating to provinces.
  pop <- tibble::tribble(
      ~Year, ~Province_name, ~Pop_Mpeop_yg,
      1990L, "Huesca",       0.20,
      1990L, "Teruel",       0.15,
      1990L, "Zaragoza",     0.65,
      2000L, "Huesca",       0.22,
      2000L, "Teruel",       0.13,
      2000L, "Zaragoza",     0.90
    )
  psh <- whep:::.calculate_population_share(pop)
  psh_k <- whep:::.calculate_population_share(
    dplyr::mutate(pop, Pop_Mpeop_yg = 5.5 * .data$Pop_Mpeop_yg)
  )
  testthat::expect_equal(psh_k$Pop_share, psh$Pop_share, tolerance = 1e-12)
  yr_sums <- psh |>
    dplyr::summarise(s = sum(.data$Pop_share), .by = "Year")
  testthat::expect_equal(yr_sums$s, rep(1, nrow(yr_sums)), tolerance = 1e-12)

  pie <- tibble::tribble(
      ~Year, ~Item,   ~Element,          ~Destiny,     ~Value_destiny,
      1990L, "Wheat", "Domestic_supply", "Food",       500,
      1990L, "Wheat", "Domestic_supply", "Other_uses", 40,
      2000L, "Wheat", "Domestic_supply", "Food",       620,
      2000L, "Wheat", "Domestic_supply", "Other_uses", 55
    )
  fou <- whep:::.calculate_food_and_other_uses(psh, pie)
  fou_tot <- fou |>
    dplyr::summarise(
      Food = sum(.data$food),
      Other_uses = sum(.data$other_uses),
      .by = c("Year", "Item")
    )
  testthat::expect_equal(fou_tot$Food, c(500, 620), tolerance = 1e-12)
  testthat::expect_equal(fou_tot$Other_uses, c(40, 55), tolerance = 1e-12)

  # 3. .combine_destinies conserves demand across multi-regime AND
  # zero-production multi-row shapes.
  prod_df <- tibble::tribble(
      ~Year, ~Province_name, ~Item,    ~Box,       ~Irrig_cat,  ~production_n,
      2000L, "Huesca",       "Wheat",  "Cropland", "Rainfed",   75,
      2000L, "Huesca",       "Wheat",  "Cropland", "Irrigated", 25,
      2000L, "Teruel",       "Barley", "Cropland", "Rainfed",   0,
      2000L, "Teruel",       "Barley", "Cropland", "Irrigated", 0
    )
  feed_df <- tibble::tribble(
      ~Year, ~Province_name, ~Item,    ~feed, ~food_pets,
      2000L, "Huesca",       "Wheat",  40,    5,
      2000L, "Teruel",       "Barley", 30,    2
    )
  food_df <- tibble::tribble(
      ~Year, ~Province_name, ~Item,    ~food, ~other_uses,
      2000L, "Huesca",       "Wheat",  60,    10,
      2000L, "Teruel",       "Barley", 18,    6
    )
  comb <- whep:::.combine_destinies(prod_df, feed_df, food_df)
  comb_tot <- comb |>
    dplyr::summarise(
      prod = sum(.data$production_n),
      food = sum(.data$food),
      oth = sum(.data$other_uses),
      feed = sum(.data$feed),
      .by = c("Year", "Province_name", "Item")
    ) |>
    dplyr::arrange(.data$Province_name)
  testthat::expect_equal(comb_tot$prod, c(100, 0), tolerance = 1e-12)
  testthat::expect_equal(comb_tot$food, c(65, 20), tolerance = 1e-12)
  testthat::expect_equal(comb_tot$oth, c(10, 6), tolerance = 1e-12)
  testthat::expect_equal(comb_tot$feed, c(40, 30), tolerance = 1e-12)

  # 4. .calculate_consumption_shares sums to 1 when local_total > 0, else 0.
  csh <- whep:::.calculate_consumption_shares(comb)
  pos_c <- dplyr::filter(csh, .data$local_total > 0)
  zero_c <- dplyr::filter(csh, .data$local_total == 0)
  testthat::expect_equal(
    pos_c$food_share + pos_c$other_uses_share + pos_c$feed_share,
    rep(1, nrow(pos_c)),
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    zero_c$food_share == 0 &
      zero_c$other_uses_share == 0 &
      zero_c$feed_share == 0
  ))
})

testthat::test_that("Provincial trade, split, soil, and seed conserve N", {
  make_trade_in <- function(k) {
    tibble::tribble(
        ~Year, ~Province_name, ~Item,       ~Box,       ~Irrig_cat,
        ~production_n, ~food,  ~other_uses, ~feed,
        # Net exporter (production > demand)
        2000L, "Huesca",       "Wheat",     "Cropland", "Rainfed",
        120 * k,       45 * k, 10 * k,      35 * k,
        # Net importer (demand > production)
        2000L, "Teruel",       "Wheat",     "Cropland", "Rainfed",
        30 * k,        50 * k, 5 * k,       25 * k,
        # Pure import (production == 0, demand > 0)
        2000L, "Teruel",       "Soyabeans", "Cropland", NA_character_,
        0,             5 * k,  0,           45 * k,
        # Zero-input closed row
        2000L, "Huesca",       "Oats",      "Cropland", "Rainfed",
        0,             0,      0,           0
      )
  }
  items_full <- tibble::tribble(
      ~item,       ~Name_biomass, ~group,
      "Wheat",     "Wheat",       "Primary crops",
      "Soyabeans", "Soyabeans",   "Primary crops",
      "Oats",      "Oats",        "Primary crops"
    )
  fsh <- tibble::tribble(
      ~Year, ~Province_name, ~Item,       ~share_rum, ~share_mono, ~share_aqua,
      2000L, "Huesca",       "Wheat",     0.5,        0.4,         0.1,
      2000L, "Teruel",       "Wheat",     0.2,        0.7,         0.1,
      2000L, "Teruel",       "Soyabeans", 0.1,        0.6,         0.3
    )

  tr1 <- whep:::.calculate_trade(make_trade_in(1))
  # Exact accounting identity & complementary slackness on every row.
  testthat::expect_equal(
    tr1$production_n + tr1$import,
    tr1$food + tr1$other_uses + tr1$feed + tr1$export,
    tolerance = 1e-12
  )
  testthat::expect_true(all(tr1$export >= 0 & tr1$import >= 0))
  testthat::expect_true(all(tr1$export * tr1$import == 0))
  # Zero-input closure.
  oats <- dplyr::filter(tr1, .data$Item == "Oats")
  testthat::expect_equal(oats$export, 0)
  testthat::expect_equal(oats$import, 0)

  fin1 <- whep:::.finalize_prod_destiny(tr1, items_full, NULL, fsh)
  testthat::expect_true(all(fin1$MgN > 0))

  # Supply-side conservation: local consumption + export == production_n.
  sup_side <- fin1 |>
    dplyr::filter(.data$Origin == .data$Box) |>
    dplyr::summarise(
      dom_n = sum(.data$MgN),
      .by = c("Year", "Province_name", "Item", "Box", "Irrig_cat")
    )
  exp_sup <- tr1 |>
    dplyr::filter(.data$production_n > 0) |>
    dplyr::left_join(
      sup_side,
      by = c("Year", "Province_name", "Item", "Box", "Irrig_cat")
    )
  testthat::expect_equal(exp_sup$dom_n, exp_sup$production_n, tolerance = 1e-12)

  # Demand-side conservation per (Year, Province_name, Item).
  dem_side <- fin1 |>
    dplyr::summarise(
      food_out = sum(.data$MgN[.data$Destiny == "population_food"]),
      oth_out = sum(.data$MgN[.data$Destiny == "population_other_uses"]),
      rum_out = sum(.data$MgN[.data$Destiny == "livestock_rum"]),
      mono_out = sum(.data$MgN[.data$Destiny == "livestock_mono"]),
      aqua_out = sum(.data$MgN[.data$Destiny == "aquaculture"]),
      imp_out = sum(.data$MgN[.data$Origin == "Outside"]),
      exp_out = sum(.data$MgN[.data$Destiny == "export"]),
      .by = c("Year", "Province_name", "Item")
    )
  ref_dem <- tr1 |>
    dplyr::filter(.data$Item != "Oats") |>
    dplyr::left_join(fsh, by = c("Year", "Province_name", "Item")) |>
    dplyr::left_join(dem_side, by = c("Year", "Province_name", "Item"))

  testthat::expect_equal(ref_dem$food_out, ref_dem$food, tolerance = 1e-12)
  testthat::expect_equal(ref_dem$oth_out, ref_dem$other_uses, tolerance = 1e-12)
  testthat::expect_equal(
    ref_dem$rum_out + ref_dem$mono_out + ref_dem$aqua_out,
    ref_dem$feed,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ref_dem$rum_out,
    ref_dem$feed * ref_dem$share_rum,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ref_dem$mono_out,
    ref_dem$feed * ref_dem$share_mono,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ref_dem$aqua_out,
    ref_dem$feed * ref_dem$share_aqua,
    tolerance = 1e-12
  )
  testthat::expect_equal(ref_dem$imp_out, ref_dem$import, tolerance = 1e-12)
  testthat::expect_equal(ref_dem$exp_out, ref_dem$export, tolerance = 1e-12)

  # Linear k-scaling equivariance & permutation invariance.
  trk <- whep:::.calculate_trade(make_trade_in(3.1))
  fink <- whep:::.finalize_prod_destiny(trk, items_full, NULL, fsh)
  fin_p <- whep:::.finalize_prod_destiny(
    .gpi_shuffle(tr1, 301L),
    .gpi_shuffle(items_full, 302L),
    NULL,
    .gpi_shuffle(fsh, 303L)
  )
  cmp_k <- dplyr::inner_join(
    fin1 |> dplyr::rename(m1 = "MgN"),
    fink |> dplyr::rename(mk = "MgN"),
    by = c(
      "Year",
      "Province_name",
      "Item",
      "Box",
      "Irrig_cat",
      "Origin",
      "Destiny"
    )
  )
  testthat::expect_identical(nrow(cmp_k), nrow(fin1))
  testthat::expect_equal(cmp_k$mk, 3.1 * cmp_k$m1, tolerance = 1e-12)
  testthat::expect_equal(
    dplyr::arrange(
      fin_p,
      .data$Year,
      .data$Province_name,
      .data$Item,
      .data$Origin,
      .data$Destiny
    ),
    dplyr::arrange(
      fin1,
      .data$Year,
      .data$Province_name,
      .data$Item,
      .data$Origin,
      .data$Destiny
    ),
    tolerance = 1e-12
  )

  # Soil inputs preserve exact sums across all 5 origins and drop zeros.
  soil_in <- tibble::tribble(
      ~Year, ~Province_name, ~Item,   ~Irrig_cat, ~Box,
      ~deposition, ~fixation, ~synthetic, ~manure, ~urban,
      2000L, "Huesca",       "Wheat", "Rainfed",  "Cropland",
      12,          0,         80,         25,      5,
      2000L, "Teruel",       "Wheat", "Rainfed",  "Cropland",
      8,           4,         40,         10,      0
    )
  with_soil <- whep:::.add_n_soil_inputs(fin1, soil_in)
  soil_out <- dplyr::filter(
    with_soil,
    .data$Origin %in%
      c("Deposition", "Fixation", "Synthetic", "Livestock", "People")
  )
  testthat::expect_true(all(soil_out$MgN != 0))
  testthat::expect_equal(
    sum(soil_out$MgN),
    sum(
      soil_in$deposition +
        soil_in$fixation +
        soil_in$synthetic +
        soil_in$manure +
        soil_in$urban
    ),
    tolerance = 1e-12
  )

  # Seed removal: deducts exact seed from single-regime Product, enforces
  # 50% cap, and leaves Residue and Grass rows completely untouched.
  npp_s <- tibble::tribble(
      ~Year, ~Province_name, ~Item,    ~LandUse,   ~Area_ygpit_ha,
      2000L, "Huesca",       "Wheat",  "Cropland", 100,
      2000L, "Huesca",       "Barley", "Cropland", 100
    )
  pie_s <- tibble::tribble(
      ~Year, ~Item,    ~Element,          ~Destiny, ~Value_destiny,
      2000L, "Wheat",  "Domestic_supply", "Seed",   20,
      2000L, "Barley", "Domestic_supply", "Seed",   80
    )
  prod_s <- tibble::tribble(
      ~Year, ~Province_name, ~Name_biomass, ~Item,    ~prod_type, ~LandUse,
      ~Irrig_cat, ~production_fm, ~Box,
      2000L, "Huesca",       "Wheat",       "Wheat",  "Product",  "Cropland",
      "Rainfed",  200,            "Cropland",
      2000L, "Huesca",       "Wheat",       "Wheat",  "Residue",  "Cropland",
      "Rainfed",  150,            "Cropland",
      2000L, "Huesca",       "Barley",      "Barley", "Product",  "Cropland",
      "Rainfed",  100,            "Cropland",
      2000L, "Huesca",       "Fallow",      "Wheat",  "Grass",    "Cropland",
      "Rainfed",  50,             "Cropland"
    )
  no_seed <- whep:::.remove_seeds_from_system(npp_s, pie_s, prod_s)
  testthat::expect_equal(no_seed$production_fm, c(180, 150, 50, 50))
})

testthat::test_that("Food edible/inedible split and protein conserve N", {
  items_full <- tibble::tribble(
      ~item,       ~Name_biomass,
      "Olives",    "Olive",
      "Wheat",     "Wheat",
      "Mystery",   "Unknown"
    )
  bio <- tibble::tribble(
      ~Name_biomass, ~Edible_portion,
      "Olive",       0.75,
      "Wheat",       1.00,
      "Unknown",     NA_real_
    )
  pre <- tibble::tribble(
      ~year, ~province_name, ~item,     ~irrig_cat, ~box,       ~origin,
      ~destiny,          ~mg_n,
      2000L, "Huesca",       "Olives",  "Rainfed",  "Cropland", "Cropland",
      "population_food", 40,
      2000L, "Huesca",       "Wheat",   "Rainfed",  "Cropland", "Cropland",
      "population_food", 60,
      2000L, "Huesca",       "Mystery", "Rainfed",  "Cropland", "Cropland",
      "population_food", 20,
      2000L, "Huesca",       "Olives",  "Rainfed",  "Cropland", "Cropland",
      "export",          15
    )

  spl <- whep:::.split_food_inedible_loss(pre, items_full, bio)
  # Exact N conservation for every item's food flow + untouched export.
  food_tot <- spl |>
    dplyr::filter(
      .data$destiny %in% c("population_food", "population_food_inedible")
    ) |>
    dplyr::summarise(mg_n = sum(.data$mg_n), .by = "item") |>
    dplyr::arrange(.data$item)
  pre_food <- pre |>
    dplyr::filter(.data$destiny == "population_food") |>
    dplyr::arrange(.data$item)
  testthat::expect_equal(food_tot$mg_n, pre_food$mg_n, tolerance = 1e-12)
  testthat::expect_equal(
    spl$mg_n[spl$destiny == "export"],
    15,
    tolerance = 1e-12
  )
  # Only Olives (Edible_portion = 0.75) emits an inedible row.
  ined <- dplyr::filter(spl, .data$destiny == "population_food_inedible")
  testthat::expect_identical(ined$item, "Olives")
  testthat::expect_equal(ined$mg_n, 10, tolerance = 1e-12)

  pop <- tibble::tibble(
    year = 2000L,
    province_name = "Huesca",
    population = 200000
  )
  pr_ed <- whep::build_food_protein_destiny(spl, pop, "edible_portion")
  pr_wh <- whep::build_food_protein_destiny(spl, pop, "whole_commodity")
  testthat::expect_lt(pr_ed$protein_g_cap_day, pr_wh$protein_g_cap_day)
  testthat::expect_equal(
    pr_wh$protein_g_cap_day,
    120 * 6.25 * 1e6 / 200000 / 365,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pr_ed$protein_g_cap_day,
    110 * 6.25 * 1e6 / 200000 / 365,
    tolerance = 1e-12
  )

  # Scaling equivariance: k in mg_n -> k * protein; c in pop -> (1/c) * protein.
  spl_k <- dplyr::mutate(spl, mg_n = 2.4 * .data$mg_n)
  pop_c <- dplyr::mutate(pop, population = 1.6 * .data$population)
  pr_kc <- whep::build_food_protein_destiny(spl_k, pop_c, "edible_portion")
  testthat::expect_equal(
    pr_kc$protein_g_cap_day,
    pr_ed$protein_g_cap_day * (2.4 / 1.6),
    tolerance = 1e-12
  )
})

testthat::test_that("National aggregation conserves N and nets trade", {
  make_prov <- function(k) {
    tibble::tribble(
      ~year, ~province_name, ~item,       ~irrig_cat,    ~box,
      ~origin,     ~destiny,                ~mg_n,
      # Huesca: Wheat net exporter (prod = 100 = 40 food + 20 rum + 40 exp)
      2000L, "Huesca",       "Wheat",     "Rainfed",     "Cropland",
      "Cropland",  "population_food",       40 * k,
      2000L, "Huesca",       "Wheat",     "Irrigated",   "Cropland",
      "Cropland",  "livestock_rum",         20 * k,
      2000L, "Huesca",       "Wheat",     "Rainfed",     "Cropland",
      "Cropland",  "export",                40 * k,
      # Teruel: Wheat net importer (prod = 20, cons = 50 -> import = 30)
      2000L, "Teruel",       "Wheat",     "Rainfed",     "Cropland",
      "Cropland",  "population_food",       20 * k,
      2000L, "Teruel",       "Wheat",     NA_character_, "Cropland",
      "Outside",   "population_food",       15 * k,
      2000L, "Teruel",       "Wheat",     NA_character_, "Cropland",
      "Outside",   "livestock_mono",        10 * k,
      2000L, "Teruel",       "Wheat",     NA_character_, "Cropland",
      "Outside",   "population_other_uses", 5 * k,
      # National aquaculture feed row (included before provincial filtering)
      2000L, "National",     "Wheat",     NA_character_, "Cropland",
      "Outside",   "aquaculture",           4 * k,
      # Soil inputs (kept < crop flows so dominant Box stays Cropland)
      2000L, "Huesca",       "Wheat",     "Rainfed",     NA_character_,
      "Synthetic", "Cropland",              25 * k,
      2000L, "Teruel",       "Wheat",     "Rainfed",     NA_character_,
      "Synthetic", "Cropland",              15 * k,
      # Processing losses
      2000L, "Huesca",       "Wheat",     "Rainfed",     "Cropland",
      "Cropland",  "processing_losses",     6 * k,
      # Purely imported item (zero domestic production)
      2000L, "Huesca",       "Soyabeans", NA_character_, "Cropland",
      "Outside",   "livestock_mono",        18 * k,
      2000L, "Teruel",       "Soyabeans", NA_character_, "Cropland",
      "Outside",   "livestock_rum",         12 * k
    )
  }

  prov1 <- make_prov(1)
  nat1 <- whep:::.assemble_n_nat_destiny(prov1)
  testthat::expect_true(all(nat1$province_name == "Spain"))

  # 1. Exact production conservation per item (excluding processing_losses).
  prod_p <- prov1 |>
    dplyr::filter(
      !is.na(.data$origin),
      !is.na(.data$box),
      .data$origin == .data$box,
      .data$destiny != "processing_losses"
    ) |>
    dplyr::summarise(p = sum(.data$mg_n), .by = "item")
  prod_n <- nat1 |>
    dplyr::filter(
      !is.na(.data$origin),
      !is.na(.data$box),
      .data$origin == .data$box,
      .data$destiny != "processing_losses"
    ) |>
    dplyr::summarise(p = sum(.data$mg_n), .by = "item")
  testthat::expect_equal(prod_n$p, prod_p$p, tolerance = 1e-12)

  # 2. Exact consumption conservation across every consumption destiny.
  cons_d <- c(
    "population_food",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture"
  )
  c_p <- prov1 |>
    dplyr::filter(.data$destiny %in% cons_d) |>
    dplyr::summarise(v = sum(.data$mg_n), .by = c("item", "destiny")) |>
    dplyr::arrange(.data$item, .data$destiny)
  c_n <- nat1 |>
    dplyr::filter(.data$destiny %in% cons_d) |>
    dplyr::summarise(v = sum(.data$mg_n), .by = c("item", "destiny")) |>
    dplyr::arrange(.data$item, .data$destiny)
  testthat::expect_identical(c_n$destiny, c_p$destiny)
  testthat::expect_equal(c_n$v, c_p$v, tolerance = 1e-12)

  # 3. Exact soil input and processing loss conservation.
  testthat::expect_equal(
    sum(nat1$mg_n[nat1$origin == "Synthetic"]),
    sum(prov1$mg_n[prov1$origin == "Synthetic"]),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(nat1$mg_n[nat1$destiny == "processing_losses"]),
    sum(prov1$mg_n[prov1$destiny == "processing_losses"]),
    tolerance = 1e-12
  )

  # 4. Inter-provincial trade netting for Wheat:
  # prov_export = 40, prov_import = 34 -> internal trade netted = 34,
  # nat_export = 6, nat_import = 0 (net trade = +6 conserved!).
  w_exp_p <- sum(prov1$mg_n[prov1$item == "Wheat" & prov1$destiny == "export"])
  w_imp_p <- sum(prov1$mg_n[prov1$item == "Wheat" & prov1$origin == "Outside"])
  w_exp_n <- sum(nat1$mg_n[nat1$item == "Wheat" & nat1$destiny == "export"])
  w_imp_n <- sum(nat1$mg_n[nat1$item == "Wheat" & nat1$origin == "Outside"])
  testthat::expect_lt(w_exp_n, w_exp_p)
  testthat::expect_lt(w_imp_n, w_imp_p)
  testthat::expect_equal(
    w_exp_p - w_exp_n,
    w_imp_p - w_imp_n,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    w_exp_n - w_imp_n,
    w_exp_p - w_imp_p,
    tolerance = 1e-12
  )
  testthat::expect_equal(w_exp_n * w_imp_n, 0)
  testthat::expect_equal(w_exp_n, 6, tolerance = 1e-12)

  # 5. Idempotence: aggregating an already-national table is a no-op.
  nat2 <- whep:::.assemble_n_nat_destiny(nat1)
  testthat::expect_equal(nat2, nat1, tolerance = 1e-12)

  # 6. Linear k-scaling equivariance, permutation invariance, empty closure.
  natk <- whep:::.assemble_n_nat_destiny(make_prov(2.7))
  testthat::expect_equal(natk$mg_n, 2.7 * nat1$mg_n, tolerance = 1e-12)

  nat_p <- whep:::.assemble_n_nat_destiny(.gpi_shuffle(prov1, 404L))
  testthat::expect_equal(nat_p, nat1, tolerance = 1e-12)

  nat_empty <- whep:::.assemble_n_nat_destiny(prov1[0L, ])
  testthat::expect_identical(nrow(nat_empty), 0L)
})

testthat::test_that("Soil inputs and livestock NUE conserve N and abort", {
  nb <- tibble::tribble(
      ~Year, ~Province_name, ~Name_biomass, ~LandUse,          ~Irrig_cat,
      ~Deposition, ~BNF, ~Synthetic, ~Excreta, ~Solid, ~Liquid, ~Urban,
      2000L, "Huesca",       "Wheat",       "Cropland",        "Rainfed",
      10,          5,    80,         4,        12,     8,       6,
      2000L, "Huesca",       "Conifers",    "Forest_high",     "Rainfed",
      15,          2,    0,          3,        0,      0,       0,
      2000L, "Teruel",       "Grass",       "Pasture_Shrubland", "Rainfed",
      8,           6,    0,          10,       5,      0,       0
    )
  cb <- tibble::tribble(
      ~Name_biomass, ~Item,
      "Wheat",       "Wheat and products",
      "Conifers",    "Wood",
      "Grass",       "Grassland"
    )

  si1 <- whep:::.calculate_n_soil_inputs(nb, cb)
  # Exact 5-channel mass conservation.
  testthat::expect_equal(sum(si1$deposition), sum(nb$Deposition))
  testthat::expect_equal(sum(si1$fixation), sum(nb$BNF))
  testthat::expect_equal(sum(si1$synthetic), sum(nb$Synthetic))
  testthat::expect_equal(
    sum(si1$manure),
    sum(nb$Excreta + nb$Solid + nb$Liquid)
  )
  testthat::expect_equal(sum(si1$urban), sum(nb$Urban))

  # Linear k-scaling equivariance & permutation invariance.
  nb_k <- nb |>
    dplyr::mutate(
      dplyr::across(
        c(
          "Deposition",
          "BNF",
          "Synthetic",
          "Excreta",
          "Solid",
          "Liquid",
          "Urban"
        ),
        \(x) 3.3 * x
      )
    )
  sik <- whep:::.calculate_n_soil_inputs(nb_k, cb)
  testthat::expect_equal(sik$synthetic, 3.3 * si1$synthetic, tolerance = 1e-12)
  testthat::expect_equal(sik$manure, 3.3 * si1$manure, tolerance = 1e-12)

  si_p <- whep:::.calculate_n_soil_inputs(.gpi_shuffle(nb, 501L), cb)
  testthat::expect_equal(
    dplyr::arrange(si_p, .data$Year, .data$Province_name, .data$Item),
    dplyr::arrange(si1, .data$Year, .data$Province_name, .data$Item),
    tolerance = 1e-12
  )

  # Missing-column aborts on every required column of both inputs.
  for (col in c("Year", "Province_name", "Synthetic", "Excreta", "Urban")) {
    testthat::expect_error(
      whep:::.calculate_n_soil_inputs(
        dplyr::select(nb, -dplyr::all_of(col)),
        cb
      ),
      class = "whep_missing_columns"
    )
  }
  testthat::expect_error(
    whep:::.calculate_n_soil_inputs(nb, dplyr::select(cb, -"Item")),
    class = "whep_missing_columns"
  )
  # Duplicate Name_biomass -> Item mapping aborts loudly.
  bad_cb <- dplyr::bind_rows(
    cb,
    tibble::tibble(Name_biomass = "Wheat", Item = "Duplicate Wheat")
  )
  testthat::expect_error(
    whep:::.calculate_n_soil_inputs(nb, bad_cb),
    class = "whep_n_soil_inputs_duplicate_map"
  )

  # Livestock NUE & mass-balance conservation, planted residual detection,
  # degree-0 scaling invariance, and zero-feed NA closure.
  in_lv <- tibble::tribble(
      ~year, ~province_name, ~livestock_cat, ~feed_n,
      2000L, "Huesca",       "Cattle_milk",  100,
      2000L, "Teruel",       "Pigs",         0
    )
  pr_lv <- tibble::tribble(
      ~year, ~province_name, ~livestock_cat, ~item,                     ~prod_n,
      2000L, "Huesca",       "Cattle_milk",  "Milk - Excluding Butter", 22,
      2000L, "Huesca",       "Cattle_milk",  "Bovine Meat",             8,
      2000L, "Teruel",       "Pigs",         "Pigmeat",                 0
    )
  ex_bal <- tibble::tribble(
      ~year, ~province_name, ~livestock_cat, ~excretion_n,
      2000L, "Huesca",       "Cattle_milk",  70,
      2000L, "Teruel",       "Pigs",         0
    )
  ex_short <- dplyr::mutate(ex_bal, excretion_n = c(55, 0))

  res_bal <- whep:::.combine_nue_livestock(in_lv, pr_lv, ex_bal)
  res_sht <- whep:::.combine_nue_livestock(in_lv, pr_lv, ex_short)
  h_bal <- dplyr::filter(res_bal, .data$province_name == "Huesca")
  h_sht <- dplyr::filter(res_sht, .data$province_name == "Huesca")
  t_zero <- dplyr::filter(res_bal, .data$province_name == "Teruel")

  testthat::expect_equal(h_bal$mass_balance, c(1, 1), tolerance = 1e-12)
  testthat::expect_equal(sum(h_bal$nue), 30, tolerance = 1e-12)
  # Planted 15 MgN excretion deficit drops mass_balance by exact 0.15.
  testthat::expect_equal(h_sht$mass_balance, c(0.85, 0.85), tolerance = 1e-12)
  # Zero feed closes to NA_real_, never Inf or NaN.
  testthat::expect_true(is.na(t_zero$nue) && !is.nan(t_zero$nue))
  testthat::expect_true(
    is.na(t_zero$mass_balance) && !is.nan(t_zero$mass_balance)
  )

  # Degree-0 scaling invariance of NUE and mass_balance.
  res_k <- whep:::.combine_nue_livestock(
    dplyr::mutate(in_lv, feed_n = 4.5 * .data$feed_n),
    dplyr::mutate(pr_lv, prod_n = 4.5 * .data$prod_n),
    dplyr::mutate(ex_bal, excretion_n = 4.5 * .data$excretion_n)
  )
  testthat::expect_equal(res_k$nue, res_bal$nue, tolerance = 1e-12)
  testthat::expect_equal(
    res_k$mass_balance,
    res_bal$mass_balance,
    tolerance = 1e-12
  )
})

# ---- C. N Balance & Spain GRAFS Diagnostic Invariants ----------------------

testthat::test_that("Spain pin parity passes balanced and flags deltas", {
  fx <- .gpi_spain_diag_fix(scale = 1)
  fx_k <- .gpi_spain_diag_fix(scale = 3.2)

  # Exact pass on balanced synthetic inputs (Residue row ignored cleanly).
  ok <- whep:::.spain_pin_family_parity(fx$crop_df, fx$npp_df, fx$nbal_df)
  testthat::expect_identical(nrow(ok), 8L)
  testthat::expect_true(all(!ok$flag_mismatch))
  testthat::expect_true(all(ok$diff_prod_t == 0))
  testthat::expect_true(all(ok$diff_prod_n == 0))
  testthat::expect_true(all(ok$diff_area_ha == 0))

  # Permutation invariance on balanced inputs.
  ok_p <- whep:::.spain_pin_family_parity(
    .gpi_shuffle(fx$crop_df, 601L),
    .gpi_shuffle(fx$npp_df, 602L),
    .gpi_shuffle(fx$nbal_df, 603L)
  )
  testthat::expect_equal(ok_p, ok, tolerance = 1e-12)

  # Exact residual detection on planted imbalances across all 3 pins.
  crop_bad <- fx$crop_df
  crop_bad$Prod_ygpit_Mg[1L] <- crop_bad$Prod_ygpit_Mg[1L] + 12.5
  nbal_bad <- fx$nbal_df
  nbal_bad$Prod_MgN[2L] <- nbal_bad$Prod_MgN[2L] - 0.35
  nbal_bad$Area_ygpit_ha[3L] <- nbal_bad$Area_ygpit_ha[3L] + 45

  det <- whep:::.spain_pin_family_parity(crop_bad, fx$npp_df, nbal_bad)
  flagged <- dplyr::filter(det, .data$flag_mismatch)
  testthat::expect_identical(nrow(flagged), 3L)

  r1 <- dplyr::filter(
    det,
    .data$year == 1990L,
    .data$Province_name == "Sevilla",
    .data$Name_biomass == "Cotton fiber"
  )
  r2 <- dplyr::filter(
    det,
    .data$year == 1990L,
    .data$Province_name == "Cordoba",
    .data$Name_biomass == "Cotton fiber"
  )
  r3 <- dplyr::filter(
    det,
    .data$year == 1990L,
    .data$Province_name == "Sevilla",
    .data$Name_biomass == "Cottonseed"
  )
  testthat::expect_equal(r1$diff_prod_t, 12.5, tolerance = 1e-12)
  testthat::expect_equal(r2$diff_prod_n, 0.35, tolerance = 1e-12)
  testthat::expect_equal(r3$diff_area_ha, 45, tolerance = 1e-12)

  # Tolerance threshold boundary: tol == delta passes, tol < delta flags.
  only_r2 <- whep:::.spain_pin_family_parity(
    fx$crop_df,
    fx$npp_df,
    dplyr::mutate(
      fx$nbal_df,
      Prod_MgN = ifelse(
        dplyr::row_number() == 2L,
        .data$Prod_MgN - 0.35,
        .data$Prod_MgN
      )
    ),
    tol = 0.35
  )
  testthat::expect_true(all(!only_r2$flag_mismatch))

  # Linear scaling equivariance of planted residuals.
  crop_bad_k <- fx_k$crop_df
  crop_bad_k$Prod_ygpit_Mg[1L] <- crop_bad_k$Prod_ygpit_Mg[1L] + 12.5 * 3.2
  det_k <- whep:::.spain_pin_family_parity(
    crop_bad_k,
    fx_k$npp_df,
    fx_k$nbal_df
  )
  testthat::expect_equal(max(det_k$diff_prod_t), 12.5 * 3.2, tolerance = 1e-11)

  # Empty input & schema/argument aborts.
  emp <- whep:::.spain_pin_family_parity(
    fx$crop_df[0L, ],
    fx$npp_df[0L, ],
    fx$nbal_df[0L, ]
  )
  testthat::expect_identical(nrow(emp), 0L)
  testthat::expect_error(
    whep:::.spain_pin_family_parity(
      dplyr::select(fx$crop_df, -"Prod_ygpit_Mg"),
      fx$npp_df,
      fx$nbal_df
    ),
    class = "whep_spain_diag_schema"
  )
  testthat::expect_error(
    whep:::.spain_pin_family_parity(
      fx$crop_df,
      fx$npp_df,
      fx$nbal_df,
      tol = -1e-6
    ),
    class = "whep_spain_diag_arg"
  )
})

testthat::test_that("Spain coherence, area, clone, flatline invariants", {
  fx <- .gpi_spain_diag_fix(scale = 1)

  # 1. Co-product coherence: exact pass, swap symmetry, scale invariance,
  # and exact TVD residual detection on geographic swap.
  coh <- whep:::.spain_coprod_coherence(fx$crop_df)
  testthat::expect_true(all(!coh$flag_incoherent))
  testthat::expect_equal(coh$tvd_prod, c(0, 0), tolerance = 1e-12)
  testthat::expect_equal(coh$tvd_area, c(0, 0), tolerance = 1e-12)
  testthat::expect_equal(coh$ratio_spread, c(1, 1), tolerance = 1e-12)

  coh_sw <- whep:::.spain_coprod_coherence(
    fx$crop_df,
    crop_a = "Cottonseed",
    crop_b = "Cotton fiber"
  )
  testthat::expect_equal(coh_sw$tvd_prod, coh$tvd_prod, tolerance = 1e-12)
  testthat::expect_equal(coh_sw$tvd_area, coh$tvd_area, tolerance = 1e-12)
  testthat::expect_equal(
    coh_sw$ratio_spread,
    coh$ratio_spread,
    tolerance = 1e-12
  )

  # Independent scaling of crop_b leaves shares, TVD, and ratio_spread exact.
  crop_sc <- fx$crop_df |>
    dplyr::mutate(
      Prod_ygpit_Mg = dplyr::if_else(
        .data$Name_biomass == "Cottonseed",
        4.7 * .data$Prod_ygpit_Mg,
        .data$Prod_ygpit_Mg
      )
    )
  coh_sc <- whep:::.spain_coprod_coherence(crop_sc)
  testthat::expect_equal(coh_sc$tvd_prod, coh$tvd_prod, tolerance = 1e-12)
  testthat::expect_equal(
    coh_sc$ratio_spread,
    coh$ratio_spread,
    tolerance = 1e-12
  )

  # Planted geographic swap of Cottonseed in 1990 (national total unchanged):
  # sa = (100/160, 60/160) = (0.625, 0.375), sb swapped -> (0.375, 0.625),
  # exact TVD = 0.5 * (|0.25| + |-0.25|) = 0.25.
  crop_geo <- fx$crop_df
  i_s <- which(
    crop_geo$Year == 1990L &
      crop_geo$Name_biomass == "Cottonseed" &
      crop_geo$Province_name == "Sevilla"
  )
  i_c <- which(
    crop_geo$Year == 1990L &
      crop_geo$Name_biomass == "Cottonseed" &
      crop_geo$Province_name == "Cordoba"
  )
  tmp_p <- crop_geo$Prod_ygpit_Mg[i_s]
  crop_geo$Prod_ygpit_Mg[i_s] <- crop_geo$Prod_ygpit_Mg[i_c]
  crop_geo$Prod_ygpit_Mg[i_c] <- tmp_p

  coh_geo <- whep:::.spain_coprod_coherence(crop_geo)
  testthat::expect_true(coh_geo$flag_incoherent[coh_geo$year == 1990L])
  testthat::expect_false(coh_geo$flag_incoherent[coh_geo$year == 1991L])
  testthat::expect_equal(
    coh_geo$tvd_prod[coh_geo$year == 1990L],
    0.25,
    tolerance = 1e-12
  )
  testthat::expect_true(all(coh_geo$tvd_prod >= 0 & coh_geo$tvd_prod <= 1))

  # 2. Area double-count: exact ratio = 1 passes; 2x double-count flags;
  # scale invariant in area; missing ref flags loudly.
  dc_ok <- whep:::.spain_area_double_count(fx$crop_df, fx$parent_df)
  testthat::expect_true(all(!dc_ok$flag_double_counted))
  testthat::expect_equal(dc_ok$area_ratio, c(1, 1), tolerance = 1e-12)

  dc_half <- whep:::.spain_area_double_count(
    fx$crop_df,
    dplyr::mutate(fx$parent_df, parent_area_ha = 0.5 * .data$parent_area_ha)
  )
  testthat::expect_true(all(dc_half$flag_double_counted))
  testthat::expect_equal(dc_half$area_ratio, c(2, 2), tolerance = 1e-12)

  dc_miss <- whep:::.spain_area_double_count(
    fx$crop_df,
    dplyr::filter(fx$parent_df, .data$year == 1990L)
  )
  testthat::expect_true(dc_miss$missing_ref[dc_miss$year == 1991L])
  testthat::expect_true(dc_miss$flag_double_counted[dc_miss$year == 1991L])

  # 3. Clone fallback scan: 0 hits for distinct crops; exact TVD=0, cor=1
  # for a scaled spatial clone, invariant to row shuffling.
  dist_df <- tibble::tribble(
      ~Year, ~Province_name, ~Name_biomass, ~Area_ygpit_ha,
      2000L, "Sevilla",      "CropA",       700,
      2000L, "Cordoba",      "CropA",       300,
      2000L, "Sevilla",      "CropB",       200,
      2000L, "Cordoba",      "CropB",       800
    )
  testthat::expect_identical(
    nrow(whep:::.spain_clone_fallback_scan(dist_df, 2000L)),
    0L
  )
  clone_df <- dplyr::bind_rows(
    dist_df,
    tibble::tribble(
        ~Year, ~Province_name, ~Name_biomass, ~Area_ygpit_ha,
        2000L, "Sevilla",      "CloneA",      1400,
        2000L, "Cordoba",      "CloneA",      600
      )
  )
  cl <- whep:::.spain_clone_fallback_scan(clone_df, 2000L)
  cl_p <- whep:::.spain_clone_fallback_scan(
    .gpi_shuffle(clone_df, 610L),
    2000L
  )
  testthat::expect_identical(nrow(cl), 1L)
  testthat::expect_equal(cl$tvd_area, 0, tolerance = 1e-12)
  testthat::expect_equal(cl$cor_area, 1, tolerance = 1e-12)
  testthat::expect_equal(cl_p, cl, tolerance = 1e-12)

  # 4. Carryover flatlines: varying series passes; planted 5-year plateau
  # detected with exact bounds; year gap breaks run; scale invariant.
  ts_df <- tibble::tribble(
      ~Year, ~Province_name, ~Name_biomass, ~Prod_ygpit_Mg,
      2000L, "Huesca",       "Varying",     100,
      2001L, "Huesca",       "Varying",     130,
      2002L, "Huesca",       "Varying",     90,
      2003L, "Huesca",       "Varying",     150,
      2004L, "Huesca",       "Varying",     110,
      2000L, "Huesca",       "Plateau",     500,
      2001L, "Huesca",       "Plateau",     500,
      2002L, "Huesca",       "Plateau",     500,
      2003L, "Huesca",       "Plateau",     500,
      2004L, "Huesca",       "Plateau",     500,
      # Missing year 2002 breaks a 5-obs constant series into 2 + 2 < 5
      2000L, "Huesca",       "Gapped",      400,
      2001L, "Huesca",       "Gapped",      400,
      2003L, "Huesca",       "Gapped",      400,
      2004L, "Huesca",       "Gapped",      400
    )
  fl <- whep:::.spain_carryover_flatlines(ts_df, min_run = 5L)
  fl_k <- whep:::.spain_carryover_flatlines(
    dplyr::mutate(ts_df, Prod_ygpit_Mg = 2.5 * .data$Prod_ygpit_Mg),
    min_run = 5L
  )
  testthat::expect_identical(fl$Name_biomass, "Plateau")
  testthat::expect_identical(fl$max_flat_run, 5L)
  testthat::expect_identical(fl$run_start_year, 2000L)
  testthat::expect_identical(fl$run_end_year, 2004L)
  testthat::expect_equal(fl$plateau_prod_t, 500)
  testthat::expect_identical(fl_k$max_flat_run, fl$max_flat_run)
  testthat::expect_equal(fl_k$plateau_prod_t, 2.5 * fl$plateau_prod_t)
})

testthat::test_that("Regime ratio divergence enforces balance and edges", {
  base_c <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio,
    0.25, 40.25, "ESP-1800-2025", 15L,             2000L, 1.75,
    0.75, 40.25, "ESP-1800-2025", 15L,             2000L, 1.50,
    0.25, 40.75, "ESP-1800-2025", 44L,             2000L, 2.00,
    0.75, 40.75, "ESP-1800-2025", 44L,             2000L, 1.25
  )

  # 1. Exact pass on identical balanced grids.
  ok <- whep::diagnose_regime_ratio_divergence(base_c, base_c)
  testthat::expect_identical(ok$summary$n_union, 4L)
  testthat::expect_identical(ok$summary$n_shared, 4L)
  testthat::expect_identical(ok$summary$n_divergent, 0L)
  testthat::expect_identical(ok$summary$n_na_mismatch, 0L)
  testthat::expect_equal(ok$summary$share_shared, 1)
  testthat::expect_equal(ok$summary$share_divergent, 0)
  testthat::expect_equal(ok$summary$max_abs_diff, 0)
  testthat::expect_equal(ok$summary$max_rel_diff, 0)

  # 2. Exact residual detection on planted imbalances + asymmetric coverage.
  mod_n <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio,
    0.25, 40.25, "ESP-1800-2025", 15L,             2000L, 1.50,
    0.75, 40.25, "ESP-1800-2025", 15L,             2000L, 1.50,
    0.25, 40.75, "ESP-1800-2025", 44L,             2000L, 2.50,
    1.25, 40.75, "ESP-1800-2025", 44L,             2000L, 1.80
  )
  d1 <- whep::diagnose_regime_ratio_divergence(base_c, mod_n, tol = 1e-12)

  # Partition conservation across summary, by_group, and cells.
  s1 <- d1$summary
  testthat::expect_identical(
    s1$n_union,
    s1$n_shared + s1$n_carbon_only + s1$n_nitrogen_only
  )
  testthat::expect_identical(s1$n_shared, 3L)
  testthat::expect_identical(s1$n_carbon_only, 1L)
  testthat::expect_identical(s1$n_nitrogen_only, 1L)
  testthat::expect_identical(s1$n_divergent, 2L)
  testthat::expect_identical(sum(d1$by_group$n_shared), s1$n_shared)
  testthat::expect_identical(sum(d1$by_group$n_divergent), s1$n_divergent)
  testthat::expect_identical(nrow(d1$cells), s1$n_union)

  # Exact planted signed/abs/rel residuals (dyadic rationals for exact tol).
  c1 <- dplyr::filter(
    d1$cells,
    .data$item_prod_code == 15L,
    .data$lon == 0.25
  )
  c3 <- dplyr::filter(
    d1$cells,
    .data$item_prod_code == 44L,
    .data$lon == 0.25
  )
  testthat::expect_equal(c1$signed_diff, 0.25, tolerance = 1e-12)
  testthat::expect_equal(c1$abs_diff, 0.25, tolerance = 1e-12)
  testthat::expect_equal(c1$rel_diff, 0.25 / 1.75, tolerance = 1e-12)
  testthat::expect_equal(c3$signed_diff, -0.50, tolerance = 1e-12)
  testthat::expect_equal(c3$abs_diff, 0.50, tolerance = 1e-12)
  testthat::expect_equal(s1$max_abs_diff, 0.50, tolerance = 1e-12)

  # Tolerance threshold boundary: tol = 0.25 flags only c3 (0.50 > 0.25),
  # while tol = 0.24 flags both c1 and c3.
  d_tol <- whep::diagnose_regime_ratio_divergence(base_c, mod_n, tol = 0.25)
  testthat::expect_identical(d_tol$summary$n_divergent, 1L)
  d_tol2 <- whep::diagnose_regime_ratio_divergence(base_c, mod_n, tol = 0.24)
  testthat::expect_identical(d_tol2$summary$n_divergent, 2L)

  # 3. Antisymmetry under swapping carbon_ratio <-> nitrogen_ratio.
  d_sw <- whep::diagnose_regime_ratio_divergence(mod_n, base_c, tol = 1e-12)
  testthat::expect_identical(d_sw$summary$n_shared, s1$n_shared)
  testthat::expect_identical(d_sw$summary$n_divergent, s1$n_divergent)
  testthat::expect_identical(d_sw$summary$n_carbon_only, s1$n_nitrogen_only)
  testthat::expect_identical(d_sw$summary$n_nitrogen_only, s1$n_carbon_only)
  testthat::expect_equal(
    d_sw$cells$signed_diff,
    -d1$cells$signed_diff,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_sw$cells$abs_diff,
    d1$cells$abs_diff,
    tolerance = 1e-12
  )

  # 4. Scaling equivariance of abs_diff & degree-0 invariance of rel_diff.
  d_k <- whep::diagnose_regime_ratio_divergence(
    dplyr::mutate(base_c, ratio = 3.5 * .data$ratio),
    dplyr::mutate(mod_n, ratio = 3.5 * .data$ratio),
    tol = 1e-12
  )
  testthat::expect_equal(
    d_k$cells$abs_diff,
    3.5 * d1$cells$abs_diff,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_k$cells$rel_diff,
    d1$cells$rel_diff,
    tolerance = 1e-12
  )

  # 5. Permutation invariance.
  d_pm <- whep::diagnose_regime_ratio_divergence(
    .gpi_shuffle(base_c, 701L),
    .gpi_shuffle(mod_n, 702L),
    tol = 1e-12
  )
  testthat::expect_equal(d_pm$cells, d1$cells, tolerance = 1e-12)
  testthat::expect_equal(d_pm$summary, d1$summary, tolerance = 1e-12)

  # 6. Empty input, NA/Inf mismatch edge handling, and error guards.
  d_emp <- whep::diagnose_regime_ratio_divergence(base_c[0L, ], mod_n[0L, ])
  testthat::expect_identical(d_emp$summary$n_union, 0L)
  testthat::expect_identical(nrow(d_emp$cells), 0L)
  testthat::expect_identical(nrow(d_emp$by_group), 0L)

  na_c <- tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio,
      0.25, 40.25, "ESP-1800-2025", 15L,             2000L, NA_real_,
      0.75, 40.25, "ESP-1800-2025", 15L,             2000L, NA_real_,
      0.25, 40.75, "ESP-1800-2025", 15L,             2000L, Inf
    )
  na_n <- tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio,
      0.25, 40.25, "ESP-1800-2025", 15L,             2000L, 1.5,
      0.75, 40.25, "ESP-1800-2025", 15L,             2000L, NA_real_,
      0.25, 40.75, "ESP-1800-2025", 15L,             2000L, -Inf
    )
  d_na <- whep::diagnose_regime_ratio_divergence(na_c, na_n)
  testthat::expect_identical(d_na$summary$n_na_mismatch, 1L)
  testthat::expect_identical(d_na$summary$n_divergent, 2L)

  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      dplyr::select(base_c, -"lon"),
      mod_n
    ),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(base_c, mod_n, tol = -0.1),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      dplyr::bind_rows(base_c, base_c[1L, ]),
      mod_n
    ),
    class = "whep_regime_ratio_divergence_input"
  )
})
