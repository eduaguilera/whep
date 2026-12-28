.test_trade_items <- function() {
  tibble::tribble(
    ~item, ~Name_biomass, ~group,
    "Wheat and products", "Wheat", "Primary crops",
    "Beef and Buffalo Meat", "Cattle_meat", "Livestock products",
    "Straw", "Straw", "Crop residues",
    "Grassland", "Grass", "Grass",
    "Freshwater Fish", "Fish", "Fish",
    "Alcohol, Non-Food", "Alcohol", "Additives"
  )
}

.test_trade_biomass <- function() {
  tibble::tribble(
    ~Name_biomass,
    ~Product_kgDM_kgFM,
    ~Product_kgN_kgDM,
    ~Residue_kgDM_kgFM,
    ~Residue_kgN_kgDM,
    "Wheat", 0.87, 0.02, 0.9, 0.005,
    "Cattle_meat", 0.3, 0.04, NA, NA,
    "Straw", 0.9, 0.005, 0.9, 0.005,
    "Grass", 0.25, 0.02, 0.3, 0.015,
    "Fish", 0.25, 0.03, NA, NA,
    "Alcohol", 1.0, 0.0, NA, NA
  )
}


# .sum_provincial_net ---------------------------------------------------------

test_that(".sum_provincial_net nets exports against imported origin", {
  npd <- tibble::tribble(
    ~year, ~item, ~box, ~origin, ~destiny, ~mg_n,
    2000, "Wheat and products", "Cropland", "Cropland", "export", 100,
    2000, "Wheat and products", "Cropland", "Outside", "population_food", 30,
    2000, "Wheat and products", "Cropland", "Cropland", "population_food", 500
  )

  out <- .sum_provincial_net(npd, character(0), character(0))

  # Domestic-to-domestic flows are neither exports nor imports.
  expect_equal(out$net_prov, 70)
})

test_that(".sum_provincial_net drops excluded boxes and items", {
  npd <- tibble::tribble(
    ~year, ~item, ~box, ~origin, ~destiny, ~mg_n,
    2000, "Wheat and products", "Cropland", "Cropland", "export", 100,
    2000, "Freshwater Fish", "Fish", "Cropland", "export", 999,
    2000, "Straw", "Cropland", "Cropland", "export", 555
  )

  out <- .sum_provincial_net(npd, "Fish", "Straw")

  expect_equal(nrow(out), 1)
  expect_equal(out$item, "Wheat and products")
  expect_equal(out$net_prov, 100)
})

test_that(".sum_provincial_net sums provinces so internal flows cancel", {
  # A exports 100 to B, which imports it: the national net must be zero.
  npd <- tibble::tribble(
    ~year, ~item, ~box, ~origin, ~destiny, ~mg_n,
    2000, "Wheat and products", "Cropland", "Cropland", "export", 100,
    2000, "Wheat and products", "Cropland", "Outside", "population_food", 100
  )

  out <- .sum_provincial_net(npd, character(0), character(0))

  expect_equal(out$net_prov, 0)
})

test_that(".sum_provincial_net assumes exports never carry imported origin", {
  # The case_when tests destiny == "export" first, so a re-export row would be
  # counted as an export and never as an import. No such row exists in the
  # model today; pin the assumption so it fails loudly if that changes.
  npd <- tibble::tribble(
    ~year, ~item, ~box, ~origin, ~destiny, ~mg_n,
    2000, "Wheat and products", "Cropland", "Outside", "export", 100
  )

  out <- .sum_provincial_net(npd, character(0), character(0))

  # Documents the current behaviour: counted once, as an export.
  expect_equal(out$net_prov, 100)
})


# .convert_trade_fm_to_n -------------------------------------------------------

test_that(".convert_trade_fm_to_n applies product coefficients", {
  trade <- tibble::tribble(
    ~Year, ~Item, ~Element, ~value_fm,
    2000, "Wheat and products", "Export", 1000
  )

  out <- .convert_trade_fm_to_n(
    trade,
    .test_trade_items(),
    .test_trade_biomass()
  )

  expect_equal(out$value_n, 1000 * 0.87 * 0.02)
  expect_named(out, c("Year", "Item", "Element", "value_n"))
})

test_that(".convert_trade_fm_to_n uses residue coefficients for grass and wood", {
  trade <- tibble::tribble(
    ~Year, ~Item, ~Element, ~value_fm,
    2000, "Grassland", "Export", 1000
  )

  out <- .convert_trade_fm_to_n(
    trade,
    .test_trade_items(),
    .test_trade_biomass()
  )

  expect_equal(out$value_n, 1000 * 0.3 * 0.015)
})

test_that(".convert_trade_fm_to_n falls back to product coefficients when residue coefs are missing", {
  items <- tibble::tribble(
    ~item, ~Name_biomass, ~group,
    "Firewood", "Average wood", "Primary crops"
  )
  biomass <- tibble::tribble(
    ~Name_biomass,
    ~Product_kgDM_kgFM,
    ~Product_kgN_kgDM,
    ~Residue_kgDM_kgFM,
    ~Residue_kgN_kgDM,
    "Average wood", 0.5, 0.004, NA, NA
  )
  trade <- tibble::tribble(
    ~Year, ~Item, ~Element, ~value_fm,
    2000, "Firewood", "Export", 1000
  )

  # The fallback is a property of the single shared cell; the tissue split
  # replaces that cell for wood, so it is exercised under "single".
  out <- .convert_trade_fm_to_n(
    trade,
    items,
    biomass,
    wood_n_method = "single"
  )

  expect_equal(out$value_n, 1000 * 0.5 * 0.004)
})

test_that(".convert_trade_fm_to_n prices traded Wood at the stem value", {
  items <- tibble::tribble(
    ~item, ~Name_biomass, ~group,
    "Wood", "Average wood", "Forestry",
    "Firewood", "Average wood", "Crop residues"
  )
  biomass <- tibble::tribble(
    ~Name_biomass,
    ~Product_kgDM_kgFM,
    ~Product_kgN_kgDM,
    ~Residue_kgDM_kgFM,
    ~Residue_kgN_kgDM,
    "Average wood", 0.75, 0.01, 0.75, 0.0030
  )
  trade <- tibble::tribble(
    ~Year, ~Item, ~Element, ~value_fm,
    2000, "Wood", "Export", 1000,
    2000, "Firewood", "Export", 1000
  )

  tissue <- .convert_trade_fm_to_n(trade, items, biomass)
  single <- .convert_trade_fm_to_n(
    trade,
    items,
    biomass,
    wood_n_method = "single"
  )

  # Same split as create_n_prov_destiny(), so the raw FAO side of the
  # comparison is priced like the model side.
  expect_equal(tissue$value_n, 1000 * 0.75 * c(0.0010, 0.0035))
  expect_equal(single$value_n, rep(1000 * 0.75 * 0.0030, 2))
})


# .default_excluded_trade_items ------------------------------------------------

test_that(".default_excluded_trade_items excludes grass, residues and internal feed", {
  out <- .default_excluded_trade_items(.test_trade_items())

  expect_true(all(c("Straw", "Grassland") %in% out))
  expect_true(all(c("Acorns", "Fodder mix", "Fodder legumes") %in% out))
  expect_false("Wheat and products" %in% out)
})


# .classify_item_category -----------------------------------------------------

test_that(".classify_item_category splits livestock from crop", {
  out <- .classify_item_category(
    c("Wheat and products", "Beef and Buffalo Meat"),
    .test_trade_items()
  )

  cats <- stats::setNames(out$category, out$item)
  expect_equal(cats[["Wheat and products"]], "Crop")
  expect_equal(cats[["Beef and Buffalo Meat"]], "Livestock")
  expect_named(out, c("item", "category"))
})


# .sum_national_flows ---------------------------------------------------------

test_that(".sum_national_flows reports gross exports and imports separately", {
  nnd <- tibble::tribble(
    ~year, ~item, ~box, ~origin, ~destiny, ~mg_n,
    2000, "Wheat and products", "Cropland", "Cropland", "export", 100,
    2000, "Wheat and products", "Cropland", "Outside", "population_food", 40,
    2000, "Wheat and products", "Cropland", "Cropland", "population_food", 10
  )

  out <- .sum_national_flows(nnd, character(0), character(0))

  expect_equal(out$export, 100)
  expect_equal(out$import, 40)
})


# .combine_trade_flow_sources -------------------------------------------------

test_that(".combine_trade_flow_sources restricts the model to raw item-years", {
  national <- tibble::tribble(
    ~year, ~item, ~export, ~import,
    1900, "Wheat and products", 10, 5,
    1901, "Wheat and products", 11, 6
  )
  raw <- tibble::tribble(
    ~year, ~item, ~export, ~import,
    1900, "Wheat and products", 12, 4
  )

  out <- .combine_trade_flow_sources(national, raw, .test_trade_items())

  # Only 1900 is reported, for both sources, split into Export and Import.
  expect_setequal(out$year, 1900)
  expect_setequal(out$source, c("FAO (raw)", "WHEP model"))
  expect_setequal(out$flow, c("Export", "Import"))
  expect_equal(nrow(out), 4)
  expect_setequal(out$category, "Crop")
})


# .read_raw_trade_data --------------------------------------------------------

test_that(".read_raw_trade_data returns the packaged Spain trade extract", {
  out <- .read_raw_trade_data()

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("Element", "Item", "Year", "value_fm"))
  expect_setequal(unique(out$Element), c("Export", "Import"))
  expect_type(out$Year, "integer")
  expect_false(anyNA(out$value_fm))
  expect_gt(nrow(out), 0)
  # The extract is the historical pre-FAOSTAT window.
  expect_lte(max(out$Year), 1960)
})

test_that(".read_raw_trade_data reads package data, not inst/extdata", {
  # whep#64: the extract ships as the dataset `europe_fao_spain_trade`; its
  # CSV source of record lives in data-raw/, outside the installed package.
  expect_identical(.read_raw_trade_data(), whep::europe_fao_spain_trade)
  expect_identical(
    system.file("extdata", "europe_fao_spain_trade.csv", package = "whep"),
    ""
  )
})


# plotting Suggests guards ----------------------------------------------------

test_that("national trade plots check ggplot2 up front", {
  record <- new.env(parent = emptyenv())
  local_mocked_bindings(
    check_installed = function(pkg, ...) {
      record$pkg <- pkg
      cli::cli_abort("Stub guard.", class = "whep_test_stub_guard")
    },
    .package = "rlang"
  )

  expect_error(
    whep::plot_national_trade_validation(),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, "ggplot2")

  record$pkg <- NULL
  expect_error(
    whep::plot_national_trade_flows_raw(),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, "ggplot2")
})


# restricted provenance, empty inputs, and NA parity --------------------------

test_that("national trade helpers preserve restricted provenance, domestic zeros, and no selfref", {
  npd <- tibble::tribble(
    ~year, ~item,                ~box,       ~origin,    ~destiny,          ~mg_n,
    2000L, "Wheat and products", "Cropland", "Cropland", "export",          100,
    2000L, "Wheat and products", "Cropland", "Outside",  "population_food", 30,
    2000L, "Wheat and products", "Cropland", "Cropland", "export",          NA_real_,
    2001L, "Wheat and products", "Cropland", "Cropland", "population_food", 200
  )
  r_npd <- whep::whep_carry_access(
    npd,
    tibble::tibble(data_access = "restricted")
  )

  prov <- whep:::.sum_provincial_net(r_npd, "Fish", character())
  expect_identical(whep::whep_data_access(prov), "restricted")
  expect_null(attr(prov, ".internal.selfref"))
  expect_equal(prov$year, c(2000L, 2001L))
  expect_equal(prov$net_prov, c(70, 0))

  nat <- whep:::.sum_national_flows(r_npd, "Fish", character())
  expect_identical(whep::whep_data_access(nat), "restricted")
  expect_null(attr(nat, ".internal.selfref"))
  expect_equal(nat$export, c(100, 0))
  expect_equal(nat$import, c(30, 0))

  pie_fm <- tibble::tribble(
    ~Year, ~Item,                ~Element, ~Value_destiny,
    2000L, "Wheat and products", "Export", 1000,
    2000L, "Wheat and products", "Import", 400,
    2000L, "Freshwater Fish",    "Export", 999
  )
  r_pie <- whep::whep_carry_access(
    pie_fm,
    tibble::tibble(data_access = "restricted")
  )
  fao <- whep:::.compute_fao_net_n(
    r_pie,
    .test_trade_items(),
    .test_trade_biomass(),
    character()
  )
  expect_identical(whep::whep_data_access(fao), "restricted")
  expect_null(attr(fao, ".internal.selfref"))
  expect_equal(fao$net_fao, 600 * 0.87 * 0.02)

  # Empty / fully-excluded inputs return 0-row typed tibbles without error.
  empty_prov <- whep:::.sum_provincial_net(r_npd, "Cropland", character())
  expect_equal(nrow(empty_prov), 0L)
  expect_identical(whep::whep_data_access(empty_prov), "restricted")
  expect_null(attr(empty_prov, ".internal.selfref"))

  empty_nat <- whep:::.sum_national_flows(r_npd, "Cropland", character())
  expect_equal(nrow(empty_nat), 0L)
  expect_identical(whep::whep_data_access(empty_nat), "restricted")

  empty_fao <- whep:::.compute_fao_net_n(
    r_pie,
    .test_trade_items(),
    .test_trade_biomass(),
    "Wheat and products"
  )
  expect_equal(nrow(empty_fao), 0L)
  expect_identical(whep::whep_data_access(empty_fao), "restricted")
})


# example = TRUE fixtures for exported builders -------------------------------

test_that("exported trade validation builders support example = TRUE offline", {
  v_nat <- whep::validate_national_trade(example = TRUE)
  expect_s3_class(v_nat, "tbl_df")
  expect_named(v_nat, c("year", "item", "net_prov", "net_fao", "diff_net"))
  expect_gt(nrow(v_nat), 0L)
  expect_equal(v_nat$diff_net, v_nat$net_prov - v_nat$net_fao, tolerance = 1e-6)

  v_raw <- whep::validate_national_trade_raw(example = TRUE)
  expect_s3_class(v_raw, "tbl_df")
  expect_named(v_raw, c("year", "item", "net_fao", "net_prov", "diff_net"))
  expect_gt(nrow(v_raw), 0L)
  expect_equal(v_raw$diff_net, v_raw$net_prov - v_raw$net_fao, tolerance = 0.1)

  flows <- whep::compute_trade_flows_raw(example = TRUE)
  expect_s3_class(flows, "tbl_df")
  expect_named(
    flows,
    c("year", "item", "source", "category", "flow", "value_n")
  )
  expect_gt(nrow(flows), 0L)
  expect_true(all(flows$category %in% c("Crop", "Livestock")))
  expect_true(all(flows$source %in% c("WHEP model", "FAO (raw)")))
  expect_true(all(flows$flow %in% c("Export", "Import")))
  expect_true(all(flows$value_n >= 0))

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_vals_not_null(v_nat, "diff_net")
  pointblank::expect_col_vals_not_null(v_raw, "diff_net")
  pointblank::expect_col_vals_in_set(flows, "flow", c("Export", "Import"))
})


# validate_national_trade() end-to-end mocked ---------------------------------

test_that("validate_national_trade reconciles provincial vs FAO net N and carries access", {
  items_tbl <- tibble::tribble(
    ~item,                ~Name_biomass, ~group,
    "Wheat and products", "Wheat",       "Primary crops",
    "Bovine Meat",        "Beef meat",   "Livestock products",
    "Straw",              "Straw",       "Crop residues",
    "Grassland",          "Grass",       "Grass",
    "Acorns",             "Wheat",       "Primary crops",
    "Fodder mix",         "Wheat",       "Primary crops",
    "Fodder legumes",     "Wheat",       "Primary crops",
    "Freshwater Fish",    "Fish",        "Fish",
    "Alcohol, Non-Food",  "Alcohol",     "Additives",
    "Molasses",           "Wheat",       "Agro-industry"
  )
  pie_tbl <- tibble::tribble(
    ~Year, ~Item,                ~Element,     ~Value_destiny,
    2000L, "Wheat and products", "Export",     1000,
    2000L, "Wheat and products", "Import",      400,
    2000L, "Wheat and products", "Production", 9999,
    2000L, "Bovine Meat",        "Import",      200,
    2000L, "Freshwater Fish",    "Export",      500,
    2000L, "Alcohol, Non-Food",  "Export",      500,
    2000L, "Molasses",           "Export",      500,
    2000L, "Acorns",             "Export",      500,
    2000L, "Straw",              "Export",      500
  )
  npd_tbl <- tibble::tribble(
    ~year, ~item,                 ~box,            ~origin,    ~destiny,          ~mg_n,
    2000L, "Wheat and products",  "Cropland",      "Cropland", "export",          15,
    2000L, "Wheat and products",  "Cropland",      "Outside",  "population_food",  5,
    2000L, "Wheat and products",  "Cropland",      "Cropland", "population_food", 99,
    2000L, "Barley and products", "Cropland",      "Cropland", "export",           8,
    2000L, "Freshwater Fish",     "Fish",          "Cropland", "export",          90,
    2000L, "Molasses",            "Agro-industry", "Cropland", "export",          90,
    2000L, "Fodder mix",          "Cropland",      "Cropland", "export",          90,
    2000L, "Fodder legumes",      "Cropland",      "Cropland", "export",          90,
    2000L, "Grassland",           "Cropland",      "Cropland", "export",          90
  )

  wheat_row <- whep::biomass_coefs[
    whep::biomass_coefs$Name_biomass == "Wheat",
  ]
  beef_row <- whep::biomass_coefs[
    whep::biomass_coefs$Name_biomass == "Beef meat",
  ]
  exp_wheat_fao <- 600 *
    wheat_row$Product_kgDM_kgFM *
    wheat_row$Product_kgN_kgDM
  exp_beef_fao <- -200 * beef_row$Product_kgDM_kgFM * beef_row$Product_kgN_kgDM

  local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "codes_coefs_items_full")) {
        return(items_tbl)
      }
      if (identical(alias, "pie_full_destinies_fm")) {
        return(pie_tbl)
      }
      cli::cli_abort("Unexpected alias: {.val {alias}}")
    },
    create_n_prov_destiny = function(...) npd_tbl
  )

  out <- whep::validate_national_trade(n_prov_destiny = npd_tbl)
  expect_named(out, c("year", "item", "net_prov", "net_fao", "diff_net"))
  expect_setequal(
    out$item,
    c("Wheat and products", "Bovine Meat", "Barley and products")
  )
  expect_equal(out$diff_net, out$net_prov - out$net_fao, tolerance = 1e-12)

  w_row <- out[out$item == "Wheat and products", ]
  b_row <- out[out$item == "Bovine Meat", ]
  ba_row <- out[out$item == "Barley and products", ]
  expect_equal(w_row$net_prov, 10)
  expect_equal(w_row$net_fao, exp_wheat_fao, tolerance = 1e-12)
  # Full join coalesces missing provincial item to 0 and missing FAO item to 0.
  expect_equal(b_row$net_prov, 0)
  expect_equal(b_row$net_fao, exp_beef_fao, tolerance = 1e-12)
  expect_equal(ba_row$net_prov, 8)
  expect_equal(ba_row$net_fao, 0)
  expect_identical(whep::whep_data_access(out), "unknown")
  expect_false(inherits(out, "whep_restricted_tbl"))

  # n_prov_destiny = NULL delegates to create_n_prov_destiny().
  out_null <- whep::validate_national_trade(n_prov_destiny = NULL)
  expect_identical(out_null, out)

  # Restricted provenance propagates from n_prov_destiny, pie, or items.
  tag <- tibble::tibble(data_access = "restricted")
  out_r_npd <- whep::validate_national_trade(
    n_prov_destiny = whep::whep_carry_access(npd_tbl, tag)
  )
  expect_identical(whep::whep_data_access(out_r_npd), "restricted")

  local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "codes_coefs_items_full")) {
        return(items_tbl)
      }
      whep::whep_carry_access(pie_tbl, tag)
    }
  )
  out_r_pie <- whep::validate_national_trade(n_prov_destiny = npd_tbl)
  expect_identical(whep::whep_data_access(out_r_pie), "restricted")

  # Empty inputs return typed 0-row validation tibble.
  local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "codes_coefs_items_full")) {
        return(items_tbl)
      }
      pie_tbl[0L, ]
    }
  )
  out_empty <- whep::validate_national_trade(n_prov_destiny = npd_tbl[0L, ])
  expect_equal(nrow(out_empty), 0L)
  expect_named(out_empty, c("year", "item", "net_prov", "net_fao", "diff_net"))
})


# validate_national_trade_raw() & compute_trade_flows_raw() mocked ------------

test_that("validate_national_trade_raw and compute_trade_flows_raw match raw series and conserve net N", {
  items_tbl <- tibble::tribble(
    ~item,                ~Name_biomass, ~group,
    "Wheat and products", "Wheat",       "Primary crops",
    "Bovine Meat",        "Beef meat",   "Livestock",
    "Alcohol, Non-Food",  "Alcohol",     "Additives",
    "Freshwater Fish",    "Fish",        "Fish",
    "Straw",              "Straw",       "Crop residues"
  )
  raw_excel <- tibble::tribble(
    ~Element, ~Item,              ~Year, ~value_fm,
    "Export", "Wheat",            1900L, 100,
    "Export", "Flour, wheat",     1900L,  50,
    "Import", "Wheat",            1900L,  30,
    "Export", "Meat, cattle",     1900L,  20,
    "Import", "Meat, cattle",     1900L,  80,
    "Export", "Alcohol non food", 1900L, 999,
    "Export", "Wheat",            1905L,  40
  )
  npd_tbl <- tibble::tribble(
    ~year, ~item,                ~box,       ~origin,    ~destiny,          ~mg_n,
    1900L, "Wheat and products", "Cropland", "Cropland", "export",          12,
    1900L, "Wheat and products", "Cropland", "Outside",  "population_food",  4,
    1900L, "Bovine Meat",        "Livestock", "Outside", "population_food",  3,
    1910L, "Wheat and products", "Cropland", "Cropland", "export",          50
  )

  local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      expect_identical(alias, "codes_coefs_items_full")
      items_tbl
    },
    .read_raw_trade_data = function() raw_excel,
    create_n_prov_destiny = function(...) npd_tbl,
    create_n_nat_destiny = function(...) npd_tbl
  )

  raw_val <- whep::validate_national_trade_raw(n_prov_destiny = npd_tbl)
  expect_named(raw_val, c("year", "item", "net_fao", "net_prov", "diff_net"))
  # Restricted to raw item-years: 1910 dropped, Alcohol (Additives) excluded.
  expect_false(1910L %in% raw_val$year)
  expect_false("Alcohol, Non-Food" %in% raw_val$item)
  expect_equal(nrow(raw_val), 3L)
  expect_equal(
    raw_val$diff_net,
    raw_val$net_prov - raw_val$net_fao,
    tolerance = 1e-12
  )

  # 1905 has no provincial row -> net_prov coalesced to 0.
  y1905 <- raw_val[raw_val$year == 1905L, ]
  expect_equal(y1905$net_prov, 0)
  wheat_row <- whep::biomass_coefs[
    whep::biomass_coefs$Name_biomass == "Wheat",
  ]
  wheat_f <- wheat_row$Product_kgDM_kgFM * wheat_row$Product_kgN_kgDM
  expect_equal(y1905$net_fao, 40 * wheat_f, tolerance = 1e-12)

  # 1900 Wheat sums Wheat + Flour, wheat exports (150) minus import (30) = 120.
  y1900_w <- raw_val[
    raw_val$year == 1900L & raw_val$item == "Wheat and products",
  ]
  expect_equal(y1900_w$net_prov, 8)
  expect_equal(y1900_w$net_fao, 120 * wheat_f, tolerance = 1e-12)

  # NULL n_prov_destiny delegates to create_n_prov_destiny().
  expect_identical(whep::validate_national_trade_raw(NULL), raw_val)

  # compute_trade_flows_raw() returns gross flows and exact Crop/Livestock tags.
  flows <- whep::compute_trade_flows_raw(n_nat_destiny = npd_tbl)
  expect_named(
    flows,
    c("year", "item", "source", "category", "flow", "value_n")
  )
  expect_false(1910L %in% flows$year)
  expect_false("Alcohol, Non-Food" %in% flows$item)
  expect_identical(whep::compute_trade_flows_raw(NULL), flows)

  # Conservation: gross Export - gross Import equals net_fao / net_prov.
  fao_net_from_flows <- flows |>
    dplyr::filter(.data$source == "FAO (raw)") |>
    tidyr::pivot_wider(names_from = "flow", values_from = "value_n") |>
    dplyr::mutate(net = .data$Export - .data$Import) |>
    dplyr::arrange(.data$year, .data$item)
  raw_val_ord <- dplyr::arrange(raw_val, .data$year, .data$item)
  expect_equal(fao_net_from_flows$net, raw_val_ord$net_fao, tolerance = 1e-12)

  cats <- flows |>
    dplyr::distinct(.data$item, .data$category) |>
    dplyr::arrange(.data$item)
  expect_identical(cats$item, c("Bovine Meat", "Wheat and products"))
  expect_identical(cats$category, c("Livestock", "Crop"))

  # Restricted provenance propagates through both raw builders.
  tag <- tibble::tibble(data_access = "restricted")
  r_npd <- whep::whep_carry_access(npd_tbl, tag)
  expect_identical(
    whep::whep_data_access(whep::validate_national_trade_raw(r_npd)),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(whep::compute_trade_flows_raw(r_npd)),
    "restricted"
  )

  local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      whep::whep_carry_access(items_tbl, tag)
    }
  )
  expect_identical(
    whep::whep_data_access(whep::validate_national_trade_raw(npd_tbl)),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(whep::compute_trade_flows_raw(npd_tbl)),
    "restricted"
  )
})


# plotting functions (rendering & aggregation) --------------------------------

test_that("national trade plot functions aggregate cleanly and build ggplot layers", {
  testthat::skip_if_not_installed("ggplot2")

  val_tbl <- tibble::tribble(
    ~year, ~item,                 ~net_prov, ~net_fao, ~diff_net,
    1960L, "Barley and products", 12000,      9500,     2500,
    1960L, "Bovine Meat",         -3000,     -2800,     -200,
    1960L, "Wheat and products",  NA_real_,   1000,     NA_real_,
    2000L, "Barley and products", 56000,      2000,    54000,
    2000L, "Bovine Meat",          1600,      1500,      100
  )

  p_val <- whep::plot_national_trade_validation(val_tbl)
  expect_s3_class(p_val, "ggplot")
  expect_equal(nrow(p_val$data), 2L)
  expect_equal(p_val$data$net_prov, c(9000, 57600))
  expect_equal(p_val$data$net_fao, c(7700, 3500))
  built_val <- ggplot2::ggplot_build(p_val)
  expect_equal(length(built_val$data), 4L)

  flows_tbl <- tibble::tribble(
    ~year, ~item,               ~source,      ~category,   ~flow,    ~value_n,
    1930L, "Nuts and products", "FAO (raw)",  "Crop",      "Export", 800,
    1930L, "Wheat",             "FAO (raw)",  "Crop",      "Export", 200,
    1930L, "Nuts and products", "WHEP model", "Crop",      "Export", 900,
    1930L, "Bovine Meat",       "FAO (raw)",  "Livestock", "Import", 340,
    1930L, "Bovine Meat",       "WHEP model", "Livestock", "Import", 295,
    1935L, "Nuts and products", "FAO (raw)",  "Crop",      "Export", 600,
    1935L, "Nuts and products", "WHEP model", "Crop",      "Export", 700
  )

  p_flow <- whep::plot_national_trade_flows_raw(flows_tbl)
  expect_s3_class(p_flow, "ggplot")
  crop_1930 <- p_flow$data[
    p_flow$data$year == 1930L &
      p_flow$data$source == "FAO (raw)" &
      p_flow$data$category == "Crop",
  ]
  expect_equal(crop_1930$value_n, 1000)
  built_flow <- ggplot2::ggplot_build(p_flow)
  expect_equal(length(built_flow$data), 1L)

  # NULL arguments delegate to validate_national_trade / compute_trade_flows_raw.
  local_mocked_bindings(
    validate_national_trade = function(...) val_tbl,
    compute_trade_flows_raw = function(...) flows_tbl
  )
  expect_equal(whep::plot_national_trade_validation()$data, p_val$data)
  expect_equal(whep::plot_national_trade_flows_raw()$data, p_flow$data)
})


# helper edge cases -----------------------------------------------------------

test_that("national trade helpers handle non-char exclusions, Fallow, NAs, and extra elements", {
  # .not_in_fast covers empty excl, char with NA, and non-char fallback.
  expect_identical(
    whep:::.not_in_fast(c("a", "b"), character(0)),
    c(TRUE, TRUE)
  )
  expect_identical(
    whep:::.not_in_fast(c("a", NA_character_, "b"), "a"),
    c(FALSE, TRUE, TRUE)
  )
  expect_identical(
    whep:::.not_in_fast(c(1L, 2L, 3L), c(2L)),
    c(TRUE, FALSE, TRUE)
  )

  # .convert_trade_fm_to_n handles Fallow (residue coefs) and unmatched item.
  items_extra <- tibble::tribble(
    ~item,    ~Name_biomass, ~group,
    "Fallow", "Fallow",      "Primary crops"
  )
  bio_extra <- tibble::tribble(
    ~Name_biomass, ~Product_kgDM_kgFM, ~Product_kgN_kgDM,
    ~Residue_kgDM_kgFM, ~Residue_kgN_kgDM,
    "Fallow", 0.5, 0.01, 0.4, 0.02
  )
  trade_extra <- tibble::tribble(
    ~Year, ~Item,     ~Element, ~value_fm,
    2000L, "Fallow",  "Export", 1000,
    2000L, "Unknown", "Export", 1000
  )
  conv <- whep:::.convert_trade_fm_to_n(trade_extra, items_extra, bio_extra)
  expect_equal(conv$value_n[[1L]], 1000 * 0.4 * 0.02)
  expect_true(is.na(conv$value_n[[2L]]))

  # .compute_fao_net_n ignores non-trade elements, NA elements, and Additives.
  pie_mix <- tibble::tribble(
    ~Year, ~Item,                ~Element,      ~Value_destiny,
    2000L, "Wheat and products", "Export",      100,
    2000L, "Wheat and products", "Import",      NA_real_,
    2000L, "Wheat and products", "Food",        999,
    2000L, "Wheat and products", NA_character_, 999,
    2000L, "Alcohol, Non-Food",  "Export",      500
  )
  fao <- whep:::.compute_fao_net_n(
    pie_mix,
    .test_trade_items(),
    .test_trade_biomass(),
    character(0)
  )
  expect_equal(nrow(fao), 1L)
  expect_equal(fao$item, "Wheat and products")
  expect_equal(fao$net_fao, 100 * 0.87 * 0.02)

  # .classify_item_category classifies both Livestock and Livestock products
  # and deduplicates repeated rows in codes_coefs_items_full.
  items_dup <- tibble::tribble(
    ~item,                ~group,
    "Live Cattle",        "Livestock",
    "Live Cattle",        "Livestock",
    "Bovine Meat",        "Livestock products",
    "Wheat and products", "Primary crops"
  )
  cats <- whep:::.classify_item_category(
    c("Live Cattle", "Bovine Meat", "Wheat and products"),
    items_dup
  )
  expect_equal(nrow(cats), 3L)
  cat_map <- stats::setNames(cats$category, cats$item)
  expect_identical(cat_map[["Live Cattle"]], "Livestock")
  expect_identical(cat_map[["Bovine Meat"]], "Livestock")
  expect_identical(cat_map[["Wheat and products"]], "Crop")
})

test_that(".compute_raw_excel_flows_n and compute_trade_flows_raw handle 0-row and one-sided trade", {
  items_tbl <- tibble::tribble(
    ~item,                ~Name_biomass, ~group,
    "Wheat and products", "Wheat",       "Primary crops"
  )
  npd_tbl <- tibble::tribble(
    ~year, ~item,                ~box,       ~origin,    ~destiny, ~mg_n,
    1900L, "Wheat and products", "Cropland", "Cropland", "export", 10
  )
  wheat_row <- whep::biomass_coefs[
    whep::biomass_coefs$Name_biomass == "Wheat",
  ]
  wheat_f <- wheat_row$Product_kgDM_kgFM * wheat_row$Product_kgN_kgDM

  # 1. Empty raw trade (0 rows after filtering).
  empty_raw <- tibble::tibble(
    Element = character(),
    Item = character(),
    Year = integer(),
    value_fm = double()
  )
  local_mocked_bindings(
    whep_read_file = function(alias, ...) items_tbl,
    .read_raw_trade_data = function() empty_raw
  )

  raw_zero <- whep:::.compute_raw_excel_flows_n(
    items_tbl,
    whep::biomass_coefs,
    character()
  )
  expect_s3_class(raw_zero, "tbl_df")
  expect_equal(nrow(raw_zero), 0L)
  expect_named(raw_zero, c("year", "item", "export", "import"))
  expect_type(raw_zero$year, "integer")
  expect_type(raw_zero$item, "character")
  expect_type(raw_zero$export, "double")
  expect_type(raw_zero$import, "double")

  tag <- tibble::tibble(data_access = "restricted")
  r_npd <- whep::whep_carry_access(npd_tbl, tag)
  flows_zero <- whep::compute_trade_flows_raw(n_nat_destiny = r_npd)
  expect_equal(nrow(flows_zero), 0L)
  expect_named(
    flows_zero,
    c("year", "item", "source", "category", "flow", "value_n")
  )
  expect_identical(whep::whep_data_access(flows_zero), "restricted")

  # 2. Export-only raw trade -> Import column zero-filled and net N conserved.
  exp_only <- tibble::tribble(
    ~Element, ~Item,   ~Year, ~value_fm,
    "Export", "Wheat", 1900L, 100
  )
  local_mocked_bindings(.read_raw_trade_data = function() exp_only)

  raw_exp <- whep:::.compute_raw_excel_flows_n(
    items_tbl,
    whep::biomass_coefs,
    character()
  )
  expect_named(raw_exp, c("year", "item", "export", "import"))
  expect_equal(raw_exp$export, 100 * wheat_f, tolerance = 1e-12)
  expect_identical(raw_exp$import, 0)

  net_exp <- whep:::.compute_raw_excel_net_n(
    items_tbl,
    whep::biomass_coefs,
    character()
  )
  expect_equal(raw_exp$export - raw_exp$import, net_exp$net_fao)

  flows_exp <- whep::compute_trade_flows_raw(n_nat_destiny = npd_tbl)
  fao_exp <- flows_exp[flows_exp$source == "FAO (raw)", ]
  expect_setequal(fao_exp$flow, c("Export", "Import"))
  expect_equal(fao_exp$value_n[fao_exp$flow == "Export"], 100 * wheat_f)
  expect_equal(fao_exp$value_n[fao_exp$flow == "Import"], 0)

  # 3. Import-only raw trade -> Export column zero-filled and net N conserved.
  imp_only <- tibble::tribble(
    ~Element, ~Item,   ~Year, ~value_fm,
    "Import", "Wheat", 1900L, 80
  )
  local_mocked_bindings(.read_raw_trade_data = function() imp_only)

  raw_imp <- whep:::.compute_raw_excel_flows_n(
    items_tbl,
    whep::biomass_coefs,
    character()
  )
  expect_named(raw_imp, c("year", "item", "export", "import"))
  expect_identical(raw_imp$export, 0)
  expect_equal(raw_imp$import, 80 * wheat_f, tolerance = 1e-12)

  net_imp <- whep:::.compute_raw_excel_net_n(
    items_tbl,
    whep::biomass_coefs,
    character()
  )
  expect_equal(raw_imp$export - raw_imp$import, net_imp$net_fao)

  flows_imp <- whep::compute_trade_flows_raw(n_nat_destiny = npd_tbl)
  fao_imp <- flows_imp[flows_imp$source == "FAO (raw)", ]
  expect_setequal(fao_imp$flow, c("Export", "Import"))
  expect_equal(fao_imp$value_n[fao_imp$flow == "Export"], 0)
  expect_equal(fao_imp$value_n[fao_imp$flow == "Import"], 80 * wheat_f)
})

test_that(".prepare_raw_excel_trade_n warns when cbs_trade_codes drops unmatched items (#2264)", {
  items_tbl <- tibble::tribble(
    ~item,                ~Name_biomass, ~group,
    "Wheat and products", "Wheat",       "Primary crops"
  )
  raw_matched <- tibble::tribble(
    ~Element, ~Item,   ~Year, ~value_fm,
    "Export", "Wheat", 1900L, 100
  )
  raw_mixed <- dplyr::bind_rows(
    raw_matched,
    tibble::tribble(
      ~Element, ~Item,           ~Year, ~value_fm,
      "Import", "Cacao, beans",  1900L, 50,
      "Import", "Cacao, beans",  1901L, 60,
      "Export", "Canned meat",   1900L, 10
    )
  )

  # Clean matched input emits no warning
  local_mocked_bindings(.read_raw_trade_data = function() raw_matched)
  expect_no_warning(
    res_clean <- whep:::.prepare_raw_excel_trade_n(
      items_tbl,
      whep::biomass_coefs,
      character()
    )
  )

  # Unmatched items emit structured warning naming dropped rows & items,
  # while keeping the exact same joined result
  local_mocked_bindings(.read_raw_trade_data = function() raw_mixed)
  expect_warning(
    res_mixed <- whep:::.prepare_raw_excel_trade_n(
      items_tbl,
      whep::biomass_coefs,
      character()
    ),
    class = "whep_unmatched_trade_items"
  )
  expect_warning(
    whep:::.prepare_raw_excel_trade_n(
      items_tbl,
      whep::biomass_coefs,
      character()
    ),
    "3 raw trade rows.*2 items.*Cacao, beans.*Canned meat"
  )
  expect_identical(res_mixed, res_clean)
})
