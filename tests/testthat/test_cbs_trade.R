.cbs_trade_fixture <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010L, "Spain", 203L, "Wheat", 2511L, "production", 100, "FAOSTAT_prod", "A",
    2010L, "Spain", 203L, "Wheat", 2511L, "food", 150, "FAOSTAT_FBS_New", "I",
    2010L, "Spain", 203L, "Wheat", 2511L, "import", 0, "FAOSTAT_FBS_New", "I",
    2010L, "Spain", 203L, "Barley", 2513L, "production", 100, "FAOSTAT_prod", "A",
    2010L, "Spain", 203L, "Barley", 2513L, "food", 160, "FAOSTAT_FBS_New", "I",
    2010L, "Spain", 203L, "Sugar cane", 2536L, "production", 100, "FAOSTAT_prod", "A",
    2010L, "Spain", 203L, "Sugar cane", 2536L, "food", 140, "FAOSTAT_FBS_New", "I",
    2010L, "Spain", 203L, "Ethanol", 2659L, "production", 100, "FAOSTAT_prod", "A",
    2010L, "Spain", 203L, "Ethanol", 2659L, "food", 130, "FAOSTAT_FBS_New", "I",
    2010L, "Spain", 203L, "Tea", 2635L, "production", 40, "FAOSTAT_prod", "A",
    2010L, "Spain", 203L, "Tea", 2635L, "food", 10, "FAOSTAT_FBS_New", "I",
    2010L, "Spain", 203L, "Tea", 2635L, "feed", 25, "FAOSTAT_FBS_New", "I"
  )
}

.cbs_trade_elem <- function(df, item, el) {
  dplyr::filter(df, .data$item_cbs_code == item, .data$element == el)
}

test_that(".cbs_impute_trade closes supply-use identity and schema invariants", {
  cbs <- .cbs_trade_fixture()
  trade <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010L, 203L, 2511L, "import", 60, "FAOSTAT_trade", "A",
    2010L, 203L, 2511L, "export", 10, "FishStat_trade", NA_character_,
    2010L, 1L, 2513L, "import", 10, "FAOSTAT_trade", "A",
    2010L, 1L, 2536L, "import", 10, "FAOSTAT_trade", "A",
    2010L, 1L, 2659L, "import", 10, "FAOSTAT_trade", "A"
  )

  for (mode in whep:::.cbs_trade_zero_choices()) {
    out <- suppressMessages(whep:::.cbs_impute_trade(
      data.table::as.data.table(cbs),
      data.table::as.data.table(trade),
      src_lookup = whep:::.extract_source_lookup(cbs),
      trade_zero = mode
    ))

    expect_s3_class(out, "tbl_df")
    expect_null(attr(out, ".internal.selfref"))
    expect_identical(
      names(out),
      c(
        "year",
        "area",
        "area_code",
        "item_cbs",
        "item_cbs_code",
        "element",
        "value",
        "source",
        "fao_flag"
      )
    )
    expect_equal(nrow(out), 5L * 11L)
    expect_false(anyNA(out$value))

    wide <- out |>
      dplyr::select(year, area_code, item_cbs_code, element, value) |>
      tidyr::pivot_wider(names_from = "element", values_from = "value")
    expect_equal(
      wide$production + wide$import - wide$export - wide$stock_variation,
      wide$domestic_supply
    )
  }
})

test_that(".cbs_impute_trade enforces tier 1, tier 2 exclusions, and tea rule", {
  cbs <- .cbs_trade_fixture()
  trade <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010L, 203L, 2511L, "import", 60, "FAOSTAT_trade", "A",
    2010L, 1L, 2513L, "import", 10, "FAOSTAT_trade", "A",
    2010L, 1L, 2536L, "import", 10, "FAOSTAT_trade", "A",
    2010L, 1L, 2659L, "import", 10, "FAOSTAT_trade", "A"
  )

  expect_message(
    out <- whep:::.cbs_impute_trade(cbs, trade, trade_zero = "prefer_record"),
    "1 key, 60 tonnes"
  )

  # Tier 1 replaces CBS zero under prefer_record and carries record provenance.
  wheat_imp <- .cbs_trade_elem(out, 2511L, "import")
  expect_equal(wheat_imp$value, 60)
  expect_identical(wheat_imp$source, "FAOSTAT_trade")
  expect_identical(wheat_imp$fao_flag, "A")

  # Tier 2 residual fires for tradeable barley (DS 160 - prod 100 = 60).
  barley_imp <- .cbs_trade_elem(out, 2513L, "import")
  expect_equal(barley_imp$value, 60)
  expect_identical(barley_imp$source, "trade_balance_residual")
  expect_true(is.na(barley_imp$fao_flag))

  # Tier 2 exclusions (sugar cane 2536, ethanol 2659) stay at 0 default.
  for (code in c(2536L, 2659L)) {
    row <- .cbs_trade_elem(out, code, "import")
    expect_equal(row$value, 0)
    expect_identical(row$source, "trade_default_zero")
    expect_true(is.na(row$fao_flag))
  }

  # Tea (2635) routes total domestic supply (food 10 + feed 25 = 35) to food.
  expect_equal(.cbs_trade_elem(out, 2635L, "food")$value, 35)

  # Under trade_zero = "keep", CBS zero and its original provenance survive.
  out_keep <- suppressMessages(
    whep:::.cbs_impute_trade(cbs, trade, trade_zero = "keep")
  )
  wheat_keep <- .cbs_trade_elem(out_keep, 2511L, "import")
  expect_equal(wheat_keep$value, 0)
  expect_identical(wheat_keep$source, "FAOSTAT_FBS_New")
  expect_identical(wheat_keep$fao_flag, "I")
})

test_that(".cbs_impute_trade handles missing trade, zero DS, and trade-only", {
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source,
    # Zero domestic supply with positive production: tier 2 must not fire.
    2010L, "Spain", 203L, "Wheat", 2511L, "production", 100, "FAOSTAT_prod",
    2010L, "Spain", 203L, "Wheat", 2511L, "food", 0, "FAOSTAT_FBS_New",
    # Trade-only net importer (no production, no destinies).
    2010L, "Singapore", 200L, "Rice", 2807L, "import", 500, "FAOSTAT_trade",
    2010L, "Singapore", 200L, "Rice", 2807L, "export", 200, "FAOSTAT_trade",
    # Trade-only net exporter (no production, no destinies).
    2010L, "Singapore", 200L, "Barley", 2513L, "import", 50, "FAOSTAT_trade",
    2010L, "Singapore", 200L, "Barley", 2513L, "export", 80, "FAOSTAT_trade"
  )
  trade_other <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010L, 1L, 2511L, "import", 50
  )

  # Zero DS blocks tier-2 anchor even when item is tradeable.
  out_zero_ds <- whep:::.cbs_impute_trade(cbs, trade_other)
  expect_equal(.cbs_trade_elem(out_zero_ds, 2511L, "import")$value, 0)
  expect_equal(.cbs_trade_elem(out_zero_ds, 2511L, "export")$value, 0)
  expect_identical(
    .cbs_trade_elem(out_zero_ds, 2511L, "export")$source,
    "trade_default_zero"
  )

  # NULL trade and 0-row trade agree identically.
  out_null <- whep:::.cbs_impute_trade(cbs, NULL)
  out_empty_tr <- whep:::.cbs_impute_trade(cbs, trade_other[0L, ])
  expect_identical(out_null, out_empty_tr)

  expect_equal(.cbs_trade_elem(out_null, 2807L, "domestic_supply")$value, 300)
  expect_equal(.cbs_trade_elem(out_null, 2807L, "production")$value, 0)
  expect_equal(.cbs_trade_elem(out_null, 2807L, "stock_variation")$value, 0)

  expect_equal(.cbs_trade_elem(out_null, 2513L, "domestic_supply")$value, 0)
  expect_equal(.cbs_trade_elem(out_null, 2513L, "production")$value, 30)
  expect_equal(.cbs_trade_elem(out_null, 2513L, "stock_variation")$value, 0)
})

test_that(".cbs_impute_trade handles empty, extra cols, mixed keys, dups", {
  cbs <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~item_cbs_code, ~element, ~value, ~source, ~unit,
    2010, "Spain", 203L, "Wheat", 2511, "production", 100, "FAOSTAT_prod", "tonnes",
    2010, "Spain", 203L, "Wheat", 2511, "food", 80, "FAOSTAT_FBS_New", "tonnes",
    2010, "Spain", 203L, "Wheat", 2511, "losses", 5, "FAOSTAT_FBS_New", "tonnes",
    2010, "Spain", 203L, "Oats", 2516, "losses", 12, "FAOSTAT_FBS_New", "tonnes"
  )
  # Trade uses integer year and item_cbs_code while CBS uses double.
  trade <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2010L, 203L, 2511L, "import", 25, "FAOSTAT_trade", "A"
  )
  src_lookup <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~source,
    2010L, 203L, 2511L, "domestic_supply", "FAOSTAT_FBS_New",
    2010L, 203L, 2511L, "production", "FAOSTAT_prod"
  )

  out <- whep:::.cbs_impute_trade(cbs, trade, src_lookup = src_lookup)
  expect_false("unit" %in% names(out))
  expect_false("losses" %in% out$element)
  expect_identical(typeof(out$year), "double")
  expect_identical(typeof(out$item_cbs_code), "double")
  expect_equal(.cbs_trade_elem(out, 2511, "import")$value, 25)
  expect_identical(.cbs_trade_elem(out, 2511, "import")$source, "FAOSTAT_trade")
  expect_identical(
    .cbs_trade_elem(out, 2511, "domestic_supply")$source,
    "FAOSTAT_FBS_New"
  )
  # Loss-only key survives with balanced zero elements.
  expect_equal(nrow(dplyr::filter(out, item_cbs_code == 2516)), 11L)
  expect_true(all(dplyr::filter(out, item_cbs_code == 2516)$value == 0))

  # Empty CBS preserves exact 9-column schema and key types.
  empty <- whep:::.cbs_impute_trade(cbs[0L, ], trade)
  expect_s3_class(empty, "tbl_df")
  expect_equal(nrow(empty), 0L)
  expect_identical(typeof(empty$year), "double")
  expect_identical(typeof(empty$area_code), "integer")
  expect_identical(names(empty), names(out))

  # Duplicate trade keys abort instead of silently overwriting.
  dup_trade <- dplyr::bind_rows(trade, trade)
  expect_error(
    whep:::.cbs_impute_trade(cbs, dup_trade),
    "not unique"
  )
})

test_that("trade recovery helpers preserve schema, provenance, and immutability", {
  cbs <- data.table::data.table(
    year = 2010L,
    area = "Singapore",
    area_code = 200L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    element = "production",
    value = 0,
    source = "FAOSTAT_prod"
  )
  cbs_orig <- data.table::copy(cbs)
  trade <- data.table::data.table(
    year = c(2010L, 2010L, 2010L, 2010L),
    area_code = c(200L, 200L, 200L, 200L),
    item_cbs_code = c(2656L, 2656L, 2112L, 2807L),
    element = c("import", "export", "export", "import"),
    value = c(100, 500, 700, 300),
    source = c(
      "FAOSTAT_trade",
      "FishStat_trade",
      "FAOSTAT_trade",
      "FAOSTAT_trade"
    ),
    fao_flag = c("A", NA_character_, "E", "A")
  )
  trade_orig <- data.table::copy(trade)

  rec <- suppressMessages(whep:::.cbs_trade_recovery_rows(
    cbs,
    trade,
    years = 2010L,
    method = "byproduct_residual"
  ))
  expect_identical(cbs, cbs_orig)
  expect_identical(trade, trade_orig)

  capped_exp <- .cbs_trade_elem(rec, 2656L, "export")
  expect_equal(capped_exp$value, 100)
  expect_identical(capped_exp$source, "FishStat_trade_capped_at_import")
  expect_true(is.na(capped_exp$fao_flag))
  expect_equal(.cbs_trade_elem(rec, 2112L, "export")$value, 700)

  # Flagless CBS drops fao_flag cleanly on bind and source lookup.
  bound <- suppressMessages(whep:::.cbs_bind_recovered(cbs, rec))
  expect_identical(names(bound), names(cbs))
  expect_equal(nrow(bound), nrow(cbs) + nrow(rec))
  expect_identical(cbs, cbs_orig)

  sl <- whep:::.extract_source_lookup(cbs)
  sl_out <- whep:::.add_recovered_sources(sl, rec)
  expect_identical(names(sl_out), names(sl))
  expect_equal(nrow(sl_out), nrow(sl) + nrow(rec))

  # Ambiguous area labels still abort with distinct bucket count.
  split_cbs <- data.table::rbindlist(list(
    cbs,
    data.table::copy(cbs)[, area := "Singapore (alt)"]
  ))
  expect_error(
    whep:::.cbs_trade_recovery_rows(split_cbs, trade, years = 2010L),
    "1 \\(year, area_code\\) bucket"
  )
})

test_that(".aggregate_fao_trade_to_cbs and .drop_non_mass_rows stay exact", {
  fao_trade <- data.table::data.table(
    year = c(2010L, 2010L, 2010L),
    area_code = c(203L, 203L, 203L),
    item_code_trade = c(15L, 15L, 1057L),
    element = c("import", "import_value", "import"),
    unit = c("t", "1000 US$", "1000 An"),
    value = c(40, 999, 2),
    fao_flag = c("A", "A", "A")
  )
  orig <- data.table::copy(fao_trade)
  agg <- whep:::.aggregate_fao_trade_to_cbs(fao_trade)
  expect_identical(fao_trade, orig)
  expect_false("import_value" %in% agg$element)
  expect_equal(agg[unit == "t"]$value, 40)
  expect_equal(agg[unit == "An"]$value, 2000)

  # All-mass input returns without warning; mixed input warns and filters.
  mass_only <- agg[unit == "t"]
  expect_no_warning(kept <- whep:::.drop_non_mass_rows(mass_only, "test"))
  expect_equal(nrow(kept), 1L)
  expect_warning(
    filtered <- whep:::.drop_non_mass_rows(agg, "test"),
    "not denominated in mass"
  )
  expect_equal(nrow(filtered), 1L)
  expect_error(
    whep:::.drop_non_mass_rows(dplyr::select(mass_only, -unit), "test"),
    "no .*unit"
  )
})

test_that(".reestimate_domestic_supply handles NA destinies without mutation", {
  dt <- data.table::data.table(
    domestic_supply = c(0, 100),
    production = c(NA_real_, NA_real_),
    import = c(50, 10),
    export = c(20, 5),
    stock_variation = c(0, 2),
    food = c(NA_real_, 60),
    feed = c(0, 30),
    seed = c(0, 5),
    other_uses = c(0, 5),
    processing = c(0, 0),
    processing_primary = c(0, 0)
  )
  snap <- data.table::copy(dt)
  out <- whep:::.reestimate_domestic_supply(dt)
  expect_identical(dt, snap)
  expect_equal(out$domestic_supply, c(30, 100))
  expect_equal(out$production, c(0, 97))
  expect_equal(out$stock_variation, c(0, 2))
})

test_that(".resolve_hist_trade_polities preserves PR #1724 polity resolution", {
  dt <- data.table::data.table(
    iso3c = c("ESP", "ESP", "ROW"),
    year = c(2010L, 1900L, 1830L),
    value = c(100, 50, 10)
  )
  out <- whep:::.resolve_hist_trade_polities(dt)
  expect_equal(nrow(out), 3L)
  expect_false(is.na(out$polity_code[1L]))
  expect_false(is.na(out$polity_code[2L]))
  expect_true(is.na(out$polity_code[3L]))
  expect_true(is.na(out$area_code[3L]))
})
