.cbs_trade_fixture <- function() {
  tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_cbs,    ~item_cbs_code, ~element,     ~value, ~source,           ~fao_flag,
    2010L, "Spain", "ESP-1800-2025", "Wheat",      2511L,          "production", 100,    "FAOSTAT_prod",    "A",
    2010L, "Spain", "ESP-1800-2025", "Wheat",      2511L,          "food",       150,    "FAOSTAT_FBS_New", "I",
    2010L, "Spain", "ESP-1800-2025", "Wheat",      2511L,          "import",     0,      "FAOSTAT_FBS_New", "I",
    2010L, "Spain", "ESP-1800-2025", "Barley",     2513L,          "production", 100,    "FAOSTAT_prod",    "A",
    2010L, "Spain", "ESP-1800-2025", "Barley",     2513L,          "food",       160,    "FAOSTAT_FBS_New", "I",
    2010L, "Spain", "ESP-1800-2025", "Sugar cane", 2536L,          "production", 100,    "FAOSTAT_prod",    "A",
    2010L, "Spain", "ESP-1800-2025", "Sugar cane", 2536L,          "food",       140,    "FAOSTAT_FBS_New", "I",
    2010L, "Spain", "ESP-1800-2025", "Ethanol",    2659L,          "production", 100,    "FAOSTAT_prod",    "A",
    2010L, "Spain", "ESP-1800-2025", "Ethanol",    2659L,          "food",       130,    "FAOSTAT_FBS_New", "I",
    2010L, "Spain", "ESP-1800-2025", "Tea",        2635L,          "production", 40,     "FAOSTAT_prod",    "A",
    2010L, "Spain", "ESP-1800-2025", "Tea",        2635L,          "food",       10,     "FAOSTAT_FBS_New", "I",
    2010L, "Spain", "ESP-1800-2025", "Tea",        2635L,          "feed",       25,     "FAOSTAT_FBS_New", "I"
  )
}

.cbs_trade_elem <- function(df, item, el) {
  dplyr::filter(df, .data$item_cbs_code == item, .data$element == el)
}

test_that(".cbs_impute_trade closes supply-use identity and schema invariants", {
  cbs <- .cbs_trade_fixture()
  trade <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,          ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "import", 60,     "FAOSTAT_trade",  "A",
    2010L, "ESP-1800-2025", 2511L,          "export", 10,     "FishStat_trade", NA_character_,
    2010L, "ARM-1991-2025", 2513L,          "import", 10,     "FAOSTAT_trade",  "A",
    2010L, "ARM-1991-2025", 2536L,          "import", 10,     "FAOSTAT_trade",  "A",
    2010L, "ARM-1991-2025", 2659L,          "import", 10,     "FAOSTAT_trade",  "A"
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
        "polity_code",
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
      dplyr::select(year, polity_code, item_cbs_code, element, value) |>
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
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,         ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "import", 60,     "FAOSTAT_trade", "A",
    2010L, "ARM-1991-2025", 2513L,          "import", 10,     "FAOSTAT_trade", "A",
    2010L, "ARM-1991-2025", 2536L,          "import", 10,     "FAOSTAT_trade", "A",
    2010L, "ARM-1991-2025", 2659L,          "import", 10,     "FAOSTAT_trade", "A"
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
    ~year, ~area,       ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~value, ~source,
    # Zero domestic supply with positive production: tier 2 must not fire.
    2010L, "Spain",     "ESP-1800-2025", "Wheat",   2511L,          "production", 100,    "FAOSTAT_prod",
    2010L, "Spain",     "ESP-1800-2025", "Wheat",   2511L,          "food",       0,      "FAOSTAT_FBS_New",
    # Trade-only net importer (no production, no destinies).
    2010L, "Singapore", "SGP-1965-2025", "Rice",    2807L,          "import",     500,    "FAOSTAT_trade",
    2010L, "Singapore", "SGP-1965-2025", "Rice",    2807L,          "export",     200,    "FAOSTAT_trade",
    # Trade-only net exporter (no production, no destinies).
    2010L, "Singapore", "SGP-1965-2025", "Barley",  2513L,          "import",     50,     "FAOSTAT_trade",
    2010L, "Singapore", "SGP-1965-2025", "Barley",  2513L,          "export",     80,     "FAOSTAT_trade"
  )
  trade_other <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "ARM-1991-2025", 2511L,          "import", 50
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
    ~year, ~area,   ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~value, ~source,           ~unit,
    2010,  "Spain", "ESP-1800-2025", "Wheat",   2511,           "production", 100,    "FAOSTAT_prod",    "tonnes",
    2010,  "Spain", "ESP-1800-2025", "Wheat",   2511,           "food",       80,     "FAOSTAT_FBS_New", "tonnes",
    2010,  "Spain", "ESP-1800-2025", "Wheat",   2511,           "losses",     5,      "FAOSTAT_FBS_New", "tonnes",
    2010,  "Spain", "ESP-1800-2025", "Oats",    2516,           "losses",     12,     "FAOSTAT_FBS_New", "tonnes"
  )
  # Trade uses integer year and item_cbs_code while CBS uses double.
  trade <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,         ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "import", 25,     "FAOSTAT_trade", "A"
  )
  src_lookup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~source,
    2010L, "ESP-1800-2025", 2511L,          "domestic_supply", "FAOSTAT_FBS_New",
    2010L, "ESP-1800-2025", 2511L,          "production",      "FAOSTAT_prod"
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
  expect_identical(typeof(empty$polity_code), "character")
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
    polity_code = "SGP-1965-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    element = "production",
    value = 0,
    source = "FAOSTAT_prod"
  )
  cbs_orig <- data.table::copy(cbs)
  trade <- data.table::data.table(
    year = c(2010L, 2010L, 2010L, 2010L),
    polity_code = rep("SGP-1965-2025", 4L),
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
    "1 \\(year, polity_code\\) bucket"
  )
})

test_that(".aggregate_fao_trade_to_cbs and .drop_non_mass_rows stay exact", {
  fao_trade <- data.table::data.table(
    year = c(2010L, 2010L, 2010L),
    polity_code = rep("ESP-1800-2025", 3L),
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

.cbs_trade_polity_fixture <- function(include_area = TRUE) {
  df <- .cbs_trade_fixture()
  if (!include_area) {
    df <- dplyr::select(df, -"area")
  }
  df
}

.cbs_trade_legacy_fixture <- function() {
  .cbs_trade_fixture() |>
    dplyr::mutate(area_code = 203L) |>
    dplyr::select(-"polity_code")
}

.cbs_trade_polity_record <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,          ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "import", 60,     "FAOSTAT_trade",  "A",
    2010L, "ESP-1800-2025", 2511L,          "export", 10,     "FishStat_trade", NA_character_,
    2010L, "ARM-1991-2025", 2513L,          "import", 10,     "FAOSTAT_trade",  "A",
    2010L, "ARM-1991-2025", 2536L,          "import", 10,     "FAOSTAT_trade",  "A",
    2010L, "ARM-1991-2025", 2659L,          "import", 10,     "FAOSTAT_trade",  "A"
  )
}

test_that(".cbs_impute_trade runs natively on polity_code with 0-diff parity", {
  cbs_leg <- .cbs_trade_legacy_fixture()
  trade_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source,          ~fao_flag,
    2010L, 203L,       2511L,          "import", 60,     "FAOSTAT_trade",  "A",
    2010L, 203L,       2511L,          "export", 10,     "FishStat_trade", NA_character_,
    2010L, 1L,         2513L,          "import", 10,     "FAOSTAT_trade",  "A",
    2010L, 1L,         2536L,          "import", 10,     "FAOSTAT_trade",  "A",
    2010L, 1L,         2659L,          "import", 10,     "FAOSTAT_trade",  "A"
  )
  cbs_pol <- .cbs_trade_polity_fixture(include_area = TRUE)
  cbs_bare <- .cbs_trade_polity_fixture(include_area = FALSE)
  trade_pol <- .cbs_trade_polity_record()
  sl_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~source,           ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "production", "FAOSTAT_prod",    "A",
    2010L, "ESP-1800-2025", 2511L,          "food",       "FAOSTAT_FBS_New", "I",
    2010L, "ESP-1800-2025", 2511L,          "import",     "FAOSTAT_FBS_New", "I"
  )

  for (mode in whep:::.cbs_trade_zero_choices()) {
    out_leg <- suppressMessages(whep:::.cbs_impute_trade(
      cbs_leg,
      trade_leg,
      trade_zero = mode
    )) |>
      dplyr::arrange(.data$year, .data$item_cbs_code, .data$element)
    out_pol <- suppressMessages(whep:::.cbs_impute_trade(
      cbs_pol,
      trade_pol,
      trade_zero = mode
    )) |>
      dplyr::arrange(.data$year, .data$item_cbs_code, .data$element)
    out_bare <- suppressMessages(whep:::.cbs_impute_trade(
      cbs_bare,
      trade_pol,
      trade_zero = mode
    )) |>
      dplyr::arrange(.data$year, .data$item_cbs_code, .data$element)

    expect_true("polity_code" %in% names(out_pol))
    expect_false("area_code" %in% names(out_pol))
    expect_false("area_code" %in% names(out_bare))
    expect_false("area" %in% names(out_bare))
    expect_equal(max(abs(out_pol$value - out_leg$value)), 0)
    expect_equal(max(abs(out_bare$value - out_leg$value)), 0)
    expect_identical(out_pol$source, out_leg$source)
    expect_identical(out_pol$fao_flag, out_leg$fao_flag)
    expect_identical(out_bare$source, out_leg$source)
    expect_identical(out_bare$fao_flag, out_leg$fao_flag)

    wide <- out_bare |>
      dplyr::select(
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "value"
      ) |>
      tidyr::pivot_wider(names_from = "element", values_from = "value")
    expect_equal(
      wide$production + wide$import - wide$export - wide$stock_variation,
      wide$domestic_supply
    )
  }

  # Polity src_lookup and empty polity_code CBS preserve schema and types.
  out_sl <- suppressMessages(whep:::.cbs_impute_trade(
    cbs_bare,
    trade_pol,
    src_lookup = sl_pol
  ))
  expect_identical(
    .cbs_trade_elem(out_sl, 2511L, "production")$source,
    "FAOSTAT_prod"
  )
  empty_pol <- whep:::.cbs_impute_trade(cbs_bare[0L, ], trade_pol)
  expect_equal(nrow(empty_pol), 0L)
  expect_identical(names(empty_pol), names(out_sl))
  expect_identical(typeof(empty_pol$polity_code), "character")

  # Duplicate polity_code trade keys abort cleanly.
  expect_error(
    whep:::.cbs_impute_trade(cbs_pol, dplyr::bind_rows(trade_pol, trade_pol)),
    "not unique"
  )
})

test_that(".cbs_impute_trade handles mixed polity/legacy boundaries cleanly", {
  cbs_leg <- .cbs_trade_legacy_fixture()
  cbs_pol <- .cbs_trade_polity_fixture()
  cbs_hyb <- dplyr::mutate(cbs_leg, polity_code = "ESP-1800-2025")
  trade_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source,         ~fao_flag,
    2010L, 203L,       2511L,          "import", 60,     "FAOSTAT_trade", "A"
  )
  trade_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,         ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "import", 60,     "FAOSTAT_trade", "A"
  )
  sl_leg <- whep:::.extract_source_lookup(cbs_leg)

  ref_pol <- suppressMessages(whep:::.cbs_impute_trade(cbs_pol, trade_pol)) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
  mix_pol <- suppressMessages(whep:::.cbs_impute_trade(
    cbs_pol,
    trade_leg,
    src_lookup = sl_leg
  )) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
  expect_false("area_code" %in% names(mix_pol))
  expect_identical(mix_pol, ref_pol)

  # Hybrid CBS keys natively on polity_code and drops legacy area_code passenger.
  out_hyb <- suppressMessages(whep:::.cbs_impute_trade(cbs_hyb, trade_leg)) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
  expect_true("polity_code" %in% names(out_hyb))
  expect_false("area_code" %in% names(out_hyb))
  expect_equal(max(abs(out_hyb$value - ref_pol$value)), 0)

  # Legacy CBS + native polity_code trade preserves legacy schema with 0 diff.
  mix_leg <- suppressMessages(whep:::.cbs_impute_trade(cbs_leg, trade_pol)) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
  expect_true("area_code" %in% names(mix_leg))
  expect_false("polity_code" %in% names(mix_leg))
  expect_equal(max(abs(mix_leg$value - ref_pol$value)), 0)
  expect_identical(mix_leg$source, ref_pol$source)
})

test_that("trade recovery runs natively on polity_code with 0-diff parity", {
  cbs_leg <- data.table::data.table(
    year = 2010L,
    area = "Singapore",
    area_code = 200L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    element = "production",
    value = 0,
    source = "FAOSTAT_prod",
    fao_flag = "A"
  )
  cbs_pol <- data.table::data.table(
    year = 2010L,
    area = "Singapore",
    polity_code = "SGP-1965-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    element = "production",
    value = 0,
    source = "FAOSTAT_prod",
    fao_flag = "A"
  )
  cbs_bare <- data.table::copy(cbs_pol)[, area := NULL]
  trade_leg <- data.table::data.table(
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
  trade_pol <- data.table::copy(trade_leg)[, `:=`(
    polity_code = "SGP-1965-2025",
    area_code = NULL
  )]

  for (method in c("byproduct_residual", "pass_through", "net_import")) {
    rec_leg <- suppressMessages(whep:::.cbs_trade_recovery_rows(
      cbs_leg,
      trade_leg,
      years = 2010L,
      method = method
    )) |>
      dplyr::arrange(.data$item_cbs_code, .data$element)
    rec_pol <- suppressMessages(whep:::.cbs_trade_recovery_rows(
      cbs_pol,
      trade_pol,
      years = 2010L,
      method = method
    )) |>
      dplyr::arrange(.data$item_cbs_code, .data$element)
    rec_bare <- suppressMessages(whep:::.cbs_trade_recovery_rows(
      cbs_bare,
      trade_pol,
      years = 2010L,
      method = method
    )) |>
      dplyr::arrange(.data$item_cbs_code, .data$element)

    expect_true("polity_code" %in% names(rec_pol))
    expect_false("area_code" %in% names(rec_pol))
    expect_false("area" %in% names(rec_bare))
    expect_equal(max(abs(rec_pol$value - rec_leg$value)), 0)
    expect_equal(max(abs(rec_bare$value - rec_leg$value)), 0)
    expect_identical(rec_pol$source, rec_leg$source)
    expect_identical(rec_pol$fao_flag, rec_leg$fao_flag)
  }

  # Mixed boundary recovery (polity CBS + legacy trade and vice versa).
  rec_mix_p <- suppressMessages(whep:::.cbs_trade_recovery_rows(
    cbs_pol,
    trade_leg,
    years = 2010L,
    method = "byproduct_residual"
  )) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
  rec_mix_l <- suppressMessages(whep:::.cbs_trade_recovery_rows(
    cbs_leg,
    trade_pol,
    years = 2010L,
    method = "byproduct_residual"
  )) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
  expect_false("area_code" %in% names(rec_mix_p))
  expect_false("polity_code" %in% names(rec_mix_l))
  expect_equal(rec_mix_p$value, rec_mix_l$value)

  # Bind recovered rows and update polity source lookup cleanly.
  bound_pol <- suppressMessages(whep:::.cbs_bind_recovered(cbs_bare, rec_bare))
  expect_identical(names(bound_pol), names(cbs_bare))
  expect_equal(nrow(bound_pol), nrow(cbs_bare) + nrow(rec_bare))

  sl_pol <- data.table::data.table(
    year = 2010L,
    polity_code = "SGP-1965-2025",
    item_cbs_code = 2511L,
    element = "production",
    source = "FAOSTAT_prod",
    fao_flag = "A"
  )
  sl_out <- whep:::.add_recovered_sources(sl_pol, rec_bare)
  expect_identical(names(sl_out), names(sl_pol))
  expect_equal(nrow(sl_out), nrow(sl_pol) + nrow(rec_bare))

  # Ambiguous area label aborts naming (year, polity_code).
  split_pol <- data.table::rbindlist(list(
    cbs_pol,
    data.table::copy(cbs_pol)[, area := "Singapore (alt)"]
  ))
  expect_error(
    whep:::.cbs_trade_recovery_rows(split_pol, trade_pol, years = 2010L),
    "1 \\(year, polity_code\\) bucket"
  )
})

test_that("FAO aggregation and reporter reference run natively on polity_code", {
  fao_leg <- data.table::data.table(
    year = c(2010L, 2010L, 2010L),
    area_code = c(203L, 203L, 203L),
    item_code_trade = c(15L, 15L, 1057L),
    element = c("import", "import_value", "import"),
    unit = c("t", "1000 US$", "1000 An"),
    value = c(40, 999, 2),
    fao_flag = c("A", "A", "A")
  )
  fao_pol <- data.table::copy(fao_leg)[, `:=`(
    polity_code = "ESP-1800-2025",
    area_code = NULL
  )]

  agg_leg <- whep:::.aggregate_fao_trade_to_cbs(fao_leg)
  agg_pol <- whep:::.aggregate_fao_trade_to_cbs(fao_pol)
  expect_true("polity_code" %in% names(agg_pol))
  expect_false("area_code" %in% names(agg_pol))
  expect_equal(agg_pol$value, agg_leg$value)
  expect_identical(agg_pol$unit, agg_leg$unit)
  expect_identical(agg_pol$source, agg_leg$source)
  expect_identical(agg_pol$fao_flag, agg_leg$fao_flag)

  # Reporter reference works natively on polity_code (including BEC/F215/SDN).
  rep_pol <- data.table::data.table(
    year = c(1961L, 1970L, 1961L, 2011L, 2012L, 2012L, 1962L, 1962L, 1961L),
    polity_code = c(
      "USA-1959-2025",
      "USA-1959-2025",
      "FRA-1919-2025",
      "SUD-1956-2011",
      "SDN-2011-2025",
      "SSD-2011-2025",
      "BEC-1885-1966",
      "F215-1961-1964",
      "USA-1959-2025"
    ),
    item_code_trade = c(162L, 162L, 162L, 162L, 162L, 162L, 162L, 162L, 1057L),
    element = rep("import", 9L),
    unit = c(rep("t", 8L), "An"),
    value = c(3678e3, 4e6, 9e9, 100, 150, 40, 25, 35, 5e6)
  )
  ref <- whep:::.hist_trade_reporter_reference(rep_pol)
  expect_equal(ref[iso3c == "USA" & item_code_trade == 162L]$reporter_max, 4e6)
  expect_equal(ref[iso3c == "FRA" & item_code_trade == 162L]$reporter_max, 9e9)
  expect_equal(ref[iso3c == "SDN" & item_code_trade == 162L]$reporter_max, 150)
  expect_equal(ref[iso3c == "SSD" & item_code_trade == 162L]$reporter_max, 40)
  expect_equal(ref[iso3c == "BWA" & item_code_trade == 162L]$reporter_max, 25)
  expect_equal(ref[iso3c == "TZA" & item_code_trade == 162L]$reporter_max, 35)
  expect_false(1057L %in% ref$item_code_trade)
})

test_that(".cbs_reconcile_bilateral_trade applies Ten Cate and Policy 9 closure", {
  bilat <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~partner_polity_code, ~element, ~value, ~fao_flag,
    2020L, 2511L,          "ESP-1800-2025", "FRA-1919-2025",      "export", 100,    "A",
    2020L, 2511L,          "FRA-1919-2025", "ESP-1800-2025",      "import", 120,    "E",
    2020L, 2511L,          "DEU-1990-2025", "FRA-1919-2025",      "export", 40,     "A",
    2020L, 2511L,          "ESP-1800-2025", "UNSPECIFIED",        "export", 80,     "A",
    2020L, 2511L,          "DEU-1990-2025", "UNSPECIFIED",        "import", 50,     "E"
  )

  # Default Policy 9 closure = "discrepancy" maps to soft Stone-Byron closure.
  rec_disc <- whep:::.cbs_reconcile_bilateral_trade(bilat)
  direct_soft <- whep::reconcile_trade_matrix(bilat, closure = "soft")
  expect_soft <- direct_soft |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("year", "polity_code", "item_cbs_code", "element")
    ) |>
    dplyr::arrange(.data$polity_code, .data$element)
  got_disc <- rec_disc |>
    dplyr::arrange(.data$polity_code, .data$element)

  expect_equal(got_disc$value, expect_soft$value, tolerance = 1e-12)
  expect_identical(unique(rec_disc$source), "trade_mirror_reconciled")
  expect_true(all(is.na(rec_disc$fao_flag)))
  expect_identical(
    unique(rec_disc$method_trade_reconcile),
    "ten_cate_stone_byron_soft"
  )
  # Explicit WORLD_RESIDUAL row closes accounting identity under discrepancy.
  res_row <- dplyr::filter(rec_disc, .data$element == "reconcile_residual")
  expect_equal(nrow(res_row), 1L)
  expect_identical(res_row$polity_code, "WORLD_RESIDUAL")
  exp_tot <- sum(rec_disc$value[rec_disc$element == "export"])
  imp_tot <- sum(rec_disc$value[rec_disc$element == "import"])
  expect_equal(exp_tot - imp_tot, res_row$value, tolerance = 1e-12)

  # Single-sided DEU -> FRA export (40) is recovered into FRA imports.
  fra_imp <- rec_disc$value[
    rec_disc$polity_code == "FRA-1919-2025" & rec_disc$element == "import"
  ]
  expect_gt(fra_imp, 140)
  expect_lt(fra_imp, 160)

  # Summary attribute records closure and zero conflicts for mild discrepancy.
  summ <- attr(rec_disc, "trade_mirror_summary")
  expect_identical(summ$closure, "discrepancy")
  expect_equal(summ$n_conflicts, 0L)
  expect_null(attr(rec_disc, "bilateral_reconciled"))

  # Policy 9 closure = "exact" closes world balance to zero with no residual row.
  rec_exact <- whep:::.cbs_reconcile_bilateral_trade(bilat, closure = "exact")
  expect_equal(sum(rec_exact$element == "reconcile_residual"), 0L)
  expect_identical(
    unique(rec_exact$method_trade_reconcile),
    "ten_cate_stone_byron_exact"
  )
  expect_equal(
    sum(rec_exact$value[rec_exact$element == "export"]),
    sum(rec_exact$value[rec_exact$element == "import"]),
    tolerance = 1e-9
  )

  # Severe conflict increments mirror_conflicts and opt-in uncertainty attaches
  # bilateral_reconciled without mutating lean defaults.
  bilat_conf <- dplyr::mutate(
    bilat,
    value = dplyr::if_else(.data$value == 120, 500, .data$value)
  )
  rec_unc <- whep:::.cbs_reconcile_bilateral_trade(
    bilat_conf,
    closure = "discrepancy",
    include_uncertainty = TRUE
  )
  expect_equal(attr(rec_unc, "trade_mirror_summary")$n_conflicts, 1L)
  expect_true(all(
    c("value_sd_log", "mirror_z") %in%
      names(
        attr(rec_unc, "bilateral_reconciled")
      )
  ))
})

test_that("opt-in reconcile_mirror hooks work in trade aggregation and CBS imputation", {
  # Legacy bilateral raw FAOSTAT trade items (two wheat codes + 1000 An).
  raw_bilat <- tibble::tribble(
    ~year, ~area_code, ~area_code_partner, ~item_code_trade, ~element,       ~unit,     ~value, ~fao_flag,
    2010L, 203L,       68L,                15L,              "export",       "t",       100,    "A",
    2010L, 203L,       68L,                16L,              "export",       "t",       20,     "A",
    2010L, 68L,        203L,               15L,              "import",       "t",       150,    "E",
    2010L, 203L,       68L,                15L,              "export_value", "1000 $",  999,    "A",
    2010L, 203L,       68L,                1057L,            "export",       "1000 An", 2,      "A",
    2010L, 68L,        203L,               1057L,            "import",       "An",      2000,   "A"
  )
  agg_mirror <- whep:::.aggregate_fao_trade_to_cbs(
    raw_bilat,
    reconcile_mirror = TRUE,
    closure = "exact"
  )
  expect_s3_class(agg_mirror, "data.table")
  expect_true("polity_code" %in% names(agg_mirror))
  expect_false("export_value" %in% agg_mirror$element)
  expect_equal(
    agg_mirror[item_cbs_code == 1053L & element == "export"]$value,
    2000
  )
  expect_equal(
    agg_mirror[item_cbs_code == 2511L & element == "export"]$value,
    agg_mirror[item_cbs_code == 2511L & element == "import"]$value,
    tolerance = 1e-12
  )

  # End-to-end .cbs_impute_trade(..., reconcile_mirror = TRUE) on polity & legacy CBS.
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~value, ~source,           ~fao_flag,
    2020L, "ESP-1800-2025", "Wheat",   2511L,          "production", 300,    "FAOSTAT_prod",    "A",
    2020L, "ESP-1800-2025", "Wheat",   2511L,          "food",       200,    "FAOSTAT_FBS_New", "I",
    2020L, "FRA-1919-2025", "Wheat",   2511L,          "production", 400,    "FAOSTAT_prod",    "A",
    2020L, "FRA-1919-2025", "Wheat",   2511L,          "food",       500,    "FAOSTAT_FBS_New", "I"
  )
  cbs_leg <- tibble::tribble(
    ~year, ~area,    ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~value, ~source,           ~fao_flag,
    2020L, "Spain",  203L,       "Wheat",   2511L,          "production", 300,    "FAOSTAT_prod",    "A",
    2020L, "Spain",  203L,       "Wheat",   2511L,          "food",       200,    "FAOSTAT_FBS_New", "I",
    2020L, "France", 68L,        "Wheat",   2511L,          "production", 400,    "FAOSTAT_prod",    "A",
    2020L, "France", 68L,        "Wheat",   2511L,          "food",       500,    "FAOSTAT_FBS_New", "I"
  )
  bilat <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~partner_polity_code, ~element, ~value, ~fao_flag,
    2020L, 2511L,          "ESP-1800-2025", "FRA-1919-2025",      "export", 100,    "A",
    2020L, 2511L,          "FRA-1919-2025", "ESP-1800-2025",      "import", 120,    "E",
    2020L, 2511L,          "ESP-1800-2025", "UNSPECIFIED",        "export", 50,     "A"
  )

  imp_pol <- whep:::.cbs_impute_trade(
    cbs_pol,
    bilat,
    reconcile_mirror = TRUE,
    mirror_closure = "discrepancy"
  )
  imp_leg <- whep:::.cbs_impute_trade(
    cbs_leg,
    bilat,
    reconcile_mirror = TRUE,
    mirror_closure = "discrepancy"
  )

  expect_true("polity_code" %in% names(imp_pol))
  expect_false("area_code" %in% names(imp_pol))
  expect_true("area_code" %in% names(imp_leg))
  expect_false("polity_code" %in% names(imp_leg))
  expect_equal(nrow(attr(imp_pol, "trade_mirror_residuals")), 1L)
  expect_identical(attr(imp_pol, "trade_mirror_summary")$closure, "discrepancy")

  # Reconciled values match identically between native polity and legacy CBS.
  esp_pol <- dplyr::filter(imp_pol, .data$polity_code == "ESP-1800-2025") |>
    dplyr::arrange(.data$element)
  esp_leg <- dplyr::filter(imp_leg, .data$area_code == 203L) |>
    dplyr::arrange(.data$element)
  expect_equal(max(abs(esp_pol$value - esp_leg$value)), 0)
  expect_identical(
    esp_pol$source[esp_pol$element == "export"],
    "trade_mirror_reconciled"
  )
  expect_true(is.na(esp_pol$fao_flag[esp_pol$element == "export"]))

  # Supply-use identity closes on every imputed polity row.
  wide <- imp_pol |>
    dplyr::select("year", "polity_code", "item_cbs_code", "element", "value") |>
    tidyr::pivot_wider(names_from = "element", values_from = "value")
  expect_equal(
    wide$production + wide$import - wide$export - wide$stock_variation,
    wide$domestic_supply
  )
})

test_that("mirror reconciliation hooks handle empty inputs and abort on invalid args", {
  empty_bilat <- tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    polity_code = character(),
    partner_polity_code = character(),
    element = character(),
    value = numeric(),
    unit = character()
  )
  out_empty <- whep:::.cbs_reconcile_bilateral_trade(empty_bilat)
  expect_equal(nrow(out_empty), 0L)
  expect_true(all(
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "unit",
      "element",
      "value",
      "source",
      "fao_flag",
      "reconcile_residual",
      "mirror_conflicts",
      "method_trade_reconcile"
    ) %in%
      names(out_empty)
  ))
  expect_equal(nrow(attr(out_empty, "trade_mirror_summary")), 0L)

  expect_error(
    whep:::.cbs_reconcile_bilateral_trade(list(a = 1)),
    "must be a data frame"
  )
  expect_error(
    whep:::.cbs_reconcile_bilateral_trade(
      dplyr::select(empty_bilat, -"partner_polity_code")
    ),
    "partner_polity_code"
  )
  expect_error(
    whep:::.cbs_reconcile_bilateral_trade(
      dplyr::select(empty_bilat, -"item_cbs_code")
    ),
    "item_cbs_code"
  )
  expect_error(
    whep:::.cbs_reconcile_bilateral_trade(empty_bilat, closure = "invalid"),
    "must be one of"
  )
  expect_error(
    whep:::.cbs_reconcile_bilateral_trade(
      empty_bilat,
      include_uncertainty = NA
    ),
    "include_uncertainty"
  )
  expect_error(
    whep:::.aggregate_fao_trade_to_cbs(empty_bilat, reconcile_mirror = "yes"),
    "reconcile_mirror"
  )
  expect_error(
    whep:::.cbs_impute_trade(
      .cbs_trade_fixture(),
      empty_bilat,
      reconcile_mirror = NA
    ),
    "reconcile_mirror"
  )

  dup_sd <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~partner_polity_code, ~element, ~value, ~sd,
    2020L, 2511L,          "ESP-1800-2025", "FRA-1919-2025",      "export", 50,     0.1,
    2020L, 2511L,          "ESP-1800-2025", "FRA-1919-2025",      "export", 50,     0.2
  )
  expect_error(
    whep:::.cbs_reconcile_bilateral_trade(
      dup_sd,
      options = list(sd_col = "sd")
    ),
    "Duplicate bilateral trade keys"
  )
})

# -- Polity-native #884 off-window guards and union-mismatch diagnostic --------

test_that("polity-native trade recovery drops off-window constituent rows (#884)", {
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~element,     ~value, ~source,
    1990L, "BEL-1831-2025", "Wheat and products", 2511L,          "production", 0,      "FAOSTAT_prod",
    2010L, "BEL-1831-2025", "Wheat and products", 2511L,          "production", 0,      "FAOSTAT_prod",
    1992L, "ETH-1993-2025", "Wheat and products", 2511L,          "production", 0,      "FAOSTAT_prod",
    1993L, "ETH-1993-2025", "Wheat and products", 2511L,          "production", 0,      "FAOSTAT_prod",
    2010L, "HKG-1898-2025", "Wheat and products", 2511L,          "production", 0,      "FAOSTAT_prod",
    2010L, "CHN-1950-2025", "Wheat and products", 2511L,          "production", 0,      "FAOSTAT_prod"
  )
  trade_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,
    1990L, "BEL-1831-2025", 2761L,          "import", 265281, "FishStat_trade",
    2010L, "BEL-1831-2025", 2761L,          "import", 300000, "FishStat_trade",
    1992L, "ETH-1993-2025", 2764L,          "import", 27,     "FishStat_trade",
    1993L, "ETH-1993-2025", 2764L,          "import", 15,     "FishStat_trade",
    2010L, "HKG-1898-2025", 2761L,          "import", 50000,  "FishStat_trade"
  )

  rec <- suppressMessages(whep:::.cbs_trade_recovery_rows(
    cbs_pol,
    trade_pol,
    years = c(1990L, 1992L, 1993L, 2010L)
  ))

  expect_false("area_code" %in% names(rec))
  expect_false(any(rec$polity_code == "BEL-1831-2025" & rec$year == 1990L))
  expect_false(any(rec$polity_code == "ETH-1993-2025" & rec$year == 1992L))
  expect_true(any(rec$polity_code == "BEL-1831-2025" & rec$year == 2010L))
  expect_true(any(rec$polity_code == "ETH-1993-2025" & rec$year == 1993L))
  expect_true(any(rec$polity_code == "HKG-1898-2025" & rec$year == 2010L))
  expect_equal(nrow(rec), 3L)
})

test_that("binding a polity-native off-window recovered row aborts (#884)", {
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~element,     ~value, ~source,
    1990L, "BLX-1850-1999", "Wheat and products", 2511L,          "production", 100,    "FAOSTAT_prod",
    2010L, "BEL-1831-2025", "Wheat and products", 2511L,          "production", 100,    "FAOSTAT_prod"
  )
  off_rec <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~item_cbs,         ~value, ~source,
    1990L, "BEL-1831-2025", 2761L,          "import", "Freshwater Fish", 265281, "FishStat_trade"
  )
  on_rec <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~item_cbs,         ~value, ~source,
    1990L, "BLX-1850-1999", 2761L,          "import", "Freshwater Fish", 12000,  "FAOSTAT_trade",
    2010L, "BEL-1831-2025", 2761L,          "import", "Freshwater Fish", 300000, "FishStat_trade"
  )

  expect_error(
    whep:::.cbs_bind_recovered(cbs_pol, off_rec),
    class = "whep_error_off_window_area_year"
  )
  bound <- suppressMessages(whep:::.cbs_bind_recovered(cbs_pol, on_rec))
  expect_equal(nrow(bound), 4L)
})

test_that(".cbs_trade_union_mismatches detects containment splits and boundaries (#884)", {
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    1990L, "BLX-1850-1999", 2761L,          "import",     20000,
    1999L, "BLX-1850-1999", 2761L,          "import",     25000,
    2000L, "BEL-1831-2025", 2761L,          "import",     26000,
    2010L, "CHN-1950-2025", 2761L,          "import",     50000,
    2010L, "HKG-1898-2025", 2761L,          "import",     10000
  )
  trade_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    1990L, "BEL-1831-2025", 2761L,          "import", 3000,
    1990L, "BEL-1831-2025", 2761L,          "export", 1000,
    1999L, "BEL-1831-2025", 2761L,          "import", 4000,
    2000L, "BEL-1831-2025", 2761L,          "import", 5000,
    2010L, "HKG-1898-2025", 2761L,          "import", 12000,
    2010L, "SGP-1965-2025", 2761L,          "import", 9000
  )

  diag_pol <- whep:::.cbs_trade_union_mismatches(trade_pol, cbs_pol)

  expect_equal(nrow(diag_pol), 2L)
  expect_true(all(diag_pol$member_polity == "BEL-1831-2025"))
  expect_true(all(diag_pol$container_polity == "BLX-1850-1999"))
  expect_setequal(diag_pol$in_half_open, c(TRUE, FALSE))

  ho <- diag_pol[diag_pol$in_half_open, ]
  expect_equal(ho$year_min, 1990L)
  expect_equal(ho$year_max, 1990L)
  expect_equal(ho$n_years, 1L)
  expect_equal(ho$n_rows, 2L)
  expect_equal(ho$import_tonnes, 3000)
  expect_equal(ho$export_tonnes, 1000)
  expect_equal(ho$total_tonnes, 4000)

  bnd <- diag_pol[!diag_pol$in_half_open, ]
  expect_equal(bnd$year_min, 1999L)
  expect_equal(bnd$year_max, 1999L)
  expect_equal(bnd$import_tonnes, 4000)
  expect_equal(bnd$export_tonnes, 0)

  # Same result when trade uses reporting_polity_code (e.g. .read_fishstat_trade)
  trade_rep <- dplyr::rename(trade_pol, reporting_polity_code = "polity_code")
  expect_equal(
    whep:::.cbs_trade_union_mismatches(trade_rep, cbs_pol),
    diag_pol
  )

  # Same result on legacy area_code frames (area 255 in trade vs area 15 in CBS)
  cbs_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    1990L, 15L,        2761L,          "import", 20000,
    1999L, 15L,        2761L,          "import", 25000,
    2000L, 255L,       2761L,          "import", 26000
  )
  trade_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    1990L, 255L,       2761L,          "import", 3000,
    1990L, 255L,       2761L,          "export", 1000,
    1999L, 255L,       2761L,          "import", 4000,
    2000L, 255L,       2761L,          "import", 5000
  )
  expect_equal(
    whep:::.cbs_trade_union_mismatches(trade_leg, cbs_leg),
    diag_pol
  )

  # Clean years and empty inputs return a zero-row typed tibble
  empty_res <- whep:::.cbs_trade_union_mismatches(
    dplyr::filter(trade_pol, .data$year >= 2000L),
    cbs_pol
  )
  expect_equal(nrow(empty_res), 0L)
  expect_equal(
    nrow(whep:::.cbs_trade_union_mismatches(trade_pol[0L, ], cbs_pol)),
    0L
  )
})

test_that(".add_recovered_sources anti-joins existing keys and .extract_source_lookup keeps schema", {
  src <- data.table::data.table(
    year = 2010L,
    polity_code = "ESP-1975-2025",
    item_cbs_code = 2511L,
    element = "import",
    source = "FBS_New",
    fao_flag = "A"
  )
  rec <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~source,        ~fao_flag,
    2010L, "ESP-1975-2025", 2511L,          "import", "FAOSTAT_trade", "I",
    2010L, "ESP-1975-2025", 2513L,          "import", "FAOSTAT_trade", "A",
    2010L, "ESP-1975-2025", 2513L,          "import", "FAOSTAT_trade", "E"
  )
  out <- whep:::.add_recovered_sources(src, rec)
  expect_equal(nrow(out), 2L)
  # Existing key keeps original CBS source; new key deduplicates to first row.
  expect_equal(
    out[item_cbs_code == 2511L]$source,
    "FBS_New"
  )
  expect_equal(
    out[item_cbs_code == 2513L]$fao_flag,
    "A"
  )

  # When every recovered key already exists, returns existing lookup unchanged.
  out_same <- whep:::.add_recovered_sources(src, rec[1L, ])
  expect_equal(nrow(out_same), 1L)
  expect_equal(out_same$source, "FBS_New")

  # .extract_source_lookup does not mutate a tibble caller and drops extra cols.
  cbs_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~source,   ~fao_flag, ~value,
    2010L, "ESP-1975-2025", 2511L,          "import", "FBS_New", "A",       10,
    2010L, "ESP-1975-2025", 2511L,          "import", "FBS_Old", "E",       12
  )
  lk <- whep:::.extract_source_lookup(cbs_tbl)
  expect_false("value" %in% names(lk))
  expect_equal(nrow(lk), 1L)
  expect_equal(lk$source, "FBS_New")
  expect_equal(nrow(cbs_tbl), 2L)
})

test_that(".cbs_bilat_agg_reconciled, .cbs_impute_trade, and recovery preserve parity and access", {
  rec_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~unit,    ~element, ~value,   ~reconcile_residual, ~mirror_conflict, ~method_trade_reconcile,
    2015L, "ESP-1975-2025", "FRA-1958-2025",      2511L,          "tonnes", "export", 10,       0.2,                 FALSE,            "ten_cate",
    2015L, "ESP-1975-2025", "ITA-1946-2025",      2511L,          "tonnes", "export", 20,       0.2,                 TRUE,             "ten_cate",
    2015L, "ESP-1975-2025", "DEU-1990-2025",      2511L,          "tonnes", "export", 30,       0.2,                 FALSE,            "ten_cate",
    2015L, "FRA-1958-2025", "ESP-1975-2025",      2511L,          "tonnes", "import", NA_real_, 0.2,                 FALSE,            "ten_cate"
  ))
  agg <- whep:::.cbs_bilat_agg_reconciled(
    rec_r,
    has_unit = TRUE,
    closure = "discrepancy",
    include_uncertainty = FALSE
  )
  expect_identical(whep::whep_data_access(agg), "restricted")
  summ <- attr(agg, "trade_mirror_summary")
  expect_identical(whep::whep_data_access(summ), "restricted")
  expect_equal(agg$value[agg$polity_code == "ESP-1975-2025"], 60)
  expect_true(is.na(agg$value[agg$polity_code == "FRA-1958-2025"]))
  expect_identical(agg$mirror_conflicts, c(1L, 0L))
  expect_identical(summ$n_flows, 4L)
  expect_identical(summ$n_conflicts, 1L)

  agg_empty <- whep:::.cbs_bilat_agg_reconciled(
    rec_r[0L, ],
    has_unit = TRUE,
    closure = "discrepancy",
    include_uncertainty = FALSE
  )
  expect_equal(nrow(agg_empty), 0L)
  expect_identical(whep::whep_data_access(agg_empty), "restricted")

  # .resolve_polities_by_iso3_year handles empty, NA, and unknown ISO3 cleanly
  empty_pol <- whep:::.resolve_polities_by_iso3_year(character(0L), integer(0L))
  expect_identical(empty_pol$polity_code, character(0L))
  res_pol <- whep:::.resolve_polities_by_iso3_year(
    c("esp", NA_character_, "ZZZ"),
    c(1950L, 1950L, 1950L)
  )
  expect_false(is.na(res_pol$polity_code[[1L]]))
  expect_true(is.na(res_pol$polity_code[[2L]]))
  expect_true(is.na(res_pol$polity_code[[3L]]))

  # .cbs_impute_trade preserves caller DT immutability and restricted access
  cbs_dt <- data.table::data.table(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1975-2025", "ESP-1975-2025"),
    item_cbs = c("Wheat", "Wheat"),
    item_cbs_code = c(2511L, 2511L),
    element = c("production", "food"),
    source = c("FAOSTAT_prod", "FAOSTAT_FBS_New"),
    fao_flag = c("A", "A"),
    value = c(100, 100)
  )
  snap <- serialize(cbs_dt, NULL)
  imp <- whep:::.cbs_impute_trade(cbs_dt, NULL)
  expect_identical(serialize(cbs_dt, NULL), snap)
  imp_r <- whep:::.cbs_impute_trade(
    whep:::.mark_restricted_derived(data.table::copy(cbs_dt)),
    NULL
  )
  expect_identical(whep::whep_data_access(imp_r), "restricted")
})

# -- Boundary alignment, bridge, and bilateral prep helpers --------------------

test_that(".cbs_trade_align_geo, resolve_boundary, and item_bridge enforce contracts", {
  leg_df <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010L, 203L,       2511L,          "import", 50
  )

  expect_null(whep:::.cbs_trade_align_geo(NULL, "polity_code"))
  expect_identical(whep:::.cbs_trade_align_geo(leg_df, "area_code"), leg_df)

  pol_df <- whep:::.cbs_trade_align_geo(leg_df, "polity_code")
  expect_true("polity_code" %in% names(pol_df))
  expect_identical(whep:::.cbs_trade_align_geo(pol_df, "polity_code"), pol_df)

  rep_df <- whep:::.cbs_trade_align_geo(leg_df, "reporting_polity_code")
  expect_true("reporting_polity_code" %in% names(rep_df))
  expect_false(is.na(rep_df$reporting_polity_code))
  expect_identical(whep:::.cbs_trade_align_geo(leg_df, "other_col"), leg_df)

  # Legacy CBS + reporting_polity_code trade resolves onto temporary polity_code.
  tr_rep <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025",        2511L,          "import", 50
  )
  bnd_mix <- whep:::.cbs_trade_resolve_boundary(leg_df, tr_rep, leg_df)
  expect_identical(bnd_mix$geo_col, "polity_code")
  expect_true(bnd_mix$drop_temp_polity)
  expect_true("polity_code" %in% names(bnd_mix$cbs))
  expect_true("polity_code" %in% names(bnd_mix$trade))
  expect_true("polity_code" %in% names(bnd_mix$src_lookup))

  # Legacy CBS with NULL or 0-row trade stays on area_code.
  bnd_null <- whep:::.cbs_trade_resolve_boundary(leg_df, NULL)
  expect_identical(bnd_null$geo_col, "area_code")
  expect_false(bnd_null$drop_temp_polity)
  bnd_empty <- whep:::.cbs_trade_resolve_boundary(leg_df, tr_rep[0L, ])
  expect_identical(bnd_empty$geo_col, "area_code")
  expect_false(bnd_empty$drop_temp_polity)

  # reporting_polity_code-only CBS aligns legacy companion trade and src_lookup.
  rep_only <- dplyr::select(rep_df, -"area_code")
  bnd_rep <- whep:::.cbs_trade_resolve_boundary(rep_only, leg_df, leg_df)
  expect_identical(bnd_rep$geo_col, "reporting_polity_code")
  expect_false(bnd_rep$drop_temp_polity)
  expect_true("reporting_polity_code" %in% names(bnd_rep$trade))
  expect_true("reporting_polity_code" %in% names(bnd_rep$src_lookup))

  # Trade item bridge is a unique non-NA data.table with canonical mappings.
  br <- whep:::.cbs_trade_item_bridge()
  expect_s3_class(br, "data.table")
  expect_identical(names(br), c("item_code_trade", "item_cbs_code"))
  expect_gt(nrow(br), 100L)
  expect_false(anyNA(br$item_cbs_code))
  expect_equal(nrow(br), nrow(unique(br)))
  expect_equal(br[item_code_trade == 15L]$item_cbs_code, 2511)
  expect_equal(br[item_code_trade == 16L]$item_cbs_code, 2511)
  expect_equal(br[item_code_trade == 1057L]$item_cbs_code, 1053)
})

test_that("bilateral prep, partner, collapse, and exact sum cover all branches", {
  # Missing required columns abort cleanly.
  bad_bilat <- tibble::tribble(
    ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~element,
    "ESP-1800-2025", "FRA-1919-2025",      2511L,          "export"
  )
  expect_error(
    whep:::.cbs_bilat_prepare_input(bad_bilat, list()),
    "year.*value|value.*year"
  )

  # Raw item_code_trade with only non-trade elements or unmapped codes -> 0 rows.
  raw_unmapped <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,       ~value,
    2010L, "ESP-1800-2025", "FRA-1919-2025",      15L,              "export_value", 999,
    2010L, "ESP-1800-2025", "FRA-1919-2025",      999999L,          "export",       10
  )
  prep_zero <- whep:::.cbs_bilat_prepare_input(raw_unmapped, list())
  expect_equal(nrow(prep_zero$data), 0L)
  expect_false(prep_zero$has_unit)

  # Raw item_code_trade without unit maps and collapses duplicates onto 2511.
  raw_no_unit <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element, ~value,
    2010L, "ESP-1800-2025", "FRA-1919-2025",      15L,              "export", 40,
    2010L, "ESP-1800-2025", "FRA-1919-2025",      16L,              "export", 15
  )
  prep_nu <- whep:::.cbs_bilat_prepare_input(raw_no_unit, list())
  expect_false(prep_nu$has_unit)
  expect_equal(nrow(prep_nu$data), 1L)
  expect_equal(prep_nu$data$item_cbs_code, 2511)
  expect_equal(prep_nu$data$value, 55)

  # Legacy area_code_p partner resolution keeps NA partners as NA and handles 0 rows.
  leg_p <- tibble::tribble(
    ~year, ~polity_code,    ~area_code_p, ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025", 68L,          2511L,          "export", 30,
    2010L, "ESP-1800-2025", NA_integer_,  2511L,          "export", 10
  )
  res_p <- whep:::.cbs_bilat_ensure_partner(leg_p)
  expect_false(is.na(res_p$partner_polity_code[[1L]]))
  expect_true(is.na(res_p$partner_polity_code[[2L]]))
  res_p0 <- whep:::.cbs_bilat_ensure_partner(leg_p[0L, ])
  expect_identical(res_p0$partner_polity_code, character(0L))

  # Duplicate pair collapsing with `flag`, custom `flag_col`, and flagless tables.
  dup_base <- data.table::data.table(
    year = c(2010L, 2010L),
    item_cbs_code = c(2511L, 2511L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    partner_polity_code = c("FRA-1919-2025", "FRA-1919-2025"),
    element = c("export", "export"),
    value = c(30, 70)
  )
  col_agree <- whep:::.cbs_bilat_collapse_pairs(
    data.table::copy(dup_base)[, flag := c("A", "A")],
    has_unit = FALSE,
    options = list()
  )
  expect_equal(nrow(col_agree), 1L)
  expect_equal(col_agree$value, 100)
  expect_identical(col_agree$flag, "A")

  # Disagreeing flags fold to NA rather than misrepresenting mixed provenance.
  col_mix <- whep:::.cbs_bilat_collapse_pairs(
    data.table::copy(dup_base)[, flag := c("A", "E")],
    has_unit = FALSE,
    options = list()
  )
  expect_equal(col_mix$value, 100)
  expect_true(is.na(col_mix$flag))

  col_custom <- whep:::.cbs_bilat_collapse_pairs(
    data.table::copy(dup_base)[, my_flg := c("A", NA_character_)],
    has_unit = FALSE,
    options = list(flag_col = "my_flg")
  )
  expect_equal(nrow(col_custom), 1L)
  expect_equal(col_custom$value, 100)
  expect_true(is.na(col_custom$my_flg))

  col_none <- whep:::.cbs_bilat_collapse_pairs(
    data.table::copy(dup_base),
    has_unit = FALSE,
    options = list()
  )
  expect_equal(col_none$value, 100)

  # .cbs_reconcile_bilateral_trade respects cif_fob_ratio != 1.0.
  bilat_cif <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~partner_polity_code, ~element, ~value, ~fao_flag,
    2020L, 2511L,          "ESP-1800-2025", "FRA-1919-2025",      "export", 100,    "A",
    2020L, 2511L,          "FRA-1919-2025", "ESP-1800-2025",      "import", 110,    "A"
  )
  rec_cif <- whep:::.cbs_reconcile_bilateral_trade(
    bilat_cif,
    closure = "exact",
    cif_fob_ratio = 1.1
  )
  direct_cif <- whep::reconcile_trade_matrix(
    bilat_cif,
    cif_fob_ratio = 1.1,
    closure = "exact"
  ) |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("year", "polity_code", "item_cbs_code", "element")
    ) |>
    dplyr::arrange(.data$polity_code, .data$element)
  expect_equal(
    dplyr::arrange(rec_cif, .data$polity_code, .data$element)$value,
    direct_cif$value,
    tolerance = 1e-12
  )

  # .cbs_bilat_agg_reconciled on 0-row input with include_uncertainty = TRUE.
  rec0 <- whep:::.mark_restricted_derived(tibble::tibble(
    year = integer(),
    polity_code = character(),
    partner_polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value = numeric(),
    reconcile_residual = numeric(),
    mirror_conflict = logical(),
    method_trade_reconcile = character()
  ))
  agg0 <- whep:::.cbs_bilat_agg_reconciled(
    rec0,
    has_unit = FALSE,
    closure = "discrepancy",
    include_uncertainty = TRUE
  )
  expect_equal(nrow(agg0), 0L)
  expect_identical(whep::whep_data_access(agg0), "restricted")
  expect_identical(attr(agg0, "bilateral_reconciled"), rec0)

  # .cbs_sum_by_gid_exact across group sizes 0 (all-NA), 1, 2, 3 and all-NA vec.
  v <- c(NA_real_, 5, 10, 20, 1, 2, 3, NA_real_)
  gid <- c(1L, 2L, 3L, 3L, 4L, 4L, 4L, 4L)
  expect_equal(
    whep:::.cbs_sum_by_gid_exact(v, gid, 4L, all_na_as_na = FALSE),
    c(0, 5, 30, 6)
  )
  res_na <- whep:::.cbs_sum_by_gid_exact(v, gid, 4L, all_na_as_na = TRUE)
  expect_true(is.na(res_na[[1L]]))
  expect_equal(res_na[2:4], c(5, 30, 6))
  expect_equal(
    whep:::.cbs_sum_by_gid_exact(c(NA_real_, NA_real_), c(1L, 2L), 2L, FALSE),
    c(0, 0)
  )
  expect_true(all(is.na(
    whep:::.cbs_sum_by_gid_exact(c(NA_real_, NA_real_), c(1L, 2L), 2L, TRUE)
  )))
})

test_that(".aggregate_fao_trade_to_cbs and .mass_only_trade cover edge cases and access", {
  # Tibble input: unmapped item dropped, 15+16 summed to 2511, 1000 An + An summed.
  fao_tbl <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~item_code_trade, ~element, ~unit,     ~value, ~fao_flag,
    2010L, "ESP-1800-2025", 15L,              "import", "t",       30,     "A",
    2010L, "ESP-1800-2025", 16L,              "import", "t",       20,     "A",
    2010L, "ESP-1800-2025", 999999L,          "import", "t",       500,    "A",
    2010L, "ESP-1800-2025", 1057L,            "import", "1000 An", 2,      "A",
    2010L, "ESP-1800-2025", 1057L,            "import", "An",      500,    "A"
  ))
  agg <- whep:::.aggregate_fao_trade_to_cbs(fao_tbl)
  expect_s3_class(agg, "data.table")
  expect_identical(whep::whep_data_access(agg), "restricted")
  expect_equal(agg[item_cbs_code == 2511L]$value, 50)
  expect_equal(agg[item_cbs_code == 1053L]$value, 2500)
  expect_identical(agg[item_cbs_code == 1053L]$unit, "An")
  expect_false(999999L %in% agg$item_cbs_code)

  # Duplicate bridge fallback merge() branch matches fast-path values.
  testthat::local_mocked_bindings(
    .cbs_trade_item_bridge = function() {
      data.table::data.table(
        item_code_trade = c(15L, 15L, 16L),
        item_cbs_code = c(2511, 2511, 2511)
      )
    },
    .package = "whep"
  )
  agg_dup_br <- whep:::.aggregate_fao_trade_to_cbs(fao_tbl[1:2, ])
  expect_equal(agg_dup_br[item_cbs_code == 2511L]$value, 80)

  # Restricted reconcile_mirror = TRUE preserves restricted access.
  bilat_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~element, ~value, ~fao_flag,
    2010L, "ESP-1800-2025", "FRA-1919-2025",      2511L,          "export", 100,    "A",
    2010L, "FRA-1919-2025", "ESP-1800-2025",      2511L,          "import", 100,    "A"
  ))
  agg_mir_r <- whep:::.aggregate_fao_trade_to_cbs(
    bilat_r,
    reconcile_mirror = TRUE,
    closure = "exact"
  )
  expect_identical(whep::whep_data_access(agg_mir_r), "restricted")

  # .mass_only_trade collapses "t" + "tonnes", drops non-mass with warning, drops unit.
  mixed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~unit,         ~value, ~source,          ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "import", "t",           40,     "FAOSTAT_trade",  "A",
    2010L, "ESP-1800-2025", 2511L,          "import", "tonnes",      10,     "FishStat_trade", "A",
    2010L, "ESP-1800-2025", 1053L,          "import", "An",          2000,   "FAOSTAT_trade",  "A",
    2010L, "ESP-1800-2025", 1181L,          "import", NA_character_, 5,      "FAOSTAT_trade",  "A"
  )
  expect_identical(whep:::.mass_trade_units(), c("t", "tonnes"))
  expect_warning(
    mass_out <- whep:::.mass_only_trade(mixed, "mixed-test"),
    "not denominated in mass"
  )
  expect_s3_class(mass_out, "data.table")
  expect_false("unit" %in% names(mass_out))
  expect_equal(nrow(mass_out), 1L)
  expect_equal(mass_out$value, 50)
  expect_no_warning(empty_mo <- whep:::.mass_only_trade(mixed[0L, ], "empty"))
  expect_equal(nrow(empty_mo), 0L)
})

# -- Offline mocked readers and historical trade scale screen ------------------

test_that(".read_fao_trade and .read_fishstat_trade transform mocked pins offline", {
  seen <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    .extract_fao = function(alias, years = NULL) {
      seen$alias <- alias
      seen$years <- years
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element, ~unit, ~value, ~fao_flag,
        2010L, "ESP-1800-2025", "Wheat",   15L,            "import", "t",   120,    "A"
      )
    },
    .package = "whep"
  )
  fao_out <- whep:::.read_fao_trade(years = 2010L)
  expect_identical(seen$alias, "faostat-trade-totals")
  expect_identical(seen$years, 2010L)
  expect_s3_class(fao_out, "data.table")
  expect_true(all(c("item_trade", "item_code_trade") %in% names(fao_out)))
  expect_false(any(c("item_cbs", "item_cbs_code") %in% names(fao_out)))
  expect_equal(fao_out$item_code_trade, 15L)

  seen_fs <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    .read_input = function(alias, years = NULL, year_col = NULL) {
      seen_fs$alias <- alias
      seen_fs$years <- years
      seen_fs$year_col <- year_col
      data.table::data.table(
        Year = c(2010L, 2010L),
        `Area Code` = c(203L, 203L),
        `Item Code` = c(2761L, 2761L),
        Element = c("Import quantity", "Export quantity"),
        Value = c(500, 120),
        Unit = c("tonnes", "tonnes")
      )
    },
    .package = "whep"
  )
  fs_out <- whep:::.read_fishstat_trade(years = 2010L)
  expect_identical(seen_fs$alias, "fishstat-trade")
  expect_identical(seen_fs$years, 2010L)
  expect_identical(seen_fs$year_col, "Year")
  expect_setequal(fs_out$element, c("import", "export"))
  expect_equal(fs_out[element == "import"]$value, 500)
  expect_equal(fs_out[element == "export"]$value, 120)
})

test_that(".read_historical_trade scales, drops live animals, orders, and widens for correct", {
  expect_null(whep:::.hist_trade_read_years(NULL, "correct"))
  expect_identical(
    whep:::.hist_trade_read_years(1950L:1952L, "drop"),
    1950L:1952L
  )
  w <- whep:::.hist_trade_neighbour_years()
  expect_identical(
    whep:::.hist_trade_read_years(c(1950L, 1952L), "correct"),
    seq(1950L - w, 1952L + w)
  )

  # .drop_hist_live_animals drops live codes with message, silent otherwise.
  live_dt <- data.table::data.table(
    year = c(1950L, 1951L, 1952L),
    item_cbs = c("Pigs", "Wheat", NA_character_),
    item_cbs_code = c(1049L, 2511L, NA_integer_),
    value = c(10, 20, 30)
  )
  expect_message(
    kept_live <- whep:::.drop_hist_live_animals(live_dt),
    "live-animal"
  )
  expect_equal(nrow(kept_live), 2L)
  expect_no_message(whep:::.drop_hist_live_animals(kept_live))

  # Mock pins with non-mass rows, NA iso3, live animals, and a proven x10 slip.
  seen <- new.env(parent = emptyenv())
  seen$reads <- list()
  exp_pin <- data.table::data.table(
    year = c(1950L, 1951L, 1952L, 1951L, 1951L, 1951L),
    iso3 = c("USA", "USA", "USA", "USA", "USA", NA_character_),
    item_code = c(15L, 15L, 15L, 1034L, 15L, 15L),
    measurement = c(
      "1000 MT",
      "1000 tons",
      "1000 MT",
      "1000 MT",
      "1000 USD",
      "1000 MT"
    ),
    value = c(10, 100, 10, 5, 999, 50)
  )
  imp_pin <- data.table::data.table(
    year = c(1950L, 1951L, 1952L),
    iso3 = c("ESP", "ESP", "ESP"),
    item_code = c(15L, 15L, 15L),
    measurement = c("1000 MT", "1000 MT", "1000 MT"),
    value = c(12, 15, 12)
  )
  testthat::local_mocked_bindings(
    .read_input = function(alias, years = NULL, year_col = NULL) {
      seen$reads[[alias]] <- years
      src <- if (alias == "historical-trade-exports") exp_pin else imp_pin
      if (is.null(years)) {
        return(data.table::copy(src))
      }
      data.table::copy(src[year %in% years])
    },
    .package = "whep"
  )

  world_ref <- data.table::data.table(
    item_code_trade = 15L,
    element = "export",
    world_max = 50000
  )

  # Correct mode reads widened window, divides proven x10 100000 -> 10000, trims to 1951.
  expect_warning(
    out_corr <- suppressMessages(whep:::.read_historical_trade(
      years = 1951L,
      reference = world_ref,
      scale_screen = "correct"
    )),
    class = "whep_hist_trade_scale"
  )
  expect_identical(
    seen$reads[["historical-trade-exports"]],
    seq(1951L - w, 1951L + w)
  )
  expect_equal(unique(out_corr$year), 1951L)
  expect_identical(unique(out_corr$unit), "tonnes")
  expect_false(1049L %in% out_corr$item_cbs_code)
  expect_equal(
    out_corr[element == "export" & item_cbs_code == 2511L]$value,
    10000
  )
  expect_equal(
    out_corr[element == "import" & item_cbs_code == 2511L]$value,
    15000
  )
  expect_true(!is.null(attr(out_corr, "hist_trade_scale_log")))
  expect_identical(
    names(out_corr),
    c(
      "year",
      "area_code",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "element",
      "value",
      "unit"
    )
  )

  # Deterministic row ordering even when pins arrive reversed.
  out_a <- suppressMessages(whep:::.read_historical_trade(
    years = 1950L:1952L,
    scale_screen = "report"
  ))
  exp_pin_rev <- exp_pin[rev(seq_len(nrow(exp_pin)))]
  imp_pin_rev <- imp_pin[rev(seq_len(nrow(imp_pin)))]
  testthat::local_mocked_bindings(
    .read_input = function(alias, years = NULL, year_col = NULL) {
      src <- if (alias == "historical-trade-exports") {
        exp_pin_rev
      } else {
        imp_pin_rev
      }
      data.table::copy(src[year %in% years])
    },
    .package = "whep"
  )
  out_b <- suppressMessages(whep:::.read_historical_trade(
    years = 1950L:1952L,
    scale_screen = "report"
  ))
  expect_identical(out_a, out_b)

  expect_error(
    whep:::.read_historical_trade(scale_screen = "invalid"),
    class = "rlang_error"
  )
})

test_that(".resolve_hist_trade_polities resolves transitions, pre-1961, and immutability", {
  dt <- data.table::data.table(
    iso3c = c("SDN", "SDN", "ETH", "ETH", " esp ", "ESP", "PAK", NA_character_),
    year = c(2011, 2012, 1961, 1995, 1900, 1900, 1920, 1950),
    value = seq_len(8L) * 10
  )
  snap <- data.table::copy(dt)
  out <- whep:::.resolve_hist_trade_polities(dt)
  expect_identical(dt, snap)
  expect_identical(
    names(out),
    c("iso3c", "year", "value", "area", "area_code", "polity_code")
  )
  expect_identical(out$polity_code[[1L]], "SUD-1956-2011")
  expect_identical(out$polity_code[[2L]], "SDN-2011-2025")
  expect_identical(out$polity_code[[3L]], "ETH-1952-1993")
  expect_identical(out$polity_code[[4L]], "ETH-1993-2025")
  # Pre-1961 duplicate queries normalize case/whitespace identically.
  expect_false(is.na(out$polity_code[[5L]]))
  expect_identical(out$polity_code[[5L]], out$polity_code[[6L]])
  # Pre-existence PAK 1920 and NA iso3c stay NA.
  expect_true(is.na(out$polity_code[[7L]]))
  expect_true(is.na(out$area_code[[7L]]))
  expect_true(is.na(out$polity_code[[8L]]))
})

test_that("world/reporter references and .screen_hist_trade_scale cover all branches", {
  # Empty, NULL, and non-mass inputs return typed empty data.tables.
  expect_equal(nrow(whep:::.hist_trade_world_reference(NULL)), 0L)
  expect_equal(nrow(whep:::.hist_trade_reporter_reference(NULL)), 0L)

  non_mass <- data.table::data.table(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_code_trade = 1057L,
    element = "import",
    unit = "An",
    value = 500
  )
  expect_equal(nrow(whep:::.hist_trade_world_reference(non_mass)), 0L)
  expect_equal(nrow(whep:::.hist_trade_reporter_reference(non_mass)), 0L)
  expect_error(
    whep:::.hist_trade_mass_rows(dplyr::select(non_mass, -"unit")),
    "missing"
  )

  # World reference sums across reporters per year, then takes max over years.
  fao_w <- data.table::data.table(
    year = c(2010L, 2010L, 2011L, 2011L, 2011L),
    polity_code = c(
      "ESP-1800-2025",
      "FRA-1919-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "ESP-1800-2025"
    ),
    item_code_trade = c(15L, 15L, 15L, 15L, 15L),
    element = c("export", "export", "export", "export", "export_value"),
    unit = c("t", "tonnes", "t", "t", "1000 US$"),
    value = c(100, 200, 150, 250, 999999)
  )
  w_ref <- whep:::.hist_trade_world_reference(fao_w)
  expect_equal(nrow(w_ref), 1L)
  expect_equal(w_ref$world_max, 400)

  # Reporter reference works on legacy area_code (double year) and returns
  # 0 rows when all polities are unknown.
  fao_leg <- data.table::data.table(
    year = c(2010, 2010, 2015),
    area_code = c(203L, 206L, 277L),
    item_code_trade = c(15L, 15L, 15L),
    element = c("import", "import", "import"),
    unit = c("t", "t", "t"),
    value = c(80, 120, 45)
  )
  r_leg <- whep:::.hist_trade_reporter_reference(fao_leg)
  expect_equal(r_leg[iso3c == "ESP"]$reporter_max, 80)
  expect_equal(r_leg[iso3c == "SDN"]$reporter_max, 120)
  expect_equal(r_leg[iso3c == "SSD"]$reporter_max, 45)

  fao_unk <- data.table::data.table(
    year = 2010L,
    reporting_polity_code = "ZZZ-1900-2025",
    item_code_trade = 15L,
    element = "import",
    unit = "t",
    value = 50
  )
  expect_equal(nrow(whep:::.hist_trade_reporter_reference(fao_unk)), 0L)

  # .screen_hist_trade_scale branches: empty ref, clean, report, drop, abort, correct.
  hist_dt <- data.table::data.table(
    year = c(1950L, 1951L, 1952L, 1951L, 1951L, 1961L),
    iso3c = c("USA", "USA", "USA", "USA", "USA", "USA"),
    item_code_trade = c(15L, 15L, 15L, 831L, 999L, 15L),
    element = c("export", "export", "export", "export", "export", "export"),
    value = c(100, 1000, 100, 5000, 777, 250)
  )
  hist_mir <- data.table::rbindlist(list(
    hist_dt,
    data.table::data.table(
      year = c(1950L, 1951L, 1952L),
      iso3c = c("ESP", "ESP", "ESP"),
      item_code_trade = c(15L, 15L, 15L),
      element = c("import", "import", "import"),
      value = c(120, 150, 120)
    )
  ))
  ref_w <- data.table::data.table(
    item_code_trade = c(15L, 831L),
    element = c("export", "export"),
    world_max = c(500, 1000)
  )
  ref_r <- data.table::data.table(
    iso3c = "USA",
    item_code_trade = 15L,
    element = "export",
    reporter_max = 200
  )

  expect_warning(
    unscreened <- whep:::.screen_hist_trade_scale(hist_dt, ref_w[0L], "report"),
    "no FAOSTAT world reference"
  )
  expect_equal(nrow(unscreened), nrow(hist_dt))

  # Clean rows emit no warning even when 1961 row exceeds reporter_max.
  clean_dt <- hist_dt[year %in% c(1950L, 1961L)]
  expect_no_warning(
    clean_out <- whep:::.screen_hist_trade_scale(
      clean_dt,
      ref_w,
      "report",
      reporter_reference = ref_r
    )
  )
  expect_equal(nrow(clean_out), 2L)
  expect_false(any(c("world_max", "reporter_max") %in% names(clean_out)))

  # Report keeps all rows and warns on both reporter (< 1961) and world classes.
  expect_warning(
    expect_warning(
      rep_out <- whep:::.screen_hist_trade_scale(
        hist_dt,
        ref_w,
        "report",
        reporter_reference = ref_r
      ),
      class = "whep_hist_trade_reporter_scale"
    ),
    class = "whep_hist_trade_scale"
  )
  expect_equal(nrow(rep_out), nrow(hist_dt))

  # Drop removes only value > world_max rows (keeps NA world_max item 999).
  expect_warning(
    drop_out <- whep:::.screen_hist_trade_scale(hist_dt, ref_w, "drop"),
    class = "whep_hist_trade_scale"
  )
  expect_equal(nrow(drop_out), nrow(hist_dt) - 2L)
  expect_true(999L %in% drop_out$item_code_trade)
  expect_false(831L %in% drop_out$item_code_trade)

  # Abort emits reporter warning BEFORE aborting on world class.
  expect_warning(
    expect_error(
      whep:::.screen_hist_trade_scale(
        hist_dt,
        ref_w,
        "abort",
        reporter_reference = ref_r
      ),
      class = "whep_hist_trade_scale"
    ),
    class = "whep_hist_trade_reporter_scale"
  )

  # Correct divides proven x10 row (1000 -> 100), drops not_mass 831, trims keep_years.
  expect_warning(
    corr_out <- suppressMessages(whep:::.screen_hist_trade_scale(
      hist_mir,
      ref_w,
      "correct",
      keep_years = 1951L
    )),
    class = "whep_hist_trade_scale"
  )
  expect_equal(
    corr_out[iso3c == "USA" & item_code_trade == 15L]$value,
    100
  )
  expect_false(831L %in% corr_out$item_code_trade)
  expect_true(999L %in% corr_out$item_code_trade)
  expect_equal(unique(corr_out$year), 1951L)
  expect_error(
    whep:::.screen_hist_trade_scale(hist_dt, ref_w, "bogus"),
    class = "rlang_error"
  )
})

# -- Recovery, provenance, off-window, union-mismatch, and Tier-2 edge cases ---

test_that("recovery helpers handle empty, zero, export-only, labels, and restricted access", {
  cbs_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~value, ~source,        ~unit,
    2010L, "SGP-1965-2025", "Wheat",   2511L,          "production", 0,      "FAOSTAT_prod", "tonnes"
  ))
  tr_empty <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value = numeric(),
    source = character(),
    fao_flag = character()
  )

  # Empty and NULL trade return 0-row typed schema with restricted provenance.
  rec_null <- whep:::.cbs_trade_recovery_rows(cbs_r, NULL, years = 2010L)
  rec_emp <- whep:::.cbs_trade_recovery_rows(cbs_r, tr_empty, years = 2010L)
  expect_equal(nrow(rec_null), 0L)
  expect_identical(rec_null, rec_emp)
  expect_identical(whep::whep_data_access(rec_null), "restricted")

  # Zero-valued or live-animal-only or out-of-year trade produces 0 rows.
  tr_zero <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,
    2010L, "SGP-1965-2025", 2807L,          "import", 0,      "FAOSTAT_trade",
    2010L, "SGP-1965-2025", 1049L,          "import", 500,    "FAOSTAT_trade",
    2015L, "SGP-1965-2025", 2807L,          "import", 500,    "FAOSTAT_trade"
  )
  rec_z <- whep:::.cbs_trade_recovery_rows(cbs_r, tr_zero, years = 2010L)
  expect_equal(nrow(rec_z), 0L)
  expect_identical(whep::whep_data_access(rec_z), "restricted")

  # Export-only Meat Meal (2112): kept by byproduct_residual, dropped by pass_through/net_import.
  tr_exp_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,
    2010L, "SGP-1965-2025", 2112L,          "export", 400,    "FAOSTAT_trade"
  )
  rec_byp <- suppressMessages(whep:::.cbs_trade_recovery_rows(
    cbs_r,
    tr_exp_only,
    years = 2010L,
    method = "byproduct_residual"
  ))
  expect_equal(nrow(rec_byp), 1L)
  expect_equal(rec_byp$value, 400)
  expect_identical(whep::whep_data_access(rec_byp), "restricted")
  expect_equal(
    nrow(whep:::.cbs_trade_recovery_rows(
      cbs_r,
      tr_exp_only,
      years = 2010L,
      method = "pass_through"
    )),
    0L
  )
  expect_equal(
    nrow(whep:::.cbs_trade_recovery_rows(
      cbs_r,
      tr_exp_only,
      years = 2010L,
      method = "net_import"
    )),
    0L
  )

  # .capped_source_label handles NA, single, and composite sources.
  expect_identical(
    whep:::.capped_source_label(c(
      NA_character_,
      "FishStat_trade",
      "FAOSTAT_trade + FishStat_trade"
    )),
    c(
      "trade_capped_at_import",
      "FishStat_trade_capped_at_import",
      "FAOSTAT_trade_capped_at_import + FishStat_trade_capped_at_import"
    )
  )

  # .cbs_recovery_provenance handles 0 rows, unlabelled trade, and duplicate keys.
  p0 <- whep:::.cbs_recovery_provenance(
    data.table::data.table(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      element = character(),
      value = numeric()
    ),
    tr_exp_only
  )
  expect_equal(nrow(p0), 0L)
  expect_true(all(c("source", "fao_flag") %in% names(p0)))

  unlab_tr <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "SGP-1965-2025", 2656L,          "import", 100,
    2010L, "SGP-1965-2025", 2656L,          "export", 500
  )
  unlab_rows <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "SGP-1965-2025", 2656L,          "import", 100,
    2010L, "SGP-1965-2025", 2656L,          "export", 100
  )
  prov_u <- whep:::.cbs_recovery_provenance(unlab_rows, unlab_tr)
  expect_true(is.na(prov_u$source[[1L]]))
  expect_identical(prov_u$source[[2L]], "trade_capped_at_import")
  expect_true(all(is.na(prov_u$fao_flag)))

  expect_error(
    whep:::.cbs_recovery_provenance(
      unlab_rows[1L, ],
      dplyr::bind_rows(unlab_tr[1L, ], unlab_tr[1L, ])
    ),
    "not unique"
  )

  # .cbs_bind_recovered handles 0-row recovered and completes absent CBS columns.
  expect_message(
    unch <- whep:::.cbs_bind_recovered(cbs_r, rec_emp),
    "No trade-only"
  )
  expect_identical(unch, cbs_r)
  expect_message(
    expect_message(
      bound_u <- whep:::.cbs_bind_recovered(cbs_r, rec_byp),
      "Recovered 1 trade-only CBS row"
    ),
    "unit"
  )
  expect_equal(nrow(bound_u), 2L)
  expect_true(is.na(bound_u$unit[[2L]]))

  # .add_recovered_sources handles 0-row recovered cleanly.
  sl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~source,
    2010L, "SGP-1965-2025", 2511L,          "production", "FAOSTAT_prod"
  )
  expect_identical(whep:::.add_recovered_sources(sl, rec_emp), sl)

  # .live_animal_cbs_codes default and custom table.
  live_def <- whep:::.live_animal_cbs_codes()
  expect_true(all(c(1049, 1053, 1096) %in% live_def))
  expect_false(2511 %in% live_def)
  custom_items <- tibble::tribble(
    ~item_cbs_code, ~item_type,
    1L,             "livestock",
    2L,             "livestock_draft",
    3L,             "crop"
  )
  expect_identical(whep:::.live_animal_cbs_codes(custom_items), c(1L, 2L))
})

test_that("off-window helpers and union mismatches cover edge cases and provenance", {
  expect_null(whep:::.cbs_off_window_frame(NULL))
  no_geo <- tibble::tibble(year = 2010L, value = 1)
  expect_identical(whep:::.cbs_off_window_frame(no_geo), no_geo)

  # Legacy area_code data.table and polity_code tibble off-window filtering.
  tr_off_leg <- data.table::data.table(
    year = c(1990L, 2010L),
    area_code = c(255L, 255L),
    item_cbs_code = c(2761L, 2761L),
    element = c("import", "import"),
    value = c(1000, 2000)
  )
  expect_message(
    kept_leg <- whep:::.drop_off_window_trade(tr_off_leg),
    "Not recovering 1 trade row"
  )
  expect_equal(nrow(kept_leg), 1L)
  expect_equal(kept_leg$year, 2010L)

  tr_off_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    1990L, "BEL-1831-2025", 2761L,          "import", 1000,
    2010L, "BEL-1831-2025", 2761L,          "import", 2000
  )
  expect_message(
    kept_pol <- whep:::.drop_off_window_trade(tr_off_pol),
    "Not recovering 1 trade row"
  )
  expect_equal(nrow(kept_pol), 1L)
  expect_equal(kept_pol$year, 2010L)

  # Union mismatches: multi-year rollup, non-trade ignored, restricted provenance.
  cbs_u <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    1990L, "BLX-1850-1999", 2761L,          "import", 20000,
    1991L, "BLX-1850-1999", 2761L,          "import", 21000
  ))
  tr_u <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    1990L, "BEL-1831-2025", 2761L,          "import",     1000,
    1991L, "BEL-1831-2025", 2761L,          "export",     500,
    1991L, "BEL-1831-2025", 2761L,          "production", 99999,
    1990L, "LUX-1839-2025", 2761L,          "import",     3000
  )
  um <- whep:::.cbs_trade_union_mismatches(tr_u, cbs_u)
  expect_identical(whep::whep_data_access(um), "restricted")
  expect_equal(nrow(um), 2L)
  # Sorted descending by total_tonnes: LUX (3000) before BEL (1500).
  expect_identical(um$member_polity, c("LUX-1839-2025", "BEL-1831-2025"))
  bel <- dplyr::filter(um, .data$member_polity == "BEL-1831-2025")
  expect_equal(c(bel$year_min, bel$year_max, bel$n_years), c(1990L, 1991L, 2L))
  expect_equal(
    c(bel$import_tonnes, bel$export_tonnes, bel$total_tonnes),
    c(1000, 500, 1500)
  )

  # Edge guards return 0-row typed tibble cleanly.
  expect_equal(nrow(whep:::.cbs_trade_union_mismatches(tr_u, NULL)), 0L)
  expect_equal(nrow(whep:::.cbs_trade_union_mismatches(tr_u, cbs_u, NULL)), 0L)
  expect_equal(
    nrow(whep:::.cbs_trade_union_mismatches(
      dplyr::select(tr_u, -"element"),
      cbs_u
    )),
    0L
  )
  expect_equal(
    nrow(whep:::.cbs_trade_union_mismatches(
      dplyr::select(tr_u, -"year"),
      cbs_u
    )),
    0L
  )
})

test_that("tier-1/tier-2 export residuals, sugar beet exclusion, and supply re-estimation stay exact", {
  # Direct truth table for .fill_tier1_trade and .is_trade_zero_conflict.
  cbs_v <- c(NA_real_, 0, 0, 0, 20, NA_real_)
  tr_v <- c(50, 50, 0, NA_real_, 50, NA_real_)
  expect_identical(
    whep:::.is_trade_zero_conflict(cbs_v, tr_v),
    c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )
  expect_equal(
    whep:::.fill_tier1_trade(cbs_v, tr_v, "prefer_record"),
    c(50, 50, 0, 0, 20, NA_real_)
  )
  expect_equal(
    whep:::.fill_tier1_trade(cbs_v, tr_v, "keep"),
    c(50, 0, 0, 0, 20, NA_real_)
  )

  # Tier-2 export residual (prod > ds), sugar beet 2537 exclusion, Tier-1 export zero hit,
  # extra trade elements, integer values, and missing production with stock_variation.
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,    ~item_cbs_code, ~element,          ~value,
    2010L, "ESP-1800-2025", "Wheat",      2511L,          "production",      200L,
    2010L, "ESP-1800-2025", "Wheat",      2511L,          "food",            120L,
    2010L, "ESP-1800-2025", "Wheat",      2511L,          "export",          0L,
    2010L, "ESP-1800-2025", "Barley",     2513L,          "production",      180L,
    2010L, "ESP-1800-2025", "Barley",     2513L,          "food",            110L,
    2010L, "ESP-1800-2025", "Sugar beet", 2537L,          "production",      150L,
    2010L, "ESP-1800-2025", "Sugar beet", 2537L,          "food",            100L,
    2010L, "ESP-1800-2025", "Maize",      2514L,          "food",            90L,
    2010L, "ESP-1800-2025", "Maize",      2514L,          "stock_variation", -15L,
    2010L, "ESP-1800-2025", "Maize",      2514L,          "export",          25L,
    2010L, "ESP-1800-2025", "Maize",      2514L,          "import",          10L
  )
  trade_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,             ~value,
    2010L, "ESP-1800-2025", 2511L,          "export",             45L,
    2010L, "ESP-1800-2025", 2511L,          "reconcile_residual", 5L,
    2010L, "ARM-1991-2025", 2513L,          "export",             10L,
    2010L, "ARM-1991-2025", 2537L,          "export",             10L
  ))
  sl_extra <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~source,        ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "production", "FAOSTAT_prod", "A",
    2010L, "ESP-1800-2025", 2511L,          "losses",     "FAOSTAT_FBS",  "I",
    2010L, "ZZZ-1900-2025", 2511L,          "production", "FAOSTAT_prod", "A"
  )

  expect_message(
    out <- whep:::.cbs_impute_trade(
      cbs,
      trade_r,
      src_lookup = sl_extra,
      trade_zero = "prefer_record"
    ),
    "1 key, 45 tonnes"
  )
  expect_identical(whep::whep_data_access(out), "restricted")

  # Tier-1 export zero replaced by 45 (sourceless trade -> NA source/flag).
  w_exp <- .cbs_trade_elem(out, 2511L, "export")
  expect_equal(w_exp$value, 45)
  expect_true(is.na(w_exp$source))
  expect_true(is.na(w_exp$fao_flag))

  # Tier-2 export residual fires for barley (prod 180 - ds 110 = 70).
  b_exp <- .cbs_trade_elem(out, 2513L, "export")
  expect_equal(b_exp$value, 70)
  expect_identical(b_exp$source, "trade_balance_residual")
  expect_true(is.na(b_exp$fao_flag))

  # Sugar beet 2537 is excluded from Tier-2 export residual -> 0 default.
  sb_exp <- .cbs_trade_elem(out, 2537L, "export")
  expect_equal(sb_exp$value, 0)
  expect_identical(sb_exp$source, "trade_default_zero")

  # Maize missing production imputed as ds (90) - imp (10) + exp (25) + sv (-15) = 90.
  expect_equal(.cbs_trade_elem(out, 2514L, "production")$value, 90)
  expect_equal(.cbs_trade_elem(out, 2514L, "stock_variation")$value, -15)

  # Supply-use conservation identity holds on every item.
  wide <- out |>
    dplyr::select("year", "polity_code", "item_cbs_code", "element", "value") |>
    tidyr::pivot_wider(names_from = "element", values_from = "value")
  expect_equal(
    wide$production + wide$import - wide$export - wide$stock_variation,
    wide$domestic_supply
  )

  # Under trade_zero = "keep", wheat export zero survives.
  out_keep <- suppressMessages(whep:::.cbs_impute_trade(
    cbs,
    trade_r,
    trade_zero = "keep"
  ))
  expect_equal(.cbs_trade_elem(out_keep, 2511L, "export")$value, 0)

  # Exact mirror closure inside .cbs_impute_trade leaves 0 residual rows.
  bilat_ex <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~partner_polity_code, ~element, ~value, ~fao_flag,
    2010L, 2511L,          "ESP-1800-2025", "FRA-1919-2025",      "export", 40,     "A",
    2010L, 2511L,          "FRA-1919-2025", "ESP-1800-2025",      "import", 60,     "E"
  )
  out_ex <- whep:::.cbs_impute_trade(
    cbs[1:2, ],
    bilat_ex,
    reconcile_mirror = TRUE,
    mirror_closure = "exact"
  )
  expect_equal(nrow(attr(out_ex, "trade_mirror_residuals")), 0L)
  expect_identical(attr(out_ex, "trade_mirror_summary")$closure, "exact")

  expect_error(
    whep:::.cbs_impute_trade(cbs, NULL, trade_zero = "invalid"),
    class = "rlang_error"
  )

  # .reestimate_domestic_supply covers all 5 cascade tiers and tibble path.
  re_tbl <- tibble::tribble(
    ~domestic_supply, ~production, ~import, ~export, ~stock_variation, ~food, ~feed, ~seed, ~other_uses, ~processing, ~processing_primary,
    100,              NA_real_,    10,      5,       2,                60,    30,    5,     5,           0,           0,
    0,                50,          0,       0,       0,                40,    0,     0,     0,           0,           0,
    0,                30,          20,      10,      0,                0,     0,     0,     0,           0,           0,
    0,                10,          0,       15,      -25,              0,     0,     0,     0,           0,           0,
    0,                NA_real_,    50,      10,      0,                0,     0,     0,     0,           0,           0
  )
  re_out <- whep:::.reestimate_domestic_supply(re_tbl)
  expect_equal(re_out$domestic_supply, c(100, 40, 40, 20, 40))
  # Row 5: ds_old (0) - imp (50) + exp (10) + sv (0) = -40 -> clamped to 0.
  expect_equal(re_out$production, c(97, 50, 30, 10, 0))
  expect_equal(
    re_out$production + re_out$import - re_out$export - re_out$stock_variation,
    re_out$domestic_supply
  )
})

# -- Mechanical bug regressions (cbs_trade) ------------------------------------

test_that(".drop_off_window_trade handles legacy area_code tibbles and access", {
  tr_tbl <- tibble::tribble(
    ~year, ~area_code,  ~item_cbs_code, ~element, ~value,
    1990L, 255L,        2761L,          "import", 1000,
    2010L, 255L,        2761L,          "import", 2000,
    1990L, NA_integer_, 2761L,          "import", 50
  )
  expect_message(
    kept_tbl <- whep:::.drop_off_window_trade(tr_tbl),
    "Not recovering 1 trade row"
  )
  expect_s3_class(kept_tbl, "tbl_df")
  expect_false(data.table::is.data.table(kept_tbl))
  expect_equal(nrow(kept_tbl), 2L)
  expect_equal(kept_tbl$value, c(2000, 50))

  # Double-typed legacy keys match integer reporting windows cleanly.
  tr_dbl <- dplyr::mutate(
    tr_tbl[1:2, ],
    year = as.double(.data$year),
    area_code = as.double(.data$area_code)
  )
  kept_dbl <- suppressMessages(whep:::.drop_off_window_trade(tr_dbl))
  expect_s3_class(kept_dbl, "tbl_df")
  expect_identical(typeof(kept_dbl$year), "double")
  expect_identical(typeof(kept_dbl$area_code), "double")
  expect_equal(kept_dbl$year, 2010)

  # Restricted legacy tibble and data.table keep access without mutating caller.
  tr_tbl_r <- whep:::.mark_restricted_derived(tr_tbl[1:2, ])
  kept_tbl_r <- suppressMessages(whep:::.drop_off_window_trade(tr_tbl_r))
  expect_s3_class(kept_tbl_r, "tbl_df")
  expect_identical(whep::whep_data_access(kept_tbl_r), "restricted")

  tr_dt_r <- whep:::.mark_restricted_derived(
    data.table::as.data.table(tr_tbl[1:2, ])
  )
  snap_dt <- serialize(tr_dt_r, NULL)
  kept_dt_r <- suppressMessages(whep:::.drop_off_window_trade(tr_dt_r))
  expect_s3_class(kept_dt_r, "data.table")
  expect_equal(nrow(kept_dt_r), 1L)
  expect_identical(whep::whep_data_access(kept_dt_r), "restricted")
  expect_identical(serialize(tr_dt_r, NULL), snap_dt)
})

test_that(".cbs_trade_recovery_rows method = 'none' returns empty schema and access", {
  cbs_p <- tibble::tribble(
    ~year, ~area,       ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~value, ~source,
    2010L, "Singapore", "SGP-1965-2025", "Wheat",   2511L,          "production", 0,      "FAOSTAT_prod"
  )
  cbs_r <- whep:::.mark_restricted_derived(cbs_p)
  tr_p <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,
    2010L, "SGP-1965-2025", 2807L,          "import", 300,    "FAOSTAT_trade",
    2010L, "SGP-1965-2025", 2656L,          "import", 100,    "FAOSTAT_trade",
    2010L, "SGP-1965-2025", 2656L,          "export", 500,    "FAOSTAT_trade",
    2010L, "SGP-1965-2025", 2112L,          "export", 400,    "FAOSTAT_trade"
  )
  tr_r <- whep:::.mark_restricted_derived(tr_p)

  expect_no_message(
    rec_none <- whep:::.cbs_trade_recovery_rows(
      cbs_r,
      tr_p,
      years = 2010L,
      method = "none"
    )
  )
  rec_ref <- whep:::.cbs_trade_recovery_rows(cbs_r, NULL, years = 2010L)
  expect_equal(nrow(rec_none), 0L)
  expect_identical(rec_none, rec_ref)
  expect_identical(whep::whep_data_access(rec_none), "restricted")

  # Trade-side restricted provenance also propagates under method = "none".
  rec_tr_r <- whep:::.cbs_trade_recovery_rows(
    cbs_p,
    tr_r,
    years = 2010L,
    method = "none"
  )
  expect_equal(nrow(rec_tr_r), 0L)
  expect_identical(whep::whep_data_access(rec_tr_r), "restricted")

  # Mixed legacy CBS + polity trade keeps legacy area_code empty schema.
  cbs_leg <- dplyr::mutate(cbs_p, area_code = 200L) |>
    dplyr::select(-"polity_code")
  rec_leg <- whep:::.cbs_trade_recovery_rows(
    cbs_leg,
    tr_p,
    years = 2010L,
    method = "none"
  )
  expect_equal(nrow(rec_leg), 0L)
  expect_true("area_code" %in% names(rec_leg))
  expect_false("polity_code" %in% names(rec_leg))

  # Direct .cbs_recovery_net_exports(..., "none") drops all candidates quietly.
  cands <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs, ~import, ~export,
    2010L, "SGP-1965-2025", 2807L,          "Rice",    300,     0,
    2010L, "SGP-1965-2025", 2112L,          "Meat",    0,       400
  )
  expect_no_message(
    dropped <- whep:::.cbs_recovery_net_exports(cands, "none")
  )
  expect_equal(nrow(dropped), 0L)
  expect_identical(names(dropped), names(cands))
})

test_that(".mass_only_trade carries restricted provenance without mutating caller DT", {
  tr_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~unit,    ~value, ~source,
    2010L, "ESP-1800-2025", 2511L,          "import", "t",      40,     "FAOSTAT_trade",
    2010L, "ESP-1800-2025", 2511L,          "import", "tonnes", 10,     "FishStat_trade",
    2010L, "ESP-1800-2025", 1053L,          "import", "An",     500,    "FAOSTAT_trade"
  ))
  expect_warning(
    out_tbl <- whep:::.mass_only_trade(tr_r, "restricted-test"),
    "not denominated in mass"
  )
  expect_s3_class(out_tbl, "data.table")
  expect_equal(out_tbl$value, 50)
  expect_identical(whep::whep_data_access(out_tbl), "restricted")

  # Caller data.table is never mutated in place.
  tr_dt <- whep:::.mark_restricted_derived(
    data.table::as.data.table(tr_r[1:2, ])
  )
  snap_dt <- serialize(tr_dt, NULL)
  out_dt <- whep:::.mass_only_trade(tr_dt, "restricted-dt")
  expect_identical(whep::whep_data_access(out_dt), "restricted")
  expect_identical(serialize(tr_dt, NULL), snap_dt)

  # 0-row restricted input preserves restricted provenance.
  out_empty <- whep:::.mass_only_trade(tr_r[0L, ], "restricted-empty")
  expect_equal(nrow(out_empty), 0L)
  expect_identical(whep::whep_data_access(out_empty), "restricted")
})

test_that(".cbs_reconcile_bilateral_trade carries restricted access on 0-row returns", {
  bilat_empty_r <- whep:::.mark_restricted_derived(tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    polity_code = character(),
    partner_polity_code = character(),
    element = character(),
    value = numeric(),
    unit = character()
  ))
  out0 <- whep:::.cbs_reconcile_bilateral_trade(bilat_empty_r)
  expect_equal(nrow(out0), 0L)
  expect_identical(whep::whep_data_access(out0), "restricted")
  expect_identical(
    whep::whep_data_access(attr(out0, "trade_mirror_summary")),
    "restricted"
  )

  # Non-empty restricted input that filters down to 0 rows during prep.
  bilat_filt_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_code_trade, ~element,       ~value,
    2010L, "ESP-1800-2025", "FRA-1919-2025",      15L,              "export_value", 999,
    2010L, "ESP-1800-2025", "FRA-1919-2025",      999999L,          "export",       10
  ))
  out_filt <- whep:::.cbs_reconcile_bilateral_trade(bilat_filt_r)
  expect_equal(nrow(out_filt), 0L)
  expect_identical(whep::whep_data_access(out_filt), "restricted")
  expect_identical(
    whep::whep_data_access(attr(out_filt, "trade_mirror_summary")),
    "restricted"
  )

  # .cbs_bilat_agg_reconciled empty path also marks trade_mirror_summary.
  rec0_r <- whep:::.mark_restricted_derived(tibble::tibble(
    year = integer(),
    polity_code = character(),
    partner_polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value = numeric(),
    reconcile_residual = numeric(),
    mirror_conflict = logical(),
    method_trade_reconcile = character()
  ))
  agg0 <- whep:::.cbs_bilat_agg_reconciled(
    rec0_r,
    has_unit = FALSE,
    closure = "discrepancy",
    include_uncertainty = FALSE
  )
  expect_identical(
    whep::whep_data_access(attr(agg0, "trade_mirror_summary")),
    "restricted"
  )
})

test_that(".cbs_impute_trade carries restricted provenance on 0-row CBS early return", {
  cbs_empty <- .cbs_trade_fixture()[0L, ]
  cbs_empty_r <- whep:::.mark_restricted_derived(cbs_empty)
  tr_pub <- .cbs_trade_polity_record()
  tr_r <- whep:::.mark_restricted_derived(tr_pub)

  out_cbs_r <- whep:::.cbs_impute_trade(cbs_empty_r, tr_pub)
  expect_equal(nrow(out_cbs_r), 0L)
  expect_identical(whep::whep_data_access(out_cbs_r), "restricted")

  out_tr_r <- whep:::.cbs_impute_trade(cbs_empty, tr_r)
  expect_equal(nrow(out_tr_r), 0L)
  expect_identical(whep::whep_data_access(out_tr_r), "restricted")

  out_null_r <- whep:::.cbs_impute_trade(cbs_empty_r, NULL)
  expect_equal(nrow(out_null_r), 0L)
  expect_identical(whep::whep_data_access(out_null_r), "restricted")

  out_pub <- whep:::.cbs_impute_trade(cbs_empty, tr_pub)
  expect_identical(whep::whep_data_access(out_pub), "unknown")
})

test_that(".cbs_trade_union_mismatches carries restricted access on early 0-row returns", {
  cbs_pub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "BEL-1831-2025", 2761L,          "import", 20000
  )
  cbs_r <- whep:::.mark_restricted_derived(cbs_pub)
  tr_clean <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "BEL-1831-2025", 2761L,          "import", 3000
  )
  tr_r <- whep:::.mark_restricted_derived(tr_clean)

  # Early returns: NULL/empty input, missing cols, non-trade, no orphans,
  # outside containment window, and container absent from CBS.
  tr_non_trade <- dplyr::mutate(tr_clean, element = "production")
  tr_no_year <- dplyr::select(tr_clean, -"year")
  tr_no_elem <- dplyr::select(tr_clean, -"element")
  tr_out_span <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "LUX-1839-2025", 2761L,          "import", 100
  )
  tr_no_cont <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    1990L, "BEL-1831-2025", 2761L,          "import", 100
  )
  cases <- list(
    whep:::.cbs_trade_union_mismatches(NULL, cbs_r),
    whep:::.cbs_trade_union_mismatches(tr_r, NULL),
    whep:::.cbs_trade_union_mismatches(tr_r, cbs_pub, NULL),
    whep:::.cbs_trade_union_mismatches(tr_no_elem, cbs_r),
    whep:::.cbs_trade_union_mismatches(tr_no_year, cbs_r),
    whep:::.cbs_trade_union_mismatches(tr_non_trade, cbs_r),
    whep:::.cbs_trade_union_mismatches(tr_clean, cbs_r),
    whep:::.cbs_trade_union_mismatches(tr_r, cbs_pub),
    whep:::.cbs_trade_union_mismatches(tr_out_span, cbs_r),
    whep:::.cbs_trade_union_mismatches(tr_no_cont, cbs_r)
  )
  for (res in cases) {
    expect_equal(nrow(res), 0L)
    expect_identical(whep::whep_data_access(res), "restricted")
  }
  expect_identical(
    whep::whep_data_access(
      whep:::.cbs_trade_union_mismatches(tr_clean, cbs_pub)
    ),
    "unknown"
  )
})

test_that(".read_fishstat_trade drops non-quantity elements instead of mapping to export", {
  mock_fs <- data.table::data.table(
    Year = rep(2010L, 6L),
    `Area Code` = rep(203L, 6L),
    `Item Code` = rep(2761L, 6L),
    Element = c(
      "Import quantity",
      "Export quantity",
      "Export value",
      "Import value",
      "Re-exports",
      NA_character_
    ),
    Value = c(500, 120, 999999, 888888, 50, 777),
    Unit = c("tonnes", "tonnes", "1000 USD", "1000 USD", "tonnes", "tonnes")
  )
  testthat::local_mocked_bindings(
    .read_input = function(alias, years = NULL, year_col = NULL) {
      data.table::copy(mock_fs)
    },
    .package = "whep"
  )
  fs_out <- whep:::.read_fishstat_trade(years = 2010L)
  expect_equal(nrow(fs_out), 2L)
  expect_setequal(fs_out$element, c("import", "export"))
  expect_equal(fs_out[element == "import"]$value, 500)
  expect_equal(fs_out[element == "export"]$value, 120)
  expect_true(all(fs_out$unit == "tonnes"))
})
