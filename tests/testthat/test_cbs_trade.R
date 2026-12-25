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
