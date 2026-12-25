# Offline tests for CBS phantom-production diagnostics (whep#1623).

testthat::test_that(".classify_cbs_prod_items separates primary crops from CBS-only items", {
  cls <- whep:::.classify_cbs_prod_items()

  testthat::expect_false(anyDuplicated(cls$item_cbs_code) > 0L)

  class_of <- function(code) {
    cls$item_class[cls$item_cbs_code == code]
  }

  # Primary crops (fruits, nuts, olives, tomatoes, cereals)
  testthat::expect_equal(class_of(2551L), "primary_crop")
  testthat::expect_equal(class_of(2618L), "primary_crop")
  testthat::expect_equal(class_of(2563L), "primary_crop")
  testthat::expect_equal(class_of(2612L), "primary_crop")
  testthat::expect_equal(class_of(2601L), "primary_crop")
  testthat::expect_equal(class_of(2616L), "primary_crop")
  testthat::expect_equal(class_of(2511L), "primary_crop")

  # Legitimate CBS-only categories
  testthat::expect_equal(class_of(2761L), "fish_aquatic")
  testthat::expect_equal(class_of(2763L), "fish_aquatic")
  testthat::expect_equal(class_of(2542L), "processed_cbs")
  testthat::expect_equal(class_of(2656L), "processed_cbs")
  testthat::expect_equal(class_of(2571L), "processed_cbs")
  testthat::expect_equal(class_of(2590L), "processed_cbs")
  testthat::expect_equal(class_of(2899L), "other_cbs")

  # Primary livestock items
  testthat::expect_equal(class_of(2731L), "primary_livestock")
  testthat::expect_equal(class_of(2848L), "primary_livestock")
  testthat::expect_equal(class_of(2744L), "primary_livestock")
  testthat::expect_equal(class_of(2112L), "primary_livestock")
})

testthat::test_that(".diagnose_cbs_phantom_prod flags zero-primary crops and classifies mechanisms", {
  cbs <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~element,              ~value,   ~source,                   ~fao_flag,
    # 1. Valid producer (must NOT be flagged)
    2010L, "ESP-1800-2025",        2551L,          "production",          250000,   "FAOSTAT_prod",            "A",
    2010L, "ESP-1800-2025",        2551L,          "domestic_supply",     250000,   "FAOSTAT_FBS_New",         "I",
    # 2. Scaled FBS_Old residual via prod_calc (missing from primary)
    2009L, "LTU-1991-2025",        2618L,          "production",          5809.1,   NA_character_,             NA_character_,
    2009L, "LTU-1991-2025",        2618L,          "import",              9000.1,   "FAOSTAT_FBS_Old_scaled",  "S",
    2009L, "LTU-1991-2025",        2618L,          "export",              6000.4,   "FAOSTAT_FBS_Old_scaled",  "S",
    2009L, "LTU-1991-2025",        2618L,          "domestic_supply",     8808.8,   "WHEP_account_reconciliation", NA_character_,
    # 3. FBS_New negative-residual imputed by prod_calc (explicit 0 in primary)
    2013L, "RUS-1991-2014",        2536L,          "production",          4460000,  NA_character_,             NA_character_,
    2013L, "RUS-1991-2014",        2536L,          "domestic_supply",     4460000,  "WHEP_account_reconciliation", NA_character_,
    2013L, "RUS-1991-2014",        2536L,          "residuals",           -4460000, "FAOSTAT_FBS_New",         "I",
    2013L, "RUS-1991-2014",        2536L,          "balance_discrepancy", 4460000,  "WHEP_account_reconciliation", NA_character_,
    # 4. FBS_New other prod_calc (e.g. trade_zero fill, zero residuals)
    2011L, "NLD-1830-2025",        2551L,          "production",          12000,    NA_character_,             NA_character_,
    2011L, "NLD-1830-2025",        2551L,          "import",              300000,   "FAOSTAT_FBS_New_rebased", "I",
    2011L, "NLD-1830-2025",        2551L,          "export",              212000,   "FAOSTAT_trade",           "A",
    2011L, "NLD-1830-2025",        2551L,          "residuals",           0,        "FAOSTAT_FBS_New",         "I",
    # 5. Published FAOSTAT_FBS_New production (Flag I) with zero primary tonnes
    2015L, "RWA-1962-2025",        2616L,          "production",          850000,   "FAOSTAT_FBS_New",         "I",
    2015L, "RWA-1962-2025",        2616L,          "domestic_supply",     850000,   "FAOSTAT_FBS_New",         "I",
    # 6. Non-food CBS mean prod_calc (Tobacco)
    2009L, "NLD-1830-2025",        2671L,          "production",          122000,   NA_character_,             NA_character_,
    2009L, "NLD-1830-2025",        2671L,          "import",              179600,   "mean",                    "S",
    2009L, "NLD-1830-2025",        2671L,          "export",              183100,   "mean",                    "S",
    # 7. Unscaled FBS_Old prod_calc
    2005L, "NOR-1800-2025",        2612L,          "production",          400,      NA_character_,             NA_character_,
    2005L, "NOR-1800-2025",        2612L,          "import",              2000,     "FAOSTAT_FBS_Old",         "S",
    # 8. Published FBS_Old production
    2004L, "IRL-1921-2025",        2546L,          "production",          11000,    "FAOSTAT_FBS_Old",         "S",
    # 9. Legitimate CBS-only items (excluded by default, included under "all")
    2010L, "NOR-1800-2025",        2763L,          "production",          1500000,  "FAOSTAT_FBS_New",         "I",
    2010L, "DEU-1990-2025",        2656L,          "production",          9500000,  "Processed",               NA_character_,
    2010L, "USA-1959-2025",        2899L,          "production",          500000,   "FAOSTAT_FBS_New",         "I"
  )

  primary <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~unit,    ~value,
    2010L, "ESP-1800-2025",        2551L,          "tonnes", 250000,
    2013L, "RUS-1991-2014",        2536L,          "tonnes", 0,
    # Harvested area alone (unit == "ha") must NOT suppress zero-tonnes flag
    2015L, "RWA-1962-2025",        2616L,          "ha",     90000
  )

  diag <- whep:::.diagnose_cbs_phantom_prod(cbs, primary)

  testthat::expect_equal(nrow(diag), 7L)
  testthat::expect_false("ESP-1800-2025" %in% diag$reporting_polity_code)
  testthat::expect_true(all(diag$item_class == "primary_crop"))
  # Sorted descending by cbs_prod_t
  testthat::expect_equal(
    diag$cbs_prod_t,
    sort(diag$cbs_prod_t, decreasing = TRUE)
  )

  mech_of <- function(pol, code) {
    diag$mechanism[
      diag$reporting_polity_code == pol & diag$item_cbs_code == code
    ]
  }

  testthat::expect_equal(
    mech_of("LTU-1991-2025", 2618L),
    "prod_calc_fbs_old_scaled"
  )
  testthat::expect_equal(
    mech_of("RUS-1991-2014", 2536L),
    "prod_calc_fbs_new_neg_residual"
  )
  testthat::expect_equal(
    mech_of("NLD-1830-2025", 2551L),
    "prod_calc_fbs_new_other"
  )
  testthat::expect_equal(mech_of("RWA-1962-2025", 2616L), "fbs_new_published")
  testthat::expect_equal(
    mech_of("NLD-1830-2025", 2671L),
    "prod_calc_cbs_nonfood"
  )
  testthat::expect_equal(
    mech_of("NOR-1800-2025", 2612L),
    "prod_calc_fbs_old_unscaled"
  )
  testthat::expect_equal(mech_of("IRL-1921-2025", 2546L), "fbs_old_published")

  # Including all item classes surfaces fish, processed, and miscellaneous
  diag_all <- whep:::.diagnose_cbs_phantom_prod(
    cbs,
    primary,
    item_classes = "all"
  )
  testthat::expect_equal(nrow(diag_all), 10L)
  testthat::expect_setequal(
    unique(diag_all$item_class),
    c("primary_crop", "fish_aquatic", "processed_cbs", "other_cbs")
  )
  testthat::expect_equal(
    diag_all$mechanism[diag_all$item_cbs_code == 2656L],
    "processed_pipeline"
  )

  # Summary conserves total mass identically to row-level diagnostics
  sm <- whep:::.summarise_cbs_phantom_prod(diag)
  testthat::expect_equal(
    sum(sm$by_mechanism$total_mt),
    sum(diag$cbs_prod_t) / 1e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(sm$by_item$total_mt),
    sum(diag$cbs_prod_t) / 1e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(sm$by_mechanism$mt_1961_2009 + sm$by_mechanism$mt_2010_2023),
    sum(sm$by_mechanism$total_mt),
    tolerance = 1e-12
  )
})

testthat::test_that("diagnostic detects residual production imputed by .reestimate_domestic_supply on a scaled non-producer", {
  # Reproduces the #1623 scaled-old residual mechanism on a non-producer
  # (Lithuania 2009 pineapples: element-wise scaling opens ds - imp + exp > 0).
  scaled_wide <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~stock_variation, ~domestic_supply, ~food,  ~feed, ~seed, ~other_uses, ~processing, ~processing_primary,
    2009L, "LTU-1991-2025", 2618L,          NA_real_,    9000.1,  6000.4,  0,                8808.8,           8808.8, 0,     0,     0,           0,           0
  )

  imputed <- whep:::.reestimate_domestic_supply(scaled_wide)
  expected_phantom <- 8808.8 - 9000.1 + 6000.4
  testthat::expect_equal(imputed$production, expected_phantom, tolerance = 1e-6)

  cbs_long <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,             ~source,                  ~fao_flag,
    2009L, "LTU-1991-2025", 2618L,          "production",      imputed$production, NA_character_,            NA_character_,
    2009L, "LTU-1991-2025", 2618L,          "import",          imputed$import,     "FAOSTAT_FBS_Old_scaled", "S",
    2009L, "LTU-1991-2025", 2618L,          "export",          imputed$export,     "FAOSTAT_FBS_Old_scaled", "S",
    2009L, "LTU-1991-2025", 2618L,          "domestic_supply", imputed$domestic_supply, "FAOSTAT_FBS_Old_scaled", "S"
  )
  primary_empty <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    unit = character(),
    value = double()
  )

  diag <- whep:::.diagnose_cbs_phantom_prod(cbs_long, primary_empty)
  testthat::expect_equal(nrow(diag), 1L)
  testthat::expect_equal(diag$cbs_prod_t, expected_phantom, tolerance = 1e-6)
  testthat::expect_equal(diag$mechanism, "prod_calc_fbs_old_scaled")
  testthat::expect_true(is.na(diag$primary_prod_t))
})

testthat::test_that(".diagnose_cbs_phantom_prod handles clean balances, area_code keys, and minimal schemas", {
  cbs_clean <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~value,
    2010L, 203,        2551L,          "production", 100000
  )
  primary_clean <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~value,
    2010L, 203L,       2551L,          100000
  )

  out_clean <- whep:::.diagnose_cbs_phantom_prod(cbs_clean, primary_clean)
  testthat::expect_equal(nrow(out_clean), 0L)
  testthat::expect_true("area_code" %in% names(out_clean))
  testthat::expect_true(is.integer(out_clean$area_code))

  # Minimal CBS with production row only (no source, fao_flag, or siblings)
  cbs_min <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~value,
    2010L, 150,        2551L,          "production", 5000
  )
  out_min <- whep:::.diagnose_cbs_phantom_prod(cbs_min, primary_clean)
  testthat::expect_equal(nrow(out_min), 1L)
  testthat::expect_equal(out_min$area_code, 150L)
  testthat::expect_equal(out_min$mechanism, "prod_calc_other")
  testthat::expect_true(is.na(out_min$domestic_supply))
})

testthat::test_that(".diagnose_cbs_phantom_prod aborts cleanly on invalid inputs", {
  cbs_ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "NLD-1830-2025", 2551L,          "production", 1000
  )
  prim_ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~value,
    2010L, "NLD-1830-2025", 2551L,          0
  )
  prim_area_only <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~value,
    2010L, 150L,       2551L,          0
  )

  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(cbs_ok, prim_area_only),
    class = "whep_cbs_diag_geo_mismatch"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(cbs_ok, prim_ok, tol = -1),
    class = "whep_invalid_tolerance"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(cbs_ok, prim_ok, tol = NA_real_),
    class = "whep_invalid_tolerance"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(cbs_ok, prim_ok, item_classes = "bogus"),
    class = "whep_invalid_item_classes"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(
      cbs_ok,
      prim_ok,
      item_classes = character()
    ),
    class = "whep_invalid_item_classes"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(
      dplyr::select(cbs_ok, -"element"),
      prim_ok
    )
  )
})
