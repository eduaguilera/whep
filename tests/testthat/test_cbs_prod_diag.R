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

testthat::test_that(".classify_cbs_prod_items covers all 7 classes, precedence, dedup, and 0-row fixtures", {
  cls <- whep:::.classify_cbs_prod_items()
  valid_cls <- whep:::.cbs_diag_item_classes()

  # Exhaustive and mutually exclusive classification across package items_full.
  non_na_codes <- unique(as.integer(stats::na.omit(
    whep::items_full$item_cbs_code
  )))
  testthat::expect_equal(nrow(cls), length(non_na_codes))
  testthat::expect_true(all(cls$item_class %in% valid_cls))
  testthat::expect_false(anyNA(cls$item_class))
  testthat::expect_false(anyNA(cls$is_cb_proc_output))

  # Synthetic fixture exercising every precedence branch and NA/duplicate rows.
  syn_items <- tibble::tribble(
    ~item_cbs_code, ~item_cbs,      ~comm_group,
    1L,             "Fish item",    "Fish",
    2L,             "Straw",        "Herbaceous crop residues",
    3L,             "Timber",       "Wood",
    4L,             "Live goats",   "Live animals",
    5L,             "Enzyme",       "Additives",
    6L,             "Sheep milk",   "Milk",
    7L,             "Novel meat",   "Misc",
    8L,             "Barley",       "Cereals",
    9L,             "Palm oil",     "Vegetable oils",
    10L,            "Custom flour", "Unclassified",
    11L,            "Mystery",      NA_character_,
    8L,             "Barley dup",   "Fish",
    NA_integer_,    "Drop NA",      "Cereals"
  )
  syn_prod <- tibble::tribble(
    ~item_cbs_code, ~group,
    7L,             "Livestock primary",
    8L,             "Primary crops",
    9L,             "Primary crops"
  )
  syn_proc <- tibble::tibble(
    ProcessedItem = c("Barley", "Barley"),
    item_cbs = c("Custom flour", "Palm oil")
  )

  syn_cls <- whep:::.classify_cbs_prod_items(
    items_full = syn_items,
    items_prod_full = syn_prod,
    cb_processing = syn_proc
  )
  cls_of <- function(code) {
    syn_cls$item_class[syn_cls$item_cbs_code == code]
  }
  testthat::expect_equal(nrow(syn_cls), 11L)
  testthat::expect_identical(cls_of(1L), "fish_aquatic")
  testthat::expect_identical(cls_of(2L), "residue_fodder_wood")
  testthat::expect_identical(cls_of(3L), "residue_fodder_wood")
  testthat::expect_identical(cls_of(4L), "live_or_additive")
  testthat::expect_identical(cls_of(5L), "live_or_additive")
  testthat::expect_identical(cls_of(6L), "primary_livestock")
  testthat::expect_identical(cls_of(7L), "primary_livestock")
  # First row wins dedup on item_cbs_code == 8L ("Cereals" -> primary_crop).
  testthat::expect_identical(cls_of(8L), "primary_crop")
  # Processed comm_group overrides has_crop for item 9L.
  testthat::expect_identical(cls_of(9L), "processed_cbs")
  # cb_processing item_cbs (output) promotes unclassified item 10L;
  # ProcessedItem (input, Barley) is NOT marked as a processed output.
  testthat::expect_identical(cls_of(10L), "processed_cbs")
  testthat::expect_true(
    syn_cls$is_cb_proc_output[syn_cls$item_cbs_code == 10L]
  )
  testthat::expect_false(
    syn_cls$is_cb_proc_output[syn_cls$item_cbs_code == 8L]
  )
  testthat::expect_identical(cls_of(11L), "other_cbs")

  # 0-row tables return 0-row 5-column tibble.
  cls0 <- whep:::.classify_cbs_prod_items(
    items_full = syn_items[0L, ],
    items_prod_full = syn_prod[0L, ],
    cb_processing = syn_proc[0L, ]
  )
  testthat::expect_equal(nrow(cls0), 0L)
  testthat::expect_identical(
    names(cls0),
    c(
      "item_cbs_code",
      "item_cbs",
      "comm_group",
      "item_class",
      "is_cb_proc_output"
    )
  )

  # Missing required columns abort cleanly.
  testthat::expect_error(
    whep:::.classify_cbs_prod_items(
      items_full = dplyr::select(syn_items, -"comm_group")
    )
  )
  testthat::expect_error(
    whep:::.classify_cbs_prod_items(
      items_prod_full = dplyr::select(syn_prod, -"group")
    )
  )
  testthat::expect_error(
    whep:::.classify_cbs_prod_items(
      cb_processing = tibble::tibble(wrong_col = character())
    )
  )
})

testthat::test_that(".diagnose_cbs_phantom_prod covers all mechanisms, tol boundaries, and multi-row aggregation", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,  ~source,                   ~fao_flag,
    # 1. Processed_round2
    2012L, "DEU-1990-2025", 2656L,          "production",      500,     "Processed_round2",        NA_character_,
    # 2. FAOSTAT_FBS_New_rebased published
    2011L, "ESP-1800-2025", 2551L,          "production",      400,     "FAOSTAT_FBS_New_rebased", "I",
    # 3. FAOSTAT_FBS_Old_scaled published on production row
    2005L, "ESP-1800-2025", 2551L,          "production",      300,     "FAOSTAT_FBS_Old_scaled",  "S",
    # 4. FAOSTAT_FBS_Old_rebased published on production row
    2006L, "ESP-1800-2025", 2551L,          "production",      250,     "FAOSTAT_FBS_Old_rebased", "S",
    # 5. mean published on production row
    2007L, "ESP-1800-2025", 2551L,          "production",      200,     "mean",                    "S",
    # 6. Unknown custom prod_source -> "other:<src>"
    2008L, "ESP-1800-2025", 2551L,          "production",      150,     "custom_src",              "A",
    # 7. NA prod_source + negative residual + year >= 2010 WITHOUT has_fbs_new
    2014L, "FRA-1962-2025", 2551L,          "production",      120,     NA_character_,             NA_character_,
    2014L, "FRA-1962-2025", 2551L,          "residuals",       -50,     "other_sib",               NA_character_,
    # 8. NA prod_source + has_old_scaled takes precedence over negative residual
    2014L, "ITA-1947-2025", 2551L,          "production",      110,     NA_character_,             NA_character_,
    2014L, "ITA-1947-2025", 2551L,          "import",          200,     "FAOSTAT_FBS_Old_rebased", "S",
    2014L, "ITA-1947-2025", 2551L,          "residuals",       -50,     "FAOSTAT_FBS_New",         "I",
    # 9. Duplicate production & sibling rows sum accurately; all-NA sibling stays NA
    2015L, "PRT-1975-2025", 2551L,          "production",       40,     NA_character_,             NA_character_,
    2015L, "PRT-1975-2025", 2551L,          "production",       60,     "FAOSTAT_FBS_New",         "I",
    2015L, "PRT-1975-2025", 2551L,          "import",           10,     "FAOSTAT_FBS_New",         "I",
    2015L, "PRT-1975-2025", 2551L,          "import",           15,     "FAOSTAT_FBS_New",         "I",
    2015L, "PRT-1975-2025", 2551L,          "food",       NA_real_,     "FAOSTAT_FBS_New",         "I",
    # 10. Boundary tests at tol = 10: cbs == 10 excluded; primary == 10 flagged; primary > 10 excluded
    2016L, "BEL-2000-2025", 2551L,          "production",       10,     "FAOSTAT_FBS_New",         "I",
    2017L, "BEL-2000-2025", 2551L,          "production",       25,     "FAOSTAT_FBS_New",         "I",
    2018L, "BEL-2000-2025", 2551L,          "production",       25,     "FAOSTAT_FBS_New",         "I",
    # 11. residuals == -tol boundary does NOT trigger neg_residual
    2019L, "BEL-2000-2025", 2551L,          "production",       20,     NA_character_,             NA_character_,
    2019L, "BEL-2000-2025", 2551L,          "residuals",       -10,     "FAOSTAT_FBS_New",         "I",
    # 12. Uncatalogued item_cbs_code -> other_cbs
    2015L, "PRT-1975-2025", 99999L,         "production",       50,     "FAOSTAT_FBS_New",         "I",
    # 13. Non-positive / NaN / NA production values ignored cleanly
    2015L, "SWE-1905-2025", 2551L,          "production",        0,     "FAOSTAT_FBS_New",         "I",
    2015L, "SWE-1905-2025", 2551L,          "production",      -50,     "FAOSTAT_FBS_New",         "I",
    2015L, "SWE-1905-2025", 2551L,          "production",      NaN,     "FAOSTAT_FBS_New",         "I",
    2015L, "SWE-1905-2025", 2551L,          "production", NA_real_,     "FAOSTAT_FBS_New",         "I"
  )

  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    # Primary sums two rows to 10 (== tol -> still flagged)
    2017L, "BEL-2000-2025", 2551L,          "tonnes", 4,
    2017L, "BEL-2000-2025", 2551L,          "tonnes", 6,
    # Primary sums two rows to 10.1 (> tol -> suppressed)
    2018L, "BEL-2000-2025", 2551L,          "tonnes", 5,
    2018L, "BEL-2000-2025", 2551L,          "tonnes", 5.1
  )

  diag <- whep:::.diagnose_cbs_phantom_prod(
    cbs,
    primary,
    item_classes = "all",
    tol = 10
  )

  mech_at <- function(yr, pol, code = 2551L) {
    diag$mechanism[
      diag$year == yr & diag$polity_code == pol & diag$item_cbs_code == code
    ]
  }
  testthat::expect_identical(
    mech_at(2012L, "DEU-1990-2025", 2656L),
    "processed_pipeline"
  )
  testthat::expect_identical(
    mech_at(2011L, "ESP-1800-2025"),
    "fbs_new_published"
  )
  testthat::expect_identical(
    mech_at(2005L, "ESP-1800-2025"),
    "fbs_old_scaled_published"
  )
  testthat::expect_identical(
    mech_at(2006L, "ESP-1800-2025"),
    "fbs_old_scaled_published"
  )
  testthat::expect_identical(
    mech_at(2007L, "ESP-1800-2025"),
    "cbs_old_or_mean_published"
  )
  testthat::expect_identical(
    mech_at(2008L, "ESP-1800-2025"),
    "other:custom_src"
  )
  testthat::expect_identical(
    mech_at(2014L, "FRA-1962-2025"),
    "prod_calc_fbs_new_neg_residual"
  )
  testthat::expect_identical(
    mech_at(2014L, "ITA-1947-2025"),
    "prod_calc_fbs_old_scaled"
  )
  testthat::expect_identical(
    mech_at(2019L, "BEL-2000-2025"),
    "prod_calc_fbs_new_other"
  )

  # Duplicate row summation and NA-preserving sibling context.
  prt <- diag[
    diag$polity_code == "PRT-1975-2025" & diag$item_cbs_code == 2551L,
  ]
  testthat::expect_equal(prt$cbs_prod_t, 100, tolerance = 1e-12)
  testthat::expect_equal(prt$import, 25, tolerance = 1e-12)
  testthat::expect_true(is.na(prt$food))
  testthat::expect_identical(prt$prod_source, "FAOSTAT_FBS_New")

  # Boundary assertions at tol = 10.
  bel_yrs <- diag$year[diag$polity_code == "BEL-2000-2025"]
  testthat::expect_false(2016L %in% bel_yrs)
  testthat::expect_true(2017L %in% bel_yrs)
  testthat::expect_false(2018L %in% bel_yrs)
  testthat::expect_equal(
    diag$primary_prod_t[
      diag$polity_code == "BEL-2000-2025" & diag$year == 2017L
    ],
    10
  )

  # Uncatalogued item classified as other_cbs; SWE non-positive rows excluded.
  unk <- diag[diag$item_cbs_code == 99999L, ]
  testthat::expect_identical(unk$item_class, "other_cbs")
  testthat::expect_false(unk$is_cb_proc_output)
  testthat::expect_false("SWE-1905-2025" %in% diag$polity_code)

  # Row-permutation invariance: reversed inputs give identical output.
  diag_rev <- whep:::.diagnose_cbs_phantom_prod(
    cbs[rev(seq_len(nrow(cbs))), ],
    primary[rev(seq_len(nrow(primary))), ],
    item_classes = "all",
    tol = 10
  )
  testthat::expect_identical(diag_rev, diag)

  # Summary component-sum conservation invariants.
  sm <- whep:::.summarise_cbs_phantom_prod(diag)
  testthat::expect_identical(sum(sm$by_mechanism$n_rows), nrow(diag))
  testthat::expect_identical(sum(sm$by_item$n_rows), nrow(diag))
  testthat::expect_equal(
    sm$by_mechanism$mt_1961_2009 + sm$by_mechanism$mt_2010_2023,
    sm$by_mechanism$total_mt,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sm$by_item$mt_1961_2009 + sm$by_item$mt_2010_2023,
    sm$by_item$total_mt,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sm$by_item$mt_prod_calc + sm$by_item$mt_published_fbs,
    sm$by_item$total_mt,
    tolerance = 1e-12
  )
})

testthat::test_that(".diagnose_cbs_phantom_prod geo precedence, 0-row, data.table, restricted, and validation edges", {
  # Geo precedence: reporting_polity_code > polity_code > area_code.
  cbs_all_geo <- tibble::tribble(
    ~year, ~reporting_polity_code, ~polity_code,    ~area_code, ~item_cbs_code, ~element,     ~value,
    2009L, "NLD-1830-2025",        "NLD-1830-2025", 150L,       2551L,          "production", 1000,
    2010L, "NLD-1830-2025",        "NLD-1830-2025", 150L,       2551L,          "production", 2000
  )
  prim_empty <- tibble::tibble(
    year = integer(),
    reporting_polity_code = character(),
    polity_code = character(),
    area_code = integer(),
    item_cbs_code = integer(),
    value = double()
  )
  d_rep <- whep:::.diagnose_cbs_phantom_prod(cbs_all_geo, prim_empty)
  testthat::expect_true("reporting_polity_code" %in% names(d_rep))
  testthat::expect_false("polity_code" %in% names(d_rep))

  d_pol <- whep:::.diagnose_cbs_phantom_prod(
    dplyr::select(cbs_all_geo, -"reporting_polity_code"),
    dplyr::select(prim_empty, -"reporting_polity_code")
  )
  testthat::expect_true("polity_code" %in% names(d_pol))
  testthat::expect_false("area_code" %in% names(d_pol))

  # 0-row cbs + 0-row summary return clean schemas with exact era split.
  d0 <- whep:::.diagnose_cbs_phantom_prod(cbs_all_geo[0L, ], prim_empty)
  testthat::expect_equal(nrow(d0), 0L)
  sm0 <- whep:::.summarise_cbs_phantom_prod(d0)
  testthat::expect_equal(nrow(sm0$by_mechanism), 0L)
  testthat::expect_equal(nrow(sm0$by_item), 0L)

  # Boundary years 2009 vs 2010 split cleanly in summary.
  sm_era <- whep:::.summarise_cbs_phantom_prod(d_rep)
  testthat::expect_equal(
    sm_era$by_item$mt_1961_2009,
    1000 / 1e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sm_era$by_item$mt_2010_2023,
    2000 / 1e6,
    tolerance = 1e-12
  )

  # Duplicate item_classes subset deduplicated cleanly; class filter excludes non-matches.
  d_dup_cls <- whep:::.diagnose_cbs_phantom_prod(
    cbs_all_geo,
    prim_empty,
    item_classes = c("primary_crop", "primary_crop")
  )
  testthat::expect_equal(nrow(d_dup_cls), 2L)
  d_no_match_cls <- whep:::.diagnose_cbs_phantom_prod(
    cbs_all_geo,
    prim_empty,
    item_classes = "fish_aquatic"
  )
  testthat::expect_equal(nrow(d_no_match_cls), 0L)

  # data.table inputs do not mutate callers and leak no .internal.selfref.
  cbs_dt <- data.table::as.data.table(cbs_all_geo)
  prim_dt <- data.table::as.data.table(prim_empty)
  cbs_orig <- data.table::copy(cbs_dt)
  prim_orig <- data.table::copy(prim_dt)
  d_dt <- whep:::.diagnose_cbs_phantom_prod(cbs_dt, prim_dt)
  testthat::expect_s3_class(d_dt, "tbl_df")
  testthat::expect_null(attr(d_dt, ".internal.selfref"))
  testthat::expect_identical(d_dt, d_rep)
  testthat::expect_identical(cbs_dt, cbs_orig)
  testthat::expect_identical(prim_dt, prim_orig)

  # Restricted provenance on cbs persists through diagnose and summarise.
  cbs_r <- cbs_all_geo
  cbs_r$data_access <- "restricted"
  cbs_r <- whep::whep_carry_access(cbs_r)
  cbs_r$data_access <- NULL
  d_r <- whep:::.diagnose_cbs_phantom_prod(cbs_r, prim_empty)
  testthat::expect_identical(whep::whep_data_access(d_r), "restricted")
  sm_r <- whep:::.summarise_cbs_phantom_prod(d_r)
  testthat::expect_identical(
    whep::whep_data_access(sm_r$by_mechanism),
    "restricted"
  )
  testthat::expect_identical(whep::whep_data_access(sm_r$by_item), "restricted")

  # Validation error branches for tol, item_classes, primary, and summary diag.
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(cbs_all_geo, prim_empty, tol = Inf),
    class = "whep_invalid_tolerance"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(cbs_all_geo, prim_empty, tol = c(0, 1)),
    class = "whep_invalid_tolerance"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(cbs_all_geo, prim_empty, tol = "0"),
    class = "whep_invalid_tolerance"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(
      cbs_all_geo,
      prim_empty,
      item_classes = NA_character_
    ),
    class = "whep_invalid_item_classes"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(
      cbs_all_geo,
      prim_empty,
      item_classes = 1L
    ),
    class = "whep_invalid_item_classes"
  )
  testthat::expect_error(
    whep:::.diagnose_cbs_phantom_prod(
      cbs_all_geo,
      dplyr::select(prim_empty, -"value")
    )
  )
  testthat::expect_error(
    whep:::.summarise_cbs_phantom_prod(dplyr::select(d_rep, -"mechanism"))
  )
})

testthat::test_that("cbs_prod_diag regression guards: provenance, Inf/unit/NA/net-sum, summary NA guard, DT class, and 'all' classes", {
  mk_r <- function(df) {
    d <- df
    d$data_access <- "restricted"
    d <- whep::whep_carry_access(d)
    d$data_access <- NULL
    d
  }

  cbs_one <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "NLD-1830-2025", 2551L,          "production", 1000
  )
  prim_zero <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2010L, "NLD-1830-2025", 2551L,          "tonnes", 0
  )
  prim_match <- dplyr::mutate(prim_zero, value = 1000)

  # Bug 11: restricted provenance preserved from primary, restricted DT, and all 0-row returns.
  d_prim_r <- whep:::.diagnose_cbs_phantom_prod(cbs_one, mk_r(prim_zero))
  testthat::expect_identical(whep::whep_data_access(d_prim_r), "restricted")
  testthat::expect_s3_class(d_prim_r, "whep_restricted_tbl")

  d_0_noprod <- whep:::.diagnose_cbs_phantom_prod(
    cbs_one[0L, ],
    mk_r(prim_zero)
  )
  d_0_matched <- whep:::.diagnose_cbs_phantom_prod(cbs_one, mk_r(prim_match))
  d_0_cls <- whep:::.diagnose_cbs_phantom_prod(
    mk_r(cbs_one),
    prim_zero,
    item_classes = "fish_aquatic"
  )
  cbs_dt_r <- whep::whep_carry_access(
    data.table::as.data.table(cbs_one),
    mk_r(cbs_one)
  )
  d_dt_r <- whep:::.diagnose_cbs_phantom_prod(cbs_dt_r, prim_zero)
  for (obj in list(d_0_noprod, d_0_matched, d_0_cls, d_dt_r)) {
    testthat::expect_identical(whep::whep_data_access(obj), "restricted")
    testthat::expect_s3_class(obj, "whep_restricted_tbl")
    testthat::expect_null(attr(obj, ".internal.selfref"))
  }

  # Bug 12: Inf ignored, cbs$unit guarded, all-NA primary stays NA, duplicate rows summed before > tol.
  cbs_12 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~unit,    ~value,
    # Inf must be excluded
    2010L, "ESP-1800-2025", 2551L,          "production", "tonnes", Inf,
    # Non-tonne unit must be ignored when unit column exists
    2010L, "FRA-1962-2025", 2551L,          "production", "ha",     50000,
    # All-NA primary must report primary_prod_t = NA_real_ (not 0)
    2010L, "ITA-1947-2025", 2551L,          "production", "tonnes", 500,
    # Canceling duplicate rows (+100 and -100 -> net 0) must NOT be flagged
    2010L, "BEL-2000-2025", 2551L,          "production", "tonnes", 100,
    2010L, "BEL-2000-2025", 2551L,          "production", "tonnes", -100,
    # Two sub-tol positive rows (+6 and +6 -> net 12 > tol=10) MUST be flagged
    2010L, "PRT-1975-2025", 2551L,          "production", "tonnes", 6,
    2010L, "PRT-1975-2025", 2551L,          "production", "tonnes", 6
  )
  prim_12 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2010L, "ITA-1947-2025", 2551L,          "tonnes", NA_real_,
    2010L, "ITA-1947-2025", 2551L,          "tonnes", NA_real_
  )
  d12 <- whep:::.diagnose_cbs_phantom_prod(cbs_12, prim_12, tol = 10)
  testthat::expect_setequal(
    d12$polity_code,
    c("ITA-1947-2025", "PRT-1975-2025")
  )
  testthat::expect_true(is.na(
    d12$primary_prod_t[d12$polity_code == "ITA-1947-2025"]
  ))
  testthat::expect_equal(
    d12$cbs_prod_t[d12$polity_code == "PRT-1975-2025"],
    12,
    tolerance = 1e-12
  )

  # Bug 13: .summarise_cbs_phantom_prod() guards NA year & NA mechanism so conservation cannot break.
  d_valid <- whep:::.diagnose_cbs_phantom_prod(cbs_one, prim_zero)
  testthat::expect_error(
    whep:::.summarise_cbs_phantom_prod(
      dplyr::mutate(d_valid, year = NA_integer_)
    ),
    class = "whep_invalid_cbs_diag_summary"
  )
  testthat::expect_error(
    whep:::.summarise_cbs_phantom_prod(
      dplyr::mutate(d_valid, mechanism = NA_character_)
    ),
    class = "whep_invalid_cbs_diag_summary"
  )

  # Bug 14: .classify_cbs_prod_items() & .summarise_cbs_phantom_prod() emit clean tibbles on DT inputs.
  items_dt <- data.table::as.data.table(whep::items_full)
  items_dt_orig <- data.table::copy(items_dt)
  cls_dt <- whep:::.classify_cbs_prod_items(items_full = items_dt)
  testthat::expect_s3_class(cls_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(cls_dt))
  testthat::expect_null(attr(cls_dt, ".internal.selfref"))
  testthat::expect_identical(items_dt, items_dt_orig)

  diag_dt <- data.table::as.data.table(d_valid)
  diag_dt_orig <- data.table::copy(diag_dt)
  sm_dt <- whep:::.summarise_cbs_phantom_prod(diag_dt)
  testthat::expect_s3_class(sm_dt$by_mechanism, "tbl_df")
  testthat::expect_s3_class(sm_dt$by_item, "tbl_df")
  testthat::expect_false(data.table::is.data.table(sm_dt$by_mechanism))
  testthat::expect_false(data.table::is.data.table(sm_dt$by_item))
  testthat::expect_null(attr(sm_dt$by_mechanism, ".internal.selfref"))
  testthat::expect_null(attr(sm_dt$by_item, ".internal.selfref"))
  testthat::expect_identical(diag_dt, diag_dt_orig)

  diag_dt_r <- whep::whep_carry_access(diag_dt, mk_r(d_valid))
  sm_dt_r <- whep:::.summarise_cbs_phantom_prod(diag_dt_r)
  testthat::expect_identical(
    whep::whep_data_access(sm_dt_r$by_mechanism),
    "restricted"
  )
  testthat::expect_s3_class(sm_dt_r$by_mechanism, "whep_restricted_tbl")
  testthat::expect_identical(
    whep::whep_data_access(sm_dt_r$by_item),
    "restricted"
  )
  testthat::expect_s3_class(sm_dt_r$by_item, "whep_restricted_tbl")

  # Bug 15: item_classes containing "all" alongside valid classes resolves cleanly.
  testthat::expect_identical(
    whep:::.cbs_diag_check_classes(c("all", "primary_crop")),
    whep:::.cbs_diag_item_classes()
  )
  testthat::expect_error(
    whep:::.cbs_diag_check_classes(c("all", "bogus")),
    class = "whep_invalid_item_classes"
  )
})

testthat::test_that(".classify_cbs_prod_items identifies cb_processing outputs via item_cbs, not ProcessedItem inputs", {
  cls <- whep:::.classify_cbs_prod_items()
  true_out <- unique(as.character(whep::cb_processing$item_cbs))

  testthat::expect_identical(
    cls$is_cb_proc_output,
    cls$item_cbs %in% true_out
  )
  # True processed outputs in cb_processing$item_cbs
  testthat::expect_true(cls$is_cb_proc_output[cls$item_cbs_code == 2656L])
  testthat::expect_true(cls$is_cb_proc_output[cls$item_cbs_code == 2590L])
  testthat::expect_true(cls$is_cb_proc_output[cls$item_cbs_code == 2542L])
  testthat::expect_true(cls$is_cb_proc_output[cls$item_cbs_code == 2740L])
  # Raw inputs in cb_processing$ProcessedItem must NOT be flagged as outputs
  testthat::expect_false(cls$is_cb_proc_output[cls$item_cbs_code == 2511L])
  testthat::expect_false(cls$is_cb_proc_output[cls$item_cbs_code == 2555L])
  testthat::expect_false(cls$is_cb_proc_output[cls$item_cbs_code == 2848L])
})
