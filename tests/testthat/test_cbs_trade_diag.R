# Offline fixture tests for global FBS trade-imbalance diagnostic
# (whep#1550, whep#1583). Zero pin or network reads.

.cbs_diag_fixture_new <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,                 ~element, ~value,  ~unit,
    # Balanced item (2633 Cocoa): 10 Mt imp vs 10 Mt exp -> ratio 1.00, unflagged
    2010L, "AAA-1900-2025", 2633L,          "Cocoa Beans",             "import", 6e6,     "tonnes",
    2010L, "BBB-1900-2025", 2633L,          "Cocoa Beans",             "import", 4e6,     "tonnes",
    2010L, "CCC-1900-2025", 2633L,          "Cocoa Beans",             "export", 10e6,    "tonnes",
    2011L, "AAA-1900-2025", 2633L,          "Cocoa Beans",             "import", 10e6,    "tonnes",
    2011L, "CCC-1900-2025", 2633L,          "Cocoa Beans",             "export", 10e6,    "tonnes",
    # Import-inflated milk-like item (2848): 190 vs 100 Mt -> ratio 1.90, excess +90 Mt
    2010L, "AAA-1900-2025", 2848L,          "Milk - Excluding Butter", "import", 190e6,   "tonnes",
    2010L, "BBB-1900-2025", 2848L,          "Milk - Excluding Butter", "export", 100e6,   "tonnes",
    2011L, "AAA-1900-2025", 2848L,          "Milk - Excluding Butter", "import", 200e6,   "tonnes",
    2011L, "BBB-1900-2025", 2848L,          "Milk - Excluding Butter", "export", 100e6,   "tonnes",
    2014L, "AAA-1900-2025", 2848L,          "Milk - Excluding Butter", "import", 220e6,   "tonnes",
    2014L, "BBB-1900-2025", 2848L,          "Milk - Excluding Butter", "export", 100e6,   "tonnes",
    # Large-volume item within [0.85, 1.15] but |excess| > 1 Mt (2511 Wheat-like):
    # 220 vs 200 Mt -> ratio 1.10 (in band), excess +20 Mt (flagged on excess)
    2010L, "AAA-1900-2025", 2511L,          "Wheat and products",      "import", 220e6,   "tonnes",
    2010L, "BBB-1900-2025", 2511L,          "Wheat and products",      "export", 200e6,   "tonnes",
    2011L, "AAA-1900-2025", 2511L,          "Wheat and products",      "import", 220e6,   "tonnes",
    2011L, "BBB-1900-2025", 2511L,          "Wheat and products",      "export", 200e6,   "tonnes",
    # Export-heavy item below lower bound (2518 Sorghum-like): 0.70x, -0.3 Mt
    2010L, "AAA-1900-2025", 2518L,          "Sorghum and products",    "import", 0.7e6,   "tonnes",
    2010L, "BBB-1900-2025", 2518L,          "Sorghum and products",    "export", 1.0e6,   "tonnes",
    2011L, "AAA-1900-2025", 2518L,          "Sorghum and products",    "import", 0.7e6,   "tonnes",
    2011L, "BBB-1900-2025", 2518L,          "Sorghum and products",    "export", 1.0e6,   "tonnes"
  )
}

.cbs_diag_fixture_old <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,  ~unit,
    2010L, "AAA-1900-2025", 2633L,          "import", 10e6,    "tonnes",
    2010L, "CCC-1900-2025", 2633L,          "export", 10e6,    "tonnes",
    2011L, "AAA-1900-2025", 2633L,          "import", 10e6,    "tonnes",
    2011L, "CCC-1900-2025", 2633L,          "export", 10e6,    "tonnes",
    # Milk closed in old vintage (95 vs 100 -> 0.95x; new imports jumped ~2x)
    2010L, "AAA-1900-2025", 2848L,          "import", 95e6,    "tonnes",
    2010L, "BBB-1900-2025", 2848L,          "export", 100e6,   "tonnes",
    2011L, "AAA-1900-2025", 2848L,          "import", 100e6,   "tonnes",
    2011L, "BBB-1900-2025", 2848L,          "export", 105e6,   "tonnes",
    # Wheat closed in old vintage (190 vs 200 -> 0.95x)
    2010L, "AAA-1900-2025", 2511L,          "import", 190e6,   "tonnes",
    2010L, "BBB-1900-2025", 2511L,          "export", 200e6,   "tonnes",
    2011L, "AAA-1900-2025", 2511L,          "import", 190e6,   "tonnes",
    2011L, "BBB-1900-2025", 2511L,          "export", 200e6,   "tonnes"
  )
}

test_that("trade imbalance diagnostic flags ratio and excess violations", {
  res <- whep:::.diagnose_fbs_trade_imbalance(
    fbs_new = .cbs_diag_fixture_new(),
    ratio_bounds = c(0.85, 1.15),
    excess_threshold = 1e6
  )

  expect_named(res, c("annual", "items"))
  items <- res$items

  # Ordered by descending |mean_excess|: 2848 (103.3 Mt), 2511 (20 Mt),
  # 2518 (-0.3 Mt), 2633 (0 Mt)
  expect_equal(items$item_cbs_code, c(2848L, 2511L, 2518L, 2633L))
  expect_equal(items$flagged, c(TRUE, TRUE, TRUE, FALSE))
  expect_equal(items$flagged_ratio, c(TRUE, FALSE, TRUE, FALSE))
  expect_equal(items$flagged_excess, c(TRUE, TRUE, FALSE, FALSE))

  milk <- items[items$item_cbs_code == 2848L, ]
  expect_equal(milk$pooled_ratio, 610 / 300)
  expect_equal(milk$cum_excess, 310e6)
  expect_equal(milk$n_years_ratio_flag, 3L)
  expect_equal(milk$n_years_excess_flag, 3L)

  wheat <- items[items$item_cbs_code == 2511L, ]
  expect_equal(wheat$pooled_ratio, 1.1)
  expect_false(wheat$flagged_ratio)
  expect_true(wheat$flagged_excess)

  sorghum <- items[items$item_cbs_code == 2518L, ]
  expect_equal(sorghum$pooled_ratio, 0.7)
  expect_true(sorghum$flagged_ratio)
  expect_false(sorghum$flagged_excess)

  cocoa <- items[items$item_cbs_code == 2633L, ]
  expect_equal(cocoa$pooled_ratio, 1.0)
  expect_false(cocoa$flagged)
  expect_false(cocoa$flagged_any_year)

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(items, "item_cbs_code")
    pointblank::expect_col_exists(items, "pooled_ratio")
    pointblank::expect_col_vals_not_null(items, "flagged")
    pointblank::expect_col_vals_in_set(items, "flagged", c(TRUE, FALSE))
  }
})

test_that("overlap seam comparison restricts seams to overlap years", {
  res <- whep:::.diagnose_fbs_trade_imbalance(
    fbs_new = .cbs_diag_fixture_new(),
    fbs_old = .cbs_diag_fixture_old(),
    overlap_years = 2010:2013
  )

  milk <- res$items[res$items$item_cbs_code == 2848L, ]
  # Only 2010 and 2011 overlap (2014 must be excluded from seam calculation)
  expect_equal(milk$n_overlap_years, 2L)
  expect_equal(milk$old_pooled_ratio, 195 / 205)
  expect_equal(milk$seam_import_ratio, 390 / 195)
  expect_equal(milk$seam_export_ratio, 200 / 205)
  expect_equal(milk$seam_import_jump, 97.5e6)

  # Item 2518 absent from fbs_old gets 0 overlap years and NA seam ratios
  sorghum <- res$items[res$items$item_cbs_code == 2518L, ]
  expect_equal(sorghum$n_overlap_years, 0L)
  expect_true(is.na(sorghum$old_pooled_ratio))
  expect_true(is.na(sorghum$seam_import_ratio))

  # Post-overlap 2014 row in annual has NA old_import
  milk_2014 <- res$annual[
    res$annual$item_cbs_code == 2848L & res$annual$year == 2014L,
  ]
  expect_true(is.na(milk_2014$old_import))
})

test_that("zero-export, zero-both, NA values, and empty frames work cleanly", {
  edge <- tibble::tribble(
    ~year, ~item_cbs_code, ~element, ~value,
    2010L, 2562L,          "import", 500,
    2010L, 2562L,          "export", 0,
    2010L, 2541L,          "import", 0,
    2010L, 2541L,          "export", 0,
    2010L, 2541L,          "import", NA_real_,
    2010L, 2541L,          "food",   999
  )
  expect_no_warning(
    res <- whep:::.diagnose_fbs_trade_imbalance(edge, excess_threshold = 1e6)
  )

  pk <- res$items[res$items$item_cbs_code == 2562L, ]
  expect_equal(pk$pooled_ratio, Inf)
  expect_true(pk$flagged_ratio)
  expect_true(pk$flagged)

  snc <- res$items[res$items$item_cbs_code == 2541L, ]
  expect_true(is.na(snc$pooled_ratio))
  expect_true(is.na(snc$min_ratio))
  expect_false(snc$flagged)

  empty <- edge[0L, ]
  expect_no_warning(
    res_empty <- whep:::.diagnose_fbs_trade_imbalance(empty, fbs_old = empty)
  )
  expect_equal(nrow(res_empty$annual), 0L)
  expect_equal(nrow(res_empty$items), 0L)
  expect_true("seam_import_ratio" %in% names(res_empty$items))
})

test_that("item element diagnostic tracks milk absorption across all elements", {
  milk_new <- tibble::tribble(
    ~year, ~item_cbs_code, ~element,          ~value,  ~unit,
    2010L, 2848L,          "production",      700e6,   "tonnes",
    2010L, 2848L,          "import",          190e6,   "tonnes",
    2010L, 2848L,          "export",          100e6,   "tonnes",
    2010L, 2848L,          "domestic_supply", 790e6,   "tonnes",
    2010L, 2848L,          "food",            500e6,   "tonnes",
    2010L, 2848L,          "feed",            80e6,    "tonnes",
    2010L, 2848L,          "processing",      210e6,   "tonnes",
    2010L, 2848L,          "other_uses",      8e6,     "tonnes",
    2010L, 2848L,          "residuals",       -8e6,    "tonnes",
    2011L, 2848L,          "production",      720e6,   "tonnes",
    2011L, 2848L,          "import",          200e6,   "tonnes",
    2011L, 2848L,          "export",          100e6,   "tonnes",
    2011L, 2848L,          "domestic_supply", 820e6,   "tonnes",
    2011L, 2848L,          "food",            510e6,   "tonnes",
    2011L, 2848L,          "feed",            90e6,    "tonnes",
    2011L, 2848L,          "processing",      220e6,   "tonnes"
  )
  milk_old <- tibble::tribble(
    ~year, ~item_cbs_code, ~element,          ~value,  ~unit,
    2010L, 2848L,          "production",      700e6,   "tonnes",
    2010L, 2848L,          "import",          95e6,    "tonnes",
    2010L, 2848L,          "export",          105e6,   "tonnes",
    2010L, 2848L,          "domestic_supply", 690e6,   "tonnes",
    2010L, 2848L,          "food",            600e6,   "tonnes",
    2010L, 2848L,          "feed",            75e6,    "tonnes",
    2010L, 2848L,          "other_uses",      15e6,    "tonnes",
    2011L, 2848L,          "production",      720e6,   "tonnes",
    2011L, 2848L,          "import",          105e6,   "tonnes",
    2011L, 2848L,          "export",          105e6,   "tonnes",
    2011L, 2848L,          "domestic_supply", 720e6,   "tonnes",
    2011L, 2848L,          "food",            630e6,   "tonnes",
    2011L, 2848L,          "feed",            75e6,    "tonnes",
    2011L, 2848L,          "other_uses",      15e6,    "tonnes"
  )

  el <- whep:::.diagnose_fbs_item_elements(
    fbs_new = milk_new,
    item_cbs_code = 2848L,
    fbs_old = milk_old,
    overlap_years = 2010:2013
  )

  expect_equal(el$annual$year, c(2010L, 2011L))
  expect_equal(el$annual$import_export_ratio, c(1.9, 2.0))
  expect_equal(el$annual$residuals, c(-8e6, 0))

  d <- el$overlap_delta
  get_delta <- function(nm) d$delta[d$element == nm]
  expect_equal(get_delta("import"), 95e6)
  expect_equal(get_delta("export"), -5e6)
  expect_equal(get_delta("domestic_supply"), 100e6)
  expect_equal(get_delta("processing"), 215e6)
  expect_equal(get_delta("food"), -110e6)
  expect_equal(get_delta("feed"), 10e6)
  # Residuals reported only in 2010 (-8e6) divided across both active years -> -4e6
  expect_equal(get_delta("residuals"), -4e6)
  expect_equal(get_delta("other_uses"), -11e6)

  # Supply-use delta identity holds over overlap means
  use_deltas <- sum(
    d$delta[
      d$element %in% c("food", "feed", "processing", "other_uses", "residuals")
    ]
  )
  expect_equal(use_deltas, get_delta("domestic_supply"))
})

test_that("diagnostic aborts loudly on schema, unit, and argument faults", {
  df <- .cbs_diag_fixture_new()

  expect_error(
    whep:::.diagnose_fbs_trade_imbalance(dplyr::select(df, -"value")),
    class = "whep_cbs_trade_diag_missing_cols"
  )
  expect_error(
    whep:::.diagnose_fbs_trade_imbalance("not_a_df"),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep:::.diagnose_fbs_trade_imbalance(df, ratio_bounds = c(1.2, 0.8)),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep:::.diagnose_fbs_trade_imbalance(df, excess_threshold = -1),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep:::.diagnose_fbs_item_elements(df, item_cbs_code = NA_real_),
    class = "whep_cbs_trade_diag_invalid_arg"
  )

  mixed_units <- dplyr::mutate(
    df,
    unit = dplyr::if_else(.data$item_cbs_code == 2848L, "tonnes", "1000 t")
  )
  expect_error(whep:::.diagnose_fbs_trade_imbalance(mixed_units))

  old_kt <- dplyr::mutate(.cbs_diag_fixture_old(), unit = "1000 t")
  expect_error(
    whep:::.diagnose_fbs_trade_imbalance(df, fbs_old = old_kt),
    class = "whep_cbs_trade_diag_unit_mismatch"
  )
})

# -- Offline fixture tests for diagnose_fbs_trade_mechanisms() (whep#1584) ----

.cbs_mech_fixture_all <- function() {
  # Six items in one fixture covering all five whep#1584 mechanism classes plus
  # a balanced control (2633). All volumes are in tonnes.
  fbs_new <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,                 ~element,     ~value,  ~unit,
    # 2605 Vegetables-like: 4 polities x 2 years, fresh=1x both sides,
    # processed=4x import vs 1x export -> processed_import_inflation, food
    2010L, "AAA-1900-2025", 2605L,          "Vegetables, Other",       "import",     22e6,    "tonnes",
    2010L, "AAA-1900-2025", 2605L,          "Vegetables, Other",       "food",       22e6,    "tonnes",
    2010L, "BBB-1900-2025", 2605L,          "Vegetables, Other",       "import",     14e6,    "tonnes",
    2010L, "BBB-1900-2025", 2605L,          "Vegetables, Other",       "food",       14e6,    "tonnes",
    2010L, "CCC-1900-2025", 2605L,          "Vegetables, Other",       "import",     16e6,    "tonnes",
    2010L, "CCC-1900-2025", 2605L,          "Vegetables, Other",       "food",       16e6,    "tonnes",
    2010L, "CCC-1900-2025", 2605L,          "Vegetables, Other",       "export",     12e6,    "tonnes",
    2010L, "DDD-1900-2025", 2605L,          "Vegetables, Other",       "export",     16e6,    "tonnes",
    2011L, "AAA-1900-2025", 2605L,          "Vegetables, Other",       "import",     27e6,    "tonnes",
    2011L, "AAA-1900-2025", 2605L,          "Vegetables, Other",       "food",       27e6,    "tonnes",
    2011L, "BBB-1900-2025", 2605L,          "Vegetables, Other",       "import",     20e6,    "tonnes",
    2011L, "BBB-1900-2025", 2605L,          "Vegetables, Other",       "food",       20e6,    "tonnes",
    2011L, "CCC-1900-2025", 2605L,          "Vegetables, Other",       "import",     14e6,    "tonnes",
    2011L, "CCC-1900-2025", 2605L,          "Vegetables, Other",       "food",       14e6,    "tonnes",
    2011L, "CCC-1900-2025", 2605L,          "Vegetables, Other",       "export",     15e6,    "tonnes",
    2011L, "DDD-1900-2025", 2605L,          "Vegetables, Other",       "export",     18e6,    "tonnes",
    # 2532 Cassava-like: 2 starch-inflated importers booking into other_uses
    # plus a large domestic food producer -> import_excess_non_food
    2010L, "TWN-1945-2025", 2532L,          "Cassava and products",    "import",     5.7e6,   "tonnes",
    2010L, "TWN-1945-2025", 2532L,          "Cassava and products",    "other_uses", 5.7e6,   "tonnes",
    2010L, "MYS-1965-2025", 2532L,          "Cassava and products",    "import",     3.5e6,   "tonnes",
    2010L, "MYS-1965-2025", 2532L,          "Cassava and products",    "other_uses", 3.46e6,  "tonnes",
    2010L, "MYS-1965-2025", 2532L,          "Cassava and products",    "food",       0.04e6,  "tonnes",
    2010L, "CHN-1950-2025", 2532L,          "Cassava and products",    "import",     20.0e6,  "tonnes",
    2010L, "CHN-1950-2025", 2532L,          "Cassava and products",    "feed",       18.0e6,  "tonnes",
    2010L, "CHN-1950-2025", 2532L,          "Cassava and products",    "food",       2.0e6,   "tonnes",
    2010L, "THA-1909-2025", 2532L,          "Cassava and products",    "export",     21.0e6,  "tonnes",
    2010L, "THA-1909-2025", 2532L,          "Cassava and products",    "food",       30.0e6,  "tonnes",
    # 2562 Palm-kernel-like: single-polity spike (NGA 95% of imports & jump)
    2010L, "NGA-1961-2025", 2562L,          "Palm kernels",            "import",     0.515e6, "tonnes",
    2010L, "NGA-1961-2025", 2562L,          "Palm kernels",            "processing", 0.515e6, "tonnes",
    2010L, "NGA-1961-2025", 2562L,          "Palm kernels",            "export",     0.010e6, "tonnes",
    2010L, "PHL-1800-2025", 2562L,          "Palm kernels",            "import",     0.028e6, "tonnes",
    2010L, "PHL-1800-2025", 2562L,          "Palm kernels",            "processing", 0.028e6, "tonnes",
    # 2616 Plantain-like: upstream fresh trade itself is 1.5x, 1:1 passthrough
    2010L, "USA-1959-2025", 2616L,          "Plantains",               "import",     0.30e6,  "tonnes",
    2010L, "USA-1959-2025", 2616L,          "Plantains",               "food",       0.30e6,  "tonnes",
    2010L, "NLD-1830-2025", 2616L,          "Plantains",               "import",     0.20e6,  "tonnes",
    2010L, "NLD-1830-2025", 2616L,          "Plantains",               "food",       0.20e6,  "tonnes",
    2010L, "ESP-1800-2025", 2616L,          "Plantains",               "import",     0.12e6,  "tonnes",
    2010L, "ESP-1800-2025", 2616L,          "Plantains",               "food",       0.12e6,  "tonnes",
    2010L, "COL-1922-2025", 2616L,          "Plantains",               "export",     0.20e6,  "tonnes",
    2010L, "GTM-1821-2025", 2616L,          "Plantains",               "export",     0.15e6,  "tonnes",
    # 2518 Sorghum-like: exports > imports because JPN & SUD are absent
    2010L, "MEX-1848-2025", 2518L,          "Sorghum and products",    "import",     4.6e6,   "tonnes",
    2010L, "MEX-1848-2025", 2518L,          "Sorghum and products",    "feed",       4.6e6,   "tonnes",
    2010L, "USA-1959-2025", 2518L,          "Sorghum and products",    "export",     4.5e6,   "tonnes",
    2010L, "ARG-1902-2025", 2518L,          "Sorghum and products",    "export",     1.8e6,   "tonnes",
    # 2633 Balanced control
    2010L, "AAA-1900-2025", 2633L,          "Cocoa Beans",             "import",     2.0e6,   "tonnes",
    2010L, "AAA-1900-2025", 2633L,          "Cocoa Beans",             "food",       2.0e6,   "tonnes",
    2010L, "BBB-1900-2025", 2633L,          "Cocoa Beans",             "export",     2.0e6,   "tonnes"
  )

  fbs_old <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,  ~unit,
    # 2605 closed in old vintage
    2010L, "AAA-1900-2025", 2605L,          "import",     10e6,    "tonnes",
    2010L, "BBB-1900-2025", 2605L,          "import",     8e6,     "tonnes",
    2010L, "CCC-1900-2025", 2605L,          "import",     10e6,    "tonnes",
    2010L, "CCC-1900-2025", 2605L,          "export",     12e6,    "tonnes",
    2010L, "DDD-1900-2025", 2605L,          "export",     16e6,    "tonnes",
    # 2532: CHN unchanged (jump = 0); TWN & MYS jumped ~4x in new
    2010L, "TWN-1945-2025", 2532L,          "import",     1.2e6,   "tonnes",
    2010L, "MYS-1965-2025", 2532L,          "import",     0.9e6,   "tonnes",
    2010L, "CHN-1950-2025", 2532L,          "import",     20.0e6,  "tonnes",
    2010L, "THA-1909-2025", 2532L,          "export",     21.0e6,  "tonnes",
    # 2562: NGA was only 15 kt in old
    2010L, "NGA-1961-2025", 2562L,          "import",     0.015e6, "tonnes",
    2010L, "NGA-1961-2025", 2562L,          "export",     0.010e6, "tonnes",
    2010L, "PHL-1800-2025", 2562L,          "import",     0.005e6, "tonnes",
    # 2616: same as new on imports; PER had 0.09 Mt export
    2010L, "USA-1959-2025", 2616L,          "import",     0.30e6,  "tonnes",
    2010L, "NLD-1830-2025", 2616L,          "import",     0.20e6,  "tonnes",
    2010L, "ESP-1800-2025", 2616L,          "import",     0.12e6,  "tonnes",
    2010L, "COL-1922-2025", 2616L,          "export",     0.20e6,  "tonnes",
    2010L, "GTM-1821-2025", 2616L,          "export",     0.15e6,  "tonnes",
    2010L, "PER-1942-2025", 2616L,          "export",     0.09e6,  "tonnes",
    # 2518: JPN (1.6 Mt) and SUD (0.44 Mt) present in old, absent in new!
    2010L, "MEX-1848-2025", 2518L,          "import",     4.6e6,   "tonnes",
    2010L, "JPN-1952-2025", 2518L,          "import",     1.6e6,   "tonnes",
    2010L, "SUD-1956-2011", 2518L,          "import",     0.44e6,  "tonnes",
    2010L, "USA-1959-2025", 2518L,          "export",     4.5e6,   "tonnes",
    2010L, "ARG-1902-2025", 2518L,          "export",     1.8e6,   "tonnes"
  )

  trade_totals <- tibble::tribble(
    ~year, ~polity_code,    ~item_trade_code, ~element, ~value,  ~unit,
    # 2605: fresh (358) passes 1x both sides; processed (471) passes 4x imp vs 1x exp
    2010L, "AAA-1900-2025", 358L,             "import", 6e6,     "tonnes",
    2010L, "AAA-1900-2025", 471L,             "import", 4e6,     "tonnes",
    2010L, "BBB-1900-2025", 358L,             "import", 6e6,     "tonnes",
    2010L, "BBB-1900-2025", 471L,             "import", 2e6,     "tonnes",
    2010L, "CCC-1900-2025", 358L,             "import", 8e6,     "tonnes",
    2010L, "CCC-1900-2025", 471L,             "import", 2e6,     "tonnes",
    2010L, "CCC-1900-2025", 358L,             "export", 8e6,     "tonnes",
    2010L, "CCC-1900-2025", 471L,             "export", 4e6,     "tonnes",
    2010L, "DDD-1900-2025", 358L,             "export", 12e6,    "tonnes",
    2010L, "DDD-1900-2025", 471L,             "export", 4e6,     "tonnes",
    2011L, "AAA-1900-2025", 358L,             "import", 7e6,     "tonnes",
    2011L, "AAA-1900-2025", 471L,             "import", 5e6,     "tonnes",
    2011L, "BBB-1900-2025", 358L,             "import", 4e6,     "tonnes",
    2011L, "BBB-1900-2025", 471L,             "import", 4e6,     "tonnes",
    2011L, "CCC-1900-2025", 358L,             "import", 10e6,    "tonnes",
    2011L, "CCC-1900-2025", 471L,             "import", 1e6,     "tonnes",
    2011L, "CCC-1900-2025", 358L,             "export", 9e6,     "tonnes",
    2011L, "CCC-1900-2025", 471L,             "export", 6e6,     "tonnes",
    2011L, "DDD-1900-2025", 358L,             "export", 14e6,    "tonnes",
    2011L, "DDD-1900-2025", 471L,             "export", 4e6,     "tonnes",
    # 2532 Cassava starch (129) & dry (128)
    2010L, "TWN-1945-2025", 129L,             "import", 0.29e6,  "tonnes",
    2010L, "MYS-1965-2025", 129L,             "import", 0.18e6,  "tonnes",
    2010L, "CHN-1950-2025", 128L,             "import", 6.50e6,  "tonnes",
    2010L, "THA-1909-2025", 128L,             "export", 6.50e6,  "tonnes",
    2010L, "THA-1909-2025", 129L,             "export", 0.47e6,  "tonnes",
    # 2616 Plantains (489): raw itself is 0.62 vs 0.44 Mt (1.41x)
    2010L, "USA-1959-2025", 489L,             "import", 0.30e6,  "tonnes",
    2010L, "NLD-1830-2025", 489L,             "import", 0.20e6,  "tonnes",
    2010L, "ESP-1800-2025", 489L,             "import", 0.12e6,  "tonnes",
    2010L, "COL-1922-2025", 489L,             "export", 0.20e6,  "tonnes",
    2010L, "GTM-1821-2025", 489L,             "export", 0.15e6,  "tonnes",
    2010L, "PER-1942-2025", 489L,             "export", 0.09e6,  "tonnes",
    # 2518 Sorghum (83): raw closes tightly (6.64 vs 6.30 Mt)
    2010L, "MEX-1848-2025", 83L,              "import", 4.60e6,  "tonnes",
    2010L, "JPN-1952-2025", 83L,              "import", 1.60e6,  "tonnes",
    2010L, "SUD-1956-2011", 83L,              "import", 0.44e6,  "tonnes",
    2010L, "USA-1959-2025", 83L,              "export", 4.50e6,  "tonnes",
    2010L, "ARG-1902-2025", 83L,              "export", 1.80e6,  "tonnes"
  )

  trade_map <- tibble::tribble(
    ~item_cbs_code, ~item_trade_code, ~trade_class,
    2605L,          358L,             "fresh",
    2605L,          471L,             "processed",
    2532L,          128L,             "starch_derived",
    2532L,          129L,             "starch_derived",
    2616L,          489L,             "fresh",
    2518L,          83L,              "fresh"
  )

  list(
    fbs_new = fbs_new,
    fbs_old = fbs_old,
    trade_totals = trade_totals,
    trade_map = trade_map
  )
}

test_that("diagnose_fbs_trade_mechanisms classifies all five mechanisms", {
  fx <- .cbs_mech_fixture_all()
  res <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fx$fbs_new,
    fbs_old = fx$fbs_old,
    trade_totals = fx$trade_totals,
    trade_map = fx$trade_map
  )

  expect_named(res, c("summary", "polities", "trade_classes", "destinies"))
  s <- res$summary
  mech <- stats::setNames(s$mechanism, as.character(s$item_cbs_code))

  expect_equal(mech[["2605"]], "processed_import_inflation")
  expect_equal(mech[["2532"]], "import_excess_non_food")
  expect_equal(mech[["2562"]], "single_country_spike")
  expect_equal(mech[["2616"]], "import_excess_fresh_asymmetry")
  expect_equal(mech[["2518"]], "export_excess")
  expect_equal(mech[["2633"]], "balanced")

  # 2605: exact recovery of fresh=1x both sides & processed=4x vs 1x
  veg_row <- s[s$item_cbs_code == 2605L, ]
  expect_equal(veg_row$fresh_import_factor, 1, tolerance = 1e-6)
  expect_equal(veg_row$fresh_export_factor, 1, tolerance = 1e-6)
  expect_equal(veg_row$processed_import_factor, 4, tolerance = 1e-6)
  expect_equal(veg_row$processed_export_factor, 1, tolerance = 1e-6)
  expect_equal(veg_row$fd_fresh_factor_ratio, 1, tolerance = 1e-6)
  expect_equal(veg_row$fd_proc_factor_ratio, 4, tolerance = 1e-6)
  expect_equal(veg_row$dominant_destiny, "food")

  # 2532: importer-weighted non-food share reflects TWN/MYS other_uses (>99%),
  # not THA's 30 Mt domestic food
  cas_row <- s[s$item_cbs_code == 2532L, ]
  expect_gt(cas_row$non_food_share, 0.98)
  expect_equal(cas_row$dominant_destiny, "other_uses")
  expect_equal(cas_row$top_polity_code, "TWN-1945-2025")

  # 2562: NGA dominates both total imports and overlap jump (>94%)
  pk_row <- s[s$item_cbs_code == 2562L, ]
  expect_gt(pk_row$top_import_share, 0.94)
  expect_gt(pk_row$top_jump_share, 0.94)
  expect_equal(pk_row$top_polity_code, "NGA-1961-2025")
  expect_equal(pk_row$dominant_destiny, "processing")

  # 2616: raw fresh trade itself is >1.4x and PER missing export gap is surfaced
  pl_row <- s[s$item_cbs_code == 2616L, ]
  expect_equal(pl_row$raw_pooled_ratio, 0.62 / 0.44, tolerance = 1e-6)
  expect_equal(pl_row$missing_polity_export_gap, 0.09e6)

  # 2518: missing polities (JPN 1.6 Mt + SUD 0.44 Mt) account for 2.04 Mt gap
  sg_row <- s[s$item_cbs_code == 2518L, ]
  expect_equal(sg_row$missing_polity_import_gap, 2.04e6)
  expect_equal(sg_row$top_polity_code, "JPN-1952-2025")
  absent_sg <- dplyr::filter(
    res$polities,
    .data$item_cbs_code == 2518L,
    !.data$in_fbs_new
  )
  expect_setequal(absent_sg$polity_code, c("JPN-1952-2025", "SUD-1956-2011"))

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(s, "mechanism")
    pointblank::expect_col_exists(res$polities, "polity_code")
    pointblank::expect_col_vals_not_null(s, "mechanism")
    pointblank::expect_col_vals_in_set(
      s,
      "mechanism",
      c(
        "balanced",
        "export_excess",
        "single_country_spike",
        "import_excess_non_food",
        "import_excess_fresh_asymmetry",
        "processed_import_inflation",
        "import_excess_unclassified"
      )
    )
  }
})

test_that("first-difference de-confounding resolves cross-sectional fresh bias", {
  # Build a 2-year fixture where fresh and processed are correlated across
  # countries in levels, while year-to-year changes move independently with
  # true factors fresh = 1x (both sides) and processed = 5x import vs 1x export.
  tr <- tibble::tribble(
    ~year, ~polity_code,    ~item_trade_code, ~element, ~value,
    2010L, "AAA-1900-2025", 358L,             "import", 100,
    2010L, "AAA-1900-2025", 471L,             "import", 50,
    2010L, "BBB-1900-2025", 358L,             "import", 200,
    2010L, "BBB-1900-2025", 471L,             "import", 100,
    2010L, "CCC-1900-2025", 358L,             "import", 300,
    2010L, "CCC-1900-2025", 471L,             "import", 150,
    2011L, "AAA-1900-2025", 358L,             "import", 140,
    2011L, "AAA-1900-2025", 471L,             "import", 50,
    2011L, "BBB-1900-2025", 358L,             "import", 200,
    2011L, "BBB-1900-2025", 471L,             "import", 130,
    2011L, "CCC-1900-2025", 358L,             "import", 320,
    2011L, "CCC-1900-2025", 471L,             "import", 170,
    2010L, "DDD-1900-2025", 358L,             "export", 300,
    2010L, "DDD-1900-2025", 471L,             "export", 150,
    2010L, "EEE-1900-2025", 358L,             "export", 300,
    2010L, "EEE-1900-2025", 471L,             "export", 150,
    2011L, "DDD-1900-2025", 358L,             "export", 340,
    2011L, "DDD-1900-2025", 471L,             "export", 150,
    2011L, "EEE-1900-2025", 358L,             "export", 320,
    2011L, "EEE-1900-2025", 471L,             "export", 200
  )
  fbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2605L,          "import", 100 + 5 * 50,
    2010L, "AAA-1900-2025", 2605L,          "food",   350,
    2010L, "BBB-1900-2025", 2605L,          "import", 200 + 5 * 100,
    2010L, "BBB-1900-2025", 2605L,          "food",   700,
    2010L, "CCC-1900-2025", 2605L,          "import", 300 + 5 * 150,
    2010L, "CCC-1900-2025", 2605L,          "food",   1050,
    2011L, "AAA-1900-2025", 2605L,          "import", 140 + 5 * 50,
    2011L, "AAA-1900-2025", 2605L,          "food",   390,
    2011L, "BBB-1900-2025", 2605L,          "import", 200 + 5 * 130,
    2011L, "BBB-1900-2025", 2605L,          "food",   850,
    2011L, "CCC-1900-2025", 2605L,          "import", 320 + 5 * 170,
    2011L, "CCC-1900-2025", 2605L,          "food",   1170,
    2010L, "DDD-1900-2025", 2605L,          "export", 300 + 150,
    2010L, "EEE-1900-2025", 2605L,          "export", 300 + 150,
    2011L, "DDD-1900-2025", 2605L,          "export", 340 + 150,
    2011L, "EEE-1900-2025", 2605L,          "export", 320 + 200
  )
  tmap <- tibble::tribble(
    ~item_cbs_code, ~item_trade_code, ~trade_class,
    2605L,          358L,             "fresh",
    2605L,          471L,             "processed"
  )

  res <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fbs,
    trade_totals = tr,
    trade_map = tmap,
    options = list(excess_threshold = 0, spike_share = 0.80)
  )
  s <- res$summary
  expect_equal(s$mechanism, "processed_import_inflation")
  expect_equal(s$fd_fresh_factor_ratio, 1, tolerance = 1e-6)
  expect_equal(s$fd_proc_factor_ratio, 5, tolerance = 1e-6)
})

test_that("reporting_polity_code, default trade_map, options$items, and empty inputs work", {
  fx <- .cbs_mech_fixture_all()
  fn_rep <- dplyr::rename(fx$fbs_new, reporting_polity_code = "polity_code")
  tr_rep <- dplyr::rename(
    fx$trade_totals,
    reporting_polity_code = "polity_code"
  )

  # Default trade_map built from cbs_trade_codes + items filter
  res <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fn_rep,
    trade_totals = tr_rep,
    options = list(items = c(2518L, 2616L))
  )
  expect_setequal(res$summary$item_cbs_code, c(2518L, 2616L))
  expect_true("polity_code" %in% names(res$polities))
  expect_equal(
    res$summary$mechanism[res$summary$item_cbs_code == 2518L],
    "export_excess"
  )
  expect_equal(
    res$summary$mechanism[res$summary$item_cbs_code == 2616L],
    "import_excess_fresh_asymmetry"
  )

  # Unclassified import excess when no trade_totals, balanced spread, food
  uncl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2605L,          "import", 3e6,
    2010L, "AAA-1900-2025", 2605L,          "food",   3e6,
    2010L, "BBB-1900-2025", 2605L,          "import", 3e6,
    2010L, "BBB-1900-2025", 2605L,          "food",   3e6,
    2010L, "CCC-1900-2025", 2605L,          "import", 3e6,
    2010L, "CCC-1900-2025", 2605L,          "food",   3e6,
    2010L, "DDD-1900-2025", 2605L,          "export", 4e6
  )
  res_u <- whep::diagnose_fbs_trade_mechanisms(uncl)
  expect_equal(res_u$summary$mechanism, "import_excess_unclassified")

  # Empty inputs return typed zero-row frames with zero warnings
  empty_fbs <- fx$fbs_new[0L, ]
  empty_tr <- fx$trade_totals[0L, ]
  expect_no_warning(
    res_e <- whep::diagnose_fbs_trade_mechanisms(
      fbs_new = empty_fbs,
      fbs_old = empty_fbs,
      trade_totals = empty_tr,
      trade_map = fx$trade_map
    )
  )
  expect_equal(nrow(res_e$summary), 0L)
  expect_equal(nrow(res_e$polities), 0L)
  expect_equal(nrow(res_e$trade_classes), 0L)
  expect_equal(nrow(res_e$destinies), 0L)
  expect_true(all(c("mechanism", "top_polity_code") %in% names(res_e$summary)))
  expect_true("import_over_raw" %in% names(res_e$polities))
})

test_that("diagnose_fbs_trade_mechanisms aborts on missing cols and bad args", {
  fx <- .cbs_mech_fixture_all()

  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      dplyr::select(fx$fbs_new, -"polity_code")
    ),
    class = "whep_cbs_trade_diag_missing_cols"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      trade_totals = dplyr::select(fx$trade_totals, -"item_trade_code")
    ),
    class = "whep_cbs_trade_diag_missing_cols"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      trade_totals = fx$trade_totals,
      trade_map = dplyr::select(fx$trade_map, -"trade_class")
    ),
    class = "whep_cbs_trade_diag_missing_cols"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      trade_totals = dplyr::mutate(fx$trade_totals, unit = "1000 t")
    ),
    class = "whep_cbs_trade_diag_unit_mismatch"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      options = list(unknown_knob = 1)
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      options = list(spike_share = 0)
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      options = list(factor_ratio = 0.8)
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      trade_totals = "not_a_df"
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
})

test_that("diagnose_fbs_trade_mechanisms preserves restricted provenance without selfref", {
  fx <- .cbs_mech_fixture_all()
  r_new <- whep::whep_carry_access(
    dplyr::mutate(fx$fbs_new, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  res <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = r_new,
    fbs_old = fx$fbs_old,
    trade_totals = fx$trade_totals,
    trade_map = fx$trade_map
  )
  for (tbl in res) {
    expect_s3_class(tbl, "whep_restricted_tbl")
    expect_identical(whep::whep_data_access(tbl), "restricted")
    expect_null(attr(tbl, ".internal.selfref"))
  }

  res_emp <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = r_new[0L, ],
    fbs_old = fx$fbs_old[0L, ],
    trade_totals = fx$trade_totals[0L, ],
    trade_map = fx$trade_map
  )
  for (tbl in res_emp) {
    expect_s3_class(tbl, "whep_restricted_tbl")
    expect_identical(whep::whep_data_access(tbl), "restricted")
    expect_null(attr(tbl, ".internal.selfref"))
  }

  res_pub <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fx$fbs_new,
    fbs_old = fx$fbs_old,
    trade_totals = fx$trade_totals,
    trade_map = fx$trade_map
  )
  for (tbl in res_pub) {
    expect_identical(whep::whep_data_access(tbl), "unknown")
    expect_null(attr(tbl, ".internal.selfref"))
  }
})

test_that("default trade classification marks raw oil and sugar crops fresh", {
  raw_codes <- c(156L, 157L, 161L, 254L, 265L, 339L)
  raw_rows <- whep::cbs_trade_codes |>
    dplyr::filter(as.integer(.data$item_code_trade) %in% .env$raw_codes)
  expect_setequal(as.integer(raw_rows$item_code_trade), raw_codes)

  raw_cls <- whep:::.cbs_mech_trade_class(
    raw_rows$item_trade,
    as.integer(raw_rows$item_code_trade)
  )
  expect_identical(raw_cls, rep("fresh", length(raw_codes)))

  # Label regex itself must not collide even when no FAOSTAT code is given
  raw_lbl_cls <- whep:::.cbs_mech_trade_class(
    raw_rows$item_trade,
    rep(NA_integer_, nrow(raw_rows))
  )
  expect_identical(raw_lbl_cls, rep("fresh", length(raw_codes)))

  # Existing raw carve-outs and other primary crops stay fresh
  keep_fresh <- c(256L, 260L, 403L, 460L, 661L)
  fresh_rows <- whep::cbs_trade_codes |>
    dplyr::filter(as.integer(.data$item_code_trade) %in% .env$keep_fresh)
  expect_identical(
    whep:::.cbs_mech_trade_class(
      fresh_rows$item_trade,
      as.integer(fresh_rows$item_code_trade)
    ),
    rep("fresh", nrow(fresh_rows))
  )

  # Genuine processed oils and sugars remain processed
  oil_codes <- c(
    60L,
    237L,
    244L,
    252L,
    257L,
    258L,
    261L,
    266L,
    268L,
    271L,
    274L,
    331L,
    340L,
    737L,
    753L,
    887L,
    1168L,
    1221L,
    1273L,
    1274L,
    1275L
  )
  sugar_codes <- c(
    158L,
    159L,
    160L,
    162L,
    163L,
    164L,
    167L,
    168L,
    171L,
    625L
  )
  proc_rows <- whep::cbs_trade_codes |>
    dplyr::filter(
      as.integer(.data$item_code_trade) %in% c(.env$oil_codes, .env$sugar_codes)
    )
  expect_identical(
    whep:::.cbs_mech_trade_class(
      proc_rows$item_trade,
      as.integer(proc_rows$item_code_trade)
    ),
    rep("processed", nrow(proc_rows))
  )

  # Oilcakes, flours, ricebran oil, and pastes remain starch_derived
  starch_codes <- c(36L, 238L, 341L, 343L, 391L)
  starch_rows <- whep::cbs_trade_codes |>
    dplyr::filter(as.integer(.data$item_code_trade) %in% .env$starch_codes)
  expect_identical(
    whep:::.cbs_mech_trade_class(
      starch_rows$item_trade,
      as.integer(starch_rows$item_code_trade)
    ),
    rep("starch_derived", nrow(starch_rows))
  )

  # Empty and NA label edge cases
  expect_identical(
    whep:::.cbs_mech_trade_class(character(0), integer(0)),
    character(0)
  )
  expect_identical(
    whep:::.cbs_mech_trade_class(NA_character_, NA_integer_),
    "fresh"
  )

  # Default map has no NA keys and classifies mapped raw vs processed items
  dm <- whep:::.cbs_mech_default_map()
  expect_false(anyNA(dm$item_cbs_code))
  expect_false(anyNA(dm$item_trade_code))
  expect_false(anyNA(dm$trade_class))

  dm_raw_codes <- c(156L, 157L, 161L, 265L, 339L)
  dm_raw <- dplyr::filter(dm, .data$item_trade_code %in% .env$dm_raw_codes)
  expect_setequal(dm_raw$item_trade_code, dm_raw_codes)
  expect_identical(dm_raw$trade_class, rep("fresh", length(dm_raw_codes)))

  dm_oil <- dplyr::filter(
    dm,
    .data$item_trade_code %in% c(237L, 257L, 261L, 266L, 340L, 1168L, 1273L)
  )
  expect_identical(dm_oil$trade_class, rep("processed", nrow(dm_oil)))

  dm_sugar <- dplyr::filter(
    dm,
    .data$item_trade_code %in% c(158L, 159L, 160L, 162L, 163L, 164L, 167L)
  )
  expect_identical(dm_sugar$trade_class, rep("processed", nrow(dm_sugar)))
})

test_that("diagnose_fbs_trade_mechanisms routes raw oilseeds and sugar crops as fresh", {
  fbs_raw <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,
    # 2570 Oilcrops, Other: raw oilseeds 265 + 339 with 1.5x fresh asymmetry
    2010L, "AAA-1900-2025", 2570L,          "import", 0.30e6, "tonnes",
    2010L, "AAA-1900-2025", 2570L,          "food",   0.30e6, "tonnes",
    2010L, "BBB-1900-2025", 2570L,          "import", 0.30e6, "tonnes",
    2010L, "BBB-1900-2025", 2570L,          "food",   0.30e6, "tonnes",
    2010L, "CCC-1900-2025", 2570L,          "import", 0.30e6, "tonnes",
    2010L, "CCC-1900-2025", 2570L,          "food",   0.30e6, "tonnes",
    2010L, "DDD-1900-2025", 2570L,          "export", 0.30e6, "tonnes",
    2010L, "EEE-1900-2025", 2570L,          "export", 0.30e6, "tonnes",
    # 2536 Sugar cane (156) with 1.5x fresh asymmetry
    2010L, "AAA-1900-2025", 2536L,          "import", 0.30e6, "tonnes",
    2010L, "AAA-1900-2025", 2536L,          "food",   0.30e6, "tonnes",
    2010L, "BBB-1900-2025", 2536L,          "import", 0.30e6, "tonnes",
    2010L, "BBB-1900-2025", 2536L,          "food",   0.30e6, "tonnes",
    2010L, "CCC-1900-2025", 2536L,          "import", 0.30e6, "tonnes",
    2010L, "CCC-1900-2025", 2536L,          "food",   0.30e6, "tonnes",
    2010L, "DDD-1900-2025", 2536L,          "export", 0.30e6, "tonnes",
    2010L, "EEE-1900-2025", 2536L,          "export", 0.30e6, "tonnes",
    # 2537 Sugar beet (157)
    2010L, "AAA-1900-2025", 2537L,          "import", 0.20e6, "tonnes",
    2010L, "AAA-1900-2025", 2537L,          "food",   0.20e6, "tonnes",
    2010L, "BBB-1900-2025", 2537L,          "export", 0.20e6, "tonnes",
    # 2543 Sweeteners, Other via raw Sugar crops nes (161)
    2010L, "AAA-1900-2025", 2543L,          "import", 0.20e6, "tonnes",
    2010L, "AAA-1900-2025", 2543L,          "food",   0.20e6, "tonnes",
    2010L, "BBB-1900-2025", 2543L,          "export", 0.20e6, "tonnes",
    # 2542 Sugar (Raw Equivalent) via processed refined/raw centrifugal sugar
    2010L, "AAA-1900-2025", 2542L,          "import", 0.40e6, "tonnes",
    2010L, "AAA-1900-2025", 2542L,          "food",   0.40e6, "tonnes",
    2010L, "BBB-1900-2025", 2542L,          "export", 0.40e6, "tonnes"
  )

  tr_raw <- tibble::tribble(
    ~year, ~polity_code,    ~item_trade_code, ~element, ~value, ~unit,
    # 2570: Castor oil seed (265) + Oilseeds nes (339)
    2010L, "AAA-1900-2025", 265L,             "import", 0.30e6, "tonnes",
    2010L, "BBB-1900-2025", 339L,             "import", 0.30e6, "tonnes",
    2010L, "CCC-1900-2025", 339L,             "import", 0.30e6, "tonnes",
    2010L, "DDD-1900-2025", 265L,             "export", 0.30e6, "tonnes",
    2010L, "EEE-1900-2025", 339L,             "export", 0.30e6, "tonnes",
    # 2536: Sugar cane (156)
    2010L, "AAA-1900-2025", 156L,             "import", 0.30e6, "tonnes",
    2010L, "BBB-1900-2025", 156L,             "import", 0.30e6, "tonnes",
    2010L, "CCC-1900-2025", 156L,             "import", 0.30e6, "tonnes",
    2010L, "DDD-1900-2025", 156L,             "export", 0.30e6, "tonnes",
    2010L, "EEE-1900-2025", 156L,             "export", 0.30e6, "tonnes",
    # 2537: Sugar beet (157)
    2010L, "AAA-1900-2025", 157L,             "import", 0.20e6, "tonnes",
    2010L, "BBB-1900-2025", 157L,             "export", 0.20e6, "tonnes",
    # 2543: Sugar crops nes (161)
    2010L, "AAA-1900-2025", 161L,             "import", 0.20e6, "tonnes",
    2010L, "BBB-1900-2025", 161L,             "export", 0.20e6, "tonnes",
    # 2542: Sugar, cane, raw, centrifugal (158) + Sugar refined (164)
    2010L, "AAA-1900-2025", 158L,             "import", 0.20e6, "tonnes",
    2010L, "AAA-1900-2025", 164L,             "import", 0.20e6, "tonnes",
    2010L, "BBB-1900-2025", 158L,             "export", 0.20e6, "tonnes",
    2010L, "BBB-1900-2025", 164L,             "export", 0.20e6, "tonnes"
  )

  res <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fbs_raw,
    trade_totals = tr_raw
  )

  tc <- stats::setNames(
    res$trade_classes$trade_class,
    as.character(res$trade_classes$item_cbs_code)
  )
  expect_identical(tc[["2570"]], "fresh")
  expect_identical(tc[["2536"]], "fresh")
  expect_identical(tc[["2537"]], "fresh")
  expect_identical(tc[["2543"]], "fresh")
  expect_identical(tc[["2542"]], "processed")

  sm <- res$summary
  expect_equal(sm$raw_fresh_share[sm$item_cbs_code == 2570L], 1)
  expect_equal(sm$raw_fresh_share[sm$item_cbs_code == 2536L], 1)
  expect_equal(sm$raw_fresh_share[sm$item_cbs_code == 2537L], 1)
  expect_equal(sm$raw_fresh_share[sm$item_cbs_code == 2543L], 1)
  expect_equal(sm$raw_fresh_share[sm$item_cbs_code == 2542L], 0)

  expect_identical(
    sm$mechanism[sm$item_cbs_code == 2570L],
    "import_excess_fresh_asymmetry"
  )
  expect_identical(
    sm$mechanism[sm$item_cbs_code == 2536L],
    "import_excess_fresh_asymmetry"
  )
})

test_that("trade diag satisfies conservation and share-sum invariants", {
  fx <- .cbs_mech_fixture_all()
  res <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fx$fbs_new,
    fbs_old = fx$fbs_old,
    trade_totals = fx$trade_totals,
    trade_map = fx$trade_map
  )

  sm <- res$summary
  pol_act <- dplyr::filter(res$polities, .data$in_fbs_new)

  # Summary algebraic identities hold per item.
  expect_equal(sm$mean_excess, sm$mean_import - sm$mean_export)
  expect_equal(sm$cum_excess, sm$mean_excess * sm$n_years)
  pos_exp <- sm$mean_export > 0
  expect_equal(
    sm$pooled_ratio[pos_exp],
    sm$mean_import[pos_exp] / sm$mean_export[pos_exp],
    tolerance = 1e-12
  )
  fin_rng <- is.finite(sm$min_ratio) &
    is.finite(sm$max_ratio) &
    is.finite(sm$pooled_ratio)
  expect_true(all(sm$min_ratio[fin_rng] <= sm$pooled_ratio[fin_rng] + 1e-12))
  expect_true(all(sm$pooled_ratio[fin_rng] <= sm$max_ratio[fin_rng] + 1e-12))

  # Polity active totals conserve summary cumulative trade exactly.
  pol_sum <- pol_act |>
    dplyr::summarise(
      tot_imp = sum(.data$import),
      tot_exp = sum(.data$export),
      tot_exc = sum(.data$excess),
      .by = "item_cbs_code"
    )
  idx <- match(sm$item_cbs_code, pol_sum$item_cbs_code)
  expect_equal(pol_sum$tot_imp[idx], sm$mean_import * sm$n_years)
  expect_equal(pol_sum$tot_exp[idx], sm$mean_export * sm$n_years)
  expect_equal(pol_sum$tot_exc[idx], sm$cum_excess)

  # Destination shares sum to 1 whenever uses are present.
  dest_sum <- res$destinies |>
    dplyr::summarise(
      tot_val = sum(.data$global_value),
      tot_gsh = sum(.data$global_share, na.rm = TRUE),
      tot_ish = sum(.data$importer_share, na.rm = TRUE),
      has_ish = any(!is.na(.data$importer_share)),
      .by = "item_cbs_code"
    )
  has_use <- dest_sum$tot_val > 0
  expect_equal(dest_sum$tot_gsh[has_use], rep(1, sum(has_use)))
  expect_equal(
    dest_sum$tot_ish[dest_sum$has_ish],
    rep(1, sum(dest_sum$has_ish))
  )
  has_nf <- !is.na(sm$food_share) & !is.na(sm$non_food_share)
  expect_equal(
    sm$food_share[has_nf] + sm$non_food_share[has_nf],
    rep(1, sum(has_nf))
  )

  # Trade-class raw shares sum to 1 and reconcile with summary raw ratios.
  tc_sum <- res$trade_classes |>
    dplyr::summarise(
      tot_sh = sum(.data$raw_share),
      tot_ri = sum(.data$raw_import),
      tot_re = sum(.data$raw_export),
      .by = "item_cbs_code"
    )
  expect_equal(tc_sum$tot_sh, rep(1, nrow(tc_sum)))
  tc_idx <- match(tc_sum$item_cbs_code, sm$item_cbs_code)
  expect_equal(
    tc_sum$tot_ri / tc_sum$tot_re,
    sm$raw_pooled_ratio[tc_idx],
    tolerance = 1e-12
  )

  # Identical fbs_new and fbs_old yield unit seam ratios and zero jumps.
  res_id <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fx$fbs_new,
    fbs_old = fx$fbs_new
  )
  id_sm <- res_id$summary
  expect_equal(id_sm$seam_import_ratio, rep(1, nrow(id_sm)))
  expect_equal(id_sm$seam_export_ratio, rep(1, nrow(id_sm)))
  expect_equal(id_sm$seam_import_jump, rep(0, nrow(id_sm)))
  expect_equal(id_sm$seam_export_jump, rep(0, nrow(id_sm)))
  expect_equal(id_sm$missing_polity_import_gap, rep(0, nrow(id_sm)))
  expect_equal(id_sm$missing_polity_export_gap, rep(0, nrow(id_sm)))
  expect_equal(res_id$destinies$overlap_delta, rep(0, nrow(res_id$destinies)))
})

test_that("trade diag is invariant to duplicates, row order, and data.table", {
  fx <- .cbs_mech_fixture_all()
  ref <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fx$fbs_new,
    fbs_old = fx$fbs_old,
    trade_totals = fx$trade_totals,
    trade_map = fx$trade_map
  )

  # Split every value row into two duplicate keys (40% + 60%) and reverse order.
  split_rows <- function(df) {
    a <- dplyr::mutate(df, value = .data$value * 0.4)
    b <- dplyr::mutate(df, value = .data$value * 0.6)
    comb <- dplyr::bind_rows(a, b)
    comb[rev(seq_len(nrow(comb))), , drop = FALSE]
  }
  res_dup <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = split_rows(fx$fbs_new),
    fbs_old = split_rows(fx$fbs_old),
    trade_totals = split_rows(fx$trade_totals),
    trade_map = fx$trade_map[rev(seq_len(nrow(fx$trade_map))), , drop = FALSE]
  )

  expect_equal(res_dup$summary, ref$summary, tolerance = 1e-10)
  expect_equal(
    dplyr::arrange(
      res_dup$polities,
      .data$item_cbs_code,
      .data$year,
      .data$polity_code
    ),
    dplyr::arrange(
      ref$polities,
      .data$item_cbs_code,
      .data$year,
      .data$polity_code
    ),
    tolerance = 1e-10
  )
  expect_equal(res_dup$trade_classes, ref$trade_classes, tolerance = 1e-10)
  expect_equal(res_dup$destinies, ref$destinies, tolerance = 1e-10)

  # data.table inputs must not be mutated and must not leak .internal.selfref.
  dt_new <- data.table::as.data.table(fx$fbs_new)
  dt_old <- data.table::as.data.table(fx$fbs_old)
  dt_tr <- data.table::as.data.table(fx$trade_totals)
  dt_map <- data.table::as.data.table(fx$trade_map)
  snap_new <- data.table::copy(dt_new)
  snap_old <- data.table::copy(dt_old)
  snap_tr <- data.table::copy(dt_tr)
  snap_map <- data.table::copy(dt_map)

  res_dt <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = dt_new,
    fbs_old = dt_old,
    trade_totals = dt_tr,
    trade_map = dt_map
  )
  expect_identical(dt_new, snap_new)
  expect_identical(dt_old, snap_old)
  expect_identical(dt_tr, snap_tr)
  expect_identical(dt_map, snap_map)
  for (tbl in res_dt) {
    expect_s3_class(tbl, "tbl_df")
    expect_null(attr(tbl, ".internal.selfref"))
  }
  expect_equal(res_dt$summary, ref$summary, tolerance = 1e-12)
})

test_that("trade diag handles single-row, NaN, zero-overlap, and unmatched trade", {
  # Single import row: ratio = Inf, flagged, 1 year.
  one_imp <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2020L, "AAA-1900-2025", 2511L,          "import", 500
  )
  res_imp <- whep::diagnose_fbs_trade_mechanisms(one_imp)
  expect_equal(nrow(res_imp$summary), 1L)
  expect_equal(res_imp$summary$n_years, 1L)
  expect_equal(res_imp$summary$pooled_ratio, Inf)
  expect_true(res_imp$summary$flagged_ratio)
  expect_identical(res_imp$summary$mechanism, "single_country_spike")
  expect_identical(res_imp$summary$dominant_destiny, "none")

  # Single export row: ratio = 0, export_excess.
  one_exp <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2020L, "BBB-1900-2025", 2511L,          "export", 500
  )
  res_exp <- whep::diagnose_fbs_trade_mechanisms(one_exp)
  expect_equal(res_exp$summary$pooled_ratio, 0)
  expect_identical(res_exp$summary$mechanism, "export_excess")

  # NaN and NA values are ignored without poisoning valid totals.
  with_nan <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2511L,          "import", 2e6,
    2010L, "AAA-1900-2025", 2511L,          "import", NaN,
    2010L, "BBB-1900-2025", 2511L,          "export", 2e6,
    2010L, "BBB-1900-2025", 2511L,          "export", NA_real_
  )
  expect_no_warning(
    res_nan <- whep::diagnose_fbs_trade_mechanisms(with_nan)
  )
  expect_equal(res_nan$summary$pooled_ratio, 1)
  expect_identical(res_nan$summary$mechanism, "balanced")

  # Zero overlap years with fbs_old and unmatched trade_totals produce NAs.
  unmatched_tr <- tibble::tribble(
    ~year, ~polity_code,    ~item_trade_code, ~element, ~value,
    2010L, "AAA-1900-2025", 999999L,          "import", 1e6
  )
  unmatched_map <- tibble::tribble(
    ~item_cbs_code, ~item_trade_code, ~trade_class,
    2999L,          999999L,          "fresh"
  )
  expect_no_warning(
    res_no_ov <- whep::diagnose_fbs_trade_mechanisms(
      fbs_new = with_nan,
      fbs_old = with_nan,
      trade_totals = unmatched_tr,
      trade_map = unmatched_map,
      options = list(overlap_years = 1990:1995)
    )
  )
  expect_equal(res_no_ov$summary$n_overlap_years, 0L)
  expect_true(is.na(res_no_ov$summary$old_pooled_ratio))
  expect_true(is.na(res_no_ov$summary$top_jump_share))
  expect_equal(nrow(res_no_ov$trade_classes), 0L)
  expect_true(all(is.na(res_no_ov$polities$raw_import)))

  # Filtering options$items to an absent item returns typed empty tables.
  res_none <- whep::diagnose_fbs_trade_mechanisms(
    with_nan,
    options = list(items = 9999L)
  )
  expect_equal(nrow(res_none$summary), 0L)
  expect_equal(nrow(res_none$polities), 0L)
  expect_equal(nrow(res_none$destinies), 0L)
})

test_that("trade diag threshold boundaries and spike polity-match hold", {
  # Exact ratio_bounds (0.85 and 1.15) and exact excess_threshold (1e6)
  # must NOT be flagged (strict inequalities).
  bnd <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2511L,          "import", 0.85e6,
    2010L, "BBB-1900-2025", 2511L,          "export", 1.00e6,
    2010L, "AAA-1900-2025", 2513L,          "import", 1.15e6,
    2010L, "BBB-1900-2025", 2513L,          "export", 1.00e6,
    2010L, "AAA-1900-2025", 2514L,          "import", 11e6,
    2010L, "BBB-1900-2025", 2514L,          "export", 10e6
  )
  res_bnd <- whep::diagnose_fbs_trade_mechanisms(
    bnd,
    options = list(ratio_bounds = c(0.85, 1.15), excess_threshold = 1e6)
  )
  expect_true(all(!res_bnd$summary$flagged))
  expect_true(all(res_bnd$summary$mechanism == "balanced"))

  # When top_import_polity != top_jump_polity, same_spike is FALSE so it must
  # NOT classify as single_country_spike even when top_import_share >= 0.50.
  sp_new <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2562L,          "import", 6e6,
    2010L, "AAA-1900-2025", 2562L,          "food",   6e6,
    2010L, "BBB-1900-2025", 2562L,          "import", 4e6,
    2010L, "BBB-1900-2025", 2562L,          "food",   4e6,
    2010L, "CCC-1900-2025", 2562L,          "export", 5e6
  )
  sp_old <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2562L,          "import", 6e6,
    2010L, "BBB-1900-2025", 2562L,          "import", 0.5e6,
    2010L, "CCC-1900-2025", 2562L,          "export", 5e6
  )
  res_sp <- whep::diagnose_fbs_trade_mechanisms(sp_new, fbs_old = sp_old)
  expect_identical(res_sp$summary$top_import_polity, "AAA-1900-2025")
  expect_identical(res_sp$summary$top_jump_polity, "BBB-1900-2025")
  expect_equal(res_sp$summary$top_import_share, 0.6)
  expect_identical(res_sp$summary$mechanism, "import_excess_unclassified")

  # Safe ratio edge cases: 0/0, +/0, -/0, empty, scalar recycling.
  expect_identical(
    whep:::.cbs_diag_safe_ratio(numeric(0), numeric(0)),
    numeric(0)
  )
  expect_equal(
    whep:::.cbs_diag_safe_ratio(c(0, 5, -5, 10, NA), c(0, 0, 0, 2, 2)),
    c(NA_real_, Inf, -Inf, 5, NA_real_)
  )
  expect_equal(whep:::.cbs_diag_safe_ratio(10, c(2, 5)), c(5, 2))
  expect_equal(whep:::.cbs_diag_safe_ratio(c(10, 20), 5), c(2, 4))
})

test_that("item elements handles absent item, food-only, and restricted provenance", {
  food_only <- tibble::tribble(
    ~year, ~item_cbs_code, ~element, ~value,
    2010L, 2511L,          "food",   100,
    2010L, 2511L,          "food",   50
  )
  el_food <- whep:::.diagnose_fbs_item_elements(food_only, 2511L)
  expect_null(el_food$overlap_delta)
  expect_equal(el_food$annual$food, 150)
  expect_equal(el_food$annual$import, 0)
  expect_equal(el_food$annual$export, 0)
  expect_true(is.na(el_food$annual$import_export_ratio))

  # Item absent from fbs_new but present in fbs_old yields 0-row annual and
  # negative delta equal to -old_mean.
  old_only <- tibble::tribble(
    ~year, ~item_cbs_code, ~element, ~value,
    2010L, 2848L,          "import", 80
  )
  r_old <- whep::whep_carry_access(
    old_only,
    tibble::tibble(data_access = "restricted")
  )
  el_abs <- whep:::.diagnose_fbs_item_elements(
    food_only,
    2848L,
    fbs_old = r_old
  )
  expect_equal(nrow(el_abs$annual), 0L)
  expect_equal(el_abs$overlap_delta$delta, -80)
  expect_identical(whep::whep_data_access(el_abs$annual), "restricted")
  expect_identical(whep::whep_data_access(el_abs$overlap_delta), "restricted")
})

test_that("restricted provenance propagates from fbs_old, trade_totals, and trade_map", {
  fx <- .cbs_mech_fixture_all()
  mark_r <- function(df) {
    whep::whep_carry_access(df, tibble::tibble(data_access = "restricted"))
  }

  cases <- list(
    old = whep::diagnose_fbs_trade_mechanisms(
      fbs_new = fx$fbs_new,
      fbs_old = mark_r(fx$fbs_old),
      trade_totals = fx$trade_totals,
      trade_map = fx$trade_map
    ),
    trade = whep::diagnose_fbs_trade_mechanisms(
      fbs_new = fx$fbs_new,
      fbs_old = fx$fbs_old,
      trade_totals = mark_r(fx$trade_totals),
      trade_map = fx$trade_map
    ),
    map = whep::diagnose_fbs_trade_mechanisms(
      fbs_new = fx$fbs_new,
      fbs_old = fx$fbs_old,
      trade_totals = fx$trade_totals,
      trade_map = mark_r(fx$trade_map)
    )
  )
  for (nm in names(cases)) {
    for (tbl in cases[[nm]]) {
      expect_s3_class(tbl, "whep_restricted_tbl")
      expect_identical(whep::whep_data_access(tbl), "restricted", info = nm)
      expect_null(attr(tbl, ".internal.selfref"))
    }
  }
})

test_that("trade diag aborts on remaining invalid options and input errors", {
  fx <- .cbs_mech_fixture_all()

  expect_error(
    whep::diagnose_fbs_trade_mechanisms(fx$fbs_new, options = "bad"),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(fx$fbs_new, options = list(0.5)),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      options = list(items = numeric(0))
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      options = list(items = c(2511L, NA_integer_))
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      options = list(non_food_share = 1.5)
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      options = list(ratio_bounds = c(0, 1.2))
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      options = list(ratio_bounds = c(0.8, Inf))
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      trade_totals = fx$trade_totals,
      trade_map = "not_a_df"
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(fx$fbs_new, fbs_old = "not_a_df"),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  mixed_tr <- dplyr::mutate(
    fx$trade_totals,
    unit = dplyr::if_else(.data$item_trade_code == 358L, "tonnes", "1000 t")
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(fx$fbs_new, trade_totals = mixed_tr)
  )
})

test_that("overlap_delta is zero on identical multi-year tables with partial elements", {
  # C1: Item 2511 reports feed only in 2010 (food in 2010+2011); item 2513
  # reports food only in 2010 (import in 2010+2011). delta(x, x) must be 0.
  fbs_part <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2511L,          "import", 100,
    2010L, "AAA-1900-2025", 2511L,          "food",   50,
    2010L, "AAA-1900-2025", 2511L,          "feed",   50,
    2011L, "AAA-1900-2025", 2511L,          "import", 100,
    2011L, "AAA-1900-2025", 2511L,          "food",   100,
    2010L, "AAA-1900-2025", 2513L,          "import", 80,
    2010L, "AAA-1900-2025", 2513L,          "food",   80,
    2011L, "AAA-1900-2025", 2513L,          "import", 80
  )
  res <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fbs_part,
    fbs_old = fbs_part,
    options = list(overlap_years = 2010L:2011L)
  )
  expect_equal(res$destinies$overlap_delta, rep(0, nrow(res$destinies)))
})

test_that("NA keys and NA polities keep shares bounded and polity-consistent", {
  # C2: NA year or NA item_cbs_code must never produce shares > 1 or corrupt
  # subsequent items.
  na_yr <- tibble::tribble(
    ~year,       ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L,       "AAA-1900-2025", 2511L,          "import", 100,
    2010L,       "BBB-1900-2025", 2511L,          "import", 50,
    NA_integer_, "CCC-1900-2025", 2511L,          "import", 200,
    2010L,       "DDD-1900-2025", 2513L,          "import", 300,
    2010L,       "EEE-1900-2025", 2513L,          "import", 100
  )
  res_na_yr <- whep::diagnose_fbs_trade_mechanisms(na_yr)
  expect_true(all(res_na_yr$summary$top_import_share >= 0))
  expect_true(all(res_na_yr$summary$top_import_share <= 1))
  s2513 <- res_na_yr$summary[res_na_yr$summary$item_cbs_code == 2513L, ]
  expect_equal(s2513$top_import_share, 0.75)

  na_item <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2511L,          "import", 60,
    2010L, "BBB-1900-2025", 2511L,          "import", 40,
    2010L, "AAA-1900-2025", NA_integer_,    "import", 100,
    2010L, "BBB-1900-2025", NA_integer_,    "import", 100
  )
  res_na_it <- whep::diagnose_fbs_trade_mechanisms(na_item)
  expect_true(all(res_na_it$summary$top_import_share >= 0))
  expect_true(all(res_na_it$summary$top_import_share <= 1))
  expect_equal(
    res_na_it$summary$top_import_share[is.na(res_na_it$summary$item_cbs_code)],
    0.5
  )

  # C3: NA polity dominating imports (200 vs named AAA 100, total 300) must not
  # attribute 200/300 = 0.667 to AAA; AAA's consistent share is 100/300.
  na_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, NA_character_,   2511L,          "import", 200,
    2010L, "AAA-1900-2025", 2511L,          "import", 100,
    2010L, "AAA-1900-2025", 2511L,          "food",   100,
    2010L, "BBB-1900-2025", 2511L,          "export", 50
  )
  res_np <- whep::diagnose_fbs_trade_mechanisms(na_pol)
  expect_identical(res_np$summary$top_import_polity, "AAA-1900-2025")
  expect_equal(res_np$summary$top_import_share, 1 / 3, tolerance = 1e-12)
  expect_false(identical(res_np$summary$mechanism, "single_country_spike"))

  # Only NA polity with positive import -> top_import_polity is NA, share is 0.
  only_na_pol <- tibble::tribble(
    ~year, ~polity_code,  ~item_cbs_code, ~element, ~value,
    2010L, NA_character_, 2511L,          "import", 200,
    2010L, NA_character_, 2511L,          "export", 50
  )
  res_onp <- whep::diagnose_fbs_trade_mechanisms(only_na_pol)
  expect_true(is.na(res_onp$summary$top_import_polity))
  expect_equal(res_onp$summary$top_import_share, 0)
  expect_false(identical(res_onp$summary$mechanism, "single_country_spike"))
})

test_that("non-traded items do not leak and top_missing_polity uses multi-year sums", {
  # C4: Item 2999 has only food (no import/export) and must not appear in
  # polities or destinies.
  mixed_items <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2511L,          "import", 500,
    2010L, "AAA-1900-2025", 2511L,          "food",   500,
    2010L, "BBB-1900-2025", 2511L,          "export", 500,
    2010L, "AAA-1900-2025", 2999L,          "food",   900
  )
  res_nt <- whep::diagnose_fbs_trade_mechanisms(mixed_items)
  expect_identical(res_nt$summary$item_cbs_code, 2511L)
  expect_identical(unique(res_nt$polities$item_cbs_code), 2511L)
  expect_identical(unique(res_nt$destinies$item_cbs_code), 2511L)

  # C5: AAA is missing 3 years x 100 = 300; BBB is missing 1 year x 120 = 120.
  # Cumulative multi-year leader must be AAA, not single-year peak BBB.
  fbs_new_my <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "CCC-1900-2025", 2518L,          "import", 100,
    2010L, "CCC-1900-2025", 2518L,          "export", 400,
    2011L, "CCC-1900-2025", 2518L,          "import", 100,
    2011L, "CCC-1900-2025", 2518L,          "export", 400,
    2012L, "CCC-1900-2025", 2518L,          "import", 100,
    2012L, "CCC-1900-2025", 2518L,          "export", 400
  )
  fbs_old_my <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "CCC-1900-2025", 2518L,          "import", 100,
    2010L, "CCC-1900-2025", 2518L,          "export", 400,
    2010L, "AAA-1900-2025", 2518L,          "import", 100,
    2010L, "BBB-1900-2025", 2518L,          "import", 120,
    2011L, "CCC-1900-2025", 2518L,          "import", 100,
    2011L, "CCC-1900-2025", 2518L,          "export", 400,
    2011L, "AAA-1900-2025", 2518L,          "import", 100,
    2012L, "CCC-1900-2025", 2518L,          "import", 100,
    2012L, "CCC-1900-2025", 2518L,          "export", 400,
    2012L, "AAA-1900-2025", 2518L,          "import", 100
  )
  res_my <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fbs_new_my,
    fbs_old = fbs_old_my,
    options = list(overlap_years = 2010L:2012L)
  )
  expect_identical(res_my$summary$top_missing_polity, "AAA-1900-2025")
  expect_identical(res_my$summary$top_polity_code, "AAA-1900-2025")
})

test_that("Inf values do not produce NA flags or crash lm.fit in trade diag", {
  # C6: Inf in fbs_new and trade_totals must be excluded cleanly.
  fbs_inf <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "AAA-1900-2025", 2511L,          "import", 2e6,
    2010L, "AAA-1900-2025", 2511L,          "import", Inf,
    2010L, "BBB-1900-2025", 2511L,          "export", 2e6,
    2010L, "BBB-1900-2025", 2511L,          "export", Inf
  )
  tr_inf <- tibble::tribble(
    ~year, ~polity_code,    ~item_trade_code, ~element, ~value,
    2010L, "AAA-1900-2025", 15L,              "import", 2e6,
    2010L, "AAA-1900-2025", 15L,              "import", Inf,
    2010L, "BBB-1900-2025", 15L,              "export", 2e6
  )
  tmap <- tibble::tribble(
    ~item_cbs_code, ~item_trade_code, ~trade_class,
    2511L,          15L,              "fresh"
  )
  res_inf <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fbs_inf,
    trade_totals = tr_inf,
    trade_map = tmap
  )
  expect_false(is.na(res_inf$summary$flagged))
  expect_false(res_inf$summary$flagged)
  expect_identical(res_inf$summary$mechanism, "balanced")
  expect_equal(res_inf$summary$pooled_ratio, 1)

  # Direct .cbs_mech_fit_slice guard on Inf in panel.
  dt_slice <- data.table::data.table(
    fbs = c(10, 20, Inf),
    ..tc_fresh = c(5, 10, 15)
  )
  coefs <- whep:::.cbs_mech_fit_slice(dt_slice, seq_len(3L), "..tc_fresh")
  expect_equal(coefs, 2, tolerance = 1e-12)
})

test_that("fbs_old type check runs before unit comparison", {
  fx <- .cbs_mech_fixture_all()

  # C7a: Non-df fbs_old carrying a `unit` name must abort as invalid_arg.
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      fbs_old = list(unit = "1000 t")
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
  expect_error(
    whep::diagnose_fbs_trade_mechanisms(
      fx$fbs_new,
      fbs_old = stats::setNames(1:2, c("unit", "x"))
    ),
    class = "whep_cbs_trade_diag_invalid_arg"
  )
})

test_that("options$overlap_years validates cleanly without coercion warnings", {
  fx <- .cbs_mech_fixture_all()

  # C7b: Invalid options$overlap_years aborts cleanly with zero warnings.
  bad_ov <- list("abc", c(2010L, NA_integer_), c(2010, Inf), integer(0), 2010.5)
  for (ov in bad_ov) {
    expect_no_warning(
      expect_error(
        whep::diagnose_fbs_trade_mechanisms(
          fx$fbs_new,
          options = list(overlap_years = ov)
        ),
        class = "whep_cbs_trade_diag_invalid_arg"
      )
    )
  }
})

test_that("empty result schemas align with non-empty column names and ordering", {
  fx <- .cbs_mech_fixture_all()

  # C7c: Empty result column names and order match non-empty outputs exactly.
  fbs_lbl <- fx$fbs_new
  fbs_nolbl <- dplyr::select(fx$fbs_new, -"item_cbs")

  ne_all <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fbs_lbl,
    fbs_old = fx$fbs_old,
    trade_totals = fx$trade_totals,
    trade_map = fx$trade_map
  )
  em_all <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = fbs_lbl[0L, ],
    fbs_old = fx$fbs_old[0L, ],
    trade_totals = fx$trade_totals[0L, ],
    trade_map = fx$trade_map
  )
  for (nm in names(ne_all)) {
    expect_identical(names(em_all[[nm]]), names(ne_all[[nm]]), info = nm)
  }

  ne_min <- whep::diagnose_fbs_trade_mechanisms(fbs_new = fbs_nolbl)
  em_min <- whep::diagnose_fbs_trade_mechanisms(fbs_new = fbs_nolbl[0L, ])
  for (nm in names(ne_min)) {
    expect_identical(names(em_min[[nm]]), names(ne_min[[nm]]), info = nm)
  }

  ne_im <- whep:::.diagnose_fbs_trade_imbalance(fbs_lbl, fbs_old = fx$fbs_old)
  em_im <- whep:::.diagnose_fbs_trade_imbalance(
    fbs_lbl[0L, ],
    fbs_old = fx$fbs_old[0L, ]
  )
  expect_identical(names(em_im$annual), names(ne_im$annual))
  expect_identical(names(em_im$items), names(ne_im$items))
})
