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
