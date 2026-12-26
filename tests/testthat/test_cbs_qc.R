# Offline tests for R/cbs_qc.R native polity_code execution
# (Polities Policy 11, whep#1674).

test_that(".qc_cbs runs natively on polity_code", {
  pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025", 2511L,          "production", 1000,
    2011L, "ESP-1800-2025", 2511L,          "production", 1200,
    2012L, "ESP-1800-2025", 2511L,          "production", 1500,
    2013L, "ESP-1800-2025", 2511L,          "production", 1500,
    2014L, "ESP-1800-2025", 2511L,          "production", 1500,
    2010L, "ESP-1800-2025", 2513L,          "production", 1500,
    2011L, "ESP-1800-2025", 2513L,          "production", 20000,
    2012L, "ESP-1800-2025", 2513L,          "production", 1600
  )

  res_pol <- suppressMessages(
    whep:::.qc_cbs(data.table::copy(pol), smooth = FALSE)
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)

  expect_false("area_code" %in% names(res_pol))
  expect_true("polity_code" %in% names(res_pol))
  expect_true("carry_forward" %in% res_pol$qc_flag)
  expect_true("spike" %in% res_pol$qc_flag)

  sm_pol <- suppressMessages(
    whep:::.qc_cbs(data.table::copy(pol), smooth = TRUE)
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)
  expect_equal(nrow(sm_pol), nrow(pol))
  expect_true("carry_forward" %in% sm_pol$qc_flag)
})

test_that(".report_negative_cbs_values names polity_code on polity-only frames", {
  neg_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2015L, "ESP-1800-2025", 2511L,          "food",            -250,
    2015L, "ESP-1800-2025", 2511L,          "stock_variation", -100
  )

  expect_warning(
    out <- whep:::.report_negative_cbs_values(
      neg_pol,
      negative_supply = "report"
    ),
    regexp = "polity ESP-1800-2025",
    class = "whep_negative_cbs_value"
  )
  expect_identical(out, neg_pol)
})

test_that(".qc_cbs agrees across polity_code, reporting_polity_code, and area_code", {
  base_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025", 2511L,          "production", 1000,
    2011L, "ESP-1800-2025", 2511L,          "production", 1200,
    2012L, "ESP-1800-2025", 2511L,          "production", 1500,
    2013L, "ESP-1800-2025", 2511L,          "production", 1500,
    2014L, "ESP-1800-2025", 2511L,          "production", 1500
  )
  rep_df <- dplyr::rename(base_pol, reporting_polity_code = "polity_code")
  area_df <- base_pol |>
    dplyr::mutate(area_code = 203L) |>
    dplyr::select(-"polity_code")

  out_pol <- suppressMessages(whep:::.qc_cbs(base_pol, smooth = TRUE)) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$year)
  out_rep <- suppressMessages(whep:::.qc_cbs(rep_df, smooth = TRUE)) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$year)
  out_area <- suppressMessages(whep:::.qc_cbs(area_df, smooth = TRUE)) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$year)

  expect_identical(out_rep$qc_flag, out_pol$qc_flag)
  expect_equal(out_rep$value, out_pol$value)
  expect_identical(out_area$qc_flag, out_pol$qc_flag)
  expect_equal(out_area$value, out_pol$value)
  expect_false("polity_code" %in% names(out_area))
  expect_true("area_code" %in% names(out_area))

  # Unsorted row order produces identical flags and smoothed values.
  shuf <- base_pol[c(5L, 2L, 4L, 1L, 3L), ]
  out_shuf <- suppressMessages(whep:::.qc_cbs(shuf, smooth = TRUE)) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$year)
  expect_identical(out_shuf$qc_flag, out_pol$qc_flag)
  expect_equal(out_shuf$value, out_pol$value)

  # Does not mutate a caller's data.table and preserves restricted provenance.
  dt_in <- data.table::as.data.table(base_pol)
  dt_snap <- data.table::copy(dt_in)
  invisible(suppressMessages(whep:::.qc_cbs(dt_in, smooth = TRUE)))
  expect_identical(dt_in, dt_snap)

  r_pol <- whep::whep_carry_access(
    base_pol,
    tibble::tibble(data_access = "restricted")
  )
  r_area <- whep::whep_carry_access(
    area_df,
    tibble::tibble(data_access = "restricted")
  )
  expect_identical(
    whep::whep_data_access(suppressMessages(whep:::.qc_cbs(r_pol))),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.qc_cbs(r_area, smooth = TRUE))
    ),
    "restricted"
  )
})

test_that(".qc_cbs enforces carry_forward and spike thresholds and group isolation", {
  # Series 1 (2511): min_run - 1 constant tail (2 rows) -> NOT flagged.
  # Series 2 (2512): constant 0 tail (3 rows) -> NOT flagged.
  # Series 3 (2513): mid-series plateau then change -> NOT flagged.
  # Series 4 (2514): exact boundary spike (ratio == 10, prev == 1000) -> NOT flagged.
  # Series 5 (2515): upward + downward spikes (both > spike_min, ratio > 10) -> flagged.
  # Series 6 (2516): combined carry_forward;spike on first tail year.
  # Series 7 (2517): NA breaks constant tail -> NOT flagged.
  df <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025", 2511L,          "production", 1000,
    2011L, "ESP-1800-2025", 2511L,          "production", 1500,
    2012L, "ESP-1800-2025", 2511L,          "production", 1500,
    2010L, "ESP-1800-2025", 2512L,          "production", 0,
    2011L, "ESP-1800-2025", 2512L,          "production", 0,
    2012L, "ESP-1800-2025", 2512L,          "production", 0,
    2010L, "ESP-1800-2025", 2513L,          "production", 1500,
    2011L, "ESP-1800-2025", 2513L,          "production", 1500,
    2012L, "ESP-1800-2025", 2513L,          "production", 1500,
    2013L, "ESP-1800-2025", 2513L,          "production", 1600,
    2010L, "ESP-1800-2025", 2514L,          "production", 1000,
    2011L, "ESP-1800-2025", 2514L,          "production", 50000,
    2012L, "ESP-1800-2025", 2514L,          "production", 5000,
    2010L, "ESP-1800-2025", 2515L,          "production", 2000,
    2011L, "ESP-1800-2025", 2515L,          "production", 20001,
    2012L, "ESP-1800-2025", 2515L,          "production", 2000,
    2010L, "ESP-1800-2025", 2516L,          "production", 2000,
    2011L, "ESP-1800-2025", 2516L,          "production", 25000,
    2012L, "ESP-1800-2025", 2516L,          "production", 25000,
    2013L, "ESP-1800-2025", 2516L,          "production", 25000,
    2010L, "ESP-1800-2025", 2517L,          "production", 1500,
    2011L, "ESP-1800-2025", 2517L,          "production", NA_real_,
    2012L, "ESP-1800-2025", 2517L,          "production", 1500,
    2013L, "ESP-1800-2025", 2517L,          "production", 1500
  )

  res <- suppressMessages(
    whep:::.qc_cbs(
      df,
      smooth = FALSE,
      spike_ratio = 10,
      spike_min = 1000,
      min_run = 3L
    )
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)

  flags_for <- function(code) {
    res$qc_flag[res$item_cbs_code == code]
  }
  expect_true(all(is.na(flags_for(2511L))))
  expect_true(all(is.na(flags_for(2512L))))
  expect_true(all(is.na(flags_for(2513L))))
  expect_true(all(is.na(flags_for(2514L))))
  expect_identical(flags_for(2515L), c(NA_character_, "spike", "spike"))
  expect_identical(
    flags_for(2516L),
    c(NA_character_, "carry_forward;spike", "carry_forward", "carry_forward")
  )
  expect_true(all(is.na(flags_for(2517L))))
})

test_that(".qc_cbs smoothing obeys linearity, non-negativity clamp, anchor_years, and empty inputs", {
  # 2511: exact linear anchors (1000, 1100) -> extrapolated tail (1200, 1300, 1400).
  # 2512: steep decline (2000, 1000) -> clamped at 0 on later tail years.
  # 2513: single anchor point (1000) -> flat hold at 1000.
  # 2514: zero anchor points (fully constant) -> unchanged, no NaN.
  # 2515: kinked history to verify anchor_years = 2 uses only last 2 anchors.
  df <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025", 2511L,          "production", 1000,
    2011L, "ESP-1800-2025", 2511L,          "production", 1100,
    2012L, "ESP-1800-2025", 2511L,          "production", 1200,
    2013L, "ESP-1800-2025", 2511L,          "production", 1200,
    2014L, "ESP-1800-2025", 2511L,          "production", 1200,
    2010L, "ESP-1800-2025", 2512L,          "production", 2000,
    2011L, "ESP-1800-2025", 2512L,          "production", 1000,
    2012L, "ESP-1800-2025", 2512L,          "production", 500,
    2013L, "ESP-1800-2025", 2512L,          "production", 500,
    2014L, "ESP-1800-2025", 2512L,          "production", 500,
    2010L, "ESP-1800-2025", 2513L,          "production", 1000,
    2011L, "ESP-1800-2025", 2513L,          "production", 1500,
    2012L, "ESP-1800-2025", 2513L,          "production", 1500,
    2013L, "ESP-1800-2025", 2513L,          "production", 1500,
    2010L, "ESP-1800-2025", 2514L,          "production", 800,
    2011L, "ESP-1800-2025", 2514L,          "production", 800,
    2012L, "ESP-1800-2025", 2514L,          "production", 800,
    2010L, "ESP-1800-2025", 2515L,          "production", 5000,
    2011L, "ESP-1800-2025", 2515L,          "production", 1000,
    2012L, "ESP-1800-2025", 2515L,          "production", 1200,
    2013L, "ESP-1800-2025", 2515L,          "production", 1250,
    2014L, "ESP-1800-2025", 2515L,          "production", 1250,
    2015L, "ESP-1800-2025", 2515L,          "production", 1250
  )

  res <- suppressMessages(
    whep:::.qc_cbs(df, smooth = TRUE, anchor_years = 2L, min_run = 3L)
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)

  vals_for <- function(code) {
    res$value[res$item_cbs_code == code]
  }
  expect_equal(vals_for(2511L), c(1000, 1100, 1200, 1300, 1400))
  expect_equal(vals_for(2512L), c(2000, 1000, 0, 0, 0))
  expect_true(all(res$value >= 0))
  expect_equal(vals_for(2513L), c(1000, 1000, 1000, 1000))
  expect_equal(vals_for(2514L), c(800, 800, 800))
  # anchor_years = 2 fits through (2011: 1000, 2012: 1200) -> +200/yr, ignoring 2010: 5000.
  expect_equal(vals_for(2515L), c(5000, 1000, 1200, 1400, 1600, 1800))

  # 0-row and 1-row inputs succeed cleanly under smooth = FALSE and TRUE.
  empty_df <- df[0L, ]
  one_df <- df[1L, ]
  expect_no_warning(
    res_e0 <- suppressMessages(whep:::.qc_cbs(empty_df, smooth = FALSE))
  )
  expect_no_warning(
    res_e1 <- suppressMessages(whep:::.qc_cbs(empty_df, smooth = TRUE))
  )
  expect_equal(nrow(res_e0), 0L)
  expect_equal(nrow(res_e1), 0L)
  expect_true("qc_flag" %in% names(res_e1))

  res_one <- suppressMessages(whep:::.qc_cbs(one_df, smooth = TRUE))
  expect_equal(nrow(res_one), 1L)
  expect_true(is.na(res_one$qc_flag))
  expect_equal(res_one$value, 1000)
})

test_that(".negative_cbs_values and .report_negative_cbs_values obey sign and reporting contracts", {
  expect_identical(whep:::.cbs_signed_elements(), "stock_variation")
  expect_identical(whep:::.cbs_tonnes(-1234.6), "-1,235 t")

  clean <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2010L, "ESP-1800-2025", 2511L,          "production",      100,
    2010L, "ESP-1800-2025", 2511L,          "food",            0,
    2010L, "ESP-1800-2025", 2511L,          "feed",            NA_real_,
    2010L, "ESP-1800-2025", 2511L,          "stock_variation", -500
  )
  expect_equal(nrow(whep:::.negative_cbs_values(clean)), 0L)
  expect_no_warning(
    out_clean <- whep:::.report_negative_cbs_values(
      clean,
      negative_supply = "floor"
    )
  )
  expect_identical(out_clean, clean)

  # Empty input emits no warning.
  expect_no_warning(
    out_empty <- whep:::.report_negative_cbs_values(clean[0L, ])
  )
  expect_identical(out_empty, clean[0L, ])

  # Multi-year, >3 negative rows: reports top 3 worst, exact year range, and
  # handles negative_supply = NULL (.fixed_data branch) and reporting_polity_code.
  neg_many <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025",        2511L,          "food",       -500,
    2011L, "FRA-1919-2025",        2513L,          "feed",       -300,
    2012L, "DEU-1990-2025",        2514L,          "other_uses", -200,
    2013L, "ITA-1947-2025",        2515L,          "food",       -10
  )
  r_neg <- whep::whep_carry_access(
    neg_many,
    tibble::tibble(data_access = "restricted")
  )
  expect_warning(
    out_neg <- whep:::.report_negative_cbs_values(
      r_neg,
      negative_supply = NULL
    ),
    regexp = "(?s)4 published rows carry a negative mass, in 2010-2013.*\\.fixed_data",
    class = "whep_negative_cbs_value",
    perl = TRUE
  )
  expect_identical(out_neg, r_neg)
  expect_identical(whep::whep_data_access(out_neg), "restricted")

  # Area-code-only negative table resolves polity_code in the warning message.
  neg_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2015L, 203L,       2511L,          "food",   -75
  )
  expect_warning(
    whep:::.report_negative_cbs_values(neg_area, negative_supply = "floor"),
    regexp = "(?s)polity ESP-1800-2025.*floor",
    class = "whep_negative_cbs_value",
    perl = TRUE
  )
})

test_that(".abort_if_units_mixed enforces unit consistency globally and per key", {
  # Missing unit column aborts even on a 0-row frame.
  no_unit <- tibble::tibble(year = integer(), value = double())
  expect_error(
    whep:::.abort_if_units_mixed(no_unit, "test_src"),
    "has no unit column"
  )

  # 0-row, all-NA, single-unit, and single-unit + NA frames pass silently.
  ok_frames <- list(
    tibble::tibble(year = integer(), unit = character(), value = double()),
    tibble::tibble(
      year = c(2010L, 2011L),
      unit = c(NA_character_, NA_character_),
      value = c(1, 2)
    ),
    tibble::tibble(
      year = c(2010L, 2011L),
      unit = c("tonnes", NA_character_),
      value = c(1, 2)
    )
  )
  for (frm in ok_frames) {
    expect_no_error(res <- whep:::.abort_if_units_mixed(frm, "test_src"))
    expect_identical(res, frm)
  }

  expect_identical(
    whep:::.distinct_units(tibble::tibble(
      unit = c("tonnes", NA, "heads", "tonnes")
    )),
    c("heads", "tonnes")
  )

  # Two units on DIFFERENT keys: aborts when key_cols = NULL, passes when keyed.
  diff_keys <- tibble::tribble(
    ~year, ~item_cbs_code, ~unit,    ~value,
    2010L, 2511L,          "tonnes", 100,
    2010L, 961L,           "heads",  500
  )
  expect_error(
    whep:::.abort_if_units_mixed(diff_keys, "test_src", key_cols = NULL),
    "mixes 2 units in one sum"
  )
  expect_no_error(
    whep:::.abort_if_units_mixed(
      diff_keys,
      "test_src",
      key_cols = c("year", "item_cbs_code")
    )
  )

  # Two units colliding on the SAME key abort and report only offending units & key count.
  same_key <- tibble::tribble(
    ~year, ~item_cbs_code, ~unit,    ~value,
    2010L, 2511L,          "tonnes", 100,
    2010L, 2511L,          "heads",  500,
    2011L, 9999L,          "litres", 50
  )
  cnd <- expect_error(
    whep:::.abort_if_units_mixed(
      same_key,
      "test_src",
      key_cols = c("year", "item_cbs_code")
    ),
    "on 1 summed key"
  )
  expect_false(grepl("litres", conditionMessage(cnd), fixed = TRUE))
  expect_match(conditionMessage(cnd), "heads")
  expect_match(conditionMessage(cnd), "tonnes")

  # NA key collision is also detected, and data.table input is never mutated.
  na_dt <- data.table::data.table(
    year = c(NA_integer_, NA_integer_),
    item_cbs_code = c(2511L, 2511L),
    unit = c("tonnes", "heads"),
    value = c(10, 20)
  )
  na_snap <- data.table::copy(na_dt)
  expect_error(
    whep:::.abort_if_units_mixed(
      na_dt,
      "test_src",
      key_cols = c("year", "item_cbs_code")
    ),
    "on 1 summed key"
  )
  expect_identical(na_dt, na_snap)
})

test_that(".qc_cbs handles duplicate anchor years and Inf anchors", {
  # Q1a: Duplicate anchor years must not overwrite the carry-forward tail with NA.
  dup_yr <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025", 2511L,          "production", 1000,
    2010L, "ESP-1800-2025", 2511L,          "production", 1200,
    2011L, "ESP-1800-2025", 2511L,          "production", 1500,
    2012L, "ESP-1800-2025", 2511L,          "production", 1500,
    2013L, "ESP-1800-2025", 2511L,          "production", 1500
  )
  out_dup <- suppressMessages(whep:::.qc_cbs(dup_yr, smooth = TRUE)) |>
    tibble::as_tibble()
  expect_false(anyNA(out_dup$value))
  expect_equal(out_dup$value[out_dup$year >= 2011L], rep(1100, 3L))

  # Q1b: Inf anchor value must not crash stats::lm().
  inf_anc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2009L, "ESP-1800-2025", 2511L,          "production", Inf,
    2010L, "ESP-1800-2025", 2511L,          "production", 1000,
    2011L, "ESP-1800-2025", 2511L,          "production", 1100,
    2012L, "ESP-1800-2025", 2511L,          "production", 1200,
    2013L, "ESP-1800-2025", 2511L,          "production", 1200,
    2014L, "ESP-1800-2025", 2511L,          "production", 1200
  )
  out_inf <- suppressMessages(whep:::.qc_cbs(inf_anc, smooth = TRUE)) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$year)
  expect_equal(out_inf$value[out_inf$year >= 2012L], c(1200, 1300, 1400))
})

test_that("0-row .qc_cbs() logs 0 (0%), never 0 (NaN%)", {
  # Q4: 0-row .qc_cbs() logs 0 (0%), never 0 (NaN%).
  empty_cbs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value = double()
  )
  msgs <- testthat::capture_messages(whep:::.qc_cbs(empty_cbs))
  expect_true(any(grepl("Flagged:\\s+0 \\(0%\\)", msgs)))
  expect_false(any(grepl("NaN%", msgs, fixed = TRUE)))
})

test_that(".report_negative_cbs_values guards NA years and .abort_if_units_mixed validates key_cols", {
  # Q2a: Mixed valid and NA years must report finite range, not NA-NA.
  neg_mixed <- tibble::tribble(
    ~year,       ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L,       "ESP-1800-2025", 2511L,          "food",   -100,
    NA_integer_, "ESP-1800-2025", 2511L,          "food",   -50,
    2015L,       "ESP-1800-2025", 2511L,          "food",   -25
  )
  expect_warning(
    whep:::.report_negative_cbs_values(neg_mixed, negative_supply = "report"),
    regexp = "in 2010-2015",
    class = "whep_negative_cbs_value"
  )

  # Q2b: All-NA years must not print NA-NA or emit Inf--Inf warnings.
  neg_all_na <- tibble::tribble(
    ~year,       ~polity_code,    ~item_cbs_code, ~element, ~value,
    NA_integer_, "ESP-1800-2025", 2511L,          "food",   -100
  )
  warns <- testthat::capture_warnings(
    whep:::.report_negative_cbs_values(neg_all_na, negative_supply = "report")
  )
  expect_length(warns, 1L)
  expect_false(grepl("NA-NA|Inf", warns[[1L]]))

  # Q3: Missing key_cols aborts cleanly via cli instead of cryptic data.table error.
  mixed_df <- tibble::tribble(
    ~year, ~unit,    ~value,
    2010L, "tonnes", 100,
    2010L, "heads",  500
  )
  expect_error(
    whep:::.abort_if_units_mixed(
      mixed_df,
      "test_src",
      key_cols = c("year", "no_such_col")
    ),
    regexp = "missing.*no_such_col"
  )
  single_u <- mixed_df[1L, ]
  expect_error(
    whep:::.abort_if_units_mixed(
      single_u,
      "test_src",
      key_cols = c("year", "no_such_col")
    ),
    regexp = "missing.*no_such_col"
  )
})
