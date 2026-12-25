# Tests for calculate_lmdi()

# Helper fixtures --------------------------------------------------------------

#' Generate consistent LMDI test data where emissions = activity * intensity.
#' This ensures perfect decomposition closure.
lmdi_basic_fixture <- function() {
  tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  1000,      0.10,       100,
    2011,  1100,      0.10,       110,
    2012,  1200,      0.10,       120,
    2013,  1300,      0.10,       130
  )
}

#' Test data with changing intensity (emissions = activity * intensity).
lmdi_varying_fixture <- function() {
  tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  1000,      0.10,       100,
    2011,  1100,      0.12,       132,
    2012,  1200,      0.08,       96
  )
}

#' Test data with multiple countries.
lmdi_country_fixture <- function() {
  tibble::tribble(
    ~country, ~year, ~activity, ~intensity, ~emissions,
    "ESP",    2010,  1000,      0.10,       100,
    "ESP",    2011,  1100,      0.11,       121,
    "ESP",    2012,  1200,      0.10,       120,
    "FRA",    2010,  2000,      0.05,       100,
    "FRA",    2011,  2200,      0.05,       110,
    "FRA",    2012,  2400,      0.05,       120
  )
}

#' Test data with sectors for structural decomposition.
lmdi_sector_fixture <- function() {
  tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010, "industry", 600, 60,
    2010, "transport", 400, 40,
    2011, "industry", 700, 63,
    2011, "transport", 500, 55
  )
}

#' Inconsistent data that violates the identity (for closure warning tests).
lmdi_inconsistent_fixture <- function() {
  tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  1000,      0.10,       100,
    2011,  1100,      0.10,       200
  )
}

#' Data with zeros to test epsilon replacement.
lmdi_zeros_fixture <- function() {
  tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  1000,      0.10,       100,
    2011,  1100,      0.00,       0,
    2012,  1200,      0.10,       120
  )
}

#' Data for rolling mean tests (needs enough years).
lmdi_rolling_fixture <- function() {
  years <- 2010:2020
  activity <- seq(1000, 2000, length.out = 11)
  intensity <- rep(0.1, 11)
  tibble::tibble(
    year = years,
    activity = activity,
    intensity = intensity,
    emissions = activity * intensity
  )
}


# Basic decomposition ----------------------------------------------------------

test_that("calculate_lmdi performs basic decomposition with perfect closure", {
  data <- lmdi_basic_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE
  )

  expect_true(tibble::is_tibble(result))
  expect_true("additive" %in% names(result))
  expect_true("multiplicative" %in% names(result))
  expect_true("component_type" %in% names(result))

  # Check closure for first period (2010-2011)
  period_result <- result |>
    dplyr::filter(period == "2010-2011")

  target_change <- period_result |>
    dplyr::filter(component_type == "target") |>
    dplyr::pull(additive)

  factor_sum <- period_result |>
    dplyr::filter(component_type == "factor") |>
    dplyr::pull(additive) |>
    sum()

  expect_equal(target_change, factor_sum, tolerance = 1e-6)
})

test_that("calculate_lmdi multiplicative closure holds", {
  data <- lmdi_varying_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE
  )

  # Check multiplicative closure for first period
  period_result <- result |>
    dplyr::filter(period == "2010-2011")

  target_ratio <- period_result |>
    dplyr::filter(component_type == "target") |>
    dplyr::pull(multiplicative)

  factor_product <- period_result |>
    dplyr::filter(component_type == "factor") |>
    dplyr::pull(multiplicative) |>
    prod()

  expect_equal(target_ratio, factor_product, tolerance = 1e-6)
})

test_that("calculate_lmdi produces correct values (manual calculation)", {
  # Create a simple 2-year, 2-factor case for manual verification

  # Identity emissions = activity * intensity
  # Year 2010: 100 = 1000 * 0.10
  # Year 2011: 110 = 1100 * 0.10 (only activity changes by 10%)
  data <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  1000,      0.10,       100,
    2011,  1100,      0.10,       110
  )

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE
  )

  period_result <- result |>
    dplyr::filter(period == "2010-2011")

  # Manual LMDI calculation:
  # Log mean weight: L(Y_T, Y_0) = (Y_T - Y_0) / ln(Y_T / Y_0)
  # L = (110 - 100) / ln(110/100) = 10 / ln(1.1) ≈ 104.98
  l_weight <- (110 - 100) / log(110 / 100)

  # Activity effect: L * ln(Activity_T / Activity_0)
  # = L * ln(1100/1000) = L * ln(1.1) ≈ 10

  expected_activity_add <- l_weight * log(1100 / 1000)

  # Intensity effect: L * ln(Intensity_T / Intensity_0)
  # = L * ln(0.10/0.10) = L * 0 = 0
  expected_intensity_add <- l_weight * log(0.10 / 0.10)

  # Get actual values from result
  activity_add <- period_result |>
    dplyr::filter(factor_label == "activity") |>
    dplyr::pull(additive)

  intensity_add <- period_result |>
    dplyr::filter(factor_label == "intensity") |>
    dplyr::pull(additive)

  expect_equal(activity_add, expected_activity_add, tolerance = 1e-6)
  expect_equal(intensity_add, expected_intensity_add, tolerance = 1e-6)

  # Multiplicative exp(ln(factor_T / factor_0))
  # Activity mult = 1100/1000 = 1.1
  # Intensity mult = 0.10/0.10 = 1.0
  activity_mult <- period_result |>
    dplyr::filter(factor_label == "activity") |>
    dplyr::pull(multiplicative)

  intensity_mult <- period_result |>
    dplyr::filter(factor_label == "intensity") |>
    dplyr::pull(multiplicative)

  expect_equal(activity_mult, 1.1, tolerance = 1e-6)
  expect_equal(intensity_mult, 1.0, tolerance = 1e-6)
})

# Ratio notation ---------------------------------------------------------------

test_that("calculate_lmdi accepts ratio notation in identity", {
  data <- lmdi_basic_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:(emissions/activity)*activity",
    time_var = year,
    verbose = FALSE
  )

  expect_true(tibble::is_tibble(result))
  expect_true(nrow(result) > 0)

  # Verify factor_label is correctly parsed (not corrupted with control chars)
  labels <- result |>
    dplyr::filter(component_type == "factor") |>
    dplyr::pull(factor_label) |>
    unique()

  expect_true("emissions/activity" %in% labels)
  expect_true("activity" %in% labels)

  # Check closure
  period_result <- result |>
    dplyr::filter(period == "2010-2011")

  target_change <- period_result |>
    dplyr::filter(component_type == "target") |>
    dplyr::pull(additive)

  factor_sum <- period_result |>
    dplyr::filter(component_type == "factor") |>
    dplyr::pull(additive) |>
    sum()

  expect_equal(target_change, factor_sum, tolerance = 1e-6)
})


# Multi-period analysis --------------------------------------------------------

test_that("calculate_lmdi default periods creates year-over-year", {
  data <- lmdi_basic_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE
  )

  periods_in_result <- result |>
    dplyr::pull(period) |>
    unique()

  expect_true("2010-2011" %in% periods_in_result)
  expect_true("2011-2012" %in% periods_in_result)
  expect_true("2012-2013" %in% periods_in_result)
})

test_that("calculate_lmdi explicit periods vector works", {
  data <- lmdi_basic_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    periods = c(2010, 2013),
    verbose = FALSE
  )

  periods_in_result <- result |>
    dplyr::pull(period) |>
    unique()

  expect_equal(periods_in_result, "2010-2013")
})

test_that("calculate_lmdi periods_2 appends additional period", {
  data <- lmdi_basic_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    periods = c(2010, 2011, 2012),
    periods_2 = c(2010, 2013),
    verbose = FALSE
  )

  periods_in_result <- result |>
    dplyr::pull(period) |>
    unique()

  expect_true("2010-2011" %in% periods_in_result)
  expect_true("2011-2012" %in% periods_in_result)
  expect_true("2010-2013" %in% periods_in_result)
})


# Grouping with .by ------------------------------------------------------------

test_that("calculate_lmdi performs separate decomposition per group", {
  data <- lmdi_country_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    verbose = FALSE
  )

  expect_true("country" %in% names(result))

  countries <- result |>
    dplyr::pull(country) |>
    unique()
  expect_true("ESP" %in% countries)
  expect_true("FRA" %in% countries)

  # Check closure for each country separately
  for (ctry in c("ESP", "FRA")) {
    period_result <- result |>
      dplyr::filter(country == ctry, period == "2010-2011")

    target_change <- period_result |>
      dplyr::filter(component_type == "target") |>
      dplyr::pull(additive)

    factor_sum <- period_result |>
      dplyr::filter(component_type == "factor") |>
      dplyr::pull(additive) |>
      sum()

    expect_equal(
      target_change,
      factor_sum,
      tolerance = 1e-6,
      label = paste("Closure for", ctry)
    )
  }
})


# Structural decomposition with [] brackets ------------------------------------

test_that("calculate_lmdi auto-detects sector selectors from identity", {
  data <- lmdi_sector_fixture()

  # Calculate total activity per year for the identity
  data_with_total <- data |>
    dplyr::group_by(year) |>
    dplyr::mutate(total_activity = sum(activity)) |>
    dplyr::ungroup()

  # Three-factor structural decomposition
  result <- calculate_lmdi(
    data_with_total,
    identity = paste0(
      "emissions:total_activity*",
      "(activity[sector]/total_activity)*",
      "(emissions[sector]/activity[sector])"
    ),
    time_var = year,
    verbose = FALSE
  )

  expect_true(tibble::is_tibble(result))
  expect_true(nrow(result) > 0)

  # Should have 3 factors + 1 target = 4 rows per period
  n_rows_per_period <- result |>
    dplyr::filter(period == "2010-2011") |>
    nrow()

  expect_equal(n_rows_per_period, 4)
})


# Rolling mean -----------------------------------------------------------------
test_that("calculate_lmdi applies rolling mean smoothing", {
  data <- lmdi_rolling_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    rolling_mean = 3,
    verbose = FALSE
  )

  expect_true(tibble::is_tibble(result))
  # With 11 years and rolling_mean = 3, edge years use partial
  # windows so no years are lost -> 10 year-over-year periods
  n_periods <- result |>
    dplyr::pull(period) |>
    unique() |>
    length()

  expect_equal(n_periods, 10)
})


# Identity labels --------------------------------------------------------------

test_that("calculate_lmdi uses custom identity labels", {
  data <- lmdi_basic_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    identity_labels = c(
      "Total Emissions",
      "Activity Effect",
      "Intensity Effect"
    ),
    time_var = year,
    verbose = FALSE
  )

  labels <- result |>
    dplyr::pull(factor_label) |>
    unique()

  expect_true("Total Emissions" %in% labels)
  expect_true("Activity Effect" %in% labels)
  expect_true("Intensity Effect" %in% labels)
})

test_that("calculate_lmdi rejects wrong number of identity labels", {
  data <- lmdi_basic_fixture()

  expect_error(
    calculate_lmdi(
      data,
      identity = "emissions:activity*intensity",
      identity_labels = c("Label1", "Label2"),
      time_var = year,
      verbose = FALSE
    ),
    "identity_labels must have"
  )
})


# Output formats ---------------------------------------------------------------

test_that("calculate_lmdi clean output contains expected columns only", {
  data <- lmdi_basic_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    output_format = "clean",
    verbose = FALSE
  )

  # Clean format should have these columns
  clean_cols <- c(
    "period",
    "period_years",
    "factor_label",
    "component_type",
    "identity",
    "identity_var",
    "additive",
    "multiplicative",
    "multiplicative_log"
  )
  purrr::walk(clean_cols, ~ expect_true(.x %in% names(result)))

  # Clean format should NOT have these columns (only in total)
  total_only_cols <- c(
    "factor_formula",
    "target_initial",
    "target_final",
    "total_change",
    "percentage_change",
    "closure_gap_additive",
    "closure_gap_ratio"
  )
  purrr::walk(total_only_cols, ~ expect_false(.x %in% names(result)))
})

test_that("calculate_lmdi total output contains all columns", {
  data <- lmdi_basic_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    output_format = "total",
    verbose = FALSE
  )

  # Total format should have all columns
  all_cols <- c(
    "period",
    "period_years",
    "factor_label",
    "factor_formula",
    "component_type",
    "identity",
    "identity_var",
    "target_initial",
    "target_final",
    "total_change",
    "percentage_change",
    "additive",
    "multiplicative",
    "multiplicative_log",
    "closure_gap_additive",
    "closure_gap_ratio"
  )
  purrr::walk(all_cols, ~ expect_true(.x %in% names(result)))
})


# Edge cases -------------------------------------------------------------------

test_that("calculate_lmdi handles minimum data (2 years)", {
  data <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  1000,      0.10,       100,
    2011,  1100,      0.10,       110
  )

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE
  )

  expect_true(tibble::is_tibble(result))
  expect_true(nrow(result) > 0)
})

test_that("calculate_lmdi errors with insufficient data (1 year)", {
  data <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  1000,      0.10,       100
  )

  expect_error(
    calculate_lmdi(
      data,
      identity = "emissions:activity*intensity",
      time_var = year,
      verbose = FALSE
    ),
    "at least two periods"
  )
})

test_that("calculate_lmdi handles zeros with epsilon replacement", {
  data <- lmdi_zeros_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE
  )

  expect_true(tibble::is_tibble(result))
  # 2 periods × 3 rows (2 factors + 1 target)
  expect_equal(nrow(result), 6)

  # Get period 2010-2011 results (drop from 100 to ~0)
  period_1 <- result |> dplyr::filter(period == "2010-2011")
  target_add_1 <- period_1 |>
    dplyr::filter(component_type == "target") |>
    dplyr::pull(additive)
  factors_sum_1 <- period_1 |>
    dplyr::filter(component_type == "factor") |>
    dplyr::pull(additive) |>
    sum()

  # Additive contributions should sum to target change (within tolerance)
  expect_equal(factors_sum_1, target_add_1, tolerance = 1)

  # Get period 2011-2012 results (rise from ~0 to 120)
  period_2 <- result |> dplyr::filter(period == "2011-2012")
  target_add_2 <- period_2 |>
    dplyr::filter(component_type == "target") |>
    dplyr::pull(additive)
  factors_sum_2 <- period_2 |>
    dplyr::filter(component_type == "factor") |>
    dplyr::pull(additive) |>
    sum()

  expect_equal(factors_sum_2, target_add_2, tolerance = 1)

  # Verify target changes match original data (emissions went 100 -> ~0 -> 120)
  expect_equal(target_add_1, -100, tolerance = 1)
  expect_equal(target_add_2, 120, tolerance = 1)
})

test_that("calculate_lmdi recalculates target after epsilon replacement", {
  # Test that identity is preserved after zero replacement
  # emissions = activity * intensity, but row 2 has intensity = 0
  data <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010, 1000, 0.1, 100,
    2011, 1100, 0.0, 0
  )

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE,
    zero_method = "small_value"
  )

  # Get the decomposition for this period
  factors <- result |> dplyr::filter(component_type == "factor")
  target <- result |> dplyr::filter(component_type == "target")

  # Additive factors should sum to target additive (closure)
  factors_add_sum <- sum(factors$additive)
  target_add <- target$additive

  expect_equal(factors_add_sum, target_add, tolerance = 0.01)

  # Multiplicative factors should multiply to target multiplicative (closure)
  factors_mult_prod <- prod(factors$multiplicative)
  target_mult <- target$multiplicative

  expect_equal(factors_mult_prod, target_mult, tolerance = 0.001)
})


# Regression: decomposition correctness -----------------------------------

# Data where activity and intensity covary, so smoothing each series
# independently would break the identity emissions = activity * intensity.
lmdi_covarying_fixture <- function() {
  activity <- c(100, 130, 90, 160, 120, 200, 150)
  intensity <- c(0.10, 0.20, 0.05, 0.30, 0.08, 0.40, 0.12)
  tibble::tibble(
    year = 2010:2016,
    activity = activity,
    intensity = intensity,
    emissions = activity * intensity
  )
}

# Structural panel where one sector appears and another disappears between
# the two periods (unbalanced panel).
lmdi_unbalanced_sector_fixture <- function() {
  tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010, "a", 600, 60,
    2010, "c", 400, 40,
    2011, "a", 700, 63,
    2011, "b", 500, 55
  ) |>
    dplyr::group_by(year) |>
    dplyr::mutate(total_activity = sum(activity)) |>
    dplyr::ungroup()
}

test_that("calculate_lmdi closes with rolling_mean on covarying factors", {
  # Regression for #246: smoothing target and factors independently must not
  # break additive closure, even on a balanced single-group panel.
  data <- lmdi_covarying_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    rolling_mean = 3,
    verbose = FALSE
  )

  closure <- result |>
    dplyr::group_by(period) |>
    dplyr::summarise(
      target_add = sum(additive[component_type == "target"]),
      factor_add = sum(additive[component_type == "factor"]),
      .groups = "drop"
    ) |>
    dplyr::mutate(gap = abs(target_add - factor_add))

  expect_true(all(closure$gap < 1e-6))
})

test_that("calculate_lmdi closes on unbalanced structural panels", {
  # Regression for #155: sectors that appear/disappear between periods must
  # still be attributed so contributions sum to the total change.
  data <- lmdi_unbalanced_sector_fixture()

  result <- calculate_lmdi(
    data,
    identity = paste0(
      "emissions:total_activity*",
      "(activity[sector]/total_activity)*",
      "(emissions[sector]/activity[sector])"
    ),
    time_var = year,
    verbose = FALSE
  )

  period_result <- result |> dplyr::filter(period == "2010-2011")
  target_change <- period_result |>
    dplyr::filter(component_type == "target") |>
    dplyr::pull(additive)
  factor_sum <- period_result |>
    dplyr::filter(component_type == "factor") |>
    dplyr::pull(additive) |>
    sum()

  # True total change is (63 + 55) - (60 + 40) = 18.
  expect_equal(target_change, 18, tolerance = 1e-6)
  expect_equal(factor_sum, target_change, tolerance = 1e-6)
})

test_that("calculate_lmdi treats integer selector as a grouping key", {
  # Regression for #247: an integer-coded selector column must be a grouping
  # key, never a numeric decomposition variable that gets smoothed/blended.
  # One column named `sector`, populated either as integers or as characters,
  # with no redundant grouping column that could mask the misclassification.
  build <- function(codes) {
    tibble::tibble(
      year = rep(2010:2012, each = 2),
      sector = rep(codes, times = 3),
      activity = c(600, 400, 700, 500, 750, 550),
      emissions = c(60, 40, 63, 55, 71, 60)
    ) |>
      dplyr::group_by(year) |>
      dplyr::mutate(total_activity = sum(activity)) |>
      dplyr::ungroup()
  }

  run <- function(codes) {
    calculate_lmdi(
      build(codes),
      identity = paste0(
        "emissions:total_activity*",
        "(activity[sector]/total_activity)*",
        "(emissions[sector]/activity[sector])"
      ),
      time_var = year,
      rolling_mean = 3,
      verbose = FALSE
    ) |>
      dplyr::arrange(period, factor_label, component_type) |>
      dplyr::pull(additive)
  }

  # An integer-coded selector must yield the same decomposition as a
  # character-coded one; if it were smoothed as a numeric variable the
  # grouping (and thus the contributions) would be corrupted.
  expect_equal(run(c(1L, 2L)), run(c("a", "b")), tolerance = 1e-6)
})

test_that("calculate_lmdi target rewrite is not gated on a single zero", {
  # Regression for #180: adding one zero row must not change the decomposition
  # of the zero-free rows (behaviour must be continuous). Use slightly
  # inconsistent emissions so a whole-column rewrite would be detectable.
  base <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010, 1000, 0.10, 100,
    2011, 1100, 0.10, 115,
    2012, 1200, 0.10, 120
  )
  with_zero <- dplyr::bind_rows(
    base,
    tibble::tibble(year = 2013, activity = 1300, intensity = 0, emissions = 0)
  )

  period_add <- function(data) {
    suppressWarnings(
      calculate_lmdi(
        data,
        identity = "emissions:activity*intensity",
        time_var = year,
        verbose = FALSE
      )
    ) |>
      dplyr::filter(period == "2010-2011") |>
      dplyr::arrange(factor_label, component_type) |>
      dplyr::pull(additive)
  }

  expect_equal(period_add(base), period_add(with_zero), tolerance = 1e-9)
})


# Closure warning tests --------------------------------------------------------

test_that("calculate_lmdi warns on inconsistent data", {
  data <- lmdi_inconsistent_fixture()

  # Nest expect_warning to capture both warnings from single execution
  expect_warning(
    expect_warning(
      calculate_lmdi(
        data,
        identity = "emissions:activity*intensity",
        time_var = year,
        verbose = FALSE
      ),
      "Additive contributions differ"
    ),
    "Multiplicative contributions differ"
  )
})


# Internal result plumbing -----------------------------------------------------

#' Build the internal arguments `.lmdi_process_all_groups()` expects.
lmdi_internal_args <- function(data) {
  identity <- "emissions:activity*intensity"
  prepared <- whep:::.lmdi_prepare_data(
    data,
    identity,
    "emissions",
    year,
    1,
    FALSE,
    "limit"
  )
  list(
    data = prepared,
    periods = whep:::.lmdi_setup_periods(prepared, year, NULL, NULL),
    identity_info = list(
      identity = identity,
      target_var = "emissions",
      factors = c("activity", "intensity"),
      factor_labels = c("activity", "intensity"),
      target_label_final = "emissions",
      zero_method = "limit"
    )
  )
}

test_that("lmdi period results carry no unsurfaced side output", {
  args <- lmdi_internal_args(lmdi_varying_fixture())

  period_result <- whep:::.lmdi_calc_period(
    args$data,
    args$periods,
    1,
    year,
    NULL,
    args$identity_info,
    list(cols = character(0), values = NULL)
  )
  expect_true(tibble::is_tibble(period_result))

  all_results <- whep:::.lmdi_process_all_groups(
    args$data,
    args$periods,
    year,
    NULL,
    args$identity_info,
    character(0)
  )
  expect_named(all_results, "results")
})

test_that("calculate_lmdi total output keeps every per-period target field", {
  data <- lmdi_varying_fixture()

  result <- calculate_lmdi(
    data,
    identity = "emissions:activity*intensity",
    time_var = year,
    output_format = "total",
    verbose = FALSE
  )

  expected <- tibble::tibble(
    period = paste(data$year[-nrow(data)], data$year[-1], sep = "-"),
    target_initial = data$emissions[-nrow(data)],
    target_final = data$emissions[-1]
  ) |>
    dplyr::mutate(total_change = target_final - target_initial)

  expect_equal(
    result |>
      dplyr::filter(component_type == "target") |>
      dplyr::select(period, target_initial, target_final, total_change),
    expected
  )
})

# Logarithmic mean weight ------------------------------------------------------

#' Two period totals that are equal in exact arithmetic but one ulp apart.
#'
#' The pair has to be *accumulated*, not written down. Two literals that look
#' equal are bit-identical, so the exact-equality test catches them and an
#' in-memory pair of constants stays green on the broken code -- the same trap
#' PR 1068 hit with `read_soil_ph()`, where a fixture held in memory never
#' exercised the defect. Here the same six item-level values are folded in two
#' different orders, as two independently aggregated period sums are in a real
#' panel: double addition is not associative, so the totals are mathematically
#' equal and differ by one ulp as doubles. A left fold is used rather than
#' `sum()` because `sum()` accumulates in long double on some platforms and
#' would there agree bit for bit.
lmdi_ulp_pair_fixture <- function() {
  items <- c(53728.8, 92562.9, 95662.2, 95680.0, 97779.9, 88685.5)
  list(
    high = purrr::reduce(items, `+`),
    low = purrr::reduce(rev(items), `+`)
  )
}

test_that("log-mean fixture really is an accumulated, non-identical pair", {
  pair <- lmdi_ulp_pair_fixture()

  expect_false(pair$high == pair$low)
  expect_equal(pair$high, pair$low)
})

test_that(".log_mean weights two equal accumulated sums by their value", {
  pair <- lmdi_ulp_pair_fixture()

  # Exactly equal inputs, the case the old exact test did catch.
  expect_equal(whep:::.log_mean(500, 500), 500)
  # A genuine change still follows the closed form.
  expect_equal(whep:::.log_mean(110, 100), 10 / log(1.1))
  # One ulp of accumulation residue must not move the weight. The old
  # exact-equality test missed this pair and returned 262144 for the first
  # ordering, 49.98 percent below the correct 524099.3.
  expect_equal(whep:::.log_mean(pair$high, pair$low), pair$high)
  expect_equal(whep:::.log_mean(pair$low, pair$high), pair$high)
})

test_that(".log_mean keeps its non-positive and missing-input behaviour", {
  expect_equal(whep:::.log_mean(0, 0), 0)
  expect_equal(whep:::.log_mean(-5, -5), -5)
  expect_equal(whep:::.log_mean(10, 0), 0)
  expect_equal(whep:::.log_mean(0, 10), 0)
  expect_equal(whep:::.log_mean(-10, 10), 0)
  expect_equal(whep:::.log_mean(NA_real_, 10), NA_real_)
  expect_equal(
    whep:::.log_mean(c(100, 100, 0, NA), c(100, 200, 10, 5)),
    c(100, -100 / log(0.5), 0, NA)
  )
})

test_that("calculate_lmdi does not amplify accumulation residue", {
  pair <- lmdi_ulp_pair_fixture()
  # A period over which production is unchanged, to the last ulp of two
  # independently accumulated totals, while area doubles and yield halves.
  # The logarithmic mean weight is then the common total, and each factor
  # contributes plus or minus total times log(2).
  data <- tibble::tibble(
    year = c(2000, 2001),
    area = c(1000, 2000),
    prod = c(pair$low, pair$high)
  ) |>
    dplyr::mutate(yield = prod / area)

  result <- calculate_lmdi(
    data,
    identity = "prod:area*yield",
    time_var = year,
    verbose = FALSE
  )

  additive <- result |>
    dplyr::filter(component_type == "factor") |>
    dplyr::select(factor_label, additive)

  expect_equal(
    additive$additive[additive$factor_label == "area"],
    pair$high * log(2)
  )
  expect_equal(
    additive$additive[additive$factor_label == "yield"],
    -pair$high * log(2)
  )
})

# Logarithmic mean accuracy (#1089) ---------------------------------------------

test_that(".log_mean is correct to rounding at and around the switch point", {
  pair <- log_mean_switch_pairs()
  expected <- log_mean_series_reference(pair$a, pair$b)

  # log(a) - log(b) keeps only ~8 significant digits here, so the previous
  # far branch was off by up to 5e-8 relative just above sqrt(eps).
  expect_lte(
    max(abs(whep:::.log_mean(pair$a, pair$b) / expected - 1)),
    4 * .Machine$double.eps
  )
  expect_lte(
    max(abs(whep:::.log_mean(pair$b, pair$a) / expected - 1)),
    4 * .Machine$double.eps
  )
})

test_that(".log_mean stays accurate for large and extreme ratios", {
  k <- c(1, 2, 10, 40, 60)
  expected <- (2^k - 1) / (k * log(2))

  expect_equal(whep:::.log_mean(2^k, 1), expected, tolerance = 4 * 2^-52)
  expect_equal(whep:::.log_mean(1, 2^k), expected, tolerance = 4 * 2^-52)
  expect_equal(
    whep:::.log_mean(2^-k, 1),
    expected * 2^-k,
    tolerance = 4 * 2^-52
  )
  # A ratio beyond the double range must not overflow to a zero weight.
  expect_equal(
    whep:::.log_mean(1e300, 1e-300),
    (1e300 - 1e-300) / (log(1e300) - log(1e-300)),
    tolerance = 4 * 2^-52
  )
  expect_equal(whep:::.log_mean(1, 1e-12), (1 - 1e-12) / log(1e12))
})

# Numeric helper columns are not balancing keys (#1232) -------------------------

#' A panel shaped like `.build_urban_panel()`: the identity's variables plus
#' two numeric helper columns (`excr_h`, `recycled`) outside the identity.
lmdi_helper_column_fixture <- function() {
  tibble::tibble(
    year = 2000:2003,
    excr_h = c(10, 11, 12, 13),
    recycled = c(1, 1.2, 1.1, 1.3),
    population = c(2, 2.1, 2.2, 2.3)
  ) |>
    dplyr::mutate(
      excr_pc = excr_h / population,
      loss_frac = 1 - recycled / excr_h,
      loss = excr_h - recycled
    )
}

test_that("numeric columns outside the identity do not balance the panel", {
  data <- lmdi_helper_column_fixture()
  identity <- "loss:population*excr_pc*loss_frac"

  vars <- whep:::.lmdi_extract_vars(data, identity, "loss", year)
  prepared <- whep:::.lmdi_prepare_data(
    data,
    identity,
    "loss",
    year,
    1,
    FALSE,
    "limit"
  )

  expect_equal(vars$group_cols, character(0))
  # Keyed on the helper columns this balanced to 4^3 = 64 rows.
  expect_equal(nrow(prepared), nrow(data))
})

test_that("helper columns leave a correct decomposition unchanged", {
  data <- lmdi_helper_column_fixture()
  identity <- "loss:population*excr_pc*loss_frac"

  with_helpers <- calculate_lmdi(data, identity, verbose = FALSE)
  without_helpers <- data |>
    dplyr::select(-excr_h, -recycled) |>
    calculate_lmdi(identity, verbose = FALSE)

  expect_identical(with_helpers, without_helpers)
})

test_that("helper columns do not split rolling-mean series", {
  data <- lmdi_rolling_fixture() |>
    dplyr::mutate(helper = seq_along(year) * 1.5)
  identity <- "emissions:activity*intensity"

  with_helper <- calculate_lmdi(
    data,
    identity,
    rolling_mean = 3,
    verbose = FALSE
  )
  without_helper <- data |>
    dplyr::select(-helper) |>
    calculate_lmdi(identity, rolling_mean = 3, verbose = FALSE)

  expect_identical(with_helper, without_helper)
})

test_that("a numeric `.by` column still balances the panel", {
  data <- tibble::tribble(
    ~area_code, ~year, ~activity, ~intensity, ~helper,
    1L,         2010,  1000,      0.10,       7.5,
    1L,         2011,  1100,      0.11,       8.5,
    2L,         2010,  2000,      0.05,       9.5
  ) |>
    dplyr::mutate(emissions = activity * intensity)
  identity <- "emissions:activity*intensity"

  vars <- whep:::.lmdi_extract_vars(
    data,
    identity,
    "emissions",
    year,
    .by = "area_code"
  )
  prepared <- whep:::.lmdi_prepare_data(
    data,
    identity,
    "emissions",
    year,
    1,
    FALSE,
    "limit",
    .by = "area_code"
  )

  expect_equal(vars$group_cols, "area_code")
  # Only the missing (area 2, 2011) row is added, not one per helper value.
  expect_equal(nrow(prepared), 4)
  expect_equal(
    prepared |>
      dplyr::filter(area_code == 2L, year == 2011) |>
      nrow(),
    1
  )
})


# Zero values: analytical limit (#69) ------------------------------------------

lmdi_zero_run <- function(data, identity, ...) {
  calculate_lmdi(data, identity = identity, verbose = FALSE, ...)
}

# Largest |target change - sum of factor contributions| over every period.
lmdi_closure_gap <- function(result) {
  result |>
    dplyr::summarise(
      gap = abs(
        sum(additive[component_type == "target"]) -
          sum(additive[component_type == "factor"])
      ),
      .by = dplyr::any_of(c("period", "country"))
    ) |>
    dplyr::pull(gap) |>
    max()
}

lmdi_factor_add <- function(result, label) {
  result |>
    dplyr::filter(component_type == "factor", factor_label == label) |>
    dplyr::pull(additive)
}

# A sector that is absent at the start, present in the middle and absent again
# at the end, next to one that is always present and one that is zero in every
# year.
lmdi_zero_sector_fixture <- function() {
  tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010,  "a",     100,       10,
    2010,  "b",     0,         0,
    2010,  "c",     0,         0,
    2011,  "a",     120,       12,
    2011,  "b",     30,        6,
    2011,  "c",     0,         0,
    2012,  "a",     150,       12,
    2012,  "b",     0,         0,
    2012,  "c",     0,         0
  ) |>
    dplyr::mutate(total_activity = sum(activity), .by = year)
}

lmdi_structural_identity <- paste0(
  "emissions:total_activity*(activity[sector]/total_activity)*",
  "(emissions[sector]/activity[sector])"
)

test_that("limit decomposition is perfect with zeros at start, end, both", {
  simple <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  100,       0,          0,
    2011,  200,       0.5,        100,
    2012,  250,       0,          0,
    2013,  300,       0,          0,
    2014,  300,       0.2,        60
  )
  expect_no_warning(
    simple_result <- lmdi_zero_run(simple, "emissions:activity*intensity")
  )
  expect_lt(lmdi_closure_gap(simple_result), 1e-10)
  expect_equal(
    simple_result |>
      dplyr::filter(component_type == "target") |>
      dplyr::pull(additive),
    c(100, -100, 0, 60)
  )

  expect_no_warning(
    sector_result <- lmdi_zero_run(
      lmdi_zero_sector_fixture(),
      lmdi_structural_identity
    )
  )
  expect_lt(lmdi_closure_gap(sector_result), 1e-10)
  expect_equal(
    sector_result |>
      dplyr::filter(component_type == "target") |>
      dplyr::pull(additive),
    c(8, -6)
  )
})

test_that("limit gives the whole change to the factor leaving zero", {
  testthat::skip_if_not_installed("pointblank")
  data <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  100,       0,          0,
    2011,  200,       0.5,        100,
    2012,  250,       0,          0
  )
  result <- lmdi_zero_run(data, "emissions:activity*intensity")

  expect_equal(lmdi_factor_add(result, "activity"), c(0, 0))
  expect_equal(lmdi_factor_add(result, "intensity"), c(100, -100))
  pointblank::expect_col_vals_in_set(
    result,
    method_zero_handling,
    set = "limit"
  )
})

test_that("limit gives a new sector's emissions to the structure effect", {
  result <- lmdi_zero_run(lmdi_zero_sector_fixture(), lmdi_structural_identity)
  first <- result |> dplyr::filter(period == "2010-2011")
  # Sector a alone (standard LMDI-I), plus sector b's 6 t on the share factor.
  weight_a <- whep:::.log_mean(12, 10)
  expect_equal(
    lmdi_factor_add(first, "activity[sector]/total_activity"),
    weight_a * log((120 / 150) / (100 / 100)) + 6
  )
  expect_equal(lmdi_factor_add(first, "emissions[sector]/activity[sector]"), 0)
})

test_that("limit splits a change among simultaneously zero factors", {
  data <- tibble::tribble(
    ~year, ~a, ~b, ~c, ~v,
    2010,  0,  0,  2,  0,
    2011,  3,  4,  5,  60
  )
  result <- lmdi_zero_run(data, "v:a*b*c")

  expect_equal(lmdi_factor_add(result, "a"), 30)
  expect_equal(lmdi_factor_add(result, "b"), 30)
  expect_equal(lmdi_factor_add(result, "c"), 0)
})

test_that("limit is the small-value result as the constant tends to zero", {
  # Hand-computed small-value LMDI with delta = 1e-300 (far below the
  # package's 1e-12): its error against the limit decays like
  # 1 / log(1 / delta), so it must land within about one percent.
  delta <- 1e-300
  f0 <- c(activity = 100, intensity = delta)
  f_final <- c(activity = 200, intensity = 0.5)
  weight <- whep:::.log_mean(prod(f_final), prod(f0))
  small_value <- unname(weight * log(f_final / f0))

  data <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  100,       0,          0,
    2011,  200,       0.5,        100
  )
  result <- lmdi_zero_run(data, "emissions:activity*intensity")

  expect_equal(
    lmdi_factor_add(result, "intensity"),
    small_value[2],
    tolerance = 0.01
  )
  expect_lt(abs(lmdi_factor_add(result, "activity") - small_value[1]), 0.2)
  expect_gt(small_value[1], 0)
})

test_that("limit and small value move attribution by a measurable amount", {
  testthat::skip_if_not_installed("pointblank")
  data <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  100,       0,          0,
    2011,  200,       0.5,        100
  )
  identity <- "emissions:activity*intensity"
  limit <- lmdi_zero_run(data, identity)
  small <- lmdi_zero_run(data, identity, zero_method = "small_value")

  # With 1e-12 the weight is 100 / log(1e14), so activity keeps
  # 100 * log(2) / log(1e14), about 2.5 of the 100.
  expect_equal(
    lmdi_factor_add(small, "activity"),
    (100 - 1e-10) / log(100 / 1e-10) * log(2)
  )
  expect_equal(lmdi_factor_add(limit, "activity"), 0)
  pointblank::expect_col_vals_in_set(
    small,
    method_zero_handling,
    set = "small_value"
  )
})

test_that("limit closes a ratio identity that small value breaks (#69)", {
  # A non-simple identity is never re-derived after epsilon replacement, so
  # `pop * (gdp / pop) * intensity` no longer equals `emissions` there.
  data <- tibble::tribble(
    ~year, ~pop, ~gdp, ~intensity, ~emissions,
    2010,  10,   1000, 0,          0,
    2011,  11,   1200, 0.1,        120
  )
  identity <- "emissions:pop*(gdp/pop)*intensity"

  expect_no_warning(limit <- lmdi_zero_run(data, identity))
  expect_lt(lmdi_closure_gap(limit), 1e-10)
  expect_equal(lmdi_factor_add(limit, "intensity"), 120)

  small_value_warnings <- testthat::capture_warnings(
    lmdi_zero_run(data, identity, zero_method = "small_value")
  )
  expect_match(
    small_value_warnings,
    "cannot keep a ratio identity",
    all = FALSE
  )
  expect_match(
    small_value_warnings,
    "Additive contributions differ",
    all = FALSE
  )
})

test_that("limit leaves zero-free decompositions unchanged", {
  identity <- "emissions:activity*intensity"
  data <- lmdi_varying_fixture()
  limit <- lmdi_zero_run(data, identity)
  small <- lmdi_zero_run(data, identity, zero_method = "small_value")

  expect_equal(limit$additive, small$additive, tolerance = 1e-12)
  expect_equal(limit$multiplicative, small$multiplicative, tolerance = 1e-12)

  sectors <- lmdi_sector_fixture() |>
    dplyr::mutate(total_activity = sum(activity), .by = year)
  sector_limit <- lmdi_zero_run(sectors, lmdi_structural_identity)
  sector_small <- lmdi_zero_run(
    sectors,
    lmdi_structural_identity,
    zero_method = "small_value"
  )
  expect_equal(sector_limit$additive, sector_small$additive, tolerance = 1e-12)
  expect_equal(
    sector_limit$multiplicative,
    sector_small$multiplicative,
    tolerance = 1e-12
  )
})

test_that("limit is perfect per group with .by and after rolling mean", {
  data <- tibble::tribble(
    ~country, ~year, ~activity, ~intensity, ~emissions,
    "ESP",    2010,  100,       0,          0,
    "ESP",    2011,  110,       0.2,        22,
    "FRA",    2010,  200,       0.1,        20,
    "FRA",    2011,  220,       0,          0
  )
  result <- lmdi_zero_run(
    data,
    "emissions:activity*intensity",
    .by = "country"
  )
  expect_lt(lmdi_closure_gap(result), 1e-10)

  smoothed <- tibble::tibble(
    year = 2010:2015,
    activity = c(100, 110, 120, 130, 140, 150),
    intensity = c(0, 0, 0.1, 0.2, 0.1, 0)
  ) |>
    dplyr::mutate(emissions = activity * intensity)
  rolled <- lmdi_zero_run(
    smoothed,
    "emissions:activity*intensity",
    rolling_mean = 3
  )
  expect_lt(lmdi_closure_gap(rolled), 1e-10)
})

test_that("limit reports multiplicative indices as NA at a zero aggregate", {
  data <- tibble::tribble(
    ~year, ~activity, ~intensity, ~emissions,
    2010,  100,       0,          0,
    2011,  200,       0.5,        100
  )
  expect_no_warning(
    result <- lmdi_zero_run(data, "emissions:activity*intensity")
  )
  factors <- result |> dplyr::filter(component_type == "factor")
  expect_true(all(is.na(factors$multiplicative)))
})

test_that("limit warns and returns NA when a factor diverges", {
  # Positive emissions over zero activity: activity -> 0 and intensity -> Inf
  # while the target stays finite, which has no finite decomposition.
  data <- tibble::tribble(
    ~year, ~activity, ~emissions,
    2010,  0,         5,
    2011,  10,        8
  )
  expect_warning(
    result <- lmdi_zero_run(data, "emissions:activity*(emissions/activity)"),
    "no finite value"
  )
  expect_true(is.na(lmdi_factor_add(result, "activity")))
})

test_that("calculate_lmdi rejects an unknown zero_method", {
  expect_error(
    lmdi_zero_run(
      lmdi_basic_fixture(),
      "emissions:activity*intensity",
      zero_method = "epsilon"
    ),
    class = "rlang_error"
  )
})

# Vectorized multi-group & multi-level structural parity -----------------------

test_that("vectorized LMDI closes on multi-.by 2-level structural panels with zeros", {
  set.seed(99)
  panel <- tidyr::expand_grid(
    region = factor(c("EU", "NA"), levels = c("NA", "EU")),
    country = c("ESP", "FRA"),
    year = 2010:2012,
    sector = c("crop", "livestock"),
    fuel = c("diesel", "elec")
  ) |>
    dplyr::mutate(
      activity = stats::runif(dplyr::n(), 20, 200),
      activity = dplyr::if_else(
        country == "ESP" & year == 2011 & sector == "crop" & fuel == "elec",
        0,
        activity
      ),
      emissions = activity * stats::runif(dplyr::n(), 0.1, 0.5)
    ) |>
    dplyr::mutate(
      total_activity = sum(activity),
      .by = c(region, country, year)
    )

  identity <- paste0(
    "emissions:total_activity*",
    "(activity[sector]/total_activity)*",
    "(activity[sector+fuel]/activity[sector])*",
    "(emissions[sector+fuel]/activity[sector+fuel])"
  )

  res_lim <- expect_no_warning(
    calculate_lmdi(
      panel,
      identity = identity,
      time_var = year,
      periods = c(2010, 2011, 2012),
      periods_2 = c(2010, 2012),
      .by = c("region", "country"),
      output_format = "total",
      verbose = FALSE,
      zero_method = "limit"
    )
  )

  # Factor levels and schema preserved
  expect_s3_class(res_lim$region, "factor")
  expect_identical(levels(res_lim$region), c("NA", "EU"))
  expect_equal(nrow(res_lim), 4L * 3L * 5L)

  # Exact additive closure across all (region, country, period)
  gaps <- res_lim |>
    dplyr::summarise(
      gap = abs(
        sum(additive[component_type == "target"]) -
          sum(additive[component_type == "factor"])
      ),
      .by = c(region, country, period)
    )
  expect_lt(max(gaps$gap), 1e-12)

  # Matches per-period `.lmdi_calc_period()` to <= 1e-12
  prepared <- whep:::.lmdi_prepare_data(
    panel,
    identity,
    "emissions",
    year,
    1,
    FALSE,
    "limit",
    .by = c("region", "country")
  )
  periods_tbl <- whep:::.lmdi_setup_periods(
    prepared,
    year,
    c(2010, 2011, 2012),
    c(2010, 2012)
  )
  id_parsed <- whep:::.parse_identity(identity)
  id_info <- list(
    identity = identity,
    target_var = id_parsed$target,
    factors = id_parsed$factors,
    factor_labels = id_parsed$factors,
    target_label_final = id_parsed$target,
    zero_method = "limit"
  )
  esp_eu <- dplyr::filter(prepared, region == "EU", country == "ESP")
  per1 <- whep:::.lmdi_calc_period(
    esp_eu,
    periods_tbl,
    1L,
    year,
    c("sector", "fuel"),
    id_info,
    list(
      cols = c("region", "country"),
      values = list(
        region = factor("EU", levels = c("NA", "EU")),
        country = "ESP"
      )
    )
  )
  vec1 <- dplyr::filter(
    res_lim,
    region == "EU",
    country == "ESP",
    period == "2010-2011"
  )
  expect_equal(vec1$additive, per1$additive, tolerance = 1e-12)
  expect_equal(vec1$multiplicative, per1$multiplicative, tolerance = 1e-12)
})

test_that("vectorized LMDI handles NA keys, missing periods, and multi-group warnings", {
  # NA in .by is skipped cleanly; panel balancing completes FRA 2011 as zero,
  # while unbalanced .lmdi_process_all_groups() skips FRA's missing period.
  data_na_by <- tibble::tribble(
    ~country, ~year, ~activity, ~intensity, ~emissions,
    "ESP",    2010,  100,       0.1,        10,
    "ESP",    2011,  120,       0.1,        12,
    "FRA",    2010,  200,       0.2,        40,
    NA,       2010,  50,        0.1,        5,
    NA,       2011,  60,        0.1,        6
  )
  res_na <- calculate_lmdi(
    data_na_by,
    identity = "emissions:activity*intensity",
    time_var = year,
    periods = c(2010, 2011),
    .by = "country",
    verbose = FALSE
  )
  expect_equal(unique(res_na$country), c("ESP", "FRA"))
  unbal_res <- whep:::.lmdi_process_all_groups(
    data_na_by,
    tibble::tibble(t0 = 2010, t_t = 2011),
    year,
    NULL,
    list(
      identity = "emissions:activity*intensity",
      target_var = "emissions",
      factors = c("activity", "intensity"),
      factor_labels = c("activity", "intensity"),
      target_label_final = "emissions",
      zero_method = "limit"
    ),
    "country"
  )
  expect_equal(unique(unbal_res$results[[1L]]$country), "ESP")

  # NA in selector column routes cleanly through fallback with exact closure
  data_na_sel <- tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010,  "a",     100,       10,
    2010,  NA,      50,        5,
    2011,  "a",     120,       12,
    2011,  NA,      60,        6
  ) |>
    dplyr::mutate(total_activity = sum(activity), .by = year)
  res_sel <- suppressWarnings(
    calculate_lmdi(
      data_na_sel,
      identity = paste0(
        "emissions:total_activity*",
        "(activity[sector]/total_activity)*",
        "(emissions[sector]/activity[sector])"
      ),
      time_var = year,
      verbose = FALSE
    )
  )
  expect_true(tibble::is_tibble(res_sel))
  expect_gt(nrow(res_sel), 0L)

  # Multi-group closure warnings include group context
  bad <- tibble::tribble(
    ~country, ~year, ~activity, ~intensity, ~emissions,
    "ESP",    2010,  1000,      0.10,       100,
    "ESP",    2011,  1100,      0.10,       200,
    "FRA",    2010,  500,       0.20,       100,
    "FRA",    2011,  600,       0.20,       150
  )
  warns <- testthat::capture_warnings(
    calculate_lmdi(
      bad,
      identity = "emissions:activity*intensity",
      time_var = year,
      .by = "country",
      verbose = FALSE
    )
  )
  expect_true(any(grepl("2010-2011, ESP", warns)))
  expect_true(any(grepl("2010-2011, FRA", warns)))

  # Empty periods produces empty tibble without error
  empty_res <- calculate_lmdi(
    lmdi_basic_fixture(),
    identity = "emissions:activity*intensity",
    time_var = year,
    periods = c(2090, 2091),
    verbose = FALSE
  )
  expect_identical(empty_res, tibble::tibble())
})

test_that("vectorized rolling mean matches zoo::rollapply across odd/even k, NAs, and irregular groups", {
  vals <- c(10, 25, NA_real_, 40, 15, 30, 50, 5, 20)
  for (k in c(2L, 3L, 4L, 5L)) {
    for (n in c(1L, 2L, 3L, 5L, 9L)) {
      xv <- vals[seq_len(n)]
      ref <- zoo::rollapply(
        xv,
        width = k,
        FUN = function(v) mean(v, na.rm = TRUE),
        align = "center",
        partial = TRUE
      )
      u_out <- whep:::.tlcp_rollmean_uniform(xv, n, 1L, k)
      g_out <- whep:::.tlcp_rollmean_grouped(xv, rep.int(1L, n), k)
      expect_equal(u_out, ref, tolerance = 1e-13)
      expect_equal(g_out, ref, tolerance = 1e-13)
    }
  }

  # Irregular multi-group rolling mean matches per-group zoo::rollapply
  x_irr <- c(1, 2, 3, 10, 20, 30, 40, 50)
  gid <- c(1L, 1L, 1L, 2L, 2L, 2L, 2L, 2L)
  ref_irr <- c(
    zoo::rollapply(
      x_irr[1:3],
      3L,
      \(v) mean(v, na.rm = TRUE),
      align = "center",
      partial = TRUE
    ),
    zoo::rollapply(
      x_irr[4:8],
      3L,
      \(v) mean(v, na.rm = TRUE),
      align = "center",
      partial = TRUE
    )
  )
  expect_equal(
    whep:::.tlcp_rollmean_grouped(x_irr, gid, 3L),
    ref_irr,
    tolerance = 1e-13
  )

  # Restricted provenance propagates through calculate_lmdi()
  df_r <- whep:::.mark_restricted_derived(lmdi_basic_fixture())
  res_r <- calculate_lmdi(
    df_r,
    identity = "emissions:activity*intensity",
    time_var = year,
    rolling_mean = 3,
    verbose = FALSE
  )
  expect_identical(whep::whep_data_access(res_r), "restricted")
  expect_null(attr(res_r, ".internal.selfref"))
})

# data.table input support and attribute hygiene -------------------------------

test_that("calculate_lmdi supports unkeyed and keyed data.table inputs identically to tibble", {
  # Unkeyed and keyed + indexed multi-group panel (.by = "country")
  dt_unkeyed <- data.table::as.data.table(lmdi_country_fixture())
  dt_keyed <- data.table::copy(dt_unkeyed)
  data.table::setkeyv(dt_keyed, c("country", "year"))
  data.table::setindexv(dt_keyed, "year")

  ref_unkeyed <- calculate_lmdi(
    tibble::as_tibble(dt_unkeyed),
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    verbose = FALSE
  )
  res_unkeyed <- calculate_lmdi(
    dt_unkeyed,
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    verbose = FALSE
  )
  expect_identical(res_unkeyed, ref_unkeyed)
  expect_null(attr(res_unkeyed, ".internal.selfref"))
  expect_null(attr(res_unkeyed, "sorted"))
  expect_null(attr(res_unkeyed, "index"))

  ref_keyed <- calculate_lmdi(
    tibble::as_tibble(dt_keyed),
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    verbose = FALSE
  )
  res_keyed <- calculate_lmdi(
    dt_keyed,
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    verbose = FALSE
  )
  expect_identical(res_keyed, ref_keyed)
  expect_null(attr(res_keyed, ".internal.selfref"))
  expect_null(attr(res_keyed, "sorted"))
  expect_null(attr(res_keyed, "index"))

  # .by = NULL on unkeyed and keyed data.table (keyed on year)
  dt_null_u <- data.table::as.data.table(lmdi_varying_fixture())
  dt_null_k <- data.table::copy(dt_null_u)
  data.table::setkeyv(dt_null_k, "year")

  ref_null <- calculate_lmdi(
    tibble::as_tibble(dt_null_u),
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE
  )
  res_null_u <- calculate_lmdi(
    dt_null_u,
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE
  )
  res_null_k <- calculate_lmdi(
    dt_null_k,
    identity = "emissions:activity*intensity",
    time_var = year,
    verbose = FALSE
  )
  expect_identical(res_null_u, ref_null)
  expect_identical(res_null_k, ref_null)
  expect_null(attr(res_null_k, ".internal.selfref"))
  expect_null(attr(res_null_k, "sorted"))

  # Multi-.by + structural brackets + rolling_mean + both zero_method values
  panel <- tidyr::expand_grid(
    region = c("EU", "NA"),
    country = c("ESP", "FRA"),
    year = 2010:2013,
    sector = c("crop", "livestock")
  ) |>
    dplyr::mutate(
      activity = c(
        100,
        50,
        110,
        60,
        120,
        0,
        130,
        70,
        200,
        80,
        210,
        90,
        220,
        100,
        230,
        110,
        150,
        40,
        160,
        50,
        170,
        60,
        180,
        70,
        250,
        90,
        260,
        95,
        270,
        100,
        280,
        105
      ),
      emissions = activity * 0.25
    ) |>
    dplyr::mutate(
      total_activity = sum(activity),
      .by = c(region, country, year)
    )
  dt_struct <- data.table::as.data.table(panel)
  data.table::setkeyv(dt_struct, c("region", "country", "year", "sector"))
  id_struct <- paste0(
    "emissions:total_activity*",
    "(activity[sector]/total_activity)*",
    "(emissions[sector]/activity[sector])"
  )

  for (zm in c("limit", "small_value")) {
    ref_s <- suppressWarnings(calculate_lmdi(
      tibble::as_tibble(dt_struct),
      identity = id_struct,
      time_var = year,
      .by = c("region", "country"),
      rolling_mean = 3,
      output_format = "total",
      zero_method = zm,
      verbose = FALSE
    ))
    res_s <- suppressWarnings(calculate_lmdi(
      dt_struct,
      identity = id_struct,
      time_var = year,
      .by = c("region", "country"),
      rolling_mean = 3,
      output_format = "total",
      zero_method = zm,
      verbose = FALSE
    ))
    expect_identical(res_s, ref_s)
    expect_null(attr(res_s, ".internal.selfref"))
    expect_null(attr(res_s, "sorted"))
  }
})

test_that("calculate_lmdi never mutates caller data.table in place", {
  dt_unsorted <- data.table::data.table(
    country = c("FRA", "ESP", "FRA", "ESP", "FRA", "ESP"),
    year = c(2012, 2012, 2010, 2010, 2011, 2011),
    activity = c(2400, 1200, 2000, 1000, 2200, 1100),
    intensity = c(0.05, 0.10, 0.05, 0.00, 0.05, 0.11),
    emissions = c(120, 120, 100, 0, 110, 121)
  )
  snap_unsorted <- data.table::copy(dt_unsorted)

  dt_keyed <- data.table::copy(dt_unsorted)
  data.table::setkeyv(dt_keyed, c("country", "year"))
  snap_keyed <- data.table::copy(dt_keyed)

  calculate_lmdi(
    dt_unsorted,
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    rolling_mean = 3,
    zero_method = "small_value",
    verbose = FALSE
  )
  expect_identical(dt_unsorted, snap_unsorted)
  expect_null(data.table::key(dt_unsorted))

  calculate_lmdi(
    dt_keyed,
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    rolling_mean = 3,
    zero_method = "limit",
    verbose = FALSE
  )
  expect_identical(dt_keyed, snap_keyed)
  expect_identical(data.table::key(dt_keyed), c("country", "year"))
})

test_that("LMDI zero-handling and target helpers do not leak data.table attributes", {
  df_base <- tibble::tribble(
    ~country, ~year, ~activity, ~intensity, ~emissions,
    "ESP",    2010,  1000,      0.10,       100,
    "ESP",    2011,  1100,      0.00,       0,
    "ESP",    2012,  NA_real_,  0.10,       120,
    "FRA",    2010,  2000,      0.05,       100,
    "FRA",    2011,  2200,      0.05,       110,
    "FRA",    2012,  2400,      0.05,       120
  )
  dt_keyed <- data.table::as.data.table(df_base)
  data.table::setkeyv(dt_keyed, c("country", "year"))
  data.table::setindexv(dt_keyed, "year")
  snap_keyed <- data.table::copy(dt_keyed)

  num_vars <- c("emissions", "activity", "intensity")
  factors <- c("activity", "intensity")

  z_lim <- whep:::.lmdi_zeros_as_zero(dt_keyed, num_vars, FALSE)
  expect_true(tibble::is_tibble(z_lim))
  expect_null(attr(z_lim, ".internal.selfref"))
  expect_null(attr(z_lim, "sorted"))
  expect_null(attr(z_lim, "index"))
  expect_identical(z_lim, whep:::.lmdi_zeros_as_zero(df_base, num_vars, FALSE))

  z_eps <- whep:::.lmdi_treat_zeros(
    dt_keyed,
    num_vars,
    "emissions",
    factors,
    FALSE
  )
  expect_true(tibble::is_tibble(z_eps))
  expect_null(attr(z_eps, ".internal.selfref"))
  expect_null(attr(z_eps, "sorted"))
  expect_null(attr(z_eps, "index"))
  expect_identical(
    z_eps,
    whep:::.lmdi_treat_zeros(df_base, num_vars, "emissions", factors, FALSE)
  )

  z_rec <- whep:::.lmdi_recompute_target(dt_keyed, "emissions", factors, FALSE)
  expect_true(tibble::is_tibble(z_rec))
  expect_null(attr(z_rec, ".internal.selfref"))
  expect_null(attr(z_rec, "sorted"))
  expect_null(attr(z_rec, "index"))
  expect_identical(
    z_rec,
    whep:::.lmdi_recompute_target(df_base, "emissions", factors, FALSE)
  )

  z_ratio <- whep:::.lmdi_recompute_target(
    dt_keyed,
    "emissions",
    c("emissions/activity", "activity"),
    FALSE
  )
  expect_true(tibble::is_tibble(z_ratio))
  expect_null(attr(z_ratio, ".internal.selfref"))
  expect_null(attr(z_ratio, "sorted"))
  expect_null(attr(z_ratio, "index"))
  expect_identical(z_ratio, df_base)

  expect_identical(dt_keyed, snap_keyed)
})

test_that("LMDI internal indexing helpers handle data.table without crashing", {
  df_base <- tibble::tribble(
    ~country, ~year, ~activity, ~intensity, ~emissions,
    "ESP",    2010,  1000,      0.10,       100,
    "ESP",    2011,  1100,      0.00,       0,
    "ESP",    2012,  NA_real_,  0.10,       120,
    "FRA",    2010,  2000,      0.05,       100,
    "FRA",    2011,  2200,      0.05,       110,
    "FRA",    2012,  2400,      0.05,       120
  )
  dt_unkeyed <- data.table::as.data.table(df_base)
  dt_keyed <- data.table::copy(dt_unkeyed)
  data.table::setkeyv(dt_keyed, c("country", "year"))
  data.table::setindexv(dt_keyed, "year")

  num_vars <- c("emissions", "activity", "intensity")
  factors <- c("activity", "intensity")

  # .lmdi_extract_vars() and .lmdi_key_cols() on unkeyed and keyed data.table
  ref_vars <- whep:::.lmdi_extract_vars(
    df_base,
    "emissions:activity*intensity",
    "emissions",
    year,
    .by = "country"
  )
  expect_identical(
    whep:::.lmdi_extract_vars(
      dt_unkeyed,
      "emissions:activity*intensity",
      "emissions",
      year,
      .by = "country"
    ),
    ref_vars
  )
  expect_identical(
    whep:::.lmdi_extract_vars(
      dt_keyed,
      "emissions:activity*intensity",
      "emissions",
      year,
      .by = "country"
    ),
    ref_vars
  )

  ref_keys <- whep:::.lmdi_key_cols(
    df_base,
    c("year", num_vars),
    character(0),
    "country"
  )
  expect_identical(
    whep:::.lmdi_key_cols(
      dt_unkeyed,
      c("year", num_vars),
      character(0),
      "country"
    ),
    ref_keys
  )
  expect_identical(
    whep:::.lmdi_key_cols(
      dt_keyed,
      c("year", num_vars),
      character(0),
      "country"
    ),
    ref_keys
  )

  # .tlcp_lmdi_balance_fast() on unkeyed, keyed, and duplicate-key data.table
  ref_bal <- whep:::.tlcp_lmdi_balance_fast(
    df_base,
    c("year", "country"),
    num_vars
  )
  expect_identical(
    whep:::.tlcp_lmdi_balance_fast(dt_unkeyed, c("year", "country"), num_vars),
    ref_bal
  )
  expect_identical(
    whep:::.tlcp_lmdi_balance_fast(dt_keyed, c("year", "country"), num_vars),
    ref_bal
  )

  dt_dup <- data.table::data.table(
    country = c("ESP", "ESP", "ESP"),
    year = c(2010, 2010, 2011),
    activity = c(500, 500, 1100),
    intensity = c(0.1, 0.1, 0.1),
    emissions = c(50, 50, 110)
  )
  data.table::setkeyv(dt_dup, c("country", "year"))
  expect_null(
    whep:::.tlcp_lmdi_balance_fast(dt_dup, c("year", "country"), num_vars)
  )

  # .lmdi_calc_effective_k() and .lmdi_process_all_groups() on data.table
  expect_identical(
    whep:::.lmdi_calc_effective_k(dt_unkeyed, year, "country", 5, FALSE),
    whep:::.lmdi_calc_effective_k(df_base, year, "country", 5, FALSE)
  )
  expect_identical(
    whep:::.lmdi_calc_effective_k(dt_keyed, year, "country", 5, FALSE),
    whep:::.lmdi_calc_effective_k(df_base, year, "country", 5, FALSE)
  )

  dt_m <- data.table::data.table(
    region = c("EU", "EU", "NA", "NA"),
    country = c("ESP", "ESP", "USA", "USA"),
    year = c(2010, 2011, 2010, 2011),
    sector = c("a", "a", "a", "a"),
    activity = c(100, 110, 200, 220),
    intensity = c(0.1, 0.1, 0.2, 0.2),
    emissions = c(10, 11, 40, 44)
  )
  data.table::setkeyv(dt_m, c("region", "country", "year"))
  id_info <- list(
    identity = "emissions:activity*intensity",
    target_var = "emissions",
    factors = factors,
    factor_labels = factors,
    target_label_final = "emissions",
    zero_method = "limit"
  )
  per_tbl <- tibble::tibble(t0 = 2010, t_t = 2011)
  expect_identical(
    whep:::.lmdi_process_all_groups(
      dt_m,
      per_tbl,
      year,
      "sector",
      id_info,
      c("region", "country")
    ),
    whep:::.lmdi_process_all_groups(
      tibble::as_tibble(dt_m),
      per_tbl,
      year,
      "sector",
      id_info,
      c("region", "country")
    )
  )

  # .lmdi_calc_contributions() and .lmdi_contributions_limit() on data.table
  d0_dt <- data.table::data.table(
    sector = "a",
    activity = 100,
    intensity = 0.1,
    emissions = 10
  )
  df_dt <- data.table::data.table(
    sector = "a",
    activity = 110,
    intensity = 0.1,
    emissions = 11
  )
  p_dt <- list(d0 = d0_dt, d_final = df_dt, t0 = 2010, t_final = 2011)
  p_tbl <- list(
    d0 = tibble::as_tibble(d0_dt),
    d_final = tibble::as_tibble(df_dt),
    t0 = 2010,
    t_final = 2011
  )
  g_info <- whep:::.lmdi_setup_groups(p_tbl$d0, "sector")
  p_tots <- list(y0_total = 10, y_final_total = 11, total_change = 1)
  expect_identical(
    whep:::.lmdi_contributions_limit(p_dt, g_info, id_info, p_tots),
    whep:::.lmdi_contributions_limit(p_tbl, g_info, id_info, p_tots)
  )
  id_small <- utils::modifyList(id_info, list(zero_method = "small_value"))
  expect_identical(
    whep:::.lmdi_calc_contributions(p_dt, g_info, id_small, p_tots),
    whep:::.lmdi_calc_contributions(p_tbl, g_info, id_small, p_tots)
  )
})

test_that("calculate_lmdi preserves restricted provenance for data.table, data.frame, and tibble", {
  base_tbl <- lmdi_country_fixture()

  # Restricted keyed data.table (class + whep_access attribute)
  dt_r <- data.table::as.data.table(base_tbl)
  data.table::setkeyv(dt_r, c("country", "year"))
  dt_r <- whep:::.mark_restricted_derived(dt_r)
  snap_dt_r <- data.table::copy(dt_r)

  res_dt_r <- calculate_lmdi(
    dt_r,
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    rolling_mean = 3,
    verbose = FALSE
  )
  ref_tbl_r <- calculate_lmdi(
    tibble::as_tibble(dt_r),
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    rolling_mean = 3,
    verbose = FALSE
  )
  expect_identical(whep::whep_data_access(res_dt_r), "restricted")
  expect_s3_class(res_dt_r, "whep_restricted_tbl")
  expect_null(attr(res_dt_r, ".internal.selfref"))
  expect_null(attr(res_dt_r, "sorted"))
  expect_identical(res_dt_r, ref_tbl_r)
  expect_identical(dt_r, snap_dt_r)

  # Empty result path still preserves restricted provenance without dt attrs
  empty_dt_r <- calculate_lmdi(
    dt_r,
    identity = "emissions:activity*intensity",
    time_var = year,
    periods = c(2090, 2091),
    .by = "country",
    verbose = FALSE
  )
  expect_identical(whep::whep_data_access(empty_dt_r), "restricted")
  expect_s3_class(empty_dt_r, "whep_restricted_tbl")
  expect_equal(nrow(empty_dt_r), 0L)
  expect_null(attr(empty_dt_r, ".internal.selfref"))
  expect_null(attr(empty_dt_r, "sorted"))

  # Restricted data.table via data_access column
  dt_col_r <- data.table::as.data.table(base_tbl)
  data.table::set(dt_col_r, j = "data_access", value = "restricted")
  res_col_r <- calculate_lmdi(
    dt_col_r,
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    verbose = FALSE
  )
  expect_identical(whep::whep_data_access(res_col_r), "restricted")
  expect_s3_class(res_col_r, "whep_restricted_tbl")
  expect_null(attr(res_col_r, ".internal.selfref"))
  expect_null(attr(res_col_r, "sorted"))

  # Restricted plain data.frame (both column-based and attribute-marked)
  df_col_r <- as.data.frame(base_tbl)
  df_col_r$data_access <- "restricted"
  res_df_col <- calculate_lmdi(
    df_col_r,
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    verbose = FALSE
  )
  expect_identical(whep::whep_data_access(res_df_col), "restricted")
  expect_s3_class(res_df_col, "whep_restricted_tbl")
  expect_identical(res_df_col, res_col_r)

  df_mark_r <- whep:::.mark_restricted_derived(as.data.frame(base_tbl))
  res_df_mark <- calculate_lmdi(
    df_mark_r,
    identity = "emissions:activity*intensity",
    time_var = year,
    .by = "country",
    verbose = FALSE
  )
  expect_identical(whep::whep_data_access(res_df_mark), "restricted")
  expect_s3_class(res_df_mark, "whep_restricted_tbl")
})
