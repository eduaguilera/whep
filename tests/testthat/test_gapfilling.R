# Helper fixtures --------------------------------------------------------------

fill_linear_fixture <- function() {
  tibble::tribble(
    ~category, ~year, ~value,
    "a", 2015, NA,
    "a", 2016, 3,
    "a", 2017, NA,
    "a", 2018, NA,
    "a", 2019, 0,
    "a", 2020, NA,
    "b", 2015, 1,
    "b", 2016, NA,
    "b", 2017, NA,
    "b", 2018, NA,
    "b", 2019, 5,
    "b", 2020, NA
  )
}

# One series with an opening gap, an interior gap and a trailing gap, so that
# all three fill directions are exercised at once.
one_series_with_gaps <- function() {
  tibble::tribble(
    ~year, ~value,
    2015, NA,
    2016, 3,
    2017, NA,
    2018, NA,
    2019, 0,
    2020, NA
  )
}

# The row orders an order-invariance check runs through: as given, fully
# reversed (which is what breaks a positional carry-forward or a centered
# moving average), and one scramble that also interleaves the groups.
hostile_row_orders <- function(data) {
  n <- nrow(data)
  scramble <- c(seq(2L, n, by = 2L), seq(1L, n, by = 2L))
  list(
    as_given = data,
    reversed = data[rev(seq_len(n)), ],
    scrambled = data[scramble, ]
  )
}

simple_linear_series <- function() {
  tibble::tribble(
    ~year, ~value,
    2015, 10,
    2016, NA,
    2017, NA,
    2018, NA,
    2019, 20
  )
}

single_anchor_series <- function(anchor = 42) {
  tibble::tribble(
    ~year, ~value,
    2015, NA,
    2016, anchor,
    2017, NA
  )
}

fill_sum_fixture <- function() {
  tibble::tribble(
    ~category, ~year, ~value, ~change_variable,
    "a", 2014, NA, 2,
    "a", 2015, NA, 3,
    "a", 2016, 3, 2,
    "a", 2017, NA, 3,
    "a", 2018, NA, 4,
    "a", 2019, 0, 1,
    "a", 2020, NA, 1,
    "b", 2015, 1, 0,
    "b", 2016, NA, 0,
    "b", 2017, NA, 0,
    "b", 2018, NA, 0,
    "b", 2019, 5, 0,
    "b", 2020, NA, 1
  )
}

# fill_linear ------------------------------------------------------------------

testthat::test_that("fill_linear fills gaps and preserves originals", {
  testthat::skip_if_not_installed("pointblank")
  result <- fill_linear_fixture() |>
    fill_linear(value, .by = "category")

  result |>
    pointblank::expect_col_exists("source_value") |>
    pointblank::expect_col_vals_in_set(
      source_value,
      c(
        "Original",
        "Linear interpolation",
        "Last value carried forward",
        "First value carried backwards"
      )
    ) |>
    pointblank::expect_col_vals_not_null(value) |>
    pointblank::expect_col_vals_equal(
      value,
      c(3, 0, 1, 5),
      preconditions = \(df) df |> dplyr::filter(source_value == "Original")
    )

  dplyr::is_grouped_df(result) |>
    testthat::expect_false()
})

testthat::test_that("fill_linear interpolates between anchor points, and adds flags", {
  fill_linear_fixture() |>
    fill_linear(
      value,
      interpolate = TRUE,
      fill_forward = FALSE,
      fill_backward = FALSE,
      .by = "category"
    ) |>
    testthat::expect_equal(
      tibble::tribble(
        ~category, ~year, ~value, ~source_value,
        "a", 2015, NA, "Gap not filled",
        "a", 2016, 3, "Original",
        "a", 2017, 2, "Linear interpolation",
        "a", 2018, 1, "Linear interpolation",
        "a", 2019, 0, "Original",
        "a", 2020, NA, "Gap not filled",
        "b", 2015, 1, "Original",
        "b", 2016, 2, "Linear interpolation",
        "b", 2017, 3, "Linear interpolation",
        "b", 2018, 4, "Linear interpolation",
        "b", 2019, 5, "Original",
        "b", 2020, NA, "Gap not filled"
      )
    )
})

testthat::test_that("fill_linear carries values backward from first anchor, and adds flags", {
  fill_linear_fixture() |>
    fill_linear(
      value,
      interpolate = FALSE,
      fill_forward = FALSE,
      fill_backward = TRUE,
      .by = "category"
    ) |>
    testthat::expect_equal(
      tibble::tribble(
        ~category, ~year, ~value, ~source_value,
        "a", 2015, 3, "First value carried backwards",
        "a", 2016, 3, "Original",
        "a", 2017, NA, "Gap not filled",
        "a", 2018, NA, "Gap not filled",
        "a", 2019, 0, "Original",
        "a", 2020, NA, "Gap not filled",
        "b", 2015, 1, "Original",
        "b", 2016, NA, "Gap not filled",
        "b", 2017, NA, "Gap not filled",
        "b", 2018, NA, "Gap not filled",
        "b", 2019, 5, "Original",
        "b", 2020, NA, "Gap not filled"
      )
    )
})

testthat::test_that("fill_linear carries values forward from last anchor, and adds flags", {
  fill_linear_fixture() |>
    fill_linear(
      value,
      interpolate = FALSE,
      fill_forward = TRUE,
      fill_backward = FALSE,
      .by = "category"
    ) |>
    testthat::expect_equal(
      tibble::tribble(
        ~category, ~year, ~value, ~source_value,
        "a", 2015, NA, "Gap not filled",
        "a", 2016, 3, "Original",
        "a", 2017, NA, "Gap not filled",
        "a", 2018, NA, "Gap not filled",
        "a", 2019, 0, "Original",
        "a", 2020, 0, "Last value carried forward",
        "b", 2015, 1, "Original",
        "b", 2016, NA, "Gap not filled",
        "b", 2017, NA, "Gap not filled",
        "b", 2018, NA, "Gap not filled",
        "b", 2019, 5, "Original",
        "b", 2020, 5, "Last value carried forward"
      )
    )
})

testthat::test_that("fill_linear interpolates grouped series", {
  testthat::skip_if_not_installed("pointblank")
  fill_linear_fixture() |>
    fill_linear(value, .by = "category") |>
    pointblank::expect_col_vals_equal(
      value,
      c(3, 3, 2, 1, 0, 0),
      preconditions = \(df) df |> dplyr::filter(category == "a")
    ) |>
    pointblank::expect_col_vals_equal(
      value,
      c(1, 2, 3, 4, 5, 5),
      preconditions = \(df) df |> dplyr::filter(category == "b")
    )
})

testthat::test_that("fill_linear propagates a single anchor value", {
  testthat::skip_if_not_installed("pointblank")
  single_anchor_series() |>
    fill_linear(
      value,
      interpolate = FALSE,
      fill_forward = TRUE,
      fill_backward = TRUE
    ) |>
    pointblank::expect_col_vals_equal(value, c(42, 42, 42)) |>
    pointblank::expect_col_vals_in_set(
      source_value,
      c(
        "First value carried backwards",
        "Original",
        "Last value carried forward"
      )
    )
})

testthat::test_that("fill_linear with value_smooth_window uses smoothed values for filling", {
  # Create data with high variability
  noisy_data <- tibble::tribble(
    ~year, ~value,
    2010, 100,
    2011, 120,
    2012, 80,
    2013, NA,
    2014, NA,
    2015, 110,
    2016, 90,
    2017, 130
  )

  # Without smoothing: interpolation uses raw anchor values (80 and 110)
  result_no_smooth <- noisy_data |>
    fill_linear(value, fill_forward = FALSE, fill_backward = FALSE)

  # With smoothing (window = 3): uses moving average of anchors
  result_smooth <- noisy_data |>
    fill_linear(
      value,
      fill_forward = FALSE,
      fill_backward = FALSE,
      value_smooth_window = 3
    )

  # Both should fill the gaps
  testthat::expect_false(any(is.na(result_no_smooth$value[4:5])))
  testthat::expect_false(any(is.na(result_smooth$value[4:5])))

  # Smoothed result should differ from non-smoothed due to moving average
  testthat::expect_false(
    all(result_no_smooth$value[4:5] == result_smooth$value[4:5])
  )

  # Original values should be preserved in both cases
  testthat::expect_equal(result_no_smooth$value[1], 100)
  testthat::expect_equal(result_smooth$value[1], 100)
  testthat::expect_equal(result_no_smooth$value[6], 110)
  testthat::expect_equal(result_smooth$value[6], 110)
})

testthat::test_that("fill_linear value_smooth_window NULL behaves as default", {
  result_default <- simple_linear_series() |>
    fill_linear(value)

  result_null <- simple_linear_series() |>
    fill_linear(value, value_smooth_window = NULL)

  testthat::expect_equal(result_default, result_null)
})

testthat::test_that("fill_linear value_smooth_window works with carry forward/backward", {
  # Data where smoothing affects the carried value
  edge_data <- tibble::tribble(
    ~year, ~value,
    2010, 100,
    2011, 120,
    2012, 80,
    2013, NA,
    2014, NA
  )

  # Without smoothing: carries 80 forward
  result_no_smooth <- edge_data |>
    fill_linear(
      value,
      interpolate = FALSE,
      fill_forward = TRUE,
      fill_backward = FALSE
    )

  # With smoothing (window = 3): carries smoothed value forward
  # MA of (100, 120, 80) = 100 for 2011, MA of (120, 80, NA) won't work
  # But 2012 has neighbours so its smoothed value = mean(120, 80, NA) = NA
  # This tests edge behaviour
  result_smooth <- edge_data |>
    fill_linear(
      value,
      interpolate = FALSE,
      fill_forward = TRUE,
      fill_backward = FALSE,
      value_smooth_window = 3
    )

  # Without smoothing, should carry 80
  testthat::expect_equal(result_no_smooth$value[4], 80)
  testthat::expect_equal(result_no_smooth$value[5], 80)

  # Original values preserved
  testthat::expect_equal(result_smooth$value[1], 100)
  testthat::expect_equal(result_smooth$value[3], 80)
})

testthat::test_that("fill_linear handles single non-NA value without error", {
  testthat::skip_if_not_installed("pointblank")
  # Only 1 non-NA value: zoo::na.approx needs >= 2, should not error
  tibble::tribble(
    ~year, ~value,
    2015, NA,
    2016, 5,
    2017, NA
  ) |>
    fill_linear(value) |>
    pointblank::expect_col_vals_equal(value, c(5, 5, 5)) |>
    pointblank::expect_col_vals_in_set(
      source_value,
      c(
        "Original",
        "First value carried backwards",
        "Last value carried forward"
      )
    )
})

testthat::test_that("fill_linear warns on duplicate years within a group", {
  # Duplicate years are malformed time-series input and must be flagged
  # rather than silently passed to approx() which crashes in obscure ways.
  testthat::expect_warning(
    tibble::tribble(
      ~year, ~value,
      2015, 10,
      2015, 20,
      2016, NA,
      2017, NA
    ) |>
      fill_linear(value),
    "Duplicate year"
  )
})

testthat::test_that("fill_linear handles all-NA group without error", {
  testthat::skip_if_not_installed("pointblank")
  tibble::tribble(
    ~year, ~value,
    2015, NA,
    2016, NA,
    2017, NA
  ) |>
    fill_linear(value) |>
    pointblank::expect_col_vals_null(value) |>
    pointblank::expect_col_vals_equal(
      source_value,
      "Gap not filled"
    )
})

testthat::test_that("fill_linear handles mixed groups with single non-NA", {
  testthat::skip_if_not_installed("pointblank")
  # One group has 1 non-NA, another has 2+
  tibble::tribble(
    ~category, ~year, ~value,
    "a", 2015, NA,
    "a", 2016, 10,
    "a", 2017, NA,
    "b", 2015, 1,
    "b", 2016, NA,
    "b", 2017, 3
  ) |>
    fill_linear(value, .by = "category") |>
    pointblank::expect_col_vals_not_null(value) |>
    pointblank::expect_col_vals_equal(
      value,
      c(10, 10, 10),
      preconditions = \(df) df |> dplyr::filter(category == "a")
    ) |>
    pointblank::expect_col_vals_equal(
      value,
      c(1, 2, 3),
      preconditions = \(df) df |> dplyr::filter(category == "b")
    )
})

testthat::test_that("fill_linear handles no NAs without error", {
  testthat::skip_if_not_installed("pointblank")
  tibble::tribble(
    ~year, ~value,
    2015, 1,
    2016, 2,
    2017, 3
  ) |>
    fill_linear(value) |>
    pointblank::expect_col_vals_equal(value, c(1, 2, 3)) |>
    pointblank::expect_col_vals_equal(source_value, "Original")
})

# fill_linear log_space --------------------------------------------------------

testthat::test_that("fill_linear log_space uses the geometric midpoint", {
  gap <- tibble::tribble(
    ~year, ~value,
    0, 1,
    5, NA,
    10, 1024
  )

  log_result <- gap |>
    fill_linear(value, log_space = TRUE)
  linear_result <- gap |>
    fill_linear(value)

  # Geometric (constant-growth) midpoint of 1 and 1024 is 32, not the
  # arithmetic midpoint 512.5 that linear interpolation returns.
  testthat::expect_equal(log_result$value[2], 32)
  testthat::expect_false(isTRUE(all.equal(log_result$value[2], 512.5)))
  testthat::expect_equal(log_result$source_value[2], "Log-linear interpolation")

  testthat::expect_equal(linear_result$value[2], 512.5)
  testthat::expect_equal(linear_result$source_value[2], "Linear interpolation")
})

testthat::test_that("fill_linear log_space falls back to linear on non-positive anchors", {
  # A zero anchor makes log space undefined -> linear fallback.
  tibble::tribble(
    ~year, ~value,
    0, 0,
    5, NA,
    10, 10
  ) |>
    fill_linear(value, log_space = TRUE) |>
    testthat::expect_equal(
      tibble::tribble(
        ~year, ~value, ~source_value,
        0, 0, "Original",
        5, 5, "Linear interpolation",
        10, 10, "Original"
      )
    )

  # A negative anchor is likewise undefined -> linear fallback.
  tibble::tribble(
    ~year, ~value,
    0, -4,
    5, NA,
    10, 8
  ) |>
    fill_linear(value, log_space = TRUE) |>
    testthat::expect_equal(
      tibble::tribble(
        ~year, ~value, ~source_value,
        0, -4, "Original",
        5, 2, "Linear interpolation",
        10, 8, "Original"
      )
    )
})

testthat::test_that("fill_linear log_space mixes log and linear segments in one series", {
  # First gap has positive anchors (log); second gap is bracketed by a zero
  # anchor (linear). Both segments coexist with distinct source labels.
  tibble::tribble(
    ~year, ~value,
    0, 1,
    5, NA,
    10, 1024,
    15, NA,
    20, 0
  ) |>
    fill_linear(value, log_space = TRUE) |>
    testthat::expect_equal(
      tibble::tribble(
        ~year, ~value, ~source_value,
        0, 1, "Original",
        5, 32, "Log-linear interpolation",
        10, 1024, "Original",
        15, 512, "Linear interpolation",
        20, 0, "Original"
      )
    )
})

testthat::test_that("fill_linear log_space interpolates per group", {
  tibble::tribble(
    ~category, ~year, ~value,
    "a", 0, 1,
    "a", 5, NA,
    "a", 10, 1024,
    "b", 0, 2,
    "b", 5, NA,
    "b", 10, 200
  ) |>
    fill_linear(value, log_space = TRUE, .by = "category") |>
    testthat::expect_equal(
      tibble::tribble(
        ~category, ~year, ~value, ~source_value,
        "a", 0, 1, "Original",
        "a", 5, 32, "Log-linear interpolation",
        "a", 10, 1024, "Original",
        "b", 0, 2, "Original",
        "b", 5, 20, "Log-linear interpolation",
        "b", 10, 200, "Original"
      )
    )
})

testthat::test_that("fill_linear log_space works on the smoothing (grouped) path", {
  noisy <- tibble::tribble(
    ~category, ~year, ~value,
    "a", 2010, 10,
    "a", 2011, 12,
    "a", 2012, 8,
    "a", 2013, NA,
    "a", 2014, NA,
    "a", 2015, 40,
    "a", 2016, 44,
    "a", 2017, 36
  )

  res_lin <- noisy |>
    fill_linear(value, value_smooth_window = 3, .by = "category")
  res_log <- noisy |>
    fill_linear(
      value,
      log_space = TRUE,
      value_smooth_window = 3,
      .by = "category"
    )

  # Both fill the interior gap; the log-space fill differs from the linear one
  # on a rising series and is labelled distinctly.
  testthat::expect_false(any(is.na(res_lin$value[4:5])))
  testthat::expect_false(any(is.na(res_log$value[4:5])))
  testthat::expect_false(isTRUE(all.equal(
    res_lin$value[4:5],
    res_log$value[4:5]
  )))
  testthat::expect_true(
    any(res_log$source_value == "Log-linear interpolation")
  )
})

testthat::test_that("fill_linear default arguments match linear behaviour (regression lock)", {
  # Omitting log_space must be byte-identical to log_space = FALSE, and must
  # reproduce the established linear interpolation output.
  grouped_default <- fill_linear_fixture() |>
    fill_linear(value, .by = "category")
  grouped_explicit <- fill_linear_fixture() |>
    fill_linear(value, log_space = FALSE, .by = "category")
  testthat::expect_equal(grouped_default, grouped_explicit)

  ungrouped_default <- simple_linear_series() |>
    fill_linear(value)
  ungrouped_explicit <- simple_linear_series() |>
    fill_linear(value, log_space = FALSE)
  testthat::expect_equal(ungrouped_default, ungrouped_explicit)

  grouped_default |>
    dplyr::filter(category == "b") |>
    dplyr::pull(value) |>
    testthat::expect_equal(c(1, 2, 3, 4, 5, 5))
  grouped_default |>
    dplyr::filter(category == "b") |>
    dplyr::pull(source_value) |>
    testthat::expect_equal(c(
      "Original",
      "Linear interpolation",
      "Linear interpolation",
      "Linear interpolation",
      "Original",
      "Last value carried forward"
    ))
})

# fill_linear order invariance and smoothing edge cases ------------------------

testthat::test_that("fill_linear ignores input row order without groups", {
  filled <- purrr::map(
    hostile_row_orders(one_series_with_gaps()),
    \(df) whep::fill_linear(df, value)
  )

  # Every row order gives the same answer, and that answer is the time-ordered
  # one: carrying a value forward or backward reads neighbouring rows, so a
  # reversed input used to swap the two carry directions, and a scrambled one
  # left both outer gaps unfilled.
  testthat::expect_identical(filled$reversed, filled$as_given)
  testthat::expect_identical(filled$scrambled, filled$as_given)
  testthat::expect_equal(filled$as_given$year, 2015:2020)
  testthat::expect_equal(filled$as_given$value, c(3, 3, 2, 1, 0, 0))
  testthat::expect_equal(
    filled$as_given$source_value,
    c(
      "First value carried backwards",
      "Original",
      "Linear interpolation",
      "Linear interpolation",
      "Original",
      "Last value carried forward"
    )
  )
})

testthat::test_that("fill_linear ignores input row order within groups", {
  plain <- purrr::map(
    hostile_row_orders(fill_linear_fixture()),
    \(df) whep::fill_linear(df, value, .by = "category")
  )
  testthat::expect_identical(plain$reversed, plain$as_given)
  testthat::expect_identical(plain$scrambled, plain$as_given)

  # The smoothing window takes the per-group fallback path, which sorts too.
  smoothed <- purrr::map(
    hostile_row_orders(fill_linear_fixture()),
    \(df) {
      whep::fill_linear(df, value, value_smooth_window = 3, .by = "category")
    }
  )
  testthat::expect_identical(smoothed$reversed, smoothed$as_given)
  testthat::expect_identical(smoothed$scrambled, smoothed$as_given)

  # Log space is order-invariant as well, on both grouped paths.
  logged <- purrr::map(
    hostile_row_orders(fill_linear_fixture()),
    \(df) whep::fill_linear(df, value, log_space = TRUE, .by = "category")
  )
  testthat::expect_identical(logged$reversed, logged$as_given)
  testthat::expect_identical(logged$scrambled, logged$as_given)
})

testthat::test_that("fill_linear survives a smoothing window with no anchor", {
  # The 3-year centered mean of a series whose gaps are one year apart is NA at
  # every position, so the group has nothing to interpolate between or carry.
  # The grouped path used to take `first_valid` from an empty vector and abort
  # on `if (NA > 1L)`; the ungrouped path guarded it. Both now leave the gaps.
  alternating <- tibble::tribble(
    ~category, ~year, ~value,
    "a", 2001, 1,
    "a", 2002, NA,
    "a", 2003, 2,
    "a", 2004, NA,
    "a", 2005, 3
  )
  expected_source <- c(
    "Original",
    "Gap not filled",
    "Original",
    "Gap not filled",
    "Original"
  )

  grouped <- whep::fill_linear(
    alternating,
    value,
    value_smooth_window = 3,
    .by = "category"
  )
  testthat::expect_equal(grouped$value, c(1, NA, 2, NA, 3))
  testthat::expect_equal(grouped$source_value, expected_source)

  # Grouped and ungrouped must agree: they share one filling core precisely so
  # that an edge case cannot be handled on one path and not the other.
  ungrouped <- alternating |>
    dplyr::select(-category) |>
    whep::fill_linear(value, value_smooth_window = 3)
  testthat::expect_equal(ungrouped$value, grouped$value)
  testthat::expect_equal(ungrouped$source_value, grouped$source_value)

  # A window wider than the group is the same situation, not an error either.
  wider_than_group <- whep::fill_linear(
    alternating,
    value,
    value_smooth_window = 7,
    .by = "category"
  )
  testthat::expect_equal(wider_than_group$value, c(1, NA, 2, NA, 3))
  testthat::expect_equal(wider_than_group$source_value, expected_source)
})

testthat::test_that("fill_linear re-sorts rows that moved since last call", {
  # `fill_linear()` used to stamp a `.whep_sorted_by` attribute and trust it on
  # the next call without looking at the rows. `setorderv()` drops a data.table
  # key but keeps that attribute, so a caller that reordered its rows between
  # two calls got the carry direction of the order it no longer had -- and a
  # "sorted" key stamped on rows that were not in that order.
  descending <- data.table::data.table(
    category = "a",
    year = 2004:2001,
    value = c(4, NA, NA, NA)
  )
  data.table::setattr(descending, ".whep_sorted_by", c("category", "year"))

  filled <- whep::fill_linear(
    descending,
    value,
    fill_forward = FALSE,
    .by = "category",
    .copy = FALSE
  )

  # 2004 is the only observation, so the three earlier years can only be filled
  # backwards -- which `fill_forward = FALSE` leaves as the sole option.
  testthat::expect_equal(filled$year, 2001:2004)
  testthat::expect_equal(filled$value, c(4, 4, 4, 4))
  testthat::expect_equal(
    filled$source_value,
    c(rep("First value carried backwards", 3), "Original")
  )
  # Whatever sort the result claims, the rows must actually be in it.
  testthat::expect_true(
    whep:::.is_sorted_by(filled, c("category", "year"))
  )
})

# fill_sum --------------------------------------------------------------------

testthat::test_that("fill_sum accumulates changes while keeping originals", {
  testthat::skip_if_not_installed("pointblank")
  fill_sum_fixture() |>
    fill_sum(
      value,
      change_variable,
      start_with_zero = TRUE,
      .by = "category"
    ) |>
    pointblank::expect_col_exists("source_value") |>
    pointblank::expect_col_vals_in_set(
      source_value,
      c("Original", "Filled with sum", NA)
    ) |>
    pointblank::expect_col_vals_not_null(value) |>
    pointblank::expect_col_vals_equal(
      value,
      c(2, 5, 3, 6, 10, 0, 1),
      preconditions = \(df) df |> dplyr::filter(category == "a")
    ) |>
    pointblank::expect_col_vals_equal(
      value,
      c(1, 1, 1, 1, 5, 6),
      preconditions = \(df) df |> dplyr::filter(category == "b")
    )
})

testthat::test_that("fill_sum handles accumulation without explicit groups", {
  testthat::skip_if_not_installed("pointblank")
  tibble::tribble(
    ~year, ~value, ~change_variable,
    2015, 10, 0,
    2016, NA, 2,
    2017, NA, 3,
    2018, NA, 1
  ) |>
    fill_sum(value, change_variable) |>
    pointblank::expect_col_vals_equal(value, c(10, 12, 15, 16)) |>
    pointblank::expect_col_vals_in_set(
      source_value,
      c("Original", "Filled with sum", NA)
    )
})

testthat::test_that("fill_sum start_with_zero toggles behaviour", {
  testthat::skip_if_not_installed("pointblank")
  contiguous_gaps <- tibble::tribble(
    ~year, ~value, ~change_variable,
    2015, NA, 1,
    2016, NA, 2,
    2017, NA, 3,
    2018, NA, 4
  )

  contiguous_gaps |>
    fill_sum(value, change_variable) |>
    pointblank::expect_col_vals_equal(value, c(1, 3, 6, 10)) |>
    pointblank::expect_col_vals_equal(source_value, "Filled with sum")

  contiguous_gaps |>
    fill_sum(
      value,
      change_variable,
      start_with_zero = FALSE
    ) |>
    pointblank::expect_col_vals_null(value)
})

testthat::test_that("fill_sum respects grouping keys", {
  testthat::skip_if_not_installed("pointblank")
  fill_sum_fixture() |>
    fill_sum(
      value,
      change_variable,
      .by = "category"
    ) |>
    pointblank::expect_col_vals_equal(
      value,
      c(2, 5, 3, 6, 10, 0, 1),
      preconditions = \(df) df |> dplyr::filter(category == "a")
    ) |>
    pointblank::expect_col_vals_equal(
      value,
      c(1, 1, 1, 1, 5, 6),
      preconditions = \(df) df |> dplyr::filter(category == "b")
    )
})

testthat::test_that("fill_sum creates source column with dynamic name based on value_col", {
  testthat::skip_if_not_installed("pointblank")
  data <- tibble::tribble(
    ~year, ~my_variable, ~change_variable,
    2015, 10, 0,
    2016, NA, 2,
    2017, 20, 3
  )

  result <- data |>
    fill_sum(my_variable, change_variable)

  # Should create source_my_variable, not source_value
  testthat::expect_true("source_my_variable" %in% names(result))
  testthat::expect_false("source_value" %in% names(result))

  result |>
    pointblank::expect_col_vals_in_set(
      source_my_variable,
      c("Original", "Filled with sum")
    )
})

# fill_proxy_growth ------------------------------------------------------------------

test_that("fill_proxy_growth fills missing values using proxy growth rates", {
  data <- tibble::tribble(
    ~country, ~year, ~gdp, ~population,
    "ESP", 2010, 100, 46,
    "ESP", 2011, NA, 47,
    "ESP", 2012, 120, 48,
    "ESP", 2013, NA, 49
  )

  result <- fill_proxy_growth(
    data,
    value_col = gdp,
    proxy_col = "population",
    .by = "country",
    verbose = FALSE
  )

  # Should have filled the NA values
  expect_false(any(is.na(result$gdp)))
})

test_that("fill_proxy_growth respects max_gap parameter", {
  data <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, NA, 1100,
    2012, NA, 1200,
    2013, NA, 1300,
    2014, 150, 1400
  )

  result <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "proxy",
    max_gap = 2,
    verbose = FALSE
  )

  # With max_gap = 2, should not fill 3 consecutive NAs
  expect_true(is.na(result$value[3]))
})

test_that("fill_proxy_growth works with grouping", {
  data <- tibble::tribble(
    ~country, ~year, ~emissions, ~gdp,
    "ESP", 2010, 100, 1000,
    "ESP", 2011, NA, 1100,
    "ESP", 2012, 130, 1200,
    "FRA", 2010, 200, 2000,
    "FRA", 2011, NA, 2200,
    "FRA", 2012, 250, 2400
  )

  result <- fill_proxy_growth(
    data,
    value_col = emissions,
    proxy_col = "gdp",
    .by = "country",
    verbose = FALSE
  )

  # Check both groups have filled values
  esp_filled <- result |>
    dplyr::filter(country == "ESP", year == 2011) |>
    dplyr::pull(emissions)

  fra_filled <- result |>
    dplyr::filter(country == "FRA", year == 2011) |>
    dplyr::pull(emissions)

  expect_false(is.na(esp_filled))
  expect_false(is.na(fra_filled))
})

test_that("fill_proxy_growth groups proxy growth by region (var:group)", {
  # Advanced "variable:group" syntax: growth is taken from `gdp` aggregated
  # over `region`, not from the value column's own series. ESP and FRA share
  # region "EU", so ESP's gaps are backfilled with the region-mean gdp growth
  # (mean of the two countries' growths), not ESP's own gdp growth.
  data <- tibble::tribble(
    ~region, ~country, ~year, ~value, ~gdp,
    "EU", "ESP", 2000, NA, 100,
    "EU", "ESP", 2001, NA, 120,
    "EU", "ESP", 2002, 500, 150,
    "EU", "FRA", 2000, 1000, 200,
    "EU", "FRA", 2001, 1200, 260,
    "EU", "FRA", 2002, 1400, 299
  )

  result <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "gdp:region",
    .by = "country",
    verbose = FALSE
  )

  # Region-mean gdp growth: 2001 = mean(0.20, 0.30) = 0.25;
  # 2002 = mean(0.25, 0.15) = 0.20. Backfill from the 2002 anchor (500):
  #   value_2001 = 500 / 1.20; value_2000 = value_2001 / 1.25.
  esp <- result |>
    dplyr::filter(country == "ESP") |>
    dplyr::arrange(year)

  expect_equal(esp$value[esp$year == 2001], 500 / 1.20, tolerance = 1e-6)
  expect_equal(
    esp$value[esp$year == 2000],
    500 / (1.20 * 1.25),
    tolerance = 1e-6
  )

  # The region-grouped result must differ from ESP's own-gdp backfill, which
  # would give 500 / 1.25 for 2001. This confirms growth is grouped by region.
  expect_false(isTRUE(all.equal(esp$value[esp$year == 2001], 500 / 1.25)))
})

test_that("fill_proxy_growth extrapolates per group, not across groups", {
  # Regression: .parse_proxy_spec used to return `group_vars` while
  # downstream code read `present_group_vars` (unset), collapsing all
  # groups into one. Under the bug, a group with a slow-growing proxy
  # would be pulled towards a neighbour's fast-growing proxy.
  data <- tibble::tribble(
    ~country, ~year, ~value, ~proxy,
    "slow",   2000,    NA,    10,
    "slow",   2001,    NA,    11,
    "slow",   2002,   100,    12,
    "fast",   2000,    NA,    10,
    "fast",   2001,    NA,    50,
    "fast",   2002,  1000,   100
  )

  result <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "proxy",
    .by = "country",
    verbose = FALSE
  )

  # Expected per-group backfill, walking back from the 2002 anchor
  # using the local proxy growth. The slow group's 2000 value is
  # anchor times (proxy_2000 / proxy_2002); the fast group uses its
  # own proxy series. A bug that averaged growth rates across groups
  # would pull both values toward the same (wrong) intermediate.
  slow_2000 <- result |>
    dplyr::filter(country == "slow", year == 2000L) |>
    dplyr::pull(value)
  fast_2000 <- result |>
    dplyr::filter(country == "fast", year == 2000L) |>
    dplyr::pull(value)

  expect_equal(slow_2000, 100 * (10 / 12), tolerance = 1e-6)
  expect_equal(fast_2000, 1000 * (10 / 100), tolerance = 1e-6)
})

test_that("fill_proxy_growth returns same number of rows", {
  data <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, NA, 1100,
    2012, 120, 1200
  )

  result <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "proxy",
    verbose = FALSE
  )

  expect_equal(nrow(result), nrow(data))
})

# Hierarchical Segmented Interpolation -----------------------------------------

test_that("fill_proxy_growth uses hierarchical segmentation with intermediate proxy data", {
  # Spain wages example: household_ppp has gap 2008-2019
  # formal_ppp has data 2010-2018 (should be used for middle segment)
  # gdp_pc_constant has complete data (fallback for edges)

  data_wages <- tibble::tribble(
    ~country, ~year, ~household_ppp, ~formal_ppp, ~gdp_pc_constant,
    "ESP", 2008, 100, NA, 50,
    "ESP", 2009, NA, NA, 51,
    "ESP", 2010, NA, 105, 52,
    "ESP", 2011, NA, 108, 53,
    "ESP", 2012, NA, 112, 54,
    "ESP", 2013, NA, 115, 55,
    "ESP", 2014, NA, 118, 56,
    "ESP", 2015, NA, 122, 57,
    "ESP", 2016, NA, 125, 58,
    "ESP", 2017, NA, 130, 59,
    "ESP", 2018, NA, 135, 60,
    "ESP", 2019, 150, NA, 61
  )

  result <- fill_proxy_growth(
    data_wages,
    value_col = household_ppp,
    proxy_col = c("formal_ppp", "gdp_pc_constant"),
    .by = "country",
    output_format = "detailed",
    verbose = FALSE
  )

  # All gaps should be filled
  expect_false(any(is.na(result$household_ppp)))

  # Original values should be preserved
  expect_equal(result$household_ppp[result$year == 2008], 100)
  expect_equal(result$household_ppp[result$year == 2019], 150)

  # Check that source column indicates bridge interpolation was used
  middle_sources <- result |>
    dplyr::filter(year >= 2009, year <= 2018) |>
    dplyr::pull(source_household_ppp)

  expect_true(any(grepl("bridge", middle_sources)))
})

test_that("fill_proxy_growth maintains continuity without jumps between segments", {
  # Test that segmented interpolation produces smooth transitions with bridge
  data_test <- tibble::tribble(
    ~year, ~primary, ~proxy1, ~proxy2,
    2000, 100, 100, 100,
    2001, NA, 105, 102,
    2002, NA, 110, 104,
    2003, NA, 115, 106,
    2004, NA, 120, 108,
    2005, 200, 125, 110
  )

  result <- fill_proxy_growth(
    data_test,
    value_col = primary,
    proxy_col = c("proxy1", "proxy2"),
    verbose = FALSE
  )

  # Check for continuity: bridge should connect smoothly
  values <- result$primary

  # First and last values should match original anchors
  expect_equal(values[1], 100)
  expect_equal(values[6], 200)

  # Check that bridge source was used (not simple forward/backfill)
  expect_true(any(grepl("bridge", result$source_primary)))

  # Values should increase (since both proxies increase monotonically)
  expect_true(all(diff(values) >= 0))

  # Growth rates should be reasonable (smooth with bridge adjustment)
  growth_rates <- diff(values) / values[-length(values)]
  expect_true(all(abs(growth_rates) < 1.0))
})

test_that("fill_proxy_growth respects proxy hierarchy in segmentation", {
  # Better proxy (proxy1) should be used when available
  data_hierarchy <- tibble::tribble(
    ~year, ~value, ~proxy1, ~proxy2,
    2010, 100, NA, 50,
    2011, NA, NA, 52,
    2012, NA, 120, 54,
    2013, NA, 125, 56,
    2014, NA, NA, 58,
    2015, 180, NA, 60
  )

  result <- fill_proxy_growth(
    data_hierarchy,
    value_col = value,
    proxy_col = c("proxy1", "proxy2"),
    output_format = "detailed",
    verbose = FALSE
  )

  # Should have used better proxy for middle segment
  expect_false(any(is.na(result$value)))
  expect_equal(nrow(result), 6)
})

test_that("fill_proxy_growth backward compatible: single proxy behaves as before", {
  # Without intermediate data, should work exactly as old version
  data_simple <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, NA, 1100,
    2012, NA, 1200,
    2013, NA, 1300,
    2014, 150, 1400
  )

  result <- fill_proxy_growth(
    data_simple,
    value_col = value,
    proxy_col = "proxy",
    verbose = FALSE
  )

  # Should fill all gaps
  expect_false(any(is.na(result$value)))

  # Should maintain anchors
  expect_equal(result$value[result$year == 2010], 100)
  expect_equal(result$value[result$year == 2014], 150)

  # Interpolated values should be between anchors
  expect_true(all(result$value[2:4] > 100))
  expect_true(all(result$value[2:4] < 150))
})

test_that("fill_proxy_growth handles case with no intermediate data gracefully", {
  # Hierarchical proxies but none have intermediate data
  data_no_intermediate <- tibble::tribble(
    ~year, ~value, ~proxy1, ~proxy2,
    2010, 100, NA, 50,
    2011, NA, NA, 52,
    2012, NA, NA, 54,
    2013, 150, NA, 56
  )

  result <- fill_proxy_growth(
    data_no_intermediate,
    value_col = value,
    proxy_col = c("proxy1", "proxy2"),
    verbose = FALSE
  )

  # Should fall back to proxy2 for entire gap
  expect_false(any(is.na(result$value)))
  expect_equal(result$value[result$year == 2010], 100)
  expect_equal(result$value[result$year == 2013], 150)
})

test_that("fill_proxy_growth preserves original data points when they exist", {
  data_mixed <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, NA, 1100,
    2012, 120, 1200,
    2013, NA, 1300,
    2014, 150, 1400
  )

  result <- fill_proxy_growth(
    data_mixed,
    value_col = value,
    proxy_col = "proxy",
    verbose = FALSE
  )

  # Original data points should be exactly preserved
  expect_equal(result$value[result$year == 2010], 100)
  expect_equal(result$value[result$year == 2012], 120)
  expect_equal(result$value[result$year == 2014], 150)

  # Gaps should be filled
  expect_false(is.na(result$value[result$year == 2011]))
  expect_false(is.na(result$value[result$year == 2013]))
})

test_that("fill_proxy_growth preserves non-NA values", {
  data <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, NA, 1100,
    2012, 120, 1200
  )

  result <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "proxy",
    verbose = FALSE
  )

  # Original non-NA values should be unchanged
  expect_equal(result$value[1], 100)
  expect_equal(result$value[3], 120)
})

test_that("fill_proxy_growth extrapolates at ends with hierarchical growth", {
  data <- tibble::tribble(
    ~year, ~value, ~proxy1, ~proxy2,
    2010, NA, 100, 50,
    2011, NA, 103, 51,
    2012, 120, 106, 52,
    2013, NA, 109, 53,
    2014, NA, 112, 54
  )

  res <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = c("proxy1", "proxy2"),
    max_gap_linear = 1,
    output_format = "detailed",
    verbose = FALSE
  )

  # Start and end should be filled (edge extrapolation)
  expect_false(any(is.na(res$value)))
  # Sources at ends should be growth_* (not *_bridge)
  expect_true(any(grepl("^growth_", res$source_value)))
})

test_that("fill_proxy_growth proxy_smooth_window smooths proxy before growth calc", {
  # Noisy proxy data - smoothing should reduce volatility in growth rates

  data_noisy <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, NA, 1200,
    2012, NA, 900,
    2013, NA, 1300,
    2014, 150, 1100
  )

  result_no_smooth <- fill_proxy_growth(
    data_noisy,
    value_col = value,
    proxy_col = "proxy",
    proxy_smooth_window = 1,
    verbose = FALSE
  )

  result_smooth <- fill_proxy_growth(
    data_noisy,
    value_col = value,
    proxy_col = "proxy",
    proxy_smooth_window = 3,
    verbose = FALSE
  )

  # Both should fill gaps
  expect_false(any(is.na(result_no_smooth$value)))
  expect_false(any(is.na(result_smooth$value)))

  # Original values preserved in both

  expect_equal(result_no_smooth$value[1], 100)
  expect_equal(result_smooth$value[1], 100)
  expect_equal(result_no_smooth$value[5], 150)
  expect_equal(result_smooth$value[5], 150)
})

test_that("fill_proxy_growth value_smooth_window smooths value before filling", {
  # Data with high variability in value column
  data_noisy_value <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, 130, 1050,
    2012, 90, 1100,
    2013, NA, 1150,
    2014, NA, 1200,
    2015, 110, 1250,
    2016, 140, 1300,
    2017, 95, 1350
  )

  result_no_smooth <- fill_proxy_growth(
    data_noisy_value,
    value_col = value,
    proxy_col = "proxy",
    value_smooth_window = NULL,
    verbose = FALSE
  )

  result_smooth <- fill_proxy_growth(
    data_noisy_value,
    value_col = value,
    proxy_col = "proxy",
    value_smooth_window = 3,
    verbose = FALSE
  )

  # Both should fill gaps
  expect_false(any(is.na(result_no_smooth$value)))
  expect_false(any(is.na(result_smooth$value)))

  # Original non-NA values must be preserved exactly
  expect_equal(result_no_smooth$value[1], 100)
  expect_equal(result_smooth$value[1], 100)
  expect_equal(result_no_smooth$value[2], 130)
  expect_equal(result_smooth$value[2], 130)
  expect_equal(result_no_smooth$value[6], 110)
  expect_equal(result_smooth$value[6], 110)
})

test_that("fill_proxy_growth value_smooth_window NULL is default behavior", {
  data <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, NA, 1100,
    2012, 120, 1200
  )

  result_default <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "proxy",
    verbose = FALSE
  )

  result_null <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "proxy",
    value_smooth_window = NULL,
    verbose = FALSE
  )

  expect_equal(result_default$value, result_null$value)
})

test_that("fill_proxy_growth both smooth windows can be used together", {
  data <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, 120, 1200,
    2012, 80, 900,
    2013, NA, 1300,
    2014, NA, 1100,
    2015, 110, 1250,
    2016, 90, 950,
    2017, 130, 1350
  )

  result <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "proxy",
    value_smooth_window = 3,
    proxy_smooth_window = 2,
    verbose = FALSE
  )

  # Gaps should be filled
  expect_false(any(is.na(result$value)))

  # Original values preserved
  expect_equal(result$value[1], 100)
  expect_equal(result$value[2], 120)
  expect_equal(result$value[3], 80)
  expect_equal(result$value[6], 110)
})

test_that("fill_proxy_growth value_smooth_window preserves original non-NA values", {
  # Critical test: smoothing should NOT turn original values into NA
  # even when smoothing window extends into gaps
  data <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010, 100, 1000,
    2011, NA, 1100,
    2012, NA, 1200,
    2013, 150, 1300,
    2014, NA, 1400,
    2015, NA, 1500,
    2016, 200, 1600
  )

  result <- fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "proxy",
    value_smooth_window = 3,
    verbose = FALSE
  )

  # Original values at 2010, 2013, 2016 MUST be preserved exactly
  expect_equal(result$value[result$year == 2010], 100)
  expect_equal(result$value[result$year == 2013], 150)
  expect_equal(result$value[result$year == 2016], 200)

  # All gaps should be filled
  expect_false(any(is.na(result$value)))

  # Source should indicate original for non-NA inputs
  expect_equal(result$source_value[result$year == 2010], "original")
  expect_equal(result$source_value[result$year == 2013], "original")
  expect_equal(result$source_value[result$year == 2016], "original")
})

test_that("fill_proxy_growth works with capitalized time column", {
  data <- tibble::tribble(
    ~country, ~Year, ~gdp, ~population,
    "ESP", 2010, 100, 46,
    "ESP", 2011, NA, 47,
    "ESP", 2012, 120, 48,
    "ESP", 2013, NA, 49
  )

  result <- fill_proxy_growth(
    data,
    value_col = gdp,
    proxy_col = "population",
    time_col = Year,
    .by = "country",
    verbose = FALSE
  )

  expect_false(any(is.na(result$gdp)))
  expect_equal(nrow(result), 4)
})

# Sort reuse tests ---------------------------------------------------------

test_that(".is_sorted_by detects sorted and unsorted data", {
  sorted <- data.frame(a = c(1, 1, 2, 2), b = c(1, 2, 1, 2))
  unsorted <- data.frame(a = c(2, 1, 1, 2), b = c(1, 2, 1, 2))
  ties <- data.frame(a = c(1, 1, 1), b = c(3, 2, 1))

  expect_true(whep:::.is_sorted_by(sorted, c("a", "b")))
  expect_false(whep:::.is_sorted_by(unsorted, c("a", "b")))
  expect_false(whep:::.is_sorted_by(ties, c("a", "b")))
  expect_true(whep:::.is_sorted_by(ties, "a"))

  # A missing value has no place in an order, and every comparison against it
  # answers NA: `c(2, NA, 1)` used to come back certified as sorted. A column
  # that cannot be judged is not certified, so its caller sorts.
  missing_middle <- data.frame(a = c(2, NA, 1))
  expect_false(whep:::.is_sorted_by(missing_middle, "a"))
  # Once earlier columns have broken every tie, later ones cannot change the
  # answer, so a missing value there is still fine.
  expect_true(
    whep:::.is_sorted_by(data.frame(a = c(1, 2), b = c(NA, 1)), c("a", "b"))
  )
})

test_that(".is_sorted_by orders a factor by its levels, as setkeyv does", {
  # `<` is not defined for a factor: every comparison answers NA with a
  # warning, so a factor column was certified as sorted whatever its rows.
  interleaved <- data.frame(
    g = factor(c("b", "a", "b", "a"), levels = c("b", "a")),
    year = c(1, 1, 2, 2)
  )
  expect_false(whep:::.is_sorted_by(interleaved, c("g", "year")))

  by_level <- data.frame(
    g = factor(c("b", "b", "a", "a"), levels = c("b", "a")),
    year = c(1, 2, 1, 2)
  )
  expect_true(whep:::.is_sorted_by(by_level, c("g", "year")))
})

test_that("fill_linear fills groups keyed by a factor in any row order", {
  # Rows sorted by year, groups interleaved, factor levels not alphabetical:
  # the shape of a province-by-year panel whose province column is a factor
  # ordered by latitude. Every gap came back unfilled.
  panel <- tibble::tibble(
    year = rep(2014:2018, each = 2),
    province = factor(
      rep(c("north", "south"), 5),
      levels = c("south", "north")
    ),
    share = c(0.2, 0.6, NA, NA, 0.4, 0.8, NA, NA, NA, NA)
  )
  as_character <- panel |>
    dplyr::mutate(province = as.character(province))

  filled <- whep::fill_linear(panel, share, year, .by = "province") |>
    dplyr::mutate(province = as.character(province)) |>
    dplyr::arrange(province, year)
  expected <- whep::fill_linear(as_character, share, year, .by = "province") |>
    dplyr::arrange(province, year)

  expect_false(anyNA(filled$share))
  expect_equal(filled$share, expected$share)
  expect_equal(filled$source_share, expected$source_share)
  expect_equal(
    filled |>
      dplyr::filter(province == "north", year == 2015) |>
      dplyr::pull(share),
    0.3
  )
})

test_that("fill_proxy_growth gives identical results regardless of input order", {
  # Same data, two row orders.
  df_sorted <- tibble::tribble(
    ~area, ~year, ~food, ~feed, ~proxy,
    "A",   2000,   10,    5,    100,
    "A",   2001,   NA,   NA,    110,
    "A",   2002,   12,    6,    120,
    "B",   2000,   20,   10,    200,
    "B",   2001,   NA,   NA,    210,
    "B",   2002,   22,   11,    220,
  )
  df_unsorted <- df_sorted[c(4:6, 1:3), ]

  run_chain <- function(df) {
    r <- whep::fill_proxy_growth(
      df,
      food,
      proxy_col = "proxy",
      time_col = year,
      .by = "area",
      verbose = FALSE
    )
    whep::fill_proxy_growth(
      r,
      feed,
      proxy_col = "proxy",
      time_col = year,
      .by = "area",
      verbose = FALSE
    )
  }

  res_sorted <- run_chain(df_sorted)
  res_unsorted <- run_chain(df_unsorted)

  # Align row order for comparison — results should match by key.
  key <- c("area", "year")
  compare <- function(x) {
    x <- x[do.call(order, x[key]), ]
    rownames(x) <- NULL
    x
  }

  expect_equal(compare(res_sorted), compare(res_unsorted))
})

test_that("fill_proxy_growth weights a proxy by the previous period", {
  # `pop` is the growth proxy, aggregated over the region and weighted by `pop`
  # itself, which is the documented `"variable:group[weight]"` syntax. Country
  # b's proxy has a hole in 2011, so b has no 2012 growth rate and that row is
  # dropped. The weights used to be lagged *after* that drop, which made b's
  # 2013 weight country a's 2014 population, and left the first surviving row of
  # each group with no weight at all.
  regional <- tibble::tribble(
    ~country, ~region, ~year, ~gdp, ~pop,
    "a",      "eu",    2010,    10,   100,
    "a",      "eu",    2011,    11,   110,
    "a",      "eu",    2012,    12,   120,
    "a",      "eu",    2013,    NA,   130,
    "a",      "eu",    2014,    NA,   140,
    "b",      "eu",    2010,    20,  1000,
    "b",      "eu",    2011,    21,    NA,
    "b",      "eu",    2012,    22,  1000,
    "b",      "eu",    2013,    23,  2000,
    "b",      "eu",    2014,    24,  2000
  )

  filled <- whep::fill_proxy_growth(
    regional,
    gdp,
    proxy_col = "pop:region[pop]",
    time_col = year,
    .by = "country",
    output_format = "detailed",
    verbose = FALSE
  )

  # 2013 growth: each country's own rate, weighted by its own 2012 population.
  growth_a <- (130 - 120) / 120
  growth_b <- (2000 - 1000) / 1000
  expected <- (growth_a * 120 + growth_b * 1000) / (120 + 1000)
  # What the previous-surviving-row weight gave instead: a's 2014 population.
  wrong <- (growth_a * 120 + growth_b * 140) / (120 + 140)

  growth_2013 <- filled$growth_1_pop_region_w[filled$year == 2013]
  testthat::expect_equal(growth_2013, rep(expected, 2))
  testthat::expect_false(isTRUE(all.equal(growth_2013[1], wrong)))

  # And the number a user reads: a's 2013 gap grows off its 2012 value.
  testthat::expect_equal(
    filled$gdp[filled$country == "a" & filled$year == 2013],
    12 * (1 + expected)
  )
  testthat::expect_equal(nrow(filled), nrow(regional))
})

test_that(".fg_weighted_growth falls back to the plain mean", {
  # Weighted, and reporting how many rows carried a weight.
  weighted <- whep:::.fg_weighted_growth(c(0.1, 1), c(100, 900))
  testthat::expect_equal(weighted$g_val, (0.1 * 100 + 1 * 900) / 1000)
  testthat::expect_equal(weighted$o_val, 2L)

  # A missing, non-finite or non-positive weight carries nothing, so it drops
  # out of both the mean and the count.
  partial <- whep:::.fg_weighted_growth(c(0.1, 1, 2, 3), c(100, NA, Inf, 0))
  testthat::expect_equal(partial$g_val, 0.1)
  testthat::expect_equal(partial$o_val, 1L)

  # With no usable weight left there is nothing to weight by, and the unweighted
  # mean stands in rather than the cell going missing.
  none <- whep:::.fg_weighted_growth(c(0.2, 0.4), c(NA, -1))
  testthat::expect_equal(none$g_val, 0.3)
  testthat::expect_equal(none$o_val, 2L)
})

test_that("fill_proxy_growth preserves sort order through chained calls", {
  df <- tibble::tribble(
    ~area, ~year, ~food, ~feed, ~proxy,
    "A",   2000,   10,    5,    100,
    "A",   2001,   NA,   NA,    110,
    "A",   2002,   12,    6,    120,
    "B",   2000,   20,   10,    200,
    "B",   2001,   NA,   NA,    210,
    "B",   2002,   22,   11,    220,
  )

  sort_cols <- c("area", "year")
  expect_true(whep:::.is_sorted_by(df, sort_cols))

  r1 <- whep::fill_proxy_growth(
    df,
    food,
    proxy_col = "proxy",
    time_col = year,
    .by = "area",
    verbose = FALSE
  )
  expect_true(whep:::.is_sorted_by(r1, sort_cols))

  r2 <- whep::fill_proxy_growth(
    r1,
    feed,
    proxy_col = "proxy",
    time_col = year,
    .by = "area",
    verbose = FALSE
  )
  expect_true(whep:::.is_sorted_by(r2, sort_cols))
})

# interp_vec -------------------------------------------------------------------

# Shared fixture for the anti-drift checks: one series whose gaps are bracketed
# by strictly positive anchors, expressed both as a data frame (for
# `fill_linear()`) and as anchor/output vectors (for `interp_vec()`).
interp_vec_series <- function() {
  tibble::tribble(
    ~year, ~value,
    2000, 2,
    2001, NA,
    2002, NA,
    2003, NA,
    2004, 32,
    2005, NA,
    2006, 200
  )
}

# The same series but with a zero anchor, which makes log space undefined and
# forces the linear fallback on both entry points.
interp_vec_series_zero <- function() {
  tibble::tribble(
    ~year, ~value,
    2000, 0,
    2001, NA,
    2002, NA,
    2003, NA,
    2004, 32,
    2005, NA,
    2006, 200
  )
}

testthat::test_that("interp_vec log space uses the constant growth rate", {
  # Geometric (constant-growth) midpoint of 1 and 1024 is 32, not the
  # arithmetic midpoint 512.5 that linear interpolation returns.
  log_result <- whep::interp_vec(
    c(2000, 2010),
    c(1, 1024),
    xout = 2005,
    log_space = TRUE
  )
  testthat::expect_equal(log_result$y, 32)
  testthat::expect_equal(log_result$method, "loglinear")

  linear_result <- whep::interp_vec(c(2000, 2010), c(1, 1024), xout = 2005)
  testthat::expect_equal(linear_result$y, 512.5)
  testthat::expect_equal(linear_result$method, "linear")

  # Off-midpoint positions follow the closed-form constant-growth path.
  xout <- c(2002, 2005, 2008)
  fraction <- (xout - 2000) / 10
  whep::interp_vec(c(2000, 2010), c(1, 1024), xout, log_space = TRUE)$y |>
    testthat::expect_equal(exp(log(1) + fraction * (log(1024) - log(1))))
})

testthat::test_that("interp_vec falls back to linear on non-positive anchors", {
  # A zero anchor makes log space undefined -> linear fallback.
  zero_anchor <- whep::interp_vec(
    c(0, 10),
    c(0, 10),
    xout = 5,
    log_space = TRUE
  )
  testthat::expect_equal(zero_anchor$y, 5)
  testthat::expect_equal(zero_anchor$method, "linear")

  # A negative anchor is likewise undefined -> linear fallback.
  negative_anchor <- whep::interp_vec(
    c(0, 10),
    c(-4, 8),
    xout = 5,
    log_space = TRUE
  )
  testthat::expect_equal(negative_anchor$y, 2)
  testthat::expect_equal(negative_anchor$method, "linear")

  # Log and linear segments coexist in one call, each labelled on its own.
  mixed <- whep::interp_vec(
    c(0, 10, 20),
    c(1, 1024, 0),
    xout = c(5, 15),
    log_space = TRUE
  )
  testthat::expect_equal(mixed$y, c(32, 512))
  testthat::expect_equal(mixed$method, c("loglinear", "linear"))
})

testthat::test_that("interp_vec matches fill_linear(log_space = TRUE)", {
  # Anti-drift lock: both entry points must resolve the same gaps to the same
  # values, because both must route the log-space math through the same
  # internal helper.
  gap_years <- c(2001, 2002, 2003, 2005)

  filled <- interp_vec_series() |>
    whep::fill_linear(value, log_space = TRUE)
  anchors <- interp_vec_series() |>
    dplyr::filter(!is.na(value))
  direct <- whep::interp_vec(
    anchors$year,
    anchors$value,
    xout = gap_years,
    log_space = TRUE
  )

  testthat::expect_identical(
    direct$y,
    filled$value[match(gap_years, filled$year)]
  )
  testthat::expect_equal(direct$method, rep("loglinear", 4))
  testthat::expect_equal(
    filled$source_value[match(gap_years, filled$year)],
    rep("Log-linear interpolation", 4)
  )

  # The linear fallback must agree too, so a zero anchor cannot make the two
  # entry points diverge.
  filled_zero <- interp_vec_series_zero() |>
    whep::fill_linear(value, log_space = TRUE)
  anchors_zero <- interp_vec_series_zero() |>
    dplyr::filter(!is.na(value))
  direct_zero <- whep::interp_vec(
    anchors_zero$year,
    anchors_zero$value,
    xout = gap_years,
    log_space = TRUE
  )

  testthat::expect_identical(
    direct_zero$y,
    filled_zero$value[match(gap_years, filled_zero$year)]
  )
  testthat::expect_equal(
    direct_zero$method,
    c("linear", "linear", "linear", "loglinear")
  )
})

testthat::test_that("interp_vec matches fill_linear when log space is off", {
  gap_years <- c(2001, 2002, 2003, 2005)

  filled <- interp_vec_series() |>
    whep::fill_linear(value)
  anchors <- interp_vec_series() |>
    dplyr::filter(!is.na(value))

  whep::interp_vec(anchors$year, anchors$value, xout = gap_years)$y |>
    testthat::expect_identical(filled$value[match(gap_years, filled$year)])
})

testthat::test_that("interp_vec sorts anchors and keeps the xout order", {
  unsorted <- whep::interp_vec(
    x = c(2010, 2000, 2005),
    y = c(400, 100, 200),
    xout = c(2007, 2002),
    log_space = TRUE
  )
  sorted <- whep::interp_vec(
    x = c(2000, 2005, 2010),
    y = c(100, 200, 400),
    xout = c(2007, 2002),
    log_space = TRUE
  )

  testthat::expect_identical(unsorted, sorted)
  testthat::expect_equal(unsorted$method, c("loglinear", "loglinear"))
  # Output order follows `xout`, so the 2007 value comes first and is the
  # larger of the two.
  testthat::expect_true(unsorted$y[1] > unsorted$y[2])
})

testthat::test_that("interp_vec handles degenerate anchor sets", {
  # Fewer than two usable anchors: nothing to interpolate between.
  single <- whep::interp_vec(2000, 5, xout = c(2000, 2001), log_space = TRUE)
  testthat::expect_equal(single$y, c(NA_real_, NA_real_))
  testthat::expect_equal(single$method, c(NA_character_, NA_character_))

  # All-NA values leave no anchor at all.
  all_na <- whep::interp_vec(
    c(2000, 2005, 2010),
    rep(NA_real_, 3),
    xout = 2003,
    log_space = TRUE
  )
  testthat::expect_equal(all_na$y, NA_real_)
  testthat::expect_equal(all_na$method, NA_character_)

  # Missing values and non-finite positions drop out of the anchor set; the
  # two survivors still bracket the output point.
  partial <- whep::interp_vec(
    c(2000, 2005, Inf, 2010),
    c(1, NA, 7, 1024),
    xout = 2005,
    log_space = TRUE
  )
  testthat::expect_equal(partial$y, 32)
  testthat::expect_equal(partial$method, "loglinear")

  # Empty input is empty output, not an error.
  empty <- whep::interp_vec(
    c(2000, 2010),
    c(1, 1024),
    xout = numeric(0),
    log_space = TRUE
  )
  testthat::expect_equal(empty$y, numeric(0))
  testthat::expect_equal(empty$method, character(0))
})

testthat::test_that("interp_vec collapses tied anchor positions", {
  # A zero-length span cannot define a growth rate. Tied positions are averaged
  # once, up front, so the linear and log-space paths see the same anchors.
  # The tied 2010 anchors average to 1024, so 2005 is the geometric midpoint of
  # 1 and 1024, and 2015 the geometric midpoint of 1024 and 1048576.
  tied <- whep::interp_vec(
    x = c(2000, 2010, 2010, 2020),
    y = c(1, 1000, 1048, 1048576),
    xout = c(2005, 2010, 2015),
    log_space = TRUE
  )
  # 2010 is itself an anchor position once the tie is averaged, so it is
  # returned as that averaged value rather than interpolated.
  testthat::expect_equal(tied$y, c(32, 1024, 32768))
  testthat::expect_equal(tied$method, c("loglinear", "linear", "loglinear"))

  # Every anchor at the same position leaves a single usable anchor.
  degenerate <- whep::interp_vec(
    c(2000, 2000),
    c(4, 6),
    xout = 2000,
    log_space = TRUE
  )
  testthat::expect_equal(degenerate$y, NA_real_)
  testthat::expect_equal(degenerate$method, NA_character_)
})

testthat::test_that("interp_vec returns anchor positions bit-exactly", {
  # A caller that densifies a whole grid of positions passes the anchor
  # positions along with the gaps. Log space must not rebuild the anchor values
  # it was handed: `exp(log(3))` is 3.0000000000000004, not 3, which would
  # break a downstream bit-identical comparison. `expect_identical()`, not
  # `expect_equal()`, is the point of this test.
  anchor_x <- c(2000, 2010, 2020, 2030)
  anchor_y <- c(3, 7, 300, 11)
  on_anchors <- whep::interp_vec(
    anchor_x,
    anchor_y,
    xout = anchor_x,
    log_space = TRUE
  )
  testthat::expect_identical(on_anchors$y, anchor_y)
  testthat::expect_identical(on_anchors$method, rep("linear", 4))

  # A flat segment is the same trap: the midpoint of 7 and 7 is 7 exactly, but
  # a log-space round trip returns 6.999999999999999.
  flat <- whep::interp_vec(
    c(2000, 2010),
    c(7, 7),
    xout = c(2000, 2005, 2010),
    log_space = TRUE
  )
  testthat::expect_identical(flat$y[c(1L, 3L)], c(7, 7))

  # Interior positions are still interpolated in log space, so pinning the
  # anchors has not disabled the feature.
  whep::interp_vec(anchor_x, anchor_y, xout = 2005, log_space = TRUE)$method |>
    testthat::expect_equal("loglinear")
})

testthat::test_that("interp_vec applies rule outside the anchor range", {
  outside <- c(1990, 2020)

  # rule = 1 (default): no value outside the anchor range.
  ruled_na <- whep::interp_vec(
    c(2000, 2010),
    c(1, 1024),
    xout = outside,
    log_space = TRUE
  )
  testthat::expect_equal(ruled_na$y, c(NA_real_, NA_real_))
  testthat::expect_equal(ruled_na$method, c(NA_character_, NA_character_))

  # rule = 2: carry the nearest anchor, never extrapolate in log space.
  ruled_carry <- whep::interp_vec(
    c(2000, 2010),
    c(1, 1024),
    xout = outside,
    log_space = TRUE,
    rule = 2
  )
  testthat::expect_equal(ruled_carry$y, c(1, 1024))
  testthat::expect_equal(ruled_carry$method, c("linear", "linear"))

  # A missing output position yields a missing value, not an error.
  missing_xout <- whep::interp_vec(
    c(2000, 2010),
    c(1, 1024),
    xout = c(NA, 2005),
    log_space = TRUE
  )
  testthat::expect_equal(missing_xout$y, c(NA_real_, 32))
  testthat::expect_equal(missing_xout$method, c(NA_character_, "loglinear"))
})

testthat::test_that("interp_vec rejects invalid arguments", {
  testthat::expect_error(
    whep::interp_vec(c(2000, 2010), 1, xout = 2005),
    "same length"
  )
  testthat::expect_error(
    whep::interp_vec(c(2000, 2010), c(1, 2), xout = 2005, log_space = "yes"),
    "log_space"
  )
  testthat::expect_error(
    whep::interp_vec(c(2000, 2010), c(1, 2), xout = 2005, rule = 3),
    "rule"
  )
})

# Weighted proxy-growth specs ------------------------------------------------
#
# Ported from #324 (PR #606), whose fix for the weighted branch landed via
# #171 (PR #617) as a character-identical weighted-growth helper. These four
# cases exercise it independently of the tests that came with that PR, and
# cover the ungrouped "var:[weight]" form, which they do not.

weighted_proxy_fixture <- function() {
  tibble::tribble(
    ~region, ~country, ~year, ~gdp, ~pop, ~value,
    "eu",    "ESP",     2000,  100,   10,     50,
    "eu",    "ESP",     2001,  110,   10,     NA,
    "eu",    "ESP",     2002,  121,   10,     NA,
    "eu",    "FRA",     2000,  200,   90,     80,
    "eu",    "FRA",     2001,  200,   90,     NA,
    "eu",    "FRA",     2002,  200,   90,     NA,
    "am",    "USA",     2000,  300,   50,     30,
    "am",    "USA",     2001,  360,   50,     NA,
    "am",    "USA",     2002,  432,   50,     NA
  )
}

test_that("fill_proxy_growth accepts a weighted proxy spec", {
  # Regression: the weighted branch of .fg_growth_aggregate() renamed the
  # aggregated columns from "V1"/"V2", but data.table names them after the
  # symbols in the `list()`, so every weighted spec aborted with
  # "Items of 'old' not found in column names: [V1, V2]".
  data <- weighted_proxy_fixture()

  expect_no_error(
    whep::fill_proxy_growth(
      data,
      value_col = value,
      proxy_col = "gdp[pop]",
      .by = "country",
      verbose = FALSE
    )
  )
  expect_no_error(
    whep::fill_proxy_growth(
      data,
      value_col = value,
      proxy_col = "gdp:region[pop]",
      .by = "country",
      verbose = FALSE
    )
  )

  # "gdp[pop]" aggregates within `.by`, so each group holds a single member and
  # the weight cannot change the result: it must match the unweighted spec.
  weighted <- whep::fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "gdp[pop]",
    .by = "country",
    verbose = FALSE
  )
  unweighted <- whep::fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "gdp",
    .by = "country",
    verbose = FALSE
  )

  expect_equal(weighted$value, unweighted$value, tolerance = 1e-9)
})

test_that("fill_proxy_growth weights grouped growth by own-series weight", {
  # Regression: the weight lag was taken after the rows without an individual
  # growth had been dropped, and grouped by the coarse aggregation group. The
  # first member of each group therefore lost its weight entirely and the next
  # member picked up the previous member's weight.
  result <- whep::fill_proxy_growth(
    weighted_proxy_fixture(),
    value_col = value,
    proxy_col = "gdp:region[pop]",
    .by = "country",
    verbose = FALSE
  )

  # Weighted region growth, weights being the previous year's `pop`:
  #   eu = (0.10 * 10 + 0.00 * 90) / 100 = 0.01 in both 2001 and 2002,
  #   am = 0.20 in both years (USA is alone in its region).
  expect_equal(
    result |>
      dplyr::filter(country == "ESP") |>
      dplyr::arrange(year) |>
      dplyr::pull(value),
    c(50, 50 * 1.01, 50 * 1.01^2),
    tolerance = 1e-9
  )
  expect_equal(
    result |>
      dplyr::filter(country == "FRA") |>
      dplyr::arrange(year) |>
      dplyr::pull(value),
    c(80, 80 * 1.01, 80 * 1.01^2),
    tolerance = 1e-9
  )
  expect_equal(
    result |>
      dplyr::filter(country == "USA") |>
      dplyr::arrange(year) |>
      dplyr::pull(value),
    c(30, 36, 43.2),
    tolerance = 1e-9
  )

  # Under the bug ESP's 2001 weight was NA, so its 0.10 growth dropped out of
  # the region mean and eu grew by FRA's 0.00 alone, leaving 2001 at 50.
  expect_gt(
    result |>
      dplyr::filter(country == "ESP", year == 2001) |>
      dplyr::pull(value),
    50
  )
})

test_that("fill_proxy_growth weights an ungrouped proxy over all series", {
  # The "var:[weight]" form has no grouping columns, so the weighted mean runs
  # over every series in the year and must differ from the region-grouped one.
  result <- whep::fill_proxy_growth(
    weighted_proxy_fixture(),
    value_col = value,
    proxy_col = "gdp:[pop]",
    .by = "country",
    verbose = FALSE
  )

  # (0.10 * 10 + 0.00 * 90 + 0.20 * 50) / 150 = 11 / 150, in both years.
  global_growth <- 1 + 11 / 150
  expect_equal(
    result |>
      dplyr::filter(country == "ESP") |>
      dplyr::arrange(year) |>
      dplyr::pull(value),
    c(50, 50 * global_growth, 50 * global_growth^2),
    tolerance = 1e-9
  )
  expect_equal(
    result |>
      dplyr::filter(country == "USA") |>
      dplyr::arrange(year) |>
      dplyr::pull(value),
    c(30, 30 * global_growth, 30 * global_growth^2),
    tolerance = 1e-9
  )
})

test_that("fill_proxy_growth takes the weight from the previous year", {
  # ESP has no 2002 `gdp`, so it contributes a growth rate in 2001 and 2004
  # only. Lagging the weight after the intervening rows were dropped handed
  # 2004 the 2001 weight instead of the 2003 one.
  data <- tibble::tribble(
    ~region, ~country, ~year, ~gdp, ~pop, ~value,
    "eu",    "ESP",     2000,  100,    1,     50,
    "eu",    "ESP",     2001,  110,    2,     NA,
    "eu",    "ESP",     2002,   NA,    3,     NA,
    "eu",    "ESP",     2003,  130,    4,     NA,
    "eu",    "ESP",     2004,  143,    5,     NA,
    "eu",    "FRA",     2000,  100,   10,     80,
    "eu",    "FRA",     2001,  100,   10,     NA,
    "eu",    "FRA",     2002,  100,   10,     NA,
    "eu",    "FRA",     2003,  100,   10,     NA,
    "eu",    "FRA",     2004,  100,   10,     NA
  )

  esp <- whep::fill_proxy_growth(
    data,
    value_col = value,
    proxy_col = "gdp:region[pop]",
    .by = "country",
    verbose = FALSE
  ) |>
    dplyr::filter(country == "ESP") |>
    dplyr::arrange(year) |>
    dplyr::pull(value)

  # 2001 growth = (0.10 * 1 + 0.00 * 10) / 11; 2002 and 2003 have FRA only, so
  # they grow by 0; 2004 growth = (0.10 * 4 + 0.00 * 10) / 14.
  step_2001 <- 1 + 0.1 / 11
  step_2004 <- 1 + 0.4 / 14
  expect_equal(
    esp,
    50 * c(1, step_2001, step_2001, step_2001, step_2001 * step_2004),
    tolerance = 1e-9
  )
})

# Series-boundary lag (#608) ---------------------------------------------------

disjoint_span_fixture <- function() {
  # ESP and FRA are both in region "eu" but their `gdp` coverages do not
  # overlap: ESP ends in 2002 and FRA starts in 2003. DEU has no `gdp` at all,
  # so it contributes no growth of its own and is filled purely from the region
  # rate.
  tibble::tribble(
    ~region, ~country, ~year, ~gdp, ~value,
    "eu",    "ESP",     2000,  100,     50,
    "eu",    "ESP",     2001,  110,     NA,
    "eu",    "ESP",     2002,  121,     NA,
    "eu",    "FRA",     2003, 1000,     80,
    "eu",    "FRA",     2004, 1000,     NA,
    "eu",    "DEU",     2002,   NA,    200,
    "eu",    "DEU",     2003,   NA,     NA
  )
}

test_that("fill_proxy_growth does not lag across a series boundary", {
  # Regression (#608): the proxy lag was taken within the aggregation group
  # ("region") instead of within the individual series ("country"), so FRA's
  # first year picked up ESP's last `gdp` as its own previous value. The years
  # are adjacent, so the `year == lag_yr + 1` guard did not catch it.
  result <- whep::fill_proxy_growth(
    disjoint_span_fixture(),
    value_col = value,
    proxy_col = "gdp:region",
    .by = "country",
    output_format = "detailed",
    verbose = FALSE
  )

  # FRA 2003 has no 2002 observation of its own, so there is no growth rate.
  # Under the bug it was (1000 - 121) / 121 = 7.264463, ESP's 2002 `gdp`.
  expect_true(
    result |>
      dplyr::filter(year == 2003) |>
      dplyr::pull(growth_1_gdp_region) |>
      is.na() |>
      all()
  )

  # DEU 2003 is therefore not fillable, instead of being inflated 8.26-fold.
  expect_true(
    result |>
      dplyr::filter(country == "DEU", year == 2003) |>
      dplyr::pull(value) |>
      is.na()
  )

  # The within-series growth rates are untouched.
  expect_equal(
    result |>
      dplyr::filter(country == "ESP") |>
      dplyr::arrange(year) |>
      dplyr::pull(value),
    c(50, 55, 60.5),
    tolerance = 1e-9
  )
})

test_that("fill_proxy_growth smooths the proxy within each series", {
  # The same grouping is handed to the moving average, so a smoothed proxy was
  # averaged across the boundary too: FRA's 2004 window mixed its own 1000 with
  # ESP's 121 and produced a 2.015861 growth rate out of a flat series.
  result <- whep::fill_proxy_growth(
    disjoint_span_fixture(),
    value_col = value,
    proxy_col = "gdp:region",
    .by = "country",
    proxy_smooth_window = 2,
    output_format = "detailed",
    verbose = FALSE
  )

  # FRA's own two-year window cannot be formed in 2003 (its first year), so it
  # has no smoothed growth in 2004 and 2004 stays missing. Under the bug the
  # window reached back into ESP and 2004 rose to 241.2689 out of a flat proxy.
  expect_equal(
    result |>
      dplyr::filter(country == "FRA") |>
      dplyr::arrange(year) |>
      dplyr::pull(value),
    c(80, NA_real_),
    tolerance = 1e-9
  )

  # ESP's own smoothed growth still comes through: the 2002 window mean
  # (110 + 121) / 2 over the 2001 one (100 + 110) / 2 is 0.05.
  expect_equal(
    result |>
      dplyr::filter(country == "ESP", year == 2002) |>
      dplyr::pull(growth_1_gdp_region),
    0.05,
    tolerance = 1e-9
  )
})

testthat::test_that("fill_linear always returns a tibble even on data.table input", {
  dt <- data.table::as.data.table(tibble::tibble(
    category = c("a", "a", "a", "b", "b", "b"),
    year = c(2000L, 2001L, 2002L, 2000L, 2001L, 2002L),
    value = c(10, NA, 30, NA, 5, NA)
  ))

  grouped <- whep::fill_linear(dt, value, .by = "category")
  testthat::expect_true(tibble::is_tibble(grouped))
  testthat::expect_false(data.table::is.data.table(grouped))

  smoothed <- whep::fill_linear(
    dt,
    value,
    value_smooth_window = 3L,
    .by = "category"
  )
  testthat::expect_true(tibble::is_tibble(smoothed))
  testthat::expect_false(data.table::is.data.table(smoothed))

  ungrouped <- whep::fill_linear(
    data.table::as.data.table(tibble::tibble(
      year = 2000:2002,
      value = c(1, NA, 3)
    )),
    value
  )
  testthat::expect_true(tibble::is_tibble(ungrouped))
  testthat::expect_false(data.table::is.data.table(ungrouped))

  empty_dt <- dt[0]
  empty_res <- whep::fill_linear(empty_dt, value, .by = "category")
  testthat::expect_true(tibble::is_tibble(empty_res))
  testthat::expect_false(data.table::is.data.table(empty_res))
  testthat::expect_true("source_value" %in% names(empty_res))
})

testthat::test_that("fill_proxy_growth isolates Inf growth, handles sorted data.table and non-syntactic names", {
  # 1. +Inf growth in group A must never poison group B via log-cumsum.
  inf_df <- tibble::tibble(
    area = c(rep("A", 5L), rep("B", 5L)),
    year = rep(1950L:1954L, 2L),
    val = c(100, NA, NA, NA, NA, 200, NA, NA, NA, NA),
    pop = c(1e-305, 1e10, 1e10, 1e10, 1e10, 10, 11, 12.1, 13.31, 14.641)
  )
  out_inf <- whep::fill_proxy_growth(
    inf_df,
    val,
    "pop",
    year,
    .by = "area",
    verbose = FALSE
  )
  b_vals <- out_inf$val[out_inf$area == "B"]
  testthat::expect_equal(
    b_vals,
    c(200, 220, 242, 266.2, 292.82),
    tolerance = 1e-9
  )

  # 2. Pre-sorted data.table with no extra columns (bypasses narrow wrapper).
  dt <- data.table::data.table(
    area = rep("A", 4L),
    year = 1950L:1953L,
    val = c(100, NA, NA, 130),
    pop = c(10, 11, 12, 13)
  )
  out_dt <- whep::fill_proxy_growth(
    dt,
    val,
    "pop",
    year,
    .by = "area",
    verbose = FALSE
  )
  testthat::expect_equal(out_dt$val, c(100, 110, 120, 130), tolerance = 1e-9)

  # 3. Non-syntactic column names through the narrow wrapper.
  ns_df <- tibble::tibble(
    `area name` = rep("A", 4L),
    year = 1950L:1953L,
    `1_val` = c(100, NA, NA, NA),
    `pop total` = c(10, 11, 12.1, 13.31),
    extra = 1:4
  )
  out_ns <- whep::fill_proxy_growth(
    ns_df,
    `1_val`,
    "pop total",
    year,
    .by = "area name",
    verbose = FALSE
  )
  testthat::expect_equal(
    out_ns[["1_val"]],
    c(100, 110, 121, 133.1),
    tolerance = 1e-9
  )
})

# Calendar-year gap guards in fill_proxy_growth --------------------------------

testthat::test_that("fill_proxy_growth measures max_gap and max_gap_linear in calendar years", {
  # Decennial census panel: 1 NA row spans 19 missing calendar years
  # (1851..1869) between the 1850 and 1870 anchors.
  census <- tibble::tribble(
    ~year, ~value, ~proxy,
    1850,     100,     10,
    1860,      NA,     12,
    1870,     200,     15
  )

  # Refused under max_gap = 5 and default max_gap_linear = 3 (row count was 1).
  blocked_gap <- whep::fill_proxy_growth(
    census,
    value,
    "proxy",
    max_gap = 5,
    max_gap_linear = 3,
    verbose = FALSE
  )
  testthat::expect_true(is.na(blocked_gap$value[2]))
  testthat::expect_equal(blocked_gap$source_value[2], "missing")

  # Even with max_gap = 20, default max_gap_linear = 3 refuses linear
  # interpolation over a 19-year span (and proxy has no consecutive-year step).
  blocked_lin <- whep::fill_proxy_growth(
    census,
    value,
    "proxy",
    max_gap = 20,
    max_gap_linear = 3,
    verbose = FALSE
  )
  testthat::expect_true(is.na(blocked_lin$value[2]))

  # Exact boundary: 19 missing calendar years refused at 18, filled at 19.
  blocked_18 <- whep::fill_proxy_growth(
    census,
    value,
    "proxy",
    max_gap = 18,
    max_gap_linear = 20,
    verbose = FALSE
  )
  testthat::expect_true(is.na(blocked_18$value[2]))

  allowed_19 <- whep::fill_proxy_growth(
    census,
    value,
    "proxy",
    max_gap = 19,
    max_gap_linear = 19,
    verbose = FALSE
  )
  testthat::expect_equal(allowed_19$value[2], 150)
  testthat::expect_equal(allowed_19$source_value[2], "linear_interp")

  # Multi-row irregular interior gap: 2 NA rows span 9 missing years (1851..1859).
  irreg_multi <- tibble::tribble(
    ~year, ~value, ~proxy,
    1850,     100,     10,
    1855,      NA,     12,
    1858,      NA,     14,
    1860,     200,     15
  )
  refused_multi <- whep::fill_proxy_growth(
    irreg_multi,
    value,
    "proxy",
    max_gap = 5,
    verbose = FALSE
  )
  testthat::expect_true(all(is.na(refused_multi$value[2:3])))

  filled_multi <- whep::fill_proxy_growth(
    irreg_multi,
    value,
    "proxy",
    max_gap = 9,
    max_gap_linear = 9,
    verbose = FALSE
  )
  testthat::expect_equal(filled_multi$value, c(100, 150, 180, 200))
  testthat::expect_equal(
    filled_multi$source_value,
    c("original", "linear_interp", "linear_interp", "original")
  )
})

testthat::test_that("fill_proxy_growth applies calendar-year max_gap on irregular edge runs", {
  # Leading run from 1850 to anchor 1870 spans 20 calendar years (3 NA rows).
  leading <- tibble::tribble(
    ~year, ~value, ~proxy,
    1850,      NA,     10,
    1868,      NA,     18,
    1869,      NA,     19,
    1870,     100,     20
  )
  lead_blocked <- whep::fill_proxy_growth(
    leading,
    value,
    "proxy",
    max_gap = 10,
    verbose = FALSE
  )
  testthat::expect_true(all(is.na(lead_blocked$value[1:3])))

  lead_allowed <- whep::fill_proxy_growth(
    leading,
    value,
    "proxy",
    max_gap = 20,
    verbose = FALSE
  )
  testthat::expect_equal(lead_allowed$value[3], 100 * 19 / 20, tolerance = 1e-9)
  testthat::expect_equal(lead_allowed$value[2], 100 * 18 / 20, tolerance = 1e-9)
  testthat::expect_true(is.na(lead_allowed$value[1]))

  # Trailing run from anchor 1850 to 1870 spans 20 calendar years (2 NA rows).
  trailing <- tibble::tribble(
    ~year, ~value, ~proxy,
    1850,     100,     10,
    1851,      NA,     11,
    1870,      NA,     20
  )
  trail_blocked <- whep::fill_proxy_growth(
    trailing,
    value,
    "proxy",
    max_gap = 10,
    verbose = FALSE
  )
  testthat::expect_true(all(is.na(trail_blocked$value[2:3])))

  trail_allowed <- whep::fill_proxy_growth(
    trailing,
    value,
    "proxy",
    max_gap = 20,
    verbose = FALSE
  )
  testthat::expect_equal(trail_allowed$value[2], 110, tolerance = 1e-9)
  testthat::expect_true(is.na(trail_allowed$value[3]))
})

testthat::test_that("fill_proxy_growth keeps annual boundary parity and handles 0/Inf limits", {
  annual <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010,     100,     10,
    2011,      NA,     11,
    2012,      NA,     12,
    2013,     130,     13
  )

  # Annual 2-year interior gap: refused at 0 and 1, filled at 2.
  res0 <- whep::fill_proxy_growth(
    annual,
    value,
    "proxy",
    max_gap = 0,
    verbose = FALSE
  )
  testthat::expect_true(all(is.na(res0$value[2:3])))

  res1 <- whep::fill_proxy_growth(
    annual,
    value,
    "proxy",
    max_gap = 1,
    verbose = FALSE
  )
  testthat::expect_true(all(is.na(res1$value[2:3])))

  res2 <- whep::fill_proxy_growth(
    annual,
    value,
    "proxy",
    max_gap = 2,
    verbose = FALSE
  )
  testthat::expect_equal(res2$value, c(100, 110, 120, 130))
  testthat::expect_equal(res2$source_value[2:3], rep("linear_interp", 2))

  # max_gap_linear = 0 forces geometric bridge; max_gap_linear = Inf allows
  # linear interpolation on a 4-year interior gap without coercion warnings.
  long_gap <- tibble::tribble(
    ~year, ~value, ~proxy,
    2000,     100,     10,
    2001,      NA,     11,
    2002,      NA,     12,
    2003,      NA,     13,
    2004,      NA,     14,
    2005,     200,     15
  )
  geo_res <- whep::fill_proxy_growth(
    annual,
    value,
    "proxy",
    max_gap_linear = 0,
    verbose = FALSE
  )
  testthat::expect_true(all(grepl("bridge", geo_res$source_value[2:3])))

  lin_inf <- testthat::expect_no_warning(whep::fill_proxy_growth(
    long_gap,
    value,
    "proxy",
    max_gap_linear = Inf,
    verbose = FALSE
  ))
  testthat::expect_equal(lin_inf$value, c(100, 120, 140, 160, 180, 200))
  testthat::expect_equal(lin_inf$source_value[2:5], rep("linear_interp", 4))

  # Multi-group irregular edges do not bleed timestamps across group boundaries.
  multi_grp <- tibble::tribble(
    ~country, ~year, ~value, ~proxy,
    "A",       2009,    100,     10,
    "A",       2010,     NA,     11,
    "B",       1850,     NA,     20,
    "B",       1851,    200,     22
  )
  mg_res <- whep::fill_proxy_growth(
    multi_grp,
    value,
    "proxy",
    .by = "country",
    max_gap = 1,
    verbose = FALSE
  )
  testthat::expect_equal(
    mg_res$value[mg_res$country == "A" & mg_res$year == 2010],
    110,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    mg_res$value[mg_res$country == "B" & mg_res$year == 1850],
    200 * 20 / 22,
    tolerance = 1e-9
  )

  # Character year column works in calendar-year guard and linear bridge.
  char_yr <- tibble::tibble(
    year = c("1850", "1860", "1870"),
    value = c(100, NA, 200),
    proxy = c(10, 12, 15)
  )
  testthat::expect_true(is.na(
    whep::fill_proxy_growth(
      char_yr,
      value,
      "proxy",
      max_gap = 5,
      verbose = FALSE
    )$value[2]
  ))
  testthat::expect_equal(
    whep::fill_proxy_growth(
      char_yr,
      value,
      "proxy",
      max_gap = 19,
      max_gap_linear = 19,
      verbose = FALSE
    )$value[2],
    150
  )
})

# max_jump guard in fill_proxy_growth ------------------------------------------

testthat::test_that("fill_proxy_growth max_jump guards interior bridges and single proxy steps", {
  # Small interior gap (5x anchor jump): refused at max_jump = 4, filled at 5.
  jump_up <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010,     100,     10,
    2011,      NA,     11,
    2012,     500,     12
  )
  testthat::expect_true(is.na(
    whep::fill_proxy_growth(
      jump_up,
      value,
      "proxy",
      max_jump = 4,
      verbose = FALSE
    )$value[2]
  ))
  testthat::expect_equal(
    whep::fill_proxy_growth(
      jump_up,
      value,
      "proxy",
      max_jump = 5,
      verbose = FALSE
    )$value[2],
    300
  )

  # Symmetric downward jump (500 -> 100): also ratio 5.
  jump_down <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010,     500,     10,
    2011,      NA,     11,
    2012,     100,     12
  )
  testthat::expect_true(is.na(
    whep::fill_proxy_growth(
      jump_down,
      value,
      "proxy",
      max_jump = 4,
      verbose = FALSE
    )$value[2]
  ))
  testthat::expect_equal(
    whep::fill_proxy_growth(
      jump_down,
      value,
      "proxy",
      max_jump = 5,
      verbose = FALSE
    )$value[2],
    300
  )

  # Geometric bridge rejected when an internal proxy step exceeds max_jump.
  geo_spike <- tibble::tribble(
    ~year, ~value, ~proxy,
    2000,     100,     10,
    2001,      NA,     11,
    2002,      NA,    110,
    2003,      NA,     12,
    2004,      NA,     13,
    2005,     150,     14
  )
  geo_refused <- whep::fill_proxy_growth(
    geo_spike,
    value,
    "proxy",
    max_gap_linear = 3,
    max_jump = 2,
    verbose = FALSE
  )
  testthat::expect_true(all(is.na(geo_refused$value[2:5])))

  # Forward extrapolation stops at a single-step proxy spike > max_jump.
  fwd_spike <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010,     100,     10,
    2011,      NA,     11,
    2012,      NA,    110,
    2013,      NA,    121
  )
  fwd_res <- whep::fill_proxy_growth(
    fwd_spike,
    value,
    "proxy",
    max_jump = 2,
    verbose = FALSE
  )
  testthat::expect_equal(fwd_res$value[2], 110, tolerance = 1e-9)
  testthat::expect_true(all(is.na(fwd_res$value[3:4])))

  # Backward extrapolation stops at a single-step proxy spike > max_jump.
  bwd_spike <- tibble::tribble(
    ~year, ~value, ~proxy,
    2010,      NA,     10,
    2011,      NA,    100,
    2012,      NA,    110,
    2013,     121,    121
  )
  bwd_res <- whep::fill_proxy_growth(
    bwd_spike,
    value,
    "proxy",
    max_jump = 2,
    verbose = FALSE
  )
  testthat::expect_true(is.na(bwd_res$value[1]))
  testthat::expect_equal(bwd_res$value[2:3], c(100, 110), tolerance = 1e-9)
})

testthat::test_that("fill_proxy_growth returns clean tibbles, preserves inputs, and handles edge cases", {
  dt_in <- data.table::data.table(
    area = c("A", "A", "A", "B", "B", "B"),
    year = c(2000L, 2001L, 2002L, 2000L, 2001L, 2002L),
    val = c(100, NA, 120, 200, NA, 240),
    pop = c(10, 11, 12, 20, 22, 24),
    extra = 1:6
  )
  dt_snapshot <- data.table::copy(dt_in)

  # Narrow path on data.table returns a clean tibble without mutating input.
  out_narrow <- whep::fill_proxy_growth(
    dt_in,
    val,
    "pop",
    .by = "area",
    verbose = FALSE
  )
  testthat::expect_true(tibble::is_tibble(out_narrow))
  testthat::expect_false(data.table::is.data.table(out_narrow))
  testthat::expect_null(attr(out_narrow, ".internal.selfref"))
  testthat::expect_null(attr(out_narrow, "sorted"))
  testthat::expect_identical(dt_in, dt_snapshot)

  # Full path (detailed) also returns a clean tibble without .internal.selfref.
  out_detail <- whep::fill_proxy_growth(
    dt_in,
    val,
    "pop",
    .by = "area",
    output_format = "detailed",
    verbose = FALSE
  )
  testthat::expect_true(tibble::is_tibble(out_detail))
  testthat::expect_null(attr(out_detail, ".internal.selfref"))
  testthat::expect_identical(dt_in, dt_snapshot)

  # Empty 0-row input returns a 0-row tibble with source column.
  empty_res <- whep::fill_proxy_growth(
    dt_in[0],
    val,
    "pop",
    .by = "area",
    verbose = FALSE
  )
  testthat::expect_true(tibble::is_tibble(empty_res))
  testthat::expect_equal(nrow(empty_res), 0L)
  testthat::expect_true("source_val" %in% names(empty_res))

  # Multi-group value_smooth_window works without data.table recycling error.
  smooth_multi <- tibble::tribble(
    ~area, ~year, ~val, ~pop,
    "A",   2000,   100,   10,
    "A",   2001,   120,   11,
    "A",   2002,    80,   12,
    "A",   2003,    NA,   13,
    "A",   2004,   110,   14,
    "B",   2000,   200,   20,
    "B",   2001,   240,   22,
    "B",   2002,   160,   24,
    "B",   2003,    NA,   26,
    "B",   2004,   220,   28
  )
  sm_res <- whep::fill_proxy_growth(
    smooth_multi,
    val,
    "pop",
    .by = "area",
    value_smooth_window = 3,
    verbose = FALSE
  )
  testthat::expect_false(anyNA(sm_res$val))
  testthat::expect_true(tibble::is_tibble(sm_res))

  # Invalid guard arguments abort cleanly.
  testthat::expect_error(
    whep::fill_proxy_growth(
      dt_in,
      val,
      "pop",
      max_gap = -1,
      verbose = FALSE
    ),
    "max_gap"
  )
  testthat::expect_error(
    whep::fill_proxy_growth(
      dt_in,
      val,
      "pop",
      max_gap_linear = -1,
      verbose = FALSE
    ),
    "max_gap"
  )
  testthat::expect_error(
    whep::fill_proxy_growth(
      dt_in,
      val,
      "pop",
      max_jump = 0.5,
      verbose = FALSE
    ),
    "max_jump"
  )
  testthat::expect_error(
    whep::fill_proxy_growth(
      dt_in,
      val,
      "pop",
      max_jump = NA_real_,
      verbose = FALSE
    ),
    "max_jump"
  )
})

# Opt-in guards on fill_linear (max_gap, max_jump, breaks) ---------------------

testthat::test_that("fill_linear max_gap limits interior and edge fills in calendar years", {
  annual <- tibble::tribble(
    ~grp, ~year, ~value,
    "a",  2007,      NA,
    "a",  2008,      NA,
    "a",  2009,      NA,
    "a",  2010,      10,
    "a",  2011,      NA,
    "a",  2012,      NA,
    "a",  2013,      NA,
    "a",  2014,      20,
    "a",  2015,      NA,
    "a",  2016,      NA,
    "a",  2017,      NA
  )

  # max_gap = 2: interior 3-year gap refused; edges carried at most 2 years.
  g2 <- whep::fill_linear(annual, value, .by = "grp", max_gap = 2)
  u2 <- whep::fill_linear(dplyr::select(annual, -grp), value, max_gap = 2)
  testthat::expect_equal(g2$value, u2$value)
  testthat::expect_equal(g2$source_value, u2$source_value)
  testthat::expect_equal(
    g2$value,
    c(NA, 10, 10, 10, NA, NA, NA, 20, 20, 20, NA)
  )
  testthat::expect_equal(
    g2$source_value,
    c(
      "Gap not filled",
      "First value carried backwards",
      "First value carried backwards",
      "Original",
      "Gap not filled",
      "Gap not filled",
      "Gap not filled",
      "Original",
      "Last value carried forward",
      "Last value carried forward",
      "Gap not filled"
    )
  )

  # max_gap = 3 fills everything in this fixture.
  g3 <- whep::fill_linear(annual, value, .by = "grp", max_gap = 3)
  testthat::expect_false(anyNA(g3$value))
  testthat::expect_equal(g3$value[5:7], c(12.5, 15, 17.5))

  # max_gap = 0 fills nothing.
  g0 <- whep::fill_linear(annual, value, .by = "grp", max_gap = 0)
  u0 <- whep::fill_linear(dplyr::select(annual, -grp), value, max_gap = 0)
  testthat::expect_equal(g0$value, annual$value)
  testthat::expect_equal(u0$value, annual$value)
  testthat::expect_equal(
    g0$source_value[is.na(annual$value)],
    rep("Gap not filled", sum(is.na(annual$value)))
  )

  # Irregular census years: calendar-year span, not row count.
  census <- tibble::tribble(
    ~grp, ~year, ~value,
    "a",  1840,      NA,
    "a",  1850,     100,
    "a",  1860,      NA,
    "a",  1870,     200,
    "a",  1885,      NA
  )
  c10 <- whep::fill_linear(census, value, .by = "grp", max_gap = 10)
  c10_u <- whep::fill_linear(dplyr::select(census, -grp), value, max_gap = 10)
  testthat::expect_equal(c10$value, c10_u$value)
  # 1840 is 10 years before 1850 (allowed); 1860 interior span is 19 (refused);
  # 1885 is 15 years after 1870 (refused).
  testthat::expect_equal(c10$value, c(100, 100, NA, 200, NA))

  c19 <- whep::fill_linear(census, value, .by = "grp", max_gap = 19)
  testthat::expect_equal(c19$value, c(100, 100, 150, 200, 200))
})

testthat::test_that("fill_linear max_jump blocks extreme anchor ratios symmetrically", {
  df <- tibble::tribble(
    ~grp,  ~year, ~value,
    "up",  2000,     100,
    "up",  2001,      NA,
    "up",  2002,     500,
    "dn",  2000,     500,
    "dn",  2001,      NA,
    "dn",  2002,     100,
    "ok",  2000,     100,
    "ok",  2001,      NA,
    "ok",  2002,     200,
    "z0",  2000,       0,
    "z0",  2001,      NA,
    "z0",  2002,       0,
    "zp",  2000,       0,
    "zp",  2001,      NA,
    "zp",  2002,      10,
    "neg", 2000,     -10,
    "neg", 2001,      NA,
    "neg", 2002,     -20,
    "sgn", 2000,     -10,
    "sgn", 2001,      NA,
    "sgn", 2002,      10
  )

  # max_jump = 4 blocks up/dn (ratio 5), zp (0->10), sgn (-10->10),
  # and allows ok (ratio 2), z0 (0->0, ratio 1), neg (-10->-20, ratio 2).
  r4 <- whep::fill_linear(df, value, .by = "grp", max_jump = 4)
  mid4 <- r4 |>
    dplyr::filter(year == 2001) |>
    dplyr::arrange(grp)
  testthat::expect_equal(
    stats::setNames(mid4$value, mid4$grp),
    c(dn = NA, neg = -15, ok = 150, sgn = NA, up = NA, z0 = 0, zp = NA)
  )

  # Exact boundary max_jump = 5 allows up and dn.
  r5 <- whep::fill_linear(df, value, .by = "grp", max_jump = 5)
  testthat::expect_equal(
    r5$value[r5$grp == "up" & r5$year == 2001],
    300
  )
  testthat::expect_equal(
    r5$value[r5$grp == "dn" & r5$year == 2001],
    300
  )

  # Ungrouped path matches grouped fast path on every single case.
  for (g in unique(df$grp)) {
    sub <- df |>
      dplyr::filter(grp == g) |>
      dplyr::select(-grp)
    u4 <- whep::fill_linear(sub, value, max_jump = 4)
    g4_sub <- r4 |>
      dplyr::filter(grp == g)
    testthat::expect_equal(u4$value, g4_sub$value)
    testthat::expect_equal(u4$source_value, g4_sub$source_value)
  }

  # Interaction with log_space = TRUE: ratio 1024 refused at 100, filled at 1024.
  log_df <- tibble::tribble(
    ~grp, ~year, ~value,
    "a",     0,       1,
    "a",     5,      NA,
    "a",    10,    1024
  )
  testthat::expect_true(is.na(
    whep::fill_linear(
      log_df,
      value,
      log_space = TRUE,
      .by = "grp",
      max_jump = 100
    )$value[2]
  ))
  log_ok <- whep::fill_linear(
    log_df,
    value,
    log_space = TRUE,
    .by = "grp",
    max_jump = 1024
  )
  testthat::expect_equal(log_ok$value[2], 32)
  testthat::expect_equal(log_ok$source_value[2], "Log-linear interpolation")
})

testthat::test_that("fill_linear breaks prevents bridging across boundary years and columns", {
  # Numeric boundary year: 1991 starts a new regime.
  series <- tibble::tribble(
    ~grp, ~year, ~value,
    "a",  1988,     100,
    "a",  1989,      NA,
    "a",  1990,     120,
    "a",  1991,      NA,
    "a",  1992,      NA,
    "a",  1993,     200,
    "a",  1994,      NA,
    "a",  1995,     240
  )

  # Without carry, 1991..1992 stay NA while interior gaps within each regime fill.
  no_carry <- whep::fill_linear(
    series,
    value,
    fill_forward = FALSE,
    fill_backward = FALSE,
    .by = "grp",
    breaks = 1991
  )
  no_carry_u <- whep::fill_linear(
    dplyr::select(series, -grp),
    value,
    fill_forward = FALSE,
    fill_backward = FALSE,
    breaks = 1991
  )
  testthat::expect_equal(no_carry$value, no_carry_u$value)
  testthat::expect_equal(
    no_carry$value,
    c(100, 110, 120, NA, NA, 200, 220, 240)
  )

  # With default carry, each regime carries independently without crossing 1991.
  with_carry <- whep::fill_linear(series, value, .by = "grp", breaks = 1991)
  testthat::expect_equal(
    with_carry$value,
    c(100, 110, 120, 200, 200, 200, 220, 240)
  )
  testthat::expect_equal(
    with_carry$source_value[4:5],
    rep("First value carried backwards", 2)
  )

  # Carry forward never bleeds into an all-NA post-break regime.
  dead_after <- tibble::tribble(
    ~grp, ~year, ~value,
    "a",  1989,     100,
    "a",  1990,      NA,
    "a",  1991,      NA,
    "a",  1992,      NA
  )
  da_res <- whep::fill_linear(dead_after, value, .by = "grp", breaks = 1991)
  testthat::expect_equal(da_res$value, c(100, 100, NA, NA))

  # Character regime column: preserves time order even when labels are not
  # alphabetical ("pre" > "post"), and never bridges repeated labels across a
  # middle regime ("A" -> "B" -> "A").
  regime_df <- tibble::tribble(
    ~grp, ~year, ~regime, ~value,
    "a",  1959,  "pre",      100,
    "a",  1960,  "pre",       NA,
    "a",  1961,  "post",      NA,
    "a",  1962,  "post",     300,
    "a",  1963,  "pre",       NA,
    "a",  1964,  "pre",      500
  )
  reg_res <- whep::fill_linear(
    regime_df,
    value,
    fill_forward = FALSE,
    fill_backward = FALSE,
    .by = "grp",
    breaks = "regime"
  )
  testthat::expect_equal(reg_res$year, 1959:1964)
  testthat::expect_equal(reg_res$value, c(100, NA, NA, 300, NA, 500))

  # Logical break indicator column matches numeric boundary year identically.
  flag_df <- series |>
    dplyr::mutate(is_break = year == 1991)
  flag_res <- whep::fill_linear(
    flag_df,
    value,
    fill_forward = FALSE,
    fill_backward = FALSE,
    .by = "grp",
    breaks = "is_break"
  )
  testthat::expect_equal(flag_res$value, no_carry$value)
  testthat::expect_equal(flag_res$source_value, no_carry$source_value)

  # Smoothed grouped path respects breaks (no cross-break smoothing bleed).
  sm_brk <- tibble::tribble(
    ~grp, ~year, ~value,
    "a",  1988,     100,
    "a",  1989,     100,
    "a",  1990,     100,
    "a",  1991,      NA,
    "a",  1992,    1000,
    "a",  1993,    1000,
    "a",  1994,    1000
  )
  sm_res <- whep::fill_linear(
    sm_brk,
    value,
    value_smooth_window = 3,
    fill_forward = FALSE,
    fill_backward = FALSE,
    .by = "grp",
    breaks = 1991
  )
  testthat::expect_true(is.na(sm_res$value[4]))

  # Order invariance holds with breaks + max_gap + max_jump combined.
  orders <- hostile_row_orders(flag_df)
  comb <- purrr::map(orders, \(df) {
    whep::fill_linear(
      df,
      value,
      .by = "grp",
      max_gap = 2,
      max_jump = 2,
      breaks = c("is_break")
    )
  })
  testthat::expect_identical(comb$reversed, comb$as_given)
  testthat::expect_identical(comb$scrambled, comb$as_given)
})

testthat::test_that("fill_linear handles empty inputs and rejects invalid guard arguments", {
  sample_df <- tibble::tibble(
    grp = c("a", "a"),
    year = c(2000L, 2001L),
    value = c(1, NA)
  )

  # Empty 0-row input with valid guards returns 0-row tibble cleanly.
  empty_res <- whep::fill_linear(
    sample_df[0, ],
    value,
    .by = "grp",
    max_gap = 5,
    max_jump = 2,
    breaks = 1991
  )
  testthat::expect_true(tibble::is_tibble(empty_res))
  testthat::expect_equal(nrow(empty_res), 0L)
  testthat::expect_true("source_value" %in% names(empty_res))

  # Invalid guards abort loudly (including on 0-row inputs).
  testthat::expect_error(
    whep::fill_linear(sample_df, value, max_gap = -1),
    "max_gap"
  )
  testthat::expect_error(
    whep::fill_linear(sample_df, value, max_gap = NA_real_),
    "max_gap"
  )
  testthat::expect_error(
    whep::fill_linear(sample_df, value, max_jump = 0.5),
    "max_jump"
  )
  testthat::expect_error(
    whep::fill_linear(sample_df, value, max_jump = NA_real_),
    "max_jump"
  )
  testthat::expect_error(
    whep::fill_linear(sample_df[0, ], value, breaks = "no_such_col"),
    "no_such_col"
  )
  testthat::expect_error(
    whep::fill_linear(sample_df, value, breaks = c(1991, NA_real_)),
    "breaks"
  )
  testthat::expect_error(
    whep::fill_linear(sample_df, value, breaks = TRUE),
    "breaks"
  )
})

testthat::test_that("grouped fills keep the decimals of integer columns", {
  data <- tibble::tibble(
    group = "a",
    year = 2000:2004,
    value = c(1L, NA, NA, 2L, 5L),
    change = c(0, 0.4, 0.4, 0, 0)
  )
  interpolated <- c(1, 4 / 3, 5 / 3, 2, 5)

  data |>
    whep::fill_sum(value, change, .by = "group") |>
    dplyr::pull(value) |>
    testthat::expect_equal(c(1, 1.4, 1.8, 2, 5))

  data |>
    whep::fill_linear(value, .by = "group", value_smooth_window = 1) |>
    dplyr::pull(value) |>
    testthat::expect_equal(interpolated)

  data |>
    whep::fill_linear(value, breaks = 2004) |>
    dplyr::pull(value) |>
    testthat::expect_equal(interpolated)
})

testthat::test_that("grouped fill_sum accumulates from an all-NA column", {
  tibble::tibble(group = "a", year = 2000:2002, value = NA, change = 0.4) |>
    whep::fill_sum(value, change, .by = "group") |>
    dplyr::pull(value) |>
    testthat::expect_equal(c(0.4, 0.8, 1.2))
})

# Vectorized hot-path parity and edge-case tests -------------------------------

testthat::test_that("fill_linear, fill_sum, and fill_proxy_growth do not mutate caller inputs", {
  base_df <- tibble::tibble(
    grp = rep(c("a", "b"), each = 6L),
    region = rep(c("r1", "r2"), each = 6L),
    year = rep(2010:2015, times = 2L),
    value = c(NA, 10, NA, NA, 20, NA, 5, NA, 15, NA, NA, 30),
    pop = c(100, 105, 110, 115, 120, 125, 200, 210, 220, 230, 240, 250),
    chg = rep(2, 12L),
    extra_chr = paste0("k", seq_len(12L)),
    extra_num = as.numeric(seq_len(12L))
  )
  scrambled <- base_df[c(12, 1, 7, 3, 9, 2, 11, 5, 8, 4, 10, 6), ]
  snap_sorted <- data.table::copy(base_df)
  snap_scrambled <- data.table::copy(scrambled)

  invisible(whep::fill_linear(base_df, value, .by = "grp"))
  invisible(whep::fill_linear(scrambled, value, .by = "grp"))
  invisible(whep::fill_linear(
    base_df,
    value,
    value_smooth_window = 3L,
    .by = "grp"
  ))
  invisible(whep::fill_sum(base_df, value, chg, .by = "grp"))
  invisible(whep::fill_sum(scrambled, value, chg, .by = "grp"))
  invisible(whep::fill_proxy_growth(
    base_df,
    value,
    proxy_col = c("pop", "region"),
    .by = "grp",
    verbose = FALSE
  ))
  invisible(whep::fill_proxy_growth(
    scrambled,
    value,
    proxy_col = "pop",
    value_smooth_window = 3L,
    .by = "grp",
    verbose = FALSE
  ))

  testthat::expect_identical(base_df, snap_sorted)
  testthat::expect_identical(scrambled, snap_scrambled)
})

testthat::test_that("grouped fill_linear with narrow untouched cols and value_smooth_window matches per-group ungrouped fills", {
  panel <- tibble::tibble(
    grp = rep(c("g1", "g2", "g3"), each = 10L),
    year = rep(2000:2009, times = 3L),
    value = c(
      NA,
      10,
      14,
      12,
      NA,
      NA,
      22,
      26,
      24,
      NA,
      5,
      7,
      9,
      NA,
      15,
      18,
      21,
      NA,
      NA,
      30,
      NA,
      NA,
      4,
      8,
      12,
      NA,
      20,
      24,
      28,
      NA
    ),
    note = paste0("row_", seq_len(30L)),
    extra = as.numeric(seq_len(30L)) * 10
  )

  for (w in c(2L, 3L, 4L)) {
    expected <- dplyr::bind_rows(lapply(c("g1", "g2", "g3"), function(g) {
      sub <- panel[panel$grp == g, ]
      whep::fill_linear(
        sub,
        value,
        log_space = TRUE,
        value_smooth_window = w,
        max_gap = 6,
        max_jump = 5,
        breaks = 2005
      )
    }))

    for (ord_df in hostile_row_orders(panel)) {
      got <- whep::fill_linear(
        ord_df,
        value,
        log_space = TRUE,
        value_smooth_window = w,
        max_gap = 6,
        max_jump = 5,
        breaks = 2005,
        .by = "grp"
      )
      testthat::expect_equal(got, expected, tolerance = 1e-12)
      testthat::expect_identical(names(got), names(expected))
    }
  }

  with_src <- dplyr::mutate(
    panel,
    source_value = "prev",
    tail_col = seq_len(30L)
  )
  res_src <- whep::fill_linear(
    with_src[rev(seq_len(30L)), ],
    value,
    .by = "grp"
  )
  testthat::expect_identical(names(res_src), names(with_src))

  inf_panel <- panel[1:20, ]
  inf_panel$value[3] <- Inf
  res_inf <- whep::fill_linear(
    inf_panel,
    value,
    value_smooth_window = 3L,
    .by = "grp"
  )
  testthat::expect_equal(nrow(res_inf), 20L)

  dup_panel <- dplyr::bind_rows(panel[1:10, ], panel[2, ])
  testthat::expect_warning(
    whep::fill_linear(
      dup_panel,
      value,
      value_smooth_window = 3L,
      .by = "grp"
    ),
    "Duplicate year"
  )
})

testthat::test_that("fill_sum handles mixed single-step, multi-step, NA changes, unsorted, and empty inputs", {
  df <- tibble::tibble(
    grp = rep(c("a", "b", "c"), each = 6L),
    year = rep(2010:2015, times = 3L),
    value = c(
      NA,
      10,
      NA,
      20,
      NA,
      NA,
      NA,
      NA,
      5,
      NA,
      NA,
      NA,
      1,
      2,
      3,
      4,
      5,
      6
    ),
    chg = c(
      1,
      2,
      3,
      4,
      5,
      6,
      2,
      3,
      1,
      4,
      NA,
      7,
      0,
      0,
      0,
      0,
      0,
      0
    ),
    meta = seq_len(18L)
  )

  res_t <- whep::fill_sum(df, value, chg, start_with_zero = TRUE, .by = "grp")
  testthat::expect_equal(
    res_t$value,
    c(
      1,
      10,
      13,
      20,
      25,
      31,
      2,
      5,
      5,
      9,
      NA,
      NA,
      1,
      2,
      3,
      4,
      5,
      6
    )
  )
  testthat::expect_identical(
    res_t$source_value,
    c(
      "Filled with sum",
      "Original",
      "Filled with sum",
      "Original",
      "Filled with sum",
      "Filled with sum",
      "Filled with sum",
      "Filled with sum",
      "Original",
      "Filled with sum",
      NA_character_,
      NA_character_,
      rep("Original", 6L)
    )
  )

  res_f <- whep::fill_sum(df, value, chg, start_with_zero = FALSE, .by = "grp")
  testthat::expect_equal(
    res_f$value,
    c(
      NA,
      10,
      13,
      20,
      25,
      31,
      NA,
      NA,
      5,
      9,
      NA,
      NA,
      1,
      2,
      3,
      4,
      5,
      6
    )
  )
  testthat::expect_true(all(is.na(res_f$source_value[c(1, 7, 8, 11, 12)])))

  res_scr <- whep::fill_sum(
    df[rev(seq_len(18L)), ],
    value,
    chg,
    start_with_zero = TRUE,
    .by = "grp"
  )
  testthat::expect_identical(res_scr, res_t)

  res_empty <- whep::fill_sum(df[0, ], value, chg, .by = "grp")
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_true("source_value" %in% names(res_empty))
})

testthat::test_that("fill_proxy_growth matches across row orders with weighted aggregation, varying groups, and smoothing", {
  df <- tibble::tibble(
    country = rep(c("c1", "c2", "c3", "c4"), each = 8L),
    region = c(
      rep("r1", 8L),
      rep("r1", 8L),
      rep("r2", 4L),
      rep("r3", 4L),
      rep("r2", 8L)
    ),
    year = rep(2000:2007, times = 4L),
    value = c(
      NA,
      100,
      NA,
      NA,
      NA,
      NA,
      160,
      NA,
      50,
      55,
      60,
      66,
      72,
      79,
      87,
      95,
      NA,
      40,
      NA,
      48,
      52,
      NA,
      NA,
      65,
      80,
      84,
      88,
      92,
      97,
      102,
      107,
      112
    ),
    pop = c(
      10,
      11,
      NA,
      NA,
      14,
      15,
      16,
      17,
      20,
      21,
      22,
      23,
      24,
      25,
      26,
      27,
      30,
      31,
      32,
      33,
      34,
      35,
      36,
      37,
      40,
      41,
      42,
      43,
      44,
      45,
      46,
      47
    ),
    gdp = seq(100, 410, by = 10),
    w = c(
      rep(c(10, NA, 0, -1), each = 2L),
      rep(100, 8L),
      rep(NA_real_, 8L),
      rep(50, 8L)
    ),
    extra = paste0("x", seq_len(32L))
  )

  res_sorted <- whep::fill_proxy_growth(
    df,
    value,
    proxy_col = c("pop", "gdp:region[w]", "global"),
    max_gap = 10,
    max_gap_linear = 2,
    max_jump = 5,
    .by = "country",
    verbose = FALSE
  )
  perm <- c(seq(2L, 32L, by = 2L), seq(1L, 31L, by = 2L))
  res_scrambled <- whep::fill_proxy_growth(
    df[perm, ],
    value,
    proxy_col = c("pop", "gdp:region[w]", "global"),
    max_gap = 10,
    max_gap_linear = 2,
    max_jump = 5,
    .by = "country",
    verbose = FALSE
  )
  res_scrambled_aligned <- res_scrambled[
    order(res_scrambled$country, res_scrambled$year),
  ]
  rownames(res_scrambled_aligned) <- NULL
  testthat::expect_equal(res_scrambled_aligned, res_sorted, tolerance = 1e-12)
  testthat::expect_false(anyNA(res_sorted$value))

  df_sm <- df[c(1:16), ]
  ord_interleaved <- as.integer(rbind(1:8, 9:16))
  sm_sorted <- whep::fill_proxy_growth(
    df_sm,
    value,
    proxy_col = "pop",
    value_smooth_window = 3L,
    .by = "country",
    verbose = FALSE
  )
  sm_inter <- whep::fill_proxy_growth(
    df_sm[ord_interleaved, ],
    value,
    proxy_col = "pop",
    value_smooth_window = 3L,
    .by = "country",
    verbose = FALSE
  )
  sm_inter_aligned <- sm_inter[order(sm_inter$country, sm_inter$year), ]
  rownames(sm_inter_aligned) <- NULL
  testthat::expect_equal(sm_inter_aligned, sm_sorted, tolerance = 1e-12)
})

testthat::test_that("interp_vec handles NaN, Inf, empty xout, and non-finite anchors identically to approx", {
  x <- c(1, 2, 3)
  y <- c(10, 20, 40)
  xout <- c(-Inf, 0, 1, 1.5, 2, 3, 4, Inf, NA_real_, NaN)

  for (rule in c(1L, 2L)) {
    for (ls in c(FALSE, TRUE)) {
      res <- whep::interp_vec(x, y, xout, log_space = ls, rule = rule)
      testthat::expect_true(is.nan(res$y[length(xout)]))
      testthat::expect_true(is.na(res$y[length(xout) - 1L]))
      testthat::expect_false(is.nan(res$y[length(xout) - 1L]))
      testthat::expect_identical(res$y[3], 10)
      testthat::expect_identical(res$y[5], 20)
      testthat::expect_identical(res$y[6], 40)
      if (rule == 2L) {
        testthat::expect_identical(res$y[1], 10)
        testthat::expect_identical(res$y[8], 40)
      } else {
        testthat::expect_true(is.na(res$y[1]))
        testthat::expect_true(is.na(res$y[8]))
      }
    }
  }

  empty <- whep::interp_vec(x, y, numeric(0), log_space = TRUE, rule = 2L)
  testthat::expect_identical(empty, list(y = numeric(0), method = character(0)))

  inf_res <- whep::interp_vec(
    c(1, 2, 3),
    c(Inf, 10, 20),
    c(1, 1.5, 2, 2.5, 3),
    log_space = TRUE
  )
  testthat::expect_identical(inf_res$y[c(1, 3, 5)], c(Inf, 10, 20))
  testthat::expect_true(is.nan(inf_res$y[2]))
  testthat::expect_equal(inf_res$y[4], sqrt(200))
  testthat::expect_identical(
    inf_res$method,
    c("linear", NA_character_, "linear", "loglinear", "linear")
  )
})

# Regression (#2014): .compute_ma_vec() zero-index drop ------------------------

testthat::test_that(".compute_ma_vec matches backward-window reference across edge cases (#2014)", {
  ma_ref <- function(vals, w) {
    n <- length(vals)
    if (n < 2L) {
      return(rep(NA_real_, n))
    }
    vapply(
      seq_len(n),
      function(k) {
        if (k == 1L) {
          return(NA_real_)
        }
        win <- vals[max(1L, k - w):(k - 1L)]
        win <- win[!is.na(win)]
        if (length(win) == 0L) NA_real_ else mean(win)
      },
      numeric(1L)
    )
  }

  # Issue #2014 reproducer (buggy zero-index drop returned 35 at positions 5-6)
  testthat::expect_equal(
    whep:::.compute_ma_vec(c(10, 20, 30, 40, 50, 60), w = 3),
    c(NA_real_, 10, 15, 20, 30, 40),
    tolerance = 1e-12
  )

  x15 <- c(12, 18, 25, 31, 14, 52, 60, 44, 39, 71, 80, 65, 90, 95, 110)
  for (w in c(1L, 2L, 3L, 5L, 20L)) {
    testthat::expect_equal(
      whep:::.compute_ma_vec(x15, w = w),
      ma_ref(x15, w = w),
      tolerance = 1e-12,
      info = paste("x15, w =", w)
    )
  }

  # Interior NA run of length >= w exercises cnt == 0 in the middle of a series
  x_int_na <- c(10, 20, NA, 40, NA, NA, NA, 80, 90, NA, 110, 120)
  for (w in c(2L, 3L, 4L)) {
    testthat::expect_equal(
      whep:::.compute_ma_vec(x_int_na, w = w),
      ma_ref(x_int_na, w = w),
      tolerance = 1e-12,
      info = paste("interior NA, w =", w)
    )
  }

  x_lead_na <- c(NA_real_, NA_real_, 10, 20, 30, 40, 50, 60)
  for (w in c(2L, 3L, 5L)) {
    testthat::expect_equal(
      whep:::.compute_ma_vec(x_lead_na, w = w),
      ma_ref(x_lead_na, w = w),
      tolerance = 1e-12,
      info = paste("leading NA, w =", w)
    )
  }

  testthat::expect_identical(
    whep:::.compute_ma_vec(rep(NA_real_, 6L), w = 3),
    rep(NA_real_, 6L)
  )
  testthat::expect_identical(
    whep:::.compute_ma_vec(c(NA, NA, NA, NA), w = 2),
    rep(NA_real_, 4L)
  )

  testthat::expect_identical(
    whep:::.compute_ma_vec(numeric(0), w = 3),
    numeric(0)
  )
  testthat::expect_identical(
    whep:::.compute_ma_vec(42, w = 3),
    NA_real_
  )
  testthat::expect_equal(
    whep:::.compute_ma_vec(c(10, 20), w = 3),
    c(NA_real_, 10),
    tolerance = 1e-12
  )
})

testthat::test_that("fill_proxy_growth with proxy_smooth_window = 3 produces exact growth rates over 10 years (#2014)", {
  # Proxy 10..100 over 2000..2009 has backward 3-year means
  # NA, 10, 15, 20, 30, 40, 50, 60, 70, 80.
  expected_growth <- c(
    NA_real_,
    NA_real_,
    5 / 10,
    5 / 15,
    10 / 20,
    10 / 30,
    10 / 40,
    10 / 50,
    10 / 60,
    10 / 70
  )
  expected_vals <- c(NA_real_, 100, 150, 200, 300, 400, 500, 600, 700, 800)

  df_single <- tibble::tibble(
    year = 2000L:2009L,
    value = c(NA_real_, 100, rep(NA_real_, 8L)),
    proxy = seq(10, 100, by = 10)
  )

  res_single <- whep::fill_proxy_growth(
    df_single,
    value_col = value,
    proxy_col = "proxy",
    proxy_smooth_window = 3L,
    output_format = "detailed",
    verbose = FALSE
  )

  testthat::expect_equal(
    res_single$growth_1_proxy,
    expected_growth,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res_single$value,
    expected_vals,
    tolerance = 1e-12
  )

  # Grouped fast path when spec group matches .by
  df_grouped <- tibble::tibble(
    country = rep(c("ESP", "FRA"), each = 10L),
    year = rep(2000L:2009L, 2L),
    value = c(
      NA_real_,
      100,
      rep(NA_real_, 8L),
      NA_real_,
      200,
      rep(NA_real_, 8L)
    ),
    proxy = c(seq(10, 100, by = 10), seq(20, 200, by = 20))
  )

  res_grouped <- whep::fill_proxy_growth(
    df_grouped,
    value_col = value,
    proxy_col = "proxy:country",
    .by = "country",
    proxy_smooth_window = 3L,
    output_format = "detailed",
    verbose = FALSE
  )

  esp <- res_grouped |>
    dplyr::filter(.data$country == "ESP") |>
    dplyr::arrange(.data$year)
  fra <- res_grouped |>
    dplyr::filter(.data$country == "FRA") |>
    dplyr::arrange(.data$year)

  testthat::expect_equal(
    esp$growth_1_proxy_country,
    expected_growth,
    tolerance = 1e-12
  )
  testthat::expect_equal(esp$value, expected_vals, tolerance = 1e-12)
  testthat::expect_equal(
    fra$growth_1_proxy_country,
    expected_growth,
    tolerance = 1e-12
  )
  testthat::expect_equal(fra$value, 2 * expected_vals, tolerance = 1e-12)
})

# Restricted-data provenance & 0-length guard ----------------------------------

testthat::test_that("fill_linear, fill_sum, and fill_proxy_growth carry restricted provenance (#1615)", {
  mk_rest <- function(df, drop_col = TRUE) {
    out <- whep::whep_carry_access(
      dplyr::mutate(df, data_access = "restricted")
    )
    if (drop_col) {
      out <- dplyr::select(out, -"data_access")
    }
    out
  }
  expect_restricted_guard <- function(out) {
    testthat::expect_true(inherits(out, "whep_restricted_tbl"))
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(out),
      class = "whep_restricted_publish"
    )
    agg <- dplyr::summarise(out, n = dplyr::n())
    testthat::expect_identical(whep::whep_data_access(agg), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(agg),
      class = "whep_restricted_publish"
    )
  }
  expect_unmarked_guard <- function(out) {
    testthat::expect_false(inherits(out, "whep_restricted_tbl"))
    testthat::expect_identical(whep::whep_data_access(out), "unknown")
    testthat::expect_no_error(whep::whep_assert_publishable(out))
  }

  # fill_linear: sorted/unsorted x narrow/full x 0-row x data_access col x dt
  lin_base <- tibble::tibble(
    category = c("a", "a", "a", "b", "b", "b"),
    year = c(2015L, 2016L, 2017L, 2015L, 2016L, 2017L),
    value = c(1, NA, 3, 2, NA, 6),
    extra = seq_len(6L)
  )
  lin_rest <- mk_rest(lin_base, drop_col = TRUE)
  lin_unsorted <- lin_rest[c(6L, 2L, 4L, 1L, 5L, 3L), ]
  lin_with_col <- mk_rest(lin_base, drop_col = FALSE)

  expect_restricted_guard(
    whep::fill_linear(lin_rest, value, .by = "category")
  )
  expect_restricted_guard(
    whep::fill_linear(lin_unsorted, value, .by = "category")
  )
  expect_restricted_guard(
    whep::fill_linear(
      dplyr::select(lin_rest, -"extra"),
      value,
      .by = "category"
    )
  )
  expect_restricted_guard(
    whep::fill_linear(
      dplyr::select(lin_unsorted, -"extra"),
      value,
      .by = "category"
    )
  )
  expect_restricted_guard(
    whep::fill_linear(lin_with_col, value, .by = "category")
  )
  expect_restricted_guard(
    whep::fill_linear(lin_rest[0L, ], value, .by = "category")
  )

  # Restricted & open data.table inputs: provenance preserved, caller untouched
  dt_rest <- data.table::as.data.table(lin_unsorted)
  dt_rest_snap <- data.table::copy(dt_rest)
  expect_restricted_guard(
    whep::fill_linear(dt_rest, value, .by = "category")
  )
  testthat::expect_identical(dt_rest, dt_rest_snap)

  dt_open <- data.table::as.data.table(lin_base[c(6L, 2L, 4L, 1L, 5L, 3L), ])
  dt_open_snap <- data.table::copy(dt_open)
  expect_unmarked_guard(whep::fill_linear(dt_open, value, .by = "category"))
  testthat::expect_identical(dt_open, dt_open_snap)
  expect_unmarked_guard(whep::fill_linear(lin_base, value, .by = "category"))

  # fill_sum: sorted, unsorted, 0-row, and open
  sum_base <- tibble::tibble(
    category = c("a", "a", "a", "b", "b", "b"),
    year = c(2015L, 2016L, 2017L, 2015L, 2016L, 2017L),
    value = c(1, NA, 5, 2, NA, 6),
    chg = c(0, 2, 1, 0, 1, 2)
  )
  sum_rest <- mk_rest(sum_base, drop_col = TRUE)
  sum_unsorted <- sum_rest[c(5L, 1L, 6L, 3L, 2L, 4L), ]
  expect_restricted_guard(
    whep::fill_sum(sum_rest, value, chg, .by = "category")
  )
  expect_restricted_guard(
    whep::fill_sum(sum_unsorted, value, chg, .by = "category")
  )
  expect_restricted_guard(
    whep::fill_sum(sum_rest[0L, ], value, chg, .by = "category")
  )
  expect_unmarked_guard(whep::fill_sum(sum_base, value, chg, .by = "category"))

  # fill_proxy_growth: narrow sorted/unsorted, detailed, fill_scope, 0-row, open
  pg_base <- tibble::tibble(
    country = rep("ESP", 4L),
    year = 2010L:2013L,
    gdp = c(1000, NA, NA, 1200),
    pop = c(46, 46.5, 47, 47.5),
    extra = seq_len(4L)
  )
  pg_rest <- mk_rest(pg_base, drop_col = TRUE)
  pg_unsorted <- pg_rest[c(4L, 2L, 1L, 3L), ]

  expect_restricted_guard(
    whep::fill_proxy_growth(
      pg_rest,
      gdp,
      "pop",
      .by = "country",
      verbose = FALSE
    )
  )
  expect_restricted_guard(
    whep::fill_proxy_growth(
      pg_unsorted,
      gdp,
      "pop",
      .by = "country",
      verbose = FALSE
    )
  )
  expect_restricted_guard(
    whep::fill_proxy_growth(
      pg_rest,
      gdp,
      "pop",
      .by = "country",
      output_format = "detailed",
      verbose = FALSE
    )
  )
  expect_restricted_guard(
    whep::fill_proxy_growth(
      pg_rest,
      gdp,
      "pop",
      .by = "country",
      fill_scope = rlang::quo(year >= 2011L),
      verbose = FALSE
    )
  )
  expect_restricted_guard(
    whep::fill_proxy_growth(
      pg_rest[0L, ],
      gdp,
      "pop",
      .by = "country",
      verbose = FALSE
    )
  )
  expect_restricted_guard(
    whep::fill_proxy_growth(
      pg_rest[0L, ],
      gdp,
      "pop",
      .by = "country",
      output_format = "detailed",
      verbose = FALSE
    )
  )
  expect_unmarked_guard(
    whep::fill_proxy_growth(
      pg_base,
      gdp,
      "pop",
      .by = "country",
      verbose = FALSE
    )
  )
})

testthat::test_that(".seg_rev_cummin returns numeric(0) on empty input and matches reverse cummin", {
  testthat::expect_identical(
    whep:::.seg_rev_cummin(numeric(), integer()),
    numeric(0)
  )
  testthat::expect_equal(whep:::.seg_rev_cummin(1, 1L), 1)
  testthat::expect_equal(
    whep:::.seg_rev_cummin(c(1, 0, 1, 1, 0, 1), c(1L, 1L, 1L, 2L, 2L, 2L)),
    c(0, 0, 1, 0, 0, 1)
  )
})
