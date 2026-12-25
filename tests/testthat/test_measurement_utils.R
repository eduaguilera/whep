testthat::test_that("convert_area_to_kha converts canonical units exactly", {
  fixture <- tibble::tribble(
    ~value,  ~unit,    ~expected_kha,
    1e7,     "m2",     1,
    1000,    "ha",     1,
    3,       "km2",    0.3,
    5,       "kha",    5,
    1,       "Mha",    1000,
    1000,    "acre",   0.40468564224,
    1,       "kacre",  0.40468564224,
    15000,   "mu",     1,
    3,       "wan_mu", 2,
    6e7,     "feddan", 25205
  )

  actual <- whep::convert_area_to_kha(fixture$value, fixture$unit)

  testthat::expect_type(actual, "double")
  testthat::expect_null(attributes(actual))
  testthat::expect_equal(actual, fixture$expected_kha, tolerance = 1e-15)
  testthat::expect_identical(whep::convert_area_to_kha(3, "km2"), 0.3)
  testthat::expect_identical(whep::convert_area_to_kha(15000, "mu"), 1)
  testthat::expect_identical(whep::convert_area_to_kha(3, "wan_mu"), 2)
})

testthat::test_that("convert_area_to_kha matches Global parity fixtures", {
  # Parity against audited Global/irrigation-types canonical fixtures.
  testthat::expect_identical(whep::convert_area_to_kha(1000, "ha"), 1)
  testthat::expect_identical(whep::convert_area_to_kha(5, "kha"), 5)
  testthat::expect_identical(whep::convert_area_to_kha(1, "Mha"), 1000)
  testthat::expect_identical(whep::convert_area_to_kha(15000, "mu"), 1)

  acre_kha <- whep::convert_area_to_kha(1000, "acre")
  testthat::expect_lt(abs(acre_kha - 0.404686), 0.001)

  wan_mu_kha <- whep::convert_area_to_kha(1, "wan_mu")
  testthat::expect_equal(wan_mu_kha, 2 / 3, tolerance = 1e-15)
  testthat::expect_gt(wan_mu_kha, 0.5)
  testthat::expect_lt(wan_mu_kha, 0.8)

  feddan_kha <- whep::convert_area_to_kha(1000, "feddan")
  testthat::expect_lt(abs(feddan_kha - 0.42), 0.01)

  vec_res <- whep::convert_area_to_kha(c(1, 5, 1000), c("Mha", "kha", "ha"))
  testthat::expect_identical(vec_res, c(1000, 5, 1))

  # Share units are refused loudly instead of silently returning NA.
  testthat::expect_error(
    whep::convert_area_to_kha(50, "%"),
    class = "whep_error_measurement_unit"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(0.5, "share"),
    class = "whep_error_measurement_unit"
  )
})

testthat::test_that("convert_area_to_kha preserves special values", {
  values <- c(0, -0, -250, NA_real_, Inf, -Inf, NaN)
  result <- whep::convert_area_to_kha(values, "ha")

  testthat::expect_identical(result[1], 0)
  testthat::expect_identical(result[2], 0)
  testthat::expect_identical(result[3], -0.25)
  testthat::expect_true(is.na(result[4]) && !is.nan(result[4]))
  testthat::expect_identical(result[5], Inf)
  testthat::expect_identical(result[6], -Inf)
  testthat::expect_true(is.nan(result[7]))

  # Integer and all-missing logical vectors are accepted and cast to double.
  testthat::expect_identical(
    whep::convert_area_to_kha(c(1000L, NA_integer_), "ha"),
    c(1, NA_real_)
  )
  testthat::expect_identical(
    whep::convert_area_to_kha(NA, "ha"),
    NA_real_
  )
  testthat::expect_identical(
    whep::convert_area_to_kha(c(NA, NA), c("ha", "kha")),
    c(NA_real_, NA_real_)
  )
})

testthat::test_that("convert_area_to_kha handles empty and scalar inputs", {
  testthat::expect_identical(
    whep::convert_area_to_kha(double(), "ha"),
    double()
  )
  testthat::expect_identical(
    whep::convert_area_to_kha(integer(), character()),
    double()
  )
  testthat::expect_identical(
    whep::convert_area_to_kha(1000, c("ha", "kha", "Mha")),
    c(1, 1000, 1e6)
  )

  # Even with zero-length value, invalid unit still aborts loudly.
  testthat::expect_error(
    whep::convert_area_to_kha(double(), "unknown"),
    class = "whep_error_measurement_unit"
  )
})

testthat::test_that("convert_area_to_kha aborts on bad units and shapes", {
  # Missing required arguments.
  testthat::expect_error(
    whep::convert_area_to_kha(unit = "ha"),
    class = "whep_error_measurement_input"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(1000),
    class = "whep_error_measurement_unit"
  )

  # Unsupported, non-canonical, empty, or NA unit codes.
  bad_units <- list(
    "HA",
    "mha",
    "1000 ha",
    "acres",
    "hectares",
    "ha ",
    "",
    NA_character_,
    c("ha", NA_character_),
    c("ha", "bogus"),
    c("bad1", "bad2"),
    factor("ha"),
    1,
    NA,
    NULL
  )
  for (u in bad_units) {
    testthat::expect_error(
      whep::convert_area_to_kha(1000, u),
      class = "whep_error_measurement_unit"
    )
  }

  # Invalid value types.
  bad_values <- list(
    "1000",
    TRUE,
    c(TRUE, NA),
    logical(),
    as.Date("2020-01-01"),
    factor("1"),
    list(1000),
    NULL
  )
  for (v in bad_values) {
    testthat::expect_error(
      whep::convert_area_to_kha(v, "ha"),
      class = "whep_error_measurement_input"
    )
  }

  # Ambiguous shapes: matrices, arrays, data frames, mismatched lengths.
  testthat::expect_error(
    whep::convert_area_to_kha(matrix(1:4, nrow = 2), "ha"),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(array(1:3, dim = 3L), "ha"),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(1000, matrix("ha", nrow = 1)),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(tibble::tibble(x = 1), "ha"),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(c(1, 2, 3), c("ha", "kha")),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(1000, character()),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(c(1000, 2000), character()),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(double(), c("ha", "kha")),
    class = "whep_error_measurement_shape"
  )
})

testthat::test_that("convert_to_share converts scales and matches Global", {
  fixture <- tibble::tribble(
    ~value, ~unit,        ~expected_share,
    50,     "%",          0.5,
    100,    "percent",    1.0,
    0,      "%",          0,
    57,     "percent",    0.57,
    0.75,   "share",      0.75,
    0.5,    "fraction",   0.5,
    1,      "ratio",      1,
    0.25,   "proportion", 0.25
  )

  actual <- whep::convert_to_share(fixture$value, fixture$unit)

  testthat::expect_type(actual, "double")
  testthat::expect_null(attributes(actual))
  testthat::expect_identical(actual, fixture$expected_share)

  vec_res <- whep::convert_to_share(c(50, 0.75, 100), c("%", "share", "%"))
  testthat::expect_identical(vec_res, c(0.5, 0.75, 1.0))

  # Scalar value broadcast across multiple share units.
  testthat::expect_identical(
    whep::convert_to_share(1, c("%", "fraction")),
    c(0.01, 1)
  )
})

testthat::test_that("convert_to_share preserves NA and extreme values", {
  values <- c(-5, 0, 120, NA_real_, Inf, -Inf, NaN)
  result <- whep::convert_to_share(values, "percent")

  testthat::expect_identical(result[1], -0.05)
  testthat::expect_identical(result[2], 0)
  testthat::expect_identical(result[3], 1.2)
  testthat::expect_true(is.na(result[4]) && !is.nan(result[4]))
  testthat::expect_identical(result[5], Inf)
  testthat::expect_identical(result[6], -Inf)
  testthat::expect_true(is.nan(result[7]))

  # Fraction out-of-range values are never clipped or renormalized.
  testthat::expect_identical(
    whep::convert_to_share(c(-0.2, 1.5), "share"),
    c(-0.2, 1.5)
  )
  testthat::expect_identical(whep::convert_to_share(NA, "%"), NA_real_)
  testthat::expect_identical(whep::convert_to_share(double(), "%"), double())
  testthat::expect_identical(
    whep::convert_to_share(double(), character()),
    double()
  )
})

testthat::test_that("convert_to_share aborts on bad units and shapes", {
  testthat::expect_error(
    whep::convert_to_share(unit = "%"),
    class = "whep_error_measurement_input"
  )
  testthat::expect_error(
    whep::convert_to_share(50),
    class = "whep_error_measurement_unit"
  )

  # Area units and non-canonical aliases abort loudly.
  bad_units <- list(
    "ha",
    "kha",
    "pct",
    "PERCENT",
    " %",
    "",
    NA_character_,
    c("%", "ha"),
    factor("%")
  )
  for (u in bad_units) {
    testthat::expect_error(
      whep::convert_to_share(50, u),
      class = "whep_error_measurement_unit"
    )
  }

  testthat::expect_error(
    whep::convert_to_share(double(), "ha"),
    class = "whep_error_measurement_unit"
  )
  testthat::expect_error(
    whep::convert_to_share("50", "%"),
    class = "whep_error_measurement_input"
  )
  testthat::expect_error(
    whep::convert_to_share(TRUE, "%"),
    class = "whep_error_measurement_input"
  )
  testthat::expect_error(
    whep::convert_to_share(c(50, 60, 70), c("%", "share")),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_to_share(matrix(c(50, 60), nrow = 1), "%"),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_to_share(50, character()),
    class = "whep_error_measurement_shape"
  )
})

testthat::test_that("check_numeric_bounds returns empty tibble if clean", {
  data <- tibble::tibble(
    area_kha = c(0, 1.5, NA_real_),
    share = c(0, 0.5, 1),
    count = c(0L, 10L, 20L)
  )
  rules <- tibble::tribble(
    ~column,    ~lower, ~upper,
    "area_kha", 0,      NA,
    "share",    0,      1,
    "count",    0,      100
  )

  diag <- whep::check_numeric_bounds(data, rules)

  testthat::expect_s3_class(diag, "tbl_df")
  testthat::expect_identical(nrow(diag), 0L)
  testthat::expect_identical(
    names(diag),
    c("row", "column", "rule", "value", "lower", "upper", "severity", "detail")
  )
  testthat::expect_type(diag$row, "integer")
  testthat::expect_type(diag$column, "character")
  testthat::expect_type(diag$rule, "character")
  testthat::expect_type(diag$value, "double")
  testthat::expect_type(diag$lower, "double")
  testthat::expect_type(diag$upper, "double")
  testthat::expect_type(diag$severity, "character")
  testthat::expect_type(diag$detail, "character")
})

testthat::test_that("check_numeric_bounds diagnoses without mutating", {
  data <- tibble::tibble(
    area_kha = c(0, -10, NA_real_, Inf, -Inf, NaN),
    share = c(0, 1, -0.01, 1.05, NA_real_, NaN)
  )
  original <- data

  rules <- tibble::tribble(
    ~column,    ~lower, ~upper, ~allow_na, ~severity,
    "area_kha", 0,      NA,     FALSE,     "error",
    "share",    0,      1,      TRUE,      "warning"
  )

  diag <- whep::check_numeric_bounds(data, rules)

  # Input data is untouched.
  testthat::expect_identical(data, original)

  # Exact expected rows in rule order then ascending row order.
  testthat::expect_identical(
    diag$column,
    c(
      "area_kha",
      "area_kha",
      "area_kha",
      "area_kha",
      "area_kha",
      "share",
      "share",
      "share"
    )
  )
  testthat::expect_identical(diag$row, c(2L, 3L, 4L, 5L, 6L, 3L, 4L, 6L))
  testthat::expect_identical(
    diag$rule,
    c(
      "below_lower",
      "missing_value",
      "nonfinite_value",
      "nonfinite_value",
      "nan_value",
      "below_lower",
      "above_upper",
      "nan_value"
    )
  )
  testthat::expect_identical(
    diag$severity,
    c(rep("error", 5L), rep("warning", 3L))
  )
  testthat::expect_identical(diag$value[1], -10)
  testthat::expect_true(is.na(diag$value[2]) && !is.nan(diag$value[2]))
  testthat::expect_identical(diag$value[3], Inf)
  testthat::expect_identical(diag$value[4], -Inf)
  testthat::expect_true(is.nan(diag$value[5]))
  testthat::expect_identical(diag$value[6], -0.01)
  testthat::expect_identical(diag$value[7], 1.05)
  testthat::expect_true(is.nan(diag$value[8]))

  # At most one diagnostic per (column, row) pair.
  testthat::expect_identical(
    anyDuplicated(diag[, c("column", "row")]),
    0L
  )

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_vals_in_set(
      diag,
      columns = "rule",
      set = c(
        "missing_value",
        "nan_value",
        "nonfinite_value",
        "below_lower",
        "above_upper"
      )
    )
    pointblank::expect_col_vals_in_set(
      diag,
      columns = "severity",
      set = c("error", "warning")
    )
    pointblank::expect_col_vals_not_null(
      diag,
      columns = c("row", "column", "rule", "severity", "detail")
    )
  }
})

testthat::test_that("check_numeric_bounds checks strict and point bounds", {
  data <- tibble::tibble(
    strict_col = c(-0, 0, 0.5, 1, 1.0001),
    point_col = c(4.99, 5, 5.01, 5, 5)
  )
  rules <- tibble::tribble(
    ~column,      ~lower, ~upper, ~lower_inclusive, ~upper_inclusive,
    "strict_col", 0,      1,      FALSE,            FALSE,
    "point_col",  5,      5,      TRUE,             TRUE
  )

  diag <- whep::check_numeric_bounds(data, rules)

  testthat::expect_identical(
    diag$column,
    c(
      "strict_col",
      "strict_col",
      "strict_col",
      "strict_col",
      "point_col",
      "point_col"
    )
  )
  testthat::expect_identical(diag$row, c(1L, 2L, 4L, 5L, 1L, 3L))
  testthat::expect_identical(
    diag$rule,
    c(
      "below_lower",
      "below_lower",
      "above_upper",
      "above_upper",
      "below_lower",
      "above_upper"
    )
  )
})

testthat::test_that("check_numeric_bounds handles allow_nonfinite = TRUE", {
  data <- tibble::tibble(
    open_above = c(-Inf, 0, Inf, NaN),
    closed_box = c(-Inf, 0.5, Inf, NaN)
  )
  rules <- tibble::tribble(
    ~column,      ~lower, ~upper, ~allow_nonfinite,
    "open_above", 0,      NA,     TRUE,
    "closed_box", 0,      1,      TRUE
  )

  diag <- whep::check_numeric_bounds(data, rules)

  testthat::expect_identical(
    diag$column,
    c("open_above", "closed_box", "closed_box")
  )
  testthat::expect_identical(diag$row, c(1L, 1L, 3L))
  testthat::expect_identical(
    diag$rule,
    c("below_lower", "below_lower", "above_upper")
  )
})

testthat::test_that("check_numeric_bounds handles empty and df inputs", {
  empty_data <- tibble::tibble(x = double(), y = integer())
  rules <- tibble::tibble(column = c("x", "y"), lower = c(0, 0))

  testthat::expect_identical(
    nrow(whep::check_numeric_bounds(empty_data, rules)),
    0L
  )

  # Zero-row rules returns empty diagnostic tibble.
  data <- tibble::tibble(x = c(-5, Inf, NaN))
  empty_rules <- tibble::tibble(column = character())
  testthat::expect_identical(
    nrow(whep::check_numeric_bounds(data, empty_rules)),
    0L
  )

  # Base data.frame and grouped_df inputs work without mutating inputs.
  df <- data.frame(grp = c("a", "b"), x = c(1L, -2L))
  diag_df <- whep::check_numeric_bounds(
    df,
    data.frame(column = "x", lower = 0L, stringsAsFactors = FALSE)
  )
  testthat::expect_identical(diag_df$row, 2L)
  testthat::expect_identical(diag_df$value, -2)

  grouped <- dplyr::group_by(tibble::as_tibble(df), grp)
  diag_grp <- whep::check_numeric_bounds(
    grouped,
    tibble::tibble(column = "x", lower = 0)
  )
  testthat::expect_identical(diag_grp$row, 2L)
  testthat::expect_true(dplyr::is_grouped_df(grouped))
})

testthat::test_that("check_numeric_bounds composes with ensure_columns", {
  prototype <- tibble::tibble(
    obs_id = integer(),
    area_raw = double(),
    area_unit = character(),
    share_raw = double(),
    share_unit = character()
  )
  raw_table <- tibble::tibble(
    obs_id = 1:3,
    area_raw = c(1000, -50, 2),
    area_unit = c("ha", "ha", "Mha"),
    share_raw = c(50, 120, 0.25),
    share_unit = c("%", "percent", "share")
  )

  standardized <- whep::ensure_columns(raw_table, prototype) |>
    dplyr::mutate(
      area_kha = whep::convert_area_to_kha(area_raw, area_unit),
      share = whep::convert_to_share(share_raw, share_unit)
    )

  rules <- tibble::tribble(
    ~column,    ~lower, ~upper, ~allow_na,
    "area_kha", 0,      NA,     FALSE,
    "share",    0,      1,      FALSE
  )
  diag <- whep::check_numeric_bounds(standardized, rules)

  testthat::expect_identical(standardized$area_kha, c(1, -0.05, 2000))
  testthat::expect_identical(standardized$share, c(0.5, 1.2, 0.25))
  testthat::expect_identical(diag$column, c("area_kha", "share"))
  testthat::expect_identical(diag$row, c(2L, 2L))
  testthat::expect_identical(diag$rule, c("below_lower", "above_upper"))
})

testthat::test_that("check_numeric_bounds aborts on invalid contracts", {
  data <- tibble::tibble(
    x = c(1, 2),
    y = c("a", "b"),
    d = as.Date(c("2020-01-01", "2020-01-02"))
  )

  # Missing inputs or wrong top-level containers.
  testthat::expect_error(
    whep::check_numeric_bounds(rules = tibble::tibble(column = "x")),
    class = "whep_error_measurement_input"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(data = data),
    class = "whep_error_bounds_rule"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(list(x = 1), tibble::tibble(column = "x")),
    class = "whep_error_measurement_input"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(data, list(column = "x")),
    class = "whep_error_bounds_rule"
  )

  # Duplicate or empty column names on data and rules.
  dup_data <- tibble::tibble(x = 1, x = 2, .name_repair = "minimal")
  testthat::expect_error(
    whep::check_numeric_bounds(dup_data, tibble::tibble(column = "x")),
    class = "whep_error_measurement_input"
  )
  empty_name_data <- data.frame(1, 2)
  names(empty_name_data) <- c("x", "")
  testthat::expect_error(
    whep::check_numeric_bounds(empty_name_data, tibble::tibble(column = "x")),
    class = "whep_error_measurement_input"
  )
  dup_rules <- tibble::tibble(
    column = "x",
    lower = 0,
    lower = 1,
    .name_repair = "minimal"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(data, dup_rules),
    class = "whep_error_bounds_rule"
  )

  # Invalid rule schemas and contracts.
  bad_rules <- list(
    tibble::tibble(lower = 0),
    tibble::tibble(column = "x", min = 0),
    tibble::tibble(column = NA_character_),
    tibble::tibble(column = ""),
    tibble::tibble(column = c("x", "x")),
    tibble::tibble(column = 1L),
    tibble::tibble(column = factor("x")),
    tibble::tibble(column = "x", lower = "0"),
    tibble::tibble(column = "x", lower = TRUE),
    tibble::tibble(column = character(), lower = logical()),
    tibble::tibble(column = "x", allow_na = 1),
    tibble::tibble(column = "x", allow_na = NA),
    tibble::tibble(column = "x", allow_nonfinite = NA),
    tibble::tibble(column = "x", lower_inclusive = NA),
    tibble::tibble(column = "x", upper_inclusive = NA),
    tibble::tibble(column = "x", severity = NA_character_),
    tibble::tibble(column = "x", severity = "info"),
    tibble::tibble(column = "x", lower = Inf),
    tibble::tibble(column = "x", lower = -Inf),
    tibble::tibble(column = "x", lower = NaN),
    tibble::tibble(column = "x", upper = Inf),
    tibble::tibble(column = "x", upper = NaN),
    tibble::tibble(column = "x", lower = 10, upper = 5),
    tibble::tibble(column = "x", lower = 5, upper = 5, lower_inclusive = FALSE),
    tibble::tibble(column = "x", lower = 5, upper = 5, upper_inclusive = FALSE),
    tibble::tibble(column = "x", lower = matrix(0, nrow = 1))
  )
  for (r in bad_rules) {
    testthat::expect_error(
      whep::check_numeric_bounds(data, r),
      class = "whep_error_bounds_rule"
    )
  }

  # Missing or non-numeric / non-1D columns in data (including 0-row data).
  testthat::expect_error(
    whep::check_numeric_bounds(data, tibble::tibble(column = "missing_col")),
    class = "whep_error_bounds_column"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(data, tibble::tibble(column = "y")),
    class = "whep_error_bounds_column"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(data, tibble::tibble(column = "d")),
    class = "whep_error_bounds_column"
  )
  mat_data <- tibble::tibble(m = matrix(1:4, nrow = 2))
  testthat::expect_error(
    whep::check_numeric_bounds(mat_data, tibble::tibble(column = "m")),
    class = "whep_error_bounds_column"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(
      tibble::tibble(y = character()),
      tibble::tibble(column = "y")
    ),
    class = "whep_error_bounds_column"
  )
})

testthat::test_that("fast unit matching and bounds handle special-value extremes", {
  # Multi-unit vector with invalid code late in the vector still aborts cleanly.
  units_ok <- rep(c("ha", "kha", "Mha", "km2"), 50L)
  vals <- seq_along(units_ok) * 1.5
  out_area <- whep::convert_area_to_kha(vals, units_ok)
  testthat::expect_type(out_area, "double")
  testthat::expect_null(attributes(out_area))
  testthat::expect_equal(
    out_area[1:4],
    c(1.5 / 1000, 3, 4.5 * 1000, 6 / 10),
    tolerance = 1e-15
  )

  units_bad <- units_ok
  units_bad[[199L]] <- "bogus"
  testthat::expect_error(
    whep::convert_area_to_kha(vals, units_bad),
    class = "whep_error_measurement_unit"
  )
  testthat::expect_error(
    whep::convert_to_share(vals, replace(rep("%", 200L), 180L, "pct")),
    class = "whep_error_measurement_unit"
  )

  # All-NA, all-NaN, all-Inf, all--Inf, and mixed bounds without warnings.
  df <- tibble::tibble(
    all_na = c(NA_real_, NA_real_),
    all_nan = c(NaN, NaN),
    all_inf = c(Inf, Inf),
    all_ninf = c(-Inf, -Inf),
    mixed = c(-Inf, 0)
  )
  rules <- tibble::tribble(
    ~column,    ~lower, ~upper, ~lower_inclusive, ~allow_na, ~allow_nonfinite,
    "all_na",   0,      10,     TRUE,             TRUE,      FALSE,
    "all_nan",  0,      10,     TRUE,             TRUE,      FALSE,
    "all_inf",  0,      10,     TRUE,             TRUE,      TRUE,
    "all_ninf", 0,      10,     TRUE,             TRUE,      FALSE,
    "mixed",    0,      10,     FALSE,            TRUE,      FALSE
  )
  testthat::expect_no_warning(
    diags <- whep::check_numeric_bounds(df, rules)
  )
  testthat::expect_null(attr(diags, ".internal.selfref"))
  testthat::expect_equal(
    diags$rule[diags$column == "all_na"],
    character(0L)
  )
  testthat::expect_equal(
    diags$rule[diags$column == "all_nan"],
    c("nan_value", "nan_value")
  )
  testthat::expect_equal(
    diags$rule[diags$column == "all_inf"],
    c("above_upper", "above_upper")
  )
  testthat::expect_equal(
    diags$rule[diags$column == "all_ninf"],
    c("nonfinite_value", "nonfinite_value")
  )
  testthat::expect_equal(
    diags$rule[diags$column == "mixed"],
    c("nonfinite_value", "below_lower")
  )
})
