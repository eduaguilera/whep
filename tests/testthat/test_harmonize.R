test_that("Complex harmonization (1 group) is completed successfully", {
  test_tibble_input <- tibble::tribble(
    ~item, ~measurement, ~year, ~value, ~item_code_harm, ~item_name_harm, ~type,
    "prodone", "lbs", 1900, 10, 1, "one", "simple",
    "prodtwo", "lbs", 1900, 0, 2, "two", "simple",
    "prodonetwo", "lbs", 1901, 10, 1, "one", "1:n",
    "prodonetwo", "lbs", 1901, 10, 2, "two", "1:n",
    "prodone", "lbs", 1902, 0, 1, "one", "simple",
    "prodtwo", "lbs", 1902, 10, 2, "two", "simple"
  )
  test_tibble_output <- tibble::tibble(
    item_code = c(1, 2, 1, 2, 1, 2),
    year = c(1900, 1900, 1901, 1901, 1902, 1902),
    measurement = "lbs",
    value = c(10, 0, 5, 5, 0, 10)
  )

  actual <- test_tibble_input |>
    harmonize_interpolate(measurement) |>
    dplyr::arrange(year, item_code)

  expect_equal(actual, test_tibble_output)
})


test_that("Complex harmonization (2 groups) is completed successfully", {
  test_tibble_input <- tibble::tribble(
    ~item,             ~measurement, ~country,  ~`1898`, ~`1899`, ~`1900`, ~`1901`, ~`1902`, ~`1903`, ~`1904`, ~`1905`, ~`1906`,
    "prodonetwo",      "lbs",        "usa",     NA,      NA,      NA,      NA,      NA,      20,      20,      NA,      NA,
    "prodone",         "lbs",        "usa",     NA,      5,       5,       5,       NA,      NA,      6,       6,       6,
    "prodtwo",         "lbs",        "usa",     NA,      5,       NA,      5,       NA,      NA,      4,       4,       4,
    "prodonetwo",      "lbs",        "germany", 1,       NA,      NA,      NA,      NA,      10,      10,      NA,      NA,
    "prodone",         "lbs",        "germany", NA,      NA,      5,       5,       NA,      NA,      6,       6,       6,
    "prodtwo",         "lbs",        "germany", NA,      NA,      5,       5,       NA,      NA,      4,       4,       4,
    "prodthreefour",   "lbs",        "germany", NA,      1,       10,      10,      10,      10,      10,      10,      10,
    "prodthree",       "lbs",        "germany", 3,       NA,      NA,      NA,      NA,      NA,      NA,      NA,      NA,
    "prodfour",        "lbs",        "germany", 7,       NA,      NA,      NA,      NA,      NA,      NA,      NA,      NA,
    "prodfivesix",     "lbs",        "germany", 5,       5,       5,       5,       5,       NA,      NA,      NA,      5,
    "prodfive",        "lbs",        "germany", NA,      NA,      NA,      NA,      NA,      4,       4,       4,       NA,
    "prodsix",         "lbs",        "germany", NA,      NA,      NA,      NA,      NA,      1,       1,       1,       NA,
    "prodseveneight",  "lbs",        "china",   1,       5,       5,       NA,      NA,      5,       5,       5,       5,
    "prodseven",       "lbs",        "china",   3,       NA,      NA,      3,       3,       NA,      NA,      NA,      NA,
    "prodeight",       "lbs",        "china",   2,       NA,      NA,      2,       2,       NA,      NA,      NA,      NA
  ) |>
    tidyr::pivot_longer(
      cols = starts_with("1"),
      names_to = "year",
      values_to = "value"
    ) |>
    dplyr::mutate(year = as.integer(year)) |>
    dplyr::left_join(
      tibble::tribble(
        ~item, ~item_name_harm, ~item_code_harm, ~type,
        "prodone", "one", 1, "simple",
        "prodtwo", "two", 2, "simple",
        "prodonetwo", "one", 1, "1:n",
        "prodonetwo", "two", 2, "1:n",
        "prodthreefour", "three", 3, "1:n",
        "prodthreefour", "four", 4, "1:n",
        "prodthree", "three", 3, "simple",
        "prodfour", "four", 4, "simple",
        "prodfivesix", "five", 5, "1:n",
        "prodfivesix", "six", 6, "1:n",
        "prodfive", "five", 5, "simple",
        "prodsix", "six", 6, "simple",
        "prodseveneight", "seven", 7, "1:n",
        "prodseveneight", "eight", 8, "1:n",
        "prodseven", "seven", 7, "simple",
        "prodeight", "eight", 8, "simple",
        "prodnineten", "nine", 9, "1:n",
        "prodnineten", "ten", 10, "1:n"
      ),
      by = c("item"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(is.na(value) == 0)

  actual <- test_tibble_input |>
    harmonize_interpolate(measurement, country) |>
    dplyr::arrange(year, item_code)

  # Snapshot the harmonized result. On first run the snapshot will be
  # recorded; review and commit the generated snapshot file under
  # `tests/testthat/_snaps/`.
  testthat::expect_snapshot_value(actual, style = "json2")
})

# Test simple harmonization
test_that("Simple harmonization (0 groups) is completed successfully", {
  test_tibble_input <- tibble::tribble(
    ~item, ~`1899`, ~`1900`, ~`1902`,
    "prodone", 5, 5, 5,
    "prodtwo", 2, 2, 2,
    "prodtwotwo", 3, 3, 3
  ) |>
    tidyr::pivot_longer(
      cols = starts_with("1"),
      names_to = "year",
      values_to = "value"
    ) |>
    dplyr::mutate(year = as.integer(year)) |>
    dplyr::left_join(
      tibble::tribble(
        ~item, ~item_name_harm, ~item_code_harm, ~type,
        "prodone", "one", 1, "simple",
        "prodtwo", "two", 2, "simple",
        "prodtwotwo", "two", 2, "simple"
      ),
      by = c("item"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(is.na(value) == 0)

  test_tibble_output <- tibble::tribble(
    ~item_code, ~year, ~value,
    1,          1899,  5,
    1,          1900,  5,
    1,          1902,  5,
    2,          1899,  5,
    2,          1900,  5,
    2,          1902,  5
  )

  actual <- test_tibble_input |>
    harmonize_interpolate()

  expect_equal(actual, test_tibble_output)
})


# Test missing group members

test_that("Complex harmonization (1 group, missing member) is failed successfully", {
  test_tibble_input <- tibble::tribble(
    ~item, ~`1901`, ~`1902`,
    "prodonetwo", NA, 20,
    "prodone", 5, NA
  ) |>
    tidyr::pivot_longer(
      cols = starts_with("1"),
      names_to = "year",
      values_to = "value"
    ) |>
    dplyr::mutate(year = as.integer(year)) |>
    dplyr::left_join(
      tibble::tribble(
        ~item, ~item_name_harm, ~item_code_harm, ~type,
        "prodone", "one", 1, "simple",
        "prodonetwo", "two", 2, "1:n",
        "prodonetwo", "one", 1, "1:n"
      ),
      by = c("item"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(is.na(value) == 0)

  testthat::expect_error(
    harmonize_interpolate(harmonize_interpolate(test_tibble_input)),
    "prodonetwo"
  )
})

# harmonize_simple -------------------------------------------------------------

test_that("harmonize_simple sums N:1 mappings per year", {
  testthat::skip_if_not_installed("pointblank")
  input <- tibble::tribble(
    ~item_code_harm, ~year, ~value, ~type,
    1, 2000, 4, "simple",
    1, 2000, 6, "simple",
    2, 2000, 3, "simple",
    2, 2001, 7, "simple"
  )

  result <- input |> harmonize_simple()

  result |>
    pointblank::expect_col_vals_not_null(value) |>
    pointblank::expect_col_vals_equal(
      value,
      c(10, 3, 7)
    )
})

test_that("harmonize_simple ignores non-simple rows", {
  testthat::skip_if_not_installed("pointblank")
  input <- tibble::tribble(
    ~item_code_harm, ~year, ~value, ~type,
    1, 2000, 10, "simple",
    1, 2000, 99, "1:n",
    2, 2000, 5, "simple"
  )

  result <- input |> harmonize_simple()

  result |>
    pointblank::expect_col_vals_equal(
      value,
      c(10, 5)
    )
})

test_that("harmonize_simple respects grouping columns", {
  testthat::skip_if_not_installed("pointblank")
  input <- tibble::tribble(
    ~item_code_harm, ~year, ~value, ~type, ~country,
    1, 2000, 4, "simple", "usa",
    1, 2000, 6, "simple", "usa",
    1, 2000, 9, "simple", "germany"
  )

  result <- input |>
    harmonize_simple(country) |>
    dplyr::arrange(country)

  result |>
    pointblank::expect_col_exists(
      columns = c("item_code_harm", "year", "value", "country")
    ) |>
    pointblank::expect_col_vals_equal(
      value,
      c(9, 10)
    )
})

test_that("harmonize_simple handles NA values via na.rm", {
  testthat::skip_if_not_installed("pointblank")
  input <- tibble::tribble(
    ~item_code_harm, ~year, ~value, ~type,
    1, 2000, 5, "simple",
    1, 2000, NA, "simple",
    2, 2000, 3, "simple"
  )

  result <- input |> harmonize_simple()

  result |>
    pointblank::expect_col_vals_equal(
      value,
      c(5, 3)
    )
})

# harmonize_interpolate share interpolation ------------------------------------

test_that("harmonize_interpolate interpolates shares linearly", {
  # Year 2000: shares are 60/40. Year 2002: shares are 80/20.
  # Year 2001 should interpolate to 70/30.
  input <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "rice", 2, 2000, 4, "simple",
    "wheatrice", 1, 2001, 10, "1:n",
    "wheatrice", 2, 2001, 10, "1:n",
    "wheat", 1, 2002, 8, "simple",
    "rice", 2, 2002, 2, "simple"
  )

  result <- input |>
    harmonize_interpolate() |>
    dplyr::filter(year == 2001) |>
    dplyr::arrange(item_code)

  result |>
    dplyr::pull(value) |>
    expect_equal(c(7, 3))
})

test_that("1:n split conserves mass in a partially observed year", {
  # Harm set {1, 2, 3}. Years 2000 and 2002 are fully observed; 2001
  # only observes members 1 and 2 (member 3's simple value is
  # missing), so member 3's share is interpolated. Without
  # renormalization the shares in 2001 sum to more than 1, inflating
  # the 1:n split. The total mass in 2001 must equal the simple input
  # (10 + 10) plus the single 1:n observation (30), i.e. 50.
  input <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 10, "simple",
    "rice", 2, 2000, 10, "simple",
    "barley", 3, 2000, 10, "simple",
    "wheat", 1, 2001, 10, "simple",
    "rice", 2, 2001, 10, "simple",
    "wheatricebarley", 1, 2001, 30, "1:n",
    "wheatricebarley", 2, 2001, 30, "1:n",
    "wheatricebarley", 3, 2001, 30, "1:n",
    "wheat", 1, 2002, 10, "simple",
    "rice", 2, 2002, 10, "simple",
    "barley", 3, 2002, 10, "simple"
  )

  result <- input |>
    whep::harmonize_interpolate() |>
    dplyr::filter(year == 2001)

  result |>
    dplyr::pull(value) |>
    sum() |>
    expect_equal(50)
})

test_that("an NA 1:n value keeps the observed simple value", {
  # 2001 has a real observation for item 1 (7) and an unusable 1:n row
  # whose value is missing. Summing the missing value into the cell used
  # to turn the observed 7 into NA (#203); the 1:n contribution must be
  # dropped with a warning and the observation kept.
  input <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "rice", 2, 2000, 4, "simple",
    "wheat", 1, 2001, 7, "simple",
    "wheatrice", 1, 2001, NA, "1:n",
    "wheatrice", 2, 2001, NA, "1:n",
    "wheat", 1, 2002, 8, "simple",
    "rice", 2, 2002, 2, "simple"
  )

  testthat::expect_warning(
    result <- whep::harmonize_interpolate(input),
    class = "whep_harmonize_unusable_split"
  )

  result |>
    dplyr::filter(year == 2001) |>
    dplyr::pull(value) |>
    expect_equal(7)

  # No other cell may be touched, and none may become missing.
  result |>
    dplyr::arrange(year, item_code) |>
    dplyr::pull(value) |>
    expect_equal(c(6, 4, 7, 8, 2))
})

test_that("unfillable value shares do not poison harmonized cells", {
  # Every year of the group totals zero, so all shares are NaN and
  # `fill_linear()` has nothing to interpolate from. The 1:n mass cannot
  # be split, but the cell must stay a number rather than NaN.
  input <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 0, "simple",
    "rice", 2, 2000, 0, "simple",
    "wheat", 1, 2001, 0, "simple",
    "rice", 2, 2001, 0, "simple",
    "wheatrice", 1, 2001, 20, "1:n",
    "wheatrice", 2, 2001, 20, "1:n"
  )

  testthat::expect_warning(
    result <- whep::harmonize_interpolate(input),
    class = "whep_harmonize_unusable_split"
  )

  result |>
    dplyr::pull(value) |>
    is.na() |>
    any() |>
    expect_false()
})

test_that("harmonize_interpolate is silent when every split is valued", {
  input <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "rice", 2, 2000, 4, "simple",
    "wheatrice", 1, 2001, 10, "1:n",
    "wheatrice", 2, 2001, 10, "1:n"
  )

  testthat::expect_no_warning(whep::harmonize_interpolate(input))
})

test_that("harmonize_interpolate preserves simple values unchanged", {
  input <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "rice", 2, 2000, 4, "simple",
    "wheatrice", 1, 2001, 10, "1:n",
    "wheatrice", 2, 2001, 10, "1:n",
    "wheat", 1, 2002, 8, "simple",
    "rice", 2, 2002, 2, "simple"
  )

  result <- input |>
    harmonize_interpolate() |>
    dplyr::filter(year != 2001) |>
    dplyr::arrange(year, item_code)

  result |>
    dplyr::pull(value) |>
    expect_equal(c(6, 4, 8, 2))
})

test_that("harmonize handles empty inputs, dt immutability, and access", {
  empty_in <- tibble::tibble(
    item = character(),
    item_code_harm = double(),
    year = integer(),
    value = double(),
    type = character(),
    country = character()
  )
  res_emp <- whep::harmonize_simple(empty_in, country)
  expect_identical(nrow(res_emp), 0L)
  expect_named(res_emp, c("item_code_harm", "year", "country", "value"))
  expect_null(attr(res_emp, ".internal.selfref"))

  res_int_emp <- suppressMessages(whep::harmonize_interpolate(
    empty_in,
    country
  ))
  expect_identical(nrow(res_int_emp), 0L)
  expect_named(res_int_emp, c("item_code", "year", "country", "value"))

  dt_in <- data.table::data.table(
    item = c("wheat", "rice", "wheatrice", "wheatrice", "wheat", "rice"),
    item_code_harm = c(1, 2, 1, 2, 1, 2),
    year = c(2000L, 2000L, 2001L, 2001L, 2002L, 2002L),
    value = c(6, 4, 10, 10, 8, 2),
    type = c("simple", "simple", "1:n", "1:n", "simple", "simple"),
    country = rep("usa", 6L)
  )
  snap_dt <- serialize(dt_in, NULL)
  out_s <- whep::harmonize_simple(dt_in, country)
  out_i <- whep::harmonize_interpolate(dt_in, country)
  expect_identical(serialize(dt_in, NULL), snap_dt)
  expect_null(attr(out_s, ".internal.selfref"))
  expect_null(attr(out_i, ".internal.selfref"))
  snap_s <- serialize(out_s, NULL)
  snap_i <- serialize(out_i, NULL)
  data.table::setorderv(dt_in, "year", order = -1L)
  expect_identical(serialize(out_s, NULL), snap_s)
  expect_identical(serialize(out_i, NULL), snap_i)

  r_in <- whep::whep_carry_access(
    tibble::as_tibble(dt_in),
    tibble::tibble(data_access = "restricted")
  )
  r_s <- whep::harmonize_simple(r_in, country)
  r_i <- whep::harmonize_interpolate(r_in, country)
  expect_s3_class(r_s, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(r_s), "restricted")
  expect_s3_class(r_i, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(r_i), "restricted")
})

# Input validation & schema contracts ------------------------------------------

test_that("harmonize functions abort cleanly on non-df and missing columns", {
  valid_df <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type, ~country,
    "wheat", 1, 2000, 6, "simple", "usa",
    "rice", 2, 2000, 4, "simple", "usa",
    "wheatrice", 1, 2001, 10, "1:n", "usa",
    "wheatrice", 2, 2001, 10, "1:n", "usa"
  )

  expect_error(
    whep::harmonize_simple(NULL),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_simple(list(a = 1)),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_interpolate(NULL),
    class = "whep_harmonize_invalid_input"
  )

  for (col in c("item_code_harm", "year", "value", "type")) {
    bad_df <- valid_df[, setdiff(names(valid_df), col), drop = FALSE]
    expect_error(
      whep::harmonize_simple(bad_df),
      class = "whep_harmonize_invalid_input"
    )
  }

  for (col in c("item", "item_code_harm", "year", "value", "type")) {
    bad_df <- valid_df[, setdiff(names(valid_df), col), drop = FALSE]
    expect_error(
      whep::harmonize_interpolate(bad_df),
      class = "whep_harmonize_invalid_input"
    )
  }

  simple_no_item <- valid_df[
    valid_df$type == "simple",
    setdiff(names(valid_df), "item"),
    drop = FALSE
  ]
  expect_error(
    whep::harmonize_interpolate(simple_no_item),
    class = "whep_harmonize_invalid_input"
  )

  char_val <- dplyr::mutate(valid_df, value = as.character(.data$value))
  expect_error(
    whep::harmonize_simple(char_val),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_interpolate(char_val),
    class = "whep_harmonize_invalid_input"
  )

  char_yr <- dplyr::mutate(valid_df, year = as.character(.data$year))
  expect_error(
    whep::harmonize_interpolate(char_yr),
    class = "whep_harmonize_invalid_input"
  )

  dup_names <- structure(
    list(
      item_code_harm = c(1, 2),
      year = c(2000, 2000),
      value = c(6, 4),
      type = c("simple", "simple"),
      country = c("usa", "usa"),
      country = c("deu", "deu")
    ),
    class = "data.frame",
    row.names = c(NA, -2L)
  )
  expect_error(
    whep::harmonize_simple(dup_names, country),
    class = "whep_harmonize_invalid_input"
  )
})

test_that("extra grouping columns are validated and grouped_df consistent", {
  df <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type, ~country, ~measurement,
    "wheat", 1, 2000, 6, "simple", "usa", "t",
    "rice", 2, 2000, 4, "simple", "usa", "t",
    "wheat", 1, 2000, 2, "simple", "deu", "t",
    "rice", 2, 2000, 8, "simple", "deu", "t",
    "wheatrice", 1, 2001, 10, "1:n", "usa", "t",
    "wheatrice", 2, 2001, 10, "1:n", "usa", "t"
  )

  expect_error(
    whep::harmonize_simple(df, nonexistent_col),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_simple(df, "nonexistent_col"),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_simple(df[0L, ], nonexistent_col),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_interpolate(df, nonexistent_col),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_simple(df, ctry = country),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_simple(df, c(ctry = country)),
    class = "whep_harmonize_invalid_input"
  )

  df_g <- dplyr::group_by(df, .data$country)
  expect_no_message(
    s_tidy <- whep::harmonize_simple(df_g, dplyr::all_of("measurement"))
  )
  s_bare <- whep::harmonize_simple(df_g, measurement)
  expect_identical(s_tidy, s_bare)
  expect_named(s_tidy, c("item_code_harm", "year", "measurement", "value"))

  expect_no_message(
    s_empty_tidy <- whep::harmonize_simple(
      df_g[0L, ],
      dplyr::all_of("measurement")
    )
  )
  expect_identical(
    s_empty_tidy,
    whep::harmonize_simple(df_g[0L, ], measurement)
  )

  expect_no_message(
    i_tidy <- whep::harmonize_interpolate(df_g, dplyr::all_of("measurement"))
  )
  i_bare <- whep::harmonize_interpolate(df_g, measurement)
  expect_identical(i_tidy, i_bare)
  expect_named(i_tidy, c("item_code", "year", "measurement", "value"))
})

test_that("grouping column collisions are prevented without mass inflation", {
  df <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "rice", 2, 2000, 4, "simple",
    "wheatrice", 1, 2001, 10, "1:n",
    "wheatrice", 2, 2001, 10, "1:n",
    "wheat", 1, 2002, 8, "simple",
    "rice", 2, 2002, 2, "simple"
  )

  expect_error(
    whep::harmonize_simple(df, value),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_interpolate(df, value),
    class = "whep_harmonize_invalid_input"
  )

  df_ic <- dplyr::mutate(df, item_code = 99)
  expect_error(
    whep::harmonize_interpolate(df_ic, item_code),
    class = "whep_harmonize_invalid_input"
  )
  expect_error(
    whep::harmonize_interpolate(
      df_ic[df_ic$type == "simple", ],
      item_code
    ),
    class = "whep_harmonize_invalid_input"
  )

  ref <- whep::harmonize_interpolate(df)
  expect_identical(whep::harmonize_interpolate(df, year), ref)
  expect_identical(whep::harmonize_interpolate(df, item_code_harm), ref)

  scratch_cols <- c(
    "value_share",
    "source_value_share",
    "start_year",
    "end_year",
    ".expected_n",
    ".obs_n",
    "N"
  )
  for (nm in scratch_cols) {
    df_sc <- df
    df_sc[[nm]] <- "grpA"
    out_sc <- whep::harmonize_interpolate(df_sc, dplyr::all_of(nm))
    expect_named(out_sc, c("item_code", "year", nm, "value"))
    expect_equal(
      sum(out_sc$value[out_sc$year == 2001]),
      10
    )
    expect_equal(
      out_sc |>
        dplyr::filter(.data$year == 2001) |>
        dplyr::arrange(.data$item_code) |>
        dplyr::pull(.data$value),
      c(7, 3)
    )
  }
})

# Numeric overflow, non-finite years, and non-finite shares --------------------

test_that("integer overflow in sums promotes cleanly without warnings", {
  df_ov <- tibble::tibble(
    item_code_harm = c(1L, 1L),
    year = c(2000L, 2000L),
    value = c(2000000000L, 2000000000L),
    type = c("simple", "simple")
  )
  expect_no_warning(res_ov <- whep::harmonize_simple(df_ov))
  expect_identical(res_ov$value, 4000000000)

  df_no_ov <- tibble::tibble(
    item_code_harm = c(1L, 2L),
    year = c(2000L, 2000L),
    value = c(2000000000L, 1000000000L),
    type = c("simple", "simple")
  )
  expect_no_warning(res_no_ov <- whep::harmonize_simple(df_no_ov))
  expect_identical(res_no_ov$value, c(2000000000L, 1000000000L))

  df_ov_i <- tibble::tibble(
    item = c("w1", "w2", "r", "wr", "wr"),
    item_code_harm = c(1L, 1L, 2L, 1L, 2L),
    year = c(2000L, 2000L, 2000L, 2001L, 2001L),
    value = c(2000000000L, 2000000000L, 1000000000L, 500L, 500L),
    type = c("simple", "simple", "simple", "1:n", "1:n")
  )
  expect_no_warning(res_ov_i <- whep::harmonize_interpolate(df_ov_i))
  expect_equal(
    res_ov_i |>
      dplyr::filter(.data$year == 2001) |>
      dplyr::arrange(.data$item_code) |>
      dplyr::pull(.data$value),
    c(400, 100)
  )
})

test_that("non-finite years, large finite years, and huge spans do not crash", {
  df_na_yr <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, NA_real_, 6, "simple",
    "rice", 2, NA_real_, 4, "simple",
    "wheatrice", 1, NA_real_, 10, "1:n",
    "wheatrice", 2, NA_real_, 10, "1:n"
  )
  expect_error(
    whep::harmonize_interpolate(df_na_yr),
    class = "whep_harmonize_incomplete_group"
  )

  df_inf_yr <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "rice", 2, 2000, 4, "simple",
    "wheatrice", 1, Inf, 10, "1:n",
    "wheatrice", 2, Inf, 10, "1:n",
    "wheat", 1, 2002, 8, "simple",
    "rice", 2, 2002, 2, "simple"
  )
  expect_warning(
    res_inf_yr <- whep::harmonize_interpolate(df_inf_yr),
    class = "whep_harmonize_unusable_split"
  )
  expect_equal(
    res_inf_yr |>
      dplyr::arrange(.data$year, .data$item_code) |>
      dplyr::pull(.data$value),
    c(6, 4, 8, 2)
  )

  df_big_yr <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 1e10, 6, "simple",
    "rice", 2, 1e10, 4, "simple",
    "wheatrice", 1, 1e10 + 1, 10, "1:n",
    "wheatrice", 2, 1e10 + 1, 10, "1:n",
    "wheat", 1, 1e10 + 2, 8, "simple",
    "rice", 2, 1e10 + 2, 2, "simple"
  )
  expect_no_warning(res_big_yr <- whep::harmonize_interpolate(df_big_yr))
  expect_equal(
    res_big_yr |>
      dplyr::filter(.data$year == 1e10 + 1) |>
      dplyr::arrange(.data$item_code) |>
      dplyr::pull(.data$value),
    c(7, 3)
  )

  df_huge_span <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, -2e9, 6, "simple",
    "rice", 2, -2e9, 4, "simple",
    "wheatrice", 1, 0, 10, "1:n",
    "wheatrice", 2, 0, 10, "1:n",
    "wheat", 1, 2e9, 8, "simple",
    "rice", 2, 2e9, 2, "simple"
  )
  expect_error(
    whep::harmonize_interpolate(df_huge_span),
    class = "whep_harmonize_year_span"
  )
})

test_that("zero-sum cancellation and non-finite inputs never emit Inf shares", {
  df_cancel_only <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 5, "simple",
    "rice", 2, 2000, -5, "simple",
    "wheatrice", 1, 2001, 10, "1:n",
    "wheatrice", 2, 2001, 10, "1:n"
  )
  expect_warning(
    res_co <- whep::harmonize_interpolate(df_cancel_only),
    class = "whep_harmonize_unusable_split"
  )
  expect_true(all(is.finite(res_co$value)))
  expect_equal(
    res_co |> dplyr::arrange(.data$item_code) |> dplyr::pull(.data$value),
    c(5, -5)
  )

  df_cancel_mid <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "rice", 2, 2000, 4, "simple",
    "wheat", 1, 2001, 5, "simple",
    "rice", 2, 2001, -5, "simple",
    "wheatrice", 1, 2001, 10, "1:n",
    "wheatrice", 2, 2001, 10, "1:n",
    "wheat", 1, 2002, 8, "simple",
    "rice", 2, 2002, 2, "simple"
  )
  expect_no_warning(res_cm <- whep::harmonize_interpolate(df_cancel_mid))
  expect_true(all(is.finite(res_cm$value)))
  expect_equal(
    res_cm |>
      dplyr::filter(.data$year == 2001) |>
      dplyr::arrange(.data$item_code) |>
      dplyr::pull(.data$value),
    c(12, -2)
  )

  df_inf_simple <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, Inf, "simple",
    "rice", 2, 2000, 4, "simple",
    "wheatrice", 1, 2001, 10, "1:n",
    "wheatrice", 2, 2001, 10, "1:n",
    "wheat", 1, 2002, 8, "simple",
    "rice", 2, 2002, 2, "simple"
  )
  expect_no_warning(res_is <- whep::harmonize_interpolate(df_inf_simple))
  expect_equal(
    res_is |>
      dplyr::filter(.data$year == 2001) |>
      dplyr::arrange(.data$item_code) |>
      dplyr::pull(.data$value),
    c(8, 2)
  )

  df_nan_simple <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "w1", 1, 2000, Inf, "simple",
    "w2", 1, 2000, -Inf, "simple",
    "r", 2, 2000, 4, "simple",
    "wr", 1, 2001, 10, "1:n",
    "wr", 2, 2001, 10, "1:n"
  )
  expect_warning(
    res_ns <- whep::harmonize_interpolate(df_nan_simple),
    class = "whep_harmonize_unusable_split"
  )
  expect_false(any(res_ns$year == 2001))

  df_inf_1n <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "rice", 2, 2000, 4, "simple",
    "wheat", 1, 2001, 7, "simple",
    "wheatrice", 1, 2001, Inf, "1:n",
    "wheatrice", 2, 2001, Inf, "1:n",
    "wheat", 1, 2002, 8, "simple",
    "rice", 2, 2002, 2, "simple"
  )
  expect_warning(
    res_i1n <- whep::harmonize_interpolate(df_inf_1n),
    class = "whep_harmonize_unusable_split"
  )
  expect_true(all(is.finite(res_i1n$value)))
  expect_equal(
    res_i1n |>
      dplyr::filter(.data$year == 2001) |>
      dplyr::pull(.data$value),
    7
  )
})

# Glue safety & NA join semantics ----------------------------------------------

test_that("incomplete 1:n error handles braces in item names without glue eval", {
  df_braces <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "wheat {raw}", 1, 2001, 10, "1:n",
    "wheat {raw}", 2, 2001, 10, "1:n",
    "barley {1 + 1}", 1, 2001, 5, "1:n",
    "barley {1 + 1}", 2, 2001, 5, "1:n"
  )
  err <- expect_error(
    whep::harmonize_interpolate(df_braces),
    class = "whep_harmonize_incomplete_group"
  )
  msg <- conditionMessage(err)
  expect_true(grepl("wheat \\{raw\\}", msg))
  expect_true(grepl("barley \\{1 \\+ 1\\}", msg))
})

test_that("harmonize_interpolate never matches NA keys across joins", {
  df_na_code <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "unknown", NA_real_, 2000, 4, "simple",
    "wheatrice", 1, 2001, 10, "1:n",
    "wheatrice", NA_real_, 2001, 10, "1:n"
  )
  expect_error(
    whep::harmonize_interpolate(df_na_code),
    class = "whep_harmonize_incomplete_group"
  )

  df_na_item <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type,
    "wheat", 1, 2000, 6, "simple",
    "rice", 2, 2000, 4, "simple",
    NA_character_, 1, 2001, 10, "1:n",
    NA_character_, 2, 2001, 10, "1:n"
  )
  expect_error(
    whep::harmonize_interpolate(df_na_item),
    class = "whep_harmonize_incomplete_group"
  )

  df_na_grp <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type, ~country,
    "wheat", 1, 2000, 6, "simple", NA_character_,
    "rice", 2, 2000, 4, "simple", NA_character_,
    "wheatrice", 1, 2001, 10, "1:n", NA_character_,
    "wheatrice", 2, 2001, 10, "1:n", NA_character_
  )
  expect_error(
    whep::harmonize_interpolate(df_na_grp, country),
    class = "whep_harmonize_incomplete_group"
  )

  # Unrelated simple row with NA grouping key stays intact and never matches
  # valid 1:n groups (also exercises int/double year coercion with NA rows).
  df_mixed_na <- tibble::tibble(
    item = c("wheat", "rice", "wheatrice", "wheatrice", "other"),
    item_code_harm = c(1L, 2L, 1L, 2L, 3L),
    year = c(2000L, 2000L, 2001L, 2001L, 2000L),
    value = c(6, 4, 10, 10, 9),
    type = c("simple", "simple", "1:n", "1:n", "simple"),
    country = c("usa", "usa", "usa", "usa", NA_character_)
  )
  out_mixed_na <- whep::harmonize_interpolate(df_mixed_na, country)
  expect_equal(
    out_mixed_na |>
      dplyr::filter(.data$country == "usa", .data$year == 2001) |>
      dplyr::arrange(.data$item_code) |>
      dplyr::pull(.data$value),
    c(6, 4)
  )
  expect_equal(
    out_mixed_na |>
      dplyr::filter(is.na(.data$country)) |>
      dplyr::pull(.data$value),
    9
  )
})

# Mass conservation & structural invariants ------------------------------------

test_that("mass conservation holds across overlapping groups and partial years", {
  df <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type, ~country,
    "wheat", 1, 2000, 6, "simple", "usa",
    "rice", 2, 2000, 4, "simple", "usa",
    "barley", 3, 2000, 6, "simple", "usa",
    "wheat", 1, 2001, 5, "simple", "usa",
    "wheatrice", 1, 2001, 10, "1:n", "usa",
    "wheatrice", 2, 2001, 10, "1:n", "usa",
    "wheatbarley", 1, 2001, 20, "1:n", "usa",
    "wheatbarley", 3, 2001, 20, "1:n", "usa",
    "wheat", 1, 2002, 8, "simple", "usa",
    "rice", 2, 2002, 2, "simple", "usa",
    "barley", 3, 2002, 2, "simple", "usa",
    "wheat", 1, 2000, 3, "simple", "deu",
    "rice", 2, 2000, 7, "simple", "deu",
    "wheatrice", 1, 2003, 15, "1:n", "deu",
    "wheatrice", 2, 2003, 15, "1:n", "deu"
  )

  out <- whep::harmonize_interpolate(df, country)

  simple_mass <- df |>
    dplyr::filter(.data$type == "simple") |>
    dplyr::summarise(
      expected = sum(.data$value),
      .by = c("country", "year")
    )
  one_n_mass <- df |>
    dplyr::filter(.data$type == "1:n") |>
    dplyr::distinct(.data$country, .data$year, .data$item, .data$value) |>
    dplyr::summarise(
      expected = sum(.data$value),
      .by = c("country", "year")
    )
  expected_mass <- dplyr::bind_rows(simple_mass, one_n_mass) |>
    dplyr::summarise(
      expected = sum(.data$expected),
      .by = c("country", "year")
    )
  actual_mass <- out |>
    dplyr::summarise(
      actual = sum(.data$value),
      .by = c("country", "year")
    )
  joined <- dplyr::full_join(
    expected_mass,
    actual_mass,
    by = c("country", "year")
  )
  expect_equal(joined$actual, joined$expected, tolerance = 1e-12)
  expect_false(anyDuplicated(out[, c("item_code", "year", "country")]) > 0L)
})

test_that("keyed data.table, restricted provenance, and base df stay clean", {
  df <- tibble::tribble(
    ~item, ~item_code_harm, ~year, ~value, ~type, ~country,
    "wheat", 1, 2000, 6, "simple", "usa",
    "rice", 2, 2000, 4, "simple", "usa",
    "wheatrice", 1, 2001, 10, "1:n", "usa",
    "wheatrice", 2, 2001, 10, "1:n", "usa",
    "wheat", 1, 2002, 8, "simple", "usa",
    "rice", 2, 2002, 2, "simple", "usa"
  )

  dt_keyed <- data.table::as.data.table(df)
  data.table::setkey(dt_keyed, country, year, item_code_harm)
  dt_restr <- whep::whep_carry_access(
    data.table::copy(dt_keyed),
    tibble::tibble(data_access = "restricted")
  )
  snap_keyed <- serialize(dt_keyed, NULL)
  snap_restr <- serialize(dt_restr, NULL)

  out_s <- whep::harmonize_simple(dt_restr, country)
  out_i <- whep::harmonize_interpolate(dt_restr, country)
  out_i0 <- suppressMessages(
    whep::harmonize_interpolate(dt_restr[dt_restr$type == "simple"], country)
  )

  expect_identical(serialize(dt_keyed, NULL), snap_keyed)
  expect_identical(serialize(dt_restr, NULL), snap_restr)
  for (obj in list(out_s, out_i, out_i0)) {
    expect_s3_class(obj, "whep_restricted_tbl")
    expect_identical(whep::whep_data_access(obj), "restricted")
    expect_null(attr(obj, ".internal.selfref"))
    expect_null(attr(obj, "sorted"))
    expect_null(attr(obj, "index"))
  }

  df_col_restr <- dplyr::mutate(df, data_access = "restricted")
  expect_identical(
    whep::whep_data_access(whep::harmonize_simple(df_col_restr)),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(whep::harmonize_interpolate(df_col_restr)),
    "restricted"
  )

  base_df <- as.data.frame(df)
  rownames(base_df) <- paste0("row_", seq_len(nrow(base_df)))
  base_df$country <- factor(base_df$country, levels = c("usa", "deu"))
  out_base <- whep::harmonize_interpolate(base_df, country)
  expect_s3_class(out_base, "tbl_df")
  expect_identical(levels(out_base$country), c("usa", "deu"))

  all_na_val <- tibble::tibble(
    item_code_harm = c(1, 2),
    year = c(2000, 2000),
    value = c(NA, NA),
    type = c("simple", "simple")
  )
  expect_equal(whep::harmonize_simple(all_na_val)$value, c(0L, 0L))
})
