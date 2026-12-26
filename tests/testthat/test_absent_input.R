.absent_fixture <- function(water = c(0, 0), ice = c(0, 0)) {
  tibble::tibble(
    land_area_ha = c(700, 300),
    inland_water_ha = water,
    ice_area_ha = ice
  ) |>
    dplyr::mutate(
      polity_area_ha = land_area_ha + inland_water_ha + ice_area_ha
    )
}

.absent_layers <- c(land = "land_area_ha", water = "inland_water_ha")

testthat::test_that("a supplied input passes", {
  supplied <- .absent_fixture(water = c(20, 5), ice = c(0, 1))
  testthat::expect_identical(
    whep::check_inputs_supplied(
      supplied,
      c("land_area_ha", "inland_water_ha", "ice_area_ha")
    ),
    supplied
  )
})

testthat::test_that("the identity alone cannot see a zero-filled input", {
  support <- .absent_fixture()
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      support$polity_area_ha,
      support$land_area_ha + support$inland_water_ha + support$ice_area_ha
    )),
    guard = whep::check_inputs_supplied(support, .absent_layers)
  )
})

testthat::test_that("the absent keys reach the condition", {
  support <- .absent_fixture()
  condition <- tryCatch(
    whep::check_inputs_supplied(
      support,
      c(land = "land_area_ha", water = "inland_water_ha", ice = "ice_area_ha")
    ),
    whep_absent_input = function(e) e
  )
  testthat::expect_identical(condition$absent, c("water", "ice"))
  testthat::expect_match(conditionMessage(condition), "water.*ice")
})

testthat::test_that("an all-missing column is absent, not merely missing", {
  support <- .absent_fixture(water = c(NA_real_, NA_real_))
  testthat::expect_error(
    whep::check_inputs_supplied(support, .absent_layers),
    class = "whep_absent_input"
  )
})

testthat::test_that("a column that is not there at all is absent", {
  support <- .absent_fixture(water = c(20, 5)) |>
    dplyr::select(-"inland_water_ha")
  condition <- tryCatch(
    whep::check_inputs_supplied(support, .absent_layers),
    whep_absent_input = function(e) e
  )
  testthat::expect_identical(condition$absent, "water")
})

testthat::test_that("the check is scale-free, not a magnitude floor", {
  tiny <- .absent_fixture(water = c(1e-9, 0))
  testthat::expect_no_error(
    whep::check_inputs_supplied(tiny, .absent_layers)
  )
})

testthat::test_that("zero rows is a filter that matched nothing", {
  empty <- .absent_fixture()[0, ]
  testthat::expect_no_error(
    whep::check_inputs_supplied(empty, .absent_layers)
  )
  testthat::expect_error(
    whep::check_inputs_supplied(empty, c(ice = "no_such_column")),
    class = "whep_absent_input"
  )
})

testthat::test_that("warn returns the data and keeps the caller running", {
  support <- .absent_fixture()
  testthat::expect_warning(
    out <- whep::check_inputs_supplied(
      support,
      .absent_layers,
      action = "warn"
    ),
    class = "whep_absent_input"
  )
  testthat::expect_identical(out, support)
})

testthat::test_that("caller details reach the message", {
  support <- .absent_fixture()
  testthat::expect_error(
    whep::check_inputs_supplied(
      support,
      .absent_layers,
      details = c(i = "Source: the polycell_support pin.")
    ),
    "polycell_support pin"
  )
})

testthat::test_that("the stamp overrides a legitimately zero column", {
  support <- .absent_fixture() |>
    whep::stamp_inputs_supplied(c("water", "land"))
  testthat::expect_no_error(
    whep::check_inputs_supplied(
      support,
      .absent_layers,
      stamp = "inputs_supplied"
    )
  )
})

testthat::test_that("the stamp refuses a non-zero column it does not name", {
  support <- .absent_fixture(water = c(20, 5)) |>
    whep::stamp_inputs_supplied("land")
  condition <- tryCatch(
    whep::check_inputs_supplied(
      support,
      .absent_layers,
      stamp = "inputs_supplied"
    ),
    whep_absent_input = function(e) e
  )
  testthat::expect_identical(condition$absent, "water")
})

testthat::test_that("an unstamped table falls back to its columns", {
  support <- .absent_fixture()
  testthat::expect_error(
    whep::check_inputs_supplied(
      support,
      .absent_layers,
      stamp = "inputs_supplied"
    ),
    class = "whep_absent_input"
  )
})

testthat::test_that("stamp_inputs_supplied sorts, dedupes and names none", {
  data <- tibble::tibble(x = 1:2)
  testthat::expect_identical(
    whep::stamp_inputs_supplied(
      data,
      c("water", "ice", "water")
    )$inputs_supplied,
    c("ice,water", "ice,water")
  )
  testthat::expect_identical(
    unique(whep::stamp_inputs_supplied(data, character())$inputs_supplied),
    "none"
  )
  testthat::expect_error(
    whep::stamp_inputs_supplied(data, 1),
    "must be a character vector"
  )
})

testthat::test_that("required must be a non-empty character vector", {
  testthat::expect_error(
    whep::check_inputs_supplied(tibble::tibble(x = 1), character()),
    "non-empty character vector"
  )
})

testthat::test_that("a character input is vacuous when every label is empty", {
  labelled <- tibble::tibble(source = c("", ""))
  testthat::expect_error(
    whep::check_inputs_supplied(labelled, "source"),
    class = "whep_absent_input"
  )
  testthat::expect_no_error(
    whep::check_inputs_supplied(
      tibble::tibble(source = c("", "FAOSTAT")),
      "source"
    )
  )
})

testthat::test_that("an all-FALSE flag is an observation, not an absence", {
  flags <- tibble::tibble(irrigated = c(FALSE, FALSE))
  testthat::expect_no_error(whep::check_inputs_supplied(flags, "irrigated"))
})

testthat::test_that("a present label passes and returns the data", {
  landuse <- tibble::tibble(Element = c("Area", "Yield"), Value = c(1, 2))
  testthat::expect_identical(
    whep::check_labels_supplied(landuse, "Element", "Area"),
    landuse
  )
})

testthat::test_that("a renamed label is refused and the new one is shown", {
  landuse <- tibble::tibble(Element = "Area under cultivation", Value = 1)
  condition <- tryCatch(
    whep::check_labels_supplied(landuse, "Element", c("Area", "Yield")),
    whep_absent_label = function(e) e
  )
  testthat::expect_identical(condition$absent, c("Area", "Yield"))
  testthat::expect_identical(condition$observed, "Area under cultivation")
  testthat::expect_match(conditionMessage(condition), "Area under cultivation")
})

testthat::test_that("a numeric code is compared as a label", {
  landuse <- tibble::tibble(`Item Code` = c(6620, 6621))
  testthat::expect_error(
    whep::check_labels_supplied(landuse, "Item Code", 6655),
    class = "whep_absent_label"
  )
  testthat::expect_no_error(
    whep::check_labels_supplied(landuse, "Item Code", 6620)
  )
})

testthat::test_that("a column that is not there is the whole vocabulary", {
  condition <- tryCatch(
    whep::check_labels_supplied(tibble::tibble(x = 1), "Element", "Area"),
    whep_absent_label = function(e) e
  )
  testthat::expect_identical(condition$observed, character())
  testthat::expect_match(conditionMessage(condition), "not a column")
})

testthat::test_that("the observed vocabulary is truncated, and says so", {
  wide <- tibble::tibble(Element = paste0("e", 1:9))
  testthat::expect_error(
    whep::check_labels_supplied(wide, "Element", "Area"),
    "3 other"
  )
})

testthat::test_that("a table with no rows carries no vocabulary", {
  empty <- tibble::tibble(Element = character(), Value = numeric())
  testthat::expect_no_error(
    whep::check_labels_supplied(empty, "Element", "Area")
  )
  # A column that is not there is still absent, rows or no rows.
  testthat::expect_error(
    whep::check_labels_supplied(
      tibble::tibble(Value = numeric()),
      "Element",
      "Area"
    ),
    class = "whep_absent_label"
  )
})

testthat::test_that("a label check can warn instead of aborting", {
  landuse <- tibble::tibble(Element = "Yield")
  testthat::expect_warning(
    out <- whep::check_labels_supplied(
      landuse,
      "Element",
      "Area",
      action = "warn"
    ),
    class = "whep_absent_label"
  )
  testthat::expect_identical(out, landuse)
})

testthat::test_that("both checks share one condition class", {
  vocabulary <- tibble::tibble(Element = "Yield")
  testthat::expect_error(
    whep::check_labels_supplied(vocabulary, "Element", "Area"),
    class = "whep_absent_input"
  )
})

testthat::test_that("labels must be a non-missing, non-empty vector", {
  landuse <- tibble::tibble(Element = "Area")
  testthat::expect_error(
    whep::check_labels_supplied(landuse, "Element", character()),
    "non-missing, non-empty"
  )
  testthat::expect_error(
    whep::check_labels_supplied(landuse, "Element", NA),
    "non-missing, non-empty"
  )
})

testthat::test_that("check_inputs_supplied validates args and deduplicates", {
  df <- tibble::tibble(x = c(0, 0), y = c(1, 2))
  testthat::expect_error(
    whep::check_inputs_supplied(NULL, "x"),
    "data frame",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_inputs_supplied(list(x = 1), "x"),
    "data frame",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_inputs_supplied(df, c("x", NA_character_)),
    "required",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_inputs_supplied(df, ""),
    "required",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_inputs_supplied(df, "x", stamp = c("a", "b")),
    "stamp",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_inputs_supplied(df, "x", stamp = NA_character_),
    "stamp",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_inputs_supplied(df, "x", stamp = ""),
    "stamp",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_inputs_supplied(df, "x", details = 123),
    "details",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_inputs_supplied(df, "x", details = NA_character_),
    "details",
    class = "rlang_error"
  )
  cnd <- tryCatch(
    whep::check_inputs_supplied(df, c("x", "x")),
    whep_absent_input = function(e) e
  )
  testthat::expect_identical(cnd$absent, "x")
})

testthat::test_that("check_inputs_supplied handles 0-row, NA, and none stamps", {
  stamped_empty <- .absent_fixture(water = c(1, 2)) |>
    whep::stamp_inputs_supplied(c("land", "water")) |>
    dplyr::slice(0L)
  testthat::expect_no_error(
    whep::check_inputs_supplied(
      stamped_empty,
      .absent_layers,
      stamp = "inputs_supplied"
    )
  )
  testthat::expect_error(
    whep::check_inputs_supplied(
      stamped_empty,
      c(ice = "no_such_col"),
      stamp = "inputs_supplied"
    ),
    class = "whep_absent_input"
  )

  na_stamp_ok <- .absent_fixture(water = c(20, 5)) |>
    dplyr::mutate(inputs_supplied = NA_character_)
  testthat::expect_no_error(
    whep::check_inputs_supplied(
      na_stamp_ok,
      .absent_layers,
      stamp = "inputs_supplied"
    )
  )
  na_stamp_zero <- .absent_fixture(water = c(0, 0)) |>
    dplyr::mutate(inputs_supplied = NA_character_)
  testthat::expect_error(
    whep::check_inputs_supplied(
      na_stamp_zero,
      .absent_layers,
      stamp = "inputs_supplied"
    ),
    class = "whep_absent_input"
  )

  none_stamped <- tibble::tibble(x = c(0, 0)) |>
    whep::stamp_inputs_supplied(character())
  testthat::expect_error(
    whep::check_inputs_supplied(
      none_stamped,
      c(none = "x"),
      stamp = "inputs_supplied"
    ),
    class = "whep_absent_input"
  )
})

testthat::test_that("check_inputs_supplied treats empty list/factor/df vacuous", {
  testthat::expect_error(
    whep::check_inputs_supplied(tibble::tibble(x = list(NULL, NULL)), "x"),
    class = "whep_absent_input"
  )
  testthat::expect_no_error(
    whep::check_inputs_supplied(tibble::tibble(x = list(1, NULL)), "x")
  )
  testthat::expect_error(
    whep::check_inputs_supplied(tibble::tibble(x = factor(c("", ""))), "x"),
    class = "whep_absent_input"
  )
  testthat::expect_no_error(
    whep::check_inputs_supplied(
      tibble::tibble(x = factor(c("", "FAOSTAT"))),
      "x"
    )
  )
  df_na <- tibble::tibble(x = tibble::tibble(a = c(NA, NA), b = c(NA, NA)))
  df_ok <- tibble::tibble(x = tibble::tibble(a = c(1, NA), b = c(NA, NA)))
  testthat::expect_error(
    whep::check_inputs_supplied(df_na, "x"),
    class = "whep_absent_input"
  )
  testthat::expect_no_error(whep::check_inputs_supplied(df_ok, "x"))
})

testthat::test_that("check_labels_supplied validates data, col, labels, details", {
  df <- tibble::tibble(Element = "Area")
  testthat::expect_error(
    whep::check_labels_supplied(NULL, "Element", "Area"),
    "data frame",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_labels_supplied(list(Element = "Area"), "Element", "Area"),
    "data frame",
    class = "rlang_error"
  )
  for (bad_col in list(c("a", "b"), character(0), NA_character_, "", 1L)) {
    cnd <- tryCatch(
      whep::check_labels_supplied(df, bad_col, "Area"),
      error = function(e) e
    )
    testthat::expect_s3_class(cnd, "rlang_error")
    testthat::expect_false(inherits(cnd, "whep_absent_label"))
    testthat::expect_match(conditionMessage(cnd), "column")
  }
  testthat::expect_error(
    whep::check_labels_supplied(df, "Element", mean),
    "labels",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_labels_supplied(df, "Element", list("Area")),
    "labels",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_labels_supplied(df, "Element", "Area", details = 123),
    "details",
    class = "rlang_error"
  )
})

testthat::test_that("check_labels_supplied shows NA accurately and avoids scipen", {
  all_na <- tibble::tibble(Element = c(NA_character_, NA_character_))
  cnd_all <- tryCatch(
    whep::check_labels_supplied(all_na, "Element", "Area"),
    whep_absent_label = function(e) e
  )
  msg_all <- conditionMessage(cnd_all)
  testthat::expect_match(msg_all, "NA")
  testthat::expect_false(grepl("other", msg_all, fixed = TRUE))
  testthat::expect_false(grepl("not a column", msg_all, fixed = TRUE))

  mixed_na <- tibble::tibble(Element = c("Yield", NA_character_))
  cnd_mix <- tryCatch(
    whep::check_labels_supplied(mixed_na, "Element", "Area"),
    whep_absent_label = function(e) e
  )
  msg_mix <- conditionMessage(cnd_mix)
  testthat::expect_match(msg_mix, "Yield")
  testthat::expect_match(msg_mix, "NA")
  testthat::expect_false(grepl("other", msg_mix, fixed = TRUE))

  big_int <- tibble::tibble(code = c(100000L, 0L))
  big_dbl <- tibble::tibble(code = c(100000, -0))
  testthat::expect_no_error(
    whep::check_labels_supplied(big_int, "code", c(100000, -0))
  )
  testthat::expect_no_error(
    whep::check_labels_supplied(big_dbl, "code", c("100000", "0"))
  )
  testthat::expect_no_error(
    whep::check_labels_supplied(big_dbl, "code", c(100000L, 0L))
  )
})

testthat::test_that("absent guards resolve caller vars in details without clash", {
  run_inputs <- function(act) {
    my_src <- "faostat_pin"
    absent <- "caller_val"
    whep::check_inputs_supplied(
      tibble::tibble(x = c(0, 0)),
      "x",
      action = act,
      details = c(i = "Source: {.val {my_src}} ({.val {absent}})")
    )
  }
  cnd_in <- tryCatch(run_inputs("abort"), whep_absent_input = function(e) e)
  testthat::expect_s3_class(cnd_in, "whep_absent_input")
  testthat::expect_match(conditionMessage(cnd_in), "faostat_pin")
  testthat::expect_match(conditionMessage(cnd_in), "caller_val")
  testthat::expect_warning(
    run_inputs("warn"),
    "faostat_pin.*caller_val",
    class = "whep_absent_input"
  )

  run_labels <- function(act) {
    my_src <- "livestock_pin"
    column <- "caller_col"
    whep::check_labels_supplied(
      tibble::tibble(Element = "Yield"),
      "Element",
      "Area",
      action = act,
      details = c(i = "Source: {.val {my_src}} ({.val {column}})")
    )
  }
  cnd_lb <- tryCatch(run_labels("abort"), whep_absent_label = function(e) e)
  testthat::expect_s3_class(cnd_lb, "whep_absent_label")
  testthat::expect_match(conditionMessage(cnd_lb), "livestock_pin")
  testthat::expect_match(conditionMessage(cnd_lb), "caller_col")
  testthat::expect_warning(
    run_labels("warn"),
    "livestock_pin.*caller_col",
    class = "whep_absent_label"
  )
})

testthat::test_that("stamp_inputs_supplied validates args and handles 0-row/dt", {
  df <- tibble::tibble(x = 1:2)
  testthat::expect_error(
    whep::stamp_inputs_supplied(NULL, "water"),
    "data frame",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::stamp_inputs_supplied(1:3, "water"),
    "data frame",
    class = "rlang_error"
  )
  for (bad_col in list(1L, "", NA_character_, c("a", "b"))) {
    testthat::expect_error(
      whep::stamp_inputs_supplied(df, "water", column = bad_col),
      "column",
      class = "rlang_error"
    )
  }
  testthat::expect_error(
    whep::stamp_inputs_supplied(df, ""),
    "supplied",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::stamp_inputs_supplied(df, "a,b"),
    "supplied",
    class = "rlang_error"
  )

  df0 <- data.frame(x = integer())
  out_df0 <- whep::stamp_inputs_supplied(df0, "water")
  testthat::expect_identical(nrow(out_df0), 0L)
  testthat::expect_identical(out_df0$inputs_supplied, character())

  dt0 <- data.table::data.table(x = integer())
  out_dt0 <- whep::stamp_inputs_supplied(dt0, "water")
  testthat::expect_identical(nrow(out_dt0), 0L)
  testthat::expect_identical(out_dt0$inputs_supplied, character())
  testthat::expect_false("inputs_supplied" %in% names(dt0))

  rdt0 <- whep::whep_carry_access(
    data.table::data.table(x = integer(), data_access = character()),
    structure(list(), whep_access = "restricted")
  )
  out_rdt0 <- whep::stamp_inputs_supplied(rdt0, "water")
  testthat::expect_identical(whep::whep_data_access(out_rdt0), "restricted")
  testthat::expect_false("inputs_supplied" %in% names(rdt0))
})
