.livestock_test_prod <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2010L, 203L,       960L,           NA_character_,   "960",           "heads",  8.5e5,
    2010L, 203L,       961L,           NA_character_,   "961",           "heads",  5.2e6,
    2010L, 203L,       976L,           NA_character_,   "976",           "heads",  1.8e7,
    2010L, 203L,       2733L,          "1035",          "1035",          "tonnes", 3.4e6,
    2010L, 203L,       2734L,          "1058",          "1058",          "tonnes", 1.3e6,
    2010L, 79L,        960L,           NA_character_,   "960",           "heads",  4.2e6,
    2010L, 79L,        2733L,          "1035",          "1035",          "tonnes", 5.4e6
  )
}

.livestock_test_cbs <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed,
    2010L, 203L,       2514L,          6.0e6,
    2010L, 203L,       2513L,          5.5e6,
    2010L, 203L,       2105L,          4.0e6,
    2010L, 79L,        2511L,          7.0e6,
    2010L, 79L,        2105L,          3.0e6
  )
}

testthat::test_that("get_feed_intake() rejects invalid format via rlang::arg_match()", {
  testthat::expect_error(
    whep::get_feed_intake(format = "legacy"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::get_feed_intake(example = TRUE, format = "wide"),
    class = "rlang_error"
  )
})

testthat::test_that("get_feed_intake() conserves DM intake across formats and feeds estimate_n_excretion()", {
  prod <- .livestock_test_prod()
  cbs <- .livestock_test_cbs()
  residues <- whep:::.example_get_primary_residues()
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod,
    get_wide_cbs = function(...) cbs,
    get_primary_residues = function(...) residues
  )

  redist <- suppressWarnings(
    whep::get_feed_intake(years = 2010L, format = "redistribute")
  )
  cbs_view <- suppressWarnings(
    whep::get_feed_intake(years = 2010L, format = "cbs")
  )

  testthat::expect_gt(nrow(redist), 0L)
  testthat::expect_gt(nrow(cbs_view), 0L)
  testthat::expect_identical(
    suppressWarnings(whep::get_feed_intake(years = 2010L)),
    redist
  )

  # Total and per-area dry-matter intake are conserved identically.
  testthat::expect_equal(
    sum(redist$intake_dm_t),
    sum(cbs_view$intake_dry_matter),
    tolerance = 1e-12
  )
  redist_by_area <- redist |>
    dplyr::summarise(
      dm = sum(.data$intake_dm_t),
      .by = c("year", "area_code")
    ) |>
    dplyr::arrange(.data$year, .data$area_code)
  cbs_by_area <- cbs_view |>
    dplyr::summarise(
      dm = sum(.data$intake_dry_matter),
      .by = c("year", "area_code")
    ) |>
    dplyr::arrange(.data$year, .data$area_code)
  testthat::expect_equal(redist_by_area, cbs_by_area, tolerance = 1e-12)

  # Default format pipes directly into estimate_n_excretion() and matches the
  # internal national redistribute engine identically.
  excretion <- whep::estimate_n_excretion(redist)
  raw_engine <- suppressWarnings(
    whep:::.run_redistribute_national(
      production = prod,
      cbs = cbs,
      demand_tier = "ipcc",
      options = list(distribute_surplus = FALSE)
    )
  )
  testthat::expect_equal(
    excretion,
    whep::estimate_n_excretion(raw_engine)
  )
  testthat::expect_gt(nrow(excretion), 0L)
  testthat::expect_true(all(excretion$n_intake > 0))
  testthat::expect_true(all(excretion$n_excretion > 0))
  testthat::expect_true(all(excretion$c_excretion > 0))
  testthat::expect_true(all(excretion$vs_excretion > 0))

  # Reshaped CBS format is still refused by estimate_n_excretion().
  testthat::expect_error(
    whep::estimate_n_excretion(cbs_view),
    class = "whep_error_schema_violation"
  )
})

testthat::test_that("grazing and grassland consumers request format = 'cbs' explicitly", {
  seen <- character()
  testthat::local_mocked_bindings(
    get_feed_intake = function(..., format = "redistribute") {
      seen <<- c(seen, format)
      tibble::tribble(
        ~year, ~area_code, ~live_anim_code, ~item_cbs_code, ~feed_type, ~intake_dry_matter,
        2010L, 10L,        960L,            3000L,          "grass",    500,
        2010L, 10L,        960L,            2105L,          "residues", 200
      )
    }
  )

  whep:::.grazing_forage_intake(2010L)
  prod <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2010L, 10L,        3000L,          "ha",  1000
  )
  whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    data = list(primary_prod = prod)
  )

  testthat::expect_identical(seen, c("cbs", "cbs"))
})

testthat::test_that("get_feed_intake() rejects non-boolean example argument", {
  for (bad in list(NA, c(TRUE, FALSE), NULL, "yes", 1, 0, logical(0))) {
    testthat::expect_error(
      whep::get_feed_intake(example = bad),
      class = "rlang_error"
    )
  }
})

testthat::test_that("get_feed_intake() validates years before branching", {
  bad_years <- list(
    NA,
    NA_integer_,
    c(2010L, NA_integer_),
    integer(0),
    "2010",
    Inf,
    NaN,
    2010.5
  )
  for (yr in bad_years) {
    testthat::expect_error(
      whep::get_feed_intake(example = TRUE, years = yr),
      class = "rlang_error"
    )
  }

  prod <- .livestock_test_prod()
  cbs <- .livestock_test_cbs()
  residues <- whep:::.example_get_primary_residues()
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod,
    get_wide_cbs = function(...) cbs,
    get_primary_residues = function(...) residues
  )
  for (yr in bad_years) {
    testthat::expect_error(
      whep::get_feed_intake(years = yr),
      class = "rlang_error"
    )
  }

  # Whole numeric double years stay accepted identically to integer years.
  dbl_out <- suppressWarnings(
    whep::get_feed_intake(years = 2010, format = "redistribute")
  )
  int_out <- suppressWarnings(
    whep::get_feed_intake(years = 2010L, format = "redistribute")
  )
  testthat::expect_identical(dbl_out, int_out)
})

testthat::test_that("get_feed_intake() preserves restricted provenance and clean tibbles", {
  ex_red <- whep::get_feed_intake(example = TRUE, format = "redistribute")
  ex_cbs <- whep::get_feed_intake(example = TRUE, format = "cbs")
  testthat::expect_true(tibble::is_tibble(ex_red))
  testthat::expect_true(tibble::is_tibble(ex_cbs))
  testthat::expect_null(attr(ex_red, ".internal.selfref"))
  testthat::expect_null(attr(ex_cbs, ".internal.selfref"))

  rest_mock <- whep::whep_carry_access(
    dplyr::mutate(ex_red, data_access = "restricted")
  )
  testthat::local_mocked_bindings(
    .build_redistribute_intake = function(...) rest_mock,
    .package = "whep"
  )
  got <- whep::get_feed_intake(years = 2010L)
  testthat::expect_identical(whep::whep_data_access(got), "restricted")
  testthat::expect_null(attr(got, ".internal.selfref"))
})
