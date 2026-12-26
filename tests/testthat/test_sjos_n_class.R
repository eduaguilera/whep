# A country-resolution exceedance fixture with two crops in an exceeding
# country (crop 2511 over the boundary, crop 2513 fully within) plus a second
# country whose crop sits entirely within the boundary.
.sjos_class_exceedance_fixture <- function() {
  tibble::tribble(
    ~year,
    ~area_code,
    ~item_cbs_code,
    ~exceedance_n_t,
    ~within_boundary_n_t,
    ~actual_n_t,
    2010L, 10L, 2511L, 5, 3, 8,
    2010L, 10L, 2513L, 0, 4, 4,
    2010L, 20L, 2511L, 0, 6, 6
  )
}

# Nourishment classes: country 10 over-nourished, country 20 under-nourished.
.sjos_class_nourish_fixture <- function() {
  tibble::tribble(
    ~year, ~area_code, ~nourish,
    2010L, 10L, "Over",
    2010L, 20L, "Under"
  )
}

testthat::test_that("an exceeding crop in an Over country is Exceedance Over", {
  out <- whep::classify_sjos_n(
    .sjos_class_exceedance_fixture(),
    .sjos_class_nourish_fixture()
  )
  row <- dplyr::filter(out, area_code == 10L, item_cbs_code == 2511L)
  testthat::expect_equal(row$boundary_side, "Exceedance")
  testthat::expect_equal(as.character(row$sjos_class), "Exceedance Over")
})

testthat::test_that("a within-boundary crop in an Under country is classed", {
  out <- whep::classify_sjos_n(
    .sjos_class_exceedance_fixture(),
    .sjos_class_nourish_fixture()
  )
  row <- dplyr::filter(out, area_code == 20L, item_cbs_code == 2511L)
  testthat::expect_equal(row$boundary_side, "Within_boundary")
  testthat::expect_equal(as.character(row$sjos_class), "Within_boundary Under")
})

testthat::test_that("sjos_class is a factor over all six sjos_levels", {
  out <- whep::classify_sjos_n(
    .sjos_class_exceedance_fixture(),
    .sjos_class_nourish_fixture()
  )
  testthat::expect_s3_class(out$sjos_class, "factor")
  testthat::expect_equal(levels(out$sjos_class), whep::sjos_levels$level)
  testthat::expect_length(levels(out$sjos_class), 6L)
})

testthat::test_that("the country nourishment broadcasts to multiple crops", {
  out <- whep::classify_sjos_n(
    .sjos_class_exceedance_fixture(),
    .sjos_class_nourish_fixture()
  )
  country10 <- dplyr::filter(out, area_code == 10L)
  # Both crops of country 10 inherit its single "Over" class.
  testthat::expect_equal(nrow(country10), 2L)
  testthat::expect_true(all(country10$nourish == "Over"))
})

testthat::test_that("known zero pressure is within and missing evidence is NA", {
  exceedance <- tibble::tribble(
    ~year,
    ~area_code,
    ~item_cbs_code,
    ~exceedance_n_t,
    ~within_boundary_n_t,
    ~actual_n_t,
    2010L, 30L, 2511L, 0, 0, 0,
    2010L, 30L, 2513L, NA_real_, 2, 2
  )
  nourishment <- tibble::tribble(
    ~year, ~area_code, ~nourish,
    2010L, 30L, "Adequate"
  )
  out <- whep::classify_sjos_n(exceedance, nourishment)
  zero <- dplyr::filter(out, .data$item_cbs_code == 2511L)
  missing <- dplyr::filter(out, .data$item_cbs_code == 2513L)
  testthat::expect_equal(zero$boundary_side, "Within_boundary")
  testthat::expect_equal(
    as.character(zero$sjos_class),
    "Within_boundary Adequate"
  )
  testthat::expect_true(is.na(missing$boundary_side))
  testthat::expect_true(is.na(missing$sjos_class))
})

testthat::test_that("level_col renames the classification column", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::classify_sjos_n(
    .sjos_class_exceedance_fixture(),
    .sjos_class_nourish_fixture(),
    level_col = impact_class
  )
  pointblank::expect_col_exists(out, "impact_class")
  testthat::expect_false(rlang::has_name(out, "sjos_class"))
})

testthat::test_that("classify_sjos_n runs natively on polity_code with exact parity", {
  code_map <- c("10" = "AUS-1901-2025", "20" = "BWA-1966-2025")
  exc_pol <- .sjos_class_exceedance_fixture() |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  nour_pol <- .sjos_class_nourish_fixture() |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")

  out_legacy <- whep::classify_sjos_n(
    .sjos_class_exceedance_fixture(),
    .sjos_class_nourish_fixture()
  )
  out_pol <- whep::classify_sjos_n(exc_pol, nour_pol)

  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_equal(
    dplyr::select(out_pol, -"polity_code"),
    dplyr::select(out_legacy, -"area_code")
  )

  # Boundary 1: native polity_code exceedance joins legacy area_code nourishment
  out_mixed <- whep::classify_sjos_n(exc_pol, .sjos_class_nourish_fixture())
  testthat::expect_identical(out_mixed, out_pol)

  # Missing territorial key aborts cleanly
  testthat::expect_error(
    whep::classify_sjos_n(
      dplyr::select(exc_pol, -"polity_code"),
      nour_pol
    ),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that("classify_sjos_n carries restricted provenance from both inputs", {
  exc <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8
  )
  nour <- tibble::tribble(
    ~year, ~polity_code, ~nourish,
    2010L, "AUS-1901-2025", "Over"
  )
  nour_r <- whep::whep_carry_access(
    dplyr::mutate(nour, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  exc_r <- whep::whep_carry_access(
    dplyr::mutate(exc, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  out_rhs <- whep::classify_sjos_n(exc, nour_r)
  testthat::expect_identical(whep::whep_data_access(out_rhs), "restricted")

  out_lhs <- whep::classify_sjos_n(exc_r, nour)
  testthat::expect_identical(whep::whep_data_access(out_lhs), "restricted")

  out_zero <- whep::classify_sjos_n(exc[0, ], nour_r)
  testthat::expect_identical(nrow(out_zero), 0L)
  testthat::expect_identical(whep::whep_data_access(out_zero), "restricted")
})

testthat::test_that("classify_sjos_n coerces data.table without selfref leaks", {
  exc <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8,
    2010L, "AUS-1901-2025", 2513L, 0, 4, 4
  )
  nour <- tibble::tribble(
    ~year, ~polity_code, ~nourish,
    2010L, "AUS-1901-2025", "Over"
  )
  expected <- whep::classify_sjos_n(exc, nour)

  exc_dt <- data.table::as.data.table(exc)
  nour_dt <- data.table::as.data.table(nour)
  out <- whep::classify_sjos_n(exc_dt, nour_dt)

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out))
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(out, expected)

  # Restricted data.table retains access after coercion
  nour_dt_r <- whep::whep_carry_access(
    data.table::copy(nour_dt)[, data_access := "restricted"]
  )
  nour_dt_r <- nour_dt_r[, data_access := NULL]
  out_r <- whep::classify_sjos_n(exc_dt, nour_dt_r)
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  testthat::expect_null(attr(out_r, ".internal.selfref", exact = TRUE))
})

testthat::test_that("classify_sjos_n ungroups grouped_df inputs cleanly", {
  exc <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8,
    2010L, "AUS-1901-2025", 2513L, 0, 4, 4
  )
  nour <- tibble::tribble(
    ~year, ~polity_code, ~nourish,
    2010L, "AUS-1901-2025", "Over"
  )
  expected <- whep::classify_sjos_n(exc, nour)

  exc_grp <- dplyr::group_by(dplyr::mutate(exc, extra = c("a", "b")), extra)
  nour_grp <- dplyr::group_by(
    tibble::tribble(
      ~year, ~polity_code, ~nourish, ~extra,
      2010L, "AUS-1901-2025", "Over", "x",
      2010L, "AUS-1901-2025", "Over", "y"
    ),
    extra
  )
  out <- whep::classify_sjos_n(exc_grp, nour_grp)
  testthat::expect_false(dplyr::is_grouped_df(out))
  testthat::expect_identical(out, expected)
})

testthat::test_that("classify_sjos_n aborts on conflicting nourishment keys", {
  exc <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8
  )
  nour_conflict <- tibble::tribble(
    ~year, ~polity_code, ~nourish,
    2010L, "AUS-1901-2025", "Over",
    2010L, "AUS-1901-2025", "Under"
  )
  testthat::expect_error(
    whep::classify_sjos_n(exc, nour_conflict),
    class = "whep_sjos_duplicate_nourishment"
  )
})

testthat::test_that("classify_sjos_n never joins NA polity keys together", {
  exc <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8,
    2010L, NA_character_, 2511L, 5, 3, 8
  )
  nour <- tibble::tribble(
    ~year, ~polity_code, ~nourish,
    2010L, "AUS-1901-2025", "Under",
    2010L, NA_character_, "Over"
  )
  out <- whep::classify_sjos_n(exc, nour)
  testthat::expect_identical(out$nourish, c("Under", NA_character_))
  testthat::expect_true(is.na(out$sjos_class[2L]))
})

testthat::test_that("classify_sjos_n handles pre-existing nourish column", {
  exc <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t, ~nourish,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8, "Under"
  )
  nour <- tibble::tribble(
    ~year, ~polity_code, ~nourish,
    2010L, "AUS-1901-2025", "Over"
  )
  out <- whep::classify_sjos_n(exc, nour)
  testthat::expect_identical(out$nourish, "Over")
  testthat::expect_identical(as.character(out$sjos_class), "Exceedance Over")
})

testthat::test_that("classify_sjos_n treats Inf/-Inf/NaN boundary mass as NA", {
  exc <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2010L, "AUS-1901-2025", 2511L, Inf, 3, 8,
    2010L, "AUS-1901-2025", 2513L, -Inf, 4, 4,
    2010L, "AUS-1901-2025", 2514L, 0, Inf, 4,
    2010L, "AUS-1901-2025", 2515L, 0, 4, NaN
  )
  nour <- tibble::tribble(
    ~year, ~polity_code, ~nourish,
    2010L, "AUS-1901-2025", "Over"
  )
  out <- whep::classify_sjos_n(exc, nour)
  testthat::expect_true(all(is.na(out$boundary_side)))
  testthat::expect_true(all(is.na(out$sjos_class)))
})

testthat::test_that("classify_sjos_n rejects invalid inputs and colliding level_col", {
  exc <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8
  )
  nour <- tibble::tribble(
    ~year, ~polity_code, ~nourish,
    2010L, "AUS-1901-2025", "Over"
  )
  testthat::expect_error(
    whep::classify_sjos_n(as.list(exc), nour),
    class = "whep_sjos_class_input_error"
  )
  testthat::expect_error(
    whep::classify_sjos_n(exc, as.list(nour)),
    class = "whep_sjos_class_input_error"
  )
  testthat::expect_error(
    whep::classify_sjos_n(
      dplyr::mutate(exc, exceedance_n_t = "5"),
      nour
    ),
    class = "whep_sjos_class_input_error"
  )
  testthat::expect_error(
    whep::classify_sjos_n(exc, nour, level_col = boundary_side),
    class = "whep_sjos_class_input_error"
  )
  testthat::expect_error(
    whep::classify_sjos_n(exc, nour, level_col = polity_code),
    class = "whep_sjos_class_input_error"
  )
})
