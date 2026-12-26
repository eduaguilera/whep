testthat::test_that("footprint_scope builds a one-row record with defaults", {
  testthat::skip_if_not_installed("pointblank")
  scope <- whep::footprint_scope("cropland", "ha", "FABIO-MRIO")

  scope |>
    pointblank::expect_col_exists(
      c(
        "stressor",
        "units",
        "method",
        "boundary",
        "allocation",
        "vintage",
        "limitations"
      )
    )
  testthat::expect_equal(nrow(scope), 1)
  testthat::expect_equal(scope$allocation, "mass")
  testthat::expect_true(is.na(scope$vintage))
})

testthat::test_that("footprint_scope applies detail overrides", {
  scope <- whep::footprint_scope(
    "cropland",
    "ha",
    "land-balance",
    details = list(vintage = "1850-2023", allocation = "economic")
  )

  testthat::expect_equal(scope$vintage, "1850-2023")
  testthat::expect_equal(scope$allocation, "economic")
  testthat::expect_equal(scope$method, "land-balance")
})

testthat::test_that("footprint_scope keeps a one-row result when a detail
  is explicitly overridden with NULL", {
  scope <- whep::footprint_scope(
    "cropland",
    "ha",
    "FABIO-MRIO",
    details = list(vintage = NULL)
  )

  testthat::expect_equal(nrow(scope), 1)
  testthat::expect_true(is.na(scope$vintage))
})

testthat::test_that("footprint_scope rejects bad inputs", {
  testthat::expect_error(
    whep::footprint_scope("", "ha", "m"),
    "non-empty string"
  )
  testthat::expect_error(
    whep::footprint_scope("a", "ha", "m", details = list(bogus = 1)),
    "Unknown"
  )
})

testthat::test_that("attach/get scope round-trips", {
  scope <- whep::footprint_scope("cropland", "ha", "FABIO-MRIO")
  result <- whep::attach_scope(tibble::tibble(value = 1), scope)

  testthat::expect_equal(whep::get_scope(result), scope)
  testthat::expect_null(whep::get_scope(tibble::tibble(value = 1)))
})

testthat::test_that("footprint_scope rejects unnamed, duplicate, df details", {
  testthat::expect_error(
    whep::footprint_scope("cropland", "ha", "m", details = list("economic")),
    "named list"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = list(allocation = "mass", "extra")
    ),
    "named list"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = list(vintage = "1900", vintage = "2000")
    ),
    "Duplicate"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = data.frame(vintage = "2020")
    ),
    "named list"
  )
  testthat::expect_error(
    whep::footprint_scope("cropland", "ha", "m", details = "bad"),
    "named list"
  )
})

testthat::test_that("footprint_scope rejects non-scalar/bad-type details", {
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = list(vintage = c("1900", "2000"))
    ),
    "single string"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = list(boundary = character(0))
    ),
    "single string"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = list(boundary = 123)
    ),
    "single string"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = list(allocation = TRUE)
    ),
    "single string"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = list(limitations = list("note"))
    ),
    "single string"
  )
  testthat::expect_error(
    whep::footprint_scope("   ", "ha", "m"),
    "non-empty string"
  )
  testthat::expect_error(
    whep::footprint_scope("cropland", "\t\n", "m"),
    "non-empty string"
  )
})

testthat::test_that("footprint_scope keeps character cols on scalar NA", {
  scope <- whep::footprint_scope(
    c(k = "cropland"),
    "ha",
    "FABIO-MRIO",
    details = list(boundary = NA, allocation = NULL, vintage = NA)
  )
  testthat::expect_identical(nrow(scope), 1L)
  testthat::expect_null(names(scope$stressor))
  testthat::expect_true(all(vapply(scope, is.character, logical(1L))))
  testthat::expect_true(is.na(scope$boundary))
  testthat::expect_true(is.na(scope$allocation))
  testthat::expect_true(is.na(scope$vintage))
})

testthat::test_that("get_scope uses exact attribute matching", {
  obj <- structure(tibble::tibble(value = 1), whep_scope_extra = "wrong")
  testthat::expect_null(whep::get_scope(obj))
})

testthat::test_that("attach_scope validates x and scope and preserves access", {
  scope <- whep::footprint_scope("cropland", "ha", "FABIO-MRIO")
  testthat::expect_error(
    whep::attach_scope(NULL, scope),
    "NULL"
  )
  testthat::expect_error(
    whep::attach_scope(tibble::tibble(value = 1), "not-a-scope"),
    "scope"
  )
  testthat::expect_error(
    whep::attach_scope(tibble::tibble(value = 1), scope[0L, ]),
    "scope"
  )
  testthat::expect_error(
    whep::attach_scope(
      tibble::tibble(value = 1),
      dplyr::bind_rows(scope, scope)
    ),
    "scope"
  )
  testthat::expect_error(
    whep::attach_scope(
      tibble::tibble(value = 1),
      dplyr::select(scope, -"vintage")
    ),
    "scope"
  )
  testthat::expect_error(
    whep::attach_scope(
      tibble::tibble(value = 1),
      dplyr::mutate(scope, stressor = NA_character_)
    ),
    "non-empty string"
  )

  # data.table copy safety and restricted provenance preservation
  r_src <- whep::whep_carry_access(
    tibble::tibble(data_access = "restricted")
  )
  r_tbl <- whep::whep_carry_access(tibble::tibble(value = 1), r_src)
  r_tbl_scoped <- whep::attach_scope(r_tbl, scope)
  testthat::expect_identical(whep::whep_data_access(r_tbl_scoped), "restricted")
  testthat::expect_identical(whep::get_scope(r_tbl_scoped), scope)

  dt <- whep::whep_carry_access(data.table::data.table(value = 1:2), r_src)
  dt_scoped <- whep::attach_scope(dt, scope)
  testthat::expect_null(whep::get_scope(dt))
  testthat::expect_identical(whep::get_scope(dt_scoped), scope)
  testthat::expect_identical(whep::whep_data_access(dt_scoped), "restricted")
})
