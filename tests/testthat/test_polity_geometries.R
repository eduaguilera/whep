testthat::test_that("get_polity_geometries validates polity_codes type", {
  testthat::expect_error(
    whep::get_polity_geometries(203L),
    class = "whep_invalid_polity_codes"
  )
  testthat::expect_error(
    whep::get_polity_geometries(TRUE),
    class = "whep_invalid_polity_codes"
  )
  testthat::expect_error(
    whep::get_polity_geometries(factor("ESP-1800-2025")),
    class = "whep_invalid_polity_codes"
  )
  testthat::expect_error(
    whep::get_polity_geometries(list("ESP-1800-2025")),
    class = "whep_invalid_polity_codes"
  )
})

testthat::test_that("get_polity_geometries handles NULL, empty, NA, and dups", {
  all_geoms <- whep::get_polity_geometries()
  testthat::expect_identical(all_geoms, whep::polities)
  testthat::expect_s3_class(all_geoms, "sf")

  testthat::skip_if_not_installed("sf")

  empty <- whep::get_polity_geometries(character(0))
  testthat::expect_identical(nrow(empty), 0L)
  testthat::expect_s3_class(empty, "sf")
  testthat::expect_s3_class(sf::st_geometry(empty), "sfc")

  na_only <- whep::get_polity_geometries(NA_character_)
  testthat::expect_identical(nrow(na_only), 0L)
  testthat::expect_s3_class(sf::st_geometry(na_only), "sfc")

  mixed <- whep::get_polity_geometries(c("AFG-1919-2025", NA_character_))
  testthat::expect_identical(mixed$polity_code, "AFG-1919-2025")
  testthat::expect_s3_class(sf::st_geometry(mixed), "sfc")

  dups <- whep::get_polity_geometries(c("AFG-1919-2025", "AFG-1919-2025"))
  testthat::expect_identical(nrow(dups), 1L)
  testthat::expect_identical(dups$polity_code, "AFG-1919-2025")

  missing <- whep::get_polity_geometries("NO-SUCH-POLITY-9999")
  testthat::expect_identical(nrow(missing), 0L)
  testthat::expect_s3_class(sf::st_geometry(missing), "sfc")
})

testthat::test_that("get_polity_geometries guards sf availability cleanly", {
  testthat::local_mocked_bindings(
    .sf_namespace_available = function() FALSE,
    .package = "whep"
  )
  testthat::expect_error(
    whep::get_polity_geometries("AFG-1919-2025"),
    class = "whep_sf_required"
  )
  testthat::expect_error(
    whep::get_polity_geometries(character(0)),
    class = "whep_sf_required"
  )
  # Invalid non-character codes abort with type error even without sf
  testthat::expect_error(
    whep::get_polity_geometries(203L),
    class = "whep_invalid_polity_codes"
  )
  # Whole-table retrieval still works without sf
  testthat::expect_identical(whep::get_polity_geometries(), whep::polities)
})
