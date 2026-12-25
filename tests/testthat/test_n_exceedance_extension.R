# A country-resolution exceedance fixture: crop 2511 partly exceeds, crop 2513
# is fully within the boundary (zero exceedance).
.nex_exceedance_fixture <- function() {
  tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~exceedance_n_t,
    ~within_boundary_n_t,
    ~actual_n_t,
    ~production_n_t,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8, 12,
    2010L, "AUS-1901-2025", 2513L, 0, 4, 4, 7
  )
}

testthat::test_that("the exceedance category carries exceedance_n_t", {
  out <- whep::build_n_exceedance_extension(
    .nex_exceedance_fixture(),
    category = "exceedance"
  )
  testthat::expect_equal(out$impact_u, c(5, 0))
  testthat::expect_true(all(out$method_n_exceedance == "exceedance"))
})

testthat::test_that("the within_boundary category carries within_boundary_n_t", {
  out <- whep::build_n_exceedance_extension(
    .nex_exceedance_fixture(),
    category = "within_boundary"
  )
  testthat::expect_equal(out$impact_u, c(3, 4))
  testthat::expect_true(all(out$method_n_exceedance == "within_boundary"))
})

testthat::test_that("the production category carries production_n_t", {
  out <- whep::build_n_exceedance_extension(
    .nex_exceedance_fixture(),
    category = "production"
  )
  testthat::expect_equal(out$impact_u, c(12, 7))
  testthat::expect_true(all(out$method_n_exceedance == "production"))
})

testthat::test_that("the default category is exceedance", {
  out <- whep::build_n_exceedance_extension(.nex_exceedance_fixture())
  testthat::expect_true(all(out$method_n_exceedance == "exceedance"))
})

testthat::test_that("the extension contract columns exist", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_n_exceedance_extension(.nex_exceedance_fixture())
  pointblank::expect_col_exists(
    out,
    c("year", "polity_code", "item_cbs_code", "impact_u", "method_n_exceedance")
  )
})

testthat::test_that("an unknown category is rejected", {
  testthat::expect_error(
    whep::build_n_exceedance_extension(
      .nex_exceedance_fixture(),
      category = "surplus"
    )
  )
})

testthat::test_that("the per-crop key is preserved and zero-impact kept", {
  out <- whep::build_n_exceedance_extension(
    .nex_exceedance_fixture(),
    category = "exceedance"
  )
  # Both crops survive: the zero-exceedance crop 2513 is kept (it still trades).
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_setequal(out$item_cbs_code, c(2511L, 2513L))
})

testthat::test_that("rows with a missing key are dropped and reported", {
  exceedance <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~exceedance_n_t,
    ~within_boundary_n_t,
    ~actual_n_t,
    ~production_n_t,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8, 12,
    2010L, NA_character_, 2513L, 1, 1, 2, 3
  )
  # The drop stays, but it now names what it removed: an incomplete key is a
  # defensible reason to exclude a row and not a reason to do it in silence
  # (#1173).
  testthat::expect_warning(
    whep::build_n_exceedance_extension(exceedance),
    class = "whep_nex_incomplete_key"
  )
  testthat::expect_warning(
    whep::build_n_exceedance_extension(exceedance),
    "1 t N"
  )
  out <- suppressWarnings(whep::build_n_exceedance_extension(exceedance))
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$item_cbs_code, 2511L)
})

testthat::test_that("a dropped non-finite impact is named, not swallowed", {
  # The key drop runs BEFORE the finiteness check, so an incomplete-key row
  # with an infinite impact leaves without .nex_validate_impact() ever seeing
  # it. That is the right order (the row has no footprint to attach to) and
  # exactly the round trip that must not be silent.
  exceedance <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~exceedance_n_t,
    ~within_boundary_n_t,
    ~actual_n_t,
    ~production_n_t,
    2010L, "AUS-1901-2025", 2511L, 5, 3, 8, 12,
    2010L, "AUS-1901-2025", NA_integer_, Inf, 1, 2, 3
  )
  testthat::expect_warning(
    whep::build_n_exceedance_extension(exceedance),
    class = "whep_nex_incomplete_key"
  )
  out <- suppressWarnings(whep::build_n_exceedance_extension(exceedance))
  testthat::expect_equal(nrow(out), 1L)
})

testthat::test_that("a complete-key extension reports nothing", {
  testthat::expect_no_warning(
    whep::build_n_exceedance_extension(.nex_exceedance_fixture())
  )
})

testthat::test_that("signed crop-attributed exceedance is retained", {
  bad <- dplyr::mutate(
    .nex_exceedance_fixture(),
    exceedance_n_t = dplyr::if_else(
      .data$item_cbs_code == 2511L,
      -1,
      .data$exceedance_n_t
    ),
    attribution_method = "signed_crop_surplus_share"
  )
  out <- whep::build_n_exceedance_extension(bad)
  testthat::expect_equal(out$impact_u, c(-1, 0))
})

testthat::test_that("non-finite footprint attributions are rejected", {
  bad <- dplyr::mutate(
    .nex_exceedance_fixture(),
    exceedance_n_t = dplyr::if_else(
      .data$item_cbs_code == 2511L,
      NA_real_,
      .data$exceedance_n_t
    )
  )
  testthat::expect_error(
    whep::build_n_exceedance_extension(bad),
    "finite"
  )
})

testthat::test_that("explicit cell residuals block mandatory crop footprints", {
  unresolved <- dplyr::mutate(
    .nex_exceedance_fixture(),
    attribution_status = "undefined_zero_denominator",
    attribution_record_type = dplyr::if_else(
      dplyr::row_number() == 1L,
      "cell_residual",
      "crop_allocation"
    ),
    unallocated_positive_overshoot_n_t = dplyr::if_else(
      dplyr::row_number() == 1L,
      2,
      0
    )
  )
  testthat::expect_error(
    whep::build_n_exceedance_extension(unresolved),
    class = "whep_n_attribution_undefined"
  )
})

testthat::test_that("build_n_exceedance_extension supports polity_code without area_code", {
  exc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2015L, "ESP-1800-2025", 2511L,          5,               3,                    8,
    2015L, "SDN-2011-2025", 2513L,          0,               4,                    4,
    2015L, NA_character_,   2511L,          2,               1,                    3
  )
  testthat::expect_warning(
    out <- whep::build_n_exceedance_extension(exc, category = "exceedance"),
    class = "whep_nex_incomplete_key"
  )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_named(
    out,
    c("year", "polity_code", "item_cbs_code", "impact_u", "method_n_exceedance")
  )
  testthat::expect_equal(out$polity_code, c("ESP-1800-2025", "SDN-2011-2025"))
  testthat::expect_equal(out$impact_u, c(5, 0))
})

testthat::test_that("build_n_exceedance_extension prefers polity_code over legacy area_code", {
  polity <- .nex_exceedance_fixture()
  legacy <- polity |>
    dplyr::mutate(area_code = 10L) |>
    dplyr::select(-"polity_code")

  for (cat_name in c("exceedance", "within_boundary", "production")) {
    out_area <- whep::build_n_exceedance_extension(legacy, category = cat_name)
    out_pol <- whep::build_n_exceedance_extension(polity, category = cat_name)
    testthat::expect_false("area_code" %in% names(out_pol))
    testthat::expect_true("polity_code" %in% names(out_pol))
    testthat::expect_equal(out_pol$impact_u, out_area$impact_u)
    testthat::expect_identical(
      out_pol$method_n_exceedance,
      out_area$method_n_exceedance
    )
  }

  both <- dplyr::mutate(polity, area_code = 10L)
  out_both <- whep::build_n_exceedance_extension(both)
  testthat::expect_true("polity_code" %in% names(out_both))
  testthat::expect_false("area_code" %in% names(out_both))
  testthat::expect_equal(out_both$impact_u, c(5, 0))
})

testthat::test_that("build_n_exceedance_extension handles NA attribution_status and all-incomplete keys", {
  mixed_status <- dplyr::mutate(
    .nex_exceedance_fixture(),
    attribution_status = c(NA_character_, "undefined_negative_total")
  )
  testthat::expect_error(
    whep::build_n_exceedance_extension(mixed_status),
    class = "whep_n_attribution_undefined"
  )

  all_bad <- dplyr::mutate(
    .nex_exceedance_fixture(),
    polity_code = NA_character_
  )
  testthat::expect_warning(
    empty_out <- whep::build_n_exceedance_extension(all_bad),
    class = "whep_nex_incomplete_key"
  )
  testthat::expect_equal(nrow(empty_out), 0L)
  testthat::expect_named(
    empty_out,
    c("year", "polity_code", "item_cbs_code", "impact_u", "method_n_exceedance")
  )
})
