# test_region_classifications.R -- the regional grouping columns of
# polity_regions and polity_area_crosswalk: which ones WHEP consumes, and what
# each one's gaps are.
#
# Package data only: no network, no WHEP_* path, no pipeline build.

test_that("polity_regions ships all canonical grouping columns non-degenerately", {
  groupings <- c(
    "eu27",
    "adb_region",
    "region",
    "region_krausmann",
    "region_hanpp",
    "region_un_sub",
    "food_loss_region",
    "gleam_region",
    "emep_core"
  )
  testthat::expect_true(all(groupings %in% names(whep::polity_regions)))

  distinct_values <- vapply(
    whep::polity_regions[groupings],
    function(column) dplyr::n_distinct(column[!is.na(column)]),
    integer(1)
  )
  testthat::expect_true(all(distinct_values >= 2L))
})

test_that("the consumed groupings cover every CBS reporter", {
  cbs_codes <- whep::polity_area_crosswalk |>
    dplyr::filter(.data$cbs %in% TRUE, !is.na(.data$area_code)) |>
    dplyr::distinct(area_code = as.integer(.data$area_code)) |>
    dplyr::pull(.data$area_code)
  reporters <- whep:::.area_region_attributes() |>
    dplyr::filter(.data$area_code %in% cbs_codes)
  testthat::expect_gt(nrow(reporters), 150L)

  for (column in c("region_krausmann", "region_hanpp")) {
    testthat::expect_equal(
      sum(is.na(reporters[[column]])),
      0L,
      info = column
    )
  }
  # `region` is complete apart from Rest of World, which spans continents by
  # construction and is not a region of the classification.
  testthat::expect_equal(
    reporters$area_code[is.na(reporters$region)],
    999L
  )
})

test_that("region_un_sub is missing exactly the dissolved federations", {
  cbs_codes <- whep::polity_area_crosswalk |>
    dplyr::filter(.data$cbs %in% TRUE, !is.na(.data$area_code)) |>
    dplyr::distinct(area_code = as.integer(.data$area_code)) |>
    dplyr::pull(.data$area_code)
  reporters <- whep:::.area_region_attributes() |>
    dplyr::filter(.data$area_code %in% cbs_codes)

  testthat::expect_setequal(
    reporters$area_code[is.na(reporters$region_un_sub)],
    # Czechoslovakia, Serbia and Montenegro, USSR, Yugoslav SFR.
    c(51L, 186L, 228L, 248L)
  )
})

test_that("the region_un_sub gap costs nothing at today's coefficients", {
  feed <- whep::whep_coef_table("residue_feed_fraction")
  fractions <- feed$feed_use_fraction[
    match(
      c("Global", "Eastern Europe", "Southern Europe"),
      feed$region_un_sub
    )
  ]
  testthat::expect_false(anyNA(fractions))
  testthat::expect_equal(fractions[2], fractions[1])
  testthat::expect_equal(fractions[3], fractions[1])
})

test_that("Bhutan and Comoros are modelled individually in polity_area_crosswalk", {
  rows <- whep:::.current_area_lookup(include_unmapped = FALSE) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$area_code %in% c(18L, 45L)) |>
    dplyr::arrange(.data$area_code)

  testthat::expect_equal(rows$area_code, c(18L, 45L))
  testthat::expect_equal(rows$legacy_polity_prefix, c("BTN", "COM"))
  testthat::expect_equal(rows$fabio_code, c(18L, 45L))
  testthat::expect_true(all(rows$cbs))
  testthat::expect_equal(rows$polity_area_code, c(18L, 45L))
  testthat::expect_equal(
    rows$polity_code,
    c("BTN-1800-2025", "COM-1975-2025")
  )
})

test_that("FABIO ROW areas keep fabio_code 999 and unfolded polity_area_code", {
  folded <- c(5L, 6L, 190L, 258L)
  rows <- whep:::.current_area_lookup(include_unmapped = FALSE) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$area_code %in% folded) |>
    dplyr::arrange(.data$area_code)

  testthat::expect_equal(rows$area_code, folded)
  testthat::expect_equal(
    rows$legacy_polity_prefix,
    c("ROCE", "REUR", "RNAM", "RLAM")
  )
  testthat::expect_equal(rows$fabio_code, rep(999L, 4L))
  testthat::expect_equal(rows$polity_area_code, folded)
  testthat::expect_false(any(rows$cbs))
})

test_that("no area label in polity_regions is the literal zero", {
  table <- whep::polity_regions
  char_cols <- names(table)[vapply(table, is.character, logical(1))]
  offenders <- character(0)
  for (col in char_cols) {
    zeros <- sum(!is.na(table[[col]]) & table[[col]] == "0")
    if (zeros > 0L) {
      offenders <- c(
        offenders,
        paste0("polity_regions$", col, " (", zeros, ")")
      )
    }
  }
  testthat::expect_gt(length(char_cols), 5L)
  testthat::expect_equal(offenders, character(0))
})
