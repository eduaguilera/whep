# Polity-native spatial support tests (R/spatial_support.R, whep#1674) --------

.ss_polity_support <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 40.25, "AUS-1901-2025",       1901L,     2025L,        100000,         20000,
    0.25, 40.25, "BWA-1966-2025",       1966L,     2025L,        100000,         60000,
    0.75, 40.25, "AUS-1901-2025",       1901L,     2025L,        100000,         40000
  )
}

.ss_legacy_support <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 40.25,        10L,       1901L,     2025L,        100000,         20000,
    0.25, 40.25,        20L,       1966L,     2025L,        100000,         60000,
    0.75, 40.25,        10L,       1901L,     2025L,        100000,         40000
  )
}

testthat::test_that(".carbon_cell_support runs purely on polity_code with exact parity", {
  out_pol <- whep:::.carbon_cell_support(.ss_polity_support(), year = 2015L)
  out_leg <- whep:::.carbon_cell_support(.ss_legacy_support(), year = 2015L)

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_identical(unique(out_pol$year), 2015L)
  pointblank::expect_col_exists(
    out_pol,
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "cell_area_ha",
      "land_area_ha",
      "cell_area_frac"
    )
  )

  # Land conservation and cell partition invariants
  testthat::expect_equal(
    sum(out_pol$land_area_ha),
    sum(.ss_polity_support()$land_area_ha)
  )
  per_cell <- dplyr::summarise(
    out_pol,
    total = sum(.data$cell_area_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_equal(per_cell$total, rep(1, nrow(per_cell)))

  # Exact numerical parity against legacy area_code support
  ord_pol <- dplyr::arrange(out_pol, .data$lon, .data$lat, .data$polity_code)
  ord_leg <- dplyr::arrange(out_leg, .data$lon, .data$lat, .data$area_code)
  testthat::expect_equal(ord_pol$land_area_ha, ord_leg$land_area_ha)
  testthat::expect_equal(ord_pol$cell_area_frac, ord_leg$cell_area_frac)
})

testthat::test_that(".carbon_cell_support resolves reporting_polity_code and Boundary-1 area_code", {
  # Pure reporting_polity_code (no polity_code, no area_code)
  rep_sup <- dplyr::rename(
    .ss_polity_support(),
    reporting_polity_code = "polity_code"
  )
  out_rep <- whep:::.carbon_cell_support(rep_sup, year = 2015L)
  out_pol <- whep:::.carbon_cell_support(.ss_polity_support(), year = 2015L)
  testthat::expect_false("area_code" %in% names(out_rep))
  testthat::expect_identical(out_rep, out_pol)

  # Legacy area_code-only input requested with geographic_key = "polity"
  out_b1 <- whep:::.carbon_cell_support(
    .ss_legacy_support(),
    year = 2015L,
    geographic_key = "polity"
  )
  testthat::expect_false("area_code" %in% names(out_b1))
  testthat::expect_identical(out_b1, out_pol)

  # Unmapped area_code aborts loudly under geographic_key = "polity"
  unmapped <- dplyr::mutate(.ss_legacy_support(), area_code = 777L)
  testthat::expect_error(
    whep:::.carbon_cell_support(
      unmapped,
      year = 2015L,
      geographic_key = "polity"
    ),
    class = "whep_polity_grid_identity"
  )
})

testthat::test_that(".carbon_cell_support polity path handles dry cells and invalid land", {
  dry <- dplyr::mutate(.ss_polity_support(), land_area_ha = c(0, 0, 40000))
  testthat::expect_warning(
    out <- whep:::.carbon_cell_support(dry, year = 2015L),
    "hold no land"
  )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_identical(out$lon, 0.75)
  testthat::expect_equal(out$cell_area_frac, 1)

  bad_land <- dplyr::mutate(
    .ss_polity_support(),
    land_area_ha = c(-1, 60000, 40000)
  )
  testthat::expect_error(
    whep:::.carbon_cell_support(bad_land, year = 2015L),
    class = "whep_polity_grid_area"
  )
})

testthat::test_that(".carbon_discount_duplicates and .carbon_drop_unkeyed work on pure polity_code", {
  inland_pol <- .ss_polity_support() |>
    dplyr::mutate(polity_area_ha = c(25000, 75000, 100000)) |>
    dplyr::bind_rows(tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = NA_character_,
      start_year = 1901L,
      end_year = 2025L,
      cell_area_ha = 100000,
      land_area_ha = 80000,
      polity_area_ha = 100000
    ))
  inland_leg <- .ss_legacy_support() |>
    dplyr::mutate(polity_area_ha = c(25000, 75000, 100000)) |>
    dplyr::bind_rows(tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      area_code = NA_integer_,
      start_year = 1901L,
      end_year = 2025L,
      cell_area_ha = 100000,
      land_area_ha = 80000,
      polity_area_ha = 100000
    ))

  msg <- testthat::capture_messages(
    disc_pol <- whep:::.carbon_discount_duplicates(
      inland_pol,
      by = c("lon", "lat")
    )
  )
  disc_leg <- suppressMessages(
    whep:::.carbon_discount_duplicates(inland_leg, by = c("lon", "lat"))
  )
  testthat::expect_true(any(grepl("polity_code", msg)))
  testthat::expect_false("area_code" %in% names(disc_pol))
  testthat::expect_equal(disc_pol$land_area_ha, disc_leg$land_area_ha)
  testthat::expect_equal(nrow(disc_pol), 3L)

  # Unkeyed drop on pure polity_code warns naming polity_code and keeps keyed
  unkeyed_pol <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~land_area_ha, ~start_year, ~end_year,
    0.25, 40.25, NA_character_,            6e6,       1895L,     1960L,
    0.75, 40.25, "AUS-1901-2025",          1e6,       1901L,     2025L
  )
  warned <- testthat::capture_warnings(
    kept <- whep:::.carbon_drop_unkeyed(unkeyed_pol)
  )
  testthat::expect_false("area_code" %in% names(kept))
  testthat::expect_equal(nrow(kept), 1L)
  testthat::expect_identical(kept$polity_code, "AUS-1901-2025")
  testthat::expect_true(any(grepl("no .*polity_code", warned)))
  testthat::expect_true(any(grepl("Per year, the dropped land", warned)))
})

testthat::test_that(".normalize_carbon_support handles polity_code and reporting_polity_code", {
  pol <- whep:::.carbon_cell_support(.ss_polity_support(), year = 2015L)
  rep <- dplyr::rename(pol, reporting_polity_code = "polity_code")

  norm_pol <- whep:::.normalize_carbon_support(pol)
  norm_rep <- whep:::.normalize_carbon_support(rep)
  testthat::expect_false("area_code" %in% names(norm_pol))
  testthat::expect_false("area_code" %in% names(norm_rep))
  testthat::expect_identical(norm_rep$polity_code, norm_pol$polity_code)
  testthat::expect_equal(norm_rep$cell_area_frac, norm_pol$cell_area_frac)

  dup <- dplyr::bind_rows(pol[1, ], pol[1, ])
  testthat::expect_error(
    whep:::.normalize_carbon_support(dup),
    class = "whep_polity_grid_duplicate"
  )
})
