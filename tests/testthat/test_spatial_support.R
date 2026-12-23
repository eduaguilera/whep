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
  testthat::skip_if_not_installed("pointblank")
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

testthat::test_that(".carbon_discount_duplicates matches .carbon_duplicate_frac across overlap shapes", {
  # 1: partial excess (unkeyed 80k + kept 60k = 140k > 100k -> frac = 40/80 = 0.5)
  # 2: coastal copy of single kept claim (unkeyed 40k == kept 40k, cell 70k -> frac = 1, dropped)
  # 3: coastal copy of sum of kept claims (unkeyed 50k == 20k+30k, cell 80k -> frac = 1, dropped)
  # 4: all-unkeyed overlapping cell (two 60k claims in 100k cell -> frac = 20/120 = 1/6)
  # 5: NA polity_area_ha -> no overlap, kept untouched
  sup <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~cell_area_ha, ~land_area_ha, ~polity_area_ha,
    0.25, 10.25,        10L,        100000,         60000,           60000,
    0.25, 10.25, NA_integer_,       100000,         80000,           80000,
    0.75, 10.25,        10L,         70000,         40000,           40000,
    0.75, 10.25, NA_integer_,        70000,         40000,           40000,
    1.25, 10.25,        10L,         80000,         20000,           20000,
    1.25, 10.25,        20L,         80000,         30000,           30000,
    1.25, 10.25, NA_integer_,        80000,         50000,           50000,
    1.75, 10.25, NA_integer_,       100000,         60000,           60000,
    1.75, 10.25, NA_integer_,       100000,         60000,           60000,
    2.25, 10.25,        10L,        100000,         50000,        NA_real_,
    2.25, 10.25, NA_integer_,       100000,         80000,           80000
  )
  out <- suppressMessages(
    whep:::.carbon_discount_duplicates(sup, by = c("lon", "lat"))
  )
  ref <- sup |>
    dplyr::mutate(
      duplicate_frac = whep:::.carbon_duplicate_frac(
        .data$polity_area_ha,
        .data$cell_area_ha,
        is.na(.data$area_code)
      ),
      .by = c("lon", "lat")
    ) |>
    dplyr::filter(.data$duplicate_frac < 1) |>
    dplyr::mutate(
      land_area_ha = .data$land_area_ha * (1 - .data$duplicate_frac)
    ) |>
    dplyr::select(-"duplicate_frac")

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_null(attr(out, ".internal.selfref"))
  testthat::expect_equal(out, ref, tolerance = 1e-12)
})

# Policy 13: active-set cell shares and containment guard (#1310) --------------

testthat::test_that(".carbon_cell_support active_polities unhalves DEU and guards containment", {
  sup <- tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    10.25, 51.25, "DEU-1949-1990",      1949L,     1990L,        100000,         90000,
    10.25, 51.25, "F78-1949-1990",      1949L,     1990L,        100000,         60000,
    10.25, 51.25, "F77-1949-1990",      1949L,     1990L,        100000,         30000,
    98.25, 24.25, "CHN-1950-2025",      1950L,     2025L,        100000,         60000,
    98.25, 24.25, "MMR-1885-2025",      1885L,     2025L,        100000,         45000
  )
  # Without active_polities, DEU is halved to 0.500 by unused F77/F78
  halved <- whep:::.carbon_cell_support(sup, year = 1970L)
  deu_halved <- dplyr::filter(halved, .data$polity_code == "DEU-1949-1990")
  testthat::expect_equal(deu_halved$cell_area_frac, 0.5)

  # With active_polities, DEU gets 1.000 and CHN/MMR border sliver sums to 1.0
  active <- whep:::.carbon_cell_support(
    sup,
    year = 1970L,
    active_polities = c("DEU-1949-1990", "CHN-1950-2025", "MMR-1885-2025")
  )
  deu_fixed <- dplyr::filter(active, .data$polity_code == "DEU-1949-1990")
  testthat::expect_equal(deu_fixed$cell_area_frac, 1)
  sliver <- dplyr::filter(
    active,
    .data$polity_code %in% c("CHN-1950-2025", "MMR-1885-2025")
  )
  testthat::expect_equal(sum(sliver$cell_area_frac), 1, tolerance = 1e-12)
  testthat::expect_equal(
    sliver$cell_area_frac,
    c(60000, 45000) / 105000,
    tolerance = 1e-12
  )

  # Containment overlap (1-hop and 2-hop) aborts loudly
  testthat::expect_error(
    whep:::.carbon_cell_support(
      sup,
      year = 1970L,
      active_polities = c("FRA-1919-2025", "FRA-67-1919-2025")
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_error(
    whep:::.carbon_cell_support(
      sup,
      year = 2000L,
      active_polities = c("CHL-1902-2025", "CHL-BI-1976-2025")
    ),
    class = "whep_error_containment_overlap"
  )

  # Default support = NULL with active_polities auto-selects polity mode
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) sup,
    .package = "whep"
  )
  auto_pol <- whep:::.carbon_cell_support(
    year = 1970L,
    active_polities = "DEU-1949-1990"
  )
  testthat::expect_identical(auto_pol$polity_code, "DEU-1949-1990")
  testthat::expect_equal(auto_pol$cell_area_frac, 1)
})

testthat::test_that(".carbon_year_support builds year-aware polity support and .sci_read_country_grid drops snapshot year", {
  sup <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha,
    37.75, 55.75, "F228-1945-1991",       1945L,     1991L,        100000,          100000,         90000,
    37.75, 55.75, "RUS-1991-2014",        1991L,     2014L,        100000,          100000,         90000,
    37.75, 55.75, "RUS-2014-2025",        2014L,     2025L,        100000,          100000,         90000,
    10.25, 51.25, "DEU-1949-1990",        1949L,     1990L,        100000,           90000,         90000,
    10.25, 51.25, "F78-1949-1990",        1949L,     1990L,        100000,           60000,         60000,
    10.25, 51.25, "F77-1949-1990",        1949L,     1990L,        100000,           30000,         30000,
    35.25, -6.25, "TZA-1961-1964",        1961L,     1964L,        100000,           80000,         80000,
    33.25, 35.25, "CYP-1879-2025",        1879L,     2025L,        100000,           50000,         50000
  )

  # 1961: USSR active, DEU unhalved (F77/F78 dropped), F215 synthesised from TZA
  y1961 <- whep:::.carbon_year_support(
    sup,
    year = 1961L,
    active_polities = c(
      "F228-1945-1991",
      "DEU-1949-1990",
      "F215-1961-1964",
      "CYP-1960-1975"
    )
  )
  testthat::expect_identical(unique(y1961$year), 1961L)
  testthat::expect_false("area_code" %in% names(y1961))
  testthat::expect_setequal(
    y1961$polity_code,
    c("F228-1945-1991", "DEU-1949-1990", "F215-1961-1964", "CYP-1960-1975")
  )
  deu <- dplyr::filter(y1961, .data$polity_code == "DEU-1949-1990")
  testthat::expect_equal(deu$cell_area_frac, 1, tolerance = 1e-12)

  # 2015: CYP-RA-1975-2025 resolves onto CYP-1879-2025 cells; RUS-2014-2025 active
  y2015 <- whep:::.carbon_year_support(
    sup,
    year = 2015L,
    active_polities = c("RUS-2014-2025", "CYP-RA-1975-2025")
  )
  testthat::expect_setequal(
    y2015$polity_code,
    c("RUS-2014-2025", "CYP-RA-1975-2025")
  )

  # .sci_read_country_grid() is a static snapshot and must not carry year = 2015
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) sup,
    .package = "whep"
  )
  snap <- whep:::.sci_read_country_grid(geographic_key = "polity")
  testthat::expect_false("year" %in% names(snap))
  testthat::expect_true("polity_code" %in% names(snap))
})

testthat::test_that(".carbon_year_support uses overlap layer for exact reporting footprints (#1812, #1816)", {
  sup <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,         ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha, ~support_role,
    # Interior Morocco: gross MAR-1979 (partition) vs exact MAR-XESH (overlap)
    -5.25,  33.75,  "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -5.25,  33.75,  "MAR-XESH-1975-2025",       1975L,     2025L,        100000,          100000,        100000, "overlap",
    # Morocco / Western Sahara border cell: MAR-XESH 60% + ESH 40%
    -11.25, 27.75,  "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -11.25, 27.75,  "MAR-XESH-1975-2025",       1975L,     2025L,        100000,           60000,         60000, "overlap",
    -11.25, 27.75,  "ESH-1975-2025",            1975L,     2025L,        100000,           40000,         40000, "partition",
    # Interior Western Sahara: ESH only; MAR-1979 gross claim must be dropped
    -13.25, 24.25,  "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -13.25, 24.25,  "ESH-1975-2025",            1975L,     2025L,        100000,          100000,        100000, "partition",
    # Unrequested overlap polity must never leak into output
    135.25, -25.25, "AUS-1901-2025",            1901L,     2025L,        100000,          100000,        100000, "partition",
    135.25, -25.25, "AUS-XVIC-1901-2025",       1901L,     2025L,        100000,           90000,         90000, "overlap",
    # 1961 Rwanda + Burundi (overlap) replacing Ruanda-Urundi (partition)
    29.75,  -2.25,  "RWB-1922-1962",            1922L,     1962L,        100000,          100000,        100000, "partition",
    29.75,  -2.25,  "RWA-1922-1962",            1922L,     1962L,        100000,           55000,         55000, "overlap",
    29.75,  -2.25,  "BDI-1922-1962",            1922L,     1962L,        100000,           45000,         45000, "overlap",
    # 1963 Malaysia (partition) + Singapore (overlap): both active, neither lost
    102.25,  3.25,  "MYS-1963-1965",            1963L,     1965L,        100000,          100000,        100000, "partition",
    103.75,  1.25,  "MYS-1963-1965",            1963L,     1965L,        100000,           60000,         60000, "partition",
    103.75,  1.25,  "SGP-1963-1965",            1963L,     1965L,        100000,           30000,         30000, "overlap"
  )

  # 2020 Morocco + Western Sahara: MAR-XESH gets ONLY non-ESH cells, zero MAR-1979
  out_2020 <- whep:::.carbon_year_support(
    sup,
    year = 2020L,
    active_polities = c("MAR-XESH-1975-2025", "ESH-1975-2025", "AUS-1901-2025")
  )
  testthat::expect_false(any(
    c("MAR-1979-2025", "AUS-XVIC-1901-2025") %in% out_2020$polity_code
  ))
  mar <- dplyr::filter(out_2020, .data$polity_code == "MAR-XESH-1975-2025") |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(mar$lon, c(-11.25, -5.25))
  testthat::expect_equal(mar$land_area_ha, c(60000, 100000))
  testthat::expect_equal(mar$cell_area_frac, c(0.6, 1))
  # Interior Western Sahara cell belongs 100% to ESH with zero Morocco claim
  esh_in <- dplyr::filter(out_2020, .data$lon == -13.25)
  testthat::expect_identical(esh_in$polity_code, "ESH-1975-2025")
  testthat::expect_equal(esh_in$cell_area_frac, 1)
  # Every cell sums to 1.0
  per_cell <- dplyr::summarise(
    out_2020,
    total = sum(.data$cell_area_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_equal(max(per_cell$total), 1, tolerance = 1e-12)
  testthat::expect_equal(min(per_cell$total), 1, tolerance = 1e-12)

  # Default support = NULL reads read_polycell_support(role = "all")
  seen_role <- NULL
  testthat::local_mocked_bindings(
    read_polycell_support = function(..., role = "partition") {
      seen_role <<- role
      if (identical(role, "all")) {
        sup
      } else {
        dplyr::filter(sup, .data$support_role != "overlap")
      }
    },
    .package = "whep"
  )
  out_default <- whep:::.carbon_year_support(
    year = 2020L,
    active_polities = c("MAR-XESH-1975-2025", "ESH-1975-2025")
  )
  testthat::expect_identical(seen_role, "all")
  testthat::expect_identical(
    dplyr::filter(out_default, .data$lon == -13.25)$polity_code,
    "ESH-1975-2025"
  )

  # 1961 Rwanda + Burundi replace RWB-1922-1962 cleanly
  out_1961 <- whep:::.carbon_year_support(
    sup,
    year = 1961L,
    active_polities = c("RWA-1922-1962", "BDI-1922-1962")
  )
  rwb_cell <- dplyr::filter(out_1961, .data$lon == 29.75) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    rwb_cell$polity_code,
    c("BDI-1922-1962", "RWA-1922-1962")
  )
  testthat::expect_equal(rwb_cell$cell_area_frac, c(0.45, 0.55))

  # 1963 Malaysia + Singapore: active partition container MYS is preserved
  out_1963 <- whep:::.carbon_year_support(
    sup,
    year = 1963L,
    active_polities = c("MYS-1963-1965", "SGP-1963-1965")
  )
  mys_cells <- dplyr::filter(out_1963, .data$polity_code == "MYS-1963-1965")
  testthat::expect_equal(nrow(mys_cells), 2L)
  sgp_cell <- dplyr::filter(out_1963, .data$lon == 103.75) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    sgp_cell$polity_code,
    c("MYS-1963-1965", "SGP-1963-1965")
  )
  testthat::expect_equal(sum(sgp_cell$cell_area_frac), 1, tolerance = 1e-12)

  # active_polities = NULL keeps partition layer only and never leaks overlap
  out_null <- whep:::.carbon_year_support(sup, year = 2020L)
  testthat::expect_false(any(
    c("MAR-XESH-1975-2025", "AUS-XVIC-1901-2025") %in% out_null$polity_code
  ))
})

testthat::test_that(".carbon_cell_support resolves requested overlap polities without dropping neighbours (#1812, #1816)", {
  sup <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,         ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha, ~support_role,
    -5.25,  33.75,  "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -5.25,  33.75,  "MAR-XESH-1975-2025",       1975L,     2025L,        100000,          100000,        100000, "overlap",
    -11.25, 27.75,  "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -11.25, 27.75,  "MAR-XESH-1975-2025",       1975L,     2025L,        100000,           60000,         60000, "overlap",
    -11.25, 27.75,  "ESH-1975-2025",            1975L,     2025L,        100000,           40000,         40000, "partition",
    -13.25, 24.25,  "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -13.25, 24.25,  "ESH-1975-2025",            1975L,     2025L,        100000,          100000,        100000, "partition",
    34.75,  31.75,  "ISR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    34.75,  31.75,  "ISR-RA-1967-2025",         1967L,     2025L,        100000,           70000,         70000, "overlap",
    34.75,  31.75,  "PSE-1948-2025",            1948L,     2025L,        100000,           30000,         30000, "partition",
    33.25,  34.75,  "CYP-1879-2025",            1879L,     2025L,        100000,           80000,         80000, "partition",
    33.25,  34.75,  "CYP-RA-1975-2025",         1975L,     2025L,        100000,           60000,         60000, "overlap",
    33.75,  35.25,  "CYP-1879-2025",            1879L,     2025L,        100000,           50000,         50000, "partition",
    135.25, -25.25, "AUS-1901-2025",            1901L,     2025L,        100000,          100000,        100000, "partition",
    135.25, -25.25, "AUS-XVIC-1901-2025",       1901L,     2025L,        100000,           90000,         90000, "overlap"
  )

  out <- whep:::.carbon_cell_support(
    sup,
    year = 2015L,
    geographic_key = "polity",
    overlap_polities = c(
      "MAR-XESH-1975-2025",
      "ISR-RA-1967-2025",
      "CYP-RA-1975-2025"
    )
  )
  testthat::expect_false(any(
    c(
      "MAR-1979-2025",
      "ISR-1979-2025",
      "CYP-1879-2025",
      "AUS-XVIC-1901-2025"
    ) %in%
      out$polity_code
  ))
  mar <- dplyr::filter(out, .data$polity_code == "MAR-XESH-1975-2025") |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(mar$lon, c(-11.25, -5.25))
  testthat::expect_equal(mar$land_area_ha, c(60000, 100000))
  testthat::expect_equal(mar$cell_area_frac, c(0.6, 1), tolerance = 1e-12)

  # Unmentioned partition neighbours stay intact
  esh <- dplyr::filter(out, .data$polity_code == "ESH-1975-2025") |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(esh$lon, c(-13.25, -11.25))
  testthat::expect_equal(esh$land_area_ha, c(100000, 40000))
  testthat::expect_equal(esh$cell_area_frac, c(1, 0.4), tolerance = 1e-12)
  testthat::expect_true(all(
    c("PSE-1948-2025", "AUS-1901-2025") %in% out$polity_code
  ))

  isr_cell <- dplyr::filter(out, .data$lon == 34.75) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    isr_cell$polity_code,
    c("ISR-RA-1967-2025", "PSE-1948-2025")
  )
  testthat::expect_equal(
    isr_cell$cell_area_frac,
    c(0.7, 0.3),
    tolerance = 1e-12
  )

  cyp <- dplyr::filter(out, .data$polity_code == "CYP-RA-1975-2025")
  testthat::expect_equal(nrow(cyp), 1L)
  testthat::expect_equal(cyp$lon, 33.25)
  testthat::expect_equal(cyp$land_area_ha, 60000)

  per_cell <- dplyr::summarise(
    out,
    total = sum(.data$cell_area_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_equal(
    per_cell$total,
    rep(1, nrow(per_cell)),
    tolerance = 1e-12
  )

  # Default support = NULL reads role = "all" when overlap_polities is supplied
  seen_roles <- character()
  testthat::local_mocked_bindings(
    read_polycell_support = function(..., role = "partition") {
      seen_roles <<- c(seen_roles, role)
      if (identical(role, "all")) {
        sup
      } else {
        dplyr::filter(sup, .data$support_role != "overlap")
      }
    },
    .package = "whep"
  )
  out_all <- whep:::.carbon_cell_support(
    year = 2015L,
    geographic_key = "polity",
    overlap_polities = "MAR-XESH-1975-2025"
  )
  out_part <- whep:::.carbon_cell_support(
    year = 2015L,
    geographic_key = "polity"
  )
  testthat::expect_identical(seen_roles, c("all", "partition"))
  testthat::expect_true("MAR-XESH-1975-2025" %in% out_all$polity_code)
  testthat::expect_false("MAR-XESH-1975-2025" %in% out_part$polity_code)
})
