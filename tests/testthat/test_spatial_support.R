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

# Pre-1961 polity cell support alignment and carving (#1860, #1862) ------------

testthat::test_that(".carbon_year_support unites SOM/PNG predecessors and folds pre-1961 Baltic SSRs (#1860)", {
  sup <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,     ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha, ~support_role,
    # Somalia: British Somaliland (no irrig) + Italian Somaliland (irrigated)
    45.25,   9.75, "BSS-1884-1960",        1884L,     1960L,        100000,          100000,        100000, "partition",
    45.25,   2.25, "ITS-1908-1960",        1908L,     1960L,        100000,          100000,        100000, "partition",
    # PNG: Papua + New Guinea (multi-predecessor union via lineage)
    147.25, -9.25, "TPAP-1906-1949",       1906L,     1949L,        100000,          100000,        100000, "partition",
    145.75, -5.25, "TNGU-1920-1949",       1920L,     1949L,        100000,          100000,        100000, "partition",
    # Singapore must NOT swallow British Malaya (GBM contains SGP)
    103.75,  1.25, "SGP-1824-1946",        1824L,     1946L,        100000,           40000,         40000, "partition",
    102.25,  3.25, "GBM-1895-1946",        1895L,     1946L,        100000,          100000,        100000, "partition",
    103.75,  1.25, "GBM-1895-1946",        1895L,     1946L,        100000,           40000,         40000, "partition",
    # Estonia 1940 coastal cell (EST + F228 <= cell_area_ha) + interior USSR
    24.75,  59.25, "F228-1940-1945",       1940L,     1945L,        100000,           40000,         40000, "partition",
    24.75,  59.25, "EST-1940-1945",        1940L,     1945L,        100000,           40000,         40000, "partition",
    37.75,  55.75, "F228-1940-1945",       1940L,     1945L,        100000,          100000,        100000, "partition",
    # Estonia 1955-1960 coastal cell + interior USSR
    24.75,  59.25, "F228-1945-1991",       1945L,     1991L,        100000,           40000,         40000, "partition",
    24.75,  59.25, "EST-1945-1991",        1945L,     1991L,        100000,           40000,         40000, "partition",
    37.75,  55.75, "F228-1945-1991",       1945L,     1991L,        100000,          100000,        100000, "partition"
  )

  # 1940: SOM gets both BSS + ITS; PNG gets both TPAP + TNGU; SGP keeps only its
  # cell (never GBM); EST-1940-1945 folds into F228-1945-1991 even on coast.
  out_1940 <- whep:::.carbon_year_support(
    sup,
    year = 1940L,
    active_polities = c(
      "SOM-1960-2025",
      "PNG-1949-1975",
      "SGP-1946-1963",
      "F228-1945-1991"
    )
  )
  som <- dplyr::filter(out_1940, .data$polity_code == "SOM-1960-2025")
  testthat::expect_setequal(som$lat, c(2.25, 9.75))
  png <- dplyr::filter(out_1940, .data$polity_code == "PNG-1949-1975")
  testthat::expect_setequal(png$lon, c(145.75, 147.25))
  sgp <- dplyr::filter(out_1940, .data$polity_code == "SGP-1946-1963")
  testthat::expect_identical(sgp$lon, 103.75)
  testthat::expect_false("EST-1940-1945" %in% out_1940$polity_code)
  ussr_40 <- dplyr::filter(out_1940, .data$polity_code == "F228-1945-1991")
  testthat::expect_setequal(ussr_40$lon, c(24.75, 37.75))

  # 1960: EST-1945-1991 folds into F228-1945-1991 on coastal cell (no zombie).
  out_1960 <- whep:::.carbon_year_support(
    sup,
    year = 1960L,
    active_polities = c("F228-1945-1991")
  )
  testthat::expect_false("EST-1945-1991" %in% out_1960$polity_code)
  ussr_60 <- dplyr::filter(out_1960, .data$polity_code == "F228-1945-1991")
  testthat::expect_setequal(ussr_60$lon, c(24.75, 37.75))
  testthat::expect_equal(ussr_60$cell_area_frac, c(1, 1), tolerance = 1e-12)
})

testthat::test_that(".carbon_year_support carves pre-1947 missing polities without double-counting (#1862)", {
  sup <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,       ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha, ~support_role,
    # 1. Interior Dhaka: British India + overlapping PAK-1937 in 1940; BGD in 1947
    90.25,  23.75, "IND-1937-1947",          1937L,     1947L,        100000,          100000,        100000, "partition",
    90.25,  23.75, "PAK-1937-1947",          1937L,     1947L,        100000,          100000,        100000, "partition",
    90.25,  23.75, "BGD-1947-1971",          1947L,     1971L,        100000,          100000,        100000, "partition",
    90.25,  23.75, "PAK-1947-1949",          1947L,     1949L,        100000,          100000,        100000, "partition",
    # 2. India-Bangladesh border: IND 100k in 1940; IND 40k + BGD 60k in 1947
    88.75,  23.75, "IND-1937-1947",          1937L,     1947L,        100000,          100000,        100000, "partition",
    88.75,  23.75, "PAK-1937-1947",          1937L,     1947L,        100000,           60000,         60000, "partition",
    88.75,  23.75, "IND-1947-1949",          1947L,     1949L,        100000,           40000,         40000, "partition",
    88.75,  23.75, "BGD-1947-1971",          1947L,     1971L,        100000,           60000,         60000, "partition",
    # 3. Pakistan-Afghanistan border: IND 70k + AFG 30k in 1940; PAK-WP 70k + AFG 30k in 1949
    69.75,  33.25, "IND-1937-1947",          1937L,     1947L,        100000,           70000,         70000, "partition",
    69.75,  33.25, "PAK-1937-1947",          1937L,     1947L,        100000,           70000,         70000, "partition",
    69.75,  33.25, "AFG-1919-2025",          1919L,     2025L,        100000,           30000,         30000, "partition",
    69.75,  33.25, "PAK-1949-1971",          1949L,     1971L,        100000,           70000,         70000, "partition",
    69.75,  33.25, "PAK-WP-1949-1971",       1949L,     1971L,        100000,           70000,         70000, "overlap",
    # 4. Coastal Karachi (40k land < 100k cell): IND + PAK-1937 in 1940; PAK-WP in 1949
    67.25,  24.75, "IND-1937-1947",          1937L,     1947L,        100000,           40000,         40000, "partition",
    67.25,  24.75, "PAK-1937-1947",          1937L,     1947L,        100000,           40000,         40000, "partition",
    67.25,  24.75, "PAK-1949-1971",          1949L,     1971L,        100000,           40000,         40000, "partition",
    67.25,  24.75, "PAK-WP-1949-1971",       1949L,     1971L,        100000,           40000,         40000, "overlap",
    # 5a. Interior Pyongyang: KOR + JPN 100k in 1940; PRK 100k in 1948
    125.75, 39.25, "KOR-1800-1945",          1800L,     1945L,        100000,          100000,        100000, "partition",
    125.75, 39.25, "JPN-1895-1945",          1895L,     1945L,        100000,          100000,        100000, "partition",
    125.75, 39.25, "PRK-1948-2025",          1948L,     2025L,        100000,          100000,        100000, "partition",
    # 5b. DMZ border in 1946 (post-Japan): KOR-1945-1948 100k; PRK 65k + KOR 35k in 1948
    127.25, 38.25, "KOR-1945-1948",          1945L,     1948L,        100000,          100000,        100000, "partition",
    127.25, 38.25, "PRK-1948-2025",          1948L,     2025L,        100000,           65000,         65000, "partition",
    127.25, 38.25, "KOR-1948-2025",          1948L,     2025L,        100000,           35000,         35000, "partition",
    # 6. Malaya / Cameroon / Togo held by inactive colonies in 1940
    102.25,  3.25, "GBM-1895-1946",          1895L,     1946L,        100000,           80000,         80000, "partition",
    102.25,  3.25, "THA-1909-2025",          1909L,     2025L,        100000,           20000,         20000, "partition",
    102.25,  3.25, "MYS-1957-1963",          1957L,     1963L,        100000,           80000,         80000, "partition",
    11.75,   4.25, "FCM-1920-1960",          1920L,     1960L,        100000,          100000,        100000, "partition",
    11.75,   4.25, "CMR-1961-2025",          1961L,     2025L,        100000,          100000,        100000, "partition",
     1.25,   6.25, "FTO-1920-1960",          1920L,     1960L,        100000,           50000,         50000, "partition",
     1.25,   6.25, "TGO-1960-2025",          1960L,     2025L,        100000,           50000,         50000, "partition",
    # 7. Burkina Faso in 1940 must NOT hijack AOF-1895-1960 over active SEN/CIV
    -15.25, 14.75, "AOF-1895-1960",          1895L,     1960L,        100000,          100000,        100000, "partition",
    -15.25, 14.75, "SEN-1886-1960",          1886L,     1960L,        100000,          100000,        100000, "partition",
     -5.25,  6.75, "AOF-1895-1960",          1895L,     1960L,        100000,          100000,        100000, "partition",
     -5.25,  6.75, "CIV-1932-1947",          1932L,     1947L,        100000,          100000,        100000, "partition",
     -1.75, 12.25, "AOF-1895-1960",          1895L,     1960L,        100000,          100000,        100000, "partition",
     -1.75, 12.25, "CIV-1932-1947",          1932L,     1947L,        100000,          100000,        100000, "partition",
     -1.75, 12.25, "BFA-1960-2025",          1960L,     2025L,        100000,          100000,        100000, "partition"
  )

  active_40 <- c(
    "IND-1949-2025",
    "BGD-1947-1971",
    "PAK-WP-1949-1971",
    "AFG-1919-2025",
    "KOR-1948-2025",
    "PRK-1948-2025",
    "JPN-1952-2025",
    "MYS-1957-1963",
    "THA-1909-2025",
    "CMR-1961-2025",
    "TGO-1960-2025",
    "SEN-1960-2025",
    "CIV-1960-2025",
    "BFA-1960-2025"
  )
  out <- whep:::.carbon_year_support(
    sup,
    year = 1940L,
    active_polities = active_40
  )

  # Every active polity holding land in 1940 is placed; PAK-1937-1947 is gone.
  testthat::expect_true(all(
    setdiff(active_40, c("JPN-1952-2025", "KOR-1948-2025")) %in% out$polity_code
  ))
  testthat::expect_false("PAK-1937-1947" %in% out$polity_code)

  # Interior Dhaka belongs 100% to BGD (zero India overlap).
  dhaka <- dplyr::filter(out, .data$lon == 90.25)
  testthat::expect_identical(dhaka$polity_code, "BGD-1947-1971")
  testthat::expect_equal(dhaka$cell_area_frac, 1, tolerance = 1e-12)

  # India-Bangladesh border: IND 0.40, BGD 0.60.
  ib <- dplyr::filter(out, .data$lon == 88.75) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    ib$polity_code,
    c("BGD-1947-1971", "IND-1949-2025")
  )
  testthat::expect_equal(ib$cell_area_frac, c(0.6, 0.4), tolerance = 1e-12)

  # Pakistan-Afghanistan border: AFG untouched (0.30), PAK-WP (0.70), no IND.
  pa <- dplyr::filter(out, .data$lon == 69.75) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    pa$polity_code,
    c("AFG-1919-2025", "PAK-WP-1949-1971")
  )
  testthat::expect_equal(pa$cell_area_frac, c(0.3, 0.7), tolerance = 1e-12)

  # Coastal Karachi: 100% PAK-WP, zero IND/PAK-1937 remnants.
  khi <- dplyr::filter(out, .data$lon == 67.25)
  testthat::expect_identical(khi$polity_code, "PAK-WP-1949-1971")
  testthat::expect_equal(khi$cell_area_frac, 1, tolerance = 1e-12)

  # Interior Pyongyang in 1940: both KOR-1800 and JPN-1895 carved out.
  pyg <- dplyr::filter(out, .data$lon == 125.75)
  testthat::expect_identical(pyg$polity_code, "PRK-1948-2025")
  testthat::expect_equal(pyg$cell_area_frac, 1, tolerance = 1e-12)

  # DMZ border in 1946: PRK 0.65, KOR 0.35.
  out_46 <- whep:::.carbon_year_support(
    sup,
    year = 1946L,
    active_polities = c("KOR-1948-2025", "PRK-1948-2025")
  )
  dmz <- dplyr::filter(out_46, .data$lon == 127.25) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    dmz$polity_code,
    c("KOR-1948-2025", "PRK-1948-2025")
  )
  testthat::expect_equal(dmz$cell_area_frac, c(0.35, 0.65), tolerance = 1e-12)

  # Malaya + Thailand border: THA untouched (0.20), MYS (0.80).
  my <- dplyr::filter(out, .data$lon == 102.25) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    my$polity_code,
    c("MYS-1957-1963", "THA-1909-2025")
  )
  testthat::expect_equal(my$cell_area_frac, c(0.8, 0.2), tolerance = 1e-12)

  # Cameroon and coastal Togo: 100% CMR and TGO, zero colonial remnants.
  testthat::expect_identical(
    dplyr::filter(out, .data$lon == 11.75)$polity_code,
    "CMR-1961-2025"
  )
  testthat::expect_equal(
    dplyr::filter(out, .data$lon == 11.75)$cell_area_frac,
    1,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    dplyr::filter(out, .data$lon == 1.25)$polity_code,
    "TGO-1960-2025"
  )
  testthat::expect_equal(
    dplyr::filter(out, .data$lon == 1.25)$cell_area_frac,
    1,
    tolerance = 1e-12
  )

  # Burkina Faso keeps only its own cell (-1.75), never Senegal (-15.25).
  testthat::expect_identical(
    dplyr::filter(out, .data$lon == -15.25)$polity_code,
    "SEN-1960-2025"
  )
  testthat::expect_identical(
    dplyr::filter(out, .data$lon == -1.75)$polity_code,
    "BFA-1960-2025"
  )

  # Global conservation invariant: every cell sums to <= 1.0 (exact 1.0 here).
  per_cell <- dplyr::summarise(
    out,
    total = sum(.data$cell_area_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_true(all(per_cell$total <= 1 + 1e-12))
  testthat::expect_equal(
    per_cell$total,
    rep(1, nrow(per_cell)),
    tolerance = 1e-12
  )

  # Fallback to 2015 successor when missing polity itself has no rows in raw.
  sup_succ <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha,
    90.25, 23.75, "IND-1914-1937",       1914L,     1937L,        100000,          100000,        100000,
    90.25, 23.75, "BGD-1971-2025",       1971L,     2025L,        100000,          100000,        100000
  )
  out_succ <- whep:::.carbon_year_support(
    sup_succ,
    year = 1931L,
    active_polities = c("IND-1949-2025", "BGD-1947-1971")
  )
  testthat::expect_identical(out_succ$polity_code, "BGD-1947-1971")
  testthat::expect_equal(out_succ$cell_area_frac, 1, tolerance = 1e-12)
})


testthat::test_that(".carbon_fold_area_code fast paths preserve order, sums, and restricted provenance", {
  # Zero-duplicate fast path
  uniq_sup <- whep::whep_carry_access(
    tibble::tribble(
      ~lon, ~lat,  ~area_code, ~polity_code,    ~cell_area_ha, ~land_area_ha, ~data_access,
      0.25, 40.25, 10L,        "AAA-1900-2025", 250000,        180000,        "restricted",
      0.75, 40.25, 20L,        "BBB-1900-2025", 250000,        200000,        "restricted"
    )
  )
  folded_u <- whep:::.carbon_fold_area_code(uniq_sup)
  testthat::expect_identical(folded_u$lon, c(0.25, 0.75))
  testthat::expect_identical(whep::whep_data_access(folded_u), "restricted")

  # Partial-duplicate path preserves exact first-appearance row order
  mixed_sup <- whep::whep_carry_access(
    tibble::tribble(
      ~lon, ~lat,  ~area_code, ~polity_code,    ~cell_area_ha, ~land_area_ha, ~data_access,
      0.25, 40.25, 10L,        "AAA-1900-2025", 250000,        100000,        "restricted",
      0.75, 40.25, 20L,        "BBB-1900-2025", 250000,        200000,        "restricted",
      0.25, 40.25, 10L,        "AAC-1900-2025", 250000,         50000,        "restricted",
      1.25, 40.25, 30L,        "CCC-1900-2025", 250000,        120000,        "restricted"
    )
  )
  testthat::expect_warning(
    folded_m <- whep:::.carbon_fold_area_code(mixed_sup),
    "fold more than"
  )
  testthat::expect_identical(folded_m$lon, c(0.25, 0.75, 1.25))
  testthat::expect_equal(folded_m$land_area_ha, c(150000, 200000, 120000))
  testthat::expect_identical(whep::whep_data_access(folded_m), "restricted")

  # Restricted provenance preserved end-to-end through .carbon_cell_support
  sup_r <- whep::whep_carry_access(
    tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha, ~data_access,
      0.25, 40.25, "ESP-1800-2025", 250000,        200000,        "restricted"
    )
  )
  out_p <- whep:::.carbon_cell_support(
    sup_r,
    year = 2015L,
    geographic_key = "polity"
  )
  testthat::expect_identical(whep::whep_data_access(out_p), "restricted")
})
