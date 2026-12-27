# Offline invariant, boundary, and error-contract tests for spatialization,
# polycell support, crop allocation, and subnational admin-unit resolution
# covering R/spatial_support.R, R/spatialize_levels.R, R/crop_allocation.R,
# and R/admin_shares_polities.R.
#
# All fixtures are self-contained inline tibbles; no pins, rasters, network, or
# WHEP_* environment variables are accessed.

# Local fixture builders --------------------------------------------------

.spi_polity_support <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha,
    ~land_area_ha,
    0.25, 40.25, "AAA-1900-1960", 1900L,       1960L,     100000,
    30000,
    0.25, 40.25, "BBB-1900-2025", 1900L,       2025L,     100000,
    20000,
    0.25, 40.25, "AAA-1960-2025", 1960L,       2025L,     100000,
    30000,
    0.75, 40.25, "AAA-1900-1960", 1900L,       1960L,     100000,
    100000,
    0.75, 40.25, "AAA-1960-2025", 1960L,       2025L,     100000,
    60000,
    0.75, 40.25, "CCC-1960-2025", 1960L,       2025L,     100000,
    40000,
    1.25, 40.25, "AAA-1960-2025", 1960L,       2025L,     100000,
    25000,
    1.25, 40.25, "BBB-1900-2025", 1900L,       2025L,     100000,
    50000,
    1.25, 40.25, "CCC-1960-2025", 1960L,       2025L,     100000,
    25000
  )
}

.spi_level1_support <- function() {
  tibble::tribble(
    ~polycell_id,       ~cell_id, ~lon, ~lat,  ~polity_code,
    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha, ~polity_area_ha,
    "AAA-P1@1",         1L,       0.25, 40.25, "AAA-P1-1900-2025",
    1900L,       2025L,     100000,        40000,         40000,
    "AAA-P2@1",         1L,       0.25, 40.25, "AAA-P2-1900-2025",
    1900L,       2025L,     100000,        60000,         60000,
    "AAA-P1@2",         2L,       0.75, 40.25, "AAA-P1-1900-2025",
    1900L,       2025L,     100000,        30000,         30000,
    "BBB@2",            2L,       0.75, 40.25, "BBB-1900-2025",
    1900L,       2025L,     100000,        50000,         50000,
    "AAA-P2@3",         3L,       1.25, 40.25, "AAA-P2-1900-2025",
    1900L,       2025L,     100000,        0,             0
  )
}

.spi_containment <- function() {
  tibble::tribble(
    ~member_code,       ~container_code, ~start_year, ~end_year,
    "AAA-P1-1900-2025", "AAA-1900-2025", 1900L,       2025L,
    "AAA-P2-1900-2025", "AAA-1900-2025", 1900L,       2025L
  )
}

.spi_native_alloc <- function() {
  list(
    weights = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
      ~area_weight,
      0.25, 40.25, "AAA-1960-2025", 15L,             2010L, 600,
      0.75,
      0.75, 40.25, "AAA-1960-2025", 15L,             2010L, 200,
      0.25,
      0.75, 40.25, "AAA-1960-2025", 27L,             2010L, 400,
      1.00,
      0.25, 40.25, "BBB-1900-2025", 15L,             2010L, 100,
      0.20,
      0.75, 40.25, "BBB-1900-2025", 15L,             2010L, 400,
      0.80,
      0.25, 40.25, "AAA-1960-2025", 15L,             2011L, 500,
      0.50,
      0.75, 40.25, "AAA-1960-2025", 15L,             2011L, 500,
      0.50
    ),
    fallback = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~year, ~cropland_weight,
      0.25, 40.25, "AAA-1960-2025", 2010L, 0.60,
      0.75, 40.25, "AAA-1960-2025", 2010L, 0.40,
      0.25, 40.25, "BBB-1900-2025", 2010L, 0.30,
      0.75, 40.25, "BBB-1900-2025", 2010L, 0.70,
      0.25, 40.25, "AAA-1960-2025", 2011L, 0.50,
      0.75, 40.25, "AAA-1960-2025", 2011L, 0.50
    )
  )
}

.spi_admin_aliases <- function() {
  tibble::tribble(
    ~source_label, ~source,             ~year_start, ~year_end,
    ~polity_code,            ~common_name, ~confidence, ~observed_rows,
    "21",          "usda-nass-fips",    NA_integer_, NA_integer_,
    "FIX-US-KY-1792-2025",   "Kentucky",   "high",      NA_integer_,
    "21",          "ibge-uf",           NA_integer_, NA_integer_,
    "FIX-BR-MA-1889-2025",   "Maranhao",   "high",      NA_integer_,
    "21",          "eurostat-nuts2013", NA_integer_, NA_integer_,
    "FIX-EU13-21-1990-2016", "EU13-21",    "high",      NA_integer_,
    "21",          "eurostat-nuts2016", NA_integer_, NA_integer_,
    "FIX-EU16-21-2016-2025", "EU16-21",    "high",      NA_integer_,
    "21",          "jrc-nuts2016",      NA_integer_, NA_integer_,
    "FIX-JRC-21-2016-2025",  "JRC-21",     "high",      NA_integer_,
    "FR21",        "eurostat-nuts2013", 1990L,       2010L,
    "FIX-FR21-WIDE",         "Wide",       "high",      NA_integer_,
    "FR21",        "eurostat-nuts2013", 1995L,       2000L,
    "FIX-FR21-NARROW",       "Narrow",     "high",      NA_integer_,
    "FR21",        "eurostat-nuts2013", NA_integer_, NA_integer_,
    "FIX-FR21-OPEN",         "Open",       "high",      NA_integer_,
    "JPN-AICHI",   "whep-lab-japan",    NA_integer_, NA_integer_,
    "JPN-23-1871-2025",      "Aichi",      "high",      NA_integer_
  )
}

# Section 1: R/spatial_support.R ------------------------------------------

testthat::test_that("spatial_support preserves polity_code and land-basis cell_area_frac bounds", {
  testthat::skip_if_not_installed("pointblank")

  sup <- .spi_polity_support()
  out_1950 <- whep:::.carbon_cell_support(sup, year = 1950L)
  out_2015 <- whep:::.carbon_cell_support(sup, year = 2015L)

  for (res in list(out_1950, out_2015)) {
    testthat::expect_false("area_code" %in% names(res))
    pointblank::expect_col_exists(
      res,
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
    pointblank::expect_col_vals_not_null(
      res,
      c("lon", "lat", "polity_code", "land_area_ha", "cell_area_frac")
    )
    pointblank::expect_col_vals_between(res, "cell_area_frac", 0, 1)

    per_cell <- dplyr::summarise(
      res,
      frac_sum = sum(.data$cell_area_frac),
      .by = c("lon", "lat")
    )
    testthat::expect_true(all(per_cell$frac_sum <= 1 + 1e-12))
    testthat::expect_equal(
      per_cell$frac_sum,
      rep(1, nrow(per_cell)),
      tolerance = 1e-12
    )
  }

  # Coastal cell (0.25, 40.25) has 50,000 ha land in a 100,000 ha cell:
  # shares must be on LAND basis (0.6 and 0.4), never land / cell_area (0.3/0.2)
  coastal <- out_2015 |>
    dplyr::filter(.data$lon == 0.25, .data$lat == 40.25) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    coastal$polity_code,
    c("AAA-1960-2025", "BBB-1900-2025")
  )
  testthat::expect_equal(coastal$cell_area_frac, c(0.6, 0.4), tolerance = 1e-12)

  # Exact land conservation and polity identity at both epochs
  testthat::expect_identical(unique(out_1950$year), 1950L)
  testthat::expect_setequal(
    out_1950$polity_code,
    c("AAA-1900-1960", "BBB-1900-2025")
  )
  testthat::expect_equal(
    sum(out_1950$land_area_ha),
    30000 + 20000 + 100000 + 50000
  )

  testthat::expect_identical(unique(out_2015$year), 2015L)
  testthat::expect_setequal(
    out_2015$polity_code,
    c("AAA-1960-2025", "BBB-1900-2025", "CCC-1960-2025")
  )
  testthat::expect_equal(
    sum(out_2015$land_area_ha),
    30000 + 20000 + 60000 + 40000 + 25000 + 50000 + 25000
  )

  # reporting_polity_code input normalizes cleanly to polity_code
  rep_sup <- dplyr::rename(sup, reporting_polity_code = "polity_code")
  out_rep <- whep:::.carbon_cell_support(rep_sup, year = 2015L)
  testthat::expect_identical(out_rep, out_2015)

  # active_polities filtering keeps shares bounded and summing to 1 per cell
  out_act <- whep:::.carbon_cell_support(
    sup,
    year = 2015L,
    active_polities = c("AAA-1960-2025", "CCC-1960-2025")
  )
  testthat::expect_setequal(
    out_act$polity_code,
    c("AAA-1960-2025", "CCC-1960-2025")
  )
  act_cell <- dplyr::summarise(
    out_act,
    frac_sum = sum(.data$cell_area_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_equal(
    act_cell$frac_sum,
    rep(1, nrow(act_cell)),
    tolerance = 1e-12
  )
})

testthat::test_that("spatial_support anti-absorption and duplicate discounting bound shares <= 1", {
  # Unkeyed claim without overclaim stays in denominator (S-A11 anti-absorption)
  leg_unkeyed <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~cell_area_ha, ~land_area_ha, ~polity_area_ha,
    0.25, 40.25, 10L,        100000,        40000,         40000,
    0.25, 40.25, NA_integer_, 100000,       60000,         60000
  )
  testthat::expect_warning(
    out_leg <- whep:::.carbon_support_to_area_code(leg_unkeyed),
    "carry no"
  )
  testthat::expect_equal(nrow(out_leg), 1L)
  testthat::expect_equal(out_leg$cell_area_frac, 0.4, tolerance = 1e-12)
  testthat::expect_lt(out_leg$cell_area_frac, 1)

  # Same S-A11 anti-absorption in .carbon_year_shares() for NA polity_code
  yr_unkeyed <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha,
    0.25, 40.25, "AAA-1960-2025", 100000,        30000,
    0.25, 40.25, NA_character_,   100000,        20000
  )
  out_ys <- whep:::.carbon_year_shares(yr_unkeyed, 2015L)
  testthat::expect_equal(nrow(out_ys), 1L)
  testthat::expect_identical(out_ys$polity_code, "AAA-1960-2025")
  testthat::expect_equal(out_ys$cell_area_frac, 0.6, tolerance = 1e-12)

  # .carbon_duplicate_frac() across no-overlap, exact-copy, and partial-excess
  testthat::expect_equal(
    whep:::.carbon_duplicate_frac(
      c(40000, 60000),
      c(100000, 100000),
      c(FALSE, TRUE)
    ),
    c(0, 0)
  )
  testthat::expect_equal(
    whep:::.carbon_duplicate_frac(
      c(60000, 60000),
      c(100000, 100000),
      c(FALSE, TRUE)
    ),
    c(0, 1)
  )
  partial <- whep:::.carbon_duplicate_frac(
    c(70000, 50000),
    c(100000, 100000),
    c(FALSE, TRUE)
  )
  testthat::expect_equal(partial, c(0, 20000 / 50000), tolerance = 1e-12)

  # .carbon_discount_duplicates() scales partial excess and drops full copy
  dup_sup <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha, ~polity_area_ha,
    0.25, 40.25, "AAA-1960-2025", 100000,        70000,         70000,
    0.25, 40.25, NA_character_,   100000,        50000,         50000,
    0.75, 40.25, "BBB-1900-2025", 100000,        60000,         60000,
    0.75, 40.25, NA_character_,   100000,        60000,         60000
  )
  testthat::expect_message(
    disc <- whep:::.carbon_discount_duplicates(dup_sup, by = c("lon", "lat")),
    "counted twice"
  )
  # Full copy on cell 0.75 dropped; partial excess on cell 0.25 scaled to 30,000
  testthat::expect_equal(nrow(disc), 3L)
  rem_025 <- disc |>
    dplyr::filter(.data$lon == 0.25, is.na(.data$polity_code))
  testthat::expect_equal(rem_025$land_area_ha, 30000, tolerance = 1e-12)

  # Missing polity_area_ha informs and preserves unkeyed denominator untouched
  no_pa <- dplyr::select(dup_sup, -"polity_area_ha")
  testthat::expect_message(
    disc_nopa <- whep:::.carbon_discount_duplicates(
      no_pa,
      by = c("lon", "lat")
    ),
    "polity_area_ha"
  )
  testthat::expect_equal(disc_nopa$land_area_ha, no_pa$land_area_ha)

  # .carbon_year_dedup() removes inactive overlapping duplicates
  dedup_in <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~polity_rule, ~cell_area_ha, ~land_area_ha,
    ~polity_area_ha,
    0.25, 40.25, "AAA-1960-2025", NA_character_, 100000,        60000,
    60000,
    0.25, 40.25, "OLD-1900-1960", NA_character_, 100000,        60000,
    60000
  )
  dedup_out <- whep:::.carbon_year_dedup(dedup_in, active = "AAA-1960-2025")
  testthat::expect_identical(dedup_out$polity_code, "AAA-1960-2025")
  shares_after <- whep:::.carbon_year_shares(dedup_out, 2015L)
  testthat::expect_equal(shares_after$cell_area_frac, 1, tolerance = 1e-12)
})

testthat::test_that("spatial_support handles zero-area, empty inputs, and abort classes", {
  # Dry cell dropped with warning; zero-land polity beside wet polity gets 0
  mixed_zero <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha,
    0.25, 40.25, "AAA-1960-2025", 100000,        0,
    0.25, 40.25, "BBB-1900-2025", 100000,        50000,
    0.75, 40.25, "AAA-1960-2025", 100000,        0
  )
  testthat::expect_warning(
    out_z <- whep:::.carbon_support_to_polity(mixed_zero, year = 2015L),
    "hold no land"
  )
  testthat::expect_equal(nrow(out_z), 2L)
  testthat::expect_true(all(is.finite(out_z$cell_area_frac)))
  testthat::expect_equal(
    out_z$cell_area_frac[out_z$polity_code == "AAA-1960-2025"],
    0
  )
  testthat::expect_equal(
    out_z$cell_area_frac[out_z$polity_code == "BBB-1900-2025"],
    1
  )

  # Empty 0-row inputs return properly typed 0-row tibbles
  empty_sup <- tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    polity_rule = character(),
    cell_area_ha = double(),
    land_area_ha = double(),
    polity_area_ha = double()
  )
  testthat::expect_equal(nrow(whep:::.carbon_cell_land_dt(empty_sup)), 0L)
  out_ep <- whep:::.carbon_support_to_polity(empty_sup, year = 2015L)
  testthat::expect_equal(nrow(out_ep), 0L)
  testthat::expect_true("cell_area_frac" %in% names(out_ep))
  testthat::expect_equal(
    nrow(whep:::.carbon_year_dedup(empty_sup, active = "AAA-1960-2025")),
    0L
  )
  out_eys <- whep:::.carbon_year_shares(empty_sup, 2015L)
  testthat::expect_equal(nrow(out_eys), 0L)
  testthat::expect_identical(typeof(out_eys$polity_code), "character")

  # Static support delegated cleanly through .carbon_year_support()
  static_sup <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha,
    0.25, 40.25, "AAA-1960-2025", 100000,        40000,
    0.25, 40.25, "BBB-1900-2025", 100000,        60000
  )
  ys_stat <- whep:::.carbon_year_support(static_sup, year = 2015L)
  testthat::expect_identical(unique(ys_stat$year), 2015L)
  testthat::expect_equal(sum(ys_stat$cell_area_frac), 1, tolerance = 1e-12)

  # Year-aware support through .carbon_year_support() with active_polities
  yr_sup <- .spi_polity_support() |>
    dplyr::mutate(polity_area_ha = .data$land_area_ha)
  ys_yr <- whep:::.carbon_year_support(
    yr_sup,
    year = 2015L,
    active_polities = c("AAA-1960-2025", "BBB-1900-2025", "CCC-1960-2025")
  )
  testthat::expect_true(all(
    ys_yr$cell_area_frac >= 0 & ys_yr$cell_area_frac <= 1
  ))
  ys_sums <- dplyr::summarise(
    ys_yr,
    s = sum(.data$cell_area_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_true(all(ys_sums$s <= 1 + 1e-12))

  # Error abort classes
  for (bad_val in list(-1, NA_real_, NaN, Inf)) {
    bad_area <- dplyr::mutate(static_sup, land_area_ha = c(bad_val, 60000))
    testthat::expect_error(
      whep:::.carbon_support_to_polity(bad_area, year = 2015L),
      class = "whep_polity_grid_area"
    )
    testthat::expect_error(
      whep:::.carbon_year_shares(bad_area, 2015L),
      class = "whep_polity_grid_area"
    )
  }

  for (bad_code in list(NA_character_, "", "   ")) {
    bad_id <- dplyr::mutate(
      static_sup,
      polity_code = c(bad_code, "BBB-1900-2025")
    )
    testthat::expect_error(
      whep:::.carbon_support_to_polity(bad_id, year = 2015L),
      class = "whep_polity_grid_identity"
    )
  }
  bad_num_id <- dplyr::mutate(static_sup, polity_code = c(1L, 2L))
  testthat::expect_error(
    whep:::.normalize_carbon_support(bad_num_id),
    class = "whep_polity_grid_identity"
  )

  dup_pol <- dplyr::bind_rows(static_sup, static_sup[1L, ])
  testthat::expect_error(
    whep:::.normalize_carbon_support(dup_pol),
    class = "whep_polity_grid_duplicate"
  )

  for (bad_yr in list(2015.5, NA_real_, Inf, c(2014L, 2015L), "2015")) {
    testthat::expect_error(
      whep:::.carbon_year_support(static_sup, year = bad_yr),
      class = "whep_cell_polity_year"
    )
  }

  testthat::expect_error(
    whep:::.carbon_support_at_year(.spi_polity_support(), year = 1800L),
    "No polycell support rows"
  )
  testthat::expect_error(
    whep:::.carbon_cell_support(static_sup, geographic_key = "invalid"),
    class = "rlang_error"
  )
  dup_leg <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~cell_area_frac,
    0.25, 40.25, 10L,        0.5,
    0.25, 40.25, 10L,        0.5
  )
  testthat::expect_error(
    whep:::.normalize_carbon_support(dup_leg),
    "one row per cell"
  )
})

# Section 2: R/spatialize_levels.R ----------------------------------------

testthat::test_that("read_level_country_grid level 0 enforces bounds, succession, and aborts", {
  testthat::skip_if_not_installed("pointblank")

  # Aligned two-epoch support on two cells (coastal + inland)
  sup <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha,
    ~land_area_ha,
    0.25, 40.25, "AAA-1900-1960", 1900L,       1960L,     100000,
    30000,
    0.25, 40.25, "BBB-1900-1960", 1900L,       1960L,     100000,
    20000,
    0.25, 40.25, "AAA-1960-2025", 1960L,       2025L,     100000,
    40000,
    0.25, 40.25, "BBB-1960-2025", 1960L,       2025L,     100000,
    10000,
    0.75, 40.25, "AAA-1900-1960", 1900L,       1960L,     100000,
    100000,
    0.75, 40.25, "AAA-1960-2025", 1960L,       2025L,     100000,
    100000
  )

  grid <- whep::read_level_country_grid(
    level = 0L,
    support = sup,
    grid_vintage = "year_aware",
    geographic_key = "polity"
  )
  testthat::expect_false("area_code" %in% names(grid))
  pointblank::expect_col_exists(
    grid,
    c(
      "polity_code",
      "lon",
      "lat",
      "start_year",
      "end_year",
      "cell_area_ha",
      "land_area_ha",
      "cell_area_frac"
    )
  )
  pointblank::expect_col_vals_between(grid, "cell_area_frac", 0, 1)

  # Per cell and epoch, shares sum to 1 (land-basis, including coastal cell)
  per_epoch <- dplyr::summarise(
    grid,
    frac_sum = sum(.data$cell_area_frac),
    .by = c("lon", "lat", "start_year", "end_year")
  )
  testthat::expect_equal(
    per_epoch$frac_sum,
    rep(1, nrow(per_epoch)),
    tolerance = 1e-12
  )

  # Half-open succession boundary: [1900, 1960) vs [1960, 2025)
  g_1959 <- whep::read_level_country_grid(
    level = 0L,
    support = sup,
    reference_year = 1959L,
    grid_vintage = "year_aware",
    geographic_key = "polity"
  )
  g_1960 <- whep::read_level_country_grid(
    level = 0L,
    support = sup,
    reference_year = 1960L,
    grid_vintage = "year_aware",
    geographic_key = "polity"
  )
  testthat::expect_setequal(
    g_1959$polity_code,
    c("AAA-1900-1960", "BBB-1900-1960")
  )
  testthat::expect_setequal(
    g_1960$polity_code,
    c("AAA-1960-2025", "BBB-1960-2025")
  )

  # Reference year outside all intervals returns 0-row typed tibble
  g_empty <- whep::read_level_country_grid(
    level = 0L,
    support = sup,
    reference_year = 1850L,
    grid_vintage = "year_aware",
    geographic_key = "polity"
  )
  testthat::expect_equal(nrow(g_empty), 0L)
  testthat::expect_identical(typeof(g_empty$polity_code), "character")

  # Overclaiming land > cell_area_ha aborts with whep_polity_grid_overclaim
  over_sup <- dplyr::mutate(
    sup,
    land_area_ha = c(70000, 50000, 40000, 10000, 100000, 100000)
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 0L,
      support = over_sup,
      grid_vintage = "year_aware",
      geographic_key = "polity"
    ),
    class = "whep_polity_grid_overclaim"
  )

  # Non-coinciding overlapping epochs in one cell abort
  ov_epoch <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha,
    ~land_area_ha,
    0.25, 40.25, "AAA-1900-1980", 1900L,       1980L,     100000,
    50000,
    0.25, 40.25, "BBB-1950-2025", 1950L,       2025L,     100000,
    50000
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 0L,
      support = ov_epoch,
      grid_vintage = "year_aware",
      geographic_key = "polity"
    ),
    class = "whep_level0_overlapping_epochs"
  )

  # Mode, border_overlap, reference_year, and level validation aborts
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 0L,
      support = sup,
      grid_vintage = "snapshot_2015",
      geographic_key = "polity"
    ),
    class = "whep_polity_grid_mode"
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 0L,
      support = sup,
      border_overlap = "cap_national"
    ),
    class = "whep_level0_border_overlap"
  )
  for (bad_ref in list(1960.5, NA_real_, Inf, "1960")) {
    testthat::expect_error(
      whep::read_level_country_grid(
        level = 0L,
        support = sup,
        reference_year = bad_ref
      ),
      class = "whep_polity_grid_year"
    )
  }
  for (bad_lvl in list(-1L, 1.5, "1", NA_integer_)) {
    testthat::expect_error(
      whep::read_level_country_grid(level = bad_lvl, support = sup),
      "non-negative whole number"
    )
  }
})

testthat::test_that("read_level_country_grid level 1 preserves shares, border caps, and double-claim gates", {
  testthat::skip_if_not_installed("pointblank")

  sup <- .spi_level1_support()
  cont <- .spi_containment()

  # Replacement shape: dry cell dropped with warning, shares bounded in [0, 1]
  testthat::expect_warning(
    g1 <- suppressMessages(whep::read_level_country_grid(
      level = 1L,
      support = sup,
      containment = cont,
      geographic_key = "polity"
    )),
    "hold no land"
  )
  testthat::expect_false("area_code" %in% names(g1))
  testthat::expect_identical(unique(g1$polity_code), "AAA-1900-2025")
  testthat::expect_setequal(
    g1$level_polity_code,
    c("AAA-P1-1900-2025", "AAA-P2-1900-2025")
  )
  testthat::expect_identical(unique(g1$level), 1L)
  pointblank::expect_col_vals_between(g1, "cell_area_frac", 0, 1)

  # Interior cell (0.25, 40.25) sums to 1; border cell (0.75, 40.25) gives 3/8
  c1 <- g1 |>
    dplyr::filter(.data$lon == 0.25) |>
    dplyr::arrange(.data$level_polity_code)
  testthat::expect_equal(c1$cell_area_frac, c(0.4, 0.6), tolerance = 1e-12)
  c2 <- dplyr::filter(g1, .data$lon == 0.75)
  testthat::expect_equal(c2$cell_area_frac, 30000 / 80000, tolerance = 1e-12)

  # Nested shape: cell_area_frac == container_area_frac * f_container
  nested_sup <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,       ~start_year, ~end_year, ~cell_area_ha,
    ~land_area_ha, ~container_area_frac,
    0.25, 40.25, "AAA-1900-2025",    1900L,       2025L,     100000,
    60000,         NA_real_,
    0.25, 40.25, "BBB-1900-2025",    1900L,       2025L,     100000,
    40000,         NA_real_,
    0.25, 40.25, "AAA-P1-1900-2025", 1900L,       2025L,     100000,
    NA_real_,      0.25,
    0.25, 40.25, "AAA-P2-1900-2025", 1900L,       2025L,     100000,
    NA_real_,      0.75
  )
  g_nest <- suppressMessages(whep::read_level_country_grid(
    level = 1L,
    support = nested_sup,
    containment = cont,
    geographic_key = "polity"
  ))
  testthat::expect_equal(
    dplyr::arrange(g_nest, .data$level_polity_code)$cell_area_frac,
    c(0.25 * 0.6, 0.75 * 0.6),
    tolerance = 1e-12
  )
  testthat::expect_equal(sum(g_nest$cell_area_frac), 0.6, tolerance = 1e-12)

  # Border overlap reconciliation: cap_national caps only over-full border rows
  border_sup <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,       ~start_year, ~end_year, ~cell_area_ha,
    ~polity_area_ha, ~land_area_ha, ~inland_water_ha, ~ice_area_ha,
    0.25, 40.25, "AAA-P1-1900-2025", 1900L,       2025L,     100000,
    70000,           65000,         5000,             0,
    0.25, 40.25, "BBB-1900-2025",    1900L,       2025L,     100000,
    60000,           48000,         12000,            0,
    0.75, 40.25, "AAA-P2-1900-2025", 1900L,       2025L,     100000,
    40000,           40000,         0,                0,
    0.75, 40.25, "BBB-1900-2025",    1900L,       2025L,     100000,
    50000,           50000,         0,                0
  )
  provs <- c("AAA-P1-1900-2025", "AAA-P2-1900-2025")
  testthat::expect_identical(
    whep:::.level_reconcile_border(border_sup, provs, "dilute"),
    border_sup
  )
  capped <- suppressMessages(
    whep:::.level_reconcile_border(border_sup, provs, "cap_national")
  )
  # Border cell 0.25: national scaled by (100000 - 70000) / 60000 = 0.5
  nat_025 <- dplyr::filter(
    capped,
    .data$lon == 0.25,
    .data$polity_code == "BBB-1900-2025"
  )
  prov_025 <- dplyr::filter(
    capped,
    .data$lon == 0.25,
    .data$polity_code == "AAA-P1-1900-2025"
  )
  testthat::expect_equal(nat_025$polity_area_ha, 30000, tolerance = 1e-12)
  testthat::expect_equal(nat_025$land_area_ha, 24000, tolerance = 1e-12)
  testthat::expect_equal(nat_025$inland_water_ha, 6000, tolerance = 1e-12)
  testthat::expect_equal(prov_025$land_area_ha, 65000, tolerance = 1e-12)
  # Non-over-full cell 0.75 untouched
  c_075 <- dplyr::filter(capped, .data$lon == 0.75)
  testthat::expect_equal(c_075$land_area_ha, c(40000, 50000))
  # Total territory per cell <= cell_area_ha * (1 + 1e-8)
  terr_check <- dplyr::summarise(
    capped,
    terr = sum(.data$polity_area_ha),
    cap = dplyr::first(.data$cell_area_ha),
    .by = c("lon", "lat")
  )
  testthat::expect_true(all(terr_check$terr <= terr_check$cap * (1 + 1e-8)))

  # Empty support / empty province_codes are no-ops
  testthat::expect_equal(
    nrow(whep:::.level_reconcile_border(
      border_sup[0L, ],
      provs,
      "cap_national"
    )),
    0L
  )
  testthat::expect_identical(
    whep:::.level_reconcile_border(border_sup, character(), "cap_national"),
    border_sup
  )

  # Error abort classes
  bad_inf <- dplyr::mutate(
    border_sup,
    land_area_ha = c(Inf, 48000, 40000, 50000)
  )
  testthat::expect_error(
    whep:::.level_reconcile_border(bad_inf, provs, "cap_national"),
    class = "whep_level_nonfinite_area"
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 1L,
      support = nested_sup,
      containment = cont,
      geographic_key = "polity",
      border_overlap = "cap_national"
    ),
    class = "whep_level_border_overlap_nested"
  )

  # Double-claim gates: co_presence aborts; measured passes coastal, aborts overclaim
  coastal_clash <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,       ~start_year, ~end_year, ~cell_area_ha,
    ~land_area_ha, ~polity_area_ha,
    0.25, 40.25, "AAA-1900-2025",    1900L,       2025L,     100000,
    30000,         30000,
    0.25, 40.25, "AAA-P1-1900-2025", 1900L,       2025L,     100000,
    40000,         40000
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 1L,
      support = coastal_clash,
      containment = cont,
      geographic_key = "polity",
      double_claim = "co_presence"
    ),
    class = "whep_level_support_double_claim"
  )
  testthat::expect_warning(
    meas_ok <- suppressMessages(whep::read_level_country_grid(
      level = 1L,
      support = coastal_clash,
      containment = cont,
      geographic_key = "polity",
      double_claim = "measured"
    )),
    "AAA-1900-2025"
  )
  testthat::expect_true(all(
    meas_ok$cell_area_frac >= 0 & meas_ok$cell_area_frac <= 1
  ))

  interior_clash <- dplyr::mutate(
    coastal_clash,
    land_area_ha = c(70000, 70000),
    polity_area_ha = c(70000, 70000)
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 1L,
      support = interior_clash,
      containment = cont,
      geographic_key = "polity",
      double_claim = "measured"
    ),
    class = "whep_level_support_double_claim"
  )

  # Container scope, depth, empty support, missing nested container, out-of-range share
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 1L,
      support = sup,
      containment = cont,
      containers = "ZZZ-1900-2025",
      geographic_key = "polity"
    ),
    class = "whep_level_container_not_admitted"
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 2L,
      support = sup,
      containment = cont,
      geographic_key = "polity"
    ),
    class = "whep_level_no_edges"
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 1L,
      support = dplyr::filter(sup, .data$polity_code == "BBB-1900-2025"),
      containment = cont,
      geographic_key = "polity"
    ),
    class = "whep_level_support_empty"
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      level = 1L,
      support = dplyr::filter(nested_sup, .data$polity_code != "AAA-1900-2025"),
      containment = cont,
      geographic_key = "polity"
    ),
    class = "whep_level_container_missing"
  )
  bad_frac_nest <- dplyr::mutate(
    nested_sup,
    container_area_frac = c(NA_real_, NA_real_, 2.5, 0.75)
  )
  testthat::expect_error(
    suppressMessages(whep::read_level_country_grid(
      level = 1L,
      support = bad_frac_nest,
      containment = cont,
      geographic_key = "polity"
    )),
    class = "whep_level_share_out_of_range"
  )

  # Containment cycle aborts cleanly
  cyclic <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "X1",         "X2",            1900L,       2025L,
    "X2",         "X1",            1900L,       2025L
  )
  testthat::expect_error(
    whep:::.level_edge_depth(cyclic),
    "cycle"
  )
})

testthat::test_that("build_allocation_layer enforces per-epoch partition, unclaimed bounds, and aborts", {
  testthat::skip_if_not_installed("pointblank")

  # Two disjoint succession epochs [1900, 1990) and [1990, 2025): sum is 1 per
  # epoch (never falsely summed to 2 across epochs)
  grid0 <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_frac, ~land_area_ha,
    0.25, 40.25, "AAA-1900-1990", 1900L,       1990L,     0.6,             60000,
    0.25, 40.25, "BBB-1900-2025", 1900L,       2025L,     0.4,             40000,
    0.25, 40.25, "AAA-1990-2025", 1990L,       2025L,     0.6,             60000
  )
  grid_deep <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~level_polity_code, ~level, ~start_year, ~end_year,
    ~cell_area_frac, ~land_area_ha,
    0.25, 40.25, "AAA-1900-1990", "AAA-P1",           1L,     1900L,       1990L,
    0.25,            25000,
    0.25, 40.25, "AAA-1900-1990", "AAA-P2",           1L,     1900L,       1990L,
    0.35,            35000,
    0.25, 40.25, "AAA-1990-2025", "AAA-P1",           1L,     1990L,       2025L,
    0.20,            20000,
    0.25, 40.25, "AAA-1990-2025", "AAA-P2",           1L,     1990L,       2025L,
    0.40,            40000
  )
  granted <- tibble::tribble(
    ~polity_code,    ~level,
    "AAA-1900-1990", 1L,
    "AAA-1990-2025", 1L
  )

  layer <- whep::build_allocation_layer(grid0, grid_deep, granted)
  testthat::expect_false("area_code" %in% names(layer))
  pointblank::expect_col_vals_between(layer, "cell_area_frac", 0, 1)
  # Granted containers keep zero level-0 rows
  testthat::expect_equal(
    nrow(dplyr::filter(
      layer,
      .data$polity_code %in% granted$polity_code,
      .data$level == 0L
    )),
    0L
  )
  testthat::expect_equal(nrow(attr(layer, "unclaimed_land")), 0L)
  testthat::expect_equal(nrow(attr(layer, "ragged_coverage")), 0L)

  # Shortfall (< 1) does not abort and is accounted in unclaimed_land attribute
  short_deep <- dplyr::mutate(
    grid_deep,
    cell_area_frac = c(0.15, 0.25, 0.20, 40000 / 100000),
    land_area_ha = c(15000, 25000, 20000, 40000)
  )
  warns <- character()
  short_layer <- withCallingHandlers(
    whep::build_allocation_layer(grid0, short_deep, granted),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_true(any(grepl("unclaimed", warns, ignore.case = TRUE)))
  uncl <- attr(short_layer, "unclaimed_land")
  testthat::expect_equal(nrow(uncl), 1L)
  testthat::expect_equal(uncl$claimed_share, 0.8, tolerance = 1e-12)
  testthat::expect_equal(uncl$unclaimed_share, 0.2, tolerance = 1e-12)
  testthat::expect_equal(
    uncl$claimed_share + uncl$unclaimed_share,
    1,
    tolerance = 1e-12
  )
  testthat::expect_equal(uncl$unclaimed_ha, 20000, tolerance = 1e-8)

  # NULL / empty granted returns grid0 with level columns and empty diagnostics
  no_grant <- suppressMessages(
    whep::build_allocation_layer(grid0, grid_deep, granted = NULL)
  )
  testthat::expect_identical(unique(no_grant$level), 0L)
  testthat::expect_true(all(is.na(no_grant$level_polity_code)))
  testthat::expect_equal(nrow(attr(no_grant, "unclaimed_land")), 0L)
  testthat::expect_equal(nrow(attr(no_grant, "ragged_coverage")), 0L)

  # Over-claimed epoch (> 1) aborts with whep_alloc_layer_not_partition
  over_deep <- dplyr::mutate(
    grid_deep,
    cell_area_frac = c(0.50, 0.35, 0.20, 0.40)
  )
  testthat::expect_error(
    whep::build_allocation_layer(grid0, over_deep, granted),
    class = "whep_alloc_layer_not_partition"
  )

  # Varying share within one epoch aborts with whep_alloc_layer_varying_share
  var_deep <- dplyr::bind_rows(
    grid_deep,
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "AAA-1900-1990",
      level_polity_code = "AAA-P1",
      level = 1L,
      start_year = 1900L,
      end_year = 1990L,
      cell_area_frac = 0.30,
      land_area_ha = 30000
    )
  )
  testthat::expect_error(
    whep::build_allocation_layer(grid0, var_deep, granted),
    class = "whep_alloc_layer_varying_share"
  )

  # Non-finite or negative share aborts (even when paired with >1 to cancel sum)
  for (bad_sh in list(NA_real_, NaN, -0.1, Inf, -Inf)) {
    bad_d <- dplyr::mutate(
      grid_deep,
      cell_area_frac = c(bad_sh, 0.35, 0.20, 0.40)
    )
    testthat::expect_error(
      whep::build_allocation_layer(grid0, bad_d, granted),
      class = "whep_alloc_layer_share_not_finite"
    )
  }
  cancel_d <- dplyr::mutate(
    grid_deep,
    cell_area_frac = c(-0.40, 1.00, 0.20, 0.40)
  )
  testthat::expect_error(
    whep::build_allocation_layer(grid0, cancel_d, granted),
    class = "whep_alloc_layer_share_not_finite"
  )
  gt1_d <- dplyr::mutate(
    grid_deep,
    cell_area_frac = c(1.20, 0.35, 0.20, 0.40)
  )
  testthat::expect_error(
    whep::build_allocation_layer(grid0, gt1_d, granted),
    class = "whep_alloc_layer_not_partition"
  )

  # Granted container missing from grid_deep aborts with whep_alloc_layer_no_supply
  miss_grant <- tibble::tibble(polity_code = "ZZZ-1900-2025", level = 1L)
  testthat::expect_error(
    whep::build_allocation_layer(grid0, grid_deep, miss_grant),
    class = "whep_alloc_layer_no_supply"
  )

  # .level_align_cell_epochs() aligns overlapping intervals cleanly
  unaligned <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~start_year, ~end_year, ~land_area_ha,
    0.25, 40.25, "AAA",        1900L,       2000L,     40000,
    0.25, 40.25, "BBB",        1950L,       2025L,     60000
  )
  aligned <- whep:::.level_align_cell_epochs(unaligned)
  testthat::expect_true(all(aligned$start_year < aligned$end_year))
  testthat::expect_setequal(unique(aligned$start_year), c(1900L, 1950L, 2000L))
  testthat::expect_setequal(unique(aligned$end_year), c(1950L, 2000L, 2025L))

  # .level_fold_output() conserves rainfed_ha + irrigated_ha exactly
  deep_res <- tibble::tribble(
    ~year, ~polity_code, ~level_polity_code, ~level, ~lon, ~lat,  ~item_prod_code,
    ~rainfed_ha, ~irrigated_ha,
    2010L, "AAA",        "AAA-P1",           1L,     0.25, 40.25, 15L,
    120,         30,
    2010L, "AAA",        "AAA-P2",           1L,     0.25, 40.25, 15L,
    80,          20,
    2010L, "BBB",        NA_character_,      0L,     0.25, 40.25, 15L,
    50,          10
  )
  folded <- suppressMessages(whep:::.level_fold_output(
    deep_res,
    output_level = 0L
  ))
  testthat::expect_false("level_polity_code" %in% names(folded))
  testthat::expect_equal(nrow(folded), 2L)
  testthat::expect_equal(sum(folded$rainfed_ha), sum(deep_res$rainfed_ha))
  testthat::expect_equal(sum(folded$irrigated_ha), sum(deep_res$irrigated_ha))
  testthat::expect_identical(
    whep:::.level_fold_output(deep_res, output_level = 1L),
    deep_res
  )
  folded_empty <- suppressMessages(
    whep:::.level_fold_output(deep_res[0L, ], output_level = 0L)
  )
  testthat::expect_equal(nrow(folded_empty), 0L)
})

testthat::test_that("build_level_crop_targets and allocate_level_crops conserve area and validate aborts", {
  testthat::skip_if_not_installed("pointblank")

  weights <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~weight_rainfed,
    ~weight_irrigated, ~cropland_rainfed_ha, ~cropland_irrigated_ha, ~n_cells,
    2010L, "AAA-1900-2025", "AAA-P1-1900-2025", 15L,             300,
    100,               600,                  200,                    1L,
    2010L, "AAA-1900-2025", "AAA-P2-1900-2025", 15L,             700,
    300,               1400,                 600,                    1L
  )
  national <- tibble::tibble(
    year = 2010L,
    polity_code = "AAA-1900-2025",
    item_prod_code = 15L,
    harvested_area_ha = 1000,
    irrigated_area_ha = 200
  )

  # 1. Pattern regime (admin_shares = NULL)
  t_pat <- whep::build_level_crop_targets(national, weights)
  testthat::expect_false("area_code" %in% names(t_pat$targets))
  testthat::expect_equal(sum(t_pat$targets$target_ha), 1000, tolerance = 1e-12)
  testthat::expect_equal(
    sum(t_pat$targets$irrigated_target_ha),
    200,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t_pat$targets$irrigated_target_ha + t_pat$targets$rainfed_target_ha,
    t_pat$targets$target_ha,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    unique(t_pat$targets$method_crop_alloc),
    "pattern_implied"
  )

  # 2. Complete coverage (admin_sum) within tolerance -> exact conservation
  sh_full <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~value,
    2010L, "AAA-1900-2025", "AAA-P1-1900-2025", 15L,             420,
    2010L, "AAA-1900-2025", "AAA-P2-1900-2025", 15L,             630
  )
  t_full <- whep::build_level_crop_targets(national, weights, sh_full)
  testthat::expect_equal(sum(t_full$targets$target_ha), 1000, tolerance = 1e-12)
  testthat::expect_equal(
    t_full$targets$target_ha,
    c(400, 600),
    tolerance = 1e-12
  )

  # Discrepancy exceeding ONLY relative tolerance (500 ha <= 1000 ha abs tol) passes
  sh_rel_only <- dplyr::mutate(sh_full, value = c(200, 300))
  t_rel <- whep::build_level_crop_targets(national, weights, sh_rel_only)
  testthat::expect_equal(sum(t_rel$targets$target_ha), 1000, tolerance = 1e-12)

  # Discrepancy exceeding BOTH relative (>10%) AND absolute (>1000 ha) aborts
  big_nat <- dplyr::mutate(
    national,
    harvested_area_ha = 20000,
    irrigated_area_ha = 0
  )
  sh_bad_disc <- dplyr::mutate(sh_full, value = c(4000, 6000))
  testthat::expect_error(
    whep::build_level_crop_targets(big_nat, weights, sh_bad_disc),
    class = "whep_alloc_admin_discrepancy"
  )

  # 3. Partial coverage (residual): reported binds below national, rescales above
  sh_part_lo <- sh_full[1L, ]
  t_part_lo <- whep::build_level_crop_targets(national, weights, sh_part_lo)
  testthat::expect_equal(
    sum(t_part_lo$targets$target_ha),
    1000,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t_part_lo$targets$target_ha,
    c(420, 580),
    tolerance = 1e-12
  )

  sh_part_hi <- dplyr::mutate(sh_part_lo, value = 1200)
  testthat::expect_warning(
    t_part_hi <- whep::build_level_crop_targets(national, weights, sh_part_hi),
    "clipped"
  )
  testthat::expect_equal(
    sum(t_part_hi$targets$target_ha),
    1000,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t_part_hi$targets$target_ha,
    c(1000, 0),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t_part_hi$targets$irrigation_clipped_ha,
    c(0, 150),
    tolerance = 1e-12
  )

  # 4. Share-only (backcast / share_normalised) regime
  sh_only <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~item_prod_code, ~share,
    2010L, "AAA-1900-2025", "AAA-P1-1900-2025", 15L,             0.25,
    2010L, "AAA-1900-2025", "AAA-P2-1900-2025", 15L,             0.75
  )
  t_sh <- whep::build_level_crop_targets(national, weights, sh_only)
  testthat::expect_equal(t_sh$targets$target_ha, c(250, 750), tolerance = 1e-12)
  testthat::expect_identical(
    unique(t_sh$targets$method_crop_alloc),
    "admin_backcast_luh2"
  )

  # Irrigation clipping invariant: irrigated_target_ha <= target_ha, rainfed >= 0
  nat_clip <- dplyr::mutate(national, irrigated_area_ha = 900)
  sh_clip <- dplyr::mutate(sh_only, share = c(0.10, 0.90))
  t_clip <- suppressWarnings(
    whep::build_level_crop_targets(nat_clip, weights, sh_clip)
  )
  pointblank::expect_col_vals_gte(t_clip$targets, "rainfed_target_ha", 0)
  pointblank::expect_col_vals_gte(t_clip$targets, "irrigated_target_ha", 0)
  testthat::expect_true(all(
    t_clip$targets$irrigated_target_ha <= t_clip$targets$target_ha + 1e-12
  ))
  p1 <- dplyr::filter(
    t_clip$targets,
    .data$level_polity_code == "AAA-P1-1900-2025"
  )
  testthat::expect_equal(p1$rainfed_target_ha, 0)
  testthat::expect_equal(p1$irrigation_clipped_ha, 125, tolerance = 1e-12)

  # Unresolved admin-share row (NA level_polity_code) warned and dropped
  sh_unres <- dplyr::bind_rows(
    sh_part_lo,
    tibble::tibble(
      year = 2010L,
      polity_code = "AAA-1900-2025",
      level_polity_code = NA_character_,
      item_prod_code = 15L,
      value = 999
    )
  )
  testthat::expect_warning(
    t_unres <- whep::build_level_crop_targets(national, weights, sh_unres),
    "level_polity_code"
  )
  testthat::expect_equal(
    sum(t_unres$targets$target_ha),
    1000,
    tolerance = 1e-12
  )

  # Zero harvested area and 0-row country_areas boundary cases
  nat_zero <- dplyr::mutate(
    national,
    harvested_area_ha = 0,
    irrigated_area_ha = 0
  )
  t_zero <- whep::build_level_crop_targets(nat_zero, weights)
  testthat::expect_true(all(t_zero$targets$target_ha == 0))
  testthat::expect_true(all(is.finite(t_zero$targets$target_ha)))

  t_empty <- whep::build_level_crop_targets(national[0L, ], weights)
  testthat::expect_equal(nrow(t_empty$targets), 0L)
  testthat::expect_equal(nrow(t_empty$coverage), 0L)

  # End-to-end polity-native allocate_level_crops() conservation
  layer <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    0.25, 40.25, "AAA-1900-2025", "AAA-P1-1900-2025", 1L,     1.0,
    0.75, 40.25, "AAA-1900-2025", "AAA-P2-1900-2025", 1L,     0.6,
    0.75, 40.25, "BBB-1900-2025", NA_character_,      0L,     0.4
  )
  nat_both <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2010L, "AAA-1900-2025", 15L,             500,                100,
    2010L, "BBB-1900-2025", 15L,             120,                20
  )
  patterns <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 40.25, 15L,             0.5,
    0.75, 40.25, 15L,             0.5
  )
  cropland <- tibble::tribble(
    ~lon, ~lat,  ~year, ~cropland_ha,
    0.25, 40.25, 2010L, 1000,
    0.75, 40.25, 2010L, 1000
  )
  res <- whep::allocate_level_crops(
    country_areas = nat_both,
    crop_patterns = patterns,
    gridded_cropland = cropland,
    allocation_layer = layer,
    admin_shares = sh_only
  )
  testthat::expect_false("area_code" %in% names(res$allocation))
  testthat::expect_setequal(
    res$allocation$polity_code,
    c("AAA-1900-2025", "BBB-1900-2025")
  )
  pointblank::expect_col_vals_gte(res$allocation, "rainfed_ha", 0)
  pointblank::expect_col_vals_gte(res$allocation, "irrigated_ha", 0)
  testthat::expect_equal(
    sum(res$allocation$rainfed_ha + res$allocation$irrigated_ha),
    sum(nat_both$harvested_area_ha),
    tolerance = 1e-6
  )
  testthat::expect_true(all(abs(res$conservation$difference_ha) <= 1e-6))

  # Abort classes on allocate_level_crops() and build_level_crop_targets()
  layer_l0 <- dplyr::mutate(
    layer,
    level = 0L,
    level_polity_code = NA_character_
  )
  testthat::expect_error(
    whep::allocate_level_crops(nat_both, patterns, cropland, layer_l0),
    class = "whep_alloc_no_granted_depth"
  )
  testthat::expect_error(
    whep::allocate_level_crops(
      nat_both,
      patterns,
      cropland,
      layer,
      config = list(area_key = "fao")
    ),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep::allocate_level_crops(
      dplyr::mutate(nat_both, harvested_area_ha = c(Inf, 120)),
      patterns,
      cropland,
      layer
    ),
    class = "whep_alloc_nonfinite_national"
  )
  testthat::expect_error(
    whep::allocate_level_crops(
      dplyr::mutate(nat_both, harvested_area_ha = c(-5, 120)),
      patterns,
      cropland,
      layer
    ),
    class = "whep_alloc_negative_national"
  )
  testthat::expect_error(
    whep::build_level_crop_targets(
      national,
      weights,
      dplyr::mutate(sh_full, value = c(-10, 630))
    ),
    class = "whep_alloc_negative_value"
  )
  testthat::expect_error(
    whep::build_level_crop_targets(
      national,
      weights,
      dplyr::mutate(sh_full, value = c(Inf, 630))
    ),
    class = "whep_alloc_nonfinite_value"
  )
  testthat::expect_error(
    whep::build_level_crop_targets(
      national,
      weights,
      dplyr::bind_rows(sh_full, sh_full[1L, ])
    ),
    class = "whep_alloc_duplicate_shares"
  )

  # admin_coverage_prototype() returns a 0-row typed tibble
  proto <- whep::admin_coverage_prototype()
  testthat::expect_s3_class(proto, "tbl_df")
  testthat::expect_equal(nrow(proto), 0L)
})

# Section 3: R/crop_allocation.R ------------------------------------------

testthat::test_that("crop_allocation validates weights, polity_code identity, and CBS share sums", {
  testthat::skip_if_not_installed("pointblank")

  alloc <- .spi_native_alloc()
  checked <- whep:::.crop_allocation_check(alloc, years = c(2010L, 2011L))
  testthat::expect_false("area_code" %in% names(checked$weights))
  testthat::expect_false("area_code" %in% names(checked$fallback))
  pointblank::expect_col_vals_between(checked$weights, "area_weight", 0, 1)
  pointblank::expect_col_vals_between(checked$fallback, "cropland_weight", 0, 1)

  # reporting_polity_code normalizes cleanly to polity_code without area_code
  alloc_rep <- list(
    weights = dplyr::rename(
      alloc$weights,
      reporting_polity_code = "polity_code"
    ),
    fallback = dplyr::rename(
      alloc$fallback,
      reporting_polity_code = "polity_code"
    )
  )
  checked_rep <- whep:::.crop_allocation_check(
    alloc_rep,
    years = c(2010L, 2011L)
  )
  testthat::expect_true("polity_code" %in% names(checked_rep$weights))
  testthat::expect_false("area_code" %in% names(checked_rep$weights))

  # Empty years returns 0-row typed allocation offline without reading pins
  pol_grid <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "AAA-1960-2025",
    cell_area_frac = 1
  )
  empty_alloc <- whep:::.crop_allocation(integer(0L), pol_grid)
  testthat::expect_equal(nrow(empty_alloc$weights), 0L)
  testthat::expect_equal(nrow(empty_alloc$fallback), 0L)
  testthat::expect_true("polity_code" %in% names(empty_alloc$weights))
  testthat::expect_false("area_code" %in% names(empty_alloc$weights))

  # .crop_allocation_cbs(): pooling multiple prod codes into CBS item
  item_map <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L,             2511L,
    27L,             2511L
  )
  cbs <- whep:::.crop_allocation_cbs(alloc, item_map)
  testthat::expect_false("area_code" %in% names(cbs))
  testthat::expect_setequal(
    cbs$polity_code,
    c("AAA-1960-2025", "BBB-1900-2025")
  )
  pointblank::expect_col_vals_between(cbs, "cell_share", 0, 1)

  cbs_sums <- dplyr::summarise(
    cbs,
    s = sum(.data$cell_share),
    .by = c("polity_code", "year", "item_cbs_code")
  )
  testthat::expect_equal(cbs_sums$s, rep(1, nrow(cbs_sums)), tolerance = 1e-12)

  # AAA 2010 pools 600 (0.25) and 200+400=600 (0.75) -> exact 0.5 / 0.5
  aaa_2010 <- cbs |>
    dplyr::filter(.data$polity_code == "AAA-1960-2025", .data$year == 2010L) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(aaa_2010$cell_share, c(0.5, 0.5), tolerance = 1e-12)

  # Zero crop_area_ha excluded rather than yielding NaN; empty returns 0 rows
  zero_alloc <- list(
    weights = dplyr::mutate(alloc$weights, crop_area_ha = 0)
  )
  cbs_zero <- whep:::.crop_allocation_cbs(zero_alloc, item_map)
  testthat::expect_equal(nrow(cbs_zero), 0L)
  testthat::expect_identical(typeof(cbs_zero$polity_code), "character")

  # Overflow-safe scaling for huge crop_area_ha
  huge_alloc <- list(
    weights = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
      0.25, 40.25, "AAA-1960-2025", 15L,             2010L, 1e308,
      0.75, 40.25, "AAA-1960-2025", 15L,             2010L, 1e308
    )
  )
  cbs_huge <- whep:::.crop_allocation_cbs(huge_alloc, item_map[1L, ])
  testthat::expect_true(all(is.finite(cbs_huge$cell_share)))
  testthat::expect_equal(cbs_huge$cell_share, c(0.5, 0.5), tolerance = 1e-12)
})

testthat::test_that("crop_allocation_spread and .n_grid_npp conserve extensive mass and keep densities", {
  alloc <- .spi_native_alloc()
  tbl <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~area_ha, ~prod_n_t, ~yield_t_ha,
    "AAA-1960-2025", 15L,             2010L, 800,      40,        5.0,
    "AAA-1960-2025", 44L,             2010L, 200,      10,        2.5,
    "BBB-1900-2025", 15L,             2010L, 500,      25,        3.0,
    "AAA-1960-2025", 15L,             2011L, 0,        0,         4.0,
    "ZZZ-1960-2025", 15L,             2010L, 150,      7.5,       1.5
  )

  out <- whep:::.crop_allocation_spread(
    tbl,
    alloc,
    extensive = c("area_ha", "prod_n_t")
  )
  testthat::expect_false("area_code" %in% names(out$spread))
  testthat::expect_false("area_code" %in% names(out$unplaced))
  testthat::expect_identical(out$unplaced$polity_code, "ZZZ-1960-2025")

  # Global conservation: spread + unplaced == input for every extensive column
  testthat::expect_equal(
    sum(out$spread$area_ha) + sum(out$unplaced$area_ha),
    sum(tbl$area_ha),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(out$spread$prod_n_t) + sum(out$unplaced$prod_n_t),
    sum(tbl$prod_n_t),
    tolerance = 1e-12
  )

  # Per-(polity_code, item_prod_code, year) exact conservation + unscaled density
  grouped <- out$spread |>
    dplyr::summarise(
      area_ha = sum(.data$area_ha),
      prod_n_t = sum(.data$prod_n_t),
      min_y = min(.data$yield_t_ha),
      max_y = max(.data$yield_t_ha),
      .by = c("polity_code", "item_prod_code", "year")
    ) |>
    dplyr::inner_join(
      tbl,
      by = c("polity_code", "item_prod_code", "year"),
      suffix = c("_sp", "_in")
    )
  testthat::expect_equal(nrow(grouped), 4L)
  testthat::expect_equal(
    grouped$area_ha_sp,
    grouped$area_ha_in,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    grouped$prod_n_t_sp,
    grouped$prod_n_t_in,
    tolerance = 1e-12
  )
  testthat::expect_equal(grouped$min_y, grouped$yield_t_ha, tolerance = 1e-12)
  testthat::expect_equal(grouped$max_y, grouped$yield_t_ha, tolerance = 1e-12)

  # Fallback placement for crop 44 (barley) uses AAA 2010 cropland_weight 0.6/0.4
  barley <- out$spread |>
    dplyr::filter(.data$item_prod_code == 44L) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(barley$area_ha, c(120, 80), tolerance = 1e-12)

  # Zero extensive row spreads cleanly to exact 0 without NaN
  z_rows <- dplyr::filter(out$spread, .data$year == 2011L)
  testthat::expect_equal(z_rows$area_ha, c(0, 0))
  testthat::expect_equal(z_rows$prod_n_t, c(0, 0))

  # Empty 0-row input preserves schema and polity_code type
  out_empty <- whep:::.crop_allocation_spread(
    tbl[0L, ],
    alloc,
    extensive = c("area_ha", "prod_n_t")
  )
  testthat::expect_equal(nrow(out_empty$spread), 0L)
  testthat::expect_equal(nrow(out_empty$unplaced), 0L)
  testthat::expect_true(all(
    c("lon", "lat", "polity_code") %in% names(out_empty$spread)
  ))

  # .n_npp_extensive_columns() and .n_grid_npp()
  testthat::expect_setequal(
    whep:::.n_npp_extensive_columns(tbl),
    c("area_ha", "prod_n_t")
  )
  bad_npp <- dplyr::mutate(tbl, mystery_metric = 1)
  testthat::expect_error(
    whep:::.n_npp_extensive_columns(bad_npp),
    "neither"
  )
  gridded_npp <- whep:::.n_grid_npp(tbl[1:3, ], alloc)
  testthat::expect_true("item_cbs_code" %in% names(gridded_npp))
  testthat::expect_equal(
    sum(gridded_npp$area_ha),
    sum(tbl$area_ha[1:3]),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(gridded_npp$prod_n_t),
    sum(tbl$prod_n_t[1:3]),
    tolerance = 1e-12
  )
})

testthat::test_that("crop_allocation aborts with exact condition classes on invalid inputs", {
  alloc <- .spi_native_alloc()
  tbl <- tibble::tibble(
    polity_code = "AAA-1960-2025",
    item_prod_code = 15L,
    year = 2010L,
    area_ha = 100
  )

  # Identity aborts: conflicting columns, blank/NA identity, mixed native/legacy
  conflict_w <- dplyr::mutate(
    alloc$weights,
    reporting_polity_code = "OTHER-1960-2025"
  )
  testthat::expect_error(
    whep:::.crop_allocation_check(
      list(weights = conflict_w, fallback = alloc$fallback),
      2010L
    ),
    class = "whep_crop_allocation_identity"
  )
  for (bad_pol in list(NA_character_, "", "   ")) {
    bad_w <- dplyr::mutate(alloc$weights, polity_code = bad_pol)
    testthat::expect_error(
      whep:::.crop_allocation_check(
        list(weights = bad_w, fallback = alloc$fallback),
        2010L
      ),
      class = "whep_crop_allocation_identity"
    )
  }
  leg_fb <- dplyr::transmute(
    alloc$fallback,
    lon = .data$lon,
    lat = .data$lat,
    area_code = 10L,
    year = .data$year,
    cropland_weight = .data$cropland_weight
  )
  testthat::expect_error(
    whep:::.crop_allocation_check(
      list(weights = alloc$weights, fallback = leg_fb),
      2010L
    ),
    class = "whep_crop_allocation_identity"
  )
  leg_tbl <- tibble::tibble(
    area_code = 10L,
    item_prod_code = 15L,
    year = 2010L,
    area_ha = 100
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(leg_tbl, alloc, "area_ha"),
    class = "whep_crop_allocation_identity"
  )
  testthat::expect_error(
    whep:::.crop_alloc_legacy_check(tbl),
    class = "whep_crop_allocation_identity"
  )
  pooled_leg <- tibble::tribble(
    ~area_code, ~year, ~polity_code,
    10L,        2010L, "AAA-1960-2025",
    10L,        2010L, "BBB-1900-2025"
  )
  testthat::expect_error(
    whep:::.crop_alloc_legacy_check(pooled_leg),
    class = "whep_crop_allocation_identity"
  )
  testthat::expect_error(
    whep:::.crop_alloc_require_legacy(tbl),
    class = "whep_crop_allocation_identity"
  )

  # Year aborts
  for (bad_yr in list(2010.5, "2010", NA_integer_, Inf)) {
    testthat::expect_error(
      whep:::.crop_allocation_check(alloc, bad_yr),
      class = "whep_crop_allocation_year"
    )
  }

  # Static crop_patterns layer refused
  testthat::expect_error(
    whep:::.crop_alloc_refuse_patterns(
      list(crop_patterns = tibble::tibble()),
      "test_fn"
    ),
    class = "whep_crop_allocation_static_layer"
  )

  # Absent requested year
  testthat::expect_error(
    whep:::.crop_allocation_check(alloc, years = c(2010L, 2015L)),
    class = "whep_absent_input"
  )

  # Weight sum, sign, finiteness, coords, structure, and extensive column aborts
  bad_sum <- alloc
  bad_sum$weights$area_weight[1L] <- 0.50
  testthat::expect_error(
    whep:::.crop_allocation_check(bad_sum, 2010L),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl, bad_sum, "area_ha"),
    class = "whep_crop_allocation"
  )

  bad_neg <- alloc
  bad_neg$weights$area_weight[1L] <- -0.25
  bad_neg$weights$area_weight[2L] <- 1.25
  testthat::expect_error(
    whep:::.crop_allocation_check(bad_neg, 2010L),
    class = "whep_crop_allocation"
  )

  bad_coord <- alloc
  bad_coord$weights$lon[1L] <- Inf
  testthat::expect_error(
    whep:::.crop_allocation_check(bad_coord, 2010L),
    class = "whep_crop_allocation"
  )

  testthat::expect_error(
    whep:::.crop_allocation_spread("not_df", alloc, "area_ha"),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(
      dplyr::mutate(tbl, lon = 0.25),
      alloc,
      "area_ha"
    ),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl, alloc, "missing_col"),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(
      dplyr::mutate(tbl, label = "wheat"),
      alloc,
      "label"
    ),
    class = "whep_crop_allocation"
  )
  bad_ha <- list(weights = dplyr::mutate(alloc$weights, crop_area_ha = -1))
  testthat::expect_error(
    whep:::.crop_allocation_cbs(
      bad_ha,
      tibble::tibble(item_prod_code = 15L, item_cbs_code = 2511L)
    ),
    class = "whep_crop_allocation"
  )
})

# Section 4: R/admin_shares_polities.R ------------------------------------

testthat::test_that("resolve_admin_units enforces accounting, code-system isolation, and specificity", {
  testthat::skip_if_not_installed("pointblank")

  aliases <- .spi_admin_aliases()

  # Per-row mixed code_system: identical ID "21" across five code systems, plus
  # year-specificity tests and >5 unresolved IDs in one group to test capping
  rows <- tibble::tribble(
    ~source, ~source_native_unit_id, ~source_native_unit_name, ~nuts_version,
    ~year, ~level_polity_code,
    "S_US",  "21",                   "Spain",                  NA_character_,
    2000L, "STALE-CODE",
    "S_BR",  "21",                   "ESP",                    NA_character_,
    2000L, "STALE-CODE",
    "S_EU",  "21",                   "France",                 "2013",
    2000L, NA_character_,
    "S_EU",  "21",                   "France",                 "2016",
    2000L, NA_character_,
    "S_JRC", "21",                   "France",                 "2016",
    2000L, NA_character_,
    "S_EU",  "FR21",                 "Champagne",              "2013",
    1998L, NA_character_,
    "S_EU",  "FR21",                 "Champagne",              "2013",
    2005L, NA_character_,
    "S_EU",  "FR21",                 "Champagne",              "2013",
    2015L, NA_character_,
    "S_JP",  "JPN-AICHI",            "Aichi",                  NA_character_,
    2000L, NA_character_,
    "S_EU",  "ZZ6",                  "Spain",                  "2013",
    2000L, NA_character_,
    "S_EU",  "ZZ2",                  "ESP",                    "2013",
    2000L, NA_character_,
    "S_EU",  "ZZ1",                  "Unknown",                "2013",
    2000L, NA_character_,
    "S_EU",  "ZZ5",                  "Unknown",                "2013",
    2000L, NA_character_,
    "S_EU",  "ZZ4",                  "Unknown",                "2013",
    2000L, NA_character_,
    "S_EU",  "ZZ3",                  "Unknown",                "2013",
    2000L, NA_character_
  )
  systems <- c(
    "usda-nass-fips",
    "ibge-uf",
    "eurostat-nuts",
    "eurostat-nuts",
    "jrc-nuts",
    "eurostat-nuts",
    "eurostat-nuts",
    "eurostat-nuts",
    "whep-lab-japan",
    rep("eurostat-nuts", 6L)
  )

  out <- whep::resolve_admin_units(
    rows,
    code_system = systems,
    aliases = aliases
  )
  res <- out$rows
  diag <- out$diagnostics

  # Row preservation and exact accounting invariants
  testthat::expect_equal(nrow(res), nrow(rows))
  testthat::expect_equal(sum(diag$n_rows), nrow(res))
  testthat::expect_equal(
    sum(diag$n_unresolved),
    sum(is.na(res$level_polity_code))
  )
  pointblank::expect_col_exists(
    diag,
    c("source", "alias_source", "n_rows", "n_unresolved", "example_ids")
  )
  pointblank::expect_col_vals_gte(diag, "n_unresolved", 0L)
  testthat::expect_true(all(diag$n_unresolved <= diag$n_rows))
  testthat::expect_equal(
    diag$n_unresolved,
    sort(diag$n_unresolved, decreasing = TRUE)
  )

  # Code-system isolation for identical raw ID "21"
  testthat::expect_identical(
    res$level_polity_code[1:5],
    c(
      "FIX-US-KY-1792-2025",
      "FIX-BR-MA-1889-2025",
      "FIX-EU13-21-1990-2016",
      "FIX-EU16-21-2016-2025",
      "FIX-JRC-21-2016-2025"
    )
  )
  testthat::expect_identical(
    res$alias_source[1:5],
    c(
      "usda-nass-fips",
      "ibge-uf",
      "eurostat-nuts2013",
      "eurostat-nuts2016",
      "jrc-nuts2016"
    )
  )

  # Specificity hierarchy: narrow [1995, 2000] > wide [1990, 2010] > open
  testthat::expect_identical(
    res$level_polity_code[6:8],
    c("FIX-FR21-NARROW", "FIX-FR21-WIDE", "FIX-FR21-OPEN")
  )
  testthat::expect_identical(res$level_polity_code[9L], "JPN-23-1871-2025")

  # source_native_unit_name ("Spain", "ESP") never leaks into resolution
  testthat::expect_true(all(is.na(res$level_polity_code[10:15])))

  # Diagnostics cap example_ids at 5 distinct IDs sorted in C locale
  eu13_diag <- dplyr::filter(diag, .data$alias_source == "eurostat-nuts2013")
  testthat::expect_identical(eu13_diag$n_unresolved, 6L)
  testthat::expect_identical(eu13_diag$example_ids, "ZZ1|ZZ2|ZZ3|ZZ4|ZZ5")

  # Fully resolved groups have NA example_ids
  fully_res <- dplyr::filter(diag, .data$n_unresolved == 0L)
  testthat::expect_true(all(is.na(fully_res$example_ids)))
})

testthat::test_that("resolve_admin_units handles empty/NA boundaries and validation aborts", {
  aliases <- .spi_admin_aliases()

  # 0-row inputs (unversioned and versioned)
  empty_x <- tibble::tibble(
    source = character(),
    source_native_unit_id = character(),
    nuts_version = character(),
    year = integer()
  )
  out_e1 <- whep::resolve_admin_units(
    empty_x,
    "usda-nass-fips",
    aliases = aliases
  )
  out_e2 <- whep::resolve_admin_units(
    empty_x,
    "eurostat-nuts",
    aliases = aliases
  )
  for (oe in list(out_e1, out_e2)) {
    testthat::expect_equal(nrow(oe$rows), 0L)
    testthat::expect_equal(nrow(oe$diagnostics), 0L)
    testthat::expect_true(all(
      c("alias_source", "level_polity_code") %in% names(oe$rows)
    ))
  }

  # 0-row aliases resolves everything to NA cleanly
  base_x <- tibble::tribble(
    ~source, ~source_native_unit_id, ~nuts_version, ~year,
    "S_EU",  "21",                   "2013",        2000L,
    "S_EU",  NA_character_,          "2013",        2000L,
    "S_EU",  "21",                   "   ",         2000L,
    "S_EU",  "FR21",                 "2013",        NA_integer_
  )
  out_no_al <- whep::resolve_admin_units(
    base_x,
    "eurostat-nuts",
    aliases = aliases[0L, ]
  )
  testthat::expect_true(all(is.na(out_no_al$rows$level_polity_code)))
  testthat::expect_equal(sum(out_no_al$diagnostics$n_unresolved), nrow(base_x))

  # NA unit_id, blank nuts_version, and NA year (matches open-year alias only)
  out_b <- whep::resolve_admin_units(base_x, "eurostat-nuts", aliases = aliases)
  testthat::expect_identical(
    out_b$rows$level_polity_code[1L],
    "FIX-EU13-21-1990-2016"
  )
  testthat::expect_true(is.na(out_b$rows$level_polity_code[2L]))
  testthat::expect_true(is.na(out_b$rows$alias_source[3L]))
  testthat::expect_true(is.na(out_b$rows$level_polity_code[3L]))
  testthat::expect_identical(out_b$rows$level_polity_code[4L], "FIX-FR21-OPEN")

  # Sole NA unit_id unresolved group contributes NA example_ids
  na_only <- base_x[2L, ]
  out_na <- whep::resolve_admin_units(
    na_only,
    "eurostat-nuts",
    aliases = aliases
  )
  testthat::expect_identical(out_na$diagnostics$n_unresolved, 1L)
  testthat::expect_true(is.na(out_na$diagnostics$example_ids))

  # data.table input returned as tibble without mutating caller; custom year_col
  dt_in <- data.table::data.table(
    source = "S_US",
    source_native_unit_id = "21",
    obs_year = 2000
  )
  out_dt <- whep::resolve_admin_units(
    dt_in,
    "usda-nass-fips",
    year_col = "obs_year",
    aliases = aliases
  )
  testthat::expect_s3_class(out_dt$rows, "tbl_df")
  testthat::expect_false("level_polity_code" %in% names(dt_in))
  testthat::expect_identical(
    out_dt$rows$level_polity_code,
    "FIX-US-KY-1792-2025"
  )

  # Error aborts across all input contracts
  testthat::expect_error(
    whep::resolve_admin_units("not_df", "usda-nass-fips", aliases = aliases),
    "data frame"
  )
  testthat::expect_error(
    whep::resolve_admin_units(
      base_x,
      "usda-nass-fips",
      year_col = c("a", "b"),
      aliases = aliases
    ),
    "single column name"
  )
  testthat::expect_error(
    whep::resolve_admin_units(
      dplyr::select(base_x, -"source_native_unit_id"),
      "usda-nass-fips",
      aliases = aliases
    ),
    "missing column"
  )
  testthat::expect_error(
    whep::resolve_admin_units(
      dplyr::mutate(base_x, year = as.character(.data$year)),
      "usda-nass-fips",
      aliases = aliases
    ),
    "numeric"
  )
  for (bad_yr in list(2000.5, Inf, NaN)) {
    testthat::expect_error(
      whep::resolve_admin_units(
        dplyr::mutate(base_x[1L, ], year = bad_yr),
        "usda-nass-fips",
        aliases = aliases
      ),
      "finite whole integer"
    )
  }
  testthat::expect_error(
    whep::resolve_admin_units(base_x, character(), aliases = aliases),
    "character vector"
  )
  testthat::expect_error(
    whep::resolve_admin_units(
      base_x,
      c("usda-nass-fips", "ibge-uf"),
      aliases = aliases
    ),
    "length 1"
  )
  testthat::expect_error(
    whep::resolve_admin_units(base_x, "unknown-system", aliases = aliases),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::resolve_admin_units(
      dplyr::select(base_x, -"nuts_version"),
      "eurostat-nuts",
      aliases = aliases
    ),
    "nuts_version"
  )
  testthat::expect_error(
    whep::resolve_admin_units(base_x, "usda-nass-fips", aliases = "not_df"),
    "data frame"
  )
  testthat::expect_error(
    whep::resolve_admin_units(
      base_x,
      "usda-nass-fips",
      aliases = dplyr::select(aliases, -"polity_code")
    ),
    "missing column"
  )
})

# Section 5: Cross-module end-to-end invariant ----------------------------

testthat::test_that("end-to-end offline flow conserves area and polity_code across all four modules", {
  testthat::skip_if_not_installed("pointblank")

  # 1. Resolve subnational native admin IDs -> level_polity_code
  raw_admin <- tibble::tribble(
    ~source,   ~source_native_unit_id, ~year, ~polity_code,    ~item_prod_code, ~value,
    "TEST_ST", "P1",                   2010L, "AAA-1900-2025", 15L,             250,
    "TEST_ST", "P2",                   2010L, "AAA-1900-2025", 15L,             750
  )
  admin_aliases <- tibble::tribble(
    ~source_label, ~source,          ~year_start, ~year_end,   ~polity_code,
    "P1",          "usda-nass-fips", NA_integer_, NA_integer_, "AAA-P1-1900-2025",
    "P2",          "usda-nass-fips", NA_integer_, NA_integer_, "AAA-P2-1900-2025"
  )
  resolved <- whep::resolve_admin_units(
    raw_admin,
    "usda-nass-fips",
    aliases = admin_aliases
  )
  testthat::expect_identical(sum(resolved$diagnostics$n_unresolved), 0L)

  # 2. Build level-0 and level-1 polity-native grids and compose allocation layer
  sup_l0 <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 40.25, "AAA-1900-2025", 1900L,       2025L,     100000,        100000,
    0.75, 40.25, "AAA-1900-2025", 1900L,       2025L,     100000,        30000,
    0.75, 40.25, "BBB-1900-2025", 1900L,       2025L,     100000,        50000
  )
  g0 <- whep::read_level_country_grid(
    level = 0L,
    support = sup_l0,
    grid_vintage = "year_aware",
    geographic_key = "polity"
  )
  g1 <- suppressWarnings(suppressMessages(whep::read_level_country_grid(
    level = 1L,
    support = .spi_level1_support(),
    containment = .spi_containment(),
    geographic_key = "polity"
  )))
  layer <- whep::build_allocation_layer(
    g0,
    g1,
    granted = tibble::tibble(polity_code = "AAA-1900-2025", level = 1L)
  )
  pointblank::expect_col_vals_between(layer, "cell_area_frac", 0, 1)
  cell_sums <- dplyr::summarise(
    layer,
    frac_sum = sum(.data$cell_area_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_equal(cell_sums$frac_sum, c(1, 1), tolerance = 1e-12)

  # 3. Allocate national crop areas onto the composed layer
  nat_crops <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    2010L, "AAA-1900-2025", 15L,             1000,
    2010L, "BBB-1900-2025", 15L,             400
  )
  patterns <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 40.25, 15L,             0.6,
    0.75, 40.25, 15L,             0.4
  )
  cropland <- tibble::tribble(
    ~lon, ~lat,  ~year, ~cropland_ha,
    0.25, 40.25, 2010L, 2000,
    0.75, 40.25, 2010L, 2000
  )
  alloc_res <- whep::allocate_level_crops(
    country_areas = nat_crops,
    crop_patterns = patterns,
    gridded_cropland = cropland,
    allocation_layer = layer,
    admin_shares = resolved$rows
  )
  testthat::expect_equal(
    sum(alloc_res$allocation$rainfed_ha + alloc_res$allocation$irrigated_ha),
    1400,
    tolerance = 1e-6
  )

  # 4. Fold allocated hectares to polity weights and spread extensive N mass
  folded <- suppressMessages(
    whep:::.level_fold_output(alloc_res$allocation, output_level = 0L)
  )
  w_tbl <- folded |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_prod_code = .data$item_prod_code,
      year = .data$year,
      crop_area_ha = .data$rainfed_ha + .data$irrigated_ha
    ) |>
    dplyr::mutate(
      area_weight = .data$crop_area_ha / sum(.data$crop_area_ha),
      .by = c("polity_code", "item_prod_code", "year")
    )
  fb_tbl <- w_tbl |>
    dplyr::summarise(
      ha = sum(.data$crop_area_ha),
      .by = c("lon", "lat", "polity_code", "year")
    ) |>
    dplyr::mutate(
      cropland_weight = .data$ha / sum(.data$ha),
      .by = c("polity_code", "year")
    ) |>
    dplyr::select(-"ha")
  alloc_pkg <- whep:::.crop_allocation_check(
    list(weights = w_tbl, fallback = fb_tbl),
    years = 2010L
  )

  n_table <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~area_ha, ~n_input_t,
    "AAA-1900-2025", 15L,             2010L, 1000,     80,
    "BBB-1900-2025", 15L,             2010L, 400,      32
  )
  spread_out <- whep:::.crop_allocation_spread(
    n_table,
    alloc_pkg,
    extensive = c("area_ha", "n_input_t")
  )
  testthat::expect_equal(nrow(spread_out$unplaced), 0L)
  testthat::expect_false("area_code" %in% names(spread_out$spread))
  testthat::expect_equal(
    sum(spread_out$spread$area_ha),
    1400,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(spread_out$spread$n_input_t),
    112,
    tolerance = 1e-12
  )
})
