.polity_grid_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~start_year, ~end_year,
    0.25, 0.25, "AAA-1900-1950", 1900L, 1950L,
    0.25, 0.25, "BBB-1900-1950", 1900L, 1950L,
    0.25, 0.25, "CCC-1950-2000", 1950L, 2000L
  ) |>
    dplyr::mutate(cell_area_ha = 100, land_area_ha = c(30, 70, 100))
}

testthat::test_that("a polity grid needs no source reporting code", {
  support <- .polity_grid_fixture()
  grid <- whep::read_level_country_grid(support = support)
  testthat::expect_setequal(grid$polity_code, support$polity_code)
  testthat::expect_false("area_code" %in% names(grid))
  testthat::expect_equal(grid$land_area_ha, support$land_area_ha)
  totals <- grid |>
    dplyr::summarise(total = sum(cell_area_frac), .by = start_year)
  testthat::expect_equal(totals$total, c(1, 1))
  testthat::expect_equal(grid$cell_area_frac, c(0.3, 0.7, 1))
})

testthat::test_that("shared source buckets do not merge distinct polities", {
  support <- dplyr::mutate(.polity_grid_fixture(), area_code = 999L)
  grid <- whep::read_level_country_grid(
    support = support,
    reference_year = 1949L
  )
  testthat::expect_setequal(
    grid$polity_code,
    c("AAA-1900-1950", "BBB-1900-1950")
  )
  next_grid <- whep::read_level_country_grid(
    support = support,
    reference_year = 1950L
  )
  testthat::expect_identical(next_grid$polity_code, "CCC-1950-2000")
})

testthat::test_that("native grid refuses missing identity and duplicate claims", {
  support <- .polity_grid_fixture()
  support$polity_code[1] <- NA_character_
  testthat::expect_error(
    whep::read_level_country_grid(support = support),
    class = "whep_polity_grid_identity"
  )
  duplicate <- dplyr::bind_rows(.polity_grid_fixture(), .polity_grid_fixture())
  testthat::expect_error(
    whep::read_level_country_grid(support = duplicate),
    class = "whep_polity_grid_duplicate"
  )
})

testthat::test_that("native grid refuses measured overclaim and invalid areas", {
  support <- .polity_grid_fixture()
  support$land_area_ha[1] <- 40
  testthat::expect_error(
    whep::read_level_country_grid(support = support),
    class = "whep_polity_grid_overclaim"
  )
  support$land_area_ha[1] <- NA_real_
  testthat::expect_error(
    whep::read_level_country_grid(support = support),
    class = "whep_polity_grid_area"
  )
})

testthat::test_that("native grid refuses unsupported vintage and depth", {
  testthat::expect_error(
    whep::read_level_country_grid(
      support = .polity_grid_fixture(),
      level = 1L
    ),
    class = "whep_polity_grid_mode"
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      support = .polity_grid_fixture(),
      grid_vintage = "snapshot_2015"
    ),
    class = "whep_polity_grid_mode"
  )
})

testthat::test_that("native reader rejects overlap roles and partial epochs", {
  support <- dplyr::mutate(.polity_grid_fixture(), support_role = "overlap")
  testthat::expect_error(
    whep::read_level_country_grid(support = support),
    class = "whep_polity_grid_role"
  )
  support <- .polity_grid_fixture()
  support$start_year[2] <- 1920L
  testthat::expect_error(
    whep::read_level_country_grid(support = support),
    class = "whep_level0_overlapping_epochs"
  )
})

testthat::test_that("native default reader is injectable and empty data refuse", {
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) {
      dplyr::mutate(
        .polity_grid_fixture(),
        partition_method = "explicit_reporting_inventory",
        domain_land_area_ha = 100
      )
    },
    .package = "whep"
  )
  grid <- whep::read_level_country_grid()
  testthat::expect_equal(nrow(grid), 3L)
  testthat::expect_error(
    whep::read_level_country_grid(support = .polity_grid_fixture()[0, ]),
    class = "whep_polity_grid_area"
  )
})

testthat::test_that("native grid feeds crop allocation without numeric codes", {
  grid <- whep::read_level_country_grid(support = .polity_grid_fixture())
  targets <- tibble::tribble(
    ~year, ~polity_code, ~item_prod_code, ~harvested_area_ha,
    1949L, "AAA-1900-1950", 15L, 20,
    1949L, "BBB-1900-1950", 15L, 40,
    1950L, "CCC-1950-2000", 15L, 60
  )
  pattern <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 0.25, 15L, 1
  )
  land <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 0.25, 1949L, 100,
    0.25, 0.25, 1950L, 100
  )
  result <- whep::build_gridded_landuse(targets, pattern, land, grid)
  testthat::expect_false("area_code" %in% names(result))
  totals <- result |>
    dplyr::summarise(
      allocated = sum(rainfed_ha + irrigated_ha),
      .by = c("polity_code", "year")
    ) |>
    dplyr::left_join(targets, by = c("polity_code", "year"))
  testthat::expect_equal(nrow(totals), nrow(targets))
  testthat::expect_setequal(totals$polity_code, targets$polity_code)
  testthat::expect_equal(totals$allocated, totals$harvested_area_ha)
})

testthat::test_that("native periods exclude even the last end year", {
  grid <- whep::read_level_country_grid(
    support = .polity_grid_fixture(),
    reference_year = 2000L
  )
  testthat::expect_equal(nrow(grid), 0L)
})

testthat::test_that("native mode validates arguments before dispatch", {
  testthat::expect_error(
    whep::read_level_country_grid(
      support = .polity_grid_fixture(),
      level = 0.5
    )
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      support = .polity_grid_fixture(),
      grid_vintage = c("year_aware", "invalid")
    )
  )
})

# --- Policy 12 & 13: active-set shares and containment conflict guard (#1310) -

.polity_umbrella_fixture <- function() {
  tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha, ~support_role,
    10.25, 51.25, "DEU-1949-1990",      1949L,     1990L,        100000,         90000,   "partition",
    10.25, 51.25, "F78-1949-1990",      1949L,     1990L,        100000,         60000,   "partition",
    10.25, 51.25, "F77-1949-1990",      1949L,     1990L,        100000,         30000,   "partition",
     8.25, 54.25, "DEU-1949-1990",      1949L,     1990L,        100000,         30000,   "partition",
     8.25, 54.25, "F78-1949-1990",      1949L,     1990L,        100000,         30000,   "partition",
    -4.25, 14.25, "MLI-1895-1958",      1895L,     1958L,        100000,         80000,   "partition",
    -4.25, 14.25, "AOF-1895-1958",      1895L,     1958L,        100000,         80000,   "partition",
     4.25, 50.75, "BLX-1850-1999",      1850L,     1999L,        100000,        100000,     "overlap",
     4.25, 50.75, "BEL-1831-2025",      1831L,     2025L,        100000,         70000,   "partition",
     4.25, 50.75, "LUX-1839-2025",      1839L,     2025L,        100000,         30000,   "partition"
  )
}

testthat::test_that("active_polities unhalves umbrellas and aggregates (#1310)", {
  sup <- .polity_umbrella_fixture()
  # FAOSTAT 1970: DEU-1949-1990 active, F77/F78 absent -> 1.000 in both
  # interior and coastal cells, plus BLX-1850-1999 active without BEL/LUX.
  grid_1970 <- whep::read_level_country_grid(
    support = sup,
    reference_year = 1970L,
    active_polities = c("DEU-1949-1990", "BLX-1850-1999")
  )
  deu <- dplyr::filter(grid_1970, .data$polity_code == "DEU-1949-1990")
  testthat::expect_equal(nrow(deu), 2L)
  testthat::expect_equal(deu$cell_area_frac, c(1, 1))
  blx <- dplyr::filter(grid_1970, .data$polity_code == "BLX-1850-1999")
  testthat::expect_equal(nrow(blx), 1L)
  testthat::expect_equal(blx$cell_area_frac, 1)

  # Historical 1950: MLI active without AOF -> 1.000 instead of 0.500.
  grid_1950 <- whep::read_level_country_grid(
    support = sup,
    reference_year = 1950L,
    active_polities = "MLI-1895-1958"
  )
  testthat::expect_identical(grid_1950$polity_code, "MLI-1895-1958")
  testthat::expect_equal(grid_1950$cell_area_frac, 1)
})

testthat::test_that("active_polities splits non-nested neighbor border slivers", {
  sliver <- tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    98.25, 24.25, "CHN-1950-2025",      1950L,     2025L,        100000,         60000,
    98.25, 24.25, "MMR-1885-2025",      1885L,     2025L,        100000,         45000
  )
  grid <- whep::read_level_country_grid(
    support = sliver,
    reference_year = 2015L,
    active_polities = c("CHN-1950-2025", "MMR-1885-2025")
  )
  testthat::expect_equal(
    grid$cell_area_frac,
    c(60000, 45000) / 105000,
    tolerance = 1e-12
  )
  testthat::expect_equal(sum(grid$cell_area_frac), 1, tolerance = 1e-12)
})

testthat::test_that("containment guard aborts on 1-hop and 2-hop overlaps", {
  # 1-hop direct containment (FRA-1919-2025 contains FRA-67-1919-2025)
  fra_sup <- tibble::tribble(
    ~lon,  ~lat, ~polity_code,      ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    7.75, 48.75, "FRA-1919-2025",         1919L,     2025L,        100000,         50000,
    7.75, 48.75, "FRA-67-1919-2025",      1919L,     2025L,        100000,         50000
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      support = fra_sup,
      reference_year = 1970L,
      active_polities = c("FRA-1919-2025", "FRA-67-1919-2025")
    ),
    class = "whep_error_containment_overlap"
  )

  # 2-hop transitive containment (CHL-1902-2025 -> CHL-BINB-1976-2025 ->
  # CHL-BI-1976-2025), without the intermediate node in active_polities
  chl_sup <- tibble::tribble(
    ~lon,   ~lat, ~polity_code,       ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    -72.75, -36.75, "CHL-1902-2025",        1902L,     2025L,        100000,         50000,
    -72.75, -36.75, "CHL-BI-1976-2025",     1976L,     2025L,        100000,         50000
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      support = chl_sup,
      reference_year = 2000L,
      active_polities = c("CHL-1902-2025", "CHL-BI-1976-2025")
    ),
    class = "whep_error_containment_overlap"
  )

  # Disjoint epochs (swapped container before 1976, descendant from 1976) pass
  swapped <- tibble::tribble(
    ~lon,   ~lat, ~polity_code,       ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    -72.75, -36.75, "CHL-1902-2025",        1902L,     1976L,        100000,         50000,
    -72.75, -36.75, "CHL-BI-1976-2025",     1976L,     2025L,        100000,         50000
  )
  ok_grid <- whep::read_level_country_grid(
    support = swapped,
    active_polities = c("CHL-1902-2025", "CHL-BI-1976-2025")
  )
  testthat::expect_equal(ok_grid$cell_area_frac, c(1, 1))

  # Year-aware edge validity: BGD-1947-1971 inside PAK-1949-1971 in 1970, not 1971
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("PAK-1949-1971", "BGD-1947-1971"),
      year = 1970L
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      c("PAK-1949-1971", "BGD-1947-1971"),
      year = 1971L
    )
  )

  # Custom containment table (e.g. DEU-1949-1990 containing F78-1949-1990)
  deu_edge <- tibble::tibble(
    member_code = "F78-1949-1990",
    container_code = "DEU-1949-1990",
    start_year = 1949L,
    end_year = 1990L
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("DEU-1949-1990", "F78-1949-1990"),
      year = 1970L,
      containment = deu_edge
    ),
    class = "whep_error_containment_overlap"
  )
})

testthat::test_that("active_polities validates input and reads default support", {
  testthat::expect_error(
    whep::read_level_country_grid(
      support = .polity_grid_fixture(),
      active_polities = character()
    ),
    class = "whep_polity_grid_active"
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      support = .polity_grid_fixture(),
      active_polities = c("AAA-1900-1950", NA_character_)
    ),
    class = "whep_polity_grid_active"
  )
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) .polity_umbrella_fixture(),
    .package = "whep"
  )
  grid <- whep::read_level_country_grid(
    reference_year = 1970L,
    active_polities = "DEU-1949-1990"
  )
  testthat::expect_equal(nrow(grid), 2L)
  testthat::expect_equal(grid$cell_area_frac, c(1, 1))
})

testthat::test_that("shipped containment catches federations and MAR/ESH while MAR-XESH passes", {
  # Direct default whep::polity_containment (whep-polities@3c8f9007):
  # umbrella/federation and disputed-territory edges fire with no custom table.
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("DEU-1949-1990", "F78-1949-1990"),
      year = 1970L
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("MAR-1979-2025", "ESH-1975-2025"),
      year = 2000L
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("ISR-1979-2025", "PSE-1948-2025"),
      year = 2000L
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("AOF-1895-1960", "MLI-1944-1960"),
      year = 1950L
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("AUS-1800-1901", "NSW-1800-1901"),
      year = 1890L
    ),
    class = "whep_error_containment_overlap"
  )

  # MAR-XESH-1975-2025 (Morocco excluding Western Sahara) + ESH-1975-2025 are
  # disjoint siblings inside MAR-1979-2025 and pass with zero conflict.
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      c("MAR-XESH-1975-2025", "ESH-1975-2025"),
      year = 2000L
    )
  )

  # FAOSTAT Morocco (143) + Western Sahara (205) resolve cleanly with no clash.
  fao_mar <- whep::add_polity_code(
    tibble::tibble(
      area_code = c(143L, 143L, 205L),
      year = c(1970L, 2000L, 2000L)
    )
  )
  testthat::expect_identical(
    fao_mar$polity_code,
    c("MAR-1958-1975", "MAR-XESH-1975-2025", "ESH-1975-2025")
  )
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      fao_mar$polity_code[fao_mar$year == 2000L],
      year = 2000L
    )
  )
})

testthat::test_that("polity grid preserves caller data.table and restricted access", {
  sup <- .polity_grid_fixture()
  ref <- whep:::.polity_grid_year_aware(sup)

  sup_dt <- data.table::as.data.table(sup)
  snap <- serialize(sup_dt, NULL)
  out_dt <- whep:::.polity_grid_year_aware(sup_dt)
  testthat::expect_identical(serialize(sup_dt, NULL), snap)
  testthat::expect_identical(out_dt, ref)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  sup_res <- whep::whep_carry_access(
    dplyr::mutate(sup, data_access = "restricted")
  )
  out_res <- whep:::.polity_grid_year_aware(sup_res)
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
  testthat::expect_s3_class(out_res, "whep_restricted_tbl")

  out_empty <- whep:::.polity_grid_year_aware(sup_res, reference_year = 2000L)
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")
})

testthat::test_that("polity grid validates domain_land_area_ha and zero cells", {
  sup <- dplyr::mutate(.polity_grid_fixture(), domain_land_area_ha = 200)
  out <- whep:::.polity_grid_year_aware(sup)
  testthat::expect_equal(out$cell_area_frac, c(30, 70, 100) / 200)

  # Inconsistent domain_land_area_ha within one cell aborts
  bad_inconsistent <- sup
  bad_inconsistent$domain_land_area_ha[1L] <- 150
  testthat::expect_error(
    whep:::.polity_grid_year_aware(bad_inconsistent),
    class = "whep_reporting_denominator"
  )

  # Claimed land exceeding domain_land_area_ha aborts
  bad_small <- dplyr::mutate(.polity_grid_fixture(), domain_land_area_ha = 50)
  testthat::expect_error(
    whep:::.polity_grid_year_aware(bad_small),
    class = "whep_reporting_denominator"
  )

  # Overclaim still fires before invalid domain_land_area_ha
  bad_both <- dplyr::mutate(
    .polity_grid_fixture(),
    land_area_ha = c(60, 70, 100),
    domain_land_area_ha = "bad"
  )
  testthat::expect_error(
    whep:::.polity_grid_year_aware(bad_both),
    class = "whep_polity_grid_overclaim"
  )

  # Cell with zero land_area_ha is filtered out cleanly
  zero_sup <- dplyr::mutate(.polity_grid_fixture(), land_area_ha = 0)
  zero_out <- whep:::.polity_grid_year_aware(zero_sup)
  testthat::expect_equal(nrow(zero_out), 0L)
})

testthat::test_that("polity grid conserves shares across multi-cell epochs, half-open bounds, and idempotency", {
  sup <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 0.25, "AAA-1900-1950",       1900L,     1950L,           100,            25,
    0.25, 0.25, "BBB-1900-1950",       1900L,     1950L,           100,            75,
    0.25, 0.25, "CCC-1950-1951",       1950L,     1951L,           100,            60,
    0.25, 0.25, "DDD-1950-1951",       1950L,     1951L,           100,             0,
    1.25, 1.25, "EEE-1900-1950",       1900L,     1950L,           200,             0,
    2.25, 2.25, "FFF-1900-1950",       1900L,     1950L,           200,           120
  )

  # Partial-zero cells drop cell (1.25,1.25) while keeping zero-land sibling DDD
  grid <- whep:::.polity_grid_year_aware(sup)
  testthat::expect_identical(nrow(grid), 5L)
  testthat::expect_false("EEE-1900-1950" %in% grid$polity_code)
  testthat::expect_true("DDD-1950-1951" %in% grid$polity_code)
  testthat::expect_equal(
    grid$cell_area_frac[grid$polity_code == "DDD-1950-1951"],
    0
  )
  testthat::expect_equal(
    grid$cell_area_frac[grid$polity_code == "CCC-1950-1951"],
    1
  )
  grp_sums <- grid |>
    dplyr::summarise(
      tot = sum(.data$cell_area_frac),
      .by = c("lon", "lat", "start_year", "end_year")
    )
  testthat::expect_equal(
    grp_sums$tot,
    rep(1, nrow(grp_sums)),
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    grid$cell_area_frac >= 0 & grid$cell_area_frac <= 1
  ))

  # Idempotency: re-running .polity_grid_year_aware() on its output is identical
  grid_again <- whep:::.polity_grid_year_aware(grid)
  testthat::expect_identical(grid_again, grid)

  # Half-open [start_year, end_year) exact boundary sweep on single-year epoch
  one_yr <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 0.25, "ONE-2000-2001",       2000L,     2001L,           100,            80
  )
  testthat::expect_identical(
    nrow(whep::read_level_country_grid(
      support = one_yr,
      reference_year = 1999L
    )),
    0L
  )
  g_2000 <- whep::read_level_country_grid(
    support = one_yr,
    reference_year = 2000L
  )
  testthat::expect_identical(nrow(g_2000), 1L)
  testthat::expect_equal(g_2000$cell_area_frac, 1)
  testthat::expect_identical(
    nrow(whep::read_level_country_grid(
      support = one_yr,
      reference_year = 2001L
    )),
    0L
  )

  # With domain_land_area_ha: sum(cell_area_frac) == sum(land) / domain <= 1,
  # and a cell with domain_land_area_ha == 0 & land == 0 drops without NaN
  sup_dom <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha, ~domain_land_area_ha,
    0.25, 0.25, "AAA",              2000L,     2010L,           100,             0,                    0,
    1.25, 1.25, "BBB",              2000L,     2010L,           100,            30,                   80,
    1.25, 1.25, "CCC",              2000L,     2010L,           100,            40,                   80
  )
  g_dom <- whep:::.polity_grid_year_aware(sup_dom)
  testthat::expect_identical(nrow(g_dom), 2L)
  testthat::expect_equal(
    g_dom$cell_area_frac,
    c(30, 40) / 80,
    tolerance = 1e-12
  )
  testthat::expect_lte(sum(g_dom$cell_area_frac), 1)
  testthat::expect_false(any(is.nan(g_dom$cell_area_frac)))

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      grid,
      c(
        "lon",
        "lat",
        "polity_code",
        "start_year",
        "end_year",
        "cell_area_ha",
        "land_area_ha",
        "cell_area_frac"
      )
    )
    pointblank::expect_col_vals_between(grid, "cell_area_frac", 0, 1)
    pointblank::expect_col_vals_not_null(grid, "polity_code")
  }
})

testthat::test_that("default reader provenance gates, mode guards, and input validators abort cleanly", {
  # Mocked default reader refuses missing domain_land_area_ha, NA or wrong method
  base_sup <- .polity_grid_fixture()
  for (bad_sup in list(
    dplyr::mutate(base_sup, partition_method = "explicit_reporting_inventory"),
    dplyr::mutate(
      base_sup,
      partition_method = c(
        "explicit_reporting_inventory",
        NA_character_,
        "explicit_reporting_inventory"
      ),
      domain_land_area_ha = 100
    ),
    dplyr::mutate(
      base_sup,
      partition_method = "legacy_source_code",
      domain_land_area_ha = 100
    )
  )) {
    testthat::local_mocked_bindings(
      read_polycell_support = function(...) bad_sup,
      .package = "whep"
    )
    testthat::expect_error(
      whep::read_level_country_grid(geographic_key = "polity"),
      class = "whep_reporting_uncertified"
    )
  }

  # .read_polity_grid mode guards reject non-NULL containment and containers
  testthat::expect_error(
    whep:::.read_polity_grid(
      base_sup,
      reference_year = NULL,
      options = list(
        level = 0L,
        vintage = "year_aware",
        containment = tibble::tibble(),
        containers = NULL,
        active_polities = NULL
      )
    ),
    class = "whep_polity_grid_mode"
  )
  testthat::expect_error(
    whep:::.read_polity_grid(
      base_sup,
      reference_year = NULL,
      options = list(
        level = 0L,
        vintage = "year_aware",
        containment = NULL,
        containers = "AAA-1900-1950",
        active_polities = NULL
      )
    ),
    class = "whep_polity_grid_mode"
  )

  # Missing required columns
  req_cols <- c(
    "lon",
    "lat",
    "polity_code",
    "start_year",
    "end_year",
    "cell_area_ha",
    "land_area_ha"
  )
  for (col in req_cols) {
    testthat::expect_error(
      whep:::.polity_grid_year_aware(dplyr::select(
        base_sup,
        -dplyr::all_of(col)
      ))
    )
  }

  # Invalid polity_code (non-character, blank, whitespace)
  for (bad_id in list(c(1L, 2L, 3L), c("", "B", "C"), c("   ", "B", "C"))) {
    s <- base_sup
    s$polity_code <- bad_id
    testthat::expect_error(
      whep:::.polity_grid_year_aware(s),
      class = "whep_polity_grid_identity"
    )
  }

  # Invalid numeric / interval values -> whep_polity_grid_area
  bad_cases <- list(
    dplyr::mutate(base_sup, lon = c(NaN, 0.25, 0.25)),
    dplyr::mutate(base_sup, lat = c(Inf, 0.25, 0.25)),
    dplyr::mutate(base_sup, cell_area_ha = c(0, 100, 100)),
    dplyr::mutate(base_sup, cell_area_ha = c(-10, 100, 100)),
    dplyr::mutate(base_sup, land_area_ha = c(-1, 70, 100)),
    dplyr::mutate(base_sup, land_area_ha = c(Inf, 70, 100)),
    dplyr::mutate(base_sup, start_year = c(1950L, 1900L, 1950L)),
    dplyr::mutate(base_sup, start_year = c(1960L, 1900L, 1950L))
  )
  for (bc in bad_cases) {
    testthat::expect_error(
      whep:::.polity_grid_year_aware(bc),
      class = "whep_polity_grid_area"
    )
  }

  # Inconsistent cell_area_ha inside one cell aborts even with active_polities
  bad_cell <- base_sup
  bad_cell$cell_area_ha[[1L]] <- 120
  testthat::expect_error(
    whep:::.polity_grid_year_aware(bad_cell),
    class = "whep_polity_grid_overclaim"
  )
  testthat::expect_error(
    whep:::.polity_grid_year_aware(
      bad_cell,
      active_polities = c("AAA-1900-1950", "BBB-1900-1950")
    ),
    class = "whep_polity_grid_overclaim"
  )

  # Invalid domain_land_area_ha values -> whep_reporting_denominator
  for (bad_dom in list(NA_real_, Inf, -5, "bad")) {
    sd <- base_sup
    sd$domain_land_area_ha <- bad_dom
    testthat::expect_error(
      whep:::.polity_grid_year_aware(sd),
      class = "whep_reporting_denominator"
    )
  }

  # Invalid support_role values abort even when active_polities is supplied
  for (bad_role in list(NA_character_, "bogus")) {
    sr <- dplyr::mutate(base_sup, support_role = bad_role)
    testthat::expect_error(
      whep:::.polity_grid_year_aware(sr, active_polities = "AAA-1900-1950"),
      class = "whep_polity_grid_role"
    )
  }

  # Invalid active_polities -> whep_polity_grid_active; duplicates deduplicate
  for (bad_act in list(123L, "", "   ", c("AAA-1900-1950", ""))) {
    testthat::expect_error(
      whep:::.polity_grid_year_aware(base_sup, active_polities = bad_act),
      class = "whep_polity_grid_active"
    )
  }
  dup_act <- whep:::.polity_grid_year_aware(
    base_sup,
    active_polities = c("AAA-1900-1950", "AAA-1900-1950")
  )
  testthat::expect_identical(dup_act$polity_code, "AAA-1900-1950")
  testthat::expect_equal(dup_act$cell_area_frac, 1)
})

testthat::test_that("empty active matches, zero-land output, and dt inputs preserve restricted access", {
  sup_r <- whep::whep_carry_access(
    .polity_grid_fixture(),
    tibble::tibble(data_access = "restricted")
  )
  # Attribute-only (no data_access column)
  testthat::expect_false("data_access" %in% names(sup_r))

  # Unmatched active_polities with and without reference_year keep restricted class
  empty_null <- whep:::.polity_grid_year_aware(
    sup_r,
    active_polities = "NO-SUCH-POLITY"
  )
  empty_yr <- whep:::.polity_grid_year_aware(
    sup_r,
    active_polities = "NO-SUCH-POLITY",
    reference_year = 1940L
  )
  for (emp in list(empty_null, empty_yr)) {
    testthat::expect_identical(nrow(emp), 0L)
    testthat::expect_s3_class(emp, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(emp), "restricted")
  }

  # All-zero land output also preserves restricted provenance
  zero_r <- whep::whep_carry_access(
    dplyr::mutate(.polity_grid_fixture(), land_area_ha = 0),
    tibble::tibble(data_access = "restricted")
  )
  out_zr <- whep:::.polity_grid_year_aware(zero_r)
  testthat::expect_identical(nrow(out_zr), 0L)
  testthat::expect_s3_class(out_zr, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_zr), "restricted")

  # data.table with domain_land_area_ha + active_polities + reference_year
  dt_sup <- data.table::as.data.table(
    dplyr::mutate(.polity_grid_fixture(), domain_land_area_ha = 200)
  )
  snap_dt <- serialize(dt_sup, NULL)
  out_dt <- whep::read_level_country_grid(
    support = dt_sup,
    reference_year = 1940L,
    active_polities = c("AAA-1900-1950", "BBB-1900-1950")
  )
  testthat::expect_identical(serialize(dt_sup, NULL), snap_dt)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_equal(out_dt$cell_area_frac, c(30, 70) / 200)
})

testthat::test_that("containment graph, temporal edges, and active-support filters uphold invariants", {
  # .clean_containment_edges handles invalid, empty, all-NA, partial-NA, undated
  testthat::expect_null(whep:::.clean_containment_edges(list()))
  testthat::expect_null(whep:::.clean_containment_edges(tibble::tibble()))
  testthat::expect_null(whep:::.clean_containment_edges(tibble::tibble(
    member_code = NA_character_,
    container_code = "A"
  )))
  undated <- tibble::tribble(
    ~container_code, ~member_code,
    "A",             "B",
    NA_character_,   "C"
  )
  cleaned <- whep:::.clean_containment_edges(undated)
  testthat::expect_identical(cleaned$container_code, "A")
  testthat::expect_identical(cleaned$member_code, "B")
  testthat::expect_null(cleaned$start_year)

  # Undated containment table fires regardless of year; <2 unique codes pass
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      c("A", "A", NA_character_),
      containment = undated
    )
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("A", "B"),
      year = 2020L,
      containment = undated
    ),
    class = "whep_error_containment_overlap"
  )

  # Exact half-open edge bounds [1950, 1980)
  edge_yr <- tibble::tibble(
    container_code = "P",
    member_code = "C",
    start_year = 1950L,
    end_year = 1980L
  )
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      c("P", "C"),
      year = 1949L,
      containment = edge_yr
    )
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("P", "C"),
      year = 1950L,
      containment = edge_yr
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("P", "C"),
      year = 1979L,
      containment = edge_yr
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      c("P", "C"),
      year = 1980L,
      containment = edge_yr
    )
  )

  # Cycles terminate cleanly, self-edges do not false-positive, diamonds dedupe
  cyc_edges <- tibble::tribble(
    ~container_code, ~member_code, ~start_year, ~end_year,
    "A",             "B",                1900L,     2000L,
    "B",             "A",                1900L,     2000L,
    "S",             "S",                1900L,     2000L
  )
  err_cyc <- tryCatch(
    whep:::.assert_no_containment_overlap(
      c("A", "B"),
      year = 1950L,
      containment = cyc_edges
    ),
    whep_error_containment_overlap = identity
  )
  testthat::expect_s3_class(err_cyc, "whep_error_containment_overlap")
  testthat::expect_identical(nrow(err_cyc$overlaps), 2L)
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      c("S", "X"),
      year = 1950L,
      containment = cyc_edges
    )
  )

  diam_edges <- tibble::tribble(
    ~container_code, ~member_code, ~start_year, ~end_year,
    "TOP",           "L",                1900L,     2000L,
    "TOP",           "R",                1900L,     2000L,
    "L",             "BOT",              1900L,     2000L,
    "R",             "BOT",              1900L,     2000L
  )
  err_diam <- tryCatch(
    whep:::.assert_no_containment_overlap(
      c("TOP", "BOT"),
      year = 1950L,
      containment = diam_edges
    ),
    whep_error_containment_overlap = identity
  )
  testthat::expect_identical(nrow(err_diam$overlaps), 1L)
  testthat::expect_identical(err_diam$overlaps$container_code, "TOP")
  testthat::expect_identical(err_diam$overlaps$member_code, "BOT")

  # >10 overlapping pairs retains all 12 in err$overlaps while truncating display
  many_edges <- tibble::tibble(
    container_code = rep("ROOT", 12L),
    member_code = sprintf("M%02d", seq_len(12L)),
    start_year = 1900L,
    end_year = 2000L
  )
  err_12 <- tryCatch(
    whep:::.assert_no_containment_overlap(
      c("ROOT", many_edges$member_code),
      year = 1950L,
      containment = many_edges
    ),
    whep_error_containment_overlap = identity
  )
  testthat::expect_identical(nrow(err_12$overlaps), 12L)

  # .assert_support_containment: empty, missing col, year-keyed, undated, mid-span
  testthat::expect_no_error(
    whep:::.assert_support_containment(
      tibble::tibble(polity_code = character()),
      containment = edge_yr
    )
  )
  testthat::expect_no_error(
    whep:::.assert_support_containment(
      tibble::tibble(x = 1L),
      containment = edge_yr
    )
  )
  sup_by_yr_ok <- tibble::tribble(
    ~polity_code, ~year,
    "P",          1949L,
    "C",          1949L,
    "P",          1950L,
    "C",          1980L
  )
  testthat::expect_no_error(
    whep:::.assert_support_containment(sup_by_yr_ok, containment = edge_yr)
  )
  sup_by_yr_bad <- dplyr::bind_rows(
    sup_by_yr_ok,
    tibble::tibble(polity_code = "C", year = 1950L)
  )
  testthat::expect_error(
    whep:::.assert_support_containment(sup_by_yr_bad, containment = edge_yr),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_error(
    whep:::.assert_support_containment(
      tibble::tibble(polity_code = c("A", "B")),
      containment = undated
    ),
    class = "whep_error_containment_overlap"
  )
  # Mid-span edge start (edge starts at 1950 inside support span [1900, 2000))
  sup_span <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "P",                1900L,     2000L,
    "C",                1900L,     2000L
  )
  testthat::expect_error(
    whep:::.assert_support_containment(sup_span, containment = edge_yr),
    class = "whep_error_containment_overlap"
  )

  # .filter_active_support: NULL passthrough and multi-year vector check
  testthat::expect_identical(
    whep:::.filter_active_support(
      sup_span,
      active_polities = NULL,
      containment = edge_yr
    ),
    sup_span
  )
  testthat::expect_error(
    whep:::.filter_active_support(
      sup_span,
      active_polities = c("P", "C"),
      year = c(1949L, 1950L),
      containment = edge_yr
    ),
    class = "whep_error_containment_overlap"
  )
  no_pcol <- tibble::tibble(x = seq_len(2L))
  testthat::expect_identical(
    whep:::.filter_active_support(
      no_pcol,
      active_polities = c("P", "C"),
      year = 1949L,
      containment = edge_yr
    ),
    no_pcol
  )
})

testthat::test_that("PG-1: .assert_no_containment_overlap handles NA bounds cleanly", {
  c_na_start <- tibble::tibble(
    member_code = "B",
    container_code = "A",
    start_year = NA_integer_,
    end_year = 2000L
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("A", "B"),
      year = 1950L,
      containment = c_na_start
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      c("A", "B"),
      year = 2000L,
      containment = c_na_start
    )
  )

  c_na_end <- tibble::tibble(
    member_code = "B",
    container_code = "A",
    start_year = 1950L,
    end_year = NA_integer_
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("A", "B"),
      year = 1950L,
      containment = c_na_end
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      c("A", "B"),
      year = 1949L,
      containment = c_na_end
    )
  )

  c_na_both <- tibble::tibble(
    member_code = "B",
    container_code = "A",
    start_year = NA_integer_,
    end_year = NA_integer_
  )
  testthat::expect_error(
    whep:::.assert_no_containment_overlap(
      c("A", "B"),
      year = 1950L,
      containment = c_na_both
    ),
    class = "whep_error_containment_overlap"
  )

  c_mix <- tibble::tribble(
    ~container_code, ~member_code, ~start_year, ~end_year,
    "X",             "Y",          1900L,       2000L,
    "A",             "B",          NA_integer_, 1940L
  )
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      c("A", "B"),
      year = 1950L,
      containment = c_mix
    )
  )
})

testthat::test_that("PG-2: reference_year and year arguments validate finite whole int32", {
  sup <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    10.25, 51.25, "DEU-1949-1990", 1949L,       1990L,     100,           60,
    10.25, 51.25, "F78-1949-1990", 1949L,       1990L,     100,           40
  )
  edges <- tibble::tibble(
    container_code = "P",
    member_code = "C",
    start_year = 1900L,
    end_year = 2000L
  )
  bad_scalars <- list(
    NA_integer_,
    NA_real_,
    c(1940L, 1945L),
    integer(0L),
    Inf,
    -Inf,
    NaN,
    1940.5,
    1e12,
    "1940"
  )

  for (bad_yr in bad_scalars) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::read_level_country_grid(
          support = sup,
          reference_year = bad_yr,
          active_polities = c("DEU-1949-1990", "F78-1949-1990")
        ),
        class = "whep_polity_grid_year"
      )
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::read_level_country_grid(
          support = sup,
          reference_year = bad_yr
        ),
        class = "whep_polity_grid_year"
      )
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep:::.assert_no_containment_overlap(
          c("P", "C"),
          year = bad_yr,
          containment = edges
        ),
        class = "whep_polity_grid_year"
      )
    )
  }

  bad_vecs <- list(
    NA_integer_,
    c(1950L, NA_integer_),
    integer(0L),
    Inf,
    1950.5,
    1e12
  )
  for (bad_v in bad_vecs) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep:::.filter_active_support(
          sup,
          active_polities = c("P", "C"),
          year = bad_v,
          containment = edges
        ),
        class = "whep_polity_grid_year"
      )
    )
  }
})

testthat::test_that("PG-3: .assert_support_containment catches 3+-hop delayed transitive edges", {
  edges_3hop <- tibble::tribble(
    ~container_code, ~member_code, ~start_year, ~end_year,
    "A",             "B",          1900L,       2000L,
    "B",             "C",          1950L,       2000L,
    "C",             "D",          1900L,       2000L
  )
  sup_ad <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 0.25, "A",          1900L,       2000L,     100,           50,
    0.25, 0.25, "D",          1900L,       2000L,     100,           50
  )
  testthat::expect_error(
    whep:::.assert_support_containment(
      sup_ad,
      year = NULL,
      containment = edges_3hop
    ),
    class = "whep_error_containment_overlap"
  )

  # Non-overlapping intermediate edge outside support window still passes
  edges_disj <- tibble::tribble(
    ~container_code, ~member_code, ~start_year, ~end_year,
    "A",             "B",          1900L,       2000L,
    "B",             "C",          2000L,       2020L,
    "C",             "D",          1900L,       2000L
  )
  testthat::expect_no_error(
    whep:::.assert_support_containment(
      sup_ad,
      year = NULL,
      containment = edges_disj
    )
  )
})

testthat::test_that("PG-4: .polity_grid_year_aware aborts on duplicate polity under reference_year", {
  sup_dup <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 0.25, "AAA",        1900L,       1980L,     100,           30,
    0.25, 0.25, "AAA",        1950L,       2000L,     100,           30
  )
  testthat::expect_error(
    whep::read_level_country_grid(support = sup_dup, reference_year = 1970L),
    class = "whep_polity_grid_duplicate"
  )

  # Non-overlapping slice year and distinct polities with staggered epochs pass
  ok_early <- whep::read_level_country_grid(
    support = sup_dup,
    reference_year = 1920L
  )
  testthat::expect_identical(nrow(ok_early), 1L)
  testthat::expect_equal(ok_early$cell_area_frac, 1)

  sup_distinct <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 0.25, "AAA",        1900L,       1980L,     100,           30,
    0.25, 0.25, "BBB",        1950L,       2000L,     100,           70
  )
  ok_dist <- whep::read_level_country_grid(
    support = sup_distinct,
    reference_year = 1970L
  )
  testthat::expect_identical(nrow(ok_dist), 2L)
  testthat::expect_equal(ok_dist$cell_area_frac, c(0.3, 0.7))
})

testthat::test_that("PG-5: .assert_support_containment handles all-NA spans with zero warnings", {
  sup_na <- tibble::tibble(
    polity_code = c("A", "B"),
    start_year = c(NA_integer_, NA_integer_),
    end_year = c(NA_integer_, NA_integer_)
  )
  edges_rel <- tibble::tibble(
    container_code = "A",
    member_code = "B",
    start_year = 1950L,
    end_year = 2000L
  )
  edges_unrel <- tibble::tibble(
    container_code = "A",
    member_code = "Z",
    start_year = 1950L,
    end_year = 2000L
  )
  edges_open <- tibble::tibble(
    container_code = "A",
    member_code = "B",
    start_year = NA_integer_,
    end_year = NA_integer_
  )

  testthat::expect_no_warning(
    testthat::expect_no_error(
      whep:::.assert_support_containment(sup_na, containment = edges_unrel)
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.assert_support_containment(sup_na, containment = edges_rel),
      class = "whep_error_containment_overlap"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.assert_support_containment(sup_na, containment = edges_open),
      class = "whep_error_containment_overlap"
    )
  )
})
