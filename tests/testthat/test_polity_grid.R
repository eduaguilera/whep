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
