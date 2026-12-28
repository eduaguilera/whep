# Two cells, two polities, one handover. Cell A is held by OLD (years 1-2),
# and NEW holds cells A and B (years 3-4). Cropland grows 10% a year in A and
# is flat in B.
.two_cell_polity_areas <- function() {
  tibble::tribble(
    ~year, ~polity_code,
    1L, "OLD",
    2L, "OLD",
    3L, "NEW",
    4L, "NEW"
  ) |>
    data.table::as.data.table()
}

.two_cell_cover <- function() {
  tibble::tribble(
    ~polity_code, ~lon, ~lat, ~frac,
    "OLD", 0.25, 0.25, 1,
    "NEW", 0.25, 0.25, 1,
    "NEW", 0.75, 0.25, 1
  ) |>
    data.table::as.data.table()
}

# The same two cells in the polycell grain: one row per cell x polity x
# validity interval. Two things are deliberate. `NEW` holds cell A over two
# successive intervals carrying the SAME geometry, which is what reducing the
# support to one weight per cell has to survive. And `land_area_ha` is NOT equal
# to `polity_area_ha` anywhere -- cell B is 60% inland water and `OLD`'s share
# of cell A is entirely water, the cap that whep#800 measured on 1,502 real
# polycells -- so a test of which column is the weight cannot pass vacuously.
.two_cell_support <- function() {
  tibble::tribble(
    ~polity_code, ~cell_id, ~lon, ~lat, ~start_year, ~end_year, ~polity_area_ha, ~land_area_ha, ~inland_water_ha, ~ice_area_ha,
    "OLD",        1L,       0.25, 0.25, 1L,          3L,        100,             0,             100,              0,
    "NEW",        1L,       0.25, 0.25, 3L,          5L,        100,             70,            30,               0,
    "NEW",        1L,       0.25, 0.25, 5L,          9L,        100,             70,            30,               0,
    "NEW",        2L,       0.75, 0.25, 3L,          9L,        100,             40,            60,               0
  )
}

.two_cell_areas <- function() {
  tidyr::expand_grid(
    year = 1:4,
    lon = c(0.25, 0.75),
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(
      lat = 0.25,
      area_ha = dplyr::if_else(
        .data$lon == 0.25,
        1e6 * 1.1^(.data$year - 1L),
        5e5
      )
    ) |>
    data.table::as.data.table()
}

.two_cell_land <- function(boundary_step) {
  build_historical_land_areas(
    years = 1:4,
    boundary_step = boundary_step,
    data = list(
      polity_areas = .two_cell_polity_areas(),
      cover = .two_cell_cover(),
      cell_areas = .two_cell_areas()
    )
  )
}

test_that("each year is measured inside that year's own polygon", {
  plain <- .two_cell_land("level_step")
  expect_false("area_code" %in% names(plain))
  # Years 1-2 see cell A only (1.0, 1.1 Mha); years 3-4 see both
  # (1.21 + 0.5, 1.331 + 0.5).
  expect_equal(plain$Cropland, c(1, 1.1, 1.71, 1.831), tolerance = 1e-9)
  expect_equal(plain$polity_code, c("OLD", "OLD", "NEW", "NEW"))
})

test_that("the boundary rule keeps growth inside one polygon", {
  # Polity OLD spans years 1-4 on cell A; neighbour NEW overlaps cell A starting
  # in year 3, halving OLD's cell share. Relinking re-measures year 2 under
  # year 3's partition so the overlap step is removed.
  pols <- tibble::tribble(
    ~year, ~polity_code,
    1L, "OLD",
    2L, "OLD",
    3L, "OLD",
    3L, "NEW",
    4L, "OLD",
    4L, "NEW"
  ) |>
    data.table::as.data.table()

  plain <- build_historical_land_areas(
    years = 1:4,
    boundary_step = "level_step",
    data = list(
      polity_areas = pols,
      cover = .two_cell_cover(),
      cell_areas = .two_cell_areas()
    )
  )
  relinked <- build_historical_land_areas(
    years = 1:4,
    boundary_step = "relink",
    data = list(
      polity_areas = pols,
      cover = .two_cell_cover(),
      cell_areas = .two_cell_areas()
    )
  )

  expect_false("area_code" %in% names(relinked))
  old_plain <- dplyr::filter(plain, .data$polity_code == "OLD")
  old_relink <- dplyr::filter(relinked, .data$polity_code == "OLD")
  expect_equal(
    old_plain$Cropland,
    c(1, 1.1, 1.21 / 2, 1.331 / 2),
    tolerance = 1e-9
  )
  # Year 2 re-measured under year 3's partition is 1.1 / 2; ratio is 1.1.
  expect_equal(
    dplyr::last(old_relink$Cropland),
    dplyr::last(old_plain$Cropland)
  )
  expect_equal(
    old_relink$Cropland,
    c(1, 1.1, 1.21, 1.331) / 2,
    tolerance = 1e-9
  )
})

test_that("a cell's land is shared between the polygons that cover it", {
  # Both polities cover cell A in year 3; each gets half of it.
  shared <- whep:::.land_in_polygons(
    .two_cell_areas()[year == 3L, .(lon, lat, land_use, area_ha)],
    data.table::data.table(polity_code = c("OLD", "NEW")),
    .two_cell_cover()
  )
  expect_false("area_code" %in% names(shared))
  expect_equal(
    shared[polity_code == "NEW" & land_use == "cropland"]$land_mha,
    1.21 / 2 + 0.5,
    tolerance = 1e-9
  )
  expect_equal(
    shared[polity_code == "OLD" & land_use == "cropland"]$land_mha,
    1.21 / 2,
    tolerance = 1e-9
  )
})

test_that("an unmeasurable year cuts off only the years before it", {
  # A polity can lose one year in the middle of its chain. Accumulating the
  # chain from the front would make that one hole NA the whole series;
  # accumulating from the end stops it at the break.
  measured <- data.table::data.table(
    polity_code = "OLD",
    land_use = "cropland",
    year = 1:4,
    land_now = c(1, NA, 3, 4),
    land_next = c(1, NA, 3, 4)
  )
  linked <- whep:::.chain_link_land(measured, "relink")
  expect_false("area_code" %in% names(linked))
  expect_equal(linked$Cropland, c(NA, NA, 3, 4))
})

test_that("out-of-span and unmapped polity rows are dropped", {
  resolved <- tibble::tribble(
    ~year, ~polity_code, ~mapping_status,
    1L, "OWN", "matched",
    1L, "LATER", "out_of_span",
    1L, "NONE", "unmapped"
  ) |>
    data.table::as.data.table()
  kept <- whep:::.keep_measurable_polities(resolved)
  expect_false("area_code" %in% names(kept))
  expect_equal(kept$polity_code, "OWN")
})

test_that("a polity with no polycell is named, not silently dropped", {
  expect_warning(
    whep:::.warn_land_without_polycell(
      data.table::data.table(year = 1L, polity_code = "GONE"),
      data.table::data.table(polity_code = "OTHER", lon = 0, lat = 0, frac = 1)
    ),
    "GONE"
  )
})

test_that("the cell cover is read off the polycell support", {
  cover <- whep:::.polity_cell_cover(c("OLD", "NEW"), .two_cell_support()) |>
    tibble::as_tibble()
  expect_equal(names(cover), c("polity_code", "lon", "lat", "frac"))
  # Three (polity, cell) pairs out of four support rows: `NEW` holds cell A
  # over two intervals of identical geometry, and reducing them with anything
  # additive would give it 200 ha there -- doubling its weight against `OLD`
  # in the very cell the two of them share.
  expect_equal(nrow(cover), 3L)
  expect_equal(
    cover |>
      dplyr::filter(.data$polity_code == "NEW", .data$lon == 0.25) |>
      dplyr::pull(.data$frac),
    100
  )
  # The weight is the polity's whole TERRITORY in the cell, not its land: the
  # fixture's land is 0 / 70 / 40 against 100 everywhere, so weighting by
  # `land_area_ha` would read 110 here and would erase `OLD` from the cell it
  # shares with `NEW` -- which is the failure whep#800 measured on 1,502 real
  # polycells whose territory the inland-water cap consumes entirely.
  expect_equal(sum(cover$frac), 300)
  expect_true(all(cover$frac == 100))
})

test_that("a support carrying none of the requested polities aborts", {
  expect_error(
    whep:::.polity_cell_cover("ABSENT", .two_cell_support()),
    "polycell support"
  )
})

test_that("the series can be built straight from a polycell support", {
  # The reader path, with the support injected instead of read: no pin, no
  # network, and the same answer as the pre-reduced `cover` fixture gives.
  from_support <- whep::build_historical_land_areas(
    years = 1:4,
    boundary_step = "level_step",
    data = list(
      polity_areas = .two_cell_polity_areas(),
      support = .two_cell_support(),
      cell_areas = .two_cell_areas()
    )
  )
  expect_equal(from_support$Cropland, c(1, 1.1, 1.71, 1.831), tolerance = 1e-9)
})

test_that("the example fixture has the seam's shape", {
  fixture <- build_historical_land_areas(example = TRUE)
  expect_true(tibble::is_tibble(fixture))
  expect_true(all(
    c(
      "year",
      "polity_code",
      "Cropland",
      "Pasture",
      "agriland"
    ) %in%
      names(fixture)
  ))
  expect_equal(fixture$agriland, fixture$Cropland + fixture$Pasture)
})

# whep#1034: the wide recode fills a class that has no rows with zero, so a
# series missing a whole class still has agriland equal to Cropland plus
# Pasture, exactly.
.two_cell_land_on <- function(cell_areas) {
  build_historical_land_areas(
    years = 1:4,
    boundary_step = "level_step",
    data = list(
      polity_areas = .two_cell_polity_areas(),
      cover = .two_cell_cover(),
      cell_areas = cell_areas
    )
  )
}

.two_cell_land_unguarded <- function(cell_areas) {
  testthat::with_mocked_bindings(
    .two_cell_land_on(cell_areas),
    .check_land_classes = function(measured) measured
  )
}

test_that("a series with no grassland class is refused", {
  crop_only <- .two_cell_areas()[land_use == "cropland"]
  unguarded <- .two_cell_land_unguarded(crop_only)
  expect_equal(unguarded$Pasture, rep(0, 4))
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      unguarded$agriland,
      unguarded$Cropland + unguarded$Pasture
    )),
    guard = .two_cell_land_on(crop_only),
    class = "whep_absent_label"
  )
})

test_that("a series with no cropland class is refused", {
  grass_only <- .two_cell_areas()[land_use == "grassland"]
  unguarded <- .two_cell_land_unguarded(grass_only)
  expect_equal(unguarded$Cropland, rep(0, 4))
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      unguarded$agriland,
      unguarded$Cropland + unguarded$Pasture
    )),
    guard = .two_cell_land_on(grass_only),
    class = "whep_absent_label"
  )
})

test_that("an unknown boundary rule aborts", {
  expect_error(
    build_historical_land_areas(years = 1:2, boundary_step = "nonsense"),
    class = "rlang_error"
  )
})

test_that("data$polity_areas without polity_code aborts loudly", {
  expect_error(
    build_historical_land_areas(
      years = 1:2,
      data = list(
        polity_areas = tibble::tibble(year = 1:2, area_code = 1L),
        cover = .two_cell_cover(),
        cell_areas = .two_cell_areas()
      )
    ),
    "polity_code"
  )
})

# A pin label is checked against the CURRENT `whep::polities`, not against a
# hardcoded vocabulary, so these stay true across the next snapshot re-sync.
# Everything they read is package data: no pin, no network (whep#905).
.hist_land_pin_rows <- function(years = 1900L) {
  whep:::.polities_by_year(years) |>
    tibble::as_tibble() |>
    utils::head(4)
}

test_that("a pin measured on the current snapshot raises nothing", {
  expect_silent(whep:::.warn_stale_hist_land(.hist_land_pin_rows(), 1900L))
})

test_that("a retired polity code in the pin is named", {
  stale <- .hist_land_pin_rows()
  stale$polity_code[1] <- "ZZZ-1234-5678"
  expect_equal(
    whep:::.hist_land_retired_codes(stale$polity_code),
    "ZZZ-1234-5678"
  )
  expect_warning(
    whep:::.warn_stale_hist_land(stale, 1900L),
    "different"
  )
})

test_that("a polity-year outside its live span is named", {
  # ETH-1952-1993 exists in whep::polities, so `retired` stays empty and
  # the moved-polities branch is the only thing that can fire at year 1900.
  stale <- tibble::tibble(year = 1900L, polity_code = "ETH-1952-1993")
  expect_length(whep:::.hist_land_retired_codes(stale$polity_code), 0)
  expect_equal(nrow(whep:::.hist_land_moved_polities(stale, 1900L)), 1)
  expect_warning(
    whep:::.warn_stale_hist_land(stale, 1900L),
    "resolve to a different polity today"
  )
})

test_that("an unlabelled row is not read as drift", {
  na_only <- .hist_land_pin_rows()
  na_only$polity_code <- NA_character_
  expect_silent(whep:::.warn_stale_hist_land(na_only, 1900L))
})

test_that("a pin with no polity_code column says so instead of passing", {
  expect_warning(
    whep:::.warn_stale_hist_land(
      dplyr::select(.hist_land_pin_rows(), -"polity_code"),
      1900L
    ),
    "carries no"
  )
})

test_that(".polities_by_year reads real validity spans including live overlap polities without fabricating pre-1961 polities", {
  testthat::skip_if_not_installed("sf")
  p1900 <- whep:::.polities_by_year(1900L)
  expect_equal(names(p1900), c("year", "polity_code"))
  expect_false("area_code" %in% names(p1900))
  expect_true("ESP-1800-2025" %in% p1900$polity_code)
  expect_true("ETH-1897-1902" %in% p1900$polity_code)
  # Live aggregates active in 1900 are included by default (#874).
  expect_true("BLX-1850-1999" %in% p1900$polity_code)
  expect_true("REUR-1850-2025" %in% p1900$polity_code)
  expect_true("ROW-1850-2025" %in% p1900$polity_code)
  # Future polities (partition or overlap) must never appear in 1900.
  expect_false("ETH-1952-1993" %in% p1900$polity_code)
  expect_false("F237-1954-1975" %in% p1900$polity_code)
  expect_false("PAK-WP-1949-1971" %in% p1900$polity_code)

  # Partition-only mode still excludes aggregates cleanly.
  p1900_part <- whep:::.polities_by_year(1900L, include_overlap = FALSE)
  expect_false("BLX-1850-1999" %in% p1900_part$polity_code)
  expect_false("ROW-1850-2025" %in% p1900_part$polity_code)

  p1920 <- whep:::.polities_by_year(1920L)
  expect_false("PAK-1937-1947" %in% p1920$polity_code)

  # All ten #874 aggregate buckets plus crosswalk overlap subnationals appear
  # in their exact live pre-1962 spans.
  p_all <- whep:::.polities_by_year(1850:1961)
  expected_overlap <- c(
    "BLX-1850-1999",
    "ANT-1961-2010",
    "F237-1954-1975",
    "F249-1918-1990",
    "F215-1961-1964",
    "SJM-1930-2025",
    "RAFR-1850-2025",
    "RASI-1850-2025",
    "REUR-1850-2025",
    "RLAM-1850-2025",
    "RNAM-1850-2025",
    "ROCE-1850-2025",
    "PAK-WP-1949-1971",
    "BDI-1922-1962",
    "RWA-1922-1962"
  )
  expect_true(all(expected_overlap %in% p_all$polity_code))
  expect_equal(sort(p_all[polity_code == "BLX-1850-1999"]$year), 1850:1961)
  expect_equal(sort(p_all[polity_code == "F249-1918-1990"]$year), 1918:1961)
  expect_equal(sort(p_all[polity_code == "F237-1954-1975"]$year), 1954:1961)
  expect_equal(sort(p_all[polity_code == "ANT-1961-2010"]$year), 1961L)
  expect_equal(sort(p_all[polity_code == "PAK-WP-1949-1971"]$year), 1949:1961)

  # Non-crosswalk subnational provinces still stay out of national land.
  pol <- sf::st_drop_geometry(whep::polities)
  cw_codes <- unique(stats::na.omit(whep::polity_area_crosswalk$polity_code))
  sub_1900 <- pol$polity_code[
    whep:::.polity_is_live(pol$wiki_status) &
      pol$polity_type %in% "subnational" &
      !(pol$polity_code %in% cw_codes) &
      pol$start_year <= 1900L &
      pol$end_year > 1900L
  ]
  expect_gt(length(sub_1900), 0L)
  expect_false(any(sub_1900 %in% p1900$polity_code))
  expect_false("FRA-ALS-1919-2025" %in% p_all$polity_code)
})

test_that("overlapping umbrella and constituents are never halved", {
  # Cell 1 (interior): U = 100 covers A = 40 + B = 60, cap 100 ha.
  # Cell 2 (coastal):  U = 30 covers A = 30, cap 30 ha.
  # Cell 3 (border):   U = 40 covers A = 40 alongside neighbor N = 60,
  #                    cap 100 ha.
  support <- tibble::tribble(
    ~polity_code, ~lon, ~lat, ~polity_area_ha, ~cell_area_ha,
    "U",          0.25, 0.25, 100,             100,
    "A",          0.25, 0.25,  40,             100,
    "B",          0.25, 0.25,  60,             100,
    "U",          0.75, 0.25,  30,             100,
    "A",          0.75, 0.25,  30,             100,
    "U",          1.25, 0.25,  40,             100,
    "A",          1.25, 0.25,  40,             100,
    "N",          1.25, 0.25,  60,             100
  )
  cell_land <- tibble::tribble(
    ~lon, ~lat, ~terrestrial_ha,
    0.25, 0.25, 100,
    0.75, 0.25,  30,
    1.25, 0.25, 100
  )
  cell_areas <- tidyr::expand_grid(
    year = 1900L,
    lon = c(0.25, 0.75, 1.25),
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(lat = 0.25, area_ha = 1e6)
  polity_areas <- tibble::tibble(
    year = 1900L,
    polity_code = c("U", "A", "B", "N")
  )

  res <- whep::build_historical_land_areas(
    years = 1900L,
    data = list(
      polity_areas = polity_areas,
      support = support,
      cell_areas = cell_areas,
      cell_land = cell_land
    )
  )
  vals <- stats::setNames(res$Cropland, res$polity_code)
  # Cell 1: U = 1.0, A = 0.4, B = 0.6.
  # Cell 2: U = 1.0, A = 1.0 (coastal overlap, zero halving).
  # Cell 3: U = 0.4, A = 0.4, N = 0.6 (neighbor un-squeezed).
  expect_equal(vals[["U"]], 2.4, tolerance = 1e-9)
  expect_equal(vals[["A"]], 1.8, tolerance = 1e-9)
  expect_equal(vals[["B"]], 0.6, tolerance = 1e-9)
  expect_equal(vals[["N"]], 0.6, tolerance = 1e-9)
  expect_equal(vals[["U"]], vals[["A"]] + vals[["B"]], tolerance = 1e-9)
})

test_that("disjoint coastal single-polity and border cells conserve 100% land", {
  # Cell 1: single island covering 30% of cell (terrestrial_ha = 30) -> share 1.
  # Cell 2: two coastal neighbors (10% each, terrestrial_ha = 30) -> 0.5 each.
  support <- tibble::tribble(
    ~polity_code, ~lon, ~lat, ~polity_area_ha, ~cell_area_ha,
    "ISL",        0.25, 0.25,  30,             100,
    "C1",         0.75, 0.25,  10,             100,
    "C2",         0.75, 0.25,  10,             100
  )
  cell_land <- tibble::tribble(
    ~lon, ~lat, ~terrestrial_ha,
    0.25, 0.25,  30,
    0.75, 0.25,  30
  )
  cell_areas <- tidyr::expand_grid(
    year = 1900L,
    lon = c(0.25, 0.75),
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(lat = 0.25, area_ha = 1e6)
  polity_areas <- tibble::tibble(
    year = 1900L,
    polity_code = c("ISL", "C1", "C2")
  )

  res <- whep::build_historical_land_areas(
    years = 1900L,
    data = list(
      polity_areas = polity_areas,
      support = support,
      cell_areas = cell_areas,
      cell_land = cell_land
    )
  )
  vals <- stats::setNames(res$Cropland, res$polity_code)
  expect_equal(vals[["ISL"]], 1.0, tolerance = 1e-9)
  expect_equal(vals[["C1"]], 0.5, tolerance = 1e-9)
  expect_equal(vals[["C2"]], 0.5, tolerance = 1e-9)

  # Without `cell_land`, `cell_area_ha` fallback still conserves coastal land.
  res_fallback <- whep::build_historical_land_areas(
    years = 1900L,
    data = list(
      polity_areas = polity_areas,
      support = support,
      cell_areas = cell_areas
    )
  )
  vals_fb <- stats::setNames(res_fallback$Cropland, res_fallback$polity_code)
  expect_equal(vals_fb[["ISL"]], 1.0, tolerance = 1e-9)
  expect_equal(vals_fb[["C1"]], 0.5, tolerance = 1e-9)
  expect_equal(vals_fb[["C2"]], 0.5, tolerance = 1e-9)
})

test_that("cell_area_ha passes through .polity_cell_cover and cell_land guards work", {
  sup <- dplyr::mutate(.two_cell_support(), cell_area_ha = 250)
  cover <- whep:::.polity_cell_cover(c("OLD", "NEW"), sup) |>
    tibble::as_tibble()
  expect_equal(
    names(cover),
    c("polity_code", "lon", "lat", "frac", "cell_area_ha")
  )
  expect_true(all(cover$cell_area_ha == 250))

  # Missing required column in data$cell_land aborts loudly.
  expect_error(
    whep::build_historical_land_areas(
      years = 1L,
      data = list(
        polity_areas = .two_cell_polity_areas()[year == 1L],
        cover = .two_cell_cover(),
        cell_areas = .two_cell_areas()[year == 1L],
        cell_land = tibble::tibble(lon = 0.25, lat = 0.25)
      )
    ),
    "terrestrial_ha"
  )

  # When cell_land misses a cell and cover has no cell_area_ha, cap falls back
  # cleanly to sum(frac) rather than inflating disjoint neighbors.
  shares <- whep:::.share_cell_weights(
    data.table::data.table(
      polity_code = c("C1", "C2"),
      lon = c(0.25, 0.25),
      lat = c(0.25, 0.25),
      frac = c(40, 60)
    ),
    cell_land = tibble::tibble(lon = 9.75, lat = 9.75, terrestrial_ha = 100)
  )
  expect_equal(shares$share, c(0.4, 0.6), tolerance = 1e-9)

  # Unset LUH2 env vars return NULL cleanly without aborting.
  withr::local_envvar(WHEP_LUH2_DIR = "", WHEP_LUH2_V2H_DIR = "")
  expect_null(whep:::.hist_land_cell_terrestrial(NULL))
})

test_that("overlap-layer polities are measured without diluting partition or nested overlaps (#874)", {
  # Cell 1 (0.25): interior BEL=40 + LUX=60 (cap 100), nested BLX/REUR/ROW=100.
  # Cell 2 (0.75): border   BEL=40 + FRA=60 (cap 100), BLX/REUR=40, ROW=100.
  # Cell 3 (1.25): coastal  BEL=20 + FRA=20 (terr 80), BLX/REUR=20, ROW=40.
  # Cell 4 (1.75): partition container RWB=40 + COD=60, overlap RWA=25, BDI=15.
  # Cell 5 (2.25): overlap-only island ANT=15 (no partition polity in cell).
  support <- tibble::tribble(
    ~polity_code, ~lon, ~lat, ~polity_area_ha, ~cell_area_ha, ~support_role,
    "BEL",        0.25, 0.25,  40,             100,           "partition",
    "LUX",        0.25, 0.25,  60,             100,           "partition",
    "BLX",        0.25, 0.25, 100,             100,           "overlap",
    "REUR",       0.25, 0.25, 100,             100,           "overlap",
    "ROW",        0.25, 0.25, 100,             100,           "overlap",
    "BEL",        0.75, 0.25,  40,             100,           "partition",
    "FRA",        0.75, 0.25,  60,             100,           "partition",
    "BLX",        0.75, 0.25,  40,             100,           "overlap",
    "REUR",       0.75, 0.25,  40,             100,           "overlap",
    "ROW",        0.75, 0.25, 100,             100,           "overlap",
    "BEL",        1.25, 0.25,  20,             100,           "partition",
    "FRA",        1.25, 0.25,  20,             100,           "partition",
    "BLX",        1.25, 0.25,  20,             100,           "overlap",
    "REUR",       1.25, 0.25,  20,             100,           "overlap",
    "ROW",        1.25, 0.25,  40,             100,           "overlap",
    "RWB",        1.75, 0.25,  40,             100,           "partition",
    "COD",        1.75, 0.25,  60,             100,           "partition",
    "RWA",        1.75, 0.25,  25,             100,           "overlap",
    "BDI",        1.75, 0.25,  15,             100,           "overlap",
    "ANT",        2.25, 0.25,  15,             100,           "overlap"
  )
  cell_land <- tibble::tribble(
    ~lon, ~lat, ~terrestrial_ha,
    0.25, 0.25, 100,
    0.75, 0.25, 100,
    1.25, 0.25,  80,
    1.75, 0.25, 100,
    2.25, 0.25,  15
  )
  cell_areas <- tidyr::expand_grid(
    year = 1961L,
    lon = c(0.25, 0.75, 1.25, 1.75, 2.25),
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(lat = 0.25, area_ha = 1e6)
  all_pols <- c(
    "BEL",
    "LUX",
    "FRA",
    "RWB",
    "COD",
    "BLX",
    "REUR",
    "ROW",
    "RWA",
    "BDI",
    "ANT"
  )
  polity_areas <- tibble::tibble(year = 1961L, polity_code = all_pols)

  res_inc <- whep::build_historical_land_areas(
    years = 1961L,
    overlap = "include",
    data = list(
      polity_areas = polity_areas,
      support = support,
      cell_areas = cell_areas,
      cell_land = cell_land
    )
  )
  res_exc <- suppressWarnings(whep::build_historical_land_areas(
    years = 1961L,
    overlap = "exclude",
    data = list(
      polity_areas = polity_areas,
      support = support,
      cell_areas = cell_areas,
      cell_land = cell_land
    )
  ))

  # Every partition polity is bitwise identical whether overlap is included or
  # excluded, including on coastal cells where sum_p < terrestrial_ha.
  part_codes <- c("BEL", "LUX", "FRA", "RWB", "COD")
  expect_identical(
    dplyr::filter(res_inc, .data$polity_code %in% part_codes),
    dplyr::filter(res_exc, .data$polity_code %in% part_codes)
  )
  expect_false(any(
    c("BLX", "REUR", "ROW", "RWA", "BDI", "ANT") %in% res_exc$polity_code
  ))

  vals <- stats::setNames(res_inc$Cropland, res_inc$polity_code)
  # Exact partition totals: BEL = 0.4 + 0.4 + 0.5 = 1.3; LUX = 0.6;
  # FRA = 0.6 + 0.5 = 1.1.
  expect_equal(vals[["BEL"]], 1.3, tolerance = 1e-12)
  expect_equal(vals[["LUX"]], 0.6, tolerance = 1e-12)
  expect_equal(vals[["FRA"]], 1.1, tolerance = 1e-12)
  # Exact additivity on interior, border, and coastal cells: BLX == BEL + LUX.
  expect_equal(vals[["BLX"]], vals[["BEL"]] + vals[["LUX"]], tolerance = 1e-12)
  # Nested overlaps never dilute each other: REUR == BLX, ROW == 3.0.
  expect_equal(vals[["REUR"]], 1.9, tolerance = 1e-12)
  expect_equal(vals[["ROW"]], 3.0, tolerance = 1e-12)
  # Subnational overlap polities partition their container exactly.
  expect_equal(vals[["RWA"]], 0.25, tolerance = 1e-12)
  expect_equal(vals[["BDI"]], 0.15, tolerance = 1e-12)
  expect_equal(vals[["RWA"]] + vals[["BDI"]], vals[["RWB"]], tolerance = 1e-12)
  # Overlap-only cell with no partition polity still gets 100% of its land.
  expect_equal(vals[["ANT"]], 1.0, tolerance = 1e-12)
})

test_that("explicit role precedence beats row order in .polity_cell_cover and .land_in_polygons (#874)", {
  sup_ov_first <- tibble::tribble(
    ~polity_code, ~lon, ~lat, ~polity_area_ha, ~support_role,
    "X",          0.25, 0.25, 999,             "overlap",
    "X",          0.25, 0.25,  40,             "partition",
    "Y",          0.25, 0.25,  60,             "partition"
  )
  sup_part_first <- sup_ov_first[c(2L, 1L, 3L), ]

  cov_a <- whep:::.polity_cell_cover(c("X", "Y"), sup_ov_first)
  cov_b <- whep:::.polity_cell_cover(c("X", "Y"), sup_part_first)
  expect_equal(cov_a[polity_code == "X"]$frac, 40)
  expect_equal(cov_a[polity_code == "X"][["support_role"]], "partition")
  expect_equal(cov_a, cov_b)

  # Even if an uncollapsed cover reaches .land_in_polygons() directly with both
  # roles for the same (polity_code, lon, lat), partition beats overlap in both
  # row orders.
  dup_cover_a <- data.table::data.table(
    polity_code = c("X", "X", "Y"),
    lon = c(0.25, 0.25, 0.25),
    lat = c(0.25, 0.25, 0.25),
    frac = c(999, 40, 60),
    support_role = c("overlap", "partition", "partition")
  )
  dup_cover_b <- dup_cover_a[c(2L, 1L, 3L)]
  areas <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    land_use = c("cropland", "grassland"),
    area_ha = c(1e6, 1e6)
  )
  live <- data.table::data.table(polity_code = c("X", "Y"))
  res_a <- whep:::.land_in_polygons(areas, live, dup_cover_a)
  res_b <- whep:::.land_in_polygons(areas, live, dup_cover_b)
  expect_equal(res_a[polity_code == "X" & land_use == "cropland"]$land_mha, 0.4)
  expect_equal(res_a, res_b)
})

test_that("build_historical_land_areas reads polycell_support with role = 'all' by default (#874)", {
  seen_roles <- character()
  mock_sup <- tibble::tribble(
    ~polity_code,    ~lon, ~lat, ~polity_area_ha, ~cell_area_ha, ~support_role,
    "BEL-1831-2025", 0.25, 0.25,  40,             100,           "partition",
    "LUX-1839-2025", 0.25, 0.25,  60,             100,           "partition",
    "BLX-1850-1999", 0.25, 0.25, 100,             100,           "overlap"
  )
  testthat::local_mocked_bindings(
    read_polycell_support = function(role = "partition", ...) {
      seen_roles <<- c(seen_roles, role)
      if (identical(role, "partition")) {
        return(dplyr::filter(mock_sup, .data$support_role == "partition"))
      }
      mock_sup
    },
    .package = "whep"
  )

  pa <- tibble::tibble(
    year = 1961L,
    polity_code = c("BEL-1831-2025", "LUX-1839-2025", "BLX-1850-1999")
  )
  ca <- tibble::tibble(
    year = 1961L,
    lon = 0.25,
    lat = 0.25,
    land_use = c("cropland", "grassland"),
    area_ha = c(1e6, 5e5)
  )

  res_all <- whep::build_historical_land_areas(
    years = 1961L,
    data = list(polity_areas = pa, cell_areas = ca)
  )
  res_part <- suppressWarnings(whep::build_historical_land_areas(
    years = 1961L,
    overlap = "exclude",
    data = list(polity_areas = pa, cell_areas = ca)
  ))

  expect_equal(seen_roles, c("all", "partition"))
  expect_true("BLX-1850-1999" %in% res_all$polity_code)
  expect_equal(
    res_all$Cropland[res_all$polity_code == "BLX-1850-1999"],
    1.0,
    tolerance = 1e-12
  )
  expect_false("BLX-1850-1999" %in% res_part$polity_code)

  expect_error(
    whep::build_historical_land_areas(years = 1961L, overlap = "invalid"),
    class = "rlang_error"
  )
})

test_that(".warn_stale_hist_land accepts live overlap polities and flags out-of-span ones (#874)", {
  live_ov <- tibble::tribble(
    ~year, ~polity_code,
    1900L, "BLX-1850-1999",
    1900L, "REUR-1850-2025",
    1950L, "F249-1918-1990",
    1961L, "F237-1954-1975",
    1961L, "ANT-1961-2010",
    1961L, "PAK-WP-1949-1971",
    1961L, "BDI-1922-1962",
    1961L, "RWA-1922-1962"
  )
  expect_silent(whep:::.warn_stale_hist_land(live_ov, c(1900L, 1950L, 1961L)))

  out_of_span_ov <- tibble::tribble(
    ~year, ~polity_code,
    1900L, "F237-1954-1975",
    1900L, "PAK-WP-1949-1971"
  )
  expect_warning(
    whep:::.warn_stale_hist_land(out_of_span_ov, 1900L),
    "resolve to a different polity today"
  )
})

test_that("build_historical_land_areas share cache preserves parity and restricted provenance", {
  sup <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~support_role,
    -3.75, 40.25, "ESP-1800-2025", 1900L,       1965L,     250000,        250000,          "partition",
    2.25,  48.75, "FRA-1919-2025", 1900L,       1965L,     250000,        250000,          "partition",
    2.25,  48.75, "BLX-1850-1999", 1900L,       1965L,     250000,        125000,          "overlap"
  )
  pa <- tidyr::expand_grid(
    year = 1950:1954,
    polity_code = c("ESP-1800-2025", "FRA-1919-2025", "BLX-1850-1999")
  )
  ca <- tidyr::expand_grid(
    year = 1950:1954,
    cell = c(1L, 2L),
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(
      lon = ifelse(.data$cell == 1L, -3.75, 2.25),
      lat = ifelse(.data$cell == 1L, 40.25, 48.75),
      area_ha = 100000 + (.data$year - 1950L) * 5000
    ) |>
    dplyr::select("year", "lon", "lat", "land_use", "area_ha") |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()

  out_lvl <- whep::build_historical_land_areas(
    years = 1950:1954,
    boundary_step = "level_step",
    data = list(polity_areas = pa, support = sup, cell_areas = ca)
  )
  out_rel <- whep::build_historical_land_areas(
    years = 1950:1954,
    boundary_step = "relink",
    data = list(polity_areas = pa, support = sup, cell_areas = ca)
  )

  expect_identical(whep::whep_data_access(out_lvl), "restricted")
  expect_identical(whep::whep_data_access(out_rel), "restricted")
  expect_null(attr(out_lvl, ".internal.selfref", exact = TRUE))
  expect_null(attr(out_rel, ".internal.selfref", exact = TRUE))
  # With unchanged borders, relink equals level_step within floating tolerance.
  expect_equal(out_rel$Cropland, out_lvl$Cropland, tolerance = 1e-12)
  expect_equal(out_rel$Pasture, out_lvl$Pasture, tolerance = 1e-12)
  expect_equal(out_lvl$agriland, out_lvl$Cropland + out_lvl$Pasture)
})

# ---- Offline invariants and edge cases -------------------------------------

testthat::test_that("global land conservation, splicing ratios, and idempotency hold across territorial splits", {
  # Empire EMP holds cells 1+2+3 in years 1-2, then splits into S1 (cell 1 +
  # 40% of border cell 2) and S2 (60% of border cell 2 + coastal cell 3) in
  # years 3-4. Total gridded land must be conserved to 1e-12 in every year.
  pa <- tibble::tribble(
    ~year, ~polity_code,
    1L,    "EMP",
    2L,    "EMP",
    3L,    "S1",
    3L,    "S2",
    4L,    "S1",
    4L,    "S2"
  )
  sup <- tibble::tribble(
    ~polity_code, ~lon, ~lat, ~polity_area_ha, ~cell_area_ha, ~support_role,
    "EMP",        0.25, 0.25, 100,             100,           "partition",
    "EMP",        0.75, 0.25, 100,             100,           "partition",
    "EMP",        1.25, 0.25,  30,             100,           "partition",
    "S1",         0.25, 0.25, 100,             100,           "partition",
    "S1",         0.75, 0.25,  40,             100,           "partition",
    "S2",         0.75, 0.25,  60,             100,           "partition",
    "S2",         1.25, 0.25,  30,             100,           "partition"
  )
  cell_land <- tibble::tribble(
    ~lon, ~lat, ~terrestrial_ha,
    0.25, 0.25, 100,
    0.75, 0.25, 100,
    1.25, 0.25,  30
  )
  ca <- tidyr::expand_grid(
    year = 1:4,
    lon = c(0.25, 0.75, 1.25),
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(
      lat = 0.25,
      area_ha = dplyr::if_else(
        .data$land_use == "cropland",
        (1e6 + .data$lon * 4e5) * (1 + 0.05 * (.data$year - 1L)),
        (5e5 + .data$lon * 2e5) * (1 + 0.02 * (.data$year - 1L))
      )
    )

  res <- whep::build_historical_land_areas(
    years = 1:4,
    boundary_step = "level_step",
    data = list(
      polity_areas = pa,
      support = sup,
      cell_areas = ca,
      cell_land = cell_land
    )
  )

  # Global conservation per year across the split: sum over polities equals
  # gridded total in Mha to 1e-12, and agriland == Cropland + Pasture.
  testthat::expect_true(all(res$Cropland >= 0 & res$Pasture >= 0))
  testthat::expect_equal(
    res$agriland,
    res$Cropland + res$Pasture,
    tolerance = 1e-12
  )
  got_yr <- res |>
    dplyr::summarise(
      crop = sum(.data$Cropland),
      past = sum(.data$Pasture),
      .by = "year"
    ) |>
    dplyr::arrange(.data$year)
  exp_yr <- ca |>
    dplyr::summarise(
      mha = sum(.data$area_ha) / 1e6,
      .by = c("year", "land_use")
    ) |>
    tidyr::pivot_wider(names_from = "land_use", values_from = "mha") |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(got_yr$crop, exp_yr$cropland, tolerance = 1e-12)
  testthat::expect_equal(got_yr$past, exp_yr$grassland, tolerance = 1e-12)

  # Unsorted / duplicated years and duplicate polity_areas / cell_land rows
  # are strictly idempotent and never double-count land.
  res_dup <- whep::build_historical_land_areas(
    years = c(4L, 1L, 3L, 2L, 2L, 4L),
    boundary_step = "level_step",
    data = list(
      polity_areas = dplyr::bind_rows(pa, pa[1:2, ]),
      support = sup,
      cell_areas = ca,
      cell_land = dplyr::bind_rows(cell_land, cell_land[1L, ])
    )
  )
  testthat::expect_identical(res_dup, res)

  # Pure tibble inputs vs data.table inputs are bitwise identical with no leaks.
  res_dt <- whep::build_historical_land_areas(
    years = 1:4,
    boundary_step = "level_step",
    data = list(
      polity_areas = data.table::as.data.table(pa),
      support = data.table::as.data.table(sup),
      cell_areas = data.table::as.data.table(ca),
      cell_land = data.table::as.data.table(cell_land)
    )
  )
  testthat::expect_s3_class(res_dt, "tbl_df")
  testthat::expect_false(inherits(res_dt, "data.table"))
  testthat::expect_null(attr(res_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(res_dt, res)
})

testthat::test_that(".polities_by_year honours exact half-open [start_year, end_year) bounds and empty years", {
  # Empty years returns typed 0-row table.
  empty_p <- whep:::.polities_by_year(integer(0))
  testthat::expect_equal(nrow(empty_p), 0L)
  testthat::expect_identical(names(empty_p), c("year", "polity_code"))

  # Years before all polities return 0 rows cleanly.
  ancient <- whep:::.polities_by_year(1000L)
  testthat::expect_equal(nrow(ancient), 0L)

  # Closed partition polity ETH-1897-1902: absent at 1896, live 1897..1901,
  # absent at 1902 (half-open end_year).
  eth_span <- whep:::.polities_by_year(c(1896L, 1897L, 1901L, 1902L))
  eth_yrs <- sort(eth_span[polity_code == "ETH-1897-1902"]$year)
  testthat::expect_identical(eth_yrs, c(1897L, 1901L))

  # Closed overlap aggregate F237-1954-1975: absent at 1953, live 1954..1974,
  # absent at 1975.
  vnm_span <- whep:::.polities_by_year(c(1953L, 1954L, 1974L, 1975L))
  vnm_yrs <- sort(vnm_span[polity_code == "F237-1954-1975"]$year)
  testthat::expect_identical(vnm_yrs, c(1954L, 1974L))

  # Open modern polity ESP-1800-2025 stays live at its open end_year 2025.
  p2025 <- whep:::.polities_by_year(2025L)
  testthat::expect_true("ESP-1800-2025" %in% p2025$polity_code)
})

testthat::test_that("historical land areas handles single-year, zero areas, helper empty paths, and legacy drift labels", {
  pa1 <- tibble::tibble(year = 1L, polity_code = "OLD")
  cov1 <- tibble::tibble(polity_code = "OLD", lon = 0.25, lat = 0.25, frac = 1)
  ca1 <- tibble::tribble(
    ~year, ~lon, ~lat, ~land_use,   ~area_ha,
    1L,    0.25, 0.25, "cropland",  0,
    1L,    0.25, 0.25, "grassland", 0
  )

  # Single-year + zero area_ha under both level_step and relink.
  out_lvl <- whep::build_historical_land_areas(
    years = 1L,
    boundary_step = "level_step",
    data = list(polity_areas = pa1, cover = cov1, cell_areas = ca1)
  )
  out_rel <- whep::build_historical_land_areas(
    years = 1L,
    boundary_step = "relink",
    data = list(polity_areas = pa1, cover = cov1, cell_areas = ca1)
  )
  testthat::expect_identical(out_lvl, out_rel)
  testthat::expect_equal(out_lvl$Cropland, 0)
  testthat::expect_equal(out_lvl$Pasture, 0)
  testthat::expect_equal(out_lvl$agriland, 0)

  # .polity_cell_cover ignores non-positive polity_area_ha rows.
  sup_mix <- tibble::tribble(
    ~polity_code, ~lon, ~lat, ~polity_area_ha,
    "OLD",        0.25, 0.25, 100,
    "OLD",        0.75, 0.25, 0,
    "OLD",        1.25, 0.25, -5
  )
  cov_mix <- whep:::.polity_cell_cover("OLD", sup_mix)
  testthat::expect_equal(nrow(cov_mix), 1L)
  testthat::expect_equal(cov_mix$lon, 0.25)

  # All non-positive polity_area_ha aborts cleanly.
  testthat::expect_error(
    whep:::.polity_cell_cover("OLD", sup_mix[2:3, ]),
    "polycell support"
  )

  # Empty-input helper contracts.
  empty_sh <- data.table::data.table(
    polity_code = character(),
    lon = numeric(),
    lat = numeric(),
    frac = numeric()
  )
  w_empty <- whep:::.share_cell_weights(data.table::copy(empty_sh))
  testthat::expect_equal(nrow(w_empty), 0L)
  testthat::expect_true(all(c("denom", "share") %in% names(w_empty)))

  ov_empty <- whep:::.share_overlap_weights(
    data.table::copy(empty_sh),
    data.table::data.table(lon = numeric(), lat = numeric(), denom = numeric())
  )
  testthat::expect_equal(nrow(ov_empty), 0L)
  testthat::expect_true("share" %in% names(ov_empty))

  testthat::expect_equal(nrow(whep:::.dedup_cell_roles(empty_sh)), 0L)

  # .share_cell_weights coalesces NA terrestrial_ha to cell_area_ha per cell.
  mixed_cap <- data.table::data.table(
    polity_code = c("U", "A", "B"),
    lon = c(0.25, 0.25, 0.25),
    lat = c(0.25, 0.25, 0.25),
    frac = c(100, 40, 60),
    cell_area_ha = c(100, 100, 100)
  )
  cl_na <- tibble::tibble(lon = 0.25, lat = 0.25, terrestrial_ha = NA_real_)
  w_coal <- whep:::.share_cell_weights(mixed_cap, cell_land = cl_na)
  testthat::expect_equal(w_coal$share, c(1, 0.4, 0.6), tolerance = 1e-12)

  # .safe_log_ratio & .suffix_sum single-element and NA propagation invariants.
  testthat::expect_equal(whep:::.safe_log_ratio(2, 2), 0)
  testthat::expect_equal(whep:::.suffix_sum(0), 0)
  testthat::expect_equal(
    whep:::.suffix_sum(c(0, 1, NA_real_, 2)),
    c(NA_real_, NA_real_, 2, 0)
  )

  # .land_series_to_wide empty input returns canonical 5-column typed tibble.
  wide_empty <- whep:::.land_series_to_wide(data.table::data.table(
    year = integer(),
    polity_code = character(),
    land_use = character(),
    land_mha = numeric()
  ))
  testthat::expect_s3_class(wide_empty, "tbl_df")
  testthat::expect_equal(nrow(wide_empty), 0L)
  testthat::expect_named(
    wide_empty,
    c("year", "polity_code", "Cropland", "Pasture", "agriland")
  )

  # .warn_stale_hist_land handles semicolon-separated legacy codes, mixed
  # retired + moved warnings, and 0-row tables.
  testthat::expect_equal(
    whep:::.hist_land_retired_codes("ESP-1800-2025; ZZZ-9999-9999"),
    "ZZZ-9999-9999"
  )
  mixed_stale <- tibble::tribble(
    ~year, ~polity_code,
    1900L, "ZZZ-9999-9999",
    1900L, "ETH-1952-1993"
  )
  w_drift <- testthat::expect_warning(
    whep:::.warn_stale_hist_land(mixed_stale, 1900L),
    "ZZZ-9999-9999"
  )
  testthat::expect_match(conditionMessage(w_drift), "ETH-1952-1993@1900")
  testthat::expect_silent(whep:::.warn_stale_hist_land(
    mixed_stale[0L, ],
    1900L
  ))
})

testthat::test_that("build_historical_land_areas propagates attribute-only restricted provenance from every data$* input and supports mocked LUH2 readers", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  pa <- tibble::tibble(year = 1950L, polity_code = "ESP-1800-2025")
  sup <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    lon = -3.75,
    lat = 40.25,
    polity_area_ha = 100,
    cell_area_ha = 100,
    support_role = "partition"
  )
  cov <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    lon = -3.75,
    lat = 40.25,
    frac = 100,
    cell_area_ha = 100,
    support_role = "partition"
  )
  ca <- tibble::tribble(
    ~year, ~lon,  ~lat,  ~land_use,   ~area_ha,
    1950L, -3.75, 40.25, "cropland",  2e6,
    1950L, -3.75, 40.25, "grassland", 1e6
  )
  cl <- tibble::tibble(lon = -3.75, lat = 40.25, terrestrial_ha = 100)

  # Attribute-only restricted provenance propagates from each data$* slot.
  cases <- list(
    list(
      polity_areas = mark_res(pa),
      support = sup,
      cell_areas = ca,
      cell_land = cl
    ),
    list(
      polity_areas = pa,
      support = mark_res(sup),
      cell_areas = ca,
      cell_land = cl
    ),
    list(
      polity_areas = pa,
      cover = mark_res(cov),
      cell_areas = ca,
      cell_land = cl
    ),
    list(
      polity_areas = pa,
      support = sup,
      cell_areas = mark_res(ca),
      cell_land = cl
    ),
    list(
      polity_areas = pa,
      support = sup,
      cell_areas = ca,
      cell_land = mark_res(cl)
    )
  )
  for (d in cases) {
    out <- whep::build_historical_land_areas(years = 1950L, data = d)
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  }

  # Mocked .luh2_read_states_source and .hist_land_cell_terrestrial offline path
  # filters LUH2 classes strictly to cropland + grassland (ignoring primf/urban)
  # and computes exact spherical cell areas.
  seen <- new.env(parent = emptyenv())
  seen$years <- integer()
  mock_states <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~land_use, ~fraction,
    -3.75, 40.25, 1950L, "c3ann",   0.10,
    -3.75, 40.25, 1950L, "c3nfx",   0.05,
    -3.75, 40.25, 1950L, "pastr",   0.20,
    -3.75, 40.25, 1950L, "primf",   0.50,
    -3.75, 40.25, 1950L, "urban",   0.15
  )
  testthat::local_mocked_bindings(
    .luh2_read_states_source = function(years, ...) {
      seen$years <- c(seen$years, as.integer(years))
      mock_states
    },
    .hist_land_cell_terrestrial = function(...) cl,
    .package = "whep"
  )
  out_luh2 <- whep::build_historical_land_areas(
    years = 1950L,
    data = list(polity_areas = pa, cover = cov)
  )
  cell_mha <- whep:::.cell_area_ha_lat(40.25) / 1e6
  testthat::expect_identical(seen$years, 1950L)
  testthat::expect_equal(out_luh2$Cropland, 0.15 * cell_mha, tolerance = 1e-12)
  testthat::expect_equal(out_luh2$Pasture, 0.20 * cell_mha, tolerance = 1e-12)
  testthat::expect_equal(
    out_luh2$agriland,
    out_luh2$Cropland + out_luh2$Pasture,
    tolerance = 1e-12
  )
})

# ---- Mechanical bug regressions (W672 bugs 13-18) --------------------------

testthat::test_that("extra land_use classes in data$cell_areas are filtered and never corrupt Cropland/Pasture", {
  ca_clean <- .two_cell_areas()
  forest_rows <- ca_clean[land_use == "cropland"]
  forest_rows[, `:=`(land_use = "forest", area_ha = 2e6)]
  urban_rows <- ca_clean[land_use == "cropland"]
  urban_rows[, `:=`(land_use = "urban", area_ha = 5e5)]
  ca_extra <- data.table::rbindlist(list(ca_clean, forest_rows, urban_rows))

  ref <- whep::build_historical_land_areas(
    years = 1:4,
    boundary_step = "level_step",
    data = list(
      polity_areas = .two_cell_polity_areas(),
      cover = .two_cell_cover(),
      cell_areas = ca_clean
    )
  )
  got <- whep::build_historical_land_areas(
    years = 1:4,
    boundary_step = "level_step",
    data = list(
      polity_areas = .two_cell_polity_areas(),
      cover = .two_cell_cover(),
      cell_areas = ca_extra
    )
  )
  testthat::expect_identical(got, ref)
  testthat::expect_equal(got$Cropland, c(1, 1.1, 1.71, 1.831), tolerance = 1e-9)
})

testthat::test_that("restricted provenance propagates from mocked polycell, LUH2 states, and terrestrial readers", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  pa <- tibble::tibble(year = 1950L, polity_code = "ESP-1800-2025")
  sup <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    lon = -3.75,
    lat = 40.25,
    polity_area_ha = 100,
    cell_area_ha = 100,
    support_role = "partition"
  )
  cov <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    lon = -3.75,
    lat = 40.25,
    frac = 100,
    cell_area_ha = 100,
    support_role = "partition"
  )
  ca <- tibble::tribble(
    ~year, ~lon,  ~lat,  ~land_use,   ~area_ha,
    1950L, -3.75, 40.25, "cropland",  2e6,
    1950L, -3.75, 40.25, "grassland", 1e6
  )
  cl <- tibble::tibble(lon = -3.75, lat = 40.25, terrestrial_ha = 100)
  st <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~land_use, ~fraction,
    -3.75, 40.25, 1950L, "c3ann",   0.10,
    -3.75, 40.25, 1950L, "pastr",   0.20
  )

  # 1. Restricted read_polycell_support()
  testthat::with_mocked_bindings(
    {
      out_sup <- whep::build_historical_land_areas(
        years = 1950L,
        data = list(polity_areas = pa, cell_areas = ca, cell_land = cl)
      )
      testthat::expect_identical(whep::whep_data_access(out_sup), "restricted")
    },
    read_polycell_support = function(...) mark_res(sup),
    .package = "whep"
  )

  # 2. Restricted .luh2_read_states_source()
  testthat::with_mocked_bindings(
    {
      out_st <- whep::build_historical_land_areas(
        years = 1950L,
        data = list(polity_areas = pa, cover = cov, cell_land = cl)
      )
      testthat::expect_identical(whep::whep_data_access(out_st), "restricted")
    },
    .luh2_read_states_source = function(...) mark_res(st),
    .package = "whep"
  )

  # 3. Restricted .hist_land_cell_terrestrial() (read_luh2_terrestrial path)
  testthat::with_mocked_bindings(
    {
      out_cl <- whep::build_historical_land_areas(
        years = 1950L,
        data = list(polity_areas = pa, cover = cov)
      )
      testthat::expect_identical(whep::whep_data_access(out_cl), "restricted")
    },
    .luh2_read_states_source = function(...) st,
    .hist_land_cell_terrestrial = function(...) mark_res(cl),
    .package = "whep"
  )
})

testthat::test_that("relink preserves genuine zero land in earlier years without turning them into NA", {
  pa <- tibble::tibble(year = 1:3, polity_code = "OLD")
  cov <- tibble::tibble(polity_code = "OLD", lon = 0.25, lat = 0.25, frac = 1)
  ca <- tibble::tribble(
    ~year, ~lon, ~lat, ~land_use,   ~area_ha,
    1L,    0.25, 0.25, "cropland",  0,
    2L,    0.25, 0.25, "cropland",  0,
    3L,    0.25, 0.25, "cropland",  2e6,
    1L,    0.25, 0.25, "grassland", 1e6,
    2L,    0.25, 0.25, "grassland", 1e6,
    3L,    0.25, 0.25, "grassland", 1e6
  )
  rel <- whep::build_historical_land_areas(
    years = 1:3,
    boundary_step = "relink",
    data = list(polity_areas = pa, cover = cov, cell_areas = ca)
  )
  testthat::expect_equal(rel$Cropland, c(0, 0, 2), tolerance = 1e-12)
  testthat::expect_equal(rel$Pasture, c(1, 1, 1), tolerance = 1e-12)
  testthat::expect_equal(rel$agriland, c(1, 1, 3), tolerance = 1e-12)

  # All-zero multi-year series also stays 0 (not NA).
  ca_zero <- dplyr::mutate(ca, area_ha = 0)
  rel_z <- whep::build_historical_land_areas(
    years = 1:3,
    boundary_step = "relink",
    data = list(polity_areas = pa, cover = cov, cell_areas = ca_zero)
  )
  testthat::expect_equal(rel_z$Cropland, c(0, 0, 0), tolerance = 1e-12)
  testthat::expect_equal(rel_z$agriland, c(0, 0, 0), tolerance = 1e-12)
})

testthat::test_that("relink uses the next requested year rather than hardcoding yr + 1L", {
  pa <- tibble::tribble(
    ~year, ~polity_code,
    1L,    "OLD",
    3L,    "OLD",
    3L,    "NEW"
  )
  ca <- tidyr::expand_grid(
    year = c(1L, 3L),
    lon = c(0.25, 0.75),
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(lat = 0.25, area_ha = 1e6)

  rel <- whep::build_historical_land_areas(
    years = c(1L, 3L),
    boundary_step = "relink",
    data = list(
      polity_areas = pa,
      cover = .two_cell_cover(),
      cell_areas = ca
    )
  )
  old_rel <- dplyr::filter(rel, .data$polity_code == "OLD") |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(old_rel$Cropland, c(0.5, 0.5), tolerance = 1e-12)
  testthat::expect_equal(old_rel$Pasture, c(0.5, 0.5), tolerance = 1e-12)
})

testthat::test_that(".polity_cell_cover handles NA cell_area_ha and .share_cell_weights guards frac=0, terrestrial_ha=0, and caller DT mutation", {
  # (a) max(cell_area_ha) ignores NA when a finite value exists.
  sup_na <- tibble::tibble(
    polity_code = "OLD",
    lon = 0.25,
    lat = 0.25,
    polity_area_ha = c(100, 100),
    cell_area_ha = c(100, NA_real_)
  )
  cov_na <- whep:::.polity_cell_cover("OLD", sup_na)
  testthat::expect_equal(cov_na$cell_area_ha, 100)
  sup_all_na <- dplyr::mutate(sup_na, cell_area_ha = NA_real_)
  cov_all_na <- testthat::expect_no_warning(
    whep:::.polity_cell_cover("OLD", sup_all_na)
  )
  testthat::expect_true(is.na(cov_all_na$cell_area_ha))

  # (b) frac = 0 produces finite 0 (never NaN) in .share_cell_weights and build.
  sh_zero <- data.table::data.table(
    polity_code = "OLD",
    lon = 0.25,
    lat = 0.25,
    frac = 0
  )
  w_zero <- whep:::.share_cell_weights(sh_zero)
  testthat::expect_true(all(is.finite(w_zero$share)))
  testthat::expect_equal(w_zero$share, 0)

  cov_zero <- data.table::copy(.two_cell_cover())
  cov_zero[, frac := 0]
  out_zero <- whep::build_historical_land_areas(
    years = 1L,
    data = list(
      polity_areas = .two_cell_polity_areas()[year == 1L],
      cover = cov_zero,
      cell_areas = .two_cell_areas()[year == 1L]
    )
  )
  testthat::expect_true(all(is.finite(out_zero$Cropland)))
  testthat::expect_equal(out_zero$Cropland, 0)

  # (c) terrestrial_ha = 0 does not inflate shares past 100%.
  sh_pair <- data.table::data.table(
    polity_code = c("A", "B"),
    lon = c(0.25, 0.25),
    lat = c(0.25, 0.25),
    frac = c(40, 60)
  )
  cl_zero <- tibble::tibble(lon = 0.25, lat = 0.25, terrestrial_ha = 0)
  w_terr0 <- whep:::.share_cell_weights(sh_pair, cell_land = cl_zero)
  testthat::expect_equal(w_terr0$share, c(0.4, 0.6), tolerance = 1e-12)
  testthat::expect_equal(sum(w_terr0$share), 1, tolerance = 1e-12)

  # (d) .share_cell_weights does not mutate the caller's data.table in place.
  expected_cols <- c("polity_code", "lon", "lat", "frac")
  invisible(whep:::.share_cell_weights(sh_pair))
  testthat::expect_identical(names(sh_pair), expected_cols)
})

testthat::test_that(".land_series_to_wide zero-fills per-polity absent class so agriland is not NA", {
  pa <- tibble::tribble(
    ~year, ~polity_code,
    1L,    "A",
    1L,    "B"
  )
  cov <- tibble::tribble(
    ~polity_code, ~lon, ~lat, ~frac,
    "A",          0.25, 0.25, 1,
    "B",          0.75, 0.25, 1
  )
  ca <- tibble::tribble(
    ~year, ~lon, ~lat, ~land_use,   ~area_ha,
    1L,    0.25, 0.25, "cropland",  1e6,
    1L,    0.75, 0.25, "cropland",  2e6,
    1L,    0.75, 0.25, "grassland", 5e5
  )
  out <- whep::build_historical_land_areas(
    years = 1L,
    data = list(polity_areas = pa, cover = cov, cell_areas = ca)
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(out$Cropland, c(1, 2), tolerance = 1e-12)
  testthat::expect_equal(out$Pasture, c(0, 0.5), tolerance = 1e-12)
  testthat::expect_equal(out$agriland, c(1, 2.5), tolerance = 1e-12)
})

testthat::test_that(".hist_land_shares_cached hashes keys exceeding R's 10,000-byte symbol limit", {
  p2000 <- sort(unique(whep::polities$polity_code[
    whep::polities$start_year <= 2000L & whep::polities$end_year > 2000L
  ]))
  # Live year-2000 polity set concatenates past R's 10,000-byte symbol cap.
  testthat::expect_gt(
    nchar(paste(p2000, collapse = "\r"), type = "bytes"),
    10000L
  )

  pa_live <- tibble::tibble(
    year = rep(c(2000L, 2001L), each = length(p2000)),
    polity_code = rep(p2000, times = 2L)
  )
  cover_min <- tibble::tibble(
    polity_code = p2000,
    lon = c(0.25, rep(0.75, length(p2000) - 1L)),
    lat = 0.25,
    frac = 1
  )
  ca_min <- tibble::tribble(
    ~year, ~lon, ~lat, ~land_use,   ~area_ha,
    2000L, 0.25, 0.25, "cropland",  1e6,
    2000L, 0.25, 0.25, "grassland", 5e5,
    2001L, 0.25, 0.25, "cropland",  2e6,
    2001L, 0.25, 0.25, "grassland", 5e5
  )
  cl_min <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 0.25,
    terrestrial_ha = 1e7
  )

  out <- testthat::expect_no_warning(whep::build_historical_land_areas(
    years = 2000L:2001L,
    data = list(
      polity_areas = pa_live,
      cover = cover_min,
      cell_areas = ca_min,
      cell_land = cl_min
    )
  ))
  testthat::expect_identical(nrow(out), 2L)
  testthat::expect_identical(out$polity_code, rep(p2000[[1L]], 2L))
  testthat::expect_equal(out$Cropland, c(1, 2), tolerance = 1e-12)
  testthat::expect_equal(out$Pasture, c(0.5, 0.5), tolerance = 1e-12)

  # Direct cache reuse check: identical large code vector hits cache once.
  cache_env <- new.env(hash = TRUE, parent = emptyenv())
  cov_dt <- data.table::as.data.table(cover_min)
  cl_dt <- data.table::as.data.table(cl_min)
  sh1 <- whep:::.hist_land_shares_cached(p2000, cov_dt, cl_dt, cache_env)
  sh2 <- whep:::.hist_land_shares_cached(p2000, cov_dt, cl_dt, cache_env)
  testthat::expect_identical(length(ls(cache_env)), 1L)
  testthat::expect_identical(sh1, sh2)
  testthat::expect_equal(
    sh1$share[sh1$polity_code == p2000[[1L]]],
    1,
    tolerance = 1e-12
  )
})
