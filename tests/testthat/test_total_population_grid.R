# build_total_population_grid(): UN WPP totals downscaled by HYDE popc shares.
#
# Every fixture is injected (`data$wpp`, `data$hyde`), so nothing here reads
# WHEP_HYDE_DIR or the WPP download, except the one test that writes its own
# HYDE-style archives to a temp directory to exercise the real read path.
#
# Area codes: 203 Spain and 68 France are their own polity_area_code buckets;
# 276 (Sudan) and 277 (South Sudan) are grid codes that fold into bucket 206,
# which is where read_wpp_population() keys both SDN and SSD.

.tp_cell_polity <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~polity_frac,
    -3.75, 40.25, 203L,       1,
    -0.25, 42.75, 203L,       0.6,
    -0.25, 42.75, 68L,        0.4,
    2.25,  46.25, 68L,        1
  )
}

# Snapshots 2000 and 2010. Spain's pattern moves towards the border cell.
.tp_hyde <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 2000L, 3000,
    -0.25, 42.75, 2000L, 1000,
    2.25,  46.25, 2000L, 5000,
    -3.75, 40.25, 2010L, 2000,
    -0.25, 42.75, 2010L, 2000,
    2.25,  46.25, 2010L, 5000
  )
}

.tp_wpp <- function(years = 2000:2015) {
  tidyr::expand_grid(year = years, area_code = c(203L, 68L)) |>
    dplyr::mutate(
      population = dplyr::if_else(.data$area_code == 203L, 4e7, 6e7) +
        1e5 * (.data$year - 2000L)
    )
}

# `...` replaces whole inputs by name. Not utils::modifyList(), which would
# recurse into the tibbles and merge their columns.
.tp_build <- function(years, ...) {
  data <- list(
    cell_polity = .tp_cell_polity(),
    wpp = .tp_wpp(),
    hyde = .tp_hyde()
  )
  overrides <- list(...)
  data[names(overrides)] <- overrides
  whep::build_total_population_grid(years = years, data = data)
}

# Spain's 2000-snapshot share of each polycell: the border cell's 1000 is
# split 0.6 / 0.4, so Spain holds 3000 + 600 and France 400 + 5000.
.tp_es_share_2000 <- c(3000, 600) / 3600
.tp_es_share_2010 <- c(2000, 1200) / 3200

testthat::test_that("the share plan classifies exact, interpolated and held", {
  plan <- whep:::.tp_share_plan(c(2000L, 2004L, 2010L, 2013L), c(2000L, 2010L))
  testthat::expect_equal(
    plan$status,
    c("exact", "interpolated", "exact", "held")
  )
  testthat::expect_equal(plan$lower, c(2000L, 2000L, 2010L, 2010L))
  testthat::expect_equal(plan$upper, c(2000L, 2010L, 2010L, 2010L))
  testthat::expect_equal(plan$weight, c(0, 0.4, 0, 0))
})

testthat::test_that("a year before the first snapshot is refused, not extrapolated", {
  testthat::expect_error(
    .tp_build(1995L),
    class = "whep_total_population_uncovered"
  )
})

testthat::test_that("a year the WPP table does not carry is refused", {
  testthat::expect_error(
    .tp_build(2004L, wpp = .tp_wpp(2000:2003)),
    class = "whep_total_population_uncovered"
  )
})

testthat::test_that("every country's polycells sum to its WPP total", {
  years <- c(2000L, 2004L, 2010L, 2013L)
  out <- suppressMessages(.tp_build(years))
  totals <- out |>
    dplyr::summarise(
      population = sum(.data$population),
      .by = c("year", "area_code")
    ) |>
    dplyr::inner_join(
      .tp_wpp(),
      by = c("year", "area_code"),
      suffix = c("", "_wpp")
    )
  # Non-vacuous: both countries in all four years reached the comparison.
  testthat::expect_equal(nrow(totals), 8L)
  testthat::expect_equal(
    totals$population,
    totals$population_wpp,
    tolerance = 1e-12
  )
})

testthat::test_that("the share, not the count, is interpolated linearly", {
  out <- .tp_build(2004L) |>
    dplyr::filter(.data$area_code == 203L) |>
    dplyr::arrange(.data$lon)
  wpp_es <- 4e7 + 4e5
  share <- 0.6 * .tp_es_share_2000 + 0.4 * .tp_es_share_2010
  testthat::expect_equal(out$population, wpp_es * share, tolerance = 1e-12)
})

testthat::test_that("years past the last snapshot hold its pattern, audibly", {
  testthat::expect_message(
    held <- .tp_build(2013L),
    "past the last HYDE snapshot"
  )
  es <- held |>
    dplyr::filter(.data$area_code == 203L) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(
    es$population,
    (4e7 + 1.3e6) * .tp_es_share_2010,
    tolerance = 1e-12
  )
  coverage <- attr(held, "coverage")
  testthat::expect_equal(coverage$held, 2013L)
  testthat::expect_equal(coverage$held_at, 2010L)
})

testthat::test_that("the coverage attribute records the basis and the plan", {
  out <- suppressMessages(.tp_build(c(2000L, 2005L, 2012L)))
  coverage <- attr(out, "coverage")
  testthat::expect_equal(coverage$population_basis, "total")
  testthat::expect_equal(coverage$level_basis, "total_population")
  testthat::expect_equal(coverage$pattern_variable, "popc")
  testthat::expect_equal(coverage$exact, 2000L)
  testthat::expect_equal(coverage$interpolated, 2005L)
  testthat::expect_equal(coverage$held, 2012L)
  testthat::expect_equal(coverage$snapshots_used, c(2000L, 2010L))
  testthat::expect_equal(nrow(coverage$unplaced), 0L)
})

testthat::test_that("a border cell keeps each country's own level", {
  # The border cell is one lon/lat carrying two rows, one per country, each
  # levelled to its own WPP total: summing them and re-splitting by
  # polity_frac would blend Spain's and France's levels.
  out <- .tp_build(2000L)
  border <- dplyr::filter(out, .data$lon == -0.25)
  testthat::expect_setequal(border$area_code, c(203L, 68L))
  testthat::expect_equal(
    border$population[border$area_code == 203L],
    4e7 * 600 / 3600
  )
  testthat::expect_equal(
    border$population[border$area_code == 68L],
    6e7 * 400 / 5400
  )
})

testthat::test_that("unfolded Sudan codes keep separate WPP totals", {
  # 2012, after South Sudan's 2011 independence, so both grid codes are
  # distinct reporting polities (#680).
  cell_polity <- tibble::tribble(
    ~lon,  ~lat, ~area_code,
    30.25, 15.25, 276L,
    31.25, 7.25,  277L
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    30.25, 15.25, 2012L, 3000,
    31.25, 7.25,  2012L, 1000
  )
  wpp <- tibble::tribble(
    ~year, ~area_code, ~population,
    2012L,       276L,        3e7,
    2012L,       277L,        1e7
  )
  out <- whep::build_total_population_grid(
    years = 2012L,
    data = list(cell_polity = cell_polity, wpp = wpp, hyde = hyde)
  )
  testthat::expect_equal(
    out$population[match(c(276L, 277L), out$area_code)],
    c(3e7, 1e7)
  )
})

testthat::test_that("distinct polities are never silently folded into a predecessor bucket", {
  # Policy 2 & Policy 3: Sudan (SDN-2011-2025) and South Sudan (SSD-2011-2025)
  # run natively on polity_code and do not collapse into former Sudan
  # (SUD-1956-2011).
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    30.25, 15.25, "SDN-2011-2025",
    31.25, 7.25,  "SSD-2011-2025"
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    30.25, 15.25, 2012L, 3000,
    31.25, 7.25,  2012L, 1000
  )
  wpp_former <- tibble::tibble(
    year = 2012L,
    polity_code = "SUD-1956-2011",
    population = 4e7
  )
  out <- suppressWarnings(whep::build_total_population_grid(
    years = 2012L,
    data = list(cell_polity = cell_polity, wpp = wpp_former, hyde = hyde)
  ))
  testthat::expect_equal(nrow(out), 0L)
  testthat::expect_equal(
    attr(out, "coverage")$unplaced$polity_code,
    "SUD-1956-2011"
  )
  testthat::expect_setequal(
    attr(out, "coverage")$unmatched_hyde$polity_code,
    c("SDN-2011-2025", "SSD-2011-2025")
  )
})

testthat::test_that("a WPP total with no HYDE pattern is reported, not dropped", {
  wpp <- dplyr::bind_rows(
    .tp_wpp(2000L),
    tibble::tibble(year = 2000L, area_code = 132L, population = 3e5)
  )
  testthat::expect_warning(
    out <- .tp_build(2000L, wpp = wpp),
    "no HYDE population pattern"
  )
  unplaced <- attr(out, "coverage")$unplaced
  testthat::expect_equal(unplaced$polity_code, "MDV-1800-2025")
  testthat::expect_equal(unplaced$wpp_population, 3e5)
})

testthat::test_that("a country present at one snapshot only is renormalised, loudly", {
  # France has no HYDE population at 2010, so its 2005 shares sum to 0.5
  # before renormalisation.
  hyde <- dplyr::filter(
    .tp_hyde(),
    !(.data$year == 2010L & .data$lon > -1)
  )
  testthat::expect_warning(
    out <- .tp_build(2005L, hyde = hyde),
    "renormalised"
  )
  fr <- dplyr::filter(out, .data$area_code == 68L)
  testthat::expect_equal(sum(fr$population), 6e7 + 5e5)
  testthat::expect_equal(nrow(attr(out, "coverage")$share_gaps), 1L)
})

# Write one HYDE-style "{year}AD_pop.zip" holding a 12 x 6 fine-cell popc grid
# (two 0.5-degree blocks at the north-west corner, each block's 36 cells set
# to one of `values`) beside an all-zero urbc grid, so a read of the wrong
# member shows up as zero population.
.tp_write_hyde_zip <- function(dir, year, values) {
  header <- c(
    "ncols 12",
    "nrows 6",
    "xllcorner -180.0",
    "yllcorner -90.0",
    "cellsize 0.0833333",
    "NODATA_value -9999.0"
  )
  rows <- rep(paste(rep(values, each = 6), collapse = " "), 6)
  asc <- c(
    file.path(dir, paste0("popc_", year, "AD.asc")),
    file.path(dir, paste0("urbc_", year, "AD.asc"))
  )
  writeLines(c(header, rows), asc[1])
  writeLines(c(header, rep(paste(rep(0, 12), collapse = " "), 6)), asc[2])
  withr::with_dir(
    dir,
    zip::zip(paste0(year, "AD_pop.zip"), basename(asc))
  )
  unlink(asc)
}

testthat::test_that("the popc pattern is read from real HYDE-style archives", {
  testthat::skip_if_not_installed("zip")
  dir <- withr::local_tempdir()
  .tp_write_hyde_zip(dir, 2000L, c(1, 3))
  .tp_write_hyde_zip(dir, 2010L, c(1, 1))
  cell_polity <- tibble::tribble(
    ~lon,    ~lat,  ~area_code,
    -179.75, 89.75, 203L,
    -179.25, 89.75, 203L
  )
  wpp <- tibble::tibble(year = 2005L, area_code = 203L, population = 800)
  out <- whep::build_total_population_grid(
    years = 2005L,
    hyde_dir = dir,
    data = list(cell_polity = cell_polity, wpp = wpp)
  ) |>
    dplyr::arrange(.data$lon)
  # Shares 1/4, 3/4 at 2000 and 1/2, 1/2 at 2010 give 3/8, 5/8 at 2005: the
  # popc members were read, not the all-zero urbc ones beside them.
  testthat::expect_equal(out$population, 800 * c(3, 5) / 8)
  testthat::expect_equal(
    attr(out, "coverage")$snapshots_available,
    c(2000L, 2010L)
  )
})

testthat::test_that("years are required and whole", {
  testthat::expect_error(
    whep::build_total_population_grid(
      data = list(cell_polity = .tp_cell_polity())
    ),
    "years"
  )
  testthat::expect_error(.tp_build(2000.5), "whole")
})

testthat::test_that("build_total_population_grid example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_total_population_grid(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "population",
      "reporting_polity_code"
    )
  )
  pointblank::expect_col_vals_gt(out, "population", 0)
})

testthat::test_that("build_total_population_grid runs natively on pure polity_code with exact parity", {
  pol_map <- c("203" = "ESP-1800-2025", "68" = "FRA-1919-2025")
  cell_pol <- .tp_cell_polity() |>
    dplyr::mutate(
      polity_code = unname(pol_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  wpp_pol <- .tp_wpp() |>
    dplyr::mutate(
      polity_code = unname(pol_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")

  years <- c(2000L, 2004L, 2010L, 2013L)
  out_area <- suppressMessages(.tp_build(years)) |>
    dplyr::arrange(
      .data$year,
      .data$lon,
      .data$lat,
      .data$reporting_polity_code
    )
  out_pol <- suppressMessages(whep::build_total_population_grid(
    years = years,
    data = list(cell_polity = cell_pol, wpp = wpp_pol, hyde = .tp_hyde())
  )) |>
    dplyr::arrange(.data$year, .data$lon, .data$lat, .data$polity_code)

  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_identical(
    out_pol$polity_code,
    out_area$reporting_polity_code
  )
  testthat::expect_identical(out_pol$lon, out_area$lon)
  testthat::expect_identical(out_pol$lat, out_area$lat)
  testthat::expect_identical(out_pol$year, out_area$year)
  testthat::expect_equal(
    out_pol$population,
    out_area$population,
    tolerance = 1e-12
  )

  # Conservation invariant: every polity-year sums back to its WPP total.
  totals <- out_pol |>
    dplyr::summarise(
      population = sum(.data$population),
      .by = c("year", "polity_code")
    ) |>
    dplyr::inner_join(
      wpp_pol,
      by = c("year", "polity_code"),
      suffix = c("", "_wpp")
    )
  testthat::expect_equal(nrow(totals), 8L)
  testthat::expect_equal(
    totals$population,
    totals$population_wpp,
    tolerance = 1e-12
  )
})

testthat::test_that("successor WPP polities place on own modern cells before union relabelling", {
  # 1961 year-aware cells carry the USSR (F228-1945-1991) and Finland; WPP
  # reports Russia and Ukraine separately with distinct WPP/HYDE ratios.
  # Option 2 must keep each republic's total on its own cells, sum their
  # contributions on a shared Russia-Ukraine border cell, and never leak into
  # neighbouring Finland on a Russia-Finland border cell.
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~polity_frac,
    30.25, 60.25, "F228-1945-1991", 0.5,
    30.25, 60.25, "FIN-1944-2025",  0.5,
    37.75, 55.75, "F228-1945-1991", 1.0,
    36.25, 50.25, "F228-1945-1991", 1.0,
    30.75, 50.25, "F228-1945-1991", 1.0,
    25.25, 60.25, "FIN-1944-2025",  1.0
  )
  modern_cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    30.25, 60.25, "RUS-1991-2014", 0.5,
    30.25, 60.25, "FIN-1944-2025", 0.5,
    37.75, 55.75, "RUS-1991-2014", 1.0,
    36.25, 50.25, "RUS-1991-2014", 0.6,
    36.25, 50.25, "UKR-1991-2014", 0.4,
    30.75, 50.25, "UKR-1991-2014", 1.0,
    25.25, 60.25, "FIN-1944-2025", 1.0
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    30.25, 60.25, 1960L, 200,
    37.75, 55.75, 1960L, 600,
    36.25, 50.25, 1960L, 500,
    30.75, 50.25, 1960L, 800,
    25.25, 60.25, 1960L, 900,
    30.25, 60.25, 1970L, 200,
    37.75, 55.75, 1970L, 600,
    36.25, 50.25, 1970L, 500,
    30.75, 50.25, 1970L, 800,
    25.25, 60.25, 1970L, 900
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1961L, "RUS-1991-2014", 120e6,
    1961L, "UKR-1991-2014", 40e6,
    1961L, "FIN-1944-2025", 4.5e6
  )

  out <- whep::build_total_population_grid(
    years = 1961L,
    data = list(
      cell_polity = cell_polity,
      modern_cell_polity = modern_cell_polity,
      wpp = wpp,
      hyde = hyde
    )
  )

  # Every output polycell exists in cell_polity and is unique per key.
  testthat::expect_equal(
    nrow(dplyr::anti_join(
      out,
      cell_polity,
      by = c("lon", "lat", "polity_code")
    )),
    0L
  )
  testthat::expect_equal(
    nrow(dplyr::distinct(
      out,
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$year
    )),
    nrow(out)
  )

  # Exact per-cell values prove each republic stays in its own cells (unlike
  # naive union pooling, which would put 48e6 at 37.75 and 64e6 at 30.75).
  cell_pop <- function(lon_v, pol_v) {
    out$population[out$lon == lon_v & out$polity_code == pol_v]
  }
  testthat::expect_equal(
    cell_pop(30.25, "FIN-1944-2025"),
    0.45e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cell_pop(25.25, "FIN-1944-2025"),
    4.05e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cell_pop(30.25, "F228-1945-1991"),
    12e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cell_pop(37.75, "F228-1945-1991"),
    72e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cell_pop(36.25, "F228-1945-1991"),
    44e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cell_pop(30.75, "F228-1945-1991"),
    32e6,
    tolerance = 1e-12
  )

  # Union mass conservation: USSR cells sum to exact RUS + UKR WPP total.
  ussr_total <- sum(out$population[out$polity_code == "F228-1945-1991"])
  testthat::expect_equal(ussr_total, 160e6, tolerance = 1e-12)

  cov <- attr(out, "coverage")
  testthat::expect_equal(nrow(cov$unplaced), 0L)
  testthat::expect_equal(nrow(cov$unmatched_hyde), 0L)
  testthat::expect_setequal(
    cov$lineage_placed$wpp_polity_code,
    c("RUS-1991-2014", "UKR-1991-2014")
  )
  testthat::expect_true(all(
    cov$lineage_placed$placement_method == "modern_territory"
  ))
})

testthat::test_that("aggregate union and interval-format modern support conserve mass on legacy area_code", {
  # Belgium-Luxembourg (area_code 15 -> BLX-1850-1999) with interval-format
  # modern_cell_polity (like read_polycell_support()) including an extra
  # coastal cell not in cell_polity that must not produce an orphan row.
  cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac,
    4.25, 50.75, 15L,        1.0,
    6.25, 49.75, 15L,        1.0
  )
  modern_support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~start_year, ~end_year, ~land_area_ha,
    4.25, 50.75, "BEL-1831-2025", 1831L,       2025L,     1000,
    3.25, 51.25, "BEL-1831-2025", 1831L,       2025L,     50,
    6.25, 49.75, "LUX-1839-2025", 1839L,       2025L,     500
  )
  hyde <- tibble::tribble(
    ~lon, ~lat,  ~year, ~popc,
    4.25, 50.75, 1961L, 900,
    3.25, 51.25, 1961L, 100,
    6.25, 49.75, 1961L, 300
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1961L, "BEL-1831-2025", 9.2e6,
    1961L, "LUX-1839-2025", 0.3e6
  )

  out <- whep::build_total_population_grid(
    years = 1961L,
    data = list(
      cell_polity = cell_polity,
      modern_cell_polity = modern_support,
      wpp = wpp,
      hyde = hyde
    )
  )

  testthat::expect_true("area_code" %in% names(out))
  testthat::expect_true(all(out$area_code == 15L))
  testthat::expect_true(all(out$reporting_polity_code == "BLX-1850-1999"))
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_equal(
    out$population[out$lon == 4.25],
    9.2e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$population[out$lon == 6.25],
    0.3e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(nrow(attr(out, "coverage")$unplaced), 0L)
})

testthat::test_that("offline synthetic union falls back cleanly to union pooling without pins", {
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~polity_frac,
    37.75, 55.75, "F228-1945-1991", 1.0,
    30.75, 50.25, "F228-1945-1991", 1.0
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    37.75, 55.75, 1961L, 300,
    30.75, 50.25, 1961L, 100
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1961L, "RUS-1991-2014", 120e6,
    1961L, "UKR-1991-2014", 40e6
  )

  out <- whep::build_total_population_grid(
    years = 1961L,
    data = list(cell_polity = cell_polity, wpp = wpp, hyde = hyde)
  )

  testthat::expect_equal(sum(out$population), 160e6, tolerance = 1e-12)
  testthat::expect_equal(
    out$population[out$lon == 37.75],
    160e6 * 0.75,
    tolerance = 1e-12
  )
  cov <- attr(out, "coverage")
  testthat::expect_equal(nrow(cov$unplaced), 0L)
  testthat::expect_equal(nrow(cov$unmatched_hyde), 0L)
  testthat::expect_true(all(
    cov$lineage_placed$placement_method == "union_pool"
  ))
})

testthat::test_that("routed subnational WPP code resolves modern cells via its successor", {
  # WPP resolves Serbia in 1961 to SRB-XK-2006-2008; polycell_support holds
  # its successor SRB-2008-2025 while 1961 cell_polity holds F248-1947-1991.
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~polity_frac,
    20.75, 44.75, "F248-1947-1991", 1.0,
    16.25, 45.75, "F248-1947-1991", 1.0
  )
  modern_support <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~land_area_ha,
    20.75, 44.75, "SRB-2008-2025", 2008L,       2025L,     1000,
    16.25, 45.75, "HRV-1992-2025", 1992L,       2025L,     1000
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    20.75, 44.75, 1961L, 500,
    16.25, 45.75, 1961L, 500
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,       ~population,
    1961L, "SRB-XK-2006-2008", 6.8e6,
    1961L, "HRV-1992-2025",    4.2e6
  )

  out <- whep::build_total_population_grid(
    years = 1961L,
    data = list(
      cell_polity = cell_polity,
      modern_cell_polity = modern_support,
      wpp = wpp,
      hyde = hyde
    )
  )

  testthat::expect_equal(
    out$population[out$lon == 20.75],
    6.8e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$population[out$lon == 16.25],
    4.2e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(nrow(attr(out, "coverage")$unplaced), 0L)
})

testthat::test_that("modern years keep directly matched polities bitwise identical", {
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    37.75, 55.75, "RUS-1991-2014", 1.0,
    30.75, 50.25, "UKR-1991-2014", 1.0,
    -3.75, 40.25, "ESP-1800-2025", 1.0
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    37.75, 55.75, 2010L, 3000,
    30.75, 50.25, 2010L, 1000,
    -3.75, 40.25, 2010L, 2000
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2010L, "RUS-1991-2014", 143.9e6,
    2010L, "UKR-1991-2014", 46.5e6,
    2010L, "ESP-1800-2025", 46.6e6
  )

  out <- whep::build_total_population_grid(
    years = 2010L,
    data = list(cell_polity = cell_polity, wpp = wpp, hyde = hyde)
  )

  testthat::expect_identical(
    out$population[match(
      c("ESP-1800-2025", "RUS-1991-2014", "UKR-1991-2014"),
      out$polity_code
    )],
    c(46.6e6, 143.9e6, 46.5e6)
  )
  cov <- attr(out, "coverage")
  testthat::expect_equal(nrow(cov$unplaced), 0L)
  testthat::expect_equal(nrow(cov$lineage_placed), 0L)
})

testthat::test_that("interval modern support slices each polity at its own end year only", {
  # RUS-1991-2014 ends in 2014 (slice 2013) while BLR-1991-2025 ends in 2025
  # (slice 2024). Slicing 2013 must not also emit BLR-1991-2025 and blend its
  # 2013 and 2024 border shares.
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~polity_frac,
    37.75, 55.75, "F228-1945-1991", 1.0,
    27.75, 53.75, "F228-1945-1991", 0.5,
    27.75, 53.75, "POL-1945-2025",  0.5,
    27.25, 53.75, "F228-1945-1991", 1.0
  )
  modern_support <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~land_area_ha,
    37.75, 55.75, "RUS-1991-2014", 1991L,       2014L,     1000,
    27.75, 53.75, "BLR-1991-2025", 1991L,       2014L,     200,
    27.75, 53.75, "POL-1945-2025", 1945L,       2014L,     800,
    27.25, 53.75, "BLR-1991-2025", 1991L,       2014L,     1000,
    27.75, 53.75, "BLR-1991-2025", 2014L,       2025L,     500,
    27.75, 53.75, "POL-1945-2025", 2014L,       2025L,     500,
    27.25, 53.75, "BLR-1991-2025", 2014L,       2025L,     1000
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    37.75, 55.75, 1961L, 1000,
    27.75, 53.75, 1961L, 1000,
    27.25, 53.75, 1961L, 1000
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1961L, "RUS-1991-2014", 120e6,
    1961L, "BLR-1991-2025", 9e6,
    1961L, "POL-1945-2025", 30e6
  )

  out <- whep::build_total_population_grid(
    years = 1961L,
    data = list(
      cell_polity = cell_polity,
      modern_cell_polity = modern_support,
      wpp = wpp,
      hyde = hyde
    )
  )

  ussr <- dplyr::filter(out, .data$polity_code == "F228-1945-1991")
  # In 2024 BLR holds 0.5 of (27.75, 53.75) and 1.0 of (27.25, 53.75), giving
  # shares 1/3 and 2/3 of 9e6 (3e6 and 6e6).
  testthat::expect_equal(
    ussr$population[ussr$lon == 27.75],
    3e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ussr$population[ussr$lon == 27.25],
    6e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ussr$population[ussr$lon == 37.75],
    120e6,
    tolerance = 1e-12
  )
})

testthat::test_that("legacy area_code handover with flat area_code modern support places unions", {
  # Germany (79L) hands over from DEU-1949-1990 (1985) to DEU-1990-2025 (1995),
  # exercising the relabel_map branch of .tp_target_cells(), while flat
  # modern_cell_polity keyed on area_code (255L BEL, 256L LUX) exercises the
  # area_code branch of .tp_modern_from_flat().
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~polity_frac,
    4.25,  50.75, 15L,        1.0,
    6.25,  49.75, 15L,        1.0,
    10.25, 51.25, 79L,        1.0
  )
  modern_flat <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac,
    4.25, 50.75, 255L,       1.0,
    6.25, 49.75, 256L,       1.0
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    4.25,  50.75, 1985L, 900,
    6.25,  49.75, 1985L, 300,
    10.25, 51.25, 1985L, 2000,
    4.25,  50.75, 1995L, 900,
    6.25,  49.75, 1995L, 300,
    10.25, 51.25, 1995L, 2000
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1985L, "BEL-1831-2025", 9.8e6,
    1985L, "LUX-1839-2025", 0.37e6,
    1985L, "DEU-1949-1990", 77.7e6,
    1995L, "BEL-1831-2025", 10.1e6,
    1995L, "LUX-1839-2025", 0.41e6,
    1995L, "DEU-1990-2025", 81.6e6
  )

  out <- whep::build_total_population_grid(
    years = c(1985L, 1995L),
    data = list(
      cell_polity = cell_polity,
      modern_cell_polity = modern_flat,
      wpp = wpp,
      hyde = hyde
    )
  )

  testthat::expect_equal(nrow(out), 6L)
  testthat::expect_equal(
    out$population[out$year == 1985L & out$lon == 4.25],
    9.8e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$population[out$year == 1985L & out$lon == 6.25],
    0.37e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$population[out$year == 1995L & out$lon == 4.25],
    10.1e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$population[out$year == 1995L & out$lon == 6.25],
    0.41e6,
    tolerance = 1e-12
  )
  testthat::expect_equal(nrow(attr(out, "coverage")$unplaced), 0L)
})

# -- Opt-in pre-1950 population (`pop_source = "historical_panel"`, #1827) ---

.tp_hist_cell_polity <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0,
    -0.25, 42.75, "ESP-1800-2025", 0.6,
    -0.25, 42.75, "FRA-1919-2025", 0.4,
    2.25,  46.25, "FRA-1919-2025", 1.0
  )
}

.tp_hist_hyde <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 1940L, 3000,
    -0.25, 42.75, 1940L, 1000,
    2.25,  46.25, 1940L, 5000,
    -3.75, 40.25, 1950L, 2000,
    -0.25, 42.75, 1950L, 2000,
    2.25,  46.25, 1950L, 5000
  )
}

testthat::test_that("default pop_source = 'wpp' still aborts for 1940 even when data$population is supplied (#1827)", {
  hist_pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1940L, "ESP-1800-2025", 25.9e6,
    1940L, "FRA-1919-2025", 41.3e6
  )
  wpp_1950 <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1950L, "ESP-1800-2025", 28.0e6,
    1950L, "FRA-1919-2025", 41.8e6
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 1940L,
      data = list(
        cell_polity = .tp_hist_cell_polity(),
        wpp = wpp_1950,
        population = hist_pop,
        hyde = .tp_hist_hyde()
      )
    ),
    class = "whep_total_population_uncovered"
  )
  # Default WPP rows stamp method_population == "wpp".
  out_1950 <- whep::build_total_population_grid(
    years = 1950L,
    data = list(
      cell_polity = .tp_hist_cell_polity(),
      wpp = wpp_1950,
      hyde = .tp_hist_hyde()
    )
  )
  testthat::expect_true(all(out_1950$method_population == "wpp"))
  testthat::expect_identical(attr(out_1950, "coverage")$pop_source, "wpp")
  testthat::expect_null(attr(out_1950, "coverage")$source_transition)
})

testthat::test_that("pop_source = 'historical_panel' builds 1940 cleanly and keeps 1950 bit-for-bit identical to 'wpp' (#1827)", {
  # Simulate the 1949 -> 1950 polity-coverage step (163 -> 207 in real data):
  # in 1949 only Spain is in the historical panel while France is absent; in
  # 1950 WPP carries both Spain and France.
  hist_pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1940L, "ESP-1800-2025", 25.9e6,
    1940L, "FRA-1919-2025", 41.3e6,
    1949L, "ESP-1800-2025", 27.6e6
  )
  wpp_1950 <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1950L, "ESP-1800-2025", 28.0e6,
    1950L, "FRA-1919-2025", 41.8e6
  )

  # Pure pre-1950 build (1940): conserves each polity's historical total and
  # never reads WPP.
  out_1940 <- whep::build_total_population_grid(
    years = 1940L,
    pop_source = "historical_panel",
    data = list(
      cell_polity = .tp_hist_cell_polity(),
      population = hist_pop,
      hyde = .tp_hist_hyde()
    )
  )
  testthat::expect_true(all(out_1940$method_population == "historical_panel"))
  totals_1940 <- out_1940 |>
    dplyr::summarise(pop = sum(.data$population), .by = "polity_code") |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(totals_1940$pop, c(25.9e6, 41.3e6), tolerance = 1e-12)
  cov_1940 <- attr(out_1940, "coverage")
  testthat::expect_identical(cov_1940$pop_source, "historical_panel")
  testthat::expect_null(cov_1940$source_transition)

  # Crossing 1949 -> 1950: logs transition note, warns about France missing in
  # 1949, stamps historical_panel for 1949 and wpp for 1950, and keeps 1950
  # bit-for-bit identical to pop_source = "wpp".
  testthat::expect_message(
    testthat::expect_warning(
      out_seam <- whep::build_total_population_grid(
        years = c(1949L, 1950L),
        pop_source = "historical_panel",
        data = list(
          cell_polity = .tp_hist_cell_polity(),
          wpp = wpp_1950,
          population = hist_pop,
          hyde = .tp_hist_hyde()
        )
      ),
      "no national population total"
    ),
    "Population source switches"
  )

  row_1949 <- dplyr::filter(out_seam, .data$year == 1949L)
  row_1950 <- dplyr::filter(out_seam, .data$year == 1950L)
  testthat::expect_true(all(row_1949$method_population == "historical_panel"))
  testthat::expect_true(all(row_1950$method_population == "wpp"))
  testthat::expect_equal(sum(row_1949$population), 27.6e6, tolerance = 1e-12)

  ref_1950 <- whep::build_total_population_grid(
    years = 1950L,
    pop_source = "wpp",
    data = list(
      cell_polity = .tp_hist_cell_polity(),
      wpp = wpp_1950,
      hyde = .tp_hist_hyde()
    )
  )
  attr(row_1950, "coverage") <- NULL
  attr(ref_1950, "coverage") <- NULL
  testthat::expect_identical(row_1950, ref_1950)

  cov_seam <- attr(out_seam, "coverage")
  testthat::expect_identical(cov_seam$source_transition$pre_year, 1949L)
  testthat::expect_identical(cov_seam$source_transition$post_year, 1950L)
  testthat::expect_identical(cov_seam$source_transition$pre_polities, 1L)
  testthat::expect_identical(cov_seam$source_transition$post_polities, 2L)
  testthat::expect_identical(cov_seam$source_transition$polity_step, 1L)
  testthat::expect_identical(cov_seam$source_transition$added_polities, 1L)
  testthat::expect_identical(cov_seam$source_transition$dropped_polities, 0L)
  testthat::expect_identical(
    cov_seam$unmatched_hyde$polity_code,
    "FRA-1919-2025"
  )
  testthat::expect_identical(nrow(cov_seam$by_year_coverage), 2L)
})

testthat::test_that("uncovered_polities = 'abort' stops loudly on 1949 coverage gap and missing pre-1950 years abort (#1827)", {
  hist_pop <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1949L, "ESP-1800-2025", 27.6e6
  )
  wpp_1950 <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1950L, "ESP-1800-2025", 28.0e6,
    1950L, "FRA-1919-2025", 41.8e6
  )

  # France has HYDE population in 1949 but no row in hist_pop.
  testthat::expect_error(
    suppressMessages(whep::build_total_population_grid(
      years = c(1949L, 1950L),
      pop_source = "historical_panel",
      uncovered_polities = "abort",
      data = list(
        cell_polity = .tp_hist_cell_polity(),
        wpp = wpp_1950,
        population = hist_pop,
        hyde = .tp_hist_hyde()
      )
    )),
    class = "whep_total_population_uncovered_polities"
  )

  # Year 1940 absent from hist_pop still aborts with uncovered year class.
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 1940L,
      pop_source = "historical_panel",
      data = list(
        cell_polity = .tp_hist_cell_polity(),
        population = hist_pop,
        hyde = .tp_hist_hyde()
      )
    ),
    class = "whep_total_population_uncovered"
  )
})

testthat::test_that("build_total_population_grid caches brackets with exact conservation and restricted provenance", {
  cp <- tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0,
    -0.25, 39.25, "ESP-1800-2025", 0.6,
    -0.25, 39.25, "FRA-1919-2025", 0.4,
    2.25,  48.75, "FRA-1919-2025", 1.0
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 1960L, 100,
    -0.25, 39.25, 1960L, 200,
    2.25,  48.75, 1960L, 300,
    -3.75, 40.25, 1970L, 160,
    -0.25, 39.25, 1970L, 240,
    2.25,  48.75, 1970L, 400
  )
  yrs <- c(1960L, 1962L, 1965L, 1968L, 1970L, 1972L)
  wpp <- tidyr::expand_grid(
    year = yrs,
    polity_code = c("ESP-1800-2025", "FRA-1919-2025")
  ) |>
    dplyr::mutate(
      population = ifelse(polity_code == "ESP-1800-2025", 3.0e7, 5.0e7)
    )
  wpp_res <- whep::whep_carry_access(
    dplyr::mutate(wpp, data_access = "restricted")
  )

  out <- suppressMessages(whep::build_total_population_grid(
    years = yrs,
    data = list(cell_polity = cp, hyde = hyde, wpp = wpp_res)
  ))
  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  testthat::expect_null(
    attr(
      attr(out, "coverage")$by_year_coverage,
      ".internal.selfref",
      exact = TRUE
    )
  )
  sums <- dplyr::summarise(
    out,
    total = sum(.data$population),
    .by = c("year", "polity_code")
  ) |>
    dplyr::left_join(wpp, by = c("year", "polity_code"))
  testthat::expect_equal(sums$total, sums$population, tolerance = 1e-12)
})

testthat::test_that("input guards abort on bad years, missing inputs, NA keys, and empty hyde_dir", {
  cp_pol <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 2000L, 1000
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "ESP-1800-2025", 4e7
  )

  # Empty, NA, and non-numeric years abort cleanly.
  testthat::expect_error(
    whep::build_total_population_grid(
      years = integer(0L),
      data = list(cell_polity = cp_pol, hyde = hyde, wpp = wpp)
    ),
    "years"
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = c(2000L, NA_integer_),
      data = list(cell_polity = cp_pol, hyde = hyde, wpp = wpp)
    ),
    "whole"
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = "2000",
      data = list(cell_polity = cp_pol, hyde = hyde, wpp = wpp)
    ),
    "whole"
  )

  # Duplicate and unsorted years are deduplicated and sorted.
  out_dup_yr <- whep::build_total_population_grid(
    years = c(2010L, 2000L, 2010L),
    data = list(
      cell_polity = cp_pol,
      hyde = dplyr::bind_rows(
        hyde,
        dplyr::mutate(hyde, year = 2010L)
      ),
      wpp = dplyr::bind_rows(
        wpp,
        dplyr::mutate(wpp, year = 2010L, population = 4.6e7)
      )
    )
  )
  testthat::expect_identical(out_dup_yr$year, c(2000L, 2010L))

  # Missing cell_polity aborts.
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 2000L,
      data = list(hyde = hyde, wpp = wpp)
    ),
    "cell_polity"
  )

  # NA keys in polity_code (all-NA and partial-NA) or area_code abort loudly.
  cp_all_na <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    -3.75, 40.25, NA_character_
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 2000L,
      data = list(cell_polity = cp_all_na, hyde = hyde, wpp = wpp)
    ),
    class = "whep_missing_polity_key"
  )
  cp_part_na <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    -3.75, 40.25, "ESP-1800-2025",
    -0.25, 42.75, NA_character_
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 2000L,
      data = list(cell_polity = cp_part_na, hyde = hyde, wpp = wpp)
    ),
    "missing value"
  )
  cp_na_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code,
    -3.75, 40.25, NA_integer_
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 2000L,
      data = list(cell_polity = cp_na_area, hyde = hyde, wpp = wpp)
    ),
    "missing value"
  )

  # Empty hyde_dir without archives aborts.
  empty_dir <- withr::local_tempdir()
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 2000L,
      hyde_dir = empty_dir,
      data = list(cell_polity = cp_pol, wpp = wpp)
    ),
    "No HYDE"
  )

  # Missing required columns in data$hyde, data$wpp, and data$population abort.
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 2000L,
      data = list(
        cell_polity = cp_pol,
        hyde = dplyr::select(hyde, -"popc"),
        wpp = wpp
      )
    ),
    "popc"
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 2000L,
      data = list(
        cell_polity = cp_pol,
        hyde = hyde,
        wpp = dplyr::select(wpp, -"population")
      )
    ),
    "population"
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 1940L,
      pop_source = "historical_panel",
      data = list(
        cell_polity = cp_pol,
        hyde = dplyr::mutate(hyde, year = 1940L),
        population = tibble::tibble(year = 1940L, polity_code = "ESP-1800-2025")
      )
    ),
    "population"
  )
})

testthat::test_that("uncovered_polities = 'abort' covers unplaced-only, both-gaps, and clean pass", {
  cp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0,
    2.25,  46.25, "FRA-1919-2025", 1.0
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 2000L, 3000,
    2.25,  46.25, 2000L, 5000
  )
  wpp_clean <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "ESP-1800-2025", 4e7,
    2000L, "FRA-1919-2025", 6e7
  )

  # Clean match passes without error under uncovered_polities = "abort".
  ok <- whep::build_total_population_grid(
    years = 2000L,
    uncovered_polities = "abort",
    data = list(cell_polity = cp, hyde = hyde, wpp = wpp_clean)
  )
  testthat::expect_equal(sum(ok$population), 1e8, tolerance = 1e-12)

  # Unplaced-only gap aborts with classed error.
  wpp_extra <- dplyr::bind_rows(
    wpp_clean,
    tibble::tibble(
      year = 2000L,
      polity_code = "MDV-1800-2025",
      population = 3e5
    )
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 2000L,
      uncovered_polities = "abort",
      data = list(cell_polity = cp, hyde = hyde, wpp = wpp_extra)
    ),
    class = "whep_total_population_uncovered_polities"
  )

  # Both unplaced and unmatched_hyde present aborts and mentions both.
  wpp_both <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "ESP-1800-2025", 4e7,
    2000L, "MDV-1800-2025", 3e5
  )
  testthat::expect_error(
    whep::build_total_population_grid(
      years = 2000L,
      uncovered_polities = "abort",
      data = list(cell_polity = cp, hyde = hyde, wpp = wpp_both)
    ),
    class = "whep_total_population_uncovered_polities"
  )
})

testthat::test_that("mocked readers drive default wpp, historical_panel, and modern support offline", {
  cp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    -3.75, 40.25, "ESP-1800-2025",
    -0.25, 42.75, "ESP-1800-2025"
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 1940L, 3000,
    -0.25, 42.75, 1940L, 1000,
    -3.75, 40.25, 1950L, 2000,
    -0.25, 42.75, 1950L, 2000
  )
  mock_wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1950L, "ESP-1800-2025", 28e6
  )
  mock_hist <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1940L, "ESP-1800-2025", 25.9e6
  )

  testthat::local_mocked_bindings(
    read_wpp_population = function(years, by = "total") mock_wpp,
    read_population = function(years) mock_hist,
    .package = "whep"
  )

  # Default wpp path omits data$wpp and invokes read_wpp_population().
  out_wpp <- whep::build_total_population_grid(
    years = 1950L,
    data = list(cell_polity = cp, hyde = hyde)
  )
  testthat::expect_equal(sum(out_wpp$population), 28e6, tolerance = 1e-12)
  testthat::expect_true(all(out_wpp$method_population == "wpp"))

  # historical_panel crossing 1940 -> 1950 invokes both mocked readers.
  out_panel <- suppressMessages(whep::build_total_population_grid(
    years = c(1940L, 1950L),
    pop_source = "historical_panel",
    data = list(cell_polity = cp, hyde = hyde)
  ))
  by_yr <- dplyr::summarise(
    out_panel,
    pop = sum(.data$population),
    .by = c("year", "method_population")
  ) |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(by_yr$pop, c(25.9e6, 28e6), tolerance = 1e-12)
  testthat::expect_identical(
    by_yr$method_population,
    c("historical_panel", "wpp")
  )
  testthat::expect_match(
    attr(out_panel, "coverage")$level_source,
    "read_population\\(\\).*read_wpp_population"
  )

  # historical_panel on 1950+ only must NOT call read_population().
  testthat::local_mocked_bindings(
    read_population = function(years) {
      cli::cli_abort("should not call read_population for 1950+")
    },
    .package = "whep"
  )
  out_post <- whep::build_total_population_grid(
    years = 1950L,
    pop_source = "historical_panel",
    data = list(cell_polity = cp, hyde = hyde)
  )
  testthat::expect_true(all(out_post$method_population == "wpp"))
  testthat::expect_null(attr(out_post, "coverage")$source_transition)
  testthat::expect_match(
    attr(out_post, "coverage")$level_source,
    "UN WPP 2024"
  )

  # .tp_read_modern_support() uses read_polycell_support() when hyde is NULL
  # and returns NULL cleanly if the reader errors.
  toy_sup <- tibble::tibble(lon = 1, lat = 2, polity_code = "ESP-1800-2025")
  testthat::local_mocked_bindings(
    read_polycell_support = function() toy_sup,
    .package = "whep"
  )
  testthat::expect_identical(
    whep:::.tp_read_modern_support(list(wpp = mock_wpp)),
    toy_sup
  )
  testthat::local_mocked_bindings(
    read_polycell_support = function() cli::cli_abort("offline"),
    .package = "whep"
  )
  testthat::expect_null(
    whep:::.tp_read_modern_support(list(wpp = mock_wpp))
  )
})

testthat::test_that("data.table inputs are never mutated and duplicate cells/empty edge cases behave cleanly", {
  cp_dt <- data.table::data.table(
    lon = c(-3.75, -0.25),
    lat = c(40.25, 42.75),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    polity_frac = c(1.0, 1.0)
  )
  hyde_dt <- data.table::data.table(
    lon = c(-3.75, -0.25),
    lat = c(40.25, 42.75),
    year = c(2000L, 2000L),
    popc = c(3000, 1000)
  )
  wpp_dt <- data.table::data.table(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    population = 4e7
  )
  snap_in <- serialize(list(cp_dt, hyde_dt, wpp_dt), NULL)

  out_dt <- whep::build_total_population_grid(
    years = 2000L,
    data = list(cell_polity = cp_dt, hyde = hyde_dt, wpp = wpp_dt)
  )
  testthat::expect_identical(
    serialize(list(cp_dt, hyde_dt, wpp_dt), NULL),
    snap_in
  )
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(out_dt$population, c(3e7, 1e7), tolerance = 1e-12)

  # Duplicate (lon, lat, polity_code) rows sum polity_frac cleanly.
  cp_dup <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 0.3,
    -3.75, 40.25, "ESP-1800-2025", 0.7,
    -0.25, 42.75, "ESP-1800-2025", 1.0
  )
  out_dup <- whep::build_total_population_grid(
    years = 2000L,
    data = list(cell_polity = cp_dup, hyde = hyde_dt, wpp = wpp_dt)
  )
  testthat::expect_equal(nrow(out_dup), 2L)
  testthat::expect_equal(out_dup$population, c(3e7, 1e7), tolerance = 1e-12)

  # 0-row cell_polity warns unplaced and returns schema-complete 0-row tibble.
  cp_zero <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    polity_frac = numeric()
  )
  testthat::expect_warning(
    out_zero_cp <- whep::build_total_population_grid(
      years = 2000L,
      data = list(cell_polity = cp_zero, hyde = hyde_dt, wpp = wpp_dt)
    ),
    "no HYDE population pattern"
  )
  testthat::expect_equal(nrow(out_zero_cp), 0L)
  cov_z <- attr(out_zero_cp, "coverage")
  testthat::expect_equal(cov_z$by_year_coverage$placed_population, 0)
  testthat::expect_identical(cov_z$by_year_coverage$n_unplaced_polities, 1L)

  # All-zero HYDE popc yields 0 rows and reports WPP total as unplaced.
  hyde_zero <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 2000L, 0,
    -0.25, 42.75, 2000L, 0
  )
  testthat::expect_warning(
    out_zero_h <- whep::build_total_population_grid(
      years = 2000L,
      data = list(cell_polity = cp_dt, hyde = hyde_zero, wpp = wpp_dt)
    ),
    "no HYDE population pattern"
  )
  testthat::expect_equal(nrow(out_zero_h), 0L)

  # Zero WPP population produces 0 rows without spurious unplaced warning.
  wpp_zero <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "ESP-1800-2025", 0
  )
  testthat::expect_silent(
    out_zero_w <- whep::build_total_population_grid(
      years = 2000L,
      data = list(cell_polity = cp_dt, hyde = hyde_dt, wpp = wpp_zero)
    )
  )
  testthat::expect_equal(nrow(out_zero_w), 0L)
  testthat::expect_equal(nrow(attr(out_zero_w, "coverage")$unplaced), 0L)

  # Helper 0-row contracts: .tp_interpolate_shares() and .tp_snapshot_shares().
  empty_plan <- tibble::tibble(
    year = integer(),
    lower = integer(),
    upper = integer(),
    weight = numeric(),
    status = character()
  )
  res_empty_int <- whep:::.tp_interpolate_shares(empty_plan, list())
  testthat::expect_equal(nrow(res_empty_int$shares), 0L)
  testthat::expect_equal(nrow(res_empty_int$gaps), 0L)
  res_no_ov <- whep:::.tp_snapshot_shares(
    tibble::tibble(lon = 90.25, lat = 10.25, year = 2000L, pop = 100),
    tibble::tibble(
      lon = -3.75,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      polity_frac = 1
    )
  )
  testthat::expect_equal(nrow(res_no_ov), 0L)
})

testthat::test_that("mixed modern/fallback union placement, direct+union merge, and modern share gaps conserve mass", {
  # USSR (F228-1945-1991) receives:
  # - RUS-1991-2014 via modern_territory (present at 1960 snapshot only -> share gap)
  # - UKR-1991-2014 via union_pool (absent from modern_cell_polity)
  # - direct F228-1945-1991 row in WPP (merged with union rows in .tp_merge_placed)
  cp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~polity_frac,
    37.75, 55.75, "F228-1945-1991", 1.0,
    30.75, 50.25, "F228-1945-1991", 1.0
  )
  mod_flat <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    37.75, 55.75, "RUS-1991-2014"
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    37.75, 55.75, 1960L, 600,
    30.75, 50.25, 1960L, 400,
    37.75, 55.75, 1970L, 0,
    30.75, 50.25, 1970L, 1000
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,     ~population,
    1965L, "RUS-1991-2014",  120e6,
    1965L, "UKR-1991-2014",   40e6,
    1965L, "F228-1945-1991",  10e6
  )

  testthat::expect_warning(
    out <- whep::build_total_population_grid(
      years = 1965L,
      data = list(
        cell_polity = cp,
        modern_cell_polity = mod_flat,
        wpp = wpp,
        hyde = hyde
      )
    ),
    "renormalised"
  )

  # Total USSR mass equals exact sum of RUS + UKR + direct USSR WPP totals.
  testthat::expect_equal(sum(out$population), 170e6, tolerance = 1e-12)
  testthat::expect_equal(nrow(out), 2L)
  cov <- attr(out, "coverage")
  testthat::expect_equal(nrow(cov$unplaced), 0L)
  testthat::expect_setequal(
    cov$lineage_placed$placement_method,
    c("modern_territory", "union_pool")
  )
  testthat::expect_true("RUS-1991-2014" %in% cov$share_gaps$polity_code)

  # Direct helper checks for .tp_map_modern_one() multi-step successor and
  # routed-part edge selection (with and without end_yrs).
  pol_tbl <- whep:::.tp_polities_table()
  rpe <- whep:::.routed_part_edges()
  testthat::expect_identical(
    whep:::.tp_map_modern_one(
      "AFG-1800-1893",
      avail = c("AFG-1919-2025"),
      end_yrs = c(2025L),
      pol_tbl = pol_tbl,
      rpe = rpe
    ),
    "AFG-1919-2025"
  )
  testthat::expect_identical(
    whep:::.tp_map_modern_one(
      "ISR-RA-1967-2025",
      avail = c("ISR-1967-1979", "ISR-1979-2025"),
      end_yrs = c(1979L, 2025L),
      pol_tbl = pol_tbl,
      rpe = rpe
    ),
    "ISR-1979-2025"
  )
  testthat::expect_identical(
    whep:::.tp_map_modern_one(
      "ISR-RA-1967-2025",
      avail = c("ISR-1967-1979", "ISR-1979-2025"),
      end_yrs = NULL,
      pol_tbl = pol_tbl,
      rpe = rpe
    ),
    "ISR-1979-2025"
  )
  testthat::expect_true(is.na(whep:::.tp_map_modern_one(
    "NONEXISTENT-1900-2000",
    avail = c("ESP-1800-2025"),
    end_yrs = c(2025L),
    pol_tbl = pol_tbl,
    rpe = rpe
  )))

  # .tp_modern_from_intervals() edge cases: empty raw, no match, zero land area.
  empty_int <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    start_year = integer(),
    end_year = integer(),
    land_area_ha = numeric()
  )
  testthat::expect_null(
    whep:::.tp_modern_from_intervals(empty_int, "RUS-1991-2014", pol_tbl)
  )
  zero_land <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~land_area_ha,
    37.75, 55.75, "RUS-1991-2014", 1991L,       2014L,     0
  )
  testthat::expect_equal(
    nrow(whep:::.tp_modern_from_intervals(zero_land, "RUS-1991-2014", pol_tbl)),
    0L
  )
})

testthat::test_that("polity_validity modes and restricted provenance propagate across every injected input", {
  # polity_validity = "flag" and "drop" on legacy area_code out-of-span pair:
  # South Sudan (277L -> SSD-2011-2025) did not exist in 2000, while Spain
  # (203L -> ESP-1800-2025) did.
  cp_leg <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~polity_frac,
    -3.75, 40.25, 203L,       1.0,
    31.25, 7.25,  277L,       1.0
  )
  hyde_2000 <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 2000L, 3000,
    31.25, 7.25,  2000L, 1000
  )
  wpp_2000_leg <- tibble::tribble(
    ~year, ~area_code, ~population,
    2000L, 203L,       4e7,
    2000L, 277L,       6e6
  )

  testthat::expect_warning(
    out_flag <- whep::build_total_population_grid(
      years = 2000L,
      polity_validity = "flag",
      data = list(cell_polity = cp_leg, hyde = hyde_2000, wpp = wpp_2000_leg)
    ),
    "reporting_polity_out_of_span"
  )
  testthat::expect_true("reporting_polity_out_of_span" %in% names(out_flag))
  testthat::expect_false(
    out_flag$reporting_polity_out_of_span[out_flag$area_code == 203L]
  )
  testthat::expect_true(
    out_flag$reporting_polity_out_of_span[out_flag$area_code == 277L]
  )

  testthat::expect_warning(
    out_drop <- whep::build_total_population_grid(
      years = 2000L,
      polity_validity = "drop",
      data = list(cell_polity = cp_leg, hyde = hyde_2000, wpp = wpp_2000_leg)
    ),
    "dropped"
  )
  testthat::expect_identical(out_drop$area_code, 203L)

  # Restricted provenance propagates from each injected input slot.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  cp_esp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0
  )
  hyde_esp <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 2000L, 3000
  )
  hyde_1900 <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 1900L, 3000
  )
  wpp_esp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "ESP-1800-2025", 4e7
  )
  pop_res <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~population,
      1900L, "ESP-1800-2025", 18.6e6
    ),
    tag
  )
  cp_res <- whep::whep_carry_access(cp_esp, tag)
  hyde_res <- whep::whep_carry_access(hyde_esp, tag)
  mod_res <- whep::whep_carry_access(
    tibble::tribble(~lon, ~lat, ~polity_code, -3.75, 40.25, "ESP-1800-2025"),
    tag
  )

  out_from_cp <- whep::build_total_population_grid(
    2000L,
    data = list(cell_polity = cp_res, hyde = hyde_esp, wpp = wpp_esp)
  )
  out_from_hyde <- whep::build_total_population_grid(
    2000L,
    data = list(cell_polity = cp_esp, hyde = hyde_res, wpp = wpp_esp)
  )
  out_from_pop <- whep::build_total_population_grid(
    1900L,
    pop_source = "historical_panel",
    data = list(cell_polity = cp_esp, hyde = hyde_1900, population = pop_res)
  )
  out_from_mod <- whep::build_total_population_grid(
    2000L,
    data = list(
      cell_polity = cp_esp,
      hyde = hyde_esp,
      wpp = wpp_esp,
      modern_cell_polity = mod_res
    )
  )
  for (tbl in list(out_from_cp, out_from_hyde, out_from_pop, out_from_mod)) {
    testthat::expect_s3_class(tbl, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
  }
})

testthat::test_that("restricted provenance propagates from internal wpp, population, and modern support readers", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  cp_esp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0
  )
  hyde_span <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 1940L, 1000,
    -3.75, 40.25, 1950L, 1000
  )
  wpp_pub <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1950L, "ESP-1800-2025", 28e6
  )
  pop_pub <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1940L, "ESP-1800-2025", 25.9e6
  )
  wpp_res <- whep::whep_carry_access(wpp_pub, tag)
  pop_res <- whep::whep_carry_access(pop_pub, tag)

  testthat::local_mocked_bindings(
    read_wpp_population = function(years, by = "total") wpp_res,
    read_population = function(years) pop_pub,
    .package = "whep"
  )
  out_int_wpp <- whep::build_total_population_grid(
    years = 1950L,
    data = list(cell_polity = cp_esp, hyde = hyde_span)
  )
  testthat::expect_s3_class(out_int_wpp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_int_wpp), "restricted")

  out_mix_wpp <- suppressMessages(whep::build_total_population_grid(
    years = c(1940L, 1950L),
    pop_source = "historical_panel",
    data = list(cell_polity = cp_esp, hyde = hyde_span)
  ))
  testthat::expect_s3_class(out_mix_wpp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_mix_wpp), "restricted")

  testthat::local_mocked_bindings(
    read_wpp_population = function(years, by = "total") wpp_pub,
    read_population = function(years) pop_res,
    .package = "whep"
  )
  out_int_pop <- whep::build_total_population_grid(
    years = 1940L,
    pop_source = "historical_panel",
    data = list(cell_polity = cp_esp, hyde = hyde_span)
  )
  testthat::expect_s3_class(out_int_pop, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_int_pop), "restricted")

  cp_ussr <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~polity_frac,
    37.75, 55.75, "F228-1945-1991", 1.0,
    30.75, 50.25, "F228-1945-1991", 1.0
  )
  hyde_ussr <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    37.75, 55.75, 1960L, 600,
    30.75, 50.25, 1960L, 400
  )
  wpp_ussr <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1960L, "RUS-1991-2014", 120e6
  )
  mod_res <- whep::whep_carry_access(
    tibble::tribble(~lon, ~lat, ~polity_code, 37.75, 55.75, "RUS-1991-2014"),
    tag
  )
  testthat::local_mocked_bindings(
    read_wpp_population = function(years, by = "total") wpp_ussr,
    read_polycell_support = function() mod_res,
    .package = "whep"
  )
  out_int_mod <- whep::build_total_population_grid(
    years = 1960L,
    data = list(cell_polity = cp_ussr, hyde = hyde_ussr)
  )
  testthat::expect_s3_class(out_int_mod, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_int_mod), "restricted")
  testthat::expect_equal(sum(out_int_mod$population), 120e6, tolerance = 1e-12)
})

testthat::test_that("NA and Inf HYDE popc cells preserve valid sibling cells and polity totals", {
  cp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0,
    -0.25, 42.75, "ESP-1800-2025", 1.0,
    1.25,  41.25, "ESP-1800-2025", 1.0
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "ESP-1800-2025", 4e7
  )
  for (bad_val in c(NA_real_, Inf, -Inf, NaN, -50)) {
    hyde_bad <- tibble::tribble(
      ~lon,  ~lat,  ~year, ~popc,
      -3.75, 40.25, 2000L, 3000,
      -0.25, 42.75, 2000L, 1000,
      1.25,  41.25, 2000L, bad_val
    )
    testthat::expect_no_warning(
      out <- whep::build_total_population_grid(
        years = 2000L,
        data = list(cell_polity = cp, hyde = hyde_bad, wpp = wpp)
      )
    )
    testthat::expect_equal(nrow(out), 2L)
    testthat::expect_equal(
      out$population[order(out$lon)],
      c(3e7, 1e7),
      tolerance = 1e-12
    )
    testthat::expect_equal(nrow(attr(out, "coverage")$unplaced), 0L)
  }

  # All-NA/Inf polity still reports unplaced cleanly with 0 output rows.
  hyde_all_bad <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 2000L, NA_real_,
    -0.25, 42.75, 2000L, Inf,
    1.25,  41.25, 2000L, NaN
  )
  testthat::expect_warning(
    out_none <- whep::build_total_population_grid(
      years = 2000L,
      data = list(cell_polity = cp, hyde = hyde_all_bad, wpp = wpp)
    ),
    "no HYDE population pattern"
  )
  testthat::expect_equal(nrow(out_none), 0L)
})

testthat::test_that("NA and non-finite population rows are excluded from 1949-1950 seam counts", {
  cp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 1940L, 1000,
    -3.75, 40.25, 1950L, 1000
  )
  pop_pre <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1949L, "ESP-1800-2025", 28e6,
    1949L, "FRA-1919-2025", NA_real_,
    1949L, "ITA-1947-2025", Inf
  )
  wpp_post <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    1950L, "ESP-1800-2025", 28.1e6,
    1950L, "DEU-1949-1990", NA_real_
  )

  out <- suppressMessages(suppressWarnings(whep::build_total_population_grid(
    years = c(1949L, 1950L),
    pop_source = "historical_panel",
    data = list(
      cell_polity = cp,
      hyde = hyde,
      population = pop_pre,
      wpp = wpp_post
    )
  )))
  cov <- attr(out, "coverage")
  tr <- cov$source_transition
  testthat::expect_identical(tr$pre_polities, 1L)
  testthat::expect_identical(tr$post_polities, 1L)
  testthat::expect_identical(tr$polity_step, 0L)
  testthat::expect_identical(tr$added_polities, 0L)
  testthat::expect_identical(tr$dropped_polities, 0L)
  testthat::expect_identical(cov$by_year_coverage$n_level_polities, c(1L, 1L))
})

testthat::test_that("empty or all-NA HYDE snapshots abort cleanly without base min() warnings", {
  cp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0
  )
  wpp <- tibble::tribble(
    ~year, ~polity_code,    ~population,
    2000L, "ESP-1800-2025", 4e7
  )
  hyde_empty <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    popc = numeric()
  )
  hyde_na_yr <- tibble::tribble(
    ~lon,  ~lat,  ~year,       ~popc,
    -3.75, 40.25, NA_integer_, 1000
  )

  for (h in list(hyde_empty, hyde_na_yr)) {
    err <- testthat::expect_no_warning(
      tryCatch(
        whep::build_total_population_grid(
          years = 2000L,
          data = list(cell_polity = cp, hyde = h, wpp = wpp)
        ),
        error = identity
      )
    )
    testthat::expect_s3_class(err, "whep_total_population_uncovered")
    testthat::expect_false(grepl("Inf", conditionMessage(err), fixed = TRUE))
  }

  err_plan <- testthat::expect_no_warning(
    tryCatch(
      whep:::.tp_share_plan(2000L, integer(0L)),
      error = identity
    )
  )
  testthat::expect_s3_class(err_plan, "whep_total_population_uncovered")
  testthat::expect_false(grepl("Inf", conditionMessage(err_plan), fixed = TRUE))
})

testthat::test_that("build_total_population_grid rejects Inf and 32-bit overflow years", {
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ESP-1800-2025",
    polity_frac = 1
  )
  hyde <- tibble::tibble(lon = 0.25, lat = 0.25, year = 2000L, popc = 100)
  for (bad_yr in c(Inf, -Inf, 3e9, -3e9)) {
    testthat::expect_no_warning(testthat::expect_error(
      whep::build_total_population_grid(
        years = bad_yr,
        data = list(cell_polity = cp, hyde = hyde)
      ),
      "whole calendar years"
    ))
  }
})
