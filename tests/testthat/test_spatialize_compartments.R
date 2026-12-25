# S-A5 -- the anti-centroid guard.
#
# `.normalize_country_grid()` used to default a missing share to
# `cell_area_frac = 1`. The deployed `spatialize-country-grid` pin carries only
# (lon, lat, area_code), so a border cell went WHOLLY to one polity and every
# conservation check still passed, because a whole-cell share still sums the
# national total correctly (EA4). Turning that default into an abort is what
# makes the centroid convention mechanically detectable.

# A centroid-resolved crosswalk: the exact shape of the deployed pin.
.scg_centroid_grid <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code,
    0.25, 50.25, 1L,
    0.75, 50.25, 2L
  )
}

.scg_landuse_args <- function(country_grid) {
  list(
    country_areas = tibble::tibble(
      year = 2000L,
      area_code = 1L,
      item_prod_code = 15L,
      harvested_area_ha = 100
    ),
    crop_patterns = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      item_prod_code = 15L,
      harvest_fraction = 1
    ),
    gridded_cropland = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2000L,
      cropland_ha = 1000
    ),
    country_grid = country_grid
  )
}

.scg_livestock_args <- function(country_grid) {
  list(
    livestock_data = tibble::tibble(
      year = 2000L,
      area_code = 1L,
      species_group = "cattle",
      heads = 100
    ),
    gridded_pasture = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2000L,
      pasture_ha = 100,
      rangeland_ha = 0
    ),
    gridded_cropland = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2000L,
      cropland_ha = 100
    ),
    country_grid = country_grid
  )
}

testthat::test_that("a centroid-resolved grid is refused, not defaulted to 1", {
  testthat::expect_error(
    whep:::.normalize_country_grid(.scg_centroid_grid()),
    "carries no polity share"
  )
  testthat::expect_error(
    whep:::.normalize_country_grid(.scg_centroid_grid()),
    "cell_area_frac"
  )
  # Declaring the whole-cell convention is still allowed; only inferring it is
  # not, so the abort cannot be satisfied by accident.
  declared <- dplyr::mutate(.scg_centroid_grid(), cell_area_frac = 1)
  testthat::expect_equal(
    whep:::.normalize_country_grid(declared)$cell_area_frac,
    c(1, 1)
  )
})

testthat::test_that("both spatialization engines refuse a centroid grid", {
  # The regression test S-A5 names: the centroid crosswalk must fail at the
  # public entry points, not only in the helper.
  testthat::expect_error(
    do.call(
      whep::build_gridded_landuse,
      .scg_landuse_args(
        .scg_centroid_grid()
      )
    ),
    "carries no polity share"
  )
  testthat::expect_error(
    do.call(
      whep::build_gridded_livestock,
      .scg_livestock_args(
        .scg_centroid_grid()
      )
    ),
    "carries no polity share"
  )
  # Both run once the share is declared, so the abort is about the share and
  # not about some other property of the fixture.
  declared <- dplyr::mutate(.scg_centroid_grid(), cell_area_frac = 1)
  testthat::expect_equal(
    sum(
      do.call(
        whep::build_gridded_landuse,
        .scg_landuse_args(declared)
      )$rainfed_ha
    ),
    100
  )
  testthat::expect_equal(
    sum(
      do.call(
        whep::build_gridded_livestock,
        .scg_livestock_args(declared)
      )$heads
    ),
    100
  )
})

testthat::test_that("a land fraction is refused, never read as a share", {
  # AM-5 risk 7. `landfrac` was IN the alias list. It is the LPJmL/GADM land
  # fraction: one value per cell, identical for every polity in it, so reading
  # it as a share hands each polity of a border cell the same fraction and the
  # cell is delivered once per polity. Aborting on a MISSING share is not
  # enough if a different quantity can still be guessed at.
  grid <- dplyr::mutate(.scg_centroid_grid(), landfrac = c(0.4, 0.4))
  testthat::expect_error(
    whep:::.normalize_country_grid(grid),
    "not a polity share"
  )
  testthat::expect_error(whep:::.normalize_country_grid(grid), "landfrac")

  # The same grid carrying a real share is accepted, and the share is the one
  # that is used -- not the land fraction sitting beside it.
  ok <- whep:::.normalize_country_grid(
    dplyr::mutate(grid, polity_frac = c(0.25, 0.75))
  )
  testthat::expect_equal(ok$cell_area_frac, c(0.25, 0.75))

  # Every other land-fraction spelling is refused too, so one more producer
  # name cannot slip through as a share.
  purrr::walk(
    c("land_frac", "land_fraction", "cell_land_frac", "icwtr"),
    \(nm) {
      other <- .scg_centroid_grid()
      other[[nm]] <- c(0.4, 0.4)
      testthat::expect_error(
        whep:::.normalize_country_grid(other),
        "not a polity share",
        info = nm
      )
    }
  )
})

testthat::test_that("every accepted alias is honoured, with a fixed precedence", {
  purrr::walk(c("polity_frac", "area_frac", "country_frac"), \(nm) {
    grid <- .scg_centroid_grid()
    grid[[nm]] <- c(0.25, 0.75)
    testthat::expect_equal(
      whep:::.normalize_country_grid(grid)$cell_area_frac,
      c(0.25, 0.75),
      info = nm
    )
  })
  # An explicit `cell_area_frac` wins over any other spelling present.
  both <- .scg_centroid_grid()
  both$polity_frac <- c(0.1, 0.9)
  both$cell_area_frac <- c(0.25, 0.75)
  testthat::expect_equal(
    whep:::.normalize_country_grid(both)$cell_area_frac,
    c(0.25, 0.75)
  )
})

testthat::test_that("an NA or out-of-range share is refused", {
  # `NA` used to become 1 -- the same whole-cell gift as a missing column, one
  # row at a time.
  na_grid <- dplyr::mutate(
    .scg_centroid_grid(),
    cell_area_frac = c(0.5, NA_real_)
  )
  testthat::expect_error(
    whep:::.normalize_country_grid(na_grid),
    "used to become 1"
  )

  # An absolute area substituted for a normalised weight: the substitution C5
  # existed to detect, caught here by the range instead of by a 11% signal.
  area_grid <- dplyr::mutate(
    .scg_centroid_grid(),
    cell_area_frac = c(0.5, 3e5)
  )
  testthat::expect_error(
    whep:::.normalize_country_grid(area_grid),
    "absolute area"
  )
  neg <- dplyr::mutate(.scg_centroid_grid(), polity_frac = c(-0.2, 0.5))
  testthat::expect_error(
    whep:::.normalize_country_grid(neg),
    "outside"
  )

  # Float noise is still clamped rather than refused, so a measured producer
  # is not rejected for a 1e-16 overshoot.
  noisy <- dplyr::mutate(
    .scg_centroid_grid(),
    cell_area_frac = c(1 + 1e-12, -1e-12)
  )
  testthat::expect_equal(
    whep:::.normalize_country_grid(noisy)$cell_area_frac,
    c(1, 0)
  )
})

testthat::test_that("a compartment join refuses to degrade to lon/lat", {
  # S-A6. `intersect()` alone silently drops a missing compartment id and joins
  # on (lon, lat), which across a polycell grid is many-to-many.
  allocated <- tibble::tibble(
    polycell_id = "a",
    area_code = 1L,
    lon = 0.25,
    lat = 50.25
  )
  full <- dplyr::mutate(allocated, rf_capacity = 1)
  testthat::expect_equal(
    whep:::.compartment_join_cols(allocated, full, "allocated", "capacity"),
    c("polycell_id", "area_code", "lon", "lat")
  )
  testthat::expect_error(
    whep:::.compartment_join_cols(
      allocated,
      dplyr::select(full, -"polycell_id"),
      "allocated",
      "capacity"
    ),
    "many-to-many"
  )
  testthat::expect_error(
    whep:::.compartment_join_cols(
      allocated,
      dplyr::select(full, -"area_code"),
      "allocated",
      "capacity"
    ),
    "area_code"
  )
})

# Year resolution for a time-varying country grid.
#
# `.filter_country_grid_year()` is the compartment path's epoch resolver. It is
# dead for every crosswalk shipped today (none carries validity columns) and
# goes live the moment a producer emits `start_year`/`end_year`, so the
# convention has to be pinned before that happens, not after.
#
# Convention (DA-24): start bound INCLUSIVE, end bound EXCLUSIVE at a
# succession and INCLUSIVE at the open end.

# Two adjacent epochs of one polity in one cell, under each accepted column
# naming. `RUS-1991-2014` / `RUS-2014-2025` is the real shape being modelled.
.scg_epochs <- function(start_col, end_col) {
  grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_code, ~from, ~to,
    0.25, 0.25, 1L, "RUS-1991-2014", 1991L, 2014L,
    0.25, 0.25, 1L, "RUS-2014-2025", 2014L, 2025L
  )
  names(grid)[names(grid) == "from"] <- start_col
  names(grid)[names(grid) == "to"] <- end_col
  grid
}

.scg_column_pairs <- function() {
  list(
    c("valid_from", "valid_to"),
    c("start_year", "end_year"),
    c("from_year", "to_year")
  )
}

test_that("every validity-column naming is recognised as dynamic", {
  dynamic <- purrr::map_lgl(.scg_column_pairs(), \(pair) {
    whep:::.country_grid_is_dynamic(.scg_epochs(pair[[1L]], pair[[2L]]))
  })
  expect_true(all(dynamic))
  # Each validity column ALONE must also mark the grid dynamic. Testing only
  # matched pairs lets one name fall out of the list undetected, and a grid
  # carrying an end bound the resolver does not see is returned whole for every
  # year -- every polity live in every year, silently.
  alone <- purrr::map_lgl(
    c(unlist(.scg_column_pairs()), "year"),
    \(col) {
      grid <- tibble::tibble(lon = 0.25, lat = 0.25, area_code = 1L, x = 2014L)
      names(grid)[names(grid) == "x"] <- col
      whep:::.country_grid_is_dynamic(grid)
    }
  )
  expect_true(all(alone))
  expect_false(
    whep:::.country_grid_is_dynamic(tibble::tibble(lon = 0, lat = 0))
  )
})

test_that("a boundary year selects the successor epoch, under every naming", {
  purrr::walk(.scg_column_pairs(), \(pair) {
    grid <- .scg_epochs(pair[[1L]], pair[[2L]])
    at_boundary <- whep:::.filter_country_grid_year(grid, 2014)
    # An inclusive end bound returns BOTH rows here and double-counts the cell.
    expect_equal(nrow(at_boundary), 1L, info = pair[[2L]])
    expect_equal(at_boundary$polity_code, "RUS-2014-2025", info = pair[[2L]])

    expect_equal(
      whep:::.filter_country_grid_year(grid, 2013)$polity_code,
      "RUS-1991-2014",
      info = pair[[2L]]
    )
    # `start_year` stays inclusive.
    expect_equal(
      whep:::.filter_country_grid_year(grid, 1991)$polity_code,
      "RUS-1991-2014",
      info = pair[[2L]]
    )
    # DA-24: the successor's own end bound is the open end of this grid, so it
    # covers 2014-2025 inclusive rather than stopping a year short.
    expect_equal(
      whep:::.filter_country_grid_year(grid, 2025)$polity_code,
      "RUS-2014-2025",
      info = pair[[2L]]
    )
  })
})

test_that("no year resolves a cell-polity to more than one interval", {
  # Three consecutive epochs, two polities, one physical cell -- a polycell
  # partition. Compartment 3 carries the upstream shape that a bare "end_year
  # is the maximum" open-end test gets wrong: two OVERLAPPING intervals both
  # ending on the domain end, as `AGO-1816-2025` does beside `AGO-1975-2025`
  # in the shipped table. Only the later-starting one is open.
  # Asserted over EVERY year of the domain, not a probe year.
  grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_code, ~start_year, ~end_year,
    0.25, 0.25, 1L, "AAA-1900-1950", 1900L, 1950L,
    0.25, 0.25, 1L, "AAA-1950-1990", 1950L, 1990L,
    0.25, 0.25, 1L, "AAA-1990-2025", 1990L, 2025L,
    0.25, 0.25, 2L, "BBB-1900-1960", 1900L, 1960L,
    0.25, 0.25, 2L, "BBB-1960-2025", 1960L, 2025L,
    0.25, 0.25, 3L, "CCC-1900-2025", 1900L, 2025L,
    0.25, 0.25, 3L, "CCC-1975-2025", 1975L, 2025L
  )
  # 1900-1974: compartment 3 has one live interval; from 1975 the overlap is
  # upstream's and both are live, so the count is asserted per span.
  spans <- list(seq.int(1900L, 1974L), seq.int(1975L, 2024L))
  expected_rows <- c(3L, 4L)
  purrr::walk2(spans, expected_rows, \(years, n) {
    per_year <- purrr::map(years, \(yr) {
      sel <- whep:::.filter_country_grid_year(grid, yr)
      tibble::tibble(
        year = yr,
        n_rows = nrow(sel),
        n_polities = dplyr::n_distinct(sel$area_code)
      )
    }) |>
      purrr::list_rbind()
    expect_equal(unique(per_year$n_rows), n)
    expect_equal(unique(per_year$n_polities), 3L)
  })

  # Each epoch owns exactly its own half-open span.
  owned <- purrr::map_chr(seq.int(1900L, 2024L), \(yr) {
    sel <- whep:::.filter_country_grid_year(grid, yr)
    sel$polity_code[sel$area_code == 1L]
  })
  expect_equal(sum(owned == "AAA-1900-1950"), 50L)
  expect_equal(sum(owned == "AAA-1950-1990"), 40L)
  expect_equal(sum(owned == "AAA-1990-2025"), 35L)

  # DA-24: the open end is covered too, so the partition does not lose its last
  # year. Every compartment resolves, and the one carrying two intervals to the
  # domain end still resolves to exactly ONE -- the later-starting interval.
  at_end <- whep:::.filter_country_grid_year(grid, 2025L)
  expect_equal(nrow(at_end), 3L)
  expect_setequal(at_end$area_code, c(1L, 2L, 3L))
  expect_setequal(
    at_end$polity_code,
    c("AAA-1990-2025", "BBB-1960-2025", "CCC-1975-2025")
  )
  # Nothing beyond the open end.
  expect_equal(nrow(whep:::.filter_country_grid_year(grid, 2026L)), 0L)
})

test_that("the open end is the grid's own last year, not a hardcoded 2025", {
  # Coverage ending in 2000: 2000 is this grid's open end and 2025 is nothing.
  grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_code, ~start_year, ~end_year,
    0.25, 0.25, 1L, "AAA-1900-1950", 1900L, 1950L,
    0.25, 0.25, 1L, "AAA-1950-2000", 1950L, 2000L
  )
  expect_equal(
    whep:::.filter_country_grid_year(grid, 2000L)$polity_code,
    "AAA-1950-2000"
  )
  expect_equal(nrow(whep:::.filter_country_grid_year(grid, 2025L)), 0L)
  # The succession boundary stays exclusive: 1950 is the successor's alone.
  expect_equal(
    whep:::.filter_country_grid_year(grid, 1950L)$polity_code,
    "AAA-1950-2000"
  )

  # Extend the grid and 2000 closes again, the open end moving with the data.
  extended <- rbind(
    grid,
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      area_code = 1L,
      polity_code = "AAA-2000-2100",
      start_year = 2000L,
      end_year = 2100L
    )
  )
  expect_equal(
    whep:::.filter_country_grid_year(extended, 2000L)$polity_code,
    "AAA-2000-2100"
  )
  expect_equal(
    whep:::.filter_country_grid_year(extended, 2100L)$polity_code,
    "AAA-2000-2100"
  )
})

test_that("a later interval that ends earlier does not close the open end", {
  # The compartment-path twin of the same shape: a later-starting interval that
  # is long gone by the domain end succeeds nothing there, so the long interval
  # must still cover its terminal year rather than leaving a one-year hole.
  grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_code, ~start_year, ~end_year,
    0.25, 0.25, 1L, "AAA-1900-2025", 1900L, 2025L,
    0.25, 0.25, 1L, "AAA-1950-1980", 1950L, 1980L
  )
  expect_equal(
    whep:::.filter_country_grid_year(grid, 2024L)$polity_code,
    "AAA-1900-2025"
  )
  expect_equal(
    whep:::.filter_country_grid_year(grid, 2025L)$polity_code,
    "AAA-1900-2025"
  )
})

test_that("the open end is per compartment, not shared across the grid", {
  # Two cells whose intervals end on different years. Only the one reaching the
  # grid's coverage end is open; the other dissolves on its own end_year, so a
  # neighbouring cell's longer history cannot resurrect it.
  grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_code, ~start_year, ~end_year,
    0.25, 0.25, 1L, "AAA-1900-1990", 1900L, 1990L,
    0.75, 0.25, 2L, "BBB-1900-2025", 1900L, 2025L
  )
  at_1990 <- whep:::.filter_country_grid_year(grid, 1990L)
  expect_false("AAA-1900-1990" %in% at_1990$polity_code)
  expect_equal(at_1990$polity_code, "BBB-1900-2025")
  expect_equal(
    whep:::.filter_country_grid_year(grid, 2025L)$polity_code,
    "BBB-1900-2025"
  )
})

test_that("an open-ended or missing bound still resolves", {
  # Only a start column: everything from 1990 onwards.
  start_only <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~start_year,
    0.25, 0.25, 1L, 1990L
  )
  expect_equal(nrow(whep:::.filter_country_grid_year(start_only, 1989)), 0L)
  expect_equal(nrow(whep:::.filter_country_grid_year(start_only, 1990)), 1L)

  # Only an end column: everything up to and including 2014, which is this
  # grid's open end -- nothing succeeds the row, so DA-24 makes its terminal
  # year inclusive. 2015 is the assertion that keeps the alias list honest: a
  # name falling out of the resolver returns the grid whole for every year.
  purrr::walk(c("valid_to", "end_year", "to_year"), \(col) {
    end_only <- tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      area_code = 1L,
      x = 2014L
    )
    names(end_only)[names(end_only) == "x"] <- col
    expect_equal(
      nrow(whep:::.filter_country_grid_year(end_only, 2013)),
      1L,
      info = col
    )
    expect_equal(
      nrow(whep:::.filter_country_grid_year(end_only, 2014)),
      1L,
      info = col
    )
    expect_equal(
      nrow(whep:::.filter_country_grid_year(end_only, 2015)),
      0L,
      info = col
    )
  })
  # Likewise for each start-bound name alone.
  purrr::walk(c("valid_from", "start_year", "from_year"), \(col) {
    start_only <- tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      area_code = 1L,
      x = 1990L
    )
    names(start_only)[names(start_only) == "x"] <- col
    expect_equal(
      nrow(whep:::.filter_country_grid_year(start_only, 1989)),
      0L,
      info = col
    )
    expect_equal(
      nrow(whep:::.filter_country_grid_year(start_only, 1990)),
      1L,
      info = col
    )
  })

  # An NA end bound is open-ended, not a dissolved polity.
  na_end <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~start_year, ~end_year,
    0.25, 0.25, 1L, 1990L, NA_integer_
  )
  expect_equal(nrow(whep:::.filter_country_grid_year(na_end, 2500)), 1L)

  # An explicit `year` column takes precedence and is matched exactly.
  by_year <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year,
    0.25, 0.25, 1L, 2014L,
    0.25, 0.25, 1L, 2015L
  )
  expect_equal(whep:::.filter_country_grid_year(by_year, 2014)$year, 2014L)

  # A static grid is returned untouched.
  static <- tibble::tribble(
    ~lon, ~lat, ~area_code,
    0.25, 0.25, 1L
  )
  expect_equal(whep:::.filter_country_grid_year(static, 2014), static)
})

test_that("missing-reporter guard and compartment helpers work on pure polity_code", {
  fn <- whep:::.warn_grid_missing_reporters

  # Static pure polity_code grid
  national_static <- tibble::tribble(
    ~polity_code,    ~harvested_area_ha,
    "AAA-1900-2025", 100,
    "BBB-1900-2025", 250
  )
  grid_static <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AAA-1900-2025",
    cell_area_frac = 1
  )
  w_static <- testthat::capture_warnings(
    fn(national_static, grid_static, "harvested_area_ha", "ha")
  )
  expect_match(w_static, "1 polity in the national table", all = FALSE)
  expect_match(w_static, "BBB-1900-2025", all = FALSE)
  expect_match(w_static, "250 ha", all = FALSE)
  expect_no_warning(
    fn(national_static[1, ], grid_static, "harvested_area_ha", "ha")
  )

  # Year-aware pure polity_code grid (half-open intervals)
  grid_dyn <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year,
    10.25, 50.25, "SUN-1945-1991", 1945L,       1991L
  )
  national_dyn <- tibble::tribble(
    ~polity_code,    ~year, ~heads,
    "SUN-1945-1991", 1990L, 1000,
    "SUN-1945-1991", 1991L, 1500
  )
  w_dyn <- testthat::capture_warnings(
    fn(national_dyn, grid_dyn, "heads", "head")
  )
  expect_match(w_dyn, "polity_code, year", all = FALSE)
  expect_match(w_dyn, "SUN-1945-1991 in 1991", all = FALSE)
  expect_match(w_dyn, "1500", all = FALSE)
  expect_no_match(w_dyn, "1990")
  expect_no_warning(fn(national_dyn[1, ], grid_dyn, "heads", "head"))

  # .promote_reporting_polity promotes pure reporting_polity_code only
  rep_only <- tibble::tibble(
    reporting_polity_code = "AAA-1900-2025",
    year = 2000L
  )
  promoted <- whep:::.promote_reporting_polity(rep_only)
  expect_identical(promoted$polity_code, "AAA-1900-2025")
  legacy <- tibble::tibble(
    area_code = 1L,
    reporting_polity_code = "ARM-1991-2025",
    year = 2000L
  )
  expect_identical(whep:::.promote_reporting_polity(legacy), legacy)
})


testthat::test_that(".spatialize_to_bucket fast path matches reference on folded/NA/empty inputs and preserves restricted access", {
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(276L, 277L),
        polity_area_code = c(206L, 206L)
      )
    },
    .package = "whep"
  )
  inp <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~year, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 10.25, 276L,       2000L, 15L,             100,         10,
    0.25, 10.25, 277L,       2000L, 15L,             50,          5,
    0.75, 10.25, 276L,       2000L, 15L,             40,          2,
    1.25, 10.25, NA_integer_, 2000L, 15L,            20,          1
  )
  res <- whep:::.spatialize_to_bucket(inp, c("rainfed_ha", "irrigated_ha"))
  folded <- res[res$lon == 0.25, ]
  testthat::expect_identical(folded$area_code, 206L)
  testthat::expect_identical(folded$grid_area_code, "276+277")
  testthat::expect_equal(folded$rainfed_ha, 150, tolerance = 1e-12)
  testthat::expect_equal(folded$irrigated_ha, 15, tolerance = 1e-12)
  testthat::expect_identical(res$grid_area_code[res$lon == 0.75], "276")
  testthat::expect_identical(res$grid_area_code[res$lon == 1.25], "")

  restricted <- whep::whep_carry_access(
    dplyr::mutate(inp, data_access = "restricted")
  )
  res_r <- whep:::.spatialize_to_bucket(
    restricted,
    c("rainfed_ha", "irrigated_ha")
  )
  testthat::expect_identical(whep::whep_data_access(res_r), "restricted")

  empty_r <- whep:::.spatialize_to_bucket(
    restricted[0L, ],
    c("rainfed_ha", "irrigated_ha")
  )
  testthat::expect_identical(nrow(empty_r), 0L)
  testthat::expect_identical(whep::whep_data_access(empty_r), "restricted")
})

testthat::test_that(".normalize_country_grid validates pure polity_code, Inf/NaN shares, and level columns", {
  # Pure polity_code grid (no area_code), including 0-row schema
  pol_grid <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    polity_frac = c(0.4, 0.6)
  )
  norm_pol <- whep:::.normalize_country_grid(pol_grid)
  testthat::expect_equal(norm_pol$cell_area_frac, c(0.4, 0.6))
  testthat::expect_false("area_code" %in% names(norm_pol))
  testthat::expect_identical(
    nrow(whep:::.normalize_country_grid(pol_grid[0L, ])),
    0L
  )

  # Missing both polity_code and area_code, or missing lon/lat, aborts
  testthat::expect_error(
    whep:::.normalize_country_grid(
      tibble::tibble(lon = 0.25, lat = 50.25, cell_area_frac = 1)
    ),
    "polity_code"
  )
  testthat::expect_error(
    whep:::.normalize_country_grid(
      tibble::tibble(lon = 0.25, polity_code = "A", cell_area_frac = 1)
    ),
    "lat"
  )

  # Non-finite shares (Inf, -Inf, NaN) abort
  for (bad_val in c(Inf, -Inf, NaN)) {
    g_bad <- tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = "A",
      cell_area_frac = bad_val
    )
    testthat::expect_error(whep:::.normalize_country_grid(g_bad))
  }

  # Granted-depth level columns pass unchanged when valid, including all-NA
  # logical columns from parquet round-trips.
  lvl_ok <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    cell_area_frac = c(0.5, 0.5),
    level_polity_code = c("ESP-MD", "ESP-CT"),
    level = c(1L, 0L)
  )
  res_lvl <- whep:::.normalize_country_grid(lvl_ok)
  testthat::expect_identical(res_lvl$level_polity_code, c("ESP-MD", "ESP-CT"))
  testthat::expect_identical(res_lvl$level, c(1L, 0L))

  lvl_all_na <- dplyr::mutate(
    pol_grid,
    level_polity_code = NA,
    level = NA
  )
  res_na <- whep:::.normalize_country_grid(lvl_all_na)
  testthat::expect_true(is.logical(res_na$level_polity_code))
  testthat::expect_true(is.logical(res_na$level))

  # Invalid level_polity_code (factor, integer) and level (negative, fractional,
  # character, -Inf) abort cleanly.
  testthat::expect_error(
    whep:::.normalize_country_grid(
      dplyr::mutate(pol_grid, level_polity_code = factor(c("a", "b")))
    ),
    "level_polity_code"
  )
  testthat::expect_error(
    whep:::.normalize_country_grid(
      dplyr::mutate(pol_grid, level_polity_code = c(1L, 2L))
    ),
    "level_polity_code"
  )
  for (bad_lvl in list(c(-1, 0), c(0.5, 1), c("0", "1"), c(-Inf, 0))) {
    testthat::expect_error(
      whep:::.normalize_country_grid(dplyr::mutate(pol_grid, level = bad_lvl)),
      "containment depth"
    )
  }
})

testthat::test_that("compartment id/join helpers support native polity_code and level_polity_code", {
  tbl <- tibble::tibble(
    level_polity_code = "ESP-MD",
    polity_code = "ESP-1800-2025",
    cell_id = 1L,
    polycell_id = "pc1",
    lon = 0.25,
    lat = 50.25
  )
  # Fixed column order: polycell_id, cell_id, polity_code, level_polity_code
  testthat::expect_identical(
    whep:::.compartment_id_cols(tbl),
    c("polycell_id", "cell_id", "polity_code", "level_polity_code")
  )
  testthat::expect_identical(
    whep:::.compartment_cell_cols(tbl),
    c(
      "polycell_id",
      "cell_id",
      "polity_code",
      "level_polity_code",
      "lon",
      "lat"
    )
  )
  testthat::expect_error(
    whep:::.compartment_join_cols(
      tbl,
      dplyr::select(tbl, -"level_polity_code"),
      "x",
      "y"
    ),
    "level_polity_code"
  )
  testthat::expect_error(
    whep:::.compartment_join_cols(
      tbl,
      dplyr::select(tbl, -"polity_code"),
      "x",
      "y"
    ),
    "polity_code"
  )
})

testthat::test_that(".resolve_spatialize_area_key, .spatialize_apply_area_key, and .spatialize_to_bucket no-NA path conserve mass", {
  testthat::expect_identical(
    whep:::.resolve_spatialize_area_key(NULL),
    "grid"
  )
  testthat::expect_identical(
    whep:::.resolve_spatialize_area_key("grid"),
    "grid"
  )
  testthat::expect_identical(
    whep:::.resolve_spatialize_area_key("polity_area"),
    "polity_area"
  )
  testthat::expect_error(
    whep:::.resolve_spatialize_area_key("bogus"),
    "area_key"
  )

  warn_env <- new.env(parent = emptyenv())
  warn_env$called <- 0L
  testthat::local_mocked_bindings(
    .warn_cell_polity_off_bucket = function(x) {
      warn_env$called <- warn_env$called + 1L
      invisible(NULL)
    },
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(276L, 277L),
        polity_area_code = c(206L, 206L)
      )
    },
    .package = "whep"
  )

  # No-NA input exercises the has_na == FALSE fast path with duplicate raw
  # codes inside a folded bucket, a single folded row, and an unmapped code.
  inp <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~year, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 10.25, 276L,       2000L, 15L,             60,          6,
    0.25, 10.25, 276L,       2000L, 15L,             40,          4,
    0.25, 10.25, 277L,       2000L, 15L,             50,          5,
    0.75, 10.25, 277L,       2000L, 15L,             25,          2,
    1.25, 10.25, 724L,       2000L, 15L,             80,          8
  )

  grid_out <- whep:::.spatialize_apply_area_key(
    inp,
    "grid",
    c("rainfed_ha", "irrigated_ha")
  )
  testthat::expect_identical(grid_out, inp)
  testthat::expect_identical(warn_env$called, 1L)

  buck_out <- whep:::.spatialize_apply_area_key(
    inp,
    "polity_area",
    c("rainfed_ha", "irrigated_ha", "absent_col")
  )
  testthat::expect_null(attr(buck_out, ".internal.selfref"))
  testthat::expect_identical(nrow(buck_out), 3L)

  # Exact mass conservation across all numeric value columns
  testthat::expect_equal(sum(buck_out$rainfed_ha), sum(inp$rainfed_ha))
  testthat::expect_equal(sum(buck_out$irrigated_ha), sum(inp$irrigated_ha))

  mixed_row <- buck_out[buck_out$lon == 0.25, ]
  testthat::expect_identical(mixed_row$area_code, 206L)
  testthat::expect_identical(mixed_row$grid_area_code, "276+277")
  testthat::expect_equal(mixed_row$rainfed_ha, 150)

  single_row <- buck_out[buck_out$lon == 0.75, ]
  testthat::expect_identical(single_row$area_code, 206L)
  testthat::expect_identical(single_row$grid_area_code, "277")

  unmapped <- buck_out[buck_out$lon == 1.25, ]
  testthat::expect_identical(unmapped$area_code, 724L)
  testthat::expect_identical(unmapped$grid_area_code, "724")

  # Does not mutate a data.table caller input in place.
  dt_in <- data.table::as.data.table(inp)
  dt_copy <- data.table::copy(dt_in)
  whep:::.spatialize_to_bucket(dt_in, c("rainfed_ha", "irrigated_ha"))
  testthat::expect_identical(dt_in, dt_copy)
})

testthat::test_that(".warn_grid_missing_reporters handles legacy area_code, missing value_col, and 0-row inputs", {
  fn <- whep:::.warn_grid_missing_reporters

  # Legacy numeric static path sorts missing area_codes numerically (2 before 10)
  nat_leg <- tibble::tribble(
    ~area_code, ~harvested_area_ha,
    1L,         100,
    10L,        300,
    2L,         50
  )
  grid_leg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 1L,
    cell_area_frac = 1
  )
  w_leg <- testthat::capture_warnings(
    fn(nat_leg, grid_leg, "harvested_area_ha", "ha")
  )
  testthat::expect_match(w_leg, "2 reporting areas", all = FALSE)
  testthat::expect_match(w_leg, "350 ha", all = FALSE)
  testthat::expect_match(w_leg, "2 and 10", all = FALSE)

  # Absent value_col omits the stake string cleanly (static and year-aware)
  w_noval <- testthat::capture_warnings(
    fn(dplyr::select(nat_leg, "area_code"), grid_leg, "harvested_area_ha", "ha")
  )
  testthat::expect_match(w_noval, "2 reporting areas", all = FALSE)
  testthat::expect_no_match(w_noval, "carrying")

  grid_leg_dyn <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~start_year, ~end_year,
    0.25, 50.25, 1L,         1990L,       2000L,
    0.25, 50.25, 1L,         2000L,       2020L
  )
  nat_leg_dyn <- tibble::tribble(
    ~area_code, ~year, ~heads,
    1L,         1995L, 100,
    10L,        1995L, 50,
    2L,         1995L, 25
  )
  w_ldyn <- testthat::capture_warnings(
    fn(nat_leg_dyn, grid_leg_dyn, "heads", "head")
  )
  testthat::expect_match(w_ldyn, "2 \\(area_code, year\\) pairs", all = FALSE)
  testthat::expect_match(w_ldyn, "2 in 1995 \\(25\\)", all = FALSE)
  testthat::expect_match(w_ldyn, "10 in 1995 \\(50\\)", all = FALSE)

  w_ldyn_nv <- testthat::capture_warnings(
    fn(dplyr::select(nat_leg_dyn, -"heads"), grid_leg_dyn, "heads", "head")
  )
  testthat::expect_match(w_ldyn_nv, "2 in 1995", all = FALSE)

  # Zero-row national emits no warning on both static and year-aware grids.
  testthat::expect_no_warning(
    fn(nat_leg[0L, ], grid_leg, "harvested_area_ha", "ha")
  )
  testthat::expect_no_warning(
    fn(nat_leg_dyn[0L, ], grid_leg_dyn, "heads", "head")
  )
})

testthat::test_that(".filter_country_grid_year uses strict half-open intervals on native polity_code grids", {
  # Native polity_code grid (without area_code) excludes end_year even at the
  # terminal year of the grid (strict [start_year, end_year)).
  native_grid <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~start_year, ~end_year,
    0.25, 0.25, "RUS-1991-2014", 1991L,       2014L,
    0.25, 0.25, "RUS-2014-2025", 2014L,       2025L
  )
  testthat::expect_identical(
    whep:::.filter_country_grid_year(native_grid, 2013L)$polity_code,
    "RUS-1991-2014"
  )
  testthat::expect_identical(
    whep:::.filter_country_grid_year(native_grid, 2014L)$polity_code,
    "RUS-2014-2025"
  )
  testthat::expect_identical(
    whep:::.filter_country_grid_year(native_grid, 2024L)$polity_code,
    "RUS-2014-2025"
  )
  testthat::expect_identical(
    nrow(whep:::.filter_country_grid_year(native_grid, 2025L)),
    0L
  )

  # .compartment_interval_groups fallback when no grouping columns exist.
  no_cols <- tibble::tibble(polity_code = c("A", "B"))
  testthat::expect_identical(
    whep:::.compartment_interval_groups(no_cols),
    c("", "")
  )
})

testthat::test_that(".zero_pattern_underflow, .drop_uncompartmented_cells, and .build_base_grid_cp work cleanly", {
  testthat::expect_identical(whep:::.crop_pattern_signal_floor(), 1e-12)

  # Invalid floor aborts; floor <= 0 is a silent no-op.
  dt_base <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "FRA-1919-2025"),
    item_prod_code = c(15L, 15L, 15L),
    harvest_fraction = c(1e-20, 0.25, 1e-15)
  )
  for (bad_fl in list(NA_real_, "1e-12", c(0, 1))) {
    testthat::expect_error(
      whep:::.zero_pattern_underflow(data.table::copy(dt_base), floor = bad_fl),
      "pattern_signal_floor"
    )
  }
  testthat::expect_no_message(
    no_op <- whep:::.zero_pattern_underflow(
      data.table::copy(dt_base),
      floor = 0
    )
  )
  testthat::expect_equal(no_op$harvest_fraction, dt_base$harvest_fraction)

  # Underflow cells below floor are zeroed while signal >= floor stays intact,
  # informing with exact cell and emptied-pair counts.
  dt_uf <- data.table::copy(dt_base)
  msg <- testthat::capture_messages(
    res_uf <- whep:::.zero_pattern_underflow(dt_uf, floor = 1e-12)
  )
  testthat::expect_match(msg, "Zeroed 2", all = FALSE)
  testthat::expect_match(msg, "1 \\(country, crop\\) pair", all = FALSE)
  testthat::expect_equal(res_uf$harvest_fraction, c(0, 0.25, 0))

  # No-underflow table passes silently.
  dt_clean <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    harvest_fraction = 0.25
  )
  testthat::expect_no_message(
    whep:::.zero_pattern_underflow(dt_clean, floor = 1e-12)
  )

  # .drop_uncompartmented_cells aborts if a keyed row has NA cell_area_frac.
  bad_share_dt <- data.table::data.table(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    cell_area_frac = NA_real_
  )
  testthat::expect_error(
    whep:::.drop_uncompartmented_cells(bad_share_dt),
    "cell_area_frac"
  )

  # .build_base_grid_cp joins patterns, drops uncompartmented cells with
  # warning, zeroes NA/underflow harvest_fraction, attaches type_lookup, and
  # sets key (lon, lat).
  cg <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_frac,
    0.25, 50.25, "ESP-1800-2025", 1
  )
  cp <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L,             0.4,
    0.25, 50.25, 27L,             NA_real_,
    0.25, 50.25, 56L,             1e-20,
    9.75, 50.25, 15L,             0.8
  )
  tlu <- tibble::tribble(
    ~item_prod_code, ~luh2_type,
    15L,             "c3ann",
    27L,             "c3ann",
    56L,             "c4ann"
  )
  testthat::expect_warning(
    base_cp <- suppressMessages(
      whep:::.build_base_grid_cp(cg, cp, type_lookup = tlu)
    ),
    "in no polity compartment"
  )
  testthat::expect_identical(nrow(base_cp), 3L)
  testthat::expect_identical(data.table::key(base_cp), c("lon", "lat"))
  testthat::expect_equal(
    base_cp$harvest_fraction[order(base_cp$item_prod_code)],
    c(0.4, 0, 0)
  )
  testthat::expect_identical(
    base_cp$luh2_type[order(base_cp$item_prod_code)],
    c("c3ann", "c3ann", "c4ann")
  )
})

testthat::test_that("native polity crop key, grid time, and support validators enforce strict contracts", {
  nat_ok <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~harvested_area_ha,
    "ESP-1800-2025", 2000L, 15L,             100,
    "ESP-1800-2025", 2001L, 15L,             120
  )
  grid_ok <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_frac, ~start_year, ~end_year,
    0.25, 40.25, "ESP-1800-2025", 1,               1990L,       2025L
  )

  # Valid native inputs pass both key and support checks silently.
  testthat::expect_silent(whep:::.check_crop_polity_keys(nat_ok, grid_ok))
  testthat::expect_silent(whep:::.check_crop_polity_support(nat_ok, grid_ok))
  testthat::expect_silent(
    whep:::.check_crop_polity_support(nat_ok[0L, ], grid_ok)
  )

  # Valid static grid, year-only grid, and agreed year + interval grid pass.
  testthat::expect_silent(
    whep:::.check_crop_polity_keys(
      nat_ok,
      dplyr::select(grid_ok, -"start_year", -"end_year")
    )
  )
  testthat::expect_silent(
    whep:::.check_crop_polity_keys(
      nat_ok,
      dplyr::mutate(grid_ok, year = 2000L)
    )
  )

  # Legacy dual-key fallbacks pass silently.
  nat_leg <- tibble::tibble(
    area_code = 203L,
    year = 2000L,
    item_prod_code = 15L,
    harvested_area_ha = 100
  )
  grid_leg <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    area_code = 203L,
    cell_area_frac = 1
  )
  testthat::expect_silent(whep:::.check_crop_polity_keys(nat_leg, grid_leg))
  testthat::expect_silent(
    whep:::.check_crop_polity_keys(
      nat_leg,
      dplyr::mutate(grid_leg, polity_code = "ESP-1800-2025")
    )
  )
  testthat::expect_silent(
    whep:::.check_crop_polity_keys(
      dplyr::mutate(nat_leg, polity_code = "ESP-1800-2025"),
      grid_leg
    )
  )

  # Pure polity_code on only one side aborts with whep_polity_key.
  testthat::expect_error(
    whep:::.check_crop_polity_keys(nat_ok, grid_leg),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep:::.check_crop_polity_keys(nat_leg, grid_ok),
    class = "whep_polity_key"
  )

  # Malformed polity_code or level_polity_code aborts.
  for (bad_code in list(
    c(1L, 2L),
    c("ESP-1800-2025", NA_character_),
    c("ESP-1800-2025", "  ")
  )) {
    testthat::expect_error(
      whep:::.check_crop_polity_keys(
        dplyr::mutate(nat_ok, polity_code = bad_code),
        grid_ok
      ),
      class = "whep_polity_key"
    )
  }
  testthat::expect_error(
    whep:::.check_crop_polity_keys(
      dplyr::mutate(nat_ok, level_polity_code = "ESP-MD"),
      grid_ok
    ),
    class = "whep_polity_key"
  )

  # Invalid harvested_area_ha, year, or duplicate (polity_code, year, item) abort.
  for (bad_area in list(c(-1, 10), c(NA_real_, 10), c(Inf, 10), c("1", "2"))) {
    testthat::expect_error(
      whep:::.check_crop_polity_keys(
        dplyr::mutate(nat_ok, harvested_area_ha = bad_area),
        grid_ok
      ),
      class = "whep_polity_key"
    )
  }
  for (bad_yr in list(
    c(2000.5, 2001),
    c(NA_real_, 2001),
    c(Inf, 2001),
    c("2000", "2001")
  )) {
    testthat::expect_error(
      whep:::.check_crop_polity_keys(
        dplyr::mutate(nat_ok, year = bad_yr),
        grid_ok
      ),
      class = "whep_polity_key"
    )
  }
  testthat::expect_error(
    whep:::.check_crop_polity_keys(
      dplyr::bind_rows(nat_ok[1L, ], nat_ok[1L, ]),
      grid_ok
    ),
    class = "whep_polity_key"
  )

  # Invalid grid time columns / bounds abort with whep_polity_key.
  testthat::expect_error(
    whep:::.check_crop_polity_keys(
      nat_ok,
      dplyr::mutate(grid_ok, start_year = 1990.5)
    ),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep:::.check_crop_polity_keys(
      nat_ok,
      dplyr::select(grid_ok, -"end_year")
    ),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep:::.check_crop_polity_keys(
      nat_ok,
      dplyr::mutate(grid_ok, valid_from = 1990L, valid_to = 2025L)
    ),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep:::.check_crop_polity_keys(
      nat_ok,
      dplyr::mutate(grid_ok, start_year = 2025L, end_year = 2025L)
    ),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep:::.check_crop_polity_keys(
      nat_ok,
      dplyr::mutate(grid_ok, year = 2025L)
    ),
    class = "whep_polity_key"
  )

  # Duplicate (polity_code, lon, lat) in grid aborts whep_polity_key.
  testthat::expect_error(
    whep:::.check_crop_polity_support(
      nat_ok,
      dplyr::bind_rows(grid_ok, grid_ok)
    ),
    class = "whep_polity_key"
  )

  # Missing polity support in target year (e.g., year == end_year) aborts
  # whep_polity_support.
  nat_miss <- dplyr::mutate(nat_ok[1L, ], year = 2025L)
  testthat::expect_error(
    whep:::.check_crop_polity_support(nat_miss, grid_ok),
    class = "whep_polity_support"
  )
})

testthat::test_that(".normalize_country_grid rejects Inf, NaN, and overflow level values", {
  base_grid <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    cell_area_frac = c(0.4, 0.6)
  )

  for (bad_lvl in list(
    c(Inf, 0),
    c(Inf, Inf),
    c(NaN, 0),
    c(NaN, NaN),
    c(.Machine$integer.max + 1, 0),
    c(1e20, 0)
  )) {
    testthat::expect_error(
      whep:::.normalize_country_grid(
        dplyr::mutate(base_grid, level = bad_lvl)
      ),
      "containment depth"
    )
  }

  testthat::expect_error(
    whep:::.normalize_country_grid(
      dplyr::mutate(base_grid, level_polity_code = c(NaN, NaN))
    ),
    "level_polity_code"
  )

  # Valid finite whole-number levels and true NAs remain accepted unchanged.
  ok_part_na <- whep:::.normalize_country_grid(
    dplyr::mutate(base_grid, level = c(0L, NA_integer_))
  )
  testthat::expect_identical(ok_part_na$level, c(0L, NA_integer_))
})

testthat::test_that(".warn_grid_missing_reporters warns on NA polity_code and area_code rows", {
  fn <- whep:::.warn_grid_missing_reporters
  grid_static <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AAA-1900-2025",
    cell_area_frac = 1
  )

  # Static pure polity_code with sole NA polity_code row must warn, not swallow.
  nat_only_na <- tibble::tribble(
    ~polity_code,    ~harvested_area_ha,
    "AAA-1900-2025", 100,
    NA_character_,   500
  )
  w_na <- testthat::capture_warnings(
    fn(nat_only_na, grid_static, "harvested_area_ha", "ha")
  )
  testthat::expect_length(w_na, 1L)
  testthat::expect_match(w_na, "1 polity in the national table", all = FALSE)
  testthat::expect_match(w_na, "500 ha", all = FALSE)
  testthat::expect_match(w_na, "NA", all = FALSE)

  # Mixed named missing polity and NA polity reports both and sums total stake.
  nat_mix_na <- tibble::tribble(
    ~polity_code,    ~harvested_area_ha,
    "AAA-1900-2025", 100,
    "BBB-1900-2025", 250,
    NA_character_,   500
  )
  w_mix <- testthat::capture_warnings(
    fn(nat_mix_na, grid_static, "harvested_area_ha", "ha")
  )
  testthat::expect_match(w_mix, "2 polities in the national table", all = FALSE)
  testthat::expect_match(w_mix, "750 ha", all = FALSE)
  testthat::expect_match(w_mix, "BBB-1900-2025", all = FALSE)
  testthat::expect_match(w_mix, "NA", all = FALSE)

  # Even if country_grid contains an NA polity_code row, NA in national warns.
  grid_with_na <- dplyr::bind_rows(
    grid_static,
    tibble::tibble(
      lon = 0.75,
      lat = 50.25,
      polity_code = NA_character_,
      cell_area_frac = 1
    )
  )
  w_grid_na <- testthat::capture_warnings(
    fn(nat_only_na, grid_with_na, "harvested_area_ha", "ha")
  )
  testthat::expect_length(w_grid_na, 1L)
  testthat::expect_match(w_grid_na, "500 ha", all = FALSE)

  # Legacy numeric static grid also warns on NA area_code rows.
  nat_leg_na <- tibble::tribble(
    ~area_code,  ~harvested_area_ha,
    1L,          100,
    NA_integer_, 300
  )
  grid_leg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 1L,
    cell_area_frac = 1
  )
  w_leg_na <- testthat::capture_warnings(
    fn(nat_leg_na, grid_leg, "harvested_area_ha", "ha")
  )
  testthat::expect_length(w_leg_na, 1L)
  testthat::expect_match(w_leg_na, "1 reporting area", all = FALSE)
  testthat::expect_match(w_leg_na, "300 ha", all = FALSE)
  testthat::expect_match(w_leg_na, "NA", all = FALSE)

  # Year-aware grid warns on NA polity_code even if grid carries an NA row.
  grid_dyn_na <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year,
    10.25, 50.25, "SUN-1945-1991", 1945L,       1991L,
    10.75, 50.25, NA_character_,   1945L,       1991L
  )
  nat_dyn_na <- tibble::tribble(
    ~polity_code,    ~year, ~heads,
    "SUN-1945-1991", 1990L, 1000,
    NA_character_,   1990L, 400
  )
  w_dyn_na <- testthat::capture_warnings(
    fn(nat_dyn_na, grid_dyn_na, "heads", "head")
  )
  testthat::expect_length(w_dyn_na, 1L)
  testthat::expect_match(w_dyn_na, "NA in 1990 \\(400\\)", all = FALSE)
})
