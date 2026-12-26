testthat::test_that("band reads preserve cell values in supported layouts", {
  testthat::skip_if_not_installed("ncdf4")
  purrr::walk(c(1L, 2L, 3L), function(n_lat) {
    path <- .test_lpjml_band_file(n_lat = n_lat)
    out <- whep:::.read_lpjml_bands(
      path,
      "depth",
      "rainfed grassland",
      1750L,
      1750L
    ) |>
      tibble::as_tibble()
    expected <- tidyr::expand_grid(
      lat = 0.25 + (seq_len(n_lat) - 1) * 0.5,
      lon = c(0.25, 0.75)
    ) |>
      dplyr::mutate(value = as.numeric(seq_len(2L * n_lat))) |>
      dplyr::select(lon, lat, value)
    testthat::expect_identical(out$lon, expected$lon)
    testthat::expect_identical(out$lat, expected$lat)
    testthat::expect_identical(out$value, expected$value)
    testthat::expect_true(all(out$year == 1750L))
    testthat::expect_true(all(out$band == "rainfed grassland"))
  })
})

testthat::test_that("band reads reject reordered or unrecognized axes", {
  testthat::skip_if_not_installed("ncdf4")
  layouts <- list(
    c("lat", "lon", "pft", "time"),
    c("lon", "lat", "time", "pft"),
    c("lon", "lat", "pft"),
    c("x", "lat", "pft", "time")
  )
  purrr::walk(layouts, function(layout) {
    path <- .test_lpjml_band_file(layout)
    testthat::expect_error(
      whep:::.read_lpjml_bands(
        path,
        "depth",
        "rainfed grassland",
        1750L,
        1750L
      ),
      class = "whep_lpjml_band_dimensions"
    )
  })
  path <- .test_lpjml_band_file(
    c("lat", "lon", "pft", "time"),
    n_lat = 3L
  )
  testthat::expect_error(
    whep:::.read_lpjml_bands(
      path,
      "depth",
      "rainfed grassland",
      1750L,
      1750L
    ),
    class = "whep_lpjml_band_dimensions"
  )
})

test_that("grass_access_shares returns the documented defaults", {
  s <- whep::grass_access_shares()
  expect_equal(s$aboveground, 0.46)
  expect_equal(s$grazable, 1)
  expect_equal(s$w_c_dm, 0.45)
})

test_that(".lpjml_grass_to_dm converts gC/m2/yr to grazable t DM/ha/yr", {
  shares <- whep::grass_access_shares(
    aboveground = 0.46,
    grazable = 1,
    w_c_dm = 0.45
  )
  # 1 gC/m2 = 0.01 tC/ha; x aboveground x grazable / w_c_dm -> t DM/ha.
  expect_equal(
    whep:::.lpjml_grass_to_dm(600, shares),
    600 * 0.46 * 1 * 0.01 / 0.45,
    tolerance = 1e-9
  )
})

test_that("a lower grazable share lowers availability proportionally", {
  full <- whep::grass_access_shares(grazable = 1)
  half <- whep::grass_access_shares(grazable = 0.5)
  expect_equal(
    whep:::.lpjml_grass_to_dm(600, half),
    whep:::.lpjml_grass_to_dm(600, full) / 2,
    tolerance = 1e-9
  )
})

test_that("grass_access_shares locks default conversion and scales linearly", {
  base <- whep::grass_access_shares()
  expect_identical(
    base,
    list(aboveground = 0.46, grazable = 1, w_c_dm = 0.45)
  )
  # Exact arithmetic baseline cited in whep#1636: 100 g C m-2 yr-1.
  expect_equal(
    whep:::.lpjml_grass_to_dm(100, base),
    100 * 0.46 * 1 * 0.01 / 0.45,
    tolerance = 1e-12
  )
  # Integer 1L normalizes to double 1 so default equality checks stay stable.
  expect_identical(
    whep::grass_access_shares(aboveground = 0.46, grazable = 1L, w_c_dm = 0.45),
    base
  )
  # grazable = 0 is a valid zero-grazing sensitivity bound.
  zero <- whep::grass_access_shares(grazable = 0)
  expect_equal(whep:::.lpjml_grass_to_dm(600, zero), 0)

  # Sensitivity grid: availability scales with aboveground * grazable / w_c_dm.
  grid <- tidyr::expand_grid(
    aboveground = c(0.33, 0.40, 0.46, 0.50, 0.60),
    grazable = c(0.50, 0.75, 1.00)
  )
  dm_vals <- purrr::map2_dbl(
    grid$aboveground,
    grid$grazable,
    function(ag, gr) {
      whep:::.lpjml_grass_to_dm(
        500,
        whep::grass_access_shares(aboveground = ag, grazable = gr)
      )
    }
  )
  expect_equal(
    dm_vals,
    500 * grid$aboveground * grid$grazable * 0.01 / 0.45,
    tolerance = 1e-12
  )
  # Higher carbon-to-DM fraction lowers DM per unit C inversely.
  dm_lpjml_c <- whep:::.lpjml_grass_to_dm(
    500,
    whep::grass_access_shares(w_c_dm = 0.424)
  )
  dm_ipcc_c <- whep:::.lpjml_grass_to_dm(
    500,
    whep::grass_access_shares(w_c_dm = 0.47)
  )
  expect_gt(dm_lpjml_c, whep:::.lpjml_grass_to_dm(500, base))
  expect_lt(dm_ipcc_c, whep:::.lpjml_grass_to_dm(500, base))
})

test_that("grass_access_shares aborts on out-of-bounds or invalid inputs", {
  bad_aboveground <- list(
    0,
    -0.1,
    1.01,
    NA_real_,
    NaN,
    Inf,
    "0.46",
    c(0.4, 0.5)
  )
  purrr::walk(bad_aboveground, function(val) {
    expect_error(
      whep::grass_access_shares(aboveground = val),
      class = "whep_invalid_grass_shares"
    )
  })

  bad_grazable <- list(-0.01, 1.01, NA_real_, NaN, Inf, "1", c(0.5, 1))
  purrr::walk(bad_grazable, function(val) {
    expect_error(
      whep::grass_access_shares(grazable = val),
      class = "whep_invalid_grass_shares"
    )
  })

  bad_w_c_dm <- list(0, -0.45, 1.01, NA_real_, NaN, Inf, "0.45", c(0.45, 0.47))
  purrr::walk(bad_w_c_dm, function(val) {
    expect_error(
      whep::grass_access_shares(w_c_dm = val),
      class = "whep_invalid_grass_shares"
    )
  })
})

test_that("build_grass_availability_lpjml applies custom shares to pins", {
  npp <- c(400, 600)
  lat <- c(50.25, 10.25)
  area_ha <- whep:::.cell_area_ha_lat(lat)
  pin_fixture <- tibble::tibble(
    lon = c(0.25, 20.25),
    lat = lat,
    year = c(2010L, 2010L),
    grass_npp_gc_m2 = npp,
    grass_avail_dm_t_ha = npp * 0.46 * 1 * 0.01 / 0.45,
    grass_avail_dm_t = (npp * 0.46 * 1 * 0.01 / 0.45) * area_ha
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) pin_fixture,
    .package = "whep"
  )

  base <- whep::build_grass_availability_lpjml(years = 2010L)
  expect_equal(base$grass_avail_dm_t_ha, pin_fixture$grass_avail_dm_t_ha)
  expect_equal(base$grass_avail_dm_t, pin_fixture$grass_avail_dm_t)

  custom_sh <- whep::grass_access_shares(aboveground = 0.40, grazable = 0.75)
  sens <- whep::build_grass_availability_lpjml(
    years = 2010L,
    shares = custom_sh
  )
  ratio <- (0.40 * 0.75) / (0.46 * 1)
  expect_equal(
    sens$grass_avail_dm_t_ha,
    base$grass_avail_dm_t_ha * ratio,
    tolerance = 1e-12
  )
  expect_equal(
    sens$grass_avail_dm_t,
    base$grass_avail_dm_t * ratio,
    tolerance = 1e-12
  )

  # Zero-row filtered result with grass_npp_gc_m2 + custom shares stays valid.
  empty_sens <- whep::build_grass_availability_lpjml(
    years = 1990L,
    shares = custom_sh
  )
  expect_equal(nrow(empty_sens), 0L)
  expect_setequal(names(empty_sens), names(pin_fixture))
})

test_that("build_grass_availability_lpjml aborts when custom shares lack NPP", {
  no_npp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2010L,
    grass_avail_dm_t_ha = 2,
    grass_avail_dm_t = 100
  )
  expect_error(
    whep::build_grass_availability_lpjml(
      availability = no_npp,
      shares = whep::grass_access_shares(grazable = 0.5)
    ),
    class = "whep_grass_shares_no_npp"
  )

  na_npp <- dplyr::mutate(no_npp, grass_npp_gc_m2 = NA_real_)
  expect_error(
    whep::build_grass_availability_lpjml(
      availability = na_npp,
      shares = whep::grass_access_shares(aboveground = 0.40)
    ),
    class = "whep_grass_shares_no_npp"
  )
})

test_that("build_grass_availability_lpjml(example = TRUE) returns the tidy schema", {
  av <- whep::build_grass_availability_lpjml(example = TRUE)
  expect_s3_class(av, "tbl_df")
  expect_setequal(
    names(av),
    c(
      "lon",
      "lat",
      "year",
      "grass_npp_gc_m2",
      "grass_avail_dm_t_ha",
      "grass_avail_dm_t"
    )
  )
  expect_true(all(av$grass_avail_dm_t_ha >= 0))
  expect_true(all(av$grass_avail_dm_t >= 0))
})

test_that("build_grass_availability_lpjml defaults to pinned artifacts", {
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      expect_equal(file_alias, "lpjml-grass-availability")
      tibble::tibble(
        lon = 0.25,
        lat = 50.25,
        year = c(1999L, 2000L),
        grass_npp_gc_m2 = c(400, 500)
      )
    },
    .package = "whep"
  )
  av <- whep::build_grass_availability_lpjml(
    run_dir = NULL,
    years = 2000L
  )
  expect_equal(av$year, 2000L)
  expect_setequal(
    names(av),
    c(
      "lon",
      "lat",
      "year",
      "grass_npp_gc_m2",
      "grass_avail_dm_t_ha",
      "grass_avail_dm_t"
    )
  )
  expect_true(av$grass_avail_dm_t_ha > 0)
  expect_true(av$grass_avail_dm_t > 0)
})

test_that("build_grass_availability_lpjml accepts custom artifact data", {
  artifact <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = c(1999L, 2000L),
    grass_npp_gc_m2 = c(400, 500)
  )
  av <- whep::build_grass_availability_lpjml(
    availability = artifact,
    years = 2000L
  )
  expect_equal(av$year, 2000L)
  expect_true(av$grass_avail_dm_t_ha > 0)
  expect_true(av$grass_avail_dm_t > 0)
})

test_that("build_grass_availability_lpjml accepts custom artifact paths", {
  artifact <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    grass_avail_dm_t_ha = 2,
    grass_avail_dm_t = 100
  )
  path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(artifact, path)
  av <- whep::build_grass_availability_lpjml(availability_path = path)
  expect_equal(av$grass_avail_dm_t_ha, 2)
  expect_equal(av$grass_avail_dm_t, 100)
})

test_that("build_grass_availability_lpjml rejects mixed custom sources", {
  expect_error(
    whep::build_grass_availability_lpjml(
      run_dir = "/tmp/local-run",
      availability = tibble::tibble(lon = 0, lat = 0, year = 2000L)
    ),
    "either a custom availability artifact"
  )
})

test_that("build_grass_availability dispatches lpjml and records the method", {
  av <- whep::build_grass_availability(method = "lpjml", example = TRUE)
  expect_true("method_grass" %in% names(av))
  expect_equal(unique(av$method_grass), "lpjml")
})

test_that("build_grass_availability rejects unknown methods", {
  expect_error(
    whep::build_grass_availability(method = "coefficient"),
    'must be one of "lpjml"'
  )
})

test_that("aggregate_grass_to_polity conserves total grass", {
  grass <- whep::build_grass_availability(method = "lpjml", example = TRUE)
  cp <- tibble::tibble(
    lon = grass$lon,
    lat = grass$lat,
    polity_code = "ARM-1991-2025",
    polity_frac = 1
  )
  agg <- whep::aggregate_grass_to_polity(grass, cp)
  expect_setequal(names(agg), c("polity_code", "year", "grass_avail_dm_t"))
  expect_equal(
    sum(agg$grass_avail_dm_t),
    sum(grass$grass_avail_dm_t),
    tolerance = 1e-6
  )
})

test_that("aggregate_grass_to_polity splits a border cell by polity_frac", {
  grass <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    grass_avail_dm_t = 100
  )
  cp <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(0.25, 0.25),
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    polity_frac = c(0.7, 0.3)
  )
  agg <- whep::aggregate_grass_to_polity(grass, cp)
  expect_equal(agg$grass_avail_dm_t[agg$polity_code == "ARM-1991-2025"], 70)
  expect_equal(agg$grass_avail_dm_t[agg$polity_code == "AFG-1919-2025"], 30)
})

# ---- C0 characterisation baseline (polycell consumer migration) --------
#
# THESE ARE CHARACTERISATION TESTS, NOT CORRECTNESS ASSERTIONS. They pin
# what aggregate_grass_to_polity() does TODAY, on unmodified pre-migration
# code, so that any value change the polycell consumer migration
# introduces is visible and attributable instead of silent.
#
# aggregate_grass_to_polity() (R/feed_lpjml.R:166-178) multiplies an
# ALREADY-ABSOLUTE per-cell tonnage by polity_frac and sums. There is no
# area term, so grass tonnage is conserved whenever polity_frac partitions
# the cell, and substituting an absolute area for polity_frac here would
# multiply tonnes by hectares. The existing two tests above cover a
# single-polity crosswalk and one two-polity cell in isolation; the
# fixture below shares one cell three ways alongside cells at other
# latitudes, which is the shape a polycell crosswalk actually has.
#
# Note that R/feed_lpjml.R's OTHER cell_area_ha use, at :110, is FROZEN
# by AM-2 and is deliberately not characterised here: it inverts a
# normalisation prepare_spatialize_all.R applied when building the LPJmL
# input, so it must not be migrated.

.grass_c0_grass <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~grass_avail_dm_t,
    -0.25, -0.25, 2000L, 1000,
    0.25, 59.75, 2000L, 250,
    0.75, 0.25, 2000L, 40
  )
}

.grass_c0_cell_polity <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~polity_frac,
    -0.25, -0.25, "ARM-1991-2025", 0.5,
    -0.25, -0.25, "AFG-1919-2025", 0.3,
    -0.25, -0.25, "ALB-1913-2025", 0.2,
    0.25, 59.75, "DZA-1962-2025", 0.6,
    0.25, 59.75, "ASM-1900-2025", 0.4,
    0.75, 0.25, "AND-1800-2025", 1.0
  )
}

test_that("C0: grass is conserved across multi-polity cells", {
  agg <- whep::aggregate_grass_to_polity(
    .grass_c0_grass(),
    .grass_c0_cell_polity()
  )

  # 1000 + 250 + 40 t DM in, the same out. Tolerance is DA-18's locked
  # 1e-9 relative bound; the measured gap on this fixture today is 0.
  expect_equal(
    sum(agg$grass_avail_dm_t),
    sum(.grass_c0_grass()$grass_avail_dm_t),
    tolerance = 1e-9
  )
  expect_equal(sum(agg$grass_avail_dm_t), 1290)
  expect_equal(
    agg$grass_avail_dm_t[match(
      c("ARM-1991-2025", "AFG-1919-2025", "ALB-1913-2025"),
      agg$polity_code
    )],
    c(500, 300, 200)
  )
})

test_that("C0: no area column reaches grass aggregation", {
  base <- whep::aggregate_grass_to_polity(
    .grass_c0_grass(),
    .grass_c0_cell_polity()
  )
  # Hand the crosswalk both area columns the migration will introduce.
  # Today they are ignored: the tonnage is already absolute, so the only
  # weight is polity_frac. THIS IS THE GUARD against multiplying tonnes
  # of dry matter by hectares.
  with_areas <- whep::aggregate_grass_to_polity(
    .grass_c0_grass(),
    dplyr::mutate(
      .grass_c0_cell_polity(),
      cell_area_ha = 308000,
      land_area_ha = 270000
    )
  )

  expect_identical(with_areas, base)
})

test_that("C0: a grass cell absent from the crosswalk is dropped silently", {
  # R/feed_lpjml.R:169 joins with dplyr::inner_join(), so grass in a cell
  # the crosswalk does not carry disappears with no warning. Pinned as
  # current behaviour; it is not asserted to be right.
  one_cell <- dplyr::filter(.grass_c0_cell_polity(), lon == -0.25)
  agg <- expect_no_warning(
    whep::aggregate_grass_to_polity(.grass_c0_grass(), one_cell)
  )

  # 290 of the fixture's 1290 t DM is lost without trace.
  expect_equal(sum(agg$grass_avail_dm_t), 1000)
  expect_setequal(
    agg$polity_code,
    c("ARM-1991-2025", "AFG-1919-2025", "ALB-1913-2025")
  )
})

# ---- polity_validity (#675) -------------------------------------------

# SSD-2011-2025 is South Sudan; a 2000 grass row on a cell the present-day
# crosswalk labels SSD-2011-2025 names a state that did not exist then.
.fl_out_of_span_grass <- function() {
  tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(0.25, 0.25),
    year = c(2000L, 2020L),
    grass_avail_dm_t = c(100, 200)
  )
}

.fl_out_of_span_cp <- function() {
  tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "SSD-2011-2025",
    polity_frac = 1
  )
}

test_that("aggregate_grass_to_polity names an anachronistic polity", {
  expect_warning(
    agg <- whep::aggregate_grass_to_polity(
      .fl_out_of_span_grass(),
      .fl_out_of_span_cp()
    ),
    "did not exist in that row's year"
  )

  # "keep" is the default: both years survive and the totals do not move.
  expect_equal(nrow(agg), 2L)
  expect_equal(sum(agg$grass_avail_dm_t), 300)
})

test_that("aggregate_grass_to_polity honours drop and flag", {
  expect_warning(
    dropped <- whep::aggregate_grass_to_polity(
      .fl_out_of_span_grass(),
      .fl_out_of_span_cp(),
      polity_validity = "drop"
    )
  )
  expect_warning(
    flagged <- whep::aggregate_grass_to_polity(
      .fl_out_of_span_grass(),
      .fl_out_of_span_cp(),
      polity_validity = "flag"
    )
  )

  expect_equal(dropped$year, 2020L)
  expect_equal(dropped$grass_avail_dm_t, 200)
  # The flag arrives without dragging polity columns onto an output whose
  # published schema has none.
  expect_equal(flagged$reporting_polity_out_of_span, flagged$year == 2000L)
  expect_false("reporting_polity_code" %in% names(flagged))
})

test_that("read_lpjml_grass_productivity(example = TRUE) returns the tidy schema", {
  gp <- whep::read_lpjml_grass_productivity(example = TRUE)
  expect_s3_class(gp, "tbl_df")
  expect_setequal(names(gp), c("lon", "lat", "year", "grass_npp"))
  expect_true(all(gp$grass_npp > 0))
})

test_that("read_lpjml_grass_productivity defaults to pinned artifacts", {
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      expect_equal(file_alias, "lpjml-grass-productivity")
      tibble::tibble(
        lon = 0.25,
        lat = 50.25,
        year = c(1999L, 2000L),
        grass_npp = c(0, 700)
      )
    },
    .package = "whep"
  )
  gp <- whep::read_lpjml_grass_productivity(
    run_dir = NULL,
    years = 2000L
  )
  expect_equal(gp$year, 2000L)
  expect_equal(gp$grass_npp, 700)
})

test_that("read_lpjml_grass_productivity accepts custom artifact data", {
  artifact <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = c(1999L, 2000L),
    grass_npp = c(0, 700)
  )
  gp <- whep::read_lpjml_grass_productivity(
    productivity = artifact,
    years = 2000L
  )
  expect_equal(gp$year, 2000L)
  expect_equal(gp$grass_npp, 700)
})

test_that("read_lpjml_grass_productivity accepts custom artifact paths", {
  artifact <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2000L,
    grass_npp = 700
  )
  path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(artifact, path)
  gp <- whep::read_lpjml_grass_productivity(productivity_path = path)
  expect_equal(gp$grass_npp, 700)
})

test_that(".clip_run_years drops out-of-coverage years with a warning", {
  # An LPJmL run covering 1901-2009 (109 time steps) must skip requested years
  # outside it rather than abort the read on an out-of-bounds index.
  expect_warning(
    out <- whep:::.clip_run_years(
      c(1850L, 2000L, 2020L),
      1901L,
      109L,
      "pft_npp.nc"
    ),
    "outside the run's coverage"
  )
  expect_equal(out, 2000L)
  # All in-range years pass through untouched, no warning.
  expect_silent(
    keep <- whep:::.clip_run_years(c(1950L, 2000L), 1901L, 109L, "pft_npp.nc")
  )
  expect_equal(keep, c(1950L, 2000L))
})

testthat::test_that(".read_lpjml_pin does not relabel a year wiring error", {
  # The previous version caught `whep_year_filter_error` in a SIBLING handler
  # and re-signalled it, which does not work: the enclosing tryCatch's own
  # `error` handler is still established while a sibling runs, so the condition
  # was caught again and rewritten as a missing-pin/network failure. The commit
  # that introduced it claimed the opposite, and nothing tested it.
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      cli::cli_abort("no year column", class = "whep_year_filter_error")
    },
    .package = "whep"
  )

  testthat::expect_error(
    whep:::.read_lpjml_pin("some-alias", years = 2010L),
    class = "whep_year_filter_error"
  )
  # And a genuine read failure still gets the helpful two-route message.
  testthat::local_mocked_bindings(
    whep_read_file = function(...) stop("board unreachable"),
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.read_lpjml_pin("some-alias", years = 2010L),
    "Could not read the pinned"
  )
})

# ---- Policy 11: pure polity_code operation (#1674) -------------------------

test_that("aggregate_grass_to_polity emits sole polity_code schema", {
  grass <- .grass_c0_grass()
  cp_pol <- .grass_c0_cell_polity()

  agg_pol <- whep::aggregate_grass_to_polity(grass, cp_pol) |>
    dplyr::arrange(.data$polity_code, .data$year)

  expect_setequal(names(agg_pol), c("polity_code", "year", "grass_avail_dm_t"))
  expect_false("area_code" %in% names(agg_pol))
  expect_equal(sum(agg_pol$grass_avail_dm_t), 1290)

  # Boundary-1 reporting_polity_code promotion emits identical polity_code output.
  cp_rep <- dplyr::rename(cp_pol, reporting_polity_code = "polity_code")
  agg_rep <- whep::aggregate_grass_to_polity(grass, cp_rep) |>
    dplyr::arrange(.data$polity_code, .data$year)
  expect_identical(agg_rep, agg_pol)
})

test_that("aggregate_grass_to_polity enforces polity_validity on pure polity_code", {
  grass <- .fl_out_of_span_grass()
  cp_pol <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "SSD-2011-2025",
    polity_frac = 1
  )

  expect_warning(
    kept <- whep::aggregate_grass_to_polity(grass, cp_pol, "keep"),
    "did not exist in that row's year"
  )
  expect_warning(
    dropped <- whep::aggregate_grass_to_polity(grass, cp_pol, "drop"),
    "did not exist in that row's year"
  )
  expect_warning(
    flagged <- whep::aggregate_grass_to_polity(grass, cp_pol, "flag"),
    "did not exist in that row's year"
  )

  expect_false("area_code" %in% names(kept))
  expect_equal(nrow(kept), 2L)
  expect_equal(dropped$year, 2020L)
  expect_equal(dropped$grass_avail_dm_t, 200)
  expect_equal(flagged$reporting_polity_out_of_span, flagged$year == 2000L)
})

test_that("direct NetCDF grass availability and productivity match band-merge reference", {
  testthat::skip_if_not_installed("ncdf4")
  tmp_dir <- withr::local_tempdir()
  lon_v <- c(0.25, 0.75, 1.25)
  lat_v <- c(40.25, 40.75)
  pfts <- c(
    "Tropical C4 grass",
    "Temperate C3 grass",
    "Polar C3 grass",
    "rainfed grassland",
    "irrigated grassland"
  )
  d_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon_v)
  d_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat_v)
  d_pft <- ncdf4::ncdim_def("pft", "", seq_along(pfts))
  d_chr <- ncdf4::ncdim_def("nchar", "", 1:25, create_dimvar = FALSE)
  d_time <- ncdf4::ncdim_def("time", "years since 2000-01-01", 0:1)

  v_npp <- ncdf4::ncvar_def(
    "NPP",
    "gC/m2/yr",
    list(d_lon, d_lat, d_pft, d_time),
    missval = NA_real_,
    prec = "double"
  )
  v_frac <- ncdf4::ncvar_def(
    "CFTfrac",
    "1",
    list(d_lon, d_lat, d_pft, d_time),
    missval = NA_real_,
    prec = "double"
  )
  v_pft <- ncdf4::ncvar_def("NamePFT", "", list(d_chr, d_pft), prec = "char")

  arr_npp <- array(NA_real_, dim = c(3L, 2L, 5L, 2L))
  arr_frac <- array(NA_real_, dim = c(3L, 2L, 5L, 2L))
  # Cell (1,1): ocean NA; cell (2,1): zero frac; cells (3,1) and (1:3,2): active.
  arr_npp[2, 1, 1:5, ] <- 100
  arr_frac[2, 1, 4:5, ] <- 0
  arr_npp[3, 1, 1:3, 1] <- c(100, 200, 0)
  arr_npp[3, 1, 4:5, 1] <- c(400, 600)
  arr_frac[3, 1, 4:5, 1] <- c(0.25, 0.5)
  arr_npp[1, 2, 1:3, 2] <- c(50, NA_real_, 150)
  arr_npp[1, 2, 4:5, 2] <- c(300, NA_real_)
  arr_frac[1, 2, 4:5, 2] <- c(0.4, 0.5)

  nc1 <- ncdf4::nc_create(file.path(tmp_dir, "pft_npp.nc"), list(v_npp, v_pft))
  ncdf4::ncvar_put(nc1, v_npp, arr_npp)
  ncdf4::ncvar_put(nc1, v_pft, pfts)
  ncdf4::nc_close(nc1)

  nc2 <- ncdf4::nc_create(file.path(tmp_dir, "cftfrac.nc"), list(v_frac, v_pft))
  ncdf4::ncvar_put(nc2, v_frac, arr_frac)
  ncdf4::ncvar_put(nc2, v_pft, pfts)
  ncdf4::nc_close(nc2)

  av <- whep::build_grass_availability_lpjml(
    run_dir = tmp_dir,
    years = 2000L:2001L
  )
  pr <- whep::read_lpjml_grass_productivity(
    run_dir = tmp_dir,
    years = 2000L:2001L
  )
  expect_null(attr(av, ".internal.selfref"))
  expect_null(attr(pr, ".internal.selfref"))

  # Reference values: cell (3,1,2000) -> 400*0.25 + 600*0.5 = 400;
  # cell (1,2,2001) -> 300*0.4 = 120; cell (2,1) dropped because frac == 0.
  expect_equal(nrow(av), 2L)
  expect_equal(
    av$grass_npp_gc_m2[av$year == 2000L],
    400,
    tolerance = 1e-12
  )
  expect_equal(
    av$grass_npp_gc_m2[av$year == 2001L],
    120,
    tolerance = 1e-12
  )
  expect_equal(
    av$grass_avail_dm_t_ha,
    whep:::.lpjml_grass_to_dm(av$grass_npp_gc_m2, whep::grass_access_shares()),
    tolerance = 1e-12
  )

  # Productivity sums natural grass bands ignoring NAs, dropping zero/NA cells.
  expect_equal(nrow(pr), 4L)
  expect_equal(
    pr$grass_npp[pr$lon == 1.25 & pr$lat == 40.25 & pr$year == 2000L],
    300,
    tolerance = 1e-12
  )
  expect_equal(
    pr$grass_npp[pr$lon == 0.25 & pr$lat == 40.75 & pr$year == 2001L],
    200,
    tolerance = 1e-12
  )
})

test_that("feed_lpjml functions preserve whep_restricted_tbl provenance", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  grass <- .grass_c0_grass()
  cp <- .grass_c0_cell_polity()

  agg_g <- whep::aggregate_grass_to_polity(mark_res(grass), cp)
  agg_c <- whep::aggregate_grass_to_polity(grass, mark_res(cp))
  expect_s3_class(agg_g, "whep_restricted_tbl")
  expect_s3_class(agg_c, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(agg_g), "restricted")
  expect_identical(whep::whep_data_access(agg_c), "restricted")
  expect_null(attr(agg_g, ".internal.selfref"))

  avail_in <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    year = c(2000L, 2001L),
    grass_npp_gc_m2 = c(400, 500)
  )
  av_res <- whep::build_grass_availability_lpjml(
    availability = mark_res(avail_in),
    years = 2000L,
    shares = whep::grass_access_shares(grazable = 0.5)
  )
  expect_s3_class(av_res, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(av_res), "restricted")

  prod_in <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    year = c(2000L, 2001L),
    grass_npp = c(0, 600)
  )
  pr_res <- whep::read_lpjml_grass_productivity(
    productivity = mark_res(prod_in),
    years = 2001L
  )
  expect_s3_class(pr_res, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(pr_res), "restricted")
})

# ---- Additional offline invariants and edge cases ----

test_that(".cell_area_ha_lat is symmetric, monotone, and sums to sphere area", {
  lats <- seq(0.25, 89.75, by = 0.5)
  north <- whep:::.cell_area_ha_lat(lats, step_deg = 0.5)
  south <- whep:::.cell_area_ha_lat(-lats, step_deg = 0.5)

  expect_equal(north, south, tolerance = 1e-12)
  expect_true(all(north > 0))
  expect_true(all(diff(north) < 0))

  sphere_ha <- 4 * pi * 6371000^2 / 1e4
  grid_05 <- sum(720 * whep:::.cell_area_ha_lat(seq(-89.75, 89.75, by = 0.5)))
  grid_025 <- sum(
    1440 *
      whep:::.cell_area_ha_lat(seq(-89.875, 89.875, by = 0.25), step_deg = 0.25)
  )
  expect_equal(grid_05, sphere_ha, tolerance = 1e-12)
  expect_equal(grid_025, sphere_ha, tolerance = 1e-12)
})

test_that("custom artifact formats, derivations, and validation guards work", {
  # .csv and .rds paths work for both availability and productivity.
  av_tbl <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(40.25, 40.75),
    year = c(2000L, 2001L),
    grass_npp_gc_m2 = c(400, 600)
  )
  av_csv <- withr::local_tempfile(fileext = ".csv")
  av_rds <- withr::local_tempfile(fileext = ".rds")
  readr::write_csv(av_tbl, av_csv)
  saveRDS(av_tbl, av_rds)

  out_csv <- whep::build_grass_availability_lpjml(
    availability_path = av_csv,
    years = 2000L
  )
  out_rds <- whep::build_grass_availability_lpjml(
    availability_path = av_rds,
    years = 2000L
  )
  expect_equal(out_csv, out_rds, tolerance = 1e-12)
  expect_equal(nrow(out_csv), 1L)
  expect_equal(
    out_csv$grass_avail_dm_t,
    out_csv$grass_avail_dm_t_ha * whep:::.cell_area_ha_lat(40.25),
    tolerance = 1e-12
  )

  pr_tbl <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(40.25, 40.75),
    year = c(2000L, 2001L),
    grass_npp = c(350, 550)
  )
  pr_csv <- withr::local_tempfile(fileext = ".csv")
  pr_rds <- withr::local_tempfile(fileext = ".rds")
  readr::write_csv(pr_tbl, pr_csv)
  saveRDS(pr_tbl, pr_rds)
  expect_equal(
    whep::read_lpjml_grass_productivity(productivity_path = pr_csv),
    whep::read_lpjml_grass_productivity(productivity_path = pr_rds),
    tolerance = 1e-12
  )

  # Explicit cell_area_ha overrides spherical cell area; dm_t_ha-only computes
  # dm_t using spherical area and sets grass_npp_gc_m2 to NA_real_.
  av_area <- whep::build_grass_availability_lpjml(
    availability = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2000L,
      grass_npp_gc_m2 = 500,
      cell_area_ha = 1000
    )
  )
  expect_equal(
    av_area$grass_avail_dm_t / av_area$grass_avail_dm_t_ha,
    1000,
    tolerance = 1e-12
  )

  av_ha_only <- whep::build_grass_availability_lpjml(
    availability = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2000L,
      grass_avail_dm_t_ha = 3
    )
  )
  expect_true(is.na(av_ha_only$grass_npp_gc_m2))
  expect_equal(
    av_ha_only$grass_avail_dm_t,
    3 * whep:::.cell_area_ha_lat(50.25),
    tolerance = 1e-12
  )

  # Productivity drops NA, NaN, zero, and negative rows, keeping positive only.
  pr_dirty <- tibble::tibble(
    lon = rep(0.25, 5L),
    lat = rep(50.25, 5L),
    year = c(2000L, 2001L, 2002L, 2003L, 2004L),
    grass_npp = c(NA_real_, NaN, 0, -25, 180)
  )
  pr_clean <- whep::read_lpjml_grass_productivity(productivity = pr_dirty)
  expect_equal(nrow(pr_clean), 1L)
  expect_equal(pr_clean$year, 2004L)
  expect_equal(pr_clean$grass_npp, 180)

  # Wrapper preserves restricted provenance and works on 0-row inputs.
  av0 <- av_tbl[0L, ]
  attr(av0, "whep_access") <- "restricted"
  av0 <- whep::whep_carry_access(av0)
  w0 <- whep::build_grass_availability(method = "lpjml", availability = av0)
  expect_equal(nrow(w0), 0L)
  expect_true("method_grass" %in% names(w0))
  expect_identical(typeof(w0$method_grass), "character")
  expect_identical(whep::whep_data_access(w0), "restricted")

  # data.table availability produces plain tibble with no selfref and carries
  # restricted provenance.
  dt_av <- data.table::as.data.table(av_tbl)
  attr(dt_av, "whep_access") <- "restricted"
  dt_av <- whep::whep_carry_access(dt_av)
  out_dt <- whep::build_grass_availability_lpjml(availability = dt_av)
  expect_s3_class(out_dt, "tbl_df")
  expect_null(attr(out_dt, ".internal.selfref"))
  expect_identical(whep::whep_data_access(out_dt), "restricted")

  # Invalid custom artifact sources and missing columns abort cleanly.
  bad_ext <- withr::local_tempfile(fileext = ".txt")
  writeLines("a,b", bad_ext)
  expect_error(
    whep::build_grass_availability_lpjml(
      availability = av_tbl,
      availability_path = av_csv
    ),
    "not both"
  )
  expect_error(
    whep::build_grass_availability_lpjml(availability = list(a = 1)),
    "data frame or tibble"
  )
  expect_error(
    whep::build_grass_availability_lpjml(
      availability_path = "/no/such/file.csv"
    ),
    "existing file"
  )
  expect_error(
    whep::build_grass_availability_lpjml(availability_path = bad_ext),
    "\\.parquet, \\.csv, or \\.rds"
  )
  expect_error(
    whep::build_grass_availability_lpjml(
      availability = tibble::tibble(lon = 0.25, lat = 50.25)
    ),
    "year"
  )
  expect_error(
    whep::read_lpjml_grass_productivity(
      run_dir = "/tmp/local-run",
      productivity = pr_tbl
    ),
    "not both"
  )
  expect_error(
    whep::read_lpjml_grass_productivity(
      productivity = pr_tbl,
      productivity_path = pr_csv
    ),
    "not both"
  )
  expect_error(
    whep::read_lpjml_grass_productivity(
      productivity = tibble::tibble(lon = 0.25, lat = 50.25, year = 2000L)
    ),
    "grass_npp"
  )
})

test_that("NetCDF readers handle grid mismatch, missing bands, empty years, and axis guards", {
  testthat::skip_if_not_installed("ncdf4")

  # Mismatched lon/lat grids hit the band-merge fallback and compute exact NPP.
  tmp_mm <- withr::local_tempdir()
  pfts_mm <- c("rainfed grassland", "irrigated grassland")
  d_chr <- ncdf4::ncdim_def("nchar", "", seq_len(25L), create_dimvar = FALSE)
  d_pft <- ncdf4::ncdim_def("pft", "", seq_along(pfts_mm))
  d_time <- ncdf4::ncdim_def("time", "years since 2000-01-01", 0L)
  d_lon1 <- ncdf4::ncdim_def("lon", "degrees_east", c(0.25, 0.75))
  d_lat1 <- ncdf4::ncdim_def("lat", "degrees_north", 40.25)
  d_lon2 <- ncdf4::ncdim_def("lon", "degrees_east", c(0.25, 0.75, 1.25))
  d_lat2 <- ncdf4::ncdim_def("lat", "degrees_north", 40.25)
  v_npp <- ncdf4::ncvar_def(
    "NPP",
    "gC/m2/yr",
    list(d_lon1, d_lat1, d_pft, d_time),
    missval = NA_real_,
    prec = "double"
  )
  v_frac <- ncdf4::ncvar_def(
    "CFTfrac",
    "1",
    list(d_lon2, d_lat2, d_pft, d_time),
    missval = NA_real_,
    prec = "double"
  )
  v_pft <- ncdf4::ncvar_def("NamePFT", "", list(d_chr, d_pft), prec = "char")

  nc1 <- ncdf4::nc_create(file.path(tmp_mm, "pft_npp.nc"), list(v_npp, v_pft))
  ncdf4::ncvar_put(
    nc1,
    v_npp,
    array(c(400, 200, 600, 100), dim = c(2, 1, 2, 1))
  )
  ncdf4::ncvar_put(nc1, v_pft, pfts_mm)
  ncdf4::nc_close(nc1)

  nc2 <- ncdf4::nc_create(file.path(tmp_mm, "cftfrac.nc"), list(v_frac, v_pft))
  ncdf4::ncvar_put(
    nc2,
    v_frac,
    array(c(0.5, 0.25, 0.1, 0.5, 0.25, 0.1), dim = c(3, 1, 2, 1))
  )
  ncdf4::ncvar_put(nc2, v_pft, pfts_mm)
  ncdf4::nc_close(nc2)

  av_mm <- whep::build_grass_availability_lpjml(run_dir = tmp_mm, years = 2000L)
  expect_equal(nrow(av_mm), 2L)
  expect_equal(
    av_mm$grass_npp_gc_m2[av_mm$lon == 0.25],
    400 * 0.5 + 600 * 0.5,
    tolerance = 1e-12
  )
  expect_equal(
    av_mm$grass_npp_gc_m2[av_mm$lon == 0.75],
    200 * 0.25 + 100 * 0.25,
    tolerance = 1e-12
  )
  expect_null(attr(av_mm, ".internal.selfref"))

  # Out-of-coverage years warn on both NetCDF inputs and return an empty typed
  # schema.
  expect_warning(
    expect_warning(
      av_oos <- whep::build_grass_availability_lpjml(
        run_dir = tmp_mm,
        years = 1850L
      ),
      "pft_npp\\.nc"
    ),
    "cftfrac\\.nc"
  )
  expect_equal(nrow(av_oos), 0L)
  expect_setequal(names(av_oos), names(av_mm))

  # Missing required PFT bands abort clearly.
  tmp_mb <- withr::local_tempdir()
  pfts_mb <- c("Tropical C4 grass", "rainfed grassland")
  d_pft2 <- ncdf4::ncdim_def("pft", "", seq_along(pfts_mb))
  v_npp2 <- ncdf4::ncvar_def(
    "NPP",
    "gC/m2/yr",
    list(d_lon1, d_lat1, d_pft2, d_time),
    missval = NA_real_,
    prec = "double"
  )
  v_frac2 <- ncdf4::ncvar_def(
    "CFTfrac",
    "1",
    list(d_lon1, d_lat1, d_pft2, d_time),
    missval = NA_real_,
    prec = "double"
  )
  v_pft2 <- ncdf4::ncvar_def("NamePFT", "", list(d_chr, d_pft2), prec = "char")
  nc3 <- ncdf4::nc_create(file.path(tmp_mb, "pft_npp.nc"), list(v_npp2, v_pft2))
  ncdf4::ncvar_put(nc3, v_npp2, array(0, dim = c(2, 1, 2, 1)))
  ncdf4::ncvar_put(nc3, v_pft2, pfts_mb)
  ncdf4::nc_close(nc3)
  nc4 <- ncdf4::nc_create(
    file.path(tmp_mb, "cftfrac.nc"),
    list(v_frac2, v_pft2)
  )
  ncdf4::ncvar_put(nc4, v_frac2, array(0, dim = c(2, 1, 2, 1)))
  ncdf4::ncvar_put(nc4, v_pft2, pfts_mb)
  ncdf4::nc_close(nc4)

  expect_error(
    whep::build_grass_availability_lpjml(run_dir = tmp_mb, years = 2000L),
    "irrigated grassland"
  )
  expect_error(
    whep::read_lpjml_grass_productivity(run_dir = tmp_mb, years = 2000L),
    "Temperate C3 grass"
  )

  # .check_lpjml_axes validates 3D/4D layouts and rejects malformed axes.
  fake_nc <- function(dim_names) {
    list(
      var = list(
        v = list(
          dim = lapply(dim_names, function(nm) {
            list(name = nm)
          })
        )
      )
    )
  }
  expect_identical(
    whep:::.check_lpjml_axes(fake_nc(c("lon", "lat", "time")), "v"),
    c("lon", "lat", "time")
  )
  expect_identical(
    whep:::.check_lpjml_axes(fake_nc(c("lon", "lat", "layer", "time")), "v"),
    c("lon", "lat", "layer", "time")
  )
  expect_error(
    whep:::.check_lpjml_axes(
      fake_nc(c("lon", "lat", "time")),
      "v",
      n_dims = 4L
    ),
    class = "whep_lpjml_band_dimensions"
  )
  expect_error(
    whep:::.check_lpjml_axes(fake_nc(c("lon", "lat", "time", "layer")), "v"),
    class = "whep_lpjml_band_dimensions"
  )
  expect_error(
    whep:::.check_lpjml_axes(fake_nc(c("lon", "lat", "lon", "time")), "v"),
    class = "whep_lpjml_band_dimensions"
  )

  # .filter_years_if_present honours custom year_col and aborts if absent.
  df_y <- tibble::tibble(yr = c(1999L, 2000L, 2001L), val = c(1, 2, 3))
  expect_identical(
    whep:::.filter_years_if_present(df_y, NULL, year_col = "yr"),
    df_y
  )
  expect_equal(
    whep:::.filter_years_if_present(df_y, 2000L, year_col = "yr")$val,
    2
  )
  expect_error(
    whep:::.filter_years_if_present(df_y, 2000L, year_col = "year"),
    class = "whep_year_filter_error"
  )
})

test_that("aggregate_grass_to_polity handles empty, boundary-year, data.table, and fallback keys", {
  g0 <- .grass_c0_grass()[0L, ]
  cp0 <- .grass_c0_cell_polity()[0L, ]
  attr(g0, "whep_access") <- "restricted"
  g0 <- whep::whep_carry_access(g0)

  for (pv in c("keep", "drop", "flag")) {
    out_g0 <- whep::aggregate_grass_to_polity(
      g0,
      .grass_c0_cell_polity(),
      polity_validity = pv
    )
    out_cp0 <- whep::aggregate_grass_to_polity(
      .grass_c0_grass(),
      cp0,
      polity_validity = pv
    )
    expect_equal(nrow(out_g0), 0L)
    expect_equal(nrow(out_cp0), 0L)
    expect_identical(whep::whep_data_access(out_g0), "restricted")
    expect_identical(
      "reporting_polity_out_of_span" %in% names(out_g0),
      pv == "flag"
    )
  }

  # data.table inputs match tibble output with no .internal.selfref.
  ref <- whep::aggregate_grass_to_polity(
    .grass_c0_grass(),
    .grass_c0_cell_polity()
  ) |>
    dplyr::arrange(.data$polity_code, .data$year)
  dt_out <- whep::aggregate_grass_to_polity(
    data.table::as.data.table(.grass_c0_grass()),
    data.table::as.data.table(.grass_c0_cell_polity())
  ) |>
    dplyr::arrange(.data$polity_code, .data$year)
  expect_s3_class(dt_out, "tbl_df")
  expect_null(attr(dt_out, ".internal.selfref"))
  expect_identical(dt_out, ref)

  # Half-open [start_year, end_year) boundary check on closed polity
  # ANT-1961-2010: 1960 and 2010 are out of span; 1961 and 2009 are valid.
  g_bnd <- tibble::tibble(
    lon = rep(0.25, 4L),
    lat = rep(0.25, 4L),
    year = c(1960L, 1961L, 2009L, 2010L),
    grass_avail_dm_t = rep(10, 4L)
  )
  cp_bnd <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ANT-1961-2010",
    polity_frac = 1
  )
  expect_warning(
    out_bnd <- whep::aggregate_grass_to_polity(
      g_bnd,
      cp_bnd,
      polity_validity = "flag"
    ),
    class = "whep_report"
  )
  expect_identical(
    out_bnd$reporting_polity_out_of_span[order(out_bnd$year)],
    c(TRUE, FALSE, FALSE, TRUE)
  )

  # Unknown polity_code is not falsely flagged out of span.
  cp_unk <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ZZZ-9999-9999",
    polity_frac = 1
  )
  expect_no_warning(
    out_unk <- whep::aggregate_grass_to_polity(
      g_bnd[1L, ],
      cp_unk,
      polity_validity = "flag"
    )
  )
  expect_false(out_unk$reporting_polity_out_of_span)

  # Boundary-1 area_code resolution, coordinate rounding, partial NA polity,
  # and scaling linearity.
  g_esp <- tibble::tibble(
    lon = c(0.2500001, 0.25, 0.75),
    lat = c(0.25, 0.25, 0.25),
    year = c(2000L, 2000L, 2000L),
    grass_avail_dm_t = c(40, 60, 200)
  )
  cp_area <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 203L,
    polity_frac = 1
  )
  agg_area <- whep::aggregate_grass_to_polity(g_esp, cp_area)
  expect_identical(agg_area$polity_code, "ESP-1800-2025")
  expect_equal(agg_area$grass_avail_dm_t, 100, tolerance = 1e-12)

  # Partial NA in polity_code stays visible rather than silently dropped.
  cp_pna <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(0.25, 0.25),
    polity_code = c("ESP-1800-2025", NA_character_),
    polity_frac = c(1, 1)
  )
  agg_pna <- whep::aggregate_grass_to_polity(g_esp, cp_pna)
  expect_equal(sum(agg_pna$grass_avail_dm_t), 300, tolerance = 1e-12)
  expect_true(anyNA(agg_pna$polity_code))

  # Scaling linearity and invalid polity_validity guard.
  agg_2x <- whep::aggregate_grass_to_polity(
    dplyr::mutate(
      .grass_c0_grass(),
      grass_avail_dm_t = .data$grass_avail_dm_t * 2
    ),
    .grass_c0_cell_polity()
  ) |>
    dplyr::arrange(.data$polity_code, .data$year)
  expect_equal(
    agg_2x$grass_avail_dm_t,
    2 * ref$grass_avail_dm_t,
    tolerance = 1e-12
  )
  expect_error(
    whep::aggregate_grass_to_polity(
      .grass_c0_grass(),
      .grass_c0_cell_polity(),
      polity_validity = "abort"
    ),
    class = "rlang_error"
  )
})

# ---- Regression tests for W666 mechanical bugs (Bugs 1, 9, 10) ----

test_that("run_dir readers treat years = NULL as all years and clip n_time = 0 cleanly", {
  testthat::skip_if_not_installed("ncdf4")

  tmp_dir <- withr::local_tempdir()
  pfts <- c(
    "Tropical C4 grass",
    "Temperate C3 grass",
    "Polar C3 grass",
    "rainfed grassland",
    "irrigated grassland"
  )
  d_chr <- ncdf4::ncdim_def("nchar", "", seq_len(25L), create_dimvar = FALSE)
  d_pft <- ncdf4::ncdim_def("pft", "", seq_along(pfts))
  d_time <- ncdf4::ncdim_def("time", "years since 2000-01-01", c(0L, 1L))
  d_lon <- ncdf4::ncdim_def("lon", "degrees_east", c(0.25, 0.75))
  d_lat <- ncdf4::ncdim_def("lat", "degrees_north", c(40.25, 40.75))
  v_npp <- ncdf4::ncvar_def(
    "NPP",
    "gC/m2/yr",
    list(d_lon, d_lat, d_pft, d_time),
    missval = NA_real_,
    prec = "double"
  )
  v_frac <- ncdf4::ncvar_def(
    "CFTfrac",
    "1",
    list(d_lon, d_lat, d_pft, d_time),
    missval = NA_real_,
    prec = "double"
  )
  v_pft <- ncdf4::ncvar_def("NamePFT", "", list(d_chr, d_pft), prec = "char")

  nc1 <- ncdf4::nc_create(file.path(tmp_dir, "pft_npp.nc"), list(v_npp, v_pft))
  ncdf4::ncvar_put(nc1, v_npp, array(200, dim = c(2, 2, 5, 2)))
  ncdf4::ncvar_put(nc1, v_pft, pfts)
  ncdf4::nc_close(nc1)

  nc2 <- ncdf4::nc_create(file.path(tmp_dir, "cftfrac.nc"), list(v_frac, v_pft))
  ncdf4::ncvar_put(nc2, v_frac, array(0.5, dim = c(2, 2, 5, 2)))
  ncdf4::ncvar_put(nc2, v_pft, pfts)
  ncdf4::nc_close(nc2)

  av_null <- whep::build_grass_availability_lpjml(
    run_dir = tmp_dir,
    years = NULL
  )
  av_exp <- whep::build_grass_availability_lpjml(
    run_dir = tmp_dir,
    years = 2000:2001
  )
  expect_equal(nrow(av_null), 8L)
  expect_identical(av_null, av_exp)

  pr_null <- whep::read_lpjml_grass_productivity(
    run_dir = tmp_dir,
    years = NULL
  )
  pr_exp <- whep::read_lpjml_grass_productivity(
    run_dir = tmp_dir,
    years = 2000:2001
  )
  expect_equal(nrow(pr_null), 8L)
  expect_identical(pr_null, pr_exp)

  # n_time == 0L with years = NULL returns integer(0L) with zero warnings.
  expect_no_warning(
    empty_null <- whep:::.clip_run_years(NULL, 1901L, 0L, "pft_npp.nc")
  )
  expect_identical(empty_null, integer(0L))

  # n_time == 0L with requested year emits 1 clean cli warning, no Inf/-Inf.
  ws <- testthat::capture_warnings(
    empty_req <- whep:::.clip_run_years(2000L, 1901L, 0L, "pft_npp.nc")
  )
  expect_identical(empty_req, integer(0L))
  expect_equal(length(ws), 1L)
  expect_false(any(grepl("Inf", ws, fixed = TRUE)))
})

test_that("read_lpjml_grass_productivity strips data.table selfref and keeps access", {
  dt <- data.table::data.table(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    year = c(2000L, 2001L),
    grass_npp = c(500, 600)
  )
  attr(dt, "whep_access") <- "restricted"
  dt <- whep::whep_carry_access(dt)

  out <- whep::read_lpjml_grass_productivity(productivity = dt)
  expect_s3_class(out, "tbl_df")
  expect_null(attr(out, ".internal.selfref"))
  expect_identical(whep::whep_data_access(out), "restricted")

  rds_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(dt, rds_path)
  out_rds <- whep::read_lpjml_grass_productivity(productivity_path = rds_path)
  expect_s3_class(out_rds, "tbl_df")
  expect_null(attr(out_rds, ".internal.selfref"))
  expect_identical(whep::whep_data_access(out_rds), "restricted")
})

test_that("aggregate_grass_to_polity checks columns and keeps NA on all-NA groups", {
  cp <- tibble::tibble(
    lon = c(0.25, 0.75, 1.25, 1.75),
    lat = c(0.25, 0.25, 0.25, 0.25),
    polity_code = c(
      "ARM-1991-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1945-2025"
    ),
    polity_frac = c(1, 1, 1, NA_real_)
  )
  # Missing required columns abort cleanly via .check_columns().
  expect_error(
    whep::aggregate_grass_to_polity(
      tibble::tibble(lon = 0.25, year = 2000L, grass_avail_dm_t = 100),
      cp
    ),
    "Missing columns"
  )
  expect_error(
    whep::aggregate_grass_to_polity(
      tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        year = 2000L,
        grass_avail_dm_t = 100
      ),
      tibble::tibble(lon = 0.25, lat = 0.25, polity_code = "ARM-1991-2025")
    ),
    "Missing columns"
  )
  expect_error(
    whep::aggregate_grass_to_polity(
      tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        year = 2000L,
        grass_avail_dm_t = 100
      ),
      tibble::tibble(lon = 0.25, lat = 0.25, polity_frac = 1)
    ),
    "Missing columns"
  )

  # All-NA groups (from grass_avail_dm_t or polity_frac) stay NA_real_ (whep#972),
  # while partial-NA groups sum their observed cells.
  g_na <- tibble::tibble(
    lon = c(0.25, 0.75, 1.25, 1.75),
    lat = c(0.25, 0.25, 0.25, 0.25),
    year = rep(2000L, 4L),
    grass_avail_dm_t = c(NA_real_, 100, NA_real_, 50)
  )
  agg <- whep::aggregate_grass_to_polity(g_na, cp)
  expect_true(is.na(agg$grass_avail_dm_t[agg$polity_code == "ARM-1991-2025"]))
  expect_true(is.na(agg$grass_avail_dm_t[agg$polity_code == "FRA-1945-2025"]))
  expect_equal(
    agg$grass_avail_dm_t[agg$polity_code == "ESP-1800-2025"],
    100,
    tolerance = 1e-12
  )
})
