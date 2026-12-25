# Per-crop monthly applied irrigation. Offline throughout: inputs injected.

.cwu_airrig_fixture <- function() {
  # Two cells, two bands, one month. Values are per-STAND mm.
  tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~band, ~band_name, ~value,
    0.25, 0.25, 2010L, 7L, 19L, "irrigated maize", 100,
    0.25, 0.25, 2010L, 7L, 2L, "rainfed rice", 50,
    0.75, 0.25, 2010L, 7L, 19L, "irrigated maize", 200
  )
}

.cwu_stand_frac_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~band, ~band_name, ~value,
    0.25, 0.25, 2010L, 19L, "irrigated maize", 0.4,
    0.25, 0.25, 2010L, 2L, "rainfed rice", 0.1,
    0.75, 0.25, 2010L, 19L, "irrigated maize", 0.5
  )
}

.cwu_grid_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~cell_area_frac,
    0.25, 0.25, "ARM-1991-2025", 1,
    0.75, 0.25, "ARM-1991-2025", 1
  )
}

.cwu_data <- function() {
  list(
    airrig_month = .cwu_airrig_fixture(),
    stand_frac = .cwu_stand_frac_fixture(),
    country_grid = .cwu_grid_fixture()
  )
}

testthat::test_that("both unit conventions are returned and consistent", {
  out <- whep::build_crop_water_use(data = .cwu_data())
  testthat::expect_true(all(
    c(
      "lon",
      "lat",
      "polity_code",
      "cell_area_frac",
      "year",
      "month",
      "band",
      "band_name",
      "stand_frac",
      "airrig_stand_mm",
      "airrig_cell_mm"
    ) %in%
      names(out)
  ))
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_equal(
    out$airrig_cell_mm,
    out$airrig_stand_mm * out$stand_frac
  )
  maize_a <- out[out$lon == 0.25 & out$band_name == "irrigated maize", ]
  testthat::expect_equal(maize_a$airrig_stand_mm, 100)
  testthat::expect_equal(maize_a$airrig_cell_mm, 40)
})

testthat::test_that("rainfed bands are kept: paddy water is real water", {
  out <- whep::build_crop_water_use(data = .cwu_data())
  rice <- out[out$band_name == "rainfed rice", ]
  testthat::expect_identical(nrow(rice), 1L)
  testthat::expect_equal(rice$airrig_cell_mm, 5)
})

testthat::test_that("a stand absent from a cell yields no row", {
  d <- .cwu_data()
  # Rice loses its stand in cell A.
  d$stand_frac <- d$stand_frac[d$stand_frac$band_name != "rainfed rice", ]
  out <- whep::build_crop_water_use(data = d)
  testthat::expect_false("rainfed rice" %in% out$band_name)
})

testthat::test_that("summing airrig_cell_mm over crops gives the cell total", {
  out <- whep::build_crop_water_use(data = .cwu_data())
  cell_a <- out[out$lon == 0.25, ]
  # 100 * 0.4 + 50 * 0.1: the quantity the crop-less irrig cube carries.
  testthat::expect_equal(sum(cell_a$airrig_cell_mm), 45)
})

testthat::test_that("polity aggregation weights each convention properly", {
  out <- whep::build_crop_water_use(resolution = "polity", data = .cwu_data())
  maize <- out[out$band_name == "irrigated maize", ]
  # Intensity weighted by stand area: (100*0.4 + 200*0.5) / 0.9.
  testthat::expect_equal(maize$airrig_stand_mm, 140 / 0.9, tolerance = 1e-9)
  # Cell depth weighted by cell area: (40 + 100) / 2.
  testthat::expect_equal(maize$airrig_cell_mm, 70)
  testthat::expect_false(rlang::has_name(out, "lon"))
})

testthat::test_that("a malformed input is named", {
  d <- .cwu_data()
  d$airrig_month <- dplyr::select(d$airrig_month, -"month")
  testthat::expect_error(
    whep::build_crop_water_use(data = d),
    "airrig_month"
  )
})

testthat::test_that("the example fixture is consistent", {
  x <- whep::build_crop_water_use(example = TRUE)
  testthat::expect_identical(nrow(x), 12L)
  testthat::expect_equal(x$airrig_cell_mm, x$airrig_stand_mm * x$stand_frac)
})

testthat::test_that("a border cell fans out per polity, area split, mm kept", {
  d <- .cwu_data()
  d$country_grid <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~cell_area_frac,
    0.25, 0.25, "ARM-1991-2025", 0.7,
    0.25, 0.25, "AFG-1919-2025", 0.3,
    0.75, 0.25, "ARM-1991-2025", 1
  )
  out <- whep::build_crop_water_use(data = d)
  maize_a <- out[out$lon == 0.25 & out$band_name == "irrigated maize", ]
  # One row per polity sharing the cell; the density is NOT scaled.
  testthat::expect_identical(nrow(maize_a), 2L)
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_setequal(
    maize_a$polity_code,
    c("ARM-1991-2025", "AFG-1919-2025")
  )
  testthat::expect_equal(maize_a$airrig_cell_mm, c(40, 40))
  testthat::expect_setequal(maize_a$cell_area_frac, c(0.7, 0.3))
  # Cell-area-weighted sum across border polities conserves the cell depth.
  testthat::expect_equal(
    sum(maize_a$airrig_cell_mm * maize_a$cell_area_frac),
    40,
    tolerance = 1e-12
  )
})

testthat::test_that("each band carries its soil-carbon crop group, or NA", {
  testthat::expect_identical(
    whep:::.cwu_band_group(c(
      "irrigated maize",
      "rainfed temperate cereals",
      "irrigated others",
      "rainfed grassland",
      "irrigated biomass tree",
      "Rainfed Rice "
    )),
    c(
      "cropland_irrigated_herbaceous",
      "cropland_rainfed_herbaceous",
      NA_character_,
      NA_character_,
      NA_character_,
      "cropland_rainfed_herbaceous"
    )
  )
  # The labels are soc_crop_group()'s own, so the ledgers can be joined.
  testthat::expect_true(all(whep:::.soc_is_cropland(
    stats::na.omit(whep:::.cwu_band_group(c("irrigated maize", "rainfed rice")))
  )))
})

testthat::test_that("the group rides through grid and polity output", {
  ex <- whep::build_crop_water_use(example = TRUE)
  testthat::expect_true("crop_group" %in% names(ex))
  testthat::expect_identical(ex$crop_group[1], "cropland_irrigated_herbaceous")
})

testthat::test_that("reading a run without years aborts instead of exhausting memory", {
  # cft_airrig_month is ~7.7e7 long-form rows per year and 2.1e10 over the
  # 274-year run, so `years = NULL` on the run-reading path is a request the
  # machine cannot serve. It must say so before it starts, not die part way.
  testthat::expect_error(
    whep:::.cwu_read_airrig(run_dir = "/nonexistent", years = NULL),
    "explicit"
  )
})

testthat::test_that("stand fractions are read only for the cube's own years", {
  # The weighting read used to take the caller's `years`, which is NULL by
  # default, so injecting one year of airrig_month still pulled all 274 years
  # of cftfrac.nc (1.75e9 rows, 40+ GB) to weight it.
  airrig <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = c(2010L, 2010L, 2011L),
    month = 1L,
    band = 1L,
    band_name = "irrigated rice",
    value = 1
  )
  testthat::expect_equal(whep:::.cwu_years(airrig, NULL), c(2010L, 2011L))
  # An injected cube wins over the argument, because it is what is weighted.
  testthat::expect_equal(whep:::.cwu_years(airrig, 1990L), c(2010L, 2011L))
  # With no cube there is nothing to derive from, so the argument stands.
  testthat::expect_equal(whep:::.cwu_years(NULL, 1990L), 1990L)
  testthat::expect_null(whep:::.cwu_years(NULL, NULL))
})

testthat::test_that("a year with no stand fractions aborts, not vanishes", {
  data <- .cwu_data()
  data$airrig_month <- dplyr::bind_rows(
    data$airrig_month,
    dplyr::mutate(data$airrig_month, year = 2011L)
  )
  # The join silently drops 2011, so the output is well-formed without it.
  expect_lattice_guard(
    well_formed = nrow(
      dplyr::inner_join(
        data$airrig_month,
        data$stand_frac,
        by = c("lon", "lat", "year", "band_name")
      )
    ) >
      0L,
    guard = whep::build_crop_water_use(data = data)
  )
  data$stand_frac <- dplyr::bind_rows(
    data$stand_frac,
    dplyr::mutate(data$stand_frac, year = 2011L)
  )
  testthat::expect_equal(
    sort(unique(whep::build_crop_water_use(data = data)$year)),
    c(2010L, 2011L)
  )
})

testthat::test_that("build_crop_water_use runs natively on polity_code and resolves legacy area_code at Boundary 1", {
  data_pol <- .cwu_data()
  testthat::expect_false("area_code" %in% names(data_pol$country_grid))

  pol_grid <- whep::build_crop_water_use(data = data_pol, resolution = "grid")
  pol_agg <- whep::build_crop_water_use(data = data_pol, resolution = "polity")

  # Legacy area_code support resolves at Boundary 1 via .ensure_polity_key()
  # and emits sole polity_code with bit-for-bit numeric parity.
  data_legacy <- data_pol
  data_legacy$country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 0.25, 1L,         1,
    0.75, 0.25, 1L,         1
  )
  leg_grid <- whep::build_crop_water_use(
    data = data_legacy,
    resolution = "grid"
  )
  leg_agg <- whep::build_crop_water_use(
    data = data_legacy,
    resolution = "polity"
  )

  testthat::expect_true("polity_code" %in% names(pol_grid))
  testthat::expect_false("area_code" %in% names(pol_grid))
  testthat::expect_true("polity_code" %in% names(pol_agg))
  testthat::expect_false("area_code" %in% names(pol_agg))
  testthat::expect_true("polity_code" %in% names(leg_grid))
  testthat::expect_false("area_code" %in% names(leg_grid))
  testthat::expect_true("polity_code" %in% names(leg_agg))
  testthat::expect_false("area_code" %in% names(leg_agg))

  # Conservation: cell depth equals stand depth times stand fraction.
  testthat::expect_equal(
    pol_grid$airrig_cell_mm,
    pol_grid$airrig_stand_mm * pol_grid$stand_frac,
    tolerance = 1e-12
  )
  # Exact parity between pure polity_code and Boundary-1 legacy area_code runs.
  testthat::expect_identical(leg_grid, pol_grid)
  testthat::expect_identical(leg_agg, pol_agg)
})

testthat::test_that("build_crop_water_use handles year-aware dynamic polity support", {
  d <- .cwu_data()
  d$airrig_month <- dplyr::bind_rows(
    d$airrig_month,
    dplyr::mutate(d$airrig_month, year = 2012L)
  )
  d$stand_frac <- dplyr::bind_rows(
    d$stand_frac,
    dplyr::mutate(d$stand_frac, year = 2012L)
  )
  d$country_grid <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~cell_area_frac,
    0.25, 0.25, 2010L, "SUD-1956-2011", 1,
    0.75, 0.25, 2010L, "SUD-1956-2011", 1,
    0.25, 0.25, 2012L, "SDN-2011-2025", 1,
    0.75, 0.25, 2012L, "SSD-2011-2025", 1
  )
  out <- whep::build_crop_water_use(resolution = "polity", data = d)
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_setequal(
    unique(out$polity_code[out$year == 2010L]),
    "SUD-1956-2011"
  )
  testthat::expect_setequal(
    unique(out$polity_code[out$year == 2012L]),
    c("SDN-2011-2025", "SSD-2011-2025")
  )
})

testthat::test_that("build_crop_water_use handles fractional border weights, non-finite drops, and empty outputs", {
  d <- .cwu_data()
  d$country_grid$cell_area_frac <- c(0.7, 0.5)
  pol <- whep::build_crop_water_use(resolution = "polity", data = d)
  maize <- pol[pol$band_name == "irrigated maize", ]
  # Stand weights are 0.7*0.4=0.28 and 0.5*0.5=0.25; cell weights 0.7 and 0.5.
  testthat::expect_equal(
    maize$airrig_stand_mm,
    stats::weighted.mean(c(100, 200), c(0.28, 0.25)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    maize$airrig_cell_mm,
    stats::weighted.mean(c(40, 100), c(0.7, 0.5)),
    tolerance = 1e-12
  )

  # Non-finite values in airrig_month drop cleanly; zero surviving rows return
  # valid zero-row tables for both resolutions.
  d_empty <- .cwu_data()
  d_empty$airrig_month$value <- NA_real_
  g0 <- whep::build_crop_water_use(resolution = "grid", data = d_empty)
  p0 <- whep::build_crop_water_use(resolution = "polity", data = d_empty)
  testthat::expect_identical(nrow(g0), 0L)
  testthat::expect_identical(nrow(p0), 0L)
  testthat::expect_identical(
    names(p0),
    c(
      "polity_code",
      "year",
      "month",
      "band",
      "band_name",
      "crop_group",
      "airrig_stand_mm",
      "airrig_cell_mm"
    )
  )

  # .cwu_band_group() handles empty vectors and NA values cleanly.
  testthat::expect_identical(whep:::.cwu_band_group(character()), character())
  testthat::expect_identical(
    whep:::.cwu_band_group(c(
      "irrigated maize",
      NA_character_,
      "irrigated maize"
    )),
    c(
      "cropland_irrigated_herbaceous",
      NA_character_,
      "cropland_irrigated_herbaceous"
    )
  )
})
