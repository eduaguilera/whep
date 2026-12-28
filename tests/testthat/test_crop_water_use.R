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

testthat::test_that("crop water use obeys linearity, scaling, non-negativity, and zero-water retention", {
  base <- .cwu_data()
  g_base <- whep::build_crop_water_use(resolution = "grid", data = base)
  p_base <- whep::build_crop_water_use(resolution = "polity", data = base)

  # Non-negativity and upper bound: 0 <= airrig_cell_mm <= airrig_stand_mm
  # whenever airrig_stand_mm >= 0 and 0 < stand_frac <= 1.
  testthat::expect_true(all(g_base$airrig_stand_mm >= 0))
  testthat::expect_true(all(g_base$airrig_cell_mm >= 0))
  testthat::expect_true(all(g_base$airrig_cell_mm <= g_base$airrig_stand_mm))
  testthat::expect_true(all(p_base$airrig_stand_mm >= 0))
  testthat::expect_true(all(p_base$airrig_cell_mm >= 0))
  testthat::expect_true(all(p_base$airrig_cell_mm <= p_base$airrig_stand_mm))

  # Linear homogeneity in irrigation depth at both grid and polity resolutions.
  k <- 2.5
  d_scaled <- base
  d_scaled$airrig_month$value <- d_scaled$airrig_month$value * k
  g_scaled <- whep::build_crop_water_use(resolution = "grid", data = d_scaled)
  p_scaled <- whep::build_crop_water_use(resolution = "polity", data = d_scaled)
  testthat::expect_equal(
    g_scaled$airrig_stand_mm,
    g_base$airrig_stand_mm * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    g_scaled$airrig_cell_mm,
    g_base$airrig_cell_mm * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    p_scaled$airrig_stand_mm,
    p_base$airrig_stand_mm * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    p_scaled$airrig_cell_mm,
    p_base$airrig_cell_mm * k,
    tolerance = 1e-12
  )

  # Uniform scaling of stand_frac scales cell depth while leaving stand
  # intensity invariant at both resolutions.
  c_scale <- 0.5
  d_sf <- base
  d_sf$stand_frac$value <- d_sf$stand_frac$value * c_scale
  g_sf <- whep::build_crop_water_use(resolution = "grid", data = d_sf)
  p_sf <- whep::build_crop_water_use(resolution = "polity", data = d_sf)
  testthat::expect_equal(
    g_sf$airrig_stand_mm,
    g_base$airrig_stand_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    g_sf$airrig_cell_mm,
    g_base$airrig_cell_mm * c_scale,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    p_sf$airrig_stand_mm,
    p_base$airrig_stand_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    p_sf$airrig_cell_mm,
    p_base$airrig_cell_mm * c_scale,
    tolerance = 1e-12
  )

  # Present stands receiving 0 mm irrigation stay in the output with zero depth.
  d_zero <- base
  d_zero$airrig_month$value[2L] <- 0
  g_zero <- whep::build_crop_water_use(resolution = "grid", data = d_zero)
  rice_zero <- g_zero[g_zero$band_name == "rainfed rice", ]
  testthat::expect_identical(nrow(rice_zero), 1L)
  testthat::expect_equal(rice_zero$airrig_stand_mm, 0)
  testthat::expect_equal(rice_zero$airrig_cell_mm, 0)
})

testthat::test_that("crop water use filters NaN, Inf, non-positive stand_frac, and empty grids", {
  d <- .cwu_data()
  d$airrig_month <- dplyr::bind_rows(
    d$airrig_month,
    tibble::tribble(
      ~lon, ~lat, ~year, ~month, ~band, ~band_name,        ~value,
      0.25, 0.25, 2010L, 8L,     19L,   "irrigated maize", Inf,
      0.25, 0.25, 2010L, 9L,     19L,   "irrigated maize", -Inf,
      0.25, 0.25, 2010L, 10L,    19L,   "irrigated maize", NaN
    )
  )
  out_fin <- whep::build_crop_water_use(data = d)
  testthat::expect_identical(nrow(out_fin), 3L)
  testthat::expect_true(all(is.finite(out_fin$airrig_stand_mm)))
  testthat::expect_true(all(is.finite(out_fin$airrig_cell_mm)))

  # Zero, negative, NA, NaN, and Inf stand fractions drop cleanly.
  d_bad_sf <- .cwu_data()
  d_bad_sf$stand_frac$value <- c(0, -0.2, Inf)
  g_bad <- whep::build_crop_water_use(resolution = "grid", data = d_bad_sf)
  p_bad <- whep::build_crop_water_use(resolution = "polity", data = d_bad_sf)
  testthat::expect_identical(nrow(g_bad), 0L)
  testthat::expect_identical(nrow(p_bad), 0L)
  testthat::expect_null(attr(g_bad, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(p_bad, ".internal.selfref", exact = TRUE))

  # 0-row country_grid yields valid zero-row schemas at both resolutions.
  d_cg0 <- .cwu_data()
  d_cg0$country_grid <- d_cg0$country_grid[0L, ]
  g0 <- whep::build_crop_water_use(resolution = "grid", data = d_cg0)
  p0 <- whep::build_crop_water_use(resolution = "polity", data = d_cg0)
  testthat::expect_identical(nrow(g0), 0L)
  testthat::expect_identical(nrow(p0), 0L)
  testthat::expect_true(all(
    c("lon", "lat", "polity_code", "crop_group", "airrig_cell_mm") %in%
      names(g0)
  ))
  testthat::expect_true(all(
    c("polity_code", "crop_group", "airrig_stand_mm", "airrig_cell_mm") %in%
      names(p0)
  ))
})

testthat::test_that("crop water use handles reporting_polity_code, static year grids, rounding, and type coercion", {
  base <- .cwu_data()
  ref <- whep::build_crop_water_use(resolution = "grid", data = base)

  # reporting_polity_code support resolves identically to polity_code.
  d_rpc <- base
  d_rpc$country_grid <- dplyr::rename(
    d_rpc$country_grid,
    reporting_polity_code = "polity_code"
  )
  out_rpc <- whep::build_crop_water_use(resolution = "grid", data = d_rpc)
  testthat::expect_identical(out_rpc, ref)

  # Static country_grid carrying a single year column joins by (lon, lat)
  # across multiple cube years rather than dropping non-matching years.
  d_multi <- base
  d_multi$airrig_month <- dplyr::bind_rows(
    base$airrig_month,
    dplyr::mutate(base$airrig_month, year = 2011L)
  )
  d_multi$stand_frac <- dplyr::bind_rows(
    base$stand_frac,
    dplyr::mutate(base$stand_frac, year = 2011L)
  )
  d_multi$country_grid$year <- 2010L
  out_multi <- whep::build_crop_water_use(resolution = "grid", data = d_multi)
  testthat::expect_identical(sort(unique(out_multi$year)), c(2010L, 2011L))
  testthat::expect_identical(nrow(out_multi), 6L)

  # Double year in stand_frac, factor band_name, and 2-decimal coord rounding.
  d_cast <- base
  d_cast$airrig_month$lon <- d_cast$airrig_month$lon + 1e-5
  d_cast$stand_frac$lon <- d_cast$stand_frac$lon + 1e-5
  d_cast$stand_frac$year <- as.double(d_cast$stand_frac$year)
  d_cast$airrig_month$band_name <- factor(d_cast$airrig_month$band_name)
  out_cast <- whep::build_crop_water_use(resolution = "grid", data = d_cast)
  testthat::expect_equal(out_cast$airrig_cell_mm, ref$airrig_cell_mm)
  testthat::expect_identical(out_cast$lon, ref$lon)
  testthat::expect_true(is.character(out_cast$band_name))
})

testthat::test_that("crop water use validates resolution, stand_frac columns, years, and NA shares", {
  d <- .cwu_data()
  testthat::expect_error(
    whep::build_crop_water_use(resolution = "country", data = d),
    "resolution"
  )

  d_bad_sf <- d
  d_bad_sf$stand_frac <- dplyr::select(d_bad_sf$stand_frac, -"band_name")
  testthat::expect_error(
    whep::build_crop_water_use(data = d_bad_sf),
    "stand_frac"
  )

  testthat::expect_error(
    whep::build_crop_water_use(years = NULL, data = list()),
    "explicit"
  )

  d_na_share <- d
  d_na_share$country_grid$cell_area_frac[1L] <- NA_real_
  testthat::expect_error(
    whep::build_crop_water_use(data = d_na_share),
    "cell_area_frac"
  )
})

testthat::test_that("crop water use mocked reader path and data.table cubes match tibble injection", {
  calls <- new.env(parent = emptyenv())
  calls$log <- list()
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(
      var,
      run_dir = NULL,
      years = NULL,
      monthly = TRUE
    ) {
      calls$log[[length(calls$log) + 1L]] <- list(
        var = var,
        years = years,
        monthly = monthly
      )
      if (identical(var, "cft_airrig_month")) {
        return(.cwu_airrig_fixture())
      }
      if (identical(var, "stand_frac")) {
        return(.cwu_stand_frac_fixture())
      }
      cli::cli_abort("Unexpected variable: {var}")
    },
    .carbon_cell_support = function(geographic_key = "polity") {
      .cwu_grid_fixture()
    },
    .package = "whep"
  )

  mock_grid <- whep::build_crop_water_use(resolution = "grid", years = 2010L)
  ref_grid <- whep::build_crop_water_use(
    resolution = "grid",
    data = .cwu_data()
  )
  testthat::expect_identical(mock_grid, ref_grid)
  testthat::expect_identical(length(calls$log), 2L)
  testthat::expect_identical(calls$log[[1L]]$var, "cft_airrig_month")
  testthat::expect_identical(calls$log[[1L]]$years, 2010L)
  testthat::expect_identical(calls$log[[2L]]$var, "stand_frac")
  testthat::expect_identical(calls$log[[2L]]$years, 2010L)
  testthat::expect_false(calls$log[[2L]]$monthly)

  # data.table airrig_month & stand_frac match tibble inputs without mutating.
  dt_air <- data.table::as.data.table(.cwu_airrig_fixture())
  dt_sf <- data.table::as.data.table(.cwu_stand_frac_fixture())
  snap_air <- data.table::copy(dt_air)
  snap_sf <- data.table::copy(dt_sf)
  dt_data <- list(
    airrig_month = dt_air,
    stand_frac = dt_sf,
    country_grid = .cwu_grid_fixture()
  )
  out_dt_g <- whep::build_crop_water_use(resolution = "grid", data = dt_data)
  out_dt_p <- whep::build_crop_water_use(resolution = "polity", data = dt_data)
  ref_pol <- whep::build_crop_water_use(
    resolution = "polity",
    data = .cwu_data()
  )
  testthat::expect_identical(out_dt_g, ref_grid)
  testthat::expect_identical(out_dt_p, ref_pol)
  testthat::expect_identical(dt_air, snap_air)
  testthat::expect_identical(dt_sf, snap_sf)
  testthat::expect_null(attr(out_dt_g, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(out_dt_p, ".internal.selfref", exact = TRUE))
})

testthat::test_that("all 12 herbaceous CFTs map cleanly and NA crop_group survives polity aggregation", {
  crops <- c(
    "temperate cereals",
    "rice",
    "maize",
    "tropical cereals",
    "pulses",
    "temperate roots",
    "tropical roots",
    "oil crops sunflower",
    "oil crops soybean",
    "oil crops groundnut",
    "oil crops rapeseed",
    "sugarcane"
  )
  testthat::expect_true(all(
    whep:::.cwu_band_group(paste("irrigated", crops)) ==
      "cropland_irrigated_herbaceous"
  ))
  testthat::expect_true(all(
    whep:::.cwu_band_group(paste("rainfed", crops)) ==
      "cropland_rainfed_herbaceous"
  ))

  d <- .cwu_data()
  d$airrig_month <- dplyr::bind_rows(
    d$airrig_month,
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      year = 2010L,
      month = 7L,
      band = 29L,
      band_name = "irrigated others",
      value = 80
    )
  )
  d$stand_frac <- dplyr::bind_rows(
    d$stand_frac,
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      year = 2010L,
      band = 29L,
      band_name = "irrigated others",
      value = 0.25
    )
  )
  pol <- whep::build_crop_water_use(resolution = "polity", data = d)
  oth <- pol[pol$band_name == "irrigated others", ]
  testthat::expect_identical(nrow(oth), 1L)
  testthat::expect_true(is.na(oth$crop_group))
  testthat::expect_equal(oth$airrig_stand_mm, 80)
  testthat::expect_equal(oth$airrig_cell_mm, 20)
})

testthat::test_that("build_crop_water_use carries restricted provenance from every input across resolutions", {
  r_tag <- tibble::tibble(data_access = "restricted")
  for (field in c("airrig_month", "stand_frac", "country_grid")) {
    d <- .cwu_data()
    d[[field]] <- whep::whep_carry_access(d[[field]], r_tag)
    for (res in c("grid", "polity")) {
      out <- whep::build_crop_water_use(resolution = res, data = d)
      testthat::expect_s3_class(out, "whep_restricted_tbl")
      testthat::expect_identical(whep::whep_data_access(out), "restricted")
    }
  }

  # 0-row outputs also retain restricted provenance at both resolutions.
  d_zero <- .cwu_data()
  d_zero$airrig_month <- whep::whep_carry_access(
    dplyr::mutate(d_zero$airrig_month, value = NA_real_),
    r_tag
  )
  for (res in c("grid", "polity")) {
    out0 <- whep::build_crop_water_use(resolution = res, data = d_zero)
    testthat::expect_identical(nrow(out0), 0L)
    testthat::expect_s3_class(out0, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(out0), "restricted")
  }
})

testthat::test_that("0-row airrig_month returns valid 0-row schema at both resolutions without crashing", {
  r_tag <- tibble::tibble(data_access = "restricted")
  air0 <- .cwu_airrig_fixture()[0L, ]
  air0_r <- whep::whep_carry_access(air0, r_tag)
  air0_dt <- data.table::as.data.table(air0)

  for (case in list(
    list(air = air0, sf = .cwu_stand_frac_fixture(), restricted = FALSE),
    list(air = air0, sf = .cwu_stand_frac_fixture()[0L, ], restricted = FALSE),
    list(air = air0_r, sf = .cwu_stand_frac_fixture(), restricted = TRUE),
    list(air = air0_dt, sf = .cwu_stand_frac_fixture(), restricted = FALSE)
  )) {
    d <- list(
      airrig_month = case$air,
      stand_frac = case$sf,
      country_grid = .cwu_grid_fixture()
    )
    g0 <- whep::build_crop_water_use(resolution = "grid", data = d)
    p0 <- whep::build_crop_water_use(resolution = "polity", data = d)
    testthat::expect_identical(nrow(g0), 0L)
    testthat::expect_identical(nrow(p0), 0L)
    testthat::expect_identical(
      names(g0),
      c(
        "lon",
        "lat",
        "polity_code",
        "cell_area_frac",
        "year",
        "month",
        "band",
        "band_name",
        "crop_group",
        "stand_frac",
        "airrig_stand_mm",
        "airrig_cell_mm"
      )
    )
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
    testthat::expect_null(attr(g0, ".internal.selfref", exact = TRUE))
    testthat::expect_null(attr(p0, ".internal.selfref", exact = TRUE))
    if (case$restricted) {
      testthat::expect_s3_class(g0, "whep_restricted_tbl")
      testthat::expect_s3_class(p0, "whep_restricted_tbl")
      testthat::expect_identical(whep::whep_data_access(g0), "restricted")
      testthat::expect_identical(whep::whep_data_access(p0), "restricted")
    }
  }
})

testthat::test_that("polity aggregation returns NA_real_ rather than NaN when total weight is zero", {
  d <- list(
    airrig_month = tibble::tribble(
      ~lon, ~lat, ~year, ~month, ~band, ~band_name,        ~value,
      0.25, 0.25, 2010L, 7L,     19L,   "irrigated maize", 100,
      0.75, 0.25, 2010L, 7L,     19L,   "irrigated maize", 200
    ),
    stand_frac = tibble::tribble(
      ~lon, ~lat, ~year, ~band, ~band_name,        ~value,
      0.25, 0.25, 2010L, 19L,   "irrigated maize", 0.4,
      0.75, 0.25, 2010L, 19L,   "irrigated maize", 0.5
    ),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~cell_area_frac,
      0.25, 0.25, "ARM-1991-2025", 0,
      0.75, 0.25, "AFG-1919-2025", 1
    )
  )
  out <- whep::build_crop_water_use(
    resolution = "polity",
    years = 2010L,
    data = d
  )
  arm <- out[out$polity_code == "ARM-1991-2025", ]
  afg <- out[out$polity_code == "AFG-1919-2025", ]
  testthat::expect_identical(nrow(arm), 1L)
  testthat::expect_true(is.na(arm$airrig_stand_mm))
  testthat::expect_false(is.nan(arm$airrig_stand_mm))
  testthat::expect_true(is.na(arm$airrig_cell_mm))
  testthat::expect_false(is.nan(arm$airrig_cell_mm))

  testthat::expect_equal(afg$airrig_stand_mm, 200)
  testthat::expect_equal(afg$airrig_cell_mm, 100)
})
