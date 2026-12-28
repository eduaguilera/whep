# Raw-states fixture: two 0.5-degree cells, two years (1750, 2000), the 12
# LUH2 v2h state names. Per cell-year the 12 state fractions sum to 1 exactly,
# so the four carbon-balance classes must also sum to 1.
.luh2_raw_fixture <- function() {
  states <- c(
    "c3ann",
    "c4ann",
    "c3per",
    "c4per",
    "c3nfx",
    "pastr",
    "range",
    "primf",
    "secdf",
    "primn",
    "secdn",
    "urban"
  )
  cell_a <- c(
    0.10,
    0.05,
    0.02,
    0.01,
    0.02,
    0.15,
    0.10,
    0.20,
    0.15,
    0.05,
    0.10,
    0.05
  )
  cell_b <- c(
    0.04,
    0.02,
    0.01,
    0.01,
    0.02,
    0.05,
    0.05,
    0.40,
    0.20,
    0.05,
    0.10,
    0.05
  )
  grid <- tidyr::expand_grid(
    tibble::tibble(lon = c(-3.25, 35.25), lat = c(40.25, -1.25)),
    year = c(1750L, 2000L)
  )
  purrr::pmap_dfr(grid, function(lon, lat, year) {
    frac <- if (lon < 0) cell_a else cell_b
    tibble::tibble(
      lon = lon,
      lat = lat,
      year = year,
      land_use = states,
      fraction = frac
    )
  })
}

# Minimal polycell support: each fixture cell wholly inside one polity, holding
# less land than the cell has area (the coast/lake case). The gap between
# `land_area_ha` and `cell_area_ha` is what makes the two `area_basis` choices
# distinguishable, and what a `cell_area_frac = land_area_ha / cell_area_ha`
# definition would remove a second time.
.luh2_country_grid_fixture <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac, ~cell_area_ha, ~land_area_ha,
    -3.25, 40.25, "ESP-1800-2025", 1,               whep:::.cell_area_ha_lat(40.25), 200000,
    35.25, -1.25, "DEU-1990-2025", 1,               whep:::.cell_area_ha_lat(-1.25), 250000
  )
}

test_that("example returns the documented schema", {
  testthat::skip_if_not_installed("pointblank")
  ex <- whep::read_luh2_landuse(example = TRUE)
  pointblank::expect_col_exists(
    ex,
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "land_use",
      "fraction",
      "area_ha",
      "method_land_area"
    )
  )
  testthat::expect_true(all(
    ex$land_use %in% c("cropland", "grassland", "natural", "urban")
  ))
  testthat::expect_true(all(ex$fraction >= 0 & ex$fraction <= 1))
  # the fixture carries a real border cell, so the schema example itself shows
  # one `fraction` shared by two polycells with different `area_ha`
  border <- ex |> dplyr::filter(lon == 9.25, lat == 47.75)
  testthat::expect_setequal(
    border$polity_code,
    c("DEU-1990-2025", "CHE-1800-2025")
  )
  testthat::expect_equal(
    dplyr::n_distinct(round(border$fraction[border$land_use == "cropland"], 7)),
    1L
  )
})

test_that("class mapping sums member states and fractions tile to ~1", {
  raw <- .luh2_raw_fixture()
  out <- whep::read_luh2_landuse(
    resolution = "grid",
    data = list(states = raw, country_grid = .luh2_country_grid_fixture())
  )

  testthat::expect_setequal(
    unique(out$land_use),
    c("cropland", "grassland", "natural", "urban")
  )

  # cropland class aggregates the five crop states for cell A (lon -3.25)
  crop_a <- out |>
    dplyr::filter(lon == -3.25, year == 1750L, land_use == "cropland") |>
    dplyr::pull(fraction)
  testthat::expect_equal(crop_a, 0.10 + 0.05 + 0.02 + 0.01 + 0.02)

  # grassland class aggregates the pastr and range states
  grass_a <- out |>
    dplyr::filter(lon == -3.25, year == 1750L, land_use == "grassland") |>
    dplyr::pull(fraction)
  testthat::expect_equal(grass_a, 0.15 + 0.10)

  # per cell-year the 4 classes tile to ~1
  totals <- out |>
    dplyr::summarise(tot = sum(fraction), .by = c(lon, lat, year)) |>
    dplyr::pull(tot)
  testthat::expect_true(all(abs(totals - 1) < 1e-8))
})

test_that(".cell_area_ha_lat equator ~309100 ha and shrinks with latitude", {
  eq <- whep:::.cell_area_ha_lat(0)
  testthat::expect_equal(eq, 309100, tolerance = 0.01)
  mid <- whep:::.cell_area_ha_lat(45)
  high <- whep:::.cell_area_ha_lat(60)
  testthat::expect_true(eq > mid && mid > high)
  # cos-law: 45-deg cell ~ cos(45) of equatorial
  testthat::expect_equal(mid / eq, cos(45 * pi / 180), tolerance = 0.01)
  # Four 0.25-deg sub-cells tile one 0.5-deg cell exactly in spherical area.
  for (lat5 in c(0.25, 45.25, -60.25, 89.75)) {
    sub_area <- 2 *
      whep:::.cell_area_ha_lat(lat5 - 0.125, step_deg = 0.25) +
      2 * whep:::.cell_area_ha_lat(lat5 + 0.125, step_deg = 0.25)
    testthat::expect_equal(
      sub_area,
      whep:::.cell_area_ha_lat(lat5),
      tolerance = 1e-12
    )
  }
})

# RE-PINNED for DA-26 (C7). Before the migration `area_ha` was
# `fraction * cell_area_ha`, and that identity held only because the centroid
# grid gave every cell wholly to one polity: on a border cell it was already
# false, because `area_ha` was scaled by the polity's share. DA-26 replaces the
# whole-cell area with the polycell's measured land, so the identity that
# survives is the one on the LAND: each class keeps its share of the cell's LUH2
# land and that share is spread over `land_area_ha`. Pinning the old identity
# would pin the defect, so it is restated rather than preserved.
test_that("area_ha is the class share of LUH2 land times the polycell's land", {
  raw <- .luh2_raw_fixture()
  cg <- .luh2_country_grid_fixture()
  out <- whep::read_luh2_landuse(
    resolution = "grid",
    data = list(states = raw, country_grid = cg)
  )
  chk <- out |>
    dplyr::mutate(
      luh2_area = fraction * whep:::.cell_area_ha_lat(lat),
      class_share = luh2_area / sum(luh2_area),
      .by = c(lon, lat, year)
    ) |>
    dplyr::left_join(
      dplyr::select(cg, lon, lat, polity_code, land_area_ha),
      by = c("lon", "lat", "polity_code")
    ) |>
    dplyr::mutate(expected = class_share * land_area_ha)
  testthat::expect_equal(chk$area_ha, chk$expected, tolerance = 1e-6)
  # and the old identity is now false, by the land/cell-area gap
  testthat::expect_false(isTRUE(all.equal(
    chk$area_ha,
    chk$luh2_area,
    tolerance = 1e-6
  )))
})

test_that("the four classes tile the polycell's own measured land", {
  cg <- .luh2_country_grid_fixture()
  out <- whep::read_luh2_landuse(
    resolution = "grid",
    data = list(states = .luh2_raw_fixture(), country_grid = cg)
  )
  tiled <- out |>
    dplyr::summarise(
      total_ha = sum(area_ha),
      .by = c(lon, lat, polity_code, year)
    ) |>
    dplyr::left_join(
      dplyr::select(cg, lon, lat, polity_code, land_area_ha),
      by = c("lon", "lat", "polity_code")
    )
  testthat::expect_equal(tiled$total_ha, tiled$land_area_ha, tolerance = 1e-9)
})

test_that("the class composition is unchanged by the rescale", {
  raw <- .luh2_raw_fixture()
  cg <- .luh2_country_grid_fixture()
  shares <- function(basis) {
    whep::read_luh2_landuse(
      resolution = "grid",
      area_basis = basis,
      data = list(states = raw, country_grid = cg)
    ) |>
      dplyr::mutate(share = area_ha / sum(area_ha), .by = c(lon, lat, year)) |>
      dplyr::arrange(lon, lat, year, land_use) |>
      dplyr::pull(share)
  }
  testthat::expect_equal(shares("polycell_land"), shares("luh2_fraction"))
})

test_that("area_basis = 'luh2_fraction' reproduces the pre-DA-26 areas", {
  # The transitional basis is the exact arithmetic C7 replaced, kept selectable
  # so the crosswalk change and the area change can be measured apart.
  raw <- .luh2_raw_fixture()
  out <- whep::read_luh2_landuse(
    resolution = "grid",
    area_basis = "luh2_fraction",
    data = list(states = raw, country_grid = .luh2_country_grid_fixture())
  )
  testthat::expect_equal(
    out$area_ha,
    out$fraction * whep:::.cell_area_ha_lat(out$lat),
    tolerance = 1e-6
  )
  testthat::expect_true(all(out$method_land_area == "luh2_fraction"))
})

test_that("the chosen area basis is recorded on the output", {
  testthat::skip_if_not_installed("pointblank")
  raw <- .luh2_raw_fixture()
  cg <- .luh2_country_grid_fixture()
  for (basis in c("polycell_land", "luh2_fraction")) {
    for (res in c("grid", "polity")) {
      out <- whep::read_luh2_landuse(
        resolution = res,
        area_basis = basis,
        data = list(states = raw, country_grid = cg)
      )
      pointblank::expect_col_exists(out, "method_land_area")
      testthat::expect_true(all(out$method_land_area == basis))
    }
  }
})

test_that("polycell_land refuses a support with no measured land", {
  # A country grid carrying no land_area_ha must abort rather than silently
  # downgrading the caller's explicit default.
  bare <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    -3.25, 40.25, "ESP-1800-2025", 1
  )
  testthat::expect_error(
    whep::read_luh2_landuse(
      resolution = "grid",
      data = list(states = .luh2_raw_fixture(), country_grid = bare)
    ),
    "land_area_ha"
  )
})

test_that("a border cell's land is partitioned, never duplicated", {
  states <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    land_use = c("c3ann", "pastr"),
    fraction = c(0.4, 0.2)
  )
  support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha, ~cell_area_frac,
    0.25, 40.25, "AAA-1900-2025", 100000,        20000,         0.25,
    0.25, 40.25, "BBB-1900-2025", 100000,        60000,         0.75
  )
  out <- whep::read_luh2_landuse(
    resolution = "grid",
    data = list(states = states, country_grid = support)
  ) |>
    dplyr::arrange(polity_code, land_use)
  # each polycell's classes tile ITS land, and the two together tile the cell's
  testthat::expect_equal(
    out |>
      dplyr::summarise(t = sum(area_ha), .by = polity_code) |>
      dplyr::pull(t),
    c(20000, 60000)
  )
  testthat::expect_equal(sum(out$area_ha), 80000)
  # composition identical in both polities (S-A3: no quantity crosses over)
  testthat::expect_equal(
    out$area_ha[out$polity_code == "AAA-1900-2025"] / 20000,
    out$area_ha[out$polity_code == "BBB-1900-2025"] / 60000
  )
})

test_that("land LUH2 gives no composition for is reported, not invented", {
  states <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    land_use = "c3ann",
    fraction = 0
  )
  support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha, ~cell_area_frac,
    0.25, 40.25, "AAA-1900-2025", 100000,        30000,         1
  )
  testthat::expect_warning(
    out <- whep::read_luh2_landuse(
      resolution = "grid",
      data = list(states = states, country_grid = support)
    ),
    "no land-use composition"
  )
  testthat::expect_equal(sum(out$area_ha), 0)
})

test_that("read_luh2_landuse refuses a support that duplicates a polity cell", {
  support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha, ~cell_area_frac,
    0.25, 40.25, "SDN-2011-2025", 100000,        20000,         0.25,
    0.25, 40.25, "SDN-2011-2025", 100000,        60000,         0.75
  )
  testthat::expect_error(
    whep::read_luh2_landuse(
      resolution = "grid",
      data = list(states = .luh2_raw_fixture(), country_grid = support)
    ),
    "one row per cell"
  )
})

test_that("polity_frac-shaped fractions split LUH2 border cells", {
  states <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    land_use = "c3ann",
    fraction = 1
  )
  cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~polity_frac, ~cell_area_ha,
    0.25, 40.25, "AAA-1900-2025", 0.25,         100,
    0.25, 40.25, "BBB-1900-2025", 0.75,         100
  )

  out <- whep::read_luh2_landuse(
    resolution = "grid",
    area_basis = "luh2_fraction",
    data = list(states = states, country_grid = cell_polity)
  ) |>
    dplyr::arrange(.data$polity_code)
  physical_area <- whep:::.cell_area_ha_lat(40.25)

  testthat::expect_equal(
    out$area_ha,
    physical_area * c(0.25, 0.75),
    tolerance = 1e-6
  )
  testthat::expect_equal(sum(out$area_ha), physical_area, tolerance = 1e-6)
})

test_that("1750 is retrievable when the source covers it", {
  raw <- .luh2_raw_fixture()
  out <- whep::read_luh2_landuse(
    years = 1750L,
    data = list(states = raw, country_grid = .luh2_country_grid_fixture())
  )
  testthat::expect_true(all(out$year == 1750L))
  testthat::expect_true(nrow(out) > 0L)
})

test_that("polity resolution sums area_ha to (polity_code, year, land_use)", {
  testthat::skip_if_not_installed("pointblank")
  raw <- .luh2_raw_fixture()
  out <- whep::read_luh2_landuse(
    resolution = "polity",
    data = list(states = raw, country_grid = .luh2_country_grid_fixture())
  )
  pointblank::expect_col_exists(
    out,
    c("polity_code", "year", "land_use", "area_ha")
  )
  testthat::expect_false(any(c("lon", "lat", "area_code") %in% names(out)))
  testthat::expect_setequal(
    unique(out$polity_code),
    c("ESP-1800-2025", "DEU-1990-2025")
  )
})

test_that(".luh2_nc_years defaults to calendar years 850..end, not indices", {
  # time_len = 1166 -> a complete v2h file spanning 850..2015. The default must
  # be calendar years (base 850), never bare 1-based time indices (1..1166),
  # which would be mis-read as pre-850 calendar years and abort.
  testthat::local_mocked_bindings(.luh2_time_len_nc = function(nc_path) 1166L)
  yrs <- whep:::.luh2_nc_years("ignored.nc")
  testthat::expect_equal(yrs[1], 850L)
  testthat::expect_equal(yrs[length(yrs)], 2015L)
  testthat::expect_equal(length(yrs), 1166L)
  testthat::expect_false(any(yrs < 850L))
})

# Record which nc path each source dispatch resolved to, without reading it.
.luh2_mock_nc_reader <- function() {
  testthat::local_mocked_bindings(
    .luh2_read_states_nc = function(
      nc_path,
      years = NULL,
      origin = "local",
      beyond_horizon = "error"
    ) {
      tibble::tibble(
        nc_path = nc_path,
        origin = origin,
        year = years,
        beyond_horizon = beyond_horizon
      )
    },
    .package = "whep",
    .env = parent.frame()
  )
}

test_that("a local tree is preferred over a 6.7 GB download", {
  # Issue #457: the Zenodo payload is byte-identical to what a local tree holds,
  # so there is nothing to gain from re-fetching 6.7 GB when the file is present.
  states_dir <- withr::local_tempdir()
  file.create(file.path(states_dir, "states.nc"))
  .luh2_mock_nc_reader()
  testthat::local_mocked_bindings(
    .luh2_states_dir = function() states_dir,
    .luh2_zenodo_states = function(...) {
      stop("Zenodo must not be reached while a local tree exists")
    },
    .package = "whep"
  )

  out <- whep:::.luh2_read_states_source(years = 1750L)
  testthat::expect_equal(out$origin, "local")
  testthat::expect_equal(out$nc_path, file.path(states_dir, "states.nc"))
})

test_that("states_source = 'zenodo' ignores a local tree", {
  # The reproducibility lever: insist on the checksum-verified reference vintage
  # even when WHEP_LUH2_DIR holds something.
  states_dir <- withr::local_tempdir()
  file.create(file.path(states_dir, "states.nc"))
  .luh2_mock_nc_reader()
  testthat::local_mocked_bindings(
    .luh2_states_dir = function() states_dir,
    .luh2_zenodo_states = function(...) "/cache/states.nc",
    .package = "whep"
  )

  out <- whep:::.luh2_read_states_source(
    years = 1750L,
    states_source = "zenodo"
  )
  testthat::expect_equal(out$origin, "zenodo")
  testthat::expect_equal(out$nc_path, "/cache/states.nc")
})

test_that("auto downloads from Zenodo when there is no local tree", {
  .luh2_mock_nc_reader()
  testthat::local_mocked_bindings(
    .luh2_states_dir = function() "",
    .luh2_zenodo_states = function(...) "/cache/states.nc",
    .package = "whep"
  )

  out <- whep:::.luh2_read_states_source(years = 1750L)
  testthat::expect_equal(out$origin, "zenodo")
})

test_that("states_source = 'local' aborts rather than downloading", {
  .luh2_mock_nc_reader()
  testthat::local_mocked_bindings(
    .luh2_states_dir = function() "",
    .luh2_zenodo_states = function(...) {
      stop("Zenodo must not be reached when the local tree was asked for")
    },
    .package = "whep"
  )

  testthat::expect_error(
    whep:::.luh2_read_states_source(years = 1750L, states_source = "local"),
    "No local LUH2 states tree"
  )
})

test_that("an unset LUH2 directory cannot select a current-directory file", {
  temp_dir <- withr::local_tempdir()
  withr::local_dir(temp_dir)
  file.create("states.nc")
  testthat::local_mocked_bindings(
    .luh2_states_dir = function() "",
    .package = "whep"
  )

  testthat::expect_null(whep:::.luh2_local_states_nc())
})

# ---- Zenodo cache ----------------------------------------------------------

test_that("a cached states.nc of the published size is not re-downloaded", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "states.nc")
  writeBin(raw(1L), path)
  # stand in for the 6.7 GB payload: claim its size rather than allocating it
  testthat::local_mocked_bindings(
    .luh2_states_bytes = function() 1,
    .package = "whep"
  )

  out <- whep:::.luh2_zenodo_states(
    dir = dir,
    download = function(...) stop("a full cache must not re-download")
  )
  testthat::expect_equal(out, path)
})

test_that("a truncated cached file is re-downloaded, not read", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "states.nc")
  writeBin(raw(2L), path)
  testthat::local_mocked_bindings(
    .luh2_states_bytes = function() 100,
    .package = "whep"
  )

  state <- new.env(parent = emptyenv())
  state$called <- FALSE
  out <- whep:::.luh2_zenodo_states(
    dir = dir,
    download = function(p) {
      state$called <- TRUE
      p
    }
  )
  testthat::expect_true(state$called)
  testthat::expect_equal(out, path)
})

test_that("a download that fails its MD5 is deleted, not kept", {
  # A kept mismatching file of the right size would pass the cheap size check
  # forever after, so verification must remove it.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "states.nc")
  writeBin(as.raw(1:4), path)

  testthat::expect_error(
    whep:::.luh2_verify_download(path, 0L),
    "does not match the published MD5"
  )
  testthat::expect_false(file.exists(path))
})

test_that("a download error is reported with the manual instruction", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "states.nc")

  testthat::expect_error(
    whep:::.luh2_verify_download(path, simpleError("host unreachable")),
    "host unreachable"
  )
})

test_that("the download lifts R's timeout entirely, then restores it", {
  # R's default download timeout is 60 s: a 6.7 GB fetch cannot finish inside
  # that, and any finite replacement is a guess about someone else's bandwidth.
  # 0 disables the timeout in libcurl (verified: a 75 s drip completes under 0
  # and is cut off at exactly 60.0 s under 60), so it must be exactly 0 here --
  # max(old, 0) would silently leave the 60 s default in place.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "states.nc")
  withr::local_options(timeout = 60)
  state <- new.env(parent = emptyenv())
  state$seen <- NULL

  testthat::expect_error(
    whep:::.luh2_download_states(
      path,
      fetch = function(p) {
        state$seen <- getOption("timeout")
        writeBin(as.raw(1:4), p)
        0L
      }
    ),
    "does not match the published MD5"
  )
  testthat::expect_identical(state$seen, 0L)
  testthat::expect_equal(getOption("timeout"), 60)
})

test_that("a matching download passes verification", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "states.nc")
  writeBin(as.raw(1:4), path)
  digest <- unname(tools::md5sum(path))
  testthat::local_mocked_bindings(
    .luh2_states_md5 = function() digest,
    .package = "whep"
  )

  testthat::expect_equal(whep:::.luh2_verify_download(path, 0L), path)
  testthat::expect_true(file.exists(path))
})

test_that("the published Zenodo identifiers are the ones that were verified", {
  # These three constants are the whole provenance guarantee; a silent edit to
  # any of them would let a different product through as the reference vintage.
  testthat::expect_equal(
    whep:::.luh2_states_md5(),
    "411ef3d657c3108942954c895f658a17"
  )
  testthat::expect_equal(whep:::.luh2_states_bytes(), 6657587367)
  testthat::expect_equal(whep:::.luh2_states_doi(), "10.5281/zenodo.15556812")
  testthat::expect_match(whep:::.luh2_states_url(), "records/15556812")
})

test_that("the retired luh2_v2h_states pin is no longer registered", {
  # Issue #457: the pin was a byte-identical, unversioned mirror of the Zenodo
  # asset. Leaving the row behind would keep a second acquisition path alive.
  testthat::expect_false("luh2_v2h_states" %in% whep::whep_inputs$alias)
})

# Build a tiny synthetic LUH2 v2h states.nc (native grid, one time slice = year
# 850) carrying the 12 state fractions, so the real NetCDF parser and class
# mapper can be smoke-tested on CI without the 6.7 GB real states.nc.
# `global_attrs` writes the CF global attributes the vintage is read from.
.luh2_fixture_states_nc <- function(
  global_attrs = list(source_id = "UofMD-landState-LUH2-GCB2022")
) {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  lon <- c(-179.875, -179.625, -179.375, -179.125)
  lat <- c(89.875, 89.625)
  frac <- c(
    c3ann = 0.10,
    c4ann = 0.02,
    c3per = 0.01,
    c4per = 0.00,
    c3nfx = 0.02,
    pastr = 0.20,
    range = 0.05,
    primf = 0.40,
    secdf = 0.05,
    primn = 0.02,
    secdn = 0.01,
    urban = 0.05
  )
  fill <- 1e20
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  dim_time <- ncdf4::ncdim_def("time", "years since 850-1-1", 0)
  vars <- lapply(names(frac), \(s) {
    ncdf4::ncvar_def(s, "1", list(dim_lon, dim_lat, dim_time), missval = fill)
  })
  path <- file.path(dir, "states.nc")
  nc <- ncdf4::nc_create(path, vars)
  for (s in names(frac)) {
    arr <- array(frac[[s]], dim = c(length(lon), length(lat), 1L))
    arr[1L, 1L, 1L] <- fill # one ocean sub-cell -> NA, to exercise the drop
    ncdf4::ncvar_put(nc, s, arr)
  }
  for (nm in names(global_attrs)) {
    ncdf4::ncatt_put(nc, 0, nm, global_attrs[[nm]])
  }
  ncdf4::nc_close(nc)
  list(
    path = path,
    year = 850L,
    cropland = sum(frac[c("c3ann", "c4ann", "c3per", "c4per", "c3nfx")])
  )
}

test_that("states.nc parser reads a synthetic file and maps 12 states to 4 classes", {
  testthat::skip_if_not_installed("pointblank")
  fx <- .luh2_fixture_states_nc()
  states <- whep:::.luh2_read_states_nc(fx$path, years = fx$year)

  pointblank::expect_col_exists(
    states,
    c("lon", "lat", "year", "land_use", "fraction")
  )
  testthat::expect_true(all(states$year == 850L))
  testthat::expect_true(all(
    states$fraction >= -1e-9 & states$fraction <= 1.001
  ))
  # all 12 native states survive the slice/aggregate
  testthat::expect_setequal(
    unique(states$land_use),
    c(
      "c3ann",
      "c4ann",
      "c3per",
      "c4per",
      "c3nfx",
      "pastr",
      "range",
      "primf",
      "secdf",
      "primn",
      "secdn",
      "urban"
    )
  )

  mapped <- whep:::.luh2_map_classes(states)
  testthat::expect_setequal(
    unique(mapped$land_use),
    c("cropland", "grassland", "natural", "urban")
  )
  # 12 -> 4 conserves fraction: cropland = sum of the five crop states. The
  # fully-present 0.5-degree cell reaches the exact sum (ocean-adjacent cells
  # fall short by their dropped ocean area, so use the max cell).
  crop <- mapped$fraction[mapped$land_use == "cropland"]
  testthat::expect_true(all(crop > 0 & crop <= fx$cropland + 1e-6))
  testthat::expect_equal(max(crop), fx$cropland, tolerance = 1e-6)
})

test_that("the LUH2 vintage read is recorded on the result", {
  testthat::skip_if_not_installed("pointblank")
  # Issue #457: the base v2h release (850-2015) and the Global Carbon Budget
  # variants (850-2022) are different products, so a result must say which one
  # produced it instead of citing the base release by assumption.
  fx <- .luh2_fixture_states_nc()
  states <- whep:::.luh2_read_states_nc(
    fx$path,
    years = fx$year,
    origin = "zenodo"
  )
  prov <- whep::get_provenance(states)

  pointblank::expect_col_exists(
    prov,
    c("input_alias", "input_version", "input_origin", "input_source_id")
  )
  testthat::expect_equal(prov$input_alias, "luh2_states")
  testthat::expect_equal(prov$input_source_id, "UofMD-landState-LUH2-GCB2022")
  testthat::expect_equal(prov$input_origin, "zenodo")
  testthat::expect_equal(prov$input_first_year, 850L)
  testthat::expect_equal(prov$input_last_year, 850L)
  # the Zenodo record is only claimed when the verified download was the source
  testthat::expect_equal(prov$input_version, "10.5281/zenodo.15556812")

  local_read <- whep:::.luh2_read_states_nc(fx$path, years = fx$year)
  local_prov <- whep::get_provenance(local_read)
  testthat::expect_equal(local_prov$input_origin, "local")
  testthat::expect_true(is.na(local_prov$input_version))
})

test_that("a base-v2h file without source_id falls back to its other attributes", {
  fx <- .luh2_fixture_states_nc(
    global_attrs = list(dataset_version_number = "LUH2 v2h")
  )
  testthat::expect_equal(
    whep:::.luh2_nc_source_id(fx$path),
    "LUH2 v2h"
  )

  bare <- .luh2_fixture_states_nc(global_attrs = list())
  testthat::expect_true(is.na(whep:::.luh2_nc_source_id(bare$path)))
})

test_that("read_luh2_landuse carries the vintage through to its output", {
  fx <- .luh2_fixture_states_nc()
  testthat::local_mocked_bindings(
    .luh2_read_states_source = function(years = NULL, ...) {
      whep:::.luh2_read_states_nc(fx$path, years = years, origin = "zenodo")
    },
    .sci_read_country_grid = function(...) {
      tibble::tibble(
        lon = -179.75,
        lat = 89.75,
        polity_code = "ESP-1800-2025",
        cell_area_frac = 1,
        cell_area_ha = whep:::.cell_area_ha_lat(89.75),
        land_area_ha = 1000
      )
    },
    .package = "whep"
  )

  out <- whep::read_luh2_landuse(resolution = "grid", years = fx$year)
  testthat::expect_equal(
    whep::get_provenance(out)$input_source_id,
    "UofMD-landState-LUH2-GCB2022"
  )

  # injected states carry no vintage, so no record is invented for them
  plain <- whep::read_luh2_landuse(
    data = list(
      states = .luh2_raw_fixture(),
      country_grid = .luh2_country_grid_fixture()
    )
  )
  testthat::expect_null(whep::get_provenance(plain))
})

test_that("real Zenodo cache smoke test (skipped when not populated)", {
  # 6.7 GB: never download during a test run. Only assert against a cache that
  # some earlier real run already filled.
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  testthat::skip_if_not_installed("ncdf4")
  cached <- file.path(whep:::.luh2_cache_dir(), "states.nc")
  testthat::skip_if(
    !file.exists(cached),
    "LUH2 Zenodo cache not populated"
  )
  testthat::expect_true(whep:::.luh2_cached_size_ok(cached))
  testthat::expect_equal(
    whep:::.luh2_nc_source_id(cached),
    whep:::.luh2_reference_source_id()
  )
  # the cache is only ever written after an MD5 match, so it must still match
  testthat::expect_equal(
    unname(tools::md5sum(cached)),
    whep:::.luh2_states_md5()
  )
})

# ---- Real states.nc smoke test ---------------------------------------------
# The real grid from wherever this machine has it: a WHEP_LUH2_DIR tree if one is
# set, else the populated Zenodo cache. Resolving both matters because the
# canonical home is now the cache, so keying these plausibility checks on the env
# var alone would silently stop exercising them.
.luh2_test_states_path <- function() {
  local_nc <- file.path(Sys.getenv("WHEP_LUH2_DIR", ""), "states.nc")
  if (nzchar(Sys.getenv("WHEP_LUH2_DIR")) && file.exists(local_nc)) {
    return(local_nc)
  }
  file.path(whep:::.luh2_cache_dir(), "states.nc")
}

# The arguments a real-data read needs. C7 moved the default reader onto the
# polycell support; when that artifact is not published the same states.nc is
# still read, on the transitional basis over the centroid grid, so the reader
# itself stays covered instead of the whole block skipping. Which basis ran is
# printed, never left implicit.
.luh2_test_read_args <- function() {
  support <- try(
    whep:::.carbon_cell_support(geographic_key = "polity"),
    silent = TRUE
  )
  if (!inherits(support, "try-error")) {
    cat("[real-states read on the polycell support]\n")
    return(list(basis = "polycell_land", grid = support))
  }
  testthat::skip("polycell support unavailable")
}

test_that("the real states.nc reads at 0.5 deg with plausible year-2000 land use", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if(
    !file.exists(.luh2_test_states_path()),
    "no real LUH2 states.nc present"
  )
  args <- suppressWarnings(.luh2_test_read_args())
  out <- suppressWarnings(whep::read_luh2_landuse(
    resolution = "grid",
    years = 2000L,
    area_basis = args$basis,
    data = list(country_grid = args$grid)
  ))
  local_states <- whep:::.luh2_read_states_nc(
    .luh2_test_states_path(),
    years = 2000L,
    origin = "local"
  )

  # 0.5-degree grid on the standard 0.5 centres
  testthat::expect_true(all(out$year == 2000L))
  lon_off <- (out$lon + 179.75) %% 0.5
  lat_off <- (out$lat - 83.75) %% 0.5
  testthat::expect_true(all(abs(pmin(lon_off, 0.5 - lon_off)) < 1e-6))
  testthat::expect_true(all(abs(pmin(lat_off, 0.5 - lat_off)) < 1e-6))

  # fractions in 0..1
  testthat::expect_true(all(out$fraction >= -1e-9 & out$fraction <= 1 + 1e-6))

  # Per-COMPARTMENT 4-class totals: inland cells tile to ~1; coastal cells fall
  # short by their ocean fraction, so nothing exceeds ~1 and inland hits 1.
  #
  # Grouped on `area_code` as well as the cell. `fraction` is a share of the
  # COMPARTMENT under `area_basis = "polycell_land"`, so summing a border cell
  # over `(lon, lat)` alone adds one whole partition per polity sharing it and
  # reads 2, 3 or 4. That is not an over-tiling: measured on the published
  # support, 4,603 cells exceed 1.02 that way and NONE does per compartment.
  # The grouping was equivalent while the centroid grid gave every cell exactly
  # one row, which is why it survived until the polycell basis first ran.
  totals <- out |>
    dplyr::summarise(tot = sum(fraction), .by = c(lon, lat, polity_code))
  testthat::expect_true(all(totals$tot < 1.02))
  # a fully-inland central-Europe cell tiles to ~1, whichever polity holds it
  ce_tot <- totals |>
    dplyr::filter(abs(lon - 9.25) < 0.01, abs(lat - 48.25) < 0.01) |>
    dplyr::pull(tot)
  testthat::expect_true(length(ce_tot) >= 1L)
  testthat::expect_true(all(abs(ce_tot - 1) < 0.02))

  # that central-Europe cell has meaningful cropland
  crop_ce <- out |>
    dplyr::filter(
      abs(lon - 9.25) < 0.01,
      abs(lat - 48.25) < 0.01,
      land_use == "cropland"
    ) |>
    dplyr::pull(fraction)
  testthat::expect_true(length(crop_ce) == 1L && crop_ce > 0.1)

  # Global cropland area: the country-grid join (centroid rasterization) only
  # retains cells assignable to a polity, so it undercounts the physical
  # global total. Verify the reader's own aggregation against the ~1.5 Gha
  # literature value on the pre-join gridded classes.
  phys <- local_states |>
    whep:::.luh2_map_classes()
  phys$area_ha <- phys$fraction * whep:::.cell_area_ha_lat(phys$lat)
  gcrop <- phys |>
    dplyr::filter(land_use == "cropland") |>
    dplyr::summarise(gha = sum(area_ha) / 1e9) |>
    dplyr::pull(gha)
  gland <- sum(phys$area_ha) / 1e9
  cat(
    "\nYear-2000 global cropland (Gha):",
    round(gcrop, 3),
    "| total land (Gha):",
    round(gland, 3),
    "\n"
  )
  print(utils::head(as.data.frame(out)))
  testthat::expect_true(gcrop > 1.3 && gcrop < 1.7)
  testthat::expect_true(gland > 12 && gland < 14)
})

test_that("the real states.nc is readable for 1750", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if(
    !file.exists(.luh2_test_states_path()),
    "no real LUH2 states.nc present"
  )
  args <- suppressWarnings(.luh2_test_read_args())
  out <- suppressWarnings(whep::read_luh2_landuse(
    resolution = "grid",
    years = 1750L,
    area_basis = args$basis,
    data = list(country_grid = args$grid)
  ))
  testthat::expect_true(all(out$year == 1750L))
  testthat::expect_true(nrow(out) > 0L)
  testthat::expect_true(
    whep::get_provenance(out)$input_origin %in% c("local", "zenodo")
  )
})

test_that("the real reference states.nc matches its published MD5", {
  # Issue #457: the retired pin was byte-identical to the Zenodo asset. That is
  # what makes the published MD5 usable as the vintage check rather than a
  # recorded claim -- assert it against the real file when one is present.
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  testthat::skip_if_not_installed("ncdf4")
  real_nc <- .luh2_test_states_path()
  testthat::skip_if(!file.exists(real_nc), "no real LUH2 states.nc present")
  testthat::skip_if(
    whep:::.luh2_nc_source_id(real_nc) != whep:::.luh2_reference_source_id(),
    "the real states.nc is a different LUH2 vintage than the reference"
  )

  testthat::expect_equal(file.size(real_nc), whep:::.luh2_states_bytes())
  testthat::expect_equal(
    unname(tools::md5sum(real_nc)),
    whep:::.luh2_states_md5()
  )
})

test_that("an off-vintage local tree warns instead of passing silently", {
  fx <- .luh2_fixture_states_nc(
    global_attrs = list(source_id = "LUH2 v2h")
  )
  testthat::expect_warning(
    whep:::.luh2_read_states_nc(fx$path, years = fx$year, origin = "local"),
    "not the reference vintage"
  )
  # the reference vintage, and any non-local origin, stay quiet
  ref <- .luh2_fixture_states_nc()
  testthat::expect_no_warning(
    whep:::.luh2_read_states_nc(ref$path, years = ref$year, origin = "local")
  )
})

# ---- LUH2 time-index resolution (whep#256) ---------------------------------

test_that(".luh2_clamped_time_idx maps calendar years to 1-based indices", {
  # Reference GCB2022 vintage: 1173 steps, 850..2022. Index 1 is year 850,
  # which the states.nc time axis confirms ("years since 850-01-01", time[1]=0).
  testthat::local_mocked_bindings(.luh2_time_len_nc = function(nc_path) 1173L)
  testthat::expect_equal(whep:::.luh2_clamped_time_idx("x.nc", 850L), 1L)
  testthat::expect_equal(whep:::.luh2_clamped_time_idx("x.nc", 1850L), 1001L)
  testthat::expect_equal(whep:::.luh2_clamped_time_idx("x.nc", 2022L), 1173L)
})

test_that(".luh2_clamped_time_idx aborts past the record by default and clamps under hold_last (#1822)", {
  testthat::local_mocked_bindings(.luh2_time_len_nc = function(nc_path) 1173L)
  err <- testthat::expect_error(
    whep:::.luh2_clamped_time_idx("x.nc", 2023L),
    class = "whep_luh2_horizon"
  )
  testthat::expect_match(conditionMessage(err), "2023")
  testthat::expect_match(conditionMessage(err), "2022")

  testthat::expect_warning(
    idx <- whep:::.luh2_clamped_time_idx(
      "x.nc",
      2023L,
      beyond_horizon = "hold_last"
    ),
    "reusing the 2022 slice",
    class = "whep_luh2_horizon_held"
  )
  testthat::expect_equal(idx, 1173L)
  # The base v2h release stops at 2015, so the same call clamps 7 years there.
  testthat::local_mocked_bindings(.luh2_time_len_nc = function(nc_path) 1166L)
  testthat::expect_error(
    whep:::.luh2_clamped_time_idx("x.nc", 2022L),
    class = "whep_luh2_horizon"
  )
  testthat::expect_warning(
    idx <- whep:::.luh2_clamped_time_idx(
      "x.nc",
      2022L,
      beyond_horizon = "hold_last"
    ),
    "reusing the 2015 slice",
    class = "whep_luh2_horizon_held"
  )
  testthat::expect_equal(idx, 1166L)
})

test_that(".luh2_clamped_time_idx aborts before the record starts", {
  testthat::local_mocked_bindings(.luh2_time_len_nc = function(nc_path) 1173L)
  # No slice exists to reuse below 850 CE, so clamping would invent data.
  for (pol in c("error", "hold_last")) {
    testthat::expect_error(
      whep:::.luh2_clamped_time_idx("x.nc", 849L, beyond_horizon = pol),
      "precedes the LUH2 v2h record",
      class = "whep_luh2_horizon"
    )
  }
})

test_that("a year inside the record resolves without warning", {
  testthat::local_mocked_bindings(.luh2_time_len_nc = function(nc_path) 1173L)
  testthat::expect_no_warning(
    whep:::.luh2_clamped_time_idx("x.nc", 2022L)
  )
})

# ---- Policy 11: pure polity_code-only execution and numerical parity --------

test_that("read_luh2_landuse refuses area_code-only support without polity_code", {
  raw <- .luh2_raw_fixture()
  cg_legacy <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~cell_area_frac, ~cell_area_ha, ~land_area_ha,
    -3.25, 40.25, 203L,       1,               whep:::.cell_area_ha_lat(40.25), 200000
  )
  testthat::expect_error(
    whep::read_luh2_landuse(
      resolution = "grid",
      data = list(states = raw, country_grid = cg_legacy)
    ),
    "polity_code"
  )
})

test_that("read_luh2_landuse promotes reporting_polity_code and enforces polity invariants", {
  states <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    land_use = c("c3ann", "pastr"),
    fraction = c(0.4, 0.2)
  )
  support <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~cell_area_ha, ~land_area_ha, ~cell_area_frac,
    0.25, 40.25, "ESP-1800-2025", 100000,       20000,         0.25,
    0.25, 40.25, "DEU-1990-2025", 100000,       60000,         0.75
  )
  out <- whep::read_luh2_landuse(
    resolution = "grid",
    data = list(states = states, country_grid = support)
  )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_equal(sum(out$area_ha), 80000)

  # reporting_polity_code promotes cleanly via Boundary-1 .ensure_polity_key().
  rep_support <- dplyr::rename(support, reporting_polity_code = polity_code)
  out_rep <- whep::read_luh2_landuse(
    resolution = "grid",
    data = list(states = states, country_grid = rep_support)
  )
  testthat::expect_false("area_code" %in% names(out_rep))
  testthat::expect_equal(out_rep$area_ha, out$area_ha)

  # Composition gap warns on pure polity_code support.
  zero_states <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    land_use = "c3ann",
    fraction = 0
  )
  testthat::expect_warning(
    gap_out <- whep::read_luh2_landuse(
      resolution = "grid",
      data = list(states = zero_states, country_grid = support[1, ])
    ),
    "no land-use composition"
  )
  testthat::expect_equal(sum(gap_out$area_ha), 0)

  # Duplicate (lon, lat, polity_code) is refused.
  dup <- dplyr::bind_rows(support[1, ], support[1, ])
  testthat::expect_error(
    whep::read_luh2_landuse(
      resolution = "grid",
      data = list(states = states, country_grid = dup)
    ),
    class = "whep_polity_grid_duplicate"
  )
})

# ---- Unified beyond_horizon policy (#1822) ----------------------------------

.luh2_states_2022_fixture <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~year, ~land_use, ~fraction,
    -3.25, 40.25, 2021L, "c3ann",   0.20,
    -3.25, 40.25, 2021L, "pastr",   0.30,
    -3.25, 40.25, 2021L, "primf",   0.50,
    -3.25, 40.25, 2022L, "c3ann",   0.35,
    -3.25, 40.25, 2022L, "pastr",   0.25,
    -3.25, 40.25, 2022L, "primf",   0.40
  )
}

test_that("read_luh2_landuse aborts on 2023 by default and holds 2022 under hold_last (#1822)", {
  states <- .luh2_states_2022_fixture()
  cg <- .luh2_country_grid_fixture()[1L, ]

  err <- testthat::expect_error(
    whep::read_luh2_landuse(
      resolution = "grid",
      years = 2023L,
      data = list(states = states, country_grid = cg)
    ),
    class = "whep_luh2_horizon"
  )
  testthat::expect_match(conditionMessage(err), "2023")
  testthat::expect_match(conditionMessage(err), "2022")

  # Mixed in-horizon + 2023 also aborts under default "error".
  testthat::expect_error(
    whep::read_luh2_landuse(
      resolution = "grid",
      years = c(2022L, 2023L),
      data = list(states = states, country_grid = cg)
    ),
    class = "whep_luh2_horizon"
  )

  # Opt-in hold_last reuses 2022 slice, warns, stamps method_luh2 and held_years.
  for (res in c("grid", "polity")) {
    testthat::expect_warning(
      out <- whep::read_luh2_landuse(
        resolution = res,
        years = c(2022L, 2023L),
        beyond_horizon = "hold_last",
        data = list(states = states, country_grid = cg)
      ),
      "2023",
      class = "whep_luh2_horizon_held"
    )
    y22 <- dplyr::filter(out, .data$year == 2022L) |>
      dplyr::arrange(.data$land_use)
    y23 <- dplyr::filter(out, .data$year == 2023L) |>
      dplyr::arrange(.data$land_use)

    testthat::expect_equal(nrow(y23), nrow(y22))
    testthat::expect_equal(y23$area_ha, y22$area_ha, tolerance = 1e-12)
    testthat::expect_true(all(y22$method_luh2 == "luh2"))
    testthat::expect_true(all(y23$method_luh2 == "luh2_held"))
    testthat::expect_equal(attr(out, "held_years"), 2023L)
  }

  # In-horizon reads stay silent and stamp "luh2" with empty held_years.
  in_range <- testthat::expect_no_warning(
    whep::read_luh2_landuse(
      resolution = "grid",
      years = 2022L,
      data = list(states = states, country_grid = cg)
    )
  )
  testthat::expect_true(all(in_range$method_luh2 == "luh2"))
  testthat::expect_equal(attr(in_range, "held_years"), integer(0L))
})

test_that("read_luh2_landuse NetCDF path enforces beyond_horizon and records provenance (#1822)", {
  fx <- .luh2_fixture_states_nc()
  cg <- tibble::tibble(
    lon = -179.75,
    lat = 89.75,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1,
    cell_area_ha = whep:::.cell_area_ha_lat(89.75),
    land_area_ha = 1000
  )
  testthat::local_mocked_bindings(
    .luh2_local_states_nc = function() fx$path,
    .package = "whep"
  )

  # Archive ends in 850; requesting 851 aborts by default.
  err <- testthat::expect_error(
    whep::read_luh2_landuse(
      resolution = "grid",
      years = 851L,
      states_source = "local",
      data = list(country_grid = cg)
    ),
    class = "whep_luh2_horizon"
  )
  testthat::expect_match(conditionMessage(err), "851")
  testthat::expect_match(conditionMessage(err), "850")

  # Direct .luh2_read_states_nc_year follows the same unified rule.
  testthat::expect_error(
    whep:::.luh2_read_states_nc_year(fx$path, 851L),
    class = "whep_luh2_horizon"
  )
  testthat::expect_warning(
    held_yr <- whep:::.luh2_read_states_nc_year(
      fx$path,
      851L,
      beyond_horizon = "hold_last"
    ),
    class = "whep_luh2_horizon_held"
  )
  testthat::expect_true(all(held_yr$year == 851L))

  # Opt-in hold_last via read_luh2_landuse warns, reuses 850 slice, and records
  # held_years in both attr() and get_provenance().
  testthat::expect_warning(
    out <- whep::read_luh2_landuse(
      resolution = "grid",
      years = c(850L, 851L),
      states_source = "local",
      beyond_horizon = "hold_last",
      data = list(country_grid = cg)
    ),
    "851",
    class = "whep_luh2_horizon_held"
  )
  y50 <- dplyr::filter(out, .data$year == 850L) |>
    dplyr::arrange(.data$land_use)
  y51 <- dplyr::filter(out, .data$year == 851L) |>
    dplyr::arrange(.data$land_use)
  testthat::expect_equal(y51$fraction, y50$fraction, tolerance = 1e-12)
  testthat::expect_equal(y51$area_ha, y50$area_ha, tolerance = 1e-12)
  testthat::expect_true(all(y50$method_luh2 == "luh2"))
  testthat::expect_true(all(y51$method_luh2 == "luh2_held"))
  testthat::expect_equal(attr(out, "held_years"), 851L)
  testthat::expect_equal(whep::get_provenance(out)$held_years[[1L]], 851L)
})

test_that("read_luh2_landuse returns clean tibbles and preserves restricted access", {
  states <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~land_use, ~fraction,
    -3.25, 40.25, 2015L, "c3ann",   0.30,
    -3.25, 40.25, 2015L, "c4ann",   0.10,
    -3.25, 40.25, 2015L, "pastr",   0.25,
    -3.25, 40.25, 2015L, "primf",   0.20,
    -3.25, 40.25, 2015L, "urban",   0.05
  )
  cg <- tibble::tibble(
    lon = -3.25,
    lat = 40.25,
    polity_code = "ESP-1939-2025",
    cell_area_frac = 1,
    cell_area_ha = whep:::.cell_area_ha_lat(40.25),
    land_area_ha = 200000
  )

  for (res_mode in c("grid", "polity")) {
    for (basis in c("polycell_land", "luh2_fraction")) {
      out <- whep::read_luh2_landuse(
        resolution = res_mode,
        years = 2015L,
        area_basis = basis,
        data = list(states = states, country_grid = cg)
      )
      testthat::expect_s3_class(out, "tbl_df")
      testthat::expect_null(attr(out, ".internal.selfref"))
      testthat::expect_identical(whep::whep_data_access(out), "unknown")
    }
  }

  restricted_states <- whep:::.mark_restricted_derived(states)
  out_grid <- whep::read_luh2_landuse(
    resolution = "grid",
    years = 2015L,
    data = list(states = restricted_states, country_grid = cg)
  )
  out_pol <- whep::read_luh2_landuse(
    resolution = "polity",
    years = c(2015L, 2016L),
    beyond_horizon = "hold_last",
    data = list(states = restricted_states, country_grid = cg)
  ) |>
    suppressWarnings()
  testthat::expect_identical(whep::whep_data_access(out_grid), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_pol), "restricted")

  # Unmapped-only states and all-NA ocean slice return typed zero-row tibbles.
  unknown_only <- tibble::tibble(
    lon = -3.25,
    lat = 40.25,
    year = 2015L,
    land_use = "bogus_state",
    fraction = 0.2
  )
  testthat::expect_warning(
    empty_mapped <- whep:::.luh2_map_classes(unknown_only),
    "Unmapped LUH2 state"
  )
  testthat::expect_identical(nrow(empty_mapped), 0L)
  testthat::expect_null(attr(empty_mapped, ".internal.selfref"))
  testthat::expect_identical(
    names(empty_mapped),
    c("lon", "lat", "year", "land_use", "fraction")
  )

  ocean_mat <- matrix(NA_real_, nrow = 2L, ncol = 2L)
  empty_slice <- whep:::.luh2_slice_to_cells(
    ocean_mat,
    c(-0.375, -0.125),
    c(0.125, 0.375),
    "c3ann"
  )
  testthat::expect_identical(nrow(empty_slice), 0L)
  testthat::expect_null(attr(empty_slice, ".internal.selfref"))

  empty_agg <- whep:::.luh2_aggregate_half_degree(empty_slice, 2015L)
  testthat::expect_identical(nrow(empty_agg), 0L)
  testthat::expect_null(attr(empty_agg, ".internal.selfref"))
})

# ---- Invariant audit and mechanical regression suite -----------------------

test_that("data.table country_grid and states run cleanly without mutating inputs", {
  raw <- .luh2_raw_fixture()
  cg <- .luh2_country_grid_fixture()
  dt_states <- data.table::as.data.table(raw)
  dt_cg <- data.table::as.data.table(cg)
  data.table::setkeyv(dt_states, c("lon", "lat", "year"))
  data.table::setkeyv(dt_cg, c("lon", "lat"))
  snap_states <- data.table::copy(dt_states)
  snap_cg <- data.table::copy(dt_cg)

  ref_grid <- whep::read_luh2_landuse(
    resolution = "grid",
    area_basis = "polycell_land",
    data = list(states = raw, country_grid = cg)
  ) |>
    dplyr::arrange(
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$year,
      .data$land_use
    )

  for (res_mode in c("grid", "polity")) {
    for (basis in c("polycell_land", "luh2_fraction")) {
      out <- whep::read_luh2_landuse(
        resolution = res_mode,
        area_basis = basis,
        data = list(states = dt_states, country_grid = dt_cg)
      )
      testthat::expect_s3_class(out, "tbl_df")
      testthat::expect_null(attr(out, ".internal.selfref"))
      testthat::expect_null(attr(out, "sorted"))
      testthat::expect_null(attr(out, "index"))
      if (res_mode == "grid" && basis == "polycell_land") {
        got <- dplyr::arrange(
          out,
          .data$lon,
          .data$lat,
          .data$polity_code,
          .data$year,
          .data$land_use
        )
        testthat::expect_equal(got, ref_grid, tolerance = 1e-12)
      }
    }
  }

  testthat::expect_identical(dt_states, snap_states)
  testthat::expect_identical(dt_cg, snap_cg)
})

test_that("NetCDF reads and state year resolvers strip data.table attributes", {
  testthat::skip_if_not_installed("ncdf4")
  fx <- .luh2_fixture_states_nc()
  nc_out <- suppressMessages(
    whep:::.luh2_read_states_nc(fx$path, years = fx$year, origin = "local")
  )
  testthat::expect_s3_class(nc_out, "tbl_df")
  testthat::expect_null(attr(nc_out, ".internal.selfref"))
  testthat::expect_null(attr(nc_out, "sorted"))

  # All-ocean (all-NA) NetCDF slice returns clean 0-row tibble across hold_last
  td <- withr::local_tempdir()
  ocean_nc <- file.path(td, "ocean.nc")
  d_lon <- ncdf4::ncdim_def("lon", "degrees_east", c(-179.875, -179.625))
  d_lat <- ncdf4::ncdim_def("lat", "degrees_north", c(89.875, 89.625))
  d_time <- ncdf4::ncdim_def("time", "years since 850-1-1", 0)
  states12 <- whep:::.luh2_class_lookup()$state
  vars <- lapply(states12, function(s) {
    ncdf4::ncvar_def(s, "1", list(d_lon, d_lat, d_time), missval = 1e20)
  })
  nc <- ncdf4::nc_create(ocean_nc, vars)
  for (s in states12) {
    ncdf4::ncvar_put(nc, s, array(1e20, dim = c(2L, 2L, 1L)))
  }
  ncdf4::ncatt_put(nc, 0, "source_id", "UofMD-landState-LUH2-GCB2022")
  ncdf4::nc_close(nc)

  ocean_out <- suppressMessages(suppressWarnings(
    whep:::.luh2_read_states_nc(
      ocean_nc,
      years = c(850L, 851L),
      beyond_horizon = "hold_last"
    )
  ))
  testthat::expect_identical(nrow(ocean_out), 0L)
  testthat::expect_null(attr(ocean_out, ".internal.selfref"))

  # Keyed data.table states through .luh2_resolve_states_years()
  kdt <- data.table::as.data.table(.luh2_raw_fixture())
  data.table::setkeyv(kdt, c("lon", "lat", "year"))
  for (yrs in list(NULL, integer(0L), 1750L, c(1750L, 2000L))) {
    res <- whep:::.luh2_resolve_states_years(kdt, yrs)
    testthat::expect_s3_class(res, "tbl_df")
    testthat::expect_null(attr(res, ".internal.selfref"))
    testthat::expect_null(attr(res, "sorted"))
    testthat::expect_null(attr(res, "index"))
  }
})

test_that("restricted provenance survives every conversion and helper boundary", {
  raw <- .luh2_raw_fixture()
  cg <- .luh2_country_grid_fixture()

  # .app_dt_to_tibble() must return whep_restricted_tbl so dplyr verbs keep it
  dt_r <- whep:::.mark_restricted_derived(data.table::as.data.table(raw))
  tb_r <- whep:::.app_dt_to_tibble(dt_r)
  testthat::expect_s3_class(tb_r, "whep_restricted_tbl")
  testthat::expect_null(attr(tb_r, ".internal.selfref"))
  testthat::expect_identical(
    whep::whep_data_access(dplyr::summarise(tb_r, n = dplyr::n())),
    "restricted"
  )

  # .luh2_resolve_states_years() keeps restricted class across all branches
  col_r <- dplyr::mutate(raw, data_access = "restricted")
  for (src in list(dt_r, col_r)) {
    for (yrs in list(NULL, integer(0L), 1750L, c(1750L, 2000L))) {
      out <- whep:::.luh2_resolve_states_years(src, yrs)
      testthat::expect_s3_class(out, "whep_restricted_tbl")
      testthat::expect_identical(whep::whep_data_access(out), "restricted")
      testthat::expect_null(attr(out, ".internal.selfref"))
    }
  }

  # .luh2_aggregate_half_degree() keeps restricted access on non-empty & 0-row
  long_r <- whep:::.mark_restricted_derived(tibble::tibble(
    lon = -3.375,
    lat = 40.125,
    land_use = "c3ann",
    fraction = 0.5
  ))
  agg_r <- whep:::.luh2_aggregate_half_degree(long_r, 2000L)
  agg_r0 <- whep:::.luh2_aggregate_half_degree(long_r[0L, ], 2000L)
  testthat::expect_s3_class(agg_r, "whep_restricted_tbl")
  testthat::expect_s3_class(agg_r0, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(agg_r), "restricted")
  testthat::expect_identical(whep::whep_data_access(agg_r0), "restricted")

  # .luh2_to_polity() directly preserves restricted access from grid or cg
  grid <- whep:::.luh2_map_classes(raw)
  grid$area_ha <- grid$fraction * whep:::.app_cell_area_ha_lat(grid$lat)
  grid_r <- whep:::.mark_restricted_derived(grid)
  cg_r <- whep:::.mark_restricted_derived(data.table::as.data.table(cg))
  for (res_mode in c("grid", "polity")) {
    out_g <- whep:::.luh2_to_polity(grid_r, cg, res_mode, "polycell_land")
    out_c <- whep:::.luh2_to_polity(grid, cg_r, res_mode, "luh2_fraction")
    testthat::expect_identical(whep::whep_data_access(out_g), "restricted")
    testthat::expect_identical(whep::whep_data_access(out_c), "restricted")
  }

  # End-to-end with restricted data.table country_grid and empty years
  out_end <- whep::read_luh2_landuse(
    resolution = "grid",
    years = integer(0L),
    data = list(states = raw, country_grid = cg_r)
  )
  testthat::expect_identical(nrow(out_end), 0L)
  testthat::expect_identical(whep::whep_data_access(out_end), "restricted")
})

test_that("multi-year country_grid and duplicate states are refused instead of doubling", {
  states <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~land_use, ~fraction,
    -3.25, 40.25, 2000L, "c3ann",   0.40,
    -3.25, 40.25, 2000L, "pastr",   0.60
  )
  cg_2yr <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~cell_area_frac, ~land_area_ha,
    -3.25, 40.25, "ESP-1800-2025", 1990L, 1,               200000,
    -3.25, 40.25, "ESP-1800-2025", 2000L, 1,               200000
  )
  testthat::expect_error(
    whep::read_luh2_landuse(
      resolution = "polity",
      data = list(states = states, country_grid = cg_2yr)
    ),
    class = "whep_polity_grid_duplicate"
  )

  dup_states <- dplyr::bind_rows(states, states[1L, ])
  testthat::expect_error(
    whep::read_luh2_landuse(
      resolution = "grid",
      data = list(
        states = dup_states,
        country_grid = .luh2_country_grid_fixture()
      )
    ),
    class = "whep_luh2_duplicate_states"
  )
})

test_that("non-finite or out-of-range coordinates never NA-join or yield negative areas", {
  cg_ok <- .luh2_country_grid_fixture()
  s_na <- tibble::tibble(
    lon = NA_real_,
    lat = 40.25,
    year = 2000L,
    land_use = "c3ann",
    fraction = 0.5
  )
  cg_na <- tibble::tibble(
    lon = NA_real_,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1,
    land_area_ha = 200000
  )
  testthat::expect_error(
    whep::read_luh2_landuse(data = list(states = s_na, country_grid = cg_na)),
    "lon"
  )

  s_bad_lat <- tibble::tibble(
    lon = -3.25,
    lat = 95,
    year = 2000L,
    land_use = "c3ann",
    fraction = 0.5
  )
  cg_bad_lat <- tibble::tibble(
    lon = -3.25,
    lat = 95,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1,
    land_area_ha = 200000
  )
  testthat::expect_error(
    whep::read_luh2_landuse(
      area_basis = "luh2_fraction",
      data = list(states = s_bad_lat, country_grid = cg_bad_lat)
    ),
    "lat"
  )

  # Country grid alone with Inf/NA coordinates is refused
  cg_inf <- dplyr::mutate(cg_ok[1L, ], lon = Inf)
  testthat::expect_error(
    whep::read_luh2_landuse(
      data = list(states = .luh2_raw_fixture(), country_grid = cg_inf)
    ),
    "lon"
  )

  # Integer vs double coordinates join accurately
  s_int <- tibble::tibble(
    lon = -3L,
    lat = 40L,
    year = 2000L,
    land_use = "c3ann",
    fraction = 0.5
  )
  cg_dbl <- tibble::tibble(
    lon = -3.0,
    lat = 40.0,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1,
    land_area_ha = 200000
  )
  out_int <- whep::read_luh2_landuse(
    data = list(states = s_int, country_grid = cg_dbl)
  )
  testthat::expect_equal(out_int$area_ha, 200000, tolerance = 1e-12)
})

test_that("non-finite or negative fractions and land_area_ha abort cleanly", {
  cg_ok <- .luh2_country_grid_fixture()[1L, ]
  for (bad_val in list(Inf, -Inf, NaN, NA_real_, -0.2)) {
    s_bad <- tibble::tibble(
      lon = -3.25,
      lat = 40.25,
      year = 2000L,
      land_use = c("c3ann", "pastr"),
      fraction = c(bad_val, 0.3)
    )
    testthat::expect_error(
      whep::read_luh2_landuse(
        data = list(states = s_bad, country_grid = cg_ok)
      ),
      "fraction"
    )
  }

  states_ok <- tibble::tibble(
    lon = -3.25,
    lat = 40.25,
    year = 2000L,
    land_use = "c3ann",
    fraction = 0.5
  )
  for (bad_land in list(-1000, NA_real_, NaN, Inf, -Inf)) {
    cg_bad <- dplyr::mutate(cg_ok, land_area_ha = bad_land)
    testthat::expect_error(
      whep::read_luh2_landuse(
        area_basis = "polycell_land",
        data = list(states = states_ok, country_grid = cg_bad)
      ),
      "land_area_ha"
    )
  }

  # Zero-land polycell with zero LUH2 land does not emit a false gap warning
  s_zero <- dplyr::mutate(states_ok, fraction = 0)
  cg_zero <- dplyr::mutate(cg_ok, land_area_ha = 0)
  out_zero <- testthat::expect_no_warning(
    whep::read_luh2_landuse(
      area_basis = "polycell_land",
      data = list(states = s_zero, country_grid = cg_zero)
    )
  )
  testthat::expect_equal(out_zero$area_ha, 0)
})

test_that("years, time_len, and held_years validation rejects Inf, overflow, and leaks", {
  for (bad_yr in list(
    Inf,
    -Inf,
    c(2000, Inf),
    1e12,
    2000.5,
    NA_real_,
    NaN,
    "2000"
  )) {
    testthat::expect_error(
      whep:::.luh2_plan_years(bad_yr, 2000L:2022L, "error"),
      "years"
    )
  }
  testthat::expect_error(
    whep:::.luh2_plan_years(2023L, 2000L:2022L, "bogus"),
    "beyond_horizon"
  )
  testthat::expect_error(
    whep:::.luh2_plan_years(2000L, integer(0L), "error"),
    "available_years"
  )

  for (bad_yr in list(
    NA,
    NaN,
    Inf,
    1e12,
    2000.5,
    integer(0L),
    c(2000L, 2001L)
  )) {
    testthat::expect_error(
      whep:::.luh2_clamped_time_idx("x.nc", bad_yr, time_len = 1173L),
      "year"
    )
  }
  for (bad_len in list(0L, -5L, NA_integer_, NULL)) {
    testthat::expect_error(
      whep:::.luh2_clamped_time_idx(
        "x.nc",
        850L,
        beyond_horizon = "hold_last",
        time_len = bad_len
      ),
      "time_len"
    )
  }

  testthat::local_mocked_bindings(
    .luh2_time_len_nc = function(nc_path) 0L,
    .package = "whep"
  )
  testthat::expect_error(whep:::.luh2_nc_years("x.nc"), "time_len")

  # .luh2_resolve_states_years() validates years even on 0-row states and bad year cols
  s_empty <- whep:::.luh2_empty_states()
  testthat::expect_error(
    whep:::.luh2_resolve_states_years(s_empty, NA),
    "years"
  )
  s_na_yr <- tibble::tibble(
    lon = -3.25,
    lat = 40.25,
    year = NA_integer_,
    land_use = "c3ann",
    fraction = 0.5
  )
  testthat::expect_error(
    whep:::.luh2_resolve_states_years(s_na_yr, 2000L),
    "year"
  )
  s_frac_yr <- dplyr::mutate(s_na_yr, year = 2000.5)
  testthat::expect_error(
    whep:::.luh2_resolve_states_years(
      s_frac_yr,
      2001L,
      beyond_horizon = "hold_last"
    ),
    "year"
  )

  # prior_held does not leak unrequested years when subsetting
  s_held <- dplyr::bind_rows(
    dplyr::mutate(s_na_yr, year = 2022L),
    dplyr::mutate(s_na_yr, year = 2023L)
  )
  attr(s_held, "held_years") <- 2023L
  res_2022 <- whep:::.luh2_resolve_states_years(s_held, 2022L)
  testthat::expect_identical(attr(res_2022, "held_years"), integer(0L))
  res_both <- whep:::.luh2_resolve_states_years(s_held, c(2022L, 2023L))
  testthat::expect_identical(attr(res_both, "held_years"), 2023L)
})

test_that("0-row inputs, schema validation, NetCDF, and cache edge cases fail cleanly", {
  raw <- .luh2_raw_fixture()
  cg <- .luh2_country_grid_fixture()

  # 0-row states, 0-row country_grid, disjoint cells, empty years
  disjoint_cg <- dplyr::mutate(cg[1L, ], lon = 100.25, lat = 10.25)
  for (res_mode in c("grid", "polity")) {
    for (basis in c("polycell_land", "luh2_fraction")) {
      for (inp in list(
        list(states = raw[0L, ], country_grid = cg, years = NULL, gap = FALSE),
        list(states = raw, country_grid = cg[0L, ], years = NULL, gap = FALSE),
        list(
          states = raw,
          country_grid = disjoint_cg,
          years = NULL,
          gap = basis == "polycell_land"
        ),
        list(
          states = raw,
          country_grid = cg,
          years = integer(0L),
          gap = FALSE
        )
      )) {
        if (inp$gap) {
          testthat::expect_warning(
            out <- whep::read_luh2_landuse(
              resolution = res_mode,
              years = inp$years,
              area_basis = basis,
              data = list(states = inp$states, country_grid = inp$country_grid)
            ),
            class = "whep_luh2_composition_gap"
          )
        } else {
          out <- testthat::expect_no_warning(
            whep::read_luh2_landuse(
              resolution = res_mode,
              years = inp$years,
              area_basis = basis,
              data = list(states = inp$states, country_grid = inp$country_grid)
            )
          )
        }
        testthat::expect_s3_class(out, "tbl_df")
        testthat::expect_identical(nrow(out), 0L)
        testthat::expect_null(attr(out, ".internal.selfref"))
        testthat::expect_identical(attr(out, "held_years"), integer(0L))
      }
    }
  }

  # Invalid data arg and missing states columns
  testthat::expect_error(whep::read_luh2_landuse(data = 123), "data")
  testthat::expect_error(whep::read_luh2_landuse(data = raw), "data")
  testthat::expect_error(
    whep::read_luh2_landuse(
      data = list(states = raw[, 1:4], country_grid = cg)
    ),
    "fraction"
  )
  testthat::expect_error(
    whep::read_luh2_landuse(
      years = 2000L,
      data = list(states = raw[, -3], country_grid = cg)
    ),
    "year"
  )

  # .luh2_read_states_source validates states_source
  testthat::local_mocked_bindings(
    .luh2_local_states_nc = function() NULL,
    .luh2_zenodo_states = function(...) stop("unexpected zenodo fallback"),
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.luh2_read_states_source(states_source = "bogus"),
    "states_source"
  )

  # .luh2_local_states_nc ignores a directory named states.nc
  td <- withr::local_tempdir()
  dir.create(file.path(td, "states.nc"))
  testthat::local_mocked_bindings(
    .luh2_states_dir = function() td,
    .package = "whep"
  )
  testthat::expect_null(whep:::.luh2_local_states_nc())

  # .luh2_slice_to_cells rejects dimension mismatch, non-scalar state, Inf/neg vals
  testthat::expect_error(
    whep:::.luh2_slice_to_cells(
      matrix(0.5, 2L, 2L),
      lon = numeric(0L),
      lat = c(1, 2),
      state = "c3ann"
    ),
    "dimension"
  )
  testthat::expect_error(
    whep:::.luh2_slice_to_cells(
      matrix(c(0.2, Inf), 1L, 2L),
      lon = 0.125,
      lat = c(0.125, 0.375),
      state = "c3ann"
    ),
    "fraction"
  )
  testthat::expect_error(
    whep:::.luh2_slice_to_cells(
      matrix(0.2, 1L, 1L),
      lon = 0.125,
      lat = 0.125,
      state = c("c3ann", "pastr")
    ),
    "state"
  )

  # .luh2_cached_size_ok always returns scalar logical, rejects dirs & empty
  testthat::expect_identical(whep:::.luh2_cached_size_ok(character(0L)), FALSE)
  testthat::expect_identical(whep:::.luh2_cached_size_ok(NA_character_), FALSE)
  testthat::expect_identical(
    whep:::.luh2_cached_size_ok(file.path(td, "states.nc")),
    FALSE
  )

  # .luh2_verify_download rejects non-zero download status even if file matches MD5
  dl_path <- file.path(td, "stale.nc")
  writeBin(as.raw(1:4), dl_path)
  digest <- unname(tools::md5sum(dl_path))
  testthat::local_mocked_bindings(
    .luh2_states_md5 = function() digest,
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.luh2_verify_download(dl_path, 1L),
    "status"
  )
  testthat::expect_false(file.exists(dl_path))
})

test_that("NetCDF metadata and schema guards reject malformed files cleanly", {
  testthat::skip_if_not_installed("ncdf4")
  td <- withr::local_tempdir()
  d_lon <- ncdf4::ncdim_def("lon", "degrees_east", -179.875)
  d_lat <- ncdf4::ncdim_def("lat", "degrees_north", 89.875)
  d_time <- ncdf4::ncdim_def("time", "years since 850-1-1", 0)

  # Missing time dimension
  no_time <- file.path(td, "no_time.nc")
  nc1 <- ncdf4::nc_create(
    no_time,
    ncdf4::ncvar_def("c3ann", "1", list(d_lon, d_lat))
  )
  ncdf4::ncvar_put(nc1, "c3ann", array(0.5, dim = c(1L, 1L)))
  ncdf4::nc_close(nc1)
  testthat::expect_error(whep:::.luh2_read_states_nc(no_time), "time")
  testthat::expect_error(
    whep:::.luh2_read_states_nc_year(no_time, 850L),
    "Missing LUH2 NetCDF dimension"
  )

  # Missing required LUH2 state variables
  miss_var <- file.path(td, "miss_var.nc")
  nc2 <- ncdf4::nc_create(
    miss_var,
    ncdf4::ncvar_def("c3ann", "1", list(d_lon, d_lat, d_time))
  )
  ncdf4::ncvar_put(nc2, "c3ann", array(0.5, dim = c(1L, 1L, 1L)))
  ncdf4::nc_close(nc2)
  testthat::expect_error(
    whep:::.luh2_read_states_nc_year(miss_var, 850L),
    "Missing LUH2 state"
  )

  # .luh2_nc_source_id tolerates vector / NA attributes without crashing
  testthat::local_mocked_bindings(
    nc_open = function(path) structure(list(), class = "ncdf4"),
    nc_close = function(nc) invisible(NULL),
    ncatt_get = function(nc, varid) {
      list(
        source_id = c("a", "b"),
        dataset_version_number = NA_character_,
        source = "LUH2-fallback"
      )
    },
    .package = "ncdf4"
  )
  testthat::expect_identical(
    whep:::.luh2_nc_source_id("ignored.nc"),
    "LUH2-fallback"
  )
})

test_that("grid-to-polity aggregation and 0.25-to-0.5 spherical area conserve exactly", {
  raw <- .luh2_raw_fixture()
  border_cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac, ~cell_area_ha,                        ~land_area_ha,
    -3.25, 40.25, "ESP-1800-2025", 0.60,            whep:::.cell_area_ha_lat(40.25),      120000,
    -3.25, 40.25, "PRT-1800-2025", 0.40,            whep:::.cell_area_ha_lat(40.25),       80000,
    35.25, -1.25, "KEN-1963-2025", 1.00,            whep:::.cell_area_ha_lat(-1.25),      250000
  )

  for (basis in c("polycell_land", "luh2_fraction")) {
    g <- suppressWarnings(whep::read_luh2_landuse(
      resolution = "grid",
      years = c(1750L, 2000L, 2001L),
      area_basis = basis,
      beyond_horizon = "hold_last",
      data = list(states = raw, country_grid = border_cg)
    ))
    p <- suppressWarnings(whep::read_luh2_landuse(
      resolution = "polity",
      years = c(1750L, 2000L, 2001L),
      area_basis = basis,
      beyond_horizon = "hold_last",
      data = list(states = raw, country_grid = border_cg)
    ))

    summed <- g |>
      dplyr::summarise(
        area_ha = sum(.data$area_ha),
        .by = c("polity_code", "year", "land_use")
      ) |>
      dplyr::arrange(.data$polity_code, .data$year, .data$land_use)
    p_ord <- dplyr::arrange(p, .data$polity_code, .data$year, .data$land_use)
    testthat::expect_equal(p_ord$area_ha, summed$area_ha, tolerance = 1e-12)
    testthat::expect_true(all(g$area_ha >= 0))
    testthat::expect_true(all(is.finite(g$area_ha)))
  }

  # Spherical 0.25-deg -> 0.5-deg exact area conservation with partial ocean
  native <- tibble::tribble(
    ~lon,    ~lat,    ~land_use, ~fraction,
    -0.375,  0.125,   "c3ann",   0.20,
    -0.125,  0.125,   "c3ann",   0.60,
    -0.375,  0.375,   "c3ann",   0.40,
    -179.875, 89.875, "primf",   0.80,
    -179.625, 89.625, "primf",   0.50
  )
  agg <- whep:::.luh2_aggregate_half_degree(native, 2000L)
  native_tot <- sum(
    native$fraction * whep:::.app_cell_area_ha_lat(native$lat, step_deg = 0.25)
  )
  agg_tot <- sum(
    agg$fraction * whep:::.app_cell_area_ha_lat(agg$lat, step_deg = 0.5)
  )
  testthat::expect_equal(agg_tot, native_tot, tolerance = 1e-10)
})

# ---- Composition-gap warning diagnostics (#1166, DL-MECH-04) ----------------

test_that("composition-gap warning reports per-year Mha on multi-year calls (#1166)", {
  years <- 2000L:2005L
  states <- tidyr::expand_grid(
    tibble::tribble(
      ~lon,  ~lat,  ~land_use, ~fraction,
      -3.25, 40.25, "c3ann",   0.40,
      -3.25, 40.25, "pastr",   0.60,
      0.25,  40.25, "c3ann",   0.00
    ),
    year = years
  )
  support <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha, ~cell_area_frac,
    -3.25, 40.25, "ESP-1939-2025", 20000000,      2000000,       1,
    0.25,  40.25, "AAA-1900-2025", 20000000,      12590000,      1
  )

  warn <- testthat::expect_warning(
    out <- whep::read_luh2_landuse(
      resolution = "grid",
      area_basis = "polycell_land",
      data = list(states = states, country_grid = support)
    ),
    "no land-use composition",
    class = "whep_luh2_composition_gap"
  )
  msg <- conditionMessage(warn)
  # 6 years x 12.59 Mha/yr must report 12.59 Mha/yr, not the 6-year sum 75.54.
  testthat::expect_match(msg, "6 polycell-years across 6 years")
  testthat::expect_match(msg, "12\\.59 Mha/yr")
  testthat::expect_no_match(msg, "75\\.5")

  # Returned class areas are untouched: covered cell tiles its 2 Mha per year,
  # zero-LUH2 cell remains 0.
  covered_tot <- out |>
    dplyr::filter(.data$lon == -3.25) |>
    dplyr::summarise(area_ha = sum(.data$area_ha), .by = "year")
  testthat::expect_equal(covered_tot$area_ha, rep(2000000, length(years)))
  zero_tot <- out |>
    dplyr::filter(.data$lon == 0.25) |>
    dplyr::pull(.data$area_ha)
  testthat::expect_true(all(zero_tot == 0))
})

test_that("composition-gap warning counts LUH2-absent support polycells without altering output (#1166)", {
  states <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~land_use, ~fraction,
    -3.25, 40.25, 2000L, "c3ann",   0.50,
    -3.25, 40.25, 2000L, "pastr",   0.50,
    -3.25, 40.25, 2001L, "c3ann",   0.50,
    -3.25, 40.25, 2001L, "pastr",   0.50,
    0.25,  40.25, 2000L, "c3ann",   0.00,
    0.25,  40.25, 2001L, "c3ann",   0.00,
    20.25, 40.25, 2000L, "primf",   1.00
  )
  support <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha, ~cell_area_frac,
    -3.25, 40.25, "ESP-1939-2025", 20000000,      2000000,       1,
    0.25,  40.25, "AAA-1900-2025", 20000000,      12590000,      1,
    10.25, 40.25, "BBB-1900-2025", 20000000,      5900000,       1,
    15.25, 40.25, "CCC-1900-2025", 20000000,      0,             1,
    20.25, 40.25, "DDD-1900-2025", 20000000,      4000000,       1
  )

  # Year 2000: 0.25 (zero-LUH2, 12.59 Mha) + 10.25 (absent, 5.90 Mha) = 18.49 Mha.
  # Year 2001: 0.25 (12.59) + 10.25 (5.90) + 20.25 (absent in 2001, 4.00) = 22.49 Mha.
  # Mean annual gap across 2 years = 20.49 Mha/yr (5 polycell-years: 2 zero, 3 absent).
  # Zero-land absent cell 15.25 must not be counted.
  warn <- testthat::expect_warning(
    out <- whep::read_luh2_landuse(
      resolution = "grid",
      area_basis = "polycell_land",
      data = list(states = states, country_grid = support)
    ),
    "no land-use composition",
    class = "whep_luh2_composition_gap"
  )
  msg <- conditionMessage(warn)
  testthat::expect_match(msg, "5 polycell-years across 2 years")
  testthat::expect_match(msg, "20\\.49 Mha/yr")
  testthat::expect_match(msg, "2 with zero LUH2 land")
  testthat::expect_match(msg, "3 absent from LUH2 states")

  # Output rows and areas stay strictly identical to the inner-join contract:
  # absent polycells are not fabricated into output rows.
  testthat::expect_false(any(out$lon %in% c(10.25, 15.25)))
  testthat::expect_equal(
    sum(out$area_ha[out$lon == -3.25 & out$year == 2000L]),
    2000000
  )
  testthat::expect_equal(
    sum(out$area_ha[out$lon == 20.25 & out$year == 2000L]),
    4000000
  )
  testthat::expect_equal(sum(out$lon == 20.25 & out$year == 2001L), 0L)

  # Pure LUH2-absent case (no zero-LUH2 cell at all) still warns.
  states_covered <- states[states$lon == -3.25 & states$year == 2000L, ]
  support_absent <- support[support$lon %in% c(-3.25, 10.25), ]
  warn_abs <- testthat::expect_warning(
    out_abs <- whep::read_luh2_landuse(
      resolution = "grid",
      area_basis = "polycell_land",
      data = list(states = states_covered, country_grid = support_absent)
    ),
    "no land-use composition",
    class = "whep_luh2_composition_gap"
  )
  testthat::expect_match(conditionMessage(warn_abs), "5\\.9 Mha")
  testthat::expect_false(any(out_abs$lon == 10.25))

  # Empty year selection emits no composition-gap warning.
  testthat::expect_no_warning(
    out_empty <- whep::read_luh2_landuse(
      resolution = "grid",
      years = integer(0L),
      area_basis = "polycell_land",
      data = list(states = states_covered, country_grid = support_absent)
    )
  )
  testthat::expect_identical(nrow(out_empty), 0L)
})

test_that("LUH2 2x2 folding fast path matches slice+aggregate bit-for-bit (#353)", {
  testthat::skip_if_not_installed("ncdf4")
  lon <- c(-3.375, -3.125, -2.875, -2.625)
  lat <- c(40.375, 40.125, 39.875, 39.625)
  spec <- whep:::.luh2_half_deg_grid_spec(lon, lat)
  testthat::expect_false(is.null(spec))

  # Construct coastal pattern where cell (i=1, j=1) has only southern sub-row
  # (only_bot) while cell (i=2, j=1) has northern sub-row (has_top), exercising
  # exact first-appearance row ordering.
  m1 <- matrix(NA_real_, nrow = 4L, ncol = 4L)
  m1[1L, 2L] <- 0.40
  m1[3L, 1L] <- 0.25
  m1[4L, 1L] <- 0.35
  m1[3L, 3L] <- 0.10
  m1[4L, 4L] <- 0.50

  mask_env <- new.env(parent = emptyenv())
  mask_env$cache <- NULL
  fast1 <- whep:::.app_dt_to_tibble(data.table::setDT(
    whep:::.luh2_fold_slice_half_deg(m1, "c3ann", 2000L, spec, mask_env)
  ))
  ref1 <- whep:::.luh2_aggregate_half_degree(
    whep:::.luh2_slice_to_cells(m1, lon, lat, "c3ann"),
    2000L
  )
  testthat::expect_identical(fast1, ref1)

  # Varying NA mask in next state updates mask_env cache cleanly.
  m2 <- matrix(NA_real_, nrow = 4L, ncol = 4L)
  m2[2L, 1L] <- 0.60
  m2[1L, 4L] <- 0.20
  fast2 <- whep:::.app_dt_to_tibble(data.table::setDT(
    whep:::.luh2_fold_slice_half_deg(m2, "pastr", 2000L, spec, mask_env)
  ))
  ref2 <- whep:::.luh2_aggregate_half_degree(
    whep:::.luh2_slice_to_cells(m2, lon, lat, "pastr"),
    2000L
  )
  testthat::expect_identical(fast2, ref2)

  # All-NA slice returns typed 0-row list.
  m_na <- matrix(NA_real_, nrow = 4L, ncol = 4L)
  fast_na <- whep:::.luh2_fold_slice_half_deg(
    m_na,
    "urban",
    2000L,
    spec,
    mask_env
  )
  testthat::expect_identical(length(fast_na$lon), 0L)
  testthat::expect_type(fast_na$fraction, "double")

  # Negative / Inf value aborts identically to .luh2_slice_to_cells().
  m_bad <- m1
  m_bad[3L, 1L] <- -0.01
  testthat::expect_error(
    whep:::.luh2_fold_slice_half_deg(m_bad, "c3ann", 2000L, spec, mask_env),
    "fraction"
  )

  # Odd grid dimensions and unpaired coordinates decline fast spec (NULL).
  testthat::expect_null(whep:::.luh2_half_deg_grid_spec(lon[1:3], lat))
  testthat::expect_null(
    whep:::.luh2_half_deg_grid_spec(c(-3.375, -2.875), c(40.375, 40.125))
  )
})

test_that("LUH2 aligned class-map & polycell CSR fast paths match general path (#353)", {
  states_all <- whep:::.luh2_class_lookup()$state
  cells <- tibble::tribble(
    ~lon,  ~lat,
    -3.25, 40.25,
    9.25,  47.75,
    35.25, -1.25
  )
  # Contiguous per-year, per-state blocks (matching .luh2_read_states_nc()).
  parts <- list()
  for (yr in 2000L:2001L) {
    for (k in seq_along(states_all)) {
      parts[[length(parts) + 1L]] <- tibble::tibble(
        lon = cells$lon,
        lat = cells$lat,
        year = rep.int(yr, nrow(cells)),
        land_use = rep.int(states_all[[k]], nrow(cells)),
        fraction = (k / 100) + c(0.01, 0.02, 0.03) * (yr - 1999L)
      )
    }
  }
  aligned <- dplyr::bind_rows(parts)
  fast_map <- whep:::.luh2_map_classes(aligned)
  testthat::expect_false(is.null(whep:::.luh2_map_classes_aligned(
    aligned$lon,
    aligned$lat,
    aligned$year,
    aligned$land_use,
    aligned$fraction,
    whep:::.luh2_class_lookup()
  )))
  # Exact bit-for-bit parity against the general path in the same row order.
  gen_same_order <- testthat::with_mocked_bindings(
    whep:::.luh2_map_classes(aligned),
    .luh2_map_classes_aligned = function(...) NULL,
    .package = "whep"
  )
  testthat::expect_identical(fast_map, gen_same_order)

  # Reversed rows force the fallback path directly and agree within 1 ULP.
  rev_idx <- rev(seq_len(nrow(aligned)))
  gen_rev <- whep:::.luh2_map_classes(aligned[rev_idx, ])
  key_ord <- \(df) {
    dplyr::arrange(df, .data$year, .data$land_use, .data$lon, .data$lat)
  }
  testthat::expect_equal(key_ord(fast_map), key_ord(gen_rev), tolerance = 1e-15)

  # Restricted access survives the aligned fast path.
  aligned_r <- whep::whep_carry_access(
    aligned,
    tibble::tibble(data_access = "restricted")
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.luh2_map_classes(aligned_r)),
    "restricted"
  )

  # Off-grid coords and non-contiguous years decline aligned fast path cleanly.
  off_grid <- dplyr::mutate(aligned, lon = .data$lon + 0.1)
  testthat::expect_null(whep:::.luh2_map_classes_aligned(
    off_grid$lon,
    off_grid$lat,
    off_grid$year,
    off_grid$land_use,
    off_grid$fraction,
    whep:::.luh2_class_lookup()
  ))

  # Polycell CSR fast path matches general path on multi-polity border cell + gap.
  cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac, ~cell_area_ha, ~land_area_ha,
    -3.25, 40.25, "ESP-1978-2025", 1.0,             235000,        200000,
    9.25,  47.75, "DEU-1990-2025", 0.6,             207000,        120000,
    9.25,  47.75, "CHE-1800-2025", 0.4,             207000,        80000,
    10.25, 50.25, "DEU-1990-2025", 1.0,             197000,        190000
  )
  grid_in <- fast_map
  grid_in$area_ha <- grid_in$fraction *
    whep:::.app_cell_area_ha_lat(grid_in$lat)
  warn_fast <- testthat::expect_warning(
    out_fast <- whep:::.luh2_areas_polycell_land(grid_in, cg),
    class = "whep_luh2_composition_gap"
  )
  # Non-contiguous class blocks force general fallback in .luh2_areas_polycell_land.
  grid_interleaved <- grid_in[order(grid_in$lon, grid_in$year), ]
  testthat::expect_null(whep:::.luh2_areas_polycell_fast(grid_interleaved, cg))
  warn_gen <- testthat::expect_warning(
    out_gen <- whep:::.luh2_areas_polycell_land(grid_interleaved, cg),
    class = "whep_luh2_composition_gap"
  )
  testthat::expect_identical(
    conditionMessage(warn_fast),
    conditionMessage(warn_gen)
  )
  ord_out <- \(dt) {
    d <- data.table::copy(dt)
    data.table::setorderv(d, c("year", "land_use", "lon", "lat", "polity_code"))
    d
  }
  testthat::expect_identical(ord_out(out_fast), ord_out(out_gen))
})
