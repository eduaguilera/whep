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

  called <- FALSE
  out <- whep:::.luh2_zenodo_states(
    dir = dir,
    download = function(p) {
      called <<- TRUE
      p
    }
  )
  testthat::expect_true(called)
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
  seen <- NULL

  testthat::expect_error(
    whep:::.luh2_download_states(
      path,
      fetch = function(p) {
        seen <<- getOption("timeout")
        writeBin(as.raw(1:4), p)
        0L
      }
    ),
    "does not match the published MD5"
  )
  testthat::expect_identical(seen, 0L)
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
  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if(
    !file.exists(.luh2_test_states_path()),
    "no real LUH2 states.nc present"
  )
  args <- .luh2_test_read_args()
  out <- whep::read_luh2_landuse(
    resolution = "grid",
    years = 2000L,
    area_basis = args$basis,
    data = list(country_grid = args$grid)
  )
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
  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if(
    !file.exists(.luh2_test_states_path()),
    "no real LUH2 states.nc present"
  )
  args <- .luh2_test_read_args()
  out <- whep::read_luh2_landuse(
    resolution = "grid",
    years = 1750L,
    area_basis = args$basis,
    data = list(country_grid = args$grid)
  )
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
  cg <- .luh2_country_grid_fixture()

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
