# Hand-built fixtures keep the NPP-minus-harvest arithmetic checkable by
# inspection. Values are per-PFT-stand gC/m2/yr as read_lpjml_npp() returns.

.gn_npp_fixture <- function() {
  # Two cells, one year. Natural PFTs (tree + grass) coexist in the natural
  # stand; the two managed grasslands are separate stands. Band indices match
  # pft_npp.nc's 43-band order.
  tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft, ~value,
    0.25, 0.25, 2000L, 3L, "temperate needleleaved evergreen tree", 500,
    0.25, 0.25, 2000L, 10L, "Temperate C3 grass", 300,
    0.25, 0.25, 2000L, 25L, "rainfed grassland", 400,
    0.25, 0.25, 2000L, 41L, "irrigated grassland", 600,
    0.75, 0.25, 2000L, 1L, "tropical broadleaved evergreen tree", 900,
    0.75, 0.25, 2000L, 25L, "rainfed grassland", 500
  )
}

.gn_harvest_fixture <- function() {
  # harvestc.nc band order (32 bands). Only grasslands carry harvest here.
  tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft, ~value,
    0.25, 0.25, 2000L, 14L, "rainfed grassland", 100,
    0.25, 0.25, 2000L, 30L, "irrigated grassland", 700,
    0.75, 0.25, 2000L, 14L, "rainfed grassland", 50
  )
}

.gn_stand_frac_fixture <- function() {
  # Per-cell stand fractions for the two managed grasslands (cftfrac). Cell A
  # has both rainfed (0.3) and irrigated (0.1); cell B only rainfed (0.4).
  tibble::tribble(
    ~lon, ~lat, ~year, ~name_pft, ~stand_frac,
    0.25, 0.25, 2000L, "rainfed grassland", 0.3,
    0.25, 0.25, 2000L, "irrigated grassland", 0.1,
    0.75, 0.25, 2000L, "rainfed grassland", 0.4
  )
}

.gn_country_grid_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 0.25, 1L, 1,
    0.75, 0.25, 1L, 1
  )
}

.gn_land_use_fixture <- function() {
  # Grassland area per cell (ha), used to spread polity excreta to a per-ha
  # density. Cell A 100 ha grassland, cell B 300 ha grassland.
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, 1L, 2000L, "grassland", 100,
    0.75, 0.25, 1L, 2000L, "grassland", 300
  )
}

.gn_excreta_fixture <- function(applied_c = 80) {
  # build_livestock_nutrient_flows()$applied shape. applied_c tonnes C on
  # grassland. Polity 1 total grazing excreta = 80 tonnes C by default.
  tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~applied_c,
    2000L, "1", NA, "Grassland", NA, applied_c,
    2000L, "1", NA, "Cropland", "wheat", 999
  )
}

.gn_intake_fixture <- function(grass_dm_t = 100) {
  # redistribute_feed() shape. Only the "grass" rows are grazed off the
  # sward; the substitute the feed cascade adds when grass runs short comes
  # out of the non-grass supply and must not be charged to grassland.
  tibble::tribble(
    ~year, ~territory, ~livestock_category, ~feed_quality, ~intake_dm_t,
    2000L, "1", "Cattle_meat", "grass", grass_dm_t,
    2000L, "1", "Cattle_meat", "substitute", 900,
    2000L, "1", "Cattle_meat", "high_quality", 900
  )
}

.gn_fixture_data <- function(excreta = TRUE, intake = FALSE) {
  d <- list(
    npp = .gn_npp_fixture(),
    harvestc = .gn_harvest_fixture(),
    stand_frac = .gn_stand_frac_fixture(),
    country_grid = .gn_country_grid_fixture(),
    land_use = .gn_land_use_fixture(),
    residue_humification = whep::residue_humification
  )
  if (!isFALSE(excreta)) {
    d$excreta <- if (isTRUE(excreta)) {
      .gn_excreta_fixture()
    } else {
      .gn_excreta_fixture(applied_c = excreta)
    }
  }
  if (!isFALSE(intake)) {
    d$livestock_intake <- if (isTRUE(intake)) {
      .gn_intake_fixture()
    } else {
      intake
    }
  }
  d
}

# Production as the natural input, and LPJmL's own grazing, named on every
# call: these fixtures carry per-PFT NPP and no litterfall, and the
# arithmetic they check is that of NPP minus the run's own harvest. Both
# package defaults differ (litterfall, and WHEP's grazing), and are exercised
# in their own sections.
.gn_build_npp <- function(..., method_grazing = "lpjml") {
  whep::build_grass_natural_carbon_inputs(
    ...,
    method_natural_c = "npp",
    method_grazing = method_grazing
  )
}

testthat::test_that("grid output has the documented schema and classes", {
  out <- .gn_build_npp(
    resolution = "grid",
    data = .gn_fixture_data(excreta = FALSE)
  )
  expected <- c(
    "lon",
    "lat",
    "polity_code",
    "year",
    "land_use",
    "c_input_mgc_ha_yr",
    "humified_fraction",
    "method_c_input"
  )
  testthat::expect_true(all(expected %in% names(out)))
  testthat::expect_setequal(out$land_use, c("grassland", "natural"))
  # The two classes are fed differently and say so: grassland is net of its
  # harvest, natural is not harvested at all, so subtracting nothing is named
  # as subtracting nothing.
  testthat::expect_equal(
    unique(out$method_c_input[out$land_use == "grassland"]),
    "lpjml_npp_minus_harvest"
  )
  testthat::expect_equal(
    unique(out$method_c_input[out$land_use == "natural"]),
    "lpjml_npp"
  )
})

testthat::test_that("natural C input sums the natural PFT bands", {
  out <- .gn_build_npp(
    resolution = "grid",
    data = .gn_fixture_data(excreta = FALSE)
  )
  # Cell A natural: tree 500 + Temp C3 grass 300 = 800 gC/m2 = 8.0 MgC/ha.
  cell_a <- out[
    out$lon == 0.25 & out$land_use == "natural",
  ]
  testthat::expect_equal(cell_a$c_input_mgc_ha_yr, 8.0)
  # Cell B natural: tropical tree 900 only = 9.0 MgC/ha.
  cell_b <- out[
    out$lon == 0.75 & out$land_use == "natural",
  ]
  testthat::expect_equal(cell_b$c_input_mgc_ha_yr, 9.0)
})

testthat::test_that("method 'woody' gives natural land the woody value", {
  # This was the unconditional behaviour before the humification fraction
  # was carbon-weighted across the natural PFTs. It is now what
  # method_natural_hf = "woody" selects, and it must still be reachable
  # exactly, so a user can reproduce a pre-change build.
  out <- .gn_build_npp(
    resolution = "grid",
    method_natural_hf = "woody",
    data = .gn_fixture_data(excreta = FALSE)
  )
  woody <- whep::residue_humification$humified_fraction[
    whep::residue_humification$input_type == "woody_residue"
  ]
  nat <- out[out$land_use == "natural", ]
  testthat::expect_true(all(nat$humified_fraction == woody))
})

testthat::test_that("the default carbon-weights natural humification", {
  d <- .gn_fixture_data(excreta = FALSE)
  seam <- whep:::.gn_net_c_from_lpjml(d, years = NULL)
  d$net_c <- seam
  out <- .gn_build_npp(resolution = "grid", data = d)
  nat <- out[out$land_use == "natural", ]
  coef <- \(x) {
    whep::residue_humification$humified_fraction[
      whep::residue_humification$input_type == x
    ]
  }

  # Bounded by the two tabulated coefficients...
  testthat::expect_true(all(nat$humified_fraction <= coef("woody_residue")))
  testthat::expect_true(all(nat$humified_fraction >= coef("weed")))
  # ...and STRICTLY inside them somewhere, which is the half that proves the
  # default actually carbon-weights. Both bounds above are satisfied by the
  # woody constant alone, so a wiring mistake that ignored
  # `method_natural_hf` and applied woody everywhere passed this test.
  testthat::expect_true(any(nat$humified_fraction < coef("woody_residue")))
  testthat::expect_true(any(nat$humified_fraction > coef("weed")))
})

testthat::test_that("grassland humified fraction carbon-weights npp and excreta", {
  weed <- whep::residue_humification$humified_fraction[
    whep::residue_humification$input_type == "weed"
  ]
  excreta_hf <- whep::residue_humification$humified_fraction[
    whep::residue_humification$input_type == "excreta"
  ]
  # With no excreta the blend reduces to the weed (grass-litter) value.
  gr0 <- .gn_build_npp(
    resolution = "grid",
    data = .gn_fixture_data(excreta = 0, intake = TRUE),
    method_grazing = "whep"
  )
  gr0 <- gr0[gr0$land_use == "grassland", ]
  testthat::expect_equal(gr0$humified_fraction, rep(weed, nrow(gr0)))
  # With grazing excreta added, each grassland cell's fraction is the
  # carbon-weighted blend of weed (litter) and the higher excreta coefficient,
  # so it sits strictly between the two and above the weed-only value.
  gr1 <- .gn_build_npp(
    resolution = "grid",
    data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
    method_grazing = "whep"
  )
  gr1 <- gr1[gr1$land_use == "grassland" & gr1$c_input_mgc_ha_yr > 0, ]
  testthat::expect_true(all(gr1$humified_fraction >= weed - 1e-9))
  testthat::expect_true(all(gr1$humified_fraction <= excreta_hf + 1e-9))
  testthat::expect_true(any(gr1$humified_fraction > weed + 1e-9))
})

testthat::test_that("grassland net C is floored at zero", {
  out <- .gn_build_npp(
    resolution = "grid",
    data = .gn_fixture_data(excreta = FALSE)
  )
  # Cell A irrigated grassland: npp 600 - harvest 700 = -100 -> floored 0.
  # rainfed: 400 - 100 = 300 gC/m2. Area-weighted over stands (rf 0.3, irr 0.1):
  # (0.3*300 + 0.1*0) / 0.4 = 225 gC/m2 = 2.25 MgC/ha.
  cell_a <- out[out$lon == 0.25 & out$land_use == "grassland", ]
  testthat::expect_equal(cell_a$c_input_mgc_ha_yr, 2.25)
  testthat::expect_gte(cell_a$c_input_mgc_ha_yr, 0)
})

testthat::test_that("unit conversion is 100 gC/m2 = 1 MgC/ha", {
  data <- .gn_fixture_data(excreta = FALSE)
  # Cell B natural = 900 gC/m2 -> 9.0 MgC/ha.
  out <- .gn_build_npp(
    resolution = "grid",
    data = data
  )
  cell_b <- out[out$lon == 0.75 & out$land_use == "natural", ]
  testthat::expect_equal(cell_b$c_input_mgc_ha_yr, 900 * 0.01)
})

testthat::test_that("grazing excreta adds a per-ha density to grassland", {
  with_ex <- .gn_build_npp(
    resolution = "grid",
    data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
    method_grazing = "whep"
  )
  without_ex <- .gn_build_npp(
    resolution = "grid",
    data = .gn_fixture_data(excreta = 0, intake = TRUE),
    method_grazing = "whep"
  )
  # Polity 1 total grassland area = 100 + 300 = 400 ha; excreta 80 tonnes C
  # -> uniform 0.2 MgC/ha added to every grassland cell in polity 1.
  gr_with <- with_ex[with_ex$land_use == "grassland", ]
  gr_without <- without_ex[without_ex$land_use == "grassland", ]
  gr_with <- gr_with[order(gr_with$lon), ]
  gr_without <- gr_without[order(gr_without$lon), ]
  testthat::expect_equal(
    gr_with$c_input_mgc_ha_yr - gr_without$c_input_mgc_ha_yr,
    rep(0.2, nrow(gr_with))
  )
  # Natural rows are unchanged by excreta.
  nat_with <- with_ex[with_ex$land_use == "natural", ]
  nat_without <- without_ex[without_ex$land_use == "natural", ]
  testthat::expect_equal(
    sort(nat_with$c_input_mgc_ha_yr),
    sort(nat_without$c_input_mgc_ha_yr)
  )
})

testthat::test_that("grassland area is not polity-scaled twice", {
  country_grid <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~cell_area_frac,
    0.25, 0.25, "ARM-1991-2025", 0.25,
    0.25, 0.25, "AFG-1919-2025", 0.75
  )
  # The grid-level LUH2 result has already split a physical 400-ha grassland
  # cell into these two polity-compartment areas.
  land_use <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~area_ha,
    0.25, 0.25, "ARM-1991-2025", 2000L, "grassland", 100,
    0.25, 0.25, "AFG-1919-2025", 2000L, "grassland", 300
  )

  area <- whep:::.gn_grass_area(land_use, country_grid) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_equal(area$grass_area_ha, c(300, 100))
  testthat::expect_equal(sum(area$grass_area_ha), 400)
})

testthat::test_that("ISO3 excreta territory resolves to area_code, not NA", {
  # An `applied` stream keyed by ISO3 (not a stringified area_code) must
  # resolve through the canonical territory helper; a bare as.integer() cast
  # would NA the ISO3 and silently drop all grazing-excreta carbon.
  esp_code <- whep:::.iso3c_to_area_code("ESP")
  d <- .gn_fixture_data(excreta = FALSE, intake = TRUE)
  d$country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 0.25, esp_code, 1,
    0.75, 0.25, esp_code, 1
  )
  d$land_use <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, esp_code, 2000L, "grassland", 100,
    0.75, 0.25, esp_code, 2000L, "grassland", 300
  )
  # The intake is keyed the same way, so the grazing removal lands on the
  # same polity and cancels in the difference below.
  d$livestock_intake$territory <- "ESP"
  d$excreta <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~applied_c,
    2000L, "ESP", NA, "Grassland", NA, 80
  )
  # The ISO3 form is a deprecated bridge (#463), so resolving it warns; this
  # test is about it still resolving rather than dropping the excreta carbon.
  warnings <- testthat::capture_warnings(
    with_ex <- .gn_build_npp(
      resolution = "grid",
      data = d,
      method_grazing = "whep"
    )
  )
  testthat::expect_true(any(grepl("deprecated", warnings)))
  d0 <- d
  d0$excreta$applied_c <- 0
  without_ex <- suppressWarnings(.gn_build_npp(
    resolution = "grid",
    data = d0,
    method_grazing = "whep"
  ))
  gr_with <- with_ex[with_ex$land_use == "grassland", ]
  gr_with <- gr_with[order(gr_with$lon), ]
  gr_without <- without_ex[without_ex$land_use == "grassland", ]
  gr_without <- gr_without[order(gr_without$lon), ]
  # Total grassland area 400 ha; 80 tonnes C -> uniform 0.2 MgC/ha added.
  testthat::expect_equal(
    gr_with$c_input_mgc_ha_yr - gr_without$c_input_mgc_ha_yr,
    rep(0.2, nrow(gr_with))
  )
})

testthat::test_that("polity output aggregates area-weighted per class", {
  out <- .gn_build_npp(
    resolution = "polity",
    data = .gn_fixture_data(excreta = FALSE)
  )
  testthat::expect_false(rlang::has_name(out, "lon"))
  testthat::expect_true(
    all(
      c("polity_code", "year", "land_use", "c_input_mgc_ha_yr") %in% names(out)
    )
  )
  testthat::expect_setequal(out$land_use, c("grassland", "natural"))
  grass <- dplyr::filter(out, .data$land_use == "grassland")
  # Cell densities are 2.25 and 4.5 MgC/ha over 100 and 300 ha. The polity
  # density must conserve their carbon mass, not take the plain cell mean.
  expected <- (2.25 * 100 + 4.5 * 300) / 400
  testthat::expect_equal(grass$c_input_mgc_ha_yr, expected)
  testthat::expect_false(isTRUE(all.equal(
    grass$c_input_mgc_ha_yr,
    mean(c(2.25, 4.5))
  )))
})

testthat::test_that("example = TRUE returns the documented schema", {
  out <- whep::build_grass_natural_carbon_inputs(example = TRUE)
  expected <- c(
    "lon",
    "lat",
    "polity_code",
    "year",
    "land_use",
    "c_input_mgc_ha_yr",
    "humified_fraction",
    "method_c_input"
  )
  testthat::expect_true(all(expected %in% names(out)))
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_gt(nrow(out), 0L)
})

# Real-data smoke test: read the actual LPJmL run and assert plausible
# grassland and natural carbon-input magnitudes. Skipped when the files are
# absent (CI, machines without the run). Verified 2026-07-01 (year 2000):
# grassland productive-cell median 4.53 MgC/ha/yr (IQR 3.49-7.94), natural
# vegetated-cell median 5.14 (IQR 3.05-7.67, p95 11.5).
.gn_real_run_dir <- function() {
  Sys.getenv("WHEP_LPJML_RUN_DIR")
}

.gn_real_country_grid <- function(cells) {
  area_ha <- whep:::.cell_area_ha_lat(cells$lat)
  tibble::tibble(
    lon = cells$lon,
    lat = cells$lat,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1,
    cell_area_ha = area_ha,
    land_area_ha = area_ha
  )
}

testthat::test_that("real LPJmL test country_grid satisfies read_luh2_landuse contract (#1824)", {
  npp <- .gn_npp_fixture()
  harvestc <- .gn_harvest_fixture()
  stand_frac <- .gn_stand_frac_fixture()
  cells <- unique(rbind(
    npp[, c("lon", "lat")],
    stand_frac[, c("lon", "lat")]
  ))
  country_grid <- .gn_real_country_grid(cells)
  states <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~fraction,
    0.25, 0.25, 2000L, "pastr",   0.4,
    0.25, 0.25, 2000L, "primf",   0.6,
    0.75, 0.25, 2000L, "pastr",   0.5,
    0.75, 0.25, 2000L, "primf",   0.5
  )
  land_use <- whep::read_luh2_landuse(
    "grid",
    years = 2000L,
    data = list(states = states, country_grid = country_grid)
  )
  land_use <- land_use[land_use$land_use == "grassland", ]
  out <- .gn_build_npp(
    resolution = "grid",
    data = list(
      npp = npp,
      harvestc = harvestc,
      stand_frac = stand_frac,
      country_grid = country_grid,
      land_use = land_use,
      excreta = NULL
    )
  )
  testthat::expect_true("polity_code" %in% names(out))
  testthat::expect_setequal(out$land_use, c("grassland", "natural"))
})

.gn_read_cftfrac_grassland <- function(run_dir, year) {
  testthat::skip_if_not_installed("ncdf4")
  path <- file.path(run_dir, "cftfrac.nc")
  testthat::skip_if_not(file.exists(path), "cftfrac.nc absent")
  time_index <- year - 1901L + 1L
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  names_pft <- as.character(ncdf4::ncvar_get(nc, "NamePFT"))
  bands <- which(names_pft %in% c("rainfed grassland", "irrigated grassland"))
  parts <- purrr::map(bands, function(k) {
    slab <- ncdf4::ncvar_get(
      nc,
      "CFTfrac",
      start = c(1L, 1L, k, time_index),
      count = c(-1L, -1L, 1L, 1L)
    )
    dt <- data.table::data.table(
      lon = rep(lon, times = length(lat)),
      lat = rep(lat, each = length(lon)),
      year = year,
      name_pft = names_pft[k],
      stand_frac = as.vector(slab)
    )
    dt[is.finite(stand_frac) & stand_frac > 0]
  })
  tibble::as_tibble(data.table::rbindlist(parts))
}

testthat::test_that("real LPJmL run gives plausible C-input magnitudes", {
  testthat::skip_if_not_installed("ncdf4")
  run_dir <- .gn_real_run_dir()
  testthat::skip_if(
    !nzchar(run_dir) || !dir.exists(run_dir),
    "WHEP_LPJML_RUN_DIR not set or absent"
  )
  testthat::skip_if_not(
    file.exists(file.path(run_dir, "pft_npp.nc")),
    "pft_npp.nc absent"
  )
  year <- 2000L
  npp <- whep::read_lpjml_npp("npp", years = year, run_dir = run_dir)
  harvestc <- whep::read_lpjml_npp("harvestc", years = year, run_dir = run_dir)
  stand_frac <- .gn_read_cftfrac_grassland(run_dir, year)
  cells <- unique(rbind(
    npp[, c("lon", "lat")],
    stand_frac[, c("lon", "lat")]
  ))
  country_grid <- .gn_real_country_grid(cells)
  land_use <- whep::read_luh2_landuse(
    "grid",
    years = year,
    data = list(country_grid = country_grid)
  )
  land_use <- land_use[land_use$land_use == "grassland", ]
  out <- .gn_build_npp(
    resolution = "grid",
    data = list(
      npp = npp,
      harvestc = harvestc,
      stand_frac = stand_frac,
      country_grid = country_grid,
      land_use = land_use,
      excreta = NULL
    )
  )
  # Grassland on productive cells (rainfed grassland NPP > 200 gC/m2): the
  # excreta-free residue input should sit in ~2-8 MgC/ha/yr.
  productive <- npp[
    npp$name_pft == "rainfed grassland" & npp$value > 200,
    c("lon", "lat")
  ]
  grass <- merge(
    out[out$land_use == "grassland", ],
    productive,
    by = c("lon", "lat")
  )
  grass_median <- stats::median(grass$c_input_mgc_ha_yr)
  testthat::expect_gt(grass_median, 2)
  testthat::expect_lt(grass_median, 8)
  # Natural on vegetated cells (input > 1 MgC/ha/yr): ~5-15 MgC/ha/yr.
  nat <- out[out$land_use == "natural" & out$c_input_mgc_ha_yr > 1, ]
  nat_median <- stats::median(nat$c_input_mgc_ha_yr)
  testthat::expect_gt(nat_median, 4)
  testthat::expect_lt(nat_median, 15)
})

# Default stand-fraction reader against the real cftfrac.nc. Skipped on CI and
# whenever the LPJmL run is absent (never fetches a remote pin/raster).
testthat::test_that(".gn_read_stand_frac reads cftfrac.nc grassland stands", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  testthat::skip_if_not_installed("ncdf4")
  run_dir <- Sys.getenv("WHEP_LPJML_RUN_DIR")
  testthat::skip_if(
    !nzchar(run_dir) || !file.exists(file.path(run_dir, "cftfrac.nc")),
    "cftfrac.nc not available"
  )
  out <- whep:::.gn_read_stand_frac(run_dir = run_dir)
  testthat::expect_setequal(
    names(out),
    c("lon", "lat", "year", "name_pft", "stand_frac")
  )
  # Rainfed grassland must be present; irrigated grassland may legitimately be
  # ABSENT. LUH2 carries irrigation for the five crop types only (its
  # management.nc has irrig_c3ann/c4ann/c3per/c4per/c3nfx and no pasture
  # equivalent), so a LUH2-driven land-use input has an all-zero irrigated
  # grassland band and the reader, which keeps only positive stand fractions,
  # emits no such rows. Asserting both bands exist would fail on every
  # LUH2-driven run -- verified on the 1901-2023 run, where the input file's
  # band 30 is zero in every cell while band 14 covers 46,370.
  testthat::expect_true("rainfed grassland" %in% out$name_pft)
  testthat::expect_true(all(
    unique(out$name_pft) %in% c("rainfed grassland", "irrigated grassland")
  ))
  testthat::expect_true(all(out$stand_frac > 0 & out$stand_frac <= 1))
})

# ---- The pin seam ----------------------------------------------------------
# The pinned artifact exists so a user who has never run LPJmL still gets the
# real layer. What these guard is that the seam carries ONLY LPJmL-derived
# quantities: if the excreta or a humification fraction ever leaked into it,
# the pinned and run-derived paths would silently disagree.

testthat::test_that("net_c seam reproduces the per-PFT path exactly", {
  from_pfts <- .gn_build_npp(
    data = .gn_fixture_data(excreta = FALSE)
  )
  seam <- whep:::.gn_net_c_from_lpjml(.gn_fixture_data(), years = NULL)
  d <- .gn_fixture_data(excreta = FALSE)
  d$npp <- NULL
  d$harvestc <- NULL
  d$stand_frac <- NULL
  d$net_c <- seam
  from_seam <- .gn_build_npp(data = d)
  testthat::expect_equal(from_seam, from_pfts)
})

testthat::test_that("the net_c seam holds only LPJmL quantities", {
  seam <- whep:::.gn_net_c_from_lpjml(.gn_fixture_data(), years = NULL)
  # woody_share belongs here: it is the woody fraction of the run's own
  # per-PFT production, so it is LPJmL-derived exactly as the density is.
  # The humification COEFFICIENTS it is later blended with are not, and
  # they stay outside the seam - which is the property this guards.
  testthat::expect_setequal(
    names(seam),
    c(
      "lon",
      "lat",
      "year",
      "land_use",
      "npp_c_mgc_ha_yr",
      "net_c_mgc_ha_yr",
      "woody_share"
    )
  )
  # Both grazing methods must be servable from the seam: the whole grassland
  # production and what LPJmL's own grazing left of it are separate columns,
  # so neither method is baked in. Cell A: gross (0.3*400 + 0.1*600)/0.4 =
  # 450 gC/m2, net (0.3*300 + 0.1*0)/0.4 = 225.
  grass <- seam[seam$land_use == "grassland" & seam$lon == 0.25, ]
  testthat::expect_equal(grass$npp_c_mgc_ha_yr, 4.5)
  testthat::expect_equal(grass$net_c_mgc_ha_yr, 2.25)
  # Natural land is never harvested, so it carries no net column value.
  testthat::expect_true(all(is.na(
    seam$net_c_mgc_ha_yr[seam$land_use == "natural"]
  )))
  testthat::expect_setequal(unique(seam$land_use), c("grassland", "natural"))
  # Only natural land has a woody split; grassland is herbaceous by
  # definition and must not acquire one.
  nat <- seam[seam$land_use == "natural", ]
  testthat::expect_true(all(is.finite(nat$woody_share)))
  testthat::expect_true(all(nat$woody_share >= 0 & nat$woody_share <= 1))
})

testthat::test_that("excreta still changes the result through the seam", {
  # The excreta term must stay live on the pinned path. Same net_c, excreta on
  # vs off: grassland carbon and its humified fraction must both move.
  seam <- whep:::.gn_net_c_from_lpjml(.gn_fixture_data(), years = NULL)
  with_ex <- .gn_fixture_data(intake = TRUE)
  with_ex$net_c <- seam
  without <- .gn_fixture_data(excreta = 0, intake = TRUE)
  without$net_c <- seam
  a <- .gn_build_npp(data = with_ex, method_grazing = "whep") |>
    dplyr::filter(land_use == "grassland")
  b <- .gn_build_npp(data = without, method_grazing = "whep") |>
    dplyr::filter(land_use == "grassland")
  testthat::expect_gt(sum(a$c_input_mgc_ha_yr), sum(b$c_input_mgc_ha_yr))
  testthat::expect_false(isTRUE(all.equal(
    a$humified_fraction,
    b$humified_fraction
  )))
})

testthat::test_that("data$net_c takes precedence over run and pin", {
  # A supplied net_c must be used verbatim even with a run directory present,
  # so no network or NetCDF read happens on the injected path.
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "/nonexistent/run")
  d <- .gn_fixture_data(excreta = FALSE)
  d$npp <- NULL
  d$harvestc <- NULL
  d$stand_frac <- NULL
  d$net_c <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~npp_c_mgc_ha_yr, ~net_c_mgc_ha_yr, ~woody_share,
    0.25, 0.25, 2000L, "grassland", 2, 2, NA_real_,
    0.25, 0.25, 2000L, "natural", 5, NA, 0.7
  )
  out <- .gn_build_npp(data = d)
  testthat::expect_equal(
    dplyr::filter(out, land_use == "natural")$c_input_mgc_ha_yr,
    5
  )
  testthat::expect_equal(
    dplyr::filter(out, land_use == "grassland")$c_input_mgc_ha_yr,
    2
  )
})

testthat::test_that("a malformed net_c input is rejected by name", {
  d <- .gn_fixture_data()
  d$net_c <- tibble::tibble(lon = 0.25, lat = 0.25, year = 2000L)
  testthat::expect_error(
    .gn_build_npp(data = d),
    "land_use"
  )
})

# -- Natural PFT band guard (whep#400) ----------------------------------------

# The three bands LPJmL 6.1.1 added over 5.x, now summed. Real band names, read
# from the run's pft_npp.nc NamePFT variable.
.gn_npp_fixture_611 <- function() {
  dplyr::bind_rows(
    .gn_npp_fixture(),
    tibble::tribble(
      ~lon, ~lat, ~year, ~npft, ~name_pft, ~value,
      0.25, 0.25, 2000L, 2L,
      "tropical broadleaved evergreen tree floodtolerant", 700,
      0.25, 0.25, 2000L, 13L, "C3 graminoid flood tolerant", 200,
      0.25, 0.25, 2000L, 14L, "Sphagnum moss", 100
    )
  )
}

# A band no LPJmL version writes, standing in for the next version's addition.
.gn_npp_fixture_future <- function() {
  dplyr::bind_rows(
    .gn_npp_fixture(),
    tibble::tribble(
      ~lon, ~lat, ~year, ~npft, ~name_pft, ~value,
      0.25, 0.25, 2000L, 12L, "temperate liana", 250
    )
  )
}

testthat::test_that("the guard is silent on the 6.x natural PFT set", {
  testthat::expect_silent(
    whep:::.gn_check_natural_pfts(.gn_npp_fixture_611())
  )
})

testthat::test_that("the guard is silent on a subset of the list", {
  testthat::expect_silent(
    whep:::.gn_check_natural_pfts(.gn_npp_fixture())
  )
})

testthat::test_that("the guard warns on a band no version of the list has", {
  testthat::expect_warning(
    whep:::.gn_check_natural_pfts(.gn_npp_fixture_future()),
    "temperate liana"
  )
})

testthat::test_that("the guard counts and names every unlisted band", {
  w <- testthat::capture_warnings(
    whep:::.gn_check_natural_pfts(.gn_npp_fixture_future())
  )
  testthat::expect_match(w[1], "1 natural PFT band")
  testthat::expect_match(w[1], "temperate liana", fixed = TRUE)
})

testthat::test_that("natural bands stop at the first managed band", {
  testthat::expect_equal(
    whep:::.gn_natural_bands_present(.gn_npp_fixture()),
    c(
      "tropical broadleaved evergreen tree",
      "temperate needleleaved evergreen tree",
      "Temperate C3 grass"
    )
  )
})

testthat::test_that("an all-managed file reports no natural bands", {
  # pft_harvestc.nc carries only managed bands. The guard must stay silent
  # rather than treating the whole file as unlisted natural vegetation.
  managed_only <- .gn_npp_fixture() |>
    dplyr::filter(stringr::str_detect(.data$name_pft, "grassland"))
  testthat::expect_length(
    whep:::.gn_natural_bands_present(managed_only),
    0
  )
  testthat::expect_silent(whep:::.gn_check_natural_pfts(managed_only))
})

testthat::test_that("the three 6.x bands are summed into natural C input", {
  fixture <- .gn_fixture_data(excreta = FALSE)
  fixture$npp <- .gn_npp_fixture_611()
  out <- .gn_build_npp(
    resolution = "grid",
    data = fixture
  )
  # Cell A natural: tree 500 + Temp C3 grass 300 + floodtolerant tree 700 +
  # C3 graminoid 200 + Sphagnum 100 = 1800 gC/m2 = 18.0 MgC/ha. Before the
  # three were listed this was 8.0.
  cell_a <- out[out$lon == 0.25 & out$land_use == "natural", ]
  testthat::expect_equal(cell_a$c_input_mgc_ha_yr, 18.0)
})

testthat::test_that("all fourteen 6.x natural PFTs are listed", {
  testthat::expect_length(whep:::.gn_natural_pfts(), 14)
  purrr::walk(
    c(
      "tropical broadleaved evergreen tree floodtolerant",
      "C3 graminoid flood tolerant",
      "Sphagnum moss"
    ),
    \(nm) testthat::expect_true(nm %in% whep:::.gn_natural_pfts())
  )
})

# ---- natural humification is carbon-weighted, not a woody constant -----

testthat::test_that("the woody PFT list is a strict subset of the natural one", {
  woody <- whep:::.gn_woody_natural_pfts()
  natural <- whep:::.gn_natural_pfts()

  testthat::expect_length(woody, 9L)
  testthat::expect_length(natural, 14L)
  testthat::expect_true(all(woody %in% natural))
  # The five that are not woody. Naming them here means a PFT quietly
  # changing sides shows up as a test failure rather than as a shifted
  # humification fraction.
  testthat::expect_setequal(
    setdiff(natural, woody),
    c(
      "Tropical C4 grass",
      "Temperate C3 grass",
      "Polar C3 grass",
      "C3 graminoid flood tolerant",
      "Sphagnum moss"
    )
  )
})

# ---- Which grassland hectares the excreta is divided by (whep#1011) ---------
# The excreta density is charged only to cells the LPJmL run gives a grassland
# stand, while the divisor has always been the polity's WHOLE LUH2 grassland
# area, and build_carbon_balance() multiplies the density by each charged
# cell's LUH2 grassland area. Whatever the uncharged hectares would have
# received is therefore lost. Measured on the pin against read_luh2_landuse(),
# the covered share of LUH2 grassland area is 98.4% at 1960, 98.6% at 2010 and
# 98.6% at 2020 globally, but 53 of 188 polities lose more than 10%. This
# fixture makes that shortfall a checkable 60%.

.gn_partial_cover_data <- function() {
  list(
    # Cell C (1.25) carries LUH2 grassland but no LPJmL grassland stand, so it
    # gets no grassland row from the net_c layer.
    # `net_c_mgc_ha_yr` equal to the production, and a zero grass intake below:
    # together they mean NOBODY grazed, so `plant_c` is the whole production
    # under either `method_grazing`. That keeps these excreta-distribution
    # figures measuring only what they are about -- which hectares the excreta
    # total is divided by -- rather than also picking up a grazing removal.
    net_c = tibble::tribble(
      ~lon, ~lat, ~year, ~land_use, ~npp_c_mgc_ha_yr, ~net_c_mgc_ha_yr, ~woody_share,
      0.25, 0.25, 2000L, "grassland", 2, 2, NA_real_,
      0.75, 0.25, 2000L, "grassland", 4, 4, NA_real_,
      0.25, 0.25, 2000L, "natural", 5, NA, 0.7
    ),
    livestock_intake = .gn_intake_fixture(grass_dm_t = 0),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~cell_area_frac,
      0.25, 0.25, "ARM-1991-2025", 1,
      0.75, 0.25, "ARM-1991-2025", 1,
      1.25, 0.25, "ARM-1991-2025", 1
    ),
    land_use = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~area_ha,
      0.25, 0.25, "ARM-1991-2025", 2000L, "grassland", 100,
      0.75, 0.25, "ARM-1991-2025", 2000L, "grassland", 300,
      1.25, 0.25, "ARM-1991-2025", 2000L, "grassland", 600
    ),
    excreta = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~land_use,   ~crop, ~applied_c,
      2000L, "ARM-1991-2025", NA,             "Grassland", NA,    1000
    ),
    residue_humification = whep::residue_humification
  )
}

# The excreta carbon mass the polity's grassland actually receives: the
# per-hectare excreta density (the run minus the same run with no excreta)
# times the LUH2 grassland area of the cell it is charged to, which is what
# build_carbon_balance() does with this table.
.gn_charged_excreta_mg <- function(out, data, basis) {
  # Same method pinning as the callers: these fixtures carry per-PFT NPP and
  # no litterfall, and the baseline must be built the same way as `out` or the
  # difference below would be a method change rather than the excreta.
  # The baseline has no excreta, so it cannot use `"whep"` -- that method
  # requires it. `"lpjml"` gives the SAME plant carbon here, because the
  # fixture sets `net_c_mgc_ha_yr` equal to the production and grazes nothing,
  # so the difference measured below is the excreta and only the excreta.
  base <- .gn_build_npp(
    resolution = "grid",
    data = utils::modifyList(
      data,
      list(excreta = NULL, livestock_intake = NULL)
    ),
    excreta_area_basis = basis
  ) |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::select(
      "lon",
      "lat",
      "polity_code",
      "year",
      npp = "c_input_mgc_ha_yr"
    )
  areas <- data$land_use |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::select("lon", "lat", "polity_code", "year", "area_ha")
  out |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::left_join(base, by = c("lon", "lat", "polity_code", "year")) |>
    dplyr::inner_join(areas, by = c("lon", "lat", "polity_code", "year")) |>
    dplyr::summarise(
      mass = sum(
        (.data$c_input_mgc_ha_yr - dplyr::coalesce(.data$npp, 0)) *
          .data$area_ha
      )
    ) |>
    dplyr::pull("mass")
}

testthat::test_that("the default basis charges only the covered hectares", {
  d <- .gn_partial_cover_data()
  testthat::expect_warning(
    out <- .gn_build_npp(
      resolution = "grid",
      data = d,
      method_grazing = "whep"
    ),
    "no LPJmL grassland stand"
  )
  # 1000 MgC over the whole 1000 ha of LUH2 grassland is 1 MgC/ha, charged to
  # the 400 ha that carry a stand: 400 of 1000 MgC, 60% lost.
  testthat::expect_equal(.gn_charged_excreta_mg(out, d, "luh2_grassland"), 400)
})

testthat::test_that("charged_grassland conserves the polity excreta carbon", {
  d <- .gn_partial_cover_data()
  testthat::expect_warning(
    out <- .gn_build_npp(
      resolution = "grid",
      data = d,
      method_grazing = "whep",
      excreta_area_basis = "charged_grassland"
    ),
    "charges their"
  )
  testthat::expect_equal(
    .gn_charged_excreta_mg(out, d, "charged_grassland"),
    1000
  )
  # The same 1000 MgC over the 400 charged hectares is 2.5 MgC/ha, 2.5x the
  # default density, and the cell set is unchanged.
  grass <- dplyr::filter(out, .data$land_use == "grassland")
  testthat::expect_equal(nrow(grass), 2L)
  testthat::expect_equal(sort(grass$c_input_mgc_ha_yr), c(4.5, 6.5))
})

testthat::test_that("luh2_all_grassland conserves it on every LUH2 cell", {
  d <- .gn_partial_cover_data()
  out <- .gn_build_npp(
    resolution = "grid",
    data = d,
    method_grazing = "whep",
    excreta_area_basis = "luh2_all_grassland"
  )
  testthat::expect_equal(
    .gn_charged_excreta_mg(out, d, "luh2_all_grassland"),
    1000
  )
  # The uncovered cell now carries a grassland row: zero net production plus
  # the 1 MgC/ha excreta density.
  grass <- dplyr::filter(out, .data$land_use == "grassland")
  testthat::expect_equal(nrow(grass), 3L)
  testthat::expect_equal(sort(grass$c_input_mgc_ha_yr), c(1, 3, 5))
  # Nothing is added without excreta, so that path keeps the LPJmL cell set.
  no_ex <- .gn_build_npp(
    resolution = "grid",
    data = utils::modifyList(
      d,
      list(excreta = NULL, livestock_intake = NULL)
    ),
    excreta_area_basis = "luh2_all_grassland"
  )
  testthat::expect_equal(sum(no_ex$land_use == "grassland"), 2L)
})

testthat::test_that("a fully covered polity is not warned about", {
  testthat::expect_silent(
    .gn_build_npp(
      resolution = "grid",
      data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
      method_grazing = "whep"
    )
  )
})

testthat::test_that(".gn_woody_share weights by carbon, not by count", {
  # Three units of woody production against one of grass is 0.75 by carbon.
  # By PFT COUNT the same cell would be 0.5, which is the error this guards.
  testthat::expect_equal(
    whep:::.gn_woody_share(c(3, 1), c(TRUE, FALSE)),
    0.75
  )
  testthat::expect_equal(
    whep:::.gn_woody_share(c(1, 1, 1, 9), c(TRUE, TRUE, TRUE, FALSE)),
    0.25
  )
})

testthat::test_that("a stand producing nothing keeps the woody constant", {
  # Dividing by zero production would give NaN, and an NaN humification
  # fraction propagates into a non-finite equilibrium that
  # .cb_check_equilibrium() would then abort the whole build over.
  testthat::expect_equal(
    whep:::.gn_woody_share(c(0, 0), c(TRUE, FALSE)),
    1
  )
  testthat::expect_equal(
    whep:::.gn_natural_hf(
      tibble::tibble(
        woody_share = whep:::.gn_woody_share(c(0, 0), c(TRUE, FALSE))
      ),
      "woody_share",
      0.325,
      0.1153
    ),
    0.325
  )
})

testthat::test_that(".gn_natural_hf interpolates between the two coefficients", {
  rows <- tibble::tibble(woody_share = c(1, 0.5, 0))
  hf <- whep:::.gn_natural_hf(rows, "woody_share", 0.325, 0.1153)

  testthat::expect_equal(hf, c(0.325, 0.22015, 0.1153))
  # Never outside the two tabulated coefficients, whatever the share.
  wide <- tibble::tibble(woody_share = seq(0, 1, by = 0.05))
  all_hf <- whep:::.gn_natural_hf(wide, "woody_share", 0.325, 0.1153)
  testthat::expect_true(all(all_hf >= 0.1153 & all_hf <= 0.325))
})

testthat::test_that("method 'woody' reproduces the previous behaviour exactly", {
  rows <- tibble::tibble(woody_share = c(1, 0.5, 0))
  testthat::expect_equal(
    whep:::.gn_natural_hf(rows, "woody", 0.325, 0.1153),
    0.325
  )
})

testthat::test_that("a layer without woody_share falls back loudly", {
  # A pin built before woody_share existed is an ordinary state, not an
  # error - but it must not silently look like a carbon-weighted run.
  rows <- tibble::tibble(npp_c_mgc_ha_yr = 5)
  testthat::expect_warning(
    hf <- whep:::.gn_natural_hf(rows, "woody_share", 0.325, 0.1153),
    "woody_share"
  )
  testthat::expect_equal(hf, 0.325)
})

testthat::test_that("build_grass_natural_carbon_inputs validates the method", {
  testthat::expect_error(
    .gn_build_npp(method_natural_hf = "guess"),
    class = "rlang_error"
  )
})

testthat::test_that("the natural output drops woody_share after using it", {
  # woody_share is an input to the humification fraction, not part of the
  # carbon-input contract build_carbon_inputs() consumes.
  out <- whep::build_grass_natural_carbon_inputs(example = TRUE)
  testthat::expect_false("woody_share" %in% names(out))
})

# -- method_natural_c: production or litterfall -------------------------------

.gn_net_c_both <- function() {
  # Both quantities side by side, as a pin regenerated from a 2026-08-27 run
  # carries them. Natural litterfall sits below natural production because the
  # stand also grows, burns and is converted.
  tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~npp_c_mgc_ha_yr, ~net_c_mgc_ha_yr,
    ~litterfall_c_mgc_ha_yr, ~woody_share,
    0.25, 0.25, 2000L, "grassland", 2, 2, NA, NA,
    0.25, 0.25, 2000L, "natural", 5, NA, 4, 0.72
  )
}

testthat::test_that("the default puts natural land on litterfall", {
  d <- .gn_fixture_data(excreta = FALSE)
  d$npp <- NULL
  d$harvestc <- NULL
  d$stand_frac <- NULL
  d$net_c <- .gn_net_c_both()
  out <- whep::build_grass_natural_carbon_inputs(
    data = d,
    method_grazing = "lpjml"
  ) |>
    dplyr::filter(land_use == "natural")
  testthat::expect_equal(out$c_input_mgc_ha_yr, 4)
  testthat::expect_identical(unique(out$method_c_input), "lpjml_litterfall")
  # The unused quantity must not survive into the output as a stray column.
  testthat::expect_false("litterfall_c_mgc_ha_yr" %in% names(out))
  testthat::expect_false("npp_c_mgc_ha_yr" %in% names(out))
  # Production stays selectable, and says so.
  npp <- whep::build_grass_natural_carbon_inputs(
    data = d,
    method_natural_c = "npp",
    method_grazing = "lpjml"
  ) |>
    dplyr::filter(land_use == "natural")
  testthat::expect_equal(npp$c_input_mgc_ha_yr, 5)
  testthat::expect_identical(unique(npp$method_c_input), "lpjml_npp")
})

testthat::test_that("method_natural_c = litterfall switches the input", {
  d <- .gn_fixture_data(excreta = FALSE)
  d$npp <- NULL
  d$harvestc <- NULL
  d$stand_frac <- NULL
  d$net_c <- .gn_net_c_both()
  out <- whep::build_grass_natural_carbon_inputs(
    data = d,
    method_natural_c = "litterfall",
    method_grazing = "lpjml"
  ) |>
    dplyr::filter(land_use == "natural")
  testthat::expect_equal(out$c_input_mgc_ha_yr, 4)
  testthat::expect_identical(unique(out$method_c_input), "lpjml_litterfall")

  # Grassland is untouched: litfallc_nv covers the natural stand only.
  grass <- whep::build_grass_natural_carbon_inputs(
    data = d,
    method_natural_c = "litterfall",
    method_grazing = "lpjml"
  ) |>
    dplyr::filter(land_use == "grassland")
  base <- whep::build_grass_natural_carbon_inputs(
    data = d,
    method_grazing = "lpjml"
  ) |>
    dplyr::filter(land_use == "grassland")
  testthat::expect_equal(grass$c_input_mgc_ha_yr, base$c_input_mgc_ha_yr)
})

testthat::test_that("litterfall on a layer without it aborts, never falls back", {
  # A silent fall back to production would substitute one method for another
  # and move natural equilibrium carbon by ~0.92x with nothing recording it.
  d <- .gn_fixture_data()
  d$npp <- NULL
  d$harvestc <- NULL
  d$stand_frac <- NULL
  d$net_c <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~npp_c_mgc_ha_yr,
    0.25, 0.25, 2000L, "natural", 5
  )
  testthat::expect_error(
    whep::build_grass_natural_carbon_inputs(
      data = d,
      method_natural_c = "litterfall"
    ),
    "litterfall_c_mgc_ha_yr"
  )
})

testthat::test_that("an unknown method is refused", {
  testthat::expect_error(
    whep::build_grass_natural_carbon_inputs(method_natural_c = "residues"),
    class = "rlang_error"
  )
})

testthat::test_that("the three bases agree when every hectare is charged", {
  bases <- c("luh2_grassland", "charged_grassland", "luh2_all_grassland")
  out <- purrr::map(bases, \(b) {
    .gn_build_npp(
      resolution = "grid",
      data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
      method_grazing = "whep",
      excreta_area_basis = b
    ) |>
      dplyr::select(-"method_excreta_area")
  })
  testthat::expect_equal(out[[2]], out[[1]])
  testthat::expect_equal(out[[3]], out[[1]])
})

testthat::test_that("method_excreta_area records the basis at both grains", {
  purrr::walk(c("grid", "polity"), function(res) {
    out <- .gn_build_npp(
      resolution = res,
      data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
      method_grazing = "whep",
      excreta_area_basis = "charged_grassland"
    )
    testthat::expect_true(all(out$method_excreta_area == "charged_grassland"))
  })
  default <- .gn_build_npp(
    data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
    method_grazing = "whep"
  )
  testthat::expect_true(all(default$method_excreta_area == "luh2_grassland"))
})

testthat::test_that("an unknown excreta area basis is refused", {
  testthat::expect_error(
    whep::build_grass_natural_carbon_inputs(
      data = .gn_fixture_data(),
      excreta_area_basis = "lpjml_stand"
    ),
    class = "rlang_error"
  )
})

# ---- Which grassland hectares the grazing REMOVAL is divided by (whep#1011) --
# The sibling half of the excreta section above, and the half #1051 left open.
# The grazed-carbon density is charged only to cells the LPJmL run gives a
# grassland stand, while the divisor has always been the polity's WHOLE LUH2
# grassland area, so the share of the herd's grass intake that is actually
# taken off the sward is the coverage -- 98.6% globally at 2010, but 0.68 for
# Greece, 0.77 for Somalia and 0.82 for Indonesia. This fixture makes it 40%.
#
# It reuses the excreta fixture's geometry (cell C carries LUH2 grassland but
# no LPJmL grassland stand) and gives it a real grass intake: 1000 t DM at the
# package's 0.45 carbon fraction is 450 MgC over 1000 ha of LUH2 grassland,
# i.e. 0.45 MgC/ha charged to the 400 ha that carry a stand.
.gn_partial_cover_grazed <- function() {
  d <- .gn_partial_cover_data()
  d$livestock_intake <- .gn_intake_fixture(grass_dm_t = 1000)
  d
}

# The grazed carbon mass the polity's grassland actually loses: the run with no
# grass intake minus the run with it, per hectare, times the LUH2 grassland
# area of the cell it is charged to -- which is what build_carbon_balance()
# does with this table. Measured against a zero-intake baseline on the same
# excreta basis, so what it isolates is the removal and only the removal.
.gn_removed_grazed_mg <- function(out, data) {
  base <- suppressWarnings(.gn_build_npp(
    resolution = "grid",
    data = utils::modifyList(
      data,
      list(livestock_intake = .gn_intake_fixture(grass_dm_t = 0))
    ),
    method_grazing = "whep"
  )) |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::select(
      "lon",
      "lat",
      "polity_code",
      "year",
      ungrazed = "c_input_mgc_ha_yr"
    )
  areas <- data$land_use |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::select("lon", "lat", "polity_code", "year", "area_ha")
  out |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::inner_join(base, by = c("lon", "lat", "polity_code", "year")) |>
    dplyr::inner_join(areas, by = c("lon", "lat", "polity_code", "year")) |>
    dplyr::summarise(
      mass = sum((.data$ungrazed - .data$c_input_mgc_ha_yr) * .data$area_ha)
    ) |>
    dplyr::pull("mass")
}

testthat::test_that("the default grazed basis removes only the covered share", {
  d <- .gn_partial_cover_grazed()
  out <- suppressWarnings(.gn_build_npp(
    resolution = "grid",
    data = d,
    method_grazing = "whep"
  ))
  # 450 MgC over the whole 1000 ha is 0.45 MgC/ha, charged to the 400 ha that
  # carry a stand: 180 of 450 MgC removed, 60% of the herd's intake left on
  # the sward.
  testthat::expect_equal(.gn_removed_grazed_mg(out, d), 180)
  grass <- dplyr::filter(out, .data$land_use == "grassland")
  testthat::expect_equal(sort(grass$c_input_mgc_ha_yr), c(2.55, 4.55))
})

testthat::test_that("charged_grassland conserves the polity grazed carbon", {
  d <- .gn_partial_cover_grazed()
  out <- suppressWarnings(.gn_build_npp(
    resolution = "grid",
    data = d,
    method_grazing = "whep",
    grazed_area_basis = "charged_grassland"
  ))
  testthat::expect_equal(.gn_removed_grazed_mg(out, d), 450)
  # The same 450 MgC over the 400 charged hectares is 1.125 MgC/ha, 2.5x the
  # default density, and the cell set is unchanged.
  grass <- dplyr::filter(out, .data$land_use == "grassland")
  testthat::expect_equal(nrow(grass), 2L)
  testthat::expect_equal(sort(grass$c_input_mgc_ha_yr), c(1.875, 3.875))
})

testthat::test_that("the uncharged grazing hectares are reported", {
  # Two reports fire on this fixture -- the excreta one from whep#1051 and the
  # grazing one this section is about -- so collect every warning rather than
  # letting expect_warning() re-raise the one it did not match.
  msgs <- character()
  withCallingHandlers(
    .gn_build_npp(
      resolution = "grid",
      data = .gn_partial_cover_grazed(),
      method_grazing = "whep"
    ),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_true(
    any(grepl("of the grazed carbon is removed from nothing", msgs))
  )
})

testthat::test_that("a fully covered polity is not warned about for grazing", {
  testthat::expect_silent(
    .gn_build_npp(
      resolution = "grid",
      data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
      method_grazing = "whep"
    )
  )
})

testthat::test_that("the grazed bases agree when every hectare is charged", {
  bases <- c("luh2_grassland", "charged_grassland")
  out <- purrr::map(bases, \(b) {
    .gn_build_npp(
      resolution = "grid",
      data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
      method_grazing = "whep",
      grazed_area_basis = b
    ) |>
      dplyr::select(-"method_grazed_area")
  })
  testthat::expect_equal(out[[2]], out[[1]])
})

testthat::test_that("method_grazed_area records the basis at both grains", {
  purrr::walk(c("grid", "polity"), function(res) {
    out <- .gn_build_npp(
      resolution = res,
      data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
      method_grazing = "whep",
      grazed_area_basis = "charged_grassland"
    )
    testthat::expect_true(all(out$method_grazed_area == "charged_grassland"))
  })
  default <- .gn_build_npp(
    data = .gn_fixture_data(excreta = TRUE, intake = TRUE),
    method_grazing = "whep"
  )
  testthat::expect_true(all(default$method_grazed_area == "luh2_grassland"))
})

testthat::test_that("an unknown grazed area basis is refused", {
  testthat::expect_error(
    whep::build_grass_natural_carbon_inputs(
      data = .gn_fixture_data(),
      grazed_area_basis = "lpjml_stand"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("a conserving grazed basis that lost mass aborts", {
  # Reach the assertion directly: a density half of what the charged hectares
  # need, which is the shape a future change to the divisor would take.
  density <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    year = 2000L,
    grazed_c_mgc_ha_yr = 0.5
  )
  grazed_c <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    year = 2000L,
    grazed_c_mg = 400
  )
  charged <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    year = 2000L,
    grass_area_ha = 400
  )
  testthat::expect_error(
    whep:::.gn_check_grazed_mass(
      density,
      grazed_c,
      charged,
      "charged_grassland"
    ),
    "whole grazed carbon"
  )
  # The default basis is not held to it: not conserving is what it is.
  testthat::expect_equal(
    whep:::.gn_check_grazed_mass(density, grazed_c, charged, "luh2_grassland"),
    density
  )
})

testthat::test_that("litterfall is converted from per-cell to per-stand", {
  # litfallc_nv is a whole-cell density; pft_npp is per-stand. Half-natural
  # cell shedding 2 MgC/ha of cell area experiences 4 on its own stand.
  natural <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~npp_c_mgc_ha_yr,
    0.25, 0.25, 2000L, "natural", 9
  )
  out <- whep:::.gn_attach_litterfall(
    natural,
    list(
      litterfall_nv = tibble::tribble(
        ~lon, ~lat, ~year, ~litterfall_c_mgc_ha_yr,
        0.25, 0.25, 2000L, 2
      ),
      natural_cover = tibble::tribble(
        ~lon, ~lat, ~year, ~natural_stand_frac, ~natural_cover,
        0.25, 0.25, 2000L, 0.5, 0.9
      )
    ),
    years = 2000L,
    run_dir = NULL
  )
  testthat::expect_equal(out$litterfall_c_mgc_ha_yr, 4)
  # The production column and the row itself survive the join.
  testthat::expect_equal(out$npp_c_mgc_ha_yr, 9)
  testthat::expect_identical(nrow(out), 1L)
})

testthat::test_that("a cell with no natural stand gets no per-stand value", {
  # Dividing by zero would manufacture an infinite carbon input.
  natural <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~npp_c_mgc_ha_yr,
    0.25, 0.25, 2000L, "natural", 9
  )
  out <- whep:::.gn_attach_litterfall(
    natural,
    list(
      litterfall_nv = tibble::tribble(
        ~lon, ~lat, ~year, ~litterfall_c_mgc_ha_yr,
        0.25, 0.25, 2000L, 0
      ),
      natural_cover = tibble::tribble(
        ~lon, ~lat, ~year, ~natural_stand_frac, ~natural_cover,
        0.25, 0.25, 2000L, 0, 0
      )
    ),
    years = 2000L,
    run_dir = NULL
  )
  testthat::expect_identical(nrow(out), 1L)
  testthat::expect_true(is.na(out$litterfall_c_mgc_ha_yr))
})

testthat::test_that("litterfall NA on a cell with no production is zero litter", {
  # The pin masks litter where no natural PFT grows, so NA sits exactly on
  # the zero-NPP cells (612 of 58,795 natural rows at 2000). Those become 0;
  # an NA on a producing cell stays NA rather than being absorbed.
  d <- .gn_fixture_data()
  d$npp <- NULL
  d$harvestc <- NULL
  d$stand_frac <- NULL
  d$net_c <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~npp_c_mgc_ha_yr, ~litterfall_c_mgc_ha_yr,
    ~woody_share,
    0.25, 0.25, 2000L, "natural", 0, NA, 0.5,
    0.75, 0.25, 2000L, "natural", 5, NA, 0.5,
    0.25, 0.75, 2000L, "natural", 5, 4, 0.5
  )
  d$country_grid <- tibble::tibble(
    lon = c(0.25, 0.75, 0.25),
    lat = c(0.25, 0.25, 0.75),
    area_code = 1L,
    cell_area_frac = 1
  )
  out <- whep::build_grass_natural_carbon_inputs(data = d) |>
    dplyr::filter(land_use == "natural") |>
    dplyr::arrange(lat, lon)
  testthat::expect_equal(out$c_input_mgc_ha_yr, c(0, NA, 4))
  # Production is untouched by the rule.
  npp <- whep::build_grass_natural_carbon_inputs(
    data = d,
    method_natural_c = "npp"
  ) |>
    dplyr::filter(land_use == "natural") |>
    dplyr::arrange(lat, lon)
  testthat::expect_equal(npp$c_input_mgc_ha_yr, c(0, 5, 5))
})

# ---- method_grazing: whose herd grazes the sward ----------------------------
# LPJmL 6.1 runs its own livestock module on managed grassland, so the layer
# arrives already grazed: pft_harvestc is the uptake NET of the feces and
# urine returned to the stand. Adding WHEP's excreta to that, which the
# excreta argument used to do unconditionally, books the same return twice.
# The default now charges the class WHEP's own removal and return instead,
# starting from the whole production so nothing of LPJmL's grazing survives.
#
# Fixture arithmetic, polity 1 over 400 ha of grassland:
#   grazed  100 t DM * 0.45 = 45 MgC   -> 0.1125 MgC/ha
#   excreta                   80 MgC   -> 0.2 MgC/ha
#   cell A whole production (0.3*400 + 0.1*600)/0.4 = 450 gC/m2 = 4.5 MgC/ha
#   cell A net of LPJmL's grazing (0.3*300 + 0.1*0)/0.4 = 225      = 2.25
#   cell B whole 500 gC/m2 = 5.0, net (500-50) = 4.5

.gn_grass_rows <- function(...) {
  .gn_build_npp(resolution = "grid", ...) |>
    dplyr::filter(land_use == "grassland") |>
    dplyr::arrange(lon)
}

testthat::test_that("the whep method charges WHEP's removal and return", {
  out <- .gn_grass_rows(
    data = .gn_fixture_data(intake = TRUE),
    method_grazing = "whep"
  )
  testthat::expect_equal(
    out$c_input_mgc_ha_yr,
    c(4.5 - 0.1125 + 0.2, 5 - 0.1125 + 0.2)
  )
  testthat::expect_identical(
    unique(out$method_c_input),
    "lpjml_npp_minus_whep_grazing"
  )
})

testthat::test_that("the lpjml method keeps the model's own grazing", {
  out <- .gn_grass_rows(data = .gn_fixture_data(excreta = FALSE))
  testthat::expect_equal(out$c_input_mgc_ha_yr, c(2.25, 4.5))
  testthat::expect_identical(
    unique(out$method_c_input),
    "lpjml_npp_minus_harvest"
  )
})

testthat::test_that("the methods differ by exactly the two herds", {
  lpjml <- .gn_grass_rows(data = .gn_fixture_data(excreta = FALSE))
  whep_m <- .gn_grass_rows(
    data = .gn_fixture_data(intake = TRUE),
    method_grazing = "whep"
  )
  # LPJmL's grazing (harvest) is added back and WHEP's is taken off, so the
  # difference is the model's removal minus WHEP's, plus WHEP's return.
  lpjml_removed <- c(4.5 - 2.25, 5 - 4.5)
  testthat::expect_equal(
    whep_m$c_input_mgc_ha_yr - lpjml$c_input_mgc_ha_yr,
    lpjml_removed - 0.1125 + 0.2
  )
})

testthat::test_that("only the grass rows are grazed off the sward", {
  # The feed cascade's grass-deficit substitute comes out of the non-grass
  # supply; charging it to grassland would remove carbon nothing ate there.
  base <- .gn_grass_rows(
    data = .gn_fixture_data(intake = TRUE),
    method_grazing = "whep"
  )
  more_substitute <- .gn_intake_fixture()
  more_substitute$intake_dm_t[more_substitute$feed_quality != "grass"] <- 1e6
  moved <- .gn_grass_rows(
    data = .gn_fixture_data(intake = more_substitute),
    method_grazing = "whep"
  )
  testthat::expect_equal(moved$c_input_mgc_ha_yr, base$c_input_mgc_ha_yr)
})

testthat::test_that("the lpjml method refuses WHEP's excreta, loudly", {
  # The latent double count: this used to add the excreta silently on top of
  # a layer that already carried LPJmL's own return.
  testthat::expect_warning(
    with_ex <- .gn_grass_rows(data = .gn_fixture_data(excreta = TRUE)),
    "Ignoring"
  )
  without <- .gn_grass_rows(data = .gn_fixture_data(excreta = FALSE))
  testthat::expect_equal(with_ex$c_input_mgc_ha_yr, without$c_input_mgc_ha_yr)
})

testthat::test_that("the whep method aborts without its own inputs", {
  # Reading absent inputs as zero would silently turn grazed grassland into
  # ungrazed grassland, an input even LPJmL's harvest was subtracted from.
  testthat::expect_error(
    .gn_grass_rows(
      data = .gn_fixture_data(excreta = TRUE),
      method_grazing = "whep"
    ),
    "livestock_intake"
  )
  testthat::expect_error(
    .gn_grass_rows(
      data = .gn_fixture_data(excreta = FALSE, intake = TRUE),
      method_grazing = "whep"
    ),
    "excreta"
  )
})

testthat::test_that("a year the intake does not cover aborts", {
  # A gap in WHEP's feed chain and a year nothing grazed are the same number
  # once the missing rows become a zero removal.
  short <- .gn_intake_fixture()
  short$year <- 1999L
  testthat::expect_error(
    .gn_grass_rows(
      data = .gn_fixture_data(intake = short),
      method_grazing = "whep"
    ),
    "2000"
  )
})

testthat::test_that("grazing beyond production is floored and reported", {
  # The removal is a polity total spread uniformly, so a cell below the
  # polity mean can be asked for more carbon than it grew.
  hungry <- .gn_intake_fixture(grass_dm_t = 1e5)
  testthat::expect_warning(
    out <- .gn_grass_rows(
      data = .gn_fixture_data(intake = hungry),
      method_grazing = "whep"
    ),
    "exceeds grassland production"
  )
  # Nothing but the excreta is left on either cell, and neither goes negative.
  testthat::expect_equal(out$c_input_mgc_ha_yr, c(0.2, 0.2))
})

testthat::test_that("a grassland layer without the net column is refused", {
  # Before the split, `npp_c_mgc_ha_yr` on a grassland row meant production
  # already net of LPJmL's grazing. Read as the whole production it would
  # double-subtract the grazing; the two cannot be told apart, so the layer
  # is refused under either method.
  d <- .gn_fixture_data(excreta = FALSE)
  d$npp <- NULL
  d$harvestc <- NULL
  d$stand_frac <- NULL
  d$net_c <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~npp_c_mgc_ha_yr,
    0.25, 0.25, 2000L, "grassland", 2
  )
  testthat::expect_error(.gn_build_npp(data = d), "net_c_mgc_ha_yr")
  testthat::expect_error(
    .gn_build_npp(data = d, method_grazing = "whep"),
    "net_c_mgc_ha_yr"
  )
})

testthat::test_that("floored grazing carbon is reported as mass, weighted by area", {
  # The warning used to report an area-unweighted ratio of per-hectare
  # densities, so a 1 ha cell short by 4 MgC/ha and a 10,000 ha cell short by
  # 0.01 MgC/ha contributed equally. The quantity a reader needs is the mass
  # that did not get removed.
  rows <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 0.25,
    year = 2020L,
    npp_c_mgc_ha_yr = c(1, 5),
    grazed_c = c(5, 5)
  )
  land_use <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 0.25,
    year = 2020L,
    land_use = "grassland",
    area_ha = c(1, 10000)
  )
  # Only the first cell is short, by 4 MgC/ha over 1 ha = 4 Mg C.
  testthat::expect_warning(
    whep:::.gn_warn_grazing_over_prod(rows, land_use),
    "Tg C unremoved"
  )
  testthat::expect_warning(
    whep:::.gn_warn_grazing_over_prod(rows, land_use),
    "Mha"
  )
  # Without a land-use layer it must SAY it is not a mass rather than pretend.
  testthat::expect_warning(
    whep:::.gn_warn_grazing_over_prod(rows),
    "not a mass"
  )
})

testthat::test_that("a tiny cell cannot dominate the floored-carbon report", {
  # The regression for the weighting itself: make the small cell hugely short
  # and the large cell barely so. Unweighted the small one dominates; weighted
  # it is negligible, which is the truth.
  rows <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 0.25,
    year = 2020L,
    npp_c_mgc_ha_yr = c(0.001, 4.99),
    grazed_c = c(100, 5)
  )
  land_use <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 0.25,
    year = 2020L,
    land_use = "grassland",
    area_ha = c(1, 1e6)
  )
  w <- testthat::capture_warnings(
    whep:::.gn_warn_grazing_over_prod(rows, land_use)
  )
  # Unremoved mass = 100 Mg (tiny cell) + 0.01 * 1e6 = 10,100 Mg, against
  # asked = 100 + 5e6. So the share is ~0.2%, not the ~95% an unweighted
  # density ratio would report.
  testthat::expect_true(any(grepl("0.2%", w, fixed = TRUE)))
})

testthat::test_that("a conserving basis that lost mass aborts", {
  # The assertion the issue asked for, reached directly: a density that does
  # not deliver the polity's whole excreta carbon must stop the build rather
  # than ship a quietly short grassland input.
  density <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    year = 2000L,
    excreta_c_mgc_ha_yr = 1
  )
  grass_c <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    year = 2000L,
    excreta_c_mg = 1000
  )
  charged <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    year = 2000L,
    grass_area_ha = 400
  )
  testthat::expect_error(
    whep:::.gn_check_excreta_mass(
      density,
      grass_c,
      charged,
      "charged_grassland"
    ),
    "whole grazing excreta carbon"
  )
  # The default basis is not held to it: it is the behaviour under review.
  testthat::expect_equal(
    whep:::.gn_check_excreta_mass(density, grass_c, charged, "luh2_grassland"),
    density
  )
})

testthat::test_that("the whep grazing method names both missing inputs", {
  # whep#1120 moved this refusal behind a pair of shared helpers so
  # `build_carbon_balance()` can raise the same message at its entry. Nothing
  # pinned the message before, so pin it here: it must name whichever of the
  # two is absent, say that neither has a reader, and offer the "lpjml" way
  # out.
  neither <- .gn_fixture_data(excreta = FALSE, intake = FALSE)
  testthat::expect_error(
    .gn_build_npp(data = neither, method_grazing = "whep"),
    "livestock_intake"
  )
  testthat::expect_error(
    .gn_build_npp(data = neither, method_grazing = "whep"),
    "excreta"
  )
  testthat::expect_error(
    .gn_build_npp(
      data = .gn_fixture_data(excreta = TRUE, intake = FALSE),
      method_grazing = "whep"
    ),
    "livestock_intake"
  )
  testthat::expect_error(
    .gn_build_npp(
      data = .gn_fixture_data(excreta = FALSE, intake = TRUE),
      method_grazing = "whep"
    ),
    "excreta"
  )
  testthat::expect_equal(
    whep:::.gn_missing_grazing_inputs(neither),
    c("livestock_intake", "excreta")
  )
  testthat::expect_equal(
    whep:::.gn_missing_grazing_inputs(list(livestock_intake = 1, excreta = 1)),
    NULL
  )
})

# ---- whep#1034: a moved feed_quality label ---------------------------------

testthat::test_that("a moved grass label cannot read as an ungrazed sward", {
  # Unguarded, an intake whose grass rows are spelled "Grass" removes nothing:
  # every grassland cell comes out identical to a run where nobody grazed,
  # still stamped as WHEP's grazing having been subtracted.
  relabelled <- dplyr::mutate(
    .gn_intake_fixture(),
    feed_quality = dplyr::if_else(
      .data$feed_quality == "grass",
      "Grass",
      .data$feed_quality
    )
  )
  grass_c <- function(intake) {
    suppressWarnings(.gn_build_npp(
      resolution = "grid",
      data = .gn_fixture_data(excreta = TRUE, intake = intake),
      method_grazing = "whep"
    )) |>
      dplyr::filter(.data$land_use == "grassland")
  }
  unguarded <- testthat::with_mocked_bindings(
    grass_c(relabelled),
    check_labels_supplied = function(data, ...) invisible(data)
  )
  ungrazed <- grass_c(.gn_intake_fixture(grass_dm_t = 0))
  grazed <- grass_c(.gn_intake_fixture())

  testthat::expect_false(isTRUE(all.equal(
    grazed$c_input_mgc_ha_yr,
    ungrazed$c_input_mgc_ha_yr
  )))
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      unguarded$c_input_mgc_ha_yr,
      ungrazed$c_input_mgc_ha_yr
    )) &&
      all(unguarded$method_c_input == "lpjml_npp_minus_whep_grazing"),
    guard = grass_c(relabelled),
    class = "whep_absent_label"
  )
})

testthat::test_that("build_grass_natural_carbon_inputs resolves pure polity_code and Boundary-1 legacy inputs", {
  code_map <- c("203" = "ESP-1800-2025", "11" = "AUT-1919-2025")
  to_pol <- function(df) {
    df |>
      dplyr::mutate(
        polity_code = unname(code_map[as.character(.data$area_code)])
      ) |>
      dplyr::select(-"area_code")
  }
  cg_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~cell_area_frac,
    -3.75, 40.25, 203L,       1,
    14.25, 47.75, 11L,        1
  )
  net_c <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~land_use,   ~npp_c_mgc_ha_yr, ~net_c_mgc_ha_yr,
    ~litterfall_c_mgc_ha_yr, ~woody_share,
    -3.75, 40.25, 2000L, "grassland", 4.0, 3.0, NA_real_, NA_real_,
    -3.75, 40.25, 2000L, "natural",   5.0, 5.0, 4.2,      0.7,
    14.25, 47.75, 2000L, "grassland", 3.5, 2.5, NA_real_, NA_real_,
    14.25, 47.75, 2000L, "natural",   6.0, 6.0, 5.1,      0.8
  )
  lu_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~year, ~land_use,   ~area_ha,
    -3.75, 40.25, 203L,       2000L, "grassland", 100,
    -3.75, 40.25, 203L,       2000L, "natural",   200,
    14.25, 47.75, 11L,        2000L, "grassland", 150,
    14.25, 47.75, 11L,        2000L, "natural",   250
  )
  intake_legacy <- tibble::tribble(
    ~year, ~territory, ~feed_quality, ~intake_dm_t,
    2000L, "203",      "grass",       100,
    2000L, "11",       "grass",       150
  )
  excreta_legacy <- tibble::tribble(
    ~year, ~territory, ~land_use,   ~applied_c,
    2000L, "203",      "Grassland", 20,
    2000L, "11",       "Grassland", 30
  )
  intake_pol <- dplyr::mutate(
    intake_legacy,
    polity_code = unname(code_map[.data$territory])
  ) |>
    dplyr::select(-"territory")
  excreta_pol <- dplyr::mutate(
    excreta_legacy,
    polity_code = unname(code_map[.data$territory])
  ) |>
    dplyr::select(-"territory")

  ref_area <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    excreta_area_basis = "charged_grassland",
    grazed_area_basis = "charged_grassland",
    data = list(
      net_c = net_c,
      country_grid = cg_area,
      land_use = lu_area,
      livestock_intake = intake_legacy,
      excreta = excreta_legacy
    )
  )
  pure_pol <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    excreta_area_basis = "charged_grassland",
    grazed_area_basis = "charged_grassland",
    data = list(
      net_c = net_c,
      country_grid = to_pol(cg_area),
      land_use = to_pol(lu_area),
      livestock_intake = intake_pol,
      excreta = excreta_pol
    )
  )
  # Mixed Boundary-1 inputs: polity_code country_grid + legacy area_code
  # land_use + legacy stringified area_code territory on intake/excreta
  mixed_pol <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    excreta_area_basis = "charged_grassland",
    grazed_area_basis = "charged_grassland",
    data = list(
      net_c = net_c,
      country_grid = to_pol(cg_area),
      land_use = lu_area,
      livestock_intake = intake_legacy,
      excreta = excreta_legacy
    )
  )

  testthat::expect_true("polity_code" %in% names(pure_pol))
  testthat::expect_false("area_code" %in% names(pure_pol))
  testthat::expect_identical(mixed_pol, pure_pol)

  testthat::expect_identical(ref_area, pure_pol)
})

testthat::test_that("GForce LPJmL aggregation and polity finalise handle edge cases and provenance", {
  # Include negative NPP, zero-total natural cell (woody_share -> 1), and a
  # zero-stand-frac grassland cell (falls back to plain mean of stands).
  npp <- tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft, ~value,
    0.25, 0.25, 2015L, 1L, "tropical broadleaved evergreen tree", 0,
    0.25, 0.25, 2015L, 10L, "Temperate C3 grass", -5,
    0.75, 0.25, 2015L, 1L, "tropical broadleaved evergreen tree", 300,
    0.75, 0.25, 2015L, 10L, "Temperate C3 grass", 100,
    0.25, 0.25, 2015L, 25L, "rainfed grassland", 200,
    0.25, 0.25, 2015L, 41L, "irrigated grassland", 400
  )
  harv <- tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft, ~value,
    0.25, 0.25, 2015L, 14L, "rainfed grassland", 50,
    0.25, 0.25, 2015L, 30L, "irrigated grassland", 100
  )
  sf <- tibble::tribble(
    ~lon, ~lat, ~year, ~name_pft, ~stand_frac,
    0.25, 0.25, 2015L, "rainfed grassland", 0,
    0.25, 0.25, 2015L, "irrigated grassland", 0
  )
  npp_r <- whep::whep_carry_access(
    npp,
    whep:::.mark_access(tibble::tibble(x = 1), "restricted")
  )
  net_c <- whep:::.gn_net_c_from_lpjml(
    list(npp = npp_r, harvestc = harv, stand_frac = sf),
    years = 2015L
  )
  testthat::expect_identical(whep::whep_data_access(net_c), "restricted")
  nat0 <- net_c[net_c$land_use == "natural" & net_c$lon == 0.25, , drop = FALSE]
  nat1 <- net_c[net_c$land_use == "natural" & net_c$lon == 0.75, , drop = FALSE]
  testthat::expect_equal(nat0$npp_c_mgc_ha_yr, 0)
  testthat::expect_equal(nat0$woody_share, 1)
  testthat::expect_equal(nat1$woody_share, 0.75)
  gr0 <- net_c[net_c$land_use == "grassland", , drop = FALSE]
  testthat::expect_equal(gr0$npp_c_mgc_ha_yr, mean(c(200, 400)) * 0.01)
  testthat::expect_equal(gr0$net_c_mgc_ha_yr, mean(c(150, 300)) * 0.01)

  # Polity finalisation with zero-area fallback propagates restricted provenance.
  cg <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~cell_area_frac,
    0.25, 0.25, "ESP-1978-2025", 1,
    0.75, 0.25, "ESP-1978-2025", 1
  )
  lu <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, "ESP-1978-2025", 2015L, "grassland", 0,
    0.75, 0.25, "ESP-1978-2025", 2015L, "natural", 0
  )
  pol <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    method_grazing = "lpjml",
    method_natural_c = "npp",
    data = list(net_c = net_c, country_grid = cg, land_use = lu)
  )
  testthat::expect_identical(whep::whep_data_access(pol), "restricted")
  testthat::expect_equal(
    pol$c_input_mgc_ha_yr[pol$land_use == "natural"],
    2.0
  )
})

# ---- Opt-in carbon-mass humified_fraction weighting (whep#2002) -------------

.gn_hw_fixture <- function() {
  # Two polities x two heterogeneous cells each:
  # - ESP: grassland has heterogeneous NPP (1.0 vs 6.0 MgC/ha/yr) + uniform
  #   excreta -> higher humified_fraction on low-NPP cell (Cov(h, c) < 0);
  #   natural has low-input herbaceous cell (1.5, woody_share = 0.1) vs
  #   high-input woody cell (7.5, woody_share = 0.9) -> Cov(h, c) > 0.
  # - AUT: constant woody_share & equal grassland NPP -> Cov(h, c) == 0.
  net_c <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~land_use,   ~npp_c_mgc_ha_yr, ~net_c_mgc_ha_yr, ~litterfall_c_mgc_ha_yr, ~woody_share,
    -3.75, 40.25, 2010L, "grassland", 1.0,              0.8,              NA_real_,                NA_real_,
    -2.75, 40.25, 2010L, "grassland", 6.0,              5.0,              NA_real_,                NA_real_,
    -3.75, 40.25, 2010L, "natural",   2.0,              NA_real_,         1.5,                     0.10,
    -2.75, 40.25, 2010L, "natural",   9.0,              NA_real_,         7.5,                     0.90,
    14.25, 47.75, 2010L, "grassland", 4.0,              3.0,              NA_real_,                NA_real_,
    15.25, 47.75, 2010L, "grassland", 4.0,              3.0,              NA_real_,                NA_real_,
    14.25, 47.75, 2010L, "natural",   5.0,              NA_real_,         4.0,                     0.75,
    15.25, 47.75, 2010L, "natural",   7.0,              NA_real_,         6.0,                     0.75
  )
  cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    -3.75, 40.25, "ESP-1978-2025", 1,
    -2.75, 40.25, "ESP-1978-2025", 1,
    14.25, 47.75, "AUT-1955-2025", 1,
    15.25, 47.75, "AUT-1955-2025", 1
  )
  lu <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~area_ha,
    -3.75, 40.25, "ESP-1978-2025", 2010L, "grassland", 300,
    -2.75, 40.25, "ESP-1978-2025", 2010L, "grassland", 700,
    -3.75, 40.25, "ESP-1978-2025", 2010L, "natural",   400,
    -2.75, 40.25, "ESP-1978-2025", 2010L, "natural",   600,
    14.25, 47.75, "AUT-1955-2025", 2010L, "grassland", 200,
    15.25, 47.75, "AUT-1955-2025", 2010L, "grassland", 300,
    14.25, 47.75, "AUT-1955-2025", 2010L, "natural",   250,
    15.25, 47.75, "AUT-1955-2025", 2010L, "natural",   550
  )
  intake <- tibble::tribble(
    ~year, ~polity_code,    ~feed_quality, ~intake_dm_t,
    2010L, "ESP-1978-2025", "grass",       400,
    2010L, "AUT-1955-2025", "grass",       200
  )
  excreta <- tibble::tribble(
    ~year, ~polity_code,    ~land_use,   ~applied_c,
    2010L, "ESP-1978-2025", "Grassland", 500,
    2010L, "AUT-1955-2025", "Grassland", 150
  )
  list(
    net_c = net_c,
    country_grid = cg,
    land_use = lu,
    livestock_intake = intake,
    excreta = excreta,
    residue_humification = whep::residue_humification
  )
}

testthat::test_that("humified_weighting = 'c_mass' conserves humified C while default 'area' holds legacy parity (#2002)", {
  d <- .gn_hw_fixture()

  grid_area <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    humified_weighting = "area",
    data = d
  )
  grid_cmass <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    humified_weighting = "c_mass",
    data = d
  )
  # Grid pass-through leaves cell values untouched and stamps provenance.
  testthat::expect_identical(
    unique(grid_area$method_humified_weighting),
    "area"
  )
  testthat::expect_identical(
    unique(grid_cmass$method_humified_weighting),
    "c_mass"
  )
  testthat::expect_identical(
    dplyr::select(grid_cmass, -"method_humified_weighting"),
    dplyr::select(grid_area, -"method_humified_weighting")
  )

  pol_default <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    data = d
  )
  pol_area <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    humified_weighting = "area",
    data = d
  )
  pol_cmass <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    humified_weighting = "c_mass",
    data = d
  )

  # Default matches explicit "area" bit-for-bit (Policy 18).
  testthat::expect_identical(pol_default, pol_area)
  testthat::expect_identical(
    unique(pol_area$method_humified_weighting),
    "area"
  )
  testthat::expect_identical(
    unique(pol_cmass$method_humified_weighting),
    "c_mass"
  )

  # c_input_mgc_ha_yr is identical between "area" and "c_mass".
  ord <- c("polity_code", "year", "land_use")
  pol_area <- dplyr::arrange(pol_area, dplyr::across(dplyr::all_of(ord)))
  pol_cmass <- dplyr::arrange(pol_cmass, dplyr::across(dplyr::all_of(ord)))
  testthat::expect_equal(
    pol_cmass$c_input_mgc_ha_yr,
    pol_area$c_input_mgc_ha_yr,
    tolerance = 0
  )

  # Cell-level ground truth for every (polity_code, year, land_use) group.
  truth <- grid_area |>
    dplyr::left_join(
      d$land_use,
      by = c("lon", "lat", "polity_code", "year", "land_use")
    ) |>
    dplyr::summarise(
      area_tot = sum(.data$area_ha),
      c_mass_tot = sum(.data$area_ha * .data$c_input_mgc_ha_yr),
      hc_tot = sum(
        .data$area_ha * .data$c_input_mgc_ha_yr * .data$humified_fraction
      ),
      hf_area_exp = sum(.data$area_ha * .data$humified_fraction) /
        sum(.data$area_ha),
      hf_cmass_exp = sum(
        .data$area_ha * .data$c_input_mgc_ha_yr * .data$humified_fraction
      ) /
        sum(.data$area_ha * .data$c_input_mgc_ha_yr),
      .by = c("polity_code", "year", "land_use")
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(ord)))

  # Exact float64 conservation under "c_mass" across all groups.
  testthat::expect_equal(
    pol_cmass$humified_fraction,
    truth$hf_cmass_exp,
    tolerance = 1e-14
  )
  hc_cmass <- truth$area_tot *
    pol_cmass$c_input_mgc_ha_yr *
    pol_cmass$humified_fraction
  testthat::expect_lte(max(abs(hc_cmass - truth$hc_tot)), 1e-12)

  # Exact legacy area weighting under "area".
  testthat::expect_equal(
    pol_area$humified_fraction,
    truth$hf_area_exp,
    tolerance = 1e-14
  )

  # ESP natural has Cov(h, c) > 0 -> c_mass > area; ESP grassland has
  # Cov(h, c) < 0 -> c_mass < area; AUT has Cov(h, c) == 0 -> identical.
  esp_nat <- pol_cmass$polity_code == "ESP-1978-2025" &
    pol_cmass$land_use == "natural"
  esp_gr <- pol_cmass$polity_code == "ESP-1978-2025" &
    pol_cmass$land_use == "grassland"
  aut <- pol_cmass$polity_code == "AUT-1955-2025"
  testthat::expect_gt(
    pol_cmass$humified_fraction[esp_nat],
    pol_area$humified_fraction[esp_nat]
  )
  testthat::expect_lt(
    pol_cmass$humified_fraction[esp_gr],
    pol_area$humified_fraction[esp_gr]
  )
  testthat::expect_equal(
    pol_cmass$humified_fraction[aut],
    pol_area$humified_fraction[aut],
    tolerance = 1e-14
  )
})

testthat::test_that(".gn_finalise handles zero-C, NA, zero-area, empty, invalid args, and restricted provenance (#2002)", {
  x_edge <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input, ~method_excreta_area, ~method_grazed_area,
    # P1 grassland: all zero C, unequal areas -> c_mass uses area-weighted mean
    0.25, 0.25, "P01-2000-2025", 2010L, "grassland", 0.0,                0.10,               "m",             "luh2_grassland",     "luh2_grassland",
    0.75, 0.25, "P01-2000-2025", 2010L, "grassland", 0.0,                0.30,               "m",             "luh2_grassland",     "luh2_grassland",
    # P2 grassland: all zero C, all NA hf -> c_mass returns 0 (never NaN)
    0.25, 0.25, "P02-2000-2025", 2010L, "grassland", 0.0,                NA_real_,           "m",             "luh2_grassland",     "luh2_grassland",
    0.75, 0.25, "P02-2000-2025", 2010L, "grassland", 0.0,                NA_real_,           "m",             "luh2_grassland",     "luh2_grassland",
    # P3 grassland: positive C with one NA hf -> conserves sum(h*c*w, na.rm=T)
    0.25, 0.25, "P03-2000-2025", 2010L, "grassland", 2.0,                NA_real_,           "m",             "luh2_grassland",     "luh2_grassland",
    0.75, 0.25, "P03-2000-2025", 2010L, "grassland", 4.0,                0.25,               "m",             "luh2_grassland",     "luh2_grassland",
    # P4 grassland: one zero-C cell + one positive-C cell
    0.25, 0.25, "P04-2000-2025", 2010L, "grassland", 0.0,                0.40,               "m",             "luh2_grassland",     "luh2_grassland",
    0.75, 0.25, "P04-2000-2025", 2010L, "grassland", 4.0,                0.15,               "m",             "luh2_grassland",     "luh2_grassland",
    # P5 natural: absent from land_use (zero area), positive C -> equal-weight C mass
    0.25, 0.25, "P05-2000-2025", 2010L, "natural",   0.0,                0.325,              "m",             "luh2_grassland",     "luh2_grassland",
    0.75, 0.25, "P05-2000-2025", 2010L, "natural",   4.0,                0.2725,             "m",             "luh2_grassland",     "luh2_grassland",
    # P6 natural: absent from land_use (zero area), all zero C -> plain mean
    0.25, 0.25, "P06-2000-2025", 2010L, "natural",   0.0,                0.10,               "m",             "luh2_grassland",     "luh2_grassland",
    0.75, 0.25, "P06-2000-2025", 2010L, "natural",   0.0,                0.30,               "m",             "luh2_grassland",     "luh2_grassland",
    # P7 natural: absent from land_use, all zero C, all NA hf -> 0 (not NaN)
    0.25, 0.25, "P07-2000-2025", 2010L, "natural",   0.0,                NA_real_,           "m",             "luh2_grassland",     "luh2_grassland",
    0.75, 0.25, "P07-2000-2025", 2010L, "natural",   0.0,                NA_real_,           "m",             "luh2_grassland",     "luh2_grassland",
    # P8 natural: NA c_input propagates NA to both c_input and humified_fraction
    0.25, 0.25, "P08-2000-2025", 2010L, "natural",   NA_real_,           0.20,               "m",             "luh2_grassland",     "luh2_grassland",
    0.75, 0.25, "P08-2000-2025", 2010L, "natural",   4.0,                0.30,               "m",             "luh2_grassland",     "luh2_grassland"
  )
  lu_edge <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~area_ha,
    0.25, 0.25, "P01-2000-2025", 2010L, "grassland", 100,
    0.75, 0.25, "P01-2000-2025", 2010L, "grassland", 300,
    0.25, 0.25, "P02-2000-2025", 2010L, "grassland", 100,
    0.75, 0.25, "P02-2000-2025", 2010L, "grassland", 300,
    0.25, 0.25, "P03-2000-2025", 2010L, "grassland", 100,
    0.75, 0.25, "P03-2000-2025", 2010L, "grassland", 100,
    0.25, 0.25, "P04-2000-2025", 2010L, "grassland", 300,
    0.75, 0.25, "P04-2000-2025", 2010L, "grassland", 500,
    0.25, 0.25, "P08-2000-2025", 2010L, "natural",   100,
    0.75, 0.25, "P08-2000-2025", 2010L, "natural",   100
  )

  res_cm <- whep:::.gn_finalise(
    x_edge,
    "polity",
    lu_edge,
    humified_weighting = "c_mass"
  )
  res_ar <- whep:::.gn_finalise(
    x_edge,
    "polity",
    lu_edge,
    humified_weighting = "area"
  )
  get_hf <- function(df, p) df$humified_fraction[df$polity_code == p]

  testthat::expect_false(any(is.nan(res_cm$humified_fraction)))
  # P1: area-weighted fallback (0.10*100 + 0.30*300)/400 = 0.25 vs legacy 0.20
  testthat::expect_equal(
    get_hf(res_cm, "P01-2000-2025"),
    0.25,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    get_hf(res_ar, "P01-2000-2025"),
    0.20,
    tolerance = 1e-14
  )
  # P2: all NA hf with zero C -> 0 (not NaN)
  testthat::expect_equal(get_hf(res_cm, "P02-2000-2025"), 0, tolerance = 1e-14)
  # P3: H = 0 + 0.25*4*100 = 100 on C = 600 -> hf = 1/6
  testthat::expect_equal(
    get_hf(res_cm, "P03-2000-2025"),
    100 / 600,
    tolerance = 1e-14
  )
  # P4: zero-C cell gets 0 weight -> hf = 0.15 vs legacy area 195/800
  testthat::expect_equal(
    get_hf(res_cm, "P04-2000-2025"),
    0.15,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    get_hf(res_ar, "P04-2000-2025"),
    195 / 800,
    tolerance = 1e-14
  )
  # P5: zero-area fallback still weights by C mass -> 0.2725 vs legacy plain mean
  testthat::expect_equal(
    get_hf(res_cm, "P05-2000-2025"),
    0.2725,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    get_hf(res_ar, "P05-2000-2025"),
    mean(c(0.325, 0.2725)),
    tolerance = 1e-14
  )
  # P6 & P7: zero-area + zero-C fallback -> plain mean / 0
  testthat::expect_equal(
    get_hf(res_cm, "P06-2000-2025"),
    0.20,
    tolerance = 1e-14
  )
  testthat::expect_equal(get_hf(res_cm, "P07-2000-2025"), 0, tolerance = 1e-14)
  # P8: NA c_input propagates NA
  p8_cm <- dplyr::filter(res_cm, .data$polity_code == "P08-2000-2025")
  testthat::expect_true(is.na(p8_cm$c_input_mgc_ha_yr))
  testthat::expect_true(is.na(p8_cm$humified_fraction))

  # Empty input at both resolutions
  empty_pol <- whep:::.gn_finalise(
    x_edge[0L, ],
    "polity",
    lu_edge,
    humified_weighting = "c_mass"
  )
  testthat::expect_identical(nrow(empty_pol), 0L)
  testthat::expect_true("method_humified_weighting" %in% names(empty_pol))
  empty_grid <- whep:::.gn_finalise(
    x_edge[0L, ],
    "grid",
    lu_edge,
    humified_weighting = "c_mass"
  )
  testthat::expect_identical(nrow(empty_grid), 0L)

  # Invalid humified_weighting aborts via rlang::arg_match()
  testthat::expect_error(
    whep::build_grass_natural_carbon_inputs(
      humified_weighting = "mass",
      example = TRUE
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.gn_finalise(
      x_edge,
      "polity",
      lu_edge,
      humified_weighting = "bogus"
    ),
    class = "rlang_error"
  )

  # Restricted provenance preserved directly through .gn_finalise() and builder
  tag <- whep:::.mark_access(tibble::tibble(x = 1), "restricted")
  x_r <- whep::whep_carry_access(x_edge, tag)
  pol_r <- whep:::.gn_finalise(
    x_r,
    "polity",
    lu_edge,
    humified_weighting = "c_mass"
  )
  grid_r <- whep:::.gn_finalise(
    x_r,
    "grid",
    lu_edge,
    humified_weighting = "c_mass"
  )
  empty_r <- whep:::.gn_finalise(
    x_r[0L, ],
    "polity",
    lu_edge,
    humified_weighting = "c_mass"
  )
  testthat::expect_identical(whep::whep_data_access(pol_r), "restricted")
  testthat::expect_s3_class(pol_r, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(grid_r), "restricted")
  testthat::expect_identical(whep::whep_data_access(empty_r), "restricted")

  d_r <- .gn_hw_fixture()
  d_r$net_c <- whep::whep_carry_access(d_r$net_c, tag)
  built_r <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    humified_weighting = "c_mass",
    data = d_r
  )
  testthat::expect_identical(whep::whep_data_access(built_r), "restricted")
  testthat::expect_s3_class(built_r, "whep_restricted_tbl")
})

# ---- Deep invariant audit & mechanical bug regressions ----------------------

.gn_audit_fixture <- function() {
  list(
    net_c = tibble::tribble(
      ~lon, ~lat, ~year, ~land_use,   ~npp_c_mgc_ha_yr, ~net_c_mgc_ha_yr, ~litterfall_c_mgc_ha_yr, ~woody_share,
      0.25, 0.25, 2000L, "grassland", 4.5,              2.25,             NA_real_,                NA_real_,
      0.75, 0.25, 2000L, "grassland", 5.0,              4.50,             NA_real_,                NA_real_,
      0.25, 0.25, 2000L, "natural",   8.0,              NA_real_,         6.4,                     0.625,
      0.75, 0.25, 2000L, "natural",   9.0,              NA_real_,         7.2,                     1.0
    ),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~cell_area_frac,
      0.25, 0.25, "ESP-1800-2025", 1,
      0.75, 0.25, "ESP-1800-2025", 1
    ),
    land_use = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~area_ha,
      0.25, 0.25, "ESP-1800-2025", 2000L, "grassland", 100,
      0.75, 0.25, "ESP-1800-2025", 2000L, "grassland", 300,
      0.25, 0.25, "ESP-1800-2025", 2000L, "natural",   200,
      0.75, 0.25, "ESP-1800-2025", 2000L, "natural",   400
    ),
    excreta = tibble::tribble(
      ~year, ~polity_code,    ~land_use,   ~applied_c,
      2000L, "ESP-1800-2025", "Grassland", 80
    ),
    livestock_intake = tibble::tribble(
      ~year, ~polity_code,    ~feed_quality, ~intake_dm_t,
      2000L, "ESP-1800-2025", "grass",       100
    ),
    residue_humification = whep::residue_humification
  )
}

testthat::test_that("data.table inputs match tibbles, never mutate callers, and leak no DT attrs", {
  d_tbl <- .gn_audit_fixture()
  ref_grid <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    data = d_tbl
  )
  ref_pol <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    humified_weighting = "c_mass",
    data = d_tbl
  )

  d_dt <- lapply(d_tbl, data.table::as.data.table)
  data.table::setkeyv(d_dt$net_c, c("lon", "lat", "year"))
  data.table::setkeyv(d_dt$country_grid, c("lon", "lat"))
  data.table::setkeyv(d_dt$land_use, c("lon", "lat", "year"))
  snaps <- lapply(d_dt, data.table::copy)

  out_grid <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    data = d_dt
  )
  out_pol <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    humified_weighting = "c_mass",
    data = d_dt
  )

  testthat::expect_identical(
    dplyr::arrange(out_grid, .data$land_use, .data$lon, .data$lat),
    dplyr::arrange(ref_grid, .data$land_use, .data$lon, .data$lat)
  )
  testthat::expect_identical(out_pol, ref_pol)
  for (nm in names(d_dt)) {
    testthat::expect_identical(d_dt[[nm]], snaps[[nm]])
  }
  for (tbl in list(out_grid, out_pol)) {
    testthat::expect_false(".internal.selfref" %in% names(attributes(tbl)))
    testthat::expect_false("sorted" %in% names(attributes(tbl)))
    testthat::expect_false(data.table::is.data.table(tbl))
  }

  # Helper boundaries also strip DT attributes on keyed data.table inputs
  chk <- whep:::.gn_check_net_c(d_dt$net_c, "dt")
  testthat::expect_false(".internal.selfref" %in% names(attributes(chk)))
  testthat::expect_false("sorted" %in% names(attributes(chk)))

  g_dt <- data.table::as.data.table(ref_grid)
  data.table::setkeyv(g_dt, c("lon", "lat"))
  fin <- whep:::.gn_finalise(g_dt, "grid", d_dt$land_use)
  testthat::expect_false(".internal.selfref" %in% names(attributes(fin)))
  testthat::expect_false("sorted" %in% names(attributes(fin)))

  # Per-PFT path with keyed data.tables matches tibble path
  d_pft <- .gn_fixture_data(excreta = FALSE)
  ref_pft <- .gn_build_npp(resolution = "grid", data = d_pft)
  d_pft_dt <- lapply(d_pft, data.table::as.data.table)
  data.table::setkeyv(d_pft_dt$npp, c("lon", "lat", "year"))
  data.table::setkeyv(d_pft_dt$country_grid, c("lon", "lat"))
  out_pft <- .gn_build_npp(resolution = "grid", data = d_pft_dt)
  testthat::expect_identical(
    dplyr::arrange(out_pft, .data$land_use, .data$lon, .data$lat),
    dplyr::arrange(ref_pft, .data$land_use, .data$lon, .data$lat)
  )
})

testthat::test_that("restricted provenance survives internal readers, helpers, and DT inputs", {
  tag <- whep:::.mark_access(tibble::tibble(x = 1), "restricted")

  # .gn_attach_litterfall carries restricted provenance from all three inputs
  nat <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    land_use = "natural",
    npp_c_mgc_ha_yr = 5
  )
  lit <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    litterfall_c_mgc_ha_yr = 2
  )
  cov <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    natural_stand_frac = 0.5
  )
  al_lit <- whep:::.gn_attach_litterfall(
    nat,
    list(
      litterfall_nv = whep::whep_carry_access(lit, tag),
      natural_cover = cov
    ),
    2000L,
    NULL
  )
  al_cov <- whep:::.gn_attach_litterfall(
    nat,
    list(
      litterfall_nv = lit,
      natural_cover = whep::whep_carry_access(cov, tag)
    ),
    2000L,
    NULL
  )
  al_nat <- whep:::.gn_attach_litterfall(
    whep::whep_carry_access(nat, tag),
    list(litterfall_nv = lit, natural_cover = cov),
    2000L,
    NULL
  )
  testthat::expect_identical(whep::whep_data_access(al_lit), "restricted")
  testthat::expect_identical(whep::whep_data_access(al_cov), "restricted")
  testthat::expect_identical(whep::whep_data_access(al_nat), "restricted")

  # .gn_net_c_from_lpjml preserves restricted provenance from internal readers
  npp <- tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft,                           ~value,
    0.25, 0.25, 2000L, 1L,    "tropical broadleaved evergreen tree", 500,
    0.25, 0.25, 2000L, 25L,   "rainfed grassland",                 400
  )
  harv <- tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft,          ~value,
    0.25, 0.25, 2000L, 14L,   "rainfed grassland", 100
  )
  sf <- tibble::tribble(
    ~lon, ~lat, ~year, ~name_pft,          ~stand_frac,
    0.25, 0.25, 2000L, "rainfed grassland", 0.3
  )
  lit_r <- whep::whep_carry_access(lit, tag)
  seam_r <- testthat::with_mocked_bindings(
    whep:::.gn_net_c_from_lpjml(list(), years = 2000L, run_dir = tempdir()),
    read_lpjml_npp = function(var, ...) if (var == "npp") npp else harv,
    .gn_read_stand_frac = function(...) sf,
    .gn_has_litterfall_outputs = function(...) TRUE,
    read_lpjml_litterfall = function(...) lit_r,
    read_lpjml_natural_cover = function(...) cov
  )
  testthat::expect_identical(whep::whep_data_access(seam_r), "restricted")
  testthat::expect_s3_class(seam_r, "whep_restricted_tbl")

  # .gn_attach_polity preserves restricted provenance from cells and country_grid
  d <- .gn_audit_fixture()
  ap_cg <- whep:::.gn_attach_polity(
    d$net_c,
    whep::whep_carry_access(d$country_grid, tag)
  )
  ap_c <- whep:::.gn_attach_polity(
    whep::whep_carry_access(d$net_c, tag),
    d$country_grid
  )
  testthat::expect_identical(whep::whep_data_access(ap_cg), "restricted")
  testthat::expect_identical(whep::whep_data_access(ap_c), "restricted")

  # Restricted data.table input (whep_restricted_dt) survives builder cleanly
  d_rdt <- d
  d_rdt$country_grid <- whep::whep_carry_access(
    data.table::as.data.table(d$country_grid),
    tag
  )
  out_rdt <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    data = d_rdt
  )
  testthat::expect_identical(whep::whep_data_access(out_rdt), "restricted")
  testthat::expect_false(data.table::is.data.table(out_rdt))
})

testthat::test_that("multi-year country_grid joins by year and unresolved epochs abort", {
  d <- .gn_audit_fixture()
  ref <- whep::build_grass_natural_carbon_inputs(resolution = "grid", data = d)

  # Same polity across two years must neither double rows nor double grass area
  d_my <- d
  d_my$country_grid <- dplyr::bind_rows(
    dplyr::mutate(d$country_grid, year = 2000L),
    dplyr::mutate(d$country_grid, year = 2001L)
  )
  out_my <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    data = d_my
  )
  testthat::expect_identical(nrow(out_my), nrow(ref))
  testthat::expect_identical(out_my, ref)

  # Polity split across years matches strictly by year (no cross-year bleed)
  cg_split <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~cell_area_frac,
    0.25, 0.25, "SUD-1956-2011", 2010L, 1,
    0.25, 0.25, "SDN-2011-2025", 2012L, 1
  )
  cells_split <- tibble::tribble(
    ~lon, ~lat, ~year, ~npp_c_mgc_ha_yr,
    0.25, 0.25, 2010L, 5,
    0.25, 0.25, 2012L, 6
  )
  attached <- whep:::.gn_attach_polity(cells_split, cg_split) |>
    dplyr::arrange(.data$year)
  testthat::expect_identical(nrow(attached), 2L)
  testthat::expect_identical(
    attached$polity_code,
    c("SUD-1956-2011", "SDN-2011-2025")
  )

  # Unresolved multi-epoch support (duplicate lon/lat/polity without year) aborts
  cg_epoch <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~cell_area_frac, ~start_year, ~end_year,
    0.25, 0.25, "ESP-1800-2025", 1,               1800L,       1950L,
    0.25, 0.25, "ESP-1800-2025", 1,               1950L,       2025L
  )
  testthat::expect_error(
    whep:::.gn_attach_polity(
      tibble::tibble(lon = 0.25, lat = 0.25, year = 2000L, npp_c_mgc_ha_yr = 5),
      cg_epoch
    ),
    class = "whep_polity_grid_duplicate"
  )
})

testthat::test_that("duplicate polity_code after territory resolution sums without doubling rows", {
  d_ref <- .gn_audit_fixture()
  ref <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    excreta_area_basis = "charged_grassland",
    grazed_area_basis = "charged_grassland",
    data = d_ref
  )

  d_dup <- d_ref
  d_dup$livestock_intake <- tibble::tribble(
    ~year, ~territory,      ~feed_quality, ~intake_dm_t,
    2000L, "ESP-1800-2025", "grass",       60,
    2000L, "203",           "grass",       40
  )
  d_dup$excreta <- tibble::tribble(
    ~year, ~territory,      ~land_use,   ~applied_c,
    2000L, "ESP-1800-2025", "Grassland", 50,
    2000L, "203",           "Grassland", 30
  )
  out_dup <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    excreta_area_basis = "charged_grassland",
    grazed_area_basis = "charged_grassland",
    data = d_dup
  )
  testthat::expect_identical(nrow(out_dup), nrow(ref))
  testthat::expect_equal(out_dup, ref)

  # Also verify under default luh2_grassland (previously silently doubled rows)
  ref_def <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    data = d_ref
  )
  out_def <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    data = d_dup
  )
  testthat::expect_identical(nrow(out_def), nrow(ref_def))
  testthat::expect_equal(out_def, ref_def)
})

testthat::test_that("lpjml ignores luh2_all_grassland and whep restricts extension to country_grid", {
  d <- .gn_audit_fixture()
  d$country_grid <- dplyr::bind_rows(
    d$country_grid,
    tibble::tibble(
      lon = 1.25,
      lat = 0.25,
      polity_code = "ESP-1800-2025",
      cell_area_frac = 1
    )
  )
  d$land_use <- dplyr::bind_rows(
    d$land_use,
    tibble::tibble(
      lon = 1.25,
      lat = 0.25,
      polity_code = "ESP-1800-2025",
      year = 2000L,
      land_use = "grassland",
      area_ha = 600
    )
  )
  testthat::expect_warning(
    out_lp <- whep::build_grass_natural_carbon_inputs(
      resolution = "grid",
      method_grazing = "lpjml",
      excreta_area_basis = "luh2_all_grassland",
      data = d
    ),
    "Ignoring"
  )
  d_clean <- utils::modifyList(
    d,
    list(excreta = NULL, livestock_intake = NULL)
  )
  ref_lp <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    method_grazing = "lpjml",
    excreta_area_basis = "luh2_grassland",
    data = d_clean
  )
  testthat::expect_identical(nrow(out_lp), nrow(ref_lp))
  testthat::expect_false(anyNA(out_lp$c_input_mgc_ha_yr))
  testthat::expect_identical(
    dplyr::select(out_lp, -"method_excreta_area"),
    dplyr::select(ref_lp, -"method_excreta_area")
  )

  # Natural-only net_c (0 grassland rows, no net_c_mgc_ha_yr) must not crash
  d_nat <- d
  d_nat$net_c <- dplyr::filter(d$net_c, .data$land_use == "natural") |>
    dplyr::select(-"net_c_mgc_ha_yr")
  out_nat <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    method_grazing = "lpjml",
    excreta_area_basis = "luh2_all_grassland",
    data = d_nat
  )
  testthat::expect_identical(sum(out_nat$land_use == "grassland"), 0L)

  # Under whep + luh2_all_grassland, land_use cells outside country_grid do not leak
  d_extra <- .gn_audit_fixture()
  d_extra$land_use <- dplyr::bind_rows(
    d_extra$land_use,
    tibble::tibble(
      lon = 9.25,
      lat = 9.25,
      polity_code = "FRA-1958-2025",
      year = 2000L,
      land_use = "grassland",
      area_ha = 500
    )
  )
  out_ex <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    method_grazing = "whep",
    excreta_area_basis = "luh2_all_grassland",
    data = d_extra
  )
  testthat::expect_false("FRA-1958-2025" %in% out_ex$polity_code)
})

testthat::test_that(".gn_report_excreta_area and .gn_report_grazed_area handle zero and NA mass cleanly", {
  total_area <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000L,
    grass_area_ha = 1000
  )
  charged_area <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000L,
    grass_area_ha = 400
  )
  # Zero excreta on partial-cover polity must be silent (never warn 0 MgC (NaN%))
  ex_zero <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000L,
    excreta_c_mg = 0
  )
  testthat::expect_silent(
    whep:::.gn_report_excreta_area(
      ex_zero,
      total_area,
      charged_area,
      "luh2_grassland"
    )
  )
  # NA excreta / grazed mass must not crash or warn NA%
  ex_na <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000L,
    excreta_c_mg = NA_real_
  )
  gr_na <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000L,
    grazed_c_mg = NA_real_
  )
  testthat::expect_silent(
    whep:::.gn_report_excreta_area(
      ex_na,
      total_area,
      charged_area,
      "luh2_grassland"
    )
  )
  testthat::expect_silent(
    whep:::.gn_report_grazed_area(
      gr_na,
      total_area,
      charged_area,
      "luh2_grassland"
    )
  )
})

testthat::test_that("coordinate rounding is consistent in grass area, over-grazing report, and finalise", {
  d <- .gn_audit_fixture()
  ref_grid <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    data = d
  )
  ref_pol <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    data = d
  )

  d_jit <- d
  d_jit$land_use$lon <- d_jit$land_use$lon + 1e-7
  out_grid <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    data = d_jit
  )
  testthat::expect_equal(out_grid, ref_grid)

  g_jit <- ref_grid
  g_jit$lon <- g_jit$lon + 1e-7
  out_pol <- whep:::.gn_finalise(g_jit, "polity", d$land_use)
  testthat::expect_equal(out_pol, ref_pol)

  rows <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ESP-1800-2025",
    year = 2000L,
    npp_c_mgc_ha_yr = 1,
    grazed_c = 5
  )
  lu_jit <- tibble::tibble(
    lon = 0.2500001,
    lat = 0.25,
    polity_code = "ESP-1800-2025",
    year = 2000L,
    land_use = "grassland",
    area_ha = 1e6
  )
  w <- testthat::capture_warnings(
    whep:::.gn_warn_grazing_over_prod(rows, lu_jit)
  )
  testthat::expect_true(any(grepl("4 Tg C unremoved", w, fixed = TRUE)))
  testthat::expect_true(any(grepl("1 Mha", w, fixed = TRUE)))
})

testthat::test_that(".gn_warn_grazing_over_prod weights border cells per polity without double-counting", {
  rows <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~npp_c_mgc_ha_yr, ~grazed_c,
    0.25, 0.25, "ESP-1800-2025", 2000L, 1.0,              5.0,
    0.25, 0.25, "FRA-1958-2025", 2000L, 5.0,              1.0
  )
  lu <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~area_ha,
    0.25, 0.25, "ESP-1800-2025", 2000L, "grassland", 1e6,
    0.25, 0.25, "FRA-1958-2025", 2000L, "grassland", 9e6
  )
  # ESP: 1 Mha short by 4 MgC/ha = 4 Tg C unremoved; total asked = 5 + 9 = 14 Tg C
  # (28.57%); over-grazed area = 1 Mha out of 10 Mha total (10%).
  w <- testthat::capture_warnings(whep:::.gn_warn_grazing_over_prod(rows, lu))
  testthat::expect_true(any(grepl("4 Tg C unremoved", w, fixed = TRUE)))
  testthat::expect_true(any(grepl("28.57%", w, fixed = TRUE)))
  testthat::expect_true(any(grepl("1 Mha, 10%", w, fixed = TRUE)))
})

testthat::test_that("NA keys never match across joins and duplicate lookup keys abort", {
  # .gn_attach_litterfall: NA lon must not match NA lon
  nat_na <- tibble::tibble(
    lon = c(0.25, NA_real_),
    lat = c(0.25, 0.25),
    year = c(2000L, 2000L),
    land_use = "natural",
    npp_c_mgc_ha_yr = c(5, 6)
  )
  lit_na <- tibble::tibble(
    lon = c(0.25, NA_real_),
    lat = c(0.25, 0.25),
    year = c(2000L, 2000L),
    litterfall_c_mgc_ha_yr = c(2, 99)
  )
  cov_na <- tibble::tibble(
    lon = c(0.25, NA_real_),
    lat = c(0.25, 0.25),
    year = c(2000L, 2000L),
    natural_stand_frac = c(0.5, 0.5)
  )
  al_out <- whep:::.gn_attach_litterfall(
    nat_na,
    list(litterfall_nv = lit_na, natural_cover = cov_na),
    2000L,
    NULL
  )
  testthat::expect_true(is.na(al_out$litterfall_c_mgc_ha_yr[is.na(al_out$lon)]))

  # .gn_attach_polity: NA lon must not match NA lon
  ap_out <- whep:::.gn_attach_polity(
    tibble::tibble(
      lon = c(0.25, NA_real_),
      lat = c(0.25, 0.25),
      year = 2000L,
      npp_c_mgc_ha_yr = c(5, 6)
    ),
    tibble::tibble(
      lon = c(0.25, NA_real_),
      lat = c(0.25, 0.25),
      polity_code = c("ESP-1800-2025", "FRA-1958-2025"),
      cell_area_frac = c(1, 1)
    )
  )
  testthat::expect_identical(nrow(ap_out), 1L)
  testthat::expect_identical(ap_out$polity_code, "ESP-1800-2025")

  # .gn_grassland_net: NA lon in npp must not match NA lon in harvestc/stand_frac
  npp_na <- tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft,          ~value,
    0.25, 0.25, 2000L, 25L,   "rainfed grassland", 400,
    NA,   0.25, 2000L, 25L,   "rainfed grassland", 500
  )
  harv_na <- tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft,          ~value,
    0.25, 0.25, 2000L, 14L,   "rainfed grassland", 100,
    NA,   0.25, 2000L, 14L,   "rainfed grassland", 400
  )
  sf_na <- tibble::tribble(
    ~lon, ~lat, ~year, ~name_pft,          ~stand_frac,
    0.25, 0.25, 2000L, "rainfed grassland", 0.3,
    NA,   0.25, 2000L, "rainfed grassland", 0.5
  )
  gn_out <- whep:::.gn_grassland_net(npp_na, harv_na, sf_na)
  na_row <- gn_out[is.na(gn_out$lon), , drop = FALSE]
  testthat::expect_equal(na_row$net_c_mgc_ha_yr, 5.0)

  # .gn_finalise: NA lon in x must not match NA lon in land_use
  x_na <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input, ~method_excreta_area, ~method_grazed_area,
    0.25, 0.25, "ESP-1800-2025", 2000L, "grassland", 4.0,                0.20,               "m",             "luh2_grassland",     "luh2_grassland",
    NA,   0.25, "ESP-1800-2025", 2000L, "grassland", 8.0,                0.30,               "m",             "luh2_grassland",     "luh2_grassland"
  )
  lu_na <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~area_ha,
    0.25, 0.25, "ESP-1800-2025", 2000L, "grassland", 100,
    NA,   0.25, "ESP-1800-2025", 2000L, "grassland", 900
  )
  fin_na <- whep:::.gn_finalise(x_na, "polity", lu_na)
  testthat::expect_equal(fin_na$c_input_mgc_ha_yr, 4.0)

  # Duplicate lookup keys abort loudly instead of silently duplicating rows/weights
  nat1 <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    land_use = "natural",
    npp_c_mgc_ha_yr = 5
  )
  lit1 <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    litterfall_c_mgc_ha_yr = 2
  )
  cov_dup <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(0.25, 0.25),
    year = c(2000L, 2000L),
    natural_stand_frac = c(0.5, 0.5)
  )
  testthat::expect_error(
    whep:::.gn_attach_litterfall(
      nat1,
      list(litterfall_nv = lit1, natural_cover = cov_dup),
      2000L,
      NULL
    ),
    "duplicate"
  )
  testthat::expect_error(
    whep:::.gn_attach_litterfall(
      nat1,
      list(
        litterfall_nv = dplyr::bind_rows(lit1, lit1),
        natural_cover = cov_dup[1L, ]
      ),
      2000L,
      NULL
    ),
    "duplicate"
  )

  npp1 <- tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft,          ~value,
    0.25, 0.25, 2000L, 25L,   "rainfed grassland", 400
  )
  harv1 <- tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft,          ~value,
    0.25, 0.25, 2000L, 14L,   "rainfed grassland", 100
  )
  sf1 <- tibble::tribble(
    ~lon, ~lat, ~year, ~name_pft,          ~stand_frac,
    0.25, 0.25, 2000L, "rainfed grassland", 0.3
  )
  testthat::expect_error(
    whep:::.gn_grassland_net(npp1, harv1, dplyr::bind_rows(sf1, sf1)),
    "duplicate"
  )
  testthat::expect_error(
    whep:::.gn_grassland_net(npp1, dplyr::bind_rows(harv1, harv1), sf1),
    "duplicate"
  )
})

testthat::test_that("NA, Inf, 0*Inf, and Inf/Inf edge cases avoid crashes and NaN corruption", {
  # .gn_woody_share handles NA and Inf cleanly
  testthat::expect_true(is.na(whep:::.gn_woody_share(c(3, NA), c(TRUE, FALSE))))
  testthat::expect_identical(
    whep:::.gn_woody_share(c(Inf, 1), c(TRUE, FALSE)),
    1
  )
  testthat::expect_identical(
    whep:::.gn_woody_share(c(1, Inf), c(TRUE, FALSE)),
    0
  )

  # .scip_gn_natural_agg handles Inf woody NPP without NaN
  npp_inf <- tibble::tribble(
    ~lon, ~lat, ~year, ~npft, ~name_pft,                            ~value,
    0.25, 0.25, 2000L, 1L,    "tropical broadleaved evergreen tree", Inf,
    0.25, 0.25, 2000L, 10L,   "Temperate C3 grass",                  100
  )
  agg_inf <- whep:::.scip_gn_natural_agg(npp_inf)
  testthat::expect_false(is.nan(agg_inf$woody_share))
  testthat::expect_identical(agg_inf$woody_share, 1)

  # .gn_attach_litterfall rejects non-finite natural_stand_frac = Inf
  al_inf <- whep:::.gn_attach_litterfall(
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      year = 2000L,
      land_use = "natural",
      npp_c_mgc_ha_yr = 5
    ),
    list(
      litterfall_nv = tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        year = 2000L,
        litterfall_c_mgc_ha_yr = 2
      ),
      natural_cover = tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        year = 2000L,
        natural_stand_frac = Inf
      )
    ),
    2000L,
    NULL
  )
  testthat::expect_true(is.na(al_inf$litterfall_c_mgc_ha_yr))

  # .gn_grassland_net: 0 * Inf on zero-weight stand must not NaN active stand
  gn_inf <- whep:::.gn_grassland_net(
    tibble::tribble(
      ~lon, ~lat, ~year, ~npft, ~name_pft,            ~value,
      0.25, 0.25, 2000L, 25L,   "rainfed grassland",   400,
      0.25, 0.25, 2000L, 41L,   "irrigated grassland", Inf
    ),
    tibble::tribble(
      ~lon, ~lat, ~year, ~npft, ~name_pft,          ~value,
      0.25, 0.25, 2000L, 14L,   "rainfed grassland", 100
    ),
    tibble::tribble(
      ~lon, ~lat, ~year, ~name_pft,            ~stand_frac,
      0.25, 0.25, 2000L, "rainfed grassland",   0.5,
      0.25, 0.25, 2000L, "irrigated grassland", 0
    )
  )
  testthat::expect_equal(gn_inf$npp_c_mgc_ha_yr, 4.0)
  testthat::expect_equal(gn_inf$net_c_mgc_ha_yr, 3.0)

  # .gn_finalise: 0-area Inf cell must not poison nonzero-area cell
  x_0inf <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input, ~method_excreta_area, ~method_grazed_area,
    0.25, 0.25, "ESP-1800-2025", 2000L, "grassland", 4.0,                0.20,               "m",             "luh2_grassland",     "luh2_grassland",
    0.75, 0.25, "ESP-1800-2025", 2000L, "grassland", Inf,                0.30,               "m",             "luh2_grassland",     "luh2_grassland"
  )
  lu_0inf <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~area_ha,
    0.25, 0.25, "ESP-1800-2025", 2000L, "grassland", 100,
    0.75, 0.25, "ESP-1800-2025", 2000L, "grassland", 0
  )
  f_ar <- whep:::.gn_finalise(x_0inf, "polity", lu_0inf, "area")
  f_cm <- whep:::.gn_finalise(x_0inf, "polity", lu_0inf, "c_mass")
  testthat::expect_equal(f_ar$c_input_mgc_ha_yr, 4.0)
  testthat::expect_equal(f_ar$humified_fraction, 0.20)
  testthat::expect_equal(f_cm$c_input_mgc_ha_yr, 4.0)
  testthat::expect_equal(f_cm$humified_fraction, 0.20)

  # .gn_grassland_input and .gn_finalise_hf avoid Inf/Inf = NaN
  d_inf <- .gn_audit_fixture()
  d_inf$net_c <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    land_use = "grassland",
    npp_c_mgc_ha_yr = Inf,
    net_c_mgc_ha_yr = Inf
  )
  d_inf$excreta <- NULL
  d_inf$livestock_intake <- NULL
  gr_inf <- whep:::.gn_grassland_input(d_inf, method_grazing = "lpjml")
  weed_hf <- whep::residue_humification$humified_fraction[
    whep::residue_humification$input_type == "weed"
  ]
  testthat::expect_false(is.nan(gr_inf$humified_fraction))
  testthat::expect_equal(gr_inf$humified_fraction, weed_hf)

  f_cinf <- whep:::.gn_finalise(
    x_0inf[2L, ],
    "polity",
    dplyr::mutate(lu_0inf[2L, ], area_ha = 100),
    "c_mass"
  )
  testthat::expect_false(is.nan(f_cinf$humified_fraction))
  testthat::expect_equal(f_cinf$humified_fraction, 0.30)

  # Mass conservation assertions refuse NA / NaN densities
  charged <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000L,
    grass_area_ha = 400
  )
  testthat::expect_error(
    whep:::.gn_check_grazed_mass(
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        year = 2000L,
        grazed_c_mgc_ha_yr = NA_real_
      ),
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        year = 2000L,
        grazed_c_mg = 400
      ),
      charged,
      "charged_grassland"
    ),
    "whole grazed carbon"
  )
  testthat::expect_error(
    whep:::.gn_check_excreta_mass(
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        year = 2000L,
        excreta_c_mgc_ha_yr = NA_real_
      ),
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        year = 2000L,
        excreta_c_mg = 400
      ),
      charged,
      "charged_grassland"
    ),
    "whole grazing excreta carbon"
  )
})

testthat::test_that("input validation, 0-row stand_frac schema, overflow, and warning polish hold", {
  # Invalid data argument aborts immediately (never reaches default readers)
  testthat::expect_error(
    testthat::with_mocked_bindings(
      whep::build_grass_natural_carbon_inputs(data = NULL),
      .sci_read_country_grid = function(...) stop("unexpected_reader_call")
    ),
    "list"
  )
  testthat::expect_error(
    testthat::with_mocked_bindings(
      whep::build_grass_natural_carbon_inputs(data = tibble::tibble(x = 1)),
      .sci_read_country_grid = function(...) stop("unexpected_reader_call")
    ),
    "list"
  )

  # .gn_natural_bands_present handles NA name_pft and missing npft without crash
  npp_na_nm <- tibble::tibble(
    npft = c(1L, 2L),
    name_pft = c("tropical broadleaved evergreen tree", NA_character_)
  )
  testthat::expect_no_error(whep:::.gn_natural_bands_present(npp_na_nm))
  npp_no_npft <- tibble::tibble(
    name_pft = c("temperate liana", "rainfed grassland")
  )
  testthat::expect_identical(
    whep:::.gn_natural_bands_present(npp_no_npft),
    "temperate liana"
  )

  # .gn_humified handles NA in input_type and validates required columns cleanly
  rh_na <- dplyr::bind_rows(
    whep::residue_humification,
    tibble::tibble(input_type = NA_character_, humified_fraction = 0.5)
  )
  testthat::expect_equal(
    whep:::.gn_humified(rh_na, "woody_residue"),
    whep::residue_humification$humified_fraction[
      whep::residue_humification$input_type == "woody_residue"
    ]
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.gn_humified(tibble::tibble(x = 1), "woody_residue"),
      "input_type"
    )
  )

  # .gn_check_whep_grazing validates data$excreta required columns
  d_bad_ex <- .gn_audit_fixture()
  d_bad_ex$excreta <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    land_use = "Grassland"
  )
  testthat::expect_error(
    whep::build_grass_natural_carbon_inputs(data = d_bad_ex),
    "data\\$excreta.*applied_c"
  )

  # Missing litterfall_c_mgc_ha_yr aborts without spurious woody_share warning
  d_no_lit <- .gn_audit_fixture()
  d_no_lit$net_c <- dplyr::select(
    d_no_lit$net_c,
    -"litterfall_c_mgc_ha_yr",
    -"woody_share"
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::build_grass_natural_carbon_inputs(
        data = d_no_lit,
        method_natural_c = "litterfall"
      ),
      "litterfall_c_mgc_ha_yr"
    )
  )

  # .gn_finalise rejects invalid resolution via rlang::arg_match
  d_ok <- .gn_audit_fixture()
  g_ok <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    data = d_ok
  )
  testthat::expect_error(
    whep:::.gn_finalise(g_ok, "bogus", d_ok$land_use),
    class = "rlang_error"
  )

  # Integer area_ha exceeding 2^31-1 sums in double precision with 0 warnings
  d_big <- .gn_audit_fixture()
  d_big$land_use$area_ha <- rep(1500000000L, nrow(d_big$land_use))
  testthat::expect_silent(
    out_big <- whep::build_grass_natural_carbon_inputs(
      resolution = "polity",
      data = d_big
    )
  )
  testthat::expect_true(all(is.finite(out_big$c_input_mgc_ha_yr)))

  # .gn_warn_unused_whep_grazing prefixes both names with data$
  w_unused <- testthat::capture_warnings(
    whep:::.gn_warn_unused_whep_grazing(d_ok)
  )
  testthat::expect_true(any(grepl("data\\$excreta", w_unused)))
  testthat::expect_true(any(grepl("data\\$livestock_intake", w_unused)))
})

testthat::test_that(".gn_read_stand_frac returns typed 5-col 0-row schema and zero DT attr leaks", {
  testthat::skip_if_not_installed("ncdf4")
  tmp <- tempfile("lpjml_sf_")
  dir.create(tmp)
  file.create(file.path(tmp, "cftfrac.nc"))
  withr::defer(unlink(tmp, recursive = TRUE))

  expected_cols <- c("lon", "lat", "year", "name_pft", "stand_frac")

  # 0 matching years
  empty_yr <- testthat::with_mocked_bindings(
    testthat::with_mocked_bindings(
      whep:::.gn_read_stand_frac(run_dir = tmp, years = 1800L),
      nc_open = function(...) list(fake = TRUE),
      nc_close = function(...) NULL,
      .package = "ncdf4"
    ),
    .lpjml_resolve_first_year = function(...) 1901L,
    .lpjml_npp_keep_years = function(...) integer(0L),
    .package = "whep"
  )
  testthat::expect_identical(nrow(empty_yr), 0L)
  testthat::expect_identical(names(empty_yr), expected_cols)
  testthat::expect_false(".internal.selfref" %in% names(attributes(empty_yr)))

  # 0 grassland bands
  empty_band <- testthat::with_mocked_bindings(
    testthat::with_mocked_bindings(
      whep:::.gn_read_stand_frac(run_dir = tmp, years = 1901L),
      nc_open = function(...) list(fake = TRUE),
      nc_close = function(...) NULL,
      ncvar_get = function(nc, varid, ...) {
        if (varid == "lon") {
          return(c(0.25, 0.75))
        }
        if (varid == "lat") {
          return(0.25)
        }
        if (varid == "NamePFT") {
          return("rainfed wheat")
        }
        array(c(0.3, 0.4), dim = c(2, 1))
      },
      .package = "ncdf4"
    ),
    .lpjml_resolve_first_year = function(...) 1901L,
    .lpjml_npp_keep_years = function(...) 1L,
    .package = "whep"
  )
  testthat::expect_identical(nrow(empty_band), 0L)
  testthat::expect_identical(names(empty_band), expected_cols)
  testthat::expect_false(".internal.selfref" %in% names(attributes(empty_band)))

  # Non-empty slice leaks no .internal.selfref
  non_empty <- testthat::with_mocked_bindings(
    testthat::with_mocked_bindings(
      whep:::.gn_read_stand_frac(run_dir = tmp, years = 1901L),
      nc_open = function(...) list(fake = TRUE),
      nc_close = function(...) NULL,
      ncvar_get = function(nc, varid, ...) {
        if (varid == "lon") {
          return(c(0.25, 0.75))
        }
        if (varid == "lat") {
          return(0.25)
        }
        if (varid == "NamePFT") {
          return("rainfed grassland")
        }
        array(c(0.3, 0.4), dim = c(2, 1))
      },
      .package = "ncdf4"
    ),
    .lpjml_resolve_first_year = function(...) 1901L,
    .lpjml_npp_keep_years = function(...) 1L,
    .package = "whep"
  )
  testthat::expect_identical(nrow(non_empty), 2L)
  testthat::expect_identical(names(non_empty), expected_cols)
  testthat::expect_false(".internal.selfref" %in% names(attributes(non_empty)))
})

testthat::test_that("offline invariants: 0-row schemas, mass conservation, bounds, and int/dbl year parity", {
  d <- .gn_audit_fixture()

  # 0-row net_c and 0-row country_grid return typed 0-row tibbles
  d0_net <- d
  d0_net$net_c <- d$net_c[0L, ]
  for (res in c("grid", "polity")) {
    out0 <- whep::build_grass_natural_carbon_inputs(
      resolution = res,
      data = d0_net
    )
    testthat::expect_s3_class(out0, "tbl_df")
    testthat::expect_identical(nrow(out0), 0L)
    testthat::expect_true(all(
      c(
        "polity_code",
        "year",
        "land_use",
        "c_input_mgc_ha_yr",
        "humified_fraction",
        "method_c_input",
        "method_excreta_area",
        "method_grazed_area",
        "method_humified_weighting"
      ) %in%
        names(out0)
    ))
  }

  # Grid -> polity mass conservation and bounds invariants
  grid_out <- whep::build_grass_natural_carbon_inputs(
    resolution = "grid",
    humified_weighting = "c_mass",
    data = d
  )
  pol_out <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    humified_weighting = "c_mass",
    data = d
  )
  hf_min <- min(whep::residue_humification$humified_fraction)
  hf_max <- max(whep::residue_humification$humified_fraction)
  testthat::expect_true(all(grid_out$c_input_mgc_ha_yr >= 0))
  testthat::expect_true(all(
    grid_out$humified_fraction >= hf_min - 1e-12 &
      grid_out$humified_fraction <= hf_max + 1e-12
  ))
  grid_mass <- grid_out |>
    dplyr::inner_join(
      d$land_use,
      by = c("lon", "lat", "polity_code", "year", "land_use")
    ) |>
    dplyr::summarise(
      area = sum(.data$area_ha),
      c_mass = sum(.data$c_input_mgc_ha_yr * .data$area_ha),
      hc_mass = sum(
        .data$c_input_mgc_ha_yr * .data$humified_fraction * .data$area_ha
      ),
      .by = c("polity_code", "year", "land_use")
    )
  pol_mass <- pol_out |>
    dplyr::inner_join(grid_mass, by = c("polity_code", "year", "land_use"))
  testthat::expect_equal(
    pol_mass$c_input_mgc_ha_yr * pol_mass$area,
    pol_mass$c_mass,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pol_mass$c_input_mgc_ha_yr * pol_mass$humified_fraction * pol_mass$area,
    pol_mass$hc_mass,
    tolerance = 1e-12
  )

  # Double vs integer year parity
  d_dbl <- d
  d_dbl$land_use$year <- as.numeric(d_dbl$land_use$year)
  pol_dbl <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    humified_weighting = "c_mass",
    data = d_dbl
  )
  testthat::expect_identical(pol_dbl, pol_out)
})

testthat::test_that("luh2_all_grassland with charged_grassland grazing conserves both fluxes (whep#2176)", {
  d <- .gn_partial_cover_grazed()
  msgs <- character()
  out <- withCallingHandlers(
    .gn_build_npp(
      resolution = "grid",
      data = d,
      method_grazing = "whep",
      excreta_area_basis = "luh2_all_grassland",
      grazed_area_basis = "charged_grassland"
    ),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  # Grazing report fires for the 600 ha uncovered LUH2 grassland; neither a
  # spurious over-production warning on the zero-NPP cell nor an excreta-loss
  # warning fires.
  testthat::expect_true(any(grepl(
    "removes their .* of grazed carbon from the covered hectares instead",
    msgs
  )))
  testthat::expect_false(any(grepl("exceeds grassland production", msgs)))
  testthat::expect_false(any(grepl("grazing excreta carbon", msgs)))

  grass <- out |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::inner_join(
      d$land_use,
      by = c("lon", "lat", "polity_code", "year", "land_use")
    ) |>
    dplyr::arrange(.data$lon)
  testthat::expect_identical(nrow(grass), 3L)
  # Cell A (0.25, 100 ha): plant_c = 2 - 450/400 = 0.875, excreta = 1.0 -> 1.875
  # Cell B (0.75, 300 ha): plant_c = 4 - 450/400 = 2.875, excreta = 1.0 -> 3.875
  # Cell C (1.25, 600 ha): plant_c = 0, excreta = 1.0 -> 1.0
  testthat::expect_equal(
    grass$c_input_mgc_ha_yr,
    c(1.875, 3.875, 1.0),
    tolerance = 1e-12
  )
  # Total grassland carbon mass = 1400 NPP - 450 grazed + 1000 excreta = 1950 MgC
  testthat::expect_equal(
    sum(grass$c_input_mgc_ha_yr * grass$area_ha),
    1950,
    tolerance = 1e-12
  )
  # Excreta mass conserved on all 1000 ha (measured against a zero-excreta
  # baseline with identical grazing); grazed removal conserved on 400 ha.
  base_no_excreta <- suppressWarnings(.gn_build_npp(
    resolution = "grid",
    data = utils::modifyList(
      d,
      list(excreta = dplyr::mutate(d$excreta, applied_c = 0))
    ),
    method_grazing = "whep",
    excreta_area_basis = "luh2_all_grassland",
    grazed_area_basis = "charged_grassland"
  )) |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::select(
      "lon",
      "lat",
      "polity_code",
      "year",
      no_excreta = "c_input_mgc_ha_yr"
    )
  added_excreta_mg <- grass |>
    dplyr::inner_join(
      base_no_excreta,
      by = c("lon", "lat", "polity_code", "year")
    ) |>
    dplyr::summarise(
      mass = sum((.data$c_input_mgc_ha_yr - .data$no_excreta) * .data$area_ha)
    ) |>
    dplyr::pull("mass")
  testthat::expect_equal(added_excreta_mg, 1000, tolerance = 1e-12)
  base_ungrazed <- .gn_build_npp(
    resolution = "grid",
    data = utils::modifyList(
      d,
      list(livestock_intake = .gn_intake_fixture(grass_dm_t = 0))
    ),
    method_grazing = "whep",
    excreta_area_basis = "luh2_all_grassland",
    grazed_area_basis = "charged_grassland"
  ) |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::select(
      "lon",
      "lat",
      "polity_code",
      "year",
      ungrazed = "c_input_mgc_ha_yr"
    )
  removed_mg <- grass |>
    dplyr::inner_join(
      base_ungrazed,
      by = c("lon", "lat", "polity_code", "year")
    ) |>
    dplyr::summarise(
      mass = sum((.data$ungrazed - .data$c_input_mgc_ha_yr) * .data$area_ha)
    ) |>
    dplyr::pull("mass")
  testthat::expect_equal(removed_mg, 450, tolerance = 1e-12)

  # Humified carbon mass equals 950 MgC plant (weed) + 1000 MgC excreta.
  hf_plant <- whep::residue_humification$humified_fraction[
    whep::residue_humification$input_type == "weed"
  ]
  hf_excreta <- whep::residue_humification$humified_fraction[
    whep::residue_humification$input_type == "excreta"
  ]
  testthat::expect_equal(
    sum(grass$c_input_mgc_ha_yr * grass$humified_fraction * grass$area_ha),
    950 * hf_plant + 1000 * hf_excreta,
    tolerance = 1e-12
  )

  # Polity resolution with c_mass weighting conserves total and humified C.
  pol <- suppressWarnings(.gn_build_npp(
    resolution = "polity",
    data = d,
    method_grazing = "whep",
    excreta_area_basis = "luh2_all_grassland",
    grazed_area_basis = "charged_grassland",
    humified_weighting = "c_mass"
  )) |>
    dplyr::filter(.data$land_use == "grassland")
  testthat::expect_equal(pol$c_input_mgc_ha_yr, 1.95, tolerance = 1e-12)
  testthat::expect_equal(
    pol$humified_fraction,
    (950 * hf_plant + 1000 * hf_excreta) / 1950,
    tolerance = 1e-12
  )
})

testthat::test_that("luh2_all_grassland with default grazed basis keeps densities and avoids false over-prod warning", {
  d <- .gn_partial_cover_grazed()
  msgs <- character()
  out <- withCallingHandlers(
    .gn_build_npp(
      resolution = "grid",
      data = d,
      method_grazing = "whep",
      excreta_area_basis = "luh2_all_grassland",
      grazed_area_basis = "luh2_grassland"
    ),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_true(any(grepl(
    "of the grazed carbon is removed from nothing",
    msgs
  )))
  testthat::expect_false(any(grepl("exceeds grassland production", msgs)))

  grass <- out |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(
    grass$c_input_mgc_ha_yr,
    c(2.55, 4.55, 1.0),
    tolerance = 1e-12
  )
})

testthat::test_that("luh2_all_grassland with charged_grassland handles zero-stand polities and standless layers", {
  d <- .gn_partial_cover_grazed()
  # Add an island polity with 200 ha LUH2 grassland, 50 MgC excreta, 0 stands.
  d$country_grid <- dplyr::bind_rows(
    d$country_grid,
    tibble::tibble(
      lon = 5.25,
      lat = 5.25,
      polity_code = "MLT-1964-2025",
      cell_area_frac = 1
    )
  )
  d$land_use <- dplyr::bind_rows(
    d$land_use,
    tibble::tibble(
      lon = 5.25,
      lat = 5.25,
      polity_code = "MLT-1964-2025",
      year = 2000L,
      land_use = "grassland",
      area_ha = 200
    )
  )
  d$excreta <- dplyr::bind_rows(
    d$excreta,
    tibble::tibble(
      year = 2000L,
      territory = "MLT-1964-2025",
      sub_territory = NA_character_,
      land_use = "Grassland",
      crop = NA_character_,
      applied_c = 50
    )
  )
  d$livestock_intake <- dplyr::bind_rows(
    d$livestock_intake,
    tibble::tibble(
      year = 2000L,
      territory = "MLT-1964-2025",
      feed_quality = "grass",
      intake_dm_t = 40
    )
  )
  out <- suppressWarnings(.gn_build_npp(
    resolution = "grid",
    data = d,
    method_grazing = "whep",
    excreta_area_basis = "luh2_all_grassland",
    grazed_area_basis = "charged_grassland"
  ))
  mlt <- dplyr::filter(
    out,
    .data$land_use == "grassland",
    .data$polity_code == "MLT-1964-2025"
  )
  testthat::expect_identical(nrow(mlt), 1L)
  testthat::expect_equal(mlt$c_input_mgc_ha_yr, 0.25, tolerance = 1e-12)

  arm <- dplyr::filter(
    out,
    .data$land_use == "grassland",
    .data$polity_code == "ARM-1991-2025"
  ) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(
    arm$c_input_mgc_ha_yr,
    c(1.875, 3.875, 1.0),
    tolerance = 1e-12
  )

  # Standless layer (0 LPJmL grassland rows) with excreta still extends cleanly.
  d_no_stands <- .gn_partial_cover_grazed()
  d_no_stands$net_c <- dplyr::filter(
    d_no_stands$net_c,
    .data$land_use == "natural"
  )
  out_no_stands <- suppressWarnings(.gn_build_npp(
    resolution = "grid",
    data = d_no_stands,
    method_grazing = "whep",
    excreta_area_basis = "luh2_all_grassland",
    grazed_area_basis = "charged_grassland"
  ))
  gr_ns <- dplyr::filter(out_no_stands, .data$land_use == "grassland")
  testthat::expect_identical(nrow(gr_ns), 3L)
  testthat::expect_equal(
    gr_ns$c_input_mgc_ha_yr,
    rep(1.0, 3L),
    tolerance = 1e-12
  )

  # Real over-production on a stand cell still warns, counting only stand cells
  # (2 stand cell-years, not the 3rd uncovered LUH2 cell).
  d_heavy <- .gn_partial_cover_grazed()
  d_heavy$livestock_intake <- .gn_intake_fixture(grass_dm_t = 2500)
  heavy_msgs <- character()
  out_heavy <- withCallingHandlers(
    .gn_build_npp(
      resolution = "grid",
      data = d_heavy,
      method_grazing = "whep",
      excreta_area_basis = "luh2_all_grassland",
      grazed_area_basis = "charged_grassland"
    ),
    warning = function(w) {
      heavy_msgs <<- c(heavy_msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_true(any(grepl(
    "exceeds grassland production on\\s+1 of 2 cell-years",
    heavy_msgs
  )))
  gr_heavy <- out_heavy |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::arrange(.data$lon)
  # 2500 * 0.45 = 1125 MgC over 400 ha = 2.8125 MgC/ha:
  # Cell A (npp 2): plant 0 + excreta 1 = 1.0
  # Cell B (npp 4): plant 1.1875 + excreta 1 = 2.1875
  # Cell C (uncovered): plant 0 + excreta 1 = 1.0
  testthat::expect_equal(
    gr_heavy$c_input_mgc_ha_yr,
    c(1.0, 2.1875, 1.0),
    tolerance = 1e-12
  )
})
