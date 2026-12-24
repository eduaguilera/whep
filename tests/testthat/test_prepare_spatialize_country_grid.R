# Tests for the Natural Earth -> area_code resolution shared by
# `prepare_country_grid()` and `build_cell_polity_fraction()` in
# inst/scripts/prepare_spatialize_all.R (whep#1297). Both live at script scope,
# so the script is sourced first, as the other prepare_spatialize tests do.
#
# Natural Earth gives some territories a code that is not an ISO3 code and
# that `regions.csv` therefore cannot match -- Somaliland is `SOL`. An
# unmatched feature contributes no cell to either grid, so its land vanished
# from every gridded build: 55 cells and 10.5 Mha of IMAGE 2010 agricultural
# land in northern Somalia alone.

.source_prepare_spatialize()

# A toy Natural Earth layer in the shapefile's own attribute layout: Somalia,
# Somaliland (no ISO3, `SOL`) and Kosovo (no ISO3, `KOS`, which has no
# reporting area at all, whep#933).
.cg_write_toy_natural_earth <- function(dir) {
  wkt <- c(
    "POLYGON ((44 7, 46 7, 46 9, 44 9, 44 7))",
    "POLYGON ((44 9, 46 9, 46 10, 44 10, 44 9))",
    "POLYGON ((20 42, 21 42, 21 43, 20 43, 20 42))"
  )
  countries <- terra::vect(wkt, crs = "EPSG:4326")
  countries$ADMIN <- c("Somalia", "Somaliland", "Kosovo")
  countries$ISO_A3 <- c("SOM", "-99", "-99")
  countries$ISO_A3_EH <- c("SOM", "-99", "-99")
  countries$ADM0_A3 <- c("SOM", "SOL", "KOS")
  shp_dir <- file.path(dir, "NaturalEarth", "Countries_shape")
  dir.create(shp_dir, recursive = TRUE)
  terra::writeVector(
    countries,
    file.path(shp_dir, "ne_10m_admin_0_countries.shp"),
    filetype = "ESRI Shapefile"
  )
  invisible(dir)
}

# terra writes its integer NoData as -2147483648, which the producers coerce to
# NA on purpose (#381), so every toy build warns about that coercion. Muffle
# only that warning; anything else still surfaces.
.cg_quietly <- function(expr) {
  withCallingHandlers(
    suppressMessages(expr),
    warning = function(w) {
      if (grepl("coercion to integer range", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

.cg_somaliland_cells <- function(grid) {
  dplyr::filter(grid, .data$lat > 9, .data$lon > 44, .data$lon < 46)
}


test_that("Somaliland cells are on the country grid as Somalia", {
  .need_spatialize_helper("prepare_country_grid")
  testthat::skip_if_not_installed("terra")
  dir <- .cg_write_toy_natural_earth(withr::local_tempdir())

  grid <- .cg_quietly(prepare_country_grid(dir, 0.5))

  # 4 x 2 half-degree cells north of 9 N.
  somaliland <- .cg_somaliland_cells(grid)
  expect_equal(nrow(somaliland), 8L)
  expect_true(all(somaliland$area_code == 201L))
  expect_false(any(grid$lon > 20 & grid$lon < 21))
})


test_that("the cell x polity crosswalk keeps Somaliland and names Kosovo", {
  .need_spatialize_helper("build_cell_polity_fraction")
  testthat::skip_if_not_installed("terra")
  dir <- .cg_write_toy_natural_earth(withr::local_tempdir())
  grid <- .cg_quietly(prepare_country_grid(dir, 0.5))

  warnings <- testthat::capture_warnings(
    fraction <- .cg_quietly(
      build_cell_polity_fraction(dir, grid, 0.5, subcells = 2L)
    )
  )
  # Kosovo has no reporting area (whep#933) and must still be named; Somaliland
  # must no longer be.
  expect_true(any(grepl("KOS", warnings)))
  expect_false(any(grepl("SOL", warnings)))

  somaliland <- .cg_somaliland_cells(fraction)
  expect_equal(nrow(somaliland), 8L)
  expect_true(all(somaliland$area_code == 201L))
  expect_true(all(somaliland$polity_frac == 1))
  # Somalia's 16 cells plus Somaliland's 8, each summing to 1.
  sums <- dplyr::summarise(fraction, s = sum(polity_frac), .by = c(lon, lat))
  expect_equal(nrow(sums), 24L)
  expect_true(all(abs(sums$s - 1) < 1e-12))
})


test_that("the iso3c cascade prefers ISO_A3, then ISO_A3_EH, then ADM0_A3", {
  .need_spatialize_helper(".natural_earth_iso3c")
  countries <- data.frame(
    ISO_A3 = c("SOM", "-99", "-99", "-99"),
    ISO_A3_EH = c("SOM", "NOR", "-99", "-99"),
    ADM0_A3 = c("SOM", "NOR", "SOL", "KOS")
  )
  expect_identical(
    .natural_earth_iso3c(countries),
    c("SOM", "NOR", "SOM", "KOS")
  )
})


test_that("every Natural Earth alias lands on a regions.csv reporting area", {
  .need_spatialize_helper(".natural_earth_iso3c_aliases")
  aliases <- .natural_earth_iso3c_aliases()
  lookup <- .spatialize_area_lookup()

  # The alias is only needed where regions.csv cannot match the raw code, and
  # it is only usable where it can match the target.
  expect_false(any(aliases$ne_iso3c %in% lookup$iso3c))
  expect_true(all(aliases$iso3c %in% lookup$iso3c))
  expect_false(anyDuplicated(aliases$ne_iso3c) > 0)
})


# The table is copied out of the polity registry, not chosen: each target is
# the present-day national polity whose `whep::polities` geometry holds the
# feature. Re-asserting it here means a registry change that moves one of them
# fails a test instead of leaving two crosswalks that disagree.
test_that("each alias agrees with the polity registry's geometry", {
  .need_spatialize_helper(".natural_earth_iso3c_aliases")
  testthat::skip_if_not_installed("sf")
  # One interior point per aliased Natural Earth feature.
  points <- tibble::tribble(
    ~ne_iso3c,    ~lon,    ~lat,
        "SOL",  44.060,   9.560,
        "CYN",  33.600,  35.250,
        "CNM",  33.963,  35.059,
        "ESB",  33.760,  35.026,
        "ALA",  20.100,  60.200,
        "KAS",  77.271,  35.418,
        "BRT",  33.701,  21.852,
        "SPI", -73.315, -49.519
  )
  expect_setequal(points$ne_iso3c, .natural_earth_iso3c_aliases()$ne_iso3c)

  old <- sf::sf_use_s2(FALSE)
  withr::defer(suppressMessages(sf::sf_use_s2(old)))
  registry <- whep::polities
  registry <- registry[
    registry$start_year <= 2020 &
      registry$end_year >= 2020 &
      registry$polity_type == "national",
    "iso3_code"
  ]
  located <- sf::st_as_sf(points, coords = c("lon", "lat"), crs = 4326) |>
    sf::st_join(registry) |>
    suppressMessages() |>
    sf::st_drop_geometry() |>
    dplyr::distinct(.data$ne_iso3c, .data$iso3_code)

  expected <- dplyr::select(.natural_earth_iso3c_aliases(), "ne_iso3c", "iso3c")
  expect_equal(
    dplyr::arrange(located, .data$ne_iso3c),
    dplyr::arrange(
      dplyr::rename(expected, iso3_code = "iso3c"),
      .data$ne_iso3c
    ),
    ignore_attr = TRUE
  )
})


# Offline Natural Earth fixture covering the three small-polity cases from
# whep#695:
# - SOM (201): 1x1-degree block with 4 cells on prepare_country_grid();
# - SGP (200): corner inside SOM's cell (44.25, 7.25) whose centroid is SOM;
# - MLT (134): off-centroid island in (14.25, 35.75), dropped by centroid grid
#   yet hit by 0.25-degree subcells (subcells = 2L);
# - NRU (148): micro-island in (166.75, -0.75) that misses every 0.25-degree
#   subcell centre too.
.cg_write_toy_small_polities <- function(dir) {
  wkt <- c(
    "POLYGON ((44 7, 45 7, 45 8, 44 8, 44 7))",
    "POLYGON ((44.00 7.00, 44.20 7.00, 44.20 7.20, 44.00 7.20, 44.00 7.00))",
    "POLYGON ((14.02 35.52, 14.22 35.52, 14.22 35.72, 14.02 35.72, 14.02 35.52))",
    "POLYGON ((166.51 -0.99, 166.52 -0.99, 166.52 -0.98, 166.51 -0.98, 166.51 -0.99))"
  )
  countries <- terra::vect(wkt, crs = "EPSG:4326")
  countries$ADMIN <- c("Somalia", "Singapore", "Malta", "Nauru")
  countries$ISO_A3 <- c("SOM", "SGP", "MLT", "NRU")
  countries$ISO_A3_EH <- countries$ISO_A3
  countries$ADM0_A3 <- countries$ISO_A3
  shp_dir <- file.path(dir, "NaturalEarth", "Countries_shape")
  dir.create(shp_dir, recursive = TRUE)
  terra::writeVector(
    countries,
    file.path(shp_dir, "ne_10m_admin_0_countries.shp"),
    filetype = "ESRI Shapefile"
  )
  invisible(dir)
}


test_that("build_cell_polity_fraction diagnoses grid-mask and subcell drops", {
  .need_spatialize_helper("prepare_country_grid")
  .need_spatialize_helper("build_cell_polity_fraction")
  testthat::skip_if_not_installed("terra")
  dir <- .cg_write_toy_small_polities(withr::local_tempdir())
  grid <- .cg_quietly(prepare_country_grid(dir, 0.5))

  # Centroid grid keeps SOM (201) only; add one ocean sliver cell to test
  # grid-cell subcell miss accounting as well.
  expect_identical(sort(unique(grid$area_code)), 201L)
  grid_plus_sliver <- dplyr::bind_rows(
    grid,
    tibble::tibble(lon = 0.25, lat = 0.25, area_code = 201L)
  )

  warn_classes <- character()
  res <- withCallingHandlers(
    .cg_quietly(
      build_cell_polity_fraction(
        dir,
        grid_plus_sliver,
        target_res = 0.5,
        subcells = 2L
      )
    ),
    warning = function(w) {
      warn_classes <<- c(warn_classes, class(w))
      invokeRestart("muffleWarning")
    }
  )

  # SGP (200) shares a simulated SOM cell so it survives restriction; MLT (134)
  # sits outside the simulated grid and is dropped with a classed warning; NRU
  # (148) misses every subcell centre with its own classed warning.
  expect_true("whep_polity_fraction_subcell_dropped" %in% warn_classes)
  expect_true("whep_polity_fraction_grid_dropped" %in% warn_classes)
  expect_setequal(unique(res$area_code), c(200L, 201L))
  expect_false(134L %in% res$area_code)
  expect_false(148L %in% res$area_code)

  shared <- dplyr::filter(res, .data$lon == 44.25, .data$lat == 7.25)
  expect_equal(shared$polity_frac[shared$area_code == 200L], 0.25)
  expect_equal(shared$polity_frac[shared$area_code == 201L], 0.75)

  sums <- dplyr::summarise(res, s = sum(polity_frac), .by = c(lon, lat))
  expect_equal(nrow(sums), 4L)
  expect_true(all(abs(sums$s - 1) < 1e-12))

  diag <- attr(res, "coverage_diagnostics")
  expect_true(is.list(diag))
  expect_true(isTRUE(diag$restrict_to_grid))
  expect_identical(diag$dropped_by_subcells, 148L)
  expect_identical(diag$dropped_by_grid_mask, 134L)
  expect_identical(diag$grid_cells_missing, 1L)
  expect_identical(diag$n_cells_before_grid, 5L)
  expect_identical(diag$n_cells_after_grid, 4L)
})


test_that("restrict_to_grid = FALSE rescues off-centroid islands without grid", {
  .need_spatialize_helper("build_cell_polity_fraction")
  testthat::skip_if_not_installed("terra")
  dir <- .cg_write_toy_small_polities(withr::local_tempdir())

  warn_classes <- character()
  res <- withCallingHandlers(
    .cg_quietly(
      build_cell_polity_fraction(
        dir,
        country_grid = NULL,
        target_res = 0.5,
        subcells = 2L,
        restrict_to_grid = FALSE
      )
    ),
    warning = function(w) {
      warn_classes <<- c(warn_classes, class(w))
      invokeRestart("muffleWarning")
    }
  )

  # MLT (134) is rescued on (14.25, 35.75) with polity_frac = 1; NRU (148)
  # still misses subcell centres and stays diagnosed.
  expect_true("whep_polity_fraction_subcell_dropped" %in% warn_classes)
  expect_false("whep_polity_fraction_grid_dropped" %in% warn_classes)
  expect_setequal(unique(res$area_code), c(134L, 200L, 201L))

  mlt <- dplyr::filter(res, .data$area_code == 134L)
  expect_equal(nrow(mlt), 1L)
  expect_equal(mlt$lon, 14.25)
  expect_equal(mlt$lat, 35.75)
  expect_equal(mlt$polity_frac, 1)

  sums <- dplyr::summarise(res, s = sum(polity_frac), .by = c(lon, lat))
  expect_equal(nrow(sums), 5L)
  expect_true(all(abs(sums$s - 1) < 1e-12))

  diag <- attr(res, "coverage_diagnostics")
  expect_false(isTRUE(diag$restrict_to_grid))
  expect_identical(diag$dropped_by_subcells, 148L)
  expect_identical(diag$dropped_by_grid_mask, integer(0))
  expect_identical(diag$grid_cells_missing, 0L)
})


test_that("build_cell_polity_fraction validates restrict_to_grid and grid", {
  .need_spatialize_helper("build_cell_polity_fraction")
  testthat::skip_if_not_installed("terra")
  dir <- .cg_write_toy_small_polities(withr::local_tempdir())

  expect_error(
    build_cell_polity_fraction(
      dir,
      country_grid = NULL,
      restrict_to_grid = TRUE
    ),
    class = "whep_polity_fraction_missing_grid"
  )
  expect_error(
    build_cell_polity_fraction(
      dir,
      country_grid = NULL,
      restrict_to_grid = NA
    ),
    class = "whep_polity_fraction_restrict_arg"
  )
})
