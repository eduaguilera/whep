# method_unspatialized = "fodder_pattern" (whep#1118): fodder carbon the crop
# pattern cannot place goes on the Monfreda (2008) forage layer instead of
# being spread uniformly over the polity's cropland. Hand-built fixtures, no
# pins, no WHEP_* path: the one real-raster reader test writes its own tiny
# GeoTIFFs to a temp directory.

# Polity 1, two cells. Crop 15 is on the crop pattern (30 ha in cell A, 10 ha
# in cell B); alfalfa (641) and crop 27 are not. The fodder layer puts alfalfa
# only in cell B, and also carries a crop-15 row it must NOT be allowed to use.
.fod_data <- function() {
  list(
    npp = tibble::tribble(
      ~area_code, ~item_prod_code, ~year,
      ~residue_c_t, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t,
      1L, "15", 2020L, 100, 60, 40, 10,
      1L, "27", 2020L, 50, 30, 10, 5,
      1L, "641", 2020L, 80, 40, 20, 0
    ),
    manure = tibble::tribble(
      ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~applied_c,
      2020L, "1", NA, "Cropland", "15", 20
    ),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~area_code, ~cell_area_frac,
      0.25, 0.25, 1L, 1,
      0.75, 0.25, 1L, 1
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
      0.25, 0.25, "15", 30,
      0.75, 0.25, "15", 10
    ),
    fodder_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
      0.75, 0.25, "641", 8,
      0.75, 0.25, "15", 50
    ),
    harvested_area = tibble::tribble(
      ~area_code, ~item_prod_code, ~year, ~faostat_area_ha,
      1L, "15", 2020L, 40,
      1L, "27", 2020L, 20,
      1L, "641", 2020L, 16
    ),
    residue_humification = whep::residue_humification
  )
}

# These tests place the crops on the static `crop_patterns` fixture; the
# spatialized weights are exercised at the end of the file.
.fod_static <- function(...) {
  whep::build_soil_carbon_inputs(
    ...,
    method_crop_weights = "static",
    method_manure_placement = "crop_area"
  )
}

# The fixtures here supply a national manure stream, which only the crop-area
# placement grids; the livestock placement needs a cell-keyed one and has its
# own tests in test_soil_carbon_manure_cells.R (whep#1307).
.sci_crop_area_build <- function(...) {
  whep::build_soil_carbon_inputs(..., method_manure_placement = "crop_area")
}

.fod_mass <- function(data) {
  sum(data$npp$residue_soil_c_t) +
    sum(data$npp$root_c_t) +
    sum(data$npp$weed_npp_c_t) +
    sum(data$manure$applied_c)
}

.fod_run <- function(method, data = .fod_data()) {
  suppressWarnings(suppressMessages(
    .fod_static(
      resolution = "grid",
      data = data,
      method_unspatialized = method
    )
  ))
}

.fod_cell_mass <- function(out, code) {
  out |>
    dplyr::filter(.data$item_prod_code == code) |>
    dplyr::mutate(c = .data$total_c_input_mgc_ha_yr * .data$crop_area_ha) |>
    dplyr::arrange(.data$lon) |>
    dplyr::pull("c")
}

testthat::test_that("fodder carbon goes on the fodder layer, not on cropland", {
  out <- .fod_run("fodder_pattern")
  # Alfalfa carries 40 + 20 = 60 Mg C, all of it in cell B, on its 16 ha.
  alfalfa <- dplyr::filter(out, .data$item_prod_code == "641")
  testthat::expect_equal(alfalfa$lon, 0.75)
  testthat::expect_equal(alfalfa$crop_area_ha, 16)
  testthat::expect_equal(.fod_cell_mass(out, "641"), 60)
  testthat::expect_true(all(out$method_unspatialized == "fodder_pattern"))
})

testthat::test_that("uniform reallocation is still selectable and differs", {
  out <- .fod_run("reallocate")
  # Uniform over cropland: 30/40 and 10/40 of the 60 Mg C.
  testthat::expect_equal(.fod_cell_mass(out, "641"), c(45, 15))
  testthat::expect_true(all(out$method_unspatialized == "reallocate"))
})

testthat::test_that("a non-fodder crop is still reallocated uniformly", {
  out <- .fod_run("fodder_pattern")
  # Crop 27 has no fodder row, so it falls back to the cropland rule:
  # 30 + 10 + 5 = 45 Mg C split 30/40 and 10/40.
  testthat::expect_equal(.fod_cell_mass(out, "27"), c(45 * 0.75, 45 * 0.25))
})

testthat::test_that("the fodder layer never overrides a crop-pattern crop", {
  out <- .fod_run("fodder_pattern")
  # Crop 15's own pattern (30/10) wins over the fodder layer's crop-15 row:
  # 60 + 40 + 10 + 20 = 130 Mg C split 3:1.
  testthat::expect_equal(.fod_cell_mass(out, "15"), c(97.5, 32.5))
})

testthat::test_that("fodder_pattern conserves every polity's carbon mass", {
  data <- .fod_data()
  for_method <- purrr::map_dbl(
    c("reallocate", "fodder_pattern"),
    \(m) {
      out <- .fod_run(m, data)
      sum(out$total_c_input_mgc_ha_yr * out$crop_area_ha)
    }
  )
  testthat::expect_equal(for_method, rep(.fod_mass(data), 2))
})

testthat::test_that("the carbon placed on the fodder layer is reported", {
  testthat::expect_message(
    suppressWarnings(.fod_static(
      resolution = "grid",
      data = .fod_data(),
      method_unspatialized = "fodder_pattern"
    )),
    "60 Mg C.*fodder layer"
  )
})

# The `spatialize-fodder-patterns` pin in miniature: the pooled harvest
# fraction of every fodder item, here only in cell B, plus the gridded-cropland
# pin it is combined with (40 ha of cropland in cell B, so 0.2 x 40 = 8 ha of
# fodder, the same layer `.fod_data()` hands in directly).
.fod_pin_fixture <- function() {
  list(
    fractions = tibble::tibble(
      lon = 0.75,
      lat = 0.25,
      item_prod_code = whep:::.fodder_earthstat_layers()$item_prod_code,
      harvest_fraction = 0.2
    ),
    cropland = tibble::tribble(
      ~lon, ~lat, ~year, ~cropland_ha,
      0.25, 0.25, 2019L, 120,
      0.25, 0.25, 2020L, 120,
      0.75, 0.25, 2019L, 30,
      0.75, 0.25, 2020L, 50
    )
  )
}

# Mock the pin reader with the fixture and record every alias it is asked for.
.fod_mock_pins <- function(env = parent.frame()) {
  pins <- .fod_pin_fixture()
  read <- new.env()
  read$aliases <- character()
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      read$aliases <- c(read$aliases, file_alias)
      switch(
        file_alias,
        "spatialize-fodder-patterns" = pins$fractions,
        "spatialize-gridded-cropland" = pins$cropland,
        cli::cli_abort("Unexpected pin {.val {file_alias}} in a test.")
      )
    },
    .package = "whep",
    .env = env
  )
  read
}

testthat::test_that("fodder_pattern is the default in both builders", {
  choices <- c("fodder_pattern", "reallocate", "drop")
  testthat::expect_equal(
    eval(formals(whep::build_soil_carbon_inputs)$method_unspatialized),
    choices
  )
  testthat::expect_equal(
    eval(formals(whep::build_carbon_inputs)$method_unspatialized),
    choices
  )
})

testthat::test_that("the default reads the fodder layer from the pin", {
  withr::local_envvar(WHEP_MONFREDA_DIR = "")
  read <- .fod_mock_pins()
  data <- .fod_data()
  data$fodder_patterns <- NULL
  out <- suppressWarnings(suppressMessages(
    .fod_static(resolution = "grid", data = data)
  ))
  testthat::expect_true(all(out$method_unspatialized == "fodder_pattern"))
  testthat::expect_setequal(
    read$aliases,
    c("spatialize-fodder-patterns", "spatialize-gridded-cropland")
  )
  # Same placement as the hand-supplied layer: all 60 Mg C of alfalfa in
  # cell B, on its 16 FAOSTAT ha.
  testthat::expect_equal(.fod_cell_mass(out, "641"), 60)
  alfalfa <- dplyr::filter(out, .data$item_prod_code == "641")
  testthat::expect_equal(alfalfa$lon, 0.75)
  testthat::expect_equal(alfalfa$crop_area_ha, 16)
})

testthat::test_that("the pin layer is harvest fraction x mean cropland", {
  withr::local_envvar(WHEP_MONFREDA_DIR = "")
  .fod_mock_pins()
  layer <- suppressMessages(whep:::.sci_read_fodder_patterns())
  testthat::expect_setequal(
    layer$item_prod_code,
    whep:::.fodder_earthstat_layers()$item_prod_code
  )
  # Mean cropland in cell B is (30 + 50) / 2 = 40 ha; 0.2 of it is fodder.
  testthat::expect_equal(unique(layer$crop_area_ha), 8)
  testthat::expect_equal(unique(layer$lon), 0.75)
})

testthat::test_that("WHEP_MONFREDA_DIR overrides the pin with the rasters", {
  dir <- withr::local_tempdir()
  withr::local_envvar(WHEP_MONFREDA_DIR = dir)
  read <- .fod_mock_pins()
  rebuilt <- dplyr::mutate(.fod_pin_fixture()$fractions, lon = 0.25)
  seen <- new.env()
  testthat::local_mocked_bindings(
    .sci_fodder_harvest_fraction = function(monfreda_dir, ...) {
      seen$dir <- monfreda_dir
      rebuilt
    },
    .package = "whep"
  )
  layer <- suppressMessages(whep:::.sci_read_fodder_patterns())
  testthat::expect_equal(seen$dir, dir)
  testthat::expect_false("spatialize-fodder-patterns" %in% read$aliases)
  # The rebuilt layer, not the pin's: cell A, 0.2 x 120 ha.
  testthat::expect_equal(unique(layer$lon), 0.25)
  testthat::expect_equal(unique(layer$crop_area_ha), 24)
})

testthat::test_that("a wrong WHEP_MONFREDA_DIR aborts, never falls back", {
  withr::local_envvar(WHEP_MONFREDA_DIR = withr::local_tempdir())
  read <- .fod_mock_pins()
  data <- .fod_data()
  data$fodder_patterns <- NULL
  testthat::expect_error(
    .fod_static(data = data),
    class = "whep_missing_monfreda"
  )
  testthat::expect_false("spatialize-fodder-patterns" %in% read$aliases)
})

testthat::test_that("rebuilding the layer without a raster path aborts", {
  testthat::expect_error(
    whep:::.sci_fodder_harvest_fraction(""),
    class = "whep_missing_monfreda"
  )
})

testthat::test_that("an empty or all-zero fodder layer is refused", {
  # The identity -- gridded carbon equals component carbon -- holds on an
  # all-zero layer, because the fodder crops then fall back to the uniform
  # rule; the guard has to fire anyway, or the rows would say
  # "fodder_pattern" while no carbon went on the layer.
  zeroed <- .fod_data()
  zeroed$fodder_patterns$crop_area_ha <- 0
  vacuous <- .fod_data()
  vacuous$fodder_patterns <- NULL
  kept <- suppressWarnings(.fod_static(
    resolution = "grid",
    data = vacuous,
    method_unspatialized = "reallocate"
  ))
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      sum(kept$total_c_input_mgc_ha_yr * kept$crop_area_ha),
      .fod_mass(vacuous)
    )),
    guard = .fod_run("fodder_pattern", zeroed)
  )
  empty <- .fod_data()
  empty$fodder_patterns <- empty$fodder_patterns[0, ]
  testthat::expect_error(
    .fod_run("fodder_pattern", empty),
    class = "whep_absent_input"
  )
})

testthat::test_that("the other methods never read the fodder layer", {
  withr::local_envvar(WHEP_MONFREDA_DIR = "")
  data <- .fod_data()
  data$fodder_patterns <- NULL
  out <- .fod_run("reallocate", data)
  testthat::expect_true(all(out$method_unspatialized == "reallocate"))
})

testthat::test_that("a Monfreda folder without forage layers is refused", {
  dir <- withr::local_tempdir()
  testthat::expect_error(
    whep:::.sci_monfreda_geotiff_dir(dir),
    class = "whep_missing_monfreda"
  )
})

testthat::test_that("the layer crosswalk is the 16 forage items, one to one", {
  layers <- whep:::.fodder_earthstat_layers()
  testthat::expect_equal(nrow(layers), 16L)
  testthat::expect_false(anyDuplicated(layers$earthstat_name) > 0)
  testthat::expect_false(anyDuplicated(layers$item_prod_code) > 0)
  names <- whep::items_prod_full$item_prod[
    match(
      layers$item_prod_code,
      as.character(whep::items_prod_full$item_prod_code)
    )
  ]
  testthat::expect_false(anyNA(names))
  testthat::expect_true(all(stringr::str_detect(
    names,
    stringr::regex("forage|fodder|grasses and legumes", ignore_case = TRUE)
  )))
  # Every layer is a raster the EarthStat archive actually ships.
  path <- system.file("extdata", "earthstat_mapping.csv", package = "whep")
  if (!nzchar(path)) {
    path <- testthat::test_path(
      "..",
      "..",
      "inst",
      "extdata",
      "earthstat_mapping.csv"
    )
  }
  shipped <- readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::filter(.data$in_raster_archive) |>
    dplyr::pull("earthstat_name")
  testthat::expect_true(all(layers$earthstat_name %in% shipped))
})

testthat::test_that("the raster reader pools the 16 forage layers per cell", {
  testthat::skip_if_not_installed("terra")
  root <- withr::local_tempdir()
  geotiff <- file.path(root, "GeoTiff")
  layers <- whep:::.fodder_earthstat_layers()
  # A 1 x 0.5 degree strip at 0.25 degrees: two 0.5-degree cells after the
  # 2 x 2 aggregation. Layer i is i/1000 in the west cell and 0 in the east.
  purrr::walk(seq_len(nrow(layers)), \(i) {
    name <- layers$earthstat_name[i]
    dir.create(file.path(geotiff, name), recursive = TRUE)
    r <- terra::rast(
      nrows = 2,
      ncols = 4,
      xmin = 0,
      xmax = 1,
      ymin = 0,
      ymax = 0.5,
      crs = "EPSG:4326"
    )
    terra::values(r) <- rep(c(i / 1000, i / 1000, 0, 0), 2)
    terra::writeRaster(
      r,
      file.path(geotiff, name, paste0(name, "_HarvestedAreaFraction.tif"))
    )
  })
  out <- whep:::.sci_fodder_harvest_fraction(root)
  # Only the west cell has signal; every fodder code gets the pooled sum.
  testthat::expect_setequal(out$item_prod_code, layers$item_prod_code)
  testthat::expect_equal(unique(out$lon), 0.25)
  testthat::expect_equal(
    unique(round(out$harvest_fraction, 10)),
    round(sum(seq_len(16)) / 1000, 10)
  )
})

testthat::test_that("the fodder layer also fills the spatialized weights", {
  # The engine layer carries crop 15 only (30 ha in cell A, 10 in cell B), as
  # the static fixture does, so alfalfa must still come from the fodder layer,
  # and the fodder layer's crop-15 row must still not override the engine.
  data <- .fod_data()
  data$crop_patterns <- NULL
  data$gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 0.25, 1L,         15L,             2020L, 20,          10,
    0.75, 0.25, 1L,         15L,             2020L, 10,          0
  )
  out <- suppressWarnings(suppressMessages(
    .sci_crop_area_build(resolution = "grid", data = data)
  ))
  testthat::expect_true(all(out$method_crop_weights == "spatialized"))
  testthat::expect_true(all(out$method_unspatialized == "fodder_pattern"))
  testthat::expect_equal(.fod_cell_mass(out, "641"), 60)
  crop15 <- .fod_cell_mass(out, "15")
  testthat::expect_equal(crop15[[1]] / sum(crop15), 0.75)
  total <- sum(out$total_c_input_mgc_ha_yr * out$crop_area_ha)
  testthat::expect_equal(total, .fod_mass(data))
  testthat::expect_message(
    suppressWarnings(.sci_crop_area_build(
      resolution = "grid",
      data = data
    )),
    "60 Mg C.*fodder layer"
  )
})

# ---- Policy 11: pure polity_code operation and parity (#1674) --------------

testthat::test_that("fodder weights, merge, and placed run on pure polity_code with parity", {
  d <- .fod_data()
  grid_leg <- d$country_grid
  grid_pol <- grid_leg |>
    dplyr::mutate(polity_code = "ARM-1991-2025") |>
    dplyr::select(-"area_code")

  w_leg <- whep:::.sci_grid_weights(grid_leg, d$crop_patterns)
  w_pol <- w_leg |>
    dplyr::mutate(polity_code = "ARM-1991-2025") |>
    dplyr::select(-"area_code")

  m_leg <- whep:::.sci_fodder_merge(w_leg, grid_leg, d$fodder_patterns)
  m_pol <- whep:::.sci_fodder_merge(w_pol, grid_pol, d$fodder_patterns)

  testthat::expect_false("area_code" %in% names(m_pol$weights))
  testthat::expect_false("area_code" %in% names(m_pol$added))
  testthat::expect_true("polity_code" %in% names(m_pol$weights))
  testthat::expect_identical(m_pol$added$polity_code, "ARM-1991-2025")
  testthat::expect_identical(
    m_pol$added$item_prod_code,
    m_leg$added$item_prod_code
  )
  testthat::expect_identical(
    dplyr::arrange(
      dplyr::select(m_pol$weights, -"polity_code"),
      .data$item_prod_code,
      .data$lon
    ),
    dplyr::arrange(
      dplyr::select(m_leg$weights, -"area_code"),
      .data$item_prod_code,
      .data$lon
    )
  )

  # .sci_fodder_placed() matches on native polity_code with exact mass parity.
  chunk_pol <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = c("15", "641"),
    c_mass_mg = c(100, 60)
  )
  p_pol <- whep:::.sci_fodder_placed(chunk_pol, m_pol$added)
  testthat::expect_false("area_code" %in% names(p_pol))
  testthat::expect_identical(p_pol$polity_code, "ARM-1991-2025")
  testthat::expect_identical(p_pol$item_prod_code, "641")
  testthat::expect_identical(p_pol$c_mass_mg, 60)

  # When crop weights already cover every fodder crop, added is empty with polity_code.
  full_pol <- whep:::.sci_fodder_merge(
    m_pol$weights,
    grid_pol,
    d$fodder_patterns
  )
  testthat::expect_identical(nrow(full_pol$added), 0L)
  testthat::expect_named(full_pol$added, c("polity_code", "item_prod_code"))
})

testthat::test_that(".sci_fodder_merge handles disjoint, partial, and empty fodder cleanly (#390)", {
  w <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~crop_area_ha, ~area_weight,
    -3.75, 40.25, "ESP-1800-2025", "15",            30,            1,
    -3.75, 40.25, "ESP-1800-2025", "636",           10,            1
  )
  f_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~crop_area_ha, ~area_weight,
    -3.75, 40.25, "ESP-1800-2025", "636",           10,            1,
    -3.75, 40.25, "ESP-1800-2025", "641",           15,            1
  )
  f_grid_r <- whep:::.mark_restricted_derived(f_grid)
  res_part <- whep:::.sci_fodder_merge(w, NULL, NULL, fodder_grid = f_grid_r)
  testthat::expect_identical(res_part$added$item_prod_code, "641")
  testthat::expect_identical(
    whep::whep_data_access(res_part$weights),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(res_part$added),
    "restricted"
  )
  testthat::expect_null(attr(res_part$weights, ".internal.selfref"))

  res_disj <- whep:::.sci_fodder_merge(
    w[1L, ],
    NULL,
    NULL,
    fodder_grid = f_grid_r
  )
  testthat::expect_identical(res_disj$added$item_prod_code, c("636", "641"))
  testthat::expect_identical(nrow(res_disj$weights), 3L)

  res_empty <- whep:::.sci_fodder_merge(
    w,
    NULL,
    NULL,
    fodder_grid = f_grid[0L, ]
  )
  testthat::expect_identical(nrow(res_empty$added), 0L)
  testthat::expect_identical(res_empty$weights, w)
})
