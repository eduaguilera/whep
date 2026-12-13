# The nitrogen balance's livestock inputs at the grain its resolution needs
# (whep#1300). One polity with dairy cattle and one crop, on two cells.

.gm_area <- function() {
  region <- whep:::.feed_region_lookup(whep::polity_area_crosswalk)
  bouwman_regions <- unique(whep::conv_bouwman$region_bouwman)
  region$area_code[region$region_bouwman %in% bouwman_regions][1]
}

# The residue crop mix that converts CBS residue feed to dry matter
# (whep#1215) is read inside the local run context; stub it so the suite
# never reaches the pins board.
.gm_residues <- function(...) {
  whep:::.example_get_primary_residues()
}

.gm_production <- function(area) {
  tibble::tribble(
    ~year  , ~area_code , ~item_cbs_code , ~live_anim_code , ~item_prod_code , ~unit   , ~value ,
    2010L  , area       ,           960L , NA_character_   , "960"           , "heads" ,    1e5 ,
    2010L  , area       ,          2511L , NA_character_   , "15"            , "ha"    ,  2e4
  )
}

.gm_cbs <- function(area) {
  tibble::tribble(
    ~year , ~area_code , ~item_cbs_code , ~feed ,
    2010L , area       ,          2591L ,   5e4
  )
}

# The one cell support: cell A is wholly the polity's, cell B is a border
# cell it owns 0.6 of.
.gm_support <- function(area) {
  tibble::tribble(
    ~lon  , ~lat  , ~area_code , ~cell_area_frac ,
    10.25 , 50.25 , area       ,             1.0 ,
    10.75 , 50.25 , area       ,             0.6
  )
}

.gm_crop_patterns <- function() {
  tibble::tribble(
    ~lon  , ~lat  , ~item_prod_code , ~crop_area_ha ,
    10.25 , 50.25 , "15"            ,         30000 ,
    10.75 , 50.25 , "15"            ,         10000
  )
}

# A crop allocation (R/crop_allocation.R) whose weights are each cell's
# pattern area times the polity's share of the cell, for the year given: the
# allocation the crop layer is handed, so these tests check how it is
# applied, not how it is built (test_crop_allocation.R does that).
.gm_allocation <- function(support, patterns = .gm_crop_patterns(), year) {
  weights <- whep:::.sci_grid_weights(support, patterns)
  list(
    weights = dplyr::mutate(
      weights,
      item_prod_code = as.integer(.data$item_prod_code),
      year = year
    ),
    fallback = dplyr::mutate(whep:::.sci_cropland_weights(weights), year = year)
  )
}

.gm_cells <- function() {
  c(whep:::.cell_id(10.25, 50.25), whep:::.cell_id(10.75, 50.25))
}

# What .local_spatial_inputs() returns, built from the support it is handed,
# so a test can see which support the heads were placed on.
.gm_spatial <- function(area, seen) {
  function(years, paths, country_grid = NULL) {
    seen$country_grid <- country_grid
    cells <- .gm_cells()
    list(
      cell_shares = tibble::tibble(
        year = 2010L,
        territory = as.character(area),
        livestock_category = "Cattle_milk",
        sub_territory = cells,
        cell_share = c(0.7, 0.3)
      ),
      grass_avail = tibble::tibble(
        year = 2010L,
        territory = as.character(area),
        sub_territory = cells,
        grass_avail_dm_t = c(1e5, 1e12)
      )
    )
  }
}

.gm_land_support <- function(area) {
  tibble::tribble(
    ~lon  , ~lat  , ~area_code , ~item_cbs_code , ~year , ~land_use   , ~area_ha ,
    10.25 , 50.25 , area       ,          2511L , 2010L , "cropland"  ,    30000 ,
    10.25 , 50.25 , area       ,          3000L , 2010L , "grassland" ,    50000 ,
    10.75 , 50.25 , area       ,          2511L , 2010L , "cropland"  ,    10000 ,
    10.75 , 50.25 , area       ,          3000L , 2010L , "grassland" ,    50000
  )
}

.gm_n_inputs <- function(intake, crops, area) {
  build_n_inputs(
    resolution = "grid",
    data = list(
      livestock_intake = intake,
      gridded = list(crops = crops),
      methods = list(allocation = list(cap_method = "fixed_ceiling")),
      ag_land_support = .gm_land_support(area)
    )
  )
}

test_that("grid intake is the local grain, placed on the support passed in", {
  area <- .gm_area()
  support <- .gm_support(area)
  seen <- new.env()
  testthat::local_mocked_bindings(
    .local_spatial_inputs = .gm_spatial(area, seen),
    get_primary_residues = .gm_residues
  )

  intake <- whep:::.n_livestock_intake(
    "grid",
    .gm_production(area),
    .gm_cbs(area),
    country_grid = support
  )

  expect_identical(seen$country_grid, support)
  expect_setequal(unique(intake$sub_territory), .gm_cells())
  expect_false(anyNA(intake$sub_territory))
})

test_that("grid intake runs the engine with its own border allowance", {
  area <- .gm_area()
  testthat::local_mocked_bindings(
    .local_spatial_inputs = .gm_spatial(area, new.env()),
    get_primary_residues = .gm_residues
  )
  allowance <- NULL
  engine <- whep:::.run_redistribute_local
  testthat::local_mocked_bindings(
    .run_redistribute_local = function(
      production,
      cbs,
      demand_tier,
      spatial,
      data,
      run
    ) {
      allowance <<- spatial$grass_border_allowance
      expect_false(run$distribute_surplus)
      expect_identical(demand_tier, "ipcc")
      engine(production, cbs, demand_tier, spatial, data, run)
    }
  )

  whep:::.n_livestock_intake(
    "grid",
    .gm_production(area),
    .gm_cbs(area),
    country_grid = .gm_support(area)
  )

  expect_identical(
    allowance,
    whep:::.local_intake_defaults()$grass_border_allowance
  )
  expect_identical(allowance, 0.1)
})

test_that("grid crop layer spreads harvested area onto the support's cells", {
  area <- .gm_area()
  crops <- whep:::.n_manure_crop_layer(
    "grid",
    .gm_production(area),
    .gm_support(area),
    .gm_allocation(.gm_support(area), year = 2010L)
  )

  expect_setequal(crops$sub_territory, .gm_cells())
  expect_equal(sum(crops$crop_area_ha), 2e4)
  # Weights are the cell's crop-pattern area times the polity's share:
  # 30000 x 1.0 against 10000 x 0.6.
  expect_equal(
    crops$crop_area_ha[crops$sub_territory == .gm_cells()[1]],
    2e4 * 30000 / (30000 + 6000)
  )
  expect_equal(crops$manure_n_receptivity, crops$crop_area_ha)
})

test_that("grid crop layer reports harvested area with no cell", {
  area <- .gm_area()
  production <- .gm_production(area) |>
    tibble::add_row(
      year = 2010L,
      area_code = area,
      item_cbs_code = 2514L,
      live_anim_code = NA_character_,
      item_prod_code = "56",
      unit = "ha",
      value = 5e3
    )

  expect_message(
    crops <- whep:::.n_manure_crop_layer(
      "grid",
      production,
      .gm_support(area),
      .gm_allocation(.gm_support(area), year = 2010L)
    ),
    class = "whep_manure_crop_area_unplaced"
  )
  expect_equal(sum(crops$crop_area_ha), 2e4)
})

test_that("grid resolution needs a cell support", {
  area <- .gm_area()
  expect_error(
    whep:::.n_livestock_intake("grid", .gm_production(area), .gm_cbs(area)),
    "cell support"
  )
  expect_error(
    whep:::.n_manure_crop_layer("grid", .gm_production(area)),
    "cell support"
  )
})

test_that("grid n_inputs carries every manure term on cells", {
  area <- .gm_area()
  support <- .gm_support(area)
  testthat::local_mocked_bindings(
    .local_spatial_inputs = .gm_spatial(area, new.env()),
    get_primary_residues = .gm_residues
  )
  intake <- whep:::.n_livestock_intake(
    "grid",
    .gm_production(area),
    .gm_cbs(area),
    country_grid = support
  )
  crops <- whep:::.n_manure_crop_layer(
    "grid",
    .gm_production(area),
    support,
    .gm_allocation(support, year = 2010L)
  )

  out <- suppressMessages(.gm_n_inputs(intake, crops, area))
  manure <- dplyr::filter(
    out,
    .data$fert_type %in% c("excreta", "manure_solid", "manure_liquid")
  )

  expect_setequal(
    unique(manure$fert_type),
    c("excreta", "manure_solid", "manure_liquid")
  )
  expect_false(anyNA(manure$lon) || anyNA(manure$lat))
  expect_setequal(
    unique(whep:::.cell_id(manure$lon, manure$lat)),
    .gm_cells()
  )
  # Collected manure met the crop layer on its cells, so it lands on the crop
  # under the fixed ceiling rather than as crop-less nitrogen spread by area.
  collected <- dplyr::filter(manure, .data$fert_type != "excreta")
  expect_true(all(collected$item_cbs_code == 2511L))

  # And the N is the manure engine's own applied N, all of it.
  flows <- build_livestock_nutrient_flows(
    intake,
    resolution = "subnational",
    methods = list(allocation = list(cap_method = "fixed_ceiling")),
    gridded = list(crops = crops)
  )
  applied <- flows$applied |>
    dplyr::filter(.data$land_use %in% c("Cropland", "Grassland", "transported"))
  expect_equal(sum(manure$n_input_t), sum(applied$applied_n))
  expect_gt(sum(manure$n_input_t), 0)
})

test_that("national intake still aborts at grid, which is why grid is local", {
  testthat::local_mocked_bindings(get_primary_residues = .gm_residues)
  area <- .gm_area()
  intake <- whep:::.n_livestock_intake(
    "polity",
    .gm_production(area),
    .gm_cbs(area)
  )
  crops <- whep:::.n_manure_crop_layer("polity", .gm_production(area))

  expect_true(all(is.na(intake$sub_territory)))
  expect_error(
    suppressMessages(.gm_n_inputs(intake, crops, area)),
    "missing spatial keys"
  )
})

test_that("polity resolution keeps the national grain unchanged", {
  testthat::local_mocked_bindings(get_primary_residues = .gm_residues)
  area <- .gm_area()
  production <- .gm_production(area)
  cbs <- .gm_cbs(area)

  expect_identical(
    whep:::.n_livestock_intake("polity", production, cbs),
    whep:::.run_redistribute_national(
      production = production,
      cbs = cbs,
      demand_tier = "ipcc",
      options = list(distribute_surplus = FALSE)
    )
  )
  expect_identical(
    whep:::.n_manure_crop_layer("polity", production),
    whep:::.sci_manure_crop_layer(production)
  )
})

# The year-aware support the driver now places the livestock chain on
# (whep#1320), built from a polycell support with REAL polity codes: cell A is
# the USSR alone in 1970, cell B a border cell it shares 0.6 / 0.4 with China.
# In 1991 Russia takes over the USSR's land. The fixed-year support reads the
# same polycells at a present-day year, as `.carbon_cell_support()` does.
.gm_polycells <- function() {
  polycell <- function(lon, polity, start, end, land) {
    tibble::tibble(
      lon = lon,
      lat = 50.25,
      polity_code = polity,
      area_code = NA_integer_,
      start_year = as.integer(start),
      end_year = as.integer(end),
      cell_area_ha = 100,
      polity_area_ha = land,
      land_area_ha = land
    )
  }
  dplyr::bind_rows(
    polycell(30.25, "F228-1945-1991", 1945, 1991, 100),
    polycell(30.25, "RUS-1991-2014", 1991, 2014, 100),
    polycell(30.75, "F228-1945-1991", 1945, 1991, 60),
    polycell(30.75, "RUS-1991-2014", 1991, 2014, 60),
    polycell(30.75, "CHN-1950-2025", 1950, 2025, 40)
  )
}

.gm_year_aware <- function() {
  suppressMessages(whep:::.cell_polity_year_support(
    .gm_polycells(),
    1970L,
    reporting_areas = c(228L, 41L),
    area_key = "polity_area"
  ))
}

.gm_heads <- function(country_grid) {
  cells <- tibble::tibble(lon = c(30.25, 30.75), lat = 50.25, year = 1970L)
  suppressWarnings(build_gridded_livestock(
    livestock_data = tibble::tibble(
      year = 1970L,
      area_code = 228L,
      species_group = "cattle",
      heads = 1000
    ),
    gridded_pasture = dplyr::mutate(cells, pasture_ha = 50, rangeland_ha = 0),
    gridded_cropland = dplyr::mutate(cells, cropland_ha = 0),
    country_grid = country_grid
  ))
}

test_that("the year-aware support's two share columns are one share", {
  support <- .gm_year_aware()

  expect_equal(support$cell_area_frac, support$polity_frac)
  expect_equal(
    whep:::.normalize_country_grid(support)$cell_area_frac,
    support$polity_frac
  )
  border <- dplyr::filter(support, .data$lon == 30.75)
  expect_equal(border$cell_area_frac[border$area_code == 228L], 0.6)
  expect_equal(sum(border$cell_area_frac), 1)
})

test_that("a dissolved union's heads are placed on the year-aware support", {
  heads <- .gm_heads(.gm_year_aware())
  ussr <- dplyr::filter(heads, .data$area_code == 228L)

  # Conserved: the national herd is all on cells, and the border cell holds
  # the USSR's 0.6 of its pasture, so 30 of every 80 pasture-weighted heads.
  expect_equal(sum(ussr$heads), 1000)
  expect_equal(ussr$heads[ussr$lon == 30.75], 1000 * 30 / 80)

  # The fixed present-day snapshot has no cell for 228, so the same herd has
  # nowhere to go -- the gap the driver used to leave in 1961-1991.
  fixed <- whep:::.carbon_cell_support(.gm_polycells(), 2010L)
  expect_false(228L %in% fixed$area_code)
  placed <- dplyr::filter(.gm_heads(fixed), .data$area_code == 228L)
  expect_equal(sum(placed$heads), 0)
})

test_that("a dissolved union's crop area is placed on the year-aware support", {
  production <- tibble::tribble(
    ~year , ~area_code , ~item_cbs_code , ~live_anim_code , ~item_prod_code , ~unit , ~value ,
    1970L ,       228L ,          2511L , NA_character_   , "15"            , "ha"  ,    2e4
  )
  patterns <- tibble::tribble(
    ~lon  , ~lat  , ~item_prod_code , ~crop_area_ha ,
    30.25 , 50.25 , "15"            ,         30000 ,
    30.75 , 50.25 , "15"            ,         10000
  )

  crops <- whep:::.n_manure_crop_layer(
    "grid",
    production,
    .gm_year_aware(),
    .gm_allocation(.gm_year_aware(), patterns, year = 1970L)
  )

  expect_equal(sum(crops$crop_area_ha), 2e4)
  expect_equal(
    crops$crop_area_ha[crops$sub_territory == whep:::.cell_id(30.75, 50.25)],
    2e4 * 6000 / (30000 + 6000)
  )
})

# A mixed residue whose dry matter differs from the generic 2106 coefficient.
.gm_mixed_residues <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code_crop, ~item_cbs_code_residue,
    ~value, ~value_dm,
    2010L, 203L, 2601L, 2106L, 1000, 132,
    2010L, 203L, 2547L, 2106L, 1000, 900
  )
}

.gm_residue_cbs <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed,
    2010L, 203L, 2106L, 1000
  )
}

test_that("polity manure intake uses the same residue mix as public intake", {
  residues <- .gm_mixed_residues()
  production <- .gm_production(203L)
  cbs <- .gm_residue_cbs()
  testthat::local_mocked_bindings(
    get_primary_residues = function(...) residues
  )
  data <- whep:::.with_residue_kgdm(whep:::.feed_demand_data(), residues)
  expected <- whep:::.run_redistribute_national(
    production,
    cbs,
    "ipcc",
    data = data,
    options = list(distribute_surplus = FALSE)
  )
  actual <- whep:::.n_livestock_intake("polity", production, cbs)
  avail <- whep:::.build_feed_avail_national(
    cbs,
    residue_kgdm = data$residue_kgdm
  )
  residue_dm <- sum(actual$intake_dm_t[actual$item_cbs_code %in% 2106L])
  expect_gt(residue_dm, 0)
  expect_equal(residue_dm, sum(avail$avail_dm_t))
  expect_equal(actual, expected)

  public_redist <- whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production,
    cbs,
    years = 2010L,
    format = "redistribute"
  )
  expect_equal(dplyr::select(public_redist, -area_code), actual)

  public <- whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production,
    cbs,
    years = 2010L,
    format = "cbs"
  )
  expect_equal(
    public,
    whep:::.reshape_redistribute_intake(
      actual,
      whep:::.national_redistribute(
        production,
        cbs,
        "ipcc",
        data = data,
        options = list(distribute_surplus = FALSE)
      )$code_shares,
      data = whep:::.reshape_data(data$residue_kgdm)
    )
  )
  local <- whep:::.local_run_context(
    "ipcc",
    "historical",
    production = production,
    cbs = cbs
  )
  expect_equal(local$data$residue_kgdm, data$residue_kgdm)
})

test_that("raw national intake keeps CBS provenance and explicit overrides", {
  cbs <- .gm_residue_cbs()
  production <- .gm_production(203L)
  data <- whep:::.with_residue_kgdm(
    whep:::.feed_demand_data(),
    .gm_mixed_residues()
  )
  attr(cbs, "residue_feed_kgdm") <- data$residue_kgdm
  testthat::local_mocked_bindings(
    get_primary_residues = function(...) {
      cli::cli_abort("Unexpected residue read")
    }
  )
  expected <- whep:::.run_redistribute_national(
    production,
    cbs,
    "ipcc",
    data = data
  )
  expect_equal(
    whep:::.run_redistribute_national(production, cbs, "ipcc"),
    expected
  )
  # A supplied data list remains authoritative, including a deliberate NULL
  # lookup for a fixture reproducing the old generic-coefficient calculation.
  override <- whep:::.feed_demand_data()
  before <- whep:::.run_redistribute_national(
    production,
    cbs,
    "ipcc",
    data = override
  )
  expect_gt(
    sum(before$intake_dm_t[before$item_cbs_code %in% 2106L]),
    sum(expected$intake_dm_t[expected$item_cbs_code %in% 2106L])
  )
})

test_that("raw national intake reports missing crop-mix coverage", {
  testthat::local_mocked_bindings(
    get_primary_residues = function(...) {
      dplyr::filter(.gm_mixed_residues(), .data$year == 1900L)
    }
  )
  expect_warning(
    whep:::.n_livestock_intake(
      "polity",
      .gm_production(203L),
      .gm_residue_cbs()
    ),
    "1000 t fresh"
  )
})

test_that(".n_manure_crop_layer runs natively on polity_code with parity", {
  prod_area <- .gm_production(203L)
  support_area <- .gm_support(203L)
  alloc_area <- .gm_allocation(support_area, year = 2010L)

  prod_pol <- prod_area |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  support_pol <- support_area |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  alloc_pol <- purrr::map(alloc_area, \(tbl) {
    tbl |>
      dplyr::mutate(polity_code = "ESP-1800-2025") |>
      dplyr::select(-"area_code")
  })

  nat_area <- whep:::.n_manure_crop_layer("polity", prod_area)
  nat_pol <- whep:::.n_manure_crop_layer("polity", prod_pol)
  expect_identical(nat_pol$territory, "ESP-1800-2025")
  expect_equal(nat_pol$crop_area_ha, nat_area$crop_area_ha)

  grid_area <- suppressMessages(whep:::.n_manure_crop_layer(
    "grid",
    prod_area,
    support_area,
    alloc_area
  ))
  grid_pol <- suppressMessages(whep:::.n_manure_crop_layer(
    "grid",
    prod_pol,
    support_pol,
    alloc_pol
  ))
  expect_true(all(grid_pol$territory == "ESP-1800-2025"))
  expect_setequal(grid_pol$sub_territory, .gm_cells())
  expect_equal(sum(grid_pol$crop_area_ha), 2e4)
  expect_equal(grid_pol$crop_area_ha, grid_area$crop_area_ha)
  expect_equal(grid_pol$manure_n_receptivity, grid_area$manure_n_receptivity)
})
