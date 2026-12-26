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

# ---- Gridded manure disposal policy (whep#1704) ----------------------------

# Trace-cropland cell (1e-12 ha) holding the herd plus a distant sibling cell
# in the same polity outside the 100 km transport radius.
.gm_trace_fixture <- function(far_crop_ha = 1000) {
  pol <- "ESP-1800-2025"
  intake <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_quality,  ~intake_dm_t,
    2020L, pol,        "0.25_50.25",   "Cattle_milk",       2513L,
    "high_quality", 200,
    2020L, pol,        "0.25_50.25",   "Cattle_milk",       NA_integer_,
    "grass",        600
  )
  crops <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~crop, ~crop_area_ha,
    ~manure_n_receptivity,
    2020L, pol,        "0.25_50.25",   "15",  1e-12,         1e-12,
    2020L, pol,        "10.25_50.25",  "15",  far_crop_ha,   far_crop_ha
  )
  support <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25,  50.25, pol,          2511L,          2020L, "cropland",  1e-12,
    0.25,  50.25, pol,          3000L,          2020L, "grassland", 5000,
    10.25, 50.25, pol,          2511L,          2020L, "cropland",  far_crop_ha,
    10.25, 50.25, pol,          3000L,          2020L, "grassland", 5000
  )
  cell_area <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~item_prod_code, ~year, ~crop_area_ha,
    0.25,  50.25, pol,          "15",            2020L, 1e-12,
    10.25, 50.25, pol,          "15",            2020L, far_crop_ha
  )
  list(
    intake = intake,
    crops = crops,
    support = support,
    cell_area = cell_area,
    data = list(
      livestock_intake = intake,
      gridded = list(crops = crops),
      methods = list(allocation = list(cap_method = "fixed_ceiling")),
      ag_land_support = support
    )
  )
}

test_that("gridded manure defaults to polity_room and matches soil carbon cell-for-cell", {
  fx <- .gm_trace_fixture(far_crop_ha = 1000)

  out_room <- suppressMessages(
    whep::build_n_inputs(resolution = "grid", data = fx$data)
  )
  out_local <- suppressMessages(
    whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "over_apply_local",
      data = fx$data
    )
  )

  expect_true("method_manure_disposal" %in% names(out_room))
  expect_true(all(out_room$method_manure_disposal == "polity_room"))
  expect_true(all(out_local$method_manure_disposal == "over_apply_local"))

  # Exact 100% polity N conservation overall and by fert_type.
  expect_equal(
    sum(out_room$n_input_t),
    sum(out_local$n_input_t),
    tolerance = 1e-12
  )
  by_type_room <- dplyr::summarise(
    out_room,
    n = sum(.data$n_input_t),
    .by = "fert_type"
  ) |>
    dplyr::arrange(.data$fert_type)
  by_type_local <- dplyr::summarise(
    out_local,
    n = sum(.data$n_input_t),
    .by = "fert_type"
  ) |>
    dplyr::arrange(.data$fert_type)
  expect_equal(by_type_room, by_type_local, tolerance = 1e-12)

  # Trace-cropland cell stays <= 170 kg N/ha and sibling cropland receives the spillover.
  crop_room <- dplyr::filter(
    out_room,
    .data$fert_type %in% c("manure_solid", "manure_liquid")
  ) |>
    dplyr::summarise(n_t = sum(.data$n_input_t), .by = c("lon", "lat")) |>
    dplyr::arrange(.data$lon)
  trace_n <- crop_room$n_t[crop_room$lon == 0.25]
  far_n <- crop_room$n_t[crop_room$lon == 10.25]
  expect_lte(trace_n * 1000 / 1e-12, 170 + 1e-6)
  expect_gt(far_n, 0)
  expect_lte(far_n * 1000 / 1000, 170 + 1e-6)

  # Cell-for-cell parity with soil carbon (#1703) on identical intake and crops.
  testthat::local_mocked_bindings(
    .sci_cell_intake = function(yr, ctx, country_grid) fx$intake,
    .package = "whep"
  )
  sci_applied <- whep:::.sci_cell_applied(
    2020L,
    list(cell_manure = list(intake_ctx = list()), country_grid = NULL),
    fx$cell_area
  )
  sci_cells <- whep:::.sci_place_cell_manure(sci_applied, fx$cell_area)$rows |>
    dplyr::summarise(n_t = sum(.data$n_mass_mg), .by = c("lon", "lat")) |>
    dplyr::arrange(.data$lon)
  expect_equal(crop_room, sci_cells, tolerance = 1e-12)
})

test_that("polity_room spreads polity-wide overflow proportionally by cropland area", {
  fx <- .gm_trace_fixture(far_crop_ha = 10)
  out_room <- suppressMessages(
    whep::build_n_inputs(resolution = "grid", data = fx$data)
  )
  out_local <- suppressMessages(
    whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "over_apply_local",
      data = fx$data
    )
  )

  expect_equal(
    sum(out_room$n_input_t),
    sum(out_local$n_input_t),
    tolerance = 1e-12
  )
  crop_room <- dplyr::filter(
    out_room,
    .data$fert_type %in% c("manure_solid", "manure_liquid")
  ) |>
    dplyr::summarise(n_t = sum(.data$n_input_t), .by = "lon") |>
    dplyr::arrange(.data$lon)
  ha <- c(1e-12, 10)
  dens <- crop_room$n_t * 1000 / ha
  expect_gt(dens[1], 170)
  expect_equal(dens[1], dens[2], tolerance = 1e-6)
})

test_that("explicit over_apply_local keeps legacy local over-application", {
  fx <- .gm_trace_fixture(far_crop_ha = 1000)

  by_arg <- suppressMessages(
    whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "over_apply_local",
      data = fx$data
    )
  )
  by_data <- suppressMessages(
    whep::build_n_inputs(
      resolution = "grid",
      data = c(fx$data, list(disposal_method = "over_apply_local"))
    )
  )
  data_methods <- fx$data
  data_methods$methods$allocation$disposal_method <- "over_apply_local"
  by_methods <- suppressMessages(
    whep::build_n_inputs(resolution = "grid", data = data_methods)
  )

  expect_identical(by_arg, by_data)
  expect_identical(by_arg, by_methods)
  expect_true(all(by_arg$method_manure_disposal == "over_apply_local"))

  crop_local <- dplyr::filter(
    by_arg,
    .data$fert_type %in% c("manure_solid", "manure_liquid")
  )
  trace_n <- sum(crop_local$n_input_t[crop_local$lon == 0.25])
  far_n <- sum(crop_local$n_input_t[crop_local$lon == 10.25])
  expect_gt(trace_n * 1000 / 1e-12, 1e13)
  expect_equal(far_n, 0)
})

test_that("invalid disposal_method aborts via rlang::arg_match", {
  fx <- .gm_trace_fixture(far_crop_ha = 1000)

  expect_error(
    whep:::.n_manure_disposal_method("bogus"),
    class = "rlang_error"
  )
  expect_error(
    whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "bogus",
      data = fx$data
    ),
    class = "rlang_error"
  )
  expect_error(
    whep::build_n_inputs(
      resolution = "grid",
      data = c(fx$data, list(disposal_method = "bogus"))
    ),
    class = "rlang_error"
  )
})

test_that("polity resolution preserves method_manure_disposal and conserves mass", {
  fx <- .gm_trace_fixture(far_crop_ha = 1000)
  nat_data <- fx$data
  nat_data$livestock_intake <- dplyr::mutate(
    fx$intake,
    sub_territory = NA_character_
  )
  nat_data$gridded$crops <- dplyr::summarise(
    fx$crops,
    crop_area_ha = sum(.data$crop_area_ha),
    manure_n_receptivity = sum(.data$manure_n_receptivity),
    .by = c("year", "territory", "crop")
  ) |>
    dplyr::mutate(sub_territory = NA_character_, .after = "territory")

  out_room <- suppressMessages(
    whep::build_n_inputs(resolution = "polity", data = nat_data)
  )
  out_local <- suppressMessages(
    whep::build_n_inputs(
      resolution = "polity",
      disposal_method = "over_apply_local",
      data = nat_data
    )
  )

  expect_true(all(out_room$method_manure_disposal == "polity_room"))
  expect_true(all(out_local$method_manure_disposal == "over_apply_local"))
  expect_equal(
    sum(out_room$n_input_t),
    sum(out_local$n_input_t),
    tolerance = 1e-12
  )
})

# Split-fates agricultural exclusion and reconciliation (whep#391) ----

test_that("split_fates includes Cropland/Grassland and excludes Forest_Natural/Disposal from N inputs", {
  fx <- .gm_trace_fixture(far_crop_ha = 1000)
  shares <- c(
    cropland = 0.25,
    grassland = 0.25,
    forest_natural = 0.30,
    disposal = 0.20
  )

  # Direct engine run gives the complete manure fate ledger.
  flows_split <- whep::build_livestock_nutrient_flows(
    fx$intake,
    resolution = "subnational",
    methods = list(
      allocation = list(
        cap_method = "fixed_ceiling",
        disposal_method = "split_fates",
        residual_fate_shares = shares
      )
    ),
    gridded = list(crops = fx$crops)
  )
  ledger <- whep::summarize_manure_fates(flows_split)

  # build_n_inputs emits explicit informative notice for excluded non-ag fates.
  expect_message(
    out_split <- whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "split_fates",
      residual_fate_shares = shares,
      data = fx$data
    ),
    class = "whep_manure_non_ag_excluded"
  )

  expect_true(all(out_split$method_manure_disposal == "split_fates"))

  # Exact reconciliation: agricultural N inputs + non-ag fates == total manure.
  expect_equal(
    sum(out_split$n_input_t),
    ledger$ag_n,
    tolerance = 1e-12
  )
  expect_equal(
    sum(out_split$n_input_t) + ledger$non_ag_n,
    ledger$total_n,
    tolerance = 1e-12
  )

  # Forest_Natural and Disposal are strictly excluded from crop & grass N inputs.
  crop_n <- sum(out_split$n_input_t[out_split$item_cbs_code != 3000L])
  grass_n <- sum(out_split$n_input_t[out_split$item_cbs_code == 3000L])
  expect_equal(crop_n, ledger$cropland_n, tolerance = 1e-12)
  expect_equal(grass_n, ledger$grassland_n, tolerance = 1e-12)
  expect_gt(ledger$forest_natural_n, 0)
  expect_gt(ledger$disposal_n, 0)

  # No long-distance transport: far cell (lon = 10.25) receives zero manure.
  expect_equal(sum(out_split$n_input_t[out_split$lon == 10.25]), 0)

  # Passing split_fates via argument, data$, and data$methods$allocation$ match.
  by_data <- suppressMessages(whep::build_n_inputs(
    resolution = "grid",
    data = c(
      fx$data,
      list(disposal_method = "split_fates", residual_fate_shares = shares)
    )
  ))
  data_methods <- fx$data
  data_methods$methods$allocation$disposal_method <- "split_fates"
  data_methods$methods$allocation$residual_fate_shares <- shares
  by_methods <- suppressMessages(whep::build_n_inputs(
    resolution = "grid",
    data = data_methods
  ))
  expect_identical(out_split, by_data)
  expect_identical(out_split, by_methods)
})

test_that("split_fates works at polity resolution and excludes non-ag fates", {
  fx <- .gm_trace_fixture(far_crop_ha = 1)
  nat_data <- fx$data
  nat_data$livestock_intake <- dplyr::mutate(
    fx$intake,
    sub_territory = NA_character_
  )
  nat_data$gridded$crops <- dplyr::summarise(
    fx$crops,
    crop_area_ha = sum(.data$crop_area_ha),
    manure_n_receptivity = sum(.data$manure_n_receptivity),
    .by = c("year", "territory", "crop")
  ) |>
    dplyr::mutate(sub_territory = NA_character_, .after = "territory")
  shares <- c(
    cropland = 0.2,
    grassland = 0.2,
    forest_natural = 0.4,
    disposal = 0.2
  )

  flows <- suppressWarnings(whep::build_livestock_nutrient_flows(
    nat_data$livestock_intake,
    resolution = "national",
    methods = list(
      allocation = list(
        cap_method = "fixed_ceiling",
        disposal_method = "split_fates",
        residual_fate_shares = shares
      )
    ),
    gridded = nat_data$gridded
  ))
  ledger <- whep::summarize_manure_fates(flows)

  out <- suppressWarnings(suppressMessages(whep::build_n_inputs(
    resolution = "polity",
    method_unsupported = "reallocate",
    disposal_method = "split_fates",
    residual_fate_shares = shares,
    data = nat_data
  )))

  expect_true(all(out$method_manure_disposal == "split_fates"))
  expect_equal(sum(out$n_input_t), ledger$ag_n, tolerance = 1e-12)
  expect_equal(
    sum(out$n_input_t) + ledger$non_ag_n,
    ledger$total_n,
    tolerance = 1e-12
  )
})

test_that("build_n_inputs handles 100% non-agricultural residual without re-absorbing it", {
  pol <- "DEU-1990-2025"
  # Synthetic applied table where 100% of collected manure goes to non-ag fates
  # (zero grazing, zero cropland/grassland cap).
  applied_only_non_ag <- tibble::tribble(
    ~year , ~territory , ~sub_territory , ~land_use       , ~crop        , ~source_stream , ~manure_type , ~applied_n , ~applied_c , ~applied_vs , ~over_cap , ~disposal_method ,
    2020L , pol        , "0.25_50.25"   , "Forest_Natural", NA_character_, "transported"  , "Solid"      ,        6.0 ,       60.0 ,         3.0 , TRUE      , "split_fates"    ,
    2020L , pol        , "0.25_50.25"   , "Disposal"      , NA_character_, "transported"  , "Solid"      ,        4.0 ,       40.0 ,         2.0 , TRUE      , "split_fates"
  )
  ledger <- whep::summarize_manure_fates(applied_only_non_ag)
  expect_equal(ledger$ag_n, 0, tolerance = 1e-12)
  expect_equal(ledger$non_ag_n, 10, tolerance = 1e-12)

  intake <- tibble::tribble(
    ~year , ~territory , ~sub_territory , ~livestock_category , ~item_cbs_code , ~feed_quality  , ~intake_dm_t ,
    2020L , pol        , "0.25_50.25"   , "Pigs"              , 2513L          , "high_quality" ,          100
  )
  support <- tibble::tribble(
    ~lon , ~lat  , ~polity_code , ~item_cbs_code , ~year , ~land_use  , ~area_ha ,
    0.25 , 50.25 , pol          , 2511L          , 2020L , "cropland" ,      100
  )
  shares <- c(forest_natural = 0.6, disposal = 0.4)

  testthat::local_mocked_bindings(
    build_livestock_nutrient_flows = function(...) {
      list(applied = applied_only_non_ag)
    },
    .package = "whep"
  )

  expect_message(
    out <- whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "split_fates",
      residual_fate_shares = shares,
      data = list(
        livestock_intake = intake,
        ag_land_support = support
      )
    ),
    class = "whep_manure_non_ag_excluded"
  )
  expect_equal(nrow(out), 0L)
  expect_equal(sum(out$n_input_t), 0)
  expect_equal(
    sum(out$n_input_t) + ledger$non_ag_n,
    ledger$total_n,
    tolerance = 1e-12
  )
})

test_that("build_n_inputs validates split_fates and residual_fate_shares loudly", {
  fx <- .gm_trace_fixture(far_crop_ha = 1000)

  expect_error(
    whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "split_fates",
      data = fx$data
    ),
    class = "whep_manure_fate_shares_missing"
  )
  expect_error(
    whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "split_fates",
      residual_fate_shares = c(cropland = 0.5, forest_natural = -0.5),
      data = fx$data
    ),
    class = "whep_manure_fate_shares_values"
  )
  expect_error(
    whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "split_fates",
      residual_fate_shares = c(cropland = 0.5, forest_natural = 0.3),
      data = fx$data
    ),
    class = "whep_manure_fate_shares_sum"
  )
  expect_error(
    whep::build_n_inputs(
      resolution = "grid",
      disposal_method = "split_fates",
      residual_fate_shares = c(cropland = 0.5, woodland = 0.5),
      data = fx$data
    ),
    class = "whep_manure_fate_shares_names"
  )
  expect_error(
    whep::build_n_inputs(
      resolution = "grid",
      residual_fate_shares = c(cropland = 0.5, forest_natural = 0.5),
      data = fx$data
    ),
    class = "whep_manure_fate_shares_unused"
  )
})

# ---- Mechanical invariants & edge-case guards -------------------------------

test_that(".n_livestock_intake handles 0-row production, NA years, and access", {
  area <- .gm_area()
  support <- .gm_support(area)
  prod <- .gm_production(area)
  cbs <- .gm_cbs(area)
  src <- whep::whep_carry_access(
    tibble::tibble(k = 1L, data_access = "restricted")
  )

  testthat::local_mocked_bindings(
    .local_spatial_inputs = .gm_spatial(area, new.env()),
    get_primary_residues = .gm_residues
  )

  # 0-row production at grid matches polity schema (15 cols, not 0 cols).
  pol0 <- whep:::.n_livestock_intake("polity", prod[0, ], cbs)
  grd0 <- whep:::.n_livestock_intake(
    "grid",
    prod[0, ],
    cbs,
    country_grid = support
  )
  expect_identical(names(grd0), names(pol0))
  expect_equal(nrow(grd0), 0L)
  expect_null(attr(grd0, ".internal.selfref"))

  # NA year in production at grid aborts instead of returning empty 0-col tibble.
  expect_error(
    whep:::.n_livestock_intake(
      "grid",
      dplyr::mutate(prod, year = NA_integer_),
      cbs,
      country_grid = support
    )
  )

  # Non-data.frame inputs abort cleanly.
  expect_error(whep:::.n_livestock_intake("polity", list(), cbs))
  expect_error(whep:::.n_livestock_intake("polity", prod, list()))
  expect_error(whep:::.n_check_cell_support("not_a_df"))

  # Restricted provenance propagates from country_grid and on 0-row outputs.
  r_sup <- whep::whep_carry_access(support, src)
  grd_r <- whep:::.n_livestock_intake("grid", prod, cbs, country_grid = r_sup)
  grd0_r <- whep:::.n_livestock_intake(
    "grid",
    prod[0, ],
    cbs,
    country_grid = r_sup
  )
  expect_identical(whep::whep_data_access(grd_r), "restricted")
  expect_identical(whep::whep_data_access(grd0_r), "restricted")
  expect_null(attr(grd_r, ".internal.selfref"))
})

test_that(".n_manure_crop_layer guards 0 crops, access, NA coords, dup cells and NA joins", {
  area <- .gm_area()
  support <- .gm_support(area)
  prod <- .gm_production(area)
  alloc <- .gm_allocation(support, year = 2010L)
  src <- whep::whep_carry_access(
    tibble::tibble(k = 1L, data_access = "restricted")
  )

  # 0 crop rows at grid with allocation = NULL must not touch remote pins.
  testthat::local_mocked_bindings(
    .sci_read_engine_inputs = function(...) {
      cli::cli_abort("Unexpected pin read on 0 crop rows")
    },
    .package = "whep"
  )
  empty_grid <- whep:::.n_manure_crop_layer(
    "grid",
    prod[1, ],
    support,
    allocation = NULL
  )
  expect_equal(nrow(empty_grid), 0L)
  expect_identical(
    names(empty_grid),
    c(
      "year",
      "territory",
      "sub_territory",
      "crop",
      "manure_n_receptivity",
      "crop_area_ha"
    )
  )

  # Restricted provenance propagates at polity and grid from all inputs.
  pol_r <- whep:::.n_manure_crop_layer(
    "polity",
    whep::whep_carry_access(prod, src)
  )
  grd_rp <- suppressMessages(whep:::.n_manure_crop_layer(
    "grid",
    whep::whep_carry_access(prod, src),
    support,
    alloc
  ))
  grd_rs <- suppressMessages(whep:::.n_manure_crop_layer(
    "grid",
    prod,
    whep::whep_carry_access(support, src),
    alloc
  ))
  alloc_r <- alloc
  alloc_r$weights <- whep::whep_carry_access(alloc_r$weights, src)
  grd_rw <- suppressMessages(whep:::.n_manure_crop_layer(
    "grid",
    prod,
    support,
    alloc_r
  ))
  expect_identical(whep::whep_data_access(pol_r), "restricted")
  expect_identical(whep::whep_data_access(grd_rp), "restricted")
  expect_identical(whep::whep_data_access(grd_rs), "restricted")
  expect_identical(whep::whep_data_access(grd_rw), "restricted")

  # Non-list allocation aborts cleanly with cli error.
  expect_error(
    whep:::.n_manure_crop_layer("grid", prod, support, allocation = "bad"),
    class = "rlang_error"
  )

  # Non-finite lon/lat in weights must abort rather than emit "NA_50.25".
  alloc_na_coord <- alloc
  alloc_na_coord$weights$lon[1] <- NA_real_
  expect_error(
    whep:::.n_manure_crop_layer("grid", prod, support, alloc_na_coord),
    class = "rlang_error"
  )

  # Duplicate cell rows in weights must abort instead of fanning out cells.
  alloc_dup <- alloc
  alloc_dup$weights <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
    10.25, 50.25, area,       15L,             2010L, 15000,         0.5,
    10.25, 50.25, area,       15L,             2010L, 15000,         0.5
  )
  expect_error(
    whep:::.n_manure_crop_layer("grid", prod, support, alloc_dup),
    class = "rlang_error"
  )

  # NA item_prod_code in weights is rejected up front by .crop_allocation_check(),
  # and non-integer crop codes in production never phantom-join valid weights.
  prod_nonint <- dplyr::mutate(prod, item_prod_code = c("960", "not_int"))
  alloc_na_item <- alloc
  alloc_na_item$weights <- dplyr::mutate(
    alloc_na_item$weights,
    item_prod_code = NA_integer_
  )
  expect_error(
    whep:::.n_manure_crop_layer("grid", prod_nonint, support, alloc_na_item),
    class = "whep_crop_allocation"
  )
  joined_nonint <- suppressMessages(
    whep:::.n_manure_crop_layer("grid", prod_nonint, support, alloc)
  )
  expect_equal(nrow(joined_nonint), 0L)
})

test_that(".n_report_unplaced_crop_area clamps FP dust and guards non-finite", {
  nat <- tibble::tibble(crop_area_ha = 20000)
  dust <- tibble::tibble(crop_area_ha = 20000 + 1e-11)
  msgs <- testthat::capture_messages(
    whep:::.n_report_unplaced_crop_area(nat, dust)
  )
  expect_length(msgs, 1L)
  expect_false(grepl("-", msgs[[1L]], fixed = TRUE))
  expect_true(grepl("0%", msgs[[1L]], fixed = TRUE))

  expect_error(
    whep:::.n_report_unplaced_crop_area(
      nat,
      tibble::tibble(crop_area_ha = NA_real_)
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.n_report_unplaced_crop_area(
      nat,
      tibble::tibble(crop_area_ha = 25000)
    ),
    class = "rlang_error"
  )
})

test_that(".n_manure_methods validates nested disposal_method and list inputs", {
  expect_error(
    whep:::.n_manure_methods(
      list(methods = list(allocation = list(disposal_method = "bogus")))
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.n_manure_methods("bad"),
    class = "rlang_error"
  )
  expect_error(
    whep:::.n_manure_methods(tibble::tibble(a = 1L)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.n_manure_methods(list(methods = "bad")),
    class = "rlang_error"
  )
  expect_error(
    whep:::.n_manure_methods(list(methods = list(allocation = "bad"))),
    class = "rlang_error"
  )
})
