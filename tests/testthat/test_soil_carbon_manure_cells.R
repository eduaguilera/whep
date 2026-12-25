# Cropland manure carbon placed on the cells where the livestock are
# (whep#1307). Offline: every input is injected, and the one reader the
# turnkey path would call (the cell-grain feed intake) is mocked.

.smc_grid <- function() {
  # Two cells of polity 1. Crop 15: 30 ha in A, 10 ha in B; crop 27: 5 ha in
  # A, 15 ha in B.
  list(
    country_grid = tibble::tribble(
      ~lon, ~lat, ~area_code, ~cell_area_frac,
      0.25, 0.25, 1L, 1,
      0.75, 0.25, 1L, 1
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction, ~crop_area_ha,
      0.25, 0.25, "15", 0.75, 30,
      0.75, 0.25, "15", 0.25, 10,
      0.25, 0.25, "27", 0.25, 5,
      0.75, 0.25, "27", 0.75, 15
    )
  )
}

.smc_npp <- function() {
  tibble::tribble(
    ~area_code, ~item_prod_code, ~year,
    ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t,
    1L, "15", 2020L, 60, 40, 0,
    1L, "27", 2020L, 30, 10, 0
  )
}

# A cell-grain `applied` stream, the shape build_livestock_nutrient_flows()
# returns at "subnational": the herds are in cell A, whose crops take what
# their cap allows; the rest is trucked to cell B and lands there with no crop
# (within B's room), and what no cell had room for is over-applied on A, also
# with no crop.
.smc_cell_manure <- function() {
  tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~source_stream,
    ~applied_n, ~applied_c, ~over_cap,
    2020L, "1", "0.25_0.25", "Cropland", "15", "collected", 2, 20, FALSE,
    2020L, "1", "0.25_0.25", "Cropland", "27", "collected", 0.4, 4, FALSE,
    2020L, "1", "0.75_0.25", "Cropland", NA, "transported", 0.8, 8, FALSE,
    2020L, "1", "0.25_0.25", "Cropland", NA, "collected", 0.6, 6, TRUE,
    2020L, "1", "0.25_0.25", "Grassland", NA, "grazing", 5, 50, FALSE
  )
}

.smc_data <- function(manure = .smc_cell_manure()) {
  grid <- .smc_grid()
  list(
    npp = .smc_npp(),
    manure = manure,
    country_grid = grid$country_grid,
    crop_patterns = grid$crop_patterns,
    residue_humification = whep::residue_humification
  )
}

.smc_build <- function(data = .smc_data(), ...) {
  whep::build_soil_carbon_inputs(
    data = data,
    method_crop_weights = "static",
    method_unspatialized = "drop",
    ...
  )
}

.smc_manure_mass <- function(out) {
  out |>
    dplyr::mutate(manure_c = .data$manure_c_mgc_ha_yr * .data$crop_area_ha) |>
    dplyr::select(dplyr::any_of(c("lon", "lat")), "item_prod_code", "manure_c")
}

test_that("manure carbon lands on the cells its applied stream names", {
  out <- suppressWarnings(.smc_build(method_manure_placement = "livestock"))
  got <- .smc_manure_mass(out) |>
    dplyr::arrange(.data$lon, .data$item_prod_code)
  # Cell A keeps its own crops' manure plus the 6 t C over-applied there,
  # spread by area (30 and 5 of its 35 ha); cell B gets only the trucked
  # 8 t C, spread over its crops by area (10 and 15 of its 25 ha).
  testthat::expect_equal(got$lon, c(0.25, 0.25, 0.75, 0.75))
  testthat::expect_equal(got$item_prod_code, c("15", "27", "15", "27"))
  testthat::expect_equal(
    got$manure_c,
    c(20 + 6 * 30 / 35, 4 + 6 * 5 / 35, 8 * 10 / 25, 8 * 15 / 25)
  )
  testthat::expect_true(all(out$method_manure_placement == "livestock"))
})

test_that("crop-area placement spreads the same stream by crop area", {
  out <- suppressWarnings(.smc_build(method_manure_placement = "crop_area"))
  got <- .smc_manure_mass(out) |>
    dplyr::arrange(.data$lon, .data$item_prod_code)
  # Polity-crop totals (15: 20, 27: 4) gridded by each crop's area share.
  testthat::expect_equal(got$manure_c, c(15, 1, 5, 3))
  testthat::expect_true(all(out$method_manure_placement == "crop_area"))
})

test_that("each cell books the cropland manure the engine placed there", {
  stream <- .smc_cell_manure()
  out <- suppressWarnings(.smc_build(method_manure_placement = "livestock"))
  booked <- .smc_manure_mass(out) |>
    dplyr::summarise(c = sum(.data$manure_c), .by = c("lon", "lat"))
  # What the nitrogen balance books per cell from the same stream: every
  # Cropland row, over-cap ones included (R/n_balance_inputs.R,
  # .manure_to_n_inputs()).
  placed <- dplyr::filter(stream, .data$land_use == "Cropland")
  cell <- whep:::.parse_cell_id(placed$sub_territory)
  placed <- placed |>
    dplyr::mutate(lon = cell$lon, lat = cell$lat) |>
    dplyr::summarise(c = sum(.data$applied_c), .by = c("lon", "lat"))
  joined <- dplyr::inner_join(booked, placed, by = c("lon", "lat"))
  testthat::expect_equal(nrow(joined), 2L)
  testthat::expect_equal(joined$c.x, joined$c.y)
})

test_that("polity output sums the cell placements", {
  out <- suppressWarnings(.smc_build(
    resolution = "polity",
    method_manure_placement = "livestock"
  ))
  got <- .smc_manure_mass(out) |> dplyr::arrange(.data$item_prod_code)
  testthat::expect_equal(
    got$manure_c,
    c(20 + 8 * 10 / 25 + 6 * 30 / 35, 4 + 8 * 15 / 25 + 6 * 5 / 35)
  )
})

test_that("over-cap cropland manure is kept on its cell and reported", {
  testthat::expect_message(
    suppressWarnings(.smc_build(method_manure_placement = "livestock")),
    class = "whep_sci_manure_over_cap_kept"
  )
})

test_that("manure on a crop-less cell goes to its polity's cropland", {
  manure <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~source_stream,
    ~applied_n, ~applied_c, ~over_cap,
    2020L, "1", "0.25_0.25", "Cropland", "15", "collected", 2, 20, FALSE,
    2020L, "1", "5.25_0.25", "Cropland", NA, "collected", 1, 10, TRUE
  )
  testthat::expect_message(
    out <- suppressWarnings(.smc_build(
      data = .smc_data(manure),
      method_manure_placement = "livestock"
    )),
    class = "whep_sci_manure_reallocated"
  )
  got <- .smc_manure_mass(out) |>
    dplyr::summarise(c = sum(.data$manure_c), .by = "item_prod_code") |>
    dplyr::arrange(.data$item_prod_code)
  # The 10 t C follows the polity's crop area: 40 ha of crop 15, 20 of 27.
  testthat::expect_equal(got$c, c(20 + 10 * 40 / 60, 10 * 20 / 60))
})

test_that("manure in a polity with no cropland cell is dropped, loudly", {
  manure <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~source_stream,
    ~applied_n, ~applied_c, ~over_cap,
    2020L, "1", "0.25_0.25", "Cropland", "15", "collected", 2, 20, FALSE,
    2020L, "2", "5.25_0.25", "Cropland", NA, "collected", 1, 10, TRUE
  )
  testthat::expect_warning(
    out <- .smc_build(
      data = .smc_data(manure),
      method_manure_placement = "livestock"
    ),
    class = "whep_sci_manure_no_cropland"
  )
  testthat::expect_equal(sum(.smc_manure_mass(out)$manure_c), 20)
})

test_that("a national stream cannot be placed by livestock", {
  national <- dplyr::mutate(
    .smc_cell_manure(),
    sub_territory = NA_character_
  )
  testthat::expect_error(
    .smc_build(
      data = .smc_data(national),
      method_manure_placement = "livestock"
    ),
    class = "whep_sci_manure_grain_mismatch"
  )
})

test_that("the turnkey path builds manure from where the herds are", {
  # All the animals stand in cell B. The engine is the real one; only the
  # cell-grain intake reader is stubbed.
  intake <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_quality, ~intake_dm_t,
    2020L, "1", "0.75_0.25", "Cattle_milk", 2513L, "high_quality", 2,
    2020L, "1", "0.75_0.25", "Cattle_milk", NA, "grass", 6
  )
  testthat::local_mocked_bindings(
    .sci_cell_intake_context = function(years) list(),
    .sci_cell_intake = function(yr, ctx, country_grid) intake,
    .package = "whep"
  )
  data <- .smc_data()
  data$manure <- NULL
  out <- suppressWarnings(.smc_build(
    data = data,
    method_manure_placement = "livestock"
  ))
  by_cell <- .smc_manure_mass(out) |>
    dplyr::summarise(c = sum(.data$manure_c), .by = "lon")
  testthat::expect_gt(by_cell$c[by_cell$lon == 0.75], 0)
  testthat::expect_equal(by_cell$c[by_cell$lon == 0.25], 0)
})

test_that("the crop-area placement reports no cell manure", {
  # No year contributes a cell-manure row, so the bound tables have no columns.
  testthat::expect_no_warning(
    whep:::.sci_report_cell_manure(list(NULL, NULL))
  )
})

test_that("turnkey livestock placement avoids trace-cropland density blow-up", {
  # Herds sit on cell (0.25, 0.25) with 1e-9 ha of wheat; cell (10.25, 0.25)
  # is far beyond the 100 km transport radius and holds 1000 ha of wheat.
  intake <- tibble::tribble(
    ~year , ~territory , ~sub_territory , ~livestock_category ,
    ~item_cbs_code , ~feed_quality , ~intake_dm_t ,
    2020L , "1"        , "0.25_0.25"    , "Cattle_milk"       ,
    2513L          , "high_quality" , 200         ,
    2020L , "1"        , "0.25_0.25"    , "Cattle_milk"       ,
    NA_integer_    , "grass"        , 600
  )
  data <- list(
    npp = tibble::tribble(
      ~area_code , ~item_prod_code , ~year ,
      ~residue_soil_c_t , ~root_c_t , ~weed_npp_c_t ,
      1L , "15" , 2020L , 100 , 50 , 0
    ),
    manure = NULL,
    country_grid = tibble::tribble(
      ~lon  , ~lat , ~area_code , ~cell_area_frac ,
      0.25  , 0.25 , 1L         , 1               ,
      10.25 , 0.25 , 1L         , 1
    ),
    crop_patterns = tibble::tribble(
      ~lon  , ~lat , ~item_prod_code , ~harvest_fraction , ~crop_area_ha ,
      0.25  , 0.25 , "15"            , 1e-12             , 1e-9          ,
      10.25 , 0.25 , "15"            , 1                 , 1000
    ),
    residue_humification = whep::residue_humification
  )
  testthat::local_mocked_bindings(
    .sci_cell_intake_context = function(years) list(),
    .sci_cell_intake = function(yr, ctx, country_grid) intake,
    .package = "whep"
  )
  out <- suppressWarnings(.smc_build(
    data = data,
    method_manure_placement = "livestock"
  ))
  # Trace cell stays bounded by the 170 kg N/ha ceiling (well under 50 MgC/ha),
  # and the spilled manure lands on the far cell instead of blowing up.
  testthat::expect_lt(max(out$manure_c_mgc_ha_yr), 50)
  testthat::expect_gt(
    out$manure_c_mgc_ha_yr[out$lon == 10.25],
    0
  )
})

testthat::test_that("cell manure placement runs natively on polity_code with parity", {
  weights_area <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_prod_code, ~area_weight, ~crop_area_ha,
    0.25, 0.25, 203L, "15", 0.75, 30,
    0.75, 0.25, 203L, "15", 0.25, 10,
    0.25, 0.25, 203L, "27", 0.25, 5,
    0.75, 0.25, 203L, "27", 0.75, 15
  )
  weights_pol <- weights_area |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  ha_area <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~faostat_area_ha,
    203L, "15", 2020L, 80,
    203L, "27", 2020L, 40
  )
  ha_pol <- ha_area |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")

  ca_area <- whep:::.sci_manure_cell_area(weights_area, 2020L, ha_area)
  ca_pol <- whep:::.sci_manure_cell_area(weights_pol, 2020L, ha_pol)
  testthat::expect_true("polity_code" %in% names(ca_pol))
  testthat::expect_false("area_code" %in% names(ca_pol))
  testthat::expect_equal(ca_pol$crop_area_ha, ca_area$crop_area_ha)

  applied_area <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~source_stream,
    ~applied_n, ~applied_c, ~over_cap,
    2020L, "203", "0.25_0.25", "Cropland", "15", "collected", 2, 20, FALSE,
    2020L, "203", "0.25_0.25", "Cropland", "27", "collected", 0.4, 4, FALSE,
    2020L, "203", "0.75_0.25", "Cropland", NA, "transported", 0.8, 8, FALSE,
    2020L, "203", "0.25_0.25", "Cropland", NA, "collected", 0.6, 6, TRUE,
    2020L, "203", "5.25_0.25", "Cropland", NA, "collected", 1.0, 10, TRUE,
    2020L, "203", "0.25_0.25", "Grassland", NA, "grazing", 5, 50, FALSE
  )
  applied_pol <- dplyr::mutate(applied_area, territory = "ESP-1800-2025")

  placed_area <- whep:::.sci_place_cell_manure(applied_area, ca_area)
  placed_pol <- whep:::.sci_place_cell_manure(applied_pol, ca_pol)

  testthat::expect_true("polity_code" %in% names(placed_pol$rows))
  testthat::expect_false("area_code" %in% names(placed_pol$rows))

  # Mass conservation across direct + in-cell + in-polity placement
  tot_crop_c <- sum(
    applied_pol$applied_c[applied_pol$land_use == "Cropland"]
  )
  tot_crop_n <- sum(
    applied_pol$applied_n[applied_pol$land_use == "Cropland"]
  )
  testthat::expect_equal(sum(placed_pol$rows$c_mass_mg), tot_crop_c)
  testthat::expect_equal(sum(placed_pol$rows$n_mass_mg), tot_crop_n)

  # Exact numerical parity against area_code path
  sum_by_cell_crop <- function(df) {
    df |>
      dplyr::summarise(
        c_mass_mg = sum(.data$c_mass_mg),
        n_mass_mg = sum(.data$n_mass_mg),
        crop_area_ha = dplyr::first(.data$crop_area_ha),
        .by = c("lon", "lat", "item_prod_code", "year")
      ) |>
      dplyr::arrange(.data$lon, .data$lat, .data$item_prod_code)
  }
  testthat::expect_equal(
    sum_by_cell_crop(placed_pol$rows),
    sum_by_cell_crop(placed_area$rows),
    tolerance = 1e-12
  )

  # Boundary-1 resolution: legacy stringified territory + polity_code-only applied
  placed_mixed <- whep:::.sci_place_cell_manure(applied_area, ca_pol)
  testthat::expect_equal(
    sum_by_cell_crop(placed_mixed$rows),
    sum_by_cell_crop(placed_pol$rows),
    tolerance = 1e-12
  )
  applied_no_terr <- applied_pol |>
    dplyr::rename(polity_code = "territory") |>
    whep:::.sci_check_cell_manure()
  testthat::expect_identical(applied_no_terr$territory, applied_pol$territory)

  # Unplaced polity warning names polity_code
  dropped_only <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~source_stream,
    ~applied_n, ~applied_c, ~over_cap,
    2020L, "AUT-1919-2025", "5.25_0.25", "Cropland", NA, "collected", 1, 10, TRUE
  )
  placed_drop <- whep:::.sci_place_cell_manure(dropped_only, ca_pol)
  testthat::expect_warning(
    whep:::.sci_warn_manure_no_cropland(placed_drop$dropped),
    class = "whep_sci_manure_no_cropland"
  )
})

testthat::test_that("polity_room turnkey manure spillover runs natively on polity_code", {
  intake_pol <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_quality, ~intake_dm_t,
    2020L, "ESP-1800-2025", "0.25_0.25", "Cattle_milk", 2513L, "high_quality", 200,
    2020L, "ESP-1800-2025", "0.25_0.25", "Cattle_milk", NA_integer_, "grass", 600
  )
  cell_area_pol <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_prod_code, ~year, ~crop_area_ha,
    0.25, 0.25, "ESP-1800-2025", "15", 2020L, 1e-9,
    10.25, 0.25, "ESP-1800-2025", "15", 2020L, 1000
  )
  testthat::local_mocked_bindings(
    .sci_cell_intake = function(yr, ctx, country_grid) intake_pol,
    .package = "whep"
  )
  d <- list(cell_manure = list(intake_ctx = list()), country_grid = NULL)
  applied <- whep:::.sci_cell_applied(2020L, d, cell_area_pol)
  placed <- whep:::.sci_place_cell_manure(applied, cell_area_pol)

  testthat::expect_true("polity_code" %in% names(placed$rows))
  testthat::expect_false("area_code" %in% names(placed$rows))
  dens <- placed$rows |>
    dplyr::summarise(
      c_ha = sum(.data$c_mass_mg) / dplyr::first(.data$crop_area_ha),
      .by = c("lon", "lat")
    )
  testthat::expect_lt(max(dens$c_ha), 50)
  testthat::expect_gt(dens$c_ha[dens$lon == 10.25], 0)
})

testthat::test_that("cell manure helpers preserve dt immutability, access, and edge cases", {
  w_dt <- data.table::data.table(
    lon = c(0.25, 0.75),
    lat = c(0.25, 0.25),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod_code = c("15", "15"),
    area_weight = c(0.75, 0.25),
    crop_area_ha = c(30, 10)
  )
  ha_dt <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod_code = c("15", "15"),
    year = c(2019L, 2020L),
    faostat_area_ha = c(50, 80)
  )
  w_snap <- data.table::copy(w_dt)
  ha_snap <- data.table::copy(ha_dt)

  ca <- whep:::.sci_manure_cell_area(w_dt, 2020L, ha_dt)
  testthat::expect_identical(w_dt, w_snap)
  testthat::expect_identical(ha_dt, ha_snap)
  testthat::expect_null(attr(ca, ".internal.selfref"))
  testthat::expect_equal(ca$crop_area_ha, c(60, 20))

  # Absent requested year in non-empty harvested_area returns 0 rows
  ca_absent <- whep:::.sci_manure_cell_area(w_dt, 2021L, ha_dt)
  testthat::expect_identical(nrow(ca_absent), 0L)

  # Multi-year applied + caller data.table immutability + restricted provenance
  app_dt <- data.table::data.table(
    year = c(2019L, 2020L, 2020L),
    territory = c("203", "ESP-1800-2025", "ESP-1800-2025"),
    sub_territory = c("0.25_0.25", "0.25_0.25", "5.25_0.25"),
    land_use = c("Cropland", "Cropland", "Cropland"),
    crop = c("15", "15", NA_character_),
    applied_n = c(1, 2, 1),
    applied_c = c(10, 20, 8),
    over_cap = c(FALSE, FALSE, TRUE)
  )
  app_snap <- data.table::copy(app_dt)
  ca_dt <- data.table::as.data.table(ca)
  ca_snap <- data.table::copy(ca_dt)

  placed <- whep:::.sci_place_cell_manure(app_dt, ca_dt)
  testthat::expect_identical(app_dt, app_snap)
  testthat::expect_identical(ca_dt, ca_snap)
  testthat::expect_null(attr(placed$rows, ".internal.selfref"))
  testthat::expect_equal(sum(placed$rows$c_mass_mg), 28)
  testthat::expect_equal(sum(placed$dropped$c_mass_mg), 10)

  # Grassland-only applied returns empty kept/rows safely
  grass_only <- app_dt[1L]
  grass_only[, land_use := "Grassland"]
  empty_pl <- whep:::.sci_place_cell_manure(grass_only, ca_dt)
  testthat::expect_identical(nrow(empty_pl$rows), 0L)

  # Restricted provenance propagates through cell_area and place_cell_manure
  w_res <- tibble::as_tibble(w_dt) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  ca_res <- whep:::.sci_manure_cell_area(w_res, 2020L, tibble::as_tibble(ha_dt))
  testthat::expect_identical(whep::whep_data_access(ca_res), "restricted")
  pl_res <- whep:::.sci_place_cell_manure(tibble::as_tibble(app_dt), ca_res)
  testthat::expect_identical(whep::whep_data_access(pl_res$rows), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(pl_res$over_cap),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(pl_res$reallocated),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(pl_res$dropped),
    "restricted"
  )
})
