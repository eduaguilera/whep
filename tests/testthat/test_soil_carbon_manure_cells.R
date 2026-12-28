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

# --- Hardened offline invariants and edge cases -------------------------------

testthat::test_that("cell manure placement conserves C and N mass, is area-scale invariant, and order-invariant", {
  # Multi-polity, multi-year, multi-cell, multi-crop fixture exercising:
  # direct match, in-cell spread, in-polity spread, and dropped (no-cropland polity).
  cell_area <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    -3.75,  40.25,  "ESP-1800-2025", "15",            2019L, 30,
    -3.75,  40.25,  "ESP-1800-2025", "27",            2019L, 10,
    -3.25,  40.25,  "ESP-1800-2025", "15",            2019L, 20,
    -3.25,  40.25,  "ESP-1800-2025", "27",            2019L, 40,
    -3.75,  40.25,  "ESP-1800-2025", "15",            2020L, 60,
    -3.25,  40.25,  "ESP-1800-2025", "27",            2020L, 40,
    2.25,   48.75,  "FRA-1945-2025", "15",            2020L, 50
  )
  applied <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,   ~crop,        ~applied_n, ~applied_c, ~over_cap,
    2019L, "ESP-1800-2025", "-3.75_40.25",  "Cropland",  "15",         2.0,        20,         FALSE,
    2019L, "ESP-1800-2025", "-3.75_40.25",  "Cropland",  "15",         0.5,        5,          FALSE,
    2019L, "ESP-1800-2025", "-3.75_40.25",  "Cropland",  NA_character_,1.2,        12,         TRUE,
    2019L, "ESP-1800-2025", "-1.25_39.25",  "Cropland",  NA_character_,1.0,        10,         FALSE,
    2020L, "ESP-1800-2025", "-3.75_40.25",  "Cropland",  "15",         3.0,        30,         FALSE,
    2020L, "FRA-1945-2025", "2.25_48.75",   "Cropland",  "15",         4.0,        40,         FALSE,
    2020L, "AUT-1919-2025", "15.25_47.25",  "Cropland",  NA_character_,1.5,        15,         TRUE,
    2020L, "ESP-1800-2025", "-3.75_40.25",  "Grassland", NA_character_,9.0,        90,         FALSE,
    2020L, "ESP-1800-2025", "-3.75_40.25",  NA_character_,NA_character_,5.0,       50,         FALSE
  )

  placed <- whep:::.sci_place_cell_manure(applied, cell_area)
  crop_in <- applied[
    !is.na(applied$land_use) & applied$land_use == "Cropland",
  ]

  # Exact total C and N mass conservation: placed + dropped == total cropland input.
  testthat::expect_equal(
    sum(placed$rows$c_mass_mg) + sum(placed$dropped$c_mass_mg),
    sum(crop_in$applied_c),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(placed$rows$n_mass_mg) + sum(placed$dropped$n_mass_mg),
    sum(crop_in$applied_n),
    tolerance = 1e-12
  )
  testthat::expect_true(all(placed$rows$input_type == "manure"))

  # Per-(polity_code, year) conservation across both placed and dropped streams.
  in_by_py <- crop_in |>
    dplyr::summarise(
      c_in = sum(.data$applied_c),
      n_in = sum(.data$applied_n),
      .by = c("territory", "year")
    ) |>
    dplyr::rename(polity_code = "territory")
  out_by_py <- dplyr::bind_rows(
    dplyr::select(placed$rows, "polity_code", "year", "c_mass_mg", "n_mass_mg"),
    dplyr::select(
      placed$dropped,
      "polity_code",
      "year",
      "c_mass_mg",
      "n_mass_mg"
    )
  ) |>
    dplyr::summarise(
      c_out = sum(.data$c_mass_mg),
      n_out = sum(.data$n_mass_mg),
      .by = c("polity_code", "year")
    )
  cmp_py <- dplyr::inner_join(
    in_by_py,
    out_by_py,
    by = c("polity_code", "year")
  )
  testthat::expect_equal(nrow(cmp_py), nrow(in_by_py))
  testthat::expect_equal(cmp_py$c_out, cmp_py$c_in, tolerance = 1e-12)
  testthat::expect_equal(cmp_py$n_out, cmp_py$n_in, tolerance = 1e-12)

  # Uniform area scaling invariance: multiplying all crop_area_ha by k leaves
  # placed C and N mass per cell-crop unchanged while scaling density by 1/k.
  k_scale <- 4.5
  ca_scaled <- dplyr::mutate(
    cell_area,
    crop_area_ha = .data$crop_area_ha * k_scale
  )
  placed_sc <- whep:::.sci_place_cell_manure(applied, ca_scaled)
  agg_rows <- function(df) {
    df |>
      dplyr::summarise(
        c_mass = sum(.data$c_mass_mg),
        n_mass = sum(.data$n_mass_mg),
        area_ha = dplyr::first(.data$crop_area_ha),
        .by = c("lon", "lat", "polity_code", "item_prod_code", "year")
      ) |>
      dplyr::arrange(
        .data$year,
        .data$polity_code,
        .data$lon,
        .data$lat,
        .data$item_prod_code
      )
  }
  a_ref <- agg_rows(placed$rows)
  a_sc <- agg_rows(placed_sc$rows)
  testthat::expect_equal(a_sc$c_mass, a_ref$c_mass, tolerance = 1e-12)
  testthat::expect_equal(a_sc$n_mass, a_ref$n_mass, tolerance = 1e-12)
  testthat::expect_equal(
    a_sc$c_mass / a_sc$area_ha,
    (a_ref$c_mass / a_ref$area_ha) / k_scale,
    tolerance = 1e-12
  )

  # Row-order invariance and determinism.
  rev_df <- function(x) x[rev(seq_len(nrow(x))), , drop = FALSE]
  placed_rev <- whep:::.sci_place_cell_manure(
    rev_df(applied),
    rev_df(cell_area)
  )
  testthat::expect_equal(agg_rows(placed_rev$rows), a_ref, tolerance = 1e-12)
  testthat::expect_equal(
    sum(placed_rev$dropped$c_mass_mg),
    sum(placed$dropped$c_mass_mg),
    tolerance = 1e-12
  )

  # Additivity: duplicate applied rows on same cell-crop sum identically to pre-summed input.
  applied_merged <- applied |>
    dplyr::mutate(
      applied_c = dplyr::if_else(
        .data$year == 2019L & .data$crop %in% "15" & .data$applied_c == 20,
        25,
        .data$applied_c
      ),
      applied_n = dplyr::if_else(
        .data$year == 2019L & .data$crop %in% "15" & .data$applied_n == 2.0,
        2.5,
        .data$applied_n
      )
    ) |>
    dplyr::filter(!(.data$year == 2019L & .data$applied_c == 5))
  placed_m <- whep:::.sci_place_cell_manure(applied_merged, cell_area)
  testthat::expect_equal(agg_rows(placed_m$rows), a_ref, tolerance = 1e-12)
})

testthat::test_that(".sci_manure_cell_area conserves FAOSTAT area and handles NULL/0-row/non-finite edge cases", {
  weights <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,    ~item_prod_code, ~area_weight, ~crop_area_ha,
    -3.75,  40.25, "ESP-1800-2025", "15",            0.65,         65,
    -3.25,  40.25, "ESP-1800-2025", "15",            0.35,         35,
    -3.75,  40.25, "ESP-1800-2025", "27",            1.00,         20
  )
  ha <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
    "ESP-1800-2025", "15",            2020L, 250,
    "ESP-1800-2025", "44",            2020L, 999
  )

  # Renormalised cell areas sum exactly to faostat_area_ha; unmatched crop 27 is dropped.
  ca <- whep:::.sci_manure_cell_area(weights, 2020L, ha)
  testthat::expect_identical(unique(ca$item_prod_code), "15")
  testthat::expect_equal(sum(ca$crop_area_ha), 250, tolerance = 1e-12)
  testthat::expect_equal(ca$crop_area_ha, c(250 * 0.65, 250 * 0.35))

  # NULL or 0-row harvested_area retains raw weights$crop_area_ha unchanged.
  ca_null <- whep:::.sci_manure_cell_area(weights, 2020L, NULL)
  ca_0ha <- whep:::.sci_manure_cell_area(weights, 2020L, ha[0L, ])
  testthat::expect_equal(ca_null$crop_area_ha, weights$crop_area_ha)
  testthat::expect_equal(ca_0ha$crop_area_ha, weights$crop_area_ha)

  # 0-row weights yields 0-row cell_area with exact schema.
  ca_0w <- whep:::.sci_manure_cell_area(weights[0L, ], 2020L, ha)
  testthat::expect_identical(nrow(ca_0w), 0L)
  testthat::expect_named(
    ca_0w,
    c("lon", "lat", "polity_code", "item_prod_code", "year", "crop_area_ha")
  )

  # Non-positive / NA / Inf faostat_area_ha rows are filtered out cleanly.
  ha_bad <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
    "ESP-1800-2025", "15",            2020L, 0,
    "ESP-1800-2025", "27",            2020L, -10,
    "ESP-1800-2025", "44",            2020L, NA_real_,
    "ESP-1800-2025", "56",            2020L, Inf
  )
  ca_bad <- whep:::.sci_manure_cell_area(weights, 2020L, ha_bad)
  testthat::expect_identical(nrow(ca_bad), 0L)

  # NA year in harvested_area aborts loudly via .crop_alloc_table_years().
  ha_nayr <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year,      ~faostat_area_ha,
    "ESP-1800-2025", "15",            2020L,      100,
    "ESP-1800-2025", "27",            NA_integer_, 50
  )
  testthat::expect_error(whep:::.sci_manure_cell_area(weights, 2020L, ha_nayr))

  # Invalid polity_code values (empty string or non-character) abort with class.
  testthat::expect_error(
    whep:::.sci_manure_cell_area(
      dplyr::mutate(weights, polity_code = ""),
      2020L,
      NULL
    ),
    class = "whep_invalid_polity_key"
  )
  testthat::expect_error(
    whep:::.sci_manure_cell_area(
      dplyr::mutate(weights, polity_code = 203L),
      2020L,
      NULL
    ),
    class = "whep_invalid_polity_key"
  )

  # Restricted harvested_area alone propagates restricted provenance (non-empty and 0-row).
  ha_res <- whep:::.mark_restricted_derived(ha)
  testthat::expect_identical(
    whep::whep_data_access(whep:::.sci_manure_cell_area(
      weights,
      2020L,
      ha_res
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.sci_manure_cell_area(weights[0L, ], 2020L, ha_res)
    ),
    "restricted"
  )
  testthat::expect_identical(whep::whep_data_access(ca), "unknown")
})

testthat::test_that("edge cases: 0-row applied/cell_area, optional columns, NA values, validation, reporting, and mocks", {
  ca <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    0.25,  0.25,  "ESP-1800-2025", "15",            2020L, 40
  )
  app_min <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_c,
    2020L, "ESP-1800-2025", "0.25_0.25",    "Cropland", "15",  25
  )

  # Optional applied_n and over_cap absent: n_mass_mg stays NA_real_, over_cap empty.
  pl_min <- whep:::.sci_place_cell_manure(app_min, ca)
  testthat::expect_equal(pl_min$rows$c_mass_mg, 25)
  testthat::expect_true(is.na(pl_min$rows$n_mass_mg))
  testthat::expect_identical(nrow(pl_min$over_cap), 0L)
  testthat::expect_true(all(
    c("applied_n", "over_cap") %in% names(pl_min$over_cap)
  ))

  # 0-row applied + non-empty cell_area, and non-empty applied + 0-row cell_area.
  pl_0a <- whep:::.sci_place_cell_manure(app_min[0L, ], ca)
  testthat::expect_identical(nrow(pl_0a$rows), 0L)
  testthat::expect_identical(nrow(pl_0a$dropped), 0L)

  pl_0c <- whep:::.sci_place_cell_manure(app_min, ca[0L, ])
  testthat::expect_identical(nrow(pl_0c$rows), 0L)
  testthat::expect_equal(sum(pl_0c$dropped$c_mass_mg), 25)

  # NA applied_c is dropped by na.rm = TRUE while NA applied_n propagates NA,
  # and over_cap = NA is not booked as over_cap.
  app_na <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_n, ~applied_c, ~over_cap,
    2020L, "ESP-1800-2025", "0.25_0.25",    "Cropland", "15",  NA_real_,   NA_real_,   NA,
    2020L, "ESP-1800-2025", "0.25_0.25",    "Cropland", "15",  2.0,        15,         FALSE
  )
  pl_na <- whep:::.sci_place_cell_manure(app_na, ca)
  testthat::expect_equal(pl_na$rows$c_mass_mg, 15)
  testthat::expect_true(is.na(pl_na$rows$n_mass_mg))
  testthat::expect_identical(nrow(pl_na$over_cap), 0L)

  # Single-year vs multi-year .sci_resolve_terr_polity() parity + empty input.
  testthat::expect_identical(
    whep:::.sci_resolve_terr_polity(character(0L), integer(0L)),
    character(0L)
  )
  p_single <- whep:::.sci_resolve_terr_polity(
    c("203", "ESP-1800-2025"),
    c(2020L, 2020L)
  )
  p_multi <- whep:::.sci_resolve_terr_polity(
    c("203", "ESP-1800-2025", "203"),
    c(2020L, 2020L, 2019L)
  )
  testthat::expect_identical(p_single, p_multi[1L:2L])

  # .sci_check_cell_manure accepts reporting_polity_code & 0-row polity_code,
  # keeps data.table inputs immutable, and aborts on missing columns / NA sub_territory.
  m_rpc <- tibble::tribble(
    ~year, ~reporting_polity_code, ~sub_territory,
    2020L, "ESP-1800-2025",        "0.25_0.25"
  )
  testthat::expect_identical(
    whep:::.sci_check_cell_manure(m_rpc)$territory,
    "ESP-1800-2025"
  )
  m_0pol <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    sub_territory = character()
  )
  testthat::expect_true(
    "territory" %in% names(whep:::.sci_check_cell_manure(m_0pol))
  )
  m_dt <- data.table::data.table(
    year = 2020L,
    polity_code = "ESP-1800-2025",
    sub_territory = "0.25_0.25"
  )
  m_dt_snap <- data.table::copy(m_dt)
  invisible(whep:::.sci_check_cell_manure(m_dt))
  testthat::expect_identical(m_dt, m_dt_snap)
  testthat::expect_error(whep:::.sci_check_cell_manure("not_a_df"))
  testthat::expect_error(whep:::.sci_check_cell_manure(
    tibble::tibble(year = 2020L, territory = "ESP-1800-2025")
  ))
  testthat::expect_error(
    whep:::.sci_check_cell_manure(
      tibble::tibble(
        year = 2020L,
        territory = "ESP-1800-2025",
        sub_territory = NA_character_
      )
    ),
    class = "whep_sci_manure_grain_mismatch"
  )

  # .sci_year_cell_manure returns NULL under "crop_area", ignores NA years,
  # and propagates restricted provenance from manure.
  w_p <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~area_weight, ~crop_area_ha,
    0.25, 0.25, "ESP-1800-2025", "15",            1,            40
  )
  d_crop <- list(manure_placement = "crop_area")
  testthat::expect_null(whep:::.sci_year_cell_manure(2020L, d_crop, w_p))

  m_restr <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year,       ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_n, ~applied_c, ~over_cap,
    2020L,       "ESP-1800-2025", "0.25_0.25",    "Cropland", "15",  2,          20,         FALSE,
    NA_integer_, "ESP-1800-2025", "0.25_0.25",    "Cropland", "15",  9,          90,         FALSE
  ))
  d_live <- list(
    manure_placement = "livestock",
    harvested_area = NULL,
    cell_manure = list(manure = m_restr)
  )
  yr_res <- whep:::.sci_year_cell_manure(2020L, d_live, w_p)
  testthat::expect_equal(sum(yr_res$rows$c_mass_mg), 20)
  for (nm in c("rows", "over_cap", "reallocated", "dropped")) {
    testthat::expect_identical(
      whep::whep_data_access(yr_res[[nm]]),
      "restricted"
    )
    testthat::expect_null(attr(yr_res[[nm]], ".internal.selfref"))
  }

  # Restricted provenance from applied alone (public cell_area), including 0-row/grassland-only.
  app_r <- whep:::.mark_restricted_derived(app_min)
  pl_ar <- whep:::.sci_place_cell_manure(app_r, ca)
  testthat::expect_identical(whep::whep_data_access(pl_ar$rows), "restricted")
  pl_ar0 <- whep:::.sci_place_cell_manure(
    whep:::.mark_restricted_derived(app_min[0L, ]),
    ca
  )
  testthat::expect_identical(whep::whep_data_access(pl_ar0$rows), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(pl_ar0$over_cap),
    "restricted"
  )

  # .sci_report_cell_manure emits targeted messages/warnings only for > 0 totals.
  testthat::expect_no_message(
    testthat::expect_no_warning(
      whep:::.sci_report_cell_manure(list(
        list(
          over_cap = tibble::tibble(applied_c = 0),
          reallocated = tibble::tibble(c_mass_mg = 0),
          dropped = tibble::tibble(
            polity_code = character(),
            c_mass_mg = numeric()
          )
        )
      ))
    )
  )
  testthat::expect_message(
    whep:::.sci_report_cell_manure(list(
      list(over_cap = tibble::tibble(applied_c = 12))
    )),
    class = "whep_sci_manure_over_cap_kept"
  )
  testthat::expect_message(
    whep:::.sci_report_cell_manure(list(
      list(reallocated = tibble::tibble(c_mass_mg = 8))
    )),
    class = "whep_sci_manure_reallocated"
  )
  testthat::expect_warning(
    whep:::.sci_report_cell_manure(list(
      list(
        dropped = tibble::tibble(
          polity_code = c("FRA-1945-2025", "AUT-1919-2025"),
          c_mass_mg = c(4, 6)
        )
      )
    )),
    "AUT-1919-2025",
    class = "whep_sci_manure_no_cropland"
  )

  # Mocked external readers in .sci_cell_manure_inputs() and .sci_cell_intake().
  seen <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    get_primary_production = function(years) {
      seen$prod_years <- years
      tibble::tibble(year = years)
    },
    get_wide_cbs = function(years) {
      seen$cbs_years <- years
      tibble::tibble(year = years)
    },
    .local_run_context = function(method, scenario, production, cbs) {
      seen$ctx_method <- method
      seen$ctx_scenario <- scenario
      list(production = production, cbs = cbs)
    },
    .local_year_engine = function(yr, ctx, country_grid) {
      seen$eng_yr <- yr
      list(result = tibble::tibble(year = yr, intake_dm_t = 42))
    },
    .package = "whep"
  )
  inp <- whep:::.sci_cell_manure_inputs(
    list(manure = NULL),
    years = 2019L:2020L
  )
  testthat::expect_identical(seen$prod_years, 2019L:2020L)
  testthat::expect_identical(seen$cbs_years, 2019L:2020L)
  testthat::expect_identical(seen$ctx_method, "ipcc")
  testthat::expect_identical(seen$ctx_scenario, "historical")
  intake_out <- whep:::.sci_cell_intake(2020L, inp$intake_ctx, NULL)
  testthat::expect_identical(seen$eng_yr, 2020L)
  testthat::expect_equal(intake_out$intake_dm_t, 42)
})

testthat::test_that("BUG-SCM-1: zero-area cropland cells never produce NaN C/N mass", {
  ca_zero <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    0.25, 0.25, "ESP-1800-2025", "15",            2020L, 0,
    0.75, 0.25, "ESP-1800-2025", "15",            2020L, 100
  )
  app_zero <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop,         ~applied_n, ~applied_c, ~over_cap,
    2020L, "ESP-1800-2025", "0.25_0.25",    "Cropland", NA_character_, 1,          10,         TRUE
  )
  pl_zero <- whep:::.sci_place_cell_manure(app_zero, ca_zero)
  testthat::expect_true(all(is.finite(pl_zero$rows$c_mass_mg)))
  testthat::expect_true(all(is.finite(pl_zero$rows$n_mass_mg)))
  testthat::expect_equal(pl_zero$rows$lon, 0.75)
  testthat::expect_equal(pl_zero$rows$c_mass_mg, 10, tolerance = 1e-12)
  testthat::expect_equal(pl_zero$rows$n_mass_mg, 1, tolerance = 1e-12)

  app_zero_dir <- dplyr::mutate(app_zero, crop = "15")
  pl_zdir <- whep:::.sci_place_cell_manure(app_zero_dir, ca_zero)
  testthat::expect_equal(pl_zdir$rows$lon, 0.75)
  testthat::expect_equal(pl_zdir$rows$c_mass_mg, 10, tolerance = 1e-12)

  ca_all0 <- dplyr::mutate(ca_zero, crop_area_ha = 0)
  pl_all0 <- whep:::.sci_place_cell_manure(app_zero, ca_all0)
  testthat::expect_identical(nrow(pl_all0$rows), 0L)
  testthat::expect_equal(sum(pl_all0$dropped$c_mass_mg), 10, tolerance = 1e-12)

  sp_zero <- whep:::.sci_spread_manure(
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      polity_code = "ESP-1800-2025",
      year = 2020L,
      c_mass_mg = 10,
      n_mass_mg = 1
    ),
    ca_zero,
    by = c("lon", "lat", "polity_code", "year")
  )
  testthat::expect_identical(nrow(sp_zero$rows), 0L)
  testthat::expect_equal(sp_zero$unplaced$c_mass_mg, 10, tolerance = 1e-12)
})

testthat::test_that("BUG-SCM-2: reallocated excludes dropped manure and reporting is disjoint", {
  ca_esp <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    0.25, 0.25, "ESP-1800-2025", "15",            2020L, 100
  )
  app_aut <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop,         ~applied_n, ~applied_c, ~over_cap,
    2020L, "AUT-1919-2025", "5.25_0.25",    "Cropland", NA_character_, 1,          10,         TRUE
  )
  pl_aut <- whep:::.sci_place_cell_manure(app_aut, ca_esp)
  testthat::expect_equal(sum(pl_aut$rows$c_mass_mg), 0)
  testthat::expect_equal(sum(pl_aut$reallocated$c_mass_mg), 0)
  testthat::expect_equal(sum(pl_aut$dropped$c_mass_mg), 10)
  testthat::expect_no_message(
    testthat::expect_warning(
      whep:::.sci_report_cell_manure(list(
        list(
          reallocated = pl_aut$reallocated,
          dropped = pl_aut$dropped
        )
      )),
      class = "whep_sci_manure_no_cropland"
    ),
    class = "whep_sci_manure_reallocated"
  )

  app_mix <- dplyr::bind_rows(
    tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~land_use,  ~crop,         ~applied_n, ~applied_c, ~over_cap,
      2020L, "ESP-1800-2025", "5.25_0.25",    "Cropland", NA_character_, 0.7,        7,          FALSE
    ),
    app_aut
  )
  pl_mix <- whep:::.sci_place_cell_manure(app_mix, ca_esp)
  testthat::expect_equal(sum(pl_mix$rows$c_mass_mg), 7, tolerance = 1e-12)
  testthat::expect_equal(
    sum(pl_mix$reallocated$c_mass_mg),
    7,
    tolerance = 1e-12
  )
  testthat::expect_equal(sum(pl_mix$dropped$c_mass_mg), 10, tolerance = 1e-12)
})

testthat::test_that("BUG-SCM-3: integer item_prod_code joins cleanly in cell area and placement", {
  w_int <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    area_weight = 1,
    crop_area_ha = 30
  )
  ha_int <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2020L,
    faostat_area_ha = 80
  )
  ca_int <- whep:::.sci_manure_cell_area(w_int, 2020L, ha_int)
  testthat::expect_identical(ca_int$item_prod_code, "15")
  testthat::expect_equal(ca_int$crop_area_ha, 80, tolerance = 1e-12)

  ca_int_raw <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    0.25, 0.25, "ESP-1800-2025", 15L,             2020L, 100
  )
  app_esp <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_n, ~applied_c, ~over_cap,
    2020L, "ESP-1800-2025", "0.25_0.25",    "Cropland", "15",  2,          20,         FALSE
  )
  pl_int <- whep:::.sci_place_cell_manure(app_esp, ca_int_raw)
  testthat::expect_equal(sum(pl_int$rows$c_mass_mg), 20, tolerance = 1e-12)
})

testthat::test_that("BUG-SCM-4: duplicate keys in cell_area or harvested_area abort loudly", {
  app_esp <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_n, ~applied_c, ~over_cap,
    2020L, "ESP-1800-2025", "0.25_0.25",    "Cropland", "15",  2,          20,         FALSE
  )
  ca_dup <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    0.25, 0.25, "ESP-1800-2025", "15",            2020L, 30,
    0.25, 0.25, "ESP-1800-2025", "15",            2020L, 30
  )
  testthat::expect_error(
    whep:::.sci_place_cell_manure(app_esp, ca_dup),
    class = "whep_sci_duplicate_keys"
  )
  w_chr <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    area_weight = 1,
    crop_area_ha = 30
  )
  ha_dup <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
    "ESP-1800-2025", "15",            2020L, 100,
    "ESP-1800-2025", "15",            2020L, 100
  )
  testthat::expect_error(
    whep:::.sci_manure_cell_area(w_chr, 2020L, ha_dup),
    class = "whep_sci_duplicate_keys"
  )
})

testthat::test_that(".sci_manure_cell_area and .sci_place_cell_manure preserve keyed DT immutability and zero-area re-indexing (#390)", {
  w_dt <- data.table::data.table(
    lon = c(-3.75, -3.25),
    lat = c(40.25, 40.25),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod_code = c("15", "15"),
    crop_area_ha = c(30, 10),
    area_weight = c(0.75, 0.25)
  )
  data.table::setkeyv(w_dt, c("polity_code", "item_prod_code"))
  w_dt_snap <- data.table::copy(w_dt)
  w_dt_r <- whep:::.mark_restricted_derived(w_dt)
  ha <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2020L,
    faostat_area_ha = 100
  )
  ca_key_unres <- whep:::.sci_manure_cell_area(w_dt, 2020L, ha)
  ca_key <- whep:::.sci_manure_cell_area(w_dt_r, 2020L, ha)
  ca_tbl <- whep:::.sci_manure_cell_area(
    tibble::as_tibble(w_dt_snap),
    2020L,
    ha
  )
  testthat::expect_identical(ca_key_unres, ca_tbl)
  testthat::expect_identical(whep::whep_data_access(ca_key), "restricted")
  testthat::expect_identical(names(w_dt), names(w_dt_snap))
  testthat::expect_identical(as.list(w_dt), as.list(w_dt_snap))
  testthat::expect_null(attr(ca_key, ".internal.selfref"))

  # Empty faostat year and NULL harvested_area on fast keyed DT path.
  ca_empty <- whep:::.sci_manure_cell_area(w_dt_r, 2021L, ha)
  testthat::expect_identical(nrow(ca_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(ca_empty), "restricted")
  ca_noha <- whep:::.sci_manure_cell_area(w_dt_r, 2020L, NULL)
  testthat::expect_equal(ca_noha$crop_area_ha, c(30, 10))

  # Zero-area rows filtered after .sci_index_check_unique still re-index cleanly.
  ca_with_zero <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    -3.75, 40.25, "ESP-1800-2025", "15",            2020L, 75,
    -3.25, 40.25, "ESP-1800-2025", "15",            2020L, 0
  )
  app <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_n, ~applied_c, ~over_cap,
    2020L, "ESP-1800-2025", "-3.25_40.25",  "Cropland", "15",  1,          10,         FALSE
  )
  pl <- whep:::.sci_place_cell_manure(app, ca_with_zero)
  testthat::expect_equal(sum(pl$rows$c_mass_mg), 10)
  testthat::expect_identical(pl$rows$lon, -3.75)
})
