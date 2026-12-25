# build_n_loss_drivers(): the Meisinger and IMAGE-GNM leaching drivers.
# Offline: every layer is injected through `data` (helper_n_loss_drivers.R
# for the classes, the layers below for the rest).
#
# Cells A (9.25), B (9.75) and C (10.25) on 47.75 N, polity 79. LPJmL and the
# HWSD topsoil mass cover A and B only: C takes B's, 0.5 degrees of longitude
# away.

.nlx_years <- 2010L

.nlx_lpjml <- function(values) {
  tibble::tibble(
    lon = c(9.25, 9.75),
    lat = 47.75,
    year = .nlx_years,
    value = values
  )
}

.nlx_layers <- function() {
  list(
    lpjml_drainage = .nlx_lpjml(c(120, 300)),
    lpjml_runoff = .nlx_lpjml(c(200, 450)),
    soil_hydraulic = tibble::tribble(
      ~lon,  ~lat,  ~t_field, ~t_wilt, ~porosity,
      9.25,  47.75, 0.29,     0.14,    0.43,
      9.75,  47.75, 0.32,     0.12,    0.46,
      10.25, 47.75, 0.21,     0.09,    0.40
    ),
    soil_mass = tibble::tribble(
      ~lon, ~lat,  ~soil_mass_mg_ha, ~soc_obs_mgc_ha, ~method_soil_mass,
      9.25, 47.75, 4000,             60,              "measured",
      9.75, 47.75, 3600,             72,              "measured"
    ),
    carbon_balance = tibble::tribble(
      ~lon,  ~lat,  ~area_code, ~land_use,   ~year, ~stock_mgc_ha,
      ~c_input_mgc_ha, ~area_ha,
      9.25,  47.75, 79L,        "cropland",  2010L, 42,
      2,               80,
      9.75,  47.75, 79L,        "grassland", 2010L, 92,
      3,               500,
      9.75,  47.75, 79L,        "cropland",  2010L, 54,
      1.5,             20,
      10.25, 47.75, 79L,        "cropland",  2010L, 37,
      2.5,             40
    ),
    carbon_inputs = tibble::tribble(
      ~lon,  ~lat,  ~area_code, ~item_prod_code, ~year,
      ~total_c_input_mgc_ha_yr, ~crop_area_ha,
      9.25,  47.75, 79L,        56L,             2010L, 2.5, 80,
      9.25,  47.75, 79L,        27L,             2010L, 1.0, 10,
      9.75,  47.75, 79L,        27L,             2010L, 1.2, 15,
      10.25, 47.75, 79L,        56L,             2010L, 2.0, 40
    ),
    soil_texture_fao = tibble::tribble(
      ~lon, ~lat,  ~soil_texture_fao, ~method_soil_texture_fao,
      9.25, 47.75, "medium",          "hwsd_v1.2_fao3_clay_sand",
      9.75, 47.75, "fine",            "hwsd_v1.2_fao3_clay_sand"
    ),
    soil_drainage = tibble::tribble(
      ~lon,  ~lat,  ~soil_drainage_class,      ~method_soil_drainage,
      9.25,  47.75, "well_drained",            "hwsd_v1.2_drainage_code",
      9.75,  47.75, "moderately_well_drained", "hwsd_v1.2_drainage_code",
      10.25, 47.75, "poorly_drained",          "hwsd_v1.2_drainage_code"
    ),
    image_gnm_runoff = tibble::tribble(
      ~lon,  ~lat,  ~surface_runoff_fraction, ~slope_m_per_km,
      9.25,  47.75, 0.1,                      12,
      9.75,  47.75, 0.2,                      30,
      10.25, 47.75, 0.15,                     20
    )
  )
}

# The balance rows of helper_n_loss_drivers.R, with the item-less row's N
# moved to the crop: a row without a crop item carries no N.
.nlx_rows <- function() {
  rows <- .nld_rows()
  rows$n_input_t[is.na(rows$item_cbs_code)] <- 0
  rows
}

.nlx_build <- function(
  leaching,
  rows = .nlx_rows(),
  layers = .nlx_layers(),
  ...
) {
  suppressMessages(whep::build_n_loss_drivers(
    rows,
    window = "annual",
    data = c(.nld_inputs(.nlx_years), layers),
    methods = list(leaching = leaching, ...)
  ))$n_balance_leaching_drivers
}

.nlx_row <- function(tbl, lon, item, regime) {
  tbl[
    tbl$lon == lon &
      tbl$item_cbs_code %in% item &
      tbl$water_regime == regime,
  ]
}

testthat::test_that("the Meisinger table carries every driver it reads", {
  testthat::skip_if_not_installed("pointblank")
  out <- .nlx_build("meisinger_drainage")
  testthat::expect_identical(nrow(out), nrow(.nlx_rows()))
  needed <- c(
    "climate",
    "irrig_cat",
    "land_use",
    "c_input_t",
    "tillage",
    "som_share",
    "drainage_mm",
    "root_depth_cm",
    "soil_porosity",
    "soil_field_capacity"
  )
  out |>
    pointblank::expect_col_exists(dplyr::all_of(needed)) |>
    pointblank::expect_col_vals_not_null(dplyr::all_of(setdiff(
      needed,
      "c_input_t"
    ))) |>
    pointblank::expect_col_vals_in_set("tillage", "Tillage") |>
    pointblank::expect_col_vals_in_set("method_tillage", "constant_tillage") |>
    pointblank::expect_col_vals_in_set(
      "irrig_cat",
      c("Rainfed", "Irrigated")
    ) |>
    pointblank::expect_col_vals_in_set("land_use", c("Cropland", "Grassland"))
  testthat::expect_identical(
    out$irrig_cat == "Irrigated",
    out$water_regime == "irrigated"
  )
  testthat::expect_identical(
    out$climate,
    dplyr::if_else(out$moisture_regime == "wet", "ATL", "MED")
  )
  testthat::expect_identical(
    out$land_use == "Grassland",
    out$item_cbs_code %in% 3000L
  )
})

testthat::test_that("drainage is LPJmL's whole-cell seepage, nearest cell off grid", {
  out <- .nlx_build("meisinger_drainage")
  a <- out[out$lon == 9.25, ]
  testthat::expect_true(all(a$drainage_mm == 120))
  testthat::expect_true(all(a$method_drainage == "lpjml_seepage"))
  c_row <- out[out$lon == 10.25, ]
  km <- round(.nld_km(10.25, 47.75, 9.75, 47.75), 1)
  testthat::expect_true(all(c_row$drainage_mm == 300))
  testthat::expect_true(all(
    c_row$method_drainage ==
      paste0("lpjml_seepage;nearest_lpjml_cell=", km, "km")
  ))
})

testthat::test_that("cells sharing their nearest donor each take its values", {
  # Cells C (10.25) and D (10.75) both lack the layer and both have B (9.75)
  # as their nearest cell: one donor row feeds two filled cells, in every
  # year of a yearly layer.
  layer <- tidyr::expand_grid(
    tibble::tibble(lon = c(9.25, 9.75), lat = 47.75, value = c(120, 300)),
    year = c(2009L, 2010L)
  )
  cells <- tibble::tibble(lon = c(9.25, 10.25, 10.75), lat = 47.75)
  out <- suppressMessages(
    whep:::.nld_nearest_fill(layer, cells, "value", "fixture")
  )
  testthat::expect_identical(nrow(out), 6L)
  filled <- out[out$lon %in% c(10.25, 10.75), ]
  testthat::expect_true(all(filled$value == 300))
  testthat::expect_identical(
    dplyr::count(filled, .data$lon)$n,
    c(2L, 2L)
  )
  testthat::expect_equal(
    sort(unique(round(filled$fill_km, 6))),
    round(
      c(.nld_km(10.25, 47.75, 9.75, 47.75), .nld_km(10.75, 47.75, 9.75, 47.75)),
      6
    )
  )
})

testthat::test_that("the SOM share is carbon-balance SOC over the topsoil mass", {
  out <- .nlx_build("meisinger_drainage")
  # Cell A cropland: 42 Mg C/ha over 4,000 Mg/ha of topsoil, times 2.
  maize <- .nlx_row(out, 9.25, 2514L, "rainfed")
  testthat::expect_equal(maize$som_share, 42 / 4000 * 2)
  testthat::expect_match(maize$method_som, "^carbon_balance_soc;som_factor=2;")
  # Cell B grassland: its grassland stock, 92.
  grass <- .nlx_row(out, 9.75, 3000L, "rainfed")
  testthat::expect_equal(grass$som_share, 92 / 3600 * 2)
  # Cell C takes B's topsoil mass, stamped.
  c_row <- .nlx_row(out, 10.25, 2514L, "rainfed")
  testthat::expect_equal(c_row$som_share, 37 / 3600 * 2)
  testthat::expect_match(c_row$method_som, "nearest_hwsd_cell=")
  conventional <- .nlx_build("meisinger_drainage", som_factor = "conventional")
  testthat::expect_equal(
    .nlx_row(conventional, 9.25, 2514L, "rainfed")$som_share,
    42 / 4000 * 1.724
  )
  hwsd <- .nlx_build("meisinger_drainage", som_source = "hwsd")
  testthat::expect_equal(
    .nlx_row(hwsd, 9.25, 2514L, "rainfed")$som_share,
    60 / 4000 * 2
  )
})

testthat::test_that("the C input is the crop's own, the grassland's on grass", {
  out <- .nlx_build("meisinger_drainage")
  maize <- out[out$lon == 9.25 & out$item_cbs_code %in% 2514L, ]
  # Both regime rows carry the item's whole C, 2.5 x 80 t.
  testthat::expect_equal(maize$c_input_t, c(200, 200))
  testthat::expect_true(all(
    maize$method_c_input == "soil_carbon_inputs_per_crop"
  ))
  grass <- .nlx_row(out, 9.75, 3000L, "rainfed")
  testthat::expect_equal(grass$c_input_t, 3 * 500)
  testthat::expect_identical(grass$method_c_input, "carbon_balance_grassland")
  no_item <- out[is.na(out$item_cbs_code), ]
  testthat::expect_true(all(is.na(no_item$c_input_t)))
  testthat::expect_true(all(no_item$method_c_input == "no_crop_item"))
})

testthat::test_that("the root depth is FAO-56's by water regime", {
  out <- .nlx_build("meisinger_drainage")
  # Maize (56): Table 22 gives 1.0-1.7 m; rainfed rows take the upper end,
  # irrigated rows the lower one.
  testthat::expect_equal(
    .nlx_row(out, 9.25, 2514L, "rainfed")$root_depth_cm,
    170
  )
  testthat::expect_equal(
    .nlx_row(out, 9.25, 2514L, "irrigated")$root_depth_cm,
    100
  )
  testthat::expect_identical(
    .nlx_row(out, 9.25, 2514L, "rainfed")$method_root_depth,
    "fao56_by_regime"
  )
  # Grass (3000, pasture 0.5-1.5 m) holds no regime hectares: the plain mean
  # over its production items, stamped.
  grass <- .nlx_row(out, 9.75, 3000L, "rainfed")
  testthat::expect_equal(grass$root_depth_cm, 150)
  testthat::expect_match(grass$method_root_depth, "unweighted_no_regime_area")
  no_item <- out[is.na(out$item_cbs_code), ]
  testthat::expect_true(all(no_item$root_depth_cm == 30))
  testthat::expect_true(all(
    no_item$method_root_depth == "no_crop_item_topsoil_30cm"
  ))
  lower <- .nlx_build("meisinger_drainage", root_depth = "lower")
  testthat::expect_equal(
    .nlx_row(lower, 9.25, 2514L, "rainfed")$root_depth_cm,
    100
  )
  fixed <- .nlx_build("meisinger_drainage", root_depth = "top_1m")
  testthat::expect_true(all(fixed$root_depth_cm == 100))
})

testthat::test_that("the soil hydraulic properties are HWSD's per cell", {
  out <- .nlx_build("meisinger_drainage")
  b <- .nlx_row(out, 9.75, 3000L, "rainfed")
  testthat::expect_equal(b$soil_porosity, 0.46)
  testthat::expect_equal(b$soil_field_capacity, 0.32)
  testthat::expect_identical(b$method_soil_hydraulic, "hwsd_usda_texture_class")
})

testthat::test_that("the IMAGE-GNM table carries every driver it reads", {
  testthat::skip_if_not_installed("pointblank")
  out <- .nlx_build("image_gnm")
  needed <- c(
    "runoff_mm",
    "surface_runoff_fraction",
    "slope_m_per_km",
    "land_use",
    "temp_c_annual_mean",
    "soil_field_capacity",
    "soil_wilting_point",
    "soil_texture_class",
    "soil_drainage_class",
    "soil_organic_carbon_pct"
  )
  out |>
    pointblank::expect_col_exists(dplyr::all_of(needed)) |>
    pointblank::expect_col_vals_not_null(dplyr::all_of(needed))
  testthat::expect_false(rlang::has_name(out, "drainage_mm"))
  a <- .nlx_row(out, 9.25, 2514L, "rainfed")
  testthat::expect_equal(a$runoff_mm, 200)
  testthat::expect_equal(a$temp_c_annual_mean, 12)
  testthat::expect_equal(a$soil_organic_carbon_pct, 100 * 42 / 4000)
  testthat::expect_identical(a$soil_texture_class, "medium")
  # Cell C's texture is its nearest cell's (B, fine), stamped.
  c_row <- .nlx_row(out, 10.25, 2514L, "rainfed")
  testthat::expect_identical(c_row$soil_texture_class, "fine")
  testthat::expect_match(c_row$method_soil_texture_fao, "nearest_hwsd_cell=")
  testthat::expect_identical(c_row$soil_drainage_class, "poorly_drained")
})

testthat::test_that("the built drivers feed calculate_n_leaching", {
  rows <- .nlx_rows()
  drivers <- .nlx_build("meisinger_drainage", rows = rows)
  x <- drivers |>
    dplyr::mutate(
      fert_type = "Synthetic",
      n_surplus_t = 10,
      cn_input = NA_real_
    )
  out <- whep::calculate_n_leaching(x, drainage_mm = "drainage_mm")
  testthat::expect_equal(
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    out$n_surplus_t + out$retained_carried_in_n_t,
    tolerance = 1e-12
  )
  gnm <- .nlx_build("image_gnm", rows = rows) |>
    dplyr::mutate(
      n_surplus_t = 10,
      n_input_std_t = 20,
      nh3_n_t = 1,
      area_ha = 5
    )
  testthat::expect_no_error(whep::calculate_n_leaching(
    gnm,
    method = "image_gnm"
  ))
})

# ---- Guards -------------------------------------------------------------------

testthat::test_that("an item-less row carrying N is refused", {
  testthat::expect_error(
    .nlx_build("meisinger_drainage", rows = .nld_rows()),
    class = "whep_n_loss_drivers_no_item_n"
  )
})

testthat::test_that("a missing carbon balance is refused, not zero-filled", {
  layers <- .nlx_layers()
  layers$carbon_balance <- NULL
  testthat::expect_error(
    .nlx_build("meisinger_drainage", layers = layers),
    class = "whep_n_loss_drivers_carbon_balance"
  )
})

testthat::test_that("a carbon balance with no stock is refused", {
  layers <- .nlx_layers()
  layers$carbon_balance$stock_mgc_ha <- 0
  expect_supplied_guard(
    # som_share = stock / mass x factor closes on a zero stock.
    identity = all(layers$carbon_balance$stock_mgc_ha / 4000 * 2 == 0),
    guard = .nlx_build("meisinger_drainage", layers = layers)
  )
})

testthat::test_that("an LPJmL seepage layer of zeros is refused", {
  layers <- .nlx_layers()
  layers$lpjml_drainage$value <- 0
  expect_supplied_guard(
    # Zero drainage still closes the partition: nothing moves, all retained.
    identity = all(layers$lpjml_drainage$value >= 0),
    guard = .nlx_build("meisinger_drainage", layers = layers)
  )
})

testthat::test_that("a soil carbon input layer of zeros is refused", {
  layers <- .nlx_layers()
  layers$carbon_inputs$total_c_input_mgc_ha_yr <- 0
  expect_supplied_guard(
    # A zero C input is a valid C:N of 0 (no attenuation), so nothing else
    # would notice.
    identity = all(layers$carbon_inputs$total_c_input_mgc_ha_yr * 80 == 0),
    guard = .nlx_build("meisinger_drainage", layers = layers)
  )
})

testthat::test_that("a topsoil mass layer of zeros is refused", {
  layers <- .nlx_layers()
  layers$soil_mass$soil_mass_mg_ha <- 0
  expect_supplied_guard(
    identity = all(layers$soil_mass$soil_mass_mg_ha == 0),
    guard = .nlx_build("meisinger_drainage", layers = layers)
  )
})

testthat::test_that("an LPJmL runoff layer of zeros is refused", {
  layers <- .nlx_layers()
  layers$lpjml_runoff$value <- 0
  expect_supplied_guard(
    identity = all(layers$lpjml_runoff$value == 0),
    guard = .nlx_build("image_gnm", layers = layers)
  )
})

testthat::test_that("a crop row with N and no FAO-56 depth is refused", {
  rows <- dplyr::bind_rows(
    .nlx_rows(),
    tibble::tibble(
      lon = 9.25,
      lat = 47.75,
      area_code = 79L,
      item_cbs_code = 2731L,
      year = 2010L,
      water_regime = "rainfed",
      n_input_t = 1
    )
  )
  testthat::expect_error(
    .nlx_build("meisinger_drainage", rows = rows),
    class = "whep_n_loss_drivers_root_depth"
  )
})

testthat::test_that("a row with N and no soil carbon is refused", {
  layers <- .nlx_layers()
  layers$carbon_balance <- layers$carbon_balance[
    layers$carbon_balance$land_use != "grassland",
  ]
  testthat::expect_error(
    .nlx_build("meisinger_drainage", layers = layers),
    class = "whep_n_loss_drivers_soc"
  )
})

testthat::test_that("unknown driver methods are refused", {
  testthat::expect_error(
    whep:::.nld_methods(list(leaching = "fracleach")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.nld_methods(list(som = "x")),
    class = "whep_n_loss_drivers_methods"
  )
  defaults <- whep:::.nld_methods(list())
  testthat::expect_identical(defaults$leaching, "ipcc_fracleach")
  testthat::expect_identical(defaults$som_factor, "pribyl_2010")
  testthat::expect_identical(defaults$root_depth, "by_regime")
  testthat::expect_identical(defaults$dry_climate, "MED")
})

testthat::test_that("meisinger leaching drivers carry dry_climate = 'NA' provenance", {
  out <- .nlx_build("meisinger_drainage", dry_climate = "NA")
  wet <- out$moisture_regime == "wet"
  dry <- out$moisture_regime == "dry"
  testthat::expect_true(all(out$climate[wet] == "ATL"))
  testthat::expect_true(all(out$method_climate[wet] == "from_moisture_regime"))
  testthat::expect_true(all(is.na(out$climate[dry])))
  testthat::expect_true(all(
    out$method_climate[dry] == "from_moisture_regime;dry_unmapped"
  ))
})

testthat::test_that("a crop row with N and no carbon input is stamped for the balance", {
  layers <- .nlx_layers()
  layers$carbon_inputs <- layers$carbon_inputs[
    layers$carbon_inputs$lon != 10.25,
  ]
  out <- .nlx_build("meisinger_drainage", layers = layers)
  c_row <- .nlx_row(out, 10.25, 2514L, "rainfed")
  # No C is invented here: the balance takes the item's polity C:N (D78).
  testthat::expect_true(is.na(c_row$c_input_t))
  testthat::expect_identical(c_row$method_c_input, "no_carbon_input")
})

testthat::test_that("a cell the carbon balance lacks takes its nearest cell's stock", {
  layers <- .nlx_layers()
  layers$carbon_balance <- layers$carbon_balance[
    layers$carbon_balance$lon != 10.25,
  ]
  out <- .nlx_build("meisinger_drainage", layers = layers)
  # Cell C's nearest cropland cell is B (54 Mg C/ha), over B's topsoil mass.
  c_row <- .nlx_row(out, 10.25, 2514L, "rainfed")
  km <- round(.nld_km(10.25, 47.75, 9.75, 47.75), 1)
  testthat::expect_equal(c_row$som_share, 54 / 3600 * 2)
  testthat::expect_match(
    c_row$method_som,
    paste0("^carbon_balance_soc;nearest_cell_same_land_use=", km, "km;"),
    fixed = FALSE
  )
})

testthat::test_that("grass off the carbon balance takes the nearest grassland", {
  rows <- dplyr::bind_rows(
    .nlx_rows(),
    tibble::tibble(
      lon = 10.25,
      lat = 47.75,
      area_code = 79L,
      item_cbs_code = 3000L,
      year = 2010L,
      water_regime = "rainfed",
      n_input_t = 2
    )
  )
  out <- .nlx_build("meisinger_drainage", rows = rows)
  grass <- .nlx_row(out, 10.25, 3000L, "rainfed")
  km <- round(.nld_km(10.25, 47.75, 9.75, 47.75), 1)
  # Cell B's grassland: 92 Mg C/ha of SOC, 3 Mg C/ha/yr of C input, which
  # the balance puts on the key's own grass area.
  testthat::expect_equal(grass$som_share, 92 / 3600 * 2)
  testthat::expect_true(is.na(grass$c_input_t))
  testthat::expect_equal(grass$c_input_mgc_ha, 3)
  testthat::expect_identical(
    grass$method_c_input,
    paste0("carbon_balance_grassland;nearest_cell_same_land_use=", km, "km")
  )
  own <- .nlx_row(out, 9.75, 3000L, "rainfed")
  testthat::expect_true(is.na(own$c_input_mgc_ha))
})

testthat::test_that("leaching drivers run on pure polity_code with exact parity", {
  to_pol <- function(df) {
    df |>
      dplyr::mutate(polity_code = "DEU-1990-2025") |>
      dplyr::select(-dplyr::any_of(c("area_code", "reporting_polity_code")))
  }
  rows_area <- .nlx_rows()
  rows_pol <- to_pol(rows_area)
  base_inputs <- .nld_inputs(.nlx_years)
  classes_pol <- suppressMessages(whep::build_cell_moisture_regime(
    .nlx_years,
    window = "annual",
    data = base_inputs
  )) |>
    to_pol()
  layers_pol <- .nlx_layers()
  layers_pol$carbon_balance <- to_pol(layers_pol$carbon_balance)
  layers_pol$carbon_inputs <- to_pol(layers_pol$carbon_inputs)
  data_pol <- c(
    list(
      climate = base_inputs$climate,
      crop_depth = base_inputs$crop_depth,
      regime_areas = to_pol(base_inputs$regime_areas),
      moisture_regime = classes_pol
    ),
    layers_pol
  )

  for (meth in c("meisinger_drainage", "image_gnm")) {
    ref <- .nlx_build(meth)
    pol <- suppressMessages(whep::build_n_loss_drivers(
      rows_pol,
      window = "annual",
      data = data_pol,
      methods = list(leaching = meth)
    ))$n_balance_leaching_drivers

    testthat::expect_true("polity_code" %in% names(pol))
    testthat::expect_false("area_code" %in% names(pol))
    testthat::expect_identical(nrow(pol), nrow(ref))
    val_cols <- setdiff(names(ref), c("area_code", "polity_code"))
    testthat::expect_equal(pol[val_cols], ref[val_cols], tolerance = 1e-12)
  }
})

testthat::test_that(".nld_nearest_cells matches .cmr_nearest_cells exactly including equidistant ties", {
  donors <- tibble::tribble(
    ~lon,   ~lat,
    10.25,  47.75,
    9.25,   47.75,
    9.75,   48.25,
    -179.75, 0.25,
    179.75, 0.25
  )
  missing <- tibble::tribble(
    ~lon,  ~lat,
    9.75,  47.75,
    180.0, 0.25
  )
  fast <- whep:::.nld_nearest_cells(missing, donors)
  ref <- whep:::.cmr_nearest_cells(missing, donors)
  testthat::expect_identical(fast, ref)
  testthat::expect_null(attr(fast, ".internal.selfref"))

  empty_out <- whep:::.nld_nearest_cells(missing[0, ], donors)
  testthat::expect_identical(nrow(empty_out), 0L)
})

testthat::test_that("leaching drivers preserve restricted-input provenance and match multi-year shared/varying donor grids", {
  layers <- .nlx_layers()
  layers$carbon_balance <- whep::whep_carry_access(
    dplyr::mutate(layers$carbon_balance, data_access = "restricted")
  )
  for (meth in c("meisinger_drainage", "image_gnm")) {
    out <- suppressMessages(whep::build_n_loss_drivers(
      .nlx_rows(),
      window = "annual",
      data = c(.nld_inputs(.nlx_years), layers),
      methods = list(leaching = meth)
    ))
    testthat::expect_true(inherits(
      out$n_balance_leaching_drivers,
      "whep_restricted_tbl"
    ))
    testthat::expect_identical(
      whep::whep_data_access(out$n_balance_leaching_drivers),
      "restricted"
    )
    testthat::expect_null(attr(
      out$n_balance_leaching_drivers,
      ".internal.selfref"
    ))
  }

  # Zero-area fallback in .nld_carbon_stock() must match .nld_area_mean().
  cb_zero <- .nlx_layers()$carbon_balance
  cb_zero$area_ha <- 0
  layers_z <- .nlx_layers()
  layers_z$carbon_balance <- cb_zero
  out_z <- .nlx_build("meisinger_drainage", layers = layers_z)
  a <- .nlx_row(out_z, 9.25, 2514L, "rainfed")
  testthat::expect_equal(a$som_share, 42 / 4000 * 2, tolerance = 1e-12)
})

# Pre-built moisture_regime fixture so additional tests bypass rebuilding
# build_cell_moisture_regime() on every call while still driving the full
# public build_n_loss_drivers() path offline in milliseconds.
.nlx_fast_mr <- function(years = 2010L) {
  base <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_cbs_code, ~water_regime,
    ~moisture_regime, ~method_moisture_regime, ~climate_fill_km,
    9.25,  47.75, "DEU-1990-2025", 2514L,          "irrigated",
    "dry",            "fixture_mr",            NA_real_,
    9.25,  47.75, "DEU-1990-2025", 2514L,          "rainfed",
    "dry",            "fixture_mr",            NA_real_,
    10.25, 47.75, "DEU-1990-2025", 2514L,          "rainfed",
    "wet",            "fixture_mr",            37.5
  )
  tidyr::expand_grid(base, year = as.integer(years))
}

.nlx_fast_build <- function(
  leaching,
  rows = .nlx_rows(),
  layers = .nlx_layers(),
  years = 2010L,
  ...
) {
  inputs <- .nld_inputs(years)
  inputs$moisture_regime <- .nlx_fast_mr(years)
  suppressMessages(whep::build_n_loss_drivers(
    rows,
    window = "annual",
    data = c(inputs, layers),
    methods = list(leaching = leaching, ...)
  ))$n_balance_leaching_drivers
}

testthat::test_that("ipcc_fracleach and fracleach_surplus skip heavy leaching layers", {
  # Neither IPCC method needs carbon_balance, LPJmL, or HWSD layers.
  inputs <- .nld_inputs(2010L)
  inputs$moisture_regime <- .nlx_fast_mr(2010L)
  for (meth in c("ipcc_fracleach", "fracleach_surplus")) {
    out <- suppressMessages(whep::build_n_loss_drivers(
      .nlx_rows(),
      window = "annual",
      data = inputs,
      methods = list(leaching = meth)
    ))$n_balance_leaching_drivers
    testthat::expect_identical(nrow(out), nrow(.nlx_rows()))
    testthat::expect_false(rlang::has_name(out, "drainage_mm"))
    testthat::expect_false(rlang::has_name(out, "runoff_mm"))
    testthat::expect_true(all(
      whep:::.nld_leaching_cols(meth) %in% names(out)
    ))
  }
  testthat::expect_identical(
    whep:::.nld_leaching_cols("ipcc_fracleach"),
    c("moisture_regime", "method_moisture_regime", "climate_fill_km")
  )
  testthat::expect_true(all(
    c("drainage_mm", "som_share", "root_depth_cm") %in%
      whep:::.nld_leaching_cols("meisinger_drainage")
  ))
  testthat::expect_true(all(
    c("runoff_mm", "soil_organic_carbon_pct", "temp_c_annual_mean") %in%
      whep:::.nld_leaching_cols("image_gnm")
  ))
})

testthat::test_that("root_depth supports midpoint, upper, topsoil_30cm, multi-item pooling, proxy stamps, and zero-N fallback", {
  # Maize (56): Table 22 range 1.0-1.7 m -> midpoint 135 cm, upper 170 cm.
  mid <- .nlx_fast_build("meisinger_drainage", root_depth = "midpoint")
  testthat::expect_equal(
    .nlx_row(mid, 9.25, 2514L, "rainfed")$root_depth_cm,
    135
  )
  testthat::expect_equal(
    .nlx_row(mid, 9.25, 2514L, "irrigated")$root_depth_cm,
    135
  )

  up <- .nlx_fast_build("meisinger_drainage", root_depth = "upper")
  testthat::expect_equal(
    .nlx_row(up, 9.25, 2514L, "irrigated")$root_depth_cm,
    170
  )

  top30 <- .nlx_fast_build("meisinger_drainage", root_depth = "topsoil_30cm")
  testthat::expect_true(all(top30$root_depth_cm == 30))
  testthat::expect_true(all(top30$method_root_depth == "fixed_topsoil_30cm"))

  # Multi-prod-item CBS 2549 (Pulses, Other): prod 181 (0.5-0.7 m, direct) and
  # prod 203 (0.5-1.0 m, proxy). Duplicate regime_areas rows for prod 181 must
  # sum cleanly before area-weighting: (70 * 30 + 100 * 70) / 100 = 91 cm.
  rows_pool <- dplyr::bind_rows(
    .nlx_rows(),
    tibble::tribble(
      ~lon, ~lat,  ~area_code, ~item_cbs_code, ~year, ~water_regime, ~n_input_t,
      9.25, 47.75, 79L,        2549L,          2010L, "rainfed",     2,
      9.75, 47.75, 79L,        2549L,          2010L, "rainfed",     2,
      9.25, 47.75, 79L,        2731L,          2010L, "rainfed",     0
    )
  )
  inputs <- .nld_inputs(2010L)
  inputs$moisture_regime <- .nlx_fast_mr(2010L)
  inputs$regime_areas <- dplyr::bind_rows(
    inputs$regime_areas,
    tibble::tribble(
      ~lon, ~lat,  ~area_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha, ~year,
      9.25, 47.75, 79L,        181L,            15,          0,             2010L,
      9.25, 47.75, 79L,        181L,            15,          0,             2010L,
      9.25, 47.75, 79L,        203L,            70,          0,             2010L
    )
  )
  out_pool <- suppressMessages(whep::build_n_loss_drivers(
    rows_pool,
    window = "annual",
    data = c(inputs, .nlx_layers()),
    methods = list(leaching = "meisinger_drainage")
  ))$n_balance_leaching_drivers

  pooled_a <- .nlx_row(out_pool, 9.25, 2549L, "rainfed")
  testthat::expect_equal(pooled_a$root_depth_cm, 91, tolerance = 1e-12)
  testthat::expect_identical(
    pooled_a$method_root_depth,
    "fao56_by_regime;proxy"
  )

  # Cell B has no regime_areas for 2549 -> unweighted mean with proxy stamp.
  unw_b <- .nlx_row(out_pool, 9.75, 2549L, "rainfed")
  testthat::expect_identical(
    unw_b$method_root_depth,
    "fao56_by_regime;proxy;unweighted_no_regime_area"
  )
  testthat::expect_gt(unw_b$root_depth_cm, 0)

  # Zero-N row with no FAO-56 entry takes 30 cm topsoil without aborting.
  zero_n <- .nlx_row(out_pool, 9.25, 2731L, "rainfed")
  testthat::expect_equal(zero_n$root_depth_cm, 30)
  testthat::expect_identical(
    zero_n$method_root_depth,
    "no_fao56_row_zero_n_topsoil_30cm"
  )
})

testthat::test_that("carbon stock pools cropland classes, uses cell_other_polity, and falls back on zero-N rows", {
  # Direct check of .nld_area_mean() weighted vs unweighted branches.
  testthat::expect_equal(
    whep:::.nld_area_mean(c(40, 90), c(80, 20)),
    50,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    whep:::.nld_area_mean(c(40, 90), c(0, 0)),
    65,
    tolerance = 1e-12
  )

  # Multi-class cropland + natural ignored in A; other-polity fallback in B;
  # no grassland anywhere while grass row has n_input_t == 0 -> zero_n_row HWSD.
  rows <- .nlx_rows() |>
    dplyr::mutate(
      polity_code = "DEU-1990-2025",
      n_input_t = dplyr::if_else(
        .data$item_cbs_code %in% 3000L,
        0,
        .data$n_input_t
      )
    ) |>
    dplyr::select(-"area_code")
  layers <- .nlx_layers()
  layers$carbon_balance <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~land_use,                  ~year, ~stock_mgc_ha, ~c_input_mgc_ha, ~area_ha,
    9.25,  47.75, "DEU-1990-2025", "cropland_rainfed_cereals", 2010L, 40,            2,               80,
    9.25,  47.75, "DEU-1990-2025", "cropland_irrigated_woody", 2010L, 90,            3,               20,
    9.25,  47.75, "DEU-1990-2025", "natural",                  2010L, 200,           5,               500,
    9.75,  47.75, "FRA-1945-2025", "cropland",                 2010L, 50,            2,               100,
    9.75,  47.75, "CHE-1848-2025", "cropland",                 2010L, 70,            2,               100,
    10.25, 47.75, "DEU-1990-2025", "cropland",                 2010L, 37,            2.5,             40
  )
  layers$carbon_inputs <- dplyr::mutate(
    layers$carbon_inputs,
    polity_code = "DEU-1990-2025"
  ) |>
    dplyr::select(-"area_code")

  inputs <- .nld_inputs(2010L)
  inputs$moisture_regime <- .nlx_fast_mr(2010L)
  inputs$regime_areas <- dplyr::mutate(
    inputs$regime_areas,
    polity_code = "DEU-1990-2025"
  ) |>
    dplyr::select(-"area_code")

  out <- suppressMessages(whep::build_n_loss_drivers(
    rows,
    window = "annual",
    data = c(inputs, layers),
    methods = list(leaching = "meisinger_drainage")
  ))$n_balance_leaching_drivers

  # Cell A cropland: (40*80 + 90*20) / 100 = 50 Mg C/ha over 4000 Mg/ha x 2.
  a_crop <- .nlx_row(out, 9.25, 2514L, "rainfed")
  testthat::expect_equal(a_crop$som_share, 50 / 4000 * 2, tolerance = 1e-12)

  # Cell B cropland (rice item 2807): DEU absent, takes mean(50, 70) = 60.
  b_crop <- .nlx_row(out, 9.75, 2807L, "rainfed")
  testthat::expect_equal(b_crop$som_share, 60 / 3600 * 2, tolerance = 1e-12)
  testthat::expect_match(b_crop$method_som, "cell_other_polity")

  # Cell B zero-N grass row: no grassland in carbon_balance -> HWSD soc_obs = 72.
  b_grass <- .nlx_row(out, 9.75, 3000L, "rainfed")
  testthat::expect_equal(b_grass$som_share, 72 / 3600 * 2, tolerance = 1e-12)
  testthat::expect_match(b_grass$method_som, "hwsd_topsoil_oc;zero_n_row")
})

testthat::test_that("multi-year nearest-cell fill works for shared and varying donor grids", {
  yrs <- c(2009L, 2010L)
  rows_2y <- tidyr::expand_grid(
    tibble::tribble(
      ~lon,  ~lat,  ~area_code, ~item_cbs_code, ~water_regime, ~n_input_t,
      9.25,  47.75, 79L,        2514L,          "rainfed",     3,
      9.75,  47.75, 79L,        3000L,          "rainfed",     4,
      10.25, 47.75, 79L,        2514L,          "rainfed",     3,
      10.25, 47.75, 79L,        3000L,          "rainfed",     2
    ),
    year = yrs
  )
  mk_layers <- function(cb) {
    layers <- .nlx_layers()
    layers$lpjml_drainage <- tidyr::expand_grid(
      tibble::tibble(lon = c(9.25, 9.75), lat = 47.75, value = c(120, 300)),
      year = yrs
    )
    layers$carbon_inputs <- tidyr::expand_grid(
      dplyr::select(layers$carbon_inputs, -"year"),
      year = yrs
    )
    layers$carbon_balance <- cb
    layers
  }

  # Shared donor grid across both years (same_grid == TRUE in .nld_nearest_by_year).
  cb_shared <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~land_use,   ~year, ~stock_mgc_ha, ~c_input_mgc_ha, ~area_ha,
    9.25, 47.75, 79L,        "cropland",  2009L, 40,            2,               80,
    9.25, 47.75, 79L,        "cropland",  2010L, 44,            2,               80,
    9.75, 47.75, 79L,        "cropland",  2009L, 50,            1.5,             20,
    9.75, 47.75, 79L,        "cropland",  2010L, 60,            1.5,             20,
    9.75, 47.75, 79L,        "grassland", 2009L, 88,            2.5,             500,
    9.75, 47.75, 79L,        "grassland", 2010L, 96,            3.5,             500
  )
  out_sh <- .nlx_fast_build(
    "meisinger_drainage",
    rows = rows_2y,
    layers = mk_layers(cb_shared),
    years = yrs
  )
  c_sh <- out_sh[out_sh$lon == 10.25 & out_sh$item_cbs_code == 2514L, ]
  testthat::expect_equal(
    c_sh$som_share[order(c_sh$year)],
    c(50, 60) / 3600 * 2,
    tolerance = 1e-12
  )
  g_sh <- out_sh[out_sh$lon == 10.25 & out_sh$item_cbs_code == 3000L, ]
  testthat::expect_equal(
    g_sh$c_input_mgc_ha[order(g_sh$year)],
    c(2.5, 3.5),
    tolerance = 1e-12
  )

  # Varying donor grid across years (same_grid == FALSE): in 2009 only cell A
  # has cropland/grassland; in 2010 cell B enters closer to cell C.
  cb_vary <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~land_use,   ~year, ~stock_mgc_ha, ~c_input_mgc_ha, ~area_ha,
    9.25, 47.75, 79L,        "cropland",  2009L, 40,            2,               80,
    9.25, 47.75, 79L,        "cropland",  2010L, 44,            2,               80,
    9.75, 47.75, 79L,        "cropland",  2010L, 60,            1.5,             20,
    9.25, 47.75, 79L,        "grassland", 2009L, 80,            2.0,             400,
    9.75, 47.75, 79L,        "grassland", 2010L, 96,            3.5,             500
  )
  out_vy <- .nlx_fast_build(
    "meisinger_drainage",
    rows = rows_2y,
    layers = mk_layers(cb_vary),
    years = yrs
  )
  c_vy <- out_vy[out_vy$lon == 10.25 & out_vy$item_cbs_code == 2514L, ]
  c_vy <- c_vy[order(c_vy$year), ]
  testthat::expect_equal(
    c_vy$som_share,
    c(40, 60) / 3600 * 2,
    tolerance = 1e-12
  )
  km_ac <- round(.nld_km(10.25, 47.75, 9.25, 47.75), 1)
  km_bc <- round(.nld_km(10.25, 47.75, 9.75, 47.75), 1)
  testthat::expect_match(c_vy$method_som[1L], paste0(km_ac, "km"))
  testthat::expect_match(c_vy$method_som[2L], paste0(km_bc, "km"))

  g_vy <- out_vy[out_vy$lon == 10.25 & out_vy$item_cbs_code == 3000L, ]
  g_vy <- g_vy[order(g_vy$year), ]
  testthat::expect_equal(g_vy$c_input_mgc_ha, c(2.0, 3.5), tolerance = 1e-12)
})

testthat::test_that("water, nearest-fill, and crop-carbon guards catch absent years and empty donors", {
  # LPJmL table covering only 2010 when balance asks for 2009 and 2010 aborts.
  yrs <- c(2009L, 2010L)
  rows_2y <- tidyr::expand_grid(
    dplyr::select(.nlx_rows()[1L, ], -"year"),
    year = yrs
  )
  layers_2y <- .nlx_layers()
  layers_2y$carbon_balance <- tidyr::expand_grid(
    dplyr::select(layers_2y$carbon_balance, -"year"),
    year = yrs
  )
  testthat::expect_error(
    .nlx_fast_build(
      "meisinger_drainage",
      rows = rows_2y,
      layers = layers_2y,
      years = yrs
    ),
    class = "whep_n_loss_drivers_layer"
  )

  # .nld_nearest_fill() aborts when no donor holds finite values.
  all_na <- tibble::tibble(lon = 9.25, lat = 47.75, value = NA_real_)
  cells <- tibble::tibble(lon = 10.25, lat = 47.75)
  testthat::expect_error(
    whep:::.nld_nearest_fill(all_na, cells, "value", "fixture"),
    class = "whep_n_loss_drivers_layer"
  )

  # .nld_complete_cells() excludes partial-year cells; .nld_nearest_donor()
  # returns empty on zero donors.
  partial <- tibble::tribble(
    ~lon, ~lat,  ~year, ~value,
    9.25, 47.75, 2009L, 100,
    9.25, 47.75, 2010L, 110,
    9.75, 47.75, 2009L, 200
  )
  comp <- whep:::.nld_complete_cells(partial, "value", by_year = TRUE)
  testthat::expect_identical(comp$lon, 9.25)

  empty_d <- whep:::.nld_nearest_donor(
    cells,
    tibble::tibble(lon = double(), lat = double(), val = double())
  )
  testthat::expect_identical(nrow(empty_d), 0L)
  testthat::expect_true("fill_km" %in% names(empty_d))

  # Unmapped carbon_inputs yields no_carbon_input + info message on cell A.
  layers <- .nlx_layers()
  layers$carbon_inputs <- dplyr::mutate(
    layers$carbon_inputs,
    item_prod_code = 999999L
  )
  inputs <- .nld_inputs(2010L)
  inputs$moisture_regime <- .nlx_fast_mr(2010L)
  cell_a_rows <- .nlx_rows()[.nlx_rows()$lon == 9.25, ]
  testthat::expect_message(
    out_nc <- whep::build_n_loss_drivers(
      cell_a_rows,
      window = "annual",
      data = c(inputs, layers),
      methods = list(leaching = "meisinger_drainage")
    )$n_balance_leaching_drivers,
    class = "whep_n_loss_drivers_c_input_fill"
  )
  maize <- .nlx_row(out_nc, 9.25, 2514L, "rainfed")
  testthat::expect_true(is.na(maize$c_input_t))
  testthat::expect_identical(maize$method_c_input, "no_carbon_input")
})

testthat::test_that(".nld_fill_temperature covers partial missingness, duplicate years, and donorless errors", {
  cells <- tibble::tribble(
    ~lon,  ~lat,
    9.25,  47.75,
    9.75,  47.75,
    10.25, 47.75
  )
  # Cell A complete (mat_c = 11); cell B lacks prec_mm only (keeps own mat_c = 15);
  # cell C lacks mat_c (fills from nearest complete mat_c donor B -> 15).
  clim <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~mat_c, ~frost_days, ~prec_mm, ~pet_mm,
    9.25,  47.75, 2010L, 11,     40,          600,      1000,
    9.75,  47.75, 2010L, 15,     40,          NA_real_, 1000,
    10.25, 47.75, 2010L, NA_real_, 40,        700,      1000
  )
  res <- whep:::.nld_fill_temperature(clim, cells, 2010L)
  res <- res[order(res$.lon), ]
  testthat::expect_equal(res$temp_c_annual_mean, c(11, 15, 15))

  # Duplicate (lon, lat, year) rows hit the has_dup_yr branch cleanly.
  clim_dup <- dplyr::bind_rows(clim, clim[1L, ])
  res_dup <- whep:::.nld_fill_temperature(clim_dup, cells, 2010L)
  res_dup <- res_dup[order(res_dup$.lon), ]
  testthat::expect_equal(res_dup$temp_c_annual_mean, c(11, 15, 15))

  # No cell holds mat_c in every year -> whep_moisture_regime_no_donor.
  clim_no_donor <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~mat_c,   ~frost_days, ~prec_mm, ~pet_mm,
    9.25,  47.75, 2009L, 11,       40,          600,      1000,
    9.25,  47.75, 2010L, NA_real_, 40,          600,      1000,
    10.25, 47.75, 2009L, NA_real_, 40,          700,      1000,
    10.25, 47.75, 2010L, 12,       40,          700,      1000
  )
  testthat::expect_error(
    whep:::.nld_fill_temperature(clim_no_donor, cells, c(2009L, 2010L)),
    class = "whep_moisture_regime_no_donor"
  )

  # Missing balance year in climate table aborts in .nld_join_temperature().
  bad_rows <- tibble::tibble(
    .lon = 9.25,
    .lat = 47.75,
    .year = 2011L
  )
  testthat::expect_error(
    whep:::.nld_join_temperature(
      bad_rows,
      tibble::tibble(lon = 9.25, lat = 47.75),
      2011L,
      list(.cru_climate = list(table = clim)),
      spec = list()
    ),
    class = "whep_n_loss_drivers_temperature"
  )
})

testthat::test_that("leaching drivers dispatch to default readers when layers are omitted", {
  layers <- .nlx_layers()
  calls <- new.env(parent = emptyenv())
  calls$names <- character()
  rec <- function(nm, val) {
    calls$names <- c(calls$names, nm)
    val
  }

  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(var, years = NULL, monthly = FALSE, ...) {
      rec(paste0("lpjml_", var), layers[[paste0("lpjml_", var)]])
    },
    read_soil_hydraulic = function(...) {
      rec("soil_hydraulic", layers$soil_hydraulic)
    },
    read_hwsd_topsoil_mass = function(...) rec("soil_mass", layers$soil_mass),
    read_soil_texture_fao = function(...) {
      rec("soil_texture_fao", layers$soil_texture_fao)
    },
    read_soil_drainage = function(...) {
      rec("soil_drainage", layers$soil_drainage)
    },
    read_image_gnm_runoff = function(...) {
      rec("image_gnm_runoff", layers$image_gnm_runoff)
    },
    build_soil_carbon_inputs = function(...) {
      rec("carbon_inputs", layers$carbon_inputs)
    },
    .package = "whep"
  )

  min_layers <- list(carbon_balance = layers$carbon_balance)
  m_mock <- .nlx_fast_build("meisinger_drainage", layers = min_layers)
  m_ref <- .nlx_fast_build("meisinger_drainage")
  testthat::expect_equal(m_mock, m_ref, tolerance = 1e-12)

  g_mock <- .nlx_fast_build("image_gnm", layers = min_layers)
  g_ref <- .nlx_fast_build("image_gnm")
  testthat::expect_equal(g_mock, g_ref, tolerance = 1e-12)

  testthat::expect_true(all(
    c(
      "lpjml_drainage",
      "lpjml_runoff",
      "soil_hydraulic",
      "soil_mass",
      "soil_texture_fao",
      "soil_drainage",
      "image_gnm_runoff",
      "carbon_inputs"
    ) %in%
      calls$names
  ))

  # End-to-end leaching fraction bounds in [0, 1] for both methods.
  m_leach <- whep::calculate_n_leaching(
    dplyr::mutate(
      m_mock,
      fert_type = "Synthetic",
      n_surplus_t = 10,
      cn_input = NA_real_
    ),
    drainage_mm = "drainage_mm"
  )
  avail_n <- m_leach$n_surplus_t + m_leach$retained_carried_in_n_t
  frac_m <- m_leach$no3_n_t / avail_n
  testthat::expect_true(all(is.finite(frac_m) & frac_m >= 0 & frac_m <= 1))

  g_leach <- whep::calculate_n_leaching(
    dplyr::mutate(
      g_mock,
      n_surplus_t = 10,
      n_input_std_t = 20,
      nh3_n_t = 1,
      area_ha = 5
    ),
    method = "image_gnm"
  )
  testthat::expect_true(all(
    is.finite(g_leach$no3_n_t) &
      g_leach$no3_n_t >= 0 &
      g_leach$no3_n_t <= g_leach$n_surplus_t + 1e-12
  ))
})
