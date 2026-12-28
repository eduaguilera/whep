# Offline conservation, boundary, scaling, monotonicity, and failure-branch
# invariant tests for the Water Balance & Agricultural Water Footprints
# subsystem across water_balance, crop_water_use, crop_water_consumption,
# livestock_water, livestock_water_annual, grazing_water, grazing_water_lpjml,
# lpjml_hydrology, lpjml_irrig_depth, spatialize_irrig_rf, and the
# irrigated-vs-rainfed partition in build_gridded_landuse and
# split_regime_yield.
#
# Strictly offline: zero network calls, zero pin reads, zero WHEP_* reads.

# ---- Self-contained offline fixture builders --------------------------------

.wbi_wb_inputs <- function(
  scale_flux = 1,
  irrig_mo = 8,
  blue_scale = 1,
  green_scale = 1,
  stand_scale = 1,
  area_scale = 1,
  rainfed_only = FALSE,
  border_split = FALSE,
  years = 2000L
) {
  cells <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,
    9.25,   47.75,  "ARM-1991-2025",
    -55.25, -12.25, "AFG-1919-2025"
  )
  porosity <- 0.4
  thick_mm <- c(200, 300, 500, 1000, 1000, 10000)
  swc_jan <- c(0.50, 0.45, 0.40, 0.35, 0.30, 0.25) * scale_flux
  swc_dec <- c(0.42, 0.39, 0.36, 0.32, 0.28, 0.24) * scale_flux
  d_stor <- sum((swc_dec - swc_jan) * thick_mm * porosity)

  irrig_val <- if (isTRUE(rainfed_only)) 0 else irrig_mo * scale_flux
  flux <- tidyr::expand_grid(
    dplyr::select(cells, "lon", "lat"),
    year = as.integer(years),
    month = 1:12
  ) |>
    dplyr::mutate(
      transp = (40 + (.data$lon > 0) * 6) * scale_flux,
      evap = 15 * scale_flux,
      interc = 5 * scale_flux,
      irrig = irrig_val,
      runoff_surf = 5 * scale_flux,
      runoff_lat = 7 * scale_flux,
      seepage = 10 * scale_flux,
      runoff = .data$runoff_surf + .data$runoff_lat + .data$seepage,
      aet_mo = .data$transp + .data$evap + .data$interc,
      prec = .data$aet_mo +
        .data$runoff_surf +
        .data$runoff_lat +
        .data$seepage +
        d_stor / 12 -
        .data$irrig
    )

  swc <- tidyr::expand_grid(
    dplyr::select(cells, "lon", "lat"),
    year = as.integer(years),
    month = 1:12,
    layer = seq_along(swc_jan)
  ) |>
    dplyr::mutate(
      value = swc_jan[.data$layer] +
        (swc_dec[.data$layer] - swc_jan[.data$layer]) * (.data$month - 1) / 11
    )

  to_long <- function(col) {
    dplyr::select(
      flux,
      "lon",
      "lat",
      "year",
      "month",
      value = dplyr::all_of(col)
    )
  }

  cell_polity <- if (isTRUE(border_split)) {
    tibble::tribble(
      ~lon,   ~lat,   ~polity_code,    ~polity_frac, ~cell_area_ha,
      9.25,   47.75,  "ARM-1991-2025", 0.65,         30000 * area_scale,
      9.25,   47.75,  "AFG-1919-2025", 0.35,         30000 * area_scale,
      -55.25, -12.25, "AFG-1919-2025", 1.00,         40000 * area_scale
    )
  } else {
    dplyr::mutate(
      cells,
      polity_frac = 1,
      cell_area_ha = c(30000, 40000) * area_scale
    )
  }

  bands <- if (isTRUE(rainfed_only)) {
    tibble::tribble(
      ~band, ~band_name,          ~blue, ~green, ~nir, ~frac,
      1L,    "rainfed maize",     0,     410,    0,    0.25,
      14L,   "rainfed grassland", 0,     520,    0,    0.35
    )
  } else {
    tibble::tribble(
      ~band, ~band_name,          ~blue, ~green, ~nir, ~frac,
      1L,    "rainfed maize",     0,     410,    0,    0.25,
      3L,    "irrigated maize",   220,   180,    180,  0.10,
      14L,   "rainfed grassland", 0,     520,    0,    0.35
    )
  }

  cft_grid <- tidyr::expand_grid(
    dplyr::select(cells, "lon", "lat"),
    year = as.integer(years),
    bands
  ) |>
    dplyr::mutate(cell_mult = 1 + (.data$lon > 0) * 0.25)

  make_cube <- function(col, mult) {
    dplyr::transmute(
      cft_grid,
      lon = .data$lon,
      lat = .data$lat,
      year = .data$year,
      band = .data$band,
      band_name = .data$band_name,
      value = .data[[col]] * .data$cell_mult * mult
    )
  }

  list(
    transp = to_long("transp"),
    evap = to_long("evap"),
    interc = to_long("interc"),
    prec = to_long("prec"),
    irrig = to_long("irrig"),
    runoff = to_long("runoff"),
    runoff_surf = to_long("runoff_surf"),
    runoff_lat = to_long("runoff_lat"),
    seepage = to_long("seepage"),
    swc = swc,
    cell_polity = cell_polity,
    cft_consump_water_b = make_cube("blue", blue_scale * scale_flux),
    cft_consump_water_g = make_cube("green", green_scale * scale_flux),
    cft_nir = make_cube("nir", blue_scale * scale_flux),
    stand_frac = dplyr::transmute(
      cft_grid,
      lon = .data$lon,
      lat = .data$lat,
      year = .data$year,
      band = .data$band,
      band_name = .data$band_name,
      value = .data$frac * stand_scale
    )
  )
}

.wbi_cwu_data <- function(
  depth_scale = 1,
  stand_scale = 1,
  frac_scale = 1,
  border_split = FALSE,
  zero_irrig_stands = FALSE
) {
  airrig <- tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~band, ~band_name,        ~value,
    0.25, 0.25, 2010L, 6L,     19L,   "irrigated maize", 80,
    0.25, 0.25, 2010L, 7L,     19L,   "irrigated maize", 120,
    0.25, 0.25, 2010L, 7L,     2L,    "rainfed rice",    50,
    0.75, 0.25, 2010L, 6L,     19L,   "irrigated maize", 160,
    0.75, 0.25, 2010L, 7L,     19L,   "irrigated maize", 200
  ) |>
    dplyr::mutate(value = .data$value * depth_scale)

  stand_frac <- tibble::tribble(
    ~lon, ~lat, ~year, ~band, ~band_name,        ~value,
    0.25, 0.25, 2010L, 19L,   "irrigated maize", 0.20,
    0.25, 0.25, 2010L, 2L,    "rainfed rice",    0.10,
    0.75, 0.25, 2010L, 19L,   "irrigated maize", 0.30
  ) |>
    dplyr::mutate(
      value = dplyr::if_else(
        isTRUE(zero_irrig_stands) & startsWith(.data$band_name, "irrigated"),
        0,
        .data$value * stand_scale
      )
    )

  country_grid <- if (isTRUE(border_split)) {
    tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~cell_area_frac,
      0.25, 0.25, "ARM-1991-2025", 0.65 * frac_scale,
      0.25, 0.25, "AFG-1919-2025", 0.35 * frac_scale,
      0.75, 0.25, "ARM-1991-2025", 1.00 * frac_scale
    )
  } else {
    tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~cell_area_frac,
      0.25, 0.25, "ARM-1991-2025", 1.0 * frac_scale,
      0.75, 0.25, "ARM-1991-2025", 1.0 * frac_scale
    )
  }

  list(
    airrig_month = airrig,
    stand_frac = stand_frac,
    country_grid = country_grid
  )
}

.wbi_socd_data <- function(irrig_scale = 1, years = c(2000L, 2001L)) {
  cells <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~clay_pct, ~t_field, ~t_wilt, ~porosity,
    0.25, 40.25, "ARM-1991-2025", 22,        0.32,     0.12,    0.45,
    0.75, 40.25, "AFG-1919-2025", 35,        0.38,     0.18,    0.50
  )
  grid_m <- tidyr::expand_grid(
    dplyr::select(cells, "lon", "lat"),
    year = as.integer(years),
    month = 1:12
  )
  list(
    temp = dplyr::mutate(grid_m, value = 10 + .data$month * 0.5),
    pet = dplyr::mutate(grid_m, value = 2.0 + .data$month * 0.2),
    prec = dplyr::mutate(grid_m, value = 45 + (.data$lon > 0.5) * 15),
    irrig = dplyr::mutate(grid_m, value = 12 * irrig_scale),
    swc = dplyr::mutate(
      grid_m,
      layer = 1L,
      value = 0.25 + .data$month * 0.03
    ),
    clay = dplyr::select(cells, "lon", "lat", "clay_pct"),
    soil_hydraulic = dplyr::select(
      cells,
      "lon",
      "lat",
      "t_field",
      "t_wilt",
      "porosity"
    ),
    cell_polity = dplyr::select(cells, "lon", "lat", "polity_code")
  )
}

.wbi_gwlp_data <- function(
  sf_scale = 1,
  water_scale = 1,
  zero_blue = FALSE,
  all_zero_sf = FALSE
) {
  cells <- tibble::tribble(
    ~lon, ~lat,   ~year, ~band_name,
    0.25, 0.25,   2010L, "rainfed grassland",
    0.25, 0.25,   2010L, "irrigated grassland",
    0.25, 40.25,  2010L, "rainfed grassland",
    0.25, 40.25,  2010L, "irrigated grassland",
    0.25, -40.25, 2010L, "rainfed grassland",
    0.25, -40.25, 2010L, "irrigated grassland",
    0.25, 70.25,  2010L, "rainfed grassland",
    0.25, 70.25,  2010L, "irrigated grassland"
  )
  sf_vals <- if (isTRUE(all_zero_sf)) {
    rep(0, nrow(cells))
  } else {
    c(0.30, 0.00, 0.35, 0.15, 0.35, 0.15, 0.20, 0.10) * sf_scale
  }
  green_vals <- if (isTRUE(all_zero_sf)) {
    rep(NA_real_, nrow(cells))
  } else {
    c(240, NA_real_, 320, 280, 320, 280, 150, 120) * water_scale
  }
  blue_vals <- if (isTRUE(all_zero_sf)) {
    rep(NA_real_, nrow(cells))
  } else if (isTRUE(zero_blue)) {
    c(0, NA_real_, 0, 0, 0, 0, 0, 0)
  } else {
    c(2, NA_real_, 5, 160, 5, 160, 1, 80) * water_scale
  }
  vintage <- tibble::tribble(
    ~input,       ~units,  ~spatial_basis,
    "green",      "mm/yr", "stand",
    "blue",       "mm/yr", "stand",
    "stand_frac", "",      "cell_fraction"
  ) |>
    dplyr::mutate(
      lpjml_version = "LPJmL C Version 6.1.1",
      lpjml_git_hash = "bb25d2a4",
      lpjml_run = "offline_grass_fixture",
      source_basis = "Explicit offline stand-depth fixture"
    )

  list(
    green = dplyr::mutate(cells, value = green_vals),
    blue = dplyr::mutate(cells, value = blue_vals),
    stand_frac = dplyr::mutate(cells, value = sf_vals),
    vintage = vintage
  )
}

.wbi_gwater_data <- function(
  intake_scale = 1,
  ref_scale = 1,
  water_scale = 1,
  zero_blue = FALSE
) {
  tibble::tribble(
    ~component, ~grass_water_m3, ~grass_intake_dm_t, ~reference_dm_t,
    ~value_fraction,
    "green",    2000,            60,                 200,
    0.40,
    "blue",     500,             60,                 200,
    0.40
  ) |>
    dplyr::mutate(
      grass_water_m3 = dplyr::if_else(
        isTRUE(zero_blue) & .data$component == "blue",
        0,
        .data$grass_water_m3 * water_scale
      ),
      grass_intake_dm_t = .data$grass_intake_dm_t * intake_scale,
      reference_dm_t = .data$reference_dm_t * ref_scale,
      source_water = "Offline LPJmL grassland ET fixture",
      source_intake = "Offline herd feed intake fixture",
      source_reference = "Offline grazing reference biomass fixture",
      reference_basis = "max_grazing_yield",
      reference_status = "sourced",
      water_scenario = "scen_a",
      reference_scenario = "scen_a",
      source_fraction = "Offline economic allocation fixture"
    )
}

.wbi_livestock_data <- function(
  exp_scale = 1,
  drink_rates = c(40, 12),
  serv_rates = c(10, 3),
  drink_fracs = c(0.85, 0.80),
  serv_fracs = c(0.30, 0.25)
) {
  polity <- tibble::tibble(year = 2000L, area_code = 203L) |>
    whep::add_polity_code() |>
    dplyr::pull("polity_code")

  inventory <- tibble::tribble(
    ~exposure_id, ~cohort,     ~animal_days, ~rate_id,
    "cow_lac",    "lactating", 36500,        "r_lac",
    "cow_young",  "young",     18250,        "r_yng"
  ) |>
    dplyr::mutate(
      year = 2000L,
      reporting_polity_code = polity,
      item_cbs_code = 960L,
      production_system = "mixed",
      animal_days = .data$animal_days * exp_scale,
      period_start = as.Date("2000-01-01"),
      period_end = as.Date("2000-12-31"),
      inventory_source = "Offline synthetic herd inventory",
      inventory_scope = "Complete two-cohort herd"
    )

  exposure <- inventory |>
    dplyr::select(-"inventory_source", -"inventory_scope") |>
    dplyr::mutate(
      assessment_period = "calendar_year_2000",
      exposure_source = "Offline synthetic exposure",
      exposure_basis = "assumed"
    )

  rates <- tibble::tribble(
    ~rate_id, ~cohort,     ~drinking_l_day, ~service_l_day,
    "r_lac",  "lactating", drink_rates[1L], serv_rates[1L],
    "r_yng",  "young",     drink_rates[2L], serv_rates[2L]
  ) |>
    dplyr::mutate(
      item_cbs_code = 960L,
      production_system = "mixed",
      rate_source = "Offline synthetic rate table",
      rate_basis = "assumed",
      quantity_basis = "withdrawal"
    )

  consumption <- tibble::tribble(
    ~rate_id, ~drinking_fraction, ~service_fraction,
    "r_lac",  drink_fracs[1L],    serv_fracs[1L],
    "r_yng",  drink_fracs[2L],    serv_fracs[2L]
  ) |>
    dplyr::mutate(
      consumption_source = "Offline water balance",
      consumption_basis = "assumed"
    )

  list(
    inventory = inventory,
    exposure = exposure,
    rates = rates,
    consumption = consumption
  )
}

.wbi_dairy_row <- function(
  animal_days = 1000,
  dmi = 20.6,
  milk = 26.5,
  ddm = 48.1,
  tmin = 0.1,
  rain = 1.3
) {
  tibble::tibble(
    animal_days = animal_days,
    item_cbs_code = 960L,
    cohort = "lactating",
    production_system = "free_stall_tmr",
    dry_matter_intake_kg_day = dmi,
    milk_kg_day = milk,
    diet_dry_matter_percent = ddm,
    minimum_temperature_c = tmin,
    rainfall_mm_day = rain
  )
}

.wbi_lid_band_vocab <- function() {
  path <- system.file("extdata", "lpjml_cft_bands.csv", package = "whep")
  utils::read.csv(path, stringsAsFactors = FALSE) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$output == "cftfrac") |>
    dplyr::select("band", "band_name")
}

.wbi_lid_data <- function(depth_scale = 1, years = 2010L) {
  month_wt <- c(0, 0, 0, 0, 1, 2, 4, 3, 2, 0, 0, 0)
  stands <- tibble::tribble(
    ~lon, ~lat, ~band_name,                    ~stand_frac, ~peak_mm,
    0.25, 0.25, "irrigated maize",             0.20,        10,
    0.25, 0.25, "rainfed maize",               0.30,        0,
    0.25, 0.25, "irrigated rice",              0.10,        50,
    0.25, 0.25, "rainfed rice",                0.05,        20,
    0.25, 0.25, "irrigated others",            0.10,        30,
    0.25, 0.25, "rainfed others",              0.20,        0,
    0.25, 0.25, "irrigated temperate cereals", 0.05,        15,
    0.25, 0.25, "irrigated tropical cereals",  0.15,        5,
    0.75, 0.25, "rainfed maize",               0.50,        0
  )
  vocab <- .wbi_lid_band_vocab()
  bg <- tidyr::expand_grid(
    lon = 10.25,
    lat = 10.25,
    vocab,
    stand_frac = 0,
    peak_mm = 0
  )
  base <- dplyr::bind_rows(stands, bg) |>
    dplyr::select(-dplyr::any_of("band")) |>
    dplyr::left_join(vocab, by = "band_name") |>
    tidyr::expand_grid(year = as.integer(years))

  airrig <- base |>
    tidyr::expand_grid(month = 1:12) |>
    dplyr::mutate(
      value = .data$peak_mm * depth_scale * month_wt[.data$month]
    ) |>
    dplyr::select("lon", "lat", "year", "month", "band", "band_name", "value")

  sf <- dplyr::select(
    base,
    "lon",
    "lat",
    "year",
    "band",
    "band_name",
    value = "stand_frac"
  )

  vintage <- tibble::tibble(
    lpjml_version = "LPJmL C Version 6.1.1",
    lpjml_git_hash = "e6e6c42b",
    lpjml_run = "offline_lid_fixture, started Mon Aug 31 14:13:10 2026"
  )

  list(airrig_month = airrig, stand_frac = sf, vintage = vintage)
}

.wbi_lid_areas <- function(ha_scale = 1, years = 2010L) {
  tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 0.25, "ARM-1991-2025", 56L,             30,          20,
    0.25, 0.25, "ARM-1991-2025", 27L,             5,           10,
    0.25, 0.25, "ARM-1991-2025", 388L,            0,           8,
    0.25, 0.25, "ARM-1991-2025", 89L,             0,           30,
    0.25, 0.25, "ARM-1991-2025", 94L,             0,           10,
    0.75, 0.25, "ARM-1991-2025", 56L,             50,          2
  ) |>
    tidyr::expand_grid(year = as.integer(years)) |>
    dplyr::mutate(
      rainfed_ha = .data$rainfed_ha * ha_scale,
      irrigated_ha = .data$irrigated_ha * ha_scale
    )
}

# ---- 1. Blue + Green = Total conservation & non-negativity ------------------

testthat::test_that("water balance and CFT consumption conserve blue+green", {
  inputs <- .wbi_wb_inputs(border_split = TRUE)

  method_sets <- list(
    list(
      drainage = "seepage",
      runoff = "total_minus_seepage",
      blue_green = "cft_native"
    ),
    list(
      drainage = "seepage",
      runoff = "surface_lateral",
      blue_green = "cft_native"
    ),
    list(
      drainage = "residual",
      runoff = "surface_lateral",
      blue_green = "cft_native"
    ),
    list(
      drainage = "seepage",
      runoff = "total_minus_seepage",
      blue_green = "irrig_share"
    ),
    list(
      drainage = "residual",
      runoff = "surface_lateral",
      blue_green = "irrig_share"
    )
  )

  purrr::walk(method_sets, \(m) {
    purrr::walk(c("grid", "polity"), \(res) {
      wb <- whep::build_water_balance(
        method = m,
        resolution = res,
        data = inputs
      )
      testthat::expect_equal(
        wb$prec_mm + wb$irrig_mm,
        wb$water_input_mm,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        wb$aet_blue_mm + wb$aet_green_mm,
        wb$aet_mm,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        wb$aet_mm + wb$runoff_mm + wb$drainage_mm + wb$soil_water_change_mm,
        wb$water_input_mm,
        tolerance = 1e-9
      )
      nonneg_cols <- c(
        "water_input_mm",
        "prec_mm",
        "irrig_mm",
        "aet_mm",
        "aet_blue_mm",
        "aet_green_mm",
        "blue_consump_mm",
        "green_consump_mm",
        "cft_nir_mm",
        "drainage_mm",
        "runoff_mm"
      )
      purrr::walk(nonneg_cols, \(col) {
        testthat::expect_true(all(wb[[col]] >= 0))
        testthat::expect_true(all(is.finite(wb[[col]])))
      })
      testthat::expect_true(all(wb$aet_blue_mm <= wb$aet_mm + 1e-10))
      testthat::expect_true(all(wb$aet_green_mm <= wb$aet_mm + 1e-10))
    })
  })

  # Exact cross-builder reconciliation: build_crop_water_consumption() summed
  # over bands equals build_water_balance() at grid and polity resolutions.
  wb_grid <- whep::build_water_balance(resolution = "grid", data = inputs) |>
    dplyr::distinct(
      .data$lon,
      .data$lat,
      .data$year,
      .keep_all = TRUE
    ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year)
  cwc_grid <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = inputs
  )
  cwc_cell <- cwc_grid |>
    dplyr::summarise(
      blue_consump_mm = sum(.data$blue_consump_mm),
      green_consump_mm = sum(.data$green_consump_mm),
      cft_nir_mm = sum(.data$cft_nir_mm),
      .by = c("lon", "lat", "year")
    ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year)

  testthat::expect_equal(
    cwc_cell$blue_consump_mm,
    wb_grid$blue_consump_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwc_cell$green_consump_mm,
    wb_grid$green_consump_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwc_cell$cft_nir_mm,
    wb_grid$cft_nir_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwc_cell$blue_consump_mm + cwc_cell$green_consump_mm,
    wb_grid$blue_consump_mm + wb_grid$green_consump_mm,
    tolerance = 1e-12
  )

  # Polity volumes (m3) / (10 * polity land area ha) == polity depth (mm).
  wb_pol <- whep::build_water_balance(resolution = "polity", data = inputs) |>
    dplyr::arrange(.data$polity_code, .data$year)
  cwc_pol <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = inputs
  )
  pol_wt <- inputs$cell_polity |>
    dplyr::summarise(
      area_ha = sum(.data$polity_frac * .data$cell_area_ha),
      .by = "polity_code"
    )
  cwc_pol_tot <- cwc_pol |>
    dplyr::summarise(
      blue_m3 = sum(.data$blue_consump_m3),
      green_m3 = sum(.data$green_consump_m3),
      nir_m3 = sum(.data$cft_nir_m3),
      .by = c("polity_code", "year")
    ) |>
    dplyr::left_join(pol_wt, by = "polity_code") |>
    dplyr::arrange(.data$polity_code, .data$year)

  testthat::expect_equal(
    cwc_pol_tot$blue_m3 / (cwc_pol_tot$area_ha * 10),
    wb_pol$blue_consump_mm,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    cwc_pol_tot$green_m3 / (cwc_pol_tot$area_ha * 10),
    wb_pol$green_consump_mm,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    (cwc_pol_tot$blue_m3 + cwc_pol_tot$green_m3) /
      (cwc_pol_tot$area_ha * 10),
    wb_pol$blue_consump_mm + wb_pol$green_consump_mm,
    tolerance = 1e-10
  )

  # Disjoint band partition additivity & whole-cell budget invariance.
  b1 <- c("rainfed maize", "irrigated maize")
  b2 <- "rainfed grassland"
  wb_b1 <- whep::build_water_balance(
    resolution = "grid",
    bands = b1,
    data = inputs
  )
  wb_b2 <- whep::build_water_balance(
    resolution = "grid",
    bands = b2,
    data = inputs
  )
  wb_all <- whep::build_water_balance(resolution = "grid", data = inputs)

  testthat::expect_equal(
    wb_b1$blue_consump_mm + wb_b2$blue_consump_mm,
    wb_all$blue_consump_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    wb_b1$green_consump_mm + wb_b2$green_consump_mm,
    wb_all$green_consump_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    wb_b1$cft_nir_mm + wb_b2$cft_nir_mm,
    wb_all$cft_nir_mm,
    tolerance = 1e-12
  )
  testthat::expect_identical(wb_b1$aet_blue_mm, wb_all$aet_blue_mm)
  testthat::expect_identical(wb_b1$aet_green_mm, wb_all$aet_green_mm)
  testthat::expect_identical(wb_b2$aet_mm, wb_all$aet_mm)

  # Row-order permutation invariance (aligned fast path vs joined path).
  shuffled <- inputs
  shuffled$cft_consump_water_b <- inputs$cft_consump_water_b[
    rev(seq_len(nrow(inputs$cft_consump_water_b))),
  ]
  shuffled$stand_frac <- inputs$stand_frac[
    c(3L, 1L, 5L, 2L, 6L, 4L),
  ]
  cwc_shuf <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = shuffled
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band_name)
  cwc_orig <- cwc_grid |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band_name)
  testthat::expect_equal(cwc_shuf, cwc_orig, tolerance = 1e-12)
})

# ---- 2. Crop water use & grazing blue-green + border-cell conservation ------

testthat::test_that("crop water use and grazing conserve blue+green shares", {
  cwu_in <- .wbi_cwu_data(border_split = TRUE)
  cwu_grid <- whep::build_crop_water_use(resolution = "grid", data = cwu_in)
  cwu_pol <- whep::build_crop_water_use(resolution = "polity", data = cwu_in)

  # Grid identity: airrig_cell_mm == airrig_stand_mm * stand_frac <= stand_mm.
  testthat::expect_equal(
    cwu_grid$airrig_cell_mm,
    cwu_grid$airrig_stand_mm * cwu_grid$stand_frac,
    tolerance = 1e-12
  )
  testthat::expect_true(all(cwu_grid$airrig_stand_mm >= 0))
  testthat::expect_true(all(cwu_grid$airrig_cell_mm >= 0))
  testthat::expect_true(all(
    cwu_grid$airrig_cell_mm <= cwu_grid$airrig_stand_mm + 1e-12
  ))
  testthat::expect_true(all(cwu_pol$airrig_stand_mm >= 0))
  testthat::expect_true(all(cwu_pol$airrig_cell_mm >= 0))
  testthat::expect_true(all(
    cwu_pol$airrig_cell_mm <= cwu_pol$airrig_stand_mm + 1e-12
  ))

  # Border-cell volume conservation: summing weighted polity depths across
  # polities reproduces total cell-depth across unique cells exactly.
  pol_weights <- cwu_grid |>
    dplyr::summarise(
      cw = sum(.data$cell_area_frac),
      sw = sum(.data$cell_area_frac * .data$stand_frac),
      .by = c("polity_code", "year", "month", "band", "band_name")
    )
  pol_check <- dplyr::left_join(
    cwu_pol,
    pol_weights,
    by = c("polity_code", "year", "month", "band", "band_name")
  )
  testthat::expect_equal(
    pol_check$airrig_cell_mm * pol_check$cw,
    pol_check$airrig_stand_mm * pol_check$sw,
    tolerance = 1e-10
  )
  unique_cells <- cwu_grid |>
    dplyr::distinct(
      .data$lon,
      .data$lat,
      .data$year,
      .data$month,
      .data$band_name,
      .keep_all = TRUE
    )
  testthat::expect_equal(
    sum(pol_check$airrig_cell_mm * pol_check$cw),
    sum(unique_cells$airrig_cell_mm),
    tolerance = 1e-10
  )

  # LPJmL native grassland ET: blue + green total, area bounds, symmetry.
  gwlp_in <- .wbi_gwlp_data()
  gwlp <- whep::build_grazing_water_lpjml(years = 2010L, data = gwlp_in)

  testthat::expect_true(all(gwlp$grass_area_ha >= 0))
  testthat::expect_true(all(gwlp$grass_water_m3 >= 0))
  testthat::expect_equal(
    gwlp$grass_area_ha,
    gwlp$stand_frac * gwlp$cell_area_ha,
    tolerance = 1e-10
  )
  pos <- dplyr::filter(gwlp, .data$stand_frac > 0)
  testthat::expect_equal(
    pos$grass_water_m3,
    pos$water_mm * pos$grass_area_ha * 10,
    tolerance = 1e-8
  )

  # Blue + Green total volume equals combined depth * area * 10 per stand.
  bg_tot <- pos |>
    dplyr::summarise(
      tot_mm = sum(.data$water_mm),
      tot_m3 = sum(.data$grass_water_m3),
      area_ha = .data$grass_area_ha[[1L]],
      .by = c("lon", "lat", "year", "band_name")
    )
  testthat::expect_equal(
    bg_tot$tot_m3,
    bg_tot$tot_mm * bg_tot$area_ha * 10,
    tolerance = 1e-8
  )

  # Combined stand area per cell never exceeds cell area.
  cell_cov <- gwlp |>
    dplyr::filter(.data$component == "green") |>
    dplyr::summarise(
      grass_ha = sum(.data$grass_area_ha),
      cell_ha = .data$cell_area_ha[[1L]],
      .by = c("lon", "lat", "year")
    )
  testthat::expect_true(all(cell_cov$grass_ha <= cell_cov$cell_ha + 1e-8))

  # Spherical cell-area symmetry (+lat == -lat) and equator -> pole decrease.
  lat_areas <- gwlp |>
    dplyr::distinct(.data$lat, .data$cell_area_ha)
  a_eq <- lat_areas$cell_area_ha[lat_areas$lat == 0.25]
  a_40n <- lat_areas$cell_area_ha[lat_areas$lat == 40.25]
  a_40s <- lat_areas$cell_area_ha[lat_areas$lat == -40.25]
  a_70n <- lat_areas$cell_area_ha[lat_areas$lat == 70.25]
  testthat::expect_equal(a_40n, a_40s, tolerance = 1e-10)
  testthat::expect_gt(a_eq, a_40n)
  testthat::expect_gt(a_40n, a_70n)

  # Grazing attribution partition conservation across all three methods.
  gw_in <- .wbi_gwater_data()
  purrr::walk(c("biomass_allocation", "occupation", "value_allocation"), \(m) {
    res <- whep::calculate_grazing_water(gw_in, method = m)
    testthat::expect_equal(
      res$water_attributed_m3 + res$water_unallocated_m3,
      res$grass_water_m3,
      tolerance = 1e-10
    )
    testthat::expect_true(all(res$water_attributed_m3 >= 0))
    testthat::expect_true(all(res$water_unallocated_m3 >= 0))
    testthat::expect_true(all(
      res$water_attributed_m3 <= res$grass_water_m3 + 1e-10
    ))
    testthat::expect_true(all(
      res$allocation_fraction >= 0 & res$allocation_fraction <= 1
    ))
    # Cross-component Blue + Green sum conservation.
    testthat::expect_equal(
      sum(res$water_attributed_m3),
      res$allocation_fraction[[1L]] * sum(res$grass_water_m3),
      tolerance = 1e-10
    )
    testthat::expect_equal(
      sum(res$water_attributed_m3) + sum(res$water_unallocated_m3),
      sum(res$grass_water_m3),
      tolerance = 1e-10
    )
  })

  # Composition: build_grazing_water_lpjml() feeds calculate_grazing_water().
  occ <- whep::calculate_grazing_water(gwlp, method = "occupation")
  testthat::expect_equal(occ$water_attributed_m3, gwlp$grass_water_m3)
  testthat::expect_true(all(occ$water_unallocated_m3 == 0))
})

# ---- 3. Rainfed / dryland boundary conditions & rainfed-blue guards ---------

testthat::test_that("rainfed and dryland boundaries yield zero blue water", {
  # build_water_balance() with zero irrigation (irrig_share).
  wb_rf_in <- .wbi_wb_inputs(rainfed_only = TRUE)
  wb_share <- whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "grid",
    data = wb_rf_in
  )
  testthat::expect_true(all(wb_share$irrig_mm == 0))
  testthat::expect_true(all(wb_share$aet_blue_mm == 0))
  testthat::expect_true(all(wb_share$blue_consump_mm == 0))
  testthat::expect_equal(wb_share$aet_green_mm, wb_share$aet_mm)
  testthat::expect_equal(wb_share$water_input_mm, wb_share$prec_mm)

  # build_water_balance() and build_crop_water_consumption() with rainfed
  # CFT bands only (cft_native).
  wb_cft <- whep::build_water_balance(
    method = list(blue_green = "cft_native"),
    resolution = "grid",
    data = wb_rf_in
  )
  testthat::expect_true(all(wb_cft$aet_blue_mm == 0))
  testthat::expect_true(all(wb_cft$blue_consump_mm == 0))
  testthat::expect_true(all(wb_cft$cft_nir_mm == 0))
  testthat::expect_equal(wb_cft$aet_green_mm, wb_cft$aet_mm)

  cwc_rf_g <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = wb_rf_in
  )
  cwc_rf_p <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = wb_rf_in
  )
  testthat::expect_true(all(cwc_rf_g$blue_consump_mm == 0))
  testthat::expect_true(all(cwc_rf_g$cft_nir_mm == 0))
  testthat::expect_true(all(cwc_rf_g$green_consump_mm > 0))
  testthat::expect_true(all(cwc_rf_p$blue_consump_m3 == 0))
  testthat::expect_true(all(cwc_rf_p$cft_nir_m3 == 0))
  testthat::expect_true(all(cwc_rf_p$green_consump_m3 > 0))

  # build_crop_water_use(): zero irrigation depth -> 0 applied water.
  cwu_zdepth <- .wbi_cwu_data(depth_scale = 0)
  out_zd_g <- whep::build_crop_water_use("grid", data = cwu_zdepth)
  out_zd_p <- whep::build_crop_water_use("polity", data = cwu_zdepth)
  testthat::expect_true(all(out_zd_g$airrig_stand_mm == 0))
  testthat::expect_true(all(out_zd_g$airrig_cell_mm == 0))
  testthat::expect_true(all(out_zd_p$airrig_stand_mm == 0))
  testthat::expect_true(all(out_zd_p$airrig_cell_mm == 0))

  # build_crop_water_use(): zero irrigated stand area leaves zero irrigated
  # crop rows.
  cwu_zirrig <- .wbi_cwu_data(zero_irrig_stands = TRUE)
  out_zi <- whep::build_crop_water_use("grid", data = cwu_zirrig)
  testthat::expect_false(any(startsWith(out_zi$band_name, "irrigated")))

  # Grazing: zero blue depth -> identically zero blue volume and attribution.
  gwlp_zblue <- whep::build_grazing_water_lpjml(
    years = 2010L,
    data = .wbi_gwlp_data(zero_blue = TRUE)
  )
  blue_rows <- dplyr::filter(gwlp_zblue, .data$component == "blue")
  testthat::expect_true(all(blue_rows$grass_water_m3 == 0))

  gw_zblue <- .wbi_gwater_data(zero_blue = TRUE)
  purrr::walk(c("biomass_allocation", "occupation", "value_allocation"), \(m) {
    res <- whep::calculate_grazing_water(gw_zblue, method = m)
    b <- dplyr::filter(res, .data$component == "blue")
    g <- dplyr::filter(res, .data$component == "green")
    testthat::expect_identical(b$water_attributed_m3, 0)
    testthat::expect_identical(b$water_unallocated_m3, 0)
    testthat::expect_gt(g$water_attributed_m3, 0)
  })

  # .lpjml_irrig_depth(): rainfed regime rows always have irrig_mm == 0, even
  # for rice whose LPJmL rainfed paddy band carries applied water.
  lid_in <- .wbi_lid_data()
  lid_crop <- whep:::.lid_crop_depth(data = lid_in)
  rice_crop <- dplyr::filter(
    lid_crop,
    .data$lon == 0.25,
    .data$lpjml_crop == "rice"
  )
  testthat::expect_gt(rice_crop$irrig_mm_rainfed, 0)

  lid_out <- whep:::.lpjml_irrig_depth(
    areas = .wbi_lid_areas(),
    data = lid_in
  )
  rf_rows <- dplyr::filter(lid_out, .data$water_regime == "rainfed")
  testthat::expect_gt(nrow(rf_rows), 0L)
  testthat::expect_true(all(rf_rows$irrig_mm == 0))
  testthat::expect_true(all(rf_rows$method_irrig_depth == "rainfed_regime"))

  # Rainfed-only areas emit exclusively rainfed rows with 0 mm irrigation.
  rf_areas <- .wbi_lid_areas() |>
    dplyr::mutate(irrigated_ha = 0) |>
    dplyr::filter(.data$rainfed_ha > 0)
  rf_only <- whep:::.lpjml_irrig_depth(areas = rf_areas, data = lid_in)
  testthat::expect_true(all(rf_only$water_regime == "rainfed"))
  testthat::expect_true(all(rf_only$irrig_mm == 0))

  # Rainfed blue-water defect (>10% blue on rainfed band): warns in
  # build_water_balance() and build_crop_water_consumption(), aborts in
  # build_grazing_water_lpjml().
  bad_rf <- wb_rf_in
  bad_rf$cft_consump_water_b$value <- 300
  testthat::expect_warning(
    whep::build_water_balance(data = bad_rf),
    class = "whep_rainfed_blue_water"
  )
  testthat::expect_warning(
    whep::build_crop_water_consumption(data = bad_rf),
    class = "whep_rainfed_blue_water"
  )

  bad_gwlp <- .wbi_gwlp_data()
  rf_mask <- bad_gwlp$blue$band_name == "rainfed grassland"
  bad_gwlp$blue$value[rf_mask] <- 200
  testthat::expect_error(
    whep::build_grazing_water_lpjml(years = 2010L, data = bad_gwlp),
    class = "whep_lpjml_rainfed_blue_water"
  )
})

# ---- 4. Zero-activity boundary conditions -----------------------------------

testthat::test_that("zero-activity boundaries yield zero water volumes", {
  # build_crop_water_use(): all-zero stand_frac -> empty schema, zero water.
  cwu_zsf <- .wbi_cwu_data(stand_scale = 0)
  out_zsf_g <- whep::build_crop_water_use("grid", data = cwu_zsf)
  out_zsf_p <- whep::build_crop_water_use("polity", data = cwu_zsf)
  testthat::expect_identical(nrow(out_zsf_g), 0L)
  testthat::expect_identical(nrow(out_zsf_p), 0L)
  testthat::expect_true(all(
    c("airrig_stand_mm", "airrig_cell_mm") %in% names(out_zsf_g)
  ))
  testthat::expect_true(all(
    c("airrig_stand_mm", "airrig_cell_mm") %in% names(out_zsf_p)
  ))

  # build_crop_water_consumption(): zero stand_frac on one cell's irrigated
  # band yields zero depth and zero polity volume for that polity while
  # keeping other cells positive; zeroing all positive-blue stands aborts as
  # an absent-input guard; 0-row inputs return empty schema.
  wb_in <- .wbi_wb_inputs()
  wb_zband <- wb_in
  is_ir_cell <- wb_zband$stand_frac$band_name == "irrigated maize" &
    wb_zband$stand_frac$lon > 0
  wb_zband$stand_frac$value[is_ir_cell] <- 0
  cwc_zb_g <- whep::build_crop_water_consumption("grid", data = wb_zband)
  cwc_zb_p <- whep::build_crop_water_consumption("polity", data = wb_zband)
  ir_g <- dplyr::filter(
    cwc_zb_g,
    .data$band_name == "irrigated maize",
    .data$lon > 0
  )
  ir_p <- dplyr::filter(
    cwc_zb_p,
    .data$band_name == "irrigated maize",
    .data$polity_code == "ARM-1991-2025"
  )
  testthat::expect_true(all(ir_g$blue_consump_mm == 0))
  testthat::expect_true(all(ir_g$green_consump_mm == 0))
  testthat::expect_true(all(ir_g$cft_nir_mm == 0))
  testthat::expect_true(all(ir_p$stand_area_ha == 0))
  testthat::expect_true(all(ir_p$blue_consump_m3 == 0))
  testthat::expect_true(all(ir_p$green_consump_m3 == 0))
  testthat::expect_true(all(ir_p$cft_nir_m3 == 0))

  wb_zall_ir <- wb_in
  wb_zall_ir$stand_frac$value[
    wb_zall_ir$stand_frac$band_name == "irrigated maize"
  ] <- 0
  testthat::expect_error(
    whep::build_crop_water_consumption("grid", data = wb_zall_ir),
    class = "whep_absent_input"
  )

  empty_cft <- wb_in$stand_frac[0L, ]
  cwc_e_g <- whep::build_crop_water_consumption(
    "grid",
    data = list(
      cft_consump_water_b = empty_cft,
      cft_consump_water_g = empty_cft,
      cft_nir = empty_cft,
      stand_frac = empty_cft
    )
  )
  cwc_e_p <- whep::build_crop_water_consumption(
    "polity",
    data = list(
      cft_consump_water_b = empty_cft,
      cft_consump_water_g = empty_cft,
      cft_nir = empty_cft,
      stand_frac = empty_cft,
      cell_polity = wb_in$cell_polity
    )
  )
  testthat::expect_identical(nrow(cwc_e_g), 0L)
  testthat::expect_identical(nrow(cwc_e_p), 0L)

  # build_grazing_water_lpjml(): all-zero stands with NA depths -> 0 m3.
  gwlp_z <- whep::build_grazing_water_lpjml(
    years = 2010L,
    data = .wbi_gwlp_data(all_zero_sf = TRUE)
  )
  testthat::expect_true(all(gwlp_z$grass_area_ha == 0))
  testthat::expect_true(all(gwlp_z$grass_water_m3 == 0))
  testthat::expect_true(all(gwlp_z$water_input_status == "no_grass_stand"))

  # calculate_grazing_water(): zero intake (including 0/0 reference) -> 0
  # attributed; zero value_fraction -> 0 attributed; zero ET -> 0 everywhere.
  gw_zint <- .wbi_gwater_data(intake_scale = 0)
  res_zi <- whep::calculate_grazing_water(gw_zint, "biomass_allocation")
  testthat::expect_true(all(res_zi$allocation_fraction == 0))
  testthat::expect_true(all(res_zi$water_attributed_m3 == 0))
  testthat::expect_equal(res_zi$water_unallocated_m3, gw_zint$grass_water_m3)

  gw_z00 <- .wbi_gwater_data(intake_scale = 0, ref_scale = 0)
  res_z00 <- whep::calculate_grazing_water(gw_z00, "biomass_allocation")
  testthat::expect_true(all(res_z00$allocation_fraction == 0))
  testthat::expect_true(all(res_z00$water_attributed_m3 == 0))
  testthat::expect_equal(res_z00$water_unallocated_m3, gw_z00$grass_water_m3)

  gw_zval <- .wbi_gwater_data() |>
    dplyr::mutate(value_fraction = 0)
  res_zv <- whep::calculate_grazing_water(gw_zval, "value_allocation")
  testthat::expect_true(all(res_zv$water_attributed_m3 == 0))
  testthat::expect_equal(res_zv$water_unallocated_m3, gw_zval$grass_water_m3)

  gw_zet <- .wbi_gwater_data(water_scale = 0)
  purrr::walk(c("biomass_allocation", "occupation", "value_allocation"), \(m) {
    res <- whep::calculate_grazing_water(gw_zet, method = m)
    testthat::expect_true(all(res$water_attributed_m3 == 0))
    testthat::expect_true(all(res$water_unallocated_m3 == 0))
  })

  # calculate_livestock_water(): zero animal_days -> 0 drinking, service,
  # direct, and consumption volumes while retaining cohort rates.
  ls_z <- .wbi_livestock_data(exp_scale = 0)
  lw_z <- whep::calculate_livestock_water(
    ls_z$exposure,
    ls_z$rates,
    ls_z$consumption
  )
  testthat::expect_true(all(lw_z$drinking_m3 == 0))
  testthat::expect_true(all(lw_z$service_m3 == 0))
  testthat::expect_true(all(lw_z$direct_water_m3 == 0))
  testthat::expect_true(all(lw_z$consumption_m3 == 0))
  testthat::expect_equal(lw_z$drinking_l_day, ls_z$rates$drinking_l_day)

  # Zero rates -> 0 direct water even with positive animal_days.
  ls_zr <- .wbi_livestock_data(drink_rates = c(0, 0), serv_rates = c(0, 0))
  lw_zr <- whep::calculate_livestock_water(
    ls_zr$exposure,
    ls_zr$rates,
    ls_zr$consumption
  )
  testthat::expect_true(all(lw_zr$direct_water_m3 == 0))
  testthat::expect_true(all(lw_zr$consumption_m3 == 0))

  # estimate_dairy_drinking(): zero animal_days -> 0 drinking_m3 for all 3
  # methods while preserving positive per-cow-day rate.
  dairy_z <- .wbi_dairy_row(animal_days = 0)
  purrr::walk(c("cardot_table5", "cardot_abstract", "legacy_adult"), \(m) {
    est <- whep::estimate_dairy_drinking(dairy_z, method = m)
    testthat::expect_identical(est$drinking_m3, 0)
    testthat::expect_gt(est$drinking_l_day, 0)
  })

  # as_annual_livestock_water(): zero animal_days & zero consumption -> 0.
  ann_led_z <- lw_z |>
    dplyr::mutate(
      water_origin = "surface_or_groundwater",
      consumption_boundary = "net_freshwater_consumption",
      boundary_source = "Offline boundary"
    )
  ann_z <- whep::as_annual_livestock_water(ann_led_z, ls_z$inventory)
  testthat::expect_true(all(ann_z$impact_u == 0))
  testthat::expect_true(all(ann_z$coverage_status == "matched"))

  # .lpjml_irrig_depth(): all-zero hectares or 0-row areas -> 0 rows.
  lid_in <- .wbi_lid_data()
  lid_zha <- whep:::.lpjml_irrig_depth(
    areas = .wbi_lid_areas(ha_scale = 0),
    data = lid_in
  )
  lid_empty <- whep:::.lpjml_irrig_depth(
    areas = .wbi_lid_areas()[0L, ],
    data = lid_in
  )
  testthat::expect_identical(nrow(lid_zha), 0L)
  testthat::expect_identical(nrow(lid_empty), 0L)
  testthat::expect_identical(names(lid_zha), names(lid_empty))
})

# ---- 5. Exact scaling linearity & per-unit intensity invariance -------------

testthat::test_that("scaling inputs scales volumes and keeps intensity", {
  k <- 2

  # build_crop_water_consumption(): doubling stand_frac doubles depths and
  # volumes while keeping per-hectare intensity (m3/ha) strictly invariant.
  cwc_1_g <- whep::build_crop_water_consumption(
    "grid",
    data = .wbi_wb_inputs(stand_scale = 1)
  )
  cwc_2_g <- whep::build_crop_water_consumption(
    "grid",
    data = .wbi_wb_inputs(stand_scale = 1.4)
  )
  testthat::expect_equal(
    cwc_2_g$blue_consump_mm,
    1.4 * cwc_1_g$blue_consump_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwc_2_g$green_consump_mm,
    1.4 * cwc_1_g$green_consump_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwc_2_g$cft_nir_mm,
    1.4 * cwc_1_g$cft_nir_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwc_2_g$blue_consump_mm / cwc_2_g$stand_frac,
    cwc_1_g$blue_consump_mm / cwc_1_g$stand_frac,
    tolerance = 1e-12
  )

  cwc_1_p <- whep::build_crop_water_consumption(
    "polity",
    data = .wbi_wb_inputs(area_scale = 1)
  )
  cwc_2_p <- whep::build_crop_water_consumption(
    "polity",
    data = .wbi_wb_inputs(area_scale = k)
  )
  testthat::expect_equal(
    cwc_2_p$stand_area_ha,
    k * cwc_1_p$stand_area_ha,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    cwc_2_p$blue_consump_m3,
    k * cwc_1_p$blue_consump_m3,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    cwc_2_p$green_consump_m3,
    k * cwc_1_p$green_consump_m3,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    cwc_2_p$blue_consump_m3 / cwc_2_p$stand_area_ha,
    cwc_1_p$blue_consump_m3 / cwc_1_p$stand_area_ha,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    cwc_2_p$green_consump_m3 / cwc_2_p$stand_area_ha,
    cwc_1_p$green_consump_m3 / cwc_1_p$stand_area_ha,
    tolerance = 1e-10
  )

  # build_water_balance() polity depths are invariant to uniform area scaling.
  wb_1_p <- whep::build_water_balance(
    resolution = "polity",
    data = .wbi_wb_inputs(area_scale = 1)
  )
  wb_2_p <- whep::build_water_balance(
    resolution = "polity",
    data = .wbi_wb_inputs(area_scale = k)
  )
  testthat::expect_equal(wb_2_p$aet_mm, wb_1_p$aet_mm, tolerance = 1e-12)
  testthat::expect_equal(
    wb_2_p$aet_blue_mm,
    wb_1_p$aet_blue_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    wb_2_p$drainage_mm,
    wb_1_p$drainage_mm,
    tolerance = 1e-12
  )

  # build_crop_water_use(): doubling stand_frac doubles airrig_cell_mm while
  # preserving airrig_stand_mm (per-stand intensity) at grid and polity;
  # doubling depth doubles both; scaling cell_area_frac leaves polity depth
  # invariant.
  cwu_base_g <- whep::build_crop_water_use("grid", data = .wbi_cwu_data())
  cwu_2sf_g <- whep::build_crop_water_use(
    "grid",
    data = .wbi_cwu_data(stand_scale = k)
  )
  cwu_base_p <- whep::build_crop_water_use(
    "polity",
    data = .wbi_cwu_data(border_split = TRUE)
  )
  cwu_2sf_p <- whep::build_crop_water_use(
    "polity",
    data = .wbi_cwu_data(stand_scale = k, border_split = TRUE)
  )
  cwu_2d_p <- whep::build_crop_water_use(
    "polity",
    data = .wbi_cwu_data(depth_scale = k, border_split = TRUE)
  )
  cwu_2cf_p <- whep::build_crop_water_use(
    "polity",
    data = .wbi_cwu_data(frac_scale = 0.5, border_split = TRUE)
  )

  testthat::expect_equal(
    cwu_2sf_g$airrig_stand_mm,
    cwu_base_g$airrig_stand_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwu_2sf_g$airrig_cell_mm,
    k * cwu_base_g$airrig_cell_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwu_2sf_p$airrig_stand_mm,
    cwu_base_p$airrig_stand_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwu_2sf_p$airrig_cell_mm,
    k * cwu_base_p$airrig_cell_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwu_2d_p$airrig_stand_mm,
    k * cwu_base_p$airrig_stand_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwu_2d_p$airrig_cell_mm,
    k * cwu_base_p$airrig_cell_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwu_2cf_p$airrig_stand_mm,
    cwu_base_p$airrig_stand_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cwu_2cf_p$airrig_cell_mm,
    cwu_base_p$airrig_cell_mm,
    tolerance = 1e-12
  )

  # Grazing: scaling stand_frac scales grass_water_m3 and preserves water_mm;
  # scaling intake doubles attributed water and preserves m3/t DM intensity;
  # scaling both intake and reference leaves allocation invariant.
  gwlp_1 <- whep::build_grazing_water_lpjml(
    years = 2010L,
    data = .wbi_gwlp_data(sf_scale = 1)
  )
  gwlp_s <- whep::build_grazing_water_lpjml(
    years = 2010L,
    data = .wbi_gwlp_data(sf_scale = 1.5)
  )
  testthat::expect_equal(
    gwlp_s$grass_area_ha,
    1.5 * gwlp_1$grass_area_ha,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    gwlp_s$grass_water_m3,
    1.5 * gwlp_1$grass_water_m3,
    tolerance = 1e-8
  )
  pos_1 <- dplyr::filter(gwlp_1, .data$stand_frac > 0)
  pos_s <- dplyr::filter(gwlp_s, .data$stand_frac > 0)
  testthat::expect_equal(
    pos_s$grass_water_m3 / (pos_s$grass_area_ha * 10),
    pos_1$grass_water_m3 / (pos_1$grass_area_ha * 10),
    tolerance = 1e-10
  )

  gw_1 <- whep::calculate_grazing_water(
    .wbi_gwater_data(intake_scale = 1),
    method = "biomass_allocation"
  )
  gw_2 <- whep::calculate_grazing_water(
    .wbi_gwater_data(intake_scale = k),
    method = "biomass_allocation"
  )
  gw_both <- whep::calculate_grazing_water(
    .wbi_gwater_data(intake_scale = k, ref_scale = k),
    method = "biomass_allocation"
  )
  testthat::expect_equal(
    gw_2$water_attributed_m3,
    k * gw_1$water_attributed_m3,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    gw_2$water_attributed_m3 / gw_2$grass_intake_dm_t,
    gw_1$water_attributed_m3 / gw_1$grass_intake_dm_t,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    gw_both$allocation_fraction,
    gw_1$allocation_fraction,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    gw_both$water_attributed_m3,
    gw_1$water_attributed_m3,
    tolerance = 1e-10
  )

  # Livestock: doubling animal_days doubles all volumes while preserving
  # L/head/day intensity; cohort splitting conserves totals.
  ls_1 <- .wbi_livestock_data(exp_scale = 1)
  ls_2 <- .wbi_livestock_data(exp_scale = k)
  lw_1 <- whep::calculate_livestock_water(
    ls_1$exposure,
    ls_1$rates,
    ls_1$consumption
  )
  lw_2 <- whep::calculate_livestock_water(
    ls_2$exposure,
    ls_2$rates,
    ls_2$consumption
  )
  testthat::expect_equal(lw_2$drinking_m3, k * lw_1$drinking_m3)
  testthat::expect_equal(lw_2$service_m3, k * lw_1$service_m3)
  testthat::expect_equal(lw_2$direct_water_m3, k * lw_1$direct_water_m3)
  testthat::expect_equal(lw_2$consumption_m3, k * lw_1$consumption_m3)
  testthat::expect_equal(
    lw_2$drinking_m3 * 1000 / lw_2$animal_days,
    lw_1$drinking_m3 * 1000 / lw_1$animal_days,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    lw_2$service_m3 * 1000 / lw_2$animal_days,
    lw_1$service_m3 * 1000 / lw_1$animal_days,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    lw_2$direct_water_m3 * 1000 / lw_2$animal_days,
    lw_1$direct_water_m3 * 1000 / lw_1$animal_days,
    tolerance = 1e-12
  )

  # Annual ledger scaling linearity.
  add_bnd <- function(df) {
    dplyr::mutate(
      df,
      water_origin = "surface_or_groundwater",
      consumption_boundary = "net_freshwater_consumption",
      boundary_source = "Offline boundary"
    )
  }
  ann_1 <- whep::as_annual_livestock_water(add_bnd(lw_1), ls_1$inventory)
  ann_2 <- whep::as_annual_livestock_water(add_bnd(lw_2), ls_2$inventory)
  testthat::expect_equal(ann_2$impact_u, k * ann_1$impact_u)
  testthat::expect_equal(
    ann_2$impact_u * 1000 / ann_2$animal_days,
    ann_1$impact_u * 1000 / ann_1$animal_days,
    tolerance = 1e-12
  )

  # Splitting exposure into 3 unequal shares conserves all livestock volumes.
  weights <- c(0.2, 0.35, 0.45)
  split_exp <- purrr::map(weights, \(w) {
    dplyr::mutate(ls_1$exposure, animal_days = .data$animal_days * w)
  }) |>
    dplyr::bind_rows()
  lw_split <- whep::calculate_livestock_water(
    split_exp,
    ls_1$rates,
    ls_1$consumption
  )
  testthat::expect_equal(sum(lw_split$drinking_m3), sum(lw_1$drinking_m3))
  testthat::expect_equal(sum(lw_split$service_m3), sum(lw_1$service_m3))
  testthat::expect_equal(
    sum(lw_split$direct_water_m3),
    sum(lw_1$direct_water_m3)
  )
  testthat::expect_equal(
    sum(lw_split$consumption_m3),
    sum(lw_1$consumption_m3)
  )

  # Dairy drinking scaling linearity.
  d1 <- whep::estimate_dairy_drinking(.wbi_dairy_row(animal_days = 500))
  d2 <- whep::estimate_dairy_drinking(.wbi_dairy_row(animal_days = 1000))
  testthat::expect_equal(d2$drinking_m3, k * d1$drinking_m3)
  testthat::expect_identical(d2$drinking_l_day, d1$drinking_l_day)

  # .lpjml_irrig_depth(): uniform area scaling leaves depth invariant;
  # depth scaling scales depth linearly.
  lid_1 <- whep:::.lpjml_irrig_depth(
    areas = .wbi_lid_areas(ha_scale = 1),
    data = .wbi_lid_data(depth_scale = 1)
  )
  lid_2ha <- whep:::.lpjml_irrig_depth(
    areas = .wbi_lid_areas(ha_scale = k),
    data = .wbi_lid_data(depth_scale = 1)
  )
  lid_2d <- whep:::.lpjml_irrig_depth(
    areas = .wbi_lid_areas(ha_scale = 1),
    data = .wbi_lid_data(depth_scale = k)
  )
  testthat::expect_equal(lid_2ha$irrig_mm, lid_1$irrig_mm, tolerance = 1e-12)
  testthat::expect_equal(
    lid_2d$irrig_mm,
    k * lid_1$irrig_mm,
    tolerance = 1e-12
  )
})

# ---- 6. Physical monotonicity & gross >= net efficiency bounds --------------

testthat::test_that("drinking monotonicity and gross>=net bounds hold", {
  # Cardot et al. (2008) dairy drinking: strictly increasing with ambient
  # minimum temperature across published domain [-11.1, 9.1] C.
  temps <- c(-11, -5, 0, 4, 9)
  t_df <- purrr::map(temps, \(t) .wbi_dairy_row(tmin = t)) |>
    dplyr::bind_rows()

  t5 <- whep::estimate_dairy_drinking(t_df, method = "cardot_table5")
  ta <- whep::estimate_dairy_drinking(t_df, method = "cardot_abstract")
  tl <- whep::estimate_dairy_drinking(t_df, method = "legacy_adult")

  testthat::expect_true(all(diff(t5$drinking_l_day) > 0))
  testthat::expect_true(all(diff(t5$drinking_m3) > 0))
  testthat::expect_true(all(diff(ta$drinking_l_day) > 0))
  testthat::expect_true(all(diff(tl$drinking_l_day) >= 0))
  testthat::expect_equal(
    diff(t5$drinking_l_day) / diff(temps),
    rep(0.58, length(temps) - 1L),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    diff(ta$drinking_l_day) / diff(temps),
    rep(0.57, length(temps) - 1L),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    t5$drinking_l_day - ta$drinking_l_day,
    0.01 * t_df$dry_matter_intake_kg_day + 0.01 * temps,
    tolerance = 1e-12
  )

  # Strictly increasing in DMI, milk yield, diet DM%; strictly decreasing in
  # rainfall.
  dmi_df <- purrr::map(c(10, 18, 26, 33), \(x) .wbi_dairy_row(dmi = x)) |>
    dplyr::bind_rows()
  milk_df <- purrr::map(c(10, 20, 30, 45), \(x) .wbi_dairy_row(milk = x)) |>
    dplyr::bind_rows()
  ddm_df <- purrr::map(c(37, 44, 50, 56), \(x) .wbi_dairy_row(ddm = x)) |>
    dplyr::bind_rows()
  rain_df <- purrr::map(c(0, 5, 15, 30), \(x) .wbi_dairy_row(rain = x)) |>
    dplyr::bind_rows()

  testthat::expect_true(all(
    diff(whep::estimate_dairy_drinking(dmi_df)$drinking_l_day) > 0
  ))
  testthat::expect_true(all(
    diff(whep::estimate_dairy_drinking(milk_df)$drinking_l_day) > 0
  ))
  testthat::expect_true(all(
    diff(whep::estimate_dairy_drinking(ddm_df)$drinking_l_day) > 0
  ))
  testthat::expect_true(all(
    diff(whep::estimate_dairy_drinking(rain_df)$drinking_l_day) < 0
  ))

  # Extrapolation guard & never-clamp-negative guard.
  out_of_range <- .wbi_dairy_row(tmin = 15)
  testthat::expect_error(
    whep::estimate_dairy_drinking(out_of_range, extrapolation = "abort"),
    class = "whep_livestock_water_extrapolation"
  )
  testthat::expect_warning(
    ext_ok <- whep::estimate_dairy_drinking(
      out_of_range,
      extrapolation = "allow"
    ),
    class = "whep_livestock_water_extrapolation"
  )
  testthat::expect_true(ext_ok$water_extrapolated)

  neg_pred <- .wbi_dairy_row(dmi = 0, milk = 0, ddm = 0, tmin = -10, rain = 5)
  testthat::expect_error(
    whep::estimate_dairy_drinking(neg_pred, extrapolation = "allow"),
    class = "whep_livestock_water_input"
  )

  # Livestock net consumption <= gross withdrawal (direct_water_m3) and
  # monotone in consumption fractions.
  fracs <- c(0, 0.25, 0.5, 0.75, 1)
  cons_totals <- purrr::map_dbl(fracs, \(f) {
    ls <- .wbi_livestock_data(
      drink_fracs = c(f, f),
      serv_fracs = c(f, f)
    )
    out <- whep::calculate_livestock_water(
      ls$exposure,
      ls$rates,
      ls$consumption
    )
    testthat::expect_true(all(out$consumption_m3 >= 0))
    testthat::expect_true(all(
      out$consumption_m3 <= out$direct_water_m3 + 1e-12
    ))
    sum(out$consumption_m3)
  })
  testthat::expect_true(all(diff(cons_totals) > 0))
  testthat::expect_identical(cons_totals[[1L]], 0)
  ls_full <- .wbi_livestock_data()
  lw_full <- whep::calculate_livestock_water(ls_full$exposure, ls_full$rates)
  testthat::expect_equal(
    cons_totals[[length(fracs)]],
    sum(lw_full$direct_water_m3),
    tolerance = 1e-10
  )

  # Free drinking intake keeps service/direct/consumption strictly NA.
  rates_intake <- ls_full$rates |>
    dplyr::mutate(
      service_l_day = NA_real_,
      quantity_basis = "free_drinking_intake"
    )
  lw_intake <- whep::calculate_livestock_water(ls_full$exposure, rates_intake)
  testthat::expect_true(all(is.na(lw_intake$service_m3)))
  testthat::expect_true(all(is.na(lw_intake$direct_water_m3)))
  testthat::expect_true(all(is.na(lw_intake$consumption_m3)))
  testthat::expect_true(all(
    lw_intake$coverage_direct_water == "service_unknown"
  ))

  # Irrigation efficiency bound (gross >= net): given net crop demand cft_nir
  # and efficiency eta in (0, 1], applied gross water = nir / eta satisfies
  # gross >= net and decreases strictly as eta increases.
  wb_base <- .wbi_wb_inputs()
  cwc_nir <- whep::build_crop_water_consumption("grid", data = wb_base) |>
    dplyr::filter(.data$band_name == "irrigated maize") |>
    dplyr::arrange(.data$lon, .data$lat)
  etas <- c(0.4, 0.6, 0.8, 1.0)
  cg_2 <- wb_base$cell_polity |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      cell_area_frac = .data$polity_frac
    )
  gross_totals <- purrr::map_dbl(etas, \(eta) {
    nir_rows <- dplyr::filter(
      wb_base$cft_nir,
      .data$band_name == "irrigated maize"
    )
    airrig_m <- tidyr::expand_grid(nir_rows, month = 1:12) |>
      dplyr::mutate(value = (.data$value / eta) / 12)
    cwu <- whep::build_crop_water_use(
      resolution = "grid",
      data = list(
        airrig_month = airrig_m,
        stand_frac = wb_base$stand_frac,
        country_grid = cg_2
      )
    ) |>
      dplyr::summarise(
        gross_cell_mm = sum(.data$airrig_cell_mm),
        .by = c("lon", "lat")
      ) |>
      dplyr::arrange(.data$lon, .data$lat)
    testthat::expect_true(all(
      cwu$gross_cell_mm >= cwc_nir$cft_nir_mm - 1e-10
    ))
    if (identical(eta, 1.0)) {
      testthat::expect_equal(
        cwu$gross_cell_mm,
        cwc_nir$cft_nir_mm,
        tolerance = 1e-10
      )
    }
    sum(cwu$gross_cell_mm)
  })
  testthat::expect_true(all(diff(gross_totals) < 0))

  # build_water_balance(): aet_blue_mm is strictly non-decreasing in irrig
  # (irrig_share) and in blue consumptive water (cft_native).
  irrig_grid <- c(0, 4, 8, 16)
  blue_share_seq <- purrr::map_dbl(irrig_grid, \(ir) {
    out <- whep::build_water_balance(
      method = list(blue_green = "irrig_share"),
      data = .wbi_wb_inputs(irrig_mo = ir)
    )
    sum(out$aet_blue_mm)
  })
  testthat::expect_true(all(diff(blue_share_seq) > 0))

  blue_cft_seq <- purrr::map_dbl(c(0, 0.5, 1, 2), \(bs) {
    out <- whep::build_water_balance(
      method = list(blue_green = "cft_native"),
      data = .wbi_wb_inputs(blue_scale = bs)
    )
    sum(out$aet_blue_mm)
  })
  testthat::expect_true(all(diff(blue_cft_seq) > 0))

  # Grazing attribution monotonicity and excess policies.
  intake_seq <- purrr::map_dbl(c(0, 0.5, 1, 2), \(s) {
    res <- whep::calculate_grazing_water(
      .wbi_gwater_data(intake_scale = s),
      method = "biomass_allocation"
    )
    sum(res$water_attributed_m3)
  })
  testthat::expect_true(all(diff(intake_seq) > 0))

  ref_seq <- purrr::map_dbl(c(0.5, 1, 2, 4), \(s) {
    res <- whep::calculate_grazing_water(
      .wbi_gwater_data(ref_scale = s),
      method = "biomass_allocation"
    )
    sum(res$water_attributed_m3)
  })
  testthat::expect_true(all(diff(ref_seq) < 0))

  over_gw <- .wbi_gwater_data(intake_scale = 5)
  testthat::expect_error(
    whep::calculate_grazing_water(
      over_gw,
      method = "biomass_allocation",
      excess = "abort"
    ),
    class = "whep_grazing_reference_exceeded"
  )
  testthat::expect_warning(
    ext_gw <- whep::calculate_grazing_water(
      over_gw,
      method = "biomass_allocation",
      excess = "extrapolate"
    ),
    class = "whep_grazing_extrapolated"
  )
  testthat::expect_true(all(ext_gw$water_attributed_m3 > ext_gw$grass_water_m3))
  testthat::expect_true(all(is.na(ext_gw$water_unallocated_m3)))
  testthat::expect_true(all(
    ext_gw$quantity_basis == "extrapolated_grazing_requirement"
  ))

  zero_ref <- .wbi_gwater_data(ref_scale = 0)
  testthat::expect_error(
    whep::calculate_grazing_water(
      zero_ref,
      method = "biomass_allocation",
      excess = "extrapolate"
    ),
    class = "whep_grazing_zero_reference"
  )
})

# ---- 7. SOC climate drivers water-surplus & soil-water invariants -----------

testthat::test_that("SOC climate drivers satisfy surplus and theta bounds", {
  d <- .wbi_socd_data(irrig_scale = 1, years = c(2000L, 2001L))
  out <- whep::get_soc_climate_drivers(data = d)

  # Monthly water surplus == (precip + irrig) - pet.
  joined_ir <- dplyr::left_join(
    out,
    dplyr::rename(d$irrig, irrig_mm = "value"),
    by = c("lon", "lat", "year", "month")
  )
  testthat::expect_equal(
    joined_ir$water_minus_pet_mm,
    joined_ir$precip_mm + joined_ir$irrig_mm - joined_ir$pet_mm,
    tolerance = 1e-10
  )

  # Annual water_balance_mm equals sum of 12 monthly water_minus_pet_mm and
  # is constant across every month of the cell-year.
  ann_check <- out |>
    dplyr::summarise(
      sum_surplus = sum(.data$water_minus_pet_mm),
      wb_min = min(.data$water_balance_mm),
      wb_max = max(.data$water_balance_mm),
      .by = c("lon", "lat", "year")
    )
  testthat::expect_equal(
    ann_check$wb_min,
    ann_check$sum_surplus,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    ann_check$wb_max,
    ann_check$sum_surplus,
    tolerance = 1e-10
  )

  # Leap year (2000: 29 days in Feb) vs non-leap year (2001: 28 days in Feb).
  feb_2000 <- dplyr::filter(out, .data$year == 2000L, .data$month == 2L)
  feb_2001 <- dplyr::filter(out, .data$year == 2001L, .data$month == 2L)
  testthat::expect_equal(
    feb_2000$pet_mm / 29,
    feb_2001$pet_mm / 28,
    tolerance = 1e-12
  )
  testthat::expect_true(all(feb_2000$pet_mm > feb_2001$pet_mm))

  # Volumetric soil water content theta == swc_topsoil * porosity in [0, por].
  testthat::expect_equal(
    out$theta,
    out$swc_topsoil * out$porosity,
    tolerance = 1e-12
  )
  testthat::expect_true(all(out$theta >= 0 & out$theta <= out$porosity))

  # Zero-irrigation boundary reduces water surplus to precip - pet.
  out_rf <- whep::get_soc_climate_drivers(
    data = .wbi_socd_data(irrig_scale = 0, years = 2000L)
  )
  testthat::expect_equal(
    out_rf$water_minus_pet_mm,
    out_rf$precip_mm - out_rf$pet_mm,
    tolerance = 1e-10
  )
  out_ir <- whep::get_soc_climate_drivers(
    data = .wbi_socd_data(irrig_scale = 1, years = 2000L)
  )
  testthat::expect_true(all(
    out_ir$water_minus_pet_mm > out_rf$water_minus_pet_mm
  ))

  # Partial-year refusal and drop policy on SOC climate drivers.
  d_part <- .wbi_socd_data(years = c(2000L, 2001L))
  d_part$prec <- dplyr::filter(
    d_part$prec,
    !(.data$year == 2001L & .data$month == 12L)
  )
  testthat::expect_error(
    whep::get_soc_climate_drivers(partial_year = "abort", data = d_part)
  )
  dropped <- whep::get_soc_climate_drivers(
    partial_year = "drop",
    data = d_part
  )
  testthat::expect_identical(sort(unique(dropped$year)), 2000L)
})

# ---- 8. LPJmL hydrology aggregation, slab decoding, AET, and pin guards -----

testthat::test_that("LPJmL hydrology conserves sums, means, slabs, and AET", {
  monthly_flux <- tidyr::expand_grid(
    lon = c(0.25, 0.75),
    lat = 40.25,
    year = c(2000L, 2001L),
    month = 1:12
  ) |>
    dplyr::mutate(
      value = 10 +
        .data$month * 2 +
        (.data$lon > 0.5) * 5 +
        (.data$year - 2000L) * 3
    )

  # Monthly -> annual sum conservation & scaling linearity.
  ann_1 <- whep::read_lpjml_hydrology(
    "prec",
    monthly = FALSE,
    data = monthly_flux
  )
  ann_2 <- whep::read_lpjml_hydrology(
    "prec",
    monthly = FALSE,
    data = dplyr::mutate(monthly_flux, value = .data$value * 2.5)
  )
  expected_sum <- monthly_flux |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("lon", "lat", "year")
    ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year)
  ann_1_ord <- dplyr::arrange(ann_1, .data$lon, .data$lat, .data$year)
  ann_2_ord <- dplyr::arrange(ann_2, .data$lon, .data$lat, .data$year)

  testthat::expect_equal(ann_1_ord$value, expected_sum$value)
  testthat::expect_equal(ann_2_ord$value, 2.5 * ann_1_ord$value)
  testthat::expect_true(all(ann_1_ord$value >= 0))

  # Zero monthly flux -> exact zero annual flux.
  ann_zero <- whep::read_lpjml_hydrology(
    "irrig",
    monthly = FALSE,
    data = dplyr::mutate(monthly_flux, value = 0)
  )
  testthat::expect_true(all(ann_zero$value == 0))

  # SWC defaults to annual mean bounded by monthly min and max per layer.
  swc_m <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    month = 1:12,
    layer = 1:2
  ) |>
    dplyr::mutate(value = 0.20 + .data$month * 0.02 + .data$layer * 0.05)
  swc_ann <- whep::read_lpjml_hydrology("swc", monthly = FALSE, data = swc_m)
  swc_ref <- swc_m |>
    dplyr::summarise(
      mn = mean(.data$value),
      lo = min(.data$value),
      hi = max(.data$value),
      .by = c("lon", "lat", "year", "layer")
    ) |>
    dplyr::left_join(swc_ann, by = c("lon", "lat", "year", "layer"))
  testthat::expect_equal(swc_ref$value, swc_ref$mn, tolerance = 1e-12)
  testthat::expect_true(all(
    swc_ref$value >= swc_ref$lo & swc_ref$value <= swc_ref$hi
  ))

  # Slab-to-long decoding drops ocean (all-NA) cells, keeps partial-NA land
  # cells, and conserves total mass identically.
  slab <- array(NA_real_, dim = c(2L, 2L, 24L))
  slab[1L, 1L, ] <- seq_len(24L) * 1.5
  slab[2L, 1L, 1:12] <- seq_len(12L) * 2.0
  # Cell (1, 2) and (2, 2) remain NA across all 24 steps (ocean).
  long_m <- whep:::.hydro_slab_to_long(
    slab = slab,
    lon = c(0.25, 0.75),
    lat = c(10.25, 10.75),
    n_time = 24L,
    first_year = 1990L,
    steps_per_year = 12L
  )
  testthat::expect_identical(nrow(long_m), 48L)
  testthat::expect_setequal(unique(long_m$month), 1:12)
  testthat::expect_setequal(unique(long_m$year), c(1990L, 1991L))
  testthat::expect_equal(
    sum(long_m$value, na.rm = TRUE),
    sum(slab, na.rm = TRUE),
    tolerance = 1e-12
  )

  slab_ann <- array(NA_real_, dim = c(2L, 1L, 2L, 2L))
  slab_ann[1L, 1L, 1L, ] <- c(100, 120)
  slab_ann[1L, 1L, 2L, ] <- c(50, 60)
  long_a <- whep:::.hydro_slab_to_long(
    slab = slab_ann,
    lon = c(0.25, 0.75),
    lat = 10.25,
    n_time = 2L,
    first_year = 2000L,
    steps_per_year = 1L
  )
  testthat::expect_false("month" %in% names(long_a))
  testthat::expect_identical(nrow(long_a), 4L)
  testthat::expect_equal(
    sum(long_a$value, na.rm = TRUE),
    sum(slab_ann, na.rm = TRUE),
    tolerance = 1e-12
  )

  # Synthetic AET additivity (transp + evap + interc) offline via mock.
  comp_map <- list(transp = 40, evap = 15, interc = 5)
  testthat::local_mocked_bindings(
    .read_hydro_one = function(path, netcdf_var, first_year, years, ...) {
      tibble::tribble(
        ~lon, ~lat,  ~year, ~month, ~value,
        0.25, 40.25, 2000L, 1L,     comp_map[[netcdf_var]],
        0.75, 40.25, 2000L, 1L,     comp_map[[netcdf_var]] * 2
      )
    },
    .package = "whep"
  )
  aet_out <- whep:::.read_aet_cube("fake_dir", 2000L, 2000L) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(aet_out$value, c(60, 120))

  # Partial-year policies (abort / warn / drop), invalid months, duplicates,
  # and single-band spread defect guard.
  short_flux <- dplyr::filter(
    monthly_flux,
    !(.data$year == 2001L & .data$month == 12L)
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "prec",
      monthly = FALSE,
      partial_year = "abort",
      data = short_flux
    )
  )
  testthat::expect_warning(
    warn_out <- whep::read_lpjml_hydrology(
      "prec",
      monthly = FALSE,
      partial_year = "warn",
      data = short_flux
    )
  )
  testthat::expect_setequal(unique(warn_out$year), c(2000L, 2001L))
  testthat::expect_message(
    drop_out <- whep::read_lpjml_hydrology(
      "prec",
      monthly = FALSE,
      partial_year = "drop",
      data = short_flux
    )
  )
  testthat::expect_identical(unique(drop_out$year), 2000L)

  bad_month <- dplyr::mutate(
    monthly_flux,
    month = dplyr::if_else(.data$month == 12L, 13L, .data$month)
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology("prec", monthly = FALSE, data = bad_month),
    class = "whep_lpjml_invalid_month"
  )
  dup_month <- dplyr::bind_rows(monthly_flux, monthly_flux[1L, ])
  testthat::expect_error(
    whep::read_lpjml_hydrology("prec", monthly = FALSE, data = dup_month),
    class = "whep_lpjml_duplicate_month"
  )

  one_band <- tibble::tribble(
    ~lon, ~lat, ~year, ~band, ~band_name,         ~value,
    0.25, 0.25, 2010L, 19L,   "irrigated maize",  0,
    0.25, 0.25, 2010L, 29L,   "irrigated others", 300
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology("cft_nir", monthly = TRUE, data = one_band),
    "single band"
  )

  # Pinned deep seepage offline path via mocked reader and cleared env var.
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  pin_fixture <- tibble::tribble(
    ~lon, ~lat,  ~year, ~seepage_mm, ~lpjml_version, ~lpjml_git_hash,
    ~lpjml_run,
    0.25, 40.25, 2000L, 120,         "6.1.1",        "abc",
    "ref_run",
    0.75, 40.25, 2000L, 85,          "6.1.1",        "abc",
    "ref_run"
  )
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(alias, years = NULL) pin_fixture,
    .package = "whep"
  )
  seep_out <- whep::read_lpjml_hydrology(
    "drainage",
    years = 2000L,
    monthly = FALSE
  )
  testthat::expect_equal(seep_out$value, c(120, 85))
  testthat::expect_error(
    whep::read_lpjml_hydrology("drainage", years = 2000L, monthly = TRUE),
    class = "whep_lpjml_seepage_pin_annual"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology(
      "drainage",
      years = 2000L,
      monthly = FALSE,
      agg = "mean"
    ),
    class = "whep_lpjml_seepage_pin_annual"
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology("drainage", years = 1800L, monthly = FALSE),
    class = "whep_lpjml_seepage_pin_coverage"
  )
})

# ---- 9. LPJmL irrigation depth pooling, convexity, climate stamp & guards ---

testthat::test_that("irrigation depth conserves 12-month sums and pooling", {
  lid_in <- .wbi_lid_data(years = c(1890L, 2010L))
  areas <- .wbi_lid_areas(years = c(1890L, 2010L))
  out <- whep:::.lpjml_irrig_depth(areas = areas, data = lid_in)

  # Twelve-month sum conservation at crop grain: monthly weights sum to 12,
  # so annual depth equals twelve times peak_mm.
  crop <- whep:::.lid_crop_depth(data = lid_in)
  crop_2010 <- dplyr::filter(crop, .data$lon == 0.25, .data$year == 2010L)
  dm <- stats::setNames(crop_2010$irrig_mm_irrigated, crop_2010$lpjml_crop)
  testthat::expect_equal(
    unname(dm[c(
      "maize",
      "rice",
      "others",
      "temperate cereals",
      "tropical cereals"
    )]),
    c(120, 600, 360, 180, 60),
    tolerance = 1e-12
  )

  # Multi-crop CBS pooling: Cereals, Other (CBS 2520) pools buckwheat (89 ->
  # temperate cereals, 180 mm, 30 ha) and fonio (94 -> tropical cereals,
  # 60 mm, 10 ha). Exact weighted mean, convexity, and volume conservation.
  pooled_2010 <- dplyr::filter(
    out,
    .data$lon == 0.25,
    .data$year == 2010L,
    .data$item_cbs_code == 2520L,
    .data$water_regime == "irrigated"
  )
  expected_mm <- (180 * 30 + 60 * 10) / (30 + 10)
  testthat::expect_equal(pooled_2010$irrig_mm, expected_mm, tolerance = 1e-12)
  testthat::expect_gte(pooled_2010$irrig_mm, 60)
  testthat::expect_lte(pooled_2010$irrig_mm, 180)
  testthat::expect_equal(
    pooled_2010$irrig_mm * (30 + 10) * 10,
    (180 * 30 + 60 * 10) * 10,
    tolerance = 1e-10
  )

  # Shifting area weight toward the higher-depth crop monotonically raises
  # the pooled depth.
  areas_heavy <- dplyr::mutate(
    areas,
    irrigated_ha = dplyr::if_else(
      .data$item_prod_code == 89L,
      90,
      .data$irrigated_ha
    )
  )
  pooled_heavy <- whep:::.lpjml_irrig_depth(
    areas = areas_heavy,
    data = lid_in
  ) |>
    dplyr::filter(
      .data$lon == 0.25,
      .data$year == 2010L,
      .data$item_cbs_code == 2520L,
      .data$water_regime == "irrigated"
    )
  testthat::expect_gt(pooled_heavy$irrig_mm, pooled_2010$irrig_mm)
  testthat::expect_lte(pooled_heavy$irrig_mm, 180)

  # Pre-1901 recycled climate suffix on LPJmL methods, never on rainfed or
  # no_irrigated_stand.
  ir_1890 <- dplyr::filter(
    out,
    .data$lon == 0.25,
    .data$year == 1890L,
    .data$water_regime == "irrigated"
  )
  rf_1890 <- dplyr::filter(
    out,
    .data$year == 1890L,
    .data$water_regime == "rainfed"
  )
  missing_1890 <- dplyr::filter(
    out,
    .data$lon == 0.75,
    .data$year == 1890L,
    .data$water_regime == "irrigated"
  )
  testthat::expect_true(all(endsWith(
    ir_1890$method_irrig_depth,
    "_recycled_climate"
  )))
  testthat::expect_true(all(rf_1890$method_irrig_depth == "rainfed_regime"))
  testthat::expect_identical(
    missing_1890$method_irrig_depth,
    "no_irrigated_stand"
  )
  testthat::expect_true(is.na(missing_1890$irrig_mm))

  # Failure branches in R/lpjml_irrig_depth.R.
  bad_vint <- lid_in
  bad_vint$vintage <- NULL
  testthat::expect_error(
    whep:::.lid_crop_depth(data = bad_vint),
    class = "whep_lpjml_irrig_depth_vintage"
  )

  bad_mo <- lid_in
  bad_mo$airrig_month <- dplyr::filter(bad_mo$airrig_month, .data$month != 7L)
  testthat::expect_error(
    whep:::.lid_crop_depth(data = bad_mo),
    class = "whep_lpjml_irrig_depth_months"
  )

  bad_gap <- lid_in
  bad_gap$airrig_month <- dplyr::filter(
    bad_gap$airrig_month,
    !(.data$lon == 0.25 & .data$band_name == "irrigated maize")
  )
  testthat::expect_error(
    whep:::.lid_crop_depth(data = bad_gap),
    class = "whep_lpjml_irrig_depth_gap"
  )

  bad_band <- lid_in
  bad_band$stand_frac <- dplyr::filter(
    bad_band$stand_frac,
    .data$band_name != "irrigated maize"
  )
  testthat::expect_error(
    whep:::.lid_crop_depth(data = bad_band),
    class = "whep_lpjml_irrig_depth_bands"
  )

  bad_ha <- dplyr::mutate(areas, irrigated_ha = -.data$irrigated_ha)
  testthat::expect_error(
    whep:::.lpjml_irrig_depth(areas = bad_ha, data = lid_in),
    class = "whep_lpjml_irrig_depth_areas"
  )

  testthat::expect_error(
    whep:::.lid_cbs_depth(tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      polity_code = "ARM-1991-2025",
      item_cbs_code = 2514L,
      year = 2010L,
      irrig_mm = 100,
      lpjml_crop = "maize",
      method_irrig_depth = "lpjml_airrig_stand"
    )),
    class = "whep_lpjml_irrig_depth_weights"
  )
})

# ---- 10. Spatialize irrigated-vs-rainfed partition conservation -------------

testthat::test_that("irrigated-vs-rainfed splits conserve area and output", {
  # Default ratios: strictly positive finite yield_ratio >= 1 & n_rate_ratio.
  ratios <- whep::default_irrig_rf_ratios()
  testthat::expect_identical(nrow(ratios), 15L)
  testthat::expect_true(all(is.finite(ratios$yield_ratio)))
  testthat::expect_true(all(ratios$yield_ratio >= 1))
  testthat::expect_true(all(
    is.finite(ratios$n_rate_ratio) & ratios$n_rate_ratio > 0
  ))
  testthat::expect_identical(anyDuplicated(ratios$cft_name), 0L)

  # Coverage partition identities: matched + dropped == total for both
  # methods; cft_lpjml is a superset of legacy and agrees on shared matches.
  diag_leg <- whep::diagnose_irrig_rf_coverage(method = "legacy")
  diag_cft <- whep::diagnose_irrig_rf_coverage(method = "cft_lpjml")
  s_leg <- attr(diag_leg, "summary")
  s_cft <- attr(diag_cft, "summary")

  testthat::expect_identical(s_leg$n_matched + s_leg$n_dropped, s_leg$n_items)
  testthat::expect_identical(s_cft$n_matched + s_cft$n_dropped, s_cft$n_items)
  testthat::expect_identical(
    s_leg$n_cft_matched + s_leg$n_cft_dropped,
    s_leg$n_cft_classes
  )
  testthat::expect_identical(
    s_cft$n_cft_matched + s_cft$n_cft_dropped,
    s_cft$n_cft_classes
  )
  testthat::expect_gte(s_cft$n_matched, s_leg$n_matched)
  testthat::expect_identical(s_cft$n_dropped, 0L)

  map_leg <- whep::map_irrig_rf_ratios(method = "legacy")
  map_cft <- whep::map_irrig_rf_ratios(method = "cft_lpjml")
  testthat::expect_identical(nrow(map_leg), s_leg$n_matched)
  testthat::expect_identical(nrow(map_cft), s_cft$n_matched)
  shared <- dplyr::inner_join(
    map_leg,
    map_cft,
    by = "item_prod_code",
    suffix = c("_leg", "_cft")
  )
  testthat::expect_identical(nrow(shared), nrow(map_leg))
  testthat::expect_equal(shared$yield_ratio_leg, shared$yield_ratio_cft)
  testthat::expect_equal(shared$n_rate_ratio_leg, shared$n_rate_ratio_cft)

  # Irrigated + rainfed area partition conservation in build_gridded_landuse.
  ca <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    ~irrigated_area_ha,
    2000L, "ARM-1991-2025", 15L,             1000,
    350,
    2000L, "ARM-1991-2025", 56L,             600,
    0
  )
  cp <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L,             0.6,
    0.75, 50.25, 15L,             0.4,
    0.25, 50.25, 56L,             0.5,
    0.75, 50.25, 56L,             0.5
  )
  gc <- tibble::tribble(
    ~lon, ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, 1200,         500,
    0.75, 50.25, 2000L, 1000,         300
  )
  cg <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_frac,
    0.25, 50.25, "ARM-1991-2025", 1,
    0.75, 50.25, "ARM-1991-2025", 1
  )
  lu <- whep::build_gridded_landuse(
    ca,
    cp,
    gc,
    cg,
    config = list(years = 2000L)
  )
  testthat::expect_true(all(lu$rainfed_ha >= 0))
  testthat::expect_true(all(lu$irrigated_ha >= 0))

  lu_sum <- lu |>
    dplyr::summarise(
      rf = sum(.data$rainfed_ha),
      ir = sum(.data$irrigated_ha),
      tot = sum(.data$rainfed_ha + .data$irrigated_ha),
      .by = c("year", "polity_code", "item_prod_code")
    ) |>
    dplyr::left_join(ca, by = c("year", "polity_code", "item_prod_code"))
  testthat::expect_equal(lu_sum$tot, lu_sum$harvested_area_ha, tolerance = 1e-8)
  testthat::expect_equal(lu_sum$ir, lu_sum$irrigated_area_ha, tolerance = 1e-8)
  testthat::expect_equal(
    lu_sum$rf,
    lu_sum$harvested_area_ha - lu_sum$irrigated_area_ha,
    tolerance = 1e-8
  )

  # Dryland crop (item 56, irrigated_area_ha == 0) has zero irrigated_ha in
  # every cell.
  lu_56 <- dplyr::filter(lu, .data$item_prod_code == 56L)
  testthat::expect_true(all(lu_56$irrigated_ha == 0))

  # Scaling linearity of build_gridded_landuse() under uniform area scaling.
  lu_2 <- whep::build_gridded_landuse(
    dplyr::mutate(
      ca,
      harvested_area_ha = .data$harvested_area_ha * 2,
      irrigated_area_ha = .data$irrigated_area_ha * 2
    ),
    cp,
    dplyr::mutate(
      gc,
      cropland_ha = .data$cropland_ha * 2,
      irrigated_ha = .data$irrigated_ha * 2
    ),
    cg,
    config = list(years = 2000L)
  )
  testthat::expect_equal(lu_2$rainfed_ha, 2 * lu$rainfed_ha, tolerance = 1e-8)
  testthat::expect_equal(
    lu_2$irrigated_ha,
    2 * lu$irrigated_ha,
    tolerance = 1e-8
  )

  # Irrigated + rainfed production conservation via split_regime_yield()
  # using yield_ratio from map_irrig_rf_ratios().
  r_wheat <- map_cft$yield_ratio[map_cft$item_prod_code == 15L][[1L]]
  r_maize <- map_cft$yield_ratio[map_cft$item_prod_code == 56L][[1L]]

  prod_ref <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2000L, "ARM-1991-2025", 15L,             "tonnes", 2000,
    2000L, "ARM-1991-2025", 15L,             "ha",     1000,
    2001L, "ARM-1991-2025", 15L,             "tonnes", 8000,
    2001L, "ARM-1991-2025", 15L,             "ha",     1000,
    2000L, "ARM-1991-2025", 56L,             "tonnes", 3000,
    2000L, "ARM-1991-2025", 56L,             "ha",     1000,
    2001L, "ARM-1991-2025", 56L,             "tonnes", 9000,
    2001L, "ARM-1991-2025", 56L,             "ha",     1000
  )

  cells_split <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~production_t, ~rainfed_ha,
    ~irrigated_ha, ~ratio_unbounded,
    "ARM-1991-2025", 15L,             500,           100,
    50,            r_wheat,
    "ARM-1991-2025", 15L,             300,           100,
    0,             r_wheat,
    "ARM-1991-2025", 15L,             400,           0,
    80,            r_wheat,
    "ARM-1991-2025", 56L,             0,             60,
    40,            r_maize,
    "ARM-1991-2025", 15L,             900,           100,
    50,            3.5
  )

  sp <- whep::split_regime_yield(cells_split, production = prod_ref)
  reconstructed <- dplyr::if_else(
    sp$rainfed_ha > 0,
    sp$rainfed_ha * sp$yield_rainfed,
    0
  ) +
    dplyr::if_else(
      sp$irrigated_ha > 0,
      sp$irrigated_ha * sp$yield_irrigated,
      0
    )
  testthat::expect_equal(
    reconstructed,
    sp$production_t,
    tolerance = 1e-10
  )
  testthat::expect_true(all(sp$ratio >= 1))

  mixed <- dplyr::filter(sp, .data$rainfed_ha > 0, .data$irrigated_ha > 0)
  testthat::expect_equal(
    mixed$yield_irrigated,
    mixed$ratio * mixed$yield_rainfed,
    tolerance = 1e-10
  )
  testthat::expect_true(all(mixed$yield_irrigated >= mixed$yield_rainfed))

  # Pure rainfed cell: all production on rainfed, ratio == 1.
  pure_rf <- sp[2L, ]
  testthat::expect_identical(
    pure_rf$method_regime_split,
    "trivial_rainfed_only"
  )
  testthat::expect_equal(pure_rf$ratio, 1)
  testthat::expect_equal(pure_rf$yield_rainfed, 300 / 100)

  # Zero production cell: both yields == 0.
  zero_p <- sp[4L, ]
  testthat::expect_identical(zero_p$yield_rainfed, 0)
  testthat::expect_identical(zero_p$yield_irrigated, 0)

  # Joint scaling invariance: scaling (production_t, rainfed_ha, irrigated_ha)
  # by k preserves yields and ratio identically.
  cells_2x <- dplyr::mutate(
    cells_split,
    production_t = .data$production_t * 2,
    rainfed_ha = .data$rainfed_ha * 2,
    irrigated_ha = .data$irrigated_ha * 2
  )
  sp_2x <- whep::split_regime_yield(cells_2x, production = prod_ref)
  testthat::expect_equal(sp_2x$ratio, sp$ratio, tolerance = 1e-12)
  testthat::expect_equal(
    sp_2x$yield_rainfed,
    sp$yield_rainfed,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sp_2x$yield_irrigated,
    sp$yield_irrigated,
    tolerance = 1e-12
  )

  # Monotonicity in ratio_unbounded (interior non-binding): higher ratio
  # increases yield_irrigated, lowers yield_rainfed, conserves production.
  r_sweep <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    production_t = 500,
    rainfed_ha = 100,
    irrigated_ha = 50,
    ratio_unbounded = c(1.0, 1.3, 1.6, 2.0)
  )
  sp_r <- whep::split_regime_yield(r_sweep, production = prod_ref)
  testthat::expect_true(all(diff(sp_r$yield_irrigated) > 0))
  testthat::expect_true(all(diff(sp_r$yield_rainfed) < 0))
  testthat::expect_equal(
    sp_r$rainfed_ha *
      sp_r$yield_rainfed +
      sp_r$irrigated_ha * sp_r$yield_irrigated,
    sp_r$production_t,
    tolerance = 1e-10
  )

  # End-to-end: build_gridded_landuse() areas -> .lpjml_irrig_depth().
  lid_lu_in <- .wbi_lid_data(years = 2000L)
  lu_cell <- dplyr::mutate(lu, lat = 0.25)
  lid_lu <- whep:::.lpjml_irrig_depth(areas = lu_cell, data = lid_lu_in)
  rf_lu <- dplyr::filter(lid_lu, .data$water_regime == "rainfed")
  ir_lu <- dplyr::filter(lid_lu, .data$water_regime == "irrigated")
  testthat::expect_true(all(rf_lu$irrig_mm == 0))
  testthat::expect_true(all(ir_lu$irrig_mm[ir_lu$lon == 0.25] > 0))
})

# ---- 11. Failure-branch validation across all water subsystem modules -------

testthat::test_that("invalid args and missing columns abort cleanly", {
  wb_in <- .wbi_wb_inputs()

  # R/water_balance.R failure branches.
  testthat::expect_error(
    whep::build_water_balance(method = "seepage", data = wb_in),
    class = "whep_wb_invalid_method"
  )
  testthat::expect_error(
    whep::build_water_balance(method = list("seepage"), data = wb_in),
    class = "whep_wb_invalid_method"
  )
  testthat::expect_error(
    whep::build_water_balance(method = list(bogus = "x"), data = wb_in),
    class = "whep_wb_invalid_method"
  )
  testthat::expect_error(
    whep::build_water_balance(
      method = list(drainage = "residual", runoff = "total_minus_seepage"),
      data = wb_in
    ),
    class = "whep_wb_runoff_drainage"
  )
  bad_swc <- wb_in
  bad_swc$swc$layer[bad_swc$swc$layer == 6L] <- 9L
  testthat::expect_error(
    whep::build_water_balance(data = bad_swc),
    class = "whep_wb_invalid_layer"
  )
  no_pol <- wb_in
  no_pol$cell_polity <- NULL
  testthat::expect_error(
    whep::build_water_balance(data = no_pol),
    "cell_polity"
  )
  testthat::expect_error(
    whep::build_water_balance(bands = "rainfed unicorn", data = wb_in),
    "not in this input"
  )
  zero_sf_wb <- wb_in
  zero_sf_wb$stand_frac$value <- 0
  testthat::expect_error(whep::build_water_balance(data = zero_sf_wb))

  # R/crop_water_use.R failure branches.
  cwu_in <- .wbi_cwu_data()
  testthat::expect_error(
    whep::build_crop_water_use(resolution = "country", data = cwu_in)
  )
  testthat::expect_error(
    whep::build_crop_water_use(years = NULL, data = list()),
    "years"
  )
  bad_cwu_col <- cwu_in
  bad_cwu_col$airrig_month <- dplyr::select(bad_cwu_col$airrig_month, -"month")
  testthat::expect_error(
    whep::build_crop_water_use(data = bad_cwu_col),
    "airrig_month"
  )
  bad_cwu_yr <- cwu_in
  bad_cwu_yr$stand_frac$year <- 1999L
  testthat::expect_error(whep::build_crop_water_use(data = bad_cwu_yr))
  testthat::expect_error(
    whep::build_crop_water_use(
      "polity",
      data = .wbi_cwu_data(frac_scale = 2, border_split = TRUE)
    ),
    "cell_area_frac"
  )

  # R/crop_water_consumption.R failure branches.
  testthat::expect_error(
    whep::build_crop_water_consumption(resolution = "basin", data = wb_in)
  )
  testthat::expect_error(
    whep::build_crop_water_consumption(bands = "unknown band", data = wb_in),
    "not in this input"
  )
  bad_pol_cwc <- wb_in
  bad_pol_cwc$cell_polity$lon <- 170.25
  testthat::expect_error(
    whep::build_crop_water_consumption(
      resolution = "polity",
      data = bad_pol_cwc
    )
  )
  no_shared_key <- list(
    cft_consump_water_b = dplyr::select(
      wb_in$cft_consump_water_b,
      -"band_name"
    ),
    cft_consump_water_g = dplyr::select(wb_in$cft_consump_water_g, -"band"),
    cft_nir = NULL,
    stand_frac = wb_in$stand_frac
  )
  testthat::expect_error(
    whep::build_crop_water_consumption(
      resolution = "grid",
      data = no_shared_key
    ),
    class = "whep_cwc_band_key"
  )

  # R/livestock_water.R failure branches.
  ls <- .wbi_livestock_data()
  testthat::expect_error(
    whep::calculate_livestock_water(list(), ls$rates),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(
      dplyr::select(ls$exposure, -"animal_days"),
      ls$rates
    ),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(
      dplyr::mutate(ls$exposure, animal_days = -10),
      ls$rates
    ),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(
      ls$exposure,
      dplyr::mutate(ls$rates, rate_basis = "guessed")
    ),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(
      ls$exposure,
      dplyr::mutate(ls$rates, service_l_day = NA_real_)
    ),
    class = "whep_livestock_water_input"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(
      dplyr::mutate(ls$exposure, cohort = "wrong"),
      ls$rates
    ),
    class = "whep_livestock_water_coverage"
  )
  testthat::expect_error(
    whep::calculate_livestock_water(
      ls$exposure,
      ls$rates,
      dplyr::mutate(ls$consumption, drinking_fraction = 1.2)
    ),
    class = "whep_livestock_water_consumption"
  )
  testthat::expect_error(
    whep::estimate_dairy_drinking(
      dplyr::mutate(.wbi_dairy_row(), item_cbs_code = 961L)
    ),
    class = "whep_livestock_water_scope"
  )
  testthat::expect_error(
    whep::estimate_dairy_drinking(
      dplyr::mutate(.wbi_dairy_row(), diet_dry_matter_percent = 120)
    ),
    class = "whep_livestock_water_input"
  )

  # R/livestock_water_annual.R failure branches.
  lw_ok <- whep::calculate_livestock_water(
    ls$exposure,
    ls$rates,
    ls$consumption
  ) |>
    dplyr::mutate(
      water_origin = "surface_or_groundwater",
      consumption_boundary = "net_freshwater_consumption",
      boundary_source = "Offline boundary"
    )
  testthat::expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(lw_ok, consumption_m3 = .data$consumption_m3 + 5),
      ls$inventory
    ),
    class = "whep_annual_water_input"
  )
  testthat::expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(lw_ok, period_start = as.Date("2001-01-01")),
      dplyr::mutate(ls$inventory, period_start = as.Date("2001-01-01"))
    ),
    class = "whep_annual_water_scope"
  )
  testthat::expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(lw_ok, reporting_polity_code = "FAKE-9999-9999"),
      dplyr::mutate(ls$inventory, reporting_polity_code = "FAKE-9999-9999")
    ),
    class = "whep_annual_water_polity"
  )
  testthat::expect_error(
    whep::as_annual_livestock_water(
      dplyr::mutate(lw_ok, cohort = c("wrong", "young")),
      ls$inventory
    ),
    class = "whep_annual_water_identity"
  )
  testthat::expect_error(
    whep::as_annual_livestock_water(lw_ok[1L, ], ls$inventory),
    class = "whep_annual_water_coverage"
  )
  testthat::expect_warning(
    part_ann <- whep::as_annual_livestock_water(
      lw_ok[1L, ],
      ls$inventory,
      coverage = "partial"
    ),
    class = "whep_annual_water_partial"
  )
  testthat::expect_identical(
    part_ann$coverage_status,
    c("matched", "missing_exposure")
  )
  testthat::expect_true(is.na(part_ann$impact_u[[2L]]))

  # R/grazing_water.R failure branches.
  gw <- .wbi_gwater_data()
  testthat::expect_error(
    whep::calculate_grazing_water("not_a_df", method = "occupation"),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::calculate_grazing_water(
      dplyr::mutate(gw, component = "grey"),
      method = "occupation"
    ),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::calculate_grazing_water(
      dplyr::mutate(gw, grass_water_m3 = -1),
      method = "occupation"
    ),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::calculate_grazing_water(
      dplyr::mutate(gw, reference_scenario = "other_scen"),
      method = "biomass_allocation"
    ),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::calculate_grazing_water(
      dplyr::mutate(gw, value_fraction = 1.1),
      method = "value_allocation"
    ),
    class = "whep_grazing_water_input"
  )
  testthat::expect_error(
    whep::calculate_grazing_water(
      whep::calculate_grazing_water(gw, method = "occupation"),
      method = "occupation"
    ),
    class = "whep_grazing_water_input"
  )

  # R/grazing_water_lpjml.R failure branches.
  gwlp_in <- .wbi_gwlp_data()
  bad_sf_sum <- gwlp_in
  bad_sf_sum$stand_frac$value[3:4] <- c(0.7, 0.5)
  testthat::expect_error(
    whep::build_grazing_water_lpjml(years = 2010L, data = bad_sf_sum),
    class = "whep_grazing_water_input"
  )
  bad_neg_w <- gwlp_in
  bad_neg_w$green$value[1L] <- -10
  testthat::expect_error(
    whep::build_grazing_water_lpjml(years = 2010L, data = bad_neg_w),
    class = "whep_grazing_water_input"
  )
  bad_vint_gw <- gwlp_in
  bad_vint_gw$vintage$lpjml_run[2L] <- "other_run"
  testthat::expect_error(
    whep::build_grazing_water_lpjml(years = 2010L, data = bad_vint_gw),
    class = "whep_grazing_water_vintage"
  )
  bad_na_pos <- gwlp_in
  bad_na_pos$green$value[1L] <- NA_real_
  testthat::expect_error(
    whep::build_grazing_water_lpjml(years = 2010L, data = bad_na_pos),
    class = "whep_grazing_water_coverage"
  )

  # R/spatialize_irrig_rf.R failure branches.
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cft_mapping = "bad"),
    class = "whep_irrig_rf_schema"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(
      irrig_rf_ratios = dplyr::mutate(
        whep::default_irrig_rf_ratios(),
        yield_ratio = 0
      )
    ),
    class = "whep_irrig_rf_schema"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(
      cft_mapping = tibble::tibble(
        item_prod_code = 15L,
        cft_name = "mystery_crop",
        cft_lpjml = "unknown_cft",
        luh2_type = "c3ann"
      ),
      method = "cft_lpjml"
    ),
    class = "whep_irrig_rf_unmapped_cft"
  )

  # R/lpjml_hydrology.R schema failure branches.
  testthat::expect_error(
    whep::read_lpjml_hydrology("prec", data = "not_a_df")
  )
  testthat::expect_error(
    whep::read_lpjml_hydrology("prec", data = tibble::tibble(lon = 0.25))
  )
})

# ---- 12. Pointblank column & physical-bounds contract checks ----------------

testthat::test_that("pointblank bounds hold across water subsystem outputs", {
  testthat::skip_if_not_installed("pointblank")

  wb_in <- .wbi_wb_inputs()
  wb <- whep::build_water_balance(data = wb_in)
  cwc <- whep::build_crop_water_consumption(data = wb_in)
  cwu <- whep::build_crop_water_use(data = .wbi_cwu_data())
  gwlp <- whep::build_grazing_water_lpjml(
    years = 2010L,
    data = .wbi_gwlp_data()
  )
  ls <- .wbi_livestock_data()
  lw <- whep::calculate_livestock_water(
    ls$exposure,
    ls$rates,
    ls$consumption
  )

  wb |>
    pointblank::expect_col_exists(c(
      "water_input_mm",
      "prec_mm",
      "irrig_mm",
      "aet_mm",
      "aet_blue_mm",
      "aet_green_mm",
      "blue_consump_mm",
      "green_consump_mm",
      "cft_nir_mm",
      "drainage_mm",
      "runoff_mm",
      "soil_water_change_mm",
      "method_water"
    )) |>
    pointblank::expect_col_vals_gte(
      c(
        "water_input_mm",
        "prec_mm",
        "irrig_mm",
        "aet_mm",
        "aet_blue_mm",
        "aet_green_mm",
        "blue_consump_mm",
        "green_consump_mm",
        "cft_nir_mm",
        "drainage_mm"
      ),
      value = 0
    )

  cwc |>
    pointblank::expect_col_exists(c(
      "band_name",
      "stand_frac",
      "blue_consump_mm",
      "green_consump_mm",
      "cft_nir_mm"
    )) |>
    pointblank::expect_col_vals_between("stand_frac", left = 0, right = 1) |>
    pointblank::expect_col_vals_gte(
      c("blue_consump_mm", "green_consump_mm", "cft_nir_mm"),
      value = 0
    )

  cwu |>
    pointblank::expect_col_exists(c(
      "stand_frac",
      "airrig_stand_mm",
      "airrig_cell_mm"
    )) |>
    pointblank::expect_col_vals_between("stand_frac", left = 0, right = 1) |>
    pointblank::expect_col_vals_gte(
      c("airrig_stand_mm", "airrig_cell_mm"),
      value = 0
    )

  gwlp |>
    pointblank::expect_col_vals_in_set("component", c("green", "blue")) |>
    pointblank::expect_col_vals_between("stand_frac", left = 0, right = 1) |>
    pointblank::expect_col_vals_gte(
      c("cell_area_ha", "grass_area_ha", "grass_water_m3"),
      value = 0
    )

  lw |>
    pointblank::expect_col_vals_gte(
      c("drinking_m3", "service_m3", "direct_water_m3", "consumption_m3"),
      value = 0
    ) |>
    pointblank::expect_col_vals_lte(
      "consumption_m3",
      value = pointblank::vars(direct_water_m3)
    )
})
