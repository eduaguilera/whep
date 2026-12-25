# Tests for opt-in SOM sequestration allocation in build_nitrogen_balance()
# (eduaguilera/whep#1983).

.nbs_test_fixture <- function(
  seq_rate_kgn_ha = -100,
  unattributed_method = NULL,
  include_support = TRUE
) {
  polity <- "ESP-1800-2025"
  yr <- 2010L

  support <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    -3.75, 40.25, polity,       2511L,          yr,    "cropland",  60,
    -3.75, 40.25, polity,       2513L,          yr,    "cropland",  40,
    -3.75, 40.25, polity,       3000L,          yr,    "grassland", 50,
    -3.25, 40.25, polity,       2511L,          yr,    "cropland",  80
  )

  n_inputs <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~item_cbs_code, ~year, ~fert_type,           ~n_input_t,
    -3.75, 40.25, polity,       2511L,          yr,    "synthetic",          30,
    -3.75, 40.25, polity,       2511L,          yr,    "deposition",          6,
    -3.75, 40.25, polity,       2513L,          yr,    "synthetic",          20,
    -3.75, 40.25, polity,       2513L,          yr,    "deposition",          4,
    -3.75, 40.25, polity,       3000L,          yr,    "excreta",            10,
    -3.75, 40.25, polity,       3000L,          yr,    "deposition",          3,
    -3.25, 40.25, polity,       2511L,          yr,    "synthetic",          25,
    -3.25, 40.25, polity,       2511L,          yr,    "som_mineralization",  4
  ) |>
    dplyr::mutate(
      excreta_cpp_share = dplyr::if_else(
        .data$fert_type == "excreta",
        1,
        NA_real_
      ),
      method_excreta_species = dplyr::if_else(
        .data$fert_type == "excreta",
        "engine_livestock_category",
        NA_character_
      ),
      method_unattributed = unattributed_method %||% "cropland_area"
    )

  npp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~item_prod_code, ~item_cbs_code, ~year,
      ~product_dm_t, ~residue_dm_t, ~root_dm_t, ~residue_soil_dm_t,
      ~area_ha, ~production_t,
    -3.75, 40.25, polity,       15L,             2511L,          yr,
      240,           120,           40,         120,
      60,       280,
    -3.75, 40.25, polity,       44L,             2513L,          yr,
      140,            70,           25,          70,
      40,       160,
    -3.25, 40.25, polity,       15L,             2511L,          yr,
      300,           150,           50,         150,
      80,       350
  )

  # Cell (-3.75, 40.25): two cropland groups both sequestering N
  # (son_change_kgn_ha < 0), total = -seq_rate_kgn_ha * (60 + 40) / 1000 t N.
  # Cell (-3.25, 40.25): net mineralization only (son_change_kgn_ha > 0).
  cb <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~land_use,                        ~year, ~area_ha, ~son_change_kgn_ha,
    -3.75, 40.25, polity,       "cropland_rainfed_herbaceous",    yr,    60,       seq_rate_kgn_ha,
    -3.75, 40.25, polity,       "cropland_irrigated_herbaceous",  yr,    40,       seq_rate_kgn_ha,
    -3.75, 40.25, polity,       "grassland",                      yr,    50,       -50,
    -3.25, 40.25, polity,       "cropland_rainfed_herbaceous",    yr,    80,       50
  )

  regime_shares <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~item_cbs_code, ~year,
      ~irrigated_area_share, ~irrigated_yield_share,
    -3.75, 40.25, polity,       2511L,          yr,    0.25, 0.35,
    -3.75, 40.25, polity,       2513L,          yr,    0.50, 0.60,
    -3.75, 40.25, polity,       3000L,          yr,    0.00, 0.00,
    -3.25, 40.25, polity,       2511L,          yr,    0.00, 0.00
  )

  keys <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~item_cbs_code, ~year,
    -3.75, 40.25, polity,       2511L,          yr,
    -3.75, 40.25, polity,       2513L,          yr,
    -3.75, 40.25, polity,       3000L,          yr,
    -3.25, 40.25, polity,       2511L,          yr,
    -3.75, 40.25, polity,       NA_integer_,    yr,
    -3.25, 40.25, polity,       NA_integer_,    yr
  )

  drivers <- tidyr::crossing(
    keys,
    fert_type = c("Synthetic", "Excreta", "SOM", "Recycling")
  ) |>
    dplyr::mutate(moisture_regime = "wet")

  leaching_drivers <- dplyr::mutate(keys, moisture_regime = "wet")

  data <- list(
    n_inputs = n_inputs,
    npp_n_input = npp,
    carbon_balance = cb,
    regime_shares = regime_shares,
    n_balance_drivers = drivers,
    n_balance_leaching_drivers = leaching_drivers
  )
  if (isTRUE(include_support)) {
    data$ag_land_support <- support
  }
  if (!is.null(unattributed_method)) {
    data$unattributed_method <- unattributed_method
  }
  data
}

.nbs_methods <- function(leaching = "fracleach_surplus", regime = "none") {
  list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = leaching,
    regime = regime
  )
}

testthat::test_that("legacy_na reproduces #1983 zeroing while mirror_unattributed preserves SOM sequestration", {
  data <- .nbs_test_fixture(seq_rate_kgn_ha = -100)
  methods <- .nbs_methods(leaching = "fracleach_surplus", regime = "none")

  # Default (omitted) and explicit "legacy_na" must be bit-for-bit identical.
  default_out <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = data
  ))
  testthat::expect_message(
    whep::build_nitrogen_balance(
      methods = methods,
      resolution = "grid",
      data = data,
      som_seq_allocation = "legacy_na"
    ),
    class = "whep_som_seq_legacy_na_zeroed"
  )
  legacy_out <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = data,
    som_seq_allocation = "legacy_na"
  ))
  testthat::expect_identical(default_out, legacy_out)
  testthat::expect_false("method_som_seq_allocation" %in% names(legacy_out))

  # Legacy mode reproduces #1983: 100% of 10 t N cropland SOM sequestration
  # lands on NA-item rows with n_input_full_t = 0 and gets zeroed by cap.
  legacy_na_rows <- dplyr::filter(legacy_out, is.na(.data$item_cbs_code))
  testthat::expect_equal(nrow(legacy_na_rows), 2L)
  testthat::expect_equal(sum(legacy_out$som_sequestration_n_t), 0)

  # Opt-in "mirror_unattributed" eliminates NA ghost rows and preserves real
  # cropland SOM sequestration on crop rows (60:40 split -> 6 t and 4 t N).
  mirrored <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = data,
    som_seq_allocation = "mirror_unattributed"
  ))
  testthat::expect_equal(sum(is.na(mirrored$item_cbs_code)), 0L)
  testthat::expect_true("method_som_seq_allocation" %in% names(mirrored))
  testthat::expect_true(all(
    mirrored$method_som_seq_allocation == "mirror_unattributed"
  ))

  expected_seq <- 10
  testthat::expect_equal(
    sum(mirrored$som_sequestration_n_t),
    expected_seq,
    tolerance = 1e-12
  )
  wheat <- dplyr::filter(
    mirrored,
    .data$lon == -3.75,
    .data$item_cbs_code == 2511L
  )
  barley <- dplyr::filter(
    mirrored,
    .data$lon == -3.75,
    .data$item_cbs_code == 2513L
  )
  grass <- dplyr::filter(
    mirrored,
    .data$lon == -3.75,
    .data$item_cbs_code == 3000L
  )
  testthat::expect_equal(wheat$som_sequestration_n_t, 6, tolerance = 1e-12)
  testthat::expect_equal(barley$som_sequestration_n_t, 4, tolerance = 1e-12)
  testthat::expect_equal(grass$som_sequestration_n_t, 0, tolerance = 1e-12)

  # Balance closure and leaching partition invariants hold on every row.
  testthat::expect_equal(
    mirrored$n_input_full_t - mirrored$n_output_full_t,
    mirrored$n_balance_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    mirrored$no3_n_t +
      mirrored$denitrification_n_t +
      mirrored$retained_profile_n_t,
    mirrored$surplus_t,
    tolerance = 1e-12
  )

  # Surplus, leaching, and GWP decrease; NUE_som/useful/full increase;
  # harvest-removal surplus and direct input emissions do not move.
  legacy_crops <- dplyr::filter(legacy_out, !is.na(.data$item_cbs_code))
  testthat::expect_equal(
    sum(mirrored$n_balance_t) - sum(legacy_crops$n_balance_t),
    -expected_seq,
    tolerance = 1e-12
  )
  testthat::expect_lt(sum(mirrored$surplus_t), sum(legacy_crops$surplus_t))
  testthat::expect_lt(sum(mirrored$no3_n_t), sum(legacy_crops$no3_n_t))
  testthat::expect_lt(
    sum(mirrored$total_gwp_co2e_kg),
    sum(legacy_crops$total_gwp_co2e_kg)
  )
  testthat::expect_gt(
    wheat$nue_som,
    legacy_crops$nue_som[
      legacy_crops$lon == -3.75 & legacy_crops$item_cbs_code == 2511L
    ]
  )
  testthat::expect_gt(
    wheat$nue_useful,
    legacy_crops$nue_useful[
      legacy_crops$lon == -3.75 & legacy_crops$item_cbs_code == 2511L
    ]
  )
  testthat::expect_gt(
    wheat$nue_full,
    legacy_crops$nue_full[
      legacy_crops$lon == -3.75 & legacy_crops$item_cbs_code == 2511L
    ]
  )

  # Harvest-removal surplus is unaffected by SOM sequestration allocation.
  hr_legacy <- whep::calculate_n_surplus(legacy_out)
  hr_mirror <- whep::calculate_n_surplus(mirrored)
  testthat::expect_equal(
    sum(hr_mirror$surplus_n_t),
    sum(hr_legacy$surplus_n_t),
    tolerance = 1e-12
  )
})

testthat::test_that("mirror_unattributed works under rainfed/irrigated yield_split", {
  data <- .nbs_test_fixture(seq_rate_kgn_ha = -100)
  methods <- .nbs_methods(leaching = "ipcc_fracleach", regime = "yield_split")

  legacy <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = data,
    som_seq_allocation = "legacy_na"
  ))
  mirrored <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = data,
    som_seq_allocation = "mirror_unattributed"
  ))

  # Legacy spawns 2 regimes x 2 cropland cells = 4 NA-item ghost rows.
  testthat::expect_equal(sum(is.na(legacy$item_cbs_code)), 4L)
  testthat::expect_equal(sum(legacy$som_sequestration_n_t), 0)

  # Mirrored spawns 0 NA-item ghost rows and splits SOM seq by area share.
  testthat::expect_equal(sum(is.na(mirrored$item_cbs_code)), 0L)
  testthat::expect_equal(
    sum(mirrored$som_sequestration_n_t),
    10,
    tolerance = 1e-12
  )
  wheat_rf <- dplyr::filter(
    mirrored,
    .data$lon == -3.75,
    .data$item_cbs_code == 2511L,
    .data$water_regime == "rainfed"
  )
  wheat_ir <- dplyr::filter(
    mirrored,
    .data$lon == -3.75,
    .data$item_cbs_code == 2511L,
    .data$water_regime == "irrigated"
  )
  testthat::expect_equal(
    wheat_rf$som_sequestration_n_t,
    6 * 0.75,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    wheat_ir$som_sequestration_n_t,
    6 * 0.25,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    mirrored$n_input_full_t - mirrored$n_output_full_t,
    mirrored$n_balance_t,
    tolerance = 1e-12
  )
})

testthat::test_that("N-limitation cap only trims deficit crop rows under mirror_unattributed", {
  # Give barley low synthetic input so its pre-SOM surplus (~10.2 t) sits below
  # its 16 t allocated share of 40 t cropland SOM sequestration, while wheat's
  # pre-SOM surplus (~27.5 t) stays above its 24 t allocated share.
  data <- .nbs_test_fixture(seq_rate_kgn_ha = -400)
  data$n_inputs$n_input_t[
    data$n_inputs$item_cbs_code == 2513L &
      data$n_inputs$fert_type == "synthetic"
  ] <- 10
  methods <- .nbs_methods(leaching = "fracleach_surplus", regime = "none")

  mirrored <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = data,
    som_seq_allocation = "mirror_unattributed"
  ))
  # Pre-cap allocation must conserve 40 t N exactly.
  key <- whep:::.nb_key("grid")
  x_in <- whep:::.nb_inputs(data$n_inputs, key) |>
    whep:::.nb_add_prod_n(data, key)
  pre_cap <- whep:::.nb_add_som_sequestration(
    x_in,
    data,
    key,
    som_seq_allocation = "mirror_unattributed"
  )
  testthat::expect_equal(
    sum(pre_cap$som_sequestration_n_t),
    40,
    tolerance = 1e-12
  )

  # Post-cap: wheat keeps 100% of its 24 t; barley is partially capped at its
  # pre-SOM surplus so its post-cap n_balance_t equals 0.
  wheat <- dplyr::filter(
    mirrored,
    .data$lon == -3.75,
    .data$item_cbs_code == 2511L
  )
  barley <- dplyr::filter(
    mirrored,
    .data$lon == -3.75,
    .data$item_cbs_code == 2513L
  )
  testthat::expect_equal(wheat$som_sequestration_n_t, 24, tolerance = 1e-12)
  testthat::expect_gt(barley$som_sequestration_n_t, 0)
  testthat::expect_lt(barley$som_sequestration_n_t, 16)
  testthat::expect_equal(barley$n_balance_t, 0, tolerance = 1e-12)
  testthat::expect_equal(
    mirrored$n_input_full_t - mirrored$n_output_full_t,
    mirrored$n_balance_t,
    tolerance = 1e-12
  )
})

testthat::test_that("mirror_unattributed falls back to cell-level NA row only when cell has zero crop area", {
  data <- .nbs_test_fixture(seq_rate_kgn_ha = -100)
  # Add a sequestering cropland cell (-2.75, 40.25) with NO cropland support.
  data$carbon_balance <- dplyr::bind_rows(
    data$carbon_balance,
    tibble::tibble(
      lon = -2.75,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      land_use = "cropland_rainfed_herbaceous",
      year = 2010L,
      area_ha = 20,
      son_change_kgn_ha = -100
    )
  )
  data$n_balance_leaching_drivers <- dplyr::bind_rows(
    data$n_balance_leaching_drivers,
    tibble::tibble(
      lon = -2.75,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_cbs_code = NA_integer_,
      year = 2010L,
      moisture_regime = "wet"
    )
  )

  # Pre-cap conservation holds across supported + fallback cells (10 + 2 = 12).
  key <- whep:::.nb_key("grid")
  x_in <- whep:::.nb_inputs(data$n_inputs, key) |>
    whep:::.nb_add_prod_n(data, key)
  pre_cap <- whep:::.nb_add_som_sequestration(
    x_in,
    data,
    key,
    som_seq_allocation = "mirror_unattributed"
  )
  testthat::expect_equal(
    sum(pre_cap$som_sequestration_n_t),
    12,
    tolerance = 1e-12
  )

  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nbs_methods(),
    resolution = "grid",
    data = data,
    som_seq_allocation = "mirror_unattributed"
  ))
  fb <- dplyr::filter(out, is.na(.data$item_cbs_code))
  testthat::expect_equal(nrow(fb), 1L)
  testthat::expect_equal(fb$lon, -2.75)
  testthat::expect_identical(
    fb$method_som_seq_allocation,
    "mirror_unattributed_cell_fallback"
  )
  # Supported cell still keeps its full 10 t N on crop rows.
  testthat::expect_equal(
    sum(out$som_sequestration_n_t[!is.na(out$item_cbs_code)]),
    10,
    tolerance = 1e-12
  )
})

testthat::test_that("mirror_unattributed mirrors agricultural_area unattributed_method onto grassland too", {
  data <- .nbs_test_fixture(
    seq_rate_kgn_ha = -100,
    unattributed_method = "agricultural_area"
  )
  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nbs_methods(),
    resolution = "grid",
    data = data,
    som_seq_allocation = "mirror_unattributed"
  ))
  # Cell (-3.75, 40.25) has 60 ha wheat + 40 ha barley + 50 ha grass = 150 ha.
  cell <- dplyr::filter(out, .data$lon == -3.75)
  testthat::expect_equal(
    cell$som_sequestration_n_t[cell$item_cbs_code == 2511L],
    10 * 60 / 150,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cell$som_sequestration_n_t[cell$item_cbs_code == 2513L],
    10 * 40 / 150,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    cell$som_sequestration_n_t[cell$item_cbs_code == 3000L],
    10 * 50 / 150,
    tolerance = 1e-12
  )
})

testthat::test_that("mirror_unattributed works at polity resolution and without ag_land_support", {
  # Without ag_land_support: derives crop weights from NPP area_ha on x.
  data_no_sup <- .nbs_test_fixture(
    seq_rate_kgn_ha = -100,
    include_support = FALSE
  )
  grid_no_sup <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nbs_methods(),
    resolution = "grid",
    data = data_no_sup,
    som_seq_allocation = "mirror_unattributed"
  ))
  testthat::expect_equal(sum(is.na(grid_no_sup$item_cbs_code)), 0L)
  testthat::expect_equal(
    sum(grid_no_sup$som_sequestration_n_t),
    10,
    tolerance = 1e-12
  )

  # Polity resolution: allocates across polity crop rows by polity cropland area.
  data_pol <- .nbs_test_fixture(seq_rate_kgn_ha = -100)
  data_pol$n_inputs <- data_pol$n_inputs |>
    dplyr::summarise(
      n_input_t = sum(.data$n_input_t),
      excreta_cpp_share = dplyr::first(.data$excreta_cpp_share),
      method_excreta_species = dplyr::first(.data$method_excreta_species),
      method_unattributed = dplyr::first(.data$method_unattributed),
      .by = c("polity_code", "item_cbs_code", "year", "fert_type")
    )
  data_pol$n_balance_drivers <- dplyr::distinct(
    data_pol$n_balance_drivers,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year,
    .data$fert_type,
    .data$moisture_regime
  )
  data_pol$n_balance_leaching_drivers <- dplyr::distinct(
    data_pol$n_balance_leaching_drivers,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year,
    .data$moisture_regime
  )
  pol_out <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nbs_methods(),
    resolution = "polity",
    data = data_pol,
    som_seq_allocation = "mirror_unattributed"
  ))
  testthat::expect_equal(sum(is.na(pol_out$item_cbs_code)), 0L)
  # Polity cropland area: wheat 60 + 80 = 140 ha, barley 40 ha (total 180 ha).
  testthat::expect_equal(
    pol_out$som_sequestration_n_t[pol_out$item_cbs_code == 2511L],
    10 * 140 / 180,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pol_out$som_sequestration_n_t[pol_out$item_cbs_code == 2513L],
    10 * 40 / 180,
    tolerance = 1e-12
  )
})

testthat::test_that("som_seq_allocation validates input and handles NULL or zero carbon_balance", {
  data <- .nbs_test_fixture(seq_rate_kgn_ha = -100)
  testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = .nbs_methods(),
      data = data,
      som_seq_allocation = "bogus"
    ),
    class = "rlang_error"
  )

  # NULL carbon_balance still stamps method_som_seq_allocation when opted in.
  data_null <- data
  data_null$carbon_balance <- NULL
  out_null <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nbs_methods(),
    resolution = "grid",
    data = data_null,
    som_seq_allocation = "mirror_unattributed"
  ))
  testthat::expect_equal(sum(out_null$som_sequestration_n_t), 0)
  testthat::expect_true(all(
    out_null$method_som_seq_allocation == "mirror_unattributed"
  ))

  # Positive-only (mineralization-only) carbon_balance spawns 0 NA ghost rows.
  data_min <- .nbs_test_fixture(seq_rate_kgn_ha = 50)
  out_min <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nbs_methods(),
    resolution = "grid",
    data = data_min,
    som_seq_allocation = "mirror_unattributed"
  ))
  testthat::expect_equal(sum(is.na(out_min$item_cbs_code)), 0L)
  testthat::expect_equal(sum(out_min$som_sequestration_n_t), 0)
  testthat::expect_true(all(
    out_min$method_som_seq_allocation == "mirror_unattributed"
  ))
})
