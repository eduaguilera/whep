# Shared 2x2-cell balance fixture. Cell (0.25,0.25) has groundwater as the
# tighter water load, cell (0.75,0.25) has surface water as the tighter one, so
# binding_water_medium can be checked both ways. The crops span cells so the
# grid -> polity aggregation can be checked.
.npb_balance_fixture <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~area_code,
    ~item_cbs_code,
    ~year,
    ~area_ha,
    ~nh3_n_t,
    ~no3_n_t,
    0.25, 0.25, 1L, 2511L, 2010L, 100, 4.0, 2.0,
    0.25, 0.25, 1L, 2513L, 2010L, 50, 0.5, 3.0,
    0.75, 0.25, 1L, 2511L, 2010L, 200, 2.0, 8.0,
    0.25, 0.75, 1L, 2511L, 2010L, 40, 1.0, 1.0,
    0.75, 0.75, 1L, 2555L, 2010L, 10, 0.3, 0.5
  )
}

.npb_loads_fixture <- function() {
  list(
    crit_nh3_emission = tibble::tribble(
      ~lon, ~lat, ~value,
      0.25, 0.25, 25,
      0.75, 0.25, 30,
      0.25, 0.75, 20,
      0.75, 0.75, 100
    ) |>
      dplyr::mutate(critical_var = "crit_nh3_emission"),
    crit_leaching_gw = tibble::tribble(
      ~lon, ~lat, ~value,
      0.25, 0.25, 30,
      0.75, 0.25, 50,
      0.25, 0.75, 45,
      0.75, 0.75, 60
    ) |>
      dplyr::mutate(critical_var = "crit_leaching_gw"),
    crit_load_sw = tibble::tribble(
      ~lon, ~lat, ~value,
      0.25, 0.25, 40,
      0.75, 0.25, 20,
      0.25, 0.75, 55,
      0.75, 0.75, 70
    ) |>
      dplyr::mutate(critical_var = "crit_load_sw")
  )
}

.npb_row <- function(out, cell_lon, item) {
  dplyr::filter(
    out,
    .data$lon == cell_lon,
    .data$lat == 0.25,
    .data$item_cbs_code == item
  )
}

testthat::test_that("air pressure exceeds the critical ammonia by the share", {
  out <- whep::build_n_pathway_exceedance(
    .npb_balance_fixture(),
    .npb_loads_fixture(),
    resolution = "grid"
  )
  row <- .npb_row(out, 0.25, 2511L)
  # nh3 4 t over 100 ha -> 40 kg N/ha vs critical 25 -> share 0.375.
  testthat::expect_equal(row$actual_air_kgn_ha, 40)
  testthat::expect_equal(row$exceed_share_air, 0.375)
  testthat::expect_equal(row$exceedance_air_kgn_ha, 15)
  testthat::expect_equal(row$within_air_kgn_ha, 25)
  testthat::expect_equal(row$exceedance_air_n_t, 1.5)
  testthat::expect_equal(row$within_air_n_t, 2.5)
  testthat::expect_equal(row$actual_air_n_t, 4)
})

testthat::test_that("the tighter water load binds per cell", {
  out <- whep::build_n_pathway_exceedance(
    .npb_balance_fixture(),
    .npb_loads_fixture(),
    resolution = "grid"
  )
  gw_cell <- .npb_row(out, 0.25, 2511L)
  sw_cell <- .npb_row(out, 0.75, 2511L)
  # (0.25,0.25): min(gw 30, sw 40) = 30, groundwater binds.
  testthat::expect_equal(gw_cell$critical_water_kgn_ha, 30)
  testthat::expect_equal(gw_cell$binding_water_medium, "groundwater")
  # (0.75,0.25): min(gw 50, sw 20) = 20, surface water binds.
  testthat::expect_equal(sw_cell$critical_water_kgn_ha, 20)
  testthat::expect_equal(sw_cell$binding_water_medium, "surface_water")
  # (0.75,0.25): no3 8 t over 200 ha -> 40 kg N/ha vs critical 20 -> share 0.5.
  testthat::expect_equal(sw_cell$actual_water_kgn_ha, 40)
  testthat::expect_equal(sw_cell$exceed_share_water, 0.5)
})

testthat::test_that("binding_boundary picks the higher-exceedance medium", {
  out <- whep::build_n_pathway_exceedance(
    .npb_balance_fixture(),
    .npb_loads_fixture(),
    resolution = "grid"
  )
  # (0.25,0.25) crop 2511: air share 0.375, water 20<30 so 0 -> air binds.
  testthat::expect_equal(.npb_row(out, 0.25, 2511L)$binding_boundary, "air")
  # (0.75,0.25) crop 2511: air 10<30 so 0, water share 0.5 -> water binds.
  testthat::expect_equal(.npb_row(out, 0.75, 2511L)$binding_boundary, "water")
  # (0.75,0.75) crop 2555: neither medium exceeds -> none.
  none_row <- dplyr::filter(out, .data$item_cbs_code == 2555L)
  testthat::expect_equal(none_row$binding_boundary, "none")
})

testthat::test_that("a zero-area (non-crop) row gets NA binding_boundary, not 'both'", {
  # Regression: rows with area_ha 0/NA (the per-cell deposition / urban / SOM
  # non-crop terms) have NA per-hectare exceedance shares, which fail every
  # case_when comparison and used to fall through to the "both" default. They
  # must be NA -- a row with no agricultural area has no binding medium. Keep
  # the row even when it lies outside all three critical-load rasters.
  balance <- dplyr::bind_rows(
    .npb_balance_fixture(),
    tibble::tibble(
      lon = 9.25,
      lat = 9.25,
      area_code = 1L,
      item_cbs_code = NA_integer_,
      year = 2010L,
      area_ha = 0,
      nh3_n_t = 5,
      no3_n_t = 5
    )
  )
  out <- whep::build_n_pathway_exceedance(
    balance,
    .npb_loads_fixture(),
    resolution = "grid"
  )
  na_row <- dplyr::filter(out, is.na(.data$item_cbs_code))
  testthat::expect_equal(nrow(na_row), 1L)
  testthat::expect_true(is.na(na_row$binding_boundary))
})

testthat::test_that("missing pathway-load coverage aborts", {
  loads <- .npb_loads_fixture()
  loads$crit_load_sw <- dplyr::filter(
    loads$crit_load_sw,
    .data$lon != 0.75 | .data$lat != 0.75
  )
  testthat::expect_error(
    whep::build_n_pathway_exceedance(
      .npb_balance_fixture(),
      loads,
      resolution = "grid"
    ),
    "Critical-layer coverage is incomplete|critical_sw_kgn_ha"
  )
})

testthat::test_that("each medium conserves and shares stay in [0, 1]", {
  out <- whep::build_n_pathway_exceedance(
    .npb_balance_fixture(),
    .npb_loads_fixture(),
    resolution = "grid"
  )
  testthat::expect_equal(
    out$exceedance_air_kgn_ha + out$within_air_kgn_ha,
    out$actual_air_kgn_ha
  )
  testthat::expect_equal(
    out$exceedance_air_n_t + out$within_air_n_t,
    out$actual_air_n_t
  )
  testthat::expect_equal(
    out$exceedance_water_kgn_ha + out$within_water_kgn_ha,
    out$actual_water_kgn_ha
  )
  testthat::expect_equal(
    out$exceedance_water_n_t + out$within_water_n_t,
    out$actual_water_n_t
  )
  testthat::expect_true(
    all(out$exceed_share_air >= 0 & out$exceed_share_air <= 1)
  )
  testthat::expect_true(
    all(out$exceed_share_water >= 0 & out$exceed_share_water <= 1)
  )
})

testthat::test_that("grid resolution retains the per-crop key and stamps", {
  testthat::skip_if_not_installed("pointblank")
  balance <- .npb_balance_fixture()
  out <- whep::build_n_pathway_exceedance(
    balance,
    .npb_loads_fixture(),
    resolution = "grid"
  )
  pointblank::expect_col_exists(
    out,
    c("lon", "lat", "area_code", "item_cbs_code", "year")
  )
  testthat::expect_equal(nrow(out), nrow(balance))
  keyed <- dplyr::distinct(
    out,
    .data$lon,
    .data$lat,
    .data$item_cbs_code,
    .data$year
  )
  testthat::expect_equal(nrow(keyed), nrow(balance))
  testthat::expect_true(all(out$nh3_source == "soil"))
  testthat::expect_true(all(out$method_boundary == "pathway"))
})

testthat::test_that("total_agricultural adds manure ammonia to the air", {
  manure <- tibble::tribble(
    ~lon,
    ~lat,
    ~area_code,
    ~item_cbs_code,
    ~year,
    ~manure_mgmt_nh3_n_t,
    0.25, 0.25, 1L, 2511L, 2010L, 1.0
  )
  soil <- whep::build_n_pathway_exceedance(
    .npb_balance_fixture(),
    .npb_loads_fixture(),
    nh3_source = "soil",
    resolution = "grid"
  )
  total <- whep::build_n_pathway_exceedance(
    .npb_balance_fixture(),
    .npb_loads_fixture(),
    nh3_source = "total_agricultural",
    data = list(manure_mgmt_nh3_n_t = manure),
    resolution = "grid"
  )
  # (0.25,0.25) crop 2511: 4 t + 1 t manure over 100 ha -> 50 kg N/ha (was 40).
  testthat::expect_equal(.npb_row(soil, 0.25, 2511L)$actual_air_kgn_ha, 40)
  testthat::expect_equal(.npb_row(total, 0.25, 2511L)$actual_air_kgn_ha, 50)
  testthat::expect_gt(
    .npb_row(total, 0.25, 2511L)$exceed_share_air,
    .npb_row(soil, 0.25, 2511L)$exceed_share_air
  )
  testthat::expect_true(all(total$nh3_source == "total_agricultural"))
})

testthat::test_that("total_agricultural without manure aborts", {
  testthat::expect_error(
    whep::build_n_pathway_exceedance(
      .npb_balance_fixture(),
      .npb_loads_fixture(),
      nh3_source = "total_agricultural",
      resolution = "grid"
    ),
    "manure-management|total_agricultural"
  )
})

testthat::test_that("polity resolution sums the per-medium mass terms", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_n_pathway_exceedance(
    .npb_balance_fixture(),
    .npb_loads_fixture(),
    resolution = "polity"
  )
  pointblank::expect_col_exists(out, c("area_code", "item_cbs_code", "year"))
  testthat::expect_false(rlang::has_name(out, "lon"))
  crop <- dplyr::filter(out, .data$item_cbs_code == 2511L)
  # crop 2511 air mass: 4 (0.25,0.25) + 2 (0.75,0.25) + 1 (0.25,0.75) = 7.
  testthat::expect_equal(crop$actual_air_n_t, 7)
  testthat::expect_equal(
    crop$exceedance_air_n_t + crop$within_air_n_t,
    crop$actual_air_n_t
  )
  testthat::expect_equal(
    crop$exceedance_water_n_t + crop$within_water_n_t,
    crop$actual_water_n_t
  )
})

testthat::test_that("build_n_pathway_exceedance(example = TRUE) runs", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_n_pathway_exceedance(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  pointblank::expect_col_exists(
    out,
    c(
      "item_cbs_code",
      "exceed_share_air",
      "exceed_share_water",
      "binding_boundary",
      "binding_water_medium"
    )
  )
  testthat::expect_equal(
    out$exceedance_air_n_t + out$within_air_n_t,
    out$actual_air_n_t
  )
  testthat::expect_equal(
    out$exceedance_water_n_t + out$within_water_n_t,
    out$actual_water_n_t
  )
})

testthat::test_that("manure ammonia is booked once across rainfed/irrigated rows", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  # After the many-to-one join both regime rows carry the key's full 1 t.
  joined <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~water_regime, ~area_ha,
    ~manure_mgmt_nh3_n_t,
    0.25, 0.25, 1L, 2511L, 2010L, "rainfed", 30, 1,
    0.25, 0.25, 1L, 2511L, 2010L, "irrigated", 70, 1,
    0.75, 0.25, 1L, 2511L, 2010L, "rainfed", 0, 2,
    0.75, 0.25, 1L, 2511L, 2010L, "irrigated", 0, 2
  )
  out <- whep:::.npb_share_manure_by_regime(joined, key)
  testthat::expect_equal(out$manure_mgmt_nh3_n_t, c(0.3, 0.7, 2, 0))
  unsplit <- dplyr::select(joined, -"water_regime")
  testthat::expect_identical(
    whep:::.npb_share_manure_by_regime(unsplit, key),
    unsplit
  )
})

testthat::test_that("manure ammonia follows N input on a key with no area", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  joined <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~water_regime, ~area_ha,
    ~n_input_std_t, ~manure_mgmt_nh3_n_t,
    0.25, 0.25, 1L, 2511L, 2010L, "rainfed", 0, 1, 4,
    0.25, 0.25, 1L, 2511L, 2010L, "irrigated", 0, 3, 4
  )
  out <- whep:::.npb_share_manure_by_regime(joined, key)
  testthat::expect_equal(out$manure_mgmt_nh3_n_t, c(1, 3))
})

testthat::test_that("build_n_pathway_exceedance runs on pure polity_code with parity", {
  bal_area <- .npb_balance_fixture()
  bal_pol <- bal_area |>
    dplyr::mutate(polity_code = "ARM-1991-2025") |>
    dplyr::select(-"area_code")
  loads <- .npb_loads_fixture()

  grid_area <- whep::build_n_pathway_exceedance(
    bal_area,
    loads,
    resolution = "grid"
  )
  grid_pol <- whep::build_n_pathway_exceedance(
    bal_pol,
    loads,
    resolution = "grid"
  )
  testthat::expect_true("polity_code" %in% names(grid_pol))
  testthat::expect_false("area_code" %in% names(grid_pol))
  num_cols <- c(
    "actual_air_kgn_ha",
    "exceedance_air_n_t",
    "within_air_n_t",
    "actual_air_n_t",
    "actual_water_kgn_ha",
    "exceedance_water_n_t",
    "within_water_n_t",
    "actual_water_n_t"
  )
  testthat::expect_equal(grid_pol[num_cols], grid_area[num_cols])
  testthat::expect_identical(
    grid_pol$binding_boundary,
    grid_area$binding_boundary
  )
  testthat::expect_equal(
    grid_pol$exceedance_air_n_t + grid_pol$within_air_n_t,
    grid_pol$actual_air_n_t
  )
  testthat::expect_equal(
    grid_pol$exceedance_water_n_t + grid_pol$within_water_n_t,
    grid_pol$actual_water_n_t
  )

  agg_area <- whep::build_n_pathway_exceedance(
    bal_area,
    loads,
    resolution = "polity"
  )
  agg_pol <- whep::build_n_pathway_exceedance(
    bal_pol,
    loads,
    resolution = "polity"
  )
  testthat::expect_true("polity_code" %in% names(agg_pol))
  testthat::expect_false("area_code" %in% names(agg_pol))
  mass_cols <- c(
    "exceedance_air_n_t",
    "within_air_n_t",
    "actual_air_n_t",
    "exceedance_water_n_t",
    "within_water_n_t",
    "actual_water_n_t"
  )
  testthat::expect_equal(agg_pol[mass_cols], agg_area[mass_cols])

  manure_area <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~manure_mgmt_nh3_n_t,
    0.25, 0.25, 1L,         2511L,          2010L, 1.0
  )
  manure_pol <- manure_area |>
    dplyr::mutate(polity_code = "ARM-1991-2025") |>
    dplyr::select(-"area_code")
  tot_area <- whep::build_n_pathway_exceedance(
    bal_area,
    loads,
    nh3_source = "total_agricultural",
    data = list(manure_mgmt_nh3_n_t = manure_area),
    resolution = "grid"
  )
  tot_pol <- whep::build_n_pathway_exceedance(
    bal_pol,
    loads,
    nh3_source = "total_agricultural",
    data = list(manure_mgmt_nh3_n_t = manure_pol),
    resolution = "grid"
  )
  tot_mixed <- whep::build_n_pathway_exceedance(
    bal_pol,
    loads,
    nh3_source = "total_agricultural",
    data = list(manure_mgmt_nh3_n_t = manure_area),
    resolution = "grid"
  )
  testthat::expect_equal(tot_pol[num_cols], tot_area[num_cols])
  testthat::expect_equal(tot_mixed[num_cols], tot_area[num_cols])
})

testthat::test_that("pathway aggregation preserves multi-method stamps, NA sums, and regime manure conservation", {
  bal <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~water_regime, ~year,
    ~area_ha, ~n_input_std_t, ~nh3_n_t, ~no3_n_t, ~method_nh3, ~method_leaching,
    0.25, 0.25, "ARM-1991-2025", 2511L,          "rainfed",     2010L,
    60,       3,              1.2,      1.8,      "m_b",       "l_1",
    0.25, 0.25, "ARM-1991-2025", 2511L,          "irrigated",   2010L,
    40,       7,              0.8,      1.2,      "m_a",       "l_1",
    0.75, 0.25, "ARM-1991-2025", 2513L,          "rainfed",     2010L,
    0,        0,              0.1,      0.1,      "m_a",       NA_character_
  )
  manure <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(0.25, 0.25),
    polity_code = "ARM-1991-2025",
    item_cbs_code = c(2511L, 2513L),
    year = 2010L,
    manure_mgmt_nh3_n_t = c(5.0, 2.0)
  )
  loads <- .npb_loads_fixture()

  grid_out <- whep::build_n_pathway_exceedance(
    bal,
    loads,
    nh3_source = "total_agricultural",
    resolution = "grid",
    data = list(manure_mgmt_nh3_n_t = manure)
  )
  # Crop 2511: 60/40 area split books 3 t rainfed + 2 t irrigated (sum = 5 t).
  c2511 <- dplyr::filter(grid_out, .data$item_cbs_code == 2511L)
  testthat::expect_equal(
    sum(c2511$actual_air_n_t),
    sum(bal$nh3_n_t[1:2]) + 5.0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    c2511$exceedance_air_n_t + c2511$within_air_n_t,
    c2511$actual_air_n_t,
    tolerance = 1e-12
  )

  pol_out <- whep::build_n_pathway_exceedance(
    bal,
    loads,
    nh3_source = "total_agricultural",
    resolution = "polity",
    data = list(manure_mgmt_nh3_n_t = manure)
  )
  p2511 <- dplyr::filter(pol_out, .data$item_cbs_code == 2511L)
  p2513 <- dplyr::filter(pol_out, .data$item_cbs_code == 2513L)
  testthat::expect_identical(p2511$method_nh3, "m_a|m_b")
  testthat::expect_identical(p2511$method_leaching, "l_1")
  # Zero-area crop 2513 has NA air/water mass -> .sum_if_any() keeps NA_real_.
  testthat::expect_true(is.na(p2513$actual_air_n_t))
  testthat::expect_identical(p2513$method_leaching, "")
  testthat::expect_null(attr(pol_out, ".internal.selfref"))
})

# Offline invariants and edge cases -------------------------------------------

testthat::test_that("pathway thresholds handle ties, zero/negative critical loads, and zero losses", {
  bal <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      5.0,      6.0,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      2.5,      3.0,
    0.25, 0.75, "ARM-1991-2025", 2511L,          2010L, 100,      0.0,      0.0,
    0.75, 0.75, "ARM-1991-2025", 2511L,          2010L, 100,      4.0,      3.0
  )
  loads <- list(
    crit_nh3_emission = tibble::tribble(
      ~lon, ~lat, ~value, ~critical_var,
      0.25, 0.25,  25,    "crit_nh3_emission",
      0.75, 0.25,  25,    "crit_nh3_emission",
      0.25, 0.75,   0,    "crit_nh3_emission",
      0.75, 0.75, -10,    "crit_nh3_emission"
    ),
    crit_leaching_gw = tibble::tribble(
      ~lon, ~lat, ~value, ~critical_var,
      0.25, 0.25,  30,    "crit_leaching_gw",
      0.75, 0.25,  30,    "crit_leaching_gw",
      0.25, 0.75,   0,    "crit_leaching_gw",
      0.75, 0.75,   0,    "crit_leaching_gw"
    ),
    crit_load_sw = tibble::tribble(
      ~lon, ~lat, ~value, ~critical_var,
      0.25, 0.25,  30,    "crit_load_sw",
      0.75, 0.25,  30,    "crit_load_sw",
      0.25, 0.75,  10,    "crit_load_sw",
      0.75, 0.75,  20,    "crit_load_sw"
    )
  )

  out <- whep::build_n_pathway_exceedance(bal, loads, resolution = "grid")

  # Conservation holds across every boundary regime.
  testthat::expect_equal(
    out$exceedance_air_kgn_ha + out$within_air_kgn_ha,
    out$actual_air_kgn_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$exceedance_air_n_t + out$within_air_n_t,
    out$actual_air_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$exceedance_water_kgn_ha + out$within_water_kgn_ha,
    out$actual_water_kgn_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$exceedance_water_n_t + out$within_water_n_t,
    out$actual_water_n_t,
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    out$exceed_share_air >= 0 & out$exceed_share_air <= 1
  ))
  testthat::expect_true(all(
    out$exceed_share_water >= 0 & out$exceed_share_water <= 1
  ))

  # Row 1: exact positive tie (both shares 0.5) -> "both"; gw == sw -> "groundwater".
  r1 <- out[out$lon == 0.25 & out$lat == 0.25, ]
  testthat::expect_equal(r1$exceed_share_air, 0.5)
  testthat::expect_equal(r1$exceed_share_water, 0.5)
  testthat::expect_identical(r1$binding_boundary, "both")
  testthat::expect_identical(r1$binding_water_medium, "groundwater")

  # Row 2: exact threshold equality (actual == critical) -> share 0, "none".
  r2 <- out[out$lon == 0.75 & out$lat == 0.25, ]
  testthat::expect_equal(r2$exceed_share_air, 0)
  testthat::expect_equal(r2$exceed_share_water, 0)
  testthat::expect_equal(r2$exceedance_air_n_t, 0)
  testthat::expect_equal(r2$within_air_n_t, 2.5)
  testthat::expect_identical(r2$binding_boundary, "none")

  # Row 3: zero losses against zero critical load -> share 0, zero mass, "none".
  r3 <- out[out$lon == 0.25 & out$lat == 0.75, ]
  testthat::expect_equal(r3$exceed_share_air, 0)
  testthat::expect_equal(r3$exceed_share_water, 0)
  testthat::expect_equal(r3$actual_air_n_t, 0)
  testthat::expect_equal(r3$actual_water_n_t, 0)
  testthat::expect_identical(r3$binding_boundary, "none")

  # Row 4: positive losses against negative/zero critical loads -> share 1, within 0.
  r4 <- out[out$lon == 0.75 & out$lat == 0.75, ]
  testthat::expect_equal(r4$exceed_share_air, 1)
  testthat::expect_equal(r4$exceed_share_water, 1)
  testthat::expect_equal(r4$exceedance_air_n_t, 4.0)
  testthat::expect_equal(r4$within_air_n_t, 0)
  testthat::expect_equal(r4$exceedance_water_n_t, 3.0)
  testthat::expect_equal(r4$within_water_n_t, 0)
  testthat::expect_identical(r4$binding_boundary, "both")
})

testthat::test_that("pathway exceedance obeys scaling, monotonicity, country/polity parity, and order invariance", {
  bal <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      4.0,      2.0,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 200,      2.0,      8.0,
    0.25, 0.75, "ESP-1800-2025", 2513L,          2015L, 50,       2.5,      3.0,
    0.75, 0.75, "ESP-1800-2025", 2513L,          2015L, 80,       1.6,      1.6
  )
  loads <- .npb_loads_fixture()

  g1 <- whep::build_n_pathway_exceedance(bal, loads, resolution = "grid")
  k <- 2.5
  bal_k <- dplyr::mutate(
    bal,
    area_ha = .data$area_ha * k,
    nh3_n_t = .data$nh3_n_t * k,
    no3_n_t = .data$no3_n_t * k
  )
  gk <- whep::build_n_pathway_exceedance(bal_k, loads, resolution = "grid")

  # Scaling area and losses together preserves intensities/shares and scales mass by k.
  rate_cols <- c(
    "actual_air_kgn_ha",
    "exceed_share_air",
    "exceedance_air_kgn_ha",
    "within_air_kgn_ha",
    "actual_water_kgn_ha",
    "exceed_share_water",
    "exceedance_water_kgn_ha",
    "within_water_kgn_ha"
  )
  mass_cols <- c(
    "exceedance_air_n_t",
    "within_air_n_t",
    "actual_air_n_t",
    "exceedance_water_n_t",
    "within_water_n_t",
    "actual_water_n_t"
  )
  testthat::expect_equal(gk[rate_cols], g1[rate_cols], tolerance = 1e-12)
  testthat::expect_identical(gk$binding_boundary, g1$binding_boundary)
  for (col in mass_cols) {
    testthat::expect_equal(gk[[col]], g1[[col]] * k, tolerance = 1e-12)
  }

  # Adding positive manure NH3 monotonically raises air pressure and leaves water untouched.
  manure <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~manure_mgmt_nh3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 1.5,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, NA_real_
  )
  gt <- whep::build_n_pathway_exceedance(
    bal,
    loads,
    nh3_source = "total_agricultural",
    data = list(manure_mgmt_nh3_n_t = manure),
    resolution = "grid"
  )
  testthat::expect_true(all(gt$actual_air_kgn_ha >= g1$actual_air_kgn_ha))
  testthat::expect_true(all(gt$exceed_share_air >= g1$exceed_share_air))
  testthat::expect_true(all(gt$exceedance_air_n_t >= g1$exceedance_air_n_t))
  water_cols <- c(
    "actual_water_kgn_ha",
    "exceed_share_water",
    "exceedance_water_n_t",
    "within_water_n_t",
    "actual_water_n_t",
    "binding_water_medium"
  )
  testthat::expect_identical(gt[water_cols], g1[water_cols])
  # NA manure_mgmt_nh3_n_t on row 2 coalesces to 0 without poisoning row 2.
  testthat::expect_equal(gt$actual_air_n_t[2L], g1$actual_air_n_t[2L])

  # country and polity resolutions are identical and match exact grid mass sums.
  pol_out <- whep::build_n_pathway_exceedance(bal, loads, resolution = "polity")
  cty_out <- whep::build_n_pathway_exceedance(
    bal,
    loads,
    resolution = "country"
  )
  testthat::expect_identical(cty_out, pol_out)

  key_cols <- c("polity_code", "item_cbs_code", "year")
  grid_sum <- g1 |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(mass_cols), sum),
      .by = dplyr::all_of(key_cols)
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(key_cols)))
  pol_ord <- dplyr::arrange(pol_out, dplyr::across(dplyr::all_of(key_cols)))
  testthat::expect_equal(
    pol_ord[mass_cols],
    grid_sum[mass_cols],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pol_ord$exceedance_air_n_t + pol_ord$within_air_n_t,
    pol_ord$actual_air_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pol_ord$exceedance_water_n_t + pol_ord$within_water_n_t,
    pol_ord$actual_water_n_t,
    tolerance = 1e-12
  )

  # Shuffling balance and critical-load rows leaves sorted outputs identical.
  bal_shuf <- bal[c(4L, 2L, 1L, 3L), ]
  loads_shuf <- lapply(loads, function(df) df[c(4L, 3L, 2L, 1L), ])
  g_shuf <- whep::build_n_pathway_exceedance(
    bal_shuf,
    loads_shuf,
    resolution = "grid"
  ) |>
    dplyr::arrange(.data$polity_code, .data$lon, .data$lat)
  g1_ord <- dplyr::arrange(g1, .data$polity_code, .data$lon, .data$lat)
  testthat::expect_equal(g_shuf, g1_ord, tolerance = 1e-12)

  p_shuf <- whep::build_n_pathway_exceedance(
    bal_shuf,
    loads_shuf,
    resolution = "polity"
  ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(key_cols)))
  testthat::expect_equal(p_shuf, pol_ord, tolerance = 1e-12)
})

testthat::test_that("pathway exceedance handles 0-row, single-row, NA, negative losses, types, and provenance", {
  loads <- .npb_loads_fixture()
  bal_pol <- .npb_balance_fixture() |>
    dplyr::mutate(polity_code = "ARM-1991-2025") |>
    dplyr::select(-"area_code")
  bal_area <- .npb_balance_fixture()

  # 0-row balance works cleanly across resolutions and key spaces.
  man0 <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    manure_mgmt_nh3_n_t = numeric()
  )
  e_grid_pol <- whep::build_n_pathway_exceedance(
    bal_pol[0L, ],
    loads,
    resolution = "grid"
  )
  e_pol_pol <- whep::build_n_pathway_exceedance(
    bal_pol[0L, ],
    loads,
    resolution = "polity"
  )
  e_tot_pol <- whep::build_n_pathway_exceedance(
    bal_pol[0L, ],
    loads,
    nh3_source = "total_agricultural",
    data = list(manure_mgmt_nh3_n_t = man0),
    resolution = "grid"
  )
  e_grid_area <- whep::build_n_pathway_exceedance(
    bal_area[0L, ],
    loads,
    resolution = "grid"
  )
  e_pol_area <- whep::build_n_pathway_exceedance(
    bal_area[0L, ],
    loads,
    resolution = "polity"
  )
  testthat::expect_identical(nrow(e_grid_pol), 0L)
  testthat::expect_identical(nrow(e_pol_pol), 0L)
  testthat::expect_identical(nrow(e_tot_pol), 0L)
  testthat::expect_identical(nrow(e_grid_area), 0L)
  testthat::expect_identical(nrow(e_pol_area), 0L)
  testthat::expect_true("polity_code" %in% names(e_grid_pol))
  testthat::expect_true("area_code" %in% names(e_grid_area))
  testthat::expect_null(attr(e_pol_pol, ".internal.selfref"))

  # Single-row balance works across grid, polity, and country.
  one <- bal_pol[1L, ]
  o_grid <- whep::build_n_pathway_exceedance(one, loads, resolution = "grid")
  o_pol <- whep::build_n_pathway_exceedance(one, loads, resolution = "polity")
  o_cty <- whep::build_n_pathway_exceedance(one, loads, resolution = "country")
  testthat::expect_identical(nrow(o_grid), 1L)
  testthat::expect_identical(nrow(o_pol), 1L)
  testthat::expect_identical(o_cty, o_pol)

  # NA nh3_n_t, NA no3_n_t, and NA/negative area_ha stay well-behaved.
  bal_na <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      NA_real_, 4.0,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      4.0,      NA_real_,
    9.25, 9.25, "ARM-1991-2025", 2511L,          2010L, NA_real_, 1.0,      1.0,
    9.75, 9.75, "ARM-1991-2025", 2511L,          2010L, -5,       1.0,      1.0
  )
  out_na <- whep::build_n_pathway_exceedance(bal_na, loads, resolution = "grid")
  testthat::expect_true(all(is.na(out_na$binding_boundary)))
  testthat::expect_true(is.na(out_na$actual_air_kgn_ha[1L]))
  testthat::expect_equal(out_na$actual_water_kgn_ha[1L], 40)
  testthat::expect_equal(out_na$actual_air_kgn_ha[2L], 40)
  testthat::expect_true(is.na(out_na$actual_water_kgn_ha[2L]))
  testthat::expect_true(all(is.na(out_na$actual_air_kgn_ha[3:4])))

  # Negative N losses emit whep_out_of_bounds_warning and still conserve mass.
  bal_neg <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      -2.0,     -1.0
  )
  testthat::expect_warning(
    whep::build_n_pathway_exceedance(
      dplyr::mutate(bal_neg, no3_n_t = 1.0),
      loads,
      resolution = "grid"
    ),
    class = "whep_out_of_bounds_warning"
  )
  testthat::expect_warning(
    whep::build_n_pathway_exceedance(
      dplyr::mutate(bal_neg, nh3_n_t = 1.0),
      loads,
      resolution = "grid"
    ),
    class = "whep_out_of_bounds_warning"
  )
  out_neg <- suppressWarnings(
    whep::build_n_pathway_exceedance(bal_neg, loads, resolution = "grid")
  )
  testthat::expect_equal(out_neg$exceed_share_air, 0)
  testthat::expect_equal(out_neg$exceed_share_water, 0)
  testthat::expect_equal(
    out_neg$exceedance_air_n_t + out_neg$within_air_n_t,
    out_neg$actual_air_n_t
  )
  testthat::expect_equal(
    out_neg$exceedance_water_n_t + out_neg$within_water_n_t,
    out_neg$actual_water_n_t
  )

  # Integer lon/lat matches double critical loads; double year/item in manure matches int.
  bal_int <- tibble::tibble(
    lon = 1L,
    lat = 2L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    area_ha = 100,
    nh3_n_t = 4.0,
    no3_n_t = 2.0
  )
  loads_int <- list(
    crit_nh3_emission = tibble::tibble(
      lon = 1.0,
      lat = 2.0,
      value = 25,
      critical_var = "crit_nh3_emission"
    ),
    crit_leaching_gw = tibble::tibble(
      lon = 1.0,
      lat = 2.0,
      value = 30,
      critical_var = "crit_leaching_gw"
    ),
    crit_load_sw = tibble::tibble(
      lon = 1.0,
      lat = 2.0,
      value = 40,
      critical_var = "crit_load_sw"
    )
  )
  man_dbl <- tibble::tibble(
    lon = 1.0,
    lat = 2.0,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511,
    year = 2010,
    manure_mgmt_nh3_n_t = 1.0
  )
  out_int <- whep::build_n_pathway_exceedance(
    bal_int,
    loads_int,
    nh3_source = "total_agricultural",
    data = list(manure_mgmt_nh3_n_t = man_dbl),
    resolution = "grid"
  )
  testthat::expect_equal(out_int$actual_air_kgn_ha, 50)

  # Legacy area_code data.table matches tibble without mutating caller object.
  dt_area <- data.table::as.data.table(bal_area)
  dt_snap <- data.table::copy(dt_area)
  out_dt <- whep::build_n_pathway_exceedance(
    dt_area,
    loads,
    resolution = "grid"
  )
  testthat::expect_identical(dt_area, dt_snap)
  testthat::expect_equal(
    out_dt,
    whep::build_n_pathway_exceedance(bal_area, loads, resolution = "grid")
  )
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  # Restricted provenance on balance propagates cleanly at resolution = "grid".
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  r_pol <- whep::build_n_pathway_exceedance(
    mark_res(bal_pol),
    loads,
    resolution = "grid"
  )
  r_area <- whep::build_n_pathway_exceedance(
    mark_res(bal_area),
    loads,
    resolution = "grid"
  )
  testthat::expect_identical(whep::whep_data_access(r_pol), "restricted")
  testthat::expect_identical(whep::whep_data_access(r_area), "restricted")
  testthat::expect_null(attr(r_pol, ".internal.selfref"))

  # 0-row water_regime manure sharing returns cleanly without error.
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")
  empty_reg <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    water_regime = character(),
    area_ha = numeric(),
    manure_mgmt_nh3_n_t = numeric()
  )
  testthat::expect_identical(
    whep:::.npb_share_manure_by_regime(empty_reg, key),
    empty_reg
  )
})

testthat::test_that("pathway exceedance aborts cleanly on invalid arguments, schemas, duplicates, and coverage gaps", {
  bal <- .npb_balance_fixture()
  loads <- .npb_loads_fixture()

  # Invalid enum selectors.
  testthat::expect_error(
    whep::build_n_pathway_exceedance(bal, loads, nh3_source = "atmosphere"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_n_pathway_exceedance(bal, loads, resolution = "basin"),
    class = "rlang_error"
  )

  # Missing required balance columns.
  testthat::expect_error(
    whep::build_n_pathway_exceedance(dplyr::select(bal, -"no3_n_t"), loads),
    "no3_n_t"
  )
  testthat::expect_error(
    whep::build_n_pathway_exceedance(dplyr::select(bal, -"area_ha"), loads),
    "area_ha"
  )

  # Missing / NULL / bad-schema / wrong-provenance critical_loads layers.
  testthat::expect_error(
    whep::build_n_pathway_exceedance(bal, loads[c("crit_nh3_emission")]),
    "Missing element"
  )
  null_loads <- loads
  null_loads$crit_load_sw <- NULL
  testthat::expect_error(
    whep::build_n_pathway_exceedance(bal, null_loads),
    "Missing element"
  )
  bad_prov <- loads
  bad_prov$crit_load_sw$critical_var <- "crit_leaching_gw"
  testthat::expect_error(
    whep::build_n_pathway_exceedance(bal, bad_prov),
    "Critical-load provenance"
  )
  bad_col <- loads
  bad_col$crit_nh3_emission <- dplyr::select(
    bad_col$crit_nh3_emission,
    -"value"
  )
  testthat::expect_error(
    whep::build_n_pathway_exceedance(bal, bad_col),
    "value"
  )

  # Missing/NA/NaN critical values on positive-area cells abort in every layer.
  na_air <- loads
  na_air$crit_nh3_emission$value[1L] <- NA_real_
  testthat::expect_error(
    whep::build_n_pathway_exceedance(bal, na_air),
    "Critical-layer coverage is incomplete"
  )
  nan_gw <- loads
  nan_gw$crit_leaching_gw$value[1L] <- NaN
  testthat::expect_error(
    whep::build_n_pathway_exceedance(bal, nan_gw),
    "Critical-layer coverage is incomplete"
  )

  # Duplicate cells in critical loads and duplicate keys / missing cols in manure abort.
  dup_loads <- loads
  dup_loads$crit_nh3_emission <- dplyr::bind_rows(
    dup_loads$crit_nh3_emission,
    dup_loads$crit_nh3_emission[1L, ]
  )
  testthat::expect_error(
    whep::build_n_pathway_exceedance(bal, dup_loads),
    class = "dplyr_error_join_relationship_many_to_one"
  )

  dup_manure <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~manure_mgmt_nh3_n_t,
    0.25, 0.25, 1L,         2511L,          2010L, 1.0,
    0.25, 0.25, 1L,         2511L,          2010L, 2.0
  )
  testthat::expect_error(
    whep::build_n_pathway_exceedance(
      bal,
      loads,
      nh3_source = "total_agricultural",
      data = list(manure_mgmt_nh3_n_t = dup_manure)
    ),
    class = "dplyr_error_join_relationship_many_to_one"
  )

  bad_manure <- dplyr::select(dup_manure[1L, ], -"manure_mgmt_nh3_n_t")
  testthat::expect_error(
    whep::build_n_pathway_exceedance(
      bal,
      loads,
      nh3_source = "total_agricultural",
      data = list(manure_mgmt_nh3_n_t = bad_manure)
    ),
    "manure_mgmt_nh3_n_t"
  )
})

testthat::test_that("polity aggregation aligns multi-method stamps across shuffled groups", {
  bal <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t, ~method_nh3, ~method_leaching,
    0.25, 0.25, "ESP-1800-2025", 2513L,          2015L, 50,       1.0,      1.0,      "z_nh3",     NA_character_,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      2.0,      3.0,      "b_nh3",     "l_2",
    0.25, 0.75, "ESP-1800-2025", 2513L,          2015L, 50,       1.5,      2.0,      "a_nh3",     NA_character_,
    0.75, 0.75, "ARM-1991-2025", 2511L,          2010L, 100,      1.0,      2.0,      "b_nh3",     "l_1"
  )
  loads <- .npb_loads_fixture()
  out <- whep::build_n_pathway_exceedance(bal, loads, resolution = "polity")
  esp <- out[out$polity_code == "ESP-1800-2025", ]
  arm <- out[out$polity_code == "ARM-1991-2025", ]
  testthat::expect_identical(esp$method_nh3, "a_nh3|z_nh3")
  testthat::expect_identical(esp$method_leaching, "")
  testthat::expect_identical(arm$method_nh3, "b_nh3")
  testthat::expect_identical(arm$method_leaching, "l_1|l_2")
  testthat::expect_equal(esp$actual_air_n_t, 2.5, tolerance = 1e-12)
  testthat::expect_equal(arm$actual_air_n_t, 3.0, tolerance = 1e-12)
})

testthat::test_that("pathway exceedance accepts native polity_code data.table balance and manure", {
  loads <- .npb_loads_fixture()
  bal_tbl <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~water_regime, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          "rainfed",     2010L, 60,       2.4,      1.2,
    0.25, 0.25, "ARM-1991-2025", 2511L,          "irrigated",   2010L, 40,       1.6,      0.8,
    0.75, 0.25, "ARM-1991-2025", 2511L,          "rainfed",     2010L, 200,      2.0,      8.0
  )
  man_tbl <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~manure_mgmt_nh3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 1.5,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 0.5
  )
  bal_dt <- data.table::as.data.table(bal_tbl)
  man_dt <- data.table::as.data.table(man_tbl)
  bal_snap <- data.table::copy(bal_dt)
  man_snap <- data.table::copy(man_dt)

  for (res_mode in c("grid", "polity", "country")) {
    out_dt <- whep::build_n_pathway_exceedance(
      bal_dt,
      loads,
      nh3_source = "total_agricultural",
      resolution = res_mode,
      data = list(manure_mgmt_nh3_n_t = man_dt)
    )
    out_ref <- whep::build_n_pathway_exceedance(
      bal_tbl,
      loads,
      nh3_source = "total_agricultural",
      resolution = res_mode,
      data = list(manure_mgmt_nh3_n_t = man_tbl)
    )
    testthat::expect_identical(out_dt, out_ref)
    testthat::expect_null(attr(out_dt, ".internal.selfref"))
  }
  testthat::expect_identical(bal_dt, bal_snap)
  testthat::expect_identical(man_dt, man_snap)
})

testthat::test_that("pathway exceedance carries restricted provenance across resolutions and inputs", {
  loads <- .npb_loads_fixture()
  bal_tbl <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      4.0,      2.0,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, 200,      2.0,      8.0
  )
  man_tbl <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~manure_mgmt_nh3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 1.5
  )
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  bal_area <- .npb_balance_fixture()
  for (res_mode in c("grid", "polity", "country")) {
    out_b <- whep::build_n_pathway_exceedance(
      mark_res(bal_tbl),
      loads,
      resolution = res_mode
    )
    testthat::expect_identical(whep::whep_data_access(out_b), "restricted")

    out_a <- whep::build_n_pathway_exceedance(
      mark_res(bal_area),
      loads,
      resolution = res_mode
    )
    testthat::expect_identical(whep::whep_data_access(out_a), "restricted")

    loads_r <- loads
    loads_r$crit_load_sw <- mark_res(loads_r$crit_load_sw)
    out_l <- whep::build_n_pathway_exceedance(
      bal_tbl,
      loads_r,
      resolution = res_mode
    )
    testthat::expect_identical(whep::whep_data_access(out_l), "restricted")

    out_m <- whep::build_n_pathway_exceedance(
      bal_tbl,
      loads,
      nh3_source = "total_agricultural",
      resolution = res_mode,
      data = list(manure_mgmt_nh3_n_t = mark_res(man_tbl))
    )
    testthat::expect_identical(whep::whep_data_access(out_m), "restricted")
  }
  out_e0 <- whep::build_n_pathway_exceedance(
    mark_res(bal_tbl[0L, ]),
    loads,
    resolution = "polity"
  )
  testthat::expect_identical(whep::whep_data_access(out_e0), "restricted")
})

testthat::test_that("pathway exceedance handles Inf losses and Inf area_ha without NaN", {
  loads <- .npb_loads_fixture()
  bal_air <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 100,      Inf,      2.0,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2010L, Inf,      2.0,      8.0,
    0.25, 0.75, "ESP-1800-2025", 2513L,          2015L, 50,       -Inf,     1.0
  )
  testthat::expect_warning(
    out_air <- whep::build_n_pathway_exceedance(
      bal_air,
      loads,
      resolution = "grid"
    ),
    class = "whep_out_of_bounds_warning"
  )
  num_cols <- vapply(out_air, is.numeric, logical(1L))
  for (col in names(out_air)[num_cols]) {
    testthat::expect_false(any(is.nan(out_air[[col]])))
  }

  r1 <- out_air[1L, ]
  testthat::expect_identical(r1$exceed_share_air, 1)
  testthat::expect_identical(r1$exceedance_air_kgn_ha, Inf)
  testthat::expect_equal(r1$within_air_kgn_ha, 25, tolerance = 1e-12)
  testthat::expect_identical(r1$exceedance_air_n_t, Inf)
  testthat::expect_equal(r1$within_air_n_t, 2.5, tolerance = 1e-12)
  testthat::expect_identical(r1$actual_air_n_t, Inf)
  testthat::expect_identical(r1$binding_boundary, "air")

  r2 <- out_air[2L, ]
  testthat::expect_true(is.na(r2$actual_air_kgn_ha))
  testthat::expect_true(is.na(r2$exceed_share_air))
  testthat::expect_true(is.na(r2$exceedance_air_n_t))
  testthat::expect_true(is.na(r2$within_air_n_t))
  testthat::expect_true(is.na(r2$actual_air_n_t))
  testthat::expect_true(is.na(r2$actual_water_n_t))
  testthat::expect_true(is.na(r2$binding_boundary))

  r3 <- out_air[3L, ]
  testthat::expect_identical(r3$exceed_share_air, 0)
  testthat::expect_identical(r3$exceedance_air_n_t, 0)
  testthat::expect_identical(r3$within_air_n_t, -Inf)

  bal_w <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~nh3_n_t, ~no3_n_t,
    0.25, 0.75, "ESP-1800-2025", 2513L,          2015L, 50,       1.0,      Inf
  )
  testthat::expect_warning(
    out_w <- whep::build_n_pathway_exceedance(
      bal_w,
      loads,
      resolution = "grid"
    ),
    class = "whep_out_of_bounds_warning"
  )
  testthat::expect_identical(out_w$exceed_share_water, 1)
  testthat::expect_identical(out_w$exceedance_water_n_t, Inf)
  testthat::expect_equal(
    out_w$within_water_n_t,
    out_w$critical_water_kgn_ha * 50 / 1000,
    tolerance = 1e-12
  )
  testthat::expect_identical(out_w$binding_boundary, "water")
})
