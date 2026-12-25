# Tests for opt-in carbon-mass humified_fraction weighting (#2002) and
# diagnose_humified_weighting().

.hw_make_fixture <- function() {
  # Three cells across 1989-1991:
  # 1) (10.25, 51.25): F78-1949-1990 + F77-1949-1990 -> DEU-1990-2025 (merge)
  #    with strongly differing c_input_mgc_ha_yr and humified_fraction (Cov > 0
  #    on rainfed cropland, Cov < 0 on irrigated cropland, Cov == 0 on natural,
  #    and ungrouped NA group_area_ha on grassland).
  # 2) (11.25, 51.25): F78-1949-1990 + F77-1949-1990 -> DEU-1990-2025 where
  #    one fragment has zero C input and the other has positive C input, plus
  #    an all-zero-C class (grassland in 1989).
  # 3) (-3.75, 40.25): ESP-1800-2025 stable single-polity cell (Stage 1 match,
  #    must be bit-identical under "area" and "c_mass").
  years <- 1989L:1991L
  crop_rf <- "cropland_rainfed_herbaceous"
  crop_ir <- "cropland_irrigated_herbaceous"

  lu <- dplyr::bind_rows(lapply(years, function(yr) {
    tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~area_ha,
      10.25, 51.25, "DEU-1990-2025", yr,    "cropland",  1000,
      10.25, 51.25, "DEU-1990-2025", yr,    "grassland",  600,
      10.25, 51.25, "DEU-1990-2025", yr,    "natural",    400,
      11.25, 51.25, "DEU-1990-2025", yr,    "cropland",   800,
      11.25, 51.25, "DEU-1990-2025", yr,    "grassland",  500,
      -3.75, 40.25, "ESP-1800-2025", yr,    "cropland",   700,
      -3.75, 40.25, "ESP-1800-2025", yr,    "grassland",  300
    )
  }))

  ci <- dplyr::bind_rows(lapply(years, function(yr) {
    if (yr <= 1990L) {
      deu_rows <- tibble::tribble(
        ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha, ~input_cn,
        # Cell 1: positive cov(h, c) on crop_rf, negative cov(h, c) on crop_ir
        10.25, 51.25, "F78-1949-1990", yr,    crop_rf,    1.0,                0.10,               600,            40,
        10.25, 51.25, "F77-1949-1990", yr,    crop_rf,    5.0,                0.35,               400,            30,
        10.25, 51.25, "F78-1949-1990", yr,    crop_ir,    6.0,                0.12,               250,            35,
        10.25, 51.25, "F77-1949-1990", yr,    crop_ir,    1.5,                0.36,               250,            25,
        # Cell 1 grassland: NA group_area_ha (equal pool weight w = 1)
        10.25, 51.25, "F78-1949-1990", yr,    "grassland", 2.0,               0.14,               NA_real_,       NA_real_,
        10.25, 51.25, "F77-1949-1990", yr,    "grassland", 6.0,               0.26,               NA_real_,       NA_real_,
        # Cell 1 natural: identical humified_fraction -> Cov(h, c) == 0
        10.25, 51.25, "F78-1949-1990", yr,    "natural",   3.0,               0.28,               NA_real_,       NA_real_,
        10.25, 51.25, "F77-1949-1990", yr,    "natural",   5.5,               0.28,               NA_real_,       NA_real_,
        # Cell 2: one zero-C fragment + one positive-C fragment on crop_rf
        11.25, 51.25, "F78-1949-1990", yr,    crop_rf,    0.0,                0.40,               300,            NA_real_,
        11.25, 51.25, "F77-1949-1990", yr,    crop_rf,    4.0,                0.15,               500,            35,
        # Cell 2 grassland: all zero C input in 1989, positive equal C in 1990
        11.25, 51.25, "F78-1949-1990", yr,    "grassland", if (yr == 1989L) 0.0 else 2.5, 0.12, NA_real_, NA_real_,
        11.25, 51.25, "F77-1949-1990", yr,    "grassland", if (yr == 1989L) 0.0 else 2.5, 0.30, NA_real_, NA_real_
      )
    } else {
      deu_rows <- tibble::tribble(
        ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha, ~input_cn,
        10.25, 51.25, "DEU-1990-2025", yr,    crop_rf,     2.6,                0.22,               1000,           35,
        10.25, 51.25, "DEU-1990-2025", yr,    crop_ir,     3.75,               0.20,                500,           30,
        10.25, 51.25, "DEU-1990-2025", yr,    "grassland", 4.0,                0.20,               NA_real_,       NA_real_,
        10.25, 51.25, "DEU-1990-2025", yr,    "natural",   4.25,               0.28,               NA_real_,       NA_real_,
        11.25, 51.25, "DEU-1990-2025", yr,    crop_rf,     2.5,                0.15,                800,           35,
        11.25, 51.25, "DEU-1990-2025", yr,    "grassland", 2.5,                0.21,               NA_real_,       NA_real_
      )
    }
    esp_rows <- tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha, ~input_cn,
      -3.75, 40.25, "ESP-1800-2025", yr,    crop_rf,     2.2,                0.18,                700,           38,
      -3.75, 40.25, "ESP-1800-2025", yr,    "grassland", 1.8,                0.16,               NA_real_,       NA_real_
    )
    dplyr::bind_rows(deu_rows, esp_rows)
  }))

  climate <- lu |>
    dplyr::distinct(.data$lon, .data$lat, .data$polity_code, .data$year) |>
    dplyr::mutate(
      climate_modifier = 0.85,
      clay_pct = 22.0
    )

  clay <- climate |>
    dplyr::distinct(.data$lon, .data$lat, .data$clay_pct)

  list(land_use = lu, c_inputs = ci, climate = climate, clay = clay)
}

testthat::test_that("humified_weighting = 'c_mass' strictly conserves humified C while 'area' leaks when cov(h, c) != 0", {
  fix <- .hw_make_fixture()

  al_default <- whep:::.cb_align_c_inputs_to_march(fix$c_inputs, fix$land_use)
  al_area <- whep:::.cb_align_c_inputs_to_march(
    fix$c_inputs,
    fix$land_use,
    humified_weighting = "area"
  )
  al_cmass <- whep:::.cb_align_c_inputs_to_march(
    fix$c_inputs,
    fix$land_use,
    humified_weighting = "c_mass"
  )

  # Default matches explicit "area" bit-for-bit (Policy 18)
  testthat::expect_identical(al_default$c_inputs, al_area$c_inputs)
  testthat::expect_identical(al_default$rekey_map, al_area$rekey_map)

  # Rekey maps and c_input_mgc_ha_yr are identical under both methods
  testthat::expect_identical(al_cmass$rekey_map, al_area$rekey_map)
  testthat::expect_equal(
    al_cmass$c_inputs$c_input_mgc_ha_yr,
    al_area$c_inputs$c_input_mgc_ha_yr,
    tolerance = 0
  )

  # Exact hand-calculated verification on Cell 1 crop_rf in 1989:
  # weights 600 and 400, inputs 1.0 and 5.0, humified fractions 0.10 and 0.35.
  # Total C mass is 2600 (mean 2.6) and true humified C is 760.
  # Area weighting gives 0.20 (520 humified C, leaking 240); C-mass gives 19/65.
  rf_area <- al_area$c_inputs |>
    dplyr::filter(
      .data$lon == 10.25,
      .data$year == 1989L,
      .data$land_use == "cropland_rainfed_herbaceous"
    )
  rf_cmass <- al_cmass$c_inputs |>
    dplyr::filter(
      .data$lon == 10.25,
      .data$year == 1989L,
      .data$land_use == "cropland_rainfed_herbaceous"
    )
  testthat::expect_equal(rf_area$c_input_mgc_ha_yr, 2.6, tolerance = 1e-14)
  testthat::expect_equal(rf_area$humified_fraction, 0.20, tolerance = 1e-14)
  testthat::expect_equal(
    rf_cmass$humified_fraction,
    760 / 2600,
    tolerance = 1e-14
  )

  # Cell 1 crop_ir: weights 250 and 250, inputs 6.0 and 1.5, fractions 0.12 and
  # 0.36. Total C mass is 1875 and true humified C is 315 (c_mass 0.168 vs
  # area 0.24, which over-creates 135 Mg C/yr because covariance is negative).
  ir_area <- al_area$c_inputs |>
    dplyr::filter(
      .data$lon == 10.25,
      .data$year == 1989L,
      .data$land_use == "cropland_irrigated_herbaceous"
    )
  ir_cmass <- al_cmass$c_inputs |>
    dplyr::filter(
      .data$lon == 10.25,
      .data$year == 1989L,
      .data$land_use == "cropland_irrigated_herbaceous"
    )
  testthat::expect_equal(ir_area$humified_fraction, 0.24, tolerance = 1e-14)
  testthat::expect_equal(
    ir_cmass$humified_fraction,
    315 / 1875,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    ir_cmass$humified_fraction * ir_cmass$c_input_mgc_ha_yr * 500,
    315,
    tolerance = 1e-12
  )

  # Cell 2 crop_rf: one zero-C fragment (300 ha, fraction 0.40) and one
  # positive-C fragment (500 ha, input 4.0, fraction 0.15). True humified C is
  # 300 on 2000 C mass, so c_mass gives 0.15 while area gives 195 / 800.
  c2_area <- al_area$c_inputs |>
    dplyr::filter(
      .data$lon == 11.25,
      .data$year == 1989L,
      .data$land_use == "cropland_rainfed_herbaceous"
    )
  c2_cmass <- al_cmass$c_inputs |>
    dplyr::filter(
      .data$lon == 11.25,
      .data$year == 1989L,
      .data$land_use == "cropland_rainfed_herbaceous"
    )
  testthat::expect_equal(
    c2_area$humified_fraction,
    195 / 800,
    tolerance = 1e-14
  )
  testthat::expect_equal(c2_cmass$humified_fraction, 0.15, tolerance = 1e-14)
  testthat::expect_equal(
    c2_cmass$humified_fraction * c2_cmass$c_input_mgc_ha_yr * 800,
    300,
    tolerance = 1e-12
  )

  # Zero-covariance groups match identically: Cell 1 natural (constant h) &
  # Cell 2 grassland 1990 (constant c) & ESP (Stage 1 match)
  nat_area <- al_area$c_inputs |>
    dplyr::filter(
      .data$lon == 10.25,
      .data$year == 1989L,
      .data$land_use == "natural"
    )
  nat_cmass <- al_cmass$c_inputs |>
    dplyr::filter(
      .data$lon == 10.25,
      .data$year == 1989L,
      .data$land_use == "natural"
    )
  testthat::expect_equal(
    nat_cmass$humified_fraction,
    nat_area$humified_fraction,
    tolerance = 1e-14
  )

  esp_area <- dplyr::filter(al_area$c_inputs, .data$lon == -3.75)
  esp_cmass <- dplyr::filter(al_cmass$c_inputs, .data$lon == -3.75)
  testthat::expect_identical(esp_cmass, esp_area)
})

testthat::test_that("zero-C-input and NA edge cases under 'c_mass' avoid NaN and fall back to area-weighted mean", {
  lu <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~area_ha,
    10.25, 51.25, "DEU-1990-2025", 1989L, "cropland",  400,
    11.25, 51.25, "DEU-1990-2025", 1989L, "cropland",  400,
    12.25, 51.25, "DEU-1990-2025", 1989L, "cropland",  400,
    13.25, 51.25, "DEU-1990-2025", 1989L, "cropland",  400
  )
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    # Case 1: all zero C, unequal weights -> area-weighted mean (0.10*100 + 0.30*300)/400 = 0.25
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland",  0.0,                0.10,               100,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland",  0.0,                0.30,               300,
    # Case 2: all zero C, all NA humified_fraction -> 0 (not NaN!)
    11.25, 51.25, "F78-1949-1990", 1989L, "cropland",  0.0,                NA_real_,           100,
    11.25, 51.25, "F77-1949-1990", 1989L, "cropland",  0.0,                NA_real_,           300,
    # Case 3: positive C, one NA humified_fraction -> conserves sum(h*c*w, na.rm=TRUE)
    12.25, 51.25, "F78-1949-1990", 1989L, "cropland",  2.0,                NA_real_,           100,
    12.25, 51.25, "F77-1949-1990", 1989L, "cropland",  4.0,                0.25,               100,
    # Case 4: single-row pool group with zero C and NA humified_fraction -> 0 under c_mass
    13.25, 51.25, "F78-1949-1990", 1989L, "cropland",  0.0,                NA_real_,           400
  )

  res_cm <- whep:::.cb_align_c_inputs_to_march(
    ci,
    lu,
    humified_weighting = "c_mass"
  )$c_inputs
  testthat::expect_false(any(is.nan(res_cm$humified_fraction)))
  testthat::expect_true(all(is.finite(res_cm$humified_fraction)))

  c1 <- dplyr::filter(res_cm, .data$lon == 10.25)
  testthat::expect_equal(c1$c_input_mgc_ha_yr, 0, tolerance = 1e-14)
  testthat::expect_equal(c1$humified_fraction, 0.25, tolerance = 1e-14)

  c2 <- dplyr::filter(res_cm, .data$lon == 11.25)
  testthat::expect_equal(c2$humified_fraction, 0, tolerance = 1e-14)

  # Case 3: H_true = 0 + 0.25 * 4 * 100 = 100; C_mass = 200 + 400 = 600 -> h = 1/6
  c3 <- dplyr::filter(res_cm, .data$lon == 12.25)
  testthat::expect_equal(c3$humified_fraction, 100 / 600, tolerance = 1e-14)
  testthat::expect_equal(
    c3$humified_fraction * c3$c_input_mgc_ha_yr * 200,
    100,
    tolerance = 1e-12
  )

  c4 <- dplyr::filter(res_cm, .data$lon == 13.25)
  testthat::expect_equal(c4$humified_fraction, 0, tolerance = 1e-14)
})

testthat::test_that("build_carbon_balance threads humified_weighting, holds default 'area', and stamps method column", {
  fix <- .hw_make_fixture()
  d <- list(
    land_use = fix$land_use,
    c_inputs = fix$c_inputs,
    climate = fix$climate,
    clay = fix$clay
  )

  out_def <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    data = d,
    block_years = Inf
  )))
  out_area <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    data = d,
    humified_weighting = "area",
    block_years = Inf
  )))
  out_cmass <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    data = d,
    humified_weighting = "c_mass",
    block_years = Inf
  )))
  out_cmass_blk <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    data = d,
    humified_weighting = "c_mass",
    block_years = 2L
  )))

  # Default equals explicit "area" bit-for-bit
  testthat::expect_identical(out_def, out_area)
  # Blocked run equals single-pass run under "c_mass"
  testthat::expect_identical(out_cmass_blk, out_cmass)

  # Provenance column reaches both grid and polity resolutions
  testthat::expect_true("method_humified_weighting" %in% names(out_area))
  testthat::expect_setequal(out_area$method_humified_weighting, "area")
  testthat::expect_setequal(out_cmass$method_humified_weighting, "c_mass")

  pol_cmass <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    resolution = "polity",
    data = d,
    humified_weighting = "c_mass",
    block_years = Inf
  )))
  testthat::expect_true("method_humified_weighting" %in% names(pol_cmass))
  testthat::expect_setequal(pol_cmass$method_humified_weighting, "c_mass")

  # Stable ESP cell is bit-for-bit identical between "area" and "c_mass"
  esp_a <- dplyr::filter(out_area, .data$lon == -3.75) |>
    dplyr::select(-"method_humified_weighting")
  esp_c <- dplyr::filter(out_cmass, .data$lon == -3.75) |>
    dplyr::select(-"method_humified_weighting")
  testthat::expect_identical(esp_c, esp_a)

  # Positive-covariance crop_rf on Cell 1 gets higher equilibrium & marched SOC
  rf_a <- dplyr::filter(
    out_area,
    .data$lon == 10.25,
    .data$year == 1989L,
    .data$land_use == "cropland_rainfed_herbaceous"
  )
  rf_c <- dplyr::filter(
    out_cmass,
    .data$lon == 10.25,
    .data$year == 1989L,
    .data$land_use == "cropland_rainfed_herbaceous"
  )
  testthat::expect_gt(mean(rf_c$stock_mgc_ha), mean(rf_a$stock_mgc_ha))

  # Negative-covariance crop_ir on Cell 1 gets lower equilibrium & marched SOC
  ir_a <- dplyr::filter(
    out_area,
    .data$lon == 10.25,
    .data$year == 1989L,
    .data$land_use == "cropland_irrigated_herbaceous"
  )
  ir_c <- dplyr::filter(
    out_cmass,
    .data$lon == 10.25,
    .data$year == 1989L,
    .data$land_use == "cropland_irrigated_herbaceous"
  )
  testthat::expect_lt(mean(ir_c$stock_mgc_ha), mean(ir_a$stock_mgc_ha))
})

testthat::test_that("invalid humified_weighting aborts via rlang::arg_match()", {
  fix <- .hw_make_fixture()
  testthat::expect_error(
    whep::build_carbon_balance(humified_weighting = "mass", example = TRUE),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.cb_align_c_inputs_to_march(
      fix$c_inputs,
      fix$land_use,
      humified_weighting = "bogus"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.cb_align_pool_stage(
      fix$c_inputs,
      fix$land_use,
      names(fix$c_inputs),
      humified_weighting = "bogus"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("diagnose_humified_weighting satisfies schema, covariance, and conservation invariants", {
  testthat::skip_if_not_installed("pointblank")
  fix <- .hw_make_fixture()

  diag <- whep::diagnose_humified_weighting(
    c_inputs = fix$c_inputs,
    cell_polity_march = fix$land_use
  )

  testthat::expect_type(diag, "list")
  testthat::expect_named(
    diag,
    c("summary", "by_land_use", "cells", "soc_comparison")
  )
  testthat::expect_null(diag$soc_comparison)

  # Pointblank schema and value checks on cells and summary
  pointblank::expect_col_exists(
    diag$cells,
    c(
      "lon",
      "lat",
      "year",
      "class_key",
      "land_use",
      "n_input_rows",
      "n_input_polities",
      "input_polities",
      "march_polities",
      "weight_sum",
      "target_area_ha",
      "c_input_mgc_ha_yr",
      "humified_frac_area",
      "humified_frac_cmass",
      "humified_frac_diff",
      "humified_c_true_w",
      "humified_c_area_w",
      "humified_c_cmass_w",
      "discrepancy_area_w",
      "discrepancy_cmass_w",
      "humified_c_area_mgc_ha_yr",
      "humified_c_cmass_mgc_ha_yr",
      "humified_c_diff_mgc_ha_yr",
      "humified_c_diff_mgc_yr",
      "humified_c_diff_tgc_yr",
      "affected"
    )
  )
  pointblank::expect_col_vals_not_null(
    diag$cells,
    c(
      "humified_frac_area",
      "humified_frac_cmass",
      "discrepancy_area_w",
      "discrepancy_cmass_w",
      "humified_c_diff_mgc_ha_yr",
      "humified_c_diff_tgc_yr"
    )
  )

  # Exact conservation invariant under c_mass across EVERY multi-row group
  testthat::expect_lte(max(abs(diag$cells$discrepancy_cmass_w)), 1e-12)
  testthat::expect_lte(diag$summary$max_abs_discrepancy_cmass_w, 1e-12)

  # Exact conservation discrepancy identity between true and area-pooled mass.
  testthat::expect_equal(
    diag$cells$discrepancy_area_w,
    diag$cells$humified_c_true_w - diag$cells$humified_c_area_w,
    tolerance = 1e-12
  )
  # Per-hectare shift identity: humified_c_diff_mgc_ha_yr == (h_cm - h_a) * c_agg
  testthat::expect_equal(
    diag$cells$humified_c_diff_mgc_ha_yr,
    diag$cells$humified_frac_diff * diag$cells$c_input_mgc_ha_yr,
    tolerance = 1e-12
  )
  # Tg C / yr mass shift identity: diff_mgc_ha_yr * target_area_ha / 1e6
  testthat::expect_equal(
    diag$cells$humified_c_diff_tgc_yr,
    diag$cells$humified_c_diff_mgc_ha_yr * diag$cells$target_area_ha / 1e6,
    tolerance = 1e-12
  )

  # Affected counts: 12 multi-row groups across 2 cells in 1989-1990
  # Unaffected: Cell 1 natural (2 yrs, constant h) + Cell 2 grassland 1990 (constant c)
  # Affected: Cell 1 crop_rf (2), crop_ir (2), grassland (2); Cell 2 crop_rf (2),
  # plus Cell 2 grassland 1989 (c == 0 -> h_area == h_cmass == 0.21 with equal weights -> unaffected!)
  testthat::expect_identical(diag$summary$n_total_input_cells, 3L)
  testthat::expect_identical(diag$summary$n_multi_row_cells, 2L)
  testthat::expect_identical(diag$summary$n_multi_row_groups, 12L)
  testthat::expect_identical(diag$summary$n_affected_cells, 2L)
  testthat::expect_identical(diag$summary$n_affected_groups, 8L)
  testthat::expect_identical(diag$summary$n_affected_cell_years, 4L)

  # Exact numeric check on Cell 1 crop_rf 1989:
  # target_area_ha for crop_rf on Cell 1 = 1000 * (1000 / 1500) = 2000/3 ha
  rf_row <- diag$cells |>
    dplyr::filter(
      .data$lon == 10.25,
      .data$year == 1989L,
      .data$land_use == "cropland_rainfed_herbaceous"
    )
  testthat::expect_equal(rf_row$discrepancy_area_w, 240, tolerance = 1e-12)
  testthat::expect_equal(
    rf_row$humified_c_diff_mgc_ha_yr,
    0.24,
    tolerance = 1e-12
  )
  testthat::expect_equal(rf_row$target_area_ha, 2000 / 3, tolerance = 1e-12)
  testthat::expect_equal(
    rf_row$humified_c_diff_tgc_yr,
    0.24 * (2000 / 3) / 1e6,
    tolerance = 1e-12
  )

  # Summary totals match by_land_use sums
  testthat::expect_equal(
    sum(diag$by_land_use$net_hc_diff_tgc_yr),
    diag$summary$net_hc_diff_tgc_yr,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    sum(diag$by_land_use$abs_hc_diff_tgc_yr),
    diag$summary$abs_hc_diff_tgc_yr,
    tolerance = 1e-14
  )
})

testthat::test_that("diagnose_humified_weighting accepts static march grid and optional SOC march", {
  fix <- .hw_make_fixture()

  # Static march grid (lon, lat, polity_code, land_area_ha) without year/land_use
  static_march <- fix$land_use |>
    dplyr::summarise(
      land_area_ha = sum(.data$area_ha),
      .by = c("lon", "lat", "polity_code", "year")
    ) |>
    dplyr::filter(.data$year == 1989L) |>
    dplyr::select("lon", "lat", "polity_code", "land_area_ha")

  diag_static <- whep::diagnose_humified_weighting(
    c_inputs = fix$c_inputs,
    cell_polity_march = static_march
  )
  testthat::expect_identical(diag_static$summary$n_multi_row_groups, 12L)
  testthat::expect_lte(diag_static$summary$max_abs_discrepancy_cmass_w, 1e-12)
  testthat::expect_gt(diag_static$summary$max_abs_hf_diff, 0.08)

  # With optional model + climate -> compares full build_carbon_balance() march
  diag_soc <- suppressWarnings(suppressMessages(
    whep::diagnose_humified_weighting(
      c_inputs = fix$c_inputs,
      cell_polity_march = fix$land_use,
      model = "hsoc",
      climate = fix$climate
    )
  ))
  testthat::expect_type(diag_soc$soc_comparison, "list")
  testthat::expect_named(diag_soc$soc_comparison, c("model", "summary", "rows"))
  testthat::expect_identical(diag_soc$soc_comparison$model, "hsoc")
  testthat::expect_gt(diag_soc$soc_comparison$summary$n_affected_rows, 0L)
  testthat::expect_gt(
    diag_soc$soc_comparison$summary$max_abs_stock_diff_mgc_ha,
    0
  )

  # Verify soc_comparison rows match direct build_carbon_balance() delta
  direct_a <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    data = list(
      land_use = fix$land_use,
      c_inputs = fix$c_inputs,
      climate = fix$climate
    ),
    humified_weighting = "area",
    block_years = Inf
  )))
  direct_c <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    data = list(
      land_use = fix$land_use,
      c_inputs = fix$c_inputs,
      climate = fix$climate
    ),
    humified_weighting = "c_mass",
    block_years = Inf
  )))
  testthat::expect_equal(
    max(abs(direct_c$stock_mgc_ha - direct_a$stock_mgc_ha)),
    diag_soc$soc_comparison$summary$max_abs_stock_diff_mgc_ha,
    tolerance = 1e-12
  )
})

testthat::test_that("diagnose_humified_weighting handles no-merge inputs and invalid args", {
  fix <- .hw_make_fixture()

  # All matched (ESP only) -> zero multi-row groups, clean zero summary
  esp_ci <- dplyr::filter(fix$c_inputs, .data$lon == -3.75)
  esp_lu <- dplyr::filter(fix$land_use, .data$lon == -3.75)
  diag_none <- whep::diagnose_humified_weighting(esp_ci, esp_lu)
  testthat::expect_identical(nrow(diag_none$cells), 0L)
  testthat::expect_identical(nrow(diag_none$by_land_use), 0L)
  testthat::expect_identical(diag_none$summary$n_multi_row_groups, 0L)
  testthat::expect_identical(diag_none$summary$n_affected_cells, 0L)
  testthat::expect_equal(diag_none$summary$max_abs_hf_diff, 0)

  # Error branches
  testthat::expect_error(
    whep::diagnose_humified_weighting("not_a_df", fix$land_use),
    class = "whep_chw_invalid_input"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(
      dplyr::select(fix$c_inputs, -"humified_fraction"),
      fix$land_use
    ),
    class = "whep_chw_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(
      fix$c_inputs,
      dplyr::select(fix$land_use, -"polity_code")
    ),
    class = "whep_chw_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(
      fix$c_inputs,
      fix$land_use,
      model = "not_a_model"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(
      fix$c_inputs,
      fix$land_use,
      model = "hsoc",
      climate = dplyr::select(fix$climate, -"clay_pct")
    ),
    class = "whep_chw_missing_clay"
  )
})

testthat::test_that("many-to-many border cell excludes Stage-1 matched area and satisfies Cov(h, c) identity", {
  # Cell (14.75, 50.75) in 1989:
  # - POL-1945-2025 matches Stage 1 (500 ha, untouched by pool stage)
  # - F51-1947-1993 (Czechoslovakia) + F77-1949-1990 (East Germany) pool onto
  #   CZE-1993-2025 (200 ha) + DEU-1990-2025 (300 ha) -> total pool target = 500 ha
  lu <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~area_ha,
    14.75, 50.75, "POL-1945-2025", 1989L, "grassland", 500,
    14.75, 50.75, "CZE-1993-2025", 1989L, "grassland", 200,
    14.75, 50.75, "DEU-1990-2025", 1989L, "grassland", 300
  )
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    14.75, 50.75, "POL-1945-2025", 1989L, "grassland", 3.0,                0.20,               NA_real_,
    14.75, 50.75, "F51-1947-1993", 1989L, "grassland", 1.5,                0.14,               NA_real_,
    14.75, 50.75, "F77-1949-1990", 1989L, "grassland", 4.5,                0.30,               NA_real_
  )

  diag <- whep::diagnose_humified_weighting(ci, lu)
  testthat::expect_identical(nrow(diag$cells), 1L)
  # Target area must be ONLY CZE + DEU = 500 ha, NOT including POL's 500 ha
  testthat::expect_equal(diag$cells$target_area_ha, 500, tolerance = 1e-12)
  testthat::expect_identical(
    diag$cells$march_polities,
    "CZE-1993-2025;DEU-1990-2025"
  )
  testthat::expect_identical(
    diag$cells$input_polities,
    "F51-1947-1993;F77-1949-1990"
  )
  # Exact weighted covariance identity for equal weights (1, 1):
  # mean input 3.0, mean fraction 0.22, mean product 0.78 -> covariance 0.12.
  cov_hc <- 0.12
  testthat::expect_equal(
    diag$cells$humified_c_diff_mgc_ha_yr,
    cov_hc,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    diag$cells$discrepancy_area_w,
    2 * cov_hc,
    tolerance = 1e-12
  )
  testthat::expect_lte(abs(diag$cells$discrepancy_cmass_w), 1e-12)
  testthat::expect_equal(
    diag$cells$humified_c_diff_tgc_yr,
    cov_hc * 500 / 1e6,
    tolerance = 1e-12
  )

  # Minimal march grid without area_ha or land_area_ha, and no group_area_ha
  minimal_march <- dplyr::distinct(lu, .data$lon, .data$lat, .data$polity_code)
  diag_min <- whep::diagnose_humified_weighting(ci, minimal_march)
  testthat::expect_identical(nrow(diag_min$cells), 1L)
  testthat::expect_true(is.na(diag_min$cells$target_area_ha))
  testthat::expect_true(is.na(diag_min$summary$net_hc_diff_tgc_yr))
  testthat::expect_equal(
    diag_min$cells$humified_c_diff_mgc_ha_yr,
    cov_hc,
    tolerance = 1e-12
  )

  # Empty 0-row inputs return empty diagnostic cleanly
  diag_empty <- whep::diagnose_humified_weighting(ci[0, ], lu)
  testthat::expect_identical(nrow(diag_empty$cells), 0L)
  testthat::expect_identical(diag_empty$summary$n_total_input_cells, 0L)
})

testthat::test_that("diagnose_humified_weighting collapses 4+ polities, preserves restricted provenance, and leaks no selfref", {
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "D-1900-2000",   1989L, "cropland", 1.0,                0.10,               100,
    10.25, 51.25, "B-1900-2000",   1989L, "cropland", 2.0,                0.20,               200,
    10.25, 51.25, "C-1900-2000",   1989L, "cropland", 3.0,                0.30,               300,
    10.25, 51.25, "A-1900-2000",   1989L, "cropland", 4.0,                0.40,               400
  )
  march <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    land_use = "cropland",
    area_ha = 1000
  )

  ci_r <- ci
  ci_r$data_access <- "restricted"
  ci_r <- whep::whep_carry_access(ci_r)
  ci_r$data_access <- NULL

  res <- whep::diagnose_humified_weighting(ci_r, march)
  testthat::expect_identical(res$cells$n_input_polities, 4L)
  testthat::expect_identical(
    res$cells$input_polities,
    "A-1900-2000;B-1900-2000;C-1900-2000;D-1900-2000"
  )
  testthat::expect_lte(abs(res$cells$discrepancy_cmass_w), 1e-12)
  testthat::expect_identical(whep::whep_data_access(res$summary), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(res$by_land_use),
    "restricted"
  )
  testthat::expect_identical(whep::whep_data_access(res$cells), "restricted")
  testthat::expect_null(attr(res$summary, ".internal.selfref"))
  testthat::expect_null(attr(res$by_land_use, ".internal.selfref"))
  testthat::expect_null(attr(res$cells, ".internal.selfref"))
})

testthat::test_that("diagnose_humified_weighting obeys covariance, scale, order, and NA/zero invariants", {
  # 1-polity duplicate-row pool (n_input_rows = 2, n_input_polities = 1),
  # 3-polity pool (exercises 3-code collapse branch), and unequal weights.
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland",  1.0,                0.10,               200,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland",  4.0,                0.30,               300,
    11.25, 51.25, "C-1900-2000",   1989L, "grassland", 1.5,                0.12,               100,
    11.25, 51.25, "A-1900-2000",   1989L, "grassland", 3.5,                0.24,               200,
    11.25, 51.25, "B-1900-2000",   1989L, "grassland", 5.5,                0.36,               300
  )
  march <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~area_ha,
    10.25, 51.25, "DEU-1990-2025", 1989L, "cropland",  500,
    11.25, 51.25, "DEU-1990-2025", 1989L, "grassland", 600
  )

  d_base <- whep::diagnose_humified_weighting(ci, march)
  testthat::expect_identical(nrow(d_base$cells), 2L)

  r_dup <- dplyr::filter(d_base$cells, .data$lon == 10.25)
  testthat::expect_identical(r_dup$n_input_rows, 2L)
  testthat::expect_identical(r_dup$n_input_polities, 1L)
  testthat::expect_identical(r_dup$input_polities, "F78-1949-1990")

  r_tri <- dplyr::filter(d_base$cells, .data$lon == 11.25)
  testthat::expect_identical(r_tri$n_input_rows, 3L)
  testthat::expect_identical(r_tri$n_input_polities, 3L)
  testthat::expect_identical(
    r_tri$input_polities,
    "A-1900-2000;B-1900-2000;C-1900-2000"
  )

  # Exact weighted covariance identity: discrepancy_area_w == sum(w * (h - h_bar) * (c - c_bar))
  w_tri <- c(100, 200, 300)
  c_tri <- c(1.5, 3.5, 5.5)
  h_tri <- c(0.12, 0.24, 0.36)
  c_bar <- sum(w_tri * c_tri) / sum(w_tri)
  h_bar <- sum(w_tri * h_tri) / sum(w_tri)
  cov_w <- sum(w_tri * (h_tri - h_bar) * (c_tri - c_bar))
  testthat::expect_equal(r_tri$discrepancy_area_w, cov_w, tolerance = 1e-12)
  testthat::expect_lte(max(abs(d_base$cells$discrepancy_cmass_w)), 1e-12)

  # Weight scale invariance: scaling group_area_ha by k preserves densities & Tg C shifts
  ci_scaled <- dplyr::mutate(ci, group_area_ha = .data$group_area_ha * 7.5)
  d_scaled <- whep::diagnose_humified_weighting(ci_scaled, march)
  testthat::expect_equal(
    d_scaled$cells$humified_frac_area,
    d_base$cells$humified_frac_area,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    d_scaled$cells$humified_frac_cmass,
    d_base$cells$humified_frac_cmass,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    d_scaled$cells$humified_c_diff_tgc_yr,
    d_base$cells$humified_c_diff_tgc_yr,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    d_scaled$cells$weight_sum,
    d_base$cells$weight_sum * 7.5,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_scaled$cells$discrepancy_area_w,
    d_base$cells$discrepancy_area_w * 7.5,
    tolerance = 1e-12
  )

  # Row-order invariance across reversed inputs
  d_rev <- whep::diagnose_humified_weighting(
    ci[rev(seq_len(nrow(ci))), ],
    march[rev(seq_len(nrow(march))), ]
  )
  testthat::expect_identical(d_rev$cells, d_base$cells)
  testthat::expect_identical(d_rev$by_land_use, d_base$by_land_use)
  testthat::expect_identical(d_rev$summary, d_base$summary)

  # All-zero group_area_ha falls back to equal weights (w = 1 per row)
  ci_zero_w <- dplyr::mutate(ci[seq_len(2L), ], group_area_ha = 0)
  d_zero_w <- whep::diagnose_humified_weighting(ci_zero_w, march[1L, ])
  testthat::expect_equal(d_zero_w$cells$weight_sum, 2, tolerance = 1e-14)
  testthat::expect_equal(
    d_zero_w$cells$c_input_mgc_ha_yr,
    2.5,
    tolerance = 1e-14
  )
  testthat::expect_lte(abs(d_zero_w$cells$discrepancy_cmass_w), 1e-12)

  # One-NA and all-NA c_input_mgc_ha_yr, plus zero-C with one-NA humified_fraction
  ci_na_c <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland",  NA_real_,           0.10,               600,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland",  5.0,                0.35,               400,
    11.25, 51.25, "F78-1949-1990", 1989L, "grassland", NA_real_,           0.10,               600,
    11.25, 51.25, "F77-1949-1990", 1989L, "grassland", NA_real_,           0.35,               400,
    12.25, 51.25, "F78-1949-1990", 1989L, "natural",   0.0,                NA_real_,           100,
    12.25, 51.25, "F77-1949-1990", 1989L, "natural",   0.0,                0.30,               300
  )
  march_na <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~area_ha,
    10.25, 51.25, "DEU-1990-2025", 1989L, "cropland",  1000,
    11.25, 51.25, "DEU-1990-2025", 1989L, "grassland", 1000,
    12.25, 51.25, "DEU-1990-2025", 1989L, "natural",   400
  )
  testthat::expect_no_warning(
    d_na <- whep::diagnose_humified_weighting(ci_na_c, march_na)
  )
  testthat::expect_identical(nrow(d_na$cells), 3L)
  testthat::expect_true(all(is.finite(d_na$cells$humified_frac_cmass)))
  testthat::expect_lte(max(abs(d_na$cells$discrepancy_cmass_w)), 1e-12)

  # Bit-for-bit parity with .cb_align_c_inputs_to_march() on zero-C + one-NA hf
  al_a <- whep:::.cb_align_c_inputs_to_march(
    ci_na_c[5:6, ],
    march_na[3L, ],
    humified_weighting = "area"
  )$c_inputs
  al_c <- whep:::.cb_align_c_inputs_to_march(
    ci_na_c[5:6, ],
    march_na[3L, ],
    humified_weighting = "c_mass"
  )$c_inputs
  nat_row <- dplyr::filter(d_na$cells, .data$land_use == "natural")
  testthat::expect_equal(
    nat_row$humified_frac_area,
    al_a$humified_fraction,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    nat_row$humified_frac_cmass,
    al_c$humified_fraction,
    tolerance = 1e-14
  )
})

testthat::test_that("diagnose_humified_weighting supports march grid variants, area_code, and 0-row march", {
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland", 1.0,                0.10,               600,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland", 5.0,                0.35,               400
  )
  full_march <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    land_use = "cropland",
    area_ha = 1000
  )
  d_full <- whep::diagnose_humified_weighting(ci, full_march)

  # Static land-use march (land_use + area_ha, no year)
  march_lu_only <- dplyr::select(full_march, -"year")
  d_lu <- whep::diagnose_humified_weighting(ci, march_lu_only)
  testthat::expect_equal(
    d_lu$cells$target_area_ha,
    d_full$cells$target_area_ha,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    d_lu$cells$humified_c_diff_tgc_yr,
    d_full$cells$humified_c_diff_tgc_yr,
    tolerance = 1e-14
  )

  # Yearly cell march (year + area_ha, no land_use)
  march_yr_only <- dplyr::select(full_march, -"land_use")
  d_yr <- whep::diagnose_humified_weighting(ci, march_yr_only)
  testthat::expect_equal(
    d_yr$cells$target_area_ha,
    1000,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    d_yr$cells$humified_c_diff_tgc_yr,
    d_full$cells$humified_c_diff_tgc_yr,
    tolerance = 1e-14
  )

  # c_inputs without group_area_ha column falls back to equal weights (w = 1)
  ci_no_ga <- dplyr::select(ci, -"group_area_ha")
  d_no_ga <- whep::diagnose_humified_weighting(ci_no_ga, full_march)
  testthat::expect_equal(d_no_ga$cells$weight_sum, 2, tolerance = 1e-14)
  testthat::expect_equal(d_no_ga$cells$target_area_ha, 1000, tolerance = 1e-14)
  testthat::expect_lte(abs(d_no_ga$cells$discrepancy_cmass_w), 1e-12)

  # c_inputs keyed on area_code resolves via .cb_to_polity_only()
  ci_ac <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, 68L,        1989L, "cropland", 1.0,                0.10,               600,
    10.25, 51.25, 203L,       1989L, "cropland", 5.0,                0.35,               400
  )
  d_ac <- whep::diagnose_humified_weighting(ci_ac, full_march)
  testthat::expect_identical(d_ac$cells$n_input_polities, 2L)
  testthat::expect_equal(
    d_ac$cells$humified_frac_diff,
    d_full$cells$humified_frac_diff,
    tolerance = 1e-14
  )

  # 0-row march returns clean empty cells/by_land_use and retains input cell count
  d_empty_m <- whep::diagnose_humified_weighting(ci, full_march[0L, ])
  testthat::expect_identical(nrow(d_empty_m$cells), 0L)
  testthat::expect_identical(nrow(d_empty_m$by_land_use), 0L)
  testthat::expect_identical(d_empty_m$summary$n_total_input_cells, 1L)
  testthat::expect_identical(d_empty_m$summary$n_multi_row_groups, 0L)

  # Single unmatched input row (no multi-row pool) yields 0 multi-row groups
  d_single <- whep::diagnose_humified_weighting(ci[1L, ], full_march)
  testthat::expect_identical(nrow(d_single$cells), 0L)
  testthat::expect_identical(d_single$summary$n_total_input_cells, 1L)

  # Unmatched cell coordinates absent from march yields 0 multi-row groups
  ci_miss <- dplyr::mutate(ci, lon = 99.25)
  d_miss <- whep::diagnose_humified_weighting(ci_miss, full_march)
  testthat::expect_identical(nrow(d_miss$cells), 0L)
  testthat::expect_identical(d_miss$summary$n_multi_row_groups, 0L)
})

testthat::test_that("diagnose_humified_weighting handles data.table immutability and restricted march", {
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland", 1.0,                0.10,               600,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland", 5.0,                0.35,               400
  )
  march <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    land_use = "cropland",
    area_ha = 1000
  )

  d_tbl <- whep::diagnose_humified_weighting(ci, march)
  dt_ci <- data.table::as.data.table(ci)
  dt_m <- data.table::as.data.table(march)
  snap_ci <- serialize(dt_ci, NULL)
  snap_m <- serialize(dt_m, NULL)

  d_dt <- whep::diagnose_humified_weighting(dt_ci, dt_m)
  testthat::expect_identical(serialize(dt_ci, NULL), snap_ci)
  testthat::expect_identical(serialize(dt_m, NULL), snap_m)
  testthat::expect_identical(d_dt$summary, d_tbl$summary)
  testthat::expect_identical(d_dt$by_land_use, d_tbl$by_land_use)
  testthat::expect_identical(d_dt$cells, d_tbl$cells)
  testthat::expect_null(attr(d_dt$summary, ".internal.selfref"))
  testthat::expect_null(attr(d_dt$by_land_use, ".internal.selfref"))
  testthat::expect_null(attr(d_dt$cells, ".internal.selfref"))

  # Restricted march propagates provenance on both non-empty and 0-row outputs
  march_r <- dplyr::mutate(march, data_access = "restricted")
  d_r <- whep::diagnose_humified_weighting(ci, march_r)
  testthat::expect_identical(whep::whep_data_access(d_r$summary), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(d_r$by_land_use),
    "restricted"
  )
  testthat::expect_identical(whep::whep_data_access(d_r$cells), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(d_r$summary),
    class = "whep_restricted_publish"
  )

  d_r_empty <- whep::diagnose_humified_weighting(ci[0L, ], march_r)
  testthat::expect_identical(
    whep::whep_data_access(d_r_empty$summary),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(d_r_empty$cells),
    "restricted"
  )
})

testthat::test_that("diagnose_humified_weighting validates climate/clay/march args and mocks build_carbon_balance", {
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland", 1.0,                0.10,               600,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland", 5.0,                0.35,               400
  )
  march <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    land_use = "cropland",
    area_ha = 1000
  )
  clim_no_clay <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    climate_modifier = 0.85
  )
  clay_tbl <- tibble::tibble(lon = 10.25, lat = 51.25, clay_pct = 22.0)

  testthat::expect_error(
    whep::diagnose_humified_weighting(ci, "not_a_df"),
    class = "whep_chw_invalid_input"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(ci, march, climate = "not_a_df"),
    class = "whep_chw_invalid_input"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(
      ci,
      march,
      climate = clim_no_clay,
      clay = "not_a_df"
    ),
    class = "whep_chw_invalid_input"
  )

  # Mock build_carbon_balance() to verify default model = "hsoc", clay forwarding,
  # and exact soc_comparison diff/summary arithmetic offline.
  calls <- new.env(parent = emptyenv())
  calls$log <- list()
  testthat::local_mocked_bindings(
    build_carbon_balance = function(
      model,
      data,
      humified_weighting,
      block_years
    ) {
      calls$log[[length(calls$log) + 1L]] <- list(
        model = model,
        hw = humified_weighting,
        block_years = block_years,
        has_clay = !is.null(data$clay)
      )
      shift <- if (identical(humified_weighting, "c_mass")) 2.5 else 0
      tibble::tribble(
        ~lon,  ~lat,  ~polity_code,    ~land_use,  ~year, ~area_ha, ~stock_mgc_ha, ~rate_mgc_ha, ~son_change_kgn_ha,
        10.25, 51.25, "DEU-1990-2025", "cropland", 1989L, 1000,     40 + shift,    0.2 + shift / 10, 10 + shift,
        10.25, 51.25, "DEU-1990-2025", "cropland", 1990L, 1000,     41 + 2 * shift, 0.3 + shift / 5,  12 + 2 * shift
      )
    },
    .package = "whep"
  )

  res <- whep::diagnose_humified_weighting(
    ci,
    march,
    model = NULL,
    climate = clim_no_clay,
    clay = clay_tbl
  )
  testthat::expect_identical(length(calls$log), 2L)
  testthat::expect_identical(calls$log[[1L]]$model, "hsoc")
  testthat::expect_identical(calls$log[[1L]]$hw, "area")
  testthat::expect_identical(calls$log[[2L]]$hw, "c_mass")
  testthat::expect_true(is.infinite(calls$log[[1L]]$block_years))
  testthat::expect_true(calls$log[[1L]]$has_clay)

  sc <- res$soc_comparison
  testthat::expect_identical(sc$model, "hsoc")
  testthat::expect_identical(sc$summary$n_rows, 2L)
  testthat::expect_identical(sc$summary$n_affected_rows, 2L)
  testthat::expect_identical(sc$summary$end_year, 1990L)
  testthat::expect_equal(sc$summary$max_abs_stock_diff_mgc_ha, 5.0)
  testthat::expect_equal(sc$summary$mean_abs_stock_diff_mgc_ha, 3.75)
  testthat::expect_equal(sc$summary$max_abs_rate_diff_mgc_ha, 0.5)
  testthat::expect_equal(sc$summary$max_abs_son_diff_kgn_ha, 5.0)
  testthat::expect_equal(
    sc$summary$end_year_net_stock_diff_tgc,
    5.0 * 1000 / 1e6,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    sc$summary$end_year_abs_stock_diff_tgc,
    5.0 * 1000 / 1e6,
    tolerance = 1e-14
  )
})

testthat::test_that("diagnose_humified_weighting guards all-NA humified_fraction and Inf C without warnings (C1)", {
  march <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    land_use = "cropland",
    area_ha = 1000
  )

  # Zero C + all-NA humified_fraction yields NA_real_ (not -Inf or NaN) quietly
  ci_zero_na <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland", 0,                  NA_real_,           600,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland", 0,                  NA_real_,           400
  )
  d_zna <- testthat::expect_no_warning(
    whep::diagnose_humified_weighting(ci_zero_na, march)
  )
  is_plain_na <- function(x) is.na(x) && !is.nan(x)
  testthat::expect_true(is_plain_na(d_zna$summary$max_abs_hf_diff))
  testthat::expect_true(is_plain_na(d_zna$summary$mean_abs_hf_diff))
  testthat::expect_true(is_plain_na(d_zna$summary$mean_hf_diff))
  testthat::expect_true(is_plain_na(d_zna$by_land_use$max_abs_hf_diff))
  testthat::expect_true(is_plain_na(d_zna$by_land_use$mean_abs_hf_diff))

  # Infinite C makes all diffs/discrepancies non-finite -> NA_real_, 0 warnings
  ci_inf <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland", Inf,                0.10,               600,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland", Inf,                0.35,               400
  )
  d_inf <- testthat::expect_no_warning(
    whep::diagnose_humified_weighting(ci_inf, march)
  )
  sum_na_cols <- c(
    "max_abs_hf_diff",
    "mean_abs_hf_diff",
    "mean_hf_diff",
    "max_abs_hc_diff_mgc_ha_yr",
    "mean_abs_hc_diff_mgc_ha_yr",
    "mean_hc_diff_mgc_ha_yr",
    "total_discrepancy_area_w",
    "max_abs_discrepancy_area_w",
    "max_abs_discrepancy_cmass_w",
    "net_hc_diff_tgc_yr",
    "abs_hc_diff_tgc_yr",
    "max_abs_cell_hc_diff_tgc_yr"
  )
  for (nm in sum_na_cols) {
    testthat::expect_true(is_plain_na(d_inf$summary[[nm]]), info = nm)
  }
  lu_na_cols <- c(
    "max_abs_hf_diff",
    "mean_abs_hf_diff",
    "max_abs_hc_diff_mgc_ha_yr",
    "mean_abs_hc_diff_mgc_ha_yr",
    "total_discrepancy_area_w",
    "max_abs_discrepancy_cmass_w",
    "net_hc_diff_tgc_yr",
    "abs_hc_diff_tgc_yr"
  )
  for (nm in lu_na_cols) {
    testthat::expect_true(is_plain_na(d_inf$by_land_use[[nm]]), info = nm)
  }
})

testthat::test_that("diagnose_humified_weighting carries restricted access onto soc_comparison (C2)", {
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland", 1.0,                0.10,               600,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland", 5.0,                0.35,               400
  )
  march <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    land_use = "cropland",
    area_ha = 1000
  )
  clim <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    climate_modifier = 0.85
  )
  clay_tbl <- tibble::tibble(lon = 10.25, lat = 51.25, clay_pct = 22.0)

  testthat::local_mocked_bindings(
    build_carbon_balance = function(
      model,
      data,
      humified_weighting,
      block_years
    ) {
      shift <- if (identical(humified_weighting, "c_mass")) 1.5 else 0
      tibble::tibble(
        lon = 10.25,
        lat = 51.25,
        polity_code = "DEU-1990-2025",
        land_use = "cropland",
        year = 1989L,
        area_ha = 1000,
        stock_mgc_ha = 40 + shift,
        rate_mgc_ha = 0.2 + shift / 10,
        son_change_kgn_ha = 10 + shift
      )
    },
    .package = "whep"
  )

  # Unrestricted inputs stay unmarked
  d_pub <- whep::diagnose_humified_weighting(
    ci,
    march,
    climate = clim,
    clay = clay_tbl
  )
  testthat::expect_identical(
    whep::whep_data_access(d_pub$soc_comparison$summary),
    "unknown"
  )
  testthat::expect_identical(
    whep::whep_data_access(d_pub$soc_comparison$rows),
    "unknown"
  )

  # Restricted provenance on any of the 4 inputs propagates to summary and rows
  mark_r <- function(df) dplyr::mutate(df, data_access = "restricted")
  cases <- list(
    c_inputs = list(
      ci = mark_r(ci),
      march = march,
      clim = clim,
      clay = clay_tbl
    ),
    march = list(
      ci = ci,
      march = mark_r(march),
      clim = clim,
      clay = clay_tbl
    ),
    climate = list(
      ci = ci,
      march = march,
      clim = mark_r(clim),
      clay = clay_tbl
    ),
    clay = list(
      ci = ci,
      march = march,
      clim = clim,
      clay = mark_r(clay_tbl)
    )
  )
  for (nm in names(cases)) {
    inp <- cases[[nm]]
    d_r <- whep::diagnose_humified_weighting(
      inp$ci,
      inp$march,
      climate = inp$clim,
      clay = inp$clay
    )
    testthat::expect_identical(
      whep::whep_data_access(d_r$soc_comparison$summary),
      "restricted",
      info = paste("summary:", nm)
    )
    testthat::expect_identical(
      whep::whep_data_access(d_r$soc_comparison$rows),
      "restricted",
      info = paste("rows:", nm)
    )
    testthat::expect_error(
      whep::whep_assert_publishable(d_r$soc_comparison$summary),
      class = "whep_restricted_publish"
    )
    testthat::expect_error(
      whep::whep_assert_publishable(d_r$soc_comparison$rows),
      class = "whep_restricted_publish"
    )
  }
})

testthat::test_that(".chw_collapse_polities excludes NA codes cleanly (C3)", {
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, NA_character_,   1989L, "cropland", 1.0,                0.10,               600,
    10.25, 51.25, "AAA-1900-2000", 1989L, "cropland", 5.0,                0.35,               400,
    11.25, 51.25, NA_character_,   1989L, "cropland", 2.0,                0.15,               500,
    11.25, 51.25, NA_character_,   1989L, "cropland", 4.0,                0.25,               500,
    12.25, 51.25, NA_character_,   1989L, "cropland", 1.5,                0.10,               300,
    12.25, 51.25, "BBB-1900-2000", 1989L, "cropland", 3.0,                0.20,               300,
    12.25, 51.25, "AAA-1900-2000", 1989L, "cropland", 4.5,                0.30,               400
  )
  march <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~area_ha,
    10.25, 51.25, "DEU-1990-2025", 1989L, "cropland", 1000,
    11.25, 51.25, "DEU-1990-2025", 1989L, "cropland", 1000,
    12.25, 51.25, "DEU-1990-2025", 1989L, "cropland", 1000
  )
  d <- whep::diagnose_humified_weighting(ci, march)

  g1 <- dplyr::filter(d$cells, .data$lon == 10.25)
  g2 <- dplyr::filter(d$cells, .data$lon == 11.25)
  g3 <- dplyr::filter(d$cells, .data$lon == 12.25)

  testthat::expect_identical(g1$n_input_polities, 1L)
  testthat::expect_identical(g1$input_polities, "AAA-1900-2000")
  testthat::expect_identical(g2$n_input_polities, 0L)
  testthat::expect_identical(g2$input_polities, NA_character_)
  testthat::expect_identical(g3$n_input_polities, 2L)
  testthat::expect_identical(g3$input_polities, "AAA-1900-2000;BBB-1900-2000")

  # Direct helper check: all-NA input across all groups and 4+ codes with NA
  all_na <- whep:::.chw_collapse_polities(
    c(1L, 1L, 2L),
    c(NA_character_, NA_character_, NA_character_),
    2L
  )
  testthat::expect_identical(all_na$n, c(0L, 0L))
  testthat::expect_identical(all_na$label, c(NA_character_, NA_character_))

  many <- whep:::.chw_collapse_polities(
    c(1L, 1L, 1L, 1L, 1L),
    c(NA_character_, "D", "B", "A", "C"),
    1L
  )
  testthat::expect_identical(many$n, 4L)
  testthat::expect_identical(many$label, "A;B;C;D")
})
