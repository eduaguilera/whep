# Tests for opt-in capacity-overflow cell expansion and
# `diagnose_spatialize_expansion()` (whep#1001).

# Shared offline fixtures ----------------------------------------------------

.spe_test_single_crop_fixture <- function(cap_b = 500, native = TRUE) {
  ca <- if (native) {
    tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
      2000L, "ARM-1991-2025", 15L,             900
    )
  } else {
    tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L, 1L,         15L,             900
    )
  }
  cg <- if (native) {
    tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
      0.25,  50.25, "ARM-1991-2025", 1,
      0.75,  50.25, "ARM-1991-2025", 1
    )
  } else {
    tibble::tribble(
      ~lon,  ~lat,  ~area_code, ~cell_area_frac,
      0.25,  50.25, 1L,         1,
      0.75,  50.25, 1L,         1
    )
  }
  list(
    country_areas = ca,
    crop_patterns = tibble::tribble(
      ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
      0.25,  50.25, 15L,             1
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25,  50.25, 2000L, 500,
      0.75,  50.25, 2000L, cap_b
    ),
    country_grid = cg
  )
}

.spe_test_multi_status_fixture <- function() {
  # Four polities exercising every diagnostic status in one call:
  # - AAA: fits within pattern cell (no_overflow)
  # - BBB: 900 ha in 500-ha pattern cell + 500-ha empty cell (fully_recovered)
  # - CCC: 900 ha in 500-ha pattern cell + 200-ha empty cell (partially_recovered)
  # - DDD: 900 ha in 500-ha pattern cell, no spare cells (unrecoverable)
  list(
    country_areas = tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
      2000L, "AAA-1990-2025", 15L,             300,
      2000L, "BBB-1990-2025", 15L,             900,
      2000L, "CCC-1990-2025", 15L,             900,
      2000L, "DDD-1990-2025", 15L,             900
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
      0.25,  50.25, 15L,             1,
      1.25,  50.25, 15L,             1,
      2.25,  50.25, 15L,             1,
      3.25,  50.25, 15L,             1
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25,  50.25, 2000L, 500,
      1.25,  50.25, 2000L, 500,
      1.75,  50.25, 2000L, 500,
      2.25,  50.25, 2000L, 500,
      2.75,  50.25, 2000L, 200,
      3.25,  50.25, 2000L, 500
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
      0.25,  50.25, "AAA-1990-2025", 1,
      1.25,  50.25, "BBB-1990-2025", 1,
      1.75,  50.25, "BBB-1990-2025", 1,
      2.25,  50.25, "CCC-1990-2025", 1,
      2.75,  50.25, "CCC-1990-2025", 1,
      3.25,  50.25, "DDD-1990-2025", 1
    )
  )
}

# Argument validation --------------------------------------------------------

testthat::test_that("invalid expansion_mode aborts via rlang::arg_match", {
  fix <- .spe_test_single_crop_fixture()

  testthat::expect_error(
    whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      expansion_mode = "always_expand"
    ),
    class = "rlang_error",
    regexp = "must be one of"
  )

  testthat::expect_error(
    whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(expansion_mode = "always_expand")
    ),
    class = "rlang_error",
    regexp = "must be one of"
  )

  testthat::expect_error(
    whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(expansion_mode = "none"),
      expansion_mode = "expand_after_threshold"
    ),
    class = "whep_spe_invalid_config"
  )

  for (bad in list(0L, -5L, 2.5, NA_integer_, Inf, "10", c(1L, 2L))) {
    testthat::expect_error(
      whep::build_gridded_landuse(
        fix$country_areas,
        fix$crop_patterns,
        fix$gridded_cropland,
        fix$country_grid,
        config = list(expansion_threshold = bad),
        expansion_mode = "expand_after_threshold"
      ),
      class = "whep_spe_invalid_threshold"
    )
  }
})

# Legacy parity under expansion_mode = "none" --------------------------------

testthat::test_that("expansion_mode = 'none' matches legacy default bit-for-bit", {
  fix_native <- .spe_test_single_crop_fixture(native = TRUE)
  out_default <- suppressWarnings(whep::build_gridded_landuse(
    fix_native$country_areas,
    fix_native$crop_patterns,
    fix_native$gridded_cropland,
    fix_native$country_grid
  ))
  out_none <- suppressWarnings(whep::build_gridded_landuse(
    fix_native$country_areas,
    fix_native$crop_patterns,
    fix_native$gridded_cropland,
    fix_native$country_grid,
    expansion_mode = "none"
  ))
  out_cfg_none <- suppressWarnings(whep::build_gridded_landuse(
    fix_native$country_areas,
    fix_native$crop_patterns,
    fix_native$gridded_cropland,
    fix_native$country_grid,
    config = list(expansion_mode = "none")
  ))
  testthat::expect_identical(out_none, out_default)
  testthat::expect_identical(out_cfg_none, out_default)
  testthat::expect_equal(nrow(dplyr::filter(out_none, lon == 0.75)), 0L)

  fix_legacy <- .spe_test_single_crop_fixture(native = FALSE)
  leg_default <- suppressWarnings(whep::build_gridded_landuse(
    fix_legacy$country_areas,
    fix_legacy$crop_patterns,
    fix_legacy$gridded_cropland,
    fix_legacy$country_grid
  ))
  leg_none <- suppressWarnings(whep::build_gridded_landuse(
    fix_legacy$country_areas,
    fix_legacy$crop_patterns,
    fix_legacy$gridded_cropland,
    fix_legacy$country_grid,
    expansion_mode = "none"
  ))
  testthat::expect_identical(leg_none, leg_default)
})

# Threshold timing -----------------------------------------------------------

testthat::test_that("expand_after_threshold triggers only at or after expansion_threshold", {
  fix <- .spe_test_single_crop_fixture(cap_b = 500, native = TRUE)

  # max_iterations < expansion_threshold -> never reaches threshold, no expansion
  below <- NULL
  testthat::expect_warning(
    below <- whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(max_iterations = 4L, expansion_threshold = 5L),
      expansion_mode = "expand_after_threshold"
    ),
    class = "whep_spatialize_capacity_breach"
  )
  baseline <- suppressWarnings(whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(max_iterations = 4L),
    expansion_mode = "none"
  ))
  testthat::expect_identical(below, baseline)
  testthat::expect_equal(nrow(dplyr::filter(below, lon == 0.75)), 0L)

  # max_iterations == expansion_threshold -> expands cleanly with no breach
  at_thresh <- testthat::expect_no_warning(whep::build_gridded_landuse(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    config = list(max_iterations = 5L, expansion_threshold = 5L),
    expansion_mode = "expand_after_threshold"
  ))
  testthat::expect_equal(sum(at_thresh$rainfed_ha), 900, tolerance = 1e-9)
  testthat::expect_equal(
    at_thresh$rainfed_ha[at_thresh$lon == 0.25],
    500,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    at_thresh$rainfed_ha[at_thresh$lon == 0.75],
    400,
    tolerance = 1e-9
  )
  testthat::expect_identical(
    at_thresh$method_weight_rainfed[at_thresh$lon == 0.75],
    "capacity_expansion"
  )
})

testthat::test_that("feasible pattern-only crops converge before threshold without expanding", {
  # Pattern cells (0.25 and 0.75) hold 500 + 500 = 1000 ha >= 900 ha target.
  # Cell 1.25 has 500 ha spare cropland and no pattern. With threshold = 100L,
  # logit converges on pattern cells long before iter 100 so 1.25 stays empty.
  country_areas <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    2000L, "ARM-1991-2025", 15L,             900
  )
  crop_patterns <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  50.25, 15L,             0.95,
    0.75,  50.25, 15L,             0.05
  )
  gridded_cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25,  50.25, 2000L, 500,
    0.75,  50.25, 2000L, 500,
    1.25,  50.25, 2000L, 500
  )
  country_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  50.25, "ARM-1991-2025", 1,
    0.75,  50.25, "ARM-1991-2025", 1,
    1.25,  50.25, "ARM-1991-2025", 1
  )

  out_none <- whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(max_iterations = 200L),
    expansion_mode = "none"
  )
  out_exp <- whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(max_iterations = 200L, expansion_threshold = 100L),
    expansion_mode = "expand_after_threshold"
  )
  testthat::expect_identical(out_exp, out_none)
  testthat::expect_equal(nrow(dplyr::filter(out_exp, lon == 1.25)), 0L)
})

# Conservation, capacity limits, borders, multi-crop, regimes ----------------

testthat::test_that("expansion respects compartment shares, multicrop, and polity borders", {
  # Border cell (0.75) is split 0.4 to AAA (400 ha cap) and 0.6 to BBB (600 ha).
  # AAA overflows cell 0.25 (cap 500, target 800 -> 300 overflow) into its own
  # 400-ha compartment of cell 0.75 without touching BBB's 600-ha compartment
  # or BBB's interior cell 1.25.
  country_areas <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    2000L, "AAA-1990-2025", 15L,             800,
    2000L, "BBB-1990-2025", 15L,             200
  )
  crop_patterns <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  50.25, 15L,             1,
    1.25,  50.25, 15L,             1
  )
  gridded_cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25,  50.25, 2000L, 500,
    0.75,  50.25, 2000L, 1000,
    1.25,  50.25, 2000L, 500
  )
  country_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  50.25, "AAA-1990-2025", 1.0,
    0.75,  50.25, "AAA-1990-2025", 0.4,
    0.75,  50.25, "BBB-1990-2025", 0.6,
    1.25,  50.25, "BBB-1990-2025", 1.0
  )

  out <- testthat::expect_no_warning(whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(expansion_threshold = 5L),
    expansion_mode = "expand_after_threshold"
  ))
  aaa <- dplyr::filter(out, polity_code == "AAA-1990-2025")
  bbb <- dplyr::filter(out, polity_code == "BBB-1990-2025")

  testthat::expect_equal(sum(aaa$rainfed_ha), 800, tolerance = 1e-9)
  testthat::expect_equal(sum(bbb$rainfed_ha), 200, tolerance = 1e-9)
  testthat::expect_equal(aaa$rainfed_ha[aaa$lon == 0.25], 500, tolerance = 1e-9)
  testthat::expect_equal(aaa$rainfed_ha[aaa$lon == 0.75], 300, tolerance = 1e-9)
  testthat::expect_equal(nrow(dplyr::filter(aaa, lon == 1.25)), 0L)
  testthat::expect_equal(nrow(dplyr::filter(bbb, lon == 0.75)), 0L)
  testthat::expect_equal(bbb$rainfed_ha[bbb$lon == 1.25], 200, tolerance = 1e-9)
})

testthat::test_that("multi-crop and dual-regime expansion merges cleanly without duplicates", {
  # Cell A (0.25) has 400 ha rainfed + 200 ha irrigated cropland.
  # Crop 15 wants 500 rf + 200 ir; crop 27 wants 300 rf + 100 ir (both only in
  # cell A). Cell B (0.75) has 600 ha rf + 300 ha ir spare; cell C (1.25) has
  # 300 ha rf + 0 ha ir with crop 56 using 100 ha rf (200 ha rf headroom).
  country_areas <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2000L, "AAA-1990-2025", 15L,             700,                200,
    2000L, "AAA-1990-2025", 27L,             400,                100,
    2000L, "AAA-1990-2025", 56L,             100,                0
  )
  crop_patterns <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  50.25, 15L,             1,
    0.25,  50.25, 27L,             1,
    1.25,  50.25, 56L,             1
  )
  gridded_cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
    0.25,  50.25, 2000L, 600,          200,
    0.75,  50.25, 2000L, 900,          300,
    1.25,  50.25, 2000L, 300,          0
  )
  country_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  50.25, "AAA-1990-2025", 1,
    0.75,  50.25, "AAA-1990-2025", 1,
    1.25,  50.25, "AAA-1990-2025", 1
  )

  out <- testthat::expect_no_warning(whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(expansion_threshold = 5L),
    expansion_mode = "expand_after_threshold"
  ))

  # Zero duplicate (lon, lat, item_prod_code) rows even when both regimes expand
  testthat::expect_equal(
    anyDuplicated(out[c(
      "year",
      "polity_code",
      "lon",
      "lat",
      "item_prod_code"
    )]),
    0L
  )

  # Per-crop conservation in both regimes
  totals <- out |>
    dplyr::summarise(
      rf = sum(.data$rainfed_ha),
      ir = sum(.data$irrigated_ha),
      .by = "item_prod_code"
    ) |>
    dplyr::arrange(.data$item_prod_code)
  testthat::expect_equal(totals$rf, c(500, 300, 100), tolerance = 1e-9)
  testthat::expect_equal(totals$ir, c(200, 100, 0), tolerance = 1e-9)

  # Every cell respects physical capacity <= 1
  cell_check <- out |>
    dplyr::summarise(
      rf = sum(.data$rainfed_ha),
      ir = sum(.data$irrigated_ha),
      .by = c("lon", "lat")
    ) |>
    dplyr::left_join(gridded_cropland, by = c("lon", "lat")) |>
    dplyr::mutate(rf_cap = .data$cropland_ha - .data$irrigated_ha)
  testthat::expect_true(all(cell_check$rf <= cell_check$rf_cap + 1e-6))
  testthat::expect_true(all(cell_check$ir <= cell_check$irrigated_ha + 1e-6))

  # Non-overloaded crop 56 stays untouched in cell C alone
  c56 <- dplyr::filter(out, item_prod_code == 56L)
  testthat::expect_equal(nrow(c56), 1L)
  testthat::expect_equal(c56$lon, 1.25)
  testthat::expect_equal(c56$rainfed_ha, 100, tolerance = 1e-9)

  # Newly entered cell B rows stamp capacity_expansion on both regimes
  b_rows <- dplyr::filter(out, lon == 0.75)
  testthat::expect_true(all(
    b_rows$method_weight_rainfed == "capacity_expansion"
  ))
  testthat::expect_true(
    all(b_rows$method_weight_irrigated == "capacity_expansion")
  )
})

testthat::test_that("insufficient total country capacity fills headroom without breaching recipients", {
  # Pattern cell A: cap 500, target 900 (400 overflow).
  # Spare cell B: cap 200 (only 200 headroom < 400 overflow).
  # Expected: cell B fills to exactly 200 (zero breach in B), cell A drops to
  # 700 (residual breach 200), total conserved at 900.
  fix <- .spe_test_single_crop_fixture(cap_b = 200, native = TRUE)
  out <- NULL
  testthat::expect_warning(
    out <- whep::build_gridded_landuse(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(expansion_threshold = 5L),
      expansion_mode = "expand_after_threshold"
    ),
    class = "whep_spatialize_capacity_breach"
  )
  testthat::expect_equal(sum(out$rainfed_ha), 900, tolerance = 1e-9)
  testthat::expect_equal(out$rainfed_ha[out$lon == 0.25], 700, tolerance = 1e-9)
  testthat::expect_equal(out$rainfed_ha[out$lon == 0.75], 200, tolerance = 1e-9)

  # Zero headroom anywhere -> output matches "none" identically
  fix_zero <- .spe_test_single_crop_fixture(cap_b = 0, native = TRUE)
  none_zero <- suppressWarnings(whep::build_gridded_landuse(
    fix_zero$country_areas,
    fix_zero$crop_patterns,
    fix_zero$gridded_cropland,
    fix_zero$country_grid,
    expansion_mode = "none"
  ))
  exp_zero <- suppressWarnings(whep::build_gridded_landuse(
    fix_zero$country_areas,
    fix_zero$crop_patterns,
    fix_zero$gridded_cropland,
    fix_zero$country_grid,
    config = list(expansion_threshold = 5L),
    expansion_mode = "expand_after_threshold"
  ))
  testthat::expect_identical(exp_zero, none_zero)

  # Sub-tolerance float-dust headroom (<= 1e-4 ha) must not trigger spurious
  # expansion into already-saturated cells
  dust_ca <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    2000L, "AAA-1990-2025", 15L,             900,
    2000L, "AAA-1990-2025", 27L,             499.99999
  )
  dust_cp <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  50.25, 15L,             1,
    0.75,  50.25, 27L,             1
  )
  dust_gc <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25,  50.25, 2000L, 500,
    0.75,  50.25, 2000L, 500
  )
  dust_cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  50.25, "AAA-1990-2025", 1,
    0.75,  50.25, "AAA-1990-2025", 1
  )
  dust_none <- suppressWarnings(whep::build_gridded_landuse(
    dust_ca,
    dust_cp,
    dust_gc,
    dust_cg,
    expansion_mode = "none"
  ))
  dust_exp <- suppressWarnings(whep::build_gridded_landuse(
    dust_ca,
    dust_cp,
    dust_gc,
    dust_cg,
    config = list(expansion_threshold = 5L),
    expansion_mode = "expand_after_threshold"
  ))
  testthat::expect_identical(dust_exp, dust_none)
  testthat::expect_equal(
    nrow(dplyr::filter(dust_exp, lon == 0.75, item_prod_code == 15L)),
    0L
  )
})

testthat::test_that("unit-keyed expansion never crosses a level_polity_code border", {
  # Unit U1 overflows its 500-ha cell (target 800) with a 200-ha spare cell of
  # its own; sibling unit U2 has 500 ha spare cropland that must stay untouched.
  work <- data.table::data.table(
    polity_code = "JPN-1952-2025",
    level_polity_code = c("U1", "U2"),
    lon = c(0.25, 1.25),
    lat = 35.25,
    item_prod_code = c(15L, 15L),
    rainfed_ha = c(800, 100),
    irrigated_ha = c(0, 0),
    rf_capacity = c(500, 600),
    ir_capacity = c(0, 0)
  )
  cap <- data.table::data.table(
    polity_code = "JPN-1952-2025",
    level_polity_code = c("U1", "U1", "U2"),
    lon = c(0.25, 0.75, 1.25),
    lat = 35.25,
    rf_capacity = c(500, 200, 600),
    ir_capacity = c(0, 0, 0)
  )
  opts <- list(
    alloc_cols = c("polity_code", "level_polity_code", "item_prod_code"),
    max_iterations = 10L,
    expansion_mode = "expand_after_threshold",
    expansion_threshold = 3L
  )

  res <- whep:::.redistribute_country_dt(
    data.table::copy(work),
    opts,
    capacity_country = cap
  )
  u1 <- res[level_polity_code == "U1"]
  u2 <- res[level_polity_code == "U2"]

  testthat::expect_equal(sum(u1$rainfed_ha), 800, tolerance = 1e-9)
  testthat::expect_equal(u1$rainfed_ha[u1$lon == 0.25], 600, tolerance = 1e-9)
  testthat::expect_equal(u1$rainfed_ha[u1$lon == 0.75], 200, tolerance = 1e-9)
  testthat::expect_equal(nrow(u2), 1L)
  testthat::expect_equal(u2$rainfed_ha, 100, tolerance = 1e-9)
})

# diagnose_spatialize_expansion() --------------------------------------------

testthat::test_that("diagnose_spatialize_expansion reports exact schema, counts, and summary", {
  testthat::skip_if_not_installed("pointblank")

  fix <- .spe_test_multi_status_fixture()
  diag <- testthat::expect_no_warning(whep::diagnose_spatialize_expansion(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    expansion_threshold = 5L
  ))

  expected_cols <- c(
    "year",
    "polity_code",
    "item_prod_code",
    "target_ha",
    "overflow_none_rf_ha",
    "overflow_none_ir_ha",
    "overflow_none_ha",
    "overflow_expanded_rf_ha",
    "overflow_expanded_ir_ha",
    "overflow_expanded_ha",
    "area_recovered_rf_ha",
    "area_recovered_ir_ha",
    "area_recovered_ha",
    "n_cells_none",
    "n_cells_expanded",
    "n_cells_added",
    "area_expanded_cells_ha",
    "area_relocated_ha",
    "status"
  )
  testthat::expect_identical(names(diag), expected_cols)
  pointblank::expect_col_vals_not_null(diag, dplyr::all_of(expected_cols))
  pointblank::expect_col_vals_in_set(
    diag,
    "status",
    c("no_overflow", "fully_recovered", "partially_recovered", "unrecoverable")
  )
  pointblank::expect_col_vals_gte(diag, "n_cells_added", 0L)

  testthat::expect_equal(nrow(diag), 4L)
  testthat::expect_identical(
    diag$status,
    c("no_overflow", "fully_recovered", "partially_recovered", "unrecoverable")
  )
  testthat::expect_equal(
    diag$overflow_none_ha,
    c(0, 400, 400, 400),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    diag$overflow_expanded_ha,
    c(0, 0, 200, 400),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    diag$area_recovered_ha,
    c(0, 400, 200, 0),
    tolerance = 1e-6
  )
  testthat::expect_identical(diag$n_cells_none, c(1L, 1L, 1L, 1L))
  testthat::expect_identical(diag$n_cells_expanded, c(1L, 2L, 2L, 1L))
  testthat::expect_identical(diag$n_cells_added, c(0L, 1L, 1L, 0L))
  testthat::expect_equal(
    diag$area_expanded_cells_ha,
    c(0, 400, 200, 0),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    diag$area_relocated_ha,
    c(0, 400, 200, 0),
    tolerance = 1e-6
  )

  sm <- attr(diag, "summary")
  testthat::expect_identical(sm$expansion_threshold, 5L)
  testthat::expect_identical(sm$n_polities_total, 4L)
  testthat::expect_identical(sm$n_polities_overflow_none, 3L)
  testthat::expect_identical(sm$n_polities_overflow_expanded, 2L)
  testthat::expect_identical(sm$n_polities_expanded, 2L)
  testthat::expect_identical(sm$n_pairs_fully_recovered, 1L)
  testthat::expect_identical(sm$n_pairs_partially_recovered, 1L)
  testthat::expect_identical(sm$n_pairs_unrecoverable, 1L)
  testthat::expect_equal(sm$total_harvested_ha, 3000, tolerance = 1e-6)
  testthat::expect_equal(sm$total_overflow_none_ha, 1200, tolerance = 1e-6)
  testthat::expect_equal(sm$total_overflow_expanded_ha, 600, tolerance = 1e-6)
  testthat::expect_equal(sm$total_area_recovered_ha, 600, tolerance = 1e-6)
  testthat::expect_equal(sm$recovery_fraction, 0.5, tolerance = 1e-9)
  testthat::expect_identical(sm$total_cells_added, 2L)
  testthat::expect_identical(sm$n_expanded_cells_distinct, 2L)
  testthat::expect_true(sm$mass_conserved)
})

testthat::test_that("diagnose_spatialize_expansion handles zero-overflow and legacy inputs", {
  fix <- .spe_test_single_crop_fixture(cap_b = 500, native = FALSE)
  diag_leg <- whep::diagnose_spatialize_expansion(
    fix$country_areas,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    expansion_threshold = 5L
  )
  testthat::expect_true("area_code" %in% names(diag_leg))
  testthat::expect_equal(diag_leg$area_recovered_ha, 400, tolerance = 1e-6)
  testthat::expect_identical(diag_leg$status, "fully_recovered")

  # Zero-overflow case: recovery_fraction is NA_real_ (not NaN)
  fix_ok <- fix
  fix_ok$country_areas$harvested_area_ha <- 200
  diag_ok <- whep::diagnose_spatialize_expansion(
    fix_ok$country_areas,
    fix_ok$crop_patterns,
    fix_ok$gridded_cropland,
    fix_ok$country_grid,
    expansion_threshold = 5L
  )
  testthat::expect_identical(diag_ok$status, "no_overflow")
  testthat::expect_true(is.na(attr(diag_ok, "summary")$recovery_fraction))
  testthat::expect_true(attr(diag_ok, "summary")$mass_conserved)
})

testthat::test_that("expansion respects multicropping ceilings and handles multiple years", {
  # Year 2000: mc = 1.5 -> cell A cap = 750 (overflow 150), cell B cap = 300.
  # Year 2001: mc = 1.0 -> cell A cap = 500 (overflow 400), cell B cap = 200.
  country_areas <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    2000L, "AAA-1990-2025", 15L,             900,
    2001L, "AAA-1990-2025", 15L,             900
  )
  crop_patterns <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  50.25, 15L,             1
  )
  gridded_cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25,  50.25, 2000L, 500,
    0.75,  50.25, 2000L, 200,
    0.25,  50.25, 2001L, 500,
    0.75,  50.25, 2001L, 200
  )
  multicropping <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~mc_rainfed, ~mc_irrigated,
    0.25,  50.25, 2000L, 1.5,         1.5,
    0.75,  50.25, 2000L, 1.5,         1.5,
    0.25,  50.25, 2001L, 1.0,         1.0,
    0.75,  50.25, 2001L, 1.0,         1.0
  )
  country_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25,  50.25, "AAA-1990-2025", 1,
    0.75,  50.25, "AAA-1990-2025", 1
  )

  diag <- whep::diagnose_spatialize_expansion(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(multicropping = multicropping),
    expansion_threshold = 5L
  )
  testthat::expect_equal(nrow(diag), 2L)
  testthat::expect_identical(diag$year, c(2000L, 2001L))
  testthat::expect_equal(diag$overflow_none_ha, c(150, 400), tolerance = 1e-6)
  testthat::expect_equal(diag$overflow_expanded_ha, c(0, 200), tolerance = 1e-6)
  testthat::expect_equal(diag$area_recovered_ha, c(150, 200), tolerance = 1e-6)
  testthat::expect_identical(
    diag$status,
    c("fully_recovered", "partially_recovered")
  )
  testthat::expect_true(attr(diag, "summary")$mass_conserved)
})

testthat::test_that("diagnose_spatialize_expansion rejects invalid config and cft_mapping", {
  fix <- .spe_test_single_crop_fixture()

  testthat::expect_error(
    whep::diagnose_spatialize_expansion(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(cft_mapping = whep::cft_mapping)
    ),
    class = "whep_spe_cft_unsupported"
  )
  testthat::expect_error(
    whep::diagnose_spatialize_expansion(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      config = list(expansion_mode = "none")
    ),
    class = "whep_spe_invalid_config"
  )
  testthat::expect_error(
    whep::diagnose_spatialize_expansion(
      fix$country_areas,
      fix$crop_patterns,
      fix$gridded_cropland,
      fix$country_grid,
      expansion_threshold = 0L
    ),
    class = "whep_spe_invalid_threshold"
  )
})

# run_spatialize() override wiring -------------------------------------------

testthat::test_that("run_spatialize forwards expansion_mode and expansion_threshold overrides", {
  testthat::expect_true("expansion_mode" %in% whep:::.known_override_keys())
  testthat::expect_identical(
    whep:::.spatialize_presets()$whep$expansion_mode,
    "none"
  )
  testthat::expect_identical(
    whep:::.spatialize_presets()$lpjml$expansion_mode,
    "none"
  )

  tmp_in <- withr::local_tempdir()
  tmp_out <- withr::local_tempdir()
  fix <- .spe_test_single_crop_fixture(cap_b = 500, native = FALSE)
  nanoparquet::write_parquet(
    fix$country_areas,
    file.path(tmp_in, "country_areas.parquet")
  )
  nanoparquet::write_parquet(
    fix$crop_patterns,
    file.path(tmp_in, "crop_patterns.parquet")
  )
  nanoparquet::write_parquet(
    fix$gridded_cropland,
    file.path(tmp_in, "gridded_cropland.parquet")
  )
  nanoparquet::write_parquet(
    fix$country_grid,
    file.path(tmp_in, "country_grid.parquet")
  )

  run <- testthat::expect_no_warning(whep::run_spatialize(
    preset = "lpjml",
    years = 2000L,
    components = "landuse",
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "centroid",
      aggregate_to_cft = FALSE,
      expansion_mode = "expand_after_threshold",
      expansion_threshold = 5L
    ),
    paths = list(input_dir = tmp_in, out_dir = tmp_out)
  ))
  crops <- nanoparquet::read_parquet(run$output_paths$landuse_crops)
  testthat::expect_equal(sum(crops$rainfed_ha), 900, tolerance = 1e-9)
  testthat::expect_equal(
    crops$rainfed_ha[crops$lon == 0.75],
    400,
    tolerance = 1e-9
  )
})

testthat::test_that("diagnose_spatialize_expansion preserves restricted provenance and leaks no selfref", {
  fix <- .spe_test_single_crop_fixture(cap_b = 500, native = TRUE)
  ca_r <- fix$country_areas
  ca_r$data_access <- "restricted"
  ca_r <- whep::whep_carry_access(ca_r)
  ca_r$data_access <- NULL

  res <- suppressMessages(whep::diagnose_spatialize_expansion(
    ca_r,
    fix$crop_patterns,
    fix$gridded_cropland,
    fix$country_grid,
    expansion_threshold = 5L
  ))
  testthat::expect_identical(whep::whep_data_access(res), "restricted")
  testthat::expect_null(attr(res, ".internal.selfref"))
  testthat::expect_true(attr(res, "summary")$mass_conserved)
})
