test_that("index_renormalized conserves tonnage across polities and years", {
  areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~rainfed_ha,
    ~irrigated_ha,
    -3.75, 40.25, "ESP-1800-2025", 2000L, 15L,             800, 200,
    -1.25, 41.75, "ESP-1800-2025", 2000L, 15L,             300, 700,
    -5.75, 37.25, "ESP-1800-2025", 2000L, 15L,             450, 50,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             600, 400,
    -1.25, 41.75, "ESP-1800-2025", 2010L, 15L,             250, 750,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 56L,             100, 300,
    -1.25, 41.75, "ESP-1800-2025", 2010L, 56L,             50,  550,
     2.25, 48.75, "FRA-1919-2025", 2010L, 15L,             1800, 200,
     0.75, 47.25, "FRA-1919-2025", 2010L, 15L,             900, 100
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2000L, 15L,             7250.5,
    "ESP-1800-2025", 2010L, 15L,             6800.25,
    "ESP-1800-2025", 2010L, 56L,             10450.0,
    "FRA-1919-2025", 2010L, 15L,             22100.75,
    "USA-1959-2025", 2010L, 15L,             60000000.0
  )
  idx <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~yield_index,
    -3.75, 40.25, 15L,             0.75,
    -1.25, 41.75, 15L,             1.40,
    -5.75, 37.25, 15L,             0.90,
    -3.75, 40.25, 56L,             0.85,
    -1.25, 41.75, 56L,             1.25,
     2.25, 48.75, 15L,             1.15,
     0.75, 47.25, 15L,             0.80
  )

  out <- whep::build_gridded_crop_yield(areas, prod, idx)

  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), nrow(areas))
  expect_equal(out$lon, areas$lon)
  expect_equal(out$lat, areas$lat)
  expect_equal(out$cell_area_ha, areas$rainfed_ha + areas$irrigated_ha)
  expect_true(all(out$method_crop_yield == "index_renormalized"))
  expect_true(all(out$index_status == "observed"))

  reconciled <- out |>
    dplyr::summarise(
      grid_prod_t = sum(.data$cell_area_ha * .data$yield_t_ha),
      col_prod_t = sum(.data$production_t),
      .by = c("polity_code", "year", "item_prod_code")
    ) |>
    dplyr::inner_join(
      prod,
      by = c("polity_code", "year", "item_prod_code")
    ) |>
    dplyr::mutate(
      rel_diff = abs(.data$grid_prod_t - .data$production_t) /
        .data$production_t
    )

  expect_equal(nrow(reconciled), 4L)
  expect_lt(max(reconciled$rel_diff), 1e-12)
  expect_equal(reconciled$grid_prod_t, reconciled$col_prod_t, tolerance = 1e-12)

  # Within a group, cell yield ratios match the spatial yield index ratios.
  esp_2000 <- dplyr::filter(
    out,
    .data$polity_code == "ESP-1800-2025",
    .data$year == 2000L,
    .data$item_prod_code == 15L
  )
  expect_equal(
    esp_2000$yield_t_ha[2L] / esp_2000$yield_t_ha[1L],
    1.40 / 0.75,
    tolerance = 1e-12
  )
})

test_that("joint rainfed and irrigated renormalization conserves tonnage", {
  wide_areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~rainfed_ha,
    ~irrigated_ha,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             700, 300,
    -1.25, 41.75, "ESP-1800-2025", 2010L, 15L,             400, 600
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2010L, 15L,             8400
  )
  regime_idx <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~regime,     ~yield_index,
    -3.75, 40.25, 15L,             "rainfed",   0.7,
    -3.75, 40.25, 15L,             "irrigated", 1.4,
    -1.25, 41.75, 15L,             "rainfed",   0.9,
    -1.25, 41.75, 15L,             "irrigated", 1.8
  )

  out_wide <- whep::build_gridded_crop_yield(wide_areas, prod, regime_idx)

  expect_equal(nrow(out_wide), 4L)
  expect_true("regime" %in% names(out_wide))
  expect_false("rainfed_ha" %in% names(out_wide))
  expect_lt(
    abs(sum(out_wide$cell_area_ha * out_wide$yield_t_ha) - 8400) / 8400,
    1e-12
  )
  cell1 <- dplyr::filter(out_wide, .data$lon == -3.75)
  expect_equal(
    cell1$yield_t_ha[cell1$regime == "irrigated"] /
      cell1$yield_t_ha[cell1$regime == "rainfed"],
    2.0,
    tolerance = 1e-12
  )

  # Passing the equivalent long regime table yields identical results.
  long_areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~regime,   ~area_ha,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             "rainfed",   700,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             "irrigated", 300,
    -1.25, 41.75, "ESP-1800-2025", 2010L, 15L,             "rainfed",   400,
    -1.25, 41.75, "ESP-1800-2025", 2010L, 15L,             "irrigated", 600
  )
  out_long <- whep::build_gridded_crop_yield(long_areas, prod, regime_idx)
  expect_equal(out_long, out_wide, tolerance = 1e-12)
})

test_that("polity-year yield indices distinguish shared border cells", {
  areas <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~item_prod_code, ~cell_area_ha,
    -0.25, 42.75, "ESP-1800-2025", 2000L, "15",            500,
    -1.25, 42.25, "ESP-1800-2025", 2000L, "15",            500,
    -0.25, 42.75, "FRA-1919-2025", 2000L, "15",            400,
     0.25, 43.25, "FRA-1919-2025", 2000L, "15",            600
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2000L, 15L,             3000,
    "FRA-1919-2025", 2000L, 15L,             7000
  )
  idx <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~item_prod_code, ~yield_index,
    -0.25, 42.75, "ESP-1800-2025", 2000L, 15L,             1.5,
    -1.25, 42.25, "ESP-1800-2025", 2000L, 15L,             0.5,
    -0.25, 42.75, "FRA-1919-2025", 2000L, 15L,             0.8,
     0.25, 43.25, "FRA-1919-2025", 2000L, 15L,             1.2
  )

  out <- whep::build_gridded_crop_yield(areas, prod, idx)

  expect_type(out$item_prod_code, "integer")
  esp <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")
  fra <- dplyr::filter(out, .data$polity_code == "FRA-1919-2025")
  expect_equal(esp$yield_t_ha, c(4.5, 1.5), tolerance = 1e-12)
  expect_lt(abs(sum(fra$production_t) - 7000) / 7000, 1e-12)
  expect_equal(
    fra$yield_t_ha[1L] / fra$yield_t_ha[2L],
    0.8 / 1.2,
    tolerance = 1e-12
  )
})

test_that("index_bounds clips extremes with provenance and preserves tonnage", {
  areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~cell_area_ha,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             100,
    -2.75, 40.25, "ESP-1800-2025", 2010L, 15L,             100,
    -1.75, 40.25, "ESP-1800-2025", 2010L, 15L,             100
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2010L, 15L,             900
  )
  idx <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~yield_index,
    -3.75, 40.25, 15L,             0.02,
    -2.75, 40.25, 15L,             1.00,
    -1.75, 40.25, 15L,             9.50
  )

  out <- whep::build_gridded_crop_yield(areas, prod, idx)

  expect_equal(out$index_status, c("clipped_low", "observed", "clipped_high"))
  expect_equal(out$yield_index_raw, c(0.02, 1.00, 9.50))
  expect_equal(out$yield_index_used, c(0.10, 1.00, 5.00))
  expect_lt(abs(sum(out$cell_area_ha * out$yield_t_ha) - 900) / 900, 1e-12)
  expect_equal(
    out$yield_t_ha[3L] / out$yield_t_ha[1L],
    5.00 / 0.10,
    tolerance = 1e-12
  )

  # Custom bounds tighten the spread while still conserving tonnage.
  tight <- whep::build_gridded_crop_yield(
    areas,
    prod,
    idx,
    index_bounds = c(0.5, 2.0)
  )
  expect_equal(tight$yield_index_used, c(0.5, 1.0, 2.0))
  expect_lt(abs(sum(tight$cell_area_ha * tight$yield_t_ha) - 900) / 900, 1e-12)

  # Unbounded raw yields (e.g. SPAM kg/ha) are scale-invariant.
  raw_idx <- dplyr::mutate(idx, yield_index = c(3000, 6000, 9000))
  rel_idx <- dplyr::mutate(idx, yield_index = c(0.5, 1.0, 1.5))
  out_raw <- whep::build_gridded_crop_yield(
    areas,
    prod,
    raw_idx,
    index_bounds = NULL
  )
  out_rel <- whep::build_gridded_crop_yield(
    areas,
    prod,
    rel_idx,
    index_bounds = NULL
  )
  expect_equal(out_raw$yield_t_ha, out_rel$yield_t_ha, tolerance = 1e-12)
  expect_true(all(out_raw$index_status == "observed"))
})

test_that("missing, zero, and non-finite indices fall back to polity mean", {
  areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~cell_area_ha,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             100,
    -2.75, 40.25, "ESP-1800-2025", 2010L, 15L,             100,
    -1.75, 40.25, "ESP-1800-2025", 2010L, 15L,             100,
    -0.75, 40.25, "ESP-1800-2025", 2010L, 15L,             100,
     0.25, 40.25, "ESP-1800-2025", 2010L, 15L,             100,
     1.25, 40.25, "ESP-1800-2025", 2010L, 15L,             100,
     2.25, 48.75, "FRA-1919-2025", 2010L, 15L,             300,
     0.75, 47.25, "FRA-1919-2025", 2010L, 15L,             700
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2010L, 15L,             1800,
    "FRA-1919-2025", 2010L, 15L,             7000
  )
  # ESP: two valid cells (2.0, 4.0; mean 3.0) plus zero, negative, NA, absent.
  # FRA: zero valid cells -> entire group falls back to uniform national.
  idx <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~yield_index,
    -3.75, 40.25, 15L,             2.0,
    -2.75, 40.25, 15L,             4.0,
    -1.75, 40.25, 15L,             0.0,
    -0.75, 40.25, 15L,             -1.5,
     0.25, 40.25, 15L,             NA_real_,
     2.25, 48.75, 15L,             0.0
  )

  out <- whep::build_gridded_crop_yield(areas, prod, idx)

  esp <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")
  expect_equal(
    esp$index_status,
    c(
      "observed",
      "observed",
      "missing_fallback_mean",
      "missing_fallback_mean",
      "missing_fallback_mean",
      "missing_fallback_mean"
    )
  )
  # National mean yield for ESP = 1800 / 600 = 3.0 t/ha.
  # Missing/zero cells must receive the exact polity mean yield (3.0 t/ha).
  expect_equal(
    esp$yield_t_ha,
    c(2.0, 4.0, 3.0, 3.0, 3.0, 3.0),
    tolerance = 1e-12
  )
  expect_lt(abs(sum(esp$production_t) - 1800) / 1800, 1e-12)

  fra <- dplyr::filter(out, .data$polity_code == "FRA-1919-2025")
  expect_true(all(fra$index_status == "all_missing_uniform"))
  expect_equal(fra$yield_index_used, c(1.0, 1.0))
  expect_equal(fra$yield_t_ha, c(7.0, 7.0), tolerance = 1e-12)
  expect_lt(abs(sum(fra$production_t) - 7000) / 7000, 1e-12)
})

test_that("method uniform_national matches constant index = 1 identically", {
  areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~rainfed_ha,
    ~irrigated_ha,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             600, 400,
    -1.25, 41.75, "ESP-1800-2025", 2010L, 15L,             0,   0,
    -5.75, 37.25, "ESP-1800-2025", 2010L, 15L,             500, 0,
     2.25, 48.75, "FRA-1919-2025", 2010L, 56L,             800, 200
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2010L, 15L,             4500,
    "FRA-1919-2025", 2010L, 56L,             9000
  )
  unit_idx <- areas |>
    dplyr::distinct(.data$lon, .data$lat, .data$item_prod_code) |>
    dplyr::mutate(yield_index = 1.0)

  out_unif <- whep::build_gridded_crop_yield(
    areas,
    prod,
    method = "uniform_national"
  )
  out_one <- whep::build_gridded_crop_yield(
    areas,
    prod,
    unit_idx,
    method = "index_renormalized"
  )

  expect_equal(out_unif$yield_t_ha, out_one$yield_t_ha, tolerance = 1e-15)
  expect_equal(out_unif$production_t, out_one$production_t, tolerance = 1e-15)
  expect_equal(out_unif$renorm_factor, out_one$renorm_factor, tolerance = 1e-15)
  expect_equal(out_unif$yield_t_ha[2L], 0)
  expect_true(all(out_unif$method_crop_yield == "uniform_national"))
  expect_true(all(out_unif$index_status == "uniform"))
  expect_true(all(out_one$method_crop_yield == "index_renormalized"))
  expect_true(all(out_one$index_status == "observed"))

  expect_warning(
    whep::build_gridded_crop_yield(
      areas,
      prod,
      unit_idx,
      method = "uniform_national"
    ),
    class = "whep_gridded_yield_unused_index"
  )
})

test_that("zero-area cells, zero-production groups, and empty inputs work", {
  areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~cell_area_ha,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             0,
    -1.25, 41.75, "ESP-1800-2025", 2010L, 15L,             500,
     2.25, 48.75, "FRA-1919-2025", 2010L, 15L,             0,
     0.75, 47.25, "FRA-1919-2025", 2010L, 56L,             200
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2010L, 15L,             2000,
    "FRA-1919-2025", 2010L, 15L,             0,
    "FRA-1919-2025", 2010L, 56L,             0
  )
  idx <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~yield_index,
    -3.75, 40.25, 15L,             4.0,
    -1.25, 41.75, 15L,             0.8,
     2.25, 48.75, 15L,             1.0,
     0.75, 47.25, 56L,             1.2
  )

  out <- whep::build_gridded_crop_yield(areas, prod, idx)
  expect_equal(out$yield_t_ha, c(0, 4.0, 0, 0), tolerance = 1e-12)
  expect_equal(out$production_t, c(0, 2000, 0, 0), tolerance = 1e-12)

  # Positive production on zero total gridded area must abort loudly.
  prod_bad <- dplyr::mutate(
    prod,
    production_t = dplyr::if_else(
      .data$polity_code == "FRA-1919-2025" & .data$item_prod_code == 15L,
      500,
      .data$production_t
    )
  )
  expect_error(
    whep::build_gridded_crop_yield(areas, prod_bad, idx),
    class = "whep_gridded_yield_zero_area"
  )
  expect_error(
    whep::build_gridded_crop_yield(
      areas,
      prod_bad,
      method = "uniform_national"
    ),
    class = "whep_gridded_yield_zero_area"
  )

  # Empty gridded_areas returns typed 0-row tibble matching output schema.
  empty_wide <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    year = integer(),
    item_prod_code = integer(),
    rainfed_ha = numeric(),
    irrigated_ha = numeric()
  )
  empty_res <- whep::build_gridded_crop_yield(
    empty_wide,
    prod,
    method = "uniform_national"
  )
  expect_s3_class(empty_res, "tbl_df")
  expect_equal(nrow(empty_res), 0L)
  expect_true(all(
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "item_prod_code",
      "rainfed_ha",
      "irrigated_ha",
      "cell_area_ha",
      "yield_t_ha",
      "production_t",
      "yield_index_raw",
      "yield_index_used",
      "renorm_factor",
      "index_status",
      "method_crop_yield"
    ) %in%
      names(empty_res)
  ))
})

test_that("invalid arguments and broken schemas abort with classed errors", {
  areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~cell_area_ha,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             500
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2010L, 15L,             1500
  )
  idx <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~yield_index,
    -3.75, 40.25, 15L,             1.0
  )

  expect_error(
    whep::build_gridded_crop_yield(areas, prod, method = "bogus"),
    class = "rlang_error"
  )
  expect_error(
    whep::build_gridded_crop_yield(
      areas,
      prod,
      spatial_yield_index = NULL,
      method = "index_renormalized"
    ),
    class = "whep_gridded_yield_missing_index"
  )
  expect_error(
    whep::build_gridded_crop_yield(areas, prod, idx, index_bounds = c(0, 5)),
    class = "whep_gridded_yield_bounds"
  )
  expect_error(
    whep::build_gridded_crop_yield(areas, prod, idx, index_bounds = c(5, 1)),
    class = "whep_gridded_yield_bounds"
  )
  expect_error(
    whep::build_gridded_crop_yield(areas, prod, idx, index_bounds = 1),
    class = "whep_gridded_yield_bounds"
  )

  # Legacy area_code without polity_code is refused (Policy 11).
  legacy_areas <- dplyr::rename(areas, area_code = "polity_code")
  expect_error(
    whep::build_gridded_crop_yield(legacy_areas, prod, idx),
    class = "whep_gridded_yield_schema"
  )

  # Incomplete or ambiguous area schemas are refused.
  half_wide <- dplyr::mutate(
    dplyr::select(areas, -"cell_area_ha"),
    rainfed_ha = 500
  )
  expect_error(
    whep::build_gridded_crop_yield(half_wide, prod, idx),
    class = "whep_gridded_yield_schema"
  )
  both_areas <- dplyr::mutate(areas, rainfed_ha = 300, irrigated_ha = 200)
  expect_error(
    whep::build_gridded_crop_yield(both_areas, prod, idx),
    class = "whep_gridded_yield_schema"
  )

  # Polity-keyed index without year is refused.
  bad_idx_pol <- dplyr::mutate(idx, polity_code = "ESP-1800-2025")
  expect_error(
    whep::build_gridded_crop_yield(areas, prod, bad_idx_pol),
    class = "whep_gridded_yield_schema"
  )

  # Regime-keyed index against non-regime single-area table is refused.
  bad_idx_reg <- dplyr::mutate(idx, regime = "rainfed")
  expect_error(
    whep::build_gridded_crop_yield(areas, prod, bad_idx_reg),
    class = "whep_gridded_yield_schema"
  )

  # Negative / non-finite measures and non-whole years are refused.
  expect_error(
    whep::build_gridded_crop_yield(
      dplyr::mutate(areas, cell_area_ha = -10),
      prod,
      idx
    ),
    class = "whep_gridded_yield_measure"
  )
  expect_error(
    whep::build_gridded_crop_yield(
      areas,
      dplyr::mutate(prod, production_t = -5),
      idx
    ),
    class = "whep_gridded_yield_measure"
  )
  expect_error(
    whep::build_gridded_crop_yield(
      dplyr::mutate(areas, year = 2010.5),
      prod,
      idx
    ),
    class = "whep_gridded_yield_measure"
  )

  # Duplicates and missing national production abort loudly.
  expect_error(
    whep::build_gridded_crop_yield(dplyr::bind_rows(areas, areas), prod, idx),
    class = "whep_gridded_yield_duplicate"
  )
  expect_error(
    whep::build_gridded_crop_yield(areas, dplyr::bind_rows(prod, prod), idx),
    class = "whep_gridded_yield_duplicate"
  )
  expect_error(
    whep::build_gridded_crop_yield(areas, prod, dplyr::bind_rows(idx, idx)),
    class = "whep_gridded_yield_duplicate"
  )
  expect_error(
    whep::build_gridded_crop_yield(areas, prod[0L, ], idx),
    class = "whep_gridded_yield_missing_prod"
  )
})

test_that("output satisfies pointblank column and value invariants", {
  testthat::skip_if_not_installed("pointblank")

  areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~rainfed_ha,
    ~irrigated_ha,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             800, 200,
    -1.25, 41.75, "ESP-1800-2025", 2010L, 15L,             500, 500
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2010L, 15L,             6000
  )
  idx <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~yield_index,
    -3.75, 40.25, 15L,             0.8,
    -1.25, 41.75, 15L,             1.2
  )

  out <- whep::build_gridded_crop_yield(areas, prod, idx)

  pointblank::expect_col_exists(
    out,
    columns = c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "item_prod_code",
      "cell_area_ha",
      "yield_t_ha",
      "production_t",
      "yield_index_raw",
      "yield_index_used",
      "renorm_factor",
      "index_status",
      "method_crop_yield"
    )
  )
  pointblank::expect_col_vals_not_null(
    out,
    columns = c(
      "polity_code",
      "year",
      "item_prod_code",
      "cell_area_ha",
      "yield_t_ha",
      "production_t",
      "yield_index_used",
      "renorm_factor",
      "index_status",
      "method_crop_yield"
    )
  )
  pointblank::expect_col_vals_gte(
    out,
    columns = c("cell_area_ha", "yield_t_ha", "production_t"),
    value = 0
  )
  pointblank::expect_col_vals_in_set(
    out,
    columns = "method_crop_yield",
    set = c("index_renormalized", "uniform_national")
  )
  pointblank::expect_col_vals_in_set(
    out,
    columns = "index_status",
    set = c(
      "observed",
      "clipped_low",
      "clipped_high",
      "missing_fallback_mean",
      "all_missing_uniform",
      "uniform"
    )
  )
})

testthat::test_that("build_gridded_crop_yield carries restricted access without selfref", {
  areas <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    -3.75, 40.25, "ESP-1800-2025", 2010L, 15L,             800,         200,
    -1.25, 41.75, "ESP-1800-2025", 2010L, 15L,             500,         500
  )
  prod <- tibble::tribble(
    ~polity_code,    ~year, ~item_prod_code, ~production_t,
    "ESP-1800-2025", 2010L, 15L,             6000
  )
  idx <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~yield_index,
    -3.75, 40.25, 15L,             0.8,
    -1.25, 41.75, 15L,             NA_real_
  )
  areas_res <- whep::whep_carry_access(
    dplyr::mutate(areas, data_access = "restricted")
  )
  prod_res <- whep::whep_carry_access(
    dplyr::mutate(prod, data_access = "restricted")
  )
  idx_res <- whep::whep_carry_access(
    dplyr::mutate(idx, data_access = "restricted")
  )

  out_a <- whep::build_gridded_crop_yield(areas_res, prod, idx)
  out_p <- whep::build_gridded_crop_yield(areas, prod_res, idx)
  out_i <- whep::build_gridded_crop_yield(areas, prod, idx_res)
  out_u <- whep::build_gridded_crop_yield(
    areas_res,
    prod,
    method = "uniform_national"
  )
  out_empty <- whep::build_gridded_crop_yield(areas_res[0L, ], prod, idx)

  for (res in list(out_a, out_p, out_i, out_u, out_empty)) {
    testthat::expect_identical(whep::whep_data_access(res), "restricted")
    testthat::expect_null(attr(res, ".internal.selfref"))
    testthat::expect_s3_class(res, "tbl_df")
  }
  testthat::expect_equal(sum(out_a$production_t), 6000, tolerance = 1e-12)
})
