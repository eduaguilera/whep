# Offline physical, algebraic, and contract invariant tests complementing:
# - LUH2 land area repair and land/water/ice territory conservation:
#   build_production, admin_shares_seam, polycell_support, polycell_layers,
#   absent_input, and luh2_landuse.
# - Irrigation preparation and spatial allocation:
#   prepare_spatialize_all irrigation helpers, spatialize allocation engine,
#   and spatialize_irrig_rf ratio mapping.
# - EarthStat mapping and crop pattern pooling:
#   earthstat_mapping.csv, cft_mapping, pattern group sharing, underflow
#   flooring, soil_carbon_fodder layers, and fertilizer crosswalks.

.source_prepare_spatialize()

# ---- Local fixture builders (imports-only, 100% offline) ---------------------

.luh2_collapse_fixture <- function() {
  tibble::tribble(
    ~area_code, ~area,     ~year, ~Land_Use, ~Area_Mha,
    109L,       "Jamaica", 1899L, "c3ann",   0.010,
    109L,       "Jamaica", 1900L, "c3ann",   1e-10,
    109L,       "Jamaica", 1901L, "c3ann",   0.014,
    109L,       "Jamaica", 1899L, "c3per",   0.020,
    109L,       "Jamaica", 1900L, "c3per",   1e-10,
    109L,       "Jamaica", 1901L, "c3per",   0.026,
    109L,       "Jamaica", 1899L, "c4ann",   0.008,
    109L,       "Jamaica", 1900L, "c4ann",   0.0,
    109L,       "Jamaica", 1901L, "c4ann",   0.012,
    109L,       "Jamaica", 1899L, "c4per",   0.004,
    109L,       "Jamaica", 1900L, "c4per",   0.0,
    109L,       "Jamaica", 1901L, "c4per",   0.006,
    109L,       "Jamaica", 1899L, "c3nfx",   0.006,
    109L,       "Jamaica", 1900L, "c3nfx",   1e-12,
    109L,       "Jamaica", 1901L, "c3nfx",   0.010,
    109L,       "Jamaica", 1899L, "pastr",   0.080,
    109L,       "Jamaica", 1900L, "pastr",   0.081,
    109L,       "Jamaica", 1901L, "pastr",   0.082,
    109L,       "Jamaica", 1899L, "range",   0.050,
    109L,       "Jamaica", 1900L, "range",   0.051,
    109L,       "Jamaica", 1901L, "range",   0.052,
    109L,       "Jamaica", 1899L, "primf",   0.300,
    109L,       "Jamaica", 1900L, "primf",   0.299,
    109L,       "Jamaica", 1901L, "primf",   0.298,
    109L,       "Jamaica", 1899L, "secdf",   0.120,
    109L,       "Jamaica", 1900L, "secdf",   0.121,
    109L,       "Jamaica", 1901L, "secdf",   0.122,
    109L,       "Jamaica", 1899L, "primn",   0.040,
    109L,       "Jamaica", 1900L, "primn",   0.040,
    109L,       "Jamaica", 1901L, "primn",   0.040,
    109L,       "Jamaica", 1899L, "secdn",   0.030,
    109L,       "Jamaica", 1900L, "secdn",   0.031,
    109L,       "Jamaica", 1901L, "secdn",   0.032,
    109L,       "Jamaica", 1899L, "urban",   0.005,
    109L,       "Jamaica", 1900L, "urban",   0.006,
    109L,       "Jamaica", 1901L, "urban",   0.007
  )
}

.pcs_pieces_fixture <- function() {
  tibble::tribble(
    ~cell_id, ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year,
    ~cell_area_ha, ~polity_area_ha, ~ice_area_ha, ~polygon_status,
    ~coverage_status, ~support_role, ~area_engine,
    1L, -3.25, 40.25, "ESP-1978-2025", 1978L, 2025L,
    240000, 200000, 10000, "matched",
    "covered", "partition", "s2",
    2L,  1.25, 42.25, "ESP-1978-2025", 1978L, 2025L,
    220000, 120000,  5000, "matched",
    "covered", "partition", "s2",
    2L,  1.25, 42.25, "FRA-1958-2025", 1978L, 2025L,
    220000,  80000,  2000, "matched",
    "covered", "partition", "s2",
    3L, -42.25, 72.25, "GRL-1979-2025", 1979L, 2025L,
    100000,  90000, 90000 + 1e-9, "matched",
    "covered", "partition", "s2",
    4L, 10.25, 46.25, "CHE-1800-2025", 1800L, 2025L,
    200000,  50000, 10000, "matched",
    "covered", "partition", "s2"
  )
}

.pcs_water_fixture <- function() {
  tibble::tribble(
    ~lon,   ~lat,  ~water_frac,
    -3.25,  40.25, 0.05,
    1.25,   42.25, 0.10,
    -42.25, 72.25, 0.08,
    10.25,  46.25, 0.30
  )
}

.luh2_states_fixture <- function() {
  states <- c(
    "c3ann",
    "c4ann",
    "c3per",
    "c4per",
    "c3nfx",
    "pastr",
    "range",
    "primf",
    "secdf",
    "primn",
    "secdn",
    "urban"
  )
  f_a <- c(
    0.12,
    0.04,
    0.03,
    0.01,
    0.05,
    0.15,
    0.10,
    0.20,
    0.10,
    0.05,
    0.10,
    0.05
  )
  f_b <- c(
    0.05,
    0.02,
    0.02,
    0.01,
    0.00,
    0.10,
    0.10,
    0.30,
    0.15,
    0.10,
    0.10,
    0.05
  )
  grid <- tidyr::expand_grid(
    tibble::tibble(lon = c(-3.25, 1.25), lat = c(40.25, 42.25)),
    year = c(1999L, 2000L)
  )
  purrr::pmap_dfr(grid, function(lon, lat, year) {
    frac <- if (lon < 0) f_a else f_b
    tibble::tibble(
      lon = lon,
      lat = lat,
      year = year,
      land_use = states,
      fraction = frac
    )
  })
}

.luh2_border_grid_fixture <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac, ~cell_area_ha,
    ~land_area_ha,
    -3.25, 40.25, "ESP-1978-2025", 1.0, whep:::.cell_area_ha_lat(40.25),
    180000,
    1.25,  42.25, "ESP-1978-2025", 0.6, whep:::.cell_area_ha_lat(42.25),
    115000,
    1.25,  42.25, "FRA-1958-2025", 0.4, whep:::.cell_area_ha_lat(42.25),
    78000
  )
}

.extdata_path <- function(file_name) {
  path <- system.file("extdata", file_name, package = "whep")
  if (!nzchar(path) || !file.exists(path)) {
    path <- testthat::test_path("..", "..", "inst", "extdata", file_name)
  }
  path
}

.read_earthstat_csv_raw <- function() {
  path <- .extdata_path("earthstat_mapping.csv")
  testthat::skip_if_not(nzchar(path) && file.exists(path))
  utils::read.csv(path, stringsAsFactors = FALSE, na.strings = character())
}

# ==============================================================================
# SECTION 1: LUH2 LAND AREA REPAIR, TERRITORY CONSERVATION & SILENT-ZERO GUARDS
# ==============================================================================

testthat::test_that(".fix_luh2_crop_collapse repairs crops, keeps rest", {
  fixture <- .luh2_collapse_fixture()
  crop_vars <- c("c3ann", "c3per", "c4ann", "c4per", "c3nfx")
  non_crop_vars <- setdiff(unique(fixture$Land_Use), crop_vars)

  out <- suppressMessages(whep:::.fix_luh2_crop_collapse(fixture))

  testthat::expect_identical(nrow(out), nrow(fixture))
  testthat::expect_identical(names(out), names(fixture))
  testthat::expect_true(all(is.finite(out$Area_Mha)))
  testthat::expect_true(all(out$Area_Mha >= 0))

  # Every cropland state at collapsed year 1900 equals exact mean of 1899 & 1901
  for (lu in crop_vars) {
    v_prev <- fixture$Area_Mha[fixture$year == 1899L & fixture$Land_Use == lu]
    v_next <- fixture$Area_Mha[fixture$year == 1901L & fixture$Land_Use == lu]
    v_rep <- out$Area_Mha[out$year == 1900L & out$Land_Use == lu]
    testthat::expect_equal(v_rep, (v_prev + v_next) / 2, tolerance = 1e-12)
  }

  # Total repaired cropland equals exact mean of adjacent cropland totals
  tot_1899 <- sum(fixture$Area_Mha[
    fixture$year == 1899L & fixture$Land_Use %in% crop_vars
  ])
  tot_1901 <- sum(fixture$Area_Mha[
    fixture$year == 1901L & fixture$Land_Use %in% crop_vars
  ])
  tot_1900_out <- sum(out$Area_Mha[
    out$year == 1900L & out$Land_Use %in% crop_vars
  ])
  testthat::expect_equal(
    tot_1900_out,
    (tot_1899 + tot_1901) / 2,
    tolerance = 1e-12
  )

  # All 7 non-cropland states and all neighbor years are strictly unchanged
  non_crop_in <- fixture[fixture$Land_Use %in% non_crop_vars, ]
  non_crop_out <- out[out$Land_Use %in% non_crop_vars, ]
  testthat::expect_identical(non_crop_out$Area_Mha, non_crop_in$Area_Mha)

  nbr_in <- fixture[fixture$year != 1900L, ]
  nbr_out <- out[out$year != 1900L, ]
  testthat::expect_identical(nbr_out$Area_Mha, nbr_in$Area_Mha)
})

testthat::test_that(".fix_luh2_crop_collapse is idempotent on replay", {
  fixture <- .luh2_collapse_fixture()

  testthat::expect_message(
    pass1 <- whep:::.fix_luh2_crop_collapse(fixture),
    "Repaired 1 isolated LUH2 cropland collapse"
  )

  # Second pass performs zero repairs and emits no repair message
  testthat::expect_no_message(
    pass2 <- whep:::.fix_luh2_crop_collapse(pass1)
  )
  testthat::expect_identical(pass2, pass1)
})

testthat::test_that(".fix_luh2_crop_collapse obeys threshold/gap rules", {
  # 1. Exact collapse_ratio boundary (strict `<`, not `<=`):
  # Neighbor mean is 0.10 Mha, so 2 percent threshold sits at 0.002 Mha.
  at_ratio <- tibble::tribble(
    ~area_code, ~area,     ~year, ~Land_Use, ~Area_Mha,
    109L,       "Jamaica", 1899L, "c3ann",   0.100,
    109L,       "Jamaica", 1900L, "c3ann",   0.002,
    109L,       "Jamaica", 1901L, "c3ann",   0.100
  )
  testthat::expect_no_message(
    out_at <- whep:::.fix_luh2_crop_collapse(at_ratio, collapse_ratio = 0.02)
  )
  testthat::expect_equal(out_at$Area_Mha[2L], 0.002, tolerance = 1e-12)

  below_ratio <- at_ratio
  below_ratio$Area_Mha[2L] <- 0.001999
  out_below <- suppressMessages(
    whep:::.fix_luh2_crop_collapse(below_ratio, collapse_ratio = 0.02)
  )
  testthat::expect_equal(out_below$Area_Mha[2L], 0.100, tolerance = 1e-12)

  # 2. Exact min_neighbor_mha boundary: either neighbor <= 0.001 prevents repair
  small_left <- tibble::tribble(
    ~area_code, ~area,     ~year, ~Land_Use, ~Area_Mha,
    109L,       "Jamaica", 1899L, "c3ann",   0.001,
    109L,       "Jamaica", 1900L, "c3ann",   0.000,
    109L,       "Jamaica", 1901L, "c3ann",   0.100
  )
  out_small_l <- whep:::.fix_luh2_crop_collapse(
    small_left,
    min_neighbor_mha = 0.001
  )
  testthat::expect_equal(out_small_l$Area_Mha[2L], 0.000)

  small_right <- small_left
  small_right$Area_Mha <- c(0.100, 0.000, 0.001)
  out_small_r <- whep:::.fix_luh2_crop_collapse(
    small_right,
    min_neighbor_mha = 0.001
  )
  testthat::expect_equal(out_small_r$Area_Mha[2L], 0.000)

  # 3. Non-consecutive years (gap in year sequence) must NOT be interpolated
  gapped <- tibble::tribble(
    ~area_code, ~area,     ~year, ~Land_Use, ~Area_Mha,
    109L,       "Jamaica", 1898L, "c3ann",   0.100,
    109L,       "Jamaica", 1900L, "c3ann",   0.000,
    109L,       "Jamaica", 1901L, "c3ann",   0.100
  )
  out_gapped <- whep:::.fix_luh2_crop_collapse(gapped)
  testthat::expect_equal(out_gapped$Area_Mha[2L], 0.000)

  # 4. Consecutive 2-year collapse is NOT isolated -> left untouched
  two_yr <- tibble::tribble(
    ~area_code, ~area,     ~year, ~Land_Use, ~Area_Mha,
    109L,       "Jamaica", 1899L, "c3ann",   0.100,
    109L,       "Jamaica", 1900L, "c3ann",   0.000,
    109L,       "Jamaica", 1901L, "c3ann",   0.000,
    109L,       "Jamaica", 1902L, "c3ann",   0.100
  )
  out_two <- whep:::.fix_luh2_crop_collapse(two_yr)
  testthat::expect_equal(out_two$Area_Mha[c(2L, 3L)], c(0.000, 0.000))

  # 5. Endpoint zero years (first or last year) never altered
  endpoints <- tibble::tribble(
    ~area_code, ~area,     ~year, ~Land_Use, ~Area_Mha,
    109L,       "Jamaica", 1899L, "c3ann",   0.000,
    109L,       "Jamaica", 1900L, "c3ann",   0.100,
    109L,       "Jamaica", 1901L, "c3ann",   0.000
  )
  out_ep <- whep:::.fix_luh2_crop_collapse(endpoints)
  testthat::expect_equal(out_ep$Area_Mha, c(0.000, 0.100, 0.000))

  # 6. Multi-polity isolation + one-sided NA state value on collapsed year
  multi <- tibble::tribble(
    ~polity_code,    ~area,    ~year, ~Land_Use, ~Area_Mha,
    "ESP-1978-2025", "Spain",  1999L, "c3ann",   10.0,
    "ESP-1978-2025", "Spain",  2000L, "c3ann",   0.0,
    "ESP-1978-2025", "Spain",  2001L, "c3ann",   12.0,
    "ESP-1978-2025", "Spain",  1999L, "c3per",   4.0,
    "ESP-1978-2025", "Spain",  2000L, "c3per",   0.0,
    "ESP-1978-2025", "Spain",  2001L, "c3per",   NA_real_,
    "FRA-1958-2025", "France", 1999L, "c3ann",   8.0,
    "FRA-1958-2025", "France", 2000L, "c3ann",   7.5,
    "FRA-1958-2025", "France", 2001L, "c3ann",   8.2
  )
  out_multi <- suppressMessages(whep:::.fix_luh2_crop_collapse(multi))
  testthat::expect_equal(
    out_multi$Area_Mha[
      out_multi$polity_code == "ESP-1978-2025" &
        out_multi$year == 2000L &
        out_multi$Land_Use == "c3ann"
    ],
    11.0,
    tolerance = 1e-12
  )
  # One-sided NA falls back to surviving neighbor mean (4.0) and stays >= 0
  testthat::expect_equal(
    out_multi$Area_Mha[
      out_multi$polity_code == "ESP-1978-2025" &
        out_multi$year == 2000L &
        out_multi$Land_Use == "c3per"
    ],
    4.0,
    tolerance = 1e-12
  )
  # France is untouched
  testthat::expect_equal(
    out_multi$Area_Mha[out_multi$polity_code == "FRA-1958-2025"],
    c(8.0, 7.5, 8.2)
  )
})

testthat::test_that(".fix_luh2_crop_collapse handles schema/0-row/dt", {
  # Missing geo key or required column returns input unchanged without crashing
  no_geo <- tibble::tibble(
    area = "Jamaica",
    year = 1900L,
    Land_Use = "c3ann",
    Area_Mha = 0
  )
  testthat::expect_identical(whep:::.fix_luh2_crop_collapse(no_geo), no_geo)

  no_area_col <- tibble::tibble(
    area_code = 109L,
    year = 1900L,
    Land_Use = "c3ann",
    Area_Mha = 0
  )
  testthat::expect_identical(
    whep:::.fix_luh2_crop_collapse(no_area_col),
    no_area_col
  )

  no_val_col <- tibble::tibble(
    area_code = 109L,
    area = "Jamaica",
    year = 1900L,
    Land_Use = "c3ann"
  )
  testthat::expect_identical(
    whep:::.fix_luh2_crop_collapse(no_val_col),
    no_val_col
  )

  # 0-row typed input returns 0-row tibble
  empty <- .luh2_collapse_fixture()[0L, ]
  out_empty <- whep:::.fix_luh2_crop_collapse(empty)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(names(out_empty), names(empty))

  # data.table input preserves data.table class and column order
  dt_in <- data.table::as.data.table(.luh2_collapse_fixture())
  dt_out <- suppressMessages(whep:::.fix_luh2_crop_collapse(dt_in))
  testthat::expect_true(data.table::is.data.table(dt_out))
  testthat::expect_identical(names(dt_out), names(dt_in))
  testthat::expect_true(all(dt_out$Area_Mha >= 0))
})

testthat::test_that(".repair_extent_collapse is idempotent and local", {
  ext <- tibble::tribble(
    ~polity_code,    ~level_polity_code, ~year, ~extent_ha,
    "ESP-1978-2025", "ESP-AN",           1999L, 1000,
    "ESP-1978-2025", "ESP-AN",           2000L, 5,
    "ESP-1978-2025", "ESP-AN",           2001L, 1200,
    "ESP-1978-2025", "ESP-AR",           1999L, 500,
    "ESP-1978-2025", "ESP-AR",           2000L, 480,
    "ESP-1978-2025", "ESP-AR",           2001L, 0
  )

  res1 <- whep:::.repair_extent_collapse(
    ext,
    collapse_ratio = 0.02,
    min_neighbour_ha = 100
  )
  testthat::expect_identical(nrow(res1$diag), 1L)
  testthat::expect_identical(res1$diag$diagnostic, "extent_jump_repaired")
  testthat::expect_identical(res1$diag$detail, "adjacent-year mean")
  testthat::expect_true(all(res1$extent$extent_ha >= 0))
  testthat::expect_equal(
    res1$extent$extent_ha[
      res1$extent$level_polity_code == "ESP-AN" & res1$extent$year == 2000L
    ],
    1100,
    tolerance = 1e-12
  )
  # ESP-AR 2001 is an endpoint of its unit group -> untouched (no bleed)
  testthat::expect_equal(
    res1$extent$extent_ha[
      res1$extent$level_polity_code == "ESP-AR" & res1$extent$year == 2001L
    ],
    0
  )

  # Idempotence on second pass
  res2 <- whep:::.repair_extent_collapse(
    res1$extent,
    collapse_ratio = 0.02,
    min_neighbour_ha = 100
  )
  testthat::expect_identical(res2$extent, res1$extent)
  testthat::expect_identical(nrow(res2$diag), 0L)

  # 0-row and 1-row inputs
  res0 <- whep:::.repair_extent_collapse(ext[0L, ], 0.02, 100)
  testthat::expect_identical(nrow(res0$extent), 0L)
  testthat::expect_identical(nrow(res0$diag), 0L)

  res_one <- whep:::.repair_extent_collapse(ext[1L, ], 0.02, 100)
  testthat::expect_identical(nrow(res_one$extent), 1L)
  testthat::expect_identical(nrow(res_one$diag), 0L)
})

testthat::test_that(".attribute_dependency_land conserves land & C", {
  known <- whep:::.current_area_lookup(include_unmapped = FALSE)$area_iso3c
  raw <- data.table::as.data.table(tibble::tribble(
    ~iso3c, ~year, ~Land_Use, ~Area_Mha, ~C_stock_Tg,
    "GBR",  2000L, "c3ann",   4.000,     40.00,
    "JEY",  2000L, "c3ann",   0.005,      0.05,
    "GGY",  2000L, "c3ann",   0.003,      0.03,
    "IMN",  2000L, "pastr",   0.040,      0.40,
    "FIN",  2000L, "primf",  20.000,    200.00,
    "ALA",  2000L, "primf",   0.100,      1.00,
    "FRA",  2000L, "c3ann",  15.000,    150.00,
    "BLM",  2000L, "c3ann",   0.002,      0.02,
    "NLD",  2000L, "pastr",   1.000,     10.00,
    "SXM",  2000L, "pastr",   0.001,      0.01,
    "-99",  2000L, "primf",   7.000,     70.00
  ))

  out1 <- suppressMessages(
    whep:::.attribute_dependency_land(raw, known_iso3 = known)
  )

  # Exact total Area_Mha and C_stock_Tg conservation
  testthat::expect_equal(
    sum(out1$Area_Mha),
    sum(raw$Area_Mha),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(out1$C_stock_Tg),
    sum(raw$C_stock_Tg),
    tolerance = 1e-12
  )
  testthat::expect_true(all(out1$Area_Mha >= 0))
  testthat::expect_true(all(out1$C_stock_Tg >= 0))

  # Key uniqueness: one row per (iso3c, year, Land_Use)
  testthat::expect_identical(
    anyDuplicated(out1[, c("iso3c", "year", "Land_Use"), with = FALSE]),
    0L
  )

  # Idempotence: second pass changes nothing and emits no message
  testthat::expect_no_message(
    out2 <- whep:::.attribute_dependency_land(out1, known_iso3 = known)
  )
  testthat::expect_identical(out2, out1)
})

testthat::test_that("polycell assembly conserves land + water + ice", {
  pieces <- .pcs_pieces_fixture()
  water <- .pcs_water_fixture()

  with_water <- whep:::.pcs_add_water(pieces, water)
  finalized <- whep:::.pcs_finalize(
    with_water,
    geometry_source = "test_geom",
    data = list(luh2 = structure(list(), luh2_vintage = "v2h")),
    layers = whep:::.pcs_layers_supplied(water, ice_union = TRUE)
  )

  # Non-negativity of all area terms, even on float-overshoot ice row (cell 3)
  testthat::expect_true(all(finalized$polity_area_ha >= 0))
  testthat::expect_true(all(finalized$land_area_ha >= 0))
  testthat::expect_true(all(finalized$inland_water_ha >= 0))
  testthat::expect_true(all(finalized$ice_area_ha >= 0))
  testthat::expect_true(all(finalized$water_excess_ha >= 0))

  # Exact land + water + ice == polity_area_ha conservation (to float64 noise)
  reconstructed <- finalized$land_area_ha +
    finalized$inland_water_ha +
    finalized$ice_area_ha
  testthat::expect_equal(
    reconstructed,
    finalized$polity_area_ha,
    tolerance = 1e-8
  )

  # Split border cell (cell 2): pro-rata water across ESP (120k) & FRA (80k)
  # sums to water_frac * cell_area_ha = 0.10 * 220000 = 22000 ha
  c2 <- finalized[finalized$cell_id == 2L, ]
  testthat::expect_equal(
    sum(c2$inland_water_ha + c2$water_excess_ha),
    0.10 * 220000,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    c2$inland_water_ha[c2$polity_code == "ESP-1978-2025"],
    22000 * (120000 / 200000),
    tolerance = 1e-9
  )
  testthat::expect_equal(
    c2$inland_water_ha[c2$polity_code == "FRA-1958-2025"],
    22000 * (80000 / 200000),
    tolerance = 1e-9
  )

  # Fully glaciated cell (cell 3): ice >= polity_area_ha -> inland_water == 0,
  # land == 0, all pro-rata water booked as water_excess_ha
  c3 <- finalized[finalized$cell_id == 3L, ]
  testthat::expect_equal(c3$inland_water_ha, 0)
  testthat::expect_equal(c3$land_area_ha, 0)
  testthat::expect_equal(c3$water_excess_ha, 0.08 * 100000, tolerance = 1e-9)
  testthat::expect_identical(c3$split_method, "polygon_intersection")

  # Water exceeding headroom (cell 4): water_pro_rata = 0.30 * 200000 = 60000,
  # headroom = 50000 - 10000 = 40000 -> capped at 40000, excess = 20000, land=0
  c4 <- finalized[finalized$cell_id == 4L, ]
  testthat::expect_equal(c4$inland_water_ha, 40000, tolerance = 1e-9)
  testthat::expect_equal(c4$water_excess_ha, 20000, tolerance = 1e-9)
  testthat::expect_equal(c4$land_area_ha, 0)
  testthat::expect_identical(
    c4$split_method,
    "polygon_intersection+water_pro_rata"
  )

  # Provenance stamp records both layers
  testthat::expect_true(all(finalized$layers_supplied == "ice,water"))

  # Overlap-layer polity in the same epoch does not dilute partition water
  # pro-rata shares; a distinct epoch on the same cell is computed independently
  pieces_ov <- dplyr::bind_rows(
    pieces[pieces$cell_id == 2L, ],
    tibble::tribble(
      ~cell_id, ~lon, ~lat, ~polity_code, ~start_year, ~end_year,
      ~cell_area_ha, ~polity_area_ha, ~ice_area_ha, ~polygon_status,
      ~coverage_status, ~support_role, ~area_engine,
      2L, 1.25, 42.25, "EUR-1958-2025", 1978L, 2025L,
      220000, 200000, 7000, "matched",
      "covered", "overlap", "s2",
      2L, 1.25, 42.25, "FRA-1958-2025", 1958L, 1978L,
      220000, 200000, 2000, "matched",
      "covered", "partition", "s2"
    )
  )
  w_ov <- whep:::.pcs_add_water(pieces_ov, water[water$lon == 1.25, ])
  part_1978 <- w_ov[
    w_ov$support_role == "partition" & w_ov$start_year == 1978L,
  ]
  testthat::expect_equal(
    sum(part_1978$inland_water_ha),
    22000,
    tolerance = 1e-9
  )
  part_1958 <- w_ov[
    w_ov$support_role == "partition" & w_ov$start_year == 1958L,
  ]
  testthat::expect_equal(part_1958$inland_water_ha, 22000, tolerance = 1e-9)

  testthat::skip_if_not_installed("pointblank")
  finalized |>
    pointblank::expect_col_exists(c(
      "polycell_id",
      "polity_area_ha",
      "land_area_ha",
      "inland_water_ha",
      "ice_area_ha",
      "layers_supplied"
    )) |>
    pointblank::expect_col_vals_gte(
      c("polity_area_ha", "land_area_ha", "inland_water_ha", "ice_area_ha"),
      0
    ) |>
    pointblank::expect_col_vals_not_null(c(
      "polycell_id",
      "polity_area_ha",
      "land_area_ha",
      "inland_water_ha",
      "ice_area_ha",
      "layers_supplied"
    ))
})

testthat::test_that("absent or zero water/ice warn on build, abort read", {
  pieces <- .pcs_pieces_fixture()
  pieces$ice_area_ha <- 0

  # NULL or 0-row water layer emits whep_polycell_absent_water warning
  testthat::expect_warning(
    no_water <- whep:::.pcs_add_water(pieces, water = NULL),
    class = "whep_polycell_absent_water"
  )
  testthat::expect_true(all(no_water$inland_water_ha == 0))
  testthat::expect_true(all(no_water$water_excess_ha == 0))

  empty_water <- .pcs_water_fixture()[0L, ]
  testthat::expect_warning(
    zero_row_water <- whep:::.pcs_add_water(pieces, water = empty_water),
    class = "whep_polycell_absent_water"
  )
  testthat::expect_true(all(zero_row_water$inland_water_ha == 0))

  # Missing required column in water layer aborts loudly
  bad_water <- dplyr::select(.pcs_water_fixture(), -"water_frac")
  testthat::expect_error(
    whep:::.pcs_add_water(pieces, water = bad_water),
    "water_frac"
  )

  # Float-drift / unmatched water footprint warns when <= 50% of cells match
  drifted_water <- tibble::tribble(
    ~lon,              ~lat,  ~water_frac,
    -3.24999999999994, 40.25, 0.05,
    1.25000000000006,  42.25, 0.10
  )
  testthat::expect_warning(
    whep:::.pcs_add_water(pieces, water = drifted_water),
    "matches 0 of 4"
  )

  # Even when polity_area_ha == land + water + ice holds to 0 residual,
  # a zero-filled support MUST fail `.check_polycell_layers()`
  zero_filled <- whep:::.pcs_finalize(
    no_water,
    geometry_source = "test_geom",
    data = list(),
    layers = whep:::.pcs_layers_supplied(NULL, NULL)
  )
  testthat::expect_equal(
    zero_filled$land_area_ha +
      zero_filled$inland_water_ha +
      zero_filled$ice_area_ha,
    zero_filled$polity_area_ha,
    tolerance = 1e-12
  )
  testthat::expect_identical(unique(zero_filled$layers_supplied), "none")
  testthat::expect_setequal(
    whep:::.polycell_missing_layers(zero_filled),
    c("inland water", "ice")
  )
  testthat::expect_error(
    whep:::.check_polycell_layers(zero_filled, TRUE, "zero_pin"),
    class = "whep_polycell_absent_layers"
  )

  # Pre-stamp legacy support (no layers_supplied column): identically zero
  # water OR ice aborts with whep_polycell_absent_layers
  legacy_no_stamp <- dplyr::select(zero_filled, -"layers_supplied")
  testthat::expect_error(
    whep:::.check_polycell_layers(legacy_no_stamp, TRUE, "legacy_pin"),
    class = "whep_polycell_absent_layers"
  )

  # Only ice zero-filled while water > 0 still aborts naming ice
  only_water <- legacy_no_stamp
  only_water$inland_water_ha <- c(100, 0, 0, 0, 0)
  testthat::expect_identical(whep:::.polycell_missing_layers(only_water), "ice")
  testthat::expect_error(
    whep:::.check_polycell_layers(only_water, TRUE, "no_ice_pin"),
    class = "whep_polycell_absent_layers"
  )

  # Stamp-first precedence: layers_supplied == "water" aborts even if ice > 0
  forged_nums <- zero_filled
  forged_nums$inland_water_ha <- 100
  forged_nums$ice_area_ha <- 50
  forged_nums$layers_supplied <- "water"
  testthat::expect_identical(
    whep:::.polycell_missing_layers(forged_nums),
    "ice"
  )
  testthat::expect_error(
    whep:::.check_polycell_layers(forged_nums, TRUE, "partial_stamp"),
    class = "whep_polycell_absent_layers"
  )

  # Valid stamp passes even on an ice-free single-country slice (ice == 0)
  ice_free_stamped <- zero_filled
  ice_free_stamped$layers_supplied <- "ice,water"
  testthat::expect_identical(
    whep:::.polycell_missing_layers(ice_free_stamped),
    character(0L)
  )
  testthat::expect_no_error(
    whep:::.check_polycell_layers(ice_free_stamped, TRUE, "stamped_slice")
  )

  # require_layers = FALSE explicitly opts out
  testthat::expect_no_error(
    whep:::.check_polycell_layers(zero_filled, FALSE, "territory_only")
  )

  # 0-row support does not trigger false absent-layer error
  testthat::expect_identical(
    whep:::.polycell_missing_layers(zero_filled[0L, ]),
    character(0L)
  )

  # .pcs_layers_supplied() covers all four layer combinations
  testthat::expect_identical(whep:::.pcs_layers_supplied(NULL, NULL), "none")
  testthat::expect_identical(
    whep:::.pcs_layers_supplied(empty_water, NULL),
    "none"
  )
  testthat::expect_identical(
    whep:::.pcs_layers_supplied(.pcs_water_fixture(), NULL),
    "water"
  )
  testthat::expect_identical(whep:::.pcs_layers_supplied(NULL, TRUE), "ice")
  testthat::expect_identical(
    whep:::.pcs_layers_supplied(.pcs_water_fixture(), TRUE),
    "ice,water"
  )
})

testthat::test_that("absent-input guards catch silent zeros & schema", {
  # Zero-filled water/ice pass territory sum but abort check_inputs_supplied
  vacuous <- tibble::tibble(
    polity_area_ha = c(100, 200),
    land_area_ha = c(100, 200),
    inland_water_ha = c(0, 0),
    ice_area_ha = c(NA_real_, NA_real_)
  )
  err <- testthat::expect_error(
    whep::check_inputs_supplied(
      vacuous,
      c(water = "inland_water_ha", ice = "ice_area_ha")
    ),
    class = "whep_absent_input"
  )
  testthat::expect_setequal(err$absent, c("water", "ice"))

  # action = "warn" warns with same class and returns data invisibly
  warn <- testthat::expect_warning(
    ret <- whep::check_inputs_supplied(
      vacuous,
      c(water = "inland_water_ha"),
      action = "warn"
    ),
    class = "whep_absent_input"
  )
  testthat::expect_identical(warn$absent, "water")
  testthat::expect_identical(ret, vacuous)

  # Missing column aborts even on 0-row table
  testthat::expect_error(
    whep::check_inputs_supplied(vacuous[0L, ], c("missing_col")),
    class = "whep_absent_input"
  )
  # Present column on 0-row table passes
  testthat::expect_no_error(
    whep::check_inputs_supplied(vacuous[0L, ], c("inland_water_ha"))
  )

  # stamp_inputs_supplied() produces canonical sorted label or "none"
  stamped_both <- whep::stamp_inputs_supplied(vacuous, c("water", "ice", "ice"))
  testthat::expect_identical(unique(stamped_both$inputs_supplied), "ice,water")
  testthat::expect_no_error(
    whep::check_inputs_supplied(
      stamped_both,
      c(water = "inland_water_ha", ice = "ice_area_ha"),
      stamp = "inputs_supplied"
    )
  )

  stamped_none <- whep::stamp_inputs_supplied(
    tibble::tibble(inland_water_ha = c(10, 20)),
    character()
  )
  testthat::expect_identical(unique(stamped_none$inputs_supplied), "none")
  testthat::expect_error(
    whep::check_inputs_supplied(
      stamped_none,
      c(water = "inland_water_ha"),
      stamp = "inputs_supplied"
    ),
    class = "whep_absent_input"
  )

  # Invalid stamp keys (empty or containing comma) abort
  testthat::expect_error(whep::stamp_inputs_supplied(vacuous, c("water,ice")))
  testthat::expect_error(whep::stamp_inputs_supplied(vacuous, c("  ")))

  # check_labels_supplied() catches missing LUH2/FAOSTAT vocabulary labels
  vocab <- tibble::tibble(
    land_use = c("cropland", "grassland"),
    area_ha = c(10, 20)
  )
  lbl_err <- testthat::expect_error(
    whep::check_labels_supplied(vocab, "land_use", c("cropland", "natural")),
    class = "whep_absent_label"
  )
  testthat::expect_identical(lbl_err$absent, "natural")
  testthat::expect_setequal(lbl_err$observed, c("cropland", "grassland"))

  # Missing column on empty table still aborts check_labels_supplied
  testthat::expect_error(
    whep::check_labels_supplied(vocab[0L, ], "nonexistent", "cropland"),
    class = "whep_absent_label"
  )
})

testthat::test_that("read_luh2_landuse conserves areas and horizons", {
  states <- .luh2_states_fixture()
  cg <- .luh2_border_grid_fixture()

  grid_poly <- whep::read_luh2_landuse(
    resolution = "grid",
    area_basis = "polycell_land",
    data = list(states = states, country_grid = cg)
  )
  pol_poly <- whep::read_luh2_landuse(
    resolution = "polity",
    area_basis = "polycell_land",
    data = list(states = states, country_grid = cg)
  )
  grid_luh2 <- whep::read_luh2_landuse(
    resolution = "grid",
    area_basis = "luh2_fraction",
    data = list(states = states, country_grid = cg)
  )

  # Non-negativity & provenance columns
  testthat::expect_true(all(grid_poly$fraction >= 0 & grid_poly$fraction <= 1))
  testthat::expect_true(all(grid_poly$area_ha >= 0))
  testthat::expect_true(all(grid_poly$method_land_area == "polycell_land"))
  testthat::expect_true(all(grid_poly$method_luh2 == "luh2"))
  testthat::expect_identical(attr(grid_poly, "held_years"), integer(0L))
  testthat::expect_true(all(grid_luh2$method_land_area == "luh2_fraction"))

  # Exact conservation: 4 classes tile every polycell's land_area_ha
  poly_sums <- grid_poly |>
    dplyr::summarise(
      sum_area = sum(.data$area_ha),
      .by = c("lon", "lat", "polity_code", "year")
    ) |>
    dplyr::left_join(
      dplyr::select(cg, "lon", "lat", "polity_code", "land_area_ha"),
      by = c("lon", "lat", "polity_code")
    )
  testthat::expect_equal(
    poly_sums$sum_area,
    poly_sums$land_area_ha,
    tolerance = 1e-8
  )

  # Exact grid -> polity aggregation conservation
  grid_to_pol <- grid_poly |>
    dplyr::summarise(
      grid_sum = sum(.data$area_ha),
      .by = c("polity_code", "year", "land_use")
    ) |>
    dplyr::inner_join(
      dplyr::select(pol_poly, "polity_code", "year", "land_use", "area_ha"),
      by = c("polity_code", "year", "land_use")
    )
  testthat::expect_equal(
    grid_to_pol$grid_sum,
    grid_to_pol$area_ha,
    tolerance = 1e-8
  )

  # Border cell conservation under luh2_fraction: ESP (0.6) + FRA (0.4)
  # equals 1.0 * spherical cell area
  border_luh2 <- grid_luh2[grid_luh2$lon == 1.25 & grid_luh2$year == 2000L, ]
  testthat::expect_equal(
    sum(border_luh2$area_ha),
    whep:::.cell_area_ha_lat(42.25),
    tolerance = 1e-6
  )

  # Composition-gap warning when LUH2 land is 0 on a polycell with land_area > 0
  zero_states <- states
  zero_states$fraction <- 0
  testthat::expect_warning(
    zero_out <- whep::read_luh2_landuse(
      resolution = "grid",
      area_basis = "polycell_land",
      data = list(states = zero_states, country_grid = cg)
    ),
    "no land-use composition"
  )
  testthat::expect_true(all(zero_out$area_ha == 0))

  # Beyond-horizon contracts: error by default, hold_last warns & stamps
  testthat::expect_error(
    whep::read_luh2_landuse(
      years = 2001L,
      beyond_horizon = "error",
      data = list(states = states, country_grid = cg)
    ),
    class = "whep_luh2_horizon"
  )
  testthat::expect_error(
    whep::read_luh2_landuse(
      years = 1998L,
      beyond_horizon = "hold_last",
      data = list(states = states, country_grid = cg)
    ),
    class = "whep_luh2_horizon"
  )
  testthat::expect_warning(
    held <- whep::read_luh2_landuse(
      years = c(2000L, 2001L),
      beyond_horizon = "hold_last",
      data = list(states = states, country_grid = cg)
    ),
    class = "whep_luh2_horizon_held"
  )
  testthat::expect_identical(attr(held, "held_years"), 2001L)
  testthat::expect_true(all(held$method_luh2[held$year == 2000L] == "luh2"))
  testthat::expect_true(all(
    held$method_luh2[held$year == 2001L] == "luh2_held"
  ))
  # Held year 2001 reproduces 2000 areas identically
  h2000 <- held[held$year == 2000L, ]
  h2001 <- held[held$year == 2001L, ]
  testthat::expect_equal(h2001$area_ha, h2000$area_ha, tolerance = 1e-12)

  # Validation aborts: missing cols, duplicate states, negative frac, bad lat
  testthat::expect_error(
    whep:::.luh2_map_classes(dplyr::select(states, -"fraction")),
    "fraction"
  )
  dup_states <- dplyr::bind_rows(states, states[1L, ])
  testthat::expect_error(
    whep:::.luh2_map_classes(dup_states),
    class = "whep_luh2_duplicate_states"
  )
  neg_states <- states
  neg_states$fraction[1L] <- -0.01
  testthat::expect_error(
    whep:::.luh2_map_classes(neg_states),
    "non-negative"
  )
  bad_lat <- states
  bad_lat$lat[1L] <- 95
  testthat::expect_error(whep:::.luh2_map_classes(bad_lat), "\\[-90, 90\\]")

  # Unknown LUH2 state emits warning and is dropped cleanly
  unk <- dplyr::bind_rows(
    states,
    tibble::tibble(
      lon = -3.25,
      lat = 40.25,
      year = 2000L,
      land_use = "bogus_state",
      fraction = 0.05
    )
  )
  testthat::expect_warning(
    unk_out <- whep:::.luh2_map_classes(unk),
    "bogus_state"
  )
  testthat::expect_false("bogus_state" %in% unk_out$land_use)

  # 0.25-deg -> 0.5-deg spherical area aggregation conserves exact native area
  # even with 2 of 4 subcells ocean (absent)
  subcells <- tibble::tribble(
    ~lon,   ~lat,  ~land_use, ~fraction,
    -3.375, 40.125, "c3ann",  0.40,
    -3.125, 40.375, "c3ann",  0.20
  )
  agg_half <- whep:::.luh2_aggregate_half_degree(subcells, year = 2000L)
  native_ha <- sum(
    subcells$fraction * whep:::.app_cell_area_ha_lat(subcells$lat, 0.25)
  )
  coarse_ha <- agg_half$fraction * whep:::.app_cell_area_ha_lat(agg_half$lat)
  testthat::expect_equal(coarse_ha, native_ha, tolerance = 1e-9)
  testthat::expect_equal(agg_half$lon, -3.25)
  testthat::expect_equal(agg_half$lat, 40.25)
})

# ==============================================================================
# SECTION 2: IRRIGATION PREPARATION & SPATIAL ALLOCATION INVARIANTS
# ==============================================================================

testthat::test_that(".cap_national_irrigation caps, scales, idempotent", {
  .need_spatialize_helper(".cap_national_irrigation")

  ca <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~irrigated_area_ha, ~total_irrig_ha,
    # Over budget (1500 > 900)
    2000L, 1L,         15L,             900,                900,
    2000L, 1L,         56L,             450,                900,
    2000L, 1L,         27L,             150,                900,
    # Within budget (400 < 1000)
    2000L, 2L,         15L,             300,               1000,
    2000L, 2L,         56L,             100,               1000,
    # Zero-irrigation polity with positive raw crop estimates -> must zero out
    2000L, 3L,         15L,             250,                  0,
    2000L, 3L,         56L,              50,                  0,
    # Zero raw irrigation + zero budget -> 0 (no 0/0 NaN)
    2000L, 4L,         15L,               0,                  0,
    # Zero raw irrigation + positive budget -> 0
    2000L, 5L,         15L,               0,                500,
    # NA sibling does not poison sum of non-NA crops
    2001L, 1L,         15L,             600,                400,
    2001L, 1L,         56L,             200,                400,
    2001L, 1L,         27L,        NA_real_,                400
  )

  out <- .cap_national_irrigation(ca)

  # No helper columns leaked
  testthat::expect_identical(names(out), names(ca))
  testthat::expect_false(any(is.nan(out$irrigated_area_ha)))
  testthat::expect_true(all(
    out$irrigated_area_ha[!is.na(out$irrigated_area_ha)] >= 0
  ))

  # Cap invariant across every (year, area_code)
  by_grp <- out |>
    dplyr::summarise(
      capped_sum = sum(.data$irrigated_area_ha, na.rm = TRUE),
      budget = dplyr::first(.data$total_irrig_ha),
      .by = c("year", "area_code")
    )
  testthat::expect_true(all(by_grp$capped_sum <= by_grp$budget + 1e-9))

  # Over-budget country-year (2000, 1): exact budget and share conservation
  in_1 <- ca[ca$year == 2000L & ca$area_code == 1L, ]
  out_1 <- out[out$year == 2000L & out$area_code == 1L, ]
  testthat::expect_equal(sum(out_1$irrigated_area_ha), 900, tolerance = 1e-9)
  in_shares <- in_1$irrigated_area_ha / sum(in_1$irrigated_area_ha)
  out_shares <- out_1$irrigated_area_ha / sum(out_1$irrigated_area_ha)
  testthat::expect_equal(sum(out_shares), 1, tolerance = 1e-12)
  testthat::expect_equal(out_shares, in_shares, tolerance = 1e-12)

  # Under-budget country-year (2000, 2): strictly untouched
  testthat::expect_equal(
    out$irrigated_area_ha[out$year == 2000L & out$area_code == 2L],
    c(300, 100)
  )

  # Zero-irrigation polities (area 3, 4, 5): exact zeros, no NaN/Inf
  testthat::expect_equal(
    out$irrigated_area_ha[out$area_code == 3L],
    c(0, 0)
  )
  testthat::expect_equal(out$irrigated_area_ha[out$area_code == 4L], 0)
  testthat::expect_equal(out$irrigated_area_ha[out$area_code == 5L], 0)

  # NA sibling (2001, 1): non-NA crops scaled to 400 (300 + 100), NA stays NA
  out_2001 <- out[out$year == 2001L & out$area_code == 1L, ]
  testthat::expect_equal(
    out_2001$irrigated_area_ha[1:2],
    c(300, 100),
    tolerance = 1e-9
  )
  testthat::expect_true(is.na(out_2001$irrigated_area_ha[3L]))

  # Idempotence: capping an already-capped table is a no-op
  out2 <- .cap_national_irrigation(out)
  testthat::expect_equal(out2, out, tolerance = 1e-12)

  # 0-row input returns 0-row tibble with exact schema
  out_empty <- .cap_national_irrigation(ca[0L, ])
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(names(out_empty), names(ca))

  # Missing required columns abort cleanly
  for (col in c("year", "area_code", "irrigated_area_ha", "total_irrig_ha")) {
    testthat::expect_error(.cap_national_irrigation(dplyr::select(ca, -!!col)))
  }
})

testthat::test_that(".fallback_irrigation conserves totals and caps", {
  .need_spatialize_helper(".fallback_irrigation")

  crop_areas <- tibble::tribble(
    ~year, ~area_code, ~luh2_type, ~harvested_area_ha,
    # Normal type with irrigation <= total harvested (500 <= 1000)
    2000L, 1L,         "c3ann",    700,
    2000L, 1L,         "c3ann",    300,
    # Zero-irrigation type explicitly 0 in luh2_irrig
    2000L, 1L,         "c3per",    400,
    # Missing from luh2_irrig -> 0
    2000L, 1L,         "c4ann",    250,
    # Zero harvested area -> 0 (no 0/0 NaN)
    2000L, 2L,         "c3ann",      0,
    # Separate year must not pool with 2000
    2001L, 1L,         "c3ann",    600,
    2001L, 1L,         "c3ann",    200
  )
  luh2_irrig <- tibble::tribble(
    ~year, ~area_code, ~luh2_type, ~irrig_ha,
    2000L, 1L,         "c3ann",    500,
    2000L, 1L,         "c3per",      0,
    2000L, 2L,         "c3ann",    100,
    2001L, 1L,         "c3ann",    200
  )

  fb <- .fallback_irrigation(crop_areas, luh2_irrig)

  testthat::expect_length(fb, nrow(crop_areas))
  testthat::expect_true(all(is.finite(fb)))
  testthat::expect_true(all(fb >= 0))

  # Exact allocation share conservation (sum == 1) and cap <= harvested_area_ha
  testthat::expect_equal(sum(fb[1:2]), 500, tolerance = 1e-12)
  testthat::expect_equal(fb[1:2] / 500, c(0.7, 0.3), tolerance = 1e-12)
  testthat::expect_equal(sum(fb[1:2] / 500), 1, tolerance = 1e-12)
  testthat::expect_true(all(fb <= crop_areas$harvested_area_ha + 1e-12))

  # Zero-irrigation, absent type, and zero-harvested rows all return 0
  testthat::expect_equal(fb[3L], 0)
  testthat::expect_equal(fb[4L], 0)
  testthat::expect_equal(fb[5L], 0)

  # Separate year (2001): density = 200 / 800 = 0.25 -> 150, 50
  testthat::expect_equal(fb[6:7], c(150, 50), tolerance = 1e-12)

  # Exact linearity in luh2_irrig$irrig_ha
  luh2_2x <- dplyr::mutate(luh2_irrig, irrig_ha = .data$irrig_ha * 2)
  fb_2x <- .fallback_irrigation(crop_areas, luh2_2x)
  testthat::expect_equal(fb_2x, fb * 2, tolerance = 1e-12)

  # Missing columns abort
  testthat::expect_error(
    .fallback_irrigation(
      dplyr::select(crop_areas, -"harvested_area_ha"),
      luh2_irrig
    )
  )
  testthat::expect_error(
    .fallback_irrigation(crop_areas, dplyr::select(luh2_irrig, -"irrig_ha"))
  )
})

testthat::test_that("MIRCA + fallback + caps obey all physical bounds", {
  .need_spatialize_helper(".fallback_irrigation")
  .need_spatialize_helper(".cap_national_irrigation")
  .need_spatialize_helper(".check_mirca_covers_mapping")

  cft_sub <- tibble::tribble(
    ~item_prod_code, ~luh2_type,
    15L,             "c3ann",
    44L,             "c3ann",
    56L,             "c4ann"
  )
  # Every code appears in MIRCA for at least one country (valid mapping)
  mirca <- tibble::tribble(
    ~area_code, ~item_prod_code, ~irrig_frac,
    1L,         15L,             0.80,
    1L,         44L,             0.40,
    1L,         56L,             0.50,
    # Area 2 missing item 44 in MIRCA -> triggers fallback
    2L,         15L,             0.60,
    2L,         56L,             0.95,
    # Area 3 zero-irrigation polity
    3L,         15L,             0.50,
    3L,         44L,             0.50,
    3L,         56L,             0.50
  )
  testthat::expect_identical(.check_mirca_covers_mapping(mirca, cft_sub), mirca)

  crop_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~luh2_type, ~harvested_area_ha,
    2000L, 1L,         15L,             "c3ann",    500,
    2000L, 1L,         44L,             "c3ann",    500,
    2000L, 1L,         56L,             "c4ann",    200,
    2000L, 2L,         15L,             "c3ann",    800,
    2000L, 2L,         44L,             "c3ann",    200,
    2000L, 2L,         56L,             "c4ann",    100,
    2000L, 3L,         15L,             "c3ann",    300,
    2000L, 3L,         44L,             "c3ann",    300
  )
  luh2_irrig <- tibble::tribble(
    ~year, ~area_code, ~luh2_type, ~irrig_ha,
    2000L, 1L,         "c3ann",    400,
    2000L, 1L,         "c4ann",    100,
    2000L, 2L,         "c3ann",    600,
    2000L, 2L,         "c4ann",    150,
    2000L, 3L,         "c3ann",      0
  )
  luh2_tot <- luh2_irrig |>
    dplyr::summarise(
      total_irrig_ha = sum(.data$irrig_ha, na.rm = TRUE),
      .by = c("year", "area_code")
    )

  # Mirror prepare_country_areas() irrigation steps exactly
  ca <- crop_areas |>
    dplyr::left_join(mirca, by = c("area_code", "item_prod_code")) |>
    dplyr::left_join(luh2_tot, by = c("year", "area_code")) |>
    dplyr::mutate(
      mirca_irrig_raw = dplyr::if_else(
        !is.na(.data$irrig_frac),
        .data$irrig_frac * .data$harvested_area_ha,
        NA_real_
      ),
      mirca_total = sum(.data$mirca_irrig_raw, na.rm = TRUE),
      .by = c("year", "area_code")
    ) |>
    dplyr::mutate(
      total_irrig_ha = dplyr::if_else(
        is.na(.data$total_irrig_ha),
        0,
        .data$total_irrig_ha
      ),
      mirca_scale = dplyr::if_else(
        .data$mirca_total > 0,
        .data$total_irrig_ha / .data$mirca_total,
        1
      ),
      irrigated_area_ha = dplyr::case_when(
        !is.na(.data$mirca_irrig_raw) ~
          .data$mirca_irrig_raw * .data$mirca_scale,
        TRUE ~ NA_real_
      )
    )
  needs_fb <- is.na(ca$irrigated_area_ha)
  ca$irrigated_area_ha[needs_fb] <- .fallback_irrigation(ca, luh2_irrig)[
    needs_fb
  ]
  ca <- .cap_national_irrigation(ca) |>
    dplyr::mutate(
      irrigated_area_ha = dplyr::if_else(
        is.na(.data$irrigated_area_ha),
        0,
        .data$irrigated_area_ha
      ),
      irrigated_area_ha = pmin(
        .data$irrigated_area_ha,
        .data$harvested_area_ha
      )
    )

  # Every row satisfies 0 <= irrigated_area_ha <= harvested_area_ha
  testthat::expect_true(all(ca$irrigated_area_ha >= 0))
  testthat::expect_true(all(ca$irrigated_area_ha <= ca$harvested_area_ha))
  testthat::expect_no_error(whep:::.check_irrigation_within_area(ca))

  # National irrigation cap holds for every country-year
  nat <- ca |>
    dplyr::summarise(
      irrig_sum = sum(.data$irrigated_area_ha),
      budget = dplyr::first(.data$total_irrig_ha),
      .by = c("year", "area_code")
    )
  testthat::expect_true(all(nat$irrig_sum <= nat$budget + 1e-9))

  # Zero-irrigation polity (area 3) has exact 0 irrigated area
  testthat::expect_equal(nat$irrig_sum[nat$area_code == 3L], 0)
})

testthat::test_that("MIRCA expand, split, backcast, buckets conserve", {
  .need_spatialize_helper(".mirca_expand_aggregate")
  .need_spatialize_helper(".check_mirca_covers_mapping")
  .need_spatialize_helper(".redistribute_predecessors")
  .need_spatialize_helper(".backcast_crop_areas")
  .need_spatialize_helper(".check_no_residual_buckets")

  # 1. .mirca_expand_aggregate(): irrig_frac in [0, 1], zero-area -> 0
  gridded_mirca <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~mirca_class, ~irrig_ha, ~rainfed_ha,
    0.25,  40.25, 1L,         1L,           60,        40,
    0.75,  40.25, 1L,         1L,           40,        60,
    0.25,  40.25, 1L,         2L,            0,         0,
    0.25,  40.25, 2L,         1L,          100,         0,
    0.25,  40.25, 2L,         2L,            0,        80
  )
  mirca_to_fao <- tibble::tribble(
    ~mirca_class, ~item_prod_code,
    1L,           15L,
    1L,           44L,
    2L,           56L
  )
  mirca_res <- .mirca_expand_aggregate(gridded_mirca, mirca_to_fao)
  ctry <- mirca_res$country
  testthat::expect_true(all(is.finite(ctry$irrig_frac)))
  testthat::expect_true(all(ctry$irrig_frac >= 0 & ctry$irrig_frac <= 1))
  # Area 1 class 1 -> 100 / 200 = 0.5 for both items 15 and 44
  testthat::expect_equal(
    ctry$irrig_frac[ctry$area_code == 1L & ctry$item_prod_code == 15L],
    0.5,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ctry$irrig_frac[ctry$area_code == 1L & ctry$item_prod_code == 44L],
    0.5,
    tolerance = 1e-12
  )
  # Zero area -> 0 (not NaN); all-irrigated -> 1; all-rainfed -> 0
  testthat::expect_equal(
    ctry$irrig_frac[ctry$area_code == 1L & ctry$item_prod_code == 56L],
    0
  )
  testthat::expect_equal(
    ctry$irrig_frac[ctry$area_code == 2L & ctry$item_prod_code == 15L],
    1
  )
  testthat::expect_equal(
    ctry$irrig_frac[ctry$area_code == 2L & ctry$item_prod_code == 56L],
    0
  )
  # 1-to-1 mapped item 56 conserves pattern area exactly
  p56 <- mirca_res$patterns[mirca_res$patterns$item_prod_code == 56L, ]
  testthat::expect_equal(sum(p56$rainfed_ha), 80, tolerance = 1e-12)
  testthat::expect_equal(sum(p56$irrig_ha), 0)

  # 2. .check_mirca_covers_mapping() lists missing codes and allows 0 rows
  testthat::expect_error(
    .check_mirca_covers_mapping(
      tibble::tibble(area_code = 1L, item_prod_code = 15L, irrig_frac = 0.2),
      tibble::tibble(item_prod_code = c(15L, 248L, 772L))
    ),
    "248.*772"
  )
  empty_map <- tibble::tibble(item_prod_code = integer())
  testthat::expect_no_error(.check_mirca_covers_mapping(ctry, empty_map))

  # 3. .redistribute_predecessors(): exact area conservation & share sum == 1
  # Code 51 (Czechoslovakia -> 167, 199) with LUH2 weights;
  # Code 206 (Sudan former -> 276, 277) with zero LUH2 -> equal 1/2 fallback;
  # Code 203 (Spain) untouched.
  pred_in <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    1980L, 51L,        15L,             1000,
    1980L, 206L,       56L,              600,
    1980L, 203L,       15L,              400
  )
  luh2_tot <- tibble::tribble(
    ~year, ~area_code, ~luh2_type, ~crop_ha,
    1980L, 167L,       "c3ann",    750,
    1980L, 199L,       "c3ann",    250,
    1980L, 276L,       "c3ann",      0,
    1980L, 277L,       "c3ann",      0
  )
  pred_out <- suppressMessages(.redistribute_predecessors(pred_in, luh2_tot))
  testthat::expect_equal(
    sum(pred_out$harvested_area_ha),
    sum(pred_in$harvested_area_ha),
    tolerance = 1e-12
  )
  testthat::expect_false(any(c(51L, 206L) %in% pred_out$area_code))
  cz <- pred_out[pred_out$area_code %in% c(167L, 199L), ]
  testthat::expect_equal(sum(cz$harvested_area_ha), 1000, tolerance = 1e-12)
  testthat::expect_equal(
    cz$harvested_area_ha[cz$area_code == 167L] / 1000,
    0.75,
    tolerance = 1e-12
  )
  sd <- pred_out[pred_out$area_code %in% c(276L, 277L), ]
  testthat::expect_equal(sum(sd$harvested_area_ha), 600, tolerance = 1e-12)
  testthat::expect_equal(sd$harvested_area_ha, c(300, 300), tolerance = 1e-12)
  testthat::expect_equal(
    pred_out$harvested_area_ha[pred_out$area_code == 203L],
    400
  )
  # Idempotent when re-applied
  testthat::expect_identical(
    .redistribute_predecessors(pred_out, luh2_tot),
    pred_out
  )

  # 4. .backcast_crop_areas(): crop mix share invariance & exact LUH2 scaling
  base_ca <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~luh2_type, ~harvested_area_ha,
    1850L, 203L,       15L,             "c3ann",    600,
    1850L, 203L,       44L,             "c3ann",    400,
    1850L, 203L,       56L,             "c4ann",    200
  )
  luh2_bc <- tibble::tribble(
    ~year, ~area_code, ~luh2_type, ~crop_ha,
    1840L, 203L,       "c3ann",    500,
    1850L, 203L,       "c3ann",   1000,
    1840L, 203L,       "c4ann",    100,
    1850L, 203L,       "c4ann",      0
  )
  bc_out <- suppressMessages(
    .backcast_crop_areas(base_ca, luh2_bc, year_range = c(1840L, 1850L))
  )
  bc_1840 <- bc_out[bc_out$year == 1840L & bc_out$luh2_type == "c3ann", ]
  testthat::expect_equal(sum(bc_1840$harvested_area_ha), 500, tolerance = 1e-12)
  testthat::expect_equal(
    bc_1840$harvested_area_ha / sum(bc_1840$harvested_area_ha),
    c(0.6, 0.4),
    tolerance = 1e-12
  )
  testthat::expect_true(all(is.finite(bc_out$harvested_area_ha)))
  # Zero base_crop_ha for c4ann does not fabricate Inf/NaN rows for 1840
  testthat::expect_identical(
    nrow(bc_out[bc_out$year == 1840L & bc_out$luh2_type == "c4ann", ]),
    0L
  )
  # No-op when no pre-base years requested
  testthat::expect_identical(
    .backcast_crop_areas(base_ca, luh2_bc, year_range = 1850L),
    base_ca
  )

  # 5. .check_no_residual_buckets() aborts on every residual bucket code
  buckets <- .residual_bucket_codes()
  testthat::expect_true(999L %in% buckets)
  bad_bucket <- tibble::tibble(
    year = 2000L,
    area_code = buckets[1L],
    item_prod_code = 15L,
    harvested_area_ha = 100
  )
  testthat::expect_error(
    .check_no_residual_buckets(bad_bucket),
    class = "whep_crop_residual_bucket"
  )
  clean_ctry <- tibble::tibble(
    year = 2000L,
    area_code = 203L,
    item_prod_code = 15L,
    harvested_area_ha = 100
  )
  testthat::expect_identical(.check_no_residual_buckets(clean_ctry), clean_ctry)
})

testthat::test_that("spatialize irrigation bounds & defaults hold", {
  # .check_irrigation_within_area() boundary checks (polity_code & area_code)
  ok_ca <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    "ESP-1978-2025", 15L,             100,                100,
    "ESP-1978-2025", 44L,             100,                  0,
    "ESP-1978-2025", 56L,             100,                100 + 5e-7
  )
  testthat::expect_no_error(whep:::.check_irrigation_within_area(ok_ca))

  over_ca <- ok_ca
  over_ca$irrigated_area_ha[2L] <- 105
  testthat::expect_error(
    whep:::.check_irrigation_within_area(over_ca),
    class = "whep_spatialize_irrigation_over_area"
  )

  over_legacy <- tibble::tibble(
    area_code = 203L,
    item_prod_code = 15L,
    harvested_area_ha = 50,
    irrigated_area_ha = 55
  )
  testthat::expect_error(
    whep:::.check_irrigation_within_area(over_legacy),
    class = "whep_spatialize_irrigation_over_area"
  )

  # .check_cropland_bounds() catches irrigated > cropland, negatives, NaN, Inf
  cl_ok <- tibble::tibble(cropland_ha = c(100, 50), irrigated_ha = c(100, 0))
  testthat::expect_no_error(
    whep:::.check_cropland_bounds(cl_ok, "cropland_ha", "irrigated_ha", "cl")
  )
  testthat::expect_no_error(
    whep:::.check_cropland_bounds(
      cl_ok[0L, ],
      "cropland_ha",
      "irrigated_ha",
      "cl"
    )
  )

  cl_over <- tibble::tibble(cropland_ha = 100, irrigated_ha = 100.1)
  testthat::expect_error(
    whep:::.check_cropland_bounds(cl_over, "cropland_ha", "irrigated_ha", "cl"),
    class = "whep_spatialize_invalid_cropland"
  )
  cl_neg <- tibble::tibble(cropland_ha = 100, irrigated_ha = -1)
  testthat::expect_error(
    whep:::.check_cropland_bounds(cl_neg, "cropland_ha", "irrigated_ha", "cl"),
    class = "whep_spatialize_invalid_cropland"
  )
  cl_inf <- tibble::tibble(cropland_ha = Inf, irrigated_ha = 10)
  testthat::expect_error(
    whep:::.check_cropland_bounds(cl_inf, "cropland_ha", "irrigated_ha", "cl"),
    class = "whep_spatialize_invalid_cropland"
  )
  cl_nan <- tibble::tibble(cropland_ha = 100, irrigated_ha = NaN)
  testthat::expect_error(
    whep:::.check_cropland_bounds(cl_nan, "cropland_ha", "irrigated_ha", "cl"),
    class = "whep_spatialize_invalid_cropland"
  )

  # .ensure_irrigation_cols() and .ensure_gridded_irrigation() are idempotent
  no_ir_ca <- tibble::tibble(harvested_area_ha = c(10, 20))
  ens_ca <- whep:::.ensure_irrigation_cols(no_ir_ca)
  testthat::expect_equal(ens_ca$irrigated_area_ha, c(0, 0))
  has_ir_ca <- tibble::tibble(
    harvested_area_ha = c(10, 20),
    irrigated_area_ha = c(3, 7)
  )
  testthat::expect_identical(
    whep:::.ensure_irrigation_cols(has_ir_ca),
    has_ir_ca
  )

  no_ir_cl <- tibble::tibble(cropland_ha = c(100, 200))
  ens_cl <- whep:::.ensure_gridded_irrigation(no_ir_cl)
  testthat::expect_equal(ens_cl$irrigated_ha, c(0, 0))
  has_ir_cl <- tibble::tibble(
    cropland_ha = c(100, 200),
    irrigated_ha = c(25, 40)
  )
  testthat::expect_identical(
    whep:::.ensure_gridded_irrigation(has_ir_cl),
    has_ir_cl
  )
})

testthat::test_that("build_gridded_landuse conserves irrigation shares", {
  country_areas <- tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
      ~irrigated_area_ha,
      # Polity with both irrigated and rainfed crops
      2000L, "ESP-1978-2025", 15L,             500, 200,
      # Pure-irrigated crop (rainfed target == 0)
      2000L, "ESP-1978-2025", 27L,             150, 150,
      # Zero-irrigation polity (rainfed only)
      2000L, "FRA-1958-2025", 15L,             400,   0,
      # Uniform-fallback crop whose pattern cells are all underflow (< 1e-12)
      2000L, "FRA-1958-2025", 44L,             120,  30
    )
  crop_patterns <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    -3.25, 40.25, 15L,             0.60,
    -2.75, 40.25, 15L,             0.40,
    -3.25, 40.25, 27L,             0.25,
    -2.75, 40.25, 27L,             0.75,
    1.25,  46.25, 15L,             0.70,
    1.75,  46.25, 15L,             0.30,
    1.25,  46.25, 44L,             1e-20,
    1.75,  46.25, 44L,             1e-25
  )
  gridded_cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
    -3.25, 40.25, 2000L, 1000,         400,
    -2.75, 40.25, 2000L, 1000,         600,
    1.25,  46.25, 2000L,  800,         100,
    1.75,  46.25, 2000L,  400,         300
  )
  country_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    -3.25, 40.25, "ESP-1978-2025", 1.0,
    -2.75, 40.25, "ESP-1978-2025", 1.0,
    1.25,  46.25, "FRA-1958-2025", 1.0,
    1.75,  46.25, "FRA-1958-2025", 1.0
  )

  alloc <- suppressMessages(whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(years = 2000L)
  ))

  # Non-negativity and finiteness
  testthat::expect_true(all(is.finite(alloc$rainfed_ha)))
  testthat::expect_true(all(is.finite(alloc$irrigated_ha)))
  testthat::expect_true(all(alloc$rainfed_ha >= 0))
  testthat::expect_true(all(alloc$irrigated_ha >= 0))

  # Exact irrigation, rainfed, and total harvested-area conservation per
  # (year, polity_code, item_prod_code) -> allocation shares sum to 1
  agg <- alloc |>
    dplyr::summarise(
      alloc_rf = sum(.data$rainfed_ha),
      alloc_ir = sum(.data$irrigated_ha),
      alloc_tot = sum(.data$rainfed_ha + .data$irrigated_ha),
      .by = c("year", "polity_code", "item_prod_code")
    ) |>
    dplyr::left_join(
      country_areas,
      by = c("year", "polity_code", "item_prod_code")
    )

  testthat::expect_equal(agg$alloc_ir, agg$irrigated_area_ha, tolerance = 1e-6)
  testthat::expect_equal(
    agg$alloc_rf,
    agg$harvested_area_ha - agg$irrigated_area_ha,
    tolerance = 1e-6
  )
  testthat::expect_equal(agg$alloc_tot, agg$harvested_area_ha, tolerance = 1e-6)

  # Allocation share sums equal 1 for every positive target
  pos_ir <- agg[agg$irrigated_area_ha > 0, ]
  testthat::expect_equal(
    pos_ir$alloc_ir / pos_ir$irrigated_area_ha,
    rep(1, nrow(pos_ir)),
    tolerance = 1e-8
  )
  pos_rf <- agg[(agg$harvested_area_ha - agg$irrigated_area_ha) > 0, ]
  testthat::expect_equal(
    pos_rf$alloc_rf / (pos_rf$harvested_area_ha - pos_rf$irrigated_area_ha),
    rep(1, nrow(pos_rf)),
    tolerance = 1e-8
  )

  # Pure-irrigated crop (ESP item 27): rainfed_ha is identically 0
  esp_rice <- alloc[
    alloc$polity_code == "ESP-1978-2025" & alloc$item_prod_code == 27L,
  ]
  testthat::expect_true(all(esp_rice$rainfed_ha == 0))
  testthat::expect_equal(sum(esp_rice$irrigated_ha), 150, tolerance = 1e-8)

  # Zero-irrigation crop (FRA item 15): irrigated_ha is identically 0
  fra_wheat <- alloc[
    alloc$polity_code == "FRA-1958-2025" & alloc$item_prod_code == 15L,
  ]
  testthat::expect_true(all(fra_wheat$irrigated_ha == 0))
  testthat::expect_equal(sum(fra_wheat$rainfed_ha), 400, tolerance = 1e-8)

  # Underflow fallback crop (FRA item 44): falls back to gridded irrigated_ha
  # weights (100 vs 300 -> 25% / 75% of 30 ha = 7.5 and 22.5 ha)
  fra_barley <- alloc[
    alloc$polity_code == "FRA-1958-2025" & alloc$item_prod_code == 44L,
  ]
  fra_barley <- fra_barley[order(fra_barley$lon), ]
  testthat::expect_equal(
    fra_barley$irrigated_ha,
    c(7.5, 22.5),
    tolerance = 1e-6
  )

  # Cell cropland capacity cap respected across all cells
  cell_tot <- alloc |>
    dplyr::summarise(
      tot_alloc = sum(.data$rainfed_ha + .data$irrigated_ha),
      .by = c("lon", "lat", "year")
    ) |>
    dplyr::left_join(gridded_cropland, by = c("lon", "lat", "year"))
  testthat::expect_true(all(cell_tot$tot_alloc <= cell_tot$cropland_ha + 1e-6))

  # Capacity-constrained redistribution conserves polity totals while capping
  # overloaded cells at cropland_ha when sibling cells hold spare capacity
  tight_cl <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
    -3.25, 40.25, 2000L, 260,          160,
    -2.75, 40.25, 2000L, 600,          400,
    1.25,  46.25, 2000L, 800,          100,
    1.75,  46.25, 2000L, 400,          300
  )
  tight_alloc <- suppressMessages(whep::build_gridded_landuse(
    country_areas,
    crop_patterns,
    tight_cl,
    country_grid,
    config = list(years = 2000L)
  ))
  tight_agg <- tight_alloc |>
    dplyr::summarise(
      alloc_rf = sum(.data$rainfed_ha),
      alloc_ir = sum(.data$irrigated_ha),
      .by = c("year", "polity_code", "item_prod_code")
    ) |>
    dplyr::left_join(
      country_areas,
      by = c("year", "polity_code", "item_prod_code")
    )
  testthat::expect_equal(
    tight_agg$alloc_ir,
    tight_agg$irrigated_area_ha,
    tolerance = 1e-5
  )
  testthat::expect_equal(
    tight_agg$alloc_rf,
    tight_agg$harvested_area_ha - tight_agg$irrigated_area_ha,
    tolerance = 1e-5
  )
  tight_cells <- tight_alloc |>
    dplyr::summarise(
      tot = sum(.data$rainfed_ha + .data$irrigated_ha),
      .by = c("lon", "lat", "year")
    ) |>
    dplyr::left_join(tight_cl, by = c("lon", "lat", "year"))
  testthat::expect_true(all(tight_cells$tot <= tight_cells$cropland_ha + 1e-4))

  # type_cropland + type_mapping bounds and missing-column guards
  type_cl <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~luh2_type, ~type_ha, ~type_irrig_ha,
    -3.25, 40.25, 2000L, "c3ann",    500,      250,
    -2.75, 40.25, 2000L, "c3ann",    500,      250
  )
  type_map <- tibble::tribble(
    ~item_prod_code, ~luh2_type,
    15L,             "c3ann",
    27L,             "c3ann"
  )
  esp_only <- country_areas[country_areas$polity_code == "ESP-1978-2025", ]
  typed_alloc <- suppressMessages(whep::build_gridded_landuse(
    esp_only,
    crop_patterns,
    gridded_cropland,
    country_grid,
    config = list(
      years = 2000L,
      type_cropland = type_cl,
      type_mapping = type_map
    )
  ))
  testthat::expect_equal(
    sum(typed_alloc$irrigated_ha),
    sum(esp_only$irrigated_area_ha),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(typed_alloc$rainfed_ha),
    sum(esp_only$harvested_area_ha - esp_only$irrigated_area_ha),
    tolerance = 1e-6
  )

  bad_type_cl <- type_cl
  bad_type_cl$type_irrig_ha[1L] <- 600
  testthat::expect_error(
    whep::build_gridded_landuse(
      esp_only,
      crop_patterns,
      gridded_cropland,
      country_grid,
      config = list(
        years = 2000L,
        type_cropland = bad_type_cl,
        type_mapping = type_map
      )
    ),
    class = "whep_spatialize_invalid_cropland"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      esp_only,
      crop_patterns,
      gridded_cropland,
      country_grid,
      config = list(
        years = 2000L,
        type_cropland = dplyr::select(type_cl, -"type_irrig_ha"),
        type_mapping = type_map
      )
    ),
    "type_irrig_ha"
  )

  # Native inputs carrying level_polity_code abort with whep_polity_key
  native_unit_ca <- dplyr::mutate(
    country_areas,
    level_polity_code = paste0(.data$polity_code, "-U1")
  )
  native_unit_grid <- dplyr::mutate(
    country_grid,
    level_polity_code = paste0(.data$polity_code, "-U1")
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      native_unit_ca,
      crop_patterns,
      gridded_cropland,
      native_unit_grid,
      config = list(years = 2000L)
    ),
    class = "whep_polity_key"
  )

  # Legacy unit-keyed over-area irrigation aborts with irrigation_over_area
  legacy_unit_ca <- tibble::tribble(
    ~year, ~area_code, ~level_polity_code, ~item_prod_code,
    ~harvested_area_ha, ~irrigated_area_ha,
    2000L, 203L,       "ESP-AN",           15L, 500, 600
  )
  legacy_unit_grid <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~level_polity_code, ~cell_area_frac,
    -3.25, 40.25, 203L,       "ESP-AN",           1.0
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      legacy_unit_ca,
      crop_patterns,
      gridded_cropland,
      legacy_unit_grid,
      config = list(years = 2000L)
    ),
    class = "whep_spatialize_irrigation_over_area"
  )

  # Negative irrigated_area_ha on native targets aborts with whep_polity_key
  neg_irrig <- country_areas
  neg_irrig$irrigated_area_ha[1L] <- -10
  testthat::expect_error(
    whep::build_gridded_landuse(
      neg_irrig,
      crop_patterns,
      gridded_cropland,
      country_grid,
      config = list(years = 2000L)
    ),
    class = "whep_polity_key"
  )

  # Gridded irrigated_ha exceeding cropland_ha aborts with invalid_cropland
  bad_cl <- gridded_cropland
  bad_cl$irrigated_ha[1L] <- bad_cl$cropland_ha[1L] + 10
  testthat::expect_error(
    whep::build_gridded_landuse(
      country_areas,
      crop_patterns,
      bad_cl,
      country_grid,
      config = list(years = 2000L)
    ),
    class = "whep_spatialize_invalid_cropland"
  )

  # Missing required columns in each input table abort loudly
  testthat::expect_error(
    whep::build_gridded_landuse(
      dplyr::select(country_areas, -"harvested_area_ha"),
      crop_patterns,
      gridded_cropland,
      country_grid,
      config = list(years = 2000L)
    ),
    "harvested_area_ha"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      country_areas,
      dplyr::select(crop_patterns, -"harvest_fraction"),
      gridded_cropland,
      country_grid,
      config = list(years = 2000L)
    ),
    "harvest_fraction"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      country_areas,
      crop_patterns,
      dplyr::select(gridded_cropland, -"cropland_ha"),
      country_grid,
      config = list(years = 2000L)
    ),
    "cropland_ha"
  )
  testthat::expect_error(
    whep::build_gridded_landuse(
      country_areas,
      crop_patterns,
      gridded_cropland,
      dplyr::select(country_grid, -"lon"),
      config = list(years = 2000L)
    ),
    "lon"
  )
})

testthat::test_that("irrig_rf ratios enforce uniqueness & whitespace", {
  ratios <- whep::default_irrig_rf_ratios()

  # Key uniqueness, no whitespace, lowercase, strictly positive finite ratios
  testthat::expect_identical(anyDuplicated(ratios$cft_name), 0L)
  testthat::expect_false(anyNA(ratios$cft_name))
  testthat::expect_identical(ratios$cft_name, trimws(ratios$cft_name))
  testthat::expect_identical(ratios$cft_name, tolower(ratios$cft_name))
  testthat::expect_true(all(is.finite(ratios$yield_ratio)))
  testthat::expect_true(all(is.finite(ratios$n_rate_ratio)))
  testthat::expect_true(all(ratios$yield_ratio >= 1))
  testthat::expect_true(all(ratios$n_rate_ratio >= 1))

  # Partition accounting invariant across both methods:
  # matched + dropped equals total items and total CFT classes.
  for (m in c("legacy", "cft_lpjml")) {
    diag <- whep::diagnose_irrig_rf_coverage(method = m)
    s <- attr(diag, "summary")
    testthat::expect_identical(s$n_matched + s$n_dropped, s$n_items)
    testthat::expect_identical(
      s$n_cft_matched + s$n_cft_dropped,
      s$n_cft_classes
    )
    mapped <- whep::map_irrig_rf_ratios(method = m)
    testthat::expect_identical(nrow(mapped), s$n_matched)
    testthat::expect_identical(anyDuplicated(mapped$item_prod_code), 0L)
  }

  # Leading/trailing whitespace in cft_name aborts with schema error
  ws_ratios <- ratios
  ws_ratios$cft_name[1L] <- paste0(" ", ws_ratios$cft_name[1L])
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = ws_ratios),
    class = "whep_irrig_rf_schema"
  )
  ws_trail <- ratios
  ws_trail$cft_name[1L] <- paste0(ws_trail$cft_name[1L], " ")
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = ws_trail),
    class = "whep_irrig_rf_schema"
  )
  blank_key <- ratios
  blank_key$cft_name[1L] <- ""
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = blank_key),
    class = "whep_irrig_rf_schema"
  )

  # Case sensitivity: uppercase "RICE" does NOT silently match lowercase "rice"
  upper_cm <- tibble::tribble(
    ~item_prod_code, ~cft_name, ~cft_lpjml, ~luh2_type,
    27L,             "RICE",    "RICE",     "c3ann"
  )
  diag_upper <- whep::diagnose_irrig_rf_coverage(upper_cm, method = "legacy")
  testthat::expect_false(diag_upper$matched)
  testthat::expect_error(
    whep::map_irrig_rf_ratios(upper_cm, method = "cft_lpjml"),
    class = "whep_irrig_rf_unmapped_cft"
  )

  # Negative, Inf, NaN ratios and missing ratio columns abort with schema error
  for (bad_val in c(-1.2, Inf, NaN, NA_real_)) {
    bad_r <- ratios
    bad_r$n_rate_ratio[1L] <- bad_val
    testthat::expect_error(
      whep::map_irrig_rf_ratios(irrig_rf_ratios = bad_r),
      class = "whep_irrig_rf_schema"
    )
  }
  testthat::expect_error(
    whep::map_irrig_rf_ratios(
      irrig_rf_ratios = dplyr::select(ratios, -"n_rate_ratio")
    ),
    class = "whep_irrig_rf_schema"
  )

  testthat::skip_if_not_installed("pointblank")
  ratios |>
    pointblank::expect_col_exists(c(
      "cft_name",
      "yield_ratio",
      "n_rate_ratio"
    )) |>
    pointblank::expect_col_vals_not_null(dplyr::everything()) |>
    pointblank::expect_col_vals_gt(c("yield_ratio", "n_rate_ratio"), 0)
})

# ==============================================================================
# SECTION 3: EARTHSTAT MAPPING, PATTERN POOLING & UNDERFLOW FLOOR INVARIANTS
# ==============================================================================

testthat::test_that("earthstat_mapping.csv enforces keys & targets", {
  xwalk <- .read_earthstat_csv_raw()

  # Exact 6-column schema
  expected_cols <- c(
    "earthstat_name",
    "item_prod_code",
    "item_prod_name",
    "unmapped_reason",
    "in_raster_archive",
    "pattern_group"
  )
  testthat::expect_identical(names(xwalk), expected_cols)
  testthat::expect_identical(nrow(xwalk), 175L)

  # Key uniqueness: raw AND case/whitespace-normalized (no folding collision)
  testthat::expect_false(anyNA(xwalk$earthstat_name))
  testthat::expect_true(all(nzchar(xwalk$earthstat_name)))
  testthat::expect_identical(anyDuplicated(xwalk$earthstat_name), 0L)
  norm_keys <- tolower(trimws(xwalk$earthstat_name))
  testthat::expect_identical(anyDuplicated(norm_keys), 0L)

  # Canonical lowercase, trimmed, ASCII-only keys with zero whitespace
  testthat::expect_identical(
    xwalk$earthstat_name,
    tolower(xwalk$earthstat_name)
  )
  testthat::expect_identical(xwalk$earthstat_name, trimws(xwalk$earthstat_name))
  testthat::expect_false(any(grepl("\\s", xwalk$earthstat_name)))
  testthat::expect_true(all(grepl("^[a-z]+$", xwalk$earthstat_name)))

  # Mapped vs unmapped partition: no orphan or NA targets
  code_raw <- trimws(as.character(xwalk$item_prod_code))
  has_code <- !is.na(xwalk$item_prod_code) & nzchar(code_raw)
  has_name <- !is.na(xwalk$item_prod_name) &
    nzchar(trimws(xwalk$item_prod_name))
  has_reason <- !is.na(xwalk$unmapped_reason) &
    nzchar(trimws(xwalk$unmapped_reason))
  has_group <- !is.na(xwalk$pattern_group) & nzchar(trimws(xwalk$pattern_group))

  # Exact equivalence: code <=> name, code <=> !reason
  testthat::expect_identical(has_name, has_code)
  testthat::expect_identical(has_reason, !has_code)
  testthat::expect_identical(sum(has_code) + sum(!has_code), nrow(xwalk))

  # Every shipping raster (in_raster_archive == TRUE) is mapped
  testthat::expect_true(all(has_code[xwalk$in_raster_archive]))
  # Every unmapped row has no pattern_group and no orphan name
  testthat::expect_false(any(has_group[!has_code]))
  testthat::expect_false(any(has_name[!has_code]))

  # Mapped codes are positive integers in whep::items_prod; names trimmed
  mapped_codes <- suppressWarnings(as.integer(code_raw[has_code]))
  testthat::expect_false(anyNA(mapped_codes))
  testthat::expect_true(all(mapped_codes > 0L))
  testthat::expect_true(all(mapped_codes %in% whep::items_prod$item_prod_code))
  testthat::expect_identical(
    xwalk$item_prod_name[has_code],
    trimws(xwalk$item_prod_name[has_code])
  )

  # pattern_group values are lowercase, trimmed, non-space, >= 2 rows/group,
  # and no item_prod_code belongs to two conflicting groups
  grp_vals <- xwalk$pattern_group[has_group]
  testthat::expect_identical(grp_vals, tolower(trimws(grp_vals)))
  testthat::expect_false(any(grepl("\\s", grp_vals)))
  grp_counts <- table(grp_vals)
  testthat::expect_true(all(grp_counts >= 2L))

  grp_df <- tibble::tibble(
    item_prod_code = as.integer(code_raw[has_group]),
    pattern_group = grp_vals
  ) |>
    dplyr::distinct()
  testthat::expect_identical(anyDuplicated(grp_df$item_prod_code), 0L)

  # Every unmapped_reason is trimmed lowercase snake_case without spaces
  reasons <- xwalk$unmapped_reason[has_reason]
  testthat::expect_identical(reasons, tolower(trimws(reasons)))
  testthat::expect_false(any(grepl("\\s", reasons)))

  testthat::skip_if_not_installed("pointblank")
  xwalk |>
    pointblank::expect_col_exists(dplyr::all_of(expected_cols)) |>
    pointblank::expect_col_vals_not_null(c(
      "earthstat_name",
      "in_raster_archive"
    ))
})

testthat::test_that("cft_mapping & fodder layers satisfy key integrity", {
  cm <- whep::cft_mapping
  valid_luh2 <- c("c3ann", "c4ann", "c3per", "c4per", "c3nfx")

  # cft_mapping key uniqueness & target validity
  testthat::expect_no_error(whep:::.assert_unique_cft_mapping(cm))
  testthat::expect_identical(anyDuplicated(cm$item_prod_code), 0L)
  testthat::expect_false(anyNA(cm$item_prod_code))
  testthat::expect_true(all(
    cm$item_prod_code %in% whep::items_prod$item_prod_code
  ))
  testthat::expect_true(all(cm$luh2_type %in% valid_luh2))

  # Trimmed lowercase non-empty tokens in cft_name, cft_lpjml, luh2_type
  for (col in c("cft_name", "cft_lpjml", "luh2_type")) {
    vals <- as.character(cm[[col]])
    testthat::expect_false(anyNA(vals))
    testthat::expect_true(all(nzchar(vals)))
    testthat::expect_identical(vals, tolower(trimws(vals)))
    testthat::expect_false(any(grepl("\\s", vals)))
  }

  # .assert_unique_cft_mapping() aborts on duplicate item_prod_code
  dup_cm <- dplyr::bind_rows(cm[1L, ], cm[1L, ])
  testthat::expect_error(whep:::.assert_unique_cft_mapping(dup_cm))

  # .fodder_earthstat_layers() uniqueness, formatting, and items_prod codes
  fodder <- whep:::.fodder_earthstat_layers()
  testthat::expect_identical(nrow(fodder), 16L)
  testthat::expect_identical(anyDuplicated(fodder$earthstat_name), 0L)
  testthat::expect_identical(
    anyDuplicated(tolower(trimws(fodder$earthstat_name))),
    0L
  )
  testthat::expect_identical(
    fodder$earthstat_name,
    tolower(trimws(fodder$earthstat_name))
  )
  testthat::expect_false(any(grepl("\\s", fodder$earthstat_name)))
  fodder_codes <- as.integer(fodder$item_prod_code)
  testthat::expect_false(anyNA(fodder_codes))
  testthat::expect_identical(anyDuplicated(fodder_codes), 0L)
  testthat::expect_true(all(fodder_codes %in% whep::items_prod$item_prod_code))
})

testthat::test_that("EarthStat CSV and fertilizer mapping stay in sync", {
  .need_spatialize_helper(".read_earthstat_mapping")
  .need_spatialize_helper(".earthstat_fertilizer_mapping")

  xwalk <- .read_earthstat_mapping()
  fert <- .earthstat_fertilizer_mapping()

  testthat::expect_identical(nrow(xwalk), 175L)
  testthat::expect_type(xwalk$earthstat_name, "character")
  testthat::expect_type(xwalk$item_prod_code, "integer")
  testthat::expect_type(xwalk$item_prod_name, "character")
  testthat::expect_type(xwalk$unmapped_reason, "character")
  testthat::expect_type(xwalk$in_raster_archive, "logical")
  testthat::expect_type(xwalk$pattern_group, "character")

  # Fertilizer table keys are lowercase, trimmed, unique, and every target
  # code matches the harvested-area crosswalk identically
  testthat::expect_identical(anyDuplicated(fert$earthstat_fert_name), 0L)
  testthat::expect_identical(
    anyDuplicated(tolower(trimws(fert$earthstat_fert_name))),
    0L
  )
  testthat::expect_identical(
    fert$earthstat_fert_name,
    tolower(trimws(fert$earthstat_fert_name))
  )
  testthat::expect_false(any(grepl("\\s", fert$earthstat_fert_name)))
  testthat::expect_identical(anyDuplicated(fert$item_prod_code), 0L)
  testthat::expect_false(anyNA(fert$item_prod_code))

  joined <- dplyr::left_join(
    fert,
    dplyr::select(xwalk, "earthstat_name", xwalk_code = "item_prod_code"),
    by = c("earthstat_fert_name" = "earthstat_name")
  )
  testthat::expect_false(anyNA(joined$xwalk_code))
  testthat::expect_identical(joined$item_prod_code, joined$xwalk_code)
})

testthat::test_that(".share_pattern_groups conserves & isolates groups", {
  patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    # Group "fodder" members (636, 637, 638) on overlapping & disjoint cells
    0.25, 40.25, 636L, 0.10,
    0.25, 40.25, 637L, 0.25,
    0.75, 40.25, 637L, 0.15,
    1.25, 40.25, 638L, NA_real_,
    # Disjoint group "fiber" members (772, 776)
    0.25, 40.25, 772L, 0.05,
    0.75, 40.25, 776L, 0.20,
    # Ungrouped crop (15 = wheat)
    0.25, 40.25, 15L,  0.50
  )
  # Include duplicate xwalk rows and NA rows to verify dedup & NA resilience
  xwalk <- tibble::tribble(
    ~item_prod_code, ~pattern_group,
    636L,            "fodder",
    636L,            "fodder",
    637L,            "fodder",
    638L,            "fodder",
    772L,            "fiber",
    776L,            "fiber",
    15L,             NA_character_,
    NA_integer_,     "fodder"
  )

  out <- whep:::.share_pattern_groups(patterns, xwalk)

  testthat::expect_true(all(is.finite(out$harvest_fraction)))
  testthat::expect_true(all(out$harvest_fraction >= 0))

  # Every member of "fodder" (3 codes) gets exact union of all 3 cells with
  # cell sums: (0.25->0.35, 0.75->0.15, 1.25->0)
  for (code in c(636L, 637L, 638L)) {
    sub <- out[out$item_prod_code == code, ]
    sub <- sub[order(sub$lon), ]
    testthat::expect_equal(sub$lon, c(0.25, 0.75, 1.25))
    testthat::expect_equal(
      sub$harvest_fraction,
      c(0.35, 0.15, 0),
      tolerance = 1e-12
    )
  }

  # Exact total mass scaling: k = 3 members => sum(pooled) == 3 * sum(input)
  in_fodder_sum <- sum(
    patterns$harvest_fraction[patterns$item_prod_code %in% c(636L, 637L, 638L)],
    na.rm = TRUE
  )
  out_fodder_sum <- sum(
    out$harvest_fraction[out$item_prod_code %in% c(636L, 637L, 638L)]
  )
  testthat::expect_equal(out_fodder_sum, 3 * in_fodder_sum, tolerance = 1e-12)

  # Disjoint group "fiber" (2 codes) gets union (0.25->0.05, 0.75->0.20)
  for (code in c(772L, 776L)) {
    sub <- out[out$item_prod_code == code, ]
    sub <- sub[order(sub$lon), ]
    testthat::expect_equal(sub$lon, c(0.25, 0.75))
    testthat::expect_equal(
      sub$harvest_fraction,
      c(0.05, 0.20),
      tolerance = 1e-12
    )
  }

  # Ungrouped crop (wheat 15) is strictly untouched
  wheat <- out[out$item_prod_code == 15L, ]
  testthat::expect_identical(nrow(wheat), 1L)
  testthat::expect_equal(wheat$harvest_fraction, 0.50)

  # Case sensitivity: "Fodder" and "fodder" are distinct groups (no silent fold)
  case_xwalk <- tibble::tribble(
    ~item_prod_code, ~pattern_group,
    636L,            "fodder",
    637L,            "Fodder"
  )
  case_out <- whep:::.share_pattern_groups(
    patterns[patterns$item_prod_code %in% c(636L, 637L), ],
    case_xwalk
  )
  testthat::expect_equal(
    case_out$harvest_fraction[
      case_out$item_prod_code == 636L & case_out$lon == 0.25
    ],
    0.10,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    case_out$harvest_fraction[
      case_out$item_prod_code == 637L & case_out$lon == 0.25
    ],
    0.25,
    tolerance = 1e-12
  )

  # No matching group in patterns or 0-row patterns returns cleanly
  no_hit <- whep:::.share_pattern_groups(
    patterns[patterns$item_prod_code == 15L, ],
    xwalk
  )
  testthat::expect_equal(no_hit$harvest_fraction, 0.50)
  empty_pat <- patterns[0L, ]
  empty_out <- whep:::.share_pattern_groups(empty_pat, xwalk)
  testthat::expect_identical(nrow(empty_out), 0L)
})

testthat::test_that(".zero_pattern_underflow is idempotent & pre-pool", {
  fl <- whep:::.crop_pattern_signal_floor()
  testthat::expect_equal(fl, 1e-12)
  testthat::expect_gt(fl, 0)

  # Boundary around exact floor: < floor zeroed, == floor preserved, 0 preserved
  base_dt <- data.table::data.table(
    polity_code = rep("ESP-1978-2025", 5L),
    item_prod_code = c(636L, 637L, 15L, 15L, 44L),
    lon = c(0.25, 0.25, 0.25, 0.75, 0.25),
    lat = rep(40.25, 5L),
    harvest_fraction = c(0.6 * fl, 0.6 * fl, fl, 0.25, 0)
  )

  floored1 <- suppressMessages(
    whep:::.zero_pattern_underflow(data.table::copy(base_dt), floor = fl)
  )
  # Row-count strictly preserved (zeroed, never dropped)
  testthat::expect_identical(nrow(floored1), nrow(base_dt))
  testthat::expect_equal(floored1$harvest_fraction, c(0, 0, fl, 0.25, 0))

  # Idempotence: second pass emits no message and changes nothing
  testthat::expect_no_message(
    floored2 <- whep:::.zero_pattern_underflow(
      data.table::copy(floored1),
      floor = fl
    )
  )
  testthat::expect_identical(floored2, floored1)

  # Floor <= 0 is a no-op
  no_op <- whep:::.zero_pattern_underflow(data.table::copy(base_dt), floor = 0)
  testthat::expect_identical(no_op$harvest_fraction, base_dt$harvest_fraction)
  no_op_neg <- whep:::.zero_pattern_underflow(
    data.table::copy(base_dt),
    floor = -1
  )
  testthat::expect_identical(
    no_op_neg$harvest_fraction,
    base_dt$harvest_fraction
  )

  # Monotonicity: larger floor zeroes a superset of cells
  low_fl <- suppressMessages(
    whep:::.zero_pattern_underflow(data.table::copy(base_dt), floor = 1e-13)
  )
  high_fl <- suppressMessages(
    whep:::.zero_pattern_underflow(data.table::copy(base_dt), floor = 1e-6)
  )
  testthat::expect_true(all(
    high_fl$harvest_fraction <= low_fl$harvest_fraction
  ))

  # Invalid floor arguments abort loudly
  testthat::expect_error(
    whep:::.zero_pattern_underflow(data.table::copy(base_dt), floor = NA_real_)
  )
  testthat::expect_error(
    whep:::.zero_pattern_underflow(data.table::copy(base_dt), floor = "1e-12")
  )
  testthat::expect_error(
    whep:::.zero_pattern_underflow(
      data.table::copy(base_dt),
      floor = c(1e-12, 1e-6)
    )
  )

  # Ordering invariant (prepare_spatialize_all.R:2166-2171):
  # Two sub-floor residues (0.6e-12 + 0.6e-12) floored BEFORE pooling stay 0,
  # whereas pooling before flooring would fabricate a spurious 1.2e-12 signal.
  grp_xwalk <- tibble::tibble(
    item_prod_code = c(636L, 637L),
    pattern_group = c("fodder", "fodder")
  )
  pooled_after_floor <- whep:::.share_pattern_groups(
    tibble::as_tibble(floored1[
      item_prod_code %in% c(636L, 637L),
      c(
        "lon",
        "lat",
        "item_prod_code",
        "harvest_fraction"
      )
    ]),
    grp_xwalk
  )
  testthat::expect_true(all(pooled_after_floor$harvest_fraction == 0))

  pooled_before_floor <- whep:::.share_pattern_groups(
    tibble::as_tibble(base_dt[
      item_prod_code %in% c(636L, 637L),
      c(
        "lon",
        "lat",
        "item_prod_code",
        "harvest_fraction"
      )
    ]),
    grp_xwalk
  )
  testthat::expect_true(all(pooled_before_floor$harvest_fraction > fl))
})

testthat::test_that(".monfreda_missing treats case and whitespace strictly", {
  script <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "download",
    "download_monfreda.R"
  )
  if (!file.exists(script)) {
    script <- system.file(
      "scripts",
      "download",
      "download_monfreda.R",
      package = "whep"
    )
  }
  testthat::skip_if_not(nzchar(script) && file.exists(script))

  env <- new.env(parent = globalenv())
  source(script, local = env)
  expected <- env$.monfreda_expected_crops()
  testthat::expect_identical(anyDuplicated(expected), 0L)
  testthat::expect_identical(expected, tolower(trimws(expected)))

  root <- withr::local_tempdir("monfreda-case-")
  for (crop in setdiff(expected, c("barley", "wheat"))) {
    dir.create(file.path(root, crop))
  }
  # Uppercase and leading-space directories must NOT satisfy canonical keys
  dir.create(file.path(root, "BARLEY"))
  dir.create(file.path(root, " wheat"))
  missing_crops <- env$.monfreda_missing(root)
  testthat::expect_setequal(missing_crops, c("barley", "wheat"))
})
