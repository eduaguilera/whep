# Comprehensive offline invariant and edge-case tests for the four diagnostic
# modules:
#   1. R/carbon_humified_diag.R      (diagnose_humified_weighting, .chw_*)
#   2. R/consolidate_j4_diag.R       (default_source_correlations,
#                                     diagnose_precision_pooling, .cj4_*)
#   3. R/bilateral_unit_dedup_diag.R (diagnose_bilateral_unit_dedup, .bud_*)
#   4. R/reused_iso3_diag.R          (diagnose_reused_iso3_partitions, .ri3_*)
#
# All fixtures are self-contained synthetic tibbles; zero network access and
# zero WHEP_* environment variables are used.

# ==============================================================================
# Shared small fixture builders
# ==============================================================================

.dmi_chw_fixture <- function() {
  # Cell (10.25, 51.25): 1989 & 1990 multi-polity merges:
  #   - cropland: Stage 2 family match (DEU-1871-1919 -> DEU-1990-2025) peels
  #     off, while F77 + F78 pool onto POL-1945-2025 with positive Cov(h, c).
  #   - grassland: F77 + F78 pool onto POL-1945-2025 with negative Cov(h, c).
  #   - natural: F77 + F78 pool with constant h (zero Cov(h, c)).
  # Cell (11.25, 51.25): 1989 zero-C unequal-weight merge + constant-C merge.
  # Cell (-3.75, 40.25): Stage 1 exact match (clean, never enters Stage 3).
  d_old <- "DEU-1871-1919"
  d_new <- "DEU-1990-2025"
  f78 <- "F78-1949-1990"
  f77 <- "F77-1949-1990"
  pol <- "POL-1945-2025"
  esp <- "ESP-1800-2025"
  crop <- "cropland"
  grs <- "grassland"
  nat <- "natural"

  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~year, ~land_use, ~c_input_mgc_ha_yr,
    ~humified_fraction, ~group_area_ha,
    10.25, 51.25, d_old,        1989L, crop,      3.0, 0.20, 500,
    10.25, 51.25, f78,          1989L, crop,      1.0, 0.10, 600,
    10.25, 51.25, f77,          1989L, crop,      5.0, 0.35, 400,
    10.25, 51.25, f78,          1989L, grs,       6.0, 0.12, 250,
    10.25, 51.25, f77,          1989L, grs,       1.5, 0.36, 250,
    10.25, 51.25, f78,          1989L, nat,       2.0, 0.25, 300,
    10.25, 51.25, f77,          1989L, nat,       6.0, 0.25, 300,
    10.25, 51.25, d_old,        1990L, crop,      3.0, 0.20, 500,
    10.25, 51.25, f78,          1990L, crop,      2.0, 0.15, 500,
    10.25, 51.25, f77,          1990L, crop,      6.0, 0.35, 500,
    11.25, 51.25, f78,          1989L, crop,      0.0, 0.10, 100,
    11.25, 51.25, f77,          1989L, crop,      0.0, 0.30, 300,
    11.25, 51.25, f78,          1989L, grs,       3.0, 0.12, 200,
    11.25, 51.25, f77,          1989L, grs,       3.0, 0.32, 200,
    -3.75, 40.25, esp,          1989L, crop,      2.5, 0.22, 700
  )
  march <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~year, ~land_use, ~area_ha,
    10.25, 51.25, d_new,        1989L, crop,      500,
    10.25, 51.25, pol,          1989L, crop,      1000,
    10.25, 51.25, pol,          1989L, grs,       500,
    10.25, 51.25, pol,          1989L, nat,       600,
    10.25, 51.25, d_new,        1990L, crop,      500,
    10.25, 51.25, pol,          1990L, crop,      1000,
    11.25, 51.25, d_new,        1989L, crop,      400,
    11.25, 51.25, d_new,        1989L, grs,       400,
    -3.75, 40.25, esp,          1989L, crop,      700
  )
  list(c_inputs = ci, march = march)
}

.dmi_j4_panel <- function() {
  tibble::tribble(
    ~year, ~polity, ~source,                   ~fao_flag, ~value,
    # 2010 ESP: correlated derived pair + independent source
    2010L, "ESP",   "FAOSTAT_FBS_New",         "A",       100,
    2010L, "ESP",   "FAOSTAT_FBS_Old_rebased", "A",       106,
    2010L, "ESP",   "FAOSTAT_prod",            "A",       102,
    # 2011 ESP: single source (no overlap, no correlation)
    2011L, "ESP",   "FAOSTAT_FBS_New",         "A",       110,
    # 2012 ESP: two uncorrelated sources (overlap, no correlation)
    2012L, "ESP",   "FAOSTAT_FBS_New",         "A",       120,
    2012L, "ESP",   "FAOSTAT_prod",            "A",       126,
    # 2013 ESP: planted conflict under high rho, below conflict_z when indep
    2013L, "ESP",   "FAOSTAT_FBS_New",         "A",       100,
    2013L, "ESP",   "FAOSTAT_FBS_New_rebased", "A",       122
  )
}

.dmi_bud_fixture <- function() {
  fra <- "FRA-1919-2025"
  deu <- "DEU-1990-2025"
  esp <- "ESP-1800-2025"
  btd <- tibble::tribble(
    ~year, ~polity_code, ~partner_polity_code, ~element, ~item_cbs_code,
    ~unit,    ~value,
    # 2014: live item 1053 with cross-unit drop in tonnes & duplicate exports
    2014L, fra,          deu,                  "Export", 1053L, "heads",  6000,
    2014L, fra,          deu,                  "export", 1053L, "heads",  4000,
    2014L, deu,          fra,                  "IMPORT", 1053L, "tonnes", 20,
    2014L, deu,          fra,                  "import", 1053L, "heads",  9500,
    # 2016: live item 1053 with cross-unit heads drop + 3-polity IPF network
    2016L, fra,          deu,                  "export", 1053L, "heads",  10000,
    2016L, deu,          fra,                  "import", 1053L, "tonnes", 25,
    2016L, fra,          esp,                  "export", 1053L, "tonnes", 30,
    2016L, esp,          fra,                  "import", 1053L, "heads",  15000,
    2016L, deu,          esp,                  "export", 1053L, "heads",  10000,
    2016L, deu,          fra,                  "export", 1053L, "heads",  5000,
    2016L, esp,          deu,                  "export", 1053L, "heads",  5000,
    # 2018: non-live item 2511 cross-unit drop in "litres" (other unit)
    2018L, fra,          deu,                  "export", 2511L, "tonnes", 400,
    2018L, deu,          fra,                  "import", 2511L, "litres", 80
  )
  cbs <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~unit,    ~export, ~import,
    2016L, 1053L,          fra,          "heads",  25000,   5000,
    2016L, 1053L,          deu,          "heads",  15000,   15000,
    2016L, 1053L,          esp,          "heads",  5000,    25000,
    2018L, 2511L,          fra,          "tonnes", 400,     0,
    2018L, 2511L,          deu,          "tonnes", 0,       400
  )
  list(btd = btd, cbs = cbs)
}

.dmi_ri3_fixture <- function() {
  # Synthetic succession graph with:
  # - 1-level partition PAR-1950-2000 (AAA -> AAA, BBB + dangling GHOST)
  # - 2-level nested partition TOP-1900-1950 -> MID-1950-1990 -> XXX, ZZZ
  # - Kosovo-alias partition SER-2006-2008 (SRB -> SRB, KOS)
  # - Partition with unreached leaf UUU-1960-1990 (UUU -> UUU, QQQ)
  # - Clean non-reused federation FED-1920-1950 -> PAR-1950-2000 (crosswalk dep)
  s_par <- "AAA-2000-2025; BBB-2000-2025; GHOST-2000-2025"
  s_top <- "MID-1950-1990; YYY-1950-2025"
  s_mid <- "XXX-1990-2025; ZZZ-1990-2025"
  s_ser <- "SRB-2008-2025; KOS-2008-2025"
  s_uuu <- "UUU-1990-2025; QQQ-1990-2025"
  pol <- tibble::tribble(
    ~polity_code,    ~polity_name,  ~iso3_code, ~start_year, ~end_year,
    ~successor,
    "FED-1920-1950", "Federation",  "FED", 1920L, 1950L, "PAR-1950-2000",
    "PAR-1950-2000", "Parent A",    "AAA", 1950L, 2000L, s_par,
    "AAA-2000-2025", "Child A",     "AAA", 2000L, 2025L, NA_character_,
    "BBB-2000-2025", "Child B",     "BBB", 2000L, 2025L, NA_character_,
    "TOP-1900-1950", "Top Union",   "XXX", 1900L, 1950L, s_top,
    "MID-1950-1990", "Mid Union",   "XXX", 1950L, 1990L, s_mid,
    "XXX-1990-2025", "Leaf X",      "XXX", 1990L, 2025L, NA_character_,
    "YYY-1950-2025", "Leaf Y",      "YYY", 1950L, 2025L, NA_character_,
    "ZZZ-1990-2025", "Leaf Z",      "ZZZ", 1990L, 2025L, NA_character_,
    "SER-2006-2008", "Serbia+Kos",  "SRB", 2006L, 2008L, s_ser,
    "SRB-2008-2025", "Serbia",      "SRB", 2008L, 2025L, NA_character_,
    "KOS-2008-2025", "Kosovo",      "KOS", 2008L, 2025L, NA_character_,
    "UUU-1960-1990", "Unreach Par", "UUU", 1960L, 1990L, s_uuu,
    "UUU-1990-2025", "Leaf U",      "UUU", 1990L, 2025L, NA_character_,
    "QQQ-1990-2025", "Leaf Q",      "QQQ", 1990L, 2025L, NA_character_
  )
  cw <- tibble::tribble(
    ~polity_code,    ~polity_name, ~iso3_code, ~map_year_start, ~map_year_end,
    "FED-1920-1950", "Federation", "FED",      1920L,           1950L,
    "PAR-1950-2000", "Parent A",   "AAA",      1950L,           2000L,
    "TOP-1900-1950", "Top Union",  "XXX",      1900L,           1950L
  )
  wpp <- tibble::tribble(
    ~year, ~iso3c, ~population,
    1980L, "AAA",  5000000,
    1980L, "BBB",  2000000,
    1980L, "XXX",  4000000,
    1980L, "YYY",  1500000,
    1980L, "ZZZ",  1000000,
    1980L, "UUU",  3000000,
    1999L, "AAA",  6000000,
    1999L, "BBB",  2500000,
    2007L, "SRB",  7400000,
    2007L, "XKX",  1800000
  )
  list(polities = pol, crosswalk = cw, wpp = wpp)
}

# ==============================================================================
# 1. R/carbon_humified_diag.R invariants and edge cases
# ==============================================================================

testthat::test_that("humified diag conserves mass and excludes Stage 2", {
  fix <- .dmi_chw_fixture()
  d <- whep::diagnose_humified_weighting(fix$c_inputs, fix$march)

  testthat::expect_named(
    d,
    c("summary", "by_land_use", "cells", "soc_comparison")
  )
  testthat::expect_null(d$soc_comparison)
  testthat::expect_identical(nrow(d$summary), 1L)

  # Stage 1 (ESP) and Stage 2 (DEU-1871-1919 -> DEU-1990-2025) are excluded
  # from Stage 3 pooling, leaving 6 multi-row Stage-3 groups.
  testthat::expect_identical(d$summary$n_total_input_cells, 3L)
  testthat::expect_identical(d$summary$n_multi_row_cells, 2L)
  testthat::expect_identical(d$summary$n_multi_row_groups, 6L)

  # On (10.25, 51.25) cropland 1989, DEU-1871-1919 matched DEU-1990-2025 in
  # Stage 2, so ONLY F77+F78 pool onto POL-1945-2025 (1000 ha, not 1500 ha).
  c1_89 <- dplyr::filter(
    d$cells,
    .data$lon == 10.25,
    .data$year == 1989L,
    .data$land_use == "cropland"
  )
  testthat::expect_identical(
    c1_89$input_polities,
    "F77-1949-1990;F78-1949-1990"
  )
  testthat::expect_identical(c1_89$march_polities, "POL-1945-2025")
  testthat::expect_equal(c1_89$target_area_ha, 1000, tolerance = 1e-14)
  testthat::expect_equal(c1_89$discrepancy_area_w, 240, tolerance = 1e-12)
  testthat::expect_equal(
    c1_89$humified_c_diff_mgc_ha_yr,
    0.24,
    tolerance = 1e-12
  )

  # Negative covariance group (10.25 grassland 1989): area over-creates 135 Mg C
  g1_89 <- dplyr::filter(
    d$cells,
    .data$lon == 10.25,
    .data$year == 1989L,
    .data$land_use == "grassland"
  )
  testthat::expect_equal(g1_89$discrepancy_area_w, -135, tolerance = 1e-12)
  testthat::expect_true(g1_89$humified_frac_diff < 0)

  # Zero-covariance groups (constant h on natural; constant c on 11.25 grass)
  zero_cov <- dplyr::filter(
    d$cells,
    (.data$lon == 10.25 & .data$land_use == "natural") |
      (.data$lon == 11.25 & .data$land_use == "grassland")
  )
  testthat::expect_identical(nrow(zero_cov), 2L)
  testthat::expect_true(all(!zero_cov$affected))
  testthat::expect_equal(
    zero_cov$humified_frac_diff,
    c(0, 0),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    zero_cov$discrepancy_area_w,
    c(0, 0),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    zero_cov$humified_c_diff_tgc_yr,
    c(0, 0),
    tolerance = 1e-14
  )

  # Zero-C unequal-weight group matches .cbp_pool_multi_rows() fallback
  zc_row <- dplyr::filter(
    d$cells,
    .data$lon == 11.25,
    .data$land_use == "cropland"
  )
  testthat::expect_equal(zc_row$c_input_mgc_ha_yr, 0, tolerance = 1e-14)
  testthat::expect_equal(zc_row$humified_frac_area, 0.20, tolerance = 1e-14)
  testthat::expect_equal(zc_row$humified_frac_cmass, 0.25, tolerance = 1e-14)
  testthat::expect_equal(zc_row$humified_c_diff_mgc_ha_yr, 0, tolerance = 1e-14)
  testthat::expect_true(zc_row$affected)

  # Universal accounting & conservation invariants across EVERY multi-row group
  testthat::expect_lte(max(abs(d$cells$discrepancy_cmass_w)), 1e-12)
  testthat::expect_equal(
    d$cells$humified_c_true_w,
    d$cells$humified_c_cmass_w,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d$cells$discrepancy_area_w,
    d$cells$humified_c_true_w - d$cells$humified_c_area_w,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d$cells$humified_c_diff_mgc_ha_yr,
    d$cells$humified_frac_diff * d$cells$c_input_mgc_ha_yr,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d$cells$humified_c_diff_mgc_yr,
    d$cells$humified_c_diff_mgc_ha_yr * d$cells$target_area_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d$cells$humified_c_diff_tgc_yr,
    d$cells$humified_c_diff_mgc_yr / 1e6,
    tolerance = 1e-14
  )

  # Exact rollup conservation: cells -> by_land_use -> summary
  testthat::expect_identical(
    sum(d$by_land_use$n_multi_row_groups),
    d$summary$n_multi_row_groups
  )
  testthat::expect_identical(
    sum(d$by_land_use$n_affected_groups),
    d$summary$n_affected_groups
  )
  testthat::expect_equal(
    sum(d$by_land_use$total_discrepancy_area_w),
    d$summary$total_discrepancy_area_w,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(d$by_land_use$net_hc_diff_tgc_yr),
    d$summary$net_hc_diff_tgc_yr,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    sum(d$by_land_use$abs_hc_diff_tgc_yr),
    d$summary$abs_hc_diff_tgc_yr,
    tolerance = 1e-14
  )
  testthat::expect_gte(
    d$summary$abs_hc_diff_tgc_yr,
    abs(d$summary$net_hc_diff_tgc_yr)
  )
  # Annual mean conservation across 2 years (1989 and 1990)
  testthat::expect_equal(
    d$summary$mean_annual_net_hc_tgc_yr,
    d$summary$net_hc_diff_tgc_yr / 2,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    d$summary$mean_annual_abs_hc_tgc_yr,
    d$summary$abs_hc_diff_tgc_yr / 2,
    tolerance = 1e-14
  )

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_vals_gte(d$cells, "n_input_rows", 2L)
  pointblank::expect_col_vals_lte(
    dplyr::mutate(d$cells, abs_dc = abs(.data$discrepancy_cmass_w)),
    "abs_dc",
    1e-12
  )
  pointblank::expect_col_vals_not_null(
    d$summary,
    c(
      "n_total_input_cells",
      "n_multi_row_groups",
      "n_affected_groups",
      "max_abs_discrepancy_cmass_w"
    )
  )
})

testthat::test_that("humified diag is permutation and C-scale invariant", {
  crop_rf <- "cropland_rainfed_herbaceous"
  crop_ir <- "cropland_irrigated_herbaceous"
  f78 <- "F78-1949-1990"
  f77 <- "F77-1949-1990"
  deu <- "DEU-1990-2025"

  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~year, ~land_use,   ~c_input_mgc_ha_yr,
    ~humified_fraction, ~group_area_ha,
    10.25, 51.25, f78,          1989L, crop_rf,     1.0, 0.10, 600,
    10.25, 51.25, f77,          1989L, crop_rf,     5.0, 0.35, 400,
    10.25, 51.25, f78,          1989L, crop_ir,     6.0, 0.12, 250,
    10.25, 51.25, f77,          1989L, crop_ir,     1.5, 0.36, 250,
    11.25, 51.25, f78,          1990L, "grassland", 2.0, 0.15, 300,
    11.25, 51.25, f77,          1990L, "grassland", 4.0, 0.30, 700
  )
  march <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~year, ~land_use,   ~area_ha,
    10.25, 51.25, deu,          1989L, "cropland",  1000,
    11.25, 51.25, deu,          1990L, "grassland", 800
  )

  base <- whep::diagnose_humified_weighting(ci, march)

  # Grouped cropland target areas strictly sum to marched cropland area (1000)
  crop_rows <- dplyr::filter(base$cells, .data$lon == 10.25)
  testthat::expect_equal(sum(crop_rows$target_area_ha), 1000, tolerance = 1e-12)

  # Deterministic row permutations of both c_inputs and march are bit-identical
  ci_perms <- list(
    c(6L, 5L, 4L, 3L, 2L, 1L),
    c(3L, 1L, 5L, 2L, 6L, 4L),
    c(4L, 6L, 2L, 5L, 1L, 3L)
  )
  m_perms <- list(c(2L, 1L), c(1L, 2L), c(2L, 1L))
  for (k in seq_along(ci_perms)) {
    dp <- whep::diagnose_humified_weighting(
      ci[ci_perms[[k]], ],
      march[m_perms[[k]], ]
    )
    testthat::expect_identical(dp$cells, base$cells)
    testthat::expect_identical(dp$by_land_use, base$by_land_use)
    testthat::expect_identical(dp$summary, base$summary)
  }

  # Splitting a march row into duplicate keys summing to the same area_ha
  # yields identical target_area_ha and Tg C diffs.
  march_dup <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~year, ~land_use,   ~area_ha,
    10.25, 51.25, deu,          1989L, "cropland",  350,
    10.25, 51.25, deu,          1989L, "cropland",  650,
    11.25, 51.25, deu,          1990L, "grassland", 800
  )
  d_dup <- whep::diagnose_humified_weighting(ci, march_dup)
  testthat::expect_equal(d_dup$cells$target_area_ha, base$cells$target_area_ha)
  testthat::expect_equal(
    d_dup$cells$humified_c_diff_tgc_yr,
    base$cells$humified_c_diff_tgc_yr,
    tolerance = 1e-14
  )

  # Linear scaling of c_input_mgc_ha_yr by 3.5 preserves humified fractions and
  # scales all humified-C discrepancies & mass shifts by exactly 3.5.
  ci_k <- dplyr::mutate(ci, c_input_mgc_ha_yr = .data$c_input_mgc_ha_yr * 3.5)
  d_k <- whep::diagnose_humified_weighting(ci_k, march)
  testthat::expect_equal(
    d_k$cells$humified_frac_area,
    base$cells$humified_frac_area,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    d_k$cells$humified_frac_cmass,
    base$cells$humified_frac_cmass,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    d_k$cells$discrepancy_area_w,
    base$cells$discrepancy_area_w * 3.5,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_k$cells$humified_c_diff_tgc_yr,
    base$cells$humified_c_diff_tgc_yr * 3.5,
    tolerance = 1e-14
  )

  # Area-less march with year + land_use falls back to pooled group_area_ha
  march_no_area <- dplyr::select(march, -"area_ha")
  d_na <- whep::diagnose_humified_weighting(ci, march_no_area)
  testthat::expect_equal(
    d_na$cells$target_area_ha,
    d_na$cells$weight_sum,
    tolerance = 1e-14
  )
})

testthat::test_that("humified diag guards 0-row, missing cols, and SOC mocks", {
  fix <- .dmi_chw_fixture()

  # 0-row typed c_inputs and 0-row static/full march
  d_ci0 <- whep::diagnose_humified_weighting(fix$c_inputs[0L, ], fix$march)
  d_m0 <- whep::diagnose_humified_weighting(fix$c_inputs, fix$march[0L, ])
  d_st0 <- whep::diagnose_humified_weighting(
    fix$c_inputs,
    dplyr::select(fix$march[0L, ], "lon", "lat", "polity_code")
  )
  for (res in list(d_ci0, d_m0, d_st0)) {
    testthat::expect_identical(nrow(res$cells), 0L)
    testthat::expect_identical(nrow(res$by_land_use), 0L)
    testthat::expect_identical(nrow(res$summary), 1L)
    testthat::expect_identical(res$summary$n_multi_row_groups, 0L)
    testthat::expect_identical(res$summary$n_affected_cells, 0L)
    testthat::expect_equal(res$summary$max_abs_discrepancy_cmass_w, 0)
  }
  testthat::expect_identical(d_ci0$summary$n_total_input_cells, 0L)
  testthat::expect_identical(d_m0$summary$n_total_input_cells, 3L)

  # Dropping each required column of c_inputs aborts with whep_chw_missing_cols
  req_ci <- c(
    "lon",
    "lat",
    "polity_code",
    "year",
    "land_use",
    "c_input_mgc_ha_yr",
    "humified_fraction"
  )
  for (col in req_ci) {
    testthat::expect_error(
      whep::diagnose_humified_weighting(
        dplyr::select(fix$c_inputs, -dplyr::all_of(col)),
        fix$march
      ),
      class = "whep_chw_missing_cols"
    )
  }

  # Dropping each required column of march aborts with whep_chw_missing_cols
  for (col in c("lon", "lat", "polity_code")) {
    testthat::expect_error(
      whep::diagnose_humified_weighting(
        fix$c_inputs,
        dplyr::select(fix$march, -dplyr::all_of(col))
      ),
      class = "whep_chw_missing_cols"
    )
  }

  # Non-df inputs and clay/model guards
  testthat::expect_error(
    whep::diagnose_humified_weighting(list(), fix$march),
    class = "whep_chw_invalid_input"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(fix$c_inputs, list()),
    class = "whep_chw_invalid_input"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(fix$c_inputs, fix$march, climate = 1L),
    class = "whep_chw_invalid_input"
  )
  clim_min <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "POL-1945-2025",
    year = 1989L,
    climate_modifier = 0.85
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(
      fix$c_inputs,
      fix$march,
      climate = clim_min,
      clay = NULL
    ),
    class = "whep_chw_missing_clay"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(
      fix$c_inputs,
      fix$march,
      climate = clim_min,
      clay = "bad"
    ),
    class = "whep_chw_invalid_input"
  )
  testthat::expect_error(
    whep::diagnose_humified_weighting(
      fix$c_inputs,
      fix$march,
      model = "invalid_soc_model"
    ),
    class = "rlang_error"
  )

  # Direct helper checks on .chw_safe_* with empty, NA, NaN, and Inf inputs
  bad_num <- c(NA_real_, NaN, Inf, -Inf)
  testthat::expect_true(is.na(whep:::.chw_safe_max(numeric(0))))
  testthat::expect_true(is.na(whep:::.chw_safe_mean(numeric(0))))
  testthat::expect_true(is.na(whep:::.chw_safe_sum(numeric(0))))
  testthat::expect_true(is.na(whep:::.chw_safe_max(bad_num)))
  testthat::expect_true(is.na(whep:::.chw_safe_mean(bad_num)))
  testthat::expect_true(is.na(whep:::.chw_safe_sum(bad_num)))
  testthat::expect_equal(whep:::.chw_safe_max(c(bad_num, -3, 7)), 7)
  testthat::expect_equal(whep:::.chw_safe_mean(c(bad_num, 2, 6)), 4)
  testthat::expect_equal(whep:::.chw_safe_sum(c(bad_num, 2, 6)), 8)

  # Mocked build_carbon_balance(): empty output & identical zero-delta output
  clim_ok <- dplyr::mutate(clim_min, clay_pct = 20)
  empty_soc <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    land_use = character(),
    year = integer(),
    area_ha = numeric(),
    stock_mgc_ha = numeric(),
    rate_mgc_ha = numeric(),
    son_change_kgn_ha = numeric()
  )
  testthat::local_mocked_bindings(
    build_carbon_balance = function(...) empty_soc,
    .package = "whep"
  )
  d_soc0 <- whep::diagnose_humified_weighting(
    fix$c_inputs,
    fix$march,
    climate = clim_ok
  )
  testthat::expect_identical(d_soc0$soc_comparison$summary$n_rows, 0L)
  testthat::expect_identical(d_soc0$soc_comparison$summary$n_affected_rows, 0L)
  testthat::expect_true(is.na(d_soc0$soc_comparison$summary$end_year))
  testthat::expect_equal(
    d_soc0$soc_comparison$summary$max_abs_stock_diff_mgc_ha,
    0
  )

  same_soc <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "POL-1945-2025",
    land_use = "cropland",
    year = 1989L,
    area_ha = 1000,
    stock_mgc_ha = 50,
    rate_mgc_ha = 0.2,
    son_change_kgn_ha = 8
  )
  testthat::local_mocked_bindings(
    build_carbon_balance = function(...) same_soc,
    .package = "whep"
  )
  d_soc_same <- whep::diagnose_humified_weighting(
    fix$c_inputs,
    fix$march,
    model = "rothc",
    climate = clim_ok
  )
  testthat::expect_identical(d_soc_same$soc_comparison$model, "rothc")
  testthat::expect_identical(d_soc_same$soc_comparison$summary$n_rows, 1L)
  testthat::expect_identical(
    d_soc_same$soc_comparison$summary$n_affected_rows,
    0L
  )
  testthat::expect_equal(
    d_soc_same$soc_comparison$summary$end_year_abs_stock_diff_tgc,
    0
  )
})

# ==============================================================================
# 2. R/consolidate_j4_diag.R invariants and edge cases
# ==============================================================================

testthat::test_that("GLS kernel obeys unbiasedness, equivariance, and z laws", {
  # Exact GLS identities across k = 2, 3, 4, 5 unequal-variance sources
  s_all <- c(0.05, 0.08, 0.12, 0.15, 0.22)
  y_all <- c(4.60, 4.65, 4.58, 4.71, 4.55)
  for (k in 2:5) {
    rho_mat <- matrix(0.45, nrow = k, ncol = k)
    diag(rho_mat) <- 1
    s_k <- s_all[seq_len(k)]
    y_k <- y_all[seq_len(k)]
    sigma <- outer(s_k, s_k) * rho_mat
    inv_sig <- solve(sigma)
    ones <- rep(1, k)
    w_ref <- as.numeric(inv_sig %*% ones) /
      as.numeric(t(ones) %*% inv_sig %*% ones)
    mu_ref <- sum(w_ref * y_k)
    sd_ref <- sqrt(as.numeric(t(w_ref) %*% sigma %*% w_ref))

    gls <- whep:::.cj4_solve_gls(
      y_k,
      s_k,
      rho_mat,
      sources = paste0("S", seq_len(k))
    )
    testthat::expect_equal(sum(gls$weights), 1, tolerance = 1e-12)
    testthat::expect_equal(gls$weights, w_ref, tolerance = 1e-12)
    testthat::expect_equal(gls$mu, mu_ref, tolerance = 1e-12)
    testthat::expect_equal(gls$sd_pool, sd_ref, tolerance = 1e-12)
  }

  # Equal-variance equicorrelated k = 4 pooled SD grows monotonically with rho
  rhos <- c(0, 0.25, 0.5, 0.75, 0.95)
  sds_mono <- vapply(
    rhos,
    function(r) {
      rm <- matrix(r, nrow = 4L, ncol = 4L)
      diag(rm) <- 1
      whep:::.cj4_solve_gls(
        c(1, 2, 3, 4),
        rep(0.1, 4L),
        rm,
        paste0("S", 1:4)
      )$sd_pool
    },
    numeric(1L)
  )
  testthat::expect_equal(
    sds_mono,
    0.1 * sqrt((1 + 3 * rhos) / 4),
    tolerance = 1e-12
  )
  testthat::expect_true(all(diff(sds_mono) > 0))

  # High-asymmetry suppression: s1/s2 = 0.25 < rho = 0.8 gives w2 < 0, w1 > 1
  r2_hi <- matrix(c(1, 0.8, 0.8, 1), nrow = 2L)
  gls_sup <- whep:::.cj4_solve_gls(
    c(10, 12),
    c(0.05, 0.20),
    r2_hi,
    c("A", "B")
  )
  testthat::expect_equal(sum(gls_sup$weights), 1, tolerance = 1e-12)
  testthat::expect_gt(gls_sup$weights[[1L]], 1)
  testthat::expect_lt(gls_sup$weights[[2L]], 0)
  testthat::expect_lt(gls_sup$sd_pool, 0.05)

  # Linear shift equivariance & log scale equivariance
  sp2 <- whep:::.cj4_parse_source_corr(
    tibble::tibble(source_a = "A", source_b = "B", rho = 0.6)
  )
  lin0 <- whep:::.cj4_combine_linear_corr(
    c(10, 14),
    c(1.0, 2.0),
    c("A", "B"),
    conflict_z = 3,
    corr_spec = sp2
  )
  lin_sh <- whep:::.cj4_combine_linear_corr(
    c(10, 14) + 50,
    c(1.0, 2.0),
    c("A", "B"),
    conflict_z = 3,
    corr_spec = sp2
  )
  testthat::expect_equal(lin_sh$value, lin0$value + 50, tolerance = 1e-12)
  testthat::expect_equal(lin_sh$sd_out, lin0$sd_out, tolerance = 1e-12)
  testthat::expect_equal(lin_sh$max_z, lin0$max_z, tolerance = 1e-12)

  log0 <- whep:::.cj4_combine_log_corr(
    c(100, 120),
    c(0.05, 0.08),
    c("A", "B"),
    conflict_z = 3,
    corr_spec = sp2
  )
  log_sc <- whep:::.cj4_combine_log_corr(
    c(100, 120) * 7.5,
    c(0.05, 0.08),
    c("A", "B"),
    conflict_z = 3,
    corr_spec = sp2
  )
  testthat::expect_equal(log_sc$value, log0$value * 7.5, tolerance = 1e-11)
  testthat::expect_equal(log_sc$sd_out, log0$sd_out, tolerance = 1e-12)
  testthat::expect_equal(log_sc$max_z, log0$max_z, tolerance = 1e-12)

  # Positive correlation amplifies pairwise z-score by inverse sqrt(1 - rho)
  r2_0 <- diag(1, 2L)
  r2_06 <- matrix(c(1, 0.6, 0.6, 1), nrow = 2L)
  z_ind <- whep:::.cj4_max_pairwise_z_corr(c(1, 1.3), c(0.1, 0.1), r2_0)
  z_cor <- whep:::.cj4_max_pairwise_z_corr(c(1, 1.3), c(0.1, 0.1), r2_06)
  testthat::expect_equal(z_cor, z_ind / sqrt(1 - 0.6), tolerance = 1e-12)
  testthat::expect_gt(z_cor, z_ind)

  # All-zero log pooling returns exact zero with no conflict
  log_zero <- whep:::.cj4_combine_log_corr(
    c(0, 0),
    c(0.1, 0.1),
    c("A", "B"),
    conflict_z = 2,
    corr_spec = sp2
  )
  testthat::expect_equal(log_zero$value, 0)
  testthat::expect_equal(log_zero$sd_out, 0)
  testthat::expect_false(log_zero$conflict)
  testthat::expect_equal(log_zero$max_z, 0)
})

testthat::test_that("j4 diag obeys accounting, zero-rho, and order laws", {
  panel <- .dmi_j4_panel()
  prio <- c(
    FAOSTAT_prod = 1L,
    FAOSTAT_FBS_New = 2L,
    FAOSTAT_FBS_New_rebased = 3L,
    FAOSTAT_FBS_Old_rebased = 4L
  )
  corr_def <- whep::default_source_correlations()

  d <- whep::diagnose_precision_pooling(
    panel,
    value_col = value,
    source_col = source,
    priority = prio,
    .by = "polity",
    conflict_z = 2.0,
    source_correlation = corr_def
  )

  testthat::expect_named(d, c("summary", "cells"))
  testthat::expect_identical(
    d$summary$regime,
    c("priority", "precision_indep", "precision_corr")
  )

  # Exact cell-count and conflict accounting
  testthat::expect_identical(d$summary$n_cells, rep(4L, 3L))
  testthat::expect_identical(d$summary$n_overlap_cells, rep(3L, 3L))
  testthat::expect_identical(d$summary$n_correlated_cells, c(0L, 0L, 2L))
  testthat::expect_true(all(
    d$summary$n_correlated_cells <= d$summary$n_overlap_cells
  ))
  testthat::expect_true(all(d$summary$n_overlap_cells <= d$summary$n_cells))
  testthat::expect_identical(
    d$summary$n_conflicts,
    c(
      as.integer(sum(d$cells$conflict_priority)),
      as.integer(sum(d$cells$conflict_indep)),
      as.integer(sum(d$cells$conflict_corr))
    )
  )

  # Identity rows in summary: priority vs priority == 0; indep vs indep == 0 / 1
  testthat::expect_equal(d$summary$median_rel_shift_vs_priority[[1L]], 0)
  testthat::expect_equal(d$summary$max_rel_shift_vs_priority[[1L]], 0)
  testthat::expect_equal(d$summary$median_rel_shift_vs_indep[[2L]], 0)
  testthat::expect_equal(d$summary$max_rel_shift_vs_indep[[2L]], 0)
  testthat::expect_equal(d$summary$median_sd_inflation[[2L]], 1)
  testthat::expect_equal(d$summary$max_sd_inflation[[2L]], 1)
  testthat::expect_equal(d$summary$median_sd_inflation_corr[[2L]], 1)
  testthat::expect_equal(d$summary$max_sd_inflation_corr[[2L]], 1)

  # Planted 2013 cell: correlated pair triggers conflict_corr >= conflict_indep
  c2013 <- dplyr::filter(d$cells, .data$year == 2013L)
  testthat::expect_true(c2013$is_overlap)
  testthat::expect_true(c2013$has_correlation)
  testthat::expect_gt(c2013$sd_inflation_corr_vs_indep, 1)
  testthat::expect_true(c2013$conflict_corr)

  # Uncorrelated overlap (2012) & single-source (2011) have zero corr delta
  uncorr <- dplyr::filter(d$cells, .data$year %in% c(2011L, 2012L))
  testthat::expect_true(all(!uncorr$has_correlation))
  testthat::expect_equal(
    uncorr$rel_shift_corr_vs_indep,
    c(0, 0),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    uncorr$sd_inflation_corr_vs_indep,
    c(1, 1),
    tolerance = 1e-14
  )

  # Zero-delta invariant when rho == 0 or source_correlation == NULL
  for (zero_corr in list(NULL, whep::default_source_correlations(rho = 0))) {
    d0 <- whep::diagnose_precision_pooling(
      panel,
      priority = prio,
      .by = "polity",
      source_correlation = zero_corr
    )
    testthat::expect_identical(d0$summary$n_correlated_cells, c(0L, 0L, 0L))
    testthat::expect_true(all(!d0$cells$has_correlation))
    testthat::expect_equal(
      d0$cells$value_corr,
      d0$cells$value_indep,
      tolerance = 1e-14
    )
    testthat::expect_equal(
      d0$cells$sd_log_corr,
      d0$cells$sd_log_indep,
      tolerance = 1e-14
    )
    testthat::expect_true(all(d0$cells$rel_shift_corr_vs_indep == 0))
    testthat::expect_true(all(d0$cells$sd_inflation_corr_vs_indep == 1))
  }

  # Graph non-edge check: both S1 and S3 appear in corr_spec$nodes via S2,
  # but rho(S1, S3) == 0 -> has_correlation must be FALSE.
  chain_corr <- tibble::tribble(
    ~source_a, ~source_b, ~rho,
    "S1",      "S2",      0.5,
    "S2",      "S3",      0.5
  )
  chain_panel <- tibble::tribble(
    ~year, ~polity, ~source, ~fao_flag, ~value,
    2010L, "ESP",   "S1",    "A",       100,
    2010L, "ESP",   "S3",    "A",       110
  )
  d_chain <- whep::diagnose_precision_pooling(
    chain_panel,
    priority = c(S1 = 1L, S2 = 2L, S3 = 3L),
    .by = "polity",
    source_correlation = chain_corr
  )
  testthat::expect_true(d_chain$cells$is_overlap)
  testthat::expect_false(d_chain$cells$has_correlation)
  testthat::expect_equal(d_chain$cells$rel_shift_corr_vs_indep, 0)
  testthat::expect_equal(d_chain$cells$sd_inflation_corr_vs_indep, 1)

  # Permutation & pair-symmetry invariance across panel and source_correlation
  corr_flip <- tibble::tibble(
    source_a = rev(corr_def$source_b),
    source_b = rev(corr_def$source_a),
    rho = rev(corr_def$rho)
  )
  perm_idx <- c(8L, 3L, 6L, 1L, 7L, 4L, 2L, 5L)
  d_perm <- whep::diagnose_precision_pooling(
    panel[perm_idx, ],
    priority = prio,
    .by = "polity",
    conflict_z = 2.0,
    source_correlation = corr_flip
  )
  testthat::expect_equal(d_perm$summary, d$summary, tolerance = 1e-12)
  testthat::expect_equal(
    dplyr::arrange(d_perm$cells, .data$polity, .data$year),
    dplyr::arrange(d$cells, .data$polity, .data$year),
    tolerance = 1e-12
  )

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(
    d$summary,
    c(
      "regime",
      "n_cells",
      "n_overlap_cells",
      "n_correlated_cells",
      "n_conflicts",
      "median_sd_inflation",
      "max_sd_inflation"
    )
  )
  pointblank::expect_col_vals_gte(d$summary, "n_cells", 0L)
  pointblank::expect_col_vals_gte(
    d$cells,
    "sd_inflation_corr_vs_indep",
    1 - 1e-12
  )
})

testthat::test_that("j4 diag handles 0-row, bad specs, NA/Inf, and dup SPD", {
  panel <- .dmi_j4_panel()
  prio <- c(
    FAOSTAT_prod = 1L,
    FAOSTAT_FBS_New = 2L,
    FAOSTAT_FBS_New_rebased = 3L,
    FAOSTAT_FBS_Old_rebased = 4L
  )

  # 0-row typed panel
  d_empty <- whep::diagnose_precision_pooling(
    panel[0L, ],
    priority = prio,
    .by = "polity"
  )
  testthat::expect_identical(nrow(d_empty$cells), 0L)
  testthat::expect_identical(nrow(d_empty$summary), 3L)
  testthat::expect_identical(d_empty$summary$n_cells, c(0L, 0L, 0L))
  testthat::expect_identical(d_empty$summary$n_conflicts, c(0L, 0L, 0L))
  testthat::expect_true(all(is.na(d_empty$summary$median_sd_log)))

  # Missing required columns on source_correlation
  corr_base <- tibble::tibble(source_a = "A", source_b = "B", rho = 0.5)
  for (col in c("source_a", "source_b", "rho")) {
    testthat::expect_error(
      whep:::.cj4_parse_source_corr(
        dplyr::select(corr_base, -dplyr::all_of(col))
      ),
      class = "whep_source_correlation_error"
    )
  }

  # Range errors on default_source_correlations() and .cj4_validate_rho_vec()
  bad_rhos <- list(
    -0.01,
    0.991,
    1,
    NA_real_,
    NaN,
    Inf,
    -Inf,
    "0.5",
    c(0.1, 0.2)
  )
  for (bad_rho in bad_rhos) {
    testthat::expect_error(
      whep::default_source_correlations(rho = bad_rho),
      class = "whep_source_correlation_range_error"
    )
  }

  # NPD 3-source correlation matrix aborts with npd error class
  npd_tbl <- tibble::tribble(
    ~source_a, ~source_b, ~rho,
    "A",       "B",       0.9,
    "B",       "C",       0.9
  )
  testthat::expect_error(
    whep:::.cj4_parse_source_corr(npd_tbl),
    class = "whep_source_correlation_npd_error"
  )

  # Self-correlation, duplicate unordered pair, NA/empty names, bad types
  testthat::expect_error(
    whep:::.cj4_parse_source_corr(
      tibble::tibble(source_a = "A", source_b = "A", rho = 0.5)
    ),
    class = "whep_source_correlation_error"
  )
  testthat::expect_error(
    whep:::.cj4_parse_source_corr(
      tibble::tibble(
        source_a = c("A", "B"),
        source_b = c("B", "A"),
        rho = c(0.5, 0.5)
      )
    ),
    class = "whep_source_correlation_error"
  )
  testthat::expect_error(
    whep:::.cj4_parse_source_corr(
      tibble::tibble(source_a = NA_character_, source_b = "B", rho = 0.5)
    ),
    class = "whep_source_correlation_error"
  )
  testthat::expect_error(
    whep:::.cj4_parse_source_corr(
      tibble::tibble(source_a = "", source_b = "B", rho = 0.5)
    ),
    class = "whep_source_correlation_error"
  )
  testthat::expect_error(
    whep:::.cj4_parse_source_corr("not_a_spec"),
    class = "whep_source_correlation_error"
  )

  # List forms (column-list and record-list) match tibble; malformed lists abort
  col_list <- list(source_a = "A", source_b = "B", rho = 0.5)
  rec_list <- list(list(source_a = "A", source_b = "B", rho = 0.5))
  testthat::expect_identical(
    whep:::.cj4_parse_source_corr(col_list)$corr_mat,
    whep:::.cj4_parse_source_corr(corr_base)$corr_mat
  )
  testthat::expect_identical(
    whep:::.cj4_parse_source_corr(rec_list)$corr_mat,
    whep:::.cj4_parse_source_corr(corr_base)$corr_mat
  )
  testthat::expect_null(whep:::.cj4_parse_source_corr(list()))
  testthat::expect_error(
    whep:::.cj4_parse_source_corr(
      list(source_a = c("A", "B"), source_b = "C", rho = 0.5)
    ),
    class = "whep_source_correlation_error"
  )
  testthat::expect_error(
    whep:::.cj4_parse_source_corr(list("not_a_record")),
    class = "whep_source_correlation_error"
  )
  testthat::expect_error(
    whep:::.cj4_parse_source_corr(
      list(list(source_a = c("A", "X"), source_b = "B", rho = 0.5))
    ),
    class = "whep_source_correlation_error"
  )

  # Duplicate source names in cell:
  # - c("A", "A") alone returns NULL (no cross-source nonzero correlation)
  # - c("A", "A", "B") with rho = 0.5 is SPD (min_eig = 1 - 0.5*sqrt(2) > 0)
  # - c("A", "A", "B") with rho = 0.8 is NPD (min_eig = 1 - 0.8*sqrt(2) < 0)
  sp_05 <- whep:::.cj4_parse_source_corr(
    tibble::tibble(source_a = "A", source_b = "B", rho = 0.5)
  )
  sp_08 <- whep:::.cj4_parse_source_corr(
    tibble::tibble(source_a = "A", source_b = "B", rho = 0.8)
  )
  testthat::expect_null(whep:::.cj4_build_cell_corr(c("A", "A"), sp_05))
  cm_05 <- whep:::.cj4_build_cell_corr(c("A", "A", "B"), sp_05)
  gls_05 <- whep:::.cj4_solve_gls(
    c(1, 1.1, 1.2),
    c(0.1, 0.1, 0.1),
    cm_05,
    c("A", "A", "B")
  )
  testthat::expect_equal(sum(gls_05$weights), 1, tolerance = 1e-12)
  cm_08 <- whep:::.cj4_build_cell_corr(c("A", "A", "B"), sp_08)
  testthat::expect_error(
    whep:::.cj4_solve_gls(
      c(1, 1.1, 1.2),
      c(0.1, 0.1, 0.1),
      cm_08,
      c("A", "A", "B")
    ),
    class = "whep_source_correlation_npd_error"
  )

  # Non-finite values (NA, NaN, Inf, -Inf) in panel do not fabricate overlap
  p_nf <- tibble::tribble(
    ~year, ~polity, ~source,                   ~fao_flag, ~value,
    2010L, "ESP",   "FAOSTAT_FBS_New",         "A",       100,
    2010L, "ESP",   "FAOSTAT_FBS_Old_rebased", "A",       Inf,
    2011L, "ESP",   "FAOSTAT_FBS_New",         "A",       NA_real_,
    2011L, "ESP",   "FAOSTAT_FBS_Old_rebased", "A",       105,
    2012L, "ESP",   "FAOSTAT_FBS_New",         "A",       NaN,
    2012L, "ESP",   "FAOSTAT_FBS_Old_rebased", "A",       -Inf
  )
  d_nf <- whep::diagnose_precision_pooling(
    p_nf,
    priority = prio,
    .by = "polity"
  )
  testthat::expect_identical(d_nf$summary$n_overlap_cells, c(0L, 0L, 0L))
  testthat::expect_identical(d_nf$summary$n_correlated_cells, c(0L, 0L, 0L))
  testthat::expect_false(any(is.nan(d_nf$cells$rel_shift_corr_vs_indep)))
  testthat::expect_false(any(is.infinite(d_nf$cells$rel_shift_corr_vs_indep)))

  # Helper edge cases for rel_shift and sd_ratio
  testthat::expect_equal(
    whep:::.cj4_diag_rel_shift(c(0, 5, 10, NA, Inf), c(0, 0, 5, 5, 5)),
    c(0, NA_real_, 1, NA_real_, NA_real_)
  )
  testthat::expect_equal(
    whep:::.cj4_diag_sd_ratio(c(0, 0.1, 0.2, 0.1, NA), c(0, 0, 0.1, -0.1, 0.1)),
    c(1, NA_real_, 2, NA_real_, NA_real_)
  )

  # Validation errors on diagnose_precision_pooling
  testthat::expect_error(
    whep::diagnose_precision_pooling(list(), priority = prio),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(panel, priority = NULL),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(
      panel,
      value_col = value,
      source_col = source,
      priority = prio,
      .by = "polity",
      time_col = year,
      42L
    ),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(panel, priority = prio, mode = "priority"),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(
      panel,
      priority = prio,
      include_uncertainty = FALSE
    ),
    class = "whep_j4_diagnostic_error"
  )
  testthat::expect_error(
    whep::diagnose_precision_pooling(panel, priority = prio, verbose = TRUE),
    class = "whep_j4_diagnostic_error"
  )
})

# ==============================================================================
# 3. R/bilateral_unit_dedup_diag.R invariants and edge cases
# ==============================================================================

testthat::test_that("bilateral dedup diag obeys conservation and family zero", {
  fra <- "FRA-1919-2025"
  deu <- "DEU-1990-2025"
  # Clean fixture with same-unit AND same-unit-family mirrors ("Head",
  # "1000 Head", "1000 heads" all belong to the "heads" dedup family).
  clean_btd <- tibble::tribble(
    ~year, ~polity_code, ~partner_polity_code, ~element, ~item_cbs_code,
    ~unit,        ~value,
    2016L, fra,          deu,                  "export", 1053L, "heads",  10000,
    2016L, deu,          fra,                  "import", 1053L, "Head",   9800,
    2016L, deu,          fra,                  "import", 1053L,
    "1000 Head",  9.8,
    2016L, deu,          fra,                  "import", 1053L,
    "1000 heads", 9.8,
    2016L, fra,          deu,                  "export", 2511L, "tonnes", 500,
    2016L, deu,          fra,                  "import", 2511L, "tonnes", 495
  )
  clean_cbs <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~unit,    ~export, ~import,
    2016L, 1053L,          fra,          "heads",  10000,   0,
    2016L, 1053L,          deu,          "heads",  0,       10000,
    2016L, 2511L,          fra,          "tonnes", 500,     0,
    2016L, 2511L,          deu,          "tonnes", 0,       500
  )
  d_clean <- whep::diagnose_bilateral_unit_dedup(clean_btd, clean_cbs)
  testthat::expect_identical(d_clean$summary$n_rows_dropped, 0L)
  testthat::expect_equal(d_clean$summary$value_dropped_heads, 0)
  testthat::expect_equal(d_clean$summary$value_dropped_tonnes, 0)
  testthat::expect_identical(d_clean$summary$n_items_affected, 0L)
  testthat::expect_identical(d_clean$summary$n_matrices_shifted, 0L)
  testthat::expect_equal(d_clean$summary$max_export_weighted_tvd, 0)

  # Planted multi-year defects (duplicate export rows, mixed-case elements,
  # heads/tonnes/other drops, live & non-live items, IPF shift).
  fix <- .dmi_bud_fixture()
  d <- whep::diagnose_bilateral_unit_dedup(fix$btd, fix$cbs)
  yiu <- d$by_year_item_unit
  bu <- d$by_unit
  ipf <- d$ipf_shifts
  s <- d$summary

  # Exact row and value conservation on by_year_item_unit
  testthat::expect_identical(
    yiu$n_rows_legacy + yiu$n_rows_dropped,
    yiu$n_rows_by_unit
  )
  testthat::expect_equal(
    yiu$value_legacy + yiu$value_dropped,
    yiu$value_by_unit,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    yiu$share_value_dropped,
    dplyr::if_else(
      yiu$value_by_unit > 0,
      yiu$value_dropped / yiu$value_by_unit,
      0
    ),
    tolerance = 1e-14
  )

  # Exact rollup conservation across by_unit and summary
  testthat::expect_identical(
    bu$n_rows_legacy + bu$n_rows_dropped,
    bu$n_rows_by_unit
  )
  testthat::expect_equal(
    bu$value_legacy + bu$value_dropped,
    bu$value_by_unit,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    as.integer(sum(bu$n_rows_by_unit)),
    s$n_rows_by_unit
  )
  testthat::expect_identical(
    as.integer(sum(bu$n_rows_legacy)),
    s$n_rows_legacy
  )
  testthat::expect_identical(
    as.integer(sum(bu$n_rows_dropped)),
    s$n_rows_dropped
  )
  testthat::expect_lte(s$n_rows_by_unit, s$n_rows_input)
  testthat::expect_lte(s$n_rows_legacy, s$n_rows_by_unit)
  testthat::expect_identical(
    s$n_rows_dropped_heads + s$n_rows_dropped_tonnes + s$n_rows_dropped_other,
    s$n_rows_dropped
  )
  testthat::expect_identical(
    s$n_live_items_affected + s$n_non_live_items_affected,
    s$n_items_affected
  )

  # Exact planted counts: 1 heads drop (15000), 2 tonnes drops (20 + 25 = 45),
  # 1 litres drop (other) across years 2014..2018.
  testthat::expect_identical(s$n_rows_dropped, 4L)
  testthat::expect_identical(s$n_rows_dropped_heads, 1L)
  testthat::expect_identical(s$n_rows_dropped_tonnes, 2L)
  testthat::expect_identical(s$n_rows_dropped_other, 1L)
  testthat::expect_equal(s$value_dropped_heads, 15000)
  testthat::expect_equal(s$value_dropped_tonnes, 45)
  testthat::expect_identical(s$year_min_dropped, 2014L)
  testthat::expect_identical(s$year_max_dropped, 2018L)
  testthat::expect_identical(s$n_live_items_affected, 1L)
  testthat::expect_identical(s$n_non_live_items_affected, 1L)

  # IPF margin-total conservation and boundedness
  testthat::expect_identical(nrow(ipf), 2L)
  testthat::expect_equal(
    ipf$total_flow_legacy,
    ipf$total_flow_by_unit,
    tolerance = 1e-8
  )
  testthat::expect_true(all(ipf$l1_diff >= ipf$max_abs_cell_diff - 1e-12))
  testthat::expect_true(all(
    ipf$export_weighted_tvd >= 0 & ipf$export_weighted_tvd <= 1
  ))

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_vals_gte(yiu, "n_rows_dropped", 0L)
  pointblank::expect_col_vals_between(yiu, "share_value_dropped", 0, 1)
  pointblank::expect_col_vals_between(ipf, "export_weighted_tvd", 0, 1)
})

testthat::test_that("bilateral dedup diag is permutation-invariant + TVD", {
  fix <- .dmi_bud_fixture()
  base <- whep::diagnose_bilateral_unit_dedup(fix$btd, fix$cbs)

  btd_perms <- list(
    rev(seq_len(nrow(fix$btd))),
    c(7L, 2L, 13L, 4L, 1L, 11L, 5L, 9L, 3L, 12L, 6L, 10L, 8L),
    c(13L, 1L, 8L, 3L, 10L, 5L, 12L, 7L, 2L, 9L, 4L, 11L, 6L)
  )
  cbs_perms <- list(
    rev(seq_len(nrow(fix$cbs))),
    c(3L, 5L, 1L, 4L, 2L),
    c(2L, 4L, 1L, 5L, 3L)
  )
  for (k in seq_along(btd_perms)) {
    dp <- whep::diagnose_bilateral_unit_dedup(
      fix$btd[btd_perms[[k]], ],
      fix$cbs[cbs_perms[[k]], ]
    )
    testthat::expect_identical(dp$by_year_item_unit, base$by_year_item_unit)
    testthat::expect_identical(dp$by_unit, base$by_unit)
    testthat::expect_equal(dp$ipf_shifts, base$ipf_shifts, tolerance = 1e-12)
    testthat::expect_equal(dp$summary, base$summary, tolerance = 1e-12)
  }

  # .bud_partner_tvd() axioms: bounds, identity, row-scaling, exact weights
  ref <- matrix(c(30, 10, 0, 70, 30, 0, 0, 60, 0), nrow = 3L)
  mat <- matrix(c(50, 20, 0, 50, 80, 0, 0, 0, 0), nrow = 3L)
  # Row 1 (weight 100): (0.3, 0.7, 0) vs (0.5, 0.5, 0) -> TVD 0.2
  # Row 2 (weight 100): (0.1, 0.3, 0.6) vs (0.2, 0.8, 0) -> TVD 0.6
  # Row 3 (weight 0): inactive
  testthat::expect_equal(
    whep:::.bud_partner_tvd(mat, ref),
    0.4,
    tolerance = 1e-12
  )
  testthat::expect_equal(whep:::.bud_partner_tvd(ref, ref), 0)
  scaled <- diag(c(0.25, 4, 9)) %*% ref
  testthat::expect_equal(
    whep:::.bud_partner_tvd(scaled, ref),
    0,
    tolerance = 1e-12
  )
  testthat::expect_true(is.na(whep:::.bud_partner_tvd(mat, NULL)))
  testthat::expect_equal(whep:::.bud_partner_tvd(NULL, ref), 1)
})

testthat::test_that("bilateral dedup diag handles 0-row, bad cols, and NA", {
  fix <- .dmi_bud_fixture()

  # 0-row typed btd with NULL cbs, populated cbs, and 0-row cbs
  for (cbs_arg in list(NULL, fix$cbs, fix$cbs[0L, ])) {
    d0 <- whep::diagnose_bilateral_unit_dedup(fix$btd[0L, ], cbs = cbs_arg)
    testthat::expect_identical(nrow(d0$by_year_item_unit), 0L)
    testthat::expect_identical(nrow(d0$by_unit), 0L)
    testthat::expect_identical(nrow(d0$ipf_shifts), 0L)
    testthat::expect_identical(nrow(d0$summary), 1L)
    testthat::expect_identical(d0$summary$n_rows_input, 0L)
    testthat::expect_identical(d0$summary$n_rows_dropped, 0L)
    testthat::expect_identical(d0$summary$has_cbs, !is.null(cbs_arg))
  }

  # Missing each required column of btd aborts with whep_btd_schema
  req_btd <- c(
    "year",
    "polity_code",
    "partner_polity_code",
    "element",
    "item_cbs_code",
    "unit",
    "value"
  )
  for (col in req_btd) {
    testthat::expect_error(
      whep::diagnose_bilateral_unit_dedup(
        dplyr::select(fix$btd, -dplyr::all_of(col))
      ),
      class = "whep_btd_schema"
    )
  }

  # Missing polity_code on cbs aborts via .ensure_polity_key(); other required
  # cbs columns abort with whep_bud_missing_cols.
  testthat::expect_error(
    whep::diagnose_bilateral_unit_dedup(
      fix$btd,
      cbs = dplyr::select(fix$cbs, -"polity_code")
    ),
    class = "whep_missing_polity_key"
  )
  req_cbs <- c("year", "item_cbs_code", "unit", "export", "import")
  for (col in req_cbs) {
    testthat::expect_error(
      whep::diagnose_bilateral_unit_dedup(
        fix$btd,
        cbs = dplyr::select(fix$cbs, -dplyr::all_of(col))
      ),
      class = "whep_bud_missing_cols"
    )
  }

  # Non-finite values and invalid element values abort with typed classes
  for (bad_val in c(Inf, -Inf)) {
    btd_nf <- fix$btd[1L, ]
    btd_nf$value <- bad_val
    testthat::expect_error(
      whep::diagnose_bilateral_unit_dedup(btd_nf),
      class = "whep_btd_nonfinite"
    )
  }
  for (bad_el in c("re-export", NA_character_)) {
    btd_el <- fix$btd[1L, ]
    btd_el$element <- bad_el
    testthat::expect_error(
      whep::diagnose_bilateral_unit_dedup(btd_el),
      class = "whep_btd_invalid_element"
    )
  }

  # NA value and NA unit on dropped cross-unit rows stay finite and conserved
  fra <- "FRA-1919-2025"
  deu <- "DEU-1990-2025"
  btd_na <- tibble::tribble(
    ~year, ~polity_code, ~partner_polity_code, ~element, ~item_cbs_code,
    ~unit,         ~value,
    2016L, fra,          deu,                  "export", 1053L, "heads", 1000,
    2016L, deu,          fra,                  "import", 1053L, "tonnes",
    NA_real_,
    2016L, deu,          fra,                  "import", 1053L, NA_character_,
    50
  )
  d_na <- whep::diagnose_bilateral_unit_dedup(btd_na)
  testthat::expect_identical(d_na$summary$n_rows_dropped, 2L)
  testthat::expect_identical(d_na$summary$n_rows_dropped_tonnes, 1L)
  testthat::expect_identical(d_na$summary$n_rows_dropped_other, 1L)
  testthat::expect_equal(d_na$summary$value_dropped_tonnes, 0)
  testthat::expect_false(any(is.nan(
    d_na$by_year_item_unit$share_value_dropped
  )))
  testthat::expect_identical(
    d_na$by_unit$n_rows_legacy + d_na$by_unit$n_rows_dropped,
    d_na$by_unit$n_rows_by_unit
  )

  # Mocked .bud_balance_trade verifies exact L1 / max-cell / TVD arithmetic
  m_leg <- matrix(
    c(0, 20, 80, 0),
    nrow = 2L,
    dimnames = list(c("A", "B"), c("A", "B"))
  )
  m_uni <- matrix(
    c(0, 30, 70, 0),
    nrow = 2L,
    dimnames = list(c("A", "B"), c("A", "B"))
  )
  bt_leg <- tibble::tibble(
    year = 2016L,
    item_cbs_code = 1053L,
    unit = "heads",
    seed_unit = "heads",
    bilateral_trade = list(m_leg)
  )
  bt_uni <- tibble::tibble(
    year = 2016L,
    item_cbs_code = 1053L,
    unit = "heads",
    seed_unit = "heads",
    bilateral_trade = list(m_uni)
  )
  call_idx <- 0L
  testthat::local_mocked_bindings(
    .bud_balance_trade = function(...) {
      call_idx <<- call_idx + 1L
      if (call_idx == 1L) bt_leg else bt_uni
    },
    .package = "whep"
  )
  d_mock <- whep::diagnose_bilateral_unit_dedup(fix$btd[5:6, ], fix$cbs[1:2, ])
  testthat::expect_identical(nrow(d_mock$ipf_shifts), 1L)
  testthat::expect_equal(d_mock$ipf_shifts$max_abs_cell_diff, 10)
  testthat::expect_equal(d_mock$ipf_shifts$l1_diff, 20)
  testthat::expect_equal(d_mock$ipf_shifts$rel_l1_diff, 20 / 100)
  testthat::expect_equal(d_mock$ipf_shifts$export_weighted_tvd, 0)
  testthat::expect_false(d_mock$ipf_shifts$shares_shifted)
})

# ==============================================================================
# 4. R/reused_iso3_diag.R invariants and edge cases
# ==============================================================================

testthat::test_that("reused_iso3 diag obeys set, depth, and WPP mass laws", {
  # Clean graph with zero reused-ISO3 partitions (chain + non-reused split)
  s_fed <- "AAA-1990-2025; BBB-1990-2025"
  clean_pol <- tibble::tribble(
    ~polity_code,    ~polity_name, ~iso3_code, ~start_year, ~end_year,
    ~successor,
    "FED-1900-1990", "Fed",        "FED",      1900L, 1990L, s_fed,
    "AAA-1990-2025", "A",          "AAA",      1990L, 2025L, NA_character_,
    "BBB-1990-2025", "B",          "BBB",      1990L, 2025L, NA_character_,
    "CCC-1900-2000", "C old",      "CCC",      1900L, 2000L, "CCC-2000-2025",
    "CCC-2000-2025", "C new",      "CCC",      2000L, 2025L, NA_character_
  )
  empty_no_wpp <- whep::diagnose_reused_iso3_partitions(
    polities = clean_pol,
    crosswalk = NULL
  )
  empty_wpp <- whep::diagnose_reused_iso3_partitions(
    polities = clean_pol,
    crosswalk = NULL,
    wpp_population = tibble::tibble(
      year = 1995L,
      iso3c = "AAA",
      population = 1000
    )
  )
  testthat::expect_identical(nrow(empty_no_wpp), 0L)
  testthat::expect_identical(ncol(empty_no_wpp), 15L)
  testthat::expect_identical(nrow(empty_wpp), 0L)
  testthat::expect_identical(ncol(empty_wpp), 20L)

  # Synthetic graph with 1-level, 2-level nested, Kosovo-alias, and unreached
  fix <- .dmi_ri3_fixture()
  d <- whep::diagnose_reused_iso3_partitions(
    wpp_population = fix$wpp,
    polities = fix$polities,
    crosswalk = fix$crosswalk
  )

  # Exact 5 partitions sorted alphabetically by polity_code
  testthat::expect_identical(
    d$polity_code,
    c(
      "MID-1950-1990",
      "PAR-1950-2000",
      "SER-2006-2008",
      "TOP-1900-1950",
      "UUU-1960-1990"
    )
  )

  # Crosswalk direct + transitive dependent accounting
  par_row <- dplyr::filter(d, .data$polity_code == "PAR-1950-2000")
  testthat::expect_true(par_row$in_crosswalk)
  testthat::expect_identical(
    par_row$crosswalk_dependents,
    "FED-1920-1950; PAR-1950-2000"
  )
  testthat::expect_identical(par_row$iso3_descend, "AAA, BBB")
  testthat::expect_identical(par_row$recovered_iso3, "BBB")
  testthat::expect_true(is.na(par_row$unreached_iso3))

  # Unreached leaf QQQ stays disjoint from iso3_descend and flagged in unreached
  uuu_row <- dplyr::filter(d, .data$polity_code == "UUU-1960-1990")
  testthat::expect_identical(uuu_row$iso3_stop, "UUU")
  testthat::expect_identical(uuu_row$iso3_descend, "UUU")
  testthat::expect_true(is.na(uuu_row$recovered_iso3))
  testthat::expect_identical(uuu_row$unreached_iso3, "QQQ")
  testthat::expect_equal(uuu_row$pop_diff, 0)

  # Kosovo alias (XKX -> KOS) recovered with exact WPP mass conservation
  ser_row <- dplyr::filter(d, .data$polity_code == "SER-2006-2008")
  testthat::expect_identical(ser_row$recovered_iso3, "KOS")
  testthat::expect_equal(ser_row$pop_year, 2007L)
  testthat::expect_equal(ser_row$pop_stop, 7400000)
  testthat::expect_equal(ser_row$pop_descend, 9200000)
  testthat::expect_equal(ser_row$pop_diff, 1800000)
  testthat::expect_equal(
    ser_row$pop_pct_diff,
    100 * 1800000 / 7400000,
    tolerance = 1e-12
  )

  # Half-open [start_year, end_year) boundary: WPP at end_year == 2000 excluded;
  # WPP at start_year == 1950 included.
  wpp_edge <- tibble::tribble(
    ~year, ~iso3c, ~population,
    1950L, "AAA",  3000000,
    1950L, "BBB",  1000000,
    2000L, "AAA",  9000000,
    2000L, "BBB",  4000000
  )
  d_edge <- whep::diagnose_reused_iso3_partitions(
    wpp_population = wpp_edge,
    polities = fix$polities,
    crosswalk = NULL
  )
  par_edge <- dplyr::filter(d_edge, .data$polity_code == "PAR-1950-2000")
  testthat::expect_identical(par_edge$pop_year, 1950L)
  testthat::expect_equal(par_edge$pop_stop, 3000000)
  testthat::expect_equal(par_edge$pop_diff, 1000000)

  # max_depth step invariants on 2-level nested partition TOP -> MID -> XXX/ZZZ
  vocab_all <- c("AAA", "BBB", "XXX", "YYY", "ZZZ", "SRB", "KOS", "UUU", "QQQ")
  d_d1 <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = vocab_all,
    polities = fix$polities,
    crosswalk = NULL,
    max_depth = 1L
  )
  d_d2 <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = vocab_all,
    polities = fix$polities,
    crosswalk = NULL,
    max_depth = 2L
  )
  d_d3 <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = vocab_all,
    polities = fix$polities,
    crosswalk = NULL,
    max_depth = 3L
  )
  d_d12 <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = vocab_all,
    polities = fix$polities,
    crosswalk = NULL,
    max_depth = 12L
  )
  # Depth 1 stops immediately after descending root -> n_iso3_descend == 0
  testthat::expect_true(all(d_d1$n_iso3_stop == 1L))
  testthat::expect_true(all(d_d1$n_iso3_descend == 0L))
  # Depth 2 resolves 1-level PAR (2 ISO3s) but truncates nested TOP at YYY only
  testthat::expect_identical(
    dplyr::filter(d_d2, .data$polity_code == "PAR-1950-2000")$n_iso3_descend,
    2L
  )
  testthat::expect_identical(
    dplyr::filter(d_d2, .data$polity_code == "TOP-1900-1950")$iso3_descend,
    "YYY"
  )
  # Depth 3 resolves full 2-level nested TOP (XXX, YYY, ZZZ), matching depth 12
  testthat::expect_identical(
    dplyr::filter(d_d3, .data$polity_code == "TOP-1900-1950")$iso3_descend,
    "XXX, YYY, ZZZ"
  )
  testthat::expect_identical(d_d3, d_d12)

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_vals_gte(d, "n_iso3_descend", 0L)
  pointblank::expect_col_vals_not_null(
    d,
    c("polity_code", "own_iso3", "n_iso3_stop", "n_iso3_descend")
  )
})

testthat::test_that("reused_iso3 diag is permutation-invariant + helpers", {
  fix <- .dmi_ri3_fixture()
  base <- whep::diagnose_reused_iso3_partitions(
    wpp_population = fix$wpp,
    polities = fix$polities,
    crosswalk = fix$crosswalk
  )

  # 3 distinct permutations of polities, crosswalk, and wpp_population
  n_pol <- nrow(fix$polities)
  n_wpp <- nrow(fix$wpp)
  pol_perms <- list(
    rev(seq_len(n_pol)),
    c(seq(2L, n_pol, by = 2L), seq(1L, n_pol, by = 2L)),
    c(5L, 12L, 1L, 9L, 3L, 15L, 7L, 2L, 14L, 6L, 11L, 4L, 13L, 8L, 10L)
  )
  cw_perms <- list(c(3L, 2L, 1L), c(2L, 3L, 1L), c(3L, 1L, 2L))
  wpp_perms <- list(
    rev(seq_len(n_wpp)),
    c(seq(2L, n_wpp, by = 2L), seq(1L, n_wpp, by = 2L)),
    c(10L, 3L, 7L, 1L, 8L, 5L, 2L, 9L, 4L, 6L)
  )
  for (k in seq_along(pol_perms)) {
    dp <- whep::diagnose_reused_iso3_partitions(
      wpp_population = fix$wpp[wpp_perms[[k]], ],
      polities = fix$polities[pol_perms[[k]], ],
      crosswalk = fix$crosswalk[cw_perms[[k]], ]
    )
    testthat::expect_identical(dp, base)
  }

  # Crosswalk using start_year/end_year matches map_year_start/map_year_end,
  # and whitespace-padded XKX in iso3_codes normalizes to KOS.
  cw_alt <- dplyr::rename(
    fix$crosswalk,
    start_year = "map_year_start",
    end_year = "map_year_end"
  )
  d_alt_cw <- whep::diagnose_reused_iso3_partitions(
    wpp_population = fix$wpp,
    polities = fix$polities,
    crosswalk = cw_alt
  )
  testthat::expect_identical(d_alt_cw, base)

  d_ws_xkx <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("  XKX ", "SRB"),
    polities = fix$polities,
    crosswalk = NULL
  )
  d_kos <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("KOS", "SRB"),
    polities = fix$polities,
    crosswalk = NULL
  )
  testthat::expect_identical(d_ws_xkx, d_kos)

  # Direct helper checks: .ri3_normalize_iso3, .ri3_resolve_iso3_year_polity,
  # and .ri3_sum_iso3_pop.
  testthat::expect_identical(
    whep:::.ri3_normalize_iso3(c("XKX", "SRB", NA_character_)),
    c("KOS", "SRB", NA_character_)
  )
  testthat::expect_identical(
    whep:::.ri3_normalize_iso3(character(0)),
    character(0)
  )
  testthat::expect_identical(
    whep:::.ri3_resolve_iso3_year_polity(
      c("AAA", "AAA", "XKX"),
      c(1999L, 2000L, 2007L),
      polities = fix$polities[rev(seq_len(n_pol)), ]
    ),
    c("PAR-1950-2000", "AAA-2000-2025", "KOS-2008-2025")
  )
  yr_tbl <- tibble::tibble(iso3c = "AAA", population = 500)
  testthat::expect_true(is.na(whep:::.ri3_sum_iso3_pop(character(0), yr_tbl)))
  testthat::expect_true(is.na(whep:::.ri3_sum_iso3_pop("AAA", NULL)))
  testthat::expect_true(is.na(whep:::.ri3_sum_iso3_pop("AAA", yr_tbl[0L, ])))
  testthat::expect_true(is.na(whep:::.ri3_sum_iso3_pop(
    c("AAA", "BBB"),
    yr_tbl
  )))
  testthat::expect_equal(whep:::.ri3_sum_iso3_pop("AAA", yr_tbl), 500)
})

testthat::test_that("reused_iso3 diag guards 0-row, bad cols, and cycles", {
  fix <- .dmi_ri3_fixture()

  # 0-row polities, 0-row crosswalk, 0-row WPP produce zero warnings
  d_p0 <- testthat::expect_no_warning(
    whep::diagnose_reused_iso3_partitions(
      polities = fix$polities[0L, ],
      crosswalk = fix$crosswalk[0L, ],
      wpp_population = fix$wpp[0L, ]
    )
  )
  testthat::expect_identical(nrow(d_p0), 0L)
  testthat::expect_identical(ncol(d_p0), 20L)

  # Dropping each required column of polities aborts cleanly
  req_pol <- c(
    "polity_code",
    "polity_name",
    "iso3_code",
    "start_year",
    "end_year",
    "successor"
  )
  for (col in req_pol) {
    testthat::expect_error(
      whep::diagnose_reused_iso3_partitions(
        polities = dplyr::select(fix$polities, -dplyr::all_of(col)),
        crosswalk = NULL
      ),
      class = "rlang_error"
    )
  }

  # Dropping each required column of wpp_population aborts cleanly
  for (col in c("year", "iso3c", "population")) {
    testthat::expect_error(
      whep::diagnose_reused_iso3_partitions(
        wpp_population = dplyr::select(fix$wpp, -dplyr::all_of(col)),
        polities = fix$polities,
        crosswalk = NULL
      ),
      class = "rlang_error"
    )
  }

  # Malformed crosswalk missing required columns aborts on non-empty partitions
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(
      polities = fix$polities,
      crosswalk = tibble::tibble(wrong_col = 1L)
    ),
    class = "rlang_error"
  )

  # Typed validation error classes
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(polities = "bad"),
    class = "whep_reused_iso3_polities"
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(
      polities = dplyr::bind_rows(fix$polities, fix$polities[1L, ]),
      crosswalk = NULL
    ),
    class = "whep_reused_iso3_polities"
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(
      polities = fix$polities,
      crosswalk = 123L
    ),
    class = "whep_reused_iso3_crosswalk"
  )
  testthat::expect_error(
    whep::diagnose_reused_iso3_partitions(
      wpp_population = "bad",
      polities = fix$polities,
      crosswalk = NULL
    ),
    class = "whep_reused_iso3_wpp"
  )
  for (bad_d in list(0L, -3L, 2.5, NA_real_, Inf, -Inf, "4", c(2L, 3L))) {
    testthat::expect_error(
      whep::diagnose_reused_iso3_partitions(
        polities = fix$polities,
        crosswalk = NULL,
        max_depth = bad_d
      ),
      class = "whep_reused_iso3_depth"
    )
  }
  for (bad_iso in list(character(0), 99L, NA_character_, "", "   ")) {
    testthat::expect_error(
      whep::diagnose_reused_iso3_partitions(
        iso3_codes = bad_iso,
        polities = fix$polities,
        crosswalk = NULL
      ),
      class = "whep_bad_iso3_vocabulary"
    )
  }

  # All-invalid WPP (NA/Inf/non-positive/blank iso3c) leaves empty vocab cleanly
  bad_wpp <- tibble::tribble(
    ~year,       ~iso3c,        ~population,
    2007L,       "SRB",         0,
    2007L,       "XKX",         -50,
    2007L,       "AAA",         NA_real_,
    2007L,       "BBB",         Inf,
    2007L,       "XXX",         -Inf,
    NA_integer_, "YYY",         1000,
    2007L,       "",            1000,
    2007L,       NA_character_, 1000
  )
  d_bad_wpp <- testthat::expect_no_warning(
    whep::diagnose_reused_iso3_partitions(
      wpp_population = bad_wpp,
      polities = fix$polities,
      crosswalk = NULL
    )
  )
  testthat::expect_true(all(d_bad_wpp$n_iso3_stop == 0L))
  testthat::expect_true(all(d_bad_wpp$n_iso3_descend == 0L))
  testthat::expect_true(all(is.na(d_bad_wpp$pop_year)))

  # Self-loop & 3-node cycle terminate cleanly without infinite recursion
  s_self <- "AAA-1900-2000; BBB-2000-2025"
  s_cyc <- "CCC-2000-2010; DDD-2000-2025"
  pol_loop <- tibble::tribble(
    ~polity_code,    ~polity_name, ~iso3_code, ~start_year, ~end_year,
    ~successor,
    "AAA-1900-2000", "Self",   "AAA", 1900L, 2000L, s_self,
    "BBB-2000-2025", "Leaf B", "BBB", 2000L, 2025L, NA_character_,
    "CCC-1900-2000", "Cyc 1",  "CCC", 1900L, 2000L, s_cyc,
    "CCC-2000-2010", "Cyc 2",  "CCC", 2000L, 2010L, "CCC-2010-2020",
    "CCC-2010-2020", "Cyc 3",  "CCC", 2010L, 2020L, "CCC-1900-2000",
    "DDD-2000-2025", "Leaf D", "DDD", 2000L, 2025L, NA_character_
  )
  d_loop <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("AAA", "BBB", "CCC", "DDD"),
    polities = pol_loop,
    crosswalk = NULL
  )
  testthat::expect_identical(
    d_loop$polity_code,
    c("AAA-1900-2000", "CCC-1900-2000")
  )
  testthat::expect_identical(d_loop$iso3_stop, c("AAA", "CCC"))
  testthat::expect_identical(d_loop$iso3_descend, c("BBB", "CCC, DDD"))

  # Offline mocked .wpp_read_file() -> read_wpp_population() -> diagnostic
  raw_wpp <- tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan,
    ~PopMale, ~PopFemale,
    "SRB",      "Country/Area", 2007L, 0L, 5L, 3700, 3700,
    "XKX",      "Country/Area", 2007L, 0L, 5L, 900,  900
  )
  testthat::local_mocked_bindings(
    .wpp_read_file = function(dir = NULL, ...) raw_wpp,
    .package = "whep"
  )
  wpp_in <- suppressMessages(
    whep::read_wpp_population(data = NULL, polity_resolution = "polities")
  )
  d_end2end <- whep::diagnose_reused_iso3_partitions(
    wpp_population = wpp_in,
    polities = fix$polities,
    crosswalk = NULL
  )
  ser_e2e <- dplyr::filter(d_end2end, .data$polity_code == "SER-2006-2008")
  testthat::expect_identical(ser_e2e$recovered_iso3, "KOS")
  testthat::expect_equal(ser_e2e$pop_diff, 1800000)
})

# ==============================================================================
# 5. Mechanical regression guards across all 4 diagnostic modules
# ==============================================================================

testthat::test_that("humified summary filters non-finite tgc and empty years", {
  fix <- .dmi_chw_fixture()
  base_row <- whep::diagnose_humified_weighting(
    fix$c_inputs,
    fix$march
  )$cells[1L, ]

  make_cells <- function(years, tgcs) {
    out <- base_row[rep(1L, length(years)), ]
    out$year <- as.integer(years)
    out$humified_c_diff_tgc_yr <- as.numeric(tgcs)
    out
  }

  # Mixed finite + Inf / -Inf / NaN in the same year must stay finite and match
  # .chw_safe_sum() totals rather than propagating Inf/NaN.
  c_inf <- make_cells(
    c(1989L, 1989L, 1989L, 1989L, 1989L),
    c(0.5, -0.2, Inf, -Inf, NaN)
  )
  s_inf <- whep:::.chw_summarise_groups(c_inf, n_total_cells = 1L)
  testthat::expect_true(is.finite(s_inf$mean_annual_net_hc_tgc_yr))
  testthat::expect_true(is.finite(s_inf$mean_annual_abs_hc_tgc_yr))
  testthat::expect_equal(s_inf$net_hc_diff_tgc_yr, 0.3, tolerance = 1e-14)
  testthat::expect_equal(s_inf$abs_hc_diff_tgc_yr, 0.7, tolerance = 1e-14)
  testthat::expect_equal(
    s_inf$mean_annual_net_hc_tgc_yr,
    0.3,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    s_inf$mean_annual_abs_hc_tgc_yr,
    0.7,
    tolerance = 1e-14
  )

  # All-NA and all-non-finite years must not be coerced to 0 and dilute annual
  # means across years that actually carry finite observations.
  c_dilute <- make_cells(
    c(1989L, 1989L, 1990L, 1990L, 1991L, 1991L),
    c(2.0, -0.5, NA_real_, NA_real_, Inf, NaN)
  )
  s_dilute <- whep:::.chw_summarise_groups(c_dilute, n_total_cells = 1L)
  testthat::expect_equal(s_dilute$net_hc_diff_tgc_yr, 1.5, tolerance = 1e-14)
  testthat::expect_equal(s_dilute$abs_hc_diff_tgc_yr, 2.5, tolerance = 1e-14)
  testthat::expect_equal(
    s_dilute$mean_annual_net_hc_tgc_yr,
    1.5,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    s_dilute$mean_annual_abs_hc_tgc_yr,
    2.5,
    tolerance = 1e-14
  )

  # Two finite years + one all-NA year average over the 2 finite years only.
  c_two <- make_cells(
    c(1989L, 1990L, 1990L, 1991L),
    c(1.0, 4.0, -1.0, NA_real_)
  )
  s_two <- whep:::.chw_summarise_groups(c_two, n_total_cells = 1L)
  testthat::expect_equal(
    s_two$mean_annual_net_hc_tgc_yr,
    2.0,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    s_two$mean_annual_abs_hc_tgc_yr,
    3.0,
    tolerance = 1e-14
  )

  # All non-finite tgc values still yield NA_real_ annual means.
  c_all_na <- make_cells(c(1989L, 1990L), c(NA_real_, Inf))
  s_all_na <- whep:::.chw_summarise_groups(c_all_na, n_total_cells = 1L)
  testthat::expect_true(is.na(s_all_na$mean_annual_net_hc_tgc_yr))
  testthat::expect_true(is.na(s_all_na$mean_annual_abs_hc_tgc_yr))
})

testthat::test_that("bilateral IPF seed-drop join never matches NA to NA", {
  fra <- "FRA-1919-2025"
  deu <- "DEU-1990-2025"
  btd_na <- tibble::tribble(
    ~year, ~polity_code, ~partner_polity_code, ~element, ~item_cbs_code,
    ~unit,         ~value,
    2016L, fra,          deu,                  "export", 1053L, "heads", 1000,
    2016L, deu,          fra,                  "import", 1053L, NA_character_,
    50
  )
  cbs_min <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~unit,   ~export, ~import,
    2016L, 1053L,          fra,          "heads", 1000,    0,
    2016L, 1053L,          deu,          "heads", 0,       1000
  )
  m_leg <- matrix(
    c(0, 0, 1000, 0),
    nrow = 2L,
    dimnames = list(c(fra, deu), c(fra, deu))
  )
  bt_leg <- tibble::tibble(
    year = 2016L,
    item_cbs_code = 1053L,
    unit = "heads",
    seed_unit = "heads",
    bilateral_trade = list(m_leg)
  )
  bt_empty <- bt_leg[0L, ]
  call_idx <- 0L
  testthat::local_mocked_bindings(
    .bud_balance_trade = function(...) {
      call_idx <<- call_idx + 1L
      if (call_idx == 1L) bt_leg else bt_empty
    },
    .package = "whep"
  )

  d <- whep::diagnose_bilateral_unit_dedup(btd_na, cbs_min)
  testthat::expect_identical(nrow(d$ipf_shifts), 1L)
  testthat::expect_true(d$ipf_shifts$has_matrix_legacy)
  testthat::expect_false(d$ipf_shifts$has_matrix_by_unit)
  testthat::expect_true(is.na(d$ipf_shifts$seed_unit_by_unit))
  testthat::expect_identical(d$ipf_shifts$n_seed_rows_dropped, 0L)
})

testthat::test_that("reused_iso3 checks crosswalk, trims ;, staggers WPP", {
  # 1. Malformed crosswalk must abort even when 0 reused-ISO3 partitions exist.
  clean_pol <- tibble::tribble(
    ~polity_code,    ~polity_name, ~iso3_code, ~start_year, ~end_year,
    ~successor,
    "AAA-1900-2000", "A old",      "AAA",      1900L, 2000L, "AAA-2000-2025",
    "AAA-2000-2025", "A new",      "AAA",      2000L, 2025L, NA_character_
  )
  valid_cw <- tibble::tribble(
    ~polity_code,    ~polity_name, ~iso3_code, ~map_year_start, ~map_year_end,
    "AAA-1900-2000", "A old",      "AAA",      1900L,           2000L
  )
  for (pol_zero in list(clean_pol, clean_pol[0L, ])) {
    testthat::expect_error(
      whep::diagnose_reused_iso3_partitions(
        polities = pol_zero,
        crosswalk = tibble::tibble(wrong_col = 1L)
      ),
      class = "rlang_error"
    )
    for (col in names(valid_cw)) {
      testthat::expect_error(
        whep::diagnose_reused_iso3_partitions(
          polities = pol_zero,
          crosswalk = dplyr::select(valid_cw, -dplyr::all_of(col))
        ),
        class = "rlang_error"
      )
    }
  }

  # 2. Whitespace before and around ";" in successor must not drop partitions.
  pol_ws <- tibble::tribble(
    ~polity_code,    ~polity_name,  ~iso3_code, ~start_year, ~end_year,
    ~successor,
    "SUD-1956-2011", "Sudan",       "SDN", 1956L, 2011L,
    "SDN-2011-2025 ; SSD-2011-2025",
    "SDN-2011-2025", "Sudan new",   "SDN", 2011L, 2025L, NA_character_,
    "SSD-2011-2025", "South Sudan", "SSD", 2011L, 2025L, NA_character_,
    "SRB-2006-2008", "Serbia+Kos",  "SRB", 2006L, 2008L,
    "  SRB-2008-2025 ;  KOS-2008-2025  ",
    "SRB-2008-2025", "Serbia",      "SRB", 2008L, 2025L, NA_character_,
    "KOS-2008-2025", "Kosovo",      "KOS", 2008L, 2025L, NA_character_
  )
  d_ws <- whep::diagnose_reused_iso3_partitions(
    polities = pol_ws,
    crosswalk = NULL
  )
  testthat::expect_identical(
    d_ws$polity_code,
    c("SRB-2006-2008", "SUD-1956-2011")
  )
  testthat::expect_identical(
    d_ws$direct_successors,
    c("SRB-2008-2025; KOS-2008-2025", "SDN-2011-2025; SSD-2011-2025")
  )
  testthat::expect_identical(d_ws$recovered_iso3, c("KOS", "SSD"))

  # 3. Staggered WPP panel: pop_year uses years present for THAT partition's
  # countries rather than panel-global max(wpp_years) inside [start, end).
  fix <- .dmi_ri3_fixture()
  wpp_stag_other <- tibble::tribble(
    ~year, ~iso3c, ~population,
    1980L, "AAA",  5000000,
    1980L, "BBB",  2000000,
    1999L, "CCC",  9000000,
    2007L, "CCC",  9500000
  )
  d_stag1 <- whep::diagnose_reused_iso3_partitions(
    iso3_codes = c("AAA", "BBB", "SRB", "KOS"),
    wpp_population = wpp_stag_other,
    polities = fix$polities,
    crosswalk = NULL
  )
  par1 <- dplyr::filter(d_stag1, .data$polity_code == "PAR-1950-2000")
  testthat::expect_identical(par1$pop_year, 1980L)
  testthat::expect_equal(par1$pop_stop, 5000000)
  testthat::expect_equal(par1$pop_descend, 7000000)
  testthat::expect_equal(par1$pop_diff, 2000000)
  # SER-2006-2008 has no WPP rows for SRB/KOS in 2007 (only unrelated CCC)
  ser1 <- dplyr::filter(d_stag1, .data$polity_code == "SER-2006-2008")
  testthat::expect_true(is.na(ser1$pop_year))
  testthat::expect_true(is.na(ser1$pop_stop))
  testthat::expect_true(is.na(ser1$pop_descend))

  # Staggered within a partition: AAA reported in 1980 and 1995, BBB only 1980
  wpp_stag_within <- tibble::tribble(
    ~year, ~iso3c, ~population,
    1980L, "AAA",  5000000,
    1980L, "BBB",  2000000,
    1995L, "AAA",  5800000
  )
  d_stag2 <- whep::diagnose_reused_iso3_partitions(
    wpp_population = wpp_stag_within,
    polities = fix$polities,
    crosswalk = NULL
  )
  par2 <- dplyr::filter(d_stag2, .data$polity_code == "PAR-1950-2000")
  testthat::expect_identical(par2$pop_year, 1980L)
  testthat::expect_equal(par2$pop_stop, 5000000)
  testthat::expect_equal(par2$pop_descend, 7000000)
  testthat::expect_equal(par2$pop_diff, 2000000)
})

testthat::test_that("j4 corr rejects whitespace names & mixed record types", {
  # Whitespace-only source names must abort with whep_source_correlation_error
  for (ws in c(" ", "   ", "\t", "\n ")) {
    testthat::expect_error(
      whep:::.cj4_parse_source_corr(
        tibble::tibble(source_a = ws, source_b = "B", rho = 0.5)
      ),
      class = "whep_source_correlation_error"
    )
    testthat::expect_error(
      whep:::.cj4_parse_source_corr(
        tibble::tibble(source_a = "A", source_b = ws, rho = 0.5)
      ),
      class = "whep_source_correlation_error"
    )
    testthat::expect_error(
      whep:::.cj4_parse_source_corr(
        list(list(source_a = ws, source_b = "B", rho = 0.5))
      ),
      class = "whep_source_correlation_error"
    )
  }

  # Mixed-type record-list entries must abort cleanly with
  # whep_source_correlation_error rather than raw vctrs_error_incompatible_type.
  mixed_specs <- list(
    mixed_rho = list(
      list(source_a = "A", source_b = "B", rho = 0.5),
      list(source_a = "B", source_b = "C", rho = "0.5")
    ),
    mixed_src_a = list(
      list(source_a = "A", source_b = "B", rho = 0.5),
      list(source_a = 1L, source_b = "C", rho = 0.5)
    ),
    mixed_src_b = list(
      list(source_a = "A", source_b = "B", rho = 0.5),
      list(source_a = "B", source_b = TRUE, rho = 0.5)
    )
  )
  for (spec in mixed_specs) {
    testthat::expect_error(
      whep:::.cj4_parse_source_corr(spec),
      class = "whep_source_correlation_error"
    )
  }

  # Compatible integer + double rho entries in a record list still succeed.
  ok_mixed_num <- list(
    list(source_a = "A", source_b = "B", rho = 0L),
    list(source_a = "B", source_b = "C", rho = 0.5)
  )
  parsed <- whep:::.cj4_parse_source_corr(ok_mixed_num)
  testthat::expect_equal(parsed$pairs$rho, c(0, 0.5))
})
