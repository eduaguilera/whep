# Offline regression tests for the validation harness bugs:
# 1. `.carbon_cell_support(..., geographic_key = "reporting_area")` and
#    `validation/spatialize_grid_vintage.R` on `polity_code`-only supports.
# 2. `validation/validate_all.R` `grid_vintage` crash reporting (non-zero exit /
#    missing METRIC must never be misreported as "not run: no cached year-aware
#    grid") and `temp_grassland_6633` scorecard unit consistency (concepts, not
#    official country-year pairs).
# 3. `validation/README.md` consistency for absent `gt_occupation.json`.
#
# `validation/` is `.Rbuildignore`d, so tests touching files under `validation/`
# skip cleanly when run against an installed tarball.

.vh_val_path <- function(name) {
  p <- testthat::test_path("..", "..", "validation", name)
  testthat::skip_if_not(
    file.exists(p),
    "validation/ is excluded from built package"
  )
  p
}

.vh_load_env <- function(name) {
  path <- .vh_val_path(name)
  env <- new.env(parent = globalenv())
  source(path, local = env)
  env
}

.vh_polity_only_support <- function() {
  # Mirrors `read_polycell_support()` on main: `polity_code`-keyed, no
  # `area_code` column. Includes:
  # - AUS-1901-2025 (area_code 10L): present in both 1950 and 2015
  # - BWA-1966-2025 (area_code 20L): absent in 1950, present in 2015
  # - KOS-2008-2025 (recorded-only map -> 272L at 2015)
  # - UNK-1900-2025 (unkeyable polity: must stay in S-A11 land denominator)
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha,
    0.25, 40.25, "AUS-1901-2025",       1901L,     2025L,        100000,           40000,         40000,
    0.25, 40.25, "UNK-1901-2025",       1901L,     2025L,        100000,           40000,         40000,
    0.75, 40.25, "AUS-1901-2025",       1901L,     2025L,        100000,           60000,         60000,
    1.25, 40.25, "BWA-1966-2025",       1966L,     2025L,        100000,           50000,         50000,
    1.75, 40.25, "KOS-2008-2025",       2008L,     2025L,        100000,           30000,         30000
  )
}

# --- 1. R/spatial_support.R (runs on source checkout AND built tarball) ------

testthat::test_that(".carbon_cell_support reporting_area handles polity_code-only supports", {
  testthat::skip_if_not_installed("pointblank")
  sup <- .vh_polity_only_support()
  testthat::expect_false("area_code" %in% names(sup))

  out <- suppressMessages(suppressWarnings(
    whep:::.carbon_cell_support(
      sup,
      year = 2015L,
      geographic_key = "reporting_area"
    )
  ))

  pointblank::expect_col_exists(
    out,
    c(
      "lon",
      "lat",
      "area_code",
      "cell_area_ha",
      "land_area_ha",
      "cell_area_frac"
    )
  )
  testthat::expect_false("polity_code" %in% names(out))
  testthat::expect_setequal(out$area_code, c(10L, 20L, 272L))

  # S-A11 invariant: unkeyed UNK-1900-2025 stays in the cell land denominator
  # of (0.25, 40.25), so AUS keeps 0.5 rather than being renormalised to 1.
  shared <- dplyr::filter(out, .data$lon == 0.25, .data$lat == 40.25)
  testthat::expect_equal(shared$area_code, 10L)
  testthat::expect_equal(shared$cell_area_frac, 0.5)

  # Exact parity with .polycell_grid_year_aware() at 2015 on the same support.
  aware_2015 <- suppressMessages(suppressWarnings(
    whep:::.polycell_grid_year_aware(sup) |>
      whep:::.filter_country_grid_year(2015L)
  ))
  o_snap <- dplyr::arrange(out, .data$lon, .data$lat, .data$area_code)
  o_aw <- dplyr::arrange(aware_2015, .data$lon, .data$lat, .data$area_code)
  testthat::expect_equal(o_snap$area_code, o_aw$area_code)
  testthat::expect_equal(o_snap$land_area_ha, o_aw$land_area_ha)
  testthat::expect_equal(o_snap$cell_area_frac, o_aw$cell_area_frac)
})

# --- 2. validation/spatialize_grid_vintage.R ---------------------------------

testthat::test_that("spatialize_grid_vintage runs end-to-end on polity_code-only support", {
  env <- .vh_load_env("spatialize_grid_vintage.R")
  sup <- .vh_polity_only_support()

  cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
    0.25, 40.25, 1950L,       10000,            0,
    0.75, 40.25, 1950L,       20000,            0,
    1.25, 40.25, 1950L,       15000,            0,
    0.25, 40.25, 2015L,       12000,            0,
    0.75, 40.25, 2015L,       22000,            0,
    1.25, 40.25, 2015L,       18000,            0
  )
  pasture <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    0.25, 40.25, 1950L,        5000,          2000,
    1.25, 40.25, 1950L,        8000,          1000,
    0.25, 40.25, 2015L,        6000,          2000,
    1.25, 40.25, 2015L,        9000,          1000
  )
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    1950L,        10L,             15L,              30000,                  0,
    1950L,        20L,             15L,              15000,                  0,
    2015L,        10L,             15L,              34000,                  0,
    2015L,        20L,             15L,              18000,                  0
  )
  livestock <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads,
    1950L,        10L, "cattle",         1000,
    1950L,        20L, "cattle",          500,
    2015L,        10L, "cattle",         1200,
    2015L,        20L, "cattle",          600
  )

  tmp_cache <- withr::local_tempdir()
  withr::local_envvar(
    VAL_GV_YEARS = "1950,2015",
    VAL_GV_ENGINE_YEARS = "",
    VAL_GV_REBUILD = "1"
  )
  env$gv_cache <- tmp_cache
  env$read_polycell_support <- function(...) sup
  env$whep_read_file <- function(name, ...) {
    switch(
      name,
      "spatialize-gridded-cropland" = cropland,
      "spatialize-gridded-pasture" = pasture,
      "spatialize-country-areas" = country_areas,
      "spatialize-livestock-country-data" = livestock,
      cli::cli_abort("Unexpected pin read in offline test: {.val {name}}")
    )
  }

  out_lines <- utils::capture.output(
    res <- suppressMessages(suppressWarnings(env$gv_main()))
  )

  # METRIC line emitted with status=run and 2 years
  metric <- grep("^METRIC", out_lines, value = TRUE)
  testthat::expect_length(metric, 1L)
  testthat::expect_match(metric, "status=run")
  testthat::expect_match(metric, "n_years=2")

  # Section A invariants
  s_1950 <- dplyr::filter(res$support, .data$year == 1950L)
  s_2015 <- dplyr::filter(res$support, .data$year == 2015L)

  # At 2015, snapshot and year-aware agree exactly on our fixture.
  testthat::expect_equal(s_2015$n_cells_absent, 0L)
  testthat::expect_equal(s_2015$n_areas_absent, 0L)
  testthat::expect_equal(s_2015$cropland_loss_mha, 0)
  testthat::expect_equal(s_2015$cropland_gain_mha, 0)

  # At 1950, BWA (1.25, 40.25) and KOS (1.75, 40.25) are absent in aware.
  testthat::expect_equal(s_1950$n_cells_absent, 2L)
  testthat::expect_equal(s_1950$n_areas_absent, 2L)
  # Cropland claim conservation: net = aware - snapshot = gain - loss
  testthat::expect_equal(
    s_1950$cropland_aware_mha - s_1950$cropland_snapshot_mha,
    s_1950$cropland_gain_mha - s_1950$cropland_loss_mha
  )
  # BWA's 15,000 ha cell is unclaimed in 1950 -> 0.015 Mha lost and unclaimed.
  testthat::expect_equal(s_1950$cropland_unclaimed_mha, 0.015)
  testthat::expect_equal(s_1950$cropland_loss_mha, 0.015)

  # Section B: BWA (area_code 20) missing from aware grid in 1950, present 2015.
  rep_crops_1950 <- dplyr::filter(
    res$reporters,
    .data$year == 1950L,
    .data$table == "crops"
  )
  rep_crops_2015 <- dplyr::filter(
    res$reporters,
    .data$year == 2015L,
    .data$table == "crops"
  )
  testthat::expect_equal(rep_crops_1950$n_areas_missing_aware, 1L)
  testthat::expect_equal(rep_crops_1950$missing_aware, 15000)
  testthat::expect_equal(rep_crops_2015$n_areas_missing_aware, 0L)

  # Cache artifacts written cleanly inside tmp_cache
  testthat::expect_true(file.exists(file.path(
    tmp_cache,
    "grid_vintage_year_aware.rds"
  )))
  testthat::expect_true(file.exists(file.path(
    tmp_cache,
    "grid_vintage_support.csv"
  )))
})

# --- 3. validation/validate_all.R: grid_vintage crash reporting --------------

testthat::test_that("validate_all reports grid_vintage crashes explicitly, never as not run", {
  env <- .vh_load_env("validate_all.R")

  # Case 1: Cache genuinely absent -> "not run" with NA ok/flag.
  not_run <- env$.score_grid_vintage(cache_exists = FALSE)
  testthat::expect_true(is.na(not_run$n))
  testthat::expect_true(is.na(not_run$ok))
  testthat::expect_true(is.na(not_run$flag))
  testthat::expect_match(not_run$note, "^not run: no cached year-aware grid")

  # Case 2: Cache present, script crashes with non-zero exit status (empty out).
  crash_empty <- structure(character(0), status = 1L)
  s_crash <- env$.score_grid_vintage(cache_exists = TRUE, gv_out = crash_empty)
  testthat::expect_equal(s_crash$ok, 0)
  testthat::expect_equal(s_crash$flag, 1)
  testthat::expect_match(s_crash$note, "error:")
  testthat::expect_match(s_crash$note, "status 1")
  testthat::expect_false(grepl(
    "not run|no cached year-aware grid",
    s_crash$note
  ))

  # Case 2b: Non-zero exit even if stdout contained a METRIC line must still
  # be scored as an error, not a clean measurement.
  crash_with_metric <- structure(
    "METRIC status=run n_years=20 n_cells_absent_1851=5 cropland_loss_pct_max=1.20 at_year=1851 n_engine_years=0",
    status = 2L
  )
  s_crash2 <- env$.score_grid_vintage(
    cache_exists = TRUE,
    gv_out = crash_with_metric
  )
  testthat::expect_equal(s_crash2$ok, 0)
  testthat::expect_equal(s_crash2$flag, 1)
  testthat::expect_match(s_crash2$note, "status 2")

  # Case 3: Cache present, script exits 0 without a METRIC line -> error, not
  # "not run: no cached year-aware grid".
  s_nometric <- env$.score_grid_vintage(
    cache_exists = TRUE,
    gv_out = "unexpected output without metric"
  )
  testthat::expect_equal(s_nometric$ok, 0)
  testthat::expect_equal(s_nometric$flag, 1)
  testthat::expect_match(s_nometric$note, "error:")
  testthat::expect_false(grepl(
    "not run|no cached year-aware grid",
    s_nometric$note
  ))

  # Case 4: Cache present, script cleanly skips (exit 0 + status=skipped).
  s_skip <- env$.score_grid_vintage(
    cache_exists = TRUE,
    gv_out = "METRIC status=skipped reason=no_polycell_support"
  )
  testthat::expect_true(is.na(s_skip$n))
  testthat::expect_true(is.na(s_skip$ok))
  testthat::expect_true(is.na(s_skip$flag))
  testthat::expect_match(s_skip$note, "skipped:")
  testthat::expect_match(s_skip$note, "no_polycell_support")
  testthat::expect_false(grepl("no cached year-aware grid", s_skip$note))

  # Case 5: Clean measurement run -> n_years checked, ok/flag NA (not a gate).
  s_ok <- env$.score_grid_vintage(
    cache_exists = TRUE,
    gv_out = paste(
      "METRIC status=run n_years=20 n_cells_absent_1851=123",
      "cropland_loss_pct_max=4.56 at_year=1851 n_engine_years=0"
    )
  )
  testthat::expect_equal(s_ok$n, 20)
  testthat::expect_true(is.na(s_ok$ok))
  testthat::expect_true(is.na(s_ok$flag))
  testthat::expect_match(s_ok$note, "measurement, not a gate")
  testthat::expect_match(s_ok$note, "123 cell\\(s\\)")
  testthat::expect_match(s_ok$note, "4\\.56%")

  # End-to-end with `.run_val_script()` on a real crashing temp script.
  bad_script <- withr::local_tempfile(fileext = ".R")
  writeLines('stop("synthetic grid vintage crash")', bad_script)
  raw_out <- env$.run_val_script(c("--no-init-file", bad_script))
  s_real <- env$.score_grid_vintage(cache_exists = TRUE, gv_out = raw_out)
  testthat::expect_equal(s_real$ok, 0)
  testthat::expect_equal(s_real$flag, 1)
  testthat::expect_match(s_real$note, "error:")
  testthat::expect_false(grepl(
    "not run|no cached year-aware grid",
    s_real$note
  ))
})

# --- 4. validation/validate_all.R: temp_grassland_6633 unit consistency ------

testthat::test_that("validate_all scores temp_grassland_6633 in concepts, keeping pairs in note", {
  env <- .vh_load_env("validate_all.R")

  # 2 of 3 concepts failed with 416 official CBS 3002 country-year pairs.
  metric_2_fail <- paste(
    "METRIC years=2001-2023 last_modelled_3002=2019 n_official_3002=416",
    "sum_ratio_3002=0.571527 sum_ratio_green_on_3002=1.458963",
    "n_imputed_pairs=120 n_fao_imputed_zero=40 n_failed=2 perturb=1"
  )
  s2 <- env$.score_temp_grassland(metric_2_fail)
  testthat::expect_equal(s2$n, 3)
  testthat::expect_equal(s2$ok, 1)
  testthat::expect_equal(s2$flag, 2)
  testthat::expect_equal(s2$ok + s2$flag, s2$n)
  testthat::expect_match(s2$note, "416")
  testthat::expect_match(s2$note, "0\\.57")
  testthat::expect_match(s2$note, "1\\.46")

  # All 3 concepts pass.
  metric_0_fail <- sub("n_failed=2", "n_failed=0", metric_2_fail, fixed = TRUE)
  s0 <- env$.score_temp_grassland(metric_0_fail)
  testthat::expect_equal(s0$n, 3)
  testthat::expect_equal(s0$ok, 3)
  testthat::expect_equal(s0$flag, 0)
  testthat::expect_equal(s0$ok + s0$flag, s0$n)

  # All 3 concepts fail.
  metric_3_fail <- sub("n_failed=2", "n_failed=3", metric_2_fail, fixed = TRUE)
  s3 <- env$.score_temp_grassland(metric_3_fail)
  testthat::expect_equal(s3$n, 3)
  testthat::expect_equal(s3$ok, 0)
  testthat::expect_equal(s3$flag, 3)

  # Missing METRIC line returns NA counts cleanly.
  s_na <- env$.score_temp_grassland(character(0))
  testthat::expect_true(is.na(s_na$n))
  testthat::expect_true(is.na(s_na$ok))
  testthat::expect_true(is.na(s_na$flag))
  testthat::expect_match(s_na$note, "no METRIC line")

  # Explicit n_concepts overrides default, and ok clamps at 0 if n_failed > n.
  metric_4 <- paste(metric_2_fail, "n_concepts=4")
  s4 <- env$.score_temp_grassland(metric_4)
  testthat::expect_equal(s4$n, 4)
  testthat::expect_equal(s4$ok, 2)
  testthat::expect_equal(s4$flag, 2)

  metric_over <- sub("n_failed=2", "n_failed=5", metric_2_fail, fixed = TRUE)
  s_over <- env$.score_temp_grassland(metric_over)
  testthat::expect_equal(s_over$ok, 0)
  testthat::expect_equal(s_over$flag, 5)

  # Verify main() wires both helpers and no longer subtracts n_failed from
  # n_official_3002.
  main_src <- paste(deparse(body(env$main)), collapse = "\n")
  testthat::expect_match(main_src, "\\.score_temp_grassland")
  testthat::expect_match(main_src, "\\.score_grid_vintage")
  testthat::expect_false(grepl(
    'tg_num\\("n_official_3002"\\)\\s*-\\s*tg_num\\("n_failed"\\)',
    main_src
  ))
})

# --- 5. validation/README.md consistency -------------------------------------

testthat::test_that("validation/README.md does not claim absent gt_occupation.json is committed", {
  readme_path <- .vh_val_path("README.md")
  gt_occ_path <- testthat::test_path(
    "..",
    "..",
    "validation",
    "gt_occupation.json"
  )
  readme_lines <- readLines(readme_path, warn = FALSE)
  if (!file.exists(gt_occ_path)) {
    testthat::expect_false(
      any(grepl("gt_occupation\\.json", readme_lines)),
      info = "validation/README.md references absent gt_occupation.json"
    )
  }
})
