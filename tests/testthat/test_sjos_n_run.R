# Policy 11 polity_code-native tests for R/sjos_n_run.R helpers.

testthat::test_that(".sjr_cbs_food runs natively on polity_code with exact parity", {
  cbs_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit,    ~food, ~import,
    2010L, 68L,        2511L,          "tonnes", 25,    5,
    2010L, 68L,        2731L,          "tonnes", 2,     0,
    2010L, 87L,        2731L,          "tonnes", 2645,  0,
    2010L, 87L,        2744L,          "tonnes", 1661,  NA,
    2010L, 87L,        866L,           "heads",  0,     0
  )
  code_map <- c("68" = "FRA-1919-2025", "87" = "GLP-1816-2025")
  cbs_pol <- cbs_area |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")

  food_legacy <- suppressWarnings(whep:::.sjr_cbs_food(2010L, cbs_area))
  testthat::expect_warning(
    food_pol <- whep:::.sjr_cbs_food(2010L, cbs_pol),
    "Guadeloupe \\(GLP-1816-2025, 1 polity-year\\)"
  )
  testthat::expect_true("polity_code" %in% names(food_pol))
  testthat::expect_false("area_code" %in% names(food_pol))
  testthat::expect_equal(unique(food_pol$polity_code), "FRA-1919-2025")
  testthat::expect_equal(food_pol$food_t, food_legacy$food_t)
  testthat::expect_equal(food_pol$item_cbs_code, food_legacy$item_cbs_code)

  testthat::expect_error(
    whep:::.sjr_cbs_food(2010L, dplyr::select(cbs_pol, -"polity_code")),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that(".sjr_reconcile_band, .sjr_band_table, and .sjr_add_population run polity_code-only", {
  band_pol <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    floor_g_cap_day = c(50, 52),
    ceiling_g_cap_day = c(75, 78),
    prevalence_protein_deficit = c(0.1, 0.2),
    prevalence_protein_excess = c(0.3, 0.4),
    people_under = c(10, 40),
    people_over = c(30, 80),
    method_quality = "tier1a"
  )
  nour_pol <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    population = c(100, 200),
    method_population = "supplied"
  )
  country_pol <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    exceedance_n_t = c(5, 10)
  )

  with_pop <- whep:::.sjr_add_population(country_pol, nour_pol)
  testthat::expect_true("polity_code" %in% names(with_pop))
  testthat::expect_false("area_code" %in% names(with_pop))
  testthat::expect_equal(with_pop$population, c(100, 200))

  band_tbl <- whep:::.sjr_band_table(
    list(nourishment_band = band_pol, nourishment = nour_pol),
    whep:::.sjr_options()
  )
  testthat::expect_true("polity_code" %in% names(band_tbl))
  testthat::expect_false("area_code" %in% names(band_tbl))
  testthat::expect_equal(band_tbl$population, c(100, 200))

  check <- whep:::.sjr_reconcile_band(band_tbl, with_pop, 2015L)
  testthat::expect_equal(check$band_reconciliation_status, "pass")
  testthat::expect_equal(check$band_max_headcount_excess, -60)

  # Population mismatch aborts cleanly on polity_code
  testthat::expect_error(
    whep:::.sjr_reconcile_band(
      band_tbl,
      dplyr::mutate(with_pop, population = c(101, 200)),
      2015L
    ),
    class = "whep_sjr_unreconciled"
  )
})

testthat::test_that(".sjr_fbs_coverage filters year-aware polity_code coverage offline (#1563)", {
  cov <- tibble::tribble(
    ~year, ~polity_code,
    2010L, "ARM-1991-2025",
    2015L, "AFG-1919-2025"
  )
  out_2015 <- whep:::.sjr_fbs_coverage(2015L, fbs_coverage = cov)
  testthat::expect_equal(out_2015$year, 2015L)
  testthat::expect_equal(out_2015$polity_code, "AFG-1919-2025")
  out_1950 <- whep:::.sjr_fbs_coverage(1950L, fbs_coverage = cov)
  testthat::expect_equal(nrow(out_1950), 0L)
})

testthat::test_that(".sjr_drop_untraded_food ignores floating-point import dust (#1926)", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~food, ~import,
    2010L, "FRA-1919-2025", 2511L,          "tonnes", 25,    0.01,
    2010L, "FRA-1919-2025", 2731L,          "tonnes", 2,     0,
    2010L, "PRI-1800-2025", 2731L,          "tonnes", 2645,  0,
    2010L, "PRI-1800-2025", 2744L,          "tonnes", 1661,  0,
    2010L, "PRI-1800-2025", 2105L,          "tonnes", 0,     1.136868e-13,
    2010L, "GLP-1816-2025", 2731L,          "tonnes", 1000,  0,
    2010L, "GLP-1816-2025", 2105L,          "tonnes", 0,     -1e-13,
    2010L, "MTQ-1816-2025", 2731L,          "tonnes", 500,   NA_real_
  )

  testthat::expect_warning(
    food <- whep:::.sjr_cbs_food(2010L, cbs),
    class = "whep_sjr_food_untraded"
  )
  testthat::expect_setequal(food$polity_code, "FRA-1919-2025")
  testthat::expect_equal(sum(food$food_t), 27)
  testthat::expect_warning(
    whep:::.sjr_cbs_food(2010L, cbs),
    "Puerto Rico \\(PRI-1800-2025, 1 polity-year\\)"
  )
  testthat::expect_warning(
    whep:::.sjr_cbs_food(2010L, cbs),
    "Guadeloupe \\(GLP-1816-2025, 1 polity-year\\)"
  )
  testthat::expect_warning(
    whep:::.sjr_cbs_food(2010L, cbs),
    "Martinique \\(MTQ-1816-2025, 1 polity-year\\)"
  )
})

testthat::test_that(".sjr_reconcile handles NA states and .sjr_cbs_food preserves restricted provenance", {
  grid <- tibble::tribble(
    ~cell_id, ~coverage_state, ~attribution_record_type, ~cell_positive_overshoot_n_t, ~exceedance_n_t, ~unallocated_positive_overshoot_n_t,
    1L,       "valid",         "crop_allocation",        10,                           6,               0,
    1L,       "valid",         "crop_allocation",        10,                           2,               0,
    1L,       "valid",         "unallocated_residual",   10,                           0,               2,
    2L,       NA_character_,   "crop_allocation",        99,                           99,              0,
    3L,       "valid",         NA_character_,            5,                            99,              5
  )
  out <- list(
    boundary_surplus = list(
      grid = grid,
      country = tibble::tibble(exceedance_n_t = 8)
    ),
    country_table = list(
      country = tibble::tibble(exceedance_n_t = 8),
      diagnostics = tibble::tibble(
        year = 2015L,
        cell_exceedance_n_t = 15,
        unallocated_exceedance_n_t = 7,
        exceedance_gap_n_t = 0
      )
    ),
    sjos_class = tibble::tibble(exceedance_n_t = 8)
  )
  rec <- whep:::.sjr_reconcile(out, 2015L)
  testthat::expect_identical(rec$reconciliation_status, "pass")
  testthat::expect_equal(rec$reconciliation_cell_exceedance_n_t, 15)
  testthat::expect_equal(rec$reconciliation_crop_exceedance_n_t, 8)
  testthat::expect_equal(rec$reconciliation_unallocated_n_t, 7)

  cbs_r <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~food, ~import, ~data_access,
      2015L, "FRA-1919-2025", 2511L,          "tonnes", 100,   10,      "restricted",
      2015L, "GLP-1816-2025", 2511L,          "tonnes", 20,    0,       "restricted"
    )
  )
  food_r <- suppressWarnings(whep:::.sjr_cbs_food(2015L, cbs_r))
  testthat::expect_identical(whep::whep_data_access(food_r), "restricted")
  testthat::expect_identical(food_r$polity_code, "FRA-1919-2025")
  testthat::expect_equal(food_r$food_t, 100)
})

# ---- Offline unit test helpers for R/sjos_n_run.R --------------------------

.sjr_u_out <- function(year = 2015L, include_band = TRUE) {
  yr <- as.integer(year)
  grid <- tibble::tribble(
    ~year, ~cell_id, ~coverage_state, ~attribution_record_type, ~cell_positive_overshoot_n_t, ~exceedance_n_t, ~unallocated_positive_overshoot_n_t,
    yr,    1L,       "valid",         "crop_allocation",        10,                           6,               0,
    yr,    1L,       "valid",         "crop_allocation",        10,                           2,               0,
    yr,    1L,       "valid",         "unallocated_residual",   10,                           0,               2,
    yr,    2L,       "valid",         "crop_allocation",        5,                            5,               0
  )
  country_crop <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~exceedance_n_t,
    yr,    "ARM-1991-2025", 2511L,          8,
    yr,    "AFG-1919-2025", 2511L,          5
  )
  country <- tibble::tribble(
    ~year, ~polity_code,    ~exceedance_n_t,
    yr,    "ARM-1991-2025", 8,
    yr,    "AFG-1919-2025", 5
  )
  sjos_class <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~exceedance_n_t, ~sjos_class,
    yr,    "ARM-1991-2025", 2511L,          8,               "overshoot",
    yr,    "AFG-1919-2025", 2511L,          5,               "safe"
  )
  nourishment <- tibble::tribble(
    ~year, ~polity_code,    ~population, ~method_population,
    yr,    "ARM-1991-2025", 100,         "supplied",
    yr,    "AFG-1919-2025", 200,         "supplied"
  )
  diagnostics <- tibble::tibble(
    year = yr,
    cell_exceedance_n_t = 15,
    unallocated_exceedance_n_t = 2,
    exceedance_gap_n_t = 0
  )
  band <- if (isTRUE(include_band)) {
    tibble::tribble(
      ~year, ~polity_code,    ~floor_g_cap_day, ~ceiling_g_cap_day, ~prevalence_protein_deficit, ~prevalence_protein_excess, ~people_under, ~people_over, ~method_quality,
      yr,    "ARM-1991-2025", 50,               75,                 0.1,                         0.3,                        10,            30,           "tier1a",
      yr,    "AFG-1919-2025", 52,               78,                 0.2,                         0.4,                        40,            80,           "tier1a"
    )
  } else {
    NULL
  }
  list(
    boundary_surplus = list(grid = grid, country = country_crop),
    country_table = list(country = country, diagnostics = diagnostics),
    sjos_class = sjos_class,
    nourishment = nourishment,
    nourishment_band = band
  )
}

.sjr_u_report <- function(messages = character(), res = "grid", year = NULL) {
  conds <- purrr::map(messages, \(m) list(class = "warning", message = m))
  none <- stats::setNames(list(), character())
  stage_rec <- list(
    input = "n_inputs",
    status = "ok",
    warnings = length(conds),
    conditions = conds
  )
  rec <- if (identical(res, "grid")) {
    list(
      resolution = "grid",
      stages = list(stage_rec),
      second_resolution_conditions = none
    )
  } else {
    list(
      resolution = res,
      stages = list(list(
        input = "n_inputs",
        status = "ok",
        warnings = 0L,
        conditions = list()
      )),
      second_resolution_conditions = list(grid = conds)
    )
  }
  c(if (!is.null(year)) list(year = as.integer(year)), rec)
}

.sjr_u_march <- function(dir, years = c(2015L, 2016L), reports = list()) {
  parts <- purrr::map(years, \(yr) {
    bal <- tibble::tibble(
      year = as.integer(yr),
      cell_id = c(1L, 2L),
      n_input_std_t = c(60, 40)
    )
    path <- file.path(
      dir,
      "whep_n_balance_grid",
      sprintf("year=%d", as.integer(yr)),
      "part.parquet"
    )
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    arrow::write_parquet(bal, path)
    list(year = as.integer(yr), resolution = "grid", rows = nrow(bal))
  })
  manifest <- list(
    schema_version = 9L,
    whep_commit = strrep("b", 40L),
    partitions = parts,
    driver_report = reports
  )
  jsonlite::write_json(
    manifest,
    file.path(dir, "whep_n_balance_run_manifest.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )
  dir
}

.sjr_u_readers <- function(with_fbs = TRUE) {
  base <- list(
    critical = \(options) tibble::tibble(lon = 0.25, lat = 0.25, value = 10),
    binding = \(options) {
      tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        critical_land_use = options$land_use,
        binding_threshold = "groundwater"
      )
    },
    cbs_food = \(year) {
      tibble::tibble(
        year = as.integer(year),
        polity_code = "ARM-1991-2025",
        item_cbs_code = 2511L,
        food_t = 100
      )
    },
    extra = \(year) list()
  )
  if (isTRUE(with_fbs)) {
    base$fbs_coverage <- \(year) {
      tibble::tibble(year = as.integer(year), polity_code = "ARM-1991-2025")
    }
  }
  base
}

# ---- Layout, options, and CLI parsing --------------------------------------

testthat::test_that("layout and partition path helpers return consistent schemas", {
  prods <- whep:::.sjr_products()
  grains <- whep:::.sjr_product_grain()

  testthat::expect_length(prods, 7L)
  testthat::expect_identical(names(prods), names(grains))
  testthat::expect_false(anyDuplicated(unname(prods)) > 0L)
  testthat::expect_true(all(nzchar(grains)))

  composed_prods <- whep:::.sjr_run_products(whep:::.sjr_options())
  flat_prods <- whep:::.sjr_run_products(
    whep:::.sjr_options(nourishment_thresholds = "flat")
  )
  testthat::expect_identical(composed_prods, prods)
  testthat::expect_false("band" %in% names(flat_prods))
  testthat::expect_length(flat_prods, 6L)

  testthat::expect_identical(
    whep:::.sjr_binding_product(),
    "whep_sjos_n_critical_binding"
  )
  testthat::expect_identical(
    whep:::.sjr_manifest_name(),
    "whep_sjos_n_run_manifest.json"
  )
  testthat::expect_identical(
    whep:::.sjr_march_manifest_name(),
    "whep_n_balance_run_manifest.json"
  )
  testthat::expect_identical(whep:::.sjr_march_product(), "whep_n_balance_grid")
  testthat::expect_identical(whep:::.sjr_arms_dir(), "whep_sjos_n_arms")
  testthat::expect_identical(whep:::.sjr_schema_version(), 2L)
  testthat::expect_identical(whep:::.sjr_code_paths(), c("R", "inst/scripts"))

  testthat::expect_identical(
    whep:::.sjr_partition_rel("whep_sjos_n", 2015),
    file.path("whep_sjos_n", "year=2015", "part.parquet")
  )
  testthat::expect_identical(
    whep:::.sjr_partition_path("out_dir", "whep_sjos_n", 2015L),
    file.path("out_dir", "whep_sjos_n", "year=2015", "part.parquet")
  )
})

testthat::test_that(".sjr_options, .sjr_is_primary, .sjr_arm_root, and .sjr_resolved_defaults enforce option contracts", {
  primary <- whep:::.sjr_options()
  testthat::expect_true(whep:::.sjr_is_primary(primary))
  testthat::expect_identical(whep:::.sjr_arm_root("root", primary), "root")

  # Changing any one of the five arm keys marks the option set non-primary and
  # routes outputs under whep_sjos_n_arms/<arm_id>.
  non_primary <- list(
    whep:::.sjr_options(land_use = "ara"),
    whep:::.sjr_options(grassland_split = "none"),
    whep:::.sjr_options(negative_critical = "keep"),
    whep:::.sjr_options(nourishment_thresholds = "flat"),
    whep:::.sjr_options(beyond_share_cut = 0.25)
  )
  for (opt in non_primary) {
    testthat::expect_false(whep:::.sjr_is_primary(opt))
    expected_root <- file.path(
      "root",
      "whep_sjos_n_arms",
      whep:::.sjr_arm_id(opt)
    )
    testthat::expect_identical(whep:::.sjr_arm_root("root", opt), expected_root)
  }

  # Invalid option values abort cleanly.
  testthat::expect_error(
    whep:::.sjr_options(boundary_mode = "pathway"),
    class = "whep_sjr_pathway_unsupported"
  )
  testthat::expect_error(whep:::.sjr_options(boundary_mode = "other"))
  testthat::expect_error(whep:::.sjr_options(land_use = "pasture"))
  testthat::expect_error(whep:::.sjr_options(grassland_split = "all"))
  testthat::expect_error(whep:::.sjr_options(negative_critical = "drop"))
  testthat::expect_error(whep:::.sjr_options(nourishment_thresholds = "custom"))
  testthat::expect_error(whep:::.sjr_options(beyond_share_cut = -0.1))
  testthat::expect_error(whep:::.sjr_options(beyond_share_cut = 1))
  testthat::expect_error(whep:::.sjr_options(beyond_share_cut = NA_real_))
  testthat::expect_error(
    whep:::.sjr_options(beyond_share_cut = 0.1234567),
    class = "whep_sjr_arm_collision"
  )
  testthat::expect_identical(whep:::.sjr_cut_label(0.5), "0.500000")
  testthat::expect_equal(whep:::.sjr_check_cut_label(0.25), 0.25)

  # Resolved defaults differ between flat and composed nourishment modes.
  comp_def <- whep:::.sjr_resolved_defaults(primary)
  flat_def <- whep:::.sjr_resolved_defaults(
    whep:::.sjr_options(nourishment_thresholds = "flat")
  )
  testthat::expect_identical(comp_def$food_supply_method, "whep_native")
  testthat::expect_true(all(
    c(
      "loss_wedge_method",
      "loss_wedge_coverage",
      "protein_quality_method",
      "protein_quality_variant",
      "band_shortfall",
      "band_ceiling",
      "band_requirement_sd"
    ) %in%
      names(comp_def)
  ))
  testthat::expect_identical(
    flat_def$nourishment_band,
    "flat pair, no band terms"
  )
  testthat::expect_false("loss_wedge_method" %in% names(flat_def))

  # .sjr_default returns first choice for character vectors and raw value else.
  fn <- function(a = c("first", "second"), b = 42L) NULL
  testthat::expect_identical(whep:::.sjr_default(fn, "a"), "first")
  testthat::expect_identical(whep:::.sjr_default(fn, "b"), 42L)
})

testthat::test_that(".sjr_parse_args and .sjr_parse_years parse all CLI flags and reject malformed specs", {
  parsed <- whep:::.sjr_parse_args(c(
    "--years= 2015 , 2010:2012, 2011, 2010:2010 ",
    "--march-root=/tmp/march",
    "--out-root=/tmp/out",
    "--land-use=ara",
    "--nourishment=flat",
    "--negative-critical=keep",
    "--grassland-split=none",
    "--boundary-mode=surplus",
    "--beyond-share-cut=0.25",
    "--force",
    "--allow-dirty"
  ))
  testthat::expect_identical(parsed$years, c(2010L, 2011L, 2012L, 2015L))
  testthat::expect_identical(parsed$march_root, "/tmp/march")
  testthat::expect_identical(parsed$out_root, "/tmp/out")
  testthat::expect_true(parsed$force)
  testthat::expect_true(parsed$allow_dirty)
  testthat::expect_identical(parsed$options$land_use, "ara")
  testthat::expect_identical(parsed$options$nourishment_thresholds, "flat")
  testthat::expect_identical(parsed$options$negative_critical, "keep")
  testthat::expect_identical(parsed$options$grassland_split, "none")
  testthat::expect_identical(parsed$options$boundary_mode, "surplus")
  testthat::expect_equal(parsed$options$beyond_share_cut, 0.25)

  # Malformed year specs abort with whep_sjr_bad_argument.
  for (bad_yr in c(
    "2015:2010",
    "2010:2012:2014",
    "",
    "abc",
    "2010:x",
    ",2010"
  )) {
    testthat::expect_error(
      whep:::.sjr_parse_years(bad_yr),
      class = "whep_sjr_bad_argument"
    )
  }

  # Unknown or malformed flags abort with whep_sjr_bad_argument.
  for (bad_arg in c("--unknown=1", "--years", "2015", "--Land-Use=all")) {
    testthat::expect_error(
      whep:::.sjr_parse_args(bad_arg),
      class = "whep_sjr_bad_argument"
    )
  }
})

# ---- Balance manifest, allocation guard, and parquet validation ------------

testthat::test_that(".sjr_read_march, allocation guards, .sjr_years, and .sjr_read_balance validate balance inputs", {
  dir <- withr::local_tempdir()

  # Missing manifest aborts.
  testthat::expect_error(
    whep:::.sjr_read_march(file.path(dir, "absent")),
    class = "whep_sjr_no_march"
  )

  # Manifest with no grid partitions (only polity) aborts.
  no_grid <- file.path(dir, "no_grid")
  dir.create(no_grid)
  jsonlite::write_json(
    list(
      partitions = list(list(year = 2015L, resolution = "polity", rows = 2L))
    ),
    file.path(no_grid, "whep_n_balance_run_manifest.json"),
    auto_unbox = TRUE
  )
  testthat::expect_error(
    whep:::.sjr_read_march(no_grid),
    class = "whep_sjr_no_march"
  )

  # Manifest listing a grid year twice aborts.
  dup_yr <- file.path(dir, "dup_yr")
  dir.create(dup_yr)
  jsonlite::write_json(
    list(
      partitions = list(
        list(year = 2015L, resolution = "grid", rows = 2L),
        list(year = 2015L, resolution = "grid", rows = 2L)
      )
    ),
    file.path(dup_yr, "whep_n_balance_run_manifest.json"),
    auto_unbox = TRUE
  )
  testthat::expect_error(
    whep:::.sjr_read_march(dup_yr),
    class = "whep_sjr_no_march"
  )

  # Partially named driver_report aborts with whep_sjr_report_layout.
  testthat::expect_error(
    whep:::.sjr_check_driver_report(list("2015" = list(), list()), "m.json"),
    class = "whep_sjr_report_layout"
  )
  testthat::expect_identical(
    whep:::.sjr_check_driver_report(NULL, "m.json"),
    list()
  )

  # Minimal valid manifest defaults missing whep_commit and schema_version to NA.
  minimal <- file.path(dir, "minimal")
  dir.create(minimal)
  min_path <- file.path(minimal, "whep_n_balance_run_manifest.json")
  jsonlite::write_json(
    list(
      partitions = list(
        list(year = 2015L, resolution = "grid", rows = 2L),
        list(year = 2015L, resolution = "polity", rows = 5L)
      )
    ),
    min_path,
    auto_unbox = TRUE
  )
  m_min <- whep:::.sjr_read_march(minimal)
  testthat::expect_true(is.na(m_min$whep_commit))
  testthat::expect_true(is.na(m_min$schema_version))
  testthat::expect_equal(m_min$grid$year, 2015L)
  testthat::expect_equal(m_min$grid$rows, 2L)
  testthat::expect_identical(m_min$sha256, unname(tools::sha256sum(min_path)))

  # Allocation helper unit edge cases.
  testthat::expect_false(whep:::.sjr_names_any(list()))
  testthat::expect_false(whep:::.sjr_names_any(c("", "  ", "<unset>", "NONE")))
  testthat::expect_false(whep:::.sjr_names_any(c("null", "NA", "False", "0")))
  testthat::expect_true(whep:::.sjr_names_any(c("none", "ESP")))
  testthat::expect_true(whep:::.sjr_names_any(76L))

  testthat::expect_false(whep:::.sjr_subnational_level(c(0, NA)))
  testthat::expect_false(whep:::.sjr_subnational_level("0"))
  testthat::expect_true(whep:::.sjr_subnational_level(1))
  testthat::expect_true(whep:::.sjr_subnational_level("subnational"))

  testthat::expect_identical(
    whep:::.sjr_keys(list(a = 1, 2, c = 3)),
    c("a", "2", "c")
  )
  testthat::expect_identical(
    whep:::.sjr_keys(list(10, 20)),
    c("1", "2")
  )
  testthat::expect_identical(
    whep:::.sjr_allocation_violations(
      list(allocation = list(admin_levels = c(0L, 2L)))
    ),
    "allocation.admin_levels"
  )
  testthat::expect_identical(
    whep:::.sjr_allocation_violations(list()),
    character()
  )
  # Non-list input returns empty for recursive walkers.
  testthat::expect_identical(whep:::.sjr_find_named(1L, "grant"), list())

  # .sjr_years sorting, deduplication, default 1961:max, and missing abort.
  march_yrs <- list(grid = tibble::tibble(year = 1961L:1964L, rows = 1L))
  testthat::expect_identical(whep:::.sjr_years(NULL, march_yrs), 1961L:1964L)
  testthat::expect_identical(
    whep:::.sjr_years(c(1964, 1962, 1964), march_yrs),
    c(1962L, 1964L)
  )
  testthat::expect_error(
    whep:::.sjr_years(c(1962L, 1999L), march_yrs),
    class = "whep_sjr_missing_years"
  )

  # .sjr_read_balance checks file existence, row count, and year consistency.
  march_ok <- .sjr_u_march(file.path(dir, "march_ok"), years = 2015L)
  read_ok <- whep:::.sjr_read_balance(march_ok, 2015L, 2L)
  testthat::expect_equal(nrow(read_ok$balance), 2L)
  testthat::expect_identical(read_ok$input$rows, 2L)
  testthat::expect_identical(
    read_ok$input$path,
    file.path("whep_n_balance_grid", "year=2015", "part.parquet")
  )
  testthat::expect_match(read_ok$input$sha256, "^[0-9a-f]{64}$")

  # Missing parquet partition aborts.
  testthat::expect_error(
    whep:::.sjr_read_balance(march_ok, 2020L, 2L),
    class = "whep_sjr_balance_mismatch"
  )
  # Row count mismatch aborts.
  testthat::expect_error(
    whep:::.sjr_read_balance(march_ok, 2015L, 3L),
    class = "whep_sjr_balance_mismatch"
  )
  # Matching row count but wrong year inside parquet aborts.
  bad_yr_path <- file.path(
    march_ok,
    "whep_n_balance_grid",
    "year=2015",
    "part.parquet"
  )
  arrow::write_parquet(
    tibble::tibble(year = c(2014L, 2014L), cell_id = c(1L, 2L)),
    bad_yr_path
  )
  testthat::expect_error(
    whep:::.sjr_read_balance(march_ok, 2015L, 2L),
    class = "whep_sjr_balance_mismatch"
  )
})

# ---- CBS food, untraded polities, and FBS coverage -------------------------

testthat::test_that(".sjr_cbs_food, .sjr_drop_untraded_food, and .sjr_fbs_coverage handle edge cases", {
  # Non-tonnes rows with 0 or NA food and rows with NA year/unit are ignored.
  cbs <- tibble::tribble(
    ~year,       ~polity_code,    ~item_cbs_code, ~unit,        ~food,    ~import,
    2015L,       "FRA-1919-2025", 2511L,          "tonnes",     40,       10,
    2015L,       "FRA-1919-2025", 866L,           "heads",      0,        0,
    2015L,       "FRA-1919-2025", 867L,           "heads",      NA_real_, 0,
    2015L,       "FRA-1919-2025", 2513L,          NA_character_, 5,       2,
    NA_integer_, "FRA-1919-2025", 2511L,          "tonnes",     99,       10,
    2015L,       "ESP-1975-2025", 2511L,          "tonnes",     0,        0,
    2015L,       "ITA-1946-2025", 2511L,          "tonnes",     12,       -0.5
  )
  food <- whep:::.sjr_cbs_food(2015L, cbs)
  # ESP has 0 food and 0 import -> not dropped; ITA has abs(-0.5) > 1e-6 -> kept.
  testthat::expect_equal(nrow(food), 3L)
  testthat::expect_equal(sum(food$food_t), 52)
  testthat::expect_setequal(
    food$polity_code,
    c("FRA-1919-2025", "ESP-1975-2025", "ITA-1946-2025")
  )

  # Non-tonnes row with non-zero food aborts with whep_sjr_food_units.
  cbs_bad_unit <- dplyr::mutate(
    cbs,
    food = dplyr::if_else(.data$item_cbs_code == 866L, 3, .data$food)
  )
  testthat::expect_error(
    whep:::.sjr_cbs_food(2015L, cbs_bad_unit),
    class = "whep_sjr_food_units"
  )

  # Year with no matching rows returns empty tibble with expected columns.
  food_empty <- whep:::.sjr_cbs_food(1999L, cbs)
  testthat::expect_equal(nrow(food_empty), 0L)
  testthat::expect_identical(
    names(food_empty),
    c("year", "polity_code", "item_cbs_code", "food_t")
  )

  # Missing required CBS column aborts.
  testthat::expect_error(
    whep:::.sjr_cbs_food(2015L, dplyr::select(cbs, -"import")),
    "import"
  )

  # .sjr_drop_untraded_food: empty input, custom import_tol, and all-untraded.
  empty_tonnes <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    food = numeric(),
    import = numeric()
  )
  testthat::expect_identical(
    whep:::.sjr_drop_untraded_food(empty_tonnes),
    empty_tonnes
  )

  all_untraded <- tibble::tribble(
    ~year, ~polity_code,    ~food, ~import,
    2010L, "GLP-1816-2025", 100,   0.001,
    2011L, "GLP-1816-2025", 50,    0,
    2010L, "ZZZ-9999-9999", 200,   0
  )
  testthat::expect_warning(
    dropped_all <- whep:::.sjr_drop_untraded_food(
      all_untraded,
      import_tol = 0.01
    ),
    class = "whep_sjr_food_untraded"
  )
  testthat::expect_equal(nrow(dropped_all), 0L)

  # .sjr_untraded_polity_labels sorts by food_t descending, pluralizes
  # polity-years, and falls back to raw code when absent from polity_regions.
  labels_tbl <- whep:::.sjr_untraded_polity_labels(
    tibble::tribble(
      ~year, ~polity_code,    ~food_t,
      2010L, "GLP-1816-2025", 100,
      2011L, "GLP-1816-2025", 50,
      2010L, "ZZZ-9999-9999", 200
    )
  )
  testthat::expect_identical(
    labels_tbl$polity_code,
    c("ZZZ-9999-9999", "GLP-1816-2025")
  )
  testthat::expect_equal(unname(labels_tbl$food_t), c(200, 150))
  testthat::expect_identical(labels_tbl$area_years, c(1L, 2L))
  testthat::expect_identical(
    labels_tbl$label[[1L]],
    "ZZZ-9999-9999 (ZZZ-9999-9999, 1 polity-year)"
  )
  testthat::expect_match(
    labels_tbl$label[[2L]],
    "Guadeloupe \\(GLP-1816-2025, 2 polity-years\\)"
  )

  # .sjr_warn_untraded_food handles zero total_food_t without dividing by zero.
  testthat::expect_warning(
    whep:::.sjr_warn_untraded_food(
      tibble::tibble(year = 2010L, polity_code = "GLP-1816-2025", food_t = 0),
      total_food_t = 0
    ),
    class = "whep_absent_input"
  )

  # .sjr_fbs_coverage with default fbs_coverage = NULL reads through .cache_get.
  testthat::local_mocked_bindings(
    .cache_get = function(key, expr) {
      tibble::tribble(
        ~year, ~polity_code,
        2010L, "FRA-1919-2025",
        2015L, "ESP-1975-2025"
      )
    }
  )
  cov_default <- whep:::.sjr_fbs_coverage(2015L)
  testthat::expect_identical(cov_default$polity_code, "ESP-1975-2025")
})

testthat::test_that(".sjr_drop_untraded_food and .sjr_untraded_polity_labels include NA polities in warning summary", {
  # Only-NA untraded polity: drops 80 of 100 food tonnes and must report
  # 1 area, 1 area-year, <NA>, and 80% (not 0 areas / 0 area-years / 0%).
  cbs_na_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~food, ~import,
    2015L, "FRA-1919-2025", 2511L,          "tonnes", 20,    5,
    2015L, NA_character_,   2511L,          "tonnes", 80,    0
  )
  warn_only <- NULL
  food_only <- withCallingHandlers(
    whep:::.sjr_cbs_food(2015L, cbs_na_only),
    whep_sjr_food_untraded = function(cnd) {
      warn_only <<- cnd
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_s3_class(warn_only, "whep_sjr_food_untraded")
  testthat::expect_s3_class(warn_only, "whep_absent_input")
  testthat::expect_identical(food_only$polity_code, "FRA-1919-2025")
  testthat::expect_equal(food_only$food_t, 20)
  msg_only <- conditionMessage(warn_only)
  testthat::expect_match(msg_only, "1 area carrying food")
  testthat::expect_match(msg_only, "1 area-year is dropped")
  testthat::expect_match(msg_only, "<NA> \\(<NA>, 1 polity-year\\)")
  testthat::expect_match(msg_only, "80% of the food tonnes")

  # Mixed multi-year NA polity and named untraded polity: 2 areas, 3 area-years,
  # 100 of 200 food tonnes (50%) dropped.
  tonnes_mixed <- tibble::tribble(
    ~year, ~polity_code,    ~food, ~import,
    2015L, "FRA-1919-2025", 100,   10,
    2015L, NA_character_,   50,    0,
    2016L, NA_character_,   30,    0,
    2015L, "GLP-1816-2025", 20,    0
  )
  warn_mixed <- NULL
  kept_mixed <- withCallingHandlers(
    whep:::.sjr_drop_untraded_food(tonnes_mixed),
    whep_sjr_food_untraded = function(cnd) {
      warn_mixed <<- cnd
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_identical(kept_mixed$polity_code, "FRA-1919-2025")
  testthat::expect_equal(kept_mixed$food, 100)
  msg_mixed <- conditionMessage(warn_mixed)
  testthat::expect_match(msg_mixed, "2 areas carrying food")
  testthat::expect_match(msg_mixed, "3 area-years are dropped")
  testthat::expect_match(msg_mixed, "<NA> \\(<NA>, 2 polity-years\\)")
  testthat::expect_match(
    msg_mixed,
    "Guadeloupe \\(GLP-1816-2025, 1 polity-year\\)"
  )
  testthat::expect_match(msg_mixed, "50% of the food tonnes")

  # Direct helper summary invariants including NA, literal "<NA>", and empty input.
  u_mixed <- tibble::tribble(
    ~year, ~polity_code,    ~food_t,
    2015L, NA_character_,   50,
    2016L, NA_character_,   30,
    2015L, "GLP-1816-2025", 20
  )
  lbl <- whep:::.sjr_untraded_polity_labels(u_mixed)
  testthat::expect_identical(lbl$polity_code, c(NA_character_, "GLP-1816-2025"))
  testthat::expect_equal(unname(lbl$food_t), c(80, 20))
  testthat::expect_identical(lbl$area_years, c(2L, 1L))
  testthat::expect_identical(lbl$label[[1L]], "<NA> (<NA>, 2 polity-years)")
  testthat::expect_equal(sum(lbl$food_t), sum(u_mixed$food_t))
  testthat::expect_identical(sum(lbl$area_years), nrow(u_mixed))

  # NA_character_ and literal "<NA>" stay distinct rather than colliding.
  u_lit <- tibble::tribble(
    ~year, ~polity_code,  ~food_t,
    2015L, NA_character_, 80,
    2015L, "<NA>",        10
  )
  lbl_lit <- whep:::.sjr_untraded_polity_labels(u_lit)
  testthat::expect_identical(nrow(lbl_lit), 2L)
  testthat::expect_identical(lbl_lit$polity_code, c(NA_character_, "<NA>"))
  testthat::expect_equal(sum(lbl_lit$food_t), 90)
  testthat::expect_identical(sum(lbl_lit$area_years), 2L)

  # Empty untraded table returns typed zero-row schema.
  lbl_empty <- whep:::.sjr_untraded_polity_labels(u_mixed[0, ])
  testthat::expect_identical(nrow(lbl_empty), 0L)
  testthat::expect_identical(
    names(lbl_empty),
    c("polity_code", "food_t", "area_years", "label")
  )
})

# ---- Uniform-spread diagnostic parsing & report layout ---------------------

testthat::test_that(".sjr_uniform_spread parses both wordings, strips ANSI, and guards zero input or incomplete captures", {
  # Legacy wording + post-#1002 wording + ANSI codes + singular + line wrapping.
  msg_legacy <- paste0(
    "\033[33m! 1 polity-crop total (2.5 t N) had no\n  crop-pattern",
    " grid cells; reallocating uniformly.\033[39m"
  )
  msg_alloc <- paste0(
    "! 4 polity-crop totals (1.25e+2 t N) had no cells in the crop\n",
    "  allocation; spreading uniformly across cropland."
  )
  rep_ok <- list("2015" = .sjr_u_report(c(msg_legacy, msg_alloc), year = 2015L))
  res <- whep:::.sjr_uniform_spread(rep_ok, 2015L, 1000)

  testthat::expect_identical(res$uniform_spread_status, "recorded")
  testthat::expect_true(is.na(res$uniform_spread_note))
  testthat::expect_equal(res$uniform_spread_n_t, 127.5)
  testthat::expect_identical(res$uniform_spread_polity_crops, 5L)
  testthat::expect_identical(res$uniform_spread_warnings, 2L)
  testthat::expect_equal(res$uniform_spread_share_of_input, 0.1275)

  # Zero or negative grid input yields NA share rather than Inf or NaN.
  res_zero_in <- whep:::.sjr_uniform_spread(rep_ok, 2015L, 0)
  testthat::expect_identical(res_zero_in$uniform_spread_status, "recorded")
  testthat::expect_true(is.na(res_zero_in$uniform_spread_share_of_input))

  # Complete capture with no uniform warnings records exact zero.
  rep_clean <- list("2015" = .sjr_u_report("unrelated warning", year = 2015L))
  res_clean <- whep:::.sjr_uniform_spread(rep_clean, 2015L, 500)
  testthat::expect_identical(res_clean$uniform_spread_status, "recorded")
  testthat::expect_equal(res_clean$uniform_spread_n_t, 0)
  testthat::expect_identical(res_clean$uniform_spread_polity_crops, 0L)
  testthat::expect_identical(res_clean$uniform_spread_warnings, 0L)

  # Incomplete capture paths report "not_recorded" with NA mass and share.
  rep_missing <- whep:::.sjr_uniform_spread(list(), 2015L, 500)
  testthat::expect_identical(rep_missing$uniform_spread_status, "not_recorded")
  testthat::expect_true(is.na(rep_missing$uniform_spread_n_t))

  rep_second <- list("2015" = .sjr_u_report(msg_alloc, res = "polity"))
  res_second <- whep:::.sjr_uniform_spread(rep_second, 2015L, 500)
  testthat::expect_identical(res_second$uniform_spread_status, "not_recorded")
  testthat::expect_match(res_second$uniform_spread_note, "second resolution")

  rep_no_grid <- .sjr_u_report(character(), res = "polity")
  rep_no_grid$second_resolution_conditions <- stats::setNames(
    list(),
    character()
  )
  res_no_grid <- whep:::.sjr_uniform_spread(
    list("2015" = rep_no_grid),
    2015L,
    500
  )
  testthat::expect_identical(res_no_grid$uniform_spread_status, "not_recorded")
  testthat::expect_match(res_no_grid$uniform_spread_note, "no grid conditions")

  rep_no_stages <- .sjr_u_report(character())
  rep_no_stages$stages <- list()
  res_no_stages <- whep:::.sjr_uniform_spread(
    list("2015" = rep_no_stages),
    2015L,
    500
  )
  testthat::expect_identical(
    res_no_stages$uniform_spread_status,
    "not_recorded"
  )
  testthat::expect_match(res_no_stages$uniform_spread_note, "no stages")

  # Stage completeness and condition field edge cases.
  testthat::expect_false(
    whep:::.sjr_stage_complete(list(warnings = "0", conditions = list()))
  )
  testthat::expect_false(
    whep:::.sjr_stage_complete(list(warnings = NA_real_, conditions = list()))
  )
  testthat::expect_false(
    whep:::.sjr_stage_complete(list(warnings = c(0L, 1L), conditions = list()))
  )
  testthat::expect_true(
    whep:::.sjr_stage_complete(list(
      warnings = 1L,
      conditions = list(list(class = "warning", message = "hi"))
    ))
  )
  testthat::expect_true(is.na(whep:::.sjr_condition_field("not_list", "class")))
  testthat::expect_true(
    is.na(whep:::.sjr_condition_field(list(class = c("a", "b")), "class"))
  )

  # Unparseable uniform-spread text or non-warning class aborts.
  bad_msg <- .sjr_u_report("! x polity-crop totals (bad t N) had no cells")
  testthat::expect_error(
    whep:::.sjr_uniform_spread(list("2015" = bad_msg), 2015L, 500),
    class = "whep_sjr_uniform_unparsed"
  )
  non_warn <- .sjr_u_report(msg_alloc)
  non_warn$stages[[1L]]$conditions[[1L]]$class <- "message"
  non_warn$stages[[1L]]$warnings <- 0L
  testthat::expect_error(
    whep:::.sjr_uniform_spread(list("2015" = non_warn), 2015L, 500),
    class = "whep_sjr_uniform_unparsed"
  )

  # Report layout guards.
  testthat::expect_false(whep:::.sjr_is_record(list()))
  testthat::expect_false(whep:::.sjr_is_record(list(1L)))
  testthat::expect_true(whep:::.sjr_is_record(list(a = 1L)))
  testthat::expect_error(
    whep:::.sjr_check_report_layout(list(resolution = "grid"), 2015L),
    class = "whep_sjr_report_layout"
  )
  testthat::expect_error(
    whep:::.sjr_check_report_layout(.sjr_u_report(year = 2014L), 2015L),
    class = "whep_sjr_report_layout"
  )
})

# ---- Boundary & nourishment-band reconciliation invariants -----------------

testthat::test_that(".sjr_reconcile enforces every gap channel, tolerance bound, and diagnostic row count", {
  out <- .sjr_u_out(2015L)
  rec <- whep:::.sjr_reconcile(out, 2015L)
  testthat::expect_identical(rec$reconciliation_status, "pass")
  testthat::expect_equal(rec$reconciliation_cell_exceedance_n_t, 15)
  testthat::expect_equal(rec$reconciliation_crop_exceedance_n_t, 13)
  testthat::expect_equal(rec$reconciliation_unallocated_n_t, 2)
  testthat::expect_equal(rec$reconciliation_max_abs_gap_n_t, 0)

  # Zero exceedance everywhere passes (tolerance scales by max(1, 0) = 1).
  zero_out <- out
  zero_out$boundary_surplus$grid <- dplyr::mutate(
    zero_out$boundary_surplus$grid,
    cell_positive_overshoot_n_t = 0,
    exceedance_n_t = 0,
    unallocated_positive_overshoot_n_t = 0
  )
  zero_out$boundary_surplus$country$exceedance_n_t <- c(0, 0)
  zero_out$country_table$country$exceedance_n_t <- c(0, 0)
  zero_out$sjos_class$exceedance_n_t <- c(0, 0)
  zero_out$country_table$diagnostics <- tibble::tibble(
    year = 2015L,
    cell_exceedance_n_t = 0,
    unallocated_exceedance_n_t = 0,
    exceedance_gap_n_t = 0
  )
  rec_zero <- whep:::.sjr_reconcile(zero_out, 2015L)
  testthat::expect_identical(rec_zero$reconciliation_status, "pass")
  testthat::expect_equal(rec_zero$reconciliation_cell_exceedance_n_t, 0)

  # Custom tolerance boundary: gap inside passes, gap above aborts.
  tiny_gap <- out
  tiny_gap$country_table$diagnostics$exceedance_gap_n_t <- 1e-4
  rec_tol <- whep:::.sjr_reconcile(tiny_gap, 2015L, tolerance = 1e-4)
  testthat::expect_equal(rec_tol$reconciliation_max_abs_gap_n_t, 1e-4)
  testthat::expect_error(
    whep:::.sjr_reconcile(tiny_gap, 2015L, tolerance = 1e-6),
    class = "whep_sjr_unreconciled"
  )

  # Diagnostics must have exactly one row (0 or 2 rows abort).
  for (n_diag in c(0L, 2L)) {
    bad_diag <- out
    bad_diag$country_table$diagnostics <- if (n_diag == 0L) {
      out$country_table$diagnostics[0, ]
    } else {
      dplyr::bind_rows(
        out$country_table$diagnostics,
        out$country_table$diagnostics
      )
    }
    testthat::expect_error(
      whep:::.sjr_reconcile(bad_diag, 2015L),
      class = "whep_sjr_unreconciled"
    )
  }

  # Every individual reconciliation channel aborts on mismatch.
  perturbations <- list(
    cells = \(x) {
      x$boundary_surplus$grid$unallocated_positive_overshoot_n_t[[3L]] <- 0
      x
    },
    country_res = \(x) {
      x$boundary_surplus$country$exceedance_n_t[[1L]] <- 9
      x
    },
    country_tbl = \(x) {
      x$country_table$country$exceedance_n_t[[1L]] <- 9
      x
    },
    sjos_class = \(x) {
      x$sjos_class$exceedance_n_t[[1L]] <- 9
      x
    },
    diag_cells = \(x) {
      x$country_table$diagnostics$cell_exceedance_n_t <- 16
      x
    },
    diag_unalloc = \(x) {
      x$country_table$diagnostics$unallocated_exceedance_n_t <- 3
      x
    },
    diag_gap = \(x) {
      x$country_table$diagnostics$exceedance_gap_n_t <- 1
      x
    }
  )
  for (fn in perturbations) {
    testthat::expect_error(
      whep:::.sjr_reconcile(fn(out), 2015L),
      class = "whep_sjr_unreconciled"
    )
  }
})

testthat::test_that(".sjr_reconcile_band and .sjr_headcount_off cover NULL, all-NA, boundary, and breach cases", {
  country <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    population = c(100, 200)
  )

  # NULL band (flat mode) returns not_applicable.
  res_null <- whep:::.sjr_reconcile_band(NULL, country, 2015L)
  testthat::expect_identical(
    res_null$band_reconciliation_status,
    "not_applicable"
  )
  testthat::expect_true(is.na(res_null$band_max_headcount_excess))
  testthat::expect_true(is.na(res_null$band_rows_without_headcount))

  # All-NA headcounts pass with NA_real_ excess (never -Inf).
  band_na <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    prevalence_protein_deficit = c(NA_real_, NA_real_),
    prevalence_protein_excess = c(NA_real_, NA_real_),
    people_under = c(NA_real_, NA_real_),
    people_over = c(NA_real_, NA_real_),
    population = c(NA_real_, 200)
  )
  country_na <- dplyr::mutate(country, population = c(NA_real_, 200))
  res_na <- whep:::.sjr_reconcile_band(band_na, country_na, 2015L)
  testthat::expect_identical(res_na$band_reconciliation_status, "pass")
  testthat::expect_true(is.na(res_na$band_max_headcount_excess))
  testthat::expect_identical(res_na$band_rows_without_headcount, 2L)

  # One-sided NA population mismatch aborts.
  testthat::expect_error(
    whep:::.sjr_reconcile_band(band_na, country, 2015L),
    class = "whep_sjr_unreconciled"
  )

  # Exact boundary (people_under + people_over == population) passes.
  band_exact <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    prevalence_protein_deficit = c(0.4, 0.25),
    prevalence_protein_excess = c(0.6, 0.75),
    people_under = c(40, 50),
    people_over = c(60, 150),
    population = c(100, 200)
  )
  res_exact <- whep:::.sjr_reconcile_band(band_exact, country, 2015L)
  testthat::expect_identical(res_exact$band_reconciliation_status, "pass")
  testthat::expect_equal(res_exact$band_max_headcount_excess, 0)

  # Exceeding population aborts.
  band_over <- dplyr::mutate(
    band_exact,
    prevalence_protein_excess = c(0.65, 0.75),
    people_over = c(65, 150)
  )
  testthat::expect_error(
    whep:::.sjr_reconcile_band(band_over, country, 2015L),
    class = "whep_sjr_unreconciled"
  )

  # .sjr_headcount_off edge cases.
  testthat::expect_identical(
    whep:::.sjr_headcount_off(
      people = c(NA_real_, 10, 10, 11),
      prevalence = c(NA_real_, 0.1, NA_real_, 0.1),
      population = c(100, 100, 100, 100),
      scale = rep(1e-6, 4L)
    ),
    c(FALSE, FALSE, TRUE, TRUE)
  )
})

# ---- Table assembly, population join, and parquet writing ------------------

testthat::test_that(".sjr_tables, .sjr_band_table, .sjr_add_population, and parquet writers verify schemas and checksums", {
  out <- .sjr_u_out(2015L)
  opts_comp <- whep:::.sjr_options()
  opts_flat <- whep:::.sjr_options(nourishment_thresholds = "flat")

  # .sjr_add_population preserves country rows lacking a nourishment match.
  country_extra <- dplyr::bind_rows(
    out$country_table$country,
    tibble::tibble(
      year = 2015L,
      polity_code = "ESP-1975-2025",
      exceedance_n_t = 0
    )
  )
  with_pop <- whep:::.sjr_add_population(country_extra, out$nourishment)
  testthat::expect_equal(nrow(with_pop), 3L)
  esp_row <- dplyr::filter(with_pop, .data$polity_code == "ESP-1975-2025")
  testthat::expect_true(is.na(esp_row$population))
  testthat::expect_true(is.na(esp_row$method_population))

  # .sjr_band_table returns NULL for flat mode, relocates population for composed.
  testthat::expect_null(
    whep:::.sjr_band_table(list(nourishment_band = NULL), opts_flat)
  )
  band_tbl <- whep:::.sjr_band_table(out, opts_comp)
  pop_idx <- match("population", names(band_tbl))
  over_idx <- match("people_over", names(band_tbl))
  testthat::expect_identical(pop_idx, over_idx + 1L)
  testthat::expect_identical(
    unique(band_tbl$nourishment_thresholds),
    "composed"
  )

  # .sjr_tables returns 7 composed tables, 6 flat tables, and aborts on empty.
  diag <- out$country_table$diagnostics
  country_pop <- whep:::.sjr_add_population(
    out$country_table$country,
    out$nourishment
  )
  tbls_comp <- whep:::.sjr_tables(out, country_pop, band_tbl, diag, opts_comp)
  testthat::expect_length(tbls_comp, 7L)
  testthat::expect_identical(
    unique(tbls_comp$country$nourishment_thresholds),
    "composed"
  )
  tbls_flat <- whep:::.sjr_tables(out, country_pop, NULL, diag, opts_flat)
  testthat::expect_length(tbls_flat, 6L)
  testthat::expect_false("band" %in% names(tbls_flat))
  testthat::expect_identical(
    unique(tbls_flat$class$nourishment_thresholds),
    "flat"
  )

  # Empty table or missing composed band aborts with whep_sjr_empty_output.
  testthat::expect_error(
    whep:::.sjr_tables(out, country_pop, NULL, diag, opts_comp),
    class = "whep_sjr_empty_output"
  )
  testthat::expect_error(
    whep:::.sjr_tables(out, country_pop[0, ], band_tbl, diag, opts_comp),
    class = "whep_sjr_empty_output"
  )

  # Parquet writers create readable files whose row counts and md5s match disk.
  root <- withr::local_tempdir()
  written_yr <- whep:::.sjr_write_year(tbls_comp, root, 2015L)
  testthat::expect_length(written_yr, 7L)
  for (rec in written_yr) {
    full_path <- file.path(root, rec$path)
    testthat::expect_true(file.exists(full_path))
    testthat::expect_identical(rec$md5, unname(tools::md5sum(full_path)))
    testthat::expect_identical(rec$rows, nrow(arrow::read_parquet(full_path)))
  }
  bind_tbl <- tibble::tibble(lon = 0.25, lat = 0.25, binding_threshold = "gw")
  written_bind <- whep:::.sjr_write_binding(bind_tbl, root)
  bind_path <- file.path(root, written_bind$path)
  testthat::expect_true(file.exists(bind_path))
  testthat::expect_identical(written_bind$rows, 1L)
  testthat::expect_identical(
    written_bind$md5,
    unname(tools::md5sum(bind_path))
  )
})

# ---- Tree state, manifest checks, year merging, and orchestration ----------

testthat::test_that(".sjr_whep_state, .sjr_manifest_header, .sjr_previous_manifest, .sjr_year_done, and .sjr_merge_year manage state", {
  sha <- strrep("a", 40L)

  # Mocked .sjr_git: clean repo, dirty repo, and git failure branches.
  testthat::local_mocked_bindings(
    .sjr_git = function(repo, args) {
      if (identical(args[[1L]], "rev-parse")) {
        return(sha)
      }
      character()
    }
  )
  clean_st <- whep:::.sjr_whep_state(".")
  testthat::expect_identical(clean_st$sha, sha)
  testthat::expect_true(clean_st$clean)
  testthat::expect_true(is.na(clean_st$diff_sha256))

  testthat::local_mocked_bindings(
    .sjr_git = function(repo, args) {
      if (identical(args[[1L]], "rev-parse")) {
        return(sha)
      }
      if (identical(args[[1L]], "status")) {
        return(" M R/sjos_n_run.R")
      }
      c("diff --git a/R/sjos_n_run.R b/R/sjos_n_run.R", "+# edit")
    }
  )
  dirty_st <- whep:::.sjr_whep_state(".")
  testthat::expect_false(dirty_st$clean)
  testthat::expect_identical(dirty_st$dirty_paths, "R/sjos_n_run.R")
  testthat::expect_match(dirty_st$diff_sha256, "^[0-9a-f]{64}$")

  # Failed git status aborts with whep_sjr_no_sha.
  testthat::local_mocked_bindings(
    .sjr_git = function(repo, args) {
      if (identical(args[[1L]], "rev-parse")) {
        return(sha)
      }
      structure(character(), status = 128L)
    }
  )
  testthat::expect_error(
    whep:::.sjr_whep_state("."),
    class = "whep_sjr_no_sha"
  )

  # Malformed SHA aborts with whep_sjr_no_sha.
  testthat::local_mocked_bindings(
    .sjr_git = function(repo, args) "not-a-sha"
  )
  testthat::expect_error(
    whep:::.sjr_whep_state("."),
    class = "whep_sjr_no_sha"
  )

  # .sjr_text_sha256 is deterministic; .sjr_same_path normalizes paths.
  h1 <- whep:::.sjr_text_sha256(c("line1", "line2"))
  h2 <- whep:::.sjr_text_sha256(c("line1", "line2"))
  testthat::expect_identical(h1, h2)
  testthat::expect_match(h1, "^[0-9a-f]{64}$")
  tmp <- withr::local_tempdir()
  testthat::expect_true(whep:::.sjr_same_path(tmp, file.path(tmp, ".")))
  testthat::expect_false(whep:::.sjr_same_path(tmp, file.path(tmp, "sub")))

  # .sjr_manifest_header records departures for clamp and empty list for keep.
  march_stub <- list(
    path = "/tmp/m.json",
    sha256 = strrep("f", 64L),
    whep_commit = strrep("b", 40L),
    schema_version = 9L,
    allocation = list(expected = "national", recorded = "none")
  )
  hdr_clamp <- whep:::.sjr_manifest_header(
    clean_st,
    march_stub,
    whep:::.sjr_options(negative_critical = "clamp")
  )
  hdr_keep <- whep:::.sjr_manifest_header(
    clean_st,
    march_stub,
    whep:::.sjr_options(
      negative_critical = "keep",
      nourishment_thresholds = "flat"
    )
  )
  testthat::expect_true(
    "negative_critical" %in% names(hdr_clamp$declared_departures)
  )
  testthat::expect_length(hdr_keep$declared_departures, 0L)
  testthat::expect_length(hdr_clamp$products, 7L)
  testthat::expect_length(hdr_keep$products, 6L)
  testthat::expect_named(
    whep:::.sjr_identity(hdr_clamp),
    c(
      "schema_version",
      "whep_sha",
      "whep_tree_clean",
      "input_march_manifest_hash",
      "options"
    )
  )

  # .sjr_check_tree refuses dirty tree without allow_dirty, dirty writes into
  # march_root, and mixing clean and dirty manifests in one root or arm.
  march_dir <- file.path(tmp, "tree_march")
  dir.create(march_dir)
  clean_dir <- file.path(tmp, "tree_clean")
  dirty_dir <- file.path(tmp, "tree_dirty")
  testthat::expect_identical(
    whep:::.sjr_check_tree(clean_st, FALSE, clean_dir, march_dir),
    clean_st
  )
  testthat::expect_error(
    whep:::.sjr_check_tree(dirty_st, FALSE, dirty_dir, march_dir),
    class = "whep_sjr_dirty_tree"
  )
  testthat::expect_error(
    whep:::.sjr_check_tree(dirty_st, TRUE, march_dir, march_dir),
    class = "whep_sjr_dirty_root"
  )
  whep:::.sjr_write_manifest(hdr_clamp, clean_dir)
  testthat::expect_error(
    whep:::.sjr_check_tree(dirty_st, TRUE, clean_dir, march_dir),
    class = "whep_sjr_dirty_root"
  )
  hdr_dirty <- whep:::.sjr_manifest_header(
    dirty_st,
    march_stub,
    whep:::.sjr_options()
  )
  whep:::.sjr_write_manifest(hdr_dirty, dirty_dir)
  testthat::expect_error(
    whep:::.sjr_check_tree(clean_st, FALSE, dirty_dir, march_dir),
    class = "whep_sjr_dirty_root"
  )

  # .sjr_previous_manifest and .sjr_check_inputs guard stray files, identity
  # mismatches, and modified input balance partitions.
  empty_root <- file.path(tmp, "prev_empty")
  dir.create(empty_root)
  testthat::expect_null(
    whep:::.sjr_previous_manifest(empty_root, hdr_clamp, march_dir)
  )
  stray_file <- file.path(
    empty_root,
    "whep_sjos_n",
    "year=2015",
    "part.parquet"
  )
  dir.create(dirname(stray_file), recursive = TRUE)
  writeLines("stray", stray_file)
  testthat::expect_error(
    whep:::.sjr_previous_manifest(empty_root, hdr_clamp, march_dir),
    class = "whep_sjr_unmanaged_output"
  )
  prev_ok <- whep:::.sjr_previous_manifest(clean_dir, hdr_clamp, march_dir)
  testthat::expect_identical(prev_ok$whep_sha, sha)
  testthat::expect_error(
    whep:::.sjr_previous_manifest(clean_dir, hdr_keep, march_dir),
    class = "whep_sjr_incompatible_output"
  )
  bal_rel <- whep:::.sjr_partition_rel("whep_n_balance_grid", 2015L)
  bal_file <- file.path(march_dir, bal_rel)
  dir.create(dirname(bal_file), recursive = TRUE)
  writeLines("v1", bal_file)
  bal_sha <- unname(tools::sha256sum(bal_file))
  in_rec <- list("2015" = list(path = bal_rel, sha256 = bal_sha))
  testthat::expect_identical(
    whep:::.sjr_check_inputs(in_rec, march_dir, "m.json"),
    in_rec
  )
  writeLines("v2", bal_file)
  testthat::expect_error(
    whep:::.sjr_check_inputs(in_rec, march_dir, "m.json"),
    class = "whep_sjr_incompatible_output"
  )

  # .sjr_year_done requires both manifest entries and files on disk.
  root <- file.path(tmp, "yr_done")
  prods <- c(a = "whep_sjos_n", b = "whep_sjos_n_diag")
  rel_a <- whep:::.sjr_partition_rel("whep_sjos_n", 2015L)
  rel_b <- whep:::.sjr_partition_rel("whep_sjos_n_diag", 2015L)
  for (rel in c(rel_a, rel_b)) {
    p <- file.path(root, rel)
    dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    writeLines("ok", p)
  }
  state <- list(
    partitions = list(
      list(year = 2015L, product = "whep_sjos_n", path = rel_a),
      list(year = 2015L, product = "whep_sjos_n_diag", path = rel_b)
    ),
    diagnostics = list(),
    input_balance = list(),
    years = integer()
  )
  testthat::expect_true(whep:::.sjr_year_done(state, root, 2015L, prods))
  testthat::expect_false(whep:::.sjr_year_done(state, root, 2016L, prods))
  # Deleting one parquet makes .sjr_year_done FALSE.
  unlink(file.path(root, rel_b))
  testthat::expect_false(whep:::.sjr_year_done(state, root, 2015L, prods))

  # .sjr_merge_year inserts years in sorted order and replaces existing years.
  merged <- whep:::.sjr_merge_year(
    list(partitions = list(), diagnostics = list(), input_balance = list()),
    list(
      year = 2016L,
      partitions = list(list(year = 2016L, product = "whep_sjos_n", rows = 2L)),
      diagnostics = list(year = 2016L),
      input = list(rows = 2L)
    )
  )
  merged <- whep:::.sjr_merge_year(
    merged,
    list(
      year = 2014L,
      partitions = list(list(year = 2014L, product = "whep_sjos_n", rows = 3L)),
      diagnostics = list(year = 2014L),
      input = list(rows = 3L)
    )
  )
  testthat::expect_identical(merged$years, c(2014L, 2016L))
  testthat::expect_identical(names(merged$diagnostics), c("2014", "2016"))
  # Replacing 2016L updates rows without duplicating partition records.
  merged <- whep:::.sjr_merge_year(
    merged,
    list(
      year = 2016L,
      partitions = list(list(year = 2016L, product = "whep_sjos_n", rows = 9L)),
      diagnostics = list(year = 2016L, updated = TRUE),
      input = list(rows = 9L)
    )
  )
  testthat::expect_length(merged$partitions, 2L)
  testthat::expect_identical(merged$partitions[[2L]]$rows, 9L)
  testthat::expect_true(merged$diagnostics[["2016"]]$updated)

  # .sjr_readers returns the five expected reader closures.
  rdrs <- whep:::.sjr_readers()
  testthat::expect_named(
    rdrs,
    c("critical", "binding", "cbs_food", "fbs_coverage", "extra")
  )
  testthat::expect_true(all(purrr::map_lgl(rdrs, is.function)))
  testthat::expect_identical(rdrs$extra(2015L), list())
})

testthat::test_that(".sjr_run orchestrates multi-year builds, resume, rebuild, fail-closed errors, and arm routing offline", {
  dir <- withr::local_tempdir()
  msg_2015 <- paste0(
    "! 2 polity-crop totals (10 t N) had no cells in the crop allocation;",
    " spreading uniformly across cropland."
  )
  march <- .sjr_u_march(
    file.path(dir, "march"),
    years = c(2015L, 2016L),
    reports = list("2015" = .sjr_u_report(msg_2015, year = 2015L))
  )
  out_root <- file.path(dir, "out")
  whep_st <- list(sha = strrep("a", 40L), clean = TRUE)

  tracker <- new.env(parent = emptyenv())
  tracker$calls <- integer()
  tracker$includes <- list()
  tracker$has_fbs <- logical()

  testthat::local_mocked_bindings(
    build_sjos_nitrogen = function(data, include = character(), ...) {
      yr <- unique(data$balance$year)[[1L]]
      tracker$calls <- c(tracker$calls, as.integer(yr))
      tracker$includes <- c(tracker$includes, list(include))
      tracker$has_fbs <- c(tracker$has_fbs, "fbs_coverage" %in% names(data))
      .sjr_u_out(yr, include_band = "band" %in% include)
    }
  )

  # 1) Initial 2-year primary build.
  manifest_path <- suppressMessages(whep:::.sjr_run(
    years = c(2015L, 2016L),
    march_root = march,
    out_root = out_root,
    context = list(readers = .sjr_u_readers(with_fbs = TRUE), whep = whep_st)
  ))
  testthat::expect_true(file.exists(manifest_path))
  testthat::expect_identical(tracker$calls, c(2015L, 2016L))
  testthat::expect_true(all(tracker$has_fbs))

  manifest <- jsonlite::read_json(manifest_path)
  testthat::expect_identical(unlist(manifest$years), c(2015L, 2016L))
  testthat::expect_length(manifest$partitions, 14L)
  testthat::expect_identical(
    manifest$diagnostics[["2015"]]$uniform_spread_status,
    "recorded"
  )
  testthat::expect_equal(
    manifest$diagnostics[["2015"]]$uniform_spread_share_of_input,
    0.1
  )
  testthat::expect_identical(
    manifest$diagnostics[["2016"]]$uniform_spread_status,
    "not_recorded"
  )

  # 2) Resume skips both finished years (0 new calls).
  tracker$calls <- integer()
  suppressMessages(whep:::.sjr_run(
    years = c(2015L, 2016L),
    march_root = march,
    out_root = out_root,
    context = list(readers = .sjr_u_readers(with_fbs = TRUE), whep = whep_st)
  ))
  testthat::expect_length(tracker$calls, 0L)

  # 3) Deleting one partition of 2015 triggers rebuild of 2015 only.
  unlink(file.path(out_root, "whep_sjos_n_diag", "year=2015", "part.parquet"))
  suppressMessages(whep:::.sjr_run(
    years = c(2015L, 2016L),
    march_root = march,
    out_root = out_root,
    context = list(readers = .sjr_u_readers(with_fbs = TRUE), whep = whep_st)
  ))
  testthat::expect_identical(tracker$calls, 2015L)

  # 4) force = TRUE rebuilds every requested year.
  tracker$calls <- integer()
  suppressMessages(whep:::.sjr_run(
    years = c(2015L, 2016L),
    march_root = march,
    out_root = out_root,
    force = TRUE,
    context = list(readers = .sjr_u_readers(with_fbs = TRUE), whep = whep_st)
  ))
  testthat::expect_identical(tracker$calls, c(2015L, 2016L))

  # 5) Non-primary flat/ara/keep arm writes under whep_sjos_n_arms and omits
  #    band + fbs_coverage when reader omits it.
  tracker$calls <- integer()
  tracker$includes <- list()
  tracker$has_fbs <- logical()
  arm_opts <- whep:::.sjr_options(
    land_use = "ara",
    negative_critical = "keep",
    nourishment_thresholds = "flat"
  )
  arm_manifest <- suppressMessages(whep:::.sjr_run(
    years = 2015L,
    march_root = march,
    out_root = out_root,
    options = arm_opts,
    context = list(readers = .sjr_u_readers(with_fbs = FALSE), whep = whep_st)
  ))
  arm_dir <- dirname(arm_manifest)
  testthat::expect_identical(basename(arm_dir), whep:::.sjr_arm_id(arm_opts))
  testthat::expect_false(dir.exists(file.path(arm_dir, "whep_sjos_n_band")))
  testthat::expect_identical(tracker$includes[[1L]], character())
  testthat::expect_false(tracker$has_fbs[[1L]])
  arm_json <- jsonlite::read_json(arm_manifest)
  testthat::expect_length(arm_json$declared_departures, 0L)
  testthat::expect_length(arm_json$partitions, 6L)

  # 6) Fail-closed partial run: 2015 persists; 2016 reconciliation breach writes
  #    zero 2016 partitions while preserving 2015 intact.
  fail_root <- file.path(dir, "fail_partial")
  testthat::local_mocked_bindings(
    build_sjos_nitrogen = function(data, include = character(), ...) {
      yr <- unique(data$balance$year)[[1L]]
      res <- .sjr_u_out(yr, include_band = "band" %in% include)
      if (identical(as.integer(yr), 2016L)) {
        res$country_table$country$exceedance_n_t[[1L]] <- 999
      }
      res
    }
  )
  testthat::expect_error(
    suppressMessages(whep:::.sjr_run(
      years = c(2015L, 2016L),
      march_root = march,
      out_root = fail_root,
      context = list(readers = .sjr_u_readers(with_fbs = TRUE), whep = whep_st)
    )),
    class = "whep_sjr_unreconciled"
  )
  partial_manifest <- jsonlite::read_json(
    file.path(fail_root, "whep_sjos_n_run_manifest.json")
  )
  testthat::expect_identical(unlist(partial_manifest$years), 2015L)
  testthat::expect_length(partial_manifest$partitions, 7L)
  testthat::expect_length(
    Sys.glob(file.path(fail_root, "whep_sjos_n*", "year=2016", "part.parquet")),
    0L
  )
})
