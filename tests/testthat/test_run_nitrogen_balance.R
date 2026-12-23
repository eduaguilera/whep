testthat::test_that("carbon_balance tolerated, livestock_intake not (#1289)", {
  tolerated <- whep:::.nbd_tolerated_stages()
  testthat::expect_true("carbon_balance" %in% tolerated)
  testthat::expect_false("livestock_intake" %in% tolerated)
})

testthat::test_that("a failed livestock_intake blocks the run", {
  report <- tibble::tribble(
    ~input, ~status,
    "cell_polity", "ok",
    "carbon_balance", "FAIL",
    "livestock_intake", "FAIL"
  )
  blockers <- whep:::.nbd_blocking_failures(report)
  testthat::expect_equal(blockers$input, "livestock_intake")
})

testthat::test_that("a failed carbon_balance alone blocks nothing", {
  report <- tibble::tribble(
    ~input, ~status,
    "cell_polity", "ok",
    "carbon_balance", "FAIL",
    "livestock_intake", "ok"
  )
  blockers <- whep:::.nbd_blocking_failures(report)
  testthat::expect_equal(nrow(blockers), 0L)
})

testthat::test_that("a genuine blocker outside the tolerated set still stops", {
  report <- tibble::tribble(
    ~input, ~status,
    "cell_polity", "FAIL",
    "carbon_balance", "ok",
    "livestock_intake", "ok"
  )
  blockers <- whep:::.nbd_blocking_failures(report)
  testthat::expect_equal(blockers$input, "cell_polity")
})

testthat::test_that("an explicit tolerated set overrides the default", {
  report <- tibble::tribble(
    ~input, ~status,
    "livestock_intake", "FAIL"
  )
  blockers <- whep:::.nbd_blocking_failures(
    report,
    tolerated = c("livestock_intake")
  )
  testthat::expect_equal(nrow(blockers), 0L)
})

testthat::test_that("a skipped livestock_intake is reported, not hidden", {
  report <- tibble::tribble(
    ~input, ~status,
    "cell_polity", "ok",
    "carbon_balance", "skip",
    "livestock_intake", "skip"
  )
  gaps <- whep:::.nbd_carried_gaps(report)
  testthat::expect_equal(gaps$input, c("carbon_balance", "livestock_intake"))
  testthat::expect_equal(nrow(whep:::.nbd_blocking_failures(report)), 0L)
  testthat::expect_equal(
    whep:::.nbd_gap_terms(gaps$input),
    c("som_mineralization", "manure and livestock intake")
  )
})

testthat::test_that("a failed livestock_intake is a blocker, not a gap", {
  report <- tibble::tribble(
    ~input, ~status,
    "carbon_balance", "FAIL",
    "livestock_intake", "FAIL"
  )
  testthat::expect_equal(
    whep:::.nbd_carried_gaps(report)$input,
    "carbon_balance"
  )
  testthat::expect_equal(
    whep:::.nbd_gap_terms("carbon_balance"),
    "som_mineralization"
  )
})

testthat::test_that("year_aware places every input on cell_polity (#1320)", {
  cell_polity <- tibble::tibble(lon = 30.25, lat = 55.25, area_code = 228L)
  support <- whep:::.nbd_placement_support(
    "year_aware",
    cell_polity,
    fixed = function() cli::cli_abort("the fixed support must not be read")
  )
  testthat::expect_identical(support, cell_polity)
})

testthat::test_that("constant places every input on the fixed support", {
  fixed <- tibble::tibble(lon = 30.25, lat = 55.25, area_code = 185L)
  support <- whep:::.nbd_placement_support(
    "constant",
    tibble::tibble(lon = 30.25, lat = 55.25, area_code = 228L),
    fixed = function() fixed
  )
  testthat::expect_identical(support, fixed)
  testthat::expect_error(
    whep:::.nbd_placement_support("fixed_year", fixed),
    "must be one of"
  )
})

testthat::test_that(".nbd_cropland_ha summarises polity_code ag_land_support (#1811)", {
  support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~item_cbs_code, ~land_use,   ~area_ha,
    0.25, 40.25, "ESP-1800-2025", 2010L, 2511L,          "cropland",  120,
    0.25, 40.25, "ESP-1800-2025", 2010L, 2513L,          "cropland",  80,
    0.25, 40.25, "ESP-1800-2025", 2010L, 3000L,          "grassland", 500
  )
  out <- whep:::.nbd_cropland_ha(support)
  testthat::expect_identical(
    names(out),
    c("lon", "lat", "polity_code", "year", "cropland_ha")
  )
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$cropland_ha, 200)
  testthat::expect_error(
    whep:::.nbd_cropland_ha(dplyr::select(support, -"polity_code")),
    "polity_code"
  )
})

testthat::test_that(".nbd_crops_table keys sub_territory on polity_code (#1811)", {
  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 1000,
    2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     300,
    2009L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 900,
    2009L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     280
  )
  crops <- whep:::.nbd_crops_table(primary, 2010L)
  testthat::expect_identical(unique(crops$year), 2010L)
  testthat::expect_identical(crops$sub_territory, "ESP-1800-2025")
  testthat::expect_false("area_code" %in% names(crops))
})

testthat::test_that(".nbd_grid_npp spreads polity_code NPP on polity or legacy allocation (#1811)", {
  npp <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2010L,
    area_ha = 100,
    crop_npp_n_t = 40
  )
  alloc_area <- list(
    weights = tibble::tribble(
      ~lon, ~lat,  ~area_code, ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
      0.25, 40.25, 203L,       15L,             2010L, 75,            0.75,
      0.75, 40.25, 203L,       15L,             2010L, 25,            0.25
    ),
    fallback = tibble::tribble(
      ~lon, ~lat,  ~area_code, ~year, ~cropland_weight,
      0.25, 40.25, 203L,       2010L, 0.75,
      0.75, 40.25, 203L,       2010L, 0.25
    ),
    share = "polity_frac"
  )
  alloc_pol <- list(
    weights = dplyr::mutate(
      dplyr::select(alloc_area$weights, -"area_code"),
      polity_code = "ESP-1800-2025"
    ),
    fallback = dplyr::mutate(
      dplyr::select(alloc_area$fallback, -"area_code"),
      polity_code = "ESP-1800-2025"
    ),
    share = "polity_frac"
  )
  out_area <- whep:::.nbd_grid_npp(npp, alloc_area)
  out_pol <- whep:::.nbd_grid_npp(npp, alloc_pol)
  testthat::expect_equal(sum(out_area$crop_npp_n_t), 40)
  testthat::expect_equal(out_area$crop_npp_n_t, c(30, 10))
  testthat::expect_equal(out_area, out_pol)
})

testthat::test_that(".nbd_drop_uncelled_fert matches on polity_code and drops uncelled (#1811)", {
  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2010L, "ESP-1800-2025", 2511L,          "ha",  500,
    2010L, "ISL-1800-2025", 2511L,          "ha",  10
  )
  cropland_ha <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    cropland_ha = 400
  )
  fertilizer <- tibble::tribble(
    ~Year, ~`Area Code`, ~Element,           ~Item,                          ~Value,
    2010L, 203L,         "Agricultural Use", "Nutrient nitrogen N (total)",  1000,
    2010L, 99L,          "Agricultural Use", "Nutrient nitrogen N (total)",  15
  )
  coello <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    kg_n_ha = 80
  )
  out <- whep:::.nbd_drop_uncelled_fert(
    fertilizer,
    primary,
    cropland_ha = cropland_ha,
    action = "drop",
    coello_rates = coello
  )
  testthat::expect_equal(out$fertilizer$`Area Code`, 203L)
  testthat::expect_identical(out$removed$polity_code, "ISL-1800-2025")
  testthat::expect_false("area_code" %in% names(out$removed))
  testthat::expect_equal(out$removed$synthetic_n_t, 15)
  testthat::expect_error(
    whep:::.nbd_drop_uncelled_fert(
      fertilizer,
      primary,
      cropland_ha = cropland_ha,
      action = "abort",
      coello_rates = coello
    ),
    class = "whep_uncelled_fertilizer"
  )
  null_out <- whep:::.nbd_drop_uncelled_fert(NULL, primary)
  testthat::expect_null(null_out$fertilizer)
  testthat::expect_null(null_out$removed)
})

testthat::test_that(".nbd_drop_uncelled_manure matches on polity_code and drops uncelled (#1811)", {
  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2010L, "ESP-1800-2025", 2511L,          "ha",  500,
    2010L, "ISL-1800-2025", 2511L,          "ha",  10
  )
  cropland_ha <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    cropland_ha = 400
  )
  manure <- tibble::tribble(
    ~Year, ~`Area Code`, ~Source,      ~Item,         ~Element,                               ~Value,
    2010L, 203L,         "FAO TIER 1", "All Animals", "Manure applied to soils (N content)",  200000,
    2010L, 99L,          "FAO TIER 1", "All Animals", "Manure applied to soils (N content)",  5000
  )
  out <- whep:::.nbd_drop_uncelled_manure(
    manure,
    primary,
    cropland_ha,
    action = "drop"
  )
  testthat::expect_equal(out$manure$`Area Code`, 203L)
  testthat::expect_identical(out$removed$polity_code, "ISL-1800-2025")
  testthat::expect_false("area_code" %in% names(out$removed))
  testthat::expect_equal(out$removed$manure_applied_n_t, 5)
  testthat::expect_error(
    whep:::.nbd_drop_uncelled_manure(
      manure,
      primary,
      cropland_ha,
      action = "abort"
    ),
    class = "whep_uncelled_manure"
  )
  null_out <- whep:::.nbd_drop_uncelled_manure(NULL, primary, cropland_ha)
  testthat::expect_null(null_out$manure)
  testthat::expect_null(null_out$removed)
})

testthat::test_that(".nbd_driver_march_identity omits placeholder_climate and records options (#1813)", {
  whep_state <- list(
    sha = strrep("a", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  config <- list(
    resolution = "grid",
    loss_methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "yield_split"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE
  )
  id <- whep:::.nbd_driver_march_identity(config, whep_state = whep_state)
  testthat::expect_false("placeholder_climate" %in% names(id$options))
  testthat::expect_identical(id$options$component_policy, "pool_missing")
  testthat::expect_identical(id$options$regime, "yield_split")
  testthat::expect_identical(
    names(id$options$loss_methods),
    c("nh3", "n2o", "leaching")
  )
  bad_res <- utils::modifyList(config, list(resolution = "polity"))
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(bad_res, whep_state = whep_state),
    class = "whep_nbd_march_resolution"
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      config[setdiff(names(config), "component_policy")],
      whep_state = whep_state
    ),
    "component_policy"
  )
})

testthat::test_that(".nbd_alloc_from_layer reuses regime_areas without rerunning crop engine (#1832)", {
  inputs <- .ca_engine_inputs()
  fodder <- .ca_fodder_patterns()
  cp_area <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    area_code = 10L,
    polity_frac = 1,
    cell_area_ha = 1000,
    cell_area_frac = 1
  )
  supp <- whep:::.normalize_carbon_support(cp_area, "cell_polity")
  layer <- suppressMessages(suppressWarnings(
    whep:::.sci_engine_crops(2010L, supp, inputs)
  ))
  expected <- suppressMessages(suppressWarnings(whep:::.crop_allocation(
    2010L,
    supp,
    list(engine_inputs = inputs, fodder_patterns = fodder)
  )))

  cp_pol <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    year = 2010L,
    polity_frac = 1,
    cell_area_ha = 1000,
    cell_area_frac = 1
  )
  supp_pol <- whep:::.normalize_carbon_support(cp_pol, "cell_polity")
  layer_pol <- suppressMessages(
    whep:::.sci_engine_crops(2010L, supp_pol, inputs)
  )
  expected_pol <- suppressMessages(whep:::.crop_allocation(
    2010L,
    supp_pol,
    list(engine_inputs = inputs, fodder_patterns = fodder)
  ))

  testthat::local_mocked_bindings(
    .sci_engine_crops = function(...) {
      cli::cli_abort("crop engine must not rerun")
    },
    .package = "whep"
  )
  reused <- whep:::.nbd_alloc_from_layer(
    2010L,
    cp_area,
    layer,
    fodder_patterns = fodder
  )
  testthat::expect_identical(reused, expected)

  reused_pol <- whep:::.nbd_alloc_from_layer(
    2010L,
    cp_pol,
    layer_pol,
    fodder_patterns = fodder
  )
  testthat::expect_identical(reused_pol, expected_pol)
  testthat::expect_error(
    whep:::.nbd_alloc_from_layer(2010L, cp_pol, NULL, fodder_patterns = fodder),
    "regime_areas"
  )
})

testthat::test_that(".nbd_balance_data wires regime_areas to balance and loss drivers (#1832)", {
  layer <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    rainfed_ha = 80,
    irrigated_ha = 20
  )
  n_inputs <- tibble::tibble(year = 2010L)
  out <- whep:::.nbd_balance_data(
    list(cell_polity = "cp", n_loss_driver_inputs = list(cru = "ok")),
    n_inputs = n_inputs,
    regime_areas = layer
  )
  testthat::expect_identical(out$n_inputs, n_inputs)
  testthat::expect_identical(out$regime_areas, layer)
  testthat::expect_identical(out$n_loss_driver_inputs$regime_areas, layer)
  testthat::expect_identical(out$n_loss_driver_inputs$cru, "ok")
})

testthat::test_that("fatal input-contract errors in carbon_balance block the run (#1812)", {
  report <- tibble::tribble(
    ~input,           ~status, ~error_class,
    "cell_polity",    "ok",    NA_character_,
    "carbon_balance", "FAIL",  "whep_polity_key|rlang_error|error|condition"
  )
  blockers <- whep:::.nbd_blocking_failures(report)
  gaps <- whep:::.nbd_carried_gaps(report)
  testthat::expect_equal(blockers$input, "carbon_balance")
  testthat::expect_equal(nrow(gaps), 0L)

  # A missing-surface failure in carbon_balance remains tolerated.
  soft <- tibble::tribble(
    ~input,           ~status, ~error_class,
    "cell_polity",    "ok",    NA_character_,
    "carbon_balance", "FAIL",  "rlang_error|error|condition"
  )
  testthat::expect_equal(nrow(whep:::.nbd_blocking_failures(soft)), 0L)
  testthat::expect_equal(whep:::.nbd_carried_gaps(soft)$input, "carbon_balance")

  # A prebuilt-carbon contract error in carbon_balance must block the run.
  prebuilt_bad <- tibble::tribble(
    ~input,           ~status, ~error_class,
    "cell_polity",    "ok",    NA_character_,
    "carbon_balance", "FAIL",  "whep_nbd_prebuilt_carbon|rlang_error|error|condition"
  )
  testthat::expect_equal(
    whep:::.nbd_blocking_failures(prebuilt_bad)$input,
    "carbon_balance"
  )
  testthat::expect_equal(nrow(whep:::.nbd_carried_gaps(prebuilt_bad)), 0L)
})

testthat::test_that(".nbd_driver_march_identity records carbon_source (#1826)", {
  whep_state <- list(
    sha = strrep("a", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  config <- list(
    resolution = "grid",
    loss_methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "yield_split"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE
  )
  id_default <- whep:::.nbd_driver_march_identity(
    config,
    whep_state = whep_state
  )
  testthat::expect_identical(id_default$options$carbon_source, "built")

  id_prebuilt <- whep:::.nbd_driver_march_identity(
    utils::modifyList(config, list(carbon_source = "prebuilt")),
    whep_state = whep_state
  )
  testthat::expect_identical(id_prebuilt$options$carbon_source, "prebuilt")

  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(config, list(carbon_source = "cached")),
      whep_state = whep_state
    ),
    "carbon_source"
  )
})

testthat::test_that(".nbd_read_prebuilt_carbon loads rds and parquet at grid and polity (#1826)", {
  dir <- withr::local_tempdir()
  grid_tbl <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~land_use,   ~son_change_kgn_ha, ~area_ha,
    0.25, 40.25, "ESP-1800-2025", 2009L, "cropland",  1.5,                100,
    0.25, 40.25, "ESP-1800-2025", 2010L, "cropland",  2.5,                120,
    0.75, 40.25, "ESP-1800-2025", 2010L, "grassland", -0.5,               80
  )
  polity_tbl <- dplyr::select(grid_tbl, -"lon", -"lat")

  rds_grid <- file.path(dir, "carbon_grid.rds")
  pq_grid <- file.path(dir, "carbon_grid.parquet")
  rds_pol <- file.path(dir, "carbon_polity.rds")
  pq_pol <- file.path(dir, "carbon_polity.parquet")
  saveRDS(grid_tbl, rds_grid)
  arrow::write_parquet(grid_tbl, pq_grid)
  saveRDS(polity_tbl, rds_pol)
  arrow::write_parquet(polity_tbl, pq_pol)

  expected_grid <- dplyr::filter(grid_tbl, .data$year == 2010L)
  expected_pol <- dplyr::filter(polity_tbl, .data$year == 2010L)

  testthat::expect_equal(
    whep:::.nbd_read_prebuilt_carbon(rds_grid, 2010L, "grid"),
    expected_grid
  )
  testthat::expect_equal(
    whep:::.nbd_read_prebuilt_carbon(pq_grid, 2010L, "grid"),
    expected_grid
  )
  testthat::expect_equal(
    whep:::.nbd_read_prebuilt_carbon(rds_pol, 2010L, "polity"),
    expected_pol
  )
  testthat::expect_equal(
    whep:::.nbd_read_prebuilt_carbon(pq_pol, 2010L, "polity"),
    expected_pol
  )
})

testthat::test_that(".nbd_read_prebuilt_carbon reads per-year and Hive directories (#1826)", {
  root <- withr::local_tempdir()
  grid_tbl <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~land_use,  ~son_change_kgn_ha, ~area_ha,
    0.25, 40.25, "ESP-1800-2025", 2009L, "cropland", 1.5,                100,
    0.25, 40.25, "ESP-1800-2025", 2010L, "cropland", 2.5,                120
  )

  # Flat block parquet directory (build_carbon_balance(output_dir = ...) layout).
  pq_dir <- file.path(root, "pq_blocks")
  dir.create(pq_dir)
  arrow::write_parquet(
    dplyr::filter(grid_tbl, .data$year == 2009L),
    file.path(pq_dir, "part_001.parquet")
  )
  arrow::write_parquet(
    dplyr::filter(grid_tbl, .data$year == 2010L),
    file.path(pq_dir, "part_002.parquet")
  )
  writeLines("{}", file.path(pq_dir, "manifest.json"))
  out_pq <- whep:::.nbd_read_prebuilt_carbon(pq_dir, 2010L, "grid")
  testthat::expect_equal(out_pq, dplyr::filter(grid_tbl, .data$year == 2010L))

  # Hive-partitioned parquet directory with year stripped from file schema.
  hive_dir <- file.path(root, "pq_hive")
  dir.create(file.path(hive_dir, "year=2009"), recursive = TRUE)
  dir.create(file.path(hive_dir, "year=2010"), recursive = TRUE)
  arrow::write_parquet(
    dplyr::select(dplyr::filter(grid_tbl, .data$year == 2009L), -"year"),
    file.path(hive_dir, "year=2009", "part.parquet")
  )
  arrow::write_parquet(
    dplyr::select(dplyr::filter(grid_tbl, .data$year == 2010L), -"year"),
    file.path(hive_dir, "year=2010", "part.parquet")
  )
  writeLines("{}", file.path(hive_dir, "manifest.json"))
  out_hive <- whep:::.nbd_read_prebuilt_carbon(hive_dir, 2010L, "grid")
  testthat::expect_identical(unique(out_hive$year), 2010L)
  testthat::expect_equal(out_hive$son_change_kgn_ha, 2.5)
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(hive_dir, 2011L, "grid"),
    class = "whep_nbd_prebuilt_carbon"
  )

  # Per-year RDS directory.
  rds_dir <- file.path(root, "rds_years")
  dir.create(rds_dir)
  saveRDS(
    dplyr::filter(grid_tbl, .data$year == 2009L),
    file.path(rds_dir, "carbon_2009.rds")
  )
  saveRDS(
    dplyr::filter(grid_tbl, .data$year == 2010L),
    file.path(rds_dir, "carbon_2010.rds")
  )
  out_rds <- whep:::.nbd_read_prebuilt_carbon(rds_dir, 2010L, "grid")
  testthat::expect_equal(out_rds, dplyr::filter(grid_tbl, .data$year == 2010L))
})

testthat::test_that(".nbd_read_prebuilt_carbon aborts loudly on missing file, year, or columns (#1826)", {
  dir <- withr::local_tempdir()
  polity_tbl <- tibble::tribble(
    ~polity_code,    ~year, ~land_use,  ~son_change_kgn_ha, ~area_ha,
    "ESP-1800-2025", 2010L, "cropland", 2.5,                120
  )
  pol_rds <- file.path(dir, "polity.rds")
  pol_pq <- file.path(dir, "polity.parquet")
  saveRDS(polity_tbl, pol_rds)
  arrow::write_parquet(polity_tbl, pol_pq)

  # Missing file.
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(file.path(dir, "nope.rds"), 2010L, "grid"),
    class = "whep_nbd_prebuilt_carbon"
  )

  # Missing year (nrow == 0 after filtering).
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(pol_rds, 2011L, "polity"),
    class = "whep_nbd_prebuilt_carbon"
  )
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(pol_pq, 2011L, "polity"),
    class = "whep_nbd_prebuilt_carbon"
  )

  # Missing lon/lat at grid resolution.
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(pol_rds, 2010L, "grid"),
    class = "whep_nbd_prebuilt_carbon"
  )
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(pol_pq, 2010L, "grid"),
    class = "whep_nbd_prebuilt_carbon"
  )

  # Missing required core column.
  no_son <- file.path(dir, "no_son.rds")
  saveRDS(dplyr::select(polity_tbl, -"son_change_kgn_ha"), no_son)
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(no_son, 2010L, "polity"),
    class = "whep_nbd_prebuilt_carbon"
  )

  # Unsupported format, empty directory, and non-data-frame RDS.
  csv_path <- file.path(dir, "carbon.csv")
  writeLines("year,area_ha\n2010,10", csv_path)
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(csv_path, 2010L, "polity"),
    class = "whep_nbd_prebuilt_carbon"
  )
  empty_dir <- file.path(dir, "empty")
  dir.create(empty_dir)
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(empty_dir, 2010L, "grid"),
    class = "whep_nbd_prebuilt_carbon"
  )
  bad_rds <- file.path(dir, "not_df.rds")
  saveRDS(list(a = 1L), bad_rds)
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(bad_rds, 2010L, "polity"),
    class = "whep_nbd_prebuilt_carbon"
  )
})

testthat::test_that(".nbd_run_isolated matches in-process and subprocess, and propagates errors (#777)", {
  add_tbl <- function(x, y) {
    tibble::tibble(sum = x + y, pid = Sys.getpid())
  }

  in_proc <- whep:::.nbd_run_isolated(
    add_tbl,
    args = list(x = 10L, y = 5L),
    isolate = FALSE
  )
  testthat::expect_identical(in_proc$sum, 15L)
  testthat::expect_identical(in_proc$pid, Sys.getpid())

  # In-process error propagation.
  testthat::expect_error(
    whep:::.nbd_run_isolated(
      function() cli::cli_abort("in-proc boom", class = "whep_test_iso_err"),
      isolate = FALSE
    ),
    class = "whep_test_iso_err"
  )

  # Input validation and missing-callr abort branch.
  testthat::expect_error(whep:::.nbd_run_isolated("not_a_fn"), "function")
  testthat::expect_error(
    whep:::.nbd_run_isolated(add_tbl, args = "not_a_list"),
    "list"
  )
  testthat::expect_error(
    whep:::.nbd_run_isolated(add_tbl, isolate = NA),
    "TRUE"
  )
  testthat::with_mocked_bindings(
    .nbd_has_callr = function() FALSE,
    .package = "whep",
    {
      testthat::expect_error(
        whep:::.nbd_run_isolated(
          add_tbl,
          args = list(x = 1L, y = 2L),
          isolate = TRUE
        ),
        class = "whep_nbd_callr_required"
      )
    }
  )

  # Subprocess parity, PID separation, whep namespace access, and error propagation.
  testthat::skip_if_not_installed("callr")
  sub_proc <- whep:::.nbd_run_isolated(
    add_tbl,
    args = list(x = 10L, y = 5L),
    isolate = TRUE
  )
  testthat::expect_identical(sub_proc$sum, in_proc$sum)
  testthat::expect_false(identical(sub_proc$pid, Sys.getpid()))

  testthat::expect_identical(
    whep:::.nbd_run_isolated(whep:::.nbd_tolerated_stages, isolate = TRUE),
    whep:::.nbd_tolerated_stages()
  )

  testthat::expect_error(
    whep:::.nbd_run_isolated(
      function() cli::cli_abort("subproc boom", class = "whep_test_iso_err"),
      isolate = TRUE
    ),
    class = "whep_test_iso_err"
  )
  testthat::expect_error(
    whep:::.nbd_run_isolated(
      function() stop("plain subproc boom"),
      isolate = TRUE
    ),
    "plain subproc boom"
  )
})

testthat::test_that(".nbd_parse_flag and .nbd_strip_cb_extracts handle driver options (#777, #1832)", {
  testthat::expect_false(whep:::.nbd_parse_flag("", "WHEP_NBD_ISOLATE_BUILD"))
  testthat::expect_false(whep:::.nbd_parse_flag("0", "WHEP_NBD_ISOLATE_BUILD"))
  testthat::expect_false(
    whep:::.nbd_parse_flag("FALSE", "WHEP_NBD_ISOLATE_BUILD")
  )
  testthat::expect_true(whep:::.nbd_parse_flag("1", "WHEP_NBD_ISOLATE_BUILD"))
  testthat::expect_true(whep:::.nbd_parse_flag(
    "true",
    "WHEP_NBD_ISOLATE_BUILD"
  ))
  testthat::expect_true(whep:::.nbd_parse_flag(
    "TRUE",
    "WHEP_NBD_ISOLATE_BUILD"
  ))
  testthat::expect_error(
    whep:::.nbd_parse_flag("maybe", "WHEP_NBD_ISOLATE_BUILD"),
    "WHEP_NBD_ISOLATE_BUILD"
  )

  tbl <- tibble::tibble(year = 2010L, value = 1)
  attr(tbl, ".cb_extracts") <- list(huge = 1:10)
  attr(tbl, "keep_me") <- "yes"
  stripped <- whep:::.nbd_strip_cb_extracts(tbl)
  testthat::expect_null(attr(stripped, ".cb_extracts"))
  testthat::expect_identical(attr(stripped, "keep_me"), "yes")
  testthat::expect_equal(stripped$value, 1)
  testthat::expect_null(whep:::.nbd_strip_cb_extracts(NULL))
})

testthat::test_that(".nbd_balance_data forwards regime_production and strips .cb_extracts (#1832)", {
  prod <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    unit = "tonnes",
    value = 100
  )
  attr(prod, ".cb_extracts") <- list(huge = 1:5)
  n_inputs <- tibble::tibble(year = 2010L)
  out <- whep:::.nbd_balance_data(
    list(cell_polity = "cp"),
    n_inputs = n_inputs,
    regime_production = prod
  )
  testthat::expect_null(attr(out$regime_production, ".cb_extracts"))
  testthat::expect_equal(out$regime_production$value, 100)
})

testthat::test_that(".nbd_cbs_with_regime_prod and .nbd_regime_prod trim 1961-2023 production (#1832)", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~extra_col,
    1950L, "ESP-1800-2025", 15L,             "tonnes", 50,     "old",
    2010L, "ESP-1800-2025", 15L,             "tonnes", 400,    "drop",
    2010L, "ESP-1800-2025", 15L,             "ha",     100,    "drop",
    2010L, "ESP-1800-2025", 15L,             "heads",  99,     "drop"
  )
  attr(prod, ".cb_extracts") <- list(blob = 1:10)
  cbs_tbl <- tibble::tibble(
    year = 2010L,
    item_cbs_code = 2511L,
    production = 400
  )

  pp_calls <- 0L
  testthat::local_mocked_bindings(
    get_wide_cbs = function(years = NULL, ...) {
      testthat::expect_identical(years, 2010L)
      cbs_tbl
    },
    .cached_cbs_primary_prod = function() prod,
    get_primary_production = function(years = NULL, ...) {
      pp_calls <<- pp_calls + 1L
      dplyr::filter(prod, .data$year %in% years)
    },
    .package = "whep"
  )

  bundle <- whep:::.nbd_cbs_with_regime_prod(2010L, include_regime = TRUE)
  testthat::expect_identical(pp_calls, 0L)
  testthat::expect_identical(bundle$cbs, cbs_tbl)
  testthat::expect_null(attr(bundle$regime_production, ".cb_extracts"))
  testthat::expect_true(all(bundle$regime_production$year %in% 1961:2023))
  testthat::expect_setequal(bundle$regime_production$unit, c("tonnes", "ha"))
  testthat::expect_false("extra_col" %in% names(bundle$regime_production))

  no_reg <- whep:::.nbd_cbs_with_regime_prod(2010L, include_regime = FALSE)
  testthat::expect_identical(no_reg$cbs, cbs_tbl)
  testthat::expect_null(no_reg$regime_production)

  standalone <- whep:::.nbd_regime_prod()
  testthat::expect_identical(pp_calls, 1L)
  testthat::expect_null(attr(standalone, ".cb_extracts"))
  testthat::expect_equal(standalone, bundle$regime_production)
})

testthat::test_that(".nbd_whep_state detects staged and unstaged changes in code and package data", {
  testthat::skip_if(Sys.which("git") == "", "git is not available")
  repo <- withr::local_tempdir()
  git <- \(...) {
    system2("git", c("-C", shQuote(repo), ...), stdout = TRUE, stderr = TRUE)
  }
  git("init", "-q")
  git("config", "user.email", "t@example.org")
  git("config", "user.name", "t")
  dir.create(file.path(repo, "R"))
  dir.create(file.path(repo, "data"))
  dir.create(file.path(repo, "inst", "extdata"), recursive = TRUE)
  dir.create(file.path(repo, "inst", "scripts"), recursive = TRUE)
  writeLines("x <- 1", file.path(repo, "R", "a.R"))
  writeLines("y <- 1", file.path(repo, "inst", "scripts", "s.R"))
  writeLines(
    "pin,ver\na,1",
    file.path(repo, "inst", "extdata", "whep_inputs.csv")
  )
  saveRDS(tibble::tibble(a = 1L), file.path(repo, "data", "whep_inputs.rda"))
  writeLines("notes", file.path(repo, "NEWS.md"))
  git("add", "-A")
  git("commit", "-q", "-m", "init")

  clean <- whep:::.nbd_whep_state(repo)
  testthat::expect_match(clean$sha, "^[0-9a-f]{40}$")
  testthat::expect_true(clean$clean)
  testthat::expect_true(is.na(clean$diff_sha256))

  # Docs and untracked files leave the tree clean.
  writeLines("changed", file.path(repo, "NEWS.md"))
  writeLines("z <- 1", file.path(repo, "R", "untracked.R"))
  testthat::expect_true(whep:::.nbd_whep_state(repo)$clean)

  # Staged-only change to data/ and inst/extdata/ (the #1820 cherry-pick case)
  # must report whep_tree_clean == FALSE.
  writeLines(
    "pin,ver\na,2",
    file.path(repo, "inst", "extdata", "whep_inputs.csv")
  )
  saveRDS(tibble::tibble(a = 2L), file.path(repo, "data", "whep_inputs.rda"))
  git("add", "data/whep_inputs.rda", "inst/extdata/whep_inputs.csv")
  staged_data <- whep:::.nbd_whep_state(repo)
  testthat::expect_false(staged_data$clean)
  testthat::expect_setequal(
    staged_data$dirty_paths,
    c("data/whep_inputs.rda", "inst/extdata/whep_inputs.csv")
  )
  testthat::expect_match(staged_data$diff_sha256, "^[0-9a-f]{64}$")

  # Changing the binary .rda payload to a different staged value changes the hash.
  saveRDS(tibble::tibble(a = 3L), file.path(repo, "data", "whep_inputs.rda"))
  git("add", "data/whep_inputs.rda")
  staged_data_2 <- whep:::.nbd_whep_state(repo)
  testthat::expect_false(identical(
    staged_data$diff_sha256,
    staged_data_2$diff_sha256
  ))

  # Staged-only change to R/ marks whep_tree_clean == FALSE in march identity.
  git(
    "reset",
    "-q",
    "HEAD",
    "--",
    "data/whep_inputs.rda",
    "inst/extdata/whep_inputs.csv"
  )
  git("checkout", "--", "data/whep_inputs.rda", "inst/extdata/whep_inputs.csv")
  writeLines("x <- 2", file.path(repo, "R", "a.R"))
  git("add", "R/a.R")
  staged_r <- whep:::.nbd_whep_state(repo)
  testthat::expect_false(staged_r$clean)
  testthat::expect_identical(staged_r$dirty_paths, "R/a.R")
  cfg <- list(
    resolution = "grid",
    loss_methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "yield_split"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE
  )
  id <- withr::with_dir(repo, whep:::.nbd_driver_march_identity(cfg))
  testthat::expect_false(id$whep_tree_clean)
  testthat::expect_identical(id$whep_dirty_diff_sha256, staged_r$diff_sha256)

  # Unstaged change to R/ also marks clean == FALSE.
  git("reset", "-q", "HEAD", "--", "R/a.R")
  unstaged_r <- whep:::.nbd_whep_state(repo)
  testthat::expect_false(unstaged_r$clean)
  testthat::expect_identical(unstaged_r$dirty_paths, "R/a.R")

  testthat::expect_error(
    whep:::.nbd_whep_state(file.path(repo, "nowhere")),
    class = "whep_sjr_no_sha"
  )
})

testthat::test_that(".nbd_exceedance_totals summarises cell and crop exceedance columns in Tg N/yr", {
  cell_exc <- tibble::tribble(
    ~cell_id, ~cell_actual_n_t, ~cell_critical_n_t, ~cell_signed_margin_n_t, ~cell_positive_overshoot_n_t,
    1L,       NA_real_,         NA_real_,           NA_real_,                NA_real_,
    2L,       2.5e6,            1.0e6,              1.5e6,                   1.5e6,
    3L,       0.5e6,            1.0e6,             -0.5e6,                   0.0
  )
  cell_totals <- whep:::.nbd_exceedance_totals(cell_exc)
  testthat::expect_identical(nrow(cell_totals), 1L)
  testthat::expect_identical(
    names(cell_totals),
    c(
      "cell_actual_n_t",
      "cell_critical_n_t",
      "cell_signed_margin_n_t",
      "cell_positive_overshoot_n_t"
    )
  )
  testthat::expect_equal(cell_totals$cell_actual_n_t, 3.0)
  testthat::expect_equal(cell_totals$cell_critical_n_t, 2.0)
  testthat::expect_equal(cell_totals$cell_signed_margin_n_t, 1.0)
  testthat::expect_equal(cell_totals$cell_positive_overshoot_n_t, 1.5)

  # At crop/grid resolution both crop-attributed and repeated cell_* columns
  # exist; summarise only crop-attributed columns to avoid double counting.
  grid_exc <- tibble::tribble(
    ~cell_id, ~item_cbs_code, ~actual_n_t, ~critical_n_t, ~exceedance_n_t, ~within_boundary_n_t, ~cell_actual_n_t,
    2L,       2511L,          1.5e6,       0.6e6,         0.9e6,           0.6e6,                2.5e6,
    2L,       2514L,          1.0e6,       0.4e6,         0.6e6,           0.4e6,                2.5e6
  )
  grid_totals <- whep:::.nbd_exceedance_totals(grid_exc)
  testthat::expect_identical(
    names(grid_totals),
    c("actual_n_t", "critical_n_t", "exceedance_n_t", "within_boundary_n_t")
  )
  testthat::expect_equal(grid_totals$actual_n_t, 2.5)
  testthat::expect_equal(grid_totals$exceedance_n_t, 1.5)
})

testthat::test_that(".nbd_parse_years parses singles, ranges, lists, and rejects invalid specs (#1826)", {
  testthat::expect_identical(whep:::.nbd_parse_years("2010"), 2010L)
  testthat::expect_identical(whep:::.nbd_parse_years("1961:1963"), 1961L:1963L)
  testthat::expect_identical(whep:::.nbd_parse_years("1961-1963"), 1961L:1963L)
  testthat::expect_identical(
    whep:::.nbd_parse_years("1961,1990,2010"),
    c(1961L, 1990L, 2010L)
  )
  testthat::expect_identical(
    whep:::.nbd_parse_years(" 2010, 1961:1963, 1962-1964, 1961 "),
    c(1961L, 1962L, 1963L, 1964L, 2010L)
  )
  testthat::expect_identical(
    whep:::.nbd_parse_years(c(2010, 1961, 2010)),
    c(1961L, 2010L)
  )

  bad_specs <- list(
    NULL,
    character(0),
    "",
    "   ",
    NA_character_,
    c("1961", "1962"),
    "abc",
    "1961:",
    ":1963",
    "1961--1963",
    "2023:1961",
    "2023-1961",
    "1961,",
    ",1961",
    "1961,,1990",
    "2010.5",
    "-2010",
    "999",
    2010.5,
    c(2010, NA),
    Inf
  )
  for (bad in bad_specs) {
    testthat::expect_error(
      whep:::.nbd_parse_years(bad),
      class = "whep_nbd_invalid_years"
    )
  }
})

testthat::test_that(".nbd_carbon_march_plan plans continuous and rolling_30yr spans (#1826)", {
  cont <- whep:::.nbd_carbon_march_plan(1961:1963, spinup_years = 30L)
  testthat::expect_identical(cont$mode, "continuous")
  testthat::expect_identical(cont$target_years, 1961L:1963L)
  testthat::expect_identical(cont$spinup_years, 30L)
  testthat::expect_identical(cont$spinup_start, 1931L)
  testthat::expect_identical(cont$march_years, 1931L:1963L)
  testthat::expect_identical(length(cont$runs), 1L)
  testthat::expect_identical(cont$runs[[1L]]$march_years, 1931L:1963L)
  testthat::expect_identical(cont$runs[[1L]]$target_years, 1961L:1963L)

  single <- whep:::.nbd_carbon_march_plan("2010", spinup_years = 30L)
  testthat::expect_identical(single$spinup_start, 1980L)
  testthat::expect_identical(single$march_years, 1980L:2010L)
  testthat::expect_identical(single$runs[[1L]]$march_years, 1980L:2010L)

  sparse <- whep:::.nbd_carbon_march_plan(
    "1961,1990,2010",
    spinup_years = 30L,
    mode = "continuous"
  )
  testthat::expect_identical(sparse$spinup_start, 1931L)
  testthat::expect_identical(sparse$march_years, 1931L:2010L)
  testthat::expect_identical(sparse$target_years, c(1961L, 1990L, 2010L))

  roll <- whep:::.nbd_carbon_march_plan(
    1961:1963,
    spinup_years = 30L,
    mode = "rolling_30yr"
  )
  testthat::expect_identical(roll$mode, "rolling_30yr")
  testthat::expect_true(is.na(roll$spinup_start))
  testthat::expect_null(roll$march_years)
  testthat::expect_identical(length(roll$runs), 3L)
  testthat::expect_identical(roll$runs[[1L]]$march_years, 1931L:1961L)
  testthat::expect_identical(roll$runs[[2L]]$march_years, 1932L:1962L)
  testthat::expect_identical(roll$runs[[3L]]$march_years, 1933L:1963L)

  testthat::expect_error(
    whep:::.nbd_carbon_march_plan(2010L, mode = "unknown"),
    "mode"
  )
  testthat::expect_error(
    whep:::.nbd_carbon_march_plan(2010L, spinup_years = -1L),
    "spinup_years"
  )
})

testthat::test_that(".nbd_ensure_continuous_carbon builds once, caches per-year parquets, and reuses idempotently (#1826)", {
  root <- withr::local_tempdir()
  carbon_dir <- file.path(root, "carbon_march")
  calls <- list()

  make_cb <- function(yrs) {
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = as.integer(yrs),
      land_use = "cropland",
      son_change_kgn_ha = seq_along(yrs) * 0.5,
      area_ha = 100
    )
  }

  testthat::local_mocked_bindings(
    build_carbon_balance = function(
      resolution = "grid",
      years = NULL,
      method_grazing = "lpjml",
      output_dir = NULL,
      ...
    ) {
      calls[[length(calls) + 1L]] <<- list(
        resolution = resolution,
        years = years,
        method_grazing = method_grazing,
        output_dir = output_dir
      )
      make_cb(years)
    },
    .package = "whep"
  )

  res1 <- whep:::.nbd_ensure_continuous_carbon(
    years = 1961:1963,
    carbon_dir = carbon_dir,
    resolution = "grid",
    spinup_years = 30L
  )
  testthat::expect_identical(length(calls), 1L)
  testthat::expect_identical(calls[[1L]]$years, 1931L:1963L)
  testthat::expect_identical(calls[[1L]]$resolution, "grid")
  testthat::expect_identical(calls[[1L]]$method_grazing, "lpjml")
  testthat::expect_false(res1$reused)

  expected_files <- file.path(
    carbon_dir,
    paste0("year=", 1961:1963, ".parquet")
  )
  testthat::expect_true(all(file.exists(expected_files)))
  testthat::expect_false(file.exists(file.path(
    carbon_dir,
    "year=1931.parquet"
  )))

  slice_1962 <- whep:::.nbd_build_carbon_year(
    1962L,
    mode = "continuous",
    resolution = "grid",
    carbon_dir = carbon_dir
  )
  testthat::expect_identical(unique(slice_1962$year), 1962L)
  testthat::expect_equal(nrow(slice_1962), 1L)
  testthat::expect_equal(slice_1962$son_change_kgn_ha, 32 * 0.5)

  # The carbon_march directory is also directly readable by prebuilt loader.
  via_prebuilt <- whep:::.nbd_read_prebuilt_carbon(carbon_dir, 1963L, "grid")
  testthat::expect_identical(unique(via_prebuilt$year), 1963L)

  # Second run with the same directory reuses cached slices with 0 builds.
  res2 <- whep:::.nbd_ensure_continuous_carbon(
    years = 1961:1963,
    carbon_dir = carbon_dir,
    resolution = "grid",
    spinup_years = 30L
  )
  testthat::expect_identical(length(calls), 1L)
  testthat::expect_true(res2$reused)

  # Different spinup_start into the same cache directory aborts loudly.
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      years = 1965:1967,
      carbon_dir = carbon_dir,
      resolution = "grid",
      spinup_years = 30L
    ),
    class = "whep_nbd_carbon_cache_mismatch"
  )
  testthat::expect_identical(length(calls), 1L)

  # A missing slice (simulated partial crash) triggers a clean rebuild.
  unlink(file.path(carbon_dir, "year=1963.parquet"))
  res3 <- whep:::.nbd_ensure_continuous_carbon(
    years = 1961:1963,
    carbon_dir = carbon_dir,
    resolution = "grid",
    spinup_years = 30L
  )
  testthat::expect_identical(length(calls), 2L)
  testthat::expect_false(res3$reused)
  testthat::expect_true(file.exists(file.path(carbon_dir, "year=1963.parquet")))

  # force = TRUE rebuilds even when cached slices exist.
  res4 <- whep:::.nbd_ensure_continuous_carbon(
    years = 1961:1963,
    carbon_dir = carbon_dir,
    resolution = "grid",
    spinup_years = 30L,
    force = TRUE
  )
  testthat::expect_identical(length(calls), 3L)
  testthat::expect_false(res4$reused)
})

testthat::test_that(".nbd_ensure_continuous_carbon streams block parquet output_dir without holding full span (#1826)", {
  root <- withr::local_tempdir()
  carbon_dir <- file.path(root, "carbon_march_blocks")
  n_calls <- 0L

  testthat::local_mocked_bindings(
    build_carbon_balance = function(
      resolution = "grid",
      years = NULL,
      method_grazing = "lpjml",
      output_dir = NULL,
      ...
    ) {
      n_calls <<- n_calls + 1L
      testthat::expect_true(is.character(output_dir) && nzchar(output_dir))
      dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
      split_yr <- years[years <= 1961L]
      split_yr2 <- years[years > 1961L]
      mk <- function(ys) {
        tibble::tibble(
          lon = 0.25,
          lat = 40.25,
          polity_code = "ESP-1800-2025",
          year = as.integer(ys),
          land_use = "cropland",
          son_change_kgn_ha = as.numeric(ys) - 1900,
          area_ha = 100
        )
      }
      f1 <- file.path(output_dir, "part_001.parquet")
      f2 <- file.path(output_dir, "part_002.parquet")
      arrow::write_parquet(mk(split_yr), f1)
      arrow::write_parquet(mk(split_yr2), f2)
      c(f1, f2)
    },
    .package = "whep"
  )

  res <- whep:::.nbd_ensure_continuous_carbon(
    years = 1961:1963,
    carbon_dir = carbon_dir,
    resolution = "grid",
    spinup_years = 30L
  )
  testthat::expect_identical(n_calls, 1L)
  testthat::expect_false(res$reused)
  s1 <- whep:::.nbd_build_carbon_year(
    1961L,
    mode = "continuous",
    resolution = "grid",
    carbon_dir = carbon_dir
  )
  s3 <- whep:::.nbd_build_carbon_year(
    1963L,
    mode = "continuous",
    resolution = "grid",
    carbon_dir = carbon_dir
  )
  testthat::expect_equal(s1$son_change_kgn_ha, 61)
  testthat::expect_equal(s3$son_change_kgn_ha, 63)
})

testthat::test_that("rolling_30yr calls build_carbon_balance once per target year (#1826)", {
  seen_years <- list()
  testthat::local_mocked_bindings(
    build_carbon_balance = function(
      resolution = "grid",
      years = NULL,
      method_grazing = "lpjml",
      ...
    ) {
      seen_years[[length(seen_years) + 1L]] <<- years
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        year = as.integer(years),
        land_use = "cropland",
        son_change_kgn_ha = 1.25,
        area_ha = 100
      )
    },
    .package = "whep"
  )

  slices <- purrr::map(1961:1963, \(yr) {
    whep:::.nbd_build_carbon_year(
      yr,
      mode = "rolling_30yr",
      resolution = "grid",
      spinup_years = 30L
    )
  })
  testthat::expect_identical(length(seen_years), 3L)
  testthat::expect_identical(seen_years[[1L]], 1931L:1961L)
  testthat::expect_identical(seen_years[[2L]], 1932L:1962L)
  testthat::expect_identical(seen_years[[3L]], 1933L:1963L)
  testthat::expect_identical(
    purrr::map_int(slices, \(s) unique(s$year)),
    1961L:1963L
  )
})

testthat::test_that(".nbd_resolve_carbon_config and .nbd_driver_march_identity guard carbon_mode and spinup_start (#1826)", {
  cfg_cont <- whep:::.nbd_resolve_carbon_config(
    1961:1963,
    carbon_mode_env = "",
    carbon_path_env = "",
    spinup_years = 30L
  )
  testthat::expect_identical(cfg_cont$carbon_source, "built")
  testthat::expect_identical(cfg_cont$carbon_mode, "continuous")
  testthat::expect_identical(cfg_cont$carbon_spinup_start, 1931L)

  cfg_roll <- whep:::.nbd_resolve_carbon_config(
    1961:1963,
    carbon_mode_env = "rolling_30yr",
    carbon_path_env = "",
    spinup_years = 30L
  )
  testthat::expect_identical(cfg_roll$carbon_source, "built")
  testthat::expect_identical(cfg_roll$carbon_mode, "rolling_30yr")
  testthat::expect_true(is.na(cfg_roll$carbon_spinup_start))

  cfg_pre <- whep:::.nbd_resolve_carbon_config(
    1961:1963,
    carbon_mode_env = "",
    carbon_path_env = "/tmp/carbon.parquet",
    spinup_years = 30L
  )
  testthat::expect_identical(cfg_pre$carbon_source, "prebuilt")
  testthat::expect_identical(cfg_pre$carbon_mode, "prebuilt")
  testthat::expect_true(is.na(cfg_pre$carbon_spinup_start))

  testthat::expect_error(
    whep:::.nbd_resolve_carbon_config(
      1961:1963,
      carbon_mode_env = "rolling_30yr",
      carbon_path_env = "/tmp/carbon.parquet"
    ),
    "WHEP_NBD_CARBON_BALANCE_PATH"
  )
  testthat::expect_error(
    whep:::.nbd_resolve_carbon_config(
      1961:1963,
      carbon_mode_env = "prebuilt",
      carbon_path_env = ""
    ),
    "WHEP_NBD_CARBON_BALANCE_PATH"
  )

  whep_state <- list(
    sha = strrep("a", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  base_cfg <- list(
    resolution = "grid",
    loss_methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "yield_split"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE
  )

  id_cont_1931 <- whep:::.nbd_driver_march_identity(
    utils::modifyList(
      base_cfg,
      list(carbon_mode = "continuous", carbon_spinup_start = 1931L)
    ),
    whep_state = whep_state
  )
  id_cont_1950 <- whep:::.nbd_driver_march_identity(
    utils::modifyList(
      base_cfg,
      list(carbon_mode = "continuous", carbon_spinup_start = 1950L)
    ),
    whep_state = whep_state
  )
  id_roll <- whep:::.nbd_driver_march_identity(
    utils::modifyList(base_cfg, list(carbon_mode = "rolling_30yr")),
    whep_state = whep_state
  )
  id_pre <- whep:::.nbd_driver_march_identity(
    utils::modifyList(base_cfg, list(carbon_mode = "prebuilt")),
    whep_state = whep_state
  )

  testthat::expect_identical(id_cont_1931$options$carbon_mode, "continuous")
  testthat::expect_identical(id_cont_1931$options$carbon_spinup_start, 1931L)
  testthat::expect_identical(id_roll$options$carbon_mode, "rolling_30yr")
  testthat::expect_true(is.na(id_roll$options$carbon_spinup_start))
  testthat::expect_identical(id_pre$options$carbon_mode, "prebuilt")
  testthat::expect_identical(id_pre$options$carbon_source, "prebuilt")

  # Manifest refuses mixing continuous(1931) with rolling_30yr, continuous(1950),
  # or prebuilt.
  march_root <- withr::local_tempdir()
  bal <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 1961L,
    n_input_std_t = 10
  )
  rep <- whep:::.nbd_stage_row("carbon_balance", "ok", 1, 1L, NA_character_)
  whep:::.nbd_write_march_year(march_root, 1961L, bal, rep, id_cont_1931)

  testthat::expect_true(
    whep:::.nbd_march_has_year(march_root, 1961L, id_cont_1931)
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(march_root, 1962L, id_cont_1950),
    class = "whep_nbd_march_incompatible"
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(march_root, 1962L, id_roll),
    class = "whep_nbd_march_incompatible"
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(march_root, 1962L, id_pre),
    class = "whep_nbd_march_incompatible"
  )

  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(
        base_cfg,
        list(carbon_source = "prebuilt", carbon_mode = "continuous")
      ),
      whep_state = whep_state
    ),
    "conflicts"
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(base_cfg, list(carbon_mode = "cached")),
      whep_state = whep_state
    ),
    "carbon_mode"
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(base_cfg, list(carbon_spinup_start = "bad")),
      whep_state = whep_state
    ),
    "carbon_spinup_start"
  )

  # Cache mismatch is a fatal input-contract error even for carbon_balance.
  testthat::expect_true(
    "whep_nbd_carbon_cache_mismatch" %in% whep:::.nbd_fatal_error_classes()
  )
})

testthat::test_that(".nbd_out_path_for_year resolves single-year and multi-year output paths (#1826)", {
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year("", 2010L, multi_year = FALSE),
    ""
  )
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year("/tmp/out.rds", 2010L, multi_year = FALSE),
    "/tmp/out.rds"
  )
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year("/tmp/out.rds", 1961L, multi_year = TRUE),
    "/tmp/out_1961.rds"
  )
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year(
      "/tmp/nbd_{year}.rds",
      1961L,
      multi_year = TRUE
    ),
    "/tmp/nbd_1961.rds"
  )
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year("/tmp/out_dir", 1961L, multi_year = TRUE),
    file.path("/tmp/out_dir", "nitrogen_balance_1961.rds")
  )
})

testthat::test_that(".nbd_build_carbon_year handles prebuilt dispatch and missing target years (#1826)", {
  root <- withr::local_tempdir()
  pq <- file.path(root, "prebuilt.parquet")
  tbl <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~land_use,  ~son_change_kgn_ha, ~area_ha,
    0.25, 40.25, "ESP-1800-2025", 1961L, "cropland", 1.1,                100,
    0.25, 40.25, "ESP-1800-2025", 1962L, "cropland", 2.2,                100
  )
  arrow::write_parquet(tbl, pq)

  pre <- whep:::.nbd_build_carbon_year(
    1962L,
    mode = "prebuilt",
    resolution = "grid",
    carbon_path = pq
  )
  testthat::expect_identical(unique(pre$year), 1962L)
  testthat::expect_equal(pre$son_change_kgn_ha, 2.2)

  testthat::expect_error(
    whep:::.nbd_build_carbon_year(
      1962L,
      mode = "continuous",
      carbon_dir = NULL
    ),
    "carbon_dir"
  )

  # Missing target year in build_carbon_balance() aborts loudly.
  testthat::local_mocked_bindings(
    build_carbon_balance = function(resolution, years, method_grazing, ...) {
      dplyr::filter(tbl, .data$year == 1961L)
    },
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      1961:1962,
      carbon_dir = file.path(root, "missing_yr"),
      resolution = "grid",
      spinup_years = 30L
    ),
    class = "whep_nbd_carbon_missing_year"
  )
})

testthat::test_that(".nbd_primary_prod and .nbd_cbs_with_regime_prod filter sparse multi-year spans (#1826)", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    1961L, "ESP-1800-2025", 15L,             "tonnes", 100,
    1975L, "ESP-1800-2025", 15L,             "tonnes", 200,
    1990L, "ESP-1800-2025", 15L,             "tonnes", 300
  )
  cbs <- tibble::tribble(
    ~year, ~item_cbs_code, ~production,
    1961L, 2511L,          100,
    1975L, 2511L,          200,
    1990L, 2511L,          300
  )
  testthat::local_mocked_bindings(
    get_primary_production = function(years = NULL, ...) prod,
    get_wide_cbs = function(years = NULL, ...) cbs,
    .cached_cbs_primary_prod = function() prod,
    .package = "whep"
  )

  pp_sparse <- whep:::.nbd_primary_prod(c(1961L, 1990L))
  testthat::expect_identical(sort(unique(pp_sparse$year)), c(1961L, 1990L))

  cbs_sparse <- whep:::.nbd_cbs_with_regime_prod(
    c(1961L, 1990L),
    include_regime = TRUE
  )
  testthat::expect_identical(sort(unique(cbs_sparse$cbs$year)), c(1961L, 1990L))
  testthat::expect_equal(nrow(cbs_sparse$regime_production), 3L)
})
