testthat::test_that("no stage failure is silently tolerated (#1289, #1860)", {
  tolerated <- whep:::.nbd_tolerated_stages()
  testthat::expect_identical(tolerated, character())
  testthat::expect_false("carbon_balance" %in% tolerated)
  testthat::expect_false("livestock_intake" %in% tolerated)
})

testthat::test_that("failed carbon_balance and livestock_intake both block", {
  report <- tibble::tribble(
    ~input, ~status,
    "cell_polity", "ok",
    "carbon_balance", "FAIL",
    "livestock_intake", "FAIL"
  )
  blockers <- whep:::.nbd_blocking_failures(report)
  testthat::expect_equal(
    blockers$input,
    c("carbon_balance", "livestock_intake")
  )
})

testthat::test_that("a failed carbon_balance alone blocks the run (#1860)", {
  report <- tibble::tribble(
    ~input, ~status,
    "cell_polity", "ok",
    "carbon_balance", "FAIL",
    "livestock_intake", "ok"
  )
  blockers <- whep:::.nbd_blocking_failures(report)
  testthat::expect_equal(blockers$input, "carbon_balance")
  testthat::expect_equal(nrow(whep:::.nbd_carried_gaps(report)), 0L)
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

testthat::test_that("failed carbon_balance and livestock_intake are blockers, not gaps (#1860)", {
  report <- tibble::tribble(
    ~input, ~status,
    "carbon_balance", "FAIL",
    "livestock_intake", "FAIL"
  )
  testthat::expect_equal(nrow(whep:::.nbd_carried_gaps(report)), 0L)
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
  layer_pol <- suppressMessages(suppressWarnings(
    whep:::.sci_engine_crops(2010L, supp_pol, inputs)
  ))
  expected_pol <- suppressMessages(suppressWarnings(whep:::.crop_allocation(
    2010L,
    supp_pol,
    list(engine_inputs = inputs, fodder_patterns = fodder)
  )))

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

testthat::test_that("carbon_balance failures block by default and fatal classes override tolerated (#1812, #1860)", {
  report <- tibble::tribble(
    ~input,           ~status, ~error_class,
    "cell_polity",    "ok",    NA_character_,
    "carbon_balance", "FAIL",  "whep_polity_key|rlang_error|error|condition"
  )
  blockers <- whep:::.nbd_blocking_failures(report)
  gaps <- whep:::.nbd_carried_gaps(report)
  testthat::expect_equal(blockers$input, "carbon_balance")
  testthat::expect_equal(nrow(gaps), 0L)

  # Any generic failure in carbon_balance now blocks by default (#1860).
  generic <- tibble::tribble(
    ~input,           ~status, ~error_class,
    "cell_polity",    "ok",    NA_character_,
    "carbon_balance", "FAIL",  "rlang_error|error|condition"
  )
  testthat::expect_equal(
    whep:::.nbd_blocking_failures(generic)$input,
    "carbon_balance"
  )
  testthat::expect_equal(nrow(whep:::.nbd_carried_gaps(generic)), 0L)

  # Explicit WHEP_NBD_SKIP_HEAVY skip still does not block and is reported.
  skipped <- tibble::tribble(
    ~input,           ~status, ~error_class,
    "cell_polity",    "ok",    NA_character_,
    "carbon_balance", "skip",  NA_character_
  )
  testthat::expect_equal(nrow(whep:::.nbd_blocking_failures(skipped)), 0L)
  testthat::expect_equal(
    whep:::.nbd_carried_gaps(skipped)$input,
    "carbon_balance"
  )

  # Fatal input-contract classes block even under an explicit tolerated override.
  for (cls in c(
    "whep_polity_input_irrigation",
    "whep_luh2_horizon",
    "whep_nbd_prebuilt_carbon"
  )) {
    bad <- tibble::tribble(
      ~input,           ~status, ~error_class,
      "cell_polity",    "ok",    NA_character_,
      "carbon_balance", "FAIL",  paste0(cls, "|rlang_error|error|condition")
    )
    testthat::expect_equal(
      whep:::.nbd_blocking_failures(bad, tolerated = "carbon_balance")$input,
      "carbon_balance"
    )
    testthat::expect_equal(
      nrow(whep:::.nbd_carried_gaps(bad, tolerated = "carbon_balance")),
      0L
    )
  }
})

testthat::test_that(".nbd_driver_march_identity records carbon_source (#1826)", {
  whep_state <- list(
    sha = strrep("a", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  dir <- withr::local_tempdir()
  pq <- file.path(dir, "prebuilt.parquet")
  arrow::write_parquet(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = 2010L,
      land_use = "cropland",
      son_change_kgn_ha = 1.5,
      area_ha = 100
    ),
    pq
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
  testthat::expect_true(is.na(id_default$options$carbon_prebuilt_sha256))

  id_prebuilt <- whep:::.nbd_driver_march_identity(
    utils::modifyList(
      config,
      list(carbon_source = "prebuilt", carbon_path = pq)
    ),
    whep_state = whep_state
  )
  testthat::expect_identical(id_prebuilt$options$carbon_source, "prebuilt")
  testthat::expect_identical(
    id_prebuilt$options$carbon_prebuilt_sha256,
    unname(tools::sha256sum(pq))
  )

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

  pp_state <- new.env(parent = emptyenv())
  pp_state$calls <- 0L
  testthat::local_mocked_bindings(
    get_wide_cbs = function(years = NULL, ...) {
      testthat::expect_identical(years, 2010L)
      cbs_tbl
    },
    .cached_cbs_primary_prod = function() prod,
    get_primary_production = function(years = NULL, ...) {
      pp_state$calls <- pp_state$calls + 1L
      dplyr::filter(prod, .data$year %in% years)
    },
    .package = "whep"
  )

  bundle <- whep:::.nbd_cbs_with_regime_prod(2010L, include_regime = TRUE)
  testthat::expect_identical(pp_state$calls, 0L)
  testthat::expect_identical(bundle$cbs, cbs_tbl)
  testthat::expect_null(attr(bundle$regime_production, ".cb_extracts"))
  testthat::expect_true(all(bundle$regime_production$year %in% 1961:2023))
  testthat::expect_setequal(bundle$regime_production$unit, c("tonnes", "ha"))
  testthat::expect_false("extra_col" %in% names(bundle$regime_production))

  no_reg <- whep:::.nbd_cbs_with_regime_prod(2010L, include_regime = FALSE)
  testthat::expect_identical(no_reg$cbs, cbs_tbl)
  testthat::expect_null(no_reg$regime_production)

  standalone <- whep:::.nbd_regime_prod()
  testthat::expect_identical(pp_state$calls, 1L)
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
  call_log <- new.env(parent = emptyenv())
  call_log$calls <- list()
  tree <- list(
    sha = strrep("a", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )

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
      call_log$calls[[length(call_log$calls) + 1L]] <- list(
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
    spinup_years = 30L,
    whep_state = tree
  )
  testthat::expect_identical(length(call_log$calls), 1L)
  testthat::expect_identical(call_log$calls[[1L]]$years, 1931L:1963L)
  testthat::expect_identical(call_log$calls[[1L]]$resolution, "grid")
  testthat::expect_identical(call_log$calls[[1L]]$method_grazing, "lpjml")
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
    spinup_years = 30L,
    whep_state = tree
  )
  testthat::expect_identical(length(call_log$calls), 1L)
  testthat::expect_true(res2$reused)

  # Different spinup_start into the same cache directory aborts loudly.
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      years = 1965:1967,
      carbon_dir = carbon_dir,
      resolution = "grid",
      spinup_years = 30L,
      whep_state = tree
    ),
    class = "whep_nbd_carbon_cache_mismatch"
  )
  testthat::expect_identical(length(call_log$calls), 1L)

  # A missing slice (simulated partial crash) triggers a clean rebuild.
  unlink(file.path(carbon_dir, "year=1963.parquet"))
  res3 <- whep:::.nbd_ensure_continuous_carbon(
    years = 1961:1963,
    carbon_dir = carbon_dir,
    resolution = "grid",
    spinup_years = 30L,
    whep_state = tree
  )
  testthat::expect_identical(length(call_log$calls), 2L)
  testthat::expect_false(res3$reused)
  testthat::expect_true(file.exists(file.path(carbon_dir, "year=1963.parquet")))

  # force = TRUE rebuilds even when cached slices exist.
  res4 <- whep:::.nbd_ensure_continuous_carbon(
    years = 1961:1963,
    carbon_dir = carbon_dir,
    resolution = "grid",
    spinup_years = 30L,
    force = TRUE,
    whep_state = tree
  )
  testthat::expect_identical(length(call_log$calls), 3L)
  testthat::expect_false(res4$reused)
})

testthat::test_that(".nbd_ensure_continuous_carbon streams block parquet output_dir without holding full span (#1826)", {
  root <- withr::local_tempdir()
  carbon_dir <- file.path(root, "carbon_march_blocks")
  block_state <- new.env(parent = emptyenv())
  block_state$n_calls <- 0L
  tree <- list(
    sha = strrep("a", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )

  testthat::local_mocked_bindings(
    build_carbon_balance = function(
      resolution = "grid",
      years = NULL,
      method_grazing = "lpjml",
      output_dir = NULL,
      ...
    ) {
      block_state$n_calls <- block_state$n_calls + 1L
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
    spinup_years = 30L,
    whep_state = tree
  )
  testthat::expect_identical(block_state$n_calls, 1L)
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
  roll_state <- new.env(parent = emptyenv())
  roll_state$seen_years <- list()
  testthat::local_mocked_bindings(
    build_carbon_balance = function(
      resolution = "grid",
      years = NULL,
      method_grazing = "lpjml",
      ...
    ) {
      n <- length(roll_state$seen_years) + 1L
      roll_state$seen_years[[n]] <- years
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
  testthat::expect_identical(length(roll_state$seen_years), 3L)
  testthat::expect_identical(roll_state$seen_years[[1L]], 1931L:1961L)
  testthat::expect_identical(roll_state$seen_years[[2L]], 1932L:1962L)
  testthat::expect_identical(roll_state$seen_years[[3L]], 1933L:1963L)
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
  pre_dir <- withr::local_tempdir()
  pre_pq <- file.path(pre_dir, "prebuilt.parquet")
  arrow::write_parquet(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = 1961L,
      land_use = "cropland",
      son_change_kgn_ha = 1.5,
      area_ha = 100
    ),
    pre_pq
  )
  id_pre <- whep:::.nbd_driver_march_identity(
    utils::modifyList(
      base_cfg,
      list(carbon_mode = "prebuilt", carbon_path = pre_pq)
    ),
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
  tree <- list(
    sha = strrep("a", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      1961:1962,
      carbon_dir = file.path(root, "missing_yr"),
      resolution = "grid",
      spinup_years = 30L,
      whep_state = tree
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

testthat::test_that("prebuilt carbon file changes invalidate .nbd_march_has_year (#1863)", {
  root <- withr::local_tempdir()
  cb_dir <- withr::local_tempdir()
  tree <- list(sha = "2330f098", clean = TRUE, diff_sha256 = NULL)
  base_cfg <- list(
    resolution = "grid",
    loss_methods = list(
      regime = "none",
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE,
    carbon_source = "prebuilt"
  )

  # Omitting carbon_path and carbon_prebuilt_sha256 aborts loudly.
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(base_cfg, whep_state = tree),
    class = "whep_nbd_prebuilt_carbon"
  )

  mk_tbl <- function(son) {
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = 2010L,
      land_use = "cropland",
      son_change_kgn_ha = son,
      area_ha = 100
    )
  }
  pq1 <- file.path(cb_dir, "cb_v1.parquet")
  pq2 <- file.path(cb_dir, "cb_v2.parquet")
  arrow::write_parquet(mk_tbl(2.0), pq1)
  arrow::write_parquet(mk_tbl(4.0), pq2)

  id1 <- whep:::.nbd_driver_march_identity(
    utils::modifyList(base_cfg, list(carbon_path = pq1)),
    whep_state = tree
  )
  id2 <- whep:::.nbd_driver_march_identity(
    utils::modifyList(base_cfg, list(carbon_path = pq2)),
    whep_state = tree
  )
  testthat::expect_identical(
    id1$options$carbon_prebuilt_sha256,
    unname(tools::sha256sum(pq1))
  )
  testthat::expect_false(identical(
    id1$options$carbon_prebuilt_sha256,
    id2$options$carbon_prebuilt_sha256
  ))

  bal <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    n_input_std_t = 10
  )
  rep <- whep:::.nbd_stage_row(
    "carbon_balance",
    "ok",
    1,
    1L,
    whep:::.nbd_prebuilt_carbon_detail(pq1, 2010L)
  )
  whep:::.nbd_write_march_year(root, 2010L, bal, rep, id1)

  testthat::expect_true(whep:::.nbd_march_has_year(root, 2010L, id1))
  testthat::expect_true(
    whep:::.nbd_driver_march_has_year(root, 2010L, id1, carbon_path = pq1)
  )

  # Pointing to another prebuilt file with the same commit/options refuses reuse.
  testthat::expect_error(
    whep:::.nbd_march_has_year(root, 2010L, id2),
    class = "whep_nbd_march_incompatible"
  )

  # Rebuilding the same file path in place also refuses reuse.
  arrow::write_parquet(mk_tbl(6.0), pq1)
  id1_rebuilt <- whep:::.nbd_driver_march_identity(
    utils::modifyList(base_cfg, list(carbon_path = pq1)),
    whep_state = tree
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(root, 2010L, id1_rebuilt),
    class = "whep_nbd_march_incompatible"
  )

  # Flat block parquet directory hashes all files and invalidates on edits.
  flat_dir <- file.path(cb_dir, "flat_blocks")
  dir.create(flat_dir)
  arrow::write_parquet(mk_tbl(2.0), file.path(flat_dir, "part_001.parquet"))
  arrow::write_parquet(mk_tbl(3.0), file.path(flat_dir, "part_002.parquet"))
  flat_root <- withr::local_tempdir()
  id_flat1 <- whep:::.nbd_driver_march_identity(
    utils::modifyList(base_cfg, list(carbon_path = flat_dir)),
    whep_state = tree
  )
  testthat::expect_match(
    id_flat1$options$carbon_prebuilt_sha256,
    "^[0-9a-f]{64}$"
  )
  whep:::.nbd_write_march_year(flat_root, 2010L, bal, rep, id_flat1)
  testthat::expect_true(whep:::.nbd_march_has_year(flat_root, 2010L, id_flat1))

  arrow::write_parquet(mk_tbl(9.0), file.path(flat_dir, "part_002.parquet"))
  id_flat2 <- whep:::.nbd_driver_march_identity(
    utils::modifyList(base_cfg, list(carbon_path = flat_dir)),
    whep_state = tree
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(flat_root, 2010L, id_flat2),
    class = "whep_nbd_march_incompatible"
  )
})

testthat::test_that("per-year prebuilt carbon directory allows adding years and invalidates changed years (#1863)", {
  root <- withr::local_tempdir()
  cb_dir <- withr::local_tempdir()
  cb_dir2 <- withr::local_tempdir()
  tree <- list(
    sha = strrep("b", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  cfg <- list(
    resolution = "grid",
    loss_methods = list(
      regime = "yield_split",
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE,
    carbon_source = "prebuilt",
    carbon_path = cb_dir
  )

  mk_yr <- function(yr, son) {
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = as.integer(yr),
      land_use = "cropland",
      son_change_kgn_ha = son,
      area_ha = 100
    )
  }
  mk_bal <- function(yr) {
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = as.integer(yr),
      n_input_std_t = 10
    )
  }

  arrow::write_parquet(
    mk_yr(2010L, 2.0),
    file.path(cb_dir, "year=2010.parquet")
  )
  id <- whep:::.nbd_driver_march_identity(cfg, whep_state = tree)
  testthat::expect_identical(id$options$carbon_prebuilt_sha256, "per_year")

  rep_2010 <- whep:::.nbd_stage_row(
    "carbon_balance",
    "ok",
    1,
    1L,
    whep:::.nbd_prebuilt_carbon_detail(cb_dir, 2010L)
  )
  whep:::.nbd_write_march_year(root, 2010L, mk_bal(2010L), rep_2010, id)

  testthat::expect_true(
    whep:::.nbd_driver_march_has_year(root, 2010L, id, carbon_path = cb_dir)
  )

  # Adding year=2011.parquet to the same directory keeps 2010 reusable and lets
  # 2011 be written to the same balance root.
  arrow::write_parquet(
    mk_yr(2011L, 3.0),
    file.path(cb_dir, "year=2011.parquet")
  )
  id_after_add <- whep:::.nbd_driver_march_identity(cfg, whep_state = tree)
  testthat::expect_identical(id_after_add, id)
  testthat::expect_true(
    whep:::.nbd_driver_march_has_year(
      root,
      2010L,
      id_after_add,
      carbon_path = cb_dir
    )
  )
  testthat::expect_false(
    whep:::.nbd_driver_march_has_year(
      root,
      2011L,
      id_after_add,
      carbon_path = cb_dir
    )
  )
  rep_2011 <- whep:::.nbd_stage_row(
    "carbon_balance",
    "ok",
    1,
    1L,
    whep:::.nbd_prebuilt_carbon_detail(cb_dir, 2011L)
  )
  whep:::.nbd_write_march_year(
    root,
    2011L,
    mk_bal(2011L),
    rep_2011,
    id_after_add
  )
  testthat::expect_true(
    whep:::.nbd_driver_march_has_year(
      root,
      2011L,
      id_after_add,
      carbon_path = cb_dir
    )
  )

  # Changing year=2010.parquet invalidates reuse loudly.
  arrow::write_parquet(
    mk_yr(2010L, 4.0),
    file.path(cb_dir, "year=2010.parquet")
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_has_year(root, 2010L, id, carbon_path = cb_dir),
    class = "whep_nbd_march_incompatible"
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_has_year(root, 2011L, id, carbon_path = cb_dir),
    class = "whep_nbd_march_incompatible"
  )

  # Pointing to another directory with different year=2010.parquet refuses reuse.
  arrow::write_parquet(
    mk_yr(2010L, 9.0),
    file.path(cb_dir2, "year=2010.parquet")
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_has_year(root, 2010L, id, carbon_path = cb_dir2),
    class = "whep_nbd_march_incompatible"
  )

  # Hive-partitioned directory supports the same per-year add + invalidate cycle.
  hive_dir <- withr::local_tempdir()
  hive_root <- withr::local_tempdir()
  dir.create(file.path(hive_dir, "year=2010"), recursive = TRUE)
  arrow::write_parquet(
    dplyr::select(mk_yr(2010L, 1.5), -"year"),
    file.path(hive_dir, "year=2010", "part.parquet")
  )
  id_hive <- whep:::.nbd_driver_march_identity(
    utils::modifyList(cfg, list(carbon_path = hive_dir)),
    whep_state = tree
  )
  testthat::expect_identical(id_hive$options$carbon_prebuilt_sha256, "per_year")
  rep_h10 <- whep:::.nbd_stage_row(
    "carbon_balance",
    "ok",
    1,
    1L,
    whep:::.nbd_prebuilt_carbon_detail(hive_dir, 2010L)
  )
  whep:::.nbd_write_march_year(
    hive_root,
    2010L,
    mk_bal(2010L),
    rep_h10,
    id_hive
  )
  dir.create(file.path(hive_dir, "year=2011"), recursive = TRUE)
  arrow::write_parquet(
    dplyr::select(mk_yr(2011L, 2.5), -"year"),
    file.path(hive_dir, "year=2011", "part.parquet")
  )
  testthat::expect_true(
    whep:::.nbd_driver_march_has_year(
      hive_root,
      2010L,
      id_hive,
      carbon_path = hive_dir
    )
  )
  testthat::expect_false(
    whep:::.nbd_driver_march_has_year(
      hive_root,
      2011L,
      id_hive,
      carbon_path = hive_dir
    )
  )
  arrow::write_parquet(
    dplyr::select(mk_yr(2010L, 7.5), -"year"),
    file.path(hive_dir, "year=2010", "part.parquet")
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_has_year(
      hive_root,
      2010L,
      id_hive,
      carbon_path = hive_dir
    ),
    class = "whep_nbd_march_incompatible"
  )
})

testthat::test_that("carbon_march slices record git state, refuse commit/tree mismatch, and never reuse without metadata (#1863)", {
  tree_a <- list(
    sha = strrep("a", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  tree_b <- list(
    sha = strrep("b", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  tree_dirty1 <- list(
    sha = strrep("a", 40L),
    clean = FALSE,
    diff_sha256 = strrep("1", 64L)
  )
  tree_dirty2 <- list(
    sha = strrep("a", 40L),
    clean = FALSE,
    diff_sha256 = strrep("2", 64L)
  )

  mk_soil <- function(build, yrs) {
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = as.integer(yrs),
      land_use = "cropland",
      son_change_kgn_ha = as.numeric(build),
      area_ha = 100
    )
  }

  # Legacy 4-field metadata (repro from #1863) aborts with mismatch.
  legacy_dir <- withr::local_tempdir()
  arrow::write_parquet(
    mk_soil(1, 2010L),
    file.path(legacy_dir, "year=2010.parquet")
  )
  arrow::write_parquet(
    mk_soil(1, 2011L),
    file.path(legacy_dir, "year=2011.parquet")
  )
  whep:::.nbd_write_carbon_meta(
    legacy_dir,
    list(
      mode = "continuous",
      resolution = "grid",
      spinup_start = 1980L,
      method_grazing = "lpjml"
    )
  )
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      2010:2011,
      legacy_dir,
      whep_state = tree_a
    ),
    class = "whep_nbd_carbon_cache_mismatch"
  )

  # Build under tree_a, verify metadata fields + parquet build_id.
  dir <- withr::local_tempdir()
  cb_state <- new.env(parent = emptyenv())
  cb_state$calls <- 0L
  testthat::local_mocked_bindings(
    build_carbon_balance = function(years, ...) {
      cb_state$calls <- cb_state$calls + 1L
      mk_soil(cb_state$calls, years)
    },
    .package = "whep"
  )
  r1 <- whep:::.nbd_ensure_continuous_carbon(
    2010:2011,
    dir,
    whep_state = tree_a
  )
  testthat::expect_false(r1$reused)
  meta <- jsonlite::read_json(
    file.path(dir, "carbon_march_meta.json"),
    simplifyVector = FALSE
  )
  testthat::expect_identical(meta$whep_commit, tree_a$sha)
  testthat::expect_true(meta$whep_tree_clean)
  testthat::expect_null(meta$whep_diff_sha256)
  testthat::expect_identical(as.integer(unlist(meta$years)), 2010L:2011L)
  testthat::expect_match(meta$build_id, "^[0-9a-f]{64}$")
  testthat::expect_identical(
    whep:::.nbd_carbon_slice_build_id(file.path(dir, "year=2010.parquet")),
    meta$build_id
  )

  # Different commit or dirty tree state aborts loudly.
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(2010:2011, dir, whep_state = tree_b),
    class = "whep_nbd_carbon_cache_mismatch"
  )
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      2010:2011,
      dir,
      whep_state = tree_dirty1
    ),
    class = "whep_nbd_carbon_cache_mismatch"
  )

  # Missing carbon_march_meta.json must NEVER reuse orphan slices.
  unlink(file.path(dir, "carbon_march_meta.json"))
  r2 <- whep:::.nbd_ensure_continuous_carbon(
    2010:2011,
    dir,
    whep_state = tree_a
  )
  testthat::expect_false(r2$reused)
  testthat::expect_identical(cb_state$calls, 2L)
  testthat::expect_equal(
    whep:::.nbd_read_carbon_slice(dir, 2010L)$son_change_kgn_ha,
    2
  )

  # Tampering with a slice file on disk prevents reuse and triggers rebuild.
  arrow::write_parquet(mk_soil(99, 2011L), file.path(dir, "year=2011.parquet"))
  r3 <- whep:::.nbd_ensure_continuous_carbon(
    2010:2011,
    dir,
    whep_state = tree_a
  )
  testthat::expect_false(r3$reused)
  testthat::expect_identical(cb_state$calls, 3L)
  testthat::expect_equal(
    whep:::.nbd_read_carbon_slice(dir, 2011L)$son_change_kgn_ha,
    3
  )

  # Dirty tree diff changes also abort loudly.
  dirty_dir <- withr::local_tempdir()
  whep:::.nbd_ensure_continuous_carbon(
    2010:2011,
    dirty_dir,
    whep_state = tree_dirty1
  )
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      2010:2011,
      dirty_dir,
      whep_state = tree_dirty2
    ),
    class = "whep_nbd_carbon_cache_mismatch"
  )
})

testthat::test_that("forced carbon_march rebuilds cannot mix slices after mid-write crash or shorter span (#1863)", {
  tree <- list(
    sha = strrep("c", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  soil <- function(build, yrs) {
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = as.integer(yrs),
      land_use = "cropland",
      son_change_kgn_ha = as.numeric(build),
      area_ha = 100
    )
  }
  march <- function(dir, yrs, build, has = yrs, force = FALSE) {
    testthat::with_mocked_bindings(
      whep:::.nbd_ensure_continuous_carbon(
        yrs,
        dir,
        force = force,
        whep_state = tree
      ),
      build_carbon_balance = function(...) soil(build, has),
      .package = "whep"
    )
  }
  builds <- function(dir, yrs) {
    vapply(
      yrs,
      \(y) whep:::.nbd_read_carbon_slice(dir, y)$son_change_kgn_ha[[1L]],
      numeric(1L)
    )
  }

  # Repro 1: forced rebuild crashes mid-write (year 1963 missing).
  dir1 <- withr::local_tempdir()
  invisible(march(dir1, 1961:1963, build = 1))
  testthat::expect_equal(builds(dir1, 1961:1963), c(1, 1, 1))
  testthat::expect_error(
    march(dir1, 1961:1963, build = 2, has = 1961:1962, force = TRUE),
    class = "whep_nbd_carbon_missing_year"
  )
  testthat::expect_false(file.exists(file.path(dir1, "carbon_march_meta.json")))
  again1 <- march(dir1, 1961:1963, build = 3)
  testthat::expect_false(again1$reused)
  testthat::expect_equal(builds(dir1, 1961:1963), c(3, 3, 3))

  # Repro 2: shorter forced rebuild (1961:1962 after 1961:1963), no error.
  dir2 <- withr::local_tempdir()
  invisible(march(dir2, 1961:1963, build = 1))
  b1_1963 <- file.path(withr::local_tempdir(), "year=1963.parquet")
  file.copy(file.path(dir2, "year=1963.parquet"), b1_1963)
  res_short <- march(dir2, 1961:1962, build = 2, force = TRUE)
  testthat::expect_false(res_short$reused)
  testthat::expect_false(file.exists(file.path(dir2, "year=1963.parquet")))
  again2 <- march(dir2, 1961:1963, build = 3)
  testthat::expect_false(again2$reused)
  testthat::expect_equal(builds(dir2, 1961:1963), c(3, 3, 3))

  # Even if an old build-1 slice is manually placed back after a shorter build,
  # years + build_id verification still refuses reuse.
  invisible(march(dir2, 1961:1962, build = 4, force = TRUE))
  file.copy(b1_1963, file.path(dir2, "year=1963.parquet"))
  again2b <- march(dir2, 1961:1963, build = 5)
  testthat::expect_false(again2b$reused)
  testthat::expect_equal(builds(dir2, 1961:1963), c(5, 5, 5))

  # Non-forced subset (1961:1962) of a consistent build (1961:1963) still reuses.
  sub_ok <- march(dir2, 1961:1962, build = 6, force = FALSE)
  testthat::expect_true(sub_ok$reused)
  testthat::expect_equal(builds(dir2, 1961:1962), c(5, 5))

  # Forced rebuild crashing inside build_carbon_balance invalidates old meta.
  testthat::expect_error(
    testthat::with_mocked_bindings(
      whep:::.nbd_ensure_continuous_carbon(
        1961:1963,
        dir2,
        force = TRUE,
        whep_state = tree
      ),
      build_carbon_balance = function(...) cli::cli_abort("soil crash"),
      .package = "whep"
    ),
    "soil crash"
  )
  testthat::expect_false(file.exists(file.path(dir2, "carbon_march_meta.json")))
  recovered <- march(dir2, 1961:1963, build = 7)
  testthat::expect_false(recovered$reused)
  testthat::expect_equal(builds(dir2, 1961:1963), c(7, 7, 7))
})

testthat::test_that(".nbd_check_series_carbon aborts before year 1 on any carbon_balance failure and allows skip (#1860)", {
  # Exact repro from #1860: irrigation and LUH2 horizon failures block.
  for (cls in c(
    "whep_polity_input_irrigation|rlang_error|error|condition",
    "whep_luh2_horizon|rlang_error|error|condition",
    "rlang_error|error|condition"
  )) {
    rep <- whep:::.nbd_stage_row(
      "carbon_balance",
      "FAIL",
      1,
      NA_integer_,
      "soil carbon failed",
      NULL,
      NULL
    )
    rep$error_class <- cls
    testthat::expect_identical(nrow(whep:::.nbd_blocking_failures(rep)), 1L)
    testthat::expect_identical(nrow(whep:::.nbd_carried_gaps(rep)), 0L)
  }

  testthat::expect_true(
    "whep_polity_input_irrigation" %in% whep:::.nbd_fatal_error_classes()
  )
  testthat::expect_true(
    "whep_luh2_horizon" %in% whep:::.nbd_fatal_error_classes()
  )

  # Series guard aborts before year 1 and preserves domain error classes.
  fail_irr <- list(
    label = "carbon_balance",
    status = "FAIL",
    detail = "Positive irrigation targets require supplied physical irrigation",
    error_class = "whep_polity_input_irrigation|rlang_error|error|condition"
  )
  testthat::expect_error(
    whep:::.nbd_check_series_carbon(fail_irr),
    class = "whep_nbd_carbon_failed"
  )
  testthat::expect_error(
    whep:::.nbd_check_series_carbon(fail_irr),
    class = "whep_polity_input_irrigation"
  )

  fail_luh2 <- list(
    label = "carbon_balance",
    status = "FAIL",
    detail = "LUH2 ends at 2022",
    error_class = "whep_luh2_horizon|rlang_error|error|condition"
  )
  testthat::expect_error(
    whep:::.nbd_check_series_carbon(fail_luh2),
    class = "whep_luh2_horizon"
  )

  fail_generic <- list(
    label = "carbon_balance",
    status = "FAIL",
    detail = "unexpected error",
    error_class = "simpleError|error|condition"
  )
  testthat::expect_error(
    whep:::.nbd_check_series_carbon(fail_generic),
    class = "whep_nbd_carbon_failed"
  )

  # WHEP_NBD_SKIP_HEAVY=1 produces status == "skip", which passes cleanly.
  skip_stage <- list(
    label = "carbon_balance",
    status = "skip",
    detail = "WHEP_NBD_SKIP_HEAVY set",
    error_class = NA_character_
  )
  testthat::expect_identical(
    whep:::.nbd_check_series_carbon(skip_stage),
    skip_stage
  )
  ok_stage <- list(label = "carbon_balance", status = "ok")
  testthat::expect_identical(
    whep:::.nbd_check_series_carbon(ok_stage),
    ok_stage
  )
  testthat::expect_null(whep:::.nbd_check_series_carbon(NULL))
})

testthat::test_that("prebuilt SHA-256 validation, legacy manifest, missing year file, and flat RDS edge cases (#1863)", {
  tree <- list(
    sha = strrep("d", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  base_cfg <- list(
    resolution = "grid",
    loss_methods = list(
      regime = "none",
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE
  )
  dir <- withr::local_tempdir()
  tbl <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    land_use = "cropland",
    son_change_kgn_ha = 1.5,
    area_ha = 100
  )
  pq <- file.path(dir, "cb.parquet")
  arrow::write_parquet(tbl, pq)

  # carbon_source = "built" conflicts with carbon_path or carbon_prebuilt_sha256.
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(base_cfg, list(carbon_path = pq)),
      whep_state = tree
    ),
    "conflicts"
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(
        base_cfg,
        list(carbon_prebuilt_sha256 = strrep("a", 64L))
      ),
      whep_state = tree
    ),
    "conflicts"
  )

  # Explicit carbon_prebuilt_sha256 validation and mismatch against carbon_path.
  id_explicit <- whep:::.nbd_driver_march_identity(
    utils::modifyList(
      base_cfg,
      list(
        carbon_source = "prebuilt",
        carbon_prebuilt_sha256 = unname(tools::sha256sum(pq))
      )
    ),
    whep_state = tree
  )
  testthat::expect_identical(
    id_explicit$options$carbon_prebuilt_sha256,
    unname(tools::sha256sum(pq))
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(
        base_cfg,
        list(carbon_source = "prebuilt", carbon_prebuilt_sha256 = "not-a-sha")
      ),
      whep_state = tree
    ),
    class = "whep_nbd_prebuilt_carbon"
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(
        base_cfg,
        list(
          carbon_source = "prebuilt",
          carbon_path = pq,
          carbon_prebuilt_sha256 = strrep("0", 64L)
        )
      ),
      whep_state = tree
    ),
    class = "whep_nbd_prebuilt_carbon"
  )

  # Flat RDS directory with 4-digit part numbers (0001, 0002) is NOT per_year.
  rds_flat <- file.path(dir, "rds_flat")
  dir.create(rds_flat)
  saveRDS(tbl, file.path(rds_flat, "part_0001.rds"))
  saveRDS(
    dplyr::mutate(tbl, year = 2011L),
    file.path(rds_flat, "part_0002.rds")
  )
  testthat::expect_match(
    whep:::.nbd_prebuilt_carbon_sha256(rds_flat),
    "^[0-9a-f]{64}$"
  )
  testthat::expect_equal(
    nrow(whep:::.nbd_read_prebuilt_carbon(rds_flat, 2010L, "grid")),
    1L
  )

  # Legacy per-year manifest missing sha256= in detail, and removed year file.
  yr_dir <- file.path(dir, "yearly")
  dir.create(yr_dir)
  arrow::write_parquet(tbl, file.path(yr_dir, "year=2010.parquet"))
  id_yr <- whep:::.nbd_driver_march_identity(
    utils::modifyList(
      base_cfg,
      list(carbon_source = "prebuilt", carbon_path = yr_dir)
    ),
    whep_state = tree
  )
  bal <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    n_input_std_t = 10
  )
  legacy_root <- withr::local_tempdir()
  legacy_rep <- whep:::.nbd_stage_row(
    "carbon_balance",
    "ok",
    1,
    1L,
    "carbon_source = prebuilt (no checksum)"
  )
  whep:::.nbd_write_march_year(legacy_root, 2010L, bal, legacy_rep, id_yr)
  testthat::expect_error(
    whep:::.nbd_driver_march_has_year(
      legacy_root,
      2010L,
      id_yr,
      carbon_path = yr_dir
    ),
    class = "whep_nbd_march_incompatible"
  )

  # Target year recorded in manifest but removed from per-year directory aborts.
  good_root <- withr::local_tempdir()
  good_rep <- whep:::.nbd_stage_row(
    "carbon_balance",
    "ok",
    1,
    1L,
    whep:::.nbd_prebuilt_carbon_detail(yr_dir, 2010L)
  )
  whep:::.nbd_write_march_year(good_root, 2010L, bal, good_rep, id_yr)
  arrow::write_parquet(
    dplyr::mutate(tbl, year = 2011L),
    file.path(yr_dir, "year=2011.parquet")
  )
  unlink(file.path(yr_dir, "year=2010.parquet"))
  testthat::expect_error(
    whep:::.nbd_driver_march_has_year(
      good_root,
      2010L,
      id_yr,
      carbon_path = yr_dir
    ),
    class = "whep_nbd_march_incompatible"
  )

  # Invalid whep_state aborts cleanly.
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      2010L,
      file.path(dir, "bad_state"),
      whep_state = list(sha = "", clean = TRUE)
    ),
    "whep_state"
  )
})

testthat::test_that("Meisinger march round-trips retained_n_pool through disk identically to a multi-year call (#1532)", {
  root <- withr::local_tempdir()
  tree <- list(
    sha = strrep("e", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  cfg <- list(
    resolution = "grid",
    loss_methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE
  )
  id <- whep:::.nbd_driver_march_identity(cfg, whep_state = tree)
  rep <- whep:::.nbd_stage_row("nitrogen_balance", "ok", 0.1, 2L, NA_character_)

  n_inputs <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,     ~n_input_t,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "synthetic",    60,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "manure_solid", 40,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2011L, "synthetic",    50,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2011L, "manure_solid", 30,
    0.25, 50.25, "ESP-1975-2025", 2513L,          2011L, "synthetic",    45,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2012L, "synthetic",    55,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2012L, "manure_solid", 35,
    0.25, 50.25, "ESP-1975-2025", 2513L,          2012L, "synthetic",    40
  )
  npp <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~item_cbs_code, ~year,
    ~area_ha, ~product_dm_t, ~residue_dm_t, ~root_dm_t, ~residue_soil_dm_t,
    0.25, 50.25, "ESP-1975-2025", "15",            2511L,          2010L,
    100,      400,           200,           100,        100,
    0.25, 50.25, "ESP-1975-2025", "15",            2511L,          2011L,
    100,      350,           180,            90,         90,
    0.25, 50.25, "ESP-1975-2025", "44",            2513L,          2011L,
    80,       280,           140,            70,         70,
    0.25, 50.25, "ESP-1975-2025", "15",            2511L,          2012L,
    100,      380,           190,            95,         95,
    0.25, 50.25, "ESP-1975-2025", "44",            2513L,          2012L,
    80,       260,           130,            65,         65
  )
  n_balance_drivers <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year,
    .data$fert_type
  ) |>
    dplyr::mutate(
      fert_type = whep:::.nb_loss_fert_type(.data$fert_type),
      moisture_regime = "wet"
    )
  drainage <- c(`2010` = 600, `2011` = 0, `2012` = 300)
  n_balance_leaching_drivers <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year
  ) |>
    dplyr::mutate(
      moisture_regime = "wet",
      climate = "ATL",
      irrig_cat = "Rainfed",
      land_use = "Cropland",
      cn_input = 15,
      tillage = "Tillage",
      som_share = 0.03,
      root_depth_cm = 100,
      soil_porosity = 0.45,
      drainage_mm = unname(drainage[as.character(.data$year)])
    )
  full_data <- list(
    n_inputs = n_inputs,
    npp_n_input = npp,
    n_balance_drivers = n_balance_drivers,
    n_balance_leaching_drivers = n_balance_leaching_drivers
  )

  multi <- whep::build_nitrogen_balance(
    methods = cfg$loss_methods,
    data = full_data
  ) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)

  marched <- purrr::map(2010L:2012L, \(yr) {
    init_pool <- whep:::.nbd_read_retained_pool(
      root,
      yr,
      march_root = root,
      identity = id
    )
    if (yr == 2010L) {
      testthat::expect_null(init_pool)
    } else {
      testthat::expect_s3_class(init_pool, "tbl_df")
    }
    yr_data <- purrr::map(full_data, \(tbl) {
      dplyr::filter(tbl, .data$year == yr)
    })
    bal_data <- whep:::.nbd_balance_data(
      yr_data[setdiff(names(yr_data), "n_inputs")],
      n_inputs = yr_data$n_inputs,
      initial_retained_pool = init_pool
    )
    bal <- whep::build_nitrogen_balance(
      methods = cfg$loss_methods,
      data = bal_data
    )
    pool_file <- whep:::.nbd_write_retained_pool(root, yr, bal)
    testthat::expect_true(file.exists(pool_file))
    testthat::expect_false(file.exists(paste0(pool_file, ".tmp")))
    whep:::.nbd_write_march_year(root, yr, bal, rep, id)
    testthat::expect_true(whep:::.nbd_driver_march_has_year(root, yr, id))
    bal
  }) |>
    dplyr::bind_rows() |>
    dplyr::arrange(.data$year, .data$item_cbs_code)

  for (col in c(
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    "retained_carried_in_n_t",
    "n2o_indirect_no3_n_t"
  )) {
    testthat::expect_equal(
      marched[[col]],
      multi[[col]],
      tolerance = 1e-12,
      info = col
    )
  }
  testthat::expect_equal(
    marched$surplus_t + marched$retained_carried_in_n_t,
    marched$no3_n_t +
      marched$denitrification_n_t +
      marched$retained_profile_n_t,
    tolerance = 1e-12
  )
  testthat::expect_identical(marched$method_leaching, multi$method_leaching)

  # Deleting year 2010's persisted pool file invalidates year 2010 reuse and
  # aborts loudly when year 2011 tries to read it.
  unlink(whep:::.nbd_retained_pool_path(root, 2010L))
  testthat::expect_false(whep:::.nbd_driver_march_has_year(root, 2010L, id))
  testthat::expect_error(
    whep:::.nbd_read_retained_pool(
      root,
      2011L,
      march_root = root,
      identity = id
    ),
    class = "whep_nbd_retained_pool_missing"
  )

  # Corrupt / invalid pool files and balances without retained_pool abort.
  bad_root <- withr::local_tempdir()
  testthat::expect_error(
    whep:::.nbd_write_retained_pool(
      bad_root,
      2010L,
      tibble::tibble(year = 2010L)
    ),
    class = "whep_nbd_retained_pool_invalid"
  )
  bad_path <- whep:::.nbd_retained_pool_path(bad_root, 2010L)
  dir.create(dirname(bad_path), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(
    tibble::tibble(polity_code = "ESP-1975-2025", retained_profile_n_t = -1),
    bad_path
  )
  testthat::expect_error(
    whep:::.nbd_read_retained_pool(bad_root, 2011L),
    class = "whep_nbd_retained_pool_invalid"
  )

  # Default leaching method is ipcc_fracleach and touches no retained_n_pool.
  testthat::expect_identical(whep:::.nbd_leaching_method(""), "ipcc_fracleach")
  testthat::expect_identical(
    whep:::.nbd_leaching_method("meisinger_drainage"),
    "meisinger_drainage"
  )
  testthat::expect_error(
    whep:::.nbd_leaching_method("bogus"),
    "WHEP_NBD_LEACHING"
  )
  fl_root <- withr::local_tempdir()
  fl_cfg <- utils::modifyList(
    cfg,
    list(
      loss_methods = utils::modifyList(
        cfg$loss_methods,
        list(leaching = "ipcc_fracleach")
      )
    )
  )
  fl_id <- whep:::.nbd_driver_march_identity(fl_cfg, whep_state = tree)
  fl_bal <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1975-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_std_t = 10
  )
  whep:::.nbd_write_march_year(fl_root, 2010L, fl_bal, rep, fl_id)
  testthat::expect_true(whep:::.nbd_driver_march_has_year(
    fl_root,
    2010L,
    fl_id
  ))
  testthat::expect_false(dir.exists(whep:::.nbd_retained_pool_dir(fl_root)))
})

testthat::test_that("inst/scripts/run_nitrogen_balance.R wires retained_n_pool persistence cleanly (#1532)", {
  script <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "run_nitrogen_balance.R"
  )
  testthat::skip_if_not(file.exists(script), "inst/scripts absent in tarball")
  exprs <- parse(file = script)
  testthat::expect_gt(length(exprs), 0L)
  src <- paste(readLines(script, warn = FALSE), collapse = "\n")
  testthat::expect_match(src, "WHEP_NBD_LEACHING", fixed = TRUE)
  testthat::expect_match(src, ".nbd_read_retained_pool", fixed = TRUE)
  testthat::expect_match(src, ".nbd_write_retained_pool", fixed = TRUE)
  testthat::expect_match(src, "initial_retained_pool", fixed = TRUE)
})

# -- Opt-in shared regime_ratio control (#1537) ------------------------------

testthat::test_that(".nbd_regime_ratio_policy and .nbd_uncovered_ratio_policy default cleanly and validate (#1537)", {
  testthat::expect_identical(whep:::.nbd_regime_ratio_policy(""), "separate")
  testthat::expect_identical(
    whep:::.nbd_regime_ratio_policy("separate"),
    "separate"
  )
  testthat::expect_identical(
    whep:::.nbd_regime_ratio_policy("shared_from_carbon"),
    "shared_from_carbon"
  )
  testthat::expect_error(
    whep:::.nbd_regime_ratio_policy("bogus"),
    "WHEP_NBD_SHARED_RATIO"
  )

  testthat::expect_identical(
    whep:::.nbd_uncovered_ratio_policy(""),
    "area_split"
  )
  testthat::expect_identical(
    whep:::.nbd_uncovered_ratio_policy("area_split"),
    "area_split"
  )
  testthat::expect_identical(
    whep:::.nbd_uncovered_ratio_policy("abort"),
    "abort"
  )
  testthat::expect_error(
    whep:::.nbd_uncovered_ratio_policy("guess"),
    "WHEP_NBD_UNCOVERED_RATIO"
  )
  testthat::expect_true(
    "whep_regime_ratio_uncovered" %in% whep:::.nbd_fatal_error_classes()
  )
})

testthat::test_that("march identity and carbon cache record regime_ratio_policy and refuse mixing (#1537)", {
  root <- withr::local_tempdir()
  tree <- list(
    sha = strrep("f", 40L),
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

  id_sep <- whep:::.nbd_driver_march_identity(base_cfg, whep_state = tree)
  testthat::expect_identical(id_sep$options$regime_ratio_policy, "separate")
  testthat::expect_identical(id_sep$options$uncovered_ratio, "area_split")

  id_shared <- whep:::.nbd_driver_march_identity(
    utils::modifyList(
      base_cfg,
      list(
        regime_ratio_policy = "shared_from_carbon",
        uncovered_ratio = "abort"
      )
    ),
    whep_state = tree
  )
  testthat::expect_identical(
    id_shared$options$regime_ratio_policy,
    "shared_from_carbon"
  )
  testthat::expect_identical(id_shared$options$uncovered_ratio, "abort")

  bal <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    n_input_std_t = 10
  )
  rep <- whep:::.nbd_stage_row("nitrogen_balance", "ok", 0.1, 1L, NA_character_)
  whep:::.nbd_write_march_year(root, 2010L, bal, rep, id_sep)
  testthat::expect_true(whep:::.nbd_march_has_year(root, 2010L, id_sep))
  testthat::expect_error(
    whep:::.nbd_march_has_year(root, 2010L, id_shared),
    class = "whep_nbd_march_incompatible"
  )

  # Invalid policy values abort cleanly.
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(base_cfg, list(regime_ratio_policy = "invalid")),
      whep_state = tree
    ),
    "regime_ratio_policy"
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(base_cfg, list(uncovered_ratio = "invalid")),
      whep_state = tree
    ),
    "uncovered_ratio"
  )
})

testthat::test_that("shared_from_carbon builds one ratio table and forwards identical tables to both chains (#1537)", {
  cb_dir <- withr::local_tempdir()
  tree <- list(
    sha = strrep("c", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  mock_grid <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1
  )
  mock_crops <- function(years, country_grid, engine_inputs = NULL) {
    tibble::tibble(
      lon = c(0.25, 0.75),
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_prod_code = 15L,
      year = as.integer(years[[1L]]),
      rainfed_ha = c(60, 40),
      irrigated_ha = c(40, 10)
    )
  }
  ratio_state <- new.env(parent = emptyenv())
  ratio_state$calls <- 0L
  ratio_state$seen_caches <- list()
  mock_ratio <- function(cells, run_dir = NULL, data = NULL, example = FALSE) {
    ratio_state$calls <- ratio_state$calls + 1L
    ratio_state$seen_caches[[ratio_state$calls]] <- data$cache
    dplyr::distinct(
      cells,
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$item_prod_code,
      .data$year
    ) |>
      dplyr::mutate(ratio_unbounded = 1.4 + 0.1 * (.data$year - 2009L))
  }

  testthat::local_mocked_bindings(
    .sci_read_country_grid = function(geographic_key = "polity") mock_grid,
    .sci_engine_crops = mock_crops,
    build_regime_yield_ratio = mock_ratio,
    .package = "whep"
  )

  shared <- whep:::.nbd_build_shared_regime_ratio(2009:2010)
  testthat::expect_identical(ratio_state$calls, 2L)
  testthat::expect_true(is.environment(ratio_state$seen_caches[[1L]]))
  testthat::expect_identical(
    ratio_state$seen_caches[[1L]],
    ratio_state$seen_caches[[2L]]
  )
  testthat::expect_identical(sort(unique(shared$year)), 2009L:2010L)

  # Slicing preserves identical() on single-year tables and slices multi-year.
  shared_2010 <- whep:::.nbd_slice_regime_ratio(shared, 2010L)
  testthat::expect_identical(unique(shared_2010$year), 2010L)
  testthat::expect_identical(
    whep:::.nbd_slice_regime_ratio(shared_2010, 2010L),
    shared_2010
  )
  testthat::expect_null(whep:::.nbd_slice_regime_ratio(NULL, 2010L))

  # Forwarding through carbon continuous march + nitrogen balance data gives
  # BOTH chains the exact same regime_ratio table.
  carbon_state <- new.env(parent = emptyenv())
  carbon_state$seen_data <- NULL
  carbon_state$seen_groups <- NULL
  testthat::local_mocked_bindings(
    build_carbon_balance = function(
      resolution,
      years,
      method_grazing,
      output_dir = NULL,
      data = list(),
      crop_groups = list()
    ) {
      carbon_state$seen_data <- data
      carbon_state$seen_groups <- crop_groups
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        year = as.integer(years),
        land_use = "cropland",
        son_change_kgn_ha = 1.0,
        area_ha = 100
      )
    },
    .package = "whep"
  )

  # Default "separate" + "area_split" passes no regime_ratio and default args.
  sep_dir <- file.path(cb_dir, "sep")
  whep:::.nbd_ensure_continuous_carbon(
    years = 2010L,
    carbon_dir = sep_dir,
    spinup_years = 1L,
    whep_state = tree
  )
  testthat::expect_null(carbon_state$seen_data$regime_ratio)
  testthat::expect_identical(carbon_state$seen_groups, list())
  sep_nbd <- whep:::.nbd_balance_data(
    list(cell_polity = mock_grid),
    n_inputs = tibble::tibble(year = 2010L)
  )
  testthat::expect_false("regime_ratio" %in% names(sep_nbd))

  # Reusing a "separate" cache under "shared_from_carbon" aborts loudly.
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      years = 2010L,
      carbon_dir = sep_dir,
      spinup_years = 1L,
      whep_state = tree,
      regime_ratio = shared,
      regime_ratio_policy = "shared_from_carbon",
      uncovered_ratio = "abort"
    ),
    class = "whep_nbd_carbon_cache_mismatch"
  )

  # shared_from_carbon with NULL regime_ratio refuses to stamp a fake shared build.
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      years = 2010L,
      carbon_dir = file.path(cb_dir, "missing_ratio"),
      spinup_years = 1L,
      whep_state = tree,
      regime_ratio = NULL,
      regime_ratio_policy = "shared_from_carbon"
    ),
    class = "whep_nbd_shared_ratio_missing"
  )

  # Opt-in "shared_from_carbon" delivers identical ratio table to carbon and
  # nitrogen chains (and forwards uncovered_ratio = "abort").
  sh_dir <- file.path(cb_dir, "shared")
  whep:::.nbd_ensure_continuous_carbon(
    years = 2010L,
    carbon_dir = sh_dir,
    spinup_years = 1L,
    whep_state = tree,
    regime_ratio = shared,
    regime_ratio_policy = "shared_from_carbon",
    uncovered_ratio = "abort"
  )
  testthat::expect_identical(carbon_state$seen_data$regime_ratio, shared)
  testthat::expect_identical(
    carbon_state$seen_groups,
    list(uncovered_ratio = "abort")
  )

  n_data <- whep:::.nbd_balance_data(
    list(cell_polity = mock_grid),
    n_inputs = tibble::tibble(year = 2010L),
    regime_ratio = whep:::.nbd_slice_regime_ratio(shared, 2010L)
  )
  carbon_2010 <- dplyr::filter(
    carbon_state$seen_data$regime_ratio,
    .data$year == 2010L
  )
  testthat::expect_identical(n_data$regime_ratio, carbon_2010)
  diag_same <- whep::diagnose_regime_ratio_divergence(
    carbon_2010,
    n_data$regime_ratio
  )
  testthat::expect_identical(diag_same$summary$n_divergent, 0L)
  testthat::expect_equal(diag_same$summary$max_abs_diff, 0)

  # Rolling 30-year mode also forwards identical regime_ratio & uncovered_ratio.
  carbon_state$seen_data <- NULL
  carbon_state$seen_groups <- NULL
  whep:::.nbd_build_carbon_year(
    year = 2010L,
    mode = "rolling_30yr",
    spinup_years = 1L,
    regime_ratio = shared,
    uncovered_ratio = "abort"
  )
  testthat::expect_identical(carbon_state$seen_data$regime_ratio, shared)
  testthat::expect_identical(
    carbon_state$seen_groups,
    list(uncovered_ratio = "abort")
  )
})

testthat::test_that("inst/scripts/run_nitrogen_balance.R wires WHEP_NBD_SHARED_RATIO and WHEP_NBD_UNCOVERED_RATIO (#1537)", {
  script <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "run_nitrogen_balance.R"
  )
  testthat::skip_if_not(file.exists(script), "inst/scripts absent in tarball")
  exprs <- parse(file = script)
  testthat::expect_gt(length(exprs), 0L)
  src <- paste(readLines(script, warn = FALSE), collapse = "\n")
  testthat::expect_match(src, "WHEP_NBD_SHARED_RATIO", fixed = TRUE)
  testthat::expect_match(src, "WHEP_NBD_UNCOVERED_RATIO", fixed = TRUE)
  testthat::expect_match(src, ".nbd_regime_ratio_policy", fixed = TRUE)
  testthat::expect_match(src, ".nbd_uncovered_ratio_policy", fixed = TRUE)
  testthat::expect_match(src, ".nbd_build_shared_regime_ratio", fixed = TRUE)
  testthat::expect_match(src, ".nbd_slice_regime_ratio", fixed = TRUE)
})

# -- Opt-in pre-1961 synthetic N and pre-1950 population (#1827) -------------

testthat::test_that(".nbd_pre1961_synth_policy and .nbd_pre1950_pop_policy default cleanly and validate (#1827)", {
  testthat::expect_identical(whep:::.nbd_pre1961_synth_policy(""), "none")
  testthat::expect_identical(whep:::.nbd_pre1961_synth_policy("none"), "none")
  testthat::expect_identical(
    whep:::.nbd_pre1961_synth_policy("smil_2001"),
    "smil_2001"
  )
  testthat::expect_error(
    whep:::.nbd_pre1961_synth_policy("bogus"),
    "WHEP_NBD_PRE1961_SYNTH"
  )

  testthat::expect_identical(whep:::.nbd_pre1950_pop_policy(""), "wpp")
  testthat::expect_identical(whep:::.nbd_pre1950_pop_policy("wpp"), "wpp")
  testthat::expect_identical(
    whep:::.nbd_pre1950_pop_policy("historical_panel"),
    "historical_panel"
  )
  testthat::expect_error(
    whep:::.nbd_pre1950_pop_policy("guess"),
    "WHEP_NBD_PRE1950_POP"
  )
})

testthat::test_that(".nbd_driver_fertilizer keeps default abort pre-1961 and enables Smil backcast when opted in (#1827)", {
  raw_fert <- tibble::tibble(
    Year = c(1961L:1965L, 2010L),
    `Area Code` = 203L,
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = c(rep(15.6e6, 5L), 1.0e6)
  )

  # Default "none" returns empty pre-1961 table -> build_n_inputs() aborts.
  f_none_1955 <- whep:::.nbd_driver_fertilizer(1955L, "none", raw = raw_fert)
  testthat::expect_identical(nrow(f_none_1955), 0L)

  primary_1955 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    1955L, "ESP-1800-2025", 2511L,          "ha",  500
  )
  testthat::expect_error(
    whep::build_n_inputs(
      resolution = "polity",
      data = list(
        primary_prod = primary_1955,
        fertilizer = f_none_1955,
        synthetic_method = "area_share"
      )
    ),
    class = "whep_absent_input"
  )

  # Opt-in "smil_2001" supplies backcast 1955 N with exact Smil 1955 value
  # (6,300 kt N = 6.3e6 t N) and runs cleanly through reporting_areas,
  # drop_uncelled_fert, and build_n_inputs().
  f_smil_1955 <- whep:::.nbd_driver_fertilizer(
    1955L,
    "smil_2001",
    raw = raw_fert
  )
  testthat::expect_identical(
    f_smil_1955$method_synthetic_n,
    "smil_2001_backcast"
  )
  testthat::expect_equal(f_smil_1955$synthetic_n_t, 6.3e6, tolerance = 1e-9)

  testthat::expect_identical(
    whep:::.nbd_reporting_areas(primary_1955, f_smil_1955),
    203L
  )

  cropland_1955 <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 1955L,
    cropland_ha = 500
  )
  kept <- whep:::.nbd_drop_uncelled_fert(
    f_smil_1955,
    primary_1955,
    cropland_ha = cropland_1955,
    action = "drop",
    coello_rates = tibble::tibble(
      year = 1955L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      kg_n_ha = 50
    )
  )
  testthat::expect_identical(nrow(kept$removed), 0L)
  testthat::expect_identical(
    kept$fertilizer$method_synthetic_n,
    "smil_2001_backcast"
  )

  ni_1955 <- whep::build_n_inputs(
    resolution = "polity",
    data = list(
      primary_prod = primary_1955,
      fertilizer = kept$fertilizer,
      synthetic_method = "area_share"
    )
  )
  testthat::expect_equal(
    sum(ni_1955$n_input_t[ni_1955$fert_type == "synthetic"]),
    6.3e6,
    tolerance = 1e-9
  )

  # Post-1960 under "smil_2001" is bit-for-bit identical to "none".
  testthat::expect_identical(
    whep:::.nbd_driver_fertilizer(2010L, "smil_2001", raw = raw_fert),
    whep:::.nbd_driver_fertilizer(2010L, "none", raw = raw_fert)
  )

  # Pre-1913 under "smil_2001" stamps zero_pre_haber_bosch and converts to NULL
  # for build_n_inputs(), whereas "none" leaves empty table untouched.
  f_smil_1900 <- whep:::.nbd_driver_fertilizer(
    1900L,
    "smil_2001",
    raw = raw_fert
  )
  testthat::expect_identical(
    f_smil_1900$method_synthetic_n,
    "zero_pre_haber_bosch"
  )
  testthat::expect_identical(f_smil_1900$synthetic_n_t, 0)
  testthat::expect_message(
    bal_1900 <- whep:::.nbd_fertilizer_for_balance(
      f_smil_1900,
      "smil_2001",
      1900L
    ),
    "zero_pre_haber_bosch"
  )
  testthat::expect_null(bal_1900)
  testthat::expect_identical(
    whep:::.nbd_fertilizer_for_balance(f_none_1955, "none", 1955L),
    f_none_1955
  )
})

testthat::test_that(".nbd_build_total_population respects pre-1950 pop_source policy (#1827)", {
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0
  )
  hyde <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~popc,
    -3.75, 40.25, 1940L, 1000,
    -3.75, 40.25, 1950L, 1000
  )
  wpp <- tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1800-2025",
    population = 28.0e6
  )
  hist_pop <- tibble::tibble(
    year = 1940L,
    polity_code = "ESP-1800-2025",
    population = 25.9e6
  )

  # Default "wpp" aborts on 1940.
  testthat::expect_error(
    whep:::.nbd_build_total_population(
      1940L,
      cell_polity,
      pop_source = "wpp",
      data = list(wpp = wpp, population = hist_pop, hyde = hyde)
    ),
    class = "whep_total_population_uncovered"
  )

  # Opt-in "historical_panel" builds 1940 cleanly.
  pop_1940 <- whep:::.nbd_build_total_population(
    1940L,
    cell_polity,
    pop_source = "historical_panel",
    data = list(wpp = wpp, population = hist_pop, hyde = hyde)
  )
  testthat::expect_identical(pop_1940$method_population, "historical_panel")
  testthat::expect_equal(pop_1940$population, 25.9e6, tolerance = 1e-12)
})

testthat::test_that("march identity records pre1961_synth and pre1950_pop and refuses mixing (#1827)", {
  root <- withr::local_tempdir()
  tree <- list(
    sha = strrep("b", 40L),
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

  id_def <- whep:::.nbd_driver_march_identity(base_cfg, whep_state = tree)
  testthat::expect_identical(id_def$options$pre1961_synth, "none")
  testthat::expect_identical(id_def$options$pre1950_pop, "wpp")

  id_pre <- whep:::.nbd_driver_march_identity(
    utils::modifyList(
      base_cfg,
      list(pre1961_synth = "smil_2001", pre1950_pop = "historical_panel")
    ),
    whep_state = tree
  )
  testthat::expect_identical(id_pre$options$pre1961_synth, "smil_2001")
  testthat::expect_identical(id_pre$options$pre1950_pop, "historical_panel")

  bal <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 1955L,
    n_input_std_t = 10
  )
  rep <- whep:::.nbd_stage_row("nitrogen_balance", "ok", 0.1, 1L, NA_character_)
  whep:::.nbd_write_march_year(root, 1955L, bal, rep, id_def)
  testthat::expect_true(whep:::.nbd_march_has_year(root, 1955L, id_def))
  testthat::expect_error(
    whep:::.nbd_march_has_year(root, 1955L, id_pre),
    class = "whep_nbd_march_incompatible"
  )

  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(base_cfg, list(pre1961_synth = "invalid")),
      whep_state = tree
    ),
    "pre1961_synth"
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(base_cfg, list(pre1950_pop = "invalid")),
      whep_state = tree
    ),
    "pre1950_pop"
  )
})

testthat::test_that("inst/scripts/run_nitrogen_balance.R wires WHEP_NBD_PRE1961_SYNTH and WHEP_NBD_PRE1950_POP (#1827)", {
  script <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "run_nitrogen_balance.R"
  )
  testthat::skip_if_not(file.exists(script), "inst/scripts absent in tarball")
  exprs <- parse(file = script)
  testthat::expect_gt(length(exprs), 0L)
  src <- paste(readLines(script, warn = FALSE), collapse = "\n")
  testthat::expect_match(src, "WHEP_NBD_PRE1961_SYNTH", fixed = TRUE)
  testthat::expect_match(src, "WHEP_NBD_PRE1950_POP", fixed = TRUE)
  testthat::expect_match(src, ".nbd_pre1961_synth_policy", fixed = TRUE)
  testthat::expect_match(src, ".nbd_pre1950_pop_policy", fixed = TRUE)
  testthat::expect_match(src, ".nbd_driver_fertilizer", fixed = TRUE)
  testthat::expect_match(src, ".nbd_fertilizer_for_balance", fixed = TRUE)
  testthat::expect_match(src, ".nbd_reporting_areas", fixed = TRUE)
  testthat::expect_match(src, ".nbd_build_total_population", fixed = TRUE)
})

testthat::test_that(".nbd_cropland_ha and .nbd_carbon_ratio_cells preserve NA, empty, and restricted provenance", {
  ag <- whep::whep_carry_access(
    tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~year, ~land_use,  ~area_ha, ~data_access,
      1.0,  40.0, "ESP-1800-2025", 2015L, "cropland", 10,       "restricted",
      1.0,  40.0, "ESP-1800-2025", 2015L, "cropland", 15,       "restricted",
      2.0,  41.0, "ESP-1800-2025", 2015L, "cropland", NA_real_, "restricted",
      1.0,  40.0, "ESP-1800-2025", 2015L, "pasture",  50,       "restricted"
    )
  )
  crop_ha <- whep:::.nbd_cropland_ha(ag)
  testthat::expect_identical(whep::whep_data_access(crop_ha), "restricted")
  testthat::expect_equal(crop_ha$cropland_ha, c(25, NA_real_))

  empty_ha <- whep:::.nbd_cropland_ha(ag[ag$land_use == "pasture", ])
  testthat::expect_identical(nrow(empty_ha), 0L)
  testthat::expect_identical(whep::whep_data_access(empty_ha), "restricted")

  crops_r <- whep::whep_carry_access(
    tibble::tribble(
      ~lon,   ~lat,   ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha, ~data_access,
      1.004,  40.004, "ESP-1800-2025", 15L,             2015L, 20,          5,             "restricted",
      0.996,  39.996, "ESP-1800-2025", 15L,             2015L, 10,          NA_real_,      "restricted",
      3.000,  42.000, "ESP-1800-2025", 15L,             2015L, 0,           0,             "restricted"
    )
  )
  testthat::local_mocked_bindings(
    .sci_engine_crops = function(year, country_grid, engine_inputs = NULL) {
      crops_r
    },
    .package = "whep"
  )
  rcells <- whep:::.nbd_carbon_ratio_cells(2015L, NULL)
  testthat::expect_identical(whep::whep_data_access(rcells), "restricted")
  testthat::expect_identical(nrow(rcells), 1L)
  testthat::expect_equal(rcells$rainfed_ha, 30)
  testthat::expect_equal(rcells$irrigated_ha, 5)
})


# -- Hardened offline invariants and edge cases -------------------------------

testthat::test_that("blocking and gap helpers partition statuses, handle empty/NA, and keep provenance", {
  report <- tibble::tribble(
    ~input,             ~status,        ~error_class,
    "cell_polity",      "ok",           NA_character_,
    "carbon_balance",   "FAIL",         "whep_polity_key|rlang_error|error",
    "livestock_intake", "FAIL",         "rlang_error|error|condition",
    "manure",           "skip",         NA_character_,
    "n_deposition",     NA_character_,  NA_character_
  )

  # Partition invariant: under any tolerated override, blockers and carried gaps
  # are disjoint, cover every FAIL and skip row, and exclude ok / NA rows.
  for (tol in list(character(), c("carbon_balance", "livestock_intake"))) {
    blk <- whep:::.nbd_blocking_failures(report, tolerated = tol)
    gap <- whep:::.nbd_carried_gaps(report, tolerated = tol)
    testthat::expect_identical(intersect(blk$input, gap$input), character())
    testthat::expect_setequal(
      c(blk$input, gap$input),
      c("carbon_balance", "livestock_intake", "manure")
    )
    testthat::expect_false(any(c("cell_polity", "n_deposition") %in% blk$input))
    testthat::expect_false(any(c("cell_polity", "n_deposition") %in% gap$input))
  }

  # Permutation invariance on report row order.
  rev_rep <- report[rev(seq_len(nrow(report))), ]
  testthat::expect_setequal(
    whep:::.nbd_blocking_failures(rev_rep)$input,
    whep:::.nbd_blocking_failures(report)$input
  )
  testthat::expect_setequal(
    whep:::.nbd_carried_gaps(rev_rep)$input,
    whep:::.nbd_carried_gaps(report)$input
  )

  # Zero-row report (with and without error_class column).
  empty_rep <- report[0L, ]
  testthat::expect_identical(nrow(whep:::.nbd_blocking_failures(empty_rep)), 0L)
  testthat::expect_identical(nrow(whep:::.nbd_carried_gaps(empty_rep)), 0L)
  testthat::expect_identical(
    whep:::.nbd_is_fatal_failure(dplyr::select(empty_rep, -"error_class")),
    logical()
  )
  testthat::expect_identical(
    whep:::.nbd_is_fatal_failure(dplyr::select(report, -"error_class")),
    rep(FALSE, nrow(report))
  )

  # Restricted provenance survives blocking and gap filtering even without column.
  rep_r <- whep::whep_carry_access(
    dplyr::mutate(report, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_blocking_failures(rep_r)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_carried_gaps(rep_r)),
    "restricted"
  )

  # .nbd_gap_terms deduplicates, ignores unknown stages, and handles empty/NULL.
  testthat::expect_identical(whep:::.nbd_gap_terms(character()), character())
  testthat::expect_identical(whep:::.nbd_gap_terms(NULL), character())
  testthat::expect_identical(
    whep:::.nbd_gap_terms("unknown_stage"),
    character()
  )
  testthat::expect_identical(
    whep:::.nbd_gap_terms(c("carbon_balance", "carbon_balance", "other")),
    "som_mineralization"
  )

  # .nbd_series_error_classes strips standard classes and handles empty/non-char.
  testthat::expect_identical(
    whep:::.nbd_series_error_classes(NULL),
    character()
  )
  testthat::expect_identical(
    whep:::.nbd_series_error_classes(NA_character_),
    character()
  )
  testthat::expect_identical(whep:::.nbd_series_error_classes(""), character())
  testthat::expect_identical(
    whep:::.nbd_series_error_classes(c("a", "b")),
    character()
  )
  testthat::expect_identical(
    whep:::.nbd_series_error_classes(
      "whep_luh2_horizon|whep_nbd_carbon_failed|rlang_error|simpleError|error|condition"
    ),
    "whep_luh2_horizon"
  )

  # .nbd_check_series_carbon handles NULL detail and literal curly braces safely.
  testthat::expect_error(
    whep:::.nbd_check_series_carbon(list(
      status = "FAIL",
      detail = NULL,
      error_class = "whep_polity_key"
    )),
    class = "whep_polity_key"
  )
  testthat::expect_error(
    whep:::.nbd_check_series_carbon(list(
      status = "FAIL",
      detail = "literal {brace} payload",
      error_class = "whep_polity_key"
    )),
    "literal \\{brace\\} payload"
  )
})

testthat::test_that(".nbd_cropland_ha and .nbd_distinct_year_polity obey mass conservation, permutation invariance, and data.table immutability", {
  ag <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~area_ha,
    0.25,  40.25, "ESP-1800-2025", 2010L, "cropland",  120,
    0.25,  40.25, "ESP-1800-2025", 2010L, "cropland",  80,
    0.75,  40.25, "ESP-1800-2025", 2010L, "cropland",  50,
    0.25,  40.25, "FRA-1962-2025", 2010L, "cropland",  75,
    0.25,  40.25, "ESP-1800-2025", 2010L, "grassland", 500,
    0.25,  40.25, "ESP-1800-2025", 2010L, NA_character_, 999
  )

  out <- whep:::.nbd_cropland_ha(ag)
  expected_total <- sum(ag$area_ha[
    !is.na(ag$land_use) & ag$land_use == "cropland"
  ])
  testthat::expect_equal(sum(out$cropland_ha), expected_total)

  # Permutation invariance.
  perm <- whep:::.nbd_cropland_ha(ag[rev(seq_len(nrow(ag))), ])
  sort_cols <- c("lon", "lat", "polity_code", "year")
  testthat::expect_equal(
    dplyr::arrange(out, dplyr::across(dplyr::all_of(sort_cols))),
    dplyr::arrange(perm, dplyr::across(dplyr::all_of(sort_cols)))
  )

  # Zero-row input preserves column types and returns 0 rows.
  empty_out <- whep:::.nbd_cropland_ha(ag[0L, ])
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_identical(
    names(empty_out),
    c("lon", "lat", "polity_code", "year", "cropland_ha")
  )

  # data.table input: not mutated and no .internal.selfref leak.
  ag_dt <- data.table::as.data.table(ag)
  ag_dt_copy <- data.table::copy(ag_dt)
  dt_out <- whep:::.nbd_cropland_ha(ag_dt)
  testthat::expect_s3_class(dt_out, "tbl_df")
  testthat::expect_false(data.table::is.data.table(dt_out))
  testthat::expect_null(attr(dt_out, ".internal.selfref"))
  testthat::expect_identical(ag_dt, ag_dt_copy)
  testthat::expect_equal(sum(dt_out$cropland_ha), expected_total)

  # Every required column is validated.
  req_cols <- c("lon", "lat", "polity_code", "year", "land_use", "area_ha")
  for (col in req_cols) {
    testthat::expect_error(
      whep:::.nbd_cropland_ha(dplyr::select(ag, -dplyr::all_of(col))),
      col
    )
  }

  # .nbd_distinct_year_polity: idempotent, 0-row, data.table, and restricted.
  dyp_in <- tibble::tribble(
    ~year, ~polity_code,
    2010L, "ESP-1800-2025",
    2010L, "ESP-1800-2025",
    2011L, "FRA-1962-2025"
  )
  dyp_once <- whep:::.nbd_distinct_year_polity(dyp_in)
  dyp_twice <- whep:::.nbd_distinct_year_polity(dyp_once)
  testthat::expect_identical(dyp_once, dyp_twice)
  testthat::expect_identical(nrow(dyp_once), 2L)

  dyp_dt <- data.table::as.data.table(dyp_in)
  dyp_dt_copy <- data.table::copy(dyp_dt)
  dyp_dt_out <- whep:::.nbd_distinct_year_polity(dyp_dt)
  testthat::expect_s3_class(dyp_dt_out, "tbl_df")
  testthat::expect_null(attr(dyp_dt_out, ".internal.selfref"))
  testthat::expect_identical(dyp_dt, dyp_dt_copy)

  dyp_r <- whep::whep_carry_access(
    dplyr::mutate(dyp_in, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_distinct_year_polity(dyp_r)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_distinct_year_polity(dyp_r[0L, ])),
    "restricted"
  )
})

testthat::test_that(".nbd_crops_table, .nbd_grid_npp, and .nbd_alloc_from_layer conserve mass, handle data.table, and propagate provenance", {
  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 600,
    2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 400,
    2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     300,
    2010L, "ESP-1800-2025", 44L,             2513L,          NA_integer_,     "tonnes", 0,
    2010L, "ESP-1800-2025", 44L,             2513L,          NA_integer_,     "ha",     50,
    2010L, "ESP-1800-2025", 999L,            3000L,          NA_integer_,     "tonnes", 500,
    2010L, "ESP-1800-2025", 999L,            3000L,          NA_integer_,     "ha",     500,
    2010L, "ESP-1800-2025", 866L,            2731L,          866L,            "tonnes", 100,
    2010L, "ESP-1800-2025", 866L,            2731L,          866L,            "ha",     100,
    2009L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 900,
    2009L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     280
  )

  crops <- whep:::.nbd_crops_table(primary, 2010L)
  testthat::expect_identical(nrow(crops), 1L)
  testthat::expect_equal(crops$production_t, 1000)
  testthat::expect_equal(crops$area_ha, 300)
  testthat::expect_identical(crops$sub_territory, "ESP-1800-2025")

  # Permutation invariance and data.table immutability on .nbd_crops_table.
  crops_rev <- whep:::.nbd_crops_table(
    primary[rev(seq_len(nrow(primary))), ],
    2010L
  )
  testthat::expect_equal(crops_rev$production_t, crops$production_t)
  testthat::expect_equal(crops_rev$area_ha, crops$area_ha)
  prim_dt <- data.table::as.data.table(primary)
  prim_copy <- data.table::copy(prim_dt)
  crops_dt <- whep:::.nbd_crops_table(prim_dt, 2010L)
  testthat::expect_s3_class(crops_dt, "tbl_df")
  testthat::expect_null(attr(crops_dt, ".internal.selfref"))
  testthat::expect_identical(prim_dt, prim_copy)

  # .nbd_grid_npp: mass conservation, permutation, 0-row, data.table, restricted.
  npp <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~area_ha, ~crop_npp_n_t,
    "ESP-1800-2025", "15",            2010L, 100,      40,
    "FRA-1962-2025", "15",            2010L, 200,      90
  )
  alloc <- list(
    weights = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
      0.25, 40.25, "ESP-1800-2025", 15L,             2010L, 75,            0.75,
      0.75, 40.25, "ESP-1800-2025", 15L,             2010L, 25,            0.25,
      2.25, 46.25, "FRA-1962-2025", 15L,             2010L, 120,           0.60,
      2.75, 46.25, "FRA-1962-2025", 15L,             2010L, 80,            0.40
    ),
    fallback = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~year, ~cropland_weight,
      0.25, 40.25, "ESP-1800-2025", 2010L, 0.75,
      0.75, 40.25, "ESP-1800-2025", 2010L, 0.25,
      2.25, 46.25, "FRA-1962-2025", 2010L, 0.60,
      2.75, 46.25, "FRA-1962-2025", 2010L, 0.40
    ),
    share = "polity_frac"
  )

  gridded <- whep:::.nbd_grid_npp(npp, alloc)
  testthat::expect_equal(sum(gridded$crop_npp_n_t), sum(npp$crop_npp_n_t))
  testthat::expect_equal(sum(gridded$area_ha), sum(npp$area_ha))

  gridded_rev <- whep:::.nbd_grid_npp(npp[rev(seq_len(nrow(npp))), ], alloc)
  ord_cols <- c("polity_code", "item_prod_code", "year", "lon", "lat")
  testthat::expect_equal(
    dplyr::arrange(gridded, dplyr::across(dplyr::all_of(ord_cols))),
    dplyr::arrange(gridded_rev, dplyr::across(dplyr::all_of(ord_cols)))
  )

  empty_gn <- whep:::.nbd_grid_npp(npp[0L, ], alloc)
  testthat::expect_identical(nrow(empty_gn), 0L)
  testthat::expect_true(all(
    c("lon", "lat", "crop_npp_n_t") %in% names(empty_gn)
  ))

  npp_dt <- data.table::as.data.table(npp)
  npp_copy <- data.table::copy(npp_dt)
  alloc_dt <- list(
    weights = data.table::as.data.table(alloc$weights),
    fallback = data.table::as.data.table(alloc$fallback),
    share = alloc$share
  )
  w_copy <- data.table::copy(alloc_dt$weights)
  fb_copy <- data.table::copy(alloc_dt$fallback)
  gn_dt <- whep:::.nbd_grid_npp(npp_dt, alloc_dt)
  testthat::expect_s3_class(gn_dt, "tbl_df")
  testthat::expect_null(attr(gn_dt, ".internal.selfref"))
  testthat::expect_identical(npp_dt, npp_copy)
  testthat::expect_identical(alloc_dt$weights, w_copy)
  testthat::expect_identical(alloc_dt$fallback, fb_copy)
  testthat::expect_equal(sum(gn_dt$crop_npp_n_t), sum(npp$crop_npp_n_t))

  # Restricted provenance propagates from either npp or allocation$weights.
  npp_r <- whep::whep_carry_access(
    dplyr::mutate(npp, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  alloc_r <- alloc
  alloc_r$weights <- whep::whep_carry_access(
    dplyr::mutate(alloc$weights, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_grid_npp(npp_r, alloc)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_grid_npp(npp, alloc_r)),
    "restricted"
  )

  # .nbd_alloc_from_layer: year deduplication, permutation, data.table regime_areas,
  # and invalid year rejection.
  inputs <- .ca_engine_inputs()
  fodder <- .ca_fodder_patterns()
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
  layer_2010 <- suppressMessages(suppressWarnings(
    whep:::.sci_engine_crops(2010L, supp_pol, inputs)
  ))
  layer_2yr <- dplyr::bind_rows(
    dplyr::mutate(layer_2010, year = 2009L),
    layer_2010
  )
  cp_2yr <- dplyr::bind_rows(
    dplyr::mutate(cp_pol, year = 2009L),
    cp_pol
  )
  a_ord <- whep:::.nbd_alloc_from_layer(
    c(2009L, 2010L),
    cp_2yr,
    layer_2yr,
    fodder_patterns = fodder
  )
  a_perm <- whep:::.nbd_alloc_from_layer(
    c(2010L, 2009L, 2010L),
    cp_2yr,
    layer_2yr,
    fodder_patterns = fodder
  )
  testthat::expect_identical(a_ord, a_perm)

  layer_dt <- data.table::as.data.table(layer_2010)
  layer_copy <- data.table::copy(layer_dt)
  a_dt <- whep:::.nbd_alloc_from_layer(
    2010L,
    cp_pol,
    layer_dt,
    fodder_patterns = fodder
  )
  testthat::expect_s3_class(a_dt$weights, "tbl_df")
  testthat::expect_null(attr(a_dt$weights, ".internal.selfref"))
  testthat::expect_null(attr(a_dt$fallback, ".internal.selfref"))
  testthat::expect_identical(layer_dt, layer_copy)

  for (bad_yr in list(NA_integer_, "2010", 2010.5, Inf)) {
    testthat::expect_error(
      whep:::.nbd_alloc_from_layer(
        bad_yr,
        cp_pol,
        layer_2010,
        fodder_patterns = fodder
      ),
      class = "whep_crop_allocation_year"
    )
  }
})

testthat::test_that(".nbd_drop_uncelled_fert and .nbd_drop_uncelled_manure conserve mass and handle NULL/provenance", {
  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2010L, "ESP-1800-2025", 2511L,          "ha",  500,
    2010L, "ISL-1800-2025", 2511L,          "ha",  10,
    2010L, "MLT-1800-2025", 2511L,          "ha",  5
  )
  cropland_ha <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    cropland_ha = 400
  )
  fert <- tibble::tribble(
    ~Year, ~`Area Code`, ~Element,           ~Item,                         ~Value,
    2010L, 203L,         "Agricultural Use", "Nutrient nitrogen N (total)", 1000,
    2010L, 99L,          "Agricultural Use", "Nutrient nitrogen N (total)", 15,
    2010L, 134L,         "Agricultural Use", "Nutrient nitrogen N (total)", 25
  )
  coello <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~kg_n_ha,
    2010L, "ESP-1800-2025", 2511L,          80,
    2010L, "ISL-1800-2025", 2511L,          80,
    2010L, "MLT-1800-2025", 2511L,          80
  )

  # Conservation: kept + removed == total, share_of_global sums to removed/total.
  f_res <- whep:::.nbd_drop_uncelled_fert(
    fert,
    primary,
    cropland_ha = cropland_ha,
    action = "drop",
    coello_rates = coello
  )
  testthat::expect_equal(
    sum(f_res$fertilizer$Value) + sum(f_res$removed$synthetic_n_t),
    sum(fert$Value)
  )
  testthat::expect_equal(
    sum(f_res$removed$share_of_global),
    sum(f_res$removed$synthetic_n_t) / sum(fert$Value)
  )
  testthat::expect_setequal(
    f_res$removed$polity_code,
    c("ISL-1800-2025", "MLT-1800-2025")
  )

  # NULL primary_prod returns inputs untouched; invalid action aborts.
  null_p <- whep:::.nbd_drop_uncelled_fert(fert, NULL, cropland_ha)
  testthat::expect_identical(null_p$fertilizer, fert)
  testthat::expect_null(null_p$removed)
  testthat::expect_error(
    whep:::.nbd_drop_uncelled_fert(
      fert,
      primary,
      cropland_ha = cropland_ha,
      action = "warn",
      coello_rates = coello
    ),
    "action"
  )

  # Manure conservation and NULL guards.
  manure <- tibble::tribble(
    ~Year, ~`Area Code`, ~Source,      ~Item,         ~Element,                              ~Value,
    2010L, 203L,         "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 200000,
    2010L, 99L,          "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 5000,
    2010L, 134L,         "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 15000
  )
  m_res <- whep:::.nbd_drop_uncelled_manure(
    manure,
    primary,
    cropland_ha,
    "drop"
  )
  testthat::expect_equal(
    sum(m_res$manure$Value) / 1000 + sum(m_res$removed$manure_applied_n_t),
    sum(manure$Value) / 1000
  )
  testthat::expect_equal(
    sum(m_res$removed$share_of_global),
    sum(m_res$removed$manure_applied_n_t) / (sum(manure$Value) / 1000)
  )
  null_m <- whep:::.nbd_drop_uncelled_manure(manure, primary, NULL)
  testthat::expect_identical(null_m$manure, manure)
  testthat::expect_null(null_m$removed)

  # Restricted provenance on fertilizer / manure propagates onto outputs.
  fert_r <- whep::whep_carry_access(
    dplyr::mutate(fert, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  f_res_r <- whep:::.nbd_drop_uncelled_fert(
    fert_r,
    primary,
    cropland_ha = cropland_ha,
    action = "drop",
    coello_rates = coello
  )
  testthat::expect_identical(
    whep::whep_data_access(f_res_r$fertilizer),
    "restricted"
  )
  man_r <- whep::whep_carry_access(
    dplyr::mutate(manure, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  m_res_r <- whep:::.nbd_drop_uncelled_manure(
    man_r,
    primary,
    cropland_ha,
    "drop"
  )
  testthat::expect_identical(
    whep::whep_data_access(m_res_r$manure),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(m_res_r$removed),
    "restricted"
  )
})

testthat::test_that(".nbd_reporting_areas, pre-1961/pre-1950 helpers, and env policy parsers handle edge cases and provenance", {
  # Positive finite filter, area_code & polity_code support, dedup, permutation.
  prod_edge <- tibble::tribble(
    ~year, ~polity_code,    ~value,
    2010L, "ESP-1800-2025", 0,
    2010L, "ESP-1800-2025", -10,
    2010L, "ESP-1800-2025", NA_real_,
    2010L, "ESP-1800-2025", NaN,
    2010L, "ESP-1800-2025", Inf,
    2010L, "FRA-1962-2025", 100,
    2010L, "FRA-1962-2025", 50
  )
  fert_raw <- tibble::tribble(
    ~Year, ~`Area Code`, ~Element,           ~Item,                         ~Value,
    2010L, 203L,         "Agricultural Use", "Nutrient nitrogen N (total)", 100,
    2010L, 99L,          "Agricultural Use", "Nutrient nitrogen N (total)", 0
  )
  areas <- whep:::.nbd_reporting_areas(prod_edge, fert_raw)
  areas_rev <- whep:::.nbd_reporting_areas(
    prod_edge[rev(seq_len(nrow(prod_edge))), ],
    fert_raw[rev(seq_len(nrow(fert_raw))), ]
  )
  testthat::expect_identical(areas, areas_rev)
  testthat::expect_identical(areas, sort(unique(areas)))
  testthat::expect_true(203L %in% areas)
  testthat::expect_false(99L %in% areas)

  # NULL / 0-row / area_code-keyed inputs and unknown polity codes.
  testthat::expect_identical(whep:::.nbd_reporting_areas(NULL, NULL), integer())
  testthat::expect_identical(
    whep:::.nbd_reporting_areas(prod_edge[0L, ], fert_raw[0L, ]),
    integer()
  )
  prod_ac <- tibble::tibble(
    year = 2010L,
    area_code = c(203L, 68L),
    value = c(5, 0)
  )
  testthat::expect_identical(whep:::.nbd_positive_prod_areas(prod_ac), 203L)
  testthat::expect_identical(
    whep:::.nbd_polity_to_area_codes(character()),
    integer()
  )
  testthat::expect_identical(
    whep:::.nbd_polity_to_area_codes("NO-SUCH-POLITY"),
    integer()
  )

  # .nbd_driver_fertilizer: mocked pin read when raw=NULL, plus restricted access.
  raw_f <- tibble::tibble(
    Year = c(1961L:1965L, 2010L),
    `Area Code` = 203L,
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = c(rep(15.6e6, 5L), 1.0e6)
  )
  pin_log <- new.env(parent = emptyenv())
  pin_log$alias <- NULL
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      pin_log$alias <- alias
      raw_f
    },
    .package = "whep"
  )
  from_pin <- whep:::.nbd_driver_fertilizer(2010L, "none")
  testthat::expect_identical(pin_log$alias, "faostat-fertilizer-nutrients")
  testthat::expect_equal(nrow(from_pin), 1L)

  raw_r <- whep::whep_carry_access(
    dplyr::mutate(raw_f, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_driver_fertilizer(
      2010L,
      "none",
      raw = raw_r
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.nbd_driver_fertilizer(1955L, "smil_2001", raw = raw_r)
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.nbd_driver_fertilizer(1900L, "smil_2001", raw = raw_r)
    ),
    "restricted"
  )
  testthat::expect_error(
    whep:::.nbd_driver_fertilizer(2010L, "bogus", raw = raw_f),
    "pre1961_synth"
  )

  # .nbd_fertilizer_for_balance leaves post-1912, non-zero, empty, and NULL intact.
  pre_hb <- tibble::tibble(
    method_synthetic_n = "zero_pre_haber_bosch",
    synthetic_n_t = 0
  )
  testthat::expect_identical(
    whep:::.nbd_fertilizer_for_balance(pre_hb, "smil_2001", 1913L),
    pre_hb
  )
  testthat::expect_identical(
    whep:::.nbd_fertilizer_for_balance(pre_hb[0L, ], "smil_2001", 1900L),
    pre_hb[0L, ]
  )
  testthat::expect_null(
    whep:::.nbd_fertilizer_for_balance(NULL, "smil_2001", 1900L)
  )
  nonzero_pre <- dplyr::mutate(pre_hb, synthetic_n_t = 1)
  testthat::expect_identical(
    whep:::.nbd_fertilizer_for_balance(nonzero_pre, "smil_2001", 1900L),
    nonzero_pre
  )

  # .nbd_build_total_population propagates restricted hyde provenance and checks args.
  cp_pop <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    -3.75, 40.25, "ESP-1800-2025", 1.0
  )
  hyde_r <- whep::whep_carry_access(
    tibble::tribble(
      ~lon,  ~lat,  ~year, ~popc, ~data_access,
      -3.75, 40.25, 1950L, 1000,  "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  wpp <- tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1800-2025",
    population = 28e6
  )
  pop_out <- whep:::.nbd_build_total_population(
    1950L,
    cp_pop,
    pop_source = "wpp",
    data = list(wpp = wpp, hyde = hyde_r)
  )
  testthat::expect_identical(whep::whep_data_access(pop_out), "restricted")
  testthat::expect_error(
    whep:::.nbd_build_total_population(1950L, cp_pop, pop_source = "bad"),
    "pop_source"
  )
  testthat::expect_error(
    whep:::.nbd_build_total_population(
      1950L,
      cp_pop,
      uncovered_polities = "ignore"
    ),
    "uncovered_polities"
  )

  # Env-var default readers respect withr::local_envvar() and whitespace trimming.
  withr::local_envvar(
    WHEP_NBD_SHARED_RATIO = "  shared_from_carbon  ",
    WHEP_NBD_PRE1961_SYNTH = " smil_2001 ",
    WHEP_NBD_PRE1950_POP = " historical_panel ",
    WHEP_NBD_UNCOVERED_RATIO = " abort ",
    WHEP_NBD_LEACHING = " image_gnm "
  )
  testthat::expect_identical(
    whep:::.nbd_regime_ratio_policy(),
    "shared_from_carbon"
  )
  testthat::expect_identical(whep:::.nbd_pre1961_synth_policy(), "smil_2001")
  testthat::expect_identical(
    whep:::.nbd_pre1950_pop_policy(),
    "historical_panel"
  )
  testthat::expect_identical(whep:::.nbd_uncovered_ratio_policy(), "abort")
  testthat::expect_identical(whep:::.nbd_leaching_method(), "image_gnm")
})

testthat::test_that(".nbd_carbon_ratio_cells, .nbd_build_shared_regime_ratio, and .nbd_slice_regime_ratio invariants hold", {
  # Coordinate rounding to 2 decimals coalesces duplicates and drops 0/NA totals;
  # data.table input is not mutated and returns clean tibble.
  crops_dt <- data.table::data.table(
    lon = c(0.251, 0.249, 1.00, 2.00),
    lat = c(40.251, 40.249, 41.00, 42.00),
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    rainfed_ha = c(30, 20, 0, NA_real_),
    irrigated_ha = c(5, 10, 0, NA_real_)
  )
  crops_copy <- data.table::copy(crops_dt)
  testthat::local_mocked_bindings(
    .sci_engine_crops = function(year, country_grid, engine_inputs = NULL) {
      crops_dt
    },
    .package = "whep"
  )
  rc <- whep:::.nbd_carbon_ratio_cells(2010L, NULL)
  testthat::expect_s3_class(rc, "tbl_df")
  testthat::expect_null(attr(rc, ".internal.selfref"))
  testthat::expect_identical(crops_dt, crops_copy)
  testthat::expect_identical(nrow(rc), 1L)
  testthat::expect_equal(rc$lon, 0.25)
  testthat::expect_equal(rc$lat, 40.25)
  testthat::expect_equal(rc$rainfed_ha, 50)
  testthat::expect_equal(rc$irrigated_ha, 15)

  # Legacy area_code is converted onto polity_code and 0-row/NULL yields empty schema.
  testthat::with_mocked_bindings(
    .sci_engine_crops = function(year, country_grid, engine_inputs = NULL) {
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        area_code = 203L,
        item_prod_code = 15L,
        year = 2010L,
        rainfed_ha = 40,
        irrigated_ha = 10
      )
    },
    .package = "whep",
    {
      rc_leg <- whep:::.nbd_carbon_ratio_cells(2010L, NULL)
      testthat::expect_identical(rc_leg$polity_code, "ESP-1800-2025")
      testthat::expect_false("area_code" %in% names(rc_leg))
    }
  )
  testthat::with_mocked_bindings(
    .sci_engine_crops = function(year, country_grid, engine_inputs = NULL) {
      NULL
    },
    .package = "whep",
    {
      rc_empty <- whep:::.nbd_carbon_ratio_cells(2010L, NULL)
      testthat::expect_identical(nrow(rc_empty), 0L)
      testthat::expect_identical(
        names(rc_empty),
        c(
          "lon",
          "lat",
          "polity_code",
          "item_prod_code",
          "year",
          "rainfed_ha",
          "irrigated_ha"
        )
      )
    }
  )

  # .nbd_build_shared_regime_ratio: permutation invariance, empty-year skip,
  # all-empty schema, and caller-provided cache reuse.
  shared_cache <- new.env(parent = emptyenv())
  seen <- new.env(parent = emptyenv())
  seen$caches <- list()
  testthat::local_mocked_bindings(
    .sci_engine_crops = function(year, country_grid, engine_inputs = NULL) {
      if (as.integer(year) == 2008L) {
        return(NULL)
      }
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        item_prod_code = 15L,
        year = as.integer(year),
        rainfed_ha = 50,
        irrigated_ha = 10
      )
    },
    build_regime_yield_ratio = function(cells, data = NULL, ...) {
      seen$caches[[length(seen$caches) + 1L]] <- data$cache
      dplyr::distinct(
        cells,
        .data$lon,
        .data$lat,
        .data$polity_code,
        .data$item_prod_code,
        .data$year
      ) |>
        dplyr::mutate(ratio_unbounded = 1.5)
    },
    .package = "whep"
  )
  grid_min <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1
  )
  rr_a <- whep:::.nbd_build_shared_regime_ratio(
    c(2008L, 2009L, 2010L),
    country_grid = grid_min,
    ratio_data = list(cache = shared_cache)
  )
  rr_b <- whep:::.nbd_build_shared_regime_ratio(
    c(2010L, 2009L, 2008L, 2010L),
    country_grid = grid_min,
    ratio_data = list(cache = shared_cache)
  )
  testthat::expect_identical(rr_a, rr_b)
  testthat::expect_identical(sort(unique(rr_a$year)), c(2009L, 2010L))
  testthat::expect_true(all(vapply(
    seen$caches,
    \(e) identical(e, shared_cache),
    logical(1L)
  )))

  rr_all_empty <- whep:::.nbd_build_shared_regime_ratio(
    2008L,
    country_grid = grid_min
  )
  testthat::expect_identical(rr_all_empty, whep:::.nbd_empty_regime_ratio())

  # .nbd_slice_regime_ratio: absent year, no year column, restricted provenance.
  rr_r <- whep::whep_carry_access(
    dplyr::mutate(rr_a, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  sliced_2010 <- whep:::.nbd_slice_regime_ratio(rr_r, 2010L)
  testthat::expect_identical(whep::whep_data_access(sliced_2010), "restricted")
  testthat::expect_identical(unique(sliced_2010$year), 2010L)
  testthat::expect_identical(
    nrow(whep:::.nbd_slice_regime_ratio(rr_r, 2020L)),
    0L
  )
  no_yr <- dplyr::select(rr_r, -"year")
  testthat::expect_identical(
    whep:::.nbd_slice_regime_ratio(no_yr, 2010L),
    no_yr
  )
})

testthat::test_that("continuous carbon cache, prebuilt loaders, and year parsing edge cases hold", {
  # .nbd_parse_years idempotency & permutation invariance; spinup_years = 0L.
  yrs <- whep:::.nbd_parse_years("2010, 1961 : 1963, 1962 - 1964")
  testthat::expect_identical(whep:::.nbd_parse_years(yrs), yrs)
  testthat::expect_identical(
    whep:::.nbd_parse_years("1964,1961"),
    whep:::.nbd_parse_years("1961,1964")
  )
  plan_zero <- whep:::.nbd_carbon_march_plan(
    1961:1963,
    spinup_years = 0L,
    mode = "continuous"
  )
  testthat::expect_identical(plan_zero$spinup_start, 1961L)
  testthat::expect_identical(plan_zero$march_years, 1961L:1963L)
  plan_roll0 <- whep:::.nbd_carbon_march_plan(
    1961:1962,
    spinup_years = 0L,
    mode = "rolling_30yr"
  )
  testthat::expect_identical(plan_roll0$runs[[1L]]$march_years, 1961L)
  testthat::expect_identical(plan_roll0$runs[[2L]]$march_years, 1962L)
  for (bad_sp in list(NA_real_, Inf, 1.5, c(1L, 2L), "30")) {
    testthat::expect_error(
      whep:::.nbd_carbon_march_plan(2010L, spinup_years = bad_sp),
      "spinup_years"
    )
  }

  # .nbd_ensure_continuous_carbon: single-year JSON reuse, span extension,
  # parameter mismatch checks, data.table builder output, and arg validation.
  root <- withr::local_tempdir()
  tree <- list(
    sha = strrep("a", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  state <- new.env(parent = emptyenv())
  state$calls <- 0L
  testthat::local_mocked_bindings(
    build_carbon_balance = function(resolution, years, method_grazing, ...) {
      state$calls <- state$calls + 1L
      dt <- data.table::data.table(
        polity_code = "ESP-1800-2025",
        year = as.integer(years),
        land_use = "cropland",
        son_change_kgn_ha = as.numeric(state$calls),
        area_ha = 100
      )
      if (identical(resolution, "grid")) {
        dt[, lon := 0.25]
        dt[, lat := 40.25]
      }
      dt
    },
    .package = "whep"
  )

  one_dir <- file.path(root, "single_year")
  r1 <- whep:::.nbd_ensure_continuous_carbon(
    2010L,
    one_dir,
    whep_state = tree
  )
  r2 <- whep:::.nbd_ensure_continuous_carbon(
    2010L,
    one_dir,
    whep_state = tree
  )
  testthat::expect_false(r1$reused)
  testthat::expect_true(r2$reused)
  testthat::expect_identical(state$calls, 1L)

  # Extending span with identical spinup_start rebuilds cleanly (no mismatch).
  ext_dir <- file.path(root, "extend_span")
  e1 <- whep:::.nbd_ensure_continuous_carbon(
    1961:1962,
    ext_dir,
    whep_state = tree
  )
  e2 <- whep:::.nbd_ensure_continuous_carbon(
    1961:1964,
    ext_dir,
    whep_state = tree
  )
  testthat::expect_false(e1$reused)
  testthat::expect_false(e2$reused)
  testthat::expect_true(all(file.exists(
    file.path(ext_dir, paste0("year=", 1961:1964, ".parquet"))
  )))

  # Changing method_grazing, resolution, or uncovered_ratio aborts mismatch.
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      1961:1964,
      ext_dir,
      method_grazing = "faostat",
      whep_state = tree
    ),
    class = "whep_nbd_carbon_cache_mismatch"
  )
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      1961:1964,
      ext_dir,
      resolution = "polity",
      whep_state = tree
    ),
    class = "whep_nbd_carbon_cache_mismatch"
  )
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      1961:1964,
      ext_dir,
      uncovered_ratio = "abort",
      whep_state = tree
    ),
    class = "whep_nbd_carbon_cache_mismatch"
  )

  # Invalid carbon_dir, force, resolution, and unexpected builder return types.
  for (bad_dir in list("", NA_character_, c("a", "b"), 123)) {
    testthat::expect_error(
      whep:::.nbd_ensure_continuous_carbon(2010L, bad_dir, whep_state = tree),
      "carbon_dir"
    )
  }
  for (bad_force in list(NA, c(TRUE, FALSE), 1)) {
    testthat::expect_error(
      whep:::.nbd_ensure_continuous_carbon(
        2010L,
        one_dir,
        force = bad_force,
        whep_state = tree
      ),
      "force"
    )
  }
  testthat::expect_error(
    whep:::.nbd_ensure_continuous_carbon(
      2010L,
      one_dir,
      resolution = "country",
      whep_state = tree
    ),
    "resolution"
  )
  testthat::with_mocked_bindings(
    build_carbon_balance = function(...) NULL,
    .package = "whep",
    {
      testthat::expect_error(
        whep:::.nbd_ensure_continuous_carbon(
          2010L,
          file.path(root, "null_cb"),
          whep_state = tree
        ),
        "Unexpected return type"
      )
      testthat::expect_error(
        whep:::.nbd_build_carbon_year(2010L, mode = "rolling_30yr"),
        "Unexpected return type"
      )
    }
  )

  # .nbd_clear_carbon_cache is safe on missing dirs and preserves unrelated files.
  testthat::expect_null(
    whep:::.nbd_clear_carbon_cache(file.path(root, "does_not_exist"))
  )
  keep_file <- file.path(one_dir, "notes.txt")
  writeLines("keep", keep_file)
  writeLines("tmp", file.path(one_dir, "year=2010.parquet.tmp"))
  whep:::.nbd_clear_carbon_cache(one_dir)
  testthat::expect_true(file.exists(keep_file))
  testthat::expect_false(file.exists(file.path(one_dir, "year=2010.parquet")))
  testthat::expect_false(
    file.exists(file.path(one_dir, "year=2010.parquet.tmp"))
  )
  testthat::expect_false(
    file.exists(file.path(one_dir, "carbon_march_meta.json"))
  )

  # Prebuilt multi-file Hive, trailing slash, case-insensitive ext, restricted RDS,
  # double year parquet, flat dir file addition, and Hive year mismatch guard.
  hive_multi <- file.path(root, "hive_multi")
  dir.create(file.path(hive_multi, "year=2010"), recursive = TRUE)
  p1 <- file.path(hive_multi, "year=2010", "part1.PARQUET")
  p2 <- file.path(hive_multi, "year=2010", "part2.parquet")
  arrow::write_parquet(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      land_use = "cropland",
      son_change_kgn_ha = 1,
      area_ha = 100
    ),
    p1
  )
  arrow::write_parquet(
    tibble::tibble(
      lon = 0.75,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      land_use = "cropland",
      son_change_kgn_ha = 2,
      area_ha = 50
    ),
    p2
  )
  testthat::expect_identical(
    whep:::.nbd_prebuilt_carbon_sha256(hive_multi),
    "per_year"
  )
  sha_a <- whep:::.nbd_prebuilt_carbon_sha256(hive_multi, 2010L)
  sha_slash <- whep:::.nbd_prebuilt_carbon_sha256(
    paste0(hive_multi, "/"),
    2010L
  )
  testthat::expect_identical(sha_a, sha_slash)
  hive_tbl <- whep:::.nbd_read_prebuilt_carbon(hive_multi, 2010L, "grid")
  testthat::expect_identical(nrow(hive_tbl), 2L)
  testthat::expect_equal(sum(hive_tbl$area_ha), 150)

  # Modifying part2 changes the per-year SHA-256.
  arrow::write_parquet(
    tibble::tibble(
      lon = 0.75,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      land_use = "cropland",
      son_change_kgn_ha = 9,
      area_ha = 50
    ),
    p2
  )
  testthat::expect_false(identical(
    sha_a,
    whep:::.nbd_prebuilt_carbon_sha256(hive_multi, 2010L)
  ))

  # Single restricted RDS file preserves restricted provenance; double year parquet works.
  rds_r <- file.path(root, "single_restricted.RDS")
  tbl_r <- whep::whep_carry_access(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = 2010L,
      land_use = "cropland",
      son_change_kgn_ha = 1.5,
      area_ha = 100,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  saveRDS(tbl_r, rds_r)
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_read_prebuilt_carbon(
      rds_r,
      2010L,
      "grid"
    )),
    "restricted"
  )
  pq_dbl <- file.path(root, "double_year.parquet")
  arrow::write_parquet(dplyr::mutate(tbl_r, year = 2010.0), pq_dbl)
  testthat::expect_identical(
    nrow(whep:::.nbd_read_prebuilt_carbon(pq_dbl, 2010L, "grid")),
    1L
  )

  # Hive folder year=2010 whose internal parquet year disagrees (2009) aborts.
  hive_bad <- file.path(root, "hive_bad")
  dir.create(file.path(hive_bad, "year=2010"), recursive = TRUE)
  arrow::write_parquet(
    dplyr::mutate(tbl_r, year = 2009L),
    file.path(hive_bad, "year=2010", "part.parquet")
  )
  testthat::expect_error(
    whep:::.nbd_read_prebuilt_carbon(hive_bad, 2010L, "grid"),
    class = "whep_nbd_prebuilt_carbon"
  )

  # Invalid path and invalid year inputs abort with whep_nbd_prebuilt_carbon.
  for (bad_p in list(NULL, "", NA_character_, c("a", "b"), 123)) {
    testthat::expect_error(
      whep:::.nbd_prebuilt_check_path(bad_p),
      class = "whep_nbd_prebuilt_carbon"
    )
  }
  for (bad_y in list(NULL, NA, character(), c(2010L, 2011L), "abc")) {
    testthat::expect_error(
      whep:::.nbd_prebuilt_year(bad_y),
      class = "whep_nbd_prebuilt_carbon"
    )
  }
})

testthat::test_that("retained pool validation, march identity sensitivity, git state, isolated execution, and exceedance invariants hold", {
  # .nbd_check_retained_pool rejects NA, NaN, Inf, -Inf, negative, non-numeric,
  # and non-df; accepts 0-row schema and 0; preserves restricted provenance.
  for (bad_val in list(NA_real_, NaN, Inf, -Inf, -0.01, "5")) {
    bad_pool <- tibble::tibble(
      polity_code = "ESP-1800-2025",
      retained_profile_n_t = bad_val
    )
    testthat::expect_error(
      whep:::.nbd_check_retained_pool(bad_pool, "test"),
      class = "whep_nbd_retained_pool_invalid"
    )
  }
  testthat::expect_error(
    whep:::.nbd_check_retained_pool(list(retained_profile_n_t = 1), "test"),
    class = "whep_nbd_retained_pool_invalid"
  )
  zero_pool <- tibble::tibble(
    polity_code = character(),
    retained_profile_n_t = numeric()
  )
  testthat::expect_identical(
    nrow(whep:::.nbd_check_retained_pool(zero_pool, "test")),
    0L
  )
  pool_r <- whep::whep_carry_access(
    tibble::tibble(
      polity_code = "ESP-1800-2025",
      retained_profile_n_t = 0,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_check_retained_pool(pool_r, "test")),
    "restricted"
  )

  # .nbd_driver_march_identity: idempotency, option sensitivity, and guards.
  tree <- list(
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
  id_base <- whep:::.nbd_driver_march_identity(base_cfg, whep_state = tree)
  testthat::expect_identical(
    id_base,
    whep:::.nbd_driver_march_identity(base_cfg, whep_state = tree)
  )
  tweaks <- list(
    list(unsupported_fertilizer = "abort"),
    list(human_n_basis = "urban"),
    list(manure_method = "faostat"),
    list(cell_support = "constant"),
    list(component_policy = "abort"),
    list(skip_heavy = TRUE),
    list(
      loss_methods = utils::modifyList(
        base_cfg$loss_methods,
        list(nh3 = "emep")
      )
    ),
    list(
      loss_methods = utils::modifyList(
        base_cfg$loss_methods,
        list(n2o = "ipcc2006")
      )
    ),
    list(
      loss_methods = utils::modifyList(
        base_cfg$loss_methods,
        list(leaching = "image_gnm")
      )
    ),
    list(
      loss_methods = utils::modifyList(
        base_cfg$loss_methods,
        list(regime = "none")
      )
    )
  )
  for (tw in tweaks) {
    id_tw <- whep:::.nbd_driver_march_identity(
      utils::modifyList(base_cfg, tw),
      whep_state = tree
    )
    testthat::expect_false(identical(id_base, id_tw))
  }
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(
        base_cfg,
        list(carbon_source = "built", carbon_mode = "prebuilt")
      ),
      whep_state = tree
    ),
    "conflicts"
  )
  for (bad_sp in list(Inf, 1931.5, c(1931L, 1932L))) {
    testthat::expect_error(
      whep:::.nbd_driver_march_identity(
        utils::modifyList(base_cfg, list(carbon_spinup_start = bad_sp)),
        whep_state = tree
      ),
      "carbon_spinup_start"
    )
  }
  for (bad_sha in list(strrep("A", 64L), strrep("a", 63L), "per_month")) {
    testthat::expect_error(
      whep:::.nbd_validate_prebuilt_sha(bad_sha),
      class = "whep_nbd_prebuilt_carbon"
    )
  }

  # .nbd_out_path_for_year: case-insensitive .RDS, multi placeholder, non-char.
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year("/tmp/out.RDS", 2010L, multi_year = TRUE),
    "/tmp/out_2010.RDS"
  )
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year(
      "/tmp/{year}/nbd_{year}.rds",
      2010L,
      multi_year = TRUE
    ),
    "/tmp/2010/nbd_2010.rds"
  )
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year(NULL, 2010L, multi_year = TRUE),
    ""
  )
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year(
      c("a.rds", "b.rds"),
      2010L,
      multi_year = TRUE
    ),
    ""
  )

  # .nbd_strip_cb_extracts preserves restricted provenance and data.table immutability.
  dt_ex <- data.table::data.table(a = 1L:3L)
  attr(dt_ex, ".cb_extracts") <- list(blob = 1L:5L)
  dt_st <- whep:::.nbd_strip_cb_extracts(dt_ex)
  testthat::expect_false(is.null(attr(dt_ex, ".cb_extracts")))
  testthat::expect_null(attr(dt_st, ".cb_extracts"))
  tbl_r_ex <- whep::whep_carry_access(
    tibble::tibble(year = 2010L, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  attr(tbl_r_ex, ".cb_extracts") <- list(blob = 1L)
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_strip_cb_extracts(tbl_r_ex)),
    "restricted"
  )

  # .nbd_primary_prod: deduplicates/sorts years and preserves restricted access.
  pp_in <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~value, ~data_access,
      2009L, "ESP-1800-2025", 10,     "restricted",
      2010L, "ESP-1800-2025", 20,     "restricted",
      2011L, "ESP-1800-2025", 30,     "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  attr(pp_in, ".cb_extracts") <- list(x = 1L)
  seen_yrs <- new.env(parent = emptyenv())
  seen_yrs$val <- NULL
  testthat::local_mocked_bindings(
    get_primary_production = function(years = NULL, ...) {
      seen_yrs$val <- years
      pp_in
    },
    .package = "whep"
  )
  pp_out <- whep:::.nbd_primary_prod(c(2011L, 2009L, 2011L))
  testthat::expect_identical(seen_yrs$val, c(2009L, 2011L))
  testthat::expect_identical(sort(unique(pp_out$year)), c(2009L, 2011L))
  testthat::expect_null(attr(pp_out, ".cb_extracts"))
  testthat::expect_identical(whep::whep_data_access(pp_out), "restricted")

  # .nbd_exceedance_totals: permutation, 0-row, all-NA, Inf, and restricted access.
  exc <- tibble::tribble(
    ~actual_n_t, ~critical_n_t, ~exceedance_n_t,
    1.5e6,       0.5e6,         1.0e6,
    2.5e6,       1.5e6,         1.0e6
  )
  t1 <- whep:::.nbd_exceedance_totals(exc)
  t2 <- whep:::.nbd_exceedance_totals(exc[rev(seq_len(nrow(exc))), ])
  testthat::expect_identical(t1, t2)
  testthat::expect_equal(t1$actual_n_t, 4.0)
  testthat::expect_equal(t1$exceedance_n_t, 2.0)

  t_zero <- whep:::.nbd_exceedance_totals(exc[0L, ])
  testthat::expect_identical(nrow(t_zero), 1L)
  testthat::expect_equal(t_zero$actual_n_t, 0)
  t_na <- whep:::.nbd_exceedance_totals(
    tibble::tibble(actual_n_t = c(NA_real_, NA_real_))
  )
  testthat::expect_equal(t_na$actual_n_t, 0)
  t_inf <- whep:::.nbd_exceedance_totals(
    tibble::tibble(actual_n_t = c(1e6, Inf))
  )
  testthat::expect_true(is.infinite(t_inf$actual_n_t))

  exc_r <- whep::whep_carry_access(
    dplyr::mutate(exc, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_exceedance_totals(exc_r)),
    "restricted"
  )

  # .nbd_whep_state detects deleted tracked R/ file and modified inst/scripts/.
  if (nzchar(Sys.which("git"))) {
    repo <- withr::local_tempdir()
    git <- \(...) {
      system2("git", c("-C", shQuote(repo), ...), stdout = TRUE, stderr = TRUE)
    }
    git("init", "-q")
    git("config", "user.email", "t@example.org")
    git("config", "user.name", "t")
    dir.create(file.path(repo, "R"))
    dir.create(file.path(repo, "inst", "scripts"), recursive = TRUE)
    writeLines("x <- 1", file.path(repo, "R", "a.R"))
    writeLines("y <- 1", file.path(repo, "inst", "scripts", "s.R"))
    git("add", "-A")
    git("commit", "-q", "-m", "init")
    unlink(file.path(repo, "R", "a.R"))
    st1 <- whep:::.nbd_whep_state(repo)
    st2 <- whep:::.nbd_whep_state(repo)
    testthat::expect_false(st1$clean)
    testthat::expect_identical(st1$dirty_paths, "R/a.R")
    testthat::expect_identical(st1$diff_sha256, st2$diff_sha256)
    git("checkout", "--", "R/a.R")
    writeLines("y <- 2", file.path(repo, "inst", "scripts", "s.R"))
    st_s <- whep:::.nbd_whep_state(repo)
    testthat::expect_false(st_s$clean)
    testthat::expect_identical(st_s$dirty_paths, "inst/scripts/s.R")
  }

  # .nbd_run_isolated preserves restricted provenance in-process and via callr.
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.nbd_run_isolated(
        function(x) x,
        args = list(x = exc_r),
        isolate = FALSE
      )
    ),
    "restricted"
  )
  outer_cnd <- rlang::error_cnd("whep_test_outer", message = "outer only")
  testthat::expect_error(
    whep:::.nbd_rethrow_callr(outer_cnd),
    class = "whep_test_outer"
  )
  testthat::skip_if_not_installed("callr")
  sub_r <- whep:::.nbd_run_isolated(
    function(x) x,
    args = list(x = exc_r),
    isolate = TRUE
  )
  testthat::expect_identical(whep::whep_data_access(sub_r), "restricted")
})

testthat::test_that("offline driver orchestration preserves N mass balance, idempotent cache reuse, and schema", {
  testthat::skip_if_not_installed("pointblank")
  root <- withr::local_tempdir()
  tree <- list(
    sha = strrep("9", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  cfg <- list(
    resolution = "grid",
    loss_methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE
  )
  id <- whep:::.nbd_driver_march_identity(cfg, whep_state = tree)

  ag <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~land_use,  ~area_ha,
    0.25, 50.25, "ESP-1975-2025", 2010L, "cropland", 100,
    0.25, 50.25, "ESP-1975-2025", 2011L, "cropland", 100
  )
  crop_ha <- whep:::.nbd_cropland_ha(ag)
  testthat::expect_equal(sum(crop_ha$cropland_ha), 200)

  n_inputs <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,     ~n_input_t,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "synthetic",    80,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "manure_solid", 20,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2011L, "synthetic",    70,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2011L, "manure_solid", 30
  )
  npp <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~item_cbs_code, ~year,
    ~area_ha, ~product_dm_t, ~residue_dm_t, ~root_dm_t, ~residue_soil_dm_t,
    0.25, 50.25, "ESP-1975-2025", "15",            2511L,          2010L,
    100,      300,           150,           75,         75,
    0.25, 50.25, "ESP-1975-2025", "15",            2511L,          2011L,
    100,      320,           160,           80,         80
  )
  drv <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year,
    .data$fert_type
  ) |>
    dplyr::mutate(
      fert_type = whep:::.nb_loss_fert_type(.data$fert_type),
      moisture_regime = "wet"
    )
  leach_drv <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year
  ) |>
    dplyr::mutate(
      moisture_regime = "wet",
      climate = "ATL",
      irrig_cat = "Rainfed",
      land_use = "Cropland",
      cn_input = 15,
      tillage = "Tillage",
      som_share = 0.03,
      root_depth_cm = 100,
      soil_porosity = 0.45,
      drainage_mm = c(600, 300)
    )
  stage_rep <- whep:::.nbd_stage_row(
    "nitrogen_balance",
    "ok",
    0.1,
    1L,
    NA_character_
  )

  run_yr <- function(yr) {
    if (whep:::.nbd_driver_march_has_year(root, yr, id)) {
      return(NULL)
    }
    pool_in <- whep:::.nbd_read_retained_pool(
      root,
      yr,
      march_root = root,
      identity = id
    )
    bal_data <- whep:::.nbd_balance_data(
      list(
        npp_n_input = dplyr::filter(npp, .data$year == yr),
        n_balance_drivers = dplyr::filter(drv, .data$year == yr),
        n_balance_leaching_drivers = dplyr::filter(leach_drv, .data$year == yr)
      ),
      n_inputs = dplyr::filter(n_inputs, .data$year == yr),
      initial_retained_pool = pool_in
    )
    bal <- whep::build_nitrogen_balance(
      methods = cfg$loss_methods,
      data = bal_data
    )
    whep:::.nbd_write_retained_pool(root, yr, bal)
    whep:::.nbd_write_march_year(root, yr, bal, stage_rep, id)
    bal
  }

  out_2010 <- run_yr(2010L)
  out_2011 <- run_yr(2011L)
  # Idempotent rerun skips both years cleanly.
  testthat::expect_null(run_yr(2010L))
  testthat::expect_null(run_yr(2011L))

  both <- dplyr::bind_rows(out_2010, out_2011)
  pointblank::expect_col_exists(
    both,
    c("year", "n_input_std_t", "surplus_t", "no3_n_t", "retained_profile_n_t")
  )
  pointblank::expect_col_vals_not_null(both, c("n_input_std_t", "no3_n_t"))
  testthat::expect_equal(both$n_input_std_t, c(100, 100), tolerance = 1e-12)
  testthat::expect_equal(
    both$surplus_t + both$retained_carried_in_n_t,
    both$no3_n_t + both$denitrification_n_t + both$retained_profile_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_2011$retained_carried_in_n_t,
    out_2010$retained_profile_n_t,
    tolerance = 1e-12
  )
})

# -- Mechanical bug regressions (from #2189 invariant audit) ------------------

testthat::test_that(".nbd_polity_to_area_codes ignores NA and uncelled drop requires positive cropland_ha", {
  testthat::expect_identical(
    whep:::.nbd_polity_to_area_codes(NA_character_),
    integer()
  )
  testthat::expect_identical(
    whep:::.nbd_polity_to_area_codes(c(NA_character_, "ESP-1800-2025")),
    203L
  )
  testthat::expect_identical(
    whep:::.nbd_reporting_areas(
      tibble::tibble(year = 2010L, polity_code = NA_character_, value = 500),
      NULL
    ),
    integer()
  )

  ag <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,    ~year, ~land_use,  ~area_ha,
    0.25,   40.25, "ESP-1800-2025", 2010L, "cropland", 400,
    -21.75, 64.25, "ISL-1800-2025", 2010L, "cropland", 0,
    14.25,  35.75, "MLT-1800-2025", 2010L, "cropland", NA_real_,
    2.25,   46.25, "FRA-1919-2025", 2010L, "cropland", Inf
  )
  ch <- whep:::.nbd_cropland_ha(ag)
  prim <- tibble::tibble(
    year = 2010L,
    polity_code = c(
      "ESP-1800-2025",
      "ISL-1800-2025",
      "MLT-1800-2025",
      "FRA-1919-2025"
    ),
    item_cbs_code = 2511L,
    unit = "ha",
    value = c(500, 10, 10, 20)
  )
  fert <- tibble::tribble(
    ~Year, ~`Area Code`, ~Element,           ~Item,                         ~Value,
    2010L, 203L,         "Agricultural Use", "Nutrient nitrogen N (total)", 1000,
    2010L, 99L,          "Agricultural Use", "Nutrient nitrogen N (total)", 15,
    2010L, 134L,         "Agricultural Use", "Nutrient nitrogen N (total)", 20,
    2010L, 68L,          "Agricultural Use", "Nutrient nitrogen N (total)", 30
  )
  coello <- tibble::tibble(
    year = 2010L,
    polity_code = prim$polity_code,
    item_cbs_code = 2511L,
    kg_n_ha = 80
  )
  man <- tibble::tribble(
    ~Year, ~`Area Code`, ~Source,      ~Item,         ~Element,                              ~Value,
    2010L, 203L,         "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 200000,
    2010L, 99L,          "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 5000,
    2010L, 134L,         "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 15000,
    2010L, 68L,          "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 10000
  )

  f_res <- whep:::.nbd_drop_uncelled_fert(fert, prim, ch, "drop", coello)
  testthat::expect_identical(f_res$fertilizer$`Area Code`, 203L)
  testthat::expect_setequal(
    f_res$removed$polity_code,
    c("ISL-1800-2025", "MLT-1800-2025", "FRA-1919-2025")
  )

  m_res <- whep:::.nbd_drop_uncelled_manure(man, prim, ch, "drop")
  testthat::expect_identical(m_res$manure$`Area Code`, 203L)
  testthat::expect_setequal(
    m_res$removed$polity_code,
    c("ISL-1800-2025", "MLT-1800-2025", "FRA-1919-2025")
  )
})

testthat::test_that(".nbd_read_retained_pool enforces march identity even when pool exists and validates year", {
  root <- withr::local_tempdir()
  cfg <- list(
    resolution = "grid",
    loss_methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE
  )
  id_a <- whep:::.nbd_driver_march_identity(
    cfg,
    list(sha = strrep("a", 40L), clean = TRUE)
  )
  id_b <- whep:::.nbd_driver_march_identity(
    cfg,
    list(sha = strrep("b", 40L), clean = TRUE)
  )
  bal <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    n_input_std_t = 10
  )
  attr(bal, "retained_pool") <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    retained_profile_n_t = 42
  )
  whep:::.nbd_write_retained_pool(root, 2010L, bal)
  whep:::.nbd_write_march_year(
    root,
    2010L,
    bal,
    whep:::.nbd_stage_row("nitrogen_balance", "ok", 0.1, 1L, NA_character_),
    id_a
  )

  testthat::expect_error(
    whep:::.nbd_read_retained_pool(
      root,
      2011L,
      march_root = root,
      identity = id_b
    ),
    class = "whep_nbd_march_incompatible"
  )
  testthat::expect_error(
    whep:::.nbd_write_retained_pool(root, NA_integer_, bal),
    "year"
  )
  testthat::expect_false(
    file.exists(file.path(root, "retained_n_pool", "year_NA.parquet"))
  )
  testthat::expect_error(
    whep:::.nbd_read_retained_pool(root, NA_integer_),
    "year"
  )
})

testthat::test_that("driver iteration helpers preserve domain error classes without purrr_error_indexed masking", {
  # .nbd_read_prebuilt_carbon on RDS directory
  d_rds <- withr::local_tempdir()
  saveRDS(
    tibble::tibble(year = 2010L, x = 1),
    file.path(d_rds, "carbon_2010.rds")
  )
  err_cb <- tryCatch(
    whep:::.nbd_read_prebuilt_carbon(d_rds, 2010L, "grid"),
    error = identity
  )
  testthat::expect_true(inherits(err_cb, "whep_nbd_prebuilt_carbon"))
  testthat::expect_false(inherits(err_cb, "purrr_error_indexed"))
  testthat::expect_true(whep:::.nbd_is_fatal_failure(tibble::tibble(
    input = "carbon_balance",
    status = "FAIL",
    error_class = paste(class(err_cb), collapse = "|")
  )))

  # .nbd_driver_march_has_year per-year carbon mismatch
  root_m <- withr::local_tempdir()
  cb_dir <- withr::local_tempdir()
  tbl_10 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    land_use = "cropland",
    son_change_kgn_ha = 1.5,
    area_ha = 100
  )
  arrow::write_parquet(tbl_10, file.path(cb_dir, "year=2010.parquet"))
  tree <- list(
    sha = strrep("c", 40L),
    clean = TRUE,
    diff_sha256 = NA_character_
  )
  cfg <- list(
    resolution = "grid",
    loss_methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE,
    carbon_source = "prebuilt",
    carbon_path = cb_dir
  )
  id_m <- whep:::.nbd_driver_march_identity(cfg, whep_state = tree)
  bal_10 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    n_input_std_t = 10
  )
  rep_10 <- whep:::.nbd_stage_row(
    "carbon_balance",
    "ok",
    1,
    1L,
    whep:::.nbd_prebuilt_carbon_detail(cb_dir, 2010L)
  )
  whep:::.nbd_write_march_year(root_m, 2010L, bal_10, rep_10, id_m)
  arrow::write_parquet(
    dplyr::mutate(tbl_10, son_change_kgn_ha = 9.9),
    file.path(cb_dir, "year=2010.parquet")
  )
  err_mc <- tryCatch(
    whep:::.nbd_driver_march_has_year(
      root_m,
      2010L,
      id_m,
      carbon_path = cb_dir
    ),
    error = identity
  )
  testthat::expect_true(inherits(err_mc, "whep_nbd_march_incompatible"))
  testthat::expect_false(inherits(err_mc, "purrr_error_indexed"))

  # .nbd_build_shared_regime_ratio
  grid_min <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1
  )
  err_rr <- testthat::with_mocked_bindings(
    .sci_engine_crops = function(year, country_grid, engine_inputs = NULL) {
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        item_prod_code = 15L,
        year = 2010L,
        rainfed_ha = 50,
        irrigated_ha = 10
      )
    },
    build_regime_yield_ratio = function(cells, data = NULL, ...) {
      cli::cli_abort("uncovered", class = "whep_regime_ratio_uncovered")
    },
    .package = "whep",
    tryCatch(
      whep:::.nbd_build_shared_regime_ratio(2010L, country_grid = grid_min),
      error = identity
    )
  )
  testthat::expect_true(inherits(err_rr, "whep_regime_ratio_uncovered"))
  testthat::expect_false(inherits(err_rr, "purrr_error_indexed"))
  testthat::expect_true(whep:::.nbd_is_fatal_failure(tibble::tibble(
    input = "regime_ratio",
    status = "FAIL",
    error_class = paste(class(err_rr), collapse = "|")
  )))

  # .nbd_alloc_from_layer
  cp_min <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    year = 2010L,
    polity_frac = 1,
    cell_area_ha = 1000,
    cell_area_frac = 1
  )
  err_al <- testthat::with_mocked_bindings(
    .crop_allocation_year = function(...) {
      cli::cli_abort("bad identity", class = "whep_crop_allocation_identity")
    },
    .package = "whep",
    tryCatch(
      whep:::.nbd_alloc_from_layer(
        2010L,
        cp_min,
        tibble::tibble(year = 2010L),
        fodder_patterns = tibble::tibble()
      ),
      error = identity
    )
  )
  testthat::expect_true(inherits(err_al, "whep_crop_allocation_identity"))
  testthat::expect_false(inherits(err_al, "purrr_error_indexed"))
  testthat::expect_true(whep:::.nbd_is_fatal_failure(tibble::tibble(
    input = "crop_allocation",
    status = "FAIL",
    error_class = paste(class(err_al), collapse = "|")
  )))
})

testthat::test_that("whep_restricted_tbl provenance propagates across joins, bind_rows, and driver helpers", {
  # Multi-RDS prebuilt carbon when restricted part is not first
  d_rds <- withr::local_tempdir()
  t1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    land_use = "cropland",
    son_change_kgn_ha = 1,
    area_ha = 100
  )
  t2 <- whep::whep_carry_access(
    dplyr::mutate(t1, lon = 0.75, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  saveRDS(t1, file.path(d_rds, "part_0001.rds"))
  saveRDS(t2, file.path(d_rds, "part_0002.rds"))
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_read_prebuilt_carbon(
      d_rds,
      2010L,
      "grid"
    )),
    "restricted"
  )

  # .nbd_drop_uncelled_fert and .nbd_drop_uncelled_manure with restricted cropland_ha
  prim <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2010L, "ESP-1800-2025", 2511L,          "ha",  500,
    2010L, "ISL-1800-2025", 2511L,          "ha",  10
  )
  ch_r <- whep::whep_carry_access(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = 2010L,
      cropland_ha = 400,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  fert <- tibble::tribble(
    ~Year, ~`Area Code`, ~Element,           ~Item,                         ~Value,
    2010L, 203L,         "Agricultural Use", "Nutrient nitrogen N (total)", 1000,
    2010L, 99L,          "Agricultural Use", "Nutrient nitrogen N (total)", 15
  )
  coello <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    kg_n_ha = 80
  )
  man <- tibble::tribble(
    ~Year, ~`Area Code`, ~Source,      ~Item,         ~Element,                              ~Value,
    2010L, 203L,         "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 200000,
    2010L, 99L,          "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 5000
  )
  f_out <- whep:::.nbd_drop_uncelled_fert(fert, prim, ch_r, "drop", coello)
  testthat::expect_identical(
    whep::whep_data_access(f_out$fertilizer),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(f_out$removed),
    "restricted"
  )
  m_out <- whep:::.nbd_drop_uncelled_manure(man, prim, ch_r, "drop")
  testthat::expect_identical(
    whep::whep_data_access(m_out$manure),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(m_out$removed),
    "restricted"
  )

  # .nbd_carbon_ratio_cells & .nbd_build_shared_regime_ratio provenance
  grid_r <- whep::whep_carry_access(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      cell_area_frac = 1,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  grid_pub <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1
  )
  testthat::with_mocked_bindings(
    .sci_engine_crops = function(year, country_grid, engine_inputs = NULL) {
      if (as.integer(year) == 2008L) {
        return(NULL)
      }
      base <- tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        item_prod_code = 15L,
        year = as.integer(year),
        rainfed_ha = 50,
        irrigated_ha = 10
      )
      if (as.integer(year) == 2010L) {
        whep::whep_carry_access(
          dplyr::mutate(base, data_access = "restricted")
        ) |>
          dplyr::select(-"data_access")
      } else {
        base
      }
    },
    build_regime_yield_ratio = function(cells, data = NULL, ...) {
      dplyr::distinct(
        cells,
        .data$lon,
        .data$lat,
        .data$polity_code,
        .data$item_prod_code,
        .data$year
      ) |>
        dplyr::mutate(ratio_unbounded = 1.5)
    },
    .package = "whep",
    {
      testthat::expect_identical(
        whep::whep_data_access(whep:::.nbd_carbon_ratio_cells(2009L, grid_r)),
        "restricted"
      )
      testthat::expect_identical(
        whep::whep_data_access(whep:::.nbd_carbon_ratio_cells(2008L, grid_r)),
        "restricted"
      )
      testthat::expect_identical(
        whep::whep_data_access(whep:::.nbd_build_shared_regime_ratio(
          2008L,
          country_grid = grid_r
        )),
        "restricted"
      )
      testthat::expect_identical(
        whep::whep_data_access(whep:::.nbd_build_shared_regime_ratio(
          c(2009L, 2010L),
          country_grid = grid_pub
        )),
        "restricted"
      )
    }
  )

  # .nbd_crops_table with restricted primary_prod
  pp_r <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value, ~data_access,
      2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 1000,   "restricted",
      2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     300,    "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbd_crops_table(pp_r, 2010L)),
    "restricted"
  )

  # .nbd_alloc_from_layer with restricted cell_polity or regime_areas
  inputs <- .ca_engine_inputs()
  fodder <- .ca_fodder_patterns()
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
  layer_10 <- suppressMessages(suppressWarnings(
    whep:::.sci_engine_crops(2010L, supp_pol, inputs)
  ))
  cp_r <- whep::whep_carry_access(
    dplyr::mutate(cp_pol, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  layer_r <- whep::whep_carry_access(
    dplyr::mutate(layer_10, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  al_cp <- whep:::.nbd_alloc_from_layer(
    2010L,
    cp_r,
    layer_10,
    fodder_patterns = fodder
  )
  testthat::expect_identical(
    whep::whep_data_access(al_cp$weights),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(al_cp$fallback),
    "restricted"
  )
  al_lr <- whep:::.nbd_alloc_from_layer(
    2010L,
    cp_pol,
    layer_r,
    fodder_patterns = fodder
  )
  testthat::expect_identical(
    whep::whep_data_access(al_lr$weights),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(al_lr$fallback),
    "restricted"
  )
})

testthat::test_that("path, year, env-policy, flag, and resolution parsers reject NA, vectors, floats, and invalid values", {
  # Item 6: NA_character_ / length-0 / length-2 paths
  cfg_na <- whep:::.nbd_resolve_carbon_config(2010L, "", NA_character_)
  testthat::expect_identical(cfg_na$carbon_source, "built")
  testthat::expect_identical(cfg_na$carbon_mode, "continuous")
  cfg_empty <- whep:::.nbd_resolve_carbon_config(
    2010L,
    character(),
    character()
  )
  testthat::expect_identical(cfg_empty$carbon_source, "built")
  testthat::expect_error(
    whep:::.nbd_resolve_carbon_config(2010L, "", c("/a", "/b")),
    "WHEP_NBD_CARBON_BALANCE_PATH"
  )
  testthat::expect_error(
    whep:::.nbd_resolve_carbon_config(2010L, c("continuous", "prebuilt"), ""),
    "WHEP_NBD_CARBON_MODE"
  )
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year(NA_character_, 2010L, FALSE),
    ""
  )
  testthat::expect_identical(
    whep:::.nbd_out_path_for_year(NA_character_, 2010L, TRUE),
    ""
  )
  testthat::expect_error(
    whep:::.nbd_build_carbon_year(
      2010L,
      mode = "continuous",
      carbon_dir = NA_character_
    ),
    "carbon_dir"
  )
  testthat::expect_error(
    whep:::.nbd_build_carbon_year(
      2010L,
      mode = "continuous",
      carbon_dir = c("/a", "/b")
    ),
    "carbon_dir"
  )

  # Item 15: .nbd_prebuilt_year rejects floats and booleans
  for (bad_yr in list(2010.7, "2010.7", TRUE, FALSE, NaN, Inf, 1e12)) {
    testthat::expect_error(
      whep:::.nbd_prebuilt_year(bad_yr),
      class = "whep_nbd_prebuilt_carbon"
    )
  }

  # Item 16: length >= 2 env-var policy & flag parsers abort loudly
  testthat::expect_error(
    whep:::.nbd_regime_ratio_policy(c("separate", "shared_from_carbon")),
    "WHEP_NBD_SHARED_RATIO"
  )
  testthat::expect_error(
    whep:::.nbd_pre1961_synth_policy(c("none", "smil_2001")),
    "WHEP_NBD_PRE1961_SYNTH"
  )
  testthat::expect_error(
    whep:::.nbd_pre1950_pop_policy(c("wpp", "historical_panel")),
    "WHEP_NBD_PRE1950_POP"
  )
  testthat::expect_error(
    whep:::.nbd_uncovered_ratio_policy(c("area_split", "abort")),
    "WHEP_NBD_UNCOVERED_RATIO"
  )
  testthat::expect_error(
    whep:::.nbd_leaching_method(c("bogus", "bad")),
    "WHEP_NBD_LEACHING"
  )
  testthat::expect_error(
    whep:::.nbd_parse_flag(c("true", "1"), "WHEP_NBD_TEST_FLAG"),
    "WHEP_NBD_TEST_FLAG"
  )

  # Item 17: resolution validated in extract/write/required_cols
  cb_min <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2010L,
    land_use = "cropland",
    son_change_kgn_ha = 1,
    area_ha = 100
  )
  testthat::expect_error(
    whep:::.nbd_prebuilt_required_cols("bogus"),
    "resolution"
  )
  testthat::expect_error(
    whep:::.nbd_extract_carbon_year(cb_min, 2010L, resolution = "bogus"),
    "resolution"
  )
  testthat::expect_error(
    whep:::.nbd_write_carbon_slices(
      cb_min,
      2010L,
      withr::local_tempdir(),
      resolution = "bogus"
    ),
    "resolution"
  )
})

testthat::test_that("year filtering and pre-Haber-Bosch guards handle NA, missing columns, yr shadowing, and vector years", {
  # Item 7: .nbd_fertilizer_for_balance missing synthetic_n_t / NA
  no_col <- tibble::tibble(
    method_synthetic_n = "zero_pre_haber_bosch",
    Value = 99999
  )
  testthat::expect_no_warning(
    res_nc <- whep:::.nbd_fertilizer_for_balance(no_col, "smil_2001", 1900L)
  )
  testthat::expect_identical(res_nc, no_col)

  na_val <- tibble::tibble(
    method_synthetic_n = "zero_pre_haber_bosch",
    synthetic_n_t = NA_real_
  )
  testthat::expect_identical(
    whep:::.nbd_fertilizer_for_balance(na_val, "smil_2001", 1900L),
    na_val
  )
  na_meth <- tibble::tibble(
    method_synthetic_n = NA_character_,
    synthetic_n_t = 0
  )
  testthat::expect_identical(
    whep:::.nbd_fertilizer_for_balance(na_meth, "smil_2001", 1900L),
    na_meth
  )
  testthat::expect_error(
    whep:::.nbd_fertilizer_for_balance(na_val, "smil_2001", NA_integer_),
    "year"
  )

  # Item 8: .nbd_slice_regime_ratio with NA in year column and year = NA
  rr_na <- tibble::tibble(
    year = c(2010L, NA_integer_),
    ratio_unbounded = c(1.5, 1.2)
  )
  sliced <- whep:::.nbd_slice_regime_ratio(rr_na, 2010L)
  testthat::expect_identical(nrow(sliced), 1L)
  testthat::expect_identical(sliced$year, 2010L)
  testthat::expect_error(
    whep:::.nbd_slice_regime_ratio(rr_na, NA_integer_),
    "year"
  )
  testthat::expect_error(
    whep:::.nbd_slice_regime_ratio(rr_na, c(2009L, 2010L)),
    "year"
  )

  # Item 9: !!yr quasiquotation and NA year rejection
  testthat::with_mocked_bindings(
    get_primary_production = function(years = NULL, ...) {
      tibble::tibble(year = c(2009L, 2010L), yr = c(2010L, 2009L), value = 1:2)
    },
    get_wide_cbs = function(years = NULL, ...) {
      tibble::tibble(year = c(2009L, 2010L), yr = c(2010L, 2009L), value = 1:2)
    },
    .package = "whep",
    {
      pp_out <- whep:::.nbd_primary_prod(2010L)
      testthat::expect_identical(pp_out$year, 2010L)
      cbs_out <- whep:::.nbd_cbs_with_regime_prod(2010L, include_regime = FALSE)
      testthat::expect_identical(cbs_out$cbs$year, 2010L)
    }
  )
  testthat::expect_error(
    whep:::.nbd_primary_prod(c(2010L, NA_integer_)),
    class = "whep_nbd_invalid_years"
  )
  testthat::expect_error(
    whep:::.nbd_cbs_with_regime_prod(NA_integer_, include_regime = FALSE),
    class = "whep_nbd_invalid_years"
  )

  # Item 10: unvalidated scalar year in .nbd_crops_table & .nbd_driver_fertilizer
  pp <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 1000,
    2010L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     300,
    2009L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 900,
    2009L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     280
  )
  testthat::expect_error(
    whep:::.nbd_crops_table(pp, c(2009L, 2010L)),
    "year"
  )
  testthat::expect_error(
    whep:::.nbd_crops_table(pp, NA_integer_),
    "year"
  )
  raw_f <- tibble::tibble(
    Year = 2010L,
    `Area Code` = 203L,
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = 1000
  )
  testthat::expect_error(
    whep:::.nbd_driver_fertilizer(NA_integer_, "smil_2001", raw = raw_f),
    "year"
  )
  testthat::expect_error(
    whep:::.nbd_driver_fertilizer(c(1955L, 1956L), "smil_2001", raw = raw_f),
    "year"
  )
})

testthat::test_that("clean tibble returns, grouped exceedance, multi-year RDS naming, year-token parity, and input validation hold", {
  # Item 11: no .internal.selfref leaks and clean tbl_df returns on data.table/data.frame
  dt_pool <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    retained_profile_n_t = 10
  )
  dt_pool_copy <- data.table::copy(dt_pool)
  p_out <- whep:::.nbd_check_retained_pool(dt_pool, "test")
  testthat::expect_s3_class(p_out, "tbl_df")
  testthat::expect_false(data.table::is.data.table(p_out))
  testthat::expect_null(attr(p_out, ".internal.selfref"))
  testthat::expect_identical(dt_pool, dt_pool_copy)

  dt_cb <- data.table::data.table(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    land_use = "cropland",
    son_change_kgn_ha = 1.5,
    area_ha = 100
  )
  ex_out <- whep:::.nbd_extract_carbon_year(dt_cb, 2010L, "grid")
  testthat::expect_s3_class(ex_out, "tbl_df")
  testthat::expect_null(attr(ex_out, ".internal.selfref"))

  d_dt <- withr::local_tempdir()
  rds_dt <- file.path(d_dt, "cb_dt.rds")
  saveRDS(dt_cb, rds_dt)
  pb_out <- whep:::.nbd_read_prebuilt_carbon(rds_dt, 2010L, "grid")
  testthat::expect_s3_class(pb_out, "tbl_df")
  testthat::expect_null(attr(pb_out, ".internal.selfref"))

  dt_rep <- data.table::data.table(
    input = c("a", "b"),
    status = c("FAIL", "skip"),
    error_class = NA_character_
  )
  blk_dt <- whep:::.nbd_blocking_failures(dt_rep)
  gap_dt <- whep:::.nbd_carried_gaps(dt_rep)
  testthat::expect_s3_class(blk_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(blk_dt))
  testthat::expect_null(attr(blk_dt, ".internal.selfref"))
  testthat::expect_s3_class(gap_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(gap_dt))
  testthat::expect_null(attr(gap_dt, ".internal.selfref"))

  dt_fert <- data.table::data.table(
    Year = 2010L,
    `Area Code` = 203L,
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = 1000
  )
  df_out <- whep:::.nbd_driver_fertilizer(2010L, "none", raw = dt_fert)
  testthat::expect_s3_class(df_out, "tbl_df")
  testthat::expect_false(data.table::is.data.table(df_out))
  testthat::expect_null(attr(df_out, ".internal.selfref"))

  exc_df_out <- whep:::.nbd_exceedance_totals(data.frame(actual_n_t = 1e6))
  testthat::expect_s3_class(exc_df_out, "tbl_df")
  exc_dt_out <- whep:::.nbd_exceedance_totals(data.table::data.table(
    actual_n_t = 1e6
  ))
  testthat::expect_s3_class(exc_dt_out, "tbl_df")
  testthat::expect_null(attr(exc_dt_out, ".internal.selfref"))

  # Item 12: .nbd_exceedance_totals ungroups grouped tibbles
  exc_grp <- dplyr::group_by(
    tibble::tibble(year = 2009:2010, actual_n_t = c(1e6, 2e6)),
    .data$year
  )
  exc_tot <- whep:::.nbd_exceedance_totals(exc_grp)
  testthat::expect_identical(nrow(exc_tot), 1L)
  testthat::expect_equal(exc_tot$actual_n_t, 3.0)

  # Item 13: single/flat multi-year RDS with 4-digit build year not misclassified
  d_rds <- withr::local_tempdir()
  cb_2yr <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2009:2010,
    land_use = "cropland",
    son_change_kgn_ha = c(1, 2),
    area_ha = 100
  )
  saveRDS(cb_2yr, file.path(d_rds, "carbon_build_2026.rds"))
  out_build <- whep:::.nbd_read_prebuilt_carbon(d_rds, 2010L, "grid")
  testthat::expect_identical(nrow(out_build), 1L)
  testthat::expect_identical(out_build$year, 2010L)

  d_rds2 <- withr::local_tempdir()
  saveRDS(cb_2yr[1L, ], file.path(d_rds2, "carbon_build_2026_part1.rds"))
  saveRDS(cb_2yr[2L, ], file.path(d_rds2, "carbon_build_2026_part2.rds"))
  out_build2 <- whep:::.nbd_read_prebuilt_carbon(d_rds2, 2010L, "grid")
  testthat::expect_identical(nrow(out_build2), 1L)
  testthat::expect_identical(out_build2$year, 2010L)

  # Item 14: .nbd_parse_years rejects <1000 strings consistently with numeric branch
  testthat::expect_error(
    whep:::.nbd_parse_years("0999"),
    class = "whep_nbd_invalid_years"
  )
  testthat::expect_error(
    whep:::.nbd_parse_years("0000:0002"),
    class = "whep_nbd_invalid_years"
  )

  # Item 18a: .nbd_distinct_year_polity validates required columns
  testthat::expect_error(
    whep:::.nbd_distinct_year_polity(tibble::tibble(
      year = 2010L,
      area_code = 203L
    )),
    "polity_code"
  )
  testthat::expect_error(
    whep:::.nbd_distinct_year_polity(tibble::tibble(
      polity_code = "ESP-1800-2025"
    )),
    "year"
  )

  # Item 18b: .nbd_is_fatal_failure validates status column cleanly
  testthat::expect_error(
    whep:::.nbd_is_fatal_failure(tibble::tibble(
      input = "a",
      error_class = "whep_polity_key"
    )),
    "status"
  )

  # Item 18c: .nbd_alloc_from_layer rejects NULL / empty years with domain class
  cp_min <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    year = 2010L,
    polity_frac = 1,
    cell_area_ha = 1000,
    cell_area_frac = 1
  )
  for (empty_y in list(NULL, integer())) {
    testthat::expect_error(
      whep:::.nbd_alloc_from_layer(
        empty_y,
        cp_min,
        tibble::tibble(year = 2010L),
        fodder_patterns = tibble::tibble()
      ),
      class = "whep_crop_allocation_year"
    )
  }

  # Item 18d: incomplete loss_methods and vector carbon_path under built
  tree <- list(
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
      regime = "none"
    ),
    unsupported_fertilizer = "drop",
    human_n_basis = "total",
    manure_method = "livestock_intake",
    cell_support = "year_aware",
    component_policy = "pool_missing",
    skip_heavy = FALSE
  )
  bad_lm_cfg <- base_cfg
  bad_lm_cfg$loss_methods <- list(nh3 = "ipcc")
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(bad_lm_cfg, whep_state = tree),
    "loss_methods"
  )
  testthat::expect_error(
    whep:::.nbd_driver_march_identity(
      utils::modifyList(base_cfg, list(carbon_path = c("/a", "/b"))),
      whep_state = tree
    ),
    "conflicts"
  )

  # Item 18e: .nbd_series_error_classes drops empty tokens
  testthat::expect_identical(
    whep:::.nbd_series_error_classes("|whep_foo||"),
    "whep_foo"
  )
  testthat::expect_identical(
    whep:::.nbd_series_error_classes("|||"),
    character()
  )

  # Item 18g: .nbd_parse_spinup_start and .nbd_carbon_march_plan guard NaN / int overflow
  testthat::expect_error(
    whep:::.nbd_parse_spinup_start(NaN),
    "carbon_spinup_start"
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.nbd_parse_spinup_start(1e12),
      "carbon_spinup_start"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.nbd_carbon_march_plan(2010L, spinup_years = 1e12),
      "spinup_years"
    )
  )
})

testthat::test_that(".nbd_positive_fert_areas excludes non-finite overflow sums", {
  fert_pol <- tibble::tribble(
    ~year, ~polity_code,    ~synthetic_n_t,
    2010L, "ESP-1800-2025", 1e308,
    2010L, "ESP-1800-2025", 1e308,
    2010L, "FRA-1919-2025", 50
  )
  testthat::expect_identical(
    whep:::.nbd_positive_fert_areas(fert_pol),
    68L
  )
  testthat::expect_identical(
    whep:::.nbd_positive_fert_areas(fert_pol[1:2, ]),
    integer()
  )

  fert_ac <- tibble::tribble(
    ~Year, ~`Area Code`, ~Element,           ~Item,                         ~Value,
    2010L, 203L,         "Agricultural Use", "Nutrient nitrogen N (total)", 1e308,
    2010L, 203L,         "Agricultural Use", "Nutrient nitrogen N (total)", 1e308,
    2010L, 68L,          "Agricultural Use", "Nutrient nitrogen N (total)", 50
  )
  testthat::expect_identical(
    whep:::.nbd_positive_fert_areas(fert_ac),
    68L
  )
  testthat::expect_identical(
    whep:::.nbd_positive_fert_areas(fert_ac[1:2, ]),
    integer()
  )
})
