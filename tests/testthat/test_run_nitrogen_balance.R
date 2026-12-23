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
})
