# Offline regression tests for R/cbs_inputs.R (whep#1984).

.ci_empty_reader <- function(...) tibble::tibble()
.ci_identity <- function(x, ...) x

.ci_custom_production <- function(
  scale = 1,
  geo = c("polity_code", "area_code")
) {
  geo <- rlang::arg_match(geo)
  base <- tibble::tribble(
    ~year , ~area_code , ~polity_code    , ~item_prod_code , ~item_cbs_code , ~unit    , ~value       ,
    2010L ,       203L , "ESP-1800-2025" , "15"            ,          2511L , "tonnes" , 1000 * scale ,
    2010L ,       203L , "ESP-1800-2025" , "15"            ,          2511L , "ha"     ,  400 * scale ,
    2015L ,       203L , "ESP-1800-2025" , "15"            ,          2511L , "tonnes" , 2000 * scale ,
    2015L ,       203L , "ESP-1800-2025" , "15"            ,          2511L , "ha"     ,  800 * scale
  )
  if (identical(geo, "polity_code")) {
    dplyr::select(base, -"area_code")
  } else {
    dplyr::select(base, -"polity_code")
  }
}

.ci_mock_non_residue_readers <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    .extract_cb = .ci_empty_reader,
    .cbs_palm_support = function(...) NULL,
    .fbs_rebase_factors = .ci_empty_reader,
    .warn_fbs_rebase_absent = function(...) invisible(NULL),
    .extract_fao = .ci_empty_reader,
    .cbs_silk_mass_basis = .ci_identity,
    .cbs_tobacco_leaf_use = .ci_identity,
    .read_fao_trade = .ci_empty_reader,
    .trade_silk_mass_basis = .ci_identity,
    .read_fishstat_trade = .ci_empty_reader,
    .read_historical_trade = .ci_empty_reader,
    .hist_trade_world_reference = .ci_empty_reader,
    .hist_trade_reporter_reference = .ci_empty_reader,
    .read_gdp_pop = .ci_empty_reader,
    .read_land_areas_wide = .ci_empty_reader,
    .package = "whep",
    .env = env
  )
}

testthat::test_that(".read_cbs forwards primary_all and years to get_primary_residues (#1984)", {
  .ci_mock_non_residue_readers()
  state <- new.env(parent = emptyenv())
  state$calls <- list()

  custom_prod <- .ci_custom_production()

  testthat::local_mocked_bindings(
    get_primary_residues = function(production = NULL, years = NULL, ...) {
      state$calls[[length(state$calls) + 1L]] <- list(
        production = production,
        years = years
      )
      whep:::.empty_crop_residues()
    },
    get_primary_production = function(...) {
      cli::cli_abort("get_primary_production() must not be called")
    },
    build_primary_production = function(...) {
      cli::cli_abort("build_primary_production() must not be called")
    },
    .cbs_combine_sources = function(...) {
      tibble::tibble(year = 2010L)
    },
    .prepare_historical_cbs = .ci_empty_reader,
    .cbs_extend_historical = .ci_identity,
    .cbs_all_trade = .ci_empty_reader,
    .package = "whep"
  )

  suppressMessages(
    whep:::.read_cbs(
      primary_all = custom_prod,
      start_year = 2010L,
      end_year = 2010L
    )
  )

  testthat::expect_length(state$calls, 1L)
  testthat::expect_identical(state$calls[[1L]]$production, custom_prod)
  testthat::expect_identical(state$calls[[1L]]$years, 2010L)
})

testthat::test_that(".read_cbs forwards anchor-expanded years on pre-1962 window (#1984)", {
  .ci_mock_non_residue_readers()
  state <- new.env(parent = emptyenv())
  state$calls <- list()

  custom_prod <- .ci_custom_production()

  testthat::local_mocked_bindings(
    get_primary_residues = function(production = NULL, years = NULL, ...) {
      state$calls[[length(state$calls) + 1L]] <- list(
        production = production,
        years = years
      )
      whep:::.empty_crop_residues()
    },
    .cbs_combine_sources = function(...) {
      tibble::tibble(year = 1958L)
    },
    .prepare_historical_cbs = .ci_empty_reader,
    .cbs_extend_historical = .ci_identity,
    .cbs_all_trade = .ci_empty_reader,
    .package = "whep"
  )

  suppressMessages(
    whep:::.read_cbs(
      primary_all = custom_prod,
      start_year = 1958L,
      end_year = 1961L
    )
  )

  testthat::expect_length(state$calls, 1L)
  testthat::expect_identical(state$calls[[1L]]$production, custom_prod)
  testthat::expect_identical(state$calls[[1L]]$years, 1958:1965)
})

testthat::test_that(".cbs_read_inputs computes residues from primary_all without rebuilding production (#1984)", {
  .ci_mock_non_residue_readers()
  testthat::local_mocked_bindings(
    get_primary_production = function(...) {
      cli::cli_abort(
        "get_primary_production() must not be called when primary_all is supplied"
      )
    },
    build_primary_production = function(...) {
      cli::cli_abort(
        "build_primary_production() must not be called when primary_all is supplied"
      )
    },
    .package = "whep"
  )

  base_prod <- .ci_custom_production(scale = 1, geo = "polity_code")
  doubled_prod <- .ci_custom_production(scale = 2, geo = "polity_code")
  legacy_prod <- .ci_custom_production(scale = 1, geo = "area_code")

  out_base <- whep:::.cbs_read_inputs(base_prod, years = 2010L)
  out_doubled <- whep:::.cbs_read_inputs(doubled_prod, years = 2010L)
  out_legacy <- whep:::.cbs_read_inputs(legacy_prod, years = 2010L)

  cr_base <- tibble::as_tibble(out_base$crop_residues)
  cr_doubled <- tibble::as_tibble(out_doubled$crop_residues)
  cr_legacy <- tibble::as_tibble(out_legacy$crop_residues)

  testthat::expect_gt(nrow(cr_base), 0L)
  testthat::expect_identical(unique(as.integer(cr_base$year)), 2010L)
  testthat::expect_equal(
    dplyr::arrange(cr_doubled, .data$item_cbs_code, .data$element)$value,
    2 * dplyr::arrange(cr_base, .data$item_cbs_code, .data$element)$value
  )
  testthat::expect_equal(
    dplyr::arrange(cr_legacy, .data$item_cbs_code, .data$element)$value,
    dplyr::arrange(cr_base, .data$item_cbs_code, .data$element)$value
  )
})

testthat::test_that(".read_crop_residues forwards years when residues is NULL (#1984)", {
  state <- new.env(parent = emptyenv())
  state$calls <- list()

  testthat::local_mocked_bindings(
    get_primary_residues = function(production = NULL, years = NULL, ...) {
      state$calls[[length(state$calls) + 1L]] <- list(
        production = production,
        years = years
      )
      whep:::.empty_crop_residues()
    },
    .package = "whep"
  )

  out <- whep:::.read_crop_residues(years = 2010L)

  testthat::expect_equal(nrow(out), 0L)
  testthat::expect_length(state$calls, 1L)
  testthat::expect_null(state$calls[[1L]]$production)
  testthat::expect_identical(state$calls[[1L]]$years, 2010L)
})
