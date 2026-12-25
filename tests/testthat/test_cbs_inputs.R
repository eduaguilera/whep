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

# -- Helpers for expanded offline coverage -------------------------------------

.ci_make_cb_extract <- function(
  label,
  with_accounts = TRUE,
  stock_conv = "addition_positive"
) {
  out <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "production",
    value = 100,
    tag = label
  )
  if (with_accounts) {
    attr(out, "source_accounts") <- tibble::tibble(source = label)
  }
  attr(out, "stock_convention") <- stock_conv
  out
}

.ci_valid_cb_extracts <- function() {
  list(
    fbs_new = .ci_make_cb_extract("fbs_new"),
    fbs_old = .ci_make_cb_extract("fbs_old"),
    cbs_crops = .ci_make_cb_extract("cbs_crops"),
    cbs_animals = .ci_make_cb_extract("cbs_animals")
  )
}

# -- .cbs_reuse_extracts & .cbs_read_inputs orchestration ----------------------

testthat::test_that(".cbs_reuse_extracts checks completeness, accounts, and stock sign", {
  valid <- .ci_valid_cb_extracts()
  testthat::expect_true(whep:::.cbs_reuse_extracts(valid))
  testthat::expect_false(whep:::.cbs_reuse_extracts(NULL))
  testthat::expect_false(whep:::.cbs_reuse_extracts(list()))

  # Missing one required source.
  missing_one <- valid[c("fbs_new", "fbs_old", "cbs_crops")]
  testthat::expect_false(whep:::.cbs_reuse_extracts(missing_one))

  # Missing source_accounts attribute on any source.
  no_acct <- valid
  no_acct$fbs_old <- .ci_make_cb_extract("fbs_old", with_accounts = FALSE)
  testthat::expect_false(whep:::.cbs_reuse_extracts(no_acct))

  # Missing or legacy stock_convention attribute on any source.
  bad_sign <- valid
  bad_sign$cbs_crops <- .ci_make_cb_extract(
    "cbs_crops",
    stock_conv = "withdrawal_positive"
  )
  testthat::expect_false(whep:::.cbs_reuse_extracts(bad_sign))

  null_sign <- valid
  null_sign$cbs_animals <- .ci_make_cb_extract("cbs_animals", stock_conv = NULL)
  testthat::expect_false(whep:::.cbs_reuse_extracts(null_sign))
})

testthat::test_that(".cbs_read_inputs validates choice arguments loudly", {
  prod <- .ci_custom_production()

  testthat::expect_error(
    whep:::.cbs_read_inputs(prod, 2010L, hist_trade_scale = "invalid"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.cbs_read_inputs(prod, 2010L, silk_basis = "invalid"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.cbs_read_inputs(prod, 2010L, fbs_trade_basis = "invalid"),
    class = "rlang_error"
  )

  .ci_mock_non_residue_readers()
  testthat::expect_error(
    whep:::.cbs_read_inputs(prod, 2010L, residue_backcast = "invalid"),
    class = "rlang_error"
  )
  # aggregate_proxy is validated up front even when no pre-anchor years exist.
  testthat::expect_error(
    whep:::.cbs_read_inputs(prod, 2010L, aggregate_proxy = "invalid"),
    regexp = "aggregate_proxy",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.cbs_read_inputs(prod, 2009:2010, aggregate_proxy = "invalid"),
    regexp = "aggregate_proxy",
    class = "rlang_error"
  )
  testthat::local_mocked_bindings(
    .extract_cb = function(...) {
      cli::cli_abort("reader must not run", class = "whep_test_reader_called")
    },
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.cbs_read_inputs(prod, 2010L, aggregate_proxy = "invalid"),
    regexp = "aggregate_proxy",
    class = "rlang_error"
  )
})

testthat::test_that(".cbs_read_inputs wires all 17 slots, options, cache, and attributes", {
  state <- new.env(parent = emptyenv())
  state$cb_pins <- character()
  state$fao_args <- NULL
  state$silk_args <- NULL
  state$tob_arg <- NULL
  state$trade_silk <- NULL
  state$hist_args <- NULL
  state$rebase_args <- NULL
  state$warn_args <- NULL

  acct_tbl <- tibble::tibble(account = "cbs_new_acct")
  fao_trade_tbl <- tibble::tibble(year = 2010L, value = 50)
  attr(fao_trade_tbl, "whep_access") <- "restricted"

  res_full <- tibble::tribble(
    ~year , ~polity_code    , ~item_cbs_code_crop , ~item_cbs_code_residue , ~value , ~value_dm , ~method_residue ,
    1961L , "ESP-1800-2025" ,               2511L ,                  2105L ,   1000 ,       900 , "pin"           ,
    1962L , "ESP-1800-2025" ,               2511L ,                  2105L ,   1200 ,      1080 , "pin"
  )
  prod <- tibble::tribble(
    ~year , ~polity_code    , ~item_prod_code , ~item_cbs_code , ~unit    , ~value ,
    1960L , "ESP-1800-2025" , "15"            ,          2511L , "tonnes" ,    500 ,
    1960L , "ESP-1800-2025" , "15"            ,          2511L , "ha"     ,    250 ,
    1961L , "ESP-1800-2025" , "15"            ,          2511L , "tonnes" ,   1000 ,
    1961L , "ESP-1800-2025" , "15"            ,          2511L , "ha"     ,    500
  )

  testthat::local_mocked_bindings(
    .extract_cb = function(pin_alias, years = NULL, ...) {
      state$cb_pins <- c(state$cb_pins, pin_alias)
      out <- .ci_make_cb_extract(pin_alias)
      if (identical(pin_alias, "faostat-fbs-new")) {
        attr(out, "whep_access") <- "restricted"
      }
      out
    },
    .cbs_palm_support = function(extracts, years) {
      list(years = years, n_src = length(extracts))
    },
    .fbs_rebase_factors = function(fbs_new, fbs_old, basis) {
      state$rebase_args <- list(basis = basis)
      tibble::tibble(basis = basis)
    },
    .warn_fbs_rebase_absent = function(fbs_new, fbs_rebase, basis) {
      state$warn_args <- list(basis = basis, n = nrow(fbs_rebase))
      invisible(NULL)
    },
    .extract_fao = function(pin, years = NULL, keep_elements = NULL, ...) {
      state$fao_args <- list(
        pin = pin,
        years = years,
        keep_elements = keep_elements
      )
      out <- tibble::tibble(year = 1961L, value = 10)
      attr(out, "source_accounts") <- acct_tbl
      out
    },
    .cbs_silk_mass_basis = function(data, basis, duplicate_use = NULL) {
      state$silk_args <- list(basis = basis, duplicate_use = duplicate_use)
      # Deliberately strip attributes to verify source_accounts is restored.
      tibble::tibble(year = data$year, value = data$value)
    },
    .cbs_tobacco_leaf_use = function(data, mode) {
      state$tob_arg <- mode
      tibble::tibble(year = data$year, value = data$value * 2)
    },
    .read_fao_trade = function(years = NULL) fao_trade_tbl,
    .trade_silk_mass_basis = function(data, basis) {
      state$trade_silk <- basis
      data
    },
    .read_fishstat_trade = function(years = NULL) {
      tibble::tibble(year = years, flow = "fish")
    },
    .hist_trade_world_reference = function(fao_trade) {
      tibble::tibble(ref_kind = "world", n = nrow(fao_trade))
    },
    .hist_trade_reporter_reference = function(fao_trade) {
      tibble::tibble(ref_kind = "reporter", n = nrow(fao_trade))
    },
    .read_historical_trade = function(
      years = NULL,
      reference = NULL,
      scale_screen = NULL,
      reporter_reference = NULL
    ) {
      state$hist_args <- list(
        years = years,
        reference = reference,
        scale_screen = scale_screen,
        reporter_reference = reporter_reference
      )
      tibble::tibble(year = 1960L, value = 5)
    },
    .read_gdp_pop = function(years = NULL) {
      out <- tibble::tibble(year = years, pop = 100)
      attr(out, "whep_access") <- "restricted"
      out
    },
    get_primary_residues = function(production = NULL, years = NULL, ...) {
      res_full
    },
    .read_land_areas_wide = function(years = NULL) {
      tibble::tibble(year = years, agriland = 10)
    },
    .package = "whep"
  )

  out <- whep:::.cbs_read_inputs(
    prod,
    years = 1960:1961,
    hist_trade_scale = "drop",
    silk_basis = "raw_silk",
    silk_duplicate_use = "equal_only",
    tobacco_leaf_use = "one_to_one",
    fbs_trade_basis = "nuts_only",
    residue_backcast = "production_ratio",
    aggregate_proxy = "none"
  )

  expected_names <- c(
    "fbs_new",
    "fbs_old",
    "palm_support",
    "cbs_crops",
    "cbs_animals",
    "cbs_new",
    "fao_trade",
    "fishstat_trade",
    "trade_hist",
    "gdp_pop",
    "primary_cbs",
    "primary_cbs_area",
    "crop_residues",
    "residue_feed_kgdm",
    "residue_backcast",
    "land_areas_wide",
    "fbs_rebase"
  )
  testthat::expect_identical(names(out), expected_names)

  # All 4 CB pins fetched when .cb_extracts absent.
  testthat::expect_identical(
    state$cb_pins,
    c(
      "faostat-fbs-new",
      "faostat-fbs-old",
      "faostat-cbs-old-crops",
      "faostat-cbs-old-animal"
    )
  )
  testthat::expect_identical(
    state$fao_args$keep_elements,
    c("Processed", "Residuals")
  )
  testthat::expect_identical(state$silk_args$basis, "raw_silk")
  testthat::expect_identical(state$silk_args$duplicate_use, "equal_only")
  testthat::expect_identical(state$tob_arg, "one_to_one")
  testthat::expect_identical(state$trade_silk, "raw_silk")
  testthat::expect_identical(state$rebase_args$basis, "nuts_only")
  testthat::expect_identical(state$warn_args$basis, "nuts_only")
  testthat::expect_identical(state$hist_args$scale_screen, "drop")
  testthat::expect_identical(state$hist_args$reference$ref_kind, "world")
  testthat::expect_identical(
    state$hist_args$reporter_reference$ref_kind,
    "reporter"
  )

  # source_accounts survived silk/tobacco transformations; restricted marks stay.
  testthat::expect_identical(attr(out$cbs_new, "source_accounts"), acct_tbl)
  testthat::expect_equal(out$cbs_new$value, 20)
  testthat::expect_identical(attr(out$fbs_new, "whep_access"), "restricted")
  testthat::expect_identical(attr(out$fao_trade, "whep_access"), "restricted")
  testthat::expect_identical(attr(out$gdp_pop, "whep_access"), "restricted")

  # 1962 residue filtered out; 1960 back-cast and 1961 observed both reach kgdm.
  testthat::expect_identical(unique(as.integer(out$crop_residues$year)), 1961L)
  testthat::expect_setequal(
    as.integer(out$residue_feed_kgdm$year),
    c(1960L, 1961L)
  )
  testthat::expect_identical(
    unique(out$residue_backcast$source),
    "historical_residue_production_ratio"
  )

  # Reuse branch: valid .cb_extracts skips all 4 .extract_cb() reads.
  state$cb_pins <- character()
  attr(prod, ".cb_extracts") <- .ci_valid_cb_extracts()
  out_cached <- whep:::.cbs_read_inputs(prod, years = 1960:1961)
  testthat::expect_length(state$cb_pins, 0L)
  testthat::expect_identical(out_cached$fbs_new$tag, "fbs_new")
  testthat::expect_identical(out_cached$cbs_animals$tag, "cbs_animals")

  # Invalid .cb_extracts (stale stock_convention) falls back to fresh reads.
  bad_cache <- .ci_valid_cb_extracts()
  attr(bad_cache$fbs_old, "stock_convention") <- "withdrawal_positive"
  attr(prod, ".cb_extracts") <- bad_cache
  whep:::.cbs_read_inputs(prod, years = 1960:1961)
  testthat::expect_length(state$cb_pins, 4L)
})

# -- .read_gdp_pop, .enrich_primary_item_cbs, .cbs_carry_legacy_geo ------------

testthat::test_that(".read_gdp_pop renames Year to year and tolerates lowercase year", {
  seen <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    .read_input = function(alias, years = NULL, year_col = NULL, ...) {
      seen$call <- list(alias = alias, years = years, year_col = year_col)
      data.table::data.table(
        Year = c(2000L, 2001L),
        area = c("Spain", "Spain"),
        iso3c = c("ESP", "ESP"),
        pop = c(40, 41)
      )
    },
    .package = "whep"
  )

  out <- whep:::.read_gdp_pop(years = 2000:2001)
  testthat::expect_identical(seen$call$alias, "gdp-population")
  testthat::expect_identical(seen$call$years, 2000:2001)
  testthat::expect_identical(seen$call$year_col, "Year")
  testthat::expect_true("year" %in% names(out))
  testthat::expect_false("Year" %in% names(out))
  testthat::expect_identical(out$area, c("Spain", "Spain"))

  testthat::local_mocked_bindings(
    .read_input = function(...) {
      data.table::data.table(year = 2000L, pop = 40)
    },
    .package = "whep"
  )
  out_lower <- whep:::.read_gdp_pop(years = 2000L)
  testthat::expect_identical(names(out_lower), c("year", "pop"))
})

testthat::test_that(".enrich_primary_item_cbs handles item_cbs, item_cbs_name, and code-only", {
  # 1. Already has item_cbs: returned untouched without .x/.y suffixes.
  with_cbs <- tibble::tibble(item_cbs_code = 2511L, item_cbs = "Custom Wheat")
  out1 <- whep:::.enrich_primary_item_cbs(with_cbs)
  testthat::expect_identical(out1, with_cbs)

  # 2. Has item_cbs_name: renamed directly to item_cbs.
  with_nm <- tibble::tibble(item_cbs_code = 2511L, item_cbs_name = "Wheat Alt")
  out2 <- whep:::.enrich_primary_item_cbs(with_nm)
  testthat::expect_identical(names(out2), c("item_cbs_code", "item_cbs"))
  testthat::expect_identical(out2$item_cbs, "Wheat Alt")

  # 3. Code only: enriched via add_item_cbs_name() and renamed.
  code_only <- tibble::tibble(item_cbs_code = c(2511L, 2552L))
  out3 <- whep:::.enrich_primary_item_cbs(code_only)
  testthat::expect_true("item_cbs" %in% names(out3))
  testthat::expect_false("item_cbs_name" %in% names(out3))
  testthat::expect_false(anyNA(out3$item_cbs))
})

testthat::test_that(".cbs_carry_legacy_geo attaches area_code without duplication or type mismatch", {
  # Early returns when src lacks area_code or out already has area_code.
  out_tbl <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    v = 1
  )
  testthat::expect_identical(
    whep:::.cbs_carry_legacy_geo(out_tbl, out_tbl),
    out_tbl
  )
  out_with_ac <- dplyr::mutate(out_tbl, area_code = 203L)
  testthat::expect_identical(
    whep:::.cbs_carry_legacy_geo(out_with_ac, out_with_ac),
    out_with_ac
  )

  # Deduplicates src, ignores NA polity_code, coerces year integer <-> double.
  src_dbl <- tibble::tribble(
    ~year , ~polity_code    , ~area_code ,
    2010  , "ESP-1800-2025" ,       203L ,
    2010  , "ESP-1800-2025" ,       203L ,
    2010  , NA_character_   ,       999L
  )
  out_dt_int <- data.table::data.table(
    year = c(2010L, 2010L),
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    v = c(1, 2)
  )
  got_dt <- whep:::.cbs_carry_legacy_geo(out_dt_int, src_dbl)
  testthat::expect_true(data.table::is.data.table(got_dt))
  testthat::expect_identical(nrow(got_dt), 2L)
  testthat::expect_identical(got_dt$area_code, c(203L, NA_integer_))

  # Double year in tibble output with integer year in src.
  src_int <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    area_code = 203L
  )
  out_tbl_dbl <- tibble::tibble(
    year = 2010,
    polity_code = "ESP-1800-2025",
    v = 5
  )
  got_tbl <- whep:::.cbs_carry_legacy_geo(out_tbl_dbl, src_int)
  testthat::expect_s3_class(got_tbl, "tbl_df")
  testthat::expect_identical(got_tbl$area_code, 203L)

  # Empty output preserves schema cleanly.
  got_empty <- whep:::.cbs_carry_legacy_geo(out_tbl_dbl[0L, ], src_int)
  testthat::expect_identical(nrow(got_empty), 0L)
  testthat::expect_true("area_code" %in% names(got_empty))
})

# -- .primary_to_cbs & .primary_to_cbs_area ------------------------------------

testthat::test_that(".primary_to_cbs duplicates all 5 fodder codes, filters unknown polities, and folds flags", {
  prim <- tibble::tribble(
    ~year , ~polity_code    , ~item_cbs_code , ~unit    , ~value , ~fao_flag    ,
    2015L , "ESP-1800-2025" ,          2000L , "tonnes" ,    100 , "A"          ,
    2015L , "ESP-1800-2025" ,          2001L , "tonnes" ,    200 , "A"          ,
    2015L , "ESP-1800-2025" ,          2002L , "tonnes" ,    300 , "E"          ,
    2015L , "ESP-1800-2025" ,          2003L , "tonnes" ,    400 , "I"          ,
    2015L , "ESP-1800-2025" ,          3002L , "tonnes" ,    500 , "A"          ,
    2015L , "ESP-1800-2025" ,          2511L , "tonnes" ,    600 , "A"          ,
    2015L , "ESP-1800-2025" ,          2511L , "tonnes" ,    400 , NA_character_ ,
    2015L , "ESP-1800-2025" ,          2511L , "ha"     ,    300 , "A"          ,
    2015L , "ESP-1800-2025" ,          2511L , "heads"  ,     50 , "A"          ,
    2015L , "ESP-1800-2025" ,     NA_integer_, "tonnes" ,    999 , "A"          ,
    2015L , NA_character_   ,          2511L , "tonnes" ,    888 , "A"          ,
    2015L , "FAKE-1900-2025",          2511L , "tonnes" ,    777 , "A"
  )

  out <- whep:::.primary_to_cbs(prim) |> tibble::as_tibble()
  fodder_codes <- c(2000L, 2001L, 2002L, 2003L, 3002L)

  testthat::expect_true(all(out$unit == "tonnes"))
  testthat::expect_false("FAKE-1900-2025" %in% out$polity_code)
  testthat::expect_false(anyNA(out$item_cbs_code))
  testthat::expect_false(anyNA(out$polity_code))

  # Every fodder code appears in both production and feed with matching values.
  fod_prod <- dplyr::filter(
    out,
    .data$item_cbs_code %in% fodder_codes,
    .data$element == "production"
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  fod_feed <- dplyr::filter(
    out,
    .data$item_cbs_code %in% fodder_codes,
    .data$element == "feed"
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_identical(as.integer(fod_prod$item_cbs_code), fodder_codes)
  testthat::expect_identical(as.integer(fod_feed$item_cbs_code), fodder_codes)
  testthat::expect_equal(fod_feed$value, fod_prod$value)
  testthat::expect_identical(fod_feed$fao_flag, fod_prod$fao_flag)

  # Wheat 2511: production only, sum = 1000, unflagged part blocks flag -> NA.
  wheat <- dplyr::filter(out, .data$item_cbs_code == 2511L)
  testthat::expect_identical(nrow(wheat), 1L)
  testthat::expect_identical(wheat$element, "production")
  testthat::expect_equal(wheat$value, 1000)
  testthat::expect_true(is.na(wheat$fao_flag))

  # Empty input returns 0 rows cleanly.
  out0 <- whep:::.primary_to_cbs(prim[0L, ])
  testthat::expect_identical(nrow(out0), 0L)
})

testthat::test_that(".primary_to_cbs_area aggregates ha only without splitting on area labels", {
  prim <- tibble::tribble(
    ~year , ~polity_code    , ~area             , ~item_cbs_code , ~unit    , ~value ,
    2015L , "ESP-1800-2025" , "Spain"           ,          2511L , "ha"     ,    300 ,
    2015L , "ESP-1800-2025" , "Spain (variant)" ,          2511L , "ha"     ,    200 ,
    2015L , "ESP-1800-2025" , "Spain"           ,          2511L , "tonnes" ,   1000 ,
    2015L , "ESP-1800-2025" , "Spain"           ,     NA_integer_, "ha"     ,    999 ,
    2015L , NA_character_   , "Missing"         ,          2511L , "ha"     ,    888
  )

  out <- whep:::.primary_to_cbs_area(prim) |> tibble::as_tibble()
  testthat::expect_identical(nrow(out), 1L)
  testthat::expect_equal(out$area_ha, 500)
  testthat::expect_false("area" %in% names(out))

  # Tonnes-only input yields 0 rows with area_ha column.
  out0 <- whep:::.primary_to_cbs_area(dplyr::filter(
    prim,
    .data$unit == "tonnes"
  ))
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_true("area_ha" %in% names(out0))
})

# -- Residue bridge, region lookup, expansion, collapse, and split -------------

testthat::test_that(".residue_krausmann_bridge builds category weights and handles edge inputs", {
  bridge <- whep:::.residue_krausmann_bridge()
  testthat::expect_true(all(
    c("item_cbs_code_crop", "item_prod_code", "category_weight") %in%
      names(bridge)
  ))
  testthat::expect_gt(nrow(bridge), 50L)
  testthat::expect_true(all(bridge$category_weight >= 1L))
  b2570 <- dplyr::filter(bridge, .data$item_cbs_code_crop == 2570L)
  testthat::expect_identical(nrow(b2570), 2L)

  # All-NA Cat_Krausmann returns exact typed 0-row tibble.
  na_items <- tibble::tibble(
    item_cbs_code = c(2511L, 2514L),
    item_prod_code = c("15", "56"),
    Cat_Krausmann = c(NA_character_, NA_character_)
  )
  out_empty <- whep:::.residue_krausmann_bridge(na_items)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_type(out_empty$item_cbs_code_crop, "integer")
  testthat::expect_type(out_empty$item_prod_code, "character")
  testthat::expect_type(out_empty$category_weight, "integer")

  # Custom items: counts weights per (cbs, category), picks first prod code,
  # and tolerates NA item_cbs_code.
  custom <- tibble::tribble(
    ~item_cbs_code , ~item_prod_code , ~Cat_Krausmann ,
    2570L          , "263"           , "Oilcrops_A"   ,
    2570L          , "264"           , "Oilcrops_A"   ,
    2570L          , "265"           , "Oilcrops_B"   ,
    NA_integer_    , "999"           , "Other"        ,
    2511L          , "15"            , NA_character_
  )
  out_c <- whep:::.residue_krausmann_bridge(custom)
  testthat::expect_identical(nrow(out_c), 3L)
  out_2570 <- dplyr::filter(out_c, .data$item_cbs_code_crop == 2570L)
  testthat::expect_identical(out_2570$item_prod_code, c("263", "265"))
  testthat::expect_identical(out_2570$category_weight, c(2L, 1L))
  testthat::expect_true(anyNA(out_c$item_cbs_code_crop))
})

testthat::test_that(".residue_destiny_regions, .attach_polity_residue_regions, and pair compression work", {
  reg <- whep:::.residue_destiny_regions()
  testthat::expect_true(all(
    c("area_code", "region_krausmann", "region_un_sub") %in% names(reg)
  ))
  testthat::expect_true(351L %in% reg$area_code)
  testthat::expect_true(is.na(reg$region_un_sub[reg$area_code == 351L]))
  testthat::expect_false(is.na(reg$region_krausmann[reg$area_code == 351L]))

  # polity_code attachment & non-overwriting of pre-supplied columns.
  df_pol <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "UNKNOWN-9999"),
    region_krausmann = c("Custom_K", NA_character_)
  )
  att_pol <- whep:::.attach_polity_residue_regions(df_pol)
  testthat::expect_identical(att_pol$region_krausmann[1L], "Custom_K")
  testthat::expect_false(is.na(att_pol$region_un_sub[1L]))
  testthat::expect_true(is.na(att_pol$region_un_sub[2L]))

  # reporting_polity_code fallback when polity_code absent.
  df_rep <- tibble::tibble(reporting_polity_code = "ESP-1800-2025")
  att_rep <- whep:::.attach_polity_residue_regions(df_rep)
  testthat::expect_false(is.na(att_rep$region_krausmann))
  testthat::expect_false(is.na(att_rep$region_un_sub))

  # Neither polity column -> returned unchanged.
  df_plain <- tibble::tibble(area_code = 203L)
  testthat::expect_identical(
    whep:::.attach_polity_residue_regions(df_plain),
    df_plain
  )

  # Pair compression: two polities in the same regions share one pair_id;
  # unknown polities map to (NA, NA).
  pairs <- whep:::.residue_polity_pairs(
    c("ESP-1800-2025", "ESP-1800-2025", "USA-1959-2025", "NO-SUCH-POL")
  )
  testthat::expect_identical(pairs$pair_id[1L], pairs$pair_id[2L])
  testthat::expect_false(identical(pairs$pair_id[1L], pairs$pair_id[3L]))
  unk_id <- pairs$pair_id[4L]
  testthat::expect_true(is.na(pairs$pair_rk[unk_id]))
  testthat::expect_true(is.na(pairs$pair_ru[unk_id]))
})

testthat::test_that(".residue_expand_bridge covers empty, 1:1, single-hit, and multi-category paths", {
  bridge_1to1 <- tibble::tribble(
    ~item_cbs_code_crop , ~item_prod_code , ~category_share ,
    2511L               , "15"            ,               1
  )
  bridge_multi <- tibble::tribble(
    ~item_cbs_code_crop , ~item_prod_code , ~category_share ,
    2511L               , "15"            ,            1.00 ,
    2570L               , "263"           ,            0.75 ,
    2570L               , "265"           ,            0.25
  )

  # 1. Empty input (with and without optional columns).
  exp0 <- whep:::.residue_expand_bridge(
    integer(),
    double(),
    character(),
    character(),
    bridge_multi,
    year = integer()
  )
  testthat::expect_identical(nrow(exp0), 0L)
  testthat::expect_true(all(
    c(
      ".residue_row",
      "item_prod_code",
      "residue_dm_t",
      "region_krausmann",
      "region_un_sub",
      "year"
    ) %in%
      names(exp0)
  ))
  exp0_min <- whep:::.residue_expand_bridge(
    integer(),
    double(),
    NULL,
    NULL,
    bridge_multi
  )
  testthat::expect_identical(
    names(exp0_min),
    c(".residue_row", "item_prod_code", "residue_dm_t")
  )

  # 2. Unique-crop bridge fast path.
  exp1 <- whep:::.residue_expand_bridge(
    c(2511L, 9999L),
    c(100, 50),
    c("WE", "WE"),
    c("SE", "SE"),
    bridge_1to1,
    year = c(2020L, 2020L)
  )
  testthat::expect_identical(exp1$.residue_row, c(1L, 2L))
  testthat::expect_identical(exp1$item_prod_code, c("15", NA_character_))
  testthat::expect_equal(exp1$residue_dm_t, c(100, NA_real_))

  # 3. Multi-category bridge, all requested crops have cnt == 1.
  exp_cnt1 <- whep:::.residue_expand_bridge(
    c(2511L, 9999L),
    c(200, 80),
    c("WE", "SA"),
    NULL,
    bridge_multi
  )
  testthat::expect_identical(exp_cnt1$.residue_row, c(1L, 2L))
  testthat::expect_equal(exp_cnt1$residue_dm_t, c(200, NA_real_))
  testthat::expect_false("region_un_sub" %in% names(exp_cnt1))

  # 4. Multi-category bridge with 2570 spanning 2 rows (0.75 / 0.25 shares).
  exp_multi <- whep:::.residue_expand_bridge(
    c(2511L, 2570L, 9999L),
    c(100, 400, 50),
    c("WE", "SA", "WE"),
    c("SE", "SA", "SE"),
    bridge_multi,
    year = c(2019L, 2020L, 2021L)
  )
  testthat::expect_identical(exp_multi$.residue_row, c(1L, 2L, 2L, 3L))
  testthat::expect_identical(
    exp_multi$item_prod_code,
    c("15", "263", "265", NA_character_)
  )
  testthat::expect_equal(exp_multi$residue_dm_t, c(100, 300, 100, NA_real_))
  testthat::expect_identical(exp_multi$year, c(2019L, 2020L, 2020L, 2021L))
})

testthat::test_that(".collapse_residue_destiny handles empty, sorted, permuted, and mixed rows", {
  # Empty dest with n_res > 0 returns NA vectors of length n_res.
  c_empty <- whep:::.collapse_residue_destiny(tibble::tibble(), 3L)
  testthat::expect_equal(c_empty$recovered, rep(NA_real_, 3L))
  testthat::expect_equal(c_empty$method_residue_destiny, rep(NA_character_, 3L))

  # Sorted fast path with NA zero-replacement.
  sorted_dest <- tibble::tribble(
    ~.residue_row , ~residue_feed_dm_t , ~residue_bedding_dm_t , ~residue_burn_dm_t , ~method_residue_destiny , ~method_residue_recovery ,
    1L            ,                 10 ,                     5 ,                 15 , "recovery_regional"     , "wirsenius"              ,
    2L            ,           NA_real_ ,              NA_real_ ,           NA_real_ , "recovery_regional"     , "wirsenius"
  )
  c_sorted <- whep:::.collapse_residue_destiny(sorted_dest, 2L)
  testthat::expect_equal(c_sorted$recovered, c(30, 0))
  testthat::expect_equal(c_sorted$feed_dm_t, c(10, 0))

  # Permuted 1:1 fast path reorders cleanly back to 1..n_res.
  perm_dest <- sorted_dest[c(2L, 1L), ]
  c_perm <- whep:::.collapse_residue_destiny(perm_dest, 2L)
  testthat::expect_equal(c_perm$recovered, c(30, 0))
  testthat::expect_equal(c_perm$feed_dm_t, c(10, 0))

  # Mixed path: row 1 duplicated (summed), row 2 missing (NA), row 3 unique.
  mixed_dest <- tibble::tribble(
    ~.residue_row , ~residue_feed_dm_t , ~residue_bedding_dm_t , ~residue_burn_dm_t , ~method_residue_destiny , ~method_residue_recovery ,
    1L            ,                 10 ,                     2 ,                  8 , "m_first"               , "r_first"                ,
    1L            ,                  5 ,                     3 ,                  2 , "m_second"              , "r_second"               ,
    3L            ,                  4 ,                     1 ,                  5 , "m_three"               , "r_three"
  )
  c_mix <- whep:::.collapse_residue_destiny(mixed_dest, 3L)
  testthat::expect_equal(c_mix$recovered, c(30, NA_real_, 10))
  testthat::expect_equal(c_mix$feed_dm_t, c(15, NA_real_, 4))
  testthat::expect_identical(
    c_mix$method_residue_destiny,
    c("m_first", NA_character_, "m_three")
  )
  testthat::expect_identical(
    c_mix$method_residue_recovery,
    c("r_first", NA_character_, "r_three")
  )
})

testthat::test_that(".residue_recovered_split grid fast-path matches rowwise fallback across modes", {
  res_pol <- tibble::tribble(
    ~year , ~polity_code    , ~item_cbs_code_crop , ~item_cbs_code_residue , ~value ,
    2020L , "ESP-1800-2025" ,               2511L ,                  2105L ,   1000 ,
    2020L , "ESP-1800-2025" ,               2570L ,                  2106L ,    800 ,
    2020L , "IND-1949-2025" ,               2511L ,                  2105L ,   1500 ,
    2020L , "IND-1949-2025" ,               2570L ,                  2106L ,    600
  )
  # Pre-attaching region columns forces the rowwise path.
  res_rowwise <- whep:::.attach_polity_residue_regions(res_pol)
  grid_out <- whep:::.residue_recovered_split(res_pol, warn = FALSE)
  row_out <- whep:::.residue_recovered_split(res_rowwise, warn = FALSE)

  testthat::expect_equal(
    grid_out$recovered,
    row_out$recovered,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    grid_out$feed_dm_t,
    row_out$feed_dm_t,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    grid_out$method_residue_destiny,
    row_out$method_residue_destiny
  )

  # reporting_polity_code input gives exact parity with polity_code.
  res_rep <- dplyr::rename(res_pol, reporting_polity_code = "polity_code")
  rep_out <- whep:::.residue_recovered_split(res_rep, warn = FALSE)
  testthat::expect_equal(
    rep_out$recovered,
    grid_out$recovered,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    rep_out$feed_dm_t,
    grid_out$feed_dm_t,
    tolerance = 1e-12
  )

  # method_destiny = "shares" routes through rowwise path.
  sh_out <- suppressWarnings(whep:::.residue_recovered_split(
    res_pol,
    warn = FALSE,
    method_destiny = "shares"
  ))
  testthat::expect_true(all(sh_out$method_residue_destiny == "shares"))
  testthat::expect_true(all(sh_out$recovered >= sh_out$feed_dm_t))

  # Positive capped wirsenius bedding triggers grid NULL -> rowwise fallback.
  testthat::with_mocked_bindings(
    {
      testthat::expect_warning(
        cap_out <- whep:::.residue_recovered_split(
          res_pol[1L, ],
          warn = FALSE,
          bedding = "wirsenius"
        ),
        class = "whep_bedding_capped"
      )
      testthat::expect_equal(
        cap_out$recovered,
        grid_out$recovered[1L],
        tolerance = 1e-12
      )
    },
    .wirsenius_bedding_share = function() 0.99,
    .package = "whep"
  )

  # Bridge with NA crop code skips grid and succeeds via rowwise fallback.
  bridge_with_na <- dplyr::bind_rows(
    whep:::.residue_krausmann_bridge(),
    tibble::tibble(
      item_cbs_code_crop = NA_integer_,
      item_prod_code = "999",
      category_weight = 1L
    )
  )
  testthat::with_mocked_bindings(
    {
      na_br_out <- whep:::.residue_recovered_split(res_pol, warn = FALSE)
      testthat::expect_equal(
        na_br_out$recovered,
        grid_out$recovered,
        tolerance = 1e-12
      )
    },
    .residue_krausmann_bridge = function(...) bridge_with_na,
    .package = "whep"
  )

  # Unrecovered real crop (beans 2546 in ESP) emits warning when warn = TRUE.
  zero_rec <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1800-2025",
    item_cbs_code_crop = 2546L,
    value = 2e6
  )
  testthat::expect_warning(
    z_out <- whep:::.residue_recovered_split(zero_rec, warn = TRUE),
    "1 crop-residue row recover nothing.*2 Mt over 1 crop item"
  )
  testthat::expect_equal(z_out$recovered, 0)
  testthat::expect_no_warning(
    whep:::.residue_recovered_split(zero_rec, warn = FALSE)
  )

  # Grid unmatched warning counts repeated rows in the same cell, sums non-NA
  # mass, and formats NA regions as "<no region>".
  unm_grid <- tibble::tribble(
    ~year , ~polity_code    , ~item_cbs_code_crop , ~value   ,
    2020L , NA_character_   ,               2511L ,      2e6 ,
    2020L , NA_character_   ,               2511L ,      3e6 ,
    2020L , NA_character_   ,               2511L , NA_real_ ,
    2020L , "ESP-1800-2025" ,             999999L ,      1e6
  )
  w_unm <- testthat::capture_warnings(
    out_ug <- whep:::.residue_recovered_split(unm_grid, warn = FALSE)
  )
  testthat::expect_equal(out_ug$recovered, c(0, 0, 0, 0))
  testthat::expect_true(any(grepl("<no region>", w_unm, fixed = TRUE)))
  testthat::expect_true(any(grepl("4", w_unm, fixed = TRUE)))
  testthat::expect_true(any(grepl("5 Mt", w_unm, fixed = TRUE)))
})

testthat::test_that(".warn_unrecovered_residue stays silent on healthy rows and warns on zero recovery", {
  ok <- tibble::tibble(
    item_cbs_code_crop = c(2511L, 2514L),
    value = c(1e6, 0),
    recovered = c(5e5, 0)
  )
  testthat::expect_no_warning(
    res_ok <- whep:::.warn_unrecovered_residue(ok)
  )
  testthat::expect_null(res_ok)

  bad <- tibble::tibble(
    item_cbs_code_crop = c(2546L, 2546L, 2511L),
    value = c(1e6, 2e6, 5e5),
    recovered = c(0, 0, 2e5)
  )
  testthat::expect_warning(
    whep:::.warn_unrecovered_residue(bad),
    "2 crop-residue rows recover nothing.*3 Mt over 1 crop item"
  )

  # NA value with recovered == 0 must not trigger a spurious warning or inflate
  # the count when mixed with genuine positive zero-recovery rows.
  na_only <- tibble::tibble(
    item_cbs_code_crop = c(2511L, 2514L),
    value = c(NA_real_, NA_real_),
    recovered = c(0, NA_real_)
  )
  testthat::expect_no_warning(
    res_na <- whep:::.warn_unrecovered_residue(na_only)
  )
  testthat::expect_null(res_na)

  mixed_na <- tibble::tibble(
    item_cbs_code_crop = c(2511L, 2546L),
    value = c(NA_real_, 2e6),
    recovered = c(0, 0)
  )
  testthat::expect_warning(
    whep:::.warn_unrecovered_residue(mixed_na),
    "1 crop-residue row recover nothing.*2 Mt over 1 crop item"
  )

  empty <- tibble::tibble(
    item_cbs_code_crop = integer(),
    value = double(),
    recovered = double()
  )
  testthat::expect_no_warning(whep:::.warn_unrecovered_residue(empty))
})

testthat::test_that(".residue_cbs_elements conserves mass for feed items and keeps firewood fuel-only", {
  testthat::skip_if_not_installed("pointblank")

  res <- tibble::tribble(
    ~year , ~polity_code    , ~item_cbs_code_crop , ~item_cbs_code_residue , ~value ,
    2020L , "ESP-1800-2025" ,               2511L ,                  2105L ,   1000 ,
    2020L , "IND-1949-2025" ,               2570L ,                  2106L ,    800 ,
    2020L , "ESP-1800-2025" ,               2511L ,                  2107L ,    600 ,
    2020L , "ESP-1800-2025" ,               2546L ,                  2105L ,    500
  )

  out <- suppressWarnings(whep:::.residue_cbs_elements(res))
  testthat::expect_false(any(c("recovered", "feed_dm_t") %in% names(out)))
  testthat::expect_false(2546L %in% out$item_cbs_code_crop)

  # Firewood (2107) never emits feed; production == other_uses.
  fw <- dplyr::filter(out, .data$item_cbs_code_residue == 2107L)
  testthat::expect_setequal(fw$element, c("production", "other_uses"))
  testthat::expect_equal(
    fw$value[fw$element == "production"],
    fw$value[fw$element == "other_uses"]
  )

  # Mass conservation across all residue items: production == feed + other_uses.
  wide <- out |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code_crop",
      "item_cbs_code_residue",
      "element",
      "value"
    ) |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0
    )
  pointblank::expect_col_vals_expr(
    wide,
    rlang::expr(dplyr::near(production, feed + other_uses, tol = 1e-10))
  )

  # Fraction bedding keeps total recovered mass conserved.
  out_bed <- suppressWarnings(whep:::.residue_cbs_elements(
    res[1L, ],
    bedding = "fraction",
    bedding_fraction = 0.25
  ))
  testthat::expect_equal(
    out_bed$value[out_bed$element == "production"],
    sum(out_bed$value[out_bed$element %in% c("feed", "other_uses")])
  )
})

testthat::test_that(".read_crop_residues aggregates multi-crop residues, filters years, and handles unmapped codes", {
  res_pol <- tibble::tribble(
    ~year , ~polity_code    , ~item_cbs_code_crop , ~item_cbs_code_residue , ~value ,
    2019L , "ESP-1800-2025" ,               2511L ,                  2105L ,   1000 ,
    2020L , "ESP-1800-2025" ,               2511L ,                  2105L ,   1000 ,
    2020L , "ESP-1800-2025" ,               2513L ,                  2105L ,    500 ,
    2020L , "ESP-1800-2025" ,               2511L ,                  2107L ,    400 ,
    2020L , "ESP-1800-2025" ,               2511L ,                999999L ,    300
  )

  out <- whep:::.read_crop_residues(years = 2020L, residues = res_pol) |>
    tibble::as_tibble()
  testthat::expect_identical(unique(as.integer(out$year)), 2020L)
  testthat::expect_identical(names(out)[1:3], c("year", "polity_code", "area"))
  testthat::expect_false(any(
    c("area_code", "polity_area_code") %in% names(out)
  ))
  testthat::expect_false(999999L %in% out$item_cbs_code)

  # Wheat + Barley straw collapsed into one Straw row per element.
  straw <- dplyr::filter(out, .data$item_cbs_code == 2105L)
  testthat::expect_identical(
    nrow(straw),
    length(unique(straw$element))
  )
  testthat::expect_equal(
    straw$value[straw$element == "production"],
    sum(straw$value[straw$element %in% c("feed", "other_uses")])
  )

  # Legacy mode warns on unmapped area_code, drops it, and preserves column order.
  res_leg <- tibble::tribble(
    ~year , ~area_code , ~item_cbs_code_crop , ~item_cbs_code_residue , ~value ,
    2020L ,       203L ,               2511L ,                  2105L ,   1000 ,
    2020L ,     99999L ,               2511L ,                  2105L ,    500
  )
  out_leg <- suppressWarnings(
    whep:::.read_crop_residues(residues = res_leg)
  ) |>
    tibble::as_tibble()
  testthat::expect_identical(
    names(out_leg)[1:3],
    c("year", "area_code", "area")
  )
  testthat::expect_identical(unique(out_leg$area_code), 203L)
  testthat::expect_identical(out_leg$polity_area_code, out_leg$area_code)
  testthat::expect_false(99999L %in% out_leg$area_code)
})

# -- Pre-1961 crop-residue back-cast helpers -----------------------------------

testthat::test_that("residue backcast choice, source, empty schema, and basis helpers work", {
  testthat::expect_identical(
    whep:::.cbs_residue_backcast_choices(),
    c("own_method", "production_ratio", "area_rate")
  )
  testthat::expect_identical(
    whep:::.residue_backcast_source("area_rate"),
    "historical_residue_area_rate"
  )

  e_pol <- whep:::.empty_residue_backcast(legacy_geo = FALSE)
  e_leg <- whep:::.empty_residue_backcast(legacy_geo = TRUE)
  testthat::expect_identical(nrow(e_pol), 0L)
  testthat::expect_false("area_code" %in% names(e_pol))
  testthat::expect_identical(
    names(e_leg)[1:3],
    c("year", "area_code", "polity_code")
  )

  members <- whep:::.row_member_polities()
  testthat::expect_gt(length(members), 10L)
  testthat::expect_false("ROW-1850-2025" %in% members)
  testthat::expect_false(anyNA(members))

  # Basis mapping across all 3 methods and special malaysia_nbs_per_hectare rule.
  methods_in <- c(
    "ensemble",
    "ipcc",
    "ratio",
    "malaysia_nbs_per_hectare",
    "pin",
    "other"
  )
  testthat::expect_identical(
    whep:::.residue_backcast_basis(methods_in, "own_method"),
    c("ensemble", "ipcc", "ratio", "area", "production", "production")
  )
  testthat::expect_identical(
    whep:::.residue_backcast_basis(methods_in, "production_ratio"),
    rep("production", length(methods_in))
  )
  testthat::expect_identical(
    whep:::.residue_backcast_basis(methods_in, "area_rate"),
    rep("area", length(methods_in))
  )
})

testthat::test_that(".residue_backcast_crops, .residue_basis_values, and .residue_backcast_proxy handle partial units", {
  # Tonnes-only primary fills area_ha with NA; ha-only fills production_t with NA.
  tonnes_only <- tibble::tribble(
    ~year , ~polity_code    , ~item_prod_code , ~item_cbs_code , ~unit    , ~value ,
    1960L , "ESP-1800-2025" , "15"            ,          2511L , "tonnes" ,     60 ,
    1960L , "ESP-1800-2025" , "15"            ,          2511L , "heads"  ,     10 ,
    1961L , "ESP-1800-2025" , "15"            ,          2511L , "tonnes" ,    100
  )
  crops_t <- whep:::.residue_backcast_crops(tonnes_only, 1960:1961)
  testthat::expect_true(all(c("production_t", "area_ha") %in% names(crops_t)))
  testthat::expect_equal(crops_t$production_t, c(60, 100))
  testthat::expect_true(all(is.na(crops_t$area_ha)))

  ha_only <- dplyr::mutate(
    tonnes_only[c(1L, 3L), ],
    unit = "ha",
    value = c(30, 50)
  )
  crops_a <- whep:::.residue_backcast_crops(ha_only, 1960:1961)
  testthat::expect_true(all(is.na(crops_a$production_t)))
  testthat::expect_equal(crops_a$area_ha, c(30, 50))

  # Mixed bases (production, area, ipcc) computed together via proxy helper.
  prim_both <- dplyr::bind_rows(tonnes_only[c(1L, 3L), ], ha_only)
  needs <- tibble::tribble(
    ~basis       , ~item_cbs_code_crop ,
    "production" ,               2511L ,
    "area"       ,               2511L ,
    "ipcc"       ,               2511L
  )
  proxy <- whep:::.residue_backcast_proxy(
    prim_both,
    1960:1961,
    needs,
    aggregate_proxy = "none"
  )
  testthat::expect_setequal(proxy$basis, c("production", "area", "ipcc"))
  testthat::expect_equal(
    proxy$proxy[proxy$basis == "production" & proxy$year == 1960L],
    60
  )
  testthat::expect_equal(
    proxy$proxy[proxy$basis == "area" & proxy$year == 1960L],
    30
  )
  testthat::expect_gt(
    proxy$proxy[proxy$basis == "ipcc" & proxy$year == 1960L],
    0
  )

  # Empty needs returns typed 0-row proxy tibble.
  proxy0 <- whep:::.residue_backcast_proxy(
    prim_both,
    1960:1961,
    needs[0L, ],
    aggregate_proxy = "none"
  )
  testthat::expect_identical(nrow(proxy0), 0L)
  testthat::expect_setequal(
    names(proxy0),
    c("year", "proxy_polity_code", "item_cbs_code_crop", "basis", "proxy")
  )

  # Invalid aggregate_proxy aborts.
  testthat::expect_error(
    whep:::.residue_backcast_proxy(
      prim_both,
      1960:1961,
      needs,
      aggregate_proxy = "bad"
    ),
    class = "rlang_error"
  )
})

testthat::test_that(".backcast_crop_residues and .cbs_residue_backcast handle empty, malaysia_nbs, and zero proxy", {
  prim <- tibble::tribble(
    ~year , ~polity_code    , ~item_prod_code , ~item_cbs_code , ~unit    , ~value ,
    1959L , "ESP-1800-2025" , "15"            ,          2511L , "tonnes" ,      0 ,
    1959L , "ESP-1800-2025" , "15"            ,          2511L , "ha"     ,      0 ,
    1960L , "ESP-1800-2025" , "15"            ,          2511L , "tonnes" ,     50 ,
    1960L , "ESP-1800-2025" , "15"            ,          2511L , "ha"     ,     80 ,
    1961L , "ESP-1800-2025" , "15"            ,          2511L , "tonnes" ,    100 ,
    1961L , "ESP-1800-2025" , "15"            ,          2511L , "ha"     ,    100
  )

  # malaysia_nbs_per_hectare under own_method scales with area (80/100), not prod (50/100).
  res_palm <- tibble::tibble(
    year = 1961L,
    polity_code = "ESP-1800-2025",
    item_cbs_code_crop = 2511L,
    item_cbs_code_residue = 2105L,
    value = 1000,
    value_dm = 900,
    method_residue = "malaysia_nbs_per_hectare"
  )
  bc <- whep:::.backcast_crop_residues(
    res_palm,
    prim,
    1959:1961,
    method = "own_method"
  )
  # 1959 has 0 proxy -> dropped by value > 0; 1960 scales by 80 / 100 = 800.
  testthat::expect_identical(as.integer(bc$year), 1960L)
  testthat::expect_equal(bc$value, 800)
  testthat::expect_equal(bc$value_dm, 720)

  # Empty residues return properly keyed empty schemas (polity_code and legacy).
  bc_empty_pol <- whep:::.backcast_crop_residues(
    res_palm[0L, ],
    prim,
    1959:1961
  )
  testthat::expect_identical(nrow(bc_empty_pol), 0L)
  testthat::expect_false("area_code" %in% names(bc_empty_pol))

  res_empty_leg <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    item_cbs_code_crop = integer(),
    item_cbs_code_residue = integer(),
    value = double(),
    value_dm = double(),
    method_residue = character()
  )
  bc_empty_leg <- whep:::.backcast_crop_residues(res_empty_leg, prim, 1959:1961)
  testthat::expect_identical(nrow(bc_empty_leg), 0L)
  testthat::expect_true("area_code" %in% names(bc_empty_leg))

  cbs_empty_leg <- whep:::.cbs_residue_backcast(res_empty_leg, prim, 1959:1961)
  testthat::expect_identical(nrow(cbs_empty_leg), 0L)
  testthat::expect_true("area_code" %in% names(cbs_empty_leg))

  # Invalid method aborts in both helpers.
  testthat::expect_error(
    whep:::.backcast_crop_residues(res_palm, prim, 1959:1961, method = "nope"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.cbs_residue_backcast(res_palm, prim, 1959:1961, method = "nope"),
    class = "rlang_error"
  )

  # .report_residue_backcast silent when all proxy > 0, informs on NA/zero proxy.
  anc_ok <- tibble::tibble(
    year = 1961L,
    polity_code = "ESP-1800-2025",
    value = 1000,
    proxy = 50
  )
  testthat::expect_no_message(whep:::.report_residue_backcast(anc_ok))

  anc_lost <- tibble::tribble(
    ~year , ~polity_code    , ~value , ~proxy   ,
    1961L , "ESP-1800-2025" ,   1000 ,       50 ,
    1961L , "FRA-1919-2025" ,    600 , NA_real_ ,
    1961L , "DEU-1990-2025" ,    400 ,        0
  )
  testthat::expect_message(
    whep:::.report_residue_backcast(anc_lost),
    class = "whep_residue_backcast"
  )
})

# -- .read_land_areas_wide -----------------------------------------------------

testthat::test_that(".read_land_areas_wide aggregates all LUH2 crop/pasture classes and validates key", {
  testthat::expect_error(
    whep:::.read_land_areas_wide(years = 1950L, geographic_key = "bad_key"),
    class = "rlang_error"
  )

  # All 5 cropland classes + both pasture classes + ignored Other classes.
  testthat::local_mocked_bindings(
    .read_land_areas = function(years = NULL) {
      tibble::tribble(
        ~year , ~iso3c , ~area   , ~Land_Use , ~Area_Mha ,
        1950L , "ESP"  , "Spain" , "c3ann"   ,         1 ,
        1950L , "ESP"  , "Spain" , "c3per"   ,         2 ,
        1950L , "ESP"  , "Spain" , "c4ann"   ,         3 ,
        1950L , "ESP"  , "Spain" , "c4per"   ,         4 ,
        1950L , "ESP"  , "Spain" , "c3nfx"   ,         5 ,
        1950L , "ESP"  , "Spain" , "pastr"   ,         6 ,
        1950L , "ESP"  , "Spain" , "range"   ,         7 ,
        1950L , "ESP"  , "Spain" , "primf"   ,       100 ,
        1950L , "ESP"  , "Spain" , "secdf"   ,       200 ,
        1950L , "ESP"  , "Spain" , "urban"   ,        50
      )
    },
    .package = "whep"
  )

  out_pol <- whep:::.read_land_areas_wide(
    years = 1950L,
    geographic_key = "polity_code"
  )
  testthat::expect_identical(nrow(out_pol), 1L)
  testthat::expect_equal(out_pol$Cropland, 15)
  testthat::expect_equal(out_pol$Pasture, 13)
  testthat::expect_equal(out_pol$agriland, 28)

  # Pasture-only input fills Cropland = 0; Cropland-only fills Pasture = 0.
  testthat::local_mocked_bindings(
    .read_land_areas = function(years = NULL) {
      tibble::tibble(
        year = 1950L,
        iso3c = "ESP",
        area = "Spain",
        Land_Use = "range",
        Area_Mha = 9
      )
    },
    .package = "whep"
  )
  out_past <- whep:::.read_land_areas_wide(
    years = 1950L,
    geographic_key = "area_code"
  )
  testthat::expect_identical(names(out_past)[1:2], c("year", "area_code"))
  testthat::expect_equal(out_past$Cropland, 0)
  testthat::expect_equal(out_past$Pasture, 9)
  testthat::expect_equal(out_past$agriland, 9)

  # Explicit row_mask branch: NA polity_code with area_code == 999 maps to ROW.
  testthat::local_mocked_bindings(
    .read_land_areas = function(years = NULL) tibble::tibble(),
    .proxy_bucket_key = function(df, iso3_col) {
      data.table::data.table(
        year = 1950L,
        polity_code = NA_character_,
        area_code = 999L,
        Land_Use = "c3ann",
        Area_Mha = 12
      )
    },
    .package = "whep"
  )
  out_row <- whep:::.read_land_areas_wide(
    years = 1950L,
    geographic_key = "polity_code"
  )
  testthat::expect_identical(out_row$polity_code, "ROW-1850-2025")
  testthat::expect_equal(out_row$Cropland, 12)
  testthat::expect_equal(out_row$Pasture, 0)
  testthat::expect_equal(out_row$agriland, 12)
})

testthat::test_that(".read_land_areas_wide fills missing cropland or pasture per polity with zero", {
  testthat::local_mocked_bindings(
    .read_land_areas = function(years = NULL) {
      tibble::tribble(
        ~year , ~iso3c , ~area     , ~Land_Use , ~Area_Mha ,
        1950L , "ESP"  , "Spain"   , "c3ann"   ,        10 ,
        1950L , "FRA"  , "France"  , "range"   ,         7 ,
        1950L , "DEU"  , "Germany" , "c3ann"   ,         4 ,
        1950L , "DEU"  , "Germany" , "pastr"   ,         6
      )
    },
    .package = "whep"
  )

  out_pol <- whep:::.read_land_areas_wide(
    years = 1950L,
    geographic_key = "polity_code"
  ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_identical(nrow(out_pol), 3L)
  testthat::expect_false(anyNA(out_pol$Cropland))
  testthat::expect_false(anyNA(out_pol$Pasture))
  testthat::expect_false(anyNA(out_pol$agriland))
  testthat::expect_equal(
    out_pol$agriland,
    out_pol$Cropland + out_pol$Pasture
  )

  esp <- dplyr::filter(out_pol, .data$polity_code == "ESP-1800-2025")
  fra <- dplyr::filter(out_pol, .data$polity_code == "FRA-1919-2025")
  testthat::expect_equal(esp$Cropland, 10)
  testthat::expect_equal(esp$Pasture, 0)
  testthat::expect_equal(esp$agriland, 10)
  testthat::expect_equal(fra$Cropland, 0)
  testthat::expect_equal(fra$Pasture, 7)
  testthat::expect_equal(fra$agriland, 7)

  out_area <- whep:::.read_land_areas_wide(
    years = 1950L,
    geographic_key = "area_code"
  )
  testthat::expect_false(anyNA(out_area$agriland))
  testthat::expect_equal(
    out_area$agriland,
    out_area$Cropland + out_area$Pasture
  )
})
