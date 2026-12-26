.diag_script_list <- function() {
  c(
    "_gen_type_cropland.R",
    "analyse_trade_impact.R",
    "analyse_trade_vs_faostat.R",
    "build_articles.R",
    "build_site.R",
    "characterize_consumer_baseline.R",
    "check_lint.R",
    "compare_cbs_totals.R",
    "compare_fabio.R",
    "compare_fabio_footprints.R",
    "compare_global_whep.R",
    "compare_grassland_split_exceedance.R",
    "diagnose_cbs_phantom_prod.R",
    "diagnose_fbs_dropouts.R",
    "diagnose_fbs_five_items.R",
    "diagnose_fbs_trade_imbalance.R",
    "diagnose_fodder_arable.R",
    "diagnose_food_supply.R",
    "diagnose_gdp_population.R",
    "diagnose_int_yields.R",
    "diagnose_item_coverage.R",
    "diagnose_polycell_support.R",
    "diagnose_processing_coefs.R",
    "diagnose_residue_2106.R",
    "diagnose_spain_grafs_inputs.R",
    "diagnose_stock_variation.R",
    "diagnose_trade_imputation.R",
    "explain_intensification_specialization_indicators.R",
    "export_hwsd_attributes.R",
    "figure_explore_livestock.R",
    "figure_explore_spatialized.R",
    "figure_validate_livestock.R",
    "figure_validate_spatialized.R",
    "footprints.R",
    "measure_deposition_categories.R",
    "measure_synthetic_spatialization.R",
    "profile_performance.R",
    "reconcile_polity_areas.R",
    "row_feed_region_weights.R",
    "style_package.R",
    "test.R",
    "update_country_areas_mirca.R",
    "validate_critical_n_reproduction.R"
  )
}

.diag_script_path <- function(name) {
  p <- testthat::test_path("..", "..", "inst", "scripts", name)
  testthat::skip_if_not(
    file.exists(p),
    "inst/scripts/ is excluded from built package"
  )
  p
}

.load_script_defs <- function(name, parent = asNamespace("whep")) {
  p <- .diag_script_path(name)
  exprs <- parse(file = p, keep.source = FALSE)
  env <- new.env(parent = parent)
  for (i in seq_along(exprs)) {
    e <- exprs[[i]]
    if (is.call(e) && length(e) >= 3L) {
      op <- tryCatch(as.character(e[[1L]]), error = function(err) "")
      if (length(op) == 1L && op %in% c("<-", "=")) {
        rhs <- e[[3L]]
        is_fn <- is.call(rhs) && identical(as.character(rhs[[1L]]), "function")
        is_const <- is.symbol(e[[2L]]) &&
          grepl("^\\.[A-Z0-9_]+$|^\\.pc_states$", as.character(e[[2L]]))
        if (is_fn || is_const) {
          eval(e, envir = env)
        }
      }
    }
  }
  env
}

.collect_whep_calls <- function(expr, out = list()) {
  if (is.call(expr)) {
    hd <- expr[[1L]]
    if (
      is.call(hd) &&
        length(hd) == 3L &&
        identical(as.character(hd[[2L]]), "whep") &&
        as.character(hd[[1L]]) %in% c("::", ":::")
    ) {
      out[[length(out) + 1L]] <- list(
        op = as.character(hd[[1L]]),
        name = as.character(hd[[3L]]),
        call = expr
      )
    }
    for (i in seq_along(expr)) {
      out <- .collect_whep_calls(expr[[i]], out)
    }
  } else if (is.expression(expr) || is.pairlist(expr)) {
    for (i in seq_along(expr)) {
      out <- .collect_whep_calls(expr[[i]], out)
    }
  }
  out
}

.collect_pin_aliases <- function(expr, out = character()) {
  if (is.call(expr)) {
    hd <- expr[[1L]]
    fn_nm <- if (is.symbol(hd)) {
      as.character(hd)
    } else if (
      is.call(hd) &&
        length(hd) == 3L &&
        identical(as.character(hd[[2L]]), "whep")
    ) {
      as.character(hd[[3L]])
    } else {
      ""
    }
    if (
      fn_nm %in%
        c("whep_read_file", ".read_input", ".extract_cb") &&
        length(expr) >= 2L &&
        is.character(expr[[2L]])
    ) {
      out <- c(out, expr[[2L]])
    }
    for (i in seq_along(expr)) {
      out <- .collect_pin_aliases(expr[[i]], out)
    }
  } else if (is.expression(expr) || is.pairlist(expr)) {
    for (i in seq_along(expr)) {
      out <- .collect_pin_aliases(expr[[i]], out)
    }
  }
  out
}

# ---- 1. Static syntax, namespace, and pin-alias contracts ------------------

testthat::test_that("all 43 allowlisted scripts parse cleanly", {
  files <- .diag_script_list()
  for (f in files) {
    p <- .diag_script_path(f)
    testthat::expect_no_error(parse(file = p, keep.source = FALSE))
  }
})

testthat::test_that("whep:: and whep::: calls match namespace and formals", {
  ns <- asNamespace("whep")
  exports <- getNamespaceExports("whep")
  lazy_names <- ls(getNamespaceInfo(ns, "lazydata"), all.names = TRUE)
  internals <- ls(ns, all.names = TRUE)

  for (f in .diag_script_list()) {
    p <- .diag_script_path(f)
    calls <- .collect_whep_calls(parse(file = p, keep.source = FALSE))
    for (item in calls) {
      if (item$op == "::") {
        testthat::expect_true(
          item$name %in% c(exports, lazy_names),
          info = paste(f, "whep::", item$name)
        )
      } else {
        testthat::expect_true(
          item$name %in% internals,
          info = paste(f, "whep:::", item$name)
        )
      }
      if (exists(item$name, envir = ns, inherits = FALSE)) {
        obj <- get(item$name, envir = ns, inherits = FALSE)
        if (is.function(obj)) {
          cl <- as.call(c(list(as.symbol(item$name)), as.list(item$call)[-1L]))
          testthat::expect_no_error(
            match.call(obj, cl),
            message = paste(f, item$name)
          )
        }
      }
    }
  }
})

testthat::test_that("pin aliases in allowlisted scripts exist in registry", {
  reg_path <- testthat::test_path(
    "..",
    "..",
    "inst",
    "extdata",
    "whep_inputs.csv"
  )
  testthat::skip_if_not(file.exists(reg_path))
  valid_pins <- utils::read.csv(reg_path, stringsAsFactors = FALSE)$alias

  for (f in .diag_script_list()) {
    p <- .diag_script_path(f)
    pins <- .collect_pin_aliases(parse(file = p, keep.source = FALSE))
    bad <- setdiff(pins, valid_pins)
    testthat::expect_length(bad, 0L)
  }
})

testthat::test_that("no script selects retired area_code from whep::polities", {
  pat <- paste0(
    "whep::polities[\\s\\S]{0,120}",
    "(select\\([^)]*area_code|,\\s*\\.\\(area_code)"
  )
  for (f in .diag_script_list()) {
    p <- .diag_script_path(f)
    txt <- paste(readLines(p, warn = FALSE), collapse = "\n")
    testthat::expect_false(
      grepl(pat, txt, perl = TRUE),
      info = paste("stale whep::polities area_code select in", f)
    )
  }
})

# ---- 2. Trade analysis & CBS diagnostic scripts ----------------------------

testthat::test_that("analyse_trade_impact handles long polity_code CBS", {
  env <- .load_script_defs("analyse_trade_impact.R")
  testthat::expect_true(exists(".ati_trade_comparison", envir = env))
  testthat::expect_true(exists(".ati_polity_lookup", envir = env))
  testthat::expect_true(exists(".ati_summarise_shares", envir = env))

  cbs <- tibble::tribble(
    ~year, ~polity_code,     ~item_cbs_code, ~element,  ~value,
    2010L, "ESP-1800-2025",  2511L,          "import",  100,
    2010L, "ESP-1800-2025",  2511L,          "export",  50
  )
  cbs_raw <- tibble::tribble(
    ~year, ~polity_code,     ~item_cbs_code, ~element,  ~value,
    2010L, "ESP-1800-2025",  2511L,          "import",  100
  )
  tc <- env$.ati_trade_comparison(cbs, cbs_raw)
  testthat::expect_equal(nrow(tc), 2L)
  testthat::expect_equal(
    tc$is_imputed[tc$element == "export"],
    TRUE
  )
  testthat::expect_equal(
    tc$is_imputed[tc$element == "import"],
    FALSE
  )

  lkp <- env$.ati_polity_lookup("polity_code")
  testthat::expect_true(all(c("polity_code", "polity_name") %in% names(lkp)))

  zero_tc <- dplyr::mutate(tc, value = 0)
  sh <- env$.ati_summarise_shares(zero_tc)
  testthat::expect_true(all(is.na(sh$pct)))
})

testthat::test_that("analyse_trade_vs_faostat handles long CBS and <20 rows", {
  testthat::skip_if_not_installed("data.table")
  env <- .load_script_defs("analyse_trade_vs_faostat.R")
  testthat::expect_true(exists(".atf_cbs_to_trade", envir = env))
  testthat::expect_true(exists(".atf_area_lookup", envir = env))
  testthat::expect_true(exists(".atf_resolve_lfiles", envir = env))
  testthat::expect_true(exists(".atf_top_table", envir = env))

  withr::local_envvar(WHEP_LFILES = "", WHEP_L_FILES_DIR = "")
  testthat::expect_error(env$.atf_resolve_lfiles())

  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025", 2511L,          "import", 250,
    2010L, "ESP-1800-2025", 2511L,          "food",   500
  )
  tr <- env$.atf_cbs_to_trade(cbs)
  testthat::expect_equal(nrow(tr), 1L)
  testthat::expect_true("area_code" %in% names(tr))
  testthat::expect_equal(tr$value_whep, 250)

  lkp <- env$.atf_area_lookup()
  testthat::expect_true(all(c("area_code", "area_name") %in% names(lkp)))
  testthat::expect_gt(nrow(lkp), 100L)

  dt <- data.table::data.table(area_code = c(203L, 68L), value_whep = c(10, 20))
  top <- env$.atf_top_table(dt, "area_code", lkp, "area_name", n = 20L)
  testthat::expect_equal(nrow(top), 2L)
  testthat::expect_false(anyNA(top$area_name))
})

testthat::test_that("compare_cbs_totals handles polity_code and empty inputs", {
  env <- .load_script_defs("compare_cbs_totals.R")
  wide_a <- tibble::tribble(
    ~year, ~polity_code,    ~reporting_polity_name, ~item_cbs_code, ~feed, ~production,
    2010L, "ESP-1800-2025", "Spain",                2511L,          10,    100
  )
  wide_b <- tibble::tribble(
    ~year, ~polity_code,    ~reporting_polity_name, ~item_cbs_code, ~feed, ~production,
    2010L, "ESP-1800-2025", "Spain",                2511L,          12,    100
  )
  st <- env$.cbs_totals_structure(wide_a, wide_b)
  testthat::expect_equal(st$a[st$metric == "rows"], 1)
  testthat::expect_equal(st$a[st$metric == "codes with >1 polity label"], 0)

  empty_df <- wide_a[0L, ]
  testthat::expect_no_error(
    res_empty <- env$.cbs_sum_by(empty_df, "polity_code", "feed")
  )
  testthat::expect_equal(nrow(res_empty), 0L)

  zero_a <- dplyr::mutate(wide_a, feed = 0)
  by_tbl <- env$.cbs_totals_by(zero_a, wide_b, "polity_code", "feed")
  testthat::expect_true(is.na(by_tbl$ratio[[1L]]))

  tmp_dir <- withr::local_tempdir()
  fa <- file.path(tmp_dir, "a.rds")
  fb <- file.path(tmp_dir, "b.rds")
  saveRDS(wide_a, fa)
  saveRDS(wide_b, fb)
  testthat::expect_no_error(
    utils::capture.output(env$.cbs_totals_compare(fa, fb))
  )
})

testthat::test_that("compare_global_whep supports polity_code and NA diffs", {
  env <- .load_script_defs("compare_global_whep.R")
  assign("rel_tol", 1e-6, envir = env)
  assign("abs_tol", 1e-4, envir = env)

  prim <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~live_anim_code, ~unit, ~value,
    2010L, "ESP-1800-2025", 15L,             NA_integer_,     "t",   100
  )
  hp <- env$harmonise_whep_primary(prim)
  testthat::expect_true(all(c("area_code", "area", "item_prod") %in% names(hp)))
  testthat::expect_equal(hp$area_code[[1L]], 203L)

  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025", 2511L,          "food",   50
  )
  hc <- env$harmonise_whep_cbs(cbs)
  testthat::expect_true(all(c("area_code", "area", "item_cbs") %in% names(hc)))
  testthat::expect_equal(hc$area_code[[1L]], 203L)

  testthat::expect_match(env$.area_name(203L), "Spain")

  w_df <- tibble::tibble(year = 2010L, area_code = 203L, value = NA_real_)
  g_df <- tibble::tibble(year = 2010L, area_code = 203L, value = 10)
  msgs <- testthat::capture_messages(
    env$compare_outputs(w_df, g_df, c("year", "area_code"), "value", "na_test")
  )
  testthat::expect_true(any(grepl("DIFFERENCES FOUND", msgs)))
})

# ---- 3. Consumer baseline & deposition / spatialize diagnostics ------------

testthat::test_that("characterize_consumer_baseline runs deposition check", {
  env <- .load_script_defs("characterize_consumer_baseline.R")
  cw <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~polity_frac, ~cell_area_ha,
    -3.75, 40.25, 203L,       1.0,          235000,
    -3.25, 40.25, 203L,       1.0,          235000
  )
  testthat::expect_no_error(
    suppressMessages(env$.ccb_deposition(cw))
  )
  testthat::expect_no_error(
    suppressMessages(env$.ccb_grass(cw))
  )
})

testthat::test_that("measure_deposition_categories handles missing categories", {
  env <- .load_script_defs("measure_deposition_categories.R")

  withr::local_envvar(WHEP_MDC_YEAR = "not_a_year")
  testthat::expect_error(env$mdc_year())

  decomposed <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~reporting_polity_name, ~area_category, ~deposition_n_t,
    -3.75, 40.25, 203L,       "Spain",                "land",         100,
    -3.75, 40.25, 203L,       "Spain",                "inland_water", 10
  )
  chg <- env$mdc_polity_change(decomposed)
  testthat::expect_equal(nrow(chg), 1L)
  testthat::expect_equal(chg$ice[[1L]], 0)
  testthat::expect_equal(chg$before[[1L]], 110)

  testthat::expect_no_error(
    by_cat <- suppressMessages(env$mdc_report_global(decomposed, 110e6))
  )
  cells <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    polity_area_ha = 235000,
    land_area_ha = 210000,
    inland_water_ha = 25000,
    ice_area_ha = 0
  )
  testthat::expect_no_error(
    suppressMessages(env$mdc_report_bound(cells, by_cat))
  )
  testthat::expect_no_warning(
    utils::capture.output(
      suppressMessages(env$mdc_report_water_cells(decomposed))
    )
  )
  cw <- tibble::tibble(lon = -3.75, lat = 40.25, area_code = 203L)
  testthat::expect_no_error(
    suppressMessages(env$mdc_report_partition(cw, cells, decomposed))
  )
})

testthat::test_that("diagnose_polycell_support helpers handle edge cases", {
  testthat::skip_if_not_installed("data.table")
  env <- .load_script_defs("diagnose_polycell_support.R")

  m1 <- matrix(TRUE, nrow = 1L, ncol = 3L)
  testthat::expect_no_error(s1 <- env$.pc_shift(m1, 1L, 0L, fill = FALSE))
  testthat::expect_equal(dim(s1), c(1L, 3L))
  testthat::expect_true(all(!s1))

  bad_nc <- list(dim = list(time = list(units = NULL, vals = 1)))
  testthat::expect_error(
    env$.pc_nc_years(bad_nc, "test.nc"),
    "time axis"
  )

  xw <- data.table::data.table(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    polity_frac = 1
  )
  cells <- data.table::data.table(
    lon = -3.75,
    lat = 40.25,
    terrestrial_ha = 100,
    cell_ha = 0
  )
  per_cell <- data.table::data.table(lon = -3.75, lat = 40.25, n_polities = 1L)
  out <- suppressMessages(env$.pc_shared_land_by_polity(xw, cells, per_cell))
  testthat::expect_true(is.na(out$shared_share_cellbase[[1L]]))

  agg <- data.table::data.table(
    lon = -3.75,
    lat = 40.25,
    terrestrial_ha = 100,
    n_native_with_states = 4L
  )
  testthat::expect_no_warning(
    suppressMessages(env$.pc_ea3(xw, agg))
  )
})

testthat::test_that("measure_synthetic_spatialization attaches area_code", {
  env <- .load_script_defs("measure_synthetic_spatialization.R")

  withr::local_envvar(WHEP_MSN_YEAR = "bad")
  testthat::expect_error(env$msn_year())

  polycells <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha,
    -3.75, 40.25, "ESP-1800-2025", 235000,        200000
  )
  conv <- env$msn_convert(polycells, mode = "sentinel")
  testthat::expect_true("area_code" %in% names(conv))
  testthat::expect_equal(conv$area_code[[1L]], 203L)

  empty_joined <- tibble::tibble(
    old_share = numeric(),
    new_share = numeric()
  )
  testthat::expect_no_warning(
    suppressMessages(env$msn_relative(empty_joined))
  )
})

testthat::test_that("reconcile_polity_areas handles polity_code support", {
  env <- .load_script_defs("reconcile_polity_areas.R")

  testthat::expect_true(exists(".rpa_ensure_area_code", envir = env))
  sup <- tibble::tribble(
    ~cell_id, ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~polity_area_ha, ~land_area_ha, ~inland_water_ha, ~ice_area_ha, ~area_engine, ~polygon_status,
    1L,       -3.75, 40.25, "ESP-1800-2025", 1800L,       2025L,     235000,          220000,        15000,            0,            "s2",         "assigned"
  )
  with_ac <- env$.rpa_ensure_area_code(sup)
  testthat::expect_equal(with_ac$area_code[[1L]], 203L)

  sh <- env$.rpa_shared_polycell(sup, 2015L)
  testthat::expect_equal(nrow(sh$by_area), 1L)

  edges <- tibble::tibble(
    polity_code = "USA-1800-2025",
    span_deg = 2,
    bulge_deg = 0.1
  )
  attr(sup, "long_edges") <- edges
  pols <- tibble::tibble(polity_code = "ESP-1800-2025", iso3c = "ESP")
  testthat::expect_no_warning(
    suppressMessages(env$.rpa_long_edges(sup, pols))
  )
})

# ---- 4. Diagnostic & validation script helpers -----------------------------

testthat::test_that("diagnose_food_supply fixes wrapper, geo key, leaf check", {
  env <- .load_script_defs("diagnose_food_supply.R")

  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2010L, "ESP-1800-2025", 2511L,          "production",      100,
    2010L, "ESP-1800-2025", 2511L,          "domestic_supply", 100,
    2010L, "ESP-1800-2025", 2511L,          "food",            80,
    2010L, "ESP-1800-2025", 2511L,          "feed",            20
  )
  wide <- env$.dfs_wide(cbs_pol)
  testthat::expect_true("polity_code" %in% names(wide))
  testthat::expect_equal(wide$food[[1L]], 80)

  zero_rows <- env$.dfs_row_diagnostics(dplyr::mutate(wide, food = 0))
  attr_tbl <- env$.dfs_attribute(zero_rows, NULL)
  testthat::expect_false(any(is.nan(attr_tbl$share_of_food)))

  empty_fao <- tibble::tibble(
    area_code = 203L,
    fao_pop = 1e7,
    fao_protein_g_day = 0,
    fao_food_kg_day = 1,
    leaf_protein_g_day = 0
  )
  testthat::expect_warning(
    suppressMessages(env$.dfs_check_leaf_rule(empty_fao)),
    "No areas with positive"
  )

  body_txt <- paste(deparse(env$.dfs_build), collapse = "\n")
  testthat::expect_true(grepl("function\\s*\\(df,\\s*\\.\\.\\.\\)", body_txt))
})

testthat::test_that("diagnose_fbs_five_items and trade_imbalance parse years", {
  for (fn in c("diagnose_fbs_five_items.R", "diagnose_fbs_trade_imbalance.R")) {
    env <- .load_script_defs(fn)
    testthat::expect_no_warning(
      y_csv <- env$parse_year_spec("2010, 2015, 2020")
    )
    testthat::expect_equal(y_csv, c(2010L, 2015L, 2020L))
    testthat::expect_equal(env$parse_year_spec("2010:2012"), 2010L:2012L)
    testthat::expect_error(env$parse_year_spec(""))
    testthat::expect_error(env$parse_year_spec("abc"))
    testthat::expect_error(env$parse_year_spec("2020:2010"))
  }
})

testthat::test_that("diagnose_residue_2106 validates WHEP_DIAG_YEARS", {
  env <- .load_script_defs("diagnose_residue_2106.R")
  withr::local_envvar(WHEP_DIAG_YEARS = "1990, 2010")
  testthat::expect_equal(env$parse_diag_years(), c(1990L, 2010L))

  withr::local_envvar(WHEP_DIAG_YEARS = "not_years")
  testthat::expect_error(env$parse_diag_years())

  withr::local_envvar(WHEP_DIAG_YEARS = "")
  testthat::expect_error(env$parse_diag_years())
})

testthat::test_that("diagnose_fbs_dropouts guards nonexistent candidate path", {
  env <- .load_script_defs("diagnose_fbs_dropouts.R")
  dummy <- tibble::tibble(year = integer())
  testthat::expect_error(
    env$diagnose_fbs_dropouts(
      fbs_old = dummy,
      fbs_new = dummy,
      candidate_new_path = file.path(tempdir(), "does_not_exist_12345.csv")
    ),
    "does not exist|not found"
  )
})

testthat::test_that("diagnose_int_yields ignores blank out_dir and NA flags", {
  env <- .load_script_defs("diagnose_int_yields.R")
  body_txt <- paste(deparse(env$diagnose_int_yields), collapse = "\n")
  testthat::expect_true(grepl("nzchar\\(out_dir\\)", body_txt))
  testthat::expect_true(grepl("!is\\.na\\(", body_txt))
})

testthat::test_that("diagnose_cbs_phantom_prod validates args and geo key", {
  env <- .load_script_defs("diagnose_cbs_phantom_prod.R")
  testthat::expect_true(exists(".dcp_parse_args", envir = env))
  testthat::expect_true(exists(".dcp_geo_col", envir = env))

  testthat::expect_error(env$.dcp_parse_args(c("abc", "2020")))
  testthat::expect_error(env$.dcp_parse_args(c("2022", "2010")))
  testthat::expect_error(env$.dcp_geo_col(tibble::tibble(year = 2010L)))
  testthat::expect_equal(
    env$.dcp_geo_col(tibble::tibble(polity_code = "ESP-1800-2025")),
    "polity_code"
  )
})

testthat::test_that("diagnose_fodder_arable handles NA exceeds_arable", {
  env <- .load_script_defs("diagnose_fodder_arable.R")
  testthat::expect_true(exists(".dfa_summarise_excess", envir = env))
  tbl <- tibble::tribble(
    ~polity_code,    ~year, ~exceeds_arable, ~fodder_carried_back_ha, ~fodder_arable_ratio, ~fodder_excess_ha,
    "ESP-1800-2025", 1970L, NA,              10,                      1.5,                  100,
    "ESP-1800-2025", 1971L, TRUE,            NA_real_,                NA_real_,             200
  )
  testthat::expect_no_warning(out <- env$.dfa_summarise_excess(tbl))
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$n_years[[1L]], 1L)
  testthat::expect_true(is.na(out$max_ratio[[1L]]))
})

testthat::test_that("diagnose_item_coverage handles non-numeric codes safely", {
  env <- .load_script_defs("diagnose_item_coverage.R")
  testthat::expect_true(exists(".dic_trace_in_fao", envir = env))
  fao_raw <- tibble::tibble(
    `Item Code` = c(15L, NA_integer_),
    `Area Code` = c(203L, 203L),
    Year = c(2010L, 2010L)
  )
  testthat::expect_no_warning(
    res <- env$.dic_trace_in_fao(c("15", "Fallow", NA_character_), fao_raw)
  )
  testthat::expect_equal(res$n_rows[res$code == "15"], 1L)
  testthat::expect_equal(res$n_rows[res$code == "Fallow"], 0L)
})

testthat::test_that("diagnose_spain_grafs_inputs handles empty min/max", {
  env <- .load_script_defs("diagnose_spain_grafs_inputs.R")
  testthat::expect_true(exists(".dsg_safe_min", envir = env))
  testthat::expect_true(exists(".dsg_safe_max", envir = env))
  testthat::expect_no_warning(
    testthat::expect_true(is.na(env$.dsg_safe_min(numeric())))
  )
  testthat::expect_no_warning(
    testthat::expect_true(is.na(env$.dsg_safe_max(c(NA_real_, NA_real_))))
  )
})

testthat::test_that("diagnose_processing_coefs and stock_variation use polity_code", {
  env_pc <- .load_script_defs("diagnose_processing_coefs.R")
  testthat::expect_true(exists(".dpc_geo_lookup", envir = env_pc))
  lkp_pc <- env_pc$.dpc_geo_lookup("polity_code")
  testthat::expect_true(all(c("polity_code", "geo_name") %in% names(lkp_pc)))

  env_sv <- .load_script_defs("diagnose_stock_variation.R")
  testthat::expect_true(exists(".dsv_prepare_wide", envir = env_sv))
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2010L, "ESP-1800-2025", 2511L,          "stock_variation", 50,
    2010L, "ESP-1800-2025", 2511L,          "domestic_supply", 100,
    2010L, "ESP-1800-2025", 2511L,          "production",      -25
  )
  w <- env_sv$.dsv_prepare_wide(cbs)
  testthat::expect_equal(w$sv_prod_ratio[[1L]], 2)
  testthat::expect_equal(w$sv_ds_ratio[[1L]], 0.5)
})

testthat::test_that("diagnose_trade_imputation handles polity_code and ratio<=0", {
  env <- .load_script_defs("diagnose_trade_imputation.R")
  testthat::expect_true(exists(".dti_mixed_series", envir = env))
  tc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value_final, ~is_imputed,
    2001L, "ESP-1800-2025", 2511L,          "export", 10,           FALSE,
    2002L, "ESP-1800-2025", 2511L,          "export", 10,           FALSE,
    2003L, "ESP-1800-2025", 2511L,          "export", 10,           FALSE,
    2004L, "ESP-1800-2025", 2511L,          "export", 10,           FALSE,
    2005L, "ESP-1800-2025", 2511L,          "export", -5,           TRUE
  )
  testthat::expect_no_warning(ms <- env$.dti_mixed_series(tc, "polity_code"))
  testthat::expect_equal(nrow(ms), 1L)
  testthat::expect_false(isTRUE(ms$suspect[[1L]]))
})

# ---- 5. FABIO, footprints, ROW weights, indicators, utilities --------------

testthat::test_that("compare_fabio derives area_code and guards zero ref", {
  env <- .load_script_defs("compare_fabio.R")
  testthat::expect_true(exists(".ensure_whep_area_code", envir = env))
  lbl <- tibble::tibble(polity_code = "ESP-1800-2025", item_cbs_code = 2511L)
  lbl2 <- env$.ensure_whep_area_code(lbl)
  testthat::expect_equal(lbl2$area_code[[1L]], 203L)

  cmp_zero <- tibble::tibble(
    area_code = 203L,
    fabio_item_code = 2511L,
    fabio_item_name = "Wheat",
    ref = 0,
    our = 10,
    abs_err = 10,
    rel_err = 10
  )
  testthat::expect_no_error(
    suppressMessages(env$.print_summary("zero", cmp_zero))
  )
})

testthat::test_that("compare_fabio_footprints maps EU ISO3 to polity_code", {
  env <- .load_script_defs("compare_fabio_footprints.R")
  testthat::expect_true(exists("whep_polity_codes", envir = env))
  testthat::expect_true(exists(".parse_compare_years", envir = env))

  eu_iso3 <- whep:::.eu_aggregate_iso3("eu28_territory")
  codes <- env$whep_polity_codes(eu_iso3)
  testthat::expect_true(is.character(codes))
  testthat::expect_true("ESP-1800-2025" %in% codes)
  testthat::expect_true("BLX-1850-1999" %in% codes)

  testthat::expect_equal(
    env$.parse_compare_years("1986, 2000"),
    c(1986L, 2000L)
  )
  testthat::expect_error(env$.parse_compare_years("bad"))
  testthat::expect_error(env$.parse_compare_years(""))
})

testthat::test_that("compare_grassland_split_exceedance validates CLI args", {
  env <- .load_script_defs("compare_grassland_split_exceedance.R")
  testthat::expect_error(
    env$.parse_split_cli_args(c("--input=foo.rds", "--year=abc"))
  )
  testthat::expect_error(
    env$.parse_split_cli_args(c("--input=foo.rds", "--top-n=0"))
  )
  testthat::expect_error(
    env$.parse_split_cli_args(c("--input=foo.rds", "--top-n=abc"))
  )
  testthat::expect_error(
    env$.normalize_country_key(tibble::tibble(x = 1))
  )
})

testthat::test_that("explain_intensification_specialization uses lowercase flows", {
  env <- .load_script_defs(
    "explain_intensification_specialization_indicators.R"
  )
  testthat::expect_true(exists("assemble_indicator_data", envir = env))

  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,         ~mg_n,
    2000L, "Madrid",       "Synthetic", "Cropland",       40,
    2000L, "Madrid",       "Livestock", "Cropland",       60,
    2000L, "Madrid",       "Outside",   "livestock_mono", 25,
    2000L, "Madrid",       "Cropland",  "livestock_mono", 75
  )
  npp <- tibble::tibble(
    Year = 2000L,
    Province_name = "Madrid",
    Area_ygpit_ha = 1000
  )
  typo <- tibble::tibble(
    year = 2000L,
    province_name = "Madrid",
    Typology_base = "Connected crop-livestock systems (intensive)"
  )
  out <- env$assemble_indicator_data(flows, npp, typo)
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$synthetic_share[[1L]], 0.4)
  testthat::expect_equal(out$feed_import_share[[1L]], 0.25)
  testthat::expect_equal(out$intensification_kg_ha[[1L]], 40)
  testthat::expect_equal(out$Typology[[1L]], "Connected crop-livestock systems")
})

testthat::test_that("footprints.R validates env vars and uses polity_code", {
  env <- .load_script_defs("footprints.R")
  testthat::expect_true(exists(".fp_parse_ghg_tier", envir = env))
  testthat::expect_true(exists(".fp_attach_names", envir = env))
  testthat::expect_error(env$.fp_parse_ghg_tier("bad"))
  testthat::expect_error(env$.fp_parse_ghg_tier("3"))
  testthat::expect_equal(env$.fp_parse_ghg_tier("2"), 2L)

  fp <- tibble::tibble(
    year = 2010L,
    origin_polity_code = "ESP-1800-2025",
    target_polity_code = "FRA-1919-2025",
    origin_item = 2511L,
    target_item = 2511L,
    value = 10
  )
  named <- env$.fp_attach_names(fp)
  testthat::expect_true(all(
    c(
      "origin_polity_name",
      "target_polity_name",
      "origin_item_name",
      "target_item_name"
    ) %in%
      names(named)
  ))

  p <- .diag_script_path("footprints.R")
  txt <- paste(readLines(p, warn = FALSE), collapse = "\n")
  testthat::expect_false(grepl("dplyr::select\\(year, area_code,", txt))
  testthat::expect_false(grepl('code_column = "origin_area"', txt))
})

testthat::test_that("row_feed_region_weights resolves ROW members on polity_code", {
  env <- .load_script_defs("row_feed_region_weights.R")
  testthat::expect_true(exists(".row_members", envir = env))
  testthat::expect_true(exists(".row_compute_weights", envir = env))

  members <- env$.row_members()
  testthat::expect_gt(nrow(members), 10L)
  testthat::expect_true(all(c(212L, 209L, 154L) %in% members$member_area_code))
  testthat::expect_true("polity_code" %in% names(members))

  prod <- tibble::tibble(
    polity_code = members$polity_code[seq_len(2L)],
    unit = "LU",
    value = c(100, 300)
  )
  res <- env$.row_compute_weights(prod, members)
  testthat::expect_equal(sum(res$weights$region_weight), 1)

  zero_prod <- dplyr::mutate(prod, value = 0)
  res_zero <- env$.row_compute_weights(zero_prod, members)
  testthat::expect_true(all(is.na(res_zero$weights$region_weight)))
})

testthat::test_that("export_hwsd_attributes closes DB and writes atomically", {
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("RSQLite")
  env <- .load_script_defs("export_hwsd_attributes.R")
  testthat::expect_true(exists(".export_hwsd_sqlite", envir = env))

  td <- withr::local_tempdir()
  sq <- file.path(td, "HWSD.SQLite")
  db_connect <- getExportedValue("DBI", "dbConnect")
  db_disconnect <- getExportedValue("DBI", "dbDisconnect")
  db_execute <- getExportedValue("DBI", "dbExecute")
  sqlite_drv <- getExportedValue("RSQLite", "SQLite")
  con <- db_connect(sqlite_drv(), sq)
  withr::defer(db_disconnect(con))
  db_execute(
    con,
    paste0(
      "CREATE TABLE hwsd_data (id INT, mu_global INT, ",
      "t_usda_tex_class INT, share REAL, t_clay REAL, t_ph_h2o REAL, ",
      "t_sand REAL, t_silt REAL, t_oc REAL, t_bulk_density REAL, ",
      "t_ref_bulk_density REAL, t_gravel REAL, drainage INT, ",
      "su_code74 INT, su_code90 INT)"
    )
  )
  db_execute(con, "CREATE TABLE d_symbol74 (code INT, symbol TEXT)")
  db_execute(con, "CREATE TABLE d_symbol90 (code INT, symbol TEXT)")
  db_execute(
    con,
    paste0(
      "INSERT INTO hwsd_data VALUES ",
      "(1, 10, 9, 100, 20, 6.5, 40, 40, 1.2, 1.3, 1.4, 5, 4, 1, 2)"
    )
  )
  db_execute(con, "INSERT INTO d_symbol74 VALUES (1, 'Ao')")
  db_execute(con, "INSERT INTO d_symbol90 VALUES (2, 'CMu')")

  out_csv <- file.path(td, "sub", "hwsd_data.csv")
  tbl <- env$.export_hwsd_sqlite(sq, out_csv)
  testthat::expect_equal(nrow(tbl), 1L)
  testthat::expect_true(file.exists(out_csv))
  testthat::expect_equal(tbl$su_symbol74[[1L]], "Ao")
  testthat::expect_equal(tbl$source[[1L]], "hwsd_v1.2")
})

testthat::test_that("update_country_areas_mirca aborts if marker missing", {
  env <- .load_script_defs("update_country_areas_mirca.R")
  testthat::expect_true(exists(".ucam_extract_helpers", envir = env))
  testthat::expect_true(exists(".ucam_irrig_stats", envir = env))

  td <- withr::local_tempdir()
  bad_script <- file.path(td, "no_marker.R")
  writeLines("x <- 1", bad_script)
  testthat::expect_error(
    env$.ucam_extract_helpers(bad_script),
    "Main execution"
  )

  empty_ca <- tibble::tibble(
    irrigated_area_ha = numeric(),
    harvested_area_ha = numeric()
  )
  st <- env$.ucam_irrig_stats(empty_ca)
  testthat::expect_true(is.na(st$global_irrig_pct[[1L]]))
})

testthat::test_that("validate_critical_n_reproduction guards zero archive_tg", {
  env <- .load_script_defs("validate_critical_n_reproduction.R")
  testthat::expect_true(exists(".vcn_summarise_layer", envir = env))

  arch <- tibble::tibble(cell_id = 1L, archive = 0)
  ours <- tibble::tibble(cell_id = 1L, area_ha = 100, reproduced = 0)
  out <- env$.vcn_summarise_layer(arch, ours, mixed = integer(), layer = "test")
  testthat::expect_true(is.na(out$total_diff_pct[[1L]]))
  testthat::expect_equal(out$within_0.01[[1L]], 1)
  testthat::expect_true(is.na(out$within_0.01_mixed[[1L]]))
})

testthat::test_that("profile_performance handles empty Rprof output cleanly", {
  env <- .load_script_defs("profile_performance.R")
  testthat::expect_true(exists(".safe_rprof_top", envir = env))
  empty_prof <- tempfile(fileext = ".out")
  on.exit(unlink(empty_prof), add = TRUE)
  file.create(empty_prof)
  testthat::expect_no_error(res <- env$.safe_rprof_top(empty_prof))
  testthat::expect_null(res)
})

testthat::test_that("scripts that write files ensure parent directory exists", {
  must_mkdir <- c(
    "_gen_type_cropland.R",
    "compare_cbs_totals.R",
    "diagnose_processing_coefs.R",
    "diagnose_stock_variation.R",
    "diagnose_trade_imputation.R",
    "measure_deposition_categories.R",
    "reconcile_polity_areas.R",
    "update_country_areas_mirca.R",
    "validate_critical_n_reproduction.R"
  )
  for (f in must_mkdir) {
    p <- .diag_script_path(f)
    txt <- paste(readLines(p, warn = FALSE), collapse = "\n")
    testthat::expect_true(
      grepl("dir\\.create\\(", txt),
      info = paste("missing dir.create in", f)
    )
  }
})

testthat::test_that("figure scripts resolve area metadata and namespace internals", {
  fig_files <- c(
    "figure_explore_livestock.R",
    "figure_explore_spatialized.R",
    "figure_validate_livestock.R",
    "figure_validate_spatialized.R"
  )
  for (f in fig_files) {
    env <- .load_script_defs(f)
    testthat::expect_true(
      exists(".fig_area_lookup", envir = env),
      info = paste("missing .fig_area_lookup in", f)
    )
    lkp <- env$.fig_area_lookup()
    testthat::expect_true(
      all(c("area_code", "area_name") %in% names(lkp)),
      info = f
    )
    testthat::expect_gt(nrow(lkp), 100L)
    testthat::expect_equal(nrow(lkp), dplyr::n_distinct(lkp$area_code))
  }

  for (f in c("figure_validate_livestock.R", "figure_validate_spatialized.R")) {
    p <- .diag_script_path(f)
    txt <- paste(readLines(p, warn = FALSE), collapse = "\n")
    testthat::expect_false(
      grepl("(?<!:::)\\.join_conservation\\(", txt, perl = TRUE),
      info = paste("bare .join_conservation in", f)
    )
    testthat::expect_false(
      grepl("(?<!:::)\\.conservation_rel_error\\(", txt, perl = TRUE),
      info = paste("bare .conservation_rel_error in", f)
    )
  }
})

testthat::test_that("_gen_type_cropland resolves mgmt_path time index separately", {
  p <- .diag_script_path("_gen_type_cropland.R")
  txt <- paste(readLines(p, warn = FALSE), collapse = "\n")
  testthat::expect_true(
    grepl("\\.luh2_clamped_time_idx\\(\\s*mgmt_path", txt, perl = TRUE)
  )
})
