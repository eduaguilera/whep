.run_spatialize_script_path <- function() {
  path <- system.file("scripts", "run_spatialize.R", package = "whep")
  if (nzchar(path) && file.exists(path)) {
    return(path)
  }
  path <- testthat::test_path("..", "..", "inst", "scripts", "run_spatialize.R")
  if (file.exists(path)) {
    return(path)
  }
  ""
}

testthat::test_that("legacy mapping drops exactly 105 granular items on cft_mapping", {
  diag <- whep::diagnose_irrig_rf_coverage(method = "legacy")
  s <- attr(diag, "summary")

  testthat::expect_identical(s$method, "legacy")
  testthat::expect_identical(s$n_items, 159L)
  testthat::expect_identical(s$n_matched, 54L)
  testthat::expect_identical(s$n_dropped, 105L)
  testthat::expect_identical(s$n_cft_classes, 34L)
  testthat::expect_identical(s$n_cft_matched, 15L)
  testthat::expect_identical(s$n_cft_dropped, 19L)

  expected_dropped_cfts <- c(
    "citrus",
    "cocoa",
    "coffee",
    "cotton",
    "fibres_other",
    "grapes",
    "nuts_temperate",
    "nuts_tropical",
    "oil_crops_coconut",
    "oil_crops_oilpalm",
    "oil_crops_olives",
    "rubber",
    "spices",
    "stimulants_other",
    "tea",
    "temperate_fruits",
    "tobacco",
    "tropical_fruits",
    "vegetables"
  )
  testthat::expect_identical(s$dropped_cft_names, expected_dropped_cfts)

  dropped <- diag[!diag$matched, , drop = FALSE]
  testthat::expect_identical(nrow(dropped), 105L)
  testthat::expect_true(all(dropped$cft_lpjml == "others"))
  testthat::expect_identical(sum(dropped$luh2_type == "c3ann"), 40L)
  testthat::expect_identical(sum(dropped$luh2_type == "c3per"), 65L)
  testthat::expect_true(all(dropped$unmapped_reason == "unmatched_cft_name"))
  testthat::expect_true(all(
    c(248L, 254L, 260L, 328L, 388L, 560L, 656L) %in% s$dropped_item_codes
  ))
  testthat::expect_identical(length(s$dropped_item_codes), 105L)
  testthat::expect_identical(length(s$dropped_item_names), 105L)
  testthat::expect_false(anyNA(s$dropped_item_names))

  csv_path <- system.file("extdata", "cft_mapping.csv", package = "whep")
  if (nzchar(csv_path) && file.exists(csv_path)) {
    cm_csv <- readr::read_csv(csv_path, show_col_types = FALSE)
    s_csv <- attr(
      whep::diagnose_irrig_rf_coverage(cm_csv, method = "legacy"),
      "summary"
    )
    testthat::expect_identical(s_csv$n_matched, 54L)
    testthat::expect_identical(s_csv$n_dropped, 105L)
    testthat::expect_identical(s_csv$dropped_item_codes, s$dropped_item_codes)
  }
})

testthat::test_that("legacy method matches the prior inner_join bit-for-bit", {
  ratios <- whep::default_irrig_rf_ratios()
  expected <- whep::cft_mapping |>
    dplyr::select("item_prod_code", "cft_name") |>
    dplyr::inner_join(ratios, by = "cft_name")

  default_out <- whep::map_irrig_rf_ratios()
  legacy_out <- whep::map_irrig_rf_ratios(method = "legacy")

  testthat::expect_identical(default_out, legacy_out)
  testthat::expect_identical(nrow(legacy_out), 54L)
  testthat::expect_identical(
    legacy_out[, c(
      "item_prod_code",
      "cft_name",
      "yield_ratio",
      "n_rate_ratio"
    )],
    expected
  )
  testthat::expect_identical(legacy_out$ratio_cft, legacy_out$cft_name)
  testthat::expect_true(all(legacy_out$method_irrig_rf_map == "legacy"))
})

testthat::test_that("cft_lpjml recovers all 105 dropped granular items", {
  legacy_out <- whep::map_irrig_rf_ratios(method = "legacy")
  full_out <- whep::map_irrig_rf_ratios(method = "cft_lpjml")
  diag_full <- whep::diagnose_irrig_rf_coverage(method = "cft_lpjml")
  s <- attr(diag_full, "summary")

  testthat::expect_identical(nrow(full_out), 159L)
  testthat::expect_identical(s$n_items, 159L)
  testthat::expect_identical(s$n_matched, 159L)
  testthat::expect_identical(s$n_dropped, 0L)
  testthat::expect_identical(s$n_cft_dropped, 0L)
  testthat::expect_identical(s$dropped_cft_names, character(0L))
  testthat::expect_identical(s$dropped_item_codes, integer(0L))
  testthat::expect_identical(s$dropped_item_names, character(0L))

  testthat::expect_identical(
    sum(diag_full$match_source == "direct_cft_name"),
    54L
  )
  testthat::expect_identical(
    sum(diag_full$match_source == "luh2_others_group"),
    105L
  )
  testthat::expect_true(all(full_out$method_irrig_rf_map == "cft_lpjml"))

  overlap <- dplyr::inner_join(
    legacy_out,
    full_out,
    by = "item_prod_code",
    suffix = c("_legacy", "_lpjml")
  )
  testthat::expect_identical(nrow(overlap), 54L)
  testthat::expect_identical(
    overlap$yield_ratio_legacy,
    overlap$yield_ratio_lpjml
  )
  testthat::expect_identical(
    overlap$n_rate_ratio_legacy,
    overlap$n_rate_ratio_lpjml
  )

  recovered <- diag_full[diag_full$match_source == "luh2_others_group", ]
  ann <- recovered[recovered$luh2_type == "c3ann", ]
  per <- recovered[recovered$luh2_type == "c3per", ]
  testthat::expect_identical(nrow(ann), 40L)
  testthat::expect_identical(nrow(per), 65L)
  testthat::expect_true(all(ann$ratio_cft == "others_annual"))
  testthat::expect_true(all(ann$yield_ratio == 1.3))
  testthat::expect_true(all(ann$n_rate_ratio == 1.3))
  testthat::expect_true(all(per$ratio_cft == "others_perennial"))
  testthat::expect_true(all(per$yield_ratio == 1.2))
  testthat::expect_true(all(per$n_rate_ratio == 1.2))

  spot <- full_out[full_out$item_prod_code %in% c(328L, 544L, 260L, 248L), ]
  spot <- spot[order(spot$item_prod_code), ]
  testthat::expect_identical(spot$item_prod_code, c(248L, 260L, 328L, 544L))
  testthat::expect_identical(
    spot$ratio_cft,
    c("others_perennial", "others_perennial", "others_annual", "others_annual")
  )

  testthat::skip_if_not_installed("pointblank")
  full_out |>
    pointblank::expect_col_exists(
      c(
        "item_prod_code",
        "cft_name",
        "ratio_cft",
        "yield_ratio",
        "n_rate_ratio",
        "method_irrig_rf_map"
      )
    ) |>
    pointblank::expect_col_vals_not_null(dplyr::everything()) |>
    pointblank::expect_col_vals_gt(c("yield_ratio", "n_rate_ratio"), 0) |>
    pointblank::expect_col_vals_in_set("method_irrig_rf_map", "cft_lpjml")
})

testthat::test_that("cft_lpjml supports 13-class others tables and granular overrides", {
  ratios_13 <- whep::default_irrig_rf_ratios() |>
    dplyr::filter(
      !.data$cft_name %in%
        c("oil_crops_other", "others_annual", "others_perennial")
    ) |>
    dplyr::bind_rows(
      tibble::tibble(
        cft_name = "others",
        yield_ratio = 1.25,
        n_rate_ratio = 1.22
      )
    )

  cm_no_luh2 <- dplyr::select(whep::cft_mapping, -"luh2_type")
  diag_13 <- whep::diagnose_irrig_rf_coverage(
    cm_no_luh2,
    irrig_rf_ratios = ratios_13,
    method = "cft_lpjml"
  )
  out_13 <- whep::map_irrig_rf_ratios(
    cm_no_luh2,
    irrig_rf_ratios = ratios_13,
    method = "cft_lpjml"
  )

  testthat::expect_identical(nrow(out_13), 159L)
  testthat::expect_identical(sum(diag_13$match_source == "cft_lpjml"), 118L)
  testthat::expect_true(all(
    out_13$yield_ratio[diag_13$cft_lpjml == "others"] == 1.25
  ))

  ratios_with_cotton <- whep::default_irrig_rf_ratios() |>
    dplyr::bind_rows(
      tibble::tibble(cft_name = "cotton", yield_ratio = 1.8, n_rate_ratio = 1.5)
    )
  out_override <- whep::map_irrig_rf_ratios(
    whep::cft_mapping,
    irrig_rf_ratios = ratios_with_cotton,
    method = "cft_lpjml"
  )
  cotton_row <- out_override[out_override$item_prod_code == 328L, ]
  testthat::expect_identical(cotton_row$ratio_cft, "cotton")
  testthat::expect_identical(cotton_row$yield_ratio, 1.8)
  testthat::expect_identical(cotton_row$n_rate_ratio, 1.5)
})

testthat::test_that("cft_lpjml aborts loudly on unknown cft_lpjml or incomplete inputs", {
  bad_lpjml <- tibble::tribble(
    ~item_prod_code, ~item_prod_name, ~cft_name, ~cft_lpjml, ~luh2_type,
    15L,             "Wheat",         "rice",    "mystery",  "c3ann"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(bad_lpjml, method = "cft_lpjml"),
    class = "whep_irrig_rf_unmapped_cft"
  )
  diag_bad <- whep::diagnose_irrig_rf_coverage(bad_lpjml, method = "cft_lpjml")
  testthat::expect_false(diag_bad$matched)
  testthat::expect_identical(diag_bad$unmapped_reason, "unknown_cft_lpjml")

  na_lpjml <- tibble::tribble(
    ~item_prod_code, ~cft_name, ~cft_lpjml, ~luh2_type,
    328L,            "cotton",  NA,         "c3ann"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(na_lpjml, method = "cft_lpjml"),
    class = "whep_irrig_rf_unmapped_cft"
  )

  no_luh2 <- tibble::tribble(
    ~item_prod_code, ~cft_name, ~cft_lpjml,
    328L,            "cotton",  "others"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(no_luh2, method = "cft_lpjml"),
    class = "whep_irrig_rf_unmapped_cft"
  )
  testthat::expect_identical(
    whep::diagnose_irrig_rf_coverage(
      no_luh2,
      method = "cft_lpjml"
    )$unmapped_reason,
    "missing_luh2_type"
  )

  bad_luh2 <- tibble::tribble(
    ~item_prod_code, ~cft_name, ~cft_lpjml, ~luh2_type,
    328L,            "cotton",  "others",   "c4per"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(bad_luh2, method = "cft_lpjml"),
    class = "whep_irrig_rf_unmapped_cft"
  )
  testthat::expect_identical(
    whep::diagnose_irrig_rf_coverage(
      bad_luh2,
      method = "cft_lpjml"
    )$unmapped_reason,
    "unknown_luh2_type"
  )

  missing_per <- dplyr::filter(
    whep::default_irrig_rf_ratios(),
    .data$cft_name != "others_perennial"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(
      whep::cft_mapping,
      irrig_rf_ratios = missing_per,
      method = "cft_lpjml"
    ),
    class = "whep_irrig_rf_unmapped_cft"
  )
  diag_miss_per <- whep::diagnose_irrig_rf_coverage(
    whep::cft_mapping,
    irrig_rf_ratios = missing_per,
    method = "cft_lpjml"
  )
  testthat::expect_identical(
    sum(diag_miss_per$unmapped_reason == "missing_ratio_class", na.rm = TRUE),
    67L
  )
})

testthat::test_that("schema validation and empty inputs behave cleanly", {
  testthat::expect_error(
    whep::map_irrig_rf_ratios("not_a_df"),
    class = "whep_irrig_rf_schema"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(tibble::tibble(item_prod_code = 15L)),
    class = "whep_irrig_rf_schema"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(
      tibble::tibble(item_prod_code = 15L, cft_name = "rice"),
      method = "cft_lpjml"
    ),
    class = "whep_irrig_rf_schema"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(
      tibble::tibble(item_prod_code = NA_integer_, cft_name = "rice")
    ),
    class = "whep_irrig_rf_schema"
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(
      tibble::tibble(item_prod_code = c(15L, 15L), cft_name = c("rice", "rice"))
    )
  )

  bad_ratios <- tibble::tibble(
    cft_name = c("rice", "rice"),
    yield_ratio = c(1.6, 1.6),
    n_rate_ratio = c(1.4, 1.4)
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = bad_ratios),
    class = "whep_irrig_rf_schema"
  )
  zero_ratio <- tibble::tibble(
    cft_name = "rice",
    yield_ratio = 0,
    n_rate_ratio = 1.4
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = zero_ratio),
    class = "whep_irrig_rf_schema"
  )

  empty_cm <- whep::cft_mapping[0L, ]
  for (m in c("legacy", "cft_lpjml")) {
    out <- whep::map_irrig_rf_ratios(empty_cm, method = m)
    testthat::expect_identical(nrow(out), 0L)
    testthat::expect_identical(
      names(out),
      c(
        "item_prod_code",
        "cft_name",
        "ratio_cft",
        "yield_ratio",
        "n_rate_ratio",
        "method_irrig_rf_map"
      )
    )
    diag_e <- whep::diagnose_irrig_rf_coverage(empty_cm, method = m)
    testthat::expect_identical(nrow(diag_e), 0L)
    testthat::expect_identical(attr(diag_e, "summary")$n_items, 0L)
  }
})

testthat::test_that(".resolve_irrig_rf_map honors arg > option > env var > legacy", {
  withr::local_options(list(whep.irrig_rf_map = NULL))
  withr::local_envvar(c(WHEP_IRRIG_RF_MAP = NA))
  testthat::expect_identical(whep:::.resolve_irrig_rf_map(), "legacy")

  withr::with_envvar(c(WHEP_IRRIG_RF_MAP = ""), {
    testthat::expect_identical(whep:::.resolve_irrig_rf_map(), "legacy")
  })
  withr::with_envvar(c(WHEP_IRRIG_RF_MAP = "cft_lpjml"), {
    testthat::expect_identical(whep:::.resolve_irrig_rf_map(), "cft_lpjml")
    testthat::expect_identical(whep:::.resolve_irrig_rf_map("legacy"), "legacy")
  })
  withr::with_envvar(c(WHEP_IRRIG_RF_MAP = "legacy"), {
    withr::with_options(list(whep.irrig_rf_map = "cft_lpjml"), {
      testthat::expect_identical(whep:::.resolve_irrig_rf_map(), "cft_lpjml")
      testthat::expect_identical(
        whep:::.resolve_irrig_rf_map("legacy"),
        "legacy"
      )
    })
  })
  withr::with_envvar(c(WHEP_IRRIG_RF_MAP = "bogus"), {
    testthat::expect_error(whep:::.resolve_irrig_rf_map())
  })
  testthat::expect_error(whep:::.resolve_irrig_rf_map("bogus"))
})

testthat::test_that("prepare_spatialize_all delegates ratios and conserves yield mass", {
  path <- .prepare_spatialize_path()
  if (!nzchar(path)) {
    .skip_no_prepare_spatialize()
  }
  testthat::expect_no_error(parse(file = path))

  src <- paste(readLines(path, warn = FALSE), collapse = "\n")
  testthat::expect_match(src, "whep::map_irrig_rf_ratios\\(")
  testthat::expect_match(src, "whep::default_irrig_rf_ratios\\(")
  testthat::expect_no_match(src, '"others_annual",[[:space:]]*1\\.3')

  testthat::skip_if_not_installed("ncdf4")
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)

  cm <- env$.read_cft_mapping()
  withr::local_options(list(whep.irrig_rf_map = NULL))
  withr::local_envvar(c(WHEP_IRRIG_RF_MAP = NA))

  ir_legacy <- suppressMessages(env$.prepare_item_irrig_rf_ratios(cm))
  ir_lpjml <- suppressMessages(
    env$.prepare_item_irrig_rf_ratios(cm, irrig_rf_map = "cft_lpjml")
  )
  testthat::expect_identical(nrow(ir_legacy), 54L)
  testthat::expect_identical(nrow(ir_lpjml), 159L)

  crops_fix <- tibble::tribble(
    ~lon,   ~lat,  ~year, ~area_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha, ~pft,
    -5.25,  37.75, 2010L, 203L,       15L,             60,          40,            1L,
    -5.25,  37.75, 2010L, 203L,       328L,            60,          40,            13L,
    -5.25,  37.75, 2010L, 203L,       260L,            60,          40,            13L
  )
  yields_fix <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~yield_t_ha,
    2010L, 203L,       15L,             4.0,
    2010L, 203L,       328L,            2.0,
    2010L, 203L,       260L,            3.0
  )

  y_leg <- env$.spatialize_yields_chunk(crops_fix, yields_fix, NULL, ir_legacy)
  y_lpj <- env$.spatialize_yields_chunk(crops_fix, yields_fix, NULL, ir_lpjml)

  y_leg <- y_leg[order(item_prod_code)]
  y_lpj <- y_lpj[order(item_prod_code)]

  testthat::expect_equal(
    y_leg$yield_irrigated / y_leg$yield_rainfed,
    c(1.3, 1.0, 1.0)
  )
  testthat::expect_equal(
    y_lpj$yield_irrigated / y_lpj$yield_rainfed,
    c(1.3, 1.2, 1.3)
  )

  for (res in list(y_leg, y_lpj)) {
    prod_split <- res$yield_rainfed *
      res$rainfed_ha +
      res$yield_irrigated * res$irrigated_ha
    prod_total <- yields_fix$yield_t_ha[order(yields_fix$item_prod_code)] *
      (res$rainfed_ha + res$irrigated_ha)
    testthat::expect_equal(prod_split, prod_total)
  }
})

testthat::test_that("run_spatialize.R parses, delegates, and runs its ratio block", {
  path <- .run_spatialize_script_path()
  testthat::skip_if(!nzchar(path), "inst/scripts/run_spatialize.R absent")

  exprs <- parse(file = path)
  src <- paste(readLines(path, warn = FALSE), collapse = "\n")
  testthat::expect_match(src, "whep:::[.]resolve_irrig_rf_map\\(")
  testthat::expect_match(src, "whep::default_irrig_rf_ratios\\(")
  testthat::expect_match(src, "whep::map_irrig_rf_ratios\\(")
  testthat::expect_match(src, "whep::diagnose_irrig_rf_coverage\\(")
  testthat::expect_no_match(src, '"others_annual",[[:space:]]*1\\.3')

  target_lhs <- c("irrig_rf_map", "irrig_rf_ratios", "item_ratios", "ratio_cov")
  keep_expr <- vapply(
    exprs,
    function(e) {
      is.call(e) &&
        identical(e[[1L]], as.name("<-")) &&
        is.symbol(e[[2L]]) &&
        as.character(e[[2L]]) %in% target_lhs
    },
    logical(1L)
  )
  block <- exprs[keep_expr]
  testthat::expect_identical(length(block), length(target_lhs))

  withr::local_options(list(whep.irrig_rf_map = NULL))
  withr::local_envvar(c(WHEP_IRRIG_RF_MAP = NA))

  env_leg <- new.env(parent = globalenv())
  env_leg$cft_mapping <- whep::cft_mapping
  suppressMessages(eval(block, envir = env_leg))
  testthat::expect_identical(env_leg$irrig_rf_map, "legacy")
  testthat::expect_identical(nrow(env_leg$item_ratios), 54L)
  testthat::expect_identical(env_leg$ratio_cov$n_dropped, 105L)

  env_lpj <- new.env(parent = globalenv())
  env_lpj$cft_mapping <- whep::cft_mapping
  withr::with_envvar(c(WHEP_IRRIG_RF_MAP = "cft_lpjml"), {
    suppressMessages(eval(block, envir = env_lpj))
  })
  testthat::expect_identical(env_lpj$irrig_rf_map, "cft_lpjml")
  testthat::expect_identical(nrow(env_lpj$item_ratios), 159L)
  testthat::expect_identical(env_lpj$ratio_cov$n_dropped, 0L)
})

# ---- Mechanical invariant hardening -----------------------------------------

testthat::test_that("irrig_rf functions propagate restricted provenance", {
  cm_sub <- whep::cft_mapping[seq_len(5L), , drop = FALSE]
  cm_rest <- whep::whep_carry_access(
    dplyr::mutate(cm_sub, data_access = "restricted")
  )
  cm_rest_dt <- whep::whep_carry_access(
    data.table::as.data.table(dplyr::mutate(cm_sub, data_access = "restricted"))
  )
  rat_rest <- whep::whep_carry_access(
    dplyr::mutate(whep::default_irrig_rf_ratios(), data_access = "restricted")
  )

  for (m in c("legacy", "cft_lpjml")) {
    out_cm <- whep::map_irrig_rf_ratios(cm_rest, method = m)
    testthat::expect_identical(whep::whep_data_access(out_cm), "restricted")
    testthat::expect_s3_class(out_cm, "whep_restricted_tbl")

    out_dt <- whep::map_irrig_rf_ratios(cm_rest_dt, method = m)
    testthat::expect_identical(whep::whep_data_access(out_dt), "restricted")
    testthat::expect_s3_class(out_dt, "whep_restricted_tbl")
    testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))

    out_rat <- whep::map_irrig_rf_ratios(
      cm_sub,
      irrig_rf_ratios = rat_rest,
      method = m
    )
    testthat::expect_identical(whep::whep_data_access(out_rat), "restricted")

    out_0 <- whep::map_irrig_rf_ratios(cm_rest[0L, ], method = m)
    testthat::expect_identical(nrow(out_0), 0L)
    testthat::expect_identical(whep::whep_data_access(out_0), "restricted")

    diag_cm <- whep::diagnose_irrig_rf_coverage(cm_rest, method = m)
    testthat::expect_identical(whep::whep_data_access(diag_cm), "restricted")
    testthat::expect_s3_class(diag_cm, "whep_restricted_tbl")
    testthat::expect_identical(attr(diag_cm, "summary")$n_items, 5L)

    diag_rat <- whep::diagnose_irrig_rf_coverage(
      cm_sub,
      irrig_rf_ratios = rat_rest,
      method = m
    )
    testthat::expect_identical(whep::whep_data_access(diag_rat), "restricted")

    diag_0 <- whep::diagnose_irrig_rf_coverage(cm_rest[0L, ], method = m)
    testthat::expect_identical(whep::whep_data_access(diag_0), "restricted")
  }
})

testthat::test_that("item_prod_code overflow, matrices, and duplicate cols abort", {
  cm_ovf <- tibble::tibble(
    item_prod_code = c(3e9, 4e9),
    cft_name = c("rice", "rice")
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_ovf, method = "legacy"),
    class = "whep_irrig_rf_schema"
  )

  cm_min <- tibble::tibble(item_prod_code = -2147483648, cft_name = "rice")
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_min, method = "legacy"),
    class = "whep_irrig_rf_schema"
  )

  cm_mat <- data.frame(cft_name = "rice", stringsAsFactors = FALSE)
  cm_mat$item_prod_code <- matrix(15L, 1L, 1L)
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_mat),
    class = "whep_irrig_rf_schema"
  )

  rat_mat <- data.frame(cft_name = "rice", stringsAsFactors = FALSE)
  rat_mat$yield_ratio <- matrix(1.6, 1L, 1L)
  rat_mat$n_rate_ratio <- 1.4
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = rat_mat),
    class = "whep_irrig_rf_schema"
  )

  rat_chr_mat <- data.frame(yield_ratio = 1.6, n_rate_ratio = 1.4)
  rat_chr_mat$cft_name <- matrix("rice", 1L, 1L)
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = rat_chr_mat),
    class = "whep_irrig_rf_schema"
  )

  cm_dup_col <- data.frame(
    item_prod_code = 15L,
    item_prod_code = 27L,
    cft_name = "rice",
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_dup_col),
    class = "whep_irrig_rf_schema"
  )

  rat_dup_col <- data.frame(
    cft_name = "rice",
    yield_ratio = 1.6,
    yield_ratio = -1,
    n_rate_ratio = 1.4,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = rat_dup_col),
    class = "whep_irrig_rf_schema"
  )
})

testthat::test_that("non-character cft cols and whitespace ratio keys abort", {
  cm_num <- tibble::tibble(item_prod_code = 15L, cft_name = 123)
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_num),
    class = "whep_irrig_rf_schema"
  )

  cm_list <- tibble::tibble(item_prod_code = 15L, cft_name = list("rice"))
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_list),
    class = "whep_irrig_rf_schema"
  )

  cm_lgl <- tibble::tibble(
    item_prod_code = 15L,
    cft_name = "rice",
    cft_lpjml = TRUE
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_lgl, method = "cft_lpjml"),
    class = "whep_irrig_rf_schema"
  )

  cm_bad_luh2 <- tibble::tibble(
    item_prod_code = 15L,
    cft_name = "rice",
    cft_lpjml = "rice",
    luh2_type = 1L
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_bad_luh2, method = "cft_lpjml"),
    class = "whep_irrig_rf_schema"
  )

  rat_blank <- tibble::tibble(
    cft_name = "   ",
    yield_ratio = 1.3,
    n_rate_ratio = 1.3
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = rat_blank),
    class = "whep_irrig_rf_schema"
  )

  rat_pad <- tibble::tibble(
    cft_name = " rice ",
    yield_ratio = 1.6,
    n_rate_ratio = 1.4
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(irrig_rf_ratios = rat_pad),
    class = "whep_irrig_rf_schema"
  )
})

testthat::test_that(".resolve_irrig_rf_map rejects non-scalar options and args", {
  testthat::expect_error(
    whep:::.resolve_irrig_rf_map(c("legacy", "cft_lpjml"))
  )
  withr::with_options(
    list(whep.irrig_rf_map = c("legacy", "cft_lpjml")),
    {
      testthat::expect_error(whep:::.resolve_irrig_rf_map())
    }
  )
  withr::with_options(
    list(whep.irrig_rf_map = character(0L)),
    {
      testthat::expect_error(whep:::.resolve_irrig_rf_map())
    }
  )
})

testthat::test_that("data.table, grouped_df, NA luh2_type, and cli glue stay safe", {
  cm_dt <- data.table::as.data.table(whep::cft_mapping)
  cm_dt_snap <- data.table::copy(cm_dt)
  rat_dt <- data.table::as.data.table(whep::default_irrig_rf_ratios())
  rat_dt_snap <- data.table::copy(rat_dt)

  for (m in c("legacy", "cft_lpjml")) {
    ref <- whep::map_irrig_rf_ratios(method = m)
    got_dt <- whep::map_irrig_rf_ratios(cm_dt, rat_dt, method = m)
    testthat::expect_identical(got_dt, ref)
    testthat::expect_null(attr(got_dt, ".internal.selfref", exact = TRUE))

    cm_grp <- dplyr::group_by(whep::cft_mapping, .data$cft_name)
    got_grp <- whep::map_irrig_rf_ratios(cm_grp, method = m)
    testthat::expect_identical(got_grp, ref)
    testthat::expect_false(dplyr::is_grouped_df(got_grp))
  }
  testthat::expect_identical(cm_dt, cm_dt_snap)
  testthat::expect_identical(rat_dt, rat_dt_snap)

  cm_na_luh2 <- tibble::tribble(
    ~item_prod_code, ~cft_name, ~cft_lpjml, ~luh2_type,
    260L,            "olives",  "others",   "c3per",
    328L,            "cotton",  "others",   NA_character_
  )
  diag_na <- whep::diagnose_irrig_rf_coverage(cm_na_luh2, method = "cft_lpjml")
  testthat::expect_identical(diag_na$matched, c(TRUE, FALSE))
  testthat::expect_identical(
    diag_na$unmapped_reason,
    c(NA_character_, "unknown_luh2_type")
  )
  testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_na_luh2, method = "cft_lpjml"),
    class = "whep_irrig_rf_unmapped_cft"
  )

  cm_brace <- tibble::tribble(
    ~item_prod_code, ~item_prod_name, ~cft_name, ~cft_lpjml, ~luh2_type,
    15L,             "{1+1}",         "{bad}",   "mystery",  "c3ann"
  )
  cnd_b <- testthat::expect_error(
    whep::map_irrig_rf_ratios(cm_brace, method = "cft_lpjml"),
    class = "whep_irrig_rf_unmapped_cft"
  )
  testthat::expect_match(conditionMessage(cnd_b), "\\{1\\+1\\}")
  testthat::expect_match(conditionMessage(cnd_b), "\\{bad\\}")

  empty_diag <- whep::diagnose_irrig_rf_coverage()[0L, ]
  cnd_0 <- testthat::expect_error(
    whep:::.abort_unmapped_irrig_rf(empty_diag),
    class = "whep_irrig_rf_unmapped_cft"
  )
  testthat::expect_no_match(conditionMessage(cnd_0), "cft_name=, cft_lpjml=")
})
