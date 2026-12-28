# Direct offline unit and invariant tests for `R/cbs_processing.R`.
# Complements `test_commodity_balance_sheet.R`, `test_build_cbs.R`, and
# `test_cbs_inputs_polity.R` by exercising public and internal processing
# boundaries, conservation invariants, fast-path vs fallback parity, error
# classes, caller `data.table` immutability, and `whep_carry_access()`.

# -- build_processing_coefs() & formatting -------------------------------------

testthat::test_that("build_processing_coefs covers example, empty/no-proc, invariants, and access", {
  testthat::skip_if_not_installed("pointblank")

  ex <- whep::build_processing_coefs(example = TRUE)
  testthat::expect_s3_class(ex, "tbl_df")
  testthat::expect_gt(nrow(ex), 0L)

  # Multi-polity, multi-year, multi-item fixture with restricted provenance
  cbs_dt <- data.table::data.table(
    year = c(2014L, 2014L, 2015L, 2015L, 2015L, 2015L, 2015L, 2015L, 2015L),
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "FRA-1919-2025",
      "FRA-1919-2025"
    ),
    item_cbs_code = c(
      2555L,
      2571L,
      2555L,
      2555L,
      2571L,
      2590L,
      2555L,
      2571L,
      2590L
    ),
    element = c(
      "processing",
      "production",
      "processing",
      "processing",
      "production",
      "production",
      "processing",
      "production",
      "production"
    ),
    value = c(500, 90, 1000, 0, 200, 750, 400, 60, 340)
  )
  snap_dt <- serialize(cbs_dt, NULL)
  cbs_r <- whep:::.mark_restricted_derived(data.table::copy(cbs_dt))

  # Window restricts to 2015 only; zero processing row dropped; caller DT immutable
  coefs <- whep::build_processing_coefs(
    cbs_dt,
    start_year = 2015L,
    end_year = 2015L
  )
  testthat::expect_identical(serialize(cbs_dt, NULL), snap_dt)
  testthat::expect_true(all(coefs$year == 2015L))
  testthat::expect_true(all(coefs$value_to_process != 0))
  testthat::expect_false("area_code" %in% names(coefs))

  # Algebraic conversion-factor invariants via pointblank
  pointblank::expect_col_vals_expr(
    coefs,
    rlang::expr(dplyr::near(
      value_to_process * initial_conversion_factor,
      initial_value_processed,
      tol = 1e-8
    ))
  )
  pointblank::expect_col_vals_expr(
    coefs,
    rlang::expr(dplyr::near(
      initial_conversion_factor * conversion_factor_scaling,
      final_conversion_factor,
      tol = 1e-8
    ))
  )
  pointblank::expect_col_vals_expr(
    coefs,
    rlang::expr(dplyr::near(
      value_to_process * final_conversion_factor,
      final_value_processed,
      tol = 1e-8
    ))
  )

  # Conservation invariant: calibrated processed output reproduces observed prod
  obs_prod <- cbs_dt[element == "production" & year == 2015L]
  got_prod <- coefs |>
    dplyr::summarise(
      final_val = sum(.data$final_value_processed),
      .by = c("year", "polity_code", "item_cbs_code_processed")
    ) |>
    dplyr::inner_join(
      tibble::as_tibble(obs_prod),
      by = c(
        "year",
        "polity_code",
        "item_cbs_code_processed" = "item_cbs_code"
      )
    )
  testthat::expect_identical(nrow(got_prod), 4L)
  testthat::expect_equal(got_prod$final_val, got_prod$value, tolerance = 1e-8)

  # Restricted access carried on BOTH non-empty and empty early-return branches
  coefs_r <- whep::build_processing_coefs(
    cbs_r,
    start_year = 2015L,
    end_year = 2015L
  )
  testthat::expect_identical(whep::whep_data_access(coefs_r), "restricted")

  empty_win <- whep::build_processing_coefs(
    cbs_r,
    start_year = 2020L,
    end_year = 2020L
  )
  testthat::expect_identical(nrow(empty_win), 0L)
  testthat::expect_identical(whep::whep_data_access(empty_win), "restricted")
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "item_cbs_code_to_process",
      "value_to_process",
      "item_cbs_code_processed",
      "initial_conversion_factor",
      "initial_value_processed",
      "conversion_factor_scaling",
      "final_conversion_factor",
      "final_value_processed"
    ) %in%
      names(empty_win)
  ))

  # Duplicate production rows exercise merge(..., allow.cartesian = TRUE) fallback
  cbs_dup <- dplyr::bind_rows(
    tibble::as_tibble(cbs_dt[year == 2015L]),
    tibble::tibble(
      year = 2015L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2571L,
      element = "production",
      value = 200
    )
  )
  coefs_dup <- whep::build_processing_coefs(
    cbs_dup,
    start_year = 2015L,
    end_year = 2015L
  )
  testthat::expect_gt(nrow(coefs_dup), nrow(coefs))
  testthat::expect_true(all(is.finite(coefs_dup$final_conversion_factor)))

  # Legacy area_code-only input emits area_code instead of polity_code
  cbs_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,     ~value,
    2015L, 203L,       2555L,          "processing", 1000,
    2015L, 203L,       2571L,          "production", 200
  )
  coefs_leg <- whep::build_processing_coefs(
    cbs_leg,
    start_year = 2015L,
    end_year = 2015L
  )
  testthat::expect_true("area_code" %in% names(coefs_leg))
  testthat::expect_false("polity_code" %in% names(coefs_leg))
  testthat::expect_true("reporting_polity_code" %in% names(coefs_leg))
})

testthat::test_that(".prepare_cb_processing_for_cbs and .wide_cbs_to_long enforce filters & copy", {
  cb_in <- tibble::tribble(
    ~ProcessedItem,       ~item_cbs,        ~Product_fraction, ~Value_fraction,
    "Barley and products", "Beer",          6.55,              0.9,
    "Hops",               "Beer",           0.28,              NA_real_,
    "Maize and products", "Beer",           6.55,              0.9,
    "Wheat and products", "Beer",           6.55,              0.9,
    "Maize and products", "Maize Germ Oil", 0.05,              0.5
  )
  cb_out <- whep:::.prepare_cb_processing_for_cbs(cb_in)
  testthat::expect_identical(
    cb_out$ProcessedItem[cb_out$item_cbs == "Beer"],
    c("Barley and products", "Hops")
  )
  testthat::expect_true("Maize Germ Oil" %in% cb_out$item_cbs)

  # .wide_cbs_to_long fast path copies DT, carries access, handles unknown codes
  dt_in <- data.table::data.table(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2511L, 999999L),
    element = c("food", "food"),
    value = c(100, 50)
  )
  dt_r <- whep:::.mark_restricted_derived(dt_in)
  snap <- serialize(dt_r, NULL)
  res <- whep:::.wide_cbs_to_long(dt_r)
  testthat::expect_identical(serialize(dt_r, NULL), snap)
  testthat::expect_false("item_cbs" %in% names(dt_r))
  testthat::expect_identical(res$item_cbs[1L], "Wheat and products")
  testthat::expect_true(is.na(res$item_cbs[2L]))
  testthat::expect_identical(whep::whep_data_access(res), "restricted")

  # When item_cbs already exists, left_join fallback runs without error
  tbl_has <- tibble::tibble(
    year = 2015L,
    item_cbs_code = 2511L,
    item_cbs = "Wheat and products"
  )
  res_has <- whep:::.wide_cbs_to_long(tbl_has)
  testthat::expect_identical(nrow(res_has), 1L)
})

# -- Global calibration & pre-1961 masking -------------------------------------

testthat::test_that(".calibrate_global_scaling excludes Flour, fixes OPR, and masks pre-1961", {
  opr_item <- whep::items_full$item_cbs[
    !is.na(whep::items_full$comm_group) &
      whep::items_full$comm_group == "Other processing residues"
  ][1L]

  # Pre-1961 (1955) carries distorted scaling_raw = 9.0 that must be masked to NA
  # and backfilled from 1961 (2.0), while 1965 = 4.0 and 1963 interpolates to 3.0.
  raw_glo <- tibble::tribble(
    ~year, ~item_cbs,       ~element,     ~value_proc,
    1955L, "Soyabean Oil",  "production", 100,
    1961L, "Soyabean Oil",  "production", 100,
    1963L, "Soyabean Oil",  "production", 100,
    1965L, "Soyabean Oil",  "production", 100,
    1961L, "Flour",         "production", 100,
    1961L, opr_item,        "production", 100,
    1961L, "Groundnut Oil", "production", 100
  )
  cbs_glo <- tibble::tribble(
    ~year, ~item_cbs,      ~element,     ~value,
    1955L, "Soyabean Oil", "production", 900,
    1961L, "Soyabean Oil", "production", 200,
    1965L, "Soyabean Oil", "production", 400,
    1961L, "Flour",        "production", 80,
    1961L, opr_item,       "production", 500
  )

  cal <- whep:::.calibrate_global_scaling(raw_glo, cbs_glo)
  testthat::expect_false("Flour" %in% cal$item_cbs)

  soy <- cal |>
    dplyr::filter(.data$item_cbs == "Soyabean Oil") |>
    dplyr::arrange(.data$year)
  # 1963 has NA scaling_raw -> set to 1 BEFORE year < 1961 mask!
  # 1955 masked to NA -> NOCB from 1961 (2.0).
  testthat::expect_equal(soy$scaling, c(2, 2, 1, 4), tolerance = 1e-12)
  # OPR item forced to scaling == 1 despite raw ratio 5.0
  testthat::expect_equal(cal$scaling[cal$item_cbs == opr_item], 1)
  # Missing global prod (Groundnut Oil) -> NA scaling_raw -> scaling == 1
  testthat::expect_equal(cal$scaling[cal$item_cbs == "Groundnut Oil"], 1)

  # .build_global_proc_coefs scales Product_fraction and drops NA-year rows
  cb_sub <- tibble::tribble(
    ~ProcessedItem, ~item_cbs,      ~Product_fraction, ~Value_fraction,
    "Soyabeans",    "Soyabean Oil", 0.18,              0.345,
    "Unmatched",    "NoSuchItem",   0.50,              1.0
  )
  glo_coefs <- whep:::.build_global_proc_coefs(cb_sub, cal)
  testthat::expect_false("NoSuchItem" %in% glo_coefs$item_cbs)
  testthat::expect_false(anyNA(glo_coefs$year))
  testthat::expect_equal(
    glo_coefs$Product_fraction[glo_coefs$year == 1965L],
    0.18 * 4,
    tolerance = 1e-12
  )
})

testthat::test_that(".cbs_calibrate_processing and .cbs_add_processed enforce schema & precedence", {
  # Soyabeans (processing) -> Soyabean Oil/Cake/Soy hulls (Crop products)
  # Milk -> Butter, Ghee (2740, Livestock products: non-Crop-product)
  cbs_dt <- data.table::data.table(
    year = c(2015L, 2015L, 2015L, 2015L, 2015L, 2015L, 2014L),
    area = c("Spain", "Spain", "Spain", "Spain", "Spain", "Spain", "Spain"),
    polity_code = rep("ESP-1800-2025", 7L),
    item_cbs = c(
      "Soyabeans",
      "Soyabean Oil",
      "Soyabean Oil",
      "Butter, Ghee",
      "Wheat and products",
      "Wheat and products",
      "Soyabeans"
    ),
    item_cbs_code = c(2555L, 2571L, 2571L, 2740L, 2511L, 2511L, 2555L),
    element = c(
      "processing",
      "production",
      "food",
      "production",
      "food",
      "production",
      "processing"
    ),
    source = rep("FAOSTAT_FBS_New", 7L),
    value = c(1000, 180, 90, 50, 300, 400, 500)
  )
  snap_dt <- serialize(cbs_dt, NULL)

  proc_res <- whep:::.cbs_calibrate_processing(cbs_dt)
  testthat::expect_identical(serialize(cbs_dt, NULL), snap_dt)
  testthat::expect_setequal(
    names(proc_res),
    c(
      "cb_processing_glo",
      "cbs_glob",
      "processd_raw",
      "processed_agg",
      "no_data_products"
    )
  )
  # Soyabean Cake had no observed production -> scaling_raw sum == 0 -> no_data
  testthat::expect_true("Soyabean Cake" %in% proc_res$no_data_products)
  testthat::expect_false(any(
    is.na(proc_res$processed_agg$value) |
      is.infinite(proc_res$processed_agg$value)
  ))

  # .cbs_add_processed filters to requested years, drops observed Crop products
  # production while keeping Crop products food, keeps Butter observed prod,
  # and carries restricted access without mutating caller DT.
  cbs_r <- whep:::.mark_restricted_derived(data.table::copy(cbs_dt))
  added <- whep:::.cbs_add_processed(cbs_r, proc_res, years = 2015L)
  testthat::expect_identical(whep::whep_data_access(added), "restricted")
  testthat::expect_true(all(added$year == 2015L))
  # Soyabean Oil observed production replaced by Processed source; food kept
  oil_prod <- dplyr::filter(
    added,
    .data$item_cbs_code == 2571L,
    .data$element == "production"
  )
  oil_food <- dplyr::filter(
    added,
    .data$item_cbs_code == 2571L,
    .data$element == "food"
  )
  testthat::expect_identical(oil_prod$source, "Processed")
  testthat::expect_equal(oil_food$value, 90)
  # Butter observed production kept (no positive milk pathway)
  butter <- dplyr::filter(added, .data$item_cbs_code == 2740L)
  testthat::expect_equal(butter$value, 50)
  testthat::expect_identical(butter$source, "FAOSTAT_FBS_New")

  # Direct .resolve_processed_production: positive pathway supersedes Butter,
  # zero/negative pathway leaves Butter observed production standing
  obs_b <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,      ~item_cbs_code, ~element,     ~value, ~source,
    2015L, "ESP-1800-2025", "Butter, Ghee", 2740L,          "production", 50,     "OBS",
    2015L, "FRA-1919-2025", "Butter, Ghee", 2740L,          "production", 70,     "OBS"
  )
  proc_b <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,      ~item_cbs_code, ~element,     ~value, ~source,
    2015L, "ESP-1800-2025", "Butter, Ghee", 2740L,          "production", 65,     "Processed",
    2015L, "FRA-1919-2025", "Butter, Ghee", 2740L,          "production", 0,      "Processed"
  )
  res_b <- whep:::.resolve_processed_production(obs_b, proc_b, whep::items_full)
  testthat::expect_identical(res_b$observed$polity_code, "FRA-1919-2025")
  testthat::expect_identical(res_b$processed$polity_code, "ESP-1800-2025")
  testthat::expect_equal(res_b$processed$value, 65)
})

# -- Unmatched processing redistribution ---------------------------------------

testthat::test_that(".cbs_redistribute_notprocessed conserves mass across modes and fallback paths", {
  # Item 2602 (Onions) has unmatched processing = 100 plus destinies + export.
  # Item 2605 (Vegetables, Other) has unmatched processing = 40 with NA/zero
  # destinies (must fall back to 100% other_uses, never duplicate on NA sibling).
  cbs_dt <- data.table::data.table(
    year = rep(2015L, 9L),
    area = c(rep("Spain", 8L), "Spain_alt"),
    polity_code = rep("ESP-1800-2025", 9L),
    item_cbs = c(
      rep("Onions", 6L),
      rep("Vegetables, Other", 3L)
    ),
    item_cbs_code = c(rep(2602L, 6L), rep(2605L, 3L)),
    element = c(
      "production",
      "domestic_supply",
      "food",
      "feed",
      "export",
      "processing",
      "domestic_supply",
      "food",
      "processing"
    ),
    source = rep("FAOSTAT_FBS_New", 9L),
    value = c(400, 300, 150, 50, 100, 100, 40, NA_real_, 40)
  )
  empty_proc <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    processed_item = character()
  )
  snap <- serialize(cbs_dt, NULL)
  cbs_r <- whep:::.mark_restricted_derived(data.table::copy(cbs_dt))

  # 1. "other_uses" (default): processing -> other_uses; DS unchanged
  out_oth <- whep:::.cbs_redistribute_notprocessed(
    cbs_r,
    empty_proc,
    unmatched_processing = "other_uses"
  )
  testthat::expect_identical(whep::whep_data_access(out_oth), "restricted")
  onions_oth <- out_oth[out_oth$item_cbs_code == 2602L, ]
  testthat::expect_false("processing" %in% onions_oth$element)
  testthat::expect_equal(
    onions_oth$value[onions_oth$element == "other_uses"],
    100
  )
  testthat::expect_equal(
    onions_oth$value[onions_oth$element == "domestic_supply"],
    300
  )

  # 2. "processing": leaves everything untouched (including geo_consistent = FALSE)
  out_proc <- whep:::.cbs_redistribute_notprocessed(
    cbs_dt,
    empty_proc,
    unmatched_processing = "processing"
  )
  testthat::expect_identical(serialize(cbs_dt, NULL), snap)
  testthat::expect_equal(
    out_proc$value[
      out_proc$item_cbs_code == 2602L & out_proc$element == "processing"
    ],
    100
  )

  # 3. "redistribute": pro rata split over food(150)/feed(50)/export(100) = 300
  # -> +50 food, +50/3 feed, +100/3 export; DS + export conserved!
  # Vegetables, Other has NA food -> falls back to 100% other_uses = 40.
  out_red <- whep:::.cbs_redistribute_notprocessed(
    cbs_dt,
    empty_proc,
    unmatched_processing = "redistribute"
  )
  on_r <- out_red[out_red$item_cbs_code == 2602L, ]
  testthat::expect_equal(
    on_r$value[on_r$element == "food"],
    200,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    on_r$value[on_r$element == "feed"],
    50 + 50 / 3,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    on_r$value[on_r$element == "export"],
    100 + 100 / 3,
    tolerance = 1e-12
  )
  # Mass conservation invariant: new_ds + new_export == old_ds + old_export (400)
  testthat::expect_equal(
    on_r$value[on_r$element == "domestic_supply"] +
      on_r$value[on_r$element == "export"],
    400,
    tolerance = 1e-12
  )
  veg_r <- out_red[out_red$item_cbs_code == 2605L, ]
  testthat::expect_equal(
    veg_r$value[veg_r$element == "other_uses"],
    40,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    veg_r$value[veg_r$element == "domestic_supply"],
    40,
    tolerance = 1e-12
  )

  # Duplicate key in affected triggers rbindlist + .cbs_sum_exact_dt fallback
  # and matches single-row aggregated totals exactly.
  cbs_dup <- data.table::rbindlist(list(
    cbs_dt[1:6],
    data.table::data.table(
      year = 2015L,
      area = "Spain",
      polity_code = "ESP-1800-2025",
      item_cbs = "Onions",
      item_cbs_code = 2602L,
      element = "food",
      source = "FAOSTAT_FBS_New",
      value = 0
    )
  ))
  out_dup <- whep:::.cbs_redistribute_notprocessed(
    cbs_dup,
    empty_proc,
    unmatched_processing = "other_uses"
  )
  testthat::expect_equal(
    out_dup$value[out_dup$element == "domestic_supply"],
    300,
    tolerance = 1e-12
  )

  # Invalid choice aborts
  testthat::expect_error(
    whep:::.cbs_redistribute_notprocessed(
      cbs_dt,
      empty_proc,
      unmatched_processing = "drop"
    ),
    class = "rlang_error"
  )
})

# -- Second processing round & export-share overflow ---------------------------

testthat::test_that(".cbs_world_trade_supply, .export_share_world, and .build_new_processed_balance", {
  cbs_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,       ~element,     ~value,
    2015L, "ESP-1800-2025", "Soyabean Oil",  "production", 100,
    2015L, "FRA-1919-2025", "Soyabean Oil",  "production", 100,
    2015L, "ESP-1800-2025", "Soyabean Oil",  "import",     50,
    2015L, "ESP-1800-2025", "Soyabean Oil",  "export",     50,
    2015L, "ESP-1800-2025", "Soyabean Oil",  "food",       180
  ))

  wts <- whep:::.cbs_world_trade_supply(cbs_r)
  testthat::expect_identical(whep::whep_data_access(wts), "restricted")
  testthat::expect_false("food" %in% wts$element)
  testthat::expect_equal(wts$value[wts$element == "production"], 200)

  # .export_share_world dispatches all 3 bases and aborts if processed missing
  pr_no_p <- list(cbs_glob = wts)
  testthat::expect_error(
    whep:::.export_share_world(cbs_r, pr_no_p, "processed"),
    "cbs_glob_processed"
  )
  pr_ok <- list(cbs_glob = wts, cbs_glob_processed = wts)
  testthat::expect_equal(
    whep:::.export_share_world(cbs_r, pr_ok, "processed"),
    wts
  )
  testthat::expect_equal(
    whep:::.export_share_world(cbs_r, pr_ok, "snapshot"),
    wts
  )
  testthat::expect_equal(
    whep:::.export_share_world(cbs_r, pr_ok, "current"),
    wts
  )

  # Empty processed_agg_raw2 returns 0-row typed tibble carrying access
  empty_agg <- whep:::.mark_restricted_derived(tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    value_final = numeric()
  ))
  bal_empty <- whep:::.build_new_processed_balance(empty_agg, wts)
  testthat::expect_identical(nrow(bal_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(bal_empty), "restricted")
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "item_cbs",
      "element",
      "value",
      "item_cbs_code"
    ) %in%
      names(bal_empty)
  ))

  # No destiny rows in cbs_glob -> emits domestic_supply/production/export only
  # and conserves production - export == domestic_supply.
  proc_one <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,      ~value_final,
    2015L, "ESP-1800-2025", "Soyabean Oil", 100
  )
  # World export_share = 50 / (200 + 50) = 0.2 -> export = 20, DS = 80
  bal_nodest <- whep:::.build_new_processed_balance(proc_one, wts)
  testthat::expect_setequal(
    bal_nodest$element,
    c("domestic_supply", "production", "export")
  )
  testthat::expect_equal(bal_nodest$value[bal_nodest$element == "export"], 20)
  testthat::expect_equal(
    bal_nodest$value[bal_nodest$element == "domestic_supply"],
    80
  )

  # With destinies in cbs_glob + duplicate export rows in export_glob fallback
  cbs_glob_dest <- dplyr::bind_rows(
    wts,
    tibble::tribble(
      ~year, ~item_cbs,      ~element, ~value,
      2015L, "Soyabean Oil", "food",   60,
      2015L, "Soyabean Oil", "feed",   20
    )
  )
  bal_dest <- whep:::.build_new_processed_balance(proc_one, cbs_glob_dest)
  # Conservation: production - export == domestic_supply == food + feed
  v_of <- function(el) bal_dest$value[bal_dest$element == el]
  testthat::expect_equal(
    v_of("production") - v_of("export"),
    v_of("domestic_supply")
  )
  testthat::expect_equal(v_of("food") + v_of("feed"), v_of("domestic_supply"))
  testthat::expect_equal(v_of("food"), 60)
  testthat::expect_equal(v_of("feed"), 20)

  # Unapplied overflow (item in export_glob with share > 1, NOT in proc_one)
  exp_over <- dplyr::bind_rows(
    wts,
    tibble::tribble(
      ~year, ~item_cbs,       ~element, ~value,
      2015L, "Soyabean Cake", "import", 10,
      2015L, "Soyabean Cake", "export", 50
    )
  )
  w_cnd <- testthat::expect_warning(
    bal_drop <- whep:::.build_new_processed_balance(
      proc_one,
      cbs_glob_dest,
      export_share_overflow = "drop",
      export_glob = exp_over
    ),
    class = "whep_export_share_overflow"
  )
  testthat::expect_match(conditionMessage(w_cnd), "0 of 1", fixed = TRUE)
  # Compliant Soyabean Oil is untouched by "drop"
  testthat::expect_equal(bal_drop$value[bal_drop$element == "export"], 20)

  # "abort" stops loudly with class whep_export_share_overflow
  testthat::expect_error(
    whep:::.build_new_processed_balance(
      proc_one,
      cbs_glob_dest,
      export_share_overflow = "abort",
      export_glob = exp_over
    ),
    class = "whep_export_share_overflow"
  )
})

testthat::test_that(".cbs_second_processed_round clamps scaling, skips round-1, and carries access", {
  # Build a minimal round-2 scenario where ESP Soyabeans (processing = 1000)
  # produces Soyabean Oil (not in round-1 processed_agg -> round-2 creates it)
  # and Soyabean Cake (already in round-1 processed_agg -> skipped).
  cbs_dt <- data.table::data.table(
    year = rep(2015L, 5L),
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "FRA-1919-2025",
      "FRA-1919-2025"
    ),
    item_cbs = c(
      "Soyabeans",
      "Soyabean Oil",
      "Soyabean Oil",
      "Soyabean Oil",
      "Soyabean Oil"
    ),
    item_cbs_code = c(2555L, 2571L, 2571L, 2571L, 2571L),
    element = c("processing", "food", "production", "export", "food"),
    source = rep("FAOSTAT_FBS_New", 5L),
    value = c(1000, 10, 200, 40, 160)
  )
  cbs_r <- whep:::.mark_restricted_derived(data.table::copy(cbs_dt))
  snap_dt <- serialize(cbs_dt, NULL)

  cb_glo <- tibble::tribble(
    ~year, ~ProcessedItem, ~item_cbs,       ~Product_fraction, ~Value_fraction,
    2015L, "Soyabeans",    "Soyabean Oil",  0.20,              0.50,
    2015L, "Soyabeans",    "Soyabean Cake", 0.70,              0.50
  )
  cbs_glob <- tibble::tribble(
    ~year, ~item_cbs,       ~element,     ~value,
    2015L, "Soyabean Oil",  "production", 200,
    2015L, "Soyabean Oil",  "export",     40,
    2015L, "Soyabean Oil",  "food",       160,
    2015L, "Soyabean Cake", "feed",       500
  )
  # Duplicate rows for Soyabean Cake in round-1 processed_agg also test the
  # duplicate processed_agg merge fallback!
  proc_res <- list(
    cb_processing_glo = cb_glo,
    cbs_glob = cbs_glob,
    no_data_products = character(),
    processed_agg = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs,       ~value,
      2015L, "ESP-1800-2025", "Soyabean Cake", 700,
      2015L, "ESP-1800-2025", "Soyabean Cake", 700
    )
  )

  # Mock .proc_correct_processed to test non-Original scaling clamp > 5 -> 5
  testthat::local_mocked_bindings(
    .proc_correct_processed = function(processed_df, cbs, no_data_products) {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs,       ~element,     ~value_proc, ~scaling_raw, ~source_scaling_raw,
        2015L, "ESP-1800-2025", "Soyabean Oil",  "production", 100,         12,           "Interpolated",
        2015L, "ESP-1800-2025", "Soyabean Cake", "production", 700,         1,            "Original"
      )
    }
  )

  out <- whep:::.cbs_second_processed_round(
    cbs_r,
    proc_res,
    export_share_basis = "current"
  )
  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  testthat::expect_identical(serialize(cbs_dt, NULL), snap_dt)

  # Soyabean Cake was already in round-1 -> skipped (no Cake row added)
  testthat::expect_false("Soyabean Cake" %in% out$item_cbs)
  # Soyabean Oil scaling clamped to 5 -> value_final = 100 * 5 = 500
  # World export share from current = 40 / 200 = 0.2 -> export = 100, DS = 400
  esp_oil <- dplyr::filter(
    out,
    .data$polity_code == "ESP-1800-2025",
    .data$item_cbs == "Soyabean Oil"
  )
  testthat::expect_equal(esp_oil$value[esp_oil$element == "production"], 500)
  testthat::expect_equal(esp_oil$value[esp_oil$element == "export"], 100)
  testthat::expect_equal(
    esp_oil$value[esp_oil$element == "domestic_supply"],
    400
  )
  # Existing food row (10) incremented by 400 -> 410 and kept original source!
  testthat::expect_equal(esp_oil$value[esp_oil$element == "food"], 410)
  testthat::expect_identical(
    esp_oil$source[esp_oil$element == "food"],
    "FAOSTAT_FBS_New"
  )
  # Newly added rows stamped "Processed_round2"
  testthat::expect_identical(
    esp_oil$source[esp_oil$element == "production"],
    "Processed_round2"
  )

  # Empty second-round result (all keys already in round-1) keeps DT immutable
  proc_all <- proc_res
  proc_all$processed_agg <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,       ~value,
    2015L, "ESP-1800-2025", "Soyabean Oil",  100,
    2015L, "ESP-1800-2025", "Soyabean Cake", 700
  )
  out_noop <- whep:::.cbs_second_processed_round(cbs_r, proc_all)
  testthat::expect_identical(whep::whep_data_access(out_noop), "restricted")
  testthat::expect_identical(nrow(out_noop), nrow(cbs_r))

  # Scaling branches: < 0.2 clamps up to 0.2, NA defaults to 1, Original 8 stays 8
  testthat::local_mocked_bindings(
    .proc_correct_processed = function(processed_df, cbs, no_data_products) {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs,       ~element,     ~value_proc, ~scaling_raw, ~source_scaling_raw,
        2015L, "ESP-1800-2025", "Soyabean Oil",  "production", 100,         0.05,         "Interpolated",
        2015L, "FRA-1919-2025", "Soyabean Oil",  "production", 100,         NA_real_,     NA_character_,
        2015L, "DEU-1990-2025", "Soyabean Oil",  "production", 100,         8,            "Original"
      )
    }
  )
  proc_empty_r1 <- proc_res
  proc_empty_r1$processed_agg <- proc_res$processed_agg[0L, ]
  out_sc <- whep:::.cbs_second_processed_round(
    cbs_dt,
    proc_empty_r1,
    export_share_basis = "snapshot"
  )
  prod_sc <- dplyr::filter(
    out_sc,
    .data$item_cbs == "Soyabean Oil",
    .data$element == "production"
  )
  # ESP: 100 * 0.2 = 20; FRA: existing 200 + 100 * 1 = 300; DEU: 100 * 8 = 800
  testthat::expect_equal(
    prod_sc$value[match(
      c("ESP-1800-2025", "FRA-1919-2025", "DEU-1990-2025"),
      prod_sc$polity_code
    )],
    c(20, 300, 800)
  )

  # Invalid export_share_basis and export_share_overflow abort
  testthat::expect_error(
    whep:::.cbs_second_processed_round(
      cbs_dt,
      proc_res,
      export_share_basis = "bogus"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.cbs_second_processed_round(
      cbs_dt,
      proc_res,
      export_share_overflow = "clamp"
    ),
    class = "rlang_error"
  )
})

# -- Reclassification internals & aggregation parity ---------------------------

testthat::test_that(".reclass_agg_proc_coefs matches dplyr::summarise across group sizes 0/1/2/3+", {
  # Empty input
  empty_dt <- data.table::data.table(
    year = integer(),
    polity_code = character(),
    processed_item = character(),
    item_cbs_code = integer(),
    element = character(),
    value = numeric(),
    value_proc_raw = numeric(),
    value_proc = numeric()
  )
  empty_out <- whep:::.reclass_agg_proc_coefs(empty_dt)
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_true(all(
    c("value", "value_proc_raw", "value_proc") %in% names(empty_out)
  ))

  # All-unique fast path (ng == n)
  uniq_dt <- data.table::data.table(
    year = c(2015L, 2016L),
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    processed_item = c("Groundnuts", "Groundnuts"),
    item_cbs_code = c(2552L, 2552L),
    element = c("production", "production"),
    value = c(100, 200),
    value_proc_raw = c(30, 60),
    value_proc = c(15, 30)
  )
  uniq_out <- whep:::.reclass_agg_proc_coefs(uniq_dt)
  testthat::expect_equal(uniq_out$value, c(100, 200))
  testthat::expect_equal(uniq_out$value_proc, c(15, 30))

  # Mixed sizes 1, 2, and 3+
  mix_dt <- data.table::data.table(
    year = rep(2015L, 6L),
    polity_code = c(
      "DEU-1990-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "FRA-1919-2025",
      "FRA-1919-2025"
    ),
    processed_item = rep("Soyabeans", 6L),
    item_cbs_code = rep(2555L, 6L),
    element = rep("production", 6L),
    value = c(50, 100, 100, 200, 200, 200),
    value_proc_raw = c(10, 18, 79, 36, 158, 10),
    value_proc = c(9, 10, 40, 20, 80, 5)
  )
  got <- whep:::.reclass_agg_proc_coefs(mix_dt)
  want <- tibble::as_tibble(mix_dt) |>
    dplyr::summarise(
      value = base::mean(.data$value),
      value_proc_raw = base::sum(.data$value_proc_raw),
      value_proc = base::sum(.data$value_proc),
      .by = c(
        "year",
        "polity_code",
        "processed_item",
        "item_cbs_code",
        "element"
      )
    )
  testthat::expect_identical(whep:::.cbs_dt_to_tibble(got), want)
})

testthat::test_that(".reclass_compute_deltas, .reclass_apply_deltas, and dense src cover edge cases", {
  # Exact 30% threshold boundary:
  # - ESP: output/raw = 0.30 -> val_sc = 1.0 -> 0 reclassified (dropped)
  # - FRA: output/raw = 0.15 -> val_sc = 0.5 -> 50% reclassified (250)
  # - DEU: output/raw = 0.00 -> val_sc = 0.0 -> 100% reclassified (100)
  cb_glo <- tibble::tribble(
    ~year, ~ProcessedItem, ~item_cbs,       ~Product_fraction, ~Value_fraction,
    2015L, "Groundnuts",   "Groundnut Oil", 0.50,              1.0
  )
  cbs <- data.table::data.table(
    year = rep(2015L, 6L),
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "FRA-1919-2025",
      "DEU-1990-2025",
      "DEU-1990-2025"
    ),
    item_cbs = rep(c("Groundnuts", "Groundnut Oil"), 3L),
    item_cbs_code = rep(c(2552L, 2572L), 3L),
    element = rep(c("processing", "production"), 3L),
    source = rep("FBS", 6L),
    value = c(400, 60, 500, 37.5, 100, 0)
  )
  proc_base <- whep:::.processed_raw(cbs[element == "processing"], cb_glo)
  deltas <- whep:::.reclass_compute_deltas(proc_base, cbs)

  testthat::expect_false("ESP-1800-2025" %in% deltas$polity_code)
  testthat::expect_equal(
    deltas$reclassified_value[deltas$polity_code == "FRA-1919-2025"],
    250,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    deltas$reclassified_value[deltas$polity_code == "DEU-1990-2025"],
    100,
    tolerance = 1e-12
  )

  # 100% reclassification on DEU drops its zeroed processing row and moves 100 to other_uses
  applied <- whep:::.reclass_apply_deltas(cbs, deltas, c("area", "area_code"))
  deu_gn <- applied[
    applied$polity_code == "DEU-1990-2025" & applied$item_cbs_code == 2552L
  ]
  testthat::expect_identical(deu_gn$element, "other_uses")
  testthat::expect_equal(deu_gn$value, 100)

  # Direct .reclass_apply_deltas when `processing` row is absent (missing_proc branch)
  # plus NA element and blank area rows filtered out
  cbs_miss_p <- data.table::data.table(
    year = c(2015L, 2015L, 2015L),
    polity_code = c("FRA-1919-2025", "FRA-1919-2025", "ESP-1800-2025"),
    area = c("France", "France", ""),
    item_cbs = c("Groundnuts", "Groundnuts", "Groundnuts"),
    item_cbs_code = c(2552L, 2552L, 2552L),
    element = c("other_uses", NA_character_, "food"),
    value = c(10, 5, 20)
  )
  d_one <- data.table::data.table(
    year = 2015L,
    polity_code = "FRA-1919-2025",
    item_cbs_code = 2552L,
    reclassified_value = 40
  )
  app_mp <- whep:::.reclass_apply_deltas(
    cbs_miss_p,
    d_one,
    c("area", "area_code")
  )
  testthat::expect_false("ESP-1800-2025" %in% app_mp$polity_code)
  testthat::expect_equal(app_mp$value[app_mp$element == "other_uses"], 50)
  testthat::expect_equal(app_mp$value[app_mp$element == "processing"], -40)

  # .reclass_match_keys non-overlapping item_cbs_code fast exit + NA key fallback
  no_ov <- whep:::.reclass_match_keys(
    cbs[item_cbs_code == 2572L],
    d_one
  )
  testthat::expect_identical(no_ov, integer(3L))
  d_na <- data.table::copy(d_one)
  d_na$polity_code <- NA_character_
  na_hit <- whep:::.reclass_match_keys(cbs, d_na)
  testthat::expect_identical(na_hit, integer(nrow(cbs)))

  # .reclass_dense_src_idx: duplicate keys in src_in (first wins) + factor element
  out_s <- data.table::data.table(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(2552L, 2552L),
    element = factor(c("processing", "other_uses"))
  )
  src_s <- data.table::data.table(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2552L, 2552L),
    element = factor(c("processing", "processing")),
    source = c("FIRST_WIN", "SECOND_LOSE")
  )
  idx <- whep:::.reclass_dense_src_idx(out_s, src_s)
  testthat::expect_identical(idx, c(1L, NA_integer_))

  # .reclass_attach_source empty src_in fills NA source/fao_flag cleanly
  src_empty <- data.table::data.table(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    source = character(),
    fao_flag = character()
  )
  att_e <- whep:::.reclass_attach_source(
    data.table::copy(out_s),
    cbs,
    src_empty
  )
  testthat::expect_true(all(is.na(att_e$source)))
  testthat::expect_true(all(is.na(att_e$fao_flag)))

  # Legacy area_code-only .cbs_reclassify_processing drops temp polity_code & carries access
  cbs_leg <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~area_code, ~item_cbs,       ~item_cbs_code, ~element,     ~source, ~value,
    2015L, 68L,        "Groundnuts",    2552L,          "processing", "FBS",   500,
    2015L, 68L,        "Groundnut Oil", 2572L,          "production", "FBS",   37.5
  ))
  res_leg <- whep:::.cbs_reclassify_processing(cbs_leg, cb_glo)
  testthat::expect_true("area_code" %in% names(res_leg))
  testthat::expect_false("polity_code" %in% names(res_leg))
  testthat::expect_identical(whep::whep_data_access(res_leg), "restricted")

  # all_kept == TRUE with copy_on_full = TRUE preserves caller DT immutability
  cbs_full <- data.table::data.table(
    year = c(2015L, 2015L),
    polity_code = c("FRA-1919-2025", "FRA-1919-2025"),
    item_cbs = c("Groundnuts", "Groundnut Oil"),
    item_cbs_code = c(2552L, 2572L),
    element = c("processing", "production"),
    source = c("FBS", "FBS"),
    value = c(500, 37.5)
  )
  snap_full <- serialize(cbs_full, NULL)
  res_full <- whep:::.cbs_reclassify_processing(cbs_full, cb_glo)
  testthat::expect_identical(serialize(cbs_full, NULL), snap_full)
  testthat::expect_equal(
    res_full$value[res_full$element == "other_uses"],
    250,
    tolerance = 1e-12
  )
})

# -- Exact summation & polity boundary helpers ---------------------------------

testthat::test_that(".cbs_sum_exact_dt, .proc_carry_geo, .proc_restore_polity_col, .proc_swap_polity_slot", {
  # Tibble input + all-unique keys (ng == n) with all_na_as_na FALSE vs TRUE
  tbl_u <- tibble::tibble(
    k1 = c("a", "b"),
    k2 = c(1L, 2L),
    v = c(10, NA_real_)
  )
  u0 <- whep:::.cbs_sum_exact_dt(tbl_u, c("k1", "k2"), val_col = "v")
  u_na <- whep:::.cbs_sum_exact_dt(
    tbl_u,
    c("k1", "k2"),
    val_col = "v",
    all_na_as_na = TRUE
  )
  testthat::expect_equal(u0$v, c(10, 0))
  testthat::expect_equal(u_na$v[1L], 10)
  testthat::expect_true(is.na(u_na$v[2L]))

  # All-NA multi-row input (length(ok_idx) == 0L)
  tbl_all_na <- tibble::tibble(
    k1 = c("a", "a", "b"),
    v = c(NA_real_, NA_real_, NA_real_)
  )
  na0 <- whep:::.cbs_sum_exact_dt(tbl_all_na, "k1", val_col = "v")
  na1 <- whep:::.cbs_sum_exact_dt(
    tbl_all_na,
    "k1",
    val_col = "v",
    all_na_as_na = TRUE
  )
  testthat::expect_equal(na0$v, c(0, 0))
  testthat::expect_true(all(is.na(na1$v)))

  # .proc_carry_geo handles integer/double year mismatch and DT immutability
  src_geo <- tibble::tibble(
    year = c(2015, 2015),
    polity_code = c("ESP-1800-2025", NA_character_),
    area = c("Spain", "Missing"),
    area_code = c(203L, 999L)
  )
  out_dt <- data.table::data.table(year = 2015L, polity_code = "ESP-1800-2025")
  snap_o <- serialize(out_dt, NULL)
  carried_dt <- whep:::.proc_carry_geo(out_dt, src_geo)
  testthat::expect_identical(serialize(out_dt, NULL), snap_o)
  testthat::expect_identical(carried_dt$area, "Spain")
  testthat::expect_identical(carried_dt$area_code, 203L)

  out_tbl <- tibble::tibble(year = 2015, polity_code = "ESP-1800-2025")
  carried_tbl <- whep:::.proc_carry_geo(out_tbl, src_geo)
  testthat::expect_identical(carried_tbl$area, "Spain")

  # .proc_restore_polity_col keeps DT immutable when dropping temp polity_code
  orig_leg <- tibble::tibble(area_code = 203L)
  dt_with_p <- data.table::data.table(
    area_code = 203L,
    polity_code = "ESP-1800-2025"
  )
  snap_p <- serialize(dt_with_p, NULL)
  rest_dt <- whep:::.proc_restore_polity_col(dt_with_p, orig_leg)
  testthat::expect_identical(serialize(dt_with_p, NULL), snap_p)
  testthat::expect_false("polity_code" %in% names(rest_dt))
  testthat::expect_true("polity_code" %in% names(dt_with_p))

  # .proc_swap_polity_slot handles empty and non-empty frames without `area`
  sw_empty <- whep:::.proc_swap_polity_slot(tibble::tibble(
    polity_code = character()
  ))
  testthat::expect_identical(nrow(sw_empty), 0L)
  testthat::expect_true(all(c("area", "area_code") %in% names(sw_empty)))

  sw_non <- whep:::.proc_swap_polity_slot(tibble::tibble(
    polity_code = "ESP-1800-2025"
  ))
  testthat::expect_identical(sw_non$area_code, "ESP-1800-2025")
  testthat::expect_true(is.na(sw_non$area))
})

testthat::test_that(".build_new_processed_balance and .cbs_second_processed_round guard 0/0 dest_share and NA/NaN fast-path additions", {
  proc_agg <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Soyabean Cake",
    value_final = 10
  )
  cbs_glob_zero <- tibble::tibble(
    year = rep(2010L, 4L),
    item_cbs = rep("Soyabean Cake", 4L),
    element = c("production", "export", "food", "feed"),
    value = c(100, 10, 0, 0)
  )
  bal <- whep:::.build_new_processed_balance(proc_agg, cbs_glob_zero)
  testthat::expect_false(any(is.nan(bal$value)))
  testthat::expect_true(all(is.finite(bal$value)))
  testthat::expect_setequal(
    bal$element,
    c("production", "export", "domestic_supply")
  )
  testthat::expect_equal(bal$value[bal$element == "production"], 10)
  testthat::expect_equal(bal$value[bal$element == "export"], 1)
  testthat::expect_equal(bal$value[bal$element == "domestic_supply"], 9)

  # End-to-end round-2 with zero global destinies preserves existing live rows.
  cbs_cur <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,       ~item_cbs_code, ~element,     ~value, ~source,
    2010L, "ESP-1800-2025", "Soyabeans",     2555L,          "processing", 100,    "FAOSTAT_FBS_New",
    2010L, "ESP-1800-2025", "Soyabean Cake", 2590L,          "food",       25,     "FAOSTAT_FBS_New",
    2010L, "ESP-1800-2025", "Soyabean Cake", 2590L,          "feed",       10,     "FAOSTAT_FBS_New"
  )
  proc_res <- list(
    cb_processing_glo = tibble::tibble(
      ProcessedItem = "Soyabeans",
      item_cbs = "Soyabean Cake",
      year = 2010L,
      Product_fraction = 0.8,
      Required = 1
    ),
    cbs_glob = cbs_glob_zero,
    no_data_products = "Soyabean Cake",
    processed_agg = tibble::tibble(
      year = integer(0),
      polity_code = character(0),
      item_cbs = character(0),
      value = numeric(0)
    )
  )
  out_r2 <- whep:::.cbs_second_processed_round(cbs_cur, proc_res)
  cake_dest <- out_r2[
    out_r2$item_cbs == "Soyabean Cake" & out_r2$element %in% c("food", "feed"),
  ]
  testthat::expect_false(any(is.nan(cake_dest$value)))
  testthat::expect_equal(
    cake_dest$value[match(c("food", "feed"), cake_dest$element)],
    c(25, 10)
  )

  # Direct fast-path parity with slow-path coalesce(value_new, 0): an NA or NaN
  # addition in processed_new_bal must not overwrite live CBS values.
  testthat::local_mocked_bindings(
    .build_new_processed_balance = function(...) {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs,       ~item_cbs_code, ~element, ~value,
        2010L, "ESP-1800-2025", "Soyabean Cake", 2590L,          "food",   NA_real_,
        2010L, "ESP-1800-2025", "Soyabean Cake", 2590L,          "feed",   NaN
      )
    }
  )
  out_fast <- whep:::.cbs_second_processed_round(cbs_cur, proc_res)
  fast_dest <- out_fast[
    out_fast$item_cbs == "Soyabean Cake" &
      out_fast$element %in% c("food", "feed"),
  ]
  testthat::expect_equal(
    fast_dest$value[match(c("food", "feed"), fast_dest$element)],
    c(25, 10)
  )
})
