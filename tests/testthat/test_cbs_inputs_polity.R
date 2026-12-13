# Native (polity_code, year) tests and legacy parity for R/cbs_inputs.R and
# R/cbs_processing.R (Polities Policy 11, whep#1674).

.pol_primary_fixture <- function(mode = c("area_code", "polity_code")) {
  mode <- rlang::arg_match(mode)
  base <- tibble::tribble(
    ~year, ~area_code, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value, ~fao_flag,
    2019L, 203L,       "ESP-1800-2025", "15",            2511L,          "tonnes", 3000,   "A",
    2019L, 203L,       "ESP-1800-2025", "16",            2511L,          "tonnes", 2000,   "A",
    2019L, 203L,       "ESP-1800-2025", "15",            2511L,          "ha",     1000,   "A",
    2019L, 203L,       "ESP-1800-2025", "636",           2000L,          "tonnes", 500,    "E",
    2019L, 68L,        "FRA-1919-2025", "15",            2511L,          "tonnes", 4000,   "A",
    2019L, 68L,        "FRA-1919-2025", "16",            2511L,          "tonnes", 1000,   "E",
    2019L, 68L,        "FRA-1919-2025", "15",            2511L,          "ha",     800,    "A"
  )
  if (identical(mode, "polity_code")) {
    dplyr::select(base, -"area_code")
  } else {
    dplyr::select(base, -"polity_code")
  }
}

.pol_residue_fixture <- function(mode = c("area_code", "polity_code")) {
  mode <- rlang::arg_match(mode)
  base <- tibble::tribble(
    ~year, ~area_code, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm, ~method_residue,
    1961L, 203L,       "ESP-1800-2025", 2511L,               2105L,                  1000,   900,       "ipcc",
    1961L, 231L,       "USA-1959-2025", 2511L,               2105L,                  2000,   1800,      "pin",
    1961L, 100L,       "IND-1949-2025", 2570L,               2106L,                  500,    400,       "pin"
  )
  if (identical(mode, "polity_code")) {
    dplyr::select(base, -"area_code")
  } else {
    dplyr::select(base, -"polity_code")
  }
}

.pol_backcast_primary <- function(mode = c("area_code", "polity_code")) {
  mode <- rlang::arg_match(mode)
  base <- tibble::tribble(
    ~year, ~area_code, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value,
    1959L, 203L,       "ESP-1800-2025", 15L,             2511L,          "tonnes", 50,
    1960L, 203L,       "ESP-1800-2025", 15L,             2511L,          "tonnes", 80,
    1961L, 203L,       "ESP-1800-2025", 15L,             2511L,          "tonnes", 100,
    1959L, 203L,       "ESP-1800-2025", 15L,             2511L,          "ha",     40,
    1960L, 203L,       "ESP-1800-2025", 15L,             2511L,          "ha",     50,
    1961L, 203L,       "ESP-1800-2025", 15L,             2511L,          "ha",     50,
    1959L, 231L,       "USA-1959-2025", 15L,             2511L,          "tonnes", 120,
    1960L, 231L,       "USA-1959-2025", 15L,             2511L,          "tonnes", 160,
    1961L, 231L,       "USA-1959-2025", 15L,             2511L,          "tonnes", 200,
    1959L, 231L,       "USA-1959-2025", 15L,             2511L,          "ha",     60,
    1960L, 231L,       "USA-1959-2025", 15L,             2511L,          "ha",     80,
    1961L, 231L,       "USA-1959-2025", 15L,             2511L,          "ha",     100
  )
  if (identical(mode, "polity_code")) {
    dplyr::select(base, -"area_code")
  } else {
    dplyr::select(base, -"polity_code")
  }
}

.pol_proc_cbs_fixture <- function(mode = c("area_code", "polity_code")) {
  mode <- rlang::arg_match(mode)
  base <- tibble::tribble(
    ~year, ~area,    ~area_code, ~polity_code,    ~item_cbs_code, ~element,     ~value, ~source,
    2000L, "Spain",  203L,       "ESP-1800-2025", 2511L,          "processing", 1000,   "FAOSTAT_FBS_Old",
    2000L, "Spain",  203L,       "ESP-1800-2025", 2659L,          "production", 200,    "FAOSTAT_FBS_Old",
    2000L, "France", 68L,        "FRA-1919-2025", 2511L,          "processing", 400,    "FAOSTAT_FBS_Old",
    2000L, "France", 68L,        "FRA-1919-2025", 2659L,          "production", 50,     "FAOSTAT_FBS_Old"
  )
  if (identical(mode, "polity_code")) {
    dplyr::select(base, -"area", -"area_code")
  } else {
    dplyr::select(base, -"polity_code")
  }
}

.pol_proc_pipeline_cbs <- function(mode = c("area_code", "polity_code")) {
  mode <- rlang::arg_match(mode)
  base <- tibble::tribble(
    ~year, ~area,    ~area_code, ~polity_code,    ~item_cbs,         ~item_cbs_code, ~element,          ~value, ~source,
    2010L, "Spain",  203L,       "ESP-1800-2025", "Groundnuts",      2552L,          "processing",      1000,   "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Groundnuts",      2552L,          "production",      1200,   "FAOSTAT_prod",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Groundnuts",      2552L,          "food",            200,    "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Groundnuts",      2552L,          "domestic_supply", 1200,   "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Groundnut Oil",   2572L,          "production",      200,    "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Groundnut Oil",   2572L,          "food",            150,    "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Groundnut Oil",   2572L,          "export",          50,     "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Groundnut Oil",   2572L,          "domestic_supply", 150,    "FAOSTAT_FBS_New",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnuts",      2552L,          "processing",      400,    "FAOSTAT_FBS_New",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnuts",      2552L,          "production",      500,    "FAOSTAT_prod",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnuts",      2552L,          "food",            100,    "FAOSTAT_FBS_New",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnuts",      2552L,          "domestic_supply", 500,    "FAOSTAT_FBS_New",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnut Oil",   2572L,          "production",      20,     "FAOSTAT_FBS_New",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnut Oil",   2572L,          "food",            20,     "FAOSTAT_FBS_New",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnut Oil",   2572L,          "domestic_supply", 20,     "FAOSTAT_FBS_New",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnut Cake",  2591L,          "production",      5,      "FAOSTAT_FBS_New",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnut Cake",  2591L,          "feed",            5,      "FAOSTAT_FBS_New",
    2010L, "France", 68L,        "FRA-1919-2025", "Groundnut Cake",  2591L,          "domestic_supply", 5,      "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Coconut Oil",     2578L,          "processing",      200,    "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Coconut Oil",     2578L,          "food",            500,    "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Coconut Oil",     2578L,          "feed",            60,     "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Coconut Oil",     2578L,          "other_uses",      40,     "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Coconut Oil",     2578L,          "export",          200,    "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Coconut Oil",     2578L,          "production",      1000,   "FAOSTAT_FBS_New",
    2010L, "Spain",  203L,       "ESP-1800-2025", "Coconut Oil",     2578L,          "domestic_supply", 800,    "FAOSTAT_FBS_New"
  )
  if (identical(mode, "polity_code")) {
    dplyr::select(base, -"area", -"area_code")
  } else {
    dplyr::select(base, -"polity_code")
  }
}

# -- R/cbs_inputs.R polity-native parity --------------------------------------

testthat::test_that(".primary_to_cbs and .primary_to_cbs_area work on polity_code only", {
  leg_cbs <- whep:::.primary_to_cbs(.pol_primary_fixture("area_code")) |>
    tibble::as_tibble()
  pol_cbs <- whep:::.primary_to_cbs(.pol_primary_fixture("polity_code")) |>
    tibble::as_tibble()

  testthat::expect_false("area_code" %in% names(pol_cbs))
  testthat::expect_true("polity_code" %in% names(pol_cbs))
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(
        pol_cbs,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "value",
        "fao_flag"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    ),
    dplyr::arrange(
      dplyr::select(
        leg_cbs,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "value",
        "fao_flag"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    )
  )
  # Fodder item 2000 duplicates into feed; mixed flags on FRA wheat drop flag.
  testthat::expect_setequal(
    pol_cbs$element[pol_cbs$item_cbs_code == 2000L],
    c("production", "feed")
  )
  testthat::expect_identical(
    pol_cbs$fao_flag[
      pol_cbs$polity_code == "ESP-1800-2025" & pol_cbs$item_cbs_code == 2511L
    ],
    "A"
  )
  testthat::expect_true(is.na(
    pol_cbs$fao_flag[
      pol_cbs$polity_code == "FRA-1919-2025" & pol_cbs$item_cbs_code == 2511L
    ]
  ))

  leg_area <- whep:::.primary_to_cbs_area(.pol_primary_fixture("area_code")) |>
    tibble::as_tibble()
  pol_area <- whep:::.primary_to_cbs_area(.pol_primary_fixture(
    "polity_code"
  )) |>
    tibble::as_tibble()

  testthat::expect_false("area_code" %in% names(pol_area))
  testthat::expect_false("area" %in% names(pol_area))
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(
        pol_area,
        "year",
        "polity_code",
        "item_cbs_code",
        "area_ha"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code
    ),
    dplyr::arrange(
      dplyr::select(
        leg_area,
        "year",
        "polity_code",
        "item_cbs_code",
        "area_ha"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code
    )
  )
})

testthat::test_that(".residue_recovered_split and .read_crop_residues match on polity_code only", {
  leg_res <- .pol_residue_fixture("area_code")
  pol_res <- .pol_residue_fixture("polity_code")

  leg_split <- whep:::.residue_recovered_split(leg_res, warn = FALSE)
  pol_split <- whep:::.residue_recovered_split(pol_res, warn = FALSE)

  testthat::expect_false("area_code" %in% names(pol_split))
  testthat::expect_equal(pol_split$recovered, leg_split$recovered)
  testthat::expect_equal(pol_split$feed_dm_t, leg_split$feed_dm_t)
  testthat::expect_identical(
    pol_split$method_residue_destiny,
    leg_split$method_residue_destiny
  )

  # Unmapped FAOSTAT aggregate 351 is not a reporting polity: under Policy 11
  # it warns loudly and yields zero recovered residue rather than falling back
  # to a year-free area_code region join.
  agg351 <- tibble::tibble(
    year = 2020L,
    area_code = 351L,
    item_cbs_code_crop = 2511L,
    item_cbs_code_residue = 2105L,
    value = 1000
  )
  testthat::expect_warning(
    out351 <- whep:::.residue_recovered_split(agg351, warn = FALSE),
    class = "whep_unmatched_recovery"
  )
  testthat::expect_equal(out351$recovered, 0)

  leg_read <- whep:::.read_crop_residues(residues = leg_res) |>
    tibble::as_tibble()
  pol_read <- whep:::.read_crop_residues(residues = pol_res) |>
    tibble::as_tibble()

  testthat::expect_false("area_code" %in% names(pol_read))
  testthat::expect_true(all(
    c(
      "polity_code",
      "area",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry"
    ) %in%
      names(pol_read)
  ))
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(
        pol_read,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "value",
        "reporting_polity_name"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    ),
    dplyr::arrange(
      dplyr::select(
        leg_read,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "value",
        "reporting_polity_name"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    )
  )

  # Conservation invariant: production == feed + other_uses per (year, polity, item)
  wide <- tidyr::pivot_wider(
    dplyr::select(
      pol_read,
      "year",
      "polity_code",
      "item_cbs_code",
      "element",
      "value"
    ),
    names_from = "element",
    values_from = "value",
    values_fill = 0
  )
  testthat::expect_equal(wide$production, wide$feed + wide$other_uses)
})

testthat::test_that(".backcast_crop_residues and .cbs_residue_backcast match on polity_code only", {
  leg_res <- .pol_residue_fixture("area_code") |>
    dplyr::filter(.data$item_cbs_code_crop == 2511L)
  pol_res <- .pol_residue_fixture("polity_code") |>
    dplyr::filter(.data$item_cbs_code_crop == 2511L)
  leg_prim <- .pol_backcast_primary("area_code")
  pol_prim <- .pol_backcast_primary("polity_code")

  for (method in c("own_method", "production_ratio", "area_rate")) {
    leg_bc <- whep:::.backcast_crop_residues(
      leg_res,
      leg_prim,
      1959:1961,
      method = method
    )
    pol_bc <- whep:::.backcast_crop_residues(
      pol_res,
      pol_prim,
      1959:1961,
      method = method
    )

    testthat::expect_false("area_code" %in% names(pol_bc))
    testthat::expect_equal(
      dplyr::arrange(
        pol_bc,
        .data$year,
        .data$polity_code,
        .data$item_cbs_code_crop
      ),
      dplyr::arrange(
        dplyr::select(leg_bc, -"area_code"),
        .data$year,
        .data$polity_code,
        .data$item_cbs_code_crop
      )
    )
  }

  leg_cbs <- whep:::.cbs_residue_backcast(leg_res, leg_prim, 1959:1961)
  pol_cbs <- whep:::.cbs_residue_backcast(pol_res, pol_prim, 1959:1961)

  testthat::expect_false("area_code" %in% names(pol_cbs))
  testthat::expect_true("polity_code" %in% names(pol_cbs))
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(
        pol_cbs,
        "year",
        "area",
        "item_cbs_code",
        "element",
        "source",
        "value"
      ),
      .data$year,
      .data$area,
      .data$item_cbs_code,
      .data$element
    ),
    dplyr::arrange(
      dplyr::select(
        leg_cbs,
        "year",
        "area",
        "item_cbs_code",
        "element",
        "source",
        "value"
      ),
      .data$year,
      .data$area,
      .data$item_cbs_code,
      .data$element
    ),
    ignore_attr = "residue_feed_kgdm"
  )
  kgdm_pol <- attr(pol_cbs, "residue_feed_kgdm")
  kgdm_leg <- attr(leg_cbs, "residue_feed_kgdm")
  testthat::expect_true("polity_code" %in% names(kgdm_pol))
  testthat::expect_false("area_code" %in% names(kgdm_pol))
  testthat::expect_equal(
    sort(kgdm_pol$residue_kgdm_kgfm),
    sort(kgdm_leg$residue_kgdm_kgfm)
  )

  # Empty / post-anchor backcast returns pure polity_code schema with no area_code
  empty_pol <- whep:::.cbs_residue_backcast(pol_res, pol_prim, 1961:1962)
  testthat::expect_identical(nrow(empty_pol), 0L)
  testthat::expect_true("polity_code" %in% names(empty_pol))
  testthat::expect_false("area_code" %in% names(empty_pol))
})

testthat::test_that("Rest-of-World residue backcast works natively on ROW-1850-2025", {
  members <- whep:::.row_member_polities()[1:2]
  prim <- dplyr::bind_rows(
    tibble::tibble(
      year = 1959:1961,
      polity_code = members[[1]],
      item_prod_code = 15L,
      item_cbs_code = 2511L,
      unit = "tonnes",
      value = c(50, 80, 100)
    ),
    tibble::tibble(
      year = 1959:1961,
      polity_code = members[[2]],
      item_prod_code = 15L,
      item_cbs_code = 2511L,
      unit = "tonnes",
      value = c(150, 240, 300)
    )
  )
  res <- tibble::tibble(
    year = 1961L,
    polity_code = "ROW-1850-2025",
    item_cbs_code_crop = 2511L,
    item_cbs_code_residue = 2105L,
    value = 1000,
    value_dm = 900,
    method_residue = "pin"
  )

  out <- whep:::.backcast_crop_residues(
    res,
    prim,
    1959:1961,
    method = "production_ratio",
    aggregate_proxy = "member_sum"
  )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_equal(unique(out$polity_code), "ROW-1850-2025")
  testthat::expect_equal(out$value[out$year == 1959L], 500)
  testthat::expect_equal(out$value[out$year == 1960L], 800)
})

testthat::test_that(".read_land_areas_wide supports native polity_code with exact parity", {
  testthat::local_mocked_bindings(
    .read_land_areas = function(years = NULL) {
      tibble::tibble(
        year = rep(1950L, 4),
        iso3c = c("ESP", "ESP", "GNQ", "SYR"),
        area = c("Spain", "Spain", "Equatorial Guinea", "Syrian Arab Republic"),
        Land_Use = c("c3ann", "pastr", "c3ann", "c3ann"),
        Area_Mha = c(4, 6, 1, 2)
      )
    }
  )

  by_area <- whep:::.read_land_areas_wide(years = 1950L)
  by_pol <- whep:::.read_land_areas_wide(
    years = 1950L,
    geographic_key = "polity_code"
  )

  testthat::expect_false("polity_code" %in% names(by_area))
  testthat::expect_false("area_code" %in% names(by_pol))
  testthat::expect_true("ROW-1850-2025" %in% by_pol$polity_code)
  testthat::expect_equal(
    by_pol$agriland[by_pol$polity_code == "ROW-1850-2025"],
    by_area$agriland[by_area$area_code == 999L]
  )
  testthat::expect_equal(
    by_pol$agriland[by_pol$polity_code == "ESP-1800-2025"],
    by_area$agriland[by_area$area_code == 203L]
  )
})

# -- R/cbs_processing.R polity-native parity ----------------------------------

testthat::test_that("build_processing_coefs runs natively on polity_code with exact parity", {
  testthat::skip_if_not_installed("pointblank")

  leg <- whep::build_processing_coefs(
    .pol_proc_cbs_fixture("area_code"),
    start_year = 2000L,
    end_year = 2000L
  )
  pol <- whep::build_processing_coefs(
    .pol_proc_cbs_fixture("polity_code"),
    start_year = 2000L,
    end_year = 2000L
  )

  testthat::expect_false("area_code" %in% names(pol))
  testthat::expect_setequal(
    pol$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )
  testthat::expect_identical(pol$polity_code, pol$reporting_polity_code)
  testthat::expect_false(anyNA(pol$reporting_polity_name))

  num_cols <- c(
    "item_cbs_code_to_process",
    "value_to_process",
    "item_cbs_code_processed",
    "initial_conversion_factor",
    "initial_value_processed",
    "conversion_factor_scaling",
    "final_conversion_factor",
    "final_value_processed"
  )
  testthat::expect_equal(
    dplyr::arrange(pol, .data$reporting_polity_code)[, num_cols],
    dplyr::arrange(leg, .data$reporting_polity_code)[, num_cols]
  )

  pointblank::expect_col_vals_expr(
    pol,
    rlang::expr(dplyr::near(
      value_to_process * initial_conversion_factor,
      initial_value_processed,
      tol = 1e-8
    ))
  )
  pointblank::expect_col_vals_expr(
    pol,
    rlang::expr(dplyr::near(
      initial_value_processed * conversion_factor_scaling,
      final_value_processed,
      tol = 1e-8
    ))
  )
})

testthat::test_that("CBS processing pipeline steps match on polity_code-only inputs", {
  cbs_leg <- .pol_proc_pipeline_cbs("area_code")
  cbs_pol <- .pol_proc_pipeline_cbs("polity_code")

  # Step 4: calibrate processing
  proc_leg <- whep:::.cbs_calibrate_processing(cbs_leg)
  proc_pol <- whep:::.cbs_calibrate_processing(cbs_pol)
  testthat::expect_false("area_code" %in% names(proc_pol$processed_agg))
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(
        proc_pol$processed_agg,
        "year",
        "polity_code",
        "item_cbs",
        "element",
        "value"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs
    ),
    dplyr::arrange(
      dplyr::select(
        proc_leg$processed_agg,
        "year",
        "polity_code",
        "item_cbs",
        "element",
        "value"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs
    )
  )

  # Step 5: add processed products
  raw2_leg <- whep:::.cbs_add_processed(cbs_leg, proc_leg, 2010L)
  raw2_pol <- whep:::.cbs_add_processed(cbs_pol, proc_pol, 2010L)
  testthat::expect_false("area_code" %in% names(raw2_pol))
  testthat::expect_false("polity_code" %in% names(raw2_leg))
  raw2_leg_keyed <- whep:::.ensure_polity_key(raw2_leg)
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(
        raw2_pol,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "source",
        "value"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    ),
    dplyr::arrange(
      dplyr::select(
        raw2_leg_keyed,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "source",
        "value"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    )
  )

  # Step 6: redistribute non-processed across all 3 policies
  for (mode in c("other_uses", "processing", "redistribute")) {
    r3_leg <- whep:::.cbs_redistribute_notprocessed(
      raw2_leg,
      proc_leg$processd_raw,
      unmatched_processing = mode
    ) |>
      tibble::as_tibble() |>
      whep:::.ensure_polity_key()
    r3_pol <- whep:::.cbs_redistribute_notprocessed(
      raw2_pol,
      proc_pol$processd_raw,
      unmatched_processing = mode
    ) |>
      tibble::as_tibble()

    testthat::expect_false("area_code" %in% names(r3_pol))
    testthat::expect_equal(
      dplyr::arrange(
        dplyr::select(
          r3_pol,
          "year",
          "polity_code",
          "item_cbs_code",
          "element",
          "source",
          "value"
        ),
        .data$year,
        .data$polity_code,
        .data$item_cbs_code,
        .data$element
      ),
      dplyr::arrange(
        dplyr::select(
          r3_leg,
          "year",
          "polity_code",
          "item_cbs_code",
          "element",
          "source",
          "value"
        ),
        .data$year,
        .data$polity_code,
        .data$item_cbs_code,
        .data$element
      )
    )
  }

  # Step 9: second processed round on pure polity_code input
  r3_leg_def <- whep:::.cbs_redistribute_notprocessed(
    raw2_leg,
    proc_leg$processd_raw
  ) |>
    tibble::as_tibble()
  r3_pol_def <- whep:::.cbs_redistribute_notprocessed(
    raw2_pol,
    proc_pol$processd_raw
  ) |>
    tibble::as_tibble()
  extra_leg <- tibble::tibble(
    year = 2010L,
    area = "Argentina",
    area_code = 9L,
    item_cbs = "Groundnuts",
    item_cbs_code = 2552L,
    element = "processing",
    value = 300,
    source = "FAOSTAT_FBS_New"
  )
  extra_pol <- tibble::tibble(
    year = 2010L,
    polity_code = "ARG-1902-2025",
    item_cbs = "Groundnuts",
    item_cbs_code = 2552L,
    element = "processing",
    value = 300,
    source = "FAOSTAT_FBS_New"
  )
  r6_leg <- whep:::.cbs_second_processed_round(
    dplyr::bind_rows(r3_leg_def, extra_leg),
    proc_leg
  )
  r6_pol <- whep:::.cbs_second_processed_round(
    dplyr::bind_rows(r3_pol_def, extra_pol),
    proc_pol
  )
  testthat::expect_false("area_code" %in% names(r6_pol))
  testthat::expect_true(
    "ARG-1902-2025" %in% r6_pol$polity_code[r6_pol$source == "Processed_round2"]
  )
  r6_leg_keyed <- whep:::.ensure_polity_key(r6_leg)
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(
        r6_pol,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "source",
        "value"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    ),
    dplyr::arrange(
      dplyr::select(
        r6_leg_keyed,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "source",
        "value"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    )
  )

  # Step 10: reclassify processing (FRA low output on oil + cake triggers
  # reclassification, creating a new other_uses row for Groundnuts 2552)
  r6_leg_low <- dplyr::mutate(
    r6_leg,
    value = dplyr::if_else(
      .data$area_code == 68L &
        .data$item_cbs_code %in% c(2572L, 2591L) &
        .data$element == "production",
      1,
      .data$value
    )
  )
  r6_pol_low <- dplyr::mutate(
    r6_pol,
    value = dplyr::if_else(
      .data$polity_code == "FRA-1919-2025" &
        .data$item_cbs_code %in% c(2572L, 2591L) &
        .data$element == "production",
      1,
      .data$value
    )
  )
  r7_leg <- whep:::.cbs_reclassify_processing(
    r6_leg_low,
    proc_leg$cb_processing_glo
  ) |>
    whep:::.ensure_polity_key()
  r7_pol <- whep:::.cbs_reclassify_processing(
    r6_pol_low,
    proc_pol$cb_processing_glo
  )
  testthat::expect_false("area_code" %in% names(r7_pol))
  testthat::expect_true(any(
    r7_pol$polity_code == "FRA-1919-2025" &
      r7_pol$item_cbs_code == 2552L &
      r7_pol$element == "other_uses" &
      r7_pol$value > 0
  ))
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(
        r7_pol,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "source",
        "value"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    ),
    dplyr::arrange(
      dplyr::select(
        r7_leg,
        "year",
        "polity_code",
        "item_cbs_code",
        "element",
        "source",
        "value"
      ),
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    )
  )
})

testthat::test_that(".resolve_processed_production and .build_new_processed_balance run on polity_code only", {
  items <- tibble::tribble(
    ~item_cbs,      ~item_cbs_code, ~group,
    "Butter, Ghee", 2740L,          "Livestock products",
    "Soyabean Oil", 2571L,          "Crop products"
  )
  obs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2000L, "ESP-1800-2025", 2740L,          "production", 7000,
    2010L, "ESP-1800-2025", 2740L,          "production", 9000
  )
  proc_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2000L, "ESP-1800-2025", 2740L,          "production", 0,
    2010L, "ESP-1800-2025", 2740L,          "production", 8900
  )
  res <- whep:::.resolve_processed_production(obs_pol, proc_pol, items)
  testthat::expect_false("area_code" %in% names(res$observed))
  testthat::expect_identical(res$observed$year, 2000L)
  testthat::expect_equal(res$observed$value, 7000)
  testthat::expect_identical(res$processed$year, 2010L)
  testthat::expect_equal(res$processed$value, 8900)

  glob <- tibble::tribble(
    ~year, ~item_cbs, ~element,     ~value,
    1965L, "Wine",    "production", 100000,
    1965L, "Wine",    "import",      10000,
    1965L, "Wine",    "export",      20000,
    1965L, "Wine",    "food",        80000
  )
  bal_leg <- whep:::.build_new_processed_balance(
    tibble::tibble(
      year = 1965L,
      area = "France",
      area_code = 68L,
      item_cbs = "Wine",
      value_final = 5000
    ),
    glob
  )
  bal_pol <- whep:::.build_new_processed_balance(
    tibble::tibble(
      year = 1965L,
      polity_code = "FRA-1919-2025",
      item_cbs = "Wine",
      value_final = 5000
    ),
    glob
  )
  testthat::expect_false("area_code" %in% names(bal_pol))
  testthat::expect_true("polity_code" %in% names(bal_pol))
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(bal_pol, "year", "item_cbs_code", "element", "value"),
      .data$element
    ),
    dplyr::arrange(
      dplyr::select(bal_leg, "year", "item_cbs_code", "element", "value"),
      .data$element
    )
  )
})

testthat::test_that("polity boundary helpers abort cleanly when territorial keys are absent", {
  no_geo_primary <- tibble::tibble(
    year = 2019L,
    item_prod_code = "15",
    item_cbs_code = 2511L,
    unit = "tonnes",
    value = 100
  )
  testthat::expect_error(
    whep:::.primary_to_cbs(no_geo_primary),
    class = "whep_missing_polity_key"
  )

  no_geo_cbs <- tibble::tibble(
    year = 2000L,
    item_cbs_code = 2556L,
    element = "processing",
    value = 100
  )
  testthat::expect_error(
    whep::build_processing_coefs(
      no_geo_cbs,
      start_year = 2000L,
      end_year = 2000L
    ),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that(".cbs_reclassify_processing conserves mass and handles edge cases", {
  cb_glo <- tibble::tribble(
    ~year, ~ProcessedItem, ~item_cbs,        ~Product_fraction, ~Value_fraction,
    2015L, "Groundnuts",   "Groundnut Oil",  0.30,              0.60,
    2015L, "Groundnuts",   "Groundnut Cake", 0.50,              0.40
  )
  # ESP has low oil/cake output -> shortfall reclassification, NO existing other_uses
  # FRA has low oil/cake output -> shortfall reclassification, EXISTING other_uses
  # DEU has full oil/cake output -> value_scaling >= 1, untouched
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,        ~item_cbs_code, ~element,     ~value, ~source,           ~fao_flag,
    2015L, "ESP-1800-2025", "Groundnuts",     2552,           "processing", 1000,   "FAOSTAT_FBS_New", "A",
    2015L, "ESP-1800-2025", "Groundnut Oil",  2572,           "production", 30,     "Processed",       "E",
    2015L, "ESP-1800-2025", "Groundnut Cake", 2591,           "production", 50,     "Processed",       "E",
    2015L, "FRA-1919-2025", "Groundnuts",     2552,           "processing", 500,    "FAOSTAT_FBS_New", "A",
    2015L, "FRA-1919-2025", "Groundnuts",     2552,           "other_uses", 40,     "FAOSTAT_FBS_New", "I",
    2015L, "FRA-1919-2025", "Groundnut Oil",  2572,           "production", 15,     "Processed",       "E",
    2015L, "FRA-1919-2025", "Groundnut Cake", 2591,           "production", 25,     "Processed",       "E",
    2015L, "DEU-1990-2025", "Groundnuts",     2552,           "processing", 200,    "FAOSTAT_FBS_New", "A",
    2015L, "DEU-1990-2025", "Groundnut Oil",  2572,           "production", 60,     "Processed",       "E",
    2015L, "DEU-1990-2025", "Groundnut Cake", 2591,           "production", 100,    "Processed",       "E"
  )

  # Total processed output / raw = 0.10 -> value_scaling = 0.10 / 0.30 = 1/3
  # Reclassified fraction = 2/3 -> ESP moves 2000/3, FRA moves 1000/3, DEU moves 0.
  res <- whep:::.cbs_reclassify_processing(cbs, cb_glo)
  testthat::expect_s3_class(res, "tbl_df")

  # Mass conservation invariant: processing + other_uses is preserved per polity
  before_mass <- cbs |>
    dplyr::filter(.data$item_cbs_code == 2552) |>
    dplyr::summarise(total = sum(.data$value), .by = "polity_code") |>
    dplyr::arrange(.data$polity_code)
  after_mass <- res |>
    dplyr::filter(.data$item_cbs_code == 2552) |>
    dplyr::summarise(total = sum(.data$value), .by = "polity_code") |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(after_mass$total, before_mass$total, tolerance = 1e-12)

  # ESP gained a new other_uses row (2000/3) with NA provenance
  esp_oth <- dplyr::filter(
    res,
    .data$polity_code == "ESP-1800-2025",
    .data$item_cbs_code == 2552,
    .data$element == "other_uses"
  )
  testthat::expect_equal(nrow(esp_oth), 1L)
  testthat::expect_equal(esp_oth$value, 1000 * (2 / 3), tolerance = 1e-12)
  testthat::expect_true(is.na(esp_oth$source))

  # FRA incremented its existing other_uses row and kept original provenance
  fra_oth <- dplyr::filter(
    res,
    .data$polity_code == "FRA-1919-2025",
    .data$item_cbs_code == 2552,
    .data$element == "other_uses"
  )
  testthat::expect_equal(fra_oth$value, 40 + 500 * (2 / 3), tolerance = 1e-12)
  testthat::expect_equal(fra_oth$source, "FAOSTAT_FBS_New")
  testthat::expect_equal(fra_oth$fao_flag, "I")

  # DEU untouched (no other_uses created)
  deu_proc <- dplyr::filter(
    res,
    .data$polity_code == "DEU-1990-2025",
    .data$item_cbs_code == 2552
  )
  testthat::expect_equal(deu_proc$element, "processing")
  testthat::expect_equal(deu_proc$value, 200)

  # Empty input and no-processing input return clean schemas
  res_empty <- whep:::.cbs_reclassify_processing(cbs[0L, ], cb_glo)
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_true(all(
    c("year", "polity_code", "source", "fao_flag", "value") %in%
      names(res_empty)
  ))

  no_proc <- dplyr::filter(cbs, .data$element != "processing")
  res_np <- whep:::.cbs_reclassify_processing(no_proc, cb_glo)
  testthat::expect_equal(nrow(res_np), nrow(no_proc))

  # Invalid polity_code still aborts with Policy 11 error class
  bad_blank <- dplyr::mutate(cbs, polity_code = "  ")
  testthat::expect_error(
    whep:::.cbs_reclassify_processing(bad_blank, cb_glo),
    class = "whep_invalid_polity_key"
  )
  bad_num <- dplyr::mutate(cbs, polity_code = 203L)
  testthat::expect_error(
    whep:::.cbs_reclassify_processing(bad_num, cb_glo),
    class = "whep_invalid_polity_key"
  )

  # Explicit src_lookup with NA key exercises merge fallback cleanly
  src_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~source,      ~fao_flag,
    2015L, "DEU-1990-2025", 2552,           "processing", "CUSTOM_SRC", "Z",
    2015L, NA_character_,   2552,           "processing", "NA_SRC",     "A"
  )
  res_fb <- whep:::.cbs_reclassify_processing(cbs, cb_glo, src_lookup = src_na)
  testthat::expect_equal(
    res_fb$source[
      res_fb$polity_code == "DEU-1990-2025" & res_fb$item_cbs_code == 2552
    ],
    "CUSTOM_SRC"
  )
})

testthat::test_that(".residue_recovered_split handles empty, NA/Inf, negative, unmatched, and pre-region inputs", {
  # Empty frames preserve schema for both polity_code and legacy area_code.
  empty_pol <- whep:::.residue_recovered_split(
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code_crop = integer(),
      value = double()
    ),
    warn = FALSE
  )
  empty_area <- whep:::.residue_recovered_split(
    tibble::tibble(
      year = integer(),
      area_code = integer(),
      item_cbs_code_crop = integer(),
      value = double()
    ),
    warn = FALSE
  )
  testthat::expect_identical(nrow(empty_pol), 0L)
  testthat::expect_identical(nrow(empty_area), 0L)
  testthat::expect_true(is.null(attr(empty_pol, ".internal.selfref")))
  testthat::expect_true(all(
    c(
      "recovered",
      "feed_dm_t",
      "method_residue_destiny",
      "method_residue_recovery"
    ) %in%
      names(empty_area)
  ))

  # Missing geo key aborts loudly through calculate_residue_destinies().
  testthat::expect_error(
    whep:::.residue_recovered_split(
      tibble::tibble(item_cbs_code_crop = 2511L, value = 100),
      warn = FALSE
    ),
    "region_krausmann"
  )

  # NA / NaN / 0 / Inf / negative values preserve exact semantics.
  special <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~value,
    2020L, "ESP-1800-2025", 2511L,               NA_real_,
    2020L, "ESP-1800-2025", 2511L,               0,
    2020L, "ESP-1800-2025", 2511L,               NaN,
    2020L, "ESP-1800-2025", 2570L,               1000
  )
  out_sp <- whep:::.residue_recovered_split(special, warn = FALSE)
  testthat::expect_true(is.null(attr(out_sp, ".internal.selfref")))
  testthat::expect_equal(out_sp$recovered[1:3], c(0, 0, 0))
  testthat::expect_equal(out_sp$feed_dm_t[1:3], c(0, 0, 0))
  testthat::expect_gt(out_sp$recovered[4], 0)

  neg <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1800-2025",
    item_cbs_code_crop = 2511L,
    value = -100
  )
  testthat::expect_warning(
    out_neg <- whep:::.residue_recovered_split(neg, warn = FALSE),
    class = "whep_bedding_capped"
  )
  testthat::expect_equal(out_neg$recovered, -70)

  inf_tbl <- tibble::tibble(
    year = 2020L,
    area_code = 203L,
    item_cbs_code_crop = c(2511L, 2570L),
    value = c(Inf, Inf)
  )
  out_inf <- whep:::.residue_recovered_split(inf_tbl, warn = FALSE)
  testthat::expect_equal(out_inf$recovered, c(0, 0))
  testthat::expect_equal(out_inf$feed_dm_t, c(Inf, Inf))

  # Unmatched crop and unmatched polity emit whep_unmatched_recovery with exact
  # row count and dry-matter tonnage.
  unm <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~value,
    2020L, "ESP-1800-2025", 999999L,             1e7,
    2020L, NA_character_,   2511L,               2e7,
    2020L, NA_character_,   2570L,               3e7
  )
  testthat::expect_warning(
    out_unm <- whep:::.residue_recovered_split(unm, warn = FALSE),
    class = "whep_unmatched_recovery"
  )
  testthat::expect_equal(out_unm$recovered, c(0, 0, 0))

  # Pre-supplied region columns (one or both) and mixed NA polity + area_code
  # fallback match native polity_code output.
  base_pol <- whep:::.residue_recovered_split(
    tibble::tibble(
      year = 2020L,
      polity_code = c("ESP-1800-2025", "IND-1949-2025"),
      item_cbs_code_crop = c(2511L, 2570L),
      value = c(1000, 2000)
    ),
    warn = FALSE
  )
  one_reg <- whep:::.residue_recovered_split(
    tibble::tibble(
      polity_code = c("ESP-1800-2025", "IND-1949-2025"),
      item_cbs_code_crop = c(2511L, 2570L),
      region_krausmann = c("Western Europe", "Southern Asia"),
      value = c(1000, 2000)
    ),
    warn = FALSE
  )
  testthat::expect_equal(one_reg$recovered, base_pol$recovered)
  testthat::expect_equal(one_reg$feed_dm_t, base_pol$feed_dm_t)

  testthat::expect_warning(
    mixed_pol <- whep:::.residue_recovered_split(
      tibble::tibble(
        year = c(2020L, 2020L),
        polity_code = c("ESP-1800-2025", NA_character_),
        item_cbs_code_crop = c(2511L, 2511L),
        value = c(1000, 500)
      ),
      warn = FALSE
    ),
    class = "whep_unmatched_recovery"
  )
  testthat::expect_equal(mixed_pol$recovered[1], base_pol$recovered[1])
  testthat::expect_equal(mixed_pol$recovered[2], 0)

  # Conflicting bedding arguments still abort loudly.
  testthat::expect_error(
    whep:::.residue_recovered_split(
      tibble::tibble(
        year = 2020L,
        polity_code = "ESP-1800-2025",
        item_cbs_code_crop = 2511L,
        value = 100
      ),
      warn = FALSE,
      bedding = "wirsenius",
      bedding_fraction = 0.2
    ),
    class = "whep_bedding_rule_conflict"
  )

  # Empty bridge table warns and zeroes recovered mass.
  testthat::with_mocked_bindings(
    {
      testthat::expect_warning(
        out_eb <- whep:::.residue_recovered_split(
          tibble::tibble(
            year = 2020L,
            polity_code = "ESP-1800-2025",
            item_cbs_code_crop = 2511L,
            value = 1000
          ),
          warn = FALSE
        ),
        class = "whep_unmatched_recovery"
      )
      testthat::expect_equal(out_eb$recovered, 0)
    },
    .residue_krausmann_bridge = function(...) {
      tibble::tibble(
        item_cbs_code_crop = integer(),
        item_prod_code = character(),
        category_weight = integer()
      )
    },
    .package = "whep"
  )
})
