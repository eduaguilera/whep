.make_bran_cbs_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,             ~element,          ~value, ~source,           ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "production",       1150,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "import",            200,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "export",            100,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "stock_variation",    50,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "domestic_supply",  1200,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "food",             1000,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "feed",              100,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "seed",               30,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "processing",         50,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products",  "other_uses",         20,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2514L,          "Maize and products",  "production",        500,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2514L,          "Maize and products",  "domestic_supply",   500,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2514L,          "Maize and products",  "food",              200,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2514L,          "Maize and products",  "feed",              300,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2520L,          "Cereals, Other",      "production",        100,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2520L,          "Cereals, Other",      "domestic_supply",   100,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2520L,          "Cereals, Other",      "food",              100,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2807L,          "Rice and products",   "production",        670,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2807L,          "Rice and products",   "domestic_supply",   670,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2807L,          "Rice and products",   "food",              670,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2111L,          "Brans",               "production",         10,  "Processed",       NA_character_,
    2010L, "ESP-1800-2025", 2111L,          "Brans",               "domestic_supply",    10,  "Processed",       NA_character_,
    2010L, "ESP-1800-2025", 2111L,          "Brans",               "feed",               10,  "Processed",       NA_character_,
    2010L, "ESP-1800-2025", 2531L,          "Potatoes and products", "production",      400,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2531L,          "Potatoes and products", "domestic_supply", 400,  "FAOSTAT_FBS_Old", "A",
    2010L, "ESP-1800-2025", 2531L,          "Potatoes and products", "food",            400,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2513L,          "Barley and products", "production",        400,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2513L,          "Barley and products", "domestic_supply",   400,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2513L,          "Barley and products", "food",              100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2513L,          "Barley and products", "processing",        300,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2515L,          "Rye and products",    "production",        100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2515L,          "Rye and products",    "domestic_supply",   100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2515L,          "Rye and products",    "food",              100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2516L,          "Oats",                "production",        100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2516L,          "Oats",                "domestic_supply",   100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2516L,          "Oats",                "food",              100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2517L,          "Millet and products", "production",        100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2517L,          "Millet and products", "domestic_supply",   100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2517L,          "Millet and products", "food",              100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2518L,          "Sorghum and products", "production",       100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2518L,          "Sorghum and products", "domestic_supply",  100,  "FAOSTAT_FBS_Old", "A",
    2010L, "FRA-1919-2025", 2518L,          "Sorghum and products", "food",             100,  "FAOSTAT_FBS_Old", "A"
  )
}

testthat::test_that("cereal_bran_rates pins FAO (2000) ESSB Commodity Trees", {
  rates <- whep::whep_coef_table("cereal_bran_rates")
  cer_codes <- whep::items_full |>
    dplyr::filter(.data$comm_group == "Cereals") |>
    dplyr::pull(.data$item_cbs_code) |>
    as.integer()

  testthat::expect_setequal(as.integer(rates$item_cbs_code), cer_codes)
  testthat::expect_equal(nrow(rates), length(cer_codes))

  expected <- c(
    "2511" = 0.18,
    "2513" = 0.19,
    "2514" = 0.11,
    "2515" = 0.17,
    "2516" = 0.20,
    "2517" = 0.10,
    "2518" = 0.08,
    "2807" = 0.08
  )
  got <- stats::setNames(rates$bran_fraction, as.character(rates$item_cbs_code))
  testthat::expect_equal(got[names(expected)], expected)
  testthat::expect_true(is.na(got[["2520"]]))
  testthat::expect_identical(
    rates$source_status[rates$item_cbs_code == 2520],
    "unverified_composite"
  )
  testthat::expect_identical(
    rates$cbs_mass_basis[rates$item_cbs_code == 2807],
    "milled_rice"
  )
  testthat::expect_true(all(grepl("tcf\\.pdf", rates$source)))
})

testthat::test_that("carve_cereal_bran method = 'none' returns input unchanged", {
  cbs <- .make_bran_cbs_fixture()
  out <- whep::carve_cereal_bran(cbs)

  testthat::expect_true("method_cereal_bran" %in% names(out))
  testthat::expect_true(all(out$method_cereal_bran == "none"))
  testthat::expect_identical(
    dplyr::select(out, -"method_cereal_bran"),
    cbs
  )
})

testthat::test_that("carve_cereal_bran conserves non-rice cereal mass and CBS balance", {
  testthat::skip_if_not_installed("pointblank")
  cbs <- .make_bran_cbs_fixture()
  non_rice_codes <- c(2511L, 2513L, 2514L, 2515L, 2516L, 2517L, 2518L, 2520L)

  carved <- whep::carve_cereal_bran(
    cbs,
    method = "milling_rates",
    include_rice_bran = FALSE
  )

  food_before <- cbs |>
    dplyr::filter(
      .data$item_cbs_code %in% non_rice_codes,
      .data$element == "food"
    ) |>
    dplyr::summarise(total = sum(.data$value)) |>
    dplyr::pull(.data$total)
  food_after <- carved |>
    dplyr::filter(
      .data$item_cbs_code %in% non_rice_codes,
      .data$element == "food"
    ) |>
    dplyr::summarise(total = sum(.data$value)) |>
    dplyr::pull(.data$total)
  bran_prod_before <- cbs |>
    dplyr::filter(
      .data$item_cbs_code == 2111L,
      .data$element == "production"
    ) |>
    dplyr::summarise(total = sum(.data$value)) |>
    dplyr::pull(.data$total)
  bran_prod_after <- carved |>
    dplyr::filter(
      .data$item_cbs_code == 2111L,
      .data$element == "production"
    ) |>
    dplyr::summarise(total = sum(.data$value)) |>
    dplyr::pull(.data$total)
  bran_added <- bran_prod_after - bran_prod_before

  # Expected non-rice bran: Spain adds 202 (Wheat 180, Maize 22, Cereals Other
  # unrated 0) and France adds 74 across Barley, Rye, Oats, Millet, and Sorghum.
  testthat::expect_equal(bran_added, 276, tolerance = 1e-12)
  testthat::expect_lt(abs(food_before - (food_after + bran_added)), 1e-12)

  # Per-cereal food + processing conservation
  fp_before <- cbs |>
    dplyr::filter(
      .data$item_cbs_code %in% non_rice_codes,
      .data$element %in% c("food", "processing")
    ) |>
    dplyr::summarise(
      fp_before = sum(.data$value),
      .by = c("year", "polity_code", "item_cbs_code")
    )
  fp_after <- carved |>
    dplyr::filter(
      .data$item_cbs_code %in% non_rice_codes,
      .data$element %in% c("food", "processing")
    ) |>
    dplyr::summarise(
      fp_after = sum(.data$value),
      .by = c("year", "polity_code", "item_cbs_code")
    )
  fp_cmp <- dplyr::full_join(
    fp_before,
    fp_after,
    by = c("year", "polity_code", "item_cbs_code")
  )
  testthat::expect_lt(max(abs(fp_cmp$fp_before - fp_cmp$fp_after)), 1e-12)

  # Unrated Cereals, Other (2520) and non-cereal Potatoes (2531) are unchanged
  testthat::expect_equal(
    carved$value[carved$item_cbs_code == 2520L & carved$element == "food"],
    100
  )
  testthat::expect_equal(
    carved$value[carved$item_cbs_code == 2531L & carved$element == "food"],
    400
  )

  # Existing ESP Brans (10) updated in place to 212; FRA Brans created at 74
  esp_bran <- carved |>
    dplyr::filter(
      .data$polity_code == "ESP-1800-2025",
      .data$item_cbs_code == 2111L
    )
  fra_bran <- carved |>
    dplyr::filter(
      .data$polity_code == "FRA-1919-2025",
      .data$item_cbs_code == 2111L
    )
  testthat::expect_equal(nrow(esp_bran), 3L)
  testthat::expect_equal(
    esp_bran$value[match(
      c("production", "domestic_supply", "feed"),
      esp_bran$element
    )],
    c(212, 212, 212)
  )
  testthat::expect_equal(nrow(fra_bran), 3L)
  testthat::expect_equal(
    fra_bran$value[match(
      c("production", "domestic_supply", "feed"),
      fra_bran$element
    )],
    c(74, 74, 74)
  )
  testthat::expect_true(all(fra_bran$source == "Bran_milling"))
  testthat::expect_true(all(fra_bran$item_cbs == "Brans"))
  testthat::expect_true(all(is.na(fra_bran$fao_flag)))
  testthat::expect_true(all(carved$method_cereal_bran == "milling_rates"))

  # Full supply-use identity holds on wide CBS for every polity and item
  wide <- whep:::.pivot_cbs_wide(
    dplyr::select(
      carved,
      "year",
      "polity_code",
      "item_cbs_code",
      "element",
      "value"
    )
  )
  bal <- whep::check_supply_use_balance(wide, tol = 1e-12)
  testthat::expect_true(all(bal$balanced))
  pointblank::expect_col_vals_expr(
    wide,
    rlang::expr(
      dplyr::near(
        domestic_supply,
        food + feed + seed + processing + other_uses,
        tol = 1e-12
      )
    )
  )
})

testthat::test_that("rice bran uses paddy_eq = milled / 0.67 without reducing rice food", {
  cbs <- .make_bran_cbs_fixture()

  with_rice <- whep::carve_cereal_bran(
    cbs,
    method = "milling_rates",
    include_rice_bran = TRUE
  )
  no_rice <- whep::carve_cereal_bran(
    cbs,
    method = "milling_rates",
    include_rice_bran = FALSE
  )

  # Rice food is NEVER subtracted in either mode
  rice_food_before <- cbs$value[
    cbs$item_cbs_code == 2807L & cbs$element == "food"
  ]
  rice_food_after <- with_rice$value[
    with_rice$item_cbs_code == 2807L & with_rice$element == "food"
  ]
  testthat::expect_identical(rice_food_after, rice_food_before)
  testthat::expect_equal(
    sum(with_rice$item_cbs_code == 2807L & with_rice$element == "processing"),
    0L
  )

  # ESP milled rice food = 670 -> paddy_eq = 1000 -> rice bran = 80
  esp_bran_with <- with_rice$value[
    with_rice$polity_code == "ESP-1800-2025" &
      with_rice$item_cbs_code == 2111L &
      with_rice$element == "feed"
  ]
  esp_bran_no <- no_rice$value[
    no_rice$polity_code == "ESP-1800-2025" &
      no_rice$item_cbs_code == 2111L &
      no_rice$element == "feed"
  ]
  expected_rice_bran <- (670 / 0.67) * 0.08
  testthat::expect_equal(
    esp_bran_with - esp_bran_no,
    expected_rice_bran,
    tolerance = 1e-12
  )
  testthat::expect_equal(esp_bran_with, 10 + 202 + 80, tolerance = 1e-12)

  # Non-rice grain-equivalent mass conservation still holds alongside rice bran
  non_rice_codes <- c(2511L, 2513L, 2514L, 2515L, 2516L, 2517L, 2518L, 2520L)
  food_before <- sum(cbs$value[
    cbs$item_cbs_code %in% non_rice_codes & cbs$element == "food"
  ])
  food_after <- sum(
    with_rice$value[
      with_rice$item_cbs_code %in% non_rice_codes & with_rice$element == "food"
    ]
  )
  bran_total_added <- sum(
    with_rice$value[
      with_rice$item_cbs_code == 2111L & with_rice$element == "production"
    ]
  ) -
    sum(cbs$value[cbs$item_cbs_code == 2111L & cbs$element == "production"])
  testthat::expect_lt(
    abs(food_before - (food_after + (bran_total_added - expected_rice_bran))),
    1e-12
  )

  # Wide CBS supply-use balance holds with rice bran included
  wide <- whep:::.pivot_cbs_wide(
    dplyr::select(
      with_rice,
      "year",
      "polity_code",
      "item_cbs_code",
      "element",
      "value"
    )
  )
  testthat::expect_true(all(
    whep::check_supply_use_balance(wide, tol = 1e-12)$balanced
  ))
})

testthat::test_that("double-count and duplicate-key guards abort loudly", {
  cbs <- .make_bran_cbs_fixture()
  carved <- whep::carve_cereal_bran(cbs, method = "milling_rates")

  testthat::expect_error(
    whep::carve_cereal_bran(carved, method = "milling_rates"),
    class = "whep_error_cereal_bran_already_carved"
  )

  # Calling method = "none" on already-carved CBS must NOT erase the guard
  passed_none <- whep::carve_cereal_bran(carved, method = "none")
  testthat::expect_true(all(passed_none$method_cereal_bran == "milling_rates"))
  testthat::expect_error(
    whep::carve_cereal_bran(passed_none, method = "milling_rates"),
    class = "whep_error_cereal_bran_already_carved"
  )

  # Calling method = "none" on uncarved CBS still allows carving afterwards
  uncarved <- whep::carve_cereal_bran(cbs, method = "none")
  carved_after_none <- whep::carve_cereal_bran(
    uncarved,
    method = "milling_rates"
  )
  testthat::expect_equal(
    carved_after_none$value,
    carved$value,
    tolerance = 1e-12
  )

  # Duplicate cereal keys abort
  dup_row <- cbs[cbs$item_cbs_code == 2511L & cbs$element == "food", ]
  dup_cbs <- dplyr::bind_rows(cbs, dup_row)
  testthat::expect_error(
    whep::carve_cereal_bran(dup_cbs, method = "milling_rates"),
    class = "whep_error_cereal_bran_duplicate_keys"
  )
})

testthat::test_that("diagnose_cereal_bran summarises per-polity and global totals", {
  cbs <- .make_bran_cbs_fixture()

  diag_no_fao <- whep::diagnose_cereal_bran(cbs)
  testthat::expect_equal(nrow(diag_no_fao), 2L)
  testthat::expect_identical(
    diag_no_fao$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )

  esp <- diag_no_fao[diag_no_fao$polity_code == "ESP-1800-2025", ]
  fra <- diag_no_fao[diag_no_fao$polity_code == "FRA-1919-2025", ]
  testthat::expect_equal(esp$cereal_food, 1300)
  testthat::expect_equal(esp$rated_cereal_food, 1200)
  testthat::expect_equal(esp$unrated_cereal_food, 100)
  testthat::expect_equal(esp$cereal_processing, 50)
  testthat::expect_equal(esp$rice_milled_food, 670)
  testthat::expect_equal(esp$rice_paddy_food_eq, 1000, tolerance = 1e-12)
  testthat::expect_equal(esp$existing_brans_prod, 10)
  testthat::expect_equal(esp$existing_brans_feed, 10)
  testthat::expect_equal(esp$implied_non_rice_bran, 202, tolerance = 1e-12)
  testthat::expect_equal(esp$implied_rice_bran, 80, tolerance = 1e-12)
  testthat::expect_equal(esp$implied_total_bran, 282, tolerance = 1e-12)
  testthat::expect_equal(esp$total_bran_with_existing, 292, tolerance = 1e-12)
  testthat::expect_true(is.na(esp$faostat_bran_prod))
  testthat::expect_true(is.na(esp$faostat_bran_gap))

  testthat::expect_equal(fra$implied_non_rice_bran, 74, tolerance = 1e-12)
  testthat::expect_equal(fra$implied_rice_bran, 0)
  testthat::expect_equal(fra$cereal_processing, 300)

  glob <- attr(diag_no_fao, "global_summary")
  testthat::expect_equal(nrow(glob), 1L)
  testthat::expect_identical(glob$n_polities, 2L)
  testthat::expect_identical(glob$n_faostat_polities, 0L)
  testthat::expect_equal(glob$implied_total_bran, 356, tolerance = 1e-12)
  testthat::expect_true(is.na(glob$faostat_bran_prod))

  by_cer <- attr(diag_no_fao, "by_cereal")
  testthat::expect_equal(nrow(by_cer), 9L)
  testthat::expect_true(is.na(by_cer$implied_bran[
    by_cer$item_cbs_code == 2520L
  ]))

  # Normalized FAOSTAT item 2600 comparison
  fao_norm <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025", 2600L,          "production",  300,
    2010L, "ESP-1800-2025", 2600L,          "feed",        240,
    2010L, "ESP-1800-2025", 2600L,          "food",         40,
    2010L, "FRA-1919-2025", 2600L,          "production",  100,
    2010L, "FRA-1919-2025", 2600L,          "feed",         90,
    2009L, "ESP-1800-2025", 2600L,          "production",  999
  )
  diag_fao <- whep::diagnose_cereal_bran(cbs, faostat_brans = fao_norm)
  testthat::expect_equal(diag_fao$faostat_bran_prod, c(300, 100))
  testthat::expect_equal(diag_fao$faostat_bran_feed, c(240, 90))
  testthat::expect_equal(diag_fao$faostat_bran_food, c(40, NA_real_))
  testthat::expect_equal(
    diag_fao$faostat_bran_gap,
    c(282 - 300, 74 - 100),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    diag_fao$implied_vs_faostat_ratio,
    c(282 / 300, 74 / 100),
    tolerance = 1e-12
  )

  glob_fao <- attr(diag_fao, "global_summary")
  testthat::expect_identical(glob_fao$n_faostat_polities, 2L)
  testthat::expect_equal(glob_fao$faostat_bran_prod, 400)
  testthat::expect_equal(glob_fao$faostat_bran_feed, 330)
  testthat::expect_equal(glob_fao$faostat_bran_food, 40)
  testthat::expect_equal(
    glob_fao$faostat_bran_gap,
    356 - 400,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    glob_fao$implied_vs_faostat_ratio,
    356 / 400,
    tolerance = 1e-12
  )
})

testthat::test_that("diagnose_cereal_bran parses raw FAOSTAT pin layout and area_code fallback", {
  # Legacy area_code-only CBS (203 = Spain, 68 = France)
  cbs_legacy <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,
    2010L, 203L,       2511,           "food",   1000,
    2010L, 68L,        2807,           "food",    670
  )
  # Raw faostat-cbs-old-crops pin shape with regional aggregate 5000 & China 351
  fao_raw <- tibble::tribble(
    ~Year, ~`Area Code`, ~`Item Code`, ~Element,                         ~Unit,         ~Value,
    2010L, 203L,         2600L,        "Production",                     "1000 tonnes",  0.2,
    2010L, 203L,         2600L,        "Feed",                           "1000 tonnes",  0.15,
    2010L, 203L,         2600L,        "Food supply quantity (tonnes)",  "1000 tonnes",  0.03,
    2010L, 68L,          2600L,        "Production",                     "1000 tonnes",  0.1,
    2010L, 5000L,        2600L,        "Production",                     "1000 tonnes",  999,
    2010L, 351L,         2600L,        "Production",                     "1000 tonnes",  888
  )

  diag <- whep::diagnose_cereal_bran(cbs_legacy, faostat_brans = fao_raw)
  testthat::expect_identical(
    diag$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )
  testthat::expect_equal(diag$faostat_bran_prod, c(200, 100), tolerance = 1e-12)
  testthat::expect_equal(
    diag$faostat_bran_feed,
    c(150, NA_real_),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    diag$faostat_bran_food,
    c(30, NA_real_),
    tolerance = 1e-12
  )

  # Legacy area_code preserved in carve_cereal_bran() along with double item_cbs_code
  carved_leg <- whep::carve_cereal_bran(cbs_legacy, method = "milling_rates")
  testthat::expect_true("area_code" %in% names(carved_leg))
  testthat::expect_true(is.double(carved_leg$item_cbs_code))
  testthat::expect_equal(
    carved_leg$value[
      carved_leg$area_code == 203L &
        carved_leg$item_cbs_code == 2111 &
        carved_leg$element == "feed"
    ],
    180,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    carved_leg$value[
      carved_leg$area_code == 68L &
        carved_leg$item_cbs_code == 2111 &
        carved_leg$element == "feed"
    ],
    80,
    tolerance = 1e-12
  )
})

testthat::test_that("custom bran_rates overrides and edge cases behave cleanly", {
  cbs <- .make_bran_cbs_fixture()
  custom <- tibble::tribble(
    ~item_cbs_code, ~bran_fraction,
    2511L,          0.25,
    2520L,          0.20,
    2807L,          0.10
  )
  carved <- whep::carve_cereal_bran(
    cbs,
    method = "milling_rates",
    bran_rates = custom,
    include_rice_bran = TRUE
  )
  # ESP: Wheat 1000*0.25 = 250, Cereals Other 100*0.20 = 20, Rice 670/0.67*0.10 = 100; existing 10 -> 380
  esp_feed <- carved$value[
    carved$polity_code == "ESP-1800-2025" &
      carved$item_cbs_code == 2111L &
      carved$element == "feed"
  ]
  testthat::expect_equal(esp_feed, 380, tolerance = 1e-12)
  testthat::expect_equal(
    carved$value[carved$item_cbs_code == 2520L & carved$element == "food"],
    80,
    tolerance = 1e-12
  )

  # Zero-row CBS
  empty_cbs <- cbs[0L, ]
  diag_empty <- whep::diagnose_cereal_bran(empty_cbs)
  testthat::expect_equal(nrow(diag_empty), 0L)
  testthat::expect_equal(nrow(attr(diag_empty, "global_summary")), 0L)
  testthat::expect_equal(nrow(attr(diag_empty, "by_cereal")), 0L)

  carved_empty <- whep::carve_cereal_bran(empty_cbs, method = "milling_rates")
  testthat::expect_equal(nrow(carved_empty), 0L)
  testthat::expect_true("method_cereal_bran" %in% names(carved_empty))

  # Non-cereal-only and zero/negative/NA food rows produce no bran rows
  inert_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025", 2531L,          "food",   400,
    2010L, "ESP-1800-2025", 2511L,          "food",     0,
    2010L, "ESP-1800-2025", 2514L,          "food",   -10,
    2010L, "ESP-1800-2025", 2513L,          "food",   NA_real_
  )
  carved_inert <- whep::carve_cereal_bran(inert_cbs, method = "milling_rates")
  testthat::expect_false(2111L %in% carved_inert$item_cbs_code)
  testthat::expect_equal(nrow(carved_inert), nrow(inert_cbs))
})

testthat::test_that("validation guards abort on malformed inputs", {
  cbs <- .make_bran_cbs_fixture()

  testthat::expect_error(
    whep::diagnose_cereal_bran("not_a_df"),
    class = "whep_error_cereal_bran_input"
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(dplyr::select(cbs, -"element")),
    class = "whep_error_cereal_bran_input"
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(dplyr::select(cbs, -"polity_code")),
    class = "whep_error_cereal_bran_input"
  )
  testthat::expect_error(
    whep::carve_cereal_bran(
      cbs,
      method = "milling_rates",
      include_rice_bran = "yes"
    ),
    class = "whep_error_cereal_bran_input"
  )
  testthat::expect_error(
    whep::carve_cereal_bran(cbs, method = "bad_method")
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(
      cbs,
      bran_rates = tibble::tibble(item_cbs_code = 2511L)
    ),
    class = "whep_error_cereal_bran_rates"
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(
      cbs,
      bran_rates = tibble::tibble(
        item_cbs_code = c(2511L, 2511L),
        bran_fraction = c(0.18, 0.2)
      )
    ),
    class = "whep_error_cereal_bran_rates"
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(
      cbs,
      bran_rates = tibble::tibble(item_cbs_code = 2511L, bran_fraction = 1.2)
    ),
    class = "whep_error_cereal_bran_rates"
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(
      cbs,
      bran_rates = tibble::tibble(
        item_cbs_code = 2511L,
        bran_fraction = 0.18,
        cbs_mass_basis = "paddy"
      )
    ),
    class = "whep_error_cereal_bran_rates"
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(
      cbs,
      faostat_brans = tibble::tibble(
        year = 2010L,
        polity_code = "ESP-1800-2025",
        item_cbs_code = 2511L,
        element = "production",
        value = 100
      )
    ),
    class = "whep_absent_input"
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(
      cbs,
      faostat_brans = tibble::tibble(
        year = 2010L,
        polity_code = "ESP-1800-2025",
        item_cbs_code = 2600L,
        element = "production",
        unit = "1000 Head",
        value = 100
      )
    ),
    class = "whep_error_cereal_bran_input"
  )
  # Mixed units on cereal rows abort loudly
  mixed_u <- cbs |>
    dplyr::mutate(
      unit = dplyr::if_else(.data$item_cbs_code == 2514L, "kg", "tonnes")
    )
  testthat::expect_error(whep::diagnose_cereal_bran(mixed_u))
  testthat::expect_error(
    whep::carve_cereal_bran(mixed_u, method = "milling_rates")
  )
})

testthat::test_that("issue #1547 2010 global benchmark reproduces implied vs FAOSTAT 2600", {
  # Offline fixture using the 2010 world totals measured on faostat-cbs-old-crops
  # (Mt, country rows excl. China aggregate 351), reproducing issue #1547.
  world_2010 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "WLD-1800-2025", 2511L,          "food",       445.005,
    2010L, "WLD-1800-2025", 2511L,          "processing",   5.980,
    2010L, "WLD-1800-2025", 2513L,          "food",         6.416,
    2010L, "WLD-1800-2025", 2514L,          "food",       117.685,
    2010L, "WLD-1800-2025", 2515L,          "food",         5.649,
    2010L, "WLD-1800-2025", 2516L,          "food",         3.979,
    2010L, "WLD-1800-2025", 2517L,          "food",        23.669,
    2010L, "WLD-1800-2025", 2518L,          "food",        24.708,
    2010L, "WLD-1800-2025", 2520L,          "food",         5.235,
    2010L, "WLD-1800-2025", 2807L,          "food",       365.703,
    2010L, "WLD-1800-2025", 2111L,          "production",   1.700,
    2010L, "WLD-1800-2025", 2111L,          "feed",         1.700
  )
  fao_2010 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "WLD-1800-2025", 2600L,          "production", 153.103,
    2010L, "WLD-1800-2025", 2600L,          "feed",       121.692,
    2010L, "WLD-1800-2025", 2600L,          "food",        21.645
  )

  diag <- whep::diagnose_cereal_bran(world_2010, faostat_brans = fao_2010)
  testthat::expect_equal(diag$implied_non_rice_bran, 100.365, tolerance = 1e-3)
  testthat::expect_equal(
    diag$implied_rice_bran,
    (365.703 / 0.67) * 0.08,
    tolerance = 1e-6
  )
  testthat::expect_equal(diag$implied_total_bran, 144.031, tolerance = 1e-3)
  testthat::expect_equal(
    diag$implied_vs_faostat_ratio,
    144.031 / 153.103,
    tolerance = 1e-4
  )
})

testthat::test_that("cbs_bran preserves restricted provenance and never leaks scratch cols", {
  cbs <- .make_bran_cbs_fixture()
  snap <- serialize(cbs, NULL)
  carved <- whep::carve_cereal_bran(cbs, method = "milling_rates")

  # Caller input untouched, no scratch .ic_int leak, no .internal.selfref
  testthat::expect_identical(serialize(cbs, NULL), snap)
  testthat::expect_false(".ic_int" %in% names(carved))
  testthat::expect_identical(
    names(carved),
    c(names(cbs), "method_cereal_bran")
  )
  testthat::expect_null(attr(carved, ".internal.selfref"))

  r_cbs <- whep::whep_carry_access(
    dplyr::mutate(cbs, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  r_carved <- whep::carve_cereal_bran(r_cbs, method = "milling_rates")
  r_none <- whep::carve_cereal_bran(r_cbs, method = "none")
  r_emp <- whep::carve_cereal_bran(r_cbs[0L, ], method = "milling_rates")
  r_diag <- whep::diagnose_cereal_bran(r_cbs)
  r_diag_emp <- whep::diagnose_cereal_bran(r_cbs[0L, ])

  for (tbl in list(
    r_carved,
    r_none,
    r_emp,
    r_diag,
    attr(r_diag, "global_summary"),
    attr(r_diag, "by_cereal"),
    r_diag_emp,
    attr(r_diag_emp, "global_summary"),
    attr(r_diag_emp, "by_cereal")
  )) {
    testthat::expect_s3_class(tbl, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_null(attr(tbl, ".internal.selfref"))
  }

  # data.table caller immutability & output isolation across all carve paths
  dt_in <- data.table::data.table(
    year = c(2011L, 2011L, 2010L, 2010L),
    polity_code = c(
      "FRA-1919-2025",
      "FRA-1919-2025",
      "ESP-1800-2025",
      "ESP-1800-2025"
    ),
    item_cbs_code = c(2999L, 2999L, 2999L, 2999L),
    element = c("food", "production", "food", "production"),
    value = c(50, 50, 40, 40)
  )
  snap_dt <- serialize(dt_in, NULL)
  out_none <- whep::carve_cereal_bran(dt_in, method = "none")
  out_zero_aff <- whep::carve_cereal_bran(dt_in, method = "milling_rates")
  testthat::expect_identical(serialize(dt_in, NULL), snap_dt)
  snap_none <- serialize(out_none, NULL)
  snap_zero <- serialize(out_zero_aff, NULL)
  data.table::setorderv(dt_in, "year")
  testthat::expect_identical(serialize(out_none, NULL), snap_none)
  testthat::expect_identical(serialize(out_zero_aff, NULL), snap_zero)

  dt_has_bran <- data.table::data.table(
    year = rep(c(2011L, 2010L), each = 6L),
    polity_code = rep(c("FRA-1919-2025", "ESP-1800-2025"), each = 6L),
    item_cbs_code = rep(c(2511L, 2511L, 2511L, 2111L, 2111L, 2111L), 2L),
    element = rep(
      c(
        "food",
        "processing",
        "domestic_supply",
        "production",
        "domestic_supply",
        "feed"
      ),
      2L
    ),
    value = c(1000, 100, 1100, 50, 50, 50, 800, 100, 900, 40, 40, 40)
  )
  snap_hb <- serialize(dt_has_bran, NULL)
  out_hb <- whep::carve_cereal_bran(dt_has_bran, method = "milling_rates")
  testthat::expect_identical(serialize(dt_has_bran, NULL), snap_hb)
  snap_out_hb <- serialize(out_hb, NULL)
  data.table::setorderv(dt_has_bran, "year")
  testthat::expect_identical(serialize(out_hb, NULL), snap_out_hb)
})

testthat::test_that("carve_cereal_bran handles partial Brans, NA existing values, rice-only, and boundary rates", {
  # Existing NA processing and partial Brans (production present as NA,
  # domestic_supply and feed absent) must coalesce NA to 0 and create missing rows.
  cbs_partial <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,            ~element,          ~value,  ~fao_flag,
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products", "production",      1000,    "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products", "domestic_supply", 1000,    "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products", "food",            1000,    "A",
    2010L, "ESP-1800-2025", 2511L,          "Wheat and products", "processing",      NA_real_, "E",
    2010L, "ESP-1800-2025", 2111L,          "Brans",              "production",      NA_real_, "E"
  )
  carved_p <- whep::carve_cereal_bran(cbs_partial, method = "milling_rates")

  proc_row <- carved_p[
    carved_p$item_cbs_code == 2511L & carved_p$element == "processing",
  ]
  testthat::expect_equal(proc_row$value, 180, tolerance = 1e-12)
  testthat::expect_true(is.na(proc_row$fao_flag))

  bran_rows <- carved_p[carved_p$item_cbs_code == 2111L, ]
  testthat::expect_setequal(
    bran_rows$element,
    c("production", "domestic_supply", "feed")
  )
  testthat::expect_equal(bran_rows$value, c(180, 180, 180), tolerance = 1e-12)
  testthat::expect_true(all(is.na(bran_rows$fao_flag)))

  # Rice-only CBS: include_rice_bran = TRUE creates Brans without touching food;
  # include_rice_bran = FALSE leaves input rows unchanged.
  cbs_rice <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2010L, "ESP-1800-2025", 2807L,          "production",       670,
    2010L, "ESP-1800-2025", 2807L,          "domestic_supply",  670,
    2010L, "ESP-1800-2025", 2807L,          "food",             670
  )
  carved_r_yes <- whep::carve_cereal_bran(
    cbs_rice,
    method = "milling_rates",
    include_rice_bran = TRUE
  )
  testthat::expect_equal(nrow(carved_r_yes), 6L)
  testthat::expect_equal(
    carved_r_yes$value[
      carved_r_yes$item_cbs_code == 2807L & carved_r_yes$element == "food"
    ],
    670
  )
  testthat::expect_equal(
    carved_r_yes$value[
      carved_r_yes$item_cbs_code == 2111L & carved_r_yes$element == "feed"
    ],
    80,
    tolerance = 1e-12
  )

  carved_r_no <- whep::carve_cereal_bran(
    cbs_rice,
    method = "milling_rates",
    include_rice_bran = FALSE
  )
  testthat::expect_equal(nrow(carved_r_no), 3L)
  testthat::expect_false(2111L %in% carved_r_no$item_cbs_code)

  # Boundary bran_fraction = 0 produces no carving; bran_fraction = 1 moves
  # 100% of cereal food to processing and Brans while conserving mass.
  cbs_w <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2010L, "ESP-1800-2025", 2511L,          "domestic_supply", 500,
    2010L, "ESP-1800-2025", 2511L,          "food",            500
  )
  r_zero <- tibble::tibble(item_cbs_code = 2511L, bran_fraction = 0)
  r_one <- tibble::tibble(item_cbs_code = 2511L, bran_fraction = 1)
  out_zero <- whep::carve_cereal_bran(
    cbs_w,
    method = "milling_rates",
    bran_rates = r_zero
  )
  testthat::expect_equal(nrow(out_zero), 2L)
  testthat::expect_equal(out_zero$value[out_zero$element == "food"], 500)

  out_one <- whep::carve_cereal_bran(
    cbs_w,
    method = "milling_rates",
    bran_rates = r_one
  )
  testthat::expect_equal(
    out_one$value[out_one$item_cbs_code == 2511L & out_one$element == "food"],
    0
  )
  testthat::expect_equal(
    out_one$value[
      out_one$item_cbs_code == 2511L & out_one$element == "processing"
    ],
    500
  )
  testthat::expect_equal(
    out_one$value[out_one$item_cbs_code == 2111L & out_one$element == "feed"],
    500
  )

  # method = "none" coalesces NA entries in existing method_cereal_bran column.
  cbs_na_meth <- dplyr::mutate(
    cbs_w,
    method_cereal_bran = c(NA_character_, "none")
  )
  out_none_coal <- whep::carve_cereal_bran(cbs_na_meth, method = "none")
  testthat::expect_identical(
    out_none_coal$method_cereal_bran,
    c("none", "none")
  )
})

testthat::test_that("carve_cereal_bran preserves geo metadata, unit, factor/custom cols, and reporting_polity_code", {
  # reporting_polity_code-only key works in both carve and diagnose.
  cbs_rpc <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025",        2511L,          "food",   1000
  )
  diag_rpc <- whep::diagnose_cereal_bran(cbs_rpc)
  testthat::expect_identical(diag_rpc$polity_code, "ESP-1800-2025")
  testthat::expect_equal(diag_rpc$implied_non_rice_bran, 180, tolerance = 1e-12)

  carved_rpc <- whep::carve_cereal_bran(cbs_rpc, method = "milling_rates")
  testthat::expect_true("reporting_polity_code" %in% names(carved_rpc))
  testthat::expect_true(all(
    carved_rpc$reporting_polity_code == "ESP-1800-2025"
  ))
  testthat::expect_equal(
    carved_rpc$value[
      carved_rpc$item_cbs_code == 2111L & carved_rpc$element == "feed"
    ],
    180,
    tolerance = 1e-12
  )

  # Extra geo_meta columns, unit, factor, and custom columns propagate onto
  # newly created processing and Brans rows.
  cbs_rich <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    area = "Spain",
    reporting_polity_name = "Spain",
    reporting_polity_start_year = 1800L,
    reporting_polity_end_year = 2025L,
    reporting_polity_status = "valid",
    item_cbs_code = 2511L,
    item_cbs = "Wheat and products",
    element = "food",
    value = 1000,
    unit = "tonnes",
    note = "obs",
    grp = factor("A", levels = c("A", "B"))
  )
  carved_rich <- whep::carve_cereal_bran(cbs_rich, method = "milling_rates")
  new_rows <- carved_rich[carved_rich$element != "food", ]
  testthat::expect_equal(nrow(new_rows), 4L)
  testthat::expect_true(all(new_rows$area == "Spain"))
  testthat::expect_true(all(new_rows$reporting_polity_name == "Spain"))
  testthat::expect_true(all(new_rows$reporting_polity_start_year == 1800L))
  testthat::expect_true(all(new_rows$unit == "tonnes"))
  testthat::expect_true(all(is.na(new_rows$note)))
  testthat::expect_true(is.factor(carved_rich$grp))
  testthat::expect_true(all(is.na(new_rows$grp)))

  # All-NA unit column defaults unit of created rows to "tonnes".
  cbs_na_u <- dplyr::mutate(cbs_rpc, unit = NA_character_)
  carved_na_u <- whep::carve_cereal_bran(cbs_na_u, method = "milling_rates")
  testthat::expect_true(all(
    carved_na_u$unit[carved_na_u$element != "food"] == "tonnes"
  ))
})

testthat::test_that("diagnose_cereal_bran handles multi-year FAOSTAT gaps, Brans-only CBS, and cross-consistency", {
  cbs_multi <- tibble::tribble(
    ~year,       ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L,       "ESP-1800-2025", 2511L,          "food",       1000,
    2010L,       "ESP-1800-2025", 2807L,          "food",        670,
    2010L,       "FRA-1919-2025", 2514L,          "food",       1000,
    2011L,       "ESP-1800-2025", 2511L,          "food",        500,
    NA_integer_, "ESP-1800-2025", 2511L,          "food",       9999
  )
  # Year 2010 has FAOSTAT data (ESP prod > 0 with NA feed, FRA prod == 0);
  # year 2011 has none; no item_cbs_code column; unit in "1000 t".
  fao_multi <- tibble::tribble(
    ~year, ~polity_code,    ~element,     ~unit,    ~value,
    2010L, "ESP-1800-2025", "production", "1000 t", 0.3,
    2010L, "ESP-1800-2025", "feed",       "1000 t", NA_real_,
    2010L, "FRA-1919-2025", "production", "1000 t", 0
  )
  diag_m <- whep::diagnose_cereal_bran(cbs_multi, faostat_brans = fao_multi)
  testthat::expect_equal(nrow(diag_m), 3L)
  testthat::expect_false(anyNA(diag_m$year))

  esp10 <- diag_m[
    diag_m$year == 2010L & diag_m$polity_code == "ESP-1800-2025",
  ]
  fra10 <- diag_m[
    diag_m$year == 2010L & diag_m$polity_code == "FRA-1919-2025",
  ]
  esp11 <- diag_m[diag_m$year == 2011L, ]
  testthat::expect_equal(esp10$faostat_bran_prod, 300, tolerance = 1e-12)
  testthat::expect_true(is.na(esp10$faostat_bran_feed))
  testthat::expect_equal(fra10$faostat_bran_prod, 0)
  testthat::expect_true(is.na(fra10$implied_vs_faostat_ratio))
  testthat::expect_true(is.na(esp11$faostat_bran_prod))

  # Global summary invariant: sum of per-polity totals equals global_summary.
  glob <- attr(diag_m, "global_summary")
  testthat::expect_identical(glob$year, c(2010L, 2011L))
  testthat::expect_identical(glob$n_polities, c(2L, 1L))
  testthat::expect_identical(glob$n_faostat_polities, c(2L, 0L))
  testthat::expect_equal(
    glob$implied_total_bran,
    c(
      esp10$implied_total_bran + fra10$implied_total_bran,
      esp11$implied_total_bran
    ),
    tolerance = 1e-12
  )
  testthat::expect_true(is.na(glob$faostat_bran_prod[[2L]]))
  testthat::expect_true(is.na(glob$faostat_bran_feed[[1L]]))

  # Cross-consistency invariant: diagnose implied bran equals exact carve delta.
  cbs_clean <- dplyr::filter(cbs_multi, !is.na(.data$year))
  carved_all <- whep::carve_cereal_bran(
    cbs_clean,
    method = "milling_rates",
    include_rice_bran = TRUE
  )
  carved_nr <- whep::carve_cereal_bran(
    cbs_clean,
    method = "milling_rates",
    include_rice_bran = FALSE
  )
  bran_all <- carved_all |>
    dplyr::filter(
      .data$item_cbs_code == 2111L,
      .data$element == "production"
    ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  bran_nr <- carved_nr |>
    dplyr::filter(
      .data$item_cbs_code == 2111L,
      .data$element == "production"
    ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  testthat::expect_equal(
    bran_all$value,
    diag_m$implied_total_bran,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    bran_nr$value,
    diag_m$implied_non_rice_bran,
    tolerance = 1e-12
  )

  # Brans-only CBS has empty by_cereal attribute and populated existing_brans.
  cbs_bran_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025", 2111L,          "production", 25,
    2010L, "ESP-1800-2025", 2111L,          "feed",       20
  )
  diag_bo <- whep::diagnose_cereal_bran(cbs_bran_only)
  testthat::expect_equal(diag_bo$existing_brans_prod, 25)
  testthat::expect_equal(diag_bo$existing_brans_feed, 20)
  testthat::expect_equal(nrow(attr(diag_bo, "by_cereal")), 0L)

  # 0-row faostat_brans and irrelevant-element-only faostat_brans succeed cleanly.
  fao_empty <- fao_multi[0L, ]
  fao_irrel <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025", 2600L,          "export", 100
  )
  testthat::expect_true(all(is.na(
    whep::diagnose_cereal_bran(
      cbs_clean,
      faostat_brans = fao_empty
    )$faostat_bran_prod
  )))
  testthat::expect_true(all(is.na(
    whep::diagnose_cereal_bran(
      cbs_clean,
      faostat_brans = fao_irrel
    )$faostat_bran_prod
  )))
})

testthat::test_that("bran_rates and faostat_brans edge validation, data.table new rows, and restricted provenance", {
  cbs <- .make_bran_cbs_fixture()

  # Malformed faostat_brans still aborts even when cbs has no cereal rows.
  cbs_no_cer <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025", 2531L,          "food",   400
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(cbs_no_cer, faostat_brans = "bad"),
    class = "whep_error_cereal_bran_input"
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(
      cbs,
      faostat_brans = tibble::tibble(
        year = 2010L,
        polity_code = "ESP-1800-2025"
      )
    ),
    class = "whep_error_cereal_bran_input"
  )
  testthat::expect_error(
    whep::diagnose_cereal_bran(
      cbs,
      faostat_brans = tibble::tibble(
        year = 2010L,
        element = "production",
        value = 100
      )
    ),
    class = "whep_error_cereal_bran_input"
  )

  # Malformed bran_rates edge cases abort with whep_error_cereal_bran_rates.
  bad_rates <- list(
    non_df = "rates",
    empty_df = tibble::tibble(
      item_cbs_code = integer(),
      bran_fraction = double()
    ),
    frac_code = tibble::tibble(item_cbs_code = 2511.5, bran_fraction = 0.2),
    na_code = tibble::tibble(item_cbs_code = NA_integer_, bran_fraction = 0.2),
    char_frac = tibble::tibble(item_cbs_code = 2511L, bran_fraction = "0.2"),
    neg_frac = tibble::tibble(item_cbs_code = 2511L, bran_fraction = -0.1),
    inf_frac = tibble::tibble(item_cbs_code = 2511L, bran_fraction = Inf)
  )
  purrr::iwalk(bad_rates, function(br, lbl) {
    testthat::expect_error(
      whep::diagnose_cereal_bran(cbs, bran_rates = br),
      class = "whep_error_cereal_bran_rates",
      label = lbl
    )
  })

  # Unknown item_cbs_code in custom bran_rates auto-labels as "Item <code>".
  cbs_unk <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025", 9999L,          "food",   200
  )
  custom_unk <- tibble::tibble(item_cbs_code = 9999L, bran_fraction = 0.15)
  diag_unk <- whep::diagnose_cereal_bran(cbs_unk, bran_rates = custom_unk)
  by_cer_unk <- attr(diag_unk, "by_cereal")
  testthat::expect_identical(by_cer_unk$item_cbs, "Item 9999")
  testthat::expect_identical(by_cer_unk$source_status, "user_supplied")
  testthat::expect_equal(by_cer_unk$implied_bran, 30, tolerance = 1e-12)

  # data.table inputs remain immutable when carving creates new rows and
  # during diagnose_cereal_bran().
  dt_new <- data.table::data.table(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "food",
    value = 1000
  )
  fao_dt <- data.table::data.table(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2600L,
    element = "production",
    unit = "t",
    value = 200
  )
  snap_dt <- serialize(list(dt_new, fao_dt), NULL)
  carved_dt <- whep::carve_cereal_bran(dt_new, method = "milling_rates")
  diag_dt <- whep::diagnose_cereal_bran(dt_new, faostat_brans = fao_dt)
  testthat::expect_identical(serialize(list(dt_new, fao_dt), NULL), snap_dt)
  testthat::expect_equal(nrow(carved_dt), 5L)
  testthat::expect_null(attr(carved_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(diag_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_null(
    attr(attr(diag_dt, "global_summary"), ".internal.selfref", exact = TRUE)
  )
  testthat::expect_null(
    attr(attr(diag_dt, "by_cereal"), ".internal.selfref", exact = TRUE)
  )

  # Restricted provenance propagates from faostat_brans and bran_rates even
  # when cbs is public (both populated and empty-cereal paths).
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  fao_res <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
      2010L, "ESP-1800-2025", 2600L,          "production", 200
    ),
    tag
  )
  rates_res <- whep::whep_carry_access(
    tibble::tibble(item_cbs_code = 2511L, bran_fraction = 0.18),
    tag
  )

  d_from_fao <- whep::diagnose_cereal_bran(cbs, faostat_brans = fao_res)
  d_emp_fao <- whep::diagnose_cereal_bran(cbs_no_cer, faostat_brans = fao_res)
  d_from_r <- whep::diagnose_cereal_bran(cbs, bran_rates = rates_res)
  c_from_r <- whep::carve_cereal_bran(
    cbs,
    method = "milling_rates",
    bran_rates = rates_res
  )
  c_none_r <- whep::carve_cereal_bran(
    cbs,
    method = "none",
    bran_rates = rates_res
  )
  c_zero_r <- whep::carve_cereal_bran(
    cbs_no_cer,
    method = "milling_rates",
    bran_rates = rates_res
  )
  for (tbl in list(
    d_from_fao,
    attr(d_from_fao, "global_summary"),
    attr(d_from_fao, "by_cereal"),
    d_emp_fao,
    attr(d_emp_fao, "global_summary"),
    attr(d_emp_fao, "by_cereal"),
    d_from_r,
    c_from_r,
    c_none_r,
    c_zero_r
  )) {
    testthat::expect_s3_class(tbl, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
  }
})

testthat::test_that("carve_cereal_bran rejects non-finite cereal/Brans values without producing NaN", {
  cbs_inf_food <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L, "ESP-1800-2025", 2511L,          "food",   Inf,
    2010L, "ESP-1800-2025", 2514L,          "food",   200
  )
  testthat::expect_error(
    whep::carve_cereal_bran(cbs_inf_food, method = "milling_rates"),
    class = "whep_error_cereal_bran_input"
  )

  cbs_ninf_proc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025", 2511L,          "food",       1000,
    2010L, "ESP-1800-2025", 2511L,          "processing", -Inf
  )
  testthat::expect_error(
    whep::carve_cereal_bran(cbs_ninf_proc, method = "milling_rates"),
    class = "whep_error_cereal_bran_input"
  )

  # Direct .bran_carve_deltas() also skips non-finite food rows cleanly.
  aff_dt <- data.table::data.table(
    year = c(2010L, 2010L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    .ic_int = c(2511L, 2514L),
    element = c("food", "food"),
    value = c(Inf, 200),
    .row_idx = c(1L, 2L)
  )
  rates <- whep::whep_coef_table("cereal_bran_rates")
  deltas <- whep:::.bran_carve_deltas(aff_dt, "polity_code", rates, TRUE)
  testthat::expect_identical(deltas$grain_sub[[".ic_int"]], 2514L)
  testthat::expect_equal(deltas$grain_sub[[".delta"]], 22, tolerance = 1e-12)
  testthat::expect_equal(deltas$bran_add[[".delta"]], 22, tolerance = 1e-12)
})

testthat::test_that("carve_cereal_bran handles list extra columns with NULL and vector elements", {
  cbs_lst <- tibble::tibble(
    year = c(2010L, 2010L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2511L, 2531L),
    element = c("food", "food"),
    value = c(1000, 400),
    meta_null = list(NULL, "keep"),
    meta_vec = list(1:3, list(a = 1))
  )
  testthat::expect_no_warning(
    carved <- whep::carve_cereal_bran(cbs_lst, method = "milling_rates")
  )
  testthat::expect_equal(nrow(carved), 6L)
  testthat::expect_true(is.list(carved$meta_null))
  testthat::expect_true(is.list(carved$meta_vec))
  testthat::expect_identical(carved$meta_null[1:2], list(NULL, "keep"))
  testthat::expect_identical(carved$meta_null[3:6], vector("list", 4L))
  testthat::expect_identical(carved$meta_vec[1:2], list(1:3, list(a = 1)))
  testthat::expect_identical(carved$meta_vec[3:6], vector("list", 4L))
  testthat::expect_equal(
    carved$value[carved$item_cbs_code == 2111L & carved$element == "feed"],
    180,
    tolerance = 1e-12
  )

  # Single-row NULL list column as data.table input stays unmutated.
  dt_lst <- data.table::data.table(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "food",
    value = 1000,
    meta = list(NULL)
  )
  snap <- serialize(dt_lst, NULL)
  testthat::expect_no_warning(
    carved_dt <- whep::carve_cereal_bran(dt_lst, method = "milling_rates")
  )
  testthat::expect_identical(serialize(dt_lst, NULL), snap)
  testthat::expect_equal(nrow(carved_dt), 5L)
  testthat::expect_identical(carved_dt$meta, vector("list", 5L))
})

testthat::test_that("carve_cereal_bran excludes NA-year cereal rows without fabricating NA-year rows", {
  cbs_na_yr <- tibble::tribble(
    ~year,       ~polity_code,    ~item_cbs_code, ~element, ~value,
    2010L,       "ESP-1800-2025", 2511L,          "food",   1000,
    NA_integer_, "ESP-1800-2025", 2511L,          "food",   9999
  )
  carved <- whep::carve_cereal_bran(cbs_na_yr, method = "milling_rates")

  na_rows <- carved[is.na(carved$year), ]
  testthat::expect_equal(nrow(na_rows), 1L)
  testthat::expect_identical(na_rows$element, "food")
  testthat::expect_equal(na_rows$value, 9999)

  yr_rows <- carved[!is.na(carved$year), ]
  testthat::expect_equal(
    yr_rows$value[yr_rows$item_cbs_code == 2511L & yr_rows$element == "food"],
    820,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    yr_rows$value[
      yr_rows$item_cbs_code == 2511L & yr_rows$element == "processing"
    ],
    180,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    yr_rows$value[
      yr_rows$item_cbs_code == 2111L & yr_rows$element == "production"
    ],
    whep::diagnose_cereal_bran(cbs_na_yr)$implied_total_bran,
    tolerance = 1e-12
  )

  # Only NA-year rows: returns unchanged without creating Brans/processing rows.
  only_na <- cbs_na_yr[2L, ]
  carved_only_na <- whep::carve_cereal_bran(only_na, method = "milling_rates")
  testthat::expect_equal(nrow(carved_only_na), 1L)
  testthat::expect_equal(carved_only_na$value, 9999)
  testthat::expect_identical(carved_only_na$method_cereal_bran, "milling_rates")
})
