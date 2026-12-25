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
