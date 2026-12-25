testthat::test_that("get_live_animal_nutrients covers all items_full live animals", {
  tbl <- whep::get_live_animal_nutrients()
  live_ref <- whep::items_full |>
    dplyr::filter(.data$Cat_1 == "Live animals")

  testthat::expect_s3_class(tbl, "tbl_df")
  testthat::expect_equal(nrow(tbl), nrow(live_ref))
  testthat::expect_setequal(tbl$item_cbs, live_ref$item_cbs)
  testthat::expect_equal(anyDuplicated(tbl$item_cbs), 0L)
  testthat::expect_equal(anyDuplicated(tbl$item_cbs_code), 0L)

  joined <- tbl |>
    dplyr::inner_join(
      live_ref |>
        dplyr::select(item_cbs, ref_code = item_cbs_code),
      by = "item_cbs"
    )
  testthat::expect_equal(joined$item_cbs_code, joined$ref_code)

  sourced <- whep::get_live_animal_nutrients(include_unsourced = FALSE)
  testthat::expect_equal(nrow(sourced), 12L)
  testthat::expect_true(all(sourced$coverage_status == "sourced"))

  unsourced <- tbl |>
    dplyr::filter(.data$coverage_status == "unsourced")
  testthat::expect_equal(nrow(unsourced), 10L)
  testthat::expect_true(all(is.na(unsourced$n_kg_per_kg)))
  testthat::expect_true(all(is.na(unsourced$p_kg_per_kg)))
  testthat::expect_true(all(is.na(unsourced$k_kg_per_kg)))
  testthat::expect_true(all(is.na(unsourced$dm_kg_per_kg)))
  testthat::expect_true(all(is.na(unsourced$protein_kg_per_kg)))
  testthat::expect_true(all(is.na(unsourced$fat_kg_per_kg)))
  testthat::expect_true(all(is.na(unsourced$borrowed_from)))
  testthat::expect_true(all(is.na(unsourced$gut_contents_included)))
})

testthat::test_that("live-animal schema satisfies pointblank invariants", {
  testthat::skip_if_not_installed("pointblank")
  tbl <- whep::get_live_animal_nutrients()

  tbl |>
    pointblank::expect_col_exists(
      c(
        "item_cbs",
        "item_cbs_code",
        "n_kg_per_kg",
        "p_kg_per_kg",
        "k_kg_per_kg",
        "dm_kg_per_kg",
        "protein_kg_per_kg",
        "fat_kg_per_kg",
        "gut_contents_included",
        "coverage_status",
        "borrowed_from",
        "source",
        "source_table",
        "source_row",
        "source_url"
      )
    ) |>
    pointblank::expect_col_vals_not_null(
      c("item_cbs", "item_cbs_code", "coverage_status")
    ) |>
    pointblank::expect_col_vals_in_set(
      "coverage_status",
      c("sourced", "unsourced")
    )
})

testthat::test_that("sourced live-animal nutrients obey physical and audit invariants", {
  sourced <- whep::get_live_animal_nutrients(include_unsourced = FALSE)

  testthat::expect_true(
    all(sourced$n_kg_per_kg >= 0.015 & sourced$n_kg_per_kg <= 0.045)
  )
  testthat::expect_true(
    all(sourced$p_kg_per_kg >= 0.002 & sourced$p_kg_per_kg <= 0.015)
  )
  testthat::expect_true(
    all(sourced$k_kg_per_kg >= 0.001 & sourced$k_kg_per_kg <= 0.005)
  )

  testthat::expect_equal(sourced$n_kg_per_kg, sourced$raw_n_value / 1000)
  testthat::expect_equal(sourced$p_kg_per_kg, sourced$raw_p_value / 1000)
  testthat::expect_equal(sourced$k_kg_per_kg, sourced$raw_k_value / 1000)
  testthat::expect_true(all(sourced$raw_mineral_unit == "g/kg live weight"))

  both_np <- sourced |>
    dplyr::filter(!is.na(.data$protein_kg_per_kg) & !is.na(.data$n_kg_per_kg))
  testthat::expect_gte(nrow(both_np), 1L)
  testthat::expect_equal(
    both_np$protein_kg_per_kg,
    6.25 * both_np$n_kg_per_kg,
    tolerance = 0.01
  )
  testthat::expect_equal(
    both_np$protein_kg_per_kg,
    both_np$raw_protein_value / 100
  )
  testthat::expect_equal(
    both_np$fat_kg_per_kg,
    both_np$raw_fat_value / 100
  )

  testthat::expect_true(all(!is.na(sourced$gut_contents_included)))
  testthat::expect_true(all(sourced$gut_contents_included))
  testthat::expect_true(all(!is.na(sourced$source) & nzchar(sourced$source)))
  testthat::expect_true(
    all(!is.na(sourced$source_table) & nzchar(sourced$source_table))
  )
  testthat::expect_true(
    all(!is.na(sourced$source_row) & nzchar(sourced$source_row))
  )
  testthat::expect_true(
    all(!is.na(sourced$source_url) & nzchar(sourced$source_url))
  )
  testthat::expect_true(all(sourced$ref_live_weight_kg > 0))
  testthat::expect_true(all(is.na(sourced$borrowed_from)))
})

testthat::test_that("Policy 18 leaves items_full live-animal Name_biomass untouched", {
  live_ref <- whep::items_full |>
    dplyr::filter(.data$Cat_1 == "Live animals")
  testthat::expect_true(
    all(is.na(live_ref$Name_biomass) | live_ref$Name_biomass == "")
  )
})

testthat::test_that("get_live_animal_nutrients filters and validates arguments", {
  sub <- whep::get_live_animal_nutrients(
    item_cbs = c("Cattle, dairy", "Pigs", "Buffaloes")
  )
  testthat::expect_equal(nrow(sub), 3L)
  testthat::expect_setequal(
    sub$item_cbs,
    c("Cattle, dairy", "Pigs", "Buffaloes")
  )

  sub_sourced <- whep::get_live_animal_nutrients(
    item_cbs = "Buffaloes",
    include_unsourced = FALSE
  )
  testthat::expect_equal(nrow(sub_sourced), 0L)
  testthat::expect_true("n_kg_per_kg" %in% names(sub_sourced))

  testthat::expect_error(
    whep::get_live_animal_nutrients(item_cbs = "Unicorns"),
    class = "whep_error_invalid_live_animal"
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(item_cbs = character()),
    class = "whep_error_invalid_live_animal"
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(item_cbs = c("Pigs", NA_character_)),
    class = "whep_error_invalid_live_animal"
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(item_cbs = 1049),
    class = "whep_error_invalid_live_animal"
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(include_unsourced = NA),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(include_unsourced = "yes"),
    class = "whep_error_invalid_argument"
  )
})

testthat::test_that("check_live_animal_n_retention computes exact mass balance and IPCC comparison", {
  res <- whep::check_live_animal_n_retention(
    weight_gain_kg = c(100, 2.5, 200, 100, 3.0),
    n_intake_kg = c(8.0, 0.24, 65.0, 30.0, 0.25),
    item_cbs = c(
      "Pigs",
      "Chickens, broilers",
      "Cattle, non-dairy",
      "Buffaloes",
      "Rabbits and hares"
    )
  )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), 5L)

  testthat::expect_equal(res$retained_n_kg[1], 2.5)
  testthat::expect_equal(res$implied_n_retention_frac[1], 2.5 / 8.0)
  testthat::expect_equal(res$ipcc_category[1], "Swine")
  testthat::expect_equal(res$ipcc_n_retention_frac[1], 0.30)
  testthat::expect_equal(res$retention_diff[1], 2.5 / 8.0 - 0.30)
  testthat::expect_equal(res$retention_ratio[1], (2.5 / 8.0) / 0.30)
  testthat::expect_false(res$exceeds_intake[1])

  testthat::expect_equal(res$retained_n_kg[2], 2.5 * 0.0283)
  testthat::expect_equal(res$implied_n_retention_frac[2], (2.5 * 0.0283) / 0.24)
  testthat::expect_equal(res$ipcc_category[2], "Poultry")
  testthat::expect_equal(res$ipcc_n_retention_frac[2], 0.30)
  testthat::expect_false(res$exceeds_intake[2])

  testthat::expect_equal(res$retained_n_kg[3], 4.5)
  testthat::expect_equal(res$ipcc_category[3], "Other Cattle")
  testthat::expect_equal(res$ipcc_n_retention_frac[3], 0.07)

  testthat::expect_true(is.na(res$n_kg_per_kg[4]))
  testthat::expect_true(is.na(res$retained_n_kg[4]))
  testthat::expect_true(is.na(res$implied_n_retention_frac[4]))
  testthat::expect_true(is.na(res$retention_diff[4]))
  testthat::expect_true(is.na(res$retention_ratio[4]))
  testthat::expect_true(is.na(res$exceeds_intake[4]))
  testthat::expect_equal(res$ipcc_category[4], "Buffalo")
  testthat::expect_equal(res$ipcc_n_retention_frac[4], 0.20)
  testthat::expect_equal(res$coverage_status[4], "unsourced")

  testthat::expect_equal(res$retained_n_kg[5], 3.0 * 0.0283)
  testthat::expect_equal(res$implied_n_retention_frac[5], (3.0 * 0.0283) / 0.25)
  testthat::expect_true(is.na(res$ipcc_category[5]))
  testthat::expect_true(is.na(res$ipcc_n_retention_frac[5]))
  testthat::expect_true(is.na(res$retention_diff[5]))
  testthat::expect_true(is.na(res$retention_ratio[5]))
  testthat::expect_false(res$exceeds_intake[5])
})

testthat::test_that("check_live_animal_n_retention handles boundary, empty, and override cases", {
  edge <- whep::check_live_animal_n_retention(
    weight_gain_kg = c(0, 10, 100),
    n_intake_kg = c(0, 0, 1),
    item_cbs = "Pigs"
  )
  testthat::expect_equal(nrow(edge), 3L)
  testthat::expect_true(is.na(edge$implied_n_retention_frac[1]))
  testthat::expect_false(edge$exceeds_intake[1])
  testthat::expect_true(is.na(edge$implied_n_retention_frac[2]))
  testthat::expect_true(edge$exceeds_intake[2])
  testthat::expect_equal(edge$implied_n_retention_frac[3], 2.5)
  testthat::expect_true(edge$exceeds_intake[3])

  empty <- whep::check_live_animal_n_retention(
    weight_gain_kg = numeric(),
    n_intake_kg = numeric(),
    item_cbs = character()
  )
  testthat::expect_equal(nrow(empty), 0L)
  testthat::expect_equal(names(empty), names(edge))

  custom <- tibble::tribble(
    ~item_cbs, ~n_kg_per_kg,
    "Pigs",    0.030
  )
  over <- whep::check_live_animal_n_retention(
    weight_gain_kg = 50,
    n_intake_kg = 5,
    item_cbs = "Pigs",
    nutrients = custom
  )
  testthat::expect_equal(over$retained_n_kg, 1.5)
  testthat::expect_equal(over$implied_n_retention_frac, 0.30)
  testthat::expect_equal(over$retention_diff, 0)
})

testthat::test_that("check_live_animal_n_retention aborts on invalid inputs and overrides", {
  testthat::expect_error(
    whep::check_live_animal_n_retention(-1, 5, "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(10, -5, "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(Inf, 5, "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention("10", 5, "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(10, "5", "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(10, 5, 1049),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(c(1, 2), c(1, 2, 3), "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(10, 5, "Unicorns"),
    class = "whep_error_invalid_live_animal"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(
      10,
      5,
      "Pigs",
      nutrients = list(item_cbs = "Pigs", n_kg_per_kg = 0.025)
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(
      10,
      5,
      "Pigs",
      nutrients = tibble::tibble(item_cbs = "Pigs")
    ),
    class = "whep_error_missing_column"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(
      10,
      5,
      "Pigs",
      nutrients = tibble::tibble(item_cbs = "Pigs", n_kg_per_kg = "bad")
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(
      10,
      5,
      "Pigs",
      nutrients = tibble::tibble(
        item_cbs = c("Pigs", "Pigs"),
        n_kg_per_kg = c(0.025, 0.026)
      )
    ),
    class = "whep_error_invalid_argument"
  )
})

testthat::test_that("internal live-animal schema validator catches drift", {
  base_tbl <- whep::get_live_animal_nutrients()

  testthat::expect_error(
    whep:::.validate_live_animal_tbl(base_tbl[-1L, ]),
    class = "whep_error_live_animal_schema"
  )

  bad_code <- base_tbl
  bad_code$item_cbs_code[1L] <- 99999L
  testthat::expect_error(
    whep:::.validate_live_animal_tbl(bad_code),
    class = "whep_error_live_animal_schema"
  )

  bad_status <- base_tbl
  bad_status$coverage_status[1L] <- "borrowed"
  testthat::expect_error(
    whep:::.validate_live_animal_tbl(bad_status),
    class = "whep_error_live_animal_schema"
  )
})
