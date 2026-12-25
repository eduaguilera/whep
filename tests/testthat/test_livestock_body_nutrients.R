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

testthat::test_that("body-nutrient mass fractions obey non-negativity, ordering, and idempotency", {
  all_tbl <- whep::get_live_animal_nutrients()
  repeat_tbl <- whep::get_live_animal_nutrients()

  testthat::expect_identical(all_tbl, repeat_tbl)
  testthat::expect_false(dplyr::is_grouped_df(all_tbl))
  testthat::expect_null(attr(all_tbl, ".internal.selfref"))

  sourced <- whep::get_live_animal_nutrients(include_unsourced = FALSE)
  testthat::expect_identical(
    sourced,
    dplyr::filter(all_tbl, .data$coverage_status == "sourced")
  )

  # Strict non-negativity, vertebrate N > P > K ordering, and mass-fraction < 1.
  testthat::expect_true(all(sourced$n_kg_per_kg > sourced$p_kg_per_kg))
  testthat::expect_true(all(sourced$p_kg_per_kg > sourced$k_kg_per_kg))
  testthat::expect_true(all(sourced$k_kg_per_kg > 0))
  mineral_sum <- sourced$n_kg_per_kg + sourced$p_kg_per_kg + sourced$k_kg_per_kg
  testthat::expect_true(all(mineral_sum > 0 & mineral_sum < 0.1))

  has_prox <- !is.na(sourced$protein_kg_per_kg) & !is.na(sourced$fat_kg_per_kg)
  testthat::expect_gte(sum(has_prox), 1L)
  prox_sum <- sourced$protein_kg_per_kg[has_prox] +
    sourced$fat_kg_per_kg[has_prox] +
    sourced$p_kg_per_kg[has_prox] +
    sourced$k_kg_per_kg[has_prox]
  testthat::expect_true(all(sourced$protein_kg_per_kg[has_prox] > 0))
  testthat::expect_true(all(sourced$fat_kg_per_kg[has_prox] > 0))
  testthat::expect_true(all(prox_sum > 0 & prox_sum < 1))

  # Duplicate item_cbs filter does not duplicate output rows.
  pig_one <- whep::get_live_animal_nutrients(item_cbs = "Pigs")
  pig_dup <- whep::get_live_animal_nutrients(item_cbs = c("Pigs", "Pigs"))
  testthat::expect_identical(pig_dup, pig_one)
  testthat::expect_equal(nrow(pig_one), 1L)

  # Single unsourced item retains 1 row when include_unsourced = TRUE.
  buf_one <- whep::get_live_animal_nutrients(item_cbs = "Buffaloes")
  testthat::expect_equal(nrow(buf_one), 1L)
  testthat::expect_identical(buf_one$coverage_status, "unsourced")

  # Additional argument-validation edge cases.
  testthat::expect_error(
    whep::get_live_animal_nutrients(include_unsourced = c(TRUE, FALSE)),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(include_unsourced = 1),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(item_cbs = ""),
    class = "whep_error_invalid_live_animal"
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(item_cbs = NA_character_),
    class = "whep_error_invalid_live_animal"
  )
})

testthat::test_that("check_live_animal_n_retention obeys linearity, scale invariance, and monotonicity", {
  species <- c(
    "Cattle, dairy",
    "Cattle, non-dairy",
    "Sheep",
    "Goats",
    "Pigs",
    "Chickens, broilers",
    "Rabbits and hares"
  )
  gains <- c(120, 200, 35, 30, 100, 2.5, 3.5)
  intakes <- c(40, 65, 9, 8, 8.5, 0.24, 0.30)

  base_res <- whep::check_live_animal_n_retention(gains, intakes, species)
  scale_k <- 3.5

  # Scaling weight_gain_kg alone scales retained N, implied fraction, and ratio.
  gain_scaled <- whep::check_live_animal_n_retention(
    gains * scale_k,
    intakes,
    species
  )
  testthat::expect_equal(
    gain_scaled$retained_n_kg,
    base_res$retained_n_kg * scale_k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    gain_scaled$implied_n_retention_frac,
    base_res$implied_n_retention_frac * scale_k,
    tolerance = 1e-12
  )
  has_ipcc <- !is.na(base_res$ipcc_n_retention_frac)
  testthat::expect_equal(
    gain_scaled$retention_ratio[has_ipcc],
    base_res$retention_ratio[has_ipcc] * scale_k,
    tolerance = 1e-12
  )

  # Joint scaling of gain and intake preserves fractions, diffs, ratios, flags.
  both_scaled <- whep::check_live_animal_n_retention(
    gains * scale_k,
    intakes * scale_k,
    species
  )
  testthat::expect_equal(
    both_scaled$retained_n_kg,
    base_res$retained_n_kg * scale_k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    both_scaled$implied_n_retention_frac,
    base_res$implied_n_retention_frac,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    both_scaled$retention_diff,
    base_res$retention_diff,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    both_scaled$retention_ratio,
    base_res$retention_ratio,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    both_scaled$exceeds_intake,
    base_res$exceeds_intake
  )

  # Additivity across cohorts for retained nitrogen.
  w1 <- c(40, 80, 15, 10, 45, 1.0, 1.5)
  w2 <- gains - w1
  r1 <- whep::check_live_animal_n_retention(w1, intakes, species)
  r2 <- whep::check_live_animal_n_retention(w2, intakes, species)
  testthat::expect_equal(
    r1$retained_n_kg + r2$retained_n_kg,
    base_res$retained_n_kg,
    tolerance = 1e-12
  )

  # Monotonicity in gain (increasing) and intake (decreasing).
  g_grid <- c(10, 50, 100, 200)
  mono_g <- whep::check_live_animal_n_retention(g_grid, 10, "Pigs")
  testthat::expect_true(all(diff(mono_g$retained_n_kg) > 0))
  testthat::expect_true(all(diff(mono_g$implied_n_retention_frac) > 0))
  testthat::expect_true(all(diff(mono_g$retention_diff) > 0))
  testthat::expect_true(all(diff(mono_g$retention_ratio) > 0))

  i_grid <- c(2, 5, 10, 25)
  mono_i <- whep::check_live_animal_n_retention(50, i_grid, "Pigs")
  testthat::expect_true(all(diff(mono_i$implied_n_retention_frac) < 0))
  testthat::expect_true(all(diff(mono_i$retention_diff) < 0))
  testthat::expect_true(all(diff(mono_i$retention_ratio) < 0))

  # Exact boundary retained_n_kg == n_intake_kg does NOT flag exceeds_intake.
  exact_eq <- whep::check_live_animal_n_retention(100, 2.5, "Pigs")
  testthat::expect_equal(exact_eq$retained_n_kg, 2.5, tolerance = 1e-12)
  testthat::expect_equal(
    exact_eq$implied_n_retention_frac,
    1,
    tolerance = 1e-12
  )
  testthat::expect_false(exact_eq$exceeds_intake)
})

testthat::test_that("check_live_animal_n_retention covers all 22 items, NA propagation, and overrides", {
  all_items <- whep::get_live_animal_nutrients()$item_cbs
  res_all <- whep::check_live_animal_n_retention(
    weight_gain_kg = rep(10, length(all_items)),
    n_intake_kg = rep(1, length(all_items)),
    item_cbs = all_items
  )
  testthat::expect_equal(nrow(res_all), 22L)
  sourced_mask <- res_all$coverage_status == "sourced"
  testthat::expect_equal(sum(sourced_mask), 12L)
  testthat::expect_true(all(res_all$retained_n_kg[sourced_mask] > 0))
  testthat::expect_true(all(is.na(res_all$retained_n_kg[!sourced_mask])))
  testthat::expect_equal(
    res_all$retained_n_kg[sourced_mask],
    res_all$n_intake_kg[sourced_mask] *
      res_all$implied_n_retention_frac[sourced_mask],
    tolerance = 1e-12
  )
  testthat::expect_identical(
    res_all$exceeds_intake[sourced_mask],
    res_all$implied_n_retention_frac[sourced_mask] > 1
  )

  # Every entry in .live_animal_ipcc_map resolves in both nutrient & IPCC tables.
  ipcc_map <- whep:::.live_animal_ipcc_map()
  testthat::expect_true(all(ipcc_map$item_cbs %in% all_items))
  testthat::expect_true(
    all(ipcc_map$ipcc_category %in% whep::ipcc_tier2_n_retention$category)
  )
  mapped_rows <- dplyr::filter(res_all, .data$item_cbs %in% ipcc_map$item_cbs)
  testthat::expect_true(
    all(
      !is.na(mapped_rows$ipcc_n_retention_frac) &
        mapped_rows$ipcc_n_retention_frac > 0 &
        mapped_rows$ipcc_n_retention_frac < 1
    )
  )

  # NA propagation in each vector argument and scalar-with-empty recycling.
  na_res <- whep::check_live_animal_n_retention(
    weight_gain_kg = c(NA_real_, 100, 100),
    n_intake_kg = c(10, NA_real_, 10),
    item_cbs = c("Pigs", "Pigs", NA_character_)
  )
  testthat::expect_true(is.na(na_res$retained_n_kg[1L]))
  testthat::expect_true(is.na(na_res$exceeds_intake[1L]))
  testthat::expect_equal(na_res$retained_n_kg[2L], 2.5)
  testthat::expect_true(is.na(na_res$implied_n_retention_frac[2L]))
  testthat::expect_true(is.na(na_res$exceeds_intake[2L]))
  testthat::expect_true(is.na(na_res$retained_n_kg[3L]))
  testthat::expect_true(is.na(na_res$ipcc_category[3L]))

  zero_recycled <- whep::check_live_animal_n_retention(
    weight_gain_kg = numeric(),
    n_intake_kg = 10,
    item_cbs = "Pigs"
  )
  testthat::expect_equal(nrow(zero_recycled), 0L)
  testthat::expect_identical(names(zero_recycled), names(na_res))

  # Additional -Inf / Inf abort branches.
  testthat::expect_error(
    whep::check_live_animal_n_retention(-Inf, 5, "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(10, Inf, "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(10, -Inf, "Pigs"),
    class = "whep_error_invalid_argument"
  )

  # Override with extra columns drops extras; zero N gives 0 retained; empty
  # override aborts on non-empty input.
  extra_ov <- tibble::tibble(
    item_cbs = "Pigs",
    n_kg_per_kg = 0,
    extra_col = "drop_me"
  )
  zero_n <- whep::check_live_animal_n_retention(
    50,
    5,
    "Pigs",
    nutrients = extra_ov
  )
  testthat::expect_false("extra_col" %in% names(zero_n))
  testthat::expect_equal(zero_n$retained_n_kg, 0)
  testthat::expect_equal(zero_n$implied_n_retention_frac, 0)
  testthat::expect_false(zero_n$exceeds_intake)

  empty_ov <- tibble::tibble(item_cbs = character(), n_kg_per_kg = double())
  testthat::expect_equal(
    nrow(whep::check_live_animal_n_retention(
      numeric(),
      numeric(),
      character(),
      nutrients = empty_ov
    )),
    0L
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(10, 5, "Pigs", nutrients = empty_ov),
    class = "whep_error_invalid_live_animal"
  )
})

testthat::test_that("get_live_animal_nutrients aborts when mocked CSV reader returns drifted table", {
  valid_tbl <- whep::get_live_animal_nutrients()

  testthat::local_mocked_bindings(
    .read_live_animal_coefs = function() valid_tbl[-1L, ]
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(),
    class = "whep_error_live_animal_schema"
  )

  bad_code_tbl <- valid_tbl
  bad_code_tbl$item_cbs_code[2L] <- -1L
  testthat::local_mocked_bindings(
    .read_live_animal_coefs = function() bad_code_tbl
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(),
    class = "whep_error_live_animal_schema"
  )

  bad_stat_tbl <- valid_tbl
  bad_stat_tbl$coverage_status[2L] <- "proxy"
  testthat::local_mocked_bindings(
    .read_live_animal_coefs = function() bad_stat_tbl
  )
  testthat::expect_error(
    whep::get_live_animal_nutrients(),
    class = "whep_error_live_animal_schema"
  )
})

testthat::test_that("check_live_animal_n_retention carries restricted provenance on all return paths", {
  nut_col <- tibble::tibble(
    item_cbs = "Pigs",
    n_kg_per_kg = 0.03,
    data_access = "restricted"
  )
  out_col <- whep::check_live_animal_n_retention(
    weight_gain_kg = 50,
    n_intake_kg = 5,
    item_cbs = "Pigs",
    nutrients = nut_col
  )
  testthat::expect_identical(whep::whep_data_access(out_col), "restricted")
  testthat::expect_s3_class(out_col, "whep_restricted_tbl")
  testthat::expect_false("data_access" %in% names(out_col))
  testthat::expect_error(
    whep::whep_assert_publishable(out_col),
    class = "whep_restricted_publish"
  )

  nut_marked <- whep::whep_carry_access(nut_col) |>
    dplyr::select(-"data_access")
  out_marked <- whep::check_live_animal_n_retention(
    weight_gain_kg = 50,
    n_intake_kg = 5,
    item_cbs = "Pigs",
    nutrients = nut_marked
  )
  testthat::expect_identical(whep::whep_data_access(out_marked), "restricted")
  testthat::expect_s3_class(out_marked, "whep_restricted_tbl")

  out_empty_col <- whep::check_live_animal_n_retention(
    weight_gain_kg = numeric(),
    n_intake_kg = numeric(),
    item_cbs = character(),
    nutrients = nut_col
  )
  testthat::expect_equal(nrow(out_empty_col), 0L)
  testthat::expect_identical(
    whep::whep_data_access(out_empty_col),
    "restricted"
  )
  testthat::expect_s3_class(out_empty_col, "whep_restricted_tbl")
  testthat::expect_error(
    whep::whep_assert_publishable(out_empty_col),
    class = "whep_restricted_publish"
  )

  out_empty_marked <- whep::check_live_animal_n_retention(
    weight_gain_kg = numeric(),
    n_intake_kg = numeric(),
    item_cbs = character(),
    nutrients = nut_marked
  )
  testthat::expect_equal(nrow(out_empty_marked), 0L)
  testthat::expect_identical(
    whep::whep_data_access(out_empty_marked),
    "restricted"
  )

  nut_dt_r <- data.table::data.table(
    item_cbs = "Pigs",
    n_kg_per_kg = 0.03,
    data_access = "restricted"
  ) |>
    whep::whep_carry_access()
  snap_dt <- serialize(nut_dt_r, NULL)
  out_dt_r <- whep::check_live_animal_n_retention(
    weight_gain_kg = 50,
    n_intake_kg = 5,
    item_cbs = "Pigs",
    nutrients = nut_dt_r
  )
  testthat::expect_identical(serialize(nut_dt_r, NULL), snap_dt)
  testthat::expect_identical(whep::whep_data_access(out_dt_r), "restricted")
  testthat::expect_s3_class(out_dt_r, "whep_restricted_tbl")
  testthat::expect_null(attr(out_dt_r, ".internal.selfref"))

  out_dt_empty <- whep::check_live_animal_n_retention(
    weight_gain_kg = numeric(),
    n_intake_kg = numeric(),
    item_cbs = character(),
    nutrients = nut_dt_r
  )
  testthat::expect_identical(whep::whep_data_access(out_dt_empty), "restricted")
  testthat::expect_null(attr(out_dt_empty, ".internal.selfref"))
})

testthat::test_that("check_live_animal_n_retention accepts data.frame and data.table overrides", {
  nut_tbl <- tibble::tibble(item_cbs = "Pigs", n_kg_per_kg = 0.03)
  ref <- whep::check_live_animal_n_retention(50, 5, "Pigs", nutrients = nut_tbl)

  nut_df <- data.frame(
    item_cbs = "Pigs",
    n_kg_per_kg = 0.03,
    stringsAsFactors = FALSE
  )
  out_df <- whep::check_live_animal_n_retention(
    50,
    5,
    "Pigs",
    nutrients = nut_df
  )
  testthat::expect_identical(out_df, ref)
  testthat::expect_s3_class(out_df, "tbl_df")

  nut_dt <- data.table::data.table(
    item_cbs = "Pigs",
    n_kg_per_kg = 0.03,
    extra_col = 1L
  )
  snap_dt <- serialize(nut_dt, NULL)
  out_dt <- whep::check_live_animal_n_retention(
    50,
    5,
    "Pigs",
    nutrients = nut_dt
  )
  testthat::expect_identical(serialize(nut_dt, NULL), snap_dt)
  testthat::expect_identical(out_dt, ref)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
})

testthat::test_that("check_live_animal_n_retention rejects NA override keys and never joins NA to NA", {
  nut_na <- tibble::tibble(
    item_cbs = c("Pigs", NA_character_),
    n_kg_per_kg = c(0.025, 0.05)
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(
      weight_gain_kg = 100,
      n_intake_kg = 10,
      item_cbs = NA_character_,
      nutrients = nut_na
    ),
    class = "whep_error_invalid_argument"
  )

  # Even if an internal nutrient table carried an NA key, join uses na_matches = "never".
  testthat::local_mocked_bindings(
    .prepare_nutrient_override = function(nutrients) {
      tibble::tibble(
        item_cbs = c("Pigs", NA_character_),
        item_cbs_code = c(1049L, 9999L),
        n_kg_per_kg = c(0.025, 0.05),
        coverage_status = c("sourced", "sourced"),
        gut_contents_included = c(TRUE, TRUE)
      )
    }
  )
  res_na <- whep::check_live_animal_n_retention(
    weight_gain_kg = c(100, 100),
    n_intake_kg = c(10, 10),
    item_cbs = c("Pigs", NA_character_)
  )
  testthat::expect_equal(res_na$retained_n_kg[1L], 2.5)
  testthat::expect_true(is.na(res_na$n_kg_per_kg[2L]))
  testthat::expect_true(is.na(res_na$retained_n_kg[2L]))
  testthat::expect_true(is.na(res_na$item_cbs_code[2L]))
})

testthat::test_that("check_live_animal_n_retention rejects NaN inputs and invalid nutrient overrides", {
  testthat::expect_error(
    whep::check_live_animal_n_retention(NaN, 5, "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(10, NaN, "Pigs"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_live_animal_n_retention(c(10, NaN), c(5, 5), c("Pigs", "Pigs")),
    class = "whep_error_invalid_argument"
  )

  for (bad_n in c(-0.01, 1.01, Inf, -Inf, NaN)) {
    testthat::expect_error(
      whep::check_live_animal_n_retention(
        10,
        5,
        "Pigs",
        nutrients = tibble::tibble(item_cbs = "Pigs", n_kg_per_kg = bad_n)
      ),
      class = "whep_error_invalid_argument"
    )
  }

  # Boundary values 0, 1, and genuine NA_real_ remain valid.
  bnd_nut <- tibble::tibble(
    item_cbs = c("Pigs", "Sheep", "Buffaloes"),
    n_kg_per_kg = c(0, 1, NA_real_)
  )
  res_bnd <- whep::check_live_animal_n_retention(
    weight_gain_kg = c(10, 10, 10),
    n_intake_kg = c(5, 5, 5),
    item_cbs = c("Pigs", "Sheep", "Buffaloes"),
    nutrients = bnd_nut
  )
  testthat::expect_equal(res_bnd$retained_n_kg[1:2], c(0, 10))
  testthat::expect_true(is.na(res_bnd$retained_n_kg[3L]))
})

testthat::test_that(".validate_live_animal_tbl rejects NA codes, duplicates, and extra rows", {
  base_tbl <- whep::get_live_animal_nutrients()

  na_code <- base_tbl
  na_code$item_cbs_code[1L] <- NA_integer_
  testthat::expect_error(
    whep:::.validate_live_animal_tbl(na_code),
    class = "whep_error_live_animal_schema"
  )

  dup_tbl <- dplyr::bind_rows(base_tbl, base_tbl[1L, ])
  testthat::expect_error(
    whep:::.validate_live_animal_tbl(dup_tbl),
    class = "whep_error_live_animal_schema"
  )

  extra_row <- base_tbl[1L, ]
  extra_row$item_cbs <- "Unicorns"
  extra_tbl <- dplyr::bind_rows(base_tbl, extra_row)
  testthat::expect_error(
    whep:::.validate_live_animal_tbl(extra_tbl),
    class = "whep_error_live_animal_schema"
  )

  na_item <- base_tbl[1L, ]
  na_item$item_cbs <- NA_character_
  testthat::expect_error(
    whep:::.validate_live_animal_tbl(dplyr::bind_rows(base_tbl, na_item)),
    class = "whep_error_live_animal_schema"
  )
})
