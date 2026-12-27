# Offline invariant and property tests for commodity processing
# (`R/cbs_processing.R`, `R/cbs_bran.R`, `R/reconcile_processing.R`, and
# `.processed_raw()` / `.correct_processed()` in `R/read_raw_inputs.R`) and
# food nutrient, protein-quality, energy-density, and nourishment helpers
# (`R/food_supply.R`, `R/protein_quality.R`, `R/protein_score.R`,
# `R/protein_requirement.R`, `R/nourishment_band.R`, `R/nourishment.R`).
#
# Every test is 100% offline: uses only packaged data (`whep::cb_processing`,
# `whep::biomass_coefs`, `whep::items_full`, `whep::whep_coef_table()`) and
# inline `tibble::tribble()` fixtures. Zero pins, zero network, zero rasters.

# ---- Shared offline fixtures -------------------------------------------------

.pni_proc_cbs <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2014L, "ESP-1800-2025", 2555L,          "processing", 800,
    2014L, "ESP-1800-2025", 2571L,          "production", 152,
    2014L, "ESP-1800-2025", 2590L,          "production", 624,
    2014L, "ESP-1800-2025", 2103L,          "production",  40,
    2015L, "ESP-1800-2025", 2555L,          "processing", 1000,
    2015L, "ESP-1800-2025", 2571L,          "production", 190,
    2015L, "ESP-1800-2025", 2590L,          "production", 780,
    2015L, "ESP-1800-2025", 2103L,          "production",  50,
    2015L, "ESP-1800-2025", 2536L,          "processing", 500,
    2015L, "ESP-1800-2025", 2537L,          "processing", 1000,
    2015L, "ESP-1800-2025", 2542L,          "production", 200,
    2015L, "ESP-1800-2025", 2544L,          "production",  60,
    2015L, "FRA-1919-2025", 2555L,          "processing", 400,
    2015L, "FRA-1919-2025", 2571L,          "production",  70,
    2015L, "FRA-1919-2025", 2590L,          "production", 320,
    2015L, "FRA-1919-2025", 2103L,          "production",  20,
    2015L, "FRA-1919-2025", 2537L,          "processing", 2000,
    2015L, "FRA-1919-2025", 2542L,          "production", 260,
    2015L, "FRA-1919-2025", 2544L,          "production", 110
  )
}

.pni_wide_soy_cbs <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import,
    ~stock_withdrawal, ~export, ~food, ~feed, ~seed, ~processing,
    ~other_uses, ~stock_addition, ~production_sd, ~food_sd, ~processing_sd,
    2015L, "ESP-1800-2025", 2555L,          1000,        0,
    0,                 0,       200,   0,     0,     800,
    0,           0,               30,             16,       160,
    2015L, "ESP-1800-2025", 2571L,           160,        0,
    0,                 0,       160,   0,     0,       0,
    0,           0,               10,             15,         0,
    2015L, "ESP-1800-2025", 2590L,           620,        0,
    0,                 0,       620,   0,     0,       0,
    0,           0,               20,             40,         0
  )
}

.pni_soy_coef <- function(
  coef_sd = 0,
  lo = c(0, 0),
  hi = c(Inf, Inf)
) {
  tibble::tibble(
    item_cbs_code_to_process = c(2555L, 2555L),
    item_cbs_code_processed = c(2571L, 2590L),
    conversion_factor = c(0.18, 0.79),
    coef_sd = rep(coef_sd, 2L),
    coef_lower = lo,
    coef_upper = hi
  )
}

.pni_bran_cbs <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2015L, "ESP-1800-2025", 2511L,          "production",      1200,
    2015L, "ESP-1800-2025", 2511L,          "domestic_supply", 1200,
    2015L, "ESP-1800-2025", 2511L,          "food",            1000,
    2015L, "ESP-1800-2025", 2511L,          "feed",             150,
    2015L, "ESP-1800-2025", 2511L,          "processing",        50,
    2015L, "ESP-1800-2025", 2514L,          "production",       600,
    2015L, "ESP-1800-2025", 2514L,          "domestic_supply",  600,
    2015L, "ESP-1800-2025", 2514L,          "food",             400,
    2015L, "ESP-1800-2025", 2514L,          "feed",             200,
    2015L, "ESP-1800-2025", 2807L,          "production",       670,
    2015L, "ESP-1800-2025", 2807L,          "domestic_supply",  670,
    2015L, "ESP-1800-2025", 2807L,          "food",             670,
    2015L, "ESP-1800-2025", 2111L,          "production",        25,
    2015L, "ESP-1800-2025", 2111L,          "domestic_supply",   25,
    2015L, "ESP-1800-2025", 2111L,          "feed",              25,
    2015L, "FRA-1919-2025", 2513L,          "production",       500,
    2015L, "FRA-1919-2025", 2513L,          "domestic_supply",  500,
    2015L, "FRA-1919-2025", 2513L,          "food",             200,
    2015L, "FRA-1919-2025", 2513L,          "processing",       300,
    2015L, "FRA-1919-2025", 2520L,          "production",       100,
    2015L, "FRA-1919-2025", 2520L,          "domestic_supply",  100,
    2015L, "FRA-1919-2025", 2520L,          "food",             100
  )
}

.pni_food_data <- function() {
  list(
    cbs_food = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~food_t,
      2015L, "ESP-1800-2025", 2511L,          1000,
      2015L, "ESP-1800-2025", 2514L,           500,
      2015L, "ESP-1800-2025", 2551L,           120,
      2015L, "ESP-1800-2025", 2807L,           300,
      2015L, "FRA-1919-2025", 2511L,           800,
      2015L, "FRA-1919-2025", 2848L,          1200
    ),
    population = tibble::tribble(
      ~year, ~polity_code,    ~population,
      2015L, "ESP-1800-2025", 10000,
      2015L, "FRA-1919-2025",  8000
    )
  )
}

.pni_fbs_raw_density <- function() {
  tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2501L,        511L,            2015L, 46000,
    203L,         2511L,        645L,            2015L, 95.0,
    203L,         2511L,        674L,            2015L, 24.2,
    203L,         2807L,        645L,            2015L, 10.0,
    203L,         2807L,        674L,            2015L,  2.0,
    68L,          2501L,        511L,            2015L, 64000,
    68L,          2511L,        645L,            2015L, 100.0,
    68L,          2511L,        674L,            2015L,  26.0
  )
}

.pni_protein_score_data <- function() {
  list(
    protein_supply = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
      2015L, "ESP-1800-2025", 2511L,          60.0,
      2015L, "ESP-1800-2025", 2549L,          25.0,
      2015L, "ESP-1800-2025", 2848L,          15.0,
      2015L, "FRA-1919-2025", 2511L,          40.0,
      2015L, "FRA-1919-2025", 2848L,          60.0
    ),
    digestibility = tibble::tribble(
      ~item_cbs_code, ~digestibility,
      2511L,          0.86,
      2549L,          0.78,
      2848L,          0.95
    ),
    amino_acids = tibble::tribble(
      ~item_cbs_code, ~amino_acid,  ~mg_per_g_protein,
      2511L,          "lysine",     25,
      2511L,          "saa",        38,
      2511L,          "threonine",  30,
      2511L,          "tryptophan", 11,
      2549L,          "lysine",     72,
      2549L,          "saa",        18,
      2549L,          "threonine",  42,
      2549L,          "tryptophan", 13,
      2848L,          "lysine",     80,
      2848L,          "saa",        32,
      2848L,          "threonine",  44,
      2848L,          "tryptophan", 14
    ),
    pattern = tibble::tribble(
      ~amino_acid,  ~mg_per_g_protein,
      "lysine",     45,
      "saa",        22,
      "threonine",  23,
      "tryptophan",  6
    )
  )
}

.pni_pop_age <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
    2015L, "ESP-1800-2025",  0L,         5L,       "m",  1200,
    2015L, "ESP-1800-2025",  0L,         5L,       "f",  1100,
    2015L, "ESP-1800-2025", 25L,         5L,       "m",  3800,
    2015L, "ESP-1800-2025", 25L,         5L,       "f",  3900,
    2015L, "FRA-1919-2025",  5L,         5L,       "m",  2000,
    2015L, "FRA-1919-2025",  5L,         5L,       "f",  2000,
    2015L, "FRA-1919-2025", 40L,         5L,       "m",  2000,
    2015L, "FRA-1919-2025", 40L,         5L,       "f",  2000
  )
}

.pni_band_data <- function() {
  list(
    requirement = tibble::tribble(
      ~year, ~polity_code,    ~requirement_g_cap_day, ~population,
      2015L, "ESP-1800-2025", 33.5,                   10000,
      2015L, "FRA-1919-2025", 31.0,                    8000
    ),
    requirement_safe = tibble::tribble(
      ~year, ~polity_code,    ~requirement_g_cap_day,
      2015L, "ESP-1800-2025", 41.5,
      2015L, "FRA-1919-2025", 38.5
    ),
    dispersion = tibble::tribble(
      ~year, ~polity_code,    ~sigma,
      2015L, "ESP-1800-2025", 0.24,
      2015L, "FRA-1919-2025", 0.28
    ),
    loss_wedge = tibble::tribble(
      ~year, ~polity_code,    ~omega,
      2015L, "ESP-1800-2025", 0.05,
      2015L, "FRA-1919-2025", 0.08
    ),
    quality = tibble::tribble(
      ~year, ~polity_code,    ~quality,
      2015L, "ESP-1800-2025", 0.88,
      2015L, "FRA-1919-2025", 0.84
    ),
    supply = tibble::tribble(
      ~year, ~polity_code,    ~protein_g_cap_day, ~population,
      2015L, "ESP-1800-2025", 82.0,               10000,
      2015L, "FRA-1919-2025", 68.0,                8000
    )
  )
}

# ---- 1. Extraction-rate bounds -----------------------------------------------

testthat::test_that("packaged extraction rates satisfy physical and structural bounds", {
  cb <- whep::cb_processing
  testthat::expect_gt(nrow(cb), 0L)

  pf <- cb$Product_fraction[!is.na(cb$Product_fraction)]
  vf <- cb$Value_fraction[!is.na(cb$Value_fraction)]
  testthat::expect_true(all(is.finite(pf) & pf > 0))
  testthat::expect_true(all(is.finite(vf) & vf > 0 & vf <= 1))

  # Only hydrated beverages and Oilcrops Oil, Other exceed 1.0 in Product_fraction
  above_one <- unique(cb$item_cbs[
    !is.na(cb$Product_fraction) & cb$Product_fraction > 1
  ])
  testthat::expect_setequal(
    above_one,
    c("Beer", "Beverages, Fermented", "Oilcrops Oil, Other")
  )

  # Oil + cake extraction sums for oilseeds never exceed 1.0 (dry co-products)
  oilseed_oil_cake <- cb |>
    dplyr::filter(
      .data$Required == 1,
      .data$ProcessedItem %in%
        c(
          "Coconuts - Incl Copra",
          "Cottonseed",
          "Groundnuts",
          "Palm kernels",
          "Rape and Mustardseed",
          "Sesame seed",
          "Soyabeans",
          "Sunflower seed"
        ),
      .data$item_cbs != "Soy hulls"
    ) |>
    dplyr::summarise(
      sum_pf = sum(.data$Product_fraction),
      max_pf = max(.data$Product_fraction),
      .by = "ProcessedItem"
    )
  testthat::expect_identical(nrow(oilseed_oil_cake), 8L)
  testthat::expect_true(all(
    oilseed_oil_cake$max_pf > 0 & oilseed_oil_cake$max_pf < 1
  ))
  testthat::expect_true(all(
    oilseed_oil_cake$sum_pf > 0 & oilseed_oil_cake$sum_pf <= 1
  ))

  # CBS Beer filter restricts Beer strictly to Barley and products + Hops
  cb_cbs <- whep:::.prepare_cb_processing_for_cbs(cb)
  testthat::expect_setequal(
    cb_cbs$ProcessedItem[cb_cbs$item_cbs == "Beer"],
    c("Barley and products", "Hops")
  )
  testthat::expect_identical(
    sum(cb_cbs$item_cbs != "Beer"),
    sum(cb$item_cbs != "Beer")
  )

  # Paddy-to-milled rice rate and cereal bran + flour extraction bounds
  rice_ext <- whep:::.rice_milled_extraction_rate()
  testthat::expect_true(is.finite(rice_ext) && rice_ext > 0 && rice_ext < 1)

  cbr <- whep::whep_coef_table("cereal_bran_rates")
  rated <- dplyr::filter(cbr, !is.na(.data$bran_fraction))
  testthat::expect_gt(nrow(rated), 0L)
  testthat::expect_true(all(rated$bran_fraction > 0 & rated$bran_fraction < 1))
  testthat::expect_true(all(
    rated$flour_fraction > 0 & rated$flour_fraction < 1
  ))
  testthat::expect_true(all(rated$bran_fraction + rated$flour_fraction <= 1))
})

testthat::test_that("processing solvers enforce extraction-rate and scaling bounds", {
  # 1. Bilinear reconciliation keeps adjusted extraction rates in [lower, upper]
  cbs_w <- .pni_wide_soy_cbs()
  cbs_w$production[2L] <- 230
  cbs_w$food[2L] <- 230
  coef_b <- .pni_soy_coef(
    coef_sd = 0.08,
    lo = c(0.15, 0.75),
    hi = c(0.21, 0.82)
  )
  rec <- whep::reconcile_processing_chain(
    cbs_w,
    coef_b,
    closure = "exact",
    max_outer_iter = 20L
  )
  cf_out <- attr(rec, "reconciled_coefs") |>
    dplyr::inner_join(
      coef_b,
      by = c("item_cbs_code_to_process", "item_cbs_code_processed")
    )
  testthat::expect_identical(nrow(cf_out), 2L)
  testthat::expect_true(all(is.finite(cf_out$final_conversion_factor)))
  testthat::expect_true(all(
    cf_out$final_conversion_factor >= cf_out$coef_lower - 1e-9
  ))
  testthat::expect_true(all(
    cf_out$final_conversion_factor <= cf_out$coef_upper + 1e-9
  ))

  # Out-of-bounds / negative / self-loop extraction rates abort
  testthat::expect_error(
    whep::reconcile_processing_chain(
      cbs_w,
      tibble::tibble(
        item_cbs_code_to_process = 2555L,
        item_cbs_code_processed = 2571L,
        conversion_factor = -0.1
      )
    )
  )
  testthat::expect_error(
    whep::reconcile_processing_chain(
      cbs_w,
      tibble::tibble(
        item_cbs_code_to_process = 2555L,
        item_cbs_code_processed = 2571L,
        conversion_factor = 0.30,
        coef_lower = 0.10,
        coef_upper = 0.25
      )
    )
  )
  testthat::expect_error(
    whep::reconcile_processing_chain(
      cbs_w,
      tibble::tibble(
        item_cbs_code_to_process = 2555L,
        item_cbs_code_processed = 2555L,
        conversion_factor = 0.5
      )
    )
  )

  # 2. Cereal bran rates outside [0, 1] abort with whep_error_cereal_bran_rates
  for (bad_frac in list(-0.01, 1.01, Inf, -Inf, "0.2")) {
    bad_rates <- tibble::tibble(item_cbs_code = 2511L, bran_fraction = bad_frac)
    testthat::expect_error(
      whep::carve_cereal_bran(
        .pni_bran_cbs(),
        method = "milling_rates",
        bran_rates = bad_rates
      ),
      class = "whep_error_cereal_bran_rates"
    )
    testthat::expect_error(
      whep::diagnose_cereal_bran(.pni_bran_cbs(), bran_rates = bad_rates),
      class = "whep_error_cereal_bran_rates"
    )
  }

  # 3. .correct_processed() clamps interpolated scaling to [0.2, 5.0], never Original
  proc_df <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs,       ~element,     ~value_proc,
    2010L, "Spain", "ESP",      "Soyabean Oil",  "production", 100,
    2011L, "Spain", "ESP",      "Soyabean Oil",  "production", 100,
    2010L, "Spain", "ESP",      "Groundnut Oil", "production", 100,
    2011L, "Spain", "ESP",      "Groundnut Oil", "production", 100
  )
  cbs_anchor <- tibble::tribble(
    ~year, ~area_code, ~item_cbs,       ~element,     ~value,
    2010L, "ESP",      "Soyabean Oil",  "production", 1000,
    2010L, "ESP",      "Groundnut Oil", "production",    5
  )
  corr <- whep:::.correct_processed(proc_df, cbs_anchor)
  oil_10 <- corr$scaling[corr$item_cbs == "Soyabean Oil" & corr$year == 2010L]
  oil_11 <- corr$scaling[corr$item_cbs == "Soyabean Oil" & corr$year == 2011L]
  gnt_10 <- corr$scaling[corr$item_cbs == "Groundnut Oil" & corr$year == 2010L]
  gnt_11 <- corr$scaling[corr$item_cbs == "Groundnut Oil" & corr$year == 2011L]
  testthat::expect_equal(oil_10, 10)
  testthat::expect_equal(oil_11, 5)
  testthat::expect_equal(gnt_10, 0.05)
  testthat::expect_equal(gnt_11, 0.2)
  testthat::expect_true(all(
    corr$value_final >= 0 & is.finite(corr$value_final)
  ))
})

# ---- 2. Mass balance on primary-to-processed splitting -----------------------

testthat::test_that("build_processing_coefs conserves multi-output and multi-input splitting", {
  testthat::skip_if_not_installed("pointblank")

  cbs <- .pni_proc_cbs()
  coefs <- whep::build_processing_coefs(
    cbs,
    start_year = 2014L,
    end_year = 2015L
  )
  testthat::expect_gt(nrow(coefs), 0L)

  pointblank::expect_col_vals_gte(coefs, "initial_conversion_factor", 0)
  pointblank::expect_col_vals_gte(coefs, "conversion_factor_scaling", 0)
  pointblank::expect_col_vals_gte(coefs, "final_conversion_factor", 0)
  pointblank::expect_col_vals_gte(coefs, "final_value_processed", 0)

  # Algebraic product identities on every single edge
  testthat::expect_equal(
    coefs$value_to_process * coefs$initial_conversion_factor,
    coefs$initial_value_processed,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    coefs$initial_conversion_factor * coefs$conversion_factor_scaling,
    coefs$final_conversion_factor,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    coefs$value_to_process * coefs$final_conversion_factor,
    coefs$final_value_processed,
    tolerance = 1e-10
  )

  # Sum over contributing primaries reproduces every observed processed product
  # (covers both 1-to-3 oilseed split AND 2-to-1 cane+beet -> sugar/molasses)
  obs_prod <- dplyr::filter(cbs, .data$element == "production")
  rebuilt <- coefs |>
    dplyr::summarise(
      rebuilt_prod = sum(.data$final_value_processed),
      .by = c("year", "polity_code", "item_cbs_code_processed")
    ) |>
    dplyr::inner_join(
      obs_prod,
      by = c(
        "year",
        "polity_code",
        "item_cbs_code_processed" = "item_cbs_code"
      )
    )
  testthat::expect_identical(nrow(rebuilt), nrow(obs_prod))
  testthat::expect_equal(rebuilt$rebuilt_prod, rebuilt$value, tolerance = 1e-10)
})

testthat::test_that("reconcile_processing_chain enforces exact supply-use and split mass balance", {
  cbs_w <- .pni_wide_soy_cbs()
  coef_s <- .pni_soy_coef()

  rec <- whep::reconcile_processing_chain(cbs_w, coef_s, closure = "exact")
  chk <- whep::check_supply_use_balance(rec, tol = 1e-6)

  testthat::expect_true(all(rec$converged))
  testthat::expect_true(all(chk$balanced))
  testthat::expect_true(all(chk$accounting_balanced))
  testthat::expect_lt(max(abs(rec$processing_discrepancy)), 1e-6)

  p_soy <- rec$processing[rec$item_cbs_code == 2555L]
  y_oil <- rec$production[rec$item_cbs_code == 2571L]
  y_cak <- rec$production[rec$item_cbs_code == 2590L]
  testthat::expect_equal(y_oil, 0.18 * p_soy, tolerance = 1e-6)
  testthat::expect_equal(y_cak, 0.79 * p_soy, tolerance = 1e-6)
  testthat::expect_equal(y_oil + y_cak, (0.18 + 0.79) * p_soy, tolerance = 1e-6)
  testthat::expect_lte(y_oil + y_cak, p_soy + 1e-8)
})

testthat::test_that("carve_cereal_bran conserves grain mass, bran balance, and rice milled basis", {
  cbs <- .pni_bran_cbs()
  non_rice <- c(2511L, 2513L, 2514L, 2520L)

  carved_nr <- whep::carve_cereal_bran(
    cbs,
    method = "milling_rates",
    include_rice_bran = FALSE
  )
  carved_all <- whep::carve_cereal_bran(
    cbs,
    method = "milling_rates",
    include_rice_bran = TRUE
  )

  # Per-cereal food + processing conservation and unchanged domestic_supply
  fp_before <- cbs |>
    dplyr::filter(
      .data$item_cbs_code %in% non_rice,
      .data$element %in% c("food", "processing")
    ) |>
    dplyr::summarise(
      total = sum(.data$value),
      .by = c("year", "polity_code", "item_cbs_code")
    )
  fp_after <- carved_nr |>
    dplyr::filter(
      .data$item_cbs_code %in% non_rice,
      .data$element %in% c("food", "processing")
    ) |>
    dplyr::summarise(
      total = sum(.data$value),
      .by = c("year", "polity_code", "item_cbs_code")
    )
  fp_cmp <- dplyr::inner_join(
    fp_before,
    fp_after,
    by = c("year", "polity_code", "item_cbs_code"),
    suffix = c("_pre", "_post")
  )
  testthat::expect_identical(nrow(fp_cmp), nrow(fp_before))
  testthat::expect_equal(fp_cmp$total_post, fp_cmp$total_pre, tolerance = 1e-12)

  # Per-polity food reduction equals Brans (2111) added production, DS, and feed
  food_delta <- dplyr::inner_join(
    cbs |>
      dplyr::filter(
        .data$item_cbs_code %in% non_rice,
        .data$element == "food"
      ) |>
      dplyr::summarise(pre = sum(.data$value), .by = c("year", "polity_code")),
    carved_nr |>
      dplyr::filter(
        .data$item_cbs_code %in% non_rice,
        .data$element == "food"
      ) |>
      dplyr::summarise(post = sum(.data$value), .by = c("year", "polity_code")),
    by = c("year", "polity_code")
  ) |>
    dplyr::mutate(carved_food = .data$pre - .data$post)

  for (el in c("production", "domestic_supply", "feed")) {
    pre_b <- cbs |>
      dplyr::filter(.data$item_cbs_code == 2111L, .data$element == el) |>
      dplyr::summarise(pre_b = sum(.data$value), .by = c("year", "polity_code"))
    post_b <- carved_nr |>
      dplyr::filter(.data$item_cbs_code == 2111L, .data$element == el) |>
      dplyr::summarise(
        post_b = sum(.data$value),
        .by = c("year", "polity_code")
      )
    cmp_b <- food_delta |>
      dplyr::left_join(pre_b, by = c("year", "polity_code")) |>
      dplyr::left_join(post_b, by = c("year", "polity_code")) |>
      dplyr::mutate(
        bran_add = dplyr::coalesce(.data$post_b, 0) -
          dplyr::coalesce(.data$pre_b, 0)
      )
    testthat::expect_equal(cmp_b$bran_add, cmp_b$carved_food, tolerance = 1e-12)
  }

  # Rice bran adds (milled / 0.67) * 0.08 = 80 t to ESP Brans without cutting rice food
  rice_pre <- cbs$value[cbs$item_cbs_code == 2807L & cbs$element == "food"]
  rice_post <- carved_all$value[
    carved_all$item_cbs_code == 2807L & carved_all$element == "food"
  ]
  testthat::expect_equal(rice_post, rice_pre)
  bran_diff <- carved_all$value[
    carved_all$polity_code == "ESP-1800-2025" &
      carved_all$item_cbs_code == 2111L &
      carved_all$element == "production"
  ] -
    carved_nr$value[
      carved_nr$polity_code == "ESP-1800-2025" &
        carved_nr$item_cbs_code == 2111L &
        carved_nr$element == "production"
    ]
  testthat::expect_equal(
    bran_diff,
    (rice_pre / whep:::.rice_milled_extraction_rate()) * 0.08,
    tolerance = 1e-12
  )

  # Supply-use accounting identity holds for every item-polity after carving
  for (df_chk in list(carved_nr, carved_all)) {
    wide_chk <- tidyr::pivot_wider(
      dplyr::select(
        df_chk,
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
    use_sum <- wide_chk$food + wide_chk$feed + wide_chk$processing
    testthat::expect_equal(
      wide_chk$domestic_supply,
      wide_chk$production,
      tolerance = 1e-12
    )
    testthat::expect_equal(wide_chk$domestic_supply, use_sum, tolerance = 1e-12)
  }
})

testthat::test_that("unmatched routing, reclassification, and round-2 balance conserve mass", {
  # 1. .cbs_redistribute_notprocessed() conserves mass across all 3 modes
  cbs_u <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,          ~source, ~value,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "production",      "FBS",   500,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "domestic_supply", "FBS",   400,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "food",            "FBS",   200,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "feed",            "FBS",    60,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "other_uses",      "FBS",    20,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "processing",      "FBS",   120,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "export",          "FBS",   100
  )
  no_proc <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    processed_item = character()
  )

  out_oth <- whep:::.cbs_redistribute_notprocessed(
    cbs_u,
    no_proc,
    unmatched_processing = "other_uses"
  )
  out_red <- whep:::.cbs_redistribute_notprocessed(
    cbs_u,
    no_proc,
    unmatched_processing = "redistribute"
  )
  out_keep <- whep:::.cbs_redistribute_notprocessed(
    cbs_u,
    no_proc,
    unmatched_processing = "processing"
  )

  # "other_uses": moves processing -> other_uses 1-to-1; food/feed/export/DS fixed
  testthat::expect_equal(
    out_oth$value[out_oth$element == "other_uses"],
    140,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_oth$value[out_oth$element == "domestic_supply"],
    400,
    tolerance = 1e-12
  )
  # "redistribute": DS + export == production (500) and all uses == DS
  ds_red <- out_red$value[out_red$element == "domestic_supply"]
  exp_red <- out_red$value[out_red$element == "export"]
  uses_red <- sum(
    out_red$value[out_red$element %in% c("food", "feed", "seed", "other_uses")]
  )
  testthat::expect_equal(ds_red + exp_red, 500, tolerance = 1e-12)
  testthat::expect_equal(uses_red, ds_red, tolerance = 1e-12)
  # "processing": leaves total mass and processing intact
  testthat::expect_equal(
    out_keep$value[out_keep$element == "processing"],
    120,
    tolerance = 1e-12
  )

  # 2. .cbs_reclassify_processing() strictly conserves processing + other_uses
  cb_glo <- tibble::tribble(
    ~year, ~ProcessedItem, ~item_cbs,       ~Product_fraction, ~Value_fraction,
    2015L, "Groundnuts",   "Groundnut Oil", 0.50,              1.0
  )
  cbs_rc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,       ~item_cbs_code, ~element,     ~source, ~value,
    2015L, "ESP-1800-2025", "Groundnuts",    2552L,          "processing", "FBS",   400,
    2015L, "ESP-1800-2025", "Groundnuts",    2552L,          "other_uses", "FBS",    50,
    2015L, "ESP-1800-2025", "Groundnut Oil", 2572L,          "production", "FBS",    30,
    2015L, "FRA-1919-2025", "Groundnuts",    2552L,          "processing", "FBS",   400,
    2015L, "FRA-1919-2025", "Groundnut Oil", 2572L,          "production", "FBS",    80
  )
  rc_out <- whep:::.cbs_reclassify_processing(cbs_rc, cb_glo)
  for (pol in c("ESP-1800-2025", "FRA-1919-2025")) {
    pre_sum <- sum(cbs_rc$value[
      cbs_rc$polity_code == pol &
        cbs_rc$item_cbs_code == 2552L &
        cbs_rc$element %in% c("processing", "other_uses")
    ])
    post_sum <- sum(rc_out$value[
      rc_out$polity_code == pol &
        rc_out$item_cbs_code == 2552L &
        rc_out$element %in% c("processing", "other_uses")
    ])
    testthat::expect_equal(post_sum, pre_sum, tolerance = 1e-12)
  }

  # 3. .build_new_processed_balance(): production == export + DS == export + uses
  proc_r2 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,      ~value_final,
    2015L, "ESP-1800-2025", "Soyabean Oil", 250,
    2015L, "FRA-1919-2025", "Soyabean Oil", 150
  )
  glob_r2 <- tibble::tribble(
    ~year, ~item_cbs,      ~element,     ~value,
    2015L, "Soyabean Oil", "production", 300,
    2015L, "Soyabean Oil", "import",     100,
    2015L, "Soyabean Oil", "export",     100,
    2015L, "Soyabean Oil", "food",       180,
    2015L, "Soyabean Oil", "feed",        30,
    2015L, "Soyabean Oil", "other_uses",  90
  )
  bal_r2 <- whep:::.build_new_processed_balance(proc_r2, glob_r2)
  testthat::expect_true(all(bal_r2$value >= 0))
  for (pol in c("ESP-1800-2025", "FRA-1919-2025")) {
    sub <- dplyr::filter(bal_r2, .data$polity_code == pol)
    prod_v <- sub$value[sub$element == "production"]
    exp_v <- sub$value[sub$element == "export"]
    ds_v <- sub$value[sub$element == "domestic_supply"]
    use_v <- sum(sub$value[sub$element %in% c("food", "feed", "other_uses")])
    testthat::expect_equal(prod_v - exp_v, ds_v, tolerance = 1e-12)
    testthat::expect_equal(use_v, ds_v, tolerance = 1e-12)
  }
})

# ---- 3. Non-negative nutrient totals & density/quality invariants ------------

testthat::test_that("packaged nutrition lookups are non-negative and respect basis ordering", {
  lk_ed <- whep:::.food_nutrition_lookup(
    whep::items_full,
    whep::biomass_coefs,
    "edible_portion",
    "fao_composition"
  )
  lk_wh <- whep:::.food_nutrition_lookup(
    whep::items_full,
    whep::biomass_coefs,
    "whole_commodity",
    "fao_composition"
  )
  lk_pn <- whep:::.food_nutrition_lookup(
    whep::items_full,
    whep::biomass_coefs,
    "product_nitrogen",
    "fao_composition"
  )

  for (lk in list(lk_ed, lk_wh, lk_pn)) {
    p_ok <- lk$protein_frac_kgfm[!is.na(lk$protein_frac_kgfm)]
    e_ok <- lk$energy_mj_kgfm[!is.na(lk$energy_mj_kgfm)]
    testthat::expect_gt(length(p_ok), 50L)
    testthat::expect_gt(length(e_ok), 50L)
    testthat::expect_true(all(is.finite(p_ok) & p_ok >= 0))
    testthat::expect_true(all(is.finite(e_ok) & e_ok >= 0))
  }

  # Every Edible_portion in biomass_coefs is <= 1, so edible_portion <= whole_commodity
  cmp <- dplyr::inner_join(
    lk_ed,
    lk_wh,
    by = c("item_cbs_code", "Name_biomass"),
    suffix = c("_ed", "_wh")
  )
  both <- !is.na(cmp$protein_frac_kgfm_ed) & !is.na(cmp$protein_frac_kgfm_wh)
  testthat::expect_true(
    all(
      cmp$protein_frac_kgfm_ed[both] <= cmp$protein_frac_kgfm_wh[both] + 1e-12
    )
  )
})

testthat::test_that("food supply totals are non-negative and conserve mass-to-per-capita", {
  testthat::skip_if_not_installed("pointblank")

  dat <- .pni_food_data()
  lk <- whep:::.food_nutrition_lookup(
    whep::items_full,
    whep::biomass_coefs,
    "edible_portion",
    "fao_composition"
  )

  for (basis in c("edible_portion", "whole_commodity", "product_nitrogen")) {
    out <- whep::build_food_supply(data = dat, protein_basis = basis)
    pointblank::expect_col_vals_gte(out, "protein_g_cap_day", 0)
    pointblank::expect_col_vals_gte(out, "energy_kcal_cap_day", 0)
    pointblank::expect_col_vals_gt(out, "population", 0)
    pointblank::expect_col_vals_gte(out, "food_item_count", 0L)
    testthat::expect_true(all(is.finite(out$protein_g_cap_day)))
    testthat::expect_true(all(is.finite(out$energy_kcal_cap_day)))
  }

  # Exact mass-to-per-capita conservation on default edible_portion basis
  out_ed <- whep::build_food_supply(
    data = dat,
    protein_basis = "edible_portion"
  )
  joined <- dplyr::left_join(dat$cbs_food, lk, by = "item_cbs_code")
  tot_prot_t <- sum(joined$food_t * joined$protein_frac_kgfm, na.rm = TRUE)
  tot_ener_mj <- sum(joined$food_t * 1000 * joined$energy_mj_kgfm, na.rm = TRUE)

  rec_prot_t <- sum(out_ed$protein_g_cap_day * out_ed$population * 365 / 1e6)
  rec_ener_mj <- sum(
    out_ed$energy_kcal_cap_day * 0.004184 * out_ed$population * 365
  )
  testthat::expect_equal(rec_prot_t, tot_prot_t, tolerance = 1e-10)
  testthat::expect_equal(rec_ener_mj, tot_ener_mj, tolerance = 1e-10)

  # Per-polity FBS density bounds [0, 1000] g/kg, rice extraction, & share in [0, 1]
  raw_ext <- dplyr::bind_rows(
    .pni_fbs_raw_density(),
    tibble::tribble(
      ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
      203L,         2514L,        645L,            2015L,   1.0,
      203L,         2514L,        674L,            2015L,   5.0,
      203L,         2515L,        645L,            2015L,  10.0,
      203L,         2515L,        674L,            2015L,  -1.0
    )
  )
  empty_raw <- raw_ext[0L, ]
  dens_milled <- whep::build_fbs_protein_density(
    years = 2015L,
    data = list(fbs_old = empty_raw, fbs_new = raw_ext),
    rice_basis = "milled"
  )
  dens_raw <- whep::build_fbs_protein_density(
    years = 2015L,
    data = list(fbs_old = empty_raw, fbs_new = raw_ext),
    rice_basis = "raw"
  )
  testthat::expect_true(
    all(
      is.finite(dens_milled$protein_g_kg_fm) &
        dens_milled$protein_g_kg_fm >= 0 &
        dens_milled$protein_g_kg_fm <= 1000
    )
  )
  # Impossible (> 1000 g/kg) and negative (< 0) rows dropped
  testthat::expect_false(any(c(2514L, 2515L) %in% dens_milled$item_cbs_code))
  # Milled rice density == raw paddy density / 0.67
  r_milled <- dens_milled$protein_g_kg_fm[dens_milled$item_cbs_code == 2807L]
  r_raw <- dens_raw$protein_g_kg_fm[dens_raw$item_cbs_code == 2807L]
  testthat::expect_equal(
    r_milled,
    r_raw / whep:::.rice_milled_extraction_rate(),
    tolerance = 1e-12
  )

  # fbs_polity shares stay in [0, 1] and protein >= 0
  dat_fbs <- c(dat, list(fbs_protein_density = dens_milled))
  out_fp <- whep::build_food_supply(
    data = dat_fbs,
    protein_basis = "fbs_polity"
  )
  testthat::expect_true(all(out_fp$protein_g_cap_day >= 0))
  testthat::expect_true(
    all(
      out_fp$fbs_protein_density_share >= 0 &
        out_fp$fbs_protein_density_share <= 1
    )
  )
})

testthat::test_that("protein quality, PDCAAS concavity, requirement, and band invariants hold", {
  # 1. Tier 2 PDCAAS: 0 <= quality <= digestibility <= 1 and Jensen concavity
  ps_dat <- .pni_protein_score_data()
  mix_sc <- whep::build_protein_score(data = ps_dat)
  testthat::expect_true(all(mix_sc$quality >= 0))
  testthat::expect_true(all(mix_sc$quality <= mix_sc$digestibility + 1e-12))
  testthat::expect_true(all(
    mix_sc$digestibility > 0 & mix_sc$digestibility <= 1
  ))
  testthat::expect_true(
    all(mix_sc$protein_scored_share >= 0 & mix_sc$protein_scored_share <= 1)
  )

  # Protein complementarity: aggregate PDCAAS >= protein-weighted mean of item PDCAAS
  esp_rows <- dplyr::filter(
    ps_dat$protein_supply,
    .data$polity_code == "ESP-1800-2025"
  )
  item_q <- vapply(
    seq_len(nrow(esp_rows)),
    function(i) {
      whep::build_protein_score(
        data = list(
          protein_supply = esp_rows[i, ],
          digestibility = ps_dat$digestibility,
          amino_acids = ps_dat$amino_acids,
          pattern = ps_dat$pattern
        )
      )$quality
    },
    numeric(1L)
  )
  w_mean_q <- sum(esp_rows$protein_t * item_q) / sum(esp_rows$protein_t)
  esp_mix_q <- mix_sc$quality[mix_sc$polity_code == "ESP-1800-2025"]
  # Strict inequality on complementary cereal + pulse + dairy blend
  testthat::expect_gt(esp_mix_q, w_mean_q)

  # 2. Tier 1a/1b protein quality: bounds [0, 1], low <= default <= high
  pq_low <- whep::build_protein_quality(
    data = list(protein_supply = ps_dat$protein_supply),
    method = "trs935_item",
    variant = "low"
  )
  pq_def <- whep::build_protein_quality(
    data = list(protein_supply = ps_dat$protein_supply),
    method = "trs935_item",
    variant = "default"
  )
  pq_hi <- whep::build_protein_quality(
    data = list(protein_supply = ps_dat$protein_supply),
    method = "trs935_item",
    variant = "high"
  )
  pq_shr <- whep::build_protein_quality(
    data = list(protein_supply = ps_dat$protein_supply),
    method = "digestibility_share"
  )
  testthat::expect_true(all(pq_low$quality <= pq_def$quality + 1e-12))
  testthat::expect_true(all(pq_def$quality <= pq_hi$quality + 1e-12))
  testthat::expect_true(all(pq_shr$quality >= 0.80 & pq_shr$quality <= 0.95))
  testthat::expect_true(
    all(pq_def$animal_protein_share >= 0 & pq_def$animal_protein_share <= 1)
  )
  testthat::expect_true(
    all(
      pq_def$protein_classified_share >= 0 &
        pq_def$protein_classified_share <= 1
    )
  )
  testthat::expect_true(
    all(pq_def$protein_measured_share >= 0 & pq_def$protein_measured_share <= 1)
  )

  # 3. Protein requirement: average <= safe, both > 0, population conserved
  pr_avg <- whep::build_protein_requirement(
    data = list(population_age = .pni_pop_age()),
    requirement = "average"
  )
  pr_saf <- whep::build_protein_requirement(
    data = list(population_age = .pni_pop_age()),
    requirement = "safe"
  )
  testthat::expect_true(all(pr_avg$requirement_g_cap_day > 0))
  testthat::expect_true(
    all(pr_avg$requirement_g_cap_day <= pr_saf$requirement_g_cap_day)
  )
  testthat::expect_equal(sum(pr_avg$population), sum(.pni_pop_age()$population))

  # 4. Nourishment band & normalization: non-negative, prevalence & quantile inversion
  b_dat <- .pni_band_data()
  band <- whep::build_nourishment_band(
    data = b_dat,
    shortfall = 0.025,
    ceiling = list(multiple = 2, share = 0.5)
  )
  testthat::expect_true(all(band$floor_g_cap_day > 0))
  testthat::expect_true(all(band$ceiling_g_cap_day > band$floor_g_cap_day))
  testthat::expect_true(
    all(
      band$prevalence_protein_deficit >= 0 &
        band$prevalence_protein_deficit <= 1
    )
  )
  testthat::expect_true(
    all(
      band$prevalence_protein_excess >= 0 & band$prevalence_protein_excess <= 1
    )
  )
  testthat::expect_true(
    all(band$people_under >= 0 & band$people_under <= b_dat$supply$population)
  )
  testthat::expect_true(
    all(band$people_over >= 0 & band$people_over <= b_dat$supply$population)
  )

  # Exact quantile inversion: supply == floor => deficit == shortfall;
  # supply == ceiling => excess == ceiling$share
  b_at_fl <- b_dat
  b_at_fl$supply$protein_g_cap_day <- band$floor_g_cap_day
  at_fl <- whep::build_nourishment_band(data = b_at_fl, shortfall = 0.025)
  testthat::expect_equal(
    at_fl$prevalence_protein_deficit,
    rep(0.025, nrow(at_fl)),
    tolerance = 1e-10
  )

  b_at_ce <- b_dat
  b_at_ce$supply$protein_g_cap_day <- band$ceiling_g_cap_day
  at_ce <- whep::build_nourishment_band(
    data = b_at_ce,
    ceiling = list(multiple = 2, share = 0.5)
  )
  testthat::expect_equal(
    at_ce$prevalence_protein_excess,
    rep(0.5, nrow(at_ce)),
    tolerance = 1e-10
  )

  # Normalization monotonicity and exact boundary classes using shipped bounds
  bounds <- whep:::.nourish_protein_bounds()
  fl <- bounds[["floor"]]
  ce <- bounds[["ceiling"]]
  grid_tbl <- tibble::tibble(
    protein_g_cap_day = c(0, fl / 2, fl, (fl + ce) / 2, ce, 2 * ce)
  )
  normed <- whep::normalize_nourishment(grid_tbl)
  testthat::expect_true(all(diff(normed$value_norm) > 0))
  testthat::expect_equal(normed$value_norm[c(1L, 3L, 5L)], c(0, 1, 2))
  testthat::expect_identical(
    normed$nourish,
    c("Under", "Under", "Adequate", "Adequate", "Over", "Over")
  )
})

# ---- 4. Zero-input closure ---------------------------------------------------

testthat::test_that("processing helpers close cleanly under zero inputs", {
  # 1. .processed_raw() with zero processing produces zero value_proc
  zero_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,   ~item_cbs_code, ~element,     ~value,
    2015L, "ESP-1800-2025", "Soyabeans", 2555L,          "processing", 0
  )
  raw_z <- whep:::.processed_raw(
    zero_in,
    whep:::.prepare_cb_processing_for_cbs(whep::cb_processing)
  )
  testthat::expect_gt(nrow(raw_z), 0L)
  testthat::expect_true(all(raw_z$value_proc == 0))

  # 2. build_processing_coefs() drops zero processing rows -> clean 0-row output
  cbs_z <- dplyr::mutate(.pni_proc_cbs(), value = 0)
  co_z <- whep::build_processing_coefs(
    cbs_z,
    start_year = 2015L,
    end_year = 2015L
  )
  testthat::expect_identical(nrow(co_z), 0L)

  # 3. carve_cereal_bran() and diagnose_cereal_bran() stay identically zero
  bran_z <- dplyr::mutate(.pni_bran_cbs(), value = 0)
  carved_z <- whep::carve_cereal_bran(
    bran_z,
    method = "milling_rates",
    include_rice_bran = TRUE
  )
  testthat::expect_true(all(carved_z$value == 0))
  diag_z <- whep::diagnose_cereal_bran(bran_z)
  testthat::expect_true(all(diag_z$implied_non_rice_bran == 0))
  testthat::expect_true(all(diag_z$implied_rice_bran == 0))
  testthat::expect_true(all(diag_z$implied_total_bran == 0))

  # 4. .cbs_redistribute_notprocessed() with zero processing is a no-op
  cbs_uz <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,          ~source, ~value,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "production",      "FBS",   100,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "domestic_supply", "FBS",   100,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "food",            "FBS",   100,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "processing",      "FBS",     0
  )
  no_proc <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    processed_item = character()
  )
  for (mode in c("other_uses", "processing", "redistribute")) {
    out_z <- whep:::.cbs_redistribute_notprocessed(
      cbs_uz,
      no_proc,
      unmatched_processing = mode
    )
    testthat::expect_equal(out_z$value[out_z$element == "food"], 100)
    testthat::expect_equal(out_z$value[out_z$element == "processing"], 0)
  }

  # 5. .build_new_processed_balance() with zero value_final stays zero
  proc_z <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Soyabean Oil",
    value_final = 0
  )
  glob_z <- tibble::tribble(
    ~year, ~item_cbs,      ~element,     ~value,
    2015L, "Soyabean Oil", "production", 100,
    2015L, "Soyabean Oil", "export",      20,
    2015L, "Soyabean Oil", "food",        80
  )
  bal_z <- whep:::.build_new_processed_balance(proc_z, glob_z)
  testthat::expect_true(all(bal_z$value == 0))

  # 6. reconcile_processing_chain() with all-zero quantities stays zero & converges
  wide_z <- dplyr::mutate(
    .pni_wide_soy_cbs(),
    production = 0,
    food = 0,
    processing = 0
  )
  rec_z <- whep::reconcile_processing_chain(
    wide_z,
    .pni_soy_coef(),
    closure = "exact"
  )
  testthat::expect_true(all(rec_z$converged))
  testthat::expect_true(all(rec_z$production == 0))
  testthat::expect_true(all(rec_z$food == 0))
  testthat::expect_true(all(rec_z$processing == 0))
  testthat::expect_true(all(rec_z$processing_discrepancy == 0))
})

testthat::test_that("nutrition and protein helpers close cleanly under zero inputs", {
  # 1. build_food_supply() with zero food_t gives exact 0 protein, 0 energy, 0 items
  dat_z <- .pni_food_data()
  dat_z$cbs_food$food_t <- 0
  for (basis in c("edible_portion", "whole_commodity", "product_nitrogen")) {
    out_z <- whep::build_food_supply(data = dat_z, protein_basis = basis)
    testthat::expect_true(all(out_z$protein_g_cap_day == 0))
    testthat::expect_true(all(out_z$energy_kcal_cap_day == 0))
    testthat::expect_true(all(out_z$food_item_count == 0L))
  }

  # Under fbs_polity with zero food_t: 0 protein and NA share (never NaN/Inf)
  dens <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    protein_g_kg_fm = 93.0
  )
  out_fpz <- whep::build_food_supply(
    data = c(dat_z, list(fbs_protein_density = dens)),
    protein_basis = "fbs_polity"
  )
  testthat::expect_true(all(out_fpz$protein_g_cap_day == 0))
  testthat::expect_true(all(is.na(out_fpz$fbs_protein_density_share)))
  testthat::expect_false(any(is.nan(out_fpz$fbs_protein_density_share)))

  # 2. build_fbs_protein_density(): zero protein -> 0; zero food -> dropped cleanly
  raw_z <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    203L,         2511L,        645L,            2015L, 50.0,
    203L,         2511L,        674L,            2015L,  0.0,
    203L,         2514L,        645L,            2015L,  0.0,
    203L,         2514L,        674L,            2015L,  0.0
  )
  d_z <- whep::build_fbs_protein_density(
    years = 2015L,
    data = list(fbs_old = raw_z[0L, ], fbs_new = raw_z)
  )
  testthat::expect_identical(d_z$item_cbs_code, 2511L)
  testthat::expect_equal(d_z$protein_g_kg_fm, 0)

  # 3. build_protein_quality() with zero protein_t gives NA (or 1 for "none"), no Inf/NaN
  sup_z <- dplyr::mutate(
    .pni_protein_score_data()$protein_supply,
    protein_t = 0
  )
  pq_z <- whep::build_protein_quality(
    data = list(protein_supply = sup_z),
    method = "trs935_item"
  )
  testthat::expect_true(all(is.na(pq_z$quality) & !is.nan(pq_z$quality)))
  testthat::expect_true(
    all(is.na(pq_z$animal_protein_share) & !is.nan(pq_z$animal_protein_share))
  )
  pq_none_z <- whep::build_protein_quality(
    data = list(protein_supply = sup_z),
    method = "none"
  )
  testthat::expect_true(all(pq_none_z$quality == 1))

  # 4. build_protein_score() with zero protein_t emits no Inf values
  ps_z_dat <- .pni_protein_score_data()
  ps_z_dat$protein_supply$protein_t <- 0
  ps_z <- whep::build_protein_score(data = ps_z_dat)
  testthat::expect_true(all(is.na(ps_z$digestibility)))
  testthat::expect_true(all(is.na(ps_z$quality)))
  testthat::expect_false(any(is.infinite(ps_z$amino_acid_score)))

  # 5. build_protein_requirement() with zero population gives 0 pop and NA ratios
  pop_z <- dplyr::mutate(.pni_pop_age(), population = 0)
  pr_z <- whep::build_protein_requirement(data = list(population_age = pop_z))
  testthat::expect_true(all(pr_z$population == 0))
  testthat::expect_true(all(is.na(pr_z$requirement_g_cap_day)))

  # 6. normalize_nourishment() at zero gives exact 0 and "Under"
  nz <- whep::normalize_nourishment(tibble::tibble(protein_g_cap_day = 0))
  testthat::expect_equal(nz$value_norm, 0)
  testthat::expect_identical(nz$nourish, "Under")
})

# ---- 5. Linearity and scale invariance under uniform scaling -----------------

testthat::test_that("processing helpers obey exact degree-1 and degree-0 scaling laws", {
  k <- 3.7

  # 1. build_processing_coefs(): quantities scale by k, conversion factors invariant
  cbs_base <- .pni_proc_cbs()
  cbs_scal <- dplyr::mutate(cbs_base, value = .data$value * k)
  co_1 <- whep::build_processing_coefs(
    cbs_base,
    start_year = 2014L,
    end_year = 2015L
  ) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$item_cbs_code_to_process,
      .data$item_cbs_code_processed
    )
  co_k <- whep::build_processing_coefs(
    cbs_scal,
    start_year = 2014L,
    end_year = 2015L
  ) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$item_cbs_code_to_process,
      .data$item_cbs_code_processed
    )
  testthat::expect_equal(
    co_k$initial_conversion_factor,
    co_1$initial_conversion_factor,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    co_k$conversion_factor_scaling,
    co_1$conversion_factor_scaling,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    co_k$final_conversion_factor,
    co_1$final_conversion_factor,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    co_k$value_to_process,
    k * co_1$value_to_process,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    co_k$final_value_processed,
    k * co_1$final_value_processed,
    tolerance = 1e-10
  )

  # 2. carve_cereal_bran() and diagnose_cereal_bran() scale linearly by k
  br_1 <- whep::carve_cereal_bran(
    .pni_bran_cbs(),
    method = "milling_rates",
    include_rice_bran = TRUE
  )
  br_k <- whep::carve_cereal_bran(
    dplyr::mutate(.pni_bran_cbs(), value = .data$value * k),
    method = "milling_rates",
    include_rice_bran = TRUE
  )
  testthat::expect_equal(br_k$value, k * br_1$value, tolerance = 1e-10)

  dg_1 <- whep::diagnose_cereal_bran(.pni_bran_cbs())
  dg_k <- whep::diagnose_cereal_bran(
    dplyr::mutate(.pni_bran_cbs(), value = .data$value * k)
  )
  testthat::expect_equal(
    dg_k$implied_total_bran,
    k * dg_1$implied_total_bran,
    tolerance = 1e-10
  )

  # 3. .cbs_redistribute_notprocessed() scales linearly across all modes
  cbs_u <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,          ~source, ~value,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "production",      "FBS",   500,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "domestic_supply", "FBS",   400,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "food",            "FBS",   200,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "feed",            "FBS",    80,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "processing",      "FBS",   120,
    2015L, "ESP-1800-2025", "Onions",  2602L,          "export",          "FBS",   100
  )
  no_proc <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    processed_item = character()
  )
  for (mode in c("other_uses", "processing", "redistribute")) {
    r1 <- whep:::.cbs_redistribute_notprocessed(
      cbs_u,
      no_proc,
      unmatched_processing = mode
    ) |>
      dplyr::arrange(.data$element)
    rk <- whep:::.cbs_redistribute_notprocessed(
      dplyr::mutate(cbs_u, value = .data$value * k),
      no_proc,
      unmatched_processing = mode
    ) |>
      dplyr::arrange(.data$element)
    testthat::expect_equal(rk$value, k * r1$value, tolerance = 1e-10)
  }

  # 4. .cbs_reclassify_processing() scales linearly by k
  cb_glo <- tibble::tribble(
    ~year, ~ProcessedItem, ~item_cbs,       ~Product_fraction, ~Value_fraction,
    2015L, "Groundnuts",   "Groundnut Oil", 0.50,              1.0
  )
  cbs_rc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,       ~item_cbs_code, ~element,     ~source, ~value,
    2015L, "ESP-1800-2025", "Groundnuts",    2552L,          "processing", "FBS",   400,
    2015L, "ESP-1800-2025", "Groundnut Oil", 2572L,          "production", "FBS",    30
  )
  rc_1 <- whep:::.cbs_reclassify_processing(cbs_rc, cb_glo) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
  rc_k <- whep:::.cbs_reclassify_processing(
    dplyr::mutate(cbs_rc, value = .data$value * k),
    cb_glo
  ) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
  testthat::expect_equal(rc_k$value, k * rc_1$value, tolerance = 1e-10)

  # 5. reconcile_processing_chain() scales linearly when quantities & SDs scale by k
  w1 <- .pni_wide_soy_cbs()
  wk <- dplyr::mutate(
    w1,
    dplyr::across(
      c(
        "production",
        "food",
        "processing",
        "production_sd",
        "food_sd",
        "processing_sd"
      ),
      \(x) x * k
    )
  )
  s1 <- whep::reconcile_processing_chain(
    w1,
    .pni_soy_coef(),
    closure = "exact",
    options = list(sd_floor = 0)
  )
  sk <- whep::reconcile_processing_chain(
    wk,
    .pni_soy_coef(),
    closure = "exact",
    options = list(sd_floor = 0)
  )
  testthat::expect_equal(sk$production, k * s1$production, tolerance = 1e-8)
  testthat::expect_equal(sk$food, k * s1$food, tolerance = 1e-8)
  testthat::expect_equal(sk$processing, k * s1$processing, tolerance = 1e-8)
})

testthat::test_that("nutrition and protein helpers obey exact homogeneity under scaling", {
  k <- 2.5

  # 1. build_food_supply(): linear in food_t, inverse in population, invariant in both
  dat <- .pni_food_data()
  dens <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    protein_g_kg_fm = 93.0
  )
  dat_all <- c(dat, list(fbs_protein_density = dens))

  for (basis in c(
    "edible_portion",
    "whole_commodity",
    "product_nitrogen",
    "fbs_polity"
  )) {
    base <- whep::build_food_supply(data = dat_all, protein_basis = basis) |>
      dplyr::arrange(.data$polity_code)

    dat_f <- dat_all
    dat_f$cbs_food <- dplyr::mutate(dat_f$cbs_food, food_t = .data$food_t * k)
    out_f <- whep::build_food_supply(data = dat_f, protein_basis = basis) |>
      dplyr::arrange(.data$polity_code)
    testthat::expect_equal(
      out_f$protein_g_cap_day,
      k * base$protein_g_cap_day,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      out_f$energy_kcal_cap_day,
      k * base$energy_kcal_cap_day,
      tolerance = 1e-10
    )
    testthat::expect_identical(out_f$food_item_count, base$food_item_count)

    dat_p <- dat_all
    dat_p$population <- dplyr::mutate(
      dat_p$population,
      population = .data$population * k
    )
    out_p <- whep::build_food_supply(data = dat_p, protein_basis = basis) |>
      dplyr::arrange(.data$polity_code)
    testthat::expect_equal(
      out_p$protein_g_cap_day,
      base$protein_g_cap_day / k,
      tolerance = 1e-10
    )

    dat_fp <- dat_f
    dat_fp$population <- dat_p$population
    out_fp <- whep::build_food_supply(data = dat_fp, protein_basis = basis) |>
      dplyr::arrange(.data$polity_code)
    testthat::expect_equal(
      out_fp$protein_g_cap_day,
      base$protein_g_cap_day,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      out_fp$energy_kcal_cap_day,
      base$energy_kcal_cap_day,
      tolerance = 1e-10
    )
  }

  # 2. build_fbs_protein_density(): invariant when food & protein both scale by k
  raw_1 <- .pni_fbs_raw_density()
  raw_k <- dplyr::mutate(
    raw_1,
    Value = dplyr::if_else(
      .data$`Element Code` == 511L,
      .data$Value,
      .data$Value * k
    )
  )
  d_1 <- whep::build_fbs_protein_density(
    years = 2015L,
    data = list(fbs_old = raw_1[0L, ], fbs_new = raw_1)
  )
  d_k <- whep::build_fbs_protein_density(
    years = 2015L,
    data = list(fbs_old = raw_k[0L, ], fbs_new = raw_k)
  )
  testthat::expect_equal(
    d_k$protein_g_kg_fm,
    d_1$protein_g_kg_fm,
    tolerance = 1e-12
  )

  # 3. build_protein_quality() and build_protein_score() are scale-invariant (degree 0)
  ps_1 <- .pni_protein_score_data()
  ps_k <- ps_1
  ps_k$protein_supply <- dplyr::mutate(
    ps_k$protein_supply,
    protein_t = .data$protein_t * k
  )
  for (meth in c("trs935_item", "digestibility_share", "none")) {
    q1 <- whep::build_protein_quality(
      data = list(protein_supply = ps_1$protein_supply),
      method = meth
    )
    qk <- whep::build_protein_quality(
      data = list(protein_supply = ps_k$protein_supply),
      method = meth
    )
    testthat::expect_equal(qk$quality, q1$quality, tolerance = 1e-12)
    testthat::expect_equal(
      qk$animal_protein_share,
      q1$animal_protein_share,
      tolerance = 1e-12
    )
  }
  sc_1 <- whep::build_protein_score(data = ps_1)
  sc_k <- whep::build_protein_score(data = ps_k)
  testthat::expect_equal(sc_k$quality, sc_1$quality, tolerance = 1e-12)
  testthat::expect_equal(
    sc_k$amino_acid_score,
    sc_1$amino_acid_score,
    tolerance = 1e-12
  )
  testthat::expect_identical(sc_k$limiting_amino_acid, sc_1$limiting_amino_acid)

  # 4. build_protein_requirement(): population scales by k, requirement & pattern invariant
  pa_1 <- .pni_pop_age()
  pa_k <- dplyr::mutate(pa_1, population = .data$population * k)
  r_1 <- whep::build_protein_requirement(data = list(population_age = pa_1))
  r_k <- whep::build_protein_requirement(data = list(population_age = pa_k))
  testthat::expect_equal(r_k$population, k * r_1$population, tolerance = 1e-10)
  testthat::expect_equal(
    r_k$requirement_g_cap_day,
    r_1$requirement_g_cap_day,
    tolerance = 1e-12
  )
  testthat::expect_equal(r_k$lysine_mg_g, r_1$lysine_mg_g, tolerance = 1e-12)

  # 5. build_nourishment_band() & normalize_nourishment(): joint scaling invariance
  bd_1 <- .pni_band_data()
  bd_k <- bd_1
  bd_k$requirement$requirement_g_cap_day <- bd_k$requirement$requirement_g_cap_day *
    k
  bd_k$requirement_safe$requirement_g_cap_day <-
    bd_k$requirement_safe$requirement_g_cap_day * k
  bd_k$supply$protein_g_cap_day <- bd_k$supply$protein_g_cap_day * k

  nb_1 <- whep::build_nourishment_band(data = bd_1)
  nb_k <- whep::build_nourishment_band(data = bd_k)
  testthat::expect_equal(
    nb_k$floor_g_cap_day,
    k * nb_1$floor_g_cap_day,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    nb_k$ceiling_g_cap_day,
    k * nb_1$ceiling_g_cap_day,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    nb_k$prevalence_protein_deficit,
    nb_1$prevalence_protein_deficit,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    nb_k$prevalence_protein_excess,
    nb_1$prevalence_protein_excess,
    tolerance = 1e-12
  )

  vals <- c(25, 62.1, 75, 85.05, 110)
  nn_1 <- whep::normalize_nourishment(
    tibble::tibble(protein_g_cap_day = vals),
    thresholds = c(floor = 62.1, ceiling = 85.05)
  )
  nn_k <- whep::normalize_nourishment(
    tibble::tibble(protein_g_cap_day = vals * k),
    thresholds = c(floor = 62.1 * k, ceiling = 85.05 * k)
  )
  testthat::expect_equal(nn_k$value_norm, nn_1$value_norm, tolerance = 1e-12)
  testthat::expect_identical(nn_k$nourish, nn_1$nourish)
})

# ---- 6. Missing-column and empty-input error / boundary paths ----------------

testthat::test_that("processing helpers handle empty inputs and abort on missing columns", {
  # Empty typed inputs return 0-row tibbles cleanly
  empty_cbs <- .pni_proc_cbs()[0L, ]
  co_e <- whep::build_processing_coefs(empty_cbs)
  testthat::expect_s3_class(co_e, "tbl_df")
  testthat::expect_identical(nrow(co_e), 0L)

  empty_bran <- .pni_bran_cbs()[0L, ]
  br_e <- whep::carve_cereal_bran(empty_bran, method = "milling_rates")
  dg_e <- whep::diagnose_cereal_bran(empty_bran)
  testthat::expect_identical(nrow(br_e), 0L)
  testthat::expect_true("method_cereal_bran" %in% names(br_e))
  testthat::expect_identical(nrow(dg_e), 0L)
  testthat::expect_identical(nrow(attr(dg_e, "global_summary")), 0L)
  testthat::expect_identical(nrow(attr(dg_e, "by_cereal")), 0L)

  empty_wide <- .pni_wide_soy_cbs()[0L, ]
  rc_e <- whep::reconcile_processing_chain(empty_wide, .pni_soy_coef())
  rd_e <- whep::diagnose_processing_reconcile(empty_wide, .pni_soy_coef())
  testthat::expect_identical(nrow(rc_e), 0L)
  testthat::expect_identical(nrow(rd_e$by_chain), 0L)

  # Empty coef_tbl runs cleanly as uncoupled reconciliation
  rc_nocf <- whep::reconcile_processing_chain(
    .pni_wide_soy_cbs(),
    .pni_soy_coef()[0L, ]
  )
  testthat::expect_identical(nrow(rc_nocf), nrow(.pni_wide_soy_cbs()))
  testthat::expect_true(all(rc_nocf$converged))

  # Missing territorial key in build_processing_coefs()
  testthat::expect_error(
    whep::build_processing_coefs(dplyr::select(
      .pni_proc_cbs(),
      -"polity_code"
    )),
    class = "whep_missing_polity_key"
  )

  # Missing required columns in carve_cereal_bran() and diagnose_cereal_bran()
  for (col in c("year", "polity_code", "item_cbs_code", "element", "value")) {
    bad_b <- dplyr::select(.pni_bran_cbs(), -dplyr::all_of(col))
    testthat::expect_error(
      whep::carve_cereal_bran(bad_b, method = "milling_rates"),
      class = "whep_error_cereal_bran_input"
    )
    testthat::expect_error(
      whep::diagnose_cereal_bran(bad_b),
      class = "whep_error_cereal_bran_input"
    )
  }

  # Empty or malformed bran_rates aborts with whep_error_cereal_bran_rates
  testthat::expect_error(
    whep::carve_cereal_bran(
      .pni_bran_cbs(),
      method = "milling_rates",
      bran_rates = tibble::tibble(
        item_cbs_code = integer(),
        bran_fraction = numeric()
      )
    ),
    class = "whep_error_cereal_bran_rates"
  )
  testthat::expect_error(
    whep::carve_cereal_bran(
      .pni_bran_cbs(),
      method = "milling_rates",
      bran_rates = tibble::tibble(item_cbs_code = 2511L)
    ),
    class = "whep_error_cereal_bran_rates"
  )

  # Missing columns in reconcile_processing_chain() cbs_tbl and coef_tbl
  testthat::expect_error(
    whep::reconcile_processing_chain(
      dplyr::select(.pni_wide_soy_cbs(), -"item_cbs_code"),
      .pni_soy_coef()
    )
  )
  testthat::expect_error(
    whep::reconcile_processing_chain(
      dplyr::select(
        .pni_wide_soy_cbs(),
        -"production",
        -"import",
        -"stock_withdrawal"
      ),
      .pni_soy_coef()
    )
  )
  testthat::expect_error(
    whep::reconcile_processing_chain(
      .pni_wide_soy_cbs(),
      dplyr::select(.pni_soy_coef(), -"conversion_factor")
    )
  )
  testthat::expect_error(
    whep::reconcile_processing_chain(
      .pni_wide_soy_cbs(),
      dplyr::select(.pni_soy_coef(), -"item_cbs_code_processed")
    )
  )
})

testthat::test_that("nutrition helpers handle empty inputs and abort on missing columns", {
  # 1. Empty inputs return typed 0-row tibbles across every nutrition function
  dat_e <- .pni_food_data()
  dat_e$cbs_food <- dat_e$cbs_food[0L, ]
  for (basis in c(
    "edible_portion",
    "whole_commodity",
    "product_nitrogen",
    "fbs_polity"
  )) {
    d_in <- if (basis == "fbs_polity") {
      c(
        dat_e,
        list(
          fbs_protein_density = tibble::tibble(
            year = integer(),
            polity_code = character(),
            item_cbs_code = integer(),
            protein_g_kg_fm = numeric()
          )
        )
      )
    } else {
      dat_e
    }
    fs_e <- whep::build_food_supply(data = d_in, protein_basis = basis)
    testthat::expect_s3_class(fs_e, "tbl_df")
    testthat::expect_identical(nrow(fs_e), 0L)
  }

  raw_e <- .pni_fbs_raw_density()[0L, ]
  fd_e <- whep::build_fbs_protein_density(
    data = list(fbs_old = raw_e, fbs_new = raw_e)
  )
  testthat::expect_identical(nrow(fd_e), 0L)

  ps_e <- .pni_protein_score_data()
  ps_e$protein_supply <- ps_e$protein_supply[0L, ]
  testthat::expect_identical(
    nrow(whep::build_protein_quality(
      data = list(protein_supply = ps_e$protein_supply)
    )),
    0L
  )
  testthat::expect_identical(nrow(whep::build_protein_score(data = ps_e)), 0L)
  testthat::expect_identical(
    nrow(whep::build_protein_requirement(
      data = list(population_age = .pni_pop_age()[0L, ])
    )),
    0L
  )

  bd_e <- lapply(.pni_band_data(), \(x) x[0L, ])
  testthat::expect_identical(
    nrow(whep::build_nourishment_band(data = bd_e)),
    0L
  )

  nn_e <- whep::normalize_nourishment(
    tibble::tibble(protein_g_cap_day = numeric())
  )
  testthat::expect_identical(nrow(nn_e), 0L)
  testthat::expect_true(all(c("value_norm", "nourish") %in% names(nn_e)))

  # 2. Missing columns in build_food_supply() abort cleanly
  dat <- .pni_food_data()
  for (col in c("year", "item_cbs_code", "food_t")) {
    bad <- dat
    bad$cbs_food <- dplyr::select(bad$cbs_food, -dplyr::all_of(col))
    testthat::expect_error(whep::build_food_supply(data = bad))
  }
  bad_pol <- dat
  bad_pol$cbs_food <- dplyr::select(bad_pol$cbs_food, -"polity_code")
  testthat::expect_error(
    whep::build_food_supply(data = bad_pol),
    class = "whep_missing_polity_key"
  )

  # Non-positive population denominator aborts with whep_food_invalid_population
  bad_pop <- dat
  bad_pop$population$population[1L] <- 0
  testthat::expect_error(
    whep::build_food_supply(data = bad_pop),
    class = "whep_food_invalid_population"
  )

  # non_fbs = "exclude" without fbs_coverage aborts loudly
  testthat::expect_error(
    whep::build_food_supply(data = dat, non_fbs = "exclude"),
    class = "whep_food_missing_fbs_coverage"
  )

  # Explicit fbs_protein_density matching zero food rows aborts (no silent fallback)
  bad_dens <- c(
    dat,
    list(
      fbs_protein_density = tibble::tibble(
        year = 1999L,
        polity_code = "ESP-1800-2025",
        item_cbs_code = 2511L,
        protein_g_kg_fm = 93.0
      )
    )
  )
  testthat::expect_error(
    whep::build_food_supply(data = bad_dens, protein_basis = "fbs_polity"),
    class = "whep_absent_input"
  )

  # 3. Missing columns / elements in build_fbs_protein_density()
  testthat::expect_error(
    whep::build_fbs_protein_density(
      data = list(
        fbs_old = raw_e,
        fbs_new = dplyr::select(.pni_fbs_raw_density(), -"Element Code")
      )
    )
  )
  no_el_raw <- dplyr::filter(
    .pni_fbs_raw_density(),
    .data$`Element Code` == 511L
  )
  testthat::expect_error(
    whep::build_fbs_protein_density(
      data = list(fbs_old = raw_e, fbs_new = no_el_raw)
    ),
    class = "whep_absent_input"
  )

  # 4. Missing columns & invalid inputs in protein_quality / score / requirement / band
  ps_d <- .pni_protein_score_data()
  testthat::expect_error(
    whep::build_protein_quality(
      data = list(
        protein_supply = dplyr::select(ps_d$protein_supply, -"protein_t")
      )
    )
  )
  bad_neg <- dplyr::mutate(ps_d$protein_supply, protein_t = -5)
  testthat::expect_error(
    whep::build_protein_quality(data = list(protein_supply = bad_neg)),
    class = "whep_pq_invalid_supply"
  )
  testthat::expect_error(
    whep::build_protein_score(
      data = list(
        protein_supply = ps_d$protein_supply,
        digestibility = dplyr::select(ps_d$digestibility, -"digestibility"),
        amino_acids = ps_d$amino_acids
      )
    )
  )
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(population_age = dplyr::select(.pni_pop_age(), -"age_span"))
    )
  )
  testthat::expect_error(
    whep::build_protein_requirement(
      data = list(
        population_age = dplyr::mutate(.pni_pop_age(), population = -1)
      )
    ),
    class = "whep_pr_invalid_population"
  )
  testthat::expect_error(
    whep::build_nourishment_band(
      data = list(
        requirement = .pni_band_data()$requirement,
        requirement_safe = .pni_band_data()$requirement_safe,
        dispersion = .pni_band_data()$dispersion
      )
    )
  )
  testthat::expect_error(
    whep::normalize_nourishment(
      tibble::tibble(protein_g_cap_day = 70),
      thresholds = c(low = 60, high = 80)
    )
  )
})
