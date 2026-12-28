# Offline tests for build_synthetic_n_products() and
# inst/extdata/coefs/fertiliser_product_n_content.csv (whep#1314).

testthat::test_that("fertiliser_product_n_content.csv matches FAO (2025) RFN defaults and MANNER vocabulary", {
  cw <- whep::whep_coef_table("fertiliser_product_n_content")
  req <- c(
    "product_code",
    "product_name",
    "manner_product",
    "n_content_fraction",
    "is_intermediate_feedstock",
    "source",
    "notes"
  )
  testthat::expect_true(all(req %in% names(cw)))
  testthat::expect_equal(nrow(cw), 23L)
  testthat::expect_false(anyNA(cw$product_code))
  testthat::expect_equal(nrow(cw), dplyr::n_distinct(cw$product_code))
  testthat::expect_false(anyNA(cw$is_intermediate_feedstock))
  testthat::expect_false(anyNA(cw$source))
  testthat::expect_false(anyNA(cw$notes))

  frac <- cw$n_content_fraction[!is.na(cw$n_content_fraction)]
  testthat::expect_true(all(frac >= 0 & frac <= 1))

  n_bearing <- dplyr::filter(
    cw,
    !is.na(.data$n_content_fraction),
    .data$n_content_fraction > 0
  )
  testthat::expect_equal(nrow(n_bearing), 14L)
  testthat::expect_true(
    all(n_bearing$manner_product %in% c("Urea", "AN", "CAN", "AS"))
  )

  # Spot-check primary-source FAO (2025) RFN p. 4 conversion factors.
  by_code <- stats::setNames(
    cw$n_content_fraction,
    as.character(cw$product_code)
  )
  testthat::expect_equal(by_code[["4001"]], 0.46)
  testthat::expect_equal(by_code[["4002"]], 0.21)
  testthat::expect_equal(by_code[["4003"]], 0.335)
  testthat::expect_equal(by_code[["4004"]], 0.26)
  testthat::expect_equal(by_code[["4005"]], 0.16)
  testthat::expect_equal(by_code[["4006"]], 0.32)
  testthat::expect_equal(by_code[["4007"]], 0.82)
  testthat::expect_equal(by_code[["4008"]], 0.20)
  testthat::expect_equal(by_code[["4021"]], 0.15)
  testthat::expect_equal(by_code[["4022"]], 0.18)
  testthat::expect_equal(by_code[["4023"]], 0.11)
  testthat::expect_equal(by_code[["4024"]], 0.20)
  testthat::expect_equal(by_code[["4025"]], 0.13)
  testthat::expect_equal(by_code[["4026"]], 0.20)
  testthat::expect_equal(by_code[["4011"]], 0)
  testthat::expect_true(is.na(by_code[["4030"]]))

  interm <- cw$product_code[cw$is_intermediate_feedstock]
  testthat::expect_setequal(interm, c(4007L, 4011L))
})

testthat::test_that("aggregates guard drops 55020 Melanesia (M49 540.03) without leaking into New Caledonia", {
  # Area 55020 "Melanesia (excluding intra-trade)" carries M49 '540.03, which
  # truncates to New Caledonia (M49 '540, FAOSTAT area_code 153).
  product_data <- tibble::tribble(
    ~`Area Code`, ~`Area Code (M49)`, ~Area,                                 ~`Item Code`, ~Element,           ~Year, ~Unit, ~Value,
    55020L,       "'540.03",          "Melanesia (excluding intra-trade)",   4001L,        "Import quantity",  2020L, "t",   80000,
    55020L,       "'540.03",          "Melanesia (excluding intra-trade)",   4001L,        "Agricultural Use", 2020L, "t",   50000,
    5000L,        "'001",             "World",                               4001L,        "Agricultural Use", 2020L, "t",   1e7,
    351L,         "'159",             "China",                               4001L,        "Agricultural Use", 2020L, "t",   2e7,
    420L,         "'202",             "Sub-Saharan Africa",                  4001L,        "Agricultural Use", 2020L, "t",   3e6,
    153L,         "'540",             "New Caledonia",                       4001L,        "Agricultural Use", 2020L, "t",   1000,
    153L,         "'540",             "New Caledonia",                       4003L,        "Agricultural Use", 2020L, "t",   1000
  )
  total_n <- tibble::tribble(
    ~`Area Code`, ~`Area Code (M49)`, ~Element,           ~Item,                         ~Year, ~Unit, ~Value,
    55020L,       "'540.03",          "Agricultural Use", "Nutrient nitrogen N (total)", 2020L, "t",   99999,
    153L,         "'540",             "Agricultural Use", "Nutrient nitrogen N (total)", 2020L, "t",   795
  )

  out <- whep::build_synthetic_n_products(product_data, total_n)
  audit <- attr(out, "audit_log")

  testthat::expect_equal(unique(out$polity_code), "NCL-1800-2025")
  testthat::expect_equal(nrow(out), 2L)
  urea_row <- dplyr::filter(out, .data$product_code == 4001L)
  an_row <- dplyr::filter(out, .data$product_code == 4003L)
  testthat::expect_equal(urea_row$n_unscaled_t, 460)
  testthat::expect_equal(an_row$n_unscaled_t, 335)
  testthat::expect_equal(sum(out$n_t), 795, tolerance = 1e-9)

  agg_log <- dplyr::filter(audit, .data$action == "dropped_aggregate")
  testthat::expect_true(55020L %in% agg_log$area_code)
  testthat::expect_true("'540.03" %in% agg_log$area_code_m49)
  testthat::expect_true(all(c(5000L, 351L, 420L) %in% agg_log$area_code))
  mel_log <- dplyr::filter(
    agg_log,
    .data$area_code == 55020L,
    .data$element == "imports"
  )
  testthat::expect_equal(mel_log$original_value, 80000)
  testthat::expect_equal(mel_log$unit, "t product")
})

testthat::test_that("non-integer M49 code is dropped even without area_code >= 5000", {
  product_data <- tibble::tribble(
    ~area_code, ~area_code_m49, ~product_code, ~element,           ~year, ~value,
    153L,       "'540.03",      4001L,         "Agricultural Use", 2020L, 50000,
    153L,       "'540",         4003L,         "Agricultural Use", 2020L, 1000
  )
  total_n <- tibble::tribble(
    ~polity_code,    ~year, ~total_n_t,
    "NCL-1800-2025", 2020L, 335
  )

  out <- whep::build_synthetic_n_products(product_data, total_n)
  testthat::expect_equal(out$product_code, 4003L)
  testthat::expect_equal(out$n_t, 335, tolerance = 1e-9)
  agg_log <- dplyr::filter(
    attr(out, "audit_log"),
    .data$action == "dropped_aggregate"
  )
  testthat::expect_equal(nrow(agg_log), 1L)
  testthat::expect_equal(agg_log$area_code_m49, "'540.03")
})

testthat::test_that("intermediates guard blocks Trinidad & Tobago anhydrous ammonia supply balance", {
  # Real 2022 FAOSTAT RFB magnitudes for Trinidad and Tobago (area_code 220):
  # Production 4,509,563 t, Import 14.72 t, Export 3,193,252.56 t -> apparent
  # 1,316,325.16 t (~1.08 Mt N), industrial feedstock rather than soil use.
  product_data <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element,           ~Year, ~Unit, ~Value,
    220L,         4007L,        "Production",       2022L, "t",   4509563,
    220L,         4007L,        "Import quantity",  2022L, "t",   14.72,
    220L,         4007L,        "Export quantity",  2022L, "t",   3193252.56,
    220L,         4001L,        "Agricultural Use", 2022L, "t",   4000
  )
  total_n <- tibble::tribble(
    ~`Area Code`, ~Year, ~total_n_t,
    220L,         2022L, 2000
  )

  out <- whep::build_synthetic_n_products(product_data, total_n)
  audit <- attr(out, "audit_log")

  testthat::expect_equal(out$polity_code, "TTO-1800-2025")
  testthat::expect_equal(out$product_code, 4001L)
  testthat::expect_equal(out$n_t, 2000, tolerance = 1e-9)
  testthat::expect_equal(out$product_share, 1)

  skip_log <- dplyr::filter(
    audit,
    .data$action == "skipped_intermediate_balance"
  )
  testthat::expect_equal(nrow(skip_log), 1L)
  testthat::expect_equal(skip_log$polity_code, "TTO-1800-2025")
  testthat::expect_equal(skip_log$product_code, 4007L)
  testthat::expect_equal(
    skip_log$original_value,
    4509563 + 14.72 - 3193252.56,
    tolerance = 1e-6
  )

  # Contrast: explicit allow_intermediate_balance = TRUE derives the balance.
  out_allow <- whep::build_synthetic_n_products(
    product_data,
    total_n,
    allow_intermediate_balance = TRUE
  )
  nh3_row <- dplyr::filter(out_allow, .data$product_code == 4007L)
  testthat::expect_equal(nrow(nh3_row), 1L)
  testthat::expect_equal(nh3_row$use_source, "apparent_balance_intermediate")
  testthat::expect_gt(nh3_row$n_unscaled_t, 1e6)
  testthat::expect_equal(sum(out_allow$n_t), 2000, tolerance = 1e-9)
})

testthat::test_that("directly reported anhydrous ammonia agricultural use is retained and finished products allow apparent balance", {
  product_data <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "USA-1959-2025", 2020L, 4007L,         "Agricultural Use", 10000,
    "ESP-1800-2025", 2020L, 4001L,         "Import quantity",  25000,
    "ESP-1800-2025", 2020L, 4001L,         "Export quantity",   5000
  )
  total_n <- tibble::tribble(
    ~polity_code,    ~year, ~total_n_t,
    "USA-1959-2025", 2020L,  8200,
    "ESP-1800-2025", 2020L,  9200
  )

  out <- whep::build_synthetic_n_products(product_data, total_n)
  usa <- dplyr::filter(out, .data$polity_code == "USA-1959-2025")
  esp <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")

  testthat::expect_equal(usa$product_code, 4007L)
  testthat::expect_equal(usa$use_source, "reported")
  testthat::expect_equal(usa$n_t, 8200, tolerance = 1e-9)

  testthat::expect_equal(esp$product_code, 4001L)
  testthat::expect_equal(esp$use_source, "apparent_balance")
  testthat::expect_equal(esp$n_unscaled_t, 20000 * 0.46)
  testthat::expect_equal(esp$n_t, 9200, tolerance = 1e-9)
})

testthat::test_that("dual-criterion spike filter flags Panama 2020 urea while sparing stable non-producing importers", {
  # Real Panama (area_code 166) 2020 urea spike: 14,729,439 t against 25,815 t
  # in 2021 and 36,974.54 t imports, paired with a valid NPK series.
  # Plus a stable non-producing importer (ESP) reporting 40 kt/yr with 0
  # domestic production and 5 kt/yr imports (fails supply test alone, must NOT
  # be flagged), and a genuine import-backed surge (FRA) (fails temporal test
  # alone, must NOT be flagged).
  product_data <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element,           ~Year, ~Unit, ~Value,
    166L,         4001L,        "Agricultural Use", 2020L, "t",   14729439,
    166L,         4001L,        "Import quantity",  2020L, "t",   36974.54,
    166L,         4021L,        "Agricultural Use", 2020L, "t",   10000,
    166L,         4001L,        "Agricultural Use", 2021L, "t",   25815,
    166L,         4001L,        "Import quantity",  2021L, "t",   32324.29,
    166L,         4021L,        "Agricultural Use", 2021L, "t",   10000,
    203L,         4003L,        "Agricultural Use", 2018L, "t",   40000,
    203L,         4003L,        "Production",       2018L, "t",   0,
    203L,         4003L,        "Import quantity",  2018L, "t",   5000,
    203L,         4003L,        "Agricultural Use", 2019L, "t",   42000,
    203L,         4003L,        "Production",       2019L, "t",   0,
    203L,         4003L,        "Import quantity",  2019L, "t",   5000,
    203L,         4003L,        "Agricultural Use", 2020L, "t",   39000,
    203L,         4003L,        "Production",       2020L, "t",   0,
    203L,         4003L,        "Import quantity",  2020L, "t",   5000,
    203L,         4003L,        "Agricultural Use", 2021L, "t",   41000,
    203L,         4003L,        "Production",       2021L, "t",   0,
    203L,         4003L,        "Import quantity",  2021L, "t",   5000,
    68L,          4001L,        "Agricultural Use", 2019L, "t",   10000,
    68L,          4001L,        "Import quantity",  2019L, "t",   10000,
    68L,          4001L,        "Agricultural Use", 2020L, "t",   40000,
    68L,          4001L,        "Import quantity",  2020L, "t",   40000,
    68L,          4001L,        "Agricultural Use", 2021L, "t",   10000,
    68L,          4001L,        "Import quantity",  2021L, "t",   10000
  )
  total_n <- tibble::tribble(
    ~`Area Code`, ~Year, ~total_n_t,
    166L,         2020L, 15000,
    166L,         2021L, 14000,
    203L,         2018L, 13400,
    203L,         2019L, 14070,
    203L,         2020L, 13065,
    203L,         2021L, 13735,
    68L,          2019L,  4600,
    68L,          2020L, 18400,
    68L,          2021L,  4600
  )

  out <- whep::build_synthetic_n_products(product_data, total_n)
  audit <- attr(out, "audit_log")

  pan20_urea <- dplyr::filter(
    out,
    .data$polity_code == "PAN-1979-2025",
    .data$year == 2020L,
    .data$product_code == 4001L
  )
  testthat::expect_true(pan20_urea$spike_flagged)
  testthat::expect_equal(pan20_urea$use_source, "spike_replaced_median")
  testthat::expect_equal(pan20_urea$n_original_t, 14729439 * 0.46)
  testthat::expect_equal(pan20_urea$n_unscaled_t, 25815 * 0.46)
  expected_urea_share <- (25815 * 0.46) / (25815 * 0.46 + 10000 * 0.15)
  testthat::expect_equal(
    pan20_urea$product_share,
    expected_urea_share,
    tolerance = 1e-12
  )

  pan21_urea <- dplyr::filter(
    out,
    .data$polity_code == "PAN-1979-2025",
    .data$year == 2021L,
    .data$product_code == 4001L
  )
  testthat::expect_false(pan21_urea$spike_flagged)
  testthat::expect_equal(pan21_urea$use_source, "reported")

  # Stable non-producing importer and import-backed surge must NOT be flagged.
  esp_rows <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")
  fra_rows <- dplyr::filter(out, .data$polity_code == "FRA-1962-2025")
  testthat::expect_false(any(esp_rows$spike_flagged))
  testthat::expect_false(any(fra_rows$spike_flagged))
  testthat::expect_true(all(esp_rows$use_source == "reported"))
  testthat::expect_true(all(fra_rows$use_source == "reported"))

  # Audit log records ONLY Panama 2020 urea with its original tonnage.
  spike_log <- dplyr::filter(audit, .data$action == "spike_flagged")
  testthat::expect_equal(nrow(spike_log), 1L)
  testthat::expect_equal(spike_log$polity_code, "PAN-1979-2025")
  testthat::expect_equal(spike_log$year, 2020L)
  testthat::expect_equal(spike_log$product_code, 4001L)
  testthat::expect_equal(spike_log$original_value, 14729439)
  testthat::expect_equal(spike_log$adjusted_value, 25815)
  testthat::expect_equal(spike_log$unit, "t product")
})

testthat::test_that("reconciliation conserves total_n_t within 1e-9 across scale-up, scale-down, exact, missing, and zero regimes", {
  product_data <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    # Scale UP: 10000*0.46 + 10000*0.335 = 7950 t N -> target 15900 (2x)
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 10000,
    "ESP-1800-2025", 2020L, 4003L,         "Agricultural Use", 10000,
    # Scale DOWN: 20000*0.46 + 20000*0.21 = 13400 t N -> target 6700 (0.5x)
    "FRA-1962-2025", 2020L, 4001L,         "Agricultural Use", 20000,
    "FRA-1962-2025", 2020L, 4002L,         "Agricultural Use", 20000,
    # Exact match: 10000*0.26 = 2600 t N -> target 2600 (1x)
    "DEU-1990-2025", 2020L, 4004L,         "Agricultural Use", 10000,
    # Non-N product only for ITA (4016 MOP has 0% N) -> should book other_synthetic
    "ITA-1947-2025", 2020L, 4016L,         "Agricultural Use", 50000,
    # Out-of-scope polity absent from total_n -> dropped and logged
    "PRT-1975-2025", 2020L, 4001L,         "Agricultural Use",  5000
  )
  total_n <- tibble::tribble(
    ~polity_code,    ~year, ~total_n_t,
    "ESP-1800-2025", 2020L, 15900,
    "FRA-1962-2025", 2020L,  6700,
    "DEU-1990-2025", 2020L,  2600,
    "ITA-1947-2025", 2020L,  4500,
    "NCL-1800-2025", 2020L,  1200,
    "TTO-1800-2025", 2020L,     0
  )

  out <- whep::build_synthetic_n_products(product_data, total_n)
  audit <- attr(out, "audit_log")

  # Conservation invariant across every (polity_code, year) in total_n.
  check <- out |>
    dplyr::summarise(
      sum_n_t = sum(.data$n_t),
      sum_share = sum(.data$product_share),
      .by = c("polity_code", "year")
    ) |>
    dplyr::full_join(total_n, by = c("polity_code", "year"))

  testthat::expect_equal(nrow(check), nrow(total_n))
  testthat::expect_lt(max(abs(check$sum_n_t - check$total_n_t)), 1e-9)
  pos_check <- dplyr::filter(check, .data$total_n_t > 0)
  testthat::expect_lt(max(abs(pos_check$sum_share - 1)), 1e-12)

  # Exact regime checks and preserved product shares.
  esp <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")
  testthat::expect_true(all(esp$reconciliation_status == "scaled_up"))
  testthat::expect_equal(esp$scale_factor, c(2, 2), tolerance = 1e-12)
  testthat::expect_equal(
    esp$product_share,
    esp$n_unscaled_t / sum(esp$n_unscaled_t),
    tolerance = 1e-12
  )

  fra <- dplyr::filter(out, .data$polity_code == "FRA-1962-2025")
  testthat::expect_true(all(fra$reconciliation_status == "scaled_down"))
  testthat::expect_equal(fra$scale_factor, c(0.5, 0.5), tolerance = 1e-12)

  deu <- dplyr::filter(out, .data$polity_code == "DEU-1990-2025")
  testthat::expect_equal(deu$reconciliation_status, "exact")
  testthat::expect_equal(deu$scale_factor, 1, tolerance = 1e-12)

  # Missing product detail and non-N-only polities book total_n_t as other_synthetic.
  for (pc in c("ITA-1947-2025", "NCL-1800-2025")) {
    row <- dplyr::filter(out, .data$polity_code == pc)
    testthat::expect_equal(nrow(row), 1L)
    testthat::expect_true(is.na(row$product_code))
    testthat::expect_equal(row$product_name, "other_synthetic")
    testthat::expect_equal(row$manner_product, "AN")
    testthat::expect_equal(row$reconciliation_status, "other_synthetic")
    testthat::expect_equal(row$product_share, 1)
  }

  tto <- dplyr::filter(out, .data$polity_code == "TTO-1800-2025")
  testthat::expect_equal(tto$n_t, 0)
  testthat::expect_equal(tto$reconciliation_status, "zero_total")

  # Audit log records scaled rows, other_synthetic residuals, and out-of-scope drops.
  testthat::expect_equal(
    nrow(dplyr::filter(audit, .data$action == "scaled_up")),
    2L
  )
  testthat::expect_equal(
    nrow(dplyr::filter(audit, .data$action == "scaled_down")),
    2L
  )
  testthat::expect_equal(
    nrow(dplyr::filter(audit, .data$action == "residual_other_synthetic")),
    2L
  )
  oos <- dplyr::filter(audit, .data$action == "dropped_not_in_total_n")
  testthat::expect_equal(nrow(oos), 1L)
  testthat::expect_equal(oos$polity_code, "PRT-1975-2025")
  testthat::expect_equal(oos$original_value, 5000 * 0.46)
})

testthat::test_that("reconciled product split drives calculate_manner_nh3() and distinguishes urea vs AN mixes", {
  # Two polities with identical 100,000 t N totals but opposite mixes:
  # IND-style 90% urea / 10% AN vs EUR-style 10% urea / 90% AN, plus
  # a DAP/CAN polity and an other_synthetic polity.
  product_data <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "IND-1947-2025", 2020L, 4001L,         "Agricultural Use", 90000 / 0.46,
    "IND-1947-2025", 2020L, 4003L,         "Agricultural Use", 10000 / 0.335,
    "DEU-1990-2025", 2020L, 4001L,         "Agricultural Use", 10000 / 0.46,
    "DEU-1990-2025", 2020L, 4003L,         "Agricultural Use", 90000 / 0.335,
    "ESP-1800-2025", 2020L, 4022L,         "Agricultural Use", 50000 / 0.18,
    "ESP-1800-2025", 2020L, 4004L,         "Agricultural Use", 50000 / 0.26
  )
  total_n <- tibble::tribble(
    ~polity_code,    ~year, ~total_n_t,
    "IND-1947-2025", 2020L, 100000,
    "DEU-1990-2025", 2020L, 100000,
    "ESP-1800-2025", 2020L, 100000,
    "NCL-1800-2025", 2020L, 100000
  )

  split_tbl <- whep::build_synthetic_n_products(product_data, total_n)

  drivers <- list(
    soil_ph = 7.5,
    rate_kg_ha = 120,
    rainfall_mm = 20,
    irrigated = FALSE,
    temp_c = 18,
    temp_c_annual_mean = 14
  )

  # Run calculate_manner_nh3() directly on every reconciled row.
  manner_res <- split_tbl |>
    dplyr::mutate(
      nh3_n_t = purrr::map2_dbl(
        .data$n_t,
        .data$manner_product,
        \(n, f) whep::calculate_manner_nh3(n, f, drivers)$nh3_n_t
      )
    ) |>
    dplyr::summarise(
      total_n_t = sum(.data$n_t),
      total_nh3_n_t = sum(.data$nh3_n_t),
      .by = "polity_code"
    )

  ind_nh3 <- manner_res$total_nh3_n_t[manner_res$polity_code == "IND-1947-2025"]
  deu_nh3 <- manner_res$total_nh3_n_t[manner_res$polity_code == "DEU-1990-2025"]
  esp_nh3 <- manner_res$total_nh3_n_t[manner_res$polity_code == "ESP-1800-2025"]
  ncl_nh3 <- manner_res$total_nh3_n_t[manner_res$polity_code == "NCL-1800-2025"]

  # Urea-heavy mix volatilises several times more NH3 than AN-heavy mix.
  testthat::expect_gt(ind_nh3, 3 * deu_nh3)
  # Calcareous DAP/CAN mix also exceeds AN-heavy mix (DAP -> AS on pH > 7).
  testthat::expect_gt(esp_nh3, deu_nh3)
  testthat::expect_true(all(manner_res$total_nh3_n_t > 0))
  testthat::expect_true(all(manner_res$total_nh3_n_t < manner_res$total_n_t))
  testthat::expect_gt(ncl_nh3, 0)

  # Also verify calculate_nh3(..., method = "manner") accepts the mapped table.
  nh3_in <- split_tbl |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      year = .data$year,
      fert_type = "synthetic",
      n_input_t = .data$n_t,
      manner_fertiliser = .data$manner_product,
      soil_ph = drivers$soil_ph,
      rate_kg_ha = drivers$rate_kg_ha,
      rainfall_mm = drivers$rainfall_mm,
      irrigated = drivers$irrigated,
      temp_c = drivers$temp_c,
      temp_c_annual_mean = drivers$temp_c_annual_mean
    )
  nh3_out <- whep::calculate_nh3(nh3_in, method = "manner")
  nh3_by_polity <- nh3_out |>
    dplyr::summarise(
      total_nh3_n_t = sum(.data$nh3_n_t),
      .by = "polity_code"
    )
  testthat::expect_equal(
    nh3_by_polity$total_nh3_n_t[order(nh3_by_polity$polity_code)],
    manner_res$total_nh3_n_t[order(manner_res$polity_code)],
    tolerance = 1e-12
  )
})

testthat::test_that("empty inputs, monetary trade rows, unknown products, and invalid arguments behave cleanly", {
  # Empty product_data -> all positive total_n rows booked as other_synthetic.
  empty_prod <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    product_code = integer(),
    element = character(),
    value = double()
  )
  total_n <- tibble::tribble(
    ~polity_code,    ~year, ~total_n_t,
    "ESP-1800-2025", 2020L, 5000
  )
  out_empty_prod <- whep::build_synthetic_n_products(empty_prod, total_n)
  testthat::expect_equal(out_empty_prod$product_name, "other_synthetic")
  testthat::expect_equal(out_empty_prod$n_t, 5000)

  # Empty total_n -> 0-row schema-complete tibble with audit_log attribute.
  empty_tot <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    total_n_t = double()
  )
  out_empty_tot <- whep::build_synthetic_n_products(empty_prod, empty_tot)
  testthat::expect_equal(nrow(out_empty_tot), 0L)
  testthat::expect_true(is.data.frame(attr(out_empty_tot, "audit_log")))

  # Monetary trade value elements with 1000 USD unit are ignored without error.
  monetary_prod <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~unit,      ~value,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", "t",        10000,
    "ESP-1800-2025", 2020L, 4001L,         "Import value",     "1000 USD", 99999,
    "ESP-1800-2025", 2020L, 4001L,         "Export value",     "1000 USD",  1234
  )
  out_mon <- whep::build_synthetic_n_products(monetary_prod, total_n)
  testthat::expect_equal(out_mon$n_t, 5000, tolerance = 1e-9)

  # Unknown product_code warns and logs dropped_unknown_product.
  unk_prod <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "ESP-1800-2025", 2020L, 9999L,         "Agricultural Use", 1000,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 10000
  )
  out_unk <- NULL
  testthat::expect_warning(
    out_unk <- whep::build_synthetic_n_products(unk_prod, total_n),
    class = "whep_warn_unknown_fertiliser_product"
  )
  testthat::expect_equal(
    dplyr::filter(
      attr(out_unk, "audit_log"),
      .data$action == "dropped_unknown_product"
    )$product_code,
    9999L
  )

  # Argument, column, unit, negative, duplicate, and crosswalk aborts.
  testthat::expect_error(
    whep::build_synthetic_n_products("not_a_df", total_n),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(empty_prod, "not_a_df"),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(empty_prod, total_n, spike_k = 0),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      empty_prod,
      total_n,
      allow_intermediate_balance = NA
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(tibble::tibble(foo = 1), total_n),
    class = "whep_error_missing_column"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      tibble::tribble(
        ~polity_code,    ~year, ~product_code, ~element,           ~unit, ~value,
        "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", "kg",  1000
      ),
      total_n
    ),
    class = "whep_error_invalid_unit"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      tibble::tribble(
        ~polity_code,    ~year, ~product_code, ~element,           ~value,
        "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", -5
      ),
      total_n
    ),
    class = "whep_error_negative_value"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      empty_prod,
      tibble::tribble(
        ~polity_code,    ~year, ~total_n_t,
        "ESP-1800-2025", 2020L, 100,
        "ESP-1800-2025", 2020L, 200
      )
    ),
    class = "whep_error_duplicate_total_n"
  )
  bad_cw <- tibble::tribble(
    ~product_code, ~product_name, ~manner_product, ~n_content_fraction, ~is_intermediate_feedstock,
    4001L,         "Urea",        "BOGUS",         0.46,                FALSE
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(empty_prod, total_n, crosswalk = bad_cw),
    class = "whep_error_invalid_crosswalk"
  )
})

testthat::test_that(".snp_leave_one_out_med matches direct stats::median across sizes, ties, and NAs", {
  ref_loo <- function(x) {
    out <- rep(NA_real_, length(x))
    valid <- which(!is.na(x))
    if (length(valid) < 2L) {
      return(out)
    }
    vals <- x[valid]
    out[valid] <- vapply(
      seq_along(vals),
      \(i) stats::median(vals[-i]),
      numeric(1L)
    )
    out
  }
  cases <- list(
    numeric(0L),
    42,
    c(NA_real_, 10),
    c(10, 30),
    c(10, 30, 20),
    c(5, 5, 5, 100),
    c(1, NA_real_, 4, 2, 10, NA_real_, 2),
    c(100, 10, 20, 30, 40, 50)
  )
  for (x in cases) {
    testthat::expect_identical(whep:::.snp_leave_one_out_med(x), ref_loo(x))
  }
})

testthat::test_that("build_synthetic_n_products sums duplicate element rows, preserves restricted access, and avoids .internal.selfref", {
  prod_restricted <- whep::whep_carry_access(
    tibble::tribble(
      ~polity_code,    ~year, ~product_code, ~element,           ~value, ~data_access,
      "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 4000,   "restricted",
      "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 6000,   "restricted",
      "ESP-1800-2025", 2020L, 4003L,         "Agricultural Use", 10000,  "restricted"
    )
  )
  total_n <- tibble::tribble(
    ~polity_code,    ~year, ~total_n_t,
    "ESP-1800-2025", 2020L, 7950
  )

  out <- whep::build_synthetic_n_products(prod_restricted, total_n)
  testthat::expect_true(inherits(out, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  testthat::expect_null(attr(out, ".internal.selfref"))
  testthat::expect_null(attr(attr(out, "audit_log"), ".internal.selfref"))
  urea <- out[out$product_code == 4001L, ]
  testthat::expect_equal(urea$n_unscaled_t, 10000 * 0.46)
  testthat::expect_equal(sum(out$n_t), 7950, tolerance = 1e-12)
})

testthat::test_that("aggregates guard and polity resolution cover buckets, fractional codes, char codes, and unmapped areas", {
  # Aggregate buckets (901, 999), non-integer area_code (153.5), aggregate
  # polity_code buckets (ROW, REUR), unmapped non-aggregate code (4999), and
  # valid rows with mixed polity_code + character area_code.
  prod_mix <- tibble::tribble(
    ~polity_code,    ~area_code, ~product_code, ~element,           ~year, ~value,
    "ROW-1850-2025", NA_real_,   4001L,         "Agricultural Use", 2020L, 50000,
    "REUR-1850-2025", NA_real_,  4001L,         "Agricultural Use", 2020L, 40000,
    NA_character_,   901,        4001L,         "Agricultural Use", 2020L, 30000,
    NA_character_,   999,        4001L,         "Agricultural Use", 2020L, 20000,
    NA_character_,   153.5,      4001L,         "Agricultural Use", 2020L, 10000,
    NA_character_,   4999,       4001L,         "Agricultural Use", 2020L,  5000,
    "ESP-1800-2025", NA_real_,   4001L,         "Agricultural Use", 2020L, 10000,
    NA_character_,   68,         4003L,         "Agricultural Use", 2020L, 10000
  )
  tot_mix <- tibble::tribble(
    ~polity_code,    ~area_code, ~year, ~total_n_t,
    "ROW-1850-2025", NA_character_, 2020L, 9999,
    NA_character_,   "999",         2020L, 8888,
    NA_character_,   "4999",        2020L, 7777,
    NA_character_,   "",            2020L, 6666,
    NA_character_,   " 203 ",       2020L, 4600,
    NA_character_,   "68",          2020L, 3350
  )

  out <- whep::build_synthetic_n_products(prod_mix, tot_mix)
  audit <- attr(out, "audit_log")

  testthat::expect_setequal(
    out$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )
  testthat::expect_equal(sum(out$n_t), 4600 + 3350, tolerance = 1e-9)

  agg_log <- audit[audit$action == "dropped_aggregate", ]
  testthat::expect_true("aggregate polity_code bucket" %in% agg_log$reason)
  testthat::expect_true(
    "FAOSTAT aggregate or rollup area_code" %in% agg_log$reason
  )
  testthat::expect_true(all(c(901L, 999L) %in% agg_log$area_code))

  unm_log <- audit[audit$action == "dropped_unmapped_area", ]
  testthat::expect_true(4999L %in% unm_log$area_code)
  testthat::expect_setequal(unique(unm_log$unit), c("t N", "t product"))

  # Unparseable character area_code aborts loudly.
  bad_ac <- tibble::tribble(
    ~area_code, ~product_code, ~element,           ~year, ~value,
    "NOT_NUM",  4001L,         "Agricultural Use", 2020L, 1000
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(bad_ac, tot_mix[5L, ]),
    class = "whep_error_invalid_arg"
  )
})

testthat::test_that("total_n column aliases, RFN filtering, snake_case elements, and unit/value guards work", {
  prod_snake <- tibble::tribble(
    ~polity_code,    ~year,       ~item_code, ~element,          ~unit,    ~value,
    "ESP-1800-2025", 2020L,       4001L,      "agricultural_use", "tonne",  10000,
    "ESP-1800-2025", 2020L,       4003L,      "production",       "tonnes",  8000,
    "ESP-1800-2025", 2020L,       4003L,      "import_quantity",  "t",       4000,
    "ESP-1800-2025", 2020L,       4003L,      "export_quantity",  "",        2000,
    "ESP-1800-2025", 2020L,       4001L,      "import_value",     "USD",     9999,
    "ESP-1800-2025", 2020L,       4001L,      "export_value",     "USD",     8888,
    "ESP-1800-2025", 2020L,       4001L,      NA_character_,      NA,        7777,
    "ESP-1800-2025", NA_integer_, 4001L,      "agricultural_use", "t",       5555,
    "ESP-1800-2025", 2020L,       4001L,      "agricultural_use", "t",       NA_real_
  )

  # Alternative total_n value column names produce identical results.
  alt_names <- c("synthetic_n_t", "n_t", "n_input_t", "value", "Value")
  base_out <- whep::build_synthetic_n_products(
    prod_snake,
    tibble::tibble(
      polity_code = "ESP-1800-2025",
      year = 2020L,
      total_n_t = 7950
    )
  )
  testthat::expect_equal(nrow(base_out), 2L)
  testthat::expect_equal(sum(base_out$n_t), 7950, tolerance = 1e-9)
  testthat::expect_identical(
    base_out$use_source[order(base_out$product_code)],
    c("reported", "apparent_balance")
  )
  for (col_nm in alt_names) {
    tot_alt <- tibble::tibble(polity_code = "ESP-1800-2025", year = 2020L)
    tot_alt[[col_nm]] <- 7950
    res_alt <- whep::build_synthetic_n_products(prod_snake, tot_alt)
    testthat::expect_equal(res_alt$n_t, base_out$n_t, tolerance = 1e-12)
  }

  # FAOSTAT RFN layout filters to Agricultural Use and Nutrient nitrogen N only.
  tot_rfn <- tibble::tribble(
    ~polity_code,    ~Element,           ~Item,                         ~Year, ~Unit,    ~Value,
    "ESP-1800-2025", "Agricultural Use", "Nutrient nitrogen N (total)", 2020L, "tonnes", 7950,
    "ESP-1800-2025", "Production",       "Nutrient nitrogen N (total)", 2020L, "tonnes", 99999,
    "ESP-1800-2025", "Agricultural Use", "Nutrient phosphate P2O5",     2020L, "tonnes", 50000,
    "ESP-1800-2025", "Agricultural Use", "Nutrient nitrogen N (total)", NA_integer_, "t", 100
  )
  out_rfn <- whep::build_synthetic_n_products(prod_snake, tot_rfn)
  testthat::expect_equal(sum(out_rfn$n_t), 7950, tolerance = 1e-9)

  # Validation aborts: unknown element, missing cols, bad unit/Inf/negative, bad spike_k.
  tot_ok <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    total_n_t = 1000
  )
  prod_ok <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    product_code = 4001L,
    element = "agricultural_use",
    value = 1000
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      dplyr::mutate(prod_ok, element = "Stocks"),
      tot_ok
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      dplyr::select(prod_ok, -"product_code"),
      tot_ok
    ),
    class = "whep_error_missing_column"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      prod_ok,
      dplyr::select(tot_ok, -"polity_code")
    ),
    class = "whep_error_missing_column"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      prod_ok,
      dplyr::select(tot_ok, -"total_n_t")
    ),
    class = "whep_error_missing_column"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      prod_ok,
      dplyr::mutate(tot_ok, unit = "kg")
    ),
    class = "whep_error_invalid_unit"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      prod_ok,
      dplyr::mutate(tot_ok, total_n_t = -1)
    ),
    class = "whep_error_negative_value"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      prod_ok,
      dplyr::mutate(tot_ok, total_n_t = Inf)
    ),
    class = "whep_error_negative_value"
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(
      dplyr::mutate(prod_ok, value = Inf),
      tot_ok
    ),
    class = "whep_error_negative_value"
  )
  for (bad_k in list(-1, Inf, NA_real_, c(1.5, 2.0), "1.5")) {
    testthat::expect_error(
      whep::build_synthetic_n_products(prod_ok, tot_ok, spike_k = bad_k),
      class = "whep_error_invalid_arg"
    )
  }
})

testthat::test_that("crosswalk validation covers all guards and custom crosswalk reconciliation", {
  prod_ok <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 1000,
    "ESP-1800-2025", 2020L, 4900L,         "Agricultural Use", 2000
  )
  tot_ok <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    total_n_t = 500
  )

  # Custom crosswalk with 0-N product (NA manner_product allowed when frac == 0).
  cw_custom <- tibble::tribble(
    ~product_code, ~product_name, ~manner_product, ~n_content_fraction, ~is_intermediate_feedstock,
    4001L,         "Urea",        "Urea",          0.50,                FALSE,
    4900L,         "Inert",       NA_character_,   0.00,                FALSE
  )
  out_cw <- whep::build_synthetic_n_products(
    prod_ok,
    tot_ok,
    crosswalk = cw_custom
  )
  testthat::expect_identical(out_cw$product_code, 4001L)
  testthat::expect_equal(out_cw$n_t, 500, tolerance = 1e-12)
  testthat::expect_identical(out_cw$reconciliation_status, "exact")

  # Malformed crosswalk variants abort with whep_error_invalid_crosswalk.
  bad_cws <- list(
    missing_col = dplyr::select(cw_custom, -"manner_product"),
    na_code = dplyr::mutate(cw_custom, product_code = c(NA_integer_, 4900L)),
    dup_code = dplyr::mutate(cw_custom, product_code = c(4001L, 4001L)),
    na_interm = dplyr::mutate(
      cw_custom,
      is_intermediate_feedstock = c(NA, FALSE)
    ),
    neg_frac = dplyr::mutate(cw_custom, n_content_fraction = c(-0.1, 0)),
    gt1_frac = dplyr::mutate(cw_custom, n_content_fraction = c(1.1, 0)),
    inf_frac = dplyr::mutate(cw_custom, n_content_fraction = c(Inf, 0))
  )
  purrr::iwalk(bad_cws, function(cw, lbl) {
    testthat::expect_error(
      whep::build_synthetic_n_products(prod_ok, tot_ok, crosswalk = cw),
      class = "whep_error_invalid_crosswalk",
      label = lbl
    )
  })
})

testthat::test_that("guard edge cases: zero reported use, negative balance, zero total with detail, all-flagged spikes, and conservation check", {
  # 1) Directly reported ag_use == 0 with positive imports does NOT derive
  #    apparent balance; negative apparent balance clamps to 0; intermediate
  #    with exports > production has apparent == 0 and is NOT logged as skipped.
  prod_edges <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use",    0,
    "ESP-1800-2025", 2020L, 4001L,         "Import quantity",  5000,
    "FRA-1962-2025", 2020L, 4001L,         "Production",       1000,
    "FRA-1962-2025", 2020L, 4001L,         "Export quantity",  5000,
    "DEU-1990-2025", 2020L, 4007L,         "Production",       1000,
    "DEU-1990-2025", 2020L, 4007L,         "Export quantity",  2000
  )
  tot_edges <- tibble::tribble(
    ~polity_code,    ~year, ~total_n_t,
    "ESP-1800-2025", 2020L, 1200,
    "FRA-1962-2025", 2020L,  800,
    "DEU-1990-2025", 2020L,  600
  )
  out_edges <- whep::build_synthetic_n_products(prod_edges, tot_edges)
  testthat::expect_true(all(out_edges$product_name == "other_synthetic"))
  testthat::expect_equal(
    out_edges$n_t[match(tot_edges$polity_code, out_edges$polity_code)],
    tot_edges$total_n_t,
    tolerance = 1e-9
  )
  skip_rows <- dplyr::filter(
    attr(out_edges, "audit_log"),
    .data$action == "skipped_intermediate_balance"
  )
  testthat::expect_equal(nrow(skip_rows), 0L)

  # 2) total_n_t == 0 WITH matching positive product detail scales down to 0
  #    with NA product_share and conserves total_n_t == 0.
  prod_pos <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 10000
  )
  tot_zero <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    total_n_t = 0
  )
  out_zero_match <- whep::build_synthetic_n_products(prod_pos, tot_zero)
  testthat::expect_equal(out_zero_match$n_t, 0)
  testthat::expect_equal(out_zero_match$scale_factor, 0)
  testthat::expect_true(is.na(out_zero_match$product_share))
  testthat::expect_identical(
    out_zero_match$reconciliation_status,
    "scaled_down"
  )

  # 3) Spike filter with spike_k < 1 flags every year -> .snp_clean_median()
  #    returns NA -> falls back to other_synthetic while conserving mass.
  prod_all_sp <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 1000,
    "ESP-1800-2025", 2020L, 4001L,         "Import quantity",   100,
    "ESP-1800-2025", 2021L, 4001L,         "Agricultural Use", 1000,
    "ESP-1800-2025", 2021L, 4001L,         "Import quantity",   100
  )
  tot_2yr <- tibble::tribble(
    ~polity_code,    ~year, ~total_n_t,
    "ESP-1800-2025", 2020L, 500,
    "ESP-1800-2025", 2021L, 700
  )
  out_all_sp <- whep::build_synthetic_n_products(
    prod_all_sp,
    tot_2yr,
    spike_k = 0.5
  )
  testthat::expect_true(all(out_all_sp$product_name == "other_synthetic"))
  testthat::expect_equal(out_all_sp$n_t, c(500, 700), tolerance = 1e-9)
  testthat::expect_equal(
    sum(attr(out_all_sp, "audit_log")$action == "spike_flagged"),
    2L
  )

  # 4) Spike series containing an NA agricultural_use year (imports only) flags
  #    only the spike year and derives apparent balance for the missing year.
  prod_na_yr <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "ESP-1800-2025", 2019L, 4001L,         "Import quantity",   200,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use",  100,
    "ESP-1800-2025", 2020L, 4001L,         "Import quantity",    10,
    "ESP-1800-2025", 2021L, 4001L,         "Agricultural Use", 10000,
    "ESP-1800-2025", 2021L, 4001L,         "Import quantity",    10
  )
  tot_3yr <- tibble::tribble(
    ~polity_code,    ~year, ~total_n_t,
    "ESP-1800-2025", 2019L, 92,
    "ESP-1800-2025", 2020L, 46,
    "ESP-1800-2025", 2021L, 46
  )
  out_na_yr <- whep::build_synthetic_n_products(prod_na_yr, tot_3yr)
  testthat::expect_identical(
    out_na_yr$use_source,
    c("apparent_balance", "reported", "spike_replaced_median")
  )
  testthat::expect_identical(out_na_yr$spike_flagged, c(FALSE, FALSE, TRUE))
  testthat::expect_equal(out_na_yr$n_t, c(92, 46, 46), tolerance = 1e-9)

  # 5) Direct .snp_check_conservation() guard aborts on violated mass balance.
  bad_reconciled <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    n_t = 999
  )
  testthat::expect_error(
    whep:::.snp_check_conservation(
      bad_reconciled,
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        year = 2020L,
        total_n_t = 500
      )
    ),
    class = "whep_error_mass_conservation"
  )
})

testthat::test_that("total_n restricted provenance propagates and data.table inputs remain immutable", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  prod_dt <- data.table::data.table(
    polity_code = c("FRA-1962-2025", "ESP-1800-2025", "ESP-1800-2025"),
    year = c(2020L, 2020L, 2020L),
    product_code = c(4001L, 4003L, 4001L),
    element = c("Agricultural Use", "Agricultural Use", "Agricultural Use"),
    value = c(5000, 10000, 10000)
  )
  tot_dt <- data.table::data.table(
    polity_code = c("FRA-1962-2025", "ESP-1800-2025"),
    year = c(2020L, 2020L),
    total_n_t = c(2300, 7950)
  )
  snap_dt <- serialize(list(prod_dt, tot_dt), NULL)

  out_dt <- whep::build_synthetic_n_products(prod_dt, tot_dt)
  testthat::expect_identical(serialize(list(prod_dt, tot_dt), NULL), snap_dt)
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(
    out_dt$polity_code,
    c("ESP-1800-2025", "ESP-1800-2025", "FRA-1962-2025")
  )

  # Restricted provenance on total_n (populated and 0-row) propagates to out.
  tot_res <- whep::whep_carry_access(tibble::as_tibble(tot_dt), tag)
  out_res <- whep::build_synthetic_n_products(
    tibble::as_tibble(prod_dt),
    tot_res
  )
  testthat::expect_s3_class(out_res, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")

  tot_res_emp <- whep::whep_carry_access(tot_res[0L, ], tag)
  out_res_emp <- whep::build_synthetic_n_products(
    tibble::as_tibble(prod_dt),
    tot_res_emp
  )
  testthat::expect_equal(nrow(out_res_emp), 0L)
  testthat::expect_s3_class(out_res_emp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_res_emp), "restricted")
})

testthat::test_that("NA product_code is counted and named in unknown-product warning and audit_log", {
  tot_ok <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    total_n_t = 460
  )
  prod_na <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "ESP-1800-2025", 2020L, NA_integer_,   "Agricultural Use", 500,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 1000
  )
  testthat::expect_warning(
    out_na <- whep::build_synthetic_n_products(prod_na, tot_ok),
    class = "whep_warn_unknown_fertiliser_product",
    regexp = "Dropping 1 unknown.*NA"
  )
  testthat::expect_equal(sum(out_na$n_t), 460, tolerance = 1e-12)
  unk_log <- dplyr::filter(
    attr(out_na, "audit_log"),
    .data$action == "dropped_unknown_product"
  )
  testthat::expect_equal(nrow(unk_log), 1L)
  testthat::expect_true(is.na(unk_log$product_code))

  prod_both <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "ESP-1800-2025", 2020L, NA_integer_,   "Agricultural Use", 500,
    "ESP-1800-2025", 2020L, 9999L,         "Agricultural Use", 300,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 1000
  )
  testthat::expect_warning(
    whep::build_synthetic_n_products(prod_both, tot_ok),
    class = "whep_warn_unknown_fertiliser_product",
    regexp = "Dropping 2 unknown.*9999.*NA"
  )
})

testthat::test_that("restricted crosswalk provenance propagates to output and audit_log while preserving audit_log", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  prod_pub <- tibble::tribble(
    ~polity_code,    ~year, ~product_code, ~element,           ~value,
    "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 1000,
    "ROW-1850-2025", 2020L, 4001L,         "Agricultural Use", 5000
  )
  tot_pub <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    total_n_t = 920
  )
  cw_res <- whep::whep_carry_access(
    whep::whep_coef_table("fertiliser_product_n_content"),
    tag
  )

  out_pop <- whep::build_synthetic_n_products(
    prod_pub,
    tot_pub,
    crosswalk = cw_res
  )
  audit_pop <- attr(out_pop, "audit_log")
  testthat::expect_s3_class(out_pop, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_pop), "restricted")
  testthat::expect_true(is.data.frame(audit_pop))
  testthat::expect_gt(nrow(audit_pop), 0L)
  testthat::expect_s3_class(audit_pop, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(audit_pop), "restricted")
  testthat::expect_null(attr(audit_pop, ".internal.selfref", exact = TRUE))
  testthat::expect_error(
    whep::whep_assert_publishable(out_pop),
    class = "whep_restricted_publish"
  )
  testthat::expect_error(
    whep::whep_assert_publishable(audit_pop),
    class = "whep_restricted_publish"
  )

  out_emp <- whep::build_synthetic_n_products(
    prod_pub,
    tot_pub[0L, ],
    crosswalk = cw_res
  )
  audit_emp <- attr(out_emp, "audit_log")
  testthat::expect_equal(nrow(out_emp), 0L)
  testthat::expect_s3_class(out_emp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_emp), "restricted")
  testthat::expect_true(is.data.frame(audit_emp))
  testthat::expect_gt(nrow(audit_emp), 0L)
  testthat::expect_s3_class(audit_emp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(audit_emp), "restricted")
})

testthat::test_that("NaN n_content_fraction in crosswalk aborts instead of reclassifying to other_synthetic", {
  pd <- tibble::tibble(
    polity_code = "ESP-1978-2025",
    year = 2010L,
    product_code = 1001L,
    element = "Agricultural Use",
    value = 1000
  )
  tn <- tibble::tibble(
    polity_code = "ESP-1978-2025",
    year = 2010L,
    total_n_t = 500
  )
  cw_nan <- tibble::tibble(
    product_code = 1001L,
    product_name = "Urea",
    manner_product = "Urea",
    n_content_fraction = NaN,
    is_intermediate_feedstock = FALSE
  )
  testthat::expect_error(
    whep::build_synthetic_n_products(pd, tn, crosswalk = cw_nan),
    class = "whep_error_invalid_crosswalk"
  )

  # Genuine NA_real_ for an unmapped/zero-N product still passes validation.
  cw_na <- tibble::tribble(
    ~product_code, ~product_name, ~manner_product, ~n_content_fraction,
    ~is_intermediate_feedstock,
    1001L,         "Urea",        "Urea",          0.46,
    FALSE,
    1002L,         "Potash",      NA_character_,   NA_real_,
    FALSE
  )
  out_na <- whep::build_synthetic_n_products(pd, tn, crosswalk = cw_na)
  testthat::expect_equal(sum(out_na$n_t), 500, tolerance = 1e-12)
  testthat::expect_true("Urea" %in% out_na$product_name)
})
