# Offline tests for R/cbs_qc.R native polity_code execution and legacy parity
# (Polities Policy 11, whep#1674).

test_that(".qc_cbs runs natively on polity_code with exact legacy parity", {
  legacy <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~value,
    2010L, "Spain", 203L,       "Wheat",   2511L,          "production", 1000,
    2011L, "Spain", 203L,       "Wheat",   2511L,          "production", 1200,
    2012L, "Spain", 203L,       "Wheat",   2511L,          "production", 1500,
    2013L, "Spain", 203L,       "Wheat",   2511L,          "production", 1500,
    2014L, "Spain", 203L,       "Wheat",   2511L,          "production", 1500,
    2010L, "Spain", 203L,       "Barley",  2513L,          "production", 1500,
    2011L, "Spain", 203L,       "Barley",  2513L,          "production", 20000,
    2012L, "Spain", 203L,       "Barley",  2513L,          "production", 1600
  )
  pol <- legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area", -"area_code", -"item_cbs")

  res_legacy <- suppressMessages(
    whep:::.qc_cbs(data.table::copy(legacy), smooth = FALSE)
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)
  res_pol <- suppressMessages(
    whep:::.qc_cbs(data.table::copy(pol), smooth = FALSE)
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)

  expect_false("area_code" %in% names(res_pol))
  expect_true("polity_code" %in% names(res_pol))
  expect_identical(res_pol$qc_flag, res_legacy$qc_flag)
  expect_equal(res_pol$value, res_legacy$value)
  expect_true("carry_forward" %in% res_pol$qc_flag)
  expect_true("spike" %in% res_pol$qc_flag)

  # Smoothing path also matches exactly
  sm_legacy <- suppressMessages(
    whep:::.qc_cbs(data.table::copy(legacy), smooth = TRUE)
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)
  sm_pol <- suppressMessages(
    whep:::.qc_cbs(data.table::copy(pol), smooth = TRUE)
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)
  expect_equal(sm_pol$value, sm_legacy$value, tolerance = 1e-12)
  expect_identical(sm_pol$qc_flag, sm_legacy$qc_flag)
})

test_that(".report_negative_cbs_values names polity_code on polity-only frames", {
  neg_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2015L, "ESP-1800-2025", 2511L,          "food",            -250,
    2015L, "ESP-1800-2025", 2511L,          "stock_variation", -100
  )

  expect_warning(
    out <- whep:::.report_negative_cbs_values(
      neg_pol,
      negative_supply = "report"
    ),
    regexp = "polity ESP-1800-2025",
    class = "whep_negative_cbs_value"
  )
  expect_identical(out, neg_pol)

  neg_legacy <- neg_pol |>
    dplyr::mutate(area_code = 203L) |>
    dplyr::select(-"polity_code")
  expect_warning(
    whep:::.report_negative_cbs_values(neg_legacy, negative_supply = "report"),
    regexp = "area 203",
    class = "whep_negative_cbs_value"
  )
})
