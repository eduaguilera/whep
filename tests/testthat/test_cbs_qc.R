# Offline tests for R/cbs_qc.R native polity_code execution
# (Polities Policy 11, whep#1674).

test_that(".qc_cbs runs natively on polity_code", {
  pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
    2010L, "ESP-1800-2025", 2511L,          "production", 1000,
    2011L, "ESP-1800-2025", 2511L,          "production", 1200,
    2012L, "ESP-1800-2025", 2511L,          "production", 1500,
    2013L, "ESP-1800-2025", 2511L,          "production", 1500,
    2014L, "ESP-1800-2025", 2511L,          "production", 1500,
    2010L, "ESP-1800-2025", 2513L,          "production", 1500,
    2011L, "ESP-1800-2025", 2513L,          "production", 20000,
    2012L, "ESP-1800-2025", 2513L,          "production", 1600
  )

  res_pol <- suppressMessages(
    whep:::.qc_cbs(data.table::copy(pol), smooth = FALSE)
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)

  expect_false("area_code" %in% names(res_pol))
  expect_true("polity_code" %in% names(res_pol))
  expect_true("carry_forward" %in% res_pol$qc_flag)
  expect_true("spike" %in% res_pol$qc_flag)

  sm_pol <- suppressMessages(
    whep:::.qc_cbs(data.table::copy(pol), smooth = TRUE)
  ) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$year)
  expect_equal(nrow(sm_pol), nrow(pol))
  expect_true("carry_forward" %in% sm_pol$qc_flag)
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
})
