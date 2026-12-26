.rt_test_fixture <- function() {
  tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~fao_flag,
    2020L, 2511L, "ESP-1978-2025", "FRA-1958-2025", "export", 100, "A",
    2020L, 2511L, "FRA-1958-2025", "ESP-1978-2025", "import", 120, "E",
    2020L, 2511L, "ESP-1978-2025", "UNSPECIFIED",   "export",  80, "A",
    2020L, 2511L, "DEU-1990-2025", "UNSPECIFIED",   "import",  50, "E"
  )
}

testthat::test_that("symmetric reliability merge and CIF/FOB match exact formula", {
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "FRA", "export", 100, "A",
    2020L, 2511L, "FRA", "ESP", "import", 132, "A"
  )

  res <- reconcile_trade_matrix(
    df,
    cif_fob_ratio = 1.10,
    closure = "soft",
    include_uncertainty = TRUE
  )

  m_fob <- 132 / 1.10
  expected_val <- sqrt(100 * m_fob)
  sd_a <- 0.03
  expected_sd <- sd_a / sqrt(2)
  expected_z <- (log(100) - log(m_fob)) / sqrt(2 * sd_a^2)

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), 2L)
  testthat::expect_equal(
    res$value,
    c(expected_val, expected_val),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    res$value_sd_log,
    c(expected_sd, expected_sd),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    res$mirror_z,
    c(expected_z, expected_z),
    tolerance = 1e-10
  )
  testthat::expect_true(all(res$mirror_conflict))
  testthat::expect_true(all(res$mirror_status == "both"))
  testthat::expect_equal(res$reconcile_residual, c(0, 0))
  testthat::expect_equal(res$export_reported, c(100, 100))
  testthat::expect_equal(
    res$import_reported_fob,
    c(m_fob, m_fob),
    tolerance = 1e-12
  )

  df_aligned <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "FRA", "export", 100, "A",
    2020L, 2511L, "FRA", "ESP", "import", 110, "A"
  )
  res_aligned <- reconcile_trade_matrix(
    df_aligned,
    cif_fob_ratio = 1.10,
    include_uncertainty = TRUE
  )
  testthat::expect_equal(res_aligned$value, c(100, 100), tolerance = 1e-12)
  testthat::expect_equal(res_aligned$mirror_z, c(0, 0), tolerance = 1e-12)
  testthat::expect_true(all(!res_aligned$mirror_conflict))
})

testthat::test_that("asymmetric reliability weights pull strongly toward official report", {
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~fao_flag,
    2020L, 2511L, "ESP", "FRA", "export", 100, "A",
    2020L, 2511L, "FRA", "ESP", "import", 220, "I"
  )

  res <- reconcile_trade_matrix(
    df,
    cif_fob_ratio = 1.10,
    include_uncertainty = TRUE
  )

  m_fob <- 200
  sx <- 0.03
  sm <- 0.25
  wx <- 1 / sx^2
  wm <- 1 / sm^2
  expected_val <- exp((wx * log(100) + wm * log(m_fob)) / (wx + wm))
  expected_sd <- 1 / sqrt(wx + wm)
  expected_z <- (log(100) - log(m_fob)) / sqrt(sx^2 + sm^2)

  testthat::expect_equal(
    res$value,
    c(expected_val, expected_val),
    tolerance = 1e-10
  )
  testthat::expect_lt(abs(res$value[1L] - 100), 1.5)
  testthat::expect_equal(res$value_sd_log[1L], expected_sd, tolerance = 1e-10)
  testthat::expect_lt(res$value_sd_log[1L], sx)
  testthat::expect_equal(res$mirror_z[1L], expected_z, tolerance = 1e-10)
  testthat::expect_false(res$mirror_conflict[1L])

  res_strict <- reconcile_trade_matrix(
    df,
    cif_fob_ratio = 1.10,
    options = list(conflict_z = 2.0)
  )
  testthat::expect_true(all(res_strict$mirror_conflict))
})

testthat::test_that("linear-scale mirror merge matches closed-form precision weights", {
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~obs_sd,
    2020L, 2511L, "ESP", "FRA", "export", 100,  5,
    2020L, 2511L, "FRA", "ESP", "import", 154, 22
  )

  res <- reconcile_trade_matrix(
    df,
    cif_fob_ratio = 1.10,
    include_uncertainty = TRUE,
    options = list(scale = "linear", sd_col = "obs_sd")
  )

  m_fob <- 154 / 1.10
  sm_fob <- 22 / 1.10
  wx <- 1 / 5^2
  wm <- 1 / sm_fob^2
  expected_val <- (wx * 100 + wm * m_fob) / (wx + wm)
  expected_z <- (100 - m_fob) / sqrt(5^2 + sm_fob^2)

  testthat::expect_equal(
    res$value,
    c(expected_val, expected_val),
    tolerance = 1e-10
  )
  testthat::expect_equal(res$mirror_z[1L], expected_z, tolerance = 1e-10)

  df_eq <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "FRA", "export", 100, "A",
    2020L, 2511L, "FRA", "ESP", "import", 200, "A"
  )
  res_eq <- reconcile_trade_matrix(
    df_eq,
    options = list(scale = "linear")
  )
  testthat::expect_equal(res_eq$value, c(150, 150), tolerance = 1e-10)
})

testthat::test_that("zero-vs-positive and zero-vs-zero mirror pairs stay valid", {
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "FRA", "export", 100, "A",
    2020L, 2511L, "FRA", "ESP", "import",   0, "I",
    2020L, 2511L, "DEU", "ITA", "export",   0, "A",
    2020L, 2511L, "ITA", "DEU", "import",   0, "A"
  )

  res <- reconcile_trade_matrix(df, include_uncertainty = TRUE)

  ef <- res[res$polity_code == "ESP" & res$element == "export", ]
  di <- res[res$polity_code == "DEU" & res$element == "export", ]

  testthat::expect_gt(ef$value, 95)
  testthat::expect_lt(ef$value, 100)
  testthat::expect_true(ef$mirror_conflict)
  testthat::expect_equal(di$value, 0)
  testthat::expect_equal(di$mirror_z, 0)
  testthat::expect_false(di$mirror_conflict)
  testthat::expect_true(all(res$value >= 0))
})

testthat::test_that("single-sided flows recover partner mirrors cleanly", {
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~fao_flag,
    2020L, 2511L, "ESP", "DEU", "export",  50, "A",
    2020L, 2511L, "ITA", "USA", "import",  88, "E",
    2020L, 2511L, "FRA", "PRT", "export",  30, "A",
    2020L, 2511L, "PRT", "FRA", "import",  NA, "M"
  )

  res <- reconcile_trade_matrix(
    df,
    cif_fob_ratio = 1.10,
    include_uncertainty = TRUE
  )

  exp_rows <- res[res$element == "export", ]
  imp_rows <- res[res$element == "import", ]

  testthat::expect_equal(nrow(res), 6L)
  testthat::expect_equal(
    sum(exp_rows$value),
    sum(imp_rows$value),
    tolerance = 1e-12
  )
  testthat::expect_equal(sum(exp_rows$value), 50 + 80 + 30, tolerance = 1e-12)

  deu_imp <- res[
    res$polity_code == "DEU" &
      res$partner_polity_code == "ESP" &
      res$element == "import",
  ]
  usa_exp <- res[
    res$polity_code == "USA" &
      res$partner_polity_code == "ITA" &
      res$element == "export",
  ]
  prt_imp <- res[
    res$polity_code == "PRT" &
      res$partner_polity_code == "FRA" &
      res$element == "import",
  ]

  testthat::expect_equal(deu_imp$value, 50)
  testthat::expect_equal(deu_imp$mirror_status, "export_only")
  testthat::expect_true(is.na(deu_imp$mirror_z))
  testthat::expect_false(deu_imp$mirror_conflict)

  testthat::expect_equal(usa_exp$value, 80, tolerance = 1e-12)
  testthat::expect_equal(usa_exp$mirror_status, "import_only")
  testthat::expect_equal(usa_exp$value_sd_log, 0.15)

  testthat::expect_equal(prt_imp$value, 30)
  testthat::expect_equal(prt_imp$mirror_status, "export_only")
})

testthat::test_that("exact closure enforces zero world residual and soft emits explicit row", {
  df <- .rt_test_fixture()

  exact <- reconcile_trade_matrix(df, closure = "exact")
  soft <- reconcile_trade_matrix(df, closure = "soft")

  exp_exact <- sum(exact$value[exact$element == "export"])
  imp_exact <- sum(exact$value[exact$element == "import"])

  testthat::expect_lt(abs(exp_exact - imp_exact), 1e-9)
  testthat::expect_true(all(exact$reconcile_residual == 0))
  testthat::expect_false(any(exact$element == "reconcile_residual"))
  testthat::expect_true(all(
    exact$method_trade_reconcile == "ten_cate_stone_byron_exact"
  ))

  esp_u_exact <- exact$value[
    exact$polity_code == "ESP-1978-2025" &
      exact$partner_polity_code == "UNSPECIFIED"
  ]
  deu_u_exact <- exact$value[
    exact$polity_code == "DEU-1990-2025" &
      exact$partner_polity_code == "UNSPECIFIED"
  ]
  sd_e <- 80 * 0.03
  sd_i <- 50 * 0.15
  expected_common <- 80 - 30 * (sd_e^2) / (sd_e^2 + sd_i^2)
  testthat::expect_equal(esp_u_exact, expected_common, tolerance = 1e-10)
  testthat::expect_equal(deu_u_exact, expected_common, tolerance = 1e-10)
  testthat::expect_lt(abs(esp_u_exact - 80), abs(deu_u_exact - 50))

  res_rows <- soft[soft$element == "reconcile_residual", ]
  exp_soft <- sum(soft$value[soft$element == "export"])
  imp_soft <- sum(soft$value[soft$element == "import"])

  testthat::expect_equal(nrow(res_rows), 1L)
  testthat::expect_equal(res_rows$polity_code, "WORLD_RESIDUAL")
  testthat::expect_true(is.na(res_rows$partner_polity_code))
  testthat::expect_equal(res_rows$mirror_status, "world_residual")
  testthat::expect_gt(res_rows$value, 0)
  testthat::expect_lt(abs((exp_soft - imp_soft) - res_rows$value), 1e-9)
  testthat::expect_true(all(
    abs(soft$reconcile_residual - res_rows$value) < 1e-12
  ))
  testthat::expect_true(all(
    soft$method_trade_reconcile == "ten_cate_stone_byron_soft"
  ))

  esp_u_soft <- soft$value[
    soft$polity_code == "ESP-1978-2025" &
      soft$partner_polity_code == "UNSPECIFIED"
  ]
  deu_u_soft <- soft$value[
    soft$polity_code == "DEU-1990-2025" &
      soft$partner_polity_code == "UNSPECIFIED"
  ]
  testthat::expect_gt(esp_u_soft, esp_u_exact)
  testthat::expect_lt(esp_u_soft, 80)
  testthat::expect_gt(deu_u_soft, 50)
  testthat::expect_lt(deu_u_soft, deu_u_exact)

  bilat_exact <- exact$value[
    exact$polity_code == "ESP-1978-2025" &
      exact$partner_polity_code == "FRA-1958-2025"
  ]
  bilat_soft <- soft$value[
    soft$polity_code == "ESP-1978-2025" &
      soft$partner_polity_code == "FRA-1958-2025"
  ]
  testthat::expect_equal(bilat_exact, bilat_soft, tolerance = 1e-12)
})

testthat::test_that("soft closure handles negative world residual and interpolates limits", {
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~flag,
    2020L, 2511L, "ESP", NA_character_, "export",  40, "A",
    2020L, 2511L, "DEU", NA_character_, "import", 100, "E"
  )

  soft <- reconcile_trade_matrix(df, closure = "soft")
  exact <- reconcile_trade_matrix(df, closure = "exact")
  tight <- reconcile_trade_matrix(
    df,
    closure = "soft",
    options = list(discrepancy_rel_sd = 1e-5)
  )
  loose <- reconcile_trade_matrix(
    df,
    closure = "soft",
    options = list(discrepancy_rel_sd = 1e5)
  )

  res_soft <- soft[soft$element == "reconcile_residual", ]
  trade_soft <- soft[soft$element %in% c("export", "import"), ]

  testthat::expect_equal(nrow(res_soft), 1L)
  testthat::expect_lt(res_soft$value, 0)
  testthat::expect_true(all(trade_soft$value >= 0))
  testthat::expect_lt(
    abs(
      sum(trade_soft$value[trade_soft$element == "export"]) -
        sum(trade_soft$value[trade_soft$element == "import"]) -
        res_soft$value
    ),
    1e-9
  )

  tight_trade <- tight[tight$element %in% c("export", "import"), ]
  testthat::expect_equal(tight_trade$value, exact$value, tolerance = 1e-5)

  loose_trade <- loose[loose$element %in% c("export", "import"), ]
  loose_res <- loose[loose$element == "reconcile_residual", ]
  testthat::expect_equal(
    loose_trade$value[loose_trade$element == "export"],
    40,
    tolerance = 1e-3
  )
  testthat::expect_equal(
    loose_trade$value[loose_trade$element == "import"],
    100,
    tolerance = 1e-3
  )
  testthat::expect_equal(loose_res$value, -60, tolerance = 1e-3)
})

testthat::test_that("non-negativity lower bound clamps small high-variance flow cleanly", {
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~sd_val,
    2020L, 2511L, "ESP", NA_character_, "export", 100, 0.01,
    2020L, 2511L, "FRA", NA_character_, "export",   5, 1.00,
    2020L, 2511L, "DEU", NA_character_, "import",  80, 0.01
  )

  exact <- reconcile_trade_matrix(
    df,
    closure = "exact",
    include_uncertainty = TRUE,
    options = list(sd_col = "sd_val")
  )

  fra_row <- exact[exact$polity_code == "FRA", ]
  exp_sum <- sum(exact$value[exact$element == "export"])
  imp_sum <- sum(exact$value[exact$element == "import"])

  testthat::expect_true(all(exact$value >= 0))
  testthat::expect_equal(fra_row$value, 0)
  testthat::expect_true(fra_row$bound_active)
  testthat::expect_lt(abs(exp_sum - imp_sum), 1e-9)

  df_one_side <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "UNSPECIFIED", "export", 60, "E"
  )
  exact_one <- reconcile_trade_matrix(df_one_side, closure = "exact")
  soft_one <- reconcile_trade_matrix(df_one_side, closure = "soft")
  testthat::expect_equal(exact_one$value, 0)
  testthat::expect_true(all(soft_one$value[soft_one$element == "export"] >= 0))
  testthat::expect_equal(
    nrow(soft_one[soft_one$element == "reconcile_residual", ]),
    1L
  )
})

testthat::test_that("multi-year, multi-item, and unit blocks reconcile independently", {
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~unit, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~flag,
    2019L, 2511L, "tonnes", "ESP", "UNSPECIFIED", "export", 100, "A",
    2019L, 2511L, "tonnes", "FRA", "UNSPECIFIED", "import",  60, "E",
    2020L, 2511L, "tonnes", "ESP", "UNSPECIFIED", "export",  50, "A",
    2020L, 2511L, "tonnes", "FRA", "UNSPECIFIED", "import",  90, "E",
    2020L, 2731L, "heads",  "ESP", "UNSPECIFIED", "export", 200, "A",
    2020L, 2731L, "heads",  "FRA", "UNSPECIFIED", "import", 150, "E"
  )

  exact <- reconcile_trade_matrix(df, closure = "exact")
  soft <- reconcile_trade_matrix(df, closure = "soft")

  testthat::expect_true("unit" %in% names(exact))
  chk_exact <- exact |>
    dplyr::summarise(
      diff = sum(.data$value[.data$element == "export"]) -
        sum(.data$value[.data$element == "import"]),
      .by = c("year", "item_cbs_code", "unit")
    )
  testthat::expect_equal(nrow(chk_exact), 3L)
  testthat::expect_true(all(abs(chk_exact$diff) < 1e-9))

  chk_soft <- soft |>
    dplyr::summarise(
      acct = sum(.data$value[.data$element == "export"]) -
        sum(.data$value[.data$element == "import"]) -
        sum(.data$value[.data$element == "reconcile_residual"]),
      n_res = sum(.data$element == "reconcile_residual"),
      .by = c("year", "item_cbs_code", "unit")
    )
  testthat::expect_equal(chk_soft$n_res, c(1L, 1L, 1L))
  testthat::expect_true(all(abs(chk_soft$acct) < 1e-9))
})

testthat::test_that("include_uncertainty toggles opt-in uncertainty columns and intervals", {
  df <- .rt_test_fixture()
  lean <- reconcile_trade_matrix(df, include_uncertainty = FALSE)
  full <- reconcile_trade_matrix(df, include_uncertainty = TRUE)

  unc_cols <- c(
    "value_sd_log",
    "value_lower",
    "value_upper",
    "mirror_z",
    "export_reported",
    "import_reported_fob",
    "bound_active"
  )
  testthat::expect_false(any(unc_cols %in% names(lean)))
  testthat::expect_true(all(unc_cols %in% names(full)))

  trade_rows <- full[full$element %in% c("export", "import"), ]
  testthat::expect_true(all(trade_rows$value_lower >= 0))
  testthat::expect_true(all(trade_rows$value_lower <= trade_rows$value + 1e-12))
  testthat::expect_true(all(trade_rows$value <= trade_rows$value_upper + 1e-12))

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(lean, "polity_code")
  pointblank::expect_col_exists(lean, "partner_polity_code")
  pointblank::expect_col_exists(lean, "reconcile_residual")
  pointblank::expect_col_vals_in_set(
    lean,
    "element",
    c("export", "import", "reconcile_residual")
  )
  pointblank::expect_col_vals_not_null(lean, "polity_code")
})

testthat::test_that("empty input returns zero-row typed tibble matching schema", {
  empty_df <- .rt_test_fixture()[0L, ]
  out_lean <- reconcile_trade_matrix(empty_df, include_uncertainty = FALSE)
  out_full <- reconcile_trade_matrix(empty_df, include_uncertainty = TRUE)

  testthat::expect_s3_class(out_lean, "tbl_df")
  testthat::expect_equal(nrow(out_lean), 0L)
  testthat::expect_true(
    all(
      c(
        "year",
        "item_cbs_code",
        "polity_code",
        "partner_polity_code",
        "element",
        "value",
        "mirror_status",
        "mirror_conflict",
        "reconcile_residual",
        "method_trade_reconcile"
      ) %in%
        names(out_lean)
    )
  )
  testthat::expect_false("unit" %in% names(out_lean))
  testthat::expect_true("value_sd_log" %in% names(out_full))

  empty_unit <- dplyr::mutate(empty_df, unit = character(0))
  out_unit <- reconcile_trade_matrix(empty_unit)
  testthat::expect_true("unit" %in% names(out_unit))
  testthat::expect_equal(nrow(out_unit), 0L)
})

testthat::test_that("reconcile_trade_matrix aborts loudly on invalid inputs", {
  df <- .rt_test_fixture()

  testthat::expect_error(
    reconcile_trade_matrix(list(a = 1)),
    "data frame"
  )
  testthat::expect_error(
    reconcile_trade_matrix(dplyr::select(df, -dplyr::all_of("polity_code"))),
    "polity_code"
  )
  legacy_df <- tibble::tibble(
    year = 2020L,
    item_cbs_code = 2511L,
    area_code = 203L,
    area_code_partner = 68L,
    element = "export",
    value = 100
  )
  testthat::expect_error(
    reconcile_trade_matrix(legacy_df),
    "partner_polity_code"
  )
  testthat::expect_error(
    reconcile_trade_matrix(dplyr::mutate(df, value = c(-5, 10, 20, 30))),
    "non-negative"
  )
  testthat::expect_error(
    reconcile_trade_matrix(dplyr::mutate(
      df,
      element = c("production", "import", "export", "import")
    )),
    "export"
  )
  testthat::expect_error(
    reconcile_trade_matrix(dplyr::mutate(
      df,
      polity_code = c(NA, "FRA", "ESP", "DEU")
    )),
    "polity_code"
  )
  testthat::expect_error(
    reconcile_trade_matrix(dplyr::bind_rows(df[1L, ], df[1L, ])),
    "duplicate"
  )
  testthat::expect_error(
    reconcile_trade_matrix(df, cif_fob_ratio = 0),
    "positive"
  )
  testthat::expect_error(
    reconcile_trade_matrix(df, closure = "invalid"),
    "soft"
  )
  testthat::expect_error(
    reconcile_trade_matrix(df, include_uncertainty = NA),
    "TRUE"
  )
  testthat::expect_error(
    reconcile_trade_matrix(df, options = list(bogus_opt = 1)),
    "Unknown option"
  )
  testthat::expect_error(
    reconcile_trade_matrix(df, options = list(sd_col = "missing_col")),
    "sd_col"
  )
  testthat::expect_error(
    reconcile_trade_matrix(df, options = list(flag_col = "missing_flag")),
    "flag_col"
  )
  testthat::expect_error(
    reconcile_trade_matrix(
      dplyr::mutate(df, bad_sd = c(0, 0.1, 0.1, 0.1)),
      options = list(sd_col = "bad_sd")
    ),
    "positive finite"
  )
  testthat::expect_error(
    reconcile_trade_matrix(df, options = list(level = 1.5)),
    "level"
  )
})

testthat::test_that("custom reliability, explicit flag_col, self-trade, and NA pairs work", {
  rel <- tibble::tribble(
    ~flag, ~obs_sd_log,
    "HIGH", 0.02,
    "LOW",  0.40
  )
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code,
    ~element, ~value, ~src_flag,
    2020L, 2511L, "ROW-1850-2025", "ROW-1850-2025", "export", 100, "HIGH",
    2020L, 2511L, "ROW-1850-2025", "ROW-1850-2025", "import", 150, "LOW",
    2020L, 2511L, "ESP",           "PRT",           "export",  NA, "LOW",
    2020L, 2511L, "PRT",           "ESP",           "import",  NA, "LOW",
    2020L, 2511L, "DEU",           "UNSPECIFIED",   "export",  NA, "LOW"
  )

  res <- reconcile_trade_matrix(
    df,
    include_uncertainty = TRUE,
    options = list(flag_col = "src_flag", reliability = rel)
  )

  row_exp <- res[
    res$polity_code == "ROW-1850-2025" & res$element == "export",
  ]
  row_imp <- res[
    res$polity_code == "ROW-1850-2025" & res$element == "import",
  ]
  na_pair <- res[res$polity_code == "ESP" & res$partner_polity_code == "PRT", ]
  na_unspec <- res[res$polity_code == "DEU", ]

  wx <- 1 / 0.02^2
  wm <- 1 / 0.40^2
  expected_row <- exp((wx * log(100) + wm * log(150)) / (wx + wm))

  testthat::expect_equal(row_exp$value, expected_row, tolerance = 1e-10)
  testthat::expect_equal(row_imp$value, expected_row, tolerance = 1e-10)
  testthat::expect_equal(na_pair$mirror_status, "missing")
  testthat::expect_true(is.na(na_pair$value))
  testthat::expect_equal(na_unspec$mirror_status, "missing")
  testthat::expect_true(is.na(na_unspec$value))
})


testthat::test_that("vectorized trade merge handles mixed blocks and bilateral-only/unalloc-only blocks", {
  df_mix <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~fao_flag,
    2019L, 2511L, "ESP", "FRA", "export", 100, "A",
    2019L, 2511L, "FRA", "ESP", "import", 110, "E",
    2019L, 2511L, "ESP", "DEU", "export",   0, "A",
    2019L, 2511L, "DEU", "ESP", "import",   0, "A",
    2019L, 2511L, "FRA", "DEU", "export",   0, "A",
    2019L, 2511L, "DEU", "FRA", "import",  20, "E",
    2020L, 2511L, "ESP", "UNSPECIFIED", "export", 80, "A",
    2020L, 2511L, "FRA", "UNSPECIFIED", "import", 50, "E",
    2021L, 2511L, "ESP", "FRA", "export", 60, "A",
    2021L, 2511L, "DEU", "UNSPECIFIED", "export", NA_real_, "E"
  )

  for (sc in c("log", "linear")) {
    for (cl in c("soft", "exact")) {
      res <- reconcile_trade_matrix(
        df_mix,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = sc)
      )
      b1 <- res[res$year == 2019L, ]
      testthat::expect_true(all(b1$reconcile_residual == 0))
      b2 <- res[res$year == 2020L, ]
      if (identical(cl, "exact")) {
        exp_sum <- sum(b2$value[b2$element == "export"], na.rm = TRUE)
        imp_sum <- sum(b2$value[b2$element == "import"], na.rm = TRUE)
        testthat::expect_equal(exp_sum, imp_sum, tolerance = 1e-9)
      } else {
        testthat::expect_true("reconcile_residual" %in% b2$element)
      }
      b3 <- res[res$year == 2021L, ]
      testthat::expect_true(all(b3$reconcile_residual == 0))
    }
  }

  r_mix <- whep_carry_access(
    dplyr::mutate(df_mix, data_access = "restricted")
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))
  res_r <- reconcile_trade_matrix(r_mix, closure = "soft")
  testthat::expect_identical(whep_data_access(res_r), "restricted")
})

testthat::test_that("bilateral mirror symmetry, conservation, CI ordering, and row-order invariance hold", {
  df <- tibble::tribble(
    ~year, ~item_cbs_code, ~unit,    ~polity_code, ~partner_polity_code, ~element, ~value, ~fao_flag,
    2019L, 2511L,          "tonnes", "ESP",        "FRA",                "export",  100,   "A",
    2019L, 2511L,          "tonnes", "FRA",        "ESP",                "import",  125,   "E",
    2019L, 2511L,          "tonnes", "ESP",        "DEU",                "export",   40,   "A",
    2019L, 2511L,          "tonnes", "ITA",        "PRT",                "import",   66,   "I",
    2019L, 2511L,          "tonnes", "BRA",        "ARG",                "export",    0,   "A",
    2019L, 2511L,          "tonnes", "ARG",        "BRA",                "import",   15,   "E",
    2019L, 2511L,          "tonnes", "ESP",        "UNSPECIFIED",        "export",   80,   "A",
    2019L, 2511L,          "tonnes", "DEU",        "WORLD",              "import",   45,   "E",
    2020L, 2731L,          "heads",  "FRA",        "ITA",                "export",   50,   "A",
    2020L, 2731L,          "heads",  "ITA",        "FRA",                "import",   55,   "A",
    2020L, 2731L,          "heads",  "ESP",        NA_character_,        "export",   30,   "I",
    2020L, 2731L,          "heads",  "DEU",        "TOTAL",              "import",   90,   "E"
  )

  perm <- c(12L, 5L, 9L, 2L, 11L, 1L, 8L, 4L, 10L, 3L, 7L, 6L)

  for (cl in c("soft", "exact")) {
    for (sc in c("log", "linear")) {
      res <- reconcile_trade_matrix(
        df,
        cif_fob_ratio = 1.10,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = sc)
      )
      res_perm <- reconcile_trade_matrix(
        df[perm, ],
        cif_fob_ratio = 1.10,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = sc)
      )

      testthat::expect_equal(res_perm, res, tolerance = 1e-12)

      trade <- res[res$element %in% c("export", "import"), ]
      fin <- is.finite(trade$value)
      testthat::expect_true(all(trade$value[fin] >= 0))
      testthat::expect_true(all(trade$value_lower[fin] >= 0))
      testthat::expect_true(all(
        trade$value_lower[fin] <= trade$value[fin] + 1e-12
      ))
      testthat::expect_true(all(
        trade$value[fin] <= trade$value_upper[fin] + 1e-12
      ))

      bilat <- trade[
        trade$mirror_status %in% c("both", "export_only", "import_only"),
      ]
      b_exp <- bilat[bilat$element == "export", ]
      b_imp <- bilat[bilat$element == "import", ]
      m_chk <- dplyr::inner_join(
        b_exp,
        b_imp,
        by = c(
          "year",
          "item_cbs_code",
          "unit",
          "polity_code" = "partner_polity_code",
          "partner_polity_code" = "polity_code"
        ),
        suffix = c("_e", "_i"),
        na_matches = "never",
        relationship = "one-to-one"
      )
      testthat::expect_equal(nrow(m_chk), nrow(b_exp))
      testthat::expect_equal(nrow(m_chk), nrow(b_imp))
      testthat::expect_identical(m_chk$value_e, m_chk$value_i)
      testthat::expect_identical(m_chk$mirror_status_e, m_chk$mirror_status_i)
      testthat::expect_identical(
        m_chk$mirror_conflict_e,
        m_chk$mirror_conflict_i
      )
      testthat::expect_identical(m_chk$value_sd_log_e, m_chk$value_sd_log_i)
      testthat::expect_identical(m_chk$value_lower_e, m_chk$value_lower_i)
      testthat::expect_identical(m_chk$value_upper_e, m_chk$value_upper_i)
      testthat::expect_identical(m_chk$mirror_z_e, m_chk$mirror_z_i)
      testthat::expect_identical(
        m_chk$reconcile_residual_e,
        m_chk$reconcile_residual_i
      )

      bal <- res |>
        dplyr::summarise(
          exp_tot = sum(.data$value[.data$element == "export"], na.rm = TRUE),
          imp_tot = sum(.data$value[.data$element == "import"], na.rm = TRUE),
          res_tot = sum(
            .data$value[.data$element == "reconcile_residual"],
            na.rm = TRUE
          ),
          .by = c("year", "item_cbs_code", "unit")
        )
      testthat::expect_true(
        all(abs((bal$exp_tot - bal$imp_tot) - bal$res_tot) < 1e-9)
      )
      if (identical(cl, "exact")) {
        testthat::expect_true(all(bal$res_tot == 0))
      }
    }
  }
})

testthat::test_that("data.table, grouped_df, and base data.frame inputs match tibble without mutation or attribute leaks", {
  df <- .rt_test_fixture()
  ref <- reconcile_trade_matrix(
    df,
    closure = "soft",
    include_uncertainty = TRUE
  )

  dt_unkeyed <- data.table::as.data.table(df)
  dt_unkeyed_snap <- data.table::copy(dt_unkeyed)
  res_dt <- reconcile_trade_matrix(
    dt_unkeyed,
    closure = "soft",
    include_uncertainty = TRUE
  )
  testthat::expect_identical(res_dt, ref)
  testthat::expect_identical(dt_unkeyed, dt_unkeyed_snap)
  testthat::expect_false(data.table::is.data.table(res_dt))
  testthat::expect_false(any(
    c(".internal.selfref", "sorted", "groups") %in% names(attributes(res_dt))
  ))

  dt_keyed <- data.table::as.data.table(df)
  data.table::setkeyv(dt_keyed, c("polity_code", "partner_polity_code"))
  dt_keyed_snap <- data.table::copy(dt_keyed)
  res_dtk <- reconcile_trade_matrix(
    dt_keyed,
    closure = "soft",
    include_uncertainty = TRUE
  )
  testthat::expect_identical(res_dtk, ref)
  testthat::expect_identical(dt_keyed, dt_keyed_snap)
  testthat::expect_identical(
    data.table::key(dt_keyed),
    c("polity_code", "partner_polity_code")
  )

  dt_empty <- data.table::as.data.table(df[0L, ])
  res_dt0 <- reconcile_trade_matrix(dt_empty, include_uncertainty = TRUE)
  testthat::expect_identical(
    res_dt0,
    reconcile_trade_matrix(df[0L, ], include_uncertainty = TRUE)
  )
  testthat::expect_false(data.table::is.data.table(res_dt0))

  gdf <- dplyr::group_by(df, .data$year)
  res_g <- reconcile_trade_matrix(
    gdf,
    closure = "soft",
    include_uncertainty = TRUE
  )
  testthat::expect_identical(res_g, ref)
  testthat::expect_false(dplyr::is_grouped_df(res_g))

  bdf <- as.data.frame(df, stringsAsFactors = FALSE)
  rownames(bdf) <- paste0("r_", seq_len(nrow(bdf)))
  res_b <- reconcile_trade_matrix(
    bdf,
    closure = "soft",
    include_uncertainty = TRUE
  )
  testthat::expect_identical(res_b, ref)

  dt_rest <- whep_carry_access(
    data.table::as.data.table(dplyr::mutate(df, data_access = "restricted"))
  )
  dt_rest[, data_access := NULL]
  res_dtr <- reconcile_trade_matrix(dt_rest, closure = "soft")
  testthat::expect_identical(whep_data_access(res_dtr), "restricted")
  testthat::expect_false(data.table::is.data.table(res_dtr))
  testthat::expect_false(any(
    c(".internal.selfref", "sorted") %in% names(attributes(res_dtr))
  ))
})

testthat::test_that("reconcile_trade_matrix rejects 32-bit integer overflow in year and item_cbs_code", {
  df <- .rt_test_fixture()[1L, ]

  testthat::expect_error(
    reconcile_trade_matrix(dplyr::mutate(df, year = 3e9)),
    "year"
  )
  testthat::expect_error(
    reconcile_trade_matrix(dplyr::mutate(df, year = -2147483648)),
    "year"
  )
  testthat::expect_error(
    reconcile_trade_matrix(dplyr::mutate(df, item_cbs_code = 3e9)),
    "item_cbs_code"
  )
  testthat::expect_error(
    reconcile_trade_matrix(dplyr::mutate(df, item_cbs_code = -2147483648)),
    "item_cbs_code"
  )
})

testthat::test_that("reconcile_trade_matrix rejects NaN in value and sd_col while preserving NA_real_", {
  df <- .rt_test_fixture()[1L:2L, ]

  testthat::expect_error(
    reconcile_trade_matrix(dplyr::mutate(df, value = c(NaN, 120))),
    "value"
  )
  testthat::expect_error(
    reconcile_trade_matrix(
      dplyr::mutate(df, obs_sd = c(NaN, 0.1)),
      options = list(sd_col = "obs_sd")
    ),
    "obs_sd"
  )

  ok_na <- reconcile_trade_matrix(
    dplyr::mutate(df, obs_sd = c(NA_real_, 0.1)),
    options = list(sd_col = "obs_sd")
  )
  testthat::expect_true(all(is.finite(ok_na$value)))
})

testthat::test_that("internal helpers preserve column types on 0-row and export-only inputs", {
  df0 <- .rt_test_fixture()[0L, ] |>
    dplyr::mutate(obs_sd = numeric(0))
  opts <- whep:::.rt_parse_options(list(scale = "linear", sd_col = "obs_sd"))
  prep0 <- whep:::.rt_prepare_input(df0, opts, has_unit = FALSE)
  testthat::expect_identical(typeof(prep0$partner_polity_code), "character")
  testthat::expect_identical(typeof(prep0$obs_sd), "double")

  df_exp <- .rt_test_fixture()[1L, ]
  opts_def <- whep:::.rt_parse_options(list())
  prep_e <- whep:::.rt_prepare_input(df_exp, opts_def, has_unit = FALSE)
  mp_e <- whep:::.rt_merge_bilateral_pairs(prep_e, FALSE, 1.0, opts_def)
  testthat::expect_identical(typeof(mp_e$import_sd), "double")
})

testthat::test_that("options validation rejects malformed options and reliability tables and handles extreme level", {
  df <- .rt_test_fixture()[1L:2L, ]

  testthat::expect_error(
    reconcile_trade_matrix(df, options = data.frame(scale = "log")),
    "list"
  )
  testthat::expect_error(
    reconcile_trade_matrix(df, options = list(scale = "log", scale = "linear")),
    "Duplicate"
  )
  testthat::expect_error(
    reconcile_trade_matrix(df, options = list(scale = c("log", "linear"))),
    "scale"
  )
  testthat::expect_error(
    reconcile_trade_matrix(
      df,
      options = structure(list("log"), names = NA_character_)
    ),
    "named"
  )
  testthat::expect_error(
    reconcile_trade_matrix(
      df,
      options = list(
        reliability = tibble::tibble(flag = list("A"), obs_sd_log = 0.03)
      )
    ),
    "atomic"
  )
  testthat::expect_error(
    reconcile_trade_matrix(
      df,
      options = list(
        reliability = tibble::tibble(flag = "A", obs_sd_log = "bad")
      )
    ),
    "obs_sd_log"
  )
  testthat::expect_error(
    reconcile_trade_matrix(
      df,
      options = list(
        reliability = tibble::tibble(
          flag = c("A", "A"),
          obs_sd_log = c(0.03, 0.5)
        )
      )
    ),
    "duplicate"
  )
  testthat::expect_error(
    reconcile_trade_matrix(
      df,
      options = list(
        reliability = tibble::tibble(flag = "A", obs_sd_log = -0.1)
      )
    ),
    "obs_sd_log"
  )
  testthat::expect_error(
    reconcile_trade_matrix(
      df,
      options = list(
        reliability = tibble::tibble(flag = "A", obs_sd_log = NaN)
      )
    ),
    "obs_sd_log"
  )

  df_ba <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~sd_val,
    2020L, 2511L, "ESP", NA_character_, "export", 100, 0.01,
    2020L, 2511L, "FRA", NA_character_, "export",   5, 1.00,
    2020L, 2511L, "DEU", NA_character_, "import",  80, 0.01
  )
  res_lvl <- reconcile_trade_matrix(
    df_ba,
    closure = "exact",
    include_uncertainty = TRUE,
    options = list(sd_col = "sd_val", level = 1 - 1e-16)
  )
  testthat::expect_true(all(is.finite(res_lvl$value_lower)))
  testthat::expect_true(all(is.finite(res_lvl$value_upper)))
  testthat::expect_false(any(is.nan(res_lvl$value_lower)))
  testthat::expect_false(any(is.nan(res_lvl$value_upper)))
})

testthat::test_that("restricted provenance on options$reliability propagates on non-empty and 0-row data", {
  df <- .rt_test_fixture()[1L:2L, ]
  rel_rest <- whep_carry_access(
    tibble::tibble(
      flag = c("A", "E"),
      obs_sd_log = c(0.03, 0.15),
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))

  res_nonempty <- reconcile_trade_matrix(
    df,
    options = list(reliability = rel_rest)
  )
  res_empty <- reconcile_trade_matrix(
    df[0L, ],
    options = list(reliability = rel_rest)
  )
  testthat::expect_identical(whep_data_access(res_nonempty), "restricted")
  testthat::expect_identical(whep_data_access(res_empty), "restricted")

  rel_dt <- whep_carry_access(
    data.table::data.table(
      flag = c("A", "E"),
      obs_sd_log = c(0.03, 0.15),
      data_access = "restricted"
    )
  )
  rel_dt[, data_access := NULL]
  res_rel_dt <- reconcile_trade_matrix(df, options = list(reliability = rel_dt))
  testthat::expect_identical(whep_data_access(res_rel_dt), "restricted")
  testthat::expect_false(data.table::is.data.table(res_rel_dt))
})

testthat::test_that("bilateral mirror merging stays finite under extreme SD, value overflow, and sd_floor = 0", {
  df_log_tiny <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~obs_sd,
    2020L, 2511L, "ESP", "FRA", "export", 100, 1e-200,
    2020L, 2511L, "FRA", "ESP", "import", 120, 1e-200
  )
  r_lt <- reconcile_trade_matrix(
    df_log_tiny,
    include_uncertainty = TRUE,
    options = list(scale = "log", sd_col = "obs_sd")
  )
  testthat::expect_equal(
    r_lt$value,
    rep(sqrt(100 * 120), 2L),
    tolerance = 1e-12
  )
  testthat::expect_true(all(is.finite(r_lt$value_sd_log)))
  testthat::expect_true(all(r_lt$mirror_conflict))

  df_log_huge <- dplyr::mutate(df_log_tiny, obs_sd = c(1e200, 1e200))
  r_lh <- reconcile_trade_matrix(
    df_log_huge,
    include_uncertainty = TRUE,
    options = list(scale = "log", sd_col = "obs_sd")
  )
  testthat::expect_equal(
    r_lh$value,
    rep(sqrt(100 * 120), 2L),
    tolerance = 1e-12
  )
  testthat::expect_true(all(!r_lh$mirror_conflict))

  r_lint <- reconcile_trade_matrix(
    df_log_tiny,
    include_uncertainty = TRUE,
    options = list(scale = "linear", sd_col = "obs_sd")
  )
  testthat::expect_equal(r_lint$value, c(110, 110), tolerance = 1e-12)
  testthat::expect_true(all(is.finite(r_lint$value_sd_log)))

  df_wx <- dplyr::mutate(
    df_log_tiny,
    value = c(1e150, 2e150),
    obs_sd = c(1e-100, 1e-100)
  )
  r_wx <- reconcile_trade_matrix(
    df_wx,
    include_uncertainty = TRUE,
    options = list(scale = "linear", sd_col = "obs_sd")
  )
  testthat::expect_equal(r_wx$value, c(1.5e150, 1.5e150), tolerance = 1e-12)

  df_lin_big <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "FRA", "export", 1e200, "A",
    2020L, 2511L, "FRA", "ESP", "import", 2e200, "A"
  )
  r_lb <- reconcile_trade_matrix(
    df_lin_big,
    include_uncertainty = TRUE,
    options = list(scale = "linear")
  )
  testthat::expect_equal(r_lb$value, c(1.5e200, 1.5e200), tolerance = 1e-12)

  df_sr_ovf <- dplyr::mutate(df_lin_big, value = c(1e308, 1e308))
  r_sr <- reconcile_trade_matrix(
    df_sr_ovf,
    include_uncertainty = TRUE,
    options = list(scale = "linear")
  )
  testthat::expect_equal(r_sr$value, c(1e308, 1e308), tolerance = 1e-12)

  df_zero_sf <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~obs_sd,
    2020L, 2511L, "ESP", "FRA", "export",   0, NA_real_,
    2020L, 2511L, "FRA", "ESP", "import", 100, 10
  )
  r_zsf <- reconcile_trade_matrix(
    df_zero_sf,
    include_uncertainty = TRUE,
    options = list(scale = "linear", sd_col = "obs_sd", sd_floor = 0)
  )
  testthat::expect_true(all(is.finite(r_zsf$value)))
  testthat::expect_false(any(is.nan(r_zsf$value)))

  df_one0 <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~obs_sd,
    2020L, 2511L, "ESP", "FRA", "export", 1e308, 10,
    2020L, 2511L, "FRA", "ESP", "import",     0, 0.2
  )
  r_o0 <- reconcile_trade_matrix(
    df_one0,
    include_uncertainty = TRUE,
    options = list(scale = "log", sd_col = "obs_sd")
  )
  testthat::expect_true(all(is.finite(r_o0$value)))
  testthat::expect_gt(r_o0$value[1L], 0)
  testthat::expect_lt(r_o0$value[1L], 1e308)

  rel_big <- tibble::tibble(flag = c("A", "E"), obs_sd_log = c(10, 5))
  df_lin_sd_ovf <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "FRA", "export", 1e308, "A",
    2020L, 2511L, "FRA", "ESP", "import", 5e307, "E"
  )
  r_lso <- reconcile_trade_matrix(
    df_lin_sd_ovf,
    include_uncertainty = TRUE,
    options = list(scale = "linear", reliability = rel_big)
  )
  testthat::expect_true(all(is.finite(r_lso$value)))
  testthat::expect_true(all(is.finite(r_lso$value_sd_log)))
})

testthat::test_that("CIF/FOB conversion overflow aborts loudly instead of dropping finite imports", {
  df_bilat <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value,
    2020L, 2511L, "ESP", "FRA", "export", 100,
    2020L, 2511L, "FRA", "ESP", "import", 1e305
  )
  testthat::expect_error(
    reconcile_trade_matrix(df_bilat, cif_fob_ratio = 1e-10),
    "cif_fob_ratio"
  )

  df_unspec <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value,
    2020L, 2511L, "DEU", "UNSPECIFIED", "import", 1e305
  )
  testthat::expect_error(
    reconcile_trade_matrix(df_unspec, cif_fob_ratio = 1e-10),
    "cif_fob_ratio"
  )

  df_sd_ovf <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~obs_sd,
    2020L, 2511L, "FRA", "ESP", "import", 100, 1e305
  )
  testthat::expect_error(
    reconcile_trade_matrix(
      df_sd_ovf,
      cif_fob_ratio = 1e-10,
      options = list(scale = "linear", sd_col = "obs_sd")
    ),
    "cif_fob_ratio"
  )
})

testthat::test_that("world block reconciliation handles extreme value and SD scales without crashing or false infeasibility", {
  df_huge <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "UNSPECIFIED", "export", 1e200, "A",
    2020L, 2511L, "DEU", "UNSPECIFIED", "import", 5e199, "E"
  )
  for (cl in c("soft", "exact")) {
    r <- reconcile_trade_matrix(
      df_huge,
      closure = cl,
      include_uncertainty = TRUE
    )
    testthat::expect_true(all(is.finite(r$value)))
    e_sum <- sum(r$value[r$element == "export"])
    i_sum <- sum(r$value[r$element == "import"])
    r_sum <- sum(r$value[r$element == "reconcile_residual"])
    testthat::expect_lt(abs((e_sum - i_sum) - r_sum) / 1e200, 1e-12)
  }

  df_ws <- dplyr::mutate(df_huge, value = c(1e308, 1e308))
  r_ws <- reconcile_trade_matrix(
    df_ws,
    closure = "soft",
    include_uncertainty = TRUE
  )
  testthat::expect_equal(
    r_ws$value[r_ws$element == "export"],
    1e308,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    r_ws$value[r_ws$element == "import"],
    1e308,
    tolerance = 1e-12
  )

  df_sd_ovf <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~obs_sd,
    2020L, 2511L, "ESP", "UNSPECIFIED", "export", 1e308, 10,
    2020L, 2511L, "DEU", "UNSPECIFIED", "import", 5e307,  5
  )
  r_sdo <- reconcile_trade_matrix(
    df_sd_ovf,
    closure = "exact",
    include_uncertainty = TRUE,
    options = list(scale = "log", sd_col = "obs_sd")
  )
  testthat::expect_true(all(is.finite(r_sdo$value)))
  testthat::expect_true(all(is.finite(r_sdo$value_sd_log)))
  testthat::expect_lt(
    abs(
      r_sdo$value[r_sdo$element == "export"] -
        r_sdo$value[r_sdo$element == "import"]
    ) /
      1e308,
    1e-12
  )

  df_tiny_sd <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~obs_sd,
    2020L, 2511L, "ESP", "UNSPECIFIED", "export", 100, 1e-200,
    2020L, 2511L, "DEU", "UNSPECIFIED", "import",  50, 1e-200
  )
  r_ts_ex <- testthat::expect_no_warning(
    reconcile_trade_matrix(
      df_tiny_sd,
      closure = "exact",
      include_uncertainty = TRUE,
      options = list(scale = "linear", sd_col = "obs_sd")
    )
  )
  testthat::expect_equal(r_ts_ex$value, c(75, 75), tolerance = 1e-12)
  testthat::expect_equal(r_ts_ex$reconcile_residual, c(0, 0))

  r_ts_sf <- testthat::expect_no_warning(
    reconcile_trade_matrix(
      df_tiny_sd,
      closure = "soft",
      include_uncertainty = TRUE,
      options = list(
        scale = "linear",
        sd_col = "obs_sd",
        discrepancy_rel_sd = 1e-200
      )
    )
  )
  e_sf <- sum(r_ts_sf$value[r_ts_sf$element == "export"])
  i_sf <- sum(r_ts_sf$value[r_ts_sf$element == "import"])
  d_sf <- sum(r_ts_sf$value[r_ts_sf$element == "reconcile_residual"])
  testthat::expect_lt(abs((e_sf - i_sf) - d_sf), 1e-9)

  df_tiny_val <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "UNSPECIFIED", "export", 1e-200, "A",
    2020L, 2511L, "DEU", "UNSPECIFIED", "import", 5e-201, "E"
  )
  r_tv <- testthat::expect_no_warning(
    reconcile_trade_matrix(
      df_tiny_val,
      closure = "exact",
      include_uncertainty = TRUE,
      options = list(sd_floor = 0)
    )
  )
  testthat::expect_lt(
    abs(
      r_tv$value[r_tv$element == "export"] -
        r_tv$value[r_tv$element == "import"]
    ) /
      1e-200,
    1e-12
  )

  df_b_ovf <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~partner_polity_code, ~element, ~value, ~flag,
    2020L, 2511L, "ESP", "FRA",         "export", 1e308, "A",
    2020L, 2511L, "FRA", "ESP",         "import", 1e308, "E",
    2020L, 2511L, "DEU", "ITA",         "export", 1e308, "A",
    2020L, 2511L, "ITA", "DEU",         "import", 1e308, "E",
    2020L, 2511L, "ESP", "UNSPECIFIED", "export", 1e308, "A",
    2020L, 2511L, "DEU", "UNSPECIFIED", "import", 5e307, "E"
  )
  r_bo <- reconcile_trade_matrix(
    df_b_ovf,
    closure = "soft",
    include_uncertainty = TRUE
  )
  testthat::expect_true(all(is.finite(r_bo$value)))

  b_empty <- whep:::.rt_empty_work_rows(c("year", "item_cbs_code"))
  u_infeas <- tibble::tibble(
    year = c(2020L, 2020L),
    item_cbs_code = c(2511L, 2511L),
    polity_code = c("ESP", "DEU"),
    partner_polity_code = c("UNSPECIFIED", "UNSPECIFIED"),
    element = c("export", "import"),
    value = c(100, 50),
    mirror_status = c("unallocated", "unallocated"),
    mirror_conflict = c(FALSE, FALSE),
    reconcile_residual = c(0, 0),
    value_sd_log = c(0, 0),
    value_lower = c(100, 50),
    value_upper = c(100, 50),
    mirror_z = c(NA_real_, NA_real_),
    export_reported = c(100, NA_real_),
    import_reported_fob = c(NA_real_, 50),
    sd_lin = c(0, 0),
    obs_sd = c(0, 0),
    sd_is_linear = c(TRUE, TRUE),
    bound_active = c(FALSE, FALSE)
  )
  testthat::expect_warning(
    whep:::.rt_reconcile_world_blocks(
      b_empty,
      u_infeas,
      c("year", "item_cbs_code"),
      "exact",
      whep:::.rt_parse_options(list())
    ),
    "2020\\|2511"
  )
})

testthat::test_that("internal helpers handle data.table safely and reject list-columns", {
  df <- .rt_test_fixture()[1L:2L, ]
  opts <- whep:::.rt_parse_options(list())
  prep_dt <- data.table::as.data.table(whep:::.rt_prepare_input(
    df,
    opts,
    FALSE
  ))

  testthat::expect_identical(
    whep:::.rt_block_key_str(prep_dt, c("year", "item_cbs_code")),
    c("2020\r2511", "2020\r2511")
  )
  mp_dt <- whep:::.rt_merge_bilateral_pairs(prep_dt, FALSE, 1.0, opts)
  testthat::expect_equal(nrow(mp_dt), 1L)
  un_dt <- whep:::.rt_prepare_unallocated_rows(
    prep_dt,
    c("year", "item_cbs_code"),
    1.0,
    opts
  )
  testthat::expect_equal(nrow(un_dt), 2L)

  df_lc_pol <- tibble::tibble(
    year = 2020L,
    item_cbs_code = 2511L,
    polity_code = list(c("ESP", "FRA")),
    partner_polity_code = "DEU",
    element = "export",
    value = 100
  )
  testthat::expect_error(reconcile_trade_matrix(df_lc_pol), "polity_code")

  df_lc_prt <- tibble::tibble(
    year = 2020L,
    item_cbs_code = 2511L,
    polity_code = "ESP",
    partner_polity_code = list(c("FRA", "DEU")),
    element = "export",
    value = 100
  )
  testthat::expect_error(
    reconcile_trade_matrix(df_lc_prt),
    "partner_polity_code"
  )

  df_lc_unit <- tibble::tibble(
    year = 2020L,
    item_cbs_code = 2511L,
    unit = list(c("t", "kg")),
    polity_code = "ESP",
    partner_polity_code = "FRA",
    element = "export",
    value = 100
  )
  testthat::expect_error(reconcile_trade_matrix(df_lc_unit), "unit")

  df_lc_elem <- tibble::tibble(
    year = 2020L,
    item_cbs_code = 2511L,
    polity_code = "ESP",
    partner_polity_code = "FRA",
    element = list("export"),
    value = 100
  )
  testthat::expect_error(reconcile_trade_matrix(df_lc_elem), "element")

  df_lc_flag <- tibble::tibble(
    year = 2020L,
    item_cbs_code = 2511L,
    polity_code = "ESP",
    partner_polity_code = "FRA",
    element = "export",
    value = 100,
    fao_flag = list("A")
  )
  testthat::expect_error(reconcile_trade_matrix(df_lc_flag), "fao_flag")
})
