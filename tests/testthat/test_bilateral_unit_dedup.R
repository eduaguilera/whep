# Offline tests for opt-in unit-aware export-preference deduplication and
# `diagnose_bilateral_unit_dedup()` (whep#2000).

.bud_test_raw_btd <- function() {
  # 2016 chickens (1053, live animal) across 3 polities (FRA, DEU, ESP):
  # - FRA -> DEU: exporter reports heads (10000), importer reports tonnes (20)
  #   -> cross-unit mirror; legacy drops DEU's tonnes import row.
  # - FRA -> ESP: exporter reports tonnes (30), importer reports heads (15000)
  #   -> cross-unit mirror; legacy drops ESP's heads import row.
  # - DEU -> ESP: both report heads (export 5000, import 4800) AND both report
  #   tonnes (export 10, import 9) -> same-unit mirrors; BOTH policies keep
  #   only the export rows (5000 heads, 10 tonnes) and drop import mirrors.
  # 2016 wheat (2511, non-live crop):
  # - FRA -> DEU: export 500 tonnes, import 490 tonnes -> same-unit mirror only.
  tibble::tribble(
    ~year, ~reporting_polity_code, ~partner_polity_code, ~element, ~item_cbs_code, ~unit,    ~value,
    2016L, "FRA-1919-2025",        "DEU-1990-2025",      "export", 1053L,          "heads",  10000,
    2016L, "DEU-1990-2025",        "FRA-1919-2025",      "import", 1053L,          "tonnes", 20,
    2016L, "FRA-1919-2025",        "ESP-1800-2025",      "export", 1053L,          "tonnes", 30,
    2016L, "ESP-1800-2025",        "FRA-1919-2025",      "import", 1053L,          "heads",  15000,
    2016L, "DEU-1990-2025",        "ESP-1800-2025",      "export", 1053L,          "heads",  5000,
    2016L, "ESP-1800-2025",        "DEU-1990-2025",      "import", 1053L,          "heads",  4800,
    2016L, "DEU-1990-2025",        "ESP-1800-2025",      "export", 1053L,          "tonnes", 10,
    2016L, "ESP-1800-2025",        "DEU-1990-2025",      "import", 1053L,          "tonnes", 9,
    2016L, "FRA-1919-2025",        "DEU-1990-2025",      "export", 2511L,          "tonnes", 500,
    2016L, "DEU-1990-2025",        "FRA-1919-2025",      "import", 2511L,          "tonnes", 490
  )
}

.bud_test_cbs_2016 <- function() {
  # Multi-exporter/multi-importer 2016 live-animal CBS so IPF partner shares
  # have genuine degrees of freedom and shift when a bilateral seed cell is
  # dropped vs preserved.
  tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,    ~export, ~import,
    2016L, 1053L,          "FRA-1919-2025", "heads",  25000,   0,
    2016L, 1053L,          "DEU-1990-2025", "heads",  15000,   15000,
    2016L, 1053L,          "ESP-1800-2025", "heads",  0,       25000,
    2016L, 2511L,          "FRA-1919-2025", "tonnes", 500,     0,
    2016L, 2511L,          "DEU-1990-2025", "tonnes", 0,       500,
    2016L, 2511L,          "ESP-1800-2025", "tonnes", 0,       0
  )
}

testthat::test_that("legacy_unitless reproduces exact cross-unit mirror drops and stays default", {
  raw <- .bud_test_raw_btd()

  default_clean <- whep:::.clean_bilateral_trade(raw, resolve_legacy = TRUE)
  legacy_clean <- whep:::.clean_bilateral_trade(
    raw,
    resolve_legacy = TRUE,
    dedup_unit_policy = "legacy_unitless"
  )

  testthat::expect_identical(default_clean, legacy_clean)

  # Out of 10 input rows:
  # - 3 same-unit import mirrors dropped (DEU->ESP heads 4800, DEU->ESP
  #   tonnes 9, FRA->DEU wheat 490)
  # - 2 cross-unit import mirrors ALSO dropped (FRA->DEU tonnes 20, FRA->ESP
  #   heads 15000)
  # Leaving 5 rows.
  testthat::expect_equal(nrow(legacy_clean), 5L)
  testthat::expect_false(any(
    legacy_clean$from_code == "FRA-1919-2025" &
      legacy_clean$to_code == "DEU-1990-2025" &
      legacy_clean$item_cbs_code == 1053L &
      legacy_clean$unit == "tonnes"
  ))
  testthat::expect_false(any(
    legacy_clean$from_code == "FRA-1919-2025" &
      legacy_clean$to_code == "ESP-1800-2025" &
      legacy_clean$item_cbs_code == 1053L &
      legacy_clean$unit == "heads"
  ))
})

testthat::test_that("by_unit preserves cross-unit mirrors while deduplicating same-unit mirrors", {
  raw <- .bud_test_raw_btd()

  by_unit_clean <- whep:::.clean_bilateral_trade(
    raw,
    resolve_legacy = TRUE,
    dedup_unit_policy = "by_unit"
  )

  # Keeps 7 rows: the 5 export rows plus both cross-unit import mirrors, while
  # still dropping all 3 same-unit import mirrors (4800 heads, 9 t, 490 t).
  testthat::expect_equal(nrow(by_unit_clean), 7L)

  fra_deu_t <- dplyr::filter(
    by_unit_clean,
    .data$from_code == "FRA-1919-2025",
    .data$to_code == "DEU-1990-2025",
    .data$item_cbs_code == 1053L,
    .data$unit == "tonnes"
  )
  testthat::expect_equal(nrow(fra_deu_t), 1L)
  testthat::expect_equal(fra_deu_t$value, 20)

  fra_esp_h <- dplyr::filter(
    by_unit_clean,
    .data$from_code == "FRA-1919-2025",
    .data$to_code == "ESP-1800-2025",
    .data$item_cbs_code == 1053L,
    .data$unit == "heads"
  )
  testthat::expect_equal(nrow(fra_esp_h), 1L)
  testthat::expect_equal(fra_esp_h$value, 15000)

  # Same-unit mirrors still prefer export over import.
  deu_esp_h <- dplyr::filter(
    by_unit_clean,
    .data$from_code == "DEU-1990-2025",
    .data$to_code == "ESP-1800-2025",
    .data$item_cbs_code == 1053L,
    .data$unit == "heads"
  )
  testthat::expect_equal(deu_esp_h$value, 5000)

  deu_esp_t <- dplyr::filter(
    by_unit_clean,
    .data$from_code == "DEU-1990-2025",
    .data$to_code == "ESP-1800-2025",
    .data$item_cbs_code == 1053L,
    .data$unit == "tonnes"
  )
  testthat::expect_equal(deu_esp_t$value, 10)

  # Head vs heads synonyms normalize before by_unit deduplication.
  syn_raw <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~element, ~item_cbs_code, ~unit,   ~value,
    2016L, "FRA-1919-2025", "DEU-1990-2025",      "export", 1053L,          "Head",  1000,
    2016L, "DEU-1990-2025", "FRA-1919-2025",      "import", 1053L,          "heads", 950
  )
  syn_clean <- whep:::.clean_bilateral_trade(
    syn_raw,
    dedup_unit_policy = "by_unit"
  )
  testthat::expect_equal(nrow(syn_clean), 1L)
  testthat::expect_equal(syn_clean$unit, "heads")
  testthat::expect_equal(syn_clean$value, 1000)
})

testthat::test_that("get_bilateral_trade honors dedup_unit_policy and shifts 2016 live-animal IPF shares", {
  # 4-polity 2016 live-animal (1053) network with multiple importers per
  # exporter so IPF has genuine partner-share degrees of freedom.
  raw <- tibble::tribble(
    ~year, ~reporting_polity_code, ~partner_polity_code, ~element, ~item_cbs_code, ~unit,    ~value,
    2016L, "FRA-1919-2025",        "DEU-1990-2025",      "export", 1053L,          "heads",  10000,
    2016L, "DEU-1990-2025",        "FRA-1919-2025",      "import", 1053L,          "tonnes", 20,
    2016L, "FRA-1919-2025",        "ESP-1800-2025",      "export", 1053L,          "tonnes", 30,
    2016L, "ESP-1800-2025",        "FRA-1919-2025",      "import", 1053L,          "heads",  15000,
    2016L, "FRA-1919-2025",        "NLD-1830-2025",      "export", 1053L,          "heads",  5000,
    2016L, "FRA-1919-2025",        "NLD-1830-2025",      "export", 1053L,          "tonnes", 10,
    2016L, "DEU-1990-2025",        "ESP-1800-2025",      "export", 1053L,          "heads",  10000,
    2016L, "DEU-1990-2025",        "NLD-1830-2025",      "export", 1053L,          "heads",  10000,
    2016L, "DEU-1990-2025",        "ESP-1800-2025",      "export", 1053L,          "tonnes", 10,
    2016L, "DEU-1990-2025",        "NLD-1830-2025",      "export", 1053L,          "tonnes", 40,
    2016L, "NLD-1830-2025",        "DEU-1990-2025",      "export", 1053L,          "heads",  10000,
    2016L, "NLD-1830-2025",        "ESP-1800-2025",      "export", 1053L,          "heads",  5000,
    2016L, "NLD-1830-2025",        "DEU-1990-2025",      "export", 1053L,          "tonnes", 5,
    2016L, "NLD-1830-2025",        "ESP-1800-2025",      "export", 1053L,          "tonnes", 25
  )
  cbs <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,   ~export, ~import,
    2016L, 1053L,          "FRA-1919-2025", "heads", 30000,   0,
    2016L, 1053L,          "DEU-1990-2025", "heads", 20000,   20000,
    2016L, 1053L,          "ESP-1800-2025", "heads", 0,       30000,
    2016L, 1053L,          "NLD-1830-2025", "heads", 15000,   15000
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(...) raw,
    .package = "whep"
  )

  bt_default <- suppressWarnings(get_bilateral_trade(cbs = cbs))
  bt_legacy <- suppressWarnings(get_bilateral_trade(
    cbs = cbs,
    dedup_unit_policy = "legacy_unitless"
  ))
  bt_by_unit <- suppressWarnings(get_bilateral_trade(
    cbs = cbs,
    dedup_unit_policy = "by_unit"
  ))

  testthat::expect_identical(bt_default, bt_legacy)
  testthat::expect_named(
    bt_by_unit,
    c(
      "year",
      "item_cbs_code",
      "bilateral_trade",
      "has_cbs_totals",
      "method_items_not_in_cbs",
      "unit",
      "seed_unit",
      "method_seed_unit"
    )
  )

  m_leg <- bt_legacy$bilateral_trade[[1L]]
  m_uni <- bt_by_unit$bilateral_trade[[1L]]
  # Under legacy_unitless, FRA->ESP (15000 heads) was dropped and estimated at
  # 10% trust factor; under by_unit, the exact observed cell is restored.
  testthat::expect_gt(max(abs(m_uni - m_leg)), 1000)
  testthat::expect_gt(
    m_uni["FRA-1919-2025", "ESP-1800-2025"],
    m_leg["FRA-1919-2025", "ESP-1800-2025"]
  )

  # Under tonnes seeding, FRA->DEU (20 tonnes) was dropped under legacy and
  # restored under by_unit, shifting balanced shares by thousands of heads.
  bt_t_leg <- suppressWarnings(get_bilateral_trade(
    cbs = cbs,
    method_seed_unit = "tonnes",
    dedup_unit_policy = "legacy_unitless"
  ))
  bt_t_uni <- suppressWarnings(get_bilateral_trade(
    cbs = cbs,
    method_seed_unit = "tonnes",
    dedup_unit_policy = "by_unit"
  ))
  testthat::expect_gt(
    max(abs(bt_t_uni$bilateral_trade[[1L]] - bt_t_leg$bilateral_trade[[1L]])),
    1000
  )
})

testthat::test_that("diagnose_bilateral_unit_dedup reports exact schema, conservation, and IPF shifts", {
  raw <- tibble::tribble(
    ~year, ~reporting_polity_code, ~partner_polity_code, ~element, ~item_cbs_code, ~unit,    ~value,
    2016L, "FRA-1919-2025",        "DEU-1990-2025",      "export", 1053L,          "heads",  10000,
    2016L, "DEU-1990-2025",        "FRA-1919-2025",      "import", 1053L,          "tonnes", 20,
    2016L, "FRA-1919-2025",        "ESP-1800-2025",      "export", 1053L,          "tonnes", 30,
    2016L, "ESP-1800-2025",        "FRA-1919-2025",      "import", 1053L,          "heads",  15000,
    2016L, "DEU-1990-2025",        "ESP-1800-2025",      "export", 1053L,          "heads",  10000,
    2016L, "ESP-1800-2025",        "DEU-1990-2025",      "import", 1053L,          "heads",  9800,
    2016L, "DEU-1990-2025",        "FRA-1919-2025",      "export", 1053L,          "heads",  5000,
    2016L, "DEU-1990-2025",        "ESP-1800-2025",      "export", 1053L,          "tonnes", 10,
    2016L, "DEU-1990-2025",        "FRA-1919-2025",      "export", 1053L,          "tonnes", 5,
    2016L, "ESP-1800-2025",        "DEU-1990-2025",      "export", 1053L,          "heads",  5000,
    2016L, "ESP-1800-2025",        "DEU-1990-2025",      "export", 1053L,          "tonnes", 50,
    2016L, "FRA-1919-2025",        "DEU-1990-2025",      "export", 2511L,          "tonnes", 500,
    2016L, "DEU-1990-2025",        "FRA-1919-2025",      "import", 2511L,          "tonnes", 490
  )
  cbs <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,    ~export, ~import,
    2016L, 1053L,          "FRA-1919-2025", "heads",  25000,   5000,
    2016L, 1053L,          "DEU-1990-2025", "heads",  15000,   15000,
    2016L, 1053L,          "ESP-1800-2025", "heads",  5000,    25000,
    2016L, 2511L,          "FRA-1919-2025", "tonnes", 500,     0,
    2016L, 2511L,          "DEU-1990-2025", "tonnes", 0,       500,
    2016L, 2511L,          "ESP-1800-2025", "tonnes", 0,       0
  )

  diag_target <- diagnose_bilateral_unit_dedup(
    raw,
    cbs,
    method_seed_unit = "target"
  )
  testthat::expect_named(
    diag_target,
    c("by_year_item_unit", "by_unit", "ipf_shifts", "summary")
  )

  # Exact row and value conservation on by_year_item_unit.
  yiu <- diag_target$by_year_item_unit
  testthat::expect_equal(nrow(yiu), 3L)
  testthat::expect_equal(
    yiu$n_rows_legacy + yiu$n_rows_dropped,
    yiu$n_rows_by_unit
  )
  testthat::expect_equal(
    yiu$value_legacy + yiu$value_dropped,
    yiu$value_by_unit,
    tolerance = 1e-12
  )

  # Exact rollup conservation on by_unit and summary.
  bu <- diag_target$by_unit
  s <- diag_target$summary
  testthat::expect_equal(nrow(bu), 2L)
  testthat::expect_equal(
    bu$n_rows_legacy + bu$n_rows_dropped,
    bu$n_rows_by_unit
  )
  testthat::expect_equal(sum(bu$n_rows_dropped), s$n_rows_dropped)
  testthat::expect_equal(
    s$n_rows_dropped_heads + s$n_rows_dropped_tonnes + s$n_rows_dropped_other,
    s$n_rows_dropped
  )
  testthat::expect_equal(s$n_rows_input, nrow(raw))
  testthat::expect_equal(s$n_rows_by_unit, 11L)
  testthat::expect_equal(s$n_rows_legacy, 9L)
  testthat::expect_equal(s$n_rows_dropped, 2L)
  testthat::expect_equal(s$n_rows_dropped_heads, 1L)
  testthat::expect_equal(s$n_rows_dropped_tonnes, 1L)
  testthat::expect_equal(s$value_dropped_heads, 15000)
  testthat::expect_equal(s$value_dropped_tonnes, 20)
  testthat::expect_equal(s$n_items_affected, 1L)
  testthat::expect_equal(s$n_live_items_affected, 1L)
  testthat::expect_equal(s$n_non_live_items_affected, 0L)
  testthat::expect_equal(s$year_min_dropped, 2016L)
  testthat::expect_equal(s$year_max_dropped, 2016L)

  # Downstream IPF shifts: 1053 shifts, 2511 is strictly unchanged.
  ipf <- diag_target$ipf_shifts
  testthat::expect_equal(nrow(ipf), 2L)
  r_1053 <- dplyr::filter(ipf, .data$item_cbs_code == 1053L)
  r_2511 <- dplyr::filter(ipf, .data$item_cbs_code == 2511L)
  testthat::expect_true(r_1053$shares_shifted)
  testthat::expect_equal(r_1053$n_seed_rows_dropped, 1L)
  testthat::expect_gt(r_1053$export_weighted_tvd, 0)
  testthat::expect_false(r_2511$shares_shifted)
  testthat::expect_equal(r_2511$n_seed_rows_dropped, 0L)
  testthat::expect_equal(r_2511$export_weighted_tvd, 0)
  testthat::expect_equal(s$n_matrices_evaluated, 2L)
  testthat::expect_equal(s$n_matrices_shifted, 1L)

  # Under tonnes seeding, 1053 also shifts via the dropped 20-tonne flow.
  diag_tonnes <- diagnose_bilateral_unit_dedup(
    raw,
    cbs,
    method_seed_unit = "tonnes"
  )
  r_1053_t <- dplyr::filter(
    diag_tonnes$ipf_shifts,
    .data$item_cbs_code == 1053L
  )
  testthat::expect_true(r_1053_t$shares_shifted)
  testthat::expect_equal(r_1053_t$seed_unit_by_unit, "tonnes")
  testthat::expect_gt(r_1053_t$export_weighted_tvd, 0)
})

testthat::test_that("diagnose_bilateral_unit_dedup handles clean zero-drop, empty, and seedless-recovery inputs", {
  # Clean input with zero cross-unit drops (only same-unit mirrors).
  clean_raw <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~element, ~item_cbs_code, ~unit,    ~value,
    2016L, "FRA-1919-2025", "DEU-1990-2025",      "export", 2511L,          "tonnes", 500,
    2016L, "DEU-1990-2025", "FRA-1919-2025",      "import", 2511L,          "tonnes", 495,
    2016L, "FRA-1919-2025", "ESP-1800-2025",      "export", 1053L,          "heads",  12000,
    2016L, "ESP-1800-2025", "FRA-1919-2025",      "import", 1053L,          "heads",  11800
  )
  cbs <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,    ~export, ~import,
    2016L, 2511L,          "FRA-1919-2025", "tonnes", 500,     0,
    2016L, 2511L,          "DEU-1990-2025", "tonnes", 0,       500,
    2016L, 1053L,          "FRA-1919-2025", "heads",  12000,   0,
    2016L, 1053L,          "ESP-1800-2025", "heads",  0,       12000
  )

  diag_clean <- diagnose_bilateral_unit_dedup(clean_raw, cbs)
  testthat::expect_equal(diag_clean$summary$n_rows_dropped, 0L)
  testthat::expect_equal(diag_clean$summary$value_dropped_heads, 0)
  testthat::expect_equal(diag_clean$summary$value_dropped_tonnes, 0)
  testthat::expect_equal(diag_clean$summary$n_items_affected, 0L)
  testthat::expect_true(is.na(diag_clean$summary$year_min_dropped))
  testthat::expect_true(is.na(diag_clean$summary$year_max_dropped))
  testthat::expect_equal(diag_clean$summary$n_matrices_shifted, 0L)
  testthat::expect_equal(diag_clean$summary$max_export_weighted_tvd, 0)
  testthat::expect_true(all(diag_clean$by_year_item_unit$n_rows_dropped == 0L))
  testthat::expect_true(all(diag_clean$by_year_item_unit$value_dropped == 0))

  # Without CBS (compute_ipf = FALSE by default).
  diag_no_cbs <- diagnose_bilateral_unit_dedup(clean_raw)
  testthat::expect_false(diag_no_cbs$summary$has_cbs)
  testthat::expect_equal(nrow(diag_no_cbs$ipf_shifts), 0L)
  testthat::expect_true(is.na(diag_no_cbs$summary$max_export_weighted_tvd))

  # Empty 0-row input returns typed empty tables and zero summary.
  empty_raw <- clean_raw[0L, ]
  diag_empty <- diagnose_bilateral_unit_dedup(empty_raw)
  testthat::expect_equal(nrow(diag_empty$by_year_item_unit), 0L)
  testthat::expect_equal(nrow(diag_empty$by_unit), 0L)
  testthat::expect_equal(nrow(diag_empty$ipf_shifts), 0L)
  testthat::expect_equal(diag_empty$summary$n_rows_input, 0L)
  testthat::expect_equal(diag_empty$summary$n_rows_dropped, 0L)

  # Complete matrix recovery when legacy drops the sole tonnes seed row.
  sole_raw <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~element, ~item_cbs_code, ~unit,    ~value,
    2016L, "FRA-1919-2025", "DEU-1990-2025",      "export", 1053L,          "heads",  10000,
    2016L, "DEU-1990-2025", "FRA-1919-2025",      "import", 1053L,          "tonnes", 20
  )
  sole_cbs <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,   ~export, ~import,
    2016L, 1053L,          "FRA-1919-2025", "heads", 10000,   0,
    2016L, 1053L,          "DEU-1990-2025", "heads", 0,       10000
  )
  diag_rec <- diagnose_bilateral_unit_dedup(
    sole_raw,
    sole_cbs,
    method_seed_unit = "tonnes"
  )
  testthat::expect_equal(nrow(diag_rec$ipf_shifts), 1L)
  testthat::expect_false(diag_rec$ipf_shifts$has_matrix_legacy)
  testthat::expect_true(diag_rec$ipf_shifts$has_matrix_by_unit)
  testthat::expect_equal(diag_rec$ipf_shifts$export_weighted_tvd, 1)
  testthat::expect_true(diag_rec$ipf_shifts$shares_shifted)
})

testthat::test_that("diagnose_bilateral_unit_dedup separates non-live items and passes pointblank checks", {
  testthat::skip_if_not_installed("pointblank")

  raw_non_live <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~element, ~item_cbs_code, ~unit,    ~value,
    2018L, "FRA-1919-2025", "DEU-1990-2025",      "export", 2511L,          "tonnes", 100,
    2018L, "DEU-1990-2025", "FRA-1919-2025",      "import", 2511L,          "litres", 50
  )
  diag <- diagnose_bilateral_unit_dedup(raw_non_live)

  testthat::expect_equal(diag$summary$n_live_items_affected, 0L)
  testthat::expect_equal(diag$summary$n_non_live_items_affected, 1L)
  testthat::expect_equal(diag$summary$n_rows_dropped_other, 1L)

  pointblank::expect_col_exists(
    diag$by_year_item_unit,
    c(
      "year",
      "item_cbs_code",
      "unit",
      "n_rows_legacy",
      "n_rows_by_unit",
      "n_rows_dropped",
      "value_dropped"
    )
  )
  pointblank::expect_col_vals_gte(diag$by_year_item_unit, "n_rows_dropped", 0L)
  pointblank::expect_col_vals_gte(diag$by_year_item_unit, "value_dropped", 0)
  pointblank::expect_col_vals_not_null(
    diag$summary,
    c("n_rows_input", "n_rows_legacy", "n_rows_by_unit", "n_rows_dropped")
  )
})

testthat::test_that("flow-direction unit policy validates inputs and handles edge keys", {
  # Invalid dedup_unit_policy aborts via rlang::arg_match().
  testthat::expect_error(
    get_bilateral_trade(example = TRUE, dedup_unit_policy = "invalid_policy"),
    "must be one of"
  )
  testthat::expect_error(
    whep:::.clean_bilateral_trade(
      .bud_test_raw_btd(),
      dedup_unit_policy = "invalid_policy"
    ),
    "must be one of"
  )
  testthat::expect_error(
    whep:::.prefer_flow_direction(
      tibble::tibble(
        from_code = "A",
        to_code = "B",
        year = 2016L,
        item_cbs_code = 1053L,
        element = "export",
        unit = "heads",
        value = 1
      ),
      "export",
      dedup_unit_policy = "invalid_policy"
    ),
    "must be one of"
  )

  # Missing `unit` column aborts loudly under "by_unit", even on all-export
  # tables that otherwise hit the early return.
  no_unit <- tibble::tibble(
    from_code = "A",
    to_code = "B",
    year = 2016L,
    item_cbs_code = 1053L,
    element = "export",
    value = 10
  )
  testthat::expect_error(
    whep:::.prefer_flow_direction(
      no_unit,
      "export",
      dedup_unit_policy = "by_unit"
    ),
    class = "whep_btd_missing_unit"
  )
  testthat::expect_error(
    whep:::.flow_direction_key(no_unit, include_unit = TRUE),
    class = "whep_btd_missing_unit"
  )

  # NA unit values stay distinct from concrete unit strings under by_unit.
  na_unit <- tibble::tribble(
    ~from_code, ~to_code, ~year, ~item_cbs_code, ~element, ~unit,        ~value,
    "A",        "B",      2016L, 1053L,          "export", "heads",      10,
    "A",        "B",      2016L, 1053L,          "import", NA_character_, 5,
    "A",        "C",      2016L, 1053L,          "export", NA_character_, 7,
    "A",        "C",      2016L, 1053L,          "import", NA_character_, 6
  )
  dedup_na <- whep:::.prefer_flow_direction(
    na_unit,
    "export",
    dedup_unit_policy = "by_unit"
  )
  testthat::expect_equal(nrow(dedup_na), 3L)
  testthat::expect_equal(dedup_na$value, c(10, 5, 7))

  # Diagnostic input validation aborts loudly.
  testthat::expect_error(
    diagnose_bilateral_unit_dedup("not_a_df"),
    class = "whep_bud_invalid_arg"
  )
  testthat::expect_error(
    diagnose_bilateral_unit_dedup(.bud_test_raw_btd(), cbs = "not_a_df"),
    class = "whep_bud_invalid_arg"
  )
  testthat::expect_error(
    diagnose_bilateral_unit_dedup(
      .bud_test_raw_btd(),
      cbs = NULL,
      compute_ipf = TRUE
    ),
    class = "whep_bud_invalid_arg"
  )
  testthat::expect_error(
    diagnose_bilateral_unit_dedup(
      .bud_test_raw_btd(),
      live_animal_codes = c(1053, NA)
    ),
    class = "whep_bud_invalid_arg"
  )
  testthat::expect_error(
    diagnose_bilateral_unit_dedup(
      .bud_test_raw_btd(),
      method_seed_unit = "bad_method"
    ),
    "must be one of"
  )
  testthat::expect_error(
    diagnose_bilateral_unit_dedup(
      dplyr::select(.bud_test_raw_btd(), -"element")
    ),
    class = "whep_btd_schema"
  )
  testthat::expect_error(
    diagnose_bilateral_unit_dedup(
      .bud_test_raw_btd(),
      cbs = dplyr::select(.bud_test_cbs_2016(), -"unit")
    ),
    class = "whep_bud_missing_cols"
  )
})
