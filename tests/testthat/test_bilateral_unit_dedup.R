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

assert_bud_conserved <- function(diag) {
  testthat::expect_named(
    diag,
    c("by_year_item_unit", "by_unit", "ipf_shifts", "summary")
  )
  yiu <- diag$by_year_item_unit
  bu <- diag$by_unit
  ipf <- diag$ipf_shifts
  s <- diag$summary

  testthat::expect_equal(nrow(s), 1L)
  testthat::expect_equal(
    yiu$n_rows_legacy + yiu$n_rows_dropped,
    yiu$n_rows_by_unit
  )
  testthat::expect_equal(
    yiu$value_legacy + yiu$value_dropped,
    yiu$value_by_unit,
    tolerance = 1e-12
  )
  testthat::expect_true(all(yiu$n_rows_dropped >= 0L))
  testthat::expect_true(all(
    yiu$share_value_dropped >= 0 & yiu$share_value_dropped <= 1
  ))

  testthat::expect_equal(
    bu$n_rows_legacy + bu$n_rows_dropped,
    bu$n_rows_by_unit
  )
  testthat::expect_equal(
    bu$value_legacy + bu$value_dropped,
    bu$value_by_unit,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    bu$n_live_items_affected + bu$n_non_live_items_affected,
    bu$n_items_affected
  )

  testthat::expect_equal(as.integer(sum(bu$n_rows_legacy)), s$n_rows_legacy)
  testthat::expect_equal(as.integer(sum(bu$n_rows_by_unit)), s$n_rows_by_unit)
  testthat::expect_equal(as.integer(sum(bu$n_rows_dropped)), s$n_rows_dropped)
  testthat::expect_equal(s$n_rows_legacy + s$n_rows_dropped, s$n_rows_by_unit)
  testthat::expect_equal(
    s$n_rows_dropped_heads + s$n_rows_dropped_tonnes + s$n_rows_dropped_other,
    s$n_rows_dropped
  )
  testthat::expect_equal(
    s$n_live_items_affected + s$n_non_live_items_affected,
    s$n_items_affected
  )
  testthat::expect_equal(s$n_matrices_evaluated, nrow(ipf))
  testthat::expect_equal(
    s$n_matrices_shifted,
    as.integer(sum(ipf$shares_shifted))
  )
  fin_tvd <- ipf$export_weighted_tvd[!is.na(ipf$export_weighted_tvd)]
  testthat::expect_true(all(fin_tvd >= 0 & fin_tvd <= 1))
}

testthat::test_that("diagnose_bilateral_unit_dedup supports match_single_unit, compute_ipf = FALSE, and disjoint CBS", {
  raw <- .bud_test_raw_btd()
  cbs <- .bud_test_cbs_2016()

  # match_single_unit seeding runs cleanly and records method_seed_unit.
  d_msu <- whep::diagnose_bilateral_unit_dedup(
    raw,
    cbs,
    method_seed_unit = "match_single_unit"
  )
  assert_bud_conserved(d_msu)
  testthat::expect_equal(d_msu$summary$method_seed_unit, "match_single_unit")
  testthat::expect_true(all(
    d_msu$ipf_shifts$method_seed_unit == "match_single_unit"
  ))
  testthat::expect_equal(nrow(d_msu$ipf_shifts), 2L)

  # compute_ipf = FALSE with CBS supplied skips IPF while preserving has_cbs = TRUE.
  d_no_ipf <- whep::diagnose_bilateral_unit_dedup(
    raw,
    cbs,
    compute_ipf = FALSE
  )
  assert_bud_conserved(d_no_ipf)
  testthat::expect_true(d_no_ipf$summary$has_cbs)
  testthat::expect_equal(nrow(d_no_ipf$ipf_shifts), 0L)
  testthat::expect_equal(d_no_ipf$summary$n_matrices_evaluated, 0L)
  testthat::expect_true(is.na(d_no_ipf$summary$max_export_weighted_tvd))

  # Non-overlapping CBS (different year) with compute_ipf = TRUE returns 0-row ipf_shifts.
  cbs_other_yr <- dplyr::mutate(cbs, year = 1999L)
  d_disj <- whep::diagnose_bilateral_unit_dedup(
    raw,
    cbs_other_yr,
    compute_ipf = TRUE
  )
  assert_bud_conserved(d_disj)
  testthat::expect_true(d_disj$summary$has_cbs)
  testthat::expect_equal(nrow(d_disj$ipf_shifts), 0L)
  testthat::expect_true(is.na(d_disj$summary$max_export_weighted_tvd))
})

testthat::test_that("diagnose_bilateral_unit_dedup resolves legacy area_code inputs and empty post-clean tables", {
  # 68 = France, 79 = Germany (2016)
  raw_area <- tibble::tribble(
    ~year, ~area_code, ~area_code_partner, ~element, ~item_cbs_code, ~unit,    ~value,
    2016L, 68L,        79L,                "export", 1053L,          "heads",  10000,
    2016L, 79L,        68L,                "import", 1053L,          "tonnes", 20
  )
  cbs_area <- tibble::tribble(
    ~year, ~item_cbs_code, ~area_code, ~unit,   ~export, ~import,
    2016L, 1053L,          68L,        "heads", 10000,   0,
    2016L, 1053L,          79L,        "heads", 0,       10000
  )

  d_area <- whep::diagnose_bilateral_unit_dedup(raw_area, cbs_area)
  assert_bud_conserved(d_area)
  testthat::expect_equal(d_area$summary$n_rows_input, 2L)
  testthat::expect_equal(d_area$summary$n_rows_legacy, 1L)
  testthat::expect_equal(d_area$summary$n_rows_by_unit, 2L)
  testthat::expect_equal(d_area$summary$n_rows_dropped, 1L)
  testthat::expect_equal(d_area$summary$n_rows_dropped_tonnes, 1L)
  testthat::expect_equal(d_area$summary$n_matrices_evaluated, 1L)

  # Non-empty raw btd whose legacy area codes all resolve to NA yields 0-row
  # clean_by_unit while faithfully reporting n_rows_input == 2L.
  raw_na_area <- tibble::tribble(
    ~year, ~area_code,  ~area_code_partner, ~element, ~item_cbs_code, ~unit,    ~value,
    2016L, NA_integer_, 79L,                "export", 1053L,          "heads",  10000,
    2016L, 79L,         NA_integer_,        "import", 1053L,          "tonnes", 20
  )
  d_empty_clean <- suppressWarnings(
    whep::diagnose_bilateral_unit_dedup(raw_na_area, cbs_area)
  )
  assert_bud_conserved(d_empty_clean)
  testthat::expect_equal(d_empty_clean$summary$n_rows_input, 2L)
  testthat::expect_equal(d_empty_clean$summary$n_rows_by_unit, 0L)
  testthat::expect_equal(d_empty_clean$summary$n_rows_dropped, 0L)
  testthat::expect_true(d_empty_clean$summary$has_cbs)
  testthat::expect_equal(nrow(d_empty_clean$by_year_item_unit), 0L)
  testthat::expect_equal(nrow(d_empty_clean$by_unit), 0L)
  testthat::expect_equal(nrow(d_empty_clean$ipf_shifts), 0L)
})

testthat::test_that("diagnose_bilateral_unit_dedup handles multi-year spans, custom live codes, 1000 Head, zero values, and unknown items", {
  # - 2015: 1053 drops 1 tonnes row (value = 0 -> share_value_dropped == 0)
  # - 2016: 2511 clean (same-unit mirror only, 0 drops)
  # - 2018: 1053 drops 1 "1000 Head" row (normalized onto "heads" in seed_drops,
  #   counted under n_rows_dropped_other in summary)
  # - 2019: unknown item 999999 drops 1 tonnes row (item_cbs_name is NA)
  raw <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~element, ~item_cbs_code, ~unit,       ~value,
    2015L, "FRA-1919-2025", "DEU-1990-2025",      "export", 1053L,          "heads",     5000,
    2015L, "DEU-1990-2025", "FRA-1919-2025",      "import", 1053L,          "tonnes",    0,
    2016L, "FRA-1919-2025", "DEU-1990-2025",      "export", 2511L,          "tonnes",    100,
    2016L, "DEU-1990-2025", "FRA-1919-2025",      "import", 2511L,          "tonnes",    95,
    2018L, "FRA-1919-2025", "DEU-1990-2025",      "export", 1053L,          "tonnes",    30,
    2018L, "DEU-1990-2025", "FRA-1919-2025",      "import", 1053L,          "1000 Head", 15,
    2018L, "FRA-1919-2025", "ESP-1800-2025",      "export", 1053L,          "heads",     5000,
    2019L, "FRA-1919-2025", "DEU-1990-2025",      "export", 999999L,        "heads",     200,
    2019L, "DEU-1990-2025", "FRA-1919-2025",      "import", 999999L,        "tonnes",    4
  )
  cbs_2018 <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,   ~export, ~import,
    2018L, 1053L,          "FRA-1919-2025", "heads", 20000,   0,
    2018L, 1053L,          "DEU-1990-2025", "heads", 0,       15000,
    2018L, 1053L,          "ESP-1800-2025", "heads", 0,       5000
  )

  d <- whep::diagnose_bilateral_unit_dedup(raw, cbs_2018)
  assert_bud_conserved(d)

  testthat::expect_equal(d$summary$year_min_dropped, 2015L)
  testthat::expect_equal(d$summary$year_max_dropped, 2019L)
  testthat::expect_equal(d$summary$n_rows_dropped, 3L)
  testthat::expect_equal(d$summary$n_rows_dropped_tonnes, 2L)
  testthat::expect_equal(d$summary$n_rows_dropped_other, 1L)
  testthat::expect_equal(d$summary$n_rows_dropped_heads, 0L)
  testthat::expect_equal(d$summary$n_live_items_affected, 1L)
  testthat::expect_equal(d$summary$n_non_live_items_affected, 1L)

  # Zero-value dropped row yields share_value_dropped == 0 (never NaN).
  r_2015_t <- dplyr::filter(
    d$by_year_item_unit,
    .data$year == 2015L,
    .data$unit == "tonnes"
  )
  testthat::expect_equal(r_2015_t$n_rows_dropped, 1L)
  testthat::expect_equal(r_2015_t$share_value_dropped, 0)

  # Unknown item_cbs_code keeps row with NA item_cbs_name.
  r_unk <- dplyr::filter(d$by_year_item_unit, .data$item_cbs_code == 999999L)
  testthat::expect_equal(nrow(r_unk), 2L)
  testthat::expect_true(all(is.na(r_unk$item_cbs_name)))

  # Unit with zero drops ("heads") reports NA year_min_dropped/year_max_dropped.
  bu_heads <- dplyr::filter(d$by_unit, .data$unit == "heads")
  testthat::expect_equal(bu_heads$n_rows_dropped, 0L)
  testthat::expect_true(is.na(bu_heads$year_min_dropped))
  testthat::expect_true(is.na(bu_heads$year_max_dropped))

  # "1000 Head" drop counts as 1 seed row dropped for 2018 heads-seeded IPF.
  testthat::expect_equal(d$ipf_shifts$n_seed_rows_dropped, 1L)

  # Custom live_animal_codes overrides default live/non-live split.
  d_empty_live <- whep::diagnose_bilateral_unit_dedup(
    raw,
    live_animal_codes = numeric(0)
  )
  assert_bud_conserved(d_empty_live)
  testthat::expect_equal(d_empty_live$summary$n_live_items_affected, 0L)
  testthat::expect_equal(d_empty_live$summary$n_non_live_items_affected, 2L)

  d_custom_live <- whep::diagnose_bilateral_unit_dedup(
    raw,
    live_animal_codes = c(999999)
  )
  assert_bud_conserved(d_custom_live)
  testthat::expect_equal(d_custom_live$summary$n_live_items_affected, 1L)
  testthat::expect_equal(d_custom_live$summary$n_non_live_items_affected, 1L)
})

testthat::test_that(".bud_partner_tvd obeys exact weighted TVD formula and edge cases", {
  # Exporter 1 (weight 80): ref shares (0.5, 0.5), mat shares (0.75, 0.25) -> TVD 0.25
  # Exporter 2 (weight 20): ref shares (1.0, 0.0), mat shares (0.50, 0.50) -> TVD 0.50
  # Export-weighted TVD = (80 * 0.25 + 20 * 0.50) / 100 = 0.30.
  ref <- matrix(c(40, 20, 40, 0), nrow = 2L)
  mat <- matrix(c(60, 10, 20, 10), nrow = 2L)
  testthat::expect_equal(
    whep:::.bud_partner_tvd(mat, ref),
    0.30,
    tolerance = 1e-12
  )

  # Identical and row-scaled matrices have 0 partner-share TVD.
  testthat::expect_equal(whep:::.bud_partner_tvd(ref, ref), 0)
  scaled_ref <- diag(c(3, 0.5)) %*% ref
  testthat::expect_equal(
    whep:::.bud_partner_tvd(scaled_ref, ref),
    0,
    tolerance = 1e-12
  )

  # Disjoint partner columns have TVD == 1.
  m_a <- matrix(c(10, 0, 0, 10), nrow = 2L)
  m_b <- matrix(c(0, 10, 10, 0), nrow = 2L)
  testthat::expect_equal(whep:::.bud_partner_tvd(m_b, m_a), 1)

  # Missing exporter row in mat (rs_mat[[i]] == 0 while rs_ref[[i]] > 0) gives TVD 1 for that row.
  mat_drop_r2 <- matrix(c(40, 0, 40, 0), nrow = 2L)
  testthat::expect_equal(
    whep:::.bud_partner_tvd(mat_drop_r2, ref),
    (80 * 0 + 20 * 1) / 100,
    tolerance = 1e-12
  )

  # Degenerate NULL and all-zero matrices.
  zero_m <- matrix(0, nrow = 2L, ncol = 2L)
  testthat::expect_true(is.na(whep:::.bud_partner_tvd(mat, NULL)))
  testthat::expect_equal(whep:::.bud_partner_tvd(NULL, ref), 1)
  testthat::expect_equal(whep:::.bud_partner_tvd(NULL, zero_m), 0)
  testthat::expect_equal(whep:::.bud_partner_tvd(zero_m, zero_m), 0)
  testthat::expect_equal(whep:::.bud_partner_tvd(mat, zero_m), 1)
})

testthat::test_that("diagnose_bilateral_unit_dedup preserves caller data.tables and validates remaining args", {
  raw_dt <- data.table::as.data.table(.bud_test_raw_btd())
  cbs_dt <- data.table::as.data.table(.bud_test_cbs_2016())
  raw_snap <- data.table::copy(raw_dt)
  cbs_snap <- data.table::copy(cbs_dt)
  raw_addr <- data.table::address(raw_dt)
  cbs_addr <- data.table::address(cbs_dt)

  res <- whep::diagnose_bilateral_unit_dedup(raw_dt, cbs_dt)
  assert_bud_conserved(res)

  testthat::expect_identical(raw_dt, raw_snap)
  testthat::expect_identical(cbs_dt, cbs_snap)
  testthat::expect_identical(data.table::address(raw_dt), raw_addr)
  testthat::expect_identical(data.table::address(cbs_dt), cbs_addr)

  testthat::expect_error(
    whep::diagnose_bilateral_unit_dedup(raw_dt, compute_ipf = NA),
    class = "whep_bud_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_bilateral_unit_dedup(raw_dt, compute_ipf = "yes"),
    class = "whep_bud_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_bilateral_unit_dedup(
      raw_dt,
      cbs_dt,
      compute_ipf = c(TRUE, FALSE)
    ),
    class = "whep_bud_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_bilateral_unit_dedup(raw_dt, live_animal_codes = "1053"),
    class = "whep_bud_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_bilateral_unit_dedup(
      raw_dt,
      cbs = dplyr::select(cbs_dt, -"export", -"import")
    ),
    class = "whep_bud_missing_cols"
  )
})

testthat::test_that("diagnose_bilateral_unit_dedup carries restricted provenance across all tables including empty returns", {
  raw <- .bud_test_raw_btd()
  cbs <- .bud_test_cbs_2016()

  # Public inputs stay unmarked across all four returned tables.
  d_pub <- whep::diagnose_bilateral_unit_dedup(raw, cbs)
  testthat::expect_equal(whep::whep_data_access(d_pub), "unknown")
  for (el in d_pub) {
    testthat::expect_equal(whep::whep_data_access(el), "unknown")
    testthat::expect_false(inherits(el, "whep_restricted_tbl"))
  }

  # Restricted btd propagates onto all four tables (including ipf_shifts & summary).
  r_raw <- whep::whep_carry_access(
    dplyr::mutate(raw, data_access = "restricted")
  )
  d_res_btd <- whep::diagnose_bilateral_unit_dedup(r_raw, cbs)
  testthat::expect_equal(whep::whep_data_access(d_res_btd), "restricted")
  for (el in d_res_btd) {
    testthat::expect_equal(whep::whep_data_access(el), "restricted")
    testthat::expect_s3_class(el, "whep_restricted_tbl")
  }

  # Restricted cbs with public btd propagates onto all four tables.
  r_cbs <- whep::whep_carry_access(
    dplyr::mutate(cbs, data_access = "restricted")
  )
  d_res_cbs <- whep::diagnose_bilateral_unit_dedup(raw, r_cbs)
  testthat::expect_equal(whep::whep_data_access(d_res_cbs), "restricted")
  for (el in d_res_cbs) {
    testthat::expect_equal(whep::whep_data_access(el), "restricted")
    testthat::expect_s3_class(el, "whep_restricted_tbl")
  }

  # Restricted empty btd (0 rows) carries provenance onto all four empty tables.
  r_empty <- whep::whep_carry_access(raw[0L, ], r_raw)
  d_res_empty <- whep::diagnose_bilateral_unit_dedup(r_empty, cbs)
  testthat::expect_equal(whep::whep_data_access(d_res_empty), "restricted")
  for (el in d_res_empty) {
    testthat::expect_equal(whep::whep_data_access(el), "restricted")
    testthat::expect_s3_class(el, "whep_restricted_tbl")
  }

  # Restricted non-empty btd that cleans to 0 rows carries provenance too.
  raw_na <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~area_code,  ~area_code_partner, ~element, ~item_cbs_code, ~unit,   ~value,
      2016L, NA_integer_, 79L,                "export", 1053L,          "heads", 100
    ),
    r_raw
  )
  d_res_clean0 <- suppressWarnings(
    whep::diagnose_bilateral_unit_dedup(raw_na)
  )
  for (el in d_res_clean0) {
    testthat::expect_equal(whep::whep_data_access(el), "restricted")
    testthat::expect_s3_class(el, "whep_restricted_tbl")
  }
})

testthat::test_that(".bud_eval_one_ipf and diagnose_bilateral_unit_dedup treat disappearing legacy matrices symmetrically", {
  # Direct unit check: legacy matrix exists with positive flow, by_unit matrix absent.
  m_pos <- matrix(
    c(0, 100, 50, 0),
    nrow = 2L,
    dimnames = list(c("A", "B"), c("A", "B"))
  )
  bt_leg <- tibble::tibble(
    year = 2016L,
    item_cbs_code = 1053L,
    unit = "heads",
    seed_unit = "heads",
    bilateral_trade = list(m_pos)
  )
  bt_empty <- bt_leg[0L, ]

  row_disappear <- whep:::.bud_eval_one_ipf(
    2016L,
    1053L,
    bt_legacy = bt_leg,
    bt_by_unit = bt_empty,
    seed_method = "match_single_unit"
  )
  row_recover <- whep:::.bud_eval_one_ipf(
    2016L,
    1053L,
    bt_legacy = bt_empty,
    bt_by_unit = bt_leg,
    seed_method = "match_single_unit"
  )

  testthat::expect_true(row_disappear$has_matrix_legacy)
  testthat::expect_false(row_disappear$has_matrix_by_unit)
  testthat::expect_equal(row_disappear$l1_diff, 150)
  testthat::expect_equal(row_disappear$rel_l1_diff, 1)
  testthat::expect_equal(row_disappear$export_weighted_tvd, 1)
  testthat::expect_true(row_disappear$shares_shifted)

  # Exact symmetry with matrix recovery on l1_diff, rel_l1_diff, tvd, shares_shifted.
  testthat::expect_equal(row_disappear$l1_diff, row_recover$l1_diff)
  testthat::expect_equal(row_disappear$rel_l1_diff, row_recover$rel_l1_diff)
  testthat::expect_equal(
    row_disappear$export_weighted_tvd,
    row_recover$export_weighted_tvd
  )
  testthat::expect_identical(
    row_disappear$shares_shifted,
    row_recover$shares_shifted
  )

  # All-zero disappearing legacy matrix: rel_l1 == 0, tvd == 0, shares_shifted == TRUE.
  m_zero <- matrix(
    0,
    nrow = 2L,
    ncol = 2L,
    dimnames = list(c("A", "B"), c("A", "B"))
  )
  bt_zero <- tibble::tibble(
    year = 2016L,
    item_cbs_code = 1053L,
    unit = "heads",
    seed_unit = "heads",
    bilateral_trade = list(m_zero)
  )
  row_zero <- whep:::.bud_eval_one_ipf(
    2016L,
    1053L,
    bt_legacy = bt_zero,
    bt_by_unit = bt_empty,
    seed_method = "match_single_unit"
  )
  testthat::expect_equal(row_zero$rel_l1_diff, 0)
  testthat::expect_equal(row_zero$export_weighted_tvd, 0)
  testthat::expect_true(row_zero$shares_shifted)

  # End-to-end summary rollup when a legacy matrix disappears under by_unit.
  raw_min <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~element, ~item_cbs_code, ~unit,   ~value,
    2016L, "FRA-1919-2025", "DEU-1990-2025",      "export", 1053L,          "heads", 10000
  )
  cbs_min <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,   ~export, ~import,
    2016L, 1053L,          "FRA-1919-2025", "heads", 10000,   0,
    2016L, 1053L,          "DEU-1990-2025", "heads", 0,       10000
  )
  call_n <- 0L
  testthat::local_mocked_bindings(
    .bud_balance_trade = function(clean_btd, cbs_prep, codes, seed_method) {
      call_n <<- call_n + 1L
      if (call_n == 1L) bt_leg else bt_empty
    },
    .package = "whep"
  )
  d_disappear <- whep::diagnose_bilateral_unit_dedup(
    raw_min,
    cbs_min,
    method_seed_unit = "match_single_unit"
  )
  assert_bud_conserved(d_disappear)
  testthat::expect_equal(nrow(d_disappear$ipf_shifts), 1L)
  testthat::expect_true(d_disappear$ipf_shifts$has_matrix_legacy)
  testthat::expect_false(d_disappear$ipf_shifts$has_matrix_by_unit)
  testthat::expect_equal(d_disappear$ipf_shifts$rel_l1_diff, 1)
  testthat::expect_equal(d_disappear$ipf_shifts$export_weighted_tvd, 1)
  testthat::expect_true(d_disappear$ipf_shifts$shares_shifted)
  testthat::expect_equal(d_disappear$summary$n_matrices_shifted, 1L)
  testthat::expect_equal(d_disappear$summary$max_export_weighted_tvd, 1)
})
