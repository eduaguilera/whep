# Offline tests for opt-in `"match_single_unit"` head-denominated trade
# seeding and `diagnose_head_trade_seeding()` (whep#1031).

.hts_test_cbs <- function() {
  tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,    ~production, ~export, ~import,
    2010L, 2511L,          "DEU-1990-2025", "tonnes", 1000,        300,     0,
    2010L, 2511L,          "ESP-1800-2025", "tonnes", 400,         0,       200,
    2010L, 2511L,          "FRA-1919-2025", "tonnes", 500,         0,       100,
    2010L, 1049L,          "DEU-1990-2025", "heads",  500000,      100000,  0,
    2010L, 1049L,          "ESP-1800-2025", "heads",  200000,      0,       75000,
    2010L, 1049L,          "FRA-1919-2025", "heads",  200000,      0,       25000,
    2016L, 1049L,          "DEU-1990-2025", "heads",  500000,      100000,  0,
    2016L, 1049L,          "ESP-1800-2025", "heads",  200000,      0,       75000,
    2016L, 1049L,          "FRA-1919-2025", "heads",  200000,      0,       25000
  )
}

.hts_test_btd <- function() {
  # 2010 item 2511: tonnes-only crop.
  # 2010 item 1049: heads-only live animal (pigs).
  # 2016 item 1049: dual-unit live animal where tonnes partner split is skewed
  # opposite to head flows (e.g. heavy breeding pigs to FRA vs piglets to ESP).
  tibble::tribble(
    ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,    ~value,
    2010L, 2511L,          "DEU-1990-2025", "ESP-1800-2025", "tonnes", 200,
    2010L, 2511L,          "DEU-1990-2025", "FRA-1919-2025", "tonnes", 100,
    2010L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "heads",  75000,
    2010L, 1049L,          "DEU-1990-2025", "FRA-1919-2025", "heads",  25000,
    2016L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "heads",  75000,
    2016L, 1049L,          "DEU-1990-2025", "FRA-1919-2025", "heads",  25000,
    2016L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "tonnes", 1500,
    2016L, 1049L,          "DEU-1990-2025", "FRA-1919-2025", "tonnes", 5000
  )
}

testthat::test_that("tonnes policy reproduces legacy head-only drop and warnings", {
  btd <- .hts_test_btd()
  cbs <- .hts_test_cbs()
  codes <- factor(c("DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025"))

  testthat::expect_warning(
    testthat::expect_warning(
      nested <- whep:::.nest_by_year_item_code(
        btd,
        cbs,
        codes,
        "drop",
        "tonnes"
      ),
      "not denominated in mass"
    ),
    "lost every seed cell"
  )

  # 2010 live-animal group (1049) is absent; 2010 wheat and 2016 pigs survive.
  testthat::expect_equal(nrow(nested), 2L)
  testthat::expect_false(any(
    nested$year == 2010L & nested$item_cbs_code == 1049L
  ))
  testthat::expect_equal(nested$seed_unit, c("tonnes", "tonnes"))
  testthat::expect_equal(nested$unit, c("tonnes", "heads"))
  testthat::expect_equal(nested$method_seed_unit, c("tonnes", "tonnes"))
})

testthat::test_that("match_single_unit recovers head-only groups and normalizes 1000 Head", {
  btd <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,       ~value,
    2010L, 2511L,          "DEU-1990-2025", "ESP-1800-2025", "tonnes",    200,
    2010L, 2511L,          "DEU-1990-2025", "FRA-1919-2025", "tonnes",    100,
    2010L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "Head",      75000,
    2010L, 1049L,          "DEU-1990-2025", "FRA-1919-2025", "1000 Head", 25
  )
  cbs <- dplyr::filter(.hts_test_cbs(), .data$year == 2010L)
  codes <- factor(c("DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025"))

  nested_single <- testthat::expect_no_warning(
    whep:::.nest_by_year_item_code(
      btd,
      cbs,
      codes,
      "drop",
      "match_single_unit"
    )
  )
  nested_target <- testthat::expect_no_warning(
    whep:::.nest_by_year_item_code(btd, cbs, codes, "drop", "target")
  )

  testthat::expect_equal(nrow(nested_single), 2L)
  pigs <- dplyr::filter(nested_single, .data$item_cbs_code == 1049L)
  testthat::expect_equal(pigs$unit, "heads")
  testthat::expect_equal(pigs$seed_unit, "heads")
  testthat::expect_equal(pigs$method_seed_unit, "match_single_unit")
  testthat::expect_equal(sum(pigs$bilateral_trade[[1L]]$value), 100000)

  # Identical balanced matrices to `"target"` on tonnes-only + heads-only data.
  bal_single <- whep:::.process_bilateral_trade(nested_single, codes)
  bal_target <- whep:::.process_bilateral_trade(nested_target, codes)
  testthat::expect_identical(
    dplyr::select(bal_single, -"method_seed_unit"),
    dplyr::select(bal_target, -"method_seed_unit")
  )
})

testthat::test_that("match_single_unit keeps unanchored head-only groups in heads", {
  btd <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,    ~value,
    2010L, 2511L,          "DEU-1990-2025", "ESP-1800-2025", "tonnes", 200,
    2010L, 1171L,          "DEU-1990-2025", "ESP-1800-2025", "heads",  40000
  )
  cbs <- dplyr::filter(
    .hts_test_cbs(),
    .data$year == 2010L,
    .data$item_cbs_code == 2511L
  )
  codes <- factor(c("DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025"))

  testthat::expect_warning(
    nested <- whep:::.nest_by_year_item_code(
      btd,
      cbs,
      codes,
      "keep",
      "match_single_unit"
    ),
    "no commodity balance"
  )

  unanchored <- dplyr::filter(nested, .data$item_cbs_code == 1171L)
  testthat::expect_equal(nrow(unanchored), 1L)
  testthat::expect_false(unanchored$has_cbs_totals)
  testthat::expect_equal(unanchored$unit, "heads")
  testthat::expect_equal(unanchored$seed_unit, "heads")
  testthat::expect_equal(sum(unanchored$bilateral_trade[[1L]]$value), 40000)
})

testthat::test_that("match_single_unit never mixes units in dual-unit or mixed non-mass groups", {
  btd_dual <- .hts_test_btd()
  cbs <- .hts_test_cbs()
  codes <- factor(c("DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025"))

  # Dual-unit 2016 group keeps tonnes only and warns loudly; 2010 head-only
  # group is still recovered cleanly in heads.
  testthat::expect_warning(
    nested <- whep:::.nest_by_year_item_code(
      btd_dual,
      cbs,
      codes,
      "drop",
      "match_single_unit"
    ),
    class = "whep_btd_single_unit_drop"
  )

  testthat::expect_equal(nrow(nested), 3L)
  pigs_2010 <- dplyr::filter(
    nested,
    .data$year == 2010L,
    .data$item_cbs_code == 1049L
  )
  pigs_2016 <- dplyr::filter(
    nested,
    .data$year == 2016L,
    .data$item_cbs_code == 1049L
  )
  testthat::expect_equal(pigs_2010$seed_unit, "heads")
  testthat::expect_equal(sum(pigs_2010$bilateral_trade[[1L]]$value), 100000)
  testthat::expect_equal(pigs_2016$seed_unit, "tonnes")
  testthat::expect_equal(pigs_2016$unit, "heads")
  # Pure tonnes sum (1500 + 5000 = 6500), never 106500.
  testthat::expect_equal(sum(pigs_2016$bilateral_trade[[1L]]$value), 6500)

  # Mixed non-mass group (zero tonnes, two distinct non-mass units) is refused.
  btd_mixed <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,    ~value,
    2010L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "heads",  5000,
    2010L, 1049L,          "DEU-1990-2025", "FRA-1919-2025", "litres", 300
  )
  empty_mu <- tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    margin_unit = character()
  )
  testthat::expect_warning(
    seeded <- whep:::.seed_bilateral_trade(
      btd_mixed,
      empty_mu,
      "match_single_unit"
    ),
    class = "whep_btd_mixed_non_mass_seed"
  )
  testthat::expect_equal(nrow(seeded), 0L)
  testthat::expect_false("unit" %in% names(seeded))
})

testthat::test_that("constant live-weight scaling leaves trade shares strictly invariant", {
  btd <- dplyr::filter(.hts_test_btd(), .data$year == 2010L)
  cbs <- dplyr::filter(.hts_test_cbs(), .data$year == 2010L)
  codes <- factor(c("DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025"))
  areas <- levels(codes)

  bal <- btd |>
    whep:::.nest_by_year_item_code(
      cbs,
      codes,
      "drop",
      "match_single_unit"
    ) |>
    whep:::.process_bilateral_trade(codes)

  pigs_row <- dplyr::filter(bal, .data$item_cbs_code == 1049L)
  cbs_io <- dplyr::mutate(cbs, stock_withdrawal = 0)
  w <- 0.12 # constant live weight in tonnes / head
  pigs_scaled <- pigs_row
  pigs_scaled$bilateral_trade <- list(pigs_row$bilateral_trade[[1L]] * w)
  cbs_scaled <- cbs_io |>
    dplyr::mutate(
      production = .data$production * w,
      export = .data$export * w,
      import = .data$import * w,
      stock_withdrawal = .data$stock_withdrawal * w
    )

  shares_heads <- whep:::.item_trade_shares(pigs_row, cbs_io, 1049L, areas)
  shares_mass <- whep:::.item_trade_shares(
    pigs_scaled,
    cbs_scaled,
    1049L,
    areas
  )
  testthat::expect_lt(
    max(abs(as.matrix(shares_heads) - as.matrix(shares_mass))),
    1e-12
  )

  # Direct .col_normalize() invariance on the trade matrix alone.
  cn_heads <- whep:::.col_normalize(pigs_row$bilateral_trade[[1L]])
  cn_mass <- whep:::.col_normalize(pigs_row$bilateral_trade[[1L]] * w)
  testthat::expect_lt(
    max(abs(as.matrix(cn_heads) - as.matrix(cn_mass))),
    1e-12
  )

  # Missing matrix under `"tonnes"` triggers the identity fallback.
  empty_btd <- pigs_row[0L, ]
  shares_fallback <- whep:::.item_trade_shares(empty_btd, cbs, 1049L, areas)
  testthat::expect_equal(as.matrix(shares_fallback), diag(length(areas)))
})

testthat::test_that("diagnose_head_trade_seeding returns expected schema and invariants", {
  btd <- dplyr::bind_rows(
    .hts_test_btd(),
    tibble::tribble(
      ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,    ~value,
      2010L, 1171L,          "DEU-1990-2025", "ESP-1800-2025", "heads",  40000,
      2010L, 1181L,          "DEU-1990-2025", "ESP-1800-2025", "heads",  100,
      2010L, 1181L,          "DEU-1990-2025", "FRA-1919-2025", "no",     50
    )
  )
  cbs <- .hts_test_cbs()

  res <- diagnose_head_trade_seeding(btd, cbs, scale_factor = 0.45)

  testthat::expect_named(
    res,
    c("groups", "by_item", "matrix_checks", "summary")
  )
  testthat::expect_s3_class(res$groups, "tbl_df")
  testthat::expect_s3_class(res$by_item, "tbl_df")
  testthat::expect_s3_class(res$matrix_checks, "tbl_df")
  testthat::expect_s3_class(res$summary, "tbl_df")
  testthat::expect_equal(nrow(res$summary), 1L)

  # 5 groups: (2010, 2511) tonnes_only, (2010, 1049) heads_only,
  # (2010, 1171) heads_only unanchored, (2010, 1181) mixed_units,
  # (2016, 1049) dual_tonnes_and_heads.
  s <- res$summary
  testthat::expect_equal(s$n_groups_total, 5L)
  testthat::expect_equal(s$n_groups_heads_only, 2L)
  testthat::expect_equal(s$n_groups_dual_unit, 1L)
  testthat::expect_equal(s$n_groups_mixed_non_mass, 1L)
  testthat::expect_equal(s$n_groups_dropped_tonnes, 3L)
  testthat::expect_equal(s$n_groups_recovered_single_unit, 2L)
  testthat::expect_equal(s$n_groups_recovered_single_live, 1L)
  testthat::expect_equal(s$n_groups_recovered_target, 1L)
  testthat::expect_equal(s$n_rows_recovered_single_unit, 3L)
  testthat::expect_equal(s$n_heads_recovered_single_unit, 140000)
  testthat::expect_equal(s$n_rows_recovered_single_live, 2L)
  testthat::expect_equal(s$n_heads_recovered_single_live, 100000)
  testthat::expect_equal(s$n_groups_mismatch_tonnes, 1L)
  testthat::expect_equal(s$n_groups_mismatch_single, 1L)
  testthat::expect_equal(s$n_mixed_unit_contaminations, 0L)
  testthat::expect_equal(s$n_io_identity_fallbacks_tonnes, 1L)
  testthat::expect_lt(s$max_scale_invariance_diff, 1e-12)

  # Check matrix_checks invariants across all 3 CBS-anchored groups.
  mc <- res$matrix_checks
  testthat::expect_equal(nrow(mc), 3L)
  testthat::expect_true(all(!mc$mixed_unit_contamination))
  testthat::expect_true(all(mc$scale_invariance_max_diff < 1e-12))

  mc_2010_pigs <- dplyr::filter(
    mc,
    .data$year == 2010L,
    .data$item_cbs_code == 1049L
  )
  testthat::expect_false(mc_2010_pigs$has_matrix_tonnes)
  testthat::expect_true(mc_2010_pigs$has_matrix_match_single_unit)
  testthat::expect_true(mc_2010_pigs$has_matrix_target)
  testthat::expect_true(mc_2010_pigs$io_identity_fallback_tonnes)
  testthat::expect_equal(mc_2010_pigs$io_import_share_lost, 100000 / 900000)
  testthat::expect_equal(mc_2010_pigs$tvd_single_vs_target, 0)
  testthat::expect_lt(mc_2010_pigs$tvd_target_vs_obs_heads, 1e-6)

  mc_2016_pigs <- dplyr::filter(
    mc,
    .data$year == 2016L,
    .data$item_cbs_code == 1049L
  )
  testthat::expect_equal(mc_2016_pigs$seed_unit_tonnes, "tonnes")
  testthat::expect_equal(mc_2016_pigs$seed_unit_match_single_unit, "tonnes")
  testthat::expect_equal(mc_2016_pigs$seed_unit_target, "heads")
  testthat::expect_lt(mc_2016_pigs$tvd_target_vs_obs_heads, 1e-6)
  testthat::expect_true(mc_2016_pigs$tvd_tonnes_vs_target >= 0)

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_vals_equal(
      res$groups,
      "mixed_unit_contamination",
      FALSE
    )
    pointblank::expect_col_vals_not_null(
      res$summary,
      c("n_groups_total", "n_mixed_unit_contaminations")
    )
  }
})

testthat::test_that("diagnose_head_trade_seeding handles raw schema, fast mode, and empty inputs", {
  raw_btd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~element, ~item_cbs_code, ~unit,       ~value,
    2010L, "DEU-1990-2025", "ESP-1800-2025",      "export", 1049L,          "Head",      50000,
    2010L, "ESP-1800-2025", "DEU-1990-2025",      "import", 1049L,          "Head",      48000,
    2010L, "DEU-1990-2025", "FRA-1919-2025",      "export", 1053L,          "1000 Head", 12,
    2010L, "DEU-1990-2025", "FRA-1919-2025",      "export", 1053L,          "1000 USD",  999
  )

  # Fast mode (cbs = NULL -> compute_matrices = FALSE).
  fast <- diagnose_head_trade_seeding(raw_btd)
  testthat::expect_equal(nrow(fast$matrix_checks), 0L)
  testthat::expect_equal(fast$summary$n_groups_heads_only, 2L)
  testthat::expect_equal(fast$summary$n_groups_recovered_single_unit, 2L)
  # Export-preference dedup keeps 50000 (not 50000+48000); 1000 Head -> 12000.
  testthat::expect_equal(fast$summary$n_heads_recovered_single_unit, 62000)
  testthat::expect_true(is.na(fast$summary$n_groups_recovered_target))
  testthat::expect_true(is.na(fast$summary$max_scale_invariance_diff))

  # Empty btd returns 0-row typed tibbles cleanly.
  empty_btd <- raw_btd[0L, ]
  empty_res <- diagnose_head_trade_seeding(empty_btd)
  testthat::expect_equal(nrow(empty_res$groups), 0L)
  testthat::expect_equal(nrow(empty_res$by_item), 0L)
  testthat::expect_equal(nrow(empty_res$matrix_checks), 0L)
  testthat::expect_equal(empty_res$summary$n_groups_total, 0L)
  testthat::expect_equal(empty_res$summary$n_mixed_unit_contaminations, 0L)
})

testthat::test_that("partner-share TVD separates head vs tonnes seeds on 2x2 dual-unit trade", {
  # Two exporters (DEU, NLD) and two importers (ESP, FRA) with opposite
  # partner structure in heads vs tonnes so IPF genuinely reflects the seed.
  btd_2x2 <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,    ~value,
    2016L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "heads",  90000,
    2016L, 1049L,          "DEU-1990-2025", "FRA-1919-2025", "heads",  10000,
    2016L, 1049L,          "NLD-1815-2025", "ESP-1800-2025", "heads",  10000,
    2016L, 1049L,          "NLD-1815-2025", "FRA-1919-2025", "heads",  90000,
    2016L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "tonnes", 100,
    2016L, 1049L,          "DEU-1990-2025", "FRA-1919-2025", "tonnes", 900,
    2016L, 1049L,          "NLD-1815-2025", "ESP-1800-2025", "tonnes", 900,
    2016L, 1049L,          "NLD-1815-2025", "FRA-1919-2025", "tonnes", 100
  )
  cbs_2x2 <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,   ~production, ~export, ~import,
    2016L, 1049L,          "DEU-1990-2025", "heads", 500000,      100000,  0,
    2016L, 1049L,          "NLD-1815-2025", "heads", 500000,      100000,  0,
    2016L, 1049L,          "ESP-1800-2025", "heads", 300000,      0,       100000,
    2016L, 1049L,          "FRA-1919-2025", "heads", 300000,      0,       100000
  )

  res <- diagnose_head_trade_seeding(btd_2x2, cbs_2x2, scale_factor = 0.25)
  mc <- res$matrix_checks
  testthat::expect_equal(nrow(mc), 1L)
  testthat::expect_gt(mc$tvd_tonnes_vs_target, 0.5)
  testthat::expect_gt(mc$tvd_single_vs_target, 0.5)
  testthat::expect_lt(mc$tvd_target_vs_obs_heads, 1e-6)
  testthat::expect_gt(mc$tvd_tonnes_vs_obs_heads, 0.5)
  testthat::expect_lt(mc$scale_invariance_max_diff, 1e-12)
  testthat::expect_false(mc$mixed_unit_contamination)
})

testthat::test_that("get_bilateral_trade and diagnose_head_trade_seeding abort on invalid inputs", {
  testthat::expect_error(
    get_bilateral_trade(method_seed_unit = "invalid_policy"),
    class = "rlang_error"
  )
  testthat::expect_error(
    diagnose_head_trade_seeding("not_a_df"),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    diagnose_head_trade_seeding(
      tibble::tibble(year = 2010L, item_cbs_code = 1049L)
    ),
    class = "whep_hts_missing_cols"
  )
  testthat::expect_error(
    diagnose_head_trade_seeding(.hts_test_btd(), cbs = "not_a_df"),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    diagnose_head_trade_seeding(.hts_test_btd(), scale_factor = 0),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    diagnose_head_trade_seeding(.hts_test_btd(), scale_factor = Inf),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    diagnose_head_trade_seeding(
      .hts_test_btd(),
      live_animal_codes = c(1049L, NA)
    ),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    diagnose_head_trade_seeding(.hts_test_btd(), compute_matrices = NA),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    diagnose_head_trade_seeding(
      .hts_test_btd(),
      cbs = tibble::tibble(year = 2010L, polity_code = "DEU-1990-2025")
    ),
    class = "whep_hts_missing_cols"
  )
})

testthat::test_that("diagnose_head_trade_seeding preserves restricted provenance and has no selfref", {
  r_btd <- whep::whep_carry_access(
    .hts_test_btd(),
    tibble::tibble(data_access = "restricted")
  )
  cbs_no_prod <- dplyr::select(.hts_test_cbs(), -"production")

  # Full matrix mode without production exercises the .col_normalize() branch.
  res_btd <- whep::diagnose_head_trade_seeding(
    r_btd,
    cbs_no_prod,
    compute_matrices = TRUE
  )
  for (nm in c("groups", "by_item", "matrix_checks", "summary")) {
    testthat::expect_identical(
      whep::whep_data_access(res_btd[[nm]]),
      "restricted"
    )
    testthat::expect_null(attr(res_btd[[nm]], ".internal.selfref"))
  }
  testthat::expect_true(all(
    res_btd$matrix_checks$scale_invariance_max_diff < 1e-12
  ))

  # Restricted CBS with public btd and empty btd also carry provenance.
  r_cbs <- whep::whep_carry_access(
    .hts_test_cbs(),
    tibble::tibble(data_access = "restricted")
  )
  res_cbs <- whep::diagnose_head_trade_seeding(
    .hts_test_btd(),
    r_cbs,
    compute_matrices = FALSE
  )
  for (nm in c("groups", "by_item", "matrix_checks", "summary")) {
    testthat::expect_identical(
      whep::whep_data_access(res_cbs[[nm]]),
      "restricted"
    )
    testthat::expect_null(attr(res_cbs[[nm]], ".internal.selfref"))
  }

  res_empty <- whep::diagnose_head_trade_seeding(
    .hts_test_btd()[0L, ],
    r_cbs
  )
  for (nm in c("groups", "by_item", "matrix_checks", "summary")) {
    testthat::expect_identical(
      whep::whep_data_access(res_empty[[nm]]),
      "restricted"
    )
  }
})

# -- Regimes, legacy inputs, unit normalization, and matrix edge cases ---------

testthat::test_that("diagnose_head_trade_seeding handles custom live codes and compute_matrices = FALSE", {
  btd <- dplyr::bind_rows(
    .hts_test_btd(),
    tibble::tribble(
      ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,   ~value,
      2010L, 1171L,          "DEU-1990-2025", "ESP-1800-2025", "heads", 40000
    )
  )
  cbs <- .hts_test_cbs()

  # Custom live_animal_codes (with duplicates) scopes live-only summary counts.
  res_custom <- whep::diagnose_head_trade_seeding(
    btd,
    cbs,
    live_animal_codes = c(1171L, 1171L),
    compute_matrices = FALSE
  )
  testthat::expect_equal(nrow(res_custom$matrix_checks), 0L)
  testthat::expect_equal(res_custom$summary$n_groups_recovered_single_unit, 2L)
  testthat::expect_equal(res_custom$summary$n_groups_recovered_single_live, 1L)
  testthat::expect_equal(res_custom$summary$n_rows_recovered_single_live, 1L)
  testthat::expect_equal(
    res_custom$summary$n_heads_recovered_single_live,
    40000
  )
  testthat::expect_equal(res_custom$summary$n_groups_recovered_target, 1L)
  testthat::expect_true(is.na(
    res_custom$summary$n_io_identity_fallbacks_tonnes
  ))
  testthat::expect_true(is.na(res_custom$summary$max_scale_invariance_diff))

  # Zero CBS overlap with compute_matrices = TRUE yields 0-row matrix_checks.
  cbs_other_yr <- dplyr::mutate(cbs, year = 2019L)
  res_no_anc <- whep::diagnose_head_trade_seeding(
    btd,
    cbs_other_yr,
    compute_matrices = TRUE
  )
  testthat::expect_equal(nrow(res_no_anc$matrix_checks), 0L)
  testthat::expect_true(all(!res_no_anc$groups$in_cbs))
  testthat::expect_true(is.na(
    res_no_anc$summary$n_io_identity_fallbacks_tonnes
  ))
})

testthat::test_that("diagnose_head_trade_seeding normalizes units, NAs, legacy keys, and regimes", {
  # Lowercase "1000 heads", "1000 US$" drop, NA value -> 0, single_other_unit,
  # and legacy area_code inputs in both raw btd and cbs.
  raw_leg <- tibble::tribble(
    ~year, ~area_code, ~area_code_partner, ~element, ~item_cbs_code, ~unit,        ~value,
    2010L, 79L,        203L,               "export", 1049L,          "1000 heads", 75,
    2010L, 79L,        68L,                "export", 1049L,          "Head",       25000,
    2010L, 79L,        68L,                "export", 1049L,          "1000 US$",   999,
    2010L, 79L,        203L,               "export", 1181L,          "no",         100,
    2010L, 79L,        68L,                "export", 1181L,          "no",         NA_real_
  )
  cbs_leg <- tibble::tribble(
    ~year, ~item_cbs_code, ~area_code, ~unit,   ~production, ~stock_withdrawal, ~export, ~import,
    2010L, 1049L,          79L,        "heads", 500000,      10000,             100000,  0,
    2010L, 1049L,          203L,       "heads", 200000,      NA_real_,          0,       75000,
    2010L, 1049L,          68L,        "heads", 200000,      0,                 0,       25000,
    2010L, 1181L,          79L,        "no",    500,         0,                 100,     0,
    2010L, 1181L,          203L,       "no",    200,         0,                 0,       100
  )

  res <- whep::diagnose_head_trade_seeding(raw_leg, cbs_leg, scale_factor = 0.5)

  pigs <- dplyr::filter(res$groups, .data$item_cbs_code == 1049L)
  bees <- dplyr::filter(res$groups, .data$item_cbs_code == 1181L)
  testthat::expect_identical(pigs$unit_regime, "heads_only")
  testthat::expect_equal(pigs$total_heads, 100000)
  testthat::expect_identical(bees$unit_regime, "single_other_unit")
  testthat::expect_identical(
    bees$status_match_single_unit,
    "recovered_single_unit"
  )
  testthat::expect_identical(bees$seed_unit_match_single_unit, "no")
  testthat::expect_true(bees$recovered_by_match_single_unit)
  # n_rows_recovered_single_unit includes both heads (2) and other-unit rows (2).
  testthat::expect_equal(res$summary$n_rows_recovered_single_unit, 4L)

  # Matrix checks: pigs balanced in heads with exact scale invariance;
  # bees ("no") is not a standard tonnes/heads seed so has_matrix_* are FALSE.
  mc_pigs <- dplyr::filter(res$matrix_checks, .data$item_cbs_code == 1049L)
  mc_bees <- dplyr::filter(res$matrix_checks, .data$item_cbs_code == 1181L)
  testthat::expect_true(mc_pigs$has_matrix_match_single_unit)
  testthat::expect_true(mc_pigs$has_matrix_target)
  testthat::expect_lt(mc_pigs$scale_invariance_max_diff, 1e-12)
  # Including stock_withdrawal (10,000) gives 810,000 own-use plus 100,000 imports.
  testthat::expect_equal(mc_pigs$io_import_share_lost, 100000 / 910000)
  testthat::expect_false(mc_bees$has_matrix_tonnes)
  testthat::expect_false(mc_bees$has_matrix_match_single_unit)
  testthat::expect_false(mc_bees$has_matrix_target)
  testthat::expect_true(is.na(mc_bees$scale_invariance_max_diff))
  testthat::expect_false(mc_bees$mixed_unit_contamination)

  # Monetary-only btd becomes 0-row after normalization and carries restricted access.
  mon_r <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,      ~value,
      2010L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "1000 USD", 500
    ),
    tibble::tibble(data_access = "restricted")
  )
  res_mon <- whep::diagnose_head_trade_seeding(mon_r)
  testthat::expect_equal(nrow(res_mon$groups), 0L)
  testthat::expect_equal(res_mon$summary$n_groups_total, 0L)
  testthat::expect_identical(
    whep::whep_data_access(res_mon$summary),
    "restricted"
  )
})

testthat::test_that("diagnose_head_trade_seeding covers tonnes-only, heads-only, and mismatch arms", {
  # Pure tonnes-only (skips bt_heads balancing completely).
  btd_ton <- dplyr::filter(.hts_test_btd(), .data$item_cbs_code == 2511L)
  cbs_ton <- dplyr::filter(.hts_test_cbs(), .data$item_cbs_code == 2511L)
  res_ton <- whep::diagnose_head_trade_seeding(btd_ton, cbs_ton)
  testthat::expect_equal(nrow(res_ton$matrix_checks), 1L)
  testthat::expect_equal(res_ton$matrix_checks$tvd_tonnes_vs_target, 0)
  testthat::expect_equal(res_ton$matrix_checks$tvd_single_vs_target, 0)
  testthat::expect_true(is.na(res_ton$matrix_checks$tvd_target_vs_obs_heads))
  testthat::expect_false(res_ton$matrix_checks$io_identity_fallback_tonnes)
  testthat::expect_equal(res_ton$matrix_checks$io_import_share_lost, 0)
  testthat::expect_lt(res_ton$matrix_checks$scale_invariance_max_diff, 1e-12)

  # Heads-only btd anchored to tonnes CBS margins: target drops, single_unit recovers
  # (exercises m_tgt = NULL, m_ref <- m_sgl branch and seed_margin_mismatch_single).
  btd_h <- dplyr::filter(
    .hts_test_btd(),
    .data$year == 2010L,
    .data$item_cbs_code == 1049L
  )
  cbs_h_ton <- dplyr::filter(
    .hts_test_cbs(),
    .data$year == 2010L,
    .data$item_cbs_code == 1049L
  ) |>
    dplyr::mutate(unit = "tonnes")
  res_mis <- whep::diagnose_head_trade_seeding(btd_h, cbs_h_ton)
  testthat::expect_true(res_mis$groups$recovered_by_match_single_unit)
  testthat::expect_false(res_mis$groups$recovered_by_target)
  testthat::expect_true(res_mis$groups$seed_margin_mismatch_single)
  testthat::expect_false(res_mis$matrix_checks$has_matrix_tonnes)
  testthat::expect_true(res_mis$matrix_checks$has_matrix_match_single_unit)
  testthat::expect_false(res_mis$matrix_checks$has_matrix_target)
  testthat::expect_lt(res_mis$matrix_checks$scale_invariance_max_diff, 1e-12)

  # Multi-year by_item rollup joins item_cbs_name and preserves NA for unknown code.
  btd_multi <- dplyr::bind_rows(
    .hts_test_btd(),
    tibble::tribble(
      ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,   ~value,
      2012L, 99999L,         "DEU-1990-2025", "ESP-1800-2025", "heads", 500
    )
  )
  res_multi <- whep::diagnose_head_trade_seeding(btd_multi, .hts_test_cbs())
  pigs_bi <- dplyr::filter(res_multi$by_item, .data$item_cbs_code == 1049L)
  unk_bi <- dplyr::filter(res_multi$by_item, .data$item_cbs_code == 99999L)
  testthat::expect_identical(pigs_bi$item_cbs_name, "Pigs")
  testthat::expect_equal(pigs_bi$n_groups, 2L)
  testthat::expect_equal(c(pigs_bi$year_min, pigs_bi$year_max), c(2010L, 2016L))
  testthat::expect_true(is.na(unk_bi$item_cbs_name))

  # Mixed-unit CBS margins abort loudly via .cbs_margin_units().
  cbs_mixed <- dplyr::bind_rows(
    cbs_ton,
    dplyr::mutate(cbs_ton[1L, ], unit = "heads")
  )
  testthat::expect_error(
    whep::diagnose_head_trade_seeding(btd_ton, cbs_mixed),
    "unit"
  )

  # Additional scalar/vector validation guards.
  testthat::expect_error(
    whep::diagnose_head_trade_seeding(btd_ton, scale_factor = c(0.5, 1)),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_head_trade_seeding(btd_ton, scale_factor = -0.2),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_head_trade_seeding(
      btd_ton,
      compute_matrices = c(TRUE, FALSE)
    ),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_head_trade_seeding(btd_ton, live_animal_codes = "1049"),
    class = "whep_hts_invalid_arg"
  )
})

# -- Direct unit tests for internal head_trade_seeding helpers -----------------

testthat::test_that(".hts_single_unit_map and .hts_seed_single_unit cover all unit cases", {
  empty_r <- whep::whep_carry_access(
    .hts_test_btd()[0L, ],
    tibble::tibble(data_access = "restricted")
  )
  map0 <- whep:::.hts_single_unit_map(empty_r)
  testthat::expect_equal(nrow(map0), 0L)
  testthat::expect_identical(
    names(map0),
    c("year", "item_cbs_code", "seed_unit", "n_units", "has_tonnes")
  )
  testthat::expect_identical(whep::whep_data_access(map0), "restricted")

  seed0 <- whep:::.hts_seed_single_unit(empty_r)
  testthat::expect_equal(nrow(seed0), 0L)
  testthat::expect_false("unit" %in% names(seed0))
  testthat::expect_identical(whep::whep_data_access(seed0), "restricted")

  # All-NA unit group, dual-unit group with NA row, heads-only, and mixed non-mass.
  btd_all <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,         ~value,
      2010L, 1001L,          "DEU-1990-2025", "ESP-1800-2025", NA_character_, 10,
      2010L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "heads",       50,
      2010L, 2511L,          "DEU-1990-2025", "ESP-1800-2025", "tonnes",      100,
      2010L, 2511L,          "DEU-1990-2025", "FRA-1919-2025", NA_character_, 20,
      2010L, 1181L,          "DEU-1990-2025", "ESP-1800-2025", "heads",       30,
      2010L, 1181L,          "DEU-1990-2025", "FRA-1919-2025", "no",          40
    ),
    tibble::tibble(data_access = "restricted")
  )
  umap <- whep:::.hts_single_unit_map(btd_all)
  testthat::expect_identical(whep::whep_data_access(umap), "restricted")
  g_na <- dplyr::filter(umap, .data$item_cbs_code == 1001L)
  testthat::expect_equal(g_na$n_units, 0L)
  testthat::expect_false(g_na$has_tonnes)
  testthat::expect_true(is.na(g_na$seed_unit))
  testthat::expect_identical(
    dplyr::filter(umap, .data$item_cbs_code == 1049L)$seed_unit,
    "heads"
  )
  testthat::expect_identical(
    dplyr::filter(umap, .data$item_cbs_code == 2511L)$seed_unit,
    "tonnes"
  )
  testthat::expect_true(is.na(
    dplyr::filter(umap, .data$item_cbs_code == 1181L)$seed_unit
  ))

  testthat::expect_warning(
    testthat::expect_warning(
      seeded <- whep:::.hts_seed_single_unit(btd_all, unit_map = umap),
      class = "whep_btd_single_unit_drop"
    ),
    class = "whep_btd_mixed_non_mass_seed"
  )
  testthat::expect_false("unit" %in% names(seeded))
  testthat::expect_identical(whep::whep_data_access(seeded), "restricted")
  testthat::expect_setequal(seeded$item_cbs_code, c(1049L, 2511L))
  testthat::expect_equal(nrow(seeded), 2L)

  # Warning helpers are silent no-ops on 0-row frames.
  testthat::expect_no_warning(whep:::.hts_warn_single_unit_drop(empty_r))
  testthat::expect_no_warning(whep:::.hts_warn_mixed_non_mass(empty_r))
})

testthat::test_that("internal TVD, contamination, import-share, and scale helpers stay exact", {
  # .hts_group_mixed_check catches every forbidden seed state and passes valid ones.
  testthat::expect_identical(
    whep:::.hts_group_mixed_check(
      n_distinct = c(1L, 2L, 1L, 1L),
      n_tonnes = c(1L, 0L, 1L, 0L),
      su_tonnes = c("heads", NA_character_, "tonnes", NA_character_),
      su_single = c("tonnes", "heads", "tonnes", "heads"),
      su_target = c("tonnes", NA_character_, "", "heads")
    ),
    c(TRUE, TRUE, TRUE, FALSE)
  )

  # .hts_check_su_present covers NA, empty, tonnes, heads, and unknown units.
  testthat::expect_false(whep:::.hts_check_su_present(
    NA_character_,
    FALSE,
    FALSE
  ))
  testthat::expect_true(whep:::.hts_check_su_present("", TRUE, TRUE))
  testthat::expect_false(whep:::.hts_check_su_present("tonnes", TRUE, FALSE))
  testthat::expect_true(whep:::.hts_check_su_present("tonnes", FALSE, TRUE))
  testthat::expect_false(whep:::.hts_check_su_present("heads", FALSE, TRUE))
  testthat::expect_true(whep:::.hts_check_su_present("heads", TRUE, FALSE))
  testthat::expect_true(whep:::.hts_check_su_present("litres", TRUE, TRUE))

  # .hts_partner_tvd: NULL, zero ref, identical, scale-invariant, disjoint, analytic.
  ref <- matrix(c(80, 20, 20, 80), nrow = 2L, byrow = TRUE)
  mat <- matrix(c(60, 40, 20, 80), nrow = 2L, byrow = TRUE)
  zeros <- matrix(0, nrow = 2L, ncol = 2L)
  testthat::expect_true(is.na(whep:::.hts_partner_tvd(NULL, ref)))
  testthat::expect_true(is.na(whep:::.hts_partner_tvd(mat, NULL)))
  testthat::expect_true(is.na(whep:::.hts_partner_tvd(mat, zeros)))
  testthat::expect_equal(whep:::.hts_partner_tvd(ref, ref), 0)
  testthat::expect_equal(whep:::.hts_partner_tvd(ref * 7, ref), 0)
  # Row 1 shifts 20% of mass (TVD = 0.2), row 2 unchanged (TVD = 0); equal weights 100 each -> 0.1.
  testthat::expect_equal(
    whep:::.hts_partner_tvd(mat, ref),
    0.1,
    tolerance = 1e-12
  )
  # Disjoint exporter (mat has 0 row sum where ref has positive exports) -> TVD = 1.
  testthat::expect_equal(whep:::.hts_partner_tvd(zeros, ref), 1)

  # .hts_import_share_lost covers missing production, not dropped, zero denom, stock_withdrawal.
  no_prod <- tibble::tibble(export = 10, import = 20)
  testthat::expect_true(is.na(whep:::.hts_import_share_lost(no_prod, TRUE)))
  zero_den <- tibble::tibble(production = 10, export = 20, import = 0)
  testthat::expect_equal(whep:::.hts_import_share_lost(zero_den, FALSE), 0)
  testthat::expect_equal(whep:::.hts_import_share_lost(zero_den, TRUE), 0)
  with_sw <- tibble::tibble(
    production = c(100, 50),
    stock_withdrawal = c(20, NA_real_),
    export = c(30, 0),
    import = c(0, 60)
  )
  # own = (100 + 20 - 30) + 50 = 140; imp = 60; share = 60 / 200 = 0.3.
  testthat::expect_equal(whep:::.hts_import_share_lost(with_sw, TRUE), 0.3)

  # .hts_scale_invariance_mat: NULL, zero-column area, and non-matching dimnames fallback.
  areas <- c("DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025")
  testthat::expect_true(is.na(
    whep:::.hts_scale_invariance_mat(NULL, with_sw, areas, 0.45)
  ))
  # Unnamed 2x2 subset matrix forces .extract_trade_matrix() fallback path.
  sub_mat <- matrix(
    c(0, 50, 0, 0),
    nrow = 2L,
    dimnames = list(areas[1:2], areas[1:2])
  )
  cbs_sub <- tibble::tribble(
    ~polity_code,    ~production, ~stock_withdrawal, ~export, ~import,
    "DEU-1990-2025", 200,         10,                50,      0,
    "ESP-1800-2025", 100,         NA_real_,          0,       50
  )
  diff_sub <- whep:::.hts_scale_invariance_mat(sub_mat, cbs_sub, areas, 0.33)
  testthat::expect_lt(diff_sub, 1e-12)
  # Without production column, zero columns stay safe (no NaN).
  diff_noprod <- whep:::.hts_scale_invariance_mat(
    sub_mat,
    dplyr::select(cbs_sub, -"production"),
    areas,
    0.33
  )
  testthat::expect_lt(diff_noprod, 1e-12)
})

testthat::test_that(".hts_scale_invariance_mat and .hts_import_share_lost coalesce NA production/export to 0", {
  btd <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_code,      ~to_code,        ~unit,   ~value,
    2010L, 1049L,          "DEU-1990-2025", "ESP-1800-2025", "heads", 50000
  )
  cbs_na <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code,    ~unit,   ~production, ~export,  ~import,
    2010L, 1049L,          "DEU-1990-2025", "heads", 200000,      50000,    NA_real_,
    2010L, 1049L,          "ESP-1800-2025", "heads", 150000,      NA_real_, 50000,
    2010L, 1049L,          "FRA-1919-2025", "heads", NA_real_,    NA_real_, NA_real_
  )
  cbs_zero <- dplyr::mutate(
    cbs_na,
    production = dplyr::coalesce(.data$production, 0),
    export = dplyr::coalesce(.data$export, 0),
    import = dplyr::coalesce(.data$import, 0)
  )

  diag_na <- whep::diagnose_head_trade_seeding(btd, cbs_na)
  diag_zero <- whep::diagnose_head_trade_seeding(btd, cbs_zero)

  testthat::expect_false(is.na(diag_na$matrix_checks$scale_invariance_max_diff))
  testthat::expect_lt(diag_na$matrix_checks$scale_invariance_max_diff, 1e-12)
  testthat::expect_false(is.na(diag_na$summary$max_scale_invariance_diff))
  testthat::expect_lt(diag_na$summary$max_scale_invariance_diff, 1e-12)
  testthat::expect_equal(
    diag_na$matrix_checks$io_import_share_lost,
    50000 / 350000,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    diag_na$matrix_checks$io_import_share_lost,
    diag_zero$matrix_checks$io_import_share_lost,
    tolerance = 1e-12
  )
})
