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
