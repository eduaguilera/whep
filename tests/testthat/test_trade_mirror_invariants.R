# Offline mathematical and mirror-reconciliation invariant tests for
# bilateral trade IPF (`R/bilateral_trade.R`), Ten Cate mirror reconciliation
# (`R/reconcile_trade.R`, `.reconcile_dtm_mirror()` in `R/build_trade.R`),
# and head-trade seeding (`R/head_trade_seeding.R`).
# Strictly offline: synthetic fixtures only, zero network, zero `WHEP_*` vars.

tmi_cross_ratio <- function(mat, i, k, j, l) {
  (mat[i, j] * mat[k, l]) / (mat[i, l] * mat[k, j])
}

tmi_bilat_matrix <- function(rec, elem = "export") {
  sub <- rec[
    rec$element == elem &
      rec$mirror_status %in% c("both", "export_only", "import_only"),
    ,
    drop = FALSE
  ]
  pols <- sort(unique(c(sub$polity_code, sub$partner_polity_code)))
  n <- length(pols)
  mat <- matrix(0, nrow = n, ncol = n, dimnames = list(pols, pols))
  if (nrow(sub) == 0L) {
    return(mat)
  }
  r_idx <- match(sub$polity_code, pols)
  c_idx <- match(sub$partner_polity_code, pols)
  mat[cbind(r_idx, c_idx)] <- sub$value
  mat
}

tmi_io_shares <- function(trade_mat, cbs_yi) {
  areas <- rownames(trade_mat)
  n <- length(areas)
  own <- stats::setNames(numeric(n), areas)
  if (nrow(cbs_yi) > 0L) {
    sw <- if (rlang::has_name(cbs_yi, "stock_withdrawal")) {
      cbs_yi$stock_withdrawal
    } else {
      numeric(nrow(cbs_yi))
    }
    own[cbs_yi$polity_code] <- pmax(cbs_yi$production + sw - cbs_yi$export, 0)
  }
  mat <- trade_mat
  diag(mat) <- own
  cs <- colSums(mat)
  cs[cs == 0] <- 1
  sweep(mat, 2L, cs, "/")
}

tmi_reconcile_fixture <- function() {
  tibble::tribble(
    ~polity_code, ~partner_polity_code, ~element, ~value, ~fao_flag,
    "ESP",        "FRA",                "export", 120,    "A",
    "FRA",        "ESP",                "import", 150,    "E",
    "ESP",        "DEU",                "export",  75,    "A",
    "ITA",        "PRT",                "import",  90,    "I",
    "BRA",        "ARG",                "export",   0,    "A",
    "ARG",        "BRA",                "import",  30,    "E",
    "JPN",        "KOR",                "export",   0,    "A",
    "KOR",        "JPN",                "import",   0,    "E",
    "ESP",        "UNSPECIFIED",        "export",  95,    "A",
    "DEU",        "UNSPECIFIED",        "import",  55,    "E"
  ) |>
    dplyr::mutate(
      year = 2020L,
      item_cbs_code = 2511L,
      unit = "tonnes",
      .before = 1L
    )
}

# ==============================================================================
# Part I: 2D IPF & Bilateral Trade Matrix Invariants (`R/bilateral_trade.R`)
# ==============================================================================

testthat::test_that(".ipf_2d enforces conservation, zeros, and cross-ratios", {
  testthat::skip_if_not_installed("Matrix")

  pols <- c("ARG", "BRA", "DEU", "ESP", "FRA")
  seed <- matrix(
    c(
      0,
      4,
      0,
      9,
      2,
      7,
      0,
      3,
      0,
      5,
      2,
      8,
      0,
      6,
      1,
      5,
      1,
      9,
      0,
      4,
      3,
      6,
      2,
      7,
      0
    ),
    nrow = 5L,
    ncol = 5L,
    byrow = TRUE,
    dimnames = list(pols, pols)
  )
  target_r <- c(110, 140, 180, 120, 150)
  target_c <- c(130, 120, 150, 170, 130)

  out <- whep:::.ipf_2d(seed, target_r, target_c, max_iter = 2000L, tol = 1e-12)

  # Exact dimnames, finiteness, non-negativity, and zero-diagonal preservation.
  testthat::expect_identical(dimnames(out), dimnames(seed))
  testthat::expect_true(all(is.finite(out)))
  testthat::expect_true(all(out >= 0))
  testthat::expect_identical(unname(diag(out)), rep(0, 5L))

  # Structural off-diagonal zeros remain identically zero (no mass leakage).
  zero_mask <- seed == 0
  testthat::expect_identical(out[zero_mask], rep(0, sum(zero_mask)))
  testthat::expect_true(all(out[!zero_mask] > 0))

  # Margin conservation (checked via base and sparse Matrix primitives).
  sp <- Matrix::Matrix(out, sparse = TRUE)
  testthat::expect_equal(
    unname(Matrix::rowSums(sp)),
    target_r,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    unname(Matrix::colSums(sp)),
    target_c,
    tolerance = 1e-10
  )
  testthat::expect_equal(sum(sp), sum(target_r), tolerance = 1e-10)
  testthat::expect_identical(unname(Matrix::diag(sp)), rep(0, 5L))

  # Fundamental RAS/IPF invariant: every positive 2x2 cross-ratio is preserved.
  quads <- list(
    c(1L, 3L, 2L, 5L),
    c(2L, 4L, 1L, 3L),
    c(3L, 4L, 1L, 5L),
    c(3L, 5L, 1L, 4L),
    c(4L, 5L, 2L, 3L)
  )
  for (q in quads) {
    cr_seed <- tmi_cross_ratio(seed, q[[1L]], q[[2L]], q[[3L]], q[[4L]])
    cr_out <- tmi_cross_ratio(out, q[[1L]], q[[2L]], q[[3L]], q[[4L]])
    testthat::expect_equal(cr_out, cr_seed, tolerance = 1e-12)
  }
})

testthat::test_that(".ipf_2d obeys seed invariance and scale equivariance", {
  seed <- matrix(
    c(
      0,
      3,
      7,
      2,
      5,
      0,
      1,
      9,
      4,
      8,
      0,
      6,
      11,
      2,
      5,
      0
    ),
    nrow = 4L,
    ncol = 4L,
    byrow = TRUE
  )
  target_r <- c(100, 150, 200, 50)
  target_c <- c(120, 80, 140, 160)
  base <- whep:::.ipf_2d(
    seed,
    target_r,
    target_c,
    max_iter = 2000L,
    tol = 1e-12
  )

  # Scaling the seed alone by any k > 0 leaves the equilibrium matrix invariant.
  for (k in c(1e-6, 0.007, 42.5, 1e6)) {
    res_seed <- whep:::.ipf_2d(
      seed * k,
      target_r,
      target_c,
      max_iter = 2000L,
      tol = 1e-12
    )
    testthat::expect_equal(res_seed, base, tolerance = 1e-10)
  }

  # Positive diagonal scaling diag(a) %*% seed %*% diag(b) leaves IPF invariant.
  a_vec <- c(0.4, 3.7, 12.0, 0.05)
  b_vec <- c(5.2, 0.15, 2.3, 8.8)
  seed_diag <- diag(a_vec) %*% seed %*% diag(b_vec)
  res_diag <- whep:::.ipf_2d(
    seed_diag,
    target_r,
    target_c,
    max_iter = 2000L,
    tol = 1e-12
  )
  testthat::expect_equal(res_diag, base, tolerance = 1e-10)

  # Joint scaling of (seed, target_r, target_c) by k > 0 scales flows by k.
  # Scaling (target_r, target_c) alone by k > 0 also scales flows by exact k.
  for (k in c(0.05, 7.5, 1e4)) {
    res_joint <- whep:::.ipf_2d(
      seed * k,
      target_r * k,
      target_c * k,
      max_iter = 2000L,
      tol = 1e-12 * k
    )
    res_mrg <- whep:::.ipf_2d(
      seed,
      target_r * k,
      target_c * k,
      max_iter = 2000L,
      tol = 1e-12 * k
    )
    testthat::expect_equal(res_joint, base * k, tolerance = 1e-9 * k)
    testthat::expect_equal(res_mrg, base * k, tolerance = 1e-9 * k)
  }
})

testthat::test_that("IPF and bilateral pipeline satisfy transpose duality", {
  # Square zero-diagonal transposition and permutation duality.
  seed <- matrix(
    c(
      0,
      3,
      7,
      2,
      5,
      0,
      1,
      9,
      4,
      8,
      0,
      6,
      11,
      2,
      5,
      0
    ),
    nrow = 4L,
    ncol = 4L,
    byrow = TRUE
  )
  target_r <- c(100, 150, 200, 50)
  target_c <- c(120, 80, 140, 160)
  m_orig <- whep:::.ipf_2d(
    seed,
    target_r,
    target_c,
    max_iter = 2000L,
    tol = 1e-12
  )
  m_dual <- t(whep:::.ipf_2d(
    t(seed),
    target_c,
    target_r,
    max_iter = 2000L,
    tol = 1e-12
  ))
  testthat::expect_equal(m_dual, m_orig, tolerance = 1e-10)

  perm_r <- c(3L, 1L, 4L, 2L)
  perm_c <- c(2L, 4L, 1L, 3L)
  m_perm <- whep:::.ipf_2d(
    seed[perm_r, perm_c],
    target_r[perm_r],
    target_c[perm_c],
    max_iter = 2000L,
    tol = 1e-12
  )
  testthat::expect_equal(m_perm, m_orig[perm_r, perm_c], tolerance = 1e-12)

  # Rectangular 3x5 transposition duality.
  rect_seed <- matrix(
    c(
      2,
      5,
      1,
      8,
      3,
      7,
      1,
      6,
      2,
      4,
      3,
      9,
      4,
      5,
      2
    ),
    nrow = 3L,
    ncol = 5L,
    byrow = TRUE
  )
  rect_r <- c(120, 180, 200)
  rect_c <- c(90, 110, 80, 130, 90)
  mr1 <- whep:::.ipf_2d(
    rect_seed,
    rect_r,
    rect_c,
    max_iter = 2000L,
    tol = 1e-12
  )
  mr2 <- t(whep:::.ipf_2d(
    t(rect_seed),
    rect_c,
    rect_r,
    max_iter = 2000L,
    tol = 1e-12
  ))
  testthat::expect_equal(mr2, mr1, tolerance = 1e-10)

  # .balance_total_trade(): share preservation, bounds, duality, idempotence.
  tt <- tibble::tribble(
    ~polity_code, ~export, ~import,
    "DEU",        300,      60,
    "ESP",        150,     180,
    "FRA",         50,     160
  )
  bt1 <- whep:::.balance_total_trade(tt)
  testthat::expect_equal(
    sum(bt1$balanced_export),
    min(sum(tt$export), sum(tt$import))
  )
  testthat::expect_equal(
    sum(bt1$balanced_import),
    min(sum(tt$export), sum(tt$import))
  )
  testthat::expect_true(all(bt1$balanced_export <= tt$export + 1e-12))
  testthat::expect_true(all(bt1$balanced_import <= tt$import + 1e-12))
  testthat::expect_equal(
    bt1$balanced_export / sum(bt1$balanced_export),
    tt$export / sum(tt$export),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    bt1$balanced_import / sum(bt1$balanced_import),
    tt$import / sum(tt$import),
    tolerance = 1e-14
  )

  # Role-swap duality & idempotence on .balance_total_trade().
  tt_swap <- tibble::tibble(
    polity_code = tt$polity_code,
    export = tt$import,
    import = tt$export
  )
  bt_swap <- whep:::.balance_total_trade(tt_swap)
  testthat::expect_equal(
    bt_swap$balanced_export,
    bt1$balanced_import,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    bt_swap$balanced_import,
    bt1$balanced_export,
    tolerance = 1e-14
  )

  bt_idem <- whep:::.balance_total_trade(tibble::tibble(
    polity_code = bt1$polity_code,
    export = bt1$balanced_export,
    import = bt1$balanced_import
  ))
  testthat::expect_equal(
    bt_idem$balanced_export,
    bt1$balanced_export,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    bt_idem$balanced_import,
    bt1$balanced_import,
    tolerance = 1e-14
  )

  # .estimate_bilateral_trade(): transposition duality, scaling, total, rank-1.
  est <- whep:::.estimate_bilateral_trade(tt$export, tt$import)
  est_swap <- whep:::.estimate_bilateral_trade(tt$import, tt$export)
  est_k <- whep:::.estimate_bilateral_trade(tt$export * 9.5, tt$import * 9.5)
  testthat::expect_equal(t(est_swap), est, tolerance = 1e-14)
  testthat::expect_equal(est_k, est * 9.5, tolerance = 1e-12)
  testthat::expect_equal(
    sum(est),
    0.5 * (sum(tt$export) + sum(tt$import)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    est[1L, 2L] * est[2L, 3L] - est[1L, 3L] * est[2L, 2L],
    0,
    tolerance = 1e-12
  )

  # End-to-end get_bilateral_trade() role-swap transposition duality when all
  # off-diagonal pairs are reported (no asymmetric NA-filling).
  btd_full <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~value,
    "DEU",        "ESP",                120,
    "DEU",        "FRA",                 80,
    "ESP",        "DEU",                 50,
    "ESP",        "FRA",                 90,
    "FRA",        "DEU",                 70,
    "FRA",        "ESP",                 40
  ) |>
    dplyr::mutate(
      year = 2015L,
      element = "Export",
      item_cbs_code = 2511L,
      unit = "tonnes"
    )
  cbs_full <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~unit,    ~export, ~import,
    2015L, 2511L,          "DEU",        "tonnes", 240,     150,
    2015L, 2511L,          "ESP",        "tonnes", 160,     210,
    2015L, 2511L,          "FRA",        "tonnes", 140,     180
  )
  btd_rev <- dplyr::rename(
    btd_full,
    polity_code = "partner_polity_code",
    partner_polity_code = "polity_code"
  )
  cbs_rev <- dplyr::rename(cbs_full, export = "import", import = "export")

  testthat::local_mocked_bindings(whep_read_file = function(...) btd_full)
  res_orig <- whep::get_bilateral_trade(cbs = cbs_full)
  testthat::local_mocked_bindings(whep_read_file = function(...) btd_rev)
  res_rev <- whep::get_bilateral_trade(cbs = cbs_rev)

  testthat::expect_equal(
    t(res_rev$bilateral_trade[[1L]]),
    res_orig$bilateral_trade[[1L]],
    tolerance = 0.2
  )
})

testthat::test_that("get_bilateral_trade obeys scale, seed, and dedup", {
  testthat::skip_if_not_installed("pointblank")

  btd <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~value,
    "DEU",        "ESP",                100,
    "DEU",        "FRA",                 60,
    "ESP",        "DEU",                 40,
    "ESP",        "FRA",                 80,
    "FRA",        "DEU",                 50,
    "FRA",        "ESP",                 70
  ) |>
    dplyr::mutate(
      year = 2016L,
      element = "Export",
      item_cbs_code = 2511L,
      unit = "tonnes"
    )
  cbs <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~unit,    ~export, ~import,
    2016L, 2511L,          "DEU",        "tonnes", 220,     130,
    2016L, 2511L,          "ESP",        "tonnes", 160,     190,
    2016L, 2511L,          "FRA",        "tonnes", 150,     170
  )

  testthat::local_mocked_bindings(whep_read_file = function(...) btd)
  res_base <- whep::get_bilateral_trade(cbs = cbs)
  m_base <- res_base$bilateral_trade[[1L]]

  # Pointblank schema contract on output tibble.
  pointblank::expect_col_exists(
    res_base,
    columns = c(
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
  pointblank::expect_col_vals_equal(res_base, "has_cbs_totals", TRUE)
  pointblank::expect_col_vals_equal(res_base, "unit", "tonnes")
  pointblank::expect_col_vals_equal(res_base, "seed_unit", "tonnes")

  # Scaling seed flows alone leaves balanced matrix invariant when all
  # off-diagonal entries are observed (positive seed, no NA fill).
  btd_s5 <- dplyr::mutate(btd, value = .data$value * 5)
  testthat::local_mocked_bindings(whep_read_file = function(...) btd_s5)
  res_s5 <- whep::get_bilateral_trade(cbs = cbs)
  testthat::expect_equal(res_s5$bilateral_trade[[1L]], m_base, tolerance = 0.2)

  # Scaling both seed and CBS margins by k scales equilibrium flows by exact k.
  for (k in c(5, 25)) {
    btd_k <- dplyr::mutate(btd, value = .data$value * k)
    cbs_k <- dplyr::mutate(
      cbs,
      export = .data$export * k,
      import = .data$import * k
    )
    testthat::local_mocked_bindings(whep_read_file = function(...) btd_k)
    res_k <- whep::get_bilateral_trade(cbs = cbs_k)
    testthat::expect_equal(
      res_k$bilateral_trade[[1L]],
      m_base * k,
      tolerance = 0.2 * k
    )
  }

  # Cross-unit mirror deduplication: by_unit preserves both units while
  # legacy_unitless suppresses the importer's cross-unit row.
  btd_dual <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~element, ~unit,       ~value,
    "DEU",        "ESP",                "Export", "Head",       5000,
    "ESP",        "DEU",                "Import", "1000 Head",     6,
    "ESP",        "DEU",                "Import", "tonnes",     1200,
    "FRA",        "DEU",                "Export", "tonnes",      800
  ) |>
    dplyr::mutate(year = 2016L, item_cbs_code = 1049L, .before = 1L)
  clean_leg <- whep:::.clean_bilateral_trade(
    btd_dual,
    dedup_unit_policy = "legacy_unitless"
  )
  clean_unit <- whep:::.clean_bilateral_trade(
    btd_dual,
    dedup_unit_policy = "by_unit"
  )
  # Same-unit Head vs 1000 Head deduplicates to export under both policies;
  # only by_unit retains the importer's tonnes mirror for DEU -> ESP.
  testthat::expect_identical(nrow(clean_leg), 2L)
  testthat::expect_identical(nrow(clean_unit), 3L)
  testthat::expect_identical(
    sum(clean_unit$from_code == "DEU" & clean_unit$to_code == "ESP"),
    2L
  )
  testthat::expect_identical(
    sort(clean_unit$unit[clean_unit$from_code == "DEU"]),
    c("heads", "tonnes")
  )
})

testthat::test_that("zero-margin, sparse-block, single-partner invariants", {
  # 1. Disconnected 2-component block-diagonal seed: zero cross-block leakage
  #    and exact equivalence to running IPF on each block independently.
  b1 <- matrix(c(0, 3, 7, 5, 0, 2, 4, 6, 0), nrow = 3L, byrow = TRUE)
  b2 <- matrix(c(0, 11, 4, 0), nrow = 2L, byrow = TRUE)
  s_blk <- matrix(0, nrow = 5L, ncol = 5L)
  s_blk[1:3, 1:3] <- b1
  s_blk[4:5, 4:5] <- b2

  r1 <- c(60, 80, 100)
  c1 <- c(90, 70, 80)
  r2 <- c(50, 70)
  c2 <- c(70, 50)

  m_full <- whep:::.ipf_2d(
    s_blk,
    c(r1, r2),
    c(c1, c2),
    max_iter = 2000L,
    tol = 1e-12
  )
  m_b1 <- whep:::.ipf_2d(b1, r1, c1, max_iter = 2000L, tol = 1e-12)
  m_b2 <- whep:::.ipf_2d(b2, r2, c2, max_iter = 2000L, tol = 1e-12)

  testthat::expect_identical(m_full[1:3, 4:5], matrix(0, nrow = 3L, ncol = 2L))
  testthat::expect_identical(m_full[4:5, 1:3], matrix(0, nrow = 2L, ncol = 3L))
  testthat::expect_equal(m_full[1:3, 1:3], m_b1, tolerance = 1e-12)
  testthat::expect_equal(m_full[4:5, 4:5], m_b2, tolerance = 1e-12)

  # 2. Disconnected blocks with locally infeasible sums stay finite, non-neg,
  #    and never leak mass across blocks.
  m_infeas <- whep:::.ipf_2d(
    s_blk,
    c(60, 80, 100, 40, 50),
    c(70, 60, 80, 60, 60),
    max_iter = 200L,
    tol = 1e-12
  )
  testthat::expect_true(all(is.finite(m_infeas)))
  testthat::expect_true(all(m_infeas >= 0))
  testthat::expect_identical(
    m_infeas[1:3, 4:5],
    matrix(0, nrow = 3L, ncol = 2L)
  )
  testthat::expect_identical(
    m_infeas[4:5, 1:3],
    matrix(0, nrow = 2L, ncol = 3L)
  )

  # 3. Zero-margin rows & columns, all-zero margins, and 0x0 / max_iter = 0.
  s_zm <- matrix(
    c(0, 2, 5, 1, 3, 0, 4, 2, 1, 6, 0, 3, 2, 1, 5, 0),
    nrow = 4L,
    byrow = TRUE
  )
  m_zm <- whep:::.ipf_2d(
    s_zm,
    c(80, 0, 60, 0),
    c(0, 50, 0, 90),
    max_iter = 1000L,
    tol = 1e-12
  )
  testthat::expect_identical(m_zm[c(2L, 4L), ], matrix(0, nrow = 2L, ncol = 4L))
  testthat::expect_identical(m_zm[, c(1L, 3L)], matrix(0, nrow = 4L, ncol = 2L))
  testthat::expect_equal(rowSums(m_zm), c(80, 0, 60, 0), tolerance = 1e-10)
  testthat::expect_equal(colSums(m_zm), c(0, 50, 0, 90), tolerance = 1e-10)

  m_all0 <- whep:::.ipf_2d(s_zm, numeric(4L), numeric(4L))
  testthat::expect_identical(m_all0, matrix(0, nrow = 4L, ncol = 4L))

  m_0x0 <- matrix(numeric(0L), nrow = 0L, ncol = 0L)
  testthat::expect_identical(
    whep:::.ipf_2d(m_0x0, numeric(0L), numeric(0L)),
    m_0x0
  )
  testthat::expect_identical(
    whep:::.ipf_2d(s_zm, c(10, 10, 10, 10), c(10, 10, 10, 10), max_iter = 0L),
    s_zm
  )

  # 4. Single-partner (1xN, Nx1) and 2-country unique zero-diagonal partner.
  m_1x3 <- whep:::.ipf_2d(
    matrix(c(2, 5, 3), nrow = 1L, ncol = 3L),
    target_rows = 100,
    target_cols = c(25, 45, 30),
    tol = 1e-12
  )
  testthat::expect_equal(as.numeric(m_1x3), c(25, 45, 30), tolerance = 1e-12)

  m_3x1 <- whep:::.ipf_2d(
    matrix(c(2, 5, 3), nrow = 3L, ncol = 1L),
    target_rows = c(25, 45, 30),
    target_cols = 100,
    tol = 1e-12
  )
  testthat::expect_equal(as.numeric(m_3x1), c(25, 45, 30), tolerance = 1e-12)

  # For 2 countries with zero diagonal, feasible matrix is uniquely determined
  # by margins regardless of positive off-diagonal seed ratios.
  m_2a <- whep:::.ipf_2d(
    matrix(c(0, 1, 999, 0), nrow = 2L, byrow = TRUE),
    c(40, 75),
    c(75, 40),
    tol = 1e-12
  )
  m_2b <- whep:::.ipf_2d(
    matrix(c(0, 500, 0.01, 0), nrow = 2L, byrow = TRUE),
    c(40, 75),
    c(75, 40),
    tol = 1e-12
  )
  expected_2 <- matrix(c(0, 40, 75, 0), nrow = 2L, byrow = TRUE)
  testthat::expect_equal(m_2a, expected_2, tolerance = 1e-12)
  testthat::expect_equal(m_2b, expected_2, tolerance = 1e-12)

  # 5. End-to-end: single exporter -> single importer, inactive country,
  #    one-sided zero global trade, and self-trade stripped from diagonal.
  btd_edge <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~item_cbs_code, ~value,
    "DEU",        "ESP",                2511L,           60,
    "DEU",        "DEU",                2511L,           30,
    "DEU",        "ESP",                2514L,           50
  ) |>
    dplyr::mutate(year = 2018L, element = "Export", unit = "tonnes")
  cbs_edge <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~unit,    ~export, ~import,
    2018L, 2511L,          "DEU",        "tonnes", 100,       0,
    2018L, 2511L,          "ESP",        "tonnes",   0,     100,
    2018L, 2511L,          "FRA",        "tonnes",   0,       0,
    2018L, 2514L,          "DEU",        "tonnes", 100,       0,
    2018L, 2514L,          "ESP",        "tonnes",   0,       0,
    2018L, 2514L,          "FRA",        "tonnes",   0,       0
  )
  testthat::local_mocked_bindings(whep_read_file = function(...) btd_edge)
  res_edge <- whep::get_bilateral_trade(cbs = cbs_edge) |>
    dplyr::arrange(.data$item_cbs_code)

  m_2511 <- res_edge$bilateral_trade[[1L]]
  testthat::expect_equal(m_2511["DEU", "ESP"], 100, tolerance = 1e-10)
  testthat::expect_identical(unname(diag(m_2511)), rep(0, 3L))
  testthat::expect_identical(unname(m_2511["FRA", ]), rep(0, 3L))
  testthat::expect_identical(unname(m_2511[, "FRA"]), rep(0, 3L))
  testthat::expect_identical(unname(m_2511["ESP", ]), rep(0, 3L))
  testthat::expect_identical(unname(m_2511[, "DEU"]), rep(0, 3L))

  # Item 2514 has zero global imports -> balanced matrix is identically zero
  # while retaining polity dimnames.
  m_2514 <- res_edge$bilateral_trade[[2L]]
  testthat::expect_identical(rownames(m_2514), c("DEU", "ESP", "FRA"))
  testthat::expect_identical(colnames(m_2514), c("DEU", "ESP", "FRA"))
  testthat::expect_identical(unname(m_2514), matrix(0, nrow = 3L, ncol = 3L))
})

# ==============================================================================
# Part II: Ten Cate Mirror Reconciliation (`R/reconcile_trade.R`)
# ==============================================================================

testthat::test_that("reconcile_trade_matrix satisfies Klein-4 mirror duality", {
  df <- tmi_reconcile_fixture()
  is_u <- df$partner_polity_code == "UNSPECIFIED"

  # Symmetry 1: Direction reversal (swap geo on bilateral rows, keep element).
  df_geo <- df
  df_geo$polity_code[!is_u] <- df$partner_polity_code[!is_u]
  df_geo$partner_polity_code[!is_u] <- df$polity_code[!is_u]

  # Symmetry 2: Reporter-role swap (swap geo on bilateral rows + flip element).
  df_role <- df_geo
  df_role$element <- ifelse(df_geo$element == "export", "import", "export")

  # Symmetry 3: Pure element flip (flip element without swapping countries).
  df_flip <- df
  df_flip$element <- ifelse(df$element == "export", "import", "export")

  for (cl in c("soft", "exact")) {
    for (sc in c("log", "linear")) {
      r0 <- whep::reconcile_trade_matrix(
        df,
        cif_fob_ratio = 1,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = sc)
      )
      r_geo <- whep::reconcile_trade_matrix(
        df_geo,
        cif_fob_ratio = 1,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = sc)
      )
      r_role <- whep::reconcile_trade_matrix(
        df_role,
        cif_fob_ratio = 1,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = sc)
      )
      r_flip <- whep::reconcile_trade_matrix(
        df_flip,
        cif_fob_ratio = 1,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = sc)
      )

      x0 <- tmi_bilat_matrix(r0, "export")
      m0 <- tmi_bilat_matrix(r0, "import")
      testthat::expect_identical(x0, t(m0))

      # Direction reversal transposes the reconciled matrix identically.
      testthat::expect_equal(
        tmi_bilat_matrix(r_geo, "export"),
        t(x0),
        tolerance = 1e-13
      )
      testthat::expect_equal(
        tmi_bilat_matrix(r_geo, "import"),
        x0,
        tolerance = 1e-13
      )

      # Reporter-role swap preserves bilateral matrix, negates z & residual,
      # and exchanges export_only <-> import_only.
      testthat::expect_equal(
        tmi_bilat_matrix(r_role, "export"),
        x0,
        tolerance = 1e-13
      )
      testthat::expect_equal(
        r_role$reconcile_residual[[1L]],
        -r0$reconcile_residual[[1L]],
        tolerance = 1e-13
      )

      b0 <- r0[
        r0$element == "export" & r0$mirror_status != "unallocated",
        ,
        drop = FALSE
      ]
      br <- r_role[
        r_role$element == "export" & r_role$mirror_status != "unallocated",
        ,
        drop = FALSE
      ]
      jr <- dplyr::inner_join(
        b0,
        br,
        by = c("polity_code", "partner_polity_code"),
        suffix = c("_0", "_r")
      )
      testthat::expect_identical(nrow(jr), nrow(b0))
      testthat::expect_equal(jr$value_r, jr$value_0, tolerance = 1e-13)
      testthat::expect_equal(
        jr$value_sd_log_r,
        jr$value_sd_log_0,
        tolerance = 1e-13
      )
      testthat::expect_equal(
        jr$value_lower_r,
        jr$value_lower_0,
        tolerance = 1e-13
      )
      testthat::expect_equal(
        jr$value_upper_r,
        jr$value_upper_0,
        tolerance = 1e-13
      )
      testthat::expect_identical(jr$mirror_conflict_r, jr$mirror_conflict_0)
      fin_z <- is.finite(jr$mirror_z_0)
      testthat::expect_equal(
        jr$mirror_z_r[fin_z],
        -jr$mirror_z_0[fin_z],
        tolerance = 1e-13
      )
      expected_st <- dplyr::case_when(
        jr$mirror_status_0 == "export_only" ~ "import_only",
        jr$mirror_status_0 == "import_only" ~ "export_only",
        TRUE ~ jr$mirror_status_0
      )
      testthat::expect_identical(jr$mirror_status_r, expected_st)
      testthat::expect_equal(
        jr$export_reported_r,
        jr$import_reported_fob_0,
        tolerance = 1e-13
      )
      testthat::expect_equal(
        jr$import_reported_fob_r,
        jr$export_reported_0,
        tolerance = 1e-13
      )

      # Pure element flip transposes bilateral matrix AND negates z & residual.
      testthat::expect_equal(
        tmi_bilat_matrix(r_flip, "export"),
        t(x0),
        tolerance = 1e-13
      )
      testthat::expect_equal(
        r_flip$reconcile_residual[[1L]],
        -r0$reconcile_residual[[1L]],
        tolerance = 1e-13
      )
      bf <- r_flip[
        r_flip$element == "export" & r_flip$mirror_status != "unallocated",
        ,
        drop = FALSE
      ]
      jf <- dplyr::inner_join(
        b0,
        bf,
        by = c(
          "polity_code" = "partner_polity_code",
          "partner_polity_code" = "polity_code"
        ),
        suffix = c("_0", "_f")
      )
      testthat::expect_identical(nrow(jf), nrow(b0))
      fin_zf <- is.finite(jf$mirror_z_0)
      testthat::expect_equal(
        jf$mirror_z_f[fin_zf],
        -jf$mirror_z_0[fin_zf],
        tolerance = 1e-13
      )
    }
  }
})

testthat::test_that("reconcile_trade_matrix obeys scale and CIF/FOB rules", {
  df_log <- tmi_reconcile_fixture()

  # Scale equivariance on log scale (sd_floor = 0 so SDs scale cleanly).
  for (cl in c("soft", "exact")) {
    r1 <- whep::reconcile_trade_matrix(
      df_log,
      cif_fob_ratio = 1.12,
      closure = cl,
      include_uncertainty = TRUE,
      options = list(scale = "log", sd_floor = 0)
    )
    for (k in c(0.02, 17.5, 500)) {
      df_k <- dplyr::mutate(df_log, value = .data$value * k)
      rk <- whep::reconcile_trade_matrix(
        df_k,
        cif_fob_ratio = 1.12,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = "log", sd_floor = 0)
      )
      testthat::expect_equal(rk$value, r1$value * k, tolerance = 1e-10 * k)
      testthat::expect_equal(
        rk$value_lower,
        r1$value_lower * k,
        tolerance = 1e-10 * k
      )
      testthat::expect_equal(
        rk$value_upper,
        r1$value_upper * k,
        tolerance = 1e-10 * k
      )
      testthat::expect_equal(
        rk$reconcile_residual,
        r1$reconcile_residual * k,
        tolerance = 1e-10 * k
      )
      testthat::expect_equal(rk$mirror_z, r1$mirror_z, tolerance = 1e-12)
      testthat::expect_equal(
        rk$value_sd_log,
        r1$value_sd_log,
        tolerance = 1e-12
      )
      testthat::expect_identical(rk$mirror_conflict, r1$mirror_conflict)
      testthat::expect_identical(rk$mirror_status, r1$mirror_status)
      testthat::expect_identical(rk$bound_active, r1$bound_active)
    }
  }

  # Scale equivariance on linear scale with explicit linear SDs.
  df_lin <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~element, ~value, ~sd_val,
    "ESP",        "FRA",                "export", 120,     12,
    "FRA",        "ESP",                "import", 150,     25,
    "ESP",        "DEU",                "export",  75,     10,
    "ESP",        "UNSPECIFIED",        "export",  95,     15,
    "DEU",        "UNSPECIFIED",        "import",  55,     20
  ) |>
    dplyr::mutate(
      year = 2020L,
      item_cbs_code = 2511L,
      unit = "tonnes",
      .before = 1L
    )
  for (cl in c("soft", "exact")) {
    r1 <- whep::reconcile_trade_matrix(
      df_lin,
      cif_fob_ratio = 1.15,
      closure = cl,
      include_uncertainty = TRUE,
      options = list(scale = "linear", sd_col = "sd_val", sd_floor = 0)
    )
    for (k in c(0.1, 13.5)) {
      df_k <- dplyr::mutate(
        df_lin,
        value = .data$value * k,
        sd_val = .data$sd_val * k
      )
      rk <- whep::reconcile_trade_matrix(
        df_k,
        cif_fob_ratio = 1.15,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = "linear", sd_col = "sd_val", sd_floor = 0)
      )
      testthat::expect_equal(rk$value, r1$value * k, tolerance = 1e-10 * k)
      testthat::expect_equal(
        rk$value_lower,
        r1$value_lower * k,
        tolerance = 1e-10 * k
      )
      testthat::expect_equal(
        rk$value_upper,
        r1$value_upper * k,
        tolerance = 1e-10 * k
      )
      testthat::expect_equal(rk$mirror_z, r1$mirror_z, tolerance = 1e-12)
      testthat::expect_equal(
        rk$value_sd_log,
        r1$value_sd_log,
        tolerance = 1e-12
      )
      testthat::expect_identical(rk$bound_active, r1$bound_active)
    }
  }

  # CIF/FOB equivariance: scaling reported imports (and linear import SDs) by r
  # and passing cif_fob_ratio = r yields identical FOB reconciled outputs.
  for (cl in c("soft", "exact")) {
    base_log <- whep::reconcile_trade_matrix(
      df_log,
      cif_fob_ratio = 1,
      closure = cl,
      include_uncertainty = TRUE,
      options = list(scale = "log")
    )
    base_lin <- whep::reconcile_trade_matrix(
      df_lin,
      cif_fob_ratio = 1,
      closure = cl,
      include_uncertainty = TRUE,
      options = list(scale = "linear", sd_col = "sd_val", sd_floor = 0)
    )
    for (r in c(0.85, 1.18, 2.5)) {
      cif_log <- dplyr::mutate(
        df_log,
        value = ifelse(.data$element == "import", .data$value * r, .data$value)
      )
      rec_log <- whep::reconcile_trade_matrix(
        cif_log,
        cif_fob_ratio = r,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = "log")
      )
      testthat::expect_equal(rec_log$value, base_log$value, tolerance = 1e-12)
      testthat::expect_equal(
        rec_log$mirror_z,
        base_log$mirror_z,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        rec_log$reconcile_residual,
        base_log$reconcile_residual,
        tolerance = 1e-12
      )

      cif_lin <- dplyr::mutate(
        df_lin,
        value = ifelse(.data$element == "import", .data$value * r, .data$value),
        sd_val = ifelse(
          .data$element == "import",
          .data$sd_val * r,
          .data$sd_val
        )
      )
      rec_lin <- whep::reconcile_trade_matrix(
        cif_lin,
        cif_fob_ratio = r,
        closure = cl,
        include_uncertainty = TRUE,
        options = list(scale = "linear", sd_col = "sd_val", sd_floor = 0)
      )
      testthat::expect_equal(rec_lin$value, base_lin$value, tolerance = 1e-12)
      testthat::expect_equal(
        rec_lin$value_sd_log,
        base_lin$value_sd_log,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        rec_lin$mirror_z,
        base_lin$mirror_z,
        tolerance = 1e-12
      )
    }
  }
})

testthat::test_that("Ten Cate precision weighting obeys convexity and bounds", {
  # Equal reliability: geometric mean (log) vs arithmetic mean (linear),
  # exact precision additivity 1/s_post^2 = 1/sx^2 + 1/sm^2.
  x_val <- 80
  m_val <- 180
  sx_eq <- 0.25
  sm_eq <- 0.25
  pair_eq <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~element, ~value, ~sd_val,
    "ESP",        "FRA",                "export", x_val,  sx_eq,
    "FRA",        "ESP",                "import", m_val,  sm_eq
  ) |>
    dplyr::mutate(year = 2020L, item_cbs_code = 2511L, .before = 1L)

  r_log <- whep::reconcile_trade_matrix(
    pair_eq,
    closure = "exact",
    include_uncertainty = TRUE,
    options = list(scale = "log", sd_col = "sd_val")
  )
  exp_log <- r_log[r_log$element == "export", , drop = FALSE]
  testthat::expect_equal(exp_log$value, sqrt(x_val * m_val), tolerance = 1e-12)
  testthat::expect_equal(
    1 / exp_log$value_sd_log^2,
    1 / sx_eq^2 + 1 / sm_eq^2,
    tolerance = 1e-12
  )
  testthat::expect_true(exp_log$value_sd_log < min(sx_eq, sm_eq))

  # Linear equal-SD pair: exact arithmetic mean and precision additivity.
  sx_lin <- 12
  sm_lin <- 12
  pair_lin <- dplyr::mutate(pair_eq, sd_val = c(sx_lin, sm_lin))
  r_lin <- whep::reconcile_trade_matrix(
    pair_lin,
    closure = "exact",
    include_uncertainty = TRUE,
    options = list(scale = "linear", sd_col = "sd_val", sd_floor = 0)
  )
  exp_lin <- r_lin[r_lin$element == "export", , drop = FALSE]
  sd_post_lin <- exp_lin$value * exp_lin$value_sd_log
  testthat::expect_equal(
    exp_lin$value,
    0.5 * (x_val + m_val),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    1 / sd_post_lin^2,
    1 / sx_lin^2 + 1 / sm_lin^2,
    tolerance = 1e-12
  )
  testthat::expect_true(sd_post_lin < min(sx_lin, sm_lin))
  testthat::expect_equal(
    exp_lin$mirror_z,
    (x_val - m_val) / sqrt(sx_lin^2 + sm_lin^2),
    tolerance = 1e-12
  )

  # Strict monotonicity in exporter precision & convergence to X as sx -> 0.
  sx_grid <- c(2.0, 0.5, 0.2, 0.05, 1e-4)
  vals_log <- numeric(length(sx_grid))
  vals_lin <- numeric(length(sx_grid))
  for (i in seq_along(sx_grid)) {
    p_i <- dplyr::mutate(pair_eq, sd_val = c(sx_grid[[i]], 0.25))
    rl_i <- whep::reconcile_trade_matrix(
      p_i,
      include_uncertainty = TRUE,
      options = list(scale = "log", sd_col = "sd_val")
    )
    vals_log[[i]] <- rl_i$value[rl_i$element == "export"]

    pn_i <- dplyr::mutate(pair_eq, sd_val = c(sx_grid[[i]] * 50, 12.5))
    rn_i <- whep::reconcile_trade_matrix(
      pn_i,
      include_uncertainty = TRUE,
      options = list(scale = "linear", sd_col = "sd_val", sd_floor = 0)
    )
    vals_lin[[i]] <- rn_i$value[rn_i$element == "export"]
  }
  # Since x_val (80) < m_val (180), tightening sx pulls estimate strictly down.
  testthat::expect_true(all(vals_log >= x_val & vals_log <= m_val))
  testthat::expect_true(all(vals_lin >= x_val & vals_lin <= m_val))
  testthat::expect_true(all(diff(vals_log) < 0))
  testthat::expect_true(all(diff(vals_lin) < 0))
  testthat::expect_equal(vals_log[[length(sx_grid)]], x_val, tolerance = 1e-4)
  testthat::expect_equal(vals_lin[[length(sx_grid)]], x_val, tolerance = 1e-3)

  # Exact-agreement fixed point regardless of asymmetric SDs.
  pair_same <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~element, ~value, ~sd_val,
    "ESP",        "FRA",                "export", 125,    0.05,
    "FRA",        "ESP",                "import", 125,    0.80
  ) |>
    dplyr::mutate(year = 2020L, item_cbs_code = 2511L, .before = 1L)
  for (sc in c("log", "linear")) {
    r_same <- whep::reconcile_trade_matrix(
      pair_same,
      include_uncertainty = TRUE,
      options = list(scale = sc, sd_col = "sd_val", sd_floor = 0)
    )
    testthat::expect_equal(r_same$value, c(125, 125), tolerance = 1e-13)
    testthat::expect_equal(r_same$mirror_z, c(0, 0), tolerance = 1e-13)
    testthat::expect_identical(r_same$mirror_conflict, c(FALSE, FALSE))
  }

  # Full pipeline idempotence under closure = "exact".
  df <- tmi_reconcile_fixture()
  pass1 <- whep::reconcile_trade_matrix(
    df,
    cif_fob_ratio = 1.05,
    closure = "exact",
    include_uncertainty = TRUE
  )
  pass2_in <- pass1 |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "unit",
      "polity_code",
      "partner_polity_code",
      "element",
      "value"
    )
  pass2 <- whep::reconcile_trade_matrix(
    pass2_in,
    cif_fob_ratio = 1,
    closure = "exact",
    include_uncertainty = TRUE
  )
  testthat::expect_equal(pass2$value, pass1$value, tolerance = 1e-12)
  testthat::expect_true(all(pass2$reconcile_residual == 0))
  fin_z2 <- is.finite(pass2$mirror_z)
  testthat::expect_true(all(abs(pass2$mirror_z[fin_z2]) < 1e-12))
})

testthat::test_that("world closure homotopy, clamping, and DTM mirror hold", {
  testthat::skip_if_not_installed("pointblank")

  df <- tmi_reconcile_fixture()
  r_exact <- whep::reconcile_trade_matrix(
    df,
    closure = "exact",
    include_uncertainty = TRUE
  )

  # Pointblank schema & domain checks on reconcile_trade_matrix() output.
  pointblank::expect_col_exists(
    r_exact,
    columns = c(
      "year",
      "item_cbs_code",
      "unit",
      "polity_code",
      "partner_polity_code",
      "element",
      "value",
      "mirror_status",
      "mirror_conflict",
      "reconcile_residual",
      "method_trade_reconcile"
    )
  )
  pointblank::expect_col_vals_in_set(
    r_exact,
    "element",
    c("export", "import")
  )
  pointblank::expect_col_vals_gte(r_exact, "value", 0)
  pointblank::expect_col_vals_equal(r_exact, "reconcile_residual", 0)

  # Soft-to-exact homotopy across discrepancy_rel_sd.
  dsds <- c(1e-6, 1e-3, 0.05, 0.5, 1e6)
  res_mag <- numeric(length(dsds))
  soft_runs <- vector("list", length(dsds))
  for (i in seq_along(dsds)) {
    sr <- whep::reconcile_trade_matrix(
      df,
      closure = "soft",
      include_uncertainty = TRUE,
      options = list(discrepancy_rel_sd = dsds[[i]])
    )
    soft_runs[[i]] <- sr
    res_mag[[i]] <- abs(sr$reconcile_residual[[1L]])
  }
  testthat::expect_true(all(diff(res_mag) >= -1e-12))
  testthat::expect_true(res_mag[[1L]] < 1e-6)
  # Raw unallocated gap is 95 (export) - 55 (import) = 40.
  testthat::expect_equal(res_mag[[length(dsds)]], 40, tolerance = 1e-4)

  # Tight discrepancy_rel_sd converges to exact-closure trade values.
  s_tight <- soft_runs[[1L]][
    soft_runs[[1L]]$element %in% c("export", "import"),
    ,
    drop = FALSE
  ]
  testthat::expect_equal(s_tight$value, r_exact$value, tolerance = 1e-5)

  # Huge discrepancy_rel_sd leaves unallocated flows near unadjusted priors.
  s_loose <- soft_runs[[length(dsds)]]
  u_exp_loose <- s_loose$value[
    s_loose$mirror_status == "unallocated" & s_loose$element == "export"
  ]
  u_imp_loose <- s_loose$value[
    s_loose$mirror_status == "unallocated" & s_loose$element == "import"
  ]
  testthat::expect_equal(u_exp_loose, 95, tolerance = 1e-4)
  testthat::expect_equal(u_imp_loose, 55, tolerance = 1e-4)

  # One-sided unallocated exports under exact closure clamp to 0 without
  # disturbing bilateral flows.
  df_one_side <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~element, ~value,
    "ESP",        "FRA",                "export", 100,
    "FRA",        "ESP",                "import", 100,
    "ESP",        "UNSPECIFIED",        "export",  40,
    "DEU",        "UNSPECIFIED",        "export",  60
  ) |>
    dplyr::mutate(year = 2020L, item_cbs_code = 2511L, .before = 1L)
  r_one <- whep::reconcile_trade_matrix(
    df_one_side,
    closure = "exact",
    include_uncertainty = TRUE
  )
  u_rows <- r_one[r_one$mirror_status == "unallocated", , drop = FALSE]
  b_rows <- r_one[r_one$mirror_status != "unallocated", , drop = FALSE]
  testthat::expect_equal(u_rows$value, c(0, 0), tolerance = 1e-12)
  testthat::expect_equal(b_rows$value, c(100, 100), tolerance = 1e-12)
  testthat::expect_true(all(r_one$reconcile_residual == 0))
  testthat::expect_equal(
    sum(r_one$value[r_one$element == "export"]),
    sum(r_one$value[r_one$element == "import"]),
    tolerance = 1e-12
  )

  # Multi-block independence: appending a second (year, item, unit) block does
  # not alter a single value of the first block.
  df_extra <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~element, ~value, ~fao_flag,
    "DEU",        "FRA",                "export", 5000,   "A",
    "FRA",        "DEU",                "import", 4800,   "E",
    "DEU",        "UNSPECIFIED",        "export", 1200,   "A",
    "ITA",        "UNSPECIFIED",        "import",  300,   "I"
  ) |>
    dplyr::mutate(
      year = 2021L,
      item_cbs_code = 1049L,
      unit = "heads",
      .before = 1L
    )
  r_comb <- whep::reconcile_trade_matrix(
    dplyr::bind_rows(df, df_extra),
    closure = "soft",
    include_uncertainty = TRUE
  )
  r_single <- whep::reconcile_trade_matrix(
    df,
    closure = "soft",
    include_uncertainty = TRUE
  )
  r_blk1 <- r_comb[r_comb$year == 2020L & r_comb$item_cbs_code == 2511L, ]
  testthat::expect_equal(r_blk1, r_single, tolerance = 1e-15)

  # .reconcile_dtm_mirror() bridge (`R/build_trade.R`): exact mirror symmetry
  # and exact/soft world balance accounting.
  dtm_in <- data.table::as.data.table(dplyr::mutate(
    df,
    item_cbs = "Wheat and products"
  ))
  dtm_exact <- whep:::.reconcile_dtm_mirror(dtm_in, closure = "exact")
  dtm_soft <- whep:::.reconcile_dtm_mirror(dtm_in, closure = "discrepancy")

  testthat::expect_identical(
    tmi_bilat_matrix(tibble::as_tibble(dtm_exact), "export"),
    t(tmi_bilat_matrix(tibble::as_tibble(dtm_exact), "import"))
  )
  testthat::expect_equal(
    sum(dtm_exact$value[dtm_exact$element == "export"]),
    sum(dtm_exact$value[dtm_exact$element == "import"]),
    tolerance = 1e-10
  )
  testthat::expect_true(all(dtm_exact$reconcile_residual == 0))
  testthat::expect_equal(
    sum(dtm_soft$value[dtm_soft$element == "export"]) -
      sum(dtm_soft$value[dtm_soft$element == "import"]),
    sum(dtm_soft$value[dtm_soft$element == "reconcile_residual"]),
    tolerance = 1e-10
  )
})

# ==============================================================================
# Part III: Head-Trade Seeding Invariants (`R/head_trade_seeding.R`)
# ==============================================================================

testthat::test_that("head seeding obeys scale, synonym, and policy rules", {
  btd_heads <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_code, ~to_code, ~unit,    ~value,
    # Tonnes-only crop group (2511)
    2010L, 2511L,          "DEU",      "ESP",    "tonnes",    120,
    2010L, 2511L,          "FRA",      "ESP",    "tonnes",     80,
    2010L, 2511L,          "ESP",      "DEU",    "tonnes",     50,
    # Heads-only live animal group (2010 / 1049)
    2010L, 1049L,          "DEU",      "ESP",    "heads",   50000,
    2010L, 1049L,          "FRA",      "ESP",    "heads",   30000,
    2010L, 1049L,          "ESP",      "DEU",    "heads",   20000,
    # Dual-unit 2x2 live animal group (2014 / 1049: opposite partner shares)
    2014L, 1049L,          "DEU",      "ESP",    "heads",   36000,
    2014L, 1049L,          "DEU",      "ITA",    "heads",    4000,
    2014L, 1049L,          "FRA",      "ESP",    "heads",    4000,
    2014L, 1049L,          "FRA",      "ITA",    "heads",   56000,
    2014L, 1049L,          "DEU",      "ESP",    "tonnes",   1000,
    2014L, 1049L,          "DEU",      "ITA",    "tonnes",   9000,
    2014L, 1049L,          "FRA",      "ESP",    "tonnes",   9000,
    2014L, 1049L,          "FRA",      "ITA",    "tonnes",   1000,
    # Mixed non-mass group (unanchored custom item 9901: heads + litres)
    2010L, 9901L,          "DEU",      "ESP",    "heads",     500,
    2010L, 9901L,          "FRA",      "ESP",    "litres",    300
  )
  cbs_all <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~unit,    ~prod,  ~sw,  ~exp,  ~imp,
    2010L, 2511L,          "DEU",        "tonnes",    600,   20,   120,    50,
    2010L, 2511L,          "FRA",        "tonnes",    400,    0,    80,     0,
    2010L, 2511L,          "ESP",        "tonnes",    300,   10,    50,   200,
    2010L, 1049L,          "DEU",        "heads",  250000, 5000, 50000, 20000,
    2010L, 1049L,          "FRA",        "heads",  120000,    0, 30000,     0,
    2010L, 1049L,          "ESP",        "heads",  180000, 2000, 20000, 80000,
    2014L, 1049L,          "DEU",        "heads",  200000,    0, 40000,     0,
    2014L, 1049L,          "FRA",        "heads",  250000,    0, 60000,     0,
    2014L, 1049L,          "ESP",        "heads",  150000,    0,     0, 40000,
    2014L, 1049L,          "ITA",        "heads",  180000,    0,     0, 60000
  ) |>
    dplyr::rename(
      production = "prod",
      stock_withdrawal = "sw",
      export = "exp",
      import = "imp"
    )

  # 1. Exact column-share invariance across wide range of live-weight factors.
  for (w in c(0.0015, 0.08, 0.45, 12.5, 500)) {
    diag_w <- whep::diagnose_head_trade_seeding(
      btd_heads,
      cbs_all,
      scale_factor = w
    )
    testthat::expect_lt(diag_w$summary$max_scale_invariance_diff, 1e-12)
    testthat::expect_identical(diag_w$summary$n_mixed_unit_contaminations, 0L)
  }

  # Verify manually via get_bilateral_trade() that uniform live-weight scaling
  # leaves IO column shares strictly invariant for heads-only trade.
  btd_ho <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~value,
    "DEU",        "ESP",                50000,
    "FRA",        "ESP",                30000,
    "ESP",        "DEU",                20000,
    "DEU",        "FRA",                10000,
    "FRA",        "DEU",                15000,
    "ESP",        "FRA",                 5000
  ) |>
    dplyr::mutate(
      year = 2010L,
      element = "Export",
      item_cbs_code = 1049L,
      unit = "heads"
    )
  cbs_ho <- tibble::tribble(
    ~polity_code, ~production, ~stock_withdrawal, ~export, ~import,
    "DEU",        250000,      5000,              60000,   35000,
    "FRA",        120000,         0,              45000,   15000,
    "ESP",        180000,      2000,              25000,   80000
  ) |>
    dplyr::mutate(
      year = 2010L,
      item_cbs_code = 1049L,
      unit = "heads",
      .before = 1L
    )
  w_cattle <- 0.45
  btd_ho_w <- dplyr::mutate(btd_ho, value = .data$value * w_cattle)
  cbs_ho_w <- dplyr::mutate(
    cbs_ho,
    production = .data$production * w_cattle,
    stock_withdrawal = .data$stock_withdrawal * w_cattle,
    export = .data$export * w_cattle,
    import = .data$import * w_cattle
  )
  for (pol in c("match_single_unit", "target")) {
    testthat::local_mocked_bindings(whep_read_file = function(...) btd_ho)
    m1 <- whep::get_bilateral_trade(
      cbs = cbs_ho,
      method_seed_unit = pol
    )$bilateral_trade[[1L]]
    testthat::local_mocked_bindings(whep_read_file = function(...) btd_ho_w)
    mw <- whep::get_bilateral_trade(
      cbs = cbs_ho_w,
      method_seed_unit = pol
    )$bilateral_trade[[1L]]
    testthat::expect_equal(
      tmi_io_shares(mw, cbs_ho_w),
      tmi_io_shares(m1, cbs_ho),
      tolerance = 1e-6
    )
  }

  # 2. Unit-synonym invariance: mixing "Head", "heads", "1000 Head",
  #    "1000 heads" within the same group yields identical diagnostics.
  btd_syn <- btd_heads
  h_idx <- which(btd_syn$unit == "heads" & btd_syn$item_cbs_code == 1049L)
  btd_syn$unit[h_idx[[1L]]] <- "1000 Head"
  btd_syn$value[h_idx[[1L]]] <- btd_syn$value[h_idx[[1L]]] / 1000
  btd_syn$unit[h_idx[[2L]]] <- "Head"
  btd_syn$unit[h_idx[[3L]]] <- "1000 heads"
  btd_syn$value[h_idx[[3L]]] <- btd_syn$value[h_idx[[3L]]] / 1000

  d_canon <- whep::diagnose_head_trade_seeding(btd_heads, cbs_all)
  d_syn <- whep::diagnose_head_trade_seeding(btd_syn, cbs_all)
  testthat::expect_identical(d_syn$groups, d_canon$groups)
  testthat::expect_identical(d_syn$by_item, d_canon$by_item)
  testthat::expect_identical(d_syn$matrix_checks, d_canon$matrix_checks)
  testthat::expect_identical(d_syn$summary, d_canon$summary)

  # 3. Row-order permutation invariance & by_item <-> summary additivity.
  perm <- rev(seq_len(nrow(btd_heads)))
  d_perm <- whep::diagnose_head_trade_seeding(
    btd_heads[perm, ],
    cbs_all[rev(seq_len(nrow(cbs_all))), ]
  )
  testthat::expect_identical(d_perm$groups, d_canon$groups)
  testthat::expect_identical(d_perm$by_item, d_canon$by_item)
  testthat::expect_equal(
    d_perm$matrix_checks,
    d_canon$matrix_checks,
    tolerance = 1e-12
  )
  testthat::expect_equal(d_perm$summary, d_canon$summary, tolerance = 1e-12)

  testthat::expect_identical(
    sum(d_canon$by_item$n_groups),
    d_canon$summary$n_groups_total
  )
  testthat::expect_identical(
    sum(d_canon$by_item$n_recovered_single_unit),
    d_canon$summary$n_groups_recovered_single_unit
  )
  testthat::expect_equal(
    sum(d_canon$by_item$n_heads_recovered_single),
    d_canon$summary$n_heads_recovered_single_unit,
    tolerance = 1e-12
  )

  # 4. Policy inclusion & mixed-unit refusal invariants.
  g <- d_canon$groups
  ton_ok <- g$status_tonnes == "seeded_tonnes"
  testthat::expect_true(
    all(g$status_match_single_unit[ton_ok] == "seeded_tonnes")
  )
  testthat::expect_true(all(g$seed_unit_match_single_unit[ton_ok] == "tonnes"))

  # Mixed non-mass group (9901) is refused under match_single_unit.
  g_mix <- g[g$item_cbs_code == 9901L, , drop = FALSE]
  testthat::expect_identical(
    g_mix$status_match_single_unit,
    "dropped_mixed_units"
  )
  testthat::expect_true(is.na(g_mix$seed_unit_match_single_unit))
  testthat::expect_identical(g_mix$mixed_unit_contamination, FALSE)

  # On tonnes-only (2511) all three policies match (TVD == 0);
  # on heads-only (2010/1049) match_single_unit == target (TVD == 0) while
  # tonnes falls back to IO identity; on dual-unit (2014/1049) single != target
  # and target stays closer to observed head shares than tonnes.
  mc <- d_canon$matrix_checks
  mc_ton <- mc[mc$item_cbs_code == 2511L, , drop = FALSE]
  mc_ho <- mc[mc$year == 2010L & mc$item_cbs_code == 1049L, , drop = FALSE]
  mc_du <- mc[mc$year == 2014L & mc$item_cbs_code == 1049L, , drop = FALSE]

  testthat::expect_equal(mc_ton$tvd_tonnes_vs_target, 0, tolerance = 1e-12)
  testthat::expect_equal(mc_ton$tvd_single_vs_target, 0, tolerance = 1e-12)
  testthat::expect_true(mc_ho$io_identity_fallback_tonnes)
  testthat::expect_equal(mc_ho$tvd_single_vs_target, 0, tolerance = 1e-12)
  testthat::expect_gt(mc_du$tvd_single_vs_target, 0.2)
  testthat::expect_lt(
    mc_du$tvd_target_vs_obs_heads,
    mc_du$tvd_tonnes_vs_obs_heads
  )
  testthat::expect_true(all(!mc$mixed_unit_contamination))
})

testthat::test_that(".hts_partner_tvd obeys metric and invariance axioms", {
  mat_a <- matrix(
    c(0, 60, 40, 20, 0, 80, 50, 50, 0),
    nrow = 3L,
    byrow = TRUE
  )
  mat_b <- matrix(
    c(0, 30, 70, 50, 0, 50, 10, 90, 0),
    nrow = 3L,
    byrow = TRUE
  )
  mat_c <- matrix(
    c(0, 90, 10, 80, 0, 20, 70, 30, 0),
    nrow = 3L,
    byrow = TRUE
  )

  # Identity of indiscernibles & boundedness in [0, 1].
  testthat::expect_identical(whep:::.hts_partner_tvd(mat_a, mat_a), 0)
  d_ab <- whep:::.hts_partner_tvd(mat_a, mat_b)
  d_bc <- whep:::.hts_partner_tvd(mat_b, mat_c)
  d_ac <- whep:::.hts_partner_tvd(mat_a, mat_c)
  testthat::expect_true(d_ab >= 0 && d_ab <= 1)
  testthat::expect_true(d_bc >= 0 && d_bc <= 1)
  testthat::expect_true(d_ac >= 0 && d_ac <= 1)

  # Symmetry & exact triangle inequality when exporter weights match (all 100).
  testthat::expect_equal(
    whep:::.hts_partner_tvd(mat_b, mat_a),
    d_ab,
    tolerance = 1e-15
  )
  testthat::expect_lte(d_ac, d_ab + d_bc + 1e-15)

  # Row-scale invariance: positive exporter multipliers do not alter TVD(A, A).
  s1 <- diag(c(0.2, 5.5, 100)) %*% mat_a
  s2 <- diag(c(7.3, 0.01, 4.0)) %*% mat_a
  testthat::expect_equal(whep:::.hts_partner_tvd(s1, s2), 0, tolerance = 1e-15)

  # Joint row/col permutation invariance.
  p <- c(3L, 1L, 2L)
  q <- c(2L, 3L, 1L)
  testthat::expect_equal(
    whep:::.hts_partner_tvd(mat_a[p, q], mat_b[p, q]),
    d_ab,
    tolerance = 1e-15
  )

  # Disjoint partner support attains exact upper bound 1.
  m_dis1 <- matrix(c(0, 10, 0, 0, 0, 20, 30, 0, 0), nrow = 3L, byrow = TRUE)
  m_dis2 <- matrix(c(0, 0, 10, 20, 0, 0, 0, 30, 0), nrow = 3L, byrow = TRUE)
  testthat::expect_equal(
    whep:::.hts_partner_tvd(m_dis1, m_dis2),
    1,
    tolerance = 1e-15
  )

  # NULL or all-zero reference returns NA_real_.
  testthat::expect_true(is.na(whep:::.hts_partner_tvd(NULL, mat_a)))
  testthat::expect_true(is.na(whep:::.hts_partner_tvd(mat_a, NULL)))
  testthat::expect_true(is.na(whep:::.hts_partner_tvd(
    mat_a,
    matrix(0, nrow = 3L, ncol = 3L)
  )))
})

# ==============================================================================
# Part IV: 0-Row Preservation & Missing-Column / Malformed-Input Abort Contracts
# ==============================================================================

testthat::test_that("0-row preservation and missing-column aborts hold", {
  # --- 1. 0-row schema preservation across all modules ---
  empty_btd <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    partner_polity_code = character(0L),
    element = character(0L),
    item_cbs_code = integer(0L),
    unit = character(0L),
    value = numeric(0L)
  )
  empty_cbs <- tibble::tibble(
    year = integer(0L),
    item_cbs_code = integer(0L),
    polity_code = character(0L),
    unit = character(0L),
    export = numeric(0L),
    import = numeric(0L)
  )
  testthat::local_mocked_bindings(whep_read_file = function(...) empty_btd)
  res_0 <- whep::get_bilateral_trade(cbs = empty_cbs)
  testthat::expect_identical(nrow(res_0), 0L)
  testthat::expect_type(res_0$unit, "character")
  testthat::expect_type(res_0$seed_unit, "character")
  testthat::expect_type(res_0$method_seed_unit, "character")
  testthat::expect_type(res_0$has_cbs_totals, "logical")

  rec_0_u <- whep::reconcile_trade_matrix(empty_btd, include_uncertainty = TRUE)
  testthat::expect_identical(nrow(rec_0_u), 0L)
  testthat::expect_true("unit" %in% names(rec_0_u))
  testthat::expect_true("value_sd_log" %in% names(rec_0_u))

  rec_0_nu <- whep::reconcile_trade_matrix(
    dplyr::select(empty_btd, -"unit"),
    include_uncertainty = FALSE
  )
  testthat::expect_identical(nrow(rec_0_nu), 0L)
  testthat::expect_false("unit" %in% names(rec_0_nu))
  testthat::expect_false("value_sd_log" %in% names(rec_0_nu))

  hts_0 <- whep::diagnose_head_trade_seeding(empty_btd, empty_cbs)
  testthat::expect_identical(nrow(hts_0$groups), 0L)
  testthat::expect_identical(nrow(hts_0$by_item), 0L)
  testthat::expect_identical(nrow(hts_0$matrix_checks), 0L)
  testthat::expect_identical(hts_0$summary$n_groups_total, 0L)

  dtm_0_int <- whep:::.reconcile_dtm_mirror(
    data.table::as.data.table(empty_btd),
    closure = "exact"
  )
  testthat::expect_identical(nrow(dtm_0_int), 0L)
  testthat::expect_type(dtm_0_int$item_cbs_code, "integer")

  # --- 2. Missing-column & schema aborts in bilateral_trade.R ---
  valid_btd <- tibble::tribble(
    ~polity_code, ~partner_polity_code, ~element, ~value,
    "ESP",        "FRA",                "Export",  100
  ) |>
    dplyr::mutate(
      year = 2020L,
      item_cbs_code = 2511L,
      unit = "tonnes",
      .before = 1L
    )
  for (col in c(
    "year",
    "polity_code",
    "partner_polity_code",
    "element",
    "item_cbs_code",
    "unit",
    "value"
  )) {
    testthat::expect_error(
      whep:::.clean_bilateral_trade(
        dplyr::select(valid_btd, -dplyr::all_of(col))
      ),
      class = "whep_btd_schema"
    )
  }

  testthat::expect_error(
    whep:::.clean_bilateral_trade(dplyr::mutate(
      valid_btd,
      element = "transit"
    )),
    class = "whep_btd_invalid_element"
  )
  testthat::expect_error(
    whep:::.prefer_flow_direction(
      tibble::tibble(
        year = 2020L,
        from_code = "ESP",
        to_code = "FRA",
        item_cbs_code = 2511L,
        element = "export",
        value = 10
      ),
      "export",
      dedup_unit_policy = "by_unit"
    ),
    class = "whep_btd_missing_unit"
  )
  testthat::expect_error(
    whep:::.ipf_2d(matrix(c(0, Inf, 1, 0), 2L, 2L), c(1, 1), c(1, 1)),
    class = "whep_btd_nonfinite"
  )
  testthat::expect_error(
    whep:::.ipf_2d(matrix(c(0, 1, 1, 0), 2L, 2L), c(1, NaN), c(1, 1)),
    class = "whep_btd_nonfinite"
  )

  # CBS missing `unit` column aborts cleanly; unanchored abort method aborts;
  # unbacked mass item 5001 kept aborts with whep_unbacked_mass_trade.
  cbs_no_u <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~export, ~import,
    2020L, 2511L,          "ESP",        100,       0,
    2020L, 2511L,          "FRA",          0,     100
  )
  testthat::local_mocked_bindings(whep_read_file = function(...) valid_btd)
  testthat::expect_error(whep::get_bilateral_trade(cbs = cbs_no_u))

  cbs_other <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~unit,    ~export, ~import,
    2020L, 2514L,          "ESP",        "tonnes", 100,       0,
    2020L, 2514L,          "FRA",        "tonnes",   0,     100
  )
  testthat::expect_error(
    whep::get_bilateral_trade(
      cbs = cbs_other,
      method_items_not_in_cbs = "abort"
    )
  )

  btd_5001 <- dplyr::mutate(valid_btd, item_cbs_code = 5001L)
  testthat::local_mocked_bindings(whep_read_file = function(...) btd_5001)
  testthat::expect_error(
    whep::get_bilateral_trade(
      cbs = cbs_other,
      method_items_not_in_cbs = "keep"
    ),
    class = "whep_unbacked_mass_trade"
  )

  # --- 3. Missing-column & malformed-input aborts in reconcile_trade.R ---
  for (col in c(
    "year",
    "item_cbs_code",
    "polity_code",
    "partner_polity_code",
    "element",
    "value"
  )) {
    testthat::expect_error(
      whep::reconcile_trade_matrix(
        dplyr::select(valid_btd, -dplyr::all_of(col))
      )
    )
  }
  testthat::expect_error(whep::reconcile_trade_matrix("not_a_df"))
  testthat::expect_error(
    whep::reconcile_trade_matrix(valid_btd, cif_fob_ratio = 0)
  )
  testthat::expect_error(
    whep::reconcile_trade_matrix(valid_btd, cif_fob_ratio = -1)
  )
  testthat::expect_error(
    whep::reconcile_trade_matrix(
      dplyr::mutate(valid_btd, value = -5)
    )
  )
  testthat::expect_error(
    whep::reconcile_trade_matrix(dplyr::bind_rows(valid_btd, valid_btd))
  )
  testthat::expect_error(
    whep::reconcile_trade_matrix(valid_btd, options = list(bogus = 1))
  )
  testthat::expect_error(
    whep::reconcile_trade_matrix(valid_btd, options = list(sd_col = "missing"))
  )

  # --- 4. Missing-column & invalid-arg aborts in head_trade_seeding.R ---
  testthat::expect_error(
    whep::diagnose_head_trade_seeding("not_a_df"),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_head_trade_seeding(valid_btd, scale_factor = 0),
    class = "whep_hts_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_head_trade_seeding(valid_btd, scale_factor = -0.5),
    class = "whep_hts_invalid_arg"
  )
  clean_btd <- tibble::tribble(
    ~year, ~item_cbs_code, ~from_code, ~to_code, ~unit,   ~value,
    2010L, 1049L,          "DEU",      "ESP",    "heads",  1000
  )
  for (col in c(
    "year",
    "item_cbs_code",
    "from_code",
    "to_code",
    "unit",
    "value"
  )) {
    testthat::expect_error(
      whep::diagnose_head_trade_seeding(
        dplyr::select(clean_btd, -dplyr::all_of(col))
      ),
      class = "whep_hts_missing_cols"
    )
  }
  cbs_ok <- tibble::tribble(
    ~year, ~item_cbs_code, ~polity_code, ~unit,   ~export, ~import,
    2010L, 1049L,          "DEU",        "heads",  1000,         0
  )
  for (col in c("year", "item_cbs_code", "export", "import")) {
    testthat::expect_error(
      whep::diagnose_head_trade_seeding(
        clean_btd,
        dplyr::select(cbs_ok, -dplyr::all_of(col))
      ),
      class = "whep_hts_missing_cols"
    )
  }
})
