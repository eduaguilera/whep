# Offline algebraic and conservation invariant test suite for WHEP's FABIO /
# MRIO footprint and Leontief subsystem. Covers `R/leontief.R`, `R/footprint.R`,
# `R/footprint_balance.R`, `R/build_footprint.R`, `R/conservation.R`,
# `R/fabio_projection.R`, `R/footprint_grazing.R`,
# `R/footprint_stock_vintage.R`, `R/footprint_uncertainty.R`, and
# `R/sjos_n_footprint.R`.
#
# Strictly offline: zero network calls, zero pin reads, zero WHEP_* env vars.

# Shared synthetic offline fixtures -------------------------------------------

# Balanced 3-polity x 3-commodity MRIO exercising all three block-peeling
# partitions in `.fp_peel_core()`:
#   C (coupled core): ESP/FRA wheat (1, 4), ESP/FRA/DEU flour (2, 5, 8)
#   P (pure primary): DEU wheat (7) with zero incoming intermediate inputs
#   S (final sinks):  ESP/FRA/DEU beef (3, 6, 9) with zero outgoing rows
# ESP `other_uses` is an exact scalar multiple of ESP `food` (exercises RHS
# folding); FRA and DEU FD columns are non-proportional (unfolded branch).
.mrio_balanced_sys <- function() {
  pols <- c("ESP-1800-2025", "FRA-1919-2025", "DEU-1990-2025")
  items <- c(2511L, 2513L, 2731L)
  labels <- tibble::tibble(
    index = seq_len(9L),
    polity_code = rep(pols, each = 3L),
    item_cbs_code = rep(items, times = 3L)
  )

  z_mat <- matrix(0, nrow = 9L, ncol = 9L)
  # Wheat -> seed self-use (ESP, FRA), flour processing, beef feed
  z_mat[1L, c(1L, 2L, 3L, 5L)] <- c(10, 35, 18, 12)
  z_mat[4L, c(2L, 4L, 5L, 6L)] <- c(10, 8, 30, 15)
  z_mat[7L, c(8L, 9L)] <- c(28, 14)
  # Flour -> beef feed + cross-border re-processing cycle (2 <-> 5 <-> 8)
  z_mat[2L, c(3L, 6L, 8L)] <- c(12, 6, 8)
  z_mat[5L, c(2L, 6L, 9L)] <- c(5, 10, 7)
  z_mat[8L, c(3L, 5L, 9L)] <- c(4, 6, 11)

  # 6 final-demand columns (food + other_uses per polity)
  esp_food <- c(60, 45, 55, 12, 8, 6, 5, 4, 9)
  y_mat <- cbind(
    esp_food,
    0.25 * esp_food,
    c(15, 10, 8, 55, 40, 50, 9, 7, 12),
    c(4, 3, 2, 18, 9, 11, 2, 5, 3),
    c(10, 6, 9, 8, 11, 7, 50, 42, 60),
    c(3, 2, 4, 5, 3, 6, 12, 15, 14)
  )
  fd_labels <- tibble::tibble(
    polity_code = rep(pols, each = 2L),
    fd_col = rep(c("food", "other_uses"), times = 3L)
  )

  x_vec <- rowSums(z_mat) + rowSums(y_mat)
  # Active extensions span C (1, 4), P (7), and S (3, 6, 9)
  extensions <- c(180, 0, 45, 140, 0, 55, 110, 0, 65)

  io <- tibble::tibble(
    year = 2015L,
    Z = list(z_mat),
    X = list(x_vec),
    Y = list(y_mat),
    labels = list(labels),
    fd_labels = list(fd_labels)
  )

  ext_tbl <- tibble::tibble(
    year = 2015L,
    polity_code = labels$polity_code,
    item_cbs_code = labels$item_cbs_code,
    impact_u = extensions
  ) |>
    dplyr::filter(.data$impact_u > 0)

  list(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels,
    io = io,
    ext_tbl = ext_tbl
  )
}

# Strictly autarkic 3-polity x 2-commodity block-diagonal MRIO (zero trade).
.mrio_autarky_sys <- function() {
  pols <- c("ESP-1800-2025", "FRA-1919-2025", "DEU-1990-2025")
  labels <- tibble::tibble(
    index = seq_len(6L),
    polity_code = rep(pols, each = 2L),
    item_cbs_code = rep(c(2511L, 2513L), times = 3L)
  )
  z_mat <- matrix(0, nrow = 6L, ncol = 6L)
  z_mat[1L, c(1L, 2L)] <- c(8, 30)
  z_mat[3L, c(3L, 4L)] <- c(10, 35)
  z_mat[5L, c(5L, 6L)] <- c(6, 25)

  y_mat <- matrix(0, nrow = 6L, ncol = 3L)
  y_mat[1:2, 1L] <- c(62, 50)
  y_mat[3:4, 2L] <- c(75, 65)
  y_mat[5:6, 3L] <- c(49, 45)
  fd_labels <- tibble::tibble(polity_code = pols, fd_col = rep("food", 3L))

  x_vec <- rowSums(z_mat) + rowSums(y_mat)
  extensions <- c(200, 30, 150, 20, 120, 40)

  list(
    z_mat = z_mat,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    fd_labels = fd_labels
  )
}

# 3-polity pure-trade network (no processing) with cyclic trade, represented
# identically as a trade-balance system and an MRIO `(Z, x, Y)` system.
.mrio_pure_trade_sys <- function(prod_vals = c(120, 0, 80)) {
  pols <- c("ESP-1800-2025", "FRA-1919-2025", "DEU-1990-2025")
  ext_vals <- c(240, if (prod_vals[2L] > 0) 30 else 0, 120)

  # Trade matrix T[from, to]: ESP->FRA 50, FRA->DEU 35, DEU->ESP 15, FRA->ESP 5
  t_mat <- matrix(0, nrow = 3L, ncol = 3L, dimnames = list(pols, pols))
  t_mat[1L, 2L] <- 50
  t_mat[2L, 3L] <- 35
  t_mat[3L, 1L] <- 15
  t_mat[2L, 1L] <- 5

  throughput <- prod_vals + colSums(t_mat)
  consumption <- throughput - rowSums(t_mat)

  production <- tibble::tibble(
    polity_code = pols,
    item_cbs_code = rep(2511L, 3L),
    value = prod_vals
  )
  trade <- tibble::tribble(
    ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    "ESP-1800-2025", "FRA-1919-2025",      2511L,          50,
    "FRA-1919-2025", "DEU-1990-2025",      2511L,          35,
    "DEU-1990-2025", "ESP-1800-2025",      2511L,          15,
    "FRA-1919-2025", "ESP-1800-2025",      2511L,          5
  )
  extension <- tibble::tibble(
    polity_code = pols,
    item_cbs_code = rep(2511L, 3L),
    value = ext_vals
  )

  labels <- tibble::tibble(
    index = seq_len(3L),
    polity_code = pols,
    item_cbs_code = rep(2511L, 3L)
  )
  fd_labels <- tibble::tibble(polity_code = pols, fd_col = rep("food", 3L))
  y_mat <- diag(consumption)

  list(
    production = production,
    trade = trade,
    extension = extension,
    t_mat = t_mat,
    x_vec = throughput,
    y_mat = y_mat,
    extensions = ext_vals,
    labels = labels,
    fd_labels = fd_labels
  )
}

# Section 1: Leontief algebra (R/leontief.R) ----------------------------------

testthat::test_that("Leontief inverse satisfies left/right identities", {
  z_dense <- matrix(
    c(
      8,
      15,
      5,
      2,
      10,
      6,
      12,
      4,
      3,
      8,
      4,
      18,
      2,
      4,
      9,
      5
    ),
    nrow = 4L,
    byrow = TRUE
  )
  x_vec <- c(100, 120, 90, 110)
  a_mat <- z_dense %*% diag(1 / x_vec)
  i_minus_a <- diag(4L) - a_mat

  l_dense <- suppressMessages(whep::compute_leontief_inverse(z_dense, x_vec))

  testthat::expect_true(is.matrix(l_dense))
  testthat::expect_identical(dim(l_dense), c(4L, 4L))
  testthat::expect_equal(
    i_minus_a %*% l_dense,
    diag(4L),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    l_dense %*% i_minus_a,
    diag(4L),
    tolerance = 1e-12
  )

  z_csc <- Matrix::Matrix(z_dense, sparse = TRUE)
  l_csc <- suppressMessages(whep::compute_leontief_inverse(z_csc, x_vec))
  testthat::expect_equal(l_csc, l_dense, tolerance = 1e-12)

  # Tsparse input with duplicate triplet entries coalesces identically to dense
  nz <- which(z_dense != 0, arr.ind = TRUE)
  z_tsc <- Matrix::sparseMatrix(
    i = c(nz[, 1L], nz[1L, 1L]),
    j = c(nz[, 2L], nz[1L, 2L]),
    x = c(
      z_dense[nz] - c(2, rep(0, nrow(nz) - 1L)),
      2
    ),
    dims = c(4L, 4L),
    repr = "T"
  )
  l_tsc <- suppressMessages(whep::compute_leontief_inverse(z_tsc, x_vec))
  testthat::expect_equal(l_tsc, l_dense, tolerance = 1e-12)
})

testthat::test_that("zero-intermediate matrix A = 0 gives exact L = I", {
  x_vec <- c(50, 125, 300, 17.5)
  z_zero_dense <- matrix(0, nrow = 4L, ncol = 4L)
  z_zero_sparse <- Matrix::Matrix(0, nrow = 4L, ncol = 4L, sparse = TRUE)

  l_dense <- suppressMessages(
    whep::compute_leontief_inverse(z_zero_dense, x_vec)
  )
  l_sparse <- suppressMessages(
    whep::compute_leontief_inverse(z_zero_sparse, x_vec)
  )

  testthat::expect_equal(l_dense, diag(4L), tolerance = 1e-15)
  testthat::expect_equal(l_sparse, diag(4L), tolerance = 1e-15)
  testthat::expect_equal(
    as.numeric(l_dense %*% x_vec),
    x_vec,
    tolerance = 1e-15
  )
})

testthat::test_that("Neumann series converges and obeys Hawkins-Simon bounds", {
  a_mat <- matrix(
    c(
      0.08,
      0.12,
      0.05,
      0.02,
      0.06,
      0.04,
      0.14,
      0.07,
      0.03,
      0.09,
      0.05,
      0.11,
      0.04,
      0.05,
      0.06,
      0.03
    ),
    nrow = 4L,
    byrow = TRUE
  )
  rho <- max(Mod(eigen(a_mat, only.values = TRUE)$values))
  testthat::expect_lt(rho, 0.5)

  x_vec <- c(200, 180, 160, 220)
  z_mat <- a_mat %*% diag(x_vec)
  l_inv <- suppressMessages(whep::compute_leontief_inverse(z_mat, x_vec))

  # Neumann partial sums S_K = sum_{k=0}^K A^k grow monotonically to L
  s_prev <- diag(4L)
  a_pow <- diag(4L)
  for (k in seq_len(60L)) {
    a_pow <- a_pow %*% a_mat
    s_curr <- s_prev + a_pow
    testthat::expect_true(all(s_curr >= s_prev - 1e-15))
    if (k == 5L) {
      i_minus_a <- diag(4L) - a_mat
      testthat::expect_equal(
        i_minus_a %*% s_curr,
        diag(4L) - a_pow %*% a_mat,
        tolerance = 1e-12
      )
    }
    s_prev <- s_curr
  }

  testthat::expect_equal(l_inv, s_prev, tolerance = 1e-12)
  # Hawkins-Simon non-negativity and structural lower bounds
  testthat::expect_true(all(l_inv >= 0))
  testthat::expect_true(all(diag(l_inv) >= 1))
  testthat::expect_true(all(l_inv >= diag(4L) + a_mat - 1e-14))

  # Monotonicity: 0 <= A_1 <= A_2 (rho < 1) implies L(A_1) <= L(A_2)
  a_hi <- a_mat + matrix(0.02, nrow = 4L, ncol = 4L)
  l_hi <- suppressMessages(
    whep::compute_leontief_inverse(a_hi %*% diag(x_vec), x_vec)
  )
  testthat::expect_true(all(l_hi >= l_inv - 1e-14))
  testthat::expect_true(any(l_hi > l_inv + 1e-6))
})

testthat::test_that("Leontief obeys block, permutation, and scaling rules", {
  z1 <- matrix(c(5, 12, 8, 4), nrow = 2L, byrow = TRUE)
  x1 <- c(80, 100)
  z2 <- matrix(c(6, 10, 4, 7), nrow = 2L, byrow = TRUE)
  x2 <- c(90, 110)

  z_blk <- Matrix::bdiag(z1, z2)
  x_blk <- c(x1, x2)
  l_blk <- suppressMessages(whep::compute_leontief_inverse(z_blk, x_blk))
  l1 <- suppressMessages(whep::compute_leontief_inverse(z1, x1))
  l2 <- suppressMessages(whep::compute_leontief_inverse(z2, x2))

  testthat::expect_equal(l_blk[1:2, 1:2], l1, tolerance = 1e-12)
  testthat::expect_equal(l_blk[3:4, 3:4], l2, tolerance = 1e-12)
  testthat::expect_equal(max(abs(l_blk[1:2, 3:4])), 0, tolerance = 1e-15)
  testthat::expect_equal(max(abs(l_blk[3:4, 1:2])), 0, tolerance = 1e-15)

  # Permutation similarity: L(P Z P^T, P x) == P L(Z, x) P^T
  z_full <- matrix(
    c(4, 10, 6, 3, 7, 5, 9, 2, 3, 6, 4, 8, 5, 2, 7, 3),
    nrow = 4L,
    byrow = TRUE
  )
  x_full <- c(100, 120, 110, 95)
  l_full <- suppressMessages(whep::compute_leontief_inverse(z_full, x_full))

  perm <- c(3L, 1L, 4L, 2L)
  l_perm <- suppressMessages(
    whep::compute_leontief_inverse(z_full[perm, perm], x_full[perm])
  )
  testthat::expect_equal(l_perm, l_full[perm, perm], tolerance = 1e-12)

  # Diagonal unit-scaling similarity: Z' = D Z, x' = D x => L' = D L D^{-1}
  d_scale <- c(1.0, 1.25, 0.85, 1.15)
  z_sc <- diag(d_scale) %*% z_full
  x_sc <- d_scale * x_full
  l_sc <- suppressMessages(whep::compute_leontief_inverse(z_sc, x_sc))
  l_expected <- diag(d_scale) %*% l_full %*% diag(1 / d_scale)
  testthat::expect_equal(l_sc, l_expected, tolerance = 1e-12)

  # Output recovery identity: L %*% (x - Z %*% 1) == x
  y_rec <- x_full - rowSums(z_full)
  testthat::expect_equal(
    as.numeric(l_full %*% y_rec),
    x_full,
    tolerance = 1e-11
  )
})

testthat::test_that("Leontief handles zero-output, capping, and rho >= 1", {
  # Zero-output sector (sector 2 has x = 0): col 2 of A is 0, col 2 of L is e_2
  z_zero_out <- matrix(
    c(10, 9, 5, 0, 0, 0, 6, 4, 8),
    nrow = 3L,
    byrow = TRUE
  )
  x_zero_out <- c(100, 0, 120)
  l_z0 <- suppressMessages(
    whep::compute_leontief_inverse(z_zero_out, x_zero_out)
  )
  testthat::expect_equal(l_z0[, 2L], c(0, 1, 0), tolerance = 1e-15)
  a_z0 <- as.matrix(whep:::.technical_coefficients(z_zero_out, x_zero_out))
  testthat::expect_equal(a_z0[, 2L], c(0, 0, 0), tolerance = 1e-15)
  testthat::expect_equal(
    (diag(3L) - a_z0) %*% l_z0,
    diag(3L),
    tolerance = 1e-12
  )

  # Residue-output sector (0 < x_2 <= output_tol) with positive inputs
  z_res <- matrix(c(0, 5, 0, 0), nrow = 2L, byrow = TRUE)
  x_res <- c(100, 1e-10)
  testthat::expect_warning(
    min_tr <- whep:::.footprint_a_min_output(z_res, x_res, 1e-8, "traceable"),
    class = "whep_residue_output_inputs"
  )
  a_tr <- as.matrix(
    whep:::.technical_coefficients(z_res, x_res, min_output = min_tr)
  )
  testthat::expect_equal(a_tr[, 2L], c(0, 0), tolerance = 1e-15)

  testthat::expect_warning(
    min_nz <- whep:::.footprint_a_min_output(z_res, x_res, 1e-8, "nonzero"),
    class = "whep_residue_output_inputs"
  )
  testthat::expect_warning(
    a_nz <- as.matrix(
      whep:::.technical_coefficients(
        z_res,
        x_res,
        max_column_sum = 0.9,
        min_output = min_nz
      )
    ),
    "Capping"
  )
  testthat::expect_equal(sum(a_nz[, 2L]), 0.9, tolerance = 1e-12)

  # Negative entries in Z are zeroed in A; over-cap column preserves ratios
  z_neg_cap <- matrix(c(-5, 60, 10, 90), nrow = 2L, byrow = TRUE)
  x_neg_cap <- c(100, 100)
  testthat::expect_warning(
    a_cap <- suppressMessages(
      as.matrix(
        whep:::.technical_coefficients(
          z_neg_cap,
          x_neg_cap,
          max_column_sum = 0.8
        )
      )
    ),
    "Capping"
  )
  testthat::expect_true(all(a_cap >= 0))
  testthat::expect_equal(a_cap[1L, 1L], 0, tolerance = 1e-15)
  testthat::expect_equal(sum(a_cap[, 2L]), 0.8, tolerance = 1e-12)
  testthat::expect_equal(
    a_cap[1L, 2L] / a_cap[2L, 2L],
    60 / 90,
    tolerance = 1e-12
  )

  # Near-singular system (rho = 1 - 1e-6): identity holds with high precision
  eps_ns <- 1e-6
  a_ns <- matrix(c(0.5 - eps_ns, 0.5, 0.5, 0.5 - eps_ns), nrow = 2L)
  l_ns <- suppressMessages(
    whep::compute_leontief_inverse(
      a_ns * 100,
      c(100, 100),
      value_added_floor = 0,
      max_column_sum = 1
    )
  )
  testthat::expect_true(all(l_ns >= 0))
  testthat::expect_equal(
    (diag(2L) - a_ns) %*% l_ns,
    diag(2L),
    tolerance = 1e-9
  )

  # Singular I - A: column-stochastic (rho = 1) with max_column_sum = 1
  z_sing1 <- matrix(c(50, 50, 50, 50), nrow = 2L)
  testthat::expect_error(
    suppressMessages(
      whep::compute_leontief_inverse(
        z_sing1,
        c(100, 100),
        value_added_floor = 0,
        max_column_sum = 1
      )
    ),
    class = "whep_leontief_singular"
  )

  # Singular I - A: permutation cycle A = [[0,1],[1,0]] (rho = 1)
  z_sing2 <- matrix(c(0, 100, 100, 0), nrow = 2L)
  testthat::expect_error(
    suppressMessages(
      whep::compute_leontief_inverse(
        z_sing2,
        c(100, 100),
        value_added_floor = 0,
        max_column_sum = 2
      )
    ),
    class = "whep_leontief_singular"
  )

  # Super-critical rho(A) = 1.5 > 1: raw inverse has negatives, L clips >= 0
  z_super <- matrix(c(0, 150, 150, 0), nrow = 2L)
  raw_inv <- solve(diag(2L) - z_super / 100)
  testthat::expect_true(any(raw_inv < 0))
  l_super <- suppressMessages(
    whep::compute_leontief_inverse(
      z_super,
      c(100, 100),
      value_added_floor = 0,
      max_column_sum = 2
    )
  )
  testthat::expect_true(all(l_super >= 0))
  testthat::expect_equal(l_super, pmax(raw_inv, 0), tolerance = 1e-12)

  # Size guard aborts when n > max_n
  testthat::expect_error(
    whep::compute_leontief_inverse(diag(3L), c(10, 10, 10), max_n = 2L),
    "System too large"
  )
})

# Section 2: Global footprint conservation, autarky, linearity & balance ------

testthat::test_that("MRIO footprint conserves extensions across solver paths", {
  sys <- .mrio_balanced_sys()
  l_inv <- suppressMessages(
    whep::compute_leontief_inverse(sys$z_mat, sys$x_vec)
  )

  # Dense l_inv path (6 FD cols, exercises folding on ESP + unfolded FRA/DEU)
  fp_dense <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      fd_labels = sys$fd_labels
    )
  )

  # Sparse z_mat path (n_dual = 3 in C/P <= ncol(v_u) -> dual solve branch)
  fp_dual <- suppressMessages(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      fd_labels = sys$fd_labels
    )
  )

  testthat::expect_true(all(fp_dense$value > 0))
  testthat::expect_true(all(is.finite(fp_dense$value)))
  testthat::expect_true(all(fp_dual$value > 0))
  testthat::expect_true(
    all(fp_dense$method_a_denominator == "precomputed_l_inv")
  )
  testthat::expect_true(all(fp_dual$method_a_denominator == "traceable"))

  # Global conservation: sum(consumption_footprint) == sum(production_extension)
  ext_total <- sum(sys$extensions)
  testthat::expect_equal(sum(fp_dense$value), ext_total, tolerance = 1e-11)
  testthat::expect_equal(sum(fp_dual$value), ext_total, tolerance = 1e-7)

  # Per-origin conservation across all 6 active origins (spanning C, P, S)
  orig_dense <- fp_dense |>
    dplyr::summarise(
      embodied = sum(.data$value),
      .by = c("origin_polity_code", "origin_item")
    )
  expected_orig <- sys$labels |>
    dplyr::mutate(direct = sys$extensions) |>
    dplyr::filter(.data$direct > 0) |>
    dplyr::rename(
      origin_polity_code = "polity_code",
      origin_item = "item_cbs_code"
    ) |>
    dplyr::left_join(
      orig_dense,
      by = c("origin_polity_code", "origin_item")
    )
  testthat::expect_equal(
    expected_orig$embodied,
    expected_orig$direct,
    tolerance = 1e-11
  )

  # Exact cell-by-cell parity between dense l_inv and sparse z_mat dual solve
  key_cols <- c(
    "origin_polity_code",
    "origin_item",
    "target_polity_code",
    "target_item",
    "target_fd"
  )
  cmp <- dplyr::full_join(
    dplyr::select(fp_dense, dplyr::all_of(c(key_cols, "value"))),
    dplyr::select(fp_dual, dplyr::all_of(c(key_cols, "value"))),
    by = key_cols,
    suffix = c("_dense", "_sparse")
  )
  testthat::expect_false(anyNA(cmp$value_dense))
  testthat::expect_false(anyNA(cmp$value_sparse))
  testthat::expect_equal(cmp$value_sparse, cmp$value_dense, tolerance = 1e-7)

  # Primal solve branch: collapse Y to 1 column (ncol(v_u) = 1 < n_dual = 3)
  y_1col <- matrix(rowSums(sys$y_mat), ncol = 1L)
  fp_primal <- suppressMessages(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = y_1col,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat
    )
  )
  fp_1col_dense <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = y_1col,
      extensions = sys$extensions,
      labels = sys$labels
    )
  )
  testthat::expect_equal(sum(fp_primal$value), ext_total, tolerance = 1e-7)
  testthat::expect_identical(nrow(fp_primal), nrow(fp_1col_dense))
  cmp_primal <- dplyr::full_join(
    dplyr::select(fp_1col_dense, "origin_polity_code", "origin_item", "value"),
    dplyr::select(fp_primal, "origin_polity_code", "origin_item", "value"),
    by = c("origin_polity_code", "origin_item"),
    suffix = c("_dense", "_primal")
  )
  testthat::expect_equal(
    cmp_primal$value_primal,
    cmp_primal$value_dense,
    tolerance = 1e-7
  )

  # build_footprint() matches compute_footprint() and conserves under FABIO fold
  fp_built <- suppressMessages(
    whep::build_footprint(sys$ext_tbl, io = sys$io)
  )
  testthat::expect_equal(sum(fp_built$value), ext_total, tolerance = 1e-7)
  testthat::expect_identical(nrow(fp_built), nrow(fp_dual))
  testthat::expect_equal(fp_built$value, fp_dual$value, tolerance = 1e-12)

  # Boundary-2 FABIO projection conserves totals across folded Sudan & RoW
  pols_fold <- c(
    "SDN-2011-2025",
    "SSD-2011-2025",
    "SYR-1967-2025",
    "MKD-1991-2025",
    "ESP-1800-2025"
  )
  n_f <- length(pols_fold)
  z_f <- matrix(0, nrow = n_f, ncol = n_f)
  z_f[1L, 2L] <- 10
  z_f[3L, 4L] <- 8
  z_f[1L, 5L] <- 12
  y_f <- diag(c(60, 50, 70, 40, 80))
  x_f <- rowSums(z_f) + rowSums(y_f)
  labs_f <- tibble::tibble(
    index = seq_len(n_f),
    polity_code = pols_fold,
    item_cbs_code = rep(2511L, n_f)
  )
  fd_f <- tibble::tibble(polity_code = pols_fold, fd_col = rep("food", n_f))
  io_f <- tibble::tibble(
    year = 2015L,
    Z = list(z_f),
    X = list(x_f),
    Y = list(y_f),
    labels = list(labs_f),
    fd_labels = list(fd_f)
  )
  ext_f <- tibble::tibble(
    year = 2015L,
    polity_code = pols_fold,
    item_cbs_code = rep(2511L, n_f),
    impact_u = c(100, 60, 80, 50, 120)
  )

  fp_native <- suppressMessages(
    whep::build_footprint(ext_f, io = io_f, project_fabio = FALSE)
  )
  fp_fabio <- suppressMessages(
    whep::build_footprint(ext_f, io = io_f, project_fabio = TRUE)
  )
  testthat::expect_equal(
    sum(fp_fabio$value),
    sum(fp_native$value),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    sum(fp_fabio$value),
    sum(ext_f$impact_u),
    tolerance = 1e-7
  )
  testthat::expect_true(
    all(c(206L, 999L, 203L) %in% fp_fabio$origin_polity_area_code)
  )
})

testthat::test_that("zero-trade autarky produces exact diagonal reduction", {
  aut <- .mrio_autarky_sys()
  l_aut <- suppressMessages(
    whep::compute_leontief_inverse(aut$z_mat, aut$x_vec)
  )
  fp_aut <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_aut,
      x_vec = aut$x_vec,
      y_mat = aut$y_mat,
      extensions = aut$extensions,
      labels = aut$labels,
      fd_labels = aut$fd_labels
    )
  )

  # Zero cross-border leakage
  testthat::expect_true(
    all(fp_aut$origin_polity_code == fp_aut$target_polity_code)
  )

  # Per-polity consumption footprint == domestic production extension
  by_pol <- fp_aut |>
    dplyr::summarise(
      fp = sum(.data$value),
      .by = "target_polity_code"
    )
  exp_pol <- aut$labels |>
    dplyr::mutate(ext = aut$extensions) |>
    dplyr::summarise(
      ext = sum(.data$ext),
      .by = "polity_code"
    ) |>
    dplyr::left_join(by_pol, by = c("polity_code" = "target_polity_code"))
  testthat::expect_equal(exp_pol$fp, exp_pol$ext, tolerance = 1e-12)

  # Pure diagonal single-commodity system: footprint_i == extension_i exactly
  pols <- c("ESP-1800-2025", "FRA-1919-2025", "DEU-1990-2025")
  x_diag <- c(100, 200, 150)
  ext_diag <- c(73.5, 142.25, 88.0)
  labs_diag <- tibble::tibble(
    polity_code = pols,
    item_cbs_code = rep(2511L, 3L)
  )
  fd_diag <- tibble::tibble(polity_code = pols, fd_col = rep("food", 3L))
  fp_diag <- suppressMessages(
    whep::compute_footprint(
      x_vec = x_diag,
      y_mat = diag(x_diag),
      extensions = ext_diag,
      labels = labs_diag,
      z_mat = matrix(0, nrow = 3L, ncol = 3L),
      fd_labels = fd_diag
    )
  )
  fp_diag_ord <- fp_diag[match(pols, fp_diag$target_polity_code), ]
  testthat::expect_equal(fp_diag_ord$value, ext_diag, tolerance = 1e-7)

  # Trade balance autarky (zero trade & self-trade diagonal only)
  prod_aut <- tibble::tibble(
    polity_code = pols,
    item_cbs_code = rep(2511L, 3L),
    value = x_diag
  )
  ext_aut <- tibble::tibble(
    polity_code = pols,
    item_cbs_code = rep(2511L, 3L),
    value = ext_diag
  )
  empty_trade <- tibble::tibble(
    polity_code = character(),
    partner_polity_code = character(),
    item_cbs_code = integer(),
    value = numeric()
  )
  self_trade <- tibble::tibble(
    polity_code = pols,
    partner_polity_code = pols,
    item_cbs_code = rep(2511L, 3L),
    value = c(25, 40, 15)
  )

  bal_zero <- whep::compute_footprint_balance(prod_aut, empty_trade, ext_aut)
  bal_self <- whep::compute_footprint_balance(prod_aut, self_trade, ext_aut)
  testthat::expect_equal(
    bal_zero$value[match(pols, bal_zero$polity_code)],
    ext_diag,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    bal_self$value[match(pols, bal_self$polity_code)],
    ext_diag,
    tolerance = 1e-12
  )
})

testthat::test_that("footprint obeys linearity, superposition, and scaling", {
  sys <- .mrio_balanced_sys()
  l_inv <- suppressMessages(
    whep::compute_leontief_inverse(sys$z_mat, sys$x_vec)
  )
  key_cols <- c(
    "origin_polity_code",
    "origin_item",
    "target_polity_code",
    "target_item",
    "target_fd"
  )

  fp_base <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      fd_labels = sys$fd_labels,
      conserve_extensions = FALSE
    )
  )

  # 1. Exact scaling linearity in extensions: k * e -> k * fp
  k_ext <- 3.7
  fp_k_ext <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = k_ext * sys$extensions,
      labels = sys$labels,
      fd_labels = sys$fd_labels,
      conserve_extensions = FALSE
    )
  )
  testthat::expect_equal(
    fp_k_ext$value,
    k_ext * fp_base$value,
    tolerance = 1e-11
  )

  # 2. Extension superposition: fp(e1 + e2) == fp(e1) + fp(e2)
  e1 <- c(180, 0, 0, 140, 0, 0, 110, 0, 0)
  e2 <- c(0, 0, 45, 0, 0, 55, 0, 0, 65)
  fp_e1 <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = e1,
      labels = sys$labels,
      fd_labels = sys$fd_labels,
      conserve_extensions = FALSE
    )
  )
  fp_e2 <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = e2,
      labels = sys$labels,
      fd_labels = sys$fd_labels,
      conserve_extensions = FALSE
    )
  )
  fp_sum <- dplyr::bind_rows(fp_e1, fp_e2) |>
    dplyr::summarise(value = sum(.data$value), .by = dplyr::all_of(key_cols))
  cmp_sup <- dplyr::full_join(
    dplyr::select(fp_base, dplyr::all_of(c(key_cols, "value"))),
    fp_sum,
    by = key_cols,
    suffix = c("_both", "_parts")
  )
  testthat::expect_equal(
    cmp_sup$value_parts,
    cmp_sup$value_both,
    tolerance = 1e-11
  )

  # 3. Exact scaling linearity in final demand (unclamped) and clamping check
  k_dn <- 0.4
  k_up <- 2.5
  fp_y_dn <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = k_dn * sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      fd_labels = sys$fd_labels,
      conserve_extensions = FALSE
    )
  )
  fp_y_up <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = k_up * sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      fd_labels = sys$fd_labels,
      conserve_extensions = FALSE
    )
  )
  testthat::expect_equal(
    fp_y_dn$value,
    k_dn * fp_base$value,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    fp_y_up$value,
    k_up * fp_base$value,
    tolerance = 1e-11
  )

  # With conserve_extensions = TRUE: k < 1 scales linearly; k > 1 caps at ext
  fp_y_dn_c <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = k_dn * sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      fd_labels = sys$fd_labels,
      conserve_extensions = TRUE
    )
  )
  fp_y_up_c <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_inv,
      x_vec = sys$x_vec,
      y_mat = k_up * sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      fd_labels = sys$fd_labels,
      conserve_extensions = TRUE
    )
  )
  testthat::expect_equal(
    fp_y_dn_c$value,
    k_dn * fp_base$value,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    sum(fp_y_up_c$value),
    sum(sys$extensions),
    tolerance = 1e-11
  )

  # 4. Physical unit invariance: scaling (Z, x, Y) by k leaves fp unchanged
  k_unit <- 1000
  fp_unit <- suppressMessages(
    whep::compute_footprint(
      x_vec = k_unit * sys$x_vec,
      y_mat = k_unit * sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = k_unit * sys$z_mat,
      fd_labels = sys$fd_labels
    )
  )
  fp_base_sp <- suppressMessages(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      fd_labels = sys$fd_labels
    )
  )
  testthat::expect_equal(fp_unit$value, fp_base_sp$value, tolerance = 1e-9)
})

testthat::test_that("trade balance conserves, scales, and matches Leontief", {
  # Zero-production transit hub (FRA prod = 0, colSum(A) = 1, rho(A) < 1)
  pt_hub <- .mrio_pure_trade_sys(prod_vals = c(120, 0, 80))

  bal_hub <- whep::compute_footprint_balance(
    pt_hub$production,
    pt_hub$trade,
    pt_hub$extension
  )
  testthat::expect_true(all(bal_hub$value > 0))
  testthat::expect_true(all(bal_hub$method == "land_balance"))
  testthat::expect_equal(
    sum(bal_hub$value),
    sum(pt_hub$extension$value),
    tolerance = 1e-12
  )

  # Scaling linearity in extension and invariance to physical trade/prod units
  bal_k_ext <- whep::compute_footprint_balance(
    pt_hub$production,
    pt_hub$trade,
    dplyr::mutate(pt_hub$extension, value = .data$value * 4.5)
  )
  testthat::expect_equal(
    bal_k_ext$value,
    4.5 * bal_hub$value,
    tolerance = 1e-12
  )

  bal_k_qty <- whep::compute_footprint_balance(
    dplyr::mutate(pt_hub$production, value = .data$value * 100),
    dplyr::mutate(pt_hub$trade, value = .data$value * 100),
    pt_hub$extension
  )
  testthat::expect_equal(bal_k_qty$value, bal_hub$value, tolerance = 1e-12)

  # Exact Leontief equivalence on zero-production transit hub (uncapped A)
  l_hub <- suppressMessages(
    whep::compute_leontief_inverse(
      pt_hub$t_mat,
      pt_hub$x_vec,
      value_added_floor = 0,
      max_column_sum = 1
    )
  )
  fp_hub <- suppressMessages(
    whep::compute_footprint(
      l_inv = l_hub,
      x_vec = pt_hub$x_vec,
      y_mat = pt_hub$y_mat,
      extensions = pt_hub$extensions,
      labels = pt_hub$labels,
      fd_labels = pt_hub$fd_labels
    )
  ) |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("target_polity_code", "target_item")
    ) |>
    dplyr::rename(
      polity_code = "target_polity_code",
      item_cbs_code = "target_item"
    )
  cmp_hub <- whep::compare_footprint_methods(fp_hub, bal_hub)
  testthat::expect_identical(nrow(cmp_hub), 3L)
  testthat::expect_lt(max(cmp_hub$abs_diff), 1e-11)
  testthat::expect_lt(max(cmp_hub$rel_diff), 1e-13)

  # All-positive production cyclic trade: sparse default Leontief == balance
  pt_pos <- .mrio_pure_trade_sys(prod_vals = c(120, 25, 80))
  bal_pos <- whep::compute_footprint_balance(
    pt_pos$production,
    pt_pos$trade,
    pt_pos$extension
  )
  fp_pos <- suppressMessages(
    whep::compute_footprint(
      x_vec = pt_pos$x_vec,
      y_mat = pt_pos$y_mat,
      extensions = pt_pos$extensions,
      labels = pt_pos$labels,
      z_mat = pt_pos$t_mat,
      fd_labels = pt_pos$fd_labels
    )
  ) |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("target_polity_code", "target_item")
    ) |>
    dplyr::rename(
      polity_code = "target_polity_code",
      item_cbs_code = "target_item"
    )
  cmp_pos <- whep::compare_footprint_methods(fp_pos, bal_pos)
  testthat::expect_lt(max(cmp_pos$abs_diff), 1e-6)
  testthat::expect_lt(max(cmp_pos$rel_diff), 1e-8)

  # melt_bilateral_trade drops diagonal self-trade and conserves off-diagonal
  t_with_diag <- pt_hub$t_mat
  diag(t_with_diag) <- c(10, 20, 30)
  bt_tbl <- tibble::tibble(
    year = 2015L,
    item_cbs_code = 2511L,
    bilateral_trade = list(t_with_diag)
  )
  melted <- whep::melt_bilateral_trade(bt_tbl)
  testthat::expect_false(any(melted$polity_code == melted$partner_polity_code))
  testthat::expect_equal(
    sum(melted$value),
    sum(pt_hub$t_mat),
    tolerance = 1e-15
  )
})

testthat::test_that("conservation checkers pass balanced and fail perturbed", {
  sys <- .mrio_balanced_sys()
  fp <- suppressMessages(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      fd_labels = sys$fd_labels
    )
  )

  # Balanced system: all origins ok, global discrepancy ~ 0, assertion passes
  rep_ok <- whep::check_footprint_conservation(
    fp,
    sys$extensions,
    sys$labels,
    sys$x_vec
  )
  sum_ok <- whep::summarise_conservation(rep_ok)
  testthat::expect_true(all(rep_ok$status == "ok"))
  testthat::expect_identical(sum_ok$n_flagged, 0L)
  testthat::expect_identical(sum_ok$n_dropped, 0L)
  testthat::expect_identical(sum_ok$n_under_traced, 0L)
  testthat::expect_identical(sum_ok$n_over_traced, 0L)
  testthat::expect_lt(abs(sum_ok$global_rel_discrepancy), 1e-8)

  res_assert <- suppressMessages(
    whep::assert_footprint_invariants(fp, sys$extensions, sys$labels, sys$x_vec)
  )
  testthat::expect_equal(res_assert, sum_ok)

  # report_conservation = TRUE emits conservation message without changing vals
  msgs <- testthat::capture_messages({
    fp_rep <- whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      fd_labels = sys$fd_labels,
      report_conservation = TRUE
    )
  })
  testthat::expect_true(any(grepl("Conservation:", msgs, fixed = TRUE)))
  testthat::expect_equal(fp_rep$value, fp$value, tolerance = 1e-15)

  # Over-traced perturbation (+20% on ESP wheat flows): flagged & aborts
  fp_over <- dplyr::mutate(
    fp,
    value = dplyr::if_else(
      .data$origin_polity_code == "ESP-1800-2025" &
        .data$origin_item == 2511L,
      .data$value * 1.2,
      .data$value
    )
  )
  rep_over <- whep::check_footprint_conservation(
    fp_over,
    sys$extensions,
    sys$labels,
    sys$x_vec
  )
  sum_over <- whep::summarise_conservation(rep_over)
  testthat::expect_identical(sum_over$n_over_traced, 1L)
  testthat::expect_gt(sum_over$global_rel_discrepancy, 0)
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_over,
      sys$extensions,
      sys$labels,
      sys$x_vec
    ),
    "over-traces"
  )

  # Phantom pressure on a zero-extension origin (ESP flour 2513L) -> over_traced
  phantom_row <- fp[1L, ]
  phantom_row$origin_polity_code <- "ESP-1800-2025"
  phantom_row$origin_item <- 2513L
  phantom_row$value <- 12
  fp_phantom <- dplyr::bind_rows(fp, phantom_row)
  rep_ph <- whep::check_footprint_conservation(
    fp_phantom,
    sys$extensions,
    sys$labels,
    sys$x_vec
  )
  testthat::expect_identical(
    rep_ph$status[
      rep_ph$origin_polity_code == "ESP-1800-2025" &
        rep_ph$origin_item == 2513L
    ],
    "over_traced"
  )
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_phantom,
      sys$extensions,
      sys$labels,
      sys$x_vec
    ),
    "over-traces"
  )

  # Under-traced perturbation (-30% on ESP wheat): flagged, aborts at 5% tol
  fp_under <- dplyr::mutate(
    fp,
    value = dplyr::if_else(
      .data$origin_polity_code == "ESP-1800-2025" &
        .data$origin_item == 2511L,
      .data$value * 0.7,
      .data$value
    )
  )
  rep_under <- whep::check_footprint_conservation(
    fp_under,
    sys$extensions,
    sys$labels,
    sys$x_vec
  )
  sum_under <- whep::summarise_conservation(rep_under)
  testthat::expect_identical(sum_under$n_under_traced, 1L)
  testthat::expect_lt(sum_under$global_rel_discrepancy, -0.05)
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_under,
      sys$extensions,
      sys$labels,
      sys$x_vec,
      max_rel_loss = 0.05
    ),
    "loses"
  )
  # Passes when max_rel_loss explicitly accommodates the loss
  testthat::expect_no_error(
    suppressMessages(
      whep::assert_footprint_invariants(
        fp_under,
        sys$extensions,
        sys$labels,
        sys$x_vec,
        max_rel_loss = 0.25
      )
    )
  )

  # Dropped origin (remove all FRA wheat flows): status == "dropped" & aborts
  fp_drop <- dplyr::filter(
    fp,
    !(.data$origin_polity_code == "FRA-1919-2025" &
      .data$origin_item == 2511L)
  )
  rep_drop <- whep::check_footprint_conservation(
    fp_drop,
    sys$extensions,
    sys$labels,
    sys$x_vec
  )
  fra_row <- rep_drop[
    rep_drop$origin_polity_code == "FRA-1919-2025" &
      rep_drop$origin_item == 2511L,
  ]
  testthat::expect_identical(fra_row$status, "dropped")
  testthat::expect_equal(fra_row$embodied, 0)
  testthat::expect_equal(fra_row$rel_discrepancy, -1)
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_drop,
      sys$extensions,
      sys$labels,
      sys$x_vec,
      max_rel_loss = 0.05
    ),
    "loses"
  )

  # Inflated Y: conserve_extensions = FALSE aborts; TRUE restores conservation
  fp_inf_nc <- suppressMessages(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = 1.5 * sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      fd_labels = sys$fd_labels,
      conserve_extensions = FALSE
    )
  )
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_inf_nc,
      sys$extensions,
      sys$labels,
      sys$x_vec
    ),
    "over-traces"
  )
  fp_inf_c <- suppressMessages(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = 1.5 * sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      fd_labels = sys$fd_labels,
      conserve_extensions = TRUE
    )
  )
  testthat::expect_no_error(
    suppressMessages(
      whep::assert_footprint_invariants(
        fp_inf_c,
        sys$extensions,
        sys$labels,
        sys$x_vec
      )
    )
  )
})

# Section 3: Grazing, stock-vintage, uncertainty & SJOS-N modules -------------

testthat::test_that("grazing allocation and trade footprint conserve land", {
  grass_land <- tibble::tribble(
    ~year, ~polity_code,    ~value,
    2015L, "ESP-1800-2025", 120,
    2015L, "ESP-1800-2025", 80,
    2015L, "FRA-1919-2025", 150,
    2016L, "ESP-1800-2025", 190
  )
  grazer_intake <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~value,
    2015L, "ESP-1800-2025", 960L,            75,
    2015L, "ESP-1800-2025", 976L,            25,
    2015L, "FRA-1919-2025", 960L,            60,
    2015L, "FRA-1919-2025", 976L,            40,
    2016L, "ESP-1800-2025", 960L,            100
  )
  livestock_prod <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", 960L,            2848L,          90,
    2015L, "ESP-1800-2025", 960L,            2731L,          10,
    2015L, "ESP-1800-2025", 976L,            2732L,          20,
    2015L, "ESP-1800-2025", 976L,            2737L,          5,
    2015L, "FRA-1919-2025", 960L,            2848L,          80,
    2015L, "FRA-1919-2025", 960L,            2731L,          20,
    2015L, "FRA-1919-2025", 976L,            2732L,          15,
    2016L, "ESP-1800-2025", 960L,            2731L,          50
  )

  alloc_all <- whep::allocate_grazing_to_products(
    grass_land,
    grazer_intake,
    livestock_prod,
    products = "all"
  )
  alloc_mm <- whep::allocate_grazing_to_products(
    grass_land,
    grazer_intake,
    livestock_prod,
    products = "meat_milk"
  )

  testthat::expect_true(all(alloc_all$method_allocation == "all"))
  testthat::expect_true(all(alloc_mm$method_allocation == "meat_milk"))
  testthat::expect_false(2737L %in% alloc_mm$item_cbs_code)

  # Exact per-(year, polity_code) mass conservation under both product modes
  expected_tot <- grass_land |>
    dplyr::summarise(
      expected = sum(.data$value),
      .by = c("year", "polity_code")
    )
  for (alloc in list(alloc_all, alloc_mm)) {
    got <- alloc |>
      dplyr::summarise(
        got = sum(.data$value),
        .by = c("year", "polity_code")
      ) |>
      dplyr::left_join(expected_tot, by = c("year", "polity_code"))
    testthat::expect_equal(got$got, got$expected, tolerance = 1e-12)
  }

  # Linear scaling in grass_land & zero-degree invariance in intake/production
  alloc_k_land <- whep::allocate_grazing_to_products(
    dplyr::mutate(grass_land, value = .data$value * 2.5),
    grazer_intake,
    livestock_prod,
    products = "all"
  )
  testthat::expect_equal(
    alloc_k_land$value,
    2.5 * alloc_all$value,
    tolerance = 1e-12
  )

  alloc_k_wt <- whep::allocate_grazing_to_products(
    grass_land,
    dplyr::mutate(grazer_intake, value = .data$value * 10),
    dplyr::mutate(livestock_prod, value = .data$value * 7),
    products = "all"
  )
  testthat::expect_equal(alloc_k_wt$value, alloc_all$value, tolerance = 1e-12)

  # End-to-end grazing trade footprint conservation (injected data)
  meat_trade <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", "FRA-1919-2025",      2731L,          4,
    2015L, "FRA-1919-2025", "DEU-1990-2025",      2848L,          30,
    2015L, "ESP-1800-2025", "DEU-1990-2025",      2732L,          10
  )
  fp_gz <- whep::build_grazing_feed_footprint(
    year = 2015L,
    products = "meat_milk",
    data = list(
      grass_land = grass_land,
      grazer_intake = grazer_intake,
      livestock_production = livestock_prod,
      trade = meat_trade
    )
  )
  testthat::expect_true(all(fp_gz$method == "grazing_feed_allocation"))
  testthat::expect_equal(
    sum(fp_gz$value),
    sum(grass_land$value[grass_land$year == 2015L]),
    tolerance = 1e-12
  )

  # Zero-trade autarky preserves each polity's own grazing total
  empty_meat_trade <- meat_trade[0L, ]
  fp_gz_aut <- whep::build_grazing_feed_footprint(
    year = 2015L,
    products = "meat_milk",
    data = list(
      grass_land = grass_land,
      grazer_intake = grazer_intake,
      livestock_production = livestock_prod,
      trade = empty_meat_trade
    )
  )
  by_pol_aut <- fp_gz_aut |>
    dplyr::summarise(fp = sum(.data$value), .by = "polity_code") |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(by_pol_aut$fp, c(200, 150), tolerance = 1e-12)

  # Uncovered polity (no grazer intake) warns and accounts for exact difference
  land_uncov <- dplyr::bind_rows(
    grass_land,
    tibble::tibble(year = 2015L, polity_code = "DEU-1990-2025", value = 50)
  )
  testthat::expect_warning(
    fp_gz_uncov <- whep::build_grazing_feed_footprint(
      year = 2015L,
      products = "meat_milk",
      data = list(
        grass_land = land_uncov,
        grazer_intake = grazer_intake,
        livestock_production = livestock_prod,
        trade = meat_trade
      )
    ),
    "no grazer intake"
  )
  testthat::expect_equal(sum(fp_gz_uncov$value), 350, tolerance = 1e-12)

  # Animal with non-meat/milk output warns under meat_milk, conserves in all
  prod_wool_only <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", 960L,            2731L,          10,
    2015L, "ESP-1800-2025", 976L,            2737L,          5
  )
  esp_land_15 <- dplyr::filter(
    grass_land,
    .data$year == 2015L,
    .data$polity_code == "ESP-1800-2025"
  )
  esp_int_15 <- dplyr::filter(
    grazer_intake,
    .data$year == 2015L,
    .data$polity_code == "ESP-1800-2025"
  )
  testthat::expect_warning(
    alloc_warn <- whep::allocate_grazing_to_products(
      esp_land_15,
      esp_int_15,
      prod_wool_only,
      products = "meat_milk"
    ),
    "no eligible output"
  )
  testthat::expect_equal(sum(alloc_warn$value), 150, tolerance = 1e-12)
  alloc_wool_all <- whep::allocate_grazing_to_products(
    esp_land_15,
    esp_int_15,
    prod_wool_only,
    products = "all"
  )
  testthat::expect_equal(sum(alloc_wool_all$value), 200, tolerance = 1e-12)
})

testthat::test_that("stock-vintage conserves mass across FIFO and wavg", {
  # Multi-series panel:
  #   ESP 2511: 2-lot closed cycle (+10@1.0, +10@3.0, -10@2.0, -10@2.0)
  #   FRA 2511: open inventory with opening deficit + closing stock
  #   DEU 2513: multi-step add/withdraw with remaining closing stock
  panel <- tibble::tibble(
    polity_code = c(
      rep("ESP-1800-2025", 4L),
      rep("FRA-1919-2025", 3L),
      rep("DEU-1990-2025", 3L)
    ),
    item_cbs_code = c(rep(2511L, 7L), rep(2513L, 3L)),
    year = c(
      2015L,
      2016L,
      2017L,
      2018L,
      2015L,
      2016L,
      2017L,
      2015L,
      2016L,
      2017L
    ),
    stock_addition = c(10, 10, 0, 0, 4, 12, 5, 15, 8, 0),
    stock_withdrawal = c(0, 0, 10, 10, 10, 2, 7, 0, 12, 5),
    unit_intensity = c(1.0, 3.0, 2.0, 2.0, 0.8, 1.2, 0.6, 0.5, 0.9, 0.4),
    other_fd = c(90, 90, 110, 110, 80, 70, 95, 60, 85, 75)
  )

  for (meth in c("fifo", "weighted_avg")) {
    for (init_u in c("first_year", "withdrawal_year")) {
      res <- whep::diagnose_stock_vintage_footprint(
        panel,
        method = meth,
        initial_intensity = init_u
      )
      ser <- res$series

      # Row-wise mass split and total-footprint accounting identity
      testthat::expect_equal(
        ser$tracked_withdrawal_qty + ser$opening_deficit_qty,
        ser$stock_withdrawal,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        ser$total_fp_vintaged,
        ser$total_fp_current - ser$vintaged_net_stock_fp,
        tolerance = 1e-12
      )

      # Step-by-step pool recursion within every (polity_code, item_cbs_code)
      rec <- ser |>
        dplyr::mutate(
          prev_qty = dplyr::lag(.data$closing_stock_qty, default = 0),
          prev_fp = dplyr::lag(.data$closing_stock_fp, default = 0),
          .by = c("polity_code", "item_cbs_code")
        )
      testthat::expect_equal(
        rec$closing_stock_qty,
        rec$prev_qty + rec$stock_addition - rec$tracked_withdrawal_qty,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        rec$closing_stock_fp,
        rec$prev_fp +
          rec$vintaged_addition_fp -
          (rec$vintaged_withdrawal_fp - rec$opening_deficit_fp),
        tolerance = 1e-12
      )

      # Exact conservation residuals at item and global summary levels
      testthat::expect_lt(max(abs(res$by_item$conservation_residual)), 1e-12)
      testthat::expect_lt(abs(res$summary$conservation_residual), 1e-12)
      testthat::expect_false(res$summary$is_closed_cycle)
    }
  }

  # Staggered 2-lot closed cycle: FIFO vs weighted_avg intermediate divergence
  # and exact closed-cycle cumulative convergence
  closed_panel <- dplyr::filter(panel, .data$polity_code == "ESP-1800-2025")
  d_fifo <- whep::diagnose_stock_vintage_footprint(
    closed_panel,
    method = "fifo"
  )
  d_wavg <- whep::diagnose_stock_vintage_footprint(
    closed_panel,
    method = "weighted_avg"
  )

  # Year 2017: FIFO draws oldest lot (u = 1.0); weighted_avg draws blended (2.0)
  testthat::expect_equal(
    d_fifo$series$vintage_withdrawal_intensity[3L],
    1.0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_wavg$series$vintage_withdrawal_intensity[3L],
    2.0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_fifo$series$closing_stock_fp[3L],
    30.0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    d_wavg$series$closing_stock_fp[3L],
    20.0,
    tolerance = 1e-12
  )

  # By cycle close (2018): both conserve cumulative vintaged stock fp == 0
  # and total_fp_vintaged == total_fp_current
  for (d_res in list(d_fifo, d_wavg)) {
    testthat::expect_true(d_res$summary$is_closed_cycle)
    testthat::expect_equal(
      d_res$summary$cum_vintaged_net_stock_fp,
      0,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      d_res$summary$cum_total_fp_vintaged,
      d_res$summary$cum_total_fp_current,
      tolerance = 1e-12
    )
    # Closed-cycle analytical non-conservation identity
    sw_rows <- d_res$series$stock_withdrawal > 0
    expected_nc <- sum(
      d_res$series$stock_withdrawal[sw_rows] *
        (d_res$series$vintage_withdrawal_intensity[sw_rows] -
          d_res$series$unit_intensity[sw_rows])
    )
    testthat::expect_equal(
      d_res$summary$cum_stock_non_conservation,
      expected_nc,
      tolerance = 1e-12
    )
  }
})

testthat::test_that("stock-vintage obeys zero-change and constant-u rules", {
  # Zero stock changes everywhere -> zero non-conservation, unchanged totals
  zero_panel <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(2511L, 2511L, 2511L),
    year = c(2015L, 2016L, 2015L),
    stock_addition = c(0, 0, 0),
    stock_withdrawal = c(0, 0, 0),
    unit_intensity = c(0.5, 0.8, 0.4),
    other_fd = c(100, 120, 80)
  )
  d_zero <- whep::diagnose_stock_vintage_footprint(zero_panel, method = "fifo")
  testthat::expect_true(all(d_zero$series$vintaged_net_stock_fp == 0))
  testthat::expect_true(all(d_zero$series$current_net_stock_fp == 0))
  testthat::expect_true(all(d_zero$series$stock_non_conservation == 0))
  testthat::expect_equal(
    d_zero$series$total_fp_vintaged,
    d_zero$series$total_fp_current,
    tolerance = 1e-15
  )
  testthat::expect_identical(d_zero$summary$n_negative_stock_fd, 0L)
  testthat::expect_true(d_zero$summary$is_closed_cycle)

  # Constant intensity across arbitrary flows & opening deficits -> zero drift
  const_panel <- tibble::tibble(
    polity_code = rep("ESP-1800-2025", 3L),
    item_cbs_code = rep(2511L, 3L),
    year = c(2015L, 2016L, 2017L),
    stock_addition = c(5, 20, 0),
    stock_withdrawal = c(12, 3, 10),
    unit_intensity = rep(0.75, 3L),
    other_fd = c(90, 85, 100)
  )
  for (meth in c("fifo", "weighted_avg")) {
    for (init_u in c("first_year", "withdrawal_year")) {
      d_const <- whep::diagnose_stock_vintage_footprint(
        const_panel,
        method = meth,
        initial_intensity = init_u
      )
      testthat::expect_equal(
        d_const$series$vintaged_net_stock_fp,
        d_const$series$current_net_stock_fp,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        d_const$series$stock_non_conservation,
        rep(0, nrow(const_panel)),
        tolerance = 1e-12
      )
    }
  }

  # Row permutation invariance
  shuffled <- const_panel[c(3L, 1L, 2L), ]
  d_orig <- whep::diagnose_stock_vintage_footprint(const_panel, method = "fifo")
  d_shuf <- whep::diagnose_stock_vintage_footprint(shuffled, method = "fifo")
  testthat::expect_equal(d_shuf$series, d_orig$series, tolerance = 1e-15)
  testthat::expect_equal(d_shuf$summary, d_orig$summary, tolerance = 1e-15)
})

testthat::test_that("uncertainty obeys interval, zero-var, and Euler rules", {
  sys <- .mrio_balanced_sys()
  l_inv <- suppressMessages(
    whep::compute_leontief_inverse(sys$z_mat, sys$x_vec)
  )
  run_mrio <- function(ext) {
    suppressMessages(
      whep::compute_footprint(
        l_inv = l_inv,
        x_vec = sys$x_vec,
        y_mat = sys$y_mat,
        extensions = ext,
        labels = sys$labels,
        fd_labels = sys$fd_labels,
        conserve_extensions = FALSE
      )
    )
  }

  det_by_cell <- run_mrio(sys$extensions) |>
    dplyr::summarise(
      point = sum(.data$value),
      .by = c("target_polity_code", "target_item")
    ) |>
    dplyr::arrange(.data$target_polity_code, .data$target_item)

  # 1. Interval ordering, positive sd, cv identity, deterministic inside bounds
  mc <- whep::propagate_fp_uncertainty(
    run_mrio,
    extensions = sys$extensions,
    cov = 0.08,
    options = list(
      n = 300L,
      by = c("target_polity_code", "target_item"),
      seed = 42L
    )
  )
  testthat::expect_true(all(mc$q_low <= mc$q_med))
  testthat::expect_true(all(mc$q_med <= mc$q_high))
  testthat::expect_true(all(mc$sd > 0))
  testthat::expect_equal(mc$cv, mc$sd / mc$mean, tolerance = 1e-12)

  joined <- dplyr::left_join(
    mc,
    det_by_cell,
    by = c("target_polity_code", "target_item")
  )
  testthat::expect_true(all(joined$q_low <= joined$point))
  testthat::expect_true(all(joined$point <= joined$q_high))
  testthat::expect_equal(
    sum(mc$mean),
    sum(sys$extensions),
    tolerance = 0.03 * sum(sys$extensions)
  )

  # 2. Zero-variance collapse (cov = 0)
  mc_zero <- whep::propagate_fp_uncertainty(
    run_mrio,
    extensions = sys$extensions,
    cov = 0,
    options = list(
      n = 25L,
      by = c("target_polity_code", "target_item"),
      seed = 7L
    )
  )
  z_join <- dplyr::left_join(
    mc_zero,
    det_by_cell,
    by = c("target_polity_code", "target_item")
  )
  testthat::expect_true(all(z_join$sd == 0))
  testthat::expect_true(all(z_join$cv == 0))
  testthat::expect_equal(z_join$q_low, z_join$point, tolerance = 1e-12)
  testthat::expect_equal(z_join$q_med, z_join$point, tolerance = 1e-12)
  testthat::expect_equal(z_join$q_high, z_join$point, tolerance = 1e-12)
  testthat::expect_equal(z_join$mean, z_join$point, tolerance = 1e-12)

  # 3. Selective zero-variance on autarky isolates variance strictly by polity
  aut <- .mrio_autarky_sys()
  l_aut <- suppressMessages(
    whep::compute_leontief_inverse(aut$z_mat, aut$x_vec)
  )
  run_aut <- function(ext) {
    suppressMessages(
      whep::compute_footprint(
        l_inv = l_aut,
        x_vec = aut$x_vec,
        y_mat = aut$y_mat,
        extensions = ext,
        labels = aut$labels,
        fd_labels = aut$fd_labels,
        conserve_extensions = FALSE
      )
    )
  }
  mc_sel <- whep::propagate_fp_uncertainty(
    run_aut,
    extensions = aut$extensions,
    cov = c(0, 0, 0.1, 0.1, 0, 0),
    options = list(n = 30L, by = "target_polity_code", seed = 11L)
  )
  testthat::expect_equal(
    mc_sel$sd[mc_sel$target_polity_code == "ESP-1800-2025"],
    0,
    tolerance = 1e-15
  )
  testthat::expect_equal(
    mc_sel$sd[mc_sel$target_polity_code == "DEU-1990-2025"],
    0,
    tolerance = 1e-15
  )
  testthat::expect_gt(
    mc_sel$sd[mc_sel$target_polity_code == "FRA-1919-2025"],
    0
  )

  # 4. Seed reproducibility & caller .Random.seed preservation
  set.seed(12345L)
  seed_before <- .Random.seed
  mc_a <- whep::propagate_fp_uncertainty(
    run_mrio,
    extensions = sys$extensions,
    cov = 0.05,
    options = list(
      n = 40L,
      by = c("target_polity_code", "target_item"),
      seed = 99L
    )
  )
  testthat::expect_identical(.Random.seed, seed_before)
  mc_b <- whep::propagate_fp_uncertainty(
    run_mrio,
    extensions = sys$extensions,
    cov = 0.05,
    options = list(
      n = 40L,
      by = c("target_polity_code", "target_item"),
      seed = 99L
    )
  )
  testthat::expect_identical(mc_a, mc_b)

  # 5. combine_cov quadrature, symmetry, homogeneity, and triangle bounds
  c1 <- c(0.10, 0.30, 0.00)
  c2 <- c(0.20, 0.40, 0.15)
  comb <- whep::combine_cov(c1, c2)
  testthat::expect_equal(comb, whep::combine_cov(c2, c1), tolerance = 1e-15)
  testthat::expect_equal(
    whep::combine_cov(c1, rep(0, 3L)),
    c1,
    tolerance = 1e-15
  )
  testthat::expect_equal(
    whep::combine_cov(3 * c1, 3 * c2),
    3 * comb,
    tolerance = 1e-15
  )
  testthat::expect_true(all(comb >= pmax(c1, c2) - 1e-15))
  testthat::expect_true(all(comb <= c1 + c2 + 1e-15))

  # 6. Euler homogeneity theorem for footprint_sensitivity on linear MRIO
  sens <- whep::footprint_sensitivity(
    run_mrio,
    extensions = sys$extensions,
    options = list(delta = 0.05)
  )
  testthat::expect_equal(sum(sens$elasticity), 1, tolerance = 1e-10)
  expected_el <- sys$extensions[sens$sector] / sum(sys$extensions)
  testthat::expect_equal(sens$elasticity, expected_el, tolerance = 1e-10)
})

testthat::test_that("SJOS-N footprint conserves mass across splits and signs", {
  pols <- c("ESP-1800-2025", "FRA-1919-2025")
  labels <- tibble::tibble(
    index = seq_len(4L),
    polity_code = rep(pols, each = 2L),
    item_cbs_code = rep(c(2511L, 2513L), times = 2L)
  )
  z_mat <- matrix(0, nrow = 4L, ncol = 4L)
  z_mat[1L, c(2L, 4L)] <- c(25, 15)
  z_mat[3L, c(2L, 4L)] <- c(10, 20)

  y_mat <- matrix(
    c(
      40,
      10,
      15,
      5,
      30,
      5,
      10,
      5,
      10,
      5,
      35,
      10,
      5,
      5,
      25,
      5
    ),
    nrow = 4L,
    byrow = TRUE
  )
  fd_labels <- tibble::tibble(
    polity_code = rep(pols, each = 2L),
    fd_col = rep(c("food", "other_uses"), times = 2L)
  )
  x_vec <- rowSums(z_mat) + rowSums(y_mat)

  io <- tibble::tibble(
    year = 2015L,
    Z = list(z_mat),
    X = list(x_vec),
    Y = list(y_mat),
    labels = list(labels),
    fd_labels = list(fd_labels)
  )
  exceedance <- tibble::tibble(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(2511L, 2511L),
    exceedance_n_t = c(60, 30),
    within_boundary_n_t = c(40, 50),
    actual_n_t = c(100, 80),
    production_n_t = c(180, 140)
  )

  res_exc <- suppressMessages(
    whep::build_sjos_n_footprint(exceedance, io = io, category = "exceedance")
  )
  res_wb <- suppressMessages(
    whep::build_sjos_n_footprint(
      exceedance,
      io = io,
      category = "within_boundary"
    )
  )
  res_prd <- suppressMessages(
    whep::build_sjos_n_footprint(exceedance, io = io, category = "production")
  )

  # Global mass conservation for every category
  testthat::expect_equal(
    sum(res_exc$fp_all$impact_u),
    sum(exceedance$exceedance_n_t),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(res_wb$fp_all$impact_u),
    sum(exceedance$within_boundary_n_t),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(res_prd$fp_all$impact_u),
    sum(exceedance$production_n_t),
    tolerance = 1e-6
  )

  # Boundary decomposition: exceedance + within_boundary == actual_n_t
  testthat::expect_equal(
    sum(res_exc$fp_all$impact_u) + sum(res_wb$fp_all$impact_u),
    sum(exceedance$actual_n_t),
    tolerance = 1e-6
  )

  # Exact Domestic + Traded partition and food subset monotonicity
  dom_tot <- sum(
    res_exc$fp_all$impact_u[res_exc$fp_all$origin == "Domestic consumption"]
  )
  trd_tot <- sum(res_exc$fp_all$impact_u[res_exc$fp_all$origin == "Traded"])
  testthat::expect_gt(dom_tot, 0)
  testthat::expect_gt(trd_tot, 0)
  testthat::expect_equal(
    dom_tot + trd_tot,
    sum(res_exc$fp_all$impact_u),
    tolerance = 1e-12
  )
  testthat::expect_true(all(res_exc$fp_food$target_fd == "food"))
  testthat::expect_equal(
    sum(res_exc$fp_food$impact_u),
    sum(res_exc$fp_all$impact_u[res_exc$fp_all$target_fd == "food"]),
    tolerance = 1e-12
  )
  testthat::expect_lte(
    sum(res_exc$fp_food$impact_u),
    sum(res_exc$fp_all$impact_u)
  )

  # Signed attribution linear superposition conserves net signed total
  exc_signed <- exceedance
  exc_signed$exceedance_n_t <- c(60, -25)
  res_signed <- suppressMessages(
    whep::build_sjos_n_footprint(exc_signed, io = io, category = "exceedance")
  )
  testthat::expect_equal(
    sum(res_signed$fp_all$impact_u),
    sum(exc_signed$exceedance_n_t),
    tolerance = 1e-6
  )

  # Autarkic IO yields 100% Domestic consumption and 0 Traded flows
  z_aut <- matrix(0, nrow = 4L, ncol = 4L)
  z_aut[1L, 2L] <- 20
  z_aut[3L, 4L] <- 20
  y_aut <- matrix(
    c(50, 0, 40, 0, 0, 50, 0, 40),
    nrow = 4L,
    byrow = TRUE
  )
  io_aut <- tibble::tibble(
    year = 2015L,
    Z = list(z_aut),
    X = list(rowSums(z_aut) + rowSums(y_aut)),
    Y = list(y_aut),
    labels = list(labels),
    fd_labels = list(
      tibble::tibble(polity_code = pols, fd_col = c("food", "food"))
    )
  )
  res_aut <- suppressMessages(
    whep::build_sjos_n_footprint(
      exceedance,
      io = io_aut,
      category = "exceedance"
    )
  )
  testthat::expect_true(all(res_aut$fp_all$origin == "Domestic consumption"))
  testthat::expect_equal(
    sum(res_aut$fp_all$impact_u),
    sum(exceedance$exceedance_n_t),
    tolerance = 1e-6
  )

  # Consumer target_classes join conserves totals and reconciles diagnostic
  t_cls <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    nourish = "Adequate"
  )
  testthat::expect_warning(
    res_cls <- suppressMessages(
      whep::build_sjos_n_footprint(
        exceedance,
        io = io,
        category = "exceedance",
        data = list(target_classes = t_cls)
      )
    ),
    class = "whep_sjos_fp_unclassified_target"
  )
  testthat::expect_equal(
    sum(res_cls$fp_all$impact_u),
    sum(res_exc$fp_all$impact_u),
    tolerance = 1e-12
  )
  diag_all <- res_cls$target_class_diag[
    res_cls$target_class_diag$table == "fp_all",
  ]
  testthat::expect_equal(
    diag_all$impact_u,
    sum(res_cls$fp_all$impact_u),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    diag_all$impact_u_unclassified,
    sum(res_cls$fp_all$impact_u[is.na(res_cls$fp_all$target_nourish)]),
    tolerance = 1e-12
  )
})

# Section 4: Edge cases and validation guards ---------------------------------

testthat::test_that("Leontief and footprint reject malformed/empty inputs", {
  # 0x0 dense and sparse Leontief inverse
  l_0d <- whep::compute_leontief_inverse(
    matrix(numeric(0L), 0L, 0L),
    numeric(0L)
  )
  l_0s <- whep::compute_leontief_inverse(
    Matrix::Matrix(numeric(0L), 0L, 0L, sparse = TRUE),
    numeric(0L)
  )
  testthat::expect_identical(dim(l_0d), c(0L, 0L))
  testthat::expect_identical(dim(l_0s), c(0L, 0L))

  # Leontief validation guards (non-square, length mismatch, NA/Inf, bad scalar)
  testthat::expect_error(
    whep::compute_leontief_inverse(matrix(1, 2L, 3L), c(1, 1)),
    "square"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(diag(2L), c(1, 1, 1)),
    "must match"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(matrix(c(0, NA, 0, 0), 2L), c(10, 10)),
    "finite"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(matrix(c(0, Inf, 0, 0), 2L), c(10, 10)),
    "finite"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(diag(2L), c(10, NaN)),
    "finite"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(diag(2L), c(10, 10), value_added_floor = 1),
    "value_added_floor"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(diag(2L), c(10, 10), max_column_sum = 0),
    "max_column_sum"
  )

  # compute_footprint empty/zero systems return 0-row typed tibbles
  sys <- .mrio_balanced_sys()
  fp_z_ext <- suppressMessages(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = rep(0, length(sys$x_vec)),
      labels = sys$labels,
      z_mat = sys$z_mat,
      fd_labels = sys$fd_labels
    )
  )
  fp_z_y <- suppressMessages(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = matrix(0, nrow = nrow(sys$y_mat), ncol = ncol(sys$y_mat)),
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      fd_labels = sys$fd_labels
    )
  )
  testthat::expect_identical(nrow(fp_z_ext), 0L)
  testthat::expect_identical(nrow(fp_z_y), 0L)
  testthat::expect_true("method_a_denominator" %in% names(fp_z_ext))
  testthat::expect_true("target_fd" %in% names(fp_z_y))

  # compute_footprint validation guards
  testthat::expect_error(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels
    ),
    "Provide either"
  )
  testthat::expect_error(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat[-1L, , drop = FALSE],
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat
    ),
    "rows to match"
  )
  testthat::expect_error(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions[-1L],
      labels = sys$labels,
      z_mat = sys$z_mat
    ),
    "must match"
  )
  testthat::expect_error(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      fd_labels = sys$fd_labels[-1L, ]
    ),
    "one row per"
  )
  testthat::expect_error(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      output_tol = -1
    ),
    "non-negative"
  )
  testthat::expect_error(
    whep::compute_footprint(
      x_vec = sys$x_vec,
      y_mat = sys$y_mat,
      extensions = sys$extensions,
      labels = sys$labels,
      z_mat = sys$z_mat,
      report_conservation = NA
    ),
    "report_conservation"
  )

  # check_footprint_conservation & assert_footprint_invariants guards
  testthat::expect_error(
    whep::check_footprint_conservation(
      tibble::tibble(origin_item = 1L, value = 1),
      sys$extensions,
      sys$labels,
      sys$x_vec
    ),
    "missing column"
  )
  testthat::expect_error(
    whep::check_footprint_conservation(
      fp_z_ext,
      c(Inf, sys$extensions[-1L]),
      sys$labels,
      sys$x_vec
    ),
    "infinite"
  )
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_z_ext,
      sys$extensions,
      sys$labels,
      sys$x_vec,
      max_rel_loss = -0.1
    ),
    "non-negative"
  )
})

testthat::test_that("balance, build_footprint, and FABIO guard bad inputs", {
  empty_tbl <- tibble::tibble(
    polity_code = character(),
    item_cbs_code = integer(),
    value = numeric()
  )
  empty_tr <- tibble::tibble(
    polity_code = character(),
    partner_polity_code = character(),
    item_cbs_code = integer(),
    value = numeric()
  )

  bal_empty <- whep::compute_footprint_balance(empty_tbl, empty_tr, empty_tbl)
  testthat::expect_identical(nrow(bal_empty), 0L)
  testthat::expect_named(
    bal_empty,
    c("polity_code", "item_cbs_code", "value", "method")
  )

  cmp_empty <- whep::compare_footprint_methods(empty_tbl, empty_tbl)
  testthat::expect_identical(nrow(cmp_empty), 0L)

  ok_p <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    value = 100
  )
  testthat::expect_error(
    whep::compute_footprint_balance(
      tibble::tibble(polity_code = "ESP-1800-2025", value = 100),
      empty_tr,
      ok_p
    ),
    "missing column"
  )
  testthat::expect_error(
    whep::compute_footprint_balance(
      dplyr::mutate(ok_p, value = NA_real_),
      empty_tr,
      ok_p
    ),
    "finite"
  )
  testthat::expect_error(
    whep::compute_footprint_balance(
      ok_p,
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        partner_polity_code = "FRA-1919-2025",
        item_cbs_code = 2511L,
        value = Inf
      ),
      ok_p
    ),
    "finite"
  )
  testthat::expect_error(
    whep::compute_footprint_balance(
      ok_p,
      empty_tr,
      dplyr::mutate(ok_p, value = NaN)
    ),
    "finite"
  )

  # build_footprint empty io, missing cols, unreached extension, bad args
  sys <- .mrio_balanced_sys()
  empty_io <- sys$io[0L, ]
  bf_empty <- whep::build_footprint(sys$ext_tbl, io = empty_io)
  bf_empty_fab <- whep::build_footprint(
    sys$ext_tbl,
    io = empty_io,
    project_fabio = TRUE
  )
  testthat::expect_identical(nrow(bf_empty), 0L)
  testthat::expect_identical(nrow(bf_empty_fab), 0L)
  testthat::expect_true("origin_polity_area_code" %in% names(bf_empty_fab))

  testthat::expect_error(
    whep::build_footprint(sys$ext_tbl, io = dplyr::select(sys$io, -"Z")),
    "missing required column"
  )
  testthat::expect_error(
    whep::build_footprint(
      dplyr::mutate(sys$ext_tbl, impact_u = 0),
      io = sys$io
    ),
    class = "whep_absent_input"
  )
  testthat::expect_error(
    whep::build_footprint(
      dplyr::mutate(sys$ext_tbl, item_cbs_code = 9999L),
      io = sys$io
    ),
    class = "whep_absent_input"
  )
  testthat::expect_error(
    whep::build_footprint(sys$ext_tbl, io = sys$io, project_fabio = "yes"),
    "project_fabio"
  )

  # FABIO projection validation guards
  testthat::expect_error(
    whep:::.project_to_fabio_regions(tibble::tibble(year = 2015L, v = 1)),
    class = "whep_missing_polity_key"
  )
  testthat::expect_error(
    whep:::.project_to_fabio_regions(
      tibble::tibble(polity_code = "ESP-1800-2025", v = "text"),
      value_cols = "v"
    ),
    "must be numeric"
  )
})

testthat::test_that("grazing, stock, uncertainty, and SJOS-N guard inputs", {
  # Grazing: empty table, missing columns, Inf guard, mismatched intake keys
  empty_land <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    value = numeric()
  )
  ok_intake <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    live_anim_code = 960L,
    value = 50
  )
  ok_prod <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    live_anim_code = 960L,
    item_cbs_code = 2731L,
    value = 10
  )
  ok_land <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    value = 100
  )

  gz_empty <- whep::allocate_grazing_to_products(
    empty_land,
    ok_intake,
    ok_prod
  )
  testthat::expect_identical(nrow(gz_empty), 0L)
  testthat::expect_error(
    whep::allocate_grazing_to_products(
      dplyr::select(ok_land, -"polity_code"),
      ok_intake,
      ok_prod
    ),
    "missing column"
  )
  testthat::expect_error(
    whep::allocate_grazing_to_products(
      dplyr::mutate(ok_land, value = Inf),
      ok_intake,
      ok_prod
    ),
    class = "whep_grazing_nonfinite"
  )
  testthat::expect_error(
    whep::allocate_grazing_to_products(
      ok_land,
      dplyr::mutate(ok_intake, polity_code = "FRA-1919-2025"),
      ok_prod
    ),
    class = "whep_absent_input"
  )

  # Stock-vintage: empty panel, non-df, missing cols, duplicate keys, NA/Inf/neg
  empty_panel <- tibble::tibble(
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    stock_addition = numeric(),
    stock_withdrawal = numeric(),
    unit_intensity = numeric()
  )
  d_empty <- whep::diagnose_stock_vintage_footprint(empty_panel)
  testthat::expect_identical(nrow(d_empty$series), 0L)
  testthat::expect_identical(nrow(d_empty$by_item), 0L)
  testthat::expect_identical(nrow(d_empty$negative_fd), 0L)
  testthat::expect_identical(d_empty$summary$n_rows, 0L)
  testthat::expect_true(d_empty$summary$is_closed_cycle)

  base_row <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2015L,
    stock_addition = 10,
    stock_withdrawal = 0,
    unit_intensity = 0.5
  )
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(list()),
    class = "whep_fsv_invalid_arg"
  )
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(
      dplyr::select(base_row, -"unit_intensity")
    ),
    class = "whep_fsv_missing_cols"
  )
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(
      dplyr::bind_rows(base_row, base_row)
    ),
    class = "whep_fsv_duplicate_key"
  )
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(
      dplyr::mutate(base_row, stock_addition = -1)
    ),
    class = "whep_fsv_invalid_value"
  )
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(
      dplyr::mutate(base_row, unit_intensity = Inf)
    ),
    class = "whep_fsv_invalid_value"
  )
  testthat::expect_error(
    whep::diagnose_stock_vintage_footprint(
      dplyr::mutate(base_row, stock_withdrawal = NA_real_)
    ),
    class = "whep_fsv_invalid_value"
  )

  # Uncertainty & sensitivity validation guards
  id_fn <- function(ext) {
    tibble::tibble(target_area = 1L, target_item = 1L, value = sum(ext))
  }
  testthat::expect_error(
    whep::propagate_fp_uncertainty("not_a_fn", c(10, 20)),
    "must be a function"
  )
  testthat::expect_error(
    whep::propagate_fp_uncertainty(id_fn, c(10, 20), cov = -0.1),
    "cov"
  )
  testthat::expect_error(
    whep::propagate_fp_uncertainty(id_fn, c(10, 20), cov = c(0.1, Inf)),
    "cov"
  )
  testthat::expect_error(
    whep::propagate_fp_uncertainty(
      id_fn,
      c(10, 20),
      options = list(probs = c(0.9, 0.5, 0.1))
    ),
    "ascending"
  )
  testthat::expect_error(
    whep::propagate_fp_uncertainty(
      id_fn,
      c(10, 20),
      options = list(n = 0L)
    ),
    "positive whole"
  )
  testthat::expect_error(
    whep::propagate_fp_uncertainty(
      function(ext) tibble::tibble(target_area = 1L, target_item = 1L),
      c(10, 20),
      options = list(n = 2L)
    ),
    "missing column"
  )
  testthat::expect_error(
    whep::footprint_sensitivity(id_fn, c(10, 20), options = list(delta = 0)),
    "non-zero"
  )
  testthat::expect_error(
    whep::combine_cov(c(0.1, -0.2), c(0.2, 0.3)),
    "non-negative"
  )

  # SJOS-N validation guards
  bad_exc <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    exceedance_n_t = Inf
  )
  testthat::expect_error(
    whep::build_sjos_n_footprint(bad_exc, category = "bogus"),
    "must be one of"
  )
  testthat::expect_error(
    whep::build_sjos_n_footprint(bad_exc, category = "exceedance"),
    "finite"
  )
  undef_exc <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    exceedance_n_t = 10,
    attribution_record_type = "cell_residual"
  )
  testthat::expect_error(
    whep::build_sjos_n_footprint(undef_exc, category = "exceedance"),
    class = "whep_n_attribution_undefined"
  )
  dup_tcls <- tibble::tibble(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    nourish = c("Adequate", "Deficit")
  )
  ok_flows <- tibble::tibble(
    year = 2015L,
    origin_polity_code = "ESP-1800-2025",
    origin_item = 2511L,
    target_polity_code = "ESP-1800-2025",
    target_item = 2511L,
    target_fd = "food",
    value = 10
  )
  testthat::expect_error(
    whep::build_sjos_n_footprint(
      data = list(fp_flows = ok_flows, target_classes = dup_tcls),
      category = "exceedance"
    ),
    "one class per country-year"
  )
})
