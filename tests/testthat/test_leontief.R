# compute_leontief_inverse -------------------------------------------

testthat::test_that("compute_leontief_inverse works for 2-sector model", {
  z <- matrix(
    c(10, 20, 15, 5),
    nrow = 2,
    byrow = TRUE
  )
  x <- c(100, 200)
  l_inv <- compute_leontief_inverse(z, x)

  testthat::expect_true(is.matrix(l_inv))
  testthat::expect_equal(dim(l_inv), c(2, 2))
  testthat::expect_true(all(l_inv >= 0))
})

testthat::test_that("Leontief inverse satisfies L(I-A) = I", {
  z <- matrix(
    c(10, 20, 15, 5),
    nrow = 2,
    byrow = TRUE
  )
  x <- c(100, 200)

  l_inv <- compute_leontief_inverse(z, x)
  x_inv <- ifelse(x == 0, 0, 1 / x)
  a <- t(t(z) * x_inv)

  testthat::expect_equal(
    l_inv %*% (diag(2) - a),
    diag(2),
    tolerance = 1e-10
  )
})

testthat::test_that("Leontief handles zero output sectors", {
  z <- matrix(c(0, 0, 5, 0), nrow = 2)
  x <- c(0, 100)
  l_inv <- compute_leontief_inverse(z, x)

  testthat::expect_true(is.matrix(l_inv))
  testthat::expect_true(all(l_inv >= 0))
  testthat::expect_equal(l_inv[1, 1], 1)
})

testthat::test_that("Leontief validates inputs", {
  testthat::expect_error(
    compute_leontief_inverse("not a matrix", c(1, 2)),
    "must be a matrix"
  )
  testthat::expect_error(
    compute_leontief_inverse(
      matrix(1, nrow = 2, ncol = 3),
      c(1, 2)
    ),
    "must be a square matrix"
  )
  testthat::expect_error(
    compute_leontief_inverse(
      matrix(0, 2, 2),
      c(1, 2, 3)
    ),
    "must match"
  )
})

testthat::test_that("compute_leontief_inverse aborts for large n", {
  z_big <- Matrix::sparseMatrix(
    i = 1:10,
    j = 1:10,
    x = rep(1, 10),
    dims = c(10, 10)
  )
  x_big <- rep(100, 10)
  testthat::expect_error(
    compute_leontief_inverse(z_big, x_big, max_n = 5),
    "System too large"
  )
})

testthat::test_that("A column capping prevents singularity when inputs exceed output", {
  # z col 2 sums to 14 against x = 10, so A col 2 > 1
  z <- matrix(c(5, 6, 3, 8), nrow = 2, byrow = TRUE)
  x <- c(10, 10)
  l_inv <- NULL
  testthat::expect_warning(
    {
      l_inv <- compute_leontief_inverse(z, x)
    },
    "Capping"
  )

  testthat::expect_true(is.matrix(l_inv))
  testthat::expect_true(all(l_inv >= 0))
})

testthat::test_that("A column capping leaves explicit value-added leakage", {
  z <- matrix(c(6, 0, 4, 0), nrow = 2, byrow = TRUE)
  x <- c(10, 10)
  value_added_floor <- 1e-3

  testthat::expect_warning(
    {
      a <- .technical_coefficients(
        z,
        x,
        value_added_floor = value_added_floor
      )
    },
    "Capping"
  )

  testthat::expect_equal(
    Matrix::colSums(a)[1],
    1 - value_added_floor,
    tolerance = 1e-12
  )
  testthat::expect_lt(Matrix::colSums(a)[1], 1)
})

testthat::test_that("3-sector model y can be recovered from L", {
  z <- matrix(
    c(5, 10, 0, 3, 2, 8, 1, 4, 6),
    nrow = 3,
    byrow = TRUE
  )
  y <- c(85, 87, 89)
  x <- rowSums(z) + y

  l_inv <- compute_leontief_inverse(z, x)
  x_recovered <- l_inv %*% y

  testthat::expect_equal(
    as.vector(x_recovered),
    x,
    tolerance = 1e-8
  )
})

testthat::test_that("Leontief validates value_added_floor", {
  testthat::expect_error(
    compute_leontief_inverse(
      matrix(0, 2, 2),
      c(1, 2),
      value_added_floor = 1
    ),
    "value_added_floor"
  )
})

testthat::test_that("min_output zeroes A columns of residue outputs (#1110)", {
  # The 2x2 case from issue whep#1110: sector 2's output 1e-12 is residue.
  z <- matrix(c(0, 0, 5, 0), nrow = 2)
  x <- c(100, 1e-12)

  testthat::expect_warning(
    divided <- .technical_coefficients(z, x, max_column_sum = 100),
    "Capping"
  )
  testthat::expect_equal(unname(Matrix::colSums(divided)), c(0, 100))

  traced <- testthat::expect_no_warning(
    .technical_coefficients(z, x, max_column_sum = 100, min_output = 1e-8)
  )
  testthat::expect_equal(unname(Matrix::colSums(traced)), c(0, 0))
  testthat::expect_equal(
    as.matrix(Matrix::solve(Matrix::Diagonal(2) - traced)),
    diag(2)
  )

  # Outputs above the threshold are divided exactly as before.
  x_ok <- c(100, 10)
  testthat::expect_equal(
    .technical_coefficients(z, x_ok, max_column_sum = 100, min_output = 1e-8),
    .technical_coefficients(z, x_ok, max_column_sum = 100)
  )
})

testthat::test_that("residue-output warning counts only columns with inputs", {
  z <- matrix(c(0, 0, 5, 0), nrow = 2)

  testthat::expect_equal(
    .warn_residue_output_inputs(z, c(100, 1e-3), 1e-8, "traceable"),
    0L
  )
  testthat::expect_equal(
    .warn_residue_output_inputs(z * 0, c(100, 1e-12), 1e-8, "traceable"),
    0L
  )
  testthat::expect_warning(
    n <- .warn_residue_output_inputs(z, c(100, 1e-12), 1e-8, "traceable"),
    "not traced",
    class = "whep_residue_output_inputs"
  )
  testthat::expect_equal(n, 1L)
  testthat::expect_warning(
    .warn_residue_output_inputs(z, c(100, 1e-12), 1e-8, "nonzero"),
    "over-trace",
    class = "whep_residue_output_inputs"
  )
})

# Edge cases and invariant hardening ---------------------------------

testthat::test_that("compute_leontief_inverse handles 0x0 dense and sparse", {
  z0_dense <- matrix(numeric(0), nrow = 0L, ncol = 0L)
  z0_sparse <- Matrix::Matrix(numeric(0), nrow = 0L, ncol = 0L, sparse = TRUE)

  l0_dense <- suppressMessages(
    whep::compute_leontief_inverse(z0_dense, numeric(0))
  )
  l0_sparse <- suppressMessages(
    whep::compute_leontief_inverse(z0_sparse, numeric(0))
  )

  testthat::expect_identical(l0_dense, matrix(numeric(0), 0L, 0L))
  testthat::expect_identical(l0_sparse, matrix(numeric(0), 0L, 0L))

  a0_dense <- whep:::.technical_coefficients(z0_dense, numeric(0))
  a0_sparse <- whep:::.technical_coefficients(z0_sparse, numeric(0))
  testthat::expect_identical(dim(a0_dense), c(0L, 0L))
  testthat::expect_identical(dim(a0_sparse), c(0L, 0L))
})

testthat::test_that("Leontief validates types, finiteness, max_n, min_output", {
  z_ok <- matrix(c(0, 5, 10, 0), nrow = 2L)
  x_ok <- c(100, 200)

  testthat::expect_error(
    whep::compute_leontief_inverse(matrix("1", 2L, 2L), x_ok),
    "numeric"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(matrix(TRUE, 2L, 2L), x_ok),
    "numeric"
  )
  z_lmat <- Matrix::Matrix(c(TRUE, FALSE, FALSE, TRUE), 2L, 2L, sparse = TRUE)
  testthat::expect_error(
    whep::compute_leontief_inverse(z_lmat, x_ok),
    "numeric"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(methods::as(z_lmat, "nMatrix"), x_ok),
    "numeric"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(z_ok, c("100", "200")),
    "numeric"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(matrix(c(NA, 0, 0, 0), 2L, 2L), x_ok),
    "finite"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(matrix(c(Inf, 0, 0, 0), 2L, 2L), x_ok),
    "finite"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(z_ok, c(100, NA_real_)),
    "finite"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(z_ok, c(100, Inf)),
    "finite"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(
      matrix(0, 10L, 10L),
      rep(10, 10L),
      max_n = "5"
    ),
    "max_n"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(z_ok, x_ok, max_n = NA_real_),
    "max_n"
  )
  testthat::expect_error(
    whep::compute_leontief_inverse(z_ok, x_ok, max_n = -1),
    "max_n"
  )
  testthat::expect_error(
    whep:::.technical_coefficients(matrix(0, 2L, 3L), x_ok),
    "square"
  )
  testthat::expect_error(
    whep:::.technical_coefficients(z_ok, x_ok, min_output = NA_real_),
    "min_output"
  )
  testthat::expect_error(
    whep:::.technical_coefficients(z_ok, x_ok, min_output = Inf),
    "min_output"
  )
  testthat::expect_error(
    whep:::.footprint_a_min_output(z_ok, x_ok, 1e-8, "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.warn_residue_output_inputs(z_ok, x_ok, 1e-8, "{1+1}"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.warn_residue_output_inputs(z_ok, c(100, NA_real_), 1e-8, "nonzero"),
    "finite"
  )
  testthat::expect_error(
    whep:::.warn_residue_output_inputs(z_ok, x_ok, NA_real_, "traceable"),
    "output_tol"
  )
  testthat::expect_error(
    whep:::.warn_residue_output_inputs(z_ok, c(100), 1e-8, "traceable"),
    "must match"
  )
})

testthat::test_that(".technical_coefficients coalesces Tsparse duplicates", {
  z_trip <- methods::new(
    "dgTMatrix",
    i = c(0L, 0L),
    j = c(1L, 1L),
    x = c(-5, 10),
    Dim = c(2L, 2L)
  )
  a_mat <- testthat::expect_no_message(
    whep:::.technical_coefficients(z_trip, c(100, 100))
  )
  testthat::expect_equal(as.matrix(a_mat)[1L, 2L], 0.05, tolerance = 1e-12)
})

testthat::test_that("Leontief handles subnormal x_vec and z/x overflow", {
  # Subnormal x_vec where 1 / x_vec overflows to Inf and 0 * Inf would be NaN.
  l_sub0 <- suppressMessages(
    whep::compute_leontief_inverse(matrix(0, 2L, 2L), c(10, 1e-320))
  )
  testthat::expect_equal(l_sub0, diag(2L))

  # Subnormal z and x with finite ratio 0.5.
  a_sub <- whep:::.technical_coefficients(
    matrix(c(0, 0, 1e-320, 0), 2L, 2L),
    c(10, 2e-320)
  )
  testthat::expect_equal(as.matrix(a_sub)[1L, 2L], 0.5, tolerance = 1e-12)

  # Finite z and x whose ratio z / x overflows to Inf before capping.
  z_ovf_d <- matrix(c(0, 0, 1e300, 2e300), 2L, 2L)
  z_ovf_s <- Matrix::Matrix(z_ovf_d, sparse = TRUE)
  x_ovf <- c(100, 1e-20)

  testthat::expect_warning(
    a_ovf_d <- whep:::.technical_coefficients(z_ovf_d, x_ovf),
    "Capping"
  )
  testthat::expect_warning(
    a_ovf_s <- whep:::.technical_coefficients(z_ovf_s, x_ovf),
    "Capping"
  )
  testthat::expect_true(all(is.finite(as.matrix(a_ovf_d))))
  testthat::expect_equal(
    as.matrix(a_ovf_d)[, 2L],
    c(1 / 3, 2 / 3) * 0.999,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    as.matrix(a_ovf_s),
    as.matrix(a_ovf_d),
    tolerance = 1e-12
  )

  l_ovf <- suppressWarnings(suppressMessages(
    whep::compute_leontief_inverse(z_ovf_d, x_ovf)
  ))
  testthat::expect_true(all(is.finite(l_ovf)))
  testthat::expect_true(all(l_ovf >= 0))
})

testthat::test_that("compute_leontief_inverse aborts on singular I - A", {
  z_sing <- matrix(c(10, 0, 0, 0), 2L, 2L)
  z_sing_sp <- Matrix::Matrix(z_sing, sparse = TRUE)

  testthat::expect_error(
    suppressMessages(
      whep::compute_leontief_inverse(
        z_sing,
        c(10, 10),
        value_added_floor = 0
      )
    ),
    class = "whep_leontief_singular"
  )
  testthat::expect_error(
    suppressMessages(
      whep::compute_leontief_inverse(
        z_sing_sp,
        c(10, 10),
        value_added_floor = 0
      )
    ),
    class = "whep_leontief_singular"
  )
  testthat::expect_error(
    suppressWarnings(suppressMessages(
      whep::compute_leontief_inverse(
        z_sing,
        c(10, 10),
        value_added_floor = 1e-16
      )
    )),
    class = "whep_leontief_singular"
  )
})
