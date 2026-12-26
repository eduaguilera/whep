testthat::test_that("balance_ras hits the target margins", {
  m <- matrix(c(1, 2, 3, 4), nrow = 2)
  b <- whep::balance_ras(m, target_rows = c(10, 20), target_cols = c(12, 18))

  testthat::expect_equal(rowSums(b), c(10, 20), tolerance = 1e-6)
  testthat::expect_equal(colSums(b), c(12, 18), tolerance = 1e-6)
  # zero pattern preserved (no structural fill)
  testthat::expect_true(all((b == 0) == (m == 0)))
})

testthat::test_that("balance_ras validates inputs", {
  testthat::expect_error(
    whep::balance_ras(matrix(c(-1, 2, 3, 4), 2), c(1, 1), c(1, 1)),
    "non-negative"
  )
  testthat::expect_error(
    whep::balance_ras(matrix(1:4, 2), c(1, 1, 1), c(1, 1)),
    "dimensions"
  )
  testthat::expect_error(
    whep::balance_ras(matrix(1:4, 2), c(10, 20), c(1, 1)),
    "must equal"
  )
})

testthat::test_that("balance_ras rejects NA cells instead of silently
  propagating NaN", {
  m <- matrix(c(5, NA, 0, 5), nrow = 2)
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5)),
    "missing values"
  )
})

testthat::test_that("balance_ras detects convergence on the last iteration
  even when max_iter is not a multiple of 5", {
  # already exactly at the target margins: converges on iteration 1
  m <- matrix(c(5, 0, 0, 5), nrow = 2)
  testthat::expect_no_warning(
    whep::balance_ras(
      m,
      target_rows = c(5, 5),
      target_cols = c(5, 5),
      max_iter = 3L
    )
  )
})

testthat::test_that("balance_ras warns when it cannot converge", {
  # a structural zero row with a positive target can never be filled
  m <- matrix(c(0, 0, 1, 1), nrow = 2)
  testthat::expect_warning(
    whep::balance_ras(m, c(5, 5), c(5, 5), max_iter = 50L),
    "did not converge"
  )
})

testthat::test_that("balance_io_flows yields a conserving system", {
  # connected (fully positive) flows so the margins are feasible
  z_mat <- matrix(c(1, 4, 2, 3), nrow = 2)
  x_vec <- c(10, 10)
  y_mat <- c(3, 3)
  zb <- whep::balance_io_flows(z_mat, x_vec, y_mat)

  # row balance: intermediate use equals output minus final demand
  testthat::expect_equal(rowSums(zb), x_vec - y_mat, tolerance = 1e-6)
  # conservation identity: (I - A) x == y, so the footprint conserves
  a_mat <- zb %*% diag(1 / x_vec)
  testthat::expect_equal(
    as.numeric((diag(2) - a_mat) %*% x_vec),
    y_mat,
    tolerance = 1e-6
  )
})

testthat::test_that("balance_io_flows accepts a final-demand matrix", {
  z_mat <- matrix(c(1, 4, 2, 3), nrow = 2)
  x_vec <- c(10, 10)
  y_mat <- matrix(c(1, 2, 2, 1), nrow = 2) # row sums c(3, 3)
  zb <- whep::balance_io_flows(z_mat, x_vec, y_mat)

  testthat::expect_equal(rowSums(zb), x_vec - c(3, 3), tolerance = 1e-6)
})

testthat::test_that("sparse Matrix preserves dimnames in RAS helpers", {
  dn <- list(c("s1", "s2"), c("s1", "s2"))
  ms <- Matrix::Matrix(c(1, 2, 3, 4), nrow = 2, sparse = TRUE, dimnames = dn)
  bs <- whep::balance_ras(ms, target_rows = c(10, 20), target_cols = c(12, 18))
  testthat::expect_identical(dimnames(bs), dn)
  testthat::expect_equal(
    unname(Matrix::rowSums(bs)),
    c(10, 20),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    unname(Matrix::colSums(bs)),
    c(12, 18),
    tolerance = 1e-6
  )

  zs <- Matrix::Matrix(c(1, 4, 2, 3), nrow = 2, sparse = TRUE, dimnames = dn)
  zb <- whep::balance_io_flows(zs, c(10, 10), c(3, 3))
  testthat::expect_identical(dimnames(zb), dn)
})

testthat::test_that("zero-dimension matrices balance with no warnings", {
  m00 <- matrix(numeric(0), nrow = 0L, ncol = 0L)
  testthat::expect_no_warning(
    res00 <- whep::balance_ras(m00, numeric(0), numeric(0))
  )
  testthat::expect_equal(dim(res00), c(0L, 0L))

  m02 <- matrix(numeric(0), nrow = 0L, ncol = 2L)
  testthat::expect_no_warning(
    res02 <- whep::balance_ras(m02, numeric(0), c(0, 0))
  )
  testthat::expect_equal(dim(res02), c(0L, 2L))

  ms00 <- Matrix::Matrix(numeric(0), nrow = 0L, ncol = 0L, sparse = TRUE)
  testthat::expect_no_warning(
    res_sp00 <- whep::balance_ras(ms00, numeric(0), numeric(0))
  )
  testthat::expect_equal(dim(res_sp00), c(0L, 0L))

  testthat::expect_no_warning(
    io00 <- whep::balance_io_flows(m00, numeric(0), numeric(0))
  )
  testthat::expect_equal(dim(io00), c(0L, 0L))
})

testthat::test_that("balance_ras rejects Inf, bad types, bad tol/iter", {
  m <- matrix(c(1, 2, 3, 4), nrow = 2)
  testthat::expect_error(
    whep::balance_ras(matrix(c(Inf, 1, 1, 1), 2), c(5, 5), c(5, 5)),
    "finite"
  )
  testthat::expect_error(
    whep::balance_ras(
      Matrix::Matrix(c(Inf, 1, 1, 1), 2, 2, sparse = TRUE),
      c(5, 5),
      c(5, 5)
    ),
    "finite"
  )
  testthat::expect_error(
    whep::balance_ras(matrix(c("1", "2", "3", "4"), 2), c(5, 5), c(5, 5)),
    "numeric"
  )
  testthat::expect_error(
    whep::balance_ras(matrix(TRUE, 2, 2), c(5, 5), c(5, 5)),
    "numeric"
  )
  testthat::expect_error(
    whep::balance_ras(
      Matrix::Matrix(TRUE, 2, 2, sparse = TRUE),
      c(5, 5),
      c(5, 5)
    ),
    "numeric"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, NA), c(5, 5)),
    "target_rows|finite|missing"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(Inf, 5)),
    "target_cols|finite"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), tol = NA_real_),
    "tol"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), tol = 0),
    "tol"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), tol = -1),
    "tol"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), max_iter = 0L),
    "max_iter"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), max_iter = NA_integer_),
    "max_iter"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), max_iter = 1.5),
    "max_iter"
  )
})

testthat::test_that("balance_io_flows validates inputs and clips ddi", {
  z <- matrix(c(1, 4, 2, 3), nrow = 2)
  testthat::expect_error(
    whep::balance_io_flows(matrix(c(1, NA, 2, 3), 2), c(10, 10), c(3, 3)),
    "z_mat|missing|finite"
  )
  testthat::expect_error(
    whep::balance_io_flows(matrix(c(1, Inf, 2, 3), 2), c(10, 10), c(3, 3)),
    "z_mat|finite"
  )
  testthat::expect_error(
    whep::balance_io_flows(z, c(10, NA), c(3, 3)),
    "x_vec|missing|finite"
  )
  testthat::expect_error(
    whep::balance_io_flows(z, c(10, 10), c(3, Inf)),
    "y_mat|finite"
  )
  testthat::expect_error(
    whep::balance_io_flows(z, c(10, 10), array(1, dim = c(2, 2, 2))),
    "y_mat"
  )

  # Diagonal Matrix with negative entry clips cleanly without Matrix[<- error.
  z_diag <- Matrix::Diagonal(2, x = c(-1, 2))
  zb_diag <- whep::balance_io_flows(z_diag, c(3, 10), c(3, 3))
  testthat::expect_equal(Matrix::rowSums(zb_diag), c(0, 7), tolerance = 1e-6)
  testthat::expect_equal(Matrix::colSums(zb_diag), c(0, 7), tolerance = 1e-6)
})
