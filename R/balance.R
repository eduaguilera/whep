#' Balance a matrix to target margins by RAS.
#'
#' @description
#' Reconcile a non-negative matrix to prescribed row and column sums
#' using the RAS (biproportional / iterative proportional fitting)
#' algorithm: alternately rescale rows then columns until both
#' margins are matched, preserving the matrix's structure (zero
#' pattern and relative magnitudes). The row and column targets must
#' have equal totals.
#'
#' Works on dense and sparse (`Matrix`) inputs, staying in the input
#' representation so it is efficient for both small dense tables and
#' large sparse input-output systems. (The same core also balances
#' the bilateral trade matrices.) For matrices with negative entries
#' the signed GRAS variant is needed and is not implemented here.
#'
#' @param x Non-negative matrix (dense or `Matrix`).
#' @param target_rows Desired row sums, length `nrow(x)`.
#' @param target_cols Desired column sums, length `ncol(x)`.
#' @param max_iter Maximum RAS iterations.
#' @param tol Convergence tolerance on the largest margin deviation,
#'   relative to the margin total (so it is scale-free).
#'
#' @return The balanced matrix, in the same representation as `x`
#'   (dense in, dense out; sparse in, sparse out).
#'
#' @export
#'
#' @examples
#' m <- matrix(c(1, 2, 3, 4), nrow = 2)
#' balance_ras(m, target_rows = c(10, 20), target_cols = c(12, 18))
balance_ras <- function(
  x,
  target_rows,
  target_cols,
  max_iter = 1000L,
  tol = 1e-9
) {
  .validate_ras_inputs(x, target_rows, target_cols, tol, max_iter)
  max_iter <- as.integer(max_iter)
  res <- .ras_iterate(
    x,
    target_rows,
    target_cols,
    max_iter,
    tol,
    relative = TRUE
  )
  if (!res$converged) {
    cli::cli_warn(
      "RAS did not converge in {max_iter} iterations; returning best estimate."
    )
  }
  res$m
}

#' Balance input-output flows so the footprint conserves.
#'
#' @description
#' RAS-balance an inter-industry flow matrix toward the product-balance
#' margin. The row target is intermediate use,
#' \eqn{u = X - \text{rowSums}(Y)}; the column target keeps the original
#' column composition, rescaled so its total matches \eqn{\sum u}.
#'
#' When the balanced system is productive (the spectral radius of
#' \eqn{A} is below 1), \eqn{(I - A) X = Y} holds and the footprint
#' conserves -- the case for the productive systems in the examples and
#' tests.
#'
#' Caveat for physical agriculture: livestock feed conversion makes
#' some columns of \eqn{A} sum well above 1 (many tonnes of feed per
#' tonne of product), so the balanced system is not productive.
#' Balancing to faithful margins does not remove that, and the traced
#' footprint then over-traces rather than conserving (on the real 2010
#' model, by about 15%). RAS therefore does not, on its own, fix the
#' grassland under-tracing; always verify with
#' [check_footprint_conservation()].
#'
#' Pass the result as `z_mat` to [compute_footprint()] with a large
#' `max_column_sum` (e.g. `1e12`) and `conserve_extensions = FALSE`.
#'
#' @param z_mat Inter-industry flow matrix (dense or `Matrix`).
#' @param x_vec Total output per sector.
#' @param y_mat Final demand vector, or matrix whose row sums give
#'   total final demand per product.
#' @param max_iter,tol Passed to [balance_ras()].
#'
#' @return The balanced flow matrix.
#'
#' @export
#'
#' @examples
#' z_mat <- matrix(c(1, 4, 2, 3), nrow = 2)
#' x_vec <- c(10, 10)
#' y_mat <- c(3, 3)
#' balance_io_flows(z_mat, x_vec, y_mat)
balance_io_flows <- function(
  z_mat,
  x_vec,
  y_mat,
  max_iter = 1000L,
  tol = 1e-6
) {
  .validate_io_flows(z_mat, x_vec, y_mat)
  z0 <- .clip_negative_flows(z_mat)
  y_total <- if (is.null(dim(y_mat))) {
    as.numeric(y_mat)
  } else {
    Matrix::rowSums(y_mat)
  }
  u <- pmax(x_vec - y_total, 0)
  col0 <- Matrix::colSums(z0)
  total_col <- sum(col0)
  v <- if (total_col > 0) col0 * (sum(u) / total_col) else rep(0, length(col0))
  balance_ras(z0, u, v, max_iter = max_iter, tol = tol)
}

# --- Shared RAS core (also used by .ipf_2d for bilateral trade) ---

# Alternately rescale rows then columns toward the targets. Operates
# in place on dense or sparse matrices; returns the matrix and whether
# it converged. Convergence is checked every few iterations to keep
# the per-iteration cost low on the large input-output matrix.
.ras_iterate <- function(
  m,
  target_rows,
  target_cols,
  max_iter = 1000L,
  tol = 1e-9,
  relative = FALSE
) {
  dn <- dimnames(m)
  sparse <- methods::is(m, "sparseMatrix")
  nr <- nrow(m)
  nc <- ncol(m)
  # Relative convergence (scaled by the margin total) is needed for the
  # large input-output matrix, whose margins span many orders of
  # magnitude; the trade path keeps the original absolute tolerance.
  err_scale <- if (relative) max(sum(target_rows), sum(target_cols), 1) else 1
  if (nr == 0L || nc == 0L) {
    row_err <- if (nr == 0L) 0 else max(abs(target_rows))
    col_err <- if (nc == 0L) 0 else max(abs(target_cols))
    converged <- row_err < tol * err_scale && col_err < tol * err_scale
    return(list(m = m, converged = converged))
  }
  converged <- FALSE
  for (i in seq_len(max_iter)) {
    rs <- Matrix::rowSums(m)
    m <- .ras_scale_rows(m, .ras_ratio(target_rows, rs), sparse)
    cs <- Matrix::colSums(m)
    m <- .ras_scale_cols(m, .ras_ratio(target_cols, cs), sparse, nr)
    # Checking every 5th iteration keeps the per-iteration cost down on the
    # large IO matrix, but skipping the check on `max_iter` itself when
    # `max_iter` is not a multiple of 5 meant a matrix that had genuinely
    # converged by the last iteration was never recognised as such, and
    # `balance_ras()` warned "did not converge" regardless (whep#172).
    if (
      (i %% 5L == 0L || i == max_iter) &&
        max(abs(Matrix::rowSums(m) - target_rows)) < tol * err_scale &&
        max(abs(Matrix::colSums(m) - target_cols)) < tol * err_scale
    ) {
      converged <- TRUE
      break
    }
  }
  if (!is.null(dn)) {
    dimnames(m) <- dn
  }
  list(m = m, converged = converged)
}

.ras_ratio <- function(target, current) {
  ratio <- rep(1, length(current))
  pos <- current > 0
  ratio[pos] <- target[pos] / current[pos]
  ratio
}

.ras_scale_rows <- function(m, r, sparse) {
  if (sparse) Matrix::Diagonal(x = r) %*% m else m * r
}

.ras_scale_cols <- function(m, s, sparse, nr) {
  if (sparse) m %*% Matrix::Diagonal(x = s) else m * rep(s, each = nr)
}

.clip_negative_flows <- function(z0) {
  if (methods::is(z0, "diagonalMatrix")) {
    if (identical(z0@diag, "N") && any(z0@x < 0)) {
      z0@x[z0@x < 0] <- 0
    }
    return(z0)
  }
  if (any(z0 < 0)) {
    z0[z0 < 0] <- 0
  }
  z0
}

# --- Validation ---

.matrix_has_nonfinite <- function(x) {
  if (methods::is(x, "Matrix")) {
    if (methods::.hasSlot(x, "x")) {
      return(any(!is.finite(x@x)))
    }
    return(FALSE)
  }
  any(!is.finite(x))
}

.check_numeric_matrix <- function(x, arg) {
  if (!is.matrix(x) && !methods::is(x, "Matrix")) {
    cli::cli_abort("{.arg {arg}} must be a matrix.")
  }
  is_num <- (is.matrix(x) && is.numeric(x)) || methods::is(x, "dMatrix")
  if (!is_num) {
    cli::cli_abort("{.arg {arg}} must be a numeric matrix.")
  }
  if (anyNA(x)) {
    cli::cli_abort("{.arg {arg}} must not contain missing values.")
  }
  if (.matrix_has_nonfinite(x)) {
    cli::cli_abort("{.arg {arg}} must contain only finite values.")
  }
  invisible(x)
}

.validate_ras_inputs <- function(
  x,
  target_rows,
  target_cols,
  tol,
  max_iter = 1000L
) {
  .check_numeric_matrix(x, "x")
  if (any(x < 0)) {
    cli::cli_abort(
      "{.arg x} must be non-negative (use GRAS for signed matrices)."
    )
  }
  ok_tol <- is.numeric(tol) &&
    length(tol) == 1L &&
    is.finite(tol) &&
    tol > 0
  if (!ok_tol) {
    cli::cli_abort("{.arg tol} must be a single finite positive number.")
  }
  ok_iter <- is.numeric(max_iter) &&
    length(max_iter) == 1L &&
    is.finite(max_iter) &&
    max_iter >= 1 &&
    max_iter == trunc(max_iter) &&
    max_iter <= .Machine$integer.max
  if (!ok_iter) {
    cli::cli_abort("{.arg max_iter} must be a single finite positive integer.")
  }
  if (!is.numeric(target_rows) || !is.numeric(target_cols)) {
    cli::cli_abort("Targets must be numeric.")
  }
  if (length(target_rows) != nrow(x) || length(target_cols) != ncol(x)) {
    cli::cli_abort("Target lengths must match {.arg x} dimensions.")
  }
  if (anyNA(target_rows) || any(!is.finite(target_rows))) {
    cli::cli_abort("{.arg target_rows} must contain only finite values.")
  }
  if (anyNA(target_cols) || any(!is.finite(target_cols))) {
    cli::cli_abort("{.arg target_cols} must contain only finite values.")
  }
  if (any(target_rows < 0) || any(target_cols < 0)) {
    cli::cli_abort("Targets must be non-negative.")
  }
  rt <- sum(target_rows)
  ct <- sum(target_cols)
  if (abs(rt - ct) > tol * max(rt, ct, 1)) {
    cli::cli_abort(
      "Target row total ({signif(rt, 6)}) must equal column total
      ({signif(ct, 6)})."
    )
  }
  invisible(NULL)
}

.validate_io_flows <- function(z_mat, x_vec, y_mat) {
  .check_numeric_matrix(z_mat, "z_mat")
  if (!is.numeric(x_vec) || !is.null(dim(x_vec))) {
    cli::cli_abort("{.arg x_vec} must be a numeric vector.")
  }
  if (anyNA(x_vec) || any(!is.finite(x_vec))) {
    cli::cli_abort("{.arg x_vec} must contain only finite values.")
  }
  n <- length(x_vec)
  if (nrow(z_mat) != n || ncol(z_mat) != n) {
    cli::cli_abort("{.arg z_mat} must be square matching {.arg x_vec}.")
  }
  if (is.null(dim(y_mat))) {
    if (!is.numeric(y_mat)) {
      cli::cli_abort("{.arg y_mat} must be numeric.")
    }
    if (anyNA(y_mat) || any(!is.finite(y_mat))) {
      cli::cli_abort("{.arg y_mat} must contain only finite values.")
    }
    y_rows <- length(y_mat)
  } else {
    if (length(dim(y_mat)) != 2L) {
      cli::cli_abort("{.arg y_mat} must be a vector or 2D matrix.")
    }
    .check_numeric_matrix(y_mat, "y_mat")
    y_rows <- nrow(y_mat)
  }
  if (y_rows != n) {
    cli::cli_abort("{.arg y_mat} must have {n} rows to match {.arg x_vec}.")
  }
}
