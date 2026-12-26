#' Compute Leontief inverse.
#'
#' @description
#' Compute the Leontief inverse matrix from intermediate flows
#' and total output. The Leontief inverse captures both direct
#' and indirect requirements across the entire supply chain,
#' enabling footprint tracing.
#'
#' The technical coefficients matrix is computed as
#' \eqn{A_{ij} = Z_{ij} / X_j}, representing the input of
#' sector \eqn{i} needed per unit of output from sector \eqn{j}.
#' Column sums of A are capped using `max_column_sum` to avoid singular
#' systems from inconsistent supply-use data. By default this uses
#' `1 - value_added_floor`, preserving the previous conservative behavior
#' for explicit Leontief inverses. The Leontief inverse is then
#' \eqn{L = (I - A)^{-1}}.
#'
#' For large systems (thousands of sectors) this function is not
#' usable: the dense L matrix requires \eqn{n^2 \times 8} bytes
#' of memory (e.g. ~4.8 GiB for n = 25 000). Use
#' [compute_footprint()] directly with `z_mat` and `x_vec`
#' instead, which solves \eqn{(I - A) x = Y} without ever
#' materialising L.
#'
#' Accepts both dense and sparse (Matrix package) inputs.
#'
#' @param z_mat Square numeric matrix of inter-industry flows.
#'   Entry \eqn{Z_{ij}} is the flow from sector \eqn{i} to
#'   sector \eqn{j}. Can be dense or sparse.
#' @param x_vec Numeric vector of total output per sector. Must
#'   have the same length as `nrow(z_mat)`.
#' @param max_n Maximum system size before aborting. Defaults to
#'   5000. Set higher at your own risk of memory exhaustion.
#' @param value_added_floor Minimum share of each sector's output that
#'   is treated as non-intermediate leakage when constructing A if
#'   `max_column_sum` is left at its default.
#' @param max_column_sum Maximum allowed column sum in A. Columns above this
#'   value are rescaled. Defaults to `1 - value_added_floor`.
#'
#' @return The Leontief inverse matrix \eqn{L}. Negative
#'   values are set to zero. Returns a dense matrix.
#'
#' @export
#'
#' @examples
#' z_mat <- matrix(c(0, 5, 10, 0), nrow = 2)
#' x_vec <- c(100, 200)
#' compute_leontief_inverse(z_mat, x_vec)
compute_leontief_inverse <- function(
  z_mat,
  x_vec,
  max_n = 5000,
  value_added_floor = 1e-3,
  max_column_sum = 1 - value_added_floor
) {
  .validate_leontief_inputs(
    z_mat,
    x_vec,
    value_added_floor,
    max_column_sum
  )
  .validate_leontief_scalar(max_n, "max_n", allow_inf = TRUE, min_val = 0)
  n <- nrow(z_mat)

  if (n == 0L) {
    dn <- dimnames(z_mat)
    if (!is.null(dn) && is.null(dn[[1L]]) && is.null(dn[[2L]])) {
      dn <- NULL
    }
    return(matrix(numeric(0), nrow = 0L, ncol = 0L, dimnames = dn))
  }

  if (n > max_n) {
    gb <- round(n^2 * 8 / 1e9, 1)
    cli::cli_abort(c(
      "System too large to invert explicitly (n = {n}).",
      "i" = "The dense L matrix would require ~{gb} GiB.",
      "i" = "Use {.fn compute_footprint} with {.arg z_mat}
        and {.arg x_vec} instead: it solves
        {.code (I - A) x = Y} without forming L.",
      "i" = "Override with {.code max_n = {n}} only if you
        have sufficient memory."
    ))
  }

  cli::cli_inform(
    "Computing Leontief inverse ({n}x{n} matrix)..."
  )
  a_mat <- .technical_coefficients(
    z_mat,
    x_vec,
    value_added_floor = value_added_floor,
    max_column_sum = max_column_sum
  )

  cli::cli_inform("  Inverting (I - A)...")
  i_minus_a <- Matrix::Diagonal(n) - a_mat
  l_inv <- .invert_i_minus_a(i_minus_a)

  n_neg <- sum(l_inv < 0)
  if (n_neg > 0) {
    cli::cli_inform(
      "  Zeroing {n_neg} negative entr{?y/ies} in L."
    )
  }
  l_inv[l_inv < 0] <- 0

  cli::cli_alert_success("Leontief inverse computed.")
  l_inv
}

# `min_output` is the traceability threshold (issue whep#1110). `NULL` divides
# by every non-zero output, which is what `compute_leontief_inverse()` and
# `a_denominator = "nonzero"` do. A number gives every column with
# `x_vec <= min_output` a zero A column, the same rule the extension
# intensities and the conservation check apply to that output.
.technical_coefficients <- function(
  z_mat,
  x_vec,
  value_added_floor = 1e-3,
  max_column_sum = 1 - value_added_floor,
  min_output = NULL
) {
  .validate_leontief_inputs(
    z_mat,
    x_vec,
    value_added_floor,
    max_column_sum
  )
  if (!is.null(min_output)) {
    .validate_leontief_scalar(min_output, "min_output")
  }
  if (methods::is(z_mat, "TsparseMatrix")) {
    z_mat <- methods::as(z_mat, "CsparseMatrix")
  }
  untraceable <- if (is.null(min_output)) {
    x_vec == 0
  } else {
    x_vec <= min_output
  }
  x_inv <- numeric(length(x_vec))
  active <- !untraceable
  x_inv[active] <- 1 / x_vec[active]
  ovf_inv <- active & !is.finite(x_inv)
  if (any(ovf_inv)) {
    x_inv[ovf_inv] <- 0
  }
  a_mat <- z_mat %*% Matrix::Diagonal(x = x_inv)
  # Zero negative entries in A (FABIO convention): these arise
  # from data inconsistencies and would distort the inverse.
  if (methods::is(a_mat, "sparseMatrix")) {
    neg_count <- sum(a_mat@x < 0)
    if (neg_count > 0) {
      cli::cli_inform(
        "  Zeroing {neg_count} negative entr{?y/ies} in A."
      )
      a_mat@x <- pmax(a_mat@x, 0)
    }
  } else {
    neg_count <- sum(a_mat < 0)
    if (neg_count > 0) {
      cli::cli_inform(
        "  Zeroing {neg_count} negative entr{?y/ies} in A."
      )
      a_mat[a_mat < 0] <- 0
    }
  }
  col_sums <- Matrix::colSums(a_mat)
  ovf_cols <- ovf_inv | !is.finite(col_sums)
  capped_idx <- integer(0)
  if (any(ovf_cols)) {
    ovf_res <- .cap_overflow_columns(
      a_mat,
      z_mat,
      x_vec,
      which(ovf_cols),
      max_column_sum
    )
    a_mat <- ovf_res$a_mat
    capped_idx <- ovf_res$capped_idx
    col_sums <- Matrix::colSums(a_mat)
  }
  over <- col_sums > max_column_sum
  if (length(capped_idx) > 0L) {
    over[capped_idx] <- FALSE
  }
  n_over <- sum(over) + length(capped_idx)
  if (n_over > 0L) {
    max_lbl <- signif(max_column_sum, 6)
    cli::cli_warn(
      "  Capping {n_over} column{?s} of A with sum > {max_lbl}."
    )
  }
  if (any(over)) {
    scale <- rep(1, length(col_sums))
    pos_over <- over & col_sums > 0
    scale[pos_over] <- max_column_sum / col_sums[pos_over]
    a_mat <- a_mat %*% Matrix::Diagonal(x = scale)
  }
  a_mat
}

.invert_i_minus_a <- function(i_minus_a) {
  l_inv <- tryCatch(
    as.matrix(solve(i_minus_a)),
    error = function(err) {
      cli::cli_abort(
        c(
          "Cannot invert {.code I - A}: system is singular or ill-conditioned.",
          "i" = "Ensure {.arg max_column_sum} < 1 or
            {.arg value_added_floor} > 0."
        ),
        parent = err,
        class = "whep_leontief_singular"
      )
    }
  )
  if (!all(is.finite(l_inv))) {
    cli::cli_abort(
      c(
        "Inverting {.code I - A} produced non-finite entries.",
        "i" = "Ensure {.arg max_column_sum} < 1 or
          {.arg value_added_floor} > 0."
      ),
      class = "whep_leontief_singular"
    )
  }
  l_inv
}

.cap_overflow_columns <- function(
  a_mat,
  z_mat,
  x_vec,
  cols,
  max_column_sum
) {
  if (methods::is(a_mat, "diagonalMatrix")) {
    a_mat <- methods::as(a_mat, "CsparseMatrix")
  }
  capped_idx <- integer(0)
  for (j in cols) {
    z_col <- as.numeric(z_mat[, j])
    z_pos <- pmax(if (x_vec[j] > 0) z_col else -z_col, 0)
    if (all(z_pos == 0)) {
      a_col <- numeric(length(z_col))
    } else {
      scale_max <- max(max(z_pos), abs(x_vec[j]))
      z_sc <- z_pos / scale_max
      x_sc <- abs(x_vec[j]) / scale_max
      cand <- if (x_sc > 0) z_sc / x_sc else rep(Inf, length(z_sc))
      cand_sum <- sum(cand)
      if (
        all(is.finite(cand)) &&
          is.finite(cand_sum) &&
          cand_sum <= max_column_sum
      ) {
        a_col <- cand
      } else {
        a_col <- (z_sc / sum(z_sc)) * max_column_sum
        capped_idx <- c(capped_idx, j)
      }
    }
    a_mat[, j] <- a_col
  }
  list(a_mat = a_mat, capped_idx = capped_idx)
}

.validate_leontief_inputs <- function(
  z_mat,
  x_vec,
  value_added_floor,
  max_column_sum
) {
  .validate_leontief_matrix(z_mat, x_vec)
  .validate_value_added_floor(value_added_floor)
  .validate_max_column_sum(max_column_sum)
}

.validate_leontief_matrix <- function(z_mat, x_vec) {
  is_s4 <- methods::is(z_mat, "Matrix")
  if (!is_s4 && !is.matrix(z_mat)) {
    cli::cli_abort("{.arg z_mat} must be a matrix.")
  }
  if (
    (is_s4 && !methods::is(z_mat, "dMatrix")) ||
      (!is_s4 && !is.numeric(z_mat))
  ) {
    cli::cli_abort("{.arg z_mat} must be numeric.")
  }
  if (nrow(z_mat) != ncol(z_mat)) {
    cli::cli_abort(
      "{.arg z_mat} must be a square matrix."
    )
  }
  if (!is.numeric(x_vec)) {
    cli::cli_abort("{.arg x_vec} must be numeric.")
  }
  if (length(x_vec) != nrow(z_mat)) {
    cli::cli_abort(
      "{.arg x_vec} length ({length(x_vec)}) must match
      {.arg z_mat} dimensions ({nrow(z_mat)})."
    )
  }
  z_finite <- if (is_s4) {
    !methods::.hasSlot(z_mat, "x") || all(is.finite(z_mat@x))
  } else {
    all(is.finite(z_mat))
  }
  if (!z_finite) {
    cli::cli_abort("{.arg z_mat} must contain only finite values.")
  }
  if (!all(is.finite(x_vec))) {
    cli::cli_abort("{.arg x_vec} must contain only finite values.")
  }
  invisible(TRUE)
}

.validate_leontief_scalar <- function(
  val,
  arg,
  allow_inf = FALSE,
  min_val = NULL
) {
  bad <- !is.numeric(val) ||
    length(val) != 1L ||
    is.na(val) ||
    (!allow_inf && !is.finite(val)) ||
    (!is.null(min_val) && val < min_val)
  if (bad) {
    cli::cli_abort("{.arg {arg}} must be a single valid numeric value.")
  }
  invisible(TRUE)
}

.validate_value_added_floor <- function(value_added_floor) {
  if (
    !is.numeric(value_added_floor) ||
      length(value_added_floor) != 1 ||
      is.na(value_added_floor) ||
      !is.finite(value_added_floor) ||
      value_added_floor < 0 ||
      value_added_floor >= 1
  ) {
    cli::cli_abort(
      "{.arg value_added_floor} must be one finite number in [0, 1)."
    )
  }
}

.validate_max_column_sum <- function(max_column_sum) {
  if (
    !is.numeric(max_column_sum) ||
      length(max_column_sum) != 1 ||
      is.na(max_column_sum) ||
      !is.finite(max_column_sum) ||
      max_column_sum <= 0
  ) {
    cli::cli_abort(
      "{.arg max_column_sum} must be one finite positive number."
    )
  }
}

# Issue whep#1110. Resolve the footprint engine's A denominator rule to the
# `min_output` of `.technical_coefficients()`, and say loudly when the rule
# matters: a column whose output is residue (`0 != x_vec <= output_tol`) but
# which still receives intermediate inputs. "traceable" zeroes that column,
# so the upstream pressure in those inputs is not traced (an under-trace that
# `check_footprint_conservation()` reports). "nonzero" divides the inputs by
# the residue, inflating the column up to `max_column_sum` (an over-trace
# that `conserve_extensions` then scales down without a word). Neither
# outcome is silent.
.footprint_a_min_output <- function(z_mat, x_vec, output_tol, a_denominator) {
  a_denominator <- rlang::arg_match(a_denominator, c("traceable", "nonzero"))
  .warn_residue_output_inputs(z_mat, x_vec, output_tol, a_denominator)
  if (a_denominator == "traceable") output_tol else NULL
}

.warn_residue_output_inputs <- function(
  z_mat,
  x_vec,
  output_tol,
  a_denominator
) {
  a_denominator <- rlang::arg_match(a_denominator, c("traceable", "nonzero"))
  .validate_leontief_matrix(z_mat, x_vec)
  .validate_leontief_scalar(output_tol, "output_tol", min_val = 0)
  residue <- x_vec != 0 & x_vec <= output_tol
  if (!any(residue)) {
    return(invisible(0L))
  }
  inputs <- Matrix::colSums(abs(z_mat))
  n_hit <- sum(residue & inputs > 0)
  if (n_hit == 0L) {
    return(invisible(0L))
  }
  input_total <- signif(sum(inputs[residue]), 4)
  consequence <- if (a_denominator == "traceable") {
    "Their A columns are zeroed, so the upstream pressure in those inputs is
      not traced to final demand (an under-trace)."
  } else {
    "Their A columns divide those inputs by the residue output, inflated up
      to {.arg max_column_sum} (an over-trace)."
  }
  cli::cli_warn(
    c(
      "!" = "{n_hit} sector{?s} with output <= {.arg output_tol} still
        receive{?s/} intermediate inputs (total {input_total}).",
      "i" = consequence,
      "i" = "Rule: {.code a_denominator = \"{a_denominator}\"}. Quantify
        the effect with {.fn check_footprint_conservation}."
    ),
    class = "whep_residue_output_inputs"
  )
  invisible(n_hit)
}
