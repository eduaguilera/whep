#' Propagate input uncertainty through a footprint.
#'
#' @description
#' Monte Carlo propagation of extension uncertainty: perturb the
#' extension vector with multiplicative lognormal noise (so values
#' stay non-negative and the expected factor is one), re-run the
#' footprint for each draw, and summarise the spread of each output
#' cell. A point estimate with no interval is not a trustworthy
#' result; this turns one into a distribution.
#'
#' @param run_fn Function taking a perturbed extension vector and
#'   returning a footprint tibble with the grouping columns named
#'   in `options$by` plus a `value` column. Wrap
#'   [compute_footprint()] with the other arguments fixed.
#' @param extensions Numeric vector of base extensions per sector.
#' @param cov Coefficient of variation of the extensions: one
#'   number, or one per sector. Zero means no uncertainty.
#' @param options Named list overriding `n` (draws, default 200),
#'   `probs` (lower/median/upper quantiles), `by` (grouping
#'   columns) and `seed` (for reproducible draws). A `seed` is scoped
#'   to this call: the caller's `.Random.seed` is restored on exit, so
#'   drawing here does not reshuffle the surrounding session's RNG
#'   stream.
#'
#' @return A tibble with the `by` columns plus `mean`, `sd`, `cv`,
#'   `q_low`, `q_med` and `q_high` per output cell.
#'
#' @export
#'
#' @examples
#' run_fn <- function(ext) {
#'   tibble::tibble(
#'     target_area = 1L, target_item = 10L, value = sum(ext)
#'   )
#' }
#' propagate_fp_uncertainty(
#'   run_fn,
#'   extensions = c(60, 40),
#'   cov = 0.1,
#'   options = list(n = 100, seed = 1, by = c("target_area", "target_item"))
#' )
propagate_fp_uncertainty <- function(
  run_fn,
  extensions,
  cov = 0.1,
  options = list()
) {
  .validate_run_fn(run_fn)
  opt <- .uncertainty_options(options)
  .validate_probs(opt$probs)
  if (is.null(opt$seed)) {
    # Unseeded: consume the caller's stream, so repeated calls stay
    # independent draws rather than repeats of the same one.
    return(.propagate_draws(run_fn, extensions, cov, opt))
  }
  # Seeded: scope the seed to this call. A bare set.seed() leaves the
  # caller's `.Random.seed` overwritten, which CRAN policy forbids.
  # `withr::local_seed()` looks like the fix but is not: it defers a
  # restore that registers its `on.exit()` on the already-exited frame
  # that built it, so it never fires (checked against withr 3.0.2).
  withr::with_preserve_seed({
    set.seed(opt$seed)
    .propagate_draws(run_fn, extensions, cov, opt)
  })
}

#' Combine independent coefficient-of-variation components.
#'
#' @description
#' Aggregate several independent sources of relative uncertainty
#' into a single coefficient of variation by adding them in
#' quadrature. This is how per-indicator data-quality scores (for
#' example the reliability, completeness and representativeness
#' columns of a pedigree matrix) are turned into one CoV for
#' [propagate_fp_uncertainty()]. Supply the per-indicator
#' CoV values yourself from a sourced, citable pedigree table; no
#' uncertainty factors are hard-coded here.
#'
#' @param ... Numeric vectors of equal length, one per uncertainty
#'   source, or a single matrix/data frame with one column per
#'   source.
#'
#' @return A numeric vector of combined coefficients of variation.
#'
#' @export
#'
#' @examples
#' combine_cov(c(0.3, 0.1), c(0.4, 0.2))
combine_cov <- function(...) {
  args <- list(...)
  if (length(args) == 1 && (is.matrix(args[[1]]) || is.data.frame(args[[1]]))) {
    m <- as.matrix(args[[1]])
  } else {
    m <- do.call(cbind, args)
  }
  if (!is.numeric(m) || any(m < 0, na.rm = TRUE)) {
    cli::cli_abort("CoV components must be non-negative numbers.")
  }
  sqrt(rowSums(m^2))
}

#' Local sensitivity of a footprint to each extension.
#'
#' @description
#' One-at-a-time sensitivity analysis: nudge each sector's
#' extension by a small relative step and measure the elasticity of
#' the total footprint. High-elasticity sectors are where data
#' quality matters most and where a result is most fragile.
#'
#' @param run_fn Function taking an extension vector and returning a
#'   footprint tibble with a `value` column.
#' @param extensions Numeric vector of base extensions per sector.
#' @param options Named list overriding `delta` (relative step,
#'   default 0.05) and `which` (sector indices to test; default all
#'   non-zero extensions).
#'
#' @return A tibble with `sector` (index into `extensions`) and
#'   `elasticity`, ordered by descending absolute elasticity.
#'
#' @export
#'
#' @examples
#' run_fn <- function(ext) tibble::tibble(value = sum(ext))
#' footprint_sensitivity(run_fn, extensions = c(60, 40))
footprint_sensitivity <- function(run_fn, extensions, options = list()) {
  .validate_run_fn(run_fn)
  opt <- .sensitivity_options(options)
  base_eval <- .eval_total_output(run_fn, extensions)
  base <- base_eval$total
  restricted_src <- if (.has_restricted_access(extensions)) {
    extensions
  } else if (.has_restricted_access(base_eval$result)) {
    base_eval$result
  } else {
    NULL
  }
  test <- if (is.null(opt$which)) which(extensions != 0) else opt$which
  n_test <- length(test)
  elasticity <- numeric(n_test)
  for (j in seq_len(n_test)) {
    bumped <- extensions
    i <- test[[j]]
    bumped[i] <- bumped[i] * (1 + opt$delta)
    bumped_eval <- .eval_total_output(run_fn, bumped)
    if (
      is.null(restricted_src) &&
        .has_restricted_access(bumped_eval$result)
    ) {
      restricted_src <- bumped_eval$result
    }
    elasticity[j] <- .elasticity(base, bumped_eval$total, opt$delta)
  }
  out <- tibble::tibble(sector = test, elasticity = elasticity) |>
    dplyr::arrange(dplyr::desc(abs(.data$elasticity)))
  whep_carry_access(out, restricted_src)
}

# --- Helpers ---

.propagate_draws <- function(run_fn, extensions, cov, opt) {
  n_draw <- as.integer(opt$n)
  by <- opt$by
  factors <- .lognormal_factors(cov, length(extensions), n_draw)
  req_cols <- c(by, "value")

  key_tbl <- NULL
  mat <- NULL
  n_keys <- 0L
  mat_cap <- 0L
  has_rows <- logical(n_draw)
  template <- NULL
  restricted_src <- if (.has_restricted_access(extensions)) extensions else NULL

  for (k in seq_len(n_draw)) {
    result <- run_fn(extensions * factors[, k])
    if (is.null(restricted_src) && .has_restricted_access(result)) {
      restricted_src <- result
    }
    if (!is.data.frame(result) || !all(req_cols %in% names(result))) {
      .require_cols(result, req_cols, "run_fn output")
    }
    if (data.table::is.data.table(result)) {
      result <- tibble::new_tibble(
        .subset(result, seq_along(result)),
        nrow = nrow(result)
      ) |>
        whep_carry_access(result)
    }
    if (nrow(result) == 0L) {
      if (is.null(template)) {
        template <- result[by]
      }
      next
    }
    has_rows[k] <- TRUE
    vals <- as.numeric(result[["value"]])
    if (is.null(key_tbl)) {
      init <- .fep_init_draw_keys(result[by], vals)
      key_tbl <- init$key_tbl
      n_keys <- nrow(key_tbl)
      mat_cap <- n_keys
      mat <- matrix(0, nrow = mat_cap, ncol = n_draw)
      mat[, k] <- init$col_vals
    } else if (.fep_same_keys(result, key_tbl, by)) {
      mat[seq_len(n_keys), k] <- vals
    } else {
      mapped <- .fep_map_draw_keys(result[by], key_tbl, n_keys)
      if (mapped$n_new > 0L) {
        key_tbl <- mapped$key_tbl
        n_keys <- mapped$n_keys
        if (n_keys > mat_cap) {
          new_cap <- max(n_keys, as.integer(mat_cap * 1.5) + 16L)
          mat <- rbind(mat, matrix(0, nrow = new_cap - mat_cap, ncol = n_draw))
          mat_cap <- new_cap
        }
      }
      idx <- mapped$idx
      if (!anyDuplicated(idx)) {
        mat[idx, k] <- vals
      } else {
        agg <- rowsum.default(vals, idx, reorder = FALSE)
        mat[as.integer(rownames(agg)), k] <- agg[, 1L]
      }
    }
  }

  if (is.null(key_tbl)) {
    empty_keys <- if (is.null(template)) {
      tibble::as_tibble(stats::setNames(
        rep(list(logical()), length(by)),
        by
      ))
    } else {
      tibble::as_tibble(template)
    }
    out <- .fep_summarise_mat(empty_keys, matrix(numeric(), 0L, 0L), opt$probs)
    return(whep_carry_access(out, restricted_src))
  }
  if (n_keys < mat_cap) {
    mat <- mat[seq_len(n_keys), , drop = FALSE]
  }
  if (!all(has_rows)) {
    mat <- mat[, has_rows, drop = FALSE]
  }
  out <- .fep_summarise_mat(key_tbl, mat, opt$probs)
  whep_carry_access(out, restricted_src)
}

.fep_same_keys <- function(result, key_tbl, by) {
  if (nrow(result) != nrow(key_tbl)) {
    return(FALSE)
  }
  for (col in by) {
    if (!identical(result[[col]], key_tbl[[col]])) {
      return(FALSE)
    }
  }
  TRUE
}

.fep_init_draw_keys <- function(keys_df, vals) {
  gid <- vctrs::vec_group_id(keys_df)
  n_u <- attr(gid, "n")
  if (n_u == nrow(keys_df)) {
    return(list(key_tbl = tibble::as_tibble(keys_df), col_vals = vals))
  }
  first_idx <- match(seq_len(n_u), gid)
  key_tbl <- tibble::as_tibble(vctrs::vec_slice(keys_df, first_idx))
  agg <- rowsum.default(vals, gid, reorder = FALSE)
  col_vals <- numeric(n_u)
  col_vals[as.integer(rownames(agg))] <- agg[, 1L]
  list(key_tbl = key_tbl, col_vals = col_vals)
}

.fep_map_draw_keys <- function(keys_df, key_tbl, n_keys) {
  idx <- vctrs::vec_match(keys_df, key_tbl)
  n_new <- 0L
  if (anyNA(idx)) {
    miss <- is.na(idx)
    new_df <- vctrs::vec_slice(keys_df, miss)
    new_gid <- vctrs::vec_group_id(new_df)
    n_new <- attr(new_gid, "n")
    new_first <- match(seq_len(n_new), new_gid)
    key_tbl <- vctrs::vec_rbind(
      key_tbl,
      tibble::as_tibble(vctrs::vec_slice(new_df, new_first))
    )
    idx[miss] <- n_keys + new_gid
    n_keys <- n_keys + n_new
  }
  list(key_tbl = key_tbl, idx = idx, n_keys = n_keys, n_new = n_new)
}

.fep_mat_quantiles <- function(mat, probs) {
  n_row <- nrow(mat)
  n_col <- ncol(mat)
  if (n_row == 0L) {
    return(list(q_low = numeric(), q_med = numeric(), q_high = numeric()))
  }
  if (anyNA(mat)) {
    stats::quantile(NA_real_, probs[1L], names = FALSE)
  }
  if (n_col == 1L) {
    v <- as.numeric(mat[, 1L])
    return(list(q_low = v, q_med = v, q_high = v))
  }
  h <- 1 + (n_col - 1) * probs
  lo <- as.integer(floor(h))
  hi <- as.integer(ceiling(h))
  frac <- h - lo
  need <- sort(unique(c(lo, hi)))
  t_mat <- t(mat)
  q1 <- numeric(n_row)
  q2 <- numeric(n_row)
  q3 <- numeric(n_row)
  f1 <- frac[1L]
  f2 <- frac[2L]
  f3 <- frac[3L]
  lo1 <- lo[1L]
  hi1 <- hi[1L]
  lo2 <- lo[2L]
  hi2 <- hi[2L]
  lo3 <- lo[3L]
  hi3 <- hi[3L]
  for (j in seq_len(n_row)) {
    s <- sort.int(t_mat[, j], partial = need)
    q1[j] <- .fep_interp_q(s, lo1, hi1, f1)
    q2[j] <- .fep_interp_q(s, lo2, hi2, f2)
    q3[j] <- .fep_interp_q(s, lo3, hi3, f3)
  }
  list(q_low = q1, q_med = q2, q_high = q3)
}

.fep_interp_q <- function(s, lo, hi, f) {
  if (f == 0) {
    return(s[lo])
  }
  if (f == 1) {
    return(s[hi])
  }
  (1 - f) * s[lo] + f * s[hi]
}

.fep_summarise_mat <- function(key_tbl, mat, probs) {
  n_row <- nrow(key_tbl)
  if (n_row > 1L) {
    ord <- vctrs::vec_order(key_tbl)
    if (!identical(ord, seq_len(n_row))) {
      key_tbl <- vctrs::vec_slice(key_tbl, ord)
      mat <- mat[ord, , drop = FALSE]
    }
  }
  n_col <- ncol(mat)
  if (n_row == 0L) {
    m_vec <- numeric()
    sd_vec <- numeric()
    cv_vec <- numeric()
  } else {
    m_vec <- rowMeans(mat)
    # Two-pass compensated mean matching base R's mean.default() to <= 1 ULP.
    fin_m <- is.finite(m_vec)
    if (all(fin_m)) {
      m_vec <- m_vec + rowMeans(mat - m_vec)
    } else if (any(fin_m)) {
      m_vec[fin_m] <- m_vec[fin_m] +
        rowMeans(mat[fin_m, , drop = FALSE] - m_vec[fin_m])
    }
    sd_vec <- if (n_col <= 1L) {
      rep(NA_real_, n_row)
    } else {
      sqrt(rowSums((mat - m_vec)^2) / (n_col - 1))
    }
    cv_vec <- .safe_rel(sd_vec, m_vec)
  }
  qs <- .fep_mat_quantiles(mat, probs)
  out_cols <- c(
    as.list(key_tbl),
    list(
      mean = m_vec,
      sd = sd_vec,
      cv = cv_vec,
      q_low = qs$q_low,
      q_med = qs$q_med,
      q_high = qs$q_high
    )
  )
  tibble::new_tibble(out_cols, nrow = n_row)
}

.lognormal_factors <- function(cov, n_sector, n_draw) {
  if (!is.numeric(cov) || any(!is.finite(cov))) {
    cli::cli_abort(
      "{.arg cov} must be one finite non-negative number or one per sector."
    )
  }
  cov <- if (length(cov) == 1L) rep(cov, n_sector) else cov
  if (length(cov) != n_sector || any(cov < 0)) {
    cli::cli_abort(
      "{.arg cov} must be one finite non-negative number or one per sector."
    )
  }
  sdlog <- sqrt(log(1 + cov^2))
  meanlog <- -sdlog^2 / 2
  matrix(
    stats::rlnorm(n_sector * n_draw, meanlog, sdlog),
    nrow = n_sector,
    ncol = n_draw
  )
}

.eval_total_output <- function(run_fn, extensions) {
  result <- run_fn(extensions)
  if (!is.data.frame(result) || !rlang::has_name(result, "value")) {
    .require_cols(result, "value", "run_fn output")
  }
  list(total = sum(result$value), result = result)
}

.elasticity <- function(base, bumped, delta) {
  if (is.na(base) || base == 0) {
    return(NA_real_)
  }
  ((bumped - base) / base) / delta
}

.uncertainty_options <- function(options) {
  opt <- .merge_options(
    options,
    list(
      n = 200L,
      probs = c(0.025, 0.5, 0.975),
      by = c("target_area", "target_item"),
      seed = NULL
    )
  )
  .validate_n_draws(opt$n)
  opt
}

.sensitivity_options <- function(options) {
  opt <- .merge_options(options, list(delta = 0.05, which = NULL))
  .validate_delta(opt$delta)
  opt
}

.merge_options <- function(options, defaults) {
  if (
    !is.list(options) ||
      (length(options) > 0L && !rlang::is_named(options))
  ) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  unknown <- setdiff(names(options), names(defaults))
  if (length(unknown) > 0) {
    cli::cli_abort("Unknown option{?s}: {.field {unknown}}.")
  }
  utils::modifyList(defaults, options)
}

.validate_n_draws <- function(n) {
  ok <- is.numeric(n) &&
    length(n) == 1L &&
    !is.na(n) &&
    is.finite(n) &&
    n >= 1 &&
    n == trunc(n) &&
    n <= .Machine$integer.max
  if (!ok) {
    cli::cli_abort("{.field n} must be a positive whole number.")
  }
}

.validate_delta <- function(delta) {
  ok <- is.numeric(delta) &&
    length(delta) == 1L &&
    !is.na(delta) &&
    is.finite(delta) &&
    delta != 0
  if (!ok) {
    cli::cli_abort("{.field delta} must be a non-zero finite number.")
  }
}

.validate_run_fn <- function(run_fn) {
  if (!is.function(run_fn)) {
    cli::cli_abort("{.arg run_fn} must be a function.")
  }
}

# Checked before any draw is computed: `.fep_mat_quantiles()` indexes
# `probs[1:3]`, so a shorter vector only surfaces as an NA quantile after
# all `n` runs, and an unordered one silently yields `q_low > q_high`.
.validate_probs <- function(probs) {
  if (!rlang::is_bare_numeric(probs, n = 3) || anyNA(probs)) {
    cli::cli_abort(
      "{.field probs} must be three numbers: lower, median and upper."
    )
  }
  if (any(probs < 0 | probs > 1)) {
    cli::cli_abort("{.field probs} must lie within {.val {c(0, 1)}}.")
  }
  if (any(diff(probs) < 0)) {
    cli::cli_abort("{.field probs} must be in ascending order.")
  }
}
