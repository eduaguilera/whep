#' Return default derived-vintage source correlations for precision pooling
#'
#' @description
#' Returns a curated sensitivity table of assumed pairwise error correlations
#' (`rho`) among derived FAOSTAT Food Balance Sheet (FBS) vintages that share
#' underlying country reporting or deterministic scaling and rebasing steps
#' (`eduaguilera/whep#1773`, Decision J4).
#'
#' Every `rho` entry is an explicit **assumed sensitivity parameter**, not an
#' empirically estimated correlation. Pass this table (or a custom override via
#' `rho`) to [pool_sources_precision()], [consolidate_sources()], or
#' [diagnose_precision_pooling()] to quantify how accounting for derived-source
#' dependence changes pooled point estimates and posterior log standard
#' deviations.
#'
#' @details
#' The 5-source FAOSTAT FBS family (`FAOSTAT_FBS_New`,
#' `FAOSTAT_FBS_New_rebased`, `FAOSTAT_FBS_Old`, `FAOSTAT_FBS_Old_scaled`,
#' `FAOSTAT_FBS_Old_rebased`) is parameterized as a two-block hierarchical
#' correlation structure so the implied 5 x 5 correlation matrix is strictly
#' positive definite:
#'
#' - Cross-vintage pairs linking old and new FBS vintages (for example
#'   `FAOSTAT_FBS_Old_rebased` vs `FAOSTAT_FBS_New`) default to `rho = 0.5`.
#' - Within-vintage transform pairs linking a vintage to its scaled or rebased
#'   derivative (for example `FAOSTAT_FBS_New_rebased` vs `FAOSTAT_FBS_New`)
#'   default to `rho = 0.8`.
#'
#' With cross-vintage `rho_c = 0.5` and within-vintage `rho_w = 0.8`, the
#' minimum eigenvalue of the 5 x 5 block correlation matrix is
#' `1 - rho_w = 0.20 > 0`. Passing a scalar `rho` in `[0, 0.99]` overrides all
#' pairs uniformly, yielding an equicorrelated positive-definite block with
#' minimum eigenvalue `1 - rho >= 0.01`.
#'
#' @param rho Optional single finite numeric correlation in `[0, 0.99]`. When
#'   `NULL` (default), returns the hierarchical sensitivity defaults (`0.5`
#'   cross-vintage, `0.8` within-vintage transforms). When supplied, sets every
#'   pair's `rho` to that scalar for sensitivity sweeps.
#'
#' @return A tibble with columns `source_a` (character), `source_b`
#'   (character), `rho` (numeric), `relationship` (character), and `basis`
#'   (character).
#'
#' @export
#'
#' @examples
#' default_source_correlations()
#' default_source_correlations(rho = 0.8)
default_source_correlations <- function(rho = NULL) {
  basis_note <- paste0(
    "assumed, sensitivity parameter ",
    "(Decision J4; not empirically estimated)"
  )
  tbl <- tibble::tribble(
    ~source_a,                 ~source_b,                 ~rho, ~relationship,
    "FAOSTAT_FBS_Old_rebased", "FAOSTAT_FBS_New",         0.5,  "cross_vintage_fbs",
    "FAOSTAT_FBS_Old_rebased", "FAOSTAT_FBS_New_rebased", 0.5,  "cross_vintage_fbs",
    "FAOSTAT_FBS_Old_scaled",  "FAOSTAT_FBS_New",         0.5,  "cross_vintage_fbs",
    "FAOSTAT_FBS_Old_scaled",  "FAOSTAT_FBS_New_rebased", 0.5,  "cross_vintage_fbs",
    "FAOSTAT_FBS_Old",         "FAOSTAT_FBS_New",         0.5,  "cross_vintage_fbs",
    "FAOSTAT_FBS_Old",         "FAOSTAT_FBS_New_rebased", 0.5,  "cross_vintage_fbs",
    "FAOSTAT_FBS_New_rebased", "FAOSTAT_FBS_New",         0.8,  "within_vintage_transform",
    "FAOSTAT_FBS_Old_rebased", "FAOSTAT_FBS_Old_scaled",  0.8,  "within_vintage_transform",
    "FAOSTAT_FBS_Old_rebased", "FAOSTAT_FBS_Old",         0.8,  "within_vintage_transform",
    "FAOSTAT_FBS_Old_scaled",  "FAOSTAT_FBS_Old",         0.8,  "within_vintage_transform"
  )
  tbl[["basis"]] <- rep(basis_note, nrow(tbl))

  if (!is.null(rho)) {
    if (!is.numeric(rho) || length(rho) != 1L) {
      cli::cli_abort(
        "{.arg rho} must be {.code NULL} or a single numeric value in [0, 0.99].",
        class = c(
          "whep_source_correlation_range_error",
          "whep_source_correlation_error"
        )
      )
    }
    .cj4_validate_rho_vec(rho, "rho")
    tbl[["rho"]] <- rep(as.numeric(rho), nrow(tbl))
  }
  tbl
}

#' Diagnose priority, independent precision, and correlated precision pooling
#'
#' @description
#' Runs [consolidate_sources()] under three consolidation regimes on the same
#' multi-source panel (`"priority"`, independent `"precision"` with `rho = 0`,
#' and correlated `"precision"` using `source_correlation`) and reports
#' side-by-side overlap counts, relative point shifts, conflict counts, and
#' posterior log-SD inflation factors (`eduaguilera/whep#1773`, Decision J4).
#'
#' @param tbl A multi-source data frame or tibble with at most one row per
#'   source per `(.by, time_col)` cell (unless `tie_break$quality_variants` is
#'   enabled via `...`). Never mutated in place.
#' @param value_col Unquoted name of the numeric value column. Default: `value`.
#' @param source_col Unquoted name of the source-label column. Default:
#'   `source`.
#' @param priority Source-to-rank specification passed to
#'   [consolidate_sources()]. Required so the `"priority"` baseline is explicit
#'   rather than guessed.
#' @param .by Optional character vector of cell grouping columns passed to
#'   [consolidate_sources()]. Default: `NULL`.
#' @param time_col Unquoted name of the numeric time column. Default: `year`.
#' @param ... Additional named arguments forwarded to [consolidate_sources()]
#'   (for example `reliability`, `conflict_z`, `drop_at`, `measure`,
#'   `tie_break`, `continuity_override`, or `priority_scope`). Must not include
#'   `mode`, `include_uncertainty`, or `verbose`.
#' @param source_correlation Pairwise source correlation specification passed
#'   to the correlated `"precision"` run. Default:
#'   [default_source_correlations()].
#'
#' @return A named list with two tibbles:
#'   - `summary`: three-row tibble with one row per `regime` (`"priority"`,
#'     `"precision_indep"`, `"precision_corr"`) and columns `n_cells`,
#'     `n_overlap_cells`, `n_correlated_cells`, `n_conflicts`,
#'     `median_rel_shift_vs_priority`, `max_rel_shift_vs_priority`,
#'     `median_rel_shift_vs_indep`, `max_rel_shift_vs_indep`, `median_sd_log`,
#'     `median_sd_inflation`, `max_sd_inflation`, `median_sd_inflation_corr`,
#'     and `max_sd_inflation_corr`.
#'   - `cells`: per-cell tibble keyed on `c(.by, time_col)` containing
#'     `n_sources`, `sources`, `is_overlap`, `has_correlation`,
#'     `value_priority`, `value_indep`, `value_corr`, `sd_log_priority`,
#'     `sd_log_indep`, `sd_log_corr`, `conflict_priority`, `conflict_indep`,
#'     `conflict_corr`, `rel_shift_indep_vs_prio`, `rel_shift_corr_vs_prio`,
#'     `rel_shift_corr_vs_indep`, and `sd_inflation_corr_vs_indep`.
#'
#' @export
#'
#' @examples
#' panel <- tibble::tribble(
#'   ~year, ~polity, ~source,                   ~fao_flag, ~value,
#'   2010L, "ESP",   "FAOSTAT_FBS_New",         "A",       100,
#'   2010L, "ESP",   "FAOSTAT_FBS_Old_rebased", "A",       104,
#'   2010L, "ESP",   "FAOSTAT_prod",            "A",       102,
#'   2011L, "ESP",   "FAOSTAT_FBS_New",         "A",       105
#' )
#' diag <- diagnose_precision_pooling(
#'   panel,
#'   value_col = value,
#'   source_col = source,
#'   priority = c(
#'     FAOSTAT_prod = 1L,
#'     FAOSTAT_FBS_New = 2L,
#'     FAOSTAT_FBS_Old_rebased = 3L
#'   ),
#'   .by = "polity"
#' )
#' diag$summary
diagnose_precision_pooling <- function(
  tbl,
  value_col = value,
  source_col = source,
  priority = NULL,
  .by = NULL,
  time_col = year,
  ...,
  source_correlation = default_source_correlations()
) {
  dots <- rlang::list2(...)
  .cj4_diag_validate_args(tbl, priority, dots)
  corr_spec <- .cj4_parse_source_corr(source_correlation)

  cols <- list(
    value = rlang::as_name(rlang::enquo(value_col)),
    source = rlang::as_name(rlang::enquo(source_col)),
    time = rlang::as_name(rlang::enquo(time_col)),
    by = .by
  )
  cell_keys <- c(.by, cols$time)
  clean_tbl <- .panel_as_tibble(tbl)

  res_prio <- .cj4_diag_run_mode(
    clean_tbl,
    cols,
    priority,
    dots,
    mode = "priority",
    source_correlation = NULL
  )
  res_indep <- .cj4_diag_run_mode(
    clean_tbl,
    cols,
    priority,
    dots,
    mode = "precision",
    source_correlation = NULL
  )
  res_corr <- .cj4_diag_run_mode(
    clean_tbl,
    cols,
    priority,
    dots,
    mode = "precision",
    source_correlation = source_correlation
  )

  part_tbl <- if (
    nrow(res_indep) > 0L && !is.null(corr_spec) && corr_spec$has_nonzero
  ) {
    .cj4_diag_participating(clean_tbl, cols, cell_keys, priority, dots)
  }

  cells <- .cj4_diag_build_cells(
    res_prio = res_prio,
    res_indep = res_indep,
    res_corr = res_corr,
    cols = cols,
    cell_keys = cell_keys,
    corr_spec = corr_spec,
    part_tbl = part_tbl
  )
  summary_tbl <- .cj4_diag_build_summary(cells)

  list(
    summary = whep_carry_access(summary_tbl, tbl, source_correlation),
    cells = whep_carry_access(cells, tbl, source_correlation)
  )
}

# --- Correlation specification validation and SPD checks ----------------------

.cj4_parse_source_corr <- function(source_correlation) {
  if (is.null(source_correlation)) {
    return(NULL)
  }
  tbl <- .cj4_coerce_corr_tbl(source_correlation)
  if (nrow(tbl) == 0L) {
    return(NULL)
  }
  .cj4_validate_corr_tbl(tbl)

  src_a <- tbl[["source_a"]]
  src_b <- tbl[["source_b"]]
  rho <- as.numeric(tbl[["rho"]])

  pair_key <- .cj4_pair_key(src_a, src_b)
  if (anyDuplicated(pair_key) > 0L) {
    dup_pair <- pair_key[duplicated(pair_key)][[1L]]
    cli::cli_abort(
      paste0(
        "{.arg source_correlation} contains duplicate unordered source pairs ",
        "(for example {.val {gsub('\x1f', ' / ', dup_pair, fixed = TRUE)}})."
      ),
      class = "whep_source_correlation_error"
    )
  }

  spec_mat <- .cj4_check_spec_spd(src_a, src_b, rho)

  nz <- rho > 0
  pair_rho <- stats::setNames(rho[nz], pair_key[nz])
  uniq_src <- unique(c(src_a[nz], src_b[nz]))

  list(
    pairs = tibble::tibble(source_a = src_a, source_b = src_b, rho = rho),
    pair_rho = pair_rho,
    sources = uniq_src,
    has_nonzero = any(nz),
    nodes = if (!is.null(spec_mat)) spec_mat$nodes else character(0),
    corr_mat = if (!is.null(spec_mat)) spec_mat$corr_mat else NULL
  )
}

.cj4_coerce_corr_tbl <- function(source_correlation) {
  if (is.data.frame(source_correlation)) {
    tbl <- .panel_as_tibble(source_correlation)
    .cj4_check_required_corr_cols(names(tbl))
    return(tbl[, c("source_a", "source_b", "rho"), drop = FALSE])
  }
  if (!is.list(source_correlation)) {
    cli::cli_abort(
      paste0(
        "{.arg source_correlation} must be {.code NULL}, a data frame, ",
        "or a list of (source_a, source_b, rho) entries."
      ),
      class = "whep_source_correlation_error"
    )
  }
  if (length(source_correlation) == 0L) {
    return(tibble::tibble(
      source_a = character(0),
      source_b = character(0),
      rho = numeric(0)
    ))
  }
  if (all(c("source_a", "source_b", "rho") %in% names(source_correlation))) {
    return(.cj4_coerce_col_list(source_correlation))
  }
  .cj4_coerce_record_list(source_correlation)
}

.cj4_check_required_corr_cols <- function(col_names) {
  req <- c("source_a", "source_b", "rho")
  missing_cols <- setdiff(req, col_names)
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg source_correlation} is missing column{?s}: {.field {missing_cols}}.",
      class = "whep_source_correlation_error"
    )
  }
  invisible(TRUE)
}

.cj4_coerce_col_list <- function(spec) {
  lens <- c(length(spec$source_a), length(spec$source_b), length(spec$rho))
  if (length(unique(lens)) != 1L) {
    cli::cli_abort(
      "{.arg source_correlation} list columns must have equal lengths.",
      class = "whep_source_correlation_error"
    )
  }
  tibble::tibble(
    source_a = spec$source_a,
    source_b = spec$source_b,
    rho = spec$rho
  )
}

.cj4_coerce_record_list <- function(spec) {
  rows <- lapply(seq_along(spec), function(i) {
    item <- spec[[i]]
    if (
      !is.list(item) || !all(c("source_a", "source_b", "rho") %in% names(item))
    ) {
      cli::cli_abort(
        paste0(
          "Element {i} of {.arg source_correlation} must be a list with ",
          "{.field source_a}, {.field source_b}, and {.field rho}."
        ),
        class = "whep_source_correlation_error"
      )
    }
    if (
      length(item$source_a) != 1L ||
        length(item$source_b) != 1L ||
        length(item$rho) != 1L
    ) {
      cli::cli_abort(
        paste0(
          "Element {i} of {.arg source_correlation} must contain scalar ",
          "{.field source_a}, {.field source_b}, and {.field rho}."
        ),
        class = "whep_source_correlation_error"
      )
    }
    tibble::tibble(
      source_a = item$source_a,
      source_b = item$source_b,
      rho = item$rho
    )
  })
  tryCatch(
    dplyr::bind_rows(rows),
    error = function(cnd) {
      cli::cli_abort(
        paste0(
          "{.arg source_correlation} record entries must have compatible ",
          "column types across elements."
        ),
        class = "whep_source_correlation_error",
        parent = cnd
      )
    }
  )
}

.cj4_validate_corr_tbl <- function(tbl) {
  src_a <- tbl[["source_a"]]
  src_b <- tbl[["source_b"]]
  if (!is.character(src_a) || !is.character(src_b)) {
    cli::cli_abort(
      "{.field source_a} and {.field source_b} in {.arg source_correlation} must be character.",
      class = "whep_source_correlation_error"
    )
  }
  if (
    any(
      is.na(src_a) |
        !nzchar(stringr::str_trim(src_a)) |
        is.na(src_b) |
        !nzchar(stringr::str_trim(src_b))
    )
  ) {
    cli::cli_abort(
      "{.field source_a} and {.field source_b} must be non-missing, non-empty strings.",
      class = "whep_source_correlation_error"
    )
  }
  if (any(src_a == src_b)) {
    cli::cli_abort(
      "{.arg source_correlation} cannot specify self-correlation ({.field source_a} == {.field source_b}).",
      class = "whep_source_correlation_error"
    )
  }
  .cj4_validate_rho_vec(tbl[["rho"]], "source_correlation$rho")
  invisible(TRUE)
}

.cj4_validate_rho_vec <- function(rho, label) {
  if (!is.numeric(rho)) {
    cli::cli_abort(
      "{.arg {label}} must be numeric.",
      class = c(
        "whep_source_correlation_range_error",
        "whep_source_correlation_error"
      )
    )
  }
  bad <- is.na(rho) | !is.finite(rho) | rho < 0 | rho > 0.99
  if (any(bad)) {
    cli::cli_abort(
      "{.arg {label}} must contain finite values strictly within [0, 0.99].",
      class = c(
        "whep_source_correlation_range_error",
        "whep_source_correlation_error"
      )
    )
  }
  invisible(TRUE)
}

.cj4_pair_key <- function(src_a, src_b) {
  paste(pmin(src_a, src_b), pmax(src_a, src_b), sep = "\x1f")
}

.cj4_check_spec_spd <- function(src_a, src_b, rho) {
  nz <- rho > 0
  if (!any(nz)) {
    return(NULL)
  }
  nodes <- sort(unique(c(src_a[nz], src_b[nz])))
  n_nodes <- length(nodes)
  corr_mat <- diag(1, n_nodes)
  idx_a <- match(src_a[nz], nodes)
  idx_b <- match(src_b[nz], nodes)
  r_nz <- rho[nz]
  corr_mat[cbind(idx_a, idx_b)] <- r_nz
  corr_mat[cbind(idx_b, idx_a)] <- r_nz
  .cj4_check_spd(corr_mat, sources = nodes, context = "source_correlation")
  list(nodes = nodes, corr_mat = corr_mat)
}

.cj4_check_spd <- function(corr_mat, sources = NULL, context = "covariance") {
  eigs <- eigen(corr_mat, symmetric = TRUE, only.values = TRUE)$values
  min_eig <- min(eigs)
  if (!is.finite(min_eig) || min_eig <= 1e-10) {
    src_note <- if (!is.null(sources) && length(sources) > 0L) {
      paste(unique(sources), collapse = ", ")
    } else {
      "unspecified sources"
    }
    cli::cli_abort(
      c(
        "Correlation matrix in {.arg {context}} is not positive definite.",
        "i" = "Minimum eigenvalue is {signif(min_eig, 4)} across sources: {src_note}."
      ),
      class = c(
        "whep_source_correlation_npd_error",
        "whep_source_correlation_error"
      )
    )
  }
  tryCatch(
    chol(corr_mat),
    error = function(cnd) {
      cli::cli_abort(
        "Cholesky factorization failed for {.arg {context}} correlation matrix.",
        class = c(
          "whep_source_correlation_npd_error",
          "whep_source_correlation_error"
        ),
        parent = cnd
      )
    }
  )
}

# --- Correlated GLS pooling kernel --------------------------------------------

.cj4_build_cell_corr <- function(src, corr_spec) {
  if (is.null(corr_spec) || !corr_spec$has_nonzero) {
    return(NULL)
  }
  k <- length(src)
  if (k < 2L) {
    return(NULL)
  }
  if (!is.null(corr_spec$corr_mat) && !is.null(corr_spec$nodes)) {
    pos <- data.table::chmatch(src, corr_spec$nodes)
    in_spec <- !is.na(pos)
    n_in <- sum(in_spec)
    if (n_in < 2L) {
      return(NULL)
    }
    pos_in <- pos[in_spec]
    sub <- corr_spec$corr_mat[pos_in, pos_in, drop = FALSE]
    if (anyDuplicated(pos_in) > 0L) {
      same <- outer(pos_in, pos_in, "==")
      diag(same) <- FALSE
      sub[same] <- 0
    }
    diag(sub) <- 0
    if (!any(sub > 0)) {
      return(NULL)
    }
    diag(sub) <- 1
    if (n_in == k) {
      return(sub)
    }
    corr_mat <- diag(1, k)
    corr_mat[in_spec, in_spec] <- sub
    return(corr_mat)
  }

  if (sum(src %in% corr_spec$sources) < 2L) {
    return(NULL)
  }
  idx <- which(upper.tri(matrix(FALSE, k, k)), arr.ind = TRUE)
  src_i <- src[idx[, 1L]]
  src_j <- src[idx[, 2L]]
  valid <- !is.na(src_i) & !is.na(src_j) & src_i != src_j
  if (!any(valid)) {
    return(NULL)
  }
  keys <- .cj4_pair_key(src_i[valid], src_j[valid])
  vals <- unname(corr_spec$pair_rho[keys])
  hit <- !is.na(vals) & vals > 0
  if (!any(hit)) {
    return(NULL)
  }
  corr_mat <- diag(1, k)
  hit_idx <- idx[valid, , drop = FALSE][hit, , drop = FALSE]
  corr_mat[hit_idx] <- vals[hit]
  corr_mat[hit_idx[, c(2L, 1L), drop = FALSE]] <- vals[hit]
  corr_mat
}

.cj4_fast_median <- function(s) {
  k <- length(s)
  if (k == 2L) {
    return(0.5 * (s[[1L]] + s[[2L]]))
  }
  if (k == 3L) {
    a <- s[[1L]]
    b <- s[[2L]]
    c_val <- s[[3L]]
    return(max(min(a, b), min(max(a, b), c_val)))
  }
  if (k == 4L) {
    return(0.5 * (sum(s) - min(s) - max(s)))
  }
  stats::median(s)
}

.cj4_solve_gls <- function(y, s, corr_mat, sources, trusted_spd = FALSE) {
  chol_u <- if (isTRUE(trusted_spd)) {
    chol(corr_mat)
  } else {
    .cj4_check_spd(corr_mat, sources = sources, context = "cell Sigma")
  }
  sd_ref <- .cj4_fast_median(s)
  d_vec <- sd_ref / s
  v_vec <- backsolve(chol_u, d_vec, transpose = TRUE)
  z_vec <- backsolve(chol_u, v_vec)
  denom <- sum(v_vec * v_vec)
  if (!is.finite(denom) || denom <= 0) {
    cli::cli_abort(
      "Correlated GLS covariance solve produced a non-positive precision sum.",
      class = c(
        "whep_source_correlation_npd_error",
        "whep_source_correlation_error"
      )
    )
  }
  w <- (d_vec * z_vec) / denom
  list(
    mu = sum(w * y),
    sd_pool = sd_ref / sqrt(denom),
    weights = w
  )
}

.cj4_max_pairwise_z_corr <- function(y, s, corr_mat) {
  k <- length(y)
  if (k < 2L) {
    return(NA_real_)
  }
  eps <- .Machine$double.eps
  if (k == 2L) {
    vd <- s[[1L]] *
      s[[1L]] +
      s[[2L]] * s[[2L]] -
      2 * corr_mat[[1L, 2L]] * s[[1L]] * s[[2L]]
    return(abs(y[[1L]] - y[[2L]]) / sqrt(max(vd, eps)))
  }
  if (k == 3L) {
    ii <- c(1L, 1L, 2L)
    jj <- c(2L, 3L, 3L)
  } else if (k == 4L) {
    ii <- c(1L, 1L, 2L, 1L, 2L, 3L)
    jj <- c(2L, 3L, 3L, 4L, 4L, 4L)
  } else {
    ut <- which(upper.tri(corr_mat), arr.ind = TRUE)
    ii <- ut[, 1L]
    jj <- ut[, 2L]
  }
  si <- s[ii]
  sj <- s[jj]
  rho_ij <- corr_mat[ii + (jj - 1L) * k]
  vd <- si * si + sj * sj - 2 * rho_ij * si * sj
  max(abs(y[ii] - y[jj]) / sqrt(pmax(vd, eps)))
}

.cj4_combine_log_corr <- function(v, s, src, conflict_z, corr_spec) {
  if (all(v == 0)) {
    return(list(
      value = 0,
      sd_out = 0,
      conflict = FALSE,
      max_z = 0
    ))
  }
  if (all(v > 0)) {
    if (
      is.null(corr_spec) ||
        !corr_spec$has_nonzero ||
        length(src) < 2L ||
        (!is.null(corr_spec$nodes) &&
          sum(!is.na(data.table::chmatch(src, corr_spec$nodes))) < 2L)
    ) {
      return(.pool_combine_log(v, s, conflict_z))
    }
    ord <- order(src, v, s)
    v_ord <- v[ord]
    s_ord <- s[ord]
    src_ord <- src[ord]
    corr_mat <- .cj4_build_cell_corr(src_ord, corr_spec)
    if (is.null(corr_mat)) {
      return(.pool_combine_log(v, s, conflict_z))
    }
    trusted <- !is.null(corr_spec$corr_mat) && anyDuplicated(src_ord) == 0L
    y <- log(v_ord)
    gls <- .cj4_solve_gls(y, s_ord, corr_mat, src_ord, trusted_spd = trusted)
    max_z <- .cj4_max_pairwise_z_corr(y, s_ord, corr_mat)
    return(list(
      value = exp(gls$mu),
      sd_out = gls$sd_pool,
      conflict = !is.na(max_z) && max_z > conflict_z,
      max_z = max_z
    ))
  }

  pos_scale <- if (any(v > 0)) max(abs(v[v > 0])) else max(abs(v))
  sd_lin <- pmax(pmax(abs(v), pos_scale) * s, 1e-6)
  lin <- .cj4_combine_linear_corr(v, sd_lin, src, conflict_z, corr_spec)
  list(
    value = lin$value,
    sd_out = lin$sd_out / pmax(abs(lin$value), 1e-6),
    conflict = lin$conflict,
    max_z = lin$max_z
  )
}

.cj4_combine_linear_corr <- function(v, s, src, conflict_z, corr_spec) {
  if (
    is.null(corr_spec) ||
      !corr_spec$has_nonzero ||
      length(src) < 2L ||
      (!is.null(corr_spec$nodes) &&
        sum(!is.na(data.table::chmatch(src, corr_spec$nodes))) < 2L)
  ) {
    return(.pool_combine_linear(v, s, conflict_z))
  }
  ord <- order(src, v, s)
  v_ord <- v[ord]
  s_ord <- s[ord]
  src_ord <- src[ord]
  corr_mat <- .cj4_build_cell_corr(src_ord, corr_spec)
  if (is.null(corr_mat)) {
    return(.pool_combine_linear(v, s, conflict_z))
  }
  trusted <- !is.null(corr_spec$corr_mat) && anyDuplicated(src_ord) == 0L
  gls <- .cj4_solve_gls(v_ord, s_ord, corr_mat, src_ord, trusted_spd = trusted)
  max_z <- .cj4_max_pairwise_z_corr(v_ord, s_ord, corr_mat)
  list(
    value = gls$mu,
    sd_out = gls$sd_pool,
    conflict = !is.na(max_z) && max_z > conflict_z,
    max_z = max_z
  )
}

# --- Diagnostic helpers -------------------------------------------------------

.cj4_diag_validate_args <- function(tbl, priority, dots) {
  if (!is.data.frame(tbl)) {
    cli::cli_abort(
      "{.arg tbl} must be a data frame or tibble.",
      class = "whep_j4_diagnostic_error"
    )
  }
  if (is.null(priority)) {
    cli::cli_abort(
      "{.arg priority} is required to run the {.val priority} baseline in {.fn diagnose_precision_pooling}.",
      class = "whep_j4_diagnostic_error"
    )
  }
  if (length(dots) > 0L) {
    nms <- names(dots)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "All arguments passed via {.arg ...} to {.fn diagnose_precision_pooling} must be named.",
        class = "whep_j4_diagnostic_error"
      )
    }
    reserved <- intersect(
      nms,
      c("mode", "include_uncertainty", "verbose")
    )
    if (length(reserved) > 0L) {
      cli::cli_abort(
        "{.fn diagnose_precision_pooling} controls {.arg {reserved}} internally; omit {?it/them} from {.arg ...}.",
        class = "whep_j4_diagnostic_error"
      )
    }
  }
  invisible(TRUE)
}

.cj4_diag_run_mode <- function(
  tbl,
  cols,
  priority,
  dots,
  mode,
  source_correlation
) {
  rlang::inject(
    consolidate_sources(
      data = tbl,
      value_col = !!rlang::sym(cols$value),
      source_col = !!rlang::sym(cols$source),
      priority = priority,
      .by = cols$by,
      time_col = !!rlang::sym(cols$time),
      verbose = FALSE,
      mode = mode,
      include_uncertainty = TRUE,
      source_correlation = source_correlation,
      !!!dots
    )
  )
}

.cj4_diag_match_keys <- function(key_df, other_df, cell_keys) {
  n <- nrow(key_df)
  if (nrow(other_df) == n) {
    same <- TRUE
    for (col in cell_keys) {
      if (!identical(key_df[[col]], other_df[[col]])) {
        same <- FALSE
        break
      }
    }
    if (same) {
      return(seq_len(n))
    }
  }
  k_base <- .panel_make_key(key_df, cell_keys)
  match(k_base, .panel_make_key(other_df, cell_keys))
}

.cj4_diag_build_cells <- function(
  res_prio,
  res_indep,
  res_corr,
  cols,
  cell_keys,
  corr_spec,
  part_tbl = NULL
) {
  key_df <- res_indep[, cell_keys, drop = FALSE]
  n_rows <- nrow(key_df)
  if (n_rows == 0L) {
    return(.cj4_diag_empty_cells(key_df))
  }

  idx_prio <- .cj4_diag_match_keys(key_df, res_prio, cell_keys)
  idx_corr <- .cj4_diag_match_keys(key_df, res_corr, cell_keys)

  val_prio <- as.numeric(res_prio[[cols$value]][idx_prio])
  val_indep <- as.numeric(res_indep[[cols$value]])
  val_corr <- as.numeric(res_corr[[cols$value]][idx_corr])

  sd_prio <- as.numeric(res_prio[["value_sd_log"]][idx_prio])
  sd_indep <- as.numeric(res_indep[["value_sd_log"]])
  sd_corr <- as.numeric(res_corr[["value_sd_log"]][idx_corr])

  n_src <- as.integer(res_indep[["n_sources"]])
  src_chr <- as.character(res_indep[[cols$source]])

  out_cols <- as.list(key_df)
  out_cols[["n_sources"]] <- n_src
  out_cols[["sources"]] <- src_chr
  out_cols[["is_overlap"]] <- n_src >= 2L
  out_cols[["has_correlation"]] <- .cj4_diag_cell_has_corr(
    key_df = key_df,
    n_sources = n_src,
    part_tbl = part_tbl,
    cols = cols,
    cell_keys = cell_keys,
    corr_spec = corr_spec
  )
  out_cols[["value_priority"]] <- val_prio
  out_cols[["value_indep"]] <- val_indep
  out_cols[["value_corr"]] <- val_corr
  out_cols[["sd_log_priority"]] <- sd_prio
  out_cols[["sd_log_indep"]] <- sd_indep
  out_cols[["sd_log_corr"]] <- sd_corr
  out_cols[["conflict_priority"]] <- as.logical(
    res_prio[["conflict_flag"]][idx_prio]
  )
  out_cols[["conflict_indep"]] <- as.logical(res_indep[["conflict_flag"]])
  out_cols[["conflict_corr"]] <- as.logical(
    res_corr[["conflict_flag"]][idx_corr]
  )
  out_cols[["rel_shift_indep_vs_prio"]] <- .cj4_diag_rel_shift(
    val_indep,
    val_prio
  )
  out_cols[["rel_shift_corr_vs_prio"]] <- .cj4_diag_rel_shift(
    val_corr,
    val_prio
  )
  out_cols[["rel_shift_corr_vs_indep"]] <- .cj4_diag_rel_shift(
    val_corr,
    val_indep
  )
  out_cols[["sd_inflation_corr_vs_indep"]] <- .cj4_diag_sd_ratio(
    sd_corr,
    sd_indep
  )
  tibble::new_tibble(out_cols, nrow = n_rows)
}

.cj4_diag_empty_cells <- function(key_df) {
  out <- key_df
  out[["n_sources"]] <- integer(0)
  out[["sources"]] <- character(0)
  out[["is_overlap"]] <- logical(0)
  out[["has_correlation"]] <- logical(0)
  out[["value_priority"]] <- numeric(0)
  out[["value_indep"]] <- numeric(0)
  out[["value_corr"]] <- numeric(0)
  out[["sd_log_priority"]] <- numeric(0)
  out[["sd_log_indep"]] <- numeric(0)
  out[["sd_log_corr"]] <- numeric(0)
  out[["conflict_priority"]] <- logical(0)
  out[["conflict_indep"]] <- logical(0)
  out[["conflict_corr"]] <- logical(0)
  out[["rel_shift_indep_vs_prio"]] <- numeric(0)
  out[["rel_shift_corr_vs_prio"]] <- numeric(0)
  out[["rel_shift_corr_vs_indep"]] <- numeric(0)
  out[["sd_inflation_corr_vs_indep"]] <- numeric(0)
  tibble::as_tibble(out)
}

.cj4_diag_participating <- function(tbl, cols, cell_keys, priority, dots) {
  if (nrow(tbl) == 0L) {
    return(tbl[0L, c(cell_keys, cols$source), drop = FALSE])
  }
  priority_scope <- dots$priority_scope %||% "specific"
  priority_scope <- rlang::arg_match(priority_scope, c("specific", "source"))
  drop_at <- if ("drop_at" %in% names(dots)) dots[["drop_at"]] else 100L
  measure <- .cs_merge_opts(
    dots$measure,
    list(basis = NULL, penalty = 1000L, exempt = NULL),
    "measure"
  )
  tie_break <- .cs_merge_opts(
    dots$tie_break,
    list(
      coverage = TRUE,
      coverage_by = NULL,
      quality_col = NULL,
      quality_levels = NULL,
      quality_variants = FALSE
    ),
    "tie_break"
  )
  work <- .cs_prepare_work(
    data = tbl,
    cols = cols,
    priority = priority,
    priority_scope = priority_scope,
    drop_at = drop_at,
    verbose = FALSE
  )
  if (nrow(work) == 0L) {
    return(work[0L, c(cell_keys, cols$source), drop = FALSE])
  }
  work <- .cs_resolve_variants(
    work,
    cell_keys,
    cols,
    tie_break,
    verbose = FALSE
  )
  work <- .cs_add_effective_rank(work, measure)
  pool_work <- .cs_filter_measure_pool(work, cell_keys, cols$value)
  val_num <- as.numeric(pool_work[[cols$value]])
  src_chr <- as.character(pool_work[[cols$source]])
  keep <- is.finite(val_num) & !is.na(src_chr)
  pool_work[keep, c(cell_keys, cols$source), drop = FALSE]
}

.cj4_diag_cell_has_corr <- function(
  key_df,
  n_sources,
  part_tbl,
  cols,
  cell_keys,
  corr_spec
) {
  n <- nrow(key_df)
  out <- rep(FALSE, n)
  if (
    n == 0L ||
      is.null(part_tbl) ||
      nrow(part_tbl) == 0L ||
      is.null(corr_spec) ||
      !corr_spec$has_nonzero
  ) {
    return(out)
  }
  cand <- which(n_sources >= 2L)
  if (length(cand) == 0L) {
    return(out)
  }
  nodes <- if (!is.null(corr_spec$nodes)) {
    corr_spec$nodes
  } else {
    sort(unique(corr_spec$sources))
  }
  if (length(nodes) < 2L) {
    return(out)
  }
  sid <- data.table::chmatch(as.character(part_tbl[[cols$source]]), nodes)
  in_corr <- !is.na(sid)
  if (!any(in_corr)) {
    return(out)
  }
  part_sub <- part_tbl[in_corr, cell_keys, drop = FALSE]
  c_idx <- vctrs::vec_match(part_sub, key_df[cand, , drop = FALSE])
  hit <- !is.na(c_idx)
  if (!any(hit)) {
    return(out)
  }
  dt <- unique(data.table::data.table(.c = c_idx[hit], .s = sid[in_corr][hit]))
  cnt <- tabulate(dt[[".c"]], nbins = length(cand))
  keep_pair <- cnt[dt[[".c"]]] >= 2L
  if (!any(keep_pair)) {
    return(out)
  }
  dt <- dt[keep_pair]
  data.table::setorderv(dt, c(".c", ".s"))
  cell_groups <- split(dt[[".s"]], dt[[".c"]])
  sigs <- vapply(
    cell_groups,
    \(ids) paste(ids, collapse = ","),
    character(1L),
    USE.NAMES = FALSE
  )
  u_sigs <- unique(sigs)
  u_idx <- match(u_sigs, sigs)
  u_has <- vapply(
    u_idx,
    \(k) !is.null(.cj4_build_cell_corr(nodes[cell_groups[[k]]], corr_spec)),
    logical(1L),
    USE.NAMES = FALSE
  )
  hit_cells <- as.integer(names(cell_groups))
  out[cand[hit_cells]] <- u_has[data.table::chmatch(sigs, u_sigs)]
  out
}

.cj4_diag_rel_shift <- function(val, ref) {
  out <- rep(NA_real_, length(val))
  both_fin <- is.finite(val) & is.finite(ref)
  both_zero <- both_fin & val == 0 & ref == 0
  nonzero_ref <- both_fin & ref != 0
  out[both_zero] <- 0
  out[nonzero_ref] <- abs(val[nonzero_ref] - ref[nonzero_ref]) /
    abs(ref[nonzero_ref])
  out
}

.cj4_diag_sd_ratio <- function(sd_val, sd_ref) {
  out <- rep(NA_real_, length(sd_val))
  both_fin <- is.finite(sd_val) & is.finite(sd_ref)
  both_zero <- both_fin & sd_val == 0 & sd_ref == 0
  pos_ref <- both_fin & sd_ref > 0
  out[both_zero] <- 1
  out[pos_ref] <- sd_val[pos_ref] / sd_ref[pos_ref]
  out
}

.cj4_diag_safe_median <- function(x) {
  fin <- x[is.finite(x)]
  if (length(fin) == 0L) {
    return(NA_real_)
  }
  stats::median(fin)
}

.cj4_diag_safe_max <- function(x) {
  fin <- x[is.finite(x)]
  if (length(fin) == 0L) {
    return(NA_real_)
  }
  max(fin)
}

.cj4_diag_build_summary <- function(cells) {
  ov <- cells[["is_overlap"]]
  co <- cells[["has_correlation"]]
  n_cells <- as.integer(nrow(cells))
  n_ov <- as.integer(sum(ov, na.rm = TRUE))
  n_co <- as.integer(sum(co, na.rm = TRUE))

  sd_ratio_prio <- .cj4_diag_sd_ratio(
    cells[["sd_log_priority"]],
    cells[["sd_log_indep"]]
  )
  sd_ratio_indep <- .cj4_diag_sd_ratio(
    cells[["sd_log_indep"]],
    cells[["sd_log_indep"]]
  )
  sd_ratio_corr <- cells[["sd_inflation_corr_vs_indep"]]

  shift_prio_prio <- .cj4_diag_rel_shift(
    cells[["value_priority"]],
    cells[["value_priority"]]
  )
  shift_prio_indep <- .cj4_diag_rel_shift(
    cells[["value_priority"]],
    cells[["value_indep"]]
  )
  shift_indep_indep <- .cj4_diag_rel_shift(
    cells[["value_indep"]],
    cells[["value_indep"]]
  )

  tibble::tibble(
    regime = c("priority", "precision_indep", "precision_corr"),
    n_cells = rep(n_cells, 3L),
    n_overlap_cells = rep(n_ov, 3L),
    n_correlated_cells = c(0L, 0L, n_co),
    n_conflicts = c(
      as.integer(sum(cells[["conflict_priority"]], na.rm = TRUE)),
      as.integer(sum(cells[["conflict_indep"]], na.rm = TRUE)),
      as.integer(sum(cells[["conflict_corr"]], na.rm = TRUE))
    ),
    median_rel_shift_vs_priority = c(
      .cj4_diag_safe_median(shift_prio_prio[ov]),
      .cj4_diag_safe_median(cells[["rel_shift_indep_vs_prio"]][ov]),
      .cj4_diag_safe_median(cells[["rel_shift_corr_vs_prio"]][ov])
    ),
    max_rel_shift_vs_priority = c(
      .cj4_diag_safe_max(shift_prio_prio[ov]),
      .cj4_diag_safe_max(cells[["rel_shift_indep_vs_prio"]][ov]),
      .cj4_diag_safe_max(cells[["rel_shift_corr_vs_prio"]][ov])
    ),
    median_rel_shift_vs_indep = c(
      .cj4_diag_safe_median(shift_prio_indep[ov]),
      .cj4_diag_safe_median(shift_indep_indep[ov]),
      .cj4_diag_safe_median(cells[["rel_shift_corr_vs_indep"]][ov])
    ),
    max_rel_shift_vs_indep = c(
      .cj4_diag_safe_max(shift_prio_indep[ov]),
      .cj4_diag_safe_max(shift_indep_indep[ov]),
      .cj4_diag_safe_max(cells[["rel_shift_corr_vs_indep"]][ov])
    ),
    median_sd_log = c(
      .cj4_diag_safe_median(cells[["sd_log_priority"]][ov]),
      .cj4_diag_safe_median(cells[["sd_log_indep"]][ov]),
      .cj4_diag_safe_median(cells[["sd_log_corr"]][ov])
    ),
    median_sd_inflation = c(
      .cj4_diag_safe_median(sd_ratio_prio[ov]),
      .cj4_diag_safe_median(sd_ratio_indep[ov]),
      .cj4_diag_safe_median(sd_ratio_corr[ov])
    ),
    max_sd_inflation = c(
      .cj4_diag_safe_max(sd_ratio_prio[ov]),
      .cj4_diag_safe_max(sd_ratio_indep[ov]),
      .cj4_diag_safe_max(sd_ratio_corr[ov])
    ),
    median_sd_inflation_corr = c(
      .cj4_diag_safe_median(sd_ratio_prio[co]),
      .cj4_diag_safe_median(sd_ratio_indep[co]),
      .cj4_diag_safe_median(sd_ratio_corr[co])
    ),
    max_sd_inflation_corr = c(
      .cj4_diag_safe_max(sd_ratio_prio[co]),
      .cj4_diag_safe_max(sd_ratio_indep[co]),
      .cj4_diag_safe_max(sd_ratio_corr[co])
    )
  )
}
