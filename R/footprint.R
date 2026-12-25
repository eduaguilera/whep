#' Compute environmental footprints.
#'
#' @description
#' Trace environmental extensions through the supply chain using
#' the Leontief inverse, following the FABIO methodology
#' (Bruckner et al., 2019). The footprint shows how much of an
#' environmental pressure (e.g. land use, water, emissions) is
#' embodied in the final consumption of each product in each
#' country.
#'
#' The multiplier matrix is computed as
#' \eqn{MP_{ij} = (e_i / X_i) \cdot L_{ij}}, where \eqn{e_i}
#' is the extension for sector \eqn{i}. For each demand
#' category, the footprint is decomposed per target item using
#' the FABIO diagonal approach:
#' \eqn{FP = MP \cdot \text{diag}(y)}, aggregated by item.
#'
#' For large systems, pass `z_mat` and `x_vec` instead of
#' `l_inv`. This solves \eqn{(I - A) x = Y} directly using a
#' sparse LU factorisation, avoiding the dense Leontief inverse
#' entirely and reducing memory from \eqn{O(n^2)} to
#' \eqn{O(nnz)}.
#'
#' The `z_mat` and `l_inv` paths give identical results while the
#' largest column sum of A stays below 1 (the Leontief inverse is
#' then non-negative). At or above 1 the paths can diverge: the dense
#' inverse zeroes negative entries whereas the sparse solve drops the
#' resulting negative embodied flows, and a precomputed `l_inv` may
#' have been capped differently (`compute_leontief_inverse()` defaults
#' to a conservative cap below 1). The `z_mat` path emits a warning
#' when this happens; `max_column_sum` is ignored when `l_inv` is
#' supplied directly.
#'
#' @param l_inv Leontief inverse matrix from
#'   [compute_leontief_inverse()]. Ignored when `z_mat` is
#'   provided.
#' @param x_vec Numeric vector of total output per sector.
#' @param y_mat Final demand matrix from [build_io_model()].
#' @param extensions Numeric vector of environmental extensions
#'   (e.g. hectares of land use) per sector. Must have the same
#'   length as `x_vec`.
#' @param labels Tibble with `polity_code` and `item_cbs_code`
#'   mapping row/column indices to their meaning. From
#'   [build_io_model()].
#' @param z_mat Optional inter-industry flow matrix from
#'   [build_io_model()]. When provided, the system is solved
#'   directly (sparse LU), and `l_inv` is not needed.
#' @param fd_labels Optional tibble labelling Y columns. Pass
#'   `fd_labels[[i]]` from [build_io_model()] output. When
#'   provided, footprints are decomposed per target item using
#'   the FABIO diagonal approach, and the result includes a
#'   `target_fd` column. When omitted, columns of Y are treated
#'   as sectors (appropriate only when Y is square).
#' @param output_tol Minimum output considered valid when computing
#'   extension intensities. Sectors with `x_vec <= output_tol` get
#'   zero intensity to avoid infinite or numerically explosive
#'   footprints from zero-output residuals.
#' @param value_added_floor Minimum share of each sector's output that
#'   is treated as non-intermediate leakage when constructing A from
#'   `z_mat` if `max_column_sum` is left at its low-level default. Ignored
#'   when a precomputed `l_inv` is supplied without `z_mat`.
#' @param max_column_sum Maximum allowed column sum in A when using `z_mat`.
#'   Physical biomass systems can require more than one unit of intermediate
#'   input per unit of output, so the footprint path defaults to `100` and only
#'   clips extreme columns caused by residual inconsistencies or tiny outputs.
#' @param a_denominator Which outputs A divides by when using `z_mat`.
#'   `"traceable"` (the default) treats a sector with `x_vec <= output_tol` as
#'   having no output, exactly as the extension intensities and
#'   [check_footprint_conservation()] do, so its A column is zero.
#'   `"nonzero"` divides by any non-zero output, which is the behaviour before
#'   whep#1110: a residue output such as `1e-12` then inflates its column by
#'   up to `1e12`, clipped only by `max_column_sum`. The two differ only for a
#'   residue-output sector that still receives intermediate inputs, and a
#'   warning of class `whep_residue_output_inputs` names how many there are
#'   under either rule. Ignored when a precomputed `l_inv` is supplied without
#'   `z_mat`. The choice is recorded in the `method_a_denominator` column.
#' @param conserve_extensions If `TRUE`, rescale positive footprint
#'   flows within each origin area/item so their sum does not exceed
#'   the corresponding positive extension total. This keeps footprint
#'   outputs conservative when capped coefficients or negative final
#'   demand columns would otherwise make positive-only paths larger
#'   than the source extension.
#' @param report_conservation If `TRUE`, emit a message after
#'   computing the footprint reporting the conservation gap: the
#'   signed global discrepancy between direct extension and
#'   embodied footprint, via [check_footprint_conservation()] --
#'   the share not embodied in final demand when negative, or the
#'   share over-traced when positive. Off by default so the gap is
#'   opt-in but never silent when requested.
#'
#' @return A tibble with footprint results containing:
#'   - `origin_polity_code`: WHEP polity where the pressure occurs.
#'   - `origin_polity_name`, `origin_polity_has_geometry`: Polity metadata.
#'   - `origin_item`: Item causing the pressure.
#'   - `target_polity_code`: WHEP polity consuming the product.
#'   - `target_polity_name`, `target_polity_has_geometry`: Polity metadata.
#'   - `target_item`: Item consumed.
#'   - `target_fd`: Demand category (e.g. `"food"`). Only
#'     present when `fd_labels` is provided.
#'   - `value`: Footprint value in extension units.
#'   - `method_a_denominator`: The `a_denominator` rule A was built with, or
#'     `"precomputed_l_inv"` when a precomputed `l_inv` was used.
#'
#' @export
#'
#' @examples
#' z_mat <- matrix(c(0, 5, 10, 0), nrow = 2)
#' x_vec <- c(100, 200)
#' l_inv <- compute_leontief_inverse(z_mat, x_vec)
#' y_mat <- matrix(c(85, 195), ncol = 1)
#' extensions <- c(50, 30)
#' labels <- tibble::tibble(
#'   polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
#'   item_cbs_code = c(1L, 2L)
#' )
#'
#' # Small system: pass pre-computed L
#' compute_footprint(l_inv, x_vec, y_mat, extensions, labels)
#'
#' # Using Z directly (computes L internally)
#' compute_footprint(
#'   x_vec = x_vec, y_mat = y_mat,
#'   extensions = extensions, labels = labels,
#'   z_mat = z_mat
#' )
compute_footprint <- function(
  l_inv = NULL,
  x_vec,
  y_mat,
  extensions,
  labels,
  z_mat = NULL,
  fd_labels = NULL,
  output_tol = 1e-8,
  value_added_floor = 1e-3,
  max_column_sum = 100,
  a_denominator = c("traceable", "nonzero"),
  conserve_extensions = TRUE,
  report_conservation = FALSE
) {
  a_denominator <- rlang::arg_match(a_denominator)
  n <- length(x_vec)
  .validate_footprint_inputs(
    l_inv,
    x_vec,
    y_mat,
    extensions,
    labels,
    z_mat,
    output_tol,
    value_added_floor,
    max_column_sum,
    conserve_extensions
  )
  .validate_fd_labels(fd_labels, y_mat)
  if (!rlang::is_bool(report_conservation)) {
    cli::cli_abort("{.arg report_conservation} must be `TRUE` or `FALSE`.")
  }
  norm <- .fp_paths_normalize_labels(labels, fd_labels)
  labels <- norm$labels
  fd_labels <- norm$fd_labels
  n_fd <- ncol(y_mat)
  n_ext <- sum(extensions != 0)

  cli::cli_inform(c(
    "i" = "Computing footprint for {n} sectors.",
    " " = "{n_ext} sectors have non-zero extensions.",
    " " = "Final demand: {n_fd} column{?s}."
  ))

  n_tiny_ext <- sum(extensions != 0 & x_vec <= output_tol)
  if (n_tiny_ext > 0) {
    cli::cli_warn(c(
      "!" = "Ignoring extensions in {n_tiny_ext} sector{?s} with output <= {.arg output_tol}.",
      "i" = "This avoids unstable footprint intensities from near-zero output residuals."
    ))
  }

  intensity <- .extension_intensity(extensions, x_vec, output_tol)
  active_ext <- which(!is.na(intensity) & intensity != 0)
  conserve_ctx <- if (isTRUE(conserve_extensions)) {
    .fp_conserve_context(labels, extensions, x_vec, output_tol)
  }

  if (!is.null(z_mat)) {
    cli::cli_inform(
      "  Sparse solve path (no dense Leontief inverse)."
    )
    a_mat <- .technical_coefficients(
      z_mat,
      x_vec,
      value_added_floor = value_added_floor,
      max_column_sum = max_column_sum,
      min_output = .footprint_a_min_output(
        z_mat,
        x_vec,
        output_tol,
        a_denominator
      )
    )
    .warn_sparse_dense_divergence(a_mat)
    cli::cli_inform("  Computing footprints...")
    result <- .fp_solve_path(
      a_mat,
      intensity,
      active_ext,
      y_mat,
      labels,
      fd_labels,
      conserve_ctx = conserve_ctx
    )
  } else {
    cli::cli_inform("  Computing multiplier matrix...")
    cli::cli_inform("  Computing footprints...")
    result <- .fp_dense_path(
      l_inv,
      intensity,
      active_ext,
      y_mat,
      labels,
      fd_labels,
      conserve_ctx = conserve_ctx
    )
  }

  if (isTRUE(conserve_extensions) && is.null(conserve_ctx)) {
    result <- .conserve_footprint_extensions(
      result,
      labels,
      extensions,
      x_vec,
      output_tol
    )
  }
  if (isTRUE(report_conservation)) {
    .report_footprint_conservation(
      result,
      labels,
      extensions,
      x_vec,
      output_tol
    )
  }

  cli::cli_alert_success(
    "Footprint complete: {nrow(result)} non-zero flows."
  )
  method_val <- if (is.null(z_mat)) "precomputed_l_inv" else a_denominator
  result[["method_a_denominator"]] <- rep.int(method_val, nrow(result))
  .fp_attach_legacy_role_areas(result, norm$area_map, c("origin", "target")) |>
    whep_carry_access(labels, fd_labels)
}

# Emit a one-line conservation gap report for the computed footprint.
.report_footprint_conservation <- function(
  result,
  labels,
  extensions,
  x_vec,
  output_tol
) {
  summary <- check_footprint_conservation(
    result,
    extensions,
    labels,
    x_vec,
    output_tol = output_tol
  ) |>
    summarise_conservation()
  rel <- summary$global_rel_discrepancy
  rel <- if (length(rel) == 0 || is.na(rel)) 0 else rel
  pct <- round(100 * abs(rel), 1)
  gap <- if (rel < 0) {
    paste0(pct, "% of direct extension is not embodied in final demand")
  } else {
    paste0(
      "embodied pressure exceeds direct extension by ",
      pct,
      "% (over-traced)"
    )
  }
  cli::cli_inform(c(
    "i" = "Conservation: {gap}.",
    "i" = "Sectors: {summary$n_under_traced} under-traced,
      {summary$n_dropped} dropped, {summary$n_over_traced} over-traced."
  ))
  invisible(summary)
}

# --- Extension intensity ---

.extension_intensity <- function(extensions, x_vec, output_tol = 1e-8) {
  ifelse(x_vec <= output_tol, 0, extensions / x_vec)
}

# --- FABIO-style per-item footprint ---

.add_role_polity_meta <- function(table, labels, role) {
  code_col <- paste0(role, "_polity_code")
  name_col <- paste0(role, "_polity_name")
  geom_col <- paste0(role, "_polity_has_geometry")
  out <- if (tibble::is_tibble(table)) table else tibble::as_tibble(table)
  raw_codes <- out[[code_col]]
  codes <- if (is.character(raw_codes)) raw_codes else as.character(raw_codes)

  has_lab_meta <- is.data.frame(labels) &&
    rlang::has_name(labels, "polity_code") &&
    rlang::has_name(labels, "reporting_polity_name") &&
    rlang::has_name(labels, "reporting_polity_has_geometry")

  if (has_lab_meta) {
    lab_codes <- as.character(labels[["polity_code"]])
    keep <- !is.na(lab_codes) & !duplicated(lab_codes)
    idx <- data.table::chmatch(codes, lab_codes[keep])
    names_vec <- labels[["reporting_polity_name"]][keep][idx]
    geom_vec <- labels[["reporting_polity_has_geometry"]][keep][idx]
  } else {
    pol <- whep::polities
    pol_codes <- .subset2(pol, "polity_code")
    keep <- !is.na(pol_codes) & !duplicated(pol_codes)
    idx <- data.table::chmatch(codes, pol_codes[keep])
    names_vec <- .subset2(pol, "polity_name")[keep][idx]
    geom_vec <- .subset2(pol, "has_geometry")[keep][idx]
  }

  cols <- as.list(out)
  meta_cols <- c(name_col, geom_col)
  existing <- intersect(meta_cols, names(cols))
  if (length(existing) > 0L) {
    cols[existing] <- NULL
  }
  added <- stats::setNames(list(names_vec, geom_vec), meta_cols)
  pos <- match(code_col, names(cols))
  n_cols <- length(cols)
  new_cols <- c(
    cols[seq_len(pos)],
    added,
    if (pos < n_cols) cols[seq.int(pos + 1L, n_cols)] else list()
  )
  tibble::new_tibble(new_cols, nrow = nrow(out)) |>
    whep_carry_access(table, labels)
}

.fp_as_csc <- function(mat) {
  if (methods::is(mat, "dgCMatrix")) {
    return(mat)
  }
  if (!methods::is(mat, "Matrix")) {
    mat <- Matrix::Matrix(mat, sparse = TRUE)
  }
  methods::as(
    methods::as(methods::as(mat, "dMatrix"), "generalMatrix"),
    "CsparseMatrix"
  )
}

.fp_empty_result <- function(fd_labels) {
  if (!is.null(fd_labels)) {
    return(.empty_footprint_by_item())
  }
  .empty_footprint()
}

.fp_attach_polities <- function(tbl, labels, target_labels) {
  tbl |>
    .add_role_polity_meta(labels, "origin") |>
    .add_role_polity_meta(target_labels, "target")
}

.fp_label_meta_vecs <- function(labels) {
  raw_codes <- labels[["polity_code"]]
  codes <- if (is.character(raw_codes)) raw_codes else as.character(raw_codes)
  has_lab_meta <- is.data.frame(labels) &&
    rlang::has_name(labels, "polity_code") &&
    rlang::has_name(labels, "reporting_polity_name") &&
    rlang::has_name(labels, "reporting_polity_has_geometry")
  if (has_lab_meta) {
    keep <- !is.na(codes) & !duplicated(codes)
    idx <- data.table::chmatch(codes, codes[keep])
    return(list(
      code = codes,
      name = labels[["reporting_polity_name"]][keep][idx],
      has_geom = labels[["reporting_polity_has_geometry"]][keep][idx]
    ))
  }
  pol <- whep::polities
  pol_codes <- .subset2(pol, "polity_code")
  keep <- !is.na(pol_codes) & !duplicated(pol_codes)
  idx <- data.table::chmatch(codes, pol_codes[keep])
  list(
    code = codes,
    name = .subset2(pol, "polity_name")[keep][idx],
    has_geom = .subset2(pol, "has_geometry")[keep][idx]
  )
}

.fp_conserve_context <- function(labels, extensions, x_vec, output_tol) {
  src_terr <- as.character(labels[["polity_code"]])
  src_item <- as.integer(labels[["item_cbs_code"]])
  u_terr <- unique(src_terr)
  u_item <- unique(src_item)
  n_item <- length(u_item)
  n_pairs_dbl <- as.double(length(u_terr)) * as.double(n_item)
  if (n_pairs_dbl == 0 || n_pairs_dbl > .Machine$integer.max) {
    return(NULL)
  }
  n_pairs <- as.integer(n_pairs_dbl)
  src_gid <- (data.table::chmatch(src_terr, u_terr) - 1L) *
    n_item +
    match(src_item, u_item)
  source_value <- ifelse(x_vec <= output_tol, 0, pmax(extensions, 0))
  source_value[is.na(source_value)] <- 0
  source_totals <- numeric(n_pairs)
  if (anyDuplicated(src_gid) == 0L) {
    source_totals[src_gid] <- source_value
  } else {
    s_agg <- rowsum(source_value, src_gid, reorder = FALSE)
    source_totals[as.integer(rownames(s_agg))] <- s_agg[, 1L]
  }
  list(
    src_gid = src_gid,
    source_totals = source_totals,
    n_pairs = n_pairs
  )
}

.fp_apply_conserve_flat <- function(flat, fold_sum, conserve_ctx) {
  if (is.null(conserve_ctx) || is.null(flat) || length(flat$val) == 0L) {
    return(flat)
  }
  gids <- conserve_ctx$src_gid[flat$orig]
  flow_mass <- if (is.null(fold_sum)) {
    flat$val
  } else {
    flat$val * fold_sum[flat$col]
  }
  valid_g <- !is.na(gids)
  g_tot <- numeric(conserve_ctx$n_pairs)
  if (any(valid_g)) {
    g_agg <- rowsum(flow_mass[valid_g], gids[valid_g], reorder = FALSE)
    g_tot[as.integer(rownames(g_agg))] <- g_agg[, 1L]
  }
  s_tot <- conserve_ctx$source_totals
  scales <- numeric(conserve_ctx$n_pairs)
  pos <- g_tot > 0 & s_tot > 0
  if (any(pos)) {
    scales[pos] <- ifelse(g_tot[pos] > s_tot[pos], s_tot[pos] / g_tot[pos], 1)
  }
  row_scale <- scales[gids]
  if (anyNA(gids)) {
    row_scale[is.na(gids)] <- 0
  }
  if (all(row_scale == 1)) {
    return(flat)
  }
  new_val <- flat$val * row_scale
  keep <- !is.na(new_val) & new_val > 0
  if (!any(keep)) {
    return(NULL)
  }
  if (all(keep)) {
    flat$val <- new_val
    return(flat)
  }
  list(
    orig = flat$orig[keep],
    col = flat$col[keep],
    val = new_val[keep]
  )
}

.fp_solve_path <- function(
  a_mat,
  intensity,
  active_ext,
  y_mat,
  labels,
  fd_labels,
  conserve_ctx = NULL
) {
  if (length(active_ext) == 0L) {
    return(.fp_empty_result(fd_labels))
  }
  if (!is.null(fd_labels)) {
    items <- sort(unique(labels[["item_cbs_code"]]))
    label_item_idx <- match(labels[["item_cbs_code"]], items)
    rhs <- .fp_build_fd_rhs(y_mat, label_item_idx, length(items))
    if (is.null(rhs)) {
      return(.empty_footprint_by_item())
    }
    fold <- .fp_fold_rhs(rhs, fd_labels[["polity_code"]])
    chunks <- .fp_solve_core(a_mat, intensity, fold$v_u)
    return(.fp_chunks_to_fd_tbl(
      chunks,
      fold,
      labels,
      items,
      fd_labels,
      conserve_ctx = conserve_ctx
    ))
  }

  y_c <- Matrix::drop0(.fp_as_csc(y_mat))
  if (Matrix::nnzero(y_c) == 0L) {
    return(.empty_footprint())
  }
  chunks <- .fp_solve_core(a_mat, intensity, y_c)
  target_labs <- .infer_target_labels(y_c, labels)
  .fp_chunks_to_dir_tbl(
    chunks,
    labels,
    target_labs,
    conserve_ctx = conserve_ctx
  )
}

.fp_dense_path <- function(
  l_inv,
  intensity,
  active_ext,
  y_mat,
  labels,
  fd_labels,
  conserve_ctx = NULL
) {
  if (length(active_ext) == 0L) {
    return(.fp_empty_result(fd_labels))
  }
  mp_act <- .fp_scale_active_rows(l_inv, intensity, active_ext)
  if (!is.null(fd_labels)) {
    items <- sort(unique(labels[["item_cbs_code"]]))
    label_item_idx <- match(labels[["item_cbs_code"]], items)
    rhs <- .fp_build_fd_rhs(y_mat, label_item_idx, length(items))
    if (is.null(rhs)) {
      return(.empty_footprint_by_item())
    }
    fold <- .fp_fold_rhs(rhs, fd_labels[["polity_code"]])
    chunks <- .fp_mul_dense_chunks(mp_act, active_ext, fold$v_u)
    return(.fp_chunks_to_fd_tbl(
      chunks,
      fold,
      labels,
      items,
      fd_labels,
      conserve_ctx = conserve_ctx
    ))
  }

  y_c <- Matrix::drop0(.fp_as_csc(y_mat))
  if (Matrix::nnzero(y_c) == 0L) {
    return(.empty_footprint())
  }
  chunks <- .fp_mul_dense_chunks(mp_act, active_ext, y_c)
  target_labs <- .infer_target_labels(y_c, labels)
  .fp_chunks_to_dir_tbl(
    chunks,
    labels,
    target_labs,
    conserve_ctx = conserve_ctx
  )
}

.fp_scale_active_rows <- function(l_inv, intensity, active_ext) {
  int_act <- intensity[active_ext]
  all_rows <- length(active_ext) == nrow(l_inv)
  if (is.matrix(l_inv)) {
    if (all_rows) {
      return(l_inv * int_act)
    }
    return(l_inv[active_ext, , drop = FALSE] * int_act)
  }
  if (inherits(l_inv, "dgeMatrix")) {
    m_raw <- matrix(l_inv@x, nrow = l_inv@Dim[1L], ncol = l_inv@Dim[2L])
    if (all_rows) {
      return(m_raw * int_act)
    }
    return(m_raw[active_ext, , drop = FALSE] * int_act)
  }
  sub <- if (all_rows) l_inv else l_inv[active_ext, , drop = FALSE]
  mp_sub <- Matrix::Diagonal(n = length(active_ext), x = int_act) %*% sub
  if (methods::is(mp_sub, "sparseMatrix")) {
    return(mp_sub)
  }
  as.matrix(mp_sub)
}

.fp_mul_dense_chunks <- function(mp_act, active_ext, v_mat) {
  n_act <- nrow(mp_act)
  m_cols <- ncol(v_mat)
  b_sz <- max(32L, min(512L, as.integer(floor(8e6 / max(m_cols, 1L)))))
  starts <- seq.int(1L, n_act, by = b_sz)
  out <- vector("list", length(starts))
  for (k in seq_along(starts)) {
    s <- starts[k]
    e <- min(s + b_sz - 1L, n_act)
    block <- if (s == 1L && e == n_act) {
      mp_act
    } else {
      mp_act[s:e, , drop = FALSE]
    }
    out[[k]] <- .fp_extract_mat_pos(block %*% v_mat, active_ext[s:e], 0L)
  }
  out
}

# Build stacked per-(fd_col, target_item) sparse RHS matrix V directly from
# y_mat's CSC slots without per-column slicing.
.fp_build_fd_rhs <- function(y_mat, label_item_idx, n_items) {
  y_c <- .fp_as_csc(y_mat)
  y_x <- y_c@x
  if (length(y_x) == 0L) {
    return(NULL)
  }
  nz <- !is.na(y_x) & y_x != 0
  if (!any(nz)) {
    return(NULL)
  }
  y_i <- y_c@i + 1L
  y_col <- rep.int(seq_len(ncol(y_c)), diff(y_c@p))
  if (!all(nz)) {
    y_i <- y_i[nz]
    y_x <- y_x[nz]
    y_col <- y_col[nz]
  }
  pair_id <- (as.double(y_col) - 1) * n_items + label_item_idx[y_i]
  u_pairs <- sort(unique(pair_id))
  v_j <- match(pair_id, u_pairs)
  v_mat <- Matrix::sparseMatrix(
    i = y_i,
    j = v_j,
    x = y_x,
    dims = c(nrow(y_c), length(u_pairs))
  )
  list(
    v_mat = v_mat,
    fd_col = as.integer((u_pairs - 1) %/% n_items) + 1L,
    item_idx = as.integer((u_pairs - 1) %% n_items) + 1L
  )
}

# Collapse columns of V within the same (consumer_area, target_item, nnz)
# that are exact positive scalar multiples (e.g. food/other_uses/losses
# sharing a trade-share vector), solving once per unique direction.
.fp_fold_rhs <- function(rhs, fd_area_vec) {
  v_mat <- rhs$v_mat
  m_rhs <- ncol(v_mat)
  if (m_rhs <= 1L) {
    return(list(
      v_u = v_mat,
      grp_off = if (m_rhs == 1L) 0L else integer(0L),
      grp_len = if (m_rhs == 1L) 1L else integer(0L),
      mem_fd_col = rhs$fd_col,
      mem_item_idx = rhs$item_idx,
      mem_scale = rep(1, m_rhs)
    ))
  }

  vp <- v_mat@p
  vi <- v_mat@i
  vx <- v_mat@x
  col_len <- diff(vp)
  fd_pol_vec <- as.character(fd_area_vec)
  u_area <- unique(fd_pol_vec)
  area_id <- data.table::chmatch(fd_pol_vec, u_area)[rhs$fd_col]

  # Vectorized pass: pick the column with largest positive sum per
  # (area, item, nnz) group as representative, then test all other columns
  # in one C-level sequence() pass over vi and vx.
  col_sum <- Matrix::colSums(v_mat)
  ord <- order(area_id, rhs$item_idx, col_len, -col_sum, method = "radix")
  s_area <- area_id[ord]
  s_item <- rhs$item_idx[ord]
  s_len <- col_len[ord]
  is_new <- c(
    TRUE,
    s_area[-1L] != s_area[-m_rhs] |
      s_item[-1L] != s_item[-m_rhs] |
      s_len[-1L] != s_len[-m_rhs]
  )
  grp_id <- cumsum(is_new)
  starts <- which(is_new)
  rep_of_ord <- ord[starts[grp_id]]
  cand_pos <- which(ord != rep_of_ord & s_len > 0L)

  folded_into <- seq_len(m_rhs)
  scale_to_rep <- rep(1, m_rhs)
  if (length(cand_pos) > 0L) {
    cands <- ord[cand_pos]
    reps <- rep_of_ord[cand_pos]
    lens <- col_len[cands]
    r_sums <- col_sum[reps]
    c_sums <- col_sum[cands]
    first_r <- vx[vp[reps] + 1L]
    ratios <- ifelse(
      abs(r_sums) > 1e-6 * abs(first_r),
      c_sums / r_sums,
      vx[vp[cands] + 1L] / first_r
    )
    pos_r <- is.finite(ratios) & ratios > 0
    if (any(pos_r)) {
      cands <- cands[pos_r]
      reps <- reps[pos_r]
      lens <- lens[pos_r]
      ratios <- ratios[pos_r]
      idx1 <- sequence(lens, from = vp[reps] + 1L)
      idx2 <- sequence(lens, from = vp[cands] + 1L)
      v1 <- vx[idx1]
      v2 <- vx[idx2]
      r_exp <- rep.int(ratios, lens)
      ok_nz <- (vi[idx1] == vi[idx2]) &
        (abs(v2 - r_exp * v1) <= 1e-14 * pmax(abs(v2), abs(r_exp * v1), 1e-300))
      if (all(ok_nz)) {
        folded_into[cands] <- reps
        scale_to_rep[cands] <- ratios
      } else {
        bad <- unique(rep.int(seq_along(cands), lens)[!ok_nz])
        good <- rep(TRUE, length(cands))
        good[bad] <- FALSE
        if (any(good)) {
          folded_into[cands[good]] <- reps[good]
          scale_to_rep[cands[good]] <- ratios[good]
        }
      }
    }
  }

  u_rep <- sort(unique(folded_into))
  rep_id <- match(folded_into, u_rep)
  m_ord <- order(rep_id)
  grp_len <- tabulate(rep_id, nbins = length(u_rep))
  grp_off <- cumsum(c(0L, grp_len[-length(grp_len)]))
  v_u <- if (length(u_rep) == m_rhs) v_mat else v_mat[, u_rep, drop = FALSE]
  list(
    v_u = v_u,
    grp_off = grp_off,
    grp_len = grp_len,
    mem_fd_col = rhs$fd_col[m_ord],
    mem_item_idx = rhs$item_idx[m_ord],
    mem_scale = scale_to_rep[m_ord]
  )
}

# Partition sectors into exact block-triangular (C, P, S) sets:
# - S: zero rows of A (sinks: final products & inactive sectors)
# - P: non-zero rows of A with zero columns in A_KK (pure primary inputs)
# - C: strongly-coupled core (non-zero row and column in A_KK)
# Under M = (1 + eps) I - A, M^{-1} has closed-form exact blocks for
# S and P, so LU factorisation and solves run only on the smaller core C.
.fp_peel_core <- function(a_mat) {
  a_c <- Matrix::drop0(.fp_as_csc(a_mat))
  n <- nrow(a_c)
  row_has_nz <- tabulate(a_c@i + 1L, nbins = n) > 0L
  k_idx <- which(row_has_nz)
  s_idx <- which(!row_has_nz)
  if (length(k_idx) == 0L) {
    return(list(
      c_idx = integer(0L),
      p_idx = integer(0L),
      s_idx = s_idx,
      a_cc = NULL,
      a_pc = NULL,
      a_cs = NULL,
      a_ps = NULL
    ))
  }
  a_kk <- a_c[k_idx, k_idx, drop = FALSE]
  col_has_nz <- diff(a_kk@p) > 0L
  c_in_k <- which(col_has_nz)
  p_in_k <- which(!col_has_nz)
  c_idx <- k_idx[c_in_k]
  p_idx <- k_idx[p_in_k]
  has_s <- length(s_idx) > 0L
  list(
    c_idx = c_idx,
    p_idx = p_idx,
    s_idx = s_idx,
    a_cc = if (length(c_idx) > 0L) a_kk[c_in_k, c_in_k, drop = FALSE],
    a_pc = if (length(p_idx) > 0L && length(c_idx) > 0L) {
      a_kk[p_in_k, c_in_k, drop = FALSE]
    },
    a_cs = if (length(c_idx) > 0L && has_s) a_c[c_idx, s_idx, drop = FALSE],
    a_ps = if (length(p_idx) > 0L && has_s) a_c[p_idx, s_idx, drop = FALSE]
  )
}

.fp_solve_core <- function(a_mat, intensity, v_u, eps = 1e-10) {
  core <- .fp_peel_core(a_mat)
  inv_1pe <- 1 / (1 + eps)
  inv_1pe2 <- inv_1pe * inv_1pe
  chunks <- list()

  s_ext <- which(
    !is.na(intensity[core$s_idx]) & intensity[core$s_idx] != 0
  )
  if (length(s_ext) > 0L) {
    s_act <- core$s_idx[s_ext]
    fp_s <- Matrix::Diagonal(
      n = length(s_act),
      x = intensity[s_act] * inv_1pe
    ) %*%
      v_u[s_act, , drop = FALSE]
    chunks[[length(chunks) + 1L]] <- .fp_extract_csc_pos(fp_s, s_act, 0L)
  }

  c_ext <- which(
    !is.na(intensity[core$c_idx]) & intensity[core$c_idx] != 0
  )
  p_ext <- which(
    !is.na(intensity[core$p_idx]) & intensity[core$p_idx] != 0
  )
  n_dual <- length(c_ext) + length(p_ext)
  if (n_dual == 0L) {
    return(chunks)
  }

  nc <- length(core$c_idx)
  if (nc == 0L) {
    p_act <- core$p_idx[p_ext]
    fp_p <- v_u[p_act, , drop = FALSE] * inv_1pe
    if (length(core$s_idx) > 0L) {
      fp_p <- fp_p +
        (core$a_ps[p_ext, , drop = FALSE] %*% v_u[core$s_idx, , drop = FALSE]) *
          inv_1pe2
    }
    fp_p <- Matrix::Diagonal(n = length(p_act), x = intensity[p_act]) %*% fp_p
    chunks[[length(chunks) + 1L]] <- .fp_extract_csc_pos(fp_p, p_act, 0L)
    return(chunks)
  }

  # Factor core with fill-in-aware dense vs sparse LU dispatch. Small or
  # already-dense cores use LAPACK dense LU directly; larger sparse cores
  # factor sparsely first and promote to dense LAPACK only when sparse LU
  # fill-in is high enough (>= 12% dense) and n_rhs is large enough to
  # amortize O(nc^3) dense factorization and nc^2 memory.
  use_dual <- n_dual <= ncol(v_u)
  n_rhs <- if (use_dual) n_dual else ncol(v_u)
  core_lu <- .fp_prepare_core_lu(
    core$a_cc,
    eps = eps,
    n_rhs = n_rhs,
    transpose = use_dual
  )
  core_chunks <- if (use_dual) {
    .fp_solve_dual(core, intensity, v_u, c_ext, p_ext, eps, core_lu)
  } else {
    .fp_solve_primal(core, intensity, v_u, c_ext, p_ext, eps, core_lu)
  }
  c(chunks, core_chunks)
}

.fp_prepare_core_lu <- function(a_cc, eps, n_rhs, transpose = FALSE) {
  nc <- nrow(a_cc)
  nc_dbl <- as.double(nc)
  nnz_cc <- as.double(Matrix::nnzero(a_cc))
  go_dense <- nc <= 512L ||
    (nc <= 6000L && nnz_cc >= 0.05 * nc_dbl * nc_dbl)

  if (!go_dense) {
    ia_cc <- .fp_as_csc(Matrix::Diagonal(nc) - a_cc)
    Matrix::diag(ia_cc) <- Matrix::diag(ia_cc) + eps
    lu_s <- Matrix::lu(ia_cc)
    rm(ia_cc)
    nnz_lu <- as.double(Matrix::nnzero(lu_s@L)) +
      as.double(Matrix::nnzero(lu_s@U))
    fill_dens <- nnz_lu / (nc_dbl * nc_dbl)
    if (nc <= 6000L && fill_dens >= 0.12 && n_rhs >= max(256L, nc %/% 4L)) {
      rm(lu_s)
      go_dense <- TRUE
    } else {
      return(list(dense = FALSE, lu_s = lu_s))
    }
  }

  if (isTRUE(transpose)) {
    a_t <- Matrix::t(a_cc)
    a_t@x <- -a_t@x
    m_t <- methods::as(a_t, "unpackedMatrix")
    rm(a_t)
    Matrix::diag(m_t) <- Matrix::diag(m_t) + 1 + eps
    lu_d <- Matrix::lu(m_t)
    rm(m_t)
    return(list(dense = TRUE, lu_d = lu_d))
  }

  m_cc <- -as.matrix(a_cc)
  diag(m_cc) <- diag(m_cc) + 1 + eps
  lu_d <- Matrix::lu(m_cc)
  rm(m_cc)
  list(dense = TRUE, lu_d = lu_d)
}

.fp_add_row_subset <- function(base_mat, add_mat, p_rows, dense) {
  if (!dense && methods::is(base_mat, "sparseMatrix")) {
    emb <- Matrix::sparseMatrix(
      i = p_rows,
      j = seq_along(p_rows),
      x = rep.int(1, length(p_rows)),
      dims = c(nrow(base_mat), length(p_rows)),
      repr = "C"
    )
    return(base_mat + emb %*% add_mat)
  }
  out <- as.matrix(base_mat)
  out[p_rows, ] <- out[p_rows, , drop = FALSE] + as.matrix(add_mat)
  out
}

# Dual (transposed) core solve: solves M_CC^T W = R in row batches of active
# origins and uses matrix-product associativity (W^T A_CS) V_S so V remains
# sparse without A_CS * V_S fill-in.
.fp_solve_dual <- function(
  core,
  intensity,
  v_u,
  c_ext,
  p_ext,
  eps,
  core_lu
) {
  use_dense_lu <- isTRUE(core_lu$dense)
  n_c_ext <- length(c_ext)
  n_p_ext <- length(p_ext)
  n_cp <- n_c_ext + n_p_ext
  inv_1pe <- 1 / (1 + eps)
  inv_1pe2 <- inv_1pe * inv_1pe
  has_s <- length(core$s_idx) > 0L

  rhs_cp <- .fp_dual_rhs(core, intensity, c_ext, p_ext, inv_1pe)
  orig_cp <- c(core$c_idx[c_ext], core$p_idx[p_ext])
  v_c <- v_u[core$c_idx, , drop = FALSE]
  v_s <- if (has_s) v_u[core$s_idx, , drop = FALSE] else NULL
  v_p <- if (n_p_ext > 0L) v_u[core$p_idx[p_ext], , drop = FALSE] else NULL

  if (use_dense_lu) {
    lu_d <- core_lu$lu_d
    a_cs_use <- core$a_cs
    v_c_use <- v_c
    rhs_use <- rhs_cp
  } else {
    lu_s <- core_lu$lu_s
    pc <- lu_s@p + 1L
    qc <- lu_s@q + 1L
    ut_c <- Matrix::t(lu_s@U)
    lt_c <- Matrix::t(lu_s@L)
    a_cs_use <- if (has_s) core$a_cs[pc, , drop = FALSE] else NULL
    v_c_use <- v_c[pc, , drop = FALSE]
    rhs_use <- rhs_cp[qc, , drop = FALSE]
  }

  b_sz <- max(
    32L,
    min(512L, as.integer(floor(8e6 / max(ncol(v_u), nrow(v_u), 1L))))
  )
  starts <- seq.int(1L, n_cp, by = b_sz)
  out <- vector("list", length(starts))

  for (k in seq_along(starts)) {
    s <- starts[k]
    e <- min(s + b_sz - 1L, n_cp)
    rhs_b <- rhs_use[, s:e, drop = FALSE]
    w_b <- if (use_dense_lu) {
      Matrix::solve(lu_d, methods::as(rhs_b, "unpackedMatrix"))
    } else {
      Matrix::solve(
        lt_c,
        Matrix::solve(ut_c, rhs_b, sparse = TRUE),
        sparse = TRUE
      )
    }
    wt_b <- Matrix::t(w_b)
    fp_b <- wt_b %*% v_c_use

    if (has_s) {
      ut_s <- (wt_b %*% a_cs_use) * inv_1pe
      if (e > n_c_ext) {
        p_lo <- max(s, n_c_ext + 1L)
        p_rows <- (p_lo:e) - s + 1L
        p_sub <- p_ext[(p_lo:e) - n_c_ext]
        aps_add <- Matrix::Diagonal(
          n = length(p_sub),
          x = intensity[core$p_idx[p_sub]] * inv_1pe2
        ) %*%
          core$a_ps[p_sub, , drop = FALSE]
        ut_s <- .fp_add_row_subset(ut_s, aps_add, p_rows, use_dense_lu)
      }
      fp_b <- fp_b + ut_s %*% v_s
    }

    if (e > n_c_ext) {
      p_lo <- max(s, n_c_ext + 1L)
      p_rows <- (p_lo:e) - s + 1L
      p_loc <- (p_lo:e) - n_c_ext
      vp_add <- Matrix::Diagonal(
        n = length(p_loc),
        x = intensity[core$p_idx[p_ext[p_loc]]] * inv_1pe
      ) %*%
        v_p[p_loc, , drop = FALSE]
      fp_b <- .fp_add_row_subset(fp_b, vp_add, p_rows, use_dense_lu)
    }

    out[[k]] <- .fp_extract_mat_pos(fp_b, orig_cp[s:e], 0L)
  }
  out
}

.fp_dual_rhs <- function(core, intensity, c_ext, p_ext, inv_1pe) {
  nc <- length(core$c_idx)
  n_c <- length(c_ext)
  n_p <- length(p_ext)
  rhs_c <- if (n_c > 0L) {
    Matrix::sparseMatrix(
      i = c_ext,
      j = seq_len(n_c),
      x = intensity[core$c_idx[c_ext]],
      dims = c(nc, n_c)
    )
  }
  rhs_p <- if (n_p > 0L) {
    Matrix::t(core$a_pc[p_ext, , drop = FALSE]) %*%
      Matrix::Diagonal(n = n_p, x = intensity[core$p_idx[p_ext]] * inv_1pe)
  }
  if (n_c > 0L && n_p > 0L) {
    return(cbind(rhs_c, rhs_p))
  }
  if (n_c > 0L) rhs_c else rhs_p
}

# Primal core solve used when ncol(v_u) < active origins (e.g. direct mode
# with a narrow Y matrix or small fd_labels).
.fp_solve_primal <- function(
  core,
  intensity,
  v_u,
  c_ext,
  p_ext,
  eps,
  core_lu
) {
  use_dense_lu <- isTRUE(core_lu$dense)
  m_u <- ncol(v_u)
  inv_1pe <- 1 / (1 + eps)
  inv_1pe2 <- inv_1pe * inv_1pe
  has_s <- length(core$s_idx) > 0L

  if (use_dense_lu) {
    lu_d <- core_lu$lu_d
  } else {
    lu_s <- core_lu$lu_s
  }

  b_sz <- max(32L, min(512L, as.integer(floor(8e6 / max(nrow(v_u), 1L)))))
  starts <- seq.int(1L, m_u, by = b_sz)
  out <- vector("list", length(starts) * 2L)
  idx_out <- 0L
  c_act <- core$c_idx[c_ext]
  p_act <- core$p_idx[p_ext]

  for (s in starts) {
    e <- min(s + b_sz - 1L, m_u)
    vc_b <- v_u[core$c_idx, s:e, drop = FALSE]
    vs_b <- if (has_s) v_u[core$s_idx, s:e, drop = FALSE] else NULL
    rhs_b <- if (has_s) vc_b + (core$a_cs %*% vs_b) * inv_1pe else vc_b

    x_c <- if (use_dense_lu) {
      as.matrix(Matrix::solve(lu_d, as.matrix(rhs_b)))
    } else {
      Matrix::solve(lu_s, rhs_b)
    }

    if (length(c_ext) > 0L) {
      idx_out <- idx_out + 1L
      out[[idx_out]] <- if (is.matrix(x_c)) {
        .fp_extract_dense_pos(
          x_c[c_ext, , drop = FALSE] * intensity[c_act],
          c_act,
          s - 1L
        )
      } else {
        fp_c <- Matrix::Diagonal(n = length(c_act), x = intensity[c_act]) %*%
          x_c[c_ext, , drop = FALSE]
        .fp_extract_csc_pos(fp_c, c_act, s - 1L)
      }
    }

    if (length(p_ext) > 0L) {
      xp <- (core$a_pc[p_ext, , drop = FALSE] %*% x_c) *
        inv_1pe +
        v_u[p_act, s:e, drop = FALSE] * inv_1pe
      if (has_s) {
        xp <- xp + (core$a_ps[p_ext, , drop = FALSE] %*% vs_b) * inv_1pe2
      }
      idx_out <- idx_out + 1L
      out[[idx_out]] <- if (is.matrix(xp) || methods::is(xp, "denseMatrix")) {
        .fp_extract_dense_pos(as.matrix(xp) * intensity[p_act], p_act, s - 1L)
      } else {
        fp_p <- Matrix::Diagonal(n = length(p_act), x = intensity[p_act]) %*% xp
        .fp_extract_csc_pos(fp_p, p_act, s - 1L)
      }
    }
  }
  out[seq_len(idx_out)]
}

.fp_extract_mat_pos <- function(mat, orig_map, col_offset) {
  if (is.matrix(mat)) {
    return(.fp_extract_dense_pos(mat, orig_map, col_offset))
  }
  if (inherits(mat, "dgeMatrix")) {
    xv <- mat@x
    pos <- which(xv > 0)
    if (length(pos) == 0L) {
      return(NULL)
    }
    nr <- mat@Dim[1L]
    r_loc <- (pos - 1L) %% nr + 1L
    c_loc <- (pos - 1L) %/% nr + 1L
    return(list(
      orig = orig_map[r_loc],
      col = c_loc + col_offset,
      val = xv[pos]
    ))
  }
  if (inherits(mat, "dgCMatrix") || methods::is(mat, "CsparseMatrix")) {
    return(.fp_extract_csc_pos(mat, orig_map, col_offset))
  }
  .fp_extract_dense_pos(as.matrix(mat), orig_map, col_offset)
}

.fp_extract_dense_pos <- function(mat, orig_map, col_offset) {
  pos <- which(mat > 0)
  if (length(pos) == 0L) {
    return(NULL)
  }
  nr <- nrow(mat)
  r_loc <- (pos - 1L) %% nr + 1L
  c_loc <- (pos - 1L) %/% nr + 1L
  list(
    orig = orig_map[r_loc],
    col = c_loc + col_offset,
    val = mat[pos]
  )
}

.fp_extract_csc_pos <- function(mat, orig_map, col_offset) {
  mat <- .fp_as_csc(mat)
  xv <- mat@x
  if (length(xv) == 0L) {
    return(NULL)
  }
  keep <- !is.na(xv) & xv > 0
  if (!any(keep)) {
    return(NULL)
  }
  r_loc <- mat@i[keep] + 1L
  c_all <- rep.int(seq_len(ncol(mat)), diff(mat@p))
  list(
    orig = orig_map[r_loc],
    col = c_all[keep] + col_offset,
    val = xv[keep]
  )
}

.fp_bind_chunks <- function(chunks) {
  chunks <- chunks[!vapply(chunks, is.null, logical(1L))]
  if (length(chunks) == 0L) {
    return(NULL)
  }
  list(
    orig = unlist(lapply(chunks, `[[`, "orig"), use.names = FALSE),
    col = unlist(lapply(chunks, `[[`, "col"), use.names = FALSE),
    val = unlist(lapply(chunks, `[[`, "val"), use.names = FALSE)
  )
}

.fp_chunks_to_fd_tbl <- function(
  chunks,
  fold,
  labels,
  items,
  fd_labels,
  conserve_ctx = NULL
) {
  flat <- .fp_bind_chunks(chunks)
  if (is.null(flat) || length(flat$val) == 0L) {
    return(.empty_footprint_by_item())
  }
  if (!is.null(conserve_ctx)) {
    fold_sum <- if (all(fold$grp_len == 1L)) {
      NULL
    } else {
      grp_id <- rep.int(seq_along(fold$grp_len), fold$grp_len)
      as.numeric(rowsum(fold$mem_scale, grp_id, reorder = FALSE))
    }
    flat <- .fp_apply_conserve_flat(flat, fold_sum, conserve_ctx)
    if (is.null(flat) || length(flat$val) == 0L) {
      return(.empty_footprint_by_item())
    }
  }
  orig <- flat$orig
  col <- flat$col
  val <- flat$val
  rm(flat)

  lens <- fold$grp_len[col]
  if (all(lens == 1L)) {
    pos <- fold$grp_off[col] + 1L
    exp_orig <- orig
    exp_val <- val
  } else {
    exp_orig <- rep.int(orig, lens)
    pos <- sequence(lens, from = fold$grp_off[col] + 1L)
    exp_val <- rep.int(val, lens) * fold$mem_scale[pos]
  }
  rm(orig, col, val, lens)

  if (any(exp_val <= 0)) {
    keep <- exp_val > 0
    exp_orig <- exp_orig[keep]
    pos <- pos[keep]
    exp_val <- exp_val[keep]
    if (length(exp_val) == 0L) {
      return(.empty_footprint_by_item())
    }
  }

  fd_col_idx <- fold$mem_fd_col[pos]
  item_idx <- fold$mem_item_idx[pos]
  rm(pos)

  orig_meta <- .fp_label_meta_vecs(labels)
  targ_meta <- .fp_label_meta_vecs(fd_labels)
  orig_items <- as.integer(labels[["item_cbs_code"]])
  items_int <- as.integer(items)
  fd_names <- fd_labels[["fd_col"]]

  tibble::new_tibble(
    list(
      origin_polity_code = orig_meta$code[exp_orig],
      origin_polity_name = orig_meta$name[exp_orig],
      origin_polity_has_geometry = orig_meta$has_geom[exp_orig],
      origin_item = orig_items[exp_orig],
      target_polity_code = targ_meta$code[fd_col_idx],
      target_polity_name = targ_meta$name[fd_col_idx],
      target_polity_has_geometry = targ_meta$has_geom[fd_col_idx],
      target_item = items_int[item_idx],
      target_fd = fd_names[fd_col_idx],
      value = exp_val
    ),
    nrow = length(exp_val)
  )
}

.fp_chunks_to_dir_tbl <- function(
  chunks,
  labels,
  target_labs,
  conserve_ctx = NULL
) {
  flat <- .fp_bind_chunks(chunks)
  if (is.null(flat) || length(flat$val) == 0L) {
    return(.empty_footprint())
  }
  if (!is.null(conserve_ctx)) {
    flat <- .fp_apply_conserve_flat(flat, NULL, conserve_ctx)
    if (is.null(flat) || length(flat$val) == 0L) {
      return(.empty_footprint())
    }
  }
  orig <- flat$orig
  col <- flat$col
  val <- flat$val
  rm(flat)

  orig_meta <- .fp_label_meta_vecs(labels)
  targ_meta <- .fp_label_meta_vecs(target_labs)
  orig_items <- as.integer(labels[["item_cbs_code"]])
  targ_items <- as.integer(target_labs[["item_cbs_code"]])

  tibble::new_tibble(
    list(
      origin_polity_code = orig_meta$code[orig],
      origin_polity_name = orig_meta$name[orig],
      origin_polity_has_geometry = orig_meta$has_geom[orig],
      origin_item = orig_items[orig],
      target_polity_code = targ_meta$code[col],
      target_polity_name = targ_meta$name[col],
      target_polity_has_geometry = targ_meta$has_geom[col],
      target_item = targ_items[col],
      value = val
    ),
    nrow = length(val)
  )
}

.build_item_grouping <- function(labels, items) {
  item_idx <- match(labels$item_cbs_code, items)
  Matrix::sparseMatrix(
    i = seq_len(nrow(labels)),
    j = item_idx,
    x = rep(1, nrow(labels)),
    dims = c(nrow(labels), length(items))
  )
}

.infer_target_labels <- function(fp_mat, labels) {
  n_cols <- ncol(fp_mat)
  n_rows <- nrow(labels)
  if (n_cols == n_rows) {
    return(.attach_polity_label_meta(labels))
  }

  n_areas <- dplyr::n_distinct(labels$polity_code)
  if (n_cols %% n_areas == 0L) {
    n_fd <- n_cols %/% n_areas
    areas <- sort(unique(as.character(labels$polity_code)))
    return(
      tibble::tibble(
        polity_code = rep(areas, each = n_fd),
        item_cbs_code = rep(NA_integer_, n_cols)
      ) |>
        .attach_polity_label_meta()
    )
  }

  tibble::tibble(
    polity_code = rep(NA_character_, n_cols),
    item_cbs_code = rep(NA_integer_, n_cols),
    reporting_polity_code = rep(NA_character_, n_cols),
    reporting_polity_name = rep(NA_character_, n_cols),
    reporting_polity_has_geometry = rep(NA, n_cols)
  )
}

.conserve_footprint_extensions <- function(
  result,
  labels,
  extensions,
  x_vec,
  output_tol
) {
  if (nrow(result) == 0L || !"value" %in% names(result)) {
    return(result)
  }

  labels <- .ensure_polity_key(labels)
  src_terr <- as.character(labels[["polity_code"]])
  res_terr <- as.character(result[["origin_polity_code"]])
  src_item <- as.integer(labels[["item_cbs_code"]])
  res_item <- as.integer(result[["origin_item"]])

  u_terr <- unique(src_terr)
  u_item <- unique(src_item)
  src_t <- data.table::chmatch(src_terr, u_terr)
  res_t <- data.table::chmatch(res_terr, u_terr)
  src_i <- match(src_item, u_item)
  res_i <- match(res_item, u_item)

  source_value <- ifelse(x_vec <= output_tol, 0, pmax(extensions, 0))
  source_value[is.na(source_value)] <- 0
  raw_val <- result[["value"]]
  res_val <- raw_val
  if (anyNA(res_val)) {
    res_val[is.na(res_val)] <- 0
  }

  n_item <- length(u_item)
  n_pairs_dbl <- as.double(length(u_terr)) * as.double(n_item)
  row_scale <- if (n_pairs_dbl <= .Machine$integer.max) {
    .fp_conserve_scales_int(
      src_t,
      src_i,
      res_t,
      res_i,
      source_value,
      res_val,
      as.integer(n_pairs_dbl),
      n_item
    )
  } else {
    .fp_conserve_scales_dt(src_t, src_i, res_t, res_i, source_value, res_val)
  }

  if (all(row_scale == 1) && !anyNA(raw_val) && all(raw_val > 0)) {
    return(result)
  }
  new_val <- raw_val * row_scale
  result[["value"]] <- new_val
  keep <- !is.na(new_val) & new_val > 0
  if (all(keep)) {
    return(result)
  }
  result[keep, , drop = FALSE]
}

.fp_conserve_scales_int <- function(
  src_t,
  src_i,
  res_t,
  res_i,
  source_value,
  res_val,
  n_pairs,
  n_item
) {
  if (n_pairs == 0L) {
    return(numeric(length(res_val)))
  }
  src_gid <- (src_t - 1L) * n_item + src_i
  res_gid <- (res_t - 1L) * n_item + res_i

  source_totals <- numeric(n_pairs)
  if (anyDuplicated(src_gid) == 0L) {
    source_totals[src_gid] <- source_value
  } else {
    sdt <- data.table::setDT(list(gid = src_gid, value = source_value))[,
      lapply(.SD, sum),
      by = "gid",
      .SDcols = "value"
    ]
    source_totals[sdt[["gid"]]] <- sdt[["value"]]
  }

  rdt <- data.table::setDT(list(gid = res_gid, value = res_val))[,
    lapply(.SD, sum),
    by = "gid",
    .SDcols = "value"
  ]
  g_ids <- rdt[["gid"]]
  g_tot <- rdt[["value"]]
  if (anyNA(g_ids)) {
    ok_id <- !is.na(g_ids)
    g_ids <- g_ids[ok_id]
    g_tot <- g_tot[ok_id]
  }

  scales <- numeric(n_pairs)
  if (length(g_ids) > 0L) {
    s_tot <- source_totals[g_ids]
    valid <- g_tot > 0 & s_tot > 0
    if (any(valid)) {
      vg <- g_ids[valid]
      gt <- g_tot[valid]
      st <- s_tot[valid]
      scales[vg] <- ifelse(gt > st, st / gt, 1)
    }
  }

  row_scale <- scales[res_gid]
  if (anyNA(res_gid)) {
    row_scale[is.na(res_gid)] <- 0
  }
  row_scale
}

.fp_conserve_scales_dt <- function(
  src_t,
  src_i,
  res_t,
  res_i,
  source_value,
  res_val
) {
  sdt <- data.table::setDT(list(k1 = src_t, k2 = src_i, value = source_value))[,
    lapply(.SD, sum),
    by = c("k1", "k2"),
    .SDcols = "value"
  ]
  data.table::setnames(sdt, "value", "src_tot")

  rdt <- data.table::setDT(list(k1 = res_t, k2 = res_i, value = res_val))
  r_tot <- rdt[, lapply(.SD, sum), by = c("k1", "k2"), .SDcols = "value"]
  merged <- merge(r_tot, sdt, by = c("k1", "k2"), all.x = TRUE, sort = FALSE)
  st <- merged[["src_tot"]]
  st[is.na(st)] <- 0
  rt <- merged[["value"]]
  valid <- !is.na(merged[["k1"]]) & !is.na(merged[["k2"]]) & rt > 0 & st > 0
  sc <- numeric(nrow(merged))
  sc[valid] <- ifelse(rt[valid] > st[valid], st[valid] / rt[valid], 1)
  idx <- merged[rdt, on = c("k1", "k2"), which = TRUE]
  out <- sc[idx]
  out[is.na(out)] <- 0
  out
}

.empty_footprint <- function() {
  tibble::tibble(
    origin_polity_code = character(0),
    origin_polity_name = character(0),
    origin_polity_has_geometry = logical(0),
    origin_item = integer(0),
    target_polity_code = character(0),
    target_polity_name = character(0),
    target_polity_has_geometry = logical(0),
    target_item = integer(0),
    value = numeric(0)
  )
}

.empty_footprint_by_item <- function() {
  tibble::tibble(
    origin_polity_code = character(0),
    origin_polity_name = character(0),
    origin_polity_has_geometry = logical(0),
    origin_item = integer(0),
    target_polity_code = character(0),
    target_polity_name = character(0),
    target_polity_has_geometry = logical(0),
    target_item = integer(0),
    target_fd = character(0),
    value = numeric(0)
  )
}

# --- Sparse-vs-dense reconciliation ---

# Warn when the sparse solve cannot be reconciled with the dense
# `l_inv` path. For a non-negative A the spectral radius is bounded
# above by the largest column sum, so a largest column sum below 1
# guarantees a non-negative Leontief inverse and both paths agree
# exactly (given the same A). A column sum >= 1 admits a spectral
# radius >= 1, where the implied inverse can hold negative entries:
# the dense path (`compute_leontief_inverse()`) zeroes them, while the
# sparse solve instead drops the resulting negative embodied flows.
# The two paths then diverge, so this must not be silent (issue #193).
.warn_sparse_dense_divergence <- function(a_mat) {
  max_col_sum <- max(Matrix::colSums(a_mat))
  if (is.finite(max_col_sum) && max_col_sum >= 1) {
    cli::cli_warn(c(
      "!" = "Sparse {.arg z_mat} solve may diverge from the dense
        {.arg l_inv} path.",
      "i" = "Largest A column sum is {signif(max_col_sum, 4)} (>= 1),
        so the implied Leontief inverse can contain negative entries.",
      "i" = "The dense path zeroes them; the sparse path drops the
        resulting negative embodied flows, giving different footprints.",
      "i" = "Below 1 the paths agree exactly. Build {.arg l_inv} with the
        same {.arg max_column_sum} to compare like for like."
    ))
  }
  invisible(a_mat)
}

# --- Sparse LU factorisation with regularisation ---

# Factor (I - A) with a very small diagonal regularisation as a
# numerical fallback. The substantive leakage floor is applied when
# A is constructed in .technical_coefficients().
.factor_ia <- function(ia, eps = 1e-10) {
  Matrix::diag(ia) <- Matrix::diag(ia) + eps
  Matrix::lu(ia)
}

# --- Input validation ---

.validate_footprint_inputs <- function(
  l_inv,
  x_vec,
  y_mat,
  extensions,
  labels,
  z_mat,
  output_tol,
  value_added_floor,
  max_column_sum = 100,
  conserve_extensions
) {
  n <- length(x_vec)

  if (is.null(l_inv) && is.null(z_mat)) {
    cli::cli_abort(
      "Provide either {.arg l_inv} or {.arg z_mat}."
    )
  }
  if (!is.null(l_inv)) {
    .validate_square_mat(l_inv, n, "l_inv")
  }
  if (!is.null(z_mat)) {
    .validate_square_mat(z_mat, n, "z_mat")
  }
  if (nrow(y_mat) != n) {
    cli::cli_abort(
      "{.arg y_mat} must have {n} rows to match
      {.arg x_vec}."
    )
  }
  if (length(extensions) != n) {
    cli::cli_abort(
      "{.arg extensions} length ({length(extensions)})
      must match {.arg x_vec} length ({n})."
    )
  }
  if (nrow(labels) != n) {
    cli::cli_abort(
      "{.arg labels} must have {n} rows to match
      {.arg x_vec}."
    )
  }
  if (
    !is.numeric(output_tol) ||
      length(output_tol) != 1 ||
      is.na(output_tol) ||
      output_tol < 0
  ) {
    cli::cli_abort(
      "{.arg output_tol} must be one non-negative number."
    )
  }
  .validate_value_added_floor(value_added_floor)
  .validate_max_column_sum(max_column_sum)
  if (
    !is.logical(conserve_extensions) ||
      length(conserve_extensions) != 1 ||
      is.na(conserve_extensions)
  ) {
    cli::cli_abort("{.arg conserve_extensions} must be `TRUE` or `FALSE`.")
  }
}

.validate_fd_labels <- function(fd_labels, y_mat) {
  if (is.null(fd_labels)) {
    return(invisible())
  }
  n_fd <- ncol(y_mat)
  if (nrow(fd_labels) != n_fd) {
    cli::cli_abort(c(
      "{.arg fd_labels} must have one row per {.arg y_mat} column.",
      "x" = "{.arg fd_labels} has {nrow(fd_labels)} row{?s} but
        {.arg y_mat} has {n_fd} column{?s}.",
      "i" = "A stale or wrong-year {.arg fd_labels} would otherwise
        silently yield rows with missing target labels."
    ))
  }
  invisible()
}

.validate_square_mat <- function(mat, n, name) {
  is_mat <- is.matrix(mat) || methods::is(mat, "Matrix")
  wrong_size <- nrow(mat) != n || ncol(mat) != n
  if (!is_mat || wrong_size) {
    cli::cli_abort(
      "{.arg {name}} must be a square matrix matching
      {.arg x_vec} length ({n})."
    )
  }
}
