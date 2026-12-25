#' Compute first-use footprint paths.
#'
#' @description
#' Decompose an origin footprint into the first sector that directly uses the
#' origin product before the footprint reaches final demand. This is useful for
#' Sankey views that show paths such as origin product -> first-use area ->
#' first-use product -> final-demand area.
#'
#' The decomposition uses the IO identity \eqn{x = d + A x}. For each selected
#' origin sector \eqn{i} and final-demand target, the origin requirement
#' \eqn{x_i} is split into direct final demand \eqn{d_i} and direct
#' intermediate use \eqn{A_{ij} x_j}. Values are multiplied by the origin
#' extension intensity \eqn{e_i / X_i}.
#'
#' @param z_mat Inter-industry flow matrix from [build_io_model()].
#' @param x_vec Numeric vector of total output per sector.
#' @param y_mat Final demand matrix from [build_io_model()].
#' @param extensions Numeric vector of environmental extensions per sector.
#' @param labels Tibble with `polity_code` and `item_cbs_code` mapping sectors.
#' @param fd_labels Tibble labelling Y columns, from [build_io_model()].
#' @param origin_area Optional vector of `polity_code` values limiting origin
#'   sectors. Values that resolve to no sector are dropped with a warning, and
#'   a call in which nothing resolves aborts instead of returning an empty
#'   table.
#' @param origin_item Optional item code vector limiting origin sectors.
#' @param output_tol Minimum output considered valid when computing extension
#'   intensities.
#' @param value_added_floor Minimum non-intermediate leakage share used when
#'   constructing technical coefficients from `z_mat`.
#' @param max_column_sum Maximum allowed column sum in A. Must match the value
#'   used by [compute_footprint()] (default `100`) so the path decomposition
#'   and the footprint it decomposes share an identical A cap.
#' @param a_denominator Which outputs A divides by. Must match the value
#'   used by [compute_footprint()] (default `"traceable"`, which treats
#'   `x_vec <= output_tol` as no output) so the paths decompose the same A.
#'   See [compute_footprint()] for the alternatives.
#' @param conserve_extensions If `TRUE`, rescale positive paths within each
#'   origin area/item so their sum does not exceed the corresponding positive
#'   extension total.
#' @param min_value Drop paths with values less than or equal to this value
#'   before returning.
#'
#' @return A tibble with `origin_polity_code`, `origin_item`,
#'   `use_polity_code`, `use_item`, `target_polity_code`, `target_item`,
#'   role-specific polity metadata, `target_fd`, `path_type`, and `value`.
#'
#' @export
#'
#' @examples
#' # A two-sector economy: sector 1 (item 10) carries the whole extension and
#' # supplies 50 of intermediate input to sector 2 (item 20). Its footprint
#' # therefore splits into a direct final-demand path and a first-use path
#' # through item 20.
#' z_mat <- matrix(c(0, 50, 0, 0), nrow = 2, byrow = TRUE)
#' x_vec <- c(100, 200)
#' y_mat <- matrix(c(10, 100), nrow = 2)
#' labels <- tibble::tibble(
#'   polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
#'   item_cbs_code = c(10L, 20L)
#' )
#' fd_labels <- tibble::tibble(polity_code = "AFG-1919-2025", fd_col = "food")
#'
#' compute_footprint_paths(
#'   z_mat = z_mat,
#'   x_vec = x_vec,
#'   y_mat = y_mat,
#'   extensions = c(200, 0),
#'   labels = labels,
#'   fd_labels = fd_labels,
#'   conserve_extensions = FALSE
#' ) |>
#'   dplyr::select(origin_item, use_item, target_polity_code, path_type, value)
compute_footprint_paths <- function(
  z_mat,
  x_vec,
  y_mat,
  extensions,
  labels,
  fd_labels,
  origin_area = NULL,
  origin_item = NULL,
  output_tol = 1e-8,
  value_added_floor = 1e-3,
  max_column_sum = 100,
  a_denominator = c("traceable", "nonzero"),
  conserve_extensions = TRUE,
  min_value = 0
) {
  a_denominator <- rlang::arg_match(a_denominator)
  .validate_fp_path_inputs(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    labels,
    fd_labels,
    output_tol,
    value_added_floor,
    max_column_sum,
    conserve_extensions,
    min_value
  )

  norm <- .fp_paths_normalize_labels(labels, fd_labels)
  pol_labels <- norm$labels
  pol_fd_labels <- norm$fd_labels
  origin_idx <- .footprint_path_origin_indices(
    pol_labels,
    extensions,
    x_vec,
    origin_area,
    origin_item,
    output_tol
  )
  if (length(origin_idx) == 0L) {
    return(
      .empty_footprint_paths() |>
        .add_footprint_path_polities(pol_labels, pol_fd_labels) |>
        .fp_attach_legacy_role_areas(
          norm$area_map,
          c("origin", "use", "target")
        ) |>
        whep_carry_access(labels, fd_labels)
    )
  }

  n <- length(x_vec)
  n_fd <- ncol(y_mat)
  cli::cli_inform(c(
    "i" = paste0(
      "Computing first-use footprint paths for ",
      length(origin_idx),
      " origin sector",
      if (length(origin_idx) == 1L) "" else "s",
      "."
    ),
    " " = paste0(
      "Final demand: ",
      n_fd,
      " column",
      if (n_fd == 1L) "" else "s",
      "."
    )
  ))

  intensity <- .extension_intensity(extensions, x_vec, output_tol)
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
  ia <- Matrix::Diagonal(n) - a_mat
  lu_fact <- .factor_ia(ia)

  items <- sort(unique(pol_labels$item_cbs_code))

  cli::cli_inform("  Decomposing first-use paths...")
  paths <- .fp_first_use_all_fd(
    origin_idx = origin_idx,
    intensity = intensity,
    a_mat = a_mat,
    lu_fact = lu_fact,
    y_mat = y_mat,
    labels = pol_labels,
    fd_labels = pol_fd_labels,
    items = items,
    min_value = min_value
  )

  if (nrow(paths) == 0L) {
    return(
      .empty_footprint_paths() |>
        .add_footprint_path_polities(pol_labels, pol_fd_labels) |>
        .fp_attach_legacy_role_areas(
          norm$area_map,
          c("origin", "use", "target")
        ) |>
        whep_carry_access(labels, fd_labels)
    )
  }

  if (isTRUE(conserve_extensions)) {
    paths <- .conserve_footprint_extensions(
      paths,
      pol_labels,
      extensions,
      x_vec,
      output_tol
    )
  }

  keep_pos <- !is.na(paths$value) & paths$value > min_value
  if (!all(keep_pos)) {
    paths <- vctrs::vec_slice(paths, which(keep_pos))
  }
  paths <- paths |>
    .add_footprint_path_polities(pol_labels, pol_fd_labels) |>
    .fp_attach_legacy_role_areas(norm$area_map, c("origin", "use", "target")) |>
    whep_carry_access(labels, fd_labels)

  cli::cli_alert_success(
    "First-use paths complete: {nrow(paths)} non-zero flows."
  )
  paths
}

# Temporary Boundary-1/2 normaliser for footprint & path labels/fd_labels
# (whep#1674, needed until un-migrated tests in test_polity_output_coverage.R
# and test_sjos_n_footprint.R retire in the final closure PR).
# Native `polity_code` inputs pass through with `area_map = NULL`. Legacy
# `area_code`-only labels are resolved once to `polity_code`, stripped of
# `area_code` for pure polity-native internal computation, and paired with a
# `polity_code -> area_code` map for Boundary-2 legacy column attachment.
.fp_paths_normalize_labels <- function(labels, fd_labels = NULL) {
  is_legacy <- is.data.frame(labels) &&
    !rlang::has_name(labels, "polity_code") &&
    rlang::has_name(labels, "area_code")
  if (!is_legacy) {
    pol_labels <- .ensure_polity_key(labels) |>
      .attach_polity_label_meta()
    pol_fd <- if (is.null(fd_labels)) {
      NULL
    } else {
      .ensure_polity_key(fd_labels) |>
        .attach_polity_label_meta()
    }
    return(list(labels = pol_labels, fd_labels = pol_fd, area_map = NULL))
  }

  lab_full <- .add_label_polity_cols(labels)
  lab_pol <- dplyr::coalesce(
    as.character(lab_full$reporting_polity_code),
    as.character(lab_full$area_code)
  )
  map_pol <- lab_pol
  map_area <- as.integer(lab_full$area_code)

  pol_fd <- NULL
  if (!is.null(fd_labels)) {
    fd_is_area <- rlang::has_name(fd_labels, "area_code") &&
      !rlang::has_name(fd_labels, "polity_code")
    fd_full <- if (fd_is_area) {
      .add_label_polity_cols(fd_labels)
    } else {
      .ensure_polity_key(fd_labels) |>
        .attach_polity_label_meta()
    }
    fd_pol <- if (rlang::has_name(fd_full, "polity_code")) {
      as.character(fd_full$polity_code)
    } else {
      dplyr::coalesce(
        as.character(fd_full$reporting_polity_code),
        as.character(fd_full$area_code)
      )
    }
    if (fd_is_area) {
      map_pol <- c(map_pol, fd_pol)
      map_area <- c(map_area, as.integer(fd_full$area_code))
    }
    pol_fd <- fd_full |>
      dplyr::mutate(polity_code = fd_pol) |>
      dplyr::select(-dplyr::any_of(c("area_code", "polity_area_code")))
  }

  keep <- !is.na(map_pol) & !is.na(map_area) & !duplicated(map_pol)
  area_map <- stats::setNames(map_area[keep], map_pol[keep])

  pol_labels <- lab_full |>
    dplyr::mutate(polity_code = lab_pol) |>
    dplyr::select(-dplyr::any_of(c("area_code", "polity_area_code")))

  list(labels = pol_labels, fd_labels = pol_fd, area_map = area_map)
}

# Temporary Boundary-2 helper: attach legacy integer `<role>_area` columns
# before each `<role>_polity_code` only when an un-migrated caller supplied
# legacy `area_code`-only labels.
.fp_attach_legacy_role_areas <- function(tbl, area_map, roles) {
  if (is.null(area_map)) {
    return(tbl)
  }
  out <- tibble::as_tibble(tbl)
  for (role in roles) {
    pol_col <- paste0(role, "_polity_code")
    area_col <- paste0(role, "_area")
    if (!rlang::has_name(out, pol_col) || rlang::has_name(out, area_col)) {
      next
    }
    codes <- as.character(out[[pol_col]])
    vals <- if (length(codes) == 0L) {
      integer(0L)
    } else {
      as.integer(unname(area_map[codes]))
    }
    out[[area_col]] <- vals
    out <- dplyr::relocate(
      out,
      dplyr::all_of(area_col),
      .before = dplyr::all_of(pol_col)
    )
  }
  out
}

.footprint_path_origin_indices <- function(
  labels,
  extensions,
  x_vec,
  origin_area,
  origin_item,
  output_tol
) {
  keep <- extensions > 0 & x_vec > output_tol
  if (!is.null(origin_area)) {
    keep <- keep & .origin_area_selection(labels, origin_area)
  }
  if (!is.null(origin_item)) {
    keep <- keep & labels$item_cbs_code %in% origin_item
  }
  which(keep)
}

.origin_area_selection <- function(labels, origin_area) {
  avail <- unique(as.character(labels$polity_code))
  chr_vals <- as.character(origin_area)
  matched <- !is.na(origin_area) & chr_vals %in% avail
  unmatched <- origin_area[!matched]
  if (length(unmatched) == length(origin_area)) {
    cli::cli_abort(c(
      "{.arg origin_area} matches no sector in {.arg labels}.",
      "x" = "Unresolved: {.val {origin_area}}.",
      "i" = "Values are matched against {.field polity_code}."
    ))
  }
  if (length(unmatched) > 0L) {
    cli::cli_warn(
      "Ignoring {.arg origin_area} values with no sector: {.val {unmatched}}."
    )
  }
  as.character(labels$polity_code) %in% chr_vals[matched]
}

.fp_first_use_all_fd <- function(
  origin_idx,
  intensity,
  a_mat,
  lu_fact,
  y_mat,
  labels,
  fd_labels,
  items,
  min_value
) {
  pos_origins <- origin_idx[intensity[origin_idx] > 0]
  if (length(pos_origins) == 0L) {
    return(.empty_footprint_paths())
  }

  n <- nrow(y_mat)
  n_fd <- ncol(y_mat)
  item_idx <- match(labels$item_cbs_code, items)
  orig_pos_map <- integer(n)
  orig_pos_map[pos_origins] <- seq_along(pos_origins)

  y_csc <- Matrix::drop0(methods::as(y_mat, "CsparseMatrix"))
  y_p <- y_csc@p
  y_i <- y_csc@i
  y_x <- y_csc@x

  edges <- .fp_extract_a_edges(a_mat, pos_origins, intensity)
  n_edges <- length(edges$orig_idx)

  chunks <- list()
  k_chunk <- 0L
  for (j in seq_len(n_fd)) {
    p1 <- y_p[[j]] + 1L
    p2 <- y_p[[j + 1L]]
    if (p1 > p2) {
      next
    }
    ri <- y_i[p1:p2] + 1L
    rx <- y_x[p1:p2]

    op <- orig_pos_map[ri]
    d_sel <- which(op > 0L)
    if (length(d_sel) > 0L) {
      d_orig <- ri[d_sel]
      d_val <- rx[d_sel] * intensity[d_orig]
      d_keep <- which(d_val > min_value)
      if (length(d_keep) > 0L) {
        n_d <- length(d_keep)
        k_chunk <- k_chunk + 1L
        chunks[[k_chunk]] <- list(
          fd_j = rep(j, n_d),
          orig_pos = op[d_sel[d_keep]],
          is_inter = integer(n_d),
          item_pos = item_idx[d_orig[d_keep]],
          use_idx = integer(n_d),
          orig_idx = d_orig[d_keep],
          value = d_val[d_keep]
        )
      }
    }

    if (n_edges == 0L) {
      next
    }

    r_item <- item_idx[ri]
    active_items <- sort(unique(r_item))
    n_act <- length(active_items)
    v_sub <- Matrix::sparseMatrix(
      i = ri,
      j = match(r_item, active_items),
      x = rx,
      dims = c(n, n_act)
    )
    req_active <- as.matrix(Matrix::solve(lu_fact, v_sub))
    req_u <- req_active[edges$u_use, , drop = FALSE]

    chunk_edges <- max(1L, as.integer(2000000L %/% max(1L, n_act)))
    starts <- seq.int(1L, n_edges, by = chunk_edges)
    for (s in starts) {
      e_end <- min(n_edges, s + chunk_edges - 1L)
      e_idx <- s:e_end
      n_c <- length(e_idx)
      contrib <- req_u[edges$use_row[e_idx], , drop = FALSE] *
        edges$weight[e_idx]
      hit <- which(contrib > min_value)
      if (length(hit) > 0L) {
        local_e <- ((hit - 1L) %% n_c) + 1L
        local_k <- ((hit - 1L) %/% n_c) + 1L
        global_e <- e_idx[local_e]
        n_h <- length(hit)
        k_chunk <- k_chunk + 1L
        chunks[[k_chunk]] <- list(
          fd_j = rep(j, n_h),
          orig_pos = edges$orig_pos[global_e],
          is_inter = rep(1L, n_h),
          item_pos = active_items[local_k],
          use_idx = edges$use_idx[global_e],
          orig_idx = edges$orig_idx[global_e],
          value = contrib[hit]
        )
      }
    }
  }

  if (k_chunk == 0L) {
    return(.empty_footprint_paths())
  }
  .fp_materialize_first_use(chunks, labels, fd_labels, items)
}

.fp_extract_a_edges <- function(a_mat, pos_origins, intensity) {
  a_sub <- Matrix::drop0(
    methods::as(a_mat[pos_origins, , drop = FALSE], "CsparseMatrix")
  )
  a_sp <- Matrix::summary(a_sub)
  keep <- a_sp$x > 0
  if (!any(keep)) {
    return(list(
      orig_pos = integer(0L),
      orig_idx = integer(0L),
      use_idx = integer(0L),
      u_use = integer(0L),
      use_row = integer(0L),
      weight = numeric(0L)
    ))
  }
  if (!all(keep)) {
    a_sp <- a_sp[keep, , drop = FALSE]
  }
  ord <- order(a_sp$i, a_sp$j)
  orig_pos <- as.integer(a_sp$i[ord])
  orig_idx <- pos_origins[orig_pos]
  use_idx <- as.integer(a_sp$j[ord])
  u_use <- sort(unique(use_idx))
  list(
    orig_pos = orig_pos,
    orig_idx = orig_idx,
    use_idx = use_idx,
    u_use = u_use,
    use_row = match(use_idx, u_use),
    weight = as.numeric(a_sp$x[ord]) * intensity[orig_idx]
  )
}

.fp_materialize_first_use <- function(chunks, labels, fd_labels, items) {
  dt <- data.table::rbindlist(chunks)
  data.table::setorderv(
    dt,
    c("fd_j", "orig_pos", "is_inter", "item_pos", "use_idx")
  )
  lab_pol <- as.character(labels$polity_code)
  lab_item <- as.integer(labels$item_cbs_code)
  fd_pol <- as.character(fd_labels$polity_code)
  fd_col <- as.character(fd_labels$fd_col)
  items_int <- as.integer(items)

  fd_j <- dt[["fd_j"]]
  orig_idx <- dt[["orig_idx"]]
  use_idx <- dt[["use_idx"]]
  is_inter <- dt[["is_inter"]] == 1L
  target_item <- items_int[dt[["item_pos"]]]
  target_pol <- fd_pol[fd_j]

  use_pol <- target_pol
  use_item <- target_item
  if (any(is_inter)) {
    idx_i <- which(is_inter)
    u_i <- use_idx[idx_i]
    use_pol[idx_i] <- lab_pol[u_i]
    use_item[idx_i] <- lab_item[u_i]
  }

  tibble::new_tibble(
    list(
      origin_polity_code = lab_pol[orig_idx],
      origin_item = lab_item[orig_idx],
      use_polity_code = use_pol,
      use_item = use_item,
      target_polity_code = target_pol,
      target_item = target_item,
      target_fd = fd_col[fd_j],
      path_type = ifelse(is_inter, "intermediate", "final_demand"),
      value = dt[["value"]]
    ),
    nrow = nrow(dt)
  )
}

.validate_fp_path_inputs <- function(
  z_mat,
  x_vec,
  y_mat,
  extensions,
  labels,
  fd_labels,
  output_tol,
  value_added_floor,
  max_column_sum,
  conserve_extensions,
  min_value
) {
  .validate_footprint_inputs(
    l_inv = NULL,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = extensions,
    labels = labels,
    z_mat = z_mat,
    output_tol = output_tol,
    value_added_floor = value_added_floor,
    conserve_extensions = conserve_extensions
  )
  .validate_max_column_sum(max_column_sum)
  if (!is.data.frame(fd_labels) || nrow(fd_labels) != ncol(y_mat)) {
    cli::cli_abort(
      "{.arg fd_labels} must be a data frame with one row per Y column."
    )
  }
  has_fd_key <- rlang::has_name(fd_labels, "polity_code") ||
    rlang::has_name(fd_labels, "area_code")
  missing_fd <- c(
    if (!has_fd_key) "polity_code" else character(0L),
    setdiff("fd_col", names(fd_labels))
  )
  if (length(missing_fd) > 0L) {
    cli::cli_abort(
      "{.arg fd_labels} is missing column{?s}: {.field {missing_fd}}."
    )
  }
  if (
    !is.numeric(min_value) ||
      length(min_value) != 1 ||
      is.na(min_value) ||
      min_value < 0
  ) {
    cli::cli_abort("{.arg min_value} must be one non-negative number.")
  }
  .validate_value_added_floor(value_added_floor)
}

.empty_footprint_paths <- function() {
  tibble::tibble(
    origin_polity_code = character(0),
    origin_polity_name = character(0),
    origin_polity_has_geometry = logical(0),
    origin_item = integer(0),
    use_polity_code = character(0),
    use_polity_name = character(0),
    use_polity_has_geometry = logical(0),
    use_item = integer(0),
    target_polity_code = character(0),
    target_polity_name = character(0),
    target_polity_has_geometry = logical(0),
    target_item = integer(0),
    target_fd = character(0),
    path_type = character(0),
    value = numeric(0)
  )
}

.add_footprint_path_polities <- function(paths, labels, fd_labels) {
  use_labels <- dplyr::bind_rows(
    .attach_polity_label_meta(labels),
    .attach_polity_label_meta(fd_labels)
  )
  paths |>
    .add_role_polity_meta(labels, "origin") |>
    .add_role_polity_meta(use_labels, "use") |>
    .add_role_polity_meta(fd_labels, "target")
}

#' Compute final-product footprint paths.
#'
#' @description
#' Decompose an origin footprint by the area and item of the product supplied
#' to final demand. This adds the missing FABIO-viewer style phase between
#' origin product and final-demand area: origin product -> supplied product
#' area -> supplied product -> final-demand area.
#'
#' Unlike [compute_footprint_paths()], this does not show the first direct
#' intermediate input. It shows the downstream product row in `Y` whose final
#' demand carries the origin footprint.
#'
#' @inheritParams compute_footprint_paths
#'
#' @return A tibble with `origin_polity_code`, `origin_item`,
#'   `product_polity_code`, `product_item`, `target_polity_code`,
#'   role-specific polity metadata, `target_fd`, and `value`.
#'
#' @export
#'
#' @examples
#' # Same two-sector economy as [compute_footprint_paths()], decomposed by the
#' # product that reaches final demand instead of by the first intermediate
#' # use. The path totals of the two functions agree with each other and with
#' # [compute_footprint()] under a shared `max_column_sum`.
#' z_mat <- matrix(c(0, 50, 0, 0), nrow = 2, byrow = TRUE)
#' labels <- tibble::tibble(
#'   polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
#'   item_cbs_code = c(10L, 20L)
#' )
#'
#' compute_fp_product_paths(
#'   z_mat = z_mat,
#'   x_vec = c(100, 200),
#'   y_mat = matrix(c(10, 100), nrow = 2),
#'   extensions = c(200, 0),
#'   labels = labels,
#'   fd_labels = tibble::tibble(polity_code = "AFG-1919-2025", fd_col = "food"),
#'   conserve_extensions = FALSE
#' ) |>
#'   dplyr::select(origin_item, product_polity_code, product_item, value)
compute_fp_product_paths <- function(
  z_mat,
  x_vec,
  y_mat,
  extensions,
  labels,
  fd_labels,
  origin_area = NULL,
  origin_item = NULL,
  output_tol = 1e-8,
  value_added_floor = 1e-3,
  max_column_sum = 100,
  a_denominator = c("traceable", "nonzero"),
  conserve_extensions = TRUE,
  min_value = 0
) {
  a_denominator <- rlang::arg_match(a_denominator)
  .validate_fp_path_inputs(
    z_mat,
    x_vec,
    y_mat,
    extensions,
    labels,
    fd_labels,
    output_tol,
    value_added_floor,
    max_column_sum,
    conserve_extensions,
    min_value
  )

  norm <- .fp_paths_normalize_labels(labels, fd_labels)
  pol_labels <- norm$labels
  pol_fd_labels <- norm$fd_labels
  origin_idx <- .footprint_path_origin_indices(
    pol_labels,
    extensions,
    x_vec,
    origin_area,
    origin_item,
    output_tol
  )
  if (length(origin_idx) == 0L) {
    return(
      .empty_footprint_product_paths() |>
        .add_fp_product_polities(pol_labels, pol_fd_labels) |>
        .fp_attach_legacy_role_areas(
          norm$area_map,
          c("origin", "product", "target")
        ) |>
        whep_carry_access(labels, fd_labels)
    )
  }

  n <- length(x_vec)
  n_fd <- ncol(y_mat)
  cli::cli_inform(c(
    "i" = paste0(
      "Computing final-product footprint paths for ",
      length(origin_idx),
      " origin sector",
      if (length(origin_idx) == 1L) "" else "s",
      "."
    ),
    " " = paste0(
      "Final demand: ",
      n_fd,
      " column",
      if (n_fd == 1L) "" else "s",
      "."
    )
  ))

  intensity <- .extension_intensity(extensions, x_vec, output_tol)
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
  ia_t <- Matrix::t(Matrix::Diagonal(n) - a_mat)
  lu_fact <- .factor_ia(ia_t)

  cli::cli_inform("  Decomposing final-product paths...")
  paths <- .fp_product_all_origins(
    origin_idx = origin_idx,
    intensity = intensity,
    lu_fact = lu_fact,
    y_mat = y_mat,
    labels = pol_labels,
    fd_labels = pol_fd_labels,
    min_value = min_value
  )

  if (nrow(paths) == 0L) {
    return(
      .empty_footprint_product_paths() |>
        .add_fp_product_polities(pol_labels, pol_fd_labels) |>
        .fp_attach_legacy_role_areas(
          norm$area_map,
          c("origin", "product", "target")
        ) |>
        whep_carry_access(labels, fd_labels)
    )
  }

  if (isTRUE(conserve_extensions)) {
    paths <- .conserve_footprint_extensions(
      paths,
      pol_labels,
      extensions,
      x_vec,
      output_tol
    )
  }

  keep_pos <- !is.na(paths$value) & paths$value > min_value
  if (!all(keep_pos)) {
    paths <- vctrs::vec_slice(paths, which(keep_pos))
  }
  paths <- paths |>
    .add_fp_product_polities(pol_labels, pol_fd_labels) |>
    .fp_attach_legacy_role_areas(
      norm$area_map,
      c("origin", "product", "target")
    ) |>
    whep_carry_access(labels, fd_labels)

  cli::cli_alert_success(
    "Final-product paths complete: {nrow(paths)} non-zero flows."
  )
  paths
}

.fp_product_all_origins <- function(
  origin_idx,
  intensity,
  lu_fact,
  y_mat,
  labels,
  fd_labels,
  min_value
) {
  pos_origins <- origin_idx[intensity[origin_idx] > 0]
  if (length(pos_origins) == 0L) {
    return(.empty_footprint_product_paths())
  }

  y_sp <- Matrix::summary(Matrix::drop0(methods::as(y_mat, "CsparseMatrix")))
  if (nrow(y_sp) == 0L) {
    return(.empty_footprint_product_paths())
  }
  yi <- as.integer(y_sp$i)
  yj <- as.integer(y_sp$j)
  yx <- as.numeric(y_sp$x)

  n <- nrow(y_mat)
  n_orig <- length(pos_origins)
  batch_size <- 64L
  chunks <- list()
  k_chunk <- 0L

  starts <- seq.int(1L, n_orig, by = batch_size)
  for (s in starts) {
    b_end <- min(n_orig, s + batch_size - 1L)
    b_orig <- pos_origins[s:b_end]
    n_b <- length(b_orig)
    rhs <- Matrix::sparseMatrix(
      i = b_orig,
      j = seq_len(n_b),
      x = rep(1, n_b),
      dims = c(n, n_b)
    )
    l_block <- as.matrix(Matrix::solve(lu_fact, rhs))
    for (b in seq_len(n_b)) {
      o_idx <- b_orig[[b]]
      weights <- l_block[, b] * intensity[[o_idx]]
      if (all(weights == 0)) {
        next
      }
      vals <- weights[yi] * yx
      keep <- which(vals > min_value)
      if (length(keep) > 0L) {
        k_chunk <- k_chunk + 1L
        chunks[[k_chunk]] <- list(
          orig_idx = rep(o_idx, length(keep)),
          prod_idx = yi[keep],
          fd_j = yj[keep],
          value = vals[keep]
        )
      }
    }
  }

  if (k_chunk == 0L) {
    return(.empty_footprint_product_paths())
  }
  .fp_materialize_product(chunks, labels, fd_labels)
}

.fp_materialize_product <- function(chunks, labels, fd_labels) {
  dt <- data.table::rbindlist(chunks)
  lab_pol <- as.character(labels$polity_code)
  lab_item <- as.integer(labels$item_cbs_code)
  fd_pol <- as.character(fd_labels$polity_code)
  fd_col <- as.character(fd_labels$fd_col)

  orig_idx <- dt[["orig_idx"]]
  prod_idx <- dt[["prod_idx"]]
  fd_j <- dt[["fd_j"]]
  tibble::new_tibble(
    list(
      origin_polity_code = lab_pol[orig_idx],
      origin_item = lab_item[orig_idx],
      product_polity_code = lab_pol[prod_idx],
      product_item = lab_item[prod_idx],
      target_polity_code = fd_pol[fd_j],
      target_fd = fd_col[fd_j],
      value = dt[["value"]]
    ),
    nrow = nrow(dt)
  )
}

.empty_footprint_product_paths <- function() {
  tibble::tibble(
    origin_polity_code = character(0),
    origin_polity_name = character(0),
    origin_polity_has_geometry = logical(0),
    origin_item = integer(0),
    product_polity_code = character(0),
    product_polity_name = character(0),
    product_polity_has_geometry = logical(0),
    product_item = integer(0),
    target_polity_code = character(0),
    target_polity_name = character(0),
    target_polity_has_geometry = logical(0),
    target_fd = character(0),
    value = numeric(0)
  )
}

.add_fp_product_polities <- function(paths, labels, fd_labels) {
  paths |>
    .add_role_polity_meta(labels, "origin") |>
    .add_role_polity_meta(labels, "product") |>
    .add_role_polity_meta(fd_labels, "target")
}

#' Add a final-demand product-area stage to footprints.
#'
#' @description
#' Split footprint rows by the polity that supplied the final-demand product,
#' using shares from `y_mat`. This preserves the standard footprint totals
#' while adding a FABIO-viewer style phase:
#' origin product -> product/supplier polity -> product -> final-demand polity.
#'
#' This is a compact global-view helper. It does not recompute the full
#' origin-sector by product-sector Leontief cube. Instead, each existing
#' footprint row is allocated over the product-polity shares observed in final
#' demand for the same `target_polity_code`, `target_fd`, and `target_item`.
#'
#' @param footprints Footprint table from [compute_footprint()] with
#'   `target_polity_code`, `target_item`, `target_fd`, and `value`.
#' @param y_mat Final demand matrix from [build_io_model()].
#' @param labels Tibble mapping Y rows to `polity_code` and `item_cbs_code`.
#' @param fd_labels Tibble mapping Y columns to `polity_code` and `fd_col`.
#' @param max_product_areas Maximum number of supplier/product polities to keep
#'   separately for each final-demand polity, item, and demand category. Smaller
#'   supplier polities are grouped into `other_area_name`.
#' @param other_area_name Label for grouped supplier/product polities.
#' @param min_share Drop split paths smaller than this percentage of the total
#'   input footprint value. Use 0 to keep all split paths.
#'
#' @return `footprints` with `product_polity_code`, `product_polity_name`,
#'   `product_polity_has_geometry`, `product_area_name`, `product_item`, and
#'   `product_share` columns. `value` is replaced by the split path value.
#'
#' @export
#'
#' @examples
#' # One footprint row of 100, split over the two polities that supply item 20
#' # to the final demand of ARM-1991-2025 in the shares observed in `y_mat`
#' # (80 / 20).
#' footprints <- tibble::tibble(
#'   origin_polity_code = "ARM-1991-2025",
#'   origin_item = 10L,
#'   target_polity_code = "ARM-1991-2025",
#'   target_polity_name = "Armenia",
#'   target_item = 20L,
#'   target_fd = "food",
#'   value = 100
#' )
#'
#' add_footprint_product_stage(
#'   footprints = footprints,
#'   y_mat = Matrix::Matrix(c(80, 20), nrow = 2, sparse = TRUE),
#'   labels = tibble::tibble(
#'     polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
#'     item_cbs_code = c(20L, 20L)
#'   ),
#'   fd_labels = tibble::tibble(polity_code = "ARM-1991-2025", fd_col = "food")
#' ) |>
#'   dplyr::select(origin_item, product_polity_code, product_share, value)
add_footprint_product_stage <- function(
  footprints,
  y_mat,
  labels,
  fd_labels,
  max_product_areas = 5,
  other_area_name = "Other",
  min_share = 0
) {
  .validate_add_stage_inputs(
    footprints,
    y_mat,
    labels,
    fd_labels,
    max_product_areas,
    other_area_name,
    min_share
  )
  pol_labels <- .ensure_polity_key(labels) |>
    .attach_polity_label_meta()
  pol_fd_labels <- .ensure_polity_key(fd_labels) |>
    .attach_polity_label_meta()
  fp_norm <- tibble::as_tibble(footprints)

  total <- sum(fp_norm$value, na.rm = TRUE)
  min_value <- total * min_share / 100
  shares <- .fd_product_polity_shares(
    y_mat,
    pol_labels,
    pol_fd_labels,
    max_product_areas,
    other_area_name
  )

  fp_cols <- names(fp_norm)
  group_cols <- c(
    setdiff(fp_cols, "value"),
    "product_polity_code",
    "product_area_name",
    "product_item"
  )
  out_cols <- c(group_cols, "value", "product_share")

  fp_dt <- data.table::as.data.table(fp_norm)
  shares_dt <- data.table::as.data.table(shares)
  joined <- shares_dt[
    fp_dt,
    on = c("target_polity_code", "target_fd", "product_item" = "target_item"),
    allow.cartesian = TRUE
  ]

  na_share <- is.na(joined$product_share)
  if (any(na_share)) {
    fallback_nm <- if ("target_polity_name" %in% names(joined)) {
      joined[["target_polity_name"]][na_share]
    } else {
      joined[["target_polity_code"]][na_share]
    }
    data.table::set(
      joined,
      i = which(na_share),
      j = "product_area_name",
      value = fallback_nm
    )
    data.table::set(
      joined,
      i = which(na_share),
      j = "product_share",
      value = 1
    )
  }
  na_prod <- is.na(joined$product_polity_code)
  if (any(na_prod)) {
    data.table::set(
      joined,
      i = which(na_prod),
      j = "product_polity_code",
      value = joined[["target_polity_code"]][na_prod]
    )
  }
  data.table::set(joined, j = "target_item", value = joined[["product_item"]])
  data.table::set(
    joined,
    j = "value",
    value = joined[["value"]] * joined[["product_share"]]
  )
  joined <- joined[!is.na(value) & value > min_value]

  if (nrow(joined) == 0L) {
    empty <- tibble::new_tibble(
      as.list(joined[0L, out_cols, with = FALSE]),
      nrow = 0L
    )
    return(
      .add_fp_stage_meta(empty, pol_labels, pol_fd_labels) |>
        whep_carry_access(footprints, labels, fd_labels)
    )
  }

  result <- joined[,
    .(
      value = sum(value, na.rm = TRUE),
      product_share = data.table::first(product_share)
    ),
    by = group_cols
  ]
  data.table::setorderv(result, "value", order = -1L)
  out <- tibble::new_tibble(
    as.list(result[, out_cols, with = FALSE]),
    nrow = nrow(result)
  )
  .add_fp_stage_meta(out, pol_labels, pol_fd_labels) |>
    whep_carry_access(footprints, labels, fd_labels)
}

.add_fp_stage_meta <- function(table, labels, fd_labels) {
  out <- tibble::as_tibble(table)
  if ("origin_polity_code" %in% names(out)) {
    out <- .add_role_polity_meta(out, labels, "origin")
  }
  out |>
    .add_role_polity_meta(labels, "product") |>
    .add_role_polity_meta(fd_labels, "target")
}

.fd_product_polity_shares <- function(
  y_mat,
  labels,
  fd_labels,
  max_product_areas,
  other_area_name
) {
  y_sp <- Matrix::summary(methods::as(y_mat, "CsparseMatrix"))
  if (nrow(y_sp) == 0L) {
    return(tibble::tibble(
      target_polity_code = character(0),
      target_fd = character(0),
      product_item = integer(0),
      product_polity_code = character(0),
      product_area_name = character(0),
      product_share = numeric(0)
    ))
  }

  lab_codes <- as.character(labels$polity_code)
  lab_keep <- !is.na(lab_codes) & !duplicated(lab_codes)
  u_pol_codes <- lab_codes[lab_keep]
  u_pol_names <- if (rlang::has_name(labels, "reporting_polity_name")) {
    labels$reporting_polity_name[lab_keep]
  } else {
    lab_meta <- .attach_polity_label_meta(labels)
    lab_meta$reporting_polity_name[lab_keep]
  }

  keep <- y_sp$x > 0
  y_sp <- y_sp[keep, , drop = FALSE]
  if (nrow(y_sp) == 0L) {
    return(tibble::tibble(
      target_polity_code = character(0),
      target_fd = character(0),
      product_item = integer(0),
      product_polity_code = character(0),
      product_area_name = character(0),
      product_share = numeric(0)
    ))
  }

  y_dt <- data.table::data.table(
    target_polity_code = as.character(fd_labels$polity_code[y_sp$j]),
    target_fd = as.character(fd_labels$fd_col[y_sp$j]),
    product_polity_code = lab_codes[y_sp$i],
    product_item = as.integer(labels$item_cbs_code[y_sp$i]),
    x = as.numeric(y_sp$x)
  )
  y_dt <- y_dt[,
    .(product_value = sum(x, na.rm = TRUE)),
    by = c(
      "target_polity_code",
      "target_fd",
      "product_item",
      "product_polity_code"
    )
  ]
  data.table::setorderv(
    y_dt,
    c(
      "target_polity_code",
      "target_fd",
      "product_item",
      "product_value",
      "product_polity_code"
    ),
    order = c(1L, 1L, 1L, -1L, 1L)
  )
  y_dt[,
    product_total := sum(product_value, na.rm = TRUE),
    by = c("target_polity_code", "target_fd", "product_item")
  ]
  ranks <- data.table::rowidv(
    y_dt,
    cols = c("target_polity_code", "target_fd", "product_item")
  )
  over_max <- ranks > max_product_areas
  if (any(over_max)) {
    data.table::set(
      y_dt,
      i = which(over_max),
      j = "product_polity_code",
      value = NA_character_
    )
  }
  p_idx <- data.table::chmatch(y_dt[["product_polity_code"]], u_pol_codes)
  pnames <- u_pol_names[p_idx]
  pnames[is.na(pnames)] <- other_area_name
  data.table::set(y_dt, j = "product_area_name", value = pnames)
  y_dt <- y_dt[,
    .(
      product_value = sum(product_value, na.rm = TRUE),
      product_total = data.table::first(product_total)
    ),
    by = c(
      "target_polity_code",
      "target_fd",
      "product_item",
      "product_polity_code",
      "product_area_name"
    )
  ]
  data.table::set(
    y_dt,
    j = "product_share",
    value = data.table::fifelse(
      y_dt[["product_total"]] > 0,
      y_dt[["product_value"]] / y_dt[["product_total"]],
      0
    )
  )
  out_cols <- c(
    "target_polity_code",
    "target_fd",
    "product_item",
    "product_polity_code",
    "product_area_name",
    "product_share"
  )
  tibble::new_tibble(
    as.list(y_dt[, out_cols, with = FALSE]),
    nrow = nrow(y_dt)
  )
}

.validate_add_stage_inputs <- function(
  footprints,
  y_mat,
  labels,
  fd_labels,
  max_product_areas,
  other_area_name,
  min_share
) {
  if (!is.data.frame(footprints)) {
    cli::cli_abort("{.arg footprints} must be a data frame.")
  }
  required <- c("target_polity_code", "target_item", "target_fd", "value")
  missing <- setdiff(required, names(footprints))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg footprints} is missing column{?s}: {.field {missing}}."
    )
  }
  if (!is.numeric(footprints$value)) {
    cli::cli_abort("{.field value} must be numeric.")
  }
  if (!methods::is(y_mat, "Matrix") && !is.matrix(y_mat)) {
    cli::cli_abort("{.arg y_mat} must be a matrix.")
  }
  if (nrow(labels) != nrow(y_mat)) {
    cli::cli_abort(
      "{.arg labels} must have one row per row of {.arg y_mat}."
    )
  }
  if (!is.data.frame(fd_labels) || nrow(fd_labels) != ncol(y_mat)) {
    cli::cli_abort(
      "{.arg fd_labels} must have one row per column of {.arg y_mat}."
    )
  }
  missing_labels <- setdiff(c("polity_code", "item_cbs_code"), names(labels))
  if (length(missing_labels) > 0L) {
    cli::cli_abort(
      "{.arg labels} is missing column{?s}: {.field {missing_labels}}."
    )
  }
  missing_fd <- setdiff(c("polity_code", "fd_col"), names(fd_labels))
  if (length(missing_fd) > 0L) {
    cli::cli_abort(
      "{.arg fd_labels} is missing column{?s}: {.field {missing_fd}}."
    )
  }
  if (
    !is.numeric(max_product_areas) ||
      length(max_product_areas) != 1L ||
      is.na(max_product_areas) ||
      max_product_areas < 1
  ) {
    cli::cli_abort(
      "{.arg max_product_areas} must be one positive number."
    )
  }
  if (
    !is.character(other_area_name) ||
      length(other_area_name) != 1L ||
      is.na(other_area_name) ||
      !nzchar(other_area_name)
  ) {
    cli::cli_abort(
      "{.arg other_area_name} must be one non-empty string."
    )
  }
  if (
    !is.numeric(min_share) ||
      length(min_share) != 1L ||
      is.na(min_share) ||
      min_share < 0
  ) {
    cli::cli_abort("{.arg min_share} must be one non-negative number.")
  }
}
