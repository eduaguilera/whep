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
#' @param labels Tibble with `area_code` and `item_cbs_code` mapping sectors.
#' @param fd_labels Tibble labelling Y columns, from [build_io_model()].
#' @param origin_area Optional vector limiting origin sectors. Each value is
#'   matched against `labels$area_code` -- the LEGACY numeric area code -- and a
#'   value that matches no `area_code` is then resolved through the polity
#'   vocabulary of [polity_area_crosswalk], so a `polity_area_code` (`206`, the
#'   Sudan aggregation bucket) or a `polity_code` (`"SDN-2011-2025"`) selects
#'   the area codes it covers. Legacy codes keep their legacy meaning. Values
#'   that resolve to no sector are dropped with a warning, and a call in which
#'   nothing resolves aborts instead of returning an empty table.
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
#' @return A tibble with `origin_area`, `origin_item`, `use_area`, `use_item`,
#'   `target_area`, `target_item`, role-specific polity metadata,
#'   `target_fd`, `path_type`, and `value`.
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
#'   area_code = c(1L, 1L),
#'   item_cbs_code = c(10L, 20L)
#' )
#' fd_labels <- tibble::tibble(area_code = 2L, fd_col = "food")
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
#'   dplyr::select(origin_item, use_item, target_area, path_type, value)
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
    output_tol,
    area_map = norm$area_map
  )
  if (length(origin_idx) == 0L) {
    return(
      .empty_footprint_paths() |>
        .add_footprint_path_polities(pol_labels, pol_fd_labels) |>
        .fp_attach_legacy_role_areas(
          norm$area_map,
          c("origin", "use", "target")
        )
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
  g_mat <- .build_item_grouping(pol_labels, items)

  cli::cli_inform("  Decomposing first-use paths...")
  paths <- purrr::map(seq_len(n_fd), function(j) {
    .footprint_paths_one_fd_col(
      origin_idx,
      intensity,
      a_mat,
      lu_fact,
      y_mat[, j],
      g_mat,
      pol_labels,
      items,
      pol_fd_labels$polity_code[j],
      pol_fd_labels$fd_col[j],
      min_value
    )
  }) |>
    dplyr::bind_rows()

  if (nrow(paths) == 0L) {
    return(
      .empty_footprint_paths() |>
        .add_footprint_path_polities(pol_labels, pol_fd_labels) |>
        .fp_attach_legacy_role_areas(
          norm$area_map,
          c("origin", "use", "target")
        )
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

  paths <- paths |>
    dplyr::filter(.data$value > min_value) |>
    .add_footprint_path_polities(pol_labels, pol_fd_labels) |>
    .fp_attach_legacy_role_areas(norm$area_map, c("origin", "use", "target"))

  cli::cli_alert_success(
    "First-use paths complete: {nrow(paths)} non-zero flows."
  )
  paths
}

# Boundary-1 normaliser for footprint path labels/fd_labels (whep#1674).
# Native `polity_code` inputs pass through with `area_map = NULL`. Legacy
# `area_code` labels are resolved once to `polity_code`, stripped of `area_code`
# for pure polity-native internal computation, and paired with a `polity_code ->
# area_code` map for Boundary-2 legacy column attachment.
.fp_paths_normalize_labels <- function(labels, fd_labels) {
  is_legacy <- is.data.frame(labels) &&
    rlang::has_name(labels, "area_code")
  if (!is_legacy) {
    pol_labels <- .ensure_polity_key(labels) |>
      .attach_polity_label_meta()
    pol_fd <- .ensure_polity_key(fd_labels) |>
      .attach_polity_label_meta()
    return(list(labels = pol_labels, fd_labels = pol_fd, area_map = NULL))
  }

  lab_full <- .add_label_polity_cols(labels)
  fd_full <- if (rlang::has_name(fd_labels, "area_code")) {
    .add_label_polity_cols(fd_labels)
  } else {
    .ensure_polity_key(fd_labels) |>
      .attach_polity_label_meta()
  }

  lab_pol <- dplyr::coalesce(
    as.character(lab_full$reporting_polity_code),
    as.character(lab_full$area_code)
  )
  fd_pol <- if (rlang::has_name(fd_full, "polity_code")) {
    as.character(fd_full$polity_code)
  } else {
    dplyr::coalesce(
      as.character(fd_full$reporting_polity_code),
      as.character(fd_full$area_code)
    )
  }

  map_pol <- c(
    lab_pol,
    if (rlang::has_name(fd_full, "area_code")) fd_pol else character(0L)
  )
  map_area <- c(
    as.integer(lab_full$area_code),
    if (rlang::has_name(fd_full, "area_code")) {
      as.integer(fd_full$area_code)
    } else {
      integer(0L)
    }
  )
  keep <- !is.na(map_pol) & !is.na(map_area) & !duplicated(map_pol)
  area_map <- stats::setNames(map_area[keep], map_pol[keep])

  pol_labels <- lab_full |>
    dplyr::mutate(polity_code = lab_pol) |>
    dplyr::select(-dplyr::any_of(c("area_code", "polity_area_code")))
  pol_fd <- fd_full |>
    dplyr::mutate(polity_code = fd_pol) |>
    dplyr::select(-dplyr::any_of(c("area_code", "polity_area_code")))

  list(labels = pol_labels, fd_labels = pol_fd, area_map = area_map)
}

# Boundary-2 helper: attach legacy integer `<role>_area` columns before each
# `<role>_polity_code` only when the caller supplied legacy `area_code` labels.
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
  output_tol,
  area_map = NULL
) {
  keep <- extensions > 0 & x_vec > output_tol
  if (!is.null(origin_area)) {
    keep <- keep & .origin_area_selection(labels, origin_area, area_map)
  }
  if (!is.null(origin_item)) {
    keep <- keep & labels$item_cbs_code %in% origin_item
  }
  which(keep)
}

.origin_area_selection <- function(labels, origin_area, area_map = NULL) {
  avail <- unique(as.character(labels$polity_code))
  resolved <- purrr::map(origin_area, function(val) {
    if (is.na(val)) {
      return(character(0L))
    }
    chr <- as.character(val)
    if (chr %in% avail) {
      return(chr)
    }
    if (!is.null(area_map)) {
      hits <- names(area_map)[as.character(unname(area_map)) == chr]
      hits <- intersect(hits, avail)
      if (length(hits) > 0L) {
        return(hits)
      }
    }
    character(0L)
  })
  unmatched <- origin_area[purrr::map_int(resolved, length) == 0L]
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
  as.character(labels$polity_code) %in% unlist(resolved)
}

.footprint_paths_one_fd_col <- function(
  origin_idx,
  intensity,
  a_mat,
  lu_fact,
  y_vec,
  g_mat,
  labels,
  items,
  consumer_polity,
  fd_col,
  min_value
) {
  y_vec <- as.numeric(y_vec)
  if (all(y_vec == 0)) {
    return(NULL)
  }

  v_mat <- Matrix::Diagonal(x = y_vec) %*% g_mat
  req_mat <- Matrix::solve(lu_fact, v_mat)

  purrr::map(origin_idx, function(i) {
    if (intensity[i] <= 0) {
      return(NULL)
    }
    dplyr::bind_rows(
      .footprint_direct_paths(
        i,
        intensity[i],
        v_mat,
        labels,
        items,
        consumer_polity,
        fd_col,
        min_value
      ),
      .footprint_intermediate_paths(
        i,
        intensity[i],
        a_mat,
        req_mat,
        labels,
        items,
        consumer_polity,
        fd_col,
        min_value
      )
    )
  }) |>
    dplyr::bind_rows()
}

.footprint_direct_paths <- function(
  origin_idx,
  intensity,
  v_mat,
  labels,
  items,
  consumer_polity,
  fd_col,
  min_value
) {
  direct <- Matrix::summary(
    methods::as(v_mat[origin_idx, , drop = FALSE], "CsparseMatrix")
  )
  if (nrow(direct) == 0L) {
    return(NULL)
  }
  direct$value <- direct$x * intensity
  direct <- direct[direct$value > min_value, , drop = FALSE]
  if (nrow(direct) == 0L) {
    return(NULL)
  }

  target_items <- as.integer(items[direct$j])
  tibble::tibble(
    origin_polity_code = as.character(labels$polity_code[origin_idx]),
    origin_item = as.integer(labels$item_cbs_code[origin_idx]),
    use_polity_code = as.character(consumer_polity),
    use_item = target_items,
    target_polity_code = as.character(consumer_polity),
    target_item = target_items,
    target_fd = fd_col,
    path_type = "final_demand",
    value = direct$value
  )
}

.footprint_intermediate_paths <- function(
  origin_idx,
  intensity,
  a_mat,
  req_mat,
  labels,
  items,
  consumer_polity,
  fd_col,
  min_value
) {
  a_row <- Matrix::summary(
    methods::as(a_mat[origin_idx, , drop = FALSE], "CsparseMatrix")
  )
  if (nrow(a_row) == 0L) {
    return(NULL)
  }
  a_row <- a_row[a_row$x > 0, , drop = FALSE]
  if (nrow(a_row) == 0L) {
    return(NULL)
  }

  use_idx <- a_row$j
  req_use <- req_mat[use_idx, , drop = FALSE]
  contrib <- Matrix::Diagonal(x = as.numeric(a_row$x) * intensity) %*%
    req_use
  contrib <- Matrix::drop0(methods::as(contrib, "CsparseMatrix"))
  sp <- Matrix::summary(contrib)
  if (nrow(sp) == 0L) {
    return(NULL)
  }
  sp <- sp[sp$x > min_value, , drop = FALSE]
  if (nrow(sp) == 0L) {
    return(NULL)
  }

  actual_use_idx <- use_idx[sp$i]
  tibble::tibble(
    origin_polity_code = as.character(labels$polity_code[origin_idx]),
    origin_item = as.integer(labels$item_cbs_code[origin_idx]),
    use_polity_code = as.character(labels$polity_code[actual_use_idx]),
    use_item = as.integer(labels$item_cbs_code[actual_use_idx]),
    target_polity_code = as.character(consumer_polity),
    target_item = as.integer(items[sp$j]),
    target_fd = fd_col,
    path_type = "intermediate",
    value = sp$x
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
#' @return A tibble with `origin_area`, `origin_item`, `product_area`,
#'   `product_item`, `target_area`, role-specific polity metadata,
#'   `target_fd`, and `value`.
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
#'   area_code = c(1L, 1L),
#'   item_cbs_code = c(10L, 20L)
#' )
#'
#' compute_fp_product_paths(
#'   z_mat = z_mat,
#'   x_vec = c(100, 200),
#'   y_mat = matrix(c(10, 100), nrow = 2),
#'   extensions = c(200, 0),
#'   labels = labels,
#'   fd_labels = tibble::tibble(area_code = 2L, fd_col = "food"),
#'   conserve_extensions = FALSE
#' ) |>
#'   dplyr::select(origin_item, product_area, product_item, value)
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
    output_tol,
    area_map = norm$area_map
  )
  if (length(origin_idx) == 0L) {
    return(
      .empty_footprint_product_paths() |>
        .add_fp_product_polities(pol_labels, pol_fd_labels) |>
        .fp_attach_legacy_role_areas(
          norm$area_map,
          c("origin", "product", "target")
        )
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
  paths <- purrr::map(origin_idx, function(i) {
    .fp_paths_one_origin(
      i,
      intensity[i],
      lu_fact,
      y_mat,
      pol_labels,
      pol_fd_labels,
      min_value
    )
  }) |>
    dplyr::bind_rows()

  if (nrow(paths) == 0L) {
    return(
      .empty_footprint_product_paths() |>
        .add_fp_product_polities(pol_labels, pol_fd_labels) |>
        .fp_attach_legacy_role_areas(
          norm$area_map,
          c("origin", "product", "target")
        )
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

  paths <- paths |>
    dplyr::filter(.data$value > min_value) |>
    .add_fp_product_polities(pol_labels, pol_fd_labels) |>
    .fp_attach_legacy_role_areas(
      norm$area_map,
      c("origin", "product", "target")
    )

  cli::cli_alert_success(
    "Final-product paths complete: {nrow(paths)} non-zero flows."
  )
  paths
}

.fp_paths_one_origin <- function(
  origin_idx,
  intensity,
  lu_fact,
  y_mat,
  labels,
  fd_labels,
  min_value
) {
  if (intensity <= 0) {
    return(NULL)
  }

  n <- nrow(y_mat)
  unit <- Matrix::sparseVector(
    i = origin_idx,
    x = 1,
    length = n
  )
  l_row <- as.numeric(Matrix::solve(lu_fact, unit))
  weights <- l_row * intensity
  if (all(weights == 0)) {
    return(NULL)
  }

  purrr::map(seq_len(ncol(y_mat)), function(j) {
    y_col <- Matrix::summary(
      methods::as(y_mat[, j, drop = FALSE], "CsparseMatrix")
    )
    if (nrow(y_col) == 0L) {
      return(NULL)
    }
    y_col$value <- weights[y_col$i] * y_col$x
    y_col <- y_col[y_col$value > min_value, , drop = FALSE]
    if (nrow(y_col) == 0L) {
      return(NULL)
    }

    tibble::tibble(
      origin_polity_code = as.character(labels$polity_code[origin_idx]),
      origin_item = as.integer(labels$item_cbs_code[origin_idx]),
      product_polity_code = as.character(labels$polity_code[y_col$i]),
      product_item = as.integer(labels$item_cbs_code[y_col$i]),
      target_polity_code = as.character(fd_labels$polity_code[j]),
      target_fd = fd_labels$fd_col[j],
      value = y_col$value
    )
  }) |>
    dplyr::bind_rows()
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
#' Split footprint rows by the area that supplied the final-demand product,
#' using shares from `y_mat`. This preserves the standard footprint totals
#' while adding a FABIO-viewer style phase:
#' origin product -> product/supplier area -> product -> final-demand area.
#'
#' This is a compact global-view helper. It does not recompute the full
#' origin-sector by product-sector Leontief cube. Instead, each existing
#' footprint row is allocated over the product-area shares observed in final
#' demand for the same `target_area`, `target_fd`, and `target_item`.
#'
#' @param footprints Footprint table from [compute_footprint()] with
#'   `target_area`, `target_item`, `target_fd`, and `value`.
#' @param y_mat Final demand matrix from [build_io_model()].
#' @param labels Tibble mapping Y rows to `area_code` and `item_cbs_code`.
#' @param fd_labels Tibble mapping Y columns to `area_code` and `fd_col`.
#' @param max_product_areas Maximum number of supplier/product areas to keep
#'   separately for each final-demand area, item, and demand category. Smaller
#'   supplier areas are grouped into `other_area_name`.
#' @param other_area_name Label for grouped supplier/product areas.
#' @param min_share Drop split paths smaller than this percentage of the total
#'   input footprint value. Use 0 to keep all split paths.
#'
#' @return `footprints` with `product_area`, `product_area_name`,
#'   `product_item`, and `product_share` columns. `value` is replaced by the
#'   split path value.
#'
#' @export
#'
#' @examples
#' # One footprint row of 100, split over the two areas that supply item 20 to
#' # the final demand of area 1 in the shares observed in `y_mat` (80 / 20).
#' footprints <- tibble::tibble(
#'   origin_area = 1L,
#'   origin_item = 10L,
#'   target_area = 1L,
#'   target_area_name = "Target",
#'   target_item = 20L,
#'   target_fd = "food",
#'   value = 100
#' )
#'
#' add_footprint_product_stage(
#'   footprints = footprints,
#'   y_mat = Matrix::Matrix(c(80, 20), nrow = 2, sparse = TRUE),
#'   labels = tibble::tibble(
#'     area_code = c(1L, 2L),
#'     item_cbs_code = c(20L, 20L)
#'   ),
#'   fd_labels = tibble::tibble(area_code = 1L, fd_col = "food")
#' ) |>
#'   dplyr::select(origin_item, product_area, product_share, value)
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
  norm <- .fp_paths_normalize_labels(labels, fd_labels)
  pol_labels <- norm$labels
  pol_fd_labels <- norm$fd_labels
  fp_norm <- .fp_stage_normalize_footprints(footprints, norm$area_map)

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
  name_col <- if ("target_polity_name" %in% fp_cols) {
    "target_polity_name"
  } else {
    "target_area_name"
  }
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
    fallback_nm <- if (name_col %in% names(joined)) {
      joined[[name_col]][na_share]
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
  joined[, "target_item" := .SD[[1L]], .SDcols = "product_item"]
  joined[,
    "value" := .SD[[1L]] * .SD[[2L]],
    .SDcols = c("value", "product_share")
  ]
  joined <- joined[!is.na(joined$value) & joined$value > min_value]

  if (nrow(joined) == 0L) {
    empty <- tibble::as_tibble(joined[0L, out_cols, with = FALSE])
    return(
      empty |>
        .add_fp_stage_meta(pol_labels, pol_fd_labels) |>
        .fp_attach_legacy_role_areas(
          norm$area_map,
          c("origin", "product", "target")
        )
    )
  }

  result <- joined[,
    .(
      value = sum(.SD[[1L]], na.rm = TRUE),
      product_share = data.table::first(.SD[[2L]])
    ),
    by = group_cols,
    .SDcols = c("value", "product_share")
  ]
  data.table::setorderv(result, "value", order = -1L)
  result[, out_cols, with = FALSE] |>
    tibble::as_tibble() |>
    .add_fp_stage_meta(pol_labels, pol_fd_labels) |>
    .fp_attach_legacy_role_areas(
      norm$area_map,
      c("origin", "product", "target")
    )
}

.fp_stage_normalize_footprints <- function(footprints, area_map) {
  out <- tibble::as_tibble(footprints)
  if (is.null(area_map)) {
    return(out)
  }
  area_to_pol <- stats::setNames(
    names(area_map),
    as.character(unname(area_map))
  )
  for (role in c("origin", "target")) {
    area_col <- paste0(role, "_area")
    pol_col <- paste0(role, "_polity_code")
    if (rlang::has_name(out, area_col) && !rlang::has_name(out, pol_col)) {
      out[[pol_col]] <- unname(area_to_pol[as.character(out[[area_col]])])
      out <- dplyr::relocate(
        out,
        dplyr::all_of(pol_col),
        .after = dplyr::all_of(area_col)
      )
    }
  }
  out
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

  lab_meta <- .attach_polity_label_meta(labels)
  pol_idx <- match(
    as.character(labels$polity_code),
    as.character(lab_meta$polity_code)
  )
  pol_names <- stats::setNames(
    lab_meta$reporting_polity_name[pol_idx],
    as.character(labels$polity_code)
  )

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
    product_polity_code = as.character(labels$polity_code[y_sp$i]),
    product_item = as.integer(labels$item_cbs_code[y_sp$i]),
    x = as.numeric(y_sp$x)
  )
  y_dt <- y_dt[,
    .(product_value = sum(.SD[[1L]], na.rm = TRUE)),
    by = c(
      "target_polity_code",
      "target_fd",
      "product_item",
      "product_polity_code"
    ),
    .SDcols = "x"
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
    `:=`(
      product_total = sum(.SD[[1L]], na.rm = TRUE),
      product_area_rank = seq_len(.N)
    ),
    by = c("target_polity_code", "target_fd", "product_item"),
    .SDcols = "product_value"
  ]
  over_max <- y_dt$product_area_rank > max_product_areas
  if (any(over_max)) {
    data.table::set(
      y_dt,
      i = which(over_max),
      j = "product_polity_code",
      value = NA_character_
    )
  }
  pnames <- unname(pol_names[y_dt$product_polity_code])
  pnames[is.na(pnames)] <- other_area_name
  y_dt[, "product_area_name" := pnames]
  y_dt <- y_dt[,
    .(
      product_value = sum(.SD[[1L]], na.rm = TRUE),
      product_total = data.table::first(.SD[[2L]])
    ),
    by = c(
      "target_polity_code",
      "target_fd",
      "product_item",
      "product_polity_code",
      "product_area_name"
    ),
    .SDcols = c("product_value", "product_total")
  ]
  y_dt[,
    "product_share" := data.table::fifelse(
      .SD[[2L]] > 0,
      .SD[[1L]] / .SD[[2L]],
      0
    ),
    .SDcols = c("product_value", "product_total")
  ]
  tibble::as_tibble(y_dt[,
    c(
      "target_polity_code",
      "target_fd",
      "product_item",
      "product_polity_code",
      "product_area_name",
      "product_share"
    ),
    with = FALSE
  ])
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
  is_legacy <- is.data.frame(labels) && rlang::has_name(labels, "area_code")
  target_col <- if (is_legacy) "target_area" else "target_polity_code"
  required <- c(target_col, "target_item", "target_fd", "value")
  missing <- setdiff(required, names(footprints))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg footprints} is missing column{?s}: {.field {missing}}."
    )
  }
  if (is_legacy && !"target_area_name" %in% names(footprints)) {
    cli::cli_abort(
      "{.arg footprints} must include {.field target_area_name}."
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
  key_col <- if (is_legacy) "area_code" else "polity_code"
  missing_labels <- setdiff(c(key_col, "item_cbs_code"), names(labels))
  if (length(missing_labels) > 0L) {
    cli::cli_abort(
      "{.arg labels} is missing column{?s}: {.field {missing_labels}}."
    )
  }
  has_fd_key <- rlang::has_name(fd_labels, "polity_code") ||
    rlang::has_name(fd_labels, "area_code")
  missing_fd <- c(
    if (!has_fd_key) key_col else character(0L),
    setdiff("fd_col", names(fd_labels))
  )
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
