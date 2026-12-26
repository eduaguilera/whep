#' Compute a footprint end-to-end from an extension table.
#'
#' @description
#' Trace a long-format environmental extension table through the supply chain
#' for one or more years and return a tidy footprint. This wraps the three
#' steps that the footprint driver scripts used to repeat inline: build (or
#' reuse) the input-output model with [build_io_model()], align the extension
#' to each year's sector labels with [align_extension()], and trace it with
#' [compute_footprint()].
#'
#' The `extension` table is the output of any `build_*_extension()` builder,
#' such as [build_grassland_land_extension()] or
#' [build_livestock_ghg_extension()]: rows keyed by `year`, `polity_code` and
#' `item_cbs_code`, with the pressure magnitude in `value_col`.
#'
#' @param extension Long-format extension tibble with columns `year`,
#'   `polity_code`, `item_cbs_code` and the column named by `value_col`.
#' @param years Years to compute. Defaults to the distinct years present in
#'   `extension`. Ignored when `io` is supplied.
#' @param io Optional pre-built [build_io_model()] result (a tibble with one
#'   row per year). Supply it to reuse one model across several extensions
#'   instead of rebuilding it. When `NULL` (default), it is built for `years`.
#' @param method Co-product allocation method passed to [build_io_model()],
#'   `"mass"` (default) or `"value"`. Ignored when `io` is supplied (the model
#'   already encodes its allocation).
#' @param value_col Name of the extension magnitude column, `"impact_u"` by
#'   default.
#' @param project_fabio If `TRUE`, project the resulting footprint onto FABIO's
#'   `polity_area_code` export buckets (Boundary-2 projection, summing folded
#'   members while conserving totals). Defaults to `FALSE`.
#' @param ... Further arguments passed to [compute_footprint()] (e.g.
#'   `conserve_extensions`, `report_conservation`).
#'
#' @return A tibble of footprint flows as returned by [compute_footprint()],
#'   with an added `year` column.
#'
#' @export
#'
#' @examples
#' io <- tibble::tibble(
#'   year = 2000L,
#'   Z = list(matrix(c(0, 5, 10, 0), nrow = 2)),
#'   X = list(c(100, 200)),
#'   Y = list(matrix(c(85, 195), ncol = 1)),
#'   labels = list(tibble::tibble(
#'     index = 1:2,
#'     polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
#'     item_cbs_code = c(1L, 2L)
#'   )),
#'   fd_labels = list(tibble::tibble(
#'     polity_code = "ARM-1991-2025",
#'     fd_col = "food"
#'   ))
#' )
#' extension <- tibble::tibble(
#'   year = 2000L,
#'   polity_code = "ARM-1991-2025",
#'   item_cbs_code = c(1L, 2L),
#'   impact_u = c(50, 30)
#' )
#' build_footprint(extension, io = io)
build_footprint <- function(
  extension,
  years = NULL,
  io = NULL,
  method = c("mass", "value"),
  value_col = "impact_u",
  project_fabio = FALSE,
  ...
) {
  method <- rlang::arg_match(method)
  if (!rlang::is_bool(project_fabio)) {
    cli::cli_abort("{.arg project_fabio} must be `TRUE` or `FALSE`.")
  }
  orig_ext <- extension
  extension <- .ext_enter_polity(extension)
  extension <- .check_extension_table(extension, value_col)
  check_inputs_supplied(
    extension,
    stats::setNames(value_col, "extension magnitude"),
    details = c(
      i = "Every sector would be charged zero, and
           {.fn assert_footprint_invariants} would report the result as
           conserved, because zero satisfies a conservation identity."
    )
  )
  if (is.null(io)) {
    if (is.null(years)) {
      years <- sort(unique(extension[["year"]]))
    }
    io <- build_io_model(years = years, method = method)
  }
  .check_io_model(io)

  if (nrow(io) == 0L) {
    out <- .empty_build_footprint(io[["year"]][0L]) |>
      whep_carry_access(orig_ext, extension, io)
    if (isTRUE(project_fabio)) {
      return(.project_fp_to_fabio(out))
    }
    return(out)
  }

  io_years <- io[["year"]]
  u_io_yrs <- unique(io_years)
  yr_pos <- match(extension[["year"]], u_io_yrs)
  keep_yr <- !is.na(yr_pos) & !is.na(extension[["polity_code"]])
  ext_pol <- as.character(extension[["polity_code"]])
  ext_item <- as.integer(extension[["item_cbs_code"]])
  ext_val <- extension[[value_col]]
  yr_idx_list <- vector("list", length(u_io_yrs))
  if (any(keep_yr)) {
    hit_rows <- which(keep_yr)
    split_rows <- split(hit_rows, yr_pos[hit_rows])
    yr_idx_list[as.integer(names(split_rows))] <- split_rows
  }
  io_to_u <- match(io_years, u_io_yrs)
  io_labels <- io[["labels"]]
  aligned <- vector("list", length(io_years))
  for (i in seq_along(io_years)) {
    rows <- yr_idx_list[[io_to_u[[i]]]]
    if (is.null(rows)) {
      aligned[[i]] <- .align_extension_core(
        character(0L),
        integer(0L),
        numeric(0L),
        io_labels[[i]],
        io_years[[i]]
      )
    } else {
      aligned[[i]] <- .align_extension_core(
        ext_pol[rows],
        ext_item[rows],
        ext_val[rows],
        io_labels[[i]],
        io_years[[i]]
      )
    }
  }
  .check_extension_reach(aligned, io_years)

  out_list <- purrr::pmap(
    list(io_years, io$Z, io$X, io$Y, io_labels, io$fd_labels, aligned),
    function(yr, z_mat, x_vec, y_mat, labels, fd_labels, ext_vec) {
      res <- compute_footprint(
        z_mat = z_mat,
        x_vec = x_vec,
        y_mat = y_mat,
        extensions = ext_vec,
        labels = labels,
        fd_labels = fd_labels,
        ...
      )
      res[["year"]] <- rep(yr, nrow(res))
      res
    }
  )
  out <- dplyr::bind_rows(out_list) |>
    whep_carry_access(orig_ext, extension, io)

  if (isTRUE(project_fabio)) {
    return(.project_fp_to_fabio(out))
  }
  out
}

.empty_build_footprint <- function(year_ptype = integer()) {
  out <- .empty_footprint_by_item()
  out[["method_a_denominator"]] <- character()
  out[["year"]] <- year_ptype
  out
}

# Boundary-2 projection of a footprint tibble onto FABIO's `polity_area_code`
# buckets for both origin and target polities, conserving total `value`.
.project_fp_to_fabio <- function(fp) {
  orig_fp <- fp
  if (data.table::is.data.table(fp)) {
    fp <- tibble::new_tibble(as.list(data.table::copy(fp)), nrow = nrow(fp))
  }
  year_col <- if (rlang::has_name(fp, "year")) "year" else NULL
  active_yr <- .validate_fabio_proj_args(
    fp,
    value_cols = NULL,
    polity_col = "origin_polity_code",
    year_col = year_col
  )
  .validate_fabio_proj_args(
    fp,
    value_cols = "value",
    polity_col = "target_polity_code",
    year_col = year_col
  )
  lookup <- .fabio_region_lookup()
  drop_step1 <- c(
    "origin_area",
    "origin_polity_code",
    "origin_polity_area_code",
    "origin_polity_name",
    "origin_polity_has_geometry",
    "target_area",
    "target_polity_area_code",
    "target_polity_name",
    "target_polity_has_geometry"
  )
  kept_step1 <- setdiff(names(fp), drop_step1)
  other_cols <- setdiff(
    c(kept_step1, "origin_polity_area_code"),
    c("target_polity_code", active_yr, "value")
  )
  group_cols <- c("target_polity_area_code", active_yr, other_cols)
  all_cols <- c(group_cols, "value")
  leading <- c(
    "year",
    "origin_polity_area_code",
    "origin_item",
    "target_polity_area_code",
    "target_item",
    "target_fd",
    "value"
  )
  final_order <- c(
    intersect(leading, all_cols),
    setdiff(all_cols, leading)
  )
  n <- nrow(fp)
  if (n == 0L) {
    empty_cols <- vector("list", length(final_order))
    names(empty_cols) <- final_order
    for (nm in final_order) {
      if (nm %in% c("origin_polity_area_code", "target_polity_area_code")) {
        empty_cols[[nm]] <- integer(0L)
      } else {
        empty_cols[[nm]] <- fp[[nm]][0L]
      }
    }
    return(whep_carry_access(
      tibble::new_tibble(empty_cols, nrow = 0L),
      orig_fp
    ))
  }
  lk_pol <- lookup[["polity_code"]]
  lk_area <- lookup[["polity_area_code"]]
  orig_area <- lk_area[data.table::chmatch(
    as.character(fp[["origin_polity_code"]]),
    lk_pol
  )]
  targ_area <- lk_area[data.table::chmatch(
    as.character(fp[["target_polity_code"]]),
    lk_pol
  )]
  val <- fp[["value"]]
  dt_cols <- vector("list", length(group_cols) + 1L)
  names(dt_cols) <- c(group_cols, "value")
  for (nm in group_cols) {
    if (identical(nm, "origin_polity_area_code")) {
      dt_cols[[nm]] <- orig_area
    } else if (identical(nm, "target_polity_area_code")) {
      dt_cols[[nm]] <- targ_area
    } else {
      dt_cols[[nm]] <- fp[[nm]]
    }
  }
  dt_cols[["value"]] <- val
  has_na <- anyNA(val)
  if (has_na) {
    dt_cols[[".nn"]] <- as.integer(!is.na(val))
  }
  dt <- data.table::as.data.table(dt_cols)
  if (has_na) {
    agg <- dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = group_cols,
      .SDcols = c("value", ".nn")
    ]
    all_na <- agg[[".nn"]] == 0L
    if (any(all_na)) {
      v_out <- agg[["value"]]
      v_out[all_na] <- val[NA_integer_]
      data.table::set(agg, j = "value", value = v_out)
    }
    data.table::set(agg, j = ".nn", value = NULL)
  } else {
    agg <- dt[, list(value = sum(value)), by = group_cols]
  }
  data.table::setcolorder(agg, final_order)
  data.table::setDF(agg)
  attr(agg, ".internal.selfref") <- NULL
  whep_carry_access(tibble::new_tibble(agg, nrow = nrow(agg)), orig_fp)
}

# Issue whep#1034: `align_extension()` zero-fills every sector that an
# extension does not reach, which is right, since a land extension does not
# charge a livestock sector.
# What it cannot distinguish is an extension that reaches NOTHING, because its
# keys were built on a vocabulary the IO model does not share, or because its
# own upstream label vanished. That state is invisible downstream by
# construction: the footprint is a zero vector, and
# `assert_footprint_invariants()` reports every origin "ok" and `rel_loss = 0`,
# because zero is conserved exactly.
#
# Reaching nothing in EVERY year is not an answer and aborts. Reaching nothing
# in some years is ordinary -- an extension's span is routinely shorter than the
# model's -- so that warns and names the years, rather than stopping a
# multi-decade run over its first decade.
.check_extension_reach <- function(aligned, years) {
  empty <- years[purrr::map_lgl(aligned, \(v) !any(v != 0, na.rm = TRUE))]
  if (length(empty) == 0L) {
    return(invisible(aligned))
  }
  reach <- c(
    x = "An extension that matches no sector is a zero footprint, and a zero
         footprint passes every conservation check there is."
  )
  if (length(empty) == length(years)) {
    cli::cli_abort(
      c(
        "The extension reaches no sector of the input-output model in any of
         its {length(years)} year{?s}.",
        reach,
        i = "Check that {.field polity_code} and {.field item_cbs_code} are on
             the same vocabulary as {.fn build_io_model}'s labels, and that the
             extension's own inputs arrived."
      ),
      class = "whep_absent_input",
      absent = "extension reach"
    )
  }
  shown <- utils::head(sort(empty), 6L)
  cli::cli_warn(
    c(
      "The extension reaches no sector in {length(empty)} of
       {length(years)} {cli::qty(length(empty))}year{?s}, including
       {.val {shown}}.",
      reach,
      i = "Expected where the extension's span is shorter than the model's."
    ),
    class = "whep_absent_input",
    absent = as.character(empty)
  )
  invisible(aligned)
}

#' Align an extension table to input-output sector labels.
#'
#' @description
#' Turn a long-format extension table into the dense per-sector numeric vector
#' that [compute_footprint()] expects, ordered to match a single year's
#' `labels` from [build_io_model()]. Sectors absent from the extension are
#' filled with zero, and extension rows outside the model are dropped. Rows
#' sharing a `(polity_code, item_cbs_code)` are summed.
#'
#' @param extension Long-format extension tibble with `year`, `polity_code`,
#'   `item_cbs_code` and the column named by `value_col`.
#' @param labels One year's `labels` tibble from [build_io_model()], with
#'   `polity_code`, `item_cbs_code` and `index` columns.
#' @param year Year to select from `extension`.
#' @param value_col Name of the extension magnitude column, `"impact_u"` by
#'   default.
#'
#' @return A numeric vector with one entry per row of `labels`, ordered by the
#'   label `index`.
#'
#' @export
#'
#' @examples
#' extension <- tibble::tibble(
#'   year = 2000L,
#'   polity_code = "ARM-1991-2025",
#'   item_cbs_code = 10L,
#'   impact_u = 5
#' )
#' labels <- tibble::tibble(
#'   index = 1:2,
#'   polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
#'   item_cbs_code = c(10L, 20L)
#' )
#' align_extension(extension, labels, 2000L)
align_extension <- function(extension, labels, year, value_col = "impact_u") {
  if (!is.numeric(year) || length(year) != 1L || !is.finite(year)) {
    cli::cli_abort(
      "{.arg year} must be a single finite number.",
      class = "whep_error_invalid_year"
    )
  }
  extension <- .ext_enter_polity(extension)
  extension <- .check_extension_table(extension, value_col)
  keep <- extension[["year"]] == year & !is.na(extension[["polity_code"]])
  if (!any(keep)) {
    return(.align_extension_core(
      character(0L),
      integer(0L),
      numeric(0L),
      labels,
      year
    ))
  }
  .align_extension_core(
    as.character(extension[["polity_code"]][keep]),
    as.integer(extension[["item_cbs_code"]][keep]),
    extension[[value_col]][keep],
    labels,
    year
  )
}

.align_extension_core <- function(ext_pol, ext_item, ext_val, labels, year) {
  labels <- .normalize_align_labels(labels, year)
  idx_col <- labels[["index"]]
  lab_pol <- as.character(labels[["polity_code"]])
  lab_item <- as.integer(labels[["item_cbs_code"]])
  n_lab <- length(lab_pol)
  if (n_lab > 1L && !isFALSE(is.unsorted(idx_col))) {
    ord <- order(idx_col, na.last = TRUE)
    lab_pol <- lab_pol[ord]
    lab_item <- lab_item[ord]
  }
  out <- numeric(n_lab)
  if (n_lab == 0L || length(ext_pol) == 0L) {
    return(out)
  }
  u_pol <- unique(lab_pol[!is.na(lab_pol)])
  u_item <- unique(lab_item[!is.na(lab_item)])
  n_pol <- length(u_pol)
  n_item <- length(u_item)
  if (n_pol == 0L || n_item == 0L) {
    return(out)
  }
  ep <- data.table::chmatch(ext_pol, u_pol)
  ei <- match(ext_item, u_item)
  ev <- as.numeric(ext_val)
  keep <- !is.na(ep) & !is.na(ei) & !is.na(ev)
  if (!any(keep)) {
    return(out)
  }
  ep <- ep[keep]
  ei <- ei[keep]
  ev <- ev[keep]
  lp <- data.table::chmatch(lab_pol, u_pol)
  li <- match(lab_item, u_item)
  if (as.double(n_pol) * as.double(n_item) <= .Machine$integer.max) {
    lab_k <- (lp - 1L) * n_item + li
    ext_k <- (ep - 1L) * n_item + ei
  } else {
    stride <- as.double(n_item)
    lab_k <- (as.double(lp) - 1) * stride + as.double(li)
    ext_k <- (as.double(ep) - 1) * stride + as.double(ei)
  }
  if (!anyDuplicated(lab_k, incomparables = NA)) {
    m <- match(ext_k, lab_k, incomparables = NA)
    hit <- !is.na(m)
    if (!any(hit)) {
      return(out)
    }
    m_hit <- m[hit]
    ev_hit <- ev[hit]
    if (!anyDuplicated(m_hit)) {
      out[m_hit] <- ev_hit
    } else {
      dt <- data.table::data.table(idx = m_hit, v = ev_hit)
      agg <- dt[, list(v = sum(v)), by = "idx"]
      out[agg[["idx"]]] <- agg[["v"]]
    }
    return(out)
  }
  dt <- data.table::data.table(k_id = ext_k, v = ev)
  agg <- dt[, list(v = sum(v)), by = "k_id"]
  idx <- match(lab_k, agg[["k_id"]], incomparables = NA)
  vals <- agg[["v"]][idx]
  vals[is.na(vals)] <- 0
  as.numeric(vals)
}

# Temporary Boundary-1 entry shim for un-migrated area_code callers
# (e.g. R/sjos_n_footprint.R, tests/testthat/test_sjos_n_footprint.R).
.ext_enter_polity <- function(extension) {
  if (
    is.data.frame(extension) &&
      !rlang::has_name(extension, "polity_code") &&
      rlang::has_name(extension, "area_code") &&
      rlang::has_name(extension, "year")
  ) {
    return(.ensure_polity_key(extension))
  }
  extension
}

.normalize_align_labels <- function(labels, year) {
  if (
    is.data.frame(labels) &&
      !rlang::has_name(labels, "polity_code") &&
      rlang::has_name(labels, "area_code")
  ) {
    labels <- labels |>
      dplyr::mutate(year = as.integer(.env$year)) |>
      .ensure_polity_key()
  }
  assert_table_schema(
    labels,
    .seam_schema(labels, c("polity_code", "item_cbs_code", "index")),
    "labels"
  )
  .ensure_polity_key(labels)
}

# Seam schema for an extension table (whep#181). A row with a NA `year`,
# `polity_code` or `item_cbs_code` matches no sector label, so
# `align_extension()` used to drop it, and its magnitude, without a word. The
# keys must therefore be complete. A NA *magnitude* is a different question --
# whether an absent value may count as zero -- and belongs to whep#1034, so it
# is not judged here.
.check_extension_table <- function(extension, value_col) {
  keys <- c("year", "polity_code", "item_cbs_code")
  assert_table_schema(
    extension,
    .seam_schema(extension, c(keys, value_col), keys),
    "extension"
  )
  .ensure_polity_key(extension)
}

.check_io_model <- function(io) {
  required <- c("year", "Z", "X", "Y", "labels", "fd_labels")
  missing <- required[!required %in% names(io)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg io} is missing required column{?s}: {.field {missing}}.
      Pass the result of {.fn build_io_model}."
    )
  }
}
