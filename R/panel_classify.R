#' Classify panel cells before temporal imputation
#'
#' @description
#' Assigns every row of a panel tibble to a closed five-state pre-imputation
#' `status` enum (`"observed"`, `"published_zero"`, `"structural_zero"`,
#' `"not_applicable"`, `"missing"`), flags weak observations and flat
#' carry-forward runs (`weak_obs`), partitions series at declared structural
#' breaks (`segment_id`), and computes gap geometry (`gap_position`,
#' `distance`, `gap_length`) measured in years within each `(.by, segment_id)`
#' segment.
#'
#' @param data A data frame containing panel observations.
#' @param value_col Numeric value column to classify (unquoted or string).
#' @param time_col Numeric time column (unquoted or string). Default: `year`.
#' @param .by Optional character vector of grouping columns defining series.
#' @param options Named list of optional classification settings:
#'   - `flag_col`: Optional column name of observation flags; flags in
#'     `c("E", "I", "F", "Im", "Fc", "P")` set `weak_obs = TRUE` on observed
#'     rows.
#'   - `structural_zeros`: Optional key data frame matching columns in `data`;
#'     matched rows receive `status = "structural_zero"` and value `0`.
#'   - `not_applicable`: Optional key data frame matching columns in `data`;
#'     matched rows take precedence over all other rules and receive
#'     `status = "not_applicable"` with value coerced to `NA_real_`.
#'   - `breaks`: Optional key data frame matching columns in `data`; matched
#'     rows start a new `segment_id` within each `.by` group.
#'   - `carry_forward_min`: Integer minimum run length of identical consecutive
#'     positive observed values flagged as `weak_obs` (default `3L`).
#'
#' @return An ungrouped tibble sorted by `c(.by, time_col)` with `value_col`
#'   updated for `"not_applicable"` (`NA_real_`) and `"structural_zero"` (`0`)
#'   rows, plus columns `status`, `weak_obs`, `segment_id`, `gap_position`,
#'   `distance`, and `gap_length`.
#'
#' @export
#'
#' @examples
#' panel <- tibble::tibble(
#'   polity = c("ESP", "ESP", "ESP", "ESP", "ESP"),
#'   year = c(2018, 2019, 2020, 2022, 2025),
#'   value = c(100, NA, 0, NA, 140)
#' )
#' classify_panel_cells(panel, value, .by = "polity")
classify_panel_cells <- function(
  data,
  value_col,
  time_col = year,
  .by = NULL,
  options = list()
) {
  val_name <- .cls_resolve_col(rlang::enquo(value_col), "value_col")
  time_name <- .cls_resolve_col(rlang::enquo(time_col), "time_col")
  by_cols <- if (is.null(.by)) character(0) else .by
  opts <- .cls_parse_options(options)

  .cls_validate_inputs(
    data = data,
    val_name = val_name,
    time_name = time_name,
    by_cols = by_cols,
    opts = opts
  )

  if (nrow(data) == 0L) {
    return(.cls_empty_output(data))
  }

  sort_cols <- c(by_cols, time_name)
  sorted <- dplyr::arrange(
    tibble::as_tibble(data),
    dplyr::across(dplyr::all_of(sort_cols))
  )

  is_na_key <- .cls_match_keys(sorted, opts$not_applicable)
  is_sz_key <- .cls_match_keys(sorted, opts$structural_zeros)
  is_brk_key <- .cls_match_keys(sorted, opts$breaks)

  classified <- .cls_assign_status(
    val = as.numeric(sorted[[val_name]]),
    is_na_key = is_na_key,
    is_sz_key = is_sz_key
  )
  val_out <- classified$value
  status <- classified$status

  n <- nrow(sorted)
  grp_id <- if (length(by_cols) == 0L) {
    rep(1L, n)
  } else {
    data.table::rleidv(sorted, cols = by_cols)
  }

  grp_slices <- split(seq_len(n), grp_id)
  seg_list <- purrr::map(
    grp_slices,
    .cls_segment_ids,
    is_brk_key = is_brk_key
  )
  segment_id <- integer(n)
  segment_id[unlist(grp_slices, use.names = FALSE)] <- unlist(
    seg_list,
    use.names = FALSE
  )

  cf_list <- purrr::map(
    grp_slices,
    .cls_carry_forward,
    val = val_out,
    status = status,
    min_run = opts$carry_forward_min
  )
  is_cf <- logical(n)
  is_cf[unlist(grp_slices, use.names = FALSE)] <- unlist(
    cf_list,
    use.names = FALSE
  )

  weak_flags <- c("E", "I", "F", "Im", "Fc", "P")
  is_weak_flag <- if (is.null(opts$flag_col)) {
    rep(FALSE, n)
  } else {
    flags <- as.character(sorted[[opts$flag_col]])
    !is.na(flags) & flags %in% weak_flags
  }
  weak_obs <- status == "observed" & (is_weak_flag | is_cf)

  seg_key <- data.table::rleid(grp_id, segment_id)
  seg_slices <- split(seq_len(n), seg_key)
  time_vec <- as.numeric(sorted[[time_name]])

  geom_list <- purrr::map(
    seg_slices,
    .cls_gap_geometry,
    time_vec = time_vec,
    status = status
  )
  flat_idx <- unlist(seg_slices, use.names = FALSE)
  gap_position <- character(n)
  distance <- integer(n)
  gap_length <- integer(n)

  gap_position[flat_idx] <- unlist(
    purrr::map(geom_list, "gap_position"),
    use.names = FALSE
  )
  distance[flat_idx] <- unlist(
    purrr::map(geom_list, "distance"),
    use.names = FALSE
  )
  gap_length[flat_idx] <- unlist(
    purrr::map(geom_list, "gap_length"),
    use.names = FALSE
  )

  sorted[[val_name]] <- val_out
  sorted[["status"]] <- status
  sorted[["weak_obs"]] <- weak_obs
  sorted[["segment_id"]] <- segment_id
  sorted[["gap_position"]] <- gap_position
  sorted[["distance"]] <- distance
  sorted[["gap_length"]] <- gap_length
  tibble::as_tibble(sorted)
}

.cls_resolve_col <- function(quo, arg_name) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) {
    cli::cli_abort("{.arg {arg_name}} must be a column name.")
  }
  rlang::as_name(quo)
}

.cls_parse_options <- function(options) {
  defaults <- list(
    flag_col = NULL,
    structural_zeros = NULL,
    not_applicable = NULL,
    breaks = NULL,
    carry_forward_min = 3L
  )
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a named list.")
  }
  if (length(options) > 0L) {
    opt_names <- names(options)
    if (is.null(opt_names) || any(!nzchar(opt_names))) {
      cli::cli_abort("All entries in {.arg options} must be named.")
    }
    unknown <- setdiff(opt_names, names(defaults))
    if (length(unknown) > 0L) {
      cli::cli_abort(
        "Unknown {.arg options} entr{?y/ies}: {.field {unknown}}."
      )
    }
    defaults <- utils::modifyList(defaults, options, keep.null = TRUE)
  }
  cf_min <- defaults$carry_forward_min
  if (
    !is.numeric(cf_min) ||
      length(cf_min) != 1L ||
      !is.finite(cf_min) ||
      cf_min < 2 ||
      cf_min != as.integer(cf_min)
  ) {
    cli::cli_abort(
      "{.arg options$carry_forward_min} must be a single integer >= 2."
    )
  }
  defaults$carry_forward_min <- as.integer(cf_min)
  defaults
}

.cls_validate_inputs <- function(data, val_name, time_name, by_cols, opts) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  if (length(by_cols) > 0L) {
    if (
      !rlang::is_character(by_cols) ||
        any(is.na(by_cols) | !nzchar(by_cols))
    ) {
      cli::cli_abort("{.arg .by} must be `NULL` or a character vector.")
    }
  }
  required <- unique(c(val_name, time_name, by_cols))
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {missing_cols}} not found in {.arg data}."
    )
  }
  if (!is.numeric(data[[time_name]])) {
    cli::cli_abort("{.field {time_name}} must be numeric.")
  }
  if (any(!is.finite(data[[time_name]]))) {
    cli::cli_abort("{.field {time_name}} must not contain missing values.")
  }
  if (!is.null(opts$flag_col)) {
    if (
      !rlang::is_string(opts$flag_col) || !rlang::has_name(data, opts$flag_col)
    ) {
      cli::cli_abort(
        "{.arg options$flag_col} must name a column in {.arg data}."
      )
    }
  }
  .cls_validate_key_tbl(data, opts$not_applicable, "options$not_applicable")
  .cls_validate_key_tbl(data, opts$structural_zeros, "options$structural_zeros")
  .cls_validate_key_tbl(data, opts$breaks, "options$breaks")
  invisible(TRUE)
}

.cls_validate_key_tbl <- function(data, key_tbl, arg_label) {
  if (is.null(key_tbl)) {
    return(invisible(TRUE))
  }
  if (!is.data.frame(key_tbl) || ncol(key_tbl) == 0L) {
    cli::cli_abort(
      "{.arg {arg_label}} must be a data frame with at least one key column."
    )
  }
  missing_keys <- setdiff(names(key_tbl), names(data))
  if (length(missing_keys) > 0L) {
    n_miss <- length(missing_keys)
    cli::cli_abort(
      "{cli::qty(n_miss)}Key column{?s} {.field {missing_keys}} not found."
    )
  }
  invisible(TRUE)
}

.cls_empty_output <- function(data) {
  out <- tibble::as_tibble(data)
  out[["status"]] <- character(0)
  out[["weak_obs"]] <- logical(0)
  out[["segment_id"]] <- integer(0)
  out[["gap_position"]] <- character(0)
  out[["distance"]] <- integer(0)
  out[["gap_length"]] <- integer(0)
  out
}

.cls_match_keys <- function(data, key_tbl) {
  if (is.null(key_tbl) || nrow(key_tbl) == 0L || nrow(data) == 0L) {
    return(rep(FALSE, nrow(data)))
  }
  keys <- names(key_tbl)
  distinct_keys <- dplyr::distinct(tibble::as_tibble(key_tbl))
  distinct_keys[[".whep_key_hit"]] <- TRUE
  joined <- dplyr::left_join(
    dplyr::select(data, dplyr::all_of(keys)),
    distinct_keys,
    by = keys,
    na_matches = "never"
  )
  !is.na(joined[[".whep_key_hit"]])
}

.cls_assign_status <- function(val, is_na_key, is_sz_key) {
  n <- length(val)
  status <- rep("missing", n)
  val_out <- val

  is_fin <- is.finite(val_out)
  status[is_fin & val_out != 0] <- "observed"
  status[is_fin & val_out == 0] <- "published_zero"

  sz_mask <- !is_na_key & is_sz_key
  status[sz_mask] <- "structural_zero"
  val_out[sz_mask] <- 0

  status[is_na_key] <- "not_applicable"
  val_out[is_na_key] <- NA_real_

  list(value = val_out, status = status)
}

.cls_segment_ids <- function(idx, is_brk_key) {
  brk <- is_brk_key[idx]
  if (length(brk) == 0L) {
    return(integer(0))
  }
  1L + as.integer(cumsum(brk & seq_along(brk) > 1L))
}

.cls_carry_forward <- function(idx, val, status, min_run) {
  v <- val[idx]
  st <- status[idx]
  n <- length(v)
  if (n < min_run) {
    return(rep(FALSE, n))
  }
  is_pos <- st == "observed" & is.finite(v) & v > 0
  same_prev <- c(
    FALSE,
    is_pos[-1L] & is_pos[-n] & (v[-1L] == v[-n])
  )
  run_id <- cumsum(!same_prev)
  run_len <- stats::ave(as.integer(is_pos), run_id, FUN = sum)
  is_pos & run_len >= min_run
}

.cls_gap_geometry <- function(idx, time_vec, status) {
  t_seg <- time_vec[idx]
  st_seg <- status[idx]
  n <- length(idx)
  is_obs <- st_seg == "observed"

  if (!any(is_obs)) {
    return(list(
      gap_position = rep("unanchored", n),
      distance = rep(NA_integer_, n),
      gap_length = rep(NA_integer_, n)
    ))
  }

  obs_t <- t_seg[is_obs]
  m <- length(obs_t)
  pos <- findInterval(t_seg, obs_t)

  gap_pos <- rep("observed", n)
  dist <- rep(0L, n)
  gap_len <- rep(NA_integer_, n)

  non_obs <- which(!is_obs)
  if (length(non_obs) == 0L) {
    return(list(
      gap_position = gap_pos,
      distance = dist,
      gap_length = gap_len
    ))
  }

  p <- pos[non_obs]
  t_non <- t_seg[non_obs]

  is_bwd <- p == 0L
  is_fwd <- p == m
  is_int <- p > 0L & p < m

  if (any(is_bwd)) {
    j <- non_obs[is_bwd]
    gap_pos[j] <- "backward"
    dist[j] <- as.integer(round(obs_t[1L] - t_non[is_bwd]))
  }
  if (any(is_fwd)) {
    j <- non_obs[is_fwd]
    gap_pos[j] <- "forward"
    dist[j] <- as.integer(round(t_non[is_fwd] - obs_t[m]))
  }
  if (any(is_int)) {
    j <- non_obs[is_int]
    p_int <- p[is_int]
    t_left <- obs_t[p_int]
    t_right <- obs_t[p_int + 1L]
    gap_pos[j] <- "interior"
    dist[j] <- as.integer(round(pmin(
      t_non[is_int] - t_left,
      t_right - t_non[is_int]
    )))
    gap_len[j] <- as.integer(round(t_right - t_left))
  }

  list(
    gap_position = gap_pos,
    distance = dist,
    gap_length = gap_len
  )
}
