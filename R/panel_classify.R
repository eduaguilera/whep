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
  val_name <- .panel_resolve_col(rlang::enquo(value_col), "value_col")
  time_name <- .panel_resolve_col(rlang::enquo(time_col), "time_col")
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
    return(.cls_empty_output(data, val_name))
  }

  sort_cols <- c(by_cols, time_name)
  sorted <- .cls_sort_panel(.panel_as_tibble(data), sort_cols)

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
  if (length(by_cols) == 0L) {
    grp_id <- rep(1L, n)
    is_grp_start <- c(TRUE, rep(FALSE, n - 1L))
  } else {
    grp_id <- data.table::rleidv(sorted, cols = by_cols)
    is_grp_start <- if (n == 1L) TRUE else c(TRUE, grp_id[-1L] != grp_id[-n])
  }

  time_vec <- as.numeric(sorted[[time_name]])
  same_time_prev <- if (n == 1L) {
    FALSE
  } else {
    c(FALSE, !is_grp_start[-1L] & (time_vec[-1L] == time_vec[-n]))
  }
  if (any(is_brk_key) && any(same_time_prev)) {
    ts_id <- cumsum(!same_time_prev)
    ts_has_brk <- logical(ts_id[[n]])
    ts_has_brk[ts_id[is_brk_key]] <- TRUE
    is_brk_start <- ts_has_brk[ts_id] & !same_time_prev
  } else {
    is_brk_start <- is_brk_key & !same_time_prev
  }

  has_brk <- any(is_brk_start)
  if (!has_brk) {
    segment_id <- rep(1L, n)
  } else {
    inc <- is_brk_start & !is_grp_start
    cs <- cumsum(inc)
    grp_starts <- which(is_grp_start)
    segment_id <- 1L + cs - cs[grp_starts][grp_id]
  }

  is_pos <- status == "observed" & is.finite(val_out) & val_out > 0
  if (n < opts$carry_forward_min || !any(is_pos)) {
    is_cf <- rep(FALSE, n)
  } else {
    same_prev <- c(
      FALSE,
      !is_grp_start[-1L] &
        is_pos[-1L] &
        is_pos[-n] &
        (val_out[-1L] == val_out[-n])
    )
    run_id <- cumsum(!same_prev)
    run_len <- tabulate(run_id)
    is_cf <- is_pos & (run_len[run_id] >= opts$carry_forward_min)
  }

  weak_flags <- c("E", "I", "F", "Im", "Fc", "P")
  is_weak_flag <- if (is.null(opts$flag_col)) {
    rep(FALSE, n)
  } else {
    flags <- as.character(sorted[[opts$flag_col]])
    !is.na(flags) & flags %in% weak_flags
  }
  weak_obs <- status == "observed" & (is_weak_flag | is_cf)

  if (!has_brk) {
    seg_key <- grp_id
    is_seg_start <- is_grp_start
  } else {
    is_seg_start <- is_grp_start | is_brk_start
    seg_key <- cumsum(is_seg_start)
  }
  seg_starts <- which(is_seg_start)
  seg_ends <- c(seg_starts[-1L] - 1L, n)

  geom <- .cls_gap_geometry_vec(
    time_vec = time_vec,
    status = status,
    seg_key = seg_key,
    seg_starts = seg_starts,
    seg_ends = seg_ends
  )

  out_cols <- as.list(sorted)
  out_cols[[val_name]] <- val_out
  out_cols[["status"]] <- status
  out_cols[["weak_obs"]] <- weak_obs
  out_cols[["segment_id"]] <- segment_id
  out_cols[["gap_position"]] <- geom$gap_position
  out_cols[["distance"]] <- geom$distance
  out_cols[["gap_length"]] <- geom$gap_length
  whep_carry_access(tibble::new_tibble(out_cols, nrow = n), data)
}

.cls_sort_panel <- function(tbl, sort_cols) {
  can_radix <- all(vapply(
    sort_cols,
    function(k) {
      x <- tbl[[k]]
      is.atomic(x) && (!is.object(x) || inherits(x, "Date") || is.factor(x))
    },
    logical(1L)
  ))
  if (!can_radix) {
    return(dplyr::arrange(tbl, dplyr::across(dplyr::all_of(sort_cols))))
  }
  n <- nrow(tbl)
  dt_ord <- data.table::as.data.table(
    c(
      lapply(stats::setNames(sort_cols, sort_cols), \(k) tbl[[k]]),
      list(.whep_ord = seq_len(n))
    )
  )
  data.table::setorderv(dt_ord, sort_cols, na.last = TRUE)
  ord <- dt_ord[[".whep_ord"]]
  if (identical(ord, seq_len(n))) {
    return(tbl)
  }
  out_cols <- lapply(
    as.list(tbl),
    \(v) if (is.atomic(v)) v[ord] else vctrs::vec_slice(v, ord)
  )
  whep_carry_access(tibble::new_tibble(out_cols, nrow = n), tbl)
}

.cls_parse_options <- function(options) {
  defaults <- list(
    flag_col = NULL,
    structural_zeros = NULL,
    not_applicable = NULL,
    breaks = NULL,
    carry_forward_min = 3L
  )
  defaults <- .panel_merge_options(options, defaults)
  cf_min <- defaults$carry_forward_min
  if (
    !is.numeric(cf_min) ||
      length(cf_min) != 1L ||
      !is.finite(cf_min) ||
      cf_min < 2 ||
      cf_min > .Machine$integer.max ||
      cf_min != floor(cf_min)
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
  val_vec <- data[[val_name]]
  if (!is.numeric(val_vec) && !(is.logical(val_vec) && all(is.na(val_vec)))) {
    cli::cli_abort("{.field {val_name}} must be numeric.")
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

.cls_empty_output <- function(data, val_name) {
  out <- .panel_as_tibble(data)
  out[[val_name]] <- numeric(0)
  out[["status"]] <- character(0)
  out[["weak_obs"]] <- logical(0)
  out[["segment_id"]] <- integer(0)
  out[["gap_position"]] <- character(0)
  out[["distance"]] <- integer(0)
  out[["gap_length"]] <- integer(0)
  out
}

.cls_match_keys <- function(data, key_tbl) {
  n <- nrow(data)
  if (is.null(key_tbl) || nrow(key_tbl) == 0L || n == 0L) {
    return(rep(FALSE, n))
  }
  keys <- names(key_tbl)
  simple <- vapply(
    keys,
    function(k) {
      x <- data[[k]]
      y <- key_tbl[[k]]
      (is.character(x) && is.character(y)) ||
        (is.numeric(x) && !is.object(x) && is.numeric(y) && !is.object(y)) ||
        (is.logical(x) && is.logical(y)) ||
        (inherits(x, "Date") && inherits(y, "Date"))
    },
    logical(1L)
  )
  if (!all(simple)) {
    distinct_keys <- dplyr::distinct(.panel_as_tibble(key_tbl))
    distinct_keys[[".whep_key_hit"]] <- TRUE
    joined <- dplyr::left_join(
      dplyr::select(data, dplyr::all_of(keys)),
      distinct_keys,
      by = keys,
      na_matches = "never"
    )
    return(!is.na(joined[[".whep_key_hit"]]))
  }
  m_key <- nrow(key_tbl)
  valid_k <- rep(TRUE, m_key)
  for (k in keys) {
    yk <- key_tbl[[k]]
    if (anyNA(yk)) {
      valid_k <- valid_k & !is.na(yk)
    }
  }
  if (!any(valid_k)) {
    return(rep(FALSE, n))
  }
  k_vals <- lapply(
    stats::setNames(keys, keys),
    function(k) {
      yk <- key_tbl[[k]][valid_k]
      xk <- data[[k]]
      if (is.numeric(xk) && is.numeric(yk) && typeof(xk) != typeof(yk)) {
        as.double(yk)
      } else {
        yk
      }
    }
  )
  if (length(keys) == 1L) {
    k1 <- keys[[1L]]
    x1 <- data[[k1]]
    y1 <- k_vals[[k1]]
    if (is.character(x1)) {
      return(!is.na(x1) & data.table::chmatch(x1, y1, nomatch = 0L) > 0L)
    }
    if (is.numeric(x1) && typeof(x1) != typeof(y1)) {
      x1 <- as.double(x1)
    }
    return(!is.na(x1) & (x1 %in% y1))
  }
  cand <- seq_len(n)
  for (k in keys) {
    xk <- data[[k]][cand]
    yk <- k_vals[[k]]
    if (is.character(xk)) {
      keep <- !is.na(xk) &
        data.table::chmatch(xk, unique(yk), nomatch = 0L) > 0L
    } else {
      if (is.numeric(xk) && typeof(xk) != typeof(yk)) {
        xk <- as.double(xk)
      }
      keep <- !is.na(xk) & (xk %in% unique(yk))
    }
    cand <- cand[keep]
    if (length(cand) == 0L) {
      return(rep(FALSE, n))
    }
  }
  cand_df <- lapply(
    stats::setNames(keys, keys),
    function(k) {
      xk <- data[[k]][cand]
      yk <- k_vals[[k]]
      if (is.numeric(xk) && is.numeric(yk) && typeof(xk) != typeof(yk)) {
        as.double(xk)
      } else {
        xk
      }
    }
  )
  hit <- vctrs::vec_in(
    tibble::new_tibble(cand_df, nrow = length(cand)),
    tibble::new_tibble(k_vals, nrow = length(k_vals[[1L]]))
  )
  out <- rep(FALSE, n)
  out[cand[hit]] <- TRUE
  out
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

.cls_gap_geometry_vec <- function(
  time_vec,
  status,
  seg_key,
  seg_starts,
  seg_ends
) {
  n <- length(time_vec)
  is_obs <- status == "observed"
  if (!any(is_obs)) {
    return(list(
      gap_position = rep("unanchored", n),
      distance = rep(NA_integer_, n),
      gap_length = rep(NA_integer_, n)
    ))
  }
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

  obs_pos <- which(is_obs)
  fwd <- integer(n)
  fwd[obs_pos] <- obs_pos
  prev_obs <- cummax(fwd)

  bwd <- integer(n)
  rev_obs_pos <- (n + 1L) - obs_pos
  bwd[rev_obs_pos] <- rev_obs_pos
  next_obs <- (n + 1L) - rev(cummax(bwd))

  s_non <- seg_key[non_obs]
  p_i <- prev_obs[non_obs]
  n_i <- next_obs[non_obs]
  has_left <- p_i >= seg_starts[s_non]
  has_right <- n_i <= seg_ends[s_non]

  is_un <- !has_left & !has_right
  if (any(is_un)) {
    j <- non_obs[is_un]
    gap_pos[j] <- "unanchored"
    dist[j] <- NA_integer_
  }
  is_bwd <- !has_left & has_right
  if (any(is_bwd)) {
    j <- non_obs[is_bwd]
    gap_pos[j] <- "backward"
    dist[j] <- as.integer(round(time_vec[n_i[is_bwd]] - time_vec[j]))
  }
  is_fwd <- has_left & !has_right
  if (any(is_fwd)) {
    j <- non_obs[is_fwd]
    gap_pos[j] <- "forward"
    dist[j] <- as.integer(round(time_vec[j] - time_vec[p_i[is_fwd]]))
  }
  is_int <- has_left & has_right
  if (any(is_int)) {
    j <- non_obs[is_int]
    t_l <- time_vec[p_i[is_int]]
    t_r <- time_vec[n_i[is_int]]
    t_j <- time_vec[j]
    gap_pos[j] <- "interior"
    dist[j] <- as.integer(round(pmin(t_j - t_l, t_r - t_j)))
    gap_len[j] <- as.integer(round(t_r - t_l))
  }

  if (n > 1L) {
    dup_adj <- which(
      seg_key[-1L] == seg_key[-n] & time_vec[-1L] == time_vec[-n]
    )
    if (length(dup_adj) > 0L) {
      for (s in unique(seg_key[dup_adj])) {
        idx <- seq.int(seg_starts[[s]], seg_ends[[s]])
        g <- .cls_gap_geometry(idx, time_vec, status)
        gap_pos[idx] <- g$gap_position
        dist[idx] <- g$distance
        gap_len[idx] <- g$gap_length
      }
    }
  }

  list(
    gap_position = gap_pos,
    distance = dist,
    gap_length = gap_len
  )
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
