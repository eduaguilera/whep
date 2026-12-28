# Simple functions to fill gaps (NA values) in a time-dependent variable,
# creating complete time series.

#' Fill gaps by linear interpolation, or carrying forward or backward.
#'
#' @description
#' Fills gaps (`NA` values) in a time-dependent variable by
#' linear interpolation between two points, or carrying forward or backwards
#' the last or initial values, respectively. It also creates a new variable
#' indicating the source of the filled values.
#'
#' @param data A data frame containing one observation per row.
#' @param value_col The column containing gaps to be filled.
#' @param time_col The column containing time values. Default: `year`.
#' @param interpolate Logical. If `TRUE` (default),
#'   performs linear interpolation.
#' @param log_space Logical. If `TRUE`, interior interpolation is performed in
#'   log space (constant compound growth rate) for each gap segment whose two
#'   bracketing anchors are both finite and strictly positive; any segment with
#'   a non-positive or non-finite anchor falls back to linear interpolation.
#'   Default: `FALSE`, i.e. linear interpolation everywhere. Log-space fills are
#'   labelled `"Log-linear interpolation"` in the source column, distinct from
#'   `"Linear interpolation"`, so the choice survives downstream. Carrying
#'   forward or backward is unaffected.
#' @param fill_forward Logical. If `TRUE` (default),
#'   carries last value forward.
#' @param fill_backward Logical. If `TRUE` (default),
#'   carries first value backward.
#' @param value_smooth_window An integer specifying the window size for a
#'   centered moving average applied to the variable before gap-filling. Useful
#'   for variables with high inter-annual variability. If `NULL` (default), no
#'   smoothing is applied.
#' @param .by A character vector with the grouping variables (optional).
#' @param .copy Logical. If `TRUE` (default), data.table inputs are
#'   defensively copied before mutation. Set to `FALSE` when the caller
#'   owns the data and does not need the original preserved.
#' @param max_gap Numeric. Maximum calendar-year gap size allowed to be filled.
#'   For interior interpolation, measured as missing calendar years strictly
#'   between the two bracketing anchors (`(t_next - t_prev) - 1`, matching the
#'   missing-row count on an annual panel). For carry-forward and
#'   carry-backward, measured as calendar years from the anchor (`t - t_anchor`
#'   or `t_anchor - t`). Default: `Inf` (no limit).
#' @param max_jump Numeric. Maximum allowed multiplicative ratio
#'   (`max(v1 / v0, v0 / v1)`) between the two bracketing anchors of an
#'   interior gap. Must be `>= 1` (or `Inf`). When finite, gaps whose anchors
#'   have opposite signs or jump between zero and a non-zero value are left
#'   unfilled, while `0` to `0` has ratio `1`. Default: `Inf` (no limit).
#' @param breaks Optional regime boundaries across which neither interpolation,
#'   carry-forward/backward, nor smoothing bridges. Supply either a numeric
#'   vector of boundary times (each value starts a new regime, so `time < b`
#'   and `time >= b` are filled independently) or a character vector of column
#'   names in `data` (logical columns start a new regime at every `TRUE` row;
#'   other columns start a new regime whenever consecutive rows change value).
#'   Default: `NULL` (no breaks).
#'
#' @return A tibble data frame (ungrouped) where gaps in value_col have been
#'   filled, and a new "source" variable has been created indicating if the
#'   value is original or, in case it has been estimated, the gapfilling method
#'   that has been used. Rows come back sorted by `.by` and then `time_col`,
#'   which is the order the filling is defined in: carrying a value forward or
#'   backward, and the moving average behind `value_smooth_window`, all read
#'   neighbouring rows, so the result cannot depend on the order the rows were
#'   handed over in.
#'
#' @export
#'
#' @examples
#' sample_tibble <- tibble::tibble(
#'   category = c("a", "a", "a", "a", "a", "a", "b", "b", "b", "b", "b", "b"),
#'   year = c(
#'     "2015", "2016", "2017", "2018", "2019", "2020",
#'     "2015", "2016", "2017", "2018", "2019", "2020"
#'   ),
#'   value = c(NA, 3, NA, NA, 0, NA, 1, NA, NA, NA, 5, NA),
#' )
#' fill_linear(sample_tibble, value, .by = c("category"))
#' fill_linear(
#'   sample_tibble,
#'   value,
#'   interpolate = FALSE,
#'   .by = c("category"),
#' )
#' fill_linear(sample_tibble, value, log_space = TRUE, .by = c("category"))
fill_linear <- function(
  data,
  value_col,
  time_col = year,
  interpolate = TRUE,
  log_space = FALSE,
  fill_forward = TRUE,
  fill_backward = TRUE,
  value_smooth_window = NULL,
  .by = NULL,
  .copy = TRUE,
  max_gap = Inf,
  max_jump = Inf,
  breaks = NULL
) {
  if (is.data.frame(data) && nrow(data) > 0L) {
    val_name <- rlang::as_name(rlang::enquo(value_col))
    tm_name <- rlang::as_name(rlang::enquo(time_col))
    break_cols <- if (is.character(breaks) && !anyNA(breaks)) {
      breaks
    } else {
      character(0)
    }
    needed <- unique(c(.by, tm_name, val_name, break_cols))
    if (all(needed %in% names(data)) && length(needed) < ncol(data)) {
      return(.gfp_fill_linear_narrow(
        data = data,
        needed = needed,
        val_name = val_name,
        tm_name = tm_name,
        interpolate = interpolate,
        log_space = log_space,
        fill_forward = fill_forward,
        fill_backward = fill_backward,
        value_smooth_window = value_smooth_window,
        .by = .by,
        max_gap = max_gap,
        max_jump = max_jump,
        breaks = breaks
      ))
    }
  }
  whep_carry_access(
    .dt_to_tibble(.fill_linear_dt(
      data = data,
      value_col = {{ value_col }},
      time_col = {{ time_col }},
      interpolate = interpolate,
      log_space = log_space,
      fill_forward = fill_forward,
      fill_backward = fill_backward,
      value_smooth_window = value_smooth_window,
      .by = .by,
      .copy = .copy,
      max_gap = max_gap,
      max_jump = max_jump,
      breaks = breaks
    )),
    data
  )
}

#' Interpolate anchor points at arbitrary output positions.
#'
#' @description
#' Vector-level interpolation primitive: anchor positions and values in, one
#' interpolated value per requested output position out. With
#' `log_space = TRUE` an output point is filled in log space (constant compound
#' growth rate) whenever both of its bracketing anchors are finite and strictly
#' positive; every other point falls back to ordinary linear interpolation.
#'
#' This is the same rule, and the same internal implementation, that
#' [fill_linear()] applies with `log_space = TRUE`. `fill_linear()` is a
#' data-frame gap filler that needs the target rows to already exist;
#' `interp_vec()` is for callers that hold plain vectors and need values at
#' positions with no pre-existing row, or that call the primitive once per gap
#' segment inside their own guard logic.
#'
#' @param x Numeric vector of anchor positions, for example years. It does not
#'   need to be sorted.
#' @param y Numeric vector of anchor values, the same length as `x`.
#' @param xout Numeric vector of positions to interpolate at. It does not need
#'   to be sorted; results follow the order of `xout`.
#' @param log_space Logical. If `TRUE`, each output point bracketed by two
#'   finite and strictly positive anchors is interpolated in log space
#'   (constant compound growth rate); any other point falls back to linear
#'   interpolation. Default: `FALSE`, i.e. linear interpolation everywhere.
#' @param rule Either `1` or `2`, passed to [stats::approx()] to handle output
#'   positions outside the anchor range. `1` (default) returns `NA` there, `2`
#'   carries the nearest anchor value. Log space never applies outside the
#'   anchor range.
#'
#' @return A list of two vectors, each as long as `xout`:
#'   * `y`: the interpolated values.
#'   * `method`: `"loglinear"` where the value came from log space, `"linear"`
#'     where it came from linear interpolation, and `NA_character_` where no
#'     value could be produced.
#'
#' @details
#' Anchors with a non-finite position or a missing value are dropped, and
#' anchors sharing a position are averaged, so that the linear and log-space
#' paths always see the same anchor set. Anchors whose value is infinite are
#' kept, but a segment bounded by one is never eligible for log space. If fewer
#' than two usable anchors remain there is nothing to interpolate between, and
#' every element of `y` and `method` is `NA`.
#'
#' An output position that coincides with an anchor position returns that
#' anchor's value unchanged, labelled `"linear"`, because nothing needed
#' interpolating there. In particular log space never rebuilds an anchor value
#' it was handed, which would perturb it in the last bits.
#'
#' @export
#'
#' @examples
#' # Constant compound growth: the 2005 midpoint of 1 and 1024 is 32, whereas
#' # linear interpolation returns the arithmetic midpoint 512.5.
#' interp_vec(c(2000, 2010), c(1, 1024), xout = 2005, log_space = TRUE)
#' interp_vec(c(2000, 2010), c(1, 1024), xout = 2005)
#'
#' # A non-positive anchor makes log space undefined, so the point stays linear.
#' interp_vec(c(2000, 2010), c(0, 10), xout = 2005, log_space = TRUE)
#'
#' # Several output positions at once, from an unsorted anchor set. With
#' # `rule = 2` the position beyond the last anchor carries that anchor value.
#' interp_vec(
#'   x = c(2010, 2000, 2005),
#'   y = c(400, 100, 200),
#'   xout = c(2002, 2007, 2015),
#'   log_space = TRUE,
#'   rule = 2
#' )
#'
#' @seealso [fill_linear()]
interp_vec <- function(x, y, xout, log_space = FALSE, rule = 1) {
  .interp_vec_validate(x, y, log_space, rule)
  xout <- as.numeric(xout)
  anchors <- .interp_vec_anchors(x, y)

  if (length(anchors$x) < 2L) {
    return(list(
      y = rep(NA_real_, length(xout)),
      method = rep(NA_character_, length(xout))
    ))
  }
  .gfp_interp_vec_core(anchors$x, anchors$y, xout, log_space, as.integer(rule))
}

# Internal data.table core behind `fill_linear()`. Returns a `data.table` so
# hot internal pipelines (`R/build_production.R`, `R/cbs_history.R`, etc.) can
# chain `.copy = FALSE` calls without tibble round-trips, while exported
# `fill_linear()` always converts the result to a tibble.
.fill_linear_dt <- function(
  data,
  value_col,
  time_col = year,
  interpolate = TRUE,
  log_space = FALSE,
  fill_forward = TRUE,
  fill_backward = TRUE,
  value_smooth_window = NULL,
  .by = NULL,
  .copy = TRUE,
  max_gap = Inf,
  max_jump = Inf,
  breaks = NULL,
  .pre_sorted = FALSE
) {
  value_col_name <- rlang::as_name(rlang::enquo(value_col))
  time_col_name <- rlang::as_name(rlang::enquo(time_col))
  source_col_name <- paste0("source_", value_col_name)
  by_cols <- .by %||% character(0)

  if (!rlang::is_bool(log_space)) {
    cli::cli_abort("`log_space` must be a single `TRUE` or `FALSE`.")
  }
  max_gap <- .validate_max_gap(max_gap, allow_null = FALSE)
  max_jump <- .validate_max_jump(max_jump)
  breaks <- .validate_breaks(breaks, names(data))

  cols <- list(
    value = value_col_name,
    time = time_col_name,
    source = source_col_name,
    by = by_cols
  )
  opts <- list(
    interpolate = interpolate,
    log_space = log_space,
    fill_forward = fill_forward,
    fill_backward = fill_backward,
    max_gap = max_gap,
    max_jump = max_jump,
    breaks = breaks
  )

  orig_names <- names(data)
  is_dt <- data.table::is.data.table(data)
  dt_work <- if (is_dt && .copy) {
    data.table::copy(data)
  } else if (is_dt) {
    data.table::setalloccol(data)
    data
  } else {
    data.table::as.data.table(data)
  }

  if (nrow(dt_work) == 0L) {
    data.table::set(dt_work, j = source_col_name, value = character(0))
    return(dt_work)
  }

  if (length(by_cols) == 0L) {
    if (!.pre_sorted) {
      ord <- order(dt_work[[time_col_name]], method = "radix")
      if (!identical(ord, seq_along(ord))) {
        dt_work <- dt_work[ord]
      }
    }
    if (.gfp_has_sorted_dup(NULL, dt_work[[time_col_name]])) {
      .warn_duplicate_times(dt_work, by_cols, time_col_name)
    }
    return(.fill_linear_ungrouped(
      dt_work,
      cols,
      opts,
      value_smooth_window,
      pre_sorted = TRUE
    ))
  }

  if (!.pre_sorted) {
    .ensure_sorted_by(dt_work, c(by_cols, time_col_name))
  }
  base_grp <- data.table::rleidv(dt_work, cols = by_cols)
  has_dup <- .gfp_has_sorted_dup(base_grp, dt_work[[time_col_name]])
  if (has_dup) {
    .warn_duplicate_times(dt_work, by_cols, time_col_name)
  }

  if (!is.null(value_smooth_window) && has_dup) {
    return(.fill_linear_by_group(
      dt_work,
      cols,
      opts,
      value_smooth_window,
      orig_names,
      pre_sorted = TRUE
    ))
  }

  .fill_linear_grouped_fast(
    dt_work,
    cols,
    opts,
    orig_names,
    base_grp = base_grp,
    value_smooth_window = value_smooth_window,
    pre_sorted = TRUE
  )
}

.gfp_fill_linear_narrow <- function(
  data,
  needed,
  val_name,
  tm_name,
  interpolate,
  log_space,
  fill_forward,
  fill_backward,
  value_smooth_window,
  .by,
  max_gap,
  max_jump,
  breaks
) {
  sort_cols <- c(.by, tm_name)
  already_sorted <- .is_sorted_by(data, sort_cols)
  src_name <- paste0("source_", val_name)

  if (already_sorted) {
    work_dt <- unclass(data)[needed]
    data.table::setDT(work_dt)
    filled <- .fill_linear_dt(
      data = work_dt,
      value_col = !!rlang::sym(val_name),
      time_col = !!rlang::sym(tm_name),
      interpolate = interpolate,
      log_space = log_space,
      fill_forward = fill_forward,
      fill_backward = fill_backward,
      value_smooth_window = value_smooth_window,
      .by = .by,
      .copy = FALSE,
      max_gap = max_gap,
      max_jump = max_jump,
      breaks = breaks,
      .pre_sorted = TRUE
    )
    out <- .dt_to_tibble(data)
    out[[val_name]] <- filled[[val_name]]
    out[[src_name]] <- filled[[src_name]]
    return(whep_carry_access(out, data))
  }

  work_dt <- data.table::as.data.table(unclass(data)[needed])
  ord_col <- ".gfp_ord"
  while (ord_col %in% needed) {
    ord_col <- paste0(ord_col, "_")
  }
  data.table::set(work_dt, j = ord_col, value = seq_len(nrow(data)))
  if (length(.by) > 0L) {
    data.table::setkeyv(work_dt, sort_cols)
  } else {
    ord_u <- order(work_dt[[tm_name]], method = "radix")
    work_dt <- work_dt[ord_u]
  }
  ord <- work_dt[[ord_col]]
  data.table::set(work_dt, j = ord_col, value = NULL)

  filled <- .fill_linear_dt(
    data = work_dt,
    value_col = !!rlang::sym(val_name),
    time_col = !!rlang::sym(tm_name),
    interpolate = interpolate,
    log_space = log_space,
    fill_forward = fill_forward,
    fill_backward = fill_backward,
    value_smooth_window = value_smooth_window,
    .by = .by,
    .copy = FALSE,
    max_gap = max_gap,
    max_jump = max_jump,
    breaks = breaks,
    .pre_sorted = TRUE
  )

  orig_names <- names(data)
  out_list <- vector("list", length(orig_names))
  names(out_list) <- orig_names
  for (col in orig_names) {
    if (col == val_name) {
      out_list[[col]] <- filled[[val_name]]
    } else if (col == src_name) {
      out_list[[col]] <- filled[[src_name]]
    } else if (col %in% needed) {
      out_list[[col]] <- filled[[col]]
    } else {
      out_list[[col]] <- data[[col]][ord]
    }
  }
  if (!src_name %in% orig_names) {
    out_list[[src_name]] <- filled[[src_name]]
  }
  whep_carry_access(tibble::new_tibble(out_list, nrow = nrow(filled)), data)
}

.gfp_has_sorted_dup <- function(grp, tm_raw) {
  n <- length(tm_raw)
  if (n <= 1L) {
    return(FALSE)
  }
  t1 <- tm_raw[-n]
  t2 <- tm_raw[-1L]
  same_t <- (t1 == t2) | (is.na(t1) & is.na(t2))
  same_t[is.na(same_t)] <- FALSE
  if (is.null(grp)) {
    return(any(same_t))
  }
  any(grp[-1L] == grp[-n] & same_t)
}

.gfp_smooth_centered_grp <- function(vals, window, grp) {
  n <- length(vals)
  if (n == 0L) {
    return(as.double(vals))
  }
  w <- as.integer(window)
  v <- as.double(vals)
  if (w <= 1L) {
    return(v)
  }
  if (any(is.infinite(v))) {
    if (is.null(grp)) {
      return(zoo::rollmean(v, k = w, fill = NA, align = "center"))
    }
    tmp <- data.table::setDT(list(.run_id = grp, cp = v))
    return(tmp[,
      list(zoo::rollmean(.SD[[1L]], k = w, fill = NA, align = "center")),
      by = ".run_id",
      .SDcols = "cp"
    ][[2L]])
  }
  res <- data.table::frollmean(
    v,
    n = w,
    align = "center",
    na.rm = FALSE,
    algo = "exact"
  )
  if (is.null(grp)) {
    return(res)
  }
  left <- (w - 1L) %/% 2L
  right <- (w - 1L) - left
  if (left > 0L) {
    l_idx <- seq_len(n) - left
    bad_l <- l_idx < 1L | grp[pmax(1L, l_idx)] != grp
    res[bad_l] <- NA_real_
  }
  if (right > 0L) {
    r_idx <- seq_len(n) + right
    bad_r <- r_idx > n | grp[pmin(n, r_idx)] != grp
    res[bad_r] <- NA_real_
  }
  res
}

.warn_duplicate_times <- function(dt_work, by_cols, time_col_name) {
  dup_cols <- c(by_cols, time_col_name)
  if (anyDuplicated(dt_work[, ..dup_cols]) == 0L) {
    return(invisible(NULL))
  }
  dups <- dt_work[, .(n = .N), by = dup_cols][n > 1]
  if (nrow(dups) > 0L) {
    caller <- tryCatch(
      deparse(sys.call(sys.parent(2L))),
      error = function(e) "unknown"
    )
    cli::cli_warn(
      "Duplicate {time_col_name} values found within groups. \\
      {nrow(dups)} group/time combination(s) have more than one row. \\
      [called from: {caller}]"
    )
  }
  invisible(NULL)
}

.fill_linear_grouped_fast <- function(
  dt,
  cols,
  opts,
  orig_names,
  base_grp = NULL,
  value_smooth_window = NULL,
  pre_sorted = FALSE
) {
  if (!pre_sorted) {
    .ensure_sorted_by(dt, c(cols$by, cols$time))
  }

  val <- dt[[cols$value]]
  nn <- length(val)
  is_na <- is.na(val)
  na_pos <- which(is_na)

  if (length(na_pos) == 0L) {
    data.table::set(dt, j = cols$source, value = rep("Original", nn))
    data.table::setcolorder(dt, orig_names)
    return(dt)
  }

  tm <- as.numeric(dt[[cols$time]])
  if (is.null(base_grp)) {
    base_grp <- data.table::rleidv(dt, cols = cols$by)
  }
  grp <- .compute_break_seg(dt, tm, base_grp, opts$breaks)

  if (!is.null(value_smooth_window)) {
    val <- as.double(val)
    anchor_val <- .gfp_smooth_centered_grp(val, value_smooth_window, grp)
    is_na_anchor <- is.na(anchor_val)
  } else {
    anchor_val <- val
    is_na_anchor <- is_na
  }

  valid_idx <- seq_len(nn)
  valid_idx[is_na_anchor] <- NA_integer_
  locf_i <- data.table::nafill(valid_idx, "locf")[na_pos]
  nocb_i <- data.table::nafill(valid_idx, "nocb")[na_pos]

  grp_na <- grp[na_pos]
  locf_ok <- !is.na(locf_i) & grp[locf_i] == grp_na
  nocb_ok <- !is.na(nocb_i) & grp[nocb_i] == grp_na

  filled <- val
  source <- rep("Original", nn)
  source[na_pos] <- "Gap not filled"

  if (opts$interpolate) {
    res_interp <- .fill_linear_fast_interp(
      tm = tm,
      anchor_val = anchor_val,
      na_pos = na_pos,
      locf_i = locf_i,
      nocb_i = nocb_i,
      locf_ok = locf_ok,
      nocb_ok = nocb_ok,
      opts = opts
    )
    if (length(res_interp$idx) > 0L) {
      filled[res_interp$idx] <- res_interp$value
      source[res_interp$idx] <- res_interp$source
    }
  }

  if (opts$fill_backward) {
    m_na <- !locf_ok & nocb_ok
    if (any(m_na)) {
      b_pos <- na_pos[m_na]
      b_anc <- nocb_i[m_na]
      if (is.finite(opts$max_gap)) {
        tm_b <- tm[b_pos]
        tn_b <- tm[b_anc]
        keep_b <- opts$max_gap > 0 &
          !is.na(tn_b) &
          !is.na(tm_b) &
          (tn_b - tm_b) <= opts$max_gap
        b_pos <- b_pos[keep_b]
        b_anc <- b_anc[keep_b]
      }
      if (length(b_pos) > 0L) {
        filled[b_pos] <- anchor_val[b_anc]
        source[b_pos] <- "First value carried backwards"
      }
    }
  }

  if (opts$fill_forward) {
    m_na <- locf_ok & !nocb_ok
    if (any(m_na)) {
      f_pos <- na_pos[m_na]
      f_anc <- locf_i[m_na]
      if (is.finite(opts$max_gap)) {
        tm_f <- tm[f_pos]
        tl_f <- tm[f_anc]
        keep_f <- opts$max_gap > 0 &
          !is.na(tl_f) &
          !is.na(tm_f) &
          (tm_f - tl_f) <= opts$max_gap
        f_pos <- f_pos[keep_f]
        f_anc <- f_anc[keep_f]
      }
      if (length(f_pos) > 0L) {
        filled[f_pos] <- anchor_val[f_anc]
        source[f_pos] <- "Last value carried forward"
      }
    }
  }

  data.table::set(dt, j = cols$value, value = filled)
  data.table::set(dt, j = cols$source, value = source)
  data.table::setcolorder(dt, orig_names)
  dt
}

.fill_linear_fast_interp <- function(
  tm,
  anchor_val,
  na_pos,
  locf_i,
  nocb_i,
  locf_ok,
  nocb_ok,
  opts
) {
  cand <- locf_ok & nocb_ok
  if (!any(cand)) {
    return(list(idx = integer(), value = numeric(), source = character()))
  }
  pos <- na_pos[cand]
  li <- locf_i[cand]
  ni <- nocb_i[cand]

  tm_c <- tm[pos]
  tl_c <- tm[li]
  tn_c <- tm[ni]
  v0_c <- anchor_val[li]
  v1_c <- anchor_val[ni]

  denom <- tn_c - tl_c
  good_d <- !is.na(denom) & denom != 0
  frac <- rep(NA_real_, length(pos))
  if (any(good_d)) {
    frac[good_d] <- (tm_c[good_d] - tl_c[good_d]) / denom[good_d]
  }
  interp <- v0_c + (v1_c - v0_c) * frac
  use_log <- NULL
  if (opts$log_space) {
    interp_log <- .loglinear_interp(tm_c, tl_c, tn_c, v0_c, v1_c)
    use_log <- !is.na(interp_log)
    if (any(use_log)) {
      interp[use_log] <- interp_log[use_log]
    }
  }

  keep <- !is.na(interp)
  if (is.finite(opts$max_gap)) {
    keep <- keep &
      opts$max_gap > 0 &
      !is.na(denom) &
      (denom - 1) <= opts$max_gap
  }
  if (is.finite(opts$max_jump)) {
    keep <- keep & (.jump_ratio(v0_c, v1_c) <= opts$max_jump)
  }
  if (!any(keep)) {
    return(list(idx = integer(), value = numeric(), source = character()))
  }
  src <- if (opts$log_space) {
    data.table::fifelse(
      use_log[keep],
      "Log-linear interpolation",
      "Linear interpolation"
    )
  } else {
    "Linear interpolation"
  }
  list(idx = pos[keep], value = interp[keep], source = src)
}

.validate_max_gap <- function(max_gap, allow_null = FALSE) {
  if (allow_null && is.null(max_gap)) {
    return(NULL)
  }
  if (
    !is.numeric(max_gap) ||
      length(max_gap) != 1L ||
      is.na(max_gap) ||
      max_gap < 0
  ) {
    cli::cli_abort(
      "{.arg max_gap} must be a single non-negative number (or {.val Inf})."
    )
  }
  as.numeric(max_gap)
}

.validate_max_jump <- function(max_jump) {
  if (
    !is.numeric(max_jump) ||
      length(max_jump) != 1L ||
      is.na(max_jump) ||
      max_jump < 1
  ) {
    cli::cli_abort(
      "{.arg max_jump} must be a single number >= 1 (or {.val Inf})."
    )
  }
  as.numeric(max_jump)
}

.validate_breaks <- function(breaks, data_names) {
  if (is.null(breaks) || length(breaks) == 0L) {
    return(NULL)
  }
  if (is.numeric(breaks)) {
    if (any(!is.finite(breaks))) {
      cli::cli_abort(
        "Numeric {.arg breaks} must contain only finite, non-missing values."
      )
    }
    return(as.numeric(breaks))
  }
  if (is.character(breaks)) {
    if (anyNA(breaks)) {
      cli::cli_abort("Character {.arg breaks} must not contain `NA`.")
    }
    missing_cols <- setdiff(breaks, data_names)
    if (length(missing_cols) > 0L) {
      cli::cli_abort(
        "Break column{?s} not found in {.arg data}: {.val {missing_cols}}. \\
        Pass a numeric vector for boundary years."
      )
    }
    return(breaks)
  }
  cli::cli_abort(
    "{.arg breaks} must be `NULL`, a numeric vector of boundary times, \\
    or a character vector of column names in {.arg data}."
  )
}

.compute_break_seg <- function(dt, tm, base_grp, breaks) {
  n <- nrow(dt)
  if (n <= 1L || is.null(breaks) || length(breaks) == 0L) {
    return(base_grp)
  }
  seg_change <- base_grp[-1L] != base_grp[-n]
  if (is.numeric(breaks)) {
    regime <- findInterval(tm, sort(unique(as.numeric(breaks))))
    reg_change <- regime[-1L] != regime[-n]
    reg_change[is.na(reg_change)] <- TRUE
    return(cumsum(c(TRUE, seg_change | reg_change)))
  }
  for (col in breaks) {
    x <- dt[[col]]
    col_change <- if (is.logical(x)) {
      !is.na(x[-1L]) & x[-1L]
    } else {
      rid <- data.table::rleid(x)
      rid[-1L] != rid[-n]
    }
    seg_change <- seg_change | col_change
  }
  cumsum(c(TRUE, seg_change))
}

.jump_ratio <- function(v0, v1) {
  v0 <- as.numeric(v0)
  v1 <- as.numeric(v1)
  both_fin <- is.finite(v0) & is.finite(v1)
  both_zero <- both_fin & v0 == 0 & v1 == 0
  same_sign <- both_fin & ((v0 > 0 & v1 > 0) | (v0 < 0 & v1 < 0))
  safe_v0 <- data.table::fifelse(same_sign, v0, 1)
  safe_v1 <- data.table::fifelse(same_sign, v1, 1)
  ratio <- pmax(safe_v1 / safe_v0, safe_v0 / safe_v1)
  data.table::fifelse(
    both_zero,
    1,
    data.table::fifelse(same_sign, ratio, Inf)
  )
}

# Fallback grouped path for the smoothing case (rare): a centered moving average
# has to be taken per group, so this path evaluates one R expression per group
# instead of the fully vectorized `nafill()` route in `fill_linear()`. It runs
# the same `.fill_linear_vec()` core as the ungrouped path, which is what keeps
# their edge cases identical -- notably a smoothing window that leaves a group
# with no valid anchor at all, which this path used to hit `if (NA)` on (#171).
.fill_linear_by_group <- function(
  data,
  cols,
  opts,
  value_smooth_window,
  orig_names,
  pre_sorted = FALSE
) {
  dt <- data
  by_cols <- cols$by
  if (!pre_sorted) {
    .ensure_sorted_by(dt, c(by_cols, cols$time))
  }
  data.table::set(
    dt,
    j = cols$value,
    value = data.table::copy(as.double(dt[[cols$value]]))
  )

  seg <- if (is.null(opts$breaks)) {
    NULL
  } else {
    .compute_break_seg(
      dt,
      as.numeric(dt[[cols$time]]),
      data.table::rleidv(dt, cols = by_cols),
      opts$breaks
    )
  }

  if (is.null(seg)) {
    dt[,
      c(cols$value, cols$source) := {
        vals <- .SD[[1L]]
        res <- .fill_linear_vec(
          vals,
          .smooth_centered(vals, value_smooth_window),
          .SD[[2L]],
          opts
        )
        list(res$value, res$source)
      },
      by = by_cols,
      .SDcols = c(cols$value, cols$time)
    ]
  } else {
    dt[,
      c(cols$value, cols$source) := {
        vals <- .SD[[1L]]
        res <- .fill_linear_vec(
          vals,
          .smooth_centered(vals, value_smooth_window),
          .SD[[2L]],
          opts
        )
        list(res$value, res$source)
      },
      by = seg,
      .SDcols = c(cols$value, cols$time)
    ]
  }

  data.table::setcolorder(dt, orig_names)
  dt
}

.fill_linear_ungrouped <- function(
  dt,
  cols,
  opts,
  value_smooth_window,
  pre_sorted = FALSE
) {
  if (!pre_sorted) {
    ord <- order(dt[[cols$time]], method = "radix")
    if (!identical(ord, seq_along(ord))) {
      dt <- dt[ord]
    }
  }
  if (!is.null(opts$breaks)) {
    seg <- .compute_break_seg(
      dt,
      as.numeric(dt[[cols$time]]),
      rep.int(1L, nrow(dt)),
      opts$breaks
    )
    if (length(seg) > 0L && seg[length(seg)] > 1L) {
      data.table::set(
        dt,
        j = cols$value,
        value = data.table::copy(as.double(dt[[cols$value]]))
      )
      dt[,
        c(cols$value, cols$source) := {
          vals <- .SD[[1L]]
          res <- .fill_linear_vec(
            vals,
            .smooth_centered(vals, value_smooth_window),
            .SD[[2L]],
            opts
          )
          list(res$value, res$source)
        },
        by = seg,
        .SDcols = c(cols$value, cols$time)
      ]
      return(dt)
    }
  }
  orig_vals <- dt[[cols$value]]
  smooth_vals <- if (is.null(value_smooth_window)) {
    orig_vals
  } else {
    .gfp_smooth_centered_grp(orig_vals, value_smooth_window, NULL)
  }
  res <- .fill_linear_vec(
    orig_vals,
    smooth_vals,
    dt[[cols$time]],
    opts
  )
  data.table::set(dt, j = cols$value, value = res$value)
  data.table::set(dt, j = cols$source, value = res$source)
  dt
}

# Centered moving average applied before gap-filling, or the values untouched
# when no window was asked for. A window wider than the series leaves every
# position NA, which the callers read as "no anchor" rather than as an error.
.smooth_centered <- function(vals, window) {
  if (is.null(window)) {
    return(vals)
  }
  zoo::rollmean(vals, k = window, fill = NA, align = "center")
}

# Sort `dt` by `sort_cols` in place unless it verifiably already is in that
# order. A data.table key is trusted because data.table drops it whenever the
# rows move; anything else is verified with `.is_sorted_by()`. An earlier
# version instead trusted a `.whep_sorted_by` attribute stamped by the previous
# call, which survives a `setorderv()` on the same object: a caller that
# reordered its rows between two calls got carry-forward/backward over the wrong
# order, and a "sorted" key stamped on rows that were not sorted (#171).
.ensure_sorted_by <- function(dt, sort_cols) {
  if (identical(data.table::key(dt), sort_cols)) {
    return(invisible(dt))
  }
  if (!.is_sorted_by(dt, sort_cols)) {
    data.table::setkeyv(dt, sort_cols)
  }
  invisible(dt)
}

# Convert a data.table (or data.frame) to a clean tibble, stripping all
# data.table attributes (including `.internal.selfref` and `sorted`) without
# an intermediate `as.data.frame()` copy.
.dt_to_tibble <- function(dt) {
  whep_carry_access(tibble::new_tibble(as.list(dt), nrow = nrow(dt)), dt)
}

# Check if a data.frame is already sorted by the given columns.
# Vectorized O(n × k) lexicographic check — no sorting required.
.is_sorted_by <- function(data, cols) {
  n <- nrow(data)
  if (n <= 1L) {
    return(TRUE)
  }
  k <- length(cols)
  ties <- NULL
  for (j in seq_len(k)) {
    x <- data[[cols[[j]]]]
    if (is.null(ties)) {
      if (anyNA(x)) {
        return(FALSE)
      }
      if (is.factor(x)) {
        x <- as.integer(x)
      }
      if (is.numeric(x) || is.integer(x) || is.logical(x)) {
        if (is.unsorted(x)) {
          return(FALSE)
        }
        if (j == k) {
          return(TRUE)
        }
        ties <- x[-1L] == x[-n]
      } else if (is.character(x)) {
        m <- min(n, 64L)
        if (any(x[2L:m] < x[1L:(m - 1L)])) {
          return(FALSE)
        }
        ties <- x[-1L] == x[-n]
        diff_idx <- which(!ties)
        if (
          length(diff_idx) > 0L &&
            any(x[diff_idx + 1L] < x[diff_idx])
        ) {
          return(FALSE)
        }
      } else {
        prev <- x[-n]
        curr <- x[-1L]
        descending <- curr < prev
        if (anyNA(descending) || any(descending)) {
          return(FALSE)
        }
        ties <- curr == prev
      }
    } else {
      if (!any(ties)) {
        return(TRUE)
      }
      if (anyNA(x)) {
        return(FALSE)
      }
      if (is.factor(x)) {
        x <- as.integer(x)
      }
      if (is.numeric(x) || is.integer(x) || is.logical(x)) {
        prev <- x[-n]
        curr <- x[-1L]
        if (any(ties & (curr < prev))) {
          return(FALSE)
        }
        if (j < k) {
          ties <- ties & (curr == prev)
        }
      } else if (is.character(x)) {
        prev <- x[-n]
        curr <- x[-1L]
        neq <- ties & (curr != prev)
        if (any(neq)) {
          di <- which(neq)
          if (any(curr[di] < prev[di])) {
            return(FALSE)
          }
        }
        if (j < k) {
          ties <- ties & !neq
        }
      } else {
        prev <- x[-n]
        curr <- x[-1L]
        descending <- ties & (curr < prev)
        if (anyNA(descending) || any(descending)) {
          return(FALSE)
        }
        if (j < k) {
          ties <- ties & (curr == prev)
        }
      }
    }
  }
  TRUE
}

# Base R vectorized core for fill_linear (no dplyr). Expects `times` ascending;
# both callers sort first. `opts` carries the filling switches and guard limits,
# named as in `fill_linear()` itself.
.fill_linear_vec <- function(orig_vals, smooth_vals, times, opts) {
  n <- length(orig_vals)
  filled <- orig_vals
  source <- rep("Gap not filled", n)
  source[!is.na(orig_vals)] <- "Original"

  if (n == 0L) {
    return(list(value = filled, source = source))
  }

  valid <- which(!is.na(smooth_vals))
  if (length(valid) == 0L) {
    return(list(value = filled, source = source))
  }

  first_valid <- valid[1L]
  last_valid <- valid[length(valid)]
  tt <- as.numeric(times)
  max_gap <- opts$max_gap %||% Inf
  max_jump <- opts$max_jump %||% Inf

  # Carry backward (left region)
  if (opts$fill_backward && first_valid > 1L) {
    left_idx <- seq_len(first_valid - 1L)
    na_left <- left_idx[is.na(filled[left_idx])]
    na_left <- .filter_edge_gap(
      na_left,
      tt[first_valid] - tt[na_left],
      max_gap
    )
    if (length(na_left) > 0L) {
      filled[na_left] <- smooth_vals[first_valid]
      source[na_left] <- "First value carried backwards"
    }
  }

  # Carry forward (right region)
  if (opts$fill_forward && last_valid < n) {
    right_idx <- (last_valid + 1L):n
    na_right <- right_idx[is.na(filled[right_idx])]
    na_right <- .filter_edge_gap(
      na_right,
      tt[na_right] - tt[last_valid],
      max_gap
    )
    if (length(na_right) > 0L) {
      filled[na_right] <- smooth_vals[last_valid]
      source[na_right] <- "Last value carried forward"
    }
  }

  # Interpolate (middle region)
  if (
    opts$interpolate && length(valid) >= 2L && last_valid - first_valid > 1L
  ) {
    mid_idx <- (first_valid + 1L):(last_valid - 1L)
    na_mid <- mid_idx[is.na(filled[mid_idx])]
    if (length(na_mid) > 0L) {
      interp <- .interp_series(smooth_vals, times, opts$log_space)
      if (length(interp$value) == n) {
        fill_mask <- .filter_mid_guards(
          na_mid[!is.na(interp$value[na_mid])],
          smooth_vals,
          tt,
          max_gap,
          max_jump
        )
        filled[fill_mask] <- interp$value[fill_mask]
        source[fill_mask] <- .interp_source_label(interp$kind[fill_mask])
      }
    }
  }

  # Preserve original values
  has_orig <- !is.na(orig_vals)
  filled[has_orig] <- orig_vals[has_orig]
  source[has_orig] <- "Original"

  list(value = filled, source = source)
}

.filter_edge_gap <- function(idx, dist, max_gap) {
  if (!is.finite(max_gap) || length(idx) == 0L) {
    return(idx)
  }
  idx[max_gap > 0 & !is.na(dist) & dist <= max_gap]
}

.filter_mid_guards <- function(fill_mask, smooth_vals, tt, max_gap, max_jump) {
  if (
    length(fill_mask) == 0L ||
      (!is.finite(max_gap) && !is.finite(max_jump))
  ) {
    return(fill_mask)
  }
  if (is.finite(max_gap)) {
    anchor_time <- data.table::fifelse(!is.na(smooth_vals), tt, NA_real_)
    tl <- data.table::nafill(anchor_time, "locf")
    tn <- data.table::nafill(anchor_time, "nocb")
    span <- tn[fill_mask] - tl[fill_mask]
    fill_mask <- fill_mask[max_gap > 0 & !is.na(span) & (span - 1) <= max_gap]
  }
  if (is.finite(max_jump) && length(fill_mask) > 0L) {
    anchor_val <- as.numeric(smooth_vals)
    v0 <- data.table::nafill(anchor_val, "locf")
    v1 <- data.table::nafill(anchor_val, "nocb")
    fill_mask <- fill_mask[
      .jump_ratio(v0[fill_mask], v1[fill_mask]) <= max_jump
    ]
  }
  fill_mask
}

# Interpolate a series, optionally refilling each interior segment in log space.
# `smooth_vals` carries NA at gap positions; the non-NA entries are the anchors.
# The linear baseline is `.safe_na_approx()` (identical to the prior behaviour,
# so `log_space = FALSE` is a no-op). When `log_space` is TRUE, every gap whose
# bracketing anchors are both finite and strictly positive is refilled in log
# space (constant compound growth rate). Returns a list with `value` (the
# interpolated vector) and `kind` (per-position label: "loglinear", "linear",
# or NA where no interpolated value was produced).
.interp_series <- function(smooth_vals, times, log_space) {
  n <- length(smooth_vals)
  linear <- .safe_na_approx(smooth_vals, x = times, na.rm = FALSE)
  if (length(linear) != n) {
    return(list(value = linear, kind = NA_character_))
  }

  kind <- data.table::fifelse(is.na(linear), NA_character_, "linear")
  value <- linear

  if (log_space) {
    tt <- as.numeric(times)
    anchor_time <- data.table::fifelse(!is.na(smooth_vals), tt, NA_real_)
    anchor_val <- as.numeric(smooth_vals)
    log_val <- .loglinear_interp(
      tt,
      data.table::nafill(anchor_time, "locf"),
      data.table::nafill(anchor_time, "nocb"),
      data.table::nafill(anchor_val, "locf"),
      data.table::nafill(anchor_val, "nocb")
    )
    use_log <- is.na(smooth_vals) & !is.na(log_val) & !is.na(linear)
    value[use_log] <- log_val[use_log]
    kind[use_log] <- "loglinear"
  }

  list(value = value, kind = kind)
}

# Log-space (constant-growth) interpolation between bracketing anchors.
# Returns the interpolated value where both anchors are finite and strictly
# positive and the anchor times differ; NA elsewhere (the caller keeps its
# linear value there). Non-positive anchors are floored to 1 before `log()`
# purely to avoid NaN warnings; those positions are discarded by `usable`.
.loglinear_interp <- function(t, t0, t1, v0, v1) {
  span <- t1 - t0
  usable <- is.finite(v0) &
    is.finite(v1) &
    v0 > 0 &
    v1 > 0 &
    is.finite(span) &
    span != 0
  safe_v0 <- data.table::fifelse(usable, v0, 1)
  safe_v1 <- data.table::fifelse(usable, v1, 1)
  frac <- (t - t0) / span
  out <- exp(log(safe_v0) + frac * (log(safe_v1) - log(safe_v0)))
  data.table::fifelse(usable, out, NA_real_)
}

# Map per-position interpolation `kind` labels to source-column strings.
.interp_source_label <- function(kind) {
  data.table::fifelse(
    !is.na(kind) & kind == "loglinear",
    "Log-linear interpolation",
    "Linear interpolation"
  )
}

# Argument checks for interp_vec().
.interp_vec_validate <- function(x, y, log_space, rule) {
  if (length(x) != length(y)) {
    cli::cli_abort(
      "`x` and `y` must have the same length, not {length(x)} and {length(y)}."
    )
  }
  if (!rlang::is_bool(log_space)) {
    cli::cli_abort("`log_space` must be a single `TRUE` or `FALSE`.")
  }
  if (!rlang::is_scalar_integerish(rule) || !rule %in% c(1L, 2L)) {
    cli::cli_abort("`rule` must be either 1 or 2.")
  }
  invisible(NULL)
}

# Usable anchors for interp_vec(): numeric, finite position, non-missing value,
# sorted by position, with tied positions averaged. Collapsing ties here (rather
# than leaving them to `stats::approx(ties = "mean")`) keeps the linear and the
# log-space paths on exactly the same anchor set.
.interp_vec_anchors <- function(x, y) {
  x <- as.numeric(x)
  y <- as.numeric(y)
  keep <- is.finite(x) & !is.na(y)
  if (!all(keep)) {
    x <- x[keep]
    y <- y[keep]
  }
  n_a <- length(x)
  if (n_a < 2L) {
    return(list(x = x, y = y))
  }
  if (is.unsorted(x)) {
    ord <- order(x)
    x <- x[ord]
    y <- y[ord]
  }
  if (!any(x[-1L] == x[-n_a])) {
    return(list(x = x, y = y))
  }
  tie_id <- cumsum(c(TRUE, x[-1L] != x[-n_a]))
  list(
    x = x[!duplicated(tie_id)],
    y = as.numeric(rowsum(y, tie_id, reorder = FALSE)) / tabulate(tie_id)
  )
}

.gfp_interp_vec_core <- function(ax, ay, xout, log_space, rule) {
  n_a <- length(ax)
  n_o <- length(xout)
  out_y <- rep(NA_real_, n_o)
  out_m <- rep(NA_character_, n_o)
  if (n_o == 0L) {
    return(list(y = out_y, method = out_m))
  }
  if (any(is.nan(xout))) {
    out_y[is.nan(xout)] <- NaN
  }

  lo <- findInterval(xout, ax)
  at_end <- !is.na(lo) & lo == n_a
  if (any(at_end)) {
    ei <- which(at_end)
    if (rule == 2L) {
      out_y[ei] <- ay[n_a]
      out_m[ei] <- "linear"
    } else {
      exact_end <- xout[ei] == ax[n_a]
      if (any(exact_end)) {
        ex_i <- ei[exact_end]
        out_y[ex_i] <- ay[n_a]
        out_m[ex_i] <- "linear"
      }
    }
  }
  if (rule == 2L) {
    at_left <- !is.na(lo) & lo == 0L
    if (any(at_left)) {
      out_y[at_left] <- ay[1L]
      out_m[at_left] <- "linear"
    }
  }

  inside <- !is.na(lo) & lo >= 1L & lo < n_a
  if (any(inside)) {
    idx <- which(inside)
    li <- lo[idx]
    is_anc <- xout[idx] == ax[li]
    if (any(is_anc)) {
      ai <- idx[is_anc]
      out_y[ai] <- ay[li[is_anc]]
      out_m[ai] <- "linear"
    }
    if (any(!is_anc)) {
      mi <- idx[!is_anc]
      mli <- li[!is_anc]
      v0 <- ay[mli]
      v1 <- ay[mli + 1L]
      t0 <- ax[mli]
      t1 <- ax[mli + 1L]
      span <- t1 - t0
      frac <- (xout[mi] - t0) / span
      if (log_space) {
        usable <- is.finite(v0) &
          is.finite(v1) &
          v0 > 0 &
          v1 > 0 &
          is.finite(span) &
          span != 0
        if (any(usable)) {
          lv0 <- log(v0[usable])
          out_y[mi[usable]] <- exp(lv0 + frac[usable] * (log(v1[usable]) - lv0))
          out_m[mi[usable]] <- "loglinear"
        }
        if (any(!usable)) {
          nu <- !usable
          val_lin <- v0[nu] + (v1[nu] - v0[nu]) * frac[nu]
          ni <- mi[nu]
          out_y[ni] <- val_lin
          out_m[ni[!is.na(val_lin)]] <- "linear"
        }
      } else {
        val_lin <- v0 + (v1 - v0) * frac
        out_y[mi] <- val_lin
        out_m[mi[!is.na(val_lin)]] <- "linear"
      }
    }
  }
  list(y = out_y, method = out_m)
}

#' Fill gaps summing the previous value of a variable to the value of
#' another variable.
#'
#' @description
#' Fills gaps in a variable with the sum of its previous value and the value
#' of another variable. When a gap has multiple observations, the values are
#' accumulated along the series. When there is a gap at the start of the
#' series, it can either remain unfilled or assume an invisible 0 value before
#' the first observation and start filling with cumulative sum.
#'
#' @param data A data frame containing one observation per row.
#' @param value_col The column containing gaps to be filled.
#' @param change_col The column whose values will be used to fill the gaps.
#' @param time_col The column containing time values. Default: `year`.
#' @param start_with_zero Logical. If TRUE (default), assumes an invisible 0
#'   value before the first observation and fills with cumulative sum starting
#'   from the first change_col value. If FALSE, starting NA values remain
#'   unfilled.
#' @param .by A character vector with the grouping variables (optional).
#'
#' @return A tibble dataframe (ungrouped) where gaps in value_col have been
#'   filled, and a new "source" variable has been created indicating if the
#'   value is original or, in case it has been estimated, the gapfilling method
#'   that has been used.
#'
#' @export
#'
#' @examples
#' sample_tibble <- tibble::tibble(
#'   category = c("a", "a", "a", "a", "a", "a", "b", "b", "b", "b", "b", "b"),
#'   year = c(
#'     "2015", "2016", "2017", "2018", "2019", "2020",
#'     "2015", "2016", "2017", "2018", "2019", "2020"
#'   ),
#'   value = c(NA, 3, NA, NA, 0, NA, 1, NA, NA, NA, 5, NA),
#'   change_variable = c(1, 2, 3, 4, 1, 1, 0, 0, 0, 0, 0, 1)
#' )
#' fill_sum(
#'   sample_tibble,
#'   value,
#'   change_variable,
#'   start_with_zero = FALSE,
#'   .by = c("category")
#' )
#' fill_sum(
#'   sample_tibble,
#'   value,
#'   change_variable,
#'   start_with_zero = TRUE,
#'   .by = c("category")
#' )
fill_sum <- function(
  data,
  value_col,
  change_col,
  time_col = year,
  start_with_zero = TRUE,
  .by = NULL
) {
  value_col_name <- rlang::as_name(rlang::enquo(value_col))
  time_col_name <- rlang::as_name(rlang::enquo(time_col))
  change_col_name <- rlang::as_name(rlang::enquo(change_col))
  source_col_name <- paste0("source_", value_col_name)
  sort_cols <- c(.by, time_col_name)

  need_sort <- nrow(data) > 1L && !.is_sorted_by(data, sort_cols)
  if (need_sort) {
    dt <- data.table::as.data.table(data)
    data.table::setorderv(dt, sort_cols)
    res <- .gfp_fill_sum_core(
      dt,
      value_col_name,
      change_col_name,
      start_with_zero,
      .by
    )
    data.table::set(dt, j = value_col_name, value = res$value)
    data.table::set(dt, j = source_col_name, value = res$source)
    return(whep_carry_access(.dt_to_tibble(dt), data))
  }

  res <- .gfp_fill_sum_core(
    data,
    value_col_name,
    change_col_name,
    start_with_zero,
    .by
  )
  out <- .dt_to_tibble(data)
  out[[value_col_name]] <- res$value
  out[[source_col_name]] <- res$source
  whep_carry_access(out, data)
}

.gfp_fill_sum_core <- function(
  data,
  value_col_name,
  change_col_name,
  start_with_zero,
  by_cols
) {
  val <- as.double(data[[value_col_name]])
  chg <- as.double(data[[change_col_name]])
  n <- length(val)
  if (n == 0L) {
    return(list(value = numeric(), source = character()))
  }
  is_na <- is.na(val)
  filled <- val
  src <- rep("Original", n)
  if (!any(is_na)) {
    return(list(value = filled, source = src))
  }
  src[is_na] <- "Filled with sum"

  if (length(by_cols) > 0L) {
    grp <- data.table::rleidv(data, cols = by_cols)
    new_grp <- if (n == 1L) TRUE else c(TRUE, grp[-1L] != grp[-n])
  } else {
    new_grp <- c(TRUE, rep.int(FALSE, n - 1L))
  }

  na_idx <- which(is_na)
  n_na <- length(na_idx)
  run_start <- if (n_na == 1L) {
    TRUE
  } else {
    c(TRUE, (na_idx[-1L] != na_idx[-n_na] + 1L) | new_grp[na_idx[-1L]])
  }
  run_id <- cumsum(run_start)
  rs_pos <- which(run_start)
  re_pos <- c(rs_pos[-1L] - 1L, n_na)
  run_len <- re_pos - rs_pos + 1L
  rs_row <- na_idx[rs_pos]
  at_grp_start <- new_grp[rs_row]
  keep_run <- start_with_zero | !at_grp_start

  one_run <- keep_run & run_len == 1L
  if (any(one_run)) {
    r1 <- rs_row[one_run]
    g1 <- at_grp_start[one_run]
    if (any(g1)) {
      filled[r1[g1]] <- chg[r1[g1]]
    }
    if (any(!g1)) {
      r1p <- r1[!g1]
      filled[r1p] <- val[r1p - 1L] + chg[r1p]
    }
  }

  multi_run <- keep_run & run_len >= 2L
  if (any(multi_run)) {
    in_run <- logical(n)
    in_run[na_idx[multi_run[run_id]]] <- TRUE
    anc_rows <- rs_row[multi_run & !at_grp_start] - 1L
    in_run[anc_rows] <- TRUE
    sub_idx <- which(in_run)
    sub_start <- logical(n)
    sub_start[anc_rows] <- TRUE
    if (start_with_zero) {
      sub_start[rs_row[multi_run & at_grp_start]] <- TRUE
    }
    sub_seg <- cumsum(sub_start[sub_idx])
    sub_is_na <- is_na[sub_idx]
    sub_x <- data.table::fifelse(sub_is_na, chg[sub_idx], val[sub_idx])
    tmp <- data.table::setDT(list(.run_id = sub_seg, cp = sub_x))
    cs <- tmp[,
      list(cumsum(.SD[[1L]])),
      by = ".run_id",
      .SDcols = "cp"
    ][[2L]]
    filled[sub_idx[sub_is_na]] <- cs[sub_is_na]
  }

  src[is.na(filled)] <- NA_character_
  list(value = filled, source = src)
}

#' Fill gaps using growth rates from proxy variables
#'
#' @description
#'   Fills missing values using growth rates from a proxy variable (reference
#'   series). Supports regional aggregations, weighting, and linear
#'   interpolation for small gaps.
#'
#' @param data A data frame containing time series data.
#' @param value_col The column containing values to fill.
#' @param proxy_col Character or vector. Proxy variable(s) for calculating
#'   growth rates. Supports multiple syntax formats:
#'   - **Simple numeric proxy** (e.g., `"population"`): Auto-detects numeric
#'     columns and uses them as proxy variable. Inherits the `.by`
#'     parameter to compute proxy values per group.
#'   - **Simple categorical proxy** (e.g., `"region"`): Auto-detects
#'     categorical columns and interprets as `value_col:region`. Aggregates
#'     `value_col` by the specified groups.
#'   - **Advanced syntax** (e.g., `"gdp:region"`): Format is
#'     `"variable:group1+group2"`. Aggregates variable by specified groups.
#'   - **Hierarchical fallback** (e.g., `c("population", "gdp:region")`):
#'     Tries first proxy, falls back to second if first fails.
#'   - **Weighted aggregation** (e.g., `"gdp[population]"`): Weight variable
#'     by specified column during aggregation.
#' @param time_col The column containing time values. Default: `year`.
#' @param .by A character vector with the grouping variables (optional).
#' @param max_gap Numeric. Maximum calendar-year gap span to fill. For interior
#'   gaps, measured as missing calendar years strictly between the two
#'   bracketing anchors (`(t_next - t_prev) - 1`); for leading and trailing
#'   gaps, measured as calendar years from the anchor to the furthest missing
#'   observation (`t_next - t_start` or `t_end - t_prev`). On an annual panel
#'   this equals the missing-row count. Default: `Inf`.
#' @param max_gap_linear Numeric. Maximum calendar-year span for linear
#'   interpolation of interior gaps, measured on the same calendar-year scale
#'   as `max_gap`. Default: `3`.
#' @param fill_scope Quosure. Filter expression to limit filling scope.
#'   Default: NULL.
#' @param value_smooth_window Integer. Window size for a centered moving
#'   average applied to the value column before gap-filling. Useful for
#'   variables with high inter-annual variability. If `NULL` (default), no
#'   smoothing is applied.
#' @param proxy_smooth_window Integer. Window size for moving average smoothing
#'   of proxy reference values before computing growth rates. Default: 1.
#' @param output_format Character. Output format: "clean" or "detailed".
#'   Default: "clean".
#' @param verbose Logical. Print progress messages. Default: TRUE.
#' @param max_jump Numeric. Maximum allowed multiplicative ratio
#'   (`max(v1 / v0, v0 / v1)`) across an interior gap's bracketing anchors and
#'   per single proxy growth step (`max(1 + g, 1 / (1 + g))`). Must be `>= 1`
#'   (or `Inf`). Default: `Inf` (no limit).
#'
#' @return
#'   A tibble with filled values. If `output_format = "clean"`, returns
#'   original columns with updated `value_col` and added source column. If
#'   `"detailed"`, includes all intermediate columns.
#'
#' @details
#'   **Combined Growth Sequence (Hierarchical Interpolation):**
#'
#'   When using multiple proxies with hierarchical fallback, the function
#'   implements an intelligent combined growth sequence strategy:
#'
#'   1. Better proxies (earlier in hierarchy) are tried first for each gap.
#'   2. If a better proxy has partial coverage within a gap, those growth
#'      rates are used for the covered positions.
#'   3. Fallback proxies fill only the remaining positions where better
#'      proxies are not available.
#'   4. Values filled by better proxies are protected from being overwritten.
#'
#' @export
#'
#' @examples
#' # Fill GDP using population as proxy
#' data <- tibble::tibble(
#'   country = rep("ESP", 4),
#'   year = 2010:2013,
#'   gdp = c(1000, NA, NA, 1200),
#'   population = c(46, 46.5, 47, 47.5)
#' )
#'
#' fill_proxy_growth(
#'   data,
#'   value_col = gdp,
#'   proxy_col = "population",
#'   .by = "country"
#' )
#'
#' @seealso [fill_linear()], [fill_sum()]
fill_proxy_growth <- function(
  data,
  value_col,
  proxy_col,
  time_col = year,
  .by = NULL,
  max_gap = Inf,
  max_gap_linear = 3,
  fill_scope = NULL,
  value_smooth_window = NULL,
  proxy_smooth_window = 1,
  output_format = "clean",
  verbose = TRUE,
  max_jump = Inf
) {
  # Convert column names to strings for internal use
  value_col_name <- rlang::as_name(rlang::enquo(value_col))
  time_col_name <- rlang::as_name(rlang::enquo(time_col))

  # Narrow working frame to only the columns referenced by this call when
  # output_format == "clean" and fill_scope is NULL so untouched columns are
  # never copied across internal data.table operations.
  narrow <- identical(output_format, "clean") &&
    is.null(fill_scope) &&
    is.data.frame(data)
  if (narrow) {
    needed <- .fg_needed_cols(
      data,
      value_col_name,
      proxy_col,
      time_col_name,
      .by
    )
    if (!is.null(needed) && length(needed) < ncol(data)) {
      work_in <- unclass(data)[needed]
      data.table::setDT(work_in)
      filled <- .fg_run_core(
        work_in,
        value_col_name,
        proxy_col,
        time_col_name,
        .by,
        max_gap,
        max_gap_linear,
        fill_scope,
        value_smooth_window,
        proxy_smooth_window,
        output_format,
        verbose,
        max_jump = max_jump,
        .copy = FALSE,
        .shallow = TRUE
      )
      src_col <- paste0("source_", value_col_name)
      out <- .dt_to_tibble(data)
      out[[value_col_name]] <- filled[[value_col_name]]
      out[[src_col]] <- filled[[src_col]]
      return(whep_carry_access(out, data))
    }
  }

  whep_carry_access(
    .dt_to_tibble(.fg_run_core(
      data,
      value_col_name,
      proxy_col,
      time_col_name,
      .by,
      max_gap,
      max_gap_linear,
      fill_scope,
      value_smooth_window,
      proxy_smooth_window,
      output_format,
      verbose,
      max_jump = max_jump,
      .copy = TRUE
    )),
    data
  )
}

.fg_needed_cols <- function(data, value_col, proxy_col, time_col, .by) {
  dnames <- names(data)
  src_col <- paste0("source_", value_col)
  proxy_cols <- unlist(
    lapply(proxy_col, \(p) {
      spec <- suppressWarnings(
        .parse_proxy_spec(p, data, value_col, .by, FALSE)
      )
      c(spec$source_var, spec$present_group_vars, spec$weight_col)
    }),
    use.names = FALSE
  )
  cols <- unique(c(
    value_col,
    time_col,
    .by,
    intersect(src_col, dnames),
    proxy_cols
  ))
  cols <- intersect(cols[!is.na(cols)], dnames)
  if (!all(c(value_col, time_col) %in% cols)) {
    return(NULL)
  }
  cols
}

.fg_run_core <- function(
  data,
  value_col_name,
  proxy_col,
  time_col_name,
  .by,
  max_gap,
  max_gap_linear,
  fill_scope,
  value_smooth_window,
  proxy_smooth_window,
  output_format,
  verbose,
  max_jump = Inf,
  .copy = TRUE,
  .shallow = FALSE
) {
  dt <- if (data.table::is.data.table(data)) {
    if (.copy) data.table::copy(data) else data
  } else {
    data.table::as.data.table(data)
  }
  data.table::setalloccol(dt)

  # 1. Setup and Validation
  setup <- .fg_setup(
    dt,
    value_col_name,
    time_col_name,
    .by,
    fill_scope,
    value_smooth_window,
    proxy_smooth_window,
    max_gap,
    max_gap_linear,
    max_jump
  )

  data_work <- setup$data_work
  by_cols <- .by %||% character(0)
  sort_cols <- unique(c(by_cols, time_col_name))
  needs_reorder <- nrow(data_work) > 1L && !.is_sorted_by(data_work, sort_cols)
  if (needs_reorder) {
    if (.shallow) {
      data_work <- data.table::copy(data_work)
    }
    data.table::set(
      data_work,
      j = ".orig_order",
      value = seq_len(nrow(data_work))
    )
    data.table::setorderv(data_work, sort_cols)
  }
  grp <- if (length(by_cols) > 0L && nrow(data_work) > 0L) {
    data.table::rleidv(data_work, cols = by_cols)
  } else {
    NULL
  }

  # 2. Calculate Growth Rates
  data_work <- .fg_compute_all_growth_rates(
    data_work,
    proxy_col,
    value_col_name,
    .by,
    setup$inputs$proxy_smooth_window,
    time_col_name,
    verbose,
    pre_sorted = TRUE,
    grp = grp
  )

  # 3. Apply Filling (Hierarchical)
  data_work <- .fg_apply_hierarchical_filling(
    data_work,
    proxy_col,
    value_col_name,
    setup$cols,
    setup$inputs$max_gap,
    setup$inputs$max_gap_linear,
    setup$inputs$max_jump,
    time_col_name,
    .by,
    verbose,
    pre_sorted = TRUE,
    grp = grp
  )

  if (needs_reorder) {
    data.table::setorderv(data_work, ".orig_order")
    data.table::set(data_work, j = ".orig_order", value = NULL)
  }

  # 4. Finalize
  .fg_finalize_and_report(
    data_work,
    setup$n_orig_na,
    value_col_name,
    setup$cols,
    setup$scope_mask,
    output_format,
    verbose
  )
}

# --- 1. Setup & Validation Helpers ---

.fg_setup <- function(
  data,
  value_col,
  time_col,
  .by,
  fill_scope,
  value_smooth_window,
  proxy_smooth_window,
  max_gap,
  max_gap_linear,
  max_jump
) {
  inputs <- .fg_validate_inputs(
    data,
    value_col,
    time_col,
    .by,
    value_smooth_window,
    proxy_smooth_window,
    max_gap,
    max_gap_linear,
    max_jump
  )
  n_orig_na <- sum(is.na(inputs$data[[value_col]]))
  scope_mask <- .fg_calculate_scope_mask(inputs$data, fill_scope)
  prep <- .fg_prepare_working_columns(
    inputs$data,
    value_col,
    inputs$value_smooth_window,
    .by
  )

  list(
    inputs = inputs,
    n_orig_na = n_orig_na,
    scope_mask = scope_mask,
    data_work = prep$data_work,
    cols = list(
      source = prep$source_col,
      raw_missing = prep$raw_missing_col,
      raw_numeric = prep$raw_numeric_col,
      raw = prep$raw_col,
      orig_val = prep$original_value_numeric,
      orig_source = prep$original_source
    )
  )
}

.fg_validate_inputs <- function(
  data,
  value_col,
  time_col,
  .by,
  value_smooth_window,
  proxy_smooth_window,
  max_gap,
  max_gap_linear,
  max_jump
) {
  if (!rlang::has_name(data, time_col)) {
    cli::cli_abort("Time column '{time_col}' not found in data")
  }
  if (!rlang::has_name(data, value_col)) {
    cli::cli_abort("Value column '{value_col}' not found in data")
  }
  if (
    !is.null(value_smooth_window) &&
      (!rlang::is_scalar_integerish(value_smooth_window, finite = TRUE) ||
        value_smooth_window < 1)
  ) {
    cli::cli_abort("`value_smooth_window` must be a positive integer or NULL")
  }
  if (
    !rlang::is_scalar_integerish(proxy_smooth_window, finite = TRUE) ||
      proxy_smooth_window < 1
  ) {
    cli::cli_abort("`proxy_smooth_window` must be a positive integer")
  }
  proxy_smooth_window <- as.integer(proxy_smooth_window)

  if (!is.null(.by)) {
    missing <- setdiff(.by, names(data))
    if (length(missing) > 0) {
      cli::cli_abort(
        "Group columns not found: {paste(missing, collapse = ', ')}"
      )
    }
  }
  max_gap <- .validate_max_gap(max_gap, allow_null = TRUE)
  max_gap_linear <- .validate_max_gap(max_gap_linear, allow_null = FALSE)
  max_jump <- .validate_max_jump(max_jump)

  list(
    data = data,
    value_smooth_window = value_smooth_window,
    proxy_smooth_window = proxy_smooth_window,
    max_gap = max_gap,
    max_gap_linear = max_gap_linear,
    max_jump = max_jump
  )
}

.fg_calculate_scope_mask <- function(data, fill_scope) {
  if (is.null(fill_scope)) {
    return(rep(TRUE, nrow(data)))
  }
  fill_scope_expr <- rlang::enquo(fill_scope)
  dt <- if (data.table::is.data.table(data)) {
    data
  } else {
    data.table::as.data.table(data)
  }
  scope_mask <- dt[, eval(rlang::quo_get_expr(fill_scope_expr), .SD)]
  if (!is.logical(scope_mask) || length(scope_mask) != nrow(data)) {
    cli::cli_abort(
      "`fill_scope` must evaluate to a logical vector with length equal to nrow(data)"
    )
  }
  scope_mask[is.na(scope_mask)] <- FALSE
  scope_mask
}

.fg_prepare_working_columns <- function(
  dt,
  value_col,
  value_smooth_window,
  .by
) {
  function_tag <- "proxy"
  orig_raw_col <- paste0(value_col, "_raw_original")
  if (!orig_raw_col %in% names(dt)) {
    data.table::set(
      dt,
      j = orig_raw_col,
      value = suppressWarnings(as.numeric(dt[[value_col]]))
    )
  }
  snapshot_base <- paste0(value_col, "_raw_", function_tag)
  snapshot_col <- snapshot_base
  snapshot_index <- 1L
  while (snapshot_col %in% names(dt)) {
    snapshot_index <- snapshot_index + 1L
    snapshot_col <- paste0(snapshot_base, "_", snapshot_index)
  }

  raw_col <- snapshot_col
  raw_numeric_col <- paste0(raw_col, "_numeric")
  raw_missing_col <- paste0(raw_col, "_missing")
  source_col <- paste0("source_", value_col)
  has_source_col <- source_col %in% names(dt)

  orig_val_num <- suppressWarnings(as.numeric(dt[[value_col]]))
  orig_val_num[!is.finite(orig_val_num)] <- NA_real_
  original_source <- if (has_source_col) {
    as.character(dt[[source_col]])
  } else {
    data.table::fifelse(is.na(orig_val_num), "missing", "original")
  }

  # Apply smoothing to value column if requested. Smoothed values are used for
  # interpolation anchors while original non-NA values are always preserved.
  data.table::set(dt, j = raw_col, value = dt[[value_col]])
  if (!is.null(value_smooth_window)) {
    smooth_v <- .gfp_fg_smooth_val(dt, orig_val_num, value_smooth_window, .by)
    data.table::set(dt, j = raw_numeric_col, value = smooth_v)
  } else {
    data.table::set(dt, j = raw_numeric_col, value = orig_val_num)
  }

  raw_missing <- is.na(orig_val_num)
  data.table::set(dt, j = raw_missing_col, value = raw_missing)

  val_filled <- data.table::fifelse(
    !is.na(orig_val_num),
    orig_val_num,
    dt[[raw_numeric_col]]
  )
  src_vec <- if (has_source_col) {
    as.character(dt[[source_col]])
  } else {
    data.table::fifelse(raw_missing, "missing", "original")
  }
  src_vec[is.na(val_filled)] <- "missing"
  data.table::set(dt, j = value_col, value = val_filled)
  data.table::set(dt, j = source_col, value = src_vec)

  list(
    data_work = dt,
    source_col = source_col,
    raw_missing_col = raw_missing_col,
    raw_numeric_col = raw_numeric_col,
    raw_col = raw_col,
    original_value_numeric = orig_val_num,
    original_source = original_source
  )
}

.gfp_fg_smooth_val <- function(dt, vals, window, by_cols) {
  n <- length(vals)
  if (n == 0L || window <= 1L) {
    return(as.double(vals))
  }
  if (length(by_cols) == 0L) {
    return(.gfp_smooth_centered_grp(vals, window, NULL))
  }
  if (.is_sorted_by(dt, by_cols)) {
    grp <- data.table::rleidv(dt, cols = by_cols)
    return(.gfp_smooth_centered_grp(vals, window, grp))
  }
  tmp <- data.table::as.data.table(as.list(dt)[by_cols])
  data.table::set(tmp, j = ".gfp_row", value = seq_len(n))
  data.table::setorderv(tmp, by_cols)
  ord <- tmp[[".gfp_row"]]
  grp <- data.table::rleidv(tmp, cols = by_cols)
  sm <- .gfp_smooth_centered_grp(vals[ord], window, grp)
  out <- numeric(n)
  out[ord] <- sm
  out
}

.fg_finalize_and_report <- function(
  data_work,
  n_orig_na,
  value_col,
  cols,
  scope_mask,
  output_format,
  verbose
) {
  result <- .fg_finalize_output(
    data_work,
    value_col,
    cols,
    scope_mask,
    output_format
  )

  if (verbose) {
    n_final <- sum(is.na(result[[value_col]]))
    cli::cli_inform(
      "Total filled: {n_orig_na - n_final} out of {n_orig_na} missing values"
    )
  }
  result
}

# --- 2. Growth Calculation Logic ---

.fg_compute_all_growth_rates <- function(
  data_work,
  proxy_col,
  value_col,
  .by,
  smooth_window,
  time_col,
  verbose,
  pre_sorted = FALSE,
  grp = NULL
) {
  for (i in seq_along(proxy_col)) {
    spec <- .parse_proxy_spec(
      proxy_col[i],
      data_work,
      value_col,
      .by,
      verbose
    )
    data_work <- .fg_calc_single_spec(
      data_work,
      spec,
      i,
      smooth_window,
      .by,
      time_col,
      verbose,
      pre_sorted = pre_sorted,
      grp = grp
    )
  }
  data_work
}

.fg_calc_single_spec <- function(
  dt,
  spec,
  idx,
  smooth_window,
  .by,
  time_col,
  verbose,
  pre_sorted = FALSE,
  grp = NULL
) {
  growth_col <- paste0("growth_", idx, "_", spec$spec_name)
  obs_col <- paste0("n_obs_", idx, "_", spec$spec_name)

  if (verbose) {
    cli::cli_inform("Calculating growth rates for: {spec$spec_name}")
  }

  # Fast path for unaggregated per-series proxy (e.g. proxy_col = "pop" with
  # `.by` matching `present_group_vars`, no weights, already sorted, unique
  # `(by, time)` rows): each (time, group) cell has size 1, so individual
  # growth IS the group summary without aggregate() or merge().
  if (
    is.null(spec$weight_col) &&
      spec$source_var %in% names(dt) &&
      length(spec$present_group_vars) > 0L &&
      setequal(spec$present_group_vars, .by) &&
      nrow(dt) > 0L
  ) {
    series_vars <- .fg_series_vars(spec, .by, names(dt))
    sort_cols <- unique(c(series_vars, time_col))
    is_ord <- pre_sorted || .is_sorted_by(dt, sort_cols)
    if (is_ord) {
      nn <- nrow(dt)
      g_use <- if (pre_sorted && !is.null(grp)) {
        grp
      } else {
        data.table::rleidv(dt, cols = series_vars)
      }
      yr_v <- as.numeric(dt[[time_col]])
      same_g <- if (nn <= 1L) logical(0) else g_use[-1L] == g_use[-nn]
      has_dup <- nn > 1L && any(same_g & yr_v[-1L] == yr_v[-nn], na.rm = TRUE)
      if (!has_dup) {
        src_v <- .compute_ma_base_dt(
          dt,
          spec$source_var,
          smooth_window,
          series_vars
        )
        new_grp <- if (nn == 1L) TRUE else c(TRUE, !same_g)
        lag_src <- data.table::shift(src_v, 1L, fill = NA_real_)
        lag_yr <- data.table::shift(yr_v, 1L, fill = NA_real_)
        lag_src[new_grp] <- NA_real_
        lag_yr[new_grp] <- NA_real_
        ind_g <- data.table::fifelse(
          yr_v == lag_yr + 1 & !is.na(src_v) & !is.na(lag_src) & lag_src > 0,
          (src_v - lag_src) / lag_src,
          NA_real_
        )
        data.table::set(dt, j = growth_col, value = ind_g)
        data.table::set(
          dt,
          j = obs_col,
          value = data.table::fifelse(is.na(ind_g), NA_integer_, 1L)
        )
        return(dt)
      }
    }
  }

  if (!spec$source_var %in% names(dt) || nrow(dt) == 0L) {
    return(.fg_add_empty_cols(dt, growth_col, obs_col))
  }
  series_vars <- .fg_series_vars(spec, .by, names(dt))
  by_cols <- .by %||% character(0)
  extra_vars <- setdiff(series_vars, by_cols)
  can_reuse <- pre_sorted &&
    (length(extra_vars) == 0L || .gfp_fg_is_const_within(dt, grp, extra_vars))

  if (can_reuse) {
    prep <- .fg_growth_calc_individual(
      dt,
      spec,
      smooth_window,
      .by,
      time_col,
      grp = grp
    )
  } else {
    prep <- .fg_growth_prep(dt, spec, .by, time_col)
    if (nrow(prep) == 0L) {
      return(.fg_add_empty_cols(dt, growth_col, obs_col))
    }
    prep <- .fg_growth_calc_individual(
      prep,
      spec,
      smooth_window,
      .by,
      time_col
    )
  }

  # 3. Aggregate to Groups
  summary_dt <- .fg_growth_aggregate(
    prep,
    spec,
    growth_col,
    obs_col,
    time_col
  )

  join_keys <- c(time_col, spec$present_group_vars)
  if (length(spec$present_group_vars) == 0L) {
    join_keys <- time_col
  }
  .gfp_fg_attach_summary(dt, summary_dt, join_keys, growth_col, obs_col)
}

.gfp_fg_is_const_within <- function(dt, grp, extra_vars) {
  if (is.null(grp)) {
    return(FALSE)
  }
  n <- length(grp)
  if (n <= 1L) {
    return(TRUE)
  }
  same_g <- grp[-1L] == grp[-n]
  for (col in extra_vars) {
    x <- dt[[col]]
    x1 <- x[-n]
    x2 <- x[-1L]
    same_x <- (x1 == x2) | (is.na(x1) & is.na(x2))
    same_x[is.na(same_x)] <- FALSE
    if (any(same_g & !same_x)) {
      return(FALSE)
    }
  }
  TRUE
}

.gfp_fg_attach_summary <- function(
  dt,
  summary_dt,
  join_keys,
  growth_col,
  obs_col
) {
  if (nrow(summary_dt) == 0L) {
    n <- nrow(dt)
    data.table::set(dt, j = growth_col, value = rep(NA_real_, n))
    data.table::set(dt, j = obs_col, value = rep(NA_integer_, n))
    data.table::setcolorder(dt, join_keys)
    return(dt)
  }
  if (length(join_keys) == 1L) {
    m <- match(dt[[join_keys]], summary_dt[[join_keys]])
  } else {
    keys_dt <- as.list(dt)[join_keys]
    data.table::setDT(keys_dt)
    m <- summary_dt[keys_dt, on = join_keys, which = TRUE]
  }
  data.table::set(dt, j = growth_col, value = summary_dt[[growth_col]][m])
  data.table::set(dt, j = obs_col, value = summary_dt[[obs_col]][m])
  data.table::setcolorder(dt, join_keys)
  dt
}

# The columns that identify one individual proxy series: the caller's `.by`
# groups plus the spec's aggregation groups. Lags and moving averages of the
# proxy must be taken within a series, not within the coarser aggregation
# group, or they reach across the boundary between two series of the same
# group whenever their year coverages are disjoint but adjacent (#608).
.fg_series_vars <- function(spec, .by, data_names) {
  series_vars <- unique(c(.by, spec$present_group_vars))
  series_vars[series_vars %in% data_names]
}

.fg_growth_prep <- function(data, spec, .by, time_col) {
  if (!spec$source_var %in% names(data)) {
    return(data.table::data.table())
  }

  lag_vars <- .fg_series_vars(spec, .by, names(data))

  cols <- unique(c(time_col, lag_vars, spec$source_var, spec$weight_col))
  cols <- cols[!is.na(cols)]

  if (data.table::is.data.table(data)) {
    dt <- data[, ..cols]
  } else {
    dt <- data.table::as.data.table(unclass(data)[cols])
  }
  sort_cols <- unique(c(lag_vars, time_col))
  if (!.is_sorted_by(dt, sort_cols)) {
    data.table::setorderv(dt, sort_cols)
  }
  dt
}

.fg_growth_calc_individual <- function(
  data,
  spec,
  window,
  .by,
  time_col,
  grp = NULL
) {
  # Smooth and lag within the individual series, not within the coarser
  # aggregation group (#608).
  series_vars <- .fg_series_vars(spec, .by, names(data))
  by_vars <- if (length(series_vars) > 0L) series_vars else NULL

  dt <- if (data.table::is.data.table(data)) {
    data
  } else {
    data.table::as.data.table(data)
  }
  nn <- nrow(dt)
  agg_keys <- unique(c(time_col, spec$present_group_vars))
  if (nn == 0L) {
    out <- data.table::as.data.table(as.list(dt)[agg_keys])
    data.table::set(out, j = "ind_growth", value = numeric())
    if (!is.null(spec$weight_col)) {
      data.table::set(out, j = "lag_weight", value = numeric())
    }
    return(out)
  }

  src_v <- .compute_ma_base_dt(dt, spec$source_var, window, by_vars)
  yr_v <- as.numeric(dt[[time_col]])
  lag_src <- data.table::shift(src_v, 1L, fill = NA_real_)
  lag_yr <- data.table::shift(yr_v, 1L, fill = NA_real_)
  if (length(by_vars) > 0L) {
    g_use <- if (!is.null(grp)) {
      grp
    } else {
      data.table::rleidv(dt, cols = by_vars)
    }
    new_grp <- if (nn == 1L) TRUE else c(TRUE, g_use[-1L] != g_use[-nn])
    lag_src[new_grp] <- NA_real_
    lag_yr[new_grp] <- NA_real_
  } else {
    new_grp <- NULL
  }

  ok <- !is.na(lag_src) & !is.na(src_v) & lag_src > 0 & (yr_v == lag_yr + 1)
  keep_idx <- which(ok)
  ind_g_keep <- (src_v[keep_idx] - lag_src[keep_idx]) / lag_src[keep_idx]
  if (anyNA(ind_g_keep)) {
    keep_ok <- !is.na(ind_g_keep)
    keep_idx <- keep_idx[keep_ok]
    ind_g_keep <- ind_g_keep[keep_ok]
  }
  out_list <- lapply(agg_keys, function(k) dt[[k]][keep_idx])
  names(out_list) <- agg_keys
  out_list[["ind_growth"]] <- ind_g_keep
  if (!is.null(spec$weight_col)) {
    w_v <- as.numeric(dt[[spec$weight_col]])
    out_list[["lag_weight"]] <- w_v[keep_idx - 1L]
  }
  data.table::setDT(out_list)
  out_list
}

.fg_growth_aggregate <- function(
  data,
  spec,
  growth_col,
  obs_col,
  time_col
) {
  by_vars <- c(time_col, spec$present_group_vars)
  if (length(spec$present_group_vars) == 0L) {
    by_vars <- time_col
  }

  # Setup weights. `lag_weight` is the weight of the period each growth rate was
  # measured over, aligned by .fg_growth_calc_individual() before it dropped the
  # rows without a growth rate.
  has_w <- !is.null(spec$weight_col) && rlang::has_name(data, "lag_weight")

  dt <- if (data.table::is.data.table(data)) {
    data
  } else {
    data.table::as.data.table(data)
  }

  if (has_w) {
    return(.gfp_fg_agg_weighted(dt, by_vars, growth_col, obs_col))
  }
  result <- dt[, .(g_val = mean(ind_growth), o_val = .N), by = by_vars]
  data.table::setnames(result, c("g_val", "o_val"), c(growth_col, obs_col))
  result
}

.gfp_fg_agg_weighted <- function(dt, by_vars, growth_col, obs_col) {
  n <- nrow(dt)
  if (n == 0L) {
    out <- dt[, by_vars, with = FALSE]
    data.table::set(out, j = growth_col, value = numeric())
    data.table::set(out, j = obs_col, value = integer())
    return(out)
  }
  g <- dt[["ind_growth"]]
  w <- dt[["lag_weight"]]
  usable <- !is.na(w) & is.finite(w) & w > 0
  work <- as.list(dt)[by_vars]
  work[[".gfp_gw"]] <- data.table::fifelse(usable, g * w, 0)
  work[[".gfp_wu"]] <- data.table::fifelse(usable, w, 0)
  work[[".gfp_nu"]] <- as.double(usable)
  work[[".gfp_g"]] <- g
  work[[".gfp_na"]] <- rep.int(1, n)
  data.table::setDT(work)
  sum_cols <- c(".gfp_gw", ".gfp_wu", ".gfp_nu", ".gfp_g", ".gfp_na")
  agg <- work[, lapply(.SD, sum), by = by_vars, .SDcols = sum_cols]
  nu <- agg[[".gfp_nu"]]
  has_u <- nu > 0
  g_val <- data.table::fifelse(
    has_u,
    agg[[".gfp_gw"]] / agg[[".gfp_wu"]],
    agg[[".gfp_g"]] / agg[[".gfp_na"]]
  )
  o_val <- as.integer(data.table::fifelse(has_u, nu, agg[[".gfp_na"]]))
  data.table::set(agg, j = sum_cols, value = NULL)
  data.table::set(agg, j = growth_col, value = g_val)
  data.table::set(agg, j = obs_col, value = o_val)
  agg
}

# Weighted mean growth rate for one (time, group) cell, and the number of rows
# behind it. A row whose aligned weight is missing or non-positive cannot be
# weighted; if that leaves no weight at all, the plain mean stands in. Names the
# two results explicitly: the weighted branch used to rename `V1`/`V2`, which
# data.table has never called them here, so every weighted proxy spec -- the
# documented `"gdp[population]"` syntax -- aborted in `setnames()` (#171).
.fg_weighted_growth <- function(growth, weight) {
  usable <- !is.na(weight) & is.finite(weight) & weight > 0
  if (!any(usable)) {
    return(list(g_val = mean(growth), o_val = length(growth)))
  }
  list(
    g_val = sum(growth[usable] * weight[usable]) / sum(weight[usable]),
    o_val = sum(usable)
  )
}

.fg_add_empty_cols <- function(dt, g_col, o_col) {
  n <- nrow(dt)
  data.table::set(dt, j = g_col, value = rep(NA_real_, n))
  data.table::set(dt, j = o_col, value = rep(0L, n))
  dt
}

# --- 3. Filling Logic (Vectorized) ---

.fg_apply_hierarchical_filling <- function(
  dt,
  proxy_cols,
  value_col,
  cols,
  max_gap,
  max_gap_lin,
  max_jump,
  time_col,
  .by,
  verbose,
  pre_sorted = FALSE,
  grp = NULL
) {
  if (verbose) {
    cli::cli_inform("Step 2: Applying hierarchical filling...")
  }

  by_cols <- .by %||% character(0)
  specs <- lapply(proxy_cols, function(p) {
    .parse_proxy_spec(p, dt, value_col, .by, FALSE)$spec_name
  })

  # Save original order only when sorting is actually needed
  sort_cols <- unique(c(by_cols, time_col))
  needs_reorder <- !pre_sorted && !.is_sorted_by(dt, sort_cols)
  if (needs_reorder) {
    data.table::set(dt, j = ".orig_order", value = seq_len(nrow(dt)))
    data.table::setorderv(dt, sort_cols)
  }

  if (is.null(grp) && length(by_cols) > 0L && nrow(dt) > 0L) {
    grp <- data.table::rleidv(dt, cols = by_cols)
  }

  # Compute run structure and calendar-year span from raw_missing (static)
  dt <- .fg_add_run_info(dt, cols$raw_missing, time_col, by_cols, grp = grp)

  # Gap eligibility (calendar-year span within max_gap)
  gap_ok <- .fg_gap_eligible(dt, value_col, max_gap, max_jump)
  small_internal <- dt$.run_internal &
    max_gap_lin > 0 &
    dt$.run_span <= max_gap_lin
  large_internal <- dt$.run_internal & !small_internal
  dir_ok <- gap_ok & dt$.run_is_na & !large_internal
  lin_ok <- gap_ok & dt$.run_is_na & small_internal
  geo_ok <- gap_ok & dt$.run_is_na & large_internal

  for (i in seq_along(proxy_cols)) {
    if (!anyNA(dt[[value_col]])) {
      break
    }

    spec_name <- specs[[i]]
    g_col <- paste0("growth_", i, "_", spec_name)
    m_name <- paste0("growth_", spec_name)

    if (verbose) {
      cli::cli_inform("  Applying proxy level {i}: {proxy_cols[i]}")
    }

    dt <- .fg_fill_forward_vec(
      dt,
      value_col,
      g_col,
      cols$source,
      m_name,
      dir_ok,
      by_cols,
      grp = grp,
      max_jump = max_jump
    )
    dt <- .fg_fill_backward_vec(
      dt,
      value_col,
      g_col,
      cols$source,
      paste0(m_name, "_back"),
      dir_ok,
      by_cols,
      grp = grp,
      max_jump = max_jump
    )

    if (i == 1L) {
      dt <- .fg_fill_bridge_linear_vec(
        dt,
        value_col,
        cols$source,
        time_col,
        lin_ok,
        by_cols,
        grp = grp
      )
    }

    # Bridge geometric: internal, larger gaps (calendar years > max_gap_lin)
    dt <- .fg_fill_bridge_geo_vec(
      dt,
      value_col,
      g_col,
      cols$source,
      i,
      specs,
      m_name,
      geo_ok,
      by_cols,
      grp = grp,
      max_jump = max_jump
    )
  }

  # Clean up and restore original order only if reordered
  if (needs_reorder) {
    data.table::setorderv(dt, ".orig_order")
    data.table::set(dt, j = ".orig_order", value = NULL)
  }
  data.table::set(
    dt,
    j = c(".run_id", ".run_span", ".run_is_na", ".run_internal"),
    value = NULL
  )
  dt
}

.fg_gap_eligible <- function(dt, value_col, max_gap, max_jump) {
  if (is.null(max_gap) || is.infinite(max_gap)) {
    gap_ok <- rep(TRUE, nrow(dt))
  } else if (max_gap <= 0) {
    gap_ok <- !dt$.run_is_na
  } else {
    gap_ok <- !dt$.run_is_na | dt$.run_span <= max_gap
  }
  if (is.finite(max_jump)) {
    gap_ok <- gap_ok & .fg_interior_jump_ok(dt, value_col, max_jump)
  }
  gap_ok
}

.fg_interior_jump_ok <- function(dt, value_col, max_jump) {
  n <- nrow(dt)
  if (n == 0L) {
    return(logical())
  }
  run_id <- dt$.run_id
  run_change <- c(TRUE, run_id[-1L] != run_id[-n])
  r_start <- which(run_change)
  r_end <- c(r_start[-1L] - 1L, n)
  r_internal <- dt$.run_internal[r_start]
  if (!any(r_internal)) {
    return(rep(TRUE, n))
  }
  vals <- dt[[value_col]]
  v_prev <- vals[pmax(1L, r_start - 1L)]
  v_next <- vals[pmin(n, r_end + 1L)]
  r_ok <- !r_internal | (.jump_ratio(v_prev, v_next) <= max_jump)
  r_ok[run_id]
}

.fg_add_run_info <- function(dt, miss_col, time_col, by_cols, grp = NULL) {
  is_miss <- dt[[miss_col]]
  is_miss[is.na(is_miss)] <- TRUE
  n <- length(is_miss)
  if (n == 0L) {
    data.table::set(dt, j = ".run_id", value = integer())
    data.table::set(dt, j = ".run_span", value = numeric())
    data.table::set(dt, j = ".run_is_na", value = logical())
    data.table::set(dt, j = ".run_internal", value = logical())
    return(dt)
  }
  if (length(by_cols) > 0L) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(dt, cols = by_cols)
    }
    grp_diff <- grp[-1L] != grp[-n]
    new_grp <- c(TRUE, grp_diff)
    end_grp <- c(grp_diff, TRUE)
  } else {
    new_grp <- c(TRUE, rep.int(FALSE, n - 1L))
    end_grp <- c(rep.int(FALSE, n - 1L), TRUE)
  }
  run_change <- new_grp | c(FALSE, is_miss[-1L] != is_miss[-n])
  run_id <- cumsum(run_change)
  r_start <- which(run_change)
  r_end <- c(r_start[-1L] - 1L, n)
  r_len <- as.numeric(r_end - r_start + 1L)
  r_is_na <- is_miss[r_start]
  r_has_left <- !new_grp[r_start]
  r_has_right <- !end_grp[r_end]
  r_internal <- r_is_na & r_has_left & r_has_right

  # Calendar-year gap span for each run (equals row count on annual panels):
  # interior: (t_next - t_prev) - 1; leading: t_next - t_start;
  # trailing: t_end - t_prev; all-NA or observed: t_end - t_start + 1.
  times <- as.numeric(dt[[time_col]])
  t_start <- times[r_start]
  t_end <- times[r_end]
  t_prev <- times[pmax(1L, r_start - 1L)]
  t_next <- times[pmin(n, r_end + 1L)]
  r_span <- data.table::fifelse(
    r_internal,
    pmax(0, (t_next - t_prev) - 1),
    data.table::fifelse(
      r_is_na & !r_has_left & r_has_right,
      pmax(0, t_next - t_start),
      data.table::fifelse(
        r_is_na & r_has_left & !r_has_right,
        pmax(0, t_end - t_prev),
        pmax(0, t_end - t_start + 1)
      )
    )
  )
  bad_span <- !is.finite(r_span)
  if (any(bad_span)) {
    r_span[bad_span] <- r_len[bad_span]
  }

  data.table::set(dt, j = ".run_id", value = run_id)
  data.table::set(dt, j = ".run_span", value = r_span[run_id])
  data.table::set(dt, j = ".run_is_na", value = r_is_na[run_id])
  data.table::set(dt, j = ".run_internal", value = r_internal[run_id])
  dt
}

.fg_fill_forward_vec <- function(
  dt,
  val_col,
  g_col,
  met_col,
  m_name,
  eligible,
  by_cols,
  grp = NULL,
  max_jump = Inf
) {
  vals <- dt[[val_col]]
  growth <- dt[[g_col]]
  mets <- dt[[met_col]]

  na_vals <- is.na(vals)
  t_idx <- which(na_vals & eligible)
  n_t <- length(t_idx)
  if (n_t == 0L) {
    return(dt)
  }

  nn <- length(vals)
  valid_idx <- seq_len(nn)
  valid_idx[na_vals] <- NA_integer_
  locf_i <- data.table::nafill(valid_idx, "locf")[t_idx]
  if (length(by_cols) > 0L) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(dt, cols = by_cols)
    }
    locf_ok <- !is.na(locf_i) & grp[locf_i] == grp[t_idx]
  } else {
    locf_ok <- !is.na(locf_i)
  }
  anchor_t <- rep(NA_real_, n_t)
  anchor_t[locf_ok] <- vals[locf_i[locf_ok]]

  run_t <- dt$.run_id[t_idx]
  seg_change_t <- if (n_t == 1L) {
    TRUE
  } else {
    c(TRUE, (t_idx[-1L] != t_idx[-n_t] + 1L) | (run_t[-1L] != run_t[-n_t]))
  }
  seg_t <- cumsum(seg_change_t)

  g_factor_t <- 1 + growth[t_idx]
  filled_t <- .seg_cumprod(g_factor_t, seg_t) * anchor_t

  valid_t <- !is.na(anchor_t) &
    anchor_t > 0 &
    !is.na(filled_t) &
    is.finite(filled_t)
  if (is.finite(max_jump)) {
    valid_t <- valid_t & (.jump_ratio(1, g_factor_t) <= max_jump)
  }
  valid_t <- as.logical(.seg_cummin(as.numeric(valid_t), seg_t))

  if (any(valid_t)) {
    ok_idx <- t_idx[valid_t]
    vals[ok_idx] <- filled_t[valid_t]
    m_ok <- mets[ok_idx]
    upd <- !is.na(m_ok) & m_ok == "missing"
    if (any(upd)) {
      mets[ok_idx[upd]] <- m_name
    }
  }

  data.table::set(dt, j = val_col, value = vals)
  data.table::set(dt, j = met_col, value = mets)
  dt
}

.fg_fill_backward_vec <- function(
  dt,
  val_col,
  g_col,
  met_col,
  m_name,
  eligible,
  by_cols,
  grp = NULL,
  max_jump = Inf
) {
  vals <- dt[[val_col]]
  growth <- dt[[g_col]]
  mets <- dt[[met_col]]

  na_vals <- is.na(vals)
  t_idx <- which(na_vals & eligible)
  n_t <- length(t_idx)
  if (n_t == 0L) {
    return(dt)
  }

  nn <- length(vals)
  valid_idx <- seq_len(nn)
  valid_idx[na_vals] <- NA_integer_
  nocb_i <- data.table::nafill(valid_idx, "nocb")[t_idx]
  next_i <- t_idx + 1L
  has_next <- next_i <= nn
  if (length(by_cols) > 0L) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(dt, cols = by_cols)
    }
    grp_t <- grp[t_idx]
    nocb_ok <- !is.na(nocb_i) & grp[nocb_i] == grp_t
    if (any(has_next)) {
      has_next[has_next] <- grp[next_i[has_next]] == grp_t[has_next]
    }
  } else {
    nocb_ok <- !is.na(nocb_i)
  }
  anchor_t <- rep(NA_real_, n_t)
  anchor_t[nocb_ok] <- vals[nocb_i[nocb_ok]]
  g_shifted_t <- rep(NA_real_, n_t)
  if (any(has_next)) {
    g_shifted_t[has_next] <- growth[next_i[has_next]]
  }

  run_t <- dt$.run_id[t_idx]
  seg_change_t <- if (n_t == 1L) {
    TRUE
  } else {
    c(TRUE, (t_idx[-1L] != t_idx[-n_t] + 1L) | (run_t[-1L] != run_t[-n_t]))
  }
  seg_t <- cumsum(seg_change_t)

  g_factor_t <- 1 + g_shifted_t
  filled_t <- anchor_t / .seg_rev_cumprod(g_factor_t, seg_t)

  valid_t <- !is.na(filled_t) & is.finite(filled_t) & filled_t > 0
  if (is.finite(max_jump)) {
    valid_t <- valid_t & (.jump_ratio(1, g_factor_t) <= max_jump)
  }
  valid_t <- as.logical(.seg_rev_cummin(as.numeric(valid_t), seg_t))

  if (any(valid_t)) {
    ok_idx <- t_idx[valid_t]
    vals[ok_idx] <- filled_t[valid_t]
    m_ok <- mets[ok_idx]
    upd <- !is.na(m_ok) & m_ok == "missing"
    if (any(upd)) {
      mets[ok_idx[upd]] <- m_name
    }
  }

  data.table::set(dt, j = val_col, value = vals)
  data.table::set(dt, j = met_col, value = mets)
  dt
}

# Segmented cumprod: O(N) log-cumsum when all non-NA factors are finite and
# strictly positive (exact fallback to data.table by= otherwise).
.seg_cumprod <- function(x, seg_id) {
  n <- length(x)
  if (n == 0L) {
    return(numeric())
  }
  is_na <- is.na(x)
  valid_x <- x[!is_na]
  if (!any(valid_x <= 0 | !is.finite(valid_x))) {
    lx <- data.table::fifelse(is_na, 0, log(x))
    cs <- cumsum(lx)
    seg_start <- if (n == 1L) TRUE else c(TRUE, seg_id[-1L] != seg_id[-n])
    base <- data.table::fifelse(seg_start, cs - lx, NA_real_)
    base <- data.table::nafill(base, "locf")
    out <- exp(cs - base)
    out[is_na] <- NA_real_
    return(out)
  }
  dt <- data.table::data.table(x = x, seg = seg_id)
  dt[, cp := cumprod(data.table::fifelse(is.na(x), 1, x)), by = seg]
  dt[is.na(x), cp := NA_real_]
  dt$cp
}

# Reverse segmented cumprod.
.seg_rev_cumprod <- function(x, seg_id) {
  nn <- length(x)
  if (nn == 0L) {
    return(numeric())
  }
  rev_idx <- nn:1L
  .seg_cumprod(x[rev_idx], seg_id[rev_idx])[rev_idx]
}

# Segmented cummin using cumsum-with-resets (fully vectorized).
# For binary 0/1 input: 1 until first 0 in segment, then 0.
.seg_cummin <- function(x, seg_id) {
  n <- length(seg_id)
  if (n == 0L) {
    return(numeric())
  }
  seg_start <- if (n == 1L) TRUE else c(TRUE, seg_id[-1L] != seg_id[-n])
  bad <- 1 - x
  global_cs <- cumsum(bad)
  base <- data.table::fifelse(seg_start, global_cs - bad, NA_real_)
  base <- data.table::nafill(base, "locf")
  as.numeric((global_cs - base) == 0)
}

# Reverse segmented cummin.
.seg_rev_cummin <- function(x, seg_id) {
  nn <- length(x)
  if (nn == 0L) {
    return(numeric())
  }
  rev_idx <- seq.int(nn, 1L, by = -1L)
  .seg_cummin(x[rev_idx], seg_id[rev_idx])[rev_idx]
}

.gfp_fg_bridge_runs <- function(dt, e_idx, n, by_cols, grp) {
  ne <- length(e_idx)
  e_run <- dt$.run_id[e_idx]
  rs_pos <- if (ne == 1L) {
    1L
  } else {
    c(1L, which(e_run[-1L] != e_run[-ne]) + 1L)
  }
  re_pos <- c(rs_pos[-1L] - 1L, ne)
  rlen <- re_pos - rs_pos + 1L
  run_idx <- rep.int(seq_along(rs_pos), rlen)
  r_start_row <- e_idx[rs_pos]
  r_end_row <- e_idx[re_pos]

  has_left <- r_start_row > 1L
  has_right <- r_end_row < n
  if (length(by_cols) > 0L) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(dt, cols = by_cols)
    }
    if (any(has_left)) {
      sl <- r_start_row[has_left]
      has_left[has_left] <- grp[sl - 1L] == grp[sl]
    }
    if (any(has_right)) {
      sr <- r_end_row[has_right]
      has_right[has_right] <- grp[sr + 1L] == grp[sr]
    }
  }
  list(
    rs_pos = rs_pos,
    re_pos = re_pos,
    rlen = rlen,
    run_idx = run_idx,
    r_start_row = r_start_row,
    r_end_row = r_end_row,
    has_left = has_left,
    has_right = has_right,
    nr = length(rs_pos)
  )
}

.gfp_fg_coalesce_growth <- function(dt, level, specs, idx, need_src = TRUE) {
  val <- dt[[paste0("growth_", level, "_", specs[[level]])]][idx]
  src <- if (need_src) rep(specs[[level]], length(idx)) else NULL
  if (level > 1L) {
    dnames <- names(dt)
    for (l in seq_len(level - 1L)) {
      g_name <- paste0("growth_", l, "_", specs[[l]])
      if (g_name %in% dnames) {
        better <- dt[[g_name]][idx]
        mask <- !is.na(better)
        if (any(mask)) {
          val[mask] <- better[mask]
          if (need_src) {
            src[mask] <- specs[[l]]
          }
        }
      }
    }
  }
  list(val = val, src = src)
}

.gfp_fg_run_prod <- function(f, rs_pos, re_pos) {
  out <- f[rs_pos]
  active <- which(re_pos > rs_pos)
  if (length(active) == 0L) {
    return(out)
  }
  pos <- rs_pos[active] + 1L
  repeat {
    out[active] <- out[active] * f[pos]
    keep <- pos < re_pos[active]
    if (!any(keep)) {
      break
    }
    active <- active[keep]
    pos <- pos[keep] + 1L
  }
  out
}

.fg_fill_bridge_linear_vec <- function(
  dt,
  val_col,
  met_col,
  time_col,
  eligible,
  by_cols,
  grp = NULL
) {
  e_idx <- which(eligible)
  if (length(e_idx) == 0L) {
    return(dt)
  }

  vals <- dt[[val_col]]
  mets <- dt[[met_col]]
  times <- as.numeric(dt[[time_col]])
  n <- length(vals)
  runs <- .gfp_fg_bridge_runs(dt, e_idx, n, by_cols, grp)

  v0 <- rep(NA_real_, runs$nr)
  v1 <- rep(NA_real_, runs$nr)
  t0 <- rep(NA_real_, runs$nr)
  t1 <- rep(NA_real_, runs$nr)
  if (any(runs$has_left)) {
    l_rows <- runs$r_start_row[runs$has_left] - 1L
    v0[runs$has_left] <- vals[l_rows]
    t0[runs$has_left] <- times[l_rows]
  }
  if (any(runs$has_right)) {
    r_rows <- runs$r_end_row[runs$has_right] + 1L
    v1[runs$has_right] <- vals[r_rows]
    t1[runs$has_right] <- times[r_rows]
  }

  ok_run <- is.finite(v0) & v0 > 0 & is.finite(v1) & v1 > 0
  if (any(ok_run)) {
    ok_row <- ok_run[runs$run_idx]
    hit <- e_idx[ok_row]
    hr <- runs$run_idx[ok_row]
    interp <- v0[hr] +
      (v1[hr] - v0[hr]) * (times[hit] - t0[hr]) / (t1[hr] - t0[hr])
    good <- !is.na(interp)
    if (any(good)) {
      vals[hit[good]] <- interp[good]
      mets[hit[good]] <- "linear_interp"
    }
  }

  data.table::set(dt, j = val_col, value = vals)
  data.table::set(dt, j = met_col, value = mets)
  dt
}

.fg_fill_bridge_geo_vec <- function(
  dt,
  val_col,
  g_col,
  met_col,
  level,
  specs,
  base_method,
  eligible,
  by_cols,
  grp = NULL,
  max_jump = Inf
) {
  e_idx <- which(eligible)
  if (length(e_idx) == 0L) {
    return(dt)
  }

  vals <- dt[[val_col]]
  mets <- dt[[met_col]]
  n <- length(vals)
  runs <- .gfp_fg_bridge_runs(dt, e_idx, n, by_cols, grp)

  comb_e <- .gfp_fg_coalesce_growth(dt, level, specs, e_idx, need_src = TRUE)

  v_start <- rep(NA_real_, runs$nr)
  v_end <- rep(NA_real_, runs$nr)
  g_end <- rep(NA_real_, runs$nr)
  if (any(runs$has_left)) {
    v_start[runs$has_left] <- vals[runs$r_start_row[runs$has_left] - 1L]
  }
  if (any(runs$has_right)) {
    r_rows <- runs$r_end_row[runs$has_right] + 1L
    v_end[runs$has_right] <- vals[r_rows]
    g_end[runs$has_right] <- .gfp_fg_coalesce_growth(
      dt,
      level,
      specs,
      r_rows,
      need_src = FALSE
    )$val
  }

  prod_inner <- .gfp_fg_run_prod(1 + comb_e$val, runs$rs_pos, runs$re_pos)
  pred_end <- v_start * (prod_inner * (1 + g_end))
  ok_lam <- is.finite(pred_end) &
    pred_end > 0 &
    is.finite(v_end) &
    v_end > 0

  if (any(ok_lam)) {
    lambda <- rep(NA_real_, runs$nr)
    lambda[ok_lam] <- (v_end[ok_lam] / pred_end[ok_lam])^(1 /
      (runs$rlen[ok_lam] + 1L))
    ok_row <- ok_lam[runs$run_idx]
    hit <- e_idx[ok_row]
    hr <- runs$run_idx[ok_row]
    adj_factor <- (1 + comb_e$val[ok_row]) * lambda[hr]
    filled <- .seg_cumprod(adj_factor, dt$.run_id[hit]) * v_start[hr]
    valid <- !is.na(filled) & is.finite(filled) & filled > 0
    if (is.finite(max_jump)) {
      bad_inner <- .jump_ratio(1, adj_factor) > max_jump
      ok_runs <- which(ok_lam)
      close_factor <- (1 + g_end[ok_runs]) * lambda[ok_runs]
      bad_close <- .jump_ratio(1, close_factor) > max_jump
      bad_runs <- unique(c(hr[bad_inner], ok_runs[bad_close]))
      if (length(bad_runs) > 0L) {
        valid <- valid & !(hr %in% bad_runs)
      }
    }
    if (any(valid)) {
      vh <- hit[valid]
      vals[vh] <- filled[valid]
      src <- comb_e$src[ok_row][valid]
      src[is.na(src)] <- base_method
      mets[vh] <- paste0("growth_", src, "_bridge")
    }
  }

  data.table::set(dt, j = val_col, value = vals)
  data.table::set(dt, j = met_col, value = mets)
  dt
}

.fg_finalize_output <- function(dt, value_col, cols, mask, format) {
  # Restore non-scope values
  if (!all(mask)) {
    vals <- dt[[value_col]]
    srcs <- dt[[cols$source]]
    vals[!mask] <- cols$orig_val[!mask]
    srcs[!mask] <- cols$orig_source[!mask]
    data.table::set(dt, j = value_col, value = vals)
    data.table::set(dt, j = cols$source, value = srcs)
  }

  if (format == "clean") {
    # Remove all temp columns (growth_, n_obs_, raw_)
    ptn <- "^(growth_|n_obs_|.*_raw_).*"
    drop_cols <- grep(ptn, names(dt), value = TRUE)
  } else {
    # Detailed: keep debug cols but clean raw numeric
    drop_cols <- intersect(
      c(cols$raw_numeric, cols$raw_missing),
      names(dt)
    )
  }
  if (length(drop_cols) > 0L) {
    data.table::set(dt, j = drop_cols, value = NULL)
  }
  dt
}

.compute_ma_base_dt <- function(data, value_var, window, group_vars = NULL) {
  if (window <= 1) {
    return(as.numeric(data[[value_var]]))
  }

  cols <- unique(c(group_vars, value_var))
  dt <- if (data.table::is.data.table(data)) {
    data[, ..cols]
  } else {
    data.table::as.data.table(unclass(data)[cols])
  }
  if (length(group_vars) > 0L) {
    dt[,
      ma_base := .compute_ma_vec(as.numeric(get(value_var)), window),
      by = group_vars
    ]
  } else {
    dt[, ma_base := .compute_ma_vec(as.numeric(get(value_var)), window)]
  }
  dt$ma_base
}

# Vectorized backward-looking moving average using cumsum
.compute_ma_vec <- function(vals, w) {
  n <- length(vals)
  if (n < 2L) {
    return(rep(NA_real_, n))
  }

  not_na <- !is.na(vals)
  vals_0 <- data.table::fifelse(not_na, as.double(vals), 0)
  cs0 <- c(0, cumsum(vals_0))
  cc0 <- c(0L, cumsum(as.integer(not_na)))

  # At position i (2:n), mean of non-NA vals in [max(1, i - w) : (i - 1)].
  # Prepending 0 shifts cs0/cc0 by 1 so start_idx == 1L indexes 0 directly.
  i <- seq.int(2L, n)
  w_int <- as.integer(min(n, as.numeric(w)))
  start_idx <- pmax(1L, i - w_int)
  s <- cs0[i] - cs0[start_idx]
  cnt <- cc0[i] - cc0[start_idx]

  result <- rep(NA_real_, n)
  valid <- cnt > 0L
  result[i[valid]] <- s[valid] / cnt[valid]
  result
}

.safe_na_approx <- function(object, x, ...) {
  valid <- !is.na(object)
  if (length(unique(x[valid])) < 2) {
    return(NA_real_)
  }
  zoo::na.approx(object, x = x, ...)
}

.fg_present_cols <- function(cols, data_names) {
  intersect(cols, data_names)
}

.parse_proxy_spec <- function(spec, data, value_col, group_by, verbose) {
  # Advanced grouped syntax "variable:group1+group2" (optional "[weight]").
  if (grepl(":", spec)) {
    return(.parse_grouped_proxy_spec(spec, data))
  }

  weight_col <- NULL
  col_name <- spec
  if (grepl("\\[", spec)) {
    start_pos <- regexpr("\\[", spec)[1]
    if (start_pos > 0) {
      after_bracket <- substr(spec, start_pos + 1, nchar(spec))
      end_pos <- regexpr("\\]", after_bracket)[1]
      if (end_pos > 0) {
        weight_col <- trimws(substr(after_bracket, 1, end_pos - 1))
      }
    }
    col_name <- sub("\\[.*$", "", spec)
  }

  col_name <- trimws(col_name)
  data_names <- names(data)

  if (col_name %in% c("global", "all", "total")) {
    if (verbose) {
      cli::cli_inform("Using global aggregation (no grouping)")
    }
    return(list(
      source_var = value_col,
      group_vars = NULL,
      present_group_vars = character(),
      weight_col = weight_col,
      spec_name = paste0("global", if (!is.null(weight_col)) "_w" else "")
    ))
  }

  if (col_name %in% data_names) {
    col_data <- data[[col_name]]
    is_numeric <- is.numeric(col_data) ||
      all(!is.na(suppressWarnings(as.numeric(as.character(col_data)))))

    if (is_numeric) {
      if (verbose) {
        cli::cli_inform(
          "Auto-detected '{col_name}' as numeric -> using as source variable"
        )
      }
      return(list(
        source_var = col_name,
        group_vars = group_by,
        present_group_vars = .fg_present_cols(group_by, data_names),
        weight_col = weight_col,
        spec_name = paste0(
          col_name,
          if (!is.null(weight_col)) "_w" else ""
        )
      ))
    }
    if (verbose) {
      cli::cli_inform(
        "Auto-detected '{col_name}' as categorical -> using as grouping variable"
      )
    }
    return(list(
      source_var = value_col,
      group_vars = col_name,
      present_group_vars = .fg_present_cols(col_name, data_names),
      weight_col = weight_col,
      spec_name = paste0(
        value_col,
        "_",
        col_name,
        if (!is.null(weight_col)) "_w" else ""
      )
    ))
  }

  cli::cli_warn("Column {.val {col_name}} not found in data.")
  list(
    source_var = value_col,
    group_vars = col_name,
    present_group_vars = .fg_present_cols(col_name, data_names),
    weight_col = weight_col,
    spec_name = paste0(
      value_col,
      "_",
      col_name,
      if (!is.null(weight_col)) "_w" else ""
    )
  )
}

# Parse the advanced "variable:group1+group2[weight]" proxy syntax, where the
# growth reference is `variable` aggregated over the `+`-separated grouping
# columns (optionally weighted by `weight`).
.parse_grouped_proxy_spec <- function(spec, data) {
  parts <- strsplit(spec, ":")[[1]]
  source_var <- trimws(parts[1])
  rhs <- if (length(parts) > 1) parts[2] else ""
  if (is.na(rhs)) {
    rhs <- ""
  }

  weight_col <- NULL
  if (nchar(rhs) > 0 && grepl("\\[", rhs)) {
    start_pos <- regexpr("\\[", rhs)[1]
    if (start_pos > 0) {
      after_bracket <- substr(rhs, start_pos + 1, nchar(rhs))
      end_pos <- regexpr("\\]", after_bracket)[1]
      if (end_pos > 0) {
        weight_col <- trimws(substr(after_bracket, 1, end_pos - 1))
      }
    }
    rhs <- sub("\\[.*$", "", rhs)
  }

  group_vars <- if (rhs == "") NULL else trimws(strsplit(rhs, "\\+")[[1]])

  if (is.null(group_vars) || length(group_vars) == 0) {
    spec_name <- paste0(source_var, "_global")
  } else {
    spec_name <- paste0(source_var, "_", paste(group_vars, collapse = "_"))
  }
  if (!is.null(weight_col)) {
    spec_name <- paste0(spec_name, "_w")
  }

  list(
    source_var = source_var,
    group_vars = group_vars,
    present_group_vars = .fg_present_cols(group_vars, names(data)),
    weight_col = weight_col,
    spec_name = spec_name
  )
}
