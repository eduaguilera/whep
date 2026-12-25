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
  ))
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

  linear <- stats::approx(anchors$x, anchors$y, xout = xout, rule = rule)$y
  method <- rep(NA_character_, length(linear))
  method[!is.na(linear)] <- "linear"

  if (!log_space) {
    return(list(y = linear, method = method))
  }
  .interp_vec_apply_log(anchors, xout, linear, method)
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
  breaks = NULL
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

  .warn_duplicate_times(dt_work, by_cols, time_col_name)

  # No groups: single series, sorted by time first (see the helper).
  if (length(by_cols) == 0L) {
    return(.fill_linear_ungrouped(dt_work, cols, opts, value_smooth_window))
  }

  # Grouped path: fully vectorized using nafill + boundary correction.
  # Avoids any per-group R expression evaluation (2M+ groups).
  # ~3x faster than data.table by= with R body.
  if (!is.null(value_smooth_window)) {
    # Smoothing requires per-group evaluation; fall back to by= path.
    return(.fill_linear_by_group(
      dt_work,
      cols,
      opts,
      value_smooth_window,
      orig_names
    ))
  }

  .fill_linear_grouped_fast(dt_work, cols, opts, orig_names)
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

.fill_linear_grouped_fast <- function(dt, cols, opts, orig_names) {
  sort_cols <- c(cols$by, cols$time)
  .ensure_sorted_by(dt, sort_cols)

  val <- dt[[cols$value]]
  tm <- as.numeric(dt[[cols$time]])
  nn <- length(val)
  is_na <- is.na(val)

  # Group and regime boundaries via rleid on the by columns (+ breaks)
  grp <- .compute_break_seg(
    dt,
    tm,
    data.table::rleidv(dt, cols = cols$by),
    opts$breaks
  )

  # Global nafill — crosses group/break boundaries (fixed below)
  locf_raw <- data.table::nafill(val, "locf")
  nocb_raw <- data.table::nafill(val, "nocb")

  # Track which non-NA each fill came from via index-nafill
  valid_idx <- data.table::fifelse(!is_na, seq_len(nn), NA_integer_)
  locf_idx <- data.table::nafill(valid_idx, "locf")
  nocb_idx <- data.table::nafill(valid_idx, "nocb")

  # Discard fills that crossed a group or break boundary
  locf_ok <- !is.na(locf_idx) & grp[locf_idx] == grp
  nocb_ok <- !is.na(nocb_idx) & grp[nocb_idx] == grp

  locf <- data.table::fifelse(locf_ok, locf_raw, NA_real_)
  nocb <- data.table::fifelse(nocb_ok, nocb_raw, NA_real_)

  tl <- NULL
  tn <- NULL
  if (opts$interpolate || is.finite(opts$max_gap)) {
    time_valid <- data.table::fifelse(!is_na, tm, NA_real_)
    tl <- data.table::fifelse(
      locf_ok,
      data.table::nafill(time_valid, "locf"),
      NA_real_
    )
    tn <- data.table::fifelse(
      nocb_ok,
      data.table::nafill(time_valid, "nocb"),
      NA_real_
    )
  }

  filled <- val
  source <- data.table::fifelse(is_na, "Gap not filled", "Original")

  if (opts$interpolate) {
    res_interp <- .fill_linear_fast_interp(
      tm,
      tl,
      tn,
      locf,
      nocb,
      is_na,
      locf_ok,
      nocb_ok,
      opts
    )
    filled[res_interp$mask] <- res_interp$value[res_interp$mask]
    source[res_interp$mask] <- res_interp$source[res_interp$mask]
  }

  if (opts$fill_backward) {
    mask <- is_na & !locf_ok & nocb_ok
    if (is.finite(opts$max_gap)) {
      mask <- mask &
        opts$max_gap > 0 &
        !is.na(tn) &
        !is.na(tm) &
        (tn - tm) <= opts$max_gap
    }
    filled[mask] <- nocb[mask]
    source[mask] <- "First value carried backwards"
  }

  if (opts$fill_forward) {
    mask <- is_na & locf_ok & !nocb_ok
    if (is.finite(opts$max_gap)) {
      mask <- mask &
        opts$max_gap > 0 &
        !is.na(tl) &
        !is.na(tm) &
        (tm - tl) <= opts$max_gap
    }
    filled[mask] <- locf[mask]
    source[mask] <- "Last value carried forward"
  }

  data.table::set(dt, j = cols$value, value = filled)
  data.table::set(dt, j = cols$source, value = source)
  data.table::setcolorder(dt, orig_names)
  dt
}

.fill_linear_fast_interp <- function(
  tm,
  tl,
  tn,
  locf,
  nocb,
  is_na,
  locf_ok,
  nocb_ok,
  opts
) {
  denom <- tn - tl
  frac <- data.table::fifelse(
    !is.na(denom) & denom != 0,
    (tm - tl) / denom,
    NA_real_
  )
  interp <- locf + (nocb - locf) * frac
  use_log <- NULL
  if (opts$log_space) {
    interp_log <- .loglinear_interp(tm, tl, tn, locf, nocb)
    use_log <- !is.na(interp_log)
    interp <- data.table::fifelse(use_log, interp_log, interp)
  }
  mask <- is_na & !is.na(interp) & locf_ok & nocb_ok
  if (is.finite(opts$max_gap)) {
    mask <- mask &
      opts$max_gap > 0 &
      !is.na(denom) &
      (denom - 1) <= opts$max_gap
  }
  if (is.finite(opts$max_jump)) {
    mask <- mask & .jump_ratio(locf, nocb) <= opts$max_jump
  }
  src <- if (opts$log_space) {
    data.table::fifelse(
      use_log,
      "Log-linear interpolation",
      "Linear interpolation"
    )
  } else {
    rep("Linear interpolation", length(tm))
  }
  list(mask = mask, value = interp, source = src)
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
  orig_names
) {
  dt <- data
  by_cols <- cols$by
  .ensure_sorted_by(dt, c(by_cols, cols$time))
  .integer_to_double(dt, cols$value)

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

# Ungrouped `fill_linear()`: one single series. Carrying forward, carrying
# backward and the centered moving average are all positional, so the rows are
# put in time order first -- otherwise unsorted input (2020 first, say) carries
# a late value into earlier years and averages non-adjacent times, and the
# answer depends on the order the caller handed the rows over in (#171). Sorting
# is what the grouped path already did through `setkeyv()`, so both paths now
# return their rows in key order. `method = "radix"` matches its C-locale
# ordering, so a character time column sorts the same way on either path.
.fill_linear_ungrouped <- function(dt, cols, opts, value_smooth_window) {
  ord <- order(dt[[cols$time]], method = "radix")
  if (!identical(ord, seq_along(ord))) {
    dt <- dt[ord]
  }
  if (!is.null(opts$breaks)) {
    seg <- .compute_break_seg(
      dt,
      as.numeric(dt[[cols$time]]),
      rep.int(1L, nrow(dt)),
      opts$breaks
    )
    if (length(seg) > 0L && seg[length(seg)] > 1L) {
      .integer_to_double(dt, cols$value)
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
  res <- .fill_linear_vec(
    orig_vals,
    .smooth_centered(orig_vals, value_smooth_window),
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

# A grouped `:=` writes into the existing column and keeps its type, so values
# filled into an integer column would lose their decimals.
.integer_to_double <- function(dt, col) {
  if (is.integer(dt[[col]])) {
    data.table::set(dt, j = col, value = as.double(dt[[col]]))
  }
  invisible(dt)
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
  tibble::new_tibble(as.list(dt), nrow = nrow(dt))
}

# Check if a data.frame is already sorted by the given columns.
# Vectorized O(n × k) lexicographic check — no sorting required.
.is_sorted_by <- function(data, cols) {
  n <- nrow(data)
  if (n <= 1L) {
    return(TRUE)
  }
  ties <- rep(TRUE, n - 1L)
  for (col in cols) {
    if (!any(ties)) {
      return(TRUE)
    }
    x <- data[[col]]
    # A missing value has no position in an order, so both comparisons below
    # answer NA for it and the `na.rm` sweep would read that as "in order":
    # `c(2, NA, 1)` came back sorted. Refuse to certify instead, and let the
    # caller sort.
    if (anyNA(x)) {
      return(FALSE)
    }
    # `<` is not defined for a factor: it warns and answers NA everywhere,
    # which the sweep below read as "in order", so interleaved factor groups
    # were never sorted and every gap in them stayed unfilled (#1621).
    # `setkeyv()` orders a factor by its integer codes, so compare those.
    if (is.factor(x)) {
      x <- as.integer(x)
    }
    prev <- x[-n]
    curr <- x[-1L]
    descending <- ties & (curr < prev)
    # Any other type without an order answers NA too: do not certify it.
    if (anyNA(descending) || any(descending)) {
      return(FALSE)
    }
    ties <- ties & (curr == prev)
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
  x <- x[keep]
  y <- y[keep]
  ord <- order(x)
  x <- x[ord]
  y <- y[ord]
  if (anyDuplicated(x) == 0L) {
    return(list(x = x, y = y))
  }
  tie_id <- cumsum(c(TRUE, diff(x) != 0))
  list(
    x = x[!duplicated(tie_id)],
    y = as.numeric(rowsum(y, tie_id, reorder = FALSE)) / tabulate(tie_id)
  )
}

# Replace the linear values of interp_vec() by their log-space counterparts
# wherever the bracketing anchors allow it. The log-space math is
# `.loglinear_interp()`, the same helper `fill_linear(log_space = TRUE)` uses,
# so the two entry points cannot drift apart. Output positions outside the
# anchor range keep whatever `rule` gave them.
#
# Positions that coincide with an anchor keep their linear value too, which
# `stats::approx()` returns bit-exactly. Nothing needs interpolating there, and
# rebuilding the value as `exp(log(v0))` would perturb it in the last bits
# (`exp(log(3)) != 3`). `fill_linear(log_space = TRUE)` never hits this because
# `.interp_series()` only writes into positions whose value is missing.
.interp_vec_apply_log <- function(anchors, xout, linear, method) {
  n_anchors <- length(anchors$x)
  lower <- findInterval(xout, anchors$x)
  inside <- !is.na(lower) &
    lower >= 1L &
    lower < n_anchors &
    !xout %in% anchors$x
  safe_lower <- pmin(pmax(lower, 1L), n_anchors - 1L)
  safe_lower[is.na(safe_lower)] <- 1L
  log_value <- .loglinear_interp(
    xout,
    anchors$x[safe_lower],
    anchors$x[safe_lower + 1L],
    anchors$y[safe_lower],
    anchors$y[safe_lower + 1L]
  )
  use_log <- inside & !is.na(log_value)
  linear[use_log] <- log_value[use_log]
  method[use_log] <- "loglinear"
  list(y = linear, method = method)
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

  dt <- data.table::as.data.table(data)
  sort_cols <- c(.by, time_col_name)
  data.table::setorderv(dt, sort_cols)

  by_cols <- .by

  # Compute within groups (or globally if no groups)
  val <- as.double(dt[[value_col_name]])
  chg <- as.double(dt[[change_col_name]])

  if (length(by_cols) > 0) {
    # Grouped computation
    data.table::set(dt, j = value_col_name, value = val)
    dt[,
      c(
        value_col_name,
        source_col_name
      ) := {
        v <- as.double(get(value_col_name))
        ch <- as.double(get(change_col_name))
        groups <- cumsum(!is.na(v))
        prefilled <- data.table::fifelse(is.na(v), ch, v)
        src <- data.table::fifelse(is.na(v), "Filled with sum", "Original")
        filled <- stats::ave(prefilled, groups, FUN = cumsum)
        if (!start_with_zero) {
          filled <- data.table::fifelse(groups == 0L, NA_real_, filled)
        }
        src <- data.table::fifelse(is.na(filled), NA_character_, src)
        list(filled, src)
      },
      by = by_cols
    ]
  } else {
    # No grouping
    groups <- cumsum(!is.na(val))
    prefilled <- data.table::fifelse(is.na(val), chg, val)
    src <- data.table::fifelse(is.na(val), "Filled with sum", "Original")
    filled <- stats::ave(prefilled, groups, FUN = cumsum)
    if (!start_with_zero) {
      filled <- data.table::fifelse(groups == 0L, NA_real_, filled)
    }
    src <- data.table::fifelse(is.na(filled), NA_character_, src)
    data.table::set(dt, j = value_col_name, value = filled)
    data.table::set(dt, j = source_col_name, value = src)
  }

  tibble::as_tibble(dt)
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
      work_in <- data.table::as.data.table(unclass(data)[needed])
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
        .copy = FALSE
      )
      src_col <- paste0("source_", value_col_name)
      out <- .dt_to_tibble(data)
      out[[value_col_name]] <- filled[[value_col_name]]
      out[[src_col]] <- filled[[src_col]]
      return(out)
    }
  }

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
  ))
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
  .copy = TRUE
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

  # 2. Calculate Growth Rates
  data_work <- .fg_compute_all_growth_rates(
    setup$data_work,
    proxy_col,
    value_col_name,
    .by,
    setup$inputs$proxy_smooth_window,
    time_col_name,
    verbose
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
    verbose
  )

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
      (!rlang::is_scalar_integerish(value_smooth_window) ||
        value_smooth_window < 1)
  ) {
    cli::cli_abort("`value_smooth_window` must be a positive integer or NULL")
  }
  if (
    !rlang::is_scalar_integerish(proxy_smooth_window) ||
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
  data.table::set(dt, j = raw_numeric_col, value = orig_val_num)
  if (!is.null(value_smooth_window)) {
    if (length(.by) > 0L) {
      dt[,
        .smooth_var := zoo::rollmean(
          get(raw_numeric_col),
          k = value_smooth_window,
          fill = NA,
          align = "center"
        ),
        by = .by
      ]
    } else {
      dt[,
        .smooth_var := zoo::rollmean(
          get(raw_numeric_col),
          k = value_smooth_window,
          fill = NA,
          align = "center"
        )
      ]
    }
    data.table::set(dt, j = raw_numeric_col, value = dt$.smooth_var)
    data.table::set(dt, j = ".smooth_var", value = NULL)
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
  verbose
) {
  for (i in seq_along(proxy_col)) {
    spec <- .parse_proxy_spec(
      proxy_col[i],
      data_work,
      value_col,
      .by,
      verbose
    )
    # Calculate for this specific proxy
    data_work <- .fg_calc_single_spec(
      data_work,
      spec,
      i,
      smooth_window,
      .by,
      time_col,
      verbose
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
  verbose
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
    if (.is_sorted_by(dt, sort_cols)) {
      nn <- nrow(dt)
      grp <- data.table::rleidv(dt, cols = series_vars)
      yr_v <- as.numeric(dt[[time_col]])
      same_g <- grp[-1L] == grp[-nn]
      has_dup <- any(same_g & yr_v[-1L] == yr_v[-nn], na.rm = TRUE)
      if (!has_dup) {
        src_v <- .compute_ma_base_dt(
          dt,
          spec$source_var,
          smooth_window,
          series_vars
        )
        new_grp <- c(TRUE, !same_g)
        lag_src <- c(NA_real_, src_v[-nn])
        lag_yr <- c(NA_real_, yr_v[-nn])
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

  # 1. Prepare data with relevant columns
  prep <- .fg_growth_prep(dt, spec, .by, time_col)
  if (nrow(prep) == 0L) {
    return(.fg_add_empty_cols(dt, growth_col, obs_col))
  }

  # 2. Compute Individual Row Growth (with Smoothing)
  prep <- .fg_growth_calc_individual(prep, spec, smooth_window, .by, time_col)

  # 3. Aggregate to Groups
  summary_dt <- .fg_growth_aggregate(
    prep,
    spec,
    growth_col,
    obs_col,
    time_col
  )

  # 4. Join back (stay in data.table)
  join_keys <- c(time_col, spec$present_group_vars)
  if (length(spec$present_group_vars) == 0L) {
    join_keys <- time_col
  }

  merge(
    dt,
    summary_dt,
    by = join_keys,
    all.x = TRUE,
    sort = FALSE
  )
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

.fg_growth_calc_individual <- function(data, spec, window, .by, time_col) {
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
  if (nn == 0L) {
    data.table::set(dt, j = "ind_growth", value = numeric())
    return(dt)
  }

  src_v <- .compute_ma_base_dt(dt, spec$source_var, window, by_vars)
  yr_v <- as.numeric(dt[[time_col]])
  lag_src <- c(NA_real_, src_v[-nn])
  lag_yr <- c(NA_real_, yr_v[-nn])
  if (length(by_vars) > 0L) {
    grp <- data.table::rleidv(dt, cols = by_vars)
    new_grp <- c(TRUE, grp[-1L] != grp[-nn])
    lag_src[new_grp] <- NA_real_
    lag_yr[new_grp] <- NA_real_
  } else {
    new_grp <- NULL
  }
  if (!is.null(spec$weight_col)) {
    w_v <- as.numeric(dt[[spec$weight_col]])
    lag_w <- c(NA_real_, w_v[-nn])
    if (!is.null(new_grp)) {
      lag_w[new_grp] <- NA_real_
    }
    data.table::set(dt, j = "lag_weight", value = lag_w)
  }
  ind_g <- data.table::fifelse(
    yr_v == lag_yr + 1 & !is.na(src_v) & !is.na(lag_src) & lag_src > 0,
    (src_v - lag_src) / lag_src,
    NA_real_
  )
  keep <- !is.na(ind_g)
  out <- dt[keep]
  data.table::set(out, j = "ind_growth", value = ind_g[keep])
  out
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

  result <- if (has_w) {
    dt[, .fg_weighted_growth(ind_growth, lag_weight), by = by_vars]
  } else {
    dt[, .(g_val = mean(ind_growth), o_val = .N), by = by_vars]
  }
  data.table::setnames(result, c("g_val", "o_val"), c(growth_col, obs_col))
  result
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
  verbose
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
  needs_reorder <- !.is_sorted_by(dt, sort_cols)
  if (needs_reorder) {
    data.table::set(dt, j = ".orig_order", value = seq_len(nrow(dt)))
    data.table::setorderv(dt, sort_cols)
  }

  grp <- if (length(by_cols) > 0L && nrow(dt) > 0L) {
    data.table::rleidv(dt, cols = by_cols)
  } else {
    NULL
  }

  # Compute run structure and calendar-year span from raw_missing (static)
  dt <- .fg_add_run_info(dt, cols$raw_missing, time_col, by_cols, grp = grp)

  # Gap eligibility (calendar-year span within max_gap)
  gap_ok <- .fg_gap_eligible(dt, value_col, max_gap, max_jump)
  small_internal <- dt$.run_internal &
    max_gap_lin > 0 &
    dt$.run_span <= max_gap_lin
  large_internal <- dt$.run_internal & !small_internal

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

    # Direction fill: skip internal runs exceeding max_gap_lin
    dir_ok <- gap_ok & dt$.run_is_na & !large_internal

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

    # Bridge linear: internal, small gaps (calendar years <= max_gap_lin)
    lin_ok <- gap_ok & dt$.run_is_na & small_internal
    dt <- .fg_fill_bridge_linear_vec(
      dt,
      value_col,
      cols$source,
      time_col,
      lin_ok,
      by_cols,
      grp = grp
    )

    # Bridge geometric: internal, larger gaps (calendar years > max_gap_lin)
    geo_ok <- gap_ok & dt$.run_is_na & large_internal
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

  target <- is.na(vals) & eligible
  if (!any(target)) {
    return(dt)
  }

  is_missing <- !is.na(mets) & mets == "missing"

  # Forward anchor: last non-NA value within group (vectorized LOCF)
  locf_raw <- data.table::nafill(vals, "locf")
  if (length(by_cols) > 0L) {
    nn <- length(vals)
    if (is.null(grp)) {
      grp <- data.table::rleidv(dt, cols = by_cols)
    }
    valid_idx <- data.table::fifelse(
      !is.na(vals),
      seq_len(nn),
      NA_integer_
    )
    locf_idx <- data.table::nafill(valid_idx, "locf")
    locf_ok <- !is.na(locf_idx) & grp[locf_idx] == grp
    anchor <- data.table::fifelse(locf_ok, locf_raw, NA_real_)
  } else {
    anchor <- locf_raw
  }

  # Segments: consecutive target positions, respecting run boundaries
  n_v <- length(target)
  seg_change <- if (n_v <= 1L) {
    rep.int(TRUE, n_v)
  } else {
    c(
      TRUE,
      target[-1L] != target[-n_v] | dt$.run_id[-1L] != dt$.run_id[-n_v]
    )
  }
  seg_id <- cumsum(seg_change)

  # Growth factor and cumulative product only over target rows
  g_factor <- data.table::fifelse(is.na(growth), NA_real_, 1 + growth)
  filled <- rep(NA_real_, length(vals))
  t_idx <- which(target)
  filled[t_idx] <- .seg_cumprod(g_factor[t_idx], seg_id[t_idx]) * anchor[t_idx]

  # Validity: anchor > 0, result finite, optional single-step max_jump
  valid <- target &
    !is.na(anchor) &
    anchor > 0 &
    !is.na(filled) &
    is.finite(filled)
  if (is.finite(max_jump)) {
    valid <- valid & .jump_ratio(1, g_factor) <= max_jump
  }
  valid <- as.logical(.seg_cummin(as.numeric(valid), seg_id)) & target

  vals[valid] <- filled[valid]
  mets[valid & is_missing] <- m_name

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

  target <- is.na(vals) & eligible
  if (!any(target)) {
    return(dt)
  }

  is_missing <- !is.na(mets) & mets == "missing"

  # Backward anchor: next non-NA value within group (vectorized NOCB)
  nocb_raw <- data.table::nafill(vals, "nocb")
  nn <- length(vals)
  if (length(by_cols) > 0L) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(dt, cols = by_cols)
    }
    valid_idx <- data.table::fifelse(
      !is.na(vals),
      seq_len(nn),
      NA_integer_
    )
    nocb_idx <- data.table::nafill(valid_idx, "nocb")
    nocb_ok <- !is.na(nocb_idx) & grp[nocb_idx] == grp
    anchor <- data.table::fifelse(nocb_ok, nocb_raw, NA_real_)
    # Shift growth forward within groups
    g_shifted <- c(growth[-1L], NA_real_)
    # Last element of each group has no successor
    last_of_grp <- c(diff(grp) != 0L, TRUE)
    g_shifted[last_of_grp] <- NA_real_
  } else {
    anchor <- nocb_raw
    g_shifted <- c(growth[-1L], NA_real_)
  }

  # Segments: consecutive target positions, respecting run boundaries
  n_v <- length(target)
  seg_change <- if (n_v <= 1L) {
    rep.int(TRUE, n_v)
  } else {
    c(
      TRUE,
      target[-1L] != target[-n_v] | dt$.run_id[-1L] != dt$.run_id[-n_v]
    )
  }
  seg_id <- cumsum(seg_change)

  # Reverse cumprod only over target rows
  g_factor <- data.table::fifelse(is.na(g_shifted), NA_real_, 1 + g_shifted)
  filled <- rep(NA_real_, length(vals))
  t_idx <- which(target)
  filled[t_idx] <- anchor[t_idx] /
    .seg_rev_cumprod(g_factor[t_idx], seg_id[t_idx])

  # Validity: result must be finite and > 0, optional single-step max_jump
  valid <- target & !is.na(filled) & is.finite(filled) & filled > 0
  if (is.finite(max_jump)) {
    valid <- valid & .jump_ratio(1, g_factor) <= max_jump
  }
  valid <- as.logical(.seg_rev_cummin(as.numeric(valid), seg_id)) &
    target

  vals[valid] <- filled[valid]
  mets[valid & is_missing] <- m_name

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
  rev_idx <- nn:1L
  .seg_cummin(x[rev_idx], seg_id[rev_idx])[rev_idx]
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
  vals <- dt[[val_col]]
  mets <- dt[[met_col]]
  if (!any(eligible)) {
    return(dt)
  }

  n <- length(vals)
  times <- as.numeric(dt[[time_col]])
  v_bef <- c(NA_real_, vals[-n])
  v_aft <- c(vals[-1L], NA_real_)
  t_bef <- c(NA_real_, times[-n])
  t_aft <- c(times[-1L], NA_real_)
  if (length(by_cols) > 0L) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(dt, cols = by_cols)
    }
    grp_diff <- grp[-1L] != grp[-n]
    new_grp <- c(TRUE, grp_diff)
    end_grp <- c(grp_diff, TRUE)
    v_bef[new_grp] <- NA_real_
    t_bef[new_grp] <- NA_real_
    v_aft[end_grp] <- NA_real_
    t_aft[end_grp] <- NA_real_
  }

  e_idx <- which(eligible)
  dt_elig <- data.table::setDT(list(
    .run_id = dt$.run_id[e_idx],
    .v_bef = v_bef[e_idx],
    .v_aft = v_aft[e_idx],
    .t_bef = t_bef[e_idx],
    .t_aft = t_aft[e_idx]
  ))
  run_anchors <- dt_elig[,
    .(
      .v0 = data.table::first(.v_bef),
      .v1 = data.table::last(.v_aft),
      .t0 = data.table::first(.t_bef),
      .t1 = data.table::last(.t_aft)
    ),
    by = .run_id
  ]
  run_anchors <- run_anchors[
    is.finite(.v0) & .v0 > 0 & is.finite(.v1) & .v1 > 0
  ]

  if (nrow(run_anchors) > 0L) {
    m <- match(dt$.run_id[e_idx], run_anchors$.run_id)
    ok <- !is.na(m)
    if (any(ok)) {
      hit <- e_idx[ok]
      mh <- m[ok]
      v0 <- run_anchors$.v0[mh]
      v1 <- run_anchors$.v1[mh]
      t0 <- run_anchors$.t0[mh]
      t1 <- run_anchors$.t1[mh]
      interp <- v0 + (v1 - v0) * (times[hit] - t0) / (t1 - t0)
      good <- !is.na(interp)
      if (any(good)) {
        vals[hit[good]] <- interp[good]
        mets[hit[good]] <- "linear_interp"
      }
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
  vals <- dt[[val_col]]
  mets <- dt[[met_col]]
  if (!any(eligible)) {
    return(dt)
  }

  # Combine growth rates from hierarchy (best proxy first via coalesce)
  combined <- dt[[paste0("growth_", level, "_", specs[[level]])]]
  combined_src <- rep(specs[[level]], nrow(dt))
  if (level > 1L) {
    for (l in seq_len(level - 1L)) {
      g_name <- paste0("growth_", l, "_", specs[[l]])
      if (g_name %in% names(dt)) {
        better <- dt[[g_name]]
        mask <- !is.na(better)
        combined[mask] <- better[mask]
        combined_src[mask] <- specs[[l]]
      }
    }
  }

  n <- length(vals)
  v_bef <- c(NA_real_, vals[-n])
  v_aft <- c(vals[-1L], NA_real_)
  g_lead <- c(combined[-1L], NA_real_)
  if (length(by_cols) > 0L) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(dt, cols = by_cols)
    }
    grp_diff <- grp[-1L] != grp[-n]
    new_grp <- c(TRUE, grp_diff)
    end_grp <- c(grp_diff, TRUE)
    v_bef[new_grp] <- NA_real_
    v_aft[end_grp] <- NA_real_
    g_lead[end_grp] <- NA_real_
  }

  e_idx <- which(eligible)
  dt_elig <- data.table::setDT(list(
    .run_id = dt$.run_id[e_idx],
    .v_bef = v_bef[e_idx],
    .v_aft = v_aft[e_idx],
    .comb_g_tmp = combined[e_idx],
    .g_lead_tmp = g_lead[e_idx]
  ))
  run_meta <- dt_elig[,
    .(
      .v_start = .v_bef[1L],
      .v_end = .v_aft[.N],
      .prod_inner = prod(1 + .comb_g_tmp, na.rm = FALSE),
      .g_end = .g_lead_tmp[.N],
      .rlen = .N
    ),
    by = .run_id
  ]
  run_meta[, `:=`(
    .prod_total = .prod_inner * (1 + .g_end),
    .n_rates = .rlen + 1L
  )]
  run_meta[, .pred_end := .v_start * .prod_total]
  run_meta[,
    .lambda := data.table::fifelse(
      is.finite(.pred_end) & .pred_end > 0 & is.finite(.v_end) & .v_end > 0,
      (.v_end / .pred_end)^(1 / .n_rates),
      NA_real_
    )
  ]
  run_meta <- run_meta[!is.na(.lambda)]

  if (nrow(run_meta) > 0L) {
    m <- match(dt$.run_id[e_idx], run_meta$.run_id)
    ok <- !is.na(m)
    if (any(ok)) {
      hit <- e_idx[ok]
      mh <- m[ok]
      adj_factor <- (1 + combined[hit]) * run_meta$.lambda[mh]
      filled <- .seg_cumprod(adj_factor, dt$.run_id[hit]) *
        run_meta$.v_start[mh]
      valid <- !is.na(filled) & is.finite(filled) & filled > 0
      if (is.finite(max_jump)) {
        valid <- .fg_geo_step_jump_ok(
          valid,
          dt$.run_id[hit],
          adj_factor,
          run_meta,
          max_jump
        )
      }
      if (any(valid)) {
        vh <- hit[valid]
        vals[vh] <- filled[valid]
        src <- combined_src[vh]
        src[is.na(src)] <- base_method
        mets[vh] <- paste0("growth_", src, "_bridge")
      }
    }
  }

  data.table::set(dt, j = val_col, value = vals)
  data.table::set(dt, j = met_col, value = mets)
  dt
}

.fg_geo_step_jump_ok <- function(
  valid,
  hit_runs,
  adj_factor,
  run_meta,
  max_jump
) {
  bad_inner <- .jump_ratio(1, adj_factor) > max_jump
  close_factor <- (1 + run_meta$.g_end) * run_meta$.lambda
  bad_close <- .jump_ratio(1, close_factor) > max_jump
  bad_runs <- unique(c(hit_runs[bad_inner], run_meta$.run_id[bad_close]))
  if (length(bad_runs) == 0L) {
    return(valid)
  }
  valid & !(hit_runs %in% bad_runs)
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
  vals_0 <- ifelse(not_na, vals, 0)
  cs <- cumsum(vals_0)
  cc <- cumsum(as.numeric(not_na))

  # At position i (2:n), mean of non-NA vals in [max(1, i-w) : (i-1)]
  i <- 2:n
  end_idx <- i - 1L
  start_idx <- pmax(1L, i - w)
  s <- cs[end_idx] - ifelse(start_idx > 1L, cs[start_idx - 1L], 0)
  cnt <- cc[end_idx] - ifelse(start_idx > 1L, cc[start_idx - 1L], 0)

  result <- rep(NA_real_, n)
  valid <- cnt > 0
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
