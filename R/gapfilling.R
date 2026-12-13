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
  .copy = TRUE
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
    .copy = .copy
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
  .copy = TRUE
) {
  value_col_name <- rlang::as_name(rlang::enquo(value_col))
  time_col_name <- rlang::as_name(rlang::enquo(time_col))
  source_col_name <- paste0("source_", value_col_name)
  by_cols <- .by %||% character(0)

  if (!rlang::is_bool(log_space)) {
    cli::cli_abort("`log_space` must be a single `TRUE` or `FALSE`.")
  }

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
    fill_backward = fill_backward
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

  # Fast duplicate check
  dup_cols <- c(by_cols, time_col_name)
  if (anyDuplicated(dt_work[, ..dup_cols]) > 0L) {
    dups <- dt_work[, .(n = .N), by = dup_cols][n > 1]
    if (nrow(dups) > 0) {
      caller <- tryCatch(
        deparse(sys.call(sys.parent(1L))),
        error = function(e) "unknown"
      )
      cli::cli_warn(
        "Duplicate {time_col_name} values found within groups. \\
        {nrow(dups)} group/time combination(s) have more than one row. \\
        [called from: {caller}]"
      )
    }
  }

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

  dt <- dt_work
  sort_cols <- c(by_cols, time_col_name)
  .ensure_sorted_by(dt, sort_cols)

  val <- dt[[value_col_name]]
  tm <- as.numeric(dt[[time_col_name]])
  nn <- length(val)
  is_na <- is.na(val)

  # Group boundaries via rleid on the by columns
  grp <- data.table::rleidv(dt, cols = by_cols)

  # Global nafill — crosses group boundaries (fixed below)
  locf_raw <- data.table::nafill(val, "locf")
  nocb_raw <- data.table::nafill(val, "nocb")

  # Track which non-NA each fill came from via index-nafill
  valid_idx <- data.table::fifelse(!is_na, seq_len(nn), NA_integer_)
  locf_idx <- data.table::nafill(valid_idx, "locf")
  nocb_idx <- data.table::nafill(valid_idx, "nocb")

  # Discard fills that crossed a group boundary
  locf_ok <- !is.na(locf_idx) & grp[locf_idx] == grp
  nocb_ok <- !is.na(nocb_idx) & grp[nocb_idx] == grp

  locf <- data.table::fifelse(locf_ok, locf_raw, NA_real_)
  nocb <- data.table::fifelse(nocb_ok, nocb_raw, NA_real_)

  # Fill result + source
  filled <- val
  source <- data.table::fifelse(is_na, "Gap not filled", "Original")

  # Interpolation (NAs with valid values both before and after in group)
  if (interpolate) {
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
    denom <- tn - tl
    frac <- data.table::fifelse(
      !is.na(denom) & denom != 0,
      (tm - tl) / denom,
      NA_real_
    )
    interp <- locf + (nocb - locf) * frac
    if (log_space) {
      interp_log <- .loglinear_interp(tm, tl, tn, locf, nocb)
      use_log <- !is.na(interp_log)
      interp <- data.table::fifelse(use_log, interp_log, interp)
    }
    mask <- is_na & !is.na(interp) & locf_ok & nocb_ok
    filled[mask] <- interp[mask]
    if (log_space) {
      source[mask] <- data.table::fifelse(
        use_log[mask],
        "Log-linear interpolation",
        "Linear interpolation"
      )
    } else {
      source[mask] <- "Linear interpolation"
    }
  }

  # Carry backward (NAs before first valid in group)
  if (fill_backward) {
    mask <- is_na & !locf_ok & nocb_ok
    filled[mask] <- nocb[mask]
    source[mask] <- "First value carried backwards"
  }

  # Carry forward (NAs after last valid in group)
  if (fill_forward) {
    mask <- is_na & locf_ok & !nocb_ok
    filled[mask] <- locf[mask]
    source[mask] <- "Last value carried forward"
  }

  data.table::set(dt, j = value_col_name, value = filled)
  data.table::set(dt, j = source_col_name, value = source)
  data.table::setcolorder(dt, orig_names)
  dt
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

# Convert a data.table to tibble, stripping all data.table attributes.
.dt_to_tibble <- function(dt) {
  tibble::as_tibble(as.data.frame(dt))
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
# both callers sort first. `opts` carries the four filling switches, named as
# in `fill_linear()` itself.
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

  # Carry backward (left region)
  if (opts$fill_backward && first_valid > 1L) {
    left_idx <- seq_len(first_valid - 1L)
    na_left <- left_idx[is.na(filled[left_idx])]
    if (length(na_left) > 0L) {
      filled[na_left] <- smooth_vals[first_valid]
      source[na_left] <- "First value carried backwards"
    }
  }

  # Carry forward (right region)
  if (opts$fill_forward && last_valid < n) {
    right_idx <- (last_valid + 1L):n
    na_right <- right_idx[is.na(filled[right_idx])]
    if (length(na_right) > 0L) {
      filled[na_right] <- smooth_vals[last_valid]
      source[na_right] <- "Last value carried forward"
    }
  }

  # Interpolate (middle region)
  if (opts$interpolate && length(valid) >= 2L) {
    mid_idx <- (first_valid + 1L):(last_valid - 1L)
    if (length(mid_idx) > 0L) {
      na_mid <- mid_idx[is.na(filled[mid_idx])]
      if (length(na_mid) > 0L) {
        interp <- .interp_series(smooth_vals, times, opts$log_space)
        if (length(interp$value) == n) {
          fill_mask <- na_mid[!is.na(interp$value[na_mid])]
          filled[fill_mask] <- interp$value[fill_mask]
          source[fill_mask] <- .interp_source_label(interp$kind[fill_mask])
        }
      }
    }
  }

  # Preserve original values
  has_orig <- !is.na(orig_vals)
  filled[has_orig] <- orig_vals[has_orig]
  source[has_orig] <- "Original"

  list(value = filled, source = source)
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
#' @param max_gap Numeric. Maximum gap size to fill using growth method.
#'   Default: Inf.
#' @param max_gap_linear Numeric. Maximum gap size for linear interpolation
#'   fallback. Default: 3.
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
#'
#' @return
#'   A data frame with filled values. If output_format = "clean", returns
#'   original columns with updated value_col and added source column. If
#'   "detailed", includes all intermediate columns.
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
  verbose = TRUE
) {
  # Convert column names to strings for internal use
  value_col_name <- rlang::as_name(rlang::enquo(value_col))
  time_col_name <- rlang::as_name(rlang::enquo(time_col))

  # Narrow working frame to only the columns referenced by this call when
  # output_format == "clean" and fill_scope is NULL so untouched columns are
  # never copied across internal data.table / data.frame transitions.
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
      work_in <- as.data.frame(
        as.list(data)[needed],
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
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
        verbose
      )
      src_col <- paste0("source_", value_col_name)
      out <- data
      out[[value_col_name]] <- filled[[value_col_name]]
      out[[src_col]] <- filled[[src_col]]
      return(out)
    }
  }

  .fg_run_core(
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
    verbose
  )
}

.fg_needed_cols <- function(data, value_col, proxy_col, time_col, .by) {
  dnames <- names(data)
  src_col <- paste0("source_", value_col)
  cols <- c(value_col, time_col, .by, intersect(src_col, dnames))
  for (p in proxy_col) {
    spec <- suppressWarnings(
      .parse_proxy_spec(p, data, value_col, .by, FALSE)
    )
    cols <- c(cols, spec$source_var, spec$present_group_vars, spec$weight_col)
  }
  cols <- unique(cols[!is.na(cols)])
  cols <- intersect(cols, dnames)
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
  verbose
) {
  if (data.table::is.data.table(data)) {
    data <- as.data.frame(
      as.list(data),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }
  # 1. Setup and Validation
  setup <- .fg_setup(
    data,
    value_col_name,
    time_col_name,
    .by,
    fill_scope,
    value_smooth_window,
    proxy_smooth_window,
    max_gap_linear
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
    max_gap,
    setup$inputs$max_gap_linear,
    time_col_name,
    .by,
    verbose
  )

  # 4. Finalize
  .fg_finalize_and_report(
    data_work,
    data,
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
  max_gap_linear
) {
  inputs <- .fg_validate_inputs(
    data,
    value_col,
    time_col,
    .by,
    value_smooth_window,
    proxy_smooth_window,
    max_gap_linear
  )

  scope_mask <- .fg_calculate_scope_mask(inputs$data, fill_scope)
  prep <- .fg_prepare_working_columns(
    inputs$data,
    value_col,
    inputs$value_smooth_window,
    .by
  )

  list(
    inputs = inputs,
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
  max_gap_linear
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
  max_gap_linear <- max(0L, as.integer(max_gap_linear))
  list(
    data = data,
    value_smooth_window = value_smooth_window,
    proxy_smooth_window = proxy_smooth_window,
    max_gap_linear = max_gap_linear
  )
}

.fg_calculate_scope_mask <- function(data, fill_scope) {
  if (is.null(fill_scope)) {
    return(rep(TRUE, nrow(data)))
  }
  fill_scope_expr <- rlang::enquo(fill_scope)
  dt <- data.table::as.data.table(data)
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
  data,
  value_col,
  value_smooth_window,
  .by
) {
  function_tag <- "proxy"
  # Original raw capture
  raw_original_col <- paste0(value_col, "_raw_original")
  if (!raw_original_col %in% names(data)) {
    data[[raw_original_col]] <- suppressWarnings(as.numeric(data[[value_col]]))
  }
  # Snapshot columns logic
  snapshot_base <- paste0(value_col, "_raw_", function_tag)
  snapshot_col <- snapshot_base
  snapshot_index <- 1L
  while (snapshot_col %in% names(data)) {
    snapshot_index <- snapshot_index + 1L
    snapshot_col <- paste0(snapshot_base, "_", snapshot_index)
  }
  data[[snapshot_col]] <- suppressWarnings(as.numeric(data[[value_col]]))

  # Define working column names
  raw_col <- snapshot_col
  raw_numeric_col <- paste0(raw_col, "_numeric")
  raw_missing_col <- paste0(raw_col, "_missing")
  source_col <- paste0("source_", value_col)
  has_source_col <- source_col %in% names(data)

  original_value_numeric <- suppressWarnings(as.numeric(data[[value_col]]))
  original_value_numeric[!is.finite(original_value_numeric)] <- NA_real_
  original_source <- if (has_source_col) {
    as.character(data[[source_col]])
  } else {
    data.table::fifelse(is.na(original_value_numeric), "missing", "original")
  }

  # Apply smoothing to value column if requested
  # Smoothed values are used for interpolation anchors, but original non-NA
  # values are always preserved (smoothing only affects gap-filling behavior)
  use_smoothing <- !is.null(value_smooth_window)
  if (use_smoothing) {
    dt <- data.table::as.data.table(data)
    if (length(.by) > 0) {
      dt[,
        .smooth_var := zoo::rollmean(
          original_value_numeric,
          k = value_smooth_window,
          fill = NA,
          align = "center"
        ),
        by = .by
      ]
    } else {
      dt[,
        .smooth_var := zoo::rollmean(
          original_value_numeric,
          k = value_smooth_window,
          fill = NA,
          align = "center"
        )
      ]
    }
    data <- as.data.frame(dt)
  } else {
    data$.smooth_var <- original_value_numeric
  }

  # Add working columns
  # raw_missing tracks what was ORIGINALLY missing (before smoothing)
  # value_col uses smoothed values for gap-filling, but coalesces with original
  data[[raw_col]] <- data[[value_col]]
  data[[raw_numeric_col]] <- data$.smooth_var
  data[[raw_missing_col]] <- is.na(original_value_numeric)
  data$.smooth_var <- NULL

  if (has_source_col) {
    # source_col already exists, keep it
  } else {
    data[[source_col]] <- data.table::fifelse(
      data[[raw_missing_col]],
      "missing",
      "original"
    )
  }
  # Use original where available, smoothed otherwise (for anchor points)
  data[[value_col]] <- data.table::fifelse(
    !is.na(original_value_numeric),
    original_value_numeric,
    data[[raw_numeric_col]]
  )
  data[[source_col]][is.na(data[[value_col]])] <- "missing"

  list(
    data_work = data,
    source_col = source_col,
    raw_missing_col = raw_missing_col,
    raw_numeric_col = raw_numeric_col,
    raw_col = raw_col,
    original_value_numeric = original_value_numeric,
    original_source = original_source
  )
}

.fg_finalize_and_report <- function(
  data_work,
  original_data,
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
    n_orig <- sum(is.na(original_data[[value_col]]))
    n_final <- sum(is.na(result[[value_col]]))
    cli::cli_inform(
      "Total filled: {n_orig - n_final} out of {n_orig} missing values"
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
  data,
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
      spec$source_var %in% names(data) &&
      length(spec$present_group_vars) > 0L &&
      setequal(spec$present_group_vars, .by) &&
      nrow(data) > 0L
  ) {
    series_vars <- .fg_series_vars(spec, .by, names(data))
    sort_cols <- unique(c(series_vars, time_col))
    if (.is_sorted_by(data, sort_cols)) {
      nn <- nrow(data)
      grp <- data.table::rleidv(data.table::setDT(as.list(data)[series_vars]))
      yr_v <- as.numeric(data[[time_col]])
      same_g <- grp[-1L] == grp[-nn]
      has_dup <- any(same_g & yr_v[-1L] == yr_v[-nn], na.rm = TRUE)
      if (!has_dup) {
        src_v <- if (smooth_window > 1L) {
          .compute_ma_base_dt(
            data,
            spec$source_var,
            smooth_window,
            series_vars
          )$ma_base
        } else {
          as.numeric(data[[spec$source_var]])
        }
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
        data[[growth_col]] <- ind_g
        data[[obs_col]] <- data.table::fifelse(is.na(ind_g), NA_integer_, 1L)
        return(data)
      }
    }
  }

  # 1. Prepare data with relevant columns
  prep <- .fg_growth_prep(data, spec, .by, time_col)
  if (nrow(prep) == 0) {
    return(.fg_add_empty_cols(data, growth_col, obs_col))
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

  # 4. Join back
  join_keys <- c(time_col, spec$present_group_vars)
  if (length(spec$present_group_vars) == 0) {
    join_keys <- time_col
  }

  dt_data <- data.table::as.data.table(data)
  dt_summary <- data.table::as.data.table(summary_dt)
  result <- merge(
    dt_data,
    dt_summary,
    by = join_keys,
    all.x = TRUE,
    sort = FALSE
  )
  as.data.frame(result)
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
    return(tibble::tibble())
  }

  lag_vars <- .fg_series_vars(spec, .by, names(data))

  cols <- unique(c(time_col, lag_vars, spec$source_var, spec$weight_col))
  cols <- cols[!is.na(cols)]

  if (data.table::is.data.table(data)) {
    dt <- data[, ..cols]
  } else {
    dt <- data.table::setDT(as.list(data)[cols])
  }
  sort_cols <- unique(c(lag_vars, time_col))
  if (!.is_sorted_by(dt, sort_cols)) {
    dt <- data.table::copy(dt)
    data.table::setorderv(dt, sort_cols)
  }
  dt
}

.fg_growth_calc_individual <- function(data, spec, window, .by, time_col) {
  # Smooth and lag within the individual series, not within the coarser
  # aggregation group (#608).
  series_vars <- .fg_series_vars(spec, .by, names(data))
  by_vars <- if (length(series_vars) > 0) series_vars else NULL

  # Apply Smoothing (Moving Average)
  if (window > 1) {
    data <- .compute_ma_base_dt(data, spec$source_var, window, by_vars)
    val_col <- "ma_base"
  } else {
    val_col <- spec$source_var
  }

  # Vectorised contiguous-group lags (sorted by c(by_vars, time_col)).
  dt <- data.table::setDT(as.list(data))
  nn <- nrow(dt)
  if (nn == 0L) {
    dt[, ind_growth := numeric()]
    return(dt)
  }
  src_v <- as.numeric(dt[[val_col]])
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
    dt[, lag_weight := lag_w]
  }
  ind_g <- data.table::fifelse(
    yr_v == lag_yr + 1 & !is.na(src_v) & !is.na(lag_src) & lag_src > 0,
    (src_v - lag_src) / lag_src,
    NA_real_
  )
  keep <- !is.na(ind_g)
  out <- dt[keep]
  out[, ind_growth := ind_g[keep]]
  out
}

# Add `new_col` to `dt` as the one-row lag of `col` within `by_vars`, by
# reference. One column at a time, so that a weight column which is also the
# source column stays a single `.SDcols` entry.
.add_lag_col <- function(dt, new_col, col, by_vars) {
  if (length(by_vars) > 0) {
    dt[,
      (new_col) := data.table::shift(get(col), 1L, type = "lag"),
      by = by_vars
    ]
  } else {
    dt[, (new_col) := data.table::shift(get(col), 1L, type = "lag")]
  }
  invisible(dt)
}

.fg_growth_aggregate <- function(
  data,
  spec,
  growth_col,
  obs_col,
  time_col
) {
  by_vars <- c(time_col, spec$present_group_vars)
  if (length(spec$present_group_vars) == 0) {
    by_vars <- time_col
  }

  # Setup weights. `lag_weight` is the weight of the period each growth rate was
  # measured over, aligned by .fg_growth_calc_individual() before it dropped the
  # rows without a growth rate.
  has_w <- !is.null(spec$weight_col) && rlang::has_name(data, "lag_weight")

  dt <- data.table::as.data.table(data)

  result <- if (has_w) {
    dt[, .fg_weighted_growth(ind_growth, lag_weight), by = by_vars]
  } else {
    dt[, .(g_val = mean(ind_growth), o_val = .N), by = by_vars]
  }
  data.table::setnames(result, c("g_val", "o_val"), c(growth_col, obs_col))
  as.data.frame(result)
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

.fg_add_empty_cols <- function(data, g_col, o_col) {
  n <- nrow(data)
  data[[g_col]] <- rep(NA_real_, n)
  data[[o_col]] <- rep(0L, n)
  data
}


# --- 3. Filling Logic (Vectorized) ---

.fg_apply_hierarchical_filling <- function(
  data,
  proxy_cols,
  value_col,
  cols,
  max_gap,
  max_gap_lin,
  time_col,
  .by,
  verbose
) {
  if (verbose) {
    cli::cli_inform("Step 2: Applying hierarchical filling...")
  }

  by_cols <- .by %||% character(0)
  specs <- lapply(proxy_cols, function(p) {
    .parse_proxy_spec(p, data, value_col, .by, FALSE)$spec_name
  })

  # Save original order only when sorting is actually needed
  sort_cols <- unique(c(by_cols, time_col))
  needs_reorder <- !.is_sorted_by(data, sort_cols)
  if (needs_reorder) {
    data$.orig_order <- seq_len(nrow(data))
    dt <- data.table::as.data.table(data)
    data.table::setorderv(dt, sort_cols)
    data <- as.data.frame(dt)
  }

  grp <- if (length(by_cols) > 0L && nrow(data) > 0L) {
    data.table::rleidv(data.table::setDT(as.list(data)[by_cols]))
  } else {
    NULL
  }

  # Compute run structure from raw_missing (static across all levels)
  data <- .fg_add_run_info(data, cols$raw_missing, by_cols, grp = grp)

  # Gap eligibility (run length within max_gap)
  if (is.null(max_gap) || is.infinite(max_gap)) {
    gap_ok <- rep(TRUE, nrow(data))
  } else {
    gap_ok <- !data$.run_is_na | data$.run_len <= max_gap
  }

  for (i in seq_along(proxy_cols)) {
    if (!anyNA(data[[value_col]])) {
      break
    }

    spec_name <- specs[[i]]
    g_col <- paste0("growth_", i, "_", spec_name)
    m_name <- paste0("growth_", spec_name)

    if (verbose) {
      cli::cli_inform("  Applying proxy level {i}: {proxy_cols[i]}")
    }

    # Direction fill: skip internal runs exceeding max_gap_lin
    dir_ok <- gap_ok &
      data$.run_is_na &
      !(data$.run_internal & data$.run_len > max_gap_lin)

    data <- .fg_fill_forward_vec(
      data,
      value_col,
      g_col,
      cols$source,
      m_name,
      dir_ok,
      by_cols,
      grp = grp
    )
    data <- .fg_fill_backward_vec(
      data,
      value_col,
      g_col,
      cols$source,
      paste0(m_name, "_back"),
      dir_ok,
      by_cols,
      grp = grp
    )

    # Bridge linear: internal, small gaps
    lin_ok <- gap_ok &
      data$.run_is_na &
      data$.run_internal &
      data$.run_len <= max_gap_lin
    data <- .fg_fill_bridge_linear_vec(
      data,
      value_col,
      cols$source,
      time_col,
      lin_ok,
      by_cols,
      grp = grp
    )

    # Bridge geometric: internal, larger gaps
    geo_ok <- gap_ok &
      data$.run_is_na &
      data$.run_internal &
      data$.run_len > max_gap_lin
    data <- .fg_fill_bridge_geo_vec(
      data,
      value_col,
      g_col,
      cols$source,
      i,
      specs,
      m_name,
      geo_ok,
      by_cols,
      grp = grp
    )
  }

  # Clean up and restore original order only if reordered
  if (needs_reorder) {
    data <- data[order(data$.orig_order), , drop = FALSE]
    data$.orig_order <- NULL
  }
  data$.run_id <- NULL
  data$.run_len <- NULL
  data$.run_is_na <- NULL
  data$.run_internal <- NULL
  data
}

.fg_add_run_info <- function(data, miss_col, by_cols, grp = NULL) {
  is_miss <- data[[miss_col]]
  is_miss[is.na(is_miss)] <- TRUE
  n <- length(is_miss)
  if (n == 0L) {
    data$.run_id <- integer()
    data$.run_len <- integer()
    data$.run_is_na <- logical()
    data$.run_internal <- logical()
    return(data)
  }
  if (length(by_cols) > 0L) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(data.table::setDT(as.list(data)[by_cols]))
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
  r_len <- r_end - r_start + 1L
  r_is_na <- is_miss[r_start]
  r_internal <- r_is_na & !new_grp[r_start] & !end_grp[r_end]

  data$.run_id <- run_id
  data$.run_len <- r_len[run_id]
  data$.run_is_na <- r_is_na[run_id]
  data$.run_internal <- r_internal[run_id]
  data
}

.fg_fill_forward_vec <- function(
  data,
  val_col,
  g_col,
  met_col,
  m_name,
  eligible,
  by_cols,
  grp = NULL
) {
  vals <- data[[val_col]]
  growth <- data[[g_col]]
  mets <- data[[met_col]]

  target <- is.na(vals) & eligible
  if (!any(target)) {
    return(data)
  }

  is_missing <- !is.na(mets) & mets == "missing"

  # Forward anchor: last non-NA value within group (vectorized LOCF)
  locf_raw <- data.table::nafill(vals, "locf")
  if (length(by_cols) > 0) {
    nn <- length(vals)
    if (is.null(grp)) {
      grp <- data.table::rleidv(data.table::setDT(as.list(data)[by_cols]))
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
      target[-1L] != target[-n_v] | data$.run_id[-1L] != data$.run_id[-n_v]
    )
  }
  seg_id <- cumsum(seg_change)

  # Growth factor and cumulative product only over target rows
  g_factor <- data.table::fifelse(is.na(growth), NA_real_, 1 + growth)
  filled <- rep(NA_real_, length(vals))
  t_idx <- which(target)
  filled[t_idx] <- .seg_cumprod(g_factor[t_idx], seg_id[t_idx]) * anchor[t_idx]

  # Validity: anchor > 0, result finite
  valid <- target &
    !is.na(anchor) &
    anchor > 0 &
    !is.na(filled) &
    is.finite(filled)
  valid <- as.logical(.seg_cummin(as.numeric(valid), seg_id)) & target

  vals[valid] <- filled[valid]
  mets[valid & is_missing] <- m_name

  data[[val_col]] <- vals
  data[[met_col]] <- mets
  data
}

.fg_fill_backward_vec <- function(
  data,
  val_col,
  g_col,
  met_col,
  m_name,
  eligible,
  by_cols,
  grp = NULL
) {
  vals <- data[[val_col]]
  growth <- data[[g_col]]
  mets <- data[[met_col]]

  target <- is.na(vals) & eligible
  if (!any(target)) {
    return(data)
  }

  is_missing <- !is.na(mets) & mets == "missing"

  # Backward anchor: next non-NA value within group (vectorized NOCB)
  nocb_raw <- data.table::nafill(vals, "nocb")
  nn <- length(vals)
  if (length(by_cols) > 0) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(data.table::setDT(as.list(data)[by_cols]))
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
      target[-1L] != target[-n_v] | data$.run_id[-1L] != data$.run_id[-n_v]
    )
  }
  seg_id <- cumsum(seg_change)

  # Reverse cumprod only over target rows
  g_factor <- data.table::fifelse(is.na(g_shifted), NA_real_, 1 + g_shifted)
  filled <- rep(NA_real_, length(vals))
  t_idx <- which(target)
  filled[t_idx] <- anchor[t_idx] /
    .seg_rev_cumprod(g_factor[t_idx], seg_id[t_idx])

  # Validity: result must be finite and > 0
  valid <- target & !is.na(filled) & is.finite(filled) & filled > 0
  valid <- as.logical(.seg_rev_cummin(as.numeric(valid), seg_id)) &
    target

  vals[valid] <- filled[valid]
  mets[valid & is_missing] <- m_name

  data[[val_col]] <- vals
  data[[met_col]] <- mets
  data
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
  data,
  val_col,
  met_col,
  time_col,
  eligible,
  by_cols,
  grp = NULL
) {
  vals <- data[[val_col]]
  mets <- data[[met_col]]
  if (!any(eligible)) {
    return(data)
  }

  n <- length(vals)
  times <- data[[time_col]]
  v_bef <- c(NA_real_, vals[-n])
  v_aft <- c(vals[-1L], NA_real_)
  t_bef <- c(NA_real_, times[-n])
  t_aft <- c(times[-1L], NA_real_)
  if (length(by_cols) > 0L) {
    if (is.null(grp)) {
      grp <- data.table::rleidv(data.table::setDT(as.list(data)[by_cols]))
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
    .run_id = data$.run_id[e_idx],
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
    m <- match(data$.run_id[e_idx], run_anchors$.run_id)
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

  data[[val_col]] <- vals
  data[[met_col]] <- mets
  data
}

.fg_fill_bridge_geo_vec <- function(
  data,
  val_col,
  g_col,
  met_col,
  level,
  specs,
  base_method,
  eligible,
  by_cols,
  grp = NULL
) {
  vals <- data[[val_col]]
  mets <- data[[met_col]]
  if (!any(eligible)) {
    return(data)
  }

  # Combine growth rates from hierarchy (best proxy first via coalesce)
  combined <- data[[paste0("growth_", level, "_", specs[[level]])]]
  combined_src <- rep(specs[[level]], nrow(data))
  if (level > 1) {
    for (l in seq_len(level - 1)) {
      g_name <- paste0("growth_", l, "_", specs[[l]])
      if (g_name %in% names(data)) {
        better <- data[[g_name]]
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
      grp <- data.table::rleidv(data.table::setDT(as.list(data)[by_cols]))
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
    .run_id = data$.run_id[e_idx],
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
    m <- match(data$.run_id[e_idx], run_meta$.run_id)
    ok <- !is.na(m)
    if (any(ok)) {
      hit <- e_idx[ok]
      mh <- m[ok]
      adj_factor <- (1 + combined[hit]) * run_meta$.lambda[mh]
      filled <- .seg_cumprod(adj_factor, data$.run_id[hit]) *
        run_meta$.v_start[mh]
      valid <- !is.na(filled) & is.finite(filled) & filled > 0
      if (any(valid)) {
        vh <- hit[valid]
        vals[vh] <- filled[valid]
        src <- combined_src[vh]
        src[is.na(src)] <- base_method
        mets[vh] <- paste0("growth_", src, "_bridge")
      }
    }
  }

  data[[val_col]] <- vals
  data[[met_col]] <- mets
  data
}

.fg_finalize_output <- function(data, value_col, cols, mask, format) {
  # Restore non-scope values
  if (!all(mask)) {
    data[[value_col]][!mask] <- cols$orig_val[!mask]
    data[[cols$source]][!mask] <- cols$orig_source[!mask]
  }

  if (format == "clean") {
    # Remove all temp columns (growth_, n_obs_, raw_)
    ptn <- "^(growth_|n_obs_|.*_raw_).*"
    drop_cols <- grep(ptn, names(data), value = TRUE)
    if (length(drop_cols) > 0) {
      data[drop_cols] <- NULL
    }
  } else {
    # Detailed: keep debug cols but clean raw numeric
    drop_cols <- intersect(
      c(cols$raw_numeric, cols$raw_missing),
      names(data)
    )
    if (length(drop_cols) > 0) {
      data[drop_cols] <- NULL
    }
  }
  data
}

.compute_ma_base_dt <- function(data, value_var, window, group_vars = NULL) {
  if (window <= 1) {
    return(data)
  }

  dt <- data.table::as.data.table(data)
  if (length(group_vars) > 0) {
    dt[, ma_base := .compute_ma_vec(get(value_var), window), by = group_vars]
  } else {
    dt[, ma_base := .compute_ma_vec(get(value_var), window)]
  }
  as.data.frame(dt)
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

  present <- function(g) intersect(g, names(data))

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

  if (col_name %in% names(data)) {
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
        present_group_vars = present(group_by),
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
      present_group_vars = present(col_name),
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
    present_group_vars = present(col_name),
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
    present_group_vars = intersect(group_vars, names(data)),
    weight_col = weight_col,
    spec_name = spec_name
  )
}
