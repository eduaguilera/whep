# Level-2 within-series jump detector of the AFE data-validation framework.

#' Flag implausible year-on-year jumps in a time series.
#'
#' @description
#' Scan each series for consecutive observations whose ratio falls outside
#' a plausible band, the level-2 (within-series) detector of the AFE data
#' and code validation framework. It catches unjustified single-year steps,
#' spikes and the level shifts that appear where two sources are spliced,
#' while a break-year allowlist keeps documented regime changes from firing
#' as false positives.
#'
#' @details
#' This is the first landed detector of the reusable `check_*` library
#' described in the AFE data-validation framework decision
#' (`afse-wiki/wiki/decisions/afse-data-validation-framework.md`, level 2,
#' within-series). It generalises the energy-hist consecutive-year jump scan
#' (a world-total ratio scan against a break-year allowlist) into a grouped,
#' band-parameterised check usable both as an inline pipeline guard and as a
#' test backend.
#'
#' Two pieces of the framework's metadata model are exposed as arguments.
#' `bands` supplies per-variable plausible-jump bands (land area is tight,
#' yield is wide, so a single global band is wrong for a mixed panel), and
#' `allowlist` supplies the historically justified break years that are
#' reported but not treated as defects. Undocumented jumps stay flagged.
#'
#' A robust variant (flagging via the median absolute deviation of log
#' ratios, per the Hampel/MAD anchors in the framework) is a documented
#' future extension, not implemented here.
#'
#' A term that switches off inside a panel is not a jump by default: its
#' series stops having rows, or falls to zero, and the `min_value` gate skips
#' any pair involving a zero. That is how the FAOSTAT fodder items leave the
#' arable land extension at 2020 without a flag (whep#938). `dropouts` makes
#' such a stop a flagged step, and the `allowlist` can then mark the
#' documented ones.
#'
#' @param data A data frame with one observation per row.
#' @param value_col The column holding the series values to scan.
#' @param time_col The column holding time values. Default: `year`.
#' @param .by A character vector of grouping columns identifying each
#'   series (optional). When `NULL`, the whole table is one series.
#' @param ratio_bounds Length-2 numeric `c(low, high)`: the default
#'   plausible band for the ratio of consecutive values. A ratio below
#'   `low` or above `high` is flagged.
#' @param bands Optional data frame of per-group band overrides: the
#'   grouping columns (a subset of `.by`) plus `lo` and `hi`. Where a group
#'   matches, its `lo`/`hi` replace `ratio_bounds` for that group.
#' @param min_value Minimum value both members of a pair must exceed to be
#'   flagged. Keeps genuine near-zero technology onsets from firing.
#'   Default: `0`.
#' @param consecutive_only Logical. If `TRUE` (default), only pairs one
#'   time step apart are scanned; larger gaps are skipped.
#' @param dropouts Whether to also flag a series that stops: one that falls
#'   from above `min_value` to exactly zero, or has no row at a time value its
#'   panel has after the series began. Each series is completed with zero over
#'   those time values, so the flag carries `value = 0` and `ratio = 0`, and
#'   the step back up from zero is an onset the `min_value` gate keeps quiet.
#'   `FALSE` (default) scans only the rows supplied and skips any pair
#'   involving a zero. `TRUE` takes the panel to be every time value in
#'   `data`. A character vector, a subset of `.by`, takes it to be the time
#'   values present within that coarser group instead: with
#'   `.by = c("area_code", "item_cbs_code")`, `dropouts = "area_code"` flags an
#'   item that stops while its country goes on, and not a country that leaves
#'   the panel.
#' @param allowlist Optional data frame of documented break years, matched
#'   on the grouping columns plus `time_col`. Matching flags are returned
#'   with `allowlisted = TRUE` rather than dropped.
#' @param verbose Logical. If `TRUE` (default), report flag counts with
#'   `cli`.
#'
#' @return A tibble with one row per flagged jump: the grouping columns,
#'   the `time_col` of the later observation, `prev_value`, `value`,
#'   `ratio` (`value / prev_value`) and `allowlisted`. When nothing is
#'   flagged, a zero-row tibble of the same shape and column types.
#'
#' @export
#'
#' @examples
#' series <- tibble::tibble(
#'   category = rep(c("area", "yield"), each = 5),
#'   year = rep(2000:2004, times = 2),
#'   value = c(100, 101, 102, 180, 181, 3.0, 3.1, 5.2, 3.0, 3.1)
#' )
#' # area steps 102 -> 180 (1.76x); yield steps 3.1 -> 5.2 (1.68x)
#' check_series_jumps(series, value, .by = "category")
#'
#' # Widen the band for yield only, leaving area on the default:
#' bands <- tibble::tibble(category = "yield", lo = 0.4, hi = 2.5)
#' check_series_jumps(series, value, .by = "category", bands = bands)
check_series_jumps <- function(
  data,
  value_col,
  time_col = year,
  .by = NULL,
  ratio_bounds = c(0.55, 1.6),
  bands = NULL,
  min_value = 0,
  consecutive_only = TRUE,
  allowlist = NULL,
  verbose = TRUE,
  dropouts = FALSE
) {
  value_col_name <- rlang::as_name(rlang::enquo(value_col))
  time_col_name <- rlang::as_name(rlang::enquo(time_col))
  by_cols <- .validate_by_cols(.by, time_col_name)

  .validate_jumps_inputs(
    data,
    value_col_name,
    time_col_name,
    by_cols,
    ratio_bounds,
    bands,
    min_value,
    allowlist,
    consecutive_only = consecutive_only,
    verbose = verbose
  )
  panel_by <- .dropout_panel_by(dropouts, by_cols)

  flags <- .scan_series_jumps(
    data,
    value_col_name,
    time_col_name,
    by_cols,
    list(ratio_bounds = ratio_bounds, bands = bands, min_value = min_value),
    consecutive_only,
    allowlist,
    panel_by
  )

  if (verbose) {
    .report_series_jumps(flags, ratio_bounds)
  }
  flags
}

# --- Helpers ---

.scan_series_jumps <- function(
  data,
  value_col,
  time_col,
  by_cols,
  gate,
  consecutive_only,
  allowlist,
  panel_by
) {
  n_in <- nrow(data)
  if (n_in <= 1L) {
    return(.empty_jump_flags(data, by_cols, time_col, gate$bands, allowlist))
  }
  keep_meta <- unique(c(by_cols, time_col))
  col_list <- lapply(
    stats::setNames(keep_meta, keep_meta),
    function(nm) data[[nm]]
  )
  col_list[[".value_now"]] <- as.double(data[[value_col]])
  col_list[[".time_num"]] <- as.double(data[[time_col]])
  dt <- data.table::as.data.table(col_list)
  data.table::setorderv(dt, c(by_cols, ".time_num"))

  flagged <- if (is.null(panel_by)) {
    .scan_pairs_nodrop(dt, by_cols, time_col, gate, consecutive_only)
  } else {
    .scan_pairs_dropouts(
      dt,
      by_cols,
      time_col,
      gate,
      consecutive_only,
      panel_by
    )
  }
  if (is.null(flagged) || nrow(flagged) == 0L) {
    return(.empty_jump_flags(data, by_cols, time_col, gate$bands, allowlist))
  }
  flagged <- .mark_allowlisted(flagged, allowlist, by_cols, time_col)
  .shape_jump_flags(flagged, by_cols, time_col, data, gate$bands, allowlist)
}

.empty_jump_flags <- function(
  data,
  by_cols,
  time_col,
  bands = NULL,
  allowlist = NULL
) {
  key_cols <- c(by_cols, time_col)
  out_list <- lapply(
    stats::setNames(key_cols, key_cols),
    function(nm) data[[nm]][0L]
  )
  out_list[["prev_value"]] <- double()
  out_list[["value"]] <- double()
  out_list[["ratio"]] <- double()
  out_list[["allowlisted"]] <- logical()
  out <- tibble::new_tibble(out_list, nrow = 0L)
  whep_carry_access(out, data, bands, allowlist)
}

.scan_pairs_nodrop <- function(dt, by_cols, time_col, gate, consecutive_only) {
  n <- nrow(dt)
  v <- dt[[".value_now"]]
  t <- dt[[".time_num"]]
  same_prev <- if (length(by_cols) > 0L) {
    grp <- data.table::rleidv(dt, by_cols)
    grp[-1L] == grp[-n]
  } else {
    rep(TRUE, n - 1L)
  }
  min_v <- gate$min_value
  v_prev_all <- v[-n]
  v_now_all <- v[-1L]
  t_prev_all <- t[-n]
  ok <- same_prev &
    !is.na(v_prev_all) &
    !is.na(t_prev_all) &
    v_prev_all > min_v &
    !is.na(v_now_all) &
    v_now_all > min_v
  if (consecutive_only) {
    t_now_all <- t[-1L]
    ok <- ok & !is.na(t_now_all) & (t_now_all - t_prev_all) == 1
  }
  prev_i <- which(ok)
  if (length(prev_i) == 0L) {
    return(NULL)
  }
  now_i <- prev_i + 1L
  v_prev <- v[prev_i]
  v_now <- v[now_i]
  .extract_band_hits(
    dt,
    now_i,
    v_prev,
    v_now,
    v_now / v_prev,
    gate,
    by_cols,
    time_col
  )
}

.scan_pairs_dropouts <- function(
  dt,
  by_cols,
  time_col,
  gate,
  consecutive_only,
  panel_by
) {
  if (anyNA(dt[[".time_num"]])) {
    dt <- dt[!is.na(dt[[".time_num"]])]
    if (nrow(dt) == 0L) {
      return(NULL)
    }
  }
  n <- nrow(dt)
  v <- dt[[".value_now"]]
  t <- dt[[".time_num"]]
  grp <- if (length(by_cols) > 0L) {
    data.table::rleidv(dt, by_cols)
  } else {
    rep.int(1L, n)
  }
  same_next <- c(grp[-1L] == grp[-n], FALSE)

  panel_next <- .dropout_next_panel_time(dt, t, time_col, panel_by)
  has_next_p <- panel_next$has_next
  next_p_num <- panel_next$next_num

  t_next_obs <- c(t[-1L], NA_real_)
  is_dup_next <- same_next & !is.na(t_next_obs) & (t_next_obs == t)
  min_v <- gate$min_value

  # 1) Observed-to-observed pairs with no synthetic zero inserted between them.
  obs_adj <- same_next &
    (is_dup_next |
      (has_next_p & !is.na(t_next_obs) & t_next_obs == next_p_num))
  obs_j <- which(obs_adj[-n])
  obs_hits <- NULL
  if (length(obs_j) > 0L) {
    v_p <- v[obs_j]
    v_c <- v[obs_j + 1L]
    t_p <- t[obs_j]
    ok1 <- !is.na(v_p) &
      !is.na(t_p) &
      v_p > min_v &
      !is.na(v_c) &
      (v_c > min_v | v_c == 0)
    if (consecutive_only) {
      t_c <- t[obs_j + 1L]
      ok1 <- ok1 & !is.na(t_c) & (t_c - t_p) == 1
    }
    obs_j <- obs_j[which(ok1)]
    if (length(obs_j) > 0L) {
      vp1 <- v[obs_j]
      vc1 <- v[obs_j + 1L]
      obs_hits <- .extract_band_hits(
        dt,
        obs_j + 1L,
        vp1,
        vc1,
        vc1 / vp1,
        gate,
        by_cols,
        time_col
      )
    }
  }

  # 2) Observed-to-synthetic-zero dropout pairs: row j followed by next_p_num[j].
  drop_ok <- !is_dup_next &
    has_next_p &
    (!same_next | is.na(t_next_obs) | t_next_obs > next_p_num) &
    !is.na(v) &
    v > min_v
  if (consecutive_only) {
    drop_ok <- drop_ok & (next_p_num - t) == 1
  }
  drop_j <- which(drop_ok)
  drop_hits <- NULL
  if (length(drop_j) > 0L) {
    vp2 <- v[drop_j]
    vc2 <- rep(0, length(drop_j))
    drop_hits <- .extract_band_hits(
      dt,
      drop_j,
      vp2,
      vc2,
      rep(0, length(drop_j)),
      gate,
      by_cols,
      time_col,
      time_override = panel_next$p_orig[panel_next$next_idx[drop_j]]
    )
  }

  if (is.null(obs_hits)) {
    return(drop_hits)
  }
  if (is.null(drop_hits)) {
    return(obs_hits)
  }
  data.table::rbindlist(list(obs_hits, drop_hits), use.names = TRUE)
}

.dropout_next_panel_time <- function(dt, t, time_col, panel_by) {
  n <- nrow(dt)
  non_na <- which(!is.na(t))
  if (length(non_na) == 0L) {
    return(list(
      has_next = rep(FALSE, n),
      next_num = rep(NA_real_, n),
      next_idx = rep(NA_integer_, n),
      p_orig = dt[[time_col]][0L]
    ))
  }
  if (length(panel_by) == 0L) {
    u_ord <- non_na[!duplicated(t[non_na])]
    u_ord <- u_ord[order(t[u_ord], method = "radix")]
    p_vals <- t[u_ord]
    p_orig <- dt[[time_col]][u_ord]
    pos <- match(t, p_vals)
    has_next <- !is.na(pos) & pos < length(p_vals)
    next_num <- rep(NA_real_, n)
    next_num[has_next] <- p_vals[pos[has_next] + 1L]
    return(list(
      has_next = has_next,
      next_num = next_num,
      next_idx = pos + 1L,
      p_orig = p_orig
    ))
  }
  p_cols <- c(panel_by, time_col, ".time_num")
  times_dt <- unique(
    dt[non_na, p_cols, with = FALSE],
    by = c(panel_by, ".time_num")
  )
  data.table::setorderv(times_dt, c(panel_by, ".time_num"))
  n_tm <- nrow(times_dt)
  p_rleid <- data.table::rleidv(times_dt, panel_by)
  tm_has_next <- if (n_tm > 1L) {
    c(p_rleid[-1L] == p_rleid[-n_tm], FALSE)
  } else {
    logical(n_tm)
  }
  p_key_cols <- c(panel_by, ".time_num")
  pos <- vctrs::vec_match(
    tibble::new_tibble(as.list(dt[, p_key_cols, with = FALSE]), nrow = n),
    tibble::new_tibble(
      as.list(times_dt[, p_key_cols, with = FALSE]),
      nrow = n_tm
    )
  )
  has_next <- !is.na(pos) & tm_has_next[pos]
  p_vals <- times_dt[[".time_num"]]
  next_num <- rep(NA_real_, n)
  next_num[has_next] <- p_vals[pos[has_next] + 1L]
  list(
    has_next = has_next,
    next_num = next_num,
    next_idx = pos + 1L,
    p_orig = times_dt[[time_col]]
  )
}

.extract_band_hits <- function(
  dt,
  row_idx,
  v_prev,
  v_now,
  rat,
  gate,
  by_cols,
  time_col,
  time_override = NULL
) {
  bands <- gate$bands
  rb <- gate$ratio_bounds
  if (is.null(bands) || nrow(bands) == 0L) {
    hit <- which(rat < rb[[1L]] | rat > rb[[2L]])
    if (length(hit) == 0L) {
      return(NULL)
    }
    return(.build_flagged_dt(
      dt,
      row_idx[hit],
      v_prev[hit],
      v_now[hit],
      rat[hit],
      by_cols,
      time_col,
      if (is.null(time_override)) NULL else time_override[hit]
    ))
  }
  band_dt <- data.table::as.data.table(bands)
  band_keys <- setdiff(names(band_dt), c("lo", "hi"))
  if (length(band_keys) == 0L) {
    last_row <- nrow(band_dt)
    lo_val <- band_dt[["lo"]][last_row]
    hi_val <- band_dt[["hi"]][last_row]
    hit <- which(rat < lo_val | rat > hi_val)
    if (length(hit) == 0L) {
      return(NULL)
    }
    return(.build_flagged_dt(
      dt,
      row_idx[hit],
      v_prev[hit],
      v_now[hit],
      rat[hit],
      by_cols,
      time_col,
      if (is.null(time_override)) NULL else time_override[hit]
    ))
  }
  pot <- seq_along(rat)
  if (
    nrow(band_dt) > 0L &&
      !anyNA(band_dt[["lo"]]) &&
      !anyNA(band_dt[["hi"]])
  ) {
    safe_lo <- max(rb[[1L]], max(band_dt[["lo"]]))
    safe_hi <- min(rb[[2L]], min(band_dt[["hi"]]))
    if (safe_lo <= safe_hi) {
      pot <- which(rat < safe_lo | rat > safe_hi)
      if (length(pot) == 0L) {
        return(NULL)
      }
    }
  }
  cand <- .build_flagged_dt(
    dt,
    row_idx[pot],
    v_prev[pot],
    v_now[pot],
    rat[pot],
    by_cols,
    time_col,
    if (is.null(time_override)) NULL else time_override[pot]
  )
  lo_vec <- rep(rb[[1L]], nrow(cand))
  hi_vec <- rep(rb[[2L]], nrow(cand))
  if (nrow(band_dt) > 0L) {
    # Last matching band wins, mirroring data.table update join semantics.
    rev_idx <- seq.int(nrow(band_dt), 1L)
    band_last <- band_dt[rev_idx]
    keep_b <- !duplicated(band_last[, band_keys, with = FALSE])
    band_last <- band_last[keep_b]
    m <- vctrs::vec_match(
      tibble::new_tibble(
        as.list(cand[, band_keys, with = FALSE]),
        nrow = nrow(cand)
      ),
      tibble::new_tibble(
        as.list(band_last[, band_keys, with = FALSE]),
        nrow = nrow(band_last)
      )
    )
    matched <- which(!is.na(m))
    if (length(matched) > 0L) {
      lo_vec[matched] <- band_last[["lo"]][m[matched]]
      hi_vec[matched] <- band_last[["hi"]][m[matched]]
    }
  }
  r_cand <- cand[["ratio"]]
  keep <- which(r_cand < lo_vec | r_cand > hi_vec)
  if (length(keep) == 0L) {
    return(NULL)
  }
  cand[keep]
}

.build_flagged_dt <- function(
  dt,
  row_idx,
  v_prev,
  v_now,
  rat,
  by_cols,
  time_col,
  time_override = NULL
) {
  out_list <- lapply(
    stats::setNames(by_cols, by_cols),
    function(nm) dt[[nm]][row_idx]
  )
  out_list[[time_col]] <- if (is.null(time_override)) {
    dt[[time_col]][row_idx]
  } else {
    time_override
  }
  out_list[["prev_value"]] <- v_prev
  out_list[["value"]] <- v_now
  out_list[["ratio"]] <- rat
  data.table::setDT(out_list)
}

# `dropouts` resolved to the columns whose time values make a series' panel:
# NULL when off, character(0) for the whole table.
.dropout_panel_by <- function(dropouts, by_cols) {
  if (isFALSE(dropouts)) {
    return(NULL)
  }
  if (isTRUE(dropouts)) {
    return(character(0))
  }
  if (!is.character(dropouts) || anyNA(dropouts) || length(dropouts) == 0) {
    cli::cli_abort(
      "{.arg dropouts} must be TRUE, FALSE or a character vector of columns."
    )
  }
  extra <- setdiff(dropouts, by_cols)
  if (length(extra) > 0) {
    cli::cli_abort(
      "{.arg dropouts} column{?s} {.field {extra}} not in {.arg .by}."
    )
  }
  unique(dropouts)
}

# Add the `allowlisted` column, TRUE for flags matching a documented break
# year (grouping columns plus time), FALSE otherwise. Flags are kept either
# way.
.mark_allowlisted <- function(flagged, allowlist, by_cols, time_col) {
  n_f <- nrow(flagged)
  if (is.null(allowlist) || n_f == 0L || nrow(allowlist) == 0L) {
    data.table::set(flagged, j = "allowlisted", value = rep(FALSE, n_f))
    return(flagged)
  }
  allow_keys <- c(by_cols, time_col)
  allow_vals <- vctrs::vec_in(
    tibble::new_tibble(
      as.list(flagged[, allow_keys, with = FALSE]),
      nrow = n_f
    ),
    tibble::new_tibble(
      unclass(allowlist)[allow_keys],
      nrow = nrow(allowlist)
    )
  )
  data.table::set(flagged, j = "allowlisted", value = allow_vals)
  flagged
}

# Select and rename the output columns into the reporting shape, ordered by
# series then time. Preserves column types on a zero-row result.
.shape_jump_flags <- function(
  flagged,
  by_cols,
  time_col,
  data,
  bands = NULL,
  allowlist = NULL
) {
  out_cols <- c(
    by_cols,
    time_col,
    "prev_value",
    "value",
    "ratio",
    "allowlisted"
  )
  result <- flagged[, out_cols, with = FALSE]
  data.table::setorderv(result, c(by_cols, time_col))
  out <- tibble::new_tibble(as.list(result), nrow = nrow(result))
  whep_carry_access(out, data, bands, allowlist)
}

# Report the flag counts (undocumented vs allowlisted) in the check_* idiom.
.report_series_jumps <- function(flags, ratio_bounds) {
  n <- nrow(flags)
  if (n == 0) {
    cli::cli_alert_success(
      "check_series_jumps: no jumps outside
      [{ratio_bounds[1]}, {ratio_bounds[2]}]."
    )
    return(invisible(NULL))
  }
  n_allow <- sum(flags$allowlisted)
  n_new <- n - n_allow
  cli::cli_alert_info(
    "check_series_jumps: {n} jump{?s} flagged
    ({n_new} undocumented, {n_allow} allowlisted)."
  )
  invisible(NULL)
}

.validate_by_cols <- function(.by, time_col) {
  if (is.null(.by)) {
    return(character(0))
  }
  if (!is.character(.by) || anyNA(.by)) {
    cli::cli_abort(
      "{.arg .by} must be {.val NULL} or a character vector without {.val NA}."
    )
  }
  by_cols <- unique(.by)
  if (time_col %in% by_cols) {
    cli::cli_abort(
      "{.arg .by} cannot include {.arg time_col} ({.field {time_col}})."
    )
  }
  by_cols
}

.validate_jumps_inputs <- function(
  data,
  value_col,
  time_col,
  by_cols,
  ratio_bounds,
  bands,
  min_value,
  allowlist,
  consecutive_only = TRUE,
  verbose = TRUE
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  .require_cols(data, c(by_cols, time_col, value_col), "data")
  if (!rlang::is_bool(consecutive_only)) {
    cli::cli_abort("{.arg consecutive_only} must be `TRUE` or `FALSE`.")
  }
  if (!rlang::is_bool(verbose)) {
    cli::cli_abort("{.arg verbose} must be `TRUE` or `FALSE`.")
  }
  if (
    !is.numeric(ratio_bounds) ||
      length(ratio_bounds) != 2 ||
      anyNA(ratio_bounds) ||
      any(ratio_bounds <= 0) ||
      ratio_bounds[1] >= ratio_bounds[2]
  ) {
    cli::cli_abort(
      "{.arg ratio_bounds} must be two positive numbers, low then high."
    )
  }
  .validate_tol(min_value, "min_value")
  if (!is.null(bands)) {
    .validate_bands(bands, by_cols)
  }
  if (!is.null(allowlist)) {
    if (!is.data.frame(allowlist)) {
      cli::cli_abort("{.arg allowlist} must be a data frame.")
    }
    .require_cols(allowlist, c(by_cols, time_col), "allowlist")
  }
}

.validate_bands <- function(bands, by_cols) {
  if (!is.data.frame(bands)) {
    cli::cli_abort("{.arg bands} must be a data frame.")
  }
  .require_cols(bands, c("lo", "hi"), "bands")
  band_keys <- setdiff(names(bands), c("lo", "hi"))
  extra <- band_keys[!band_keys %in% by_cols]
  if (length(extra) > 0) {
    cli::cli_abort(
      "{.arg bands} group column{?s} {.field {extra}} not in {.arg .by}."
    )
  }
  lo <- bands[["lo"]]
  hi <- bands[["hi"]]
  if (!is.numeric(lo) || !is.numeric(hi)) {
    cli::cli_abort(
      "{.arg bands} columns {.field lo} and {.field hi} must be numeric."
    )
  }
  if (
    nrow(bands) > 0L &&
      (anyNA(lo) ||
        anyNA(hi) ||
        any(!is.finite(lo)) ||
        any(!is.finite(hi)) ||
        any(lo <= 0) ||
        any(hi <= 0) ||
        any(lo >= hi))
  ) {
    cli::cli_abort(
      "{.arg bands} {.field lo} and {.field hi} must be finite positive numbers with {.code lo < hi}."
    )
  }
}
