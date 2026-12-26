# Boundary-1 FAOSTAT area reporting windows (whep#884, whep#680).
#
# Tracks the years each FAOSTAT `area_code` is covered by the upstream
# `faostat_area_polity_map.csv` spans embedded in `polity_area_crosswalk`.
# Used at ingest (`.aggregate_to_polities()`) to warn about off-window source
# rows, at CBS trade recovery (`.cbs_trade_recovery_rows()`) to guard against
# creating off-window keys, and in livestock stock tail pruning
# (`.drop_unreported_stock_tail()`).

# One row per reporting area, widest window across that area's polity periods,
# so an area whose polity changes mid-series keeps one window rather than one
# per period.
.area_reporting_windows <- function() {
  empty <- data.table::data.table(
    area_code = integer(0),
    window_start = integer(0),
    window_end = integer(0)
  )
  crosswalk <- .polity_crosswalk(include_unmapped = FALSE)
  needed <- c("area_code", "map_year_start", "map_year_end")
  if (!all(needed %in% names(crosswalk))) {
    return(empty)
  }
  valid <- crosswalk[
    is.finite(area_code) & is.finite(map_year_start) & is.finite(map_year_end)
  ]
  if (nrow(valid) == 0L) {
    return(empty)
  }
  valid[,
    .(
      window_start = as.integer(min(map_year_start)),
      window_end = as.integer(max(map_year_end))
    ),
    by = .(area_code = as.integer(area_code))
  ]
}

# `(area_code, year)` pairs covered by a recorded FAOSTAT reporting window.
.reported_bucket_years <- function(years) {
  empty <- data.table::data.table(
    area_code = integer(0),
    year = integer(0)
  )
  if (length(years) == 0L) {
    return(empty)
  }
  yr_int <- .pw_to_int(years, "years")
  yr_uniq <- unique(yr_int[!is.na(yr_int)])
  windows <- .area_reporting_windows()
  if (nrow(windows) == 0L || length(yr_uniq) == 0L) {
    return(empty)
  }
  grid <- data.table::CJ(
    area_code = windows$area_code,
    year = yr_uniq
  )
  grid <- merge(grid, windows, by = "area_code")
  grid[
    year >= window_start & year <= window_end,
    .(area_code = as.integer(area_code), year = as.integer(year))
  ]
}

# `(area_code, year)` pairs outside the recorded FAOSTAT reporting windows.
# These source-coverage bounds do not define a polity's territorial validity
# (whep#884, whep#1633).
.off_window_area_keys <- function(dt) {
  if (!is.data.frame(dt)) {
    cli::cli_abort("{.arg dt} must be a data frame.")
  }
  empty <- data.table::data.table(
    area_code = integer(0),
    year = integer(0),
    rows = integer(0),
    window_start = integer(0),
    window_end = integer(0)
  )
  if (!all(c("area_code", "year") %in% names(dt)) || nrow(dt) == 0L) {
    return(whep_carry_access(empty, dt))
  }
  area_vals <- .pw_to_int(.subset2(dt, "area_code"), "area_code")
  year_vals <- .pw_to_int(.subset2(dt, "year"), "year")
  keep <- !is.na(area_vals) & !is.na(year_vals)
  if (!any(keep)) {
    return(whep_carry_access(empty, dt))
  }
  observed <- data.table::data.table(
    area_code = area_vals[keep],
    year = year_vals[keep]
  )[, .(rows = .N), by = .(area_code, year)]
  windows <- .area_reporting_windows()
  if (nrow(windows) == 0L) {
    return(whep_carry_access(empty, dt))
  }
  off <- merge(observed, windows, by = "area_code")
  off <- off[year < window_start | year > window_end]
  if (nrow(off) == 0L) {
    return(whep_carry_access(empty, dt))
  }
  out <- off[
    !.reported_bucket_years(sort(unique(off$year))),
    on = c("area_code", "year")
  ]
  whep_carry_access(out, dt)
}

# One row per off-window area, for a warning or abort message.
.off_window_area_years <- function(dt) {
  off <- .off_window_area_keys(dt)
  if (nrow(off) == 0L) {
    out <- off[, .(
      area_code,
      window_start,
      window_end,
      year_min = year,
      year_max = year,
      years = rows,
      rows
    )]
    return(whep_carry_access(out, dt))
  }
  out <- off[,
    .(
      year_min = min(year),
      year_max = max(year),
      years = data.table::uniqueN(year),
      rows = sum(rows)
    ),
    by = .(area_code, window_start, window_end)
  ][order(-rows)]
  whep_carry_access(out, dt)
}

# Report source-window discrepancies at ingest. Territorial validity and
# downstream key availability require separate evidence.
.warn_off_window_area_years <- function(dt, source_label = NULL) {
  if (
    !is.null(source_label) &&
      (!rlang::is_string(source_label) || !nzchar(source_label))
  ) {
    cli::cli_abort(
      "{.arg source_label} must be a single non-empty string or {.val NULL}."
    )
  }
  if (!isTRUE(getOption("whep.warn_area_vintage", TRUE))) {
    return(invisible(NULL))
  }
  off <- .off_window_area_years(dt)
  if (nrow(off) == 0L) {
    return(invisible(off))
  }
  where <- if (is.null(source_label)) "this source" else source_label
  where_esc <- .pw_escape_cli(where)
  bullets <- stats::setNames(
    sprintf(
      "Area %d: FAOSTAT window %d-%d; %s has %d-%d (%d row%s)",
      off$area_code,
      off$window_start,
      off$window_end,
      where_esc,
      off$year_min,
      off$year_max,
      off$rows,
      dplyr::if_else(off$rows == 1L, "", "s")
    ),
    rep("*", nrow(off))
  )
  n_off <- nrow(off)
  cli::cli_warn(c(
    "!" = "{n_off} reporting area{?s} in {where} {cli::qty(n_off)}carr{?ies/y}
           rows outside the recorded FAOSTAT reporting window.",
    bullets,
    "i" = "This check does not establish territorial validity, a different
           reporting {.field area_code}, or whether those rows can join a CBS.
           Check source territory and CBS keys separately (whep#884).",
    "i" = "Silence with {.code options(whep.warn_area_vintage = FALSE)}."
  ))
  invisible(off)
}

# Preserve the CBS recovery policy restricting new keys to recorded reporting
# windows. This guard does not establish source-independent territorial
# validity or identify a different reporting unit (whep#884, whep#1633).
.abort_if_off_window_areas <- function(dt, what = "row") {
  if (!rlang::is_string(what) || !nzchar(what)) {
    cli::cli_abort("{.arg what} must be a single non-empty string.")
  }
  off <- .off_window_area_years(dt)
  if (nrow(off) == 0L) {
    return(invisible(dt))
  }
  areas <- paste(off$area_code, collapse = ", ")
  n_rows <- sum(off$rows)
  cli::cli_abort(
    c(
      "{n_rows} {what}{cli::qty(n_rows)}{?s} would be created outside the
       recorded FAOSTAT reporting window for {nrow(off)} reporting area{?s}.",
      "x" = "{cli::qty(nrow(off))}Area{?s} {areas}.",
      "i" = "CBS row recovery is restricted to the recorded FAOSTAT reporting
             window (whep#884). Verify source territory and CBS key coverage
             separately."
    ),
    class = "whep_error_off_window_area_year"
  )
}

.pw_to_int <- function(x, col) {
  if (is.integer(x)) {
    return(x)
  }
  if (is.logical(x) && all(is.na(x))) {
    return(rep.int(NA_integer_, length(x)))
  }
  if (!is.numeric(x)) {
    cli::cli_abort(
      "Column {.field {col}} must be numeric, not {.cls {class(x)}}."
    )
  }
  out <- rep.int(NA_integer_, length(x))
  ok <- is.finite(x) & abs(x) <= .Machine$integer.max & x == trunc(x)
  out[ok] <- as.integer(x[ok])
  out
}

.pw_escape_cli <- function(x) {
  x <- gsub("{", "{{", x, fixed = TRUE)
  gsub("}", "}}", x, fixed = TRUE)
}
