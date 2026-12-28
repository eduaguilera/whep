# Data-quality checking and cleaning for FAOSTAT-derived outputs.
#
# These helpers are applied *after* the v1 pipeline has run, adding a
# `qc_flag` column that records detected anomalies and optionally
# smoothing carry-forward tails.

# -- Constants -----------------------------------------------------------------

# Items that are known fodder/forage, affected by the 1984-85 EU reclassification
.fodder_items <- c(
  "Forage and silage, sorghum",
  "Forage and silage, rye grass",
  "Forage products",
  "Turnips for fodder",
  "Vegetables and roots fodder",
  "Mixed Grasses and Legumes",
  "Fodder vegetables and roots"
)

# -- Public QC helpers ---------------------------------------------------------

#' Flag carry-forwards and spikes in a single grouped pass
#'
#' Detects constant-value streaks of `min_run` or more consecutive final years
#' ending at `max(year)` and year-on-year jumps exceeding `spike_ratio` where
#' both adjacent values exceed `spike_min`, in a single sort and pass.
#'
#' @param df A tibble or data.table with `time_col`, `value_col`, and `by`.
#' @param by Character vector of grouping columns.
#' @param min_run Minimum number of identical consecutive final years to flag
#'   (default 3).
#' @param spike_ratio Threshold ratio for year-on-year spikes (default 10).
#' @param spike_min Both adjacent values must exceed this to flag (default 1000).
#' @param value_col Name of the value column (default `"value"`).
#' @param time_col Name of the time column (default `"year"`).
#' @noRd
.flag_cf_and_spikes <- function(
  df,
  by,
  min_run = 3L,
  spike_ratio = 10,
  spike_min = 1000,
  value_col = "value",
  time_col = "year"
) {
  force(df)
  cli::cli_progress_step("Flagging carry-forwards and spikes")
  df <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    data.table::as.data.table(df)
  }
  data.table::setkeyv(df, c(by, time_col))

  nn <- nrow(df)
  if (nn == 0L) {
    data.table::set(df, j = "qc_carry_forward", value = logical())
    data.table::set(df, j = "qc_spike", value = logical())
    return(df)
  }
  val <- df[[value_col]]
  grp <- data.table::rleidv(df, cols = by)

  # -- Carry-forward: detect constant tails >= min_run --
  # Get last value per group
  grp_boundary <- c(diff(grp) != 0L, TRUE)
  grp_end_idx <- which(grp_boundary)
  last_val <- val[grp_end_idx][grp]

  # differs[i] = 1 if val[i] != last_val (or NA), 0 otherwise
  differs <- as.integer(is.na(val) | is.na(last_val) | val != last_val)

  # Reverse cumsum within groups: count mismatches from i to end
  # Using nafill trick: set group starts to 0, reverse-cumsum
  rev_idx <- seq.int(nn, 1L, by = -1L)
  rev_differs <- differs[rev_idx]
  rev_grp <- grp[rev_idx]
  # Reset cumsum at group boundaries (in reversed order)
  rev_cs <- cumsum(rev_differs)
  # Subtract cumsum at each group start to get within-group cumsum
  rev_grp_start <- c(TRUE, diff(rev_grp) != 0L)
  # Offset per group: cumsum just before each group started
  offset <- rev_cs - rev_differs
  offset[rev_grp_start] <- rev_cs[rev_grp_start] - rev_differs[rev_grp_start]
  grp_offset <- integer(nn)
  grp_offset[rev_grp_start] <- offset[rev_grp_start]
  grp_offset <- cummax(grp_offset)
  from_end_rev <- rev_cs - grp_offset
  from_end <- integer(nn)
  from_end[rev_idx] <- from_end_rev

  # Tail length per group: count of rows where from_end == 0
  is_tail <- from_end == 0L
  # Count tail per group using group-end sums
  tail_counts <- tabulate(grp[is_tail], nbins = length(grp_end_idx))
  run_len <- tail_counts[grp]

  cf <- is_tail &
    run_len >= min_run &
    val != 0 &
    !is.na(val)
  data.table::set(df, j = "qc_carry_forward", value = cf)

  # -- Spike: year-on-year ratio beyond threshold --
  prev <- c(NA_real_, val[-nn])
  first_of_grp <- c(TRUE, diff(grp) != 0L)
  prev[first_of_grp] <- NA_real_
  ratio <- val / prev
  sp <- !is.na(ratio) &
    is.finite(ratio) &
    (abs(ratio) > spike_ratio |
      abs(ratio) < 1 / spike_ratio) &
    val > spike_min &
    prev > spike_min
  data.table::set(df, j = "qc_spike", value = sp)
  df
}

#' Flag the 1984-85 fodder reporting discontinuity
#'
#' Several European countries changed fodder/forage reporting around 1985,
#' causing impossible jumps.  This flags the break-point rows for known
#' fodder items.
#'
#' @param df A tibble with columns `year`, `item_prod` (or `item_cbs`),
#'   `value`, and id columns.
#' @param item_col Name of the item column to match against `.fodder_items`.
#' @param value_col Name of the value column.
#'
#' @returns The input tibble with a logical column `qc_fodder_break`.
#' @keywords internal
#' @noRd
.flag_fodder_break <- function(
  df,
  item_col = "item_prod",
  value_col = "value"
) {
  force(df)
  cli::cli_progress_step("Flagging fodder break")
  dt <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    data.table::as.data.table(df)
  }
  if (nrow(dt) == 0L) {
    data.table::set(dt, j = "qc_fodder_break", value = logical())
    return(dt)
  }
  flag <- dt[[item_col]] %in%
    .fodder_items &
    dt[["year"]] %in% c(1984L, 1985L)
  data.table::set(dt, j = "qc_fodder_break", value = flag)
  dt
}

#' Combine individual QC flags into a single semi-colon-separated string
#'
#' @param df A tibble that may contain `qc_carry_forward`, `qc_spike`,
#'   `qc_fodder_break` columns.
#'
#' @returns The input tibble with a character column `qc_flag` and the
#'   individual boolean columns removed.
#' @keywords internal
#' @noRd
.collapse_qc_flags <- function(df) {
  force(df)
  cli::cli_progress_step("Collapsing QC flags")
  flag_cols <- intersect(
    c("qc_carry_forward", "qc_spike", "qc_fodder_break"),
    names(df)
  )

  dt <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    data.table::as.data.table(df)
  }

  if (length(flag_cols) == 0) {
    data.table::set(dt, j = "qc_flag", value = rep(NA_character_, nrow(dt)))
    return(dt)
  }

  # Build the label map
  labels <- c(
    qc_carry_forward = "carry_forward",
    qc_spike = "spike",
    qc_fodder_break = "fodder_break"
  )

  n_cols <- length(flag_cols)
  mask <- integer(nrow(dt))
  for (j in seq_len(n_cols)) {
    x <- dt[[flag_cols[[j]]]]
    mask <- mask + as.integer(!is.na(x) & x) * bitwShiftL(1L, j - 1L)
  }
  lut <- c(
    NA_character_,
    vapply(
      seq_len(bitwShiftL(1L, n_cols) - 1L),
      function(m) {
        on <- vapply(
          seq_len(n_cols),
          function(j) bitwAnd(m, bitwShiftL(1L, j - 1L)) != 0L,
          logical(1L)
        )
        paste(labels[flag_cols[on]], collapse = ";")
      },
      character(1L)
    )
  )
  qc_flag <- lut[mask + 1L]

  dt[, qc_flag := qc_flag]
  data.table::set(dt, j = flag_cols, value = NULL)
  dt
}

#' Smooth carry-forward tails with a simple linear trend
#'
#' For each flagged carry-forward run, replaces the constant tail with a
#' linear extrapolation from the last `anchor_years` of non-flagged data.
#' This is only applied when `smooth = TRUE` in the v2 pipeline.
#'
#' @param df A tibble with `year`, `value`, and boolean
#'   `qc_carry_forward`.
#' @param by Character vector of grouping columns.
#' @param anchor_years Number of non-flagged years to use for the linear
#'   trend (default 5).
#' @param value_col Name of the value column (default `"value"`).
#' @param time_col Name of the time column (default `"year"`).
#'
#' @returns The input tibble with carry-forward values replaced.
#' @keywords internal
#' @noRd
.smooth_carry_forward <- function(
  df,
  by,
  anchor_years = 5L,
  value_col = "value",
  time_col = "year"
) {
  dt <- if (data.table::is.data.table(df)) {
    data.table::copy(df)
  } else {
    data.table::as.data.table(df)
  }
  data.table::setorderv(dt, c(by, time_col))

  # Step 1: compute anchor flags
  dt[,
    c(
      ".val",
      ".time",
      ".is_cf",
      ".anchor",
      ".n_anchor",
      ".anchor_start",
      ".use_anchor"
    ) := {
      val <- get(value_col)
      time <- get(time_col)
      is_cf <- !is.na(qc_carry_forward) & qc_carry_forward
      anchor <- !is_cf & is.finite(val) & is.finite(time)
      n_anchor <- cumsum(anchor)
      n_max <- if (any(anchor)) max(n_anchor[anchor]) else 0L
      anchor_start <- max(0L, n_max - anchor_years + 1L)
      use_anchor <- anchor & n_anchor >= anchor_start
      list(val, time, is_cf, anchor, n_anchor, anchor_start, use_anchor)
    },
    by = by
  ]

  # Step 2: fit linear model on anchor points and compute smoothed values
  dt[,
    c(".slope", ".intercept", ".smoothed") := {
      ax <- .time[.use_anchor]
      ay <- .val[.use_anchor]
      ok <- is.finite(ax) & is.finite(ay)
      ax <- ax[ok]
      ay <- ay[ok]
      if (length(unique(ax)) >= 2L) {
        fit <- stats::coef(stats::lm(ay ~ ax))
        slope <- fit[2]
        intercept <- fit[1]
        smoothed <- pmax(intercept + slope * .time, 0)
      } else if (length(ax) >= 1L) {
        slope <- 0
        intercept <- mean(ay)
        smoothed <- pmax(intercept + slope * .time, 0)
      } else {
        # No anchor points (e.g. a fully-constant series where every row
        # is flagged carry-forward): leave the series unchanged instead of
        # producing NaN from mean(numeric(0)).
        slope <- NA_real_
        intercept <- NA_real_
        smoothed <- .val
      }
      list(slope, intercept, smoothed)
    },
    by = by
  ]

  # Step 3: replace carry-forward values with smoothed values
  dt[, (value_col) := data.table::fifelse(.is_cf, .smoothed, .val)]

  # Remove only internal scratch columns (preserve any dot-prefixed caller cols)
  tmp_cols <- intersect(
    c(
      ".val",
      ".time",
      ".is_cf",
      ".anchor",
      ".n_anchor",
      ".anchor_start",
      ".use_anchor",
      ".slope",
      ".intercept",
      ".smoothed"
    ),
    names(dt)
  )
  if (length(tmp_cols) > 0L) {
    data.table::set(dt, j = tmp_cols, value = NULL)
  }

  dt
}

# -- Print summary -------------------------------------------------------------

#' Print a short QC summary to the console
#'
#' @param df A tibble with a `qc_flag` column.
#' @param label A label for the dataset (e.g. "Primary Production").
#' @keywords internal
#' @noRd
.qc_summary <- function(df, label = "dataset") {
  if (!"qc_flag" %in% names(df)) {
    cli::cli_alert_info("{label}: no qc_flag column found")
    return(invisible(NULL))
  }
  n_total <- nrow(df)
  n_flagged <- sum(!is.na(df$qc_flag))
  pct <- if (n_total == 0L) 0 else round(100 * n_flagged / n_total, 2)

  cli::cli_h2("QC summary: {label}")
  cli::cli_text("Total rows: {n_total}")
  cli::cli_text("Flagged:    {n_flagged} ({pct}%)")

  if (n_flagged > 0) {
    # Break down by flag type
    flags <- df$qc_flag[!is.na(df$qc_flag)]
    all_tags <- unlist(strsplit(flags, ";"))
    tag_counts <- sort(table(all_tags), decreasing = TRUE)
    for (nm in names(tag_counts)) {
      cli::cli_text("  {nm}: {tag_counts[[nm]]}")
    }
  }
  invisible(NULL)
}
