# Offline stock-vintage footprint accounting diagnostic (whep#1094).
# Compares current year-t stock final-demand valuation against FIFO and moving
# weighted-average vintage stock pools without altering any default IO model,
# footprint engine, or conservation check behavior.

#' Diagnose stock-vintage footprint non-conservation
#'
#' @description
#' Quantifies how charging stored biomass at storage-year technology and
#' crediting withdrawals at withdrawal-year technology causes multi-year
#' footprint non-conservation across storable commodities, and audits the
#' incidence of negative stock final-demand entries and negative footprints
#' (`whep#1094`).
#'
#' In the current input-output convention (`.merge_stock_into_fd()` in
#' [build_io_model()]), domestic `stock_withdrawal` is subtracted from the
#' `stock_addition` final-demand column in the withdrawal year, giving a net
#' stock footprint of
#' `current_net_stock_fp = (stock_addition - stock_withdrawal) *`
#' `unit_intensity`. When technology or yield changes between storage and
#' withdrawal, the storage charge and withdrawal credit do not cancel.
#'
#' Under vintaged stock accounting (`method = "fifo"` or `"weighted_avg"`),
#' each storage addition enters a per-`(polity_code, item_cbs_code)` inventory
#' pool carrying its storage-year `unit_intensity`, and withdrawals release the
#' embodied intensity carried by that pool. For every series, the accounting
#' identity
#' `sum(vintaged_net_stock_fp) == closing_stock_fp - sum(opening_deficit_fp)`
#' holds to machine precision; for any closed storage-withdrawal cycle with
#' zero ending inventory and no pre-window opening deficit, cumulative
#' `vintaged_net_stock_fp` equals zero exactly whereas `current_net_stock_fp`
#' leaks
#' `sum(stock_withdrawal * (vintage_withdrawal_intensity - unit_intensity))`.
#'
#' When `other_fd` or `total_footprint_current` is supplied, the diagnostic
#' also reports the current-convention total footprint (`total_fp_current`,
#' production-year attribution including net stock final demand) alongside the
#' vintaged consumption-year footprint
#' `total_fp_vintaged = total_fp_current - vintaged_net_stock_fp` (deferring
#' stored biomass out of storage years and charging withdrawals to consumption
#' years at their storage-year intensity).
#'
#' @param stock_panel Data frame or tibble containing one row per
#'   `(polity_code, item_cbs_code, year)` with required columns:
#'   - `polity_code`: Character polity key (no `NA` or blank values).
#'   - `item_cbs_code`: Integer commodity code (no `NA`).
#'   - `year`: Integer calendar year (no `NA`).
#'   - `stock_addition`: Non-negative numeric stock addition quantity.
#'   - `stock_withdrawal`: Non-negative numeric stock withdrawal quantity.
#'   - `unit_intensity`: Non-negative numeric upstream environmental intensity
#'     per unit mass in `year` (for example harvested hectares per tonne).
#'
#'   Optional columns:
#'   - `other_fd`: Non-negative numeric non-stock final demand quantity (for
#'     example `food + other_uses`). When provided without
#'     `total_footprint_current`, sets
#'     `total_fp_current` to
#'     `(other_fd + stock_addition - stock_withdrawal) * unit_intensity`.
#'   - `total_footprint_current`: Finite numeric pre-computed current-convention
#'     total footprint (including current net stock final demand). Takes
#'     precedence over `other_fd` for `total_fp_current` when both are present.
#' @param method Vintage pool valuation rule. `"fifo"` (default) maintains an
#'   explicit first-in, first-out queue of `(quantity, unit_intensity)` lots
#'   from adding years. `"weighted_avg"` maintains a single moving
#'   weighted-average pool whose embodied intensity updates on each addition
#'   and releases at the current pool average on withdrawal.
#' @param initial_intensity Intensity assigned to opening-stock withdrawals
#'   that exceed tracked in-window additions (withdrawals drawn from stocks
#'   accumulated before the first observed year of a series). `"first_year"`
#'   (default) values them at the series' earliest observed `unit_intensity`.
#'   `"withdrawal_year"` values them at the withdrawal year's own
#'   `unit_intensity`, giving zero technology drift on pre-window stock so
#'   non-conservation isolates strictly observed intra-window cycles.
#'
#' @return A named list of four tibbles:
#'   - `series`: Per-`(polity_code, item_cbs_code, year)` accounting ledger
#'     sorted by `(polity_code, item_cbs_code, year)`, including current and
#'     vintaged net stock footprints, `stock_non_conservation`, tracked and
#'     opening-deficit withdrawals, closing stock quantity and embodied
#'     footprint, optional total footprints, and negative-FD indicators.
#'   - `by_item`: Per-`item_cbs_code` cumulative flows, non-conservation,
#'     exact `conservation_residual`, closing pool state, and negative-FD
#'     incidence.
#'   - `summary`: One-row overall summary with cumulative and peak annual
#'     non-conservation, `conservation_residual`, `is_closed_cycle`, and
#'     negative-FD counts.
#'   - `negative_fd`: Per-`year` census of rows, polities, items, quantities,
#'     and footprints where `stock_withdrawal > stock_addition`, where
#'     `other_fd + stock_addition - stock_withdrawal < 0`, and where
#'     `total_fp_current < 0`.
#'
#' @export
#'
#' @examples
#' panel <- tibble::tribble(
#'   ~polity_code,    ~item_cbs_code, ~year,
#'   ~stock_addition, ~stock_withdrawal, ~unit_intensity, ~other_fd,
#'   "ESP-1800-2025", 2511L,          2015L,
#'   10,              0,                 0.50,            90,
#'   "ESP-1800-2025", 2511L,          2016L,
#'   0,               10,                0.25,            110
#' )
#' diag_fifo <- diagnose_stock_vintage_footprint(panel, method = "fifo")
#' diag_fifo$summary[, c(
#'   "cum_current_net_stock_fp",
#'   "cum_vintaged_net_stock_fp",
#'   "cum_stock_non_conservation",
#'   "n_negative_stock_fd"
#' )]
# nolint start: object_length_linter.
diagnose_stock_vintage_footprint <- function(
  stock_panel,
  method = c("fifo", "weighted_avg"),
  initial_intensity = c("first_year", "withdrawal_year")
) {
  # nolint end
  method <- rlang::arg_match(method)
  initial_intensity <- rlang::arg_match(initial_intensity)
  .fsv_validate_panel(stock_panel)

  if (nrow(stock_panel) == 0L) {
    return(.fsv_empty_result(method, initial_intensity))
  }

  series <- .fsv_build_series_tbl(stock_panel, method, initial_intensity)
  by_item <- .fsv_build_by_item(series)
  summary <- .fsv_build_summary(series, method, initial_intensity)
  negative_fd <- .fsv_build_negative_fd(series)

  list(
    series = series,
    by_item = by_item,
    summary = summary,
    negative_fd = negative_fd
  )
}

# -- Boundary validation -------------------------------------------------------

.fsv_validate_panel <- function(stock_panel) {
  if (!is.data.frame(stock_panel)) {
    cli::cli_abort(
      "{.arg stock_panel} must be a data frame or tibble.",
      class = "whep_fsv_invalid_arg"
    )
  }

  req <- c(
    "polity_code",
    "item_cbs_code",
    "year",
    "stock_addition",
    "stock_withdrawal",
    "unit_intensity"
  )
  missing <- req[!rlang::has_name(stock_panel, req)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        paste0(
          "{cli::qty(length(missing))}Missing required column{?s} ",
          "in {.arg stock_panel}."
        ),
        "x" = "Not found: {.field {missing}}."
      ),
      class = "whep_fsv_missing_cols"
    )
  }

  pol <- stock_panel[["polity_code"]]
  if (!is.character(pol) || anyNA(pol) || any(!nzchar(trimws(pol)))) {
    cli::cli_abort(
      "Column {.field polity_code} must be non-empty character with no NA.",
      class = "whep_fsv_invalid_value"
    )
  }

  .fsv_validate_int_col(stock_panel, "item_cbs_code")
  .fsv_validate_int_col(stock_panel, "year")
  .fsv_validate_num_col(stock_panel, "stock_addition", non_neg = TRUE)
  .fsv_validate_num_col(stock_panel, "stock_withdrawal", non_neg = TRUE)
  .fsv_validate_num_col(stock_panel, "unit_intensity", non_neg = TRUE)

  if (rlang::has_name(stock_panel, "other_fd")) {
    .fsv_validate_num_col(stock_panel, "other_fd", non_neg = TRUE)
  }
  if (rlang::has_name(stock_panel, "total_footprint_current")) {
    .fsv_validate_num_col(
      stock_panel,
      "total_footprint_current",
      non_neg = FALSE
    )
  }

  if (nrow(stock_panel) > 1L) {
    key <- paste(
      pol,
      as.integer(stock_panel[["item_cbs_code"]]),
      as.integer(stock_panel[["year"]]),
      sep = "\r"
    )
    if (anyDuplicated(key) > 0L) {
      n_dup <- sum(duplicated(key))
      cli::cli_abort(
        c(
          "Duplicate keys in {.arg stock_panel}.",
          "x" = paste0(
            "{n_dup} duplicate {.field polity_code}/",
            "{.field item_cbs_code}/{.field year} row{?s}."
          )
        ),
        class = "whep_fsv_duplicate_key"
      )
    }
  }
  invisible(NULL)
}

.fsv_validate_int_col <- function(df, col) {
  vals <- df[[col]]
  bad <- !is.numeric(vals) ||
    anyNA(vals) ||
    any(!is.finite(vals)) ||
    any(vals != trunc(vals))
  if (bad) {
    cli::cli_abort(
      "Column {.field {col}} in {.arg stock_panel} must be finite integers.",
      class = "whep_fsv_invalid_value"
    )
  }
  invisible(NULL)
}

.fsv_validate_num_col <- function(df, col, non_neg = TRUE) {
  vals <- df[[col]]
  if (!is.numeric(vals) || anyNA(vals) || any(!is.finite(vals))) {
    cli::cli_abort(
      "Column {.field {col}} in {.arg stock_panel} must be finite numeric.",
      class = "whep_fsv_invalid_value"
    )
  }
  if (non_neg && any(vals < 0)) {
    cli::cli_abort(
      "Column {.field {col}} in {.arg stock_panel} must be non-negative.",
      class = "whep_fsv_invalid_value"
    )
  }
  invisible(NULL)
}

# -- Core vintage accounting ---------------------------------------------------

.fsv_build_series_tbl <- function(stock_panel, method, initial_intensity) {
  pol_raw <- as.character(stock_panel[["polity_code"]])
  itm_raw <- as.integer(stock_panel[["item_cbs_code"]])
  yr_raw <- as.integer(stock_panel[["year"]])

  ord <- order(pol_raw, itm_raw, yr_raw)
  pol <- pol_raw[ord]
  itm <- itm_raw[ord]
  yr <- yr_raw[ord]
  sa <- as.double(stock_panel[["stock_addition"]])[ord]
  sw <- as.double(stock_panel[["stock_withdrawal"]])[ord]
  u <- as.double(stock_panel[["unit_intensity"]])[ord]

  has_other <- rlang::has_name(stock_panel, "other_fd")
  has_tfp <- rlang::has_name(stock_panel, "total_footprint_current")
  other_fd <- if (has_other) as.double(stock_panel[["other_fd"]])[ord] else NULL
  tfp_in <- if (has_tfp) {
    as.double(stock_panel[["total_footprint_current"]])[ord]
  } else {
    NULL
  }

  n <- length(yr)
  bounds <- .fsv_series_bounds(pol, itm)
  runs <- .fsv_run_all_series(
    sa,
    sw,
    u,
    bounds$starts,
    bounds$ends,
    method,
    initial_intensity
  )

  net_qty <- sa - sw
  cur_net_fp <- net_qty * u
  vin_net_fp <- runs$add_fp - runs$wd_fp
  non_cons <- cur_net_fp - vin_net_fp
  vin_wd_u <- ifelse(sw > 0, runs$wd_fp / sw, NA_real_)

  net_fd_qty <- if (has_other) other_fd + net_qty else rep(NA_real_, n)
  tot_cur <- if (has_tfp) {
    tfp_in
  } else if (has_other) {
    other_fd * u + cur_net_fp
  } else {
    rep(NA_real_, n)
  }
  tot_vin <- if (has_tfp || has_other) {
    tot_cur - vin_net_fp
  } else {
    rep(NA_real_, n)
  }
  tot_diff <- if (has_tfp || has_other) {
    tot_vin - tot_cur
  } else {
    rep(NA_real_, n)
  }

  tibble::tibble(
    polity_code = pol,
    item_cbs_code = itm,
    year = yr,
    stock_addition = sa,
    stock_withdrawal = sw,
    net_stock_qty = net_qty,
    unit_intensity = u,
    vintage_withdrawal_intensity = vin_wd_u,
    current_net_stock_fp = cur_net_fp,
    vintaged_addition_fp = runs$add_fp,
    vintaged_withdrawal_fp = runs$wd_fp,
    vintaged_net_stock_fp = vin_net_fp,
    stock_non_conservation = non_cons,
    tracked_withdrawal_qty = runs$tracked_qty,
    opening_deficit_qty = runs$open_qty,
    opening_deficit_fp = runs$open_fp,
    closing_stock_qty = runs$close_qty,
    closing_stock_fp = runs$close_fp,
    net_fd_qty = net_fd_qty,
    total_fp_current = tot_cur,
    total_fp_vintaged = tot_vin,
    total_fp_diff = tot_diff,
    is_negative_stock_fd = sw > sa,
    is_negative_total_fd = !is.na(net_fd_qty) & net_fd_qty < 0,
    is_negative_total_fp = !is.na(tot_cur) & tot_cur < 0
  )
}

.fsv_series_bounds <- function(pol, itm) {
  n <- length(pol)
  if (n == 1L) {
    return(list(starts = 1L, ends = 1L))
  }
  is_new <- c(TRUE, pol[-1L] != pol[-n] | itm[-1L] != itm[-n])
  starts <- which(is_new)
  ends <- c(starts[-1L] - 1L, n)
  list(starts = starts, ends = ends)
}

.fsv_run_all_series <- function(
  sa,
  sw,
  u,
  starts,
  ends,
  method,
  initial_intensity
) {
  n <- length(sa)
  add_fp <- numeric(n)
  wd_fp <- numeric(n)
  tracked_qty <- numeric(n)
  open_qty <- numeric(n)
  open_fp <- numeric(n)
  close_qty <- numeric(n)
  close_fp <- numeric(n)

  runner <- if (method == "fifo") .fsv_run_fifo else .fsv_run_weighted_avg
  for (g in seq_along(starts)) {
    idx <- seq.int(starts[g], ends[g])
    res <- runner(sa[idx], sw[idx], u[idx], initial_intensity)
    add_fp[idx] <- res$add_fp
    wd_fp[idx] <- res$wd_fp
    tracked_qty[idx] <- res$tracked_qty
    open_qty[idx] <- res$open_qty
    open_fp[idx] <- res$open_fp
    close_qty[idx] <- res$close_qty
    close_fp[idx] <- res$close_fp
  }

  list(
    add_fp = add_fp,
    wd_fp = wd_fp,
    tracked_qty = tracked_qty,
    open_qty = open_qty,
    open_fp = open_fp,
    close_qty = close_qty,
    close_fp = close_fp
  )
}

.fsv_run_fifo <- function(sa, sw, u, initial_intensity) {
  n <- length(sa)
  u_first <- u[1L]
  use_first <- initial_intensity == "first_year"

  lot_qty <- numeric(n)
  lot_u <- numeric(n)
  head_idx <- 1L
  tail_idx <- 0L
  pool_qty <- 0
  pool_fp <- 0

  add_fp <- numeric(n)
  wd_fp <- numeric(n)
  tracked_qty <- numeric(n)
  open_qty <- numeric(n)
  open_fp <- numeric(n)
  close_qty <- numeric(n)
  close_fp <- numeric(n)

  for (k in seq_len(n)) {
    ak <- sa[k]
    wk <- sw[k]
    uk <- u[k]
    add_fp[k] <- ak * uk

    if (ak > 0) {
      tail_idx <- tail_idx + 1L
      lot_qty[tail_idx] <- ak
      lot_u[tail_idx] <- uk
      pool_qty <- pool_qty + ak
      pool_fp <- pool_fp + ak * uk
    }

    if (wk > 0) {
      rem <- wk
      qty_pool <- 0
      fp_pool <- 0
      while (rem > 0 && head_idx <= tail_idx) {
        avail <- lot_qty[head_idx]
        if (avail <= rem) {
          qty_pool <- qty_pool + avail
          fp_pool <- fp_pool + avail * lot_u[head_idx]
          rem <- rem - avail
          lot_qty[head_idx] <- 0
          head_idx <- head_idx + 1L
        } else {
          qty_pool <- qty_pool + rem
          fp_pool <- fp_pool + rem * lot_u[head_idx]
          lot_qty[head_idx] <- avail - rem
          rem <- 0
        }
      }
      if (head_idx > tail_idx) {
        pool_qty <- 0
        pool_fp <- 0
      } else {
        pool_qty <- max(pool_qty - qty_pool, 0)
        pool_fp <- max(pool_fp - fp_pool, 0)
      }
      u_open <- if (use_first) u_first else uk
      tracked_qty[k] <- qty_pool
      open_qty[k] <- rem
      open_fp[k] <- rem * u_open
      wd_fp[k] <- fp_pool + open_fp[k]
    }

    close_qty[k] <- pool_qty
    close_fp[k] <- pool_fp
  }

  list(
    add_fp = add_fp,
    wd_fp = wd_fp,
    tracked_qty = tracked_qty,
    open_qty = open_qty,
    open_fp = open_fp,
    close_qty = close_qty,
    close_fp = close_fp
  )
}

.fsv_run_weighted_avg <- function(sa, sw, u, initial_intensity) {
  n <- length(sa)
  u_first <- u[1L]
  use_first <- initial_intensity == "first_year"

  pool_qty <- 0
  pool_fp <- 0

  add_fp <- numeric(n)
  wd_fp <- numeric(n)
  tracked_qty <- numeric(n)
  open_qty <- numeric(n)
  open_fp <- numeric(n)
  close_qty <- numeric(n)
  close_fp <- numeric(n)

  for (k in seq_len(n)) {
    ak <- sa[k]
    wk <- sw[k]
    uk <- u[k]
    add_fp[k] <- ak * uk

    if (ak > 0) {
      pool_qty <- pool_qty + ak
      pool_fp <- pool_fp + ak * uk
    }

    if (wk > 0) {
      if (pool_qty > 0) {
        if (wk >= pool_qty) {
          qty_pool <- pool_qty
          fp_pool <- pool_fp
          rem <- wk - pool_qty
          pool_qty <- 0
          pool_fp <- 0
        } else {
          avg_u <- pool_fp / pool_qty
          qty_pool <- wk
          fp_pool <- wk * avg_u
          rem <- 0
          pool_qty <- pool_qty - wk
          pool_fp <- max(pool_fp - fp_pool, 0)
        }
      } else {
        qty_pool <- 0
        fp_pool <- 0
        rem <- wk
      }
      u_open <- if (use_first) u_first else uk
      tracked_qty[k] <- qty_pool
      open_qty[k] <- rem
      open_fp[k] <- rem * u_open
      wd_fp[k] <- fp_pool + open_fp[k]
    }

    close_qty[k] <- pool_qty
    close_fp[k] <- pool_fp
  }

  list(
    add_fp = add_fp,
    wd_fp = wd_fp,
    tracked_qty = tracked_qty,
    open_qty = open_qty,
    open_fp = open_fp,
    close_qty = close_qty,
    close_fp = close_fp
  )
}

# -- Summaries and censuses ----------------------------------------------------

.fsv_build_by_item <- function(series) {
  bounds <- .fsv_series_bounds(series$polity_code, series$item_cbs_code)
  is_end <- logical(nrow(series))
  is_end[bounds$ends] <- TRUE
  has_tot <- !all(is.na(series$total_fp_current))

  items <- sort(unique(series$item_cbs_code))
  idx_by_item <- split(seq_len(nrow(series)), series$item_cbs_code)

  rows <- lapply(items, function(it) {
    idx <- idx_by_item[[as.character(it)]]
    end_idx <- idx[is_end[idx]]
    n_r <- length(idx)
    cum_cur <- sum(series$current_net_stock_fp[idx])
    cum_vin <- sum(series$vintaged_net_stock_fp[idx])
    cum_nc <- sum(series$stock_non_conservation[idx])
    gross_nc <- sum(abs(series$stock_non_conservation[idx]))
    close_q <- sum(series$closing_stock_qty[end_idx])
    close_f <- sum(series$closing_stock_fp[end_idx])
    open_f <- sum(series$opening_deficit_fp[idx])
    tot_cur <- if (has_tot) sum(series$total_fp_current[idx]) else NA_real_
    tot_vin <- if (has_tot) sum(series$total_fp_vintaged[idx]) else NA_real_
    n_neg_s <- sum(series$is_negative_stock_fd[idx])
    n_neg_t <- if (has_tot) {
      sum(series$is_negative_total_fp[idx])
    } else {
      NA_integer_
    }

    tibble::tibble(
      item_cbs_code = as.integer(it),
      n_rows = as.integer(n_r),
      n_polities = as.integer(length(unique(series$polity_code[idx]))),
      n_years = as.integer(length(unique(series$year[idx]))),
      total_stock_addition = sum(series$stock_addition[idx]),
      total_stock_withdrawal = sum(series$stock_withdrawal[idx]),
      tracked_withdrawal_qty = sum(series$tracked_withdrawal_qty[idx]),
      opening_deficit_qty = sum(series$opening_deficit_qty[idx]),
      closing_stock_qty = close_q,
      closing_stock_fp = close_f,
      opening_deficit_fp = open_f,
      cum_current_net_stock_fp = cum_cur,
      cum_vintaged_net_stock_fp = cum_vin,
      cum_stock_non_conservation = cum_nc,
      gross_abs_non_conservation = gross_nc,
      conservation_residual = cum_vin - (close_f - open_f),
      cum_total_fp_current = tot_cur,
      cum_total_fp_vintaged = tot_vin,
      rel_non_conservation_fp = .fsv_safe_ratio(cum_nc, tot_cur),
      rel_gross_non_conservation = .fsv_safe_ratio(gross_nc, tot_cur),
      n_negative_stock_fd = as.integer(n_neg_s),
      share_negative_stock_fd = n_neg_s / n_r,
      n_negative_total_fp = as.integer(n_neg_t)
    )
  })

  dplyr::bind_rows(rows)
}

.fsv_build_summary <- function(series, method, initial_intensity) {
  bounds <- .fsv_series_bounds(series$polity_code, series$item_cbs_code)
  end_idx <- bounds$ends
  has_tot <- !all(is.na(series$total_fp_current))
  n_r <- nrow(series)

  close_q <- sum(series$closing_stock_qty[end_idx])
  close_f <- sum(series$closing_stock_fp[end_idx])
  open_q <- sum(series$opening_deficit_qty)
  open_f <- sum(series$opening_deficit_fp)
  cum_cur <- sum(series$current_net_stock_fp)
  cum_vin <- sum(series$vintaged_net_stock_fp)
  cum_nc <- sum(series$stock_non_conservation)
  gross_nc <- sum(abs(series$stock_non_conservation))
  tot_cur <- if (has_tot) sum(series$total_fp_current) else NA_real_
  tot_vin <- if (has_tot) sum(series$total_fp_vintaged) else NA_real_

  yr_nc <- as.numeric(rowsum(
    series$stock_non_conservation,
    group = series$year,
    reorder = TRUE
  ))
  max_ann_nc <- max(abs(yr_nc))

  if (has_tot) {
    yr_tot <- as.numeric(rowsum(
      series$total_fp_current,
      group = series$year,
      reorder = TRUE
    ))
    yr_diff <- as.numeric(rowsum(
      series$total_fp_diff,
      group = series$year,
      reorder = TRUE
    ))
    pos_yr <- yr_tot > 0
    max_ann_rel_nc <- if (any(pos_yr)) {
      max(abs(yr_nc[pos_yr]) / yr_tot[pos_yr])
    } else {
      NA_real_
    }
    max_ann_diff <- max(abs(yr_diff))
    max_ann_rel_diff <- if (any(pos_yr)) {
      max(abs(yr_diff[pos_yr]) / yr_tot[pos_yr])
    } else {
      NA_real_
    }
  } else {
    max_ann_rel_nc <- NA_real_
    max_ann_diff <- NA_real_
    max_ann_rel_diff <- NA_real_
  }

  n_neg_s <- sum(series$is_negative_stock_fd)
  n_neg_t <- if (has_tot) sum(series$is_negative_total_fp) else NA_integer_

  tibble::tibble(
    method = method,
    initial_intensity = initial_intensity,
    n_rows = as.integer(n_r),
    n_series = as.integer(length(end_idx)),
    n_polities = as.integer(length(unique(series$polity_code))),
    n_items = as.integer(length(unique(series$item_cbs_code))),
    year_min = min(series$year),
    year_max = max(series$year),
    total_stock_addition = sum(series$stock_addition),
    total_stock_withdrawal = sum(series$stock_withdrawal),
    tracked_withdrawal_qty = sum(series$tracked_withdrawal_qty),
    opening_deficit_qty = open_q,
    closing_stock_qty = close_q,
    closing_stock_fp = close_f,
    opening_deficit_fp = open_f,
    cum_current_net_stock_fp = cum_cur,
    cum_vintaged_net_stock_fp = cum_vin,
    cum_stock_non_conservation = cum_nc,
    gross_abs_non_conservation = gross_nc,
    max_abs_annual_non_cons = max_ann_nc,
    max_abs_annual_rel_non_cons = max_ann_rel_nc,
    max_abs_annual_total_diff = max_ann_diff,
    max_abs_annual_rel_diff = max_ann_rel_diff,
    conservation_residual = cum_vin - (close_f - open_f),
    is_closed_cycle = close_q <= 1e-12 && open_q <= 1e-12,
    cum_total_fp_current = tot_cur,
    cum_total_fp_vintaged = tot_vin,
    rel_non_conservation_fp = .fsv_safe_ratio(cum_nc, tot_cur),
    n_negative_stock_fd = as.integer(n_neg_s),
    share_negative_stock_fd = n_neg_s / n_r,
    n_negative_total_fp = as.integer(n_neg_t)
  )
}

.fsv_build_negative_fd <- function(series) {
  has_other <- !all(is.na(series$net_fd_qty))
  has_tot <- !all(is.na(series$total_fp_current))
  yrs <- sort(unique(series$year))
  idx_by_yr <- split(seq_len(nrow(series)), series$year)

  rows <- lapply(yrs, function(y) {
    idx <- idx_by_yr[[as.character(y)]]
    n_r <- length(idx)
    neg_s <- idx[series$is_negative_stock_fd[idx]]
    neg_t <- if (has_tot) idx[series$is_negative_total_fp[idx]] else integer(0L)
    n_neg_fd <- if (has_other) {
      sum(series$is_negative_total_fd[idx])
    } else {
      NA_integer_
    }

    tibble::tibble(
      year = as.integer(y),
      n_rows = as.integer(n_r),
      n_negative_stock_fd = as.integer(length(neg_s)),
      share_negative_stock_fd = length(neg_s) / n_r,
      n_polities_neg_stock_fd = as.integer(length(unique(
        series$polity_code[neg_s]
      ))),
      n_items_neg_stock_fd = as.integer(length(unique(
        series$item_cbs_code[neg_s]
      ))),
      total_neg_stock_qty = sum(
        series$stock_withdrawal[neg_s] - series$stock_addition[neg_s]
      ),
      total_neg_stock_fp = sum(series$current_net_stock_fp[neg_s]),
      n_negative_total_fd = as.integer(n_neg_fd),
      n_negative_total_fp = if (has_tot) {
        as.integer(length(neg_t))
      } else {
        NA_integer_
      },
      n_polities_neg_total_fp = if (has_tot) {
        as.integer(length(unique(series$polity_code[neg_t])))
      } else {
        NA_integer_
      },
      n_items_neg_total_fp = if (has_tot) {
        as.integer(length(unique(series$item_cbs_code[neg_t])))
      } else {
        NA_integer_
      },
      total_neg_total_fp = if (has_tot) {
        sum(series$total_fp_current[neg_t])
      } else {
        NA_real_
      }
    )
  })

  dplyr::bind_rows(rows)
}

.fsv_safe_ratio <- function(num, den) {
  if (is.na(num) || is.na(den) || den <= 0) {
    return(NA_real_)
  }
  num / den
}

# -- Empty typed prototypes ----------------------------------------------------

.fsv_empty_result <- function(method, initial_intensity) {
  list(
    series = tibble::tibble(
      polity_code = character(),
      item_cbs_code = integer(),
      year = integer(),
      stock_addition = double(),
      stock_withdrawal = double(),
      net_stock_qty = double(),
      unit_intensity = double(),
      vintage_withdrawal_intensity = double(),
      current_net_stock_fp = double(),
      vintaged_addition_fp = double(),
      vintaged_withdrawal_fp = double(),
      vintaged_net_stock_fp = double(),
      stock_non_conservation = double(),
      tracked_withdrawal_qty = double(),
      opening_deficit_qty = double(),
      opening_deficit_fp = double(),
      closing_stock_qty = double(),
      closing_stock_fp = double(),
      net_fd_qty = double(),
      total_fp_current = double(),
      total_fp_vintaged = double(),
      total_fp_diff = double(),
      is_negative_stock_fd = logical(),
      is_negative_total_fd = logical(),
      is_negative_total_fp = logical()
    ),
    by_item = tibble::tibble(
      item_cbs_code = integer(),
      n_rows = integer(),
      n_polities = integer(),
      n_years = integer(),
      total_stock_addition = double(),
      total_stock_withdrawal = double(),
      tracked_withdrawal_qty = double(),
      opening_deficit_qty = double(),
      closing_stock_qty = double(),
      closing_stock_fp = double(),
      opening_deficit_fp = double(),
      cum_current_net_stock_fp = double(),
      cum_vintaged_net_stock_fp = double(),
      cum_stock_non_conservation = double(),
      gross_abs_non_conservation = double(),
      conservation_residual = double(),
      cum_total_fp_current = double(),
      cum_total_fp_vintaged = double(),
      rel_non_conservation_fp = double(),
      rel_gross_non_conservation = double(),
      n_negative_stock_fd = integer(),
      share_negative_stock_fd = double(),
      n_negative_total_fp = integer()
    ),
    summary = tibble::tibble(
      method = method,
      initial_intensity = initial_intensity,
      n_rows = 0L,
      n_series = 0L,
      n_polities = 0L,
      n_items = 0L,
      year_min = NA_integer_,
      year_max = NA_integer_,
      total_stock_addition = 0,
      total_stock_withdrawal = 0,
      tracked_withdrawal_qty = 0,
      opening_deficit_qty = 0,
      closing_stock_qty = 0,
      closing_stock_fp = 0,
      opening_deficit_fp = 0,
      cum_current_net_stock_fp = 0,
      cum_vintaged_net_stock_fp = 0,
      cum_stock_non_conservation = 0,
      gross_abs_non_conservation = 0,
      max_abs_annual_non_cons = NA_real_,
      max_abs_annual_rel_non_cons = NA_real_,
      max_abs_annual_total_diff = NA_real_,
      max_abs_annual_rel_diff = NA_real_,
      conservation_residual = 0,
      is_closed_cycle = TRUE,
      cum_total_fp_current = NA_real_,
      cum_total_fp_vintaged = NA_real_,
      rel_non_conservation_fp = NA_real_,
      n_negative_stock_fd = 0L,
      share_negative_stock_fd = NA_real_,
      n_negative_total_fp = NA_integer_
    ),
    negative_fd = tibble::tibble(
      year = integer(),
      n_rows = integer(),
      n_negative_stock_fd = integer(),
      share_negative_stock_fd = double(),
      n_polities_neg_stock_fd = integer(),
      n_items_neg_stock_fd = integer(),
      total_neg_stock_qty = double(),
      total_neg_stock_fp = double(),
      n_negative_total_fd = integer(),
      n_negative_total_fp = integer(),
      n_polities_neg_total_fp = integer(),
      n_items_neg_total_fp = integer(),
      total_neg_total_fp = double()
    )
  )
}
