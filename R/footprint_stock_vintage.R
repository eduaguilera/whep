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
  prep <- .fsv_validate_panel(stock_panel)

  if (nrow(stock_panel) == 0L) {
    res <- .fsv_empty_result(method, initial_intensity)
    return(lapply(res, whep_carry_access, stock_panel))
  }

  built <- .fsv_build_series_tbl(stock_panel, prep, method, initial_intensity)
  series <- whep_carry_access(built$series, stock_panel)
  by_item <- whep_carry_access(.fsv_build_by_item(built), stock_panel)
  summary <- whep_carry_access(
    .fsv_build_summary(built, method, initial_intensity),
    stock_panel
  )
  negative_fd <- whep_carry_access(.fsv_build_negative_fd(built), stock_panel)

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
  if (!is.character(pol) || anyNA(pol)) {
    cli::cli_abort(
      "Column {.field polity_code} must be non-empty character with no NA.",
      class = "whep_fsv_invalid_value"
    )
  }
  u_pol <- unique(pol)
  if (length(u_pol) > 0L && any(!nzchar(trimws(u_pol)))) {
    cli::cli_abort(
      "Column {.field polity_code} must be non-empty character with no NA.",
      class = "whep_fsv_invalid_value"
    )
  }

  itm_raw <- .fsv_validate_int_col(stock_panel, "item_cbs_code")
  yr_raw <- .fsv_validate_int_col(stock_panel, "year")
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

  n <- nrow(stock_panel)
  if (n == 0L) {
    return(NULL)
  }

  u_pol_sorted <- sort(u_pol)
  pol_rank <- match(pol, u_pol_sorted)
  ord <- order(pol_rank, itm_raw, yr_raw, method = "radix")
  pol_r <- pol_rank[ord]
  itm_s <- itm_raw[ord]
  yr_s <- yr_raw[ord]

  if (n > 1L) {
    is_dup <- pol_r[-1L] == pol_r[-n] &
      itm_s[-1L] == itm_s[-n] &
      yr_s[-1L] == yr_s[-n]
    if (any(is_dup)) {
      n_dup <- sum(is_dup)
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

  list(
    ord = ord,
    is_sorted = FALSE,
    u_pol = u_pol_sorted,
    pol_r = pol_r,
    itm = itm_s,
    yr = yr_s
  )
}

.fsv_validate_int_col <- function(df, col) {
  vals <- df[[col]]
  if (is.integer(vals)) {
    if (anyNA(vals)) {
      cli::cli_abort(
        "Column {.field {col}} in {.arg stock_panel} must be finite integers.",
        class = "whep_fsv_invalid_value"
      )
    }
    return(vals)
  }
  bad <- !is.numeric(vals) ||
    anyNA(vals) ||
    any(!is.finite(vals)) ||
    any(vals != trunc(vals)) ||
    any(abs(vals) > .Machine$integer.max)
  if (bad) {
    cli::cli_abort(
      "Column {.field {col}} in {.arg stock_panel} must be finite integers.",
      class = "whep_fsv_invalid_value"
    )
  }
  as.integer(vals)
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

.fsv_build_series_tbl <- function(
  stock_panel,
  prep,
  method,
  initial_intensity
) {
  is_sorted <- prep$is_sorted
  ord <- prep$ord
  pol_r <- prep$pol_r
  pol <- prep$u_pol[pol_r]
  itm <- prep$itm
  yr <- prep$yr

  sa <- as.double(stock_panel[["stock_addition"]])
  sw <- as.double(stock_panel[["stock_withdrawal"]])
  u <- as.double(stock_panel[["unit_intensity"]])
  if (!is_sorted) {
    sa <- sa[ord]
    sw <- sw[ord]
    u <- u[ord]
  }

  has_other <- rlang::has_name(stock_panel, "other_fd")
  has_tfp <- rlang::has_name(stock_panel, "total_footprint_current")
  other_fd <- if (has_other) {
    v <- as.double(stock_panel[["other_fd"]])
    if (is_sorted) v else v[ord]
  } else {
    NULL
  }
  tfp_in <- if (has_tfp) {
    v <- as.double(stock_panel[["total_footprint_current"]])
    if (is_sorted) v else v[ord]
  } else {
    NULL
  }

  n <- length(yr)
  bounds <- .fsv_series_bounds(pol_r, itm)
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
  vin_wd_u <- rep(NA_real_, n)
  pos_sw <- sw > 0
  if (any(pos_sw)) {
    vin_wd_u[pos_sw] <- runs$wd_fp[pos_sw] / sw[pos_sw]
  }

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

  series <- tibble::new_tibble(
    list(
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
    ),
    nrow = n
  )

  items <- sort(unique(itm))
  yrs <- sort(unique(yr))
  list(
    series = series,
    bounds = bounds,
    pol_r = pol_r,
    n_polities = length(prep$u_pol),
    items = items,
    it_idx = match(itm, items),
    yrs = yrs,
    yr_idx = match(yr, yrs),
    has_other = has_other,
    has_tot = has_tfp || has_other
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
  if (identical(method, "fifo")) {
    return(.fsv_run_fifo_vec(sa, sw, u, starts, ends, initial_intensity))
  }
  .fsv_run_wavg_vec(sa, sw, u, starts, ends, initial_intensity)
}

.fsv_run_fifo_vec <- function(sa, sw, u, starts, ends, initial_intensity) {
  n <- length(sa)
  g_n <- length(starts)
  lens <- ends - starts + 1L
  max_len <- max(lens)
  use_first <- identical(initial_intensity, "first_year")
  u_first <- u[starts]

  # Flat FIFO queue: series g owns slice starts[g]..ends[g] in lot_qty / lot_u.
  lot_qty <- numeric(n)
  lot_u <- numeric(n)
  head_off <- integer(g_n)
  tail_off <- rep(-1L, g_n)
  pool_qty <- numeric(g_n)
  pool_fp <- numeric(g_n)

  add_fp <- sa * u
  wd_fp <- numeric(n)
  tracked_qty <- numeric(n)
  open_qty <- numeric(n)
  open_fp <- numeric(n)
  close_qty <- numeric(n)
  close_fp <- numeric(n)

  same_len <- all(lens == max_len)
  act <- seq_len(g_n)

  for (k in seq_len(max_len)) {
    if (!same_len && k > 1L) {
      act <- which(lens >= k)
    }
    pos <- starts[act] + (k - 1L)
    ak <- sa[pos]
    wk <- sw[pos]
    uk <- u[pos]

    has_a <- ak > 0
    if (any(has_a)) {
      ai <- act[has_a]
      apos <- pos[has_a]
      tail_off[ai] <- tail_off[ai] + 1L
      slot <- starts[ai] + tail_off[ai]
      lot_qty[slot] <- ak[has_a]
      lot_u[slot] <- uk[has_a]
      pool_qty[ai] <- pool_qty[ai] + ak[has_a]
      pool_fp[ai] <- pool_fp[ai] + add_fp[apos]
    }

    has_w <- wk > 0
    if (any(has_w)) {
      wi <- act[has_w]
      wpos <- pos[has_w]
      m_w <- length(wi)
      rem <- wk[has_w]
      qty_pool <- numeric(m_w)
      fp_pool <- numeric(m_w)

      need <- which(head_off[wi] <= tail_off[wi])
      while (length(need) > 0L) {
        gi <- wi[need]
        ptr <- starts[gi] + head_off[gi]
        avail <- lot_qty[ptr]
        lu <- lot_u[ptr]
        r_n <- rem[need]
        take_all <- avail <= r_n
        if (any(take_all)) {
          ta_loc <- need[take_all]
          ta_g <- gi[take_all]
          av <- avail[take_all]
          qty_pool[ta_loc] <- qty_pool[ta_loc] + av
          fp_pool[ta_loc] <- fp_pool[ta_loc] + av * lu[take_all]
          rem[ta_loc] <- r_n[take_all] - av
          head_off[ta_g] <- head_off[ta_g] + 1L
        }
        if (any(!take_all)) {
          tp_loc <- need[!take_all]
          r_part <- r_n[!take_all]
          qty_pool[tp_loc] <- qty_pool[tp_loc] + r_part
          fp_pool[tp_loc] <- fp_pool[tp_loc] + r_part * lu[!take_all]
          lot_qty[ptr[!take_all]] <- avail[!take_all] - r_part
          rem[tp_loc] <- 0
        }
        need <- if (any(take_all)) {
          ta_loc[rem[ta_loc] > 0 & head_off[ta_g] <= tail_off[ta_g]]
        } else {
          integer(0L)
        }
      }

      empty_q <- head_off[wi] > tail_off[wi]
      if (any(empty_q)) {
        eq_g <- wi[empty_q]
        pool_qty[eq_g] <- 0
        pool_fp[eq_g] <- 0
      }
      if (any(!empty_q)) {
        neq_loc <- which(!empty_q)
        neq_g <- wi[neq_loc]
        pool_qty[neq_g] <- pmax.int(pool_qty[neq_g] - qty_pool[neq_loc], 0)
        pool_fp[neq_g] <- pmax.int(pool_fp[neq_g] - fp_pool[neq_loc], 0)
      }

      u_open <- if (use_first) u_first[wi] else uk[has_w]
      ofp <- rem * u_open
      tracked_qty[wpos] <- qty_pool
      open_qty[wpos] <- rem
      open_fp[wpos] <- ofp
      wd_fp[wpos] <- fp_pool + ofp
    }

    close_qty[pos] <- pool_qty[act]
    close_fp[pos] <- pool_fp[act]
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

.fsv_run_wavg_vec <- function(sa, sw, u, starts, ends, initial_intensity) {
  n <- length(sa)
  g_n <- length(starts)
  lens <- ends - starts + 1L
  max_len <- max(lens)
  use_first <- identical(initial_intensity, "first_year")
  u_first <- u[starts]

  pool_qty <- numeric(g_n)
  pool_fp <- numeric(g_n)

  add_fp <- sa * u
  wd_fp <- numeric(n)
  tracked_qty <- numeric(n)
  open_qty <- numeric(n)
  open_fp <- numeric(n)
  close_qty <- numeric(n)
  close_fp <- numeric(n)

  same_len <- all(lens == max_len)
  act <- seq_len(g_n)

  for (k in seq_len(max_len)) {
    if (!same_len && k > 1L) {
      act <- which(lens >= k)
    }
    pos <- starts[act] + (k - 1L)
    ak <- sa[pos]
    wk <- sw[pos]
    uk <- u[pos]

    has_a <- ak > 0
    if (any(has_a)) {
      ai <- act[has_a]
      pool_qty[ai] <- pool_qty[ai] + ak[has_a]
      pool_fp[ai] <- pool_fp[ai] + add_fp[pos[has_a]]
    }

    has_w <- wk > 0
    if (any(has_w)) {
      wi <- act[has_w]
      wpos <- pos[has_w]
      w_val <- wk[has_w]
      pq <- pool_qty[wi]
      pf <- pool_fp[wi]

      m_w <- length(wi)
      qty_pool <- numeric(m_w)
      fp_pool <- numeric(m_w)
      rem <- w_val

      has_p <- pq > 0
      if (any(has_p)) {
        full <- has_p & (w_val >= pq)
        if (any(full)) {
          qty_pool[full] <- pq[full]
          fp_pool[full] <- pf[full]
          rem[full] <- w_val[full] - pq[full]
          pq[full] <- 0
          pf[full] <- 0
        }
        part <- has_p & !full
        if (any(part)) {
          avg_u <- pf[part] / pq[part]
          qty_pool[part] <- w_val[part]
          fp_p <- w_val[part] * avg_u
          fp_pool[part] <- fp_p
          rem[part] <- 0
          pq[part] <- pq[part] - w_val[part]
          pf[part] <- pmax.int(pf[part] - fp_p, 0)
        }
        pool_qty[wi] <- pq
        pool_fp[wi] <- pf
      }

      u_open <- if (use_first) u_first[wi] else uk[has_w]
      ofp <- rem * u_open
      tracked_qty[wpos] <- qty_pool
      open_qty[wpos] <- rem
      open_fp[wpos] <- ofp
      wd_fp[wpos] <- fp_pool + ofp
    }

    close_qty[pos] <- pool_qty[act]
    close_fp[pos] <- pool_fp[act]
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

.fsv_rowsum_mat <- function(mat, idx, n_g) {
  out <- matrix(0, nrow = n_g, ncol = ncol(mat))
  if (length(idx) == 0L) {
    return(out)
  }
  agg <- rowsum(mat, idx, reorder = FALSE)
  out[as.integer(rownames(agg)), ] <- agg
  out
}

.fsv_count_unique_pairs <- function(g_idx, v_idx, n_g, n_v) {
  if (length(g_idx) == 0L) {
    return(integer(n_g))
  }
  if (as.double(n_g) * as.double(n_v) <= 2^52) {
    pair <- (as.double(g_idx) - 1) * as.double(n_v) + as.double(v_idx)
    return(tabulate(g_idx[!duplicated(pair)], nbins = n_g))
  }
  dt <- unique(data.table::data.table(g = g_idx, v = v_idx))
  tabulate(dt[["g"]], nbins = n_g)
}

.fsv_build_by_item <- function(built) {
  series <- built$series
  ends <- built$bounds$ends
  items <- built$items
  it_idx <- built$it_idx
  n_it <- length(items)
  has_tot <- built$has_tot

  n_r <- tabulate(it_idx, nbins = n_it)
  n_pol <- tabulate(it_idx[ends], nbins = n_it)
  n_yrs <- .fsv_count_unique_pairs(
    it_idx,
    built$yr_idx,
    n_it,
    length(built$yrs)
  )

  sum_mat <- cbind(
    series$stock_addition,
    series$stock_withdrawal,
    series$tracked_withdrawal_qty,
    series$opening_deficit_qty,
    series$current_net_stock_fp,
    series$stock_non_conservation,
    abs(series$stock_non_conservation)
  )
  sums <- .fsv_rowsum_mat(sum_mat, it_idx, n_it)

  # Sum conservation-identity terms with base::sum() (80-bit extended precision
  # on x86_64) in stable row order so tiny ~1e-11 cancellation residuals stay
  # bit-identical to per-item sum().
  ord_it <- order(it_idx, method = "radix")
  it_ends <- cumsum(n_r)
  it_starts <- c(1L, it_ends[-n_it] + 1L)
  vin_ord <- series$vintaged_net_stock_fp[ord_it]
  open_ord <- series$opening_deficit_fp[ord_it]
  cum_vin <- numeric(n_it)
  open_f <- numeric(n_it)
  for (j in seq_len(n_it)) {
    sl <- it_starts[j]:it_ends[j]
    cum_vin[j] <- sum(vin_ord[sl])
    open_f[j] <- sum(open_ord[sl])
  }

  end_it <- it_idx[ends]
  ord_end <- order(end_it, method = "radix")
  end_n <- tabulate(end_it, nbins = n_it)
  end_ends <- cumsum(end_n)
  end_starts <- c(1L, end_ends[-n_it] + 1L)
  cq_ord <- series$closing_stock_qty[ends][ord_end]
  cf_ord <- series$closing_stock_fp[ends][ord_end]
  close_q <- numeric(n_it)
  close_f <- numeric(n_it)
  for (j in seq_len(n_it)) {
    if (end_n[j] > 0L) {
      sl <- end_starts[j]:end_ends[j]
      close_q[j] <- sum(cq_ord[sl])
      close_f[j] <- sum(cf_ord[sl])
    }
  }

  cum_cur <- sums[, 5L]
  cum_nc <- sums[, 6L]
  gross_nc <- sums[, 7L]

  if (has_tot) {
    tot_sums <- .fsv_rowsum_mat(
      cbind(series$total_fp_current, series$total_fp_vintaged),
      it_idx,
      n_it
    )
    tot_cur <- tot_sums[, 1L]
    tot_vin <- tot_sums[, 2L]
    n_neg_t <- tabulate(it_idx[series$is_negative_total_fp], nbins = n_it)
  } else {
    tot_cur <- rep(NA_real_, n_it)
    tot_vin <- rep(NA_real_, n_it)
    n_neg_t <- rep(NA_integer_, n_it)
  }
  n_neg_s <- tabulate(it_idx[series$is_negative_stock_fd], nbins = n_it)

  tibble::new_tibble(
    list(
      item_cbs_code = as.integer(items),
      n_rows = as.integer(n_r),
      n_polities = as.integer(n_pol),
      n_years = as.integer(n_yrs),
      total_stock_addition = sums[, 1L],
      total_stock_withdrawal = sums[, 2L],
      tracked_withdrawal_qty = sums[, 3L],
      opening_deficit_qty = sums[, 4L],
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
      rel_non_conservation_fp = .fsv_safe_ratio_vec(cum_nc, tot_cur),
      rel_gross_non_conservation = .fsv_safe_ratio_vec(gross_nc, tot_cur),
      n_negative_stock_fd = as.integer(n_neg_s),
      share_negative_stock_fd = n_neg_s / n_r,
      n_negative_total_fp = as.integer(n_neg_t)
    ),
    nrow = n_it
  )
}

.fsv_build_summary <- function(built, method, initial_intensity) {
  series <- built$series
  end_idx <- built$bounds$ends
  has_tot <- built$has_tot
  n_r <- nrow(series)
  yr_idx <- built$yr_idx
  n_yrs <- length(built$yrs)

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

  if (has_tot) {
    yr_sums <- .fsv_rowsum_mat(
      cbind(
        series$stock_non_conservation,
        series$total_fp_current,
        series$total_fp_diff
      ),
      yr_idx,
      n_yrs
    )
    yr_nc <- yr_sums[, 1L]
    yr_tot <- yr_sums[, 2L]
    yr_diff <- yr_sums[, 3L]
    max_ann_nc <- max(abs(yr_nc))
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
    yr_nc <- as.numeric(rowsum(
      series$stock_non_conservation,
      group = yr_idx,
      reorder = FALSE
    ))
    max_ann_nc <- max(abs(yr_nc))
    max_ann_rel_nc <- NA_real_
    max_ann_diff <- NA_real_
    max_ann_rel_diff <- NA_real_
  }

  n_neg_s <- sum(series$is_negative_stock_fd)
  n_neg_t <- if (has_tot) sum(series$is_negative_total_fp) else NA_integer_

  tibble::new_tibble(
    list(
      method = method,
      initial_intensity = initial_intensity,
      n_rows = as.integer(n_r),
      n_series = as.integer(length(end_idx)),
      n_polities = as.integer(built$n_polities),
      n_items = as.integer(length(built$items)),
      year_min = built$yrs[1L],
      year_max = built$yrs[n_yrs],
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
    ),
    nrow = 1L
  )
}

.fsv_build_negative_fd <- function(built) {
  series <- built$series
  yrs <- built$yrs
  yr_idx <- built$yr_idx
  n_yrs <- length(yrs)
  n_pol <- built$n_polities
  n_it <- length(built$items)
  has_other <- built$has_other
  has_tot <- built$has_tot

  n_r <- tabulate(yr_idx, nbins = n_yrs)
  neg_s <- which(series$is_negative_stock_fd)
  n_neg_s <- tabulate(yr_idx[neg_s], nbins = n_yrs)
  n_pol_ns <- .fsv_count_unique_pairs(
    yr_idx[neg_s],
    built$pol_r[neg_s],
    n_yrs,
    n_pol
  )
  n_it_ns <- .fsv_count_unique_pairs(
    yr_idx[neg_s],
    built$it_idx[neg_s],
    n_yrs,
    n_it
  )
  ns_sums <- .fsv_rowsum_mat(
    cbind(
      series$stock_withdrawal[neg_s] - series$stock_addition[neg_s],
      series$current_net_stock_fp[neg_s]
    ),
    yr_idx[neg_s],
    n_yrs
  )

  n_neg_fd <- if (has_other) {
    as.integer(tabulate(yr_idx[series$is_negative_total_fd], nbins = n_yrs))
  } else {
    rep(NA_integer_, n_yrs)
  }

  if (has_tot) {
    neg_t <- which(series$is_negative_total_fp)
    n_neg_t <- as.integer(tabulate(yr_idx[neg_t], nbins = n_yrs))
    n_pol_nt <- as.integer(.fsv_count_unique_pairs(
      yr_idx[neg_t],
      built$pol_r[neg_t],
      n_yrs,
      n_pol
    ))
    n_it_nt <- as.integer(.fsv_count_unique_pairs(
      yr_idx[neg_t],
      built$it_idx[neg_t],
      n_yrs,
      n_it
    ))
    tot_neg_tfp <- .fsv_rowsum_mat(
      matrix(series$total_fp_current[neg_t], ncol = 1L),
      yr_idx[neg_t],
      n_yrs
    )[, 1L]
  } else {
    n_neg_t <- rep(NA_integer_, n_yrs)
    n_pol_nt <- rep(NA_integer_, n_yrs)
    n_it_nt <- rep(NA_integer_, n_yrs)
    tot_neg_tfp <- rep(NA_real_, n_yrs)
  }

  tibble::new_tibble(
    list(
      year = as.integer(yrs),
      n_rows = as.integer(n_r),
      n_negative_stock_fd = as.integer(n_neg_s),
      share_negative_stock_fd = n_neg_s / n_r,
      n_polities_neg_stock_fd = as.integer(n_pol_ns),
      n_items_neg_stock_fd = as.integer(n_it_ns),
      total_neg_stock_qty = ns_sums[, 1L],
      total_neg_stock_fp = ns_sums[, 2L],
      n_negative_total_fd = n_neg_fd,
      n_negative_total_fp = n_neg_t,
      n_polities_neg_total_fp = n_pol_nt,
      n_items_neg_total_fp = n_it_nt,
      total_neg_total_fp = tot_neg_tfp
    ),
    nrow = n_yrs
  )
}

.fsv_safe_ratio <- function(num, den) {
  if (is.na(num) || is.na(den) || den <= 0) {
    return(NA_real_)
  }
  num / den
}

.fsv_safe_ratio_vec <- function(num, den) {
  out <- rep(NA_real_, length(num))
  ok <- !is.na(num) & !is.na(den) & den > 0
  if (any(ok)) {
    out[ok] <- num[ok] / den[ok]
  }
  out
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
