#' Check footprint conservation against direct extensions.
#'
#' @description
#' Verify the master input-output accounting identity for a
#' footprint: the environmental pressure embodied across all final
#' demand and traced back to an origin sector should equal the
#' direct extension (the source pressure) of that sector.
#'
#' The footprint engine zeroes negative coefficients, caps column
#' sums, and drops near-zero-output sectors (the FABIO
#' conventions), so the identity holds only approximately. This
#' check quantifies the discrepancy per origin sector instead of
#' asserting exact equality. Crucially it detects *under-tracing*
#' (pressure that silently disappears and never reaches final
#' demand), which [compute_footprint()]'s `conserve_extensions`
#' bounding never reports because it only rescales results
#' downward.
#'
#' Only the positive side of the extensions is traced, matching the
#' engine, which traces `pmax(extensions, 0)` and ignores sectors
#' with output `<= output_tol`.
#'
#' @param footprint Footprint tibble from [compute_footprint()],
#'   with `origin_polity_code`, `origin_item` and `value` columns.
#' @param extensions Numeric vector of environmental extensions per
#'   sector, as passed to [compute_footprint()].
#' @param labels Tibble with `polity_code` (or `reporting_polity_code`) and
#'   `item_cbs_code` mapping each sector to its meaning, as passed to
#'   [compute_footprint()].
#' @param x_vec Numeric vector of total output per sector.
#' @param output_tol Minimum output for a sector to be traceable.
#'   Sectors with `x_vec <= output_tol` contribute zero direct
#'   pressure, matching [compute_footprint()].
#' @param tol Relative tolerance for the conservation status.
#'   Discrepancies within `tol` of the direct pressure are `"ok"`.
#'
#' @return A tibble with one row per origin sector:
#'   - `origin_polity_code`: Polity where the pressure occurs.
#'   - `origin_item`: Item causing the pressure.
#'   - `direct`: Direct (source) extension for the sector.
#'   - `embodied`: Footprint traced back to the sector.
#'   - `discrepancy`: `embodied - direct`.
#'   - `rel_discrepancy`: `discrepancy / direct` (`NA` when
#'     `direct` is zero).
#'   - `status`: One of `"ok"`, `"under_traced"`, `"dropped"`
#'     (embodied is zero while direct is positive) or
#'     `"over_traced"`.
#'   Rows are ordered by descending absolute relative discrepancy.
#'
#' @export
#'
#' @examples
#' z_mat <- matrix(c(0, 5, 10, 0), nrow = 2)
#' x_vec <- c(100, 200)
#' y_mat <- matrix(c(85, 195), ncol = 1)
#' extensions <- c(50, 30)
#' labels <- tibble::tibble(
#'   polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
#'   item_cbs_code = c(1L, 2L)
#' )
#' fp <- compute_footprint(
#'   x_vec = x_vec, y_mat = y_mat, extensions = extensions,
#'   labels = labels, z_mat = z_mat
#' )
#' check_footprint_conservation(fp, extensions, labels, x_vec)
check_footprint_conservation <- function(
  footprint,
  extensions,
  labels,
  x_vec,
  output_tol = 1e-8,
  tol = 0.01
) {
  .validate_conservation_inputs(
    footprint,
    extensions,
    labels,
    x_vec,
    output_tol,
    tol
  )

  source_dt <- .footprint_source_totals_dt(
    extensions,
    labels,
    x_vec,
    output_tol
  )
  embodied_dt <- .footprint_embodied_totals_dt(footprint)

  src_k <- tibble::new_tibble(
    list(
      origin_polity_code = source_dt[["origin_polity_code"]],
      origin_item = source_dt[["origin_item"]]
    ),
    nrow = nrow(source_dt)
  )
  emb_k <- tibble::new_tibble(
    list(
      origin_polity_code = embodied_dt[["origin_polity_code"]],
      origin_item = embodied_dt[["origin_item"]]
    ),
    nrow = nrow(embodied_dt)
  )
  m_src <- vctrs::vec_match(src_k, emb_k)
  extra_emb <- which(is.na(vctrs::vec_match(emb_k, src_k)))

  pol_out <- vctrs::vec_c(
    source_dt[["origin_polity_code"]],
    embodied_dt[["origin_polity_code"]][extra_emb]
  )
  item_out <- vctrs::vec_c(
    source_dt[["origin_item"]],
    embodied_dt[["origin_item"]][extra_emb]
  )
  direct <- c(source_dt[["direct"]], rep(0, length(extra_emb)))
  emb_matched <- embodied_dt[["embodied"]][m_src]
  emb_matched[is.na(emb_matched)] <- 0
  embodied <- c(emb_matched, embodied_dt[["embodied"]][extra_emb])
  embodied[is.na(embodied)] <- 0

  discrepancy <- embodied - direct
  rel_discrepancy <- .safe_rel(discrepancy, direct)
  status <- .conservation_status(direct, embodied, tol)
  ord <- order(
    abs(rel_discrepancy),
    decreasing = TRUE,
    na.last = TRUE,
    method = "radix"
  )
  out <- tibble::new_tibble(
    list(
      origin_polity_code = pol_out[ord],
      origin_item = item_out[ord],
      direct = direct[ord],
      embodied = embodied[ord],
      discrepancy = discrepancy[ord],
      rel_discrepancy = rel_discrepancy[ord],
      status = status[ord]
    ),
    nrow = length(ord)
  )
  whep_carry_access(out, footprint, labels, extensions, x_vec)
}

#' Summarise a footprint conservation report.
#'
#' @description
#' Roll up the per-origin report from
#' [check_footprint_conservation()] into a single global verdict.
#'
#' @param report Tibble returned by
#'   [check_footprint_conservation()].
#'
#' @return A one-row tibble with `n_origin`, `n_ok`, `n_flagged`,
#'   `n_dropped`, `n_under_traced`, `n_over_traced`,
#'   `total_direct`, `total_embodied` and
#'   `global_rel_discrepancy`.
#'
#' @export
#'
#' @examples
#' z_mat <- matrix(c(0, 5, 10, 0), nrow = 2)
#' x_vec <- c(100, 200)
#' y_mat <- matrix(c(85, 195), ncol = 1)
#' extensions <- c(50, 30)
#' labels <- tibble::tibble(
#'   polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
#'   item_cbs_code = c(1L, 2L)
#' )
#' compute_footprint(
#'   x_vec = x_vec, y_mat = y_mat, extensions = extensions,
#'   labels = labels, z_mat = z_mat
#' ) |>
#'   check_footprint_conservation(extensions, labels, x_vec) |>
#'   summarise_conservation()
summarise_conservation <- function(report) {
  .require_cols(
    report,
    c("direct", "embodied", "status"),
    "report"
  )
  st <- report[["status"]]
  tot_direct <- sum(report[["direct"]])
  tot_embodied <- sum(report[["embodied"]])
  n_ok <- sum(st == "ok", na.rm = TRUE)
  out <- tibble::new_tibble(
    list(
      n_origin = nrow(report),
      n_ok = n_ok,
      n_flagged = nrow(report) - n_ok,
      n_dropped = sum(st == "dropped", na.rm = TRUE),
      n_under_traced = sum(st == "under_traced", na.rm = TRUE),
      n_over_traced = sum(st == "over_traced", na.rm = TRUE),
      total_direct = tot_direct,
      total_embodied = tot_embodied,
      global_rel_discrepancy = .safe_rel(
        tot_embodied - tot_direct,
        tot_direct
      )
    ),
    nrow = 1L
  )
  whep_carry_access(out, report)
}

#' Check the commodity balance sheet supply-use identity.
#'
#' @description
#' Verify that total supply equals total use for every row of a
#' wide commodity balance sheet, the fundamental accounting
#' identity behind the input-output model. Supply is
#' `production + import + stock_withdrawal`; physical use is
#' `export + food + feed + seed + processing + processing_primary +
#' other_uses + stock_addition + losses + tourist_consumption`.
#' `processing_primary` is treated as `0` when the column is absent, since
#' it is only nonzero for the handful of primary items whose entire domestic
#' supply is destined for processing (see [get_wide_cbs()]).
#'
#' Two identities are reported, because they answer different questions.
#' The physical one (`balanced`) asks whether the physical flows close; it is
#' `NA` where the stock change is unobserved. The accounting one
#' (`accounting_balanced`) adds FAOSTAT's statistical `residuals` and WHEP's
#' `balance_discrepancy`, and counts an unobserved stock change as none, so
#' it holds by construction on a [build_commodity_balances()] output: it
#' proves the ledger is complete, not that the physical account is right.
#' `losses`, `tourist_consumption`, `residuals` and `balance_discrepancy`
#' are taken as `0` when the column is absent, as in a balance built before
#' those elements existed.
#'
#' @param cbs Wide commodity balance sheet, e.g. from
#'   [get_wide_cbs()].
#' @param tol Absolute tolerance (in the data's mass units) for a
#'   row to count as balanced.
#'
#' @return A tibble with the key columns present in `cbs` plus:
#'   - `supply`: Total supply.
#'   - `use`: Total physical use.
#'   - `abs_diff`: `abs(supply - use)`.
#'   - `rel_diff`: `abs_diff / supply` (`NA` when supply is zero).
#'   - `balanced`: `TRUE` when `abs_diff <= tol`.
#'   - `residuals`, `balance_discrepancy`: the statistical terms.
#'   - `accounting_diff`: supply minus use, residuals and discrepancy.
#'   - `accounting_balanced`: `TRUE` when `abs(accounting_diff) <= tol`.
#'   Rows are ordered by descending absolute difference.
#'
#' @export
#'
#' @examples
#' get_wide_cbs(example = TRUE) |>
#'   check_supply_use_balance()
check_supply_use_balance <- function(cbs, tol = 1e-6) {
  supply_cols <- c("production", "import", "stock_withdrawal")
  use_cols <- c(
    "export",
    "food",
    "feed",
    "seed",
    "processing",
    "other_uses",
    "stock_addition"
  )
  .require_cols(cbs, c(supply_cols, use_cols), "cbs")
  .validate_tol(tol, "tol")

  n <- nrow(cbs)
  prod_v <- as.double(cbs[["production"]])
  imp_v <- cbs[["import"]]
  sw_v <- cbs[["stock_withdrawal"]]
  sa_v <- cbs[["stock_addition"]]
  flow_use <- as.double(cbs[["export"]]) +
    cbs[["food"]] +
    cbs[["feed"]] +
    cbs[["seed"]] +
    cbs[["processing"]] +
    cbs[["other_uses"]]
  for (opt_col in c("processing_primary", "losses", "tourist_consumption")) {
    if (rlang::has_name(cbs, opt_col)) {
      flow_use <- flow_use + .as_double_balance_col(cbs[[opt_col]])
    }
  }
  residuals_v <- if (rlang::has_name(cbs, "residuals")) {
    .as_double_balance_col(cbs[["residuals"]])
  } else {
    rep(0, n)
  }
  discrep_v <- if (rlang::has_name(cbs, "balance_discrepancy")) {
    .as_double_balance_col(cbs[["balance_discrepancy"]])
  } else {
    rep(0, n)
  }

  supply <- prod_v + imp_v + sw_v
  use <- flow_use + sa_v
  abs_diff <- abs(supply - use)
  rel_diff <- .safe_rel(abs_diff, supply)
  balanced <- abs_diff <= tol

  sw0 <- if (anyNA(sw_v)) {
    v <- sw_v
    v[is.na(v)] <- 0
    v
  } else {
    sw_v
  }
  sa0 <- if (anyNA(sa_v)) {
    v <- sa_v
    v[is.na(v)] <- 0
    v
  } else {
    sa_v
  }
  accounting_diff <- prod_v +
    imp_v +
    sw0 -
    flow_use -
    sa0 -
    residuals_v -
    discrep_v
  accounting_balanced <- abs(accounting_diff) <= tol

  ord <- order(abs_diff, decreasing = TRUE, na.last = TRUE, method = "radix")
  key_cols <- intersect(
    c("year", "polity_code", "reporting_polity_code", "item_cbs_code", "unit"),
    names(cbs)
  )
  out_list <- lapply(
    stats::setNames(key_cols, key_cols),
    function(nm) cbs[[nm]][ord]
  )
  out_list[["supply"]] <- supply[ord]
  out_list[["use"]] <- use[ord]
  out_list[["abs_diff"]] <- abs_diff[ord]
  out_list[["rel_diff"]] <- rel_diff[ord]
  out_list[["balanced"]] <- balanced[ord]
  out_list[["residuals"]] <- residuals_v[ord]
  out_list[["balance_discrepancy"]] <- discrep_v[ord]
  out_list[["accounting_diff"]] <- accounting_diff[ord]
  out_list[["accounting_balanced"]] <- accounting_balanced[ord]

  out <- tibble::new_tibble(out_list, nrow = n)
  whep_carry_access(out, cbs)
}

#' Assert that footprint conservation invariants hold.
#'
#' @description
#' Build-time gate over a footprint result, intended for use in a
#' pipeline or regression test. Aborts when the footprint
#' over-traces any origin sector (embodied pressure exceeds the
#' source, which should never happen) or when the global share of
#' untraced pressure exceeds `max_rel_loss`. A regression that
#' silently loses or inflates pressure then fails loudly instead of
#' shipping.
#'
#' @inheritParams check_footprint_conservation
#' @param max_rel_loss Maximum tolerated global relative
#'   under-tracing (pressure that never reaches final demand). The
#'   engine's negative-zeroing and column capping cause a small
#'   amount, so this is non-zero by default.
#'
#' @return Invisibly, the one-row summary from
#'   [summarise_conservation()]. Called for its side effect of
#'   aborting on violation.
#'
#' @export
#'
#' @examples
#' z_mat <- matrix(c(0, 5, 10, 0), nrow = 2)
#' x_vec <- c(100, 200)
#' y_mat <- matrix(c(85, 195), ncol = 1)
#' extensions <- c(50, 30)
#' labels <- tibble::tibble(
#'   polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
#'   item_cbs_code = c(1L, 2L)
#' )
#' fp <- compute_footprint(
#'   x_vec = x_vec, y_mat = y_mat, extensions = extensions,
#'   labels = labels, z_mat = z_mat
#' )
#' assert_footprint_invariants(fp, extensions, labels, x_vec)
assert_footprint_invariants <- function(
  footprint,
  extensions,
  labels,
  x_vec,
  max_rel_loss = 0.05
) {
  .validate_tol(max_rel_loss, "max_rel_loss")
  summary <- check_footprint_conservation(
    footprint,
    extensions,
    labels,
    x_vec
  ) |>
    summarise_conservation()
  rel_loss <- -min(summary$global_rel_discrepancy, 0, na.rm = TRUE)
  if (summary$n_over_traced > 0) {
    cli::cli_abort(c(
      "Footprint over-traces {summary$n_over_traced} origin sector{?s}.",
      "i" = "Embodied pressure exceeds the source extension; this is a bug."
    ))
  }
  if (rel_loss > max_rel_loss) {
    cli::cli_abort(c(
      "Footprint loses {round(100 * rel_loss, 1)}% of source pressure.",
      "i" = "Exceeds {.arg max_rel_loss} = {round(100 * max_rel_loss, 1)}%.",
      "i" = "{summary$n_dropped} dropped, {summary$n_under_traced} under-traced."
    ))
  }
  cli::cli_alert_success(
    "Footprint invariants hold ({summary$n_ok}/{summary$n_origin} sectors ok)."
  )
  invisible(summary)
}

# --- Helpers ---

.conservation_polity_col <- function(labels) {
  if (!is.data.frame(labels)) {
    return(NULL)
  }
  if (rlang::has_name(labels, "polity_code")) {
    return("polity_code")
  }
  if (rlang::has_name(labels, "reporting_polity_code")) {
    return("reporting_polity_code")
  }
  NULL
}

.as_double_balance_col <- function(v) {
  if (is.double(v)) {
    return(v)
  }
  vctrs::vec_cast(v, double())
}

.footprint_source_totals_dt <- function(
  extensions,
  labels,
  x_vec,
  output_tol
) {
  direct <- as.double(extensions)
  direct[
    !is.finite(direct) | direct < 0 | is.na(x_vec) | x_vec <= output_tol
  ] <- 0
  pol_col <- .conservation_polity_col(labels) %||% "polity_code"
  pol_vec <- as.character(labels[[pol_col]])
  item_vec <- as.integer(labels[["item_cbs_code"]])
  if (length(direct) == 0L) {
    return(data.table::data.table(
      origin_polity_code = character(),
      origin_item = integer(),
      direct = double()
    ))
  }
  dt <- data.table::data.table(
    origin_polity_code = pol_vec,
    origin_item = item_vec,
    direct = direct
  )
  dt[,
    lapply(.SD, sum),
    by = c("origin_polity_code", "origin_item"),
    .SDcols = "direct"
  ]
}

.footprint_embodied_totals_dt <- function(footprint) {
  if (nrow(footprint) == 0L) {
    return(data.table::data.table(
      origin_polity_code = footprint[["origin_polity_code"]][0L],
      origin_item = footprint[["origin_item"]][0L],
      embodied = double()
    ))
  }
  fp_dt <- data.table::data.table(
    origin_polity_code = footprint[["origin_polity_code"]],
    origin_item = footprint[["origin_item"]],
    embodied = as.double(footprint[["value"]])
  )
  fp_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("origin_polity_code", "origin_item"),
    .SDcols = "embodied"
  ]
}

.conservation_status <- function(direct, embodied, tol) {
  status <- rep("ok", length(direct))
  status[which(embodied < direct * (1 - tol))] <- "under_traced"
  status[which(embodied <= 0)] <- "dropped"
  status[which(direct <= 0)] <- "ok"
  status[which(embodied > direct * (1 + tol))] <- "over_traced"
  status
}

.safe_rel <- function(num, den) {
  out <- rep(NA_real_, length(den))
  pos <- which(den > 0)
  if (length(pos) > 0L) {
    out[pos] <- num[pos] / den[pos]
  }
  out
}

.validate_conservation_inputs <- function(
  footprint,
  extensions,
  labels,
  x_vec,
  output_tol,
  tol
) {
  label_col <- .conservation_polity_col(labels) %||% "polity_code"
  .require_cols(
    footprint,
    c("origin_polity_code", "origin_item", "value"),
    "footprint"
  )
  .require_cols(labels, c(label_col, "item_cbs_code"), "labels")
  n <- length(x_vec)
  if (length(extensions) != n) {
    cli::cli_abort(
      "{.arg extensions} length ({length(extensions)}) must match
      {.arg x_vec} length ({n})."
    )
  }
  if (
    (!is.numeric(extensions) && !all(is.na(extensions))) ||
      any(is.infinite(extensions))
  ) {
    cli::cli_abort(
      "{.arg extensions} must be numeric without infinite values."
    )
  }
  if (nrow(labels) != n) {
    cli::cli_abort(
      "{.arg labels} must have {n} rows to match {.arg x_vec}."
    )
  }
  .validate_tol(output_tol, "output_tol")
  .validate_tol(tol, "tol")
}

.validate_tol <- function(value, arg) {
  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      is.na(value) ||
      !is.finite(value) ||
      value < 0
  ) {
    cli::cli_abort("{.arg {arg}} must be one non-negative number.")
  }
}

.require_cols <- function(df, cols, arg) {
  missing <- cols[!rlang::has_name(df, cols)]
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.arg {arg}} is missing column{?s}: {.field {missing}}."
    )
  }
}

# Warn at build time about CBS rows whose supply and use differ by more
# than `threshold` (relative), surfacing material data anomalies such as
# corrupted trade values instead of letting them flow silently.
.qc_supply_use_balance <- function(cbs, threshold = 0.5) {
  flagged <- check_supply_use_balance(cbs) |>
    dplyr::filter(!is.na(.data$rel_diff), .data$rel_diff > threshold)
  if (nrow(flagged) == 0) {
    return(invisible(NULL))
  }
  if (rlang::has_name(flagged, "item_cbs_code")) {
    top <- flagged |>
      dplyr::count(.data$item_cbs_code, sort = TRUE) |>
      dplyr::slice_head(n = 5)
    cli::cli_warn(c(
      "!" = "{nrow(flagged)} CBS row{?s} have supply-use imbalance above
        {round(100 * threshold)}%.",
      "i" = "Most-affected item code{cli::qty(nrow(top))}{?s}:
        {.val {top$item_cbs_code}}."
    ))
  } else {
    cli::cli_warn(c(
      "!" = "{nrow(flagged)} CBS row{?s} have supply-use imbalance above
        {round(100 * threshold)}%."
    ))
  }
  invisible(flagged)
}
