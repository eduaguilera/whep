# Global FBS/CBS trade-imbalance and mechanism diagnostics (whep#1550,
# whep#1583, whep#1584).
#
# Non-mutating diagnostics that flag CBS commodities whose global imports and
# exports diverge beyond a ratio band or an absolute excess threshold, compare
# overlap-year seams against an earlier FBS vintage, track per-element balance
# absorption, and decompose item-level trade imbalances by constituent trade
# form class, year-aware `polity_code`, and destination element. Alters no
# live build output.

#' Diagnose mechanisms behind FBS global trade imbalances
#'
#' @description
#' Decomposes global import/export imbalances in a Food Balance Sheet table
#' (`fbs_new`) across constituent product-level trade classes (fresh versus
#' processed, starch, or derived forms), year-aware reporting polities
#' (`polity_code`), and balance-sheet destination elements (`food`, `feed`,
#' `processing`, and `other_uses`). Optionally compares overlap-year seams and
#' missing-polity dropouts against an earlier vintage (`fbs_old`) and fits
#' level and within-polity first-difference pass-through factors against
#' product-level trade (`trade_totals`). Non-mutating diagnostic; alters no
#' published balance-sheet value.
#'
#' @param fbs_new Data frame or tibble of new-vintage FBS rows with columns
#'   `year`, `item_cbs_code`, `element`, `value`, and `polity_code` (or
#'   `reporting_polity_code`). Optional `item_cbs` and `unit` columns are
#'   carried and checked.
#' @param fbs_old Optional earlier-vintage FBS table with the same required
#'   columns as `fbs_new`. Used to measure overlap-year seam jumps and
#'   missing-polity dropouts.
#' @param trade_totals Optional product-level trade table with columns `year`,
#'   `item_trade_code`, `element` (`"import"` or `"export"`), `value`, and
#'   `polity_code` (or `reporting_polity_code`).
#' @param trade_map Optional crosswalk mapping `item_trade_code` to
#'   `item_cbs_code` and `trade_class` (for example `"fresh"`, `"processed"`,
#'   or `"starch_derived"`). Defaults to a table derived from
#'   [cbs_trade_codes] and [items_full] when `trade_totals` is supplied.
#' @param options Optional named list of diagnostic thresholds and filters:
#'   `items` (integer vector of `item_cbs_code`, default `NULL` for all),
#'   `overlap_years` (integer vector, default `2010:2013`), `ratio_bounds`
#'   (numeric length-2 band, default `c(0.85, 1.15)`), `excess_threshold`
#'   (non-negative scalar in table units, default `1e6`), `spike_share`
#'   (single-polity share threshold in `(0, 1]`, default `0.50`),
#'   `non_food_share` (non-food destination share threshold in `(0, 1]`,
#'   default `0.50`), and `factor_ratio` (import/export factor asymmetry
#'   threshold `> 1`, default `1.35`).
#'
#' @return Named list of four tibbles:
#'   - `summary`: one row per `item_cbs_code` with global trade imbalance,
#'     seam comparisons, raw trade closure, trade-class conversion factors,
#'     polity concentration, missing-polity gaps, destination shares, and a
#'     `mechanism` label (`"balanced"`, `"export_excess"`,
#'     `"single_country_spike"`, `"import_excess_non_food"`,
#'     `"import_excess_fresh_asymmetry"`, `"processed_import_inflation"`, or
#'     `"import_excess_unclassified"`).
#'   - `polities`: one row per `(item_cbs_code, year, polity_code)` carrying
#'     new/old/raw trade, destination elements, `non_food_share`, and
#'     `in_fbs_new`.
#'   - `trade_classes`: one row per `(item_cbs_code, trade_class)` with raw
#'     closure and level / first-difference pass-through factors.
#'   - `destinies`: one row per `(item_cbs_code, element)` across `food`,
#'     `feed`, `processing`, and `other_uses` with global and
#'     importer-weighted shares.
#'
#' @export
#'
#' @examples
#' fbs <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
#'   2010L, "AAA-1900-2025", 2532L,          "import",     5e6,
#'   2010L, "AAA-1900-2025", 2532L,          "other_uses", 5e6,
#'   2010L, "BBB-1900-2025", 2532L,          "export",     2e6,
#'   2010L, "BBB-1900-2025", 2532L,          "food",       2e6,
#'   2010L, "AAA-1900-2025", 2518L,          "import",     1e6,
#'   2010L, "BBB-1900-2025", 2518L,          "export",     3e6
#' )
#' res <- diagnose_fbs_trade_mechanisms(fbs)
#' res$summary[, c("item_cbs_code", "pooled_ratio", "mechanism")]
diagnose_fbs_trade_mechanisms <- function(
  fbs_new,
  fbs_old = NULL,
  trade_totals = NULL,
  trade_map = NULL,
  options = list()
) {
  opts <- .cbs_mech_options(options)
  new_df <- .cbs_mech_prep_fbs(fbs_new, "fbs_new", opts$items)
  old_df <- if (is.null(fbs_old)) {
    NULL
  } else {
    .cbs_diag_validate_frame(fbs_old, "fbs_old")
    .cbs_diag_check_unit_match(fbs_new, fbs_old)
    .cbs_mech_prep_fbs(fbs_old, "fbs_old", opts$items, validate = FALSE)
  }
  trade_df <- if (is.null(trade_totals)) {
    NULL
  } else {
    .cbs_mech_prep_trade(trade_totals, fbs_new)
  }
  map_df <- if (is.null(trade_df)) {
    NULL
  } else {
    .cbs_mech_prep_map(trade_map, opts$items)
  }

  base <- .diagnose_fbs_trade_imbalance(
    fbs_new = new_df,
    fbs_old = old_df,
    ratio_bounds = opts$ratio_bounds,
    excess_threshold = opts$excess_threshold,
    overlap_years = opts$overlap_years
  )
  if (nrow(base$items) == 0L) {
    empty_res <- .cbs_mech_empty_result(
      !is.null(old_df),
      !is.null(trade_df),
      with_label = rlang::has_name(new_df, "item_cbs")
    )
    return(list(
      summary = whep_carry_access(
        empty_res$summary,
        fbs_new,
        fbs_old,
        trade_totals,
        trade_map
      ),
      polities = whep_carry_access(
        empty_res$polities,
        fbs_new,
        fbs_old,
        trade_totals,
        trade_map
      ),
      trade_classes = whep_carry_access(
        empty_res$trade_classes,
        fbs_new,
        fbs_old,
        trade_totals,
        trade_map
      ),
      destinies = whep_carry_access(
        empty_res$destinies,
        fbs_new,
        fbs_old,
        trade_totals,
        trade_map
      )
    ))
  }

  traded_items <- unique(base$items$item_cbs_code)
  new_traded <- new_df[new_df[["item_cbs_code"]] %in% traded_items]
  trade_mapped <- if (is.null(trade_df)) {
    NULL
  } else {
    .cbs_mech_join_trade(trade_df, map_df, traded_items)
  }

  polities_dt <- .cbs_mech_polities(new_traded, old_df, trade_mapped)
  pol_stats <- .cbs_mech_polity_stats(
    polities_dt,
    has_old = !is.null(old_df),
    has_trade = !is.null(trade_df),
    overlap_years = opts$overlap_years
  )
  dest <- .cbs_mech_destinies(
    polities_dt,
    old_df = old_df,
    overlap_years = opts$overlap_years
  )
  classes <- if (is.null(trade_mapped)) {
    .cbs_mech_empty_classes()
  } else {
    .cbs_mech_trade_classes(new_traded, trade_mapped)
  }

  summary_tbl <- .cbs_mech_build_summary(
    base_items = base$items,
    pol_stats = pol_stats,
    dest_item = dest$item,
    classes = classes,
    trade_mapped = trade_mapped,
    opts = opts
  )
  polities <- tibble::new_tibble(as.list(polities_dt), nrow = nrow(polities_dt))

  list(
    summary = whep_carry_access(
      summary_tbl,
      fbs_new,
      fbs_old,
      trade_totals,
      trade_map
    ),
    polities = whep_carry_access(
      polities,
      fbs_new,
      fbs_old,
      trade_totals,
      trade_map
    ),
    trade_classes = whep_carry_access(
      classes,
      fbs_new,
      fbs_old,
      trade_totals,
      trade_map
    ),
    destinies = whep_carry_access(
      dest$long,
      fbs_new,
      fbs_old,
      trade_totals,
      trade_map
    )
  )
}

.diagnose_fbs_trade_imbalance <- function(
  fbs_new,
  fbs_old = NULL,
  ratio_bounds = c(0.85, 1.15),
  excess_threshold = 1e6,
  overlap_years = .fbs_overlap_years()
) {
  .cbs_diag_validate_frame(fbs_new, "fbs_new")
  .cbs_diag_validate_bounds(ratio_bounds, excess_threshold)
  overlap_years <- .cbs_diag_validate_overlap(overlap_years)
  if (!is.null(fbs_old)) {
    .cbs_diag_validate_frame(fbs_old, "fbs_old")
    .cbs_diag_check_unit_match(fbs_new, fbs_old)
  }

  annual <- .cbs_diag_trade_annual(fbs_new, ratio_bounds, excess_threshold)
  if (nrow(annual) == 0L) {
    has_lbl <- rlang::has_name(fbs_new, "item_cbs")
    return(list(
      annual = whep_carry_access(
        .cbs_diag_empty_annual(!is.null(fbs_old), with_label = has_lbl),
        fbs_new,
        fbs_old
      ),
      items = whep_carry_access(
        .cbs_diag_empty_items(!is.null(fbs_old), with_label = has_lbl),
        fbs_new,
        fbs_old
      )
    ))
  }

  labels <- .cbs_diag_item_labels(fbs_new)
  items <- .cbs_diag_trade_items(annual, ratio_bounds, excess_threshold)

  if (!is.null(fbs_old)) {
    seams <- .cbs_diag_attach_seam(annual, items, fbs_old, overlap_years)
    annual <- seams$annual
    items <- seams$items
  }

  if (!is.null(labels)) {
    annual <- .cbs_diag_attach_labels(annual, labels)
    items <- .cbs_diag_attach_labels(items, labels)
  }

  data.table::setorderv(annual, c("item_cbs_code", "year"), na.last = TRUE)
  ord_items <- order(-abs(items[["mean_excess"]]), na.last = TRUE)
  items <- items[ord_items]

  list(
    annual = whep_carry_access(
      tibble::new_tibble(as.list(annual), nrow = nrow(annual)),
      fbs_new,
      fbs_old
    ),
    items = whep_carry_access(
      tibble::new_tibble(as.list(items), nrow = nrow(items)),
      fbs_new,
      fbs_old
    )
  )
}

.diagnose_fbs_item_elements <- function(
  fbs_new,
  item_cbs_code,
  fbs_old = NULL,
  overlap_years = .fbs_overlap_years()
) {
  .cbs_diag_validate_frame(fbs_new, "fbs_new")
  if (
    !is.numeric(item_cbs_code) ||
      length(item_cbs_code) != 1L ||
      !is.finite(item_cbs_code)
  ) {
    cli::cli_abort(
      "{.arg item_cbs_code} must be a single finite integer code.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  code <- as.integer(item_cbs_code)
  overlap_years <- .cbs_diag_validate_overlap(overlap_years)
  if (!is.null(fbs_old)) {
    .cbs_diag_validate_frame(fbs_old, "fbs_old")
    .cbs_diag_check_unit_match(fbs_new, fbs_old)
  }

  new_long <- .cbs_diag_item_long(fbs_new, code)
  annual <- .cbs_diag_elements_wide(new_long)
  overlap_delta <- if (is.null(fbs_old)) {
    NULL
  } else {
    old_long <- .cbs_diag_item_long(fbs_old, code)
    .cbs_diag_element_deltas(new_long, old_long, overlap_years)
  }

  list(
    annual = whep_carry_access(annual, fbs_new, fbs_old),
    overlap_delta = if (is.null(overlap_delta)) {
      NULL
    } else {
      whep_carry_access(overlap_delta, fbs_new, fbs_old)
    }
  )
}

.cbs_diag_validate_frame <- function(df, arg_name) {
  req <- c("year", "item_cbs_code", "element", "value")
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a data frame or tibble.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  missing <- req[!rlang::has_name(df, req)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Missing required column{?s} in {.arg {arg_name}}.",
        "x" = "Not found: {.field {missing}}."
      ),
      class = "whep_cbs_trade_diag_missing_cols"
    )
  }
  if (rlang::has_name(df, "unit")) {
    .abort_if_units_mixed(df, arg_name)
  }
  invisible(df)
}

.cbs_diag_validate_bounds <- function(ratio_bounds, excess_threshold) {
  bad_ratio <- !is.numeric(ratio_bounds) ||
    length(ratio_bounds) != 2L ||
    any(!is.finite(ratio_bounds)) ||
    ratio_bounds[1L] <= 0 ||
    ratio_bounds[1L] >= ratio_bounds[2L]
  if (bad_ratio) {
    cli::cli_abort(
      "{.arg ratio_bounds} must be two finite positive numbers with lower < upper.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  bad_excess <- !is.numeric(excess_threshold) ||
    length(excess_threshold) != 1L ||
    !is.finite(excess_threshold) ||
    excess_threshold < 0
  if (bad_excess) {
    cli::cli_abort(
      "{.arg excess_threshold} must be a single finite non-negative number.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  invisible(NULL)
}

.cbs_diag_validate_overlap <- function(
  overlap_years,
  label = "overlap_years"
) {
  bad_ov <- !is.numeric(overlap_years) ||
    length(overlap_years) == 0L ||
    any(!is.finite(overlap_years)) ||
    any(overlap_years != trunc(overlap_years))
  if (bad_ov) {
    cli::cli_abort(
      "{.field {label}} must be a non-empty finite integer vector.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  as.integer(overlap_years)
}

.cbs_diag_check_unit_match <- function(fbs_new, fbs_old) {
  if (!rlang::has_name(fbs_new, "unit") || !rlang::has_name(fbs_old, "unit")) {
    return(invisible(NULL))
  }
  u_new <- .distinct_units(fbs_new)
  u_old <- .distinct_units(fbs_old)
  if (length(u_new) == 1L && length(u_old) == 1L && !identical(u_new, u_old)) {
    cli::cli_abort(
      c(
        "Unit mismatch between {.arg fbs_new} ({.val {u_new}}) and {.arg fbs_old} ({.val {u_old}}).",
        "i" = "Normalise both frames to one unit before comparing seams."
      ),
      class = "whep_cbs_trade_diag_unit_mismatch"
    )
  }
  invisible(NULL)
}

.cbs_diag_trade_annual <- function(df, ratio_bounds, excess_threshold) {
  el <- as.character(df[["element"]])
  val <- as.double(df[["value"]])
  fin <- is.finite(val)
  is_imp <- !is.na(el) & el == "import" & fin
  is_exp <- !is.na(el) & el == "export" & fin
  keep <- is_imp | is_exp
  if (!any(keep)) {
    return(data.table::as.data.table(.cbs_diag_empty_annual(with_old = FALSE)))
  }

  val_k <- val[keep]
  dt <- data.table::data.table(
    item_cbs_code = as.integer(df[["item_cbs_code"]][keep]),
    year = as.integer(df[["year"]][keep]),
    import = data.table::fifelse(is_imp[keep], val_k, 0),
    export = data.table::fifelse(is_exp[keep], val_k, 0)
  )
  agg <- dt[,
    lapply(.SD, sum),
    by = c("item_cbs_code", "year"),
    .SDcols = c("import", "export")
  ]
  imp <- agg[["import"]]
  exp_v <- agg[["export"]]
  exc <- imp - exp_v
  abs_exc <- abs(exc)
  rat <- .cbs_diag_safe_ratio(imp, exp_v)
  f_rat <- !is.na(rat) & (rat < ratio_bounds[[1L]] | rat > ratio_bounds[[2L]])
  f_exc <- !is.na(abs_exc) & abs_exc > excess_threshold

  data.table::set(agg, j = "excess", value = exc)
  data.table::set(agg, j = "abs_excess", value = abs_exc)
  data.table::set(agg, j = "import_export_ratio", value = rat)
  data.table::set(agg, j = "flag_ratio", value = f_rat)
  data.table::set(agg, j = "flag_excess", value = f_exc)
  data.table::set(agg, j = "flagged", value = f_rat | f_exc)
  data.table::setcolorder(
    agg,
    c(
      "import",
      "export",
      "item_cbs_code",
      "year",
      "excess",
      "abs_excess",
      "import_export_ratio",
      "flag_ratio",
      "flag_excess",
      "flagged"
    )
  )
  agg
}

.cbs_diag_trade_items <- function(annual, ratio_bounds, excess_threshold) {
  dt <- data.table::data.table(
    item_cbs_code = annual[["item_cbs_code"]],
    .n = 1L,
    import = annual[["import"]],
    export = annual[["export"]],
    excess = annual[["excess"]],
    n_years_ratio_flag = as.integer(annual[["flag_ratio"]]),
    n_years_excess_flag = as.integer(annual[["flag_excess"]])
  )
  agg <- dt[,
    lapply(.SD, sum),
    by = "item_cbs_code",
    .SDcols = c(
      ".n",
      "import",
      "export",
      "excess",
      "n_years_ratio_flag",
      "n_years_excess_flag"
    )
  ]
  n_yrs <- as.integer(agg[[".n"]])
  sum_imp <- agg[["import"]]
  sum_exp <- agg[["export"]]
  cum_exc <- agg[["excess"]]
  mean_exc <- cum_exc / n_yrs
  pooled_r <- .cbs_diag_safe_ratio(sum_imp, sum_exp)

  rat <- annual[["import_export_ratio"]]
  ok_r <- !is.na(rat)
  min_r <- rep(NA_real_, nrow(agg))
  max_r <- rep(NA_real_, nrow(agg))
  if (any(ok_r)) {
    r_dt <- data.table::data.table(
      item_cbs_code = annual[["item_cbs_code"]][ok_r],
      .r = rat[ok_r]
    )
    r_min <- r_dt[, lapply(.SD, min), by = "item_cbs_code", .SDcols = ".r"]
    r_max <- r_dt[, lapply(.SD, max), by = "item_cbs_code", .SDcols = ".r"]
    hit <- match(r_min[["item_cbs_code"]], agg[["item_cbs_code"]])
    min_r[hit] <- r_min[[".r"]]
    max_r[hit] <- r_max[[".r"]]
  }

  f_rat <- !is.na(pooled_r) &
    (pooled_r < ratio_bounds[[1L]] | pooled_r > ratio_bounds[[2L]])
  f_exc <- !is.na(mean_exc) & abs(mean_exc) > excess_threshold
  n_rf <- as.integer(agg[["n_years_ratio_flag"]])
  n_ef <- as.integer(agg[["n_years_excess_flag"]])

  data.table::data.table(
    item_cbs_code = agg[["item_cbs_code"]],
    n_years = n_yrs,
    mean_import = sum_imp / n_yrs,
    mean_export = sum_exp / n_yrs,
    mean_excess = mean_exc,
    cum_excess = cum_exc,
    pooled_ratio = pooled_r,
    min_ratio = min_r,
    max_ratio = max_r,
    n_years_ratio_flag = n_rf,
    n_years_excess_flag = n_ef,
    flagged_ratio = f_rat,
    flagged_excess = f_exc,
    flagged = f_rat | f_exc,
    flagged_any_year = n_rf > 0L | n_ef > 0L
  )
}

.cbs_diag_attach_seam <- function(annual, items, fbs_old, overlap_years) {
  ov_yrs <- as.integer(overlap_years)
  old_yrs <- as.integer(fbs_old[["year"]])
  keep_ov <- old_yrs %in% ov_yrs
  old_sub <- if (all(keep_ov)) {
    fbs_old
  } else {
    fbs_old[keep_ov, , drop = FALSE]
  }
  old_ann <- .cbs_diag_trade_annual(
    old_sub,
    ratio_bounds = c(0.5, 2),
    excess_threshold = 0
  )

  ann_out <- data.table::copy(annual)
  n_ann <- nrow(ann_out)
  old_imp <- rep(NA_real_, n_ann)
  old_exp <- rep(NA_real_, n_ann)
  old_rat <- rep(NA_real_, n_ann)
  if (nrow(old_ann) > 0L) {
    hit <- old_ann[
      ann_out[, c("item_cbs_code", "year"), with = FALSE],
      on = c("item_cbs_code", "year"),
      which = TRUE
    ]
    ok <- !is.na(hit)
    if (any(ok)) {
      old_imp[ok] <- old_ann[["import"]][hit[ok]]
      old_exp[ok] <- old_ann[["export"]][hit[ok]]
      old_rat[ok] <- old_ann[["import_export_ratio"]][hit[ok]]
    }
  }
  imp <- ann_out[["import"]]
  exp_v <- ann_out[["export"]]
  s_ij <- imp - old_imp
  s_ej <- exp_v - old_exp
  data.table::set(ann_out, j = "old_import", value = old_imp)
  data.table::set(ann_out, j = "old_export", value = old_exp)
  data.table::set(ann_out, j = "old_ratio", value = old_rat)
  data.table::set(
    ann_out,
    j = "seam_import_ratio",
    value = .cbs_diag_safe_ratio(imp, old_imp)
  )
  data.table::set(
    ann_out,
    j = "seam_export_ratio",
    value = .cbs_diag_safe_ratio(exp_v, old_exp)
  )
  data.table::set(ann_out, j = "seam_import_jump", value = s_ij)
  data.table::set(ann_out, j = "seam_export_jump", value = s_ej)

  ov_mask <- ann_out[["year"]] %in% ov_yrs & (!is.na(old_imp) | !is.na(old_exp))
  items_out <- data.table::copy(items)
  n_it <- nrow(items_out)
  n_ov <- integer(n_it)
  old_pr <- rep(NA_real_, n_it)
  s_ir <- rep(NA_real_, n_it)
  s_er <- rep(NA_real_, n_it)
  s_ij_m <- rep(NA_real_, n_it)
  s_ej_m <- rep(NA_real_, n_it)

  if (any(ov_mask)) {
    ov_i <- which(ov_mask)
    oi_v <- old_imp[ov_i]
    oe_v <- old_exp[ov_i]
    ni_v <- imp[ov_i]
    ne_v <- exp_v[ov_i]
    ij_v <- s_ij[ov_i]
    ej_v <- s_ej[ov_i]
    ov_dt <- data.table::data.table(
      item_cbs_code = ann_out[["item_cbs_code"]][ov_i],
      .n = 1L,
      .oi = data.table::fcoalesce(oi_v, 0),
      .oe = data.table::fcoalesce(oe_v, 0),
      .ni = data.table::fcoalesce(ni_v, 0),
      .ne = data.table::fcoalesce(ne_v, 0),
      .ij = data.table::fcoalesce(ij_v, 0),
      .ij_n = as.integer(!is.na(ij_v)),
      .ej = data.table::fcoalesce(ej_v, 0),
      .ej_n = as.integer(!is.na(ej_v))
    )
    ov_agg <- ov_dt[,
      lapply(.SD, sum),
      by = "item_cbs_code",
      .SDcols = c(
        ".n",
        ".oi",
        ".oe",
        ".ni",
        ".ne",
        ".ij",
        ".ij_n",
        ".ej",
        ".ej_n"
      )
    ]
    hit_i <- match(ov_agg[["item_cbs_code"]], items_out[["item_cbs_code"]])
    ok_h <- !is.na(hit_i)
    if (any(ok_h)) {
      hp <- hit_i[ok_h]
      n_ov[hp] <- as.integer(ov_agg[[".n"]][ok_h])
      old_pr[hp] <- .cbs_diag_safe_ratio(
        ov_agg[[".oi"]][ok_h],
        ov_agg[[".oe"]][ok_h]
      )
      s_ir[hp] <- .cbs_diag_safe_ratio(
        ov_agg[[".ni"]][ok_h],
        ov_agg[[".oi"]][ok_h]
      )
      s_er[hp] <- .cbs_diag_safe_ratio(
        ov_agg[[".ne"]][ok_h],
        ov_agg[[".oe"]][ok_h]
      )
      ij_n <- ov_agg[[".ij_n"]][ok_h]
      ej_n <- ov_agg[[".ej_n"]][ok_h]
      s_ij_m[hp] <- data.table::fifelse(
        ij_n > 0L,
        ov_agg[[".ij"]][ok_h] / ij_n,
        NaN
      )
      s_ej_m[hp] <- data.table::fifelse(
        ej_n > 0L,
        ov_agg[[".ej"]][ok_h] / ej_n,
        NaN
      )
    }
  }

  data.table::set(items_out, j = "n_overlap_years", value = n_ov)
  data.table::set(items_out, j = "old_pooled_ratio", value = old_pr)
  data.table::set(items_out, j = "seam_import_ratio", value = s_ir)
  data.table::set(items_out, j = "seam_export_ratio", value = s_er)
  data.table::set(items_out, j = "seam_import_jump", value = s_ij_m)
  data.table::set(items_out, j = "seam_export_jump", value = s_ej_m)

  list(annual = ann_out, items = items_out)
}

.cbs_diag_attach_labels <- function(dt, labels) {
  hit <- match(dt[["item_cbs_code"]], labels[["item_cbs_code"]])
  data.table::set(dt, j = "item_cbs", value = labels[["item_cbs"]][hit])
  nms <- setdiff(names(dt), "item_cbs")
  ic_pos <- match("item_cbs_code", nms)
  before <- nms[seq_len(ic_pos)]
  after <- if (ic_pos < length(nms)) {
    nms[seq.int(ic_pos + 1L, length(nms))]
  } else {
    character(0)
  }
  data.table::setcolorder(dt, c(before, "item_cbs", after))
  dt
}

.cbs_diag_item_long <- function(df, code) {
  tibble::as_tibble(df) |>
    dplyr::filter(
      as.integer(.data$item_cbs_code) == .env$code,
      is.finite(.data$value)
    ) |>
    dplyr::mutate(year = as.integer(.data$year)) |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("year", "element")
    )
}

.cbs_diag_elements_wide <- function(long_df) {
  if (nrow(long_df) == 0L) {
    return(tibble::tibble(
      year = integer(),
      import = double(),
      export = double(),
      excess = double(),
      import_export_ratio = double()
    ))
  }
  long_df |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0
    ) |>
    ensure_columns(tibble::tibble(import = double(), export = double())) |>
    dplyr::mutate(
      import = dplyr::coalesce(.data$import, 0),
      export = dplyr::coalesce(.data$export, 0),
      excess = .data$import - .data$export,
      import_export_ratio = .cbs_diag_safe_ratio(.data$import, .data$export)
    ) |>
    dplyr::relocate("year", .before = 1L) |>
    dplyr::arrange(.data$year)
}

.cbs_diag_element_deltas <- function(new_long, old_long, overlap_years) {
  ov_yrs <- as.integer(overlap_years)
  new_ov <- dplyr::filter(new_long, .data$year %in% .env$ov_yrs)
  old_ov <- dplyr::filter(old_long, .data$year %in% .env$ov_yrs)
  n_new_yrs <- length(unique(new_ov$year))
  n_old_yrs <- length(unique(old_ov$year))
  if (n_new_yrs == 0L && n_old_yrs == 0L) {
    return(tibble::tibble(
      element = character(),
      new_mean = double(),
      old_mean = double(),
      delta = double(),
      new_over_old = double()
    ))
  }
  n_new <- if (n_new_yrs > 0L) {
    dplyr::summarise(
      new_ov,
      new_mean = sum(.data$value) / .env$n_new_yrs,
      .by = "element"
    )
  } else {
    tibble::tibble(element = character(), new_mean = double())
  }
  n_old <- if (n_old_yrs > 0L) {
    dplyr::summarise(
      old_ov,
      old_mean = sum(.data$value) / .env$n_old_yrs,
      .by = "element"
    )
  } else {
    tibble::tibble(element = character(), old_mean = double())
  }
  dplyr::full_join(n_new, n_old, by = "element") |>
    dplyr::mutate(
      delta = dplyr::coalesce(.data$new_mean, 0) -
        dplyr::coalesce(.data$old_mean, 0),
      new_over_old = .cbs_diag_safe_ratio(.data$new_mean, .data$old_mean)
    ) |>
    dplyr::arrange(dplyr::desc(abs(.data$delta)))
}

.cbs_diag_item_labels <- function(df) {
  if (!rlang::has_name(df, "item_cbs")) {
    return(NULL)
  }
  ic <- as.integer(df[["item_cbs_code"]])
  lbl <- df[["item_cbs"]]
  keep <- !is.na(ic) & !is.na(lbl)
  if (!any(keep)) {
    return(data.table::data.table(
      item_cbs_code = integer(),
      item_cbs = lbl[0L]
    ))
  }
  ic_k <- ic[keep]
  first_k <- !duplicated(ic_k)
  data.table::data.table(
    item_cbs_code = ic_k[first_k],
    item_cbs = lbl[keep][first_k]
  )
}

.cbs_diag_safe_ratio <- function(num, den) {
  n <- max(length(num), length(den))
  if (n == 0L) {
    return(numeric(0))
  }
  if (length(num) == 1L && n > 1L) {
    num <- rep(num, n)
  }
  if (length(den) == 1L && n > 1L) {
    den <- rep(den, n)
  }
  out <- rep(NA_real_, n)
  ok <- !is.na(num) & !is.na(den)
  nz <- ok & den != 0
  if (any(nz)) {
    out[nz] <- num[nz] / den[nz]
  }
  zp <- ok & den == 0 & num > 0
  if (any(zp)) {
    out[zp] <- Inf
  }
  zn <- ok & den == 0 & num < 0
  if (any(zn)) {
    out[zn] <- -Inf
  }
  out
}

.cbs_diag_empty_annual <- function(with_old, with_label = FALSE) {
  base <- tibble::tibble(
    import = double(),
    export = double(),
    item_cbs_code = integer(),
    year = integer(),
    excess = double(),
    abs_excess = double(),
    import_export_ratio = double(),
    flag_ratio = logical(),
    flag_excess = logical(),
    flagged = logical()
  )
  if (with_label) {
    base <- tibble::add_column(
      base,
      item_cbs = character(),
      .after = "item_cbs_code"
    )
  }
  if (!with_old) {
    return(base)
  }
  dplyr::mutate(
    base,
    old_import = double(),
    old_export = double(),
    old_ratio = double(),
    seam_import_ratio = double(),
    seam_export_ratio = double(),
    seam_import_jump = double(),
    seam_export_jump = double()
  )
}

.cbs_diag_empty_items <- function(with_old, with_label = FALSE) {
  base <- tibble::tibble(
    item_cbs_code = integer(),
    n_years = integer(),
    mean_import = double(),
    mean_export = double(),
    mean_excess = double(),
    cum_excess = double(),
    pooled_ratio = double(),
    min_ratio = double(),
    max_ratio = double(),
    n_years_ratio_flag = integer(),
    n_years_excess_flag = integer(),
    flagged_ratio = logical(),
    flagged_excess = logical(),
    flagged = logical(),
    flagged_any_year = logical()
  )
  if (with_label) {
    base <- tibble::add_column(
      base,
      item_cbs = character(),
      .after = "item_cbs_code"
    )
  }
  if (!with_old) {
    return(base)
  }
  dplyr::mutate(
    base,
    n_overlap_years = integer(),
    old_pooled_ratio = double(),
    seam_import_ratio = double(),
    seam_export_ratio = double(),
    seam_import_jump = double(),
    seam_export_jump = double()
  )
}

# -- Mechanism diagnostic helpers (whep#1584) ----------------------------------

.cbs_mech_options <- function(options) {
  if (!is.list(options)) {
    cli::cli_abort(
      "{.arg options} must be a named list.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  defaults <- list(
    items = NULL,
    overlap_years = .fbs_overlap_years(),
    ratio_bounds = c(0.85, 1.15),
    excess_threshold = 1e6,
    spike_share = 0.50,
    non_food_share = 0.50,
    factor_ratio = 1.35
  )
  if (length(options) > 0L) {
    nms <- names(options)
    if (is.null(nms) || any(!nzchar(nms))) {
      cli::cli_abort(
        "All entries in {.arg options} must be named.",
        class = "whep_cbs_trade_diag_invalid_arg"
      )
    }
    bad <- setdiff(nms, names(defaults))
    if (length(bad) > 0L) {
      cli::cli_abort(
        "Unknown {.arg options} key{?s}: {.field {bad}}.",
        class = "whep_cbs_trade_diag_invalid_arg"
      )
    }
    for (nm in nms) {
      defaults[[nm]] <- options[[nm]]
    }
  }
  .cbs_diag_validate_bounds(defaults$ratio_bounds, defaults$excess_threshold)
  defaults$overlap_years <- .cbs_diag_validate_overlap(
    defaults$overlap_years,
    "options$overlap_years"
  )
  if (!is.null(defaults$items)) {
    if (
      !is.numeric(defaults$items) ||
        length(defaults$items) == 0L ||
        any(!is.finite(defaults$items))
    ) {
      cli::cli_abort(
        "{.field options$items} must be finite numeric codes or {.code NULL}.",
        class = "whep_cbs_trade_diag_invalid_arg"
      )
    }
    defaults$items <- as.integer(defaults$items)
  }
  .cbs_mech_check_unit_prob(defaults$spike_share, "options$spike_share")
  .cbs_mech_check_unit_prob(defaults$non_food_share, "options$non_food_share")
  bad_fr <- !is.numeric(defaults$factor_ratio) ||
    length(defaults$factor_ratio) != 1L ||
    !is.finite(defaults$factor_ratio) ||
    defaults$factor_ratio <= 1
  if (bad_fr) {
    cli::cli_abort(
      "{.field options$factor_ratio} must be a single finite number > 1.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  defaults
}

.cbs_mech_check_unit_prob <- function(val, label) {
  bad <- !is.numeric(val) ||
    length(val) != 1L ||
    !is.finite(val) ||
    val <= 0 ||
    val > 1
  if (bad) {
    cli::cli_abort(
      "{.field {label}} must be a single finite number in (0, 1].",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  invisible(NULL)
}

.cbs_mech_polity_vec <- function(df, arg_name) {
  if (rlang::has_name(df, "polity_code")) {
    return(as.character(df[["polity_code"]]))
  }
  if (rlang::has_name(df, "reporting_polity_code")) {
    return(as.character(df[["reporting_polity_code"]]))
  }
  cli::cli_abort(
    c(
      "Missing required polity column in {.arg {arg_name}}.",
      "x" = "Expected {.field polity_code} or {.field reporting_polity_code}."
    ),
    class = "whep_cbs_trade_diag_missing_cols"
  )
}

.cbs_mech_prep_fbs <- function(df, arg_name, items, validate = TRUE) {
  if (validate) {
    .cbs_diag_validate_frame(df, arg_name)
  }
  pol <- .cbs_mech_polity_vec(df, arg_name)
  ic <- as.integer(df[["item_cbs_code"]])
  yr <- as.integer(df[["year"]])
  el <- as.character(df[["element"]])
  val <- as.double(df[["value"]])
  has_lbl <- rlang::has_name(df, "item_cbs")
  has_unit <- rlang::has_name(df, "unit")

  if (!is.null(items)) {
    keep <- ic %in% items
    out <- data.table::data.table(
      year = yr[keep],
      polity_code = pol[keep],
      item_cbs_code = ic[keep],
      element = el[keep],
      value = val[keep]
    )
    if (has_lbl) {
      data.table::set(out, j = "item_cbs", value = df[["item_cbs"]][keep])
    }
    if (has_unit) {
      data.table::set(out, j = "unit", value = df[["unit"]][keep])
    }
    return(out)
  }

  out <- data.table::data.table(
    year = yr,
    polity_code = pol,
    item_cbs_code = ic,
    element = el,
    value = val
  )
  if (has_lbl) {
    data.table::set(out, j = "item_cbs", value = df[["item_cbs"]])
  }
  if (has_unit) {
    data.table::set(out, j = "unit", value = df[["unit"]])
  }
  out
}

.cbs_mech_prep_trade <- function(trade_totals, fbs_new) {
  if (!is.data.frame(trade_totals)) {
    cli::cli_abort(
      "{.arg trade_totals} must be a data frame or tibble.",
      class = "whep_cbs_trade_diag_invalid_arg"
    )
  }
  req <- c("year", "item_trade_code", "element", "value")
  missing <- req[!rlang::has_name(trade_totals, req)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Missing {length(missing)} required column{?s} in {.arg trade_totals}.",
        "x" = "Not found: {.field {missing}}."
      ),
      class = "whep_cbs_trade_diag_missing_cols"
    )
  }
  if (rlang::has_name(trade_totals, "unit")) {
    .abort_if_units_mixed(trade_totals, "trade_totals")
    .cbs_diag_check_unit_match(fbs_new, trade_totals)
  }
  pol <- .cbs_mech_polity_vec(trade_totals, "trade_totals")
  el <- as.character(trade_totals[["element"]])
  val <- as.double(trade_totals[["value"]])
  keep <- !is.na(el) & (el == "import" | el == "export") & is.finite(val)
  data.table::data.table(
    year = as.integer(trade_totals[["year"]][keep]),
    polity_code = pol[keep],
    item_trade_code = as.integer(trade_totals[["item_trade_code"]][keep]),
    element = el[keep],
    value = val[keep]
  )
}

.cbs_mech_prep_map <- function(trade_map, items) {
  if (is.null(trade_map)) {
    out <- .cbs_mech_default_map()
  } else {
    if (!is.data.frame(trade_map)) {
      cli::cli_abort(
        "{.arg trade_map} must be a data frame or tibble.",
        class = "whep_cbs_trade_diag_invalid_arg"
      )
    }
    req <- c("item_cbs_code", "item_trade_code", "trade_class")
    missing <- req[!rlang::has_name(trade_map, req)]
    if (length(missing) > 0L) {
      cli::cli_abort(
        c(
          "Missing {length(missing)} required column{?s} in {.arg trade_map}.",
          "x" = "Not found: {.field {missing}}."
        ),
        class = "whep_cbs_trade_diag_missing_cols"
      )
    }
    out <- tibble::as_tibble(trade_map) |>
      dplyr::transmute(
        item_cbs_code = as.integer(.data$item_cbs_code),
        item_trade_code = as.integer(.data$item_trade_code),
        trade_class = as.character(.data$trade_class)
      ) |>
      dplyr::filter(
        !is.na(.data$item_cbs_code),
        !is.na(.data$item_trade_code),
        !is.na(.data$trade_class)
      ) |>
      dplyr::distinct(
        .data$item_cbs_code,
        .data$item_trade_code,
        .keep_all = TRUE
      )
  }
  if (!is.null(items)) {
    out <- dplyr::filter(out, .data$item_cbs_code %in% .env$items)
  }
  out
}

.cbs_mech_default_map <- function() {
  cbs_lut <- whep::items_full |>
    dplyr::distinct(.data$item_cbs, .data$item_cbs_code)
  whep::cbs_trade_codes |>
    dplyr::left_join(cbs_lut, by = "item_cbs") |>
    dplyr::filter(!is.na(.data$item_cbs_code), !is.na(.data$item_code_trade)) |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_trade_code = as.integer(.data$item_code_trade),
      trade_class = .cbs_mech_trade_class(
        .data$item_trade,
        as.integer(.data$item_code_trade)
      )
    ) |>
    dplyr::distinct(
      .data$item_cbs_code,
      .data$item_trade_code,
      .keep_all = TRUE
    )
}

.cbs_mech_trade_class <- function(label, code) {
  low <- stringr::str_to_lower(dplyr::coalesce(label, ""))
  raw_codes <- c(156L, 157L, 161L, 254L, 256L, 265L, 339L, 403L, 460L)
  starch_pat <- paste0(
    "starch|flour|tapioca|cassava dried|cassava, dry|bran|",
    "dehydrat|dried|meal|cake|powder|whey|extract|malt|paste|concentrat"
  )
  proc_pat <- paste0(
    "frozen|canned|preserv|prepar|vinegar|juice|homogen|cheese|",
    "butter|\\boils?\\b(?!\\s+(?:palm\\s+fruit|seeds?\\b))|wine|beer|",
    "\\bsugars?\\b(?!\\s+(?:cane|beets?|crops?)\\b)|syrup|jam|pickle|",
    "roasted|pulp|peeled|shelled|substitute"
  )
  dplyr::case_when(
    code %in% raw_codes ~ "fresh",
    stringr::str_detect(low, starch_pat) ~ "starch_derived",
    stringr::str_detect(low, proc_pat) ~ "processed",
    .default = "fresh"
  )
}

.cbs_mech_join_trade <- function(trade_df, map_df, item_codes) {
  map_sub <- data.table::as.data.table(map_df)[
    map_df[["item_cbs_code"]] %in% item_codes
  ]
  if (nrow(map_sub) == 0L || nrow(trade_df) == 0L) {
    return(data.table::data.table(
      item_cbs_code = integer(),
      year = integer(),
      polity_code = character(),
      trade_class = character(),
      element = character(),
      value = double()
    ))
  }
  tr_dt <- if (data.table::is.data.table(trade_df)) {
    trade_df
  } else {
    data.table::as.data.table(trade_df)
  }
  joined <- map_sub[
    tr_dt,
    on = "item_trade_code",
    nomatch = 0L,
    allow.cartesian = TRUE
  ]
  if (nrow(joined) == 0L) {
    return(data.table::data.table(
      item_cbs_code = integer(),
      year = integer(),
      polity_code = character(),
      trade_class = character(),
      element = character(),
      value = double()
    ))
  }
  joined[,
    lapply(.SD, sum),
    by = c("item_cbs_code", "year", "polity_code", "trade_class", "element"),
    .SDcols = "value"
  ]
}

.cbs_mech_pivot_wide_dt <- function(df, keep_el, out_names = keep_el) {
  el <- df[["element"]]
  val <- df[["value"]]
  hit <- data.table::chmatch(el, keep_el, nomatch = 0L)
  keep <- hit > 0L & is.finite(val)
  if (!any(keep)) {
    out <- data.table::data.table(
      item_cbs_code = integer(),
      year = integer(),
      polity_code = character()
    )
    for (nm in out_names) {
      data.table::set(out, j = nm, value = double())
    }
    return(out)
  }
  hit_k <- hit[keep]
  val_k <- val[keep]
  dt <- data.table::data.table(
    item_cbs_code = df[["item_cbs_code"]][keep],
    year = df[["year"]][keep],
    polity_code = df[["polity_code"]][keep]
  )
  for (i in seq_along(keep_el)) {
    data.table::set(
      dt,
      j = out_names[[i]],
      value = data.table::fifelse(hit_k == i, val_k, 0)
    )
  }
  dt[,
    lapply(.SD, sum),
    by = c("item_cbs_code", "year", "polity_code"),
    .SDcols = out_names
  ]
}

.cbs_mech_polities <- function(new_df, old_df, trade_mapped) {
  keep_el <- c("import", "export", "food", "feed", "processing", "other_uses")
  out <- .cbs_mech_pivot_wide_dt(new_df, keep_el)
  data.table::set(out, j = "in_fbs_new", value = rep(TRUE, nrow(out)))

  active_yrs <- unique(out[["year"]])
  active_items <- unique(out[["item_cbs_code"]])
  join_k <- c("item_cbs_code", "year", "polity_code")

  if (!is.null(old_df)) {
    ok_old <- old_df[["item_cbs_code"]] %in%
      active_items &
      old_df[["year"]] %in% active_yrs
    old_wide <- .cbs_mech_pivot_wide_dt(
      old_df[ok_old],
      c("import", "export"),
      c("old_import", "old_export")
    )
    out <- merge(out, old_wide, by = join_k, all = TRUE, sort = FALSE)
  }

  if (!is.null(trade_mapped) && nrow(trade_mapped) > 0L) {
    ok_tr <- trade_mapped[["item_cbs_code"]] %in%
      active_items &
      trade_mapped[["year"]] %in% active_yrs
    tr_wide <- .cbs_mech_pivot_wide_dt(
      trade_mapped[ok_tr],
      c("import", "export"),
      c("raw_import", "raw_export")
    )
    out <- merge(out, tr_wide, by = join_k, all = TRUE, sort = FALSE)
  } else if (!is.null(trade_mapped)) {
    data.table::set(out, j = "raw_import", value = rep(NA_real_, nrow(out)))
    data.table::set(out, j = "raw_export", value = rep(NA_real_, nrow(out)))
  }

  data.table::set(
    out,
    j = "in_fbs_new",
    value = data.table::fcoalesce(out[["in_fbs_new"]], FALSE)
  )
  for (col in keep_el) {
    v <- out[[col]]
    if (anyNA(v)) {
      data.table::set(out, j = col, value = data.table::fcoalesce(v, 0))
    }
  }

  imp <- out[["import"]]
  exp_v <- out[["export"]]
  nf <- out[["feed"]] + out[["processing"]] + out[["other_uses"]]
  tot_d <- out[["food"]] + nf
  data.table::set(out, j = "excess", value = imp - exp_v)
  data.table::set(
    out,
    j = "non_food_share",
    value = .cbs_diag_safe_ratio(nf, tot_d)
  )

  if (!is.null(old_df)) {
    data.table::set(out, j = "import_jump", value = imp - out[["old_import"]])
    data.table::set(out, j = "export_jump", value = exp_v - out[["old_export"]])
  }
  if (!is.null(trade_mapped)) {
    data.table::set(
      out,
      j = "import_over_raw",
      value = .cbs_diag_safe_ratio(imp, out[["raw_import"]])
    )
    data.table::set(
      out,
      j = "export_over_raw",
      value = .cbs_diag_safe_ratio(exp_v, out[["raw_export"]])
    )
  }

  col_ord <- c(
    keep_el,
    "item_cbs_code",
    "year",
    "polity_code",
    "in_fbs_new",
    if (!is.null(old_df)) c("old_import", "old_export"),
    if (!is.null(trade_mapped)) c("raw_import", "raw_export"),
    "excess",
    "non_food_share",
    if (!is.null(old_df)) c("import_jump", "export_jump"),
    if (!is.null(trade_mapped)) c("import_over_raw", "export_over_raw")
  )
  data.table::setcolorder(out, col_ord)
  data.table::setorderv(
    out,
    c("item_cbs_code", "year", "import"),
    order = c(1L, 1L, -1L),
    na.last = TRUE
  )
  out
}

.cbs_mech_top_per_key <- function(dt, key_cols, pol_col, val_col) {
  vals <- dt[[val_col]]
  pols <- dt[[pol_col]]
  ok <- !is.na(vals) & vals > 0 & !is.na(pols)
  if (!any(ok)) {
    out <- dt[0L, key_cols, with = FALSE]
    data.table::set(out, j = ".top_pol", value = character(0))
    return(out)
  }
  sub <- dt[ok, c(key_cols, pol_col, val_col), with = FALSE]
  data.table::setorderv(
    sub,
    c(key_cols, val_col),
    order = c(rep(1L, length(key_cols)), -1L),
    na.last = TRUE
  )
  sub <- unique(sub, by = key_cols)
  out <- sub[, key_cols, with = FALSE]
  data.table::set(out, j = ".top_pol", value = sub[[pol_col]])
  out
}

.cbs_mech_agg_ann_share <- function(sub_dt, val_col, already_sorted = FALSE) {
  if (nrow(sub_dt) == 0L) {
    return(data.table::data.table(
      item_cbs_code = integer(),
      share = double(),
      polity = character()
    ))
  }
  if (!already_sorted) {
    work <- sub_dt[,
      c("item_cbs_code", "year", "polity_code", val_col),
      with = FALSE
    ]
    data.table::setorderv(
      work,
      c("item_cbs_code", "year", val_col),
      order = c(1L, 1L, -1L),
      na.last = TRUE
    )
  } else {
    work <- sub_dt
  }
  ic <- work[["item_cbs_code"]]
  yr <- work[["year"]]
  vv <- work[[val_col]]
  pol <- work[["polity_code"]]
  n <- length(ic)
  gid <- data.table::rleid(ic, yr)
  first_pos <- if (n == 1L) {
    1L
  } else {
    c(1L, which(gid[-1L] != gid[-n]) + 1L)
  }

  vv_fin <- data.table::fifelse(is.finite(vv), vv, 0)
  tot_v <- as.numeric(rowsum(vv_fin, gid, reorder = FALSE))
  max_v <- pmax(0, vv_fin[first_pos])
  top_pol <- data.table::fifelse(
    is.finite(vv[first_pos]) & vv[first_pos] > 0 & !is.na(pol[first_pos]),
    pol[first_pos],
    NA_character_
  )
  # Only scan fallback rows if top row had NA polity with positive value.
  need_fb <- which(is.na(top_pol) & max_v > 0)
  if (length(need_fb) > 0L) {
    max_v[need_fb] <- 0
    fb_mask <- gid %in% need_fb & !is.na(pol) & is.finite(vv) & vv > 0
    if (any(fb_mask)) {
      fb_pos <- which(fb_mask)
      fb_g <- gid[fb_pos]
      first_fb <- !duplicated(fb_g)
      hit_g <- fb_g[first_fb]
      hit_pos <- fb_pos[first_fb]
      top_pol[hit_g] <- pol[hit_pos]
      max_v[hit_g] <- vv[hit_pos]
    }
  }

  ann <- data.table::data.table(
    item_cbs_code = ic[first_pos],
    .max_v = max_v,
    .share = .cbs_diag_safe_ratio(max_v, tot_v),
    .top_pol = top_pol
  )
  ok_sh <- is.finite(ann[[".share"]])
  sh_dt <- data.table::data.table(
    item_cbs_code = ann[["item_cbs_code"]],
    .sh_sum = data.table::fifelse(ok_sh, ann[[".share"]], 0),
    .sh_n = as.integer(ok_sh)
  )
  sh_agg <- sh_dt[,
    lapply(.SD, sum),
    by = "item_cbs_code",
    .SDcols = c(".sh_sum", ".sh_n")
  ]
  top_it <- .cbs_mech_top_per_key(ann, "item_cbs_code", ".top_pol", ".max_v")
  hit_it <- match(sh_agg[["item_cbs_code"]], top_it[["item_cbs_code"]])
  data.table::data.table(
    item_cbs_code = sh_agg[["item_cbs_code"]],
    share = data.table::fifelse(
      sh_agg[[".sh_n"]] > 0L,
      sh_agg[[".sh_sum"]] / sh_agg[[".sh_n"]],
      NA_real_
    ),
    polity = top_it[[".top_pol"]][hit_it]
  )
}

.cbs_mech_polity_stats <- function(
  polities,
  has_old,
  has_trade,
  overlap_years
) {
  ov_yrs <- as.integer(overlap_years)
  act <- polities[polities[["in_fbs_new"]]]
  imp_res <- .cbs_mech_agg_ann_share(act, "import", already_sorted = TRUE)
  data.table::setnames(
    imp_res,
    c("share", "polity"),
    c("top_import_share", "top_import_polity")
  )

  if (has_old) {
    jmp_mask <- polities[["year"]] %in%
      ov_yrs &
      !is.na(polities[["import_jump"]])
    if (any(jmp_mask)) {
      jmp_dt <- polities[
        jmp_mask,
        c("item_cbs_code", "year", "polity_code"),
        with = FALSE
      ]
      data.table::set(
        jmp_dt,
        j = ".pos_jump",
        value = pmax(polities[["import_jump"]][jmp_mask], 0)
      )
      jmp_res <- .cbs_mech_agg_ann_share(jmp_dt, ".pos_jump")
      data.table::setnames(
        jmp_res,
        c("share", "polity"),
        c("top_jump_share", "top_jump_polity")
      )
    } else {
      jmp_res <- data.table::data.table(
        item_cbs_code = integer(),
        top_jump_share = double(),
        top_jump_polity = character()
      )
    }
  } else {
    jmp_res <- data.table::data.table(
      item_cbs_code = integer(),
      top_jump_share = double(),
      top_jump_polity = character()
    )
  }

  gaps <- .cbs_mech_missing_gaps(polities, has_old, has_trade, ov_yrs)

  out <- data.table::copy(imp_res)
  hit_j <- match(out[["item_cbs_code"]], jmp_res[["item_cbs_code"]])
  data.table::set(
    out,
    j = "top_jump_share",
    value = jmp_res[["top_jump_share"]][hit_j]
  )
  data.table::set(
    out,
    j = "top_jump_polity",
    value = jmp_res[["top_jump_polity"]][hit_j]
  )
  hit_g <- match(out[["item_cbs_code"]], gaps[["item_cbs_code"]])
  data.table::set(
    out,
    j = "missing_polity_import_gap",
    value = data.table::fcoalesce(
      gaps[["missing_polity_import_gap"]][hit_g],
      0
    )
  )
  data.table::set(
    out,
    j = "missing_polity_export_gap",
    value = data.table::fcoalesce(
      gaps[["missing_polity_export_gap"]][hit_g],
      0
    )
  )
  data.table::set(
    out,
    j = "top_missing_polity",
    value = gaps[["top_missing_polity"]][hit_g]
  )
  data.table::set(
    out,
    j = "top_polity_code",
    value = data.table::fcoalesce(
      out[["top_jump_polity"]],
      out[["top_import_polity"]]
    )
  )
  out
}

.cbs_mech_missing_gaps <- function(polities, has_old, has_trade, ov_yrs) {
  if (!has_old && !has_trade) {
    return(data.table::data.table(
      item_cbs_code = integer(),
      missing_polity_import_gap = double(),
      missing_polity_export_gap = double(),
      top_missing_polity = character()
    ))
  }
  act <- polities[polities[["in_fbs_new"]]]
  iy_u <- unique(act[, c("item_cbs_code", "year"), with = FALSE])
  iy_dt <- data.table::data.table(
    item_cbs_code = iy_u[["item_cbs_code"]],
    n_all_yrs = 1L,
    n_ov_yrs = as.integer(iy_u[["year"]] %in% ov_yrs)
  )
  n_yrs_dt <- iy_dt[,
    lapply(.SD, sum),
    by = "item_cbs_code",
    .SDcols = c("n_all_yrs", "n_ov_yrs")
  ]
  absent <- polities[!polities[["in_fbs_new"]]]
  if (nrow(absent) == 0L) {
    return(data.table::data.table(
      item_cbs_code = n_yrs_dt[["item_cbs_code"]],
      missing_polity_import_gap = rep(0, nrow(n_yrs_dt)),
      missing_polity_export_gap = rep(0, nrow(n_yrs_dt)),
      top_missing_polity = rep(NA_character_, nrow(n_yrs_dt))
    ))
  }

  if (has_trade) {
    m_imp <- if (has_old) {
      data.table::fcoalesce(absent[["raw_import"]], absent[["old_import"]], 0)
    } else {
      data.table::fcoalesce(absent[["raw_import"]], 0)
    }
    m_exp <- if (has_old) {
      data.table::fcoalesce(absent[["raw_export"]], absent[["old_export"]], 0)
    } else {
      data.table::fcoalesce(absent[["raw_export"]], 0)
    }
    sub <- data.table::data.table(
      item_cbs_code = absent[["item_cbs_code"]],
      polity_code = absent[["polity_code"]],
      .m_imp = m_imp,
      .m_exp = m_exp
    )
    den_col <- "n_all_yrs"
  } else {
    ov_m <- absent[["year"]] %in% ov_yrs
    sub <- data.table::data.table(
      item_cbs_code = absent[["item_cbs_code"]][ov_m],
      polity_code = absent[["polity_code"]][ov_m],
      .m_imp = data.table::fcoalesce(absent[["old_import"]][ov_m], 0),
      .m_exp = data.table::fcoalesce(absent[["old_export"]][ov_m], 0)
    )
    den_col <- "n_ov_yrs"
  }

  if (nrow(sub) == 0L) {
    return(data.table::data.table(
      item_cbs_code = n_yrs_dt[["item_cbs_code"]],
      missing_polity_import_gap = rep(0, nrow(n_yrs_dt)),
      missing_polity_export_gap = rep(0, nrow(n_yrs_dt)),
      top_missing_polity = rep(NA_character_, nrow(n_yrs_dt))
    ))
  }
  gap_sum <- sub[,
    lapply(.SD, sum, na.rm = TRUE),
    by = "item_cbs_code",
    .SDcols = c(".m_imp", ".m_exp")
  ]
  # Sum cumulative missing imports per year-aware polity_code via vctrs/rowsum
  # rather than a year-free `by = c("item_cbs_code", "polity_code")` grouping.
  key_tbl <- tibble::new_tibble(
    list(
      item_cbs_code = sub[["item_cbs_code"]],
      polity_code = sub[["polity_code"]]
    ),
    nrow = nrow(sub)
  )
  gid <- vctrs::vec_group_id(key_tbl)
  u_loc <- vctrs::vec_unique_loc(key_tbl)
  imp_sum <- as.numeric(rowsum(
    sub[[".m_imp"]],
    gid,
    reorder = FALSE,
    na.rm = TRUE
  ))
  pol_sum <- data.table::data.table(
    item_cbs_code = sub[["item_cbs_code"]][u_loc],
    polity_code = sub[["polity_code"]][u_loc],
    .m_imp = imp_sum
  )
  gap_top <- .cbs_mech_top_per_key(
    pol_sum,
    "item_cbs_code",
    "polity_code",
    ".m_imp"
  )
  hit_s <- match(n_yrs_dt[["item_cbs_code"]], gap_sum[["item_cbs_code"]])
  hit_t <- match(n_yrs_dt[["item_cbs_code"]], gap_top[["item_cbs_code"]])
  den <- pmax(as.integer(n_yrs_dt[[den_col]]), 1L)
  data.table::data.table(
    item_cbs_code = n_yrs_dt[["item_cbs_code"]],
    missing_polity_import_gap = data.table::fcoalesce(
      gap_sum[[".m_imp"]][hit_s],
      0
    ) /
      den,
    missing_polity_export_gap = data.table::fcoalesce(
      gap_sum[[".m_exp"]][hit_s],
      0
    ) /
      den,
    top_missing_polity = gap_top[[".top_pol"]][hit_t]
  )
}

.cbs_mech_destinies <- function(polities, old_df, overlap_years) {
  dest_els <- c("food", "feed", "processing", "other_uses")
  has_old <- !is.null(old_df)
  ov_yrs <- as.integer(overlap_years)

  act <- polities[polities[["in_fbs_new"]]]
  n_act <- nrow(act)
  ic <- act[["item_cbs_code"]]
  w_jump <- if (has_old) {
    ij <- act[["import_jump"]]
    data.table::fifelse(
      act[["year"]] %in% ov_yrs & !is.na(ij),
      pmax(ij, 0),
      0
    )
  } else {
    double(n_act)
  }
  w_net <- pmax(act[["import"]] - act[["export"]], 0)
  w_imp <- pmax(act[["import"]], 0)

  w_dt <- data.table::data.table(
    item_cbs_code = ic,
    .wj = w_jump,
    .wn = w_net
  )
  w_sum <- w_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = "item_cbs_code",
    .SDcols = c(".wj", ".wn")
  ]
  hit_w <- match(ic, w_sum[["item_cbs_code"]])
  use_j <- w_sum[[".wj"]][hit_w] > 0
  use_n <- w_sum[[".wn"]][hit_w] > 0
  row_wt <- data.table::fifelse(
    use_j,
    w_jump,
    data.table::fifelse(use_n, w_net, w_imp)
  )

  tracked <- act[["food"]] +
    act[["feed"]] +
    act[["processing"]] +
    act[["other_uses"]]
  agg_in <- data.table::data.table(item_cbs_code = ic)
  sd_cols <- character(length(dest_els) * 3L)
  for (i in seq_along(dest_els)) {
    el <- dest_els[[i]]
    dv <- act[[el]]
    rs <- .cbs_diag_safe_ratio(dv, tracked)
    ok_rs <- !is.na(rs)
    c_val <- paste0("gv_", el)
    c_num <- paste0("wn_", el)
    c_den <- paste0("wd_", el)
    data.table::set(agg_in, j = c_val, value = data.table::fcoalesce(dv, 0))
    data.table::set(
      agg_in,
      j = c_num,
      value = data.table::fifelse(ok_rs, row_wt * rs, 0)
    )
    data.table::set(
      agg_in,
      j = c_den,
      value = data.table::fifelse(ok_rs, row_wt, 0)
    )
    sd_cols[(i - 1L) * 3L + 1L:3L] <- c(c_val, c_num, c_den)
  }
  agg_it <- agg_in[, lapply(.SD, sum), by = "item_cbs_code", .SDcols = sd_cols]

  n_it <- nrow(agg_it)
  it_codes <- agg_it[["item_cbs_code"]]
  tot_gv <- agg_it[["gv_food"]] +
    agg_it[["gv_feed"]] +
    agg_it[["gv_processing"]] +
    agg_it[["gv_other_uses"]]

  gv_vec <- numeric(n_it * 4L)
  gs_vec <- numeric(n_it * 4L)
  is_vec <- numeric(n_it * 4L)
  eff_mat <- matrix(NA_real_, nrow = n_it, ncol = 4L)
  for (i in seq_along(dest_els)) {
    el <- dest_els[[i]]
    gv_i <- agg_it[[paste0("gv_", el)]]
    gs_i <- .cbs_diag_safe_ratio(gv_i, tot_gv)
    is_i <- .cbs_diag_safe_ratio(
      agg_it[[paste0("wn_", el)]],
      agg_it[[paste0("wd_", el)]]
    )
    pos <- seq.int((i - 1L) * n_it + 1L, i * n_it)
    gv_vec[pos] <- gv_i
    gs_vec[pos] <- gs_i
    is_vec[pos] <- is_i
    eff_mat[, i] <- data.table::fcoalesce(is_i, gs_i)
  }

  long_dest <- data.table::data.table(
    item_cbs_code = rep(it_codes, times = 4L),
    element = rep(dest_els, each = n_it),
    global_value = gv_vec,
    global_share = gs_vec,
    importer_share = is_vec
  )
  # Match original per-item element order
  data.table::setorderv(long_dest, "item_cbs_code")

  if (has_old) {
    ov_delta <- .cbs_mech_dest_overlap_delta(act, old_df, dest_els, ov_yrs)
    hit_d <- ov_delta[
      long_dest[, c("item_cbs_code", "element"), with = FALSE],
      on = c("item_cbs_code", "element"),
      which = TRUE
    ]
    data.table::set(
      long_dest,
      j = "overlap_delta",
      value = ov_delta[["overlap_delta"]][hit_d]
    )
  }

  f_sh <- eff_mat[, 1L]
  fe_sh <- eff_mat[, 2L]
  pr_sh <- eff_mat[, 3L]
  ou_sh <- eff_mat[, 4L]
  all_na <- is.na(f_sh) & is.na(fe_sh) & is.na(pr_sh) & is.na(ou_sh)
  nf_sh <- data.table::fifelse(
    all_na,
    NA_real_,
    data.table::fcoalesce(fe_sh, 0) +
      data.table::fcoalesce(pr_sh, 0) +
      data.table::fcoalesce(ou_sh, 0)
  )
  dom <- rep("none", n_it)
  for (r in seq_len(n_it)) {
    dom[[r]] <- .cbs_mech_top_dest(dest_els, eff_mat[r, ])
  }

  item_dest <- data.table::data.table(
    item_cbs_code = it_codes,
    food_share = f_sh,
    feed_share = fe_sh,
    processing_share = pr_sh,
    other_uses_share = ou_sh,
    non_food_share = nf_sh,
    dominant_destiny = dom
  )

  list(
    long = tibble::new_tibble(as.list(long_dest), nrow = nrow(long_dest)),
    item = item_dest
  )
}

.cbs_mech_dest_overlap_delta <- function(act, old_df, dest_els, ov_yrs) {
  act_ov <- act[act[["year"]] %in% ov_yrs]
  if (nrow(act_ov) > 0L) {
    new_sum <- act_ov[,
      lapply(.SD, sum, na.rm = TRUE),
      by = "item_cbs_code",
      .SDcols = dest_els
    ]
    ny_u <- unique(act_ov[, c("item_cbs_code", "year"), with = FALSE])
    ny_cnt <- ny_u[, list(n_ny = .N), by = "item_cbs_code"]
    hit_ny <- match(new_sum[["item_cbs_code"]], ny_cnt[["item_cbs_code"]])
    n_ny <- ny_cnt[["n_ny"]][hit_ny]
    n_it <- nrow(new_sum)
    new_ov <- data.table::data.table(
      item_cbs_code = rep(new_sum[["item_cbs_code"]], times = 4L),
      element = rep(dest_els, each = n_it),
      new_val = unlist(as.list(new_sum)[dest_els], use.names = FALSE),
      n_ny = rep(as.integer(n_ny), times = 4L)
    )
  } else {
    new_ov <- data.table::data.table(
      item_cbs_code = integer(),
      element = character(),
      new_val = double(),
      n_ny = integer()
    )
  }

  ok_o_all <- old_df[["year"]] %in%
    ov_yrs &
    old_df[["element"]] %in% c("import", "export", dest_els) &
    is.finite(old_df[["value"]])
  ok_o <- ok_o_all & old_df[["element"]] %in% dest_els
  if (any(ok_o)) {
    old_sub <- old_df[ok_o]
    old_sum <- old_sub[,
      lapply(.SD, sum),
      by = c("item_cbs_code", "element"),
      .SDcols = "value"
    ]
    data.table::setnames(old_sum, "value", "old_val")
    oy_u <- unique(old_df[
      ok_o_all,
      c("item_cbs_code", "year"),
      with = FALSE
    ])
    oy_cnt <- oy_u[, list(n_oy = .N), by = "item_cbs_code"]
    hit_oy <- match(old_sum[["item_cbs_code"]], oy_cnt[["item_cbs_code"]])
    data.table::set(
      old_sum,
      j = "n_oy",
      value = as.integer(oy_cnt[["n_oy"]][hit_oy])
    )
  } else {
    old_sum <- data.table::data.table(
      item_cbs_code = integer(),
      element = character(),
      old_val = double(),
      n_oy = integer()
    )
  }

  joined <- merge(
    new_ov,
    old_sum,
    by = c("item_cbs_code", "element"),
    all = TRUE,
    sort = FALSE
  )
  nv <- data.table::fcoalesce(joined[["new_val"]], 0)
  nny <- pmax(data.table::fcoalesce(joined[["n_ny"]], 1L), 1L)
  ov <- data.table::fcoalesce(joined[["old_val"]], 0)
  noy <- pmax(data.table::fcoalesce(joined[["n_oy"]], 1L), 1L)
  data.table::data.table(
    item_cbs_code = joined[["item_cbs_code"]],
    element = joined[["element"]],
    overlap_delta = nv / nny - ov / noy
  )
}

.cbs_mech_trade_classes <- function(new_df, trade_mapped) {
  if (nrow(trade_mapped) == 0L) {
    return(.cbs_mech_empty_classes())
  }
  active_yrs <- unique(new_df[["year"]])
  tr_sub <- trade_mapped[trade_mapped[["year"]] %in% active_yrs]
  if (nrow(tr_sub) == 0L) {
    return(.cbs_mech_empty_classes())
  }

  el <- tr_sub[["element"]]
  val <- tr_sub[["value"]]
  rc_dt <- data.table::data.table(
    item_cbs_code = tr_sub[["item_cbs_code"]],
    trade_class = tr_sub[["trade_class"]],
    raw_import = data.table::fifelse(el == "import", val, 0),
    raw_export = data.table::fifelse(el == "export", val, 0)
  )
  raw_cls <- rc_dt[,
    lapply(.SD, sum),
    by = c("item_cbs_code", "trade_class"),
    .SDcols = c("raw_import", "raw_export")
  ]
  tot_cls <- raw_cls[["raw_import"]] + raw_cls[["raw_export"]]
  tot_it <- data.table::data.table(
    item_cbs_code = raw_cls[["item_cbs_code"]],
    .tot = tot_cls
  )[, lapply(.SD, sum), by = "item_cbs_code", .SDcols = ".tot"]
  hit_t <- match(raw_cls[["item_cbs_code"]], tot_it[["item_cbs_code"]])
  data.table::set(
    raw_cls,
    j = "raw_ratio",
    value = .cbs_diag_safe_ratio(
      raw_cls[["raw_import"]],
      raw_cls[["raw_export"]]
    )
  )
  data.table::set(
    raw_cls,
    j = "raw_share",
    value = .cbs_diag_safe_ratio(tot_cls, tot_it[[".tot"]][hit_t])
  )

  imp_fac <- .cbs_mech_fit_elem_both(new_df, tr_sub, "import")
  exp_fac <- .cbs_mech_fit_elem_both(new_df, tr_sub, "export")
  key_tc <- c("item_cbs_code", "trade_class")
  hit_i <- imp_fac[raw_cls[, key_tc, with = FALSE], on = key_tc, which = TRUE]
  hit_e <- exp_fac[raw_cls[, key_tc, with = FALSE], on = key_tc, which = TRUE]

  imp_f <- imp_fac[["factor"]][hit_i]
  exp_f <- exp_fac[["factor"]][hit_e]
  fd_imp_f <- imp_fac[["fd_factor"]][hit_i]
  fd_exp_f <- exp_fac[["fd_factor"]][hit_e]
  data.table::set(raw_cls, j = "import_factor", value = imp_f)
  data.table::set(raw_cls, j = "export_factor", value = exp_f)
  data.table::set(raw_cls, j = "fd_import_factor", value = fd_imp_f)
  data.table::set(raw_cls, j = "fd_export_factor", value = fd_exp_f)
  data.table::set(
    raw_cls,
    j = "factor_ratio",
    value = .cbs_mech_pos_ratio(imp_f, exp_f)
  )
  data.table::set(
    raw_cls,
    j = "fd_factor_ratio",
    value = .cbs_mech_pos_ratio(fd_imp_f, fd_exp_f)
  )
  data.table::setcolorder(
    raw_cls,
    c(
      "raw_import",
      "raw_export",
      "item_cbs_code",
      "trade_class",
      "raw_ratio",
      "raw_share",
      "import_factor",
      "export_factor",
      "fd_import_factor",
      "fd_export_factor",
      "factor_ratio",
      "fd_factor_ratio"
    )
  )
  data.table::setorderv(
    raw_cls,
    c("item_cbs_code", "raw_share"),
    order = c(1L, -1L),
    na.last = TRUE
  )
  tibble::new_tibble(as.list(raw_cls), nrow = nrow(raw_cls))
}

.cbs_mech_fit_elem_both <- function(new_df, tr_sub, el) {
  empty_dt <- data.table::data.table(
    item_cbs_code = integer(),
    trade_class = character(),
    factor = double(),
    fd_factor = double()
  )
  ok_y <- new_df[["element"]] == el & is.finite(new_df[["value"]])
  ok_x <- tr_sub[["element"]] == el & is.finite(tr_sub[["value"]])
  if (!any(ok_y) || !any(ok_x)) {
    return(empty_dt)
  }

  y_dt <- new_df[
    ok_y,
    lapply(.SD, sum),
    by = c("item_cbs_code", "year", "polity_code"),
    .SDcols = "value"
  ]
  data.table::setnames(y_dt, "value", "fbs")

  # tr_sub is already summed by (item_cbs_code, year, polity_code, trade_class, element).
  x_dt <- tr_sub[
    ok_x,
    c("item_cbs_code", "year", "polity_code", "trade_class", "value"),
    with = FALSE
  ]
  data.table::setnames(x_dt, "value", "raw")

  items <- intersect(
    unique(y_dt[["item_cbs_code"]]),
    unique(x_dt[["item_cbs_code"]])
  )
  if (length(items) == 0L) {
    return(empty_dt)
  }

  y_dt <- y_dt[y_dt[["item_cbs_code"]] %in% items]
  x_dt <- x_dt[x_dt[["item_cbs_code"]] %in% items]

  all_tc <- sort(unique(x_dt[["trade_class"]]))
  tc_cols <- paste0("..tc_", all_tc)
  tc_map <- stats::setNames(tc_cols, all_tc)

  x_piv_in <- data.table::data.table(
    item_cbs_code = x_dt[["item_cbs_code"]],
    year = x_dt[["year"]],
    polity_code = x_dt[["polity_code"]],
    ..tc = unname(tc_map[x_dt[["trade_class"]]]),
    raw = x_dt[["raw"]]
  )
  x_wide <- data.table::dcast(
    x_piv_in,
    item_cbs_code + year + polity_code ~ ..tc,
    value.var = "raw",
    fill = 0
  )

  join_k <- c("item_cbs_code", "year", "polity_code")
  panel <- merge(y_dt, x_wide, by = join_k, all.x = TRUE, sort = FALSE)
  for (col in tc_cols) {
    if (!col %in% names(panel)) {
      data.table::set(panel, j = col, value = double(nrow(panel)))
    } else if (anyNA(panel[[col]])) {
      data.table::set(
        panel,
        j = col,
        value = data.table::fcoalesce(panel[[col]], 0)
      )
    }
  }

  # Global consecutive first-difference panel across all items at once.
  val_cols <- c("fbs", tc_cols)
  prev <- data.table::copy(panel[, c(join_k, val_cols), with = FALSE])
  data.table::set(prev, j = "year", value = prev[["year"]] + 1L)
  prev_nms <- paste0("..p_", val_cols)
  data.table::setnames(prev, val_cols, prev_nms)
  fd_panel <- merge(panel, prev, by = join_k, sort = FALSE)
  if (nrow(fd_panel) > 0L) {
    for (i in seq_along(val_cols)) {
      vc <- val_cols[[i]]
      data.table::set(
        fd_panel,
        j = vc,
        value = fd_panel[[vc]] - fd_panel[[prev_nms[[i]]]]
      )
    }
  }

  p_idx <- split(seq_len(nrow(panel)), panel[["item_cbs_code"]])
  fd_idx <- if (nrow(fd_panel) > 0L) {
    split(seq_len(nrow(fd_panel)), fd_panel[["item_cbs_code"]])
  } else {
    list()
  }
  x_cls_dt <- unique(x_dt[, c("item_cbs_code", "trade_class"), with = FALSE])
  cls_by_item <- split(x_cls_dt[["trade_class"]], x_cls_dt[["item_cbs_code"]])

  res_ic <- vector("list", length(items))
  res_tc <- vector("list", length(items))
  res_lvl <- vector("list", length(items))
  res_fd <- vector("list", length(items))

  for (i in seq_along(items)) {
    cd <- items[[i]]
    cd_chr <- as.character(cd)
    classes <- sort(cls_by_item[[cd_chr]])
    cols_cd <- unname(tc_map[classes])

    res_ic[[i]] <- rep(as.integer(cd), length(classes))
    res_tc[[i]] <- classes
    res_lvl[[i]] <- .cbs_mech_fit_slice(panel, p_idx[[cd_chr]], cols_cd)
    res_fd[[i]] <- .cbs_mech_fit_slice(fd_panel, fd_idx[[cd_chr]], cols_cd)
  }

  data.table::data.table(
    item_cbs_code = unlist(res_ic, use.names = FALSE),
    trade_class = unlist(res_tc, use.names = FALSE),
    factor = unlist(res_lvl, use.names = FALSE),
    fd_factor = unlist(res_fd, use.names = FALSE)
  )
}

.cbs_mech_fit_slice <- function(dt, rows, cols_cd) {
  k <- length(cols_cd)
  out <- rep(NA_real_, k)
  if (is.null(rows) || length(rows) < k) {
    return(out)
  }
  x_mat <- matrix(0, nrow = length(rows), ncol = k)
  for (j in seq_len(k)) {
    x_mat[, j] <- dt[[cols_cd[[j]]]][rows]
  }
  y_vec <- dt[["fbs"]][rows]
  ok_row <- is.finite(y_vec) & rowSums(!is.finite(x_mat)) == 0L
  if (!any(ok_row)) {
    return(out)
  }
  if (!all(ok_row)) {
    x_mat <- x_mat[ok_row, , drop = FALSE]
    y_vec <- y_vec[ok_row]
  }
  active <- colSums(abs(x_mat)) > 0
  if (!any(active)) {
    return(out)
  }
  x_act <- x_mat[, active, drop = FALSE]
  if (nrow(x_act) < ncol(x_act)) {
    return(out)
  }
  fit <- stats::lm.fit(x_act, y_vec)
  vals <- as.numeric(fit$coefficients)
  vals[!is.finite(vals)] <- NA_real_
  out[active] <- vals
  out
}

.cbs_mech_build_summary <- function(
  base_items,
  pol_stats,
  dest_item,
  classes,
  trade_mapped,
  opts
) {
  out <- data.table::as.data.table(base_items)
  ic <- out[["item_cbs_code"]]

  hit_p <- match(ic, pol_stats[["item_cbs_code"]])
  for (col in setdiff(names(pol_stats), "item_cbs_code")) {
    data.table::set(out, j = col, value = pol_stats[[col]][hit_p])
  }
  hit_d <- match(ic, dest_item[["item_cbs_code"]])
  for (col in setdiff(names(dest_item), "item_cbs_code")) {
    data.table::set(out, j = col, value = dest_item[[col]][hit_d])
  }

  tr_cols <- c(
    "raw_pooled_ratio",
    "raw_fresh_share",
    "fbs_over_raw_import",
    "fbs_over_raw_export",
    "fresh_import_factor",
    "fresh_export_factor",
    "fresh_factor_ratio",
    "fd_fresh_factor_ratio",
    "processed_import_factor",
    "processed_export_factor",
    "processed_factor_ratio",
    "fd_proc_factor_ratio"
  )
  if (!is.null(trade_mapped) && nrow(classes) > 0L) {
    tr_sum <- .cbs_mech_class_summary(classes, out)
    hit_tr <- match(ic, tr_sum[["item_cbs_code"]])
    for (col in tr_cols) {
      data.table::set(out, j = col, value = tr_sum[[col]][hit_tr])
    }
  } else {
    for (col in tr_cols) {
      data.table::set(out, j = col, value = rep(NA_real_, nrow(out)))
    }
  }

  top_pol <- data.table::fifelse(
    out[["mean_excess"]] < 0 & !is.na(out[["top_missing_polity"]]),
    out[["top_missing_polity"]],
    out[["top_polity_code"]]
  )
  data.table::set(out, j = "top_polity_code", value = top_pol)
  data.table::set(out, j = "mechanism", value = .cbs_mech_classify(out, opts))

  ord <- order(-abs(out[["mean_excess"]]), na.last = TRUE)
  out <- out[ord]
  tibble::new_tibble(as.list(out), nrow = nrow(out))
}

.cbs_mech_class_summary <- function(classes, base_items) {
  raw_tot <- classes |>
    dplyr::summarise(
      tot_raw_imp = sum(.data$raw_import, na.rm = TRUE),
      tot_raw_exp = sum(.data$raw_export, na.rm = TRUE),
      fresh_raw = sum(
        dplyr::if_else(
          .data$trade_class == "fresh",
          .data$raw_import + .data$raw_export,
          0
        ),
        na.rm = TRUE
      ),
      .by = "item_cbs_code"
    ) |>
    dplyr::mutate(
      raw_pooled_ratio = .cbs_diag_safe_ratio(
        .data$tot_raw_imp,
        .data$tot_raw_exp
      ),
      raw_fresh_share = .cbs_diag_safe_ratio(
        .data$fresh_raw,
        .data$tot_raw_imp + .data$tot_raw_exp
      )
    )

  fbs_tot <- base_items |>
    dplyr::transmute(
      item_cbs_code = .data$item_cbs_code,
      tot_fbs_imp = .data$mean_import * .data$n_years,
      tot_fbs_exp = .data$mean_export * .data$n_years
    )

  fresh_fac <- classes |>
    dplyr::filter(.data$trade_class == "fresh") |>
    dplyr::transmute(
      item_cbs_code = .data$item_cbs_code,
      fresh_import_factor = .data$import_factor,
      fresh_export_factor = .data$export_factor,
      fresh_factor_ratio = .data$factor_ratio,
      fd_fresh_factor_ratio = .data$fd_factor_ratio
    )

  proc_fac <- classes |>
    dplyr::filter(.data$trade_class != "fresh") |>
    dplyr::summarise(
      processed_import_factor = .cbs_mech_wt_mean(
        .data$import_factor,
        .data$raw_import
      ),
      processed_export_factor = .cbs_mech_wt_mean(
        .data$export_factor,
        .data$raw_export
      ),
      processed_factor_ratio = .cbs_mech_pos_ratio(
        .cbs_mech_wt_mean(.data$import_factor, .data$raw_import),
        .cbs_mech_wt_mean(.data$export_factor, .data$raw_export)
      ),
      fd_proc_factor_ratio = .cbs_mech_pos_ratio(
        .cbs_mech_wt_mean(.data$fd_import_factor, .data$raw_import),
        .cbs_mech_wt_mean(.data$fd_export_factor, .data$raw_export)
      ),
      .by = "item_cbs_code"
    )

  raw_tot |>
    dplyr::left_join(fbs_tot, by = "item_cbs_code") |>
    dplyr::mutate(
      fbs_over_raw_import = .cbs_diag_safe_ratio(
        .data$tot_fbs_imp,
        .data$tot_raw_imp
      ),
      fbs_over_raw_export = .cbs_diag_safe_ratio(
        .data$tot_fbs_exp,
        .data$tot_raw_exp
      )
    ) |>
    dplyr::select(
      "item_cbs_code",
      "raw_pooled_ratio",
      "raw_fresh_share",
      "fbs_over_raw_import",
      "fbs_over_raw_export"
    ) |>
    dplyr::left_join(fresh_fac, by = "item_cbs_code") |>
    dplyr::left_join(proc_fac, by = "item_cbs_code")
}

.cbs_mech_classify <- function(df, opts) {
  spike_thr <- opts$spike_share
  nf_thr <- opts$non_food_share
  fr_thr <- opts$factor_ratio
  hi_ratio <- opts$ratio_bounds[2L]

  same_spike <- is.na(df$top_jump_share) |
    (df$top_jump_share >= spike_thr &
      !is.na(df$top_import_polity) &
      !is.na(df$top_jump_polity) &
      df$top_import_polity == df$top_jump_polity)
  is_spike <- !is.na(df$top_import_share) &
    df$top_import_share >= spike_thr &
    same_spike
  is_non_food <- !is.na(df$non_food_share) & df$non_food_share >= nf_thr

  eff_fresh <- dplyr::coalesce(df$fd_fresh_factor_ratio, df$fresh_factor_ratio)
  eff_proc <- dplyr::coalesce(
    df$fd_proc_factor_ratio,
    df$processed_factor_ratio
  )

  raw_fresh_asym <- !is.na(df$raw_fresh_share) &
    df$raw_fresh_share >= 0.5 &
    !is.na(df$raw_pooled_ratio) &
    df$raw_pooled_ratio > hi_ratio &
    (is.na(df$fbs_over_raw_import) | df$fbs_over_raw_import < fr_thr)
  fresh_fac_asym <- !is.na(eff_fresh) &
    eff_fresh >= fr_thr &
    (is.na(eff_proc) | eff_fresh >= 0.9 * eff_proc)
  proc_infl <- (!is.na(eff_proc) & eff_proc >= fr_thr) |
    (is.na(eff_proc) &
      !is.na(df$raw_fresh_share) &
      df$raw_fresh_share < 0.5 &
      !is.na(df$fbs_over_raw_import) &
      df$fbs_over_raw_import >= fr_thr)

  dplyr::case_when(
    !df$flagged ~ "balanced",
    df$mean_excess < 0 ~ "export_excess",
    is_spike ~ "single_country_spike",
    is_non_food ~ "import_excess_non_food",
    raw_fresh_asym | fresh_fac_asym ~ "import_excess_fresh_asymmetry",
    proc_infl ~ "processed_import_inflation",
    .default = "import_excess_unclassified"
  )
}

.cbs_mech_top_dest <- function(els, shares) {
  ok <- !is.na(shares) & shares > 0
  if (!any(ok)) {
    return("none")
  }
  els[ok][which.max(shares[ok])]
}

.cbs_mech_wt_mean <- function(val, wt) {
  ok <- is.finite(val) & is.finite(wt) & wt > 0
  if (!any(ok)) {
    return(NA_real_)
  }
  sum(val[ok] * wt[ok]) / sum(wt[ok])
}

.cbs_mech_pos_ratio <- function(num, den) {
  dplyr::if_else(
    is.finite(num) & is.finite(den) & num > 0 & den > 0,
    num / den,
    NA_real_
  )
}

.cbs_mech_empty_result <- function(with_old, with_trade, with_label = FALSE) {
  list(
    summary = .cbs_mech_empty_summary(with_old, with_label = with_label),
    polities = .cbs_mech_empty_polities(with_old, with_trade),
    trade_classes = .cbs_mech_empty_classes(),
    destinies = .cbs_mech_empty_destinies(with_old)
  )
}

.cbs_mech_empty_summary <- function(with_old, with_label = FALSE) {
  .cbs_diag_empty_items(with_old, with_label = with_label) |>
    dplyr::mutate(
      top_import_share = double(),
      top_import_polity = character(),
      top_jump_share = double(),
      top_jump_polity = character(),
      missing_polity_import_gap = double(),
      missing_polity_export_gap = double(),
      top_missing_polity = character(),
      top_polity_code = character(),
      food_share = double(),
      feed_share = double(),
      processing_share = double(),
      other_uses_share = double(),
      non_food_share = double(),
      dominant_destiny = character(),
      raw_pooled_ratio = double(),
      raw_fresh_share = double(),
      fbs_over_raw_import = double(),
      fbs_over_raw_export = double(),
      fresh_import_factor = double(),
      fresh_export_factor = double(),
      fresh_factor_ratio = double(),
      fd_fresh_factor_ratio = double(),
      processed_import_factor = double(),
      processed_export_factor = double(),
      processed_factor_ratio = double(),
      fd_proc_factor_ratio = double(),
      mechanism = character()
    )
}

.cbs_mech_empty_polities <- function(with_old, with_trade) {
  out <- tibble::tibble(
    import = double(),
    export = double(),
    food = double(),
    feed = double(),
    processing = double(),
    other_uses = double(),
    item_cbs_code = integer(),
    year = integer(),
    polity_code = character(),
    in_fbs_new = logical()
  )
  if (with_old) {
    out <- dplyr::mutate(
      out,
      old_import = double(),
      old_export = double()
    )
  }
  if (with_trade) {
    out <- dplyr::mutate(
      out,
      raw_import = double(),
      raw_export = double()
    )
  }
  out <- dplyr::mutate(
    out,
    excess = double(),
    non_food_share = double()
  )
  if (with_old) {
    out <- dplyr::mutate(
      out,
      import_jump = double(),
      export_jump = double()
    )
  }
  if (with_trade) {
    out <- dplyr::mutate(
      out,
      import_over_raw = double(),
      export_over_raw = double()
    )
  }
  out
}

.cbs_mech_empty_classes <- function() {
  tibble::tibble(
    raw_import = double(),
    raw_export = double(),
    item_cbs_code = integer(),
    trade_class = character(),
    raw_ratio = double(),
    raw_share = double(),
    import_factor = double(),
    export_factor = double(),
    fd_import_factor = double(),
    fd_export_factor = double(),
    factor_ratio = double(),
    fd_factor_ratio = double()
  )
}

.cbs_mech_empty_destinies <- function(with_old) {
  out <- tibble::tibble(
    item_cbs_code = integer(),
    element = character(),
    global_value = double(),
    global_share = double(),
    importer_share = double()
  )
  if (with_old) {
    out <- dplyr::mutate(out, overlap_delta = double())
  }
  out
}
