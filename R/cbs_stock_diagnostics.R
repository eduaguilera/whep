# Offline diagnostic for the effect of forcing zero stock variation in CBS
# (whep#1093). Quantifies apparent-supply level shifts, negative-supply and
# >20% shift incidence, interannual volatility buffering, and production-shock
# pass-through without altering any published CBS value.

#' Diagnose the effect of forcing zero stock variation in CBS
#'
#' @description
#' Quantifies how forcing `stock_variation = 0` alters apparent domestic supply
#' and interannual supply volatility in a commodity balance sheet (`cbs`),
#' without mutating any published balance-sheet value.
#'
#' In WHEP commodity balance sheets, `stock_variation` follows the
#' `addition_positive` sign convention (closing minus opening stock, matching
#' `stock_addition - stock_withdrawal` in [get_wide_cbs()] and
#' [check_supply_use_balance()]), where
#' `domestic_supply = production + import - export - stock_variation` up to
#' statistical `residuals` and `balance_discrepancy`. Setting
#' `stock_variation = 0` therefore yields counterfactual apparent supply
#' `domestic_supply_zero_stock = domestic_supply + stock_variation`. When
#' diagnosing raw FAOSTAT old balances (`faostat-fbs-old`,
#' `faostat-cbs-old-crops`, `faostat-cbs-old-animal`), set
#' `stock_convention = "withdrawal_positive"` (opening minus closing stock,
#' where `domestic_supply = production + import - export + stock_variation`;
#' FAO 2001, Food Balance Sheets Handbook, II.2); stock signs are negated to
#' canonical `addition_positive` before computing shifts.
#'
#' Returns two complementary diagnostics:
#' 1. Level and shock shifts (`summary`, `by_group`, `by_item`, `by_polity`):
#'    share of rows with non-zero stock variation, gross stock additions and
#'    withdrawals, pooled relative shift
#'    `sum(abs(stock_variation)) / sum(domestic_supply)`, row-level mean,
#'    median, and 95th percentile absolute and relative shifts, and incidence
#'    of counterfactual negative supply or relative shifts above 20%.
#' 2. Interannual volatility and production-shock pass-through (`volatility`):
#'    per `(polity_code, item_cbs_code)` consecutive-year first-difference SD,
#'    log-difference variance and SD, coefficient of variation, shock buffering
#'    ratio `buffer_ratio = sd(diff(ds_obs)) / sd(diff(ds_zero))` (values
#'    below 1 show stocks buffer shocks; values above 1 show pro-cyclical or
#'    noisy stock accounting), and OLS production-shock pass-through slopes.
#'
#' @param cbs Data frame or tibble in either wide CBS format (containing
#'   `year`, `item_cbs_code`, `domestic_supply`, and either `stock_variation`
#'   or both `stock_addition` and `stock_withdrawal`, plus optional
#'   `production`, `import`, `export`, and `unit`) or long CBS format
#'   (containing `year`, `item_cbs_code`, `element`, `value`, and optional
#'   `unit`). Must carry `polity_code`, `reporting_polity_code`, or
#'   `area_code`.
#' @param years Optional integer vector of years to retain, defaulting to
#'   `1961L:1980L` (the early FAOSTAT overlap window). Pass `NULL` to include
#'   all years present in `cbs`.
#' @param group_col Optional single column name used to group items in
#'   `by_group`. Defaults to `NULL`, which joins `Cat_1` from `items_full` on
#'   `item_cbs_code`. May name a column present in `cbs` or in `items_full`
#'   (for example `"comm_group"`).
#' @param stock_convention Sign convention of `stock_variation` in `cbs`:
#'   `"addition_positive"` (default, WHEP standard: positive builds stocks,
#'   negative withdraws from stocks) or `"withdrawal_positive"` (raw FAOSTAT
#'   old balances: positive withdraws from stocks). Ignored when wide `cbs`
#'   supplies unsigned `stock_addition` and `stock_withdrawal` columns without
#'   `stock_variation`.
#' @param items_full Item crosswalk table with `item_cbs_code`, `item_cbs`,
#'   and `Cat_1` (or `group_col`). Defaults to [items_full].
#'
#' @return Named list of five tibbles:
#'   - `summary`: aggregate shift and volatility summary across filtered rows.
#'   - `by_group`: shift and volatility summary per `item_group`.
#'   - `by_item`: shift and volatility summary per `item_cbs_code`.
#'   - `by_polity`: shift and volatility summary per `polity_code`.
#'   - `volatility`: per `(polity_code, item_cbs_code)` interannual
#'     volatility, buffer ratios, and production-shock pass-through slopes.
#'
#' @export
#'
#' @examples
#' cbs_demo <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export,
#'   ~stock_variation, ~domestic_supply,
#'   1961L, "ESP-1800-2025", 2511L,          120,         0,       0,
#'   20,               100,
#'   1962L, "ESP-1800-2025", 2511L,          80,          0,       0,
#'   -20,              100,
#'   1963L, "ESP-1800-2025", 2511L,          115,         0,       0,
#'   15,               100,
#'   1964L, "ESP-1800-2025", 2511L,          85,          0,       0,
#'   -15,              100,
#'   1961L, "ESP-1800-2025", 2617L,          50,          0,       0,
#'   0,                50,
#'   1962L, "ESP-1800-2025", 2617L,          58,          0,       0,
#'   0,                58,
#'   1963L, "ESP-1800-2025", 2617L,          46,          0,       0,
#'   0,                46,
#'   1964L, "ESP-1800-2025", 2617L,          54,          0,       0,
#'   0,                54
#' )
#' res <- diagnose_zero_stock_effect(cbs_demo, years = 1961L:1964L)
#' res$by_group[, c("item_group", "pooled_rel_shift", "median_buffer_ratio")]
diagnose_zero_stock_effect <- function(
  cbs,
  years = 1961L:1980L,
  group_col = NULL,
  stock_convention = c("addition_positive", "withdrawal_positive"),
  items_full = whep::items_full
) {
  stock_convention <- rlang::arg_match(stock_convention)
  .cbs_stk_validate_args(cbs, years, group_col, items_full)

  panel <- .cbs_stk_prepare_panel(
    cbs = cbs,
    years = years,
    group_col = group_col,
    stock_convention = stock_convention,
    items_full = items_full
  )

  if (nrow(panel) == 0L) {
    return(.cbs_stk_empty_result())
  }

  vol_dt <- .cbs_stk_volatility(panel)
  item_meta <- panel[,
    list(
      item_cbs = item_cbs[1L],
      item_group = if (data.table::uniqueN(item_group) == 1L) {
        item_group[1L]
      } else {
        NA_character_
      }
    ),
    by = "item_cbs_code"
  ]

  summary_tbl <- .cbs_stk_build_summary(panel, vol_dt, stock_convention)
  by_group_tbl <- .cbs_stk_build_by_group(panel, vol_dt)
  by_item_tbl <- .cbs_stk_build_by_item(panel, vol_dt, item_meta)
  by_polity_tbl <- .cbs_stk_build_by_polity(panel, vol_dt)
  vol_tbl <- .cbs_stk_format_vol(vol_dt, item_meta)

  list(
    summary = summary_tbl,
    by_group = by_group_tbl,
    by_item = by_item_tbl,
    by_polity = by_polity_tbl,
    volatility = vol_tbl
  )
}

# -- Boundary validation -------------------------------------------------------

.cbs_stk_validate_args <- function(cbs, years, group_col, items_full) {
  if (!is.data.frame(cbs)) {
    cli::cli_abort(
      "{.arg cbs} must be a data frame or tibble.",
      class = "whep_cbs_stock_diag_invalid_arg"
    )
  }
  if (!is.null(years)) {
    bad_yrs <- !is.numeric(years) ||
      length(years) == 0L ||
      any(!is.finite(years)) ||
      any(years != trunc(years))
    if (bad_yrs) {
      cli::cli_abort(
        "{.arg years} must be NULL or a non-empty integer vector.",
        class = "whep_cbs_stock_diag_invalid_arg"
      )
    }
  }
  if (!is.null(group_col)) {
    bad_grp <- !rlang::is_string(group_col) || !nzchar(trimws(group_col))
    if (bad_grp) {
      cli::cli_abort(
        "{.arg group_col} must be NULL or a single non-empty column name.",
        class = "whep_cbs_stock_diag_invalid_arg"
      )
    }
  }
  if (!is.data.frame(items_full)) {
    cli::cli_abort(
      "{.arg items_full} must be a data frame or tibble.",
      class = "whep_cbs_stock_diag_invalid_arg"
    )
  }
  req_items <- c("item_cbs_code", "item_cbs")
  if (is.null(group_col)) {
    req_items <- c(req_items, "Cat_1")
  }
  miss_items <- req_items[!rlang::has_name(items_full, req_items)]
  if (length(miss_items) > 0L) {
    cli::cli_abort(
      c(
        paste0(
          "{cli::qty(length(miss_items))}Missing required column{?s} ",
          "in {.arg items_full}."
        ),
        "x" = "Not found: {.field {miss_items}}."
      ),
      class = "whep_cbs_stock_diag_missing_cols"
    )
  }
  if (
    !is.null(group_col) &&
      !rlang::has_name(cbs, group_col) &&
      !rlang::has_name(items_full, group_col)
  ) {
    cli::cli_abort(
      c(
        "Grouping column {.field {group_col}} was not found.",
        "i" = "Provide {.field {group_col}} in {.arg cbs} or {.arg items_full}."
      ),
      class = "whep_cbs_stock_diag_invalid_arg"
    )
  }
  if (rlang::has_name(cbs, "unit")) {
    .abort_if_units_mixed(cbs, "cbs")
  }
  invisible(NULL)
}

.cbs_stk_check_req_cols <- function(df, cols, arg_name = "cbs") {
  missing <- cols[!rlang::has_name(df, cols)]
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        paste0(
          "{cli::qty(length(missing))}Missing required column{?s} ",
          "in {.arg {arg_name}}."
        ),
        "x" = "Not found: {.field {missing}}."
      ),
      class = "whep_cbs_stock_diag_missing_cols"
    )
  }
  invisible(NULL)
}

.cbs_stk_check_numeric <- function(df, cols) {
  for (col in cols) {
    if (rlang::has_name(df, col) && !is.numeric(df[[col]])) {
      cli::cli_abort(
        "Column {.field {col}} in {.arg cbs} must be numeric.",
        class = "whep_cbs_stock_diag_invalid_arg"
      )
    }
  }
  invisible(NULL)
}

.cbs_stk_check_geo_col <- function(df) {
  geo_cols <- c("polity_code", "reporting_polity_code", "area_code")
  if (!any(rlang::has_name(df, geo_cols))) {
    cli::cli_abort(
      c(
        "Missing required territorial key column in {.arg cbs}.",
        "x" = "Expected one of {.field {geo_cols}}."
      ),
      class = "whep_cbs_stock_diag_missing_cols"
    )
  }
  invisible(NULL)
}

.cbs_stk_resolve_polity <- function(df) {
  out <- tibble::as_tibble(df)
  out$year <- as.integer(out$year)
  out <- .ensure_polity_key(out)
  out$polity_code <- as.character(out$polity_code)
  out
}

# -- Input normalization (long or wide -> canonical wide panel) ----------------

.cbs_stk_prepare_panel <- function(
  cbs,
  years,
  group_col,
  stock_convention,
  items_full
) {
  is_long <- rlang::has_name(cbs, "element") && rlang::has_name(cbs, "value")
  if (is_long) {
    dt <- .cbs_stk_from_long(cbs, years, group_col, stock_convention)
  } else {
    dt <- .cbs_stk_from_wide(cbs, years, group_col, stock_convention)
  }

  if (nrow(dt) == 0L) {
    return(dt)
  }

  dt <- dt[is.finite(domestic_supply)]
  if (nrow(dt) == 0L) {
    return(dt)
  }

  dt <- .cbs_stk_attach_items(dt, items_full, group_col)
  .cbs_stk_add_shift_cols(dt)
}

.cbs_stk_from_long <- function(cbs, years, group_col, stock_convention) {
  .cbs_stk_check_req_cols(
    cbs,
    c("year", "item_cbs_code", "element", "value")
  )
  .cbs_stk_check_geo_col(cbs)
  .cbs_stk_check_numeric(cbs, c("year", "item_cbs_code", "value"))

  keep_els <- c(
    "domestic_supply",
    "stock_variation",
    "stock_addition",
    "stock_withdrawal",
    "production",
    "import",
    "export"
  )
  df <- tibble::as_tibble(cbs)
  df$year <- as.integer(df$year)
  df$element <- as.character(df$element)
  if (!is.null(years)) {
    yr_int <- as.integer(years)
    df <- df[df$year %in% yr_int, , drop = FALSE]
  }
  df <- df[df$element %in% keep_els, , drop = FALSE]
  if (nrow(df) == 0L) {
    return(.cbs_stk_empty_panel())
  }

  df <- .cbs_stk_resolve_polity(df)
  has_grp_in_cbs <- !is.null(group_col) && rlang::has_name(df, group_col)
  has_item_lbl <- rlang::has_name(df, "item_cbs")

  sel <- c("year", "polity_code", "item_cbs_code", "element", "value")
  if (has_grp_in_cbs) {
    sel <- c(sel, group_col)
  }
  if (has_item_lbl) {
    sel <- c(sel, "item_cbs")
  }

  dt <- data.table::as.data.table(as.list(df)[sel])
  dt[, `:=`(
    year = as.integer(year),
    item_cbs_code = as.integer(item_cbs_code),
    element = as.character(element),
    value = as.double(value)
  )]

  id_cols <- c("year", "polity_code", "item_cbs_code")
  key_cols <- c(id_cols, "element")
  if (anyDuplicated(dt, by = key_cols) > 0L) {
    n_dups <- sum(
      duplicated(dt, by = key_cols) &
        !duplicated(dt, by = key_cols, fromLast = TRUE)
    )
    cli::cli_abort(
      c(
        "Duplicate CBS keys found in {.arg cbs}.",
        "x" = "{n_dups} duplicate {.field year}/{.field polity_code}/\\
               {.field item_cbs_code}/{.field element} key{?s}."
      ),
      class = "whep_cbs_stock_diag_duplicate_keys"
    )
  }

  extra_meta <- NULL
  if (has_grp_in_cbs || has_item_lbl) {
    extra_cols <- c(
      id_cols,
      if (has_grp_in_cbs) group_col,
      if (has_item_lbl) "item_cbs"
    )
    extra_meta <- unique(dt[, extra_cols, with = FALSE], by = id_cols)
    if (has_grp_in_cbs) {
      data.table::setnames(extra_meta, group_col, ".cbs_group_in")
      extra_meta[, .cbs_group_in := as.character(.cbs_group_in)]
    }
    if (has_item_lbl) {
      data.table::setnames(extra_meta, "item_cbs", ".cbs_item_in")
      extra_meta[, .cbs_item_in := as.character(.cbs_item_in)]
    }
  }

  wide <- data.table::dcast(
    dt,
    year + polity_code + item_cbs_code ~ element,
    value.var = "value",
    fill = NA_real_
  )

  wide <- .cbs_stk_canon_wide_cols(wide, stock_convention)
  if (!is.null(extra_meta)) {
    wide <- merge(wide, extra_meta, by = id_cols, all.x = TRUE, sort = FALSE)
  }
  wide
}

.cbs_stk_from_wide <- function(cbs, years, group_col, stock_convention) {
  .cbs_stk_check_req_cols(cbs, c("year", "item_cbs_code", "domestic_supply"))
  .cbs_stk_check_geo_col(cbs)
  has_sv <- rlang::has_name(cbs, "stock_variation")
  has_split <- rlang::has_name(cbs, "stock_addition") &&
    rlang::has_name(cbs, "stock_withdrawal")
  if (!has_sv && !has_split) {
    cli::cli_abort(
      c(
        "Missing required stock columns in wide {.arg cbs}.",
        "x" = "Expected {.field stock_variation}, or both \\
               {.field stock_addition} and {.field stock_withdrawal}."
      ),
      class = "whep_cbs_stock_diag_missing_cols"
    )
  }
  .cbs_stk_check_numeric(
    cbs,
    c(
      "year",
      "item_cbs_code",
      "domestic_supply",
      "stock_variation",
      "stock_addition",
      "stock_withdrawal",
      "production",
      "import",
      "export"
    )
  )

  df <- tibble::as_tibble(cbs)
  df$year <- as.integer(df$year)
  if (!is.null(years)) {
    yr_int <- as.integer(years)
    df <- df[df$year %in% yr_int, , drop = FALSE]
  }
  if (nrow(df) == 0L) {
    return(.cbs_stk_empty_panel())
  }

  df <- .cbs_stk_resolve_polity(df)
  has_grp_in_cbs <- !is.null(group_col) && rlang::has_name(df, group_col)
  has_item_lbl <- rlang::has_name(df, "item_cbs")
  opt_cols <- intersect(
    c(
      "stock_variation",
      "stock_addition",
      "stock_withdrawal",
      "production",
      "import",
      "export"
    ),
    names(df)
  )
  sel <- c("year", "polity_code", "item_cbs_code", "domestic_supply", opt_cols)
  if (has_grp_in_cbs) {
    sel <- c(sel, group_col)
  }
  if (has_item_lbl) {
    sel <- c(sel, "item_cbs")
  }

  dt <- data.table::as.data.table(as.list(df)[sel])
  dt[, `:=`(
    year = as.integer(year),
    item_cbs_code = as.integer(item_cbs_code),
    domestic_supply = as.double(domestic_supply)
  )]

  id_cols <- c("year", "polity_code", "item_cbs_code")
  if (anyDuplicated(dt, by = id_cols) > 0L) {
    n_dups <- sum(
      duplicated(dt, by = id_cols) &
        !duplicated(dt, by = id_cols, fromLast = TRUE)
    )
    cli::cli_abort(
      c(
        "Duplicate CBS keys found in {.arg cbs}.",
        "x" = "{n_dups} duplicate {.field year}/{.field polity_code}/\\
               {.field item_cbs_code} key{?s}."
      ),
      class = "whep_cbs_stock_diag_duplicate_keys"
    )
  }

  if (has_grp_in_cbs) {
    data.table::setnames(dt, group_col, ".cbs_group_in")
    dt[, .cbs_group_in := as.character(.cbs_group_in)]
  }
  if (has_item_lbl) {
    data.table::setnames(dt, "item_cbs", ".cbs_item_in")
    dt[, .cbs_item_in := as.character(.cbs_item_in)]
  }

  .cbs_stk_canon_wide_cols(dt, stock_convention)
}

.cbs_stk_canon_wide_cols <- function(dt, stock_convention) {
  n <- nrow(dt)
  if (!"domestic_supply" %in% names(dt)) {
    dt[, domestic_supply := rep(NA_real_, n)]
  } else {
    dt[, domestic_supply := as.double(domestic_supply)]
  }

  has_sv <- "stock_variation" %in% names(dt)
  has_sa <- "stock_addition" %in% names(dt)
  has_sw <- "stock_withdrawal" %in% names(dt)

  if (has_sv) {
    sv <- as.double(dt[["stock_variation"]])
    if (identical(stock_convention, "withdrawal_positive")) {
      sv <- -sv
    }
    dt[, stock_variation := sv]
  } else if (has_sa || has_sw) {
    sa <- if (has_sa) as.double(dt[["stock_addition"]]) else rep(NA_real_, n)
    sw <- if (has_sw) as.double(dt[["stock_withdrawal"]]) else rep(NA_real_, n)
    if (any(sa < 0, na.rm = TRUE) || any(sw < 0, na.rm = TRUE)) {
      cli::cli_abort(
        "{.field stock_addition} and {.field stock_withdrawal} must be \\
         non-negative.",
        class = "whep_cbs_stock_diag_invalid_stock"
      )
    }
    both_na <- is.na(sa) & is.na(sw)
    sv <- data.table::fcoalesce(sa, 0) - data.table::fcoalesce(sw, 0)
    sv[both_na] <- NA_real_
    dt[, stock_variation := sv]
  } else {
    dt[, stock_variation := rep(NA_real_, n)]
  }

  for (col in c("production", "import", "export")) {
    if (!col %in% names(dt)) {
      data.table::set(dt, j = col, value = rep(NA_real_, n))
    } else {
      data.table::set(dt, j = col, value = as.double(dt[[col]]))
    }
  }

  keep <- intersect(
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "domestic_supply",
      "stock_variation",
      "production",
      "import",
      "export",
      ".cbs_group_in",
      ".cbs_item_in"
    ),
    names(dt)
  )
  dt[, keep, with = FALSE]
}

.cbs_stk_attach_items <- function(dt, items_full, group_col) {
  grp_src <- if (is.null(group_col)) "Cat_1" else group_col
  has_grp_in_cbs <- ".cbs_group_in" %in% names(dt)

  lkp_cols <- c("item_cbs_code", "item_cbs")
  if (!has_grp_in_cbs) {
    lkp_cols <- c(lkp_cols, grp_src)
  }
  lkp <- data.table::as.data.table(as.list(items_full)[lkp_cols])
  lkp <- lkp[!is.na(item_cbs_code)]
  lkp[, item_cbs_code := as.integer(item_cbs_code)]
  lkp <- unique(lkp, by = "item_cbs_code")

  idx <- match(dt[["item_cbs_code"]], lkp[["item_cbs_code"]])
  item_lbl <- as.character(lkp[["item_cbs"]][idx])
  if (".cbs_item_in" %in% names(dt)) {
    item_lbl <- data.table::fcoalesce(item_lbl, dt[[".cbs_item_in"]])
    dt[, .cbs_item_in := NULL]
  }
  dt[, item_cbs := item_lbl]

  if (has_grp_in_cbs) {
    dt[, item_group := .cbs_group_in]
    dt[, .cbs_group_in := NULL]
  } else {
    dt[, item_group := as.character(lkp[[grp_src]][idx])]
  }
  dt
}

.cbs_stk_add_shift_cols <- function(dt) {
  # Under WHEP addition_positive convention, domestic supply equals production
  # plus imports minus exports minus stock variation; forcing zero stock adds
  # stock_variation back into apparent domestic supply.
  dt[, `:=`(
    .sv_eff = data.table::fcoalesce(stock_variation, 0)
  )]
  dt[, `:=`(
    domestic_supply_zero_stock = domestic_supply + .sv_eff,
    .abs_shift = abs(.sv_eff),
    .stock_add = data.table::fifelse(.sv_eff > 0, .sv_eff, 0),
    .stock_draw = data.table::fifelse(.sv_eff < 0, -.sv_eff, 0),
    .is_nonzero = abs(.sv_eff) > 0
  )]
  dt[, `:=`(
    .rel_shift = data.table::fifelse(
      domestic_supply > 0,
      .abs_shift / domestic_supply,
      NA_real_
    ),
    .turns_neg = (domestic_supply >= 0) & (domestic_supply_zero_stock < 0)
  )]
  dt[, .gt_20pct := !is.na(.rel_shift) & (.rel_shift > 0.20)]
  dt
}

# -- Volatility & production shock pass-through --------------------------------

.cbs_stk_volatility <- function(dt) {
  ord <- data.table::copy(dt)
  data.table::setorderv(
    ord,
    c("polity_code", "item_cbs_code", "item_group", "year")
  )

  n <- nrow(ord)
  if (n == 0L) {
    return(.cbs_stk_empty_vol_dt())
  }

  pol <- ord[["polity_code"]]
  itm <- ord[["item_cbs_code"]]
  grp <- ord[["item_group"]]
  yr <- ord[["year"]]
  ds_o <- ord[["domestic_supply"]]
  ds_z <- ord[["domestic_supply_zero_stock"]]
  pr <- ord[["production"]]

  if (n > 1L) {
    same_pol <- (is.na(pol[-1L]) & is.na(pol[-n])) |
      (!is.na(pol[-1L]) & !is.na(pol[-n]) & pol[-1L] == pol[-n])
    same_grp <- (is.na(grp[-1L]) & is.na(grp[-n])) |
      (!is.na(grp[-1L]) & !is.na(grp[-n]) & grp[-1L] == grp[-n])
    same_ser <- c(FALSE, same_pol & (itm[-1L] == itm[-n]) & same_grp)
    ser_id <- cumsum(!same_ser)
    consec <- same_ser & c(FALSE, (yr[-1L] - yr[-n]) == 1L)

    p_dso <- c(NA_real_, ds_o[-n])
    p_dsz <- c(NA_real_, ds_z[-n])
    p_pr <- c(NA_real_, pr[-n])

    d_obs <- ifelse(consec, ds_o - p_dso, NA_real_)
    d_zero <- ifelse(consec, ds_z - p_dsz, NA_real_)
    ok_pr <- consec & is.finite(pr) & is.finite(p_pr)
    d_prod <- ifelse(ok_pr, pr - p_pr, NA_real_)

    ok_log <- consec & ds_o > 0 & p_dso > 0 & ds_z > 0 & p_dsz > 0
    dl_obs <- rep(NA_real_, n)
    dl_zero <- rep(NA_real_, n)
    if (any(ok_log)) {
      dl_obs[ok_log] <- log(ds_o[ok_log]) - log(p_dso[ok_log])
      dl_zero[ok_log] <- log(ds_z[ok_log]) - log(p_dsz[ok_log])
    }

    ok_lpr <- ok_pr & pr > 0 & p_pr > 0
    dl_prod <- rep(NA_real_, n)
    if (any(ok_lpr)) {
      dl_prod[ok_lpr] <- log(pr[ok_lpr]) - log(p_pr[ok_lpr])
    }
  } else {
    same_ser <- FALSE
    ser_id <- 1L
    consec <- FALSE
    d_obs <- NA_real_
    d_zero <- NA_real_
    d_prod <- NA_real_
    dl_obs <- NA_real_
    dl_zero <- NA_real_
    dl_prod <- NA_real_
  }

  ord[, `:=`(
    .ser_id = ser_id,
    .consec = consec,
    .d_obs = d_obs,
    .d_zero = d_zero,
    .d_prod = d_prod,
    .dl_obs = dl_obs,
    .dl_zero = dl_zero,
    .dl_prod = dl_prod
  )]

  vol <- ord[,
    .cbs_stk_series_metrics(
      ds_obs = domestic_supply,
      ds_zero = domestic_supply_zero_stock,
      prod = production,
      abs_shift = .abs_shift,
      is_nz = .is_nonzero,
      consec = .consec,
      d_obs = .d_obs,
      d_zero = .d_zero,
      d_prod = .d_prod,
      dl_obs = .dl_obs,
      dl_zero = .dl_zero,
      dl_prod = .dl_prod
    ),
    by = ".ser_id"
  ]
  first_idx <- which(!same_ser)[vol[[".ser_id"]]]
  vol[, `:=`(
    polity_code = pol[first_idx],
    item_cbs_code = itm[first_idx],
    item_group = grp[first_idx],
    .ser_id = NULL
  )]
  data.table::setcolorder(vol, c("polity_code", "item_cbs_code", "item_group"))
  vol
}

.cbs_stk_series_metrics <- function(
  ds_obs,
  ds_zero,
  prod,
  abs_shift,
  is_nz,
  consec,
  d_obs,
  d_zero,
  d_prod,
  dl_obs,
  dl_zero,
  dl_prod
) {
  sd_o <- .cbs_stk_sd(d_obs)
  sd_z <- .cbs_stk_sd(d_zero)
  sd_p <- .cbs_stk_sd(d_prod)
  buf <- if (!is.na(sd_z) && sd_z > 0) sd_o / sd_z else NA_real_

  sdl_o <- .cbs_stk_sd(dl_obs)
  sdl_z <- .cbs_stk_sd(dl_zero)
  sdl_p <- .cbs_stk_sd(dl_prod)
  lbuf <- if (!is.na(sdl_z) && sdl_z > 0) sdl_o / sdl_z else NA_real_

  ok_pt <- is.finite(d_obs) & is.finite(d_zero) & is.finite(d_prod)
  pt_obs <- NA_real_
  pt_zero <- NA_real_
  stk_slope <- NA_real_
  if (sum(ok_pt) >= 2L) {
    vp <- stats::var(d_prod[ok_pt])
    if (is.finite(vp) && vp > 0) {
      pt_obs <- stats::cov(d_obs[ok_pt], d_prod[ok_pt]) / vp
      pt_zero <- stats::cov(d_zero[ok_pt], d_prod[ok_pt]) / vp
      stk_slope <- pt_zero - pt_obs
    }
  }

  tot_ds <- sum(ds_obs)
  tot_abs <- sum(abs_shift)
  pooled_rel <- if (tot_ds > 0) tot_abs / tot_ds else NA_real_

  list(
    n_years = length(ds_obs),
    n_pairs = sum(consec),
    n_nonzero_stock = sum(is_nz),
    sd_diff_ds_obs = sd_o,
    sd_diff_ds_zero = sd_z,
    sd_diff_prod = sd_p,
    buffer_ratio = buf,
    var_dlog_ds_obs = sdl_o^2,
    var_dlog_ds_zero = sdl_z^2,
    var_dlog_prod = sdl_p^2,
    sd_dlog_ds_obs = sdl_o,
    sd_dlog_ds_zero = sdl_z,
    sd_dlog_prod = sdl_p,
    log_buffer_ratio = lbuf,
    cv_ds_obs = .cbs_stk_cv(ds_obs),
    cv_ds_zero = .cbs_stk_cv(ds_zero),
    cv_prod = .cbs_stk_cv(prod),
    passthrough_obs = pt_obs,
    passthrough_zero = pt_zero,
    stock_shock_slope = stk_slope,
    mean_abs_shift = mean(abs_shift),
    pooled_rel_shift = pooled_rel
  )
}

.cbs_stk_sd <- function(x) {
  v <- x[is.finite(x)]
  if (length(v) < 2L) {
    return(NA_real_)
  }
  stats::sd(v)
}

.cbs_stk_cv <- function(x) {
  v <- x[is.finite(x)]
  if (length(v) < 2L) {
    return(NA_real_)
  }
  m <- mean(v)
  if (!is.finite(m) || m <= 0) {
    return(NA_real_)
  }
  stats::sd(v) / m
}

# -- Summary and group/item/polity aggregations --------------------------------

.cbs_stk_agg_shifts <- function(dt, by_cols) {
  expr <- quote(list(
    n_rows = .N,
    n_nonzero_stock = sum(.is_nonzero),
    share_nonzero_stock = sum(.is_nonzero) / .N,
    total_domestic_supply = sum(domestic_supply),
    total_domestic_supply_zero = sum(domestic_supply_zero_stock),
    total_abs_shift = sum(.abs_shift),
    pooled_rel_shift = .cbs_stk_safe_div(
      sum(.abs_shift),
      sum(domestic_supply)
    ),
    total_stock_addition = sum(.stock_add),
    total_stock_withdrawal = sum(.stock_draw),
    net_stock_variation = sum(.sv_eff),
    mean_abs_shift = mean(.abs_shift),
    median_abs_shift = stats::median(.abs_shift),
    p95_abs_shift = .cbs_stk_p95(.abs_shift),
    mean_rel_shift = .cbs_stk_mean_fin(.rel_shift),
    median_rel_shift = .cbs_stk_med_fin(.rel_shift),
    p95_rel_shift = .cbs_stk_p95(.rel_shift),
    n_negative_zero_stock = sum(.turns_neg),
    share_negative_zero_stock = sum(.turns_neg) / .N,
    n_shift_gt_20pct = sum(.gt_20pct),
    share_shift_gt_20pct = sum(.gt_20pct) / .N
  ))
  if (length(by_cols) == 0L) {
    dt[, eval(expr)]
  } else {
    dt[, eval(expr), by = by_cols]
  }
}

.cbs_stk_agg_vol <- function(vol_dt, by_cols) {
  expr <- quote(list(
    n_series = .N,
    n_series_nonzero_stock = sum(n_nonzero_stock > 0L),
    n_series_buffered = sum(is.finite(buffer_ratio) & buffer_ratio < 1 - 1e-12),
    share_buffered = .cbs_stk_safe_div(
      sum(is.finite(buffer_ratio) & buffer_ratio < 1 - 1e-12),
      sum(is.finite(buffer_ratio))
    ),
    share_buffered_nonzero = .cbs_stk_safe_div(
      sum(
        n_nonzero_stock > 0L &
          is.finite(buffer_ratio) &
          buffer_ratio < 1 - 1e-12
      ),
      sum(n_nonzero_stock > 0L & is.finite(buffer_ratio))
    ),
    median_buffer_ratio = .cbs_stk_med_fin(buffer_ratio),
    median_buffer_nonzero = .cbs_stk_med_fin(
      buffer_ratio[n_nonzero_stock > 0L]
    ),
    median_log_buffer_ratio = .cbs_stk_med_fin(log_buffer_ratio),
    median_passthrough_obs = .cbs_stk_med_fin(passthrough_obs),
    median_passthrough_zero = .cbs_stk_med_fin(passthrough_zero)
  ))
  if (length(by_cols) == 0L) {
    vol_dt[, eval(expr)]
  } else {
    vol_dt[, eval(expr), by = by_cols]
  }
}

.cbs_stk_build_summary <- function(panel, vol_dt, stock_convention) {
  sh <- .cbs_stk_agg_shifts(panel, character(0))
  vl <- .cbs_stk_agg_vol(vol_dt, character(0))
  yr_rng <- range(panel[["year"]])
  out <- cbind(
    data.table::data.table(
      stock_convention = stock_convention,
      year_min = as.integer(yr_rng[1L]),
      year_max = as.integer(yr_rng[2L])
    ),
    sh,
    vl
  )
  tibble::as_tibble(as.list(out))
}

.cbs_stk_build_by_group <- function(panel, vol_dt) {
  sh <- .cbs_stk_agg_shifts(panel, "item_group")
  vl <- .cbs_stk_agg_vol(vol_dt, "item_group")
  out <- merge(sh, vl, by = "item_group", all.x = TRUE, sort = FALSE)
  data.table::setorderv(
    out,
    c("total_abs_shift", "item_group"),
    order = c(-1L, 1L),
    na.last = TRUE
  )
  tibble::as_tibble(as.list(out))
}

.cbs_stk_build_by_item <- function(panel, vol_dt, item_meta) {
  sh <- .cbs_stk_agg_shifts(panel, "item_cbs_code")
  vl <- .cbs_stk_agg_vol(vol_dt, "item_cbs_code")
  out <- merge(sh, vl, by = "item_cbs_code", all.x = TRUE, sort = FALSE)
  out <- merge(item_meta, out, by = "item_cbs_code", all.y = TRUE, sort = FALSE)
  data.table::setorderv(
    out,
    c("total_abs_shift", "item_cbs_code"),
    order = c(-1L, 1L),
    na.last = TRUE
  )
  tibble::as_tibble(as.list(out))
}

.cbs_stk_build_by_polity <- function(panel, vol_dt) {
  sh <- .cbs_stk_agg_shifts(panel, "polity_code")
  vl <- .cbs_stk_agg_vol(vol_dt, "polity_code")
  idx <- match(sh[["polity_code"]], vl[["polity_code"]])
  vol_cols <- setdiff(names(vl), "polity_code")
  out <- data.table::copy(sh)
  for (col in vol_cols) {
    data.table::set(out, j = col, value = vl[[col]][idx])
  }
  data.table::setorderv(
    out,
    c("total_abs_shift", "polity_code"),
    order = c(-1L, 1L),
    na.last = TRUE
  )
  tibble::as_tibble(as.list(out))
}

.cbs_stk_format_vol <- function(vol_dt, item_meta) {
  lbl <- item_meta[, list(item_cbs_code, item_cbs)]
  out <- merge(vol_dt, lbl, by = "item_cbs_code", all.x = TRUE, sort = FALSE)
  data.table::setcolorder(
    out,
    c("polity_code", "item_cbs_code", "item_cbs", "item_group")
  )
  data.table::setorderv(
    out,
    c("mean_abs_shift", "polity_code", "item_cbs_code"),
    order = c(-1L, 1L, 1L),
    na.last = TRUE
  )
  tibble::as_tibble(as.list(out))
}

.cbs_stk_safe_div <- function(num, den) {
  if (!is.finite(den) || den <= 0) {
    return(NA_real_)
  }
  num / den
}

.cbs_stk_mean_fin <- function(x) {
  v <- x[is.finite(x)]
  if (length(v) == 0L) {
    return(NA_real_)
  }
  mean(v)
}

.cbs_stk_med_fin <- function(x) {
  v <- x[is.finite(x)]
  if (length(v) == 0L) {
    return(NA_real_)
  }
  stats::median(v)
}

.cbs_stk_p95 <- function(x) {
  v <- x[is.finite(x)]
  if (length(v) == 0L) {
    return(NA_real_)
  }
  unname(stats::quantile(v, probs = 0.95, names = FALSE))
}

# -- Empty typed prototypes ----------------------------------------------------

.cbs_stk_empty_panel <- function() {
  data.table::data.table(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    domestic_supply = double(),
    stock_variation = double(),
    production = double(),
    import = double(),
    export = double()
  )
}

.cbs_stk_empty_vol_dt <- function() {
  data.table::data.table(
    polity_code = character(),
    item_cbs_code = integer(),
    item_group = character(),
    n_years = integer(),
    n_pairs = integer(),
    n_nonzero_stock = integer(),
    sd_diff_ds_obs = double(),
    sd_diff_ds_zero = double(),
    sd_diff_prod = double(),
    buffer_ratio = double(),
    var_dlog_ds_obs = double(),
    var_dlog_ds_zero = double(),
    var_dlog_prod = double(),
    sd_dlog_ds_obs = double(),
    sd_dlog_ds_zero = double(),
    sd_dlog_prod = double(),
    log_buffer_ratio = double(),
    cv_ds_obs = double(),
    cv_ds_zero = double(),
    cv_prod = double(),
    passthrough_obs = double(),
    passthrough_zero = double(),
    stock_shock_slope = double(),
    mean_abs_shift = double(),
    pooled_rel_shift = double()
  )
}

.cbs_stk_empty_shift_cols <- function() {
  list(
    n_rows = integer(),
    n_nonzero_stock = integer(),
    share_nonzero_stock = double(),
    total_domestic_supply = double(),
    total_domestic_supply_zero = double(),
    total_abs_shift = double(),
    pooled_rel_shift = double(),
    total_stock_addition = double(),
    total_stock_withdrawal = double(),
    net_stock_variation = double(),
    mean_abs_shift = double(),
    median_abs_shift = double(),
    p95_abs_shift = double(),
    mean_rel_shift = double(),
    median_rel_shift = double(),
    p95_rel_shift = double(),
    n_negative_zero_stock = integer(),
    share_negative_zero_stock = double(),
    n_shift_gt_20pct = integer(),
    share_shift_gt_20pct = double(),
    n_series = integer(),
    n_series_nonzero_stock = integer(),
    n_series_buffered = integer(),
    share_buffered = double(),
    share_buffered_nonzero = double(),
    median_buffer_ratio = double(),
    median_buffer_nonzero = double(),
    median_log_buffer_ratio = double(),
    median_passthrough_obs = double(),
    median_passthrough_zero = double()
  )
}

.cbs_stk_empty_result <- function() {
  base_cols <- .cbs_stk_empty_shift_cols()
  vol_cols <- as.list(.cbs_stk_empty_vol_dt())
  vol_tbl <- tibble::as_tibble(c(
    vol_cols[c("polity_code", "item_cbs_code")],
    list(item_cbs = character()),
    vol_cols[setdiff(names(vol_cols), c("polity_code", "item_cbs_code"))]
  ))

  list(
    summary = tibble::as_tibble(c(
      list(
        stock_convention = character(),
        year_min = integer(),
        year_max = integer()
      ),
      base_cols
    )),
    by_group = tibble::as_tibble(c(list(item_group = character()), base_cols)),
    by_item = tibble::as_tibble(c(
      list(
        item_cbs_code = integer(),
        item_cbs = character(),
        item_group = character()
      ),
      base_cols
    )),
    by_polity = tibble::as_tibble(c(
      list(polity_code = character()),
      base_cols
    )),
    volatility = vol_tbl
  )
}
