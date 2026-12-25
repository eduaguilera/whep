# Price computation pipeline migrated from Global/R/prices.r.
#
# Three public functions build successively richer price datasets:
#   build_trade_prices()   — global prices from FAOSTAT trade data
#   build_primary_prices() — primary-item prices (export + production)
#   build_cbs_prices()     — CBS-item prices incl. residues & estimates

# -- Trade prices --------------------------------------------------------------

#' Build global trade prices
#'
#' @description
#' Compute global prices of traded items from FAOSTAT trade data.
#' For each item and element (import/export), the price is
#' `KDollars / tonnes` aggregated across all countries.
#'
#' @param raw_trade A data.table or tibble of FAOSTAT bilateral trade
#'   data with columns `year`, `item_trade`, `item_code_trade`,
#'   `unit`, `element`, and `value`. Must include both quantity
#'   (`"tonnes"`) and value (`"1000 US$"`) rows. If `NULL` (default),
#'   the data is read from the `"faostat-trade-bilateral"` pin.
#' @param example Logical. If `TRUE`, return a small example tibble.
#'   Default `FALSE`.
#'
#' @returns A tibble with columns:
#'   - `year`: Integer year.
#'   - `item_trade`: Trade item name.
#'   - `item_code_trade`: Numeric FAOSTAT trade item code.
#'   - `element`: `"import"` or `"export"`.
#'   - `kdollars`: Total trade value in thousand US dollars.
#'   - `tonnes`: Total trade quantity in tonnes.
#'   - `price`: Price in KDollars per tonne.
#'
#' @export
#'
#' @examples
#' build_trade_prices(example = TRUE)
build_trade_prices <- function(raw_trade = NULL, example = FALSE) {
  if (example) {
    return(.example_build_trade_prices())
  }
  cli::cli_h1("Building trade prices")
  res <- .compute_trade_prices(raw_trade)
  out <- tibble::new_tibble(as.list(res), nrow = nrow(res))
  if (is.null(raw_trade)) {
    return(out)
  }
  whep_carry_access(out, raw_trade)
}

# -- Primary prices ------------------------------------------------------------

#' Build primary item prices
#'
#' @description
#' Compute prices for primary production items. Export trade prices are
#' preferred; when unavailable, production value prices (gross
#' production value divided by quantity) are used as fallback. Gaps are
#' filled via linear interpolation.
#'
#' @param primary_prod A tibble of primary production, as returned by
#'   [build_primary_production()] or [get_primary_production()].
#' @param value_of_production A data frame with FAOSTAT Value of
#'   Production data. Must contain columns `Item.Code` (or
#'   `item_code_prod`), `Element`, `Unit`, `Year`, `Value`,
#'   `Area.Code` (or `area_code`). If `NULL`, only trade prices are
#'   used.
#' @param trade_prices A tibble as returned by [build_trade_prices()].
#'   If `NULL`, it is computed internally.
#' @param example Logical. If `TRUE`, return a small example tibble.
#'   Default `FALSE`.
#' @param imputation_method Character scalar selecting the price gap-filling
#'   method. One of `"legacy"` (default; linear interpolation and flat edge
#'   carry via [fill_linear()], bitwise identical to prior releases),
#'   `"monotone_cubic"` (Hyman monotone cubic Hermite interpolation),
#'   `"kalman_llt"` (log-space local linear trend Kalman smoother), or
#'   `"ssm_peer"` (commodity-group peer-drift state-space model via
#'   [impute_whep_panel()]). Raw observed prices are never modified (Policy 8).
#' @param max_gap Numeric scalar maximum calendar-year interior gap or
#'   extrapolation distance allowed to be filled. Default `Inf` (unbounded).
#' @param max_jump Numeric scalar (`>= 1` or `Inf`) maximum allowed
#'   multiplicative ratio between bracketing anchors of an interior gap.
#'   Default `Inf` (unbounded).
#' @param breaks Optional numeric vector of finite regime boundary years across
#'   which interpolation and carry-forward/backward do not bridge. Default
#'   `NULL`.
#' @param include_uncertainty Logical scalar. If `FALSE` (default), return the
#'   standard 3-column schema. If `TRUE`, append Policy 8 metadata columns
#'   (`imputation_status`, `value_sd_log`, `value_lower`, `value_upper`).
#'
#' @returns A tibble with columns:
#'   - `year`: Integer year.
#'   - `item_prod_code`: Production item code (character).
#'   - `price`: Price in KDollars per tonne.
#'   - When `include_uncertainty = TRUE`: `imputation_status`, `value_sd_log`,
#'     `value_lower`, and `value_upper`.
#'
#' @export
#'
#' @examples
#' build_primary_prices(example = TRUE)
build_primary_prices <- function(
  primary_prod,
  value_of_production = NULL,
  trade_prices = NULL,
  example = FALSE,
  imputation_method = c(
    "legacy",
    "monotone_cubic",
    "kalman_llt",
    "ssm_peer"
  ),
  max_gap = Inf,
  max_jump = Inf,
  breaks = NULL,
  include_uncertainty = FALSE
) {
  if (example) {
    return(.example_build_primary_prices())
  }
  gap_opts <- .apl_validate_gap_opts(
    imputation_method = imputation_method,
    choices = c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer"),
    max_gap = max_gap,
    max_jump = max_jump,
    breaks = breaks,
    include_uncertainty = include_uncertainty
  )
  cli::cli_h1("Building primary prices")

  if (is.null(trade_prices)) {
    trade_prices <- .compute_trade_prices()
  }

  res <- .compute_primary_prices(
    primary_prod,
    value_of_production,
    trade_prices,
    gap_opts = gap_opts
  )
  out <- tibble::new_tibble(as.list(res), nrow = nrow(res))
  whep_carry_access(out, primary_prod, value_of_production, trade_prices)
}

# -- CBS prices ----------------------------------------------------------------

#' Build CBS item prices
#'
#' @description
#' Compute prices for all commodity balance sheet items, including
#' processed products and crop residues. Prices are derived from trade
#' data, with special handling for items without direct trade prices
#' (palm kernels, soy hulls, brans, etc.). Crop residue prices are
#' estimated as a fraction of the product price: only primary crops and
#' grassland bear residues, routed to straw (cereals and pulses),
#' firewood (woody crops) or other crop residues. Crops whose
#' herbaceous/woody habit is unknown take the herbaceous default and are
#' reported in a warning.
#'
#' @param cbs A tibble of commodity balance sheets, as returned by
#'   [build_commodity_balances()] or [get_wide_cbs()].
#' @param trade_prices A tibble as returned by [build_trade_prices()].
#'   If `NULL`, it is computed internally.
#' @param residue_price_factor Numeric. Relative price of crop residues
#'   compared to the product. Default `0.1`.
#' @param example Logical. If `TRUE`, return a small example tibble.
#'   Default `FALSE`.
#' @param imputation_method Character scalar selecting the price gap-filling
#'   method for both palm-kernel ratio back-filling and final CBS price
#'   interpolation. One of `"legacy"` (default; [fill_linear()], bitwise
#'   identical to prior releases), `"monotone_cubic"`, `"kalman_llt"`, or
#'   `"ssm_peer"` (commodity-group peer-drift state-space model via
#'   [impute_whep_panel()]). Raw observed prices are never modified (Policy 8).
#' @param max_gap Numeric scalar maximum calendar-year interior gap or
#'   extrapolation distance allowed to be filled. Default `Inf` (unbounded).
#' @param max_jump Numeric scalar (`>= 1` or `Inf`) maximum allowed
#'   multiplicative ratio between bracketing anchors of an interior gap.
#'   Default `Inf` (unbounded).
#' @param breaks Optional numeric vector of finite regime boundary years across
#'   which interpolation and carry-forward/backward do not bridge. Default
#'   `NULL`.
#' @param include_uncertainty Logical scalar. If `FALSE` (default), return the
#'   standard 4-column schema. If `TRUE`, append Policy 8 metadata columns
#'   (`imputation_status`, `value_sd_log`, `value_lower`, `value_upper`).
#'
#' @returns A tibble with columns:
#'   - `year`: Integer year.
#'   - `element`: `"import"` or `"export"`.
#'   - `item_cbs_code`: Numeric CBS item code.
#'   - `price`: Price in KDollars per tonne.
#'   - When `include_uncertainty = TRUE`: `imputation_status`, `value_sd_log`,
#'     `value_lower`, and `value_upper`.
#'
#' @export
#'
#' @examples
#' build_cbs_prices(example = TRUE)
build_cbs_prices <- function(
  cbs,
  trade_prices = NULL,
  residue_price_factor = 0.1,
  example = FALSE,
  imputation_method = c(
    "legacy",
    "monotone_cubic",
    "kalman_llt",
    "ssm_peer"
  ),
  max_gap = Inf,
  max_jump = Inf,
  breaks = NULL,
  include_uncertainty = FALSE
) {
  if (example) {
    return(.example_build_cbs_prices())
  }
  gap_opts <- .apl_validate_gap_opts(
    imputation_method = imputation_method,
    choices = c("legacy", "monotone_cubic", "kalman_llt", "ssm_peer"),
    max_gap = max_gap,
    max_jump = max_jump,
    breaks = breaks,
    include_uncertainty = include_uncertainty
  )
  cli::cli_h1("Building CBS item prices")

  if (is.null(trade_prices)) {
    trade_prices <- .compute_trade_prices()
  }

  dt <- .compute_cbs_prices_raw(trade_prices)
  dt <- .estimate_missing_prices(dt, gap_opts = gap_opts)
  dt <- .add_residue_prices(dt, residue_price_factor)
  dt <- .add_proxy_prices(dt)
  dt <- .finalise_cbs_prices(dt, cbs, gap_opts = gap_opts)

  out <- tibble::new_tibble(as.list(dt), nrow = nrow(dt))
  whep_carry_access(out, cbs, trade_prices)
}

# -- Internal: trade prices ----------------------------------------------------

.empty_trade_prices <- function(dt) {
  data.table::setDT(list(
    year = .subset2(dt, "year")[0L],
    item_trade = .subset2(dt, "item_trade")[0L],
    item_code_trade = .subset2(dt, "item_code_trade")[0L],
    element = .subset2(dt, "element")[0L],
    kdollars = numeric(0L),
    tonnes = numeric(0L),
    price = numeric(0L)
  ))
}

.compute_trade_prices <- function(raw_trade = NULL) {
  cli::cli_progress_step("Reading FAOSTAT trade data")
  dt <- raw_trade %||% .read_bilateral_for_prices()

  if (!data.table::is.data.table(dt)) {
    dt <- data.table::setDT(list(
      year = .subset2(dt, "year"),
      item_trade = .subset2(dt, "item_trade"),
      item_code_trade = .subset2(dt, "item_code_trade"),
      unit = .subset2(dt, "unit"),
      element = .subset2(dt, "element"),
      value = .subset2(dt, "value")
    ))
  }

  # Fuse row filtering inside dt[i, j, by] to avoid copying unused columns or
  # non-price units from multi-million-row trade tables.
  valid_u <- c("1000 USD", "1000 US$", "kdollars", "tonnes")
  val_col <- dt[["value"]]
  keep <- !is.na(val_col) &
    val_col != 0 &
    data.table::chmatch(as.character(dt[["unit"]]), valid_u, nomatch = 0L) > 0L
  agg <- dt[
    keep,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "item_trade", "item_code_trade", "unit", "element"),
    .SDcols = "value"
  ]

  if (nrow(agg) == 0L) {
    return(.empty_trade_prices(dt))
  }

  u_col <- as.character(agg[["unit"]])
  u_col[u_col == "1000 USD" | u_col == "1000 US$"] <- "kdollars"
  data.table::set(agg, j = "unit", value = u_col)

  res <- data.table::dcast(
    agg,
    year + item_trade + item_code_trade + element ~ unit,
    value.var = "value"
  )
  if (!all(c("kdollars", "tonnes") %in% names(res))) {
    return(.empty_trade_prices(dt))
  }

  px <- res[["kdollars"]] / res[["tonnes"]]
  data.table::set(res, j = "price", value = px)
  ok <- !is.na(px) & !is.infinite(px)
  if (!all(ok)) {
    res <- res[ok]
  }
  res
}

.read_bilateral_for_prices <- function() {
  dt <- whep_read_file("faostat-trade-bilateral")
  if (data.table::is.data.table(dt)) {
    dt <- data.table::copy(dt)
  } else {
    dt <- data.table::as.data.table(dt)
  }
  data.table::setnames(dt, tolower)

  # Rename FAOSTAT columns to internal names
  fao_cols <- c("item code", "item", "element", "year", "unit", "value")
  int_cols <- c(
    "item_code_trade",
    "item_trade",
    "element",
    "year",
    "unit",
    "value"
  )
  present <- fao_cols %in% names(dt)
  data.table::setnames(dt, fao_cols[present], int_cols[present])

  # Standardise element names on unique values to avoid per-row regex scans
  el_raw <- as.character(dt[["element"]])
  u_el <- unique(el_raw)
  u_std <- data.table::fcase(
    grepl("Import", u_el) ,
    "import"              ,
    grepl("Export", u_el) ,
    "export"              ,
    default = tolower(u_el)
  )
  data.table::set(
    dt,
    j = "element",
    value = u_std[data.table::chmatch(el_raw, u_el)]
  )

  dt[, .(year, item_trade, item_code_trade, unit, element, value)]
}

# -- Internal: primary prices --------------------------------------------------

.compute_primary_prices <- function(
  primary_prod,
  value_of_production,
  trade_prices,
  gap_opts = NULL
) {
  cli::cli_progress_step("Computing primary prices")
  gap_opts <- gap_opts %||% .px_default_gap_opts()

  items_prod <- whep::items_prod_full

  # Global production totals by item without mutating caller's primary_prod
  if (data.table::is.data.table(primary_prod)) {
    prod_totals <- primary_prod[
      !is.na(unit) & unit == "tonnes",
      lapply(.SD, sum, na.rm = TRUE),
      by = c("year", "item_prod_code"),
      .SDcols = "value"
    ]
  } else {
    pp_dt <- data.table::setDT(list(
      year = .subset2(primary_prod, "year"),
      item_prod_code = .subset2(primary_prod, "item_prod_code"),
      unit = .subset2(primary_prod, "unit"),
      value = .subset2(primary_prod, "value")
    ))
    prod_totals <- pp_dt[
      !is.na(unit) & unit == "tonnes",
      lapply(.SD, sum, na.rm = TRUE),
      by = c("year", "item_prod_code"),
      .SDcols = "value"
    ]
  }

  # Export trade prices
  tp_el <- .subset2(trade_prices, "element")
  tp_idx <- which(!is.na(tp_el) & tp_el == "export")
  export_prices <- data.table::setDT(list(
    year = .subset2(trade_prices, "year")[tp_idx],
    item_trade = .subset2(trade_prices, "item_trade")[tp_idx],
    price = .subset2(trade_prices, "price")[tp_idx]
  ))
  export_bridge <- unique(data.table::setDT(list(
    item_prod = .subset2(items_prod, "item_prod"),
    item_prod_code = .subset2(items_prod, "item_prod_code")
  )))
  export_prices <- merge(
    export_prices,
    export_bridge,
    by.x = "item_trade",
    by.y = "item_prod",
    all.x = TRUE
  )
  export_prices <- export_prices[
    !is.na(item_prod_code),
    .(year, item_prod_code, price_export = price)
  ]

  dt <- merge(
    prod_totals,
    export_prices,
    by = c("year", "item_prod_code"),
    all.x = TRUE
  )

  # Add production value prices if available
  if (!is.null(value_of_production)) {
    vop <- .clean_value_of_production(value_of_production)
    vop_totals <- vop[,
      .(kdollars_prod = sum(value, na.rm = TRUE)),
      by = c("year", "item_prod_code")
    ]
    dt <- merge(
      dt,
      vop_totals,
      by = c("year", "item_prod_code"),
      all.x = TRUE
    )
    # `value == 0` (or NA) makes the ratio Inf/NaN, which is non-NA and
    # would survive the `!is.na(price)` filter below and corrupt neighbouring
    # `fill_linear()` years (whep#166). Guard it the same way the trade path
    # already filters `!is.infinite()` at `.compute_trade_prices()`.
    dt[,
      price_prod := data.table::fifelse(
        is.na(value) | value == 0,
        NA_real_,
        kdollars_prod / value
      )
    ]
  } else {
    dt[, price_prod := NA_real_]
  }

  # Prefer export price, fallback to production price
  dt[,
    price := data.table::fifelse(
      is.na(price_export),
      price_prod,
      price_export
    )
  ]

  # Gap-fill
  dt <- .px_fill_series(
    dt,
    by_cols = c("item_prod_code"),
    peer_kind = "prod",
    gap_opts = gap_opts
  )
  dt <- dt[!is.na(dt[["price"]])]
  keep_cols <- c("year", "item_prod_code", "price")
  if (isTRUE(gap_opts$include_uncertainty)) {
    keep_cols <- c(
      keep_cols,
      "imputation_status",
      "value_sd_log",
      "value_lower",
      "value_upper"
    )
  }
  dt[, keep_cols, with = FALSE]
}

.clean_value_of_production <- function(vop) {
  low_names <- tolower(names(vop))
  el_pos <- match("element", low_names)
  el_raw <- as.character(.subset2(vop, el_pos))
  u_el <- unique(el_raw)
  ok_el <- u_el[grepl(
    "Gross Production Value.*constant.*US\\$",
    u_el,
    ignore.case = TRUE
  )]
  keep_idx <- if (length(ok_el) == 0L) {
    integer(0L)
  } else {
    which(data.table::chmatch(el_raw, ok_el, nomatch = 0L) > 0L)
  }

  cols <- lapply(seq_along(vop), \(j) .subset2(vop, j)[keep_idx])
  names(cols) <- low_names
  vop <- data.table::setDT(cols)

  # Handle raw FAOSTAT columns (spaced or dotted) and pre-cleaned names
  fao_cols <- c(
    "item code",
    "item.code",
    "area code",
    "area.code",
    "unit",
    "element",
    "year",
    "value"
  )
  int_cols <- c(
    "item_prod_code",
    "item_prod_code",
    "area_code",
    "area_code",
    "unit",
    "element",
    "year",
    "value"
  )
  present <- fao_cols %in% names(vop)
  data.table::setnames(
    vop,
    fao_cols[present],
    int_cols[present]
  )

  # Ensure item_prod_code is character (matches items_prod_full)
  data.table::set(
    vop,
    j = "item_prod_code",
    value = as.character(vop[["item_prod_code"]])
  )
  n_r <- nrow(vop)
  data.table::set(vop, j = "unit", value = rep.int("kdollars", n_r))
  data.table::set(vop, j = "element", value = rep.int("production", n_r))

  if (
    .has_populated_polity_key(vop, "polity_code") ||
      .has_populated_polity_key(vop, "reporting_polity_code")
  ) {
    pol_vop <- data.table::as.data.table(.ensure_polity_key(vop))
    pol_vop <- pol_vop[!is.na(pol_vop[["polity_code"]])]
    return(pol_vop[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("year", "polity_code", "unit", "element", "item_prod_code"),
      .SDcols = "value"
    ])
  }

  # Boundary-1 FAOSTAT ingest: aggregate legacy area_code to polity level
  .aggregate_to_polities(
    vop,
    item_prod_code,
    source_label = "faostat-value-of-production"
  )
}

# -- Internal: CBS prices ------------------------------------------------------

.compute_cbs_prices_raw <- function(trade_prices) {
  cli::cli_progress_step("Computing raw CBS item prices")
  cbs_trade <- whep::cbs_trade_codes
  items <- whep::items_full

  tp_code <- .subset2(trade_prices, "item_code_trade")
  ct_code <- .subset2(cbs_trade, "item_code_trade")
  ct_cbs <- as.character(.subset2(cbs_trade, "item_cbs"))
  mapped_cbs <- ct_cbs[match(tp_code, ct_code)]
  keep <- !is.na(mapped_cbs)
  if (!any(keep)) {
    return(data.table::setDT(list(
      item_cbs = character(0L),
      year = .subset2(trade_prices, "year")[0L],
      element = character(0L),
      tonnes = numeric(0L),
      kdollars = numeric(0L),
      price = numeric(0L),
      item_cbs_code = .subset2(items, "item_cbs_code")[0L]
    )))
  }

  idx <- which(keep)
  work <- data.table::setDT(list(
    year = .subset2(trade_prices, "year")[idx],
    item_cbs = mapped_cbs[idx],
    element = .subset2(trade_prices, "element")[idx],
    tonnes = as.numeric(.subset2(trade_prices, "tonnes")[idx]),
    kdollars = as.numeric(.subset2(trade_prices, "kdollars")[idx])
  ))
  dt <- work[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "item_cbs", "element"),
    .SDcols = c("tonnes", "kdollars")
  ]
  data.table::set(dt, j = "price", value = dt[["kdollars"]] / dt[["tonnes"]])

  it_cbs <- as.character(.subset2(items, "item_cbs"))
  it_code <- .subset2(items, "item_cbs_code")
  codes <- it_code[data.table::chmatch(dt[["item_cbs"]], it_cbs)]
  data.table::set(dt, j = "item_cbs_code", value = codes)
  ok <- !is.na(codes)
  if (!all(ok)) {
    dt <- dt[ok]
  }
  data.table::setorderv(dt, c("item_cbs", "year", "element"), na.last = TRUE)
  data.table::setcolorder(
    dt,
    c(
      "item_cbs",
      "year",
      "element",
      "tonnes",
      "kdollars",
      "price",
      "item_cbs_code"
    )
  )
  dt
}

.estimate_missing_prices <- function(dt, gap_opts = NULL) {
  cli::cli_progress_step("Estimating missing prices")
  gap_opts <- gap_opts %||% .px_default_gap_opts()

  # Palm kernel prices: estimate from palm oil price ratio
  pk <- dt[item_cbs_code %in% c(2562L, 2577L)]
  if (nrow(pk) > 0) {
    pk_wide <- data.table::dcast(
      pk[, .(year, item_cbs_code, element, price)],
      year + element ~ paste0("x", item_cbs_code),
      value.var = "price"
    )
    if (all(c("x2562", "x2577") %in% names(pk_wide))) {
      pk_fill <- .px_pk_fill_ratio(pk_wide, gap_opts)
      if (nrow(pk_fill) > 0) {
        pk_fill[, x2562 := x2577 * price_scaling]
        pk_new <- pk_fill[, .(
          year,
          element,
          item_cbs_code = 2562L,
          price = x2562
        )]
        # Replace only the specific (year, element) rows being
        # estimated. A keyed anti-join avoids the cross-product of
        # {years} x {elements} that would delete genuine prices for
        # untouched (year, element) pairs.
        dt <- dt[
          !pk_new,
          on = c("year", "element", "item_cbs_code")
        ]
        items <- data.table::as.data.table(whep::items_full)
        pk_new[,
          item_cbs := items$item_cbs[
            match(2562L, items$item_cbs_code)
          ]
        ]
        dt <- data.table::rbindlist(
          list(dt, pk_new),
          use.names = TRUE,
          fill = TRUE
        )
      }
    }
  }

  # Remove infinite prices
  dt <- dt[!is.infinite(price) & !is.na(item_cbs)]

  # Add proxy prices for items without data
  .add_price_proxies(dt)
}

.add_price_proxies <- function(dt) {
  proxy_map <- list(
    list(from = "Soyabean Cake", to = "Soy hulls", factor = 0.1),
    list(
      from = "Sugar (Raw Equivalent)",
      to = "Alcohol, Non-Food",
      factor = 1.0
    ),
    list(from = "DDGS", to = "DDGS Barley", factor = 1.0),
    list(from = "DDGS", to = "Cake, maize", factor = 1.0)
  )

  items <- data.table::as.data.table(whep::items_full)
  items_bridge <- unique(items[, .(item_cbs, item_cbs_code)])

  added <- list()
  for (pm in proxy_map) {
    source_rows <- dt[item_cbs == pm$from]
    if (nrow(source_rows) > 0) {
      new_rows <- data.table::copy(source_rows)
      new_rows[, `:=`(
        item_cbs = pm$to,
        price = price * pm$factor
      )]
      new_rows[,
        item_cbs_code := items_bridge$item_cbs_code[
          match(pm$to, items_bridge$item_cbs)
        ]
      ]
      added[[length(added) + 1L]] <- new_rows
    }
  }
  if (length(added) > 0L) {
    dt <- data.table::rbindlist(
      c(list(dt), added),
      use.names = TRUE,
      fill = TRUE
    )
  }
  dt
}

.add_residue_prices <- function(dt, residue_price_factor) {
  cli::cli_progress_step("Adding residue prices")
  items <- whep::items_full
  dt <- .add_residue_item_traits(dt)

  # Ensure tonnes and kdollars are filled for proxy items
  tn <- dt[["tonnes"]]
  kd <- dt[["kdollars"]]
  na_tn <- is.na(tn)
  if (any(na_tn)) {
    tn[na_tn] <- 1000
    data.table::set(dt, j = "tonnes", value = tn)
  }
  na_kd <- is.na(kd)
  if (any(na_kd)) {
    kd[na_kd] <- tn[na_kd] * dt[["price"]][na_kd]
    data.table::set(dt, j = "kdollars", value = kd)
  }

  # Reaggregate products and their residues onto CBS items
  combined <- .bind_product_and_residue(dt, residue_price_factor)
  combined <- combined[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "element", "item_cbs"),
    .SDcols = c("tonnes", "kdollars")
  ]
  data.table::set(
    combined,
    j = "price",
    value = combined[["kdollars"]] / combined[["tonnes"]]
  )

  # Re-add item codes
  it_cbs <- as.character(.subset2(items, "item_cbs"))
  it_code <- .subset2(items, "item_cbs_code")
  codes <- it_code[data.table::chmatch(combined[["item_cbs"]], it_cbs)]
  data.table::set(combined, j = "item_cbs_code", value = codes)
  .warn_unmapped_price_items(combined)
  data.table::set(
    combined,
    j = "source",
    value = rep.int("original", nrow(combined))
  )
  combined
}

# Attach the CBS category (`Cat_1`) and the herbaceous/woody habit needed
# to route an item's residues. `Herb_Woody` comes from the production
# items and is missing for every CBS item without a matching primary
# crop, so it is only read through .residue_item_cbs(), which defaults a
# missing habit instead of returning NA (#228).
.add_residue_item_traits <- function(dt) {
  items <- whep::items_full
  items_prod <- whep::items_prod_full

  hw_raw <- .subset2(items_prod, "Herb_Woody")
  hw_code_raw <- .subset2(items_prod, "item_cbs_code")
  hw_ok <- !is.na(hw_raw) & !is.na(hw_code_raw)
  hw_code <- hw_code_raw[hw_ok]
  hw_val <- hw_raw[hw_ok]
  keep_hw <- !duplicated(hw_code)
  hw_code <- hw_code[keep_hw]
  hw_val <- hw_val[keep_hw]

  ic_cbs <- as.character(.subset2(items, "item_cbs"))
  ic_code <- .subset2(items, "item_cbs_code")
  ic_cat1 <- .subset2(items, "Cat_1")
  ic_grp <- .subset2(items, "group")
  dt_cbs <- as.character(dt[["item_cbs"]])
  dt_code <- dt[["item_cbs_code"]]

  c_idx <- vctrs::vec_match(
    tibble::new_tibble(
      list(item_cbs = dt_cbs, item_cbs_code = dt_code),
      nrow = nrow(dt)
    ),
    tibble::new_tibble(
      list(item_cbs = ic_cbs, item_cbs_code = ic_code),
      nrow = length(ic_cbs)
    )
  )
  h_idx <- match(dt_code, hw_code)

  out <- data.table::copy(dt)
  data.table::set(out, j = "Cat_1", value = ic_cat1[c_idx])
  data.table::set(out, j = "group", value = ic_grp[c_idx])
  data.table::set(out, j = "Herb_Woody", value = hw_val[h_idx])
  out
}

.bind_product_and_residue <- function(dt, residue_price_factor) {
  product <- data.table::copy(dt)
  product[, product_residue := "Product"]

  residue <- .residue_bearing_items(dt)
  .warn_missing_crop_habit(residue)
  residue[, `:=`(
    product_residue = "Residue",
    item_cbs = .residue_item_cbs(Cat_1, Herb_Woody),
    kdollars = kdollars * residue_price_factor
  )]

  data.table::rbindlist(list(product, residue))
}

# Only primary crops and grassland bear crop residues. Processed and
# animal products have none, and giving them a residue row pooled their
# mass and value into a bucket that was silently dropped later on.
.residue_bearing_items <- function(dt) {
  dt[group %in% c("Primary crops", "Grass") | !is.na(Herb_Woody)]
}

# Residue routing of afsetools' residues_as_items(): cereal and pulse
# residues are straw, woody crops give firewood, and everything else is
# lumped into other crop residues. A missing habit takes the herbaceous
# default (the majority class), which .warn_missing_crop_habit() reports.
.residue_item_cbs <- function(cat_1, herb_woody) {
  is_woody <- !is.na(herb_woody) & herb_woody == "Woody"
  data.table::fifelse(
    cat_1 %in% c("Cereals", "Pulses"),
    "Straw",
    data.table::fifelse(is_woody, "Firewood", "Other crop residues")
  )
}

.warn_missing_crop_habit <- function(residue) {
  habitless <- unique(residue[is.na(Herb_Woody), item_cbs])
  if (length(habitless) == 0) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    paste(
      "No herbaceous/woody habit for {length(habitless)} residue-bearing",
      "item{?s}; assuming herbaceous."
    ),
    "i" = "Item{?s}: {.val {habitless}}.",
    "i" = paste(
      "Set {.field Name} in {.file items_prod_full_raw.csv} to route",
      "residues explicitly."
    )
  ))
}

.warn_unmapped_price_items <- function(combined) {
  unmapped <- unique(combined[is.na(item_cbs_code), item_cbs])
  if (length(unmapped) == 0) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "Dropping {length(unmapped)} priced item{?s} with no CBS item code.",
    "i" = "Item{?s}: {.val {unmapped}}."
  ))
}

.add_proxy_prices <- function(dt) {
  cli::cli_progress_step("Adding proxy prices for missing items")
  items <- data.table::as.data.table(whep::items_full)
  items_bridge <- unique(items[, .(item_cbs, item_cbs_code)])

  # Proxy mappings: source item -> target item (+ price factor)
  proxy_map <- list(
    list(
      from = "Wheat and products",
      to = "Brans",
      code = 2111L,
      factor = 0.2
    ),
    list(
      from = "Sugar (Raw Equivalent)",
      to = "Sugar non-centrifugal",
      code = 2541L,
      factor = 1.0
    ),
    list(
      from = "Rice and products",
      to = "Ricebran Oil",
      code = 2581L,
      factor = 1.0
    )
  )

  estimated <- list()
  for (pm in proxy_map) {
    source_rows <- dt[item_cbs == pm$from]
    if (nrow(source_rows) > 0) {
      new_rows <- data.table::copy(source_rows)
      new_rows[, `:=`(
        item_cbs = pm$to,
        item_cbs_code = pm$code,
        price = price * pm$factor,
        source = "estimated"
      )]
      estimated <- c(estimated, list(new_rows))
    }
  }

  if (length(estimated) > 0) {
    est_dt <- data.table::rbindlist(estimated, use.names = TRUE, fill = TRUE)
    dt <- data.table::rbindlist(
      list(dt, est_dt),
      use.names = TRUE,
      fill = TRUE
    )
  }

  # Where both original and estimated exist, prefer original
  dt <- dt[!is.na(dt[["item_cbs_code"]])]
  if (nrow(dt) == 0L) {
    return(data.table::setDT(list(
      year = dt[["year"]][0L],
      element = dt[["element"]][0L],
      item_cbs = dt[["item_cbs"]][0L],
      item_cbs_code = dt[["item_cbs_code"]][0L],
      price = numeric(0L)
    )))
  }

  px_vals <- dt[["price"]]
  src_vals <- dt[["source"]]
  prio <- data.table::fifelse(
    is.na(px_vals),
    3L,
    data.table::fifelse(src_vals == "original", 1L, 2L)
  )
  work <- data.table::setDT(list(
    year = dt[["year"]],
    element = dt[["element"]],
    item_cbs = dt[["item_cbs"]],
    item_cbs_code = dt[["item_cbs_code"]],
    price = px_vals,
    prio = prio
  ))
  data.table::setorderv(
    work,
    c("year", "element", "item_cbs", "item_cbs_code", "prio")
  )
  out <- unique(
    work,
    by = c("year", "element", "item_cbs", "item_cbs_code")
  )
  data.table::set(out, j = "prio", value = NULL)
  out
}

.finalise_cbs_prices <- function(dt, cbs, gap_opts = NULL) {
  cli::cli_progress_step("Finalising CBS prices")
  gap_opts <- gap_opts %||% .px_default_gap_opts()

  # Every year x item combination actually present in CBS, i.e. each
  # item's own CBS year span (not a global min/max across all items).
  # Extract only key columns so caller's `cbs` is never mutated.
  cbs_items <- unique(data.table::setDT(list(
    year = .subset2(cbs, "year"),
    item_cbs_code = .subset2(cbs, "item_cbs_code")
  )))

  # Item/element combinations known from the price table, restricted to
  # items that actually appear in the CBS (drops price-only items that
  # were never a CBS item at all).
  item_elements <- unique(
    dt[
      item_cbs_code %in% cbs_items$item_cbs_code,
      .(item_cbs, item_cbs_code, element)
    ]
  )

  # Target grid: each item's CBS years crossed with its own known
  # elements, so completion/extrapolation below never reaches a year in
  # which that item was not part of the CBS.
  target <- merge(
    cbs_items,
    item_elements,
    by = "item_cbs_code",
    allow.cartesian = TRUE
  )

  dt <- merge(
    target,
    dt[, .(year, item_cbs, item_cbs_code, element, price)],
    by = c("year", "item_cbs_code", "item_cbs", "element"),
    all.x = TRUE
  )

  # Gap-fill prices over time, within each item's own CBS year span
  dt <- .px_fill_series(
    dt,
    by_cols = c("item_cbs_code", "element"),
    peer_kind = "cbs",
    gap_opts = gap_opts
  )

  dt <- dt[!is.na(dt[["item_cbs"]]) & !is.na(dt[["element"]])]
  keep_cols <- c("year", "element", "item_cbs_code", "price")
  if (isTRUE(gap_opts$include_uncertainty)) {
    keep_cols <- c(
      keep_cols,
      "imputation_status",
      "value_sd_log",
      "value_lower",
      "value_upper"
    )
  }
  dt[, keep_cols, with = FALSE]
}

# -- Internal: bounded gapfilling and panel-model helpers ----------------------

.px_default_gap_opts <- function() {
  list(
    method = "legacy",
    max_gap = Inf,
    max_jump = Inf,
    breaks = NULL,
    include_uncertainty = FALSE
  )
}

.px_peer_group <- function(dt, peer_kind) {
  if (identical(peer_kind, "prod")) {
    tbl <- whep::items_prod_full
    codes <- as.character(dt[["item_prod_code"]])
    idx <- match(codes, as.character(tbl[["item_prod_code"]]))
  } else {
    tbl <- whep::items_full
    codes <- as.integer(dt[["item_cbs_code"]])
    idx <- match(codes, as.integer(tbl[["item_cbs_code"]]))
  }
  cat1 <- as.character(tbl[["Cat_1"]][idx])
  grp <- as.character(tbl[["group"]][idx])
  out <- ifelse(!is.na(cat1) & nzchar(cat1), cat1, grp)
  out[is.na(out) | !nzchar(out)] <- "__global__"
  out
}

.px_pk_fill_ratio <- function(pk_wide, gap_opts) {
  pk_wide[, price_scaling := x2562 / x2577]
  if (identical(gap_opts$method, "legacy")) {
    pk_wide <- fill_linear(
      pk_wide,
      price_scaling,
      time_col = year,
      .by = "element",
      max_gap = gap_opts$max_gap,
      max_jump = gap_opts$max_jump,
      breaks = gap_opts$breaks
    )
    data.table::setDT(pk_wide)
    return(pk_wide[source_price_scaling == "First value carried backwards"])
  }
  p_opts <- list(
    denoise_observed = FALSE,
    max_distance = gap_opts$max_gap,
    max_interior_gap = gap_opts$max_gap,
    beyond_cap = "leave_open",
    breaks = .apl_breaks_tbl(gap_opts$breaks)
  )
  if (identical(gap_opts$method, "ssm_peer")) {
    data.table::set(pk_wide, j = ".pk_peer", value = rep("all", nrow(pk_wide)))
    p_opts$peer_by <- ".pk_peer"
  }
  imp <- data.table::as.data.table(.apl_run_panel_impute(
    pk_wide,
    val_nm = "price_scaling",
    by_cols = "element",
    method = gap_opts$method,
    opts = p_opts
  ))
  mask <- imp[["status"]] == "imputed" &
    imp[["gap_position"]] == "backward" &
    is.finite(imp[["price_scaling"]]) &
    imp[["price_scaling"]] > 0
  imp[mask]
}

.px_fill_series <- function(dt, by_cols, peer_kind, gap_opts) {
  if (identical(gap_opts$method, "legacy")) {
    return(.px_fill_legacy(dt, by_cols, gap_opts))
  }
  .px_fill_panel(dt, by_cols, peer_kind, gap_opts)
}

.px_fill_legacy <- function(dt, by_cols, gap_opts) {
  res <- fill_linear(
    dt,
    price,
    time_col = year,
    .by = by_cols,
    max_gap = gap_opts$max_gap,
    max_jump = gap_opts$max_jump,
    breaks = gap_opts$breaks
  )
  data.table::setDT(res)
  if (isTRUE(gap_opts$include_uncertainty)) {
    src <- as.character(res[["source_price"]])
    val <- as.numeric(res[["price"]])
    st <- data.table::fifelse(
      src == "Original",
      "observed",
      data.table::fifelse(src == "Gap not filled", "unfilled", "imputed")
    )
    is_obs <- st == "observed"
    data.table::set(res, j = "imputation_status", value = st)
    data.table::set(
      res,
      j = "value_sd_log",
      value = data.table::fifelse(is_obs, 0, NA_real_)
    )
    data.table::set(
      res,
      j = "value_lower",
      value = data.table::fifelse(is_obs, val, NA_real_)
    )
    data.table::set(
      res,
      j = "value_upper",
      value = data.table::fifelse(is_obs, val, NA_real_)
    )
  }
  res
}

.px_fill_panel <- function(dt, by_cols, peer_kind, gap_opts) {
  work <- data.table::copy(data.table::as.data.table(dt))
  p_opts <- list(
    denoise_observed = FALSE,
    max_distance = gap_opts$max_gap,
    max_interior_gap = gap_opts$max_gap,
    beyond_cap = "leave_open",
    breaks = .apl_breaks_tbl(gap_opts$breaks)
  )
  if (identical(gap_opts$method, "ssm_peer")) {
    data.table::set(
      work,
      j = ".px_peer_grp",
      value = .px_peer_group(work, peer_kind)
    )
    p_opts$peer_by <- if ("element" %in% by_cols) {
      c("element", ".px_peer_grp")
    } else {
      ".px_peer_grp"
    }
  }
  imp <- .apl_run_panel_impute(
    work,
    val_nm = "price",
    by_cols = by_cols,
    method = gap_opts$method,
    opts = p_opts
  )
  imp <- .apl_panel_max_jump(
    imp,
    by_cols = by_cols,
    val_nm = "price",
    max_jump = gap_opts$max_jump
  )
  if (isTRUE(gap_opts$include_uncertainty)) {
    data.table::set(
      imp,
      j = "imputation_status",
      value = as.character(imp[["status"]])
    )
    data.table::set(
      imp,
      j = "value_sd_log",
      value = as.numeric(imp[["sd_log"]])
    )
    data.table::set(imp, j = "value_lower", value = as.numeric(imp[["lower"]]))
    data.table::set(imp, j = "value_upper", value = as.numeric(imp[["upper"]]))
  }
  imp
}
