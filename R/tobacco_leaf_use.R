# Tobacco leaf manufactured into products (whep#1390).
#
# The non-food Commodity Balances (`faostat-cbs-new`) report tobacco as
# unmanufactured leaf (826) and three manufactured products (828 cigarettes,
# 829 cigars, 831 other manufactured tobacco), all mapped onto CBS Tobacco.
# The leaf link has no `Processed` element, so the leaf that goes into a
# factory is booked as 826 `other_uses`, and the products made from it are
# then exported or used again. Since whep#1276 the products' production is
# not booked as supply (`.cb_chain_downstream_codes()`), so the summed uses
# exceed the supply by the manufactured output and the balance closes through
# a stock withdrawal that has no stock behind it: on the pin, the Netherlands
# 2019 reports 66.2 kt of leaf `other_uses` and 54.3 kt of 831 production,
# 64.1 kt of 831 exported.
#
# Removing the second count needs the leaf content of a tonne of product,
# and no sourced ratio is in the repo: a cigarette also holds paper and
# filter, and Ukraine 2019 reports 56 kt of products against 29.7 kt of leaf
# `other_uses`. Which treatment to use is a science decision, so it is
# selectable; see `tobacco_leaf_use` in `build_commodity_balances()`.
#
# No precedent settles the ratio (searched 2026-10-07 and re-checked
# 2026-12-25). FAO's Technical Conversion Factors for Agricultural Commodities
# (https://www.fao.org/fileadmin/templates/ess/documents/methodology/tcf.pdf)
# has no tobacco entry; it is "limited almost exclusively to edible
# products". USDA ERS Agricultural Handbook No. 697 provides farm-sales-weight
# to processed-weight factors by tobacco class rather than a single global
# leaf-to-manufactured-product mass ratio. FABIO
# (github.com/fineprint-global/fabio) carries two factor sets that disagree,
# and neither cites a source: `inst/tcf_btd.csv` turns traded product into
# leaf by dividing by 0.9 (828), 0.6 (829) and 0.9 (831), while
# `inst/sua/tcf_sua_expert.csv` gives leaf-to-product extraction rates of
# 0.68 (cigarettes) and 0.375 (cigars). Edu's Global `commodity_balances.r`,
# from which `.get_fiber_tobacco()` descends, sums all four links unconverted,
# which is the double count itself. The afse-wiki decision
# `methodological-decisions-ask-before-acting` forbids choosing a conversion
# factor silently, so the default keeps the record as published.

#' Diagnose tobacco leaf-to-product double-counting
#'
#' @description
#' Quantifies per-polity-year double-counting between unmanufactured tobacco
#' leaf (`826`) `other_uses` and manufactured tobacco products (`828`
#' cigarettes, `829` cigars and cheroots, `831` other manufactured tobacco) in
#' a `faostat-cbs-new`-shaped table (`whep#1390`). Because downstream
#' manufactured production is excluded from CBS supply (`whep#1276`), leaf
#' entering a factory is booked as `826` `other_uses` while the resulting
#' products are exported or consumed again, forcing the aggregated Tobacco
#' balance to close through a phantom stock withdrawal.
#'
#' In addition to polity-years reporting positive `828`/`829`/`831`
#' `production` (`source_mechanism = "reported_production"`), FAOSTAT often
#' omits manufactured `production` and balances net manufactured exports with
#' negative `residuals` (`source_mechanism = "unreported_net_outflow"`). By
#' default the returned rows cover reported manufacturing only, while the
#' `summary` attribute always records both mechanisms.
#'
#' The default `leaf_ratio = 1` (one tonne of leaf per tonne of manufactured
#' product) is assumed, unverified: FAO's Technical Conversion Factors for
#' Agricultural Commodities omit tobacco, USDA ERS Agricultural Handbook No.
#' 697 reports leaf processing factors by tobacco class rather than a global
#' product ratio, and FABIO's two conversion tables disagree without citing
#' sources. Non-mutating diagnostic; alters no published balance-sheet value.
#'
#' @param cbs_new Data frame, tibble, or `data.table` containing
#'   `faostat-cbs-new`-shaped rows with columns `year`, `item_cbs_code`,
#'   `element`, `value`, and either `polity_code` or `reporting_polity_code`.
#'   An optional `unit` column is checked for mixed units.
#' @param leaf_ratio Positive finite numeric scalar giving tonnes of
#'   unmanufactured leaf (`826`) assumed per tonne of manufactured tobacco
#'   (`828`/`829`/`831`). Defaults to `1` (assumed, unverified mass-for-mass
#'   ratio).
#' @param min_year Optional finite numeric scalar giving the first year to
#'   include. Defaults to `2014L`, matching the `year > 2013` span that
#'   `.get_fiber_tobacco()` reads from `faostat-cbs-new`. Pass `NULL` to
#'   include all years present in `cbs_new`.
#' @param include_unreported Logical scalar. When `FALSE` (default), return
#'   only polity-years with positive reported `828`/`829`/`831` `production`.
#'   When `TRUE`, also include polity-years with zero reported manufactured
#'   production but positive net manufactured outflow
#'   (`export + other_uses - import > 0`).
#'
#' @return A tibble ordered by `(year, polity_code)` with columns:
#'   - `year`: integer calendar year.
#'   - `polity_code`: year-aware reporting polity code.
#'   - `leaf_production`: unmanufactured leaf (`826`) production.
#'   - `leaf_other_uses`: unmanufactured leaf (`826`) `other_uses` before
#'     deduction.
#'   - `manuf_production`: reported manufactured tobacco (`828`/`829`/`831`)
#'     production.
#'   - `manuf_net_outflow`: manufactured `export + other_uses - import`.
#'   - `deducted_other_uses`: leaf `other_uses` deducted at `leaf_ratio`,
#'     capped at `max(leaf_other_uses, 0)`.
#'   - `uncovered_manuf_production`: excess of `manuf_production * leaf_ratio`
#'     above `max(leaf_other_uses, 0)`.
#'   - `net_leaf_other_uses_after`: remaining leaf `other_uses` after
#'     deduction, floored at zero.
#'   - `implied_phantom_withdrawal`: supply shortfall booked as stock
#'     withdrawal before deduction once `828`/`829`/`831` production is
#'     excluded from supply (`uses - supply`, positive for a withdrawal).
#'   - `phantom_withdrawal_after`: remaining shortfall after subtracting
#'     `deducted_other_uses`.
#'   - `manuf_codes`: comma-separated sorted manufactured item codes with
#'     positive reported production (`""` when none).
#'   - `source_mechanism`: `"reported_production"` or
#'     `"unreported_net_outflow"`.
#'
#'   Carries a `summary` attribute (`attr(x, "summary")`) listing counts and
#'   totals for both the returned rows and unreported manufactured outflows.
#'
#' @export
#'
#' @examples
#' cbs_ex <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
#'   2019L, "NLD-1830-2025", 826L,           "import",     94,
#'   2019L, "NLD-1830-2025", 826L,           "export",     28,
#'   2019L, "NLD-1830-2025", 826L,           "other_uses", 66,
#'   2019L, "NLD-1830-2025", 831L,           "production", 54,
#'   2019L, "NLD-1830-2025", 831L,           "import",     10,
#'   2019L, "NLD-1830-2025", 831L,           "export",     64,
#'   2019L, "UKR-2014-2025", 826L,           "production", 2,
#'   2019L, "UKR-2014-2025", 826L,           "import",     28,
#'   2019L, "UKR-2014-2025", 826L,           "other_uses", 30,
#'   2019L, "UKR-2014-2025", 828L,           "production", 55,
#'   2019L, "UKR-2014-2025", 828L,           "export",     26,
#'   2019L, "UKR-2014-2025", 828L,           "other_uses", 29
#' )
#' diag <- diagnose_tobacco_manufacturing(cbs_ex)
#' diag[, c("polity_code", "deducted_other_uses", "uncovered_manuf_production")]
diagnose_tobacco_manufacturing <- function(
  cbs_new,
  leaf_ratio = 1,
  min_year = 2014L,
  include_unreported = FALSE
) {
  .validate_tobacco_diag_args(
    cbs_new,
    leaf_ratio = leaf_ratio,
    min_year = min_year,
    include_unreported = include_unreported
  )
  pol_df <- .ensure_polity_key(cbs_new, area_col = NULL)
  tob_codes <- c(.tobacco_leaf_code, .tobacco_product_codes)
  keep <- pol_df[["item_cbs_code"]] %in%
    tob_codes &
    !is.na(pol_df[["polity_code"]]) &
    !is.na(pol_df[["year"]])
  if (!is.null(min_year)) {
    keep <- keep & pol_df[["year"]] >= min_year
  }
  if (!any(keep)) {
    return(.tobacco_diag_empty(leaf_ratio, min_year, include_unreported))
  }

  sub_cols <- intersect(
    c("year", "polity_code", "item_cbs_code", "element", "value", "unit"),
    names(pol_df)
  )
  tob_dt <- data.table::setDT(as.list(pol_df)[sub_cols])[keep]
  if (rlang::has_name(tob_dt, "unit")) {
    .abort_if_units_mixed(tob_dt, "cbs_new")
  }

  agg <- .tobacco_diag_aggregate(tob_dt, leaf_ratio = leaf_ratio)
  reported <- agg[agg$manuf_production > 0, , drop = FALSE]
  unreported <- agg[
    agg$manuf_production <= 0 & agg$manuf_net_outflow > 0,
    ,
    drop = FALSE
  ]
  out <- if (include_unreported) {
    agg[
      agg$manuf_production > 0 | agg$manuf_net_outflow > 0,
      ,
      drop = FALSE
    ]
  } else {
    reported
  }
  out <- out[order(out$year, out$polity_code), , drop = FALSE]
  attr(out, "summary") <- .tobacco_diag_summary(
    out = out,
    reported = reported,
    unreported = unreported,
    leaf_ratio = leaf_ratio,
    min_year = min_year,
    include_unreported = include_unreported
  )
  out
}

.tobacco_leaf_use_choices <- function() {
  c("as_published", "one_to_one")
}

# FAOSTAT item codes of the tobacco chain.
.tobacco_leaf_code <- 826L
.tobacco_product_codes <- c(828L, 829L, 831L)

.validate_tobacco_leaf_ratio <- function(leaf_ratio) {
  valid <- is.numeric(leaf_ratio) &&
    length(leaf_ratio) == 1L &&
    is.finite(leaf_ratio) &&
    leaf_ratio > 0
  if (!valid) {
    cli::cli_abort(
      "{.arg leaf_ratio} must be a single finite positive number.",
      class = "whep_error_tobacco_leaf_ratio"
    )
  }
  invisible(as.double(leaf_ratio))
}

.validate_tobacco_diag_args <- function(
  cbs_new,
  leaf_ratio,
  min_year,
  include_unreported
) {
  if (!is.data.frame(cbs_new)) {
    cli::cli_abort(
      "{.arg cbs_new} must be a data frame.",
      class = "whep_error_tobacco_diag_input"
    )
  }
  req_cols <- c("year", "item_cbs_code", "element", "value")
  missing_cols <- req_cols[!rlang::has_name(cbs_new, req_cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg cbs_new} is missing required column{?s}: {.field {missing_cols}}.",
      class = "whep_error_tobacco_diag_input"
    )
  }
  .validate_tobacco_leaf_ratio(leaf_ratio)
  if (
    !is.null(min_year) &&
      !(is.numeric(min_year) && length(min_year) == 1L && is.finite(min_year))
  ) {
    cli::cli_abort(
      "{.arg min_year} must be {.code NULL} or a single finite number.",
      class = "whep_error_tobacco_diag_input"
    )
  }
  if (!rlang::is_bool(include_unreported)) {
    cli::cli_abort(
      "{.arg include_unreported} must be {.code TRUE} or {.code FALSE}.",
      class = "whep_error_tobacco_diag_input"
    )
  }
  invisible(TRUE)
}

.tobacco_diag_empty <- function(leaf_ratio, min_year, include_unreported) {
  out <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    leaf_production = double(),
    leaf_other_uses = double(),
    manuf_production = double(),
    manuf_net_outflow = double(),
    deducted_other_uses = double(),
    uncovered_manuf_production = double(),
    net_leaf_other_uses_after = double(),
    implied_phantom_withdrawal = double(),
    phantom_withdrawal_after = double(),
    manuf_codes = character(),
    source_mechanism = character()
  )
  attr(out, "summary") <- .tobacco_diag_summary(
    out = out,
    reported = out,
    unreported = out,
    leaf_ratio = leaf_ratio,
    min_year = min_year,
    include_unreported = include_unreported
  )
  out
}

.tobacco_diag_aggregate <- function(tob_dt, leaf_ratio) {
  leaf_code <- .tobacco_leaf_code
  prod_codes <- .tobacco_product_codes
  raw <- tob_dt[,
    .(
      leaf_production = sum(
        value[item_cbs_code == leaf_code & element == "production"],
        na.rm = TRUE
      ),
      leaf_import = sum(
        value[item_cbs_code == leaf_code & element == "import"],
        na.rm = TRUE
      ),
      leaf_export = sum(
        value[item_cbs_code == leaf_code & element == "export"],
        na.rm = TRUE
      ),
      leaf_other_uses = sum(
        value[item_cbs_code == leaf_code & element == "other_uses"],
        na.rm = TRUE
      ),
      manuf_production = sum(
        value[item_cbs_code %in% prod_codes & element == "production"],
        na.rm = TRUE
      ),
      manuf_import = sum(
        value[item_cbs_code %in% prod_codes & element == "import"],
        na.rm = TRUE
      ),
      manuf_export = sum(
        value[item_cbs_code %in% prod_codes & element == "export"],
        na.rm = TRUE
      ),
      manuf_other_uses = sum(
        value[item_cbs_code %in% prod_codes & element == "other_uses"],
        na.rm = TRUE
      ),
      manuf_codes = paste(
        sort(unique(as.integer(
          item_cbs_code[
            item_cbs_code %in%
              prod_codes &
              element == "production" &
              !is.na(value) &
              value > 0
          ]
        ))),
        collapse = ","
      )
    ),
    by = c("year", "polity_code")
  ]

  manuf_net_outflow <- (raw$manuf_export + raw$manuf_other_uses) -
    raw$manuf_import
  implied_leaf <- raw$manuf_production * leaf_ratio
  leaf_pos <- pmax(raw$leaf_other_uses, 0)
  deducted <- pmin(leaf_pos, implied_leaf)
  uncovered <- pmax(implied_leaf - leaf_pos, 0)
  net_after <- pmax(raw$leaf_other_uses - implied_leaf, 0)
  phantom_raw <- (raw$leaf_other_uses +
    raw$manuf_other_uses +
    raw$leaf_export +
    raw$manuf_export) -
    (raw$leaf_production + raw$leaf_import + raw$manuf_import)
  phantom_after <- phantom_raw - deducted
  mechanism <- ifelse(
    raw$manuf_production > 0,
    "reported_production",
    "unreported_net_outflow"
  )

  tibble::tibble(
    year = as.integer(raw$year),
    polity_code = as.character(raw$polity_code),
    leaf_production = as.double(raw$leaf_production),
    leaf_other_uses = as.double(raw$leaf_other_uses),
    manuf_production = as.double(raw$manuf_production),
    manuf_net_outflow = as.double(manuf_net_outflow),
    deducted_other_uses = as.double(deducted),
    uncovered_manuf_production = as.double(uncovered),
    net_leaf_other_uses_after = as.double(net_after),
    implied_phantom_withdrawal = as.double(phantom_raw),
    phantom_withdrawal_after = as.double(phantom_after),
    manuf_codes = as.character(raw$manuf_codes),
    source_mechanism = as.character(mechanism)
  )
}

.tobacco_diag_summary <- function(
  out,
  reported,
  unreported,
  leaf_ratio,
  min_year,
  include_unreported
) {
  unrep_overlap <- pmin(
    pmax(unreported$leaf_other_uses, 0),
    unreported$manuf_net_outflow * leaf_ratio
  )
  list(
    leaf_ratio = as.double(leaf_ratio),
    min_year = if (is.null(min_year)) NA_integer_ else as.integer(min_year),
    include_unreported = include_unreported,
    n_polity_years = nrow(out),
    n_polities = length(unique(out$polity_code)),
    reported_polity_years = nrow(reported),
    reported_polities = length(unique(reported$polity_code)),
    total_leaf_other_uses = sum(out$leaf_other_uses),
    total_manuf_production = sum(out$manuf_production),
    total_deducted_other_uses = sum(out$deducted_other_uses),
    total_uncovered_manuf = sum(out$uncovered_manuf_production),
    total_phantom_withdrawal = sum(out$implied_phantom_withdrawal),
    total_phantom_after = sum(out$phantom_withdrawal_after),
    unreported_polity_years = nrow(unreported),
    unreported_polities = length(unique(unreported$polity_code)),
    unreported_net_outflow = sum(unreported$manuf_net_outflow),
    unreported_leaf_overlap = sum(unrep_overlap),
    unreported_phantom_withdrawal = sum(unreported$implied_phantom_withdrawal)
  )
}

# Treat the leaf manufactured into products in `faostat-cbs-new`.
#
# `"as_published"` returns `cbs_new` as read. `"one_to_one"` subtracts each
# country-year's production of 828/829/831 (scaled by `leaf_ratio`) from its
# 826 `other_uses`, floored at zero, as leaf processed into products. The
# default `leaf_ratio = 1` is ASSUMED, UNVERIFIED: no conversion factor was
# found. The floor keeps a use from going negative where the products
# outweigh the leaf use; the remainder then stays in the balance as stock
# change rather than being hidden.
.cbs_tobacco_leaf_use <- function(
  cbs_new,
  method = .tobacco_leaf_use_choices(),
  leaf_ratio = 1
) {
  method <- rlang::arg_match(method, .tobacco_leaf_use_choices())
  leaf_ratio <- .validate_tobacco_leaf_ratio(leaf_ratio)
  if (method == "as_published" || nrow(cbs_new) == 0L) {
    return(cbs_new)
  }
  dt <- data.table::copy(data.table::as.data.table(cbs_new))
  orig_cols <- names(dt)
  dt <- data.table::as.data.table(.ensure_polity_key(dt))
  manufactured <- dt[
    item_cbs_code %in% .tobacco_product_codes & element == "production",
    .(manufactured = sum(value, na.rm = TRUE) * leaf_ratio),
    by = c("polity_code", "year")
  ]
  is_leaf_use <- dt$item_cbs_code == .tobacco_leaf_code &
    dt$element == "other_uses"
  leaf <- manufactured[
    dt[is_leaf_use],
    on = c("polity_code", "year")
  ]
  # Polities with no manufactured production keep their leaf use: zero is the
  # absence of a production row, not a fill.
  leaf[is.na(manufactured), manufactured := 0]
  leaf[
    manufactured > 0,
    `:=`(value = pmax(value - manufactured, 0))
  ]
  if ("fao_flag" %in% names(leaf)) {
    leaf[manufactured > 0, fao_flag := NA_character_]
  }
  leaf[, manufactured := NULL]
  data.table::rbindlist(
    list(
      dt[!is_leaf_use, orig_cols, with = FALSE],
      leaf[, orig_cols, with = FALSE]
    ),
    use.names = TRUE
  )
}
