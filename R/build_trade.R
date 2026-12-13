#' Build detailed bilateral trade matrix
#'
#' @description
#' Construct the detailed bilateral trade matrix (DTM) from the FAOSTAT
#' Detailed Trade Matrix pin. Reports trade flows between pairs of
#' countries with their trade shares, aggregated to polity level and
#' mapped to CBS item codes.
#'
#' Optionally extends the time series by joining with commodity balance
#' sheet years and gap-filling country shares via linear interpolation.
#'
#' @section Time extension and CBS coverage:
#' With `extend_time = TRUE` every `(area, item, partner, element, unit)`
#' group observed in any trade year is carried across the union of trade and
#' CBS years, and [fill_linear()] interpolates inside a group's observed span
#' and holds the first and last observed share constant outside it. That
#' fills two kinds of row: years outside the trade record, and trade years
#' in which the reporter reported nothing at all for that item and element
#' (the group's share there is 0/0). `method_time_coverage` then decides
#' which of those filled shares are kept:
#'
#' - `"cbs_cells"` (default) keeps an extended share only in a
#'   `(year, area_code, item_cbs_code, element)` cell where `cbs` reports a
#'   non-missing, non-zero flow for that element. A share partitions a CBS
#'   total among partners; where there is no total there is nothing to
#'   partition, so no share is invented there. Observed trade rows are
#'   always kept, whether or not CBS reports the cell.
#' - `"cbs_years"` keeps every extended share in every CBS year. The
#'   historical behaviour: the CBS *year axis* alone drives the extension,
#'   so shares are also emitted for cells CBS never reports.
#'
#' The two methods differ only in which rows survive: a share kept by both
#' is identical, because it comes from the same interpolation of the group's
#' own anchors, and every kept cell keeps all its partners, so its shares
#' still sum to one. Because filled rows inside the trade record are scoped
#' too, a `cbs` that omits some trade years drops the filled rows of those
#' years under `"cbs_cells"`; pass a CBS spanning the trade record.
#'
#' Measured on the `"faostat-trade-bilateral"` pin against a 1850-2023 CBS,
#' half of the `(year, area, item, element)` cells the uniform extension
#' emits are cells CBS never reports (3.42 of 6.85 million; whep#232).
#' Against single-year CBS builds, `"cbs_cells"` keeps 144,812 of the
#' 286,762 rows `"cbs_years"` emits for 1975 (50.5%) and 342,617 of 384,954
#' for 2023 (89.0%), extending from trade years 1986-1987 and 2020-2021;
#' and 231,530 of 249,833 for 2000 (92.7%) and 279,210 of 293,815 for 2010
#' (95.0%), with trade years 1999-2001 and 2009-2011.
#'
#' Neither method bounds the **year axis** under `extend_method = "legacy"`.
#' The pin covers 1986-2021, while [build_commodity_balances()] defaults to
#' 1850-2023, so 138 of the 174 extended years (79%) lie outside the trade
#' record entirely and carry the 1986 (or 2021) partner mix held constant. CBS
#' is itself extended back to 1850, so scoping to its cells does not shorten
#' that back-cast; pass a year-scoped `cbs` to limit it, or select
#' `extend_method = "classified"`.
#'
#' With `extend_method = "classified"`, the extension grid is completed with
#' `NA_real_` instead of blind zero-fill and classified with
#' [classify_panel_cells()]:
#'
#' - Non-observed partner cells in years where the reporter actively reported
#'   that `(polity_code, item_cbs_code, element, unit)` flow are marked
#'   `status = "structural_zero"` with `value = 0` and `country_share = 0`.
#' - Non-observed cells outside the territorial lifespan of either
#'   `polity_code` or `partner_polity_code` in `whep::polities` are marked
#'   `"not_applicable"` and excluded, without overwriting any observed row.
#' - Remaining non-reporting years stay `status = "missing"` with
#'   `value = NA_real_` (never coerced to `0`). Bounded gap-filling
#'   interpolates interior gaps up to 10 years wide and carries boundary shares
#'   at most 5 years beyond the reporter's active span (operational defaults
#'   allowing short CBS bridges such as 2021-2023 while refusing multi-decade
#'   constant-share back-casts), renormalising surviving shares if a partner
#'   was excluded as `"not_applicable"`. Gaps beyond those bounds remain
#'   explicit (`country_share = NA_real_`, `source_country_share = "Unfilled"`).
#'
#' @section Bilateral mirror reconciliation:
#' When `reconcile_mirror = TRUE`, aggregated native polity-level flows are
#' routed through [reconcile_trade_matrix()] before computing `country_share`.
#' Directed `(polity_code, partner_polity_code, year)` exports and mirror
#' imports are merged by inverse-variance precision weighting (propagating
#' `Flag` / `fao_flag` reliability from [default_flag_reliability()] when
#' present in `raw_trade`), recovering single-sided reports onto both sides.
#' `reconcile_closure` selects the world balance closure policy:
#' `"discrepancy"` (default) maps to soft Stone-Byron closure (`closure =
#' "soft"`) with an explicit `"reconcile_residual"` row whenever world
#' imbalance exceeds tolerance, and `"exact"` enforces zero world residual.
#' When `reconcile_mirror = FALSE` (default), reconciliation is skipped for
#' bitwise parity with historical builds.
#'
#' @section Quantities FAOSTAT does not back with a mass:
#' The Detailed Trade Matrix carries a `tonnes` column for every item, but
#' FAOSTAT does not stand behind all of it. For trade item 1293
#' (*Crude organic material n.e.c.*, mapped here to CBS item 5001
#' `"Other"`) the aggregate *Trade: Crops and livestock products* domain
#' publishes a **value** but no country-level **mass**: on the
#' `faostat-trade-totals` pin `20260325T120525Z-7b85f` that item has
#' 28,213 value rows against 6,000 quantity rows, only 1,830 of them
#' non-zero, and every quantity above 10 Mt belongs to a FAOSTAT *regional
#' aggregate* (area code >= 51000) flagged `E`. Spot-checked for Colombia,
#' Kenya, South Africa and Japan over 2002-2010, the country-level
#' quantity is `0` or absent in every year.
#'
#' The detailed matrix nonetheless reports masses for it that cannot be
#' masses (whep#1023). On the `faostat-trade-bilateral` pin
#' `20260407T095142Z-b3f81`, Colombia's 2004 export of item 1293 to the
#' United States is 2,579,549,000 tonnes against an export value of
#' USD 584.4 million, i.e. **USD 0.227 per tonne**; South Africa's
#' 2008-2013 flows with Uganda run at USD 0.011-0.015 per tonne. The
#' mirrored report of the same flow disagrees by factors of 356 to
#' 838,000 - Kenya says it exported 534,611,300 tonnes to the
#' Netherlands in 2009, the Netherlands says it imported 72,076 tonnes
#' (7,417x) - and it is always the large side that is not a mass. What the
#' large side actually counts (stems, pieces, bunches) is **not recorded
#' anywhere in the data and is therefore unverified**, and the implied
#' units per tonne are not constant across cells, so no conversion factor
#' can be derived: the figures can be dropped or carried, not corrected.
#'
#' `method_unbacked_quantity` selects the treatment. Screened tonnage on
#' the full pin, restricted to items that map to a CBS item: 15.31 Gt of
#' 83.16 Gt (**18.4%**), 99.78% of it item 1293. By year the screen takes
#' 12.7-70.0% of 2003-2013, 5.6-16.5% of 1986-1988, 10.1-13.0% of
#' 2000-2002, at most 3.3% of 1989-1999 and at most 0.04% of 2014-2021 -
#' item 1293 carries no bilateral quantity at all from 2014, which is why
#' the recent record looks clean.
#'
#' Those tonnes do not reach this function's output today whichever method
#' is chosen, for an unrelated reason: item 1293's CBS name `"Other"` has
#' no row in `whep::items_full`, so the item-code bridge leaves it without
#' an `item_cbs_code` and it is dropped a step later. That was silent
#' until now and is warned about separately; four CBS names and 14 of the
#' 700 trade item codes in `whep::cbs_trade_codes` are affected. The
#' screen is therefore explicit where the mapping gap was accidental, and
#' it keeps working if the gap is ever filled.
#'
#' @section Live animals are reported in two head units:
#' FAOSTAT denominates live-animal trade in `Head` for the large species
#' and in `1000 Head` for the small ones, and the unit filter here used to
#' cover only the first label. On the `faostat-trade-bilateral` pin
#' `20260407T095142Z-b3f81` that silently removed **89,073 rows carrying
#' 76,141,882 thousand head** over 1986-2021 - live chicken, turkey, duck,
#' goose, other-bird, rabbit and rodent trade - against the 11,708,244,416
#' head the `Head` rows carry. It also removed 5,011 `No` rows (whep#1092).
#'
#' `1000 Head` is a decimal prefix the source states, not a coefficient:
#' `.aggregate_fao_trade_to_cbs()` already rescales its sibling label
#' `1000 An` the same way (whep#865). The reported trade *value* of the
#' same flows corroborates it - USD 1,408 per `1000 Head` of chickens,
#' 2,392 for ducks, 2,483 for geese, 3,469 for turkeys and 4,945 for
#' rabbits, i.e. USD 1.41-4.95 a bird, against USD 654 per head of cattle,
#' 105 per pig and 74 per sheep on the `Head` rows. Read as single head,
#' a live broiler chick would cost USD 1,408. **No head-to-mass factor is
#' involved**: head counts stay head counts, on their own `unit` key.
#'
#' The `No` rows are a different case and are **not** converted. They are
#' FAOSTAT trade item 1181, which `whep::cbs_trade_codes` names
#' *Beehives* while the pin names it *Bees*, so what the number counts -
#' insects, packages or colonies - is not established by the source. They
#' are dropped, with the warning every unrecognised label now raises.
#'
#' @param raw_trade A data.table or tibble of raw FAOSTAT bilateral
#'   trade data. If `NULL` (default), the data is read from the
#'   `"faostat-trade-bilateral"` pin.
#' @param cbs A tibble of commodity balance sheets in wide format, as
#'   returned by [build_commodity_balances()] or [get_wide_cbs()].
#'   Required when `extend_time = TRUE`.
#' @param min_share Numeric. Partners with a country share below this
#'   threshold are dropped when extending time. Default `0.0001`.
#' @param extend_time Logical. If `TRUE`, extend the time series using
#'   CBS years and linear interpolation of country shares.
#'   Default `FALSE`.
#' @param method_time_coverage Which extended shares `extend_time` keeps.
#'   See the *Time extension and CBS coverage* section. One of:
#'   - `"cbs_cells"` (default): only in the year, area, item and element
#'     cells where `cbs` reports a non-zero flow.
#'   - `"cbs_years"`: in every CBS year, whether or not CBS reports the
#'     cell. The historical behaviour.
#'
#'   Ignored when `extend_time = FALSE`.
#' @param method_unbacked_quantity How to treat a reported `tonnes`
#'   quantity for a FAOSTAT trade item whose country-level mass FAOSTAT
#'   itself does not publish. See the *Quantities FAOSTAT does not back
#'   with a mass* section. One of:
#'   - `"drop"` (default): discard those rows, warning with the tonnage
#'     removed. They are not masses, and no conversion to mass is
#'     derivable.
#'   - `"keep"`: carry them verbatim, with the same warning. The
#'     historical behaviour, and unsafe for anything that treats the
#'     column as mass.
#'   - `"abort"`: fail, so a refreshed pin cannot reintroduce them
#'     unnoticed.
#' @param method_head_units How to treat the FAOSTAT rows denominated in
#'   `1000 Head`. See the *Live animals are reported in two head units*
#'   section. One of:
#'   - `"convert"` (default): rescale them by 1,000 onto `heads`, the
#'     denomination the rest of the live-animal record already uses.
#'   - `"drop"`: discard them, warning with the head count removed. The
#'     historical behaviour, which leaves live poultry, rabbit and rodent
#'     trade out of the record entirely.
#'   - `"abort"`: fail, so a refreshed pin cannot reintroduce an
#'     unhandled unit unnoticed.
#'
#'   Any other unit label is dropped under every method, with a
#'   `"whep_unhandled_trade_unit"` warning naming it, and aborts under
#'   `"abort"`. Monetary units are removed silently, on purpose.
#' @param extend_method How [build_detailed_trade()] extends bilateral shares
#'   when `extend_time = TRUE`. See the *Time extension and CBS coverage*
#'   section. One of:
#'   - `"legacy"` (default): historical `tidyr::complete(..., fill = list(
#'     value = 0))` and unbounded [fill_linear()], preserving exact parity
#'     with existing builds.
#'   - `"classified"`: classifies the panel with [classify_panel_cells()] so
#'     unobserved gaps outside active reporting windows stay `NA_real_`,
#'     structural zeros stay `0`, non-existent polity years are excluded, and
#'     gap-filling is bounded (5-year extrapolation, 10-year interior span)
#'     with out-of-bound gaps kept explicit.
#'
#'   Ignored when `extend_time = FALSE`.
#' @param reconcile_mirror Logical. If `TRUE`, reconcile bilateral mirror
#'   flows and world balances on native `(polity_code, partner_polity_code,
#'   year)` via [reconcile_trade_matrix()] before computing `country_share`.
#'   Default `FALSE`.
#' @param reconcile_closure World balance closure policy used when
#'   `reconcile_mirror = TRUE`. One of:
#'   - `"discrepancy"` (default): variance-weighted soft Stone-Byron closure
#'     (`closure = "soft"` in [reconcile_trade_matrix()]) with an explicit
#'     `"reconcile_residual"` row whenever world discrepancy exceeds tolerance.
#'   - `"exact"`: exact zero world residual (`sum(exports) == sum(imports)`).
#'
#'   Ignored when `reconcile_mirror = FALSE`.
#' @param example Logical. If `TRUE`, return a small example tibble
#'   without downloading remote data. Default `FALSE`.
#'
#' @returns A tibble with columns:
#'   - `year`: Integer year.
#'   - `area_code`: Numeric polity code of the reporter country, the
#'     `polity_area_code` its FAOSTAT area resolves to in that year.
#'   - `polity_area_code`, `reporting_polity_code`, `reporting_polity_name`,
#'     `reporting_polity_has_geometry`: the reporter's polity columns, see
#'     the *Polity columns* section.
#'   - `area_code_partner`: Numeric polity code of the partner country.
#'   - `partner_polity_code`, `partner_polity_name`,
#'     `partner_polity_has_geometry`, `partner_polity_area_code`: the same
#'     polity columns for the partner.
#'   - `element`: Either `"import"` or `"export"`.
#'   - `item_cbs`: CBS item name.
#'   - `item_cbs_code`: Numeric CBS item code.
#'   - `unit`: Measurement unit (`"tonnes"` or `"heads"`).
#'   - `value`: Trade quantity.
#'   - `country_share`: Share of total trade for this partner.
#'   - `method_unbacked_quantity`: the treatment chosen for quantities
#'     FAOSTAT does not back with a mass, recorded so a downstream
#'     consumer can tell which variant it is holding.
#'   - `method_head_units`: the treatment chosen for the `1000 Head`
#'     rows, recorded for the same reason.
#'   - `method_time_coverage`: the coverage rule of the time extension, or
#'     `NA` when `extend_time = FALSE`.
#'   - When `reconcile_mirror = TRUE`, additional mirror-reconciliation
#'     columns from [reconcile_trade_matrix()]: `mirror_status`,
#'     `mirror_conflict`, `reconcile_residual`, and `method_trade_reconcile`.
#'   - When `extend_time = TRUE` and `extend_method = "classified"`,
#'     additional panel classification columns from [classify_panel_cells()]:
#'     `status`, `gap_position`, and `distance`.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_detailed_trade(example = TRUE)
build_detailed_trade <- function(
  raw_trade = NULL,
  cbs = NULL,
  min_share = 1e-4,
  extend_time = FALSE,
  method_unbacked_quantity = c("drop", "keep", "abort"),
  method_head_units = c("convert", "drop", "abort"),
  method_time_coverage = c("cbs_cells", "cbs_years"),
  extend_method = c("legacy", "classified"),
  reconcile_mirror = FALSE,
  reconcile_closure = c("discrepancy", "exact"),
  example = FALSE
) {
  method <- rlang::arg_match(method_unbacked_quantity)
  head_method <- rlang::arg_match(method_head_units)
  coverage_method <- rlang::arg_match(method_time_coverage)
  ext_method <- rlang::arg_match(extend_method)
  if (!rlang::is_bool(reconcile_mirror)) {
    cli::cli_abort("{.arg reconcile_mirror} must be `TRUE` or `FALSE`.")
  }
  closure_method <- rlang::arg_match(reconcile_closure)

  if (example) {
    return(.example_build_detailed_trade())
  }
  cli::cli_h1("Building detailed trade matrix")

  dtm <- .read_and_clean_dtm(
    raw_trade,
    head_method,
    keep_flag = reconcile_mirror
  )
  from_faostat <- "area_code" %in% names(dtm)
  dtm <- .screen_unbacked_quantities(dtm, method)
  dtm <- .map_dtm_to_cbs_items(dtm)
  dtm <- .aggregate_dtm_to_polities(dtm)
  if (reconcile_mirror) {
    dtm <- .reconcile_dtm_mirror(dtm, closure = closure_method)
  }
  dtm <- .compute_country_shares(dtm)

  if (extend_time) {
    dtm <- .extend_dtm_time(
      dtm,
      cbs,
      min_share,
      coverage_method,
      extend_method = ext_method
    )
  } else {
    coverage_method <- NA_character_
  }

  dtm <- .add_trade_polity_columns(dtm, include_area_codes = from_faostat)

  dtm |>
    tibble::as_tibble() |>
    dplyr::mutate(
      # FAOSTAT's `Year` arrives as a double; the contract above is integer.
      year = as.integer(year),
      method_unbacked_quantity = method,
      method_head_units = head_method,
      method_time_coverage = coverage_method
    )
}

# -- Helpers -------------------------------------------------------------------

.read_and_clean_dtm <- function(
  raw_trade = NULL,
  method_head_units = "convert",
  keep_flag = FALSE
) {
  cli::cli_progress_step("Reading bilateral trade data")
  raw <- raw_trade %||% whep_read_file("faostat-trade-bilateral")
  cols <- .extract_dtm_columns(raw, keep_flag = keep_flag)
  rm(raw)
  not_self <- .dtm_not_self_mask(cols)

  scales <- .trade_unit_rescale(method_head_units)
  n_scales <- nrow(scales)
  all_units <- c(scales$unit, .trade_value_units())
  unit_vec <- cols[["unit"]]
  u_idx <- data.table::chmatch(unit_vec, all_units)

  if (anyNA(u_idx)) {
    unhandled <- if (is.null(not_self)) {
      is.na(u_idx)
    } else {
      not_self & is.na(u_idx)
    }
    .report_unhandled_units_pos(
      unit_vec,
      cols[["value"]],
      which(unhandled),
      method_head_units
    )
  }

  keep_rows <- which(
    if (is.null(not_self)) u_idx <= n_scales else not_self & u_idx <= n_scales
  )
  kept_u_idx <- u_idx[keep_rows]
  rm(unit_vec, u_idx, not_self)

  col_order <- names(cols)
  cols[["unit"]] <- NULL
  dt <- data.table::setDT(cols)[keep_rows]
  rm(cols, keep_rows)
  data.table::set(dt, j = "unit", value = scales$unit_out[kept_u_idx])
  data.table::setcolorder(dt, col_order)

  .apply_trade_unit_rescale(dt, scales$rescale, kept_u_idx)
  rm(kept_u_idx)
  if ("element" %in% names(dt)) {
    data.table::set(
      dt,
      j = "element",
      value = .standardise_trade_element(dt[["element"]])
    )
  }
  for (int_col in intersect(c("year", "area_code", "area_code_p"), names(dt))) {
    data.table::set(
      dt,
      j = int_col,
      value = .as_integer_if_whole(dt[[int_col]])
    )
  }
  if (keep_flag && "fao_flag" %in% names(dt)) {
    data.table::set(
      dt,
      j = "obs_sd",
      value = .trade_flag_to_sd(dt[["fao_flag"]])
    )
    data.table::set(dt, j = "fao_flag", value = NULL)
  }
  dt
}

# Extract only the needed columns from a tibble/data.frame/data.table BEFORE
# calling setDT(), so unused Arrow ALTREP string columns (e.g. Reporter/Partner
# names, Item names when item codes are present, Flag, M49/CPC codes) are never
# materialized into R's string pool.
.extract_dtm_columns <- function(raw, keep_flag = FALSE) {
  raw_list <- unclass(raw)
  nm <- tolower(names(raw_list))
  fao_cols <- c(
    "reporter country code",
    "partner country code",
    "item code",
    "element",
    "year",
    "unit",
    "value"
  )
  internal_cols <- c(
    "area_code",
    "area_code_p",
    "item_code_trade",
    "element",
    "year",
    "unit",
    "value"
  )
  matched <- match(fao_cols, nm)
  present <- !is.na(matched)
  nm[matched[present]] <- internal_cols[present]

  has_polity <- all(c("polity_code", "partner_polity_code") %in% nm)
  has_code <- "item_code_trade" %in% nm
  flag_src <- if (keep_flag) {
    if ("fao_flag" %in% nm) {
      "fao_flag"
    } else if ("flag" %in% nm) {
      "flag"
    } else {
      NULL
    }
  } else {
    NULL
  }
  wanted <- c(
    if (has_polity) {
      c("polity_code", "partner_polity_code")
    } else {
      c("area_code", "area_code_p")
    },
    "item_code_trade",
    if (!has_code) "item",
    "element",
    "year",
    "unit",
    "value",
    flag_src
  )
  keep_pos <- match(wanted, nm)
  keep_pos <- keep_pos[!is.na(keep_pos)]
  cols <- raw_list[keep_pos]
  out_names <- nm[keep_pos]
  out_names[out_names == "flag"] <- "fao_flag"
  names(cols) <- out_names
  cols
}

.trade_flag_to_sd <- function(flags, default_sd = 0.20) {
  rel <- default_flag_reliability()
  hit <- data.table::chmatch(as.character(flags), as.character(rel$flag))
  sd_vals <- as.numeric(rel$obs_sd_log[hit])
  sd_vals[!is.finite(sd_vals) | sd_vals <= 0] <- default_sd
  sd_vals
}

.dtm_not_self_mask <- function(cols) {
  nm <- names(cols)
  mask <- if (all(c("polity_code", "partner_polity_code") %in% nm)) {
    cols[["polity_code"]] != cols[["partner_polity_code"]]
  } else if (all(c("area_code", "area_code_p") %in% nm)) {
    cols[["area_code"]] != cols[["area_code_p"]]
  } else {
    return(NULL)
  }
  mask[is.na(mask)] <- FALSE
  mask
}

# Standardise element labels via a tiny dictionary lookup so tolower() never
# scans tens of millions of strings eagerly.
.standardise_trade_element <- function(element) {
  if (length(element) == 0L) {
    return(character(0))
  }
  known_in <- c("Import Quantity", "Import", "Export Quantity", "Export")
  known_out <- c("import", "import", "export", "export")
  idx <- data.table::chmatch(element, known_in)
  out <- known_out[idx]
  if (anyNA(idx)) {
    miss <- which(is.na(idx))
    raw_miss <- element[miss]
    uniq <- unique(raw_miss)
    out[miss] <- tolower(uniq)[data.table::chmatch(raw_miss, uniq)]
  }
  out
}

.as_integer_if_whole <- function(x) {
  if (!is.double(x) || length(x) == 0L) {
    return(x)
  }
  xi <- suppressWarnings(as.integer(x))
  no_overflow <- if (!anyNA(x)) {
    !anyNA(xi)
  } else {
    sum(is.na(xi)) == sum(is.na(x))
  }
  if (no_overflow && !any(xi != x, na.rm = TRUE)) {
    xi
  } else {
    x
  }
}

# The unit labels the FAOSTAT trade record uses for a *quantity*, and the
# factor each carries onto the denominations this package works in. `tonnes`
# is already one of them; `Head` is a label variant of `heads`; `1000 Head`
# is the same quantity at a decimal prefix.
#
# That thousand is a prefix the source states, not a coefficient anyone chose,
# and the package already applies exactly this rescale to the sibling label
# `1000 An` in `.aggregate_fao_trade_to_cbs()` (whep#865). It is corroborated
# by the implied unit value on the `faostat-trade-bilateral` pin
# `20260407T095142Z-b3f81`: dividing the reported quantity into the reported
# trade value of the same flow gives USD 1,408 per `1000 Head` of chickens,
# 2,392 for ducks, 2,483 for geese, 3,469 for turkeys, 4,177 for other birds
# and 4,945 for rabbits -- USD 1.41 to 4.95 a bird once the thousand is taken
# out, against USD 654 per head of cattle, 105 per pig and 74 per sheep on
# the rows FAOSTAT labels `Head`. Read as single head instead, a live broiler
# chick would have to cost USD 1,408.
#
# No head-to-mass factor is implied or applied anywhere here: head counts stay
# head counts, and the two denominations stay separate keys (whep#1092).
.trade_unit_rescale <- function(method = "convert") {
  scales <- tibble::tribble(
    ~unit,       ~unit_out, ~rescale,
    "tonnes",    "tonnes",  1,
    "Head",      "heads",   1,
    "heads",     "heads",   1,
    "1000 Head", "heads",   1000
  )
  if (method == "convert") scales else scales[scales$rescale == 1, ]
}

# Unit labels that denominate a monetary *value* rather than a quantity. They
# are removed on purpose, so they must not be reported as unrecognised.
.trade_value_units <- function() {
  c("1000 US$", "1000 USD", "US$", "USD")
}

# Put every quantity row onto one of the package's own unit labels, and refuse
# to lose a label without saying so. Takes a data.table or a tibble and
# returns the class it was given.
#
# Before whep#1092 this step was a bare `unit %in% c("tonnes", "heads")`
# filter and every label outside it left without a word. On the
# `faostat-trade-bilateral` pin `20260407T095142Z-b3f81` that was 89,073
# `1000 Head` rows carrying 76,141,882 thousand head of live poultry, rabbit
# and rodent trade -- against the 11,708,244,416 head the `Head` rows carry --
# plus 5,011 `No` rows (bees or beehives; FAOSTAT's own labels disagree, so
# there is nothing to convert them onto and they still go, now loudly).
.normalise_trade_units <- function(x, method = "convert") {
  scales <- .trade_unit_rescale(method)
  n_scales <- nrow(scales)
  all_units <- c(scales$unit, .trade_value_units())
  unit_vec <- x[["unit"]]
  idx <- data.table::chmatch(unit_vec, all_units)
  .report_unhandled_units_pos(unit_vec, x[["value"]], which(is.na(idx)), method)

  keep_pos <- which(!is.na(idx) & idx <= n_scales)
  x <- x[keep_pos, , drop = FALSE]
  kept_idx <- idx[keep_pos]
  x <- .apply_trade_unit_rescale(x, scales$rescale, kept_idx)
  new_unit <- scales$unit_out[kept_idx]
  if (data.table::is.data.table(x)) {
    data.table::set(x, j = "unit", value = new_unit)
  } else {
    x[["unit"]] <- new_unit
  }
  x
}

.report_unhandled_units_pos <- function(unit_vec, value_vec, hit_pos, method) {
  if (length(hit_pos) == 0L) {
    return(invisible(NULL))
  }
  units <- sort(unique(unit_vec[hit_pos]))
  total <- sum(value_vec[hit_pos], na.rm = TRUE)

  report <- c(
    "Dropping {length(hit_pos)} trade row{?s} whose unit this package cannot \\
     denominate.",
    "i" = "Unit{cli::qty(length(units))}{?s}: {.val {units}}, \\
           {signif(total, 4)} in total.",
    "i" = "Add the label to {.fn .trade_unit_rescale} once the quantity it \\
           counts is known. Nothing may be converted onto {.val tonnes} or \\
           {.val heads} without one (whep#1092)."
  )

  if (method == "abort") {
    cli::cli_abort(report, class = "whep_unhandled_trade_unit")
  }
  cli::cli_warn(report, class = "whep_unhandled_trade_unit")
}

.apply_trade_unit_rescale <- function(x, rescale_lut, kept_idx) {
  hit_pos <- which(rescale_lut[kept_idx] != 1)
  if (length(hit_pos) > 0L) {
    val <- x[["value"]]
    thousands <- sum(val[hit_pos], na.rm = TRUE)
    cli::cli_inform(c(
      "i" = "Rescaled {length(hit_pos)} {.val {'1000 Head'}} trade row{?s} onto \\
             {.val heads}: {signif(thousands, 5)} thousand head."
    ))
    if (!is.double(val)) {
      val <- as.numeric(val)
    }
    val[hit_pos] <- val[hit_pos] * rescale_lut[kept_idx[hit_pos]]
    if (data.table::is.data.table(x)) {
      data.table::set(x, j = "value", value = val)
    } else {
      x[["value"]] <- val
    }
  } else if (is.integer(x[["value"]])) {
    val <- as.numeric(x[["value"]])
    if (data.table::is.data.table(x)) {
      data.table::set(x, j = "value", value = val)
    } else {
      x[["value"]] <- val
    }
  }
  x
}

# FAOSTAT trade items whose Detailed Trade Matrix `tonnes` figure FAOSTAT's own
# aggregate domain does not back with a country-level mass, so the column is
# not a mass however it is labelled. See the "Quantities FAOSTAT does not back
# with a mass" section of build_detailed_trade() for the evidence and whep#1023
# for the investigation.
#
# The membership test is a measurement, not an opinion, and it is cheap to
# redo when the pins are refreshed: for each (item, area, year, direction),
# compare the Detailed Trade Matrix quantity against the same key in the
# aggregate `faostat-trade-totals` pin. An item belongs here when the
# aggregate reports the trade but reports its quantity as `0`, or omits the
# quantity element while reporting a value. Run over the whole
# `faostat-trade-bilateral` pin `20260407T095142Z-b3f81` that test flags
# 15.31 Gt, of which 99.78% is item 1293; the next largest is item 828
# (Tobacco) at 4.0 Mt, 0.03%. The list is short because the measurement is,
# not because it was cut short.
#
# Item 631 ("Waters, ice etc") is deliberately NOT here. It too is missing
# from the aggregate domain, but its 1.59 Gt reads as a genuine mass: the
# 97.7-101.3 Mt/year China-to-Macao flow of 2017-2018 at USD 0.47/tonne is
# what bulk raw water costs. Whether water belongs in a biomass account is a
# separate question from whether the number is a mass.
.unbacked_mass_trade_items <- function() {
  1293L
}

# CBS items that `.unbacked_mass_trade_items()` feeds. Derived from the
# shipped crosswalks rather than hardcoded, so a change to either table moves
# this with it. Currently CBS item 5001 ("Other"), which is why whep#1023
# surfaced there.
#
# The CBS side resolves against `whep::items_cbs`, the CBS item registry that
# `get_bilateral_trade()` also uses, and NOT against `whep::items_full`:
# `items_full` has no "Other" row at all, which is why
# `.map_dtm_to_cbs_items()` already loses every item 1293 row on the
# `items_bridge` merge -- silently, and for a reason unrelated to whether the
# tonnage is a mass. That gap is a separate defect; this screen must not
# depend on it.
.unbacked_mass_cbs_items <- function() {
  cbs_names <- whep::cbs_trade_codes |>
    dplyr::filter(item_code_trade %in% .unbacked_mass_trade_items()) |>
    dplyr::pull(item_cbs)

  whep::items_cbs |>
    dplyr::filter(item_cbs_name %in% cbs_names) |>
    dplyr::pull(item_cbs_code) |>
    unique() |>
    sort()
}

# Screen the mass rows of items whose mass FAOSTAT does not publish. The
# quantity cannot be repaired -- the mirrored reports of the same flow differ
# by factors of 356 to 838,000 and the implied units per tonne are not
# constant, so there is no factor to apply -- hence the methods are drop,
# carry, or refuse, and never a conversion.
.screen_unbacked_quantities <- function(dt, method = "drop") {
  codes <- .unbacked_mass_trade_items()
  hit <- if ("item_code_trade" %in% names(dt)) {
    if (length(codes) == 1L) {
      dt[["item_code_trade"]] == codes
    } else {
      dt[["item_code_trade"]] %in% codes
    }
  } else {
    !is.na(data.table::chmatch(dt[["item"]], .unbacked_mass_trade_names(codes)))
  }
  hit <- !is.na(hit) & hit & dt[["unit"]] == "tonnes"
  hit[is.na(hit)] <- FALSE
  hit_pos <- which(hit)

  if (length(hit_pos) == 0L) {
    return(dt)
  }

  .report_unbacked_quantities(dt, hit_pos, codes, method)

  if (method == "keep") {
    return(dt)
  }
  dt[which(!hit)]
}

# The name-keyed fallback for a caller that injects raw trade without the item
# code column, matching the same fallback in `.map_dtm_to_cbs_items()`.
.unbacked_mass_trade_names <- function(codes) {
  whep::cbs_trade_codes |>
    dplyr::filter(item_code_trade %in% codes) |>
    dplyr::pull(item_trade) |>
    unique()
}

.report_unbacked_quantities <- function(dt, hit_pos, codes, method) {
  screened <- sum(dt[["value"]][hit_pos], na.rm = TRUE)
  mass <- sum(dt[["value"]][dt[["unit"]] == "tonnes"], na.rm = TRUE)
  share <- if (mass > 0) 100 * screened / mass else 0
  years <- range(dt[["year"]][hit_pos], na.rm = TRUE)

  report <- c(
    "{length(hit_pos)} bilateral trade row{?s} report{?s/} a {.field tonnes} \\
     quantity that FAOSTAT does not publish as a country-level mass.",
    "i" = "Trade item {cli::qty(length(codes))}code{?s}: {.val {codes}}.",
    "i" = "{signif(screened, 4)} of {signif(mass, 4)} tonnes, \\
           {round(share, 1)} percent of the reported mass, over \\
           {years[1]}-{years[2]}.",
    "i" = "The true unit is unverified and not constant across cells, so no \\
           conversion to mass is derivable (whep#1023).",
    "i" = "{.arg method_unbacked_quantity} is {.val {method}}."
  )

  if (method == "abort") {
    cli::cli_abort(report, class = "whep_unbacked_mass_quantity")
  }
  cli::cli_warn(report, class = "whep_unbacked_mass_quantity")
}

.map_dtm_to_cbs_items <- function(dt) {
  cli::cli_progress_step("Mapping trade items to CBS items")
  cbs_trade <- data.table::as.data.table(whep::cbs_trade_codes)
  bridge <- unique(cbs_trade[, .(item_code_trade, item_cbs)])

  items_full <- data.table::as.data.table(whep::items_full)
  items_bridge <- unique(items_full[, .(item_cbs, item_cbs_code)])

  geo_cols <- if (all(c("polity_code", "partner_polity_code") %in% names(dt))) {
    c("polity_code", "partner_polity_code")
  } else {
    c("area_code", "area_code_p")
  }

  # Fast path when trade item codes are present and both bridges are 1-to-1:
  # pre-join the tiny lookup tables, map via match() with zero full-table
  # merges/sorts, and fuse filtering + C GForce sum without character item_cbs
  # in the grouping key.
  if (
    "item_code_trade" %in%
      names(dt) &&
      !anyDuplicated(bridge[["item_code_trade"]]) &&
      !anyDuplicated(items_bridge[["item_cbs"]]) &&
      !anyDuplicated(items_bridge[["item_cbs_code"]])
  ) {
    return(.map_dtm_items_by_code(dt, bridge, items_bridge, geo_cols))
  }

  # Prefer the stable trade item *code* join. The code bridge is also more
  # complete than the name bridge, so this maps more items. Fall back to
  # joining by item *name* only when no code column is present -- that path is
  # brittle to label drift, so warn when it is used (relates to #170).
  if ("item_code_trade" %in% names(dt)) {
    dt <- merge(dt, bridge, by = "item_code_trade", all.x = TRUE)
  } else if ("item" %in% names(dt)) {
    cli::cli_warn(
      "No trade item code column; joining trade items to CBS items by name,
       which is brittle to label drift."
    )
    name_bridge <- unique(cbs_trade[, .(item_trade, item_cbs)])
    dt <- merge(
      dt,
      name_bridge,
      by.x = "item",
      by.y = "item_trade",
      all.x = TRUE
    )
  }

  .warn_unmapped_items(dt)
  dt <- dt[!is.na(item_cbs)]
  dt <- merge(dt, items_bridge, by = "item_cbs", all.x = TRUE)
  .warn_items_without_cbs_code(dt)
  dt <- dt[!is.na(item_cbs_code)]

  # Aggregate across trade items that map to the same CBS item
  by_cols <- c(
    "year",
    "unit",
    geo_cols,
    "item_cbs",
    "item_cbs_code",
    "element"
  )
  if ("obs_sd" %in% names(dt)) {
    return(.dtm_sum_with_sd(dt, by_cols))
  }
  dt[, .(value = sum(value, na.rm = TRUE)), by = by_cols]
}

.dtm_sum_with_sd <- function(dt, by_cols, keep_pos = NULL) {
  work <- if (is.null(keep_pos)) {
    data.table::setDT(as.list(dt))
  } else {
    dt[keep_pos]
  }
  if (nrow(work) == 0L) {
    out <- work[, c(by_cols, "value", "obs_sd"), with = FALSE]
    data.table::set(out, j = "value", value = numeric(0))
    data.table::set(out, j = "obs_sd", value = numeric(0))
    return(out)
  }
  val <- as.numeric(work[["value"]])
  abs_val <- abs(val)
  sd_val <- as.numeric(work[["obs_sd"]])
  wsd_val <- abs_val * sd_val
  data.table::set(work, j = "value", value = val)
  data.table::set(work, j = "..whep_abs", value = abs_val)
  data.table::set(work, j = "..whep_wsd", value = wsd_val)
  sum_cols <- c("value", "..whep_abs", "..whep_wsd")
  out <- work[,
    lapply(.SD, sum, na.rm = TRUE),
    by = by_cols,
    .SDcols = sum_cols
  ]
  abs_sum <- out[["..whep_abs"]]
  wsd_sum <- out[["..whep_wsd"]]
  obs_sd <- ifelse(abs_sum > 0, wsd_sum / abs_sum, 0.20)
  data.table::set(out, j = "obs_sd", value = obs_sd)
  data.table::set(out, j = c("..whep_abs", "..whep_wsd"), value = NULL)
  out
}

.map_dtm_items_by_code <- function(dt, bridge, items_bridge, geo_cols) {
  code_idx <- data.table::chmatch(
    bridge[["item_cbs"]],
    items_bridge[["item_cbs"]]
  )
  bridge_cbs_code <- items_bridge[["item_cbs_code"]][code_idx]
  idx <- match(dt[["item_code_trade"]], bridge[["item_code_trade"]])

  if (anyNA(idx)) {
    codes <- unique(dt[["item_code_trade"]][is.na(idx)])
    cli::cli_warn(
      "Trade item codes not found in CBS mapping, dropping: {codes}"
    )
  }

  cbs_code <- bridge_cbs_code[idx]
  miss_pos <- which(!is.na(idx) & is.na(cbs_code))
  if (length(miss_pos) > 0L) {
    names_missing <- sort(unique(bridge[["item_cbs"]][idx[miss_pos]]))
    mass <- sum(
      dt[["value"]][miss_pos][dt[["unit"]][miss_pos] == "tonnes"],
      na.rm = TRUE
    )
    cli::cli_warn(
      c(
        "{length(names_missing)} CBS item name{?s} ha{?s/ve} no
         {.field item_cbs_code} in {.code whep::items_full}: dropping
         {length(miss_pos)} trade row{?s}, {signif(mass, 4)} tonnes.",
        "i" = "Name{?s}: {.val {names_missing}}."
      ),
      class = "whep_item_cbs_code_missing"
    )
  }

  work <- data.table::setDT(as.list(dt))
  data.table::set(
    work,
    j = "item_cbs_code",
    value = .as_integer_if_whole(cbs_code)
  )
  by_fast <- c("year", "unit", geo_cols, "item_cbs_code", "element")
  has_sd <- "obs_sd" %in% names(work)
  out <- if (has_sd) {
    .dtm_sum_with_sd(
      work,
      by_fast,
      keep_pos = which(!is.na(work[["item_cbs_code"]]))
    )
  } else {
    work[
      !is.na(item_cbs_code),
      .(value = sum(value, na.rm = TRUE)),
      by = by_fast
    ]
  }

  if (
    is.double(items_bridge[["item_cbs_code"]]) &&
      !is.double(out[["item_cbs_code"]])
  ) {
    data.table::set(
      out,
      j = "item_cbs_code",
      value = as.numeric(out[["item_cbs_code"]])
    )
  }
  name_idx <- match(out[["item_cbs_code"]], items_bridge[["item_cbs_code"]])
  data.table::set(
    out,
    j = "item_cbs",
    value = items_bridge[["item_cbs"]][name_idx]
  )
  data.table::setcolorder(
    out,
    c(
      "year",
      "unit",
      geo_cols,
      "item_cbs",
      "item_cbs_code",
      "element",
      "value",
      if (has_sd) "obs_sd"
    )
  )
  out
}

.aggregate_dtm_to_polities <- function(dt) {
  cli::cli_progress_step("Aggregating to polity level")
  if (!all(c("polity_code", "partner_polity_code") %in% names(dt))) {
    dt <- .resolve_dtm_polity_codes(dt)
  }

  # Re-aggregate natively on (polity_code, partner_polity_code, year), omitting
  # character item_cbs from the grouping key when item_cbs_code determines it
  # uniquely so data.table stays on C GForce sum().
  items_full <- data.table::as.data.table(whep::items_full)
  items_bridge <- unique(items_full[, .(item_cbs_code, item_cbs)])
  use_code_only <- !anyDuplicated(items_bridge[["item_cbs_code"]]) &&
    all(unique(dt[["item_cbs_code"]]) %in% items_bridge[["item_cbs_code"]])

  rep_pol <- dt[["polity_code"]]
  par_pol <- dt[["partner_polity_code"]]
  has_na_pol <- anyNA(rep_pol) || anyNA(par_pol)
  keep_pos <- if (has_na_pol) {
    which(!is.na(rep_pol) & !is.na(par_pol))
  } else {
    NULL
  }
  has_sd <- "obs_sd" %in% names(dt)

  if (use_code_only) {
    cbs_int <- .as_integer_if_whole(dt[["item_cbs_code"]])
    orig_double <- is.double(dt[["item_cbs_code"]])
    data.table::set(dt, j = "item_cbs_code", value = cbs_int)
    by_fast <- c(
      "year",
      "polity_code",
      "partner_polity_code",
      "element",
      "item_cbs_code",
      "unit"
    )
    dt <- if (has_sd) {
      .dtm_sum_with_sd(dt, by_fast, keep_pos = keep_pos)
    } else if (has_na_pol) {
      dt[keep_pos, .(value = sum(value, na.rm = TRUE)), by = by_fast]
    } else {
      dt[, .(value = sum(value, na.rm = TRUE)), by = by_fast]
    }
    if (orig_double && !is.double(dt[["item_cbs_code"]])) {
      data.table::set(
        dt,
        j = "item_cbs_code",
        value = as.numeric(dt[["item_cbs_code"]])
      )
    }
    name_idx <- match(dt[["item_cbs_code"]], items_bridge[["item_cbs_code"]])
    data.table::set(
      dt,
      j = "item_cbs",
      value = items_bridge[["item_cbs"]][name_idx]
    )
    data.table::setcolorder(
      dt,
      c(
        "year",
        "polity_code",
        "partner_polity_code",
        "element",
        "item_cbs",
        "item_cbs_code",
        "unit",
        "value",
        if (has_sd) "obs_sd"
      )
    )
  } else {
    by_cols <- c(
      "year",
      "polity_code",
      "partner_polity_code",
      "element",
      "item_cbs",
      "item_cbs_code",
      "unit"
    )
    dt <- if (has_sd) {
      .dtm_sum_with_sd(dt, by_cols, keep_pos = keep_pos)
    } else if (has_na_pol) {
      dt[keep_pos, .(value = sum(value, na.rm = TRUE)), by = by_cols]
    } else {
      dt[, .(value = sum(value, na.rm = TRUE)), by = by_cols]
    }
  }

  # Remove self-trade at polity level, keeping self-loops only for aggregate
  # polities whose distinct source areas collapse onto one bucket (whep#152).
  # Genuine self-trade was already dropped in `.read_and_clean_dtm()`.
  same_polity <- dt[["polity_code"]] == dt[["partner_polity_code"]]
  not_self <- !same_polity
  if (any(same_polity)) {
    same_idx <- which(same_polity)
    not_self[same_idx] <- !is.na(data.table::chmatch(
      dt[["polity_code"]][same_idx],
      .aggregate_polity_strings()
    ))
  }
  val <- dt[["value"]]
  dt[which(not_self & !is.na(val) & val != 0)]
}

# Boundary-1 resolution: map FAOSTAT reporter/partner codes to native
# (polity_code, partner_polity_code) on deduplicated (area_code, year) pairs
# (~7k rows instead of ~11M) and drop raw FAOSTAT codes immediately.
.resolve_dtm_polity_codes <- function(dt) {
  if (nrow(dt) == 0L) {
    out <- data.table::setDT(as.list(dt))
    data.table::set(out, j = "polity_code", value = character(0L))
    data.table::set(out, j = "partner_polity_code", value = character(0L))
    drop_cols <- intersect(c("area_code", "area_code_p"), names(out))
    if (length(drop_cols) > 0L) {
      out[, (drop_cols) := NULL]
    }
    return(out)
  }

  rep_code <- dt[["area_code"]]
  par_code <- dt[["area_code_p"]]
  yr <- dt[["year"]]
  rep_key <- .pack_area_year(rep_code, yr)
  par_key <- .pack_area_year(par_code, yr)

  if (!is.null(rep_key) && !is.null(par_key)) {
    rep_keep <- !duplicated(rep_key)
    par_keep <- !duplicated(par_key)
    pair_keys <- c(rep_key[rep_keep], par_key[par_keep])
    pair_keep <- !duplicated(pair_keys)
    pairs <- data.table::data.table(
      area_code = c(rep_code[rep_keep], par_code[par_keep])[pair_keep],
      year = c(yr[rep_keep], yr[par_keep])[pair_keep]
    )

    resolved <- .add_polity_columns_dt(
      pairs,
      code_col = "area_code",
      year_col = "year",
      include_unmapped = FALSE
    )
    res_keys <- .pack_area_year(resolved[["area_code"]], resolved[["year"]])
    pol <- as.character(resolved[["polity_code"]])
    rep_pol <- pol[match(rep_key, res_keys)]
    par_pol <- pol[match(par_key, res_keys)]
  } else {
    valid_rep <- !is.na(rep_code) & !is.na(yr)
    valid_par <- !is.na(par_code) & !is.na(yr)
    pairs <- unique(data.table::data.table(
      area_code = c(rep_code[valid_rep], par_code[valid_par]),
      year = c(yr[valid_rep], yr[valid_par])
    ))
    rep_pol <- rep(NA_character_, length(rep_code))
    par_pol <- rep(NA_character_, length(par_code))
    if (nrow(pairs) > 0L) {
      resolved <- .add_polity_columns_dt(
        pairs,
        code_col = "area_code",
        year_col = "year",
        include_unmapped = FALSE
      )
      pol <- as.character(resolved[["polity_code"]])
      res_str <- paste(resolved[["area_code"]], resolved[["year"]], sep = "\r")
      if (any(valid_rep)) {
        rep_pol[valid_rep] <- pol[data.table::chmatch(
          paste(rep_code[valid_rep], yr[valid_rep], sep = "\r"),
          res_str
        )]
      }
      if (any(valid_par)) {
        par_pol[valid_par] <- pol[data.table::chmatch(
          paste(par_code[valid_par], yr[valid_par], sep = "\r"),
          res_str
        )]
      }
    }
  }

  .warn_unmapped_code_vec(rep_pol, rep_code, "reporter")
  .warn_unmapped_code_vec(par_pol, par_code, "partner")

  out <- data.table::setDT(as.list(dt))
  data.table::set(out, j = "polity_code", value = rep_pol)
  data.table::set(out, j = "partner_polity_code", value = par_pol)
  out[, c("area_code", "area_code_p") := NULL]
  out
}

.warn_unmapped_code_vec <- function(mapped, original, role) {
  if (!anyNA(mapped)) {
    return(invisible(NULL))
  }
  codes <- unique(original[is.na(mapped)])
  cli::cli_warn(
    "{stringr::str_to_sentence(role)} area codes not mapped to
     a polity, dropping: {codes}"
  )
}

# Retained for external caller `.proxy_polity_key()` in R/cbs_history.R.
.aggregate_polity_codes <- function() {
  crosswalk <- data.table::as.data.table(whep::polity_area_crosswalk)
  unique(crosswalk[polity_type == "aggregate", polity_area_code])
}

.aggregate_polity_strings <- function() {
  crosswalk <- data.table::as.data.table(whep::polity_area_crosswalk)
  unique(as.character(crosswalk[polity_type == "aggregate", polity_code]))
}

.reconcile_dtm_mirror <- function(
  dt,
  closure = c("discrepancy", "exact"),
  cif_fob_ratio = 1.0,
  options = list()
) {
  closure <- rlang::arg_match(closure)
  rt_closure <- if (closure == "discrepancy") "soft" else "exact"
  cli::cli_progress_step("Reconciling bilateral trade mirrors")

  orig_double <- is.double(dt[["item_cbs_code"]])
  if (nrow(dt) == 0L) {
    return(.empty_reconciled_dtm(orig_double))
  }

  item_map <- .dtm_item_name_map(dt)
  rt_opts <- options
  if ("obs_sd" %in% names(dt) && is.null(rt_opts$sd_col)) {
    rt_opts$sd_col <- "obs_sd"
  }

  rec <- reconcile_trade_matrix(
    data = tibble::as_tibble(dt),
    cif_fob_ratio = cif_fob_ratio,
    closure = rt_closure,
    include_uncertainty = FALSE,
    options = rt_opts
  )
  out <- data.table::as.data.table(rec)

  if (orig_double && !is.double(out[["item_cbs_code"]])) {
    data.table::set(
      out,
      j = "item_cbs_code",
      value = as.numeric(out[["item_cbs_code"]])
    )
  }
  idx <- match(out[["item_cbs_code"]], item_map[["item_cbs_code"]])
  data.table::set(out, j = "item_cbs", value = item_map[["item_cbs"]][idx])

  col_order <- c(
    "year",
    "polity_code",
    "partner_polity_code",
    "element",
    "item_cbs",
    "item_cbs_code",
    "unit",
    "value",
    "mirror_status",
    "mirror_conflict",
    "reconcile_residual",
    "method_trade_reconcile"
  )
  data.table::setcolorder(out, intersect(col_order, names(out)))
  out
}

.empty_reconciled_dtm <- function(item_code_double = TRUE) {
  data.table::data.table(
    year = integer(0),
    polity_code = character(0),
    partner_polity_code = character(0),
    element = character(0),
    item_cbs = character(0),
    item_cbs_code = if (item_code_double) numeric(0) else integer(0),
    unit = character(0),
    value = numeric(0),
    mirror_status = character(0),
    mirror_conflict = logical(0),
    reconcile_residual = numeric(0),
    method_trade_reconcile = character(0)
  )
}

.dtm_item_name_map <- function(dt) {
  if ("item_cbs" %in% names(dt)) {
    codes <- dt[["item_cbs_code"]]
    keep <- !duplicated(codes)
    return(list(
      item_cbs_code = codes[keep],
      item_cbs = as.character(dt[["item_cbs"]][keep])
    ))
  }
  items_full <- whep::items_full
  codes <- items_full[["item_cbs_code"]]
  keep <- !duplicated(codes)
  list(
    item_cbs_code = codes[keep],
    item_cbs = as.character(items_full[["item_cbs"]][keep])
  )
}

.compute_country_shares <- function(dt) {
  cli::cli_progress_step("Computing country shares")
  group_cols <- c("year", "polity_code", "element", "item_cbs_code", "unit")
  total_col <- "..whep_group_total"
  dt[, (total_col) := sum(value, na.rm = TRUE), by = group_cols]
  total_vec <- dt[[total_col]]
  share_vec <- dt[["value"]] / total_vec
  if ("element" %in% names(dt)) {
    is_res <- dt[["element"]] == "reconcile_residual"
    if (any(is_res, na.rm = TRUE)) {
      share_vec[which(is_res)] <- NA_real_
    }
  }
  zero_tot <- !is.na(total_vec) & total_vec == 0
  if (any(zero_tot)) {
    share_vec[which(zero_tot)] <- NA_real_
  }
  data.table::set(dt, j = "country_share", value = share_vec)
  dt[, (total_col) := NULL]
  dt
}

.trade_polity_lookup <- function() {
  pr <- whep::polity_regions
  cw <- data.table::as.data.table(whep::polity_area_crosswalk)[
    !is.na(
      polity_code
    )
  ]
  data.table::setorderv(
    cw,
    c("polity_code", "polity_area_code"),
    na.last = TRUE
  )
  cw <- unique(cw, by = "polity_code")
  codes <- as.character(pr[["polity_code"]])
  cw_idx <- data.table::chmatch(codes, as.character(cw[["polity_code"]]))
  list(
    polity_code = codes,
    polity_name = as.character(pr[["polity_name"]]),
    has_geometry = as.logical(cw[["has_geometry"]][cw_idx]),
    polity_area_code = as.integer(cw[["polity_area_code"]][cw_idx])
  )
}

.trade_polity_export_cols <- function() {
  c(
    "year",
    "area_code",
    "polity_area_code",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry",
    "area_code_partner",
    "partner_polity_code",
    "partner_polity_name",
    "partner_polity_has_geometry",
    "partner_polity_area_code"
  )
}

.add_trade_polity_columns <- function(dt, include_area_codes = FALSE) {
  if (!all(c("polity_code", "partner_polity_code") %in% names(dt))) {
    return(
      dt |>
        .add_reporting_polity_columns() |>
        .add_partner_polity_columns() |>
        dplyr::select(
          dplyr::any_of(.trade_polity_export_cols()),
          dplyr::everything()
        )
    )
  }

  out <- data.table::setDT(as.list(dt))
  lut <- .trade_polity_lookup()
  rep_pol <- as.character(out[["polity_code"]])
  par_pol <- as.character(out[["partner_polity_code"]])
  rep_idx <- data.table::chmatch(rep_pol, lut$polity_code)
  par_idx <- data.table::chmatch(par_pol, lut$polity_code)

  data.table::set(out, j = "reporting_polity_code", value = rep_pol)
  data.table::set(
    out,
    j = "reporting_polity_name",
    value = lut$polity_name[rep_idx]
  )
  data.table::set(
    out,
    j = "reporting_polity_has_geometry",
    value = lut$has_geometry[rep_idx]
  )
  data.table::set(out, j = "partner_polity_code", value = par_pol)
  data.table::set(
    out,
    j = "partner_polity_name",
    value = lut$polity_name[par_idx]
  )
  data.table::set(
    out,
    j = "partner_polity_has_geometry",
    value = lut$has_geometry[par_idx]
  )

  if (include_area_codes) {
    rep_pac <- lut$polity_area_code[rep_idx]
    par_pac <- lut$polity_area_code[par_idx]
    data.table::set(out, j = "area_code", value = rep_pac)
    data.table::set(out, j = "polity_area_code", value = rep_pac)
    data.table::set(out, j = "area_code_partner", value = par_pac)
    data.table::set(out, j = "partner_polity_area_code", value = par_pac)
    out[, polity_code := NULL]
    leading <- .trade_polity_export_cols()
  } else {
    leading <- c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "partner_polity_code",
      "partner_polity_name",
      "partner_polity_has_geometry"
    )
  }

  data.table::setcolorder(
    out,
    c(intersect(leading, names(out)), setdiff(names(out), leading))
  )
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  tibble::as_tibble(out)
}

.extend_dtm_time <- function(
  dt,
  cbs,
  min_share,
  coverage = "cbs_cells",
  extend_method = c("legacy", "classified"),
  max_extrap = 5L,
  max_interior_gap = 10L
) {
  extend_method <- rlang::arg_match(extend_method)
  cli::cli_progress_step("Extending time series")

  has_rec <- "method_trade_reconcile" %in% names(dt)
  res_rows <- NULL
  rec_meta <- NULL
  if (has_rec) {
    method_val <- if (nrow(dt) > 0L) {
      as.character(dt[["method_trade_reconcile"]][1L])
    } else {
      NA_character_
    }
    is_res <- !is.na(dt[["element"]]) & dt[["element"]] == "reconcile_residual"
    if (any(is_res)) {
      res_rows <- data.table::copy(dt[which(is_res)])
      dt <- dt[which(!is_res)]
    }
    rec_meta <- .extract_dtm_reconcile_meta(dt, method_val)
  }

  out <- if (extend_method == "legacy") {
    .extend_dtm_time_legacy(dt, cbs, min_share, coverage)
  } else {
    .extend_dtm_time_classified(
      dt,
      cbs,
      min_share,
      coverage,
      max_extrap = max_extrap,
      max_interior_gap = max_interior_gap
    )
  }

  if (has_rec) {
    out <- .restore_dtm_reconcile_meta(out, rec_meta, res_rows)
  }
  out
}

.extend_dtm_time_legacy <- function(
  dt,
  cbs,
  min_share,
  coverage = "cbs_cells"
) {
  cbs_flows <- .cbs_flow_cells(cbs)
  cbs_years <- sort(unique(cbs_flows$year))

  # Drop small partners to reduce dataset size
  dt[country_share < min_share, value := NA_real_]
  by_cols <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "partner_polity_code",
    "element",
    "unit"
  )
  dt <- dt[, .(value = sum(value, na.rm = TRUE)), by = by_cols]

  # Complete all year combinations within each group
  nesting_cols <- c(
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "partner_polity_code",
    "element",
    "unit"
  )
  dt <- tidyr::complete(
    tibble::as_tibble(dt),
    year,
    tidyr::nesting(!!!rlang::syms(nesting_cols)),
    fill = list(value = 0)
  )
  data.table::setDT(dt)

  # Recompute shares after completing
  total_col <- "..whep_group_total"
  dt[,
    (total_col) := sum(value, na.rm = TRUE),
    by = c("year", "polity_code", "element", "item_cbs_code", "unit")
  ]
  data.table::set(
    dt,
    j = "country_share",
    value = dt[["value"]] / dt[[total_col]]
  )
  dt[, (total_col) := NULL]

  # Extend year range to cover CBS years, then re-complete
  all_years <- sort(unique(c(dt$year, cbs_years)))
  dt <- tidyr::complete(
    tibble::as_tibble(dt),
    year = all_years,
    tidyr::nesting(!!!rlang::syms(nesting_cols))
  )
  data.table::setDT(dt)

  # Gap-fill country shares
  dt <- fill_linear(
    dt,
    country_share,
    time_col = year,
    .by = nesting_cols
  )
  data.table::setDT(dt)

  dt <- dt[!is.na(country_share) & country_share != 0]
  if (coverage == "cbs_cells") {
    dt <- .scope_to_cbs_cells(dt, .covered_cbs_cells(cbs_flows))
  }
  dt
}

# Classified panel time extension: replaces blind zero-fill and unbounded
# extrapolation with classify_panel_cells() 5-state classification and bounded
# fill bounds (operational defaults max_extrap = 5L, max_interior_gap = 10L).
.extend_dtm_time_classified <- function(
  dt,
  cbs,
  min_share,
  coverage = "cbs_cells",
  max_extrap = 5L,
  max_interior_gap = 10L
) {
  cbs_flows <- .cbs_flow_cells(cbs)
  cbs_years <- sort(unique(cbs_flows[["year"]]))

  by_cols <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "partner_polity_code",
    "element",
    "unit"
  )
  nesting_cols <- c(
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "partner_polity_code",
    "element",
    "unit"
  )
  reporter_cols <- c("polity_code", "item_cbs_code", "element", "unit")

  orig_double <- is.double(dt[["item_cbs_code"]])
  keep_obs <- !is.na(dt[["value"]]) &
    dt[["value"]] > 0 &
    !is.na(dt[["country_share"]]) &
    dt[["country_share"]] >= min_share
  obs <- dt[which(keep_obs)]
  if (nrow(obs) == 0L) {
    return(.empty_classified_dtm(orig_double))
  }

  data.table::set(obs, j = "year", value = as.integer(obs[["year"]]))
  obs <- obs[, .(value = sum(value, na.rm = TRUE)), by = by_cols]
  obs <- obs[!is.na(obs[["value"]]) & obs[["value"]] > 0]
  if (nrow(obs) == 0L) {
    return(.empty_classified_dtm(orig_double))
  }

  all_years <- sort(unique(c(as.integer(obs[["year"]]), as.integer(cbs_years))))
  groups <- unique(obs[, nesting_cols, with = FALSE])
  n_grp <- nrow(groups)
  n_yr <- length(all_years)
  grid <- groups[rep(seq_len(n_grp), each = n_yr)]
  data.table::set(grid, j = "year", value = rep(all_years, times = n_grp))
  data.table::setcolorder(grid, c("year", nesting_cols))

  panel <- merge(
    grid,
    obs,
    by = c("year", nesting_cols),
    all.x = TRUE,
    sort = FALSE
  )

  active_keys <- unique(obs[, c("year", reporter_cols), with = FALSE])
  is_unobs <- is.na(panel[["value"]])
  na_keys <- .dtm_not_applicable_keys(panel, is_unobs, nesting_cols)

  act_str <- do.call(
    paste,
    c(active_keys[, c("year", reporter_cols), with = FALSE], list(sep = "\r"))
  )
  pan_rep_str <- do.call(
    paste,
    c(panel[, c("year", reporter_cols), with = FALSE], list(sep = "\r"))
  )
  is_sz <- is_unobs & !is.na(data.table::chmatch(pan_rep_str, act_str))
  sz_keys <- if (any(is_sz)) {
    tibble::as_tibble(panel[
      which(is_sz),
      c("year", nesting_cols),
      with = FALSE
    ])
  } else {
    NULL
  }

  classified <- classify_panel_cells(
    data = tibble::as_tibble(panel),
    value_col = "value",
    time_col = "year",
    .by = nesting_cols,
    options = list(
      not_applicable = na_keys,
      structural_zeros = sz_keys
    )
  )

  rep_geom <- .dtm_reporter_gap_geometry(obs, all_years, reporter_cols)

  out <- data.table::as.data.table(classified)
  out <- out[out[["status"]] != "not_applicable"]
  if (nrow(out) == 0L) {
    return(.empty_classified_dtm(orig_double))
  }

  geom_key <- do.call(
    paste,
    c(rep_geom[, c("year", reporter_cols), with = FALSE], list(sep = "\r"))
  )
  out_key <- do.call(
    paste,
    c(out[, c("year", reporter_cols), with = FALSE], list(sep = "\r"))
  )
  g_idx <- data.table::chmatch(out_key, geom_key)
  data.table::set(
    out,
    j = "gap_position",
    value = rep_geom[["gap_position"]][g_idx]
  )
  data.table::set(out, j = "distance", value = rep_geom[["distance"]][g_idx])

  is_active <- out[["status"]] %in%
    c("observed", "structural_zero", "published_zero")
  tot_col <- "..whep_group_total"
  out[, (tot_col) := sum(value, na.rm = TRUE), by = c("year", reporter_cols)]
  tot_vec <- out[[tot_col]]
  share_vec <- ifelse(
    is_active & !is.na(tot_vec) & tot_vec > 0,
    out[["value"]] / tot_vec,
    NA_real_
  )
  data.table::set(out, j = "country_share", value = share_vec)
  out[, (tot_col) := NULL]

  out <- fill_linear(
    out,
    country_share,
    time_col = year,
    .by = nesting_cols
  )
  data.table::setDT(out)

  out_key2 <- do.call(
    paste,
    c(out[, c("year", reporter_cols), with = FALSE], list(sep = "\r"))
  )
  g_idx2 <- data.table::chmatch(out_key2, geom_key)
  rep_gap_len <- rep_geom[["gap_length"]][g_idx2]

  st <- out[["status"]]
  gp <- out[["gap_position"]]
  dist <- out[["distance"]]
  is_missing <- st == "missing"

  within_interior <- gp == "interior" &
    !is.na(rep_gap_len) &
    rep_gap_len <= max_interior_gap
  within_extrap <- gp %in%
    c("backward", "forward") &
    !is.na(dist) &
    dist <= max_extrap
  eligible_fill <- is_missing & (within_interior | within_extrap)
  blocked_missing <- is_missing & !eligible_fill

  sh <- out[["country_share"]]
  src <- out[["source_country_share"]]
  if (any(blocked_missing)) {
    b_idx <- which(blocked_missing)
    sh[b_idx] <- NA_real_
    src[b_idx] <- "Unfilled"
  }
  if (any(st == "structural_zero")) {
    src[which(st == "structural_zero")] <- "Structural zero"
  }
  still_na <- is_missing & is.na(sh)
  if (any(still_na)) {
    src[which(still_na)] <- "Unfilled"
  }
  data.table::set(out, j = "country_share", value = sh)
  data.table::set(out, j = "source_country_share", value = src)

  out <- .dtm_renormalise_shares(out, reporter_cols)

  keep_final <- out[["status"]] != "missing" |
    is.na(out[["country_share"]]) |
    out[["country_share"]] != 0
  out <- out[which(keep_final)]

  drop_cls <- intersect(c("weak_obs", "segment_id", "gap_length"), names(out))
  if (length(drop_cls) > 0L) {
    data.table::set(out, j = drop_cls, value = NULL)
  }

  if (coverage == "cbs_cells") {
    out <- .scope_to_cbs_cells(out, .covered_cbs_cells(cbs_flows))
  }
  out
}

.polity_lifespan_lookup <- function() {
  pol <- unclass(whep::polities)
  codes <- as.character(pol[["polity_code"]])
  start_yr <- as.integer(pol[["start_year"]])
  end_yr <- as.integer(pol[["end_year"]])
  succ <- as.character(pol[["successor"]])
  has_succ <- !is.na(succ) & nzchar(succ)
  # Exclusive end_year when succeeded, inclusive when open (see R/polities.R).
  end_incl <- ifelse(has_succ, end_yr - 1L, end_yr)
  list(
    polity_code = codes,
    start_year = start_yr,
    end_year = end_incl
  )
}

.dtm_not_applicable_keys <- function(panel, is_unobs, nesting_cols) {
  if (!any(is_unobs)) {
    return(NULL)
  }
  lut <- .polity_lifespan_lookup()
  u_idx <- which(is_unobs)
  yr <- as.integer(panel[["year"]][u_idx])
  rep_idx <- data.table::chmatch(
    as.character(panel[["polity_code"]][u_idx]),
    lut$polity_code
  )
  par_idx <- data.table::chmatch(
    as.character(panel[["partner_polity_code"]][u_idx]),
    lut$polity_code
  )

  rep_out <- !is.na(rep_idx) &
    (yr < lut$start_year[rep_idx] | yr > lut$end_year[rep_idx])
  par_out <- !is.na(par_idx) &
    (yr < lut$start_year[par_idx] | yr > lut$end_year[par_idx])
  hit <- u_idx[rep_out | par_out]
  if (length(hit) == 0L) {
    return(NULL)
  }
  tibble::as_tibble(panel[hit, c("year", nesting_cols), with = FALSE])
}

.dtm_reporter_gap_geometry <- function(obs, all_years, reporter_cols) {
  rep_active <- obs[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", reporter_cols)
  ]
  rep_groups <- unique(rep_active[, reporter_cols, with = FALSE])
  n_grp <- nrow(rep_groups)
  n_yr <- length(all_years)
  rep_grid <- rep_groups[rep(seq_len(n_grp), each = n_yr)]
  data.table::set(rep_grid, j = "year", value = rep(all_years, times = n_grp))
  rep_panel <- merge(
    rep_grid,
    rep_active,
    by = c("year", reporter_cols),
    all.x = TRUE,
    sort = FALSE
  )
  cls <- classify_panel_cells(
    data = tibble::as_tibble(rep_panel),
    value_col = "value",
    time_col = "year",
    .by = reporter_cols
  )
  data.table::as.data.table(cls[, c(
    "year",
    reporter_cols,
    "gap_position",
    "distance",
    "gap_length"
  )])
}

.dtm_renormalise_shares <- function(dt, reporter_cols) {
  is_filled <- dt[["status"]] == "missing" &
    !is.na(dt[["country_share"]]) &
    dt[["country_share"]] > 0
  if (!any(is_filled)) {
    return(dt)
  }
  idx <- which(is_filled)
  key <- do.call(
    paste,
    c(dt[idx, c("year", reporter_cols), with = FALSE], list(sep = "\r"))
  )
  sh <- dt[["country_share"]][idx]
  grp_sums <- rowsum(sh, key, reorder = FALSE)
  tot <- grp_sums[match(key, rownames(grp_sums)), 1L]
  need_norm <- is.finite(tot) & tot > 0 & abs(tot - 1) > 1e-12
  if (any(need_norm)) {
    all_sh <- dt[["country_share"]]
    all_sh[idx[need_norm]] <- sh[need_norm] / tot[need_norm]
    data.table::set(dt, j = "country_share", value = all_sh)
  }
  dt
}

.empty_classified_dtm <- function(item_code_double = TRUE) {
  data.table::data.table(
    year = integer(0),
    polity_code = character(0),
    item_cbs = character(0),
    item_cbs_code = if (item_code_double) numeric(0) else integer(0),
    partner_polity_code = character(0),
    element = character(0),
    unit = character(0),
    value = numeric(0),
    country_share = numeric(0),
    source_country_share = character(0),
    status = character(0),
    gap_position = character(0),
    distance = integer(0)
  )
}

.extract_dtm_reconcile_meta <- function(dt, method_val) {
  keys <- if (nrow(dt) > 0L) {
    paste(
      as.integer(dt[["year"]]),
      dt[["polity_code"]],
      dt[["partner_polity_code"]],
      dt[["element"]],
      as.integer(dt[["item_cbs_code"]]),
      dt[["unit"]],
      sep = "\r"
    )
  } else {
    character(0)
  }
  list(
    keys = keys,
    mirror_status = as.character(dt[["mirror_status"]]),
    mirror_conflict = as.logical(dt[["mirror_conflict"]]),
    reconcile_residual = as.numeric(dt[["reconcile_residual"]]),
    method_trade_reconcile = method_val
  )
}

.restore_dtm_reconcile_meta <- function(out, rec_meta, res_rows) {
  out_keys <- if (nrow(out) > 0L) {
    paste(
      as.integer(out[["year"]]),
      out[["polity_code"]],
      out[["partner_polity_code"]],
      out[["element"]],
      as.integer(out[["item_cbs_code"]]),
      out[["unit"]],
      sep = "\r"
    )
  } else {
    character(0)
  }
  hit <- data.table::chmatch(out_keys, rec_meta$keys)
  data.table::set(
    out,
    j = "mirror_status",
    value = rec_meta$mirror_status[hit]
  )
  data.table::set(
    out,
    j = "mirror_conflict",
    value = rec_meta$mirror_conflict[hit]
  )
  data.table::set(
    out,
    j = "reconcile_residual",
    value = rec_meta$reconcile_residual[hit]
  )
  data.table::set(
    out,
    j = "method_trade_reconcile",
    value = rep(rec_meta$method_trade_reconcile, nrow(out))
  )

  if (!is.null(res_rows) && nrow(res_rows) > 0L) {
    if ("source_country_share" %in% names(out)) {
      data.table::set(
        res_rows,
        j = "source_country_share",
        value = rep("Reconcile residual", nrow(res_rows))
      )
    }
    if ("status" %in% names(out)) {
      data.table::set(
        res_rows,
        j = "status",
        value = rep(NA_character_, nrow(res_rows))
      )
      data.table::set(
        res_rows,
        j = "gap_position",
        value = rep(NA_character_, nrow(res_rows))
      )
      data.table::set(
        res_rows,
        j = "distance",
        value = rep(NA_integer_, nrow(res_rows))
      )
    }
    if (
      is.integer(out[["item_cbs_code"]]) &&
        !is.integer(res_rows[["item_cbs_code"]])
    ) {
      data.table::set(
        res_rows,
        j = "item_cbs_code",
        value = as.integer(res_rows[["item_cbs_code"]])
      )
    }
    out <- data.table::rbindlist(
      list(out, res_rows),
      use.names = TRUE,
      fill = TRUE
    )
  }
  out
}

# Keep an extended share only where CBS reports the flow it partitions
# (whep#232). Observed rows (`source_country_share == "Original"`) and
# active-year structural zeros (`"Structural zero"`) are data and stay; only
# rows created by extension are scoped. The key carries the year, so this is
# not a year-free territorial join.
.scope_to_cbs_cells <- function(dt, cbs_cells) {
  covered <- data.table::copy(cbs_cells)[, covered := TRUE]
  dt[, `:=`(
    polity_code = as.character(polity_code),
    item_cbs_code = as.integer(item_cbs_code)
  )]
  dt <- covered[dt, on = c("year", "polity_code", "item_cbs_code", "element")]
  dt <- dt[
    source_country_share %in% c("Original", "Structural zero") | !is.na(covered)
  ]
  dt[, covered := NULL]
  dt
}

# The (year, polity_code, item_cbs_code, element) cells in which CBS reports a
# non-missing, non-zero import or export flow: the cells an extended share is
# kept in under `method_time_coverage = "cbs_cells"` (whep#232). A zero is not
# coverage: a share of a zero total partitions nothing, and a CBS that
# zero-fills absent flows would otherwise cover every cell.
.covered_cbs_cells <- function(flows) {
  flows <- flows[!is.na(value) & value != 0 & !is.na(polity_code)]
  unique(flows[, c("year", "polity_code", "item_cbs_code", "element")])
}

# Boundary-1 CBS territorial normaliser: resolve legacy numeric CBS inputs once
# onto native `polity_code` so downstream coverage scoping stays pure.
.resolve_cbs_polity_code <- function(cbs) {
  if (.has_populated_polity_key(cbs, "polity_code")) {
    return(cbs)
  }
  if (.has_populated_polity_key(cbs, "reporting_polity_code")) {
    data.table::set(
      cbs,
      j = "polity_code",
      value = as.character(cbs[["reporting_polity_code"]])
    )
    return(cbs)
  }
  code_col <- if ("polity_area_code" %in% names(cbs)) {
    "polity_area_code"
  } else {
    "area_code"
  }
  key_dt <- data.table::data.table(
    ..whep_code = cbs[[code_col]],
    year = cbs[["year"]]
  )
  resolved <- .add_polity_columns_dt(
    key_dt,
    code_col = "..whep_code",
    year_col = "year",
    include_unmapped = FALSE
  )
  data.table::set(
    cbs,
    j = "polity_code",
    value = as.character(resolved[["polity_code"]])
  )
  cbs
}

# One row per reported CBS import/export flow, keyed by year, polity, item and
# element. Wide format (import/export as columns) keeps the non-missing
# values; long format (an element column) keeps every import/export row.
.cbs_flow_cells <- function(cbs) {
  cbs <- data.table::setDT(as.list(cbs))
  data.table::setnames(cbs, tolower)
  flows <- intersect(c("import", "export"), names(cbs))
  if (length(flows) == 0L && !"element" %in% names(cbs)) {
    cli::cli_abort(
      "CBS must have either {.field import}/{.field export} columns (wide
       format) or an {.field element} column (long format)."
    )
  }

  cbs <- .resolve_cbs_polity_code(cbs)
  keys <- c("year", "polity_code", "item_cbs_code")

  if (length(flows) > 0L) {
    cells <- data.table::melt(
      cbs[, c(keys, flows), with = FALSE],
      id.vars = keys,
      measure.vars = flows,
      variable.name = "element",
      value.name = "value",
      variable.factor = FALSE,
      na.rm = TRUE
    )
  } else {
    if (!"value" %in% names(cbs)) {
      cbs[, value := NA_real_]
    }
    cells <- cbs[
      element %in% c("import", "export"),
      c(keys, "element", "value"),
      with = FALSE
    ]
  }
  cells[, `:=`(
    year = as.integer(year),
    polity_code = as.character(polity_code),
    item_cbs_code = as.integer(item_cbs_code)
  )]
  cells
}

.warn_unmapped_items <- function(dt) {
  if ("item_code_trade" %in% names(dt)) {
    codes <- unique(dt[is.na(item_cbs), item_code_trade])
    if (length(codes) > 0) {
      cli::cli_warn(
        "Trade item codes not found in CBS mapping, dropping: {codes}"
      )
    }
  } else if ("item" %in% names(dt)) {
    items <- unique(dt[is.na(item_cbs), item])
    if (length(items) > 0) {
      cli::cli_warn(
        "Trade items not found in CBS mapping, dropping: {items}"
      )
    }
  }
}

# A trade item can carry a CBS item *name* that `whep::items_full` has no row
# for, in which case the `items_bridge` merge leaves `item_cbs_code` NA and
# the row is dropped. That drop used to be silent, which is how the whole of
# CBS item "Other" left this producer without a message (found while tracing
# whep#1023). Measured on the shipped tables: 4 of the 149 CBS names in
# `cbs_trade_codes` are absent from `items_full` -- "Other", "Infant food",
# "Other fodder" and "Oil palm fruit" -- covering 14 of its 710 trade item
# codes. Three of the four do have a code in `whep::items_cbs`, so this is an
# `items_full` coverage gap rather than a genuinely unknown item.
.warn_items_without_cbs_code <- function(dt) {
  unmapped <- dt[is.na(item_cbs_code)]
  if (nrow(unmapped) == 0) {
    return(invisible(dt))
  }
  names_missing <- sort(unique(unmapped$item_cbs))
  mass <- sum(unmapped$value[unmapped$unit == "tonnes"], na.rm = TRUE)

  cli::cli_warn(
    c(
      "{length(names_missing)} CBS item name{?s} ha{?s/ve} no
       {.field item_cbs_code} in {.code whep::items_full}: dropping
       {nrow(unmapped)} trade row{?s}, {signif(mass, 4)} tonnes.",
      "i" = "Name{?s}: {.val {names_missing}}."
    ),
    class = "whep_item_cbs_code_missing"
  )
}

.warn_unmapped_codes <- function(dt, mapped_col, original_col, role) {
  codes <- unique(dt[is.na(get(mapped_col)), get(original_col)])
  if (length(codes) > 0) {
    cli::cli_warn(
      "{stringr::str_to_sentence(role)} area codes not mapped to
       a polity, dropping: {codes}"
    )
  }
}
