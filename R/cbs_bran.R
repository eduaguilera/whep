# Cereal milling bran diagnostic and opt-in carving (whep#1547).
#
# In FAOSTAT's food-balance standardisation convention (FAO 2001, Food Balance
# Sheets: A Handbook, ch. II & IV.1, https://www.fao.org/4/x9892e/x9892e04.htm),
# non-rice cereals are booked in grain equivalent so milling by-products (bran)
# remain inside each cereal's `food` destiny rather than appearing as animal
# feed. FAOSTAT's old commodity balances (`faostat-cbs-old-crops`) report item
# 2600 (`Brans`) separately (153.10 Mt produced and 121.69 Mt fed globally in
# 2010), which WHEP intentionally excludes from `.extract_cb()`
# (`.cb_codes_not_carried()`) because mapping 2600 onto `Brans` (2111) directly
# would double-count non-rice bran already inside cereal `food`.
#
# Rice is the exception: WHEP stores `Rice and products` (2807) on a milled
# basis (`.rice_milled_extraction_rate()` = 0.67 of paddy), so rice bran sits
# in no WHEP item.
#
# Per-cereal world-average milling bran extraction rates are taken directly
# from FAO (2000), Technical Conversion Factors for Agricultural Commodities
# (Provisional issue), Statistics Division, Rome, ESSB Commodity Trees No. 1-8
# (pp. 722-729; https://www.fao.org/fileadmin/templates/ess/documents/
# methodology/tcf.pdf), curated in `inst/extdata/coefs/cereal_bran_rates.csv`.
# `Cereals, Other` (2520) has no composite world average in FAO TCF (Trees No.
# 9-13 list component grains Buckwheat 20%, Fonio 15%, Triticale 23%, Mixed
# grain <20%, and omit Cereals n.e.s.), so its default `bran_fraction` is `NA`
# rather than an invented composite.

.cbs_bran_code <- 2111L
.faostat_bran_code <- 2600L

.cbs_bran_methods <- function() {
  c("none", "milling_rates")
}

#' Diagnose cereal milling bran hidden in CBS food
#'
#' @description
#' Compares WHEP cereal `food` and `processing` tonnage, existing `Brans`
#' (`2111`) production and feed, implied milling bran from non-rice cereals and
#' paddy-derived rice bran, and optional FAOSTAT item `2600` (`Brans`) balances
#' per polity and year (`whep#1547`).
#'
#' Non-rice cereals follow the FAO food-balance convention (FAO 2001, *Food
#' Balance Sheets: A Handbook*, ch. IV.1,
#' <https://www.fao.org/4/x9892e/x9892e04.htm>) and keep bran inside cereal
#' `food` in grain equivalent. `Rice and products` (`2807`) is stored on a
#' milled-rice basis (`.rice_milled_extraction_rate()`, `0.67` of paddy), so
#' implied paddy equivalent is `rice_milled_food / 0.67` and implied rice bran
#' is `rice_paddy_food_eq * bran_fraction`.
#'
#' Default per-cereal bran extraction rates come from
#' `whep_coef_table("cereal_bran_rates")`, transcribed from FAO (2000),
#' *Technical Conversion Factors for Agricultural Commodities* (Provisional
#' issue), ESSB Commodity Trees No. 1 to 8 (pp. 722 to 729;
#' <https://www.fao.org/fileadmin/templates/ess/documents/methodology/tcf.pdf>):
#' Wheat `0.18` (Tree No. 1, p. 722), Rice `0.08` of paddy (Tree No. 2,
#' p. 723), Barley `0.19` (Tree No. 3, p. 724), Maize `0.11` (Tree No. 4,
#' p. 725), Rye `0.17` (Tree No. 5, p. 726), Oats `0.20` (Tree No. 6, p. 727),
#' Millet `0.10` (Tree No. 7, p. 728), and Sorghum `0.08` (Tree No. 8, p. 729).
#' `Cereals, Other` (`2520`) has no composite world average in FAO TCF (Trees
#' No. 9 to 13, pp. 730 to 734) and is left `NA` by default so no composite
#' rate is assumed; its tonnage is reported in `unrated_cereal_food`.
#'
#' Non-mutating diagnostic; alters no published balance-sheet value.
#'
#' @param cbs Data frame, tibble, or `data.table` in WHEP long CBS format with
#'   columns `year`, `item_cbs_code`, `element`, `value`, and a territorial key
#'   (`polity_code`, `reporting_polity_code`, or legacy `area_code` resolved
#'   year-aware at Boundary 1).
#' @param faostat_brans Optional data frame carrying FAOSTAT item `2600`
#'   (`Brans`) rows in either WHEP normalized long format (`year`,
#'   `polity_code`/`area_code`, `element`, `value`, optional `item_cbs_code`)
#'   or raw `faostat-cbs-old-crops` layout (`Year`, `Area Code`, `Item Code`,
#'   `Element`, `Value`, optional `Unit`). Defaults to `NULL`.
#' @param bran_rates Optional data frame overriding
#'   `whep_coef_table("cereal_bran_rates")`. Must carry `item_cbs_code` and
#'   `bran_fraction` (values in `[0, 1]` or `NA`); optional `cbs_mass_basis`
#'   (`"grain"` or `"milled_rice"`, defaulting `2807` to `"milled_rice"` and
#'   all other codes to `"grain"`).
#'
#' @return A tibble ordered by `(year, polity_code)` with columns:
#'   - `year`: integer calendar year.
#'   - `polity_code`: year-aware reporting polity code.
#'   - `cereal_food`: total non-rice grain-basis cereal `food`.
#'   - `rated_cereal_food`: non-rice cereal `food` with a non-missing
#'     `bran_fraction`.
#'   - `unrated_cereal_food`: non-rice cereal `food` with `NA` `bran_fraction`
#'     (by default `Cereals, Other`, `2520`).
#'   - `cereal_processing`: total `processing` across all cereals.
#'   - `rice_milled_food`: `Rice and products` (`2807`) `food` (milled basis).
#'   - `rice_paddy_food_eq`: paddy equivalent of milled rice `food`
#'     (`rice_milled_food / 0.67`).
#'   - `existing_brans_prod`: existing WHEP `Brans` (`2111`) `production`.
#'   - `existing_brans_feed`: existing WHEP `Brans` (`2111`) `feed`.
#'   - `implied_non_rice_bran`: implied milling bran from non-rice cereal
#'     `food`.
#'   - `implied_rice_bran`: implied paddy-derived rice bran.
#'   - `implied_total_bran`: `implied_non_rice_bran + implied_rice_bran`.
#'   - `total_bran_with_existing`: `existing_brans_prod + implied_total_bran`.
#'   - `faostat_bran_prod`: FAOSTAT `2600` `production` (`NA` when absent).
#'   - `faostat_bran_feed`: FAOSTAT `2600` `feed` (`NA` when absent).
#'   - `faostat_bran_food`: FAOSTAT `2600` `food` (`NA` when absent).
#'   - `faostat_bran_gap`: `implied_total_bran - faostat_bran_prod`.
#'   - `implied_vs_faostat_ratio`: `implied_total_bran / faostat_bran_prod`.
#'
#'   Carries two attributes: `global_summary` (per-year global totals with
#'   `n_polities` and `n_faostat_polities`) and `by_cereal` (per-year and
#'   per-cereal breakdown).
#'
#' @export
#'
#' @examples
#' cbs_ex <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~element,     ~value,
#'   2010L, "ESP-1800-2025", 2511L,          "food",       1000,
#'   2010L, "ESP-1800-2025", 2511L,          "processing",   50,
#'   2010L, "ESP-1800-2025", 2807L,          "food",        670,
#'   2010L, "ESP-1800-2025", 2111L,          "production",   10,
#'   2010L, "ESP-1800-2025", 2111L,          "feed",         10
#' )
#' diag <- diagnose_cereal_bran(cbs_ex)
#' diag[, c("polity_code", "implied_non_rice_bran", "implied_rice_bran")]
diagnose_cereal_bran <- function(
  cbs,
  faostat_brans = NULL,
  bran_rates = NULL
) {
  .validate_bran_cbs(cbs, arg = "cbs")
  rates <- .prepare_bran_rates(bran_rates)
  has_fao <- !is.null(faostat_brans)

  pol_df <- .ensure_polity_key(cbs)
  rel_codes <- unique(c(rates$item_cbs_code, .cbs_bran_code))
  keep <- !is.na(pol_df[["year"]]) &
    as.integer(pol_df[["item_cbs_code"]]) %in% rel_codes
  if (!any(keep)) {
    if (has_fao) {
      .prepare_faostat_brans(faostat_brans, integer(0L))
    }
    return(.bran_diag_empty())
  }

  sub_cols <- intersect(
    c("year", "polity_code", "item_cbs_code", "element", "value", "unit"),
    names(pol_df)
  )
  cbs_dt <- data.table::setDT(as.list(pol_df)[sub_cols])[keep]
  data.table::set(cbs_dt, j = "year", value = as.integer(cbs_dt[["year"]]))
  data.table::set(
    cbs_dt,
    j = "item_cbs_code",
    value = as.integer(cbs_dt[["item_cbs_code"]])
  )
  data.table::set(cbs_dt, j = "value", value = as.double(cbs_dt[["value"]]))
  if (rlang::has_name(cbs_dt, "unit")) {
    .abort_if_units_mixed(cbs_dt, "cbs")
  }

  yrs <- sort(unique(cbs_dt[["year"]]))
  fao_tbl <- .prepare_faostat_brans(faostat_brans, yrs)
  out <- .bran_diag_polity(cbs_dt, rates, fao_tbl)
  attr(out, "global_summary") <- .bran_diag_global(out)
  attr(out, "by_cereal") <- .bran_diag_by_cereal(cbs_dt, rates)
  out
}

#' Carve cereal milling bran from CBS food into Brans feed
#'
#' @description
#' Opt-in mass-conserving sensitivity transformation that separates cereal
#' milling bran out of non-rice cereal `food` into `Brans` (`2111`)
#' `production`, `domestic_supply`, and `feed`, and optionally adds
#' paddy-derived rice bran (`whep#1547`).
#'
#' The default `method = "none"` leaves every balance-sheet row and value
#' unchanged per standing Policy 18 (FAO food-balance convention; FAO 2001,
#' *Food Balance Sheets: A Handbook*, ch. IV.1,
#' <https://www.fao.org/4/x9892e/x9892e04.htm>) and stamps
#' `method_cereal_bran = "none"`.
#'
#' Under `method = "milling_rates"`:
#' - For each non-rice cereal (`cbs_mass_basis == "grain"`) with positive
#'   `food` and a non-missing `bran_fraction`, `bran = food * bran_fraction`
#'   is subtracted from that cereal's `food` row and added to its `processing`
#'   row so cereal supply-use balance (`domestic_supply == sum(uses)`) and
#'   grain-equivalent mass
#'   (`sum(cereal_food_before) == sum(cereal_food_after) + sum(bran)`) hold to
#'   machine precision.
#' - When `include_rice_bran = TRUE` (default), milled-basis rice (`2807`,
#'   `cbs_mass_basis == "milled_rice"`) adds
#'   `(rice_food / .rice_milled_extraction_rate()) * bran_fraction` directly
#'   to `Brans` (`2111`) without subtracting from milled rice `food`, because
#'   rice in WHEP is already stored net of bran and hulls (`0.67` of paddy).
#' - Total carved non-rice bran plus optional rice bran is added to `Brans`
#'   (`2111`) `production`, `domestic_supply`, and `feed`, preserving
#'   supply-use balance for `Brans` (`2111`).
#'
#' Default per-cereal bran fractions come from
#' `whep_coef_table("cereal_bran_rates")` (FAO 2000, *Technical Conversion
#' Factors for Agricultural Commodities*, ESSB Commodity Trees No. 1 to 8,
#' pp. 722 to 729;
#' <https://www.fao.org/fileadmin/templates/ess/documents/methodology/tcf.pdf>).
#' Calling `method = "milling_rates"` on a CBS already stamped
#' `method_cereal_bran == "milling_rates"` aborts to prevent double-carving.
#'
#' @param cbs Data frame, tibble, or `data.table` in WHEP long CBS format with
#'   columns `year`, `item_cbs_code`, `element`, `value`, and a territorial key
#'   (`polity_code`, `reporting_polity_code`, or legacy `area_code`).
#' @param method Character scalar: `"none"` (default, leaves all CBS values
#'   unchanged per Policy 18) or `"milling_rates"` (carves milling bran using
#'   `bran_rates`).
#' @param bran_rates Optional data frame overriding
#'   `whep_coef_table("cereal_bran_rates")`. See [diagnose_cereal_bran()].
#' @param include_rice_bran Logical scalar. When `TRUE` (default), adds
#'   paddy-derived rice bran for `Rice and products` (`2807`) to `Brans`
#'   (`2111`) without reducing milled rice `food`. When `FALSE`, carves
#'   non-rice cereals only.
#'
#' @return A tibble in the same long CBS schema as `cbs` with provenance column
#'   `method_cereal_bran` (`"none"` or `"milling_rates"`). Under
#'   `method = "none"`, all input rows and values are returned unchanged.
#'
#' @export
#'
#' @examples
#' cbs_ex <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
#'   2010L, "ESP-1800-2025", 2511L,          "production",       1000,
#'   2010L, "ESP-1800-2025", 2511L,          "domestic_supply",  1000,
#'   2010L, "ESP-1800-2025", 2511L,          "food",             1000,
#'   2010L, "ESP-1800-2025", 2807L,          "production",        670,
#'   2010L, "ESP-1800-2025", 2807L,          "domestic_supply",   670,
#'   2010L, "ESP-1800-2025", 2807L,          "food",              670
#' )
#' carved <- carve_cereal_bran(cbs_ex, method = "milling_rates")
#' carved[carved$item_cbs_code == 2111L, ]
carve_cereal_bran <- function(
  cbs,
  method = c("none", "milling_rates"),
  bran_rates = NULL,
  include_rice_bran = TRUE
) {
  .validate_bran_cbs(cbs, arg = "cbs")
  method <- rlang::arg_match(method, .cbs_bran_methods())
  if (!rlang::is_bool(include_rice_bran)) {
    cli::cli_abort(
      "{.arg include_rice_bran} must be {.code TRUE} or {.code FALSE}.",
      class = "whep_error_cereal_bran_input"
    )
  }
  rates <- .prepare_bran_rates(bran_rates)

  if (method == "none") {
    return(.bran_stamp_none(cbs))
  }

  .guard_not_carved(cbs)
  if (nrow(cbs) == 0L) {
    out <- tibble::as_tibble(cbs)
    out[["method_cereal_bran"]] <- character(0L)
    return(out)
  }

  geo_col <- .cbs_active_geo_col(cbs)
  orig_code_int <- is.integer(cbs[["item_cbs_code"]])
  dt <- data.table::copy(data.table::as.data.table(cbs))
  rel_codes <- unique(c(rates$item_cbs_code, .cbs_bran_code))
  unit_val <- .bran_check_unit(dt, rel_codes)
  .guard_unique_bran_keys(dt, geo_col, rel_codes)

  deltas <- .bran_carve_deltas(
    dt = dt,
    geo_col = geo_col,
    rates = rates,
    include_rice_bran = include_rice_bran
  )
  .bran_apply_deltas(
    dt = dt,
    geo_col = geo_col,
    deltas = deltas,
    orig_code_int = orig_code_int,
    unit_val = unit_val
  )
}

# -- Validation and input preparation -----------------------------------------

.bran_stamp_none <- function(cbs) {
  out <- tibble::as_tibble(cbs)
  if (!rlang::has_name(out, "method_cereal_bran")) {
    out[["method_cereal_bran"]] <- rep("none", nrow(out))
    return(out)
  }
  out[["method_cereal_bran"]] <- dplyr::coalesce(
    as.character(out[["method_cereal_bran"]]),
    "none"
  )
  out
}

.bran_check_unit <- function(dt, rel_codes) {
  if (!rlang::has_name(dt, "unit")) {
    return("tonnes")
  }
  sub_u <- dt[as.integer(item_cbs_code) %in% rel_codes]
  if (nrow(sub_u) > 0L) {
    .abort_if_units_mixed(sub_u, "cbs")
    u_non_na <- sub_u[["unit"]][!is.na(sub_u[["unit"]])]
    if (length(u_non_na) > 0L) {
      return(u_non_na[1L])
    }
  }
  "tonnes"
}

.validate_bran_cbs <- function(cbs, arg = "cbs") {
  if (!is.data.frame(cbs)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame.",
      class = "whep_error_cereal_bran_input"
    )
  }
  req_cols <- c("year", "item_cbs_code", "element", "value")
  missing_cols <- req_cols[!rlang::has_name(cbs, req_cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg {arg}} is missing required column{?s}: {.field {missing_cols}}.",
      class = "whep_error_cereal_bran_input"
    )
  }
  geo_cols <- c("polity_code", "reporting_polity_code", "area_code")
  if (!any(rlang::has_name(cbs, geo_cols))) {
    cli::cli_abort(
      paste0(
        "{.arg {arg}} must contain a territorial key column ",
        "({.field polity_code}, {.field reporting_polity_code}, or ",
        "{.field area_code})."
      ),
      class = "whep_error_cereal_bran_input"
    )
  }
  invisible(TRUE)
}

.prepare_bran_rates <- function(bran_rates = NULL) {
  tbl <- if (is.null(bran_rates)) {
    whep::whep_coef_table("cereal_bran_rates")
  } else {
    .validate_bran_rate_frame(bran_rates)
  }
  codes <- .validate_bran_rate_codes(tbl[["item_cbs_code"]])
  frac <- .validate_bran_rate_fracs(tbl[["bran_fraction"]])
  basis <- .validate_bran_rate_basis(tbl, codes)
  item_nm <- .resolve_bran_rate_items(tbl, codes)
  status <- if (rlang::has_name(tbl, "source_status")) {
    as.character(tbl[["source_status"]])
  } else {
    ifelse(is.na(frac), "unrated", "user_supplied")
  }

  tibble::tibble(
    item_cbs_code = codes,
    item_cbs = item_nm,
    cbs_mass_basis = basis,
    bran_fraction = frac,
    source_status = status
  )
}

.validate_bran_rate_frame <- function(bran_rates) {
  if (!is.data.frame(bran_rates) || nrow(bran_rates) == 0L) {
    cli::cli_abort(
      "{.arg bran_rates} must be a non-empty data frame.",
      class = "whep_error_cereal_bran_rates"
    )
  }
  req <- c("item_cbs_code", "bran_fraction")
  miss <- req[!rlang::has_name(bran_rates, req)]
  if (length(miss) > 0L) {
    cli::cli_abort(
      "{.arg bran_rates} is missing required column{?s}: {.field {miss}}.",
      class = "whep_error_cereal_bran_rates"
    )
  }
  tibble::as_tibble(bran_rates)
}

.validate_bran_rate_codes <- function(codes_raw) {
  bad_num <- !is.numeric(codes_raw) ||
    anyNA(codes_raw) ||
    any(!is.finite(codes_raw)) ||
    any(codes_raw != trunc(codes_raw))
  if (bad_num) {
    cli::cli_abort(
      "{.arg bran_rates$item_cbs_code} must contain finite integer codes.",
      class = "whep_error_cereal_bran_rates"
    )
  }
  codes <- as.integer(codes_raw)
  if (anyDuplicated(codes) > 0L) {
    dups <- unique(codes[duplicated(codes)])
    cli::cli_abort(
      paste0(
        "{.arg bran_rates} has duplicate {.field item_cbs_code} ",
        "value{?s}: {.val {dups}}."
      ),
      class = "whep_error_cereal_bran_rates"
    )
  }
  codes
}

.validate_bran_rate_fracs <- function(frac) {
  if (!is.numeric(frac)) {
    cli::cli_abort(
      "{.arg bran_rates$bran_fraction} must be numeric.",
      class = "whep_error_cereal_bran_rates"
    )
  }
  non_na <- frac[!is.na(frac)]
  if (any(!is.finite(non_na)) || any(non_na < 0) || any(non_na > 1)) {
    cli::cli_abort(
      "{.arg bran_rates$bran_fraction} values must lie in [0, 1] or be NA.",
      class = "whep_error_cereal_bran_rates"
    )
  }
  as.double(frac)
}

.validate_bran_rate_basis <- function(tbl, codes) {
  basis <- if (rlang::has_name(tbl, "cbs_mass_basis")) {
    as.character(tbl[["cbs_mass_basis"]])
  } else {
    ifelse(codes == 2807L, "milled_rice", "grain")
  }
  valid_basis <- c("grain", "milled_rice")
  if (anyNA(basis) || any(!basis %in% valid_basis)) {
    bad <- unique(basis[is.na(basis) | !basis %in% valid_basis])
    cli::cli_abort(
      paste0(
        "{.arg bran_rates$cbs_mass_basis} must be {.val grain} or ",
        "{.val milled_rice}; got {.val {bad}}."
      ),
      class = "whep_error_cereal_bran_rates"
    )
  }
  basis
}

.resolve_bran_rate_items <- function(tbl, codes) {
  if (rlang::has_name(tbl, "item_cbs")) {
    return(as.character(tbl[["item_cbs"]]))
  }
  items <- whep::items_full
  idx <- match(codes, as.integer(items[["item_cbs_code"]]))
  ifelse(
    is.na(idx),
    paste0("Item ", codes),
    as.character(items[["item_cbs"]][idx])
  )
}

.prepare_faostat_brans <- function(faostat_brans, years) {
  if (is.null(faostat_brans)) {
    return(NULL)
  }
  if (!is.data.frame(faostat_brans)) {
    cli::cli_abort(
      "{.arg faostat_brans} must be {.code NULL} or a data frame.",
      class = "whep_error_cereal_bran_input"
    )
  }

  df <- .standardise_faostat_brans(faostat_brans)
  if (nrow(df) == 0L) {
    return(.empty_faostat_brans_tbl())
  }

  if (rlang::has_name(df, "item_cbs_code")) {
    df <- df[
      as.integer(df[["item_cbs_code"]]) == .faostat_bran_code,
      ,
      drop = FALSE
    ]
    if (nrow(df) == 0L) {
      bran_code <- .faostat_bran_code
      cli::cli_abort(
        paste0(
          "{.arg faostat_brans} contains no item {.val {bran_code}} ",
          "(Brans) rows."
        ),
        class = "whep_absent_input"
      )
    }
  }

  df <- .normalise_faostat_bran_elems(df)
  if (nrow(df) == 0L) {
    return(.empty_faostat_brans_tbl())
  }
  df <- .normalise_faostat_bran_units(df)
  df <- .ensure_polity_key(df)
  .aggregate_faostat_brans(df, years)
}

.aggregate_faostat_brans <- function(df, years) {
  dt <- data.table::setDT(list(
    year = as.integer(df[["year"]]),
    polity_code = as.character(df[["polity_code"]]),
    element = as.character(df[["element"]]),
    value = as.double(df[["value"]])
  ))
  dt <- dt[!is.na(year) & year %in% years]
  if (nrow(dt) == 0L) {
    return(.empty_faostat_brans_tbl())
  }

  agg <- dt[,
    .(
      faostat_bran_prod = sum(value[element == "production"], na.rm = TRUE),
      faostat_bran_feed = sum(value[element == "feed"], na.rm = TRUE),
      faostat_bran_food = sum(value[element == "food"], na.rm = TRUE),
      has_prod = any(element == "production" & !is.na(value)),
      has_feed = any(element == "feed" & !is.na(value)),
      has_food = any(element == "food" & !is.na(value))
    ),
    by = c("year", "polity_code")
  ]
  tibble::tibble(
    year = as.integer(agg[["year"]]),
    polity_code = as.character(agg[["polity_code"]]),
    faostat_bran_prod = ifelse(
      agg[["has_prod"]],
      agg[["faostat_bran_prod"]],
      NA_real_
    ),
    faostat_bran_feed = ifelse(
      agg[["has_feed"]],
      agg[["faostat_bran_feed"]],
      NA_real_
    ),
    faostat_bran_food = ifelse(
      agg[["has_food"]],
      agg[["faostat_bran_food"]],
      NA_real_
    )
  )
}

.standardise_faostat_brans <- function(df) {
  out <- tibble::as_tibble(df)
  raw_area <- rlang::has_name(out, "Area Code") &&
    !rlang::has_name(out, "area_code")
  rename_map <- c(
    year = "Year",
    area_code = "Area Code",
    item_cbs_code = "Item Code",
    element = "Element",
    value = "Value",
    unit = "Unit"
  )
  for (target in names(rename_map)) {
    src <- rename_map[[target]]
    if (!rlang::has_name(out, target) && rlang::has_name(out, src)) {
      names(out)[names(out) == src] <- target
    }
  }

  req <- c("year", "element", "value")
  miss <- req[!rlang::has_name(out, req)]
  if (length(miss) > 0L) {
    cli::cli_abort(
      "{.arg faostat_brans} is missing required column{?s}: {.field {miss}}.",
      class = "whep_error_cereal_bran_input"
    )
  }
  geo_cols <- c("polity_code", "reporting_polity_code", "area_code")
  if (!any(rlang::has_name(out, geo_cols))) {
    cli::cli_abort(
      paste0(
        "{.arg faostat_brans} must contain a territorial key column ",
        "({.field polity_code}, {.field reporting_polity_code}, ",
        "{.field area_code}, or {.field Area Code})."
      ),
      class = "whep_error_cereal_bran_input"
    )
  }
  if (raw_area && nrow(out) > 0L) {
    ac <- suppressWarnings(as.integer(out[["area_code"]]))
    out <- out[!is.na(ac) & ac < 5000L & ac != 351L, , drop = FALSE]
  }
  out
}

.normalise_faostat_bran_elems <- function(df) {
  el_low <- stringr::str_trim(tolower(as.character(df[["element"]])))
  mapped <- dplyr::case_when(
    el_low == "production" ~ "production",
    el_low == "feed" ~ "feed",
    el_low %in% c("food", "food supply quantity (tonnes)") ~ "food",
    el_low == "processing" ~ "processing",
    .default = NA_character_
  )
  keep <- !is.na(mapped)
  out <- df[keep, , drop = FALSE]
  out[["element"]] <- mapped[keep]
  out
}

.normalise_faostat_bran_units <- function(df) {
  if (!rlang::has_name(df, "unit")) {
    return(df)
  }
  .abort_if_units_mixed(df, "faostat_brans")
  u_vals <- unique(stringr::str_trim(tolower(
    as.character(df[["unit"]][!is.na(df[["unit"]])])
  )))
  if (length(u_vals) == 0L || u_vals %in% c("tonnes", "t")) {
    return(df)
  }
  if (u_vals %in% c("1000 tonnes", "1000 t")) {
    df[["value"]] <- as.double(df[["value"]]) * 1000
    return(df)
  }
  cli::cli_abort(
    "{.arg faostat_brans} carries non-mass unit {.val {u_vals}}.",
    class = "whep_error_cereal_bran_input"
  )
}

.empty_faostat_brans_tbl <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    faostat_bran_prod = double(),
    faostat_bran_feed = double(),
    faostat_bran_food = double()
  )
}

# -- Diagnostic aggregation ---------------------------------------------------

.bran_diag_empty <- function() {
  out <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    cereal_food = double(),
    rated_cereal_food = double(),
    unrated_cereal_food = double(),
    cereal_processing = double(),
    rice_milled_food = double(),
    rice_paddy_food_eq = double(),
    existing_brans_prod = double(),
    existing_brans_feed = double(),
    implied_non_rice_bran = double(),
    implied_rice_bran = double(),
    implied_total_bran = double(),
    total_bran_with_existing = double(),
    faostat_bran_prod = double(),
    faostat_bran_feed = double(),
    faostat_bran_food = double(),
    faostat_bran_gap = double(),
    implied_vs_faostat_ratio = double()
  )
  attr(out, "global_summary") <- .bran_diag_global(out)
  attr(out, "by_cereal") <- .bran_diag_cereal_empty()
  out
}

.bran_diag_cereal_empty <- function() {
  tibble::tibble(
    year = integer(),
    item_cbs_code = integer(),
    item_cbs = character(),
    cbs_mass_basis = character(),
    food = double(),
    processing = double(),
    bran_fraction = double(),
    implied_bran = double(),
    source_status = character()
  )
}

.bran_diag_polity <- function(cbs_dt, rates, fao_tbl) {
  rice_ext <- .rice_milled_extraction_rate()
  rates_dt <- data.table::as.data.table(rates)
  work <- merge(
    cbs_dt,
    rates_dt[, .(item_cbs_code, cbs_mass_basis, bran_fraction)],
    by = "item_cbs_code",
    all.x = TRUE,
    sort = FALSE
  )

  is_grain <- !is.na(work[["cbs_mass_basis"]]) &
    work[["cbs_mass_basis"]] == "grain"
  is_rice <- !is.na(work[["cbs_mass_basis"]]) &
    work[["cbs_mass_basis"]] == "milled_rice"
  is_cereal <- is_grain | is_rice
  is_bran <- work[["item_cbs_code"]] == .cbs_bran_code
  val_pos <- ifelse(
    is.na(work[["value"]]) | work[["value"]] <= 0,
    0,
    work[["value"]]
  )
  rated_grain <- is_grain & !is.na(work[["bran_fraction"]])
  unrated_grain <- is_grain & is.na(work[["bran_fraction"]])
  bf_safe <- ifelse(is.na(work[["bran_fraction"]]), 0, work[["bran_fraction"]])

  work[, `:=`(
    .cf = ifelse(is_grain & element == "food", val_pos, 0),
    .rcf = ifelse(rated_grain & element == "food", val_pos, 0),
    .ucf = ifelse(unrated_grain & element == "food", val_pos, 0),
    .cp = ifelse(is_cereal & element == "processing", val_pos, 0),
    .rmf = ifelse(is_rice & element == "food", val_pos, 0),
    .ebp = ifelse(is_bran & element == "production", val_pos, 0),
    .ebf = ifelse(is_bran & element == "feed", val_pos, 0),
    .inrb = ifelse(rated_grain & element == "food", val_pos * bf_safe, 0),
    .irb = ifelse(
      is_rice & element == "food" & !is.na(bran_fraction),
      (val_pos / rice_ext) * bf_safe,
      0
    )
  )]

  agg <- work[,
    .(
      cereal_food = sum(.cf),
      rated_cereal_food = sum(.rcf),
      unrated_cereal_food = sum(.ucf),
      cereal_processing = sum(.cp),
      rice_milled_food = sum(.rmf),
      existing_brans_prod = sum(.ebp),
      existing_brans_feed = sum(.ebf),
      implied_non_rice_bran = sum(.inrb),
      implied_rice_bran = sum(.irb)
    ),
    by = c("year", "polity_code")
  ]
  .bran_diag_join_faostat(agg, fao_tbl, rice_ext)
}

.bran_diag_join_faostat <- function(agg, fao_tbl, rice_ext) {
  out <- tibble::as_tibble(agg) |>
    dplyr::mutate(
      rice_paddy_food_eq = .data$rice_milled_food / rice_ext,
      implied_total_bran = .data$implied_non_rice_bran +
        .data$implied_rice_bran,
      total_bran_with_existing = .data$existing_brans_prod +
        .data$implied_total_bran
    )

  if (is.null(fao_tbl)) {
    out <- out |>
      dplyr::mutate(
        faostat_bran_prod = NA_real_,
        faostat_bran_feed = NA_real_,
        faostat_bran_food = NA_real_
      )
  } else {
    out <- out |>
      dplyr::left_join(fao_tbl, by = c("year", "polity_code"))
  }

  out |>
    dplyr::mutate(
      faostat_bran_gap = .data$implied_total_bran - .data$faostat_bran_prod,
      implied_vs_faostat_ratio = dplyr::if_else(
        !is.na(.data$faostat_bran_prod) & .data$faostat_bran_prod > 0,
        .data$implied_total_bran / .data$faostat_bran_prod,
        NA_real_
      )
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "cereal_food",
      "rated_cereal_food",
      "unrated_cereal_food",
      "cereal_processing",
      "rice_milled_food",
      "rice_paddy_food_eq",
      "existing_brans_prod",
      "existing_brans_feed",
      "implied_non_rice_bran",
      "implied_rice_bran",
      "implied_total_bran",
      "total_bran_with_existing",
      "faostat_bran_prod",
      "faostat_bran_feed",
      "faostat_bran_food",
      "faostat_bran_gap",
      "implied_vs_faostat_ratio"
    ) |>
    dplyr::arrange(.data$year, .data$polity_code)
}

.bran_sum_or_na <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  sum(x, na.rm = TRUE)
}

.bran_diag_global <- function(pol_tbl) {
  if (nrow(pol_tbl) == 0L) {
    return(tibble::tibble(
      year = integer(),
      n_polities = integer(),
      n_faostat_polities = integer(),
      cereal_food = double(),
      rated_cereal_food = double(),
      unrated_cereal_food = double(),
      cereal_processing = double(),
      rice_milled_food = double(),
      rice_paddy_food_eq = double(),
      existing_brans_prod = double(),
      existing_brans_feed = double(),
      implied_non_rice_bran = double(),
      implied_rice_bran = double(),
      implied_total_bran = double(),
      total_bran_with_existing = double(),
      faostat_bran_prod = double(),
      faostat_bran_feed = double(),
      faostat_bran_food = double(),
      faostat_bran_gap = double(),
      implied_vs_faostat_ratio = double()
    ))
  }

  pol_tbl |>
    dplyr::summarise(
      n_polities = dplyr::n(),
      n_faostat_polities = sum(!is.na(.data$faostat_bran_prod)),
      cereal_food = sum(.data$cereal_food),
      rated_cereal_food = sum(.data$rated_cereal_food),
      unrated_cereal_food = sum(.data$unrated_cereal_food),
      cereal_processing = sum(.data$cereal_processing),
      rice_milled_food = sum(.data$rice_milled_food),
      rice_paddy_food_eq = sum(.data$rice_paddy_food_eq),
      existing_brans_prod = sum(.data$existing_brans_prod),
      existing_brans_feed = sum(.data$existing_brans_feed),
      implied_non_rice_bran = sum(.data$implied_non_rice_bran),
      implied_rice_bran = sum(.data$implied_rice_bran),
      implied_total_bran = sum(.data$implied_total_bran),
      total_bran_with_existing = sum(.data$total_bran_with_existing),
      faostat_bran_prod = .bran_sum_or_na(.data$faostat_bran_prod),
      faostat_bran_feed = .bran_sum_or_na(.data$faostat_bran_feed),
      faostat_bran_food = .bran_sum_or_na(.data$faostat_bran_food),
      .by = "year"
    ) |>
    dplyr::mutate(
      faostat_bran_gap = .data$implied_total_bran - .data$faostat_bran_prod,
      implied_vs_faostat_ratio = dplyr::if_else(
        !is.na(.data$faostat_bran_prod) & .data$faostat_bran_prod > 0,
        .data$implied_total_bran / .data$faostat_bran_prod,
        NA_real_
      )
    ) |>
    dplyr::arrange(.data$year)
}

.bran_diag_by_cereal <- function(cbs_dt, rates) {
  rice_ext <- .rice_milled_extraction_rate()
  cer_dt <- cbs_dt[item_cbs_code %in% rates$item_cbs_code]
  if (nrow(cer_dt) == 0L) {
    return(.bran_diag_cereal_empty())
  }
  val_pos <- ifelse(
    is.na(cer_dt[["value"]]) | cer_dt[["value"]] <= 0,
    0,
    cer_dt[["value"]]
  )
  cer_dt[, `:=`(
    .cf = ifelse(element == "food", val_pos, 0),
    .cp = ifelse(element == "processing", val_pos, 0)
  )]
  agg <- cer_dt[,
    .(food = sum(.cf), processing = sum(.cp)),
    by = c("year", "item_cbs_code")
  ]
  tibble::as_tibble(agg) |>
    dplyr::left_join(rates, by = "item_cbs_code") |>
    dplyr::mutate(
      implied_bran = dplyr::case_when(
        is.na(.data$bran_fraction) ~ NA_real_,
        .data$cbs_mass_basis == "milled_rice" ~
          (.data$food / rice_ext) * .data$bran_fraction,
        .default = .data$food * .data$bran_fraction
      )
    ) |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "item_cbs",
      "cbs_mass_basis",
      "food",
      "processing",
      "bran_fraction",
      "implied_bran",
      "source_status"
    ) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)
}

# -- Opt-in carving guards and pure transformations ---------------------------

.guard_not_carved <- function(cbs) {
  already <- rlang::has_name(cbs, "method_cereal_bran") &&
    any(cbs[["method_cereal_bran"]] == "milling_rates", na.rm = TRUE)
  if (already) {
    cli::cli_abort(
      paste0(
        "{.arg cbs} is already stamped ",
        "{.code method_cereal_bran == \"milling_rates\"}; refusing to carve ",
        "cereal bran twice."
      ),
      class = "whep_error_cereal_bran_already_carved"
    )
  }
  invisible(TRUE)
}

.guard_unique_bran_keys <- function(dt, geo_col, affected_codes) {
  sub <- dt[as.integer(item_cbs_code) %in% affected_codes]
  if (nrow(sub) == 0L) {
    return(invisible(TRUE))
  }
  key_cols <- c("year", geo_col, "item_cbs_code", "element")
  n_dup <- anyDuplicated(sub, by = key_cols)
  if (n_dup > 0L) {
    cli::cli_abort(
      paste0(
        "{.arg cbs} contains duplicate ({.field {key_cols}}) keys among ",
        "cereal or Brans rows; aggregate before carving cereal bran."
      ),
      class = "whep_error_cereal_bran_duplicate_keys"
    )
  }
  invisible(TRUE)
}

.bran_carve_deltas <- function(dt, geo_col, rates, include_rice_bran) {
  rated <- rates[!is.na(rates$bran_fraction) & rates$bran_fraction > 0, ]
  food_rows <- dt[element == "food" & !is.na(value) & value > 0]
  food_rows[, .ic_int := as.integer(item_cbs_code)]

  grain_sub <- .bran_grain_deltas(
    food_rows,
    geo_col,
    rated[rated$cbs_mass_basis == "grain", ]
  )
  rice_sub <- if (include_rice_bran) {
    .bran_rice_deltas(
      food_rows,
      geo_col,
      rated[rated$cbs_mass_basis == "milled_rice", ]
    )
  } else {
    data.table::data.table()
  }

  parts <- list()
  if (nrow(grain_sub) > 0L) {
    parts[[length(parts) + 1L]] <- grain_sub[,
      .(.delta = sum(.delta)),
      by = c("year", geo_col)
    ]
  }
  if (nrow(rice_sub) > 0L) {
    parts[[length(parts) + 1L]] <- rice_sub
  }
  bran_add <- if (length(parts) > 0L) {
    data.table::rbindlist(parts)[,
      .(.delta = sum(.delta)),
      by = c("year", geo_col)
    ][.delta > 0]
  } else {
    data.table::data.table()
  }

  list(grain_sub = grain_sub, bran_add = bran_add)
}

.bran_grain_deltas <- function(food_rows, geo_col, grain_rates) {
  if (nrow(food_rows) == 0L || nrow(grain_rates) == 0L) {
    return(data.table::data.table())
  }
  gr_dt <- data.table::as.data.table(grain_rates)[, .(
    .ic_int = item_cbs_code,
    bran_fraction
  )]
  m_gr <- merge(food_rows, gr_dt, by = ".ic_int", sort = FALSE)
  if (nrow(m_gr) == 0L) {
    return(data.table::data.table())
  }
  m_gr[, .delta := as.double(value) * bran_fraction]
  if ("item_cbs" %in% names(m_gr)) {
    return(m_gr[,
      .(.delta = sum(.delta), item_cbs = item_cbs[1L]),
      by = c("year", geo_col, ".ic_int")
    ])
  }
  m_gr[, .(.delta = sum(.delta)), by = c("year", geo_col, ".ic_int")]
}

.bran_rice_deltas <- function(food_rows, geo_col, rice_rates) {
  if (nrow(food_rows) == 0L || nrow(rice_rates) == 0L) {
    return(data.table::data.table())
  }
  rice_ext <- .rice_milled_extraction_rate()
  rc_dt <- data.table::as.data.table(rice_rates)[, .(
    .ic_int = item_cbs_code,
    bran_fraction
  )]
  m_rc <- merge(food_rows, rc_dt, by = ".ic_int", sort = FALSE)
  if (nrow(m_rc) == 0L) {
    return(data.table::data.table())
  }
  m_rc[, .delta := (as.double(value) / rice_ext) * bran_fraction]
  m_rc[, .(.delta = sum(.delta)), by = c("year", geo_col)]
}

.bran_apply_deltas <- function(
  dt,
  geo_col,
  deltas,
  orig_code_int,
  unit_val
) {
  orig_cols <- names(dt)
  dt[, .ic_int := as.integer(item_cbs_code)]
  dt[, value := as.double(value)]

  new_blocks <- list()
  if (nrow(deltas$grain_sub) > 0L) {
    res_grain <- .bran_adjust_grain(
      dt = dt,
      geo_col = geo_col,
      grain_sub = deltas$grain_sub,
      orig_cols = orig_cols,
      orig_code_int = orig_code_int,
      unit_val = unit_val,
      new_blocks = new_blocks
    )
    new_blocks <- res_grain$new_blocks
    dt <- res_grain$dt
  }

  if (nrow(deltas$bran_add) > 0L) {
    res_bran <- .bran_adjust_brans(
      dt = dt,
      geo_col = geo_col,
      bran_add = deltas$bran_add,
      orig_cols = orig_cols,
      orig_code_int = orig_code_int,
      unit_val = unit_val,
      new_blocks = new_blocks
    )
    new_blocks <- res_bran$new_blocks
    dt <- res_bran$dt
  }

  dt[, .ic_int := NULL]
  out_dt <- if (length(new_blocks) > 0L) {
    data.table::rbindlist(
      c(list(dt), new_blocks),
      use.names = TRUE,
      fill = TRUE
    )
  } else {
    dt
  }

  out <- tibble::as_tibble(out_dt)
  out[["method_cereal_bran"]] <- rep("milling_rates", nrow(out))
  out
}

.bran_adjust_grain <- function(
  dt,
  geo_col,
  grain_sub,
  orig_cols,
  orig_code_int,
  unit_val,
  new_blocks
) {
  join_keys <- c("year", geo_col, ".ic_int", "element")
  food_upd <- data.table::copy(grain_sub)
  food_upd[, element := "food"]
  dt[food_upd, `:=`(value = value - i..delta), on = join_keys]
  if ("fao_flag" %in% orig_cols) {
    dt[food_upd, fao_flag := NA_character_, on = join_keys]
  }

  proc_upd <- data.table::copy(grain_sub)
  proc_upd[, element := "processing"]
  existing_proc <- dt[element == "processing", join_keys, with = FALSE]
  existing_proc[, .exists := TRUE]
  proc_split <- merge(
    proc_upd,
    existing_proc,
    by = join_keys,
    all.x = TRUE,
    sort = FALSE
  )

  has_existing <- proc_split[!is.na(.exists)]
  if (nrow(has_existing) > 0L) {
    dt[
      has_existing,
      `:=`(value = data.table::fcoalesce(value, 0) + i..delta),
      on = join_keys
    ]
    if ("fao_flag" %in% orig_cols) {
      dt[has_existing, fao_flag := NA_character_, on = join_keys]
    }
  }

  missing_proc <- proc_split[is.na(.exists)]
  if (nrow(missing_proc) > 0L) {
    item_labels <- if ("item_cbs" %in% names(missing_proc)) {
      missing_proc[["item_cbs"]]
    } else {
      NULL
    }
    new_blocks[[length(new_blocks) + 1L]] <- .bran_build_new_rows(
      keys_dt = missing_proc,
      cbs_dt = dt,
      geo_col = geo_col,
      orig_cols = orig_cols,
      item_labels = item_labels,
      orig_code_int = orig_code_int,
      unit_val = unit_val
    )
  }

  list(dt = dt, new_blocks = new_blocks)
}

.bran_adjust_brans <- function(
  dt,
  geo_col,
  bran_add,
  orig_cols,
  orig_code_int,
  unit_val,
  new_blocks
) {
  bran_elems <- c("production", "domestic_supply", "feed")
  exp_parts <- vector("list", length(bran_elems))
  for (i in seq_along(bran_elems)) {
    part <- data.table::copy(bran_add)
    part[, `:=`(.ic_int = .cbs_bran_code, element = bran_elems[i])]
    exp_parts[[i]] <- part
  }
  expanded <- data.table::rbindlist(exp_parts)

  join_keys <- c("year", geo_col, ".ic_int", "element")
  existing_bran <- dt[.ic_int == .cbs_bran_code, join_keys, with = FALSE]
  existing_bran[, .exists := TRUE]
  bran_split <- merge(
    expanded,
    existing_bran,
    by = join_keys,
    all.x = TRUE,
    sort = FALSE
  )

  has_existing <- bran_split[!is.na(.exists)]
  if (nrow(has_existing) > 0L) {
    dt[
      has_existing,
      `:=`(value = data.table::fcoalesce(value, 0) + i..delta),
      on = join_keys
    ]
    if ("fao_flag" %in% orig_cols) {
      dt[has_existing, fao_flag := NA_character_, on = join_keys]
    }
  }

  missing_bran <- bran_split[is.na(.exists)]
  if (nrow(missing_bran) > 0L) {
    new_blocks[[length(new_blocks) + 1L]] <- .bran_build_new_rows(
      keys_dt = missing_bran,
      cbs_dt = dt,
      geo_col = geo_col,
      orig_cols = orig_cols,
      item_labels = rep("Brans", nrow(missing_bran)),
      orig_code_int = orig_code_int,
      unit_val = unit_val
    )
  }

  list(dt = dt, new_blocks = new_blocks)
}

.bran_build_new_rows <- function(
  keys_dt,
  cbs_dt,
  geo_col,
  orig_cols,
  item_labels,
  orig_code_int,
  unit_val
) {
  out <- data.table::data.table(
    year = keys_dt[["year"]],
    item_cbs_code = if (orig_code_int) {
      as.integer(keys_dt[[".ic_int"]])
    } else {
      as.double(keys_dt[[".ic_int"]])
    },
    element = keys_dt[["element"]],
    value = keys_dt[[".delta"]]
  )
  out[, (geo_col) := keys_dt[[geo_col]]]
  if ("item_cbs" %in% orig_cols) {
    out[, item_cbs := item_labels]
  }
  if ("source" %in% orig_cols) {
    out[, source := "Bran_milling"]
  }
  if ("fao_flag" %in% orig_cols) {
    out[, fao_flag := NA_character_]
  }
  if ("unit" %in% orig_cols) {
    out[, unit := unit_val]
  }
  if ("method_cereal_bran" %in% orig_cols) {
    out[, method_cereal_bran := "milling_rates"]
  }

  geo_meta <- intersect(
    c(
      "area",
      "area_code",
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_start_year",
      "reporting_polity_end_year",
      "reporting_polity_status"
    ),
    setdiff(orig_cols, geo_col)
  )
  if (length(geo_meta) > 0L) {
    lut_cols <- c("year", geo_col, geo_meta)
    lut <- unique(cbs_dt[, lut_cols, with = FALSE], by = c("year", geo_col))
    out <- merge(out, lut, by = c("year", geo_col), all.x = TRUE, sort = FALSE)
  }

  for (col in setdiff(orig_cols, names(out))) {
    out[, (col) := cbs_dt[[col]][1L][NA]]
  }
  out[, orig_cols, with = FALSE]
}
