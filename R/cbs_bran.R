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

  rel_codes <- unique(c(rates$item_cbs_code, .cbs_bran_code))
  yr_raw <- cbs[["year"]]
  ic_raw <- as.integer(cbs[["item_cbs_code"]])
  keep <- !is.na(yr_raw) & (ic_raw %in% rel_codes)
  if (!any(keep)) {
    if (has_fao) {
      .prepare_faostat_brans(faostat_brans, integer(0L))
    }
    empty_out <- .bran_diag_empty()
    attr(empty_out, "global_summary") <- whep_carry_access(
      attr(empty_out, "global_summary"),
      cbs,
      faostat_brans,
      bran_rates
    )
    attr(empty_out, "by_cereal") <- whep_carry_access(
      attr(empty_out, "by_cereal"),
      cbs,
      faostat_brans,
      bran_rates
    )
    return(whep_carry_access(empty_out, cbs, faostat_brans, bran_rates))
  }

  sub_cols <- intersect(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "area_code",
      "item_cbs_code",
      "element",
      "value",
      "unit"
    ),
    names(cbs)
  )
  sub_idx <- which(keep)
  sub_list <- lapply(as.list(cbs)[sub_cols], `[`, sub_idx)
  sub_list[["year"]] <- as.integer(yr_raw[sub_idx])
  sub_list[["item_cbs_code"]] <- ic_raw[sub_idx]
  sub_list[["value"]] <- as.double(sub_list[["value"]])
  sub_tbl <- tibble::new_tibble(sub_list, nrow = length(sub_idx))
  if (rlang::has_name(sub_tbl, "unit")) {
    .abort_if_units_mixed(sub_tbl, "cbs")
  }
  pol_df <- .ensure_polity_key(sub_tbl)

  cbs_dt <- data.table::setDT(list(
    year = as.integer(pol_df[["year"]]),
    polity_code = as.character(pol_df[["polity_code"]]),
    item_cbs_code = as.integer(pol_df[["item_cbs_code"]]),
    element = as.character(pol_df[["element"]]),
    value = as.double(pol_df[["value"]])
  ))

  yrs <- sort(unique(cbs_dt[["year"]]))
  fao_tbl <- .prepare_faostat_brans(faostat_brans, yrs)
  out <- .bran_diag_polity(cbs_dt, rates, fao_tbl)
  glob <- whep_carry_access(
    .bran_diag_global(out),
    cbs,
    faostat_brans,
    bran_rates
  )
  by_cer <- whep_carry_access(
    .bran_diag_by_cereal(cbs_dt, rates),
    cbs,
    faostat_brans,
    bran_rates
  )
  out <- whep_carry_access(out, cbs, faostat_brans, bran_rates)
  attr(out, "global_summary") <- glob
  attr(out, "by_cereal") <- by_cer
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
    return(whep_carry_access(.bran_stamp_none(cbs), cbs, bran_rates))
  }

  .guard_not_carved(cbs)
  if (nrow(cbs) == 0L) {
    out <- .bran_as_tibble(cbs)
    out[["method_cereal_bran"]] <- character(0L)
    return(whep_carry_access(out, cbs, bran_rates))
  }

  geo_col <- .cbs_active_geo_col(cbs)
  orig_code_int <- is.integer(cbs[["item_cbs_code"]])
  rel_codes <- unique(c(rates$item_cbs_code, .cbs_bran_code))
  yr_raw <- cbs[["year"]]
  ic_int <- as.integer(cbs[["item_cbs_code"]])
  aff_idx <- which(!is.na(yr_raw) & (ic_int %in% rel_codes))

  if (length(aff_idx) == 0L) {
    out_list <- if (data.table::is.data.table(cbs)) {
      as.list(data.table::copy(cbs))
    } else {
      as.list(cbs)
    }
    out_list[["value"]] <- as.double(out_list[["value"]])
    out_list[["method_cereal_bran"]] <- rep("milling_rates", nrow(cbs))
    out <- tibble::new_tibble(out_list, nrow = nrow(cbs))
    return(whep_carry_access(out, cbs, bran_rates))
  }

  unit_val <- .bran_check_unit_idx(cbs, aff_idx)
  aff_dt <- .bran_slice_affected(cbs, aff_idx, ic_int, geo_col)
  .guard_unique_bran_keys_dt(aff_dt, geo_col)
  .guard_finite_bran_values_dt(aff_dt)

  deltas <- .bran_carve_deltas(
    aff_dt = aff_dt,
    geo_col = geo_col,
    rates = rates,
    include_rice_bran = include_rice_bran
  )
  out <- .bran_apply_deltas_fast(
    cbs = cbs,
    aff_dt = aff_dt,
    aff_idx = aff_idx,
    geo_col = geo_col,
    deltas = deltas,
    orig_code_int = orig_code_int,
    unit_val = unit_val
  )
  whep_carry_access(out, cbs, bran_rates)
}

# -- Validation and input preparation -----------------------------------------

.bran_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    return(tibble::new_tibble(as.list(data.table::copy(x)), nrow = nrow(x)))
  }
  tibble::as_tibble(x)
}

.bran_stamp_none <- function(cbs) {
  out <- .bran_as_tibble(cbs)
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

.bran_check_unit_idx <- function(cbs, aff_idx) {
  if (!rlang::has_name(cbs, "unit")) {
    return("tonnes")
  }
  u_sub <- cbs[["unit"]][aff_idx]
  if (length(u_sub) > 0L) {
    .abort_if_units_mixed(list(unit = u_sub), "cbs")
    u_non_na <- u_sub[!is.na(u_sub)]
    if (length(u_non_na) > 0L) {
      return(u_non_na[[1L]])
    }
  }
  "tonnes"
}

.bran_slice_affected <- function(cbs, aff_idx, ic_int, geo_col) {
  el_v <- as.character(cbs[["element"]][aff_idx])
  dt <- data.table::data.table(
    year = cbs[["year"]][aff_idx],
    .ic_int = ic_int[aff_idx],
    element = el_v,
    value = as.double(cbs[["value"]][aff_idx]),
    .row_idx = aff_idx
  )
  data.table::set(dt, j = geo_col, value = cbs[[geo_col]][aff_idx])
  if (rlang::has_name(cbs, "item_cbs")) {
    data.table::set(dt, j = "item_cbs", value = cbs[["item_cbs"]][aff_idx])
  }
  dt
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
  ic <- cbs_dt[["item_cbs_code"]]
  el <- cbs_dt[["element"]]
  val <- cbs_dt[["value"]]

  hit <- match(ic, rates[["item_cbs_code"]])
  basis <- rates[["cbs_mass_basis"]][hit]
  bf <- rates[["bran_fraction"]][hit]

  is_grain <- !is.na(basis) & basis == "grain"
  is_rice <- !is.na(basis) & basis == "milled_rice"
  is_cereal <- is_grain | is_rice
  is_bran <- ic == .cbs_bran_code
  is_food <- !is.na(el) & el == "food"
  is_proc <- !is.na(el) & el == "processing"
  is_prod <- !is.na(el) & el == "production"
  is_feed <- !is.na(el) & el == "feed"

  val_pos <- data.table::fifelse(is.na(val) | val <= 0, 0, val)
  bf_safe <- data.table::fcoalesce(bf, 0)
  rated_grain <- is_grain & !is.na(bf)
  unrated_grain <- is_grain & is.na(bf)

  sd_cols <- c(
    "cereal_food",
    "rated_cereal_food",
    "unrated_cereal_food",
    "cereal_processing",
    "rice_milled_food",
    "existing_brans_prod",
    "existing_brans_feed",
    "implied_non_rice_bran",
    "implied_rice_bran"
  )
  work <- data.table::data.table(
    year = cbs_dt[["year"]],
    polity_code = cbs_dt[["polity_code"]],
    cereal_food = data.table::fifelse(is_grain & is_food, val_pos, 0),
    rated_cereal_food = data.table::fifelse(rated_grain & is_food, val_pos, 0),
    unrated_cereal_food = data.table::fifelse(
      unrated_grain & is_food,
      val_pos,
      0
    ),
    cereal_processing = data.table::fifelse(is_cereal & is_proc, val_pos, 0),
    rice_milled_food = data.table::fifelse(is_rice & is_food, val_pos, 0),
    existing_brans_prod = data.table::fifelse(is_bran & is_prod, val_pos, 0),
    existing_brans_feed = data.table::fifelse(is_bran & is_feed, val_pos, 0),
    implied_non_rice_bran = data.table::fifelse(
      rated_grain & is_food,
      val_pos * bf_safe,
      0
    ),
    implied_rice_bran = data.table::fifelse(
      is_rice & is_food & !is.na(bf),
      (val_pos / rice_ext) * bf_safe,
      0
    )
  )
  agg <- work[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = sd_cols
  ]
  .bran_diag_join_faostat(agg, fao_tbl, rice_ext)
}

.bran_diag_join_faostat <- function(agg, fao_tbl, rice_ext) {
  n_a <- nrow(agg)
  rmf <- agg[["rice_milled_food"]]
  inrb <- agg[["implied_non_rice_bran"]]
  irb <- agg[["implied_rice_bran"]]
  itb <- inrb + irb

  data.table::set(agg, j = "rice_paddy_food_eq", value = rmf / rice_ext)
  data.table::set(agg, j = "implied_total_bran", value = itb)
  data.table::set(
    agg,
    j = "total_bran_with_existing",
    value = agg[["existing_brans_prod"]] + itb
  )

  if (is.null(fao_tbl) || nrow(fao_tbl) == 0L) {
    fao_prod <- rep(NA_real_, n_a)
    fao_feed <- rep(NA_real_, n_a)
    fao_food <- rep(NA_real_, n_a)
  } else {
    fao_dt <- data.table::setDT(as.list(fao_tbl))
    hit <- fao_dt[
      agg[, c("year", "polity_code"), with = FALSE],
      on = c("year", "polity_code"),
      which = TRUE
    ]
    fao_prod <- fao_dt[["faostat_bran_prod"]][hit]
    fao_feed <- fao_dt[["faostat_bran_feed"]][hit]
    fao_food <- fao_dt[["faostat_bran_food"]][hit]
  }

  data.table::set(agg, j = "faostat_bran_prod", value = fao_prod)
  data.table::set(agg, j = "faostat_bran_feed", value = fao_feed)
  data.table::set(agg, j = "faostat_bran_food", value = fao_food)
  data.table::set(agg, j = "faostat_bran_gap", value = itb - fao_prod)
  data.table::set(
    agg,
    j = "implied_vs_faostat_ratio",
    value = data.table::fifelse(
      !is.na(fao_prod) & fao_prod > 0,
      itb / fao_prod,
      NA_real_
    )
  )

  col_order <- c(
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
  )
  data.table::setcolorder(agg, col_order)
  data.table::setorderv(agg, c("year", "polity_code"), na.last = TRUE)
  tibble::new_tibble(as.list(agg), nrow = nrow(agg))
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

  fp <- pol_tbl[["faostat_bran_prod"]]
  ffe <- pol_tbl[["faostat_bran_feed"]]
  ffo <- pol_tbl[["faostat_bran_food"]]
  dt <- data.table::data.table(
    year = pol_tbl[["year"]],
    n_polities = 1L,
    n_faostat_polities = as.integer(!is.na(fp)),
    cereal_food = pol_tbl[["cereal_food"]],
    rated_cereal_food = pol_tbl[["rated_cereal_food"]],
    unrated_cereal_food = pol_tbl[["unrated_cereal_food"]],
    cereal_processing = pol_tbl[["cereal_processing"]],
    rice_milled_food = pol_tbl[["rice_milled_food"]],
    rice_paddy_food_eq = pol_tbl[["rice_paddy_food_eq"]],
    existing_brans_prod = pol_tbl[["existing_brans_prod"]],
    existing_brans_feed = pol_tbl[["existing_brans_feed"]],
    implied_non_rice_bran = pol_tbl[["implied_non_rice_bran"]],
    implied_rice_bran = pol_tbl[["implied_rice_bran"]],
    implied_total_bran = pol_tbl[["implied_total_bran"]],
    total_bran_with_existing = pol_tbl[["total_bran_with_existing"]],
    faostat_bran_prod = data.table::fcoalesce(fp, 0),
    faostat_bran_feed = data.table::fcoalesce(ffe, 0),
    faostat_bran_food = data.table::fcoalesce(ffo, 0),
    .has_ffe = as.integer(!is.na(ffe)),
    .has_ffo = as.integer(!is.na(ffo))
  )
  sum_cols <- setdiff(names(dt), "year")
  agg <- dt[, lapply(.SD, sum), by = "year", .SDcols = sum_cols]
  data.table::setorderv(agg, "year", na.last = TRUE)

  n_fp <- as.integer(agg[["n_faostat_polities"]])
  f_prod <- data.table::fifelse(n_fp > 0L, agg[["faostat_bran_prod"]], NA_real_)
  f_feed <- data.table::fifelse(
    agg[[".has_ffe"]] > 0L,
    agg[["faostat_bran_feed"]],
    NA_real_
  )
  f_food <- data.table::fifelse(
    agg[[".has_ffo"]] > 0L,
    agg[["faostat_bran_food"]],
    NA_real_
  )
  itb <- agg[["implied_total_bran"]]

  data.table::set(
    agg,
    j = "n_polities",
    value = as.integer(agg[["n_polities"]])
  )
  data.table::set(agg, j = "n_faostat_polities", value = n_fp)
  data.table::set(agg, j = "faostat_bran_prod", value = f_prod)
  data.table::set(agg, j = "faostat_bran_feed", value = f_feed)
  data.table::set(agg, j = "faostat_bran_food", value = f_food)
  data.table::set(agg, j = "faostat_bran_gap", value = itb - f_prod)
  data.table::set(
    agg,
    j = "implied_vs_faostat_ratio",
    value = data.table::fifelse(
      !is.na(f_prod) & f_prod > 0,
      itb / f_prod,
      NA_real_
    )
  )
  data.table::set(agg, j = c(".has_ffe", ".has_ffo"), value = NULL)
  tibble::new_tibble(as.list(agg), nrow = nrow(agg))
}

.bran_diag_by_cereal <- function(cbs_dt, rates) {
  rice_ext <- .rice_milled_extraction_rate()
  ic <- cbs_dt[["item_cbs_code"]]
  keep <- ic %in% rates[["item_cbs_code"]]
  if (!any(keep)) {
    return(.bran_diag_cereal_empty())
  }
  el <- cbs_dt[["element"]][keep]
  val <- cbs_dt[["value"]][keep]
  val_pos <- data.table::fifelse(is.na(val) | val <= 0, 0, val)
  cer_dt <- data.table::data.table(
    year = cbs_dt[["year"]][keep],
    item_cbs_code = ic[keep],
    food = data.table::fifelse(!is.na(el) & el == "food", val_pos, 0),
    processing = data.table::fifelse(
      !is.na(el) & el == "processing",
      val_pos,
      0
    )
  )
  agg <- cer_dt[,
    lapply(.SD, sum),
    by = c("year", "item_cbs_code"),
    .SDcols = c("food", "processing")
  ]
  data.table::setorderv(agg, c("year", "item_cbs_code"), na.last = TRUE)

  hit <- match(agg[["item_cbs_code"]], rates[["item_cbs_code"]])
  basis <- rates[["cbs_mass_basis"]][hit]
  bf <- rates[["bran_fraction"]][hit]
  fd <- agg[["food"]]
  imp_b <- data.table::fifelse(
    is.na(bf),
    NA_real_,
    data.table::fifelse(basis == "milled_rice", (fd / rice_ext) * bf, fd * bf)
  )

  tibble::new_tibble(
    list(
      year = agg[["year"]],
      item_cbs_code = agg[["item_cbs_code"]],
      item_cbs = rates[["item_cbs"]][hit],
      cbs_mass_basis = basis,
      food = fd,
      processing = agg[["processing"]],
      bran_fraction = bf,
      implied_bran = imp_b,
      source_status = rates[["source_status"]][hit]
    ),
    nrow = nrow(agg)
  )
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

.guard_unique_bran_keys_dt <- function(aff_dt, geo_col) {
  if (nrow(aff_dt) == 0L) {
    return(invisible(TRUE))
  }
  key_cols <- c("year", geo_col, ".ic_int", "element")
  n_dup <- anyDuplicated(aff_dt, by = key_cols)
  if (n_dup > 0L) {
    disp_cols <- c("year", geo_col, "item_cbs_code", "element")
    cli::cli_abort(
      paste0(
        "{.arg cbs} contains duplicate ({.field {disp_cols}}) keys among ",
        "cereal or Brans rows; aggregate before carving cereal bran."
      ),
      class = "whep_error_cereal_bran_duplicate_keys"
    )
  }
  invisible(TRUE)
}

.guard_finite_bran_values_dt <- function(aff_dt) {
  val <- aff_dt[["value"]]
  if (any(is.infinite(val))) {
    n_bad <- sum(is.infinite(val))
    cli::cli_abort(
      paste0(
        "{.arg cbs} contains {n_bad} non-finite {.field value} ",
        "entr{?y/ies} among cereal or Brans rows; replace or remove ",
        "non-finite values before carving cereal bran."
      ),
      class = "whep_error_cereal_bran_input"
    )
  }
  invisible(TRUE)
}

.bran_carve_deltas <- function(aff_dt, geo_col, rates, include_rice_bran) {
  rated <- rates[!is.na(rates$bran_fraction) & rates$bran_fraction > 0, ]
  el <- aff_dt[["element"]]
  val <- aff_dt[["value"]]
  f_mask <- !is.na(el) & el == "food" & is.finite(val) & val > 0
  if (!any(f_mask)) {
    return(list(
      grain_sub = data.table::data.table(),
      bran_add = data.table::data.table()
    ))
  }
  food_rows <- aff_dt[f_mask]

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
      lapply(.SD, sum),
      by = c("year", geo_col),
      .SDcols = ".delta"
    ]
  }
  if (nrow(rice_sub) > 0L) {
    parts[[length(parts) + 1L]] <- rice_sub
  }
  bran_add <- if (length(parts) > 0L) {
    tot <- data.table::rbindlist(parts)[,
      lapply(.SD, sum),
      by = c("year", geo_col),
      .SDcols = ".delta"
    ]
    tot[tot[[".delta"]] > 0]
  } else {
    data.table::data.table()
  }

  list(grain_sub = grain_sub, bran_add = bran_add)
}

.bran_grain_deltas <- function(food_rows, geo_col, grain_rates) {
  if (nrow(food_rows) == 0L || nrow(grain_rates) == 0L) {
    return(data.table::data.table())
  }
  hit <- match(food_rows[[".ic_int"]], grain_rates[["item_cbs_code"]])
  ok <- !is.na(hit)
  if (!any(ok)) {
    return(data.table::data.table())
  }
  sub <- food_rows[ok]
  delta <- sub[["value"]] * grain_rates[["bran_fraction"]][hit[ok]]
  # Keys (year, geo_col, .ic_int, element="food") are already verified unique.
  out <- data.table::data.table(
    year = sub[["year"]],
    .ic_int = sub[[".ic_int"]],
    .delta = delta,
    .food_row = sub[[".row_idx"]]
  )
  data.table::set(out, j = geo_col, value = sub[[geo_col]])
  if ("item_cbs" %in% names(sub)) {
    data.table::set(out, j = "item_cbs", value = sub[["item_cbs"]])
  }
  out
}

.bran_rice_deltas <- function(food_rows, geo_col, rice_rates) {
  if (nrow(food_rows) == 0L || nrow(rice_rates) == 0L) {
    return(data.table::data.table())
  }
  hit <- match(food_rows[[".ic_int"]], rice_rates[["item_cbs_code"]])
  ok <- !is.na(hit)
  if (!any(ok)) {
    return(data.table::data.table())
  }
  rice_ext <- .rice_milled_extraction_rate()
  sub <- food_rows[ok]
  dt <- data.table::data.table(
    year = sub[["year"]],
    .delta = (sub[["value"]] / rice_ext) *
      rice_rates[["bran_fraction"]][hit[ok]]
  )
  data.table::set(dt, j = geo_col, value = sub[[geo_col]])
  dt[, lapply(.SD, sum), by = c("year", geo_col), .SDcols = ".delta"]
}

.bran_apply_deltas_fast <- function(
  cbs,
  aff_dt,
  aff_idx,
  geo_col,
  deltas,
  orig_code_int,
  unit_val
) {
  orig_cols <- names(cbs)
  has_flag <- "fao_flag" %in% orig_cols
  val_vec <- as.double(cbs[["value"]])
  flag_vec <- if (has_flag) cbs[["fao_flag"]] else NULL

  join_keys <- c("year", geo_col, ".ic_int", "element")
  new_blocks <- list()

  if (nrow(deltas$grain_sub) > 0L) {
    gs <- deltas$grain_sub
    f_rows <- gs[[".food_row"]]
    val_vec[f_rows] <- val_vec[f_rows] - gs[[".delta"]]
    if (has_flag) {
      flag_vec[f_rows] <- NA_character_
    }

    proc_aff <- aff_dt[aff_dt[["element"]] == "processing"]
    proc_keys <- data.table::data.table(
      year = gs[["year"]],
      .ic_int = gs[[".ic_int"]],
      element = rep("processing", nrow(gs))
    )
    data.table::set(proc_keys, j = geo_col, value = gs[[geo_col]])

    hit_p <- if (nrow(proc_aff) > 0L) {
      proc_aff[proc_keys, on = join_keys, which = TRUE]
    } else {
      rep(NA_integer_, nrow(gs))
    }
    ex_p <- !is.na(hit_p)
    if (any(ex_p)) {
      p_rows <- proc_aff[[".row_idx"]][hit_p[ex_p]]
      val_vec[p_rows] <- data.table::fcoalesce(val_vec[p_rows], 0) +
        gs[[".delta"]][ex_p]
      if (has_flag) {
        flag_vec[p_rows] <- NA_character_
      }
    }
    if (any(!ex_p)) {
      miss_idx <- which(!ex_p)
      miss_proc <- proc_keys[miss_idx]
      data.table::set(miss_proc, j = ".delta", value = gs[[".delta"]][miss_idx])
      item_lbls <- if ("item_cbs" %in% names(gs)) {
        gs[["item_cbs"]][miss_idx]
      } else {
        NULL
      }
      new_blocks[[length(new_blocks) + 1L]] <- .bran_build_new_rows_fast(
        keys_dt = miss_proc,
        cbs = cbs,
        aff_idx = aff_idx,
        geo_col = geo_col,
        orig_cols = orig_cols,
        item_labels = item_lbls,
        orig_code_int = orig_code_int,
        unit_val = unit_val
      )
    }
  }

  if (nrow(deltas$bran_add) > 0L) {
    ba <- deltas$bran_add
    bran_elems <- c("production", "domestic_supply", "feed")
    n_ba <- nrow(ba)
    exp_keys <- data.table::data.table(
      year = rep(ba[["year"]], times = 3L),
      .ic_int = rep(.cbs_bran_code, n_ba * 3L),
      element = rep(bran_elems, each = n_ba),
      .delta = rep(ba[[".delta"]], times = 3L)
    )
    data.table::set(
      exp_keys,
      j = geo_col,
      value = rep(ba[[geo_col]], times = 3L)
    )

    bran_aff <- aff_dt[aff_dt[[".ic_int"]] == .cbs_bran_code]
    hit_b <- if (nrow(bran_aff) > 0L) {
      bran_aff[exp_keys, on = join_keys, which = TRUE]
    } else {
      rep(NA_integer_, nrow(exp_keys))
    }
    ex_b <- !is.na(hit_b)
    if (any(ex_b)) {
      b_rows <- bran_aff[[".row_idx"]][hit_b[ex_b]]
      val_vec[b_rows] <- data.table::fcoalesce(val_vec[b_rows], 0) +
        exp_keys[[".delta"]][ex_b]
      if (has_flag) {
        flag_vec[b_rows] <- NA_character_
      }
    }
    if (any(!ex_b)) {
      miss_bran <- exp_keys[!ex_b]
      new_blocks[[length(new_blocks) + 1L]] <- .bran_build_new_rows_fast(
        keys_dt = miss_bran,
        cbs = cbs,
        aff_idx = aff_idx,
        geo_col = geo_col,
        orig_cols = orig_cols,
        item_labels = rep("Brans", nrow(miss_bran)),
        orig_code_int = orig_code_int,
        unit_val = unit_val
      )
    }
  }

  if (length(new_blocks) == 0L) {
    out_list <- if (data.table::is.data.table(cbs)) {
      as.list(data.table::copy(cbs))
    } else {
      as.list(cbs)
    }
    out_list[["value"]] <- val_vec
    if (has_flag) {
      out_list[["fao_flag"]] <- flag_vec
    }
    out_list[["method_cereal_bran"]] <- rep("milling_rates", nrow(cbs))
    return(tibble::new_tibble(out_list, nrow = nrow(cbs)))
  }

  out_list <- as.list(cbs)
  out_list[["value"]] <- val_vec
  if (has_flag) {
    out_list[["fao_flag"]] <- flag_vec
  }

  new_dt <- if (length(new_blocks) == 1L) {
    new_blocks[[1L]]
  } else {
    data.table::rbindlist(new_blocks, use.names = TRUE, fill = TRUE)
  }
  n_tot <- nrow(cbs) + nrow(new_dt)
  for (col in orig_cols) {
    out_list[[col]] <- c(out_list[[col]], new_dt[[col]])
  }
  out_list[["method_cereal_bran"]] <- rep("milling_rates", n_tot)
  tibble::new_tibble(out_list, nrow = n_tot)
}

.bran_build_new_rows_fast <- function(
  keys_dt,
  cbs,
  aff_idx,
  geo_col,
  orig_cols,
  item_labels,
  orig_code_int,
  unit_val
) {
  n_new <- nrow(keys_dt)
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
  data.table::set(out, j = geo_col, value = keys_dt[[geo_col]])
  if ("item_cbs" %in% orig_cols) {
    data.table::set(out, j = "item_cbs", value = item_labels)
  }
  if ("source" %in% orig_cols) {
    data.table::set(out, j = "source", value = rep("Bran_milling", n_new))
  }
  if ("fao_flag" %in% orig_cols) {
    data.table::set(out, j = "fao_flag", value = rep(NA_character_, n_new))
  }
  if ("unit" %in% orig_cols) {
    data.table::set(out, j = "unit", value = rep(unit_val, n_new))
  }
  if ("method_cereal_bran" %in% orig_cols) {
    data.table::set(
      out,
      j = "method_cereal_bran",
      value = rep("milling_rates", n_new)
    )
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
    lut_in <- data.table::setDT(lapply(as.list(cbs)[lut_cols], `[`, aff_idx))
    lut <- unique(lut_in, by = c("year", geo_col))
    hit_l <- lut[
      out[, c("year", geo_col), with = FALSE],
      on = c("year", geo_col),
      which = TRUE
    ]
    for (gm in geo_meta) {
      data.table::set(out, j = gm, value = lut[[gm]][hit_l])
    }
  }

  for (col in setdiff(orig_cols, names(out))) {
    init <- vctrs::vec_init(cbs[[col]], n_new)
    data.table::set(
      out,
      j = col,
      value = if (is.list(init)) list(init) else init
    )
  }
  out[, orig_cols, with = FALSE]
}
