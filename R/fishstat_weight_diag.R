# FishStat product-weight vs live-weight trade diagnostic (whep#1617).
#
# Non-mutating, offline diagnostic comparing net product-weight FishStat trade
# (`Q_tpw`) against a live-weight equivalent reference (`Q_tlw` or FAOSTAT FBS
# fish trade) at `(year, polity_code, item_cbs_code, element)` grain. Flags
# unit-basis and weight-basis mismatches (including equal mass-unit labels
# concealing incompatible weight bases), empirical unstandardized ratios,
# implied live-weight understatement, and exposed CBS trade-fill cells.
# Applies no assumed or universal conversion factor and alters no default
# published output (Policy 18).
#
# Verified source definitions (see R/fishstat_candidate.R and whep#1617):
# - FAO FI_Trade_2025.1.0 (`FSJ_UNIT.csv`): `Q_tpw` is tonnes net product
#   weight; `Q_tlw` is tonnes live weight.
#   https://www.fao.org/fishery/static/Data/FI_Trade_2025.1.0.zip
# - FAO SWS Fisheries SUA/FBS methodology ("Standardization to FBS"):
#   processed fish trade is standardized to live-weight equivalents using
#   product-specific technical factors before entering food balances
#   (Taglioni, C., 2020, "Migration of Fishery SUA and FBS compilation into
#   the SWS", FAO ESSD; SWS-Methodology GitHub Pages site retired, HTTP 404).

#' Diagnose product-weight versus live-weight FishStat trade
#'
#' @description
#' Compares net product-weight FishStat trade (`product_trade`, such as `Q_tpw`
#' observations from the legacy `fishstat-trade` pin or a classified raw
#' candidate) against a live-weight equivalent trade reference (`live_trade`,
#' such as `Q_tlw` or FAOSTAT Food Balance Sheet fish trade) on matched
#' `(year, polity_code, item_cbs_code, element)` keys.
#'
#' In FAO FishStat (`FI_Trade_2025.1.0`, `FSJ_UNIT.csv`), `Q_tpw` is reported in
#' tonnes of net product weight whereas `Q_tlw` and FAOSTAT Fisheries Food
#' Balance Sheets report tonnes of live-weight equivalent (see the FAO SWS
#' Fisheries SUA/FBS standardization methodology; Taglioni, 2020). Because both
#' quantities carry mass units (`"tonnes"` or `"1000 t"`), a mass-only unit
#' filter cannot detect a weight-basis mismatch.
#'
#' All live-to-product ratios and implied live-weight understatements are
#' computed empirically from the supplied tables. No conversion factor or
#' universal multiplier is assumed or applied, and no default WHEP pipeline
#' output is changed (`whep#1617`).
#'
#' @param product_trade Data frame or tibble of product-weight FishStat trade
#'   rows. Accepts either canonical WHEP columns (`year`, `polity_code` or
#'   `reporting_polity_code`, `item_cbs_code`, `element`, `value`, plus optional
#'   `unit`, `weight_basis`, `unit_basis`, `source_measure`,
#'   `coverage_status`, `classification_status`) or FishStat candidate Title
#'   Case columns (`Year`, `Polity Code`, `Item Code`, `Element`, `Value`, plus
#'   optional `Unit`, `Weight Basis`, `Source Measure`, `Coverage Status`,
#'   `Classification Status`). When `coverage_status` or
#'   `classification_status` is present, only `"adopted"` and `"classified"`
#'   rows enter the comparison; withheld row counts are recorded in `summary`.
#' @param live_trade Data frame or tibble of live-weight equivalent trade rows
#'   using the same column conventions as `product_trade`. Mass units in
#'   `"tonnes"`, `"1000 t"` / `"1000 tonnes"` / `"kt"`, or `"kg"` are scaled to
#'   tonnes; non-mass units abort. Non-trade balance elements (such as
#'   `"production"` or `"food"`) are ignored so full FBS tables can be passed
#'   directly.
#' @param basis_policy Character scalar controlling how declared or unverified
#'   weight-basis mismatches are handled. One of `"flag"` (default, returns the
#'   full diagnostic with explicit mismatch flags) or `"abort"` (aborts with
#'   class `whep_fishstat_weight_basis_mismatch` whenever weight bases disagree,
#'   mix within an input, or cannot be verified from metadata).
#' @param years Optional integer vector of calendar years to compare. When
#'   `NULL` (default), compares the overlapping years present in both
#'   `product_trade` and `live_trade`.
#' @param items Optional integer vector of `item_cbs_code` values to filter
#'   both tables to (for example `2761:2782` for CBS fish items). When `NULL`
#'   (default), compares all items present in the selected years.
#' @param ratio_bounds Numeric length-2 vector `c(lower, upper)` with
#'   `0 < lower < upper` defining the parity band around `1.0` for empirical
#'   `live_to_product_ratio`. Matched ratios outside `[lower, upper]` set
#'   `flag_unstandardized_ratio = TRUE`. Default `c(0.95, 1.05)`.
#'
#' @return A named list of six tibbles (each preserving restricted-input
#'   provenance from `product_trade` and `live_trade` via
#'   [whep_carry_access()]):
#'   - `basis_check`: One-row audit of raw mass units, declared weight bases,
#'     source measures, `basis_status`, `basis_mismatch`, `basis_unverified`,
#'     and `equal_unit_different_basis`.
#'   - `cells`: One row per `(year, polity_code, item_cbs_code, element)` with
#'     `item_cbs_name`, `product_weight_t`, `live_weight_t`, `cell_status`,
#'     `live_to_product_ratio`, `implied_understatement_t`,
#'     `implied_understatement_share`, `flag_unstandardized_ratio`, and
#'     `exposed_trade_fill`.
#'   - `by_item`: Per-`(item_cbs_code, element)` summary of matched and all-cell
#'     totals, pooled and quantile empirical ratios (`median_cell_ratio`,
#'     `p25_cell_ratio`, `p75_cell_ratio`), share of cells with live weight
#'     exceeding product weight, implied understatement, and exposed trade-fill
#'     tonnage.
#'   - `by_polity`: Per-`polity_code` summary over the comparison year window
#'     reporting both matched-cell totals and all-item pooled totals (canceling
#'     cross-item classification swaps across fish items), implied
#'     understatement, and exposed trade-fill tonnage.
#'   - `by_year`: Annual global rollup of matched and all-cell product-weight
#'     versus live-weight tonnage, pooled ratio, understatement, and exposed
#'     trade-fill tonnage.
#'   - `summary`: One-row headline summary of overlap counts, empirical ratio
#'     distribution, global understatement, exposed trade-fill exposure,
#'     withheld candidate counts, and basis-check flags.
#'
#' @references
#' Taglioni, C. (2020). *Migration of Fishery SUA and FBS compilation into the
#' SWS* (section "Standardization to FBS"). Food and Agriculture Organization of
#' the United Nations (FAO), ESSD Methodological Innovation Team (formerly
#' hosted on FAO `SWS-Methodology` GitHub Pages; now retired).
#'
#' @export
#'
#' @examples
#' prod_tbl <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,  ~unit,    ~weight_basis,
#'   2017L, "PER-1942-2025", 2763L,          "export", 95380,   "tonnes", "net_product_weight",
#'   2017L, "PER-1942-2025", 2764L,          "export", 1253750, "tonnes", "net_product_weight",
#'   2017L, "PER-1942-2025", 2765L,          "export", 36420,   "tonnes", "net_product_weight",
#'   2017L, "PER-1942-2025", 2766L,          "export", 176062,  "tonnes", "net_product_weight"
#' )
#' live_tbl <- tibble::tribble(
#'   ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~unit,    ~weight_basis,
#'   2017L, "PER-1942-2025", 2763L,          "export", 4532,   "1000 t", "live_weight_equivalent",
#'   2017L, "PER-1942-2025", 2764L,          "export", 0,      "1000 t", "live_weight_equivalent",
#'   2017L, "PER-1942-2025", 2765L,          "export", 39,     "1000 t", "live_weight_equivalent",
#'   2017L, "PER-1942-2025", 2766L,          "export", 284,    "1000 t", "live_weight_equivalent"
#' )
#' diag <- diagnose_fishstat_weight_basis(prod_tbl, live_tbl)
#' diag$basis_check[, c("basis_status", "basis_mismatch", "both_mass_units")]
#' diag$summary[, c("pooled_ratio_both", "pooled_ratio_all", "exposed_fill_t")]
diagnose_fishstat_weight_basis <- function(
  product_trade,
  live_trade,
  basis_policy = c("flag", "abort"),
  years = NULL,
  items = NULL,
  ratio_bounds = c(0.95, 1.05)
) {
  policy <- rlang::arg_match(basis_policy)
  years_int <- .fsw_validate_int_vec(years, "years")
  items_int <- .fsw_validate_int_vec(items, "items")
  .fsw_validate_bounds(ratio_bounds)

  prod_norm <- .fsw_normalize_input(product_trade, "product_trade")
  live_norm <- .fsw_normalize_input(live_trade, "live_trade")

  basis_check <- .fsw_check_basis(prod_norm$meta, live_norm$meta)
  if (identical(policy, "abort")) {
    .fsw_abort_basis(basis_check)
  }

  sel_years <- if (is.null(years_int)) {
    sort(intersect(unique(prod_norm$data$year), unique(live_norm$data$year)))
  } else {
    years_int
  }

  prod_sub <- .fsw_filter_scope(prod_norm$data, sel_years, items_int)
  live_sub <- .fsw_filter_scope(live_norm$data, sel_years, items_int)

  if (
    length(sel_years) == 0L || (nrow(prod_sub) == 0L && nrow(live_sub) == 0L)
  ) {
    empty <- .fsw_empty_result(basis_check, prod_norm$held)
    return(.fsw_carry_list(empty, product_trade, live_trade))
  }

  cells <- .fsw_compare_cells(prod_sub, live_sub, ratio_bounds)
  by_item <- .fsw_summarise_by_item(cells, ratio_bounds)
  by_polity <- .fsw_summarise_by_polity(cells, ratio_bounds)
  by_year <- .fsw_summarise_by_year(cells, ratio_bounds)
  summary_tbl <- .fsw_build_summary(
    cells = cells,
    basis_check = basis_check,
    held = prod_norm$held,
    ratio_bounds = ratio_bounds
  )

  res <- list(
    basis_check = basis_check,
    cells = cells,
    by_item = by_item,
    by_polity = by_polity,
    by_year = by_year,
    summary = summary_tbl
  )
  .fsw_carry_list(res, product_trade, live_trade)
}

# -- Boundary validation & normalisation (.fsw_*) -----------------------------

.fsw_validate_int_vec <- function(x, arg) {
  if (is.null(x)) {
    return(NULL)
  }
  bad <- !is.numeric(x) ||
    length(x) == 0L ||
    any(!is.finite(x)) ||
    any(x != floor(x))
  if (bad) {
    cli::cli_abort(
      "{.arg {arg}} must be NULL or a non-empty vector of whole integers.",
      class = "whep_fishstat_weight_invalid_arg"
    )
  }
  sort(unique(as.integer(x)))
}

.fsw_validate_bounds <- function(ratio_bounds) {
  bad <- !is.numeric(ratio_bounds) ||
    length(ratio_bounds) != 2L ||
    any(!is.finite(ratio_bounds)) ||
    ratio_bounds[[1L]] <= 0 ||
    ratio_bounds[[1L]] >= ratio_bounds[[2L]]
  if (bad) {
    cli::cli_abort(
      paste(
        "{.arg ratio_bounds} must be two finite positive numbers",
        "with lower < upper."
      ),
      class = "whep_fishstat_weight_invalid_arg"
    )
  }
  invisible(NULL)
}

.fsw_pick_col <- function(df, candidates) {
  hit <- intersect(candidates, names(df))
  if (length(hit) == 0L) NULL else hit[[1L]]
}

.fsw_normalize_input <- function(df, arg_name) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a data frame or tibble.",
      class = "whep_fishstat_weight_invalid_arg"
    )
  }
  tbl <- tibble::as_tibble(df)

  col_year <- .fsw_pick_col(tbl, c("year", "Year"))
  col_pol <- .fsw_pick_col(
    tbl,
    c("polity_code", "reporting_polity_code", "Polity Code")
  )
  col_item <- .fsw_pick_col(tbl, c("item_cbs_code", "Item Code"))
  col_el <- .fsw_pick_col(tbl, c("element", "Element"))
  col_val <- .fsw_pick_col(tbl, c("value", "Value"))

  missing_req <- c(
    if (is.null(col_year)) "year",
    if (is.null(col_pol)) "polity_code",
    if (is.null(col_item)) "item_cbs_code",
    if (is.null(col_el)) "element",
    if (is.null(col_val)) "value"
  )
  if (length(missing_req) > 0L) {
    cli::cli_abort(
      c(
        "Missing required column{?s} in {.arg {arg_name}}.",
        "x" = "Not found: {.field {missing_req}}."
      ),
      class = "whep_fishstat_weight_missing_cols"
    )
  }

  el_norm <- .fsw_normalize_element(tbl[[col_el]])
  keep_el <- !is.na(el_norm)
  tbl_trade <- tbl[keep_el, , drop = FALSE]
  el_trade <- el_norm[keep_el]

  raw_val <- tbl_trade[[col_val]]
  if (!is.numeric(raw_val) && !all(is.na(raw_val))) {
    cli::cli_abort(
      "{.arg {arg_name}} value column {.field {col_val}} must be numeric.",
      class = "whep_fishstat_weight_invalid_value"
    )
  }
  num_val <- as.numeric(raw_val)
  non_na_val <- num_val[!is.na(num_val)]
  if (
    any(is.nan(num_val)) || any(!is.finite(non_na_val)) || any(non_na_val < 0)
  ) {
    cli::cli_abort(
      paste(
        "{.arg {arg_name}} contains non-finite or negative trade quantities",
        "in {.field {col_val}}."
      ),
      class = "whep_fishstat_weight_invalid_value"
    )
  }

  raw_yr <- tbl_trade[[col_year]]
  if (!is.numeric(raw_yr) && !all(is.na(raw_yr))) {
    cli::cli_abort(
      "{.arg {arg_name}} year column {.field {col_year}} must be numeric.",
      class = "whep_fishstat_weight_invalid_value"
    )
  }
  num_yr <- as.numeric(raw_yr)
  non_na_yr <- num_yr[!is.na(num_yr)]
  if (
    any(is.nan(num_yr)) ||
      any(!is.finite(non_na_yr)) ||
      any(abs(non_na_yr) > .Machine$integer.max) ||
      any(non_na_yr != floor(non_na_yr))
  ) {
    cli::cli_abort(
      paste(
        "{.arg {arg_name}} contains non-finite or non-integer years",
        "in {.field {col_year}}."
      ),
      class = "whep_fishstat_weight_invalid_value"
    )
  }

  unit_info <- .fsw_parse_units(tbl_trade, arg_name)
  meta <- .fsw_extract_basis_meta(tbl_trade, unit_info)

  held <- list(coverage = 0L, classification = 0L)
  keep_cov <- rep(TRUE, nrow(tbl_trade))
  col_cov <- .fsw_pick_col(tbl_trade, c("coverage_status", "Coverage Status"))
  if (!is.null(col_cov)) {
    cov_v <- as.character(tbl_trade[[col_cov]])
    keep_cov <- !is.na(cov_v) & cov_v == "adopted"
    held$coverage <- as.integer(sum(!keep_cov))
  }

  keep_cls <- rep(TRUE, nrow(tbl_trade))
  col_cls <- .fsw_pick_col(
    tbl_trade,
    c("classification_status", "Classification Status")
  )
  if (!is.null(col_cls)) {
    cls_v <- as.character(tbl_trade[[col_cls]])
    keep_cls <- !is.na(cls_v) & cls_v == "classified"
    held$classification <- as.integer(sum(keep_cov & !keep_cls))
  }

  keep <- keep_cov & keep_cls
  if (!any(keep)) {
    return(list(data = .fsw_empty_norm_data(), meta = meta, held = held))
  }

  yr_raw <- num_yr[keep]
  item_raw <- tbl_trade[[col_item]][keep]
  pol_raw <- as.character(tbl_trade[[col_pol]][keep])
  val_t <- num_val[keep] * unit_info$mult[keep]

  valid_key <- !is.na(yr_raw) &
    !is.na(item_raw) &
    !is.na(pol_raw) &
    nzchar(trimws(pol_raw))
  if (!any(valid_key)) {
    return(list(data = .fsw_empty_norm_data(), meta = meta, held = held))
  }

  norm <- tibble::tibble(
    year = as.integer(yr_raw[valid_key]),
    polity_code = trimws(pol_raw[valid_key]),
    item_cbs_code = as.integer(item_raw[valid_key]),
    element = el_trade[keep][valid_key],
    value_t = val_t[valid_key]
  ) |>
    dplyr::summarise(
      value_t = .fsw_sum_preserve_na(.data$value_t),
      .by = c("year", "polity_code", "item_cbs_code", "element")
    )

  list(data = norm, meta = meta, held = held)
}

.fsw_empty_norm_data <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value_t = numeric()
  )
}

.fsw_sum_preserve_na <- function(x) {
  if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}

.fsw_normalize_element <- function(el) {
  low <- stringr::str_to_lower(stringr::str_trim(as.character(el)))
  dplyr::case_when(
    low %in% c("import", "import quantity", "i") ~ "import",
    low %in% c("export", "export quantity", "e") ~ "export",
    .default = NA_character_
  )
}

.fsw_parse_units <- function(tbl, arg_name) {
  col_unit <- .fsw_pick_col(tbl, c("unit", "Unit"))
  n <- nrow(tbl)
  if (is.null(col_unit)) {
    return(list(
      has_unit = FALSE,
      raw_units = NA_character_,
      norm_units = NA_character_,
      all_mass = FALSE,
      mult = rep(1, n)
    ))
  }
  raw <- stringr::str_trim(as.character(tbl[[col_unit]]))
  low <- stringr::str_to_lower(raw)
  mult <- dplyr::case_when(
    is.na(low) | !nzchar(low) ~ NA_real_,
    low %in% c("t", "tonne", "tonnes", "mt", "metric tonnes") ~ 1,
    low %in%
      c("1000 t", "1000 tonne", "1000 tonnes", "kt", "thousand tonnes") ~ 1000,
    low %in% c("kg", "kilogram", "kilograms") ~ 1e-3,
    .default = -1
  )
  bad <- !is.na(mult) & mult < 0
  if (any(bad)) {
    bad_u <- sort(unique(raw[bad]))
    cli::cli_abort(
      c(
        "Non-mass unit{cli::qty(length(bad_u))}{?s} in {.arg {arg_name}}.",
        "x" = "Unsupported unit{cli::qty(length(bad_u))}{?s}: {.val {bad_u}}.",
        "i" = paste(
          "FishStat weight-basis diagnostics accept mass units",
          "({.val tonnes}, {.val 1000 t}, {.val kg})."
        )
      ),
      class = "whep_fishstat_weight_invalid_unit"
    )
  }
  u_present <- sort(unique(raw[!is.na(raw) & nzchar(raw)]))
  u_low <- sort(unique(low[!is.na(low) & nzchar(low)]))
  if (anyNA(mult)) {
    u_mult <- unique(mult[!is.na(mult)])
    if (length(u_mult) == 0L) {
      mult[is.na(mult)] <- 1
    } else if (length(u_mult) == 1L) {
      mult[is.na(mult)] <- u_mult[[1L]]
    } else {
      cli::cli_abort(
        c(
          paste(
            "Missing {.field unit} mixed with multiple mass scales",
            "in {.arg {arg_name}}."
          ),
          "x" = "Observed units: {.val {u_present}}.",
          "i" = "Supply explicit mass units on every row when mixing scales."
        ),
        class = "whep_fishstat_weight_invalid_unit"
      )
    }
  }
  list(
    has_unit = length(u_present) > 0L,
    raw_units = if (length(u_present) == 0L) {
      NA_character_
    } else {
      paste(u_present, collapse = ", ")
    },
    norm_units = if (length(u_low) == 0L) {
      NA_character_
    } else {
      paste(u_low, collapse = ", ")
    },
    all_mass = length(u_present) > 0L,
    mult = mult
  )
}

.fsw_normalize_basis_token <- function(x) {
  low <- stringr::str_to_lower(stringr::str_trim(as.character(x)))
  dplyr::case_when(
    is.na(low) | !nzchar(low) ~ NA_character_,
    low %in%
      c(
        "net_product_weight",
        "product_weight",
        "q_tpw",
        "tpw",
        "tonnes - net product weight"
      ) ~ "net_product_weight",
    low %in%
      c(
        "live_weight",
        "live_weight_equivalent",
        "q_tlw",
        "tlw",
        "fbs_live_weight",
        "tonnes - live weight"
      ) ~ "live_weight_equivalent",
    .default = low
  )
}

.fsw_extract_basis_meta <- function(tbl, unit_info) {
  basis_cols <- intersect(
    c(
      "weight_basis",
      "Weight Basis",
      "unit_basis",
      "Unit Basis",
      "source_measure",
      "Source Measure"
    ),
    names(tbl)
  )
  meas_col <- .fsw_pick_col(tbl, c("source_measure", "Source Measure"))
  raw_meas <- if (is.null(meas_col)) {
    character()
  } else {
    m <- stringr::str_trim(as.character(tbl[[meas_col]]))
    sort(unique(m[!is.na(m) & nzchar(m)]))
  }

  tokens <- unlist(
    lapply(basis_cols, function(col) .fsw_normalize_basis_token(tbl[[col]])),
    use.names = FALSE
  )
  tokens <- sort(unique(tokens[!is.na(tokens)]))

  declared <- if (length(tokens) == 0L) {
    "unlabelled"
  } else if (length(tokens) == 1L) {
    tokens[[1L]]
  } else {
    "mixed"
  }

  list(
    raw_units = unit_info$raw_units,
    norm_units = unit_info$norm_units,
    all_mass = unit_info$all_mass,
    weight_basis = declared,
    source_measures = if (length(raw_meas) == 0L) {
      NA_character_
    } else {
      paste(raw_meas, collapse = ", ")
    }
  )
}

.fsw_check_basis <- function(p_meta, l_meta) {
  pb <- p_meta$weight_basis
  lb <- l_meta$weight_basis
  known <- c("net_product_weight", "live_weight_equivalent")

  both_mass <- isTRUE(p_meta$all_mass) && isTRUE(l_meta$all_mass)
  same_label <- both_mass &&
    !is.na(p_meta$norm_units) &&
    !is.na(l_meta$norm_units) &&
    identical(p_meta$norm_units, l_meta$norm_units)

  basis_status <- dplyr::case_when(
    pb == "mixed" || lb == "mixed" ~ "mixed_within_input",
    pb == "unlabelled" && lb == "unlabelled" ~ "both_unlabelled",
    pb == "unlabelled" ~ "unlabelled_product_basis",
    lb == "unlabelled" ~ "unlabelled_live_basis",
    pb == "net_product_weight" && lb == "live_weight_equivalent" ~
      "mismatch_declared",
    pb == lb && pb %in% known ~ "same_declared_basis",
    pb == lb ~ "unrecognised_basis",
    .default = "other_declared_mismatch"
  )

  basis_mismatch <- dplyr::case_when(
    basis_status %in%
      c(
        "mismatch_declared",
        "mixed_within_input",
        "other_declared_mismatch"
      ) ~ TRUE,
    basis_status == "same_declared_basis" ~ FALSE,
    .default = NA
  )

  basis_unverified <- basis_status %in%
    c(
      "both_unlabelled",
      "unlabelled_product_basis",
      "unlabelled_live_basis",
      "unrecognised_basis"
    )

  tibble::tibble(
    product_units = p_meta$raw_units,
    live_units = l_meta$raw_units,
    both_mass_units = both_mass,
    same_mass_unit_label = same_label,
    product_weight_basis = pb,
    live_weight_basis = lb,
    product_source_measures = p_meta$source_measures,
    live_source_measures = l_meta$source_measures,
    basis_status = basis_status,
    basis_mismatch = basis_mismatch,
    basis_unverified = basis_unverified,
    equal_unit_different_basis = same_label && isTRUE(basis_mismatch)
  )
}

.fsw_abort_basis <- function(basis_check) {
  if (
    isTRUE(basis_check$basis_mismatch) || isTRUE(basis_check$basis_unverified)
  ) {
    cli::cli_abort(
      c(
        "Incompatible or unverified weight basis between trade tables.",
        "x" = paste0(
          "Status {.val {basis_check$basis_status}}: ",
          "product_trade = {.val {basis_check$product_weight_basis}} ",
          "(units: {.val {basis_check$product_units}}), ",
          "live_trade = {.val {basis_check$live_weight_basis}} ",
          "(units: {.val {basis_check$live_units}})."
        ),
        "i" = paste(
          "Equal mass units do not imply compatible weight bases;",
          "standardize product weights before joining or use",
          "{.code basis_policy = \"flag\"} to inspect the divergence."
        )
      ),
      class = "whep_fishstat_weight_basis_mismatch"
    )
  }
  invisible(NULL)
}

.fsw_filter_scope <- function(df, sel_years, items_int) {
  out <- dplyr::filter(df, .data$year %in% sel_years)
  if (!is.null(items_int)) {
    out <- dplyr::filter(out, .data$item_cbs_code %in% items_int)
  }
  out
}

# -- Cell comparison & rollups ------------------------------------------------

.fsw_item_names_lut <- function() {
  whep::items_cbs |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      item_cbs_name = as.character(.data$item_cbs_name)
    ) |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE)
}

.fsw_compare_cells <- function(prod_sub, live_sub, ratio_bounds) {
  lo <- ratio_bounds[[1L]]
  hi <- ratio_bounds[[2L]]

  p_tbl <- dplyr::rename(prod_sub, product_weight_t = "value_t")
  l_tbl <- dplyr::rename(live_sub, live_weight_t = "value_t")

  dplyr::full_join(
    p_tbl,
    l_tbl,
    by = c("year", "polity_code", "item_cbs_code", "element"),
    relationship = "one-to-one"
  ) |>
    dplyr::left_join(
      .fsw_item_names_lut(),
      by = "item_cbs_code",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      cell_status = dplyr::case_when(
        !is.na(.data$product_weight_t) &
          !is.na(.data$live_weight_t) &
          .data$product_weight_t > 0 &
          .data$live_weight_t > 0 ~ "both_positive",
        !is.na(.data$product_weight_t) &
          .data$product_weight_t > 0 &
          !is.na(.data$live_weight_t) &
          .data$live_weight_t == 0 ~ "live_zero_prod_pos",
        !is.na(.data$product_weight_t) &
          .data$product_weight_t > 0 &
          is.na(.data$live_weight_t) ~ "live_missing_prod_pos",
        (is.na(.data$product_weight_t) | .data$product_weight_t == 0) &
          !is.na(.data$live_weight_t) &
          .data$live_weight_t > 0 ~ "prod_absent_live_pos",
        .default = "both_zero_or_na"
      ),
      live_to_product_ratio = dplyr::case_when(
        .data$cell_status == "both_positive" ~
          .data$live_weight_t / .data$product_weight_t,
        .data$cell_status == "live_zero_prod_pos" ~ 0,
        .default = NA_real_
      ),
      implied_understatement_t = dplyr::if_else(
        .data$cell_status == "both_positive",
        .data$live_weight_t - .data$product_weight_t,
        NA_real_
      ),
      implied_understatement_share = dplyr::if_else(
        .data$cell_status == "both_positive",
        (.data$live_weight_t - .data$product_weight_t) / .data$live_weight_t,
        NA_real_
      ),
      flag_unstandardized_ratio = .data$cell_status == "both_positive" &
        (.data$live_to_product_ratio < lo | .data$live_to_product_ratio > hi),
      exposed_trade_fill = .data$cell_status %in%
        c("live_zero_prod_pos", "live_missing_prod_pos")
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "item_cbs_name",
      "element",
      "product_weight_t",
      "live_weight_t",
      "cell_status",
      "live_to_product_ratio",
      "implied_understatement_t",
      "implied_understatement_share",
      "flag_unstandardized_ratio",
      "exposed_trade_fill"
    ) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    )
}

.fsw_safe_ratio <- function(num, den) {
  dplyr::if_else(!is.na(num) & !is.na(den) & den > 0, num / den, NA_real_)
}

.fsw_safe_quantile <- function(x, prob) {
  ok <- x[!is.na(x)]
  if (length(ok) == 0L) {
    NA_real_
  } else {
    as.numeric(stats::quantile(ok, probs = prob, names = FALSE))
  }
}

.fsw_safe_mean_bool <- function(x) {
  ok <- x[!is.na(x)]
  if (length(ok) == 0L) NA_real_ else mean(ok)
}

.fsw_ratio_flagged <- function(ratio, ratio_bounds) {
  !is.na(ratio) & (ratio < ratio_bounds[[1L]] | ratio > ratio_bounds[[2L]])
}

.fsw_summarise_by_item <- function(cells, ratio_bounds) {
  cells |>
    dplyr::summarise(
      n_cells = dplyr::n(),
      n_both_positive = as.integer(sum(.data$cell_status == "both_positive")),
      n_live_zero_prod_pos = as.integer(sum(
        .data$cell_status == "live_zero_prod_pos"
      )),
      n_live_missing_prod_pos = as.integer(sum(
        .data$cell_status == "live_missing_prod_pos"
      )),
      n_prod_absent_live_pos = as.integer(sum(
        .data$cell_status == "prod_absent_live_pos"
      )),
      n_ratio_flagged = as.integer(sum(.data$flag_unstandardized_ratio)),
      product_weight_both_t = sum(
        .data$product_weight_t[.data$cell_status == "both_positive"],
        na.rm = TRUE
      ),
      live_weight_both_t = sum(
        .data$live_weight_t[.data$cell_status == "both_positive"],
        na.rm = TRUE
      ),
      median_cell_ratio = .fsw_safe_quantile(
        .data$live_to_product_ratio[.data$cell_status == "both_positive"],
        0.5
      ),
      p25_cell_ratio = .fsw_safe_quantile(
        .data$live_to_product_ratio[.data$cell_status == "both_positive"],
        0.25
      ),
      p75_cell_ratio = .fsw_safe_quantile(
        .data$live_to_product_ratio[.data$cell_status == "both_positive"],
        0.75
      ),
      share_live_gt_product = .fsw_safe_mean_bool(
        .data$live_weight_t[.data$cell_status == "both_positive"] >
          .data$product_weight_t[.data$cell_status == "both_positive"]
      ),
      product_weight_all_t = sum(.data$product_weight_t, na.rm = TRUE),
      live_weight_all_t = sum(.data$live_weight_t, na.rm = TRUE),
      exposed_fill_t = sum(
        .data$product_weight_t[.data$exposed_trade_fill],
        na.rm = TRUE
      ),
      .by = c("item_cbs_code", "element")
    ) |>
    dplyr::mutate(
      pooled_ratio_both = .fsw_safe_ratio(
        .data$live_weight_both_t,
        .data$product_weight_both_t
      ),
      pooled_ratio_all = .fsw_safe_ratio(
        .data$live_weight_all_t,
        .data$product_weight_all_t
      ),
      implied_understatement_both_t = dplyr::if_else(
        .data$n_both_positive > 0L,
        .data$live_weight_both_t - .data$product_weight_both_t,
        NA_real_
      ),
      understatement_share_both = .fsw_safe_ratio(
        .data$implied_understatement_both_t,
        .data$live_weight_both_t
      ),
      flag_unstandardized_ratio = .fsw_ratio_flagged(
        .data$pooled_ratio_both,
        ratio_bounds
      )
    ) |>
    dplyr::left_join(
      .fsw_item_names_lut(),
      by = "item_cbs_code",
      relationship = "many-to-one"
    ) |>
    dplyr::select(
      "item_cbs_code",
      "item_cbs_name",
      "element",
      "n_cells",
      "n_both_positive",
      "n_live_zero_prod_pos",
      "n_live_missing_prod_pos",
      "n_prod_absent_live_pos",
      "n_ratio_flagged",
      "product_weight_both_t",
      "live_weight_both_t",
      "pooled_ratio_both",
      "median_cell_ratio",
      "p25_cell_ratio",
      "p75_cell_ratio",
      "share_live_gt_product",
      "product_weight_all_t",
      "live_weight_all_t",
      "pooled_ratio_all",
      "implied_understatement_both_t",
      "understatement_share_both",
      "exposed_fill_t",
      "flag_unstandardized_ratio"
    ) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
}

# Reduces matched `(year, polity_code, item_cbs_code, element)` rows across the
# comparison year span per valid-time `polity_code`. Using `vec_group_loc()`
# keeps the year-window rollup explicit without introducing a year-free dplyr
# territorial grouping.
.fsw_summarise_by_polity <- function(cells, ratio_bounds) {
  grp <- vctrs::vec_group_loc(cells$polity_code)
  rows <- lapply(seq_len(nrow(grp)), function(i) {
    idx <- grp$loc[[i]]
    .fsw_one_polity_row(grp$key[[i]], cells[idx, , drop = FALSE], ratio_bounds)
  })
  dplyr::bind_rows(rows) |>
    dplyr::arrange(
      dplyr::desc(abs(dplyr::coalesce(.data$implied_understatement_all_t, 0))),
      dplyr::desc(.data$exposed_fill_t),
      .data$polity_code
    )
}

.fsw_one_polity_row <- function(polity, sub, ratio_bounds) {
  is_both <- sub$cell_status == "both_positive"
  n_both <- as.integer(sum(is_both))
  p_both <- sum(sub$product_weight_t[is_both], na.rm = TRUE)
  l_both <- sum(sub$live_weight_t[is_both], na.rm = TRUE)
  p_all <- sum(sub$product_weight_t, na.rm = TRUE)
  l_all <- sum(sub$live_weight_t, na.rm = TRUE)
  u_both <- if (n_both > 0L) l_both - p_both else NA_real_
  u_all <- if (p_all > 0 && l_all > 0) l_all - p_all else NA_real_
  rat_both <- .fsw_safe_ratio(l_both, p_both)
  rat_all <- .fsw_safe_ratio(l_all, p_all)

  tibble::tibble(
    polity_code = as.character(polity),
    n_years = as.integer(length(unique(sub$year))),
    year_min = as.integer(min(sub$year)),
    year_max = as.integer(max(sub$year)),
    n_cells = as.integer(nrow(sub)),
    n_both_positive = n_both,
    n_ratio_flagged = as.integer(sum(sub$flag_unstandardized_ratio)),
    product_weight_both_t = p_both,
    live_weight_both_t = l_both,
    pooled_ratio_both = rat_both,
    product_weight_all_t = p_all,
    live_weight_all_t = l_all,
    all_items_pooled_ratio = rat_all,
    implied_understatement_both_t = u_both,
    understatement_share_both = .fsw_safe_ratio(u_both, l_both),
    implied_understatement_all_t = u_all,
    understatement_share_all = .fsw_safe_ratio(u_all, l_all),
    exposed_fill_cells = as.integer(sum(sub$exposed_trade_fill)),
    exposed_fill_t = sum(
      sub$product_weight_t[sub$exposed_trade_fill],
      na.rm = TRUE
    ),
    flag_unstandardized_ratio = .fsw_ratio_flagged(rat_all, ratio_bounds)
  )
}

.fsw_summarise_by_year <- function(cells, ratio_bounds) {
  cells |>
    dplyr::summarise(
      n_polities = as.integer(length(unique(.data$polity_code))),
      n_cells = dplyr::n(),
      n_both_positive = as.integer(sum(.data$cell_status == "both_positive")),
      n_ratio_flagged = as.integer(sum(.data$flag_unstandardized_ratio)),
      product_weight_both_t = sum(
        .data$product_weight_t[.data$cell_status == "both_positive"],
        na.rm = TRUE
      ),
      live_weight_both_t = sum(
        .data$live_weight_t[.data$cell_status == "both_positive"],
        na.rm = TRUE
      ),
      product_weight_all_t = sum(.data$product_weight_t, na.rm = TRUE),
      live_weight_all_t = sum(.data$live_weight_t, na.rm = TRUE),
      exposed_fill_cells = as.integer(sum(.data$exposed_trade_fill)),
      exposed_fill_t = sum(
        .data$product_weight_t[.data$exposed_trade_fill],
        na.rm = TRUE
      ),
      .by = "year"
    ) |>
    dplyr::mutate(
      pooled_ratio_both = .fsw_safe_ratio(
        .data$live_weight_both_t,
        .data$product_weight_both_t
      ),
      pooled_ratio_all = .fsw_safe_ratio(
        .data$live_weight_all_t,
        .data$product_weight_all_t
      ),
      implied_understatement_both_t = dplyr::if_else(
        .data$n_both_positive > 0L,
        .data$live_weight_both_t - .data$product_weight_both_t,
        NA_real_
      ),
      understatement_share_both = .fsw_safe_ratio(
        .data$implied_understatement_both_t,
        .data$live_weight_both_t
      ),
      flag_unstandardized_ratio = .fsw_ratio_flagged(
        .data$pooled_ratio_both,
        ratio_bounds
      )
    ) |>
    dplyr::select(
      "year",
      "n_polities",
      "n_cells",
      "n_both_positive",
      "n_ratio_flagged",
      "product_weight_both_t",
      "live_weight_both_t",
      "pooled_ratio_both",
      "product_weight_all_t",
      "live_weight_all_t",
      "pooled_ratio_all",
      "implied_understatement_both_t",
      "understatement_share_both",
      "exposed_fill_cells",
      "exposed_fill_t",
      "flag_unstandardized_ratio"
    ) |>
    dplyr::arrange(.data$year)
}

.fsw_build_summary <- function(cells, basis_check, held, ratio_bounds) {
  is_both <- cells$cell_status == "both_positive"
  n_both <- as.integer(sum(is_both))
  p_both <- sum(cells$product_weight_t[is_both], na.rm = TRUE)
  l_both <- sum(cells$live_weight_t[is_both], na.rm = TRUE)
  p_all <- sum(cells$product_weight_t, na.rm = TRUE)
  l_all <- sum(cells$live_weight_t, na.rm = TRUE)
  u_both <- if (n_both > 0L) l_both - p_both else NA_real_
  u_all <- if (p_all > 0 && l_all > 0) l_all - p_all else NA_real_
  rat_both <- .fsw_safe_ratio(l_both, p_both)
  rat_all <- .fsw_safe_ratio(l_all, p_all)
  yrs <- unique(cells$year)

  tibble::tibble(
    n_overlap_years = as.integer(length(yrs)),
    year_min = if (length(yrs) == 0L) NA_integer_ else as.integer(min(yrs)),
    year_max = if (length(yrs) == 0L) NA_integer_ else as.integer(max(yrs)),
    n_polities = as.integer(length(unique(cells$polity_code))),
    n_items = as.integer(length(unique(cells$item_cbs_code))),
    n_cells = as.integer(nrow(cells)),
    n_both_positive = n_both,
    n_live_zero_prod_pos = as.integer(sum(
      cells$cell_status == "live_zero_prod_pos"
    )),
    n_live_missing_prod_pos = as.integer(sum(
      cells$cell_status == "live_missing_prod_pos"
    )),
    n_prod_absent_live_pos = as.integer(sum(
      cells$cell_status == "prod_absent_live_pos"
    )),
    n_ratio_flagged = as.integer(sum(cells$flag_unstandardized_ratio)),
    share_live_gt_product = .fsw_safe_mean_bool(
      cells$live_weight_t[is_both] > cells$product_weight_t[is_both]
    ),
    product_weight_both_t = p_both,
    live_weight_both_t = l_both,
    pooled_ratio_both = rat_both,
    median_cell_ratio = .fsw_safe_quantile(
      cells$live_to_product_ratio[is_both],
      0.5
    ),
    p25_cell_ratio = .fsw_safe_quantile(
      cells$live_to_product_ratio[is_both],
      0.25
    ),
    p75_cell_ratio = .fsw_safe_quantile(
      cells$live_to_product_ratio[is_both],
      0.75
    ),
    product_weight_all_t = p_all,
    live_weight_all_t = l_all,
    pooled_ratio_all = rat_all,
    implied_understatement_both_t = u_both,
    understatement_share_both = .fsw_safe_ratio(u_both, l_both),
    implied_understatement_all_t = u_all,
    understatement_share_all = .fsw_safe_ratio(u_all, l_all),
    exposed_fill_cells = as.integer(sum(cells$exposed_trade_fill)),
    exposed_fill_t = sum(
      cells$product_weight_t[cells$exposed_trade_fill],
      na.rm = TRUE
    ),
    n_product_held_coverage = as.integer(held$coverage),
    n_product_held_class = as.integer(held$classification),
    basis_status = basis_check$basis_status,
    basis_mismatch = basis_check$basis_mismatch,
    basis_unverified = basis_check$basis_unverified,
    equal_unit_different_basis = basis_check$equal_unit_different_basis,
    flag_unstandardized_ratio = .fsw_ratio_flagged(rat_both, ratio_bounds)
  )
}

# -- Empty constructors & provenance forwarding -------------------------------

.fsw_empty_result <- function(basis_check, held) {
  cells <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    item_cbs_name = character(),
    element = character(),
    product_weight_t = numeric(),
    live_weight_t = numeric(),
    cell_status = character(),
    live_to_product_ratio = numeric(),
    implied_understatement_t = numeric(),
    implied_understatement_share = numeric(),
    flag_unstandardized_ratio = logical(),
    exposed_trade_fill = logical()
  )
  by_item <- tibble::tibble(
    item_cbs_code = integer(),
    item_cbs_name = character(),
    element = character(),
    n_cells = integer(),
    n_both_positive = integer(),
    n_live_zero_prod_pos = integer(),
    n_live_missing_prod_pos = integer(),
    n_prod_absent_live_pos = integer(),
    n_ratio_flagged = integer(),
    product_weight_both_t = numeric(),
    live_weight_both_t = numeric(),
    pooled_ratio_both = numeric(),
    median_cell_ratio = numeric(),
    p25_cell_ratio = numeric(),
    p75_cell_ratio = numeric(),
    share_live_gt_product = numeric(),
    product_weight_all_t = numeric(),
    live_weight_all_t = numeric(),
    pooled_ratio_all = numeric(),
    implied_understatement_both_t = numeric(),
    understatement_share_both = numeric(),
    exposed_fill_t = numeric(),
    flag_unstandardized_ratio = logical()
  )
  by_polity <- tibble::tibble(
    polity_code = character(),
    n_years = integer(),
    year_min = integer(),
    year_max = integer(),
    n_cells = integer(),
    n_both_positive = integer(),
    n_ratio_flagged = integer(),
    product_weight_both_t = numeric(),
    live_weight_both_t = numeric(),
    pooled_ratio_both = numeric(),
    product_weight_all_t = numeric(),
    live_weight_all_t = numeric(),
    all_items_pooled_ratio = numeric(),
    implied_understatement_both_t = numeric(),
    understatement_share_both = numeric(),
    implied_understatement_all_t = numeric(),
    understatement_share_all = numeric(),
    exposed_fill_cells = integer(),
    exposed_fill_t = numeric(),
    flag_unstandardized_ratio = logical()
  )
  by_year <- tibble::tibble(
    year = integer(),
    n_polities = integer(),
    n_cells = integer(),
    n_both_positive = integer(),
    n_ratio_flagged = integer(),
    product_weight_both_t = numeric(),
    live_weight_both_t = numeric(),
    pooled_ratio_both = numeric(),
    product_weight_all_t = numeric(),
    live_weight_all_t = numeric(),
    pooled_ratio_all = numeric(),
    implied_understatement_both_t = numeric(),
    understatement_share_both = numeric(),
    exposed_fill_cells = integer(),
    exposed_fill_t = numeric(),
    flag_unstandardized_ratio = logical()
  )
  summary_tbl <- .fsw_build_summary(
    cells = cells,
    basis_check = basis_check,
    held = held,
    ratio_bounds = c(0.95, 1.05)
  )
  list(
    basis_check = basis_check,
    cells = cells,
    by_item = by_item,
    by_polity = by_polity,
    by_year = by_year,
    summary = summary_tbl
  )
}

.fsw_carry_list <- function(res, product_trade, live_trade) {
  lapply(res, function(tbl) whep_carry_access(tbl, product_trade, live_trade))
}
