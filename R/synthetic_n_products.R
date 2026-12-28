# Product-level synthetic nitrogen fertiliser split, reconciled to national
# FAOSTAT total-N inputs (whep#1314).
#
# Converts FAOSTAT "Fertilizers by Product" (RFB) records into polity x year x
# product nitrogen tonnes using primary-source FAO (2025) nutrient conversion
# factors (inst/extdata/coefs/fertiliser_product_n_content.csv), enforces four
# data-quality and accounting safeguards (regional aggregate guard, intermediate
# feedstock guard, dual-criterion spike filter, exact mass-conserving
# reconciliation to total_n), and maps every nitrogen-bearing product onto
# calculate_manner_nh3()'s synthetic fertiliser vocabulary ("Urea", "AN",
# "CAN", "AS").

#' Build a reconciled product-level synthetic nitrogen fertiliser table.
#'
#' @description
#' Converts product-level synthetic fertiliser statistics (FAOSTAT *Fertilizers
#' by Product*, domain RFB) into tonnes of elemental nitrogen (`t N`) per
#' polity, year, and fertiliser product, reconciled exactly to national
#' synthetic-N totals (`total_n`) so existing `build_n_inputs()` totals remain
#' unchanged. Each output row carries `manner_product` in the synthetic
#' vocabulary of [calculate_manner_nh3()] (`"Urea"`, `"AN"`, `"CAN"`, `"AS"`).
#'
#' @details
#' Four safeguards run in sequence before output:
#'
#' 1. **Aggregates guard.** FAOSTAT regional, global, and intra-trade-excluded
#'    aggregate codes (`area_code >= 5000`, rollups `351` and `420`, FABIO/RoW
#'    buckets `901:906` and `999`, non-integer `area_code`, and any
#'    `Area Code (M49)` carrying a decimal such as `'540.03` for Melanesia
#'    excluding intra-trade, which truncates to New Caledonia `540`) are dropped
#'    and logged *before* polity resolution via [add_polity_code()].
#' 2. **Intermediates guard.** Products marked
#'    `is_intermediate_feedstock = TRUE` in the crosswalk (anhydrous ammonia,
#'    FAOSTAT item `4007`) are kept only when `Agricultural Use` is directly
#'    reported. By default (`allow_intermediate_balance = FALSE`), apparent
#'    consumption (`production + imports - exports`) is never derived for
#'    intermediate feedstocks, preventing industrial transformation into urea or
#'    compound fertilisers (for example ~1.1 Mt N in Trinidad and Tobago) from
#'    being booked as soil application. Finished nitrogen fertilisers
#'    (`is_intermediate_feedstock = FALSE`) fall back to
#'    `max(0, production + imports - exports)` only when `Agricultural Use` is
#'    absent and supply elements exist.
#' 3. **Dual-criterion spike filter.** A directly reported `Agricultural Use`
#'    value is flagged as a data error only when it exceeds *both*
#'    `spike_k * (production + imports)` (when at least one of production or
#'    imports is reported for that polity, product, and year) *and*
#'    `spike_k * median(other_years)` across the other reported
#'    `Agricultural Use` years of the same polity and product (default
#'    `spike_k = 1.5`). Flagged values are logged with their original tonnage
#'    and replaced by the median of the remaining unflagged reported years of
#'    that polity and product. Requiring both criteria catches extreme single-
#'    year reporting errors (such as Panama's 2020 urea `14,729,439 t` against
#'    `25,815 t` in 2021 and `36,975 t` of imports) while preserving stable
#'    series in countries that report little or no domestic production.
#' 4. **Mass-conserving reconciliation.** Product tonnes are multiplied by
#'    `n_content_fraction` from `crosswalk` (default
#'    `whep_coef_table("fertiliser_product_n_content")`, sourced verbatim from
#'    FAO 2025, *FAOSTAT Domain Fertilizers by Nutrient: Methodological note,
#'    release July 2025*, p. 4). Within each `(polity_code, year)` in `total_n`,
#'    valid product N rows are scaled proportionally by
#'    `scale_factor = total_n_t / sum(n_unscaled_t)` so product shares stay
#'    unchanged and `sum(n_t) == total_n_t` within `1e-9`. When `total_n_t > 0`
#'    has no valid product detail, the full `total_n_t` is booked as a single
#'    `"other_synthetic"` row mapped to `manner_product = "AN"` (the
#'    `"AN and other N"` default of Misselbrook et al. 2004, p. 367).
#'
#' Every dropped aggregate, unmapped area, unknown product, skipped intermediate
#' balance, derived apparent balance, flagged spike, scaled row, dropped
#' out-of-scope product-year, and `"other_synthetic"` residual is recorded in
#' the tibble attached as `attr(result, "audit_log")`.
#'
#' @param product_data Data frame of product-level fertiliser records in raw
#'   FAOSTAT RFB column layout (`Area Code`, optional `Area Code (M49)`,
#'   `Item Code`, `Element`, `Year`, optional `Unit`, `Value`) or tidy
#'   snake_case columns (`polity_code` or `area_code`, optional
#'   `area_code_m49`, `product_code` or `item_code`, `element`, `year`,
#'   optional `unit`, `value`). Quantity elements `"Agricultural Use"`,
#'   `"Production"`, `"Import quantity"`, and `"Export quantity"` (or their
#'   snake_case equivalents) are recognised; monetary value elements
#'   (`"Import value"`, `"Export value"`) are ignored.
#' @param total_n Data frame of national synthetic-N totals in tonnes N per
#'   polity and year, either tidy (`polity_code` or `area_code`, `year`, and
#'   `total_n_t`, `synthetic_n_t`, `n_t`, `n_input_t`, `value`, or `Value`) or
#'   raw FAOSTAT RFN layout (`Area Code`, `Element`, `Item`, `Year`, `Value`).
#' @param crosswalk Optional data frame overriding
#'   `whep_coef_table("fertiliser_product_n_content")`. Must contain columns
#'   `product_code`, `product_name`, `manner_product`, `n_content_fraction`,
#'   and `is_intermediate_feedstock`.
#' @param spike_k Positive numeric multiplier for the dual-criterion spike
#'   filter. Defaults to `1.5`.
#' @param allow_intermediate_balance Logical flag. When `FALSE` (default),
#'   apparent consumption (`production + imports - exports`) is never derived
#'   for products with `is_intermediate_feedstock = TRUE`. Set `TRUE` only for
#'   sensitivity checks.
#' @return A tibble keyed by `polity_code`, `year`, and `product_code` with
#'   columns `polity_code`, `year`, `product_code`, `product_name`,
#'   `manner_product`, `n_t`, `product_share`, `n_unscaled_t`, `n_original_t`,
#'   `scale_factor`, `use_source`, `spike_flagged`, and
#'   `reconciliation_status`. Carries an `audit_log` attribute
#'   (`attr(out, "audit_log")`), a tibble logging every filtered, flagged,
#'   derived, scaled, or residual record with its original value and unit.
#' @export
#' @examples
#' product_data <- tibble::tribble(
#'   ~polity_code,    ~year, ~product_code, ~element,           ~value,
#'   "ESP-1800-2025", 2020L, 4001L,         "Agricultural Use", 100000,
#'   "ESP-1800-2025", 2020L, 4003L,         "Agricultural Use",  50000
#' )
#' total_n <- tibble::tribble(
#'   ~polity_code,    ~year, ~total_n_t,
#'   "ESP-1800-2025", 2020L,      70000
#' )
#' build_synthetic_n_products(product_data, total_n)
build_synthetic_n_products <- function(
  product_data,
  total_n,
  crosswalk = NULL,
  spike_k = 1.5,
  allow_intermediate_balance = FALSE
) {
  .snp_validate_args(
    product_data,
    total_n,
    spike_k,
    allow_intermediate_balance
  )
  cw <- .snp_load_crosswalk(crosswalk)
  tot_res <- .snp_prep_total_n(total_n)
  prod_res <- .snp_prep_product_data(product_data, cw)
  if (nrow(tot_res$data) == 0L) {
    out <- whep_carry_access(
      .snp_empty_output(),
      product_data,
      total_n,
      crosswalk,
      cw
    )
    audit_log <- dplyr::bind_rows(
      .snp_empty_audit(),
      tot_res$audit,
      prod_res$audit
    ) |>
      whep_carry_access(product_data, total_n, crosswalk, cw)
    attr(out, "audit_log") <- audit_log
    return(out)
  }
  wide <- .snp_pivot_elements(prod_res$data)
  spiked <- .snp_filter_spikes(wide, spike_k)
  resolved <- .snp_resolve_use(spiked$data, allow_intermediate_balance)
  reconciled <- .snp_reconcile(resolved$data, tot_res$data)
  .snp_check_conservation(reconciled$data, tot_res$data)
  dt_out <- data.table::as.data.table(reconciled$data)
  data.table::setorderv(
    dt_out,
    c("polity_code", "year", "product_code"),
    na.last = TRUE
  )
  out <- tibble::new_tibble(as.list(dt_out), nrow = nrow(dt_out)) |>
    whep_carry_access(product_data, total_n, crosswalk, cw)
  audit_log <- dplyr::bind_rows(
    .snp_empty_audit(),
    tot_res$audit,
    prod_res$audit,
    spiked$audit,
    resolved$audit,
    reconciled$audit
  ) |>
    whep_carry_access(product_data, total_n, crosswalk, cw)
  attr(out, "audit_log") <- audit_log
  out
}

# ---- Private helpers: constants and empty schemas --------------------------

.snp_manner_keys <- function() {
  c("Urea", "AN", "CAN", "AS")
}

.snp_aggregate_area_codes <- function() {
  c(351L, 420L, 901L:906L, 999L)
}

.snp_aggregate_polity_codes <- function() {
  c(
    "RAFR-1850-2025",
    "RASI-1850-2025",
    "REUR-1850-2025",
    "RLAM-1850-2025",
    "RNAM-1850-2025",
    "ROCE-1850-2025",
    "ROW-1850-2025"
  )
}

.snp_empty_output <- function() {
  tibble::tibble(
    polity_code = character(),
    year = integer(),
    product_code = integer(),
    product_name = character(),
    manner_product = character(),
    n_t = double(),
    product_share = double(),
    n_unscaled_t = double(),
    n_original_t = double(),
    scale_factor = double(),
    use_source = character(),
    spike_flagged = logical(),
    reconciliation_status = character()
  )
}

.snp_empty_audit <- function() {
  tibble::tibble(
    stage = character(),
    action = character(),
    area_code = integer(),
    area_code_m49 = character(),
    polity_code = character(),
    year = integer(),
    product_code = integer(),
    element = character(),
    original_value = double(),
    adjusted_value = double(),
    unit = character(),
    scale_factor = double(),
    reason = character()
  )
}

# ---- Private helpers: argument and crosswalk validation --------------------

.snp_validate_args <- function(
  product_data,
  total_n,
  spike_k,
  allow_intermediate_balance
) {
  if (!is.data.frame(product_data)) {
    cli::cli_abort(
      "{.arg product_data} must be a data frame.",
      class = "whep_error_invalid_arg"
    )
  }
  if (!is.data.frame(total_n)) {
    cli::cli_abort(
      "{.arg total_n} must be a data frame.",
      class = "whep_error_invalid_arg"
    )
  }
  if (
    !is.numeric(spike_k) ||
      length(spike_k) != 1L ||
      !is.finite(spike_k) ||
      spike_k <= 0
  ) {
    cli::cli_abort(
      "{.arg spike_k} must be a single finite positive number.",
      class = "whep_error_invalid_arg"
    )
  }
  if (!rlang::is_bool(allow_intermediate_balance)) {
    cli::cli_abort(
      "{.arg allow_intermediate_balance} must be {.val TRUE} or {.val FALSE}.",
      class = "whep_error_invalid_arg"
    )
  }
  invisible(TRUE)
}

.snp_load_crosswalk <- function(crosswalk) {
  cw <- if (is.null(crosswalk)) {
    whep_coef_table("fertiliser_product_n_content")
  } else {
    tibble::as_tibble(crosswalk)
  }
  .snp_validate_crosswalk(cw)
}

.snp_validate_crosswalk <- function(cw) {
  req <- c(
    "product_code",
    "product_name",
    "manner_product",
    "n_content_fraction",
    "is_intermediate_feedstock"
  )
  missing <- setdiff(req, names(cw))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg crosswalk} is missing required column{?s}: {.field {missing}}.",
      class = "whep_error_invalid_crosswalk"
    )
  }
  out <- cw |>
    dplyr::mutate(
      product_code = as.integer(.data$product_code),
      product_name = as.character(.data$product_name),
      manner_product = as.character(.data$manner_product),
      n_content_fraction = as.numeric(.data$n_content_fraction),
      is_intermediate_feedstock = as.logical(.data$is_intermediate_feedstock)
    )
  if (anyNA(out$product_code) || anyDuplicated(out$product_code) > 0L) {
    cli::cli_abort(
      "{.arg crosswalk} must carry unique, non-missing {.field product_code}.",
      class = "whep_error_invalid_crosswalk"
    )
  }
  if (anyNA(out$is_intermediate_feedstock)) {
    cli::cli_abort(
      "{.arg crosswalk} must not have missing {.field is_intermediate_feedstock}.",
      class = "whep_error_invalid_crosswalk"
    )
  }
  frac <- out$n_content_fraction[!is.na(out$n_content_fraction)]
  if (
    any(is.nan(out$n_content_fraction)) ||
      any(!is.finite(frac) | frac < 0 | frac > 1)
  ) {
    cli::cli_abort(
      "{.arg crosswalk} {.field n_content_fraction} must lie in [0, 1].",
      class = "whep_error_invalid_crosswalk"
    )
  }
  pos <- out[!is.na(out$n_content_fraction) & out$n_content_fraction > 0, ]
  bad_manner <- setdiff(unique(pos$manner_product), .snp_manner_keys())
  if (length(bad_manner) > 0L) {
    cli::cli_abort(
      c(
        "Unsupported {.field manner_product} in {.arg crosswalk}: {.val {bad_manner}}.",
        i = "Expected one of {.val {(.snp_manner_keys())}}."
      ),
      class = "whep_error_invalid_crosswalk"
    )
  }
  out
}

# ---- Private helpers: Boundary 1 column normalisation ----------------------

.snp_find_col <- function(df, candidates, required = FALSE, label = NULL) {
  hit <- intersect(candidates, names(df))
  if (length(hit) > 0L) {
    return(hit[[1L]])
  }
  if (required) {
    nm <- label %||% paste(candidates, collapse = " / ")
    cli::cli_abort(
      "Input table is missing required column {.field {nm}}.",
      class = "whep_error_missing_column"
    )
  }
  NULL
}

.snp_check_tonnes <- function(df, unit_col, arg_name) {
  if (is.null(unit_col) || nrow(df) == 0L) {
    return(invisible(TRUE))
  }
  units <- unique(stringr::str_to_lower(stringr::str_trim(
    as.character(df[[unit_col]])
  )))
  units <- units[!is.na(units) & nzchar(units)]
  bad <- setdiff(units, c("t", "tonnes", "tonne"))
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "{.arg {arg_name}} contains non-tonne unit{?s}: {.val {bad}}.",
        i = "Expected tonnes ({.val t}, {.val tonne}, or {.val tonnes})."
      ),
      class = "whep_error_invalid_unit"
    )
  }
  invisible(TRUE)
}

.snp_parse_area_code <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is.numeric(x)) {
    return(as.numeric(x))
  }
  raw <- stringr::str_trim(as.character(x))
  raw[!nzchar(raw)] <- NA_character_
  parsed <- suppressWarnings(as.numeric(raw))
  bad <- unique(raw[is.na(parsed) & !is.na(raw)])
  if (length(bad) > 0L) {
    cli::cli_abort(
      "Could not parse numeric {.field area_code} value{?s}: {.val {bad}}.",
      class = "whep_error_invalid_arg"
    )
  }
  parsed
}

# ---- Private helpers: Guard 1 (aggregates) and polity resolution -----------

.snp_drop_aggregates <- function(df, unit_label = "t product") {
  if (nrow(df) == 0L) {
    return(list(data = df, audit = .snp_empty_audit()))
  }
  ac <- df$area_code_num
  m49 <- df$area_code_m49
  pc <- df$polity_code
  m49_clean <- stringr::str_trim(stringr::str_remove(m49, "^'"))
  is_agg_ac <- !is.na(ac) &
    (ac >= 5000 |
      ac != trunc(ac) |
      ac %in% .snp_aggregate_area_codes())
  is_dec_m49 <- !is.na(m49_clean) & stringr::str_detect(m49_clean, "\\.")
  is_agg_pc <- !is.na(pc) & pc %in% .snp_aggregate_polity_codes()
  is_agg <- is_agg_ac | is_dec_m49 | is_agg_pc
  if (!any(is_agg)) {
    return(list(data = df, audit = .snp_empty_audit()))
  }
  dropped <- df[is_agg, , drop = FALSE]
  reason <- dplyr::case_when(
    is_agg_ac[is_agg] & is_dec_m49[is_agg] ~
      "FAOSTAT aggregate area_code and non-integer M49 code",
    is_dec_m49[is_agg] ~ "non-integer M49 aggregate code",
    is_agg_ac[is_agg] ~ "FAOSTAT aggregate or rollup area_code",
    .default = "aggregate polity_code bucket"
  )
  audit <- tibble::tibble(
    stage = "aggregates",
    action = "dropped_aggregate",
    area_code = suppressWarnings(as.integer(dropped$area_code_num)),
    area_code_m49 = dropped$area_code_m49,
    polity_code = NA_character_,
    year = dropped$year,
    product_code = dropped$product_code,
    element = dropped$element,
    original_value = dropped$value,
    adjusted_value = NA_real_,
    unit = unit_label,
    scale_factor = NA_real_,
    reason = reason
  )
  list(data = df[!is_agg, , drop = FALSE], audit = audit)
}

.snp_resolve_polities <- function(df, unit_label = "t product") {
  if (nrow(df) == 0L) {
    return(list(data = df, audit = .snp_empty_audit()))
  }
  needs_map <- is.na(df$polity_code) & !is.na(df$area_code_num)
  if (any(needs_map)) {
    keys <- df[needs_map, , drop = FALSE] |>
      dplyr::transmute(
        area_code = as.integer(.data$area_code_num),
        year = .data$year
      ) |>
      dplyr::distinct() |>
      add_polity_code(code_column = "area_code", year_column = "year") |>
      dplyr::select("area_code", "year", .resolved_polity = "polity_code")
    df <- df |>
      dplyr::mutate(.area_int = as.integer(.data$area_code_num)) |>
      dplyr::left_join(
        keys,
        by = c(".area_int" = "area_code", "year" = "year"),
        relationship = "many-to-one"
      ) |>
      dplyr::mutate(
        polity_code = dplyr::coalesce(
          .data$polity_code,
          .data$.resolved_polity
        )
      ) |>
      dplyr::select(-".area_int", -".resolved_polity")
  }
  unmapped <- is.na(df$polity_code)
  if (!any(unmapped)) {
    return(list(data = df, audit = .snp_empty_audit()))
  }
  dropped <- df[unmapped, , drop = FALSE]
  audit <- tibble::tibble(
    stage = "polity_resolution",
    action = "dropped_unmapped_area",
    area_code = suppressWarnings(as.integer(dropped$area_code_num)),
    area_code_m49 = dropped$area_code_m49,
    polity_code = NA_character_,
    year = dropped$year,
    product_code = dropped$product_code,
    element = dropped$element,
    original_value = dropped$value,
    adjusted_value = NA_real_,
    unit = unit_label,
    scale_factor = NA_real_,
    reason = "area_code did not resolve to a WHEP polity_code"
  )
  list(data = df[!unmapped, , drop = FALSE], audit = audit)
}

# ---- Private helpers: total_n preparation ----------------------------------

.snp_prep_total_n <- function(total_n) {
  tbl <- tibble::as_tibble(total_n)
  elem_col <- .snp_find_col(tbl, c("Element", "element"))
  if (!is.null(elem_col) && nrow(tbl) > 0L) {
    tbl <- dplyr::filter(
      tbl,
      stringr::str_to_lower(as.character(.data[[elem_col]])) %in%
        c("agricultural use", "agricultural_use")
    )
  }
  item_col <- .snp_find_col(tbl, c("Item", "item"))
  if (!is.null(item_col) && nrow(tbl) > 0L) {
    tbl <- dplyr::filter(
      tbl,
      .data[[item_col]] == "Nutrient nitrogen N (total)"
    )
  }
  unit_col <- .snp_find_col(tbl, c("Unit", "unit"))
  .snp_check_tonnes(tbl, unit_col, "total_n")
  val_col <- .snp_find_col(
    tbl,
    c("total_n_t", "synthetic_n_t", "n_t", "n_input_t", "value", "Value"),
    required = TRUE,
    label = "total_n_t"
  )
  yr_col <- .snp_find_col(
    tbl,
    c("year", "Year"),
    required = TRUE,
    label = "year"
  )
  pc_col <- .snp_find_col(tbl, c("polity_code"))
  ac_col <- .snp_find_col(tbl, c("area_code", "Area Code"))
  m49_col <- .snp_find_col(tbl, c("area_code_m49", "Area Code (M49)", "m49"))
  if (is.null(pc_col) && is.null(ac_col)) {
    cli::cli_abort(
      "{.arg total_n} must carry {.field polity_code} or {.field area_code}.",
      class = "whep_error_missing_column"
    )
  }
  n_rows <- nrow(tbl)
  norm <- tibble::tibble(
    polity_code = if (!is.null(pc_col)) {
      as.character(tbl[[pc_col]])
    } else {
      rep(NA_character_, n_rows)
    },
    area_code_num = if (!is.null(ac_col)) {
      .snp_parse_area_code(tbl[[ac_col]])
    } else {
      rep(NA_real_, n_rows)
    },
    area_code_m49 = if (!is.null(m49_col)) {
      as.character(tbl[[m49_col]])
    } else {
      rep(NA_character_, n_rows)
    },
    year = as.integer(tbl[[yr_col]]),
    product_code = rep(NA_integer_, n_rows),
    element = rep("total_n", n_rows),
    value = as.numeric(tbl[[val_col]])
  ) |>
    dplyr::filter(!is.na(.data$year), !is.na(.data$value))
  if (any(!is.finite(norm$value) | norm$value < 0)) {
    cli::cli_abort(
      "{.arg total_n} values must be finite and non-negative.",
      class = "whep_error_negative_value"
    )
  }
  agg_res <- .snp_drop_aggregates(norm, unit_label = "t N")
  pol_res <- .snp_resolve_polities(agg_res$data, unit_label = "t N")
  clean <- tibble::new_tibble(
    list(
      polity_code = pol_res$data$polity_code,
      year = pol_res$data$year,
      total_n_t = pol_res$data$value
    ),
    nrow = nrow(pol_res$data)
  )
  if (nrow(clean) > 0L) {
    dt_dup <- data.table::data.table(
      polity_code = clean$polity_code,
      year = clean$year
    )
    if (anyDuplicated(dt_dup, by = c("polity_code", "year")) > 0L) {
      n_dups <- nrow(unique(
        dt_dup[duplicated(dt_dup, by = c("polity_code", "year"))]
      ))
      cli::cli_abort(
        "{.arg total_n} has duplicate (polity_code, year) rows ({n_dups} key{?s}).",
        class = "whep_error_duplicate_total_n"
      )
    }
  }
  list(
    data = clean,
    audit = dplyr::bind_rows(agg_res$audit, pol_res$audit)
  )
}

# ---- Private helpers: product_data preparation and crosswalk join ----------

.snp_normalize_element <- function(x) {
  raw <- stringr::str_to_lower(stringr::str_trim(as.character(x)))
  out <- dplyr::case_when(
    is.na(raw) ~ NA_character_,
    raw %in% c("agricultural use", "agricultural_use") ~ "agricultural_use",
    raw == "production" ~ "production",
    raw %in% c("import quantity", "import_quantity", "imports") ~ "imports",
    raw %in% c("export quantity", "export_quantity", "exports") ~ "exports",
    raw %in% c("import value", "import_value", "export value", "export_value") ~
      NA_character_,
    .default = "__unknown__"
  )
  bad <- unique(x[!is.na(out) & out == "__unknown__"])
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Unrecognised {.field element} value{?s} in {.arg product_data}: {.val {bad}}.",
        i = paste0(
          "Expected Agricultural Use, Production, Import quantity, ",
          "or Export quantity."
        )
      ),
      class = "whep_error_invalid_arg"
    )
  }
  out
}

.snp_prep_product_data <- function(product_data, cw) {
  tbl <- tibble::as_tibble(product_data)
  pc_col <- .snp_find_col(tbl, c("polity_code"))
  ac_col <- .snp_find_col(tbl, c("area_code", "Area Code"))
  m49_col <- .snp_find_col(tbl, c("area_code_m49", "Area Code (M49)", "m49"))
  if (is.null(pc_col) && is.null(ac_col)) {
    cli::cli_abort(
      "{.arg product_data} must carry {.field polity_code} or {.field area_code}.",
      class = "whep_error_missing_column"
    )
  }
  prod_col <- .snp_find_col(
    tbl,
    c("product_code", "Item Code", "item_code"),
    required = TRUE,
    label = "product_code"
  )
  elem_col <- .snp_find_col(
    tbl,
    c("element", "Element"),
    required = TRUE,
    label = "element"
  )
  yr_col <- .snp_find_col(
    tbl,
    c("year", "Year"),
    required = TRUE,
    label = "year"
  )
  val_col <- .snp_find_col(
    tbl,
    c("value", "Value"),
    required = TRUE,
    label = "value"
  )
  unit_col <- .snp_find_col(tbl, c("unit", "Unit"))
  n_rows <- nrow(tbl)
  norm <- tibble::tibble(
    polity_code = if (!is.null(pc_col)) {
      as.character(tbl[[pc_col]])
    } else {
      rep(NA_character_, n_rows)
    },
    area_code_num = if (!is.null(ac_col)) {
      .snp_parse_area_code(tbl[[ac_col]])
    } else {
      rep(NA_real_, n_rows)
    },
    area_code_m49 = if (!is.null(m49_col)) {
      as.character(tbl[[m49_col]])
    } else {
      rep(NA_character_, n_rows)
    },
    year = as.integer(tbl[[yr_col]]),
    product_code = as.integer(tbl[[prod_col]]),
    element = .snp_normalize_element(tbl[[elem_col]]),
    unit = if (!is.null(unit_col)) {
      as.character(tbl[[unit_col]])
    } else {
      rep(NA_character_, n_rows)
    },
    value = as.numeric(tbl[[val_col]])
  ) |>
    dplyr::filter(
      !is.na(.data$element),
      !is.na(.data$year),
      !is.na(.data$value)
    )
  .snp_check_tonnes(norm, "unit", "product_data")
  if (any(!is.finite(norm$value) | norm$value < 0)) {
    cli::cli_abort(
      "{.arg product_data} quantities must be finite and non-negative.",
      class = "whep_error_negative_value"
    )
  }
  agg_res <- .snp_drop_aggregates(norm, unit_label = "t product")
  pol_res <- .snp_resolve_polities(agg_res$data, unit_label = "t product")
  cw_res <- .snp_attach_crosswalk(pol_res$data, cw)
  list(
    data = cw_res$data,
    audit = dplyr::bind_rows(agg_res$audit, pol_res$audit, cw_res$audit)
  )
}

.snp_attach_crosswalk <- function(df, cw) {
  if (nrow(df) == 0L) {
    empty <- tibble::tibble(
      polity_code = character(),
      year = integer(),
      product_code = integer(),
      product_name = character(),
      manner_product = character(),
      n_content_fraction = double(),
      is_intermediate_feedstock = logical(),
      element = character(),
      value = double()
    )
    return(list(data = empty, audit = .snp_empty_audit()))
  }
  known <- df$product_code %in% cw$product_code
  audit <- .snp_empty_audit()
  if (any(!known)) {
    dropped <- df[!known, , drop = FALSE]
    codes <- sort(unique(dropped$product_code), na.last = TRUE)
    cli::cli_warn(
      "Dropping {length(codes)} unknown fertiliser {.field product_code}{?s} absent from crosswalk: {.val {codes}}.",
      class = "whep_warn_unknown_fertiliser_product"
    )
    audit <- tibble::tibble(
      stage = "crosswalk",
      action = "dropped_unknown_product",
      area_code = suppressWarnings(as.integer(dropped$area_code_num)),
      area_code_m49 = dropped$area_code_m49,
      polity_code = dropped$polity_code,
      year = dropped$year,
      product_code = dropped$product_code,
      element = dropped$element,
      original_value = dropped$value,
      adjusted_value = NA_real_,
      unit = "t product",
      scale_factor = NA_real_,
      reason = "product_code absent from fertiliser N-content crosswalk"
    )
  }
  kept <- df[known, , drop = FALSE]
  cw_idx <- match(kept$product_code, cw$product_code)
  frac <- cw$n_content_fraction[cw_idx]
  pos <- !is.na(frac) & frac > 0
  cw_pos <- cw_idx[pos]
  joined <- tibble::new_tibble(
    list(
      polity_code = kept$polity_code[pos],
      year = kept$year[pos],
      product_code = kept$product_code[pos],
      product_name = cw$product_name[cw_pos],
      manner_product = cw$manner_product[cw_pos],
      n_content_fraction = frac[pos],
      is_intermediate_feedstock = cw$is_intermediate_feedstock[cw_pos],
      element = kept$element[pos],
      value = kept$value[pos]
    ),
    nrow = sum(pos)
  )
  list(data = joined, audit = audit)
}

# ---- Private helpers: wide element view ------------------------------------

.snp_pivot_elements <- function(df) {
  proto <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    product_code = integer(),
    product_name = character(),
    manner_product = character(),
    n_content_fraction = double(),
    is_intermediate_feedstock = logical(),
    agricultural_use = double(),
    production = double(),
    imports = double(),
    exports = double()
  )
  if (nrow(df) == 0L) {
    return(proto)
  }
  meta_idx <- !duplicated(df$product_code)
  meta_code <- df$product_code[meta_idx]
  val <- df$value
  val[is.na(val)] <- 0
  dt <- data.table::data.table(
    polity_code = df$polity_code,
    year = df$year,
    product_code = df$product_code,
    element = df$element,
    value = val
  )
  by_el <- c("polity_code", "year", "product_code", "element")
  agg <- dt[, lapply(.SD, sum), .SDcols = "value", by = by_el]
  key_cols <- c("polity_code", "year", "product_code")
  keys <- unique(agg[, key_cols, with = FALSE])
  data.table::setorderv(keys, key_cols)
  n_out <- nrow(keys)
  k_idx <- keys[agg, on = key_cols, which = TRUE]
  el_names <- c("agricultural_use", "production", "imports", "exports")
  el_vecs <- rlang::set_names(
    lapply(el_names, \(el) {
      v <- rep(NA_real_, n_out)
      m <- agg$element == el
      if (any(m)) {
        v[k_idx[m]] <- agg$value[m]
      }
      v
    }),
    el_names
  )
  m_idx <- match(keys$product_code, meta_code)
  tibble::new_tibble(
    c(
      list(
        polity_code = keys$polity_code,
        year = keys$year,
        product_code = keys$product_code,
        product_name = df$product_name[meta_idx][m_idx],
        manner_product = df$manner_product[meta_idx][m_idx],
        n_content_fraction = df$n_content_fraction[meta_idx][m_idx],
        is_intermediate_feedstock = df$is_intermediate_feedstock[meta_idx][
          m_idx
        ]
      ),
      el_vecs
    ),
    nrow = n_out
  )
}

# ---- Private helpers: Guard 3 (dual-criterion spike filter) ----------------

.snp_leave_one_out_med <- function(x) {
  n <- length(x)
  out <- rep(NA_real_, n)
  valid <- which(!is.na(x))
  m <- length(valid)
  if (m < 2L) {
    return(out)
  }
  vals <- x[valid]
  ord <- order(vals)
  s <- vals[ord]
  h <- m %/% 2L
  med_sorted <- if (m %% 2L == 0L) {
    c(rep(s[h + 1L], h), rep(s[h], h))
  } else {
    c(
      rep((s[h + 1L] + s[h + 2L]) / 2, h),
      (s[h] + s[h + 2L]) / 2,
      rep((s[h] + s[h + 1L]) / 2, h)
    )
  }
  out[valid[ord]] <- med_sorted
  out
}

.snp_clean_median <- function(ag_use, flagged) {
  clean_vals <- ag_use[!is.na(ag_use) & !flagged]
  if (length(clean_vals) == 0L) {
    return(NA_real_)
  }
  stats::median(clean_vals)
}

.snp_filter_spikes <- function(wide, spike_k) {
  n <- nrow(wide)
  if (n == 0L) {
    out <- wide
    out$spike_flagged <- logical()
    out$original_ag_use <- double()
    out$replacement_use <- double()
    return(list(data = out, audit = .snp_empty_audit()))
  }
  ag_use <- wide$agricultural_use
  supply_rep <- !is.na(wide$production) | !is.na(wide$imports)
  supply <- data.table::fifelse(
    supply_rep,
    data.table::fcoalesce(wide$production, 0) +
      data.table::fcoalesce(wide$imports, 0),
    NA_real_
  )
  grp <- data.table::frankv(
    list(wide$polity_code, wide$product_code),
    ties.method = "dense"
  )
  idx_list <- split(seq_len(n), grp)
  med_list <- lapply(idx_list, \(idx) .snp_leave_one_out_med(ag_use[idx]))
  other_med <- numeric(n)
  other_med[unlist(idx_list, use.names = FALSE)] <- unlist(
    med_list,
    use.names = FALSE
  )
  flagged <- !is.na(ag_use) &
    supply_rep &
    (ag_use > spike_k * supply) &
    !is.na(other_med) &
    (ag_use > spike_k * other_med)
  replacement_use <- ag_use
  if (any(flagged)) {
    flagged_grps <- unique(grp[flagged])
    rep_idx <- idx_list[as.character(flagged_grps)]
    rep_vals <- lapply(rep_idx, \(idx) {
      f <- flagged[idx]
      cm <- .snp_clean_median(ag_use[idx], f)
      data.table::fifelse(f, cm, ag_use[idx])
    })
    replacement_use[unlist(rep_idx, use.names = FALSE)] <- unlist(
      rep_vals,
      use.names = FALSE
    )
  }
  audit <- if (any(flagged)) {
    fi <- which(flagged)
    tibble::new_tibble(
      list(
        stage = rep("spike_filter", length(fi)),
        action = rep("spike_flagged", length(fi)),
        area_code = rep(NA_integer_, length(fi)),
        area_code_m49 = rep(NA_character_, length(fi)),
        polity_code = wide$polity_code[fi],
        year = wide$year[fi],
        product_code = wide$product_code[fi],
        element = rep("agricultural_use", length(fi)),
        original_value = ag_use[fi],
        adjusted_value = replacement_use[fi],
        unit = rep("t product", length(fi)),
        scale_factor = rep(NA_real_, length(fi)),
        reason = sprintf(
          "exceeded %.2fx supply (%.2f) and %.2fx other-year median (%.2f)",
          spike_k,
          supply[fi],
          spike_k,
          other_med[fi]
        )
      ),
      nrow = length(fi)
    )
  } else {
    .snp_empty_audit()
  }
  out <- wide
  out$spike_flagged <- flagged
  out$original_ag_use <- ag_use
  out$replacement_use <- replacement_use
  list(data = out, audit = audit)
}

# ---- Private helpers: Guard 2 (intermediates + apparent balance) -----------

.snp_resolve_use <- function(df, allow_intermediate_balance) {
  if (nrow(df) == 0L) {
    empty <- tibble::tibble(
      polity_code = character(),
      year = integer(),
      product_code = integer(),
      product_name = character(),
      manner_product = character(),
      n_unscaled_t = double(),
      n_original_t = double(),
      use_source = character(),
      spike_flagged = logical()
    )
    return(list(data = empty, audit = .snp_empty_audit()))
  }
  aug <- df |>
    dplyr::mutate(
      .has_bal = !is.na(.data$production) |
        !is.na(.data$imports) |
        !is.na(.data$exports),
      .apparent = pmax(
        0,
        dplyr::coalesce(.data$production, 0) +
          dplyr::coalesce(.data$imports, 0) -
          dplyr::coalesce(.data$exports, 0)
      ),
      .skip_interm = is.na(.data$agricultural_use) &
        .data$is_intermediate_feedstock &
        !allow_intermediate_balance &
        .data$.has_bal &
        .data$.apparent > 0,
      .use_bal = is.na(.data$agricultural_use) &
        .data$.has_bal &
        .data$.apparent > 0 &
        (!.data$is_intermediate_feedstock | allow_intermediate_balance),
      product_tonnes = dplyr::case_when(
        .data$spike_flagged ~ .data$replacement_use,
        !is.na(.data$agricultural_use) ~ .data$agricultural_use,
        .data$.use_bal ~ .data$.apparent,
        .default = NA_real_
      ),
      use_source = dplyr::case_when(
        .data$spike_flagged ~ "spike_replaced_median",
        !is.na(.data$agricultural_use) ~ "reported",
        .data$.use_bal & .data$is_intermediate_feedstock ~
          "apparent_balance_intermediate",
        .data$.use_bal ~ "apparent_balance",
        .default = NA_character_
      )
    )
  skipped <- dplyr::filter(aug, .data$.skip_interm)
  derived <- dplyr::filter(aug, .data$.use_bal)
  audit_skip <- if (nrow(skipped) > 0L) {
    tibble::tibble(
      stage = "intermediates",
      action = "skipped_intermediate_balance",
      area_code = NA_integer_,
      area_code_m49 = NA_character_,
      polity_code = skipped$polity_code,
      year = skipped$year,
      product_code = skipped$product_code,
      element = "apparent_balance",
      original_value = skipped$.apparent,
      adjusted_value = NA_real_,
      unit = "t product",
      scale_factor = NA_real_,
      reason = "intermediate feedstock excluded from supply-balance derivation"
    )
  } else {
    .snp_empty_audit()
  }
  audit_der <- if (nrow(derived) > 0L) {
    tibble::tibble(
      stage = "intermediates",
      action = dplyr::if_else(
        derived$is_intermediate_feedstock,
        "derived_intermediate_balance",
        "derived_apparent_balance"
      ),
      area_code = NA_integer_,
      area_code_m49 = NA_character_,
      polity_code = derived$polity_code,
      year = derived$year,
      product_code = derived$product_code,
      element = "apparent_balance",
      original_value = derived$.apparent,
      adjusted_value = derived$.apparent,
      unit = "t product",
      scale_factor = NA_real_,
      reason = "derived from production + imports - exports"
    )
  } else {
    .snp_empty_audit()
  }
  out <- aug |>
    dplyr::filter(!is.na(.data$product_tonnes), .data$product_tonnes > 0) |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      year = .data$year,
      product_code = .data$product_code,
      product_name = .data$product_name,
      manner_product = .data$manner_product,
      n_unscaled_t = .data$product_tonnes * .data$n_content_fraction,
      n_original_t = dplyr::if_else(
        !is.na(.data$original_ag_use),
        .data$original_ag_use * .data$n_content_fraction,
        NA_real_
      ),
      use_source = .data$use_source,
      spike_flagged = .data$spike_flagged
    )
  list(data = out, audit = dplyr::bind_rows(audit_skip, audit_der))
}

# ---- Private helpers: Guard 4 (exact mass-conserving reconciliation) -------

.snp_reconcile <- function(product_n, total_n) {
  if (nrow(product_n) == 0L) {
    tot_idx <- integer(0L)
  } else {
    dt_tot <- data.table::data.table(
      polity_code = total_n$polity_code,
      year = total_n$year
    )
    dt_prod <- data.table::data.table(
      polity_code = product_n$polity_code,
      year = product_n$year
    )
    tot_idx <- dt_tot[dt_prod, on = c("polity_code", "year"), which = TRUE]
  }
  in_mask <- !is.na(tot_idx)
  out_of_scope <- product_n[!in_mask, , drop = FALSE]
  audit_oos <- if (nrow(out_of_scope) > 0L) {
    n_oos <- nrow(out_of_scope)
    tibble::new_tibble(
      list(
        stage = rep("reconciliation", n_oos),
        action = rep("dropped_not_in_total_n", n_oos),
        area_code = rep(NA_integer_, n_oos),
        area_code_m49 = rep(NA_character_, n_oos),
        polity_code = out_of_scope$polity_code,
        year = out_of_scope$year,
        product_code = out_of_scope$product_code,
        element = rep("synthetic_n", n_oos),
        original_value = out_of_scope$n_unscaled_t,
        adjusted_value = rep(NA_real_, n_oos),
        unit = rep("t N", n_oos),
        scale_factor = rep(NA_real_, n_oos),
        reason = rep("polity-year absent from total_n target table", n_oos)
      ),
      nrow = n_oos
    )
  } else {
    .snp_empty_audit()
  }
  in_scope <- product_n[in_mask, , drop = FALSE]
  in_scope$total_n_t <- total_n$total_n_t[tot_idx[in_mask]]
  matched_res <- .snp_reconcile_matched(in_scope)
  matched_tot <- logical(nrow(total_n))
  if (any(in_mask)) {
    matched_tot[tot_idx[in_mask]] <- TRUE
  }
  missing_keys <- total_n[!matched_tot, , drop = FALSE]
  residual_res <- .snp_reconcile_residual(
    missing_keys[missing_keys$total_n_t > 0, , drop = FALSE]
  )
  zero_rows <- .snp_reconcile_zero(
    missing_keys[missing_keys$total_n_t == 0, , drop = FALSE]
  )
  data <- dplyr::bind_rows(
    .snp_empty_output(),
    matched_res$data,
    residual_res$data,
    zero_rows
  )
  audit <- dplyr::bind_rows(
    audit_oos,
    matched_res$audit,
    residual_res$audit
  )
  list(data = data, audit = audit)
}

.snp_reconcile_matched <- function(in_scope) {
  n <- nrow(in_scope)
  if (n == 0L) {
    return(list(data = .snp_empty_output(), audit = .snp_empty_audit()))
  }
  tol <- 1e-9
  dt <- data.table::data.table(
    polity_code = in_scope$polity_code,
    year = in_scope$year,
    n_unscaled_t = in_scope$n_unscaled_t
  )
  sums <- dt[,
    lapply(.SD, sum),
    .SDcols = "n_unscaled_t",
    by = c("polity_code", "year")
  ]
  idx <- sums[dt, on = c("polity_code", "year"), which = TRUE]
  sum_n <- sums$n_unscaled_t[idx]
  tot_n <- in_scope$total_n_t
  unscaled <- in_scope$n_unscaled_t
  scale_factor <- tot_n / sum_n
  product_share <- data.table::fifelse(tot_n > 0, unscaled / sum_n, NA_real_)
  n_t <- unscaled * scale_factor
  status <- data.table::fifelse(
    abs(scale_factor - 1) <= tol,
    "exact",
    data.table::fifelse(scale_factor > 1 + tol, "scaled_up", "scaled_down")
  )
  log_idx <- which(status != "exact")
  audit <- if (length(log_idx) > 0L) {
    n_log <- length(log_idx)
    tibble::new_tibble(
      list(
        stage = rep("reconciliation", n_log),
        action = status[log_idx],
        area_code = rep(NA_integer_, n_log),
        area_code_m49 = rep(NA_character_, n_log),
        polity_code = in_scope$polity_code[log_idx],
        year = in_scope$year[log_idx],
        product_code = in_scope$product_code[log_idx],
        element = rep("synthetic_n", n_log),
        original_value = unscaled[log_idx],
        adjusted_value = n_t[log_idx],
        unit = rep("t N", n_log),
        scale_factor = scale_factor[log_idx],
        reason = rep("proportionally reconciled to total_n_t", n_log)
      ),
      nrow = n_log
    )
  } else {
    .snp_empty_audit()
  }
  out <- tibble::new_tibble(
    list(
      polity_code = in_scope$polity_code,
      year = in_scope$year,
      product_code = in_scope$product_code,
      product_name = in_scope$product_name,
      manner_product = in_scope$manner_product,
      n_t = n_t,
      product_share = product_share,
      n_unscaled_t = unscaled,
      n_original_t = in_scope$n_original_t,
      scale_factor = scale_factor,
      use_source = in_scope$use_source,
      spike_flagged = in_scope$spike_flagged,
      reconciliation_status = status
    ),
    nrow = n
  )
  list(data = out, audit = audit)
}

.snp_reconcile_residual <- function(pos_missing) {
  if (nrow(pos_missing) == 0L) {
    return(list(data = .snp_empty_output(), audit = .snp_empty_audit()))
  }
  out <- pos_missing |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      year = .data$year,
      product_code = NA_integer_,
      product_name = "other_synthetic",
      manner_product = "AN",
      n_t = .data$total_n_t,
      product_share = 1,
      n_unscaled_t = 0,
      n_original_t = NA_real_,
      scale_factor = NA_real_,
      use_source = "other_synthetic",
      spike_flagged = FALSE,
      reconciliation_status = "other_synthetic"
    )
  audit <- tibble::tibble(
    stage = "reconciliation",
    action = "residual_other_synthetic",
    area_code = NA_integer_,
    area_code_m49 = NA_character_,
    polity_code = pos_missing$polity_code,
    year = pos_missing$year,
    product_code = NA_integer_,
    element = "synthetic_n",
    original_value = 0,
    adjusted_value = pos_missing$total_n_t,
    unit = "t N",
    scale_factor = NA_real_,
    reason = "no valid product detail for positive total_n_t"
  )
  list(data = out, audit = audit)
}

.snp_reconcile_zero <- function(zero_missing) {
  if (nrow(zero_missing) == 0L) {
    return(.snp_empty_output())
  }
  zero_missing |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      year = .data$year,
      product_code = NA_integer_,
      product_name = "other_synthetic",
      manner_product = "AN",
      n_t = 0,
      product_share = NA_real_,
      n_unscaled_t = 0,
      n_original_t = NA_real_,
      scale_factor = NA_real_,
      use_source = "zero_total",
      spike_flagged = FALSE,
      reconciliation_status = "zero_total"
    )
}

.snp_check_conservation <- function(out, total_n) {
  dt_out <- data.table::data.table(
    polity_code = out$polity_code,
    year = out$year,
    n_t = out$n_t
  )
  sums <- dt_out[,
    lapply(.SD, sum),
    .SDcols = "n_t",
    by = c("polity_code", "year")
  ]
  dt_tot <- data.table::data.table(
    polity_code = total_n$polity_code,
    year = total_n$year,
    total_n_t = total_n$total_n_t
  )
  joined <- data.table::merge.data.table(
    dt_tot,
    sums,
    by = c("polity_code", "year"),
    all = TRUE,
    sort = FALSE
  )
  bad <- is.na(joined$n_t) |
    is.na(joined$total_n_t) |
    abs(joined$n_t - joined$total_n_t) > 1e-9 * pmax(1, joined$total_n_t)
  if (any(bad)) {
    n_bad <- sum(bad)
    cli::cli_abort(
      "Synthetic-N product reconciliation failed mass conservation in {n_bad} polity-year{?s}.",
      class = "whep_error_mass_conservation"
    )
  }
  invisible(TRUE)
}
