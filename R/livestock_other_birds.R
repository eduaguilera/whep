#' Diagnose omitted FAOSTAT "Other birds" (item 1083) livestock gap
#'
#' @description
#' Quantifies the livestock accounting gap documented in `eduaguilera/whep#1939`
#' where FAOSTAT stocks of "Other birds" (item `1083`, pigeons and others) are
#' absent from [animals_codes] and [items_full], while their meat (item `1089`)
#' is carried in [items_prod] and [items_prod_full] and live-bird trade of item
#' `1083` is routed into `"Chickens, broilers"` in
#' `inst/extdata/harmonization/cbs_trade_codes.csv`.
#'
#' This function is pure offline and leaves all live package catalogs unchanged
#' under standing methodological Policy 18 until expert sign-off. It works on
#' native `polity_code` (falling back to `reporting_polity_code` or
#' `(area_code, year)` via [add_polity_code()]), verifies explicit unit columns
#' so `1000 An` or `1000 Head` counts are never misread as single heads, and
#' keeps unsourced mass, excretion, feed, and whole-body nutrient coefficients
#' explicitly `NA` in `coef_gaps` rather than borrowing broiler values.
#'
#' @param stocks_1083 A data frame of FAOSTAT item `1083` ("Other birds")
#'   stocks. Must carry a territorial key (`polity_code`,
#'   `reporting_polity_code`, or `area_code`), numeric `year`, numeric `value`,
#'   and character `unit` (`"1000 An"`, `"1000 Head"`, `"An"`, or `"Head"`).
#'   May have zero rows.
#' @param meat_1089 Optional data frame of FAOSTAT item `1089` ("Meat of
#'   pigeons and other birds n.e.c.") production with the same territorial key
#'   contract plus `year`, `value`, and mass `unit` (`"t"`, `"tonnes"`,
#'   `"1000 tonnes"`, `"kt"`, or `"kg"`). Default `NULL`.
#' @param trade_1083 Optional data frame of live-bird trade for item `1083`
#'   currently routed into `"Chickens, broilers"`, with a territorial key,
#'   `year`, `value`, head-count `unit`, and optional `element` (`"import"`,
#'   `"export"`, `"Import Quantity"`, or `"Export Quantity"`). Default `NULL`.
#' @param broiler_trade Optional data frame of total current
#'   `"Chickens, broilers"` live trade (including routed item `1083`, so
#'   `broiler_trade >= trade_1083`), using the same schema as `trade_1083`.
#'   When both `trade_1083` and `broiler_trade` are supplied, either both or
#'   neither must include `element`. Default `NULL`.
#' @param poultry_stocks Optional data frame of existing WHEP poultry stocks
#'   (chickens, ducks, geese, turkeys; excluding item `1083`), using the same
#'   schema as `stocks_1083`. Default `NULL`.
#'
#' @return A named list of four tibbles:
#'   \describe{
#'     \item{`by_polity_year`}{Per-polity-year table keyed by `(polity_code,
#'       year)` with `stocks_1083_heads`, `poultry_stocks_before_heads`,
#'       `poultry_stocks_after_heads`, `share_1083_of_poultry_heads`,
#'       `meat_1089_tonnes`, `meat_1089_lacks_1083_stocks`,
#'       `trade_1083_heads`, `trade_1083_import_heads`,
#'       `trade_1083_export_heads`, `broiler_trade_before_heads`,
#'       `broiler_trade_import_heads`, `broiler_trade_export_heads`,
#'       `broiler_trade_after_heads`, `share_1083_of_broiler_trade`,
#'       `share_1083_of_broiler_import`, and `share_1083_of_broiler_export`.}
#'     \item{`summary`}{Per-year global totals and shares aggregated across all
#'       polities, including reporting-polity counts and `meat_1089` tonnage
#'       from polities with zero FAOSTAT `1083` stocks.}
#'     \item{`catalog_audit`}{Live inspection of [animals_codes], [items_full],
#'       [items_prod], [items_prod_full], and
#'       `inst/extdata/harmonization/cbs_trade_codes.csv` for items `1083` and
#'       `1089`, flagging omitted stock entries and broiler-trade
#'       contamination.}
#'     \item{`coef_gaps`}{Explicit audit table of required item `1083`
#'       livestock coefficients (live body weight, nitrogen excretion, volatile
#'       solids, dry-matter feed intake, and whole-body nutrients) kept `NA`
#'       with `borrowed_from = NA` until verified primary sources exist.}
#'   }
#' @export
#'
#' @examples
#' stocks <- tibble::tribble(
#'   ~polity_code,    ~year, ~unit,     ~value,
#'   "EGY-1979-2025", 2020L, "1000 An", 12385,
#'   "HKG-1898-2025", 2020L, "1000 An",  6795
#' )
#' poultry <- tibble::tribble(
#'   ~polity_code,    ~year, ~unit,     ~value,
#'   "EGY-1979-2025", 2020L, "1000 An", 262683,
#'   "HKG-1898-2025", 2020L, "1000 An",   4629
#' )
#' meat <- tibble::tribble(
#'   ~polity_code,    ~year, ~unit, ~value,
#'   "EGY-1979-2025", 2020L, "t",   12850,
#'   "MAC-1800-2025", 2020L, "t",      13
#' )
#' diagnose_other_birds_gap(
#'   stocks_1083 = stocks,
#'   meat_1089 = meat,
#'   poultry_stocks = poultry
#' )
diagnose_other_birds_gap <- function(
  stocks_1083,
  meat_1089 = NULL,
  trade_1083 = NULL,
  broiler_trade = NULL,
  poultry_stocks = NULL
) {
  stocks_tbl <- .ob_prep_heads(stocks_1083, "stocks_1083")
  poultry_tbl <- if (!is.null(poultry_stocks)) {
    .ob_prep_heads(poultry_stocks, "poultry_stocks")
  }
  meat_tbl <- if (!is.null(meat_1089)) {
    .ob_prep_mass(meat_1089, "meat_1089")
  }
  trade_prepped <- .ob_prep_trade(trade_1083, broiler_trade)

  flags <- list(
    has_poultry = !is.null(poultry_stocks),
    has_meat = !is.null(meat_1089),
    has_trade_1083 = !is.null(trade_1083),
    has_broiler_trade = !is.null(broiler_trade),
    directed_trade = trade_prepped$directed
  )

  by_polity_year <- .ob_build_panel(
    stocks_tbl = stocks_tbl,
    poultry_tbl = poultry_tbl,
    meat_tbl = meat_tbl,
    trade_1083_tbl = trade_prepped$trade_1083,
    broiler_tbl = trade_prepped$broiler_trade,
    flags = flags
  )

  list(
    by_polity_year = by_polity_year,
    summary = .ob_summarise_panel(by_polity_year, flags),
    catalog_audit = .ob_audit_catalogs(),
    coef_gaps = .ob_coef_gaps()
  )
}

# -- Input validation and unit conversion --------------------------------------

.ob_validate_base_tbl <- function(df, arg_name) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a data frame.",
      class = "whep_error_other_birds_schema"
    )
  }
  req_cols <- c("year", "unit", "value")
  missing_cols <- req_cols[!rlang::has_name(df, req_cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      c(
        "{cli::qty(length(missing_cols))}{.arg {arg_name}} is missing required
         column{?s}: {.field {missing_cols}}.",
        i = "Supply {.field year}, {.field unit}, {.field value}, and a
             territorial key ({.field polity_code},
             {.field reporting_polity_code}, or {.field area_code})."
      ),
      class = "whep_error_other_birds_schema"
    )
  }
  .ob_validate_col_types(df, arg_name)
  .ensure_polity_key(
    tibble::as_tibble(df),
    year_col = "year",
    polity_col = "polity_code",
    area_col = "area_code"
  ) |>
    dplyr::mutate(year = as.integer(.data$year))
}

.ob_validate_col_types <- function(df, arg_name) {
  if (!is.numeric(df$year) || anyNA(df$year) || any(!is.finite(df$year))) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field year} must be finite numeric values
       without {.code NA}.",
      class = "whep_error_other_birds_value"
    )
  }
  if (!is.numeric(df$value)) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field value} must be numeric.",
      class = "whep_error_other_birds_value"
    )
  }
  non_na_val <- df$value[!is.na(df$value)]
  if (any(!is.finite(non_na_val)) || any(non_na_val < 0)) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field value} must be finite and
       non-negative.",
      class = "whep_error_other_birds_value"
    )
  }
  if (!is.character(df$unit)) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field unit} must be a character vector.",
      class = "whep_error_other_birds_unit"
    )
  }
  if (nrow(df) > 0L && (anyNA(df$unit) || any(!nzchar(trimws(df$unit))))) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field unit} must not contain {.code NA} or
       empty strings.",
      class = "whep_error_other_birds_unit"
    )
  }
  invisible(df)
}

.ob_resolve_unit_scale <- function(units_vec, scale_map, arg_name, kind) {
  units_present <- unique(trimws(units_vec))
  unknown <- setdiff(units_present, names(scale_map))
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "{cli::qty(length(unknown))}Unsupported {kind} unit{?s} in
         {.arg {arg_name}}: {.val {unknown}}.",
        i = "Allowed {kind} units are {.val {names(scale_map)}}."
      ),
      class = "whep_error_other_birds_unit"
    )
  }
  if (length(units_present) > 1L) {
    cli::cli_abort(
      c(
        "Mixed {kind} units in {.arg {arg_name}}: {.val {units_present}}.",
        i = "Supply one consistent unit per input table to prevent scale
             errors."
      ),
      class = "whep_error_other_birds_unit"
    )
  }
  unname(scale_map[[units_present]])
}

.ob_convert_head_unit <- function(df, arg_name) {
  if (nrow(df) == 0L) {
    return(dplyr::mutate(df, heads = numeric(0L)))
  }
  scale_map <- c("1000 An" = 1000, "1000 Head" = 1000, "An" = 1, "Head" = 1)
  factor <- .ob_resolve_unit_scale(df$unit, scale_map, arg_name, "head")
  df |>
    dplyr::filter(!is.na(.data$value)) |>
    dplyr::mutate(heads = as.numeric(.data$value) * factor)
}

.ob_convert_mass_unit <- function(df, arg_name) {
  if (nrow(df) == 0L) {
    return(dplyr::mutate(df, tonnes = numeric(0L)))
  }
  scale_map <- c(
    "t" = 1,
    "tonnes" = 1,
    "1000 tonnes" = 1000,
    "kt" = 1000,
    "kg" = 0.001
  )
  factor <- .ob_resolve_unit_scale(df$unit, scale_map, arg_name, "mass")
  df |>
    dplyr::filter(!is.na(.data$value)) |>
    dplyr::mutate(tonnes = as.numeric(.data$value) * factor)
}

.ob_prep_heads <- function(df, arg_name) {
  .ob_validate_base_tbl(df, arg_name) |>
    .ob_convert_head_unit(arg_name) |>
    dplyr::summarise(
      heads = sum(.data$heads),
      .by = c("polity_code", "year")
    )
}

.ob_prep_mass <- function(df, arg_name) {
  .ob_validate_base_tbl(df, arg_name) |>
    .ob_convert_mass_unit(arg_name) |>
    dplyr::summarise(
      tonnes = sum(.data$tonnes),
      .by = c("polity_code", "year")
    )
}

.ob_normalise_trade_el <- function(x, arg_name) {
  if (!is.character(x) || anyNA(x)) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field element} must be a character vector
       without {.code NA}.",
      class = "whep_error_other_birds_element"
    )
  }
  norm <- stringr::str_to_lower(trimws(x))
  el_map <- c(
    "import" = "import",
    "import quantity" = "import",
    "export" = "export",
    "export quantity" = "export"
  )
  mapped <- unname(el_map[norm])
  bad <- unique(x[is.na(mapped)])
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "{cli::qty(length(bad))}Unsupported trade {.field element} value{?s}
         in {.arg {arg_name}}: {.val {bad}}.",
        i = "Allowed elements are {.val import}, {.val export},
             {.val Import Quantity}, and {.val Export Quantity}."
      ),
      class = "whep_error_other_birds_element"
    )
  }
  mapped
}

.ob_prep_single_trade <- function(df, arg_name, directed, prefix) {
  out <- .ob_validate_base_tbl(df, arg_name) |>
    .ob_convert_head_unit(arg_name)
  col_names <- c(
    "polity_code",
    "year",
    paste0(prefix, "_heads"),
    paste0(prefix, "_import_heads"),
    paste0(prefix, "_export_heads")
  )

  if (!directed) {
    agg <- out |>
      dplyr::summarise(
        total = sum(.data$heads),
        .by = c("polity_code", "year")
      ) |>
      dplyr::mutate(imp = NA_real_, exp = NA_real_)
    names(agg) <- col_names
    return(agg)
  }

  out$element <- .ob_normalise_trade_el(out$element, arg_name)
  if (nrow(out) == 0L) {
    res <- tibble::tibble(
      polity_code = character(0L),
      year = integer(0L),
      total = numeric(0L),
      imp = numeric(0L),
      exp = numeric(0L)
    )
    names(res) <- col_names
    return(res)
  }

  agg <- out |>
    dplyr::summarise(
      imp = sum(.data$heads[.data$element == "import"]),
      exp = sum(.data$heads[.data$element == "export"]),
      .by = c("polity_code", "year")
    ) |>
    dplyr::mutate(total = .data$imp + .data$exp) |>
    dplyr::select("polity_code", "year", "total", "imp", "exp")
  names(agg) <- col_names
  agg
}

.ob_prep_trade <- function(trade_1083, broiler_trade) {
  has_1083_el <- is.data.frame(trade_1083) &&
    rlang::has_name(trade_1083, "element")
  has_broil_el <- is.data.frame(broiler_trade) &&
    rlang::has_name(broiler_trade, "element")

  if (
    is.data.frame(trade_1083) &&
      is.data.frame(broiler_trade) &&
      !identical(has_1083_el, has_broil_el)
  ) {
    cli::cli_abort(
      c(
        "{.arg trade_1083} and {.arg broiler_trade} disagree on whether
         {.field element} is present.",
        i = "Either supply {.field element} in both trade tables or omit it
             from both."
      ),
      class = "whep_error_other_birds_schema"
    )
  }

  directed <- has_1083_el || has_broil_el
  t1083 <- if (!is.null(trade_1083)) {
    .ob_prep_single_trade(trade_1083, "trade_1083", directed, "trade_1083")
  }
  tbroil <- if (!is.null(broiler_trade)) {
    .ob_prep_single_trade(
      broiler_trade,
      "broiler_trade",
      directed,
      "broiler_trade"
    )
  }

  list(trade_1083 = t1083, broiler_trade = tbroil, directed = directed)
}

# -- Panel assembly and summary ------------------------------------------------

.ob_safe_share <- function(num, den) {
  dplyr::if_else(!is.na(num) & !is.na(den) & den > 0, num / den, NA_real_)
}

.ob_coalesce_if <- function(x, active) {
  if (active) dplyr::coalesce(x, 0) else NA_real_
}

.ob_sum_if <- function(x, active) {
  if (active) sum(x) else NA_real_
}

.ob_check_trade_bounds <- function(df, directed) {
  tol <- 1e-9
  bad_tot <- any(
    !is.na(df$trade_1083_heads) &
      !is.na(df$broiler_trade_before_heads) &
      df$trade_1083_heads > df$broiler_trade_before_heads + tol
  )
  bad_imp <- directed &&
    any(
      !is.na(df$trade_1083_import_heads) &
        !is.na(df$broiler_trade_import_heads) &
        df$trade_1083_import_heads > df$broiler_trade_import_heads + tol
    )
  bad_exp <- directed &&
    any(
      !is.na(df$trade_1083_export_heads) &
        !is.na(df$broiler_trade_export_heads) &
        df$trade_1083_export_heads > df$broiler_trade_export_heads + tol
    )

  if (bad_tot || bad_imp || bad_exp) {
    cli::cli_abort(
      c(
        "{.arg trade_1083} exceeds {.arg broiler_trade} for one or more
         polity-years.",
        i = "{.arg broiler_trade} must represent total current
             {.val Chickens, broilers} live trade (including routed item
             {.val 1083}) so that {.code broiler_trade >= trade_1083}."
      ),
      class = "whep_error_other_birds_trade_bounds"
    )
  }
  invisible(df)
}

.ob_join_tables <- function(
  stocks_tbl,
  poultry_tbl,
  meat_tbl,
  trade_1083_tbl,
  broiler_tbl,
  flags
) {
  panel <- stocks_tbl |>
    dplyr::rename(stocks_1083_heads = "heads")

  if (flags$has_poultry) {
    panel <- dplyr::full_join(
      panel,
      dplyr::rename(poultry_tbl, poultry_stocks_before_heads = "heads"),
      by = c("polity_code", "year"),
      na_matches = "never"
    )
  } else {
    panel$poultry_stocks_before_heads <- NA_real_
  }

  if (flags$has_meat) {
    panel <- dplyr::full_join(
      panel,
      dplyr::rename(meat_tbl, meat_1089_tonnes = "tonnes"),
      by = c("polity_code", "year"),
      na_matches = "never"
    )
  } else {
    panel$meat_1089_tonnes <- NA_real_
  }

  if (flags$has_trade_1083) {
    panel <- dplyr::full_join(
      panel,
      trade_1083_tbl,
      by = c("polity_code", "year"),
      na_matches = "never"
    )
  } else {
    panel$trade_1083_heads <- NA_real_
    panel$trade_1083_import_heads <- NA_real_
    panel$trade_1083_export_heads <- NA_real_
  }

  if (flags$has_broiler_trade) {
    panel <- dplyr::full_join(
      panel,
      dplyr::rename(
        broiler_tbl,
        broiler_trade_before_heads = "broiler_trade_heads"
      ),
      by = c("polity_code", "year"),
      na_matches = "never"
    )
  } else {
    panel$broiler_trade_before_heads <- NA_real_
    panel$broiler_trade_import_heads <- NA_real_
    panel$broiler_trade_export_heads <- NA_real_
  }

  panel
}

.ob_build_panel <- function(
  stocks_tbl,
  poultry_tbl,
  meat_tbl,
  trade_1083_tbl,
  broiler_tbl,
  flags
) {
  panel <- .ob_join_tables(
    stocks_tbl,
    poultry_tbl,
    meat_tbl,
    trade_1083_tbl,
    broiler_tbl,
    flags
  )
  if (nrow(panel) == 0L) {
    return(.ob_empty_polity_year())
  }

  dir_1083 <- flags$has_trade_1083 && flags$directed_trade
  dir_broil <- flags$has_broiler_trade && flags$directed_trade

  panel <- panel |>
    dplyr::mutate(
      stocks_1083_heads = dplyr::coalesce(.data$stocks_1083_heads, 0),
      poultry_stocks_before_heads = .ob_coalesce_if(
        .data$poultry_stocks_before_heads,
        flags$has_poultry
      ),
      meat_1089_tonnes = .ob_coalesce_if(
        .data$meat_1089_tonnes,
        flags$has_meat
      ),
      trade_1083_heads = .ob_coalesce_if(
        .data$trade_1083_heads,
        flags$has_trade_1083
      ),
      trade_1083_import_heads = .ob_coalesce_if(
        .data$trade_1083_import_heads,
        dir_1083
      ),
      trade_1083_export_heads = .ob_coalesce_if(
        .data$trade_1083_export_heads,
        dir_1083
      ),
      broiler_trade_before_heads = .ob_coalesce_if(
        .data$broiler_trade_before_heads,
        flags$has_broiler_trade
      ),
      broiler_trade_import_heads = .ob_coalesce_if(
        .data$broiler_trade_import_heads,
        dir_broil
      ),
      broiler_trade_export_heads = .ob_coalesce_if(
        .data$broiler_trade_export_heads,
        dir_broil
      )
    )

  .ob_check_trade_bounds(panel, flags$directed_trade)

  panel |>
    dplyr::mutate(
      poultry_stocks_after_heads = .data$poultry_stocks_before_heads +
        .data$stocks_1083_heads,
      share_1083_of_poultry_heads = .ob_safe_share(
        .data$stocks_1083_heads,
        .data$poultry_stocks_after_heads
      ),
      meat_1089_lacks_1083_stocks = if (flags$has_meat) {
        .data$meat_1089_tonnes > 0 & .data$stocks_1083_heads == 0
      } else {
        NA
      },
      broiler_trade_after_heads = pmax(
        0,
        .data$broiler_trade_before_heads - .data$trade_1083_heads
      ),
      share_1083_of_broiler_trade = .ob_safe_share(
        .data$trade_1083_heads,
        .data$broiler_trade_before_heads
      ),
      share_1083_of_broiler_import = .ob_safe_share(
        .data$trade_1083_import_heads,
        .data$broiler_trade_import_heads
      ),
      share_1083_of_broiler_export = .ob_safe_share(
        .data$trade_1083_export_heads,
        .data$broiler_trade_export_heads
      )
    ) |>
    dplyr::arrange(.data$year, .data$polity_code) |>
    dplyr::select(
      "polity_code",
      "year",
      "stocks_1083_heads",
      "poultry_stocks_before_heads",
      "poultry_stocks_after_heads",
      "share_1083_of_poultry_heads",
      "meat_1089_tonnes",
      "meat_1089_lacks_1083_stocks",
      "trade_1083_heads",
      "trade_1083_import_heads",
      "trade_1083_export_heads",
      "broiler_trade_before_heads",
      "broiler_trade_import_heads",
      "broiler_trade_export_heads",
      "broiler_trade_after_heads",
      "share_1083_of_broiler_trade",
      "share_1083_of_broiler_import",
      "share_1083_of_broiler_export"
    )
}

.ob_summarise_panel <- function(panel, flags) {
  if (nrow(panel) == 0L) {
    return(.ob_empty_summary())
  }
  dir_1083 <- flags$has_trade_1083 && flags$directed_trade
  dir_broil <- flags$has_broiler_trade && flags$directed_trade
  both_trade <- flags$has_trade_1083 && flags$has_broiler_trade

  panel |>
    dplyr::summarise(
      n_polities_1083_stocks = as.integer(
        sum(!is.na(.data$polity_code) & .data$stocks_1083_heads > 0)
      ),
      stocks_1083_heads = sum(.data$stocks_1083_heads),
      poultry_stocks_before_heads = .ob_sum_if(
        .data$poultry_stocks_before_heads,
        flags$has_poultry
      ),
      poultry_stocks_after_heads = .ob_sum_if(
        .data$poultry_stocks_after_heads,
        flags$has_poultry
      ),
      n_polities_1089_meat = if (flags$has_meat) {
        as.integer(sum(!is.na(.data$polity_code) & .data$meat_1089_tonnes > 0))
      } else {
        NA_integer_
      },
      meat_1089_no_1083_stocks_t = if (flags$has_meat) {
        sum(.data$meat_1089_tonnes[.data$meat_1089_lacks_1083_stocks])
      } else {
        NA_real_
      },
      meat_1089_tonnes = .ob_sum_if(.data$meat_1089_tonnes, flags$has_meat),
      n_polities_1083_trade = if (flags$has_trade_1083) {
        as.integer(sum(!is.na(.data$polity_code) & .data$trade_1083_heads > 0))
      } else {
        NA_integer_
      },
      trade_1083_heads = .ob_sum_if(
        .data$trade_1083_heads,
        flags$has_trade_1083
      ),
      trade_1083_import_heads = .ob_sum_if(
        .data$trade_1083_import_heads,
        dir_1083
      ),
      trade_1083_export_heads = .ob_sum_if(
        .data$trade_1083_export_heads,
        dir_1083
      ),
      broiler_trade_before_heads = .ob_sum_if(
        .data$broiler_trade_before_heads,
        flags$has_broiler_trade
      ),
      broiler_trade_import_heads = .ob_sum_if(
        .data$broiler_trade_import_heads,
        dir_broil
      ),
      broiler_trade_export_heads = .ob_sum_if(
        .data$broiler_trade_export_heads,
        dir_broil
      ),
      broiler_trade_after_heads = .ob_sum_if(
        .data$broiler_trade_after_heads,
        both_trade
      ),
      .by = "year"
    ) |>
    dplyr::mutate(
      share_1083_of_poultry_heads = .ob_safe_share(
        .data$stocks_1083_heads,
        .data$poultry_stocks_after_heads
      ),
      share_1083_of_broiler_trade = .ob_safe_share(
        .data$trade_1083_heads,
        .data$broiler_trade_before_heads
      ),
      share_1083_of_broiler_import = .ob_safe_share(
        .data$trade_1083_import_heads,
        .data$broiler_trade_import_heads
      ),
      share_1083_of_broiler_export = .ob_safe_share(
        .data$trade_1083_export_heads,
        .data$broiler_trade_export_heads
      )
    ) |>
    dplyr::arrange(.data$year) |>
    dplyr::select(
      "year",
      "n_polities_1083_stocks",
      "stocks_1083_heads",
      "poultry_stocks_before_heads",
      "poultry_stocks_after_heads",
      "share_1083_of_poultry_heads",
      "n_polities_1089_meat",
      "meat_1089_tonnes",
      "meat_1089_no_1083_stocks_t",
      "n_polities_1083_trade",
      "trade_1083_heads",
      "trade_1083_import_heads",
      "trade_1083_export_heads",
      "broiler_trade_before_heads",
      "broiler_trade_import_heads",
      "broiler_trade_export_heads",
      "broiler_trade_after_heads",
      "share_1083_of_broiler_trade",
      "share_1083_of_broiler_import",
      "share_1083_of_broiler_export"
    )
}

# -- Live package catalog audit and coefficient gap table ----------------------

.ob_read_cbs_trade_csv <- function() {
  path <- system.file(
    "extdata",
    "harmonization",
    "cbs_trade_codes.csv",
    package = "whep",
    mustWork = TRUE
  )
  readr::read_csv(path, show_col_types = FALSE) |>
    tibble::as_tibble()
}

.ob_collapse_target <- function(x) {
  vals <- unique(stats::na.omit(as.character(x)))
  if (length(vals) == 0L) NA_character_ else paste(vals, collapse = "; ")
}

.ob_audit_catalog_entry <- function(
  catalog,
  code,
  quantity,
  present,
  target,
  broiler_contaminated,
  issue_flag,
  note
) {
  tibble::tibble(
    catalog = catalog,
    faostat_item_code = as.integer(code),
    quantity = quantity,
    present = present,
    mapped_target = target,
    broiler_contaminated = broiler_contaminated,
    issue_flag = issue_flag,
    note = note
  )
}

.ob_audit_catalogs <- function() {
  ac_rows <- whep::animals_codes |>
    dplyr::filter(.data$Item_Code == 1083 | .data$item_cbs_code == 1083)
  if_rows <- whep::items_full |>
    dplyr::filter(.data$item_cbs_code == 1083)
  ip_rows <- whep::items_prod |>
    dplyr::filter(.data$item_prod_code == 1089)
  ipf_rows <- whep::items_prod_full |>
    dplyr::filter(as.character(.data$item_prod_code) == "1089")
  tc <- .ob_read_cbs_trade_csv()
  tc_1083 <- dplyr::filter(tc, .data$item_code_trade == 1083)
  tc_1089 <- dplyr::filter(tc, .data$item_code_trade == 1089)

  ipf_target <- if (nrow(ipf_rows) > 0L) {
    .ob_collapse_target(sprintf(
      "%s (%s); live_anim = %s (%s)",
      ipf_rows$item_cbs,
      ipf_rows$item_cbs_code,
      ipf_rows$live_anim,
      ipf_rows$live_anim_code
    ))
  } else {
    NA_character_
  }
  ipf_issue <- nrow(ipf_rows) == 0L ||
    any(ipf_rows$live_anim_code != 1083, na.rm = TRUE)
  tc_1083_broil <- nrow(tc_1083) > 0L &&
    any(tc_1083$item_cbs == "Chickens, broilers", na.rm = TRUE)

  dplyr::bind_rows(
    .ob_audit_catalog_entry(
      "animals_codes",
      1083L,
      "stocks",
      nrow(ac_rows) > 0L,
      .ob_collapse_target(ac_rows$item_cbs),
      FALSE,
      nrow(ac_rows) == 0L,
      if (nrow(ac_rows) == 0L) {
        "Item 1083 stocks absent from animals_codes."
      } else {
        "Item 1083 registered in animals_codes."
      }
    ),
    .ob_audit_catalog_entry(
      "items_full",
      1083L,
      "stocks",
      nrow(if_rows) > 0L,
      .ob_collapse_target(if_rows$item_cbs),
      FALSE,
      nrow(if_rows) == 0L,
      if (nrow(if_rows) == 0L) {
        "Item 1083 absent from items_full live-animal catalog."
      } else {
        "Item 1083 registered in items_full."
      }
    ),
    .ob_audit_catalog_entry(
      "items_prod",
      1089L,
      "meat",
      nrow(ip_rows) > 0L,
      .ob_collapse_target(ip_rows$item_prod_name),
      FALSE,
      nrow(ip_rows) == 0L,
      if (nrow(ip_rows) > 0L) {
        "Meat item 1089 is present in items_prod."
      } else {
        "Meat item 1089 is absent from items_prod."
      }
    ),
    .ob_audit_catalog_entry(
      "items_prod_full",
      1089L,
      "meat_parent_link",
      nrow(ipf_rows) > 0L,
      ipf_target,
      FALSE,
      ipf_issue,
      if (ipf_issue) {
        "Meat item 1089 links to a non-1083 parent live animal in items_prod_full."
      } else {
        "Meat item 1089 links to item 1083 in items_prod_full."
      }
    ),
    .ob_audit_catalog_entry(
      "cbs_trade_codes.csv",
      1083L,
      "live_trade",
      nrow(tc_1083) > 0L,
      .ob_collapse_target(tc_1083$item_cbs),
      tc_1083_broil,
      tc_1083_broil || nrow(tc_1083) == 0L,
      if (tc_1083_broil) {
        "Live trade of item 1083 routes into 'Chickens, broilers'."
      } else if (nrow(tc_1083) == 0L) {
        "Live trade of item 1083 is absent from cbs_trade_codes.csv."
      } else {
        "Live trade of item 1083 routes outside 'Chickens, broilers'."
      }
    ),
    .ob_audit_catalog_entry(
      "cbs_trade_codes.csv",
      1089L,
      "meat_trade",
      nrow(tc_1089) > 0L,
      .ob_collapse_target(tc_1089$item_cbs),
      FALSE,
      nrow(tc_1089) == 0L,
      if (nrow(tc_1089) > 0L) {
        "Meat item 1089 trade maps in cbs_trade_codes.csv."
      } else {
        "Meat item 1089 trade is absent from cbs_trade_codes.csv."
      }
    )
  )
}

.ob_coef_gaps <- function() {
  note_txt <- paste(
    "Kept NA until a verified primary source exists;",
    "do not borrow broiler values."
  )
  tibble::tribble(
    ~faostat_item_code, ~item_label,                        ~parameter,             ~value,   ~unit,                        ~status,              ~borrowed_from, ~source,      ~note,
    1083L,              "Other birds (pigeons and others)", "live_body_weight_kg",  NA_real_, "kg/head",                    "missing_unverified", NA_character_,  NA_character_, note_txt,
    1083L,              "Other birds (pigeons and others)", "n_excretion_rate",     NA_real_, "kg N/(1000 kg mass * day)",  "missing_unverified", NA_character_,  NA_character_, note_txt,
    1083L,              "Other birds (pigeons and others)", "volatile_solids_rate", NA_real_, "kg DM/(1000 kg mass * day)", "missing_unverified", NA_character_,  NA_character_, note_txt,
    1083L,              "Other birds (pigeons and others)", "feed_intake_dm_day",   NA_real_, "kg DM/(head * day)",         "missing_unverified", NA_character_,  NA_character_, note_txt,
    1083L,              "Other birds (pigeons and others)", "whole_body_nutrients", NA_real_, "kg/kg live weight",          "missing_unverified", NA_character_,  NA_character_, note_txt
  )
}

.ob_empty_polity_year <- function() {
  tibble::tibble(
    polity_code = character(0L),
    year = integer(0L),
    stocks_1083_heads = numeric(0L),
    poultry_stocks_before_heads = numeric(0L),
    poultry_stocks_after_heads = numeric(0L),
    share_1083_of_poultry_heads = numeric(0L),
    meat_1089_tonnes = numeric(0L),
    meat_1089_lacks_1083_stocks = logical(0L),
    trade_1083_heads = numeric(0L),
    trade_1083_import_heads = numeric(0L),
    trade_1083_export_heads = numeric(0L),
    broiler_trade_before_heads = numeric(0L),
    broiler_trade_import_heads = numeric(0L),
    broiler_trade_export_heads = numeric(0L),
    broiler_trade_after_heads = numeric(0L),
    share_1083_of_broiler_trade = numeric(0L),
    share_1083_of_broiler_import = numeric(0L),
    share_1083_of_broiler_export = numeric(0L)
  )
}

.ob_empty_summary <- function() {
  tibble::tibble(
    year = integer(0L),
    n_polities_1083_stocks = integer(0L),
    stocks_1083_heads = numeric(0L),
    poultry_stocks_before_heads = numeric(0L),
    poultry_stocks_after_heads = numeric(0L),
    share_1083_of_poultry_heads = numeric(0L),
    n_polities_1089_meat = integer(0L),
    meat_1089_tonnes = numeric(0L),
    meat_1089_no_1083_stocks_t = numeric(0L),
    n_polities_1083_trade = integer(0L),
    trade_1083_heads = numeric(0L),
    trade_1083_import_heads = numeric(0L),
    trade_1083_export_heads = numeric(0L),
    broiler_trade_before_heads = numeric(0L),
    broiler_trade_import_heads = numeric(0L),
    broiler_trade_export_heads = numeric(0L),
    broiler_trade_after_heads = numeric(0L),
    share_1083_of_broiler_trade = numeric(0L),
    share_1083_of_broiler_import = numeric(0L),
    share_1083_of_broiler_export = numeric(0L)
  )
}
