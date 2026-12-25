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

  by_polity_year <- whep_carry_access(
    .ob_build_panel(
      stocks_tbl = stocks_tbl,
      poultry_tbl = poultry_tbl,
      meat_tbl = meat_tbl,
      trade_1083_tbl = trade_prepped$trade_1083,
      broiler_tbl = trade_prepped$broiler_trade,
      flags = flags
    ),
    stocks_1083,
    meat_1089,
    trade_1083,
    broiler_trade,
    poultry_stocks
  )
  summary_tbl <- whep_carry_access(
    .ob_summarise_panel(by_polity_year, flags),
    stocks_1083,
    meat_1089,
    trade_1083,
    broiler_trade,
    poultry_stocks
  )

  list(
    by_polity_year = by_polity_year,
    summary = summary_tbl,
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
  out <- .ensure_polity_key(
    if (tibble::is_tibble(df)) df else tibble::as_tibble(df),
    year_col = "year",
    polity_col = "polity_code",
    area_col = "area_code"
  )
  if (!is.integer(out[["year"]])) {
    out[["year"]] <- as.integer(out[["year"]])
  }
  out
}

.ob_validate_col_types <- function(df, arg_name) {
  yr <- df$year
  if (
    !is.numeric(yr) ||
      anyNA(yr) ||
      (!is.integer(yr) && any(!is.finite(yr)))
  ) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field year} must be finite numeric values
       without {.code NA}.",
      class = "whep_error_other_birds_value"
    )
  }
  vals <- df$value
  if (!is.numeric(vals)) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field value} must be numeric.",
      class = "whep_error_other_birds_value"
    )
  }
  if (
    (!is.integer(vals) && any(is.infinite(vals))) ||
      any(!is.na(vals) & vals < 0)
  ) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field value} must be finite and
       non-negative.",
      class = "whep_error_other_birds_value"
    )
  }
  u <- df$unit
  if (!is.character(u)) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field unit} must be a character vector.",
      class = "whep_error_other_birds_unit"
    )
  }
  if (nrow(df) > 0L) {
    u_uniq <- unique(u)
    if (anyNA(u_uniq) || any(!nzchar(trimws(u_uniq)))) {
      cli::cli_abort(
        "{.arg {arg_name}} column {.field unit} must not contain {.code NA} or
         empty strings.",
        class = "whep_error_other_birds_unit"
      )
    }
  }
  invisible(df)
}

.ob_resolve_unit_scale <- function(units_vec, scale_map, arg_name, kind) {
  units_present <- unique(trimws(unique(units_vec)))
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

.ob_agg_py <- function(pol, yr, val_mat) {
  n <- length(pol)
  if (n == 0L) {
    return(list(
      polity_code = character(0L),
      year = integer(0L),
      sums = matrix(numeric(0L), nrow = 0L, ncol = ncol(val_mat))
    ))
  }
  u_pol <- unique(pol)
  u_yr <- unique(yr)
  n_yr <- length(u_yr)
  p_idx <- match(pol, u_pol)
  y_idx <- match(yr, u_yr)

  if (as.double(length(u_pol)) * as.double(n_yr) <= .Machine$integer.max) {
    key <- (p_idx - 1L) * n_yr + y_idx
    if (anyDuplicated(key) == 0L) {
      return(list(polity_code = pol, year = yr, sums = val_mat))
    }
    u_key <- unique(key)
    g_idx <- match(key, u_key)
    first <- !duplicated(g_idx)
    agg <- rowsum(val_mat, g_idx, reorder = FALSE)
    return(list(
      polity_code = pol[first],
      year = yr[first],
      sums = unname(agg)
    ))
  }

  dt <- data.table::data.table(pol = pol, yr = yr)
  for (j in seq_len(ncol(val_mat))) {
    data.table::set(dt, j = paste0("v", j), value = val_mat[, j])
  }
  vcols <- paste0("v", seq_len(ncol(val_mat)))
  res <- dt[, lapply(.SD, sum), by = c("pol", "yr"), .SDcols = vcols]
  s_mat <- matrix(0, nrow = nrow(res), ncol = ncol(val_mat))
  for (j in seq_len(ncol(val_mat))) {
    s_mat[, j] <- res[[vcols[[j]]]]
  }
  list(polity_code = res[["pol"]], year = res[["yr"]], sums = s_mat)
}

.ob_prep_scaled <- function(df, arg_name, scale_map, kind, val_col) {
  tbl <- .ob_validate_base_tbl(df, arg_name)
  if (nrow(tbl) == 0L) {
    return(tibble::new_tibble(
      stats::setNames(
        list(character(0L), integer(0L), numeric(0L)),
        c("polity_code", "year", val_col)
      ),
      nrow = 0L
    ))
  }
  factor <- .ob_resolve_unit_scale(tbl$unit, scale_map, arg_name, kind)
  vals <- tbl$value
  keep <- !is.na(vals)
  if (!any(keep)) {
    return(tibble::new_tibble(
      stats::setNames(
        list(character(0L), integer(0L), numeric(0L)),
        c("polity_code", "year", val_col)
      ),
      nrow = 0L
    ))
  }
  scaled <- as.numeric(vals[keep]) * factor
  agg <- .ob_agg_py(
    as.character(tbl$polity_code[keep]),
    tbl$year[keep],
    matrix(scaled, ncol = 1L)
  )
  tibble::new_tibble(
    stats::setNames(
      list(agg$polity_code, agg$year, agg$sums[, 1L]),
      c("polity_code", "year", val_col)
    ),
    nrow = length(agg$year)
  )
}

.ob_prep_heads <- function(df, arg_name) {
  scale_map <- c("1000 An" = 1000, "1000 Head" = 1000, "An" = 1, "Head" = 1)
  .ob_prep_scaled(df, arg_name, scale_map, "head", "heads")
}

.ob_prep_mass <- function(df, arg_name) {
  scale_map <- c(
    "t" = 1,
    "tonnes" = 1,
    "1000 tonnes" = 1000,
    "kt" = 1000,
    "kg" = 0.001
  )
  .ob_prep_scaled(df, arg_name, scale_map, "mass", "tonnes")
}

.ob_normalise_trade_el <- function(x, arg_name) {
  if (!is.character(x) || anyNA(x)) {
    cli::cli_abort(
      "{.arg {arg_name}} column {.field element} must be a character vector
       without {.code NA}.",
      class = "whep_error_other_birds_element"
    )
  }
  u_x <- unique(x)
  norm_u <- stringr::str_to_lower(trimws(u_x))
  el_map <- c(
    "import" = "import",
    "import quantity" = "import",
    "export" = "export",
    "export quantity" = "export"
  )
  mapped_u <- unname(el_map[norm_u])
  bad <- u_x[is.na(mapped_u)]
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
  mapped_u[match(x, u_x)]
}

.ob_prep_single_trade <- function(df, arg_name, directed, prefix) {
  tbl <- .ob_validate_base_tbl(df, arg_name)
  col_names <- c(
    "polity_code",
    "year",
    paste0(prefix, "_heads"),
    paste0(prefix, "_import_heads"),
    paste0(prefix, "_export_heads")
  )
  scale_map <- c("1000 An" = 1000, "1000 Head" = 1000, "An" = 1, "Head" = 1)
  n_raw <- nrow(tbl)
  if (n_raw == 0L) {
    if (directed) {
      .ob_normalise_trade_el(tbl$element, arg_name)
    }
    return(tibble::new_tibble(
      stats::setNames(
        list(
          character(0L),
          integer(0L),
          numeric(0L),
          numeric(0L),
          numeric(0L)
        ),
        col_names
      ),
      nrow = 0L
    ))
  }

  factor <- .ob_resolve_unit_scale(tbl$unit, scale_map, arg_name, "head")
  vals <- tbl$value
  keep <- !is.na(vals)
  if (directed) {
    el_norm <- .ob_normalise_trade_el(tbl$element[keep], arg_name)
  }
  if (!any(keep)) {
    return(tibble::new_tibble(
      stats::setNames(
        list(
          character(0L),
          integer(0L),
          numeric(0L),
          numeric(0L),
          numeric(0L)
        ),
        col_names
      ),
      nrow = 0L
    ))
  }

  pol_k <- as.character(tbl$polity_code[keep])
  yr_k <- tbl$year[keep]
  heads_k <- as.numeric(vals[keep]) * factor

  if (!directed) {
    agg <- .ob_agg_py(pol_k, yr_k, matrix(heads_k, ncol = 1L))
    m <- length(agg$year)
    return(tibble::new_tibble(
      stats::setNames(
        list(
          agg$polity_code,
          agg$year,
          agg$sums[, 1L],
          rep(NA_real_, m),
          rep(NA_real_, m)
        ),
        col_names
      ),
      nrow = m
    ))
  }

  is_imp <- el_norm == "import"
  imp_v <- numeric(length(heads_k))
  exp_v <- numeric(length(heads_k))
  imp_v[is_imp] <- heads_k[is_imp]
  exp_v[!is_imp] <- heads_k[!is_imp]
  agg <- .ob_agg_py(pol_k, yr_k, cbind(imp_v, exp_v))
  imp_sum <- agg$sums[, 1L]
  exp_sum <- agg$sums[, 2L]
  tibble::new_tibble(
    stats::setNames(
      list(
        agg$polity_code,
        agg$year,
        imp_sum + exp_sum,
        imp_sum,
        exp_sum
      ),
      col_names
    ),
    nrow = length(agg$year)
  )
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
  out <- rep(NA_real_, length(num))
  ok <- !is.na(num) & !is.na(den) & den > 0
  if (any(ok)) {
    out[ok] <- num[ok] / den[ok]
  }
  out
}

.ob_coalesce_vec <- function(x, active) {
  if (!active) {
    return(rep(NA_real_, length(x)))
  }
  na_m <- is.na(x)
  if (any(na_m)) {
    x[na_m] <- 0
  }
  x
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

.ob_make_py_key <- function(yr, pol, u_yr, u_pol) {
  y_i <- match(yr, u_yr)
  p_i <- match(pol, u_pol)
  np <- as.double(length(u_pol))
  if (as.double(length(u_yr)) * np <= 2^52) {
    return((as.double(y_i) - 1) * np + as.double(p_i))
  }
  paste0(y_i, "\r", p_i)
}

.ob_scatter_pos <- function(tbl, u_yr, u_pol, m_key, na_cursor) {
  p <- tbl[["polity_code"]]
  y <- tbl[["year"]]
  ok <- !is.na(p)
  pos <- integer(length(p))
  if (any(ok)) {
    k <- .ob_make_py_key(y[ok], p[ok], u_yr, u_pol)
    pos[ok] <- match(k, m_key)
  }
  na_idx <- integer(0L)
  na_yr <- integer(0L)
  if (any(!ok)) {
    k_na <- sum(!ok)
    na_idx <- seq.int(na_cursor + 1L, na_cursor + k_na)
    na_yr <- y[!ok]
    pos[!ok] <- na_idx
    na_cursor <- na_cursor + k_na
  }
  list(pos = pos, na_idx = na_idx, na_yr = na_yr, na_cursor = na_cursor)
}

.ob_join_tables <- function(
  stocks_tbl,
  poultry_tbl,
  meat_tbl,
  trade_1083_tbl,
  broiler_tbl,
  flags
) {
  tbls <- list(stocks_tbl)
  if (flags$has_poultry) {
    tbls <- c(tbls, list(poultry_tbl))
  }
  if (flags$has_meat) {
    tbls <- c(tbls, list(meat_tbl))
  }
  if (flags$has_trade_1083) {
    tbls <- c(tbls, list(trade_1083_tbl))
  }
  if (flags$has_broiler_trade) {
    tbls <- c(tbls, list(broiler_tbl))
  }

  # Collect non-NA (polity_code, year) keys for the matched full join, and
  # keep NA polity_code rows separate per table to match na_matches = "never".
  all_pol <- unlist(lapply(tbls, `[[`, "polity_code"), use.names = FALSE)
  all_yr <- unlist(lapply(tbls, `[[`, "year"), use.names = FALSE)
  if (length(all_yr) == 0L) {
    return(list(n = 0L))
  }

  ok_all <- !is.na(all_pol)
  u_pol <- sort(unique(all_pol[ok_all]))
  u_yr <- sort(unique(all_yr))

  if (any(ok_all)) {
    k_all <- .ob_make_py_key(all_yr[ok_all], all_pol[ok_all], u_yr, u_pol)
    keep_u <- !duplicated(k_all)
    m_pol <- all_pol[ok_all][keep_u]
    m_yr <- all_yr[ok_all][keep_u]
    m_key <- k_all[keep_u]
    n_m <- length(m_yr)
  } else {
    m_pol <- character(0L)
    m_yr <- integer(0L)
    m_key <- numeric(0L)
    n_m <- 0L
  }

  na_counts <- vapply(
    tbls,
    function(d) sum(is.na(d[["polity_code"]])),
    integer(1L)
  )
  n_na <- sum(na_counts)
  n_tot <- n_m + n_na

  pol_out <- c(m_pol, rep(NA_character_, n_na))
  yr_out <- c(m_yr, integer(n_na))

  stocks_v <- rep(NA_real_, n_tot)
  poultry_v <- rep(NA_real_, n_tot)
  meat_v <- rep(NA_real_, n_tot)
  t1083_v <- rep(NA_real_, n_tot)
  t1083_i <- rep(NA_real_, n_tot)
  t1083_e <- rep(NA_real_, n_tot)
  broil_v <- rep(NA_real_, n_tot)
  broil_i <- rep(NA_real_, n_tot)
  broil_e <- rep(NA_real_, n_tot)

  na_cursor <- n_m
  if (nrow(stocks_tbl) > 0L) {
    sc <- .ob_scatter_pos(stocks_tbl, u_yr, u_pol, m_key, na_cursor)
    if (length(sc$na_idx) > 0L) {
      yr_out[sc$na_idx] <- sc$na_yr
    }
    na_cursor <- sc$na_cursor
    stocks_v[sc$pos] <- stocks_tbl[["heads"]]
  }
  if (flags$has_poultry && nrow(poultry_tbl) > 0L) {
    sc <- .ob_scatter_pos(poultry_tbl, u_yr, u_pol, m_key, na_cursor)
    if (length(sc$na_idx) > 0L) {
      yr_out[sc$na_idx] <- sc$na_yr
    }
    na_cursor <- sc$na_cursor
    poultry_v[sc$pos] <- poultry_tbl[["heads"]]
  }
  if (flags$has_meat && nrow(meat_tbl) > 0L) {
    sc <- .ob_scatter_pos(meat_tbl, u_yr, u_pol, m_key, na_cursor)
    if (length(sc$na_idx) > 0L) {
      yr_out[sc$na_idx] <- sc$na_yr
    }
    na_cursor <- sc$na_cursor
    meat_v[sc$pos] <- meat_tbl[["tonnes"]]
  }
  if (flags$has_trade_1083 && nrow(trade_1083_tbl) > 0L) {
    sc <- .ob_scatter_pos(trade_1083_tbl, u_yr, u_pol, m_key, na_cursor)
    if (length(sc$na_idx) > 0L) {
      yr_out[sc$na_idx] <- sc$na_yr
    }
    na_cursor <- sc$na_cursor
    t1083_v[sc$pos] <- trade_1083_tbl[["trade_1083_heads"]]
    t1083_i[sc$pos] <- trade_1083_tbl[["trade_1083_import_heads"]]
    t1083_e[sc$pos] <- trade_1083_tbl[["trade_1083_export_heads"]]
  }
  if (flags$has_broiler_trade && nrow(broiler_tbl) > 0L) {
    sc <- .ob_scatter_pos(broiler_tbl, u_yr, u_pol, m_key, na_cursor)
    if (length(sc$na_idx) > 0L) {
      yr_out[sc$na_idx] <- sc$na_yr
    }
    broil_v[sc$pos] <- broiler_tbl[["broiler_trade_heads"]]
    broil_i[sc$pos] <- broiler_tbl[["broiler_trade_import_heads"]]
    broil_e[sc$pos] <- broiler_tbl[["broiler_trade_export_heads"]]
  }

  pol_rank <- match(pol_out, u_pol)
  ord <- order(yr_out, pol_rank, na.last = TRUE, method = "radix")

  list(
    n = n_tot,
    polity_code = pol_out[ord],
    year = yr_out[ord],
    stocks_1083_heads = stocks_v[ord],
    poultry_stocks_before_heads = poultry_v[ord],
    meat_1089_tonnes = meat_v[ord],
    trade_1083_heads = t1083_v[ord],
    trade_1083_import_heads = t1083_i[ord],
    trade_1083_export_heads = t1083_e[ord],
    broiler_trade_before_heads = broil_v[ord],
    broiler_trade_import_heads = broil_i[ord],
    broiler_trade_export_heads = broil_e[ord]
  )
}

.ob_build_panel <- function(
  stocks_tbl,
  poultry_tbl,
  meat_tbl,
  trade_1083_tbl,
  broiler_tbl,
  flags
) {
  joined <- .ob_join_tables(
    stocks_tbl,
    poultry_tbl,
    meat_tbl,
    trade_1083_tbl,
    broiler_tbl,
    flags
  )
  n <- joined$n
  if (n == 0L) {
    return(.ob_empty_polity_year())
  }

  dir_1083 <- flags$has_trade_1083 && flags$directed_trade
  dir_broil <- flags$has_broiler_trade && flags$directed_trade

  stocks_h <- .ob_coalesce_vec(joined$stocks_1083_heads, TRUE)
  poultry_b <- .ob_coalesce_vec(
    joined$poultry_stocks_before_heads,
    flags$has_poultry
  )
  meat_t <- .ob_coalesce_vec(joined$meat_1089_tonnes, flags$has_meat)
  t1083_h <- .ob_coalesce_vec(joined$trade_1083_heads, flags$has_trade_1083)
  t1083_imp <- .ob_coalesce_vec(joined$trade_1083_import_heads, dir_1083)
  t1083_exp <- .ob_coalesce_vec(joined$trade_1083_export_heads, dir_1083)
  broil_b <- .ob_coalesce_vec(
    joined$broiler_trade_before_heads,
    flags$has_broiler_trade
  )
  broil_imp <- .ob_coalesce_vec(joined$broiler_trade_import_heads, dir_broil)
  broil_exp <- .ob_coalesce_vec(joined$broiler_trade_export_heads, dir_broil)

  .ob_check_trade_bounds(
    list(
      trade_1083_heads = t1083_h,
      broiler_trade_before_heads = broil_b,
      trade_1083_import_heads = t1083_imp,
      broiler_trade_import_heads = broil_imp,
      trade_1083_export_heads = t1083_exp,
      broiler_trade_export_heads = broil_exp
    ),
    flags$directed_trade
  )

  poultry_a <- poultry_b + stocks_h
  broil_a <- pmax(0, broil_b - t1083_h)
  lacks_stocks <- if (flags$has_meat) {
    meat_t > 0 & stocks_h == 0
  } else {
    rep(NA, n)
  }

  tibble::new_tibble(
    list(
      polity_code = joined$polity_code,
      year = joined$year,
      stocks_1083_heads = stocks_h,
      poultry_stocks_before_heads = poultry_b,
      poultry_stocks_after_heads = poultry_a,
      share_1083_of_poultry_heads = .ob_safe_share(stocks_h, poultry_a),
      meat_1089_tonnes = meat_t,
      meat_1089_lacks_1083_stocks = lacks_stocks,
      trade_1083_heads = t1083_h,
      trade_1083_import_heads = t1083_imp,
      trade_1083_export_heads = t1083_exp,
      broiler_trade_before_heads = broil_b,
      broiler_trade_import_heads = broil_imp,
      broiler_trade_export_heads = broil_exp,
      broiler_trade_after_heads = broil_a,
      share_1083_of_broiler_trade = .ob_safe_share(t1083_h, broil_b),
      share_1083_of_broiler_import = .ob_safe_share(t1083_imp, broil_imp),
      share_1083_of_broiler_export = .ob_safe_share(t1083_exp, broil_exp)
    ),
    nrow = n
  )
}

.ob_sum_by_yr <- function(x, y_idx, n_yr, active) {
  if (!active) {
    return(rep(NA_real_, n_yr))
  }
  as.numeric(rowsum(x, y_idx, reorder = FALSE))
}

.ob_summarise_panel <- function(panel, flags) {
  if (nrow(panel) == 0L) {
    return(.ob_empty_summary())
  }
  dir_1083 <- flags$has_trade_1083 && flags$directed_trade
  dir_broil <- flags$has_broiler_trade && flags$directed_trade
  both_trade <- flags$has_trade_1083 && flags$has_broiler_trade

  # `panel` is already sorted ascending by year.
  yrs <- unique(panel$year)
  n_yr <- length(yrs)
  y_idx <- match(panel$year, yrs)
  not_na_pol <- !is.na(panel$polity_code)

  n_pol_1083 <- as.integer(tabulate(
    y_idx[not_na_pol & panel$stocks_1083_heads > 0],
    nbins = n_yr
  ))
  stocks_s <- .ob_sum_by_yr(panel$stocks_1083_heads, y_idx, n_yr, TRUE)
  poultry_b <- .ob_sum_by_yr(
    panel$poultry_stocks_before_heads,
    y_idx,
    n_yr,
    flags$has_poultry
  )
  poultry_a <- .ob_sum_by_yr(
    panel$poultry_stocks_after_heads,
    y_idx,
    n_yr,
    flags$has_poultry
  )

  if (flags$has_meat) {
    n_pol_meat <- as.integer(tabulate(
      y_idx[not_na_pol & panel$meat_1089_tonnes > 0],
      nbins = n_yr
    ))
    meat_no_stk <- numeric(nrow(panel))
    lacks <- !is.na(panel$meat_1089_lacks_1083_stocks) &
      panel$meat_1089_lacks_1083_stocks
    meat_no_stk[lacks] <- panel$meat_1089_tonnes[lacks]
    meat_no_s <- .ob_sum_by_yr(meat_no_stk, y_idx, n_yr, TRUE)
    meat_s <- .ob_sum_by_yr(panel$meat_1089_tonnes, y_idx, n_yr, TRUE)
  } else {
    n_pol_meat <- rep(NA_integer_, n_yr)
    meat_no_s <- rep(NA_real_, n_yr)
    meat_s <- rep(NA_real_, n_yr)
  }

  n_pol_t1083 <- if (flags$has_trade_1083) {
    as.integer(tabulate(
      y_idx[not_na_pol & panel$trade_1083_heads > 0],
      nbins = n_yr
    ))
  } else {
    rep(NA_integer_, n_yr)
  }
  t1083_s <- .ob_sum_by_yr(
    panel$trade_1083_heads,
    y_idx,
    n_yr,
    flags$has_trade_1083
  )
  t1083_imp_s <- .ob_sum_by_yr(
    panel$trade_1083_import_heads,
    y_idx,
    n_yr,
    dir_1083
  )
  t1083_exp_s <- .ob_sum_by_yr(
    panel$trade_1083_export_heads,
    y_idx,
    n_yr,
    dir_1083
  )
  broil_b_s <- .ob_sum_by_yr(
    panel$broiler_trade_before_heads,
    y_idx,
    n_yr,
    flags$has_broiler_trade
  )
  broil_imp_s <- .ob_sum_by_yr(
    panel$broiler_trade_import_heads,
    y_idx,
    n_yr,
    dir_broil
  )
  broil_exp_s <- .ob_sum_by_yr(
    panel$broiler_trade_export_heads,
    y_idx,
    n_yr,
    dir_broil
  )
  broil_a_s <- .ob_sum_by_yr(
    panel$broiler_trade_after_heads,
    y_idx,
    n_yr,
    both_trade
  )

  tibble::new_tibble(
    list(
      year = yrs,
      n_polities_1083_stocks = n_pol_1083,
      stocks_1083_heads = stocks_s,
      poultry_stocks_before_heads = poultry_b,
      poultry_stocks_after_heads = poultry_a,
      share_1083_of_poultry_heads = .ob_safe_share(stocks_s, poultry_a),
      n_polities_1089_meat = n_pol_meat,
      meat_1089_tonnes = meat_s,
      meat_1089_no_1083_stocks_t = meat_no_s,
      n_polities_1083_trade = n_pol_t1083,
      trade_1083_heads = t1083_s,
      trade_1083_import_heads = t1083_imp_s,
      trade_1083_export_heads = t1083_exp_s,
      broiler_trade_before_heads = broil_b_s,
      broiler_trade_import_heads = broil_imp_s,
      broiler_trade_export_heads = broil_exp_s,
      broiler_trade_after_heads = broil_a_s,
      share_1083_of_broiler_trade = .ob_safe_share(t1083_s, broil_b_s),
      share_1083_of_broiler_import = .ob_safe_share(t1083_imp_s, broil_imp_s),
      share_1083_of_broiler_export = .ob_safe_share(t1083_exp_s, broil_exp_s)
    ),
    nrow = n_yr
  )
}

# -- Live package catalog audit and coefficient gap table ----------------------

.ob_csv_cache <- new.env(parent = emptyenv())

.ob_read_cbs_trade_csv <- function() {
  path <- system.file(
    "extdata",
    "harmonization",
    "cbs_trade_codes.csv",
    package = "whep",
    mustWork = TRUE
  )
  if (identical(.ob_csv_cache$path, path) && !is.null(.ob_csv_cache$data)) {
    return(.ob_csv_cache$data)
  }
  tbl <- readr::read_csv(path, show_col_types = FALSE) |>
    tibble::as_tibble()
  .ob_csv_cache$path <- path
  .ob_csv_cache$data <- tbl
  tbl
}

.ob_collapse_target <- function(x) {
  vals <- unique(stats::na.omit(as.character(x)))
  if (length(vals) == 0L) NA_character_ else paste(vals, collapse = "; ")
}

.ob_audit_catalogs <- function() {
  ac <- whep::animals_codes
  ac_rows <- ac[
    (!is.na(ac$Item_Code) & ac$Item_Code == 1083) |
      (!is.na(ac$item_cbs_code) & ac$item_cbs_code == 1083),
    ,
    drop = FALSE
  ]
  if_tbl <- whep::items_full
  if_rows <- if_tbl[
    !is.na(if_tbl$item_cbs_code) & if_tbl$item_cbs_code == 1083,
    ,
    drop = FALSE
  ]
  ip <- whep::items_prod
  ip_rows <- ip[
    !is.na(ip$item_prod_code) & ip$item_prod_code == 1089,
    ,
    drop = FALSE
  ]
  ipf <- whep::items_prod_full
  ipf_c <- as.character(ipf$item_prod_code)
  ipf_rows <- ipf[!is.na(ipf_c) & ipf_c == "1089", , drop = FALSE]
  tc <- .ob_read_cbs_trade_csv()
  tc_1083 <- tc[
    !is.na(tc$item_code_trade) & tc$item_code_trade == 1083,
    ,
    drop = FALSE
  ]
  tc_1089 <- tc[
    !is.na(tc$item_code_trade) & tc$item_code_trade == 1089,
    ,
    drop = FALSE
  ]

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

  tibble::new_tibble(
    list(
      catalog = c(
        "animals_codes",
        "items_full",
        "items_prod",
        "items_prod_full",
        "cbs_trade_codes.csv",
        "cbs_trade_codes.csv"
      ),
      faostat_item_code = c(1083L, 1083L, 1089L, 1089L, 1083L, 1089L),
      quantity = c(
        "stocks",
        "stocks",
        "meat",
        "meat_parent_link",
        "live_trade",
        "meat_trade"
      ),
      present = c(
        nrow(ac_rows) > 0L,
        nrow(if_rows) > 0L,
        nrow(ip_rows) > 0L,
        nrow(ipf_rows) > 0L,
        nrow(tc_1083) > 0L,
        nrow(tc_1089) > 0L
      ),
      mapped_target = c(
        .ob_collapse_target(ac_rows$item_cbs),
        .ob_collapse_target(if_rows$item_cbs),
        .ob_collapse_target(ip_rows$item_prod_name),
        ipf_target,
        .ob_collapse_target(tc_1083$item_cbs),
        .ob_collapse_target(tc_1089$item_cbs)
      ),
      broiler_contaminated = c(
        FALSE,
        FALSE,
        FALSE,
        FALSE,
        tc_1083_broil,
        FALSE
      ),
      issue_flag = c(
        nrow(ac_rows) == 0L,
        nrow(if_rows) == 0L,
        nrow(ip_rows) == 0L,
        ipf_issue,
        tc_1083_broil || nrow(tc_1083) == 0L,
        nrow(tc_1089) == 0L
      ),
      note = c(
        if (nrow(ac_rows) == 0L) {
          "Item 1083 stocks absent from animals_codes."
        } else {
          "Item 1083 registered in animals_codes."
        },
        if (nrow(if_rows) == 0L) {
          "Item 1083 absent from items_full live-animal catalog."
        } else {
          "Item 1083 registered in items_full."
        },
        if (nrow(ip_rows) > 0L) {
          "Meat item 1089 is present in items_prod."
        } else {
          "Meat item 1089 is absent from items_prod."
        },
        if (ipf_issue) {
          "Meat item 1089 links to a non-1083 parent live animal in items_prod_full."
        } else {
          "Meat item 1089 links to item 1083 in items_prod_full."
        },
        if (tc_1083_broil) {
          "Live trade of item 1083 routes into 'Chickens, broilers'."
        } else if (nrow(tc_1083) == 0L) {
          "Live trade of item 1083 is absent from cbs_trade_codes.csv."
        } else {
          "Live trade of item 1083 routes outside 'Chickens, broilers'."
        },
        if (nrow(tc_1089) > 0L) {
          "Meat item 1089 trade maps in cbs_trade_codes.csv."
        } else {
          "Meat item 1089 trade is absent from cbs_trade_codes.csv."
        }
      )
    ),
    nrow = 6L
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
