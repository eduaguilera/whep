#' Return IPCC default coefficients for domesticated reindeer
#'
#' @description
#' Loads and validates the curated IPCC default coefficient table for
#' domesticated reindeer (`inst/extdata/coefs/reindeer_ipcc_coefs.csv`),
#' verified directly from the official IPCC (2019) Refinement and IPCC (2006)
#' Guidelines Volume 4 Chapter 10 and Chapter 11 PDFs. Existing [animals_codes]
#' and [items_full] tables remain unchanged under standing methodological
#' Policy 18 until reindeer head-count series and live integration pass expert
#' review.
#'
#' Under IPCC (2019) Refinement Vol. 4 Ch. 10, reindeer has a published typical
#' animal mass (`tam_kg = 120` kg, Annex 10A.2 Table 10A.5, p. 10.118), daily
#' nitrogen excretion rate (`n_rate = 0.23` kg N per 1000 kg animal mass per
#' day, Table 10.19, p. 10.84), Equation 10.30 annual nitrogen excretion
#' (`nex_kg_n_head_yr = 0.23 * 120 / 1000 * 365 = 10.074` kg N per head per
#' year, p. 10.80), manure management CH4 emission factor (`0.36` kg CH4 per
#' head per year), per-head daily volatile solids excretion (`0.39` kg VS per
#' head per day), and maximum CH4 producing capacity (`0.19` m3 CH4 per kg VS)
#' in Table 10.15 (p. 10.63), 100 percent pasture/range/paddock manure
#' deposition (`awms_prp_fraction = 1`, Table 10A.9 footnote 1, p. 10.126), and
#' Ch. 11 Table 11.1 `EF3PRP, SO = 0.003` kg N2O-N per kg N (p. 11.13).
#'
#' Two source caveats are preserved explicitly in the table rather than hidden
#' by silent adjustments. First, neither IPCC (2019) nor IPCC (2006) Table
#' 10.10 publishes a Tier 1 enteric CH4 emission factor for reindeer, so
#' `enteric_ch4_ef` is kept `NA` rather than silently borrowing Deer (`20` kg
#' CH4 per head per year at `120` kg). Second, IPCC (2019) Table 10.19 footnote
#' 9 (p. 10.84) cites `120` kg liveweight and `5.75` kg N per head per year
#' while printing `n_rate = 0.23`, whose Equation 10.30 product at `120` kg is
#' `10.074` kg N per head per year (`5.75` at `120` kg corresponds to `0.1313`
#' kg N per 1000 kg per day). The table retains the published rate and exact
#' Equation 10.30 closure and records the footnote discrepancy in `notes`.
#'
#' @param edition Optional character vector of IPCC editions to filter to,
#'   choosing from `"ipcc_2019"` and `"ipcc_2006"`. When `NULL` (default),
#'   returns both editions.
#' @param include_missing Logical scalar. If `TRUE` (default), retains rows
#'   where the IPCC source omits reindeer or prints `NR` (`value` is `NA`);
#'   if `FALSE`, returns only verified and Equation 10.30 derived numeric rows.
#' @return A tibble with one row per `(edition, parameter)` containing
#'   `edition`, `species`, `parameter`, `value`, `unit`, `status`, `source`,
#'   `source_table`, `source_page`, `source_row`, `source_pdf_md5`, and
#'   `notes`.
#' @export
#' @examples
#' get_reindeer_ipcc_coefs(edition = "ipcc_2019")
#' get_reindeer_ipcc_coefs(edition = "ipcc_2019", include_missing = FALSE)
get_reindeer_ipcc_coefs <- function(
  edition = NULL,
  include_missing = TRUE
) {
  .validate_reindeer_coef_args(edition, include_missing)
  tbl <- .read_reindeer_ipcc_coefs() |>
    .validate_reindeer_ipcc_tbl()

  if (!is.null(edition)) {
    tbl <- tbl |>
      dplyr::filter(.data$edition %in% .env$edition)
  }

  if (!include_missing) {
    tbl <- tbl |>
      dplyr::filter(!is.na(.data$value))
  }

  tbl
}

#' Check reindeer herd counts for overlap with FAOSTAT item 1171
#'
#' @description
#' Pure offline diagnostic that compares a supplied reindeer herd table keyed on
#' `polity_code`, `year`, and `count_date` against FAOSTAT item `1171`
#' ("Animals live nes" / "Other live animals, n.e.c.") rows for the same
#' polity-years. Enforces the mandatory `count_date` season column (`"winter"`
#' or `"pre_slaughter"`) because reindeer winter stocks and pre-slaughter herds
#' differ substantially and must never be conflated.
#'
#' Positive FAOSTAT item `1171` head counts (`"An"`, `"Head"`, `"1000 Head"`,
#' `"1000 An"`, `"No"`, or unit-less inputs) in a polity-year where reindeer
#' head counts are positive raise a warning of class
#' `"whep_warning_reindeer_item1171_overlap"` and set `overlap_flag = TRUE`.
#' Monetary-value-only FAOSTAT item `1171` trade rows (such as `"1000 USD"`) do
#' not represent head counts and are classified as `"value_only_1171"` with
#' `overlap_flag = FALSE`. Absent or zero item `1171` rows stay silent with
#' `overlap_flag = FALSE`. Rows with `heads = NA` remain visible as
#' `"missing_reindeer_count"`.
#'
#' @param reindeer_stocks Data frame or tibble of reindeer herd counts with
#'   required columns `polity_code` (character), `year` (integer/numeric),
#'   `heads` (non-negative numeric, `NA` permitted for missing country-years),
#'   and `count_date` (`"winter"` or `"pre_slaughter"`; `NA` permitted only when
#'   `heads` is `NA`). Optional `source` column is preserved when supplied.
#' @param faostat_1171 Data frame or tibble of FAOSTAT item `1171` records with
#'   required columns `polity_code` (character), `year` (integer/numeric), and
#'   `value` (non-negative numeric). Optional columns `item_code` (filtered to
#'   `1171L` when present), `element`, and `unit` are used to separate head
#'   counts from monetary trade values and scale `"1000 Head"` / `"1000 An"`
#'   counts to single heads.
#' @return A tibble with one row per input row of `reindeer_stocks` containing
#'   `polity_code`, `year`, `count_date`, `heads`, `source`,
#'   `faostat_1171_heads`, `faostat_1171_value_only`, `faostat_1171_elements`,
#'   `faostat_1171_units`, `overlap_flag`, `overlap_ratio`, and
#'   `overlap_status`.
#' @export
#' @examples
#' herds <- tibble::tribble(
#'   ~polity_code,     ~year, ~heads, ~count_date,
#'   "NOR-1905-2025",  2020L, 210000, "winter",
#'   "FIN-1944-2025",  2020L, 190000, "winter"
#' )
#' fao_1171 <- tibble::tibble(
#'   polity_code = character(),
#'   year = integer(),
#'   value = double()
#' )
#' check_reindeer_item1171_overlap(herds, fao_1171)
# nolint start: object_length_linter.
check_reindeer_item1171_overlap <- function(
  reindeer_stocks,
  faostat_1171
) {
  # nolint end
  herds <- .validate_reindeer_stocks(reindeer_stocks)
  fao_agg <- .aggregate_faostat_1171(faostat_1171)

  if (nrow(herds) == 0L) {
    return(whep_carry_access(
      .empty_reindeer_overlap_tbl(),
      reindeer_stocks,
      faostat_1171
    ))
  }

  n_h <- nrow(herds)
  if (nrow(fao_agg) > 0L) {
    fao_dt <- data.table::data.table(
      polity_code = fao_agg[["polity_code"]],
      year = fao_agg[["year"]]
    )
    h_dt <- data.table::data.table(
      polity_code = herds[["polity_code"]],
      year = herds[["year"]]
    )
    idx <- fao_dt[h_dt, on = c("polity_code", "year"), which = TRUE]
    fao_heads <- data.table::fcoalesce(fao_agg[["faostat_1171_heads"]][idx], 0)
    fao_val_only <- data.table::fcoalesce(
      fao_agg[["faostat_1171_value_only"]][idx],
      FALSE
    )
    fao_el <- fao_agg[["faostat_1171_elements"]][idx]
    fao_un <- fao_agg[["faostat_1171_units"]][idx]
  } else {
    fao_heads <- numeric(n_h)
    fao_val_only <- logical(n_h)
    fao_el <- rep.int(NA_character_, n_h)
    fao_un <- rep.int(NA_character_, n_h)
  }

  heads <- herds[["heads"]]
  na_heads <- is.na(heads)
  overlap_flag <- !na_heads & heads > 0 & fao_heads > 0
  overlap_ratio <- data.table::fifelse(
    overlap_flag,
    fao_heads / heads,
    NA_real_
  )
  overlap_status <- rep.int("no_overlap", n_h)
  overlap_status[fao_val_only] <- "value_only_1171"
  overlap_status[overlap_flag] <- "overlap_heads"
  overlap_status[!na_heads & heads == 0] <- "zero_reindeer_count"
  overlap_status[na_heads] <- "missing_reindeer_count"

  out <- tibble::new_tibble(
    list(
      polity_code = herds[["polity_code"]],
      year = herds[["year"]],
      count_date = herds[["count_date"]],
      heads = heads,
      source = herds[["source"]],
      faostat_1171_heads = fao_heads,
      faostat_1171_value_only = fao_val_only,
      faostat_1171_elements = fao_el,
      faostat_1171_units = fao_un,
      overlap_flag = overlap_flag,
      overlap_ratio = overlap_ratio,
      overlap_status = overlap_status
    ),
    nrow = n_h
  )
  out <- whep_carry_access(out, reindeer_stocks, faostat_1171)

  n_overlap <- sum(overlap_flag)
  if (n_overlap > 0L) {
    overlap_pols <- unique(out$polity_code[overlap_flag])
    cli::cli_warn(
      c(
        "Potential double-counting between reindeer stocks and FAOSTAT item
         1171 in {n_overlap} row{?s} across {length(overlap_pols)}
         polity{?s}: {.val {overlap_pols}}.",
        i = "Inspect rows where {.code overlap_flag} is {.code TRUE} before
             combining reindeer stocks with FAOSTAT item 1171."
      ),
      class = "whep_warning_reindeer_item1171_overlap"
    )
  }

  out
}

# Private helpers ----

.reindeer_valid_editions <- function() {
  c("ipcc_2019", "ipcc_2006")
}

.reindeer_valid_statuses <- function() {
  c(
    "verified",
    "derived_eq_10_30",
    "absent_in_source",
    "not_reported",
    "not_tabulated"
  )
}

.reindeer_valid_count_dates <- function() {
  c("winter", "pre_slaughter")
}

.validate_reindeer_coef_args <- function(edition, include_missing) {
  if (!rlang::is_bool(include_missing)) {
    cli::cli_abort(
      "{.arg include_missing} must be a single logical value.",
      class = "whep_error_invalid_argument"
    )
  }
  if (is.null(edition)) {
    return(invisible(NULL))
  }
  if (!is.character(edition) || length(edition) == 0L || anyNA(edition)) {
    cli::cli_abort(
      "{.arg edition} must be {.code NULL} or a non-empty character vector
       without {.code NA}.",
      class = "whep_error_invalid_argument"
    )
  }
  bad <- setdiff(edition, .reindeer_valid_editions())
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Unknown IPCC {.arg edition}: {.val {bad}}.",
        i = "Valid editions are {.val {(.reindeer_valid_editions())}}."
      ),
      class = "whep_error_invalid_argument"
    )
  }
  invisible(NULL)
}

.read_reindeer_ipcc_coefs <- function() {
  path <- system.file(
    "extdata",
    "coefs",
    "reindeer_ipcc_coefs.csv",
    package = "whep",
    mustWork = TRUE
  )
  readr::read_csv(
    path,
    col_types = readr::cols(
      edition = readr::col_character(),
      species = readr::col_character(),
      parameter = readr::col_character(),
      value = readr::col_double(),
      unit = readr::col_character(),
      status = readr::col_character(),
      source = readr::col_character(),
      source_table = readr::col_character(),
      source_page = readr::col_character(),
      source_row = readr::col_character(),
      source_pdf_md5 = readr::col_character(),
      notes = readr::col_character()
    ),
    na = c("", "NA"),
    progress = FALSE
  )
}

.validate_reindeer_ipcc_tbl <- function(tbl) {
  req_cols <- c(
    "edition",
    "species",
    "parameter",
    "value",
    "unit",
    "status",
    "source",
    "source_table",
    "source_page",
    "source_row",
    "source_pdf_md5",
    "notes"
  )
  missing_cols <- req_cols[!rlang::has_name(tbl, req_cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Reindeer IPCC table is missing required column{?s}:
       {.field {missing_cols}}.",
      class = "whep_error_reindeer_coef_schema"
    )
  }

  non_empty_cols <- c(
    "edition",
    "species",
    "parameter",
    "unit",
    "status",
    "source",
    "source_table",
    "source_page",
    "source_row",
    "source_pdf_md5"
  )
  for (col in non_empty_cols) {
    vals <- tbl[[col]]
    if (anyNA(vals) || any(!nzchar(trimws(vals)))) {
      cli::cli_abort(
        "Reindeer IPCC table has missing or blank values in {.field {col}}.",
        class = "whep_error_reindeer_coef_schema"
      )
    }
  }

  if (anyDuplicated(tbl[, c("edition", "parameter")]) > 0L) {
    cli::cli_abort(
      "Reindeer IPCC table has duplicate {.field edition} / {.field parameter}
       keys.",
      class = "whep_error_reindeer_coef_schema"
    )
  }

  bad_status <- setdiff(unique(tbl$status), .reindeer_valid_statuses())
  if (length(bad_status) > 0L) {
    cli::cli_abort(
      "Invalid {.field status} value{?s} in reindeer IPCC table:
       {.val {bad_status}}.",
      class = "whep_error_reindeer_coef_schema"
    )
  }

  present_mask <- tbl$status %in% c("verified", "derived_eq_10_30")
  if (anyNA(tbl$value[present_mask])) {
    cli::cli_abort(
      "Verified or derived reindeer IPCC rows must have non-missing numeric
       {.field value}.",
      class = "whep_error_reindeer_coef_schema"
    )
  }
  present_vals <- tbl$value[present_mask]
  if (any(!is.finite(present_vals)) || any(present_vals <= 0)) {
    cli::cli_abort(
      "Verified or derived reindeer IPCC values must be strictly positive and
       finite.",
      class = "whep_error_reindeer_coef_schema"
    )
  }
  if (any(!is.na(tbl$value[!present_mask]))) {
    cli::cli_abort(
      "Absent or untabulated reindeer IPCC rows must keep {.field value} as
       {.code NA}.",
      class = "whep_error_reindeer_coef_schema"
    )
  }

  .check_reindeer_eq_10_30(tbl)
  tbl
}

.check_reindeer_eq_10_30 <- function(tbl) {
  editions <- unique(tbl$edition)
  for (ed in editions) {
    sub <- tbl[tbl$edition == ed, , drop = FALSE]
    n_rate <- sub$value[sub$parameter == "n_rate"]
    tam_kg <- sub$value[sub$parameter == "tam_kg"]
    nex <- sub$value[sub$parameter == "nex_kg_n_head_yr"]
    if (length(n_rate) != 1L || length(tam_kg) != 1L || length(nex) != 1L) {
      cli::cli_abort(
        "Edition {.val {ed}} must carry exactly one row each for
         {.val n_rate}, {.val tam_kg}, and {.val nex_kg_n_head_yr}.",
        class = "whep_error_reindeer_coef_schema"
      )
    }
    both_present <- !is.na(n_rate) && !is.na(tam_kg)
    if (both_present) {
      expected <- n_rate * tam_kg / 1000 * 365
      if (is.na(nex) || abs(nex - expected) >= 1e-6) {
        cli::cli_abort(
          c(
            "IPCC Equation 10.30 closure failed for edition {.val {ed}}.",
            x = "Found {.val {nex}}, expected {.val {expected}}
                 ({n_rate} * {tam_kg} / 1000 * 365)."
          ),
          class = "whep_error_reindeer_coef_closure"
        )
      }
    } else if (!is.na(nex)) {
      cli::cli_abort(
        "Edition {.val {ed}} supplies {.val nex_kg_n_head_yr} without both
         {.val n_rate} and {.val tam_kg}.",
        class = "whep_error_reindeer_coef_closure"
      )
    }
  }
  invisible(NULL)
}

.validate_reindeer_stocks <- function(df) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg reindeer_stocks} must be a data frame or tibble.",
      class = "whep_error_invalid_argument"
    )
  }
  required <- c("polity_code", "year", "heads", "count_date")
  missing_cols <- required[!rlang::has_name(df, required)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      c(
        "{.arg reindeer_stocks} is missing required column{?s}:
         {.field {missing_cols}}.",
        i = "Reindeer herd counts require {.field count_date}
             ({.val winter} or {.val pre_slaughter}) because herd size varies
             by season."
      ),
      class = "whep_error_missing_column"
    )
  }
  if (!is.character(df$polity_code)) {
    cli::cli_abort(
      "{.field polity_code} in {.arg reindeer_stocks} must be character.",
      class = "whep_error_invalid_argument"
    )
  }
  yr <- .validate_reindeer_years(df$year, "reindeer_stocks")
  if (!is.numeric(df$heads)) {
    cli::cli_abort(
      "{.field heads} in {.arg reindeer_stocks} must be numeric.",
      class = "whep_error_invalid_argument"
    )
  }
  if (!is.character(df$count_date)) {
    cli::cli_abort(
      "{.field count_date} in {.arg reindeer_stocks} must be character
       ({.val winter} or {.val pre_slaughter}).",
      class = "whep_error_invalid_count_date"
    )
  }

  n_rows <- nrow(df)
  pol <- as.character(df$polity_code)
  heads <- as.double(df$heads)
  cdate <- as.character(df$count_date)
  src <- if (rlang::has_name(df, "source")) {
    as.character(df$source)
  } else {
    rep.int(NA_character_, n_rows)
  }

  out <- tibble::new_tibble(
    list(
      polity_code = pol,
      year = yr,
      heads = heads,
      count_date = cdate,
      source = src
    ),
    nrow = n_rows
  )

  if (n_rows == 0L) {
    return(out)
  }

  if (anyNA(pol) || any(!nzchar(trimws(unique(pol))))) {
    cli::cli_abort(
      "{.field polity_code} in {.arg reindeer_stocks} cannot contain
       {.code NA} or blank strings.",
      class = "whep_error_invalid_argument"
    )
  }
  non_na_heads <- heads[!is.na(heads)]
  if (
    any(is.nan(heads)) ||
      any(!is.finite(non_na_heads)) ||
      any(non_na_heads < 0)
  ) {
    cli::cli_abort(
      "{.field heads} in {.arg reindeer_stocks} must be finite and
       non-negative (or {.code NA}).",
      class = "whep_error_invalid_argument"
    )
  }

  missing_season <- !is.na(heads) &
    (is.na(cdate) | !nzchar(trimws(cdate)))
  if (any(missing_season)) {
    cli::cli_abort(
      "{.field count_date} is required on every observed reindeer row
       ({sum(missing_season)} row{?s} missing).",
      class = "whep_error_invalid_count_date"
    )
  }

  non_na_dates <- cdate[!is.na(cdate)]
  bad_dates <- setdiff(unique(non_na_dates), .reindeer_valid_count_dates())
  if (length(bad_dates) > 0L) {
    cli::cli_abort(
      c(
        "Invalid {.field count_date} value{?s}: {.val {bad_dates}}.",
        i = "Valid values are {.val {(.reindeer_valid_count_dates())}}."
      ),
      class = "whep_error_invalid_count_date"
    )
  }

  if (
    anyDuplicated(data.table::data.table(.p = pol, .y = yr, .d = cdate)) > 0L
  ) {
    cli::cli_abort(
      "{.arg reindeer_stocks} must have unique
       ({.field polity_code}, {.field year}, {.field count_date}) rows.",
      class = "whep_error_duplicate_keys"
    )
  }

  out
}

.aggregate_faostat_1171 <- function(df) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg faostat_1171} must be a data frame or tibble.",
      class = "whep_error_invalid_argument"
    )
  }
  required <- c("polity_code", "year", "value")
  missing_cols <- required[!rlang::has_name(df, required)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg faostat_1171} is missing required column{?s}:
       {.field {missing_cols}}.",
      class = "whep_error_missing_column"
    )
  }
  if (!is.character(df$polity_code)) {
    cli::cli_abort(
      "{.field polity_code} in {.arg faostat_1171} must be character.",
      class = "whep_error_invalid_argument"
    )
  }
  yr_all <- .validate_reindeer_years(df$year, "faostat_1171")
  if (!is.numeric(df$value)) {
    cli::cli_abort(
      "{.field value} in {.arg faostat_1171} must be numeric.",
      class = "whep_error_invalid_argument"
    )
  }
  has_item_code <- rlang::has_name(df, "item_code")
  ic_all <- if (has_item_code) {
    .validate_reindeer_item_codes(df$item_code)
  } else {
    NULL
  }

  val_raw <- as.double(df$value)
  non_na_vals <- val_raw[!is.na(val_raw)]
  if (
    any(is.nan(val_raw)) ||
      any(!is.finite(non_na_vals)) ||
      any(non_na_vals < 0)
  ) {
    cli::cli_abort(
      "{.field value} in {.arg faostat_1171} must be finite and non-negative
       (or {.code NA}).",
      class = "whep_error_invalid_argument"
    )
  }

  n_raw <- nrow(df)
  if (n_raw == 0L) {
    return(.empty_faostat_1171_agg())
  }

  pol_all <- as.character(df$polity_code)
  if (anyNA(pol_all) || any(!nzchar(trimws(unique(pol_all))))) {
    cli::cli_abort(
      "{.field polity_code} in {.arg faostat_1171} cannot contain
       {.code NA} or blank strings.",
      class = "whep_error_invalid_argument"
    )
  }

  if (has_item_code) {
    keep <- !is.na(ic_all) & ic_all == 1171L
    if (!any(keep)) {
      return(.empty_faostat_1171_agg())
    }
    pol <- pol_all[keep]
    yr <- yr_all[keep]
    val <- val_raw[keep]
    el <- if (rlang::has_name(df, "element")) {
      as.character(df$element)[keep]
    } else {
      rep.int(NA_character_, length(val))
    }
    un <- if (rlang::has_name(df, "unit")) {
      as.character(df$unit)[keep]
    } else {
      rep.int(NA_character_, length(val))
    }
  } else {
    pol <- pol_all
    yr <- yr_all
    val <- val_raw
    el <- if (rlang::has_name(df, "element")) {
      as.character(df$element)
    } else {
      rep.int(NA_character_, n_raw)
    }
    un <- if (rlang::has_name(df, "unit")) {
      as.character(df$unit)
    } else {
      rep.int(NA_character_, n_raw)
    }
  }

  n_cl <- length(val)
  u_un <- unique(un)
  u_norm <- tolower(trimws(u_un))
  u_head <- is.na(u_norm) |
    !nzchar(u_norm) |
    u_norm %in% c("an", "head", "1000 head", "1000 an", "no")
  u_mult <- ifelse(
    !is.na(u_norm) & u_norm %in% c("1000 head", "1000 an"),
    1000,
    1
  )
  un_idx <- data.table::chmatch(un, u_un)
  is_head <- u_head[un_idx]
  head_mult <- u_mult[un_idx]

  is_pos <- !is.na(val) & val > 0
  pos_heads <- data.table::fifelse(is_head & is_pos, val * head_mult, 0)
  pos_non_head <- as.integer(!is_head & is_pos)

  gid <- vctrs::vec_group_id(
    tibble::new_tibble(list(polity_code = pol, year = yr), nrow = n_cl)
  )
  first_row <- which(!duplicated(gid))
  n_grp <- length(first_row)

  agg_dt <- data.table::data.table(
    .gid = gid,
    .ph = pos_heads,
    .pnh = pos_non_head
  )[,
    lapply(.SD, sum),
    by = ".gid",
    .SDcols = c(".ph", ".pnh")
  ]
  g_ord <- match(seq_len(n_grp), agg_dt[[".gid"]])
  heads_sum <- agg_dt[[".ph"]][g_ord]
  val_only <- heads_sum == 0 & agg_dt[[".pnh"]][g_ord] > 0L

  el_lbl <- .reindeer_collapse_labels(gid, el, is_pos, n_grp)
  un_lbl <- .reindeer_collapse_labels(gid, un, is_pos, n_grp)

  tibble::new_tibble(
    list(
      polity_code = pol[first_row],
      year = yr[first_row],
      faostat_1171_heads = heads_sum,
      faostat_1171_value_only = val_only,
      faostat_1171_elements = el_lbl,
      faostat_1171_units = un_lbl
    ),
    nrow = n_grp
  )
}

.reindeer_collapse_labels <- function(gid, x, positive_mask, n_grp) {
  res <- rep.int(NA_character_, n_grp)
  keep <- positive_mask & !is.na(x) & nzchar(trimws(x))
  if (!any(keep)) {
    return(res)
  }
  xk <- x[keep]
  gk <- gid[keep]
  u_vals <- sort(unique(xk))
  rk <- data.table::chmatch(xk, u_vals)
  dt <- unique(data.table::data.table(.g = gk, .r = rk))
  data.table::setorderv(dt, c(".g", ".r"))

  dg <- dt[[".g"]]
  dr <- dt[[".r"]]
  counts <- tabulate(dg, nbins = n_grp)
  ne <- which(counts > 0L)
  ne_counts <- counts[ne]
  starts <- integer(n_grp)
  starts[ne] <- cumsum(c(1L, ne_counts[-length(ne_counts)]))

  g1 <- ne[ne_counts == 1L]
  if (length(g1) > 0L) {
    res[g1] <- u_vals[dr[starts[g1]]]
  }
  g2 <- ne[ne_counts == 2L]
  if (length(g2) > 0L) {
    st <- starts[g2]
    res[g2] <- paste0(u_vals[dr[st]], "; ", u_vals[dr[st + 1L]])
  }
  g3 <- ne[ne_counts == 3L]
  if (length(g3) > 0L) {
    st <- starts[g3]
    res[g3] <- paste0(
      u_vals[dr[st]],
      "; ",
      u_vals[dr[st + 1L]],
      "; ",
      u_vals[dr[st + 2L]]
    )
  }
  gm <- ne[ne_counts >= 4L]
  if (length(gm) > 0L) {
    in_m <- dg %in% gm
    sp <- split(u_vals[dr[in_m]], dg[in_m])
    res[as.integer(names(sp))] <- vapply(
      sp,
      paste,
      character(1L),
      collapse = "; ",
      USE.NAMES = FALSE
    )
  }
  res
}

.validate_reindeer_years <- function(x, arg_name) {
  if (!is.numeric(x)) {
    cli::cli_abort(
      "{.field year} in {.arg {arg_name}} must be numeric or integer.",
      class = "whep_error_invalid_argument"
    )
  }
  if (length(x) == 0L) {
    return(integer(0L))
  }
  if (is.integer(x)) {
    if (anyNA(x)) {
      cli::cli_abort(
        "{.field year} in {.arg {arg_name}} cannot contain {.code NA}.",
        class = "whep_error_invalid_argument"
      )
    }
    return(x)
  }
  x_num <- as.double(x)
  if (
    any(!is.finite(x_num)) ||
      any(abs(x_num) > .Machine$integer.max) ||
      any(x_num != trunc(x_num))
  ) {
    cli::cli_abort(
      "{.field year} in {.arg {arg_name}} must contain finite whole
       integers without {.code NA}.",
      class = "whep_error_invalid_argument"
    )
  }
  as.integer(x_num)
}

.validate_reindeer_item_codes <- function(x) {
  if (!is.numeric(x)) {
    cli::cli_abort(
      "{.field item_code} in {.arg faostat_1171} must be numeric or integer.",
      class = "whep_error_invalid_argument"
    )
  }
  if (length(x) == 0L) {
    return(integer(0L))
  }
  if (is.integer(x)) {
    return(x)
  }
  x_num <- as.double(x)
  ok <- x_num[!is.na(x_num)]
  if (
    any(is.nan(x_num)) ||
      any(!is.finite(ok)) ||
      any(abs(ok) > .Machine$integer.max) ||
      any(ok != trunc(ok))
  ) {
    cli::cli_abort(
      "{.field item_code} in {.arg faostat_1171} must contain finite whole
       integers (or {.code NA}).",
      class = "whep_error_invalid_argument"
    )
  }
  as.integer(x_num)
}

.empty_faostat_1171_agg <- function() {
  tibble::tibble(
    polity_code = character(),
    year = integer(),
    faostat_1171_heads = double(),
    faostat_1171_value_only = logical(),
    faostat_1171_elements = character(),
    faostat_1171_units = character()
  )
}

.empty_reindeer_overlap_tbl <- function() {
  tibble::tibble(
    polity_code = character(),
    year = integer(),
    count_date = character(),
    heads = double(),
    source = character(),
    faostat_1171_heads = double(),
    faostat_1171_value_only = logical(),
    faostat_1171_elements = character(),
    faostat_1171_units = character(),
    overlap_flag = logical(),
    overlap_ratio = double(),
    overlap_status = character()
  )
}
